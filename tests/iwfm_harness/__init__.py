"""Test harness: copy a model, edit its inputs, run it through the IWFM
library in a separate process, and read back what it did.

The library under test is the one named by IWFM_DLL (default: the fork's
Bin/IWFM_C_x64.dll or Bin/libiwfm_c.so); it is driven through pywfm, which
must be importable (installed, or on PYTHONPATH).

The input editing helpers know the layout of the IWFM 2026 SampleModel
(file names under Simulation/, the column order of the 4.x specification
files); they raise if a file doesn't look as expected rather than guess.
"""
import calendar
import json
import os
import re
import shutil
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path

import numpy as np

HERE = Path(__file__).resolve().parent
REPO = HERE.parent.parent


# ----------------------------------------------------------------------
# library and sample model
# ----------------------------------------------------------------------
def library_path():
    """The IWFM library under test, or None if there is none."""
    if os.environ.get("IWFM_DLL"):
        p = Path(os.environ["IWFM_DLL"])
        return p if p.exists() else None
    for name in ("IWFM_C_x64.dll", "libiwfm_c.so"):
        p = REPO / "Bin" / name
        if p.exists():
            return p
    return None


def _library_env():
    """Environment for a subprocess that loads the library through pywfm."""
    env = dict(os.environ)
    lib = library_path()
    if lib is not None:
        env["PYWFM_DLL"] = str(lib)
    return env


def executable(name):
    """An IWFM program built with the library under test (Budget, ZBudget, Simulation,
    PreProcessor): next to the library, or in IWFM_BIN."""
    lib = library_path()
    folders = [Path(os.environ["IWFM_BIN"])] if os.environ.get("IWFM_BIN") else []
    if lib is not None:
        folders.append(lib.parent)
    for d in folders:
        for cand in (f"{name}_x64.exe", f"{name}.exe", name, f"{name}_d"):
            p = d / cand
            if p.is_file():
                return p
    return None


def sample_model_dir():
    """The IWFM 2026 SampleModel folder, or None.

    IWFM_SAMPLE_MODEL_DIR names it; otherwise the first of ../samplemodel,
    ../samplemodel/SampleModel and ../iwfm-2026.0.1848/SampleModel (next to
    the repository) that has Preprocessor/PreProcessor_MAIN.IN.
    """
    if os.environ.get("IWFM_SAMPLE_MODEL_DIR"):
        candidates = [Path(os.environ["IWFM_SAMPLE_MODEL_DIR"])]
    else:
        up = REPO.parent
        candidates = [up / "samplemodel", up / "samplemodel" / "SampleModel",
                      up / "iwfm-2026.0.1848" / "SampleModel"]
    for c in candidates:
        if (c / "Preprocessor" / "PreProcessor_MAIN.IN").exists():
            return c
    return None


# ----------------------------------------------------------------------
# input files
# ----------------------------------------------------------------------
def _is_comment(line):
    return line[:1] in ("C", "c", "*")


def _read(path):
    with open(path, encoding="latin-1") as f:
        return f.read().splitlines(keepends=True)


def _write(path, lines):
    with open(path, "w", encoding="latin-1", newline="") as f:
        f.writelines(lines)


def _data_lines(lines):
    return [i for i, line in enumerate(lines) if line.strip() and not _is_comment(line)]


def set_tagged_value(path, tag, value):
    """Replace the value on the (non-comment) line labelled ``/ TAG``."""
    lines = _read(path)
    pat = re.compile(r"^(\s*)(\S+)(\s+/\s*" + re.escape(tag) + r"\b.*)$", re.S)
    hits = [i for i, line in enumerate(lines) if not _is_comment(line) and pat.match(line)]
    if len(hits) != 1:
        raise ValueError(f"{path}: expected one '/ {tag}' line, found {len(hits)}")
    i = hits[0]
    m = pat.match(lines[i])
    old = m.group(2)
    new = str(value)
    # keep the column the label starts in
    pad = max(1, len(old) + len(m.group(3)) - len(m.group(3).lstrip()) - len(new))
    lines[i] = m.group(1) + new + " " * pad + m.group(3).lstrip()
    _write(path, lines)


def get_tagged_value(path, tag):
    pat = re.compile(r"^\s*(\S+)\s+/\s*" + re.escape(tag) + r"\b")
    for line in _read(path):
        if not _is_comment(line):
            m = pat.match(line)
            if m:
                return m.group(1)
    raise ValueError(f"{path}: no '/ {tag}' line")


def _numbers(line):
    """Leading numeric fields of a data line, and the rest (a name)."""
    toks = line.split()
    nums = []
    for t in toks:
        try:
            float(t)
        except ValueError:
            break
        nums.append(t)
    return nums, toks[len(nums):]


@dataclass
class ElemPumpSpec:
    id: int
    icol: int       # ICOLSK: pumping data column
    frac: float     # FRACSK
    iopt: int       # IOPTSK: 0 = FRACSK times the column
    icadj: int      # ICADJSK: supply adjustment column (0 = none)
    icmax: int      # ICSKMAX
    fmax: float


@dataclass
class DiversionSpec:
    id: int
    irdv: int       # stream node (0 = outside the model)
    icmax: int      # ICDVMAX
    fmax: float
    components: list  # [(column, fraction)] recoverable loss, non-recoverable loss, [spill,] delivery
    icadj: int      # ICADJ
    name: str


class SampleModel:
    """A private copy of the SampleModel, set up to be edited and run."""

    PP_FILE = "PreProcessor_MAIN.IN"
    SIM_FILE = "Simulation_Daily_MAIN.IN"

    def __init__(self, source, dest):
        self.dir = Path(dest)
        for sub in ("Preprocessor", "Simulation", "Budget", "ZBudget"):
            if (Path(source) / sub).is_dir():
                shutil.copytree(Path(source) / sub, self.dir / sub,
                                ignore=shutil.ignore_patterns("*.out", "*.log", "*.bud", "Results*"))
        (self.dir / "Results").mkdir(exist_ok=True)
        self.sim = self.dir / "Simulation"
        self.main = self.sim / self.SIM_FILE

    # --- simulation main file ---------------------------------------
    def set_main(self, tag, value):
        set_tagged_value(self.main, tag, value)

    def set_end(self, date):
        """EDT, as MM/DD/YYYY_24:00."""
        self.set_main("EDT", date)

    # --- supply adjustment specification -----------------------------
    @property
    def supply_adjust_file(self):
        return self.sim / "SupplyAdjust.dat"

    def supply_adjust_flags(self):
        """The adjustment code of each SupplyAdjust.dat column (one record)."""
        lines = _read(self.supply_adjust_file)
        rows = self._supply_adjust_rows(lines)
        return lines[rows[0]].split()[1:]

    def set_supply_adjust_flags(self, flags):
        """Set every column's code: '00' none, '10' ag only, '01' urban only, '11' both."""
        lines = _read(self.supply_adjust_file)
        i = self._supply_adjust_rows(lines)[0]
        toks = lines[i].split()
        if len(flags) != len(toks) - 1:
            raise ValueError(f"SupplyAdjust.dat has {len(toks) - 1} columns, got {len(flags)} flags")
        lines[i] = "  " + toks[0] + "".join(f"    {f}" for f in flags) + "\n"
        _write(self.supply_adjust_file, lines)

    @staticmethod
    def _supply_adjust_rows(lines):
        data = _data_lines(lines)
        ncol, nsp = int(lines[data[0]].split()[0]), int(lines[data[1]].split()[0])
        rows = [i for i in data if "_24:00" in lines[i]]
        if nsp != 1 or len(rows) != 1 or len(lines[rows[0]].split()) != ncol + 1:
            raise ValueError("SupplyAdjust.dat: expected one constant record (NSPADJ 1)")
        return rows

    # --- element pumps -----------------------------------------------
    @property
    def elem_pump_file(self):
        return self.sim / "GW" / "ElemPump.dat"

    def elem_pumps(self):
        lines = _read(self.elem_pump_file)
        data = _data_lines(lines)
        n = int(lines[data[0]].split()[0])
        out = []
        for i in data[1:1 + n]:
            nums, _ = _numbers(lines[i])
            nl = len(nums) - 10          # ID ICOLSK FRACSK IOPTSK FRACSKL(nl) TYPDSTSK DSTSK ICFIRIGSK ICADJSK ICSKMAX FSKMAX
            if nl < 1:
                raise ValueError(f"unexpected element pumping record: {lines[i]!r}")
            out.append(ElemPumpSpec(int(nums[0]), int(nums[1]), float(nums[2]), int(nums[3]),
                                    int(nums[7 + nl]), int(nums[8 + nl]), float(nums[9 + nl])))
        return out

    def set_elem_pump_icadj(self, icadj):
        """Set every element pump's ICADJSK (a value or one per pump)."""
        self._set_field(self.elem_pump_file, icadj, lambda nums: 7 + len(nums) - 10)

    # --- diversions --------------------------------------------------
    @property
    def diversion_spec_file(self):
        return self.sim / "Stream" / "DiverSpecs.dat"

    def diversions(self):
        lines = _read(self.diversion_spec_file)
        data = _data_lines(lines)
        n = int(lines[data[0]].split()[0])
        out = []
        for i in data[1:1 + n]:
            nums, rest = _numbers(lines[i])
            pairs = self._diversion_pairs(nums, lines[i])
            out.append(DiversionSpec(int(nums[0]), int(nums[1]), int(nums[2]), float(nums[3]),
                                     [(int(nums[c]), float(nums[f])) for c, f in pairs],
                                     int(nums[-1]), " ".join(rest)))
        return out

    def set_diversion_icadj(self, icadj):
        """Set every diversion's ICADJ (a value or one per diversion)."""
        self._set_field(self.diversion_spec_file, icadj, lambda nums: len(nums) - 1)

    @staticmethod
    def _diversion_pairs(nums, line):
        if len(nums) == 14:     # ...ICOLRL FRACRL ICOLNL FRACNL TYPDSTDL DSTDL ICOLDL FRACDL ICFSIRIG ICADJ
            return [(4, 5), (6, 7), (10, 11)]
        if len(nums) == 16:     # ...with ICOLSL FRACSL after the non-recoverable loss
            return [(4, 5), (6, 7), (8, 9), (12, 13)]
        raise ValueError(f"unexpected diversion record: {line!r}")

    def _set_field(self, path, values, index):
        lines = _read(path)
        data = _data_lines(lines)
        n = int(lines[data[0]].split()[0])
        if np.isscalar(values):
            values = [values] * n
        if len(values) != n:
            raise ValueError(f"{path}: {n} records, got {len(values)} values")
        for i, v in zip(data[1:1 + n], values):
            nums, rest = _numbers(lines[i])
            nums[index(nums)] = str(v)
            lines[i] = "    " + "    ".join(nums + rest) + "\n"
        _write(path, lines)

    # --- time series data -------------------------------------------
    def read_ascii_time_series(self, relpath, factor_tag):
        """A 4.0 ASCII time series data file: (factor, [(MM, DD, YYYY, values)])."""
        path = self.sim / relpath
        lines = _read(path)
        factor = float(get_tagged_value(path, factor_tag))
        rows = []
        for i in _data_lines(lines):
            toks = lines[i].split()
            if toks and re.match(r"\d\d/\d\d/\d{4}_\d\d:\d\d$", toks[0]):
                mm, dd, yyyy = (int(x) for x in toks[0][:10].split("/"))
                rows.append((mm, dd, yyyy, np.array([float(x) for x in toks[1:]])))
        return factor, rows

    # --- running -----------------------------------------------------
    # --- preprocessor input -----------------------------------------
    @property
    def pp(self):
        return self.dir / "Preprocessor"

    def _table(self, name, n, fact_tag=None, ncols=None):
        """The first n numeric data rows (at least ncols numbers) of a preprocessor file."""
        path = self.pp / name
        lines = _read(path)
        fact = float(get_tagged_value(path, fact_tag)) if fact_tag else 1.0
        rows = []
        for i in _data_lines(lines):
            if "/" in lines[i]:
                continue
            nums, _ = _numbers(lines[i])
            if ncols is None or len(nums) >= ncols:
                rows.append([float(v) for v in nums])
            if len(rows) == n:
                break
        return np.array(rows), fact

    def nodes(self):
        """(ids, x, y) from NodeXY.dat, in model units."""
        n = int(get_tagged_value(self.pp / "NodeXY.dat", "ND"))
        rows, fact = self._table("NodeXY.dat", n, "FACT", 3)
        return rows[:, 0].astype(int), rows[:, 1] * fact, rows[:, 2] * fact

    def elements(self):
        """(ids, vertex node ids (NE x 4, 0 for a triangle), subregion) from Element.dat."""
        n = int(get_tagged_value(self.pp / "Element.dat", "NE"))
        rows, _ = self._table("Element.dat", n, None, 6)
        return rows[:, 0].astype(int), rows[:, 1:5].astype(int), rows[:, 5].astype(int)

    def strata(self):
        """(node ids, ground surface, layer tops, layer bottoms) from Strata.dat; tops and
        bottoms are (layers x nodes) aquifer elevations below each layer's aquitard."""
        path = self.pp / "Strata.dat"
        nl = int(get_tagged_value(path, "NL"))
        n = int(get_tagged_value(self.pp / "NodeXY.dat", "ND"))
        rows, fact = self._table("Strata.dat", n, "FACT", 2 + 2 * nl)
        rows = rows[:, :2 + 2 * nl]
        gse = rows[:, 1] * fact
        tops, bots, z = [], [], gse.copy()
        for k in range(nl):
            top = z - rows[:, 2 + 2 * k] * fact
            bot = top - rows[:, 3 + 2 * k] * fact
            tops.append(top)
            bots.append(bot)
            z = bot
        return rows[:, 0].astype(int), gse, np.array(tops), np.array(bots)

    def inquire(self, timeout=600):
        """Load the model for inquiry through the library (own process) and return what
        the API reports about it (see runner_inquiry.py)."""
        out = self.dir / "inquiry.npz"
        out.unlink(missing_ok=True)
        spec = dict(model_dir=str(self.dir), pp_file=self.PP_FILE, sim_file=self.SIM_FILE, out=str(out))
        spec_file = self.dir / "inquiry.json"
        spec_file.write_text(json.dumps(spec), encoding="utf-8")
        proc = subprocess.run([sys.executable, str(HERE / "runner_inquiry.py"), str(spec_file)],
                              cwd=self.dir, env=_library_env(), capture_output=True, text=True,
                              timeout=timeout)
        if proc.returncode != 0 or not out.exists():
            tail = "\n".join((proc.stdout + proc.stderr).splitlines()[-30:])
            raise RuntimeError(f"inquiry failed (exit {proc.returncode}) in {self.dir}:\n{tail}")
        return dict(np.load(out, allow_pickle=False))

    def run_api(self, func, inquiry=False, timeout=600, keep_inquiry_data=False, wsa_file=None,
                routed=True, use_inquiry_data_file=False):
        """Load the model through the library (own process; for inquiry if
        ``inquiry``, which needs a completed run) and call func(model) there (see
        runner_api.py). A model loaded for inquiry first deletes the inquiry data
        file and reads the input files (and writes that file); with
        ``keep_inquiry_data`` (or its alias ``use_inquiry_data_file``) the file is
        kept and the library builds the model from it (Model_ForInquiry). func must be a module-level function
        that imports what it needs (np and pywfm are provided) and returns a dict of
        arrays; returns that dict. ``wsa_file`` (relative to Simulation/) loads the model
        with a water supply adjustment file (IW_Model_WSA_New, with non-routed streams
        if not ``routed``; see wsa.py)."""
        import inspect
        import textwrap
        out = self.dir / "api.npz"
        out.unlink(missing_ok=True)
        spec = dict(model_dir=str(self.dir), pp_file=self.PP_FILE, sim_file=self.SIM_FILE,
                    source=textwrap.dedent(inspect.getsource(func)), name=func.__name__,
                    inquiry=bool(inquiry), keep_inquiry_data=bool(keep_inquiry_data or use_inquiry_data_file),
                    out=str(out), wsa_file=wsa_file, routed=bool(routed))
        spec_file = self.dir / "api.json"
        spec_file.write_text(json.dumps(spec), encoding="utf-8")
        proc = subprocess.run([sys.executable, str(HERE / "runner_api.py"), str(spec_file)],
                              cwd=self.dir, env=_library_env(), capture_output=True, text=True,
                              timeout=timeout)
        if proc.returncode != 0 or not out.exists():
            text = proc.stdout + proc.stderr
            text = text[text.rfind("Traceback"):] if "Traceback" in text else text
            tail = "\n".join(text.splitlines()[-30:])
            raise RuntimeError(f"{func.__name__} failed (exit {proc.returncode}) in {self.dir}:\n{tail}")
        return dict(np.load(out, allow_pickle=False))

    # --- post-processors ---------------------------------------------
    def run_program(self, name, folder, input_file, timeout=600):
        """Run an IWFM program (Budget, ZBudget, ...) on input_file in the model's
        folder (e.g. 'Budget'); returns the completed process."""
        exe = executable(name)
        if exe is None:
            raise FileNotFoundError(f"no {name} executable next to the library")
        return subprocess.run([str(exe), input_file], cwd=self.dir / folder, capture_output=True,
                              text=True, encoding="latin-1", timeout=timeout, stdin=subprocess.DEVNULL)

    def run(self, n_steps=None, supply_adjust=None, timeout=600, pump_dist_heads=False):
        """Simulate n_steps time steps (default: to EDT); returns a Run.
        pump_dist_heads: also record the heads pumping was split with (runner.py)."""
        out = self.dir / "run.npz"
        log = self.dir / "runner.log"
        for p in (out, log):
            p.unlink(missing_ok=True)
        spec = dict(model_dir=str(self.dir), pp_file=self.PP_FILE, sim_file=self.SIM_FILE,
                    n_steps=n_steps, supply_adjust=supply_adjust, out=str(out),
                    pump_dist_heads=pump_dist_heads)
        spec_file = self.dir / "run.json"
        spec_file.write_text(json.dumps(spec), encoding="utf-8")
        proc = subprocess.run([sys.executable, str(HERE / "runner.py"), str(spec_file)],
                              cwd=self.dir, env=_library_env(), capture_output=True, text=True,
                              timeout=timeout)
        if proc.returncode != 0 or not out.exists():
            tail = "\n".join((proc.stdout + proc.stderr).splitlines()[-30:])
            raise RuntimeError(f"model run failed (exit {proc.returncode}) in {self.dir}:\n{tail}")
        return Run(dict(np.load(out)), log.read_text(encoding="latin-1"))


@dataclass
class Run:
    rec: dict
    log: str

    def __getitem__(self, key):
        return self.rec[key]

    @property
    def n_steps(self):
        return len(self.rec["dates"])

    def solves_per_step(self):
        """Solves of the physical system per time step: the number of
        'SUPPLY ADJUSTMENT ITERATION' passes, or 1 for a step without any."""
        counts = []
        for block in re.split(r"\n\*\s+TIME STEP \d+ AT ", self.log)[1:]:
            counts.append(max(1, block.count("SUPPLY ADJUSTMENT ITERATION:")))
        if len(counts) != self.n_steps:
            raise ValueError(f"log has {len(counts)} time steps, record has {self.n_steps}")
        return np.array(counts)

    def step_logs(self):
        return re.split(r"\n\*\s+TIME STEP \d+ AT ", self.log)[1:]


def output_differences(dir_a, dir_b):
    """Differences between two Results folders: text outputs (.out) compared byte
    for byte, HDF outputs dataset by dataset (attributes, which name the program
    version, are not compared). Returns a list of descriptions, empty when equal."""
    import h5py

    def datasets(path):
        d = {}
        with h5py.File(path, "r") as f:
            f.visititems(lambda n, o: d.__setitem__(n, o[()]) if isinstance(o, h5py.Dataset) else None)
        return d

    dir_a, dir_b = Path(dir_a), Path(dir_b)
    names = sorted({p.name for p in dir_a.iterdir()} | {p.name for p in dir_b.iterdir()})
    diffs = []
    for name in names:
        a, b = dir_a / name, dir_b / name
        if not (a.exists() and b.exists()):
            diffs.append(f"{name}: only in {dir_a if a.exists() else dir_b}")
        elif name.endswith(".out"):
            if a.read_bytes() != b.read_bytes():
                diffs.append(f"{name}: differs")
        elif name.endswith(".hdf"):
            da, db = datasets(a), datasets(b)
            for k in sorted(set(da) | set(db)):
                if k not in da or k not in db:
                    diffs.append(f"{name}/{k}: only in one file")
                elif da[k].shape != db[k].shape or not np.array_equal(da[k], db[k]):
                    diffs.append(f"{name}/{k}: differs")
    return diffs


# Nodal velocities are a least-squares fit to the face flows around a node: where
# the flow is nil they print the round-off of the fit (1e-14 next to 1e-2), so two
# runs whose states differ in the last bits (heads printed the same) print
# different velocities.
VELOCITY_OUTPUTS = ("TecPlotGWVelocities.out", "GWVelocities.out")


def numbers_close(path_a, path_b, rtol=1e-12):
    """Two text outputs with the same words and numbers equal to rtol times the
    largest number of the file: None, or a description of the difference."""
    ta, tb = Path(path_a).read_text().split(), Path(path_b).read_text().split()
    if len(ta) != len(tb):
        return f"{Path(path_a).name}: {len(ta)} and {len(tb)} words"
    na, nb = [], []
    for a, b in zip(ta, tb):
        try:
            x, y = float(a), float(b)
        except ValueError:
            if a != b:
                return f"{Path(path_a).name}: '{a}' and '{b}'"
            continue
        na.append(x)
        nb.append(y)
    na, nb = np.array(na), np.array(nb)
    worst = np.abs(na - nb).max(initial=0.0)
    if worst > rtol * np.abs(na).max(initial=0.0):
        return f"{Path(path_a).name}: numbers differ by {worst:g}"
    return None


def text_output_differences(dir_a, dir_b, rtol=1e-12):
    """Differences between the text outputs (.out) of two Results folders: byte for
    byte, except the velocity outputs, which are compared with numbers_close."""
    diffs = []
    for d in output_differences(dir_a, dir_b):
        name = d.split(":")[0]
        if not name.endswith(".out"):
            continue
        if name in VELOCITY_OUTPUTS and d.endswith(": differs"):
            d = numbers_close(Path(dir_a) / name, Path(dir_b) / name, rtol)
            if d is None:
                continue
        diffs.append(d)
    return diffs


def days_in_month(date):
    """Days in the month of an IWFM time stamp MM/DD/YYYY_hh:mm."""
    mm, _, yyyy = (int(x) for x in date[:10].split("/"))
    return calendar.monthrange(yyyy, mm)[1]


def monthly_value(rows, date):
    """Values of a monthly time series (year 4000 = every year) for the
    month of an IWFM time stamp."""
    mm, _, yyyy = (int(x) for x in date[:10].split("/"))
    for rm, _, ry, vals in rows:
        if rm == mm and ry in (yyyy, 4000):
            return vals
    raise KeyError(date)
