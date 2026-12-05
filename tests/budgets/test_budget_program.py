"""The Budget program and the Budget library on budget binary files, and the
Budget program's main input options and the inputs that must stop it.

Earlier IWFM versions wrote budgets as Fortran binary files; IWFM still reads
them (Class_BudgetInputFile.f90 ReadHeader_FromBinFile, Class_Budget.f90
PrintResults_ReadFromBinFile and ReadData_SelectedColumns_FromBinFile).
iwfm_harness.budget_bin writes the budgets of a three-month run in that
format, and the binary file must give what the HDF5 file gives: the same
budget tables from the Budget program (daily, monthly, with the land and
water use budget's special accumulation of ag supply requirement and
shortage, all locations or some) and the same values from the library.
"""
import re
import subprocess

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness.budget_bin import hdf_to_bin

HEAD = """C  Budget main input (written by tests/budgets/test_budget_program.py)
    1.0                           / FACTLTOU
    ft.                           / UNITLTOU
    0.000022957                   / FACTAROU
    acres                         / UNITAROU
    0.000022957                   / FACTVLOU
    ac.ft.                        / UNITVLOU
    50000                         / CACHE
    {bdt}                         / BDT
    {edt}                         / EDT
    {n}                           / NBUDGET
"""

# (budget file, print interval, print locations)
TABLES = [("GW", "1MON", [-1]), ("LWU", "1MON", [-1]), ("StrmBud", "", [-1]),
          ("RootZone", "1DAY", [2]), ("LWU_TO", "1DAY", [1, 2])]


def _entry(infile, outfile, interval, locs):
    lines = [f"    {infile}      / HDFFILE", f"    {outfile}      / OUTFILE",
             f"    {interval}         / INTPRNT", f"    {len(locs)}     / NLPRNT"]
    lines += [f"    {v}     / LPRNT" for v in locs]
    return "\n".join(lines) + "\n"


def _main(entries, bdt="09/30/1990_24:00", edt="12/31/1990_24:00"):
    return HEAD.format(bdt=bdt, edt=edt, n=len(entries)) + "".join(entries)


@pytest.fixture(scope="module")
def run(scenarios):
    """A three-month run with its budgets also written as binary files
    (Results/<name>.bin); {name: data written}."""
    if h.executable("Budget") is None:
        pytest.skip("no Budget executable next to the library")
    m, _ = scenarios.run("budget_bin_3mon", end="12/31/1990_24:00")
    data = {}
    for name, _, _ in TABLES:
        data[name] = hdf_to_bin(m.dir / "Results" / f"{name}.hdf", m.dir / "Results" / f"{name}.bin")
    return m, data


def _budget(m, text, name="Test.in"):
    (m.dir / "Budget" / name).write_text(text, encoding="latin-1")
    proc = m.run_program("Budget", "Budget", name)
    log = (m.dir / "Budget" / "BudgetMessages.out")
    return proc, log.read_text(encoding="latin-1") if log.exists() else ""


def test_binary_budget_tables_are_the_hdf_tables(run):
    """Each budget table printed from the binary file is the table printed
    from the HDF5 file, character for character."""
    m, _ = run
    entries = []
    for name, interval, locs in TABLES:
        for ext in ("hdf", "bin"):
            entries.append(_entry(f"..\\Results\\{name}.{ext}", f"{name}_{ext}.bud", interval, locs))
    proc, log = _budget(m, _main(entries))
    assert proc.returncode == 0 and "Program completed successfully" in log, log[-2000:]
    for name, _, _ in TABLES:
        a = (m.dir / "Budget" / f"{name}_hdf.bud").read_text(encoding="latin-1")
        b = (m.dir / "Budget" / f"{name}_bin.bud").read_text(encoding="latin-1")
        assert re.search(r"^\s*1[0-2]/\d\d/1990_24:00\s+-?\d", a, re.M), f"{name}: no data rows"
        assert a == b, name


def test_binary_budget_part_of_the_period(run):
    """A print-out period inside the data's, and one that begins before and
    ends after it, give the same tables from both files; the monthly table of
    November alone is November's rows of the whole table."""
    m, _ = run
    entries = [_entry(f"..\\Results\\GW.{ext}", f"GW_nov_{ext}.bud", "1MON", [-1]) for ext in ("hdf", "bin")]
    proc, log = _budget(m, _main(entries, bdt="10/31/1990_24:00", edt="11/30/1990_24:00"))
    assert proc.returncode == 0, log[-2000:]
    nov = (m.dir / "Budget" / "GW_nov_hdf.bud").read_text(encoding="latin-1")
    assert nov == (m.dir / "Budget" / "GW_nov_bin.bud").read_text(encoding="latin-1")
    rows = re.findall(r"^\s*(\d\d/\d\d/\d{4}_24:00)\s", nov, re.M)
    assert rows and set(rows) == {"11/30/1990_24:00"}, rows
    entries = [_entry(f"..\\Results\\GW.{ext}", f"GW_wide_{ext}.bud", "1MON", [-1]) for ext in ("hdf", "bin")]
    proc, log = _budget(m, _main(entries, bdt="01/01/1990_24:00", edt="12/31/1999_24:00"))
    assert proc.returncode == 0, log[-2000:]
    wide = (m.dir / "Budget" / "GW_wide_hdf.bud").read_text(encoding="latin-1")
    assert wide == (m.dir / "Budget" / "GW_wide_bin.bud").read_text(encoding="latin-1")
    assert set(re.findall(r"^\s*(\d\d/\d\d/\d{4}_24:00)\s", wide, re.M)) == {
        "10/31/1990_24:00", "11/30/1990_24:00", "12/31/1990_24:00"}


def _read_both(path_hdf, path_bin, locations, interval):
    """Child process: the Budget library's values of each location from both files."""
    import pywfm
    out = {}
    for tag, path in (("hdf", path_hdf), ("bin", path_bin)):
        b = pywfm.IWFMBudget(path)
        try:
            out[f"{tag}|n"] = b.get_n_locations()
            out[f"{tag}|names"] = list(b.get_location_names())
            out[f"{tag}|ntime"] = b.get_n_time_steps()
            for loc in locations:
                v = b.get_values(loc, output_interval=interval)
                out[f"{tag}|{loc}"] = v.drop(columns="Time").to_numpy().tolist()
                out[f"{tag}|{loc}|cols"] = [str(c) for c in v.columns]
                out[f"{tag}|{loc}|time"] = [str(t) for t in v["Time"]]
        finally:
            b.close_budget_file()
    return out


def _child(func, *args):
    """Call func(*args) of this module in a child process (the Budget library
    keeps one open file per process); returns its JSON result."""
    import json
    import sys
    code = ("import json,sys; sys.path[:0] = [sys.argv[1], sys.argv[1] + '/budgets']; "
            "import test_budget_program as t; "
            "print(json.dumps(getattr(t, sys.argv[2])(*json.loads(sys.argv[3]))))")
    proc = subprocess.run([sys.executable, "-c", code, str(h.HERE.parent), func, json.dumps(args)],
                          capture_output=True, text=True, timeout=300, env=h._library_env())
    assert proc.returncode == 0, proc.stderr[-3000:]
    return json.loads(proc.stdout.strip().splitlines()[-1])


@pytest.mark.parametrize("name,interval", [("GW", None), ("GW", "1MON"), ("LWU", "1MON"), ("StrmBud", None)])
def test_library_reads_binary_budget_as_hdf(run, name, interval):
    """The Budget library returns the same locations, columns, dates and values
    from the binary file as from the HDF5 file, daily and monthly; daily, they
    are the values written."""
    m, data = run
    res = m.dir / "Results"
    locs = list(range(1, len(data[name]) + 1))
    r = _child("_read_both", str(res / f"{name}.hdf"), str(res / f"{name}.bin"), locs, interval)
    for key in [k for k in r if k.startswith("hdf|")]:
        other = "bin|" + key[4:]
        if isinstance(r[key], list) and r[key] and isinstance(r[key][0], list):
            np.testing.assert_array_equal(np.array(r[other]), np.array(r[key]), err_msg=key)
        else:
            assert r[other] == r[key], key
    if interval is None:
        for i, d in enumerate(data[name].values(), start=1):
            np.testing.assert_array_equal(np.array(r[f"bin|{i}"]), d)


def _one_column(path, loc, interval):
    """Child process: each column of a location read alone, and read with the others."""
    import pywfm
    b = pywfm.IWFMBudget(path)
    out = {}
    try:
        whole = b.get_values(loc, output_interval=interval)
        out["whole"] = whole.drop(columns="Time").to_numpy().tolist()
        cols = list(b.get_column_headers(loc))[1:]
        out["cols"] = cols
        one = []
        for c in cols:
            try:
                v = b.get_values_for_a_column(loc, c, output_interval=interval)
            except Exception as e:
                out["error"] = " ".join(str(e).split())
                break
            one.append([float(x) for x in v.iloc[:, -1]])
        out["one"] = one
    finally:
        try:
            b.close_budget_file()
        except Exception:
            pass
    return out


@pytest.mark.parametrize("name,loc,interval", [("GW", 1, "1MON"), ("LWU", 1, "1MON"), ("LWU", 2, "1DAY"),
                                               ("StrmBud", 2, "1MON")])
def test_one_column_is_its_column_of_the_whole_table(run, name, loc, interval):
    """Read one column at a time (IW_Budget_GetValues_ForAColumn), each column of
    the HDF5 budget is that column of the whole table, monthly (with the land
    and water use budget's special accumulation) and daily."""
    m, _ = run
    r = _child("_one_column", str(m.dir / "Results" / f"{name}.hdf"), loc, interval)
    assert "error" not in r, r.get("error")
    whole = np.array(r["whole"])
    assert len(r["one"]) == whole.shape[1] == len(r["cols"])
    for j, col in enumerate(r["one"]):
        np.testing.assert_allclose(col, whole[:, j], rtol=1e-12, atol=1e-9, err_msg=r["cols"][j])


def test_one_column_of_a_binary_budget_is_refused(run):
    """The library reads a column alone only from an HDF5 budget
    (Class_Budget.f90 ReadData_OneColumn_FromHDFFile); from a binary budget it
    says it can't read the file, rather than return wrong values."""
    m, _ = run
    r = _child("_one_column", str(m.dir / "Results" / "GW.bin"), 1, "1MON")
    assert "Error in reading data from file" in r.get("error", "") and "GW.bin" in r["error"], r.get("error")


def _rows(text):
    """{first token of each data row: the numbers after it} of a Budget table."""
    out = {}
    for line in text.splitlines():
        t = line.split()
        if len(t) > 5 and re.match(r"^(\d+\.\d\d|\d\d/\d\d/\d{4}_24:00)$", t[0]):
            out[t[0]] = [float(v) for v in t[1:]]
    return out


def test_budget_without_time_tracking(run):
    """A budget whose times are numbers rather than dates (TrackTime 0; here the
    groundwater budget with its attributes changed: time 1 is the first day)
    printed for times 3 to 10 (BDT and EDT given as numbers): the rows are
    those of the 3rd to the 10th day of the dated table, from the HDF5 and from
    the binary file alike. Before, each flow was printed as its running total
    since the first time printed: Class_Budget.f90 PrintResults_ReadFromHDFFile
    and _ReadFromBinFile reset the sums after a print-out only for budgets with
    time tracking."""
    import shutil

    import h5py
    m, _ = run
    res = m.dir / "Results"
    shutil.copy(res / "GW.hdf", res / "GWnt.hdf")
    with h5py.File(res / "GWnt.hdf", "r+") as f:
        f["Attributes"].attrs["TimeStep%TrackTime"] = 0
        f["Attributes"].attrs["TimeStep%BeginTime"] = 1.0
    hdf_to_bin(res / "GWnt.hdf", res / "GWnt.bin")
    entries = [_entry(f"..\\Results\\GWnt.{ext}", f"GWnt_{ext}.bud", "", [1]) for ext in ("hdf", "bin")]
    entries.append(_entry("..\\Results\\GW.hdf", "GW_daily.bud", "1DAY", [1]))
    text = _main(entries[:2], bdt="3.0", edt="10.0")
    proc, log = _budget(m, text, name="NoTimeTracking.in")
    assert proc.returncode == 0 and "Program completed successfully" in log, log[-2000:]
    proc, log = _budget(m, _main(entries[2:]), name="Daily.in")
    assert proc.returncode == 0, log[-2000:]
    nt = (m.dir / "Budget" / "GWnt_hdf.bud").read_text(encoding="latin-1")
    assert nt == (m.dir / "Budget" / "GWnt_bin.bud").read_text(encoding="latin-1")
    rows, daily = _rows(nt), _rows((m.dir / "Budget" / "GW_daily.bud").read_text(encoding="latin-1"))
    assert list(rows) == [f"{t}.00" for t in range(3, 11)], list(rows)
    for t in range(3, 11):
        assert rows[f"{t}.00"] == daily[f"10/{t:02d}/1990_24:00"], t


# ----------------------------------------------------------------------
# main input options and errors
# ----------------------------------------------------------------------
def test_no_budget_tables(run):
    """NBUDGET 0: nothing to do, which the program says, and it ends normally."""
    m, _ = run
    proc, log = _budget(m, _main([]))
    assert proc.returncode == 0, log
    assert "Number of budget tables to be processed is set to zero!" in log


def test_tables_without_output_are_skipped(run):
    """A budget with no print locations (NLPRNT 1, LPRNT 0) or no output file is
    skipped without opening its input file (which here does not exist)."""
    m, _ = run
    entries = [_entry("..\\Results\\Missing.hdf", "Missing.bud", "1MON", [0]),
               _entry("..\\Results\\GW.hdf", "GW_ok.bud", "1MON", [1])]
    proc, log = _budget(m, _main(entries))
    assert proc.returncode == 0, log[-2000:]
    assert not (m.dir / "Budget" / "Missing.bud").exists()
    text = (m.dir / "Budget" / "GW_ok.bud").read_text(encoding="latin-1")
    assert "Region1" in text and "Region2" not in text


def test_about_prints_the_versions(run):
    """Entering -about at the prompt for the main input file prints the IWFM
    and kernel versions and stops."""
    m, _ = run
    exe = h.executable("Budget")
    proc = subprocess.run([str(exe)], cwd=m.dir / "Budget", input="-about\n", capture_output=True,
                          text=True, encoding="latin-1", timeout=120)
    out = proc.stdout + proc.stderr
    assert "VERSION NUMBERS FOR IWFM AND ITS COMPONENTS" in out, out[-2000:]
    assert re.search(r"IWFM Kernel:\s*\d{4}\.\d", out), out[-2000:]


def test_main_file_entered_at_the_prompt(run):
    """The main input file name can be entered at the prompt instead of the
    command line."""
    m, _ = run
    (m.dir / "Budget" / "Prompt.in").write_text(
        _main([_entry("..\\Results\\GW.hdf", "GW_prompt.bud", "1MON", [-1])]), encoding="latin-1")
    proc = subprocess.run([str(h.executable("Budget"))], cwd=m.dir / "Budget", input="Prompt.in\n",
                          capture_output=True, text=True, encoding="latin-1", timeout=300)
    assert proc.returncode == 0, proc.stdout[-2000:]
    assert (m.dir / "Budget" / "GW_prompt.bud").stat().st_size > 0


BAD = {
    "end_not_a_date": (dict(edt="12/31/1990"), [("GW", "GW_e.bud", "1MON", [-1])],
                       ["Budget output ending time should be in MM/DD/YYYY_hh:mm format!"]),
    "begin_not_a_number": (dict(bdt="first"),[("GW", "GW_e.bud", "1MON", [-1])],
                           ["Error in reading the budget output beginning time!"]),
    "location_out_of_range": ({}, [("GW", "GW_e.bud", "1MON", [1, 9])],
                              ["One or more location indices for", "printing is out of range!"]),
    "interval_unknown": ({}, [("GW", "GW_e.bud", "7DAY", [-1])],
                         ["7DAY is not a recognized time interval for printing of"]),
    "interval_unknown_bin": ({}, [("GW.bin", "GW_e.bud", "7DAY", [-1])],
                             ["7DAY is not a recognized time interval for printing of"]),
    "interval_below_time_step": ({}, [("GW", "GW_e.bud", "1HOUR", [-1])],
                                 ["Print interval (1HOUR) for", "cannot be less than the",
                                  "simulation time step (1DAY)!"]),
    "interval_below_time_step_bin": ({}, [("GW.bin", "GW_e.bud", "1HOUR", [-1])],
                                     ["cannot be less than the", "simulation time step (1DAY)!"]),
    "begin_after_end": (dict(bdt="12/31/1990_24:00", edt="10/31/1990_24:00"), [("GW", "GW_e.bud", "1MON", [-1])],
                        ["Starting date and time for budget table print-out for",
                         "cannot be less than the ending date and time!"]),
    "begin_after_end_bin": (dict(bdt="12/31/1990_24:00", edt="10/31/1990_24:00"),
                            [("GW.bin", "GW_e.bud", "1MON", [-1])],
                            ["cannot be less than the ending date and time!"]),
    "output_not_text": ({}, [("GW", "GW_e.hdf", "1MON", [-1])],
                        ["Currently budget tables can be printed only to text or DSS files!"]),
    "output_not_text_bin": ({}, [("GW.bin", "GW_e.hdf", "1MON", [-1])],
                            ["Currently budget tables can be printed only to text or DSS files!"]),
    "not_a_budget_file": ({}, [("GW_ZBud", "GW_e.bud", "1MON", [-1])], ["is not a Budget file type!"]),
}


@pytest.mark.parametrize("case", list(BAD))
def test_bad_main_input_stops_the_program(run, case):
    """A main input the program can't use stops it with a message saying why,
    and exit status 1 (it was 0 before: Budget logged the message and stopped
    normally)."""
    m, _ = run
    dates, tables, phrases = BAD[case]
    entries = []
    for name, out, interval, locs in tables:
        infile = name if "." in name else name + ".hdf"
        entries.append(_entry(f"..\\Results\\{infile}", out, interval, locs))
    proc, log = _budget(m, _main(entries, **dates), name=f"Bad_{case}.in")
    text = " ".join(log.split())
    for p in phrases:
        assert " ".join(p.split()) in text, (case, log[-1500:])
    assert "Program completed successfully" not in log, case
    assert proc.returncode == 1, (case, proc.returncode)
