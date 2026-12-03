"""IWFM2OBS: layer combination and time interpolation of simulated heads.

The SampleModel prints groundwater hydrographs named as IWFM specifies them
(GW main file: ID HYDTYP LAYER X Y NAME), one line per layer with the same
NAME for a well that screens both layers. IWFM2OBS must:

- average a listed well's layers weighted by the transmissivity of the screened
  part of each aquifer layer at the well (thickness x Kh, interpolated in its
  element), or take the one layer its LAYER flag names, at every time step
  (all written to <output>_ml_continuous.smp), and interpolate that in time to
  the observation dates;
- match names whatever they start with (C... was read as a comment line);
- read NAME%k from earlier setups as NAME in layer k;
- stop with a message, not a silent wrong answer, when a weighted layer has no
  hydrograph or a multi-layer well is not in the well file, or when multi-layer
  averaging is asked for without the model's hydrographs;
- give the same result from ResultsExtract output (its input file in place of
  AUTO) as from the simulation's own hydrographs.

Expected values are computed here from the model's stratigraphy (Strata.dat),
the conductivity the library reports and the simulated hydrographs (GWHyd.out).
Wells sit at element centres of the SampleModel's rectangular grid, where the
finite element interpolation is the mean of the four vertices.
"""
import shutil
import subprocess

import numpy as np
import pytest

import iwfm_harness as h

FACTXY = 3.2808          # GW main file FACTXY of the SampleModel (m -> ft)

# name, element, layer flag (-1: screen), screen (fraction of layer 1 from its top
# down to the screen top, fraction of layer 2 from its bottom up to the screen bottom),
# layers with hydrographs (spec names: NAME, or NAME%k for "legacy")
WELLS = [
    ("CWELL",  150, -1, (0.3, 0.5), (1, 2), False),   # name starts with C; both layers
    ("SCREEN", 230, -1, (0.0, 0.0), (1, 2), False),   # whole aquifer
    ("LEGACY", 175, -1, (0.6, 0.2), (1, 2), True),    # NAME%1, NAME%2
    ("ONE",    260,  2, (0.0, 0.0), (1, 2), False),   # flag: layer 2 only
    ("HALF",   300, -1, (0.2, 0.2), (1,),   False),   # weights need layer 2: error case
]
DAYS = ["10/02/1990", "10/05/1990", "10/20/1990", "10/31/1990"]
GOOD = ("CWELL", "SCREEN", "LEGACY", "ONE")      # in the well file of the normal run
ALL = GOOD + ("HALF",)                           # HALF (one layer, not listed) passes through


def aquifer_kh(model):
    return {"kh": np.asarray(model.get_aquifer_horizontal_k())}


def _replace_gw_hydrographs(m, specs):
    """Replace the GW main file's hydrograph list by specs (lines of text)."""
    path = m.sim / "GW" / "GW_MAIN.dat"
    lines = h._read(path)
    n_old = int(h.get_tagged_value(path, "NOUTH"))
    i0 = next(i for i, l in enumerate(lines) if not h._is_comment(l) and "/ GWHYDOUTFL" in l)
    data = [i for i in range(i0 + 1, len(lines)) if lines[i].strip() and not h._is_comment(lines[i])][:n_old]
    assert data == list(range(data[0], data[0] + n_old)), "hydrograph lines not contiguous"
    lines[data[0]:data[-1] + 1] = [s + "\r\n" for s in specs]
    h._write(path, lines)
    h.set_tagged_value(path, "NOUTH", len(specs))


@pytest.fixture(scope="module")
def setup(scenarios):
    if h.executable("IWFM2OBS") is None or h.executable("PreProcessor") is None:
        pytest.skip("IWFM2OBS / PreProcessor not built next to the library")
    geo = {}

    def edit(m):
        ids, x, y = m.nodes()
        eids, verts, _ = m.elements()
        specs = []
        for name, elem, _, _, layers, legacy in WELLS:
            v = verts[list(eids).index(elem)]
            assert (v > 0).all()
            xs, ys = x[v - 1], y[v - 1]
            assert len(set(np.round(xs, 6))) == 2 and len(set(np.round(ys, 6))) == 2, "not a rectangle"
            xc, yc = xs.mean(), ys.mean()
            geo[name] = (v, xc, yc)
            for k in layers:
                label = f"{name}%{k}" if legacy else name
                specs.append(f"  {len(specs) + 1}  0  {k}  {xc / FACTXY:.6f}  {yc / FACTXY:.6f}  {label}")
        _replace_gw_hydrographs(m, specs)

    m, _ = scenarios.run("iwfm2obs", edit, end="10/31/1990_24:00")
    proc = m.run_program("PreProcessor", "Preprocessor", "PreProcessor_MAIN.IN")
    assert proc.returncode == 0, proc.stdout[-2000:]
    # for inquiry: loading the full model again would reopen (empty) its output files;
    # this reads the conductivity from the input files (GetAquiferKh_FromFile)
    kh = m.run_api(aquifer_kh, inquiry=True)["kh"]
    _, _, tops, bots = m.strata()
    if kh.shape[0] != tops.shape[0]:
        kh = kh.T
    return m, geo, tops, bots, kh


def _expected_weights(setup):
    """Layer weights per well, computed from the model data."""
    m, geo, tops, bots, kh = setup
    out, screens = {}, {}
    for name, _, flag, (f_top, f_bot), _, _ in WELLS:
        v, _, _ = geo[name]
        top, bot, k = tops[:, v - 1].mean(1), bots[:, v - 1].mean(1), kh[:, v - 1].mean(1)
        tos = top[0] - f_top * (top[0] - bot[0])
        bos = bot[1] + f_bot * (top[1] - bot[1])
        screens[name] = (tos, bos)
        if flag > 0:
            w = np.zeros(len(top))
            w[flag - 1] = 1.0
        else:
            t = np.maximum(0.0, np.minimum(tos, top) - np.maximum(bos, bot)) * k
            w = t / t.sum()
        out[name] = w
    return out, screens


def _gw_hydrographs(m):
    """Dates (MM/DD/YYYY) and values (steps x hydrographs) of Results/GWHyd.out."""
    dates, vals = [], []
    for line in open(m.dir / "Results" / "GWHyd.out", encoding="latin-1"):
        if not line.strip() or line.lstrip().startswith("*"):
            continue
        toks = line.split()
        dates.append(toks[0][:10])
        vals.append([float(t) for t in toks[1:]])
    return dates, np.array(vals)


def _write_inputs(folder, m, wells, hyd="AUTO", sim=True, factxy=True):
    folder.mkdir(exist_ok=True)
    with open(folder / "obs.smp", "w") as f:
        for name, *_ in WELLS:
            for d in DAYS:
                f.write(f"{name:<12s} {d}   12:00:00   100.0\n")
    with open(folder / "wells.dat", "w") as f:
        f.write("NAME\tX\tY\tElement\tBOS\tTOS\tLayer\n")
        for name, elem, flag, xc, yc, bos, tos in wells:
            f.write(f"{name}\t{xc / FACTXY:.6f}\t{yc / FACTXY:.6f}\t{elem}\t{bos:.6f}\t{tos:.6f}\t{flag}\n")
    blank = ["     /"] * 6
    lines = [f"     {m.sim / m.SIM_FILE}" if sim else "     2", "     2" if sim else None,
             f"     {hyd}", "     obs.smp", "     out.smp", "     2.0", "     /", "     /",
             *blank, *blank, *blank, "     N", "     Y", "     wells.dat"]
    if factxy:
        lines.append(f"     {FACTXY}")
    (folder / "in.in").write_text("\n".join(l for l in lines if l is not None) + "\n")


def _run(folder):
    return subprocess.run([str(h.executable("IWFM2OBS")), "in.in"], cwd=folder, capture_output=True,
                          text=True, encoding="latin-1", timeout=600, stdin=subprocess.DEVNULL)


def _well_rows(setup, names):
    m, geo, *_ = setup
    w, screens = _expected_weights(setup)
    rows = []
    for name, elem, flag, *_ in WELLS:
        if name in names:
            _, xc, yc = geo[name]
            tos, bos = screens[name]
            rows.append((name, elem, flag, xc, yc, bos, tos))
    return rows


def _read_smp(path, skip_header=False):
    out = {}
    lines = open(path).read().splitlines()[1 if skip_header else 0:]
    for line in lines:
        t = line.split()
        if len(t) >= 4:
            out.setdefault(t[0].upper(), []).append((t[1], t[2], float(t[3])))
    return out


def _expected_series(setup):
    """Combined head per well at every model day: dates, {name: values}."""
    m = setup[0]
    w, _ = _expected_weights(setup)
    dates, vals = _gw_hydrographs(m)
    col, series = 0, {}
    for name, _, _, _, layers, _ in WELLS:
        per_layer = {k: vals[:, col + i] for i, k in enumerate(layers)}
        col += len(layers)
        if name in GOOD:
            series[name] = sum(w[name][k - 1] * per_layer[k] for k in per_layer)
        elif len(per_layer) == 1:      # not in the well file: its one hydrograph as it is
            series[name] = next(iter(per_layer.values()))
    return dates, series




def test_layers_combined_then_interpolated(setup, tmp_path):
    """Transmissivity-weighted heads at every model day, and those interpolated to
    the observation times (12:00, half way between two daily values)."""
    m = setup[0]
    folder = m.dir / "obs_ok"
    _write_inputs(folder, m, _well_rows(setup, GOOD))
    proc = _run(folder)
    assert proc.returncode == 0, proc.stdout[-3000:]

    dates, series = _expected_series(setup)
    w, _ = _expected_weights(setup)
    # the screens really mix both layers for CWELL, SCREEN and LEGACY
    for name in ("CWELL", "SCREEN", "LEGACY"):
        assert 0.05 < w[name][0] < 0.95
    cont = _read_smp(folder / "out_ml_continuous.smp", skip_header=True)
    assert set(cont) == set(ALL)
    for name in ALL:
        assert [d for d, _, _ in cont[name]] == dates
        np.testing.assert_allclose([v for *_, v in cont[name]], series[name], rtol=0, atol=1e-4)

    out = _read_smp(folder / "out.smp")
    assert set(out) == set(ALL)
    for name in ALL:
        got = {d: v for d, _, v in out[name]}
        assert sorted(got) == sorted(DAYS)
        for d in DAYS:
            i = dates.index(d)
            expected = 0.5 * (series[name][i] + series[name][i + 1]) if i + 1 < len(dates) \
                else series[name][i]   # last day: within the extrapolation threshold
            assert got[d] == pytest.approx(expected, abs=1e-4)
    # same contents under the _ml name used by CalcTypeHyd / PEST setups
    assert [l.rstrip() for l in open(folder / "out_ml.smp")] == [l.rstrip() for l in open(folder / "out.smp")]


@pytest.mark.parametrize("case, expect", [
    ("missing_layer", "screens layer 2"),
    ("not_in_well_file", "2 wells (first: CWELL) have hydrographs in several layers but are not in "
                         "the multi-layer target's observation well file"),
    ("no_model", "needs the groundwater hydrographs of the model"),
    ("old_format", "FACTXY"),
])
def test_errors_stop_the_run(setup, case, expect):
    """Inputs that would give wrong heads stop the run with a message saying why."""
    m = setup[0]
    folder = m.dir / f"obs_{case}"
    if case == "missing_layer":            # HALF's screen weights layer 2, printed in layer 1 only
        _write_inputs(folder, m, _well_rows(setup, GOOD + ("HALF",)))
    elif case == "not_in_well_file":       # CWELL and SCREEN have two layers but no weights
        _write_inputs(folder, m, _well_rows(setup, ("LEGACY", "ONE")))
    elif case == "no_model":               # model SMP file instead of the model's hydrographs
        _write_inputs(folder, m, _well_rows(setup, GOOD), hyd="model.smp", sim=False)
        (folder / "model.smp").write_text("CWELL%1 10/01/1990 00:00:00 1.0\n")
    else:                                  # the former element/node/... file lines instead of FACTXY
        _write_inputs(folder, m, _well_rows(setup, GOOD), factxy=False)
        with open(folder / "in.in", "a") as f:
            f.write("     ..\\Preprocessor\\Element.dat\n")
    proc = _run(folder)
    assert proc.returncode != 0
    log = (folder / "IWFM2OBS_Messages.out").read_text(encoding="latin-1")
    assert expect in " ".join(log.split()), log[-2000:]
    if case == "not_in_well_file":         # all of them listed, with their layers
        rows = [l.split() for l in open(folder / "out_missing_wells.txt")][1:]
        assert rows == [["CWELL", "1", "2"], ["SCREEN", "1", "2"]]


def test_resultsextract_output_gives_the_same(setup):
    """ResultsExtract interpolates the all-node head output at the same points; with
    its input file in place of AUTO the combined heads are the same."""
    m = setup[0]
    if h.executable("ResultsExtract") is None:
        pytest.skip("ResultsExtract not built next to the library")
    geo = setup[1]
    folder = m.dir / "obs_re"
    folder.mkdir(exist_ok=True)
    specs = []
    for name, *_rest in WELLS:
        layers, legacy = _rest[3], _rest[4]
        _, xc, yc = geo[name]
        for k in layers:
            specs.append(f"  {len(specs) + 1}  0  {k}  {xc / FACTXY:.6f}  {yc / FACTXY:.6f}  "
                         f"{name}%{k}" if legacy else
                         f"  {len(specs) + 1}  0  {k}  {xc / FACTXY:.6f}  {yc / FACTXY:.6f}  {name}")
    (folder / "re.in").write_text("\n".join([f"  {m.sim / m.SIM_FILE}  / SIMFILE", "  HEAD  / DATATYPE",
                                             "  re.out  / OUTFILE", f"  {len(specs)}  / NHYD",
                                             f"  {FACTXY}  / FACTXY", *specs]) + "\n")
    proc = subprocess.run([str(h.executable("ResultsExtract")), "re.in"], cwd=folder, capture_output=True,
                          text=True, encoding="latin-1", timeout=600, stdin=subprocess.DEVNULL)
    assert proc.returncode == 0 and (folder / "re.out").exists(), proc.stdout[-3000:]

    _write_inputs(folder, m, _well_rows(setup, GOOD), hyd=str(folder / "re.in"))
    proc = _run(folder)
    assert proc.returncode == 0, proc.stdout[-3000:]
    ok = m.dir / "obs_ok"
    if not (ok / "out.smp").exists():
        pytest.skip("needs test_layers_combined_then_interpolated")
    got, ref = _read_smp(folder / "out.smp"), _read_smp(ok / "out.smp")
    assert set(got) == set(ref)
    for name in ref:
        np.testing.assert_allclose([v for *_, v in got[name]], [v for *_, v in ref[name]],
                                   rtol=0, atol=2e-3)

def test_value_run_into_time(setup):
    """Observation lines written by fixed columns where the value follows the time
    without a blank (C2VSimFG's GW_Obs.smp has such lines: '...00:00:0084.478')
    give the same output as spaced ones; a line without the four fields is
    skipped with a warning that counts it."""
    m = setup[0]
    ok = m.dir / "obs_ok"
    if not (ok / "out.smp").exists():
        pytest.skip("needs test_layers_combined_then_interpolated")
    folder = m.dir / "obs_glued"
    _write_inputs(folder, m, _well_rows(setup, GOOD))
    with open(folder / "obs.smp", "w") as f:
        for name, *_ in WELLS:
            for d in DAYS:
                f.write(f"{name:<25s}{d:<12s}12:00:00{100.0:.8f}\n")
        f.write("BROKEN      10/02/1990\n")
    proc = _run(folder)
    assert proc.returncode == 0, proc.stdout[-3000:]
    assert open(folder / "out.smp").read() == open(ok / "out.smp").read()
    log = " ".join((folder / "IWFM2OBS_Messages.out").read_text(encoding="latin-1").split())
    assert "1 lines of obs.smp without the 4 fields ID, date, time, value were skipped" in log, log[-2000:]
