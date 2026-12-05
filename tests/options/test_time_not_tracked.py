"""Simulations that do not track dates: BDT given as a number (0.0) with
DELTAT, UNITT and EDT as numbers of time steps (Package_Model.f90
SIM_ReadMainControlData, AdvanceTime; the 'not tracked' branches of the
time series readers and writers, budgets and hydrographs).

Without dates IWFM reads its time series text files without time stamps:
each row starts with a number instead of a time stamp, a row is read every
NSP time steps (rate-type data such as pumping per month are divided by NSP)
and the file is read again from the top after NFQ rows (Class_AsciiFileType
ReadNonTimeStampedMatrixData, PlacePointerBehindTimeColumn).
``iwfm_harness.timesteps`` rewrites the daily SampleModel (time series made
text: Precip.dat and UrbanWaterUseSpecs.dat read HEC-DSS, which needs dates)
for ten undated daily steps, every time series file reduced to the October
1990 record with NSP the days of that record's interval. The undated run must
simulate what the dated run (10/01-10/10/1990) simulates: the same numbers in
every text output (only the time labels differ: '1.00 1DAY' for
'10/01/1990_24:00'), the same budget and Z-budget HDF data, and the Budget
program prints the same budget tables from either. Groundwater hydrographs 1
(x-y) and 2 (node) are printed as averages over the layers (layer 0).

Fixed with these tests: an undated run crashed creating its first HDF5
budget file (integer division by the DeltaT in minutes, 0 without dates),
stopped at the boundary conditions and the unsaturated zone, groundwater and
root zone Z-budgets (they advanced the time stamp, which is blank without
dates), overflowed the 16-character time label of the face flow and boundary
flow outputs, cut the unit off the element/well pumping output's time label
and printed no time in the cell velocity output; the Budget program added
each undated step's flows to those of the steps before (only storages were
right); the time series boundary conditions, read once while the model is set
up, went on to their second row at step 1 (each step used the next step's row
and the run failed at the end of the file). A blank line where an undated time series row belongs crashed the read
(it now stops with a message), and ten steps of DELTAT 0.1 never reached EDT
1.0 (the step times add up to 0.9999999999999999).

Inputs that need dates stop an undated run with a message: a time series
from HEC-DSS, hydrographs printed to HEC-DSS.
"""
import re
import subprocess

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import outputs, timesteps as ts

N_DAYS = 10
END = "10/10/1990_24:00"
DATE = re.compile(r"\d\d/\d\d/\d{4}_\d\d:\d\d")
UNDATED = re.compile(r"(?<![\w.])(-?\d+\.\d\d)\s+1DAY\b")


def _layer0_hydrographs(m):
    """GWHyd1 (x-y) and GWHyd2 (node 412) averaged over the layers."""
    path = m.sim / "GW" / "GW_MAIN.dat"
    lines = h._read(path)
    for i, line in enumerate(lines):
        if not h._is_comment(line):
            lines[i] = re.sub(r"^(\s*1\s+0\s+)1(\s+574000\.0\s+4440000\.0)", r"\g<1>0\2", line)
            lines[i] = re.sub(r"^(\s*2\s+1\s+)1(\s+412\s+GWHyd2)", r"\g<1>0\2", lines[i])
    h._write(path, lines)


def _dated(m):
    ts.set_text_inputs(m)
    _layer0_hydrographs(m)


def _undated(m):
    _dated(m)
    ts.set_not_tracked(m, n_days=N_DAYS)


@pytest.fixture(scope="module")
def dated(scenarios):
    return scenarios.run("time_dated", _dated, end=END)


@pytest.fixture(scope="module")
def undated(scenarios):
    return scenarios.run("time_undated", _undated, end=END)


LEADING_TIME = re.compile(r"^\s*-?\d+\.\d\d(?=\s)")
LEADING_TIME_FILES = (".bud", "GWVelocities.out")   # time without unit, 16 wide, at the start of a row


def _rows(path, dated):
    """Word lists of a text output, the time label replaced by 'T' and rules
    (lines of dashes, as wide as the time column) shortened."""
    out = []
    for line in path.read_text(encoding="latin-1").splitlines():
        if dated:
            line = DATE.sub("T", line)
        else:
            line = UNDATED.sub("T", line)
            if path.name.endswith(LEADING_TIME_FILES):
                line = LEADING_TIME.sub("T", line)
        line = re.sub(r"^C-+$", "C-", line)
        # TecPlot zone titles: the date or the time step number
        line = re.sub(r'T="[^"]*"', 'T="T"', line)
        out.append(line.split())
    return out


def test_undated_run_counts_time_steps(undated):
    """Ten steps of 1.0 '1DAY' from 0.0, logged with their times."""
    m, run = undated
    assert run.n_steps == N_DAYS
    assert "TIMESTEP10AT10.001DAY" in run.log.replace(" ", "")


def test_undated_text_outputs_equal_dated(dated, undated):
    """Every text output holds the same words and numbers; only the time labels
    differ (a date in the dated run, '<time> 1DAY' in the undated one)."""
    a, b = dated[0].dir / "Results", undated[0].dir / "Results"
    names = outputs.text_outputs(a)
    assert names == outputs.text_outputs(b)
    assert "GWHyd.out" in names and "ElemWellPumping.out" in names
    bad = []
    for name in names:
        ra, rb = _rows(a / name, True), _rows(b / name, False)
        if len(ra) != len(rb):
            bad.append(f"{name}: {len(ra)} and {len(rb)} lines")
            continue
        for i, (x, y) in enumerate(zip(ra, rb)):
            if x != y:
                bad.append(f"{name} line {i + 1}: {' '.join(x)[:80]!r} vs {' '.join(y)[:80]!r}")
                break
    assert not bad, "; ".join(bad[:6])


def test_undated_budgets_equal_dated(dated, undated):
    """The budget and Z-budget HDF files hold the same data."""
    a, b = dated[0].dir / "Results", undated[0].dir / "Results"
    names = outputs.hdf_outputs(a)
    assert names == outputs.hdf_outputs(b)
    assert {"GW.hdf", "GW_ZBud.hdf", "RootZone_ZBud.hdf", "UnsatZone_ZBud.hdf"} <= set(names)
    diffs = [d for d in h.output_differences(a, b) if d.split(":")[0].endswith(".hdf")]
    assert not diffs, "; ".join(diffs[:6])


def test_undated_time_labels(undated):
    """Each printed time step is labelled with its time and unit: 0.00 (initial
    heads), 1.00, ..., 10.00 '1DAY'; the element/well pumping output keeps the
    unit too."""
    res = undated[0].dir / "Results"
    labels = [m.group(1) for m in map(UNDATED.match, (ln.strip() for ln in
              (res / "GWHyd.out").read_text().splitlines())) if m]
    assert labels == [f"{t:.2f}" for t in range(0, N_DAYS + 1)]
    rows = [ln for ln in (res / "ElemWellPumping.out").read_text().splitlines() if UNDATED.match(ln.strip())]
    assert len(rows) == N_DAYS


# ----------------------------------------------------------------------
# Budget program on undated budget files
# ----------------------------------------------------------------------
BUDGET_IN = """C  Budget tables of the undated run (written by tests/options/test_time_not_tracked.py)
    1.0                           / FACTLTOU
    ft.                           / UNITLTOU
    0.000022957                   / FACTAROU
    acres                         / UNITAROU
    0.000022957                   / FACTVLOU
    ac.ft.                        / UNITVLOU
    50000                         / CACHE
{time}
    2                             / NBUDGET
    ..\\Results\\GW.hdf             / HDFFILE
    GW.bud                        / OUTFILE
                                  / INTPRNT
    1                             / NLPRNT
    -1                            / LPRNT[1]
    ..\\Results\\LakeBud.hdf        / HDFFILE
    Lake.bud                      / OUTFILE
                                  / INTPRNT
    1                             / NLPRNT
    -1                            / LPRNT[1]
"""
TIME_DATED = "    09/30/1990_24:00            / BDT\n    10/10/1990_24:00            / EDT"
TIME_UNDATED = "    0.0                         / TBEGIN\n    10.0                        / TLAST"


def _budget_tables(model, time):
    (model.dir / "Budget" / "Budget_T.in").write_text(BUDGET_IN.format(time=time), encoding="latin-1")
    proc = model.run_program("Budget", "Budget", "Budget_T.in")
    log = (model.dir / "Budget" / "BudgetMessages.out").read_text(encoding="latin-1")
    assert proc.returncode == 0 and "FATAL" not in log, log[-2000:]
    return {name: model.dir / "Budget" / name for name in ("GW.bud", "Lake.bud")}


def test_budget_program_prints_undated_budgets(dated, undated):
    """Budget prints the undated budgets (TBEGIN/TLAST instead of BDT/EDT) with the
    numbers it prints for the dated ones, a row per time step."""
    if h.executable("Budget") is None:
        pytest.skip("no Budget executable next to the library")
    a = _budget_tables(dated[0], TIME_DATED)
    b = _budget_tables(undated[0], TIME_UNDATED)
    for name in a:
        ra, rb = _rows(a[name], True), _rows(b[name], False)
        data_a = [r for r in ra if r and r[0] == "T"]
        data_b = [r for r in rb if r and r[0] == "T"]
        assert len(data_a) == len(data_b) >= N_DAYS, name
        assert data_a == data_b, name


# ----------------------------------------------------------------------
# fractional time steps
# ----------------------------------------------------------------------
def test_fractional_time_steps_reach_the_end(scenarios):
    """DELTAT 0.1 to EDT 1.0: ten steps, the last at 1.00 (the step times add up to
    0.9999999999999999, which once never equalled EDT: the run did not end)."""
    m = scenarios.model("time_undated_tenths")
    m.set_end(END)
    _undated(m)
    h.set_tagged_value(m.main, "DELTAT", "0.1")
    lines = h._read(m.main)
    lines = [re.sub(r"^\s*10\.0(\s+/ EDT)", r"        1.0\1", ln) if not h._is_comment(ln) else ln for ln in lines]
    h._write(m.main, lines)
    assert h.get_tagged_value(m.main, "EDT") == "1.0"
    run = m.run(timeout=300)
    assert run.n_steps == 10
    assert "TIMESTEP10AT1.001DAY" in run.log.replace(" ", "")


# ----------------------------------------------------------------------
# inputs that need dates
# ----------------------------------------------------------------------
def _undated_model(scenarios, name):
    m = scenarios.model(name)
    m.set_end(END)
    _undated(m)
    return m


def _fatal(model, *phrases):
    with pytest.raises(RuntimeError) as err:
        model.run(timeout=300)
    text = re.sub(r"\s*\n\s*\*?\s*", " ", str(err.value))
    assert "FATAL" in text, text[-2000:]
    for phrase in phrases:
        assert phrase in text, text[-2000:]


def test_dss_time_series_needs_dates(scenarios, sample_source):
    """Precipitation from HEC-DSS in an undated run stops with a message."""
    m = _undated_model(scenarios, "time_undated_dss_precip")
    import shutil
    shutil.copy(sample_source / "Simulation" / "Precip.dat", m.sim / "Precip.dat")
    _fatal(m, "DSS input file is being used for precipitation data", "when simulation time is not tracked!")


def test_dss_hydrographs_need_dates(scenarios):
    """Groundwater hydrographs printed to HEC-DSS in an undated run stop with a message."""
    m = _undated_model(scenarios, "time_undated_dss_hyd")
    h.set_tagged_value(m.sim / "GW" / "GW_MAIN.dat", "GWHYDOUTFL", r"..\Results\GWHyd.dss")
    _fatal(m, "DSS files for groundwater hydrograph printing can only be used for time-tracking simulations.")


def test_blank_line_for_an_undated_row(scenarios):
    """A blank line where the undated irrigation fractions row belongs stops the run
    with a message naming the file (it once crashed reading past the line)."""
    m = _undated_model(scenarios, "time_undated_blank_row")
    path = m.sim / "IrigFrac.dat"
    lines = h._read(path)
    i = next(k for k, ln in enumerate(lines) if not h._is_comment(ln) and re.match(r"^\s*1\s+\S", ln)
             and "/" not in ln)
    lines.insert(i, "\n")
    h._write(path, lines)
    _fatal(m, "Error in reading time series data from file")


# ----------------------------------------------------------------------
# a row per time step
# ----------------------------------------------------------------------
BC_HEADS = (310.0, 320.0, 330.0)


def _daily_bc_rows(m, dated):
    """BoundTSD.dat with a row per day (NSPHTS 1, NFQHTS 0): the time series
    boundary heads 310, 320 and 330 on 10/01, 10/02 and 10/03."""
    path = m.sim / "GW" / "BoundTSD.dat"
    keep = [ln for ln in h._read(path) if h._is_comment(ln) or (not ts.STAMP.match(ln) and "/" in ln)]
    rows = []
    for k, v in enumerate(BC_HEADS):
        label = f"10/{k + 1:02d}/1990_24:00" if dated else str(k + 1)
        rows.append(f"    {label:<18}   {v}\n")
    h._write(path, keep + rows)
    h.set_tagged_value(path, "NSPHTS", 1)
    h.set_tagged_value(path, "NFQHTS", 0)


@pytest.fixture(scope="module")
def daily_rows(scenarios):
    end = "10/03/1990_24:00"
    a = scenarios.run("time_rows_dated", lambda m: (_dated(m), _daily_bc_rows(m, True)), end=end)
    b = scenarios.run("time_rows_undated",
                      lambda m: (_dated(m), ts.set_not_tracked(m, n_days=3), _daily_bc_rows(m, False)), end=end)
    return a[0], b[0]


def test_undated_rows_are_read_one_per_step(daily_rows):
    """Undated boundary heads are read a row per step like the dated ones: the same
    heads and boundary flows (the time series boundary conditions read their first
    row while the model is set up; that read must not count as step 1's)."""
    a, b = (m.dir / "Results" for m in daily_rows)
    for name in ("GWHeadAll.out", "BoundaryFlow.out"):
        ra, rb = _rows(a / name, True), _rows(b / name, False)
        assert ra == rb, name
