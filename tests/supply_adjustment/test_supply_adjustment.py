"""Supply adjustment (KOPTDV, SupplyAdjust.dat, SupplyAdjustment.f90).

Supply adjustment raises or lowers pumping and diversions, within a time
step, until each demand location's supply is within STOPCSP of its demand.
Which supplies may change is set per supply (ICADJ in the diversion
specifications, ICADJSK in the element pumping specifications) by naming a
column of SupplyAdjust.dat, whose code says what that column's supplies may
be adjusted for: 00 nothing, 10 agricultural demand only, 01 urban only,
11 both. KOPTDV in the simulation main file turns adjustment of pumping
(first digit) and diversions (second digit) on.

Runs: the daily SampleModel for water year 1991 (365 time steps). Its
SupplyAdjust.dat columns are 10, 01, 00; element pumps 73 and 193 and
diversions 3 and 5 use column 1 (ag only), element pump 333 and diversions
1 and 2 column 2 (urban only), element pumps 134 and 274 and diversion 4
column 3 (none).
"""
import numpy as np
import pytest

import iwfm_harness as h

ON, OFF = "11", "00"


def koptdv(value):
    return lambda m: m.set_main("KOPTDV", value)


def flags_with(column, code):
    """Setup: SupplyAdjust.dat column ``column`` (1-based) set to ``code``."""
    def setup(m):
        flags = m.supply_adjust_flags()
        flags[column - 1] = code
        m.set_supply_adjust_flags(flags)
    return setup


def adjust_codes(model):
    """The SupplyAdjust.dat code of every element pump and diversion
    ('00' for ICADJ 0)."""
    flags = model.supply_adjust_flags()
    code = lambda icadj: "00" if icadj == 0 else flags[icadj - 1]  # noqa: E731
    return ([code(p.icadj) for p in model.elem_pumps()],
            [code(d.icadj) for d in model.diversions()])


def changed(a, b, rtol=1e-12):
    """Supplies (columns) whose value differs in any time step by more
    than round-off (rtol; 0 for exact)."""
    return ~np.all(np.abs(a - b) <= rtol * np.maximum(np.abs(a), np.abs(b)), axis=0)


# ----------------------------------------------------------------------
# 1. supplies set to no adjustment keep their input value
# ----------------------------------------------------------------------
@pytest.mark.parametrize("setup_name,setup", [
    ("as_given", None),
    ("ag_column_off", flags_with(1, "00")),
    ("urban_column_off", flags_with(2, "00")),
])
def test_non_adjustable_supplies_keep_input(scenarios, setup_name, setup):
    """A supply whose adjustment code is 00 has, in every time step, the
    same required value with supply adjustment on as with it off (the value
    from its data file): adjustment passes never change it. Its actual
    value can still differ (stream availability), so required is compared.
    """
    off_model, off = scenarios.run("off", koptdv(OFF))
    model, on = scenarios.run(f"on_{setup_name}", setup)
    pump_codes, div_codes = adjust_codes(model)
    pump_fixed = np.array([c == "00" for c in pump_codes])
    div_fixed = np.array([c == "00" for c in div_codes])
    assert pump_fixed.any() or div_fixed.any(), "scenario has no non-adjustable supply"

    pump_changed = changed(on["elem_req"], off["elem_req"])
    div_changed = changed(on["div_req"], off["div_req"])
    ids_p = [p.id for p in model.elem_pumps()]
    ids_d = [d.id for d in model.diversions()]
    bad = ([f"element pump {i}" for i, f, c in zip(ids_p, pump_fixed, pump_changed) if f and c]
           + [f"diversion {i}" for i, f, c in zip(ids_d, div_fixed, div_changed) if f and c])
    assert not bad, f"non-adjustable supplies changed by supply adjustment: {bad}"
    # the scenario must exercise adjustment: some adjustable supply changed
    assert (pump_changed & ~pump_fixed).any() or (div_changed & ~div_fixed).any()


def test_non_adjustable_diversions_bit_identical(scenarios):
    """Supplies set to no adjustment keep their input value exactly, not
    just to round-off. (Each diversion pass used to recompute every
    diversion's required value as delivery / delivery fraction, adjusted or
    not, which changed diversion 1 by an ulp in February 1991.)"""
    _, off = scenarios.run("off", koptdv(OFF))
    model, on = scenarios.run("on_urban_column_off", flags_with(2, "00"))
    _, div_codes = adjust_codes(model)
    fixed = np.array([c == "00" for c in div_codes])
    bad = [d.id for d, f, c in zip(model.diversions(), fixed,
                                   changed(on["div_req"], off["div_req"], rtol=0)) if f and c]
    assert not bad, f"non-adjustable diversions not bit-identical: {bad}"


@pytest.mark.parametrize("column", [1, 2])
def test_turning_a_column_off_freezes_its_supplies(scenarios, column):
    """The supplies of a SupplyAdjust.dat column are adjusted when it has
    a code other than 00, and keep their input value when it is 00, so it
    is the code that stops them changing."""
    _, off = scenarios.run("off", koptdv(OFF))
    model, on = scenarios.run("on_as_given")
    _, on_off = scenarios.run(f"on_{['ag', 'urban'][column - 1]}_column_off", flags_with(column, "00"))
    on_col_p = np.array([p.icadj == column for p in model.elem_pumps()])
    on_col_d = np.array([d.icadj == column for d in model.diversions()])
    adjusted = (changed(on["elem_req"], off["elem_req"]) & on_col_p).any() \
        or (changed(on["div_req"], off["div_req"]) & on_col_d).any()
    assert adjusted, f"no supply of column {column} is adjusted in the as-given run"
    assert not (changed(on_off["elem_req"], off["elem_req"]) & on_col_p).any()
    assert not (changed(on_off["div_req"], off["div_req"]) & on_col_d).any()


# ----------------------------------------------------------------------
# 2. a supply adjusted for one demand leaves its share of the other alone
# ----------------------------------------------------------------------
LWU = {"ag_pumping": 3, "ag_delivery": 4, "urb_pumping": 12, "urb_delivery": 13}


def lwu(model, step):
    """Land and water use budget of every subregion at a 1-based time step:
    {column: array over subregions}."""
    import h5py
    with h5py.File(model.dir / "Results" / "LWU.hdf", "r") as f:
        names = [n.decode().strip() for n in f["Attributes"]["cLocationNames"][()]]
        regions = [n for n in names if n != "ENTIRE MODEL AREA"]
        rows = np.array([f[n][step - 1] for n in regions])
    return {k: rows[:, c] for k, c in LWU.items()}


@pytest.mark.parametrize("code,kept,moved", [
    ("10", "urb", "ag"),
    ("01", "ag", "urb"),
])
@pytest.mark.parametrize("step", [1, 152, 244])   # 10/01, 03/01, 06/01
def test_adjusting_for_one_demand_keeps_the_other(scenarios, code, kept, moved, step):
    """With every column adjusting for one demand only (10: ag, 01: urban),
    pumping and deliveries to the other demand are the same as without
    supply adjustment.

    The ag/urban split of each supply follows the time step's demands,
    which depend on earlier time steps, so the two runs are compared on a
    time step both start from the same state: both run without adjustment
    up to it, and one turns adjustment on for that step only.
    """
    def setup(m):
        m.set_supply_adjust_flags([code] * len(m.supply_adjust_flags()))
    ref_model, _ = scenarios.run(f"one_demand_{code}_off", setup,
                                 supply_adjust={1: [0, 0]})
    model, _ = scenarios.run(f"one_demand_{code}_on_at_{step}", setup, n_steps=step,
                             supply_adjust={1: [0, 0], step: [1, 1]})
    ref, got = lwu(ref_model, step), lwu(model, step)
    # atol: budget columns carry round-off of a few 1e-6 cu ft where they should be 0
    for col in (f"{kept}_pumping", f"{kept}_delivery"):
        np.testing.assert_allclose(got[col], ref[col], rtol=1e-9, atol=1e-3, err_msg=col)
    moved_any = any(not np.allclose(got[c], ref[c], rtol=1e-9, atol=1e-3)
                    for c in (f"{moved}_pumping", f"{moved}_delivery"))
    if not moved_any:
        pytest.skip(f"supply adjustment changed nothing for {moved} at step {step}")


# ----------------------------------------------------------------------
# 3. nothing adjustable: identical to supply adjustment off
# ----------------------------------------------------------------------
def _same_results(a, b):
    """Names of the Results files that differ between two model copies
    (HDF5 datasets compared exactly, text files byte by byte)."""
    import h5py
    diffs = []
    files_a = sorted(p.name for p in (a.dir / "Results").iterdir())
    files_b = sorted(p.name for p in (b.dir / "Results").iterdir())
    if files_a != files_b:
        return [f"file lists differ: {set(files_a) ^ set(files_b)}"]
    for name in files_a:
        pa, pb = a.dir / "Results" / name, b.dir / "Results" / name
        if name.endswith(".hdf"):
            with h5py.File(pa, "r") as fa, h5py.File(pb, "r") as fb:
                keys = []
                fa.visit(lambda k: keys.append(k) if isinstance(fa[k], h5py.Dataset) else None)
                for k in keys:
                    if k not in fb or not np.array_equal(fa[k][()], fb[k][()]):
                        diffs.append(f"{name}:{k}")
        elif pa.read_bytes() != pb.read_bytes():
            diffs.append(name)
    return diffs


@pytest.mark.parametrize("how", ["all_columns_00", "all_icadj_0"])
def test_nothing_adjustable_matches_adjustment_off(scenarios, how):
    """KOPTDV on with no adjustable supply (every SupplyAdjust.dat column
    00, or every supply's adjustment column 0) gives the same results as
    KOPTDV 00, exactly."""
    def setup(m):
        if how == "all_columns_00":
            m.set_supply_adjust_flags([OFF] * len(m.supply_adjust_flags()))
        else:
            m.set_elem_pump_icadj(0)
            m.set_diversion_icadj(0)
    off_model, off = scenarios.run("off", koptdv(OFF))
    model, on = scenarios.run(f"nothing_adjustable_{how}", setup)
    for key in ("elem_req", "elem_act", "div_req", "div_act", "div_data"):
        assert np.array_equal(on[key], off[key]), key
    assert _same_results(model, off_model) == []


# ----------------------------------------------------------------------
# 4. adjustment off: every supply is its input data
# ----------------------------------------------------------------------
def test_adjustment_off_supplies_equal_input(scenarios):
    """With KOPTDV 00 each element pump's required pumping is its share of
    its data column (FRACSK relative to the FRACSK of every pump reading
    that column; IOPTSK 0), and each diversion's required diversion is the
    sum of its components (fraction times data column); a monthly data
    value is spread evenly over the days of the month."""
    model, off = scenarios.run("off", koptdv(OFF))
    fact_dv, div_rows = model.read_ascii_time_series("Stream/Diversions.dat", "FACTDV")
    fact_p, pump_rows = model.read_ascii_time_series("GW/TSPumping.dat", "FACTPUMP")
    dates = off["dates"]
    days = np.array([h.days_in_month(d) for d in dates])

    expected_data = np.array([h.monthly_value(div_rows, d) for d in dates]) * fact_dv / days[:, None]
    np.testing.assert_allclose(off["div_data"], expected_data, rtol=1e-12,
                               err_msg="diversion data columns as used")

    for k, d in enumerate(model.diversions()):
        if d.icmax:
            pytest.skip("diversion with a maximum: not covered")
        expected = sum(frac * off["div_data"][:, col - 1] for col, frac in d.components if col)
        np.testing.assert_allclose(off["div_req"][:, k], expected, rtol=1e-12,
                                   err_msg=f"diversion {d.id}")

    pumping = np.array([h.monthly_value(pump_rows, d) for d in dates]) * fact_p / days[:, None]
    pumps = model.elem_pumps()
    if any(p.iopt != 0 or p.icmax for p in pumps):
        pytest.skip("element pump distributed by area/demand or with a maximum: not covered")
    for k, p in enumerate(pumps):
        share = p.frac / sum(q.frac for q in pumps if q.icol == p.icol)
        np.testing.assert_allclose(off["elem_req"][:, k], share * pumping[:, p.icol - 1],
                                   rtol=1e-12, err_msg=f"element pump {p.id}")


# ----------------------------------------------------------------------
# 9. the iteration limit MXITERSP
# ----------------------------------------------------------------------
def limited(koptdv_value, mxitersp):
    def setup(m):
        m.set_main("KOPTDV", koptdv_value)
        m.set_main("MXITERSP", mxitersp)
        m.set_main("STOPCSP", "1e-9")
    return setup


@pytest.mark.parametrize("mxitersp", [1, 3])
def test_pumping_passes_limited_by_mxitersp(scenarios, mxitersp):
    """Pumping only (KOPTDV 10): each time step solves at most once plus
    MXITERSP pumping adjustment passes per kind of pumping (the SampleModel
    has element pumps and no wells)."""
    _, run = scenarios.run(f"limit_pump_{mxitersp}", limited("10", mxitersp))
    solves = run.solves_per_step()
    assert solves.max() <= 1 + mxitersp
    assert solves.max() > 1, "no time step adjusted pumping"


def limit_runs(scenarios, mxitersp=2):
    """Pumping and diversions with a tolerance too tight to meet: the same
    model limited to ``mxitersp`` pumping passes and to 50. The passes are
    deterministic, so a time step solves the same number of times in both
    unless the limit stopped it; where the 50-pass run solved more often,
    the limit cut adjustment short with demand still unmet."""
    model, limited_run = scenarios.run(f"limit_both_{mxitersp}", limited("11", mxitersp))
    _, free_run = scenarios.run("limit_both_50", limited("11", 50))
    return model, limited_run.solves_per_step(), free_run.solves_per_step(), limited_run


def test_all_passes_bounded(scenarios):
    """Pumping and diversions (KOPTDV 11): at most one solve, one pass per
    diversion rank (at most one per diversion) and MXITERSP pumping passes
    per time step; the limit only ever removes passes, and in this scenario
    it does."""
    model, solves, free, _ = limit_runs(scenarios)
    n_div = len(model.diversions())
    assert solves.max() <= 1 + n_div + 2
    assert np.all(solves <= free)
    assert np.any(solves < free), "MXITERSP 2 never stopped a time step"


def test_reaching_mxitersp_is_reported(scenarios):
    """A time step that stops adjusting because it reached MXITERSP, not
    because supply met demand, is reported in the messages; a time step
    that stopped for any other reason is not."""
    _, solves, free, run = limit_runs(scenarios)
    _, free_run = scenarios.run("limit_both_50")
    logs = run.step_logs()
    warned = np.array(["MXITERSP" in log for log in logs])
    cut = solves < free
    assert cut.any()
    unreported = [int(i) + 1 for i in np.nonzero(cut & ~warned)[0]]
    assert not unreported, (f"{len(unreported)} of {cut.sum()} time steps stopped at MXITERSP "
                            f"without a message, e.g. steps {unreported[:5]}")
    false_alarms = [int(i) + 1 for i in np.nonzero(~cut & warned)[0]]
    assert not false_alarms, f"MXITERSP reported for steps it did not stop: {false_alarms[:5]}"
    assert not any("MXITERSP" in log for log in free_run.step_logs()),         "MXITERSP reported in the run whose limit (50) was never reached"


# ----------------------------------------------------------------------
# input checks
# ----------------------------------------------------------------------
def test_code_11_is_rejected(scenarios):
    """A SupplyAdjust.dat column coded 11 (adjust for ag and urban demand
    both) stops the run with a fatal error: no longer supported."""
    m = scenarios.model("code_11")
    m.set_end("10/05/1990_24:00")
    m.set_supply_adjust_flags(["11"] * len(m.supply_adjust_flags()))
    with pytest.raises(RuntimeError, match="no longer supported"):
        m.run()


# ----------------------------------------------------------------------
# 10. holding diversions short of stream flow (KOPTDV 110, 111)
# ----------------------------------------------------------------------
HOLD = "111"


def short_steps(run):
    """Time steps in which some diversion delivered less than required (by
    any amount: the hold acts on any shortage)."""
    return np.any(run["div_act"] < run["div_req"], axis=1)


@pytest.mark.parametrize("value", ["100", "101"])
def test_hold_needs_pumping_adjustment(scenarios, value):
    """A leading digit 1 (hold diversions while pumping is adjusted) is
    accepted only with pumping adjustment on (110, 111)."""
    m = scenarios.model(f"hold_{value}")
    m.set_end("10/05/1990_24:00")
    m.set_main("KOPTDV", value)
    with pytest.raises(RuntimeError, match="needs pumping adjustment"):
        m.run()


def test_hold_changes_nothing_until_a_diversion_is_short(scenarios):
    """KOPTDV 111 holds a diversion only after the diversion passes left it
    short of stream flow, and a held diversion stays short in the results.
    So every time step before the first one with a diversion shortage is
    identical to KOPTDV 11, and the run log says diversions are held."""
    _, both = scenarios.run("both", koptdv(ON))
    _, held = scenarios.run("held", koptdv(HOLD))
    short = short_steps(held)
    first = int(np.argmax(short)) if short.any() else len(short)
    for key in ("elem_req", "elem_act", "div_req", "div_act"):
        assert np.array_equal(held[key][:first], both[key][:first]), key
    assert "WERE HELD AT THEIR DELIVERIES" in held.log
    if not short.any():
        pytest.skip("no diversion was short of stream flow in this run")


def test_held_diversions_report_their_shortage(scenarios):
    """A held diversion's requirement is restored when adjustment ends, so
    the results report the shortage against the requirement set by the
    diversion passes: at the first short time step, the required
    diversions are exactly those of KOPTDV 11, whose pumping passes leave
    diversions alone, and the delivered ones are less."""
    _, both = scenarios.run("both", koptdv(ON))
    _, held = scenarios.run("held", koptdv(HOLD))
    short = short_steps(held)
    if not short.any():
        pytest.skip("no diversion was short of stream flow in this run")
    t = int(np.argmax(short))
    np.testing.assert_array_equal(held["div_req"][t], both["div_req"][t])
    assert np.any(held["div_act"][t] < held["div_req"][t])


def test_turning_adjustment_on_through_the_library_keeps_the_hold(scenarios):
    """IW_Model_TurnSupplyAdjustOnOff keeps holding diversions (KOPTDV
    111) while pumping adjustment is on: turning both adjustments on before
    the first time step changes nothing, so the run is identical to the
    KOPTDV 111 run, and differs from KOPTDV 11 (it used to drop the hold)."""
    _, both = scenarios.run("both", koptdv(ON))
    _, held = scenarios.run("held", koptdv(HOLD))
    _, toggled = scenarios.run("held_turned_on", koptdv(HOLD), supply_adjust={"1": [1, 1]})
    for key in ("elem_req", "elem_act", "div_req", "div_act"):
        assert np.array_equal(toggled[key], held[key]), key
    if all(np.array_equal(held[k], both[k]) for k in ("elem_req", "div_act")):
        pytest.skip("holding diversions changed nothing in this run")
