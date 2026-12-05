"""Diversion and bypass options the SampleModel does not use
(Class_Diversion.f90, Class_Bypass.f90, Class_AppDiverBypass.f90,
SupplyDestinationConnector.f90).

The SampleModel's diversions (Simulation/Stream/DiverSpecs.dat) give spill
columns with zero fractions, have no maximum diversion (ICDVMAX 0) and deliver
to subregions, outside the model and an element group; its bypasses take a
column of the diversion data file (bypass 1, to outside the model) or a rating
table (bypass 2, to stream node 22), without recharge zones. Here:

- the older diversion specification layout without spill columns gives the
  same results as zero spill fractions;
- a diversion delivered to one element (destination type 2), to an element
  group listing that element twice, and to the subregion holding it;
- a maximum diversion caps the diversion read and scales its delivery;
- a bypass imported from outside the model (IA 0) into stream node 19 with
  recoverable and non-recoverable losses, the recoverable loss recharging
  element 211;
- bypass 1 delivered to the lake instead of outside;
- overwriting diversions and bypasses through the library
  (IW_Model_ReadTSData_Overwrite): zero, above the maximum, a bypass rate
  read from the data file, an imported bypass and a rating table bypass.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h

END = "11/30/1990_24:00"   # two months (the base model has no other recharge before April)
DIV_COL6 = 5               # index of Diversions.dat column 6 in the diversion data values


def _edit(path, pattern, repl, count=1):
    """re.sub on each non-comment line; exactly ``count`` lines must change."""
    lines = h._read(path)
    pat = re.compile(pattern)
    changed = 0
    for i, line in enumerate(lines):
        if h._is_comment(line):
            continue
        new = pat.sub(repl, line, count=1)
        if new != line:
            lines[i] = new
            changed += 1
    if changed != count:
        raise ValueError(f"{path}: pattern {pattern!r} changed {changed} lines, expected {count}")
    h._write(path, lines)


def _stream_file(m, name):
    return m.sim / "Stream" / name


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)


@pytest.fixture(scope="module")
def pywfm():
    import pywfm
    return pywfm


def _budget(pywfm, model, name):
    b = pywfm.IWFMBudget(str(model.dir / "Results" / name))
    try:
        return {n: b.get_values(i) for i, n in enumerate(b.get_location_names(), start=1)}
    finally:
        b.close_budget_file()


@pytest.fixture(scope="module")
def base(scenarios):
    return _run(scenarios, "divbyp_base", None)


# ----------------------------------------------------------------------
# diversion specifications
# ----------------------------------------------------------------------
def _no_spill_columns(m):
    """DiverSpecs.dat without ICOLSL FRACSL (14 numbers per diversion)."""
    path = _stream_file(m, "DiverSpecs.dat")
    lines = h._read(path)
    data = h._data_lines(lines)
    n = int(lines[data[0]].split()[0])
    for i in data[1:1 + n]:
        nums, rest = h._numbers(lines[i])
        assert len(nums) == 16 and float(nums[9]) == 0.0, lines[i]
        del nums[8:10]
        lines[i] = "    " + "    ".join(nums + rest) + "\n"
    h._write(path, lines)


def test_diversions_without_spill_columns(base, scenarios):
    """Diversion specifications in the layout without spill columns are read as
    diversions without spills: the SampleModel's spill fractions are zero, so
    every output is the same."""
    m, _ = _run(scenarios, "divbyp_no_spills", _no_spill_columns)
    diffs = h.output_differences(base[0].dir / "Results", m.dir / "Results")
    assert not diffs, "\n".join(diffs[:20])


# diversion 5 (from outside the model, column 5) delivers to element group 1 (50 elements
# from 211); supply adjustment, which cuts it to the rice demand (none before May), is off
def _no_adjustment(m):
    m.set_main("KOPTDV", "00")


def _diversion5_to(dest_type, dest):
    def setup(m):
        _no_adjustment(m)
        _edit(_stream_file(m, "DiverSpecs.dat"),
              r"^(\s*5(?:\s+\S+){9}\s+)6(\s+)1(\s)", rf"\g<1>{dest_type}\g<2>{dest}\3")
    return setup


def _group1_is_211_twice(m):
    """Element group 1 lists element 211 twice and nothing else."""
    _no_adjustment(m)
    path = _stream_file(m, "DiverSpecs.dat")
    lines = h._read(path)
    i = next(i for i in h._data_lines(lines) if re.match(r"^\s*1\s+50\s+211\s*$", lines[i]))
    j = i + 1
    while not h._is_comment(lines[j]) and lines[j].split() and len(lines[j].split()) == 1:
        j += 1
    assert j - i == 50, j - i
    lines[i:j] = ["     1           2         211\n", "                             211\n"]
    h._write(path, lines)


def _delivery(pywfm, model):
    """Diversion 5's actual delivery (DiverDetail), per day."""
    d = _budget(pywfm, model, "DiverDetail.hdf")["DIVERSION_5(SN0)"]
    col = [c for c in d.columns if c.startswith("Actual Delivery to")]
    assert len(col) == 1, list(d.columns)
    return col[0], d[col[0]].to_numpy()


def test_diversion_to_one_element(scenarios, pywfm):
    """Diversion 5 delivered to element 211 (destination type 2) or to an element
    group that lists element 211 twice (the duplicate is dropped) is the same
    delivery: the diversion detail names the destination, and the deliveries and
    the land and water use budget agree."""
    one, _ = _run(scenarios, "divbyp_div5_elem", _diversion5_to(2, 211))
    grp, _ = _run(scenarios, "divbyp_div5_group", _group1_is_211_twice)
    name1, d1 = _delivery(pywfm, one)
    name2, d2 = _delivery(pywfm, grp)
    assert name1 == "Actual Delivery to Element 211", name1
    assert name2 == "Actual Delivery to Element Group 1", name2
    assert d1.max() > 0
    np.testing.assert_allclose(d1, d2, rtol=1e-12)
    for k, v in _budget(pywfm, one, "LWU.hdf").items():
        w = _budget(pywfm, grp, "LWU.hdf")[k]
        np.testing.assert_allclose(v.drop(columns="Time").to_numpy(float),
                                   w.drop(columns="Time").to_numpy(float), rtol=1e-10, atol=1e-6, err_msg=k)


def test_diversion_to_subregion_of_an_element(scenarios, pywfm):
    """Delivered to subregion 2 (which holds element 211) instead, diversion 5's
    delivery is the subregion's."""
    m, _ = _run(scenarios, "divbyp_div5_subregion", _diversion5_to(4, 2))
    name, d = _delivery(pywfm, m)
    assert name == "Actual Delivery to Subregion 2", name
    assert d.max() > 0


def _max_diversion(m):
    """Diversion 1 limited to a quarter of column 6 (6 taf a month, so 1.5 taf,
    half of the 3 taf it reads)."""
    _edit(_stream_file(m, "DiverSpecs.dat"), r"^(\s*1\s+9\s+)0(\s+)0\.0(\s)", r"\g<1>6\g<2>0.25\3")


@pytest.fixture(scope="module")
def unadjusted(scenarios):
    return _run(scenarios, "divbyp_no_adjustment", _no_adjustment)


@pytest.fixture(scope="module")
def capped(scenarios):
    def setup(m):
        _no_adjustment(m)
        _max_diversion(m)
    return _run(scenarios, "divbyp_max_diversion", setup)


def test_maximum_diversion_caps_the_diversion_read(unadjusted, capped):
    """Diversion 1 reads 3 taf a month (column 1 x (0.01 + 0.01 + 0.98)); with
    its maximum a quarter of column 6 (6 taf) it is required 1.5 taf a month,
    the other diversions are unchanged (supply adjustment off)."""
    _, run = capped
    _, ref = unadjusted
    np.testing.assert_allclose(run["div_req"][:, 0], 0.25 * run["div_data"][:, DIV_COL6], rtol=1e-12)
    np.testing.assert_allclose(run["div_req"][:, 0], 0.5 * ref["div_req"][:, 0], rtol=1e-12)
    np.testing.assert_array_equal(run["div_req"][:, 1:], ref["div_req"][:, 1:])


def test_maximum_diversion_scales_the_delivery(unadjusted, capped, pywfm):
    """The delivery is scaled with the diversion: half of the delivery without
    the maximum."""
    def deli(m):
        d = _budget(pywfm, m, "DiverDetail.hdf")["DIVERSION_1(SN9)"]
        return d["Actual Delivery to Subregion 2"].to_numpy()
    np.testing.assert_allclose(deli(capped[0]), 0.5 * deli(unadjusted[0]), rtol=1e-12)


# ----------------------------------------------------------------------
# bypasses
# ----------------------------------------------------------------------
BYPASS3_RL, BYPASS3_NL = 0.1, 0.2


def _imported_bypass(m):
    """Bypass 3 from outside the model (IA 0) into stream node 19 at the rate of
    Diversions.dat column 6 (in the bypass file's units, FACTX/TUNITX do not
    apply), losing 10% to recharge at element 211 and 20% outside."""
    path = _stream_file(m, "BypassSpecs.dat")
    _edit(path, r"^(\s*)2(\s+/ NBYPS)", r"\g<1>3\2")
    lines = h._read(path)
    i = next(i for i in h._data_lines(lines) if lines[i].split()[:2] == ["2", "17"])
    lines.insert(i + 5, f"   3     0      1       19     6      {BYPASS3_RL}     {BYPASS3_NL}     Bypass3\n")
    j = next(i for i in h._data_lines(lines) if lines[i].split() == ["2", "0", "0", "0"])
    lines.insert(j + 1, "   3              1             211       1.0\n")
    h._write(path, lines)


def _bypass1_to_lake(m):
    _edit(_stream_file(m, "BypassSpecs.dat"), r"^(\s*1\s+13\s+)0(\s+)0(\s+6)", r"\g<1>3\g<2>1\3")


def bypass_report(model):
    """Step through the run; per step the bypass inflows at every stream node,
    the bypass outflows and the diversion data values. Also the bypasses'
    loss factors and their export and destination data, as indices
    (IW_Model_GetBypassExportDestinationData; pywfm reads an export node 0 as
    the last stream node)."""
    import ctypes
    n = ctypes.c_int(3)
    exp, typ, dst = (ctypes.c_int * 3)(), (ctypes.c_int * 3)(), (ctypes.c_int * 3)()
    stat = ctypes.c_int(0)
    model._call("IW_Model_GetBypassExportDestinationData", ctypes.byref(n), (ctypes.c_int * 3)(1, 2, 3),
                exp, typ, dst, ctypes.byref(stat))
    assert stat.value == 0
    ins, outs, data = [], [], []
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        ins.append(np.asarray(model.get_stream_bypass_inflows(), dtype=float))
        outs.append(np.asarray(model.get_bypass_outflows(), dtype=float))
        data.append(model.get_stream_diversion_data_values())
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return {"ins": np.array(ins), "outs": np.array(outs), "data": np.array(data),
            "ids": np.asarray(model.get_stream_node_ids()), "bypass_ids": np.asarray(model.get_bypass_ids()),
            "rl": np.array([model.get_bypass_recoverable_loss_factor(i) for i in (1, 2, 3)]),
            "nl": np.array([model.get_bypass_nonrecoverable_loss_factor(i) for i in (1, 2, 3)]),
            "exp": np.array(exp), "dest_type": np.array(typ), "dest": np.array(dst)}


@pytest.fixture(scope="module")
def imported(scenarios):
    m = scenarios.model("divbyp_imported_bypass")
    m.set_end(END)
    _imported_bypass(m)
    return m, m.run_api(bypass_report)


def test_imported_bypass_flows_into_its_stream_node(imported):
    """An imported bypass enters stream node 19 at its column's rate less its
    losses (70%); the library reports its export node as 0 and its loss
    factors as given."""
    _, r = imported
    node19 = list(r["ids"]).index(19)
    rate = r["data"][:, DIV_COL6]
    assert rate.min() > 0
    np.testing.assert_allclose(r["outs"][:, 2], rate, rtol=1e-12)
    np.testing.assert_allclose(r["ins"][:, node19], (1.0 - BYPASS3_RL - BYPASS3_NL) * rate, rtol=1e-12)
    np.testing.assert_array_equal(r["bypass_ids"], [1, 2, 3])
    np.testing.assert_allclose(r["rl"], [0.0, 0.0, BYPASS3_RL])
    np.testing.assert_allclose(r["nl"], [0.0, 0.1, BYPASS3_NL])
    idx = {int(i): k + 1 for k, i in enumerate(r["ids"])}          # stream node id -> index
    np.testing.assert_array_equal(r["exp"], [idx[13], idx[17], 0])
    np.testing.assert_array_equal(r["dest_type"], [0, 1, 1])       # outside, stream node, stream node
    np.testing.assert_array_equal(r["dest"][1:], [idx[22], idx[19]])


def test_imported_bypass_recoverable_loss_recharges(imported, pywfm):
    """The bypass's recoverable loss recharges the aquifer at element 211: the
    groundwater budget's recharge is the diversions' recoverable losses plus
    10% of the bypass (the SampleModel has no other recharge before April)."""
    m, r = imported
    gw = _budget(pywfm, m, "GW.hdf")["ENTIRE MODEL AREA"]["Recharge (+)"].to_numpy()
    div = sum(v["Recoverable Loss"].to_numpy() for v in _budget(pywfm, m, "DiverDetail.hdf").values())
    np.testing.assert_allclose(gw, div + BYPASS3_RL * r["data"][:, DIV_COL6], rtol=1e-10)


def test_bypass_to_lake(scenarios, pywfm):
    """Bypass 1 delivered to the lake: the lake budget's flow from bypasses is
    what reach 2 (where node 13 is) loses to bypasses."""
    m, _ = _run(scenarios, "divbyp_bypass_to_lake", _bypass1_to_lake)
    lake = _budget(pywfm, m, "LakeBud.hdf")["Lake1"]["Flow from Bypasses (+)"].to_numpy()
    reach = [v for k, v in _budget(pywfm, m, "StrmBud.hdf").items() if k.endswith("(REACH 2)")][0]
    out = reach["By-pass Flow (-)"].to_numpy()
    assert lake.max() > 0
    np.testing.assert_allclose(lake, np.abs(out), rtol=1e-12)


# ----------------------------------------------------------------------
# overwriting diversions and bypasses through the library
# ----------------------------------------------------------------------
# cu.ft. per day; bypass 1 below the flow reaching stream node 13 (about 1e5 in October)
OVERWRITE = {"div1": 0.0, "div2": 5.0e7, "byp1": 5.0e4, "byp2": 1.0e6, "byp3": 3.0e6}


def overwrite_report(model):
    """One step reading the time series with every bypass and diversions 1 and 2
    overwritten (values from ../overwrite.json), then the required diversions,
    bypass outflows and bypass inflows."""
    import json
    v = json.load(open("../overwrite.json"))
    model.advance_time()
    model.read_timeseries_data_overwrite(diversion_ids=[1, 2], diversions=[v["div1"], v["div2"]],
                                         bypass_ids=[1, 2, 3], bypasses=[v["byp1"], v["byp2"], v["byp3"]])
    req = model.get_stream_required_diversions()
    model.simulate_for_one_timestep()
    return {"req": req, "outs": np.asarray(model.get_bypass_outflows(), dtype=float),
            "ins": np.asarray(model.get_stream_bypass_inflows(), dtype=float),
            "ids": np.asarray(model.get_stream_node_ids())}


def test_overwrite_diversions_and_bypasses(scenarios):
    """Overwritten through the library: diversion 1 set to zero is required zero;
    diversion 2 set above its maximum (a quarter of column 6) is scaled down to
    it, with a warning; bypass 1 (rate from the data file) leaves at the rate
    given, bypass 2 (rating table) at the rate given whatever the flow, and the
    imported bypass 3 enters node 19 at the rate given less its losses."""
    import json
    m = scenarios.model("divbyp_overwrite")
    m.set_end(END)
    _imported_bypass(m)
    # bypass 3 on column 4: an overwritten bypass sets its data column, which bypass 1 reads too
    _edit(_stream_file(m, "BypassSpecs.dat"), r"^(\s*3\s+0\s+1\s+19\s+)6(\s)", r"\g<1>4\2")
    _edit(_stream_file(m, "DiverSpecs.dat"), r"^(\s*2\s+12\s+)0(\s+)0\.0(\s)", r"\g<1>6\g<2>0.25\3")
    (m.dir / "overwrite.json").write_text(json.dumps(OVERWRITE))
    r = m.run_api(overwrite_report)
    log = " ".join((m.dir / "runner.log").read_text(encoding="latin-1").split())
    days = 31.0
    cap = 0.25 * 6.0 * 43560000.0 / days      # column 6: 6 taf in October, per day
    assert r["req"][0] == 0.0
    np.testing.assert_allclose(r["req"][1], cap, rtol=1e-12)
    assert "Diversion rate at diversion ID 2 is larger than the maximum diversion rate!" in log
    np.testing.assert_allclose(r["outs"], [OVERWRITE["byp1"], OVERWRITE["byp2"], OVERWRITE["byp3"]], rtol=1e-12)
    node19 = list(r["ids"]).index(19)
    np.testing.assert_allclose(r["ins"][node19], (1.0 - BYPASS3_RL - BYPASS3_NL) * OVERWRITE["byp3"], rtol=1e-12)
