"""Stream inputs the SampleModel writes one way, written the other ways IWFM
reads (Class_StrmInflow.f90, Class_StrmEvap.f90, StrmHydrograph.f90,
Class_Diversion.f90, Class_Bypass.f90, Class_StrmReach.f90):

- stream inflows listed by stream node only (the layout before inflow IDs),
  with an inflow column at no stream node (0);
- no diversions and no bypasses;
- stream evaporation over surface areas read from a time series file, in every
  stream version;
- stream hydrographs of depths, and of flows and depths, to text and DSS files,
  read back through a model loaded for inquiry; none, or no output file;
- a bypass from a reach that the stream network routes after the reach it
  feeds: the reaches are reordered so the bypass is routed first, and the
  receiving node counts as downstream of the bypass's source.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import stream

END = "10/31/1990_24:00"   # one month


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)


def _edit(path, pattern, repl, count=1):
    lines = h._read(path)
    pat = re.compile(pattern)
    changed = 0
    for i, line in enumerate(lines):
        if not h._is_comment(line):
            new = pat.sub(repl, line, count=1)
            changed += new != line
            lines[i] = new
    if changed != count:
        raise ValueError(f"{path}: pattern {pattern!r} changed {changed} lines, expected {count}")
    h._write(path, lines)


def _stream_file(m, name):
    return m.sim / "Stream" / name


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
    return _run(scenarios, "svar_base", None)[0]


# ----------------------------------------------------------------------
# stream inflows by stream node only; no diversions and bypasses
# ----------------------------------------------------------------------
def _inflows_by_node(m):
    """StreamInflow.dat lists stream nodes only (no inflow IDs), with a second
    column of 500 cfs at stream node 0 (nowhere)."""
    path = _stream_file(m, "StreamInflow.dat")
    _edit(path, r"^(\s*)1(\s+/ NCOLSTRM)", r"\g<1>2\2")
    _edit(path, r"^(\s*)1\s+1\s*$", r"\g<1>1\n\g<1>0\n")
    _edit(path, r"^(\s*09/30/2100_24:00\s+1000\.0)\s*$", r"\1    500.0\n")


def test_inflows_listed_by_stream_node(base, scenarios):
    """Inflows listed by stream node alone are numbered in order; an inflow at
    stream node 0 enters nowhere: the results are the SampleModel's."""
    m, _ = _run(scenarios, "svar_inflows_by_node", _inflows_by_node)
    diffs = h.output_differences(base.dir / "Results", m.dir / "Results")
    assert not diffs, "\n".join(diffs[:20])


def _no_diversions_or_bypasses(m):
    """NRDV 0 (the rest of the file is not read) and NBYPS 0."""
    for name, tag in (("DiverSpecs.dat", "NRDV"), ("BypassSpecs.dat", "NBYPS")):
        path = _stream_file(m, name)
        lines = h._read(path)
        i = next(i for i in h._data_lines(lines) if re.search(rf"/\s*{tag}\b", lines[i]))
        h._write(path, lines[:i] + [f"     0                         / {tag}\n"])


def test_no_diversions_or_bypasses(scenarios, pywfm):
    """Without diversions and bypasses no stream reach diverts or bypasses
    anything."""
    m, run = _run(scenarios, "svar_no_diversions", _no_diversions_or_bypasses)
    assert run.n_steps == 31
    for name, v in _budget(pywfm, m, "StrmBud.hdf").items():
        assert not v["Diversion (-)"].to_numpy().any(), name
        assert not v["By-pass Flow (-)"].to_numpy().any(), name


# ----------------------------------------------------------------------
# stream evaporation from surface areas, every version
# ----------------------------------------------------------------------
AREA = 1.0e6               # sq.ft.
ET_COLUMN = 7
CONVERT = {"4.0": None, "4.1": stream.convert_to_v41, "4.2": stream.convert_to_v42,
           "4.21": stream.convert_to_v421, "5.0": stream.convert_to_v50}


def _evaporation_with_areas(convert):
    """Evaporation at stream nodes 1 and 8 over the areas of columns 1 and 2 of
    StrmArea.dat (monthly): in October AREA and twice that, in November three
    times AREA and twice AREA."""
    def setup(m):
        if convert is not None:
            convert(m)
        stream.write_time_series(m.sim / "Stream" / "StrmArea.dat", "STAR", 2, "1.0",
                                 [("10/31/1990_24:00", [AREA, 2 * AREA]),
                                  ("11/30/1990_24:00", [3 * AREA, 2 * AREA])],
                                 comment="stream surface areas")
        stream.add_stream_evaporation_with_areas(m, {1: ET_COLUMN, 8: ET_COLUMN}, {1: 1, 8: 2})
    return setup


@pytest.mark.parametrize("version", list(CONVERT))
def test_evaporation_over_surface_areas(scenarios, pywfm, version):
    """Evaporation is the ET rate times the area read, the same ET column at
    nodes 1 and 8: node 8 evaporates twice as much as node 1 in October (twice
    the area) and two thirds of it in November (the areas of the second
    record); no other node evaporates."""
    m, _ = scenarios.run(f"svar_evap_areas_{version}", setup=_evaporation_with_areas(CONVERT[version]),
                         end="11/30/1990_24:00")
    nodes = _budget(pywfm, m, "StrmNodeBud.hdf")
    e1 = nodes["NODE 1"]["Surface Evaporation (-)"].to_numpy()
    e8 = nodes["NODE 8"]["Surface Evaporation (-)"].to_numpy()
    assert len(e1) == 61 and e1.min() > 0
    np.testing.assert_allclose(e8[:31], 2.0 * e1[:31], rtol=1e-12)
    np.testing.assert_allclose(e8[31:], 2.0 / 3.0 * e1[31:], rtol=1e-12)
    assert not nodes["NODE 19"]["Surface Evaporation (-)"].to_numpy().any()


# ----------------------------------------------------------------------
# stream hydrographs
# ----------------------------------------------------------------------
def hydrograph_report(model):
    """Stream hydrograph 1 (stream node 1) with unit factors 1 and 2."""
    out = {"n": np.array(model.get_n_stream_hydrographs())}
    if int(out["n"]) == 0:
        return out
    for lt, vl in ((1.0, 1.0), (2.0, 1.0), (1.0, 2.0)):
        _, v = model.get_stream_hydrograph(1, length_conversion_factor=lt, volume_conversion_factor=vl)
        out[f"hyd_{lt}_{vl}"] = np.asarray(v, dtype=float)
    return out


def _hydrographs(ihsqr, out_file=None):
    def setup(m):
        h.set_tagged_value(_stream_file(m, stream.MAIN_FILE), "IHSQR", ihsqr)
        if out_file is not None:
            h.set_tagged_value(_stream_file(m, stream.MAIN_FILE), "STHYDOUTFL", out_file)
            # a DSS data unit has at most 8 characters ("ac.ft./day" is refused)
            h.set_tagged_value(_stream_file(m, stream.MAIN_FILE), "UNITVROU", "AF/DAY")
    return setup


def _printed(model, column, factor_tag):
    """Column ``column`` of StrmHyd.out in model units (FACTVROU or FACTLTOU undone)."""
    fact = float(h.get_tagged_value(_stream_file(model, stream.MAIN_FILE), factor_tag))
    rows = [[float(v) for v in line.split()[1:]]
            for line in (model.dir / "Results" / "StrmHyd.out").read_text(encoding="latin-1").splitlines()
            if line.strip() and line[0] != "*"]
    return np.array(rows)[:, column] / fact


@pytest.fixture(scope="module")
def hydrographs(scenarios):
    out = {}
    for name, setup in (("flow", _hydrographs(0)), ("depth", _hydrographs(1)), ("both", _hydrographs(2)),
                        ("both_dss", _hydrographs(2, "..\\Results\\StrmHyd.dss"))):
        m, _ = _run(scenarios, f"svar_hyd_{name}", setup)
        out[name] = (m, m.run_api(hydrograph_report, inquiry=True))
    return out


def test_flow_hydrographs(hydrographs):
    """IHSQR 0: flows, scaled by the volume factor, as printed."""
    m, r = hydrographs["flow"]
    np.testing.assert_allclose(r["hyd_1.0_2.0"], 2.0 * r["hyd_1.0_1.0"], rtol=1e-14)
    np.testing.assert_array_equal(r["hyd_2.0_1.0"], r["hyd_1.0_1.0"])
    np.testing.assert_allclose(r["hyd_1.0_1.0"], _printed(m, 0, "FACTVROU"), rtol=1e-6)


def test_depth_hydrographs(hydrographs):
    """IHSQR 1: flow depths, scaled by the length factor, as printed."""
    m, r = hydrographs["depth"]
    np.testing.assert_allclose(r["hyd_2.0_1.0"], 2.0 * r["hyd_1.0_1.0"], rtol=1e-14)
    np.testing.assert_array_equal(r["hyd_1.0_2.0"], r["hyd_1.0_1.0"])
    np.testing.assert_allclose(r["hyd_1.0_1.0"], _printed(m, 0, "FACTLTOU"), atol=0.006)


@pytest.mark.parametrize("name", ["both", "both_dss"])
def test_flow_and_depth_hydrographs(hydrographs, name):
    """IHSQR 2 prints flows and then depths; hydrograph 1 read back is the flow
    at stream node 1 (a volume, scaled by the volume factor), to a text or a DSS
    file alike."""
    _, flow = hydrographs["flow"]
    _, r = hydrographs[name]
    # (DSS keeps single precision)
    np.testing.assert_allclose(r["hyd_1.0_1.0"], flow["hyd_1.0_1.0"], rtol=1e-6 if name == "both" else 1e-5)
    np.testing.assert_allclose(r["hyd_1.0_2.0"], 2.0 * r["hyd_1.0_1.0"], rtol=1e-14)
    np.testing.assert_array_equal(r["hyd_2.0_1.0"], r["hyd_1.0_1.0"])


def hydrograph_count(model):
    return {"n": np.array(model.get_n_stream_hydrographs())}


@pytest.mark.parametrize("name", ["none", "no_file"])
def test_no_stream_hydrographs(scenarios, name):
    """No hydrographs (NOUTR 0), or hydrographs listed without an output file:
    the model has none."""
    m = scenarios.model(f"svar_hyd_{name}")
    m.set_end(END)
    main = _stream_file(m, stream.MAIN_FILE)
    if name == "none":
        h.set_tagged_value(main, "NOUTR", 0)
        lines = h._read(main)
        lines = [line for line in lines if not re.match(r"^\s*\d+\s+StrmHyd_\d+\s*$", line)]
        h._write(main, lines)
    else:
        lines = h._read(main)
        i = next(i for i, line in enumerate(lines) if "/ STHYDOUTFL" in line and not h._is_comment(line))
        lines[i] = "                                  / STHYDOUTFL\n"
        h._write(main, lines)
    r = m.run_api(hydrograph_count)
    assert int(r["n"]) == 0
    if name == "no_file":
        log = " ".join((m.dir / "runner.log").read_text(encoding="latin-1").split())
        assert "Stream hydrograph printing is suppressed because an output file name is not specified!" in log


def budget_names(model):
    return {"names": np.array([str(n) for n in model.get_budget_list()["name"]])}


def test_no_stream_node_budget(scenarios):
    """NBUDR 0: no stream node budget among the model's budgets."""
    m = scenarios.model("svar_no_node_budget")
    m.set_end(END)
    main = _stream_file(m, stream.MAIN_FILE)
    h.set_tagged_value(main, "NBUDR", 0)
    lines = [line for line in h._read(main) if not re.match(r"^\s*(1|8|19)\s*$", line)]
    h._write(main, lines)
    names = list(m.run_api(budget_names)["names"])
    assert "Stream reach budget" in names and "Stream node budget" not in names, names


# ----------------------------------------------------------------------
# a bypass that makes the reaches route in another order
# ----------------------------------------------------------------------
def _bypass_reach1_to_node12(m):
    """Bypass 1 takes column 6 from stream node 5 (reach 1, which flows into the
    lake and is routed last) to stream node 12 (reach 2, routed first)."""
    _edit(_stream_file(m, "BypassSpecs.dat"), r"^(\s*1\s+)13(\s+)0(\s+)0(\s+6)", r"\g<1>5\g<2>1\g<3>12\4")


def bypass_routing(model):
    ids = list(np.asarray(model.get_stream_node_ids()))
    up = {f"{a}_{b}": model.is_stream_upstream_node(a, b) for a, b in ((1, 12), (1, 20), (12, 1), (20, 1), (5, 4))}
    ins, outs = [], []
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        ins.append(np.asarray(model.get_stream_bypass_inflows(), dtype=float)[ids.index(12)])
        outs.append(np.asarray(model.get_bypass_outflows(), dtype=float)[0])
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return {"ins": np.array(ins), "outs": np.array(outs), **{k: np.array(bool(v)) for k, v in up.items()}}


def test_bypass_into_a_reach_routed_earlier(scenarios):
    """A bypass from reach 1 into reach 2 (routed before reach 1 by the network
    alone) delivers the same step what it takes; stream node 1 is then upstream
    of node 12 and, through reach 2, of node 20, not the other way."""
    m = scenarios.model("svar_bypass_reorder")
    m.set_end(END)
    _bypass_reach1_to_node12(m)
    r = m.run_api(bypass_routing)
    assert r["outs"].min() > 0
    np.testing.assert_allclose(r["ins"], r["outs"], rtol=1e-12)
    assert bool(r["1_12"]) and bool(r["1_20"])
    assert not bool(r["12_1"]) and not bool(r["20_1"]) and not bool(r["5_4"])
