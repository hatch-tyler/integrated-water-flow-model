"""Stream component v5.0: storage routing with Manning's equation.

v5.0 (Class_AppStream_v50.f90, Class_StrmNode_v50.f90) solves, at every stream
node, a kinematic wave mass balance

    L/dt (A - A_prev) + Q - Q_upstream - inflows + outflows + seepage = 0

with the flow given by Manning's equation for a trapezoidal channel,
Q = A R^(2/3) S^(1/2) / n, and the stream-aquifer exchange computed by
Class_StrmGWConnector_v50.f90 with a wetted perimeter that grows with the stage.
v4.x has no channel storage and takes flow and stage from rating tables.

iwfm_harness.stream.convert_to_v50 writes the SampleModel's streams as v5.0 with a
rectangular channel 150 ft wide and n = 0.016517 s/m^(1/3): with the bed slope
between nodes (2 ft over 6561.6 ft), Manning's equation for that channel gives
every point of the SampleModel's rating tables (see its comments). So the v5.0
model is the v4.0 model plus channel storage and a stage-dependent wetted
perimeter, and the tests check:

- the water balance of every reach and budget node closes, and the stream-aquifer
  flows the stream budget reports are the ones the groundwater budget receives;
- the printed (flow, depth) pairs follow Manning's equation for the channel given,
  in two runs whose roughness differs by a factor of 2; with the bed slope as the
  drop over the distance between nodes this fails (a bug, see
  test_v50_flows_follow_mannings_equation_with_the_bed_slope);
- a rougher channel carries the same flow deeper;
- monthly reach outflows stay close to v4.0's (the storage and wetted perimeter
  are the only differences);
- the end-of-simulation flows file, zero-flow initial conditions given as flows,
  stream evaporation and the disconnection at the bottom of the stream bed.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import stream

END = "03/31/1991_24:00"   # six months: the wet season, irrigation starting
ROUGH_N = "0.033034"       # twice stream.MANNING_N
ET_COLUMN = 7              # ET.dat column used as the stream evaporation rate
SECONDS_PER_STEP = 86400.0  # the SampleModel's daily time step (UNITT 1DAY, checked)


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)[0]


def _v50(**kw):
    """Setup: streams as v5.0 (convert_to_v50 keywords), flows and depths printed."""
    def setup(m):
        stream.convert_to_v50(m, **kw)
        h.set_tagged_value(m.sim / "Stream" / stream.MAIN_FILE, "IHSQR", 2)
    return setup


@pytest.fixture(scope="module")
def v50(scenarios):
    return _run(scenarios, "strm_v50", _v50())


@pytest.fixture(scope="module")
def v50_rough(scenarios):
    return _run(scenarios, "strm_v50_rough", _v50(n=ROUGH_N))


@pytest.fixture(scope="module")
def v50_evap(scenarios):
    """v5.0 with stream evaporation (area = wetted perimeter x length) and the
    stream-aquifer connection broken at the bottom of the stream bed (INTRCTYPE 2)."""
    def setup(m):
        _v50(interaction_type=2)(m)
        stream.add_stream_evaporation(m, ET_COLUMN)
    return _run(scenarios, "strm_v50_evap_intrc2", setup)


@pytest.fixture(scope="module")
def pywfm():
    import pywfm
    return pywfm


def _budget(pywfm, model, name, **kw):
    """{location name: DataFrame} of a budget file, in the model's units (keywords
    for get_values, e.g. output_interval="1MON")."""
    b = pywfm.IWFMBudget(str(model.dir / "Results" / name))
    try:
        return {n: b.get_values(i, **kw) for i, n in enumerate(b.get_location_names(), start=1)}
    finally:
        b.close_budget_file()


def _stream_version(model):
    data = (model.dir / "Results" / "StrmBud.hdf").read_bytes()
    found = set(re.findall(rb"(\d\.\d+)-\d{4}\.\d+\.\d+", data))
    assert len(found) == 1, found
    return found.pop().decode()


def _hydrographs(model):
    """(flows, depths): time steps x stream nodes, from StrmHyd.out with IHSQR 2
    (every node, flows in cfs, depths in ft)."""
    main = model.sim / "Stream" / stream.MAIN_FILE
    assert h.get_tagged_value(model.main, "UNITT").upper() == "1DAY"
    assert h.get_tagged_value(main, "IHSQR") == "2"
    factq = float(h.get_tagged_value(main, "FACTVROU"))
    factl = float(h.get_tagged_value(main, "FACTLTOU"))
    rows = [[float(v) for v in line.split()[1:]]
            for line in (model.dir / "Results" / "StrmHyd.out").read_text(encoding="latin-1").splitlines()
            if line.strip() and line[0] != "*"]
    rows = np.array(rows)
    n = rows.shape[1] // 2
    return rows[:, :n] / factq / SECONDS_PER_STEP, rows[:, n:] / factl


def _manning_ratio(model, slope_of):
    """Printed flow over Manning's flow at the printed depth, at every node and time
    step with a depth of at least 0.5 ft (depths are printed to 0.01 ft):
    Q / (A R^(2/3) S^(1/2) FACTN^(1/3) / n) with S = slope_of(node)."""
    flows, depths = _hydrographs(model)
    channel = stream.v50_channel(model)
    nodes = sorted(channel)
    assert len(nodes) == flows.shape[1]
    out = []
    for j, node in enumerate(nodes):
        _, b0, s, n = channel[node]
        d = depths[:, j]
        wet = d >= 0.5
        area = d * (b0 + s * d)
        perim = b0 + 2.0 * d * np.sqrt(1.0 + s * s)
        q = area * (area / perim) ** (2.0 / 3.0) * np.sqrt(slope_of(node)) * float(stream.FACTN) ** (1.0 / 3.0) / n
        out.append(flows[wet, j] / q[wet])
    return np.concatenate(out)


def _bed_slopes(model):
    """{stream node: drop in bottom elevation over the distance to the upstream
    node's gw node}; the first node of a reach takes its second node's slope (as
    CompileDistanceLengthSlope does)."""
    channel = stream.v50_channel(model)
    reaches, gw = stream.reaches(model)
    ids, x, y = model.nodes()
    xy = {int(i): (a, b) for i, a, b in zip(ids, x, y)}
    slopes = {}
    for nodes in reaches:
        for a, b in zip(nodes[:-1], nodes[1:]):
            (xa, ya), (xb, yb) = xy[gw[a]], xy[gw[b]]
            slopes[b] = (channel[a][0] - channel[b][0]) / np.hypot(xa - xb, ya - yb)
        slopes[nodes[0]] = slopes[nodes[1]]
    return slopes


def _assert_budget_closes(tables, rtol, atol=1e-6):
    """Each step's discrepancy is within rtol of the step's largest flow term, plus
    atol times the largest term of the run (a node that is almost dry: a residual
    flow of a few cu.ft. a day at the convergence criterion is large against its
    other terms)."""
    bad = []
    for loc, v in tables.items():
        terms = v[[c for c in v.columns if c.endswith("(+)") or c.endswith("(-)")]].abs().to_numpy()
        scale = terms.max(axis=1)
        err = v["Discrepancy (=)"].abs().to_numpy()
        if np.any(err > rtol * scale + atol * scale.max()):
            i = int(np.argmax(err / (scale + 1e-30)))
            bad.append(f"{loc} step {i + 1}: discrepancy {err[i]:.6g}, largest term {scale[i]:.6g}")
    assert not bad, "; ".join(bad)


# ----------------------------------------------------------------------
# the run and its water balance
# ----------------------------------------------------------------------
def test_v50_runs_v50(v50):
    assert _stream_version(v50) == "5.0"


@pytest.mark.parametrize("name", ["StrmBud.hdf", "StrmNodeBud.hdf"])
def test_v50_stream_budgets_close(v50, v50_evap, pywfm, name):
    """Inflows - outflows - change in channel storage = 0 for every reach and budget
    node. v5.0 stores the storage change it solves for (StorChange) and the budget
    sums the flows of the same Newton iterate, so the discrepancy is what the last
    iterate leaves of the mass balance: small against the flows once the run has
    converged (the v4.0 SampleModel leaves up to ~4e-4 of the largest term). Where
    seepage takes all the water a node receives, the node's outflow should be zero
    and Newton's method approaches zero depth only geometrically (Q ~ depth^(5/3)),
    so a few cu.ft. a day remain as discrepancy (1e-6 of the run's largest term)."""
    for model in (v50, v50_evap):
        _assert_budget_closes(_budget(pywfm, model, name), rtol=1e-3)


def test_v50_storage_change_is_tracked(v50, pywfm):
    """The channel starts empty (zero depth): on the first day every reach puts water
    into storage, and the storage changes over the run add up to the water held in the
    channel at the end, which must be positive."""
    reaches = _budget(pywfm, v50, "StrmBud.hdf")
    for loc, v in reaches.items():
        stor = v["Change in Storage (-)"].to_numpy()
        assert stor[0] > 0, loc
        assert stor.sum() > 0, loc


def test_v50_stream_gw_flows_reach_the_aquifer(v50, v50_evap, pywfm):
    """Every stream node's stream-aquifer flow (Class_StrmGWConnector_v50.f90, fraction
    for gw 1) goes to its gw node: the stream budget's gains from groundwater, summed
    over reaches, are the groundwater budget's gain from streams with the sign
    reversed."""
    for model in (v50, v50_evap):
        reaches = _budget(pywfm, model, "StrmBud.hdf")
        gw = _budget(pywfm, model, "GW.hdf")["ENTIRE MODEL AREA"]["Gain from Stream (+)"].to_numpy()
        strm = sum(v["Gain from GW_Inside Model (+)"].to_numpy() for v in reaches.values())
        np.testing.assert_allclose(-strm, gw, rtol=1e-9, atol=1e-3)


# ----------------------------------------------------------------------
# Manning's equation and roughness
# ----------------------------------------------------------------------
def test_v50_flows_follow_mannings_equation(v50, v50_rough):
    """Printed flows are Manning's equation at the printed depth, for the channel
    width, side slope and roughness given, up to one constant: in both runs (n and
    2n) every ratio Q / (A R^(2/3) S^(1/2) / n) is the same within 3% (the depths are
    printed to 0.01 ft and the flows belong to the last Newton iterate, the depths to
    the update after it). The constant is the square root of the slope IWFM uses
    over the slope taken here (see the next test)."""
    slopes = _bed_slopes(v50)
    ratios = np.concatenate([_manning_ratio(m, slopes.__getitem__) for m in (v50, v50_rough)])
    assert ratios.size > 1000
    mid = np.median(ratios)
    assert np.all(np.abs(ratios / mid - 1.0) < 0.03), (ratios.min(), mid, ratios.max())


def test_v50_flows_follow_mannings_equation_with_the_bed_slope(v50):
    """Manning's equation uses the bed slope: the drop in bottom elevation between
    neighbouring nodes over the distance between them (2 ft over 6561.6 ft here, the
    slope the SampleModel's rating tables were computed with). The printed flows must
    then be Manning's flow at the printed depth, within 3%."""
    ratios = _manning_ratio(v50, _bed_slopes(v50).__getitem__)
    assert np.all(np.abs(ratios - 1.0) < 0.03), (ratios.min(), np.median(ratios), ratios.max())


def test_v50_rougher_channel_is_deeper(v50, v50_rough):
    """Doubling Manning's n halves the flow a depth carries, so where the two runs
    carry the same flow (within 5%) the rougher channel must be deeper (by about
    2^(3/5) for a wide channel). The first month is left out: the wave filling the
    empty channel travels more slowly in the rougher one, so downstream nodes are
    still shallower there for a while."""
    qa, da = _hydrographs(v50)
    qb, db = _hydrographs(v50_rough)
    same = (da >= 0.1) & (np.abs(qb - qa) <= 0.05 * qa)
    same[:31] = False
    assert same.sum() > 1000
    assert np.all(db[same] > da[same]), np.argwhere(same & (db <= da))[:10].tolist()


# ----------------------------------------------------------------------
# against v4.0
# ----------------------------------------------------------------------
def test_v50_monthly_outflows_close_to_v40(v50, scenarios, pywfm):
    """The v5.0 channel is the v4.0 rating table (Manning's equation for the same
    channel), so v5.0 differs from v4.0 by the channel storage and by stream-aquifer
    flows that follow a different stage and a wetted perimeter growing with it. Over
    a month the storage change is at most the water in the channel, about 1% of a
    month's outflow here (depths of a few ft, 150 ft wide, 23 x 6561.6 ft); the
    stream-aquifer flows are at most ~10% of a reach's outflow and differ from v4.0's
    by up to ~30%. So every reach's monthly outflow must be within 5% of v4.0's."""
    v40 = _run(scenarios, "strm_v40", None)
    a = _budget(pywfm, v40, "StrmBud.hdf", output_interval="1MON")
    b = _budget(pywfm, v50, "StrmBud.hdf", output_interval="1MON")
    for loc in a:
        x = a[loc]["Downstream Outflow (-)"].to_numpy()
        y = b[loc]["Downstream Outflow (-)"].to_numpy()
        np.testing.assert_allclose(y, x, rtol=0.05, err_msg=loc)


# ----------------------------------------------------------------------
# input and output options
# ----------------------------------------------------------------------
def test_v50_final_flows_file(v50, pywfm):
    """FNSTRMFL holds the flows at the end of the run as v5.0 initial conditions
    (ICTYPE 1, flows in the simulation time unit): for the budget nodes, the last
    step's outflow in the stream node budget, to the 3 decimals printed."""
    text = (v50.dir / "Results" / "FinalStrmFlow.out").read_text(encoding="latin-1")
    assert re.search(r"^\s*1\s+/ ICTYPE", text, re.M)
    assert re.search(r"^\s*1DAY\s+/ TUNITQ", text, re.M)
    final = {int(m.group(1)): float(m.group(2))
             for m in re.finditer(r"^\s*(\d+)\s+(-?\d+\.\d+)\s*$", text, re.M)}
    assert len(final) == 23
    for loc, v in _budget(pywfm, v50, "StrmNodeBud.hdf").items():
        node = int(loc.split()[-1])
        assert final[node] == pytest.approx(v["Downstream Outflow (-)"].iloc[-1], abs=6e-4), loc


def test_v50_initial_flows_of_zero_are_an_empty_channel(v50, scenarios):
    """Initial conditions as flows (ICTYPE 1) of zero put every stream head at the
    bed (AppStream_v50_SetDynamicComponent, StrmNode_v50 Head), which is what initial
    depths of zero do: every output must be the same."""
    q0 = _run(scenarios, "strm_v50_ic_flows",
              _v50(ic_type=1, ic_tunit="1DAY", ic_values="0.0"))
    diffs = h.output_differences(v50.dir / "Results", q0.dir / "Results")
    assert not diffs, "outputs differ:\n" + "\n".join(diffs[:20])


def test_v50_stream_evaporation(v50_evap, pywfm):
    """With an evaporation rate, v5.0 evaporates from the wetted perimeter x length
    of every wet node: each reach reports evaporation, never negative, and on some
    days positive (the reach budgets also close, test_v50_stream_budgets_close)."""
    for loc, v in _budget(pywfm, v50_evap, "StrmBud.hdf").items():
        e = v["Surface Evaporation (-)"].to_numpy()
        assert np.all(e >= 0), loc
        assert e.max() > 0, loc
