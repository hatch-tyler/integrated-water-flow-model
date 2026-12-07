"""Stream evaporation and the stream budget header in the v4.2 WSA stream.

The v4.2 WSA stream (Class_AppStream_v42_WSA.f90) has its own copies of the
v4.2 node balance, one for runs with a network (Simulate_UsingWSA) and one for
historical runs (Simulate_UsingHistFlows), and its own stream budget header
(PrepareStreamBudgetHeader). The WSA tests in test_wsa.py run without stream
evaporation and do not look at the budget files' HEC-DSS settings; these do.

The SampleModel's stream is converted to v4.2 and run for October 1990 through
the library, with stream evaporation at nodes 1 and 8 over surface areas read
from a file (stream.add_stream_evaporation_with_areas):

- node 1: 1e6 sq.ft., an evaporation far below the flow there;
- node 8: 1e12 sq.ft., a potential evaporation many times the flow reaching the
  node, so its evaporation is limited to that flow (MIN(rEvapPot, rInflow -
  rOutflow)) and the stream runs dry below it (nodes 8-11 carry only local
  inflows, none here).

What is checked:

- a WSA run whose networks output zero evaporates exactly as plain v4.2 (every
  output identical but the stream budgets, which have a WSA column, and those
  equal column by column); the limit at node 8 holds in it;
- a historical run limits node 8's evaporation to the flow out of node 7
  and evaporates at node 1 as plain v4.2 does;
- the stream reach and node budget files of the WSA stream give the HEC-DSS
  data type PER-CUM (1) for their records, as plain v4.2 does: the Budget
  program writes the stream budgets to HEC-DSS with this type
  (Class_Budget.f90, DSSOutput%iDataTypes).

Not tested: the clamp of the rating-table flow at zero in
Simulate_UsingHistFlows (``pState%Flow = MAX(pState%Flow, 0.0)``). A rating
table only gives a negative flow below the stream bed, which the Newton
iterations reach only in passing (a dry node on a rating table with a concave
first segment); the converged flows are the same with or without the clamp,
and the stream heads printed are recomputed from the flows
(AppStream_v42_ConvertFlowToElev), so no output shows it.
"""
import h5py
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import stream
from iwfm_harness import wsa as W

END = "10/31/1990_24:00"          # October 1990, daily
NDAYS = 31
CFS = 86400.0                     # cu.ft./day per cfs
WSA_NODES = {1: 17, 2: 5}         # WSA ID -> stream node ID (index = ID - 1)
HIST = {1: 300.0, 2: 800.0}       # historical flow (cfs) out of the WSA nodes of the historical run
HIST_NODES = {1: 16, 2: 5}
ET_COLUMN = 7
AREA_SMALL = 1.0e6                # sq.ft., node 1
AREA_HUGE = 1.0e12                # sq.ft., node 8: potential evaporation >> flow
BALANCE = 1e-5                    # reach budget discrepancy relative to its largest term
PER_CUM = 1                       # Budget_Parameters.f90 f_iPER_CUM


# ----------------------------------------------------------------------
# inputs
# ----------------------------------------------------------------------
def _evaporation(m):
    stream.write_time_series(m.sim / "Stream" / "StrmArea.dat", "STAR", 2, "1.0",
                             [("10/31/1990_24:00", [AREA_SMALL, AREA_HUGE])],
                             comment="stream surface areas")
    stream.add_stream_evaporation_with_areas(m, {1: ET_COLUMN, 8: ET_COLUMN}, {1: 1, 8: 2})


def _zero_wsa(m):
    """Two WSA nodes whose networks output zero (zero weights and bias)."""
    W.write_main(m.sim / W.WSA_MAIN, [(1, WSA_NODES[1], "WSA_R3"), (2, WSA_NODES[2], "WSA_R1")],
                 [W.Var(1, "season")], [(1, 1, None, []), (2, 1, None, [])], ann_file=W.ANN_FILE,
                 wsa_out=W.WSA_OUT, factor_out=1.0 / CFS, unit_out="CFS")
    W.write_ann(m.sim / W.ANN_FILE,
                [W.ANN(i, hidden=[], output=W.Layer([0], [0.0], [[0.0]]), conv=CFS) for i in (1, 2)],
                lambda i: [1])


def _historical(m):
    """Historical flows of 300 cfs out of node 16 and 800 cfs out of node 5."""
    W.write_main(m.sim / W.WSA_MAIN, [(1, HIST_NODES[1], "HIST_R2"), (2, HIST_NODES[2], "HIST_R1")],
                 [W.Var(1, "season")], [(1, 1, None, []), (2, 1, None, [])],
                 hist_file=W.HIST_FILE, wsa_out=W.WSA_OUT, factor_out=1.0 / CFS, unit_out="CFS",
                 hist_cols=[2, 1])
    rows = [(t, [HIST[2], HIST[1]]) for t in W.daily_stamps(10, 1, 1990, NDAYS + 5)]
    W.write_time_series(m.sim / W.HIST_FILE, rows, factor=CFS)


# ----------------------------------------------------------------------
# running
# ----------------------------------------------------------------------
def record(model):
    """Stream flows, evaporation and WSAs (cu.ft./day) after each time step."""
    out = {"flow": [], "evap": [], "wsa": []}
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        out["flow"].append(model.get_stream_flows())
        out["evap"].append(model.get_stream_evaporation())
        out["wsa"].append(model.get_stream_water_supply_available())
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return {k: np.asarray(v, dtype=float) for k, v in out.items()}


class Run:
    def __init__(self, m, rec):
        self.m, self.rec = m, rec

    @property
    def results(self):
        return self.m.dir / "Results"

    def budget(self, name, location):
        """(values, column headers) of a location of a budget HDF file."""
        with h5py.File(self.results / name, "r") as f:
            key = [k for k in f if k.startswith(location)][0]
            cols = [c.decode() for c in f["Attributes"].attrs["LocationData1%cFullColumnHeaders"]][1:]
            return f[key][()], cols

    def dss_data_types(self, name):
        with h5py.File(self.results / name, "r") as f:
            return [int(t) for t in f["Attributes"].attrs["DSSOutput%iDataTypes"]]


def _run(scenarios, name, setups, wsa):
    key = ("wsa_limits", name)
    if key not in scenarios.cache:
        m = scenarios.model(name)
        m.set_end(END)
        stream.convert_to_v42(m)
        for s in setups:
            s(m)
        scenarios.cache[key] = Run(m, m.run_api(record, wsa_file=W.WSA_MAIN if wsa else None))
    return scenarios.cache[key]


@pytest.fixture(scope="module")
def plain(scenarios):
    return _run(scenarios, "wsa_lim_plain", [_evaporation], wsa=False)


@pytest.fixture(scope="module")
def zero(scenarios):
    return _run(scenarios, "wsa_lim_zero", [_evaporation, _zero_wsa], wsa=True)


@pytest.fixture(scope="module")
def hist(scenarios):
    return _run(scenarios, "wsa_lim_hist", [_evaporation, _historical], wsa=True)


def _check_evaporation_limit(rec):
    """Node 1 evaporates, below its flow; node 8 evaporates exactly the flow out of
    node 7 (its only inflow) and passes on only a convergence remainder; no other node evaporates."""
    evap, flow = rec["evap"], rec["flow"]
    assert np.all(evap[:, 0] > 0) and np.all(evap[:, 0] < 1e-3 * flow[:, 0])
    assert np.all(flow[:, 6] > 100.0 * CFS)
    np.testing.assert_allclose(evap[:, 7], flow[:, 6], rtol=1e-12)
    # node 8's outflow is what the iterations leave (convergence), under 1 cu.ft./day
    assert np.all(flow[:, 7] >= 0.0) and np.all(flow[:, 7] < 1e-6 * flow[:, 6])
    others = [k for k in range(evap.shape[1]) if k not in (0, 7)]
    assert np.all(evap[:, others] == 0.0)


# ----------------------------------------------------------------------
# tests
# ----------------------------------------------------------------------
def test_plain_v42_limits_evaporation(plain):
    """The reference: plain v4.2 limits node 8's evaporation to the water there."""
    _check_evaporation_limit(plain.rec)


def test_zero_wsa_evaporates_as_plain_v42(plain, zero):
    """A WSA run (Simulate_UsingWSA) whose networks output zero evaporates as plain
    v4.2: the evaporation the library reports, every output but the stream
    budgets, and the stream budgets column by column are identical, and node
    8's evaporation is limited to its inflow. Without its own evaporation
    limit (rEvapAct = MIN(rEvapPot, rInflow - rOutflow)) the WSA stream would
    take out a value left from elsewhere, not node 1's and node 8's
    evaporation."""
    assert np.all(zero.rec["wsa"] == 0.0)
    _check_evaporation_limit(zero.rec)
    np.testing.assert_array_equal(zero.rec["evap"], plain.rec["evap"])
    np.testing.assert_array_equal(zero.rec["flow"], plain.rec["flow"])
    diffs = [d for d in h.output_differences(plain.results, zero.results)
             if not d.startswith(("StrmBud.hdf", "StrmNodeBud.hdf"))]
    assert not diffs, diffs
    for name, loc in (("StrmBud.hdf", "Reach1("), ("StrmNodeBud.hdf", "NODE 8"), ("StrmNodeBud.hdf", "NODE 1")):
        a, ca = plain.budget(name, loc)
        b, cb = zero.budget(name, loc)
        keep = [cb.index(c) for c in ca]
        np.testing.assert_array_equal(a, b[:, keep], err_msg=f"{name} {loc}")
    data, cols = zero.budget("StrmNodeBud.hdf", "NODE 8")
    evap = data[:, cols.index("Surface Evaporation (-)")]
    np.testing.assert_allclose(evap, zero.rec["evap"][:, 7], rtol=1e-12)


def test_historical_run_limits_evaporation(plain, hist):
    """A historical run (Simulate_UsingHistFlows) imposes 800 cfs out of node 5,
    which changes the flow reaching node 8: node 8 still evaporates exactly the
    flow out of node 7, node 1 (upstream of the WSA nodes) evaporates as in plain
    v4.2, and reach 1 balances."""
    _check_evaporation_limit(hist.rec)
    np.testing.assert_allclose(hist.rec["flow"][:, HIST_NODES[2] - 1], HIST[2] * CFS, rtol=1e-12)
    assert not np.allclose(hist.rec["flow"][:, 6], plain.rec["flow"][:, 6])
    np.testing.assert_array_equal(hist.rec["evap"][:, 0], plain.rec["evap"][:, 0])
    data, cols = hist.budget("StrmBud.hdf", "Reach1(")
    disc = data[:, cols.index("Discrepancy (=)")]
    assert np.abs(disc).max() < BALANCE * np.abs(data).max()


@pytest.mark.parametrize("name", ["StrmBud.hdf", "StrmNodeBud.hdf"])
def test_stream_budget_dss_data_type(plain, zero, hist, name):
    """The stream reach and node budget files the WSA stream writes give the
    data type of their HEC-DSS records as PER-CUM (f_iPER_CUM = 1), as plain v4.2
    does; the Budget program writes the stream budgets to HEC-DSS with it."""
    assert plain.dss_data_types(name) == [PER_CUM]
    assert zero.dss_data_types(name) == [PER_CUM]
    assert hist.dss_data_types(name) == [PER_CUM]
