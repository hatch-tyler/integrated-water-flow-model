"""Water supply adjustments (WSA): the v4.2 WSA stream and its neural network.

A WSA file given with the simulation main file (IW_Model_WSA_New; the
Simulation program's second argument) makes the v4.2 stream component add a
water supply adjustment to the net inflow of the stream nodes it lists
(Class_AppStream_v42_WSA.f90), computed by WSA_ANN.f90 from an artificial
neural network of aggregated model variables, or, in a historical run, as the
historical flow minus the simulated flow. iwfm_harness/wsa.py writes the
inputs (format in its docstring) and evaluates the networks in Python.

The SampleModel's stream is converted to v4.2 (iwfm_harness.stream) and run
for October 1990, through the library without a PreProcessor binary file (the
path IW_Model_WSA_New takes for a model nobody has preprocessed) and through
the Simulation program after PreProcessor.

What is checked:

- ANN run: every aggregated input variable the WSA run prints is the model
  quantity it names (generic time series times its factor, the season
  constant, stream inflows, runoff, return flows, gain from groundwater,
  diversions and bypasses, element areas, ...), and every printed WSA is the
  network's output for the printed inputs (two networks: two hidden layers
  with sigmoid, ReLU and linear neurons and scaling of inputs and output; a
  linear one without scaling). The WSA the stream applied (IW_Model_GetStrmWSAs)
  is the printed one, at the WSA nodes only, and the stream reach budget
  carries it in its "Water Supply Adjustment" column and still balances.
- A network that outputs zero leaves the simulation exactly as plain v4.2;
  constant WSAs add to the stream (positive) or take out at most the node's
  net inflow (negative).
- A WSA file without historical flows or a network only prints its variables:
  the stream is plain v4.2 (a year, monthly, so every season is printed).
- Historical run: the flow out of each WSA node is the historical flow and
  the WSA is that minus the flow simulated there.
- The Simulation program with the WSA file as second argument writes the
  same WSAs (to HEC-DSS) as the library.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import stream
from iwfm_harness import wsa as W

END = "10/31/1990_24:00"          # October 1990, daily
NDAYS = 31
CFS = 86400.0                     # cu.ft./day per cfs
WSA_NODES = {1: 17, 2: 5}         # WSA ID -> stream node ID (index = ID - 1 in the SampleModel)
BUDGET_WSA_COL, BUDGET_DISCREPANCY_COL = 16, 17   # StrmBud.hdf columns (after Time)
LAKE_ELEMENTS = [169, 170, 171, 188, 189, 190, 207, 208, 209, 210]   # Preprocessor/Lake.dat: no land use
BALANCE = 1e-5                    # reach budget discrepancy relative to its largest term (convergence)


# ----------------------------------------------------------------------
# inputs
# ----------------------------------------------------------------------
def _generic_rows(n=NDAYS + 5):
    """Generic time series: column 1 = 1, 2, 3, ... per day; column 2 = 100 - day."""
    return [(t, [k + 1.0, 100.0 - k]) for k, t in enumerate(W.daily_stamps(10, 1, 1990, n))]


# Variables of the ANN run. WSA 1 uses those that do not change during a time
# step's iterations (so the WSA the stream applied is the printed one exactly);
# WSA 2 the stream, root zone and groundwater flows.
ANN_VARS = [
    W.Var(1, "generic", 2.0, "TAF", column=1),
    W.Var(2, "season"),
    W.Var(3, "precip", 1e-6, "MCF"),
    W.Var(4, "ag_urb_area", 1e-8, "HMSF"),
    W.Var(5, "nvrv_area", 1e-8, "HMSF"),
    W.Var(6, "runoff", 1e-4, "TCF"),
    W.Var(7, "return_flow", 1e-4, "TCF"),
    W.Var(8, "pond_drain", 1e-4, "TCF"),
    W.Var(9, "gain_from_gw", 1e-6, "MCF"),
    W.Var(10, "diversion_net_bypass", 1e-6, "MCF"),
    W.Var(11, "deep_perc_recharge", 1e-6, "MCF"),
    W.Var(12, "pumping", 1e-6, "MCF"),
    W.Var(13, "eta", 1e-6, "MCF"),
    W.Var(14, "surface_inflow", 1e-6, "MCF"),
    W.Var(15, "generic", factor=None, column=2),  # neither factor (1.0) nor unit given
]
ANN_AGGREGATION = [
    # WSA 1: iteration-independent variables
    (1, 1, None, []),
    (1, 2, None, []),
    (1, 3, W.LOC_SUBREGION, [1]),
    (1, 4, W.LOC_SUBREGION, [1]),
    (1, 5, W.LOC_SUBREGION, [1]),
    (1, 15, W.LOC_NODE, [1, 2]),                 # locations are not used for generic variables
    # WSA 2: flows (a variable listed twice is summed)
    (2, 3, W.LOC_ELEMENT, [1, 2, 3]),
    (2, 6, W.LOC_STRM_REACH, [3]),
    (2, 7, W.LOC_STRM_NODE, [11, 12, 13, 14, 15, 16]),
    (2, 8, W.LOC_STRM_REACH, [1]),
    (2, 9, W.LOC_STRM_REACH, [1]),
    (2, 10, W.LOC_STRM_NODE, [9, 12, 13, 17]),
    (2, 11, W.LOC_SUBREGION, [2]),
    (2, 12, W.LOC_SUBREGION, [2]),
    (2, 12, W.LOC_ELEMENT, [1, 2]),
    (2, 13, W.LOC_ELEMENT, [5, 6, 7]),
    (2, 14, W.LOC_STRM_NODE, [1, 2, 3]),
    (2, 14, W.LOC_STRM_NODE, [17, 18]),
]
WSA1_VARS = [1, 2, 3, 4, 5, 15]
WSA2_VARS = [3, 6, 7, 8, 9, 10, 11, 12, 13, 14]

ANN1 = W.ANN(
    1,
    hidden=[W.Layer([2, 1, 0], [0.1, -0.2, 0.3],
                    [[0.5, -0.4, 0.3, 0.2, -0.1, 0.6],
                     [-0.3, 0.2, 0.1, 0.4, 0.5, -0.2],
                     [0.2, 0.1, -0.5, 0.3, 0.1, 0.4]]),
            W.Layer([1, 2], [0.05, -0.1], [[0.7, -0.6, 0.5], [0.3, 0.8, -0.4]])],
    output=W.Layer([0], [0.1], [[0.6, 0.5]]),
    conv=CFS, out_min=0.0, out_max=200.0,
    scaling={1: (0.0, 100.0), 2: (400.0, 500.0), 3: (0.0, 200.0), 4: (0.0, 100.0),
             5: (0.0, 100.0), 15: (0.0, 100.0)})
ANN2 = W.ANN(
    2, hidden=[],
    output=W.Layer([0], [5.0], [[0.01, 0.002, 0.003, 0.004, -0.001, 0.005, 0.002, -0.001, 0.001, 0.0005]]),
    conv=CFS)                                 # no scaling: the output is the linear sum (cfs)


def _ann_order(wsa_id):
    return WSA1_VARS if wsa_id == 1 else WSA2_VARS


def write_ann_inputs(m, var_out=W.VAR_OUT, wsa_out=W.WSA_OUT):
    W.write_main(m.sim / W.WSA_MAIN, [(1, WSA_NODES[1], "WSA_R3"), (2, WSA_NODES[2], "WSA_R1")],
                 ANN_VARS, ANN_AGGREGATION, ann_file=W.ANN_FILE, generic_file=W.GEN_FILE,
                 var_out=var_out, wsa_out=wsa_out, factor_out=1.0 / CFS, unit_out="CFS")
    W.write_ann(m.sim / W.ANN_FILE, [ANN2, ANN1], _ann_order)     # listed in reverse order
    W.write_time_series(m.sim / W.GEN_FILE, _generic_rows())


def _constant_anns(values):
    """WSA networks with zero weights: output = bias (cfs), no scaling; one season input."""
    return [W.ANN(i, hidden=[], output=W.Layer([0], [v], [[0.0]]), conv=CFS) for i, v in values.items()]


def write_constant_inputs(m, values):
    W.write_main(m.sim / W.WSA_MAIN, [(1, WSA_NODES[1], "WSA_R3"), (2, WSA_NODES[2], "WSA_R1")],
                 [W.Var(1, "season")], [(1, 1, None, []), (2, 1, None, [])], ann_file=W.ANN_FILE,
                 wsa_out=W.WSA_OUT, factor_out=1.0 / CFS, unit_out="CFS")
    W.write_ann(m.sim / W.ANN_FILE, _constant_anns(values), lambda i: [1])


# ----------------------------------------------------------------------
# running
# ----------------------------------------------------------------------
def record(model):
    """Step through the run recording what the library reports after each step."""
    div_ids = list(model.get_diversion_ids())
    keys = ("wsa", "flow", "runoff", "return", "gain_gw", "trib", "net_bypass", "div")
    out = {k: [] for k in keys}
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        out["wsa"].append(model.get_stream_water_supply_available())
        out["flow"].append(model.get_stream_flows())
        out["runoff"].append(model.get_stream_rainfall_runoff())
        out["return"].append(model.get_stream_return_flows())
        out["gain_gw"].append(model.get_stream_gain_from_groundwater())
        out["trib"].append(model.get_stream_tributary_inflows())
        out["net_bypass"].append(model.get_stream_net_bypass_inflows())
        out["div"].append(model.get_actual_stream_diversions_at_some_locations(div_ids))
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return out


class Scenario:
    def __init__(self, model, rec=None):
        self.m = model
        self.rec = rec

    @property
    def results(self):
        return self.m.dir / "Results"

    def ts_output(self, name):
        return W.read_ts_output(self.m.sim / name)

    def budget(self, reach):
        import h5py
        with h5py.File(self.results / "StrmBud.hdf", "r") as f:
            name = [k for k in f if k.startswith(f"Reach{reach}(")][0]
            return f[name][()], [c.decode() for c in f["Attributes"].attrs["LocationData1%cFullColumnHeaders"]][1:]


def _run(scenarios, name, setup=None, wsa=True, end=END, monthly=False):
    """A v4.2 SampleModel run (cached per session) through the library with the WSA file."""
    key = ("wsa", name)
    if key not in scenarios.cache:
        m = scenarios.model(name)
        m.set_end(end)
        if monthly:
            m.set_main("UNITT", "1MON")
        stream.convert_to_v42(m)
        if setup is not None:
            setup(m)
        rec = m.run_api(record, wsa_file=W.WSA_MAIN if wsa else None)
        scenarios.cache[key] = Scenario(m, rec)
    return scenarios.cache[key]


@pytest.fixture(scope="module")
def plain(scenarios):
    return _run(scenarios, "wsa_plain_v42", wsa=False)


@pytest.fixture(scope="module")
def ann(scenarios):
    return _run(scenarios, "wsa_ann", write_ann_inputs)


# ----------------------------------------------------------------------
# helpers
# ----------------------------------------------------------------------
def _gradient_tolerance(ann, x, ids, dx=5e-5):
    """Bound on the change of the network's output (cfs) when each printed input
    is off by its print rounding (F12.4), plus the output's own rounding (F15.4)."""
    f0 = ann.evaluate(x, ids) / CFS
    tol = 5e-5
    for i in range(len(x)):
        xp = np.array(x, dtype=float)
        xp[i] += 1e-3
        tol += abs(ann.evaluate(xp, ids) / CFS - f0) / 1e-3 * dx
    return 2 * tol + 1e-9


def _columns(times_vals, wsa_id):
    """Printed variables of one WSA: {var id: values per step}."""
    _, vals = times_vals
    ids = WSA1_VARS + WSA2_VARS
    owners = [1] * len(WSA1_VARS) + [2] * len(WSA2_VARS)
    return {v: vals[:, k] for k, (v, o) in enumerate(zip(ids, owners)) if o == wsa_id}


def _element_areas(m):
    ids, x, y = m.nodes()
    pos = {i: k for k, i in enumerate(ids)}
    eids, verts, sub = m.elements()
    areas = []
    for vv in verts:
        p = [pos[v] for v in vv if v != 0]
        xs, ys = x[p], y[p]
        areas.append(0.5 * abs(np.dot(xs, np.roll(ys, -1)) - np.dot(ys, np.roll(xs, -1))))
    return np.array(areas), sub


# ----------------------------------------------------------------------
# ANN run
# ----------------------------------------------------------------------
def test_printed_variables_are_the_model_quantities(ann):
    """Each aggregated input variable printed for the network is what it names:
    generic time series columns times their factors, the season constant for
    October, ag+urban plus native+riparian area of subregion 1 (its area less the
    lake's elements), stream
    inflows at nodes 1-3 (the 1000 cfs boundary inflow and tributaries), and the
    runoff, return flows, gain from groundwater, diversions and bypass outflows at
    the listed stream nodes and reaches as the library reports them, times the
    variable's factor."""
    times, vals = ann.ts_output(W.VAR_OUT)
    assert len(times) == NDAYS and times[0] == "10/01/1990_24:00"
    v1, v2 = _columns((times, vals), 1), _columns((times, vals), 2)
    day = np.arange(1, NDAYS + 1)
    rec = ann.rec

    def close(a, b, what, rtol=1e-6):
        assert np.allclose(a, b, rtol=rtol, atol=6e-5), f"{what}: {a[:4]} != {b[:4]}"

    close(v1[1], 2.0 * day, "generic column 1 x 2")
    close(v1[15], 100.0 - (day - 1), "generic column 2")
    close(v1[2], np.full(NDAYS, 416.0), "season (fall)")
    areas, sub = _element_areas(ann.m)
    land = (sub == 1) & ~np.isin(np.arange(1, len(sub) + 1), LAKE_ELEMENTS)
    close(v1[4] + v1[5], np.full(NDAYS, areas[land].sum() * 1e-8), "land use areas of subregion 1")
    assert np.all(v1[3] > 0) and np.all(v2[3] > 0) and np.all(v2[3] < v1[3]), "precipitation"

    idx = lambda nodes: [n - 1 for n in nodes]          # SampleModel stream node IDs are 1..23
    close(v2[14], 1e-6 * (1000.0 * CFS + rec["trib"][:, idx([1, 2, 3, 17, 18])].sum(axis=1)
                          + rec["flow"][:, idx([16])].sum(axis=1)), "surface inflow", rtol=1e-4)
    close(v2[6], 1e-4 * rec["runoff"][:, idx(range(17, 24))].sum(axis=1), "runoff of reach 3")
    close(v2[7], 1e-4 * rec["return"][:, idx(range(11, 17))].sum(axis=1), "return flow")
    close(v2[9], 1e-6 * rec["gain_gw"][:, idx(range(1, 11))].sum(axis=1), "gain from groundwater")
    # diversions 1 (node 9), 2 and 3 (node 12); bypasses out of nodes 13 and 17
    div = rec["div"][:, :3].sum(axis=1)
    bypass_out = -rec["net_bypass"][:, idx([9, 12, 13, 17])].sum(axis=1)
    close(v2[10], 1e-6 * (div + bypass_out), "diversions and net bypass outflows", rtol=1e-4)
    assert np.all(bypass_out > 0)
    for v in (8, 11, 12, 13):
        assert np.all(np.isfinite(v2[v])) and np.all(v2[v] >= 0), v


@pytest.mark.parametrize("wsa_id", [1, 2])
def test_printed_wsa_is_the_network_output(ann, wsa_id):
    """The WSA printed (in cfs) at each step is the network evaluated on the
    printed inputs: WSA 1 with two hidden layers and scaling, WSA 2 linear without
    scaling. (The networks are listed in reverse WSA order in the parameter file.)"""
    net, ids = (ANN1, WSA1_VARS) if wsa_id == 1 else (ANN2, WSA2_VARS)
    var = _columns(ann.ts_output(W.VAR_OUT), wsa_id)
    times, printed = ann.ts_output(W.WSA_OUT)
    assert len(times) == NDAYS
    for k in range(NDAYS):
        x = [var[v][k] for v in ids]
        expected = net.evaluate(x, ids) / CFS
        assert printed[k, wsa_id - 1] == pytest.approx(expected, abs=_gradient_tolerance(net, x, ids)), k
    if wsa_id == 1:
        assert np.all(printed[:, 0] > 0) and np.all(printed[:, 0] < 200.0)


def test_stream_applies_the_printed_wsa(ann):
    """The WSA the stream applied (IW_Model_GetStrmWSAs, cu.ft./day) is the printed
    one at the two WSA nodes and zero at every other node; for WSA 1, whose inputs
    don't change during a step's iterations, to print precision."""
    _, printed = ann.ts_output(W.WSA_OUT)
    api = ann.rec["wsa"] / CFS
    others = [k for k in range(api.shape[1]) if k + 1 not in WSA_NODES.values()]
    assert np.all(api[:, others] == 0.0)
    assert np.allclose(api[:, WSA_NODES[1] - 1], printed[:, 0], atol=1e-4, rtol=0)
    assert np.allclose(api[:, WSA_NODES[2] - 1], printed[:, 1], atol=0.05, rtol=1e-3)


def test_reach_budget_carries_the_wsa(ann):
    """The stream reach budget's "Water Supply Adjustment" column is the sum of the
    WSAs applied in the reach (WSA 1 in reach 3, WSA 2 in reach 1, none in reach 2),
    and every reach still balances (discrepancy within the convergence tolerance)."""
    api = ann.rec["wsa"]
    for reach, nodes in ((1, range(1, 11)), (2, range(11, 17)), (3, range(17, 24))):
        data, cols = ann.budget(reach)
        assert cols[BUDGET_WSA_COL] == "Water Supply Adjustment (+)"
        assert np.allclose(data[:, BUDGET_WSA_COL], api[:, [n - 1 for n in nodes]].sum(axis=1), rtol=1e-12, atol=1e-6)
        scale = np.abs(data[:, :BUDGET_DISCREPANCY_COL]).max()
        assert np.abs(data[:, BUDGET_DISCREPANCY_COL]).max() < BALANCE * scale, reach


# ----------------------------------------------------------------------
# effect of the WSA on the stream
# ----------------------------------------------------------------------
def test_zero_wsa_is_plain_v42(plain, scenarios):
    """A network that outputs zero (no scaling, zero weights and bias) leaves the
    simulation as plain v4.2: every output except the stream budgets (which have
    the WSA column) identical, the stream budgets equal column by column, the
    WSA column zero."""
    zero = _run(scenarios, "wsa_zero", lambda m: write_constant_inputs(m, {1: 0.0, 2: 0.0}))
    assert np.all(zero.rec["wsa"] == 0.0)
    diffs = [d for d in h.output_differences(plain.results, zero.results)
             if not d.startswith(("StrmBud.hdf", "StrmNodeBud.hdf"))]
    assert not diffs, diffs
    for reach in (1, 2, 3):
        a, ca = plain.budget(reach)
        b, cb = zero.budget(reach)
        keep = [cb.index(c) for c in ca]
        assert np.array_equal(a, b[:, keep]) and np.all(b[:, BUDGET_WSA_COL] == 0.0)
    _, printed = zero.ts_output(W.WSA_OUT)
    assert np.all(printed == 0.0)


def test_constant_wsa_adds_and_takes_out_flow(plain, scenarios):
    """A constant WSA of +50 cfs at stream node 17 is added to the stream there: the
    reach 3 budget shows 50 cfs every day. A WSA of -1e6 cfs at node 5 can take out
    only what flows into the node: the stream reports the WSA it applied (minus
    the node's net inflow, what is left of the 1000 cfs entering reach 1 after
    seepage upstream), node 5's outflow
    drops to (almost) nothing, and reach 1 still balances."""
    const = _run(scenarios, "wsa_const", lambda m: write_constant_inputs(m, {1: 50.0, 2: -1e6}))
    api = const.rec["wsa"]
    assert np.allclose(api[:, WSA_NODES[1] - 1], 50.0 * CFS, rtol=1e-12)
    taken = -api[:, WSA_NODES[2] - 1] / CFS
    assert np.all(taken > 300.0) and np.all(taken < 1e6 - 1)
    assert np.all(const.rec["flow"][:, WSA_NODES[2] - 1] < 1e-3 * const.rec["flow"][:, WSA_NODES[2] - 2])
    data, _ = const.budget(3)
    assert np.allclose(data[:, BUDGET_WSA_COL], 50.0 * CFS, rtol=1e-12)
    for reach in (1, 3):
        data, _ = const.budget(reach)
        assert np.abs(data[:, BUDGET_DISCREPANCY_COL]).max() < BALANCE * np.abs(data[:, :BUDGET_DISCREPANCY_COL]).max()
    # node 17 gets 50 cfs more than in plain v4.2 before stream-aquifer exchange adjusts
    assert np.all(const.rec["flow"][:, 16] > plain.rec["flow"][:, 16])
    # the printed WSA is the network's (requested) value, not the applied one
    _, printed = const.ts_output(W.WSA_OUT)
    assert np.allclose(printed, [50.0, -1e6], rtol=1e-9)


def _vars_only(m):
    W.write_main(m.sim / W.WSA_MAIN, [(1, WSA_NODES[1], "WSA_R3"), (2, WSA_NODES[2], "WSA_R1")],
                 [W.Var(1, "season"), W.Var(2, "runoff", 1e-6, "MCF")],
                 [(1, 1, None, []), (2, 2, W.LOC_STRM_REACH, [1, 2])],
                 var_out=W.VAR_OUT, wsa_out=W.WSA_OUT)


def test_variables_only_run_is_plain_v42(scenarios):
    """A WSA file with neither historical flows nor a network computes and prints
    its variables (a year, monthly: the season constant of every month) and leaves
    the stream as plain v4.2; the WSA output it asks for is refused with a warning
    (there is nothing to print)."""
    end = "09/30/1991_24:00"
    plain = _run(scenarios, "wsa_plain_monthly", wsa=False, end=end, monthly=True)
    only = _run(scenarios, "wsa_vars_only", _vars_only, end=end, monthly=True)
    assert np.all(only.rec["wsa"] == 0.0)
    diffs = [d for d in h.output_differences(plain.results, only.results)
             if not d.startswith(("StrmBud.hdf", "StrmNodeBud.hdf"))]
    assert not diffs, diffs
    times, vals = only.ts_output(W.VAR_OUT)
    months = [int(t[:2]) for t in times]
    assert months == [10, 11, 12, 1, 2, 3, 4, 5, 6, 7, 8, 9]
    assert list(vals[:, 0]) == [W.SEASON[mm] for mm in months]
    runoff = only.rec["runoff"][:, :16].sum(axis=1) * 1e-6
    assert np.allclose(vals[:, 1], runoff, rtol=1e-6, atol=6e-5)
    assert not (only.m.sim / W.WSA_OUT).exists()
    log = (only.m.dir / "runner.log").read_text(encoding="latin-1")
    assert "WSA output file can only be generated when either ANN" in re.sub(r"\s+", " ", log)


# ----------------------------------------------------------------------
# historical run
# ----------------------------------------------------------------------
HIST = {1: 300.0, 2: 800.0}       # historical flow (cfs) out of the WSA nodes


def _historical(m):
    W.write_main(m.sim / W.WSA_MAIN, [(1, 16, "HIST_R2"), (2, WSA_NODES[2], "HIST_R1")],
                 [W.Var(1, "season"), W.Var(2, "gain_from_gw", 1e-6, "MCF")],
                 [(1, 1, None, []), (2, 2, W.LOC_STRM_NODE, [5])],
                 hist_file=W.HIST_FILE, var_out=W.VAR_OUT, wsa_out=W.WSA_OUT,
                 factor_out=1.0 / CFS, unit_out="CFS", hist_cols=[2, 1])
    rows = [(t, [HIST[2], HIST[1]]) for t in W.daily_stamps(10, 1, 1990, NDAYS + 5)]
    W.write_time_series(m.sim / W.HIST_FILE, rows, factor=CFS)


def test_historical_run_imposes_the_historical_flows(scenarios):
    """In a historical run the flow out of each WSA node is the historical flow
    (column IFWCOL of the historical flow file, times its factor) and the WSA is
    that minus the flow the stream simulated at the node; the WSA output prints it
    in cfs and the reach budgets carry it and balance."""
    hist = _run(scenarios, "wsa_hist", _historical)
    flow, api = hist.rec["flow"], hist.rec["wsa"]
    for wsa_id, node in ((1, 16), (2, WSA_NODES[2])):
        assert np.allclose(flow[:, node - 1], HIST[wsa_id] * CFS, rtol=1e-12), wsa_id
        assert np.all(api[:, node - 1] != 0.0)
    _, printed = hist.ts_output(W.WSA_OUT)
    assert np.allclose(printed[:, 0], api[:, 15] / CFS, atol=1e-4)
    assert np.allclose(printed[:, 1], api[:, WSA_NODES[2] - 1] / CFS, atol=1e-4)
    # the node downstream of node 16 (17) receives the historical flow of reach 2
    for reach in (1, 2):
        data, _ = hist.budget(reach)
        assert np.allclose(data[:, BUDGET_WSA_COL], api[:, (range(0, 10) if reach == 1 else range(10, 16))].sum(axis=1))
        assert np.abs(data[:, BUDGET_DISCREPANCY_COL]).max() < BALANCE * np.abs(data[:, :BUDGET_DISCREPANCY_COL]).max()


def _wsas_and_n_wsa(model):
    return {"wsa": model.get_stream_water_supply_available(), "n": model.get_n_stream_nodes()}


def test_non_routed_streams_report_zero_wsa(scenarios):
    """A model loaded with the WSA file and non-routed streams (IW_Model_WSA_New with
    IsRoutedStreams = 0) reports zero WSAs at every stream node."""
    m = scenarios.model("wsa_non_routed")
    m.set_end(END)
    stream.convert_to_v42(m)
    write_ann_inputs(m)
    r = m.run_api(_wsas_and_n_wsa, wsa_file=W.WSA_MAIN, routed=False)
    assert r["n"] == 23 and r["wsa"].shape == (23,) and np.all(r["wsa"] == 0.0)


# ----------------------------------------------------------------------
# Simulation program
# ----------------------------------------------------------------------
def _dss_floats(path):
    return np.frombuffer(path.read_bytes()[: (path.stat().st_size // 4) * 4], dtype="<f4")


def _contains_run(haystack, values, rtol=2e-7):
    """Whether ``values`` appear as consecutive float32s in ``haystack``."""
    v = np.asarray(values, dtype=np.float32)
    hits = np.nonzero(np.isclose(haystack, v[0], rtol=rtol, atol=0))[0]
    for i in hits:
        seg = haystack[i:i + len(v)]
        if len(seg) == len(v) and np.allclose(seg, v, rtol=rtol, atol=1e-6):
            return True
    return False


def test_simulation_program_with_wsa_file(ann, scenarios):
    """The Simulation program takes the WSA file as its second argument (after
    PreProcessor, so the model is read from the PreProcessor binary file); with the
    outputs to HEC-DSS it writes the same aggregated variables and WSAs as the
    library run printed (DSS stores single precision), under C parts naming each
    variable's type."""
    for prog in ("PreProcessor", "Simulation"):
        if h.executable(prog) is None:
            pytest.skip(f"no {prog} executable next to the library")
    m = scenarios.model("wsa_exe")
    m.set_end(END)
    stream.convert_to_v42(m)
    write_ann_inputs(m, var_out="WSA_Vars.dss", wsa_out="WSA_Out.dss")
    p = m.run_program("PreProcessor", "Preprocessor", m.PP_FILE)
    assert p.returncode == 0, p.stdout[-2000:]
    exe = h.executable("Simulation")
    import subprocess
    proc = subprocess.run([str(exe), m.SIM_FILE, W.WSA_MAIN], cwd=m.sim, capture_output=True,
                          text=True, encoding="latin-1", timeout=600, stdin=subprocess.DEVNULL)
    msgs = (m.sim / "SimulationMessages.out").read_text(encoding="latin-1")
    assert proc.returncode == 0, msgs[-3000:]
    # outputs other than the WSA files: as the library run's
    diffs = [d for d in h.text_output_differences(ann.results, m.dir / "Results")]
    assert not diffs, diffs
    wsa_dss, var_dss = m.sim / "WSA_Out.dss", m.sim / "WSA_Vars.dss"
    _, printed = ann.ts_output(W.WSA_OUT)
    floats = _dss_floats(wsa_dss)
    for k in range(2):
        assert _contains_run(floats, printed[:, k], rtol=1e-5), f"WSA {k + 1} not in {wsa_dss.name}"
    text = var_dss.read_bytes()
    for cpart in ("/SEASON/", "/PRECIPITATION/", "/GENERIC_TS_VAR/", "/AG_URB_AREA/", "/NVRV_AREA/",
                  "/RUNOFF/", "/RETURN_FLOW/", "/POND_DRN/", "/GAIN_FROM_GW/", "/DIVER_NETBYPASS/",
                  "/DEEPPERC_RECHARGE/", "/PUMPING/", "/ETA/", "/SURFACE_INFLOW/"):
        assert cpart.encode() in text, cpart
    assert b"/WSA_WSA_R3/" in wsa_dss.read_bytes()
    # one record per WSA and variable ID: the two generic variables of WSA 1 are both kept
    for bpart in (b"/WSA_R3:VAR1/", b"/WSA_R3:VAR15/", b"/WSA_R1:VAR3/", b"/WSA_R1:VAR14/"):
        assert bpart in text, bpart
    v1 = _columns(ann.ts_output(W.VAR_OUT), 1)
    floats = _dss_floats(var_dss)
    for v in (1, 15):              # values that change every day (DSS 7 compresses repeated values)
        assert _contains_run(floats, v1[v], rtol=1e-6), f"variable {v} not in {var_dss.name}"
