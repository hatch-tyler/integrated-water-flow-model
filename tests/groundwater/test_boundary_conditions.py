"""Groundwater boundary conditions the SampleModel does not use, checked against
forms with known results.

The SampleModel specifies heads on its west edge (290 ft, constant) and east
edge (a time series column: 310 ft through September 1991). How IWFM applies
each boundary condition type (Class_LayerBC.f90, LayerBC_ComputeRHS and
LayerBC_Simulate; outflow means flow < 0):

- specified flow Q: adds Q to the node's balance (an outflow is cut to the
  water stored at the node); a zero flow adds -0.0 to the right hand side,
  which leaves it unchanged, and no Jacobian term;
- general head (head H, conductance C): Q = C (H - h), an outflow scaled by
  1/(1+exp(-10 x saturated thickness)); Jacobian -C (inflow);
- constrained general head (H, C, limiting head L, maximum flow Qmax):
  Q = min(Qmax, C (max(H, L) - max(h, L))), outflow scaled as above; the
  Jacobian is smoothed: 0.5 (1 + d/sqrt(d^2 + 1e-4)) with d = Qmax - Q, times
  -0.5 C (1 + e/sqrt(e^2 + 1e-4)) with e = h - L. When |d| and |e| are so
  large that d^2 + 1e-4 rounds to d^2 (here: L = -1e10 ft, Qmax = 1e30) both
  factors are exactly 1 and the Jacobian is exactly -C: the boundary
  condition is a general head boundary condition, bit for bit. When the
  maximum flow binds with |d| that large, the Jacobian is exactly 0, as for a
  specified flow;
- a time series column (Class_TSBCDataFile.f90) only replaces the constant
  value; flows are rates (per time step, so daily rows for a daily run keep
  the values as given).

So these must hold (runs October-March, daily):

- zero specified flows, and general heads with zero conductance, change
  nothing: every output identical except the Z-Budget, which gains zero
  columns for the new boundary condition type;
- a constrained general head boundary condition with a far-away limiting head
  and an unlimited maximum flow is the general head boundary condition:
  identical outputs (the Z-Budget columns renamed); and the flows printed
  (BoundaryFlow.out) are C (H - h) with the printed heads;
- a constrained general head boundary condition whose maximum inflow binds
  every step (C (H - h) ~ 1e7 ft^3/day against Qmax 5e4) is a specified
  inflow of Qmax: identical;
- one whose aquifer head stays below the limiting head (L = 330 ft, h < 283
  ft) gives the constant inflow C (H - L) of a specified flow; its Jacobian
  term is not exactly zero (e = h - L ~ -50), so the two agree to the solver
  tolerance (heads within 1e-3 ft; in practice identical);
- constant boundary conditions written as time series (heads, flows, maximum
  flows) and the east edge's time series written as a constant: identical;
- a specified head at an interior node equal to the heads that node had
  (printed to 1e-4 ft): heads everywhere within print precision and, after
  the first day, almost no flow at the node (the boundary condition also
  replaces the node's initial head with the first value, which the first
  day's flow removes).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw

END = "03/31/1991_24:00"
N_STEPS = 182
FACTVLOU = 2.29568e-5            # cu.ft. -> ac.ft. (GW_MAIN.dat), BoundaryFlow.out units


def _results(model):
    return model.dir / "Results"


@pytest.fixture(scope="module")
def base(scenarios):
    return scenarios.run("gw_base", end=END)[0]


def _with_hydrographs(m, nodes):
    gw.set_boundary_flow_nodes(m, gw.boundary_flow_nodes(m) + nodes)


def _z_differences(a, b, rename=()):
    return gw.zbudget_differences(_results(a) / "GW_ZBud.hdf", _results(b) / "GW_ZBud.hdf", rename)


def _check_nothing_changes(base, m, bc_columns):
    diffs = [d for d in h.output_differences(_results(base), _results(m)) if not d.startswith("GW_ZBud.hdf")]
    assert not diffs, diffs
    z = _z_differences(base, m)
    assert z and all(any(c in d for c in bc_columns) and "only in b (largest 0.0)" in d for d in z), z


def test_zero_specified_flow_changes_nothing(scenarios, base):
    m, _ = scenarios.run("gw_bc_flow0", setup=lambda m: gw.add_specified_flow_bc(
        m, [(200, 1, 0, 0.0), (200, 2, 0, 0.0), (115, 1, 0, 0.0)]), end=END)
    _check_nothing_changes(base, m, ["Specified Flow BC"])


def test_zero_conductance_general_head_changes_nothing(scenarios, base):
    m, _ = scenarios.run("gw_bc_ghb0", setup=lambda m: gw.add_general_head_bc(
        m, [(200, 1, 0, 300.0, 0.0), (115, 2, 0, 250.0, 0.0)]), end=END)
    _check_nothing_changes(base, m, ["General Head BC"])


# ----------------------------------------------------------------------
# general head and constrained general head
# ----------------------------------------------------------------------
GHB = [(200, 1, 0, 300.0, 1e5), (115, 2, 0, 250.0, 2e4), (305, 1, 0, 285.0, 5e4)]   # inflow, outflow, inflow
GHB_HYD = [(1, 200), (2, 115), (1, 305)]
CGHB_AS_GHB = [(n, l, c, hh, k, -1e10, 0, 1e30) for n, l, c, hh, k in GHB]


@pytest.fixture(scope="module")
def ghb(scenarios):
    def setup(m):
        gw.add_general_head_bc(m, GHB)
        _with_hydrographs(m, GHB_HYD)
    return scenarios.run("gw_bc_ghb", setup=setup, end=END)[0]


def test_unconstrained_constrained_general_head_is_general_head(scenarios, ghb):
    def setup(m):
        gw.add_constrained_general_head_bc(m, CGHB_AS_GHB)
        _with_hydrographs(m, GHB_HYD)
    m, _ = scenarios.run("gw_bc_cghb", setup=setup, end=END)
    diffs = [d for d in h.output_differences(_results(ghb), _results(m)) if not d.startswith("GW_ZBud.hdf")]
    assert not diffs, diffs
    z = _z_differences(ghb, m, [("Constrained General Head BC", "General Head BC")])
    assert not z, z


def test_general_head_flow_is_conductance_times_head_difference(ghb):
    """BoundaryFlow.out (ac.ft per day, 2 decimals) against C (H - h) with the heads
    of GWHeadAll.out (1e-4 ft): within the printing precision. One inflow node in
    each layer direction and an outflow node (fully saturated, so unscaled)."""
    _, q = gw.read_ts_output(_results(ghb) / "BoundaryFlow.out")
    _, heads = gw.read_ts_output(_results(ghb) / "GWHeadAll.out")
    assert q.shape[0] == heads.shape[0] - 1 == N_STEPS
    n_old = q.shape[2] - len(GHB)
    for j, (node, layer, _, head, cond) in enumerate(GHB):
        expected = cond * (head - heads[1:, layer - 1, node - 1]) * FACTVLOU
        printed = q[:, 0, n_old + j]
        assert np.abs(printed - expected).max() <= 0.005 + cond * 5e-5 * FACTVLOU + 1e-9
        assert np.abs(printed).max() > 1.0
    # inflow where the boundary head is above the aquifer's, outflow where below
    assert q[:, 0, n_old].min() > 0 and q[:, 0, n_old + 1].max() < 0


def _specified_flow_equivalent(scenarios, name, cghb, flows):
    def cg(m):
        gw.add_constrained_general_head_bc(m, cghb)
        _with_hydrographs(m, [(r[1], r[0]) for r in cghb])

    def sf(m):
        gw.add_specified_flow_bc(m, [(r[0], r[1], 0, q) for r, q in zip(cghb, flows)])
        _with_hydrographs(m, [(r[1], r[0]) for r in cghb])
    return (scenarios.run(f"gw_bc_{name}_cghb", setup=cg, end=END)[0],
            scenarios.run(f"gw_bc_{name}_flow", setup=sf, end=END)[0])


def test_binding_maximum_inflow_is_a_specified_flow(scenarios):
    """H = 400 ft, C = 1e5 ft^2/day: C (H - h) ~ 1.2e7 ft^3/day against Qmax = 5e4."""
    a, b = _specified_flow_equivalent(scenarios, "cap", [(200, 1, 0, 400.0, 1e5, -1e10, 0, 5e4)], [5e4])
    diffs = [d for d in h.output_differences(_results(a), _results(b)) if not d.startswith("GW_ZBud.hdf")]
    assert not diffs, diffs
    z = _z_differences(a, b, [("Specified Flow BC", "Constrained General Head BC")])
    assert not z, z
    _, q = gw.read_ts_output(_results(a) / "BoundaryFlow.out")
    assert np.all(q[:, 0, -1] == round(5e4 * FACTVLOU, 2))


def test_head_below_limiting_head_gives_constant_inflow(scenarios):
    """H = 350, L = 330 ft, C = 1e4 ft^2/day, the aquifer head stays below 283 ft:
    inflow C (H - L) = 2e5 ft^3/day whatever the head, as a specified flow."""
    a, b = _specified_flow_equivalent(scenarios, "limit", [(305, 1, 0, 350.0, 1e4, 330.0, 0, 1e30)], [2e5])
    _, ha = gw.read_ts_output(_results(a) / "GWHeadAll.out")
    _, hb = gw.read_ts_output(_results(b) / "GWHeadAll.out")
    assert ha[:, 0, 304].max() < 330.0
    assert np.abs(ha - hb).max() <= 1e-3
    _, q = gw.read_ts_output(_results(a) / "BoundaryFlow.out")
    assert np.all(q[:, 0, -1] == round(2e5 * FACTVLOU, 2))
    hdf = sorted(p.name for p in _results(a).iterdir() if p.suffix == ".hdf" and p.name != "GW_ZBud.hdf")
    diffs = gw.hdf_roundoff_differences(_results(a), _results(b), hdf, rtol=1e-6)
    assert not diffs, diffs


# ----------------------------------------------------------------------
# time series boundary conditions
# ----------------------------------------------------------------------
def test_constant_heads_as_time_series_reproduce_constants(scenarios, base):
    """The west edge's 290 ft as a new time series column."""
    def setup(m):
        rows, fact = gw.specified_heads(m)
        head, ts = gw.ts_bc(m)
        assert {r[3] for r in rows if r[2] == "0"} == {"290.0"}
        gw.set_specified_heads(m, [(n, l, "2" if c == "0" else c, hh) for n, l, c, hh in rows], fact)
        gw.set_ts_bc(m, [(d, v + ["290.0"]) for d, v in ts], head[1], head[2])
    m, _ = scenarios.run("gw_bc_ts_west", setup=setup, end=END)
    assert not h.output_differences(_results(base), _results(m))


def test_time_series_heads_as_constants_reproduce_time_series(scenarios, base):
    """The east edge's time series (310 ft through 09/30/1991) as constants, and no
    time series file."""
    def setup(m):
        rows, fact = gw.specified_heads(m)
        _, ts = gw.ts_bc(m)
        assert ts[0][0] == "09/30/1991_24:00"
        gw.set_specified_heads(m, [(n, l, "0", ts[0][1][0] if c == "1" else hh) for n, l, c, hh in rows], fact)
        gw.set_entry(m.sim / gw.BC_MAIN, "TSBCFL", "")
    m, _ = scenarios.run("gw_bc_ts_east", setup=setup, end=END)
    assert not h.output_differences(_results(base), _results(m))


TS_VALUES = dict(sf=[(200, 1, 5e4), (115, 2, -2e4)], ghb=(305, 1, 285.0, 5e4),
                 cghb=(158, 1, 300.0, 1e5, 270.0, 3e5))


def test_all_types_as_time_series_reproduce_constants(scenarios):
    """Specified inflow and outflow, a general head and a constrained general head
    (binding maximum flow) as constants, then with every value in time series
    columns (one row per day)."""
    v = TS_VALUES
    (n1, l1, q1), (n2, l2, q2) = v["sf"]
    n3, l3, h3, c3 = v["ghb"]
    n4, l4, h4, c4, lh4, qm4 = v["cghb"]
    hyd = [(l1, n1), (l2, n2), (l3, n3), (l4, n4)]

    def const(m):
        gw.add_specified_flow_bc(m, [(n1, l1, 0, q1), (n2, l2, 0, q2)])
        gw.add_general_head_bc(m, [(n3, l3, 0, h3, c3)])
        gw.add_constrained_general_head_bc(m, [(n4, l4, 0, h4, c4, lh4, 0, qm4)])
        _with_hydrographs(m, hyd)

    def ts(m):
        head, rows = gw.ts_bc(m)
        east = rows[0][1][0]
        gw.set_ts_bc(m, [(d, [east, q1, q2, h3, h4, qm4]) for d in gw.daily_dates("10/01/1990", N_STEPS)],
                     head[1], head[2])
        gw.add_specified_flow_bc(m, [(n1, l1, 2, 0.0), (n2, l2, 3, 0.0)])
        gw.add_general_head_bc(m, [(n3, l3, 4, 0.0, c3)])
        gw.add_constrained_general_head_bc(m, [(n4, l4, 5, 0.0, c4, lh4, 6, 0.0)])
        _with_hydrographs(m, hyd)
    a, _ = scenarios.run("gw_bc_all_const", setup=const, end=END)
    b, _ = scenarios.run("gw_bc_all_ts", setup=ts, end=END)
    assert not h.output_differences(_results(a), _results(b))
    _, q = gw.read_ts_output(_results(a) / "BoundaryFlow.out")
    assert np.all(q[:, 0, -4] == round(q1 * FACTVLOU, 2)) and np.all(q[:, 0, -1] == round(qm4 * FACTVLOU, 2))


def test_time_series_flows_ignore_the_flow_time_unit(scenarios):
    """Specified flows given per hour (TUNIT 1HOUR, converted to per day) equal the
    same flows per day in time series columns at every step, the first one
    included: time series values are per time step already and were once
    converted a second time when the model started (step 1 off by 24x)."""
    q1, q2 = 4.8e4, -2.4e4            # per day; per hour 2000 and -1000, exact
    hyd = [(1, 200), (2, 115)]

    def const(m):
        gw.add_specified_flow_bc(m, [(200, 1, 0, q1 / 24), (115, 2, 0, q2 / 24)], tunit="1hour")
        _with_hydrographs(m, hyd)

    def ts(m):
        head, rows = gw.ts_bc(m)
        east = rows[0][1][0]
        gw.set_ts_bc(m, [(d, [east, q1, q2]) for d in gw.daily_dates("10/01/1990", N_STEPS)], head[1], head[2])
        gw.add_specified_flow_bc(m, [(200, 1, 2, 0.0), (115, 2, 3, 0.0)], tunit="1hour")
        _with_hydrographs(m, hyd)
    a, _ = scenarios.run("gw_bc_flow_hour_const", setup=const, end=END)
    b, _ = scenarios.run("gw_bc_flow_hour_ts", setup=ts, end=END)
    assert not h.output_differences(_results(a), _results(b))
    _, q = gw.read_ts_output(_results(b) / "BoundaryFlow.out")
    assert np.all(q[1:, 0, -2] == round(q1 * FACTVLOU, 2))


# ----------------------------------------------------------------------
# specified head at the heads the node had
# ----------------------------------------------------------------------
SH_NODE = 200


def test_specified_head_at_simulated_heads_changes_little(scenarios, base):
    stamps, heads = gw.read_ts_output(_results(base) / "GWHeadAll.out")
    assert len(stamps) == N_STEPS + 1

    def setup(m):
        rows, fact = gw.specified_heads(m)
        head, ts = gw.ts_bc(m)
        gw.set_specified_heads(m, rows + [(str(SH_NODE), "1", "2", "0.0")], fact)
        gw.set_ts_bc(m, [(d, [ts[0][1][0], "%.4f" % heads[k + 1, 0, SH_NODE - 1]]) for k, d in enumerate(stamps[1:])],
                     head[1], head[2])
        _with_hydrographs(m, [(1, SH_NODE)])
    m, _ = scenarios.run("gw_bc_spec_head", setup=setup, end=END)
    _, h2 = gw.read_ts_output(_results(m) / "GWHeadAll.out")
    # the initial head at the node is the first specified head
    assert h2[0, 0, SH_NODE - 1] == heads[1, 0, SH_NODE - 1] != heads[0, 0, SH_NODE - 1]
    dh0 = heads[1, 0, SH_NODE - 1] - heads[0, 0, SH_NODE - 1]
    # heads: the node's given to 1e-4 (5e-5 rounding), each run's printed to 1e-4
    assert np.abs(h2[1:] - heads[1:]).max() <= 1.5e-4
    # flow at the node (ac.ft/day): day 1 removes the initial excess dh0; then only
    # what the rounding of the given heads (5e-5 ft) and the solver tolerance in both
    # runs (STOPC 1e-4) ask for, at the node's response rate q1/dh0
    _, q = gw.read_ts_output(_results(m) / "BoundaryFlow.out")
    q = q[:, 0, -1]
    rate = abs(q[0] / dh0)
    assert np.sign(q[0]) == -np.sign(dh0) and abs(q[0]) > 1.0
    assert np.abs(q[1:]).max() <= rate * 5e-4 + 0.005, (np.abs(q[1:]).max(), rate)
