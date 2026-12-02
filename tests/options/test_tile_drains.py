"""Tile drains and subsurface irrigation: budgets, hydrographs and heads.

The SampleModel's 21 tile drains (one column of nodes, drain elevation 280 ft,
conductance 20000 sq.ft./day) all drain to stream node 20, and it has no
subsurface irrigation. Here drains 11-21 drain out of the model instead, node
100 gets subsurface irrigation (at 320 ft, in layer 1), and the tile drain
hydrograph output lists every drain, in cu.ft. Then, at every (daily) time
step:

- each drain's hydrograph is -C * max(h - z, 0): conductance times the head
  above the drain at the drain's node and layer (heads from GWHeadAll.out;
  they are the converged heads, within STOPC of the ones the flow was computed
  from);
- the groundwater budget's 'Tile Drain Outflow (-)' for the model area is the
  sum of all drain hydrographs (printed negative: outflow from the aquifer);
- the streams receive only drains 1-10: the reaches' 'Tile Drain (+)' sum to
  minus the sum of those drains' hydrographs;
- the groundwater budget's 'Subsurface Irrigation (+)' is C * max(z - h, 0) at
  the subsurface irrigation node.

Printed values are compared within half a unit in their last digit.
Subsurface irrigation hydrographs, and more than one subsurface irrigation
node, can't be used at all (see the xfail tests).
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import outputs as out

END = "11/30/1990_24:00"
TO_STREAM = range(1, 11)          # drains that keep draining to stream node 20
SI_NODE, SI_ELEV, SI_CDC = 100, 320.0, 20000.0
STOPC = 1e-4                      # the SampleModel's head convergence criterion


def _rewrite_tile_drains(m, si=((1, SI_NODE, SI_ELEV, SI_CDC),), si_hydrographs=False):
    """Drains 11-21 out of the model, subsurface irrigation rows ``si`` (ID, node,
    elevation, conductance), hydrographs of every drain (and of every subsurface
    irrigation if ``si_hydrographs``) in cu.ft."""
    path = m.sim / "GW" / "TileDrain.dat"
    lines = h._read(path)
    data = [i for i in h._data_lines(lines) if lines[i].lstrip()[:1] not in ("*", "#")]
    ntd = int(lines[data[0]].split()[0])
    for i in data[4:4 + ntd]:
        toks = lines[i].split()
        if int(toks[0]) not in TO_STREAM:
            toks[4], toks[5] = "0", "0"            # TYPDST 0: out of the model
        lines[i] = "    " + "    ".join(toks) + "\n"
    i_nsi, i_tunitsi, i_nout, i_outfl = (data[4 + ntd + k] for k in (0, 3, 4, 7))
    if not (re.search(r"/\s*NSI\b", lines[i_nsi]) and int(lines[i_nsi].split()[0]) == 0
            and re.search(r"/\s*TUNITSI\b", lines[i_tunitsi]) and re.search(r"/\s*NOUTTD\b", lines[i_nout])
            and re.search(r"/\s*TDOUTFL\b", lines[i_outfl])):
        raise ValueError("TileDrain.dat: unexpected layout")
    hyd = [f"    {d:4d}     1      TD_{d}\n" for d in range(1, ntd + 1)]
    if si_hydrographs:
        hyd += [f"    {s[0]:4d}     2      SI_{s[0]}\n" for s in si]
    si_rows = [f"    {i:4d}  {n:6d}  {e:10.1f}  {c:12.1f}\n" for i, n, e, c in si]
    new = (lines[:i_nsi] + [f"    {len(si)}                       / NSI\n"] + lines[i_nsi + 1:i_tunitsi + 1]
           + si_rows + lines[i_tunitsi + 1:i_nout]
           + [f"    {len(hyd)}                       / NOUTTD\n"] + lines[i_nout + 1:i_outfl + 1] + hyd)
    h._write(path, new)
    h.set_tagged_value(path, "FACTVLOU", "1.0")
    h.set_tagged_value(path, "UNITVLOU", "cu.ft.")


def _drain_specs(m):
    """[(ID, node, elevation, conductance)] of the drains, from TileDrain.dat."""
    path = m.sim / "GW" / "TileDrain.dat"
    lines = h._read(path)
    data = [i for i in h._data_lines(lines) if lines[i].lstrip()[:1] not in ("*", "#")]
    ntd = int(lines[data[0]].split()[0])
    fh, fc = (float(lines[data[k]].split()[0]) for k in (1, 2))
    rows = [lines[i].split() for i in data[4:4 + ntd]]
    return [(int(r[0]), int(r[1]), float(r[2]) * fh, float(r[3]) * fc) for r in rows]


@pytest.fixture(scope="module")
def drained(scenarios):
    m, _ = scenarios.run("opt_tile_drains", _rewrite_tile_drains, end=END)
    return m


@pytest.fixture(scope="module")
def hydrographs(drained):
    """(values, half ulps), each (steps x hydrographs), and the hydrograph IDs."""
    path = drained.dir / "Results" / "TileDrainFlows.out"
    rows = out.dated_rows(path)
    vals, ulps = zip(*(out.tokens_to_arrays(t) for t in rows.values()))
    header = next(l for l in out._lines(path) if "HYDROGRAPH ID" in l).split()[3:]
    return np.array(vals), np.array(ulps), [int(x) for x in header]


@pytest.fixture(scope="module")
def heads(drained):
    """(dates, heads (steps x layers x nodes), half ulps) from GWHeadAll.out, without
    the initial heads."""
    rows = out.dated_rows(drained.dir / "Results" / "GWHeadAll.out")
    dates = list(rows)[1:]
    n = len(drained.nodes()[0])
    vals, ulps = zip(*(out.tokens_to_arrays(rows[d]) for d in dates))
    return dates, np.array(vals).reshape(len(dates), -1, n), np.array(ulps).reshape(len(dates), -1, n)


def _layer(m, node, elev):
    """Aquifer layer containing an elevation at a node (1-based)."""
    ids, _, tops, bots = m.strata()
    k = list(ids).index(node)
    for layer in range(tops.shape[0]):
        if bots[layer, k] < elev <= tops[layer, k]:
            return layer + 1
    raise ValueError(f"elevation {elev} not in an aquifer layer at node {node}")


def _budget(model, name, loc_name=None):
    import pywfm
    b = pywfm.IWFMBudget(str(model.dir / "Results" / name))
    try:
        names = b.get_location_names()
        locs = [names.index(loc_name) + 1] if loc_name else range(1, len(names) + 1)
        return [b.get_values(loc) for loc in locs]
    finally:
        b.close_budget_file()


def _assert_sum(budget, hyd_vals, hyd_ulps, what):
    assert budget.shape == (hyd_vals.shape[0],), what
    total, tol = hyd_vals.sum(axis=1), hyd_ulps.sum(axis=1) + 1e-9 * np.abs(budget)
    err = np.abs(budget - total)
    i = int(np.argmax(err - tol))
    assert np.all(err <= tol), f"{what} step {i + 1}: budget {budget[i]!r} vs hydrographs {total[i]!r}"


def test_hydrograph_lists_every_drain(hydrographs):
    vals, _, ids = hydrographs
    assert vals.shape == (61, 21)
    assert ids == list(range(1, 22))
    assert np.all(vals <= 0) and np.any(vals < 0), "tile drains only remove water"


def test_drain_flow_is_conductance_times_head_above_drain(drained, hydrographs, heads):
    """Every drain, every step: hydrograph = -C max(h - z, 0)."""
    vals, ulps, ids = hydrographs
    _, hn, uh = heads
    node_ids = list(drained.nodes()[0])
    bad = []
    for j, (did, node, elev, cdc) in enumerate(_drain_specs(drained)):
        assert ids[j] == did
        k, layer = node_ids.index(node), _layer(drained, node, elev)
        head = hn[:, layer - 1, k]
        expected = -cdc * np.maximum(head - elev, 0.0)
        tol = ulps[:, j] + cdc * (uh[:, layer - 1, k] + STOPC)
        err = np.abs(vals[:, j] - expected)
        if np.any(err > tol):
            i = int(np.argmax(err - tol))
            bad.append(f"drain {did} step {i + 1}: {vals[i, j]!r} vs {expected[i]!r}")
    assert not bad, "; ".join(bad[:5])


def test_groundwater_budget_tile_drain_outflow(drained, hydrographs):
    vals, ulps, _ = hydrographs
    gw = _budget(drained, "GW.hdf", "ENTIRE MODEL AREA")[0]
    _assert_sum(gw["Tile Drain Outflow (-)"].to_numpy(), -vals, ulps, "tile drain outflow")


def test_streams_receive_only_drains_to_streams(drained, hydrographs):
    vals, ulps, ids = hydrographs
    cols = [k for k, i in enumerate(ids) if i in TO_STREAM]
    reaches = _budget(drained, "StrmBud.hdf")
    inflow = sum(r["Tile Drain (+)"].to_numpy() for r in reaches)
    _assert_sum(inflow, -vals[:, cols], ulps[:, cols], "stream tile drain inflow")
    assert np.all(inflow < -vals.sum(axis=1)), "drains out of the model do not reach streams"


def test_subsurface_irrigation_budget(drained, heads):
    """'Subsurface Irrigation (+)' of the model area = C max(z - h, 0) at the node."""
    _, hn, uh = heads
    k = list(drained.nodes()[0]).index(SI_NODE)
    layer = _layer(drained, SI_NODE, SI_ELEV)
    head = hn[:, layer - 1, k]
    expected = SI_CDC * np.maximum(SI_ELEV - head, 0.0)
    assert np.all(expected > 0), "the subsurface irrigation is active every step"
    got = _budget(drained, "GW.hdf", "ENTIRE MODEL AREA")[0]["Subsurface Irrigation (+)"].to_numpy()
    tol = SI_CDC * (uh[:, layer - 1, k] + STOPC)
    assert np.all(np.abs(got - expected) <= tol), np.abs(got - expected).max()


SI_ID_REASON = (
    "SubIrig_New (Package_AppTileDrain.f90:377-403) never stores the ID it reads "
    "(no SubIrigs(indx)%ID = ID, unlike TileDrain_New line 292), so every subsurface "
    "irrigation has ID 0: a second one is rejected as 'Subsurface irrigation ID number 2 "
    "is used more than once!' and a hydrograph of any of them as 'Subsurface "
    "irrigation ID 1 listed for hydrograph printing is not simulated!'")


def test_several_subsurface_irrigation_nodes(scenarios):
    """Three subsurface irrigation nodes with IDs 1, 2, 3 load and run."""
    m = scenarios.model("opt_si_three")
    m.set_end("10/02/1990_24:00")
    _rewrite_tile_drains(m, si=[(1, 100, SI_ELEV, SI_CDC), (2, 216, SI_ELEV, SI_CDC), (3, 340, 250.0, SI_CDC)])
    assert m.run().n_steps == 2


def test_subsurface_irrigation_hydrograph(scenarios):
    """A hydrograph of subsurface irrigation 1 is printed: positive inflow, equal to
    the groundwater budget's 'Subsurface Irrigation (+)'."""
    m = scenarios.model("opt_si_hydrograph")
    m.set_end("10/05/1990_24:00")
    _rewrite_tile_drains(m, si_hydrographs=True)
    m.run()
    rows = out.dated_rows(m.dir / "Results" / "TileDrainFlows.out")
    si = np.array([float(r[-1]) for r in rows.values()])
    got = _budget(m, "GW.hdf", "ENTIRE MODEL AREA")[0]["Subsurface Irrigation (+)"].to_numpy()
    np.testing.assert_allclose(si, got, rtol=1e-3)


def test_subsurface_irrigation_above_ground_is_reported(scenarios):
    """Subsurface irrigation at 320 ft at node 220, whose ground surface is at 250 ft,
    is an input error the model must report."""
    m = scenarios.model("opt_si_above_ground")
    m.set_end("10/02/1990_24:00")
    _rewrite_tile_drains(m, si=[(1, 220, SI_ELEV, SI_CDC)])
    with pytest.raises(RuntimeError) as err:
        m.run()
    assert "valid aquifer layer" in str(err.value), str(err.value)[-400:]