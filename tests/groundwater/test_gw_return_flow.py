"""Groundwater return flow (IFLAGRF 1): where the head in the top active layer
rises above the ground surface, the water above it leaves the aquifer as
surface flow to the node's destination (a stream node, a lake or outside the
model; Class_AppGW.f90 ReadGWReturnFlowDestinations, ComputeGWReturnFlow).

The SampleModel's heads stay below the ground, so its runs here start with the
layer 1 heads 3 ft above the ground surface at every node (layer 2 at the
same head), and send every node's return flow to one destination. Then, at
every time step:

- the groundwater budget's return flow (the sum over subregions) is the
  return flow the destination receives: the stream reach budgets' 'GW Return
  Flow' summed over reaches, or the lake budget's;
- some water does return (the test means something);
- every budget still balances (budgets/test_budget_files.py checks the
  SampleModel's budgets; here the groundwater and receiving budgets).

The inquiry model loaded from the inquiry data file reads the aquifer
parameters from the groundwater file again, past the return flow
destinations (AppGW GetAquiferParameters_FromFile); they must be those of the
model loaded from the inputs.
"""
import numpy as np
import pytest

import iwfm_harness as h

END = "10/31/1990_24:00"
GW_MAIN = "GW/GW_MAIN.dat"
STREAM_NODE = 5
LAKE = 1


def _set_return_flow(m, dest_type, dest):
    """IFLAGRF 1 with every node's destination, and layer 1 (and 2) initial heads
    3 ft above the ground surface."""
    path = m.sim / GW_MAIN
    lines = h._read(path)
    i_flag = next(i for i, l in enumerate(lines) if not h._is_comment(l) and "/ IFLAGRF" in l)
    lines[i_flag] = lines[i_flag].replace("0", "1", 1)
    ids, gse, _, _ = m.strata()
    rows = [f"   {int(n)}   {dest_type}   {dest}\n" for n in ids]
    lines[i_flag + 1:i_flag + 1] = rows
    # initial heads: the rows after FACTHP
    i_fact = next(i for i, l in enumerate(lines) if not h._is_comment(l) and "/ FACTHP" in l)
    heads = {int(n): float(g) + 3.0 for n, g in zip(ids, gse)}
    k = 0
    for i in range(i_fact + 1, len(lines)):
        if h._is_comment(lines[i]) or not lines[i].strip():
            continue
        n = int(lines[i].split()[0])
        lines[i] = f"   {n}   {heads[n]!r}   {heads[n]!r}\n"
        k += 1
    assert k == len(ids)
    h._write(path, lines)


def _budget(m, name):
    """[table per location], without the groundwater budget's entire model area."""
    import pywfm
    b = pywfm.IWFMBudget(str(m.dir / "Results" / name))
    try:
        names = b.get_location_names()
        return [b.get_values(i) for i, n in enumerate(names, start=1) if "ENTIRE" not in n.upper()]
    finally:
        b.close_budget_file()


def _total(tables, column):
    return sum(t[column].to_numpy() for t in tables)


@pytest.fixture(scope="module")
def to_stream(scenarios):
    return scenarios.run("gw_rf_stream", lambda m: _set_return_flow(m, 1, STREAM_NODE), end=END)[0]


@pytest.fixture(scope="module")
def to_lake(scenarios):
    return scenarios.run("gw_rf_lake", lambda m: _set_return_flow(m, 3, LAKE), end=END)[0]


def _check_balance(tables):
    for t in tables:
        cols = [c for c in t.columns if c != "Time"]
        plus = sum(t[c].to_numpy() for c in cols if c.endswith("(+)"))
        minus = sum(t[c].to_numpy() for c in cols if c.endswith("(-)"))
        disc = [c for c in cols if c.endswith("(=)")][0]
        scale = sum(np.abs(t[c].to_numpy()) for c in cols if c.endswith(("(+)", "(-)")))
        np.testing.assert_allclose(plus - minus, t[disc].to_numpy(), atol=1e-9 * scale.max() + 1e-6)


def test_return_flow_reaches_the_stream_node(to_stream):
    gwb = _budget(to_stream, "GW.hdf")
    strm = _budget(to_stream, "StrmBud.hdf")
    rf = _total(gwb, "GW Return Flow (-)")
    assert rf[0] > 1e6, rf[:3]                     # ft^3/day: the water above ground returns
    np.testing.assert_allclose(_total(strm, "GW Return Flow (+)"), rf, rtol=1e-9, atol=1e-3)
    lake = _budget(to_stream, "LakeBud.hdf")
    assert np.all(_total(lake, "GW Return Flow (+)") == 0)
    _check_balance(gwb)
    _check_balance(strm)


def test_return_flow_reaches_the_lake(to_lake):
    gwb = _budget(to_lake, "GW.hdf")
    lake = _budget(to_lake, "LakeBud.hdf")
    rf = _total(gwb, "GW Return Flow (-)")
    assert rf[0] > 1e6, rf[:3]
    np.testing.assert_allclose(_total(lake, "GW Return Flow (+)"), rf, rtol=1e-9, atol=1e-3)
    assert np.all(_total(_budget(to_lake, "StrmBud.hdf"), "GW Return Flow (+)") == 0)
    _check_balance(gwb)
    _check_balance(lake)


def aquifer_parameters(model):
    return {"input": np.array(model.get_aquifer_parameters())}


def aquifer_parameters_from_data_file(model):
    return {"from_file": np.array(model.get_aquifer_parameters())}


def test_inquiry_aquifer_parameters_with_return_flow_data(to_stream):
    """The groundwater file's return flow block (IFLAGRF 1 and a destination per
    node) is skipped when the parameters are read again for the inquiry model."""
    a = to_stream.run_api(aquifer_parameters, inquiry=True)["input"]
    b = to_stream.run_api(aquifer_parameters_from_data_file, inquiry=True, keep_inquiry_data=True)["from_file"]
    assert np.all(a > 0)
    np.testing.assert_array_equal(a, b)
