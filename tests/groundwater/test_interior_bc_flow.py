"""A specified flow boundary condition at interior nodes, and the groundwater
node labels of the convergence table.

The SampleModel's boundary conditions are all on the edge of the grid. At an
interior node (Class_AppBC.f90 GetBoundaryFlowAtElementNodeLayer) the flow is
shared among the surrounding elements in proportion to each element's area
at that node: element e gets Q x VertexArea(e) / NodeArea. That share is what
the subregional groundwater budget (boundary inflow) and the groundwater
Z-Budget (the "Specified Flow BC" column of each element) report. Here node
221, interior and on the line between subregions 1 and 2, takes an inflow in
layer 1, and node 200 (inside subregion 1) one in layer 2: in the Z-Budget each
surrounding element gets exactly its vertex area share (the grid's own areas,
stored in the Z-Budget file), and the shares add up to the flow. A share
multiplied by the node area instead of divided by it would be off by a factor
of about 1e15.

The convergence table in the messages names the node with the largest head
change of each iteration; a groundwater node is GW_<node>_(L<layer>), from the
equation number (Package_Discretization.f90 Discretization_GetNodeLayer:
(layer - 1) x NNodes + node). Every label must name a node of the grid in a
layer of the model, and the labels must name the nodes that change most, not
one node: getting the node and layer wrong (e.g. the last node, layer 0)
fails both.
"""
import re

import numpy as np
import pytest

from iwfm_harness import groundwater as gw

END = "10/31/1990_24:00"
N_STEPS = 31
FLOWS = [(221, 1, 1.0e5), (200, 2, 4.0e4)]       # node, layer, inflow (cu.ft per day)


@pytest.fixture(scope="module")
def interior(scenarios):
    return scenarios.run("bc_interior_flow",
                         setup=lambda m: gw.add_specified_flow_bc(m, [(n, l, 0, q) for n, l, q in FLOWS]),
                         end=END)[0]


def _zbudget(model):
    import h5py
    with h5py.File(model.dir / "Results" / "GW_ZBud.hdf", "r") as f:
        data = {f"L{l}": f[f"Layer_{l}/Specified Flow BC_Inflow (+)"][()] for l in (1, 2)}
        data["out"] = [f[f"Layer_{l}/Specified Flow BC_Outflow (-)"][()] for l in (1, 2)]
        data["nodes"] = f["Attributes/SystemData%ElementNodes"][()]
        data["vertex_areas"] = f["Attributes/SystemData%ElementNodeAreas"][()]
        data["node_areas"] = f["Attributes/SystemData%NodeAreas"][()]
    return data


def test_interior_flow_is_shared_by_vertex_area(interior):
    """Each element around the node gets Q x (its area at the node) / (node area),
    every time step; the shares add up to Q; no outflow."""
    z = _zbudget(interior)
    for node, layer, q in FLOWS:
        k = np.nonzero(z["nodes"] == node)
        shares = np.sort(q * z["vertex_areas"][k] / z["node_areas"][node - 1])
        assert len(shares) == 4 and shares.min() > 0
        got = z[f"L{layer}"]
        assert got.shape[0] == N_STEPS
        # this node's elements are the only ones with a specified flow in this layer
        assert got.shape[1] == 4, got.shape
        np.testing.assert_allclose(np.sort(got, axis=1), np.broadcast_to(shares, got.shape), rtol=1e-12)
        np.testing.assert_allclose(got.sum(axis=1), q, rtol=1e-12)
    assert all(np.all(o == 0.0) for o in z["out"])


def test_convergence_table_names_grid_nodes(interior):
    """GW_<node>_(L<layer>) labels: an existing node, layer 1 or 2, and not all
    the same node."""
    log = (interior.dir / "runner.log").read_text(encoding="latin-1")
    labels = re.findall(r"^\s*\d+\s+\S+\s+\S+\s+GW_(\d+)_\(L(-?\d+)\)", log, re.M)
    assert len(labels) >= 5, labels
    n_nodes = len(interior.nodes()[0])
    nodes = {int(n) for n, _ in labels}
    layers = {int(l) for _, l in labels}
    assert nodes <= set(range(1, n_nodes + 1)) and layers <= {1, 2}, (nodes, layers)
    assert len(nodes) > 1, labels
