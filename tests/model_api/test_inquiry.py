"""What the library reports about a model loaded for inquiry, checked against the
PreProcessor input files and against geometry computed independently."""
import numpy as np
import pytest

import iwfm_harness as h


@pytest.fixture(scope="module")
def inquiry(scenarios):
    """Inquiry opens the results of a run (e.g. FinalLakeElev.out), so it inquires
    the model of a short run."""
    m, _ = scenarios.run("budgets", end="10/31/1990_24:00")
    return m, m.inquire()


def test_nodes_match_input(inquiry):
    m, q = inquiry
    ids, x, y = m.nodes()
    np.testing.assert_array_equal(q["node_ids"], ids)
    np.testing.assert_allclose(q["x"], x, rtol=1e-12)
    np.testing.assert_allclose(q["y"], y, rtol=1e-12)


def test_elements_match_input(inquiry):
    """Element IDs, vertices (0 for the fourth vertex of a triangle) and subregions."""
    m, q = inquiry
    ids, vertices, subregions = m.elements()
    np.testing.assert_array_equal(q["element_ids"], ids)
    config = q["element_config"]
    np.testing.assert_array_equal(config[:, :4], vertices)
    np.testing.assert_array_equal(q["subregions_by_element"], subregions)
    np.testing.assert_array_equal(np.sort(q["subregion_ids"]), np.unique(subregions))


def test_element_areas_are_polygon_areas(inquiry):
    """Each element's area is the area of the polygon through its vertices."""
    m, q = inquiry
    index = {int(n): i for i, n in enumerate(q["node_ids"])}
    areas = []
    for verts in q["element_config"]:
        pts = [index[int(n)] for n in verts if n > 0]
        # relative to the first vertex: with coordinates ~1e7 the products cancel badly
        xs, ys = q["x"][pts] - q["x"][pts[0]], q["y"][pts] - q["y"][pts[0]]
        areas.append(0.5 * abs(np.dot(xs, np.roll(ys, -1)) - np.dot(ys, np.roll(xs, -1))))
    np.testing.assert_allclose(q["element_areas"], areas, rtol=1e-10)


def test_stratigraphy_matches_input(inquiry):
    """Ground surface, and each layer's aquifer top and bottom: below the layer's
    aquitard, from the thicknesses in Strata.dat."""
    m, q = inquiry
    ids, gse, tops, bottoms = m.strata()
    np.testing.assert_array_equal(ids, q["node_ids"])
    assert int(q["n_layers"]) == tops.shape[0]
    np.testing.assert_allclose(q["gse"], gse, rtol=1e-12)
    np.testing.assert_allclose(q["top"], tops, rtol=1e-12, atol=1e-9)
    np.testing.assert_allclose(q["bottom"], bottoms, rtol=1e-12, atol=1e-9)


def test_stratigraphy_at_node_coordinates(inquiry):
    """Locating a node's coordinates in the grid and interpolating there gives the
    node's own stratigraphy."""
    _, q = inquiry
    np.testing.assert_allclose(q["xy_gse"], q["gse"], rtol=1e-10, atol=1e-6)
    np.testing.assert_allclose(q["xy_top"], q["top"], rtol=1e-10, atol=1e-6)
    np.testing.assert_allclose(q["xy_bottom"], q["bottom"], rtol=1e-10, atol=1e-6)


def _stream_reaches(model):
    """{reach id: [stream node ids]} from the preprocessor Stream.dat."""
    lines = h._read(model.pp / "Stream.dat")
    data = [lines[i] for i in h._data_lines(lines) if not lines[i].lstrip().startswith("#")]
    nrh = int(h.get_tagged_value(model.pp / "Stream.dat", "NRH"))
    rows = [l for l in data if "/" not in l]
    reaches, k = {}, 0
    for _ in range(nrh):
        head, _name = h._numbers(rows[k])
        rid, nnodes = int(head[0]), int(head[1])
        reaches[rid] = [int(h._numbers(r)[0][0]) for r in rows[k + 1:k + 1 + nnodes]]
        k += 1 + nnodes
    return reaches


def test_stream_reaches_match_input(inquiry):
    m, q = inquiry
    expected = _stream_reaches(m)
    got, k = {}, 0
    for rid, n in zip(q["reach_ids"], q["reach_sizes"]):
        got[int(rid)] = [int(v) for v in q["reach_nodes"][k:k + n]]
        k += n
    assert got == expected
    assert int(q["n_stream_nodes"]) == sum(len(v) for v in expected.values())
