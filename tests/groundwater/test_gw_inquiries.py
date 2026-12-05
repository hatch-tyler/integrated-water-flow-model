"""Groundwater inquiries through the library that read the groundwater input
and output files, in the forms the SampleModel does not use.

- Parametric grids with elements (Class_AppGW.f90 GetGWNParametric*,
  GetGWParametric*): three groups, the first and third with four parametric
  nodes and one element around the whole model, the second with one node and
  no element, all with the SampleModel's parameter values (so the aquifer
  parameters are the SampleModel's). The inquiries for each grid skip the
  groups before it (with and without elements) and return the nodes,
  coordinates, element vertices and parameters written; a grid without
  elements has no element vertices. Without any parametric grid (parameters
  node by node) the inquiries return no coordinates, no vertices and the
  missing-value -999 parameters.
- Initial heads (GetGWHeadsIC) are read past parametric groups with elements,
  past parameters given node by node and past groundwater return flow
  destinations (IFLAGRF 1): those of the file.
- Heads at all nodes of a layer (GetGWHeads_ForALayer) are read from the HDF
  copy of the all-heads output the model writes when it is loaded for inquiry,
  from the text output or from a DSS output (AllHeadOutFile_ForInquiry_New):
  the same heads. Without an all-heads output the inquiry is refused with a
  message.
- The average depth to groundwater weighted by ag pumping, by subregion and by
  zone (GetSubregionAgPumpingAverageDepthToGW, GetZoneAgPumpingAverageDepthToGW)
  counts wells as it counts element pumps: element pumps pumping layer 1 only
  and wells screened in layer 1 at their centroids pump the same nodes
  (groundwater/test_wells.py), so they give the same averages.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, outputs as out

GW_MAIN = "GW/GW_MAIN.dat"
SHORT = "10/05/1990_24:00"
PARAM_ROW1 = "50.00    1.0     0.25      0.20        1.0"     # Kh Ss Sy Kv(aquitard) Kv, layers 1 and 2


def _gw_lines(m):
    path = m.sim / GW_MAIN
    lines = h._read(path)
    data = [i for i, l in enumerate(lines) if l.strip() and not h._is_comment(l)]
    return path, lines, data


# corners (m, times FX 3.2808) of a parametric element around the model
CORNERS = [(0.0, 0.0), (2.0e6, 0.0), (2.0e6, 1.0e7), (0.0, 1.0e7)]


def _three_groups(m):
    """Parametric groups: nodes 1-150 (parametric nodes 1-4, element 1), 151-300
    (node 5 at (1000, 2000), no element), 301-441 (nodes 6-9, element 1)."""
    path, lines, data = _gw_lines(m)
    i_group = next(i for i in data if re.search(r"/\s*NGROUP\b", lines[i]))
    i_range = next(i for i in data if lines[i].strip() == "1-441")
    i_nebk = next(i for i in data if re.search(r"/\s*NEBK\b", lines[i]))
    lines[i_group] = "     3                          / NGROUP\n"

    def node(k, x, y):
        return [f"    {k}   {x!r}   {y!r}   {PARAM_ROW1}\n", f"                                {PARAM_ROW1}\n"]

    def group(nodes, ndp, elements, first, corners):
        # the node list is a block of lines ended by a comment line
        b = [f"   {nodes}\n", "C\n", f"     {ndp}                          / NDP\n",
             f"     {len(elements)}                          / NEP\n", "C\n"]
        b += [f"     {k}     " + "     ".join(str(v) for v in e) + "\n" for k, e in enumerate(elements, start=1)]
        b += ["C\n"] if elements else []
        for k, (x, y) in enumerate(corners, start=first):
            b += node(k, x, y)
        return b + ["C\n"]

    block = group("1-150", 4, [(1, 2, 3, 4)], 1, CORNERS) + group("151-300", 1, [], 5, [(1000.0, 2000.0)]) \
        + group("301-441", 4, [(6, 7, 8, 9)], 6, CORNERS)
    h._write(path, lines[:i_range] + block + lines[i_nebk:])


def _node_by_node(m, return_flow=False):
    """Parameters node by node (NGROUP 0), the SampleModel's values; with
    ``return_flow`` IFLAGRF 1, every node's return flow to stream node 5."""
    path, lines, data = _gw_lines(m)
    i_group = next(i for i in data if re.search(r"/\s*NGROUP\b", lines[i]))
    i_tunitl = next(i for i in data if re.search(r"/\s*TUNITL\b", lines[i]))
    i_nebk = next(i for i in data if re.search(r"/\s*NEBK\b", lines[i]))
    lines[i_group] = "     0                          / NGROUP\n"
    ids, _, _ = m.nodes()
    rows = []
    for n in ids:
        rows += [f"  {int(n):5d}   {PARAM_ROW1}\n", f"          {PARAM_ROW1}\n"]
    rows.append("C  end of the node rows (a block: GetGWHeadsIC skips it as one)\n")
    keep = [l for j, l in enumerate(lines[i_tunitl + 1:i_nebk], start=i_tunitl + 1) if j not in data]
    lines = lines[:i_tunitl + 1] + keep + rows + lines[i_nebk:]
    if return_flow:
        i_flag = next(i for i, l in enumerate(lines) if not h._is_comment(l) and "/ IFLAGRF" in l)
        lines[i_flag] = lines[i_flag].replace("0", "1", 1)
        lines[i_flag + 1:i_flag + 1] = [f"   {int(n)}   1   5\n" for n in ids]
    h._write(path, lines)


def _initial_heads_in_file(m):
    """(layers x nodes) initial heads of GW_MAIN.dat (the rows after FACTHP, FACTHP 1)."""
    path, lines, data = _gw_lines(m)
    i_fact = next(i for i in data if re.search(r"/\s*FACTHP\b", lines[i]))
    assert float(lines[i_fact].split()[0]) == 1.0
    rows = [[float(v) for v in lines[i].split()[1:3]] for i in data if i > i_fact]
    return np.array(rows).T


def parametric_inquiries(model):
    out = {"n_grids": np.array(model.get_n_parametric_grids()),
           "heads_ic": np.asarray(model.get_gw_heads_initial_conditions()),
           "kh": np.asarray(model.get_aquifer_horizontal_k()),
           "sy": np.asarray(model.get_aquifer_specific_yield())}
    for g in range(1, max(int(out["n_grids"]), 1) + 1):
        out[f"n_nodes{g}"] = np.array(model.get_n_parametric_nodes(g))
        out[f"n_elements{g}"] = np.array(model.get_n_parametric_elements(g))
        x, y = model.get_parametric_node_coordinates(g)
        out[f"x{g}"], out[f"y{g}"] = x, y
        out[f"vertices{g}"] = model.get_parametric_element_vertices(g, 1)
        p = model.get_parametric_aquifer_parameters(g)
        out[f"kh{g}"], out[f"sy{g}"] = p["horizontal_k"], p["specific_yield"]
    return out


@pytest.fixture(scope="module")
def base_parameters(scenarios):
    return scenarios.model("gwi_param_base").run_api(parametric_inquiries)


def test_parametric_grids_with_elements(scenarios, base_parameters):
    """Three parametric groups: each grid's nodes, coordinates, element vertices
    and parameters are those written, and the aquifer parameters and initial
    heads are the SampleModel's."""
    m = scenarios.model("gwi_param_three")
    _three_groups(m)
    r = m.run_api(parametric_inquiries)
    assert int(r["n_grids"]) == 3
    assert [int(r[f"n_nodes{g}"]) for g in (1, 2, 3)] == [4, 1, 4]
    assert [int(r[f"n_elements{g}"]) for g in (1, 2, 3)] == [1, 0, 1]
    fx = 3.2808
    for g in (1, 3):
        np.testing.assert_allclose(r[f"x{g}"], [c[0] * fx for c in CORNERS], rtol=1e-12)
        np.testing.assert_allclose(r[f"y{g}"], [c[1] * fx for c in CORNERS], rtol=1e-12)
    np.testing.assert_allclose([r["x2"][0], r["y2"][0]], [1000.0 * fx, 2000.0 * fx], rtol=1e-12)
    assert list(r["vertices1"]) == [1, 2, 3, 4]
    assert list(r["vertices2"]) == [0, 0, 0, 0]
    assert list(r["vertices3"]) == [6, 7, 8, 9]
    for g in (1, 2, 3):
        np.testing.assert_allclose(r[f"kh{g}"], 50.0, rtol=1e-12)
        np.testing.assert_allclose(r[f"sy{g}"], 0.25, rtol=1e-12)
    np.testing.assert_allclose(r["kh"], base_parameters["kh"], rtol=1e-12)
    np.testing.assert_allclose(r["sy"], base_parameters["sy"], rtol=1e-12)
    np.testing.assert_array_equal(r["heads_ic"], _initial_heads_in_file(m))


def test_no_parametric_grid(scenarios, base_parameters):
    """Parameters node by node, with return flow destinations: no parametric
    nodes, coordinates or vertices, parameters -999; the initial heads are read
    past the node rows and the return flow destinations."""
    m = scenarios.model("gwi_param_none")
    _node_by_node(m, return_flow=True)
    r = m.run_api(parametric_inquiries)
    assert int(r["n_grids"]) == 0 and int(r["n_nodes1"]) == 0 and int(r["n_elements1"]) == 0
    assert r["x1"].size == 0 and r["y1"].size == 0
    assert list(r["vertices1"]) == [0, 0, 0, 0]
    np.testing.assert_array_equal(r["heads_ic"], _initial_heads_in_file(m))
    np.testing.assert_allclose(r["kh"], base_parameters["kh"], rtol=1e-12)


# ----------------------------------------------------------------------
# heads at all nodes of a layer
# ----------------------------------------------------------------------
def layer_heads(model):
    out = {}
    for layer in (1, 2):
        try:
            dates, heads = model.get_gwheads_foralayer(layer, "10/01/1990_24:00", "10/05/1990_24:00")
            out[f"dates{layer}"] = np.array([str(d) for d in dates])
            out[f"heads{layer}"] = np.asarray(heads, dtype=float)
        except Exception as e:      # noqa: BLE001
            out[f"error{layer}"] = np.array(str(e))
    return out


def _run_short(scenarios, name, setup=None):
    return scenarios.run(name, setup, end=SHORT)[0]


@pytest.fixture(scope="module")
def all_heads_text(scenarios):
    """Run with the SampleModel's all-heads text output; (model, the heads of each
    layer read back for inquiry, from the HDF copy written when the model is
    loaded for inquiry)."""
    m = _run_short(scenarios, "gwi_allheads_txt")
    r = m.run_api(layer_heads, inquiry=True)
    assert (m.dir / "Results" / "GWHeadAll.hdf").exists()
    return m, r


def test_layer_heads_from_text_output(all_heads_text):
    """The heads of each layer, one row per day, end with the end-of-simulation
    heads (FinalGWHeads.out, 6 decimals; the all-heads output has 4)."""
    m, r = all_heads_text
    final = out.final_state(m.dir / "Results" / "FinalGWHeads.out")
    for layer in (1, 2):
        assert f"error{layer}" not in r, r
        assert r[f"heads{layer}"].shape[0] == 5
        np.testing.assert_allclose(r[f"heads{layer}"][-1], final[:, layer - 1], rtol=0, atol=6e-5)


def test_layer_heads_from_dss_output(scenarios, all_heads_text):
    """With the all-heads output in a DSS file the heads of a layer are read from
    its records: those of the text output."""
    def setup(m):
        gw.set_entry(m.sim / GW_MAIN, "GWALLOUTFL", r"..\Results\GWHeadAll.dss")
    m = _run_short(scenarios, "gwi_allheads_dss", setup)
    r = m.run_api(layer_heads, inquiry=True)
    _, with_hdf = all_heads_text
    for layer in (1, 2):
        assert f"error{layer}" not in r, r
        np.testing.assert_array_equal(r[f"dates{layer}"], with_hdf[f"dates{layer}"])
        np.testing.assert_allclose(r[f"heads{layer}"], with_hdf[f"heads{layer}"], rtol=1e-6)


def test_layer_heads_without_all_heads_output(scenarios):
    """Without an all-heads output the heads of a layer cannot be retrieved: the
    inquiry stops with a message saying so."""
    m = _run_short(scenarios, "gwi_allheads_none", lambda m: gw.set_entry(m.sim / GW_MAIN, "GWALLOUTFL", ""))
    r = m.run_api(layer_heads, inquiry=True)
    flat = re.sub(r"\s*\n\s*\*?\s*", " ", str(r["error1"]))
    assert "cannot be retrieved" in flat and "was not generated" in flat, flat


# ----------------------------------------------------------------------
# ag pumping weighted depth to groundwater with wells
# ----------------------------------------------------------------------
def ag_pumping_depth(model):
    for _ in range(5):
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        model.advance_state()
    elems = np.asarray(model.get_element_ids())
    zones = np.asarray(model.get_subregions_by_element())
    return {"subregions": np.asarray(model.get_subregion_ag_pumping_average_depth_to_water(), dtype=float),
            "zones": np.asarray(model.get_zone_ag_pumping_average_depth_to_water(elems, zones), dtype=float),
            "pump_elements": np.asarray(model.get_n_wells() + model.get_n_element_pumps())}


def test_ag_pumping_depth_to_groundwater_with_wells(scenarios):
    """Element pumps pumping layer 1 and the same pumps as wells screened in
    layer 1: the same ag-pumping weighted depths to groundwater by subregion, and
    by zone (zones = subregions) the same as by subregion."""
    m_elem = scenarios.model("gwi_depth_elem")
    gw.set_elem_pump_layer_fractions(m_elem, [1.0, 0.0])
    m_well = scenarios.model("gwi_depth_well")
    gw.elem_pumps_to_wells(m_well, layers=(1,))
    for m in (m_elem, m_well):
        m.set_end("10/31/1990_24:00")
    r_elem = m_elem.run_api(ag_pumping_depth)
    r_well = m_well.run_api(ag_pumping_depth)
    assert int(r_elem["pump_elements"]) == int(r_well["pump_elements"]) == 5
    d = np.ravel(r_well["subregions"])
    assert np.all(np.isfinite(d)) and np.abs(d).max() > 0, d
    np.testing.assert_allclose(r_well["subregions"], r_elem["subregions"], rtol=1e-12)
    n = np.ravel(r_well["subregions"]).size
    np.testing.assert_allclose(np.ravel(r_well["zones"])[:n], d, rtol=1e-12)
