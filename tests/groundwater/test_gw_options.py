"""Groundwater options the SampleModel does not use, checked against forms with
known results.

- Pumping distribution options (IOPTSK/IOPTWL, Class_Pumping.f90
  ComputerFPumpCol): pumps that share a pumping data column split it in
  proportion to FRACSK times the total area (1), the ag and urban area (2), the
  ag area (3) or the urban area (4) of the destination they serve, normalized
  over the column. So the column total is unchanged, and with option 1 two
  pumps serving subregions 1 and 2 pump in the ratio of the subregion areas,
  whether demands are computed by element (root zone v4.12) or by subregion
  (v5.0). Destinations may be a subregion, an element, an element group or
  outside the model.
- A well screen given as depths below the ground surface (PERFB > PERFT) is
  the same screen given as elevations (Class_Well.f90 Well_): identical outputs.
- Subsidence: an initial conditions file (INISUBFL) that repeats the
  parameters' interbed thickness and pre-compaction head, for v4.0 and v5.0,
  and v5.0's optional initial interbed heads equal to the initial groundwater
  heads (which it uses otherwise), change nothing; the TecPlot output
  (TPSOUTFL) starts with zero subsidence. The v4.1 all-node subsidence output
  as HDF holds the values the text version prints.
- The aquifer parameter overwrite file without subsidence (7 columns) sets the
  conductivity it lists.
- A model without wells or element pumps loads and runs; the pumping purposes
  can then not be asked for.
- Parametric grid inquiries (Class_AppGW.f90 GetGWNParametric*): with the
  parameters given node by node there are no parametric grid nodes, and with
  two parametric grids the second one's nodes, coordinates and parameters are
  those written.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, outputs as out, rootzone

END = "10/31/1990_24:00"
GW_MAIN = "GW/GW_MAIN.dat"


def _results(m):
    return m.dir / "Results"


def _no_adjustment(m):
    m.set_supply_adjust_flags(["00"] * len(m.supply_adjust_flags()))


# ----------------------------------------------------------------------
# pumping distribution options
# ----------------------------------------------------------------------
def _pump_options(options, dests=None, groups=None):
    """Element pump IOPTSK ({element: option}) and destinations ({element: (type,
    destination)}); ``groups`` {group: [elements]}; no supply adjustment."""
    def setup(m):
        _no_adjustment(m)

        def edit(f):
            e = int(f[0])
            if e in options:
                f[3] = str(options[e])
            if dests and e in dests:
                f[6], f[7] = (str(v) for v in dests[e])
            return f
        gw.edit_elem_pumps(m, edit, groups)
    return setup


def subregion_areas(model):
    areas = np.asarray(model.get_element_areas())
    sub = np.asarray(model.get_subregions_by_element())
    ids = np.asarray(model.get_subregion_ids())
    return {"areas": np.array([areas[sub == s].sum() for s in ids])}


def _column1(run):
    """Required pumping (per step) of the pumps reading column 1: 73, 193, 333."""
    return run["elem_req"][:, :3]


@pytest.fixture(scope="module")
def pump_base(scenarios):
    return scenarios.run("gw_opt_pump_base", _pump_options({}), end=END)


def test_total_area_option_splits_by_subregion_area(scenarios, pump_base):
    """IOPTSK 1: pumps 73 and 193 serve subregion 1, 333 subregion 2; they share
    column 1 in the ratio of the subregion areas, and the column total is that
    of the user fractions (1/3 each)."""
    m, r = scenarios.run("gw_opt_pump_area", _pump_options({73: 1, 193: 1, 333: 1, 134: 1, 274: 1}), end=END)
    a = m.run_api(subregion_areas)["areas"]
    q, q0 = _column1(r), _column1(pump_base[1])
    assert np.abs(q).max() > 0
    np.testing.assert_allclose(q.sum(axis=1), q0.sum(axis=1), rtol=1e-12)
    np.testing.assert_allclose(q0[:, 0], q0[:, 2], rtol=1e-12)
    np.testing.assert_allclose(q[:, 0], q[:, 1], rtol=1e-12)
    np.testing.assert_allclose(q[:, 0] / q[:, 2], a[0] / a[1], rtol=1e-10)


def test_area_options_keep_the_column_total(scenarios, pump_base):
    """IOPTSK 2, 3 and 4 with an element, an element group and a subregion as
    destinations: the pumps of column 1 still pump the column total, and the
    pumps of column 2 (zero) and those serving outside the model pump nothing."""
    m, r = scenarios.run("gw_opt_pump_mixed",
                         _pump_options({73: 2, 193: 3, 333: 4, 134: 2, 274: 3},
                                       {193: (6, 1), 333: (2, 333)}, {1: [5, 6, 7]}), end=END)
    q, q0 = _column1(r), _column1(pump_base[1])
    np.testing.assert_allclose(q.sum(axis=1), q0.sum(axis=1), rtol=1e-12)
    assert np.all(r["elem_req"][:, 3:] == 0.0)


def test_total_area_option_with_demands_by_subregion(scenarios):
    """Root zone v5.0 computes demands by subregion: IOPTSK 1 splits column 1 by
    subregion area there too."""
    def setup(m):
        rootzone.convert_to_v50(m)
        _pump_options({73: 1, 193: 1, 333: 1})(m)
    m, r = scenarios.run("gw_opt_pump_area_v50", setup, end=END)
    a = m.run_api(subregion_areas)["areas"]
    q = _column1(r)
    assert np.abs(q).max() > 0
    np.testing.assert_allclose(q[:, 0] / q[:, 2], a[0] / a[1], rtol=1e-10)


# ----------------------------------------------------------------------
# wells screened by depth
# ----------------------------------------------------------------------
def test_well_screen_as_depths(scenarios):
    """Wells screened in layer 1 given by elevations and by depths below the
    ground surface at the well (the vertex average at the element centroid, where
    the wells are): the same results, to the round-off of converting the depths
    back to elevations."""
    m1 = scenarios.run("gw_opt_wells_elev", lambda m: gw.elem_pumps_to_wells(m), end=END)[0]

    def depths(m):
        screens = gw.elem_pumps_to_wells(m)
        geo = gw.element_geometry(m)
        st = gw.node_strata(m)
        path = m.sim / gw.WELLS
        lines = h._read(path)
        for i, l in enumerate(lines):
            f = l.split()
            if not h._is_comment(l) and len(f) == 6 and int(f[0]) in screens:
                top, bot = screens[int(f[0])]
                gse = float(np.mean([st[n][0] for n in geo[int(f[0])][0]]))
                f[4], f[5] = repr(float(gse - top)), repr(float(gse - bot))
                assert float(f[5]) > float(f[4]) > 0
                lines[i] = "    " + "   ".join(f) + "\n"
        h._write(path, lines)
    m2 = scenarios.run("gw_opt_wells_depth", depths, end=END)[0]
    bad = []
    for d in h.output_differences(_results(m1), _results(m2)):
        name = d.split(":")[0].split("/")[0]
        if name.endswith(".out"):
            diff = h.numbers_close(_results(m1) / name, _results(m2) / name, rtol=1e-9)
            if diff:
                bad.append(diff)
    bad += gw.hdf_roundoff_differences(_results(m1), _results(m2), out.hdf_outputs(_results(m1)), rtol=1e-9)
    assert not bad, bad[:6]


# ----------------------------------------------------------------------
# subsidence
# ----------------------------------------------------------------------
SUBS = "GW/Subsidence.dat"


def _subsidence_ic(m):
    """INISUBFL with the parameters' values: interbed thickness 10 ft and
    pre-compaction head 99999 ft in both layers at every node; and TecPlot output."""
    ids, _, _ = m.nodes()
    rows = [f"    {int(n)}   10.0   10.0   99999.0   99999.0\n" for n in ids]
    h._write(m.sim / "GW" / "SubsIC.dat", ["    1.0     / FACT\n"] + rows)
    gw.set_entry(m.sim / SUBS, "INISUBFL", r"GW\SubsIC.dat")
    gw.set_entry(m.sim / SUBS, "TPSOUTFL", r"..\Results\TecPlotSubs.out")


def _v50(m):
    gw.convert_subsidence(m, "5.0", interbed_dz="1.0", kv="1.0", neq="1.0")


def _interbed_heads(heads):
    """v5.0 initial interbed heads ``heads`` (layers x nodes)."""
    def setup(m):
        _v50(m)
        ids, _, _ = m.nodes()
        path = m.sim / SUBS
        lines = h._read(path)
        rows = ["    " + "   ".join([str(int(n))] + [repr(float(x)) for x in heads[:, k]]) + "\n"
                for k, n in enumerate(ids)]
        h._write(path, lines + ["    1.0     / FACTHI\n"] + rows)
    return setup


@pytest.mark.parametrize("version", ["4.0", "5.0"])
def test_subsidence_initial_conditions_file(scenarios, version):
    """An initial conditions file that repeats the parameters changes nothing;
    the TecPlot subsidence output is written, zero at the start."""
    base_setup = _v50 if version == "5.0" else None
    base = scenarios.run(f"gw_opt_subs_{version}", base_setup, end=END)[0]

    def setup(m):
        if version == "5.0":
            _v50(m)
        _subsidence_ic(m)
    m = scenarios.run(f"gw_opt_subs_ic_{version}", setup, end=END)[0]
    diffs = h.output_differences(_results(base), _results(m))
    assert diffs == [f"TecPlotSubs.out: only in {_results(m)}"], diffs
    text = (_results(m) / "TecPlotSubs.out").read_text(encoding="latin-1")
    assert "SUBSIDENCE1" in text and "SUBSIDENCE2" in text


def test_subsidence_v50_initial_interbed_heads(scenarios):
    """v5.0 initial interbed heads equal to the initial groundwater heads (with the
    specified heads applied: the first record of GWHeadAll.out), which v5.0 uses
    when none are given: identical outputs."""
    base = scenarios.run("gw_opt_subs_5.0", _v50, end=END)[0]
    _, heads = gw.read_ts_output(_results(base) / "GWHeadAll.out")
    m = scenarios.run("gw_opt_subs_ibh", _interbed_heads(heads[0]), end=END)[0]
    assert not h.output_differences(_results(base), _results(m))


def test_subsidence_v41_all_nodes_as_hdf(scenarios):
    """The v4.1 subsidence of every node and layer written to HDF holds, at every
    print-out, the values the text file prints (4 decimals), starting from zero."""
    import h5py
    mt = scenarios.run("gw_opt_subs41_txt", lambda m: gw.convert_subsidence(m, "4.1", r"..\Results\SubsAll.out"),
                       end=END)[0]
    mh = scenarios.run("gw_opt_subs41_hdf", lambda m: gw.convert_subsidence(m, "4.1", r"..\Results\SubsAll.hdf"),
                       end=END)[0]
    _, txt = gw.read_ts_output(_results(mt) / "SubsAll.out")
    txt = txt.reshape(txt.shape[0], -1)
    with h5py.File(_results(mh) / "SubsAll.hdf", "r") as f:
        data = f["SubsidenceAtAllNodes"][()]
    assert data.shape[1] == txt.shape[1] or data.shape[0] == txt.shape[1]
    if data.shape[1] != txt.shape[1]:
        data = data.T
    assert np.all(data[0] == 0.0)
    assert data.shape[0] == txt.shape[0]
    np.testing.assert_allclose(data, txt, rtol=0, atol=5.0001e-5)
    assert np.abs(txt).max() > 0


# ----------------------------------------------------------------------
# overwrite file without subsidence
# ----------------------------------------------------------------------
def aquifer_kh(model):
    return {"kh": np.asarray(model.get_aquifer_horizontal_k())}


def test_overwrite_file_without_subsidence(scenarios):
    """Without subsidence the overwrite file has 7 columns: node 10's layer 2
    conductivity becomes 40 ft/day (1.6667 ft/hour), every other value stays 50."""
    m = scenarios.model("gw_opt_overwrite_nosubs")
    gw.set_entry(m.sim / GW_MAIN, "SUBSFL", "")
    h._write(m.sim / "GW" / "Overwrite.dat", [
        "    1                          / NWRITE\n",
        "   1.0   1.0   1.0   1.0   1.0   1.0   1.0\n",
        "    1hour                      / TUNITKH\n",
        "    1day                       / TUNITV\n",
        "    1day                       / TUNITL\n",
        f"   10   2   {40.0 / 24.0!r}   -1   -1   -1   -1\n"])
    gw.set_entry(m.sim / GW_MAIN, "OVRWRTFL", r"GW\Overwrite.dat")
    kh = m.run_api(aquifer_kh)["kh"]
    expected = np.full_like(kh, 50.0)
    expected[1, 9] = 40.0
    np.testing.assert_allclose(kh, expected, rtol=1e-12)


# ----------------------------------------------------------------------
# no pumping
# ----------------------------------------------------------------------
def pumping_counts(model):
    out = {"n_wells": np.array(model.get_n_wells()), "n_elem": np.array(model.get_n_element_pumps())}
    try:
        model.get_well_pumping_purpose()
        out["purpose_refused"] = np.array(False)
    except Exception as e:      # noqa: BLE001
        out["purpose_refused"] = np.array("Pumping is not simulated" in str(e))
    return out


def test_model_without_pumping(scenarios):
    """Neither wells nor element pumps: the model runs, has no pumps, and refuses
    to report pumping purposes."""
    def setup(m):
        gw.set_entry(m.sim / gw.PUMP_MAIN, "ELEMPUMPFL", "")
    m, r = scenarios.run("gw_opt_no_pumping", setup, end="10/05/1990_24:00")
    assert r.n_steps == 5
    c = m.run_api(pumping_counts)
    assert int(c["n_wells"]) == 0 and int(c["n_elem"]) == 0
    assert bool(c["purpose_refused"])


# ----------------------------------------------------------------------
# a triangular element
# ----------------------------------------------------------------------
TRI_ELEMENT = 250            # vertices 262 263 284 283 (row 13, column 10 of the 20 x 20 grid)


def element_areas(model):
    return {"areas": np.asarray(model.get_element_areas())}


def test_triangular_element(scenarios):
    """Element 250 written as the triangle 262-263-284 leaves a triangular gap
    (262-284-283) in the grid: the model warns about the gap, the element's area
    is half the square's, and the model runs (the finite element integrals of
    triangles, Class_Grid.f90 TRI_*), with a groundwater hydrograph at an x-y
    point inside the triangle."""
    def setup(m):
        path = m.pp / "Element.dat"
        lines = h._read(path)
        hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and l.split()[:5] == ["250", "262", "263", "284", "283"]]
        assert len(hits) == 1
        f = lines[hits[0]].split()
        f[4] = "0"
        lines[hits[0]] = "    " + "    ".join(f) + "\n"
        h._write(path, lines)
        # hydrograph 1 (x-y) inside the triangle: node 263 is at (570000, 4424000) m
        gwm = m.sim / GW_MAIN
        g = h._read(gwm)
        k = [i for i, l in enumerate(g) if not h._is_comment(l) and re.match(r"^\s*1\s+0\s+1\s+574000\.0\s+4440000\.0", l)]
        assert len(k) == 1
        g[k[0]] = "     1      0         1        569500.0     4424300.0              GWHyd1\n"
        h._write(gwm, g)
    m, r = scenarios.run("gw_opt_triangle", setup, end=END)
    assert r.n_steps == 31
    assert "The following nodes define a gap in the grid!" in r.log
    _, heads = gw.read_ts_output(_results(m) / "GWHyd.out")     # (loading the model again rewrites the outputs)
    assert np.all(np.isfinite(heads)) and heads[:, 0, 0].min() > 0
    a = m.run_api(element_areas)["areas"]
    assert a[TRI_ELEMENT - 1] == pytest.approx(0.5 * a[TRI_ELEMENT - 2], rel=1e-12)


# ----------------------------------------------------------------------
# face flows at the model boundary
# ----------------------------------------------------------------------
def test_face_flow_at_boundary_faces(scenarios):
    """Face flow hydrographs at boundary faces add the boundary flows
    (GWHydrograph.f90 FaceFlowOutput_PrintResults, Class_AppBC.f90
    GetBoundaryFlowAtFaceLayer): on the west edge (specified heads, equal faces)
    each node's boundary flow is split equally between its two boundary faces, so
    the flow across face 22-43 is half the boundary flows at nodes 22 and 43; on
    the north edge face 432-433 carries small watershed 1's baseflow into nodes 432
    and 433."""
    def setup(m):
        gw.set_boundary_flow_nodes(m, [(1, 22), (1, 43)])
        path = m.sim / GW_MAIN
        lines = h._read(path)
        idx = [i for i, l in enumerate(lines) if not h._is_comment(l) and re.search(r"FaceFlow\d", l)]
        assert len(idx) == 3
        lines[idx[0]] = "    1   1   22    43   FaceFlow1\n"
        lines[idx[1]] = "    2   1   432   433   FaceFlow2\n"
        h._write(path, lines)
    m = scenarios.run("gw_opt_boundary_faces", setup, end=END)[0]
    rows = out.dated_rows(_results(m) / "FaceFlow.out")
    bc = out.dated_rows(_results(m) / "BoundaryFlow.out")
    assert len(rows) == len(bc) > 30
    for t, f in rows.items():
        face, ulp_face = out.tokens_to_arrays(f[:2])
        q, ulp_q = out.tokens_to_arrays(bc[t])
        assert abs(abs(face[0]) - 0.5 * abs(q.sum())) <= ulp_face[0] + 0.5 * ulp_q.sum() + 1e-12, t
    assert any(float(f[1]) != 0.0 for f in rows.values())


# ----------------------------------------------------------------------
# small watersheds starting dry
# ----------------------------------------------------------------------
def test_small_watersheds_starting_dry(scenarios):
    """Small watersheds that start with no soil moisture and no groundwater
    storage (Class_BaseAppSmallWatershed.f90 Simulate: the moisture tolerance is
    then relative to the total porosity) still balance their groundwater budgets
    every day, and their root zone budgets to the routing tolerance."""
    import pywfm

    def setup(m):
        path = m.sim / "SWShed.dat"
        lines = h._read(path)
        n = 0
        for i, l in enumerate(lines):
            f = l.split()
            if not h._is_comment(l) and len(f) == 3 and "/" not in l and f[0] in ("1", "2", "3") \
                    and f[2] == "7.0":
                lines[i] = f"      {f[0]}      0.0     0.0\n"
                n += 1
        assert n == 3
        h._write(path, lines)
    m = scenarios.run("gw_opt_swshed_dry", setup, end=END)[0]
    b = pywfm.IWFMBudget(str(_results(m) / "SWShed.hdf"))
    try:
        names = b.get_location_names()
        for k, name in enumerate(names, start=1):
            df = b.get_values(k)
            cols = [c for c in df.columns if c != "Time"]
            scale = max(np.abs(df[c].to_numpy(dtype=float)).max() for c in cols)
            disc = [c for c in cols if "Discrepancy" in c]
            assert disc and scale > 0, (name, cols)
            for c in disc:
                # the soil moisture routing converges to TOLER (0.001) of the moisture: the root
                # zone balances to that (the SampleModel's own run to about 1e-4 of the flows)
                rtol = 1e-3 if c.startswith("Root Zone") else 1e-9
                assert np.abs(df[c].to_numpy(dtype=float)).max() <= rtol * scale, (name, c)
    finally:
        b.close_budget_file()


# ----------------------------------------------------------------------
# stratigraphy at a point
# ----------------------------------------------------------------------
def stratigraphy_at_points(model):
    gse, tops, bottoms = model.get_stratigraphy_atXYcoordinate(560000.0, 4410000.0, 3.2808, 5)
    out = {"gse": np.array(gse), "tops": np.asarray(tops), "bottoms": np.asarray(bottoms)}
    try:
        model.get_stratigraphy_atXYcoordinate(9.0e6, 9.0e6, 3.2808, 5)
        out["outside"] = np.array("no error")
    except Exception as e:      # noqa: BLE001
        out["outside"] = np.array(str(e))
    return out


def test_stratigraphy_at_a_point(scenarios):
    """Inside the model the stratigraphy at a point is that of the nodes around it
    (all at 500 ft ground surface, layers 500-0 and -10 to -110 ft there); a point
    outside the model area is refused with a message."""
    m = scenarios.model("gw_opt_strat_xy")
    r = m.run_api(stratigraphy_at_points)
    assert float(r["gse"]) == 500.0
    np.testing.assert_allclose(r["tops"], [500.0, -10.0])
    np.testing.assert_allclose(r["bottoms"], [0.0, -110.0])
    assert "Location described by a coordinate cannot be located in the model area!" in str(r["outside"])


# ----------------------------------------------------------------------
# parametric grid inquiries
# ----------------------------------------------------------------------
def parametric(model):
    n = model.get_n_parametric_grids()
    out = {"n_grids": np.array(n)}
    if n == 0:
        out["n_nodes"] = np.array(model.get_n_parametric_nodes(1))
        out["n_elements"] = np.array(model.get_n_parametric_elements(1))
        return out
    x, y = model.get_parametric_node_coordinates(2)
    out.update({"n_nodes": np.array(model.get_n_parametric_nodes(2)),
                "n_elements": np.array(model.get_n_parametric_elements(2)),
                "x": x, "y": y, "kh": model.get_parametric_aquifer_parameters(2)["horizontal_k"]})
    return out


def _node_by_node(m):
    path = m.sim / GW_MAIN
    lines = h._read(path)
    data = [i for i, l in enumerate(lines) if l.strip() and not h._is_comment(l)]
    i_group = next(i for i in data if re.search(r"/\s*NGROUP\b", lines[i]))
    i_tunitl = next(i for i in data if re.search(r"/\s*TUNITL\b", lines[i]))
    i_nebk = next(i for i in data if re.search(r"/\s*NEBK\b", lines[i]))
    lines[i_group] = "     0                          / NGROUP\n"
    ids, _, _ = m.nodes()
    rows = []
    for n in ids:
        rows.append(f"  {int(n):5d}   50.0   1.0   0.25   0.2   1.0\n")
        rows.append("          50.0   1.0   0.25   0.2   1.0\n")
    keep = [l for j, l in enumerate(lines[i_tunitl + 1:i_nebk], start=i_tunitl + 1) if j not in data]
    h._write(path, lines[:i_tunitl + 1] + keep + rows + lines[i_nebk:])


def _two_groups(m):
    """The parametric group split in two: nodes 1-220 and 221-441, the second
    group's one parametric node at (1000, 2000) with Kh 30 in both layers."""
    path = m.sim / GW_MAIN
    lines = h._read(path)
    data = [i for i, l in enumerate(lines) if l.strip() and not h._is_comment(l)]
    i_group = next(i for i in data if re.search(r"/\s*NGROUP\b", lines[i]))
    i_range = next(i for i in data if lines[i].strip() == "1-441")
    i_nebk = next(i for i in data if re.search(r"/\s*NEBK\b", lines[i]))
    lines[i_group] = "     2                          / NGROUP\n"
    lines[i_range] = "   1-220\n"
    group = lines[i_range:i_nebk]
    second = "".join(group).replace("1-220", "221-441")
    # parametric node IDs continue from the first grid's: node 2
    second = re.sub(r"(\n\s*)1(\s+)-15000\.0(\s+)-15000\.0(\s+)50\.00", r"\g<1>2\g<2>1000.0\g<3>2000.0\g<4>30.00",
                    second)
    second = re.sub(r"(\n\s+)50\.00(\s+1\.0\s+0\.25)", r"\g<1>30.00\2", second)
    assert second.count("30.00") == 2, second
    lines[i_nebk:i_nebk] = [second]
    h._write(path, lines)


def test_parametric_grid_inquiries(scenarios):
    """No parametric grid (NGROUP 0): no grids, no nodes, no elements. Two grids:
    the second has one node, no element, at (1000, 2000) times FX, Kh 30."""
    m0 = scenarios.model("gw_opt_param_none")
    _node_by_node(m0)
    r0 = m0.run_api(parametric)
    assert int(r0["n_grids"]) == 0 and int(r0["n_nodes"]) == 0 and int(r0["n_elements"]) == 0
    m2 = scenarios.model("gw_opt_param_two")
    _two_groups(m2)
    r2 = m2.run_api(parametric)
    assert int(r2["n_grids"]) == 2 and int(r2["n_nodes"]) == 1 and int(r2["n_elements"]) == 0
    np.testing.assert_allclose([r2["x"][0], r2["y"][0]], [1000.0 * 3.2808, 2000.0 * 3.2808], rtol=1e-12)
    np.testing.assert_allclose(r2["kh"], 30.0, rtol=1e-12)
