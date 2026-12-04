"""Where the root zone's surface flows go: the v4.12 surface flow destinations.

Every element of a v4.12 root zone sends the surface flow of each land use (ag
runoff, return flow and pond drain; urban indoor return flow; urban outdoor
runoff and return flow; native/riparian runoff) to a column of the surface flow
destination file, which names a stream node, a lake, the groundwater under an
element (ID -1: the element itself) or the outside of the model. The SampleModel
sends everything to two stream nodes (18 for subregion 1, 6 for subregion 2).

The root zone is simulated before its surface flows are routed, so moving them
does not change the root zone (only the budget's "Surface Flow to GW" columns
and the infiltration and percolation that include them); the flows must arrive,
whole, where they are sent. Where a change of destination changes the stream
flows, the diversions that take water from the streams change in the last bits
and so do the deliveries and everything downstream of them: such comparisons
are to round-off (ROUNDOFF times the largest value of the table).

In the window used (October to March) there is no ag irrigation, so ag return
flow is zero and urban return flow small.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "03/31/1991_24:00"
ROUNDOFF = 1e-12
STREAM_AQUIFER_OUTPUTS = ("GW.hdf", "GW_ZBud.hdf", "StrmBud.hdf", "StrmNodeBud.hdf", "LakeBud.hdf",
                          "UnsatZoneBud.hdf", "UnsatZone_ZBud.hdf", "SWShed.hdf", "DiverDetail.hdf")
LAND_USES = ("Ag.", "Urban", "Native&Riparian")
RUNOFF = {"Ag.": "Ag. Runoff", "Urban": "Urban Runoff", "Native&Riparian": "Native&Riparian Veg. Runoff"}
GW_SOURCES = ("Ag", "Urban Indrs", "Urban Outdrs", "Native Veg")
TO_GW = (rootzone.DEST_GW, -1)


VELOCITIES = "TecPlotGWVelocities.out"


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)[0]


def _assert_numbers_close(path_a, path_b):
    """Two text outputs: the same words, and numbers equal to ROUNDOFF times the
    largest number of the file."""
    ta, tb = path_a.read_text().split(), path_b.read_text().split()
    assert len(ta) == len(tb), f"{path_a.name}: {len(ta)} and {len(tb)} words"
    na, nb, words = [], [], []
    for a, b in zip(ta, tb):
        try:
            na.append(float(a))
            nb.append(float(b))
        except ValueError:
            words.append((a, b))
    assert all(a == b for a, b in words), path_a.name
    na, nb = np.array(na), np.array(nb)
    worst = np.abs(na - nb).max(initial=0.0)
    assert worst <= ROUNDOFF * np.abs(na).max(initial=0.0), f"{path_a.name}: numbers differ by {worst:g}"


def _totals(model, name):
    return rootzone.budget_totals(model.dir / "Results" / name)


def _location(model, name, loc):
    import pywfm
    b = pywfm.IWFMBudget(str(model.dir / "Results" / name))
    try:
        v = b.get_values(loc)
        return {c: v[c].to_numpy(float) for c in v.columns if c != "Time"}
    finally:
        b.close_budget_file()


def _assert_close(a, b, scale, what, rtol=ROUNDOFF):
    err = np.abs(np.asarray(a) - np.asarray(b)).max()
    assert err <= rtol * max(scale, 1.0), f"{what}: differs by {err:.3e} (scale {scale:.3e})"


def _table_scale(table):
    return max(np.abs(v).max() for v in table.values())


def _sfgw(table, lu):
    """A land use's 'Surface Flow to GW' columns, summed (budget titles of v4.12)."""
    cols = [k for k in table if k.startswith(lu) and "Surface Flow to GW" in k]
    assert len(cols) == 4, (lu, cols)
    return sum(table[k] for k in cols)


def _col(table, lu, suffix):
    """The column of a land use whose title ends with ``suffix``."""
    hits = [k for k in table if k.startswith(lu) and k.endswith(suffix)]
    assert len(hits) == 1, (lu, suffix, hits)
    return table[hits[0]]


@pytest.fixture(scope="module")
def v412(scenarios):
    return _run(scenarios, "rz_v412", None)


@pytest.fixture(scope="module")
def to_gw(scenarios):
    """Every land use of every element drains to the groundwater under it."""
    def setup(m):
        cols = rootzone.destination_columns(m)
        rootzone.set_surface_flow_destinations(m, [(1, 18), (1, 6), TO_GW], {e: (3, 3, 3, 3) for e in cols})
    return _run(scenarios, "rz_dest_all_gw", setup)


@pytest.fixture(scope="module")
def split(scenarios):
    """Ag lands drain to their stream node as before, urban indoor return flow to
    the groundwater under the element, urban outdoor flows to lake 1, and native
    and riparian runoff out of the model."""
    def setup(m):
        cols = rootzone.destination_columns(m)
        rootzone.set_surface_flow_destinations(
            m, [(1, 18), (1, 6), TO_GW, (rootzone.DEST_LAKE, 1), (rootzone.DEST_OUTSIDE, 0)],
            {e: (c[0], 3, 4, 5) for e, c in cols.items()})
    return _run(scenarios, "rz_dest_split", setup)


def test_same_destinations_through_other_columns(scenarios, v412):
    """Urban indoor and native/riparian flows pointed at duplicate columns that
    name the same stream nodes: the same system, so every output is identical.
    (Each land use's column is read and used on its own.)"""
    def setup(m):
        cols = rootzone.destination_columns(m)
        rootzone.set_surface_flow_destinations(m, [(1, 18), (1, 6), (1, 18), (1, 6)],
                                               {e: (c[0], c[1] + 2, c[2], c[3] + 2) for e, c in cols.items()})
    dup = _run(scenarios, "rz_dest_duplicate_columns", setup)
    diffs = h.output_differences(v412.dir / "Results", dup.dir / "Results")
    assert not diffs, "\n".join(diffs[:20])


def test_flow_to_own_groundwater_is_the_land_use_surface_flow(to_gw):
    """Each land use's 'Surface Flow to GW' (at every subregion and step) is its
    own surface flow: ag runoff + return flow + pond drain, urban runoff + return
    flow (indoors and outdoors), native/riparian runoff. The budget keeps
    reporting runoff and return flow as if they left the land, and adds the
    flow to groundwater as a separate inflow."""
    for loc in (1, 2):
        t = _location(to_gw, "RootZone.hdf", loc)
        scale = _table_scale(t)
        _assert_close(_sfgw(t, "Ag."), t["Ag. Runoff"] + t["Ag. Net Return Flow"] + t["Ag. Pond Drain (-)"],
                      scale, f"subregion {loc} ag")
        _assert_close(_sfgw(t, "Urban"), t["Urban Runoff"] + t["Urban Net Return Flow"], scale, f"subregion {loc} urban")
        _assert_close(_sfgw(t, "Native&Riparian"), t["Native&Riparian Veg. Runoff"], scale, f"subregion {loc} native")
        assert _sfgw(t, "Ag.").sum() + _sfgw(t, "Urban").sum() > 0


def test_flow_to_groundwater_leaves_the_root_zone_unchanged(v412, to_gw):
    """The root zone flows are those of the SampleModel (to round-off); only the
    'Surface Flow to GW' columns are new, and infiltration and percolation grow
    by exactly them (the surface flow is routed through the soil to the
    aquifer). Every land use still balances."""
    for loc in (1, 2, 3):
        a, b = _location(v412, "RootZone.hdf", loc), _location(to_gw, "RootZone.hdf", loc)
        scale = _table_scale(b)
        for k in a:
            if "Surface Flow to GW" in k or k.endswith(("Infiltration (+)", "Percolation (-)")):
                continue
            _assert_close(a[k], b[k], scale, f"location {loc} {k}")
        for lu in LAND_USES:
            extra = _sfgw(b, lu)
            _assert_close(_col(b, lu, "Infiltration (+)") - _col(a, lu, "Infiltration (+)"), extra, scale,
                          f"location {loc} {lu} infiltration")
            _assert_close(_col(b, lu, "Percolation (-)") - _col(a, lu, "Percolation (-)"), extra, scale,
                          f"location {loc} {lu} percolation")
            disc = _col(b, lu, "Discrepancy (=)")
            assert np.abs(disc).max() <= 1e-12 * scale, (loc, lu, np.abs(disc).max())


def test_flow_to_groundwater_reaches_the_aquifer_not_the_streams(v412, to_gw):
    """With every surface flow sent to groundwater the streams and the lake get
    no runoff or return flow; the unsaturated zone takes in the root zone's whole
    percolation, which exceeds the SampleModel's by what its streams received."""
    stream, lake = _totals(to_gw, "StrmBud.hdf"), _totals(to_gw, "LakeBud.hdf")
    for k in ("Runoff (+)", "Return Flow (+)", "Pond Drain (+)"):
        assert not stream[k].any() and not lake[k].any(), k
    rz = _totals(to_gw, "RootZone.hdf")
    perc = sum(_col(rz, lu, "Percolation (-)") for lu in LAND_USES)
    uz = _totals(to_gw, "UnsatZoneBud.hdf")["Percolation (+)"]
    _assert_close(uz, perc, np.abs(perc).max(), "unsaturated zone percolation inflow")
    base_stream = _totals(v412, "StrmBud.hdf")
    base_uz = _totals(v412, "UnsatZoneBud.hdf")["Percolation (+)"]
    surface = base_stream["Runoff (+)"] + base_stream["Return Flow (+)"] + base_stream["Pond Drain (+)"]
    _assert_close(uz - base_uz, surface, np.abs(perc).max(), "percolation gained = surface flow lost by streams")


def test_split_destinations_deliver_each_land_use_flow(to_gw, split, v412):
    """Ag flows to streams, urban indoor return flow to groundwater, urban
    outdoor flows to the lake, native/riparian runoff out of the model: each
    destination receives exactly that land use's flow, which the all-to-
    groundwater run reports per land use; nothing else reaches the aquifer."""
    gw = _totals(to_gw, "RootZone.hdf")
    rz = _totals(split, "RootZone.hdf")
    stream, lake = _totals(split, "StrmBud.hdf"), _totals(split, "LakeBud.hdf")
    scale = _table_scale(gw)
    _assert_close(stream["Runoff (+)"] + stream["Return Flow (+)"] + stream["Pond Drain (+)"],
                  gw["Ag. Surface Flow to GW (Ag)"], scale, "stream inflow = ag surface flow")
    _assert_close(lake["Runoff (+)"] + lake["Return Flow (+)"], gw["Urban Surface Flow to GW (Urban Outdrs)"],
                  scale, "lake inflow = urban outdoor flow")
    _assert_close(rz["Urban Surface Flow to GW (Urban Indrs)"], gw["Urban Surface Flow to GW (Urban Indrs)"],
                  scale, "urban indoor flow to groundwater")
    assert rz["Urban Surface Flow to GW (Urban Indrs)"].sum() > 0
    for lu in LAND_USES:
        for src in GW_SOURCES:
            k = f"{lu} Surface Flow to GW ({src})"
            if k != "Urban Surface Flow to GW (Urban Indrs)":
                assert not rz[k].any(), k
    # the aquifer gets the root zone percolation plus the urban indoor return flow only
    base = _totals(v412, "RootZone.hdf")
    base_perc = sum(_col(base, lu, "Percolation (-)") for lu in LAND_USES)
    uz = _totals(split, "UnsatZoneBud.hdf")["Percolation (+)"]
    _assert_close(uz, base_perc + gw["Urban Surface Flow to GW (Urban Indrs)"], np.abs(uz).max(),
                  "percolation = root zone percolation + urban indoor return flow")


def test_flow_to_another_elements_groundwater(scenarios, v412):
    """Element 1 (subregion 1, all tomatoes) sends its ag surface flow to the
    groundwater under element 400 (subregion 2, all native vegetation). The flow
    appears in subregion 2 as native/riparian 'Surface Flow to GW (Ag)' and its
    infiltration and percolation; subregion 1's root zone is unchanged, and the
    stream inflow drops by just that flow."""
    def setup(m):
        rootzone.set_surface_flow_destinations(m, [(1, 18), (1, 6), (rootzone.DEST_GW, 400)], {1: (3, 3, 3, 3)})
    cross = _run(scenarios, "rz_dest_elem1_to_gw400", setup)
    a1, b1 = _location(v412, "RootZone.hdf", 1), _location(cross, "RootZone.hdf", 1)
    for k in a1:
        _assert_close(a1[k], b1[k], _table_scale(a1), f"subregion 1 {k}")
    a2, b2 = _location(v412, "RootZone.hdf", 2), _location(cross, "RootZone.hdf", 2)
    flow = b2["Native&Riparian Surface Flow to GW (Ag)"]
    assert flow.sum() > 0
    scale = _table_scale(b2)
    _assert_close(b2["Native&Riparian Veg. Percolation (-)"] - a2["Native&Riparian Veg. Percolation (-)"], flow,
                  scale, "subregion 2 native percolation")
    _assert_close(b2["Native&Riparian Veg. Infiltration (+)"] - a2["Native&Riparian Veg. Infiltration (+)"], flow,
                  scale, "subregion 2 native infiltration")
    sa, sb = _totals(v412, "StrmBud.hdf"), _totals(cross, "StrmBud.hdf")
    lost = sa["Runoff (+)"] + sa["Return Flow (+)"] - sb["Runoff (+)"] - sb["Return Flow (+)"]
    _assert_close(lost, flow, np.abs(sa["Runoff (+)"]).max(), "stream inflow lost")


def test_v411_flow_to_groundwater_reproduces_v412(scenarios, to_gw):
    """v4.11 has one destination per element; type 5 sends it to the groundwater
    under the element. Written as v4.11 with every element so, the SampleModel
    describes the same system as v4.12 with every land use to its own element's
    groundwater: text outputs identical, stream and aquifer budgets to round-off
    (iwfm_harness.rootzone.convert_to_v4x). v4.11 folds the surface flow into
    infiltration and percolation (its runoff and return flow are zero) where
    v4.12 reports it as 'Surface Flow to GW': percolation and infiltration agree."""
    def setup(m):
        rootzone.convert_to_v4x(m, "4.11")
        rootzone.set_v4x_destinations(m, {e: (rootzone.DEST_GW, 0) for e in m.elements()[0].tolist()})
    v411 = _run(scenarios, "rz_v4.11_dest_gw", setup)
    diffs = [d for d in h.output_differences(to_gw.dir / "Results", v411.dir / "Results")
             if d.split(":")[0].endswith(".out") and d.split(":")[0] != VELOCITIES]
    assert not diffs, "\n".join(diffs)
    # The face flows differ in the last bits (the stream budgets below are equal
    # only to round-off), and the nodal velocities, a least-squares fit to them,
    # print that difference where the flow is nil (1e-14 next to 1e-2)
    _assert_numbers_close(to_gw.dir / "Results" / VELOCITIES, v411.dir / "Results" / VELOCITIES)
    diffs = rootzone.roundoff_differences(to_gw.dir / "Results", v411.dir / "Results", STREAM_AQUIFER_OUTPUTS)
    assert not diffs, "\n".join(diffs[:20])
    for loc in (1, 2, 3):
        a, b = _location(to_gw, "RootZone.hdf", loc), _location(v411, "RootZone.hdf", loc)
        scale = _table_scale(a)
        for lu in LAND_USES:
            for col in ("Infiltration (+)", "Percolation (-)"):
                _assert_close(_col(a, lu, col), _col(b, lu, col), scale, f"location {loc} {lu} {col}")
            assert not b[RUNOFF[lu]].any(), (loc, lu)
        assert not b["Ag. Net Return Flow"].any() and not b["Urban Net Return Flow"].any()


@pytest.mark.parametrize("dest_type", [rootzone.DEST_ELEMENT, rootzone.DEST_SUBREGION])
def test_v411_element_and_subregion_destinations_are_rejected(scenarios, dest_type):
    """v4.0x and v4.1x read destination types 2 (another element) and 4 (a
    subregion), and have code to route flows to them (FlowToElements in
    RootZone_v41.f90), but their readers accept only types 0, 1, 3 and 5
    (RootZone_v41_New, RootZone_v40_New): such a model stops with a message
    naming the element."""
    m = scenarios.model(f"rz_v4.11_dest_type{dest_type}")
    m.set_end("10/02/1990_24:00")
    rootzone.convert_to_v4x(m, "4.11")
    rootzone.set_v4x_destinations(m, {1: (dest_type, 2)})
    with pytest.raises(RuntimeError, match="Surface flow destination type for element 1 is not recognized"):
        m.run()
