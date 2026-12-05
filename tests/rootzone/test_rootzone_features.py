"""Root zone v4.12 processes the SampleModel does not use: riparian ET from
streams, root water uptake from groundwater and capillary rise, the land use
area scaling factor output, and rice decomposition water; plus the ponded crop
(rice) flows the SampleModel does have, checked against the stream budget.

Each is checked against an edit that must leave the system unchanged (identical
outputs), and then against the other components' budgets where its water comes
from or goes to. As in test_surface_flow_destinations.py, a change that alters
stream flows alters the diversions' deliveries in the last bits, so comparisons
across such runs are to round-off (ROUNDOFF times the largest value of the table).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone
from iwfm_harness import stream as strm

END = "03/31/1991_24:00"         # the shared SampleModel run (test_rootzone_v4*.py)
END_SHORT = "12/31/1990_24:00"
ROUNDOFF = 1e-12
LAND_USES = ("Ag.", "Urban", "Native&Riparian Veg.")
ZBUDGET_FILES = ("LWU_ZBud.hdf", "RootZone_ZBud.hdf")
STREAM_NODE = {1: 18, 2: 6}      # the stream node each subregion drains to


def _run(scenarios, name, setup, end=END):
    return scenarios.run(name, setup=setup, end=end)[0]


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


def _scale(table):
    return max(np.abs(v).max() for v in table.values())


def _assert_same(a, b, ignore=()):
    diffs = [d for d in h.output_differences(a.dir / "Results", b.dir / "Results")
             if d.split("/")[0].split(":")[0] not in ignore]
    assert not diffs, "outputs differ:\n" + "\n".join(diffs[:20])


def _assert_balanced(model):
    """Every land use's root zone budget closes at every subregion and step."""
    for loc in (1, 2, 3):
        t = _location(model, "RootZone.hdf", loc)
        for k in [k for k in t if k.endswith("Discrepancy (=)")]:
            assert np.abs(t[k]).max() <= 1e-12 * _scale(t), (loc, k, np.abs(t[k]).max())


@pytest.fixture(scope="module")
def v412(scenarios):
    return _run(scenarios, "rz_v412", None)


@pytest.fixture(scope="module")
def native_elements(v412):
    """{element: subregion} of the SampleModel's native vegetation elements
    (all native, no riparian vegetation)."""
    frac = rootzone.land_use_fractions(v412, "NativeVeg/NativeVegArea.dat")
    ids, _, region = v412.elements()
    region = dict(zip(ids.tolist(), region.tolist()))
    return {e: region[e] for e, (nv, rv) in frac.items() if nv > 0 and rv == 0}


# ----------------------------------------------------------------------
# riparian ET from streams
# ----------------------------------------------------------------------
# Riparian vegetation at an element with a stream node (ISTRMRV) takes the part of
# its ET that the soil moisture can't meet from that stream node: the root zone
# computes the shortfall, the stream gives what it has, and the root zone adds it
# to the riparian ET (Class_NativeRiparianLandUse_v41, Class_RVETFromStrm). The
# soil moisture routing itself doesn't see the stream water.
def _half_riparian(native_elements):
    return {e: [0.5, 0.5] for e in native_elements}


def test_riparian_stream_nodes_without_riparian_area(scenarios, v412, native_elements):
    """Stream nodes named for elements that have no riparian vegetation: no
    riparian ET to meet, so every output is the SampleModel's."""
    nodes = {e: STREAM_NODE[r] for e, r in native_elements.items()}
    m = _run(scenarios, "rz_rv_nodes_no_area", lambda m: rootzone.set_riparian_stream_nodes(m, nodes))
    _assert_same(v412, m)


def test_riparian_vegetation_like_native_vegetation(scenarios, v412, native_elements):
    """Half the native vegetation relabelled riparian (same curve number, ET
    column, root depth and initial moisture, no stream node): the same system,
    every output identical."""
    m = _run(scenarios, "rz_rv_half",
             lambda m: rootzone.set_land_use_fractions(m, "NativeVeg/NativeVegArea.dat", _half_riparian(native_elements)))
    _assert_same(v412, m)


@pytest.fixture(scope="module")
def riparian_pair(scenarios, native_elements):
    """Half the native vegetation riparian, with the native/riparian ET column
    raised tenfold so that riparian vegetation runs short of soil water even in
    winter; without and with stream nodes (each element's own subregion's)."""
    def without(m):
        rootzone.set_land_use_fractions(m, "NativeVeg/NativeVegArea.dat", _half_riparian(native_elements))
        rootzone.scale_et_columns(m, (5,), 10.0)

    def with_streams(m):
        without(m)
        rootzone.set_riparian_stream_nodes(m, {e: STREAM_NODE[r] for e, r in native_elements.items()})
    return (_run(scenarios, "rz_rv_dry", without, END_SHORT),
            _run(scenarios, "rz_rv_dry_streams", with_streams, END_SHORT))


def test_riparian_et_from_streams_is_what_the_streams_lose(riparian_pair):
    """The stream budget's riparian ET equals the root zone budget's 'Stream
    Inflow for ET' at every step (both are the actual riparian ET taken from
    stream nodes), and it is not zero."""
    _, m = riparian_pair
    rz, stream = _totals(m, "RootZone.hdf"), _totals(m, "StrmBud.hdf")
    inflow = rz["Native&Riparian Veg. Stream Inflow for ET (+)"]
    assert np.count_nonzero(inflow) > len(inflow) // 2, "riparian vegetation took no stream water"
    _assert_close(stream["Riparian ET (-)"], inflow, np.abs(inflow).max(), "stream riparian ET")


def test_riparian_et_from_streams_adds_to_et_only(riparian_pair):
    """With stream nodes the native/riparian soil water flows are unchanged (to
    round-off) and ET grows by exactly the stream inflow for ET, so the budget
    still closes; ag and urban lands only see the round-off changes in delivered
    water."""
    a, b = riparian_pair
    for loc in (1, 2, 3):
        ta, tb = _location(a, "RootZone.hdf", loc), _location(b, "RootZone.hdf", loc)
        scale = _scale(tb)
        inflow = tb["Native&Riparian Veg. Stream Inflow for ET (+)"]
        for k in ta:
            if k.startswith("Native&Riparian") and k not in ("Native&Riparian Veg. Actual ET (-)",
                                                              "Native&Riparian Veg. Stream Inflow for ET (+)"):
                _assert_close(ta[k], tb[k], scale, f"location {loc} {k}")
        _assert_close(tb["Native&Riparian Veg. Actual ET (-)"] - ta["Native&Riparian Veg. Actual ET (-)"], inflow,
                      scale, f"location {loc} ET gained")
    _assert_balanced(b)


STREAM_VERSIONS = {"4.1": strm.convert_to_v41, "4.2": strm.convert_to_v42, "4.21": strm.convert_to_v421,
                   "5.0": strm.convert_to_v50}


@pytest.mark.parametrize("version", list(STREAM_VERSIONS))
def test_riparian_et_from_streams_in_every_stream_version(scenarios, riparian_pair, native_elements, version):
    """The dry riparian setup with stream nodes, the streams written in another
    version (each version's Simulate gives riparian ET what the node has): the
    stream budget's riparian ET is the root zone's stream inflow for ET, and not
    zero; v4.1 reproduces v4.0 (riparian_pair) exactly."""
    def setup(m):
        rootzone.set_land_use_fractions(m, "NativeVeg/NativeVegArea.dat", _half_riparian(native_elements))
        rootzone.scale_et_columns(m, (5,), 10.0)
        rootzone.set_riparian_stream_nodes(m, {e: STREAM_NODE[r] for e, r in native_elements.items()})
        STREAM_VERSIONS[version](m)
    m = _run(scenarios, f"rz_rv_dry_streams_v{version}", setup, END_SHORT)
    rz, stream = _totals(m, "RootZone.hdf"), _totals(m, "StrmBud.hdf")
    inflow = rz["Native&Riparian Veg. Stream Inflow for ET (+)"]
    assert np.count_nonzero(inflow) > len(inflow) // 2, "riparian vegetation took no stream water"
    _assert_close(stream["Riparian ET (-)"], inflow, np.abs(inflow).max(), "stream riparian ET")
    if version == "4.1":
        _assert_same(riparian_pair[1], m)


def _v413_riparian(native_elements, streams, split):
    """The dry riparian setup of riparian_pair written as v4.13 (stream nodes or
    not), with the riparian vegetation as one category or split into two
    identical categories of half the area each (rootzone.split_riparian_v413)."""
    def setup(m):
        rootzone.set_land_use_fractions(m, "NativeVeg/NativeVegArea.dat", _half_riparian(native_elements))
        rootzone.scale_et_columns(m, (5,), 10.0)
        if streams:
            rootzone.set_riparian_stream_nodes(m, {e: STREAM_NODE[r] for e, r in native_elements.items()})
        rootzone.convert_to_v413(m)
        if split:
            rootzone.split_riparian_v413(m)
    return setup


@pytest.fixture(scope="module")
def v413_riparian(scenarios, native_elements):
    """{(stream nodes, split): model} for the four v4.13 riparian runs."""
    return {(s, p): _run(scenarios, f"rz_v413_rv{'2' if p else '1'}{'_streams' if s else ''}",
                         _v413_riparian(native_elements, s, p), END_SHORT)
            for s in (False, True) for p in (False, True)}


@pytest.mark.parametrize("streams", [False, True], ids=["no_streams", "streams"])
def test_v413_two_riparian_categories_stream_and_aquifer(v413_riparian, streams):
    """v4.13 allows any number of riparian categories. Two identical categories
    sharing an element's riparian area describe the same system as one: the
    stream and aquifer budgets agree to round-off, with or without riparian ET
    from streams (the streams give the same water)."""
    one, two = v413_riparian[(streams, False)], v413_riparian[(streams, True)]
    diffs = rootzone.roundoff_differences(one.dir / "Results", two.dir / "Results",
                                          ["GW.hdf", "StrmBud.hdf", "LakeBud.hdf", "UnsatZoneBud.hdf"])
    assert not diffs, "\n".join(diffs[:20])


@pytest.mark.parametrize("streams", [
    False,
    True,
], ids=["no_streams", "streams"])
def test_v413_two_riparian_categories_root_zone(v413_riparian, streams):
    """...and the root zone budgets agree to round-off and balance. With stream
    nodes the riparian ET taken from the streams (the 'Stream Inflow for ET'
    column, equal to the stream budget's) is added to the ET of each riparian
    category in full, so with two categories the native/riparian ET exceeds the
    one-category run's by the stream inflow and the budget is out of balance by
    as much (3.16e9 cu ft over the three months)."""
    one, two = v413_riparian[(streams, False)], v413_riparian[(streams, True)]
    if streams:
        rz, stream = _totals(two, "RootZone.hdf"), _totals(two, "StrmBud.hdf")
        inflow = rz["Native&Riparian Veg. Stream Inflow for ET (+)"]
        assert inflow.sum() > 0
        _assert_close(stream["Riparian ET (-)"], inflow, np.abs(inflow).max(), "stream riparian ET")
    diffs = rootzone.roundoff_differences(one.dir / "Results", two.dir / "Results", ["RootZone.hdf", "LWU.hdf"])
    assert not diffs, "\n".join(diffs[:20])
    _assert_balanced(two)


# ----------------------------------------------------------------------
# root water uptake from groundwater and capillary rise
# ----------------------------------------------------------------------
# With GWUPTK 1 each land use's ET is met first from groundwater, up to a maximum
# set by the depth to groundwater (at the start of the step), the specific yield,
# the root depth and the capillary rise CPRISE (ComputeETFromGW_Max,
# Class_GenericLandUse_v41.f90). Capillary rise is used for nothing else. The
# SampleModel's water table is about 220 ft down, below every root zone.
def _uptake(cprise):
    def setup(m):
        rootzone.set_main_entry(m, "GWUPTK", 1)
        if cprise:
            rootzone.set_soil_values(m, "CPRISE", cprise)
    return setup


def test_capillary_rise_without_uptake_changes_nothing(scenarios, v412):
    """Capillary rise of 300 ft with root water uptake off: identical outputs."""
    m = _run(scenarios, "rz_cprise_only", lambda m: rootzone.set_soil_values(m, "CPRISE", 300.0))
    _assert_same(v412, m)


def test_uptake_below_the_root_zone_takes_nothing(scenarios, v412):
    """Uptake on, no capillary rise: the water table is out of reach of every
    root zone, so every output is the SampleModel's; only the Z-Budget files
    gain their groundwater inflow columns, which are zero."""
    m = _run(scenarios, "rz_uptake_deep", _uptake(0))
    _assert_same(v412, m, ignore=ZBUDGET_FILES)
    for name in ZBUDGET_FILES:
        for k, v in rootzone.zbudget_tables(m.dir / "Results" / name).items():
            if "Groundwater" in k:
                assert not np.any(v), f"{name}/{k} is not zero"


@pytest.fixture(scope="module")
def uptake(scenarios):
    """Uptake on with capillary rise of 300 ft at every element: the capillary
    fringe reaches the land surface, so groundwater can meet all ET."""
    return _run(scenarios, "rz_uptake_cprise300", _uptake(300.0))


def test_uptake_meets_et_from_groundwater(uptake):
    """Each land use's groundwater inflow is its whole actual ET (and for ag and
    native/riparian land, its potential ET); the land and water use budget's ag
    ET from groundwater is the same flow; the root zone still balances."""
    for loc in (1, 2, 3):
        t, lwu = _location(uptake, "RootZone.hdf", loc), _location(uptake, "LWU.hdf", loc)
        scale = _scale(t)
        for lu in LAND_USES:
            gw = t[f"{lu} Groundwater Inflow (+)"]
            _assert_close(gw, t[f"{lu} Actual ET (-)"], scale, f"location {loc} {lu} ET")
            if lu != "Urban":      # urban potential ET is over the whole urban area, ET over the pervious part
                _assert_close(gw, t[f"{lu} Potential ET"], scale, f"location {loc} {lu} potential ET")
            if t[f"{lu} Area (SQ FT)"].any():          # subregion 1 has no urban land
                assert gw.sum() > 0, (loc, lu)
        _assert_close(lwu["Ag. ET from Groundwater"], t["Ag. Groundwater Inflow (+)"], scale,
                      f"location {loc} land and water use ag ET from groundwater")
    _assert_balanced(uptake)


def test_uptake_is_what_the_aquifer_loses(uptake):
    """The groundwater budget's 'Outflow to Root Zone' equals the root zone's
    groundwater inflow summed over land uses, at every step and subregion, and
    the root zone Z-Budget distributes the same total to elements."""
    for loc in (1, 2, 3):
        t, gw = _location(uptake, "RootZone.hdf", loc), _location(uptake, "GW.hdf", loc)
        inflow = sum(t[f"{lu} Groundwater Inflow (+)"] for lu in LAND_USES)
        _assert_close(gw["Outflow to Root Zone (-)"], inflow, np.abs(inflow).max(), f"location {loc}")
    z = rootzone.zbudget_tables(uptake.dir / "Results" / "RootZone_ZBud.hdf")
    zsum = sum(v.sum() for k, v in z.items() if k.endswith("Groundwater Inflow (+)"))
    total = _location(uptake, "GW.hdf", 3)["Outflow to Root Zone (-)"].sum()
    _assert_close(zsum, total, total, "Z-Budget groundwater inflow")


# ----------------------------------------------------------------------
# land use area scaling factor output (ARSCLFL)
# ----------------------------------------------------------------------
def test_area_scaling_factors(scenarios, v412):
    """Land use areas are scaled to add up to the element area. Element 1's
    crop fraction halved (0.5 tomatoes, nothing else) scales back to the whole
    element: every output is the SampleModel's, and the area scaling factor
    output gives 2.00 at element 1 and 1.00 at every other element."""
    def setup(m):
        rootzone.set_main_entry(m, "ARSCLFL", r"..\Results\AreaScale.out")
        rootzone.set_land_use_fractions(m, "NonPondedAg/CropAreas.dat", {1: [0.5, 0.0]})
    m = _run(scenarios, "rz_area_scaling", setup)
    _assert_same(v412, m, ignore=("AreaScale.out",))
    rows = [l.split() for l in h._read(m.dir / "Results" / "AreaScale.out") if not l.startswith("*") and l.strip()]
    assert rows and rows[0][0] == "10/01/1990_24:00", rows[:1]
    n = len(m.elements()[0])
    for r in rows:
        assert len(r) == n + 1 and r[1] == "2.00" and set(r[2:]) == {"1.00"}, r[:5]


# ----------------------------------------------------------------------
# ponded crops (rice)
# ----------------------------------------------------------------------
def test_rice_flows_reach_the_streams(scenarios):
    """The SampleModel's rice (not decomposed, subregion 2) is ponded and
    returns flow in May-July and drains its pond at the end; all of it goes to
    stream node 6. Over the water year: the stream's pond drain is the root
    zone's at every step, exactly, and so is the stream's runoff to round-off.
    The stream's return flow agrees with the root zone's ag and urban net return
    flow only to the solver's convergence: the streams are simulated with the
    root zone flows of the previous Newton iteration (Package_Model), and return
    flow depends on the water supply of the current one."""
    m, _ = scenarios.run("on_as_given")
    rz, stream = _totals(m, "RootZone.hdf"), _totals(m, "StrmBud.hdf")
    drain = rz["Ag. Pond Drain (-)"]
    assert drain.sum() > 0 and rz["Ag. Beginning Pond Storage (+)"].max() > 0
    assert np.array_equal(stream["Pond Drain (+)"], drain)
    runoff = sum(rz[f"{lu} Runoff"] for lu in LAND_USES)
    _assert_close(stream["Runoff (+)"], runoff, np.abs(runoff).max(), "runoff")
    ret = rz["Ag. Net Return Flow"] + rz["Urban Net Return Flow"]
    _assert_close(stream["Return Flow (+)"], ret, np.abs(ret).max(), "return flow", rtol=1e-5)
    _assert_balanced(m)


def test_rice_decomposition_water_is_the_demand(scenarios):
    """The SampleModel's rice written as non-flooded rice with decomposition
    water (v4.12 reads its application depths from a column of the rice/refuge
    operations file): 4 inches in October, in an irrigation period. Where an
    application depth is given it is the demand, so subregion 2's ag supply
    requirement (it has no other crop) over October is 4 in x its rice area;
    in November, outside the irrigation period, it is zero."""
    def setup(m):
        rice = {e: v for e, v in rootzone.land_use_fractions(m, "PondedAg/RiceAreas.dat").items() if v[2] > 0}
        rootzone.set_land_use_fractions(m, "PondedAg/RiceAreas.dat", {e: [0, 1, 0, 0, 0] for e in rice})
        # RICE_NFL gets RICE_NDC's columns, but the irrigation period column that
        # includes October, and the new decomposition water column
        rootzone.set_ponded_columns(m, "IRIGPERIOD", [4, 2, 3, 4, 4])
        rootzone.set_ponded_columns(m, "PONDDEPTH", [1, 3, 3, 4, 5])
        rootzone.set_ponded_columns(m, "RETURN", [1, 2, 2, 1, 1])
        col = rootzone.add_monthly_column(m.sim / "RootZone" / "PondedAg" / "RiceOps.dat", "NCOLFLW", {10: 4.0})
        rootzone.set_ponded_columns(m, "DECOMP", [col])
    m = _run(scenarios, "rz_rice_decomposition", setup, "11/30/1990_24:00")
    lwu = _location(m, "LWU.hdf", 2)
    area = lwu["Ag. Area (SQ FT)"]
    assert area[0] > 0 and np.all(area == area[0])
    fact = float(h.get_tagged_value(m.sim / "RootZone" / "PondedAg" / "RiceOps.dat", "FACTFLW"))
    req = lwu["Ag. Supply Requirement (+)"]
    _assert_close(req[:31].sum(), 4.0 * fact * area[0], req[:31].sum(), "October requirement")
    assert not req[31:].any()
    _assert_balanced(m)
