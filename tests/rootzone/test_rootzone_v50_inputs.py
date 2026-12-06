"""Root zone v5.0 inputs the v5.0 model of the converter leaves out.

The SampleModel's land use is written as a v5.0 root zone
(iwfm_harness.rootzone.convert_to_v50: one average crop per subregion) and
one optional input is given at a time (iwfm_harness.rootzone_inputs). What
must hold:

- a generic moisture inflow (MSRCFL, IMSRC 1) is each land use's "Other
  Inflow": the rate times its root depth and area (urban: the pervious half);
- urban surface runoff sent to another subregion (urban destination type 4)
  is that subregion's "Inflow as Surface Runoff";
- surface flow sent into the lake reaches the lake: the lake budget's runoff
  and return flow are the root zone's, the streams get none;
- urban runoff and return flow go where the urban file sends them, other
  land uses' where the root zone file sends them (each once); runoff sent to
  a subregion with a lake is received in full by its land uses;
- surface flow sent into groundwater (type 5) leaves the soil as percolation:
  urban runoff and return flow are zero and infiltrate; the ag and
  native/riparian runoff of such elements too;
- an ag water supply requirement file (AGWDFL) pointed to by every subregion
  sets the subregional ag supply requirement: the file's rate per day;
- an irrigation target soil moisture file (TRGSMFL) with target 1.0 (of
  field capacity) is the default (the same results).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone
from iwfm_harness import rootzone_inputs as ri

END = "11/30/1990_24:00"
RATE = 0.0005
LAND_USES = ("Ag.", "Urban", "Native&Riparian Veg.")


def _run(scenarios, name, edit=None, end=END, bdt=None):
    expected = {}

    def setup(m):
        expected.update(rootzone.convert_to_v50(m))
        if bdt is not None:
            m.set_main("BDT", bdt)
        if edit is not None:
            edit(m)

    model, run = scenarios.run(f"rz50in_{name}", setup=setup, end=end)
    return model, run, expected


def _tables(model, name):
    return rootzone.budget_tables(model.dir / "Results" / name)


def _close(a, b, scale, what, rtol=1e-10):
    err = np.abs(np.asarray(a, float) - np.asarray(b, float)).max()
    assert err <= rtol * max(scale, 1.0), f"{what}: differs by {err:.3e} (scale {scale:.3e})"


def _assert_balanced(model):
    for t in _tables(model, "RootZone.hdf"):
        for c in [c for c in t if c.endswith("Discrepancy (=)")]:
            storage = np.abs(t[c.replace("Discrepancy (=)", "Beginning Storage (+)")]).max()
            assert np.abs(t[c]).max() <= 1e-9 * max(storage, 1.0), (c, np.abs(t[c]).max())


def _subregion_elements(model, k):
    eids, _, sub = model.elements()
    return [int(e) for e, s in zip(eids, sub) if int(s) == k]


@pytest.fixture(scope="module")
def base(scenarios):
    return _run(scenarios, "base")[0]


# ----------------------------------------------------------------------
# generic moisture
# ----------------------------------------------------------------------
def test_generic_moisture_is_other_inflow(scenarios):
    """Other Inflow of each land use in each subregion is the rate times root
    depth (the average crop's for ag, 2 ft urban, 3 ft native and riparian) and
    area (urban: half of it, the pervious fraction)."""
    m, _, expected = _run(scenarios, "generic", lambda m: ri.set_v50_generic_moisture(m, RATE))
    tables = _tables(m, "RootZone.hdf")
    checked = 0
    for k in (1, 2):
        t, e = tables[k - 1], expected[k]
        for lu, depth, area in (("Ag.", e["root_depth"], t["Ag. Area (SQ FT)"]),
                                ("Urban", 2.0 * 0.5, t["Urban Area (SQ FT)"]),
                                ("Native&Riparian Veg.", 3.0, t["Native&Riparian Veg. Area (SQ FT)"])):
            if area.max() == 0:
                continue
            _close(t[f"{lu} Other Inflow (+)"], RATE * depth * area, (RATE * depth * area).max(), f"{k} {lu}")
            checked += 1
    assert checked >= 4, checked
    _assert_balanced(m)


# ----------------------------------------------------------------------
# surface flow destinations
# ----------------------------------------------------------------------
def test_urban_runoff_into_another_subregion(scenarios):
    """Subregion 2's urban surface flow sent to subregion 1, runoff and return
    flow (IDC manual: a destination applies to all surface flows), is
    subregion 1's inflow as surface runoff (to its land uses together)."""
    def edit(m):
        ri.set_v50_urban_destinations(m, {e: (4, 1) for e in _subregion_elements(m, 2)})

    m, _, _ = _run(scenarios, "urban_to_sub1", edit)
    t1, t2 = _tables(m, "RootZone.hdf")[:2]
    inflow = sum(t1[f"{lu} Inflow as Surface Runoff"] for lu in LAND_USES)
    sent = t2["Urban Runoff"] + t2["Urban Net Return Flow"]
    assert t2["Urban Runoff"].min() > 0 and t2["Urban Net Return Flow"].min() > 0
    _close(inflow, sent, sent.max(), "inflow to subregion 1")
    lwu = _tables(m, "LWU.hdf")[0]
    _close(lwu["Ag. Inflow as Surface Runoff (-)"], t1["Ag. Inflow as Surface Runoff"],
           sent.max(), "land and water use budget")
    _assert_balanced(m)


def _zone_surface_inflow(m, name, zone):
    """Inflow as surface runoff into the land uses of a subregion's zone in a Z-Budget file."""
    import pywfm
    zb = pywfm.IWFMZBudget(str(m.dir / "Results" / name))
    try:
        zb.generate_zone_list_from_file(str(m.dir / "ZBudget" / "ZoneDef_SRs.dat"))
        z = zb.get_values_for_a_zone(zone)
        cols = [c for c in z.columns if "Inflow as Surface Runoff" in c]
        assert cols, (name, list(z.columns))
        return sum(z[c].to_numpy() for c in cols)
    finally:
        zb.close_zbudget_file()


@pytest.fixture(scope="module")
def urban_to_sub1(scenarios):
    def edit(m):
        ri.set_v50_urban_destinations(m, {e: (4, 1) for e in _subregion_elements(m, 2)})
    return _run(scenarios, "urban_to_sub1_z", edit)[0]


def test_urban_runoff_into_another_subregion_in_the_zone_budget(urban_to_sub1):
    """The root zone and land and water use Z-Budgets keep the surface inflow
    into subregion 1 when only the urban file sends flow to a subregion (the
    root zone file sends every element's flow to the streams)."""
    m = urban_to_sub1
    for name in ("RootZone_ZBud.hdf", "LWU_ZBud.hdf"):
        assert _zone_surface_inflow(m, name, 1).min() > 0, name


def test_runoff_sent_to_a_subregion_with_a_lake_reaches_its_soils(urban_to_sub1):
    """Runoff sent to a subregion with a lake is received by the subregion's
    land uses in full: none of it falls on the lake elements, which have no
    land use. The Z-Budget's inflow is what the soils received."""
    m = urban_to_sub1
    t2 = _tables(m, "RootZone.hdf")[1]
    sent = t2["Urban Runoff"] + t2["Urban Net Return Flow"]
    got = _zone_surface_inflow(m, "RootZone_ZBud.hdf", 1)
    _close(got, sent, sent.max(), "received", rtol=1e-6)


def _stream_totals(m):
    """Runoff and return flow into all stream reaches (the stream budget has no total)."""
    tables = _tables(m, "StrmBud.hdf")
    return {c: sum(t[c] for t in tables) for c in ("Runoff (+)", "Return Flow (+)")}


def test_urban_surface_flow_follows_the_urban_file(scenarios):
    """Urban runoff and return flow go where the urban file sends them, not
    where the root zone file sends the other land uses' flows: here the root
    zone file sends every element's flow out of the model and the urban file
    to the streams, so the streams get the urban flows and nothing else."""
    def edit(m):
        ri.set_v50_destinations(m, {int(e): (0, 0) for e in m.elements()[0]})

    m, _, _ = _run(scenarios, "urban_own_dest", edit)
    rz = _tables(m, "RootZone.hdf")[-1]
    strm = _stream_totals(m)
    assert rz["Urban Runoff"].min() > 0 and rz["Urban Net Return Flow"].min() > 0
    _close(strm["Runoff (+)"], rz["Urban Runoff"], rz["Urban Runoff"].max(), "stream runoff")
    _close(strm["Return Flow (+)"], rz["Urban Net Return Flow"], rz["Urban Net Return Flow"].max(),
           "stream return flow")


def test_urban_surface_flow_into_the_lake_alone(scenarios):
    """The urban file sends urban flows into the lake, the root zone file the
    other land uses' flows into the streams: each gets its own, nothing twice."""
    def edit(m):
        ri.set_v50_urban_destinations(m, {int(e): (3, 1) for e in m.elements()[0]})

    m, _, _ = _run(scenarios, "urban_lake", edit)
    rz = _tables(m, "RootZone.hdf")[-1]
    strm = _stream_totals(m)
    lake = _tables(m, "LakeBud.hdf")[-1]
    other_runoff = rz["Ag. Runoff"] + rz["Native&Riparian Veg. Runoff"]
    assert rz["Urban Runoff"].min() > 0 and other_runoff.max() > 0
    _close(lake["Runoff (+)"], rz["Urban Runoff"], rz["Urban Runoff"].max(), "lake runoff")
    _close(lake["Return Flow (+)"], rz["Urban Net Return Flow"], rz["Urban Net Return Flow"].max(),
           "lake return flow")
    _close(strm["Runoff (+)"], other_runoff, other_runoff.max(), "stream runoff")
    _close(strm["Return Flow (+)"], rz["Ag. Net Return Flow"], other_runoff.max(), "stream return flow")


def _all_elements_to(dest):
    def edit(m):
        eids = [int(e) for e in m.elements()[0]]
        ri.set_v50_destinations(m, {e: dest for e in eids})
        ri.set_v50_urban_destinations(m, {e: dest for e in eids})
    return edit


def test_surface_flow_into_the_lake(scenarios):
    m, _, _ = _run(scenarios, "lake", _all_elements_to((3, 1)))
    rz = _tables(m, "RootZone.hdf")[-1]
    lake = _tables(m, "LakeBud.hdf")[-1]
    runoff = sum(rz[f"{lu} Runoff"] for lu in LAND_USES)
    returns = rz["Ag. Net Return Flow"] + rz["Urban Net Return Flow"]
    assert runoff.min() > 0 and returns.min() > 0
    _close(lake["Runoff (+)"], runoff, runoff.max(), "lake runoff")
    _close(lake["Return Flow (+)"], returns, returns.max(), "lake return flow")
    for t in _tables(m, "StrmBud.hdf"):
        assert not t["Runoff (+)"].any() and not t["Return Flow (+)"].any()


@pytest.fixture(scope="module")
def into_gw(scenarios):
    return _run(scenarios, "gw", _all_elements_to((5, 0)))[0]


def test_urban_surface_flow_into_groundwater(into_gw):
    """Urban surface flow sent into groundwater: no urban runoff or return flow
    in the budgets, no surface flow into the streams, and the budgets close."""
    m = into_gw
    for t in _tables(m, "RootZone.hdf"):
        scale = t["Urban Precipitation"].max()
        assert np.abs(t["Urban Runoff"]).max() <= 1e-12 * max(scale, 1.0)
        assert np.abs(t["Urban Net Return Flow"]).max() <= 1e-12 * max(scale, 1.0)
    for t in _tables(m, "StrmBud.hdf"):
        assert not t["Runoff (+)"].any() and not t["Return Flow (+)"].any()
    _assert_balanced(m)


def test_all_surface_flow_into_groundwater_is_kept(into_gw):
    """With every element's surface flow sent into groundwater, the water the
    root zone loses as runoff and return flow must reach groundwater: the
    groundwater budget's percolation is the root zone's percolation plus its
    runoff and return flow (nothing reaches streams or the lake)."""
    m = into_gw
    rz = _tables(m, "RootZone.hdf")[-1]
    gw = _tables(m, "GW.hdf")[-1]
    perc = sum(rz[f"{lu} Percolation (-)"] for lu in LAND_USES)
    surface = sum(rz[f"{lu} Runoff"] for lu in LAND_USES) + rz["Ag. Net Return Flow"] + rz["Urban Net Return Flow"]
    assert surface.max() > 0
    _close(gw["Percolation"], perc + surface, perc.max(), "percolation into groundwater")


# ----------------------------------------------------------------------
# ag water supply requirement and target soil moisture
# ----------------------------------------------------------------------
DEMAND = (3.1e6, 6.2e6)       # cu ft per month in subregions 1 and 2


def _ag_demand(m):
    ri.write_monthly_file(ri.v50_file(m, "AgDemand.dat"), DEMAND, "NCOLDM", "FACTDM")
    ri.set_entry(ri.v50_file(m, "Ag_MAIN.dat"), "AGWDFL", "RootZone\\v50\\AgDemand.dat")
    ri.set_v50_ag_supply_table(m, ["1  1  1  1", "2  2  1  1"])


def test_specified_ag_supply_requirement(scenarios):
    """Each subregion's ag supply requirement is the file's monthly rate per
    day."""
    m, run, _ = _run(scenarios, "agdemand", _ag_demand)
    days = np.array([h.days_in_month(str(d)) for d in run["dates"]])
    tables = _tables(m, "LWU.hdf")
    for k in (1, 2):
        _close(tables[k - 1]["Ag. Supply Requirement (+)"], DEMAND[k - 1] / days, DEMAND[k - 1], f"subregion {k}")
    _assert_balanced(m)


def test_target_at_field_capacity_is_the_default(scenarios, base):
    def edit(m):
        ri.write_constant_file(ri.v50_file(m, "Target.dat"), [1.0], "NCOLTSM", None)
        ri.set_v50_ag_file_table(m, "TRGSMFL", "RootZone\\v50\\Target.dat", ["0  1  1  1"])

    m, _, _ = _run(scenarios, "target_fc", edit)
    diffs = h.output_differences(base.dir / "Results", m.dir / "Results")
    assert not diffs, diffs[:20]
