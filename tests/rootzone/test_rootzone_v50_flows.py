"""Root zone v5.0 flows checked against their definitions.

The SampleModel's land use is written as a v5.0 root zone
(iwfm_harness.rootzone.convert_to_v50) and one input is changed per scenario.
What must hold:

- urban applied water that does not infiltrate is return flow
  (Class_UrbanLandUse_v50.f90): with all urban land pervious (PERV 1) the
  irrigation infiltration and the return flow add up to the prime applied
  water, and the return flow is (return - reuse fraction) x applied water.
  With part of the urban land impervious (PERV 0.5) half of the applied water
  disappears (strict xfail: IWFM bug, the same in DWR's 2026.0.1848 source);
- generic moisture ("other" water) in the soil: the ET of ag lands is split
  into ET of applied water, of precipitation and of other water (the land and
  water use budget's three ET columns add up to the root zone budget's actual
  ET), and the ag water demand is computed only when the soil moisture at the
  beginning of the step, from every source, is below the minimum
  (Class_AgLandUse_v50.f90 ComputeWaterDemand);
- future water demands (RootZone_v50_ComputeFutureWaterDemand) are each
  subregion's demand spread over its own elements: doubling subregion 1's ag
  water supply requirement doubles the future demand of a diversion that
  delivers to an element of subregion 1 and leaves that of one delivering in
  subregion 2 (strict xfail: v5.0 future demands come out zero for every
  diversion, ag and urban, where v4.12's are not);
- the monthly flows of the land and water use budget read through the model,
  from the budget file and from the Z-Budget file, have the "Inflow as Surface
  Runoff" of the file (urban runoff sent to subregion 1);
- urban land that shrinks and then disappears: once it is gone the urban
  budget stays empty; on the step it goes, its moisture leaves it as a negative
  gain from land expansion (strict xfail: v5.0 reports no gain, so the urban
  discrepancy is the whole urban storage; IWFM bug, also in DWR's source).
"""
import json

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone
from iwfm_harness import rootzone_inputs as ri
from iwfm_harness.rootzone_inputs import _set_rows as set_rows
from test_rootzone_v40_v50_api import stepped

RETURN_FRAC, REUSE_FRAC = 0.15, 0.0     # ReturnFlowFrac.dat / ReuseFrac.dat column 2 (urban, convert_to_v50)


def _tables(model, name="RootZone.hdf"):
    return rootzone.budget_tables(model.dir / "Results" / name)


def _close(a, b, scale, what, rtol=1e-9):
    err = np.abs(np.asarray(a, float) - np.asarray(b, float)).max()
    assert err <= rtol * max(scale, 1.0), f"{what}: differs by {err:.3e} (scale {scale:.3e})"


def _subregion_elements(model, k):
    eids, _, sub = model.elements()
    return [int(e) for e, s in zip(eids, sub) if int(s) == k]


# ----------------------------------------------------------------------
# urban return flow
# ----------------------------------------------------------------------
def _urban_run(scenarios, perv):
    def setup(m):
        rootzone.convert_to_v50(m)
        set_rows(m.sim / "RootZone" / "v50" / "Urban_MAIN.dat", 7, {1: {1: perv}, 2: {1: perv}})
    return scenarios.run(f"rz50fl_urban_perv{perv:g}", setup=setup, end="10/10/1990_24:00")[0]


def _urban_applied_water_split(model):
    """Subregion 2 (the one with urban water supply): prime applied water, its
    infiltration (infiltration less the precipitation that did not run off) and
    the return flow."""
    t = _tables(model)[1]
    aw = t["Urban Prime Applied Water"]
    infilt = t["Urban Infiltration (+)"] - (t["Urban Precipitation"] - t["Urban Runoff"])
    assert aw.min() > 0 and not t["Urban Reused Water"].any()
    return aw, infilt, t["Urban Net Return Flow"]


def test_urban_return_flow_is_the_applied_water_not_infiltrated(scenarios):
    """All urban land pervious: applied water = infiltration + return flow, and
    the return flow is the net return fraction of the applied water. (Catches a
    sign error in ReturnFlow = Supply - IrigInfilt: Supply + IrigInfilt makes
    the return flow 1.85 x the applied water.)"""
    aw, infilt, ret = _urban_applied_water_split(_urban_run(scenarios, 1.0))
    _close(infilt + ret, aw, aw.max(), "infiltration + return flow vs applied water")
    _close(ret, (RETURN_FRAC - REUSE_FRAC) * aw, aw.max(), "return flow vs net return fraction x applied water")


@pytest.mark.xfail(strict=True, reason="IWFM bug (also DWR 2026.0.1848): v5.0 urban applied water is a depth over "
                   "the whole urban area, but its outdoor part is applied to the pervious area only and its indoor "
                   "part to the impervious area only (Class_UrbanLandUse_v50.f90 Simulate), so with PERV 0.5 half of "
                   "it leaves neither as infiltration nor as return flow")
def test_urban_applied_water_is_kept_with_impervious_land(scenarios):
    aw, infilt, ret = _urban_applied_water_split(_urban_run(scenarios, 0.5))
    _close(infilt + ret, aw, aw.max(), "infiltration + return flow vs applied water")


# ----------------------------------------------------------------------
# generic moisture: ET partition and the demand check
# ----------------------------------------------------------------------
GM_RATE = 0.002          # per day (x root depth): "other" water becomes a large part of the soil moisture


@pytest.fixture(scope="module")
def generic(scenarios):
    def setup(m):
        rootzone.convert_to_v50(m, ag_initial=(0.12, 0.40))
        ri.set_v50_generic_moisture(m, GM_RATE)
    return scenarios.run("rz50fl_generic", setup=setup, end="10/31/1990_24:00")[0]


def _average_crop(model):
    """{subregion: (root depth, min. soil moisture, irrigation target)} arrays by step,
    from the average crop output (AVGCRPFL)."""
    rows = [ln.split() for ln in open(model.dir / "Results" / "AvgCrop.out") if ln[:1].isdigit()]
    v = np.array([[float(x) for x in r[1:]] for r in rows])
    return {k: (v[:, 4 * (k - 1)], v[:, 4 * (k - 1) + 1], v[:, 4 * (k - 1) + 2]) for k in (1, 2)}


def test_ag_et_is_split_by_source(generic):
    """ET of applied water + ET of precipitation + ET of other water = actual ET,
    with ET of other water present (the generic moisture). (Catches leaving
    ETOth unset.)"""
    for k in (0, 1, 2):
        rz, lwu = _tables(generic)[k], _tables(generic, "LWU.hdf")[k]
        eta = rz["Ag. Actual ET (-)"]
        parts = lwu["Ag. ETAW"] + lwu["Ag. Effective Precipitation"] + lwu["Ag. ET from Other Sources"]
        _close(parts, eta, eta.max(), f"location {k + 1} ET partition")
    assert _tables(generic, "LWU.hdf")[0]["Ag. ET from Other Sources"].min() > 0


def test_ag_demand_only_below_the_minimum_moisture(generic):
    """Subregion 1 irrigates in October (the average crop's target is 1). Its soil
    starts at 0.12 (above the minimum 0.45 x TAW = 0.09) and the generic moisture
    keeps it above, so no water is demanded at any step: the check compares the
    moisture of all sources, precipitation, applied water and other water, with
    the minimum. By late October the other water is a quarter of the soil
    moisture (ET is taken from each source in proportion), enough that the
    moisture less twice the other water is below the minimum: a check that
    subtracted it would ask for water."""
    rz, lwu = _tables(generic)[0], _tables(generic, "LWU.hdf")[0]
    depth, min_moist, target = _average_crop(generic)[1]
    fc = 0.20                                                     # V50_SOIL: WP 0, FC 0.2
    begin = rz["Ag. Beginning Storage (+)"] / rz["Ag. Area (SQ FT)"]
    irrigating = target > 0
    above = irrigating & (begin > min_moist * fc * depth * (1 + 1e-9))
    assert above.sum() == irrigating.sum() == 31, (above.sum(), irrigating.sum())
    assert not lwu["Ag. Supply Requirement (+)"][above].any()
    share = lwu["Ag. ET from Other Sources"] / rz["Ag. Actual ET (-)"]
    threshold = min_moist * fc * depth
    assert np.any(irrigating & (begin * (1 - 2 * share) < threshold)), share.max()


# ----------------------------------------------------------------------
# future water demands
# ----------------------------------------------------------------------
def _deliver_to_elements(model, destinations):
    """Make diversions deliver to one element each: {diversion id: element id}
    (TYPDSTDL 2, DSTDL; the SampleModel's diversions deliver to subregions and
    an element group)."""
    path = model.diversion_spec_file
    lines = rootzone._read(path)
    done = set()
    for i, ln in enumerate(lines):
        f = ln.split()
        if rootzone._is_comment(ln) or len(f) != 17 or not f[0].isdigit() or int(f[0]) not in destinations:
            continue
        f[10], f[11] = "2", str(destinations[int(f[0])])
        lines[i] = "    " + "  ".join(f) + "\n"
        done.add(int(f[0]))
    assert done == set(destinations), done
    rootzone._write(path, lines)


def _ag_element(model, k):
    """An element of subregion k with ag land (not a lake element)."""
    ag = rootzone._element_rows(model.sim / "RootZone" / "v50" / "AgElemArea.dat")
    lakes = rootzone.lake_elements(model)
    return next(e for e in _subregion_elements(model, k) if e not in lakes and ag[e][0] > 0)


def _future_setup(demands):
    def setup(m):
        rootzone.convert_to_v50(m)
        _deliver_to_elements(m, {3: _ag_element(m, 1), 5: _ag_element(m, 2)})
        ri.write_monthly_file(ri.v50_file(m, "AgDemand.dat"), demands, "NCOLDM", "FACTDM")
        ri.set_entry(ri.v50_file(m, "Ag_MAIN.dat"), "AGWDFL", "RootZone\\v50\\AgDemand.dat")
        ri.set_v50_ag_supply_table(m, ["1  1  1  1", "2  2  1  1"])
    return setup


@pytest.mark.xfail(strict=True, reason="v5.0 future water demands are zero for every diversion (ag and urban, with "
                   "file and computed demands), where the same diversions get non-zero future demands with root zone "
                   "v4.12; cause not found yet")
def test_future_demands_are_spread_within_each_subregion(sample_source, tmp_path_factory):
    """Both subregions' ag water supply requirement read from a file; a second run
    doubles subregion 1's. Each element's future demand is its subregion's
    requirement times its share of the subregion's ag area. The two ag
    diversions are made to deliver to one element each, AgDiversion1 to an
    element of subregion 1 and RiceDiversion to one of subregion 2 (future
    demands count element destinations only: the SampleModel's subregion and
    element group destinations get none); so AgDiversion1 gets twice the future
    demand and RiceDiversion the same. (Catches the element's subregion left
    unset.)"""
    out, ids = {}, None
    for name, demands in (("base", (3.1e6, 6.2e6)), ("double", (6.2e6, 6.2e6))):
        m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"rz50fl_future_{name}"))
        m.set_end("10/08/1990_24:00")
        _future_setup(demands)(m)
        (m.dir / "future.json").write_text(json.dumps(dict(
            step=2, end="10/08/1990_24:00", dates=["10/03/1990_24:00", "10/06/1990_24:00"])))
        out[name] = m.run_api(stepped)["future"]
        ids = [d.id for d in m.diversions()]
    base, double = out["base"], out["double"]
    col = {d: i for i, d in enumerate(ids)}
    assert base.shape == (2, len(ids))
    ag1 = col[3]                                          # AgDiversion1: delivers to subregion 1
    assert base[:, ag1].min() > 0
    _close(double[:, ag1], 2 * base[:, ag1], base[:, ag1].max(), "subregion 1's diversion", rtol=1e-10)
    rice = col[5]
    assert base[:, rice].min() > 0
    _close(double[:, rice], base[:, rice], base[:, rice].max(), "subregion 2's diversion", rtol=1e-10)


# ----------------------------------------------------------------------
# monthly land and water use flows through the model
# ----------------------------------------------------------------------
def lwu_monthly(model):
    """Monthly average ag flows of subregion 1's land and water use budget, from the
    budget file and from the Z-Budget file (subregions as zones)."""
    bt, zt = model.get_budget_type_ids(), model.get_zbudget_type_ids()
    lu = model.get_land_use_type_ids_2()
    out = {}
    avg, _ = model.get_budget_monthly_average_flows(bt["lwu"], 1, lu["general_ag"])
    out["budget_cols"], out["budget"] = np.array([str(c) for c in avg.columns]), avg.to_numpy(float)
    elems = np.asarray(model.get_element_ids())
    zones = np.asarray(model.get_subregions_by_element())
    avg, _ = model.get_zbudget_monthly_average_flows(zt["lwu"], 1, "horizontal", elems, np.ones_like(elems), zones,
                                                     land_use_type_id=lu["general_ag"])
    out["zbudget_cols"], out["zbudget"] = np.array([str(c) for c in avg.columns]), avg.to_numpy(float)
    return out


def test_monthly_inflow_as_surface_runoff_through_the_model(scenarios):
    """Subregion 2's urban surface flow sent to subregion 1 for a water year: the
    monthly "Inflow as Surface Runoff" of subregion 1's ag land read through the
    model, from the budget and from the Z-Budget, is the month sums of the land
    and water use budget column. (Catches the column left out of the flows.)"""
    def setup(m):
        rootzone.convert_to_v50(m)
        ri.set_v50_urban_destinations(m, {e: (4, 1) for e in _subregion_elements(m, 2)})

    m = scenarios.run("rz50fl_runoff_year", setup=setup, end="09/30/1991_24:00")[0]
    daily = _tables(m, "LWU.hdf")[0]["Ag. Inflow as Surface Runoff (-)"]
    months = np.cumsum([0, 31, 30, 31, 31, 28, 31, 30, 31, 30, 31, 31, 30])
    sums = np.array([daily[months[i]:months[i + 1]].sum() for i in range(12)])
    assert sums.min() > 0
    r = m.run_api(lwu_monthly, inquiry=True)
    for src in ("budget", "zbudget"):
        cols = list(r[f"{src}_cols"])
        got = r[src][:, cols.index("Inflow as Surface Runoff")]
        _close(np.abs(got), sums, sums.max(), f"{src} monthly inflow as surface runoff", rtol=1e-10)


# ----------------------------------------------------------------------
# urban land that shrinks and then disappears
# ----------------------------------------------------------------------
def _three_record_area_file(path, records):
    """Rewrite a v5.0 land use area file with consecutive records [(stamp, {element:
    values})], the last stamped at the end of the data."""
    head = [ln.rstrip("\r\n") for ln in rootzone._read(path)
            if not rootzone._is_comment(ln) and "/" in ln and "_24:00" not in ln.split()[0]]
    assert len(head) == 4, head
    lines = list(head)
    for stamp, rows in records:
        for k, e in enumerate(sorted(rows)):
            lead = f"    {stamp}" if k == 0 else " " * (4 + len(stamp))
            lines.append(f"{lead}  {e}  " + "  ".join(repr(float(v)) for v in rows[e]))
    rootzone._write_data(path, lines)


def _urban_gone_setup():
    def setup(m):
        rootzone.convert_to_v50(m)
        path = m.sim / "RootZone" / "v50" / "UrbanArea.dat"
        old = rootzone._element_rows(path)
        area = rootzone.element_areas(m)
        sub1 = set(_subregion_elements(m, 1))
        lakes = rootzone.lake_elements(m)

        def urban(frac):
            return {e: ([area[e] * frac] if e in sub1 and e not in lakes else v) for e, v in old.items()}
        _three_record_area_file(path, [("10/03/1990_24:00", urban(0.10)), ("10/04/1990_24:00", urban(0.05)),
                                       (rootzone.END_OF_DATA, urban(0.0))])

    return setup


@pytest.fixture(scope="module")
def urban_gone(scenarios):
    m = scenarios.run("rz50fl_urban_gone", setup=_urban_gone_setup(), end="10/08/1990_24:00")[0]
    t = _tables(m)[0]
    assert t["Urban Area (SQ FT)"][:4].min() > 0 and not t["Urban Area (SQ FT)"][4:].any(), t["Urban Area (SQ FT)"]
    assert t["Urban Net Gain from Land Expansion (+)"][3] < 0
    return t


def test_no_urban_moisture_change_without_urban_land(urban_gone):
    """Subregion 1 gets urban land (10% of each element) that shrinks to 5% on
    10/04 (a negative urban gain from land expansion) and is gone on 10/05. From
    the next step on there is no urban land and nothing changes: no urban
    storage, no gain from land expansion, no discrepancy. (Moisture is
    redistributed only on steps that read new land use areas, so deleting the
    zero urban moisture change for a zero area, RootZone_v50.f90 line 7148,
    changes only the 10/05 urban gain, which is already wrong (bug B, the
    strict xfail below): that mutant survives until bug B is fixed, and the fix
    replaces the line.)"""
    t = urban_gone
    for c in ("Urban Beginning Storage (+)", "Urban Net Gain from Land Expansion (+)", "Urban Ending Storage (-)",
              "Urban Discrepancy (=)"):
        assert not t[c][5:].any(), (c, t[c])


@pytest.mark.xfail(strict=True, reason="IWFM bug (also DWR 2026.0.1848): when a subregion's urban area becomes "
                   "zero, RedistributeMoist (RootZone_v50.f90) gives the urban moisture to the other land uses but "
                   "sets the urban gain from land expansion to zero instead of minus that moisture, so the urban "
                   "budget's discrepancy is the whole urban storage")
def test_urban_moisture_leaves_with_the_urban_land(urban_gone):
    """On 10/05, when the urban land is gone, its moisture moves to the other land
    uses (the ag gain from land expansion is the urban storage): the urban gain
    is minus that storage and the urban budget balances."""
    t = urban_gone
    begin = t["Urban Beginning Storage (+)"][4]
    assert begin > 0
    _close(t["Ag. Net Gain from Land Expansion (+)"][4], begin, begin, "ag gain")
    _close(t["Urban Net Gain from Land Expansion (+)"][4], -begin, begin, "urban gain")
    assert abs(t["Urban Discrepancy (=)"][4]) <= 1e-9 * begin
