"""Library calls that report on the root zone, checked on every root zone
version the SampleModel can be written in.

The SampleModel's root zone (v4.12) is run through the library for one water
year as itself and as v4.13, v4.11, v4.01 and v4.0 (the converters of
iwfm_harness.rootzone, which describe the same system) and as a v5.0 root zone
built from its data. During the run each step's ag and urban supply
requirements (by element, by subregion and for lists of locations), the
supply shortages at the origin of each diversion and element pump and the
ag-pumping weighted depths to groundwater are recorded. The model is then
loaded for inquiry and the root zone and land and water use budgets and
Z-Budgets are read through it (each version's own reader of its own column
layout), with the land use areas of part of the period. The checks:

- a subregion's requirement is the sum over its elements, and a list of
  locations gets the entries of the full arrays (v5.0, which computes demands
  by subregion, refuses element locations);
- the requirements are the ones the land and water use budget records for the
  same step;
- v4.13, v4.11, v4.01 and v4.0 report exactly what v4.12 reports (their root
  zone budgets are identical, test_rootzone_v4*.py);
- budget time series read through the model are the file's values; monthly
  average flows of a one-year run are the month sums of the daily values and
  annual flows the year sums, for each land use, but for the ag supply
  requirement and shortage, which are accumulated without the shortage
  carried over from step to step; a Z-Budget with the subregions as zones is
  the subregional budget;
- the land use areas the model reports for a period are the files' and add
  up, by subregion, to the areas in the root zone budget.

The rest set subregional land use areas through the library
(IW_Model_ReadTSData_Overwrite), compute future demands, and make land use
area and budget calls during a simulation.
"""
import json

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "09/30/1991_24:00"        # one water year (monthly averages and annual flows need one)
END_SHORT = "11/30/1990_24:00"
ROUNDOFF = 1e-12
VERSIONS = ("4.12", "4.13", "4.11", "4.01", "4.0", "5.0")
V4X = ("4.13", "4.11", "4.01", "4.0")
ZBUDGET_VERSIONS = ("4.12", "4.13", "4.11", "4.01", "5.0")      # v4.0 writes no Z-Budget


def _convert(model, version):
    if version == "4.13":
        rootzone.convert_to_v413(model)
    elif version == "5.0":
        rootzone.convert_to_v50(model)
    elif version != "4.12":
        rootzone.convert_to_v4x(model, version)


# ----------------------------------------------------------------------
# functions run in the model's process (iwfm_harness.SampleModel.run_api)
# ----------------------------------------------------------------------
def rz_report(model):
    """Simulation (api.json says which): run to the end recording the root zone
    getters at every step, then read the root zone budgets and Z-Budgets through
    the model. Inquiry: read them again (now from the files), and the land use
    areas of part of the run's period."""
    import json
    with open("../api.json", encoding="utf-8") as f:
        inquiry = json.load(f)["inquiry"]
    out = {}
    lu = model.get_land_use_type_ids_2()
    elems = np.asarray(model.get_element_ids())
    zones = np.asarray(model.get_subregions_by_element())

    def budget_calls(prefix):
        import os
        no_lwu_flows = os.path.exists("../no_lwu_flows")      # v5.0 (test_v50_lwu_flows)
        bt = model.get_budget_type_ids()
        zt = model.get_zbudget_type_ids()
        blist = model.get_budget_list()
        out[prefix + "budget_names"] = np.array([str(x) for x in blist["name"]])
        out[prefix + "budget_types"] = np.asarray(blist["budget_type_id"])
        out[prefix + "budget_type_ids"] = np.array([bt["rootzone"], bt["lwu"]])
        for key in ("rootzone", "lwu"):
            for loc in (1, 2, 3):
                ts = model.get_budget_time_series(bt[key], loc)
                out[f"{prefix}ts_{key}_{loc}_cols"] = np.array([str(c) for c in ts.columns[1:]])
                out[f"{prefix}ts_{key}_{loc}"] = ts.iloc[:, 1:].to_numpy(float)
                for lut in ("general_ag", "urban", "native_riparian"):
                    if key == "lwu" and (lut == "native_riparian" or no_lwu_flows):
                        continue
                    tag = f"{prefix}{key}_{loc}_{lut}"
                    try:
                        avg, _ = model.get_budget_monthly_average_flows(bt[key], loc, lu[lut])
                        ann = model.get_budget_annual_flows(bt[key], loc, lu[lut])
                    except Exception as e:
                        out[f"{tag}_err"] = np.array(str(e)[:300])
                        continue
                    out[f"{tag}_mcols"] = np.array([str(c) for c in avg.columns])
                    out[f"{tag}_monthly"] = avg.to_numpy(float)
                    out[f"{tag}_acols"] = np.array([str(c) for c in ann.columns])
                    out[f"{tag}_annual"] = ann.to_numpy(float)
        zlist = model.get_zbudget_list()
        out[prefix + "zbudget_names"] = np.array([str(x) for x in zlist["name"]])
        out[prefix + "zbudget_types"] = np.asarray(zlist["zbudget_type_id"])
        out[prefix + "zbudget_type_ids"] = np.array([zt["rootzone"], zt["lwu"]])
        layers = np.ones_like(elems)
        for key in ("rootzone", "lwu"):
            for zone in (1, 2):
                tag = f"{prefix}z_{key}_{zone}"
                try:
                    ts = model.get_zbudget_time_series(zt[key], zone, "horizontal", elems, layers, zones)
                except Exception as e:
                    out[f"{tag}_err"] = np.array(str(e)[:300])
                    continue
                out[f"{tag}_cols"] = np.array([str(c) for c in ts.columns[1:]])
                out[tag] = ts.iloc[:, 1:].to_numpy(float)

    if inquiry:
        budget_calls("inq_")
        for name, n in (("nonponded_ag", int(model.get_n_ag_crops())), ("urban", 1), ("native_riparian", 2)):
            for i in range(1, n + 1):
                try:
                    a = model.get_land_use_areas_for_time_period(lu[name], i, end_date="12/31/1990_24:00")
                    out[f"lua_{name}_{i}"] = a.to_numpy()
                except Exception as e:     # past the last non-ponded crop, ...
                    out[f"luaerr_{name}_{i}"] = np.array(str(e)[:300])
        return out

    sub_t = model.get_location_type_id_subregion()
    el_t = model.get_location_type_id_element()
    rec = {}

    def keep(key, call):
        if f"{key}_err" in out:
            return
        try:
            rec.setdefault(key, []).append(np.asarray(call(), dtype=float))
        except Exception as e:      # v5.0 has no element-level ag demand
            out[f"{key}_err"] = np.array(str(e)[:300])
            rec.pop(key, None)

    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        keep("ag_e", lambda: model.get_supply_requirement_ag_elements())
        keep("ag_s", lambda: model.get_supply_requirement_ag_subregions())
        keep("ur_e", lambda: model.get_supply_requirement_urban_elements())
        keep("ur_s", lambda: model.get_supply_requirement_urban_subregions())
        # lists of locations, in any order (indices)
        keep("ag_s_list", lambda: model._get_supply_requirement_ag(sub_t, [2, 1], 1.0))
        keep("ur_s_list", lambda: model._get_supply_requirement_urban(sub_t, [2], 1.0))
        keep("ag_e_list", lambda: model._get_supply_requirement_ag(el_t, [5, 1, 400, 250], 1.0))
        keep("ur_e_list", lambda: model._get_supply_requirement_urban(el_t, [399, 7], 1.0))
        keep("ag_s_af", lambda: model.get_supply_requirement_ag_subregions(conversion_factor=1.0 / 43560.0))
        for name in ("diversion", "elempump"):
            keep(f"short_{name}_ag", getattr(model, f"get_ag_{name}_supply_shortage_at_origin"))
            keep(f"short_{name}_ur", getattr(model, f"get_urban_{name}_supply_shortage_at_origin"))
        keep("depth_s", lambda: model.get_subregion_ag_pumping_average_depth_to_water())
        keep("depth_z", lambda: model.get_zone_ag_pumping_average_depth_to_water(elems, zones))
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    out.update({k: np.array(v) for k, v in rec.items()})
    out["n_ag_crops"] = np.array(model.get_n_ag_crops())
    out["elem_subregions"] = zones
    out["elem_areas"] = np.asarray(model.get_element_areas())
    return out


# ----------------------------------------------------------------------
# runs
# ----------------------------------------------------------------------
_RUNS = {}


@pytest.fixture(scope="module")
def runs(sample_source, tmp_path_factory):
    """{version: (model, record)} of the one-year runs (made on first use)."""
    def get(version):
        if version not in _RUNS:
            try:
                m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"rz_api_{version}"))
                m.set_end(END)
                _convert(m, version)
                if version == "5.0":
                    (m.dir / "no_lwu_flows").write_text("")
                r = m.run_api(rz_report, timeout=1200)
                r.update(m.run_api(rz_report, inquiry=True))
                _RUNS[version] = (m, r)
            except Exception as e:      # fail every test of the version, without running it again
                _RUNS[version] = e
        if isinstance(_RUNS[version], Exception):
            raise _RUNS[version]
        return _RUNS[version]
    return get


def _scale(table):
    """The largest value of a budget table other than areas (the scale of its round-off)."""
    return max(np.abs(v).max() for c, v in table.items() if "Area" not in c)


def _unitless(title):
    return title.replace("(AC)", "(SQ FT)")


def _budget(model, name, loc):
    import pywfm
    b = pywfm.IWFMBudget(str(model.dir / "Results" / name))
    try:
        v = b.get_values(loc)
        return {c: v[c].to_numpy(float) for c in v.columns if c != "Time"}
    finally:
        b.close_budget_file()


def _close(a, b, rtol=ROUNDOFF, what="", scale=0.0):
    """a and b agree to rtol times the larger of their largest value and scale."""
    a, b = np.asarray(a, float), np.asarray(b, float)
    assert a.shape == b.shape, (what, a.shape, b.shape)
    scale = max(np.abs(a).max(initial=0.0), np.abs(b).max(initial=0.0), scale, 1.0)
    err = np.abs(a - b).max(initial=0.0)
    assert err <= rtol * scale, f"{what}: differs by {err:.3e} (scale {scale:.3e})"


# ----------------------------------------------------------------------
# supply requirements, shortages, depth to groundwater
# ----------------------------------------------------------------------
def _assert_v50_has_no_element_demand(r):
    """v5.0 computes demands by subregion (one average crop per subregion), so
    it refuses element-level requirements, also for a list of elements."""
    for key, kind in (("ag_e", "Agricultural"), ("ur_e", "Urban"), ("ag_e_list", "Agricultural"),
                      ("ur_e_list", "Urban")):
        assert key not in r
        assert f"{kind} water demand cannot be retrieved at the specified location type" in str(r[f"{key}_err"])
    assert r["ag_s"].max() > 0 and r["ur_s"].max() > 0


@pytest.mark.parametrize("version", VERSIONS)
def test_subregion_requirement_is_the_sum_of_its_elements(runs, version):
    """At every step a subregion's ag and urban supply requirement is the sum of
    its elements' (each version keeps both, and the subregional ones are summed
    from the elements')."""
    _, r = runs(version)
    if version == "5.0":
        _assert_v50_has_no_element_demand(r)
        return
    sub = r["elem_subregions"]
    for kind in ("ag", "ur"):
        e, s = r[f"{kind}_e"], r[f"{kind}_s"]
        sums = np.stack([e[:, sub == k].sum(axis=1) for k in (1, 2)], axis=1)
        _close(s, sums, what=f"{kind} requirement")
    assert r["ag_s"].max() > 0 and r["ur_s"].max() > 0, "the run has no demand to check"


@pytest.mark.parametrize("version", VERSIONS)
def test_requirement_for_a_list_of_locations(runs, version):
    """Asking for some locations (in any order) gives those entries of the full
    arrays; a conversion factor scales them."""
    _, r = runs(version)
    assert np.array_equal(r["ag_s_list"], r["ag_s"][:, [1, 0]])
    assert np.array_equal(r["ur_s_list"], r["ur_s"][:, [1]])
    if version != "5.0":
        assert np.array_equal(r["ag_e_list"], r["ag_e"][:, [4, 0, 399, 249]])
        assert np.array_equal(r["ur_e_list"], r["ur_e"][:, [398, 6]])
    _close(r["ag_s_af"] * 43560.0, r["ag_s"], what="ag requirement in acre-feet")


@pytest.mark.parametrize("version", VERSIONS)
def test_requirement_is_the_budgets(runs, version):
    """The requirements reported after a step are the ones the land and water
    use budget records for that step and subregion."""
    m, r = runs(version)
    for k in (1, 2):
        lwu = _budget(m, "LWU.hdf", k)
        _close(r["ag_s"][:, k - 1], lwu["Ag. Supply Requirement (+)"], what=f"ag, subregion {k}")
        _close(r["ur_s"][:, k - 1], lwu["Urban Supply Requirement (+)"], what=f"urban, subregion {k}")


@pytest.mark.parametrize("version", V4X)
def test_getters_reproduce_v412(runs, version):
    """The same system written in another v4.x version reports the same
    requirements, shortages and depths to groundwater at every step, to 1e-12 of
    the largest value: the versions are separate code and can round a state
    differently in the last bit (with gfortran, 1 of 1825 shortages by 1e-7 of
    6e5 from step 344; ifx gives identical values)."""
    _, a = runs("4.12")
    _, b = runs(version)
    for key in ("ag_e", "ag_s", "ur_e", "ur_s", "short_diversion_ag", "short_diversion_ur",
                "short_elempump_ag", "short_elempump_ur", "depth_s", "depth_z"):
        err = np.abs(a[key] - b[key]).max(initial=0.0)
        assert err <= 1e-12 * np.abs(a[key]).max(initial=0.0), f"{key}: differs by {err:g}"


@pytest.mark.parametrize("version", VERSIONS)
def test_zone_depth_with_subregion_zones_is_subregion_depth(runs, version):
    """The ag-pumping weighted depth to groundwater of zones that are the
    subregions is the subregional one (the zone call weights by the elements'
    ag areas, the subregional one by the subregions' ag areas)."""
    _, r = runs(version)
    _close(r["depth_z"], r["depth_s"], what="depth to groundwater")
    assert (r["depth_s"] > 0).any(), "no ag pumping depth to check"


# ----------------------------------------------------------------------
# budgets through the model
# ----------------------------------------------------------------------
BUDGET_FILES = {"rootzone": "RootZone.hdf", "lwu": "LWU.hdf"}


@pytest.mark.parametrize("version", VERSIONS)
def test_budget_time_series_are_the_files(runs, version):
    """Budget time series read through the model (from the root zone object
    during a simulation, from the file for inquiry) are the file's values."""
    m, r = runs(version)
    for key, name in BUDGET_FILES.items():
        for loc in (1, 2, 3):
            f = _budget(m, name, loc)
            cols = [_unitless(c) for c in r[f"inq_ts_{key}_{loc}_cols"]]
            assert cols == list(f), (key, loc, cols, list(f))
            _close(r[f"inq_ts_{key}_{loc}"], np.array([f[c] for c in cols]).T, what=f"{key} {loc}")


# the flows of the monthly and annual calls, as columns of the budget tables
_FLOW_COLUMNS = {"GW Inflow": "Groundwater Inflow"}
_SPECIAL = {("lwu", "general_ag", "Supply Requirement"), ("lwu", "general_ag", "Shortage")}
_PREFIX = {"general_ag": "Ag. ", "urban": "Urban ", "native_riparian": "Native&Riparian Veg. "}


def _column_sums(table, lut, flow):
    """The daily values of the budget column(s) behind a flow of the monthly and
    annual calls (None if the table has no such column)."""
    import re
    p = _PREFIX[lut]
    bare = {re.sub(r" \([+\-=]\)$", "", c)[len(p):]: v for c, v in table.items() if c.startswith(p)}
    if flow == "Change in Storage":
        beg = [v for k, v in bare.items() if k.startswith("Beginning") and "Storage" in k]
        end = [v for k, v in bare.items() if k.startswith("Ending") and "Storage" in k]
        return (sum(beg) - sum(end)) if beg else None
    return bare.get(_FLOW_COLUMNS.get(flow, flow))


@pytest.mark.parametrize("version,key", [(v, k) for k in ("rootzone", "lwu") for v in VERSIONS
                                         if (v, k) != ("5.0", "lwu")])        # see test_v50_lwu_flows
def test_monthly_and_annual_flows_by_land_use(runs, version, key):
    """For each land use, the monthly average flows of a one-year run are the
    month sums of the daily budget values, and the annual flows their year sums
    (each version picks the columns of its own budget layout)."""
    m, r = runs(version)
    months = np.cumsum([0, 31, 30, 31, 31, 28, 31, 30, 31, 30, 31, 31, 30])
    checked = 0
    for loc in (1, 2, 3):
        table = _budget(m, BUDGET_FILES[key], loc)
        for lut in ("general_ag", "urban", "native_riparian"):
            tag = f"inq_{key}_{loc}_{lut}"
            if key == "lwu" and lut == "native_riparian":
                continue
            assert f"{tag}_err" not in r, str(r[f"{tag}_err"])
            for flow, monthly, annual in zip(r[f"{tag}_mcols"], r[f"{tag}_monthly"].T, r[f"{tag}_annual"][0]):
                assert list(r[f"{tag}_acols"]).count(flow) == 1, (flow, r[f"{tag}_acols"])
                daily = _column_sums(table, lut, flow)
                if daily is None:
                    assert np.all(monthly == 0) and annual == 0, (tag, flow)
                    continue
                if (key, lut, flow) in _SPECIAL:
                    continue                # test_lwu_ag_requirement_accumulation
                sums = np.array([daily[months[i]:months[i + 1]].sum() for i in range(12)])
                scale = _scale(table)
                _close(np.abs(monthly), np.abs(sums), rtol=1e-10, scale=scale, what=f"{tag} {flow} monthly")
                _close(abs(annual), abs(daily.sum()), rtol=1e-10, scale=scale, what=f"{tag} {flow} annual")
                checked += 1
    assert checked >= (15 if key == "lwu" else 20), checked


def _accumulated_ag_requirement(table, bounds):
    """Ag supply requirement and shortage of a land and water use budget summed
    over the intervals [bounds[i], bounds[i+1]) of time steps as the budget
    reader is meant to sum them (Class_Budget.f90, ModifiedAgSupplyReq): a
    step's requirement less the previous step's shortage, when that is positive
    and smaller (the shortage carried over is not counted twice); the shortage
    is that requirement less pumping, deliveries and inflow as surface runoff.
    The previous shortage starts at zero in each interval."""
    req, short = table["Ag. Supply Requirement (+)"], table["Ag. Shortage (=)"]
    supply = table["Ag. Pumping (-)"] + table["Ag. Deliveries (-)"] + table.get("Ag. Inflow as Surface Runoff (-)", 0.0 * req)
    out_req, out_short = [], []
    for a, b in zip(bounds[:-1], bounds[1:]):
        prev, r_sum, s_sum = 0.0, 0.0, 0.0
        for t in range(a, b):
            mod = req[t] - prev if (prev > 0 and req[t] > prev) else req[t]
            r_sum += mod
            s_sum += mod - supply[t]
            prev = short[t]
        out_req.append(r_sum)
        out_short.append(s_sum)
    return np.array(out_req), np.array(out_short)


@pytest.mark.parametrize("version", [v for v in VERSIONS if v != "5.0"])     # v5.0: test_v50_lwu_flows
def test_lwu_ag_requirement_accumulation(runs, version):
    """The monthly and annual ag supply requirement and shortage of the land and
    water use budget, for each subregion and the entire model, are the daily
    values accumulated with the shortage carried over left out
    (_accumulated_ag_requirement), not their plain sums: in the sample the
    entire model's WY1991 ag shortage is 4.034e6 cu ft against a plain sum of
    4.282e6, the sum of subregion 1's, which has all of it."""
    m, r = runs(version)
    months = np.cumsum([0, 31, 30, 31, 31, 28, 31, 30, 31, 30, 31, 31, 30])
    for loc in (1, 2, 3):
        table = _budget(m, "LWU.hdf", loc)
        tag = f"inq_lwu_{loc}_general_ag"
        cols = list(r[f"{tag}_mcols"])
        acols = list(r[f"{tag}_acols"])
        req_m, short_m = _accumulated_ag_requirement(table, months)
        req_a, short_a = _accumulated_ag_requirement(table, [0, 365])
        scale = _scale(table)
        for flow, want_m, want_a in (("Supply Requirement", req_m, req_a), ("Shortage", short_m, short_a)):
            _close(np.abs(r[f"{tag}_monthly"][:, cols.index(flow)]), np.abs(want_m), rtol=1e-10, scale=scale,
                   what=f"location {loc} {flow} monthly")
            _close(abs(r[f"{tag}_annual"][0, acols.index(flow)]), abs(want_a[0]), rtol=1e-10, scale=scale,
                   what=f"location {loc} {flow} annual")


def lwu_flows(model):
    bt = model.get_budget_type_ids()
    lu = model.get_land_use_type_ids_2()
    out = {}
    for lut in ("general_ag", "urban"):
        avg, _ = model.get_budget_monthly_average_flows(bt["lwu"], 1, lu[lut])
        out[f"{lut}_monthly"] = avg.to_numpy(float)
        out[f"{lut}_annual"] = model.get_budget_annual_flows(bt["lwu"], 1, lu[lut]).to_numpy(float)
    return out


def test_v50_lwu_flows(runs):
    """v5.0's land and water use budget by land use, monthly and annual: the
    monthly averages of a one-year run add up to the annual flows."""
    m, _ = runs("5.0")
    r = m.run_api(lwu_flows, inquiry=True)
    for lut in ("general_ag", "urban"):
        _close(r[f"{lut}_monthly"].sum(axis=0), r[f"{lut}_annual"][0], rtol=1e-10, what=lut)


@pytest.mark.parametrize("version", ZBUDGET_VERSIONS)
def test_zbudget_with_subregion_zones_is_the_subregional_budget(runs, version):
    """A root zone (land and water use) Z-Budget whose zones are the subregions
    gives each subregion's root zone (land and water use) budget."""
    m, r = runs(version)
    names = dict(zip(r["inq_zbudget_names"], r["inq_zbudget_types"]))
    checked = 0
    for key, name in BUDGET_FILES.items():
        for zone in (1, 2):
            tag = f"inq_z_{key}_{zone}"
            assert f"{tag}_err" not in r, str(r[f"{tag}_err"])
            assert tag in r, (tag, names)
            table = _budget(m, name, zone)
            for c, v in zip(r[f"{tag}_cols"], r[tag].T):
                c = _unitless(c)
                if version == "5.0" and np.isnan(v).any():
                    continue                # test_v50_zbudget_is_finite
                if c in table:
                    _close(v, table[c], rtol=1e-10, scale=_scale(table), what=f"{key} zone {zone}: {c}")
                    checked += 1
    assert checked >= 20, checked


def test_v50_zbudget_is_finite(runs):
    """Every value v5.0's root zone and land and water use Z-Budgets give for
    the subregions as zones is a number."""
    _, r = runs("5.0")
    bad = []
    for key in ("rootzone", "lwu"):
        for zone in (1, 2):
            tag = f"inq_z_{key}_{zone}"
            bad += [f"{key} zone {zone}: {c}" for c, v in zip(r[f"{tag}_cols"], r[tag].T) if not np.isfinite(v).all()]
    assert not bad, bad


@pytest.mark.parametrize("version", ZBUDGET_VERSIONS)
def test_budget_lists_name_their_types(runs, version):
    """The budget and Z-Budget lists pair each root zone budget's name with its
    type ID (the IDs the library gives for the root zone and the land and water
    use budgets)."""
    _, r = runs(version)
    rz, lwu = (int(x) for x in r["inq_budget_type_ids"])
    names = dict(zip(r["inq_budget_names"], (int(x) for x in r["inq_budget_types"])))
    assert names["Root zone budget"] == rz and names["Land and water use budget"] == lwu, names
    zrz, zlwu = (int(x) for x in r["inq_zbudget_type_ids"])
    znames = dict(zip(r["inq_zbudget_names"], (int(x) for x in r["inq_zbudget_types"])))
    assert znames["Root zone zone budget"] == zrz and znames["Land and water use zone budget"] == zlwu, znames


# ----------------------------------------------------------------------
# monthly and annual flows from the root zone object and from the files
# ----------------------------------------------------------------------
# Land uses of the budget calls (as above) and of the Z-Budget calls: the
# v4.x Z-Budgets keep non-ponded crops, rice and refuges apart and have no
# general ag; v5.0's has one ag land use, which all four ag types give.
B_LANDUSES = {"rootzone": ("general_ag", "urban", "native_riparian"), "lwu": ("general_ag", "urban")}
V4_AG_PARTS = ("nonponded_ag", "rice", "refuge")


def flows_two_ways(model):
    """Loaded for inquiry: monthly average and annual root zone and land and
    water use budget and Z-Budget flows of each land use, from this model (the
    root zone object reads its own files) and from a second instance loaded
    from the inquiry data file this one wrote (Class_Model_ForInquiry.f90: the
    root zone version is read from the budget file's titles, then that
    version's reader of the file is used)."""
    out = {}
    b_landuses = {"rootzone": ("general_ag", "urban", "native_riparian"), "lwu": ("general_ag", "urban")}
    z_landuses = {"rootzone": ("general_ag", "nonponded_ag", "rice", "refuge", "urban", "native_riparian"),
                  "lwu": ("general_ag", "nonponded_ag", "rice", "refuge", "urban")}

    def calls(mdl, prefix):
        bt = mdl.get_budget_type_ids()
        zt = mdl.get_zbudget_type_ids()
        lu = mdl.get_land_use_type_ids_2()
        elems = np.asarray(mdl.get_element_ids())
        zones = np.asarray(mdl.get_subregions_by_element())
        layers = np.ones_like(elems)
        for key in ("rootzone", "lwu"):
            for kind, ids, landuses in (("b", (1, 2, 3), b_landuses), ("z", (1, 2), z_landuses)):
                for lut in landuses[key]:
                    for i in ids:
                        tag = f"{prefix}{kind}_{key}_{lut}_{i}"
                        try:
                            if kind == "b":
                                avg, _ = mdl.get_budget_monthly_average_flows(bt[key], i, lu[lut])
                                ann = mdl.get_budget_annual_flows(bt[key], i, lu[lut])
                            else:
                                z = (zt[key], i, "horizontal", elems, layers, zones)
                                avg, _ = mdl.get_zbudget_monthly_average_flows(*z, land_use_type_id=lu[lut])
                                ann = mdl.get_zbudget_annual_flows(*z, land_use_type_id=lu[lut])
                        except Exception as e:
                            out[f"{tag}_err"] = np.array(str(e)[:300])
                            continue
                        out[f"{tag}_mcols"] = np.array([str(c) for c in avg.columns])
                        out[f"{tag}_monthly"] = avg.to_numpy(float)
                        out[f"{tag}_acols"] = np.array([str(c) for c in ann.columns])
                        out[f"{tag}_annual"] = ann.to_numpy(float)
        # land uses the root zone and land and water use budgets don't keep
        refused = {"rootzone": ("nonponded_ag", "rice", "refuge"),
                   "lwu": ("nonponded_ag", "rice", "refuge", "native_riparian")}
        for key, luts in refused.items():
            for lut in luts:
                for what, call in (("monthly", mdl.get_budget_monthly_average_flows),
                                   ("annual", mdl.get_budget_annual_flows)):
                    try:
                        call(bt[key], 1, lu[lut])
                        out[f"{prefix}r_{key}_{lut}_{what}_msg"] = np.array("")
                    except Exception as e:
                        out[f"{prefix}r_{key}_{lut}_{what}_msg"] = np.array(str(e)[:300])
        # a land use type that does not exist (budgets), and the Z-Budget flows of a
        # land use the v4.x Z-Budgets don't keep (general ag), monthly and annual apart
        for key in ("rootzone", "lwu"):
            z = (zt[key], 1, "horizontal", elems, layers, zones)
            for what, call in (("monthly", lambda: mdl.get_budget_monthly_average_flows(bt[key], 1, 99)),
                               ("annual", lambda: mdl.get_budget_annual_flows(bt[key], 1, 99)),
                               ("zmonthly", lambda: mdl.get_zbudget_monthly_average_flows(
                                   *z, land_use_type_id=lu["general_ag"])),
                               ("zannual", lambda: mdl.get_zbudget_annual_flows(*z, land_use_type_id=lu["general_ag"]))):
                try:
                    call()
                    out[f"{prefix}x_{key}_{what}_msg"] = np.array("")
                except Exception as e:
                    out[f"{prefix}x_{key}_{what}_msg"] = np.array(str(e)[:300])
        # land use types none of the budgets and Z-Budgets keep (ponded ag as a whole, urban
        # indoors and outdoors; native vegetation in the land and water use Z-Budget)
        for key in ("rootzone", "lwu"):
            for kind in ("b", "z"):
                luts = ("ponded_ag", "urban_indoor", "urban_outdoor") if kind == "b" else ("ponded_ag", "urban_indoor")
                if (kind, key) == ("z", "lwu"):
                    luts += ("native_riparian",)
                for lut in luts:
                    for what in ("monthly", "annual"):
                        try:
                            if kind == "b":
                                call = (mdl.get_budget_monthly_average_flows if what == "monthly"
                                        else mdl.get_budget_annual_flows)
                                call(bt[key], 1, lu[lut])
                            else:
                                call = (mdl.get_zbudget_monthly_average_flows if what == "monthly"
                                        else mdl.get_zbudget_annual_flows)
                                call(zt[key], 1, "horizontal", elems, layers, zones, land_use_type_id=lu[lut])
                            out[f"{prefix}u_{kind}_{key}_{lut}_{what}_msg"] = np.array("")
                        except Exception as e:
                            out[f"{prefix}u_{kind}_{key}_{lut}_{what}_msg"] = np.array(str(e)[:300])

    calls(model, "obj_")
    model.kill()                    # it keeps the budget files open
    model.kill = lambda: None       # (runner_api kills the model it loaded)
    second = pywfm.IWFMModel("../Preprocessor/PreProcessor_MAIN.IN", "Simulation_Daily_MAIN.IN",
                             is_for_inquiry=1, delete_inquiry_data_file=False)
    try:
        calls(second, "file_")
    finally:
        second.kill()
    return out


_FLOWS = {}


@pytest.fixture(scope="module")
def flows(runs):
    def get(version):
        if version not in _FLOWS:
            m, _ = runs(version)
            _FLOWS[version] = m.run_api(flows_two_ways, inquiry=True)
        return _FLOWS[version]
    return get


def _tags(r, prefix):
    """The calls recorded under prefix (with values or an error)."""
    out = set()
    for k in r:
        if k.startswith(prefix):
            for end in ("_monthly", "_err"):
                if k.endswith(end):
                    out.add(k[len(prefix):-len(end)])
    return sorted(out)


@pytest.mark.parametrize("version", VERSIONS)
def test_flows_from_the_files_are_the_root_zone_objects(flows, version):
    """A model loaded for inquiry from the inquiry data file has no root zone
    object: it picks the root zone version from the budget file and reads the
    monthly average and annual flows of each land use from the root zone and
    land and water use budgets and Z-Budgets with that version's reader. Every
    flow is what the root zone object of the model loaded from the input files
    gives, by the same name, and both refuse the same requests with the same
    message (v4.0 writes no Z-Budget: test_v40_zone_budget_requests_are_refused)."""
    r = flows(version)
    tags = [t for t in _tags(r, "obj_") if not (version == "4.0" and t.startswith("z_"))]
    assert tags == [t for t in _tags(r, "file_") if not (version == "4.0" and t.startswith("z_"))]
    n = 0
    for t in tags:
        if f"obj_{t}_err" in r:
            assert str(r[f"file_{t}_err"]) == str(r[f"obj_{t}_err"]), t
            continue
        assert f"file_{t}_err" not in r, (t, str(r[f"file_{t}_err"]))
        for part in ("mcols", "acols"):
            assert list(r[f"file_{t}_{part}"]) == list(r[f"obj_{t}_{part}"]), (t, part)
        for part in ("monthly", "annual"):
            _close(r[f"file_{t}_{part}"], r[f"obj_{t}_{part}"], rtol=1e-12, what=f"{t} {part}")
        n += 1
    # 15 budget calls; Z-Budget: 9 land uses x 2 zones, v5.0 also general ag
    assert n == {"4.0": 15, "5.0": 37}.get(version, 33), n


def test_v40_zone_budget_requests_are_refused(flows):
    """Root zone v4.0 writes no Z-Budget: asking for one is refused, by the model
    loaded from the input files as by the one loaded from the inquiry data file
    (the full model used to ask the root zone, which returned no flows and no
    error)."""
    r = flows("4.0")
    for prefix in ("file_", "obj_"):
        for t in ("z_rootzone_urban_1", "z_lwu_urban_2"):
            assert "is not found as part of the model output" in str(r.get(f"{prefix}{t}_err")), (prefix, t)


_REFUSED = {
    ("rootzone", "nonponded_ag"): "Non-ponded-crop-specific Root Zone Budget cannot be retrived from the specified budget file!",
    ("rootzone", "rice"): "Root Zone Budget for rice cannot be retrived from the specified budget file!",
    ("rootzone", "refuge"): "Root Zone Budget for refuges cannot be retrived from the specified budget file!",
    ("lwu", "nonponded_ag"): "Non-ponded-crop-specific Land & Water Use Budget cannot be retrived from the specified budget file!",
    ("lwu", "rice"): "Land & Water Use Budget for rice cannot be retrived from the specified budget file!",
    ("lwu", "refuge"): "Land & Water Use Budget for refuges cannot be retrived from the specified budget file!",
    ("lwu", "native_riparian"): "Land & Water Use Budget does not exist for native and riparian vegetation!",
}


@pytest.mark.parametrize("version", VERSIONS)
def test_budgets_refuse_what_they_do_not_keep(flows, version):
    """The subregional root zone and land and water use budgets keep ag as a
    whole (crops have budgets of their own) and the land and water use budget
    has no native vegetation: monthly and annual flows of those land uses are
    refused with a message that says so, from the root zone object and from the
    files (the model loaded from the inquiry data file reported a stale message:
    it did not pass its logger on)."""
    r = flows(version)
    for (key, lut), msg in _REFUSED.items():
        for prefix in ("obj_", "file_"):
            for what in ("monthly", "annual"):
                got = str(r[f"{prefix}r_{key}_{lut}_{what}_msg"])
                assert msg in got, (prefix, key, lut, what, got)


@pytest.mark.parametrize("version", VERSIONS)
def test_land_use_types_no_budget_keeps_are_refused(flows, version):
    """Ponded ag as a whole and urban indoors or outdoors have no flows in any
    root zone or land and water use budget or Z-Budget, nor native vegetation in
    the land and water use Z-Budget: their monthly average and annual flows are
    refused with a message, by the root zone object and from the files (v4.0
    writes no Z-Budget: test_v40_zone_budget_requests_are_refused)."""
    r = flows(version)
    keys = [k for k in r if k.startswith(("obj_u_", "file_u_"))]
    assert len(keys) == 2 * 22, len(keys)
    for k in keys:
        msg = str(r[k])
        if version == "4.0" and "_u_z_" in k:
            assert "is not found as part of the model output" in msg, (k, msg)
        else:
            assert "is not available for the selected land use type!" in msg, (k, msg)


@pytest.mark.parametrize("version", ZBUDGET_VERSIONS)
def test_zone_budgets_refuse_what_they_do_not_keep(flows, version):
    """The v4.x Z-Budgets keep non-ponded crops, rice and refuges apart and have
    no general ag land use: asking for it is refused with a message that says
    so (v4.12, v4.13 and v5.0 reported a stale message: the root zone's logger
    was not passed on). v5.0 has one ag land use, which every ag type gives."""
    r = flows(version)
    for key, what in (("rootzone", "Root Zone ZBudget"), ("lwu", "Land&Water Use ZBudget")):
        for prefix in ("obj_", "file_"):
            for zone in (1, 2):
                tag = f"{prefix}z_{key}_general_ag_{zone}"
                if version == "5.0":
                    for lut in V4_AG_PARTS:
                        part = f"{prefix}z_{key}_{lut}_{zone}"
                        np.testing.assert_array_equal(r[f"{part}_annual"], r[f"{tag}_annual"], err_msg=part)
                else:
                    assert f"{what} is not available for the selected land use type!" in str(r[f"{tag}_err"]), \
                        str(r.get(f"{tag}_err"))


@pytest.mark.parametrize("version", VERSIONS)
def test_unknown_land_use_types_are_refused(flows, version):
    """Budget flows of a land use type that does not exist (99) are refused,
    monthly and annual, from the root zone object and from the files; so are
    the annual Z-Budget flows of general ag, which the v4.x Z-Budgets don't
    keep (asked for apart from the monthly ones)."""
    r = flows(version)
    for prefix in ("obj_", "file_"):
        for key, what in (("rootzone", "Root Zone Budget"), ("lwu", "Land & Water Use Budget")):
            for kind in ("monthly", "annual"):
                msg = str(r[f"{prefix}x_{key}_{kind}_msg"])
                assert f"{what} is not available for the selected land use type!" in msg, (prefix, key, kind, msg)
        if version in ZBUDGET_VERSIONS and version != "5.0":
            for key, what in (("rootzone", "Root Zone ZBudget"), ("lwu", "Land&Water Use ZBudget")):
                for kind in ("zmonthly", "zannual"):
                    msg = str(r[f"{prefix}x_{key}_{kind}_msg"])
                    assert f"{what} is not available for the selected land use type!" in msg,                         (prefix, key, kind, msg)


# names of the Z-Budget flows in the budget calls
_ZNAMES = {"Gain from Land Expansion": "Net Gain from Land Expansion", "ET": "Actual ET"}


@pytest.mark.parametrize("version", ZBUDGET_VERSIONS)
def test_zone_flows_with_subregion_zones_are_the_subregional_flows(flows, version):
    """With the subregions as zones, the twelve monthly averages of each Z-Budget
    flow of a one-year run add up to its annual flow, and each land use's flows
    are the subregion's budget flows of the same name: urban and native and
    riparian vegetation directly, ag as the sum of non-ponded crops, rice and
    refuges (v4.x; the ag supply requirement and shortage of the land and water
    use budget calls are accumulated without the shortage carried over from step
    to step, test_lwu_ag_requirement_accumulation, so they are not sums)."""
    r = flows(version)
    checked = 0
    for key in ("rootzone", "lwu"):
        for lut in B_LANDUSES[key]:
            parts = (lut,) if version == "5.0" or lut != "general_ag" else V4_AG_PARTS
            for zone in (1, 2):
                b = f"obj_b_{key}_{lut}_{zone}"
                bcols, bm = list(r[f"{b}_mcols"]), r[f"{b}_monthly"]
                scale = np.abs(bm).max()
                total = {}
                for p in parts:
                    z = f"obj_z_{key}_{p}_{zone}"
                    zcols, zm, za = list(r[f"{z}_mcols"]), r[f"{z}_monthly"], r[f"{z}_annual"][0]
                    assert zcols == list(r[f"{z}_acols"]), (z, zcols)
                    _close(zm.sum(axis=0), za, rtol=1e-10, scale=scale, what=f"{z}: months against year")
                    for k, c in enumerate(zcols):
                        c = _ZNAMES.get(c, c)
                        total[c] = total.get(c, 0.0) + zm[:, k]
                for c, v in total.items():
                    if (key, lut) == ("lwu", "general_ag") and c in ("Supply Requirement", "Shortage"):
                        continue
                    assert c in bcols, (version, key, lut, c, bcols)
                    _close(v, bm[:, bcols.index(c)], rtol=1e-10, scale=scale, what=f"{key} {lut} zone {zone}: {c}")
                    checked += 1
    assert checked >= 40, checked


# ----------------------------------------------------------------------
# land use areas for a time period
# ----------------------------------------------------------------------
def _element_land_use(model):
    """{element ID: land use column} of the SampleModel's land use files (every
    element has one land use, fraction 1): columns 0-1 the non-ponded crops, 2-6
    the ponded crops, 7 urban, 8 native and 9 riparian vegetation."""
    rz = model.sim / "RootZone"
    files = [("NonPondedAg/CropAreas.dat", 0), ("PondedAg/RiceAreas.dat", 2), ("Urban/UrbanAreas.dat", 7),
             ("NativeVeg/NativeVegArea.dat", 8)]
    out = {}
    for name, first in files:
        for e, vals in rootzone._element_rows(rz / name).items():
            for k, v in enumerate(vals):
                if v > 0:
                    assert e not in out, e
                    out[e] = first + k
    return out


def _file_areas(model, areas, column):
    """Each element's area for one land use column as the files give it."""
    lu = _element_land_use(model)
    return np.array([areas[e - 1] if lu.get(e) == column else 0.0 for e in range(1, len(areas) + 1)])


@pytest.mark.parametrize("version", ("4.12", "4.13", "4.11", "4.01", "4.0"))
def test_land_use_areas_for_a_period(runs, version):
    """Loaded for inquiry, the model reports each element's non-ponded crop,
    urban, native and riparian areas for a period as its files give them (the
    element's area for its one land use; lake elements, whose land use the
    simulation leaves out, keep theirs); the subregional sums less the lake
    elements are the areas of the root zone budget. Root zone v4.0 and v4.01
    keep the land use files open in a model loaded for inquiry: the areas are
    read through the open files (they used to be opened a second time, which
    failed)."""
    m, r = runs(version)
    errors = {k: str(v) for k, v in r.items() if k.startswith("luaerr_")}
    # the SampleModel has two non-ponded crops: a third is an error, not a read
    # past the file's columns (Util_Package_RootZone used to read out of bounds)
    assert "lua_nonponded_ag_3" not in r
    assert "Land use or crop number 3 is not in the non-ponded ag. area file" in errors["luaerr_nonponded_ag_3"], \
        errors.get("luaerr_nonponded_ag_3")
    area, sub = r["elem_areas"], r["elem_subregions"]
    lake = np.isin(np.arange(1, len(area) + 1), sorted(rootzone.lake_elements(m)))
    assert lake.sum() == 10
    got = {}
    for name, col in (("nonponded_ag_1", 0), ("nonponded_ag_2", 1), ("urban_1", 7),
                      ("native_riparian_1", 8), ("native_riparian_2", 9)):
        assert f"lua_{name}" in r, errors.get(f"luaerr_{name}")
        a = r[f"lua_{name}"]
        assert a.shape == (92, len(area)), a.shape             # 10/01 to 12/31/1990
        assert np.all(a == a[0]), name                          # constant land use
        _close(a[0], _file_areas(m, area, col), what=name)
        got[col] = np.where(lake, 0.0, a[0])
    for k in (1, 2):
        budget = _budget(m, "RootZone.hdf", k)
        ponded = sum(np.where(lake, 0.0, _file_areas(m, area, c)) for c in range(2, 7))   # (test_ponded_crop_areas_for_a_period)
        _close(got[0][sub == k].sum() + got[1][sub == k].sum() + ponded[sub == k].sum(),
               budget["Ag. Area (SQ FT)"][0], what=f"ag, subregion {k}")
        _close(got[7][sub == k].sum(), budget["Urban Area (SQ FT)"][0], what=f"urban, subregion {k}")
        _close(got[8][sub == k].sum() + got[9][sub == k].sum(),
               budget["Native&Riparian Veg. Area (SQ FT)"][0], what=f"native, subregion {k}")


def ponded_areas(model):
    lu = model.get_land_use_type_ids_2()
    out = {}
    for i in range(1, 6):
        out[f"ponded_{i}"] = model.get_land_use_areas_for_time_period(lu["ponded_ag"], i,
                                                                     end_date="10/31/1990_24:00").to_numpy()
    return out


@pytest.mark.parametrize("version", ["4.12", "4.11", "4.13", "4.0"])
def test_ponded_crop_areas_for_a_period(runs, version):
    """The five ponded crops' areas for a period as the files give them: the
    SampleModel's only ponded crop (the third, rice with no decomposition
    water) covers its elements, the others nothing."""
    m, rec = runs(version)
    r = m.run_api(ponded_areas, inquiry=True)
    for i in range(1, 6):
        _close(r[f"ponded_{i}"][0], _file_areas(m, rec["elem_areas"], 1 + i), what=f"ponded crop {i}")
    assert r["ponded_3"].sum() > 0


# ----------------------------------------------------------------------
# calls made during a simulation
# ----------------------------------------------------------------------
def sim_mode_calls(model):
    """A few steps, then the land use area and budget calls on the simulation
    model, then the rest of the run (to ../end.txt); without ../calls, only the
    run."""
    import os
    out = {}
    with open("../end.txt") as f:
        n_steps = int(f.read())
    for step in range(1, n_steps + 1):
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        if step == 3 and os.path.exists("../calls"):
            lu = model.get_land_use_type_ids_2()
            bt = model.get_budget_type_ids()
            calls = {
                "lua_urban": lambda: model.get_land_use_areas_for_time_period(
                    lu["urban"], 1, begin_date="10/01/1990_24:00", end_date="10/05/1990_24:00").to_numpy(),
                "lua_nonponded": lambda: model.get_land_use_areas_for_time_period(
                    lu["nonponded_ag"], 1, begin_date="10/01/1990_24:00", end_date="01/31/1991_24:00").to_numpy(),
                "ncol_rootzone": lambda: model.get_budget_n_columns(bt["rootzone"], 1),
                "ncol_lwu": lambda: model.get_budget_n_columns(bt["lwu"], 1),
            }
            for key, call in calls.items():
                try:
                    out[key] = np.asarray(call())
                except Exception as e:
                    out[f"{key}_err"] = np.array(str(e)[:300])
    return out


SIM_MODE_STEPS = 45     # to 11/14/1990: past the land use files' second record (test_land_use_change.py)


def _sim_mode_run(sample_source, tmp_path_factory, name, calls):
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp(name))
    m.set_end("11/14/1990_24:00")
    old = rootzone.element_land_use(m)
    rootzone.set_land_use_change(m, "10/15/1990_24:00", {e: 0.5 * v + 0.5 * np.roll(v, 1) for e, v in old.items()})
    (m.dir / "end.txt").write_text(str(SIM_MODE_STEPS))
    if calls:
        (m.dir / "calls").write_text("")
    return m, m.run_api(sim_mode_calls)


@pytest.fixture(scope="module")
def sim_mode(sample_source, tmp_path_factory):
    return _sim_mode_run(sample_source, tmp_path_factory, "rz_api_sim_mode", True)


def test_land_use_areas_during_a_simulation(sim_mode, sample_source, tmp_path_factory):
    """The land use areas of a period can be asked for during a simulation (the
    pywfm docstring says the fork library allows it): they are read through the
    open land use files (opening them a second time failed), which are then left
    as the simulation had them, so the run goes on as without the call (the land
    use files have a second record within the run, which the run must still
    read at its date)."""
    m, r = sim_mode
    assert "lua_urban_err" not in r, str(r["lua_urban_err"])
    assert r["lua_urban"].shape == (5, 400)
    assert "lua_nonponded_err" not in r, str(r["lua_nonponded_err"])
    a = r["lua_nonponded"]
    assert a.shape == (123, 400)
    assert not np.array_equal(a[0], a[-1]), "the period's areas do not include the second record"
    ref, _ = _sim_mode_run(sample_source, tmp_path_factory, "rz_api_sim_mode_ref", False)
    diffs = h.output_differences(ref.dir / "Results", m.dir / "Results")
    assert not diffs, diffs[:20]


def test_budget_columns_during_a_simulation(sim_mode):
    """The number of columns of the root zone and land and water use budgets,
    asked of the simulation model, is the files' (the other tests read the
    budgets for inquiry)."""
    m, r = sim_mode
    for key, name in (("rootzone", "RootZone.hdf"), ("lwu", "LWU.hdf")):
        assert f"ncol_{key}_err" not in r, str(r[f"ncol_{key}_err"])
        assert int(r[f"ncol_{key}"]) == len(_budget(m, name, 1))


# ----------------------------------------------------------------------
# setting land use areas and computing future demands through the library
# ----------------------------------------------------------------------
def stepped(model):
    """Step through the run reading the time series data as they are (the
    reference for the runs below), or overwriting the subregional land use
    areas with ../overwrite.npz's (n_subregions x land uses), or computing
    future demands at the second step (../future.json)."""
    import json
    import os
    areas = np.load("../overwrite.npz")["areas"] if os.path.exists("../overwrite.npz") else None
    future = json.load(open("../future.json")) if os.path.exists("../future.json") else None
    out, step = {}, 0
    while True:
        model.advance_time()
        step += 1
        if areas is None:
            model.read_timeseries_data()
        else:
            model.read_timeseries_data_overwrite(land_use_areas=areas)
        if future is not None and step == future["step"]:
            model.compute_future_water_demands(future["end"])
            out["future"] = np.array([[model.get_future_water_demand_for_diversion(int(d), date)
                                       for d in model.get_diversion_ids()] for date in future["dates"]])
        model.simulate_for_one_timestep()
        if future is not None and step == future["step"]:
            out["ag_e"] = np.asarray(model.get_supply_requirement_ag_elements())
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return out


_REFERENCE = {}


@pytest.fixture(scope="module")
def reference(sample_source, tmp_path_factory):
    """{version: model} of plain stepped runs to END_SHORT."""
    def get(version):
        if version not in _REFERENCE:
            m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"rz_api_ref_{version}"))
            m.set_end(END_SHORT)
            _convert(m, version)
            m.run_api(stepped)
            _REFERENCE[version] = m
        return _REFERENCE[version]
    return get


def _v4_region_areas(model, areas, subregions):
    """Subregional areas of the 10 land uses of the v4.x SampleModel (see
    _element_land_use), lake elements left out."""
    lu = _element_land_use(model)
    lakes = rootzone.lake_elements(model)
    out = np.zeros((2, 10))
    for e, col in lu.items():
        if e not in lakes:
            out[subregions[e - 1] - 1, col] += areas[e - 1]
    return out


def _overwrite_run(sample_source, tmp_path_factory, version, name, areas):
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp(name))
    m.set_end(END_SHORT)
    _convert(m, version)
    np.savez(m.dir / "overwrite.npz", areas=areas)
    m.run_api(stepped)
    return m


def _budget_tables_close(a, b, names=("RootZone.hdf", "LWU.hdf"), rtol=1e-10):
    for name in names:
        for loc in (1, 2, 3):
            ta, tb = _budget(a, name, loc), _budget(b, name, loc)
            for c in ta:
                _close(ta[c], tb[c], rtol=rtol, scale=_scale(ta), what=f"{name} {loc} {c}")


@pytest.mark.parametrize("version", ("4.12", "4.0"))
@pytest.mark.parametrize("change", ["none", "move"])
def test_overwriting_land_use_areas(runs, reference, sample_source, tmp_path_factory, version, change):
    """Subregional land use areas set through the library every step
    (IW_Model_ReadTSData_Overwrite) are the areas the root zone simulates: the
    root zone budget's ag, urban and native areas are the ones given, at every
    step. 'none' gives the areas the files give (the sums of the element areas,
    lake elements left out), so the run must be the run without them (to
    round-off: the areas are summed and split again); 'move' gives half of the
    first non-ponded crop's area in subregion 1 to native vegetation. (Lake
    elements, which the simulation leaves out of the land use, were made native
    vegetation and given part of the subregional areas from step 2 on.)"""
    _, r = runs(version)
    ref = reference(version)
    areas = _v4_region_areas(ref, r["elem_areas"], r["elem_subregions"])
    if change == "move":
        moved = 0.5 * areas[0, 0]
        areas[0, 0] -= moved
        areas[0, 8] += moved
    m = _overwrite_run(sample_source, tmp_path_factory, version, f"rz_api_ow_{change}_{version}", areas)
    for k in (1, 2):
        b = _budget(m, "RootZone.hdf", k)
        for col, cols in (("Ag. Area (SQ FT)", slice(0, 7)), ("Urban Area (SQ FT)", slice(7, 8)),
                          ("Native&Riparian Veg. Area (SQ FT)", slice(8, 10))):
            _close(b[col], np.full(len(b[col]), areas[k - 1, cols].sum()), rtol=1e-10, what=f"{col}, subregion {k}")
    if change == "none":
        _budget_tables_close(ref, m)


def test_v50_overwriting_crop_areas_with_the_file_areas(runs, reference, sample_source, tmp_path_factory):
    """v5.0 takes the crop areas of the overwrite (the subregional crop mix of
    its average crop); the file's crop areas give the run without overwrite."""
    _, r = runs("5.0")
    ref = reference("5.0")
    crops = rootzone._element_rows(ref.sim / "RootZone" / "v50" / "CropSubregionArea.dat")
    n = int(r["n_ag_crops"])
    areas = np.zeros((2, n + 3))
    for k in (1, 2):
        areas[k - 1, :n] = crops[k]
    m = _overwrite_run(sample_source, tmp_path_factory, "5.0", "rz_api_ow_v50", areas)
    _budget_tables_close(ref, m)


@pytest.mark.parametrize("version", ("4.12",))
def test_future_demands_leave_the_run_unchanged(reference, sample_source, tmp_path_factory, version):
    """Computing future demands works on a copy of the root zone and rewinds the
    time series files, so the run goes on as without it: every output is the
    plain run's."""
    ref = reference(version)
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"rz_api_future_{version}"))
    m.set_end(END_SHORT)
    _convert(m, version)
    (m.dir / "future.json").write_text(json.dumps(dict(
        step=2, end="10/10/1990_24:00", dates=["10/02/1990_24:00", "10/05/1990_24:00"])))
    r = m.run_api(stepped)
    assert r["future"].shape[0] == 2
    diffs = h.output_differences(ref.dir / "Results", m.dir / "Results")
    assert not diffs, diffs[:20]
