"""Library calls on a root zone v4.1 (test_rootzone_api.py covers v4.0, v4.01,
v4.11, v4.12, v4.13 and v5.0).

The SampleModel's root zone written as v4.1 (iwfm_harness.rootzone
convert_to_v4x), with root zone and land and water use budgets of every
non-ponded and ponded crop (set_budget_crops), is run for one water year and
loaded for inquiry. Then:

- the budgets of each type have the files' columns, also the crop budgets;
- the monthly average flows of each land use of the one-year run add up to its
  annual flows, and the budgets refuse the land uses they do not keep and a
  land use type that does not exist;
- the land use areas of a period are the files' (fractions of the element
  areas), for each land use, and an unknown land use type is refused with a
  message that says so (it used to report a stale message: the v4.1 reader
  logged it to the default logger instead of the model's).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "09/30/1991_24:00"         # one water year (annual flows need one)
BUDGETS = ("rootzone", "lwu", "npcrop_rz", "npcrop_lwu", "pcrop_rz", "pcrop_lwu")
FILES = {"rootzone": "RootZone.hdf", "lwu": "LWU.hdf", "npcrop_rz": "RZBud_NP_Crops.hdf",
         "npcrop_lwu": "LWU_NP_Crops.hdf", "pcrop_rz": "RZBud_P_Crops.hdf", "pcrop_lwu": "LWU_P_Crops.hdf"}


def v41_calls(model):
    """Budget columns and flows, land use areas of October 1990 (inquiry)."""
    out = {}
    bt = model.get_budget_type_ids()
    lu = model.get_land_use_type_ids_2()

    def rec(tag, call):
        try:
            v = call()
            if hasattr(v, "columns"):
                out[tag + "_cols"] = np.array([str(c) for c in v.columns])
                v = v.select_dtypes("number").to_numpy(float)
            out[tag] = np.asarray(v, dtype=float)
        except Exception as e:
            out[tag + "_err"] = np.array(str(e)[:400])

    for key in ("rootzone", "lwu", "npcrop_rz", "npcrop_lwu", "pcrop_rz", "pcrop_lwu"):
        for loc in (1, 2):
            rec(f"n_{key}_{loc}", lambda: model.get_budget_n_columns(bt[key], loc))
    for key in ("rootzone", "lwu"):
        for lut in ("general_ag", "urban", "native_riparian", "rice"):
            rec(f"ann_{key}_{lut}", lambda: model.get_budget_annual_flows(bt[key], 2, lu[lut]))
            rec(f"mon_{key}_{lut}", lambda: model.get_budget_monthly_average_flows(bt[key], 2, lu[lut])[0])
        rec(f"ann_{key}_unknown", lambda: model.get_budget_annual_flows(bt[key], 2, 99))
        rec(f"mon_{key}_unknown", lambda: model.get_budget_monthly_average_flows(bt[key], 2, 99)[0])
    for name, lut, crop in (("nonponded_1", lu["nonponded_ag"], 1), ("nonponded_2", lu["nonponded_ag"], 2),
                            ("ponded_3", lu["ponded_ag"], 3), ("urban_1", lu["urban"], 1),
                            ("native_1", lu["native_riparian"], 1), ("native_2", lu["native_riparian"], 2),
                            ("unknown", 99, 1)):
        rec(f"lua_{name}", lambda: model.get_land_use_areas_for_time_period(lut, crop, end_date="10/31/1990_24:00"))
    return out


@pytest.fixture(scope="module")
def v41(scenarios):
    def setup(m):
        rootzone.convert_to_v4x(m, "4.1")
        rootzone.set_budget_crops(m)
    m = scenarios.run("rz_v41_crop_budgets", setup=setup, end=END)[0]
    return m, m.run_api(v41_calls, inquiry=True)


def test_budget_columns_are_the_files(v41):
    m, r = v41
    for key, name in FILES.items():
        tables = rootzone.budget_tables(m.dir / "Results" / name)
        for loc in (1, 2):
            assert f"n_{key}_{loc}_err" not in r, str(r[f"n_{key}_{loc}_err"])
            assert int(r[f"n_{key}_{loc}"]) == len(tables[loc - 1]), (key, loc)


@pytest.mark.parametrize("key,lut", [("rootzone", "general_ag"), ("rootzone", "urban"),
                                     ("rootzone", "native_riparian"), ("lwu", "general_ag"), ("lwu", "urban")])
def test_monthly_flows_add_up_to_the_annual_flows(v41, key, lut):
    """Subregion 2 (rice, urban land and native vegetation): the twelve monthly
    averages of a one-year run are the year's months; they add up to the year."""
    _, r = v41
    for k in (f"mon_{key}_{lut}", f"ann_{key}_{lut}"):
        assert f"{k}_err" not in r, str(r[f"{k}_err"])
    mon, ann = r[f"mon_{key}_{lut}"], r[f"ann_{key}_{lut}"]
    assert list(r[f"mon_{key}_{lut}_cols"]) == list(r[f"ann_{key}_{lut}_cols"])
    assert mon.shape == (12, ann.shape[1]) and np.abs(ann).max() > 0
    assert np.abs(mon.sum(axis=0) - ann[0]).max() <= 1e-10 * np.abs(ann).max()


@pytest.mark.parametrize("key,lut,msg", [
    ("lwu", "native_riparian", "Land & Water Use Budget does not exist for native and riparian vegetation!"),
    ("lwu", "rice", "Land & Water Use Budget for rice cannot be retrived from the specified budget file!"),
    ("rootzone", "rice", "Root Zone Budget for rice cannot be retrived from the specified budget file!")])
def test_budgets_refuse_what_they_do_not_keep(v41, key, lut, msg):
    _, r = v41
    for what in ("mon", "ann"):
        assert msg in str(r.get(f"{what}_{key}_{lut}_err")), (what, str(r.get(f"{what}_{key}_{lut}_err")))


@pytest.mark.parametrize("key,msg", [("lwu", "Land & Water Use Budget is not available for the selected land use type!"),
                                     ("rootzone", "Root Zone Budget is not available for the selected land use type!")])
def test_budgets_refuse_an_unknown_land_use_type(v41, key, msg):
    _, r = v41
    for what in ("mon", "ann"):
        assert msg in str(r.get(f"{what}_{key}_unknown_err")), (what, str(r.get(f"{what}_{key}_unknown_err")))


def test_land_use_areas_for_a_period_are_the_files(v41):
    """October 1990 (the files have one record): each land use's area at every
    element is its fraction times the element area."""
    m, r = v41
    frac = rootzone.element_land_use(m)
    area = rootzone.element_areas(m)
    eids = sorted(frac)
    for name, column in (("nonponded_1", 0), ("nonponded_2", 1), ("ponded_3", 4), ("urban_1", 7),
                         ("native_1", 8), ("native_2", 9)):
        assert f"lua_{name}_err" not in r, str(r[f"lua_{name}_err"])
        got = r[f"lua_{name}"]
        want = np.array([area[e] * frac[e][column] for e in eids])
        assert got.shape == (31, len(eids)), (name, got.shape)
        assert np.abs(got - want).max() <= 1e-9 * max(want.max(), 1.0), name


def test_unknown_land_use_type_is_refused(v41):
    _, r = v41
    msg = str(r.get("lua_unknown_err"))
    assert "Land use type for which element areas are being retrieved is not recognized!" in msg, msg
