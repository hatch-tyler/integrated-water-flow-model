"""A model loaded for inquiry from its inquiry data file reports what the same
model loaded for inquiry from its input files reports.

The first model loaded for inquiry (after a run) reads every input file,
builds every component and writes IW_ModelData_ForInquiry.bin
(Class_Model_ForInquiry.f90 PrintModelData). A later one finds that file and
builds only the grid, stratigraphy and a few components; locations, names,
hydrographs and budgets then come from the data file and the output files
(Model_ForInquiry), and aquifer parameters are read again from the
groundwater input (AppGW GetAquiferParameters_FromFile). Two code paths for
every call, so they must agree, call by call, for every budget, zone budget,
hydrograph and location type of the SampleModel's one-year run; and what they
report must match the output files and the inputs. One exception: the data
file keeps no hydrograph coordinates, and the model loaded from it refuses
them (reports.without_coordinates checks the message and leaves them out).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness.reports import inquiry_report, report_differences, without_coordinates


@pytest.fixture(scope="module")
def year(scenarios):
    """The SampleModel as given, 10/1990-9/1991 (shared with the budget tests)."""
    return scenarios.run("on_as_given")[0]


@pytest.fixture(scope="module")
def both(year):
    """(data file written, inquiry from the inputs, inquiry from the data file)."""
    data_file = year.sim / "IW_ModelData_ForInquiry.bin"
    a = year.run_api(inquiry_report, inquiry=True, timeout=1200)
    written = data_file.exists()
    b = year.run_api(inquiry_report, inquiry=True, timeout=1200, keep_inquiry_data=True)
    return (written,) + without_coordinates(a, b)


def test_first_inquiry_writes_the_data_file(both):
    assert both[0]


CALENDAR_YEAR_ERRORS = {
    "cy|bud": "At least 1 calendar year of simulation period must be selected to obtain annual budget flows",
    "cy|zbud": "At least 1 calendar year of simulation period must be selected to obtain annual ZBudget flows",
    "cy|cumgw": "At least 1 calendar year of simulation period must be selected to obtain annual cumulative change",
    "cy|zcumgw": "At least 1 calendar year of simulation period must be selected to obtain annual cumulative change",
}


def test_every_call_succeeds_except_calendar_years(both):
    """Every call succeeds on both models, except the annual values by calendar
    year: a run from 10/1990 to 9/1991 has no whole calendar year, and the
    calls say so."""
    _, a, b = both
    for way, d in (("input", a), ("file", b)):
        errors = {k[6:]: str(v) for k, v in d.items() if k.startswith("error|")}
        unexpected = sorted(f"{k}: {v}" for k, v in errors.items() if k not in CALENDAR_YEAR_ERRORS)
        assert not unexpected, way + ": " + "; ".join(unexpected)
        for k, msg in CALENDAR_YEAR_ERRORS.items():
            assert msg in errors.get(k, ""), (way, k, errors.get(k))


def test_data_file_model_reports_what_the_input_model_reports(both):
    """Same keys, and the same values: integers, names and titles exactly, flows to
    round-off (both ways read the same output files)."""
    _, a, b = both
    assert sorted(a) == sorted(b), sorted(set(a) ^ set(b))
    bad = report_differences(a, b, sorted(a))
    assert not bad, "\n".join(bad[:40])


def test_locations_match_the_inputs(both, year):
    """Counts and IDs of nodes, elements, subregions, stream nodes and reaches
    and hydrographs, against the input files."""
    _, a, _ = both
    ids, _, _ = year.nodes()
    eids, _, subr = year.elements()
    np.testing.assert_array_equal(a["locids|nodes"], ids)
    np.testing.assert_array_equal(a["locids|elements"], eids)
    np.testing.assert_array_equal(np.sort(a["locids|subregion"]), np.unique(subr))
    for name in ("nodes", "elements", "subregion", "streamnode", "streamreach", "gwheadobs",
                 "subsidenceobs", "streamhydobs", "lake", "smallwatershed", "streamnodebud"):
        assert int(a[f"nloc|{name}"]) == len(a[f"locids|{name}"]), name
    gw_main = year.sim / "GW" / "GW_MAIN.dat"
    assert int(a["nloc|gwheadobs"]) == int(h.get_tagged_value(gw_main, "NOUTH"))
    assert int(a["nloc|subsidenceobs"]) == int(h.get_tagged_value(year.sim / "GW" / "Subsidence.dat", "NOUTS"))
    assert int(a["nloc|zone"]) == 0 and a["locids|zone"].size == 0
    np.testing.assert_array_equal(a["names|gwheadobs"], [f"GWHyd{i}" for i in a["locids|gwheadobs"]])


BUDGET_FILES = {"Groundwater budget": "GW.hdf", "Stream node budget": "StrmNodeBud.hdf",
                "Stream reach budget": "StrmBud.hdf", "Land and water use budget": "LWU.hdf",
                "Root zone budget": "RootZone.hdf", "Unsaturated zone budget": "UnsatZoneBud.hdf",
                "Lake budget": "LakeBud.hdf", "Small watershed budget": "SWShed.hdf"}


def test_budget_series_are_the_budget_files(both, year):
    """Every budget's time series at its first and last location is what the
    Budget library reads from the file (Results/*.hdf), for both models. A
    location index counts locations in the model's order (get_location_ids):
    the SampleModel's reaches are numbered 2, 1, 3 upstream to downstream, and
    the stream reach budget lists them by ID, so reach index 1 is the file's
    second location."""
    import pywfm
    _, a, b = both
    np.testing.assert_array_equal(a["locids|streamreach"], [2, 1, 3])
    checked = 0
    for name, bt in zip(a["budget_list|name"], a["budget_list"][:, 0].astype(int)):
        budget = pywfm.IWFMBudget(str(year.dir / "Results" / BUDGET_FILES[str(name)]))
        try:
            names = budget.get_location_names()
            for key in [k for k in a if k.startswith(f"bud|{bt}|") and k.endswith("|ts")]:
                loc = int(key.split("|")[2])
                if str(name) == "Stream reach budget":
                    rid = int(a["locids|streamreach"][loc - 1])
                    loc = 1 + [i for i, n in enumerate(names) if n.endswith(f"(REACH {rid})")][0]
                raw = budget.get_values(loc).drop(columns="Time").to_numpy()
                for d in (a, b):
                    np.testing.assert_allclose(d[key], raw, rtol=1e-12, atol=0, err_msg=key)
                checked += 1
        finally:
            budget.close_budget_file()
    assert checked >= 14


def test_monthly_series_with_volume_factor(both):
    """Monthly values of the groundwater budget with a volume factor of 2 are
    twice the sums of the daily flows of each month (storages excluded)."""
    _, a, _ = both
    key = [k for k in a if k.startswith("bud|") and k.endswith("|1|ts") and
           "Gain from Stream (+)" in list(a[k + "|cols"])][0]
    cols = [c for c in a[key + "|cols"] if c != "Time"]
    flows = [i for i, c in enumerate(cols) if "(+)" in c or "(-)" in c and "Storage" not in c]
    flows = [i for i in flows if "Storage" not in cols[i]]
    months = np.array([t[:7] for t in a[key + "|time"]])
    sums = np.array([a[key][months == mo].sum(axis=0) for mo in dict.fromkeys(months)])
    mon = a[key[:-3] + "|ts_mon"]
    assert mon.shape[0] == 12 and len(flows) >= 8
    np.testing.assert_allclose(mon[:, flows], 2.0 * sums[:, flows], rtol=1e-12, atol=1e-6)


def test_one_year_monthly_averages_add_up_to_the_annual_flows(both):
    """Over one water year each month's average is that month's flow: the twelve
    add up to the year's flow, and their standard deviations are zero; for every
    budget, location and land use, and every zone budget."""
    _, a, _ = both
    checked = 0
    for key in [k for k in a if k.endswith("|annual") and (k.startswith("bud|") or k.startswith("zbud|"))]:
        base = key[:-len("|annual")]
        annual, cols = a[key], list(a[key + "|cols"])
        mean, sd = a[base + "|monthly#0"], a[base + "|monthly#1"]
        assert list(a[base + "|monthly#0|cols"]) == cols, base
        assert annual.shape == (1, len(cols)), (base, annual.shape)
        np.testing.assert_allclose(mean.sum(axis=0), annual[0], rtol=1e-12, atol=1e-3, err_msg=base)
        assert np.all(sd == 0), base
        checked += 1
    assert checked >= 30, checked


def test_zone_storage_change_of_subregion_zones_is_the_subregion_budget(both):
    """With zones = subregions, a zone's cumulative storage change (daily and by
    year) is its subregion's from the groundwater budget."""
    _, a, _ = both
    for z in (1, 2):
        np.testing.assert_allclose(a[f"zcumgw|{z}"], a[f"cumgw|{z}"], rtol=1e-9)
        np.testing.assert_allclose(a[f"zcumgw_ann|{z}"], a[f"cumgw_ann|{z}"], rtol=1e-9)
        assert a[f"cumgw_ann|{z}"][0] == 0
        np.testing.assert_allclose(a[f"cumgw_ann|{z}"][-1], a[f"cumgw|{z}"][-1], rtol=1e-12)
        np.testing.assert_allclose(a[f"cumgw_mon|{z}"][-1], a[f"cumgw|{z}"][-1], rtol=1e-12)


def test_aquifer_parameters_are_the_inputs(both, year):
    """The SampleModel's parametric grid gives every node Kh 50 ft/day, aquifer Kv
    1, aquitard Kv 0.2, Sy 0.25, Ss 1e-6 /ft; the storage coefficient is Ss
    times the aquifer thickness less the 10 ft of interbeds, or Sy in the
    unconfined top layer. Both ways, all at once and one by one (the inquiry
    model from the data file reads them from the groundwater input again)."""
    _, a, b = both
    _, gse, tops, bottoms = year.strata()
    stor = 1e-6 * (tops - bottoms - 10.0)
    stor[0][tops[0] == gse] = 0.25
    for d in (a, b):
        for k, v in (("kh", 50.0), ("kv", 1.0), ("aqtkv", 0.2), ("sy", 0.25)):
            np.testing.assert_allclose(d[f"aq|{k}"], v, rtol=1e-12, err_msg=k)
        np.testing.assert_allclose(d["aq|ss"], stor, rtol=1e-9)
        for i, k in enumerate(("kh", "kv", "aqtkv", "sy", "ss")):
            np.testing.assert_array_equal(d[f"aq|all#{i}"], d[f"aq|{k}"], err_msg=k)


@pytest.fixture(scope="module")
def simulated(scenarios):
    """The same calls on the same model loaded for simulation, after simulating
    the year (budgets from the files it has just written)."""
    m = scenarios.model("inq_simulated")
    m.set_end("09/30/1991_24:00")
    return m.run_api(inquiry_report, timeout=1200)


def test_simulated_model_reports_what_the_inquiry_model_reports(both, simulated):
    """After its run, the model loaded for simulation answers every call as the
    model loaded for inquiry does: locations, names, aquifer parameters and
    every budget and zone budget value (from the files it has just written,
    through its own budget objects). Two calls failed before: whole-year values
    (annual and monthly averages) counted the period from the current date, the
    end of the run, so none were left; and zone budgets were built from system
    data the zone budget being written never kept (Class_ZBudget.f90
    Create_ZBudget), so no element was in the model.

    Hydrographs are read from the HDF copy of the text output that loading for
    inquiry makes; a model loaded for simulation has none, and says so."""
    _, a, _ = both
    s = simulated
    errors = {k[6:]: str(v) for k, v in s.items() if k.startswith("error|")}
    unexpected = sorted(f"{k}: {v}" for k, v in errors.items()
                        if k not in CALENDAR_YEAR_ERRORS and not k.startswith("hyd|"))
    assert not unexpected, "; ".join(unexpected)
    for k, v in errors.items():
        if k.startswith("hyd|"):
            assert "Error in opening HDF5 file" in v and ".hdf" in v, (k, v)
    expected = [k for k in a if not k.startswith(("error|", "hyd|"))]
    missing = [k for k in expected if k not in s]
    assert not missing, missing[:20]
    bad = report_differences(a, s, expected)
    assert not bad, "\n".join(bad[:40])
