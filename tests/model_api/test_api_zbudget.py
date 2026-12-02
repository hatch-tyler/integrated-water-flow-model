"""Zone budgets through the library: the model's annual zone budget calls
(IW_Model_GetZBudget_AnnualFlows, _AnnualCumGWStorChange and their _1
versions) on one water year of the SampleModel, and IW_ZBudget_GenerateZoneList
on its groundwater zone budget file.

Zones equal to the subregions must give the subregional budgets; annual flows
are the sums of the daily zone budget by water year.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h


@pytest.fixture(scope="module")
def year(scenarios):
    """The SampleModel as given, 10/1990-9/1991 (shared with the budget and supply
    adjustment tests)."""
    model, _ = scenarios.run("on_as_given")
    return model


def zbudget_year(model):
    """Groundwater zone budget of zone 1 with zones = subregions, by water year
    and by day; and the subregional groundwater budget of subregion 1."""
    out = {}
    zb = model.get_zbudget_list()
    gw = zb[zb["name"].str.contains("groundwater", case=False)].iloc[0]
    ztype = int(gw["zbudget_type_id"])
    elems = [int(e) for e in model.get_element_ids()]
    zones = [int(s) for s in model.get_subregions_by_element()]
    layers = [1] * len(elems)
    begin, end = "09/30/1990_24:00", "09/30/1991_24:00"
    zone = (1, "horizontal", elems, layers, zones)

    series = model.get_zbudget_time_series(ztype, *zone)
    out["series_cols"] = np.array([str(c) for c in series.columns[1:]])
    out["series"] = series.iloc[:, 1:].to_numpy(dtype=float)

    # the _1 version (water years), as pywfm calls it, and the original call
    import ctypes
    annual_1 = model.get_zbudget_annual_flows(ztype, *zone, begin_date=begin, end_date=end)
    extent, n, e, la, z = model._zone_arrays("horizontal", elems, layers, zones)
    head = [ctypes.byref(ctypes.c_int(ztype)), ctypes.byref(ctypes.c_int(1)), ctypes.byref(ctypes.c_int(0)),
            ctypes.byref(extent), ctypes.byref(n), e, la, z]
    n_flows = model._flow_bound(model.get_zbudget_n_columns(ztype, *zone))
    annual = model._flows("IW_Model_GetZBudget_AnnualFlows", head, n_flows, model._n_years(begin, end),
                          begin, end, 1.0, False)
    out["annual_cols"] = np.array([str(c) for c in annual.columns])
    out["annual"] = annual.to_numpy(dtype=float)
    out["annual_years"] = np.asarray(annual.index, dtype=int)
    out["annual_1_cols"] = np.array([str(c) for c in annual_1.columns])
    out["annual_1"] = annual_1.to_numpy(dtype=float)
    out["annual_1_years"] = np.asarray(annual_1.index, dtype=int)

    head = [ctypes.byref(ctypes.c_int(1)), ctypes.byref(extent), ctypes.byref(n), e, la, z]
    cum = model._annual_cumulative("IW_Model_GetZBudget_AnnualCumGWStorChange", head, begin, end, 1.0, False)
    out["cum_annual"] = cum.to_numpy(dtype=float)
    out["cum_annual_years"] = np.asarray(cum.index, dtype=int)
    out["cum_annual_1"] = np.asarray(model.get_zbudget_annual_cumulative_gw_storage_change(
        *zone, begin_date=begin, end_date=end), dtype=float)
    out["cum_series"] = model.get_zbudget_cumulative_gw_storage_change(
        1, "horizontal", elems, layers, zones)["cumulative_storage_change"].to_numpy(dtype=float)
    out["budget_cum_annual"] = np.asarray(model.get_budget_annual_cumulative_gw_storage_change(
        1, begin_date=begin, end_date=end), dtype=float)
    return out


@pytest.fixture(scope="module")
def zyear(year):
    return year.run_api(zbudget_year, inquiry=True)


def _by_name(cols, values):
    """{flow name without the (+)/(-) mark: values}."""
    return {re.sub(r" \([+\-=]\)$", "", str(c)): v for c, v in zip(cols, values)}


def test_zbudget_annual_flows_are_the_water_year_sums(zyear):
    """WY1991's annual zone budget flows of zone 1 are the sums of its daily
    flows from 10/1/1990 to 9/30/1991: each flow's inflow less its outflow
    (the daily series has the two as separate columns); the original call and
    its _1 version agree."""
    years = list(zyear["annual_years"])
    assert 1991 in years, years
    row = years.index(1991)
    annual = _by_name(zyear["annual_cols"], zyear["annual"][row])
    series = _by_name(zyear["series_cols"], zyear["series"].T)
    net = {c: series[c + "_Inflow"][:365].sum() - series[c + "_Outflow"][:365].sum()
           for c in annual if c + "_Inflow" in series and c + "_Outflow" in series}
    assert len(net) >= 8, (list(annual), list(series))
    scale = max(abs(v) for v in net.values())
    for c, v in net.items():
        np.testing.assert_allclose(annual[c], v, rtol=1e-9, atol=1e-12 * scale, err_msg=c)
    np.testing.assert_array_equal(zyear["annual_1_cols"], zyear["annual_cols"])
    np.testing.assert_array_equal(zyear["annual_1_years"], zyear["annual_years"])
    np.testing.assert_array_equal(zyear["annual_1"], zyear["annual"])


def test_zbudget_annual_storage_change_is_subregion_budget(zyear):
    """The annual cumulative storage change of zone 1 (= subregion 1) is zero at
    the end of WY1990 and then the year-end value of the daily cumulative
    series, equal to the subregional groundwater budget's; the original call
    and its _1 version agree."""
    ann = np.ravel(zyear["cum_annual"])
    assert len(ann) == 2 and ann[0] == 0, ann
    np.testing.assert_allclose(ann[1], np.ravel(zyear["cum_series"])[-1], rtol=1e-9)
    np.testing.assert_allclose(ann, np.ravel(zyear["budget_cum_annual"]), rtol=1e-6)
    np.testing.assert_array_equal(np.ravel(zyear["cum_annual_1"]), ann)


# ----------------------------------------------------------------------
# zone list of the Z-Budget library
# ----------------------------------------------------------------------
def test_generate_zone_list_gives_the_zones_defined(year):
    """Zones given as arrays (IW_ZBudget_GenerateZoneList): the zone list, the
    names and the values of each zone are those of the same zones read from a
    zone definition file (ZoneDef_SRs.dat: one zone per subregion)."""
    import pywfm
    zdef = year.dir / "ZBudget" / "ZoneDef_SRs.dat"
    if not zdef.exists():
        pytest.skip("the SampleModel has no ZBudget/ZoneDef_SRs.dat")
    elems, _, subregion = year.elements()
    zb = pywfm.IWFMZBudget(str(year.dir / "Results" / "GW_ZBud.hdf"))
    try:
        zb.generate_zone_list_from_file(str(zdef))
        from_file = {z: zb.get_values_for_a_zone(z) for z in (1, 2)}
        names = ["North half", "South half"]
        zb._generate_zone_list(zb.get_zone_extent_id_horizontal(), list(elems), [1] * len(elems),
                               list(subregion), names)
        assert zb.get_n_zones() == 2
        assert [int(z) for z in zb.get_zone_list()] == [1, 2]
        assert [str(n).strip() for n in zb.get_zone_names()] == names
        for z in (1, 2):
            v = zb.get_values_for_a_zone(z)
            assert list(v.columns) == list(from_file[z].columns)
            np.testing.assert_array_equal(v.iloc[:, 1:].to_numpy(dtype=float),
                                          from_file[z].iloc[:, 1:].to_numpy(dtype=float))
        assert not np.array_equal(from_file[1].iloc[:, 1:].to_numpy(dtype=float),
                                  from_file[2].iloc[:, 1:].to_numpy(dtype=float))
    finally:
        zb.close_zbudget_file()
