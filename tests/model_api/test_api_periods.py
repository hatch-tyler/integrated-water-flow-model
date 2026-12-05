"""Budget periods the library calls are given, and calls it must refuse, on
the SampleModel run from 10/1990 to 12/1991 (Package_Model.f90 GetWholeYears
and the budget, zone budget, hydrograph and pumping calls;
Class_Model_ForInquiry.f90).

Annual and monthly average values are computed over whole years within the
period asked for (GetWholeYears): a period beginning before the run begins
at the run's beginning; one beginning after the first time step of October
(or January) starts with the next year; one ending before September (or
December) ends with the year before. So 01/01/1990 to 09/30/1991 is water
year 1991, as 10/01/1990 to 09/30/1991 is; 10/02/1990 or later, or to
06/30/1991, has no whole water year, which the monthly, annual and annual
storage change calls (budget and zone budget) refuse with a message; and
1991 is a whole calendar year of this run, whose annual flows are the sums
of the year's daily values and whose zone storage change (zones =
subregions) is the subregion's.

Calls that must be refused (iStat -1 and a message), on the model loaded
for simulation (after its run), for inquiry from the inputs and for
inquiry from the inquiry data file: a budget or hydrograph type the model
does not have (before, the model loaded from the inputs left iStat and the
results undefined), heads of a layer over time from a model loaded for
simulation, a pumping type that is neither wells nor element pumps, heads
pumping is split with into an array of the wrong shape, and stream inflows
of the time step from the model loaded from the data file. Stream node 0 is
upstream of no node; the heads of the previous time step are at most a
day's change from the current ones; supply adjustment can be turned on for diversions or
pumping alone; a model loaded for inquiry computes no future demands (and
says nothing). The older annual budget call (water years) gives the small
watershed budget's groundwater part as the current one does.
"""
import numpy as np
import pytest

NOT_IN_OUTPUT = {"budget": "Specified budget is not part of the model output",
                 "hydrograph": "Requested hydrograph data is not part of the model output!",
                 "zbudget": "Specified zone budget"}


def api_calls(model):
    """Runs in the model's process (SampleModel.run_api), for each way of
    loading the model: a model loaded for simulation is run first. The calls
    with a budget, zone budget or hydrograph type the model doesn't have and
    the other refusals ({key|stat, key|msg}); then, for inquiry, future
    demands, and for simulation, the whole-year periods and the rest."""
    import ctypes
    from ctypes import byref, c_double, c_int

    BAD_TYPE = 99
    m = model
    out = {}
    if not m.is_for_inquiry:
        m.simulate_all()

    def s(text):
        return ctypes.create_string_buffer(text.encode(), len(text))

    def call(key, name, *args):
        stat = c_int(-12345)
        m._call(name, *args, byref(stat))
        out[key + "|stat"] = np.array(stat.value)
        out[key + "|msg"] = np.array(" ".join(m.get_last_message().split()) if stat.value else "")
        return stat.value

    begin, end, ld = s("10/01/1990_24:00"), s("09/30/1991_24:00"), c_int(16)
    n = 400
    flows, sd, names, locs, years = (c_double * (n * 12))(), (c_double * (n * 12))(), \
        ctypes.create_string_buffer(20000), (c_int * n)(), (c_int * 12)()
    nf, nt = c_int(0), c_int(0)
    one = c_int(1)
    cols = (c_int * 1)(1)
    dates, values, dtypes = (c_double * 1000)(), (c_double * 1000)(), (c_int * 1)()
    bt, loc = byref(c_int(BAD_TYPE)), byref(c_int(1))

    # --- a budget type the model doesn't have -------------------------------
    call("bud_ncols", "IW_Model_GetBudget_NColumns", bt, loc, byref(nf))
    call("bud_titles", "IW_Model_GetBudget_ColumnTitles", bt, loc, byref(c_int(2)), s("FT"), s("AC"), s("AF"),
         byref(c_int(n)), locs, byref(c_int(20000)), names)
    call("bud_monthly", "IW_Model_GetBudget_MonthlyAverageFlows", bt, loc, byref(c_int(0)), byref(one), byref(ld),
         begin, end, byref(c_double(1.0)), byref(c_int(n)), flows, sd, byref(nf), byref(c_int(20000)), names, locs)
    call("bud_annual", "IW_Model_GetBudget_AnnualFlows_1", bt, loc, byref(c_int(0)), byref(one), byref(ld),
         begin, end, byref(c_int(0)), byref(c_double(1.0)), byref(c_int(n)), byref(c_int(12)), flows, byref(nf),
         byref(nt), byref(c_int(20000)), names, locs, years)
    call("bud_ts", "IW_Model_GetBudget_TSData", bt, loc, byref(one), cols, byref(ld), begin, end,
         byref(c_int(4)), s("1MON"), byref(c_double(1.0)), byref(c_double(1.0)), byref(c_double(1.0)), dates,
         byref(c_int(1000)), values, dtypes, byref(nt))

    # --- a zone budget type the model doesn't have (zones = subregions) ------
    elems = np.asarray(m.get_element_ids())
    zones = np.asarray(m.get_subregions_by_element())
    ext, nz, el, la, zo = m._zone_arrays("horizontal", elems, np.ones_like(elems), zones)
    zargs = (bt, byref(c_int(1)))
    zdef = (byref(ext), byref(nz), el, la, zo)
    call("zbud_ncols", "IW_Model_GetZBudget_NColumns", *zargs, *zdef, byref(nf))
    call("zbud_titles", "IW_Model_GetZBudget_ColumnTitles", *zargs, *zdef, byref(c_int(2)), s("AC"), s("AF"),
         byref(c_int(n)), locs, byref(c_int(20000)), names)
    call("zbud_monthly", "IW_Model_GetZBudget_MonthlyAverageFlows", *zargs, byref(c_int(0)), *zdef, byref(ld),
         begin, end, byref(c_double(1.0)), byref(c_int(n)), flows, sd, byref(nf), byref(c_int(20000)), names, locs)
    call("zbud_annual", "IW_Model_GetZBudget_AnnualFlows_1", *zargs, byref(c_int(0)), *zdef, byref(ld), begin,
         end, byref(c_int(0)), byref(c_double(1.0)), byref(c_int(n)), byref(c_int(12)), flows, byref(nf),
         byref(nt), byref(c_int(20000)), names, locs, years)
    call("zbud_ts", "IW_Model_GetZBudget_TSData", *zargs, byref(one), cols, *zdef, byref(ld), begin, end,
         byref(c_int(4)), s("1MON"), byref(c_double(1.0)), byref(c_double(1.0)), dates, byref(c_int(1000)),
         values, dtypes, byref(nt))

    # --- a hydrograph type the model doesn't have ----------------------------
    call("hyd", "IW_Model_GetHydrograph", bt, byref(c_int(1)), byref(c_int(1)), byref(ld), begin, end,
         byref(c_int(4)), s("1DAY"), byref(c_double(1.0)), byref(c_double(1.0)), byref(c_int(1000)), dates,
         values, byref(c_int(0)), byref(nt))

    # --- pumping of a type that is neither wells nor element pumps, heads pumping
    #     is split with into an array of the wrong shape ------------------------
    call("pumping_type", "IW_Model_GetPumpingActual", bt, byref(c_int(1)), (c_double * 1)())
    nn, nl = m.get_n_nodes(), m.get_n_layers()
    call("pumpdist_shape", "IW_Model_GetPumpingDistributionHeads", byref(c_int(nn)), byref(c_int(nl + 1)),
         byref(c_int(0)), (c_double * (nn * (nl + 1)))())

    # --- stream node 0 is upstream of nothing --------------------------------
    flag = c_int(-1)
    call("upstream0", "IW_Model_IsStrmUpstreamNode", byref(c_int(0)), byref(c_int(1)), byref(flag))
    out["upstream0"] = np.array(flag.value)

    # --- stream inflows of the time step --------------------------------------
    ns = m.get_n_stream_nodes()
    for key, name in (("netinflows", "IW_Model_GetStrmNetInflows_ExcDivsInflows"),
                      ("netinflows_gw", "IW_Model_GetStrmNetInflows_ExcDivsInflowsGW")):
        vals = (c_double * ns)(*([7.0] * ns))
        call(key, name, byref(c_int(ns)), byref(c_double(1.0)), vals)
        out[key] = np.array(vals[:])
    # water supply adjustments: none without a WSA file
    vals = (c_double * ns)(*([7.0] * ns))
    call("wsas", "IW_Model_GetStrmWSAs", byref(c_int(ns)), byref(c_double(1.0)), vals)
    out["wsas"] = np.array(vals[:])

    # --- a model loaded for inquiry computes no future demands ----------------
    if m.is_for_inquiry:
        try:
            m.compute_future_water_demands("10/31/1990_24:00")
            out["future"] = np.array("")
        except Exception as e:                                       # noqa: BLE001
            out["future"] = np.array(str(e))
        return out

    def rec(key, f):
        try:
            v = f()
        except Exception as e:                                       # noqa: BLE001
            out["error|" + key] = np.array(" ".join(str(e).split()))
            return None
        if hasattr(v, "to_numpy"):
            if hasattr(v, "select_dtypes"):
                v = v.select_dtypes("number")
            if hasattr(v, "columns"):
                out[key + "|cols"] = np.array([str(c) for c in v.columns])
            out[key + "|index"] = np.array([str(i) for i in v.index])
            v = v.to_numpy()
        elif isinstance(v, tuple):
            out[key + "|cols"] = np.array([str(c) for c in v[0].columns])
            v = v[0].to_numpy()
        out[key] = np.asarray(v)
        return v

    bt, zt = m.get_budget_type_ids(), m.get_zbudget_type_ids()
    gw = int(bt["gw"])
    elems = np.asarray(m.get_element_ids())
    zones = np.asarray(m.get_subregions_by_element())
    zdef = ("horizontal", elems, np.ones_like(elems), zones)

    # whole years in a period
    wy = ("10/01/1990_24:00", "09/30/1991_24:00")
    rec("monthly|wy", lambda: m.get_budget_monthly_average_flows(gw, 1, begin_date=wy[0], end_date=wy[1]))
    rec("monthly|early", lambda: m.get_budget_monthly_average_flows(gw, 1, begin_date="01/01/1990_24:00",
                                                                     end_date=wy[1]))
    rec("monthly|late_start", lambda: m.get_budget_monthly_average_flows(gw, 1, begin_date="10/02/1990_24:00",
                                                                          end_date="12/31/1991_24:00"))
    short = ("10/01/1990_24:00", "06/30/1991_24:00")
    rec("monthly|short", lambda: m.get_budget_monthly_average_flows(gw, 1, begin_date=short[0],
                                                                     end_date=short[1]))
    rec("annual|short", lambda: m.get_budget_annual_flows(gw, 1, begin_date=short[0], end_date=short[1]))
    rec("cumgw|short", lambda: m.get_budget_annual_cumulative_gw_storage_change(1, begin_date=short[0],
                                                                                 end_date=short[1]))
    rec("zmonthly|short", lambda: m.get_zbudget_monthly_average_flows(int(zt["gw"]), 1, *zdef,
                                                                       begin_date=short[0], end_date=short[1]))
    rec("zannual|short", lambda: m.get_zbudget_annual_flows(int(zt["gw"]), 1, *zdef, begin_date=short[0],
                                                             end_date=short[1]))
    rec("zcumgw|short", lambda: m.get_zbudget_annual_cumulative_gw_storage_change(1, *zdef, begin_date=short[0],
                                                                                  end_date=short[1]))
    # calendar year 1991
    cy = ("01/01/1991_24:00", "12/31/1991_24:00")
    rec("annual|cy", lambda: m.get_budget_annual_flows(gw, 1, begin_date=cy[0], end_date=cy[1],
                                                        calendar_year=True))
    rec("ts|cy", lambda: m.get_budget_time_series(gw, 1, begin_date=cy[0], end_date=cy[1]))
    rec("cumgw|cy", lambda: m.get_budget_annual_cumulative_gw_storage_change(1, begin_date="10/01/1990_24:00",
                                                                              end_date=cy[1], calendar_year=True))
    rec("zannual|cy", lambda: m.get_zbudget_annual_flows(int(zt["gw"]), 1, *zdef, begin_date=cy[0],
                                                          end_date=cy[1], calendar_year=True))
    rec("zcumgw|cy", lambda: m.get_zbudget_annual_cumulative_gw_storage_change(
        1, *zdef, begin_date="10/01/1990_24:00", end_date=cy[1], calendar_year=True))

    # heads of a layer over time: only a model loaded for inquiry has them
    nn = m.get_n_nodes()
    hd, hdates, st = (c_double * (nn * 31))(), (c_double * 31)(), c_int(-9)
    m._call("IW_Model_GetGWHeads_ForALayer", byref(c_int(1)), s("10/01/1990_24:00"), s("10/31/1990_24:00"),
            byref(c_int(16)), byref(c_double(1.0)), byref(c_int(nn)), byref(c_int(31)), hdates, hd, byref(st))
    if st.value:
        out["error|heads_layer"] = np.array(" ".join(m.get_last_message().split()))

    # heads of this and the previous time step
    nn, nl = m.get_n_nodes(), m.get_n_layers()
    for key, prev in (("heads_now", 0), ("heads_prev", 1)):
        hd, st = (c_double * (nn * nl))(), c_int(-9)
        m._call("IW_Model_GetGWHeads_All", byref(c_int(nn)), byref(c_int(nl)), byref(c_int(prev)),
                byref(c_double(1.0)), hd, byref(st))
        out[key] = np.array(hd[:])
        out[key + "|stat"] = np.array(st.value)

    # supply adjustment for diversions alone, then pumping alone
    for key, flags in (("adjust_div", (1, 0)), ("adjust_pump", (0, 1))):
        st = c_int(-9)
        m._call("IW_Model_TurnSupplyAdjustOnOff", byref(c_int(flags[0])), byref(c_int(flags[1])), byref(st))
        out[key] = np.array(st.value)

    # the older annual call, small watershed budget, groundwater part
    sw = int(bt["smallwatershed"])
    rec("swshed|gw_1", lambda: m.get_budget_annual_flows(sw, 1, small_watershed_component="groundwater",
                                                          begin_date=wy[0], end_date=wy[1]))
    n = 200
    flows, years, nf, nt, st = (c_double * (n * 5))(), (c_int * 5)(), c_int(0), c_int(0), c_int(-9)
    names = ctypes.create_string_buffer(10000)
    b, e = (ctypes.create_string_buffer(t.encode(), 16) for t in wy)
    m._call("IW_Model_GetBudget_AnnualFlows", byref(c_int(sw)), byref(c_int(1)), byref(c_int(0)), byref(c_int(0)),
            byref(c_int(16)), b, e, byref(c_double(1.0)), byref(c_int(n)), byref(c_int(5)), flows, byref(nf),
            byref(nt), byref(c_int(10000)), names, (c_int * n)(), years, byref(st))
    out["swshed|gw_old|stat"] = np.array(st.value)
    out["swshed|gw_old"] = np.array(flows[:]).reshape(5, n)[:nt.value, :nf.value]
    out["swshed|gw_old|years"] = np.array(years[:nt.value])
    return out


@pytest.fixture(scope="module")
def runs(scenarios):
    m = scenarios.model("api_periods")
    m.set_end("12/31/1991_24:00")
    sim = m.run_api(api_calls, timeout=1800)
    from_inputs = m.run_api(api_calls, inquiry=True, timeout=1200)
    from_file = m.run_api(api_calls, inquiry=True, keep_inquiry_data=True, timeout=1200)
    return {"simulation": sim, "inquiry": from_inputs, "data_file": from_file, "model": m}


def _err(r, key):
    return str(r.get("error|" + key, ""))


def test_period_starting_before_the_run_is_the_run(runs):
    """Monthly averages from 01/01/1990 are those from the run's beginning."""
    r = runs["simulation"]
    assert not _err(r, "monthly|wy") and not _err(r, "monthly|early"), (_err(r, "monthly|wy"), _err(r, "monthly|early"))
    np.testing.assert_array_equal(r["monthly|early"], r["monthly|wy"])
    assert np.any(r["monthly|wy"] != 0)


@pytest.mark.parametrize("key,phrase", [
    ("monthly|late_start", "At least 1 year of simulation period must be selected to obtain monthly average Budget"),
    ("monthly|short", "At least 1 year of simulation period must be selected to obtain monthly average Budget"),
    ("annual|short", "At least 1 water year of simulation period must be selected to obtain annual budget flows"),
    ("cumgw|short", "At least 1 water year of simulation period must be selected to obtain annual cumulative"),
    ("zmonthly|short", "At least 1 year of simulation period must be selected to obtain monthly average ZBudget"),
    ("zannual|short", "At least 1 water year of simulation period must be selected to obtain annual ZBudget"),
    ("zcumgw|short", "At least 1 water year of simulation period must be selected to obtain annual cumulative"),
])
def test_period_without_a_whole_year_is_refused(runs, key, phrase):
    r = runs["simulation"]
    assert phrase in _err(r, key), (key, _err(r, key))


def test_calendar_year_flows_are_the_years_daily_flows(runs):
    """Annual flows of calendar year 1991 are the sums over 1991 of the daily
    flows (storages excluded); the zone budget with zones = subregions gives
    zone 1 the year as well."""
    r = runs["simulation"]
    for key in ("annual|cy", "ts|cy", "cumgw|cy", "zannual|cy", "zcumgw|cy"):
        assert not _err(r, key), (key, _err(r, key))
    assert list(r["annual|cy|index"]) == ["1991"]
    assert list(r["zannual|cy|index"]) == ["1991"]
    # the annual flows are named without the (+)/(-) of the budget columns
    ts_cols = {str(c)[:-4]: k for k, c in enumerate(r["ts|cy|cols"]) if str(c).endswith((" (+)", " (-)"))}
    checked = 0
    for j, c in enumerate(r["annual|cy|cols"]):
        if c in ts_cols and "Storage" not in c:
            daily = r["ts|cy"][:, ts_cols[c]].astype(float)
            assert daily.size == 365
            np.testing.assert_allclose(abs(r["annual|cy"][0, j]), abs(daily.sum()), rtol=1e-9, atol=1e-3, err_msg=c)
            checked += 1
    assert checked >= 8, checked
    # the storage change by year starts with zero at the end of the year before
    assert list(r["cumgw|cy|index"]) == ["1990", "1991"], list(r["cumgw|cy|index"])
    assert list(r["zcumgw|cy|index"]) == ["1990", "1991"], list(r["zcumgw|cy|index"])
    assert r["cumgw|cy"][0] == 0 and r["cumgw|cy"][1] != 0
    np.testing.assert_allclose(r["zcumgw|cy"], r["cumgw|cy"], rtol=1e-9)


@pytest.mark.parametrize("way", ["simulation", "inquiry", "data_file"])
@pytest.mark.parametrize("key,kind", [
    ("bud_ncols", "budget"), ("bud_titles", "budget"), ("bud_monthly", "budget"), ("bud_annual", "budget"),
    ("bud_ts", "budget"), ("zbud_ncols", "zbudget"), ("zbud_titles", "zbudget"), ("zbud_monthly", "zbudget"),
    ("zbud_annual", "zbudget"), ("zbud_ts", "zbudget"), ("hyd", "hydrograph"),
])
def test_type_not_in_the_model_is_refused(runs, way, key, kind):
    r = runs[way]
    assert int(r[key + "|stat"]) == -1, (way, key, str(r[key + "|msg"]))
    assert NOT_IN_OUTPUT[kind] in str(r[key + "|msg"]), (way, key, str(r[key + "|msg"]))


@pytest.mark.parametrize("way", ["simulation", "inquiry"])
def test_pumping_calls_with_bad_arguments_are_refused(runs, way):
    r = runs[way]
    if way == "simulation":
        assert "Pumping type must be a well or an element pump!" in str(r["pumping_type|msg"])
        assert "must have a row for each node and a column for each layer" in str(r["pumpdist_shape|msg"])
    assert int(r["pumping_type|stat"]) == -1 and int(r["pumpdist_shape|stat"]) == -1


def test_data_file_model_refuses_pumping_and_stream_inflows(runs):
    """The model from the inquiry data file has no pumping and no stream flows of
    the time step: it refuses them, and returns zero inflows."""
    r = runs["data_file"]
    assert int(r["pumping_type|stat"]) == -1 and "only available from a model instantiated for simulation" in \
        str(r["pumping_type|msg"])
    for key in ("netinflows", "netinflows_gw"):
        assert int(r[key + "|stat"]) == -1, key
        assert np.all(r[key] == 0), key


def test_heads_of_a_layer_need_a_model_loaded_for_inquiry(runs):
    r = runs["simulation"]
    assert "Model data can be queried only if the model is instantiated for inquiry!" in _err(r, "heads_layer")


@pytest.mark.parametrize("way", ["simulation", "inquiry", "data_file"])
def test_stream_node_0_is_upstream_of_nothing(runs, way):
    r = runs[way]
    assert int(r["upstream0|stat"]) == 0 and int(r["upstream0"]) == 0


def test_previous_heads_and_supply_adjustment_switches(runs):
    r = runs["simulation"]
    assert int(r["heads_now|stat"]) == 0 and int(r["heads_prev|stat"]) == 0
    assert np.all(np.isfinite(r["heads_prev"])) and np.all(r["heads_prev"] != 0)
    np.testing.assert_allclose(r["heads_prev"], r["heads_now"], atol=5.0)    # at most a day apart
    assert int(r["adjust_div"]) == 0 and int(r["adjust_pump"]) == 0


def test_older_annual_call_small_watershed_groundwater(runs):
    r = runs["simulation"]
    assert not _err(r, "swshed|gw_1"), _err(r, "swshed|gw_1")
    assert int(r["swshed|gw_old|stat"]) == 0
    np.testing.assert_array_equal(r["swshed|gw_old|years"], [1991])
    np.testing.assert_array_equal(r["swshed|gw_old"], r["swshed|gw_1"])


@pytest.mark.parametrize("way", ["simulation", "inquiry", "data_file"])
def test_no_water_supply_adjustments_without_a_wsa_file(runs, way):
    r = runs[way]
    assert int(r["wsas|stat"]) == 0, str(r["wsas|msg"])
    assert np.all(r["wsas"] == 0)


@pytest.mark.parametrize("way", ["inquiry", "data_file"])
def test_inquiry_model_computes_no_future_demands(runs, way):
    assert str(runs[way]["future"]) == ""


def test_damaged_inquiry_data_file_is_rebuilt(runs):
    """An inquiry data file cut short (here, to half its length) has lost the
    format version and marker that end it, as a file DWR's IWFM wrote has none:
    it is not used. The model is built from its input files, as the first time,
    and the data file is written again in full."""
    m = runs["model"]
    data_file = m.sim / "IW_ModelData_ForInquiry.bin"
    data = data_file.read_bytes()
    assert data[-8:] == b"IWFMFORK"
    data_file.write_bytes(data[:len(data) // 2])
    try:
        m.run_api(api_calls, inquiry=True, keep_inquiry_data=True, timeout=600)
        assert data_file.read_bytes() == data
    finally:
        data_file.write_bytes(data)
