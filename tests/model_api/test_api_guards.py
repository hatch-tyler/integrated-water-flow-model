"""Library calls whose output arrays are too small for the result, the older
forms of the annual budget calls, and a few option arguments, on the
SampleModel loaded for simulation and run for a water year.

An export that copies a result into the caller's arrays must check that it
fits (writing past them corrupts the caller's memory): with arrays one entry
long, each returns iStat -1 and says what doesn't fit. The older annual
budget calls (IW_Model_GetBudget_AnnualFlows, ..._AnnualCumGWStorChange,
IW_Model_GetZBudget_AnnualFlows) give water years and must give what the
current ones (_1, with the calendar-year flag 0) give. A zero-length budget
list returns at once; heads all at once with a factor are the heads times
the factor; a stream node is upstream of the node it flows into. Simulating
for an interval that is not a time interval (7DAY) or is shorter than the
time step (1HOUR) is refused.
"""
import numpy as np
import pytest


def api_guards(model):
    """Runs in the model's process (SampleModel.run_api)."""
    import ctypes
    from ctypes import byref, c_double, c_int

    model.simulate_all()
    m = model
    out = {}

    def call(key, name, *args):
        stat = c_int(-12345)
        m._call(name, *args, byref(stat))
        out[key + "|stat"] = np.array(stat.value)
        if stat.value != 0:
            out[key + "|msg"] = np.array(" ".join(m.get_last_message().split()))
        return stat.value

    def s(text):
        b = ctypes.create_string_buffer(text.encode(), len(text))
        return b

    begin, end = s("10/01/1990_24:00"), s("09/30/1991_24:00")
    ld = c_int(16)
    gw = int(m.get_budget_type_ids()["gw"])
    zgw = int(m.get_zbudget_type_ids()["gw"])
    n1 = c_int(1)
    f1 = (c_double * 1)()
    i1 = (c_int * 1)()
    names = ctypes.create_string_buffer(4000)
    big = 60

    # --- budgets -----------------------------------------------------------
    call("bud_monthly", "IW_Model_GetBudget_MonthlyAverageFlows", byref(c_int(gw)), byref(c_int(1)),
         byref(c_int(0)), byref(c_int(1)), byref(ld), begin, end, byref(c_double(1.0)), byref(n1),
         f1, (c_double * 1)(), byref(c_int(0)), byref(c_int(4000)), names, i1)
    for key, name in (("bud_annual_old", "IW_Model_GetBudget_AnnualFlows"),
                      ("bud_annual_1", "IW_Model_GetBudget_AnnualFlows_1")):
        for size in (1, big):
            flows = (c_double * (size * 5))()
            years = (c_int * 5)()
            nf, nt = c_int(0), c_int(0)
            extra = [] if name.endswith("Flows") else [byref(c_int(0))]
            st = call(f"{key}|{size}", name, byref(c_int(gw)), byref(c_int(1)), byref(c_int(0)),
                      byref(c_int(1)), byref(ld), begin, end, *extra, byref(c_double(1.0)),
                      byref(c_int(size)), byref(c_int(5)), flows, byref(nf), byref(nt),
                      byref(c_int(4000)), names, (c_int * size)(), years)
            if st == 0:
                out[f"{key}|{size}|flows"] = np.array(flows[:]).reshape(5, size)[:nt.value, :nf.value]
                out[f"{key}|{size}|years"] = np.array(years[:nt.value])
    for key, name in (("cumgw_old", "IW_Model_GetBudget_AnnualCumGWStorChange"),
                      ("cumgw_1", "IW_Model_GetBudget_AnnualCumGWStorChange_1")):
        vals, years, nt = (c_double * 5)(), (c_int * 5)(), c_int(0)
        extra = [] if name.endswith("Change") else [byref(c_int(0))]
        if call(key, name, byref(c_int(1)), byref(ld), begin, end, *extra, byref(c_double(1.0)), byref(c_int(5)),
                vals, years, byref(nt)) == 0:
            out[key] = np.array(vals[:nt.value])
            out[key + "|years"] = np.array(years[:nt.value])
    # a budget list of no entries returns at once
    call("bud_list0", "IW_Model_GetBudget_List", byref(c_int(0)), i1, byref(c_int(10)),
         ctypes.create_string_buffer(10), i1, i1)
    call("zbud_list0", "IW_Model_GetZBudget_List", byref(c_int(0)), i1, byref(c_int(10)),
         ctypes.create_string_buffer(10), i1)

    # --- zone budgets: zones = subregions ------------------------------------
    elems = np.asarray(m.get_element_ids())
    zones = np.asarray(m.get_subregions_by_element())
    ext, nz, el, la, zo = m._zone_arrays("horizontal", elems, np.ones_like(elems), zones)
    zargs = (byref(c_int(zgw)), byref(c_int(1)))
    call("zbud_titles", "IW_Model_GetZBudget_ColumnTitles", *zargs, byref(ext), byref(nz), el, la, zo,
         byref(c_int(3)), s("AC"), s("AF"), byref(n1), i1, byref(c_int(4000)), names)
    call("zbud_monthly", "IW_Model_GetZBudget_MonthlyAverageFlows", *zargs, byref(c_int(0)), byref(ext),
         byref(nz), el, la, zo, byref(ld), begin, end, byref(c_double(1.0)), byref(n1), f1, (c_double * 1)(),
         byref(c_int(0)), byref(c_int(4000)), names, i1)
    for key, name in (("zbud_annual_old", "IW_Model_GetZBudget_AnnualFlows"),
                      ("zbud_annual_1", "IW_Model_GetZBudget_AnnualFlows_1")):
        for size in (1, big):
            flows, years, nf, nt = (c_double * (size * 5))(), (c_int * 5)(), c_int(0), c_int(0)
            extra = [] if name.endswith("Flows") else [byref(c_int(0))]
            if call(f"{key}|{size}", name, *zargs, byref(c_int(0)), byref(ext), byref(nz), el, la, zo, byref(ld),
                    begin, end, *extra, byref(c_double(1.0)), byref(c_int(size)), byref(c_int(5)), flows,
                    byref(nf), byref(nt), byref(c_int(4000)), names, (c_int * size)(), years) == 0:
                out[f"{key}|{size}|flows"] = np.array(flows[:]).reshape(5, size)[:nt.value, :nf.value]
                out[f"{key}|{size}|years"] = np.array(years[:nt.value])

    # --- pumping, diversion data ----------------------------------
    elempump = m.get_supply_type_id_elempump()
    call("pumping_size", "IW_Model_GetPumpingActual", byref(c_int(elempump)), byref(c_int(1)), (c_double * 1)())
    call("divdata_size", "IW_Model_GetStrmDiversionDataValues", byref(c_int(1)), (c_double * 1)())

    # --- heads with a factor, upstream nodes ---------------------------------
    nn, nl = m.get_n_nodes(), m.get_n_layers()
    for key, fact in (("heads1", 1.0), ("heads2", 2.0)):
        h = (c_double * (nn * nl))()
        call(key, "IW_Model_GetGWHeads_All", byref(c_int(nn)), byref(c_int(nl)), byref(c_int(0)),
             byref(c_double(fact)), h)
        out[key] = np.array(h[:])
    reach = int(np.asarray(m.get_stream_reach_ids())[0])
    snodes = np.asarray(m.get_stream_reach_stream_nodes(reach))
    for key, (a, b) in (("upstream", (snodes[0], snodes[1])), ("downstream", (snodes[1], snodes[0]))):
        flag = c_int(-1)
        call(key, "IW_Model_IsStrmUpstreamNode", byref(c_int(int(a))), byref(c_int(int(b))), byref(flag))
        out[key] = np.array(flag.value)
    # intervals to simulate that are not time steps of the run
    for key, iv in (("interval_unknown", "7DAY"), ("interval_below_time_step", "1HOUR")):
        call(key, "IW_Model_SimulateForAnInterval", byref(c_int(len(iv))), s(iv))
    return out


@pytest.fixture(scope="module")
def r(scenarios):
    m = scenarios.model("api_guards")
    m.set_end("09/30/1991_24:00")
    return m.run_api(api_guards, timeout=1200)


@pytest.mark.parametrize("key,phrase", [
    ("bud_monthly", "Monthly average flows do not fit in the arrays provided!"),
    ("bud_annual_old|1", "Annual flows do not fit in the arrays provided or do not match the output years!"),
    ("bud_annual_1|1", "Annual flows do not fit in the arrays provided or do not match the output years!"),
    ("zbud_titles", "Z-Budget column titles do not fit in the arrays provided!"),
    ("zbud_monthly", "Monthly average flows do not fit in the arrays provided!"),
    ("zbud_annual_old|1", "Annual flows do not fit in the arrays provided or do not match the output years!"),
    ("zbud_annual_1|1", "Annual flows do not fit in the arrays provided or do not match the output years!"),
    ("pumping_size", "Number of pumps does not match the model!"),
    ("divdata_size", "Number of columns does not match the diversion data file!"),
    ("interval_unknown", "Time interval to simulate multiple timesteps is not a recognized time step"),
    ("interval_below_time_step", "Time interval to simulate multiple timesteps must be greater than or equal "
                                 "to the model simulation timestep!"),
])
def test_call_is_refused(r, key, phrase):
    """Results that do not fit the arrays given, and intervals to simulate that
    are not usable, are refused with iStat -1 and a message."""
    assert int(r[key + "|stat"]) == -1, key
    assert phrase in str(r[key + "|msg"]), (key, str(r.get(key + "|msg")))


def test_older_annual_calls_give_the_water_years(r):
    """The older annual calls give what the current ones give for water years:
    the year 1991 for a run from 10/1990 to 9/1991."""
    for a, b in (("bud_annual_old|60", "bud_annual_1|60"), ("zbud_annual_old|60", "zbud_annual_1|60")):
        assert int(r[a + "|stat"]) == 0 and int(r[b + "|stat"]) == 0, (a, b)
        np.testing.assert_array_equal(r[a + "|years"], [1991])
        np.testing.assert_array_equal(r[a + "|years"], r[b + "|years"])
        np.testing.assert_array_equal(r[a + "|flows"], r[b + "|flows"])
        assert r[a + "|flows"].shape[1] > 10 and np.any(r[a + "|flows"] != 0)
    assert int(r["cumgw_old|stat"]) == 0
    np.testing.assert_array_equal(r["cumgw_old"], r["cumgw_1"])
    np.testing.assert_array_equal(r["cumgw_old|years"], r["cumgw_1|years"])


def test_empty_lists_and_options(r):
    """A list of zero budgets or zone budgets returns at once; heads with a
    factor of 2 are twice the heads; the first node of a reach is upstream of
    the second and not the other way round."""
    assert int(r["bud_list0|stat"]) == 0 and int(r["zbud_list0|stat"]) == 0
    assert int(r["heads1|stat"]) == 0 and np.all(r["heads1"] != 0)
    np.testing.assert_array_equal(r["heads2"], 2.0 * r["heads1"])
    assert int(r["upstream"]) == 1 and int(r["downstream"]) == 0
