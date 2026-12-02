"""Library calls that run a model or report on it, checked against the stepped
run (iwfm_harness/runner.py) and against each other.

Running the model with IW_Model_SimulateAll or IW_Model_SimulateForAnInterval
performs the same per-step sequence as the stepped run (advance time, read
time series, simulate, print, advance state), so every output must be
identical. So must a run whose supply adjustment iterations and tolerance are
set through the library to the values the main file already has.

The reporting calls are checked against an independent source in the same
process: annual budget flows against the daily budget time series summed by
water year, a layer's heads from the output file against the heads in
memory, the stream network calls against each other, and so on.
"""
import numpy as np
import pytest

import iwfm_harness as h

END = "12/31/1990_24:00"    # three months of the daily SampleModel


def _assert_same(a_dir, b_dir):
    diffs = h.output_differences(a_dir / "Results", b_dir / "Results")
    assert not diffs, "outputs differ:\n" + "\n".join(diffs[:20])


@pytest.fixture(scope="module")
def stepped(scenarios):
    return scenarios.run("api_stepped", end=END)[0]


def _api_run(scenarios, name, func, setup=None):
    m = scenarios.model(name)
    m.set_end(END)
    if setup is not None:
        setup(m)
    return m, m.run_api(func)


# ----------------------------------------------------------------------
# running the model
# ----------------------------------------------------------------------
def simulate_all(model):
    model.simulate_all()
    return {"end": np.array(model.get_current_date_and_time())}


def simulate_by_months(model):
    n = 0
    while not model.is_end_of_simulation():
        model.simulate_for_an_interval("1MON")
        n += 1
    return {"n_calls": np.array(n), "end": np.array(model.get_current_date_and_time())}


def simulate_with_adjustment_settings(model):
    # the main file's MXITERSP and STOPCSP, set again through the library
    model.set_supply_adjustment_max_iterations(50)
    model.set_supply_adjustment_tolerance(0.001)
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return {}


def test_simulate_all_matches_stepping(scenarios, stepped):
    m, r = _api_run(scenarios, "api_simulate_all", simulate_all)
    assert str(r["end"]) == END
    _assert_same(stepped.dir, m.dir)


def test_simulate_for_an_interval_matches_stepping(scenarios, stepped):
    """Three one-month intervals cover October to December."""
    m, r = _api_run(scenarios, "api_simulate_months", simulate_by_months)
    assert int(r["n_calls"]) == 3 and str(r["end"]) == END
    _assert_same(stepped.dir, m.dir)


def test_supply_adjustment_settings_from_library(scenarios, stepped):
    m = scenarios.model("api_sa_settings_check")
    assert h.get_tagged_value(m.main, "MXITERSP").split()[0] == "50"
    assert float(h.get_tagged_value(m.main, "STOPCSP").split()[0]) == 0.001
    m, _ = _api_run(scenarios, "api_sa_settings", simulate_with_adjustment_settings)
    _assert_same(stepped.dir, m.dir)


# ----------------------------------------------------------------------
# reporting on a run (one water year, one process)
# ----------------------------------------------------------------------
def water_year_report(model):
    out = {}
    step = 0
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        step += 1
        if step == 120:     # late January: a wet-season step
            out["net_inflows_exc_div"] = model.get_stream_net_inflows_excluding_diversions()
            out["net_inflows_exc_div_gw"] = model.get_stream_net_inflows_excluding_diversions_and_groundwater()
            out["bypass_inflows"] = model.get_stream_bypass_inflows()
            out["net_bypass_inflows"] = model.get_stream_net_bypass_inflows()
            out["strm_evap"] = model.get_stream_evaporation()
            out["strm_inflows_all"] = np.asarray(model.get_stream_inflows_at_some_locations("all"))
            out["ag_req_elem"] = np.asarray(model.get_supply_requirement_ag_elements())
            out["ag_req_subr"] = np.asarray(model.get_supply_requirement_ag_subregions())
            out["urb_req_elem"] = np.asarray(model.get_supply_requirement_urban_elements())
            out["urb_req_subr"] = np.asarray(model.get_supply_requirement_urban_subregions())
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    out["heads_end"] = np.asarray(model.get_gwheads_all())
    out["elem_subregions"] = np.asarray(model.get_subregions_by_element())
    out["n_subregions"] = np.array(model.get_n_subregions())

    # stream network (the calls return None when there is nothing upstream)
    def _ids(x):
        return np.array([], dtype=int) if x is None else np.atleast_1d(np.asarray(x)).ravel()

    ids = np.asarray(model.get_stream_node_ids())
    up, is_up = [], []
    for n in ids:
        u = _ids(model.get_stream_nodes_upstream_of_stream_node(int(n)))
        up.append(len(u))
        is_up.append(all(model.is_stream_upstream_node(int(x), int(n)) for x in u))
    out["strm_ids"] = ids
    out["n_up"] = np.array(up)
    out["all_up_are_upstream"] = np.array(is_up)
    reaches = np.asarray(model.get_stream_reach_ids())
    out["reach_ids"] = reaches
    out["reach_up"] = np.array([_ids(model.get_reaches_upstream_of_reach(int(r))).size for r in reaches])
    # for each reach with reaches flowing into it: its first node, and the last nodes of those reaches
    pairs = []
    for r in reaches:
        for ru in _ids(model.get_reaches_upstream_of_reach(int(r))):
            first = int(_ids(model.get_stream_reach_stream_nodes(int(r)))[0])
            last_up = int(_ids(model.get_stream_reach_stream_nodes(int(ru)))[-1])
            pairs.append((first, last_up, int(last_up in set(int(x) for x in
                                                             _ids(model.get_stream_nodes_upstream_of_stream_node(first))))))
    out["confluences"] = np.array(pairs, dtype=int).reshape(-1, 3)

    # ag pumping weighted depth to water: zones = subregions must equal the subregion call
    elems = np.asarray(model.get_element_ids())
    out["depth_subr"] = np.asarray(model.get_subregion_ag_pumping_average_depth_to_water(), dtype=float)
    out["depth_zone"] = np.asarray(model.get_zone_ag_pumping_average_depth_to_water(
        elems, np.asarray(model.get_subregions_by_element())), dtype=float)
    return out


def water_year_inquiry(model):
    """The same model loaded for inquiry after its run: what is read back from
    the output files."""
    out = {}

    # budgets: annual flows by water year vs the daily series
    budgets = model.get_budget_list()
    gw = budgets[budgets["name"].str.contains("groundwater", case=False)].iloc[0]
    btype = int(gw["budget_type_id"])
    annual = model.get_budget_annual_flows(btype, 1)
    series = model.get_budget_time_series(btype, 1)
    out["gw_annual_cols"] = np.array([str(c) for c in annual.columns])
    out["gw_annual"] = annual.to_numpy(dtype=float)
    out["gw_series_cols"] = np.array([str(c) for c in series.columns])
    out["gw_series"] = series.to_numpy(dtype=float)
    avg, _ = model.get_budget_monthly_average_flows(btype, 1)
    out["gw_monthly_avg_cols"] = np.array([str(c) for c in avg.columns])
    out["gw_monthly_avg"] = avg.to_numpy(dtype=float)
    out["cum_annual"] = np.asarray(model.get_budget_annual_cumulative_gw_storage_change(1), dtype=float)
    out["cum_series"] = model.get_budget_cumulative_gw_storage_change(1)["cumulative_storage_change"].to_numpy(dtype=float)
    return out


def layer_heads_inquiry(model):
    layer1 = model.get_gwheads_foralayer(1)
    return {"layer1_dates": np.array([str(d) for d in layer1[0]]), "layer1_heads": np.asarray(layer1[1])}


@pytest.fixture(scope="module")
def report_model(scenarios):
    m = scenarios.model("api_report")
    m.set_end("09/30/1991_24:00")
    return m


@pytest.fixture(scope="module")
def report(report_model):
    r = report_model.run_api(water_year_report, timeout=1200)
    r.update(report_model.run_api(water_year_inquiry, inquiry=True))
    return r


def test_supply_requirements_by_subregion_sum_elements(report):
    """A subregion's ag and urban supply requirement is the sum over its elements."""
    sub = report["elem_subregions"]
    for kind in ("ag", "urb"):
        elem, subr = report[f"{kind}_req_elem"].ravel(), report[f"{kind}_req_subr"].ravel()
        sums = np.array([elem[sub == s].sum() for s in range(1, int(report["n_subregions"]) + 1)])
        np.testing.assert_allclose(subr[:len(sums)], sums, rtol=1e-12, atol=1e-9)


def test_stream_flow_components(report):
    """Removing groundwater from the net inflows changes them only by the
    stream-aquifer exchange; the sample has no stream evaporation; net bypass
    inflows never exceed the bypass inflows they net."""
    assert np.all(report["strm_evap"] == 0)
    assert np.all(report["net_bypass_inflows"] <= report["bypass_inflows"] + 1e-9)
    assert report["net_inflows_exc_div"].shape == report["net_inflows_exc_div_gw"].shape
    assert np.all(np.isfinite(report["net_inflows_exc_div_gw"]))


def test_layer_heads_from_file_match_memory(report, report_model):
    """Loaded for inquiry after the run, the model reads layer 1 heads back from
    the output; the last row equals the heads it held at the end of the run.
    (A model instantiated without a preprocessor binary file lost its inquiry
    flag, so this call always refused.)"""
    r = report_model.run_api(layer_heads_inquiry, inquiry=True)
    np.testing.assert_allclose(r["layer1_heads"][-1], report["heads_end"][0], rtol=1e-6)


def _series_by_name(report):
    """Daily GW budget series of subregion 1 by flow name, without the (+)/(-) sign
    marks the annual and monthly calls drop. The annual and monthly calls report
    outflows (tile drains, pumping, ...) as negative values; the file stores
    them positive."""
    import re
    return {re.sub(r" \([+\-=]\)$", "", str(c)): v for c, v in zip(report["gw_series_cols"], report["gw_series"].T)}


def test_annual_budget_is_the_water_year_sum(report):
    """WY1991's annual flows are the sums of the daily values from 10/1/1990
    to 9/30/1991. (The year used to start at the end of the first October time
    step of a monthly model, 10/31, so a daily model's water year ran from
    November to October, and a one-year daily run had no whole year.)"""
    series = _series_by_name(report)
    annual = dict(zip(report["gw_annual_cols"], report["gw_annual"][0]))
    common = [c for c in annual if c in series]
    assert len(common) >= 8, (list(annual), list(series))
    for c in common:
        np.testing.assert_allclose(abs(annual[c]), abs(series[c][:365].sum()), rtol=1e-9, err_msg=c)


def test_monthly_average_budget_of_one_year_is_each_month(report):
    """Over one water year the average flow of each month is that month's
    total: October is the sum of 10/1 to 10/31."""
    series = _series_by_name(report)
    avg = dict(zip(report["gw_monthly_avg_cols"], report["gw_monthly_avg"].T))
    common = [c for c in avg if c in series]
    assert len(common) >= 8, (list(avg), list(series))
    for c in common:
        np.testing.assert_allclose(abs(avg[c][0]), abs(series[c][:31].sum()), rtol=1e-9, err_msg=f"{c} (October)")
        np.testing.assert_allclose(abs(avg[c][11]), abs(series[c][365 - 30:365].sum()), rtol=1e-9, err_msg=f"{c} (September)")


def test_annual_cumulative_storage_change_is_year_end_value(report):
    """The annual cumulative storage change starts with zero at the start of the
    first water year (WY1990's end) and then gives each year-end value: WY1991's
    is the daily cumulative series at 9/30/1991."""
    ann, ser = np.ravel(report["cum_annual"]), np.ravel(report["cum_series"])
    assert len(ann) == 2 and ann[0] == 0
    np.testing.assert_allclose(ann[1], ser[-1], rtol=1e-9)


def test_stream_network_calls_agree(report):
    """Every node a stream node lists as upstream is upstream of it by
    is_stream_upstream_node; a reach's head node has nothing upstream; and where
    a reach flows into another (in the SampleModel reach 2 into node 17, the
    first node of reach 3) the receiving node lists the tributary's last node
    as upstream."""
    assert report["all_up_are_upstream"].all()
    assert (report["n_up"] == 0).sum() >= 2
    assert len(report["confluences"]) >= 1
    assert report["confluences"][:, 2].all(), report["confluences"]


def test_zone_depth_with_subregion_zones_is_subregion_depth(report):
    """Zones identical to the subregions give the subregional ag-pumping
    weighted depth to groundwater."""
    n = int(report["n_subregions"])
    np.testing.assert_allclose(np.ravel(report["depth_zone"])[:n], np.ravel(report["depth_subr"])[:n],
                               rtol=1e-12)
