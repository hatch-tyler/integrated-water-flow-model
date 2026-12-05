"""The stream component through the library, in every stream version.

Each version (v4.0 as given; v4.1, v4.2, v4.21 and v5.0 written by
iwfm_harness.stream) runs a water year (monthly time steps; v5.0 daily), and is then
loaded three ways (Package_AppStream.f90 and each version's getters):

- for simulation, stepped two months: stages and flows of the current state;
- for inquiry from its input files (every component built);
- for inquiry from the inquiry data file the previous load wrote
  (Model_ForInquiry: the stream component is read from the PreProcessor's
  description only, and budgets come from the budget files, whose stream
  version the reader finds in their titles).

The stream network, rating tables, bottom elevations, diversions, bypasses,
inflows, hydrographs and budgets each way must agree with each other and with
the input files; v5.0 has no rating tables. Loaded from the data file the model
refuses, with a message, what it does not hold: stream stages (it used to read
stream heads that are not there: an access violation), bypasses, hydrograph
coordinates, the diversion details budget and, in v5.0, bottom elevations; its
stream hydrograph IDs come from the data file (they were undefined).
"""
import shutil

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import stream

END = "09/30/1991_24:00"            # one water year (monthly averages need one)
MONTHLY = "Simulation_Monthly_MAIN.IN"
VERSIONS = {"4.0": None, "4.1": stream.convert_to_v41, "4.2": stream.convert_to_v42,
            "4.21": stream.convert_to_v421, "5.0": stream.convert_to_v50}


def stream_report(model):
    """What the library reports about the streams (runs in the model's process).
    Values under '<call>', errors as text under 'error|<call>'."""
    import ctypes
    import pandas as pd

    out = {}

    def rec(key, f):
        try:
            v = f()
        except Exception as e:      # recorded: the ways must fail alike
            out["error|" + key] = np.array(f"{type(e).__name__}: {e}")
            return None
        if isinstance(v, tuple):
            for i, x in enumerate(v):
                put(f"{key}#{i}", x)
        else:
            put(key, v)
        return v

    def put(key, v):
        if isinstance(v, pd.DataFrame):
            out[key + "|cols"] = np.array([str(c) for c in v.columns])
            out[key] = v.drop(columns=["Time"], errors="ignore").select_dtypes("number").to_numpy(float)
        elif isinstance(v, (list, np.ndarray)) and len(v) and isinstance(np.ravel(v)[0], str):
            out[key] = np.array([str(x).strip() for x in np.ravel(v)])
        else:
            a = np.asarray(v)
            out[key] = np.array([str(x) for x in np.ravel(a)]) if a.dtype == object else a

    if not model.is_for_inquiry:
        for _ in range(2):
            model.advance_time()
            model.read_timeseries_data()
            model.simulate_for_one_timestep()
            model.advance_state()
        rec("stages", model.get_stream_stages)
        rec("flows", model.get_stream_flows)
        rec("gain_gw", model.get_stream_gain_from_groundwater)
        rec("inflows", lambda: model.get_stream_inflows_at_some_locations("all"))
        rec("bypass_out", model.get_bypass_outflows)
    else:
        rec("stages", model.get_stream_stages)

    ids = rec("node_ids", model.get_stream_node_ids)
    rec("n_nodes", model.get_n_stream_nodes)
    rec("bottom", model.get_stream_bottom_elevations)
    for node in (1, 17, 23):
        rec(f"n_rating|{node}", lambda: model.get_n_rating_table_points(node))
        rec(f"rating|{node}", lambda: model.get_stream_rating_table(node))
        rec(f"n_up_nodes|{node}", lambda: model.get_n_stream_nodes_upstream_of_stream_node(node))
        rec(f"up_nodes|{node}", lambda: model.get_stream_nodes_upstream_of_stream_node(node))
    rec("upstream|1|5", lambda: model.is_stream_upstream_node(1, 5))
    rec("upstream|5|1", lambda: model.is_stream_upstream_node(5, 1))

    reaches = rec("reach_ids", model.get_stream_reach_ids)
    rec("n_reaches", model.get_n_stream_reaches)
    rec("reach_names", model.get_stream_reach_names)
    for r in (reaches if reaches is not None else []):
        r = int(r)
        rec(f"reach_n_nodes|{r}", lambda: model.get_n_nodes_in_stream_reach(r))
        rec(f"reach_gw_nodes|{r}", lambda: model.get_stream_reach_groundwater_nodes(r))
        rec(f"reach_strm_nodes|{r}", lambda: model.get_stream_reach_stream_nodes(r))
        rec(f"reach_n_up|{r}", lambda: model.get_n_reaches_upstream_of_reach(r))
        rec(f"reach_up|{r}", lambda: model.get_reaches_upstream_of_reach(r))
    rec("reaches_for_nodes", lambda: model.get_stream_reaches_for_stream_nodes("all"))
    rec("reach_upstream_nodes", model.get_upstream_nodes_in_stream_reaches)
    rec("reach_downstream_nodes", model.get_downstream_node_in_stream_reaches)
    rec("reach_outflow_dest", model.get_reach_outflow_destination)
    rec("reach_outflow_dest_types", model.get_reach_outflow_destination_types)

    rec("n_inflows", model.get_n_stream_inflows)
    rec("inflow_nodes", model.get_stream_inflow_nodes)
    rec("inflow_ids", model.get_stream_inflow_ids)

    divs = rec("div_ids", model.get_diversion_ids)
    rec("n_divs", model.get_n_diversions)
    rec("div_nodes", lambda: model.get_stream_diversion_locations("all"))
    for d in (divs if divs is not None else []):
        d = int(d)
        rec(f"div_n_elems|{d}", lambda: model.get_stream_diversion_n_elements(d))
        rec(f"div_elems|{d}", lambda: model.get_stream_diversion_elements(d))
        rec(f"div_rz|{d}", lambda: model.get_diversion_recharge_zone(d))

    rec("bypass_ids", model.get_bypass_ids)
    nb = rec("n_bypasses", model.get_n_bypasses)
    if nb == 2:         # the library does not check bypass indices
        n = ctypes.c_int(2)
        exp, typ, dst = (ctypes.c_int * 2)(), (ctypes.c_int * 2)(), (ctypes.c_int * 2)()
        stat = ctypes.c_int(0)
        model._call("IW_Model_GetBypassExportDestinationData", ctypes.byref(n), (ctypes.c_int * 2)(1, 2),
                    exp, typ, dst, ctypes.byref(stat))
        out["bypass_exp"], out["bypass_dest_type"], out["bypass_dest"] = np.array(exp), np.array(typ), np.array(dst)
    for b in (1, 2):
        rec(f"bypass_rl|{b}", lambda: model.get_bypass_recoverable_loss_factor(b))
        rec(f"bypass_nl|{b}", lambda: model.get_bypass_nonrecoverable_loss_factor(b))

    rec("n_hyd", model.get_n_stream_hydrographs)
    rec("hyd_ids", model.get_stream_hydrograph_ids)
    rec("hyd_names", model.get_stream_hydrograph_names)
    rec("hyd_xy", model.get_stream_hydrograph_coordinates)
    if model.is_for_inquiry:
        rec("hyd|1", lambda: model.get_stream_hydrograph(1))

    dates, _ = model.get_time_specs()
    P = {"begin_date": dates[0], "end_date": dates[-1]}       # the first and last time stamps
    bt = model.get_budget_type_ids()
    for name in ("stream_node", "stream_reach", "div_detail"):
        t = bt[name]
        for loc in (1, 2):
            key = f"bud|{name}|{loc}"
            rec(key + "|ncols", lambda: model.get_budget_n_columns(t, loc))
            rec(key + "|titles", lambda: model.get_budget_column_titles(t, loc))
            if model.is_for_inquiry:
                rec(key + "|ts", lambda: model.get_budget_time_series(t, loc, **P))
                rec(key + "|monthly", lambda: model.get_budget_monthly_average_flows(t, loc, **P))
                rec(key + "|annual", lambda: model.get_budget_annual_flows(t, loc, **P))
    return out


@pytest.fixture(scope="module")
def reports(sample_source, tmp_path_factory):
    """{version: (model, {way: report})}: each version run for a water year, then loaded for simulation, for inquiry from its inputs and
    for inquiry from the inquiry data file."""
    out = {}
    for version, convert in VERSIONS.items():
        m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"strm_api_{version}"))
        if version != "5.0":            # v5.0's storage routing does not converge in monthly steps
            m.SIM_FILE = MONTHLY
            m.main = m.sim / MONTHLY
        m.set_end(END)
        if convert is not None:
            convert(m)
        m.run()
        inq = m.run_api(stream_report, inquiry=True)
        written = (m.sim / "IW_ModelData_ForInquiry.bin").exists()
        fil = m.run_api(stream_report, inquiry=True, use_inquiry_data_file=True)
        assert written, version
        shutil.copytree(m.dir / "Results", m.dir / "Results_run")
        sim = m.run_api(stream_report)          # last: it rewrites the outputs (kept in Results_run)
        out[version] = (m, {"sim": sim, "inputs": inq, "file": fil})
    return out


def _errors(rep):
    return {k[6:]: str(v) for k, v in rep.items() if k.startswith("error|")}


PARTIAL = "Model is instantiated only partially."
NOT_KEPT_BY_MONTH = "Monthly budget values cannot be retrieved from Diversion Details file"

# What a model built from the inquiry data file (Model_ForInquiry) refuses: it has
# the stream network, diversions and the budget files it lists, but no stream
# state, bypasses, hydrograph locations or diversion details budget
FILE_REFUSED = {
    "stages": PARTIAL,
    "n_bypasses": "Number of bypasses cannot be retrieved from a partially instantiated model",
    "bypass_ids": "Number of bypasses cannot be retrieved from a partially instantiated model",
    "bypass_rl|1": PARTIAL, "bypass_rl|2": PARTIAL, "bypass_nl|1": PARTIAL, "bypass_nl|2": PARTIAL,
    "hyd_xy": "Hydrograph print-out coordinates cannot be retrieved from a partially instantiated model",
    **{f"bud|div_detail|{loc}|{c}": "Specified budget is not part of the model output!"
       for loc in (1, 2) for c in ("ncols", "titles", "ts", "monthly", "annual")},
}


def _expected_errors(version, way):
    """{call: message phrase} of the calls that must fail this way."""
    if way == "file":
        out = dict(FILE_REFUSED)
        if version == "5.0":
            out["bottom"] = PARTIAL         # no cross sections either
        return out
    out = {f"bud|div_detail|{loc}|{c}": NOT_KEPT_BY_MONTH for loc in (1, 2) for c in ("monthly", "annual")}
    return out if way == "inputs" else {}


@pytest.mark.parametrize("version", list(VERSIONS))
def test_calls_succeed(reports, version):
    """Every call succeeds every way, except: monthly averages and annual flows
    of the diversion details (not kept by month); and, loaded from the inquiry
    data file, what that model does not hold (stages, bypasses, hydrograph
    coordinates, the diversion details; v5.0 bottom elevations), each with its
    message."""
    _, r = reports[version]
    for way, rep in r.items():
        errs = _errors(rep)
        expected = _expected_errors(version, way)
        for k, phrase in expected.items():
            assert phrase in " ".join(errs.get(k, "").split()), (way, k, errs.get(k))
        unexpected = sorted(f"{k}: {v}" for k, v in errs.items() if k not in expected)
        assert not unexpected, f"{way}: " + "; ".join(unexpected)


# What the model built from the inquiry data file reports differently (known bugs,
# test_file_model_* below): the reach routing order (it orders the reaches without
# the bypasses), rating table flows (in the preprocessor's time unit, not per
# simulation time step) and stream inflows (none)
FILE_ROUTING_ORDER = ("reach_ids", "reach_upstream_nodes", "reach_downstream_nodes", "reach_outflow_dest",
                      "reach_outflow_dest_types")
FILE_INFLOWS = ("n_inflows", "inflow_nodes", "inflow_ids")
FILE_RATING_FLOWS = tuple(f"rating|{node}#1" for node in (1, 17, 23))


@pytest.mark.parametrize("version", list(VERSIONS))
def test_the_three_ways_agree(reports, version):
    """The network, diversions, hydrograph IDs and names and budget titles are
    the same however the model is loaded; budget values from the inputs and from
    the data file agree to round-off."""
    _, r = reports[version]
    a, b = r["inputs"], r["file"]
    known = FILE_ROUTING_ORDER + FILE_INFLOWS + FILE_RATING_FLOWS
    keys = sorted(k for k in set(a) & set(b) if not k.startswith("error|") and k != "stages" and k not in known)
    refused = {k.split("#")[0].split("|cols")[0] for k in _expected_errors(version, "file")}
    only = {k for k in set(a) ^ set(b) if not k.startswith("error|")}
    unexplained = sorted(k for k in only if not any(k == x or k.startswith(x + "#") or k.startswith(x + "|")
                                                     for x in refused | {"bypass_exp", "bypass_dest_type",
                                                                         "bypass_dest"}))
    assert not unexplained, unexplained
    from iwfm_harness.reports import report_differences
    bad = report_differences(a, b, keys)
    assert not bad, "\n".join(bad[:20])
    s = r["sim"]
    static = [k for k in set(a) & set(s) if not k.startswith(("bud|", "error|")) and k != "stages"]
    bad = report_differences(a, s, sorted(static))
    assert not bad, "\n".join(bad[:20])


def _file_model_agrees(reports, keys):
    bad = []
    from iwfm_harness.reports import report_differences
    for version in VERSIONS:
        _, r = reports[version]
        bad += [f"{version} {d}" for d in report_differences(r["inputs"], r["file"], list(keys))]
    assert not bad, "\n".join(bad)


@pytest.mark.xfail(strict=True, reason="bug: the model built from the inquiry data file routes the reaches "
                   "in the order of the network alone (2, 3, 1), the full model in the order the bypasses "
                   "give (2, 1, 3), which its budgets and the data file use: reach indices disagree")
def test_file_model_routes_reaches_as_the_full_model(reports):
    """Reach IDs, end nodes and outflow destinations in routing order: the same
    from the inputs and from the inquiry data file."""
    _file_model_agrees(reports, FILE_ROUTING_ORDER)


@pytest.mark.xfail(strict=True, reason="bug: the model built from the inquiry data file returns rating table "
                   "flows in the preprocessor's time unit (cu.ft. per minute), the full model per simulation "
                   "time step (the stream time units are not converted on that path)")
def test_file_model_rating_tables_in_simulation_units(reports):
    _file_model_agrees(reports, FILE_RATING_FLOWS)


@pytest.mark.xfail(strict=True, reason="bug: the model built from the inquiry data file reports no stream "
                   "inflows (the inflow data file is not read on that path), not a refusal")
def test_file_model_reports_the_stream_inflows(reports):
    _file_model_agrees(reports, FILE_INFLOWS)


@pytest.mark.parametrize("version", list(VERSIONS))
def test_network_matches_the_inputs(reports, version):
    """Stream nodes, reaches (upstream to downstream), their gw nodes and the
    reaches' outflow destinations as in the preprocessor stream file: reach 1
    flows into the lake, reach 2 into stream node 17 (reach 3), reach 3 out of
    the model."""
    m, r = reports[version]
    rep = r["inputs"]
    reaches, gw = stream.reaches(m)
    np.testing.assert_array_equal(rep["node_ids"], [n for rch in reaches for n in rch])
    np.testing.assert_array_equal(rep["reach_ids"], [2, 1, 3])      # routing order (reach 2 before reach 3)
    for rid, nodes in zip((1, 2, 3), reaches):
        np.testing.assert_array_equal(rep[f"reach_strm_nodes|{rid}"], nodes)
        np.testing.assert_array_equal(rep[f"reach_gw_nodes|{rid}"], [gw[n] for n in nodes])
        assert int(rep[f"reach_n_nodes|{rid}"]) == len(nodes)
    np.testing.assert_array_equal(rep["reach_up|3"], [2])
    assert int(rep["reach_n_up|1"]) == 0
    np.testing.assert_array_equal(rep["up_nodes|17"], [16])
    assert int(rep["n_up_nodes|1"]) == 0
    assert bool(rep["upstream|1|5"]) and not bool(rep["upstream|5|1"])


@pytest.mark.parametrize("version", list(VERSIONS))
def test_rating_tables_and_bottom_elevations(reports, version):
    """v4.x: the rating table of a node is the preprocessor's (depths in ft;
    flows in the model's units, so the input's up to one factor) and the bottom
    elevations are BOTR. v5.0 has no rating tables (no points) and its bottom
    elevations are those of its cross sections."""
    m, r = reports[version]
    rep = r["inputs"]
    if version == "5.0":
        for node in (1, 17, 23):
            assert int(rep[f"n_rating|{node}"]) == 0
        channel = stream.v50_channel(m)
        np.testing.assert_allclose(rep["bottom"], [channel[n][0] for n in rep["node_ids"]], rtol=1e-12)
        return
    path = m.pp / stream.PP_FILE
    lines = h._read(path)
    pp = stream._PPStream(path)
    tables = dict(pp.table_rows)
    bot = [float(lines[tables[n][0]].split()[1]) for n in rep["node_ids"]]
    np.testing.assert_allclose(rep["bottom"], bot, rtol=1e-12)
    ratios = []
    for node in (1, 17, 23):
        rows = [lines[i].split() for i in tables[node]]
        depth = [float(rows[0][2])] + [float(x[0]) for x in rows[1:]]
        flow = [float(rows[0][3])] + [float(x[1]) for x in rows[1:]]
        assert int(rep[f"n_rating|{node}"]) == len(depth)
        np.testing.assert_allclose(rep[f"rating|{node}#0"], depth, rtol=1e-12, atol=1e-12)
        q = rep[f"rating|{node}#1"]
        assert q[0] == 0.0 and flow[0] == 0.0
        ratios.extend(q[1:] / np.array(flow[1:]))
    np.testing.assert_allclose(ratios, ratios[0], rtol=1e-12)


@pytest.mark.parametrize("version", list(VERSIONS))
def test_stages_are_heads_above_the_bed(reports, version):
    """After two steps the stages (head minus bottom elevation) are positive
    where water flows and never negative."""
    _, r = reports[version]
    s = r["sim"]
    assert np.all(s["stages"] >= -1e-9)
    assert np.all((s["stages"] > 0) | (s["flows"] == 0))


@pytest.mark.parametrize("version", list(VERSIONS))
def test_diversions_and_recharge_zones(reports, version):
    """Diversions at stream nodes 9, 12, 12, 22 and outside (0); diversion 1's
    recoverable losses recharge elements 251 and 270 equally, diversion 3's
    elements 193, 174 and 155, diversion 4 none."""
    _, r = reports[version]
    for way, rep in r.items():
        np.testing.assert_array_equal(rep["div_ids"], [1, 2, 3, 4, 5], err_msg=way)
        np.testing.assert_array_equal(rep["div_rz|1"][:, 0], [251, 270], err_msg=way)
        np.testing.assert_allclose(rep["div_rz|1"][:, 1], [0.5, 0.5], err_msg=way)
        np.testing.assert_array_equal(rep["div_rz|3"][:, 0], [193, 174, 155], err_msg=way)
        assert rep["div_rz|4"].size == 0, way
        np.testing.assert_array_equal(rep["div_elems|5"][:3], [211, 212, 213], err_msg=way)


@pytest.mark.parametrize("version", list(VERSIONS))
def test_bypasses(reports, version):
    """Bypass 1 leaves stream node 13 for outside the model, bypass 2 node 17 for
    stream node 22, with the loss factors given."""
    _, r = reports[version]
    for way, rep in r.items():
        if way == "file":           # no bypasses in a model built from the inquiry data file
            continue
        idx = {int(i): k + 1 for k, i in enumerate(rep["node_ids"])}
        np.testing.assert_array_equal(rep["bypass_exp"], [idx[13], idx[17]], err_msg=way)
        np.testing.assert_array_equal(rep["bypass_dest_type"], [0, 1], err_msg=way)
        assert int(rep["bypass_dest"][1]) == idx[22], way
        assert float(rep["bypass_nl|2"]) == 0.1 and float(rep["bypass_rl|2"]) == 0.0, way


@pytest.mark.parametrize("version", list(VERSIONS))
def test_monthly_averages_add_up_to_the_annual_flows(reports, version):
    """Stream node and reach budgets, loaded from the inputs and from the data
    file: the twelve monthly averages of a one-year run add up to the annual
    flows."""
    _, r = reports[version]
    for way in ("inputs", "file"):
        rep = r[way]
        for name in ("stream_node", "stream_reach"):
            for loc in (1, 2):
                key = f"bud|{name}|{loc}"
                mon, ann = rep[key + "|monthly#0"], rep[key + "|annual"]
                assert mon.shape[0] == 12, (way, key, mon.shape)
                np.testing.assert_allclose(mon.sum(axis=0), ann[0], rtol=1e-9,
                                           atol=1e-9 * np.abs(ann).max(), err_msg=f"{way} {key}")


# monthly flow names (IW_Model_GetBudget_MonthlyAverageFlows) -> budget file columns ("-": outflow)
_FLOW_COLUMNS = {"Upstream Inflow": ["Upstream Inflow (+)"], "Downstream Outflow": ["-Downstream Outflow (-)"],
                 "Change in Storage": ["-Change in Storage (-)"], "Tributary Inflow": ["Tributary Inflow (+)"],
                 "Tile Drain": ["Tile Drain (+)"], "Groundwater Return Flow": ["GW Return Flow (+)"],
                 "Runoff": ["Runoff (+)"], "Return Flow": ["Return Flow (+)"],
                 "Diversion Spills": ["Diversion Spills (+)"], "Pond Drain": ["Pond Drain (+)"],
                 "Gain from GW": ["Gain from GW_Inside Model (+)", "Gain from GW_Outside Model (+)"],
                 "Gain from Lake": ["Gain from Lake (+)"], "Riparian ET": ["-Riparian ET (-)"],
                 "Surface Evaporation": ["-Surface Evaporation (-)"], "Diversion": ["-Diversion (-)"],
                 "Bypass Flow": ["-By-pass Flow (-)"]}


@pytest.mark.parametrize("version", list(VERSIONS))
def test_monthly_flows_are_the_budget_files_monthly_sums(reports, version):
    """The monthly flows of the stream node and reach budgets (one water year, so
    the averages are the months' values) are the budget file's columns summed by
    month, outflows negative: every column of the file, Change in Storage
    included in v5.0, under its own name."""
    import pywfm
    m, r = reports[version]
    reach_ids = [int(i) for i in r["inputs"]["reach_ids"]]
    for name, fname in (("stream_node", "StrmNodeBud.hdf"), ("stream_reach", "StrmBud.hdf")):
        b = pywfm.IWFMBudget(str(m.dir / "Results_run" / fname))
        try:
            names = b.get_location_names()
            for loc in (1, 2):
                floc = loc
                if name == "stream_reach":
                    floc = 1 + [i for i, n in enumerate(names) if n.endswith(f"(REACH {reach_ids[loc - 1]})")][0]
                v = b.get_values(floc, output_interval="1MON")
                expected_cols = [c for c in v.columns if c not in ("Time", "Discrepancy (=)", "Diversion Shortage")]
                for way in ("inputs", "file"):
                    rep = r[way]
                    key = f"bud|{name}|{loc}|monthly#0"
                    used = []
                    for j, flow in enumerate(rep[key + "|cols"]):
                        cols = _FLOW_COLUMNS[str(flow)]
                        want = sum((-1.0 if c[0] == "-" else 1.0) * v[c.lstrip("-")].to_numpy(float) for c in cols)
                        used += [c.lstrip("-") for c in cols]
                        np.testing.assert_allclose(rep[key][:, j], want, rtol=1e-10,
                                                   atol=1e-6 * max(np.abs(want).max(), 1.0),
                                                   err_msg=f"{way} {name} {loc} {flow}")
                    assert sorted(used) == sorted(expected_cols), (way, name, sorted(set(expected_cols) ^ set(used)))
        finally:
            b.close_budget_file()
