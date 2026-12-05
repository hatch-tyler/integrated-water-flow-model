"""Stream budget files written by earlier IWFM versions, read by a model loaded
from the inquiry data file (Package_AppStream.f90 GetBudget_MonthlyFlows_GivenFile
and GetPackageVersion; Class_BaseAppStream.f90, Class_StrmNodeBudget.f90 and
Class_AppStream_v50.f90 GetBudget_MonthlyFlows_GivenFile).

A model loaded from the inquiry data file (Model_ForInquiry) reads its budgets from
the budget files, whatever IWFM version wrote them: the stream version from the
titles ("IWFM STREAM PACKAGE (v4.0-..."), the column layout from the number of
columns. The SampleModel's v4.0 stream node and reach budgets of a water year
(monthly steps) are rewritten (iwfm_harness.budget_legacy) as earlier versions
wrote them:

- 17 columns (with Time): without the GW Return Flow and Diversion Spills columns;
- 18 columns: without GW Return Flow;
- titled v4.2 (the v4.2 reader with the current layout);
- titled v5.0 with the v5.0 reach budget layout before the stream node budget's
  layout was adopted (Change in Storage after Downstream Outflow; no GW Return
  Flow, Diversion Spills or Surface Evaporation);
- titled with a version IWFM does not know: refused with a message.

The monthly flows read from each must be those read from the files as the model
wrote them, less the columns the layout lacks (Change in Storage, which they
lack, is the column written, with the outflow sign).
"""
import shutil

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness.budget_legacy import column_titles, rewrite_budget

END = "09/30/1991_24:00"
MONTHLY = "Simulation_Monthly_MAIN.IN"
FILES = {"stream_node": "StrmNodeBud.hdf", "stream_reach": "StrmBud.hdf"}
LOCATIONS = {"stream_node": (1, 2), "stream_reach": (1, 2, 3)}

GW_RETURN, SPILLS, EVAP = "GW Return Flow (+)", "Diversion Spills (+)", "Surface Evaporation (-)"
STORAGE = "Change in Storage (-)"


def _storage(name, data):
    """A made-up Change in Storage column: 1% of the upstream inflow."""
    return 0.01 * data[:, 0]


def _layout(case, budget, cols):
    """(data columns, version) of the rewritten ``budget`` file for ``case``."""
    if case == "current":
        return list(cols), None
    if case == "17":
        return [c for c in cols if c not in (GW_RETURN, SPILLS)], None
    if case == "18":
        return [c for c in cols if c != GW_RETURN], None
    if case == "v4.2":
        return list(cols), "4.2"
    if case == "unknown":
        return list(cols), "9.9"
    if case == "v5.0":
        if budget == "stream_reach":      # the earlier v5.0 reach budget
            keep = [c for c in cols if c not in (GW_RETURN, SPILLS, EVAP)]
        else:                             # the v5.0 stream node budget (20 columns)
            keep = list(cols)
        keep.insert(2, (STORAGE, _storage))
        return keep, "5.0"
    raise ValueError(case)


CASES = ("current", "17", "18", "v4.2", "v5.0", "unknown")

# monthly flow names -> budget file columns ("-": outflow)
FLOW_COLUMNS = {"Upstream Inflow": ["Upstream Inflow (+)"], "Downstream Outflow": ["-Downstream Outflow (-)"],
                "Change in Storage": ["-" + STORAGE], "Tributary Inflow": ["Tributary Inflow (+)"],
                "Tile Drain": ["Tile Drain (+)"], "Groundwater Return Flow": [GW_RETURN],
                "Runoff": ["Runoff (+)"], "Return Flow": ["Return Flow (+)"],
                "Diversion Spills": [SPILLS], "Pond Drain": ["Pond Drain (+)"],
                "Gain from GW": ["Gain from GW_Inside Model (+)", "Gain from GW_Outside Model (+)"],
                "Gain from Lake": ["Gain from Lake (+)"], "Riparian ET": ["-Riparian ET (-)"],
                "Surface Evaporation": ["-" + EVAP], "Diversion": ["-Diversion (-)"],
                "Bypass Flow": ["-By-pass Flow (-)"]}


def monthly_report(model):
    """Monthly flows of stream node budgets 1, 2 and stream reach budgets 1-3 (runs
    in the model's process); errors as text under 'error|...'."""
    out = {}
    bt = model.get_budget_type_ids()
    dates, _ = model.get_time_specs()
    for name, locs in (("stream_node", (1, 2)), ("stream_reach", (1, 2, 3))):
        for loc in locs:
            key = f"{name}|{loc}"
            try:
                v = model.get_budget_monthly_average_flows(bt[name], loc, begin_date=dates[0], end_date=dates[-1])[0]
            except Exception as e:      # noqa: BLE001 (recorded for the test)
                out["error|" + key] = np.array(str(e))
                continue
            out[key] = v.drop(columns=["Time"], errors="ignore").to_numpy(float)
            out[key + "|cols"] = np.array([str(c) for c in v.columns if c != "Time"])
    out["reach_ids"] = np.asarray(model.get_stream_reach_ids())
    return out


@pytest.fixture(scope="module")
def legacy(sample_source, tmp_path_factory):
    """The SampleModel (v4.0 streams) run for a water year in monthly steps and
    loaded for inquiry once (writing the inquiry data file); then, for each case,
    its stream budget files rewritten and the model loaded from the data file.
    Returns (model, {case: (report, {budget: {location: data written}})})."""
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp("strm_legacy_bud"))
    m.SIM_FILE = MONTHLY
    m.main = m.sim / MONTHLY
    m.set_end(END)
    m.run()
    m.run_api(monthly_report, inquiry=True)          # writes the inquiry data file
    res = m.dir / "Results"
    for fn in FILES.values():
        shutil.copy(res / fn, res / ("current_" + fn))
    out = {}
    for case in CASES:
        written = {}
        for budget, fn in FILES.items():
            cols, version = _layout(case, budget, column_titles(res / ("current_" + fn)))
            written[budget] = rewrite_budget(res / ("current_" + fn), res / fn, cols, version=version)
            written[budget + "|cols"] = [c if isinstance(c, str) else c[0] for c in cols]
        out[case] = (m.run_api(monthly_report, inquiry=True, use_inquiry_data_file=True), written)
    return m, out


@pytest.mark.parametrize("case", ["17", "18", "v4.2", "v5.0"])
def test_monthly_flows_are_the_file_columns(legacy, case):
    """Each monthly flow read from the rewritten files is the one read from the
    files as the model wrote them (the same columns), Change in Storage of the
    earlier v5.0 reach budget its column with the outflow sign; every column of the
    file but the discrepancy and the diversion shortage is used once."""
    _, out = legacy
    cur, _ = out["current"]
    rep, written = out[case]
    assert not [k for k in rep if k.startswith("error|")], {k: str(v) for k, v in rep.items() if "error" in k}
    for budget, locs in LOCATIONS.items():
        cols = written[budget + "|cols"]
        expected = sorted(c for c in cols if c not in ("Discrepancy (=)", "Diversion Shortage"))
        for loc in locs:
            key = f"{budget}|{loc}"
            names = [str(n) for n in rep[key + "|cols"]]
            ref = dict(zip([str(n) for n in cur[key + "|cols"]], cur[key].T))
            assert rep[key].shape == (12, len(names)), (case, key, rep[key].shape)
            used = []
            for j, flow in enumerate(names):
                used += [c.lstrip("-") for c in FLOW_COLUMNS[flow]]
                want = -0.01 * ref["Upstream Inflow"] if flow == "Change in Storage" else ref[flow]
                np.testing.assert_allclose(rep[key][:, j], want, rtol=1e-10,
                                           atol=1e-6 * max(np.abs(want).max(), 1.0), err_msg=f"{case} {key} {flow}")
            assert sorted(used) == expected, (case, key, sorted(set(used) ^ set(expected)))


def test_legacy_layouts_drop_their_missing_columns(legacy):
    """17 columns: 13 flows (no GW return flow, no diversion spills); 18 columns: 14
    (no GW return flow); the earlier v5.0 reach budget: 13 flows with Change in
    Storage but no surface evaporation."""
    _, out = legacy
    names = {case: list(map(str, out[case][0]["stream_reach|1|cols"])) for case in ("17", "18", "v5.0")}
    assert len(names["17"]) == 13 and "Groundwater Return Flow" not in names["17"] \
        and "Diversion Spills" not in names["17"]
    assert len(names["18"]) == 14 and "Diversion Spills" in names["18"] and "Groundwater Return Flow" not in names["18"]
    assert len(names["v5.0"]) == 13 and "Change in Storage" in names["v5.0"] and "Surface Evaporation" not in names["v5.0"]
    node = list(map(str, out["17"][0]["stream_node|1|cols"]))
    assert node == names["17"]


def test_unknown_stream_version_is_refused(legacy):
    """Budget files whose titles name no stream version IWFM knows are refused,
    for every stream budget and location, naming the problem."""
    _, out = legacy
    rep, _ = out["unknown"]
    for budget, locs in LOCATIONS.items():
        for loc in locs:
            msg = " ".join(str(rep.get(f"error|{budget}|{loc}", "")).split())
            assert "Stream Component version number is not recognized (0.0)!" in msg, (budget, loc, msg)
