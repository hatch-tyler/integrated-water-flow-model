"""Stream budgets that the model does not print, asked for through the library
(Class_BaseAppStream.f90, Class_StrmNodeBudget.f90 and Class_AppDiverBypass.f90
GetBudget_NColumns, GetBudget_ColumnTitles, GetBudget_TSData and
GetBudget_MonthlyFlows when the budget file is not defined).

The SampleModel's stream main file is given no stream reach budget file
(STRMRCHBUDFL), no diversion details file (DIVDTLBUDFL) and no stream node budget
(NBUDR 0); the model is loaded for simulation over a water year (monthly steps)
and each stream budget is asked for its columns, titles, time series and monthly
average flows, with the streams as given (v4.0) and written as v5.0. The library must answer for budgets that are not there without
reading anything: no columns and no data, or a refusal with a message.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import stream

END = "09/30/1991_24:00"
MONTHLY = "Simulation_Monthly_MAIN.IN"


def _edit(path, pattern, repl):
    lines = h._read(path)
    pat = re.compile(pattern)
    hits = [i for i, line in enumerate(lines) if not h._is_comment(line) and pat.search(line)]
    assert len(hits) == 1, (path, pattern, len(hits))
    lines[hits[0]] = pat.sub(repl, lines[hits[0]])
    h._write(path, lines)


def no_stream_budgets(m):
    """No stream reach budget, diversion details or stream node budget output."""
    path = m.sim / "Stream" / "Stream_MAIN.dat"
    _edit(path, r"^(\s*)\.\.\\Results\\StrmBud\.hdf(\s+/ STRMRCHBUDFL)", r"\1                     \2")
    _edit(path, r"^(\s*)\.\.\\Results\\DiverDetail\.hdf(\s+/ DIVDTLBUDFL)", r"\1                         \2")
    lines = h._read(path)
    i = next(i for i, line in enumerate(lines) if "/ NBUDR" in line and not h._is_comment(line))
    lines[i] = re.sub(r"^(\s*)3(\s)", r"\g<1>0\2", lines[i])
    rows = [k for k in range(i + 1, len(lines)) if not h._is_comment(lines[k]) and "/" not in lines[k]
            and lines[k].split() and len(lines[k].split()) == 1][:3]
    assert [lines[k].split()[0] for k in rows] == ["1", "8", "19"], rows
    for k in reversed(rows):
        del lines[k]
    h._write(path, lines)


def budget_calls(model):
    """Columns, titles, time series and monthly averages of each stream budget at
    location 1 (runs in the model's process); status and last message of each."""
    import ctypes as C

    out = {}
    I, D = C.c_int, C.c_double
    bt = model.get_budget_type_ids()
    dates, _ = model.get_time_specs()
    n = len(dates[0])
    b, e = C.create_string_buffer(dates[0].encode()), C.create_string_buffer(dates[-1].encode())
    unit = C.create_string_buffer(b"FEET".ljust(10))
    iv = C.create_string_buffer(b"1MON")

    def call(key, name, *args):
        stat = I(0)
        model._call(name, *args, C.byref(stat))
        out["stat|" + key] = np.array(stat.value)
        if stat.value:
            out["msg|" + key] = np.array(" ".join(model.get_last_message().split()))

    for name in ("stream_node", "stream_reach", "div_detail"):
        t, one = I(bt[name]), I(1)
        nc = I(-1)
        call(f"ncols|{name}", "IW_Model_GetBudget_NColumns", C.byref(t), C.byref(one), C.byref(nc))
        out[f"ncols|{name}"] = np.array(nc.value)
        locs, titles = (I * 1)(), C.create_string_buffer(500)
        call(f"titles|{name}", "IW_Model_GetBudget_ColumnTitles", C.byref(t), C.byref(one), C.byref(I(10)), unit,
             unit, unit, C.byref(I(1)), locs, C.byref(I(500)), titles)
        out[f"titles|{name}"] = np.array(titles.value.decode().strip())
        nt = 12
        cols = (I * 1)(1)
        rd, rv, types, nout = (D * nt)(), (D * nt)(), (I * 1)(-9), I(-9)
        call(f"ts|{name}", "IW_Model_GetBudget_TSData", C.byref(t), C.byref(one), C.byref(I(1)), cols, C.byref(I(n)),
             b, e, C.byref(I(4)), iv, C.byref(D(1.0)), C.byref(D(1.0)), C.byref(D(1.0)), rd, C.byref(I(nt)), rv,
             types, C.byref(nout))
        out[f"ts|{name}"] = np.array([nout.value, types[0]])
        nf = 20
        fl, sd, nfo, names, la = (D * (nf * 12))(), (D * (nf * 12))(), I(-9), C.create_string_buffer(2000), (I * nf)()
        call(f"monthly|{name}", "IW_Model_GetBudget_MonthlyAverageFlows", C.byref(t), C.byref(one), C.byref(I(0)),
             C.byref(I(0)), C.byref(I(n)), b, e, C.byref(D(1.0)), C.byref(I(nf)), fl, sd, C.byref(nfo),
             C.byref(I(2000)), names, la)
    return out


@pytest.fixture(scope="module", params=["4.0", "5.0"])
def calls(request, sample_source, tmp_path_factory):
    """The calls with the SampleModel's v4.0 streams and with them written as v5.0
    (which has its own monthly budget reader)."""
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"strm_bud_not_output_{request.param}"))
    m.SIM_FILE = MONTHLY
    m.main = m.sim / MONTHLY
    m.set_end(END)
    if request.param == "5.0":
        stream.convert_to_v50(m)
    no_stream_budgets(m)
    return m.run_api(budget_calls)


def _msg(rep, key):
    return str(rep.get("msg|" + key, ""))


def test_stream_node_budget_refused(calls):
    """Without stream node budget output the stream node budget's columns, titles
    and monthly flows are refused, saying there is no stream node budget file; its
    time series has no data."""
    for f in ("ncols", "titles", "monthly"):
        assert int(calls[f"stat|{f}|stream_node"]) == -1, f
        assert "Stream node budget file does not exist" in _msg(calls, f"{f}|stream_node"), (f, _msg(calls, f"{f}|stream_node"))
    assert int(calls["stat|ts|stream_node"]) == 0
    np.testing.assert_array_equal(calls["ts|stream_node"], [0, -1])


def test_stream_reach_budget_has_no_columns(calls):
    """Without stream reach budget output the reach budget has no columns and no
    time series; its titles and monthly flows are refused with a message."""
    assert int(calls["stat|ncols|stream_reach"]) == 0 and int(calls["ncols|stream_reach"]) == 0
    assert int(calls["stat|ts|stream_reach"]) == 0
    np.testing.assert_array_equal(calls["ts|stream_reach"], [0, -1])
    assert "Stream reach budget is not defined to retrieve budget column titles!" in _msg(calls, "titles|stream_reach")
    assert "Stream reach budget is not defined to retrieve monthly budget flows!" in _msg(calls, "monthly|stream_reach")


def test_diversion_details_have_no_columns(calls):
    """Without diversion details output that budget has no columns, no titles and
    no time series; its monthly flows are refused (it is never kept by month)."""
    assert int(calls["stat|ncols|div_detail"]) == 0 and int(calls["ncols|div_detail"]) == 0
    assert int(calls["stat|titles|div_detail"]) == 0 and str(calls["titles|div_detail"]) == ""
    assert int(calls["stat|ts|div_detail"]) == 0
    np.testing.assert_array_equal(calls["ts|div_detail"], [0, -1])
    assert int(calls["stat|monthly|div_detail"]) == -1
    assert "Monthly budget values cannot be retrieved from Diversion Details file!" in _msg(calls, "monthly|div_detail")
