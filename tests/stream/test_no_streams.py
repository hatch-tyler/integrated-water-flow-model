"""A model without streams, and diversions that are not there, through the library
(Package_AppStream.f90: the stream getters' answers when no stream component is
defined; Class_AppDiverBypass.f90 Get{Actual,Required}Diversions_AtSomeDiversions).

The SampleModel is run without its stream component: no stream file in the
PreProcessor or Simulation main file, the lake's outflow, the tile drains and the
surface flows leaving the model instead of entering streams, no small watersheds
(they flow into streams). The model must simulate, and every stream, reach,
diversion, bypass and stream inflow call must report an empty network (zero
counts, empty lists, zero flows) rather than crash; asked about a reach, a
diversion or a stream hydrograph that cannot exist, it reports nothing or refuses
with a message.

Asking for the flows of a diversion that is not simulated used to read past the
diversion list (and, without streams, an unallocated stream component: an access
violation); it is now refused with "Diversion N is not simulated!", also in the
SampleModel with its streams. Stream inflows asked for by an index that is not
in the model (they were read past the inflow list) are refused too.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h

END = "10/03/1990_24:00"        # three daily steps


def _edit(path, pattern, repl, count=1):
    lines = h._read(path)
    pat = re.compile(pattern)
    changed = 0
    for i, line in enumerate(lines):
        if h._is_comment(line):
            continue
        new = pat.sub(repl, line)
        if new != line:
            lines[i] = new
            changed += 1
    if changed != count:
        raise ValueError(f"{path}: pattern {pattern!r} changed {changed} lines, expected {count}")
    h._write(path, lines)


def remove_streams(m):
    """The SampleModel without streams (and so without small watersheds): what
    flowed into streams leaves the model."""
    _edit(m.pp / "PreProcessor_MAIN.IN", r"^(\s*)Stream\.dat(\s+/ 5:)", r"\1          \2")
    _edit(m.pp / "Lake.dat", r"^(\s*1\s+)1(\s+11\s+10\s+169)", r"\g<1>0\2")             # TYPDST 0
    _edit(m.main, r"^(\s*)Stream\\Stream_MAIN\.dat(\s+/ 3:)", r"\1                      \2")
    _edit(m.main, r"^(\s*)SWShed\.dat(\s+/ 6:)", r"\1          \2")
    _edit(m.sim / "RootZone" / "SurfaceFlowDest.dat", r"\(1,18\)\s+\(1,6\)", "(0,0)  (0,0)")
    _edit(m.sim / "GW" / "TileDrain.dat", r"^(\s*\d+\s+\d+\s+\S+\s+\S+\s+)1(\s+\d+\s*)$", r"\g<1>0\2", count=21)


def stream_calls(model):
    """Every stream, reach, diversion, bypass and inflow call of the library about
    a model's streams (runs in the model's process; the simulation model is
    stepped twice first). Values under the call's name, status under 'stat|',
    the last message when it fails under 'msg|'."""
    import ctypes as C

    out = {}
    I, D = C.c_int, C.c_double

    def arr(t, n, fill):
        a = (t * max(n, 1))()
        for i in range(max(n, 1)):
            a[i] = fill
        return a

    def call(key, name, *args, outs=()):
        stat = I(0)
        model._call(name, *args, C.byref(stat))
        out["stat|" + key] = np.array(stat.value)
        if stat.value != 0:
            out["msg|" + key] = np.array(" ".join(model.get_last_message().split()))
        for i, o in enumerate(outs):
            v = np.array(o[:] if hasattr(o, "_length_") else o.value)
            out[f"{key}#{i}" if len(outs) > 1 else key] = v

    if not model.is_for_inquiry:
        for _ in range(2):
            model.advance_time()
            model.read_timeseries_data()
            model.simulate_for_one_timestep()
            model.advance_state()

    one, f1 = I(1), D(1.0)
    counts = {}
    for name in ("GetNStrmNodes", "GetNReaches", "GetNDiversions", "GetNBypasses", "GetStrmNInflows",
                 "GetStrmDiversionDataNColumns"):
        v = I(-1)
        call(name, "IW_Model_" + name, C.byref(v), outs=(v,))
        counts[name] = v.value
    nn, nr, nd, nb = (counts[k] for k in ("GetNStrmNodes", "GetNReaches", "GetNDiversions", "GetNBypasses"))
    # lists over the network, sized as the counts say
    for name, n in (("GetStrmNodeIDs", nn), ("GetReachIDs", nr), ("GetReachUpstrmNodes", nr),
                    ("GetReachDownstrmNodes", nr), ("GetReachOutflowDest", nr), ("GetReachOutflowDestTypes", nr),
                    ("GetDiversionIDs", nd), ("GetBypassIDs", nb), ("GetStrmInflowNodes", counts["GetStrmNInflows"]),
                    ("GetStrmInflowIDs", counts["GetStrmNInflows"])):
        a = arr(I, n, -1)
        call(name, "IW_Model_" + name, C.byref(I(n)), a, outs=(a,) if n else ())
    for name, n in (("GetStrmFlows", nn), ("GetStrmStages", nn), ("GetStrmNetInflows_ExcDivsInflows", nn),
                    ("GetStrmNetInflows_ExcDivsInflowsGW", nn), ("GetStrmTributaryInflows", nn),
                    ("GetStrmRainfallRunoff", nn), ("GetStrmReturnFlows", nn), ("GetStrmPondDrains", nn),
                    ("GetStrmTileDrains", nn), ("GetStrmRiparianETs", nn), ("GetStrmEvap", nn),
                    ("GetStrmGainFromGW", nn), ("GetStrmGainFromLakes", nn), ("GetStrmNetBypassInflows", nn),
                    ("GetStrmBypassInflows", nn), ("GetBypassOutflows", nb)):
        a = arr(D, n, -1.0)
        call(name, "IW_Model_" + name, C.byref(I(n)), C.byref(f1), a, outs=(a,) if n else ())
    a = arr(D, nn, -1.0)
    call("GetStrmBottomElevs", "IW_Model_GetStrmBottomElevs", C.byref(I(nn)), a, outs=(a,) if nn else ())
    nc = counts["GetStrmDiversionDataNColumns"]
    a = arr(D, nc, -1.0)
    call("GetStrmDiversionDataValues", "IW_Model_GetStrmDiversionDataValues", C.byref(I(nc)), a)
    # about stream node, reach, diversion, bypass or inflow 1
    v = D(-1.0)
    call("GetStrmFlow", "IW_Model_GetStrmFlow", C.byref(one), C.byref(f1), C.byref(v), outs=(v,))
    sizes = {}
    for name in ("GetStrmNUpstrmNodes", "GetNStrmRatingTablePoints", "GetReachNNodes", "GetReachNUpstrmReaches",
                 "GetStrmDiversionNElems", "GetStrmDiversionNRechargeZoneElems"):
        v = I(-1)
        call(name, "IW_Model_" + name, C.byref(one), C.byref(v), outs=(v,))
        sizes[name] = v.value
    for name, n in (("GetStrmUpstrmNodes", sizes["GetStrmNUpstrmNodes"]),
                    ("GetReachUpstrmReaches", sizes["GetReachNUpstrmReaches"]),
                    ("GetReachStrmNodes", sizes["GetReachNNodes"]), ("GetReachGWNodes", sizes["GetReachNNodes"]),
                    ("GetStrmDiversionElems", sizes["GetStrmDiversionNElems"])):
        a = arr(I, n, -1)
        call(name, "IW_Model_" + name, C.byref(one), C.byref(I(n)), a, outs=(a,) if n else ())
    n = sizes["GetNStrmRatingTablePoints"]
    s, q = arr(D, n, -1.0), arr(D, n, -1.0)
    call("GetStrmRatingTable", "IW_Model_GetStrmRatingTable", C.byref(one), C.byref(I(n)), s, q)
    n = sizes["GetStrmDiversionNRechargeZoneElems"]
    e, fr = arr(I, n, -1), arr(D, n, -1.0)
    call("GetStrmDiversionRechargeZoneElems", "IW_Model_GetStrmDiversionRechargeZoneElems", C.byref(one),
         C.byref(I(n)), e, fr)
    for name in ("GetReaches_ForStrmNodes", "GetStrmDiversionsExportNodes", "GetBypassExportNodes"):
        ids, res = arr(I, 1, 1), arr(I, 1, -1)
        call(name, "IW_Model_" + name, C.byref(one), ids, res, outs=(res,))
    for name in ("GetStrmInflows_AtSomeInflows", "GetStrmRequiredDiversions_AtSomeDiversions",
                 "GetStrmActualDiversions_AtSomeDiversions"):
        a = arr(D, 0, -1.0)
        call(f"{name}|none", "IW_Model_" + name, C.byref(I(0)), arr(I, 0, 1), C.byref(f1), a)
        for idx in (1, 99):
            ids, res = arr(I, 1, idx), arr(D, 1, -1.0)
            call(f"{name}|{idx}", "IW_Model_" + name, C.byref(one), ids, C.byref(f1), res, outs=(res,))
    for name in ("GetBypassRecoverableLossFactor", "GetBypassNonRecoverableLossFactor"):
        v = D(-1.0)
        call(name, "IW_Model_" + name, C.byref(one), C.byref(v), outs=(v,))
    up = I(-1)
    call("IsStrmUpstreamNode", "IW_Model_IsStrmUpstreamNode", C.byref(one), C.byref(I(2)), C.byref(up), outs=(up,))
    out["n_hyd"] = np.array(model.get_n_stream_hydrographs())
    if model.is_for_inquiry:        # stream hydrograph 1, as the library reads hydrographs for inquiry
        dates, _ = model.get_time_specs()
        b = C.create_string_buffer(dates[0].encode())
        e = C.create_string_buffer(dates[-1].encode())
        iv = C.create_string_buffer(b"1DAY")
        nt = 10
        rd, rv = arr(D, nt, -1.0), arr(D, nt, -1.0)
        unit, nout = I(-9), I(-9)
        call("GetHydrograph", "IW_Model_GetHydrograph", C.byref(I(model.get_location_type_id_streamhydobs())),
             C.byref(one), C.byref(one), C.byref(I(len(dates[0]))), b, e, C.byref(I(4)), iv, C.byref(f1),
             C.byref(f1), C.byref(I(nt)), rd, rv, C.byref(unit), C.byref(nout), outs=(unit, nout))
    bt = model.get_budget_type_ids()
    for name in ("stream_node", "stream_reach", "div_detail"):
        v = I(-1)
        call(f"budget_ncols|{name}", "IW_Model_GetBudget_NColumns", C.byref(I(bt[name])), C.byref(one), C.byref(v),
             outs=(v,))
    return out


@pytest.fixture(scope="module")
def no_streams(sample_source, tmp_path_factory):
    """The SampleModel without streams, run three days, then its stream calls loaded
    for simulation and for inquiry: (Run, {way: calls})."""
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp("no_streams"))
    m.set_end(END)
    remove_streams(m)
    run = m.run()
    inquiry = m.run_api(stream_calls, inquiry=True)     # first: the simulation load rewrites the outputs
    return run, {"sim": m.run_api(stream_calls), "inquiry": inquiry}


COUNTS = ("GetNStrmNodes", "GetNReaches", "GetNDiversions", "GetNBypasses", "GetStrmNInflows",
          "GetStrmDiversionDataNColumns", "GetStrmNUpstrmNodes", "GetNStrmRatingTablePoints", "GetReachNNodes",
          "GetReachNUpstrmReaches", "GetStrmDiversionNElems", "GetStrmDiversionNRechargeZoneElems", "n_hyd")

# what the library refuses about a model without streams, with the message
REFUSED = {"GetReachStrmNodes": "Streams are not defined to retrieve stream node IDs for a given reach!",
           **{f"GetStrm{k}Diversions_AtSomeDiversions|{i}": f"Diversion {i} is not simulated!"
              for k in ("Required", "Actual") for i in (1, 99)},
           **{f"GetStrmInflows_AtSomeInflows|{i}": "Stream inflow index is not in the model!" for i in (1, 99)}}


def test_model_simulates_without_streams(no_streams):
    """Three daily steps without a stream component: no diversions are required
    or delivered."""
    run, _ = no_streams
    assert run.n_steps == 3
    assert run["div_ids"].size == 0


@pytest.mark.parametrize("way", ["sim", "inquiry"])
def test_stream_calls_report_an_empty_network(no_streams, way):
    """Counts are zero; flows, factors and the reach, export node and upstream answers
    about node, reach, diversion or bypass 1 are zero; only the calls that must
    name something that is not there fail, with their message."""
    _, calls = no_streams
    rep = calls[way]
    for k in COUNTS:
        assert int(rep[k]) == 0, (way, k, rep[k])
    stats = {k[5:]: int(v) for k, v in rep.items() if k.startswith("stat|")}
    failed = {k for k, v in stats.items() if v != 0}
    assert failed == set(REFUSED), (way, sorted(failed ^ set(REFUSED)))
    for k, phrase in REFUSED.items():
        assert phrase in str(rep["msg|" + k]), (way, k, str(rep["msg|" + k]))
    for k in ("GetStrmFlow", "GetBypassRecoverableLossFactor", "GetBypassNonRecoverableLossFactor",
              "GetReaches_ForStrmNodes", "GetStrmDiversionsExportNodes", "IsStrmUpstreamNode"):
        assert np.all(rep[k] == 0), (way, k, rep[k])
    for k in REFUSED:
        if k.startswith("GetStrm"):
            assert np.all(rep[k] == 0), (way, k, rep[k])


def test_stream_budgets_and_hydrographs_without_streams(no_streams):
    """No stream budget has columns, and a stream hydrograph read for inquiry has no
    data (no error: there is nothing to read)."""
    _, calls = no_streams
    for way, rep in calls.items():
        for name in ("stream_node", "stream_reach", "div_detail"):
            assert int(rep[f"budget_ncols|{name}"]) == 0, (way, name)
    rep = calls["inquiry"]
    assert int(rep["stat|GetHydrograph"]) == 0
    assert int(rep["GetHydrograph#1"]) == 0          # no time steps returned


def diversion_flows(model):
    """Required and actual flows of diversions 1 and 5, then of 0, 6 and 99 (not
    simulated: the SampleModel has five), and the inflows of the first and last
    stream inflow, then of 0 and one past the last, after one step."""
    import ctypes as C
    model.advance_time()
    model.read_timeseries_data()
    model.simulate_for_one_timestep()
    out = {"n_inflows": np.array(model.get_n_stream_inflows())}
    n_in = int(out["n_inflows"])
    calls = [(f"GetStrm{k}Diversions_AtSomeDiversions", k, idx) for k in ("Required", "Actual")
             for idx in ((1, 5), (0,), (6,), (99,))]
    calls += [("GetStrmInflows_AtSomeInflows", "Inflow", idx) for idx in ((1, n_in), (0,), (n_in + 1,))]
    for name, kind, idx in calls:
        n = len(idx)
        ids, res, stat = (C.c_int * n)(*idx), (C.c_double * n)(), C.c_int(0)
        model._call(f"IW_Model_{name}", C.byref(C.c_int(n)), ids, C.byref(C.c_double(1.0)), res, C.byref(stat))
        key = f"{kind}|{'-'.join(map(str, idx))}"
        out[key] = np.array(res[:])
        out["stat|" + key] = np.array(stat.value)
        if stat.value:
            out["msg|" + key] = np.array(" ".join(model.get_last_message().split()))
    return out


def test_diversions_not_simulated_are_refused(sample_source, tmp_path_factory):
    """The SampleModel (with streams): diversions 1 and 5 are answered; 0, 6 and 99
    are refused, naming the diversion; so are stream inflows by index: the first
    and the last are answered, 0 and one past the last refused."""
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp("div_not_simulated"))
    m.set_end(END)
    rep = m.run_api(diversion_flows)
    for kind in ("Required", "Actual"):
        assert int(rep[f"stat|{kind}|1-5"]) == 0
        assert rep[f"{kind}|1-5"].shape == (2,)
        for i in (0, 6, 99):
            assert int(rep[f"stat|{kind}|{i}"]) == -1
            assert f"Diversion {i} is not simulated!" in str(rep[f"msg|{kind}|{i}"]), (kind, i)
    n = int(rep["n_inflows"])
    assert n > 0 and int(rep[f"stat|Inflow|1-{n}"]) == 0 and rep[f"Inflow|1-{n}"].shape == (2,)
    for i in (0, n + 1):
        assert int(rep[f"stat|Inflow|{i}"]) == -1
        assert "Stream inflow index is not in the model!" in str(rep[f"msg|Inflow|{i}"]), i
