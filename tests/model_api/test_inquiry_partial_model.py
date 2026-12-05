"""The calls the model loaded from its inquiry data file answers from the
data file, and the ones it refuses.

A model loaded for inquiry from IW_ModelData_ForInquiry.bin (see
test_inquiry_data_file.py) builds only the grid, the stratigraphy and the
static stream and lake data; groundwater, root zone and the stream's
simulation data are not read. Package_Model then answers locations, IDs and
names from the data file (Model_ForInquiry) and refuses what only a full model
has: with a message that the model is instantiated only partially (tile drain
IDs and nodes, average depth to groundwater, ag crops, supply requirements,
shortages and purposes, bypasses), that the value cannot be retrieved when the
model is instantiated for inquiry (the stream flows of the time step) or that
it is only available for simulation (pumping, the heads pumping is split with,
diversion data). The same calls on the model loaded for inquiry from the
inputs are all answered (flows of the time step are zero: nothing is
simulated), except the diversion data values asked for with a wrong number of
columns and a hydrograph asked for into arrays of one value, which the library
refuses (both models) rather than write past the arrays.

Before, tile drain IDs were returned uninitialised (the groundwater component
isn't built), supply purposes crashed the caller (an access violation in the
stream component's unbuilt diversion data), and stream hydrograph IDs
(test_inquiry_data_file.py) were read from the stream component instead of the
data file.
"""
import numpy as np
import pytest

from iwfm_harness.reports import report_differences

PARTIAL = "Model is instantiated only partially."


def partial_report(model):
    """Locations, IDs and names the model reports, and the calls it refuses
    (error|<call>: the message)."""
    out = {}

    def rec(key, f):
        try:
            v = f()
        except Exception as e:      # recorded: compared between the two models
            out["error|" + key] = np.array(" ".join(f"{type(e).__name__}: {e}".split()))
            return None
        if isinstance(v, tuple):
            for i, x in enumerate(v):
                out[f"{key}#{i}"] = np.asarray(x)
        elif isinstance(v, dict):
            out[key + "|keys"] = np.array([str(k) for k in v])
            out[key] = np.array([str(x) for x in v.values()])
        elif hasattr(v, "to_numpy"):
            out[key] = np.asarray(v.to_numpy()).astype(str)
        else:
            v = np.asarray(v)
            out[key] = np.char.strip(v.astype(str)) if v.dtype.kind in "US" else v
        return v

    m = model
    rec("n_tile_drains", m.get_n_tile_drains)
    rec("tile_drain_ids", m.get_tile_drain_ids)
    rec("tile_drain_nodes", m.get_tile_drain_nodes)
    rec("n_wells", m.get_n_wells)
    rec("well_ids", m.get_well_ids)
    rec("n_elem_pumps", m.get_n_element_pumps)
    rec("elem_pump_ids", m.get_element_pump_ids)
    n_div = rec("n_diversions", m.get_n_diversions)
    ids = rec("diversion_ids", m.get_diversion_ids)
    rec("diversion_locations", m.get_stream_diversion_locations)
    for d in (list(ids)[:2] + list(ids)[-1:]) if n_div else []:
        rec(f"diversion_n_elems|{d}", lambda: m.get_stream_diversion_n_elements(int(d)))
        rec(f"diversion_elems|{d}", lambda: m.get_stream_diversion_elements(int(d)))
    rec("n_bypasses", m.get_n_bypasses)
    rec("n_hydrograph_types", m.get_n_hydrograph_types)
    loc = m.get_location_type_ids()
    for name in ("subregion", "streamreach", "gwheadobs", "streamhydobs", "subsidenceobs"):
        rec(f"names|{name}", lambda: m._get_names(loc[name]))
    rec("n_ag_crops", m.get_n_ag_crops)
    rec("subregion_depth_to_gw", m.get_subregion_ag_pumping_average_depth_to_water)
    elems = np.asarray(m.get_element_ids())
    rec("zone_depth_to_gw", lambda: m.get_zone_ag_pumping_average_depth_to_water(
        elems, np.asarray(m.get_subregions_by_element())))
    rec("supply_requirement_ag", m.get_supply_requirement_ag_elements)
    rec("supply_requirement_urban", m.get_supply_requirement_urban_subregions)
    rec("shortage_diversions", m.get_ag_diversion_supply_shortage_at_origin)
    rec("diversion_purpose", m.get_diversion_purpose)

    # the flows of the time step, pumping and diversion data, called directly
    # (stream node arrays, a conversion factor of 1)
    import ctypes
    from ctypes import byref, c_double, c_int

    def x(key, name, *args):
        def f():
            stat = c_int(-12345)
            m._call(name, *args, byref(stat))
            if stat.value != 0:
                raise RuntimeError(m.get_last_message())
            return [np.asarray(a[:]) for a in args if isinstance(a, ctypes.Array)][-1]
        rec("x|" + key, f)

    ns = m.get_n_stream_nodes()
    one = byref(c_double(1.0))
    for key in ("TributaryInflows", "RainfallRunoff", "ReturnFlows", "PondDrains", "TileDrains",
                "RiparianETs", "Evap", "GainFromGW", "GainFromLakes", "NetBypassInflows",
                "BypassInflows", "NetInflows_ExcDivsInflows", "NetInflows_ExcDivsInflowsGW"):
        x(key, "IW_Model_GetStrm" + key, byref(c_int(ns)), one, (c_double * ns)())
    nd = len(ids) if n_div else 0
    divs = (c_int * max(nd, 1))(*range(1, nd + 1))
    for key in ("RequiredDiversions_AtSomeDiversions", "ActualDiversions_AtSomeDiversions"):
        x(key, "IW_Model_GetStrm" + key, byref(c_int(nd)), divs, one, (c_double * max(nd, 1))())
    x("DiversionDataValues", "IW_Model_GetStrmDiversionDataValues", byref(c_int(nd)), (c_double * max(nd, 1))())
    npump = m.get_n_element_pumps()
    pump_type = c_int(m.get_supply_type_id_elempump())
    for key in ("PumpingActual", "PumpingRequired"):
        x(key, "IW_Model_Get" + key, byref(pump_type), byref(c_int(npump)), (c_double * npump)())
    nn, nl = m.get_n_nodes(), m.get_n_layers()
    x("PumpingDistributionHeads", "IW_Model_GetPumpingDistributionHeads", byref(c_int(nn)), byref(c_int(nl)),
      byref(c_int(0)), (c_double * (nn * nl))())
    rec("gwheads_layer1", lambda: m.get_gwheads_foralayer(1, "10/01/1990_24:00", "12/31/1990_24:00"))

    # counts, IDs and names of every location type, called directly
    types = {}
    for name in ("Subregion", "Lake", "StrmReach", "StrmNode", "StrmHydObs", "StrmNodeBud", "GWHeadObs",
                 "SubsidenceObs", "SmallWatershed", "TileDrain", "TileDrainObs", "Diversion", "Bypass"):
        v, st = c_int(0), c_int(0)
        getattr(m.dll, "IW_GetLocationTypeID_" + name)(byref(v), byref(st))
        types[name] = v.value
    types.update(Well=19, ElemPump=20)      # f_iLocationType_Well and _ElemPump (Package_Misc.f90): no export
    for name, t in types.items():
        n, st = c_int(-1), c_int(-1)
        m._call("IW_Model_GetNLocations", byref(c_int(t)), byref(n), byref(st))
        out[f"nloc|{name}"] = np.array([n.value, st.value])
        if n.value == 0:      # asked for one ID anyway: refused, not written past
            x(f"locids_one|{name}", "IW_Model_GetLocationIDs", byref(c_int(t)), byref(c_int(1)), (c_int * 1)())
        else:
            x(f"locids|{name}", "IW_Model_GetLocationIDs", byref(c_int(t)), byref(n), (c_int * n.value)())
            buf, locs = ctypes.create_string_buffer(300 * n.value), (c_int * n.value)()

            def names(t=t, n=n, buf=buf, locs=locs):
                stat = c_int(-12345)
                m._call("IW_Model_GetNames", byref(c_int(t)), byref(n), locs, byref(c_int(len(buf))), buf,
                        byref(stat))
                if stat.value != 0:
                    raise RuntimeError(m.get_last_message())
                raw = buf.raw.decode("latin-1")
                ends = list(locs[1:]) + [len(raw.rstrip(chr(0)).rstrip()) + 1]
                return np.array([raw[a - 1:b - 1].strip() for a, b in zip(locs, ends)])
            rec(f"allnames|{name}", names)
    # a hydrograph asked for into arrays of one value
    t = int(loc["gwheadobs"])
    b16 = [ctypes.create_string_buffer(d.encode(), 16) for d in ("10/01/1990_24:00", "12/31/1990_24:00")]
    x("hydrograph_one_value", "IW_Model_GetHydrograph", byref(c_int(t)), byref(c_int(1)), byref(c_int(1)),
      byref(c_int(16)), *b16, byref(c_int(4)), ctypes.create_string_buffer(b"1DAY", 4), one, one,
      byref(c_int(1)), (c_double * 1)(), (c_double * 1)(), byref(c_int(0)), byref(c_int(0)))
    return out


@pytest.fixture(scope="module")
def both(scenarios):
    """(inquiry from the inputs, inquiry from the data file) of a three-month run."""
    m = scenarios.run("partial_3mon", end="12/31/1990_24:00")[0]
    a = m.run_api(partial_report, inquiry=True)
    b = m.run_api(partial_report, inquiry=True, keep_inquiry_data=True)
    return a, b


def _errors(d, all_calls=False):
    """{call: message} of the calls refused (without the location IDs asked for
    one location of a type with none, see test_location_counts_ids_and_names)."""
    return {k[len("error|"):]: str(v) for k, v in d.items()
            if k.startswith("error|") and (all_calls or not k.startswith("error|x|locids_one|"))}


PARTIAL_REFUSED = {"tile_drain_ids", "tile_drain_nodes", "n_ag_crops", "subregion_depth_to_gw",
                   "zone_depth_to_gw", "supply_requirement_ag", "supply_requirement_urban",
                   "shortage_diversions", "diversion_purpose", "n_bypasses"}
SIMULATION_ONLY = {"x|PumpingActual", "x|PumpingRequired", "x|PumpingDistributionHeads",
                   "x|DiversionDataValues"}
STREAM_FLOWS = {"x|" + k for k in ("TributaryInflows", "RainfallRunoff", "ReturnFlows", "PondDrains",
                                   "TileDrains", "RiparianETs", "Evap", "GainFromGW", "GainFromLakes",
                                   "NetBypassInflows", "BypassInflows", "NetInflows_ExcDivsInflows",
                                   "NetInflows_ExcDivsInflowsGW", "RequiredDiversions_AtSomeDiversions",
                                   "ActualDiversions_AtSomeDiversions")}


def test_model_from_inputs_answers_every_call(both):
    """Loaded for inquiry from the inputs, the model answers every call; the
    flows of the time step are zero. Diversion data values asked for with one
    column per diversion (the file has more) are refused."""
    a, _ = both
    errors = _errors(a)
    assert set(errors) == {"x|DiversionDataValues", "x|hydrograph_one_value"}, errors
    assert "Number of columns does not match the diversion data file!" in errors["x|DiversionDataValues"]
    assert "Hydrograph does not fit in the arrays provided!" in errors["x|hydrograph_one_value"]
    for k in STREAM_FLOWS:
        assert np.all(a[k] == 0), k


def test_partial_model_refuses_what_only_a_full_model_has(both):
    """Loaded from the data file, the model refuses each call that needs a
    component it doesn't build, saying why."""
    _, b = both
    errors = _errors(b)
    expected = PARTIAL_REFUSED | SIMULATION_ONLY | STREAM_FLOWS | {"x|hydrograph_one_value"}
    assert set(errors) == expected, sorted(set(errors) ^ expected)
    assert "Hydrograph does not fit in the arrays provided!" in errors["x|hydrograph_one_value"]
    for k in PARTIAL_REFUSED:
        assert PARTIAL in errors[k], (k, errors[k])
    for k in SIMULATION_ONLY:
        assert "only available from a model instantiated for simulation!" in errors[k], (k, errors[k])
    for k in STREAM_FLOWS:
        assert "cannot be retrieved from the model when it is instantiated for inquiry!" in errors[k], (k, errors[k])
    # the message names the flow asked for (net bypass inflows said "gain from lakes" in pywfm 1.0.0rc1,
    # which calls the wrong procedure; here the procedure is called directly)
    assert "Net bypass inflows" in errors["x|NetBypassInflows"]


def test_partial_model_answers_what_the_full_model_answers(both):
    """Everything the model from the data file answers is what the model from
    the inputs answers: well, element pump and diversion IDs, diversion
    locations and the elements each serves, names of every named location type
    and groundwater heads read from the head output."""
    a, b = both
    answered = sorted(k for k in b if not k.startswith("error|") and k != "allnames|Lake")
    assert set(answered) <= set(a), sorted(set(answered) - set(a))
    for k in ("well_ids", "elem_pump_ids", "diversion_ids", "diversion_locations", "diversion_elems|1",
              "names|gwheadobs", "names|streamhydobs", "names|subregion", "gwheads_layer1#1"):
        assert k in answered, (k, _errors(b).get(k))
    bad = report_differences(a, b, answered)
    assert not bad, "\n".join(bad[:20])


NOT_LISTED = {"TileDrain", "Bypass", "Well", "ElemPump"}


def test_location_counts_ids_and_names(both):
    """IW_Model_GetNLocations, _GetLocationIDs and _GetNames for every location
    type: the same from both models, as many IDs (and names) as locations. Tile
    drains, bypasses, wells and element pumps are not listed by location type
    (they have calls of their own): zero locations, and asking for an ID of one
    is refused rather than reading an array that was never allocated."""
    a, b = both
    for d in (a, b):
        for k in [k for k in d if k.startswith("nloc|")]:
            name = k[5:]
            n, stat = (int(v) for v in d[k])
            assert stat == 0, k
            if name in NOT_LISTED:
                assert n == 0, k
                err = _errors(d, all_calls=True).get(f"x|locids_one|{name}", "")
                assert "Number of locations does not match the model!" in err, (name, err)
            else:
                assert n > 0 and d[f"x|locids|{name}"].size == n, k
                assert d[f"allnames|{name}"].size == n, k
    keys = sorted(k for k in a if k.startswith(("nloc|", "x|locids|", "allnames|")) and k != "allnames|Lake")
    assert keys == sorted(k for k in b if k.startswith(("nloc|", "x|locids|", "allnames|")) and k != "allnames|Lake")
    bad = report_differences(a, b, keys)
    assert not bad, "\n".join(bad)
    np.testing.assert_array_equal(a["allnames|StrmNodeBud"], [str(i) for i in a["x|locids|StrmNodeBud"]])
    assert list(a["allnames|Diversion"])[:2] == ["UrbanDiversion1", "UrbanDiversion2"]


@pytest.mark.xfail(strict=True, reason="the inquiry data file keeps no lake names (they are read with the lake "
                                       "simulation data), so the model loaded from it returns blank names")
def test_partial_model_lake_names(both):
    a, b = both
    np.testing.assert_array_equal(b["allnames|Lake"], a["allnames|Lake"])

