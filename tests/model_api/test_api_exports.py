"""Library calls not exercised elsewhere, each checked against an independent
source: the Fortran constants, the input files the harness wrote, another
library call or the stream node budget the model wrote.

- Type IDs (IWFM_Misc_Exports_C.f90): every land use, data unit, location,
  flow destination, supply and zone extent ID equals its f_i... constant in
  Package_Misc.f90 / ZBudget_Parameters.f90, the IDs of a group are distinct,
  and the calls returning several IDs agree with the single-ID calls.
- Messages: IW_LogLastMessage writes the last message to the log file.
- Wells (element pumps rewritten as wells by iwfm_harness.groundwater): IDs,
  coordinates, screens and the elements a well delivers to, for simulation and
  for inquiry (from the input files and from the inquiry data file).
- A parametric grid with one element: its configuration as written, and a
  model using it.
- Stream flows: the net inflows excluding diversions (and groundwater) against
  the stream node budget of every node.
- Supply adjustment: RestorePumpingToReadValues restores the required pumping
  of the pumping time series.
- IW_Model_ReadTSData_Overwrite: overwriting with the values just read changes
  nothing; other values are used.
- Transport: stepping with SimulateTransportForOneTimeStep reproduces
  SimulateAll.
- Future water demands: a diversion's demand at the current date is the
  demand of the elements it serves, and the run continues unchanged.

Tests marked xfail(strict=True) document Fortran bugs (see their reasons).
"""
import ctypes
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw

KERNEL = h.REPO / "SourceCode" / "IWFM-kernel"


# ----------------------------------------------------------------------
# type IDs
# ----------------------------------------------------------------------
def _fortran_constants():
    """{name: value} of the integer f_i... parameters of Package_Misc.f90 and
    ZBudget_Parameters.f90 (comments removed)."""
    out = {}
    for path in (KERNEL / "Package_Miscellaneous" / "Package_Misc.f90",
                 KERNEL / "Package_ZBudget" / "ZBudget_Parameters.f90"):
        for line in path.read_text(encoding="latin-1").splitlines():
            code = line.split("!", 1)[0]
            for name, value in re.findall(r"\b(f_i\w+)\s*=\s*(-?\d+)\b", code):
                out[name] = int(value)
    return out


# export -> the constants it returns, in argument order (the status follows)
GROUP_CALLS = {
    "IW_GetLandUseTypeIDs": ["f_iLandUse_Ag", "f_iLandUse_Urb", "f_iLandUse_NonPondedAg",
                             "f_iLandUse_Rice", "f_iLandUse_Refuge", "f_iLandUse_NVRV"],
    "IW_GetLandUseTypeIDs_1": ["f_iLandUse_Ag", "f_iLandUse_Urb", "f_iLandUse_NonPondedAg",
                               "f_iLandUse_Rice", "f_iLandUse_Refuge", "f_iLandUse_UrbIn",
                               "f_iLandUse_UrbOut", "f_iLandUse_NVRV"],
    "IW_GetLandUseTypeIDs_2": ["f_iLandUse_Ag", "f_iLandUse_Urb", "f_iLandUse_NonPondedAg",
                               "f_iLandUse_PondedAg", "f_iLandUse_Rice", "f_iLandUse_Refuge",
                               "f_iLandUse_UrbIn", "f_iLandUse_UrbOut", "f_iLandUse_NVRV"],
    "IW_GetDataUnitTypeIDs": ["f_iDataUnitType_Length", "f_iDataUnitType_Area",
                              "f_iDataUnitType_Volume"],
    "IW_GetLocationTypeIDs": ["f_iLocationType_Node", "f_iLocationType_Element",
                              "f_iLocationType_Subregion", "f_iLocationType_Zone",
                              "f_iLocationType_Lake", "f_iLocationType_StrmNode",
                              "f_iLocationType_StrmReach", "f_iLocationType_TileDrainObs",
                              "f_iLocationType_SmallWatershed", "f_iLocationType_GWHeadObs",
                              "f_iLocationType_StrmHydObs", "f_iLocationType_SubsidenceObs",
                              "f_iLocationType_StrmNodeBud"],
    "IW_GetFlowDestTypeIDs": ["f_iFlowDest_Outside", "f_iFlowDest_StrmNode", "f_iFlowDest_Element",
                              "f_iFlowDest_Lake", "f_iFlowDest_Subregion", "f_iFlowDest_GWElement",
                              "f_iFlowDest_ElementSet"],
    "IW_GetZoneExtentIDs": ["f_iZoneHorizontal", "f_iZoneVertical"],
}
GROUP_CALLS["IW_GetLocationTypeIDs_1"] = GROUP_CALLS["IW_GetLocationTypeIDs"] + [
    "f_iLocationType_Diversion", "f_iLocationType_Bypass"]

SINGLE_CALLS = {
    "IW_GetLandUseTypeID_GenAg": "f_iLandUse_Ag",
    "IW_GetLandUseTypeID_Urban": "f_iLandUse_Urb",
    "IW_GetLandUseTypeID_UrbIndoors": "f_iLandUse_UrbIn",
    "IW_GetLandUseTypeID_UrbOutdoors": "f_iLandUse_UrbOut",
    "IW_GetLandUseTypeID_NonPondedAg": "f_iLandUse_NonPondedAg",
    "IW_GetLandUseTypeID_PondedAg": "f_iLandUse_PondedAg",
    "IW_GetLandUseTypeID_Rice": "f_iLandUse_Rice",
    "IW_GetLandUseTypeID_Refuge": "f_iLandUse_Refuge",
    "IW_GetLandUseTypeID_NVRV": "f_iLandUse_NVRV",
    "IW_GetDataUnitTypeID_Length": "f_iDataUnitType_Length",
    "IW_GetDataUnitTypeID_Area": "f_iDataUnitType_Area",
    "IW_GetDataUnitTypeID_Volume": "f_iDataUnitType_Volume",
    "IW_GetLocationTypeID_Node": "f_iLocationType_Node",
    "IW_GetLocationTypeID_Element": "f_iLocationType_Element",
    "IW_GetLocationTypeID_Subregion": "f_iLocationType_Subregion",
    "IW_GetLocationTypeID_Zone": "f_iLocationType_Zone",
    "IW_GetLocationTypeID_Lake": "f_iLocationType_Lake",
    "IW_GetLocationTypeID_StrmNode": "f_iLocationType_StrmNode",
    "IW_GetLocationTypeID_StrmReach": "f_iLocationType_StrmReach",
    "IW_GetLocationTypeID_StrmHydObs": "f_iLocationType_StrmHydObs",
    "IW_GetLocationTypeID_StrmNodeBud": "f_iLocationType_StrmNodeBud",
    "IW_GetLocationTypeID_GWHeadObs": "f_iLocationType_GWHeadObs",
    "IW_GetLocationTypeID_SubsidenceObs": "f_iLocationType_SubsidenceObs",
    "IW_GetLocationTypeID_SmallWatershed": "f_iLocationType_SmallWatershed",
    "IW_GetLocationTypeID_TileDrain": "f_iLocationType_TileDrain",
    "IW_GetLocationTypeID_TileDrainObs": "f_iLocationType_TileDrainObs",
    "IW_GetLocationTypeID_Diversion": "f_iLocationType_Diversion",
    "IW_GetLocationTypeID_Bypass": "f_iLocationType_Bypass",
    "IW_GetFlowDestTypeID_Outside": "f_iFlowDest_Outside",
    "IW_GetFlowDestTypeID_StrmNode": "f_iFlowDest_StrmNode",
    "IW_GetFlowDestTypeID_Element": "f_iFlowDest_Element",
    "IW_GetFlowDestTypeID_Lake": "f_iFlowDest_Lake",
    "IW_GetFlowDestTypeID_Subregion": "f_iFlowDest_Subregion",
    "IW_GetFlowDestTypeID_GWElement": "f_iFlowDest_GWElement",
    "IW_GetFlowDestTypeID_ElementSet": "f_iFlowDest_ElementSet",
    "IW_GetSupplyTypeID_Diversion": "f_iSupply_Diversion",
    "IW_GetSupplyTypeID_Well": "f_iSupply_Well",
    "IW_GetSupplyTypeID_ElemPump": "f_iSupply_ElemPump",
    "IW_GetZoneExtentID_Horizontal": "f_iZoneHorizontal",
    "IW_GetZoneExtentID_Vertical": "f_iZoneVertical",
}


@pytest.fixture(scope="module")
def lib(sample_source):
    return ctypes.CDLL(str(h.library_path()))


def _ids(lib, name, n):
    """Call a library procedure with n integer outputs and a status."""
    values = [ctypes.c_int(-12345) for _ in range(n)]
    status = ctypes.c_int(-12345)
    getattr(lib, name)(*[ctypes.byref(v) for v in values], ctypes.byref(status))
    assert status.value == 0, name
    return [v.value for v in values]


def test_type_ids_are_the_fortran_constants(lib):
    const = _fortran_constants()
    bad = []
    for name, names in GROUP_CALLS.items():
        got = _ids(lib, name, len(names))
        expected = [const[c] for c in names]
        if got != expected:
            bad.append(f"{name}: {got} != {expected}")
        if len(set(got)) != len(got):
            bad.append(f"{name}: IDs not distinct {got}")
    for name, c in SINGLE_CALLS.items():
        got = _ids(lib, name, 1)[0]
        if got != const[c]:
            bad.append(f"{name}: {got} != {c} = {const[c]}")
    assert not bad, "\n".join(bad)


def test_supply_type_ids_are_distinct(lib):
    ids = [_ids(lib, f"IW_GetSupplyTypeID_{k}", 1)[0] for k in ("Diversion", "Well", "ElemPump")]
    assert len(set(ids)) == 3


# ----------------------------------------------------------------------
# messages and model slots
# ----------------------------------------------------------------------
def log_messages(model):
    """Two errors; only the second is logged with IW_LogLastMessage."""
    import ctypes
    out = {"model_id": np.array(model.model_id.value),
           "instantiated": np.array([model.is_model_instantiated(i) for i in range(0, 12)])}
    status = ctypes.c_int(0)
    model.dll.IW_Model_AdvanceTime(ctypes.byref(ctypes.c_int(99)), ctypes.byref(status))
    out["bad_id_status"] = np.array(status.value)
    out["bad_id_message"] = np.array(model.get_last_message())
    try:
        model.get_future_water_demand_for_diversion(int(model.get_diversion_ids()[0]), "10/05/1990_24:00")
        out["demand_raised"] = np.array(False)
    except Exception:
        out["demand_raised"] = np.array(True)
    out["demand_message"] = np.array(model.get_last_message())
    model.log_last_message()
    return out


@pytest.fixture(scope="module")
def messages(scenarios):
    m = scenarios.model("api_log_message")
    return m, m.run_api(log_messages)


def test_log_last_message_writes_the_last_message(messages):
    """An invalid model ID sets a message (not logged); asking for a future demand
    not computed sets another; IW_LogLastMessage writes the latter to the log."""
    m, r = messages
    assert int(r["bad_id_status"]) != 0
    assert "does not reference an active model" in str(r["bad_id_message"])
    assert bool(r["demand_raised"])
    assert "10/05/1990_24:00 have not been computed" in str(r["demand_message"])
    log = (m.dir / "runner.log").read_text(encoding="latin-1")
    assert "Future demands for 10/05/1990_24:00 have not been computed!" in log
    assert "does not reference an active model" not in log      # set, never logged


def test_model_instantiated_only_in_its_slot(messages):
    """IW_Model_IsModelInstantiated: the slot of the loaded model, and no other
    (slots are 1-10; others are never instantiated)."""
    _, r = messages
    slot = int(r["model_id"])
    expected = np.zeros(12, dtype=bool)
    expected[slot] = True
    np.testing.assert_array_equal(r["instantiated"], expected)


# ----------------------------------------------------------------------
# wells
# ----------------------------------------------------------------------
WELL_END = "10/02/1990_24:00"


def well_data(model):
    ids = np.asarray(model.get_well_ids())
    x, y = model.get_well_coordinates()
    top, bottom = model.get_well_perfs()
    n = [model.get_n_well_elements(int(w)) for w in ids]
    elems = np.zeros((len(ids), 400), dtype=int)
    for k, w in enumerate(ids):
        e = np.asarray(model.get_well_elements(int(w)))
        elems[k, :len(e)] = e
    return {"ids": ids, "x": np.asarray(x), "y": np.asarray(y), "top": np.asarray(top),
            "bottom": np.asarray(bottom), "n_elems": np.array(n), "elems": elems,
            "n_wells": np.array(model.get_n_wells())}


def well_data_inquiry(model):
    """The model loaded for inquiry reads the input files and writes the inquiry
    data file (Class_Model_ForInquiry.f90 PrintModelData); a second instance
    loaded for inquiry, keeping that file, is read from it (Model_ForInquiry)."""
    import ctypes

    def query(model):
        ids = np.asarray(model.get_well_ids())
        x, y = model.get_well_coordinates()
        top, bottom = model.get_well_perfs()
        n = []
        for k in range(len(ids)):      # IW_Model_GetWellNElems only: GetWellElems needs a valid count
            v, status = ctypes.c_int(-1), ctypes.c_int(0)
            model._call("IW_Model_GetWellNElems", ctypes.byref(ctypes.c_int(k + 1)), ctypes.byref(v),
                        ctypes.byref(status))
            n.append(v.value)
        return {"ids": ids, "x": np.asarray(x), "y": np.asarray(y), "top": np.asarray(top),
                "bottom": np.asarray(bottom), "n_elems": np.array(n)}

    out = {"full_" + k: v for k, v in query(model).items()}
    second = pywfm.IWFMModel("../Preprocessor/PreProcessor_MAIN.IN", "Simulation_Daily_MAIN.IN",
                             is_for_inquiry=1, delete_inquiry_data_file=False)
    out.update(query(second))
    second.kill()
    return out


@pytest.fixture(scope="module")
def wells(scenarios):
    """The element pumps rewritten as wells, screened in layer 1; run one day
    (inquiry reads the run's outputs). Returns (model, screens, expected
    served elements per well, inquiry record, simulation record)."""
    screens = {}

    def setup(m):
        screens.update(gw.elem_pumps_to_wells(m, layers=(1,)))

    m, _ = scenarios.run("api_wells", setup=setup, end=WELL_END)
    nl = len(gw.node_strata(m)[1][1])
    _, _, subregion = m.elements()
    eids = m.elements()[0]
    served = {}
    for f in gw.elem_pump_fields(m):
        typ, dest = int(f[4 + nl]), int(f[5 + nl])
        if typ == 4:                                      # a subregion: its elements
            served[int(f[0])] = sorted(int(e) for e in eids[subregion == dest])
        elif typ == 0:                                    # outside the model
            served[int(f[0])] = []
        else:
            raise ValueError(f"unexpected destination type {typ} in the SampleModel pumps")
    r = m.run_api(well_data_inquiry, inquiry=True)
    q_full = {k[5:]: v for k, v in r.items() if k.startswith("full_")}
    q = {k: v for k, v in r.items() if not k.startswith("full_")}
    s = m.run_api(well_data)            # opens the outputs again: after the inquiry
    return m, screens, served, (q_full, q), s


def _check_well_geometry(m, screens, r):
    geo = gw.element_geometry(m)
    ids = [int(w) for w in r["ids"]]
    assert ids == list(screens), (ids, list(screens))
    np.testing.assert_allclose(r["x"], [geo[w][1] for w in ids], rtol=1e-12)
    np.testing.assert_allclose(r["y"], [geo[w][2] for w in ids], rtol=1e-12)
    np.testing.assert_allclose(r["top"], [screens[w][0] for w in ids], rtol=1e-12)
    np.testing.assert_allclose(r["bottom"], [screens[w][1] for w in ids], rtol=1e-12)


def test_well_geometry_matches_well_file(wells):
    """Well IDs, coordinates (the element centroids the harness wrote) and screen
    top and bottom elevations, in a model loaded for simulation."""
    m, screens, _, _, s = wells
    assert int(s["n_wells"]) == len(screens)
    _check_well_geometry(m, screens, s)


def test_well_geometry_for_inquiry_from_input(wells):
    """The same, loaded for inquiry from the input files."""
    m, screens, _, (q_full, _), _ = wells
    _check_well_geometry(m, screens, q_full)


def test_well_geometry_for_inquiry_from_data_file(wells):
    """The same, loaded for inquiry from the inquiry data file."""
    m, screens, _, (_, q), _ = wells
    _check_well_geometry(m, screens, q)


def test_well_served_elements_for_inquiry_from_input(wells):
    _, _, served, (q_full, _), _ = wells
    assert [int(n) for n in q_full["n_elems"]] == [len(served[int(w)]) for w in q_full["ids"]]


def test_well_served_elements(wells):
    """A well delivering to a subregion serves its elements; one delivering
    outside the model serves none."""
    _, _, served, _, s = wells
    for k, w in enumerate(s["ids"]):
        exp = served[int(w)]
        assert int(s["n_elems"][k]) == len(exp), int(w)
        assert sorted(int(e) for e in s["elems"][k][:len(exp)]) == exp, int(w)
    assert any(served.values()) and not all(served.values())


def test_well_served_elements_for_inquiry_from_data_file(wells):
    _, _, served, (_, q), _ = wells
    assert [int(n) for n in q["n_elems"]] == [len(served[int(w)]) for w in q["ids"]]


# ----------------------------------------------------------------------
# parametric grid
# ----------------------------------------------------------------------
def _one_element_parametric_grid(m, dest="GW_MAIN.dat"):
    """Write the SampleModel's parametric grid (one node, same parameters
    everywhere) as four nodes around the model area forming one element, with the
    same parameters at every node, to GW/``dest``. Returns the node coordinates
    written (file units, before FX) and FX."""
    path = m.sim / "GW" / "GW_MAIN.dat"
    lines = h._read(path)
    data = h._data_lines(lines)
    i_ndp = next(i for i in data if re.search(r"/\s*NDP\b", lines[i]))
    i_nep = next(i for i in data if re.search(r"/\s*NEP\b", lines[i]))
    nodes = [i for i in data if i > i_nep][:2]          # node 1 (layer 1) and its layer 2 line
    first, second = lines[nodes[0]].split(), lines[nodes[1]].split()
    if first[0] != "1" or len(first) != 8 or len(second) != 5:
        raise ValueError(f"unexpected parametric node lines: {lines[nodes[0]]!r} {lines[nodes[1]]!r}")
    i_ngroup = next(i for i in data if re.search(r"/\s*NGROUP\b", lines[i]))
    fact = float(lines[data[data.index(i_ngroup) + 1]].split()[0])     # FX
    _, x, y = m.nodes()
    lo_x, hi_x = x.min() / fact - 1000.0, x.max() / fact + 1000.0
    lo_y, hi_y = y.min() / fact - 1000.0, y.max() / fact + 1000.0
    corners = [(lo_x, lo_y), (hi_x, lo_y), (hi_x, hi_y), (lo_x, hi_y)]   # counter-clockwise
    params1, params2 = "   ".join(first[3:]), "   ".join(second)
    rows = []
    for k, (cx, cy) in enumerate(corners, start=1):
        rows.append(f"    {k}   {cx:.3f}   {cy:.3f}   {params1}\n")
        rows.append(f"                                   {params2}\n")
    lines[i_ndp] = "     4                          / NDP\n"
    lines[i_nep] = "     1                          / NEP\n" + "     1     1     2     3     4\n"
    lines[nodes[0]] = "".join(rows)
    lines[nodes[1]] = ""
    h._write(m.sim / "GW" / dest, lines)
    return np.array(corners), fact


def parametric_grid(model):
    """The parametric grid calls read the groundwater main file again at each
    call: replace it, after the model is loaded, by the one-element version."""
    import os
    import shutil
    if os.path.exists("GW/GW_MAIN_1elem.dat"):
        shutil.copyfile("GW/GW_MAIN_1elem.dat", "GW/GW_MAIN.dat")
    x, y = model.get_parametric_node_coordinates(1)
    return {"n_grids": np.array(model.get_n_parametric_grids()),
            "n_nodes": np.array(model.get_n_parametric_nodes(1)),
            "n_elements": np.array(model.get_n_parametric_elements(1)),
            "vertices": np.asarray(model.get_parametric_element_vertices(1, 1)), "x": x, "y": y,
            "kh": model.get_parametric_aquifer_parameters(1)["horizontal_k"]}


def test_parametric_grid_element_as_written(scenarios):
    """Number of grids, nodes and elements, the element's vertices, the node
    coordinates (times FX) and the conductivity of a parametric grid with one
    element, as written in the groundwater main file."""
    m = scenarios.model("api_param_grid")
    corners, fact = _one_element_parametric_grid(m, "GW_MAIN_1elem.dat")
    r = m.run_api(parametric_grid)
    assert int(r["n_grids"]) == 1 and int(r["n_nodes"]) == 4 and int(r["n_elements"]) == 1
    np.testing.assert_array_equal(r["vertices"], [1, 2, 3, 4])
    np.testing.assert_allclose(r["x"], corners[:, 0] * fact, rtol=1e-12)
    np.testing.assert_allclose(r["y"], corners[:, 1] * fact, rtol=1e-12)
    np.testing.assert_allclose(r["kh"], 50.0, rtol=1e-12)


def aquifer_kh(model):
    return {"kh": np.asarray(model.get_aquifer_horizontal_k())}


def test_model_with_parametric_grid_elements_loads(scenarios):
    """The same grid used by the model: every node gets the parameters of the four
    parametric nodes, all equal, so the conductivity is 50 everywhere."""
    m = scenarios.model("api_param_grid_model")
    _one_element_parametric_grid(m)
    r = m.run_api(aquifer_kh)
    np.testing.assert_allclose(r["kh"], 50.0, rtol=1e-12)


# ----------------------------------------------------------------------
# stream flows against the stream node budget
# ----------------------------------------------------------------------
STREAM_MAIN = "Stream_MAIN.dat"
SHORT_END = "10/31/1990_24:00"


def _budget_all_stream_nodes(m, n_nodes):
    """List every stream node as a stream node budget node (NBUDR)."""
    path = m.sim / "Stream" / STREAM_MAIN
    lines = h._read(path)
    data = h._data_lines(lines)
    i = next(k for k in data if re.search(r"/\s*NBUDR\b", lines[k]))
    n_old = int(lines[i].split()[0])
    j = data.index(i)
    old = data[j + 2:j + 2 + n_old]                     # after STNDBUDFL
    lines[i] = f"     {n_nodes}                            / NBUDR\n"
    lines[old[0]] = "".join(f"       {k}\n" for k in range(1, n_nodes + 1))
    for k in old[1:]:
        lines[k] = ""
    h._write(path, lines)


def stream_flows(model):
    keys = ("exc", "exc_gw", "gain_gw", "bp_in", "bp_net", "evap", "wsa")
    out = {k: [] for k in keys}
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        out["exc"].append(model.get_stream_net_inflows_excluding_diversions())
        out["exc_gw"].append(model.get_stream_net_inflows_excluding_diversions_and_groundwater())
        out["gain_gw"].append(model.get_stream_gain_from_groundwater())
        out["bp_in"].append(model.get_stream_bypass_inflows())
        out["bp_net"].append(model.get_stream_net_bypass_inflows())
        out["evap"].append(model.get_stream_evaporation())
        out["wsa"].append(model.get_stream_water_supply_available())
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    out = {k: np.array(v) for k, v in out.items()}
    out["ids"] = np.asarray(model.get_stream_node_ids())
    out["inflow_ids"] = np.asarray(model.get_stream_inflow_ids())
    out["inflows"] = np.asarray(model.get_stream_inflows_at_some_locations("all"))
    return out


@pytest.fixture(scope="module")
def stream_run(scenarios):
    m = scenarios.model("api_stream_flows")
    m.set_end(SHORT_END)
    _budget_all_stream_nodes(m, 23)
    return m, m.run_api(stream_flows)


def test_stream_net_inflows_match_node_budget(stream_run):
    """At every stream node and step: the net inflow excluding diversions,
    less the net bypass inflow, is the node budget's tributary inflow, tile
    drains, groundwater return flow, runoff, return flow, spills, pond drains,
    gain from groundwater and lakes, less riparian ET; excluding groundwater as
    well removes the gain from groundwater; the net bypass inflow is the
    budget's by-pass flow with the opposite sign; the evaporation is the budget's."""
    import pywfm
    m, r = stream_run
    ids = [int(i) for i in r["ids"]]
    n = len(r["exc"])
    b = pywfm.IWFMBudget(str(m.dir / "Results" / "StrmNodeBud.hdf"))
    bad, checked = [], 0
    try:
        names = b.get_location_names()
        assert len(names) == len(ids)
        for loc, name in enumerate(names, start=1):
            k = ids.index(int(name.split()[-1]))
            v = b.get_values(loc).iloc[:n]
            gain = (v["Gain from GW_Inside Model (+)"] + v["Gain from GW_Outside Model (+)"]).to_numpy()
            comp = (v["Tributary Inflow (+)"] + v["Tile Drain (+)"] + v["GW Return Flow (+)"]
                    + v["Runoff (+)"] + v["Return Flow (+)"] + v["Diversion Spills (+)"]
                    + v["Pond Drain (+)"] + v["Gain from Lake (+)"] - v["Riparian ET (-)"]).to_numpy() + gain
            scale = 1e-9 * (np.abs(v["Upstream Inflow (+)"].to_numpy()) + np.abs(comp)) + 1e-6
            pairs = {"net inflow": (r["exc"][:, k] - r["bp_net"][:, k], comp),
                     "without groundwater": (r["exc_gw"][:, k] - r["bp_net"][:, k], comp - gain),
                     "gain from groundwater": (r["gain_gw"][:, k], gain),
                     # the budget's by-pass column is outflow less inflow
                     "net bypass": (-r["bp_net"][:, k], v["By-pass Flow (-)"].to_numpy()),
                     "evaporation": (r["evap"][:, k], v["Surface Evaporation (-)"].to_numpy())}
            for label, (api, bud) in pairs.items():
                err = np.abs(api - bud)
                checked += 1
                if np.any(err > scale):
                    i = int(np.argmax(err - scale))
                    bad.append(f"{name} {label} step {i + 1}: library {api[i]!r} vs budget {bud[i]!r}")
    finally:
        b.close_budget_file()
    assert not bad, "\n".join(bad[:10])
    assert checked == 5 * len(ids)
    # the SampleModel's bypasses leave nodes 13 and 17 and one enters node 22;
    # bypass inflows and outflows (inflows less net inflows) are not negative
    assert (r["bp_net"] < 0).any() and (r["bp_in"] > 0).any()
    assert np.all(r["bp_in"] >= 0) and np.all(r["bp_in"] - r["bp_net"] >= 0)


def test_stream_water_supply_available_without_wsa(stream_run):
    """The SampleModel has no water supply availability component: no node has a WSA."""
    _, r = stream_run
    assert r["wsa"].shape == r["exc"].shape and np.all(r["wsa"] == 0)


# ----------------------------------------------------------------------
# supply adjustment: restoring pumping
# ----------------------------------------------------------------------
def restore_pumping(model):
    keys = ("read", "adjusted", "restored", "actual")
    out = {k: [] for k in keys}
    while True:
        model.advance_time()
        model.read_timeseries_data()
        out["read"].append(model.get_pumping_required("element_pumps"))
        model.simulate_for_one_timestep()
        out["adjusted"].append(model.get_pumping_required("element_pumps"))
        model.restore_pumping_to_read_values()
        out["restored"].append(model.get_pumping_required("element_pumps"))
        out["actual"].append(model.get_pumping_actual("element_pumps"))
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return {k: np.array(v) for k, v in out.items()}


def test_restore_pumping_to_read_values(scenarios):
    """With the SampleModel's supply adjustment, the required pumping after a
    step differs from the pumping read; RestorePumpingToReadValues sets the
    required and actual pumping of every pumping (not injecting) pump back to
    the value read. October: all pumps of column 1 pump."""
    m = scenarios.model("api_restore_pumping")
    m.set_end(SHORT_END)
    r = m.run_api(restore_pumping)
    read, adjusted = r["read"], r["adjusted"]
    pumping = read <= 0
    assert pumping.any()
    assert np.any(adjusted[pumping] != read[pumping]), "supply adjustment changed nothing"
    np.testing.assert_array_equal(r["restored"][pumping], read[pumping])
    np.testing.assert_array_equal(r["actual"][pumping], read[pumping])
    np.testing.assert_array_equal(r["restored"][~pumping], adjusted[~pumping])


# ----------------------------------------------------------------------
# overwriting time series data
# ----------------------------------------------------------------------
def overwrite_run(model):
    """Step, reading the time series with IW_Model_ReadTSData_Overwrite when
    ../overwrite.npz exists (stream inflows and diversions per step), and
    record the inflows and required diversions just after reading."""
    import os
    ow = dict(np.load("../overwrite.npz")) if os.path.exists("../overwrite.npz") else None
    inflow_ids = [int(i) for i in model.get_stream_inflow_ids()]
    div_ids = [int(i) for i in model.get_diversion_ids()]
    inflows, divs = [], []
    step = 0
    while True:
        model.advance_time()
        if ow is None:
            model.read_timeseries_data()
        else:
            model.read_timeseries_data_overwrite(stream_inflow_ids=inflow_ids,
                                                 stream_inflows=ow["inflows"][step],
                                                 diversion_ids=div_ids, diversions=ow["divs"][step])
        inflows.append(np.asarray(model.get_stream_inflows_at_some_locations("all"), dtype=float))
        divs.append(model.get_stream_required_diversions())
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        step += 1
        if model.is_end_of_simulation():
            break
    return {"inflows": np.array(inflows), "divs": np.array(divs)}


@pytest.fixture(scope="module")
def overwrite_reference(scenarios):
    m = scenarios.model("api_overwrite_ref")
    m.set_end(SHORT_END)
    return m, m.run_api(overwrite_run)


def _overwrite(scenarios, name, inflows, divs):
    m = scenarios.model(name)
    m.set_end(SHORT_END)
    np.savez(m.dir / "overwrite.npz", inflows=inflows, divs=divs)
    return m, m.run_api(overwrite_run)


def test_overwrite_with_values_read_changes_nothing(scenarios, overwrite_reference):
    """Overwriting every stream inflow and diversion with the values the model
    reads gives the same run. (A diversion overwritten with its total splits it
    by its normalized fractions; the SampleModel's fractions sum to 1, so the
    split is the same to round-off.)"""
    ref, rr = overwrite_reference
    m, r = _overwrite(scenarios, "api_overwrite_same", rr["inflows"], rr["divs"])
    np.testing.assert_array_equal(r["inflows"], rr["inflows"])
    np.testing.assert_allclose(r["divs"], rr["divs"], rtol=1e-14)
    diffs = gw.hdf_roundoff_differences(ref.dir / "Results", m.dir / "Results",
                                        ["StrmBud.hdf", "StrmNodeBud.hdf", "GW.hdf", "RootZone.hdf",
                                         "DiverDetail.hdf", "LWU.hdf"], rtol=1e-10)
    assert not diffs, "\n".join(diffs[:10])


def test_overwrite_uses_the_values_given(scenarios, overwrite_reference):
    """Doubled stream inflows and halved diversions are what the model then holds,
    and the stream budget changes."""
    ref, rr = overwrite_reference
    inflows, divs = 2.0 * rr["inflows"], 0.5 * rr["divs"]
    m, r = _overwrite(scenarios, "api_overwrite_changed", inflows, divs)
    np.testing.assert_array_equal(r["inflows"], inflows)
    np.testing.assert_allclose(r["divs"], divs, rtol=1e-12)
    assert gw.hdf_roundoff_differences(ref.dir / "Results", m.dir / "Results", ["StrmBud.hdf"], rtol=1e-6)


# ----------------------------------------------------------------------
# transport
# ----------------------------------------------------------------------
def _with_transport(m):
    """The SampleModel's solute transport case 2, simulated together with flow
    (COUPLOPT 1) and printed every step, with enough parcels for its 20 sources
    to release one each a day over their 30 years (fewer release none: a fatal
    error)."""
    lines = h._read(m.main)
    i = next(k for k, line in enumerate(lines) if "/13:" in line and not h._is_comment(line))
    lines[i] = "     Transport\\Case2\\TransportMain.dat              " + lines[i][lines[i].index("/13:"):]
    h._write(m.main, lines)
    h.set_tagged_value(m.sim / "Transport" / "Case2" / "TransportCommonData.dat", "COUPLOPT", "1")
    h.set_tagged_value(m.sim / "Transport" / "Case2" / "LagrangianSoluteTransport.dat", "NTSKIP", "1")
    h.set_tagged_value(m.sim / "Transport" / "Case2" / "LagrangianSoluteTransport.dat", "NUMPAR", "250000")


def transport_stepped(model, transport=True):
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        if transport:
            model.simulate_transport_for_one_time_step()
        if model.is_end_of_simulation():
            break
    return {}


def transport_flow_only(model):
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return {}


def transport_all(model):
    model.simulate_all()
    return {}


def _transport_rows(m):
    path = m.dir / "Results" / "SoluteTranspResults.out"
    return [line.split()[0] for line in path.read_text(encoding="latin-1").splitlines()
            if re.match(r"\d\d/\d\d/\d{4}_\d\d:\d\d", line)]


def test_transport_step_matches_simulate_all(scenarios):
    """SimulateAll simulates transport after each flow step; stepping with
    SimulateTransportForOneTimeStep in the same place gives identical outputs,
    with one transport output row per day, and without it there are none."""
    runs = {}
    for name, func in (("stepped", transport_stepped), ("all", transport_all),
                       ("flow_only", transport_flow_only)):
        m = scenarios.model(f"api_transport_{name}")
        m.set_end(SHORT_END)
        _with_transport(m)
        m.run_api(func)
        runs[name] = m
    diffs = h.output_differences(runs["stepped"].dir / "Results", runs["all"].dir / "Results")
    assert not diffs, "\n".join(diffs[:20])
    assert len(_transport_rows(runs["stepped"])) == 31
    assert _transport_rows(runs["flow_only"]) == []


# ----------------------------------------------------------------------
# future water demands
# ----------------------------------------------------------------------
FUTURE_BDT = "06/30/1991_24:00"    # start in summer: ag demands


def future_demands(model):
    """At step 10: compute future demands for a few days, read the
    demand of every diversion at the current date, then simulate the step and
    record the element demands (supply requirements) and what the expected
    value needs."""
    out = {}
    div_ids = [int(x) for x in model.get_diversion_ids()]
    for step in range(1, 11):
        model.advance_time()
        model.read_timeseries_data()
        if step == 10:
            date = model.get_current_date_and_time()
            model.compute_future_water_demands(model.increment_time(date, "1DAY", 3))
            out["future"] = np.array([model.get_future_water_demand_for_diversion(d, date) for d in div_ids])
            out["purpose"] = np.asarray(model.get_diversion_purpose())
            model.simulate_for_one_timestep()
            out["ag"] = np.asarray(model.get_supply_requirement_ag_elements(), dtype=float)
            out["urb"] = np.asarray(model.get_supply_requirement_urban_elements(), dtype=float)
            out["elems"] = np.array([np.pad(np.asarray(model.get_stream_diversion_elements(d), dtype=int),
                                            (0, 400))[:400] for d in div_ids])
            out["elem_ids"] = np.asarray(model.get_element_ids())
            return out
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()


def _expected_diversion_demands(model, r):
    """Package_Model GetFutureWaterDemand_ForDiversion, independently: each
    served element's ag, urban or ag + urban demand (by the diversion's purpose:
    10, 01 or 11) shared equally among the diversions of the same purpose serving
    it, summed, and divided by the delivery fraction of the diversion."""
    purpose = [int(p) for p in r["purpose"]]
    elem_index = {int(e): k for k, e in enumerate(r["elem_ids"])}
    served = [set(int(e) for e in row if e > 0) for row in r["elems"]]
    delivery = [d.components[-1][1] / sum(f for _, f in d.components) for d in model.diversions()]
    out = []
    for i, p in enumerate(purpose):
        tot = 0.0
        for e in served[i]:
            n = sum(1 for j, q in enumerate(purpose) if q == p and e in served[j])
            k = elem_index[e]
            demand = {10: r["ag"][k], 1: r["urb"][k]}.get(p, r["ag"][k] + r["urb"][k])
            tot += demand / n
        out.append(tot / delivery[i])
    return np.array(out)


def _future_model(scenarios, name):
    m = scenarios.model(name)
    m.set_main("BDT", FUTURE_BDT)
    m.set_end("09/30/1991_24:00")
    return m


def test_future_demand_of_a_diversion_is_its_elements_demand(scenarios):
    """The future demand of each diversion at the current date (computed from the
    same state as the step) is the demand of the elements it serves, as the step
    computes them; the SampleModel's urban diversions (1, 2) and the rice
    diversion (5) have demands."""
    m = _future_model(scenarios, "api_future_demand")
    r = m.run_api(future_demands)
    expected = _expected_diversion_demands(m, r)
    np.testing.assert_allclose(r["future"], expected, rtol=1e-12)
    assert r["future"][0] > 0 and r["future"][1] > 0 and r["future"][4] > 0


def _set_diversion_irig_frac_column(m, div_id, column):
    """ICFSIRIG (second to last field) of one diversion in DiverSpecs.dat."""
    lines = h._read(m.diversion_spec_file)
    data = h._data_lines(lines)
    n = int(lines[data[0]].split()[0])
    for i in data[1:1 + n]:
        nums, rest = h._numbers(lines[i])
        if int(nums[0]) == div_id:
            nums[-2] = str(column)
            lines[i] = "    " + "    ".join(nums + rest) + "\n"
    h._write(m.diversion_spec_file, lines)


def test_future_demand_follows_each_diversions_purpose(scenarios):
    """Diversion 1 made an ag diversion (irrigation fraction column 2, as the ag
    diversions): diversion 2 still serves urban demand only."""
    m = _future_model(scenarios, "api_future_demand_purpose")
    _set_diversion_irig_frac_column(m, 1, 2)
    r = m.run_api(future_demands)
    assert [int(p) for p in r["purpose"]][:2] == [10, 1]
    expected = _expected_diversion_demands(m, r)
    np.testing.assert_allclose(r["future"], expected, rtol=1e-12)


def future_then_continue(model):
    for step in range(1, 11):
        model.advance_time()
        model.read_timeseries_data()
        if step == 3:
            date = model.get_current_date_and_time()
            model.compute_future_water_demands(model.increment_time(date, "1DAY", 3))
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return {}


def test_run_continues_after_future_demands(scenarios):
    """ComputeFutureWaterDemands rewinds the time series files to the current
    step; the run then continues as if it had not been called."""
    end = "10/10/1990_24:00"
    a = scenarios.model("api_future_continue")
    a.set_end(end)
    a.run_api(future_then_continue)
    b = scenarios.model("api_future_continue_ref")
    b.set_end(end)
    b.run_api(transport_flow_only)
    diffs = h.output_differences(a.dir / "Results", b.dir / "Results")
    assert not diffs, "\n".join(diffs[:20])
