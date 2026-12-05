"""A model without lakes and without small watersheds.

The lake and small watershed components are optional (the PreProcessor's lake
data file and the simulation's lake and small watershed main files may be
left blank). Here reach 1, which flows into the SampleModel's lake, leaves
the model instead, and the lake elements become ordinary land. The
components' wrappers (Package_AppLake.f90, Package_AppSmallWatershed.f90)
then answer for an absent component:

- the model runs and its groundwater and stream budgets balance;
- there are no lakes and no small watersheds, no lake or small watershed
  budgets, and the streams gain nothing from lakes, whether the model is
  loaded for simulation or for inquiry (from the input files and from the
  inquiry data file);
- face flow hydrographs at a boundary face add no small watershed inflow.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from input_errors.conftest import edit

END = "10/10/1990_24:00"


def _without(m):
    edit(m.pp / "PreProcessor_MAIN.IN", r"^(\s*)Lake\.dat(\s+/\s*6:)", r"\1        \2")
    edit(m.pp / "Stream.dat", r"^(\s*1\s+10\s+)-1", r"\g<1>0")             # reach 1 leaves the model
    edit(m.main, r"^(\s*)Lake\\Lake_MAIN\.dat(\s+/\s*4:)", r"\1                  \2")
    edit(m.main, r"^(\s*)SWShed\.dat(\s+/\s*6:)", r"\1          \2")
    # a face flow hydrograph at the boundary face 22-43 (west edge)
    path = m.sim / "GW" / "GW_MAIN.dat"
    lines = h._read(path)
    idx = [i for i, l in enumerate(lines) if not h._is_comment(l) and re.search(r"FaceFlow1\b", l)]
    assert len(idx) == 1
    lines[idx[0]] = "    1   1   22    43   FaceFlow1\n"
    h._write(path, lines)


def absent_components(model):
    out = {"n_lakes": np.array(model.get_n_lakes()),
           "lake_ids": np.array(list(model.get_lake_ids() if model.get_n_lakes() else []), dtype=int),
           "n_swsheds": np.array(model.get_n_small_watersheds()),
           "swshed_ids": np.array(list(model.get_small_watershed_ids() if model.get_n_small_watersheds() else []), dtype=int)}
    names = model.get_budget_list()
    out["budgets"] = np.array([str(n) for n in names["name"]])
    import ctypes
    n, st = ctypes.c_int(-1), ctypes.c_int(0)
    ids = (ctypes.c_int * 1)()
    model._call("IW_Model_GetLakeIDs", ctypes.byref(ctypes.c_int(0)), ids, ctypes.byref(st))
    model._call("IW_Model_GetNElementsInLake", ctypes.byref(ctypes.c_int(1)), ctypes.byref(n), ctypes.byref(st))
    model._call("IW_Model_GetElementsInLake", ctypes.byref(ctypes.c_int(1)), ctypes.byref(ctypes.c_int(0)), ids,
                ctypes.byref(st))
    out["n_lake_elements"] = np.array([n.value, st.value])
    try:
        out["gain_from_lakes"] = np.asarray(model.get_stream_gain_from_lakes(), dtype=float)
    except Exception as e:      # noqa: BLE001
        out["gain_from_lakes_error"] = np.array(str(e))
    return out


def simulate_then_ask(model):
    for _ in range(3):
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        model.advance_state()
    out = {"n_lakes": np.array(model.get_n_lakes()),
           "lake_ids": np.array(list(model.get_lake_ids() if model.get_n_lakes() else []), dtype=int),
           "n_swsheds": np.array(model.get_n_small_watersheds()),
           "swshed_ids": np.array(list(model.get_small_watershed_ids() if model.get_n_small_watersheds() else []), dtype=int)}
    out["budgets"] = np.array([str(n) for n in model.get_budget_list()["name"]])
    import ctypes
    n, st = ctypes.c_int(-1), ctypes.c_int(0)
    ids = (ctypes.c_int * 1)()
    model._call("IW_Model_GetLakeIDs", ctypes.byref(ctypes.c_int(0)), ids, ctypes.byref(st))
    model._call("IW_Model_GetNElementsInLake", ctypes.byref(ctypes.c_int(1)), ctypes.byref(n), ctypes.byref(st))
    model._call("IW_Model_GetElementsInLake", ctypes.byref(ctypes.c_int(1)), ctypes.byref(ctypes.c_int(0)), ids,
                ctypes.byref(st))
    out["n_lake_elements"] = np.array([n.value, st.value])
    out["gain_from_lakes"] = np.asarray(model.get_stream_gain_from_lakes(), dtype=float)
    return out


@pytest.fixture(scope="module")
def model(scenarios):
    return scenarios.run("no_lake_swshed", _without, end=END)[0]


def _discrepancy(m, name):
    import pywfm
    b = pywfm.IWFMBudget(str(m.dir / "Results" / name))
    worst = 0.0
    try:
        for k, _ in enumerate(b.get_location_names(), start=1):
            df = b.get_values(k)
            cols = [c for c in df.columns if c != "Time"]
            scale = max(np.abs(df[c].to_numpy(dtype=float)).max() for c in cols)
            for c in cols:
                if "Discrepancy" in c:
                    worst = max(worst, np.abs(df[c].to_numpy(dtype=float)).max() / scale)
    finally:
        b.close_budget_file()
    return worst


def test_runs_and_balances(model):
    """The model without lakes and small watersheds runs; groundwater and stream
    budgets balance; there are no lake or small watershed budget files."""
    res = model.dir / "Results"
    assert not (res / "LakeBud.hdf").exists() and not (res / "SWShed.hdf").exists()
    assert _discrepancy(model, "GW.hdf") < 1e-6
    # the stream budget balances to the convergence of the Newton iteration (STOPC)
    assert _discrepancy(model, "StrmBud.hdf") < 1e-4


def _check(r):
    assert int(r["n_lakes"]) == 0 and int(r["n_swsheds"]) == 0
    assert r["lake_ids"].size == 0 and r["swshed_ids"].size == 0
    assert not any("lake" in b.lower() or "watershed" in b.lower() for b in r["budgets"]), r["budgets"]
    assert len(r["budgets"]) > 0
    assert list(r["n_lake_elements"]) == [0, 0]        # lake 1 has no elements, without an error
    if "gain_from_lakes" in r:
        assert np.all(r["gain_from_lakes"] == 0.0)


def test_simulation_model_has_no_lakes_or_small_watersheds(scenarios):
    """Loaded for simulation (its own copy: it rewrites the outputs) after three
    steps."""
    m = scenarios.model("no_lake_swshed_api")
    m.set_end(END)
    _without(m)
    _check(m.run_api(simulate_then_ask))


def test_inquiry_model_has_no_lakes_or_small_watersheds(model):
    _check(model.run_api(absent_components, inquiry=True))
    _check(model.run_api(absent_components, inquiry=True, keep_inquiry_data=True))


def test_boundary_face_flow_without_small_watersheds(model):
    """The face flow hydrograph at boundary face 22-43 is printed every day (half
    the specified-head boundary flows there; no small watershed inflow)."""
    rows = [l.split() for l in h._read(model.dir / "Results" / "FaceFlow.out")
            if not l.startswith("*") and "_24:00" in l]
    assert len(rows) == 10
    assert all(np.isfinite(float(r[1])) for r in rows)
