"""A model without a root zone, asked about its root zone through the library.

The SampleModel runs without a root zone once nothing needs one: no root zone
or unsaturated zone file, no pumping, no diversions (and so no bypasses with
diversion-defined rates), no irrigation fractions and no supply adjustment.
The library must then answer the root zone getters with empty or zero results
(or a message), never touch the root zone that is not there:

- the budget list has no root zone budgets; asked for a root zone budget's
  columns, titles, flows or time series it returns none;
- there are no ag crops, no ag or urban supply requirements (zero), no ag
  pumping depths to groundwater (-999) and nothing to compute for future
  demands;
- land use areas of a period are -999 (no root zone) both in the simulation
  model and in a model loaded for inquiry.
"""
import numpy as np
import pytest

import iwfm_harness as h

END = "10/03/1990_24:00"


def _blank(path, marker):
    """Empty the file name of the data line tagged ``marker`` (e.g. '/ PUMPFL')."""
    lines = h._read(path)
    hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and marker in l]
    assert len(hits) == 1, (path, marker, hits)
    lines[hits[0]] = "      " + lines[hits[0]][lines[hits[0]].index("/"):]
    h._write(path, lines)


def _without_root_zone(m):
    for marker in ("/ 5: ROOT ZONE", "/ 7: UNSAT", "/ 8: IRRIGATION", "/ 9: SUPPLY ADJ"):
        _blank(m.main, marker)
    m.set_main("KOPTDV", "00")
    _blank(m.sim / "GW" / "GW_MAIN.dat", "/ PUMPFL")
    for marker in ("/ DIVSPECFL", "/ DIVFL", "/ DIVDTLBUDFL", "/ BYPSPECFL"):
        _blank(m.sim / "Stream" / "Stream_MAIN.dat", marker)


def no_rz_calls(model):
    """Root zone calls on a model without a root zone (simulation: after the
    first step, then the rest of the run; inquiry: the calls that work there)."""
    import json
    with open("../api.json", encoding="utf-8") as f:
        inquiry = json.load(f)["inquiry"]
    out = {}

    def rec(key, call):
        try:
            v = call()
            if hasattr(v, "columns"):
                v = v.select_dtypes("number").to_numpy(float)
            out[key] = np.asarray(v, dtype=float)
        except Exception as e:
            out[key + "_err"] = np.array(str(e)[:400])

    lu = model.get_land_use_type_ids_2()
    if inquiry:
        rec("lua", lambda: model.get_land_use_areas_for_time_period(lu["urban"], 1, end_date="10/02/1990_24:00"))
        return out
    model.advance_time()
    model.read_timeseries_data()
    model.simulate_for_one_timestep()
    model.print_results()
    bt = model.get_budget_type_ids()
    blist = model.get_budget_list()
    out["budget_names"] = np.array([str(x) for x in blist["name"]])
    zlist = model.get_zbudget_list()
    out["zbudget_names"] = np.array([str(x) for x in zlist["name"]])
    for key in ("rootzone", "lwu"):
        rec(f"ncol_{key}", lambda: model.get_budget_n_columns(bt[key], 1))
        rec(f"titles_{key}", lambda: len(model.get_budget_column_titles(bt[key], 1)))
        rec(f"ts_{key}", lambda: model.get_budget_time_series(bt[key], 1, columns=[1],
                                                              begin_date="10/01/1990_24:00",
                                                              end_date="10/01/1990_24:00"))
        rec(f"mon_{key}", lambda: model.get_budget_monthly_average_flows(bt[key], 1, lu["general_ag"])[0])
        rec(f"ann_{key}", lambda: model.get_budget_annual_flows(bt[key], 1, lu["general_ag"]))
    rec("n_ag_crops", lambda: model.get_n_ag_crops())
    rec("req_ag", lambda: model.get_supply_requirement_ag_elements())
    rec("req_urban", lambda: model.get_supply_requirement_urban_subregions())
    elems = np.asarray(model.get_element_ids())
    zones = np.asarray(model.get_subregions_by_element())
    rec("depth_s", lambda: model.get_subregion_ag_pumping_average_depth_to_water())
    rec("depth_z", lambda: model.get_zone_ag_pumping_average_depth_to_water(elems, zones))
    rec("future", lambda: model.compute_future_water_demands("10/03/1990_24:00") or 0.0)
    rec("lua", lambda: model.get_land_use_areas_for_time_period(lu["urban"], 1, end_date="10/02/1990_24:00"))
    model.advance_state()
    while not model.is_end_of_simulation():
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
    return out


@pytest.fixture(scope="module")
def no_rz(sample_source, tmp_path_factory):
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp("no_root_zone"))
    m.set_end(END)
    _without_root_zone(m)
    return m, m.run_api(no_rz_calls), m.run_api(no_rz_calls, inquiry=True)


def _err(r, key):
    return str(r.get(f"{key}_err", ""))


def test_no_root_zone_budgets(no_rz):
    """The budget lists have no root zone budgets; root zone budget requests
    return nothing."""
    _, r, _ = no_rz
    names = " ".join(r["budget_names"]).lower() + " " + " ".join(r["zbudget_names"]).lower()
    assert "root zone" not in names and "land and water use" not in names, names
    assert "groundwater budget" in names
    for key in ("rootzone", "lwu"):
        assert int(r[f"ncol_{key}"]) == 0, key
        for what in ("titles", "ts", "mon", "ann"):
            k = f"{what}_{key}"
            assert f"{k}_err" in r or r[k].size == 0 or not r[k].any(), (k, r.get(k))


def test_no_crops_supply_requirements_or_future_demands(no_rz):
    _, r, _ = no_rz
    assert int(r["n_ag_crops"]) == 0
    assert "future_err" not in r, _err(r, "future")
    for k in ("req_ag", "req_urban"):       # (used to read the missing root zone: access violation)
        assert f"{k}_err" not in r, _err(r, k)
        assert r[k].size > 0 and not r[k].any(), (k, r[k])
    for k in ("depth_s", "depth_z"):         # no ag pumping: no depth (-999)
        assert f"{k}_err" not in r, _err(r, k)
        assert np.all(r[k] == -999.0), (k, r[k])


@pytest.mark.parametrize("mode", ("simulation", "inquiry"))
def test_land_use_areas_without_a_root_zone(no_rz, mode):
    """-999 at every element and time step (no root zone), in either model
    (the simulation model used to read the missing root zone: access
    violation)."""
    _, sim, inq = no_rz
    r = sim if mode == "simulation" else inq
    assert "lua_err" not in r, _err(r, "lua")
    assert r["lua"].size > 0 and np.all(r["lua"] == -999.0), r["lua"]
