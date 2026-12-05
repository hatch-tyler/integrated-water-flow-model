"""The library calls for groundwater storage change on a model that writes
neither the groundwater budget nor the groundwater zone budget (GWBUDFL and
ZBUDFL blank in GW_MAIN.dat), run for water year 1991.

The zone budget calls
are refused with a message, whether the model was loaded for simulation
(after its run, Class_GWZBudget.f90), for inquiry from its inputs or for
inquiry from the inquiry data file (Class_Model_ForInquiry.f90). The storage
change from the groundwater budget is refused by the model loaded from the
data file ('Groundwater budget is not part of the model output ...'); the
full model answers it with no values, as its groundwater component answers
every budget call without a budget file. The other budgets are still there.
The element pumps are written as wells: the model loaded from the data file
gives each well the elements it serves as the full model does.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw


def storage_calls(model):
    """Runs in the model's process (SampleModel.run_api)."""
    m = model
    if not m.is_for_inquiry:
        m.simulate_all()
    out = {}

    def rec(key, f):
        try:
            v = f()
            if hasattr(v, "select_dtypes"):
                v = v.select_dtypes("number")
            out[key] = np.asarray(v, dtype=float)
        except Exception as e:                                       # noqa: BLE001
            out["error|" + key] = np.array(" ".join(str(e).split()))

    bt, zt = m.get_budget_type_ids(), m.get_zbudget_type_ids()
    elems = np.asarray(m.get_element_ids())
    zones = np.asarray(m.get_subregions_by_element())
    zdef = ("horizontal", elems, np.ones_like(elems), zones)
    wy = dict(begin_date="10/01/1990_24:00", end_date="09/30/1991_24:00")
    rec("cumgw", lambda: m.get_budget_cumulative_gw_storage_change(1, **wy))
    rec("cumgw_annual", lambda: m.get_budget_annual_cumulative_gw_storage_change(1, **wy))
    rec("zcumgw", lambda: m.get_zbudget_cumulative_gw_storage_change(1, *zdef, **wy))
    rec("zcumgw_annual", lambda: m.get_zbudget_annual_cumulative_gw_storage_change(1, *zdef, **wy))
    rec("zgw_annual", lambda: m.get_zbudget_annual_flows(int(zt["gw"]), 1, *zdef, **wy))
    rec("stream_annual", lambda: m.get_budget_annual_flows(int(bt["stream_reach"]), 1, **wy))
    # the elements each well serves
    ids = [int(w) for w in m.get_well_ids()]
    served = np.zeros((len(ids), 400), dtype=int)
    for k, w in enumerate(ids):
        e = np.asarray(m.get_well_elements(w))
        served[k, :len(e)] = e
    out["well_ids"], out["well_elems"] = np.array(ids), served
    return out


@pytest.fixture(scope="module")
def runs(scenarios):
    m = scenarios.model("no_gw_budgets")
    m.set_end("09/30/1991_24:00")
    gw_main = m.sim / "GW" / "GW_MAIN.dat"
    h.set_tagged_value(gw_main, "GWBUDFL", "")
    h.set_tagged_value(gw_main, "ZBUDFL", "")
    gw.elem_pumps_to_wells(m, layers=(1,))
    sim = m.run_api(storage_calls, timeout=1800)
    assert not (m.dir / "Results" / "GW.hdf").exists() and not (m.dir / "Results" / "GW_ZBud.hdf").exists()
    return {"simulation": sim,
            "inquiry": m.run_api(storage_calls, inquiry=True, timeout=1200),
            "data_file": m.run_api(storage_calls, inquiry=True, keep_inquiry_data=True, timeout=1200)}


WAYS = ["simulation", "inquiry", "data_file"]


@pytest.mark.parametrize("way", WAYS)
@pytest.mark.parametrize("key", ["zcumgw", "zcumgw_annual", "zgw_annual"])
def test_zone_storage_change_is_refused(runs, way, key):
    r = runs[way]
    assert key not in r, (way, key)
    msg = str(r["error|" + key])
    assert re.search(r"not (part|found as part) of (the )?model output", msg), (way, key, msg)


@pytest.mark.parametrize("way", ["simulation", "inquiry"])
@pytest.mark.parametrize("key", ["cumgw", "cumgw_annual"])
def test_full_model_gives_no_storage_change(runs, way, key):
    """The groundwater component without its budget file answers with no values
    (Class_AppGW.f90, as for its other budget calls)."""
    r = runs[way]
    assert key in r, str(r.get("error|" + key))
    assert r[key].size == 0


@pytest.mark.parametrize("key,phrase", [
    ("cumgw", "Groundwater budget is not part of the model output to retrieve cumulative"),
    ("cumgw_annual", "Groundwater budget is not part of the model output to retrieve cumulative"),
    ("zcumgw", "Groundwater zone budget is not part of the model output!"),
    ("zcumgw_annual", "Groundwater zone budget is not part of the model output!"),
])
def test_data_file_model_names_the_missing_budget(runs, key, phrase):
    msg = str(runs["data_file"]["error|" + key])
    assert phrase in msg, msg


@pytest.mark.parametrize("way", WAYS)
def test_other_budgets_are_there(runs, way):
    r = runs[way]
    assert "stream_annual" in r, str(r.get("error|stream_annual"))
    assert r["stream_annual"].shape[0] == 1 and np.any(r["stream_annual"] != 0)


def test_well_elements_from_the_data_file(runs):
    """Wells serve the elements of their destination subregion; the model loaded
    from the inquiry data file lists the same elements (Model_ForInquiry
    GetWellElems)."""
    sim = runs["simulation"]
    assert sim["well_ids"].size > 0 and np.any(sim["well_elems"] > 0)
    for way in ("inquiry", "data_file"):
        np.testing.assert_array_equal(runs[way]["well_ids"], sim["well_ids"])
        np.testing.assert_array_equal(runs[way]["well_elems"], sim["well_elems"], err_msg=way)
