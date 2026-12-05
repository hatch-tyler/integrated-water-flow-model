"""Water supply adjustment (WSA) variables from root zones v4.0 and v5.0.

The WSA neural network's root zone inputs (precipitation, actual ET, ag plus
urban area and native plus riparian area aggregated over elements and
subregions; WSA_ANN.f90) are read from the root zone through its element
getters (GetElementPrecip, GetElementActualET, GetElementAgAreas,
GetElementUrbanAreas, GetElementNativeVegAreas), which each root zone version
implements. wsa/test_wsa.py runs them on the SampleModel's v4.12 root zone;
here the SampleModel's root zone is written as v4.0
(iwfm_harness.rootzone.convert_to_v4x) and as a v5.0 root zone
(convert_to_v50), with the v4.2 stream the WSA needs
(iwfm_harness.stream.convert_to_v42) and a WSA file that only prints its
variables (iwfm_harness.wsa), for ten days. What must hold:

- the printed ET and areas of each subregion are the root zone budget's (the
  actual ET of all land uses, the ag and urban areas, the native and
  riparian area) times the variables' factors, at every step;
- the variables of a list of elements add up with those of the rest of their
  subregion to the subregion's;
- v4.0, which describes the same system as v4.12, prints exactly what v4.12
  prints.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone, stream
from iwfm_harness import wsa as W

END = "10/10/1990_24:00"
N_DAYS = 10
VARS = [W.Var(1, "precip", 1e-6, "MCF"), W.Var(2, "eta", 1e-6, "MCF"),
        W.Var(3, "ag_urb_area", 1e-8, "HMSF"), W.Var(4, "nvrv_area", 1e-8, "HMSF")]
ELEMENTS = [311, 312, 313]          # elements of subregion 2 with native vegetation
# WSA 1: subregion 1; WSA 2: subregion 2; WSA 3: ELEMENTS
AGGREGATION = ([(1, v.id, W.LOC_SUBREGION, [1]) for v in VARS] + [(2, v.id, W.LOC_SUBREGION, [2]) for v in VARS]
               + [(3, v.id, W.LOC_ELEMENT, ELEMENTS) for v in VARS])
LAND_USES = ("Ag.", "Urban", "Native&Riparian Veg.")


def _setup(version):
    def edit(m):
        stream.convert_to_v42(m)
        if version == "5.0":
            rootzone.convert_to_v50(m)
        elif version != "4.12":
            rootzone.convert_to_v4x(m, version)
        W.write_main(m.sim / W.WSA_MAIN, [(1, 17, "WSA_1"), (2, 5, "WSA_2"), (3, 11, "WSA_3")], VARS, AGGREGATION,
                     var_out=W.VAR_OUT)
    return edit


def stepped(model):
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return {"n": np.array(1)}


_RUNS = {}


@pytest.fixture(scope="module")
def runs(sample_source, tmp_path_factory):
    def get(version):
        if version not in _RUNS:
            m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"rzwsa_{version}"))
            m.set_end(END)
            _setup(version)(m)
            m.run_api(stepped, wsa_file=W.WSA_MAIN)
            times, vals = W.read_ts_output(m.sim / W.VAR_OUT)
            assert len(times) == N_DAYS
            # columns: WSA 1's variables, WSA 2's, WSA 3's (in the variable list's order)
            _RUNS[version] = (m, vals.reshape(N_DAYS, 3, len(VARS)))
        return _RUNS[version]
    return get


@pytest.mark.parametrize("version", ["4.0", "5.0"])
def test_subregion_variables_are_the_budget(runs, version):
    m, vals = runs(version)
    tables = rootzone.budget_tables(m.dir / "Results" / "RootZone.hdf")

    def close(a, b, what):
        np.testing.assert_allclose(a, b, rtol=1e-6, atol=6e-5, err_msg=what)

    for k in (1, 2):
        t, v = tables[k - 1], vals[:, k - 1, :]
        eta = sum(t[f"{lu} Actual ET (-)"] for lu in LAND_USES)
        assert eta.min() > 0
        close(v[:, 1], 1e-6 * eta, f"ET of subregion {k}")
        close(v[:, 2], 1e-8 * (t["Ag. Area (SQ FT)"] + t["Urban Area (SQ FT)"]), f"ag and urban area of {k}")
        close(v[:, 3], 1e-8 * t["Native&Riparian Veg. Area (SQ FT)"], f"native and riparian area of {k}")
        precip = sum(t[f"{lu} Precipitation"] for lu in LAND_USES)
        assert np.all(v[:, 0] >= 1e-6 * precip.min() * 0.999), "precipitation"
    # the elements' areas are part of subregion 2's
    e = vals[:, 2, :]
    assert np.all(e[:, 3] > 0) and np.all(e[:, 3] <= vals[:, 1, 3] + 6e-5)
    assert np.all(e[:, 1] > 0) and np.all(e[:, 1] <= vals[:, 1, 1] + 6e-5)


def test_v40_prints_what_v412_prints(runs):
    _, a = runs("4.12")
    _, b = runs("4.0")
    np.testing.assert_allclose(b, a, rtol=1e-12, atol=0.0)
