"""Root zones v4.0, v4.01 and v5.0 in a simulation that does not track dates.

options/test_time_not_tracked.py runs the SampleModel (root zone v4.12)
without dates (BDT a number; iwfm_harness.timesteps) and requires what the
dated run simulates. The root zone budget and Z-Budget files of each version
are set up by the version's own code (RootZoneBudRawFile_New,
LWUseBudRawFile_New, the crop budgets of v4.0 and the Z-Budget files of
v4.01 and v5.0), whose time stamps differ without dates. Here the
SampleModel's root zone is written as v4.0 (with budgets of every crop),
v4.01 and v5.0 (iwfm_harness.rootzone) and run for ten days with and without
dates. What must hold: the root zone and land and water use budgets, the crop
budgets and the Z-Budgets of the undated run hold the dated run's data.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone, timesteps as ts

N_DAYS = 10
END = "10/10/1990_24:00"
# the v5.0 root zone's own time series files (convert_to_v50)
V50_FILES = {f"RootZone/v50/{name}": ("NSP", "NFQ")
             for name in ("AgElemArea.dat", "CropSubregionArea.dat", "UrbanArea.dat", "NVRVArea.dat",
                          "UrbanDemand.dat")}
VERSIONS = ("4.0", "4.01", "5.0")


def _dated(version):
    def edit(m):
        ts.set_text_inputs(m)
        if version == "5.0":
            rootzone.convert_to_v50(m)
        else:
            rootzone.convert_to_v4x(m, version)
        if version == "4.0":
            rootzone.set_budget_crops(m)
    return edit


def _undated(version):
    def edit(m):
        _dated(version)(m)
        files = dict(ts.TS_FILES)
        if version == "5.0":
            files.update(V50_FILES)
        ts.set_not_tracked(m, n_days=N_DAYS, ts_files=files)
    return edit


@pytest.mark.parametrize("version", VERSIONS)
def test_undated_root_zone_budgets_equal_dated(scenarios, version):
    a, _ = scenarios.run(f"rzund_dated_{version}", _dated(version), end=END)
    b, run = scenarios.run(f"rzund_undated_{version}", _undated(version), end=END)
    assert run.n_steps == N_DAYS
    names = [p.name for p in sorted((a.dir / "Results").glob("*.hdf"))]
    expected = {"RootZone.hdf", "LWU.hdf"}
    expected |= {"RootZone_ZBud.hdf", "LWU_ZBud.hdf"} if version != "4.0" else {"RZBud_NP_Crops.hdf",
                                                                                "LWU_P_Crops.hdf"}
    assert expected <= set(names), names
    assert names == [p.name for p in sorted((b.dir / "Results").glob("*.hdf"))]
    diffs = [d for d in h.output_differences(a.dir / "Results", b.dir / "Results")
             if d.split(":")[0].endswith(".hdf")]
    assert not diffs, "; ".join(diffs[:6])
