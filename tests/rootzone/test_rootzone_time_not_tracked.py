"""Root zone budgets of a simulation that does not track dates, in the root
zone versions whose budget files options/test_time_not_tracked.py (v4.12, no
crop budgets) does not write.

The SampleModel's root zone written as v4.11 (Z-Budgets of v4.11's own
layout, Util_RootZone_v41 budget files) and as v4.12, each with root zone and
land and water use budgets of every crop (rootzone.set_budget_crops), is run
for ten days with dates and without them (iwfm_harness.timesteps: BDT a
number, every time series file reduced to its October 1990 record): the
undated run must write the same budget, crop budget and Z-Budget data as the
dated one.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import outputs, rootzone, timesteps as ts

N_DAYS = 10
END = "10/10/1990_24:00"
FILES = {"4.11": ("RootZone.hdf", "LWU.hdf", "RootZone_ZBud.hdf", "LWU_ZBud.hdf", "RZBud_NP_Crops.hdf",
                  "LWU_NP_Crops.hdf", "RZBud_P_Crops.hdf", "LWU_P_Crops.hdf"),
         "4.12": ("RZBud_NP_Crops.hdf", "LWU_NP_Crops.hdf", "RZBud_P_Crops.hdf", "LWU_P_Crops.hdf")}


def _setup(version, dated):
    def setup(m):
        ts.set_text_inputs(m)
        if version != "4.12":
            rootzone.convert_to_v4x(m, version)
        rootzone.set_budget_crops(m)
        if not dated:
            ts.set_not_tracked(m, n_days=N_DAYS)
    return setup


@pytest.mark.parametrize("version", sorted(FILES))
def test_undated_root_zone_budgets_equal_dated(scenarios, version):
    a = scenarios.run(f"rz_time_dated_{version}", _setup(version, True), end=END)[0].dir / "Results"
    b = scenarios.run(f"rz_time_undated_{version}", _setup(version, False), end=END)[0].dir / "Results"
    names = outputs.hdf_outputs(b)
    assert set(FILES[version]) <= set(names), names
    diffs = [d for d in h.output_differences(a, b) if d.split(":")[0].split("/")[0] in FILES[version]]
    assert not diffs, "\n".join(diffs[:20])
