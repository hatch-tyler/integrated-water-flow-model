"""Future water demands (IW_Model_ComputeFutureWaterDemands) on root zones
v4.0 and v5.0 with the optional time series files.

Computing future demands simulates the root zone ahead on a copy and then
rewinds every time series file the root zone reads to the current time step
(RewindTSInputFilesToTimeStamp of the root zone and of each land use class).
test_rootzone_v40_v50_api.py does this with the root zone files of the
SampleModel; here the root zone also reads a generic moisture file, an ag
water supply requirement file and an irrigation target soil moisture file
(v4.0 also a minimum percolation factor file), written with
iwfm_harness.rootzone_inputs, so their rewinding is used too. What must hold:
the run with future demands computed on its second day writes every output
the run without them writes.
"""
import json

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone
from iwfm_harness import rootzone_inputs as ri
from test_rootzone_v40_v50_api import stepped

END = "10/10/1990_24:00"
RATE = 0.0005


def _v40(m):
    rootzone.set_generic_moisture(m, RATE)          # before converting (v4.12 main file)
    rootzone.convert_to_v4x(m, "4.0")
    rz = m.sim / "RootZone"
    ri.write_monthly_file(rz / "AgDemand.dat", [1000.0], "NDMAG", "FACTDMAG")
    ri.set_entry(rz / "RootZone_MAIN.dat", "AGWDFL", "RootZone\\AgDemand.dat")
    ri.set_nonponded_table(m, "DEMAND", [1, 0])
    ri.write_constant_file(rz / "NonPondedAg" / "Target.dat", [1.0], "NCOLTSM", None)
    ri.set_nonponded_file_table(m, "TRGSMFL", "RootZone\\NonPondedAg\\Target.dat", [1, 1])
    ri.write_constant_file(rz / "NonPondedAg" / "MinPerc.dat", [0.1], "NCOLDPF", None)
    ri.set_nonponded_file_table(m, "DPFL", "RootZone\\NonPondedAg\\MinPerc.dat", [1, 1])


def _v50(m):
    rootzone.convert_to_v50(m)
    ri.set_v50_generic_moisture(m, RATE)
    ri.write_monthly_file(ri.v50_file(m, "AgDemand.dat"), (3.1e6, 6.2e6), "NCOLDM", "FACTDM")
    ri.set_entry(ri.v50_file(m, "Ag_MAIN.dat"), "AGWDFL", "RootZone\\v50\\AgDemand.dat")
    ri.set_v50_ag_supply_table(m, ["1  1  1  1", "2  0  1  1"])
    ri.write_constant_file(ri.v50_file(m, "Target.dat"), [1.0], "NCOLTSM", None)
    ri.set_v50_ag_file_table(m, "TRGSMFL", "RootZone\\v50\\Target.dat", ["0  1  1  1"])


SETUPS = {"4.0": _v40, "5.0": _v50}


@pytest.mark.parametrize("version", sorted(SETUPS))
def test_future_demands_with_optional_files_leave_the_run_unchanged(sample_source, tmp_path_factory, version):
    runs = {}
    for name in ("ref", "future"):
        m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"rzfut_{version}_{name}"))
        m.set_end(END)
        SETUPS[version](m)
        if name == "future":
            (m.dir / "future.json").write_text(json.dumps(dict(
                step=2, end="10/08/1990_24:00", dates=["10/03/1990_24:00", "10/06/1990_24:00"])))
        runs[name] = (m, m.run_api(stepped))
    future = runs["future"][1]["future"]
    assert future.shape[0] == 2 and np.all(future >= 0)
    diffs = h.output_differences(runs["ref"][0].dir / "Results", runs["future"][0].dir / "Results")
    assert not diffs, diffs[:20]
    # the optional files were read: generic moisture is the land uses' other inflow
    t = rootzone.budget_tables(runs["ref"][0].dir / "Results" / "RootZone.hdf")[-1]
    assert t["Urban Other Inflow (+)"].min() > 0
