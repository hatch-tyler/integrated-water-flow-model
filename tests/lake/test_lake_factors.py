"""Lake input conversion factors other than 1.0 (the SampleModel's are all 1.0).

- Maximum lake elevation file (Class_MaxLakeElevFile.f90 ReadTSData): the
  values read are multiplied by FACTHLMX. The SampleModel gives 285.0 ft with
  FACTHLMX 1.0; 142.5 with FACTHLMX 2.0 is the same maximum elevation (both
  numbers and the product are exact in binary), so every output must be
  identical. A factor applied the other way (divided) would give 71.25 ft, a
  maximum below the lake bed, and change the lake.
- Lake bed conductance time unit (LakeGWConnector.f90 ConvertTimeUnit): the
  conductance CLAKE is per TUNITK and is converted to the simulation's time
  step (1DAY) by the factor TimeIntervalConversion(1DAY, TUNITK). The
  SampleModel gives CLAKE 2.0 per 1day; 2.0/24 per 1hour is the same
  conductance (x 24), so the run must agree to round-off. The factor applied
  the other way (divided by 24) would make the conductance 576 times smaller
  and change the lake-groundwater flow.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw

END = "11/30/1990_24:00"
LAKE_MAIN = ("Lake", "Lake_MAIN.dat")
MAX_ELEV = ("Lake", "MaxLakeElev.dat")


def _replace_one(path, match, new):
    """Replace the one non-comment line whose fields start with ``match``."""
    lines = h._read(path)
    hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and l.split()[:len(match)] == match]
    assert len(hits) == 1, (path, match, hits)
    lines[hits[0]] = new
    h._write(path, lines)


def _max_elev_factor_2(m):
    path = m.sim.joinpath(*MAX_ELEV)
    assert h.get_tagged_value(path, "FACTHLMX") == "1.0"
    h.set_tagged_value(path, "FACTHLMX", "2.0")
    _replace_one(path, ["09/30/2100_24:00", "285.0"], "09/30/2100_24:00    142.5\n")


def _conductance_per_hour(m):
    path = m.sim.joinpath(*LAKE_MAIN)
    assert h.get_tagged_value(path, "TUNITK").lower() == "1day"
    h.set_tagged_value(path, "TUNITK", "1hour")
    # IL CLAKE DLAKE ICHLMX ICETLK ICPCPLK NAME: CLAKE 2.0 per day = 2/24 per hour
    _replace_one(path, ["1", "2.0", "1.0", "1", "7", "2", "Lake1"],
                 f"    1         {2.0 / 24!r}      1.0          1          7        2       Lake1\n")


@pytest.fixture(scope="module")
def base(scenarios):
    return scenarios.run("lake_fact_base", end=END)[0]


def test_max_lake_elevation_factor(scenarios, base):
    """FACTHLMX 2 with half the maximum elevation: identical outputs."""
    m = scenarios.run("lake_fact_maxelev", _max_elev_factor_2, end=END)[0]
    assert not h.output_differences(base.dir / "Results", m.dir / "Results")


def test_lake_conductance_time_unit(scenarios, base):
    """CLAKE per hour (TUNITK 1hour) equal to the SampleModel's per day: lake and
    groundwater budgets agree to round-off."""
    m = scenarios.run("lake_fact_tunitk", _conductance_per_hour, end=END)[0]
    diffs = gw.hdf_roundoff_differences(base.dir / "Results", m.dir / "Results",
                                        ["LakeBud.hdf", "GW.hdf"], rtol=1e-9)
    assert not diffs, "; ".join(diffs[:6])
