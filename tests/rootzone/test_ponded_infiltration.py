"""A pond on ponded crops captures the rain that would run off.

PondedLUMoistureRouter (UnsatZoneOps.f90): when the soil of a ponded crop is
below total porosity, the SCS runoff of the rain is first held by the pond, up
to the ponding depth, and infiltrates; only the rest runs off.

The SampleModel's ponded crops (rice and refuges, subregion 2, soil at field
capacity, well below total porosity) are given no irrigation period, so no
water is applied to them, and either no ponding depth or 0.12 in (0.01 ft),
more than a day's runoff in the fall. On the first day, from the same state,
the ponded run has no ag runoff in subregion 2 and the runoff of the run
without ponds infiltrates instead: the infiltration is larger by exactly that
runoff. (Catches the pond's capture left out: the runoff would be the same.)
"""
import numpy as np
import pytest

from iwfm_harness import rootzone

END = "10/05/1990_24:00"
POND_DEPTH_IN = 0.12


def _setup(depth_in):
    def setup(m):
        rz = m.sim / "RootZone"
        never = rootzone.add_monthly_column(rz / "IrigPeriod.dat", "NCOLIP", {})
        rootzone.set_ponded_columns(m, "IRIGPERIOD", [never] * len(rootzone.PONDED_CODES))
        col = rootzone.add_monthly_column(rz / "PondedAg" / "PondDepth.dat", "NCOLPND",
                                          {k: depth_in for k in range(1, 13)})
        rootzone.set_ponded_columns(m, "PONDDEPTH", [col] * len(rootzone.PONDED_CODES))
    return setup


@pytest.fixture(scope="module")
def runs(scenarios):
    return {d: rootzone.budget_tables(scenarios.run(f"pondcap_{d:g}", setup=_setup(d), end=END)[0].dir
                                      / "Results" / "RootZone.hdf")[1]
            for d in (0.0, POND_DEPTH_IN)}


def test_pond_holds_the_runoff_and_it_infiltrates(runs):
    dry, pond = runs[0.0], runs[POND_DEPTH_IN]
    np.testing.assert_array_equal(dry["Ag. Precipitation"][:1], pond["Ag. Precipitation"][:1])
    assert not dry["Ag. Prime Applied Water"].any() and not pond["Ag. Prime Applied Water"].any()
    runoff = dry["Ag. Runoff"][0]
    assert runoff > 0
    assert pond["Ag. Runoff"][0] == 0.0
    gained = pond["Ag. Infiltration (+)"][0] - dry["Ag. Infiltration (+)"][0]
    assert gained == pytest.approx(runoff, rel=1e-10)
