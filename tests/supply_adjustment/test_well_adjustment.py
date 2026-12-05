"""Supply adjustment of well pumping (SupplyAdjustment.f90 AdjustPumping,
ReportPumpAdjustLimit and WouldAdjustPumping for wells).

The SampleModel adjusts element pumping; here its element pumps are written as
wells (iwfm_harness.groundwater.elem_pumps_to_wells: same columns, fractions,
destinations and adjustment columns), and pumping and diversions are adjusted
(KOPTDV 11) with a tolerance too tight to meet. Limited to two pumping passes per
time step (MXITERSP 2), a step solves at most once, once per diversion and twice
for the wells, and a step cut short by the limit is reported naming well
pumping.
"""
import pytest

from iwfm_harness import groundwater as gw

END = "09/30/1991_24:00"        # a water year


def _wells(mxitersp):
    def setup(m):
        gw.elem_pumps_to_wells(m)
        m.set_main("KOPTDV", "11")
        m.set_main("MXITERSP", mxitersp)
        m.set_main("STOPCSP", "1e-9")
    return setup


@pytest.fixture(scope="module")
def limited(scenarios):
    return scenarios.run("well_adjust_mxitersp2", _wells(2), end=END)


def test_well_passes_are_bounded(limited):
    """At most one solve, one pass per diversion and two well passes per step."""
    _, run = limited
    assert run["well_req"].shape[1] == 5 and run["elem_req"].size == 0
    solves = run.solves_per_step()
    assert 1 < solves.max() <= 1 + 5 + 2


def test_limit_reached_with_wells_is_reported(limited):
    """A step stopped by MXITERSP while the wells would still change says so, naming
    well pumping (not element pumping)."""
    _, run = limited
    logs = [" ".join(log.split()) for log in run.step_logs()]
    hits = [log for log in logs if "MXITERSP = 2" in log]
    assert hits, "no step reported the pumping adjustment limit"
    assert all("another adjustment would still change well pumping." in log for log in hits)
    assert not any("element pumping" in log for log in hits)
