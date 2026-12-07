"""The totals in the MXITERSP message (SupplyAdjustment.f90 ReportPumpAdjustLimit)
when the shortage is urban.

When supply adjustment stops at MXITERSP pumping passes while another pass
would still change pumping, the messages give the shortage and surplus left:
the number of demand locations short (surplus) by more than the tolerance and
their total, ag and urban together, in simulation volume units (cu.ft).

Here urban demand is 100 times the SampleModel's (FACTWU), pumping and
diversions are adjusted (KOPTDV 11) with a tolerance too tight to meet
(STOPCSP 1e-9) and two pumping passes (MXITERSP 2). In the first days of
October agricultural demand is met and the shortage is all urban: about 7e6
cu.ft a day, which the message must report as a positive total equal to the
land and water use budget's urban plus agricultural shortage of the day (the
budget is printed in cu.ft; the message has five significant digits). A total
that subtracted the urban shortage from the agricultural one would be
negative.
"""
import re

import numpy as np
import pytest

from iwfm_harness import groundwater as gw

END = "10/10/1990_24:00"
MSG = re.compile(r"Shortage at (\d+) demand locations \(total (\S+)\), surplus at (\d+) \(total (\S+)\)")


def _urban_heavy(m):
    m.set_main("KOPTDV", "11")
    m.set_main("MXITERSP", "2")
    m.set_main("STOPCSP", "1e-9")
    gw.set_entry(m.sim / "RootZone" / "Urban" / "PerCapWaterUse.dat", "FACTWU", "4356000000.0")


@pytest.fixture(scope="module")
def urban(scenarios):
    return scenarios.run("urban_shortage_mxitersp2", _urban_heavy, end=END)


def _lwu_shortage(model):
    import pywfm
    b = pywfm.IWFMBudget(str(model.dir / "Results" / "LWU.hdf"))
    try:
        df = b.get_values(len(b.get_location_names()))     # entire model area
        return (df["Ag. Shortage (=)"].to_numpy(dtype=float),
                df["Urban Shortage (=)"].to_numpy(dtype=float))
    finally:
        b.close_budget_file()


def test_urban_shortage_total_is_reported(urban):
    m, run = urban
    ag, urb = _lwu_shortage(m)
    logs = [" ".join(log.split()) for log in run.step_logs()]
    assert len(logs) == len(urb)
    checked = 0
    for k, log in enumerate(logs):
        hit = MSG.search(log)
        if not hit:
            continue
        n_short, short, n_surplus, surplus = int(hit[1]), float(hit[2]), int(hit[3]), float(hit[4])
        assert short >= 0.0 and surplus >= 0.0, log[hit.start():hit.end()]
        if n_surplus == 0 and urb[k] > 1e6 and ag[k] >= 0.0:
            assert n_short > 0
            assert short == pytest.approx(ag[k] + urb[k], rel=1e-4), (k + 1, short, ag[k], urb[k])
            checked += 1
    assert checked >= 3, "no step stopped at MXITERSP with only an urban shortage"
    assert np.all(urb[:3] > 1e6) and np.all(np.abs(ag[:3]) < 1.0)
