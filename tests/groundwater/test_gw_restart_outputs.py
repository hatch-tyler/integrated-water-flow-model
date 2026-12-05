"""Restarting a run whose groundwater outputs differ from the SampleModel's.

On a restart (RESTART 1) the groundwater component reopens its outputs and
prints the restored state as their initial values (Class_AppGW.f90 and
GWHydrograph.f90 ReprintInitialValues; Class_BaseAppSubsidence.f90
ReprintInitialValues). Here the run has no all-heads, cell velocity or TecPlot
head/velocity outputs, prints depths to groundwater rather than heads
(IHTPFLAG 0), and does print subsidence for TecPlot (TPSOUTFL). The run is
split after its third day (ISTRT 1, then RESTART 1): the second part must end
in the state of the uninterrupted run and the TecPlot subsidence file must
restart with the subsidence of the third day.
"""
import shutil

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, outputs as out

MID = "10/03/1990_24:00"
END = "10/06/1990_24:00"
GW_MAIN = "GW/GW_MAIN.dat"
FINALS = ["FinalGWHeads.out", "FinalSubsidence.out", "FinalLakeElev.out"]


def _outputs(m):
    for tag in ("VELOUTFL", "GWALLOUTFL", "HTPOUTFL", "VTPOUTFL"):
        gw.set_entry(m.sim / GW_MAIN, tag, "")
    gw.set_entry(m.sim / GW_MAIN, "IHTPFLAG", "0")
    gw.set_entry(m.sim / gw.SUBS, "TPSOUTFL", r"..\Results\TecPlotSubs.out")


@pytest.fixture(scope="module")
def full(scenarios):
    return scenarios.run("gwr_full", _outputs, end=END)[0]


@pytest.fixture(scope="module")
def restarted(scenarios):
    m = scenarios.model("gwr_split")
    _outputs(m)
    m.set_end(MID)
    m.set_main("ISTRT", 1)
    m.run()
    shutil.copytree(m.dir / "Results", m.dir / "Results_part1")
    m.set_end(END)
    m.set_main("ISTRT", 0)
    m.set_main("RESTART", 1)
    m.run()
    return m


def _zones(path):
    """{time stamp: text of the zone} of a TecPlot file, in file order."""
    text = (path).read_text(encoding="latin-1")
    zones = {}
    for block in text.split('ZONE T="')[1:]:
        zones[block[:16]] = block
    return zones


def test_restart_ends_in_the_uninterrupted_state(full, restarted):
    """The restarted run ends in the uninterrupted run's state and writes none of
    the outputs left out."""
    for name in FINALS:
        np.testing.assert_array_equal(out.final_state(restarted.dir / "Results" / name),
                                      out.final_state(full.dir / "Results" / name), err_msg=name)
    for name in ("GWVelocities.out", "GWHeadAll.out", "TecPlotGW.out", "TecPlotGWVelocities.out"):
        assert not (restarted.dir / "Results" / name).exists(), name


def test_tecplot_subsidence_restarts_from_the_stored_state(full, restarted):
    """The uninterrupted file has the initial subsidence and six days; the
    restarted one starts at the restart time step (the third day) and then has
    the last three days as the uninterrupted run prints them."""
    z_full = _zones(full.dir / "Results" / "TecPlotSubs.out")
    z_rst = _zones(restarted.dir / "Results" / "TecPlotSubs.out")
    assert list(z_full) == ["09/30/1990_24:00"] + [f"10/0{d}/1990_24:00" for d in range(1, 7)], list(z_full)
    assert list(z_rst) == [f"10/0{d}/1990_24:00" for d in range(3, 7)], list(z_rst)
    for t in list(z_rst)[1:]:
        assert z_rst[t] == z_full[t], t
