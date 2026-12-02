"""Restarting a run: ISTRT 1 writes IW_Restart.bin (Simulation/) at every time
step; RESTART 1 continues from the time step stored there, and RESTART 2 starts
at BDT with the stored state as initial conditions.

The SampleModel runs 10/1990-11/1990 uninterrupted, and split in two: October
with ISTRT 1, then November with RESTART 1 (same BDT), or with RESTART 2 and
BDT = 10/31/1990_24:00. The restart file holds the state every component
carries from one time step to the next (heads and previous heads, storages,
subsidence, stream and lake states, soil moisture, unsaturated zone moisture,
small watershed storages), so November of a restarted run must be November of
the uninterrupted run:

- groundwater, stream, lake, small watershed and unsaturated zone results, the
  end of simulation files and every time series text output, exactly;
- root zone and land and water use results to round-off only: soil moisture is
  stored as moisture content (depth divided by root depth) and multiplied back
  on reading.

Writing the restart file must not change the run that writes it.
"""
import shutil

import numpy as np
import pytest

from iwfm_harness import outputs as out

BDT = "09/30/1990_24:00"
MID = "10/31/1990_24:00"
END = "11/30/1990_24:00"
N_SECOND = 30          # days in November
EXACT_HDF = ["GW.hdf", "GW_ZBud.hdf", "StrmBud.hdf", "StrmNodeBud.hdf", "LakeBud.hdf", "SWShed.hdf",
             "UnsatZoneBud.hdf", "DiverDetail.hdf", "RZBud_TO.hdf"]
ROUNDOFF_HDF = ["LWU.hdf", "LWU_TO.hdf", "LWU_ZBud.hdf", "RootZone_ZBud.hdf", "UnsatZone_ZBud.hdf"]


@pytest.fixture(scope="module")
def full(scenarios):
    return scenarios.run("opt_base_2mo", end=END)[0]


@pytest.fixture(scope="module")
def first_half(scenarios):
    """October with ISTRT 1; its results are kept in Results_part1 and its restart
    file in IW_Restart_1031.bin."""
    m = scenarios.model("opt_restart_first")
    m.set_end(MID)
    m.set_main("ISTRT", 1)
    run = m.run()
    shutil.copy(m.sim / "IW_Restart.bin", m.dir / "IW_Restart_1031.bin")
    return m, run


@pytest.fixture(scope="module")
def restarts(scenarios, first_half):
    """November restarted from the October restart file: {'restart1': RESTART 1,
    'restart2': RESTART 2 with BDT at the restart time step}, each (model, Run)."""
    first, _ = first_half
    runs = {}
    for kind in ("restart1", "restart2"):
        m = scenarios.model(f"opt_{kind}")
        shutil.copy(first.dir / "IW_Restart_1031.bin", m.sim / "IW_Restart.bin")
        m.set_end(END)
        if kind == "restart1":
            m.set_main("RESTART", 1)
        else:
            m.set_main("BDT", MID)
            m.set_main("RESTART", 2)
        runs[kind] = (m, m.run())
    return runs


@pytest.fixture(params=["restart1", "restart2"])
def restarted(request, restarts):
    return restarts[request.param]

def _tail(a, n):
    return a[a.shape[0] - n:]


def test_writing_restart_file_does_not_change_results(full, first_half):
    """October of the ISTRT 1 run equals October of the uninterrupted run, in every
    budget (the first 31 rows)."""
    first, run = first_half
    assert run.n_steps == 31
    assert (first.sim / "IW_Restart.bin").stat().st_size > 0
    bad = []
    for name in out.hdf_outputs(first.dir / "Results"):
        da = out.hdf_datasets(full.dir / "Results" / name)
        db = out.hdf_datasets(first.dir / "Results" / name)
        for k, vb in db.items():
            va = da[k]
            if va.shape != vb.shape:
                va = va[:vb.shape[0]]
            if not np.array_equal(va, vb):
                bad.append(f"{name}/{k}")
    assert not bad, "; ".join(bad[:6])


def test_restart_continues_after_the_stored_time_step(restarted):
    """The restarted run simulates 11/01 to 11/30, one time step at a time."""
    _, run = restarted
    assert run.n_steps == N_SECOND
    assert run["dates"][0] == "11/01/1990_24:00" and run["dates"][-1] == END


def test_final_states_match_uninterrupted_run(full, restarted):
    """End of simulation heads, lake elevations, soil and unsaturated zone moisture,
    small watershed storages and subsidence: identical files."""
    m, _ = restarted
    for name in ["FinalGWHeads.out", "FinalLakeElev.out", "FinalUnsatZoneMoist.out",
                 "FinalSWShed.out", "FinalSubsidence.out"]:
        assert (m.dir / "Results" / name).read_bytes() == (full.dir / "Results" / name).read_bytes(), name


@pytest.mark.parametrize("name", EXACT_HDF)
def test_budgets_match_uninterrupted_run(full, restarted, name):
    """Every value of the restarted run's budget equals the uninterrupted run's
    value for the same November time step."""
    m, _ = restarted
    da = out.hdf_datasets(full.dir / "Results" / name)
    db = out.hdf_datasets(m.dir / "Results" / name)
    bad = []
    for k, vb in db.items():
        va = da[k]
        if va.shape != vb.shape:
            va = _tail(va, vb.shape[0])
        if va.shape != vb.shape or not np.array_equal(va, vb):
            bad.append(k)
    assert not bad, f"{name}: " + "; ".join(bad[:6])


def _roundoff_differences(full, m, name):
    da = out.hdf_datasets(full.dir / "Results" / name)
    db = out.hdf_datasets(m.dir / "Results" / name)
    scale = max(np.abs(v).max() for v in da.values() if v.dtype.kind == "f" and v.size)
    bad = []
    for k, vb in db.items():
        va = da[k]
        if va.shape != vb.shape:
            va = _tail(va, vb.shape[0])
        if va.shape != vb.shape:
            bad.append(f"{k}: shape {va.shape} vs {vb.shape}")
        elif vb.dtype.kind == "f" and vb.size:
            err = np.abs(va - vb)
            if err.max() > 1e-12 * scale:
                i = np.unravel_index(int(np.argmax(err)), err.shape)
                bad.append(f"{k} at {i}: {va[i]!r} vs {vb[i]!r}")
    return bad


@pytest.mark.parametrize("name", ROUNDOFF_HDF)
def test_land_use_budgets_match_to_roundoff(full, restarted, name):
    """Root zone flows and storages by land use, to 1e-12 of the largest value in
    the file (moisture goes through content and back)."""
    m, _ = restarted
    bad = _roundoff_differences(full, m, name)
    assert not bad, f"{name}: " + "; ".join(bad[:6])


def test_root_zone_budget_matches_after_restart_from_bdt(full, restarts):
    """RESTART 2 recomputes the regional moisture storage from the restored soil
    moisture before the first time step: RootZone.hdf matches to round-off."""
    m, _ = restarts["restart2"]
    bad = _roundoff_differences(full, m, "RootZone.hdf")
    assert not bad, "; ".join(bad[:6])


def test_root_zone_budget_matches_after_restart_from_last_step(full, restarts):
    """RESTART 1: RootZone.hdf of November equals the uninterrupted run's to
    round-off, including the beginning storage of the first restarted step."""
    m, _ = restarts["restart1"]
    bad = _roundoff_differences(full, m, "RootZone.hdf")
    assert not bad, "; ".join(bad[:6])


SUBSIDENCE_REASON = (
    "after a restart the subsidence hydrograph's first row (the restart time step) "
    "prints zero subsidence: it is printed when the subsidence component is created "
    "(Class_AppSubsidence_v40.f90:303), before the restart data are read, and "
    "AppGW%ReprintInitialValues (Class_AppGW.f90:4051-4076) reprints only the head "
    "hydrographs; the rows after it are right")


def test_time_series_outputs_match_uninterrupted_run(full, restarted):
    """Every time-stamped row of every text output (hydrographs, heads at all
    nodes, velocities, pumping, boundary and face flows) equals the uninterrupted
    run's row with the same time stamp, including the restart time step's initial
    heads; the subsidence hydrograph's first row is checked separately."""
    m, _ = restarted
    bad = []
    for name in out.text_outputs(m.dir / "Results"):
        b = out.dated_rows(m.dir / "Results" / name)
        if not b:
            continue
        a = out.dated_rows(full.dir / "Results" / name)
        for date, row in b.items():
            if name == "Subsidence.out" and date == MID:
                continue
            if a.get(date) != row:
                bad.append(f"{name} {date}")
    assert not bad, "; ".join(bad[:6])


@pytest.mark.xfail(strict=True, reason=SUBSIDENCE_REASON)
def test_subsidence_hydrograph_initial_row_after_restart(full, restarted):
    """The restarted run's first subsidence hydrograph row (at the restart time
    step) shows the subsidence accumulated up to then, as the uninterrupted run
    prints for that time step."""
    m, _ = restarted
    a = out.dated_rows(full.dir / "Results" / "Subsidence.out")[MID]
    b = out.dated_rows(m.dir / "Results" / "Subsidence.out")[MID]
    assert b == a
