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
- RESTART 1: every result, exactly. The root zone data proper store soil
  moisture as content (depth divided by root depth), and multiplying back is
  sometimes off in the last bit, so the fork follows the restart data with the
  moisture depths themselves (official IWFM reads such a file and stops before
  them; the fork reads an official file without them);
- RESTART 2 starts over and converts the stored contents with the root depths
  it reads at BDT, as it must when they change: the end of simulation files and
  every time series text output exactly, the budgets to round-off.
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
HDF_OUTPUTS = ["GW.hdf", "GW_ZBud.hdf", "StrmBud.hdf", "StrmNodeBud.hdf", "LakeBud.hdf", "SWShed.hdf",
               "UnsatZoneBud.hdf", "DiverDetail.hdf", "RZBud_TO.hdf", "RootZone.hdf", "LWU.hdf", "LWU_TO.hdf",
               "LWU_ZBud.hdf", "RootZone_ZBud.hdf", "UnsatZone_ZBud.hdf"]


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


def _differences(full, m, name, tolerance):
    """Datasets of the HDF output ``name`` of ``m`` that differ from the
    uninterrupted run's for the same time steps by more than ``tolerance`` times
    the largest value in the file."""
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
        elif vb.dtype.kind != "f" or not vb.size:
            if not np.array_equal(va, vb):
                bad.append(k)
        else:
            err = np.abs(va - vb)
            if err.max() > tolerance * scale:
                i = np.unravel_index(int(np.argmax(err)), err.shape)
                bad.append(f"{k} at {i}: {va[i]!r} vs {vb[i]!r}")
    return bad


@pytest.mark.parametrize("name", HDF_OUTPUTS)
def test_budgets_match_after_restart_from_last_step(full, restarts, name):
    """RESTART 1: every value of every budget and zone budget equals the
    uninterrupted run's value for the same November time step, root zone and
    land and water use included."""
    m, _ = restarts["restart1"]
    bad = _differences(full, m, name, 0.0)
    assert not bad, f"{name}: " + "; ".join(bad[:6])


MOIST_DEPTHS_TAG = b"RZ MOIST DEPTHS "


def test_restart_file_without_moisture_depths(scenarios, full, first_half):
    """A restart file as official IWFM writes it (the fork's cut before the
    moisture depths) still restarts the run: the soil moisture comes from the
    contents, so the root zone budget matches to round-off."""
    first, _ = first_half
    data = (first.dir / "IW_Restart_1031.bin").read_bytes()
    assert data.count(MOIST_DEPTHS_TAG) == 1
    m = scenarios.model("opt_restart1_official_file")
    (m.sim / "IW_Restart.bin").write_bytes(data[:data.index(MOIST_DEPTHS_TAG)])
    m.set_end(END)
    m.set_main("RESTART", 1)
    run = m.run()
    assert run.n_steps == N_SECOND
    bad = _differences(full, m, "RootZone.hdf", 1e-12)
    assert not bad, "; ".join(bad[:6])


FOOTER_TAG = b"IWFM RESTART END"


def test_restart_file_ends_with_version_and_model_dimensions(first_half):
    """The fork's restart file ends with a footer: a tag, the format version (1)
    and the model's dimensions (nodes, layers, elements, stream nodes, lakes,
    small watersheds, root zone + 2 * unsaturated zone)."""
    first, _ = first_half
    data = (first.dir / "IW_Restart_1031.bin").read_bytes()
    footer = data[-(16 + 8 * 4):]
    assert footer[:16] == FOOTER_TAG
    values = np.frombuffer(footer[16:], dtype="<i4")
    assert values[0] == 1
    assert values[1] > 0 and values[2] > 0 and values[3] > 0      # nodes, layers, elements
    assert values[7] in (1, 3)                                     # root zone (+ unsaturated zone)


def test_restart_file_for_another_model_is_refused(scenarios, first_half):
    """A restart file whose footer names other model dimensions stops the run
    with a message instead of reading the data into the wrong arrays."""
    first, _ = first_half
    data = bytearray((first.dir / "IW_Restart_1031.bin").read_bytes())
    start = len(data) - 8 * 4
    nodes = int.from_bytes(data[start + 4:start + 8], "little")
    data[start + 4:start + 8] = (nodes + 1).to_bytes(4, "little")
    m = scenarios.model("opt_restart1_other_model")
    (m.sim / "IW_Restart.bin").write_bytes(bytes(data))
    m.set_end(END)
    m.set_main("RESTART", 1)
    with pytest.raises(RuntimeError, match="written for a different model"):
        m.run()


@pytest.mark.parametrize("name", HDF_OUTPUTS)
def test_budgets_match_after_restart_from_bdt(full, restarts, name):
    """RESTART 2: budgets to 1e-12 of the largest value in the file (the soil
    moisture goes through content and back)."""
    m, _ = restarts["restart2"]
    bad = _differences(full, m, name, 1e-12)
    assert not bad, f"{name}: " + "; ".join(bad[:6])


def test_time_series_outputs_match_uninterrupted_run(full, restarted):
    """Every time-stamped row of every text output (hydrographs, heads at all
    nodes, velocities, pumping, boundary and face flows) equals the uninterrupted
    run's row with the same time stamp, including the restart time step's initial
    heads and subsidence."""
    m, _ = restarted
    bad = []
    for name in out.text_outputs(m.dir / "Results"):
        b = out.dated_rows(m.dir / "Results" / name)
        if not b:
            continue
        a = out.dated_rows(full.dir / "Results" / name)
        for date, row in b.items():
            if a.get(date) != row:
                bad.append(f"{name} {date}")
    assert not bad, "; ".join(bad[:6])


def test_subsidence_hydrograph_initial_row_after_restart(full, restarted):
    """The restarted run's first subsidence hydrograph row (at the restart time
    step) shows the subsidence accumulated up to then, as the uninterrupted run
    prints for that time step: the subsidence outputs are printed again after the
    restart data are read (AppSubsidence ReprintInitialValues)."""
    m, _ = restarted
    a = out.dated_rows(full.dir / "Results" / "Subsidence.out")[MID]
    b = out.dated_rows(m.dir / "Results" / "Subsidence.out")[MID]
    assert b == a
