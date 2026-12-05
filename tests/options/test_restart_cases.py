"""Restart cases test_restart.py leaves out (Package_Model.f90
ReadRestartDateAndTime, ReadRestartData, SetAllComponents):

- RESTART 1 without IW_Restart.bin: the run starts at BDT, with a message
  that the restart file is missing;
- a restart file whose time step is at or after the end of the run (EDT moved
  before it) is refused, naming the date;
- a restart file with a newer format version than the program reads is
  refused, naming both versions;
- the Simulation program and the library with a model from PreProcessor.bin
  restart too: RESTART 1 continues after the stored time step and both give
  the same final heads; the program echoes progress to the screen (KDEB 1).

A five-day run with ISTRT 1 writes the restart file (it holds the state at
the end of its last time step, 10/05/1990).
"""
import shutil

import numpy as np
import pytest

import iwfm_harness as h

END = "10/05/1990_24:00"
LATER = "10/08/1990_24:00"
FOOTER_TAG = b"IWFM RESTART END"


@pytest.fixture(scope="module")
def restart_file(scenarios):
    """IW_Restart.bin of a run to 10/05/1990 with ISTRT 1."""
    m = scenarios.model("restart_cases_first")
    m.set_end(END)
    m.set_main("ISTRT", 1)
    run = m.run()
    assert run.n_steps == 5
    return (m.sim / "IW_Restart.bin").read_bytes()


def test_missing_restart_file_starts_at_bdt(scenarios):
    m = scenarios.model("restart_cases_missing")
    m.set_end(END)
    m.set_main("RESTART", 1)
    run = m.run()
    assert run.n_steps == 5
    assert "Cannot find the restart data file" in run.log and "from the beginning" in run.log, run.log[-2000:]


def test_restart_point_after_the_end_is_refused(scenarios, restart_file):
    m = scenarios.model("restart_cases_after_end")
    (m.sim / "IW_Restart.bin").write_bytes(restart_file)
    m.set_end("10/03/1990_24:00")
    m.set_main("RESTART", 1)
    with pytest.raises(RuntimeError, match="outside the simulation period"):
        m.run()


def test_newer_restart_format_is_refused(scenarios, restart_file):
    data = bytearray(restart_file)
    start = len(data) - 8 * 4
    assert bytes(data[start - 16:start]) == FOOTER_TAG
    data[start:start + 4] = (2).to_bytes(4, "little")
    m = scenarios.model("restart_cases_version")
    (m.sim / "IW_Restart.bin").write_bytes(bytes(data))
    m.set_end(LATER)
    m.set_main("RESTART", 1)
    with pytest.raises(RuntimeError, match="format version 2, which this program cannot read"):
        m.run()


def _final_heads(m):
    rows = [line.split() for line in (m.dir / "Results" / "FinalGWHeads.out").read_text(encoding="latin-1")
            .splitlines() if line.strip() and not line.startswith(("C", "c", "*")) and "/" not in line]
    return np.array([[float(v) for v in r] for r in rows if len(r) >= 2])


def test_simulation_program_restarts(scenarios, restart_file):
    """RESTART 1 in the Simulation program continues from 10/05 to 10/08 and ends
    with the final heads of the library's restarted run, both from
    PreProcessor.bin (Package_Model SetAllComponents) and with diversions
    adjusted but not pumping (KOPTDV 01, noted in the log); KDEB 1 echoes the
    program's time steps on the screen."""
    if h.executable("Simulation") is None or h.executable("PreProcessor") is None:
        pytest.skip("no Simulation/PreProcessor executables next to the library")
    runs = {}
    for way in ("library", "program"):
        m = scenarios.model(f"restart_cases_{way}")
        (m.sim / "IW_Restart.bin").write_bytes(restart_file)
        m.set_end(LATER)
        m.set_main("RESTART", 1)
        m.set_main("KOPTDV", "01")
        pp = m.run_program("PreProcessor", "Preprocessor", m.PP_FILE)
        assert pp.returncode == 0, pp.stdout[-2000:]
        if way == "library":
            run = m.run()
            assert run.n_steps == 3
            log = run.log
        else:
            m.set_main("KDEB", 1)
            sim = m.run_program("Simulation", "Simulation", m.SIM_FILE)
            text = sim.stdout + sim.stderr
            assert sim.returncode == 0, text[-3000:]
            assert "10/06/1990" in text and "10/08/1990" in text and "10/02/1990" not in text, text[-3000:]
            log = (m.sim / "SimulationMessages.out").read_text(encoding="latin-1")
        assert "Restarting model from 10/05/1990_24:00" in log, (way, log[-2000:])
        assert "SURFACE WATER DIVERSION WAS ADJUSTED, PUMPING WAS NOT ADJUSTED" in log, (way, log[-2000:])
        runs[way] = _final_heads(m)
    assert runs["library"].shape[0] > 400
    np.testing.assert_allclose(runs["program"], runs["library"], rtol=0, atol=1e-6)
