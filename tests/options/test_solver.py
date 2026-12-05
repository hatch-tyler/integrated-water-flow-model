"""Matrix solver options of the simulation main file (MSOLVE, RELAX, MXITER,
STOPC).

The Newton-Raphson iteration of each time step stops when the L2 norm of the
head changes is below STOPC, and the linear solver inside it is asked for
0.01*STOPC. With STOPC tightened to 1e-8 ft every solver converges to the same
solution of the discretized equations to far below the 6 decimals of the end
of simulation files, so SOR (MSOLVE 1) and PGMRES (MSOLVE 2), and SOR with
any relaxation factor, must print the same final states and budgets to
round-off. (With the SampleModel's STOPC of 1e-4 they agree only to about
1e-5 ft, and supply adjustment can then take a different number of
iterations.) RELAX only changes how fast SOR gets there.

Invalid solver settings (an unknown MSOLVE, RELAX outside 1 to 2) and a
solver that does not converge must stop the run with a fatal message, through
the library as through the Simulation program, without a crash.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, outputs as out

END = "11/30/1990_24:00"
TIGHT = "1e-8"
FINALS = ["FinalGWHeads.out", "FinalLakeElev.out", "FinalUnsatZoneMoist.out",
          "FinalSWShed.out", "FinalSubsidence.out"]


def _solver(**main):
    def setup(m):
        for k, v in main.items():
            m.set_main(k, v)
    return setup


@pytest.fixture(scope="module")
def pgmres(scenarios):
    return scenarios.run("opt_pgmres_tight", _solver(MSOLVE=2, STOPC=TIGHT), end=END)[0]


@pytest.fixture(scope="module")
def sor(scenarios):
    return scenarios.run("opt_sor_tight", _solver(MSOLVE=1, RELAX="1.0", STOPC=TIGHT), end=END)[0]


@pytest.fixture(scope="module")
def sor_relaxed(scenarios):
    return scenarios.run("opt_sor15_tight", _solver(MSOLVE=1, RELAX="1.5", STOPC=TIGHT), end=END)[0]


def _assert_same_solution(a, b):
    """End of simulation states equal as printed (6 decimals) and every budget
    equal to round-off of the largest value in its file."""
    for name in FINALS:
        np.testing.assert_array_equal(out.final_state(a.dir / "Results" / name),
                                      out.final_state(b.dir / "Results" / name), err_msg=name)
    bad = []
    for name in out.hdf_outputs(a.dir / "Results"):
        da = out.hdf_datasets(a.dir / "Results" / name)
        db = out.hdf_datasets(b.dir / "Results" / name)
        scale = max((np.abs(v).max() for v in da.values() if v.dtype.kind == "f" and v.size), default=0.0)
        for k, va in da.items():
            vb = db[k]
            assert va.shape == vb.shape, f"{name}/{k}"
            if va.dtype.kind != "f":
                continue
            err = np.abs(va - vb).max() if va.size else 0.0
            if err > 1e-9 * scale:
                bad.append(f"{name}/{k}: {err:.3g} (largest value in file {scale:.3g})")
    assert not bad, "; ".join(bad[:6])


def test_sor_and_pgmres_reach_the_same_solution(sor, pgmres):
    """MSOLVE 1 and 2 solve the same Newton-Raphson systems; converged tightly they
    give the same heads, flows and storages."""
    _assert_same_solution(sor, pgmres)


def test_relaxation_does_not_change_the_solution(sor, sor_relaxed):
    """RELAX scales each SOR update; once converged the solution is the same."""
    _assert_same_solution(sor, sor_relaxed)


def _failed_run(scenarios, name, **main):
    m = scenarios.model(name)
    m.set_end("10/05/1990_24:00")
    for k, v in main.items():
        m.set_main(k, v)
    with pytest.raises(RuntimeError) as err:
        m.run()
    return m, str(err.value)


def test_unknown_solver_is_reported(scenarios):
    """MSOLVE 3 is not a solver: the model must stop with 'Solver ID 3 is not
    recognized!'."""
    _, msg = _failed_run(scenarios, "opt_bad_msolve", MSOLVE=3)
    assert "is not recognized" in msg, msg[-500:]


def test_relaxation_outside_range_is_reported(scenarios):
    """SOR needs 1 <= RELAX <= 2: RELAX 2.5 must stop the model with a message."""
    _, msg = _failed_run(scenarios, "opt_bad_relax", MSOLVE=1, RELAX="2.5")
    assert "between 1.0 and 2.0" in msg, msg[-500:]


def test_solver_failure_is_reported_by_the_library(scenarios):
    """With MXITER 2 PGMRES cannot converge on the first time step; the library must
    return the fatal 'Convergence problem' message, not crash."""
    _, msg = _failed_run(scenarios, "opt_mxiter_lib", MSOLVE=2, MXITER=2)
    assert "PGMRES" in msg and "access violation" not in msg, msg[-500:]


def test_solver_failure_is_reported_by_the_simulation_program(scenarios):
    """The same failure in Simulation_x64.exe (model from PreProcessor.bin, whose
    matrix gets the program's logger) stops with the PGMRES message and exit
    status 1."""
    if h.executable("Simulation") is None or h.executable("PreProcessor") is None:
        pytest.skip("no Simulation/PreProcessor executables next to the library")
    m = scenarios.model("opt_mxiter_exe")
    m.set_end("10/05/1990_24:00")
    m.set_main("MSOLVE", 2)
    m.set_main("MXITER", 2)
    pp = m.run_program("PreProcessor", "Preprocessor", m.PP_FILE)
    assert pp.returncode == 0, pp.stdout[-2000:]
    sim = m.run_program("Simulation", "Simulation", m.SIM_FILE)
    text = sim.stdout + sim.stderr
    assert sim.returncode == 1, text[-2000:]
    assert "Convergence problem" in text and "PGMRES" in text, text[-2000:]


def test_sor_failure_is_reported(scenarios):
    """With MXITER 2 SOR cannot converge on the first time step either: the run
    stops with the 'Convergence problem ... Succesive Over-Relaxation' message."""
    _, msg = _failed_run(scenarios, "opt_mxiter_sor", MSOLVE=1, RELAX="1.0", MXITER=2)
    assert "Convergence problem" in msg and "Over-Relaxation" in msg, msg[-500:]


def test_parallel_sor_reaches_the_same_solution(scenarios, pgmres, monkeypatch):
    """SOR with four OpenMP threads (each thread relaxes its block of rows and
    the convergence test needs the changes of all of them) converges tightly to
    the solution PGMRES finds: final heads within 1e-5 ft. The rows are relaxed
    in an order that depends on the threads, so the result is compared to a
    tolerance rather than to the printed digits."""
    monkeypatch.setenv("OMP_NUM_THREADS", "4")
    m = scenarios.model("opt_sor_omp4")
    m.set_end(END)
    _solver(MSOLVE=1, RELAX="1.0", STOPC=TIGHT)(m)
    m.run()
    for name in ("FinalGWHeads.out", "FinalLakeElev.out"):
        np.testing.assert_allclose(out.final_state(m.dir / "Results" / name),
                                   out.final_state(pgmres.dir / "Results" / name), rtol=0, atol=1e-5,
                                   err_msg=name)


def _zero_aquifer_parameters(m):
    """Every node's aquifer parameters zero (NGROUP 0), and no pumping."""
    gw.set_entry(m.sim / gw.PUMP_MAIN, "ELEMPUMPFL", "")
    path = m.sim / "GW" / "GW_MAIN.dat"
    lines = h._read(path)
    data = [i for i, l in enumerate(lines) if l.strip() and not h._is_comment(l)]
    i_group = next(i for i in data if re.search(r"/\s*NGROUP\b", lines[i]))
    i_tunitl = next(i for i in data if re.search(r"/\s*TUNITL\b", lines[i]))
    i_nebk = next(i for i in data if re.search(r"/\s*NEBK\b", lines[i]))
    lines[i_group] = "     0                          / NGROUP\n"
    ids, _, _ = m.nodes()
    rows = []
    for n in ids:
        rows += [f"  {int(n):5d}   0.0   0.0   0.0   0.0   0.0\n", "          0.0   0.0   0.0   0.0   0.0\n"]
    keep = [l for j, l in enumerate(lines[i_tunitl + 1:i_nebk], start=i_tunitl + 1) if j not in data]
    h._write(path, lines[:i_tunitl + 1] + keep + rows + lines[i_nebk:])


def test_zero_matrix_row_is_reported(scenarios):
    """With no conductivity and no storage anywhere, a groundwater node away from
    streams, lakes and boundary conditions has nothing in its matrix row: PGMRES
    (its ILUT preconditioner) must stop with a message naming the node and layer."""
    m = scenarios.model("opt_zero_row")
    m.set_end("10/02/1990_24:00")
    m.set_main("MSOLVE", 2)
    _zero_aquifer_parameters(m)
    with pytest.raises(RuntimeError) as err:
        m.run()
    msg = str(err.value)
    assert re.search(r"All matrix entries for groundwater node \d+ at layer \d are zero!", msg), msg[-800:]
