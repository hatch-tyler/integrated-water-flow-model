"""Particle tracking (Transport/Case1, backward, and Case3, forward, of the
SampleModel): particle paths against an independent integration of the
model's velocity field, release schedule, absorbing boundaries and the saved
flow data read backward, forward and recycled.

A particle moves with the pore velocity (nodal velocity / porosity)
interpolated bilinearly within its element (the SampleModel's elements are
squares) in each of the two layers it lies between, and linearly in z between
the top (layer 1 velocity) and the bottom (layer 2 velocity) of the element's
layer 1 (element averages of the nodal elevations). Each time step integrates
that velocity over one day with Euler (SOLNTYPE 1), midpoint Runge-Kutta (2)
or classical Runge-Kutta (3):

- with flow (COUPLOPT 1) the velocities of the time step are used throughout;
  they are compared here with the TecPlot velocity output of the same run,
  printed with 3 significant digits, so positions agree to 0.1% of the
  distance travelled;
- from saved flow (COUPLOPT 2) the velocities are the printed ones, and the
  Runge-Kutta stages interpolate linearly in time to the next saved step's
  velocities (forward) or the previous one's (backward, with the velocities
  reversed, reading the saved data from the last time step to the first):
  positions agree to their printed 0.01 ft.

A particle released at a time step is moved over that time step once (it was
moved twice: by the release and again with all particles). Porosity is 0.01
so that particles move tens of feet a day.
"""
import numpy as np
import pytest

from iwfm_harness import transport as tr

BDT = "09/30/1990_24:00"
END = "10/10/1990_24:00"
N_STEPS = 10
POROSITY = 0.01
RELSKIP = 4                                   # releases at steps 1, 4, 8
SOURCES = [                                   # (x, y, z, start, end); 3 to 12 ft/day
    (*tr.node_xy(10.5, 9.5), 240.0, BDT, END),
    (*tr.node_xy(18.5, 14.5), 120.0, BDT, END),
    (*tr.node_xy(6.25, 10.75), 200.0, "10/03/1990_24:00", END),     # first release at step 4
    (*tr.node_xy(10.5, 3.5), 180.0, BDT, "10/05/1990_24:00"),       # last release at step 4
]
RELEASES = {1: [0, 1, 3], 4: [0, 1, 2, 3], 8: [0, 1, 2]}           # step: sources released


def simulate_all(model):
    model.simulate_all()
    return {}


def _tracking(scenarios, name, case=3, coupling=1, soln=1, end=END, sources=SOURCES, saved=None,
              main_end=None, **kw):
    m = scenarios.model(name)
    m.set_end(main_end or end)
    tr.setup_tracking(m, case, coupling=coupling, end=end, sources=sources, soln=soln,
                      relskip=kw.pop("relskip", RELSKIP), **kw)
    tr.write_layer_values(tr.case_dir(m, case) / "Porosity.dat", 1, [POROSITY, POROSITY])
    if saved is not None:
        tr.copy_saved_flow(saved, m)
    return m


def _output(m, case=3):
    name = "BackwardParticleTrackingPathLine.out" if case == 1 else "ForwardParticleTrackingPathLine.out"
    return tr.particles(m.dir / "Results" / name)


class Field:
    """The pore velocity field of a run's TecPlot velocity output."""

    def __init__(self, m, results=None):
        self.zones = [z for _, z in tr.tecplot_velocities((results or m.dir / "Results") /
                                                          "TecPlotGWVelocities.out", 441, 2)]
        _, _, tops, bots = m.strata()
        self.top, self.bot = tops[0], bots[0]

    def velocity(self, nodal, p):
        x, y, z = p
        i, j = tr.element_of(x, y)
        nodes = tr.element_nodes(i, j)
        top, bot = self.top[nodes].mean(), self.bot[nodes].mean()
        v = tr.bilinear(nodal, x, y) / POROSITY            # (layers, 3)
        return v[0] + (z - top) / (bot - top) * (v[1] - v[0])


def integrate(field, p, steps, soln, fields):
    """Positions of a particle at p after each of ``steps`` (one day each);
    fields(k) = (velocities at the time step, velocities the Runge-Kutta stages
    interpolate to, or None to use the first throughout)."""
    p = np.array(p, dtype=float)
    out = {}
    for k in steps:
        cur, nxt = fields(k)
        at = (lambda f: cur) if nxt is None else (lambda f: (1 - f) * cur + f * nxt)
        end = cur if nxt is None else nxt
        v = field.velocity
        if soln == 1:
            p = p + v(cur, p)
        elif soln == 2:
            k1 = v(cur, p)
            p = p + v(at(1.0), p + 0.5 * k1)
        else:
            k1 = v(cur, p)
            k2 = v(at(0.5), p + 0.5 * k1)
            k3 = v(at(0.5), p + 0.5 * k2)
            k4 = v(end, p + k3)
            p = p + (k1 + 2 * k2 + 2 * k3 + k4) / 6.0
        out[k] = p.copy()
    return out


def expected_paths(field, n_steps, soln, fields, sources=SOURCES, releases=RELEASES):
    """{particle ID: {step: (x, y, z)}} for the release schedule."""
    paths, pid = {}, 0
    for step in sorted(releases):
        for s in releases[step]:
            pid += 1
            paths[pid] = integrate(field, sources[s][:3], range(step, n_steps + 1), soln, fields)
    return paths


def compare(paths, out, dates, rel, atol=0.011):
    """Printed positions against the integrated ones: within atol plus rel times
    the distance travelled."""
    worst = 0.0
    for pid, path in paths.items():
        start = None
        for k, p in path.items():
            got = out[dates[k - 1]][pid]
            if start is None:
                start = p
            tol = atol + rel * np.abs(p - start).sum() + rel * 50.0
            err = np.abs(np.array(got[:3]) - p).max()
            worst = max(worst, err / tol)
            assert err <= tol, f"particle {pid} at {dates[k - 1]}: {got[:3]} vs {p} (tol {tol:.3f})"
    return worst


def _dates(out):
    return sorted(out, key=lambda d: (d[6:10], d[0:2], d[3:5]))


@pytest.fixture(scope="module")
def coupled_runs(scenarios):
    """Case3 forward tracking with flow, for each solution method."""
    runs = {}
    for soln in (1, 2, 3):
        m = _tracking(scenarios, f"pt_coupled_{soln}", soln=soln)
        m.run_api(simulate_all)
        runs[soln] = m
    return runs


@pytest.mark.parametrize("soln", [1, 2, 3])
def test_forward_with_flow(coupled_runs, soln):
    """Particle paths with flow (Euler, midpoint and classical Runge-Kutta) are
    the integration of the time step's velocities, to the printed precision of
    the velocities; the particles move several feet a day."""
    m = coupled_runs[soln]
    field = Field(m)
    out = _output(m)
    dates = _dates(out)
    assert len(dates) == N_STEPS
    paths = expected_paths(field, N_STEPS, soln, lambda k: (field.zones[k - 1], None))
    compare(paths, out, dates, rel=1e-3)
    moved = np.abs(np.array(out[dates[-1]][2][:2]) - np.array(SOURCES[1][:2])).sum()
    assert moved > 50.0
    assert all(np.abs(np.array(out[dates[-1]][pid][:2]) - paths[pid][1][:2]).sum() > 1.0
               for pid in (1, 2, 3))


def test_release_schedule(coupled_runs):
    """Particles are released at the first time step and every RELSKIP time
    steps, one per source whose release period covers the step, numbered in
    release order; all stay in the model (no removals)."""
    out = _output(coupled_runs[1])
    dates = _dates(out)
    expect, n = {}, 0
    for k in range(1, N_STEPS + 1):
        n += len(RELEASES.get(k, []))
        expect[dates[k - 1]] = list(range(1, n + 1))
    assert {d: sorted(out[d]) for d in dates} == expect
    log = (coupled_runs[1].dir / "runner.log").read_text(encoding="latin-1")
    assert tr.log_counts(log, "Number of particles released") == [len(RELEASES[k]) for k in sorted(RELEASES)]
    assert set(tr.log_counts(log, "Number of particles removed")) == {0}


def test_methods_agree(coupled_runs):
    """The three solution methods give nearly the same paths: the velocity
    hardly changes over a few tens of feet."""
    outs = {s: _output(m) for s, m in coupled_runs.items()}
    d = _dates(outs[1])[-1]
    for pid in outs[1][d]:
        for s in (2, 3):
            np.testing.assert_allclose(outs[s][d][pid][:3], outs[1][d][pid][:3], atol=0.5)


@pytest.mark.parametrize("soln", [1, 3])
def test_forward_from_saved_flow(scenarios, coupled_runs, soln):
    """Forward tracking from a run's saved velocities (COUPLOPT 2) follows the
    printed velocities, Runge-Kutta stages interpolating to the next time
    step's (the last time step has no next one and keeps its own)."""
    ref = coupled_runs[1]
    m = _tracking(scenarios, f"pt_saved_{soln}", coupling=2, soln=soln, saved=ref)
    m.run_api(simulate_all)
    field = Field(ref)
    out = _output(m)
    dates = _dates(out)
    assert len(dates) == N_STEPS
    z = field.zones
    paths = expected_paths(field, N_STEPS, soln, lambda k: (z[k - 1], z[min(k, N_STEPS - 1)]))
    compare(paths, out, dates, rel=1e-9)
    if soln == 1:   # with flow: the same up to the printed precision of the velocities
        ref_out = _output(ref)
        for pid in out[dates[-1]]:
            np.testing.assert_allclose(out[dates[-1]][pid][:3], ref_out[dates[-1]][pid][:3], atol=0.1)


@pytest.mark.parametrize("soln", [1, 3])
def test_backward_from_saved_flow(scenarios, coupled_runs, soln):
    """Backward tracking (Case1) reads the saved velocities from the last time
    step to the first and reverses them: at step k it moves with the velocities
    of saved step N - k + 1 (Runge-Kutta stages interpolating to step N - k).
    The last step moves with the first saved step's velocities (it read past
    the first one)."""
    ref = coupled_runs[1]
    m = _tracking(scenarios, f"pt_backward_{soln}", case=1, coupling=2, soln=soln, saved=ref)
    m.run_api(simulate_all)
    field = Field(ref)
    out = _output(m, case=1)
    dates = _dates(out)
    assert len(dates) == N_STEPS
    z = [-v for v in field.zones]
    paths = expected_paths(field, N_STEPS, soln,
                           lambda k: (z[N_STEPS - k], z[max(N_STEPS - k - 1, 0)]))
    compare(paths, out, dates, rel=1e-9)


@pytest.mark.parametrize("case", [3, 1])
def test_saved_flow_recycled(scenarios, coupled_runs, case):
    """Tracking longer than the saved flow data starts over at their first time
    step (forward) or last time step (backward): time step N + k moves with the
    velocities of time step k."""
    ref = coupled_runs[1]
    end2 = "10/20/1990_24:00"
    sources = [SOURCES[0], SOURCES[1]]
    m = _tracking(scenarios, f"pt_recycled_{case}", case=case, coupling=2, soln=1, saved=ref, end=end2,
                  main_end=END, sources=[s[:3] + (BDT, end2) for s in sources], relskip=1000)
    m.run_api(simulate_all)
    field = Field(ref)
    out = _output(m, case=case)
    dates = _dates(out)
    assert len(dates) == 2 * N_STEPS
    z = field.zones if case == 3 else [-v for v in field.zones[::-1]]
    paths = expected_paths(field, 2 * N_STEPS, 1, lambda k: (z[(k - 1) % N_STEPS], None),
                           sources=sources, releases={1: [0, 1]})
    compare(paths, out, dates, rel=1e-9)


def test_particles_leaving_the_domain_are_removed(scenarios, coupled_runs):
    """A particle that leaves the tracking domain, or is released above the
    aquifer, is removed; the others are tracked as before. (Removing two
    particles released one after the other removed the wrong one: the
    particle released before them.)"""
    x, y = SOURCES[0][:2]
    sources = [SOURCES[0],
               (x, y, 450.0, BDT, END),                       # above the aquifer (top <= 270 ft)
               (x, y, 480.0, BDT, END),                       # again
               SOURCES[1]]
    m = _tracking(scenarios, "pt_absorb", sources=sources, relskip=1000)
    m.run_api(simulate_all)
    out = _output(m)
    dates = _dates(out)
    assert [sorted(out[d]) for d in dates] == [[1, 2]] * N_STEPS
    ref = _output(coupled_runs[1])
    for d in dates:
        assert out[d][1] == ref[d][1]
        assert out[d][2] == ref[d][2]
    # a domain the second particle leaves after a few steps
    v = np.array(ref[dates[-1]][2][:2]) - np.array(SOURCES[1][:2])
    assert abs(v[0]) > 50.0
    lower = (tr.X0, tr.Y0, -110.0)
    upper = (tr.X0 + 20 * tr.DXE, tr.Y0 + 20 * tr.DXE, 500.0)
    if v[0] < 0:
        lower = (SOURCES[1][0] - 0.5 * abs(v[0]), tr.Y0, -110.0)
    else:
        upper = (SOURCES[1][0] + 0.5 * abs(v[0]), tr.Y0 + 20 * tr.DXE, 500.0)
    outside = lambda p: p[0] < lower[0] or p[0] > upper[0]
    m = _tracking(scenarios, "pt_absorb_domain", sources=[SOURCES[1]], relskip=1000, domain=(lower, upper))
    m.run_api(simulate_all)
    out = _output(m)
    kept = [d for d in dates if 1 in out.get(d, {})]
    assert kept and len(kept) < N_STEPS
    assert kept == [d for d in dates if not outside(ref[d][2])]
    assert all(out[d][1] == ref[d][2] for d in kept)
    log = (m.dir / "runner.log").read_text(encoding="latin-1")
    assert max(tr.log_counts(log, "Number of particles removed")) == 1


def test_particle_layer(scenarios):
    """A particle released in layer 1 is printed in layer 1 and one released in
    layer 2 (z = -50 ft; layer 2 spans about -10 to -110 ft) in layer 2. (The
    layer printed, and used, was the upper one of the two layers the velocity is
    interpolated between: 1 for both.) Particle 2 still moves with the velocity
    interpolated between the layer 1 and 2 velocities, extended below the bottom
    of layer 1."""
    x, y = SOURCES[0][:2]
    sources = [(x, y, 100.0, BDT, END), (x, y, -50.0, BDT, END)]
    m = _tracking(scenarios, "pt_layers", sources=sources, relskip=1000, end="10/02/1990_24:00")
    m.run_api(simulate_all)
    out = _output(m)
    dates = _dates(out)
    assert [out[d][1][3] for d in dates] == [1, 1]
    assert [out[d][2][3] for d in dates] == [2, 2]
    field = Field(m)
    paths = expected_paths(field, 2, 1, lambda k: (field.zones[k - 1], None), sources=sources,
                           releases={1: [0, 1]})
    compare(paths, out, dates, rel=1e-3)


def test_tracking_starts_at_its_beginning_date(scenarios):
    """Particle tracking with a beginning date (BDT) three days after the
    simulation's starts then: nothing is tracked or printed before it, particles
    are released at its first time step and every RELSKIP time steps after it,
    sources start and end at their dates counted from BDT, and the particles
    move with the velocities of the simulation time steps they are in. (BDT only
    set the number of time steps: tracking started with the simulation.)"""
    bdt = "10/03/1990_24:00"
    offset, n = 3, N_STEPS - 3
    sources = [SOURCES[0][:3] + (BDT, END),                        # starts before BDT: from BDT
               SOURCES[1][:3] + ("10/06/1990_24:00", END),         # first release at tracking step 4
               SOURCES[3][:3] + (bdt, "10/07/1990_24:00")]         # last release at tracking step 4
    m = _tracking(scenarios, "pt_bdt", sources=sources, bdt=bdt, main_end=END)
    m.run_api(simulate_all)
    out = _output(m)
    dates = _dates(out)
    assert dates[0] == "10/04/1990_24:00" and len(dates) == n
    releases = {1: [0, 2], 4: [0, 1, 2]}                            # RELSKIP 4: steps 1, 4 (and 8 > n)
    field = Field(m)
    paths = expected_paths(field, n, 1, lambda k: (field.zones[k - 1 + offset], None), sources=sources,
                           releases=releases)
    compare(paths, out, dates, rel=1e-3)
    log = (m.dir / "runner.log").read_text(encoding="latin-1")
    blocks = tr.step_blocks(log)
    assert len(blocks) == N_STEPS
    assert all("PARTICLE TRACKING" not in text for _, text in blocks[:offset])
    assert tr.log_counts(log, "Number of particles released") == [2, 3]
