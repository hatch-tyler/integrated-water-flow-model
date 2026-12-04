"""Lagrangian parcel solute transport (Transport/Case2 and Case3 of the
SampleModel): mass balance, input options, coupling with flow, and the
executable against the library.

The method: each source releases parcels of equal mass (the total mass of all
sources over their release periods divided by NUMPAR, rounded to whole
parcels per time step), the parcels are moved with the groundwater velocity
plus a random dispersion step, and the concentration of a grid cell is

    C = C0 + Npar x (mass of a parcel) / (DX x DY x thickness x porosity) x FACTCONC

with C0, the thickness and the porosity those of the cell's grid point (its
centre) and the layer 1 thickness the smallest saturated thickness (head -
layer bottom) found so far.

The shipped cases release parcels for 30 years from 20 sources with 100000
parcels, fewer than one parcel per source per day: nothing is released and
every concentration was NaN (the mass of a parcel is infinite; now a fatal
error, test_transport_inputs.py). The tests run one month with enough parcels
and a grid of 4 x 4 cells of one element each, so the cell values above are
the bilinear interpolation of nodal inputs and heads at the element centres
and the number of parcels in each cell can be recovered from the printed
concentrations:

- the parcels in the cells add up, at every time step, to the parcels
  released so far, with the mass of a parcel computed from the source inputs;
  cells without parcels have their initial concentration;
- porosity, dispersivity and initial concentration given by node (option 2)
  with conversion factors reproduce the same values given by layer (option 1)
  exactly; values that differ by node are used node by node;
- solute transport run with flow (COUPLOPT 1) and from that run's saved
  velocity and head outputs (COUPLOPT 2) gives the same parcel counts;
- stepping with IW_Model_SimulateTransportForOneTimeStep after each flow step
  reproduces SimulateAll, and the Simulation executable reproduces the
  library (no dispersion: the executable's random numbers are not the
  library's).
"""

import os
import re
import subprocess

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import transport as tr

END = "10/31/1990_24:00"
N_STEPS = 31
I0, J0, NCELL = 10, 10, 4                     # grid: nodes (10..14) x (10..14)
DOMAIN = ((*tr.node_xy(I0, J0), 0.0), (*tr.node_xy(I0 + NCELL, J0 + NCELL), 1000.0))
SOURCES = [                                   # element centres, far from cell edges
    (*tr.node_xy(11.5, 12.5), 250.0, 100.0, 50.0, "09/30/1990_24:00", END),
    (*tr.node_xy(12.5, 11.5), 200.0, 100.0, 150.0, "09/30/1990_24:00", END),
]
NUMPAR = N_STEPS * 8                          # 2 and 6 parcels a day
FACTCONC = 1.0e9                              # about 0.7 per parcel in a cell
KG_PER_PARCEL, PER_STEP = tr.parcel_release(SOURCES, NUMPAR, N_STEPS)


def stepped_with_heads(model):
    """Flow and transport step by step; the heads (layers x nodes) after each step."""
    heads = []
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        h_all = np.asarray(model.get_gwheads_all())
        heads.append(h_all if h_all.shape[0] < h_all.shape[-1] else h_all.T)
        model.print_results()
        model.advance_state()
        model.simulate_transport_for_one_time_step()
        if model.is_end_of_simulation():
            break
    return {"heads": np.array(heads)}


def simulate_all(model):
    model.simulate_all()
    return {}


def _solute(scenarios, name, coupling=1, edit=None, **kw):
    m = scenarios.model(name)
    m.set_end(END)
    args = dict(coupling=coupling, end=END, sources=SOURCES, domain=DOMAIN, numpar=NUMPAR,
                factconc=FACTCONC)
    args.update(kw)
    tr.setup_solute(m, **args)
    if edit is not None:
        edit(m)
    return m


@pytest.fixture(scope="module")
def coupled(scenarios):
    """Case2 simulated with flow through the library, step by step."""
    m = _solute(scenarios, "solute_coupled")
    rec = m.run_api(stepped_with_heads)
    return m, rec


def _results(m):
    return tr.concentrations(m.dir / "Results" / "SoluteTranspResults.out")


def _at_cells(grid, nodal):
    """Nodal values (..., nodes) interpolated to the cells' grid points."""
    return np.array([tr.bilinear(nodal, x, y) for x, y in zip(grid["x"], grid["y"])])


def parcels_in_cells(m, heads, porosity=None, c0=None, cell=tr.DXE, kg=KG_PER_PARCEL):
    """(dates, parcels per cell (times x cells)) recovered from the printed
    concentrations, with the nodal porosity and initial concentration (nodes x
    layers; default: the SampleModel's 0.3 and 0), the aquifer elevations and
    the heads (times x layers x nodes) interpolated to the cells' grid points;
    ``cell`` is the cell size (or (DX, DY)) and ``kg`` the mass of a parcel."""
    area = np.prod(cell) if np.ndim(cell) else cell ** 2
    grid, dates, conc = _results(m)
    cells = np.arange(len(grid["x"]))
    lay = grid["layer"] - 1
    _, _, tops, bots = m.strata()
    n_nodes = tops.shape[1]
    porosity = np.full((n_nodes, 2), 0.3) if porosity is None else porosity
    c0 = np.zeros((n_nodes, 2)) if c0 is None else c0
    por = _at_cells(grid, porosity.T)[cells, lay]
    c0 = _at_cells(grid, c0.T)[cells, lay]
    thick = np.abs(_at_cells(grid, tops - bots)[cells, lay])
    bot1 = _at_cells(grid, bots[0])
    counts = []
    for k in range(len(dates)):
        sat = np.abs(_at_cells(grid, heads[k][0]) - bot1)
        thick = np.where(lay == 0, np.minimum(thick, sat), thick)
        mass = (conc[k] - c0) / FACTCONC * area * thick * por
        counts.append(mass / kg)
    return dates, np.array(counts)


def test_grid_cells(coupled):
    """The concentration grid covers the domain with DX x DY cells listed layer
    by layer, column by column and row by row from the top (largest y); each
    cell's grid point, where its aquifer data are taken, is its centre."""
    m, _ = coupled
    grid, _, _ = _results(m)
    (x0, y0, _), (x1, y1, _) = DOMAIN
    n = NCELL * NCELL * 2
    assert len(grid["x"]) == n
    np.testing.assert_array_equal(grid["index"], np.arange(1, n + 1))
    np.testing.assert_array_equal(grid["layer"], np.repeat([1, 2], NCELL * NCELL))
    np.testing.assert_array_equal(grid["col"], np.tile(np.repeat(np.arange(1, NCELL + 1), NCELL), 2))
    np.testing.assert_array_equal(grid["row"], np.tile(np.arange(1, NCELL + 1), 2 * NCELL))
    np.testing.assert_allclose(grid["x"], x0 + (grid["col"] - 0.5) * tr.DXE, atol=0.006)
    np.testing.assert_allclose(grid["y"], y1 - (grid["row"] - 0.5) * tr.DXE, atol=0.006)
    _, _, tops, bots = m.strata()
    mid = 0.5 * (_at_cells(grid, tops) + _at_cells(grid, bots))
    np.testing.assert_allclose(grid["z"], mid[np.arange(n), grid["layer"] - 1], atol=0.006)


def test_parcel_mass_from_inputs(coupled):
    """The mass of a parcel the model logs is the total mass of the sources over
    the run shared by the parcels it releases, and each step releases the
    parcels of each source computed from the inputs."""
    m, _ = coupled
    log = (m.dir / "runner.log").read_text(encoding="latin-1")
    assert f"{KG_PER_PARCEL:12.3f} kg" in log
    assert tr.log_counts(log, "Number of parcels released") == [PER_STEP.sum()] * N_STEPS
    assert tr.log_counts(log, "Total Number of parcels used in the simulation is") == [PER_STEP.sum() * N_STEPS]


def test_mass_balance(coupled):
    """Every time step, the parcels in the grid cells (from the printed
    concentrations, the nodal porosity and the heads the library reports) are
    whole numbers that add up to the parcels released so far: no mass is
    created or lost. All parcels are inside the grid."""
    m, rec = coupled
    dates, n = parcels_in_cells(m, rec["heads"])
    assert len(dates) == N_STEPS
    np.testing.assert_allclose(n, np.rint(n), atol=0.01)
    released = PER_STEP.sum() * np.arange(1, N_STEPS + 1)
    np.testing.assert_array_equal(np.rint(n).sum(axis=1), released)
    assert (np.rint(n) >= 0).all()


def test_cells_without_parcels_keep_initial_concentration(scenarios):
    """Initial concentrations, porosities and dispersivities given node by node
    (option 2, here different at every node): a cell without parcels shows the
    initial concentration of its grid point (times FCONC), and the parcels add
    up to those released with the porosity of each cell's grid point. (The
    initial concentration is not multiplied by FACTCONC.)"""
    n_nodes = 441
    ids = np.arange(1, n_nodes + 1)
    c0 = np.column_stack([ids * 0.01, ids * 0.02])
    por = np.column_stack([0.2 + (ids % 7) * 0.01, 0.25 + (ids % 5) * 0.01])

    def edit(m):
        d = tr.case_dir(m, 2)
        tr.write_layer_values(d / "InitialConc.dat", 2, c0 / 2.0, factor=2.0)
        tr.write_layer_values(d / "Porosity.dat", 2, por * 10.0, factor=0.1)
        tr.write_layer_values(d / "Dispersivity.dat", 2, np.full((n_nodes, 2), 20.0) + ids[:, None] % 3)

    m = _solute(scenarios, "solute_by_node", edit=edit)
    rec = m.run_api(stepped_with_heads)
    dates, n = parcels_in_cells(m, rec["heads"], porosity=por, c0=c0)
    np.testing.assert_allclose(n, np.rint(n), atol=0.01)
    np.testing.assert_array_equal(np.rint(n).sum(axis=1), PER_STEP.sum() * np.arange(1, N_STEPS + 1))
    grid, _, conc = _results(m)
    empty = np.rint(n) == 0
    c0_cells = _at_cells(grid, c0.T)[np.arange(len(grid["x"])), grid["layer"] - 1]
    expect = np.broadcast_to(c0_cells, conc.shape)
    np.testing.assert_allclose(conc[empty], expect[empty], rtol=1e-6)
    assert empty.any() and (~empty).any()


def test_option_2_with_factors_reproduces_option_1(scenarios, coupled):
    """The same porosity (0.3), dispersivity (36 ft) and initial concentration
    (0) given at every node with conversion factors (option 2) give results
    identical to the per-layer values (option 1)."""
    def edit(m):
        d = tr.case_dir(m, 2)
        tr.write_layer_values(d / "Porosity.dat", 2, np.full((441, 2), 0.6), factor=0.5)
        tr.write_layer_values(d / "Dispersivity.dat", 2, np.full((441, 2), 3.6), factor=10.0)
        tr.write_layer_values(d / "InitialConc.dat", 2, np.zeros((441, 2)), factor=3.0)

    m = _solute(scenarios, "solute_option2", edit=edit)
    m.run_api(stepped_with_heads)
    ref, _ = coupled
    assert (m.dir / "Results" / "SoluteTranspResults.out").read_bytes() == \
        (ref.dir / "Results" / "SoluteTranspResults.out").read_bytes()


def test_uncoupled_matches_coupled(scenarios, coupled):
    """Solute transport from the coupled run's saved TecPlot velocities and heads
    (COUPLOPT 2, no flow simulated) puts the same number of parcels in every
    cell at every step; concentrations differ only by the printed precision of
    the saved heads (layer 1 thickness)."""
    ref, rec = coupled
    m = _solute(scenarios, "solute_uncoupled", coupling=2)
    tr.copy_saved_flow(ref, m)
    m.run_api(simulate_all)
    log = (m.dir / "runner.log").read_text(encoding="latin-1")
    assert "USING SAVED VELOCITY & HEAD FILES" in log
    assert tr.log_counts(log, "Number of parcels released") == [PER_STEP.sum()] * N_STEPS
    _, n_ref = parcels_in_cells(ref, rec["heads"])
    _, n = parcels_in_cells(m, rec["heads"])
    np.testing.assert_array_equal(np.rint(n), np.rint(n_ref))
    np.testing.assert_allclose(n, np.rint(n), atol=0.01)
    _, _, c_ref = _results(ref)
    _, _, c = _results(m)
    np.testing.assert_allclose(c, c_ref, rtol=1e-5, atol=0.002)


def test_simulate_all_matches_stepping(scenarios, coupled):
    """SimulateAll simulates transport after each flow step as the stepped run
    does: identical concentrations."""
    m = _solute(scenarios, "solute_simulate_all")
    m.run_api(simulate_all)
    ref, _ = coupled
    assert (m.dir / "Results" / "SoluteTranspResults.out").read_bytes() == \
        (ref.dir / "Results" / "SoluteTranspResults.out").read_bytes()


def test_executable_matches_library(scenarios):
    """Case3 (solute transport and forward particle tracking with flow) run by
    the Simulation executable and through the library with SimulateAll give the
    same concentrations and particle paths. Dispersivity is 0: the executable
    (no OpenMP) draws its dispersion steps from another random number generator
    than the library."""
    exe = h.executable("Simulation")
    pp = h.executable("PreProcessor")
    if exe is None or pp is None:
        pytest.skip("no Simulation/PreProcessor executable next to the library")
    runs = []
    for name in ("solute_case3_lib", "solute_case3_exe"):
        m = _solute(scenarios, name, case=3)
        d = tr.case_dir(m, 3)
        tr.set_main_file_names(m, 3, solute="SoluteTransportMain.dat", tracking="ParticleTrackingForward.dat")
        tr.write_layer_values(d / "Dispersivity.dat", 1, [0.0, 0.0])
        tr.setup_tracking(m, 3, end=END, soln=3, relskip=10,
                          sources=[(*tr.node_xy(i + 0.5, j + 0.5), 100.0, "09/30/1990_24:00", END)
                                   for i in (5, 9, 13) for j in (5, 9, 13)])
        tr.set_main_file_names(m, 3, solute="SoluteTransportMain.dat", tracking="ParticleTrackingForward.dat")
        runs.append(m)
    lib, ex = runs
    lib.run_api(simulate_all)
    assert ex.run_program("PreProcessor", "Preprocessor", ex.PP_FILE).returncode == 0
    proc = ex.run_program("Simulation", "Simulation", ex.SIM_FILE)
    assert proc.returncode == 0, proc.stdout[-2000:]
    for name in ("SoluteTranspResults.out", "ForwardParticleTrackingPathLine.out"):
        a = (lib.dir / "Results" / name).read_bytes()
        assert a == (ex.dir / "Results" / name).read_bytes(), name
    paths = tr.particles(lib.dir / "Results" / "ForwardParticleTrackingPathLine.out")
    assert len(paths) == N_STEPS and len(paths[END]) == 9 * 4


# ----------------------------------------------------------------------
# pumping removes parcels
# ----------------------------------------------------------------------
SINK_DOMAIN = ((*tr.node_xy(10, 14), 0.0), (*tr.node_xy(14, 18), 1000.0))
SINK_SOURCES = [(*tr.node_xy(12.5, 16.5), 250.0, 100.0, 50.0, "09/30/1990_24:00", END)]   # element 333
SINK_POROSITY = 0.002


def stepped_with_pumping(model):
    """As stepped_with_heads, also recording the element pumps' actual pumping."""
    heads, pumping = [], []
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        h_all = np.asarray(model.get_gwheads_all())
        heads.append(h_all if h_all.shape[0] < h_all.shape[-1] else h_all.T)
        pumping.append(model.get_pumping_actual("element_pumps"))
        model.print_results()
        model.advance_state()
        model.simulate_transport_for_one_time_step()
        if model.is_end_of_simulation():
            break
    return {"heads": np.array(heads), "pumping": np.array(pumping)}


def test_pumping_removes_parcels(scenarios):
    """With flow, pumping in the element of a cell removes, each time step, the
    parcels carried by the water pumped from the cell's layer: floor(Npar x
    pumping x layer share / (cell volume x porosity)) (the cell is the element;
    the cell thickness is the one of the previous print). The element pump of
    element 333 pumps about 13 ac-ft a day in October; a source there releases
    20 parcels a day (porosity 0.002, so that about one percent of the parcels
    is pumped each day). The parcels left are those released less those
    removed, which the log reports."""
    def edit(m):
        tr.write_layer_values(tr.case_dir(m, 2) / "Porosity.dat", 1, [SINK_POROSITY] * 2)

    m = _solute(scenarios, "solute_sinks", edit=edit, domain=SINK_DOMAIN, sources=SINK_SOURCES,
                numpar=20 * N_STEPS)
    rec = m.run_api(stepped_with_pumping)
    kg, per_step = tr.parcel_release(SINK_SOURCES, 20 * N_STEPS, N_STEPS)
    assert list(per_step) == [20]
    grid, dates, conc = _results(m)
    cell = int(np.flatnonzero((grid["layer"] == 1) & (grid["col"] == 3) & (grid["row"] == 2))[0])
    _, _, tops, bots = m.strata()
    x, y = grid["x"][cell], grid["y"][cell]
    thick = tr.bilinear(tops[0] - bots[0], x, y)
    q = -rec["pumping"][:, 2]                        # element pump 3 is in element 333 (pumping < 0)
    assert (q > 0).all()
    n, expect, removed = [], 0, []
    for k in range(len(dates)):
        expect += per_step[0]
        r = int(np.floor(expect * q[k] * 0.5 / (thick * tr.DXE ** 2 * SINK_POROSITY)))
        removed.append(r)
        expect -= r
        thick = min(thick, abs(tr.bilinear(rec["heads"][k][0], x, y) - tr.bilinear(bots[0], x, y)))
        n.append((conc[k][cell] / FACTCONC) * tr.DXE ** 2 * thick * SINK_POROSITY / kg)
        assert abs(n[-1] - expect) < 0.01, (dates[k], n[-1], expect)
    assert sum(removed) > 50
    log = (m.dir / "runner.log").read_text(encoding="latin-1")
    left = tr.log_counts(log, "Number of parcels advected")
    gone = tr.log_counts(log, "Number of parcels removed")
    assert gone == list(np.cumsum(removed))
    assert left == list(20 * np.arange(1, N_STEPS + 1) - np.cumsum(removed))


# ----------------------------------------------------------------------
# sub-time steps, recycled flow data, layers
# ----------------------------------------------------------------------
SUB_CELL = tr.DXE / 8.0
SUB_ALPHA = 6.0e5                             # longitudinal dispersivity (ft)


def test_dispersion_sub_time_steps(scenarios, coupled):
    """A dispersivity so large that a parcel could disperse across more than a
    grid cell in a day (2 Dxx dt > DX^2, Dxx from the largest pore velocities)
    splits each time step into n equal sub-time steps (the smallest n >= 2 that
    satisfies the criterion); each source releases its parcels of the day
    spread over the sub-steps, and the parcels still add up to those released.
    The grid is 1/8 of an element, so that a parcel never jumps past the
    elements around it."""
    def edit(m):
        d = tr.case_dir(m, 2)
        tr.write_layer_values(d / "Dispersivity.dat", 1, [SUB_ALPHA, SUB_ALPHA])
        h.set_tagged_value(d / "Dispersivity.dat", "VTRLNGDSPR", "1e-6")

    m = _solute(scenarios, "solute_substeps", edit=edit, cell=SUB_CELL)
    rec = m.run_api(stepped_with_heads)
    # sub-steps each day from the largest pore velocities of the day
    zones = tr.tecplot_velocities(m.dir / "Results" / "TecPlotGWVelocities.out", 441, 2)
    log = (m.dir / "runner.log").read_text(encoding="latin-1")
    blocks = tr.step_blocks(log)
    assert len(blocks) == N_STEPS
    checked = 0
    for (date, text), (zdate, z) in zip(blocks, zones):
        assert date == zdate
        u, v, w = (np.abs(z[:, c, :]).max() / 0.3 for c in range(3))
        vt = np.sqrt(u * u + v * v + w * w)
        dxx = SUB_ALPHA * u * u / vt + 0.1 * SUB_ALPHA * v * v / vt + 1e-6 * SUB_ALPHA * w * w / vt
        dyy = SUB_ALPHA * v * v / vt + 0.1 * SUB_ALPHA * u * u / vt + 1e-6 * SUB_ALPHA * w * w / vt
        crit = min(0.5 * SUB_CELL ** 2 / dxx, 0.5 * SUB_CELL ** 2 / dyy)
        n = 2
        while crit < 1.0 / n and n < 20:
            n += 1
        released = tr.log_counts(text, "Number of parcels released")
        assert sum(released) == PER_STEP.sum()
        if min(abs(crit * k - 1.0) for k in (n - 1, n)) > 0.005:   # not at a boundary (velocities printed to 3 digits)
            assert len(released) == n, date
            assert f"{1.0 / n:8.3f} DAY" in text
            checked += 1
    assert checked > N_STEPS // 2
    assert "Dispersion criteria is not satisfied" in log
    dates, n_cells = parcels_in_cells(m, rec["heads"], cell=SUB_CELL)
    np.testing.assert_allclose(n_cells, np.rint(n_cells), atol=0.01)
    np.testing.assert_array_equal(np.rint(n_cells).sum(axis=1), PER_STEP.sum() * np.arange(1, N_STEPS + 1))
    # the parcels spread over more cells than without the large dispersivity
    _, n_ref = parcels_in_cells(coupled[0], coupled[1]["heads"])
    assert (np.rint(n_cells[-1]) > 0).sum() > 4 * (np.rint(n_ref[-1]) > 0).sum()


def test_saved_flow_recycled(scenarios, coupled):
    """Transport from saved flow that runs longer than the saved data (the
    simulation main file's period) starts over at their first time step, heads
    as well as velocities: the parcels released over 46 days add up with the
    heads of day k - 31 after day 31."""
    ref, rec = coupled
    end2 = "11/15/1990_24:00"
    n2 = 46
    sources = [s[:5] + (s[5], end2) for s in SOURCES]
    kg, per_step = tr.parcel_release(sources, n2 * 8, n2)
    m = _solute(scenarios, "solute_recycled", coupling=2, sources=sources, numpar=n2 * 8)
    h.set_tagged_value(tr.case_dir(m, 2) / "LagrangianSoluteTransport.dat", "EDT", end2)
    tr.copy_saved_flow(ref, m)
    m.run_api(simulate_all)
    log = (m.dir / "runner.log").read_text(encoding="latin-1")
    assert "RECYCLING" in log
    heads = np.concatenate([rec["heads"], rec["heads"][:n2 - N_STEPS]])
    dates, n = parcels_in_cells(m, heads, kg=kg)
    assert len(dates) == n2 and dates[-1] == end2
    np.testing.assert_allclose(n, np.rint(n), atol=0.01)
    np.testing.assert_array_equal(np.rint(n).sum(axis=1), per_step.sum() * np.arange(1, n2 + 1))


def test_parcels_counted_in_their_layer(scenarios):
    """Parcels released in layer 2 (z = -50 ft; layer 2 spans about -10 to
    -110 ft) are counted in the layer 2 cells. (They were counted in layer 1:
    the layer of a parcel was the upper one of the two layers its velocity is
    interpolated between.)"""
    sources = [s[:2] + (-50.0,) + s[3:] for s in SOURCES]
    domain = (DOMAIN[0][:2] + (-110.0,), DOMAIN[1])     # down to the bottom of layer 2
    m = _solute(scenarios, "solute_layer2", sources=sources, domain=domain)
    rec = m.run_api(stepped_with_heads)
    grid, _, _ = _results(m)
    _, n = parcels_in_cells(m, rec["heads"])
    assert np.rint(n[-1][grid["layer"] == 2]).sum() == PER_STEP.sum() * N_STEPS


# ----------------------------------------------------------------------
# grid cells, units, dispersivity ratios, beginning date, file names
# ----------------------------------------------------------------------
def test_grid_cells_dx_ne_dy(scenarios):
    """A concentration grid with DY = DX / 2 has NCELL columns DX wide and
    2 NCELL rows DY high, each cell's grid point at its centre, and the parcels
    in the cells add up to those released. (The numbers of columns and rows were
    computed with DX and DY swapped: 2 NCELL columns and NCELL rows, so the
    cells did not cover the domain and parcels in its lower half were counted
    outside the grid.)"""
    dy = tr.DXE / 2.0
    m = _solute(scenarios, "solute_dx_dy", cell_y=dy)
    rec = m.run_api(stepped_with_heads)
    grid, dates, _ = _results(m)
    (x0, _, _), (_, y1, _) = DOMAIN
    nx, ny = NCELL, 2 * NCELL
    assert len(grid["x"]) == nx * ny * 2
    np.testing.assert_array_equal(grid["layer"], np.repeat([1, 2], nx * ny))
    np.testing.assert_array_equal(grid["col"], np.tile(np.repeat(np.arange(1, nx + 1), ny), 2))
    np.testing.assert_array_equal(grid["row"], np.tile(np.arange(1, ny + 1), 2 * nx))
    np.testing.assert_allclose(grid["x"], x0 + (grid["col"] - 0.5) * tr.DXE, atol=0.006)
    np.testing.assert_allclose(grid["y"], y1 - (grid["row"] - 0.5) * dy, atol=0.006)
    assert len(dates) == N_STEPS
    _, n = parcels_in_cells(m, rec["heads"], cell=(tr.DXE, dy))
    np.testing.assert_allclose(n, np.rint(n), atol=0.01)
    np.testing.assert_array_equal(np.rint(n).sum(axis=1), PER_STEP.sum() * np.arange(1, N_STEPS + 1))
    assert (np.rint(n) >= 0).all()


def test_saved_heads_in_other_units(scenarios, coupled):
    """FACTHD converts the saved heads to the model's length unit, as FACTVEL
    does the velocities: heads saved in meters (header '(UNIT=m)') with FACTHD =
    1 / 0.3048 give the concentrations of the heads saved in feet with FACTHD =
    1, and the model's length unit (from the heads' unit and FACTHD) stays feet
    for the velocity cap. (FACTHD was not applied to the heads, and the velocity
    cap took it as the model's length in feet, and as meters unless it was 1.)"""
    ref, _ = coupled
    runs = []
    for name, factor, unit in (("solute_heads_ft", 1.0, "ft."), ("solute_heads_m", 0.3048, "m")):
        m = _solute(scenarios, name, coupling=2)
        tr.copy_saved_flow(ref, m)
        if factor != 1.0:
            tr.convert_saved_heads(m, factor, unit)
        h.set_tagged_value(tr.case_dir(m, 2) / "TransportCommonData.dat", "FACTHD", repr(1.0 / factor))
        m.run_api(simulate_all)
        runs.append(m)
    ft, me = runs
    _, dates_ft, c_ft = _results(ft)
    _, dates_m, c_m = _results(me)
    assert dates_m == dates_ft and len(dates_m) == N_STEPS
    np.testing.assert_allclose(c_m, c_ft, rtol=1e-9, atol=0.0011)
    logs = [(m.dir / "runner.log").read_text(encoding="latin-1") for m in runs]
    vmax = [re.findall(r"Maximum horizontal velocity is\s*:.*", log) for log in logs]
    assert len(vmax[0]) == N_STEPS and vmax[1] == vmax[0]
    assert all(line.rstrip().endswith("ft/DAY") for line in vmax[0])


def test_zero_transverse_dispersivity(scenarios):
    """Transverse to longitudinal dispersivity ratios of 0 (dispersion along the
    flow only) are accepted: the run goes on and the parcels add up. (A ratio of
    0 closed the solute transport main file, which the next read then failed
    on.)"""
    def edit(m):
        d = tr.case_dir(m, 2) / "Dispersivity.dat"
        h.set_tagged_value(d, "HTRLNGDSPR", "0.0")
        h.set_tagged_value(d, "VTRLNGDSPR", "0.0")

    m = _solute(scenarios, "solute_no_transverse", edit=edit)
    rec = m.run_api(stepped_with_heads)
    dates, n = parcels_in_cells(m, rec["heads"])
    assert len(dates) == N_STEPS
    np.testing.assert_allclose(n, np.rint(n), atol=0.01)
    np.testing.assert_array_equal(np.rint(n).sum(axis=1), PER_STEP.sum() * np.arange(1, N_STEPS + 1))


def test_transport_starts_at_its_beginning_date(scenarios):
    """Solute transport with a beginning date (BDT) ten days after the
    simulation's starts then: nothing is simulated or printed before it, and the
    sources (which start before BDT) release their parcels from its first time
    step to their end, the mass of a parcel computed over those time steps.
    (BDT only set the number of time steps: transport started with the
    simulation, and the source time steps counted from the simulation's
    beginning.)"""
    bdt, offset = "10/10/1990_24:00", 10
    n_steps = N_STEPS - offset
    kg, per_step = tr.parcel_release(SOURCES, NUMPAR, n_steps)
    m = _solute(scenarios, "solute_bdt", bdt=bdt)
    rec = m.run_api(stepped_with_heads)
    _, dates, _ = _results(m)
    assert dates[0] == "10/11/1990_24:00" and len(dates) == n_steps
    log = (m.dir / "runner.log").read_text(encoding="latin-1")
    blocks = tr.step_blocks(log)
    assert len(blocks) == N_STEPS
    assert all("SOLUTE TRANSPORT" not in text for _, text in blocks[:offset])
    assert f"{kg:12.3f} kg" in log
    assert tr.log_counts(log, "Number of parcels released") == [per_step.sum()] * n_steps
    _, n = parcels_in_cells(m, rec["heads"][offset:], kg=kg)
    np.testing.assert_allclose(n, np.rint(n), atol=0.01)
    np.testing.assert_array_equal(np.rint(n).sum(axis=1), per_step.sum() * np.arange(1, n_steps + 1))


def test_run_from_another_directory(scenarios, tmp_path):
    """The transport input files are named relative to the folder of the
    simulation main file, as the other input files are: the Simulation program
    run from another folder (given the main file's path relative to that folder) reads Case3 and
    writes the concentrations and particle paths of the library run from the
    Simulation folder. (The solute transport main file, the Lagrangian solute
    transport file and the particle tracking file were opened by the names as
    given, relative to the current folder.)"""
    exe = h.executable("Simulation")
    pp = h.executable("PreProcessor")
    if exe is None or pp is None:
        pytest.skip("no Simulation/PreProcessor executable next to the library")
    end = "10/05/1990_24:00"
    runs = []
    for name in ("solute_dir_lib", "solute_dir_exe"):
        m = _solute(scenarios, name, case=3, end=end)
        m.set_end(end)
        tr.write_layer_values(tr.case_dir(m, 3) / "Dispersivity.dat", 1, [0.0, 0.0])
        tr.setup_tracking(m, 3, end=end, soln=3, relskip=10,
                          sources=[(*tr.node_xy(i + 0.5, j + 0.5), 100.0, "09/30/1990_24:00", end)
                                   for i in (5, 9, 13) for j in (5, 9, 13)])
        tr.set_main_file_names(m, 3, solute="SoluteTransportMain.dat", tracking="ParticleTrackingForward.dat")
        runs.append(m)
    lib, ex = runs
    lib.run_api(simulate_all)
    assert ex.run_program("PreProcessor", "Preprocessor", ex.PP_FILE).returncode == 0
    elsewhere = tmp_path / "elsewhere"
    elsewhere.mkdir()
    # relative to the run folder: a name from the root (starting with '/') is refused
    proc = subprocess.run([str(exe), os.path.relpath(ex.main, elsewhere)], cwd=elsewhere, capture_output=True, text=True,
                          encoding="latin-1", timeout=600, stdin=subprocess.DEVNULL)
    messages = elsewhere / "SimulationMessages.out"
    assert proc.returncode == 0, (messages.read_text(encoding="latin-1")[-2000:] if messages.exists()
                                  else proc.stdout[-2000:])
    for name in ("SoluteTranspResults.out", "ForwardParticleTrackingPathLine.out"):
        assert (lib.dir / "Results" / name).read_bytes() == (ex.dir / "Results" / name).read_bytes(), name
    assert len(tr.particles(ex.dir / "Results" / "ForwardParticleTrackingPathLine.out")) == 5
