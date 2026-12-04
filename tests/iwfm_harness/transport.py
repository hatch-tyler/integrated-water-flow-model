"""Transport (Lagrangian solute transport and particle tracking) set-up and
output readers for the SampleModel.

The SampleModel ships three transport cases, each a folder under
Simulation/Transport/ with its own TransportMain.dat (named as file 13 of the
simulation main file):

- Case1: backward particle tracking (ParticleTrackingBackward.dat) with flow
  read from a previous run's TecPlot velocity and all-node head outputs
  (COUPLOPT 2);
- Case2: Lagrangian parcel solute transport (SoluteTransportMain.dat,
  LagrangianSoluteTransport.dat) from a previous run's outputs (COUPLOPT 2);
- Case3: solute transport and forward particle tracking simulated together
  with flow (COUPLOPT 1).

The SampleModel's grid is 20 x 20 square elements of 6561.6 ft (2000 m) with
node 1 at (1804440, 14435520) ft, so velocities and aquifer elevations at a
point are bilinear in x and y within an element (``bilinear``) and can be
computed here independently of the model.
"""
import re
import shutil
from pathlib import Path

import numpy as np

from . import _data_lines, _is_comment, _read, _write, get_tagged_value, set_tagged_value

X0, Y0, DXE = 1804440.0, 14435520.0, 6561.6      # SampleModel node 1 and element size (ft)
NCOL = 20                                        # elements per row
DATE = re.compile(r"^\s*(\d\d/\d\d/\d{4}_\d\d:\d\d)")


def node_xy(i, j):
    """Coordinates of the grid node in column i, row j (0-based from node 1)."""
    return X0 + i * DXE, Y0 + j * DXE


# ----------------------------------------------------------------------
# input files
# ----------------------------------------------------------------------
def case_dir(m, case):
    return m.sim / "Transport" / f"Case{case}"


def use_transport(m, case, main_file=None):
    """Name Transport/Case<case>/<main_file or TransportMain.dat> as the transport
    main file (file 13) of the simulation main file."""
    name = main_file or "TransportMain.dat"
    lines = _read(m.main)
    i = next(k for k, line in enumerate(lines) if "/13:" in line and not _is_comment(line))
    lines[i] = f"     Transport\\Case{case}\\{name}".ljust(52) + lines[i][lines[i].index("/13:"):]
    _write(m.main, lines)


def set_coupling(m, case, option):
    """COUPLOPT: 1 = transport simulated with flow, 2 = from a previous run's
    outputs (the TecPlot velocities and heads at all nodes in Results/, written
    as the four data lines after COUPLOPT, which Case3 leaves blank)."""
    path = case_dir(m, case) / "TransportCommonData.dat"
    set_tagged_value(path, "COUPLOPT", option)
    replace_data_lines(path, tag_line(path, "COUPLOPT"),
                       [r"    ..\Results\TecPlotGWVelocities.out   / VELFL",
                        "    1.0                                  / FACTVEL",
                        r"    ..\Results\GWHeadAll.out             / HEADFL",
                        "    1                                    / FACTHD"])


def replace_data_lines(path, start, new_lines):
    """Replace the len(new_lines) data lines that follow line index ``start``."""
    lines = _read(path)
    idx = [i for i in _data_lines(lines) if i > start][:len(new_lines)]
    for i, text in zip(idx, new_lines):
        lines[i] = text.rstrip("\r\n") + "\n"
    _write(path, lines)


def tag_line(path, tag):
    """Index of the (non-comment) line labelled '/ TAG'."""
    lines = _read(path)
    pat = re.compile(r"/\s*" + re.escape(tag) + r"\b")
    hits = [i for i in _data_lines(lines) if pat.search(lines[i])]
    if len(hits) != 1:
        raise ValueError(f"{path}: expected one '/ {tag}' line, found {len(hits)}")
    return hits[0]


def set_domain(path, lower_left, upper_right):
    """The transport domain's lower left and upper right (x, y, z) corners: the two
    data lines after DY (solute transport) or EDT (particle tracking)."""
    tag = "DY" if _has_tag(path, "DY") else "EDT"
    replace_data_lines(path, tag_line(path, tag),
                       ["    " + "   ".join(f"{v:.2f}" for v in lower_left),
                        "    " + "   ".join(f"{v:.2f}" for v in upper_right)])


def _has_tag(path, tag):
    try:
        tag_line(path, tag)
        return True
    except ValueError:
        return False


def set_sources(path, rows):
    """Replace the sources of a solute transport (x, y, z, conc, flow, start, end)
    or particle tracking (x, y, z, start, end) file and set NUMSRC; ``rows`` are
    tuples (or strings, written as given)."""
    lines = _read(path)
    i = tag_line(path, "NUMSRC")
    old = int(get_tagged_value(path, "NUMSRC"))
    idx = [k for k in _data_lines(lines) if k > i][:old]
    text = []
    for r in rows:
        if isinstance(r, str):
            text.append(r.rstrip("\r\n") + "\n")
        else:
            text.append("  " + "  ".join(f"{v:.2f}" if isinstance(v, float) else str(v) for v in r) + "\n")
    lines[idx[0]:idx[-1] + 1] = text
    _write(path, lines)
    set_tagged_value(path, "NUMSRC", len(rows))


def write_layer_values(path, option, values, factor=1.0, node_ids=None):
    """Rewrite the parameter table of Porosity.dat, Dispersivity.dat or
    InitialConc.dat. option 1: ``values`` per layer, one line 'layer value' per
    layer; option 2: (nodes x layers), one line per node and layer as the
    SampleModel's template lays them out: 'ID value' for layer 1, the value alone
    for layers 2..NL (IDs 1..n or ``node_ids``).
    The option and factor are the first two data lines; any data lines after the
    table (dispersivity ratios, ...) are kept."""
    lines = _read(path)
    data = _data_lines(lines)
    # the table: the data lines after the option and factor lines, up to the
    # first '/ TAG' line or the end
    table = []
    for k in data[2:]:
        if "/" in lines[k]:
            break
        table.append(k)
    lines[data[0]] = re.sub(r"^(\s*)\S+", lambda mm: mm.group(1) + str(option), lines[data[0]], count=1)
    lines[data[1]] = re.sub(r"^(\s*)\S+", lambda mm: mm.group(1) + repr(float(factor)), lines[data[1]], count=1)
    if option == 1:
        new = [f"    {k + 1}    {float(v)!r}\n" for k, v in enumerate(values)]
    else:
        values = np.asarray(values, dtype=float)
        ids = node_ids if node_ids is not None else range(1, values.shape[0] + 1)
        new = [f"    {nid}    {float(values[n, 0])!r}\n" if l == 0 else f"             {float(values[n, l])!r}\n"
               for n, nid in enumerate(ids) for l in range(values.shape[1])]
    start = table[0] if table else data[1] + 1
    end = table[-1] + 1 if table else data[1] + 1
    lines[start:end] = new
    _write(path, lines)


def set_main_file_names(m, case, solute=None, tracking=None, common="TransportCommonData.dat"):
    """The three file names of Transport/Case<case>/TransportMain.dat (relative to
    that folder; None leaves the line blank)."""
    path = case_dir(m, case) / "TransportMain.dat"
    for tag, name in (("SLFL", solute), ("PTFL", tracking), ("CDFL", common)):
        lines = _read(path)
        i = tag_line(path, tag)
        value = f"Transport\\Case{case}\\{name}" if name else ""
        lines[i] = "    " + value.ljust(45) + f" / {tag}\n"
        _write(path, lines)


def setup_solute(m, case=2, coupling=1, end="10/31/1990_24:00", sources=(), domain=None,
                 cell=DXE, numpar=1000, factconc=1.0, ntskip=1, bdt="09/30/1990_24:00", cell_y=None):
    """Simulate the solute transport of Transport/Case<case> (no particle tracking)
    from ``bdt`` to ``end``: ``domain`` = (lower left, upper right) (x, y, z),
    ``cell`` the concentration grid size (DX, and DY unless ``cell_y`` is given),
    ``sources`` (x, y, z, conc, flow, start, end) rows. Returns the
    LagrangianSoluteTransport.dat path."""
    use_transport(m, case)
    set_main_file_names(m, case, solute="SoluteTransportMain.dat")
    set_coupling(m, case, coupling)
    path = case_dir(m, case) / "LagrangianSoluteTransport.dat"
    cell_y = cell if cell_y is None else cell_y
    for tag, value in (("NTSKIP", ntskip), ("BDT", bdt), ("EDT", end), ("DX", repr(float(cell))),
                       ("DY", repr(float(cell_y))), ("NUMPAR", numpar), ("FACTCONC", repr(float(factconc)))):
        set_tagged_value(path, tag, value)
    if domain is not None:
        set_domain(path, *domain)
    if sources:
        set_sources(path, sources)
    return path


def setup_tracking(m, case, coupling=1, end="10/31/1990_24:00", sources=(), domain=None, soln=1,
                   relskip=1000, outskip=1, numpar=1000, bdt="09/30/1990_24:00"):
    """Simulate the particle tracking of Transport/Case<case> (1: backward, 3:
    forward; no solute transport) from ``bdt`` to ``end``; ``sources`` are
    (x, y, z, start, end) rows. Returns the particle tracking file path."""
    name = "ParticleTrackingBackward.dat" if case == 1 else "ParticleTrackingForward.dat"
    use_transport(m, case)
    set_main_file_names(m, case, tracking=name)
    set_coupling(m, case, coupling)
    path = case_dir(m, case) / name
    for tag, value in (("RELSKIP", relskip), ("OUTSKIP", outskip), ("BDT", bdt), ("EDT", end),
                       ("NUMPAR", numpar), ("SOLNTYPE", soln)):
        set_tagged_value(path, tag, value)
    if domain is not None:
        set_domain(path, *domain)
    if sources:
        set_sources(path, sources)
    return path


def parcel_release(sources, numpar, n_steps):
    """(mass of a parcel, parcels released per time step by each source) computed
    from the inputs as LagrangianSoluteTransport.dat defines them, for sources
    active over all ``n_steps`` daily steps: a source's mass rate is conc / 1000 x
    flow; parcels are shared out in proportion to the mass released, rounded down
    to whole parcels per step, and the total mass is shared by the parcels."""
    rate = np.array([s[3] / 1000.0 * s[4] for s in sources])
    total = rate.sum() * n_steps
    per_step = np.array([int(int(r * n_steps / total * numpar) / n_steps) for r in rate])
    return total / (per_step.sum() * n_steps), per_step


def copy_saved_flow(source, m):
    """Copy the outputs a COUPLOPT 2 run reads (TecPlot velocities, heads at all
    nodes) from the Results folder of ``source`` (a SampleModel or a folder)."""
    src = Path(getattr(source, "dir", source)) / "Results"
    for name in ("TecPlotGWVelocities.out", "GWHeadAll.out"):
        shutil.copy(src / name, m.dir / "Results" / name)


def convert_saved_heads(m, factor, unit):
    """Rewrite Results/GWHeadAll.out of ``m`` with every head multiplied by
    ``factor`` (printed to 10 decimals) and the unit in its header, (UNIT=...),
    set to ``unit``."""
    path = m.dir / "Results" / "GWHeadAll.out"
    out = []
    for line in _read(path):
        if _is_comment(line) or not line.strip():
            out.append(re.sub(r"\(UNIT=[^)]*\)", f"(UNIT={unit})", line))
            continue
        d = DATE.match(line)
        head, rest = (line[:d.end()], line[d.end():]) if d else ("", line)
        vals = " ".join(f"{float(t) * factor:.10f}" for t in rest.split())
        out.append((head if head else " " * 16) + "  " + vals + "\n")
    _write(path, out)


# ----------------------------------------------------------------------
# outputs
# ----------------------------------------------------------------------
def concentrations(path):
    """(grid, dates, values) of a solute transport output: grid holds the x, y,
    z coordinates (of the cell centre), column, row and layer of each grid cell,
    values is (times x cells)."""
    grid, dates, values = {}, [], []
    keys = {"XCOORD": "x", "YCOORD": "y", "ZCOORD": "z", "ROW": "row", "COLUMN": "col",
            "LAYER": "layer", "INDEX": "index"}
    with open(path, encoding="latin-1") as f:
        for line in f:
            if line[:1] in ("C", "c"):
                continue
            m = DATE.match(line)
            if m:
                dates.append(m.group(1))
                values.append([float(t) for t in line[m.end():].split()])
                continue
            toks = line.split()
            if toks and toks[0] in keys:
                grid[keys[toks[0]]] = np.array([float(t) for t in toks[1:]])
    for k in ("col", "row", "layer", "index"):
        grid[k] = grid[k].astype(int)
    return grid, dates, np.array(values)


def particles(path):
    """{time stamp: {id: (x, y, z, layer)}} of a particle tracking output."""
    out = {}
    with open(path, encoding="latin-1") as f:
        for line in f:
            m = DATE.match(line)
            if not m:
                continue
            toks = line[m.end():].split()
            out.setdefault(m.group(1), {})[int(toks[0])] = (float(toks[1]), float(toks[2]),
                                                           float(toks[3]), int(toks[4]))
    return out


def tecplot_velocities(path, n_nodes, n_layers):
    """[(time stamp, array (layers, 3, nodes))] of the velocity zones of a TecPlot
    velocity output (VX, VY, VZ of each layer), without the first zone (the grid)."""
    zones, cur, vals = [], None, []
    with open(path, encoding="latin-1") as f:
        for line in f:
            if line.startswith("ZONE") and "DATAPACKING=BLOCK" in line:
                cur, vals = re.search(r'T="([^"]+)"', line).group(1), []
            elif line.startswith("TEXT"):
                if cur is not None:
                    zones.append((cur, np.array(vals).reshape(n_layers, 3, n_nodes)))
                cur = None
            elif cur is not None:
                vals += [float(t) for t in line.split()]
    if cur is not None:
        zones.append((cur, np.array(vals).reshape(n_layers, 3, n_nodes)))
    return zones


def step_blocks(log):
    """The simulation log split at each '*   TIME STEP n AT date' line:
    [(date, text)]."""
    parts = re.split(r"\*\s+TIME STEP \d+ AT (\S+)", log)
    return list(zip(parts[1::2], parts[2::2]))


def log_counts(text, what):
    """The integers logged as '<what>: n' in ``text`` (e.g. 'Number of parcels released')."""
    return [int(v) for v in re.findall(re.escape(what) + r"\s*:\s*(-?\d+)", text)]


# ----------------------------------------------------------------------
# independent geometry
# ----------------------------------------------------------------------
def element_of(x, y):
    """(column, row) of the SampleModel element containing (x, y)."""
    return int((x - X0) // DXE), int((y - Y0) // DXE)


def element_nodes(i, j):
    """0-based node indices of element (column i, row j): lower left, lower right,
    upper right, upper left."""
    n = NCOL + 1
    return [j * n + i, j * n + i + 1, (j + 1) * n + i + 1, (j + 1) * n + i]


def bilinear(nodal, x, y):
    """Bilinear interpolation of nodal values (..., nodes) at (x, y): the finite
    element interpolation within a square element."""
    i, j = element_of(x, y)
    xi = (x - (X0 + i * DXE)) / DXE
    eta = (y - (Y0 + j * DXE)) / DXE
    w = np.array([(1 - xi) * (1 - eta), xi * (1 - eta), xi * eta, (1 - xi) * eta])
    return np.asarray(nodal)[..., element_nodes(i, j)] @ w
