"""Rewrite the SampleModel's groundwater inputs: wells, boundary conditions,
subsidence versions and small watershed versions.

The SampleModel pumps only at elements, specifies heads on its west (constant)
and east (time series) edges, simulates subsidence with v4.0 and small
watersheds with v4.0. The helpers below describe the same system in another
form (element pumping as wells, a constant boundary condition as a time
series, subsidence v4.1/v5.0/v5.1, small watersheds v4.1) or add a feature
whose effect is known (a zero specified flow, a zero conductance), so the
tests can require the outputs that must follow.

Input layouts are those the Fortran readers expect (the user's manual agrees
except where noted):

- well file (Class_Well.f90 Well_New): NWELL, FACTXY, FACTRW, FACTLT; per well
  ``ID X Y RWELL PERFT PERFB`` (elevations if PERFB < PERFT, else depths);
  per well ``ID ICOLWL FRACWL IOPTWL TYPDSTWL DSTWL ICFIRIGWL ICADJWL ICWLMAX
  FWLMAX``; NGRP and the element groups.
- element pumping file (Class_ElementPumping.f90): NSINK; per pump ``ID ICOLSK
  FRACSK IOPTSK FRACSKL(1..NL) TYPDSTSK DSTSK ICFIRIGSK ICADJSK ICSKMAX
  FSKMAX``; NGRP and groups.
- pumping main file (Package_AppPumping.f90 New): version, WELLFL, ELEMPUMPFL,
  PUMPFL, PUMPOUTFL, then (fork) PUMPDIST and PUMPDISTFL.
- boundary conditions (Class_LayerBC.f90): specified flow ``NQB FACT TUNIT``,
  rows ``INODE ILAYER ITSCOL BQ``; specified head ``NHB FACT``, rows ``INODE
  ILAYER ITSCOL BH``; general head ``NGB FACTH FACTC TUNITC``, rows ``INODE
  ILAYER ITSCOL BH BC``; constrained general head ``NCGB FACTH FACTVL TUNITVL
  FACTC TUNITC``, rows ``INODE ILAYER ITSCOL BH BC LBH ITSCOLF CFLOW``; time
  series ``NBTSD FACTHTS FACTQTS NSPHTS NFQHTS DSSFL`` and rows.
- subsidence (Class_AppSubsidence_v40/v41/v50/v51.f90): v4.0 ``INISUBFL
  TPSOUTFL FNSUBFL FACTLTOU UNITLTOU``, hydrographs, ``NGROUP``, factors ``FX
  FSCE FSCI FDC FDCMIN FHC`` and per parametric node ``SCE SCI DC DCMIN HC``
  per layer; v4.1 adds the all-node subsidence output file before INISUBFL;
  v5.0 adds SUBDZ after UNITLTOU, the factor FKV, an optional line TUNITKV
  after the factors (the fork's: without it KV is per time step), the
  parameters KV NEQ, and optional initial interbed heads at the end; v5.1 is v5.0 with the
  all-node output file before INISUBFL.
- small watersheds (Class_AppSmallWatershed_v40/v41.f90): v4.1 reads ICOLKC
  (crop/habitat coefficient column) after ICOLET in the root zone rows, and
  needs the crop/habitat coefficient file of the simulation main file.
"""
from pathlib import Path

import numpy as np

from . import _is_comment, _read, _write


# ----------------------------------------------------------------------
# generic edits
# ----------------------------------------------------------------------
def _data_index(lines):
    return [i for i, l in enumerate(lines) if l.strip() and not _is_comment(l)]


def _tag(line):
    if "/" not in line:
        return ""
    f = line.split("/", 1)[1].split()
    return f[0] if f else ""


def set_entry(path, tag, value):
    """Set the value of the (non-comment) ``value / TAG`` line, which may be blank."""
    lines = _read(path)
    hits = [i for i in _data_index(lines) if _tag(lines[i]) == tag]
    if len(hits) != 1:
        raise ValueError(f"{path}: expected one '/ {tag}' line, found {len(hits)}")
    i = hits[0]
    rest = lines[i][lines[i].index("/"):]
    lines[i] = f"    {value}".ljust(48) + "  " + rest
    _write(path, lines)


def _fmt(x):
    return repr(float(x))


def daily_dates(start_mm_dd_yyyy, n):
    """IWFM time stamps of ``n`` consecutive days, the first ending ``start``."""
    import datetime as dt
    m, d, y = (int(x) for x in start_mm_dd_yyyy.split("/"))
    t0 = dt.date(y, m, d)
    return [(t0 + dt.timedelta(days=k)).strftime("%m/%d/%Y") + "_24:00" for k in range(n)]


# ----------------------------------------------------------------------
# grid geometry
# ----------------------------------------------------------------------
def element_geometry(model):
    """{element id: (vertex node ids, centroid x, centroid y)}; the centroid is the
    vertex average, where the element's finite element shape functions are all
    equal (0.25 for a quadrilateral, 1/3 for a triangle)."""
    ids, x, y = model.nodes()
    pos = {int(n): k for k, n in enumerate(ids)}
    eids, verts, _ = model.elements()
    out = {}
    for e, v in zip(eids, verts):
        v = [int(n) for n in v if n > 0]
        out[int(e)] = (v, float(np.mean([x[pos[n]] for n in v])), float(np.mean([y[pos[n]] for n in v])))
    return out


def node_strata(model):
    """{node id: (ground surface, [layer tops], [layer bottoms])} in model units."""
    ids, gse, tops, bots = model.strata()
    return {int(n): (gse[k], tops[:, k], bots[:, k]) for k, n in enumerate(ids)}


# ----------------------------------------------------------------------
# pumping: element pumps and wells
# ----------------------------------------------------------------------
PUMP_MAIN = Path("GW") / "Pump_MAIN.dat"
ELEM_PUMP = Path("GW") / "ElemPump.dat"
WELLS = Path("GW") / "Wells.dat"


class _ElemPumpFile:
    """The element pumping file: the pump rows (as numeric fields) and the group lines."""

    def __init__(self, path, n_layers):
        self.path = path
        self.lines = _read(path)
        d = _data_index(self.lines)
        self.nsink = int(self.lines[d[0]].split()[0])
        self.rows = d[1:1 + self.nsink]
        self.fields = [self.lines[i].split() for i in self.rows]
        for f in self.fields:
            if len(f) != 10 + n_layers:
                raise ValueError(f"{path}: expected {10 + n_layers} fields, got {f}")
        self.nl = n_layers
        self.rest = d[1 + self.nsink:]          # NGRP and the group lines

    def set_layer_fractions(self, fractions):
        for i, f in zip(self.rows, self.fields):
            f[4:4 + self.nl] = [_fmt(v) for v in fractions]
            self.lines[i] = "    " + "    ".join(f) + "\n"
        _write(self.path, self.lines)

    def pumps(self):
        """[(id, [ICOL FRAC IOPT], [TYPDST DST ICFIRIG ICADJ ICMAX FMAX])] as text."""
        return [(int(f[0]), f[1:4], f[4 + self.nl:]) for f in self.fields]

    def groups(self):
        return [self.lines[i] for i in self.rest]


def set_elem_pump_layer_fractions(model, fractions):
    """Set FRACSKL (one value per layer) of every element pump, or {element: fractions}."""
    nl = len(node_strata(model)[1][1])
    ep = _ElemPumpFile(model.sim / ELEM_PUMP, nl)
    if isinstance(fractions, dict):
        edit_elem_pumps(model, lambda f: f[:4] + [_fmt(v) for v in fractions[int(f[0])]] + f[4 + nl:])
    else:
        ep.set_layer_fractions(fractions)


def edit_elem_pumps(model, edit, groups=None):
    """Rewrite each element pump row as ``edit(fields)`` (text fields); ``groups``
    ({group id: [element ids]}) replaces the element groups (NGRP and lists)."""
    nl = len(node_strata(model)[1][1])
    ep = _ElemPumpFile(model.sim / ELEM_PUMP, nl)
    for i, f in zip(ep.rows, ep.fields):
        ep.lines[i] = "    " + "    ".join(edit(list(f))) + "\n"
    lines = ep.lines
    if groups is not None:
        g = [f"    {len(groups)}    / NGRP\n"]
        for gid, els in groups.items():
            g.append(f"    {gid}   {len(els)}   {els[0]}\n")
            g += [f"                 {e}\n" for e in els[1:]]
        lines = lines[:ep.rest[0]] + g
    _write(ep.path, lines)


def elem_pump_fields(model):
    """The element pump rows as text fields."""
    nl = len(node_strata(model)[1][1])
    return _ElemPumpFile(model.sim / ELEM_PUMP, nl).fields


def well_screen(model, element, layers, margin=1.0):
    """(top, bottom) elevations of a screen inside ``layers`` (contiguous, 1-based)
    at every vertex of ``element``: from ``margin`` below the lowest top of the
    first layer to ``margin`` above the highest bottom of the last."""
    geo = element_geometry(model)[element]
    st = node_strata(model)
    top = min(st[n][1][layers[0] - 1] for n in geo[0]) - margin
    bot = max(st[n][2][layers[-1] - 1] for n in geo[0]) + margin
    if not top > bot:
        raise ValueError(f"element {element}: no room for a screen in layers {layers}")
    return top, bot


def well_layer_factors(model, element, top, bottom, radius):
    """The layer factors Class_Well.f90 (Well_) computes for a well at the element's
    centroid screened from ``top`` to ``bottom`` (elevations) with radius ``radius``.

    For each layer from the one holding the screen top to the one holding the
    screen bottom (a layer spans from the bottom of the layer above, or the
    ground surface, to its own bottom: Stratigraphy GetLayerNumberForElevation):
    screen length L in the layer, thickness T from the previous layer's bottom
    (from the top of layer 1 for the first layer, whatever layer that is), f = L/T
    and factor f (1 + 7 sqrt(r / (2 L)) cos(pi/2 f)); then normalized. The shape
    functions at the centroid are equal, so elevations there are vertex averages.
    """
    geo = element_geometry(model)[element]
    st = node_strata(model)
    n_layers = len(st[geo[0][0]][1])
    avg = lambda which, k=None: float(np.mean([st[n][which] if k is None else st[n][which][k]  # noqa: E731
                                               for n in geo[0]]))
    bounds = [avg(0)] + [avg(2, k) for k in range(n_layers)]

    def layer_of(z):
        return next(k for k in range(n_layers) if bounds[k] >= z >= bounds[k + 1])

    factors = np.zeros(n_layers)
    t, aq_top = top, avg(1, 0)
    for k in range(layer_of(top), layer_of(bottom) + 1):
        aq_bot = avg(2, k)
        b = max(bottom, aq_bot)
        length, thick = t - b, aq_top - aq_bot
        if thick > 0:
            frac = length / thick
            if frac > 0:
                factors[k] = frac * (1 + 7 * np.sqrt(radius / (2 * length)) * np.cos(np.pi / 2 * frac))
        t, aq_top = b, aq_bot
    return factors / factors.sum()


def elem_pumps_to_wells(model, layers=(1,), radius=1.0, screens=None):
    """Replace every element pump by a well at its element's centroid, with the same
    pumping column, fraction, distribution option, destination, irrigation
    fraction and adjustment columns and maximum pumping, screened in ``layers``
    (``screens``: {element: (top, bottom)} instead). The element pumping file is
    dropped from the pumping main file. Well IDs are the element IDs. Returns
    {element: (top, bottom)}."""
    nl = len(node_strata(model)[1][1])
    ep = _ElemPumpFile(model.sim / ELEM_PUMP, nl)
    geo = element_geometry(model)
    screens = dict(screens or {})
    rows1, rows2 = [], []
    for eid, head, tail in ep.pumps():
        if eid not in screens:
            screens[eid] = well_screen(model, eid, list(layers))
        top, bot = screens[eid]
        _, x, y = geo[eid]
        rows1.append(f"    {eid}   {_fmt(x)}   {_fmt(y)}   {_fmt(2 * radius)}   {_fmt(top)}   {_fmt(bot)}\n")
        rows2.append(f"    {eid}   " + "   ".join(head + tail) + "\n")
    lines = ["C  wells written from the element pumping file\n",
             f"    {len(rows1)}      / NWELL\n", "    1.0     / FACTXY\n", "    1.0     / FACTRW\n",
             "    1.0     / FACTLT\n", "C  ID  X  Y  RWELL  PERFT  PERFB\n"] + rows1 + \
            ["C  ID ICOLWL FRACWL IOPTWL TYPDSTWL DSTWL ICFIRIGWL ICADJWL ICWLMAX FWLMAX\n"] + rows2 + \
            ep.groups()
    _write(model.sim / WELLS, lines)
    set_entry(model.sim / PUMP_MAIN, "WELLFL", str(WELLS))
    set_entry(model.sim / PUMP_MAIN, "ELEMPUMPFL", "")
    return screens


def set_pump_dist(model, option, file=""):
    """Append (or set) PUMPDIST and PUMPDISTFL to the pumping main file."""
    path = model.sim / PUMP_MAIN
    lines = _read(path)
    d = _data_index(lines)
    tags = [_tag(lines[i]) for i in d]
    if "PUMPDIST" in tags:
        set_entry(path, "PUMPDIST", str(option))
        set_entry(path, "PUMPDISTFL", file)
        return
    if tags[-1] != "PUMPOUTFL":
        raise ValueError(f"{path}: expected PUMPOUTFL last, got {tags}")
    lines = lines[:d[-1] + 1] + [f"    {option}".ljust(36) + "  / PUMPDIST\n",
                                 f"    {file}".ljust(36) + "  / PUMPDISTFL\n"] + lines[d[-1] + 1:]
    _write(path, lines)


def write_pump_dist_heads(path, stamps, heads):
    """A pumping distribution heads file for PUMPDIST 2 (Class_BasePumpDist.f90: Fortran
    stream binary, native byte order): INTEGER(4) version 1, nodes, layers; per time
    step INTEGER(4) step number, CHARACTER(16) time stamp, INTEGER(4) flag and, when
    the flag is 1, REAL(8) heads(nodes, layers) in column-major order. ``heads``: per
    step None (flag 0: split with the run's own heads) or an array (nodes x layers)."""
    shape = next(np.shape(x) for x in heads if x is not None)
    with open(path, "wb") as f:
        np.array([1, shape[0], shape[1]], dtype=np.int32).tofile(f)
        for step, (stamp, x) in enumerate(zip(stamps, heads), start=1):
            np.array([step], dtype=np.int32).tofile(f)
            f.write(str(stamp).ljust(16)[:16].encode("ascii"))
            np.array([0 if x is None else 1], dtype=np.int32).tofile(f)
            if x is not None:
                np.asarray(x, dtype=np.float64).T.tofile(f)


# ----------------------------------------------------------------------
# boundary conditions
# ----------------------------------------------------------------------
BC_MAIN = Path("GW") / "BC_MAIN.dat"
SPEC_HEAD = Path("GW") / "SpecHeadBC.dat"
TS_BC = Path("GW") / "BoundTSD.dat"


def _write_bc(model, tag, name, header, rows):
    path = model.sim / "GW" / name
    _write(path, [f"    {h}\n" for h in header] + [f"    {r}\n" for r in rows])
    set_entry(model.sim / BC_MAIN, tag, str(Path("GW") / name))


def add_specified_flow_bc(model, rows, fact=1.0, tunit="1day"):
    """Specified flow b.c.: rows (node, layer, ts column, flow)."""
    _write_bc(model, "SPFLOWFL", "SpecFlowBC.dat",
              [f"{len(rows)}  / NQB", f"{fact}  / FACT", f"{tunit}  / TUNIT"],
              [f"{n}  {l}  {c}  {_fmt(q)}" for n, l, c, q in rows])


def add_general_head_bc(model, rows, facth=1.0, factc=1.0, tunitc="1day"):
    """General head b.c.: rows (node, layer, ts column, head, conductance)."""
    _write_bc(model, "GHBCFL", "GHBC.dat",
              [f"{len(rows)}  / NGB", f"{facth}  / FACTH", f"{factc}  / FACTC", f"{tunitc}  / TUNITC"],
              [f"{n}  {l}  {c}  {_fmt(h)}  {_fmt(k)}" for n, l, c, h, k in rows])


def add_constrained_general_head_bc(model, rows, facth=1.0, factvl=1.0, tunitvl="1day",
                                    factc=1.0, tunitc="1day"):
    """Constrained general head b.c.: rows (node, layer, ts column, head, conductance,
    limiting head, max flow ts column, max flow)."""
    _write_bc(model, "CONGHBCFL", "ConGHBC.dat",
              [f"{len(rows)}  / NCGB", f"{facth}  / FACTH", f"{factvl}  / FACTVL", f"{tunitvl}  / TUNITVL",
               f"{factc}  / FACTC", f"{tunitc}  / TUNITC"],
              [f"{n}  {l}  {c}  {_fmt(h)}  {_fmt(k)}  {_fmt(lh)}  {cf}  {_fmt(q)}"
               for n, l, c, h, k, lh, cf, q in rows])


def specified_heads(model):
    """Rows (node, layer, ts column, head) of the specified head file, as text, and FACT."""
    lines = _read(model.sim / SPEC_HEAD)
    d = _data_index(lines)
    n = int(lines[d[0]].split()[0])
    return [tuple(lines[i].split()[:4]) for i in d[2:2 + n]], lines[d[1]].split()[0]


def set_specified_heads(model, rows, fact="1.0"):
    path = model.sim / SPEC_HEAD
    _write(path, [f"    {len(rows)}    / NHB\n", f"    {fact}    / FACT\n"] +
           [f"    {n}   {l}   {c}   {h}\n" for n, l, c, h in rows])
    set_entry(model.sim / BC_MAIN, "SPHEADFL", str(SPEC_HEAD))


def ts_bc(model):
    """(header values [NBTSD FACTHTS FACTQTS NSPHTS NFQHTS], rows [(date, [values as text])])."""
    lines = _read(model.sim / TS_BC)
    d = _data_index(lines)
    head = [lines[i].split()[0] for i in d[:5]]
    rows = [(lines[i].split()[0], lines[i].split()[1:]) for i in d[5:] if "_" in lines[i].split()[0]]
    return head, rows


def set_ts_bc(model, rows, facths="1.0", factqts="1.0"):
    """Write the time series b.c. file: rows [(date, [values])] (values as text or numbers)."""
    ncol = len(rows[0][1])
    lines = [f"    {ncol}   / NBTSD\n", f"    {facths}   / FACTHTS\n", f"    {factqts}   / FACTQTS\n",
             "    1   / NSPHTS\n", "    0   / NFQHTS\n", "        / DSSFL\n"]
    lines += [f"    {d}   " + "   ".join(v if isinstance(v, str) else _fmt(v) for v in vals) + "\n"
              for d, vals in rows]
    _write(model.sim / TS_BC, lines)
    set_entry(model.sim / BC_MAIN, "TSBCFL", str(TS_BC))


def boundary_flow_nodes(model):
    """[(layer, node)] of the boundary flow hydrographs (BoundaryFlow.out columns)."""
    lines = _read(model.sim / BC_MAIN)
    d = _data_index(lines)
    k = next(j for j, i in enumerate(d) if _tag(lines[i]) == "NOUTB")
    n = int(lines[d[k]].split()[0])
    return [(int(lines[i].split()[1]), int(lines[i].split()[2])) for i in d[k + 2:k + 2 + n]]


def set_boundary_flow_nodes(model, nodes):
    """Replace the boundary flow hydrographs by [(layer, node)]."""
    path = model.sim / BC_MAIN
    lines = _read(path)
    d = _data_index(lines)
    k = next(j for j, i in enumerate(d) if _tag(lines[i]) == "NOUTB")
    n = int(lines[d[k]].split()[0])
    new = [f"     {j + 1}      {l}      {nd}      BCFlow{j + 1}\n" for j, (l, nd) in enumerate(nodes)]
    lines = lines[:d[k + 2]] + new + lines[d[k + 2 + n - 1] + 1:]
    lines[d[k]] = f"    {len(nodes)}".ljust(32) + "/ NOUTB\n"
    _write(path, lines)


# ----------------------------------------------------------------------
# text outputs
# ----------------------------------------------------------------------
def read_ts_output(path):
    """A time series text output (GWHeadAll.out, BoundaryFlow.out, ...): (time stamps,
    values (steps x rows-per-step x columns)). A record may continue on lines
    that start with blanks (one line per layer in GWHeadAll.out)."""
    stamps, records = [], []
    for line in _read(path):
        if line.startswith(("*", "C", "c")) or not line.strip():
            continue
        f = line.split()
        if "_" in f[0] and "/" in f[0]:
            stamps.append(f[0])
            records.append([[float(v) for v in f[1:]]])
        elif records:
            records[-1].append([float(v) for v in f])
    return stamps, np.array(records)


def hdf_roundoff_differences(dir_a, dir_b, names, rtol=1e-10):
    """Differences between the HDF files ``names`` of two results folders beyond
    ``rtol`` times the largest value in the whole file (discrepancy and shortage
    columns are round-off noise themselves, so a per-column scale would not do);
    non-float data sets must be equal."""
    import h5py

    def load(path):
        d = {}
        with h5py.File(path, "r") as f:
            f.visititems(lambda n, o: d.__setitem__(n, o[()]) if isinstance(o, h5py.Dataset) else None)
        return d
    diffs = []
    for name in names:
        a, b = load(Path(dir_a) / name), load(Path(dir_b) / name)
        floats = [v for k, v in a.items() if v.dtype.kind == "f" and v.size and not k.startswith("Attributes")]
        scale = max((np.abs(v).max() for v in floats), default=0.0)
        for k in sorted(set(a) | set(b)):
            if k not in a or k not in b or a[k].shape != b[k].shape:
                diffs.append(f"{name}/{k}: not in both, or shapes differ")
            elif a[k].dtype.kind != "f" or k.startswith("Attributes"):
                if not np.array_equal(a[k], b[k]):
                    diffs.append(f"{name}/{k}: differs")
            elif a[k].size and np.abs(a[k] - b[k]).max() > rtol * scale:
                diffs.append(f"{name}/{k}: differs by {np.abs(a[k] - b[k]).max():.3e} (file scale {scale:.3e})")
    return diffs


def zbudget_differences(path_a, path_b, rename=(), rtol=0.0):
    """Differences between the data sets (not the attributes) of two Z-Budget HDF
    files, after renaming data sets of the second: ``rename`` is [(old, new)]
    substrings. Data sets in only one file are listed with their largest value.
    rtol 0 asks for identical values, else for differences within rtol times the
    largest value in the file."""
    from .rootzone import zbudget_tables
    a = zbudget_tables(path_a)
    b = {}
    for k, v in zbudget_tables(path_b).items():
        for old, new in rename:
            k = k.replace(old, new)
        b[k] = v
    scale = max((np.abs(v).max() for v in a.values() if v.dtype.kind == "f" and v.size), default=0.0)
    diffs = []
    for k in sorted(set(a) | set(b)):
        if k not in a or k not in b:
            v = a.get(k, b.get(k))
            diffs.append(f"{k}: only in {'a' if k in a else 'b'} (largest {np.abs(v).max() if v.size else 0})")
        elif a[k].shape != b[k].shape:
            diffs.append(f"{k}: shapes differ")
        elif rtol == 0.0:
            if not np.array_equal(a[k], b[k]):
                diffs.append(f"{k}: differs")
        elif a[k].size and np.abs(a[k] - b[k]).max() > rtol * scale:
            diffs.append(f"{k}: differs by {np.abs(a[k] - b[k]).max():.3e}")
    return diffs


def read_elem_well_pumping(path):
    """ElemWellPumping.out: {(type, element or well id): values per time step}, type one
    of Elem_Ag, Elem_Urb, Well_Ag, Well_Urb."""
    types = ids = None
    rows = []
    for line in _read(path):
        f = line.split()
        if line.startswith("C") and len(f) > 2 and f[1] == "TYPE":
            types = f[2:]
        elif line.startswith("C") and len(f) > 2 and f[1] == "ELEMENT/WELL":
            ids = [int(v) for v in f[2:]]
        elif f and "_" in f[0] and "/" in f[0]:
            rows.append([float(v) for v in f[1:]])
    data = np.array(rows)
    return {(t, i): data[:, k] for k, (t, i) in enumerate(zip(types, ids))}


# ----------------------------------------------------------------------
# subsidence
# ----------------------------------------------------------------------
SUBS = Path("GW") / "Subsidence.dat"


class _Subsidence:
    """The SampleModel's v4.0 subsidence main file, parsed in the order IWFM reads it
    (Class_AppSubsidence_v40.f90 ReadSubsidenceConfig_v40)."""

    def __init__(self, path):
        self.path = path
        self.lines = _read(path)
        if not self.lines[0].startswith("#4.0"):
            raise ValueError(f"{path}: expected version 4.0, got {self.lines[0]!r}")
        d = _data_index(self.lines)[1:]
        self.files = d[0:3]                        # INISUBFL TPSOUTFL FNSUBFL
        self.unitltou = d[4]
        nouts = int(self.lines[d[5]].split()[0])
        self.hyd = d[5:5 + 3 + nouts]              # NOUTS FACTXY SUBHYDOUTFL rows
        k = 5 + 3 + nouts
        self.ngroup = int(self.lines[d[k]].split()[0])
        if self.ngroup != 1:
            raise ValueError(f"{path}: expected one parametric grid group")
        self.factors = d[k + 1]
        self.nodes_range = d[k + 2]
        ndp = int(self.lines[d[k + 3]].split()[0])
        nep = int(self.lines[d[k + 4]].split()[0])
        if ndp != 1 or nep != 0:
            raise ValueError(f"{path}: expected one parametric node (NDP 1, NEP 0)")
        self.param = [d[k + 5]]                    # node row: ID X Y and layer 1
        j = k + 6
        while j < len(d) and len(self.lines[d[j]].split()) == len(self.lines[d[k + 5]].split()) - 3:
            self.param.append(d[j])                # one row per further layer
            j += 1

    def param_values(self):
        """Per layer [SCE SCI DC DCMIN HC] as text; and the node's ID X Y."""
        first = self.lines[self.param[0]].split()
        rows = [first[3:]] + [self.lines[i].split() for i in self.param[1:]]
        return first[:3], rows

    def factor_values(self):
        return self.lines[self.factors].split()


def subsidence_parameters(model):
    """(factors [FX FSCE FSCI FDC FDCMIN FHC], per layer [SCE SCI DC DCMIN HC]) as text."""
    s = _Subsidence(model.sim / SUBS)
    return s.factor_values(), s.param_values()[1]


def convert_subsidence(model, version, all_subs_file="", interbed_dz=None, kv=None, neq=None,
                       factor_kv="1.0", scale_storage=1.0, tunit_kv=None):
    """Rewrite the v4.0 subsidence main file as ``version`` ('4.1', '5.0' or '5.1').

    4.1: v4.0 plus the all-node subsidence output file (``all_subs_file``, may be blank).
    5.0/5.1: delay interbeds with discretization length ``interbed_dz``, vertical
    conductivity ``kv`` (per layer, text) with factor ``factor_kv`` and ``neq``
    equivalent interbeds (per layer), and the time unit of ``kv`` ``tunit_kv``
    (TUNITKV, a line after the factors; none: per time step); 5.1 adds the
    all-node output file.
    ``scale_storage`` multiplies the storage coefficient factors FSCE and FSCI
    (a power of two keeps the products exact).
    """
    if version not in ("4.1", "5.0", "5.1"):
        raise ValueError(version)
    s = _Subsidence(model.sim / SUBS)
    lines = list(s.lines)
    fx = s.factor_values()
    if scale_storage != 1.0:
        fx[1], fx[2] = _fmt(float(fx[1]) * scale_storage), _fmt(float(fx[2]) * scale_storage)
    lines[0] = f"#{version}\n"
    if version in ("4.1", "5.1"):
        lines[0] += f"    {all_subs_file}".ljust(47) + "/ ALLSUBSOUTFL\n"
    if version == "4.1":
        lines[s.factors] = "   " + "   ".join(fx) + "\n"
        _write(model.sim / SUBS, lines)
        return
    xy, layers = s.param_values()
    nl = len(layers)
    kv = [kv] * nl if isinstance(kv, str) else list(kv)
    neq = [neq] * nl if isinstance(neq, str) else list(neq)
    lines[s.unitltou] += f"    {interbed_dz}".ljust(47) + "/ SUBDZ\n"
    lines[s.factors] = "   " + "   ".join(fx + [factor_kv]) + "\n"
    if tunit_kv:
        lines[s.factors] += f"    {tunit_kv}".ljust(47) + "/ TUNITKV\n"
    lines[s.param[0]] = "    " + "   ".join(xy + layers[0] + [kv[0], neq[0]]) + "\n"
    for k, i in enumerate(s.param[1:], start=1):
        lines[i] = "    " + " " * 30 + "   ".join(layers[k] + [kv[k], neq[k]]) + "\n"
    # nothing after the parameters: v5.0 would read initial interbed heads there
    _write(model.sim / SUBS, lines[:s.param[-1] + 1])


# ----------------------------------------------------------------------
# small watersheds
# ----------------------------------------------------------------------
SWSHED = Path("SWShed.dat")


def _swshed_rootzone_rows(lines):
    d = _data_index(lines)
    k = next(j for j, i in enumerate(d) if _tag(lines[i]) == "TUNITK")
    nsw = int(lines[next(i for i in d if _tag(lines[i]) == "NSW")].split()[0])
    return d[k + 1:k + 1 + nsw]


def swshed_et_columns(model):
    """{small watershed id: ICOLET} of the v4.0 small watershed file."""
    lines = _read(model.sim / SWSHED)
    return {int(lines[i].split()[0]): int(lines[i].split()[3]) for i in _swshed_rootzone_rows(lines)}


def set_swshed_et_columns(model, columns):
    """Set ICOLET ({id: column}) in the v4.0 small watershed file."""
    path = model.sim / SWSHED
    lines = _read(path)
    for i in _swshed_rootzone_rows(lines):
        f = lines[i].split()
        if int(f[0]) in columns:
            f[3] = str(columns[int(f[0])])
            lines[i] = "    " + "    ".join(f) + "\n"
    _write(path, lines)


def convert_swshed_to_v41(model, kc_columns=1):
    """v4.1: the root zone rows get ICOLKC (an int, or {id: column}) after ICOLET.
    The crop/habitat coefficient file must be set (set_crop_coeff_file)."""
    path = model.sim / SWSHED
    lines = _read(path)
    if not lines[0].startswith("#4.0"):
        raise ValueError(lines[0])
    lines[0] = "#4.1\n"
    for i in _swshed_rootzone_rows(lines):
        f = lines[i].split()
        if len(f) != 12:
            raise ValueError(f"{path}: expected 12 root zone fields, got {f}")
        col = kc_columns if isinstance(kc_columns, int) else kc_columns[int(f[0])]
        lines[i] = "    " + "    ".join(f[:4] + [str(col)] + f[4:]) + "\n"
    _write(path, lines)


def set_crop_coeff_file(model, columns, name="CropCoeff.dat"):
    """Write a constant crop/habitat coefficient file (one value per column) and name
    it in the simulation main file (line 12)."""
    _write(model.sim / name, [f"    {len(columns)}   / NCFF\n", "    1   / NSPCFF\n", "    0   / NFQCFF\n",
                              "        / DSSFL\n",
                              "    12/31/2500_24:00   " + "   ".join(_fmt(c) for c in columns) + "\n"])
    lines = _read(model.main)
    hits = [i for i, l in enumerate(lines) if not _is_comment(l) and "/12:" in l.replace(" ", "")]
    assert len(hits) == 1, hits
    i = hits[0]
    lines[i] = f"     {name}" + lines[i][len(f"     {name}"):]
    _write(model.main, lines)


def add_et_column(model, source_column, factor):
    """Append to Simulation/ET.dat a column equal to ``source_column`` (1-based) times
    ``factor``; returns the new column's number."""
    path = model.sim / "ET.dat"
    lines = _read(path)
    d = _data_index(lines)
    ncol = int(lines[d[0]].split()[0])
    lines[d[0]] = f"          {ncol + 1}".ljust(53) + "/ NCOLET\n"
    for i in d:
        f = lines[i].split()
        if "_" in f[0] and "/" in f[0]:
            if len(f) != ncol + 1:
                raise ValueError(f"{path}: expected {ncol} values, got {lines[i]!r}")
            lines[i] = lines[i].rstrip("\r\n") + "   " + _fmt(float(f[source_column]) * factor) + "\n"
    _write(path, lines)
    return ncol + 1
