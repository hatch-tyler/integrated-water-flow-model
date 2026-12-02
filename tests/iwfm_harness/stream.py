"""Rewrite the SampleModel's stream component (v4.0) in other stream versions.

The stream version is set twice: by the first line of the preprocessor stream
configuration file (Preprocessor/Stream.dat) and of the simulation stream main
file (Simulation/Stream/Stream_MAIN.dat). The two must agree (the simulation
stops with "Stream Component versions used in Pre-Processor and Simulation must
match!"), so every converter rewrites both.

What the versions read differently (Class_AppStream_v4*.f90 and
Class_StrmGWConnector_v4*.f90):

- v4.0: one gw node per stream node (preprocessor: ``IR IGW``); rating tables
  ``ID BOTR HRTB QRTB``; main file bed parameters ``IR CSTRM DSTRM WETPR`` with
  a constant wetted perimeter.
- v4.1: as v4.0, but the wetted perimeter is a third rating table column
  (``ID BOTR HRTB QRTB WPTB``, scaled by FACTLT) and the main file has
  ``IR CSTRM DSTRM`` only.
- v4.2: a stream node may have several gw nodes (``IR IGW1 IGW2 ...``), rating
  tables as v4.0, and the main file lists ``IR WETPR IGW CSTRM DSTRM`` for the
  first gw node and ``[WETPR] IGW CSTRM DSTRM`` for each further one.
- v4.21: v4.2 with the wetted perimeter as a rating table column (as v4.1) and
  gw nodes ranked by the order they are flooded (``IR IGW1 IGW2 ... RANK1
  RANK2 ...``); the main file lists ``IR IGW CSTRM DSTRM`` then ``IGW CSTRM
  DSTRM``. Not described in the user's manual.

With a constant wetted perimeter and one gw node per stream node every version
describes the SampleModel's system. The converters below keep every value as
written (the numbers are moved, not reformatted), so the inputs IWFM reads are
the same numbers.
"""
from . import _is_comment, _read, _write

PP_FILE = "Stream.dat"
MAIN_FILE = "Stream_MAIN.dat"


def _data_index(lines):
    """Indices of data lines: not comments, not blank (the version line counts)."""
    return [i for i, l in enumerate(lines) if l.strip() and not _is_comment(l)]


def _tag_value(line):
    return line.split("/")[0].strip()


def _tag(line):
    """The label of a ``value / LABEL`` line ('' if none)."""
    if "/" not in line:
        return ""
    f = line.split("/", 1)[1].split()
    return f[0] if f else ""


def _set_version(lines, old, new):
    assert lines[0].startswith("#" + old), lines[0]
    lines[0] = f"#{new}\n"


def _row(fields):
    return "     " + "    ".join(fields) + "\n"


# ----------------------------------------------------------------------
# preprocessor stream configuration (Stream.dat)
# ----------------------------------------------------------------------
class _PPStream:
    """The SampleModel's v4.0 stream configuration file, parsed in the order IWFM
    reads it (Class_AppStream_v40.f90 ReadStreamConfigData, ReadStreamRatingTables)."""

    def __init__(self, path):
        self.path = path
        self.lines = _read(path)
        d = _data_index(self.lines)
        k = 1                                        # d[0] is the version line
        self.version = self.lines[d[0]].strip()[1:]
        n_reaches = int(_tag_value(self.lines[d[k]]))
        if self.version == "5.0":                    # no rating tables (ReadStreamConfigData, v5.0)
            self.nrtb = self.nrtb_row = None
            k += 1
        else:
            self.nrtb_row = d[k + 1]
            self.nrtb = int(_tag_value(self.lines[d[k + 1]]))
            k += 2
        self.node_rows = []                          # line index of each "IR IGW" row
        self.gw_node = {}                            # stream node id -> gw node id
        self.reaches = []                            # stream node ids of each reach, upstream first
        for _ in range(n_reaches):
            n_nodes = int(self.lines[d[k]].split()[1])
            k += 1
            self.reaches.append([])
            for _ in range(n_nodes):
                f = self.lines[d[k]].split()
                if len(f) != 2:
                    raise ValueError(f"{path}: expected 'IR IGW', got {self.lines[d[k]]!r}")
                self.node_rows.append(d[k])
                self.gw_node[int(f[0])] = int(f[1])
                self.reaches[-1].append(int(f[0]))
                k += 1
        self.table_rows = []                         # [(stream node id, [line indices])]
        if self.version == "5.0":
            self.factlt, self.factor_rows = None, []
            return
        self.factlt = float(_tag_value(self.lines[d[k]]))
        self.factor_rows = d[k:k + 3]                # FACTLT, FACTQ, TUNIT
        k += 3
        for _ in self.gw_node:
            first = self.lines[d[k]].split()
            if len(first) not in (4, 5):
                raise ValueError(f"{path}: expected 'ID BOTR HRTB QRTB [WPTB]', got {self.lines[d[k]]!r}")
            self.table_rows.append((int(first[0]), d[k:k + self.nrtb]))
            k += self.nrtb

    def add_wetted_perimeter_column(self, wp):
        """Append the wetted perimeter (text, by stream node id) to every rating table row."""
        for node, rows in self.table_rows:
            for i in rows:
                self.lines[i] = self.lines[i].rstrip("\r\n") + "      " + wp[node] + "\n"

    def write(self):
        _write(self.path, self.lines)


# ----------------------------------------------------------------------
# simulation stream main file (Stream_MAIN.dat)
# ----------------------------------------------------------------------
class _MainStream:
    """The stream bed parameter section of the SampleModel's v4.0 stream main file:
    FACTK, TUNITSK, FACTL, then one ``IR CSTRM DSTRM WETPR`` row per stream node."""

    def __init__(self, path, n_nodes):
        self.path = path
        self.lines = _read(path)
        d = _data_index(self.lines)
        k = next(j for j, i in enumerate(d) if _tag(self.lines[i]) == "FACTL")
        self.factl = float(_tag_value(self.lines[d[k]]))
        self.bed_rows = d[k + 1:k + 1 + n_nodes]
        self.bed = {}                                # stream node id -> (CSTRM, DSTRM, WETPR) as text
        for i in self.bed_rows:
            f = self.lines[i].split()
            if len(f) != 4:
                raise ValueError(f"{path}: expected 'IR CSTRM DSTRM WETPR', got {self.lines[i]!r}")
            self.bed[int(f[0])] = tuple(f[1:])
        self.starfl = next(i for i in d if _tag(self.lines[i]) == "STARFL")

    def set_bed_rows(self, row):
        """Rewrite each bed parameter row as ``row(node id, CSTRM, DSTRM, WETPR)`` (fields)."""
        for i in self.bed_rows:
            f = self.lines[i].split()
            self.lines[i] = _row(row(f[0], *f[1:]))

    def write(self):
        _write(self.path, self.lines)


def _files(model):
    pp = _PPStream(model.pp / PP_FILE)
    main = _MainStream(model.sim / "Stream" / MAIN_FILE, len(pp.gw_node))
    if pp.factlt != main.factl:
        # WETPR is scaled by FACTL, a rating table column by FACTLT: keep the numbers as
        # written only when the two factors agree
        raise ValueError(f"FACTLT ({pp.factlt}) and FACTL ({main.factl}) differ")
    return pp, main


def _wetted_perimeters(main):
    return {node: wetpr for node, (_, _, wetpr) in main.bed.items()}


def convert_to_v41(model):
    """v4.1: the constant wetted perimeter WETPR becomes a constant rating table column."""
    pp, main = _files(model)
    _set_version(pp.lines, "4.0", "4.1")
    pp.add_wetted_perimeter_column(_wetted_perimeters(main))
    _set_version(main.lines, "4.0", "4.1")
    main.set_bed_rows(lambda ir, k, d, wp: [ir, k, d])
    pp.write()
    main.write()


def convert_to_v42(model):
    """v4.2: the same configuration (one gw node per stream node); bed parameters
    ``IR WETPR IGW CSTRM DSTRM``."""
    pp, main = _files(model)
    _set_version(pp.lines, "4.0", "4.2")
    _set_version(main.lines, "4.0", "4.2")
    main.set_bed_rows(lambda ir, k, d, wp: [ir, wp, str(pp.gw_node[int(ir)]), k, d])
    pp.write()
    main.write()


def convert_to_v421(model):
    """v4.21: the wetted perimeter as a rating table column (as v4.1), one gw node per
    stream node (no ranks); bed parameters ``IR IGW CSTRM DSTRM``."""
    pp, main = _files(model)
    _set_version(pp.lines, "4.0", "4.21")
    pp.add_wetted_perimeter_column(_wetted_perimeters(main))
    _set_version(main.lines, "4.0", "4.21")
    main.set_bed_rows(lambda ir, k, d, wp: [ir, str(pp.gw_node[int(ir)]), k, d])
    pp.write()
    main.write()


def _v42_bed_row(lines, path, stream_node):
    """Index of the ``IR WETPR IGW CSTRM DSTRM`` row of a v4.2 main file."""
    assert lines[0].startswith("#4.2"), lines[0]
    d = _data_index(lines)
    k = next(j for j, i in enumerate(d) if _tag(lines[i]) == "FACTL")
    hits = [i for i in d[k + 1:] if len(lines[i].split()) == 5 and lines[i].split()[0] == str(stream_node)]
    if len(hits) != 1:
        raise ValueError(f"{path}: no bed parameter row for stream node {stream_node}")
    return hits[0]


def add_gw_node_v42(model, stream_node, gw_node, wetpr, cstrm, dstrm):
    """Connect ``stream_node`` of a v4.2 model (convert_to_v42) to a further gw node
    with its own bed parameters (values as text): preprocessor ``IR IGW1 IGW2``, and
    after the node's ``IR WETPR IGW1 CSTRM DSTRM`` row in the main file
    ``WETPR IGW CSTRM DSTRM``, or ``IGW CSTRM DSTRM`` when ``wetpr`` is None (IWFM
    then splits the stream node's WETPR between its gw nodes by grid length)."""
    pp = _PPStream(model.pp / PP_FILE)
    i = pp.node_rows[list(pp.gw_node).index(stream_node)]
    pp.lines[i] = pp.lines[i].rstrip() + f"   {gw_node}\n"
    pp.write()
    path = model.sim / "Stream" / MAIN_FILE
    lines = _read(path)
    i = _v42_bed_row(lines, path, stream_node)
    fields = ([] if wetpr is None else [str(wetpr)]) + [str(gw_node), str(cstrm), str(dstrm)]
    lines.insert(i + 1, _row(fields))
    _write(path, lines)


def set_wetted_perimeter_v42(model, stream_node, wetpr):
    """Set WETPR (text) of ``stream_node`` in a v4.2 main file."""
    path = model.sim / "Stream" / MAIN_FILE
    lines = _read(path)
    i = _v42_bed_row(lines, path, stream_node)
    f = lines[i].split()
    f[1] = str(wetpr)
    lines[i] = _row(f)
    _write(path, lines)


def add_stream_evaporation(model, et_column):
    """Evaporate from every stream node at the rate of ET data column ``et_column``,
    over the area wetted perimeter x stream length (ICARST 0). Works on any 4.x main
    file (the evaporation section is the same in all of them); call it after a
    converter."""
    path = model.sim / "Stream" / MAIN_FILE
    lines = _read(path)
    d = _data_index(lines)
    starfl = next(i for i in d if _tag(lines[i]) == "STARFL")
    if any(i > starfl for i in d):
        raise ValueError(f"{path}: stream evaporation data already given")
    nodes = _PPStream(model.pp / PP_FILE).gw_node
    lines[starfl + 1:starfl + 1] = [_row([str(ir), str(et_column), "0"]) for ir in nodes]
    _write(path, lines)


# ----------------------------------------------------------------------
# v5.0: storage routing with Manning's equation
# ----------------------------------------------------------------------
# v5.0 (Class_AppStream_v50.f90) has no rating tables. The preprocessor file lists the
# reaches and nodes only (no NRTB, no FACTLT/FACTQ/TUNIT, no tables). The main file adds
# the end-of-simulation flows file FNSTRMFL after DIVDTLBUDFL, reads the bed parameters
# as ``IR CSTRM DSTRM`` (no WETPR) with INTRCTYPE as a fourth line of the FACTK, TUNITSK,
# FACTL block (StrmGWConnector_v50_CompileConductance reads the lines up to the next
# comment), and then, where 4.x has the INTRCTYPE section:
#
# - FACTN, FACTLT, then ``IR BOTR B0 s n HMAX`` per node (ReadCrossSectionData): bottom
#   elevation, bottom width, side slope (horizontal per vertical), Manning's n in
#   s/m^(1/3) (divided by FACTN^(1/3), FACTN converting meters to model length) and the
#   largest flow depth the Newton iterations may reach;
# - ICTYPE (0 depths, 1 flows), TUNITQ, FACTHQ, then ``IR HQS`` per node;
#
# and the stream evaporation section as 4.x.
#
# The SampleModel's rating tables (at every node: depths 0, 2, 5, 15, 25 ft with flows
# 0, 734.94, 3299.29, 19033.60, 41568.45 cfs; wetted perimeter 150 ft) are Manning's
# equation for a rectangular channel 150 ft wide, n = 0.016517 s/m^(1/3) and the bed
# slope between neighbouring nodes, 2 ft over 6561.6 ft:
# Q = A R^(2/3) S^(1/2) 3.28084^(1/3) / n with A = 150 d and R = A / (150 + 2 d) gives
# every table point to 1e-4. convert_to_v50 writes that channel, so v5.0 describes the
# SampleModel's streams with their storage added.

MANNING_N = "0.016517"      # s/m^(1/3), fits the SampleModel's rating tables (above)
FACTN = "3.2808399"         # meters -> feet
HMAX = "50.0"               # ft; twice the deepest rating table point


def _main_index(lines, path, tag):
    hits = [i for i in _data_index(lines) if _tag(lines[i]) == tag]
    if len(hits) != 1:
        raise ValueError(f"{path}: expected one '/ {tag}' line, found {len(hits)}")
    return hits[0]


def _v50_sections(factlt, bottoms, b0, side_slope, n, hmax, ic_type, ic_tunit, ic_values):
    """The cross section and initial condition sections of a v5.0 main file."""
    bar = "C" + "-" * 79 + "\n"
    star = "C" + "*" * 79 + "\n"
    out = [star,
           "C                 Stream Channel Cross Sections (version 5.0)\n",
           "C\n",
           "C   FACTN ; Factor to convert meters to the model unit of length (for Manning's n)\n",
           "C   FACTLT; Conversion factor for BOTR, B0, s and HMAX\n",
           "C   IR    ; Stream node\n",
           "C   BOTR  ; Stream bottom elevation\n",
           "C   B0    ; Channel bottom width\n",
           "C   s     ; Channel side slope\n",
           "C   n     ; Manning's roughness coefficient (s/m^(1/3))\n",
           "C   HMAX  ; Largest flow depth\n",
           bar,
           f"    {FACTN:<22}/ FACTN\n",
           f"    {factlt:<22}/ FACTLT\n",
           bar,
           "C    IR      BOTR       B0        s          n         HMAX\n",
           bar]
    for node, botr in bottoms:
        out.append(_row([str(node), botr, b0[node], side_slope[node], n[node], hmax[node]]))
    out += [star,
            "C                           Initial Conditions\n",
            "C\n",
            "C   ICTYPE; 0 = flow depths, 1 = flows\n",
            "C   TUNITQ; Time unit of the flows (ICTYPE 1)\n",
            "C   FACTHQ; Conversion factor for HQS\n",
            "C   IR    ; Stream node\n",
            "C   HQS   ; Initial flow depth or flow\n",
            bar,
            f"    {ic_type!s:<22}/ ICTYPE\n",
            f"    {ic_tunit:<22}/ TUNITQ\n",
            f"    {'1.0':<22}/ FACTHQ\n",
            bar,
            "C    IR      HQS\n",
            bar]
    for node, _ in bottoms:
        out.append(_row([str(node), ic_values[node]]))
    return out


def _per_node(value, nodes):
    """Text for every stream node: from a dict by node id (key "default" for the
    rest), or one value for all."""
    if isinstance(value, dict):
        return {k: str(value.get(k, value.get("default"))) for k in nodes}
    return {k: str(value) for k in nodes}


def convert_to_v50(model, b0=None, side_slope="0.0", n=MANNING_N, hmax=HMAX,
                   interaction_type=None, final_flows="..\\Results\\FinalStrmFlow.out",
                   ic_type=0, ic_tunit="", ic_values="0.0"):
    """Rewrite the SampleModel's v4.0 streams as v5.0 (see above).

    Bottom elevations come from the rating tables; the channel is rectangular with the
    bottom width the node's v4.0 WETPR unless ``b0`` is given. ``b0``, ``side_slope``,
    ``n``, ``hmax`` and ``ic_values`` are text: one value, or a dict by stream node id.
    ``interaction_type`` (INTRCTYPE) defaults to the v4.0 file's. The initial
    conditions default to zero depth everywhere (v4.0 starts its stream heads at the
    bed too)."""
    pp, main = _files(model)
    nodes = list(pp.gw_node)
    factlt = _tag_value(pp.lines[pp.factor_rows[0]])
    bottoms = [(node, pp.lines[rows[0]].split()[1]) for node, rows in pp.table_rows]
    if [node for node, _ in bottoms] != nodes:
        raise ValueError("rating tables are not in stream node order")
    b0 = _per_node(b0, nodes) if b0 is not None else _wetted_perimeters(main)
    args = [_per_node(v, nodes) for v in (side_slope, n, hmax)]

    # preprocessor: reaches and nodes only
    _set_version(pp.lines, "4.0", "5.0")
    drop = [pp.nrtb_row] + list(pp.factor_rows) + [i for _, rows in pp.table_rows for i in rows]
    for i in sorted(drop, reverse=True):
        del pp.lines[i]

    # main file, bottom up so the line indices stay valid
    lines, path = main.lines, main.path
    intrc = _main_index(lines, path, "INTRCTYPE")
    if interaction_type is None:
        interaction_type = _tag_value(lines[intrc])
    lines[main.bed_rows[-1] + 1:intrc + 1] = _v50_sections(
        factlt, bottoms, b0, *args, ic_type, ic_tunit, _per_node(ic_values, nodes))
    main.set_bed_rows(lambda ir, k, d, wp: [ir, k, d])
    factl = _main_index(lines, path, "FACTL")
    lines.insert(factl + 1, f"    {interaction_type!s:<22}/ INTRCTYPE\n")
    divdtl = _main_index(lines, path, "DIVDTLBUDFL")
    lines.insert(divdtl + 1, f"    {final_flows:<30}/ FNSTRMFL\n")
    _set_version(lines, "4.0", "5.0")
    pp.write()
    main.write()


def v50_channel(model):
    """The v5.0 channel of every stream node, from the main file (model units, FACTLT
    applied): {stream node id: (bottom elevation, B0, s, n)}."""
    path = model.sim / "Stream" / MAIN_FILE
    lines = _read(path)
    assert lines[0].startswith("#5.0"), lines[0]
    d = _data_index(lines)
    k = next(j for j, i in enumerate(d) if _tag(lines[i]) == "FACTLT")
    fact = float(_tag_value(lines[d[k]]))
    out = {}
    for i in d[k + 1:]:
        f = lines[i].split()
        if len(f) != 6:
            break
        out[int(f[0])] = (float(f[1]) * fact, float(f[2]) * fact, float(f[3]) * fact, float(f[4]))
    return out


def reaches(model):
    """Stream node ids of each reach, upstream to downstream, and the gw node of each
    stream node (any version)."""
    pp = _PPStream(model.pp / PP_FILE)
    return pp.reaches, pp.gw_node
