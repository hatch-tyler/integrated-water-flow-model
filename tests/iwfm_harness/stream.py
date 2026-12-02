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
        n_reaches = int(_tag_value(self.lines[d[k]]))
        self.nrtb = int(_tag_value(self.lines[d[k + 1]]))
        k += 2
        self.node_rows = []                          # line index of each "IR IGW" row
        self.gw_node = {}                            # stream node id -> gw node id
        for _ in range(n_reaches):
            n_nodes = int(self.lines[d[k]].split()[1])
            k += 1
            for _ in range(n_nodes):
                f = self.lines[d[k]].split()
                if len(f) != 2:
                    raise ValueError(f"{path}: expected 'IR IGW', got {self.lines[d[k]]!r}")
                self.node_rows.append(d[k])
                self.gw_node[int(f[0])] = int(f[1])
                k += 1
        self.factlt = float(_tag_value(self.lines[d[k]]))
        k += 3                                       # FACTLT, FACTQ, TUNIT
        self.table_rows = []                         # [(stream node id, [line indices])]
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
