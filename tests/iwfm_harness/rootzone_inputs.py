"""Optional root zone inputs the SampleModel leaves out, for the root zone
versions the converters of rootzone.py write (v4.0, v4.01 and v5.0).

The v4.0 and v4.01 element rows of RootZone_MAIN.dat (rootzone.convert_to_v4x)
have 13 fields: IE WP FC TN LAMBDA K RHC IRNE FRNE IMSRC TYPDST DST KPonded.
The non-ponded crop file (the SampleModel's, which v4.0 to v4.12 read alike)
lists its column pointer tables as one row for all elements (element ID 0), in
the order of NONPONDED_TABLES; a table for the irrigation target soil moisture
or minimum percolation follows its file name (TRGSMFL, DPFL) only when that is
given. The v5.0 files are those of rootzone.convert_to_v50.
"""
import numpy as np

from . import _is_comment, _read, _write
from .rootzone import END_OF_DATA, _write_data

V40_FIELDS = ["IE", "WP", "FC", "TN", "LAMBDA", "K", "RHC", "IRNE", "FRNE", "IMSRC", "TYPDST", "DST", "KPONDED"]
NONPONDED_TABLES = ("ET", "DEMAND", "IRIGPERIOD", "MINSM", "RETURN", "REUSE")
NONPONDED_PATH = ("RootZone", "NonPondedAg", "NonPondedAg_MAIN.dat")
PONDED_PATH = ("RootZone", "PondedAg", "PondedAg_MAIN.dat")
PONDED_TABLES = ("ET", "DEMAND", "IRIGPERIOD", "PONDDEPTH", "DECOMP", "RETURN", "REUSE")


def _path(model, parts):
    p = model.sim
    for x in parts:
        p = p / x
    return p


# ----------------------------------------------------------------------
# time series files
# ----------------------------------------------------------------------
def write_constant_file(path, values, ncol_tag="NCOL", fact_tag="FACT", factor=1.0):
    """A time series file with one record of ``values`` (one per column) that
    holds for the whole run; ``fact_tag`` None for a file without a factor."""
    head = [f"    {len(values)}   / {ncol_tag}"] + ([] if fact_tag is None else [f"    {factor!r}   / {fact_tag}"])
    _write_data(path, head + ["    1   / NSP", "    0   / NFQ", "        / DSSFL",
                              f"    {END_OF_DATA}   " + "  ".join(repr(float(v)) for v in values)])


def write_monthly_file(path, values, ncol_tag="NCOL", fact_tag="FACT", factor=1.0):
    """A time series file of the same ``values`` (one per column) for every
    month (records stamped MM/DD/4000_24:00, the end of each month)."""
    ends = ["01/31", "02/29", "03/31", "04/30", "05/31", "06/30", "07/31", "08/31", "09/30", "10/31",
            "11/30", "12/31"]
    lines = [f"    {len(values)}   / {ncol_tag}", f"    {factor!r}   / {fact_tag}", "    1   / NSP",
             "    0   / NFQ", "        / DSSFL"]
    lines += [f"    {d}/4000_24:00   " + "  ".join(repr(float(v)) for v in values) for d in ends]
    _write_data(path, lines)


def set_entry(path, tag, value):
    """Set the entry labelled ``/ TAG`` of ``path`` (which may be blank)."""
    lines = _read(path)
    hits = [i for i, l in enumerate(lines) if not _is_comment(l) and l.split("/")[-1].split()[:1] == [tag]]
    if len(hits) != 1:
        raise ValueError(f"{path}: expected one '/ {tag}' line, found {len(hits)}")
    lines[hits[0]] = f"    {value}   / {tag}\n"
    _write(path, lines)
    return hits[0]


# ----------------------------------------------------------------------
# v4.0 and v4.01 root zone main file
# ----------------------------------------------------------------------
def _v40_rows(model):
    path = model.sim / "RootZone" / "RootZone_MAIN.dat"
    lines = _read(path)
    rows = {int(l.split()[0]): i for i, l in enumerate(lines)
            if not _is_comment(l) and "/" not in l and len(l.split()) in (12, 13)}
    if len(rows) < 2:
        raise ValueError(f"{path}: no v4.0 element rows")
    return path, lines, rows


def v40_fields(model, field):
    """{element id: value of ``field``} of a v4.0/v4.01 main file (strings)."""
    _, lines, rows = _v40_rows(model)
    return {e: lines[i].split()[V40_FIELDS.index(field)] for e, i in rows.items()}


def set_v40_fields(model, values, field=None):
    """Set element row fields of a v4.0/v4.01 main file: ``values`` {element id:
    {field name: value}}, or with ``field`` {element id: value} (or one value
    for every element)."""
    path, lines, rows = _v40_rows(model)
    for e, i in rows.items():
        if field is not None:
            if np.isscalar(values) or isinstance(values, str):
                new = {field: values}
            elif e in values:
                new = {field: values[e]}
            else:
                continue
        elif e in values:
            new = values[e]
        else:
            continue
        f = lines[i].split()
        for k, v in new.items():
            f[V40_FIELDS.index(k)] = str(v)
        lines[i] = "    " + "  ".join(f) + "\n"
    _write(path, lines)


def drop_v40_kponded(model):
    """Write the v4.0/v4.01 element rows without the KPonded column (the
    12-column format, where ponded crops use K)."""
    path, lines, rows = _v40_rows(model)
    for i in rows.values():
        f = lines[i].split()
        assert len(f) == 13, f
        lines[i] = "    " + "  ".join(f[:12]) + "\n"
    _write(path, lines)


# ----------------------------------------------------------------------
# non-ponded and ponded crop files (v4.0 to v4.12)
# ----------------------------------------------------------------------
def _pointer_rows(path):
    """Line indices of the column pointer tables given as one row for all
    elements (first field 0, no '/'), in file order."""
    lines = _read(path)
    return lines, [i for i, l in enumerate(lines)
                   if not _is_comment(l) and "/" not in l and l.split()[:1] == ["0"]]


def set_nonponded_table(model, table, columns, element_rows=None):
    """Set a column pointer table of the non-ponded crop file (one of
    NONPONDED_TABLES) to one row ``columns`` (one per crop) for all elements, or
    with ``element_rows`` [(element id, columns), ...] list it by element."""
    path = _path(model, NONPONDED_PATH)
    lines, rows = _pointer_rows(path)
    if len(rows) < len(NONPONDED_TABLES):
        raise ValueError(f"{path}: expected {len(NONPONDED_TABLES)} pointer rows, found {len(rows)}")
    i = rows[NONPONDED_TABLES.index(table)]
    lines[i:i + 1] = _table_lines(columns, element_rows)
    _write(path, lines)


def set_ponded_table(model, table, columns, element_rows=None):
    """The same for the ponded crop file (PONDED_TABLES)."""
    path = _path(model, PONDED_PATH)
    lines, rows = _pointer_rows(path)
    if len(rows) != len(PONDED_TABLES):
        raise ValueError(f"{path}: expected {len(PONDED_TABLES)} pointer rows, found {len(rows)}")
    i = rows[PONDED_TABLES.index(table)]
    lines[i:i + 1] = _table_lines(columns, element_rows)
    _write(path, lines)


def _table_lines(columns, element_rows):
    if element_rows is None:
        return ["    0   " + "   ".join(str(c) for c in columns) + "\n"]
    return [f"    {e}   " + "   ".join(str(c) for c in cols) + "\n" for e, cols in element_rows]


def set_nonponded_file_table(model, tag, filename, columns):
    """Give the non-ponded crop file the optional file ``tag`` (TRGSMFL: irrigation
    target soil moisture, DPFL: minimum percolation factors) and its column
    pointers ``columns`` (one per crop, all elements)."""
    path = _path(model, NONPONDED_PATH)
    i = set_entry(path, tag, filename)
    lines = _read(path)
    lines.insert(i + 1, "    0   " + "   ".join(str(c) for c in columns) + "\n")
    _write(path, lines)


def element_ids(model):
    return [int(e) for e in model.elements()[0]]


# ----------------------------------------------------------------------
# v5.0 (rootzone.convert_to_v50)
# ----------------------------------------------------------------------
V50_DIR = ("RootZone", "v50")
V50_SOIL = ["IR", "WP", "FC", "TN", "LAMBDA", "K", "RHC", "IMSRC"]
V50_ELEM = ["IE", "SOIL", "IRNE", "FRNE", "TYPDST", "DST"]


def v50_file(model, name):
    return _path(model, V50_DIR + (name,))


def _set_rows(path, nfields, values):
    """Set fields of the data rows of ``path`` with ``nfields`` fields: ``values``
    {first field: {index: value}}."""
    lines = _read(path)
    done = set()
    for i, l in enumerate(lines):
        f = l.split()
        if _is_comment(l) or "/" in l or len(f) != nfields or int(f[0]) not in values:
            continue
        for k, v in values[int(f[0])].items():
            f[k] = str(v)
        lines[i] = "    " + "  ".join(f) + "\n"
        done.add(int(f[0]))
    if set(values) - done:
        raise ValueError(f"{path}: rows {sorted(set(values) - done)} not found")
    _write(path, lines)


def set_v50_soil(model, values):
    """Subregion soil rows of the v5.0 main file: {subregion: {field: value}}."""
    _set_rows(v50_file(model, "RootZone_MAIN.dat"), len(V50_SOIL),
              {r: {V50_SOIL.index(k): v for k, v in d.items()} for r, d in values.items()})


def set_v50_destinations(model, destinations):
    """Surface flow destination of elements in the v5.0 main file: {element id:
    (type, id)}."""
    _set_rows(v50_file(model, "RootZone_MAIN.dat"), len(V50_ELEM),
              {e: {4: t, 5: d} for e, (t, d) in destinations.items()})


def set_v50_urban_destinations(model, destinations):
    """Destination of the urban surface flow of elements (v5.0 urban file):
    {element id: (type, id)}."""
    _set_rows(v50_file(model, "Urban_MAIN.dat"), 3, {e: {1: t, 2: d} for e, (t, d) in destinations.items()})


def set_v50_generic_moisture(model, rate):
    """A generic moisture inflow (one column, constant ``rate`` per day) for every
    subregion's soil (IMSRC 1)."""
    write_constant_file(v50_file(model, "GenericMoist.dat"), [rate], "NCOLGM", "FACTGM")
    set_entry(v50_file(model, "RootZone_MAIN.dat"), "MSRCFL", "RootZone\\v50\\GenericMoist.dat")
    set_v50_soil(model, {1: {"IMSRC": 1}, 2: {"IMSRC": 1}})


def set_v50_ag_file_table(model, tag, filename, rows):
    """Give the v5.0 ag file the optional file ``tag`` (TRGSMFL) and its pointer
    rows (e.g. ['0 1 1 1'])."""
    path = v50_file(model, "Ag_MAIN.dat")
    i = set_entry(path, tag, filename)
    lines = _read(path)
    lines[i + 1:i + 1] = [f"    {r}\n" for r in rows]
    _write(path, lines)


def set_v50_ag_supply_table(model, rows):
    """The v5.0 ag file's table of water supply requirement, return flow and
    re-use columns by subregion ('0 ICDM ICRT ICRU' or one row per subregion)."""
    path = v50_file(model, "Ag_MAIN.dat")
    lines = _read(path)
    k = next(i for i, l in enumerate(lines) if not _is_comment(l) and l.split("/")[-1].split()[:1] == ["FLDMD"])
    j = next(i for i in range(k + 1, len(lines)) if not _is_comment(lines[i]) and lines[i].strip())
    lines[j:j + 1] = [f"    {r}\n" for r in rows]
    _write(path, lines)
