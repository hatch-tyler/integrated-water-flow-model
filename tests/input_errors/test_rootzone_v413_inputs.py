"""Root zone v4.13 inputs that must stop the run: the initial abstraction (IA)
and root depth scaling factor data sets (Class_*LandUse_v41.f90 with
Util_Package_RootZone.f90), and the same inputs where the version has none.

Whether a table has the IA columns is decided by the number of values in its
first row: urban and native/riparian rows have them or not, in every v4.1x
version (DWR documents IA for v4.13, but official IWFM reads it in all of them,
and so does the fork), and any other count is an error naming the file and line
(the readers used to try the longer row and fall back to the shorter one, so a
malformed row was read as the other format). The ag IA data set (FIA) is read
in v4.13 only, as upstream does; root depth scaling factors are the optional
last data set of every v4.1x version. Rows of the ag IA table and of the
scaling factors are read one line at a time: a short row is an error at its line instead of taking values from the
next line, a table cut short is an error instead of no scaling, and a
scaling factor of zero or less is refused (soil moisture is computed per unit
root depth).

Each case writes the SampleModel's root zone as v4.13
(iwfm_harness.rootzone.convert_to_v413) or keeps it v4.12, breaks one entry
and requires the run through the library to stop with a fatal message
containing the phrases (line numbers are counted in the file as written).
"""
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

NONPONDED = "NonPondedAg/NonPondedAg_MAIN.dat"
PONDED = "PondedAg/PondedAg_MAIN.dat"
URBAN = "Urban/Urban_MAIN.dat"
NATIVE = "NativeVeg/NativeVeg_MAIN.dat"


def _rows(m, rel):
    """[(line number from 1, fields)] of the data lines of a root zone file."""
    lines = h._read(m.sim / "RootZone" / rel)
    return [(i + 1, l.split("/")[0].split()) for i, l in enumerate(lines)
            if l.strip() and not h._is_comment(l)]


def _find(m, rel, nfields, key, which=0):
    """Line number of the ``which``-th data row with ``nfields`` fields and first field ``key``."""
    hits = [n for n, f in _rows(m, rel) if len(f) == nfields and f[0] == str(key)]
    assert len(hits) > which, (rel, nfields, key, hits)
    return hits[which]


def _set_line(m, rel, n, text):
    path = m.sim / "RootZone" / rel
    lines = h._read(path)
    lines[n - 1] = text + "\n"
    h._write(path, lines)


def _edit_row(m, rel, n, fn):
    """Replace the fields of line ``n`` by ``fn(fields)``."""
    path = m.sim / "RootZone" / rel
    f = h._read(path)[n - 1].split("/")[0].split()
    _set_line(m, rel, n, "    " + "  ".join(fn(f)))


def _tagged(m, rel, tag):
    hits = [n for n, l in enumerate(h._read(m.sim / "RootZone" / rel), 1)
            if not h._is_comment(l) and l.split("/")[-1].split()[:1] == [tag]]
    assert len(hits) == 1, (rel, tag)
    return hits[0]


def _append(m, rel, rows):
    path = m.sim / "RootZone" / rel
    h._write(path, h._read(path) + [r + "\n" for r in rows])


def _file(rel):
    return rel.split("/")[-1]


# each case: (convert_to_v413 options or None for the v4.12 SampleModel, edit(m) -> phrases)
def urban_row_short(m):
    n = _find(m, URBAN, 11, 1)
    _edit_row(m, URBAN, n, lambda f: f[:-1])
    return [f"Line {n} of file", _file(URBAN),
            "has 10 values; a row of data for urban lands has 11, or 12 with the initial abstraction parameter (IA)!"]


def native_row_long(m):
    n = _find(m, NATIVE, 8, 1)
    _edit_row(m, NATIVE, n, lambda f: f + ["1"])
    return [f"Line {n} of file", _file(NATIVE),
            "has 9 values; a row of curve numbers and evapotranspiration column pointers for native and riparian "
            "vegetation has 8, or 10 with the initial abstraction parameters (IA)!"]


def v412_urban_row_long(m):
    n = _find(m, URBAN, 10, 1)
    _edit_row(m, URBAN, n, lambda f: f[:3] + ["0.1", "0.1"] + f[3:])
    return [f"Line {n} of file", _file(URBAN),
            "has 12 values; a row of data for urban lands has 10, or 11 with the initial abstraction parameter (IA)!"]


def v412_native_row_short(m):
    n = _find(m, NATIVE, 6, 1)
    _edit_row(m, NATIVE, n, lambda f: f[:-1])
    return [f"Line {n} of file", _file(NATIVE), "has 5 values",
            "has 6, or 8 with the initial abstraction parameters (IA)!"]


def fia_flag(m):
    n = _tagged(m, NONPONDED, "FIA")
    _set_line(m, NONPONDED, n, "    2   / FIA")
    return [f"Line {n} of file", _file(NONPONDED),
            "must be the flag to read initial abstraction parameters for non-ponded crops (FIA; 0 or 1),"]


def fia_flag_text(m):
    n = _tagged(m, PONDED, "FIA")
    _set_line(m, PONDED, n, "    yes   / FIA")
    return [f"Line {n} of file", _file(PONDED),
            "must be the flag to read initial abstraction parameters for ponded crops (FIA; 0 or 1),"]


def ia_row_short(m):
    n = _tagged(m, NONPONDED, "FIA") + 1             # the IA row: 0 0.1 0.1
    _edit_row(m, NONPONDED, n, lambda f: f[:2])
    return [f"Line {n} of file", _file(NONPONDED),
            "has 2 values; a row of initial abstraction parameters for non-ponded crops has 3 (element ID and 2 "
            "values)!"]


def _scale_row(rel, nfields):
    """The line of element 1's scaling factors: the last data row with ``nfields`` fields and key 1."""
    def find(m):
        hits = [n for n, f in _rows(m, rel) if len(f) == nfields and f[0] == "1"]
        return hits[-1]
    return find


def scale_short(m):
    rows = _rows(m, URBAN)
    last = rows[-1][0]
    path = m.sim / "RootZone" / URBAN
    h._write(path, h._read(path)[:last - 390])         # elements 1 to 10 left
    return [_file(URBAN), "are listed for 10 of the 400 elements (the file ends at line",
            "List them for every element, or in one row with element ID 0 for all elements."]


def scale_zero(m):
    n = _scale_row(URBAN, 2)(m) + 4                     # element 5
    _edit_row(m, URBAN, n, lambda f: [f[0], "0.0"])
    return [f"The root depth scaling factors for urban lands at line {n} of file", "must be greater than zero!"]


def scale_negative(m):
    n = _scale_row(NATIVE, 3)(m)
    _edit_row(m, NATIVE, n, lambda f: [f[0], "0.5", "-0.5"])
    return [f"The root depth scaling factors for native & riparian vegetation at line {n} of file",
            "must be greater than zero!"]


def scale_unknown_element(m):
    n = _scale_row(URBAN, 2)(m)
    _edit_row(m, URBAN, n, lambda f: ["9999"] + f[1:])
    return [f"Element ID 9999 listed at line {n} of file",
            "for root depth scaling factors for urban lands is not in the model!"]


def scale_repeated(m):
    n = _scale_row(URBAN, 2)(m) + 1                     # element 2
    _edit_row(m, URBAN, n, lambda f: ["1"] + f[1:])
    return ["The root depth scaling factors for urban lands at element 1 are defined more than once",
            f"(line {n} of file"]


def scale_all_elements_later(m):
    n = _scale_row(URBAN, 2)(m) + 1
    _edit_row(m, URBAN, n, lambda f: ["0"] + f[1:])
    return [f"Element ID 0 (all elements) at line {n} of file",
            "can only be given in the first row of root depth scaling factors for urban lands!"]


def scale_row_long(m):
    n = _scale_row(NONPONDED, 3)(m)
    _edit_row(m, NONPONDED, n, lambda f: f + ["0.5"])
    return [f"Line {n} of file", "has 4 values; a row of root depth scaling factors for non-ponded crops has 3 "
            "(element ID and 2 values)!"]


def scale_extra_data(m):
    _append(m, PONDED, ["    1  0.5  0.5  0.5  0.5  0.5"])
    n = len(h._read(m.sim / "RootZone" / PONDED))
    return [f"Unexpected data at line {n} of file", _file(PONDED),
            "after the root depth scaling factors for ponded crops!"]


def v412_scale_extra_data(m):
    _append(m, NONPONDED, ["    0  0.5  0.5", "    1  0.5  0.5"])
    n = len(h._read(m.sim / "RootZone" / NONPONDED))
    return [f"Unexpected data at line {n} of file", _file(NONPONDED),
            "after the root depth scaling factors for non-ponded crops!"]


HALF = dict.fromkeys(rootzone.LAND_USES, 0.5)
CASES = {
    "urban_row_short": ({}, urban_row_short),
    "native_row_long": ({}, native_row_long),
    "v412_urban_row_long": (None, v412_urban_row_long),
    "v412_native_row_short": (None, v412_native_row_short),
    "fia_flag": ({}, fia_flag),
    "fia_flag_text": ({}, fia_flag_text),
    "ia_row_short": ({"ia": {"nonponded": 0.1}}, ia_row_short),
    "scale_short": ({"root_scale": HALF}, scale_short),
    "scale_zero": ({"root_scale": HALF}, scale_zero),
    "scale_negative": ({"root_scale": HALF}, scale_negative),
    "scale_unknown_element": ({"root_scale": HALF}, scale_unknown_element),
    "scale_repeated": ({"root_scale": HALF}, scale_repeated),
    "scale_all_elements_later": ({"root_scale": HALF}, scale_all_elements_later),
    "scale_row_long": ({"root_scale": HALF}, scale_row_long),
    "scale_extra_data": ({"root_scale": HALF, "root_scale_all_elements": True}, scale_extra_data),
    "v412_scale_extra_data": (None, v412_scale_extra_data),
}


@pytest.mark.parametrize("case", sorted(CASES))
def test_rootzone_v413_input(inputs, case):
    """Malformed IA and scaling factor rows, an unknown FIA, scaling factors
    of zero or less, unknown, repeated or misplaced elements, a table cut short
    or followed by more data, in v4.13 and v4.12, each stop the run with their
    message, naming the file and line."""
    options, edit = CASES[case]
    m = inputs.model(f"rz413_{case}")
    if options is not None:
        rootzone.convert_to_v413(m, **options)
    phrases = edit(m)
    text = inputs.library_fatal(m, phrases[0])
    for p in phrases[1:]:
        assert p in text, f"fatal message does not contain {p!r}:\n{text}"
