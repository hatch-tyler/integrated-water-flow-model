"""Rewrite the SampleModel's lake component (v4.0) as v5.0.

As for streams, the lake version is set twice: by the first line of the
preprocessor lake configuration file (Preprocessor/Lake.dat) and of the simulation
lake main file (Simulation/Lake/Lake_MAIN.dat); the simulation stops if they differ
(Package_AppLake.f90), so the converter rewrites both.

What the versions read (Class_AppLake_v40.f90, Class_AppLake_v50.f90):

- Lake.dat is the same in both: NLAKE, then ``ID TYPDST DST NELAKE IELAKE`` and the
  further elements one per line.
- v4.0 main file: MXLKELVFL (a time series file of the largest lake elevation),
  LKBUDFL, FNLKELVFL, FACTK, TUNITK, FACTL, ``IL CLAKE DLAKE ICHLMAX ICETLK ICPCPLK
  NAME`` per lake, then the initial elevations (FACT, ``IL HLAKE``).
- v5.0 main file: no MXLKELVFL; the lake rows have no ICHLMAX (``IL CLAKE DLAKE ICETLK
  ICPCPLK NAME``); after them FACTLKELEV, FACTLKQ, TUNITLKQ and one outflow rating
  table per lake, ``IL NPOINTS ELEV1 Q1`` then ``ELEVi Qi`` per further point; then the
  initial elevations as in v4.0. The last rating table elevation is the lake's largest
  elevation. The first must be above the lake's lowest ground surface, the last at or
  below the top of the lake's storage table (its highest ground surface + 10 ft,
  Class_BaseAppLake.f90 GenerateRatingTable).

Both versions spill whatever would raise a lake above its largest elevation
(the outflow at the largest elevation, AppLake_v*_Simulate); v5.0 also releases the
rating table outflow while the lake is between the first and the last table elevation.
So a v5.0 rating table with zero outflow at every point is v4.0 with the largest
elevation fixed at the table's last elevation.
"""
from . import _is_comment, _read, _write

PP_FILE = "Lake.dat"
MAIN_FILE = "Lake_MAIN.dat"
MAX_ELEV_FILE = "MaxLakeElev.dat"


def _data_index(lines):
    return [i for i, l in enumerate(lines) if l.strip() and not _is_comment(l)]


def _tag(line):
    if "/" not in line:
        return ""
    f = line.split("/", 1)[1].split()
    return f[0] if f else ""


def _set_version(lines, old, new):
    assert lines[0].startswith("#" + old), lines[0]
    lines[0] = f"#{new}\n"


def set_max_elevation_v40(model, elev):
    """Set the (constant) largest lake elevation in the v4.0 MaxLakeElev.dat (text)."""
    path = model.sim / "Lake" / MAX_ELEV_FILE
    lines = _read(path)
    rows = [i for i in _data_index(lines) if "_24:00" in lines[i]]
    if len(rows) != 1 or len(lines[rows[0]].split()) != 2:
        raise ValueError(f"{path}: expected one record with one column")
    lines[rows[0]] = f"{lines[rows[0]].split()[0]}    {elev}\n"
    _write(path, lines)


def convert_to_v50(model, rating, factq="1.0", tunit="1DAY"):
    """Rewrite the SampleModel's lake (one lake) as v5.0 with the outflow rating table
    ``rating``, [(elevation, outflow)] as text, outflows in cu.ft. per ``tunit`` times
    ``factq``; the lake parameters are kept."""
    pp = model.pp / PP_FILE
    lines = _read(pp)
    _set_version(lines, "4.0", "5.0")
    _write(pp, lines)

    path = model.sim / "Lake" / MAIN_FILE
    lines = _read(path)
    _set_version(lines, "4.0", "5.0")
    d = _data_index(lines)
    mx = [i for i in d if _tag(lines[i]) == "MXLKELVFL"]
    factl = [i for i in d if _tag(lines[i]) == "FACTL"]
    if len(mx) != 1 or len(factl) != 1:
        raise ValueError(f"{path}: not a v4.0 lake main file with MXLKELVFL and FACTL")
    k = d.index(factl[0])
    row = lines[d[k + 1]]
    f = row.split()
    if len(f) < 7:
        raise ValueError(f"{path}: expected 'IL CLAKE DLAKE ICHLMAX ICETLK ICPCPLK NAME', got {row!r}")
    lake_id = f[0]
    lines[d[k + 1]] = "    " + "    ".join(f[:3] + f[4:]) + "\n"
    bar = "C" + "-" * 79 + "\n"
    table = [bar,
             "C   Lake outflow rating tables (version 5.0)\n",
             "C   FACTLKELEV; FACTLKQ; TUNITLKQ; then IL NPOINTS ELEV Q, and ELEV Q per further point\n",
             bar,
             f"    {'1.0':<22}/ FACTLKELEV\n",
             f"    {factq:<22}/ FACTLKQ\n",
             f"    {tunit:<22}/ TUNITLKQ\n",
             bar]
    (e1, q1), rest = rating[0], rating[1:]
    table.append(f"    {lake_id}    {len(rating)}    {e1}    {q1}\n")
    table += [f"              {e}    {q}\n" for e, q in rest]
    lines[d[k + 1] + 1:d[k + 1] + 1] = table
    del lines[mx[0]]
    _write(path, lines)
