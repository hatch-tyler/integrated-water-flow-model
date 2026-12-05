"""Rewrite the SampleModel's root zone (v4.12) in other root zone versions.

v4.13 replaces crop ET (ETc) with reference ET (ETo) times a crop/habitat
coefficient, lets runoff use an initial abstraction other than 0.2, and has
any number of rice, refuge, native and riparian categories.
``convert_to_v413`` writes the v4.12 inputs in v4.13 form with every
coefficient 1.0 (the old ETc columns become the ETo columns), the default
initial abstraction, and the five fixed v4.12 ponded crops, so the converted
model describes the same system and must reproduce the v4.12 results. By
default it writes the urban and native/riparian tables without the initial
abstraction (IA) columns and the ag files with FIA 0 (the v4.13 format of
IWFM 2025.0 and its 2026 equivalent); options give IA values and root depth
scaling factors for every land use (the IWFM 2026.0 v4.13 inputs).
``convert_to_v4x`` does the same for the earlier versions v4.11, v4.1, v4.01
and v4.0 (see the notes above it).

The readers here follow the order in which IWFM reads each file
(Class_*LandUse_v41.f90). A table of element values is a single row when its
first field is 0 (values for all elements), otherwise one row per element.
"""
from pathlib import Path

import numpy as np

from . import _is_comment, _read, _write, get_tagged_value, set_tagged_value

PONDED_CODES = ["RICE_FL", "RICE_NFL", "RICE_NDC", "REFUGE_SL", "REFUGE_PR"]  # v4.12's fixed crops
RICE_NONFLOOD_DECOMP = 1  # index (from 0) of the crop whose decomposition water v4.12 reads


class _Data:
    """The data lines of an input file, read in order."""

    def __init__(self, path, n_elements):
        self.lines = [l.rstrip("\r\n") for l in _read(path) if l.strip() and not _is_comment(l)]
        self.n_elements = n_elements
        self.k = 0

    def scalar(self):
        line = self.lines[self.k]
        self.k += 1
        return line

    def value(self):
        return self.scalar().split("/")[0].strip()

    def table(self):
        n = 1 if self.lines[self.k].split()[0] == "0" else self.n_elements
        rows = self.lines[self.k:self.k + n]
        self.k += n
        return rows

    def rest(self):
        rows = self.lines[self.k:]
        self.k = len(self.lines)
        return rows


def _insert_columns(rows, at, values):
    """Insert ``values`` before field ``at`` of each row."""
    out = []
    for r in rows:
        f = r.split()
        out.append("    " + "  ".join(f[:at] + [str(v) for v in values] + f[at:]))
    return out


def _all_elements(n, column=1):
    return ["    0  " + "  ".join([str(column)] * n)]


def _write_data(path, lines, version=None):
    head = [version] if version else []
    _write(path, [l + "\n" for l in head + ["C  written by tests/iwfm_harness/rootzone.py"] + lines])


def _scale_rows(element_ids, n, factor, all_elements):
    """Root depth scaling factor rows (v4.13): one row with element ID 0, or one per element."""
    if all_elements:
        return ["    0  " + "  ".join([repr(factor)] * n)]
    return [f"    {e}  " + "  ".join([repr(factor)] * n) for e in element_ids]


def _ia_flag(ia, n, blank):
    """The FIA data set of a v4.13 ag file: FIA 0, or FIA 1 and ``ia`` for all elements."""
    gap = [""] if blank else []
    if ia is None:
        return gap + ["    0  / FIA"]
    return gap + ["    1  / FIA"] + gap + ["    0  " + "  ".join([repr(ia)] * n)]


def _nonponded_v413(path, ne, kc_column=1, ia=None, root_scale=None, element_ids=None, all_elements=False,
                    blank=False):
    d = _Data(path, ne)
    out = []
    ncrop = int(d.value())
    out += [f"    {ncrop}  / NCROP", d.scalar()]                  # FLDMD
    out += [d.scalar() for _ in range(ncrop)]                     # crop codes
    out.append(d.scalar())                                        # LUFLNP
    nb = int(d.value())
    out.append(f"    {nb}  / NBCROP")
    out += [d.scalar() for _ in range(nb)]                        # budget crop codes
    out += [d.scalar(), d.scalar(), d.scalar(), d.scalar()]       # CLWUBUDFL, CRZBUDFL, RZFRACFL, FACT
    out += [d.scalar() for _ in range(ncrop)]                     # root depths
    out += d.table()                                              # curve numbers
    out += _ia_flag(ia, ncrop, blank)                             # initial abstraction (FIA 0: 0.2)
    out += d.table()                                              # ETc -> ETo columns
    out += _all_elements(ncrop, kc_column)                        # crop coefficient columns
    out += d.rest()
    if root_scale is not None:                                    # root depth scaling factors
        out += ([""] if blank else []) + _scale_rows(element_ids, ncrop, root_scale, all_elements)
    return out


def _ponded_v413(path, ne, ia=None, root_scale=None, element_ids=None, all_elements=False, blank=False):
    d = _Data(path, ne)
    out = ["    3  / NRICE", "    2  / NREFUGE"] + [f"    {c}" for c in PONDED_CODES]
    out.append(d.scalar())                                        # LUFLP
    nb = int(d.value())
    out.append(f"    {nb}  / NBCROP")
    out += [d.scalar() for _ in range(nb)]
    out += [d.scalar(), d.scalar(), d.scalar()]                   # CLWUBUDFL, CRZBUDFL, FACT
    out += [d.scalar() for _ in PONDED_CODES]                     # root depths
    out += d.table()                                              # curve numbers
    out += _ia_flag(ia, len(PONDED_CODES), blank)
    out += d.table()                                              # ETc -> ETo columns
    out += _all_elements(len(PONDED_CODES))                       # crop coefficients
    out += d.table()                                              # water supply requirement
    out += d.table()                                              # irrigation period
    out += [d.scalar(), d.scalar()]                               # PNDTHFL, FLOWFL
    out += d.table()                                              # ponding depth
    # v4.12: non-flooded rice decomposition water column (IE, column);
    # v4.13: application water column for every crop
    for r in d.table():
        f = r.split()
        cols = ["0"] * len(PONDED_CODES)
        cols[RICE_NONFLOOD_DECOMP] = f[1]
        out.append("    " + "  ".join([f[0]] + cols))
    out += d.rest()
    if root_scale is not None:
        out += ([""] if blank else []) + _scale_rows(element_ids, len(PONDED_CODES), root_scale, all_elements)
    return out


def _urban_v413(path, ne, ia=None, root_scale=None, element_ids=None, all_elements=False, blank=False):
    d = _Data(path, ne)
    out = [d.scalar() for _ in range(6)]                          # LUFLU, FACT, ROOTURB, POPULFL, WTRUSEFL, URBSPECFL
    # IE PERV CNURB | IA | ICPOPUL ICWTRUSE FRACDM ICETURB | ICCFFURB | ICRTFURB ICRUFURB ICURBSPEC
    rows = _insert_columns(d.table(), 7, [1])
    if ia is not None:
        rows = _insert_columns(rows, 3, [repr(ia)])
    out += ([""] if blank else []) + rows
    out += d.rest()
    if root_scale is not None:
        out += ([""] if blank else []) + _scale_rows(element_ids, 1, root_scale, all_elements)
    return out


def _native_v413(path, ne, ia=None, root_scale=None, element_ids=None, all_elements=False, blank=False):
    d = _Data(path, ne)
    out = ["    1  / NNTV", "    1  / NRPN", "    NV", "    RV"]
    out += [d.scalar() for _ in range(4)]                         # LUFLNVRV, FACT, ROOTNV, ROOTRV
    # IE CNNV CNRV | IANV IARV | ICETNV ICETRV | ICCFFNV ICCFFRV | ISTRMRV
    rows = _insert_columns(d.table(), 5, [1, 1])
    if ia is not None:
        rows = _insert_columns(rows, 3, [repr(ia), repr(ia)])
    out += ([""] if blank else []) + rows
    out += d.rest()
    if root_scale is not None:
        out += ([""] if blank else []) + _scale_rows(element_ids, 2, root_scale, all_elements)
    return out


def split_riparian_v413(model):
    """Split the riparian vegetation of a v4.13 root zone written by convert_to_v413
    into two categories with the same parameters (RV and RV2), each with half the
    riparian area of every element: the same system, described differently."""
    path = model.sim / "RootZone" / "NativeVeg" / "NativeVeg_MAIN.dat"
    d = _Data(path, len(model.elements()[0]))
    if (d.value(), d.value()) != ("1", "1"):
        raise ValueError(f"{path}: expected one native and one riparian category")
    codes = [d.scalar(), d.scalar()]
    out = ["    1  / NNTV", "    2  / NRPN"] + codes + ["    RV2"]
    out += [d.scalar(), d.scalar(), d.scalar()]                   # LUFLNVRV, FACT, ROOTNV
    rootrv = d.scalar()
    out += [rootrv, rootrv]
    for r in d.table():          # IE CNNV CNRV ICETNV ICETRV ICCFFNV ICCFFRV ISTRMRV
        f = r.split()
        if len(f) != 8:
            raise ValueError(f"{path}: unexpected row {r!r}")
        out.append("    " + "  ".join(f[:3] + [f[2]] + f[3:5] + [f[4]] + f[5:7] + [f[6]] + f[7:]))
    for r in d.rest():           # initial conditions: IE SMNV SMRV
        f = r.split()
        out.append("    " + "  ".join(f + [f[2]]))
    _write_data(path, out)
    area = model.sim / "RootZone" / "NativeVeg" / "NativeVegArea.dat"
    rows = _element_rows(area)
    lines = _read(area)
    for i, l in enumerate(lines):
        f = l.split()
        if _is_comment(l) or not f:
            continue
        stamp = f[0] if "_" in f[0] else None
        if stamp is None and "/" in l:
            continue
        rest = f[1:] if stamp else f
        e = int(rest[0])
        nv, rv = rows[e]
        new = "   ".join([str(e), repr(nv), repr(rv / 2), repr(rv / 2)])
        lines[i] = (f"   {stamp}   " if stamp else " " * 25) + new + "\n"
    _write(area, lines)


LAND_USES = ("nonponded", "ponded", "urban", "native")


def convert_to_v413(model, crop_coeffs=(1.0,), nonponded_kc_column=1, nonponded_ia=None,
                    nonponded_root_scale=None, ia=None, root_scale=None, root_scale_all_elements=False,
                    blank_lines=False):
    """Rewrite ``model``'s root zone in v4.13 form (see the module docstring).

    crop_coeffs: the (constant) columns of the crop/habitat coefficient file; ponded,
    urban and native lands use column 1. Non-ponded crops use column
    ``nonponded_kc_column``, initial abstraction ``nonponded_ia`` (default 0.2) and
    root depths scaled by ``nonponded_root_scale`` at every element (default none).
    ``ia`` and ``root_scale`` are {land use: value} for the land uses of LAND_USES
    (the non-ponded ones override the ``nonponded_`` arguments): the initial
    abstraction of every element (urban and native lands then get the IA columns) and
    root depth scaling factors, listed for every element or, with
    ``root_scale_all_elements``, in one row with element ID 0. ``blank_lines`` puts a
    blank line before each of these data sets and before the urban and native tables.
    """
    element_ids = model.elements()[0]
    n_elements = len(element_ids)
    ia = dict(ia or {})
    root_scale = dict(root_scale or {})
    ia.setdefault("nonponded", nonponded_ia)
    root_scale.setdefault("nonponded", nonponded_root_scale)
    assert set(ia) | set(root_scale) <= set(LAND_USES), (ia, root_scale)
    rz = model.sim / "RootZone"
    main = _read(rz / "RootZone_MAIN.dat")
    assert main[0].startswith("#4.12"), main[0]
    main[0] = "#4.13\n"
    _write(rz / "RootZone_MAIN.dat", main)
    opts = {k: dict(ia=ia.get(k), root_scale=root_scale.get(k), element_ids=element_ids,
                    all_elements=root_scale_all_elements, blank=blank_lines) for k in LAND_USES}
    nonponded = lambda path, ne: _nonponded_v413(path, ne, nonponded_kc_column, **opts["nonponded"])  # noqa: E731
    for rel, conv in (("NonPondedAg/NonPondedAg_MAIN.dat", nonponded),
                      ("PondedAg/PondedAg_MAIN.dat", lambda path, ne: _ponded_v413(path, ne, **opts["ponded"])),
                      ("Urban/Urban_MAIN.dat", lambda path, ne: _urban_v413(path, ne, **opts["urban"])),
                      ("NativeVeg/NativeVeg_MAIN.dat", lambda path, ne: _native_v413(path, ne, **opts["native"]))):
        _write_data(rz / rel, conv(rz / rel, n_elements))
    # one crop/habitat coefficient column, 1.0 at all times
    set_crop_coefficients(model, [("12/31/2500_24:00", crop_coeffs)])


def set_crop_coefficients(model, records):
    """Write the crop/habitat coefficient file (Simulation/CropCoeff.dat) with the
    time-stamped ``records`` [(time stamp, [value per column])] and list it in the
    simulation main file (entry 12; read with the ET data for root zone v4.13)."""
    ncol = len(records[0][1])
    _write_data(model.sim / "CropCoeff.dat",
                [f"    {ncol}   / NCFF", "    1   / NSPCFF", "    0   / NFQCFF", "        / DSSFL"]
                + [f"    {t}   " + "   ".join(repr(float(c)) for c in vals) for t, vals in records])
    lines = _read(model.main)
    hits = [i for i, l in enumerate(lines) if not _is_comment(l) and "/12:" in l.replace(" ", "")]
    assert len(hits) == 1, hits
    i = hits[0]
    if not lines[i].lstrip().startswith("CropCoeff.dat"):
        lines[i] = "     CropCoeff.dat" + lines[i][len("     CropCoeff.dat"):]
    _write(model.main, lines)


# ----------------------------------------------------------------------
# v4.12 edits that a v4.13 option must reproduce
# ----------------------------------------------------------------------
def scale_et_columns(model, columns, factor):
    """Multiply ET data columns (1-based) of Simulation/ET.dat by ``factor``."""
    path = model.sim / "ET.dat"
    lines = _read(path)
    for i, l in enumerate(lines):
        f = l.split()
        if _is_comment(l) or not f or "_" not in f[0]:   # data rows start with a time stamp
            continue
        for c in columns:
            f[c] = repr(float(f[c]) * factor)
        lines[i] = "  " + "   ".join(f) + "\n"
    _write(path, lines)


ROOT_DEPTH_TAGS = {"urban": ("Urban/Urban_MAIN.dat", ("ROOTURB",)),
                   "native": ("NativeVeg/NativeVeg_MAIN.dat", ("ROOTNV", "ROOTRV")),
                   "ponded": ("PondedAg/PondedAg_MAIN.dat",
                              ("ROOTRI_FL", "ROOTRI_NFL", "ROOTRI_NDC", "ROOTRF_SL", "ROOTRF_PR"))}


def scale_root_depths(model, land_use, factor):
    """Multiply the root depths of a land use ('nonponded', 'ponded', 'urban' or
    'native'; v4.12 or v4.13 file) by ``factor``."""
    if land_use == "nonponded":
        return scale_nonponded_root_depths(model, factor)
    rel, tags = ROOT_DEPTH_TAGS[land_use]
    path = model.sim / "RootZone" / rel
    for t in tags:
        set_tagged_value(path, t, repr(float(get_tagged_value(path, t)) * factor))


def scale_nonponded_root_depths(model, factor):
    """Multiply the non-ponded crops' root depths (v4.12 or v4.13 file) by ``factor``."""
    path = model.sim / "RootZone" / "NonPondedAg" / "NonPondedAg_MAIN.dat"
    d = _Data(path, 0)
    ncrop = int(d.value())
    # root depth rows follow FACT: "crop  depth  fraction-column"
    k = next(i for i, l in enumerate(d.lines) if l.split("/")[-1].strip().startswith("FACT")) + 1
    target = d.lines[k:k + ncrop]
    lines = _read(path)
    for row in target:
        i = next(j for j, l in enumerate(lines) if l.rstrip("\r\n") == row)
        f = row.split()
        f[1] = repr(float(f[1]) * factor)
        lines[i] = "    " + "   ".join(f) + "\n"
    _write(path, lines)


# ----------------------------------------------------------------------
# root zone v4.0, v4.01, v4.1 and v4.11
# ----------------------------------------------------------------------
# The earlier 4.x versions read the same land use files as v4.12 (v4.1 and v4.11
# use the same classes; v4.0's native/riparian file has no ISTRMRV column) and
# differ in the root zone main file:
#   v4.12  main file lists the surface flow destination file (DESTFL); each element
#          row gives destination columns for ag, urban indoors, urban outdoors and
#          native/riparian lands (all land uses may go to different places)
#   v4.11  one destination per element (type and ID on the element row, after IMSRC;
#          KPonded is the last column) and the end-of-simulation moisture file FNSMFL
#   v4.1   v4.11 without the Z-Budget output files (ZLWUBUDFL, ZRZBUDFL)
#   v4.01  v4.0 with the Z-Budget output files
#   v4.0   v4.1 without root water uptake from groundwater (GWUPTK), the land use
#          area scaling factor output (ARSCLFL), capillary rise (FACTCPRISE and the
#          CPRISE column) and riparian ET from streams (ISTRMRV)
# So the SampleModel's root zone can be written in each of these versions only when
# every land use at an element drains to the same place, and (for v4.0/v4.01) root
# water uptake from groundwater is off, capillary rise is 0 and riparian
# vegetation takes no stream water; the converters check that.
def surface_flow_destinations(model):
    """{element id: (destination type, destination id)} of the v4.12 root zone, one per
    element; raises if an element's land uses drain to different places."""
    rz = model.sim / "RootZone"
    main = _Data(rz / "RootZone_MAIN.dat", 0)
    rows = [l.split() for l in main.lines if len(l.split()) == 16 and "/" not in l]
    dest_file = next(l for l in main.lines if l.split("/")[-1].strip().startswith("DESTFL"))
    d = _Data(model.sim / dest_file.split("/")[0].strip().replace("\\", "/"), 0)
    ncol, nsp = int(d.value()), int(d.value())
    d.value()                                                     # NFQDSTN
    if nsp != 1:
        raise ValueError("surface flow destination file: expected one constant record")
    fields = d.scalar().split()[1:]
    cols = [tuple(int(v) for v in f.strip("()").split(",")) for f in fields]
    assert len(cols) == ncol, (ncol, fields)
    out = {}
    for r in rows:
        dests = {cols[int(c) - 1] for c in r[12:16]}
        if len(dests) != 1:
            raise ValueError(f"element {r[0]}: land uses drain to different places {dests}")
        out[int(r[0])] = dests.pop()
    return out


def _v412_main(model):
    """The v4.12 main file: (control lines by tag, element rows)."""
    d = _Data(model.sim / "RootZone" / "RootZone_MAIN.dat", 0)
    assert d.scalar().startswith("#4.12")
    tags = ["RZCONV", "RZITERMX", "FACTCN", "GWUPTK", "AGNPFL", "PFL", "URBFL", "NVRVFL", "RFFL",
            "RUFL", "IPFL", "MSRCFL", "AGWDFL", "LWUBUDFL", "RZBUDFL", "ZLWUBUDFL", "ZRZBUDFL",
            "ARSCLFL", "FACTK", "FACTCPRISE", "TUNITK", "DESTFL"]
    lines = {}
    for t in tags:
        line = d.scalar()
        if line.split("/")[-1].split()[0] != t:
            raise ValueError(f"RootZone_MAIN.dat: expected {t}, found {line!r}")
        lines[t] = line
    rows = [l.split() for l in d.rest()]
    assert all(len(r) == 16 for r in rows)
    return lines, rows


def convert_to_v4x(model, version):
    """Rewrite ``model``'s root zone main file as ``version`` ('4.0', '4.01', '4.1' or
    '4.11'); see the notes above. For v4.0/v4.01 also drop the native/riparian file's
    ISTRMRV column."""
    if version not in ("4.0", "4.01", "4.1", "4.11"):
        raise ValueError(version)
    v40 = version in ("4.0", "4.01")
    zbud = version in ("4.01", "4.11")
    lines, rows = _v412_main(model)
    if v40 and int(lines["GWUPTK"].split()[0]) != 0:          # v4.1x keep GWUPTK
        raise ValueError("root water uptake from groundwater is on (v4.0x have none)")
    dest = surface_flow_destinations(model)
    rz = model.sim / "RootZone"

    tags = ["RZCONV", "RZITERMX", "FACTCN"] + ([] if v40 else ["GWUPTK"])
    tags += ["AGNPFL", "PFL", "URBFL", "NVRVFL", "RFFL", "RUFL", "IPFL", "MSRCFL", "AGWDFL",
             "LWUBUDFL", "RZBUDFL"]
    tags += ["ZLWUBUDFL", "ZRZBUDFL"] if zbud else []
    tags += [] if v40 else ["ARSCLFL"]
    out = [lines[t] for t in tags]
    out.append("                / FNSMFL")                    # no end-of-simulation moisture output
    # the 4.1x readers count the lines up to here (to tell whether ARSCLFL is given),
    # up to the next comment line
    out.append("C")
    out += [lines["FACTK"]] + ([] if v40 else [lines["FACTCPRISE"]]) + [lines["TUNITK"]]
    out.append("C   IE WP FC TN LAMBDA K RHC " + ("" if v40 else "CPRISE ")
               + "IRNE FRNE IMSRC TYPDST DST KPonded")
    for r in rows:
        # v4.12: IE WP FC TN LAMBDA K KPonded RHC CPRISE IRNE FRNE IMSRC ICDST(4)
        if v40 and float(r[8]) != 0.0:
            raise ValueError(f"element {r[0]}: capillary rise {r[8]} (v4.0 has none)")
        typ, dst = dest[int(r[0])]
        f = r[:6] + [r[7]] + ([] if v40 else [r[8]]) + r[9:12] + [str(typ), str(dst), r[6]]
        out.append("    " + "  ".join(f))
    _write_data(rz / "RootZone_MAIN.dat", out, version="#" + version)

    if v40:
        path = rz / "NativeVeg" / "NativeVeg_MAIN.dat"
        d = _Data(path, len(rows))
        nv = [d.scalar() for _ in range(4)]                       # LUFLNVRV, FACT, ROOTNV, ROOTRV
        for r in d.table():                                       # IE CNNV CNRV ICETNV ICETRV ISTRMRV
            f = r.split()
            if int(f[5]) != 0:
                raise ValueError(f"element {f[0]}: riparian ET from stream node {f[5]} (v4.0 has none)")
            nv.append("    " + "  ".join(f[:5]))
        nv += d.rest()                                            # initial conditions
        _write_data(path, nv)


# Comparing the root zone outputs of two versions. The budget tables differ in
# layout from version to version: v4.12 splits storage into moisture and pond
# storage and has surface flow to groundwater columns, the v4.1x tables have
# inflow as surface runoff (and a pond drain column for the non-ponded crop
# budget), v4.0x tables have no columns for root water uptake from groundwater
# or riparian ET from streams.
STORAGE_PARTS = {"Beginning Storage (+)": ("Beginning Moisture Storage (+)", "Beginning Pond Storage (+)"),
                 "Ending Storage (-)": ("Ending Moisture Storage (-)", "Ending Pond Storage (-)")}


def budget_tables(path):
    """[{column title: values}] per location of a budget HDF file (read with pywfm)."""
    import pywfm
    b = pywfm.IWFMBudget(str(path))
    try:
        return [{c: v[c].to_numpy(float) for c in v.columns if c != "Time"}
                for v in (b.get_values(i) for i in range(1, b.get_n_locations() + 1))]
    finally:
        b.close_budget_file()


def zbudget_tables(path):
    """{data set: values} of a Z-Budget HDF file (element data, not the attributes)."""
    import h5py
    out = {}
    with h5py.File(path, "r") as f:
        f.visititems(lambda n, o: out.__setitem__(n, o[()])
                     if isinstance(o, h5py.Dataset) and not n.startswith("Attributes") else None)
    return out


def column_differences(new, old):
    """Differences between a table of root zone flows written by v4.12 (``new``) and the
    same table written by an earlier version (``old``), both {title: values}. Columns in
    both must be identical; a total storage column only in ``old`` must equal moisture
    plus pond storage in ``new``; any other column in only one of them must be zero (it
    is a process the other version does not have, and that the system does not use)."""
    diffs, parts_used = [], set()
    for k, v in old.items():
        if k in new:
            if not np.array_equal(new[k], v):
                diffs.append(f"{k}: differs (max {np.abs(new[k] - v).max():.3e})")
            continue
        whole = next((w for w in STORAGE_PARTS if k.endswith(w)), None)
        parts = [k[:-len(whole)] + p for p in STORAGE_PARTS[whole] if k[:-len(whole)] + p in new] if whole else []
        if parts:
            parts_used.update(parts)
            if not np.array_equal(sum(new[p] for p in parts), v):
                diffs.append(f"{k}: is not the sum of {parts}")
        elif np.any(v != 0):
            diffs.append(f"{k}: only in the earlier version, and not zero")
    for k, v in new.items():
        if k not in old and k not in parts_used and np.any(v != 0):
            diffs.append(f"{k}: only in v4.12, and not zero")
    return diffs


def root_zone_differences(dir_new, dir_old):
    """column_differences for every root zone and land and water use budget and
    Z-Budget file the earlier version (results folder ``dir_old``) wrote."""
    dir_new, dir_old = Path(dir_new), Path(dir_old)
    diffs = []
    for name in ("RootZone.hdf", "LWU.hdf", "RZBud_TO.hdf", "LWU_TO.hdf"):
        a, b = budget_tables(dir_new / name), budget_tables(dir_old / name)
        assert len(a) == len(b), name
        for loc, (ta, tb) in enumerate(zip(a, b), 1):
            diffs += [f"{name} location {loc}: {d}" for d in column_differences(ta, tb)]
    for name in ("RootZone_ZBud.hdf", "LWU_ZBud.hdf"):
        if (dir_old / name).exists():
            diffs += [f"{name}: {d}" for d in column_differences(zbudget_tables(dir_new / name),
                                                                 zbudget_tables(dir_old / name))]
    return diffs


def roundoff_differences(dir_a, dir_b, names, rtol=1e-10):
    """Differences between the HDF files ``names`` in two results folders beyond
    ``rtol`` times the largest value of each data set (attributes must be equal)."""
    import h5py
    diffs = []
    for name in names:
        with h5py.File(Path(dir_a) / name, "r") as fa, h5py.File(Path(dir_b) / name, "r") as fb:
            da, db = {}, {}
            fa.visititems(lambda n, o: da.__setitem__(n, o[()]) if isinstance(o, h5py.Dataset) else None)
            fb.visititems(lambda n, o: db.__setitem__(n, o[()]) if isinstance(o, h5py.Dataset) else None)
        for k in sorted(set(da) | set(db)):
            if k not in da or k not in db or da[k].shape != db[k].shape:
                diffs.append(f"{name}/{k}: not in both, or shapes differ")
            elif da[k].dtype.kind != "f" or k.startswith("Attributes"):
                if not np.array_equal(da[k], db[k]):
                    diffs.append(f"{name}/{k}: differs")
            elif da[k].size:
                err = np.abs(da[k] - db[k]).max()
                if err > rtol * np.abs(da[k]).max():
                    diffs.append(f"{name}/{k}: differs by {err:.3e} (largest value {np.abs(da[k]).max():.3e})")
    return diffs


# ----------------------------------------------------------------------
# root zone v5.0
# ----------------------------------------------------------------------
# v5.0 simulates one "average crop" per subregion (the subregion's crops weighted by
# area) on NSOIL soil types, with parameters by subregion. It is a different model
# from v4.12, so the SampleModel cannot be rewritten to give the same results;
# convert_to_v50 builds a v5.0 root zone from the SampleModel's land use, soils,
# ET and water use data instead.
V50_CROPS = [("TO", 5.0, 1, 1), ("AL", 6.0, 2, 2), ("RI", 2.0, 3, 1)]  # code, root depth, ET column, IrigPeriod column
V50_CN = {1: 70.0, 2: 88.0}            # by subregion (the SampleModel's element CNs: 65/75 and 90/85)
V50_SOIL = "0.0  0.20  0.45  0.62  2.60  2  0"   # WP FC TN LAMBDA K RHC IMSRC (the SampleModel's soil)


def _element_rows(path):
    """{element id: [values]} of a single-time land use file (the SampleModel's)."""
    rows = {}
    for l in _read(path):
        f = l.split()
        if _is_comment(l) or not f:
            continue
        if "_" in f[0]:          # the time stamp on the first row
            f = f[1:]
        elif "/" in l:           # header values
            continue
        rows[int(f[0])] = [float(v) for v in f[1:]]
    return rows


def _area_file(path, header_tag, rows):
    """A land use area file with one time (constant areas)."""
    lines = [f"    1.0   / FACT{header_tag}", "    1   / NSP", "    0   / NFQ", "        / DSSFL"]
    first = True
    for key, vals in rows:
        stamp = "    09/30/2500_24:00" if first else "                    "
        lines.append(f"{stamp}  {key}  " + "  ".join(repr(float(v)) for v in vals))
        first = False
    _write_data(path, lines)


def lake_elements(model):
    """Element IDs under lakes (PreProcessor Lake.dat, version 4.0)."""
    path = model.pp / "Lake.dat"
    if not path.exists():
        return set()
    rows = [l.split("/")[0].split() for l in _read(path) if not _is_comment(l) and l.strip() and not l.startswith("#")]
    nlake = int(rows[0][0])
    elems, k = set(), 1
    for _ in range(nlake):
        n = int(rows[k][3])
        elems.add(int(rows[k][4]))
        elems.update(int(r[0]) for r in rows[k + 1:k + n])
        k += n
    return elems


def element_areas(model):
    """{element id: area} from the PreProcessor's nodes and elements."""
    ids, x, y = model.nodes()
    at = {int(n): i for i, n in enumerate(ids)}
    eids, verts, _ = model.elements()
    areas = {}
    for e, vs in zip(eids, verts):
        p = [at[int(v)] for v in vs if v > 0]
        xs, ys = x[p] - x[p[0]], y[p] - y[p[0]]
        areas[int(e)] = 0.5 * abs(sum(xs[i] * ys[(i + 1) % len(p)] - xs[(i + 1) % len(p)] * ys[i]
                                      for i in range(len(p))))
    return areas


def convert_to_v50(model, ag_initial=(0.25, 0.40), ag_root_depths=None):
    """Replace ``model``'s root zone with a v5.0 root zone built from its data.

    ag_initial: initial ag soil moisture content [L/L] of subregions 1 and 2.
    ag_root_depths: root depths of the three crops (TO, AL, rice), default 5, 6, 2.
    Returns {subregion: {ag_area, root_depth (of the average crop), urban_area, native_area,
    riparian_area}} as the inputs define them.
    """
    sim, rz = model.sim, model.sim / "RootZone"
    eids, _, subregion = model.elements()
    region_of = {int(e): int(s) for e, s in zip(eids, subregion)}
    area = element_areas(model)
    depths = list(ag_root_depths or [c[1] for c in V50_CROPS])

    # land use: fractions of each element in the SampleModel (FACT 0.0 files)
    crops = _element_rows(rz / "NonPondedAg" / "CropAreas.dat")      # TO, AL
    ponded = _element_rows(rz / "PondedAg" / "RiceAreas.dat")        # 5 ponded crops (rice NDC used)
    urban = _element_rows(rz / "Urban" / "UrbanAreas.dat")
    native = _element_rows(rz / "NativeVeg" / "NativeVegArea.dat")
    frac = {e: (crops[e][0], crops[e][1], sum(ponded[e])) for e in area}
    ag_elem = [(e, [area[e] * sum(frac[e])]) for e in sorted(area)]
    crop_region = {r: [0.0, 0.0, 0.0] for r in (1, 2)}
    for e in area:
        for k in range(3):
            crop_region[region_of[e]][k] += area[e] * frac[e][k]
    v50 = rz / "v50"
    v50.mkdir(exist_ok=True)
    _area_file(v50 / "AgElemArea.dat", "LAG", ag_elem)
    _area_file(v50 / "CropSubregionArea.dat", "LAGSR", sorted(crop_region.items()))
    _area_file(v50 / "UrbanArea.dat", "LU", [(e, [area[e] * urban[e][0]]) for e in sorted(area)])
    _area_file(v50 / "NVRVArea.dat", "LNV", [(e, [area[e] * native[e][0], area[e] * native[e][1]])
                                             for e in sorted(area)])
    # urban demand: the SampleModel's 1000 people x 0.0003 TAF/person/month in each subregion
    _write_data(v50 / "UrbanDemand.dat",
                ["    2   / NCOLDM", "    43560000.0   / FACT (TAF -> cu ft)", "    1   / NSP", "    0   / NFQ",
                 "        / DSSFL", "    09/30/2500_24:00   0.3   0.3"])

    ag = [f"    {len(V50_CROPS)}   / NCROP",
          "    RootZone\\v50\\CropSubregionArea.dat   / LUFLAGSR",
          "    RootZone\\v50\\AgElemArea.dat          / LUFLAG",
          "    1.0   / FACTLTOU", "    FT   / UNITLTOU",
          "    ..\\Results\\AvgCrop.out   / AVGCRPFL",
          "    1.0   / FACT"]
    ag += [f"    {repr(float(d))}   / ROOTCP" for d in depths]
    ag += [f"    {r}  {V50_CN[r]}" for r in (1, 2)]                                       # CN
    ag += ["    0  " + "  ".join(str(c[2]) for c in V50_CROPS)]                           # ETc columns
    ag += ["    RootZone\\IrigPeriod.dat   / IPFL", "    0  " + "  ".join(str(c[3]) for c in V50_CROPS)]
    ag += ["    RootZone\\NonPondedAg\\MinMoist.dat   / MINSMFL", "    0  1  2  1"]
    ag += ["        / TRGSMFL", "        / AGWDFL", "    0   / FLDMD", "    0  0  1  1"]
    ag += [f"    {r}  0.9  {repr(float(s))}" for r, s in zip((1, 2), ag_initial)]          # FSOILMP, SOILM
    _write_data(v50 / "Ag_MAIN.dat", ag)

    dest_cols = {1: (1, 18), 2: (1, 6)}   # SurfaceFlowDest.dat columns: (type, stream node)
    soil_rows = {}
    for l in _read(rz / "RootZone_MAIN.dat"):
        f = l.split()
        if not _is_comment(l) and len(f) == 16 and "/" not in l:
            soil_rows[int(f[0])] = f
    urb = ["    RootZone\\v50\\UrbanArea.dat   / LUFLU", "    1.0   / FACT", "    2.0   / ROOTURB"]
    urb += [f"    {r}  {V50_CN[r]}" for r in (1, 2)]
    urb += ["    RootZone\\v50\\UrbanDemand.dat   / WTRDMDFL",
            "    RootZone\\Urban\\UrbanWaterUseSpecs.dat   / URBSPECFL"]
    urb += [f"    {r}  0.5  {r}  1  4  2  2" for r in (1, 2)]   # PERV ICWTRDMD ICURBSPEC ICETURB ICRTFURB ICRUFURB
    urb += [f"    {e}  {dest_cols[int(soil_rows[e][14])][0]}  {dest_cols[int(soil_rows[e][14])][1]}"
            for e in sorted(area)]
    urb += ["    0  0.9  0.25"]
    _write_data(v50 / "Urban_MAIN.dat", urb)

    nv = ["    RootZone\\v50\\NVRVArea.dat   / LUFLNVRV", "    1.0   / FACT", "    3.0   / ROOTNV",
          "    3.0   / ROOTRV"]
    nv += [f"    {r}  {V50_CN[r]}  {V50_CN[r]}" for r in (1, 2)]
    nv += ["    0  5  5", "    0  0.25  0.25"]
    _write_data(v50 / "NVRV_MAIN.dat", nv)

    main = ["    0.001   / RZCONV", "    150   / RZITERMX", "    1   / NSOIL", "    0.0833333   / FACTCN",
            "    RootZone\\v50\\Ag_MAIN.dat   / AGFL", "    RootZone\\v50\\Urban_MAIN.dat   / URBFL",
            "    RootZone\\v50\\NVRV_MAIN.dat   / NVRVFL", "    RootZone\\ReturnFlowFrac.dat   / RFFL",
            "    RootZone\\ReuseFrac.dat   / RUFL", "        / MSRCFL",
            "    ..\\Results\\LWU.hdf   / LWUBUDFL", "    ..\\Results\\RootZone.hdf   / RZBUDFL",
            "    ..\\Results\\LWU_ZBud.hdf   / ZLWUBUDFL", "    ..\\Results\\RootZone_ZBud.hdf   / ZRZBUDFL",
            "        / FNSMFL", "    0.03281   / FACTK", "    1hour   / TUNITK"]
    main += [f"    {r}  {V50_SOIL}" for r in (1, 2)]
    main += [f"    {e}  1  {soil_rows[e][9]}  {soil_rows[e][10]}  {dest_cols[int(soil_rows[e][12])][0]}  "
             f"{dest_cols[int(soil_rows[e][12])][1]}" for e in sorted(area)]
    _write_data(v50 / "RootZone_MAIN.dat", main, version="#5.0")
    lines = _read(model.main)
    hits = [i for i, l in enumerate(lines) if not _is_comment(l) and "/ 5:" in l]
    assert len(hits) == 1, hits
    lines[hits[0]] = lines[hits[0]].replace("RootZone\\RootZone_MAIN.dat", "RootZone\\v50\\RootZone_MAIN.dat ")
    _write(model.main, lines)

    lakes = lake_elements(model)
    out = {}
    for r in (1, 2):
        a = crop_region[r]
        # v5.0 has no land use on lake elements, and scales each element's land use
        # areas to add up to the element area
        elems = [e for e in area if region_of[e] == r and e not in lakes]
        total = {e: sum(frac[e]) + urban[e][0] + native[e][0] + native[e][1] for e in elems}
        out[r] = dict(ag_area=sum(area[e] * sum(frac[e]) / total[e] for e in elems),
                      root_depth=sum(d * x for d, x in zip(depths, a)) / sum(a),
                      urban_area=sum(area[e] * urban[e][0] / total[e] for e in elems),
                      native_area=sum(area[e] * native[e][0] / total[e] for e in elems),
                      riparian_area=sum(area[e] * native[e][1] / total[e] for e in elems))
    return out


# ----------------------------------------------------------------------
# v4.12 inputs the SampleModel leaves at their defaults: surface flow
# destinations, soil parameters, land use areas, riparian ET from streams
# ----------------------------------------------------------------------
# Element rows of the v4.12 main file (RootZone_v412_New):
#   IE WP FC TN LAMBDA K KPonded RHC CPRISE IRNE FRNE IMSRC ICDSTAG ICDSTURBIN ICDSTURBOUT ICDSTNVRV
# The four ICDST* are columns of the surface flow destination file, whose (constant)
# record lists one (type, ID) pair per column. Destination types (Package_Misc.f90):
DEST_OUTSIDE, DEST_STREAM, DEST_ELEMENT, DEST_LAKE, DEST_SUBREGION, DEST_GW = 0, 1, 2, 3, 4, 5
SOIL_FIELDS = {"WP": 1, "FC": 2, "TN": 3, "LAMBDA": 4, "K": 5, "KPONDED": 6, "RHC": 7, "CPRISE": 8,
               "IRNE": 9, "FRNE": 10, "IMSRC": 11}


def _main_element_rows(path):
    """(lines, {element id: line index}) of a root zone main file's element rows
    (v4.12: 16 fields; v4.1 and v4.11: 14)."""
    lines = _read(path)
    rows = {int(l.split()[0]): i for i, l in enumerate(lines)
            if not _is_comment(l) and len(l.split()) in (14, 16) and "/" not in l}
    return lines, rows


def _edit_main_rows(model, edit):
    """Apply ``edit(element id, fields)`` (in place) to every element row of the
    root zone main file."""
    path = model.sim / "RootZone" / "RootZone_MAIN.dat"
    lines, rows = _main_element_rows(path)
    for e, i in rows.items():
        f = lines[i].split()
        edit(e, f)
        lines[i] = "   " + "   ".join(f) + "\n"
    _write(path, lines)


def set_main_entry(model, tag, value):
    """Set the entry labelled ``/ TAG`` of the root zone main file, which may be
    blank (an optional output file such as ARSCLFL)."""
    path = model.sim / "RootZone" / "RootZone_MAIN.dat"
    lines = _read(path)
    hits = [i for i, l in enumerate(lines)
            if not _is_comment(l) and "/" in l and l.split("/")[-1].split()[:1] == [tag]]
    if len(hits) != 1:
        raise ValueError(f"{path}: expected one '/ {tag}' line, found {len(hits)}")
    lines[hits[0]] = f"          {value}   / {tag}\n"
    _write(path, lines)


def destination_columns(model):
    """{element id: (ag, urban indoors, urban outdoors, native/riparian) destination
    columns} of the v4.12 root zone."""
    lines, rows = _main_element_rows(model.sim / "RootZone" / "RootZone_MAIN.dat")
    return {e: tuple(int(v) for v in lines[i].split()[12:16]) for e, i in rows.items()}


def set_surface_flow_destinations(model, columns, element_columns=None):
    """Rewrite the v4.12 surface flow destination file as one constant record of
    ``columns`` [(type, ID), ...]; ``element_columns`` ({element id: (ag, urban
    indoors, urban outdoors, native/riparian)} for the elements to change) points
    elements at them."""
    _write_data(model.sim / "RootZone" / "SurfaceFlowDest.dat",
                [f"    {len(columns)}   / NDSTN", "    1   / NSPDSTN", "    0   / NFQDSTN",
                 "    12/31/2500_24:00   " + "  ".join(f"({t},{d})" for t, d in columns)])
    if element_columns:
        def edit(e, f):
            if e in element_columns:
                f[12:16] = [str(c) for c in element_columns[e]]
        _edit_main_rows(model, edit)


def set_v4x_destinations(model, destinations):
    """Set the surface flow destination (type, ID) of elements of a v4.1x root zone
    main file (written by convert_to_v4x): ``destinations`` {element id: (type, ID)}."""
    def edit(e, f):
        if e in destinations:
            assert len(f) == 14, f      # ... IRNE FRNE IMSRC TYPDST DST KPonded
            f[11:13] = [str(v) for v in destinations[e]]
    _edit_main_rows(model, edit)


def set_soil_values(model, field, values):
    """Set a v4.12 element parameter (a SOIL_FIELDS name) to ``values`` ({element
    id: value}, or one value for every element)."""
    k = SOIL_FIELDS[field]

    def edit(e, f):
        if np.isscalar(values):
            f[k] = str(values)
        elif e in values:
            f[k] = str(values[e])
    _edit_main_rows(model, edit)


def land_use_fractions(model, relpath):
    """{element id: [values]} of a single-time land use area file under
    Simulation/RootZone (the SampleModel's give fractions of the element area)."""
    return _element_rows(model.sim / "RootZone" / relpath)


def set_land_use_fractions(model, relpath, values):
    """Set the values of elements in a single-time land use area file (``relpath``
    under Simulation/RootZone, e.g. 'NativeVeg/NativeVegArea.dat'): ``values`` is
    {element id: [value per land use column]}."""
    path = model.sim / "RootZone" / relpath
    lines = _read(path)
    done = set()
    for i, l in enumerate(lines):
        f = l.split()
        if _is_comment(l) or not f:
            continue
        stamp = f[0] if "_" in f[0] else None          # the time stamp on the first row
        if stamp is None and "/" in l:                 # header values
            continue
        rest = f[1:] if stamp else f
        e = int(rest[0])
        if e not in values:
            continue
        if e in done or len(rest) - 1 != len(values[e]):
            raise ValueError(f"{path}: element {e} listed twice, or not with {len(values[e])} values")
        done.add(e)
        new = "   ".join([str(e)] + [repr(float(v)) for v in values[e]])
        lines[i] = (f"   {stamp}   " if stamp else " " * 25) + new + "\n"
    if set(values) - done:
        raise ValueError(f"{path}: elements {sorted(set(values) - done)} not found")
    _write(path, lines)


PONDED_TABLES = ("ET", "DEMAND", "IRIGPERIOD", "PONDDEPTH", "DECOMP", "RETURN", "REUSE")


def set_ponded_columns(model, table, columns):
    """Set a column pointer table of the v4.12 ponded crop file to one row for all
    elements: ``table`` is one of PONDED_TABLES (ETc, water supply requirement,
    irrigation period, ponding depth, non-flooded rice decomposition water, return
    flow and re-use depth columns), ``columns`` one column per ponded crop (in
    PONDED_CODES order), or for DECOMP the one column."""
    path = model.sim / "RootZone" / "PondedAg" / "PondedAg_MAIN.dat"
    lines = _read(path)
    raw = [i for i, l in enumerate(lines) if l.strip() and not _is_comment(l)]
    d = _Data(path, len(model.elements()[0]))
    d.scalar()                                                    # LUFLP
    nb = int(d.value())
    d.k += nb + 3 + len(PONDED_CODES)                             # budget crops, CLWUBUDFL, CRZBUDFL, FACT, root depths
    d.table()                                                     # curve numbers
    starts = {}
    for name in PONDED_TABLES:
        if name == "PONDDEPTH":
            d.k += 2                                              # PNDTHFL, FLOWFL
        starts[name] = d.k
        if len(d.table()) != 1:
            raise ValueError(f"{path}: the {name} table is not one row for all elements")
    n = 1 if table == "DECOMP" else len(PONDED_CODES)
    if len(columns) != n:
        raise ValueError(f"{table}: expected {n} columns, got {columns}")
    i = raw[starts[table]]
    assert lines[i].split()[0] == "0" and len(lines[i].split()) == n + 1, lines[i]
    lines[i] = "    0   " + "   ".join(str(c) for c in columns) + "\n"
    _write(path, lines)


def add_monthly_column(path, ncol_tag, values):
    """Append a column to a monthly time series file whose 12 records are stamped
    MM/DD/4000_24:00 (every year) and whose column count is labelled ``ncol_tag``:
    ``values`` {month (1-12): value}, 0 for the months not given. Returns the new
    column's number."""
    ncol = int(get_tagged_value(path, ncol_tag)) + 1
    set_tagged_value(path, ncol_tag, ncol)
    lines = _read(path)
    months = set()
    for i, l in enumerate(lines):
        f = l.split()
        if _is_comment(l) or not f or not f[0].endswith("_24:00") or "/4000_" not in f[0]:
            continue
        if len(f) != ncol:
            raise ValueError(f"{path}: record {f[0]} has {len(f) - 1} columns, expected {ncol - 1}")
        month = int(f[0][:2])
        months.add(month)
        lines[i] = "   " + "   ".join(f + [repr(float(values.get(month, 0.0)))]) + "\n"
    if months != set(range(1, 13)):
        raise ValueError(f"{path}: expected one record per month, found months {sorted(months)}")
    _write(path, lines)
    return ncol


def set_riparian_stream_nodes(model, nodes):
    """Set ISTRMRV, the stream node that meets the riparian ET the soil can't, of
    elements (v4.12 native/riparian file, last column; 0 = none): ``nodes``
    {element id: stream node}."""
    path = model.sim / "RootZone" / "NativeVeg" / "NativeVeg_MAIN.dat"
    lines = _read(path)
    done = set()
    for i, l in enumerate(lines):
        f = l.split()
        if _is_comment(l) or len(f) != 6 or "/" in l:
            continue
        e = int(f[0])
        if e in nodes:
            f[5] = str(nodes[e])
            lines[i] = "   " + "   ".join(f) + "\n"
            done.add(e)
    if set(nodes) - done:
        raise ValueError(f"{path}: elements {sorted(set(nodes) - done)} not found")
    _write(path, lines)


def budget_totals(path):
    """{column title: values per time step} of a budget HDF file summed over its
    locations; a location named 'ENTIRE MODEL AREA' (the sum of the others) is left
    out."""
    import pywfm
    b = pywfm.IWFMBudget(str(path))
    try:
        out = {}
        for i, name in enumerate(b.get_location_names(), 1):
            if name.strip().upper() == "ENTIRE MODEL AREA":
                continue
            v = b.get_values(i)
            for c in v.columns:
                if c != "Time":
                    out[c] = out.get(c, 0.0) + v[c].to_numpy(float)
        return out
    finally:
        b.close_budget_file()


# ----------------------------------------------------------------------
# land use that changes during the run, final soil moisture output
# ----------------------------------------------------------------------
# The v4.x land use area files and the columns of the ten land uses they hold (in
# this order): non-ponded crops TO and AL, the five ponded crops (PONDED_CODES),
# urban, native and riparian vegetation.
LAND_USE_FILES = (("NonPondedAg/CropAreas.dat", 0, 2), ("PondedAg/RiceAreas.dat", 2, 5),
                  ("Urban/UrbanAreas.dat", 7, 1), ("NativeVeg/NativeVegArea.dat", 8, 2))
N_LAND_USES = 10
END_OF_DATA = "09/30/2500_24:00"


def element_land_use(model):
    """{element id: array of the ten land use values} of the v4.x land use area files
    (the SampleModel's: one record of fractions of the element area)."""
    rz = model.sim / "RootZone"
    out = {}
    for name, first, n in LAND_USE_FILES:
        for e, vals in _element_rows(rz / name).items():
            out.setdefault(e, np.zeros(N_LAND_USES))[first:first + n] = vals
    return out


def _two_record_file(path, first_rows, date, second_rows):
    """Rewrite a land use area file (header lines kept) with two records: ``first_rows``
    ({element: values}) up to ``date``, ``second_rows`` after."""
    head = [l.rstrip("\r\n") for l in _read(path)
            if not _is_comment(l) and "/" in l and "_24:00" not in l.split()[0]]
    if len(head) != 4:
        raise ValueError(f"{path}: expected 4 header lines (FACT NSP NFQ DSSFL), found {head}")
    lines = list(head)
    for stamp, rows in ((date, first_rows), (END_OF_DATA, second_rows)):
        for k, e in enumerate(sorted(rows)):
            lead = f"    {stamp}" if k == 0 else " " * (4 + len(stamp))
            lines.append(f"{lead}  {e}  " + "  ".join(repr(float(v)) for v in rows[e]))
    _write_data(path, lines)


def set_land_use_change(model, date, new):
    """Make the v4.x land use change after ``date``: the files' fractions until then,
    ``new`` ({element id: ten fractions of its area}) from the next time step on."""
    old = element_land_use(model)
    rz = model.sim / "RootZone"
    for name, first, n in LAND_USE_FILES:
        _two_record_file(rz / name, {e: v[first:first + n] for e, v in old.items()}, date,
                         {e: np.asarray(new[e])[first:first + n] for e in old})


def set_v50_land_use_change(model, date, new):
    """The same for a v5.0 root zone written by convert_to_v50 (element ag, urban and
    native/riparian areas; the subregional crop mix stays): ``new`` gives the ten
    v4.x land use fractions of each element, ag is the sum of the first seven."""
    v50 = model.sim / "RootZone" / "v50"
    area = element_areas(model)
    new = {e: np.asarray(v, float) for e, v in new.items()}
    for name, part in (("AgElemArea.dat", lambda v: [v[:7].sum()]), ("UrbanArea.dat", lambda v: [v[7]]),
                       ("NVRVArea.dat", lambda v: [v[8], v[9]])):
        path = v50 / name
        old = _element_rows(path)
        _two_record_file(path, old, date, {e: [area[e] * x for x in part(new[e])] for e in old})


# Land use groups a v4.0/v4.01 (convert_to_v4x) or v5.0 (convert_to_v50) root zone can
# leave out (its file name in the root zone main file blank): {group: (main file tag,
# area file under RootZone/, number of area columns)}
V4X_LAND_USE_GROUPS = {"nonponded": ("AGNPFL", "NonPondedAg/CropAreas.dat", 2),
                       "ponded": ("PFL", "PondedAg/RiceAreas.dat", 5),
                       "urban": ("URBFL", "Urban/UrbanAreas.dat", 1),
                       "native": ("NVRVFL", "NativeVeg/NativeVegArea.dat", 2)}
V50_LAND_USE_GROUPS = {"ag": ("AGFL", "v50/AgElemArea.dat", 1),
                       "urban": ("URBFL", "v50/UrbanArea.dat", 1),
                       "native": ("NVRVFL", "v50/NVRVArea.dat", 2)}


def leave_out_land_uses(model, groups, into):
    """Leave the land use ``groups`` (keys of V4X_LAND_USE_GROUPS or, for a v5.0 root
    zone, V50_LAND_USE_GROUPS) out of the root zone: their file names in the main file
    blank (and the irrigation period file's, when no ag is left in v4.x), their area
    of each element added to column ``into[1]`` (from 0) of group ``into[0]``'s area
    file, so every element keeps its land use area. Returns {element id: area value
    moved} (fractions for v4.x, areas for v5.0)."""
    rz = model.sim / "RootZone"
    v50 = (rz / "v50" / "RootZone_MAIN.dat").exists()
    table = V50_LAND_USE_GROUPS if v50 else V4X_LAND_USE_GROUPS
    moved = {}
    for g in groups:
        for e, vals in _element_rows(rz / table[g][1]).items():
            moved[e] = moved.get(e, 0.0) + sum(vals)
    path = rz / table[into[0]][1]
    rows = _element_rows(path)
    for e in rows:
        rows[e][into[1]] += moved.get(e, 0.0)
    head = [l.rstrip("\r\n") for l in _read(path)
            if not _is_comment(l) and "/" in l and "_24:00" not in l.split()[0]]
    lines = list(head)
    for k, e in enumerate(sorted(rows)):
        lead = f"    {END_OF_DATA}" if k == 0 else " " * (4 + len(END_OF_DATA))
        lines.append(f"{lead}  {e}  " + "  ".join(repr(float(v)) for v in rows[e]))
    _write_data(path, lines)
    main = root_zone_main(model)
    blanks = [table[g][0] for g in groups]
    if not v50 and {"nonponded", "ponded"} <= set(groups):
        blanks.append("IPFL")
    for tag in blanks:
        lines = _read(main)
        hits = [i for i, l in enumerate(lines) if not _is_comment(l) and l.split("/")[-1].split()[:1] == [tag]]
        if len(hits) != 1:
            raise ValueError(f"{main}: expected one '/ {tag}' line, found {len(hits)}")
        lines[hits[0]] = f"                / {tag}\n"
        _write(main, lines)
    return moved


def set_final_moisture_file(model, name="FinalRootZoneMoist.out"):
    """Have a v4.0, v4.01, v4.1, v4.11 or v5.0 root zone (as written by the converters)
    print its end-of-simulation soil moisture to Results/``name``; returns the path."""
    lines = _read(root_zone_main(model))
    hits = [i for i, l in enumerate(lines) if not _is_comment(l) and l.split("/")[-1].split()[:1] == ["FNSMFL"]]
    if len(hits) != 1:
        raise ValueError(f"expected one FNSMFL line, found {len(hits)}")
    lines[hits[0]] = f"    ..\\Results\\{name}   / FNSMFL\n"
    _write(root_zone_main(model), lines)
    return model.dir / "Results" / name


def root_zone_main(model):
    """The root zone main file the simulation main file names."""
    v50 = model.sim / "RootZone" / "v50" / "RootZone_MAIN.dat"
    return v50 if v50.exists() else model.sim / "RootZone" / "RootZone_MAIN.dat"


def read_final_moistures(path):
    """The tables of a final soil moisture file: [(title, [[values]])], one table per
    land use group in the order written, each data line split into numbers."""
    tables = []
    title = None
    for l in _read(path):
        s = l.strip()
        if s.startswith("C") or s.startswith("c"):
            words = s[1:].strip()
            if words.startswith("For "):
                title = words[4:]
                tables.append((title, []))
            continue
        if s:
            tables[-1][1].append([float(x) for x in s.split()])
    return tables


def set_budget_crops(model, nonponded=("TO", "AL"), ponded=tuple(PONDED_CODES), name="Crops"):
    """Have the v4.x (v4.0 to v4.12) non-ponded and ponded crop files print root zone
    and land and water use budgets of the crops ``nonponded`` and ``ponded`` to
    Results/RZBud_NP_<name>.hdf, LWU_NP_<name>.hdf, RZBud_P_<name>.hdf and
    LWU_P_<name>.hdf; returns those four paths."""
    out = []
    for relpath, codes, tag in (("NonPondedAg/NonPondedAg_MAIN.dat", nonponded, "NP"),
                                ("PondedAg/PondedAg_MAIN.dat", ponded, "P")):
        path = model.sim / "RootZone" / relpath
        lines = _read(path)
        data = [i for i, l in enumerate(lines) if l.strip() and not _is_comment(l)]
        k = next(j for j, i in enumerate(data) if lines[i].split("/")[-1].split()[:1] == ["NBCROP"])
        n = int(lines[data[k]].split()[0])
        rz, lwu = f"RZBud_{tag}_{name}.hdf", f"LWU_{tag}_{name}.hdf"
        new = [f"    {len(codes)}   / NBCROP\n"] + [f"    {c}   / BCCODE[{j + 1}]\n" for j, c in enumerate(codes)]
        new += [f"    ..\\Results\\{lwu}   / CLWUBUDFL\n", f"    ..\\Results\\{rz}   / CRZBUDFL\n"]
        first, last = data[k], data[k + n + 2]
        for i, tag_ in ((data[k + n + 1], "CLWUBUDFL"), (last, "CRZBUDFL")):
            if lines[i].split("/")[-1].split()[:1] != [tag_]:
                raise ValueError(f"{path}: expected {tag_}, found {lines[i]!r}")
        lines[first:last + 1] = new
        _write(path, lines)
        out += [model.dir / "Results" / rz, model.dir / "Results" / lwu]
    return out


def set_generic_moisture(model, rate):
    """Give every element of the v4.12 root zone a generic moisture inflow: a
    one-column file (RootZone/GenericMoist.dat, constant ``rate``, a moisture
    content per day) named by MSRCFL, and IMSRC 1 for every element. Write it
    before converting to another v4.x version, which keeps both."""
    path = model.sim / "RootZone" / "GenericMoist.dat"
    _write_data(path, ["    1   / NCOLGM", "    1.0   / FACTGM", "    1   / NSPGM", "    0   / NFQGM",
                       "        / DSSFL", f"    {END_OF_DATA}   {rate!r}"])
    main = model.sim / "RootZone" / "RootZone_MAIN.dat"
    lines = _read(main)
    hits = [i for i, l in enumerate(lines) if not _is_comment(l) and l.split("/")[-1].split()[:1] == ["MSRCFL"]]
    assert len(hits) == 1, hits
    lines[hits[0]] = "    RootZone\\GenericMoist.dat   / MSRCFL\n"
    _write(main, lines)
    set_soil_values(model, "IMSRC", 1)


# ----------------------------------------------------------------------
# optional v4.1x inputs the SampleModel leaves out: ag water supply
# requirements from a file, irrigation target soil moisture, minimum
# percolation, the KPonded column, the FIA flag of v4.13
# ----------------------------------------------------------------------
def write_ts_file(path, values, factor=None, ncol_tag="NCOL"):
    """A time series data file with one constant record of ``values`` (valid to
    END_OF_DATA); with ``factor`` a FACT line after the column count."""
    head = [f"    {len(values)}   / {ncol_tag}"] + ([f"    {factor!r}   / FACT"] if factor is not None else [])
    _write_data(path, head + ["    1   / NSP", "    0   / NFQ", "        / DSSFL",
                              f"    {END_OF_DATA}   " + "   ".join(repr(float(v)) for v in values)])


def _nonponded_tables(model):
    """(lines, [line index of each one-row (element ID 0) column pointer table]) of
    the non-ponded crop file (v4.12: ET, supply requirement, irrigation period,
    minimum soil moisture, return flow, re-use; v4.13 has the crop coefficient
    table after ET)."""
    path = model.sim / "RootZone" / "NonPondedAg" / "NonPondedAg_MAIN.dat"
    lines = _read(path)
    ncrop = int(_Data(path, 0).value())
    rows = [i for i, l in enumerate(lines) if not _is_comment(l) and "/" not in l
            and len(l.split()) == ncrop + 1 and l.split()[0] == "0"]
    return path, lines, rows


def set_ag_water_demand(model, values, columns):
    """Read the supply requirement of some non-ponded crops from a file
    (AGWDFL; written as RootZone/AgDemand.dat with the constant ``values``, a
    volume per day): ``columns`` {(element id, crop index from 1): column}; the
    other crops compute theirs. The supply requirement pointer table is
    written element by element."""
    write_ts_file(model.sim / "RootZone" / "AgDemand.dat", values, factor=1.0, ncol_tag="NDMAG")
    set_main_entry(model, "AGWDFL", r"RootZone\AgDemand.dat")
    path, lines, rows = _nonponded_tables(model)
    ncrop = len(lines[rows[0]].split()) - 1
    i = rows[2] if _read(model.sim / "RootZone" / "RootZone_MAIN.dat")[0].startswith("#4.13") else rows[1]
    assert lines[i].split()[1:] == ["0"] * ncrop, lines[i]
    n = len(model.elements()[0])
    lines[i] = "".join(f"    {e}   " + "   ".join(str(columns.get((e, c), 0)) for c in range(1, ncrop + 1)) + "\n"
                       for e in range(1, n + 1))
    _write(path, lines)


def set_nonponded_optional_file(model, tag, values, columns):
    """Give the non-ponded crop file the optional data set ``tag``: TRGSMFL
    (irrigation target soil moisture, a fraction of field capacity) or DPFL
    (minimum percolation, a fraction of infiltrated irrigation water), as a file
    RootZone/NonPondedAg/<tag>.dat with the constant ``values`` and one column
    pointer row for all elements, ``columns`` (one per crop)."""
    write_ts_file(model.sim / "RootZone" / "NonPondedAg" / f"{tag}.dat", values)
    path = model.sim / "RootZone" / "NonPondedAg" / "NonPondedAg_MAIN.dat"
    lines = _read(path)
    hits = [i for i, l in enumerate(lines) if not _is_comment(l) and l.split("/")[-1].split()[:1] == [tag]]
    assert len(hits) == 1, (tag, hits)
    lines[hits[0]:hits[0] + 1] = [f"    RootZone\\NonPondedAg\\{tag}.dat   / {tag}\n",
                                  "    0   " + "   ".join(str(c) for c in columns) + "\n"]
    _write(path, lines)


def remove_main_entry(model, tag):
    """Delete the line '/ TAG' of the root zone main file (the files of older
    versions do not have the ARSCLFL line)."""
    path = root_zone_main(model)
    lines = _read(path)
    hits = [i for i, l in enumerate(lines) if not _is_comment(l) and l.split("/")[-1].split()[:1] == [tag]]
    assert len(hits) == 1, (tag, hits)
    del lines[hits[0]]
    _write(path, lines)


def drop_v4x_kponded(model):
    """Delete the KPonded column (the last) of the element rows of a v4.1 or v4.11
    main file written by convert_to_v4x: the earlier form of the file, where the
    ponded crops use the soil's conductivity."""
    path = model.sim / "RootZone" / "RootZone_MAIN.dat"
    lines, rows = _main_element_rows(path)
    for i in rows.values():
        f = lines[i].split()
        assert len(f) == 14 and float(f[13]) == -1.0, f
        lines[i] = "   " + "   ".join(f[:13]) + "\n"
    _write(path, lines)


def remove_fia(model):
    """Delete the FIA lines (FIA 0) of the v4.13 ag files written by
    convert_to_v413: the earlier v4.13 form without initial abstraction data."""
    for rel in ("NonPondedAg/NonPondedAg_MAIN.dat", "PondedAg/PondedAg_MAIN.dat"):
        path = model.sim / "RootZone" / rel
        lines = _read(path)
        hits = [i for i, l in enumerate(lines) if not _is_comment(l) and l.split("/")[-1].split()[:1] == ["FIA"]]
        assert len(hits) == 1 and lines[hits[0]].split()[0] == "0", (rel, hits)
        del lines[hits[0]]
        _write(path, lines)
