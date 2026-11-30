"""Rewrite the SampleModel's root zone (v4.12) in other root zone versions.

v4.13 replaces crop ET (ETc) with reference ET (ETo) times a crop/habitat
coefficient, lets runoff use an initial abstraction other than 0.2, and has
any number of rice, refuge, native and riparian categories.
``convert_to_v413`` writes the v4.12 inputs in v4.13 form with every
coefficient 1.0 (the old ETc columns become the ETo columns), the default
initial abstraction, and the five fixed v4.12 ponded crops, so the converted
model describes the same system and must reproduce the v4.12 results.

The readers here follow the order in which IWFM reads each file
(Class_*LandUse_v41.f90). A table of element values is a single row when its
first field is 0 (values for all elements), otherwise one row per element.
"""
from . import _is_comment, _read, _write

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


def _nonponded_v413(path, ne, kc_column=1, ia=None, root_scale=None, element_ids=None):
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
    if ia is None:
        out.append("    0  / FIA")                                # default initial abstraction (0.2)
    else:
        out += ["    1  / FIA", "    0  " + "  ".join([repr(ia)] * ncrop)]
    out += d.table()                                              # ETc -> ETo columns
    out += _all_elements(ncrop, kc_column)                        # crop coefficient columns
    out += d.rest()
    if root_scale is not None:                                    # root depth scaling factors
        out += [f"    {e}  " + "  ".join([repr(root_scale)] * ncrop) for e in element_ids]
    return out


def _ponded_v413(path, ne):
    d = _Data(path, ne)
    out = ["    3  / NRICE", "    2  / NREFUGE"] + [f"    {c}" for c in PONDED_CODES]
    out.append(d.scalar())                                        # LUFLP
    nb = int(d.value())
    out.append(f"    {nb}  / NBCROP")
    out += [d.scalar() for _ in range(nb)]
    out += [d.scalar(), d.scalar(), d.scalar()]                   # CLWUBUDFL, CRZBUDFL, FACT
    out += [d.scalar() for _ in PONDED_CODES]                     # root depths
    out += d.table()                                              # curve numbers
    out.append("    0  / FIA")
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
    return out


def _urban_v413(path, ne):
    d = _Data(path, ne)
    out = [d.scalar() for _ in range(6)]                          # LUFLU, FACT, ROOTURB, POPULFL, WTRUSEFL, URBSPECFL
    # IE PERV CNURB ICPOPUL ICWTRUSE FRACDM ICETURB | ICCFFURB | ICRTFURB ICRUFURB ICURBSPEC
    out += _insert_columns(d.table(), 7, [1])
    out += d.rest()
    return out


def _native_v413(path, ne):
    d = _Data(path, ne)
    out = ["    1  / NNTV", "    1  / NRPN", "    NV", "    RV"]
    out += [d.scalar() for _ in range(4)]                         # LUFLNVRV, FACT, ROOTNV, ROOTRV
    # IE CNNV CNRV ICETNV ICETRV | ICCFFNV ICCFFRV | ISTRMRV
    out += _insert_columns(d.table(), 5, [1, 1])
    out += d.rest()
    return out


def convert_to_v413(model, crop_coeffs=(1.0,), nonponded_kc_column=1, nonponded_ia=None,
                    nonponded_root_scale=None):
    """Rewrite ``model``'s root zone in v4.13 form (see the module docstring).

    crop_coeffs: the (constant) columns of the crop/habitat coefficient file; ponded,
    urban and native lands use column 1. Non-ponded crops use column
    ``nonponded_kc_column``, initial abstraction ``nonponded_ia`` (default 0.2) and
    root depths scaled by ``nonponded_root_scale`` at every element (default none).
    """
    element_ids = model.elements()[0]
    n_elements = len(element_ids)
    rz = model.sim / "RootZone"
    main = _read(rz / "RootZone_MAIN.dat")
    assert main[0].startswith("#4.12"), main[0]
    main[0] = "#4.13\n"
    _write(rz / "RootZone_MAIN.dat", main)
    nonponded = lambda path, ne: _nonponded_v413(path, ne, nonponded_kc_column, nonponded_ia,  # noqa: E731
                                                 nonponded_root_scale, element_ids)
    for rel, conv in (("NonPondedAg/NonPondedAg_MAIN.dat", nonponded),
                      ("PondedAg/PondedAg_MAIN.dat", _ponded_v413),
                      ("Urban/Urban_MAIN.dat", _urban_v413),
                      ("NativeVeg/NativeVeg_MAIN.dat", _native_v413)):
        _write_data(rz / rel, conv(rz / rel, n_elements))
    # one crop/habitat coefficient column, 1.0 at all times
    _write_data(model.sim / "CropCoeff.dat",
                [f"    {len(crop_coeffs)}   / NCFF", "    1   / NSPCFF", "    0   / NFQCFF", "        / DSSFL",
                 "    12/31/2500_24:00   " + "   ".join(repr(float(c)) for c in crop_coeffs)])
    lines = _read(model.main)
    hits = [i for i, l in enumerate(lines) if not _is_comment(l) and "/12:" in l.replace(" ", "")]
    assert len(hits) == 1, hits
    i = hits[0]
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
