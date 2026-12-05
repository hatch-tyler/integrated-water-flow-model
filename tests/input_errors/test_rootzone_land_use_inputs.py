"""Root zone input errors of the v4.1x land use files and main files that
test_rootzone_inputs.py, test_rootzone_version_inputs.py and
test_rootzone_v413_inputs.py leave out.

- Land use files of the SampleModel's v4.12 root zone (read by the v4.1
  classes Class_*LandUse_v41.f90, which v4.1, v4.11, v4.12 and v4.13 share):
  column pointer tables listed element by element (the SampleModel lists each
  in one row with element ID 0) with an element listed twice or one not in the
  model, curve numbers and initial conditions listed twice, out-of-range
  flags, initial conditions and column numbers, and the optional irrigation
  target soil moisture (TRGSMFL) and minimum percolation (DPFL) tables.
- Data columns that the time series files do not have (precipitation, ET and,
  in v4.13, crop/habitat coefficient columns; CheckTSDataPointers).
- Inconsistent time series values found when they are first read: re-use
  above return flow (ag and urban fractions, ponded depths), an irrigation
  target soil moisture below the irrigation trigger (minimum) soil moisture,
  and urban water demand at an element without urban area.
- Main file entries of v4.11, v4.12, v4.13 and v4.1 (RootZone_v41x_New):
  missing data files, no land use at all, unknown flags, elements and
  destinations, soil parameters out of range, ag water supply requirement
  columns without the file.

Each case writes the root zone in its version (the converters of
iwfm_harness.rootzone), breaks one entry and requires the run through the
library to stop with a fatal message naming the problem.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

NONPONDED = "NonPondedAg/NonPondedAg_MAIN.dat"
PONDED = "PondedAg/PondedAg_MAIN.dat"
URBAN = "Urban/Urban_MAIN.dat"
NATIVE = "NativeVeg/NativeVeg_MAIN.dat"
MAIN = "RootZone_MAIN.dat"

# The column pointer tables of the v4.12 land use files, in file order: each a
# row with element ID 0 in the SampleModel ("0 c1 c2 ...").
NONPONDED_TABLES = ("ET", "DEMAND", "IRIGPERIOD", "MINSOILM", "RETURN", "REUSE")       # 3 fields
PONDED_TABLES = ("ET", "DEMAND", "IRIGPERIOD", "PONDDEPTH", "DECOMP", "RETURN", "REUSE")  # 6 fields (DECOMP 2)
PONDED_6 = tuple(t for t in PONDED_TABLES if t != "DECOMP")
# element rows of the main files: v4.12 and v4.13 (16 fields), v4.1 and v4.11 (14)
V412_FIELDS = ["IE", "WP", "FC", "TN", "LAMBDA", "K", "KPONDED", "RHC", "CPRISE", "IRNE", "FRNE", "IMSRC",
               "DSTAG", "DSTURBIN", "DSTURBOUT", "DSTNVRV"]
V41_FIELDS = ["IE", "WP", "FC", "TN", "LAMBDA", "K", "RHC", "CPRISE", "IRNE", "FRNE", "IMSRC", "TYPDST", "DST",
              "KPONDED"]
N_ELEMENTS = 400


# ----------------------------------------------------------------------
# editing helpers (files under Simulation/RootZone)
# ----------------------------------------------------------------------
def _path(m, rel):
    return m.sim / "RootZone" / rel


def _data(lines):
    """[(index, fields)] of the data lines (inline comments removed)."""
    return [(i, l.split("/")[0].split()) for i, l in enumerate(lines) if l.strip() and not h._is_comment(l)]


def _all_rows(m, rel, nfields):
    """Indices of the rows with element ID 0 (values for all elements) with ``nfields`` fields."""
    return [i for i, f in _data(h._read(_path(m, rel))) if len(f) == nfields and f[0] == "0"
            and "/" not in h._read(_path(m, rel))[i]]


def set_all_row(rel, nfields, k, values):
    """Set the values of the ``k``-th all-elements row with ``nfields`` fields."""
    def edit(m):
        path = _path(m, rel)
        lines = h._read(path)
        i = _all_rows(m, rel, nfields)[k]
        lines[i] = "    0   " + "   ".join(str(v) for v in values) + "\n"
        h._write(path, lines)
    return edit


def per_element(rel, nfields, k, first=1, second=2):
    """List the ``k``-th all-elements row with ``nfields`` fields element by
    element (same values), with ``first`` and ``second`` as the IDs of the
    first two rows (1 and 2: the same table, listed by element)."""
    def edit(m):
        path = _path(m, rel)
        lines = h._read(path)
        i = _all_rows(m, rel, nfields)[k]
        vals = "   ".join(lines[i].split("/")[0].split()[1:])
        ids = [first, second] + list(range(3, N_ELEMENTS + 1))
        lines[i] = "".join(f"    {e}   {vals}\n" for e in ids)
        h._write(path, lines)
    return edit


def set_row(rel, nfields, key, values, which=0):
    """Set fields (by index) of the ``which``-th data row with ``nfields``
    fields and first field ``key``."""
    def edit(m):
        path = _path(m, rel)
        lines = h._read(path)
        hits = [i for i, f in _data(lines) if len(f) == nfields and f[0] == str(key) and "/" not in lines[i]]
        f = lines[hits[which]].split()
        for k, v in values.items():
            f[k] = str(v)
        lines[hits[which]] = "    " + "  ".join(f) + "\n"
        h._write(path, lines)
    return edit


def set_entry(rel, tag, value):
    """Set the entry labelled ``/ TAG`` (blank: ``value`` '')."""
    def edit(m):
        path = _path(m, rel)
        lines = h._read(path)
        hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and l.split("/")[-1].split()[:1] == [tag]]
        assert len(hits) == 1, (rel, tag, hits)
        lines[hits[0]] = f"    {value}   / {tag}\n"
        h._write(path, lines)
    return edit


def blank(rel, *tags):
    def edit(m):
        for t in tags:
            set_entry(rel, t, "")(m)
    return edit


def optional_table(tag, file_name, rows, values=(1.0,)):
    """Give the non-ponded crop file the optional data file ``tag`` (TRGSMFL or
    DPFL, written with one record of ``values``) and its column pointer
    ``rows`` after it."""
    def edit(m):
        write_ts_file(_path(m, f"NonPondedAg/{file_name}"), values)
        path = _path(m, NONPONDED)
        lines = h._read(path)
        hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and l.split("/")[-1].split()[:1] == [tag]]
        assert len(hits) == 1, tag
        lines[hits[0]:hits[0] + 1] = [f"    RootZone\\NonPondedAg\\{file_name}   / {tag}\n"] + [r + "\n" for r in rows]
        h._write(path, lines)
    return edit


def write_ts_file(path, values, factor=None):
    """A time series data file with one (constant) record of ``values``; with
    ``factor`` a FACT line after the column count."""
    head = [f"    {len(values)}   / NCOL"] + ([f"    {factor}   / FACT"] if factor is not None else [])
    rootzone._write_data(path, head + ["    1   / NSP", "    0   / NFQ", "        / DSSFL",
                                       "    09/30/2500_24:00   " + "   ".join(repr(float(v)) for v in values)])


def set_value(rel, column, value):
    """Set data column ``column`` (from 1) of the one record of a time series
    file under Simulation/RootZone."""
    def edit(m):
        path = _path(m, rel)
        lines = h._read(path)
        hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and "_24:00" in l]
        assert len(hits) == 1, (rel, hits)
        f = lines[hits[0]].split()
        f[column] = str(value)
        lines[hits[0]] = "    " + "   ".join(f) + "\n"
        h._write(path, lines)
    return edit


def both(*edits):
    def edit(m):
        for e in edits:
            e(m)
    return edit


def main_row(fields, elem=1, **values):
    return set_row(MAIN, len(fields), elem, {fields.index(k): v for k, v in values.items()})


# ----------------------------------------------------------------------
# cases: (version, edit, phrases of the fatal message)
# ----------------------------------------------------------------------
NP_DUP = {"ET": "Evapotranspration column pointers", "DEMAND": "Water supply requirement column pointers",
          "IRIGPERIOD": "Irrigation period column pointers", "MINSOILM": "Minimum soil moisture column pointers",
          "RETURN": "Return flow fraction column pointers", "REUSE": "Re-use flow fraction column pointers"}
P_DUP = {"ET": "Evapotranspiration column pointers", "DEMAND": "Water supply requirement column pointers",
         "IRIGPERIOD": "Irrigation period column pointers", "PONDDEPTH": "Ponding depth column pointers",
         "DECOMP": "Non-flooded rice decomposition water column pointers",
         "RETURN": "Return flow depth column pointers", "REUSE": "Re-use flow depth column pointers"}

CASES = {}
# column pointer tables listed by element, element 1 listed twice
for _k, _t in enumerate(NONPONDED_TABLES):
    CASES[("4.12", f"nonponded_{_t.lower()}_repeated")] = (
        per_element(NONPONDED, 3, _k, second=1),
        [f"{NP_DUP[_t]} for non-ponded crops at element 1 are defined more than once!"])
for _t in PONDED_TABLES:
    _n, _k = (2, 0) if _t == "DECOMP" else (6, PONDED_6.index(_t))
    CASES[("4.12", f"ponded_{_t.lower()}_repeated")] = (
        per_element(PONDED, _n, _k, second=1),
        [f"{P_DUP[_t]} for ponded crops at element 1 are defined more than once!"])

CASES.update({
    # --- non-ponded crops (Class_NonPondedAgLandUse_v41.f90) ---
    ("4.12", "nonponded_pointer_unknown_element"): (
        per_element(NONPONDED, 3, 0, second=9999),
        ["One or more elements listed for evapotranspiration column pointers for non-ponded crops are not in "
         "the model!"]),
    ("4.12", "nonponded_demand_flag"): (
        set_entry(NONPONDED, "FLDMD", 5),
        ["crop water demand and irrigation timing is not recognized!"]),
    ("4.12", "nonponded_curve_number_repeated"): (
        set_row(NONPONDED, 3, 2, {0: 1}, which=1),           # (which=0: crop 2's root depth row)
        ["Curve numbers for non-ponded crops at element 1 are defined more than once!"]),
    ("4.12", "nonponded_initial_repeated"): (
        set_row(NONPONDED, 4, 2, {0: 1}),
        ["Initial conditions for non-ponded crops at element 1 are defined more than once!"]),
    ("4.12", "nonponded_initial_above_porosity"): (
        set_row(NONPONDED, 4, 1, {2: 0.5}),
        ["Initial moisture content for crop TO at element 1 is greater than total porosity!"]),
    ("4.12", "nonponded_irrigation_period_column_0"): (
        set_all_row(NONPONDED, 3, 2, [0, 2]),
        ["Irrigation period column number for non-ponded crops", "cannot be less than 1!"]),
    ("4.12", "nonponded_minimum_moisture_column_too_large"): (
        set_all_row(NONPONDED, 3, 3, [1, 9]),
        ["Minimum soil moisture column number for a non-ponded crop is larger",
         "than the available columns in the Minimum Soil Moisture Data File!"]),
    ("4.12", "nonponded_minimum_moisture_column_0"): (
        set_all_row(NONPONDED, 3, 3, [0, 2]),
        ["Minimum soil moisture column number for non-ponded crops", "cannot be less than 1!"]),
    ("4.12", "nonponded_target_moisture_repeated"): (
        optional_table("TRGSMFL", "TargetMoist.dat", ["    1   1   1", "    1   1   1"]
                       + [f"    {e}   1   1" for e in range(3, N_ELEMENTS + 1)]),
        ["Irrigation target soil moisture column pointers for non-ponded crops at element 1 are defined more "
         "than once!"]),
    ("4.12", "nonponded_target_moisture_column_too_large"): (
        optional_table("TRGSMFL", "TargetMoist.dat", ["    0   1   2"]),
        ["Irrigation target soil moisture column number for a non-ponded crop is",
         "larger than the available columns in the target soil moisture file!"]),
    ("4.12", "nonponded_target_moisture_column_0"): (
        optional_table("TRGSMFL", "TargetMoist.dat", ["    0   0   1"]),
        ["Irrigation target soil moisture column number for non-ponded", "crops cannot be less than 1!"]),
    # target 0.5 of field capacity (0.20): 0.10, below the trigger 0.6 x 0.20 (wilting point 0)
    ("4.12", "nonponded_target_below_minimum_moisture"): (
        optional_table("TRGSMFL", "TargetMoist.dat", ["    0   1   1"], values=(0.5,)),
        ["Irrigation target soil moisture for TO is less than minimum", "soil moisture at element 1!"]),
    ("4.12", "nonponded_minimum_percolation_repeated"): (
        optional_table("DPFL", "MinPerc.dat", ["    1   1   1", "    1   1   1"]
                       + [f"    {e}   1   1" for e in range(3, N_ELEMENTS + 1)], values=(0.1,)),
        ["Minimum percolation column pointers for non-ponded crops at element 1 are defined more than once!"]),
    ("4.12", "nonponded_minimum_percolation_column_too_large"): (
        optional_table("DPFL", "MinPerc.dat", ["    0   1   2"], values=(0.1,)),
        ["Minimum percolation column number for a non-ponded crop is larger",
         "than the available columns in the minimum percolation file!"]),
    ("4.12", "nonponded_minimum_percolation_column_0"): (
        optional_table("DPFL", "MinPerc.dat", ["    0   0   1"], values=(0.1,)),
        ["Minimum percolation column number for non-ponded crops", "cannot be less than 1!"]),
    # the ag re-use fraction (column 1, 0.06) above the return flow fraction (column 1, 0.10)
    ("4.12", "ag_reuse_above_return_flow"): (
        set_value("ReuseFrac.dat", 1, 0.12),
        ["Agricultural re-use fraction for crop TO at element 1 is greater than return flow fraction!",
         "Re-use fraction = 0.120", "Return flow fraction = 0.100"]),
    # --- ponded crops (Class_PondedAgLandUse_v41.f90) ---
    ("4.12", "ponded_initial_precip_fraction"): (
        set_row(PONDED, 7, 1, {1: 1.9}),
        ["Some fractions of initial soil moisture due to precipitation is less",
         "than 0.0 or greater than 1.0 for ponded agricultural crops!"]),
    ("4.12", "ponded_initial_negative"): (
        set_row(PONDED, 7, 1, {2: -0.2}),
        ["Some or all initial root zone moisture contents are less than", "0.0 for ponded crops!"]),
    # re-use depths from a new column of 0.5 (October), return flow depths 0
    ("4.12", "ponded_reuse_above_return_flow"): (
        lambda m: set_all_row(PONDED, 6, PONDED_6.index("REUSE"), [rootzone.add_monthly_column(
            _path(m, "PondedAg/RiceOps.dat"), "NCOLFLW", {10: 0.5})] * 5)(m),
        ["at element 1 is greater than return flow depth!", "Re-use depth"]),
    # --- urban lands (Class_UrbanLandUse_v41.f90, RootZone_v41_ReadTSData) ---
    ("4.12", "urban_demand_fraction_mixed"): (
        set_row(URBAN, 10, 1, {5: -1.0}),
        ["FRACDM variable in urban main data file must be all specified",
         "as either -1.0 or greater than (or equal to) zero!"]),
    ("4.12", "urban_initial_precip_fraction"): (
        set_row(URBAN, 3, 1, {1: 1.9}),
        ["Some fractions of initial soil moisture due to precipitation is less",
         "than 0.0 or greater than 1.0 for urban areas!"]),
    ("4.12", "urban_initial_above_one"): (
        set_row(URBAN, 3, 1, {2: 1.2}),
        ["Some or all initial root zone moisture contents are less than",
         "0.0 or greater than 1.0 for urban areas!"]),
    # the urban re-use fraction (column 2, 0.0) above the return flow fraction (column 2, 0.15)
    ("4.12", "urban_reuse_above_return_flow"): (
        set_value("ReuseFrac.dat", 2, 0.2),
        ["Urban re-use fraction at element 1 is greater than return flow fraction!",
         "Re-use fraction = 0.200", "Return flow fraction = 0.150"]),
    # element 201 (all urban, FRACDM 1.0) grows tomatoes instead (its land use must not add up to zero)
    ("4.12", "urban_demand_without_area"): (
        both(lambda m: rootzone.set_land_use_fractions(m, "Urban/UrbanAreas.dat", {201: [0.0]}),
             lambda m: rootzone.set_land_use_fractions(m, "NonPondedAg/CropAreas.dat", {201: [1.0, 0.0]})),
        ["Urban water demand at element 201 is greater", "than zero when urban area is zero."]),
    # --- native and riparian vegetation (Class_NativeRiparianLandUse_v41.f90) ---
    ("4.12", "native_stream_node_unknown"): (
        set_row(NATIVE, 6, 1, {5: 999}),
        ["Stream node 999 listed to satisfy unmet riparian vegetation ET at element 1"]),
    ("4.12", "native_initial_above_one"): (
        set_row(NATIVE, 3, 1, {1: 1.2}),
        ["Some or all initial root zone moisture contents are less than",
         "0.0 or greater than 1.0 for native and riparian vegetation areas!"]),
    # element 400 (all native vegetation; the moisture of land uses without area is set to 0 first)
    ("4.12", "native_initial_above_porosity"): (
        set_row(NATIVE, 3, 400, {1: 0.5}),
        ["Initial moisture content for native/riparian vegetation at element 400 is greater than total porosity!"]),
    # --- data columns the time series files do not have (RootZone_v41.f90 CheckTSDataPointers) ---
    ("4.12", "precipitation_column"): (
        main_row(V412_FIELDS, IRNE=99),
        ["Precipitation data column for element 1 in the root zone component",
         "is greater than the available data columns in the Precipitation Data file!"]),
    ("4.12", "nonponded_et_column"): (
        set_all_row(NONPONDED, 3, 0, [99, 2]),
        ["Evapotranspiration data column for element 1 and non-ponded crop TO",
         "is greater than the available data columns in the Evapotranspiration Data file!"]),
    ("4.12", "ponded_et_column"): (
        set_all_row(PONDED, 6, 0, [3, 99, 3, 3, 3]),
        ["Evapotranspiration data column for element 1 and ponded crop",
         "is greater than the available data columns in the Evapotranspiration Data file!"]),
    ("4.12", "urban_et_column"): (
        set_row(URBAN, 10, 1, {6: 99}),
        ["Evapotranspiration data column for element 1 at urban lands",
         "is greater than the available data columns in the Evapotranspiration Data file!"]),
    ("4.12", "native_et_column"): (
        set_row(NATIVE, 6, 1, {4: 99}),
        ["Evapotranspiration data column for element 1 at native and riparian vegetation lands",
         "is greater than the available data columns in the Evapotranspiration Data file!"]),
})


def _main_cases(version, fields):
    """Main file entries of the v4.1x versions (RootZone_v41*_New)."""
    return {
        (version, "no_land_use"): (
            blank(MAIN, "AGNPFL", "PFL", "URBFL", "NVRVFL"),
            ["At least one type of land use and related data should", "be specified for the simulation of root "
             "zone processes!"]),
        (version, "no_return_flow_file"): (blank(MAIN, "RFFL"), ["Missing return flow fractions data file!"]),
        (version, "no_reuse_file"): (blank(MAIN, "RUFL"), ["Missing irrigation water re-use factors data file!"]),
        (version, "no_irrigation_period_file"): (blank(MAIN, "IPFL"), ["Missing irrigation period data file!"]),
        (version, "ag_demand_columns_without_file"): (     # v4.13: after the crop coefficient pointers
            set_all_row(NONPONDED, 3, 2 if version == "4.13" else 1, [1, 0]),
            ["Data columns from agricultural water supply requirement file is referenced but this file is not "
             "specified!"]),
        (version, "ponded_conductivity"): (
            main_row(fields, KPONDED=-2.0),
            ["Root zone hydraulic conductivity for ponded crops at element 1 is less than zero!"]),
    }


V41X_MAIN = {
    "gw_uptake_flag": (lambda f: (lambda m: h.set_tagged_value(_path(m, MAIN), "GWUPTK", 5)),
                       ["Flag to simulate root water uptake from groundwater is not recognized!"]),
    "soil_unknown_element": (lambda f: main_row(f, IE=9999),
                             ["Element 9999 listed for root zone parameter definitions is not in the model!"]),
    "soil_element_repeated": (lambda f: main_row(f, elem=2, IE=1),
                              ["Element 1 is listed more than once for root zone parameter definitions!"]),
    "conductivity": (lambda f: main_row(f, K=-2.6),
                     ["Root zone hydraulic conductivity at element 1 is less than zero!"]),
    "conductivity_method": (lambda f: main_row(f, RHC=7),
                            ["Method to compute unsaturated hydraulic conductivity at element 1 is not recognized!"]),
    "wilting_point": (lambda f: main_row(f, WP=0.30),
                      ["At element 1 wilting point is greater than or equal to field capacity!"]),
    "field_capacity": (lambda f: main_row(f, FC=0.50), ["At element 1 field capacity is greater than total porosity!"]),
}

for _v, _f in (("4.12", V412_FIELDS), ("4.13", V412_FIELDS), ("4.11", V41_FIELDS), ("4.1", V41_FIELDS)):
    CASES.update(_main_cases(_v, _f))
for _v, _f in (("4.13", V412_FIELDS), ("4.11", V41_FIELDS)):
    CASES.update({(_v, k): (e(_f), p) for k, (e, p) in V41X_MAIN.items()})

CASES.update({
    ("4.12", "no_destination_file"): (
        blank(MAIN, "DESTFL"), ["Surface flow destinations data file is missing for the Root Zone component!"]),
    ("4.13", "no_destination_file"): (
        blank(MAIN, "DESTFL"), ["Surface flow destinations data file is missing for the Root Zone component!"]),
    ("4.11", "destination_stream_node"): (
        main_row(V41_FIELDS, DST=999),
        ["Surface flow from element 1 flows into a stream node (999) that is not in the model"]),
    ("4.11", "destination_lake"): (
        main_row(V41_FIELDS, TYPDST=3, DST=9),
        ["Surface flow from element 1 flows into a lake (9) that is not in the model!"]),
    # v4.13: the crop/habitat coefficient file and its columns
    ("4.13", "no_crop_coefficient_file"): (
        lambda m: _blank_main_entry_12(m),
        ["A crop/habitat coefficient file needs to be defined in the Main Control Input File for Root Zone "
         "Component v4.13!"]),
    ("4.13", "nonponded_crop_coefficient_column"): (
        set_all_row(NONPONDED, 3, 1, [1, 5]),
        ["Crop coefficient data column(s) referenced by non-ponded crop data file for",
         "element 1 is greater than the columns in the", "Crop/Habitat Coeffcient Data File!"]),
    ("4.13", "nonponded_crop_coefficient_repeated"): (
        per_element(NONPONDED, 3, 1, second=1),
        ["Crop coefficient column pointers for non-ponded crops at element 1 are defined more than once!"]),
    # v4.13 ponded tables with element ID 0: ETo, crop coefficients, supply requirement, irrigation period,
    # ponding depth, application water, return flow, re-use
    ("4.13", "ponded_crop_coefficient_repeated"): (
        per_element(PONDED, 6, 1, second=1),
        ["Crop coefficient column pointers for ponded crops at element 1 are defined more than once!"]),
    ("4.13", "ponded_application_water_repeated"): (
        per_element(PONDED, 6, 5, second=1),
        ["Application water (for any reason) column pointers for ponded crops at element 1 are defined more "
         "than once!"]),
    ("4.13", "ponded_crop_coefficient_column"): (
        set_all_row(PONDED, 6, 1, [1, 1, 5, 1, 1]),
        ["Crop coefficient data column(s) referenced by ponded crop data file for",
         "element 1 is greater than the columns in the"]),
    # urban row: IE PERV CNURB ICPOPUL ICWTRUSE FRACDM ICETURB ICCFFURB ICRTFURB ICRUFURB ICURBSPEC
    ("4.13", "urban_crop_coefficient_column"): (
        set_row(URBAN, 11, 1, {7: 5}),
        ["Crop coefficient data column(s) referenced by urban data file for",
         "element 1 is greater than the columns in the"]),
    # native row: IE CNNV CNRV ICETNV ICETRV ICCFFNV ICCFFRV ISTRMRV
    ("4.13", "native_crop_coefficient_column"): (
        set_row(NATIVE, 8, 1, {6: 5}),
        ["Crop coefficient data column(s) referenced by native&riparain vegetation data file for",
         "element 1 is greater than the columns in the"]),
})


def _blank_main_entry_12(m):
    """Empty entry 12 of the simulation main file (the crop/habitat coefficient file)."""
    lines = h._read(m.main)
    hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and "/12:" in l.replace(" ", "")]
    assert len(hits) == 1, hits
    lines[hits[0]] = "                                  / 12: crop/habitat coefficient file\n"
    h._write(m.main, lines)


def _convert(m, version):
    if version == "4.13":
        rootzone.convert_to_v413(m)
    elif version in ("4.1", "4.11"):
        rootzone.convert_to_v4x(m, version)


@pytest.mark.parametrize("version,case", sorted(CASES), ids=[f"{v}-{c}" for v, c in sorted(CASES)])
def test_rootzone_land_use_input(inputs, version, case):
    """Repeated, unknown or out-of-range entries of the land use files,
    column numbers beyond the data files, inconsistent time series values and
    missing or wrong main file entries each stop the run with their message."""
    edit, phrases = CASES[(version, case)]
    m = inputs.model(f"rzlu{version}_{case}")
    _convert(m, version)
    edit(m)
    text = inputs.library_fatal(m, phrases[0])
    for p in phrases[1:]:
        assert " ".join(p.split()) in text, f"fatal message does not contain {p!r}:\n{text}"
