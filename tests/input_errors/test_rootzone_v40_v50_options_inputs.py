"""More root zone input errors of v4.0, v4.01 and v5.0: the checks of
optional inputs (column pointer tables listed by element, the agricultural
water supply requirement file, irrigation target soil moisture, minimum
percolation, KPonded), of the time series data the root zone reads (column
numbers past the precipitation and ET files' columns, re-use above return
flow, urban demand without urban area, irrigation period flags, root depth
fractions) and v4.01's own copies of v4.0's checks
(test_rootzone_version_inputs.py breaks v4.0, v4.1 and v5.0 inputs).

Each case writes the SampleModel's root zone in the version
(iwfm_harness.rootzone.convert_to_v4x / convert_to_v50), breaks one entry
(iwfm_harness.rootzone_inputs) and requires the run through the library to
stop with a fatal message naming the problem.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone
from iwfm_harness import rootzone_inputs as ri
from test_rootzone_version_inputs import rows, v4_cases, v50_main_elem

N_ELEMENTS = 400


def _rz(m, *parts):
    p = m.sim / "RootZone"
    for x in parts:
        p = p / x
    return p


def _duplicated(columns):
    """Every element listed, element 2's row given for element 1 again."""
    return [(1 if e == 2 else e, columns) for e in range(1, N_ELEMENTS + 1)]


def np_dup(table, columns=(1, 2)):
    return lambda m: ri.set_nonponded_table(m, table, columns, element_rows=_duplicated(columns))


def p_dup(table, columns=(1, 1, 1, 1, 1)):
    return lambda m: ri.set_ponded_table(m, table, columns, element_rows=_duplicated(columns))


def _set_file_value(path, column, value, first_record_only=True):
    """Set data column ``column`` (from 1) of the time series records of ``path``."""
    lines = h._read(path)
    for i, l in enumerate(lines):
        f = l.split()
        if h._is_comment(l) or not f or "_24:00" not in f[0]:
            continue
        f[column] = str(value)
        lines[i] = "    " + "   ".join(f) + "\n"
        if first_record_only:
            break
    h._write(path, lines)


def target(value, columns=(1, 1), dup=False):
    def edit(m):
        ri.write_constant_file(_rz(m, "NonPondedAg", "Target.dat"), [value], "NCOLTSM", None)
        ri.set_nonponded_file_table(m, "TRGSMFL", "RootZone\\NonPondedAg\\Target.dat", list(columns))
        if dup:
            path = _rz(m, "NonPondedAg", "NonPondedAg_MAIN.dat")
            lines = h._read(path)
            i = next(k for k, l in enumerate(lines) if l.split()[:1] == ["0"] and "/" not in l
                     and k > next(j for j, x in enumerate(lines) if "/ TRGSMFL" in x))
            lines[i:i + 1] = [f"    {e}   1   1\n" for e, _ in _duplicated(None)]
            h._write(path, lines)
    return edit


def min_perc(columns):
    def edit(m):
        ri.write_constant_file(_rz(m, "NonPondedAg", "MinPerc.dat"), [0.1], "NCOLDPF", None)
        ri.set_nonponded_file_table(m, "DPFL", "RootZone\\NonPondedAg\\MinPerc.dat", list(columns))
    return edit


def ag_demand_file(m):
    ri.write_monthly_file(_rz(m, "AgDemand.dat"), [1000.0], "NDMAG", "FACTDMAG")
    ri.set_entry(_rz(m, "RootZone_MAIN.dat"), "AGWDFL", "RootZone\\AgDemand.dat")


def both(*edits):
    def edit(m):
        for e in edits:
            e(m)
    return edit


def no_land_use(main):
    def edit(m):
        for tag in main[1]:
            ri.set_entry(_rz(m, *main[0]), tag, "")
    return edit


V40_OPTIONS = {
    # column pointer tables listed by element, element 1 twice
    "np_et_repeated": (np_dup("ET"), "Evapotranspration column pointers for non-ponded crops at element 1 are "
                                     "defined more than once!"),
    "np_demand_repeated": (np_dup("DEMAND", (0, 0)), "Water supply requirement column pointers for non-ponded crops "
                                                     "at element 1 are defined more than once!"),
    "np_irigperiod_repeated": (np_dup("IRIGPERIOD"), "Irrigation period column pointers for non-ponded crops at "
                                                     "element 1 are defined more than once!"),
    "np_minsm_repeated": (np_dup("MINSM"), "Minimum soil moisture column pointers for non-ponded crops at element 1 "
                                           "are defined more than once!"),
    "np_return_repeated": (np_dup("RETURN", (1, 1)), "Return flow fraction column pointers for non-ponded crops at "
                                                     "element 1 are defined more than once!"),
    "np_reuse_repeated": (np_dup("REUSE", (1, 1)), "Re-use flow fraction column pointers for non-ponded crops at "
                                                   "element 1 are defined more than once!"),
    "np_target_repeated": (target(1.0, dup=True), "Irrigation target soil moisture column pointers for non-ponded "
                                                  "crops at element 1 are defined more than once!"),
    "p_et_repeated": (p_dup("ET", (3,) * 5), "Evapotranspiration column pointers for ponded crops at element 1 are "
                                             "defined more than once!"),
    "p_demand_repeated": (p_dup("DEMAND", (0,) * 5), "Water supply requirement column pointers for ponded crops at "
                                                     "element 1 are defined more than once!"),
    "p_irigperiod_repeated": (p_dup("IRIGPERIOD", (4,) * 5), "Irrigation period column pointers for ponded crops at "
                                                             "element 1 are defined more than once!"),
    "p_ponddepth_repeated": (p_dup("PONDDEPTH"), "Ponding depth column pointers for ponded crops at element 1 are "
                                                 "defined more than once!"),
    "p_decomp_repeated": (p_dup("DECOMP", (1,)), "Non-flooded rice decomposition water column pointers for ponded "
                                                 "crops at element 1 are defined more than once!"),
    "p_return_repeated": (p_dup("RETURN"), "Return flow depth column pointers for ponded crops at element 1 are "
                                           "defined more than once!"),
    "p_reuse_repeated": (p_dup("REUSE"), "Re-use flow depth column pointers for ponded crops at element 1 are "
                                         "defined more than once!"),
    # optional files and their column numbers
    "irigperiod_column_0": (lambda m: ri.set_nonponded_table(m, "IRIGPERIOD", [0, 2]),
                            "Irrigation period column number for non-ponded crops cannot be less than 1!"),
    "min_perc_column_too_large": (min_perc([1, 2]), "Minimum percolation column number for a non-ponded crop is "
                                                    "larger than the available columns in the minimum percolation "
                                                    "file!"),
    "min_perc_column_0": (min_perc([0, 1]), "Minimum percolation column number for non-ponded crops cannot be less "
                                            "than 1!"),
    "target_below_minimum": (target(0.4), "Irrigation target soil moisture for TO is less than minimum soil moisture "
                                          "at element 1!"),
    "demand_flag": (lambda m: h.set_tagged_value(_rz(m, "NonPondedAg", "NonPondedAg_MAIN.dat"), "FLDMD", 5),
                    "Flag for soil moisture to be used in the computation of non-ponded crop water demand and "
                    "irrigation timing is not recognized!"),
    "demand_without_file": (lambda m: ri.set_nonponded_table(m, "DEMAND", [1, 0]),
                            "Data columns from agricultural water supply requirement file is referenced but this file "
                            "is not specified"),
    "demand_column_too_large": (both(ag_demand_file, lambda m: ri.set_nonponded_table(m, "DEMAND", [2, 0])),
                                "There are not enough data columns in agricultural demand data file"),
    "np_initial_precip_fraction": (rows("NonPondedAg/NonPondedAg_MAIN.dat", 4, 1, {1: 1.5}),
                                   "Some fractions of initial soil moisture due to precipitation is less than 0.0 or "
                                   "greater than 1.0 for non-ponded agricultural crops!"),
    "np_initial_negative": (rows("NonPondedAg/NonPondedAg_MAIN.dat", 4, 1, {2: -0.1}),
                            "Some or all initial root zone moisture contents are less than 0.0 or greater than 1.0 "
                            "for non-ponded agricultural crops!"),
    "p_initial_precip_fraction": (rows("PondedAg/PondedAg_MAIN.dat", 7, 1, {1: 1.5}),
                                  "Some fractions of initial soil moisture due to precipitation is less than 0.0 or "
                                  "greater than 1.0 for ponded agricultural crops!"),
    "p_initial_negative": (rows("PondedAg/PondedAg_MAIN.dat", 7, 1, {2: -0.1}),
                           "Some or all initial root zone moisture contents are less than 0.0 for ponded crops!"),
    "kponded_negative": (lambda m: ri.set_v40_fields(m, {1: {"KPONDED": -2.0}}),
                         "Root zone hydraulic conductivity for ponded crops at element 1 is less than zero!"),
    "no_land_use": (no_land_use((("RootZone_MAIN.dat",), ("AGNPFL", "PFL", "URBFL", "NVRVFL"))),
                    "At least one type of land use and related data should be specified"),
    # time series data
    "precip_column": (lambda m: ri.set_v40_fields(m, {1: {"IRNE": 9}}),
                      "Precipitation data column for element 1 in the root zone component is greater than the "
                      "available data columns in the Precipitation Data file!"),
    "np_et_column": (lambda m: ri.set_nonponded_table(m, "ET", [99, 2]),
                     "Evapotranspiration data column for element 1 and non-ponded crop TO is greater than the "
                     "available data columns"),
    "p_et_column": (lambda m: ri.set_ponded_table(m, "ET", [99, 3, 3, 3, 3]),
                    "Evapotranspiration data column for element 1 and ponded crop RICE_FL"),
    "urban_et_column": (rows("Urban/Urban_MAIN.dat", 10, 1, {6: 99}),
                        "Evapotranspiration data column for element 1 at urban lands"),
    "native_et_column": (rows("NativeVeg/NativeVeg_MAIN.dat", 5, 1, {3: 99}),
                         "Evapotranspiration data column for element 1 at native vegetation lands"),
    "riparian_et_column": (rows("NativeVeg/NativeVeg_MAIN.dat", 5, 1, {4: 99}),
                           "Evapotranspiration data column for element 1 at riparian vegetation lands"),
    "np_return_column": (lambda m: ri.set_nonponded_table(m, "RETURN", [9, 1]),
                         "There are not enough data columns in return flow fractions data file"),
    "ag_reuse_above_return": (lambda m: _set_file_value(_rz(m, "ReuseFrac.dat"), 1, 0.5),
                              "Agricultural re-use fraction for crop TO at element 1 is greater than return flow "
                              "fraction!"),
    "urban_reuse_above_return": (lambda m: _set_file_value(_rz(m, "ReuseFrac.dat"), 2, 0.5),
                                 "Urban re-use fraction at element 1 is greater than return flow fraction!"),
    "urban_demand_without_area": (rows("Urban/Urban_MAIN.dat", 10, 1, {5: 0.5}),
                                  "Urban water demand at element 1 is greater than zero when urban area is zero."),
    "p_reuse_above_return": (both(lambda m: _set_file_value(_rz(m, "PondedAg", "RiceOps.dat"), 2, 1.0),
                                  lambda m: ri.set_ponded_table(m, "REUSE", [2, 2, 2, 2, 2])),
                             "Re-use depth for RICE_FL at element 1 is greater than return flow depth!"),
    "root_depth_fraction_negative": (lambda m: _set_file_value(_rz(m, "NonPondedAg", "RootDepthFrac.dat"), 1, -0.5),
                                     "Root depth fractions cannot be less than zero!"),
    "root_depth_fraction_above_one": (lambda m: _set_file_value(_rz(m, "NonPondedAg", "RootDepthFrac.dat"), 1, 1.5),
                                      "Root depth fractions cannot be greater than one!"),
}


def _v50_ag_rows(nfields, key, values, which=None):
    return rows("v50/Ag_MAIN.dat", nfields, key, values, which)


def _v50_dup_pointer(after_tag):
    """List the v5.0 ag pointer table on the data line after the entry
    ``after_tag`` by subregion, subregion 1 twice."""
    def edit(m):
        path = ri.v50_file(m, "Ag_MAIN.dat")
        lines = h._read(path)
        data = [i for i, l in enumerate(lines) if l.strip() and not h._is_comment(l)]
        k = next(j for j, i in enumerate(data) if lines[i].split("/")[-1].split()[:1] == [after_tag])
        i = data[k + 1]
        assert lines[i].split()[0] == "0", lines[i]
        cols = lines[i].split()[1:]
        lines[i:i + 1] = ["    1  " + "  ".join(cols) + "\n", "    1  " + "  ".join(cols) + "\n"]
        h._write(path, lines)
    return edit


def _v50_target(value, dup=False):
    def edit(m):
        ri.write_constant_file(ri.v50_file(m, "Target.dat"), [value], "NCOLTSM", None)
        rws = ["1  1  1  1", "1  1  1  1"] if dup else ["0  1  1  1"]
        ri.set_v50_ag_file_table(m, "TRGSMFL", "RootZone\\v50\\Target.dat", rws)
    return edit


def _v50_ag_entry(tag, value):
    return lambda m: ri.set_entry(ri.v50_file(m, "Ag_MAIN.dat"), tag, value)


V50_OPTIONS = {
    "ag_et_repeated": (lambda m: _replace_line(m, "v50/Ag_MAIN.dat", "0  1  2  3", ["1  1  2  3", "1  1  2  3"]),
                       "Evapotranspration column pointers for agricultural crops at "
                                                   "subregion 1 are defined more than once!"),
    "ag_irigperiod_repeated": (_v50_dup_pointer("IPFL"), "Irrigation period column pointers for agricultural crops "
                                                         "at subregion 1 are defined more than once!"),
    "ag_minsm_repeated": (_v50_dup_pointer("MINSMFL"), "Minimum soil moisture column pointers for agricultural "
                                                       "crops at subregion 1 are defined more than once!"),
    "ag_target_repeated": (_v50_target(1.0, dup=True), "Irrigation target soil moisture pointers for agricultural "
                                                       "crops at subregion 1 are defined more than once!"),
    "ag_target_below_minimum": (_v50_target(0.4), "Irrigation target soil moisture for agricultural crop1 is less "
                                                  "than minimum soil moisture at subregion 1!"),
    "ag_supply_repeated": (lambda m: ri.set_v50_ag_supply_table(m, ["1  0  1  1", "1  0  1  1"]),
                           "Water supply requirements, return flow and re-use fractions for agricultural crops at "
                           "subregion 1 are defined more than once!"),
    "ag_demand_flag": (_v50_ag_entry("FLDMD", 5), "Flag for soil moisture to be used in the computation of "
                                                  "agricultural crop water demand and irrigation timing is not "
                                                  "recognized!"),
    "ag_initial_precip_fraction": (_v50_ag_rows(3, 1, {1: 1.5}), "Some fractions of initial soil moisture due to "
                                                                 "precipitation is less than 0.0 or greater than 1.0 "
                                                                 "for agricultural areas!"),
    "ag_initial_negative": (_v50_ag_rows(3, 1, {2: -0.1}), "Some or all initial root zone moisture contents are less "
                                                           "than 0.0 or greater than 1.0 for agricultrural areas!"),
    "urban_initial_precip_fraction": (rows("v50/Urban_MAIN.dat", 3, 0, {1: 1.5}),
                                      "Some fractions of initial soil moisture due to precipitation is less than 0.0 "
                                      "or greater than 1.0 for urban areas!"),
    "urban_initial_negative": (rows("v50/Urban_MAIN.dat", 3, 0, {2: -0.1}),
                               "Some or all initial root zone moisture contents are less than 0.0 or greater than "
                               "1.0 for urban areas!"),
    "native_et_repeated": (lambda m: _replace_line(m, "v50/NVRV_MAIN.dat", "0  5  5", ["1  5  5", "1  5  5"]),
                           "evapotranspiration column pointers for native and riparian vegetation at subregion 1 "
                           "are defined more than once!"),
    "native_initial_negative": (lambda m: _replace_line(m, "v50/NVRV_MAIN.dat", "0  0.25  0.25", ["0  -0.1  0.25"]),
                                "Some or all initial root zone moisture contents are less than 0.0 or greater than "
                                "1.0 for native and riparian vegetation areas!"),
    "native_initial_repeated": (lambda m: _replace_line(m, "v50/NVRV_MAIN.dat", "0  0.25  0.25",
                                                        ["1  0.25  0.25", "1  0.25  0.25"]),
                                "initial conditions for native and riparian vegetation at subregion 1 are defined "
                                "more than once!"),
    "no_land_use": (no_land_use((("v50", "RootZone_MAIN.dat"), ("AGFL", "URBFL", "NVRVFL"))),
                    "At least one type of land use and related data should be specified"),
    "precip_column": (v50_main_elem(IRNE=9), "Precipitation data column for element 1 in the root zone component "
                                             "is greater than the available data columns in the Precipitation Data "
                                             "file!"),
    "ag_et_column": (lambda m: _replace_line(m, "v50/Ag_MAIN.dat", "0  1  2  3", ["0  1  2  99"]),
                     "Evapotranspiration data column for agriculrtural crop 3 at subregion 1"),
    "urban_et_column": (rows("v50/Urban_MAIN.dat", 7, 1, {4: 99}),
                        "Evapotranspiration data column for subregion 1 at urban lands"),
    "native_et_column": (lambda m: _replace_line(m, "v50/NVRV_MAIN.dat", "0  5  5", ["0  99  5"]),
                         "Evapotranspiration data column for subregion 1 at native vegetation"),
    "riparian_et_column": (lambda m: _replace_line(m, "v50/NVRV_MAIN.dat", "0  5  5", ["0  5  99"]),
                           "Evapotranspiration data column for subregion 1 at riparian vegetation"),
    "ag_reuse_above_return": (lambda m: _set_file_value(_rz(m, "ReuseFrac.dat"), 1, 0.5),
                              "Agricultural re-use fraction for subregion 1 is greater than return flow fraction!"),
    "urban_reuse_above_return": (lambda m: _set_file_value(_rz(m, "ReuseFrac.dat"), 2, 0.5),
                                 "Urban re-use fraction at subregion 1 is greater than return flow fraction!"),
    "irrigation_period_flag": (lambda m: _set_file_value(_rz(m, "IrigPeriod.dat"), 1, 7, first_record_only=False),
                               "One or more irrigation period flags are not recognized!"),
    # only the urban file can send surface flow to another subregion in v5.0
    "subregion_destination": (lambda m: ri.set_v50_destinations(m, {1: (4, 2)}),
                              "Surface flow from element 1 cannot go to a subregion (destination type 4) in root "
                              "zone version 5.0; only urban surface flow can, in the urban data file!"),
}


def _replace_line(m, relpath, old, new):
    """Replace the data line whose fields are ``old`` (one only) by ``new`` lines."""
    path = m.sim / "RootZone" / relpath
    lines = h._read(path)
    hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and l.split() == old.split()]
    assert len(hits) == 1, (relpath, old, len(hits))
    lines[hits[0]:hits[0] + 1] = [f"    {x}\n" for x in new]
    h._write(path, lines)


CASES = {}
CASES.update({("4.0", k): c for k, c in V40_OPTIONS.items()})
CASES.update({("4.01", k): c for k, c in v4_cases("4.0").items()})        # v4.01's own copy of v4.0's checks
CASES.update({("4.01", k): V40_OPTIONS[k] for k in ("kponded_negative", "no_land_use", "demand_without_file")})
CASES.update({("5.0", k): c for k, c in V50_OPTIONS.items()})


@pytest.mark.parametrize("version,case", sorted(CASES), ids=[f"{v}-{c}" for v, c in sorted(CASES)])
def test_rootzone_option_input(inputs, version, case):
    """Each broken entry stops the run with its message."""
    edit, phrase = CASES[(version, case)]
    m = inputs.model(f"rzo{version}_{case}")
    if version == "5.0":
        rootzone.convert_to_v50(m)
    else:
        rootzone.convert_to_v4x(m, version)
    edit(m)
    inputs.library_fatal(m, phrase)
