"""Root zone input errors in the versions other than the SampleModel's v4.12:
v4.0 (RootZone_v40.f90 and the Class_*LandUse_v40.f90 land use classes), v4.1
(RootZone_v41.f90, whose land use classes v4.12 shares: test_rootzone_inputs.py)
and v5.0 (RootZone_v50.f90, Class_*LandUse_v50.f90).

Each case writes the SampleModel's root zone in the version
(iwfm_harness.rootzone.convert_to_v4x / convert_to_v50), breaks one entry and
requires the run through the library to stop with a fatal message naming the
problem.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

# element row fields of the v4.0 and v4.1 main files written by convert_to_v4x.
# (Surface flow to another element or a subregion is refused as an unknown
# destination type before the checks of those destinations, which can't be
# reached.)
V4_FIELDS = {"4.0": ["IE", "WP", "FC", "TN", "LAMBDA", "K", "RHC", "IRNE", "FRNE", "IMSRC", "TYPDST", "DST", "KPONDED"],
             "4.1": ["IE", "WP", "FC", "TN", "LAMBDA", "K", "RHC", "CPRISE", "IRNE", "FRNE", "IMSRC", "TYPDST", "DST",
                     "KPONDED"]}
# v5.0 main file (convert_to_v50): subregion soil rows and element rows
V50_SOIL = ["IR", "WP", "FC", "TN", "LAMBDA", "K", "RHC", "IMSRC"]
V50_ELEM = ["IE", "SOIL", "IRNE", "FRNE", "TYPDST", "DST"]


def set_row(m, relpath, nfields, key, values, which=None):
    """Set fields (by index) of the data row of ``relpath`` (under
    Simulation/RootZone) that has ``nfields`` fields and first field ``key``
    (the only one, or the ``which``-th)."""
    path = m.sim / "RootZone" / relpath
    lines = h._read(path)
    hits = [i for i, l in enumerate(lines)
            if not h._is_comment(l) and "/" not in l and len(l.split()) == nfields and l.split()[0] == str(key)]
    if which is None:
        assert len(hits) == 1, (relpath, nfields, key, len(hits))
        which = 0
    f = lines[hits[which]].split()
    for k, v in values.items():
        f[k] = str(v)
    lines[hits[which]] = "    " + "  ".join(f) + "\n"
    h._write(path, lines)


def set_entry(m, relpath, tag, value):
    """Set the entry labelled ``/ TAG``."""
    path = m.sim / "RootZone" / relpath
    lines = h._read(path)
    hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and l.split("/")[-1].split()[:1] == [tag]]
    assert len(hits) == 1, (relpath, tag)
    lines[hits[0]] = f"    {value}   / {tag}\n"
    h._write(path, lines)


def blank(m, relpath, tag):
    """Empty the entry labelled ``/ TAG``."""
    set_entry(m, relpath, tag, "")


def v4_main(version, elem=1, **values):
    names = V4_FIELDS[version]
    return lambda m: set_row(m, "RootZone_MAIN.dat", len(names), elem, {names.index(k): v for k, v in values.items()})


def rows(relpath, nfields, key, values, which=None):
    return lambda m: set_row(m, relpath, nfields, key, values, which)


def v4_cases(v):
    nv = 5 if v == "4.0" else 6
    cn = "One or both" if v == "4.0" else "One or more"
    return {
        "soil_unknown_element": (v4_main(v, IE=9999),
                                 "Element 9999 listed for root zone parameter definitions is not in the model!"),
        "soil_element_repeated": (v4_main(v, elem=2, IE=1),
                                  "Element 1 is listed more than once for root zone parameter definitions!"),
        "wilting_point": (v4_main(v, WP=0.30), "At element 1 wilting point is greater than or equal to field capacity!"),
        "field_capacity": (v4_main(v, FC=0.50), "At element 1 field capacity is greater than total porosity!"),
        "conductivity": (v4_main(v, K=-2.6), "Root zone hydraulic conductivity at element 1 is less than zero!"),
        "conductivity_method": (v4_main(v, RHC=7),
                                "Method to compute unsaturated hydraulic conductivity at element 1 is not recognized!"),
        "destination_type": (v4_main(v, TYPDST=9), "Surface flow destination type for element 1 is not recognized!"),
        "destination_stream_node": (v4_main(v, DST=999),
                                    "Surface flow from element 1 flows into a stream node (999) that is not in the model"),
        "destination_lake": (v4_main(v, TYPDST=3, DST=9),
                             "Surface flow from element 1 flows into a lake (9) that is not in the model!"),
        "no_return_flow_file": (lambda m: blank(m, "RootZone_MAIN.dat", "RFFL"), "Missing return flow fractions data file!"),
        "no_reuse_file": (lambda m: blank(m, "RootZone_MAIN.dat", "RUFL"),
                          "Missing irrigation water re-use factors data file!"),
        "no_irrigation_period_file": (lambda m: blank(m, "RootZone_MAIN.dat", "IPFL"),
                                      "Missing irrigation period data file!"),
        "ponded_budget_crop_unknown": (lambda m: rootzone.set_budget_crops(m, nonponded=("TO",), ponded=("XX",)),
                                       "XX for water budget output is not defined as a ponded crop!"),
        "ponded_curve_number_repeated": (rows("PondedAg/PondedAg_MAIN.dat", 6, 2, {0: 1}),
                                         "Curve numbers for ponded crops at element 1 are defined more than once!"),
        "ponded_curve_number": (rows("PondedAg/PondedAg_MAIN.dat", 6, 1, {1: 165}),
                                "One or both curve numbers for ponded crops at element 1 are less than 0.0 or greater 100.0!"),
        "ponded_initial_repeated": (rows("PondedAg/PondedAg_MAIN.dat", 7, 2, {0: 1}),
                                    "Initial conditions for ponded crops at element 1 are defined more than once!"),
        "urban_repeated": (rows("Urban/Urban_MAIN.dat", 10, 2, {0: 1}),
                           "Data for urban lands at element 1 is defined more than once!"),
        "urban_curve_number": (rows("Urban/Urban_MAIN.dat", 10, 1, {2: 165}),
                               "Urban curve number at element 1 is less than 0.0 or greater 100.0!"),
        "urban_initial_repeated": (rows("Urban/Urban_MAIN.dat", 3, 2, {0: 1}),
                                   "initial conditions for urban lands at element 1 is defined more than once!"),
        "urban_initial_above_porosity": (rows("Urban/Urban_MAIN.dat", 3, 201, {2: 0.5}),        # an urban element
                                         "Initial moisture content for urban land at element 201 is greater than total "
                                         "porosity!"),
        "native_repeated": (rows("NativeVeg/NativeVeg_MAIN.dat", nv, 2, {0: 1}),
                            "Curve numbers and evapotranspiration column pointers for native and riparian vegetation "
                            "at element 1 are defined more than once!"),
        "native_curve_number": (rows("NativeVeg/NativeVeg_MAIN.dat", nv, 1, {1: 165}),
                                f"{cn} curve numbers for native and riparian vegetation at element 1 are less than 0.0 "
                                "or greater 100.0!"),
        "native_initial_repeated": (rows("NativeVeg/NativeVeg_MAIN.dat", 3, 2, {0: 1}),
                                    "Initial conditions for native and riparian vegetation at element 1 are defined "
                                    "more than once!"),
    }


V40_ONLY = {
    # NonPondedAg_MAIN.dat (the v4.0 class; v4.1's: test_rootzone_inputs.py)
    "crop_code_repeated": (lambda m: set_entry(m, "NonPondedAg/NonPondedAg_MAIN.dat", "CCODE[2]", "TO"),
                           "Crop code TO is defined twice!"),
    "crop_code_too_long": (lambda m: set_entry(m, "NonPondedAg/NonPondedAg_MAIN.dat", "CCODE[1]", "TOM"),
                           "Too many or too few characters for crop code of crop 1!"),
    "budget_crop_unknown": (lambda m: rootzone.set_budget_crops(m, nonponded=("XX",), ponded=()),
                            "XX for water budget output is not defined as a non-ponded crop!"),
    "nonponded_curve_number_repeated": (rows("NonPondedAg/NonPondedAg_MAIN.dat", 3, 2, {0: 1}, which=1),
                                        "Curve numbers for non-ponded crops at element 1 are defined more than once!"),
    "nonponded_curve_number": (rows("NonPondedAg/NonPondedAg_MAIN.dat", 3, 1, {1: 165}, which=1),
                               "One or both curve numbers for non-ponded crops at element 1 are less than 0.0 or "
                               "greater 100.0!"),
    "nonponded_initial_repeated": (rows("NonPondedAg/NonPondedAg_MAIN.dat", 4, 2, {0: 1}),
                                   "Initial conditions for non-ponded crops at element 1 are defined more than once!"),
    "nonponded_initial_above_porosity": (rows("NonPondedAg/NonPondedAg_MAIN.dat", 4, 1, {2: 0.5}),
                                         "Initial moisture content for crop TO at element 1 is greater than total "
                                         "porosity!"),
}
V41_ONLY = {
    "gw_uptake_flag": (lambda m: h.set_tagged_value(m.sim / "RootZone" / "RootZone_MAIN.dat", "GWUPTK", 5),
                       "Flag to simulate root water uptake from groundwater is not recognized!"),
}


def v50_main_soil(region=1, **values):
    return rows("v50/RootZone_MAIN.dat", len(V50_SOIL), region, {V50_SOIL.index(k): v for k, v in values.items()})


def v50_main_elem(elem=1, **values):
    return rows("v50/RootZone_MAIN.dat", len(V50_ELEM), elem, {V50_ELEM.index(k): v for k, v in values.items()})


V50 = {
    "soil_unknown_subregion": (v50_main_soil(IR=9), "Subregion 9 listed for soil parameter definition is not in the model!"),
    "soil_subregion_repeated": (v50_main_soil(region=2, IR=1),
                                "Subregion 1 is listed more than once for soil parameter definitions!"),
    "wilting_point": (v50_main_soil(WP=0.30),
                      "For soil type 1 at subregion 1 wilting point is greater than or equal to field capacity!"),
    "field_capacity": (v50_main_soil(FC=0.50), "For soil type 1 at subregion 1 field capacity is greater than total porosity!"),
    "conductivity": (v50_main_soil(K=-2.6),
                     "Root zone hydraulic conductivity for soil type 1 at subregion 1 is less than zero"),
    "conductivity_method": (v50_main_soil(RHC=7),
                            "Method to compute unsaturated hydraulic conductivity for soil type 1 at subregion 1"),
    "element_unknown": (v50_main_elem(IE=9999),
                        "Element 9999 listed for soil type, precipitation, etc. is not in the model!"),
    "element_repeated": (v50_main_elem(elem=2, IE=1),
                         "Element 1 is listed more than once for soil type, precipitation, etc. definitions!"),
    "element_soil_type": (v50_main_elem(SOIL=2), "Soil type at element 1 is not recognized!"),
    "destination_type": (v50_main_elem(TYPDST=9), "Surface flow destination type for element 1 is not recognized!"),
    "destination_stream_node": (v50_main_elem(DST=999),
                                "Surface flow from element 1 flows into a stream node (999) that is not in the model"),
    "destination_lake": (v50_main_elem(TYPDST=3, DST=9),
                         "Surface flow from element 1 flows into a lake (9) that is not in the model!"),
    "no_return_flow_file": (lambda m: blank(m, "v50/RootZone_MAIN.dat", "RFFL"), "Missing return flow fractions data file!"),
    "no_reuse_file": (lambda m: blank(m, "v50/RootZone_MAIN.dat", "RUFL"),
                      "Missing irrigation water re-use factors data file!"),
    "ag_no_irrigation_period_file": (lambda m: blank(m, "v50/Ag_MAIN.dat", "IPFL"),
                                     "Irrigation Period Data File in Agricultural Lands Main Data File must be specified!"),
    "ag_no_minimum_moisture_file": (lambda m: blank(m, "v50/Ag_MAIN.dat", "MINSMFL"),
                                    "Minimum Soil Moisture Data File in Agricultural Lands Main Data File must be "
                                    "specified!"),
    "ag_curve_number_repeated": (rows("v50/Ag_MAIN.dat", 2, 2, {0: 1}),
                                 "Curve numbers for agricultural crops at subregion 1 are defined more than once!"),
    "ag_initial_repeated": (rows("v50/Ag_MAIN.dat", 3, 2, {0: 1}),
                            "Initial conditions for agricultural crops at subregion 1 are defined more than once!"),
    "urban_curve_number_repeated": (rows("v50/Urban_MAIN.dat", 2, 2, {0: 1}),
                                    "Curve numbers for urban lands for subregion 1 are defined more than once!"),
    "urban_water_use_repeated": (rows("v50/Urban_MAIN.dat", 7, 2, {0: 1}),
                                 "Water use and management data for urban lands for subregion 1 are defined more than "
                                 "once!"),
    "urban_destination_repeated": (rows("v50/Urban_MAIN.dat", 3, 2, {0: 1}),
                                   "Surface flow destination for urban lands for element 1 is defined more than once!"),
    "urban_destination_type": (rows("v50/Urban_MAIN.dat", 3, 1, {1: 9}),
                               "Surface flow destination type for urban surface runoff at element 1 is not recognized!"),
    "urban_destination_stream_node": (rows("v50/Urban_MAIN.dat", 3, 1, {2: 999}),
                                      "Urban surface flow from element 1 flows into a stream node (999) that is not "
                                      "modeled"),
    "urban_destination_lake": (rows("v50/Urban_MAIN.dat", 3, 1, {1: 3, 2: 9}),
                               "Urban surface flow from element 1 flows into a lake (9) that is not modeled!"),
    "urban_destination_subregion": (rows("v50/Urban_MAIN.dat", 3, 1, {1: 4, 2: 9}),
                                    "Urban surface flow from element 1 goes to a subregion (9) that is not modeled!"),
    "urban_destination_own_subregion": (rows("v50/Urban_MAIN.dat", 3, 1, {1: 4, 2: 1}),
                                        "Urban surface flow from element 1 cannot go to the same subregion which the "
                                        "element belongs to!"),
    "native_curve_number_repeated": (rows("v50/NVRV_MAIN.dat", 3, 2, {0: 1}),
                                     "curve numbers for native and riparian vegetation at subregion 1 are defined more "
                                     "than once!"),
}

CASES = {}
for _v in ("4.0", "4.1"):
    CASES.update({(_v, k): c for k, c in v4_cases(_v).items()})
CASES.update({("4.0", k): c for k, c in V40_ONLY.items()})
CASES.update({("4.1", k): c for k, c in V41_ONLY.items()})
CASES.update({("5.0", k): c for k, c in V50.items()})


@pytest.mark.parametrize("version,case", sorted(CASES), ids=[f"{v}-{c}" for v, c in sorted(CASES)])
def test_rootzone_version_input(inputs, version, case):
    """Unknown or repeated elements and subregions, inconsistent soil
    parameters, unknown option flags and surface flow destinations, missing
    files, unknown budget crops, curve numbers out of range and initial
    moisture above porosity each stop the run with their message."""
    edit, phrase = CASES[(version, case)]
    m = inputs.model(f"rz{version}_{case}")
    if version == "5.0":
        rootzone.convert_to_v50(m)
    else:
        rootzone.convert_to_v4x(m, version)
    edit(m)
    inputs.library_fatal(m, phrase)
