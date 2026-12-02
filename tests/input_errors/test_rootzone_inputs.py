"""Root zone input errors (Simulation/RootZone, v4.12): soil parameters
(RootZone_v412.f90), non-ponded crops (Class_NonPondedAgLandUse_v41.f90),
land use areas (Class_LandUseDataFile.f90) and surface flow destinations.

Each case breaks one line of a SampleModel root zone file; loading or running
the model through the library must stop with a fatal message naming the
problem.
"""
import pytest

# RootZone_MAIN.dat element rows: IE WP FC TN LAMBDA K KPONDED RHC CPRISE IRNE FRNE IMSRC
#   TYPDEST DEST ... (element 1: 0.0 0.20 0.45 0.62 2.60 -1.0 2 ...)
SOIL_ROW = r"^(\s*)1(\s+)0\.0(\s+)0\.20(\s+)0\.45(\s+0\.62\s+)2\.60(\s+-1\.0\s+)2(\s)"


def soil(wp="0.0", fc="0.20", tn="0.45", k="2.60", method="2", eid="1"):
    return rf"\g<1>{eid}\g<2>{wp}\g<3>{fc}\g<4>{tn}\g<5>{k}\g<6>{method}\g<7>"


# (file under Simulation/RootZone, pattern, replacement, phrase of the fatal message)
CASES = {
    "soil_unknown_element": ("RootZone_MAIN.dat", SOIL_ROW, soil(eid="9999"),
                             "Element 9999 listed for root zone parameter definitions is not in the model!"),
    "soil_element_repeated": ("RootZone_MAIN.dat", r"^(\s*)2(\s+0\.0\s+0\.20\s+0\.45)", r"\g<1>1\2",
                              "Element 1 is listed more than once for root zone parameter definitions!"),
    "wilting_point_above_field_capacity": ("RootZone_MAIN.dat", SOIL_ROW, soil(wp="0.30"),
                                           "At element 1 wilting point is greater than or equal to field capacity!"),
    "field_capacity_above_porosity": ("RootZone_MAIN.dat", SOIL_ROW, soil(fc="0.50"),
                                      "At element 1 field capacity is greater than total porosity!"),
    "negative_conductivity": ("RootZone_MAIN.dat", SOIL_ROW, soil(k="-2.60"),
                              "Root zone hydraulic conductivity at element 1 is less than zero!"),
    "conductivity_method": ("RootZone_MAIN.dat", SOIL_ROW, soil(method="7"),
                            "Method to compute unsaturated hydraulic conductivity at element 1 is not recognized!"),
    "gw_uptake_flag": ("RootZone_MAIN.dat", r"^(\s*)0(\s+/\s*GWUPTK)", r"\g<1>5\2",
                       "Flag to simulate root water uptake from groundwater is not recognized!"),
    # NonPondedAg_MAIN.dat: crops TO and AL, budget crop TO, curve numbers 65,
    # initial conditions 0.9 (precipitation fraction) 0.20 0.20
    "crop_code_repeated": ("NonPondedAg/NonPondedAg_MAIN.dat", r"^(\s*)AL(\s+/\s*CCODE\[2\])", r"\g<1>TO\2",
                           "Crop code TO is defined twice!"),
    "crop_code_too_long": ("NonPondedAg/NonPondedAg_MAIN.dat", r"^(\s*)TO(\s+/\s*CCODE\[1\])", r"\g<1>TOM\2",
                           "Too many or too few characters for crop code of crop 1!"),
    "budget_crop_unknown": ("NonPondedAg/NonPondedAg_MAIN.dat", r"^(\s*)TO(\s+/\s*BCCODE\[1\])", r"\g<1>XX\2",
                            "XX for water budget output is not defined as a non-ponded crop!"),
    "curve_number_above_100": ("NonPondedAg/NonPondedAg_MAIN.dat", r"^(\s*1\s+)65(\s+65\s*)$", r"\g<1>165\2",
                               "One or both curve numbers for non-ponded crops at element 1 are less than "
                               "0.0 or greater 100.0!"),
    "curve_number_unknown_element": ("NonPondedAg/NonPondedAg_MAIN.dat", r"^(\s*)1(\s+65\s+65\s*)$", r"\g<1>9999\2",
                                     "One or more elements listed for curve numbers for non-ponded crops "
                                     "are not in the model!"),
    "initial_moisture_above_one": ("NonPondedAg/NonPondedAg_MAIN.dat", r"^(\s*1\s+0\.9\s+)0\.20", r"\g<1>1.20",
                                   "Some or all initial root zone moisture contents are less than 0.0 or "
                                   "greater than 1.0 for non-ponded agricultural crops!"),
    "initial_precip_fraction_above_one": ("NonPondedAg/NonPondedAg_MAIN.dat", r"^(\s*1\s+)0\.9(\s+0\.20)", r"\g<1>1.9\2",
                                          "Some fractions of initial soil moisture due to precipitation is less "
                                          "than 0.0 or greater than 1.0 for non-ponded agricultural crops!"),
    # CropAreas.dat (one record): element rows "2 1.0 0.0"
    "land_use_unknown_element": ("NonPondedAg/CropAreas.dat", r"^(\s*)2(\s+1\.0\s+0\.0\s*)$", r"\g<1>9999\2",
                                 "Element or subregion number 9999 listed for"),
    "land_use_element_repeated": ("NonPondedAg/CropAreas.dat", r"^(\s*)2(\s+1\.0\s+0\.0\s*)$", r"\g<1>1\2",
                                  "Element or subregion number 1 listed for"),
    # SurfaceFlowDest.dat: (type, destination) pairs, (1,18) = stream node 18
    "surface_flow_unknown_stream_node": ("SurfaceFlowDest.dat", r"\(1,18\)", "(1,99)",
                                         "Stream node ID 99 listed in the Surface Flow Destination file"),
}

XFAIL = {
}


@pytest.mark.parametrize("case", [pytest.param(c, marks=XFAIL[c]) if c in XFAIL else c
                                  for c in sorted(CASES)])
def test_rootzone_input(inputs, case):
    """Unknown or repeated elements, inconsistent soil parameters, unknown
    option flags, repeated, malformed or unknown crop codes, curve numbers
    out of range, initial moisture out of [0, 1], and unknown surface flow
    destinations each stop the run with their message."""
    path, pattern, repl, phrase = CASES[case]
    m = inputs.model(case)
    inputs.edit(m.sim / "RootZone" / path, pattern, repl)
    inputs.library_fatal(m, phrase)
