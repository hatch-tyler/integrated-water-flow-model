"""Lake and small watershed input errors beyond test_lake_inputs.py and
test_preprocessor_inputs.py.

Lakes (Package_AppLake.f90, Class_AppLake_v40.f90, Class_AppLake_v50.f90,
Class_BaseAppLake.f90): versions that are not recognized or that differ
between the pre-processor and simulation lake files, the largest lake
elevation file, v4.0's largest elevation below the lake bottom, and the v5.0
lake configuration (the same Lake.dat errors test_preprocessor_inputs.py
gives v4.0, read through the library) and outflow rating tables.

Small watersheds (Class_BaseAppSmallWatershed.f90, Class_AppSmallWatershed_v40.f90,
v41): time units, unknown and repeated small watershed, stream and groundwater
node IDs, baseflow nodes off the model boundary or in a layer that does not
exist, soil parameters out of order, precipitation, ET and crop coefficient
columns beyond their files, a v4.1 small watershed without a crop coefficient
file, and a soil moisture routing that cannot converge.

Each case edits a copy of the SampleModel; loading or running it through the
library must stop with a fatal message naming the problem.
"""
import re

import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, lake

from test_groundwater_inputs_more import edit, _inactive, _seq

LAKE_MAIN = ("Lake", "Lake_MAIN.dat")
SWSHED = ("SWShed.dat",)
RATING = [("260.0", "0.0"), ("270.0", "5.0e7"), ("280.0", "5.0e8")]

# Lake.dat (pre-processor): lake 1, outflow type 1 (stream node) to node 11, 10 elements from 169
LAKE_PP = {
    "unknown_element": (r"^(\s*1\s+1\s+11\s+10\s+)169", r"\g<1>9999",
                        "One or more elements listed for lake 1 are not in the model!"),
    "outflow_type": (r"^(\s*1\s+)1(\s+11\s+10\s+169)", r"\g<1>9\2",
                     "Outflow destination type for lake 1 is not recognized!"),
    "outflow_into_itself": (r"^(\s*1\s+)1(\s+)11(\s+10\s+169)", r"\g<1>3\g<2>1\3",
                            "Outflow from lake 1 cannot flow into itself!"),
    "outflow_unknown_lake": (r"^(\s*1\s+)1(\s+)11(\s+10\s+169)", r"\g<1>3\g<2>2\3",
                             "Lake 2 as outflow destination for lake 1 is not in the model!"),
    "outflow_unknown_stream_node": (r"^(\s*1\s+1\s+)11(\s+10\s+169)", r"\g<1>99\2",
                                    "Stream node 99 that receives flow from lake 1 is not in the model!"),
}


def _pp(m, pattern, repl):
    edit(m.pp / "Lake.dat", pattern, repl)


def _v50(rating=RATING, tunit="1DAY"):
    return lambda m: lake.convert_to_v50(m, rating, factq="1.0", tunit=tunit)


def _second_lake(lake_id, element, sim=True):
    """A second lake (``lake_id``, one element) in Lake.dat that flows out of the
    model; with ``sim`` its parameters (as lake 1's) and initial elevation in
    Lake_MAIN.dat (v4.0) too."""
    def setup(m):
        path = m.pp / "Lake.dat"
        edit(path, r"^(\s*)1(\s+/\s*NLAKE)", r"\g<1>2\2")
        lines = h._read(path)
        lines.append(f"      {lake_id}       0         0          1            {element}\n")
        h._write(path, lines)
        if sim:
            edit(m.sim.joinpath(*LAKE_MAIN), r"^(\s*1\s+2\.0\s+1\.0\s+1\s+7\s+2\s+Lake1.*)$",
                 r"\1\n    " + str(lake_id) + r"   2.0   1.0   1   7   2   Lake2")
            edit(m.sim.joinpath(*LAKE_MAIN), r"^(\s*1\s+280\.0.*)$", r"\1\n    " + str(lake_id) + r"   280.0")
    return setup


def _lake_main(pattern, repl):
    return lambda m: edit(m.sim.joinpath(*LAKE_MAIN), pattern, repl)


def _rating_line(old, new):
    """Edit the first line of the v5.0 rating table (``IL NPOINTS ELEV1 Q1``)."""
    return _lake_main(r"^(\s*)" + old + r"(\s+3\s+260\.0)", r"\g<1>" + new + r"\2")


LAKE_CASES = {
    "pp_version": (lambda m: _pp(m, r"^#4\.0", "#4.5"), "Lake Component version number is not recognized (4.5)!"),
    "sim_version": (_lake_main(r"^#4\.0", "#4.5"), "Lake Component version number is not recognized (4.5)!"),
    "versions_differ": (_lake_main(r"^#4\.0", "#5.0"),
                        "Lake Component versions used in Pre-Processor and Simulation must match!"),
    "v50_versions_differ": (_seq(_v50(), _lake_main(r"^#5\.0", "#4.0")),
                            "Lake Component versions used in Pre-Processor and Simulation must match!"),
    "max_elevation_file_missing": (lambda m: gw.set_entry(m.sim.joinpath(*LAKE_MAIN), "MXLKELVFL", ""),
                                   "Maximum lake elevations file must be specified when lakes are simulated!"),
    "max_elevation_below_bottom": (lambda m: lake.set_max_elevation_v40(m, "0.0"),
                                   "Maximum lake elevation at lake 1 is lower than lake bottom!"),
    "lake_id_repeated": (_second_lake(1, 1, sim=False), "Lake ID 1 is used more than once!"),
    "element_in_two_lakes": (_second_lake(2, 170, sim=False),
                             "Element 170 listed for lake 2 is also listed for lake 1!"),
    "parameters_repeated": (_seq(_second_lake(2, 1),
                                 _lake_main(r"^(\s*)2(\s+2\.0\s+1\.0\s+1\s+7\s+2\s+Lake2)", r"\g<1>1\2")),
                            "Parameters for lake 1 are entered more than once!"),
    "initial_elevation_repeated": (_seq(_second_lake(2, 1), _lake_main(r"^(\s*)2(\s+280\.0)", r"\g<1>1\2")),
                                   "Initial elevation for lake 1 is entered more than once!"),
    "v50_lake_id_repeated": (_seq(_second_lake(1, 1, sim=False), _v50()), "Lake ID 1 is used more than once!"),
    "v50_element_in_two_lakes": (_seq(_second_lake(2, 170, sim=False), _v50()),
                                 "Element 170 listed for lake 2 is also listed for lake 1!"),
    "v50_parameters_unknown_lake": (_seq(_v50(), _lake_main(r"^(\s*)1(\s+2\.0\s+1\.0\s+7\s+2\s+Lake1)", r"\g<1>5\2")),
                                    "Lake ID 5 listed for lake parameters is not recognized!"),
    "v50_rating_time_unit": (_v50(tunit="1FORTNIGHT"), "Time unit of lake outflow in the rating tables is not recognized!"),
    "v50_rating_unknown_lake": (_seq(_v50(), _rating_line("1", "5")),
                                "Lake ID 5 listed for rating tables is not recognized!"),
    "v50_outflow_below_bottom": (_v50([("0.0", "0.0"), ("280.0", "5.0e8")]),
                                 "The lowest lake elevation that lake outflow starts for lake 1 is less than the "
                                 "lowest part of the lake bottom!"),
    "v50_max_elevation_above_ground": (_v50([("260.0", "0.0"), ("5000.0", "5.0e8")]),
                                       "Maximum lake elevation for lake 1 is greater than the highest ground surface elevation!"),
}
for _k, (_pat, _rep, _phrase) in LAKE_PP.items():
    LAKE_CASES["v40_" + _k] = ((lambda p, r: lambda m: _pp(m, p, r))(_pat, _rep), _phrase)
    LAKE_CASES["v50_" + _k] = (_seq((lambda p, r: lambda m: _pp(m, p, r))(_pat, _rep), _v50()), _phrase)


# ----------------------------------------------------------------------
# small watersheds
# ----------------------------------------------------------------------
def _sw_tag(tag, value):
    return lambda m: edit(m.sim.joinpath(*SWSHED), r"^(\s*)\S+(\s+/\s*" + tag + r"\b)", r"\g<1>" + value + r"\2")


def _sw_rootzone(sw_id, changes, v41=False):
    """Change fields of the root zone row of small watershed ``sw_id`` (v4.0:
    ID ICOLPRECIP FPRECIP ICOLET WP FC TN LAMBDA RD K IKUNSAT CN; v4.1 has ICOLKC
    after ICOLET; the indices given are v4.0's and are shifted for v4.1)."""
    def setup(m):
        path = m.sim.joinpath(*SWSHED)
        lines = h._read(path)
        for i in gw._swshed_rootzone_rows(lines):
            f = lines[i].split()
            if int(f[0]) == sw_id:
                for k, v in changes.items():
                    f[k + 1 if v41 and k >= 4 else k] = str(v)
                lines[i] = "    " + "    ".join(f) + "\n"
        h._write(path, lines)
    return setup


def _v41(kc_column=1, coeff_file=True):
    def setup(m):
        if coeff_file:
            gw.set_crop_coeff_file(m, [1.0])
        gw.convert_swshed_to_v41(m, kc_column)
    return setup


def _sw_line(pattern, repl):
    return lambda m: edit(m.sim.joinpath(*SWSHED), pattern, repl)


SW_CASES = {
    "version": (_sw_line(r"^#4\.0", "#4.5"), "Small Watershed Component version number is not recognized (4.5)!"),
    "flow_time_unit": (_sw_tag("TUNITQ", "1fortnight"),
                       "Time unit for maximum recharge rate for small watersheds is not valid!"),
    "unknown_stream_node": (_sw_line(r"^(\s*1\s+6\.0\s+)1(\s+2\s+432)", r"\g<1>99\2"),
                            "Stream node number 99 where the surface flow from small watershed 1 flows into is not in the model!"),
    "id_repeated": (_sw_line(r"^(\s*)2(\s+6\.0\s+3\s+3\s+436)", r"\g<1>1\2"),
                    "Small watershed ID number 1 is used more than once!"),
    "unknown_gw_node": (_sw_line(r"^(\s*)433(\s+-1\s*)$", r"\g<1>9999\2"),
                        "One or more groundwater nodes listed for small watershed 1 are not in the model!"),
    "baseflow_node_not_on_boundary": (_sw_line(r"^(\s*)433(\s+-1\s*)$", r"\g<1>100\2"),
                                      "GW node 100 that receives baseflow from small watershed 1 at layer 1 is not on "
                                      "the model boundary!"),
    "baseflow_node_inactive": (_seq(_inactive([433]), _sw_line(r"^(\s*433\s+)-1(\s*)$", r"\g<1>-2\2")),
                               "GW node 433 that receives baseflow from small watershed 1 at layer 2 is an inactive node!"),
    "baseflow_layer_out_of_range": (_sw_line(r"^(\s*433\s+)-1(\s*)$", r"\g<1>-3\2"),
                                    "Layer 3 of GW node 433 that receives baseflow from small watershed 1 is out of range!"),
    "rootzone_time_unit": (_sw_tag("TUNITK", "1fortnight"),
                           "Time unit for small watershed root zone hydraulic conductivity is not valid!"),
    "rootzone_unknown_id": (_sw_rootzone(2, {0: 9}),
                            "Small watershed ID 9 listed for root zone parameter definition is not in the model!"),
    "rootzone_id_repeated": (_sw_rootzone(2, {0: 1}),
                             "Small watershed ID 1 is listed more than once for root zone parameter definitions!"),
    "total_porosity": (_sw_rootzone(1, {6: "1.2"}), "At small watershed 1 total porosity is greater than 1.0!"),
    "wilting_point": (_sw_rootzone(1, {4: "0.15"}),
                      "At small watershed 1 wilting point is greater than or equal to field capacity!"),
    "field_capacity": (_sw_rootzone(1, {5: "0.25", 6: "0.20"}),
                       "At small watershed 1 field capacity is greater than total porosity!"),
    "kunsat_method": (_sw_rootzone(1, {10: 9}),
                      "Method to compute unsaturated hydraulic conductivity at small watershed 1 is not recognized!"),
    "precip_column": (_sw_rootzone(1, {1: 999}),
                      "Precipitation data column for small watershed 1 is greater than the"),
    "et_column": (_sw_rootzone(1, {3: 999}),
                  "Evapotranspiration data column for small watershed 1 is greater than the"),
    "aquifer_time_unit": (_sw_tag("TUNITT", "1fortnight"),
                          "Time unit for small watershed recession coefficients is not valid!"),
    "aquifer_unknown_id": (_sw_line(r"^(\s*)2(\s+7\.0\s+15\.0\s+0\.3)", r"\g<1>9\2"),
                           "Small watershed ID 9 listed for aquifer parameter definition is not in the model!"),
    "aquifer_id_repeated": (_sw_line(r"^(\s*)2(\s+7\.0\s+15\.0\s+0\.3)", r"\g<1>1\2"),
                            "Small watershed 1 is listed more than once for aquifer parameter definitions!"),
    "initial_unknown_id": (_sw_line(r"^(\s*)2(\s+0\.08\s+7\.0)", r"\g<1>9\2"),
                           "Small watershed ID 9 listed for initial conditions is not in the model!"),
    "initial_id_repeated": (_sw_line(r"^(\s*)2(\s+0\.08\s+7\.0)", r"\g<1>1\2"),
                            "Small watershed ID 1 is listed more than once for initial conditions definition!"),
    "initial_moisture": (_sw_line(r"^(\s*2\s+)0\.08(\s+7\.0)", r"\g<1>1.5\2"),
                         "The initial soil moisture content at small watershed ID 2 must be between 0.0 and 1.0!"),
    "no_convergence": (_seq(_sw_tag("TOLER", "1e-30"), _sw_tag("ITERMAX", "1")),
                       "Convergence error in soil moisture routing for small watersheds!"),
    "v41_no_crop_coefficient_file": (_v41(coeff_file=False),
                                     "A crop/habitat coefficient file needs to be defined in the Main Control Input "
                                     "File for Small Watershed Component v4.1!"),
    "v41_crop_coefficient_column": (_v41(kc_column=5),
                                    "Crop/habitat coefficient data column for small watershed 1 is greater than the"),
    "v41_rootzone_time_unit": (_seq(_v41(), _sw_tag("TUNITK", "1fortnight")),
                               "Time unit for small watershed root zone hydraulic conductivity is not valid!"),
    "v41_rootzone_unknown_id": (_seq(_v41(), _sw_rootzone(2, {0: 9}, v41=True)),
                                "Small watershed ID 9 listed for root zone parameter definition is not in the model!"),
    "v41_rootzone_id_repeated": (_seq(_v41(), _sw_rootzone(2, {0: 1}, v41=True)),
                                 "Small watershed ID 1 is listed more than once for root zone parameter definitions!"),
    "v41_total_porosity": (_seq(_v41(), _sw_rootzone(1, {6: "1.2"}, v41=True)),
                           "At small watershed 1 total porosity is greater than 1.0!"),
    "v41_wilting_point": (_seq(_v41(), _sw_rootzone(1, {4: "0.15"}, v41=True)),
                          "At small watershed 1 wilting point is greater than or equal to field capacity!"),
    "v41_field_capacity": (_seq(_v41(), _sw_rootzone(1, {5: "0.25", 6: "0.20"}, v41=True)),
                           "At small watershed 1 field capacity is greater than total porosity!"),
    "v41_kunsat_method": (_seq(_v41(), _sw_rootzone(1, {10: 9}, v41=True)),
                          "Method to compute unsaturated hydraulic conductivity at small watershed 1 is not recognized!"),
}


def _params(table):
    return sorted(table)


@pytest.mark.parametrize("case", _params(LAKE_CASES))
def test_lake_input(inputs, case):
    """Lake versions not recognized or different in the pre-processor and
    simulation files, a missing or too low largest elevation, repeated lake
    IDs, lake elements, parameters and initial elevations, the v5.0 lake
    configuration and rating table errors: each stops the run with its
    message."""
    setup, phrase = LAKE_CASES[case]
    m = inputs.model("lake_" + case)
    setup(m)
    inputs.library_fatal(m, phrase)


@pytest.mark.parametrize("case", _params(SW_CASES))
def test_small_watershed_input(inputs, case):
    """Small watershed time units, IDs, stream and groundwater nodes, baseflow
    nodes, soil parameters, data columns, initial conditions, the v4.1 crop
    coefficient file and a routing that cannot converge: each stops the run
    with its message."""
    setup, phrase = SW_CASES[case]
    m = inputs.model("sw_" + case)
    setup(m)
    inputs.library_fatal(m, phrase)
