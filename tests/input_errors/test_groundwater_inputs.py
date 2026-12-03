"""Groundwater component input errors (Simulation/GW/*.dat): boundary
conditions (Class_LayerBC.f90, Class_AppBC.f90), element pumping and wells
(Class_ElementPumping.f90, Class_Well.f90), tile drains
(Package_AppTileDrain.f90), hydrograph and face flow print-out
(Class_BaseHydrograph.f90, GWHydrograph.f90), initial heads and aquifer
parameters (Class_AppGW.f90).

Each case breaks one line of a SampleModel groundwater file; loading the
model through the library must stop with a fatal message naming the problem.
"""
import pytest

from iwfm_harness import groundwater as gw

# (file under Simulation/GW, pattern, replacement, phrase of the fatal message)
CASES = {
    # SpecHeadBC.dat: node 1, layer 1, no time series, 290 ft; node 21, layer 1, column 1
    "spec_head_unknown_node": ("SpecHeadBC.dat", r"^(\s*)1(\s+1\s+0\s+290\.0)", r"\g<1>9999\2",
                               "Node number 9999 listed in groundwater specified head boundary "
                               "condition file is not in the model."),
    "spec_head_layer_out_of_range": ("SpecHeadBC.dat", r"^(\s*1\s+)1(\s+0\s+290\.0)", r"\g<1>3\2",
                                     "Layer number 3 listed in groundwater specified head boundary "
                                     "condition file is out of range."),
    "spec_head_ts_column_missing": ("SpecHeadBC.dat", r"^(\s*21\s+1\s+)1(\s+-999\.9)", r"\g<1>2\2",
                                    "There are not enough data columns in"),
    # BC_MAIN.dat boundary flow print-out: ID 1, layer 1, node 1
    "bc_print_unknown_node": ("BC_MAIN.dat", r"^(\s*1\s+1\s+)1(\s+BCFlow1)", r"\g<1>9999\2",
                              "Node 9999 listed for boundary node hydrograph printing is not in the model!"),
    "bc_print_layer_out_of_range": ("BC_MAIN.dat", r"^(\s*1\s+)1(\s+1\s+BCFlow1)", r"\g<1>5\2",
                                    "Boundary node flow hydrograph layer listed for hydrograph ID 1 "
                                    "is outside model bounds!"),
    "bc_print_node_without_bc": ("BC_MAIN.dat", r"^(\s*1\s+1\s+)1(\s+BCFlow1)", r"\g<1>2\2",
                                 "Node 2 in layer 1 for boundary flow printing"),
    # ElemPump.dat: element 73, column 1, fraction 1, IOPTSK 0, layer fractions 1 1,
    # destination type 4 (subregion) 1, irrigation fraction column 2, adjustment column 1
    "elem_pump_unknown_element": ("ElemPump.dat", r"^(\s*)73(\s+1\s+1\.0\s+0)", r"\g<1>9999\2",
                                  "Element 9999 listed for element pumping is not in the model!"),
    "elem_pump_distribution_option": ("ElemPump.dat", r"^(\s*73\s+1\s+1\.0\s+)0", r"\g<1>7",
                                      "Pumping distribution option (IOPTSK) for element 73 is not recognized!"),
    "elem_pump_destination_type": ("ElemPump.dat", r"^(\s*73(?:\s+\S+){5}\s+)4", r"\g<1>9",
                                   "Destination type for element 73 is not recognized!"),
    "elem_pump_unknown_subregion": ("ElemPump.dat", r"^(\s*73(?:\s+\S+){6}\s+)1", r"\g<1>5",
                                    "Subregion 5 listed as the destination for pumping from element 73"),
    "elem_pump_column_missing": ("ElemPump.dat", r"^(\s*73\s+)1", r"\g<1>9",
                                 "There are not enough data columns in"),
    "elem_pump_irig_frac_column_missing": ("ElemPump.dat", r"^(\s*73(?:\s+\S+){7}\s+)2", r"\g<1>9",
                                           "Irrigation fraction column 9 for element pumping 73 is not in the Irrigation Fractions Data File"),
    "elem_pump_adjust_column_missing": ("ElemPump.dat", r"^(\s*73(?:\s+\S+){8}\s+)1", r"\g<1>4",
                                        "Supply adjustment column 4 for element pumping 73 is not in the Supply Adjustment Specifications File"),
    # TileDrain.dat: drain 1 at node 6, elevation 280, conductance, destination type 1 node 20
    "tile_drain_unknown_node": ("TileDrain.dat", r"^(\s*1\s+)6(\s+280\.0)", r"\g<1>9999\2",
                                "Groundwater node 9999 listed for tile drain ID 1 is not in the model!"),
    "tile_drain_destination_type": ("TileDrain.dat", r"^(\s*1\s+6\s+280\.0\s+20000\.0\s+)1", r"\g<1>9",
                                    "Flow destination type for tile drain 1 is not recognized!"),
    "tile_drain_unknown_stream_node": ("TileDrain.dat", r"^(\s*1\s+6\s+280\.0\s+20000\.0\s+1\s+)20", r"\g<1>99",
                                       "Stream node 99 for tile drain 1 is not modeled!"),
    "tile_drain_id_repeated": ("TileDrain.dat", r"^(\s*)2(\s+27\s+280\.0)", r"\g<1>1\2",
                               "Tile drain ID number 1 is used more than once!"),
    # GW_MAIN.dat: hydrograph print-out, face flow print-out, aquifer parameters, initial heads
    "hydrograph_type": ("GW_MAIN.dat", r"^(\s*2\s+)1(\s+1\s+412\s+GWHyd2)", r"\g<1>3\2",
                        "hydrograph type listed for hydrograph ID 2 is not recognized!"),
    "hydrograph_layer": ("GW_MAIN.dat", r"^(\s*2\s+1\s+)1(\s+412\s+GWHyd2)", r"\g<1>5\2",
                         "hydrograph layer listed for hydrograph ID 2 is outside model bounds!"),
    "hydrograph_unknown_node": ("GW_MAIN.dat", r"^(\s*2\s+1\s+1\s+)412(\s+GWHyd2)", r"\g<1>9999\2",
                                "Node number listed for groundwater hydrograph specification ID 2 is not in the model!"),
    "face_flow_not_a_face": ("GW_MAIN.dat", r"^(\s*1\s+1\s+89\s+)90(\s+FaceFlow1)", r"\g<1>300\2",
                             "Groundwater nodes 89 and 300 do not define a face"),
    "face_flow_layer": ("GW_MAIN.dat", r"^(\s*1\s+)1(\s+89\s+90\s+FaceFlow1)", r"\g<1>5\2",
                        "Face flow hydrograph layer listed for hydrograph ID 1 is outside model bounds!"),
    # a negative anomaly hydraulic conductivity (NEBK 0 -> one entry, element 1, both layers)
    # (a negative value of the SampleModel's constant parametric group is not an error: it
    # keeps the value already set, ParametricGrid.f90 InterpolateParametricGrid)
    "negative_hydraulic_conductivity": ("GW_MAIN.dat", r"^(\s*)0(\s+/\s*NEBK)", r"\g<1>1\2",
                                        "Hydraulic conductivity is less than zero at node 1, layer 1"),
    "initial_head_unknown_node": ("GW_MAIN.dat", r"^(\s*)2(\s+280\.0\s+290\.0)", r"\g<1>9999\2",
                                  "Node ID 9999 listed for initial groundwater heads is not in the model!"),
    "initial_head_node_repeated": ("GW_MAIN.dat", r"^(\s*)2(\s+280\.0\s+290\.0)", r"\g<1>1\2",
                                   "Node ID 1 is listed more than once for initial groundwater heads!"),
}


XFAIL = {
}


@pytest.mark.parametrize("case", [pytest.param(c, marks=XFAIL[c]) if c in XFAIL else c
                                  for c in sorted(CASES)])
def test_groundwater_input(inputs, case):
    """Unknown nodes, elements, subregions and stream nodes, layers out of
    range, unknown option or destination codes, time series, irrigation
    fraction and supply adjustment columns beyond their data file, a repeated
    ID, a negative hydraulic conductivity and bad initial heads in the
    groundwater files each stop the run with their message."""
    path, pattern, repl, phrase = CASES[case]
    m = inputs.model(case)
    inputs.edit(m.sim / "GW" / path, pattern, repl)
    if case == "negative_hydraulic_conductivity":
        inputs.edit(m.sim / "GW" / path, r"^(\s*1day\s+/\s*TUNITH.*)$", r"\1\n     1     1    -5.0    -5.0")
    inputs.library_fatal(m, phrase)


def test_specified_flow_at_specified_head_node(inputs):
    """A specified flow boundary condition at node 1, layer 1, which already
    has a specified head: two boundary conditions at one node are refused."""
    m = inputs.model("bc_twice")
    gw.add_specified_flow_bc(m, [(1, 1, 0, 0.0)])
    inputs.library_fatal(m, "Multiple boundary conditions are specified for node 1 at layer 1")


def test_general_and_constrained_general_head_at_one_node(inputs):
    """A general head and a constrained general head boundary condition at
    the same node (5, layer 1) are refused."""
    m = inputs.model("ghb_and_cghb")
    gw.add_general_head_bc(m, [(5, 1, 0, 300.0, 1.0)])
    gw.add_constrained_general_head_bc(m, [(5, 1, 0, 300.0, 1.0, 250.0, 0, 1000.0)])
    inputs.library_fatal(m, "A combination of General Head and Constrained General Head boundary conditions")


def test_well_outside_model(inputs):
    """A well (the element pumps rewritten as wells) placed far outside the
    model area is refused."""
    m = inputs.model("well_outside")
    gw.elem_pumps_to_wells(m)
    wells = m.sim / gw.WELLS
    inputs.edit(wells, r"^(\s*73\s+)\S+(\s+\S+\s+\S+\s+\S+\s+\S+\s*)$", r"\g<1>9000000.0\2")
    inputs.library_fatal(m, "Well 73 is outside the model domain!")


def test_interbeds_thicker_than_aquifer(inputs):
    """Subsidence v5.0 with 20 interbeds of 10 ft: 200 ft of interbeds in the
    100 ft second layer is refused (one 10 ft interbed would pass)."""
    m = inputs.model("interbeds_thicker")
    gw.convert_subsidence(m, "5.0", interbed_dz="1.0", kv="1.0", neq="20.0")
    inputs.library_fatal(m, "and layer 2 is less than interbed thickness!")


def test_hydrograph_outside_model(inputs):
    """A groundwater hydrograph at x-y coordinates far outside the model area
    (hydrograph 1, type 0) is refused."""
    m = inputs.model("hyd_outside")
    inputs.edit(m.sim / "GW" / "GW_MAIN.dat", r"^(\s*1\s+0\s+1\s+)574000\.0", r"\g<1>9000000.0")
    inputs.library_fatal(m, "Groundwater hydrograph ID 1 is not in the model domain!")
