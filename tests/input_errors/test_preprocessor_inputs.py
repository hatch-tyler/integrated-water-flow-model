"""Pre-processor input errors: nodes, elements, stratigraphy, stream and lake
configuration (Preprocessor/*.dat).

Each case breaks one line of a SampleModel pre-processor file; PreProcessor
must exit with status 1 and log a fatal message naming the problem
(Class_AppGrid.f90, Class_Grid.f90, Class_Stratigraphy.f90,
Class_AppStream_v40.f90, Class_StrmReach.f90, Class_AppLake_v40.f90).
The library reads the same files when it loads a model, so a few cases are
also run through it.
"""
import pytest

# (file, pattern, replacement, phrase of the fatal message)
NODE_ELEMENT_STRATA = {
    # NodeXY.dat: node 2 at 552000 4400000
    "node_id_repeated": ("NodeXY.dat", r"^(\s*)2(\s+552000\.0\s+4400000\.0)", r"\g<1>1\2",
                         "Node ID 1 is defined more than once!"),
    "nodes_same_coordinates": ("NodeXY.dat", r"^(\s*2\s+)552000\.0", r"\g<1>550000.0",
                               "Nodes 2 and 1 have the same coordinates!"),
    # Element.dat: element 2 = nodes 2 3 24 23, subregion 1
    "element_id_repeated": ("Element.dat", r"^(\s*)2(\s+2\s+3\s+24\s+23\s+1\s*)$", r"\g<1>1\2",
                            "Element ID 1 is defined more than once!"),
    "element_unknown_node": ("Element.dat", r"^(\s*2\s+2\s+3\s+)24", r"\g<1>9999",
                             "Node ID 9999 listed for element 2 is not in the model!"),
    "element_repeated_node": ("Element.dat", r"^(\s*2\s+2\s+3\s+)24", r"\g<1>3",
                              "Repeating node numbers at element 2!"),
    "element_subregion_zero": ("Element.dat", r"^(\s*2\s+2\s+3\s+24\s+23\s+)1", r"\g<1>0",
                               "Subregion numbers should be greater than zero!"),
    "element_subregion_without_name": ("Element.dat", r"^(\s*2\s+2\s+3\s+24\s+23\s+)1", r"\g<1>3",
                                       "Number of subregion names listed in Element Configuration File is "
                                       "different than the unique subregion IDs specified for elements!"),
    "element_clockwise": ("Element.dat", r"^(\s*2\s+)2(\s+)3(\s+)24(\s+)23", r"\g<1>2\g<2>23\g<3>24\g<4>3",
                          "Element 2 is not convex"),
    "element_not_convex": ("Element.dat", r"^(\s*2\s+)2(\s+)3(\s+)24(\s+)23", r"\g<1>2\g<2>3\g<3>23\g<4>24",
                           "Element 2 is not convex"),
    # element 2 spread over elements 1 and 2 (1 3 24 22): node 2, on the model boundary, is in it
    "elements_overlap": ("Element.dat", r"^(\s*2\s+)2(\s+)3(\s+)24(\s+)23", r"\g<1>1\g<2>3\g<3>24\g<4>22",
                         "Elements with the following node(s) are overlapping with other elements: 2"),
    # Strata.dat: node 1 = GSE 500, aquitard 0, aquifer 500, aquitard 10, aquifer 100
    "strata_negative_thickness": ("Strata.dat", r"^(\s*1\s+500\.0\s+0\.0\s+)500\.0", r"\g<1>-500.0",
                                  "Aquifer thickness cannot be less than zero! Node = 1"),
    "strata_unknown_node": ("Strata.dat", r"^(\s*)1(\s+500\.0\s+0\.0\s+500\.0)", r"\g<1>9999\2",
                            "Node ID 9999 listed for stratigraphy data is not in the model!"),
    "strata_node_repeated": ("Strata.dat", r"^(\s*)2(\s+500\.0\s+0\.0\s+500\.0)", r"\g<1>1\2",
                             "Node ID 1 is listed more than once for stratigraphy data!"),
}

STREAM = {
    # Stream.dat: reaches 1 (nodes 1-10, to lake 1), 2 (11-16, to node 17), 3 (17-23, outflow)
    "stream_unknown_gw_node": (r"^(\s*1\s+)433\s*$", r"\g<1>9999\n",
                               "Groundwater node 9999 listed in stream reach 1"),
    "stream_node_repeated": (r"^(\s*)2(\s+412\s*)$", r"\g<1>1\2",
                             "Stream node ID 1 is used more than once!"),
    "stream_reach_repeated": (r"^(\s*)3(\s+7\s+0\s+Reach3)", r"\g<1>2\2",
                              "Stream reach ID 2 is used more than once!"),
    "reach_outflows_into_itself": (r"^(\s*2\s+6\s+)17", r"\g<1>11",
                                   "Stream reach 2 (Reach2"),
    "reach_outflow_unknown_node": (r"^(\s*2\s+6\s+)17", r"\g<1>99",
                                   "Outflow stream node 99 for reach 2"),
    "reach_outflow_unknown_lake": (r"^(\s*1\s+10\s+)-1", r"\g<1>-2",
                                   "Lake 2 that receives flow from stream node 10 is not in the model!"),
    "reach_network_circular": (r"^(\s*1\s+10\s+)-1", r"\g<1>11",     # with reach 3 -> node 1 (below)
                               "Cannot find the most downstream reach(es)."),
    "rating_table_one_point": (r"^(\s*)5(\s+/\s*NRTB)", r"\g<1>1\2",
                               "Number of data points in stream rating tables should be greater than 1!"),
    "rating_table_time_unit": (r"^(\s*)1min(\s+/\s*TUNIT)", r"\g<1>1fortnight\2",
                               "Time unit for the stream rating tables"),
    "rating_table_unknown_node": (r"^(\s*)1(\s+300\.0\s+0\.0\s+0\.00)", r"\g<1>99\2",
                                  "Stream node ID 99 listed for stream rating tables is not in the model!"),
    "rating_table_repeated_node": (r"^(\s*)2(\s+298\.0\s+0\.0\s+0\.00)", r"\g<1>1\2",
                                   "Stream node ID 1 has been assigned rating tables more than once!"),
    "rating_table_depth_not_increasing": (r"^(\s*1\s+300\.0\s+)0\.0", r"\g<1>3.0",
                                          "The flow depths specified in the rating table for stream node 1 "
                                          "must monotonically increase!"),
    "stream_bed_below_aquifer": (r"^(\s*1\s+)300\.0", r"\g<1>-500.0",
                                 "Aquifer bottom elevation at a stream node should be less than or equal "
                                 "to the stream bed elevation!"),
}

LAKE = {
    # Lake.dat: lake 1, outflow type 1 (stream node) to node 11, 10 elements starting with 169
    "lake_unknown_element": (r"^(\s*1\s+1\s+11\s+10\s+)169", r"\g<1>9999",
                             "One or more elements listed for lake 1 are not in the model!"),
    "lake_outflow_type": (r"^(\s*1\s+)1(\s+11\s+10\s+169)", r"\g<1>9\2",
                          "Outflow destination type for lake 1 is not recognized!"),
    "lake_outflow_into_itself": (r"^(\s*1\s+)1(\s+)11(\s+10\s+169)", r"\g<1>3\g<2>1\3",
                                 "Outflow from lake 1 cannot flow into itself!"),
    "lake_outflow_unknown_lake": (r"^(\s*1\s+)1(\s+)11(\s+10\s+169)", r"\g<1>3\g<2>2\3",
                                  "Lake 2 as outflow destination for lake 1 is not in the model!"),
    "lake_outflow_unknown_stream_node": (r"^(\s*1\s+1\s+)11(\s+10\s+169)", r"\g<1>99\2",
                                         "Stream node 99 that receives flow from lake 1 is not in the model!"),
}

XFAIL = {
}


def _cases(table):
    return [pytest.param(k, marks=XFAIL[k]) if k in XFAIL else k for k in sorted(table)]


def _break(inputs, name, path, pattern, repl):
    m = inputs.model(name)
    inputs.edit(m.pp / path, pattern, repl)
    return m


@pytest.mark.parametrize("case", _cases(NODE_ELEMENT_STRATA))
def test_grid_and_stratigraphy(inputs, case):
    """A repeated or unknown node/element ID, nodes at the same place, a
    repeated vertex, a bad subregion, an element with clockwise or crossing
    vertices (both reported as not convex), and a negative aquifer thickness,
    unknown or repeated node in the stratigraphy: each stops PreProcessor with
    its message."""
    path, pattern, repl, phrase = NODE_ELEMENT_STRATA[case]
    m = _break(inputs, case, path, pattern, repl)
    inputs.preprocessor_fatal(m, phrase)


@pytest.mark.parametrize("case", _cases(STREAM))
def test_stream_configuration(inputs, case):
    """Stream configuration errors (Stream.dat): unknown groundwater node,
    repeated stream node or reach ID, a reach flowing into itself, to an
    unknown stream node or lake, a network without an outlet, and bad rating
    tables (one point, unknown time unit, unknown or repeated node, depths not
    increasing, stream bed below the aquifer bottom)."""
    pattern, repl, phrase = STREAM[case]
    m = _break(inputs, case, "Stream.dat", pattern, repl)
    if case == "reach_network_circular":     # and reach 3 into node 1: no outlet
        inputs.edit(m.pp / "Stream.dat", r"^(\s*3\s+7\s+)0(\s+Reach3)", r"\g<1>1\2")
    inputs.preprocessor_fatal(m, phrase)


@pytest.mark.parametrize("case", _cases(LAKE))
def test_lake_configuration(inputs, case):
    """Lake configuration errors (Lake.dat): an unknown lake element, an
    unknown outflow destination type, a lake flowing into itself, into an
    unknown lake or into an unknown stream node."""
    pattern, repl, phrase = LAKE[case]
    m = _break(inputs, case, "Lake.dat", pattern, repl)
    inputs.preprocessor_fatal(m, phrase)


@pytest.mark.parametrize("case", [
    "element_unknown_node",
    "element_not_convex",
    "element_id_repeated",
    "strata_negative_thickness",
    "stream_unknown_gw_node",
    "lake_unknown_element",
    # the remaining grid and stratigraphy errors through the library too
    "node_id_repeated",
    "nodes_same_coordinates",
    "element_repeated_node",
    "element_subregion_zero",
    "element_subregion_without_name",
    "element_clockwise",
    "elements_overlap",
    "strata_unknown_node",
    "strata_node_repeated",
])
def test_library_reads_preprocessor_errors(inputs, case):
    """The library loads a model from the pre-processor input files: the same
    errors stop it with the same message (and must not crash the caller)."""
    table = {**NODE_ELEMENT_STRATA,
             **{k: ("Stream.dat",) + v for k, v in STREAM.items()},
             **{k: ("Lake.dat",) + v for k, v in LAKE.items()}}
    path, pattern, repl, phrase = table[case]
    m = _break(inputs, "lib_" + case, path, pattern, repl)
    inputs.library_fatal(m, phrase)


def test_preprocessor_exit_status(inputs):
    """After a fatal input error (an element vertex that is not a node)
    PreProcessor must exit with status 1, as Simulation does, so scripts can
    tell a failed run (CLAUDE.md, Runtime)."""
    path, pattern, repl, phrase = NODE_ELEMENT_STRATA["element_unknown_node"]
    m = _break(inputs, "pp_exit_status", path, pattern, repl)
    inputs.preprocessor_fatal(m, phrase, status=True)
