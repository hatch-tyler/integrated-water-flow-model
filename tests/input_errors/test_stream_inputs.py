"""Stream component input errors in the simulation files (Simulation/Stream):
diversion specifications (Class_Diversion.f90, Class_LossDestination.f90),
bypass specifications (Class_Bypass.f90), stream inflows
(Class_StrmInflow.f90) and negative time series values.

Each case breaks one line of a SampleModel stream file; loading or running
the model through the library must stop with a fatal message naming the
problem.
"""
import pytest

# DiverSpecs.dat rows: ID IRDV ICDVMAX FDVMAX ICOLRL FRACRL ICOLNL FRACNL ICOLSL FRACSL
#                      TYPDSTDL DSTDL ICOLDL FRACDL ICFSIRIG ICADJ NAME
# diversion 1 at stream node 9 (to subregion 2), 3 at node 12 (to subregion 1),
# 5 from outside (to element group 1); element group 1 = 50 elements from 211;
# recharge zones: diversion 1 -> elements 251, 270
# BypassSpecs.dat rows: ID IA TYPDST DST IDIVC DIVRL DIVNL NAME
# bypass 1 at node 13 (to outside), 2 at node 17 to stream node 22 (4-point rating table)
CASES = {
    "diversion_unknown_stream_node": ("DiverSpecs.dat", r"^(\s*1\s+)9(\s+0\s+0\.0)", r"\g<1>99\2",
                                      "Stream node 99 where diversion 1 is originating from is not in the model!"),
    "diversion_id_repeated": ("DiverSpecs.dat", r"^(\s*)2(\s+12\s+0\s+0\.0\s+2\s)", r"\g<1>1\2",
                              "Diversion ID 1 is used more than once!"),
    "diversion_destination_type": ("DiverSpecs.dat", r"^(\s*3(?:\s+\S+){9}\s+)4", r"\g<1>9",
                                   "Destination type for diversion 3 is not recognized!"),
    "diversion_unknown_subregion": ("DiverSpecs.dat", r"^(\s*3(?:\s+\S+){10}\s+)1", r"\g<1>9",
                                    "Subregion 9 that receives water from diversion 3 is not in the model!"),
    "diversion_unknown_element_group": ("DiverSpecs.dat", r"^(\s*5(?:\s+\S+){10}\s+)1", r"\g<1>5",
                                        "Element group number 5 to which diversion 5 is delivered is not defined!"),
    "diversion_group_unknown_element": ("DiverSpecs.dat", r"^(\s*1\s+50\s+)211", r"\g<1>9999",
                                        "One or more elements listed in element group ID 1 listed for "
                                        "diversion destinations are not in the model!"),
    "recharge_zone_unknown_element": ("DiverSpecs.dat", r"^(\s*1\s+2\s+)251(\s+1\.0)", r"\g<1>9999\2",
                                      "Destination 9999 for"),
    "recharge_zone_unknown_diversion": ("DiverSpecs.dat", r"^(\s*)1(\s+2\s+251\s+1\.0)", r"\g<1>9\2",
                                        "Diversion ID 9 listed for"),
    "diversion_column_missing": ("DiverSpecs.dat", r"^(\s*1\s+9\s+0\s+0\.0\s+)1", r"\g<1>9",
                                 "There are not enough data columns in"),
    "bypass_unknown_export_node": ("BypassSpecs.dat", r"^(\s*2\s+)17(\s+1\s+22)", r"\g<1>99\2",
                                   "For bypass ID 2, stream node number (99) where the bypass originates "
                                   "from is not in the model!"),
    "bypass_destination_type": ("BypassSpecs.dat", r"^(\s*2\s+17\s+)1(\s+22)", r"\g<1>9\2",
                                "Destination type for bypass number 2 is not recognized!"),
    "bypass_unknown_destination_node": ("BypassSpecs.dat", r"^(\s*2\s+17\s+1\s+)22", r"\g<1>99",
                                        "Stream node 99 that receives water from bypass 2 is not in the model!"),
    "bypass_to_upstream_node": ("BypassSpecs.dat", r"^(\s*2\s+)17(\s+1\s+)22", r"\g<1>22\g<2>17",
                                "Exporting stream node for by-pass 2 must be upstream from the receiving node!"),
    "bypass_id_repeated": ("BypassSpecs.dat", r"^(\s*)2(\s+17\s+1\s+22)", r"\g<1>1\2",
                           "Bypass ID 1 is used more than once!"),
    "bypasses_at_one_node": ("BypassSpecs.dat", r"^(\s*2\s+)17(\s+1\s+22)", r"\g<1>13\2",
                             "There are multiple bypassses defined at stream node 13."),
    "bypass_unknown_lake": ("BypassSpecs.dat", r"^(\s*2\s+17\s+)1(\s+)22", r"\g<1>3\g<2>2",
                            "Lake 2 that receives water from bypass 2 is not in the model!"),
    # StreamInflow.dat: column 1 -> stream node 1, 1000 cfs throughout
    "inflow_unknown_stream_node": ("StreamInflow.dat", r"^(\s*1\s+)1\s*$", r"\g<1>99\n",
                                   "Stream node ID 99 listed as receiving stream inflow is not in the model!"),
    "negative_inflow": ("StreamInflow.dat", r"^(\s*09/30/2100_24:00\s+)1000\.0", r"\g<1>-1000.0",
                        "Stream inflows cannot be less than zero."),
    # Diversions.dat (monthly, year 4000): October row
    "negative_diversion": ("Diversions.dat", r"^(10/31/4000_24:00\s+)3\.0", r"\g<1>-3.0",
                           "One or more diversions are less than zero."),
}


@pytest.mark.parametrize("case", sorted(CASES))
def test_stream_input(inputs, case):
    """Diversions from an unknown stream node, a repeated diversion or bypass
    ID, unknown destination types, subregions, element groups, elements,
    stream nodes and lakes, a bypass that flows upstream or shares its
    exporting node, a diversion data column beyond Diversions.dat, an inflow
    at an unknown node, and negative inflows or diversions each stop the run
    with their message."""
    path, pattern, repl, phrase = CASES[case]
    m = inputs.model(case)
    inputs.edit(m.sim / "Stream" / path, pattern, repl)
    inputs.library_fatal(m, phrase)
