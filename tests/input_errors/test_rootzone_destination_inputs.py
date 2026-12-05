"""Root zone v4.12 surface flow destination file and land use area scaling
factor output errors (RootZone_v412.f90 RootZone_v412_ReadTSData,
Util_RootZone_v41.f90 LUAreaScaleFactorOutFile_New).

The SampleModel's SurfaceFlowDest.dat names two stream nodes, '(1,18)' and
'(1,6)'; each case replaces the first with a destination the model does not
have (a lake or an element not in the model, a destination type that does not
exist), or names a land use area scaling factor output file that is not a
text file. The run must stop with a fatal message naming the problem.
"""
import pytest

CASES = {
    "lake_not_in_model": ("SurfaceFlowDest.dat", r"\(1,18\)", "(3,99)",
                          "Lake ID 99 listed in the Surface Flow Destination file in the Root Zone component "
                          "is not in the model!"),
    "element_not_in_model": ("SurfaceFlowDest.dat", r"\(1,18\)", "(5,9999)",
                             "Element ID 9999 listed the Surface Flow Destination file in the Root Zone "
                             "component is not in the model!"),
    "unknown_destination_type": ("SurfaceFlowDest.dat", r"\(1,18\)", "(7,1)",
                                 "Surface flow destination type '7' listed in the Surface Flow Destination file "
                                 "in the Root Zone component is not recognized!"),
    "area_scale_output_not_text": ("RootZone_MAIN.dat", r"^(\s*)(/\s*ARSCLFL)", r"\1..\\Results\\AreaScale.hdf   \2",
                                   "must be a text file!"),
}


@pytest.mark.parametrize("case", sorted(CASES))
def test_rootzone_destination_input(inputs, case):
    path, pattern, repl, phrase = CASES[case]
    m = inputs.model(case)
    inputs.edit(m.sim / "RootZone" / path, pattern, repl)
    text = inputs.library_fatal(m, phrase)
    if case == "area_scale_output_not_text":
        assert "Land Use Area Scaling Factors Output File" in text and "AreaScale.hdf" in text, text
