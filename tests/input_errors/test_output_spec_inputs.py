"""Output specification input errors: groundwater hydrograph specifications
(Class_BaseHydrograph.f90 HydrographList_New), the version line of a
component file (Class_Version.f90 ReadVersion) and a time series output file
that can't hold time series (TSDFileHandler.f90 PrepareTSDOutputFile).

GW_MAIN.dat lists 42 hydrographs ``ID IOUTHT LAYER [X Y | NODE] NAME``:
GWHyd1 at x-y (IOUTHT 0), GWHyd2 at node 412 (IOUTHT 1). A hydrograph line
that is not numbers where numbers belong, a pumping main file without its
'#4.0' version line and a hydrograph output file with the extension of a
Fortran binary file each stop the run with a message naming the problem.
A hydrograph output file left blank skips the hydrograph lines: the run goes
on and prints no groundwater hydrographs.
"""
import pytest

CASES = {
    # (file under Simulation, pattern, replacement, phrase of the fatal message)
    "hyd_layer_not_a_number": ("GW/GW_MAIN.dat", r"^(\s*2\s+1\s+)1(\s+412\s+GWHyd2)", r"\1x\2",
                               "Error in data entry for groundwater hydrograph specification 2!"),
    "hyd_y_not_a_number": ("GW/GW_MAIN.dat", r"^(\s*1\s+0\s+1\s+574000\.0\s+)4440000\.0", r"\1y",
                           "Error in data entry for groundwater hydrograph specification ID 1!"),
    "hyd_node_not_a_number": ("GW/GW_MAIN.dat", r"^(\s*2\s+1\s+1\s+)412(\s+GWHyd2)", r"\1n412\2",
                              "Error in data entry for groundwater hydrograph specification ID 2!"),
    "pumping_without_version": ("GW/Pump_MAIN.dat", r"^#4\.0", "4.0",
                                "Error in identifying the version number of the PUMPING component!"),
    "hydrographs_to_binary_file": ("GW/GW_MAIN.dat", r"GWHyd\.out(\s+/ GWHYDOUTFL)", r"GWHyd.bin\1",
                                   "Fortran binary files cannot be used for time series output!"),
}


@pytest.mark.parametrize("case", sorted(CASES))
def test_output_spec_input(inputs, case):
    path, pattern, repl, phrase = CASES[case]
    m = inputs.model(case)
    inputs.edit(m.sim / path, pattern, repl)
    inputs.library_fatal(m, phrase)


def test_blank_hydrograph_file_skips_the_hydrographs(inputs):
    """GWHYDOUTFL blank: the 42 hydrograph lines are read past and the run
    goes on without a groundwater hydrograph file."""
    m = inputs.model("hyd_file_blank")
    inputs.edit(m.sim / "GW" / "GW_MAIN.dat", r"^\s*\.\.\\Results\\GWHyd\.out(\s+/ GWHYDOUTFL)", r"    \1")
    run = m.run()
    assert run.n_steps == 3
    assert not (m.dir / "Results" / "GWHyd.out").exists()
    assert (m.dir / "Results" / "StrmHyd.out").exists()
