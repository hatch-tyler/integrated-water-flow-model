"""Simulation main file input errors (Simulation_Daily_MAIN.IN, read by
Package_Model.f90 SIM_ReadMainControlData, then Package_Matrix.f90 SetSolver
and SupplyAdjustment.f90).

Each case sets one entry of the main file to a bad value; both the library
and the Simulation executable must stop with a fatal message naming the
problem (the executable with exit status 1).
"""
import pytest

# (tag, bad value, phrase of the fatal message)
CASES = {
    "edt_before_bdt": ("EDT", "09/01/1990_24:00",
                       "Simulation ending date and time (09/01/1990_24:00) must be later than the "
                       "simulation beginning date and time (09/30/1990_24:00)!"),
    "edt_malformed": ("EDT", "10/03/90",
                      "Simulation ending time should be in MM/DD/YYYY_hh:mm format!"),
    "unitt_unknown": ("UNITT", "1FORTNIGHT", "UNITT is not a recognized time step"),
    "restart_unknown": ("RESTART", "5", "Invalid value for RESTART"),
    "msolve_unknown": ("MSOLVE", "7", "Solver ID 7 is not recognized!"),
    "koptdv_unknown": ("KOPTDV", "12",
                       "Supply adjustment flag to adjust pumping, diversions or both is not recognized!"),
    "stopcsp_above_one": ("STOPCSP", "2.0", "Supply adjustment tolerance must be a value between 0 and 1"),
    "mxitersp_zero": ("MXITERSP", "0",
                      "Maximum supply adjustment iteration number must be greater than zero!"),
}


def _model(inputs, case, via):
    tag, value, phrase = CASES[case]
    m = inputs.model(f"{case}_{via}")
    m.set_main(tag, value)
    return m, phrase


@pytest.mark.parametrize("via", ["library", "exe"])
@pytest.mark.parametrize("case", [c if c == "msolve_unknown" else c
                                  for c in sorted(CASES)])
def test_main_control_data(inputs, case, via):
    """EDT before BDT or not a time stamp, an unknown time step (UNITT),
    restart option, solver (MSOLVE) or supply adjustment flag (KOPTDV), a
    supply adjustment tolerance above 1 and a zero maximum number of supply
    adjustment iterations each stop the run with their message."""
    m, phrase = _model(inputs, case, via)
    if via == "library":
        inputs.library_fatal(m, phrase)
    else:
        inputs.simulation_fatal(m, phrase)


def test_sor_relaxation_out_of_range(inputs):
    """The SOR solver (MSOLVE 1) needs a relaxation factor between 1 and 2:
    RELAX 3.0 stops the run."""
    m = inputs.model("sor_relax")
    m.set_main("MSOLVE", "1")
    m.set_main("RELAX", "3.0")
    inputs.library_fatal(m, "Relaxation parameter for SOR matrix solver must be between 1.0 and 2.0!")


def test_missing_groundwater_main_file_name(inputs):
    """The groundwater component is required: a blank GW main file name in
    the simulation main file stops the run."""
    m = inputs.model("no_gw_file")
    inputs.edit(m.main, r"^(\s*)GW\\GW_MAIN\.dat(\s+/\s*2:)", r"\g<1>             \2")
    inputs.library_fatal(m, "Groundwater component main data file name must be specified!")


def test_component_file_not_found(inputs):
    """A component main file that does not exist (the stream main file here)
    stops the run with a message naming the file."""
    m = inputs.model("strm_file_missing")
    inputs.edit(m.main, r"Stream\\Stream_MAIN\.dat", r"Stream\\NoSuchFile.dat")
    inputs.library_fatal(m, "NoSuchFile.dat")


def test_bdt_not_a_time_stamp(inputs):
    """A BDT that is neither a time stamp nor a number ('1990-09-30') must be
    refused with a fatal message, not crash the library's caller."""
    m = inputs.model("bdt_malformed")
    m.set_main("BDT", "1990-09-30")
    inputs.library_fatal(m, "")
