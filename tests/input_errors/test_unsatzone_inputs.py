"""Unsaturated zone input errors (Package_AppUnsatZone.f90): each broken
entry of Simulation/UnsatZone.dat (iwfm_harness.unsatzone) must stop the run
with a fatal message naming the problem."""
import pytest

from iwfm_harness import unsatzone as uz

CASES = {
    "time_unit": (lambda m: uz.set_entry(m, "TUNITZ", "1fortnight"),
                  "Time unit for unsaturated zone hydraulic conductivity is not valid!"),
    "parameters_unknown_element": (lambda m: uz.set_element_id(m, 1, 9999),
                                   "Element 9999 listed for unsaturated zone parameters is not in the model!"),
    "parameters_element_repeated": (lambda m: uz.set_element_id(m, 2, 1),
                                    "Element 1 specified for unsatuarted zone parameters is listed more than once!"),
    "porosity_zero": (lambda m: uz.set_parameters(m, 5, 2, 1, 0.0),
                      "Unsaturated zone porosity becomes less than zero at element 5, layer 2"),
    "conductivity_method": (lambda m: uz.set_parameters(m, 5, 1, 4, 7),
                            "Method to compute unsaturated hydraulic conductivity for unsaturated zone at element 5 "
                            "and layer 1 is not recognized!"),
    "initial_unknown_element": (lambda m: uz.set_initial_by_element(m, ["0.0", "0.0"], [9999] + list(range(2, 401))),
                                "Element 9999 listed for unsaturated zone initial conditions is not in the model!"),
    "initial_element_repeated": (lambda m: uz.set_initial_by_element(m, ["0.0", "0.0"], [1, 1] + list(range(3, 401))),
                                 "Element 1 specified for unsaturated zone initail conditions is listed more than "
                                 "once!"),
    "initial_above_porosity": (lambda m: uz.set_initial_by_element(m, ["0.0", "0.5"]),
                               "Initial unsaturated zone moisture content at element 1 and layer 2 is larger than the "
                               "total porosity!"),
    "initial_above_porosity_all": (lambda m: (uz.set_initial_by_element(m, ["0.5", "0.0"], [0])),
                                   "Initial unsaturated zone moisture content at element 1 and layer 1 is larger than "
                                   "the total porosity!"),
    "final_moisture_not_text": (lambda m: uz.set_entry(m, "UZFNFL", "..\\Results\\FinalUnsatZoneMoist.hdf"),
                                "End-of-simulation unsaturated zone moisture output file must be a text file!"),
}


@pytest.mark.parametrize("case", sorted(CASES))
def test_unsat_zone_input(inputs, case):
    edit, phrase = CASES[case]
    m = inputs.model(f"uz_{case}")
    edit(m)
    inputs.library_fatal(m, phrase)
