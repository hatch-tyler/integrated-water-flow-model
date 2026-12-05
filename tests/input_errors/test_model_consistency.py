"""Simulation main files whose components don't fit together
(Package_Model.f90 CheckModelConsistency): each must stop the run with the
message naming what is missing.

- The SampleModel simulates lakes and a root zone, which need precipitation
  and evapotranspiration data: a blank precipitation (10) or ET (11) file name.
  The lake component checks its data columns first (Class_BaseAppLake
  CheckTSDataPointers), so it is the one that stops the run.
- Its element pumping delivers water to elements, which needs the root zone
  and irrigation fractions: a blank root zone (5) or irrigation fractions (8)
  file name.
"""
import pytest

CASES = {
    "no_precip": (r"^(\s*)Precip\.dat(\s+/10:)",
                  "is greater than the available data columns in the Precipitation Data file!"),
    "no_et": (r"^(\s*)ET\.dat(\s+/11:)",
              "is greater than the available data columns in the Evapotranspiration Data file!"),
    "no_rootzone": (r"^(\s*)RootZone\\RootZone_MAIN\.dat(\s+/ 5:)",
                    "Root zone component must be defined when pumping is defined and goes to model domain!"),
    "no_irigfrac": (r"^(\s*)IrigFrac\.dat(\s+/ 8:)",
                    "Irrigation fractions data file must be specified when pumping is delivered within the "
                    "model domain."),
}


@pytest.mark.parametrize("case", list(CASES))
def test_inconsistent_components_stop_the_run(inputs, case):
    pattern, phrase = CASES[case]
    m = inputs.model(f"consistency_{case}")
    inputs.edit(m.main, pattern, r"\g<1>          \2")
    inputs.library_fatal(m, phrase)
