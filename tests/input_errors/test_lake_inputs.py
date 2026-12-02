"""Lake component input errors in the simulation lake file
(Simulation/Lake/Lake_MAIN.dat, v4.0: Class_AppLake_v40.f90,
Class_BaseAppLake.f90, Class_Lake.f90).

Lake_MAIN.dat has one parameter row (ID CLAKE DLAKE ICHLMAX ICETLK ICPCPLK
NAME: 1 2.0 1.0 1 7 2 Lake1) and one initial elevation row (1 280.0).
"""
import pytest

PARAMS = r"^(\s*)1(\s+2\.0\s+1\.0\s+)1(\s+)7(\s+)2(\s+Lake1)"

CASES = {
    "parameters_unknown_lake": (PARAMS, r"\g<1>5\g<2>1\g<3>7\g<4>2\5",
                                "Lake ID 5 listed for lake parameters is not recognized!"),
    "max_elevation_column_missing": (PARAMS, r"\g<1>1\g<2>3\g<3>7\g<4>2\5",
                                     "Maximum lake elevation data column for lake 1 is greater than the "
                                     "available data columns in the Maximum Lake Elevations Data File!"),
    "et_column_missing": (PARAMS, r"\g<1>1\g<2>1\g<3>9\g<4>2\5",
                          "Evapotranspiration data column for lake 1 is greater than the available data "
                          "columns in the Evapotranspiration Data file!"),
    "precip_column_missing": (PARAMS, r"\g<1>1\g<2>1\g<3>7\g<4>9\5",
                              "Precipitation data column for lake 1 is greater than the available data "
                              "columns in the Precipitation Data file!"),
    "initial_elevation_unknown_lake": (r"^(\s*)1(\s+280\.0)", r"\g<1>5\2",
                                       "Lake ID 5 listed for inital lake elevation is not recognized!"),
    "initial_elevation_below_ground": (r"^(\s*1\s+)280\.0", r"\g<1>0.0",
                                       "Initial lake elevation for lake 1 is lower than the lowest ground "
                                       "surface elevation!"),
}

XFAIL = {}


@pytest.mark.parametrize("case", [pytest.param(c, marks=XFAIL[c]) if c in XFAIL else c
                                  for c in sorted(CASES)])
def test_lake_input(inputs, case):
    """Lake parameters for an unknown lake, data columns beyond the maximum
    lake elevation, ET or precipitation files, and initial elevations for an
    unknown lake or below the lake bottom each stop the run with their
    message."""
    pattern, repl, phrase = CASES[case]
    m = inputs.model(case)
    inputs.edit(m.sim / "Lake" / "Lake_MAIN.dat", pattern, repl)
    inputs.library_fatal(m, phrase)
