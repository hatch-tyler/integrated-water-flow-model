"""Time series data file input errors: the supply adjustment and irrigation
fraction files (SupplyAdjustment.f90, Class_IrigFracFile.f90), and the
generic text and DSS time series readers (Class_AsciiFileType.f90,
TSDFileHandler.f90, Class_DSSFileType.f90) through Diversions.dat,
BoundTSD.dat, IrigFrac.dat and Precip.dat.

SupplyAdjust.dat and IrigFrac.dat hold one record (09/30/2500_24:00: codes
10 01 00, fractions 0.0 1.0); Diversions.dat is monthly with year 4000;
BoundTSD.dat has yearly rows from 09/30/1991; Precip.dat reads two DSS
pathnames. Each case must stop the run with a fatal message naming the
problem.
"""
import pytest

# (file under Simulation, pattern, replacement, phrase of the fatal message)
CASES = {
    "supply_adjust_both_ag_and_urban": ("SupplyAdjust.dat", r"^(\s*09/30/2500_24:00\s+)10", r"\g<1>11",
                                        "Column 1 of Supply Adjustment Specifications Data File indicates "
                                        "that a water supply will be adjusted to meet both agricultural and urban"),
    "supply_adjust_unknown_code": ("SupplyAdjust.dat", r"^(\s*09/30/2500_24:00\s+10\s+01\s+)00", r"\g<1>21",
                                   "Supply Adjustment Specifications Data File"),
    "supply_adjust_missing_column": ("SupplyAdjust.dat", r"^(\s*09/30/2500_24:00\s+10\s+01)\s+00", r"\1",
                                     "Error in reading real data from file"),
    "irig_frac_not_zero_or_one": ("IrigFrac.dat", r"^(\s*09/30/2500_24:00\s+)0\.0", r"\g<1>0.5",
                                  "Column 1 of the Irrigation Fractions Data File indicates that a water "
                                  "supply is serving both agricultural and urban water demands."),
    "irig_frac_missing_column": ("IrigFrac.dat", r"^(\s*09/30/2500_24:00\s+0\.0)\s+1\.0", r"\1",
                                 "Error in reading real data from file"),
    "data_ends_before_simulation": ("IrigFrac.dat", r"09/30/2500_24:00", "09/30/1989_24:00",
                                    "End-of-file is reached in file"),
    "row_missing_column": ("Stream/Diversions.dat", r"^(10/31/4000_24:00(\s+\S+){5})\s+\S+", r"\1",
                           "It appears there is not enough number of data columns in file"),
    "dates_out_of_order": ("GW/BoundTSD.dat", r"^(\s*)09/30/1991_24:00", r"\g<1>09/30/1993_24:00",
                           "Error in computing data interval for file"),
    "not_a_time_stamp": ("GW/BoundTSD.dat", r"^(\s*)09/30/1991_24:00", r"\g<1>1991-09-30",
                         "timeseries boundary conditions data file is not properly time-stamped"),
    "time_stamp_with_letter": ("GW/BoundTSD.dat", r"^(\s*)09/30/1991_24:00", r"\g<1>09/3x/1991_24:00",
                               "is not properly time-stamped"),
}

XFAIL = {
}


@pytest.mark.parametrize("case", [pytest.param(c, marks=XFAIL[c]) if c in XFAIL else c
                                  for c in sorted(CASES)])
def test_time_series_input(inputs, case):
    """Supply adjustment codes other than 00, 10 and 01, irrigation fractions
    other than 0 and 1, rows with too few columns, data that ends before the
    simulation starts, dates out of order and malformed time stamps each stop
    the run with their message."""
    path, pattern, repl, phrase = CASES[case]
    m = inputs.model(case)
    inputs.edit(m.sim / path, pattern, repl)
    inputs.library_fatal(m, phrase)


def test_dss_pathname_not_in_file(inputs):
    """A precipitation DSS pathname that is not in the DSS file must stop the
    run with a message naming it (the run is given 60 s, it loads in ~1 s)."""
    m = inputs.model("dss_missing_path")
    inputs.edit(m.sim / "Precip.dat", r"GAGE1/PRECIP", "GAGE9/PRECIP")
    inputs.library_fatal(m, "GAGE9", timeout=60)
