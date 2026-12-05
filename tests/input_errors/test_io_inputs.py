"""File input and output errors of the generic file layer (IOInterface_Local.f90
New, Class_AsciiFileType.f90, Class_DSSFileType.f90, Class_HDF5FileType.f90,
TSDFileHandler.f90) and the time stamps of time series files
(TimeSeriesUtilities.f90 IsTimeStampValid).

A file name whose extension IWFM doesn't know, a DSS input file that doesn't
exist, output files in a folder that doesn't exist, two outputs written to the
same file, a diversion data column 0, a year-4000 file that can't supply the
simulation date and time stamps that are not calendar dates (02/30) each stop
the run with a message naming the problem. So do a surface flow destination
that is not an integer pair and diversion and bypass specification lines with
a word where a number belongs or too few numbers (these used to end the
program with a Fortran run-time error).

A time stamp is valid only if it is a calendar date: the first row of a file
(IsTimeStampValid) and any row read later (Class_AsciiFileType.f90
GetTimeStamp) are checked, and the main file's BDT too; 02/30 used to stop
the program from the date conversion with a message that named neither the
date nor the file.
"""
import re

import pytest

import iwfm_harness as h


def _set(rel, tag, value):
    return lambda inputs, m: h.set_tagged_value(m.sim / rel, tag, value)


def _edit(rel, pattern, repl):
    return lambda inputs, m: inputs.edit(m.sim / rel, pattern, repl)


def keep_rows(rel, n):
    """Keep only the first n time-stamped rows of a time series file."""
    def setup(inputs, m):
        lines = h._read(m.sim / rel)
        rows = [i for i in h._data_lines(lines) if re.match(r"\s*\d\d/\d\d/\d{4}_", lines[i])]
        drop = set(rows[n:])
        h._write(m.sim / rel, [ln for i, ln in enumerate(lines) if i not in drop])
    return setup


GW = "GW/GW_MAIN.dat"
CASES = {
    # (set-up, phrase of the fatal message)
    "unknown_extension": (_set(GW, "GWHYDOUTFL", r"..\Results\GWHyd.xyz"),
                          "File type XYZ is not a recognized type for groundwater hydrograph output!"),
    "dss_input_missing": (_set("Precip.dat", "DSSFL", "NoSuch.dss"),
                          "NoSuch.dss does not exist for data retrieval!"),
    "dss_output_no_folder": (_set(GW, "GWHYDOUTFL", r"..\NoFolder\GWHyd.dss"),
                             r"NoFolder\GWHyd.dss!"),
    "hdf_output_no_folder": (_set(GW, "GWBUDFL", r"..\NoFolder\GW.hdf"),
                             "Error in opening HDF5 file"),
    "text_output_twice": (_set(GW, "GWHYDOUTFL", r"..\Results\StrmHyd.out"),
                          r"StrmHyd.out is already open!"),
    "hdf_output_twice": (_set(GW, "ZBUDFL", r"..\Results\GW.hdf"),
                         r"GW.hdf has already been opened!"),
    "diversion_column_0": (_edit("Stream/DiverSpecs.dat", r"^(\s*1\s+9\s+0\s+0\.0\s+)1(\s+0\.01)", r"\g<1>0\2"),
                           "Data column number 0 does not exist in time-series diversions file!"),
    "year4000_date_not_in_file": (keep_rows("Stream/Diversions.dat", 1),
                                  "Simulation date cannot be located in file"),
    "first_time_stamp_not_a_date": (_edit("GW/BoundTSD.dat", r"^(\s*)09/30/1991_24:00", r"\g<1>02/30/1991_24:00"),
                                    "timeseries boundary conditions data file is not properly time-stamped"),
    "time_stamp_month_13": (_edit("GW/BoundTSD.dat", r"^(\s*)09/30/1991_24:00", r"\g<1>13/30/1991_24:00"),
                            "timeseries boundary conditions data file is not properly time-stamped"),
    "later_time_stamp_not_a_date": (_edit("Stream/Diversions.dat", r"^(\s*)03/31/4000_24:00", r"\g<1>03/32/4000_24:00"),
                                    "Error in time stamp in file"),
    "destination_not_a_pair": (_edit("RootZone/SurfaceFlowDest.dat", r"\(1,18\)", "1,18"),
                               "Can't find an integer pair in"),
    # specification lines read number by number from a string (GeneralUtilities.f90
    # GetRealArrayDataFromString, GetIntArrayDataFromString)
    "diversion_spec_not_a_number": (_edit("Stream/DiverSpecs.dat", r"^(\s*1\s+9\s+0\s+0\.0\s+1\s+)0\.01", r"\g<1>x.01"),
                                    "Error in data entry for diversion specifications number 1!"),
    "bypass_spec_too_few_numbers": (_edit("Stream/BypassSpecs.dat", r"^(\s*1\s+13\s+0\s+0\s+6)\s+0\.0\s+0\.0\s+Bypass1",
                                          r"\1"),
                                    "Error in data entry for by-pass number 1!"),
    "begin_date_not_a_date": (lambda inputs, m: m.set_main("BDT", "02/30/1990_24:00"),
                              # not a time stamp, so BDT is taken as a number (time not tracked), which it isn't
                              "Simulation_Daily_MAIN.IN at or around line"),
}


@pytest.mark.parametrize("case", sorted(CASES))
def test_file_input(inputs, case):
    setup, phrase = CASES[case]
    m = inputs.model(case)
    setup(inputs, m)
    inputs.library_fatal(m, phrase)
