"""HEC-DSS time series input errors (Class_DSSFileType.f90
SetParameters_DSSInFile, heclib_compat.f90 ZGINTL).

Precip.dat reads two monthly pathnames from TSDATA_IN.DSS
(/SAMPLE_PROBLEM/GAGE1/PRECIP//1MON/PRECIPITATION/ and GAGE2). All the
pathnames of a file must have the same interval: a second pathname with any
other interval (each interval HEC-DSS knows, and one it doesn't) stops the run
with a message.
"""
import pytest

INTERVALS = ["1MIN", "2MIN", "3MIN", "4MIN", "5MIN", "6MIN", "10MIN", "12MIN", "15MIN", "20MIN",
             "30MIN", "1HOUR", "2HOUR", "3HOUR", "4HOUR", "6HOUR", "8HOUR", "12HOUR", "1DAY",
             "1WEEK", "1YEAR", "IR-MONTH"]


@pytest.mark.parametrize("interval", INTERVALS)
def test_pathnames_with_different_intervals(inputs, interval):
    m = inputs.model(f"dss_interval_{interval}")
    inputs.edit(m.sim / "Precip.dat", r"(GAGE2/PRECIP//)1MON/", rf"\g<1>{interval}/")
    inputs.library_fatal(m, "The data intervals for records in DSS input file")


def test_pathname_without_slash(inputs):
    """A pathname line that holds no pathname (no '/') stops the run with a message
    naming the data (TSDFileHandler.f90 PrepareTSDInputFile)."""
    m = inputs.model("dss_no_pathname")
    inputs.edit(m.sim / "Precip.dat", r"/SAMPLE_PROBLEM/GAGE2/PRECIP//1MON/PRECIPITATION/", "GAGE2")
    inputs.library_fatal(m, "Error in pathnames defined in precipitation data")

