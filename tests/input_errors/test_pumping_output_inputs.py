"""The element/well pumping output file (PUMPOUTFL of the pumping main file)
is written as text only (Package_AppPumping.f90 InitElemWellPumpingOutFile):
a DSS or HDF5 file name must stop the run with a message."""
import pytest

from iwfm_harness import groundwater as gw


@pytest.mark.parametrize("ext", ["dss", "hdf"])
def test_pumping_output_must_be_text(inputs, ext):
    m = inputs.model(f"pump_out_{ext}")
    gw.set_entry(m.sim / gw.PUMP_MAIN, "PUMPOUTFL", rf"..\Results\ElemWellPumping.{ext}")
    inputs.library_fatal(m, "Element/well pumping output file must be a text file!")
