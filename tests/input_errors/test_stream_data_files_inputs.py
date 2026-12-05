"""Stream data files that the stream component needs and does not get, and a
reach flowing into a lake that is not there (Class_AppDiverBypass.f90 New,
Class_StrmEvap.f90 New, StrmLakeConnector.f90 IDs_To_Indices, Package_AppStream.f90
SetStaticComponent).

Each case breaks the SampleModel's stream inputs and requires the run through the
library to stop with a fatal message naming the problem:

- diversions without the diversion data file (DIVFL);
- bypasses whose rates are columns of the diversion data file, without that file
  (and without diversions);
- stream evaporation without an evapotranspiration data file (the lake takes no
  evaporation, so that the stream component is the first to need one);
- a reach flowing into lake 2 (there is one lake);
- a preprocessor stream file of a version IWFM does not know.

Stream evaporation rows that give no evaporation column at any node simulate no
evaporation.
"""
import numpy as np
import pytest

from iwfm_harness import stream


def _stream_main(m):
    return m.sim / "Stream" / stream.MAIN_FILE


def _no_diversion_data(inputs, m):
    inputs.edit(_stream_main(m), r"^(\s*)Stream\\Diversions\.dat(\s+/ DIVFL)", r"\1                   \2")


def _no_diversion_specs(inputs, m):
    _no_diversion_data(inputs, m)
    inputs.edit(_stream_main(m), r"^(\s*)Stream\\DiverSpecs\.dat(\s+/ DIVSPECFL)", r"\1                   \2")


def _evaporation_without_et(inputs, m):
    stream.add_stream_evaporation(m, 1)
    inputs.edit(m.main, r"^(\s*)ET\.dat(\s+/11:)", r"\1      \2")
    # lake 1 without evaporation (ICETLK 0)
    inputs.edit(m.sim / "Lake" / "Lake_MAIN.dat", r"^(\s*1\s+2\.0\s+1\.0\s+1\s+)7(\s+2\s+Lake1)", r"\g<1>0\2")


def _reach_into_lake2(inputs, m):
    inputs.edit(m.pp / stream.PP_FILE, r"^(\s*1\s+10\s+)-1(\s+Reach1)", r"\g<1>-2\2")


def _unknown_preprocessor_version(inputs, m):
    lines = stream._read(m.pp / stream.PP_FILE)
    assert lines[0].startswith("#4.0"), lines[0]
    lines[0] = "#4.9\n"
    stream._write(m.pp / stream.PP_FILE, lines)


CASES = {
    "diversions_without_data_file": (_no_diversion_data,
                                     "Time-series diversions data file needs to be specified when there are "
                                     "diversions modeled!"),
    "bypass_rates_without_data_file": (_no_diversion_specs,
                                       "Time-series diversions data file needs to be specified when there are "
                                       "bypasses with pre-defined bypass rates!"),
    "evaporation_without_et_file": (_evaporation_without_et,
                                    "Evapotranspiration rate input data file must be defined to simulate stream "
                                    "evaporation!"),
    "reach_into_unknown_lake": (_reach_into_lake2, "Lake 2 that receives flow from stream node 10 is not in the model!"),
    "unknown_preprocessor_version": (_unknown_preprocessor_version,
                                     "Stream Component version number is not recognized (4.9)!"),
}


@pytest.mark.parametrize("case", sorted(CASES))
def test_stream_data_file_input(inputs, case):
    """Each missing file or unknown lake stops the run with its message."""
    setup, phrase = CASES[case]
    m = inputs.model(f"strm_files_{case}")
    setup(inputs, m)
    inputs.library_fatal(m, phrase)


def evaporation(model):
    """Stream evaporation after one step."""
    model.advance_time()
    model.read_timeseries_data()
    model.simulate_for_one_timestep()
    return {"evap": np.asarray(model.get_stream_evaporation(), dtype=float)}


def test_evaporation_rows_without_columns(inputs):
    """Evaporation rows that give no ET column (ICETST 0 at every node) simulate no
    stream evaporation."""
    m = inputs.model("strm_files_evap_zero_columns")
    stream.add_stream_evaporation(m, 0)
    rep = m.run_api(evaporation)
    assert rep["evap"].size == 23 and np.all(rep["evap"] == 0.0)
