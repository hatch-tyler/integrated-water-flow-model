"""Equivalent forms of the groundwater main file (GW/GW_MAIN.dat).

Each of these describes the SampleModel's groundwater component, so the run
must print the same outputs, byte for byte (Class_AppGW.f90 New,
ReadAquiferParameters, GetAquiferParameters_FromFile):

- a file without the TecPlot flag IHTPFLAG (19 entries in the first block;
  files written before the flag existed): heads are printed to TecPlot, the
  SampleModel's choice (IHTPFLAG 1);
- a file without the groundwater return flow block (IFLAGRF; files written
  before it existed go straight to the initial conditions): no return flow,
  the SampleModel's IFLAGRF 0;
- a conductivity anomaly at an element that is not in the model: it is
  skipped with a message.

The model loaded for inquiry from its inquiry data file reads the aquifer
parameters from the main file again (GetAquiferParameters_FromFile): the same
as those of the SampleModel.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h

END = "10/10/1990_24:00"
GW_MAIN = "GW/GW_MAIN.dat"


def _edit_gw_main(m, edit):
    path = m.sim / GW_MAIN
    h._write(path, edit(h._read(path)))


def _tagged(lines, tag):
    hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and re.search(r"/\s*" + tag + r"\b", l)]
    assert len(hits) == 1, tag
    return hits[0]


def _older_forms(m):
    def edit(lines):
        lines = list(lines)
        del lines[_tagged(lines, "IHTPFLAG")]
        del lines[_tagged(lines, "IFLAGRF")]
        i = _tagged(lines, "NEBK")
        lines[i] = "     1                          / NEBK\n"
        lines.insert(_tagged(lines, "TUNITH") + 1, "     1    9999    10.0    10.0\n")
        return lines
    _edit_gw_main(m, edit)


def aquifer_parameters(model):
    return {"kh": np.asarray(model.get_aquifer_horizontal_k()),
            "kv": np.asarray(model.get_aquifer_vertical_k()),
            "sy": np.asarray(model.get_aquifer_specific_yield()),
            "ss": np.asarray(model.get_aquifer_specific_storage())}


@pytest.fixture(scope="module")
def base(scenarios):
    return scenarios.run("gwf_base", end=END)[0]


@pytest.fixture(scope="module")
def older(scenarios):
    return scenarios.run("gwf_older", _older_forms, end=END)[0]


def test_older_main_file_forms_give_the_same_run(base, older):
    """No IHTPFLAG, no return flow block and an anomaly at an unknown element: the
    same outputs as the SampleModel, and a message about the skipped anomaly."""
    assert h.text_output_differences(base.dir / "Results", older.dir / "Results") == []
    log = re.sub(r"\s*\n\s*\*?\s*", " ", (older.dir / "runner.log").read_text(encoding="latin-1"))
    assert "Element 9999 listed for anomaly hydraulic conductivity is not in the model! Skipping..." in log


def test_aquifer_parameters_from_inquiry_data_file(base, older):
    """Loaded for inquiry from the inquiry data file, the model reads the aquifer
    parameters of the older form from the main file: the SampleModel's."""
    ref = base.run_api(aquifer_parameters)
    older.run_api(aquifer_parameters, inquiry=True)
    r = older.run_api(aquifer_parameters, inquiry=True, keep_inquiry_data=True)
    for k in ref:
        np.testing.assert_array_equal(r[k], ref[k], err_msg=k)
