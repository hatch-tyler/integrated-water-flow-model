"""Small watershed component v4.1, checked against v4.0.

The SampleModel has three small watersheds (Simulation/SWShed.dat, v4.0),
whose root zones evaporate the ET data column ICOLET as given (Class_AppSmall-
Watershed_v40.f90 ReadTSData: ETc = ET(ICOLET)). v4.1 reads one more column,
ICOLKC, after ICOLET and evaporates the column times a crop/habitat
coefficient from the coefficient file named in the simulation main file
(Class_AppSmallWatershed_v41.f90; ETType_GetValues: ET(ICOLET) * Kc(ICOLKC));
everything else is read and simulated by the same base class.

- Naming a coefficient file changes nothing for the rest of the SampleModel
  (root zone v4.12 does not use it): identical outputs.
- v4.1 with Kc = 1.0 describes the same system as v4.0 (x * 1.0 = x): every
  output identical; the budget names the version that wrote it.
- v4.1 with Kc = 0.5 = v4.0 with an ET column that is half the original
  (halving is exact, and x * 0.5 is the same number either way): identical;
  and different from the SampleModel (the coefficient is used).
"""
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw

END = "03/31/1991_24:00"


def _results(model):
    return model.dir / "Results"


def _run(scenarios, name, setup=None):
    return scenarios.run(name, setup=setup, end=END)[0]


@pytest.fixture(scope="module")
def v40(scenarios):
    return _run(scenarios, "gw_base")


def _version_label(model, label):
    with open(_results(model) / "SWShed.hdf", "rb") as f:
        return label in f.read()


def test_coefficient_file_alone_changes_nothing(scenarios, v40):
    m = _run(scenarios, "gw_sw_kc_file", lambda m: gw.set_crop_coeff_file(m, [1.0]))
    assert not h.output_differences(_results(v40), _results(m))


def test_v41_with_unit_coefficients_reproduces_v40(scenarios, v40):
    def setup(m):
        gw.set_crop_coeff_file(m, [1.0])
        gw.convert_swshed_to_v41(m, 1)
    m = _run(scenarios, "gw_sw_v41", setup)
    assert _version_label(m, b"v4.1-") and not _version_label(m, b"v4.0-")
    assert _version_label(v40, b"v4.0-")
    assert not h.output_differences(_results(v40), _results(m))


def test_v41_coefficient_scales_et(scenarios, v40):
    def v41(m):
        gw.set_crop_coeff_file(m, [1.0, 0.5])
        gw.convert_swshed_to_v41(m, 2)

    def v40_half(m):
        cols = gw.swshed_et_columns(m)
        assert len(set(cols.values())) == 1, cols
        new = gw.add_et_column(m, next(iter(cols.values())), 0.5)
        gw.set_swshed_et_columns(m, {k: new for k in cols})
        assert set(gw.swshed_et_columns(m).values()) == {new}
    a = _run(scenarios, "gw_sw_v41_half", v41)
    b = _run(scenarios, "gw_sw_v40_half_et", v40_half)
    assert not h.output_differences(_results(b), _results(a))
    assert any(d.startswith("SWShed.hdf/") for d in h.output_differences(_results(v40), _results(a)))
