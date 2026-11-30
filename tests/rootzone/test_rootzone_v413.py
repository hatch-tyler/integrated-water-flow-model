"""Root zone v4.13, checked against v4.12 and against itself.

The SampleModel's root zone is v4.12. Written as v4.13 with every crop/habitat
coefficient 1.0 (the old ETc columns become ETo), the default initial
abstraction and the five fixed ponded crops, it describes the same system,
so every output must be identical. Each v4.13 option is then checked against
an edit with the same effect: halving the coefficient against halving the ET
data, a root depth scaling factor of 0.5 against halved root depths (halving
is exact in floating point, so these too must be identical).
"""
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "03/31/1991_24:00"   # six months: the wet season, irrigation starting


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)[0]


@pytest.fixture(scope="module")
def v412(scenarios):
    return _run(scenarios, "rz_v412", None)


@pytest.fixture(scope="module")
def v413(scenarios):
    return _run(scenarios, "rz_v413", rootzone.convert_to_v413)


def _assert_same(a, b):
    diffs = h.output_differences(a.dir / "Results", b.dir / "Results")
    assert not diffs, "outputs differ:\n" + "\n".join(diffs[:20])


def test_v413_reproduces_v412(v412, v413):
    """The same system written as v4.13 gives the same results."""
    with open(v413.dir / "Results" / "RootZone.hdf", "rb") as f:
        assert b"v4.13-" in f.read(), "the converted model did not run root zone v4.13"
    _assert_same(v412, v413)


def test_crop_coefficient_multiplies_reference_et(scenarios):
    """Non-ponded crops with a coefficient of 0.5 behave like v4.12 crops with
    half the ET."""
    kc = _run(scenarios, "rz_v413_kc_half",
              lambda m: rootzone.convert_to_v413(m, crop_coeffs=(1.0, 0.5), nonponded_kc_column=2))
    half_et = _run(scenarios, "rz_v412_et_half",
                   lambda m: rootzone.scale_et_columns(m, (1, 2), 0.5))   # the non-ponded crops' ET columns
    _assert_same(half_et, kc)


def test_crop_coefficient_changes_results(scenarios, v413):
    """...and the coefficient is not ignored."""
    kc = _run(scenarios, "rz_v413_kc_half",
              lambda m: rootzone.convert_to_v413(m, crop_coeffs=(1.0, 0.5), nonponded_kc_column=2))
    assert h.output_differences(v413.dir / "Results", kc.dir / "Results")


def test_initial_abstraction_default_is_0_2(scenarios, v413):
    """Initial abstraction 0.2 given for every element and crop is the default."""
    ia = _run(scenarios, "rz_v413_ia_0.2", lambda m: rootzone.convert_to_v413(m, nonponded_ia=0.2))
    _assert_same(v413, ia)


def _ag_runoff(model):
    """Total runoff of rain from ag land, whole model (root zone budget)."""
    import pywfm
    b = pywfm.IWFMBudget(str(model.dir / "Results" / "RootZone.hdf"))
    return b.get_values(b.get_n_locations())["Ag. Runoff"].sum()


def test_smaller_initial_abstraction_gives_more_runoff(scenarios, v413):
    """Less rain is held back before runoff starts, so non-ponded ag land sheds
    more of it."""
    ia = _run(scenarios, "rz_v413_ia_0.05", lambda m: rootzone.convert_to_v413(m, nonponded_ia=0.05))
    base, low = _ag_runoff(v413), _ag_runoff(ia)
    assert low > base > 0, (base, low)


def test_root_depth_scaling_factors(scenarios, v413):
    """Scaling factors of 0.5 at every element halve the non-ponded root depths."""
    scaled = _run(scenarios, "rz_v413_root_scale",
                  lambda m: rootzone.convert_to_v413(m, nonponded_root_scale=0.5))

    def halved(m):
        rootzone.convert_to_v413(m)
        rootzone.scale_nonponded_root_depths(m, 0.5)

    half = _run(scenarios, "rz_v413_root_half", halved)
    _assert_same(half, scaled)
    assert h.output_differences(v413.dir / "Results", scaled.dir / "Results"), "scaling factors ignored"
