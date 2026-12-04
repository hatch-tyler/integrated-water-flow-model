"""Root zone v4.13, checked against v4.12 and against itself.

The SampleModel's root zone is v4.12. Written as v4.13 with every crop/habitat
coefficient 1.0 (the old ETc columns become ETo), the default initial
abstraction and the five fixed ponded crops, it describes the same system,
so every output must be identical. Each v4.13 option is then checked against
an edit with the same effect: halving the coefficient against halving the ET
data, a root depth scaling factor of 0.5 against halved root depths (halving
is exact in floating point, so these too must be identical).

The initial abstraction (IA) and the root depth scaling factors are v4.13
inputs of every land use (IWFM 2026.0): IA columns in the urban and
native/riparian tables (files without them, the v4.13 format of IWFM 2025.0,
keep the default 0.2) and a flag FIA with an optional table in the ag files;
an optional last table of scaling factors in each land use file. A negative
IA is the default 0.2 for every land use and 0 is no initial abstraction
(urban land used to turn 0 into 0.2, ag land took negative values); a table
of scaling factors can be one row with element ID 0 for all elements; blank
lines before these data sets are skipped (a blank line before FIA stopped the
ag readers with a run-time error).
"""
import numpy as np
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


LAND_USES = rootzone.LAND_USES
RUNOFF = {"nonponded": "Ag. Runoff", "urban": "Urban Runoff", "native": "Native&Riparian Veg. Runoff"}


def _runoff(model):
    """{land use: total runoff of rain, whole model} from the root zone budget (ag
    is non-ponded and ponded together)."""
    import pywfm
    b = pywfm.IWFMBudget(str(model.dir / "Results" / "RootZone.hdf"))
    try:
        t = b.get_values(b.get_n_locations())
        return {k: t[c].to_numpy(float).sum() for k, c in RUNOFF.items()}
    finally:
        b.close_budget_file()


def test_initial_abstraction_of_every_land_use_default_is_0_2(scenarios, v413):
    """Initial abstraction 0.2 given for every element of every land use (the
    IA columns of the urban and native/riparian tables, FIA 1 and a table in the
    ag files) is the default."""
    ia = _run(scenarios, "rz_v413_ia_all_0.2", lambda m: rootzone.convert_to_v413(m, ia=dict.fromkeys(LAND_USES, 0.2)))
    _assert_same(v413, ia)


def test_negative_initial_abstraction_is_the_default(scenarios, v413):
    """A negative initial abstraction is the default 0.2 for every land use (ag
    land used to take it as it was)."""
    neg = _run(scenarios, "rz_v413_ia_negative", lambda m: rootzone.convert_to_v413(m, ia=dict.fromkeys(LAND_USES, -1.0)))
    _assert_same(v413, neg)


def test_zero_initial_abstraction_is_kept(scenarios, v413):
    """An initial abstraction of 0 means none: runoff starts with the first rain,
    so every land use sheds more rain than with the default 0.2 (urban land used
    to turn 0 into 0.2 and shed the same)."""
    zero = _run(scenarios, "rz_v413_ia_zero", lambda m: rootzone.convert_to_v413(m, ia=dict.fromkeys(LAND_USES, 0.0)))
    base, none = _runoff(v413), _runoff(zero)
    for k in RUNOFF:
        assert none[k] > base[k] > 0, (k, base[k], none[k])


@pytest.fixture(scope="module")
def all_halved(scenarios):
    """Every land use's root depths halved (v4.13)."""
    def setup(m):
        rootzone.convert_to_v413(m)
        for k in LAND_USES:
            rootzone.scale_root_depths(m, k, 0.5)
    return _run(scenarios, "rz_v413_all_root_half", setup)


def test_root_depth_scaling_factors_of_every_land_use(scenarios, v413, all_halved):
    """Scaling factors of 0.5 at every element halve the root depths of every
    land use, listed for each element or in one row with element ID 0 (all
    elements, as in the other element tables; it used to be refused as an
    element not in the model)."""
    half = dict.fromkeys(LAND_USES, 0.5)
    each = _run(scenarios, "rz_v413_scale_each", lambda m: rootzone.convert_to_v413(m, root_scale=half))
    zero = _run(scenarios, "rz_v413_scale_ie0",
                lambda m: rootzone.convert_to_v413(m, root_scale=half, root_scale_all_elements=True))
    _assert_same(all_halved, each)
    _assert_same(all_halved, zero)
    assert h.output_differences(v413.dir / "Results", each.dir / "Results"), "scaling factors ignored"


def test_blank_lines_before_v413_data_sets(scenarios, all_halved):
    """Blank lines before FIA, the IA tables, the urban and native/riparian
    tables and the scaling factors are skipped like comment lines."""
    blank = _run(scenarios, "rz_v413_blank_lines",
                 lambda m: rootzone.convert_to_v413(m, ia=dict.fromkeys(LAND_USES, 0.2),
                                                    root_scale=dict.fromkeys(LAND_USES, 0.5), blank_lines=True))
    _assert_same(all_halved, blank)
