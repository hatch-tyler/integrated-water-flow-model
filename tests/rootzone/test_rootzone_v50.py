"""Root zone v5.0: one average crop per subregion on subregional soils.

v5.0 is a different model from the SampleModel's v4.12, so these tests build a
v5.0 root zone from the SampleModel's data (iwfm_harness.rootzone.convert_to_v50)
and check what v5.0 does with it against its own inputs.
"""
import numpy as np
import pytest

from iwfm_harness import rootzone

END = "03/31/1991_24:00"


@pytest.fixture(scope="module")
def pywfm():
    import pywfm
    return pywfm


@pytest.fixture(scope="module")
def v50(scenarios):
    expected = {}

    def setup(m):
        expected.update(rootzone.convert_to_v50(m))

    model, _ = scenarios.run("rz_v50", setup=setup, end=END)
    return model, expected


def _budget(pywfm, model, name, loc):
    b = pywfm.IWFMBudget(str(model.dir / "Results" / name))
    try:
        return b.get_values(loc)
    finally:
        b.close_budget_file()


def test_v50_ran(v50):
    model, _ = v50
    with open(model.dir / "Results" / "RootZone.hdf", "rb") as f:
        assert b"v5.0-" in f.read(), "the model did not run root zone v5.0"


@pytest.mark.parametrize("region", [1, 2])
def test_land_use_areas_are_read_by_element(v50, pywfm, region):
    """The ag, urban and native/riparian area files list elements: each
    subregion's areas are the sums over its elements. (v5.0 read these files
    against the subregion IDs, so any model with more elements than subregions
    stopped at its first time step.)"""
    model, expected = v50
    first = _budget(pywfm, model, "RootZone.hdf", region).iloc[0]
    e = expected[region]
    np.testing.assert_allclose(first["Ag. Area (SQ FT)"], e["ag_area"], rtol=1e-12)
    np.testing.assert_allclose(first["Urban Area (SQ FT)"], e["urban_area"], rtol=1e-12)
    np.testing.assert_allclose(first["Native&Riparian Veg. Area (SQ FT)"],
                               e["native_area"] + e["riparian_area"], rtol=1e-12)


@pytest.mark.parametrize("region", [1, 2])
def test_initial_ag_moisture_is_a_content(v50, pywfm, region):
    """Initial ag soil moisture is given as a content [L/L]: the first step
    starts with content x average-crop root depth x ag area. (It was used as a
    depth, unconverted, before the fix in df7c3e7.)"""
    model, expected = v50
    first = _budget(pywfm, model, "RootZone.hdf", region).iloc[0]
    e = expected[region]
    content = (0.25, 0.40)[region - 1]
    np.testing.assert_allclose(first["Ag. Beginning Storage (+)"],
                               content * e["root_depth"] * first["Ag. Area (SQ FT)"], rtol=1e-10)


def test_root_zone_budget_balances(v50, pywfm):
    """Every land use's root zone budget closes at every step, in each subregion
    and the whole model."""
    model, _ = v50
    for loc in (1, 2, 3):
        v = _budget(pywfm, model, "RootZone.hdf", loc)
        for c in [c for c in v.columns if c.endswith("Discrepancy (=)")]:
            storage = v[c.replace("Discrepancy (=)", "Beginning Storage (+)")].abs().max()
            assert v[c].abs().max() <= 1e-9 * max(storage, 1.0), (loc, c, v[c].abs().max())


def test_initial_ag_moisture_above_porosity_is_an_error(scenarios):
    """An initial content above the total porosity (0.45) is rejected (the
    check was skipped along with the conversion before df7c3e7)."""
    m = scenarios.model("rz_v50_too_wet")
    m.set_end("10/02/1990_24:00")
    rootzone.convert_to_v50(m, ag_initial=(0.50, 0.40))
    with pytest.raises(RuntimeError, match="greater than total porosity"):
        m.run()
