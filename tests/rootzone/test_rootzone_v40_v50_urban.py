"""Urban water demand options of root zones v4.0 and v5.0.

- v4.0 (iwfm_harness.rootzone.convert_to_v4x): the urban demand of a
  population and per capita water use column is split among the elements
  that point to it by their FRACDM, or, with FRACDM -1 for every element, by
  their urban areas (Class_UrbanLandUse_v40.f90). The SampleModel points every
  element to the same columns, so with FRACDM -1 each element's urban supply
  requirement is the same total split in proportion to its urban area (which
  the SampleModel's FRACDM give too).
- v5.0 (convert_to_v50): an urban area with no pervious part (PERV 0) can't
  take outdoor water, and an urban area that is all pervious (PERV 1) has no
  indoors: the indoor water use fraction is set to 1 or 0 with a message in
  the log. Without pervious urban land, urban lands have no infiltration or ET.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone
from iwfm_harness.rootzone_inputs import _set_rows as set_rows

END = "10/05/1990_24:00"
N_STEPS = 5


def requirements(model):
    """Urban supply requirement of each element at each step."""
    out = []
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        out.append(np.asarray(model.get_supply_requirement_urban_elements(), float))
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return {"urban": np.array(out)}


def _v40(fracdm=None):
    def edit(m):
        rootzone.convert_to_v4x(m, "4.0")
        if fracdm is not None:
            set_rows(m.sim / "RootZone" / "Urban" / "Urban_MAIN.dat", 10, {e: {5: fracdm} for e in range(1, 401)})
    return edit


@pytest.fixture(scope="module")
def v40_runs(sample_source, tmp_path_factory):
    out = {}
    for name, edit in (("given", _v40()), ("by_area", _v40(-1.0))):
        m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"rzurb_{name}"))
        m.set_end(END)
        edit(m)
        out[name] = (m, m.run_api(requirements)["urban"])
    return out


def test_fracdm_minus_one_splits_demand_by_urban_area(v40_runs):
    m, by_area = v40_runs["by_area"]
    _, given = v40_runs["given"]
    assert by_area.shape == (N_STEPS, 400)
    # the same total
    np.testing.assert_allclose(by_area.sum(axis=1), given.sum(axis=1), rtol=1e-12)
    # in proportion to the urban area of each element (the file's fraction of the
    # element area; none on the lake's elements)
    frac = rootzone._element_rows(m.sim / "RootZone" / "Urban" / "UrbanAreas.dat")
    areas = rootzone.element_areas(m)
    lakes = rootzone.lake_elements(m)
    urban = np.array([0.0 if e in lakes else frac[e][0] * areas[e] for e in range(1, 401)])
    assert (urban > 0).sum() > 10
    expected = by_area.sum(axis=1)[:, None] * urban[None, :] / urban.sum()
    np.testing.assert_allclose(by_area, expected, rtol=1e-10, atol=1e-6 * by_area.max())
    # (the SampleModel's FRACDM are the elements' urban areas: the same split)
    np.testing.assert_allclose(given, by_area, rtol=1e-10, atol=1e-6 * by_area.max())


@pytest.mark.parametrize("perv,phrase", [
    (0.0, "Urban outdoors applied water fraction in subregion 2 is not zero when the urban outdoors area is zero. "
          "Adjusting the water use fraction accordingly!"),
    (1.0, "Urban indoors water fraction in subregion 2 is not zero when the urban indoors area is zero. "
          "Adjusting the water use fraction accordingly!")])
def test_v50_urban_water_use_follows_pervious_fraction(scenarios, perv, phrase):
    def edit(m):
        rootzone.convert_to_v50(m)
        set_rows(m.sim / "RootZone" / "v50" / "Urban_MAIN.dat", 7, {2: {1: perv}})

    m, run = scenarios.run(f"rzurb_v50_perv{perv:g}", edit, end=END)
    log = " ".join(run.log.replace("*", " ").split())
    assert phrase in log
    t = rootzone.budget_tables(m.dir / "Results" / "RootZone.hdf")[1]
    assert t["Urban Area (SQ FT)"].min() > 0
    if perv == 0.0:
        for c in ("Urban Infiltration (+)", "Urban Actual ET (-)", "Urban Percolation (-)"):
            assert not t[c].any(), c
    else:
        assert t["Urban Infiltration (+)"].min() > 0
