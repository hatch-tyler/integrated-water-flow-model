"""Subregional land use areas set through the library
(IW_Model_ReadTSData_Overwrite) where the element areas cannot simply follow
(test_rootzone_api.py sets areas the elements can take).

The root zone spreads a subregional change over the elements: a decrease first
comes off the elements that also grow other land uses first, an increase
goes to elements with room left (land not covered by any land use). With
mixed elements (20 tomato elements of subregion 1 made half tomatoes, half
alfalfa), a quarter of subregion 1's tomatoes given to alfalfa comes off the
mixed elements and goes to alfalfa there, and the run simulates the areas
given.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "10/05/1990_24:00"
N_MIXED = 20               # tomato elements of subregion 1 made half tomatoes, half alfalfa


def overwrite_steps(model):
    """Step to the end overwriting the subregional land use areas with
    ../overwrite.npz's; stop at the first error and report it."""
    areas = np.load("../overwrite.npz")["areas"]
    out = {"steps": np.array(0)}
    while True:
        model.advance_time()
        try:
            model.read_timeseries_data_overwrite(land_use_areas=areas)
        except Exception as e:
            out["err"] = np.array(str(e)[:600])
            return out
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        out["steps"] = out["steps"] + 1
        if model.is_end_of_simulation():
            return out


def _region_areas(m):
    """(n_subregions x 10) land use areas of the files, lake elements left out."""
    lu = rootzone.element_land_use(m)
    area = rootzone.element_areas(m)
    lakes = rootzone.lake_elements(m)
    eids, _, sub = m.elements()
    out = np.zeros((2, rootzone.N_LAND_USES))
    for e, k in zip(eids, sub):
        if int(e) not in lakes:
            out[int(k) - 1] += area[int(e)] * lu[int(e)]
    return out


def _run(sample_source, tmp_path_factory, name, setup, change):
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp(name))
    m.set_end(END)
    if setup is not None:
        setup(m)
    areas = _region_areas(m)
    change(areas)
    np.savez(m.dir / "overwrite.npz", areas=areas)
    return m, areas, m.run_api(overwrite_steps)


def _mixed(m):
    lu = rootzone.element_land_use(m)
    eids, _, sub = m.elements()
    tomato = [int(e) for e, k in zip(eids, sub) if int(k) == 1 and lu[int(e)][0] == 1.0][:N_MIXED]
    assert len(tomato) == N_MIXED
    rootzone.set_land_use_fractions(m, "NonPondedAg/CropAreas.dat", {e: [0.5, 0.5] for e in tomato})


def test_decrease_comes_off_mixed_elements(sample_source, tmp_path_factory):
    """A quarter of subregion 1's tomatoes given to alfalfa: the tomato budget
    (RZBud_TO.hdf, which the SampleModel prints) has the tomato area given and
    the root zone budget the land use areas given, at every step."""
    def change(a):
        moved = 0.25 * a[0, 0]
        a[0, 0] -= moved
        a[0, 1] += moved
    m, areas, r = _run(sample_source, tmp_path_factory, "rz_ow_mixed_decrease", _mixed, change)
    assert "err" not in r, str(r["err"])
    assert int(r["steps"]) == 5
    to = rootzone.budget_tables(m.dir / "Results" / "RZBud_TO.hdf")
    for k in (1, 2):
        got, want = to[k - 1]["Area (SQ FT)"], areas[k - 1, 0]
        assert np.abs(got - want).max() <= 1e-10 * max(want, 1.0), (k, got, want)
        b = rootzone.budget_tables(m.dir / "Results" / "RootZone.hdf")[k - 1]
        for col, cols in (("Ag. Area (SQ FT)", slice(0, 7)), ("Urban Area (SQ FT)", slice(7, 8)),
                          ("Native&Riparian Veg. Area (SQ FT)", slice(8, 10))):
            want = areas[k - 1, cols].sum()
            assert np.abs(b[col] - want).max() <= 1e-10 * want, (k, col, b[col], want)
