"""Unsaturated zone inputs the SampleModel gives in one of two forms.

The SampleModel lists the unsaturated zone parameters by element (NGROUP 0,
all elements alike) and one initial moisture row for all elements (element
ID 0). The other forms of the same data must give the same run:

- a parametric grid (NGROUP 1) with one parametric node over every element
  holding the same parameters (iwfm_harness.unsatzone.to_parametric_grid);
- the initial moisture listed element by element;
- the hydraulic conductivity given in another time unit with the conversion
  factor (10 ft/day as 10/24 ft/hour).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import unsatzone as uz

END = "10/31/1990_24:00"


@pytest.fixture(scope="module")
def base(scenarios):
    return scenarios.run("uz_base_oct", end=END)[0]


def _same(a, b):
    diffs = h.output_differences(a.dir / "Results", b.dir / "Results")
    assert not diffs, "outputs differ:\n" + "\n".join(diffs[:20])


def test_parametric_grid_reproduces_element_rows(scenarios, base):
    m = scenarios.run("uz_parametric", setup=uz.to_parametric_grid, end=END)[0]
    _same(base, m)


def test_initial_moisture_by_element(scenarios, base):
    m = scenarios.run("uz_ic_by_element", setup=lambda m: uz.set_initial_by_element(m, ["0.0", "0.0"]), end=END)[0]
    _same(base, m)


def _hourly_conductivity(m):
    for e in uz.element_rows(m):
        for layer in (1, 2):
            uz.set_parameters(m, e, layer, 3, "0.4166666666666667")     # 10 / 24
    uz.set_entry(m, "TUNITZ", "1hour")


def test_conductivity_time_unit(scenarios, base):
    """K per hour converts to the same K per day (to round-off: 10/24*24)."""
    m = scenarios.run("uz_hourly_k", setup=_hourly_conductivity, end=END)[0]
    from iwfm_harness import rootzone
    for name in ("UnsatZoneBud.hdf", "GW.hdf"):
        a = rootzone.budget_tables(base.dir / "Results" / name)
        b = rootzone.budget_tables(m.dir / "Results" / name)
        for ta, tb in zip(a, b):
            scale = max(np.abs(v).max() for v in ta.values())
            for c in ta:
                assert np.abs(ta[c] - tb[c]).max() <= 1e-10 * scale, (name, c)
