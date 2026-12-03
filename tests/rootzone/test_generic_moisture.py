"""Generic moisture inflow to the root zone (MSRCFL), in root zone v4.12,
v4.11, v4.01 and v4.0.

The SampleModel has no generic moisture. iwfm_harness.rootzone
set_generic_moisture gives every element one (a constant moisture content per
day from a one-column file) before the root zone is written in the other
versions, which keep the file and the column pointers. What must hold:

- the inflow reaches each land use's root zone as "Other Inflow", the rate
  times the land use's root depth and area (urban: its pervious area) in each
  subregion, while the soil has room for it;
- written as v4.11, v4.01 or v4.0 the same system gives v4.12's root zone and
  land and water use budgets and Z-Budgets (iwfm_harness.rootzone
  root_zone_differences, as for the plain SampleModel in test_rootzone_v4*.py).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "11/30/1990_24:00"
RATE = 0.0005
VERSIONS = ("4.12", "4.11", "4.01", "4.0")
GROUPS = ("Ag. ", "Urban ", "Native&Riparian Veg. ")


@pytest.fixture(scope="module")
def generic(scenarios):
    def setup(version):
        def f(m):
            rootzone.set_generic_moisture(m, RATE)
            if version != "4.12":
                rootzone.convert_to_v4x(m, version)
        return f
    return {v: scenarios.run(f"rz_generic_{v}", setup=setup(v), end=END)[0] for v in VERSIONS}


def _depth_areas(m):
    """{subregion: (ag, urban pervious, native and riparian) sums of area times
    root depth}, lake elements left out."""
    depths = np.array([5.0, 6.0] + [2.0] * 5 + [2.0, 3.0, 3.0])     # rootzone.LAND_USE_FILES order
    perv = {int(r[0]): float(r[1]) for r in (l.split() for l in h._read(m.sim / "RootZone" / "Urban" / "Urban_MAIN.dat")
                                              if not h._is_comment(l) and "/" not in l and len(l.split()) == 10)}
    area, lakes = rootzone.element_areas(m), rootzone.lake_elements(m)
    eids, _, sub = m.elements()
    out = {k: np.zeros(3) for k in (1, 2)}
    lu = rootzone.element_land_use(m)
    for e, k in zip(eids, sub):
        e = int(e)
        if e in lakes:
            continue
        v = area[e] * lu[e] * depths
        v[7] *= perv[e]
        out[int(k)] += [v[:7].sum(), v[7], v[8:].sum()]
    return out


def test_other_inflow_is_the_generic_moisture(generic):
    m = generic["4.12"]
    tables = rootzone.budget_tables(m.dir / "Results" / "RootZone.hdf")
    expected = _depth_areas(m)
    checked = 0
    for k in (1, 2):
        t = tables[k - 1]
        for g, group in enumerate(GROUPS):
            if expected[k][g] == 0.0:
                continue
            np.testing.assert_allclose(t[group + "Other Inflow (+)"], RATE * expected[k][g], rtol=1e-10,
                                       err_msg=f"subregion {k} {group}")
            checked += 1
    assert checked >= 3, checked


@pytest.mark.parametrize("version", VERSIONS[1:])
def test_versions_reproduce_v412(generic, version):
    diffs = rootzone.root_zone_differences(generic["4.12"].dir / "Results", generic[version].dir / "Results")
    assert not diffs, "\n".join(diffs[:20])
