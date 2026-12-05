"""Limits of the groundwater-side storages: interbeds at their minimum
thickness and small watershed groundwater storage outside its range.

- Subsidence (Class_AppSubsidence_v40.f90, v50): an interbed that is not
  thicker than its minimum (DCMIN = DC) compacts no more. With every
  interbed at its minimum there is no subsidence at all: the subsidence
  hydrographs are zero and so is the groundwater budget's subsidence column,
  for v4.0 and v5.0.
- Small watersheds (Class_BaseAppSmallWatershed.f90 Simulate): the
  groundwater storage of a watershed gives base flow and, above the threshold,
  surface runoff. When both together take more than the storage holds (a base
  flow coefficient above one per time step), the two are cut back in
  proportion so that the storage ends at zero; when the storage exceeds its
  maximum the excess runs off. Either way the watershed's groundwater budget
  must balance.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw

END = "10/31/1990_24:00"


# ----------------------------------------------------------------------
# interbeds at their minimum thickness
# ----------------------------------------------------------------------
def _interbeds_at_minimum(m):
    """DCMIN = DC for every layer of the (single) subsidence parametric node."""
    s = gw._Subsidence(m.sim / gw.SUBS)
    lines = list(s.lines)
    for k, i in enumerate(s.param):
        f = lines[i].split()
        off = 3 if k == 0 else 0            # ID X Y on the first row
        f[off + 3] = f[off + 2]             # SCE SCI DC DCMIN HC
        lines[i] = "    " + "   ".join(f) + "\n"
    h._write(m.sim / gw.SUBS, lines)


def _setup(version):
    def setup(m):
        _interbeds_at_minimum(m)
        if version == "5.0":
            gw.convert_subsidence(m, "5.0", interbed_dz="1.0", kv="1.0", neq="1.0")
    return setup


def _budget_column(m, name, column_part):
    import pywfm
    b = pywfm.IWFMBudget(str(m.dir / "Results" / name))
    try:
        cols = []
        for k, _ in enumerate(b.get_location_names(), start=1):
            df = b.get_values(k)
            hit = [c for c in df.columns if column_part in c]
            assert hit, (column_part, list(df.columns))
            cols.append(df[hit[0]].to_numpy(dtype=float))
        return np.array(cols)
    finally:
        b.close_budget_file()


@pytest.mark.parametrize("version", ["4.0", "5.0"])
def test_no_compaction_at_minimum_interbed_thickness(scenarios, version):
    """Interbeds at their minimum thickness: zero subsidence everywhere and no
    subsidence flow in the groundwater budget, while the aquifer still pumps."""
    m = scenarios.run(f"gw_subs_min_{version}", _setup(version), end=END)[0]
    subs = _budget_column(m, "GW.hdf", "Subsidence")
    assert np.all(subs == 0.0), np.abs(subs).max()
    pump = _budget_column(m, "GW.hdf", "Pumping")
    assert np.abs(pump).max() > 0
    rows = [l.split() for l in h._read(m.dir / "Results" / "Subsidence.out")
            if l.strip() and not l.startswith("*") and "_24:00" in l]
    assert len(rows) > 20
    assert all(float(v) == 0.0 for r in rows for v in r[1:])


# ----------------------------------------------------------------------
# small watershed groundwater storage out of range
# ----------------------------------------------------------------------
def _swshed_aquifers(m, rows):
    """Replace the aquifer rows (ID GWThreshold MaxGWStor SurfaceFlowCoeff
    BaseFlowCoeff) of the small watersheds listed in ``rows``."""
    path = m.sim / "SWShed.dat"
    lines = h._read(path)
    hit = set()
    seen_factgw = False
    for i, l in enumerate(lines):
        if h._is_comment(l) or not l.strip():
            continue
        if "/ FACTGW" in l:
            seen_factgw = True
        f = l.split()
        if seen_factgw and "/" not in l and len(f) == 5 and int(f[0]) in rows:
            lines[i] = "    " + "   ".join([f[0]] + [repr(float(v)) for v in rows[int(f[0])]]) + "\n"
            hit.add(int(f[0]))
    assert hit == set(rows), hit
    h._write(path, lines)


def _swshed_gw_balance(m):
    import pywfm
    b = pywfm.IWFMBudget(str(m.dir / "Results" / "SWShed.hdf"))
    out = {}
    try:
        for k, name in enumerate(b.get_location_names(), start=1):
            df = b.get_values(k)
            cols = [c for c in df.columns if c != "Time"]
            scale = max(np.abs(df[c].to_numpy(dtype=float)).max() for c in cols)
            disc = [c for c in cols if "Discrepancy" in c and not c.startswith("Root Zone")]
            assert disc, cols
            out[name] = (max(np.abs(df[c].to_numpy(dtype=float)).max() for c in disc) / scale, df)
    finally:
        b.close_budget_file()
    return out


def test_small_watershed_storage_limits(scenarios):
    """Watershed 1 drains faster than its storage allows (base flow coefficient
    1.5/day, runoff from the first foot): base flow and runoff are cut back and
    the storage ends empty. Watershed 2 holds at most 0.01 ft: the rest runs
    off. Their groundwater budgets balance every day."""
    def setup(m):
        _swshed_aquifers(m, {1: (0.0, 20.0, 0.4, 1.5), 2: (7.0, 0.01, 0.3, 0.003)})
    m = scenarios.run("gw_swshed_limits", setup, end=END)[0]
    bal = _swshed_gw_balance(m)
    assert len(bal) >= 3
    worst = {k: v[0] for k, v in bal.items()}
    assert max(worst.values()) < 1e-9, worst
