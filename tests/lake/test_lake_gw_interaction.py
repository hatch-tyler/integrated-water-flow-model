"""Lake-groundwater interaction when the lake or the groundwater is below the
ground surface (LakeGWConnector.f90 Simulate, ComputeLakeGWFlow).

At each lake node the flow from the lake to the aquifer is C (L - h) when both
the lake elevation L and the head h are above the ground surface G, C (L - G)
when only the lake is, C (G - h) when only the groundwater is, and zero when
neither is. The SampleModel's lake (elevation 280 ft over nodes at 250 and 270
ft, heads 280 ft) only meets the first case. Here the lake starts at 260 ft
(above the 250 ft nodes, below the 270 ft ones) and the heads under part of
the lake start at 240 ft, so the first day meets all four. Whatever the case,
the water the lake gains from the aquifer is the water the aquifer gains
from the lake with the opposite sign, and the lake budget closes.
"""
import numpy as np
import pytest

import iwfm_harness as h

LOW_HEAD_NODES = [199, 218, 219, 198, 200, 201, 217, 220]     # 250 ft nodes and some 270 ft ones
END = "10/05/1990_24:00"


def _setup(m):
    path = m.sim / "Lake" / "Lake_MAIN.dat"
    lines = h._read(path)
    hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and l.split()[:2] == ["1", "280.0"]]
    assert len(hits) == 1
    lines[hits[0]] = "       1       260.0\n"
    h._write(path, lines)
    gw_main = m.sim / "GW" / "GW_MAIN.dat"
    lines = h._read(gw_main)
    done = 0
    for i, l in enumerate(lines):
        f = l.split()
        if not h._is_comment(l) and len(f) == 3 and f[1:] == ["280.0", "290.0"] and int(f[0]) in LOW_HEAD_NODES:
            lines[i] = f"    {f[0]}     240.0    240.0\n"
            done += 1
    assert done == len(LOW_HEAD_NODES)
    h._write(gw_main, lines)


def _budget(model, name, location):
    import pywfm
    b = pywfm.IWFMBudget(str(model.dir / "Results" / name))
    try:
        names = b.get_location_names()
        df = b.get_values(names.index(location) + 1)
        return {c: df[c].to_numpy() for c in df.columns}
    finally:
        b.close_budget_file()


@pytest.fixture(scope="module")
def lake_low(scenarios):
    return scenarios.run("lake_gw_low", _setup, end=END)[0]


def test_lake_gains_what_the_aquifer_loses(lake_low):
    lake = _budget(lake_low, "LakeBud.hdf", "Lake1")
    gw = _budget(lake_low, "GW.hdf", "ENTIRE MODEL AREA")
    q_lake = np.asarray(lake["Gain from Groundwater (+)"], dtype=float)
    q_gw = np.asarray(gw["Gain from Lake (+)"], dtype=float)
    assert np.abs(q_lake).max() > 0
    np.testing.assert_allclose(q_lake, -q_gw, rtol=1e-9, atol=1e-9 * np.abs(q_lake).max())


def test_lake_budget_closes(lake_low):
    lake = _budget(lake_low, "LakeBud.hdf", "Lake1")
    scale = max(np.abs(np.asarray(v, dtype=float)).max() for k, v in lake.items()
                if k not in ("Time", "Lake Surface Elevation (FT)"))
    assert np.abs(np.asarray(lake["Discrepancy (=)"], dtype=float)).max() <= 1e-6 * scale
