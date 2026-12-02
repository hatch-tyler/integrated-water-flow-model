"""Output unit conversion factors (FACTLTOU, FACTVLOU, FACTVROU of the
groundwater, stream, tile drain and subsidence files).

A factor only multiplies values on their way to a text output, so a run with
other factors must simulate exactly the same thing (end of simulation files and
HDF budgets, which are stored in simulation units, byte for byte) and each
affected text output must be the original one times new factor / old factor.
Text values are compared within half a unit in the last printed digit of each
of the two numbers.

Changed here (old -> new):
- groundwater heads and coordinates FACTLTOU 1 -> 0.3048 (ft -> m): GWHyd.out,
  GWHeadAll.out, and the element centroid coordinates in GWVelocities.out
- groundwater FACTVROU 1 -> 0.3048: velocities in GWVelocities.out
- groundwater FACTVLOU ac.ft. -> cu.ft.: BoundaryFlow.out, VerticalFlow.out, FaceFlow.out
- stream FACTVROU ac.ft./day -> cu.ft./day: StrmHyd.out
- tile drain FACTVLOU ac.ft. -> cu.ft.: TileDrainFlows.out
- subsidence FACTLTOU ft -> in: Subsidence.out
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import outputs as out

END = "11/30/1990_24:00"
GW_FACTLTOU = 0.3048
GW_FACTVROU = 0.3048
SUBS_FACTLTOU = 12.0


def _old_factor(m, rel, tag):
    return float(h.get_tagged_value(m.sim / rel, tag))


def _units(m):
    gw = m.sim / "GW" / "GW_MAIN.dat"
    for tag, v in [("FACTLTOU", GW_FACTLTOU), ("UNITLTOU", "m"), ("FACTVLOU", "1.0"),
                   ("UNITVLOU", "cu.ft."), ("FACTVROU", GW_FACTVROU), ("UNITVROU", "m/day")]:
        h.set_tagged_value(gw, tag, v)
    st = m.sim / "Stream" / "Stream_MAIN.dat"
    h.set_tagged_value(st, "FACTVROU", "1.0")
    h.set_tagged_value(st, "UNITVROU", "cu.ft./day")
    td = m.sim / "GW" / "TileDrain.dat"
    h.set_tagged_value(td, "FACTVLOU", "1.0")
    h.set_tagged_value(td, "UNITVLOU", "cu.ft.")
    su = m.sim / "GW" / "Subsidence.dat"
    h.set_tagged_value(su, "FACTLTOU", SUBS_FACTLTOU)
    h.set_tagged_value(su, "UNITLTOU", "in")


@pytest.fixture(scope="module")
def runs(scenarios):
    base = scenarios.run("opt_base_2mo", end=END)[0]
    conv = scenarios.run("opt_units", _units, end=END)[0]
    return base, conv


def _ratios(base):
    """{text output: new factor / old factor}."""
    gw_vl = 1.0 / _old_factor(base, "GW/GW_MAIN.dat", "FACTVLOU")
    return {
        "GWHyd.out": GW_FACTLTOU / _old_factor(base, "GW/GW_MAIN.dat", "FACTLTOU"),
        "GWHeadAll.out": GW_FACTLTOU / _old_factor(base, "GW/GW_MAIN.dat", "FACTLTOU"),
        "BoundaryFlow.out": gw_vl,
        "VerticalFlow.out": gw_vl,
        "FaceFlow.out": gw_vl,
        "StrmHyd.out": 1.0 / _old_factor(base, "Stream/Stream_MAIN.dat", "FACTVROU"),
        "TileDrainFlows.out": 1.0 / _old_factor(base, "GW/TileDrain.dat", "FACTVLOU"),
        "Subsidence.out": SUBS_FACTLTOU / _old_factor(base, "GW/Subsidence.dat", "FACTLTOU"),
    }


def _scaled_mismatches(tok_a, tok_b, ratio, where):
    if len(tok_a) != len(tok_b):
        return [f"{where}: {len(tok_a)} vs {len(tok_b)} values"]
    a, ua = out.tokens_to_arrays(tok_a)
    b, ub = out.tokens_to_arrays(tok_b)
    err = np.abs(b - ratio * a)
    tol = ub + abs(ratio) * ua + 1e-12 * np.abs(b)
    if np.any(err > tol):
        i = int(np.argmax(err - tol))
        return [f"{where} value {i}: {tok_b[i]} vs {tok_a[i]} x {ratio:.6g}"]
    return []


def test_simulation_is_unchanged(runs):
    """End of simulation files and every HDF output are identical."""
    base, conv = runs
    diffs = [d for d in h.output_differences(base.dir / "Results", conv.dir / "Results")
             if d.split(":")[0].endswith(".hdf") or d.startswith("Final")]
    assert not diffs, "; ".join(diffs[:6])


@pytest.mark.parametrize("name", ["GWHyd.out", "GWHeadAll.out", "BoundaryFlow.out", "VerticalFlow.out",
                                  "FaceFlow.out", "StrmHyd.out", "TileDrainFlows.out", "Subsidence.out"])
def test_hydrographs_scale_by_the_factor(runs, name):
    """Each value of the time series output is the original value times the ratio of
    the factors."""
    base, conv = runs
    ratio = _ratios(base)[name]
    a = out.dated_rows(base.dir / "Results" / name)
    b = out.dated_rows(conv.dir / "Results" / name)
    assert list(a) == list(b) and a
    bad = []
    for date in a:
        bad += _scaled_mismatches(a[date], b[date], ratio, f"{name} {date}")
    assert not bad, "; ".join(bad[:5])


def _velocity_rows(path):
    """Element rows of GWVelocities.out without time stamps and element IDs:
    coordinate rows (x, y) first, then velocity rows (vx, vy, vz per layer)."""
    rows = []
    for line in out._lines(path):
        if out.is_comment(line) or not line.strip():
            continue
        m = out.DATE.match(line)
        toks = (line[m.end():] if m else line).split()
        rows.append(toks[1:])
    return rows


def test_velocities_and_centroids_scale(runs):
    """GWVelocities.out: velocities scale by FACTVROU and the element centroid
    coordinates by FACTLTOU (both 0.3048 here)."""
    base, conv = runs
    assert GW_FACTLTOU == GW_FACTVROU
    ratio = GW_FACTVROU / _old_factor(base, "GW/GW_MAIN.dat", "FACTVROU")
    assert ratio == GW_FACTLTOU / _old_factor(base, "GW/GW_MAIN.dat", "FACTLTOU")
    a = _velocity_rows(base.dir / "Results" / "GWVelocities.out")
    b = _velocity_rows(conv.dir / "Results" / "GWVelocities.out")
    assert len(a) == len(b) and a
    bad = []
    for i, (ra, rb) in enumerate(zip(a, b)):
        bad += _scaled_mismatches(ra, rb, ratio, f"row {i + 1}")
    assert not bad, "; ".join(bad[:5])


def test_pumping_output_is_unchanged(runs):
    """ElemWellPumping.out has its own factor (pumping file), which is not changed."""
    base, conv = runs
    assert ((base.dir / "Results" / "ElemWellPumping.out").read_bytes()
            == (conv.dir / "Results" / "ElemWellPumping.out").read_bytes())
