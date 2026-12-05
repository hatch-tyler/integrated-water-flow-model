"""Inactive groundwater nodes: a layer of zero thickness at a node.

Strata.dat gives node 284 no layer 1 (aquitard and aquifer of zero
thickness; its layer 2 reaches down to the neighbours' layer 2 bottom) and
node 262 no layer 2. A node is inactive in a layer whose top and bottom
coincide (Class_Stratigraphy.f90). The groundwater component then:

- starts an inactive node at the head of the active layer above it, or at its
  bottom when there is none (Class_AppGW.f90 ReadInitialHeads);
- gives it a unit diagonal and no flow in the matrix (horizontal flows,
  ApplyHorizontalFlows; vertical flows to the next active layer, VerticalFlow.f90;
  subsidence v4.0 and v5.0 skip it);
- takes the specific yield of the top layer at node 284 from layer 2
  (GetElementSy, used by the root zone).

So the model must run, every groundwater budget must balance and the heads
stay finite, with subsidence v4.0 (the SampleModel's) and v5.0.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, outputs as out

END = "10/10/1990_24:00"
NO_LAYER_1, NO_LAYER_2 = 284, 262


def _inactive(m):
    path = m.pp / "Strata.dat"
    lines = h._read(path)
    done = set()
    for i, l in enumerate(lines):
        f = l.split()
        if h._is_comment(l) or len(f) != 6 or "/" in l:
            continue
        n = int(f[0])
        if n == NO_LAYER_1:
            # ID GSE W1 L1 W2 L2: layer 1 gone, layer 2 from the surface to -100 ft
            f[2], f[3], f[4], f[5] = "0.0", "0.0", "0.0", repr(float(f[1]) + 100.0)
        elif n == NO_LAYER_2:
            f[4], f[5] = "0.0", "0.0"
        else:
            continue
        lines[i] = "    " + "    ".join(f) + "\n"
        done.add(n)
    assert done == {NO_LAYER_1, NO_LAYER_2}
    h._write(path, lines)


def _v50(m):
    _inactive(m)
    gw.convert_subsidence(m, "5.0", interbed_dz="1.0", kv="1.0", neq="1.0")


def _balance(m, name):
    """Largest discrepancy relative to the largest flow, per budget location."""
    import pywfm
    b = pywfm.IWFMBudget(str(m.dir / "Results" / name))
    worst = {}
    try:
        for k, loc in enumerate(b.get_location_names(), start=1):
            df = b.get_values(k)
            cols = [c for c in df.columns if c != "Time"]
            scale = max(np.abs(df[c].to_numpy(dtype=float)).max() for c in cols)
            disc = [c for c in cols if "Discrepancy" in c]
            assert disc and scale > 0, (loc, cols)
            worst[loc] = max(np.abs(df[c].to_numpy(dtype=float)).max() for c in disc) / scale
    finally:
        b.close_budget_file()
    return worst


@pytest.mark.parametrize("version", ["4.0", "5.0"])
def test_inactive_nodes_run_and_balance(scenarios, version):
    """With a node inactive in layer 1 and another in layer 2 the model runs; the
    groundwater budget of every subregion balances and the final heads are
    finite."""
    m = scenarios.run(f"gw_inactive_{version}", _inactive if version == "4.0" else _v50, end=END)[0]
    worst = _balance(m, "GW.hdf")
    assert worst and max(worst.values()) < 1e-6, worst
    heads = out.final_state(m.dir / "Results" / "FinalGWHeads.out")
    assert heads.shape[1] == 2 and np.all(np.isfinite(heads))
