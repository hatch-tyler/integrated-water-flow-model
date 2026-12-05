"""Specified head boundary conditions outside the aquifer, and none at all.

- A specified head below the bottom of its aquifer layer cannot be held: IWFM
  warns and holds the layer bottom instead, for a constant head
  (Class_LayerBC.f90 LayerBC_InitSpecifiedHeadBC) and for a head read from the
  time series file (LayerBC_SetTSBoundaryConditions). The SampleModel holds
  290 ft on its west edge and the time series (310 ft) on its east edge, both
  in layer 1 (bottom 0 ft there); here node 1 is given -50 ft and the time
  series -500 ft: the final heads there are 0 ft.
- A specified head file listing no boundary conditions (NHB 0) is accepted:
  the model then has no boundary inflow.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, outputs as out

END = "10/05/1990_24:00"


def _below_bottom(m):
    rows, fact = gw.specified_heads(m)
    rows = [(n, l, c, "-50.0" if n == "1" else hd) for n, l, c, hd in rows]
    gw.set_specified_heads(m, rows, fact)
    head, ts_rows = gw.ts_bc(m)
    gw.set_ts_bc(m, [(d, ["-500.0"] * len(v)) for d, v in ts_rows], facths=head[1], factqts=head[2])


@pytest.fixture(scope="module")
def below(scenarios):
    return scenarios.run("bc_below_bottom", _below_bottom, end=END)[0]


def test_heads_below_aquifer_bottom_are_raised_to_it(below):
    """Node 1 (constant -50 ft) and the time series nodes (-500 ft) hold the layer
    1 bottom, 0 ft, with a warning for each kind."""
    rows, _ = gw.specified_heads(below)
    ts_nodes = [int(n) for n, l, c, _ in rows if int(c) > 0 and l == "1"]
    assert ts_nodes
    ids, _, _, bots = below.strata()
    pos = {int(n): k for k, n in enumerate(ids)}
    heads = out.final_state(below.dir / "Results" / "FinalGWHeads.out")
    for n in [1] + ts_nodes:
        assert bots[0][pos[n]] == 0.0
        assert heads[pos[n], 0] == 0.0, (n, heads[pos[n]])
    log = re.sub(r"\s*\n\s*\*?\s*", " ", (below.dir / "runner.log").read_text(encoding="latin-1"))
    assert "Specified head at boundary node 1 in layer 1 is below the bottom of the aquifer." in log
    assert re.search(r"is below the bottom elevation of the layer\.\s+Specified head\s+=\s+-500\.000", log)


def _boundary_inflow(m):
    import pywfm
    b = pywfm.IWFMBudget(str(m.dir / "Results" / "GW.hdf"))
    try:
        names = b.get_location_names()
        df = b.get_values(len(names))           # entire model area
        return df[[c for c in df.columns if "Boundary Inflow" in c][0]].to_numpy(dtype=float)
    finally:
        b.close_budget_file()


def test_no_specified_heads(scenarios):
    """NHB 0 (and no boundary flow hydrographs, which need boundary nodes), and no
    small watersheds: nothing enters across the boundary, so the groundwater
    budget has no boundary inflow."""
    def setup(m):
        h._write(m.sim / gw.SPEC_HEAD, ["C  no specified heads\n", "     0                         / NHB\n"])
        gw.set_boundary_flow_nodes(m, [])
        # small watershed base flows enter as boundary inflow too: no small watersheds
        lines = h._read(m.main)
        hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and re.match(r"\s*SWShed\.dat\s+/\s*6:", l)]
        assert len(hits) == 1
        lines[hits[0]] = re.sub(r"SWShed\.dat", "          ", lines[hits[0]])
        h._write(m.main, lines)
    m = scenarios.run("bc_none", setup, end=END)[0]
    q = _boundary_inflow(m)
    assert len(q) == 5 and np.all(q == 0.0), q
