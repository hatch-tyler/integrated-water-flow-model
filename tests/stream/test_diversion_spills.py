"""Diversion spills into a stream node (Class_AppDiverBypass.f90
GetDiversionSpillsIntoAllNodes, GetDiversionSpillsIntoSomeNodes,
GetDiversionSpillsIntoAllReaches).

The SampleModel's diversions spill nothing (FRACSL 0, spill location outside the
model). Here diversion 1 (stream node 9) spills a tenth of its column (its
recoverable and non-recoverable losses are a hundredth each and its delivery 0.98
of the same column, so a tenth over 1.1 of the diversion) into stream node 19
(reach 3, a stream node budget node); supply adjustment is off. The spill must
enter stream node 19: the "Diversion Spills" column of node 19's budget and of
reach 3's budget is the spill of each time step, and no other node or reach
receives one.
"""
import re

import h5py
import numpy as np
import pytest

import iwfm_harness as h

END = "10/31/1990_24:00"        # one month
SPILL_FRACTION = 0.1 / (0.01 + 0.01 + 0.1 + 0.98)
SPILLS = "Diversion Spills (+)"


def _edit(path, pattern, repl):
    lines = h._read(path)
    pat = re.compile(pattern)
    hits = [i for i, line in enumerate(lines) if not h._is_comment(line) and pat.search(line)]
    assert len(hits) == 1, (path, pattern, len(hits))
    lines[hits[0]] = pat.sub(repl, lines[hits[0]])
    h._write(path, lines)


def _spill_into_node19(m):
    m.set_main("KOPTDV", "00")
    path = m.diversion_spec_file
    # diversion 1: FRACSL 0.0 -> 0.1 (ICOLSL is column 1)
    _edit(path, r"^(\s*1\s+9\s+0\s+0\.0\s+1\s+0\.01\s+1\s+0\.01\s+1\s+)0\.0(\s)", r"\g<1>0.1\2")
    # spill location of diversion 1: outside (0) -> stream node 19
    _edit(path, r"^(\s*1\s+1\s+)0(\s+1\.0\s*)$", r"\g<1>19\2")


@pytest.fixture(scope="module")
def spill_run(scenarios):
    return scenarios.run("div_spill_node19", _spill_into_node19, end=END)


def _budget(m, name):
    """{location name: (time steps x columns)} and the column titles of a budget file."""
    with h5py.File(m.dir / "Results" / name, "r") as f:
        cols = [c.decode().strip() for c in f["Attributes"].attrs["LocationData1%cFullColumnHeaders"][1:]]
        names = [n.decode().strip() for n in f["Attributes/cLocationNames"][()]]
        return {n: f[n][()] for n in names}, cols


def test_spill_enters_its_stream_node(spill_run):
    """Node 19's budget receives diversion 1's spill (a tenth over 1.1 of its actual
    diversion) every step; nodes 1 and 8 receive none."""
    m, r = spill_run
    spill = r["div_act"][:, 0] * SPILL_FRACTION
    assert spill.max() > 0
    data, cols = _budget(m, "StrmNodeBud.hdf")
    j = cols.index(SPILLS)
    np.testing.assert_allclose(data["NODE 19"][:, j], spill, rtol=1e-10)
    for node in ("NODE 1", "NODE 8"):
        assert np.all(data[node][:, j] == 0.0), node


def test_spill_enters_its_reach(spill_run):
    """Reach 3 (stream nodes 17-23) receives the spill, reaches 1 and 2 none; the
    reach budgets still balance (to the convergence tolerance: the SampleModel's
    reach 1 budget is off by up to 6e-6 of its largest flow without spills too)."""
    m, r = spill_run
    spill = r["div_act"][:, 0] * SPILL_FRACTION
    data, cols = _budget(m, "StrmBud.hdf")
    j = cols.index(SPILLS)
    reach = {int(re.search(r"REACH (\d+)", n).group(1)): v for n, v in data.items()}
    np.testing.assert_allclose(reach[3][:, j], spill, rtol=1e-10)
    assert np.all(reach[1][:, j] == 0.0) and np.all(reach[2][:, j] == 0.0)
    k = cols.index("Discrepancy (=)")
    for rid, v in reach.items():
        assert np.abs(v[:, k]).max() <= 1e-5 * np.abs(v).max(), rid
