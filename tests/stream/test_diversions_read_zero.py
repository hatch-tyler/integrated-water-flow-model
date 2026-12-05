"""Diversions that read nothing (Class_AppDiverBypass.f90 ReadTSData: the shares
of the losses and spills of a diversion that reads zero).

In October diversion 1 (stream node 9, the only diversion of reach 1) reads its
data column set to zero, and diversion 4 (stream node 22) has all of its
fractions zero (recoverable and non-recoverable losses, spills and delivery);
supply adjustment is off. Neither may divert anything: required and actual
diversions are zero at every step and reach 1's budget has no diversion, while
the other diversions still divert.
"""
import re

import h5py
import numpy as np
import pytest

import iwfm_harness as h

END = "10/31/1990_24:00"        # October


def _edit(path, pattern, repl):
    lines = h._read(path)
    pat = re.compile(pattern)
    hits = [i for i, line in enumerate(lines) if not h._is_comment(line) and pat.search(line)]
    assert len(hits) == 1, (path, pattern, len(hits))
    lines[hits[0]] = pat.sub(repl, lines[hits[0]])
    h._write(path, lines)


def _zero_diversions(m):
    m.set_main("KOPTDV", "00")
    # column 1 of the diversion data file zero in October
    _edit(m.sim / "Stream" / "Diversions.dat", r"^(10/31/4000_24:00\s+)3\.0", r"\g<1>0.0")
    # diversion 4: FRACNL 0.01 -> 0, FRACDL 0.99 -> 0 (FRACRL and FRACSL are 0 already)
    _edit(m.diversion_spec_file, r"^(\s*4\s+22\s+0\s+0\.0\s+4\s+0\.00\s+4\s+)0\.01(\s+4\s+0\.0\s+0\s+0\s+4\s+)0\.99",
          r"\g<1>0.0\g<2>0.0")


@pytest.fixture(scope="module")
def zero_run(scenarios):
    return scenarios.run("div_read_zero", _zero_diversions, end=END)


def test_diversions_reading_nothing_divert_nothing(zero_run):
    """Diversions 1 and 4 are required and divert nothing; diversions 2, 3 and 5
    divert."""
    _, r = zero_run
    ids = list(r["div_ids"])
    for d in (1, 4):
        k = ids.index(d)
        assert np.all(r["div_req"][:, k] == 0.0) and np.all(r["div_act"][:, k] == 0.0), d
    for d in (2, 3, 5):
        assert r["div_act"][:, ids.index(d)].max() > 0, d


def test_reach_without_diversion_flow(zero_run):
    """Reach 1's budget has no diversion (diversion 1 is its only one)."""
    m, _ = zero_run
    with h5py.File(m.dir / "Results" / "StrmBud.hdf", "r") as f:
        cols = [c.decode().strip() for c in f["Attributes"].attrs["LocationData1%cFullColumnHeaders"][1:]]
        reach1 = [n for n in f if n.endswith("(REACH 1)")][0]
        d = f[reach1][()]
    assert np.all(d[:, cols.index("Diversion (-)")] == 0.0)
