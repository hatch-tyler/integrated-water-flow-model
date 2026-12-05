"""Supply adjustment of a diversion that has a maximum (SupplyAdjustment.f90
TagAdjustableSupplies: a supply at its maximum is not increased).

Diversions are adjusted to meet demand (KOPTDV 01). Diversion 2 (urban, stream
node 12) is limited to a quarter of diversion data column 6 (6 taf a month, so
1.5 taf in a month; ICDVMAX 6, FDVMAX 0.25). Adjusted, it may be raised to meet
its demand but never above that maximum.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h

END = "12/31/1990_24:00"
TAF = 43560000.0


def _edit(path, pattern, repl):
    lines = h._read(path)
    pat = re.compile(pattern)
    hits = [i for i, line in enumerate(lines) if not h._is_comment(line) and pat.search(line)]
    assert len(hits) == 1, (path, pattern, len(hits))
    lines[hits[0]] = pat.sub(repl, lines[hits[0]])
    h._write(path, lines)


def _capped(m):
    m.set_main("KOPTDV", "01")
    _edit(m.diversion_spec_file, r"^(\s*2\s+12\s+)0(\s+)0\.0(\s)", r"\g<1>6\g<2>0.25\3")


@pytest.fixture(scope="module")
def capped_run(scenarios):
    return scenarios.run("adjust_capped_div2", _capped, end=END)


def test_adjusted_diversion_stays_below_its_maximum(capped_run):
    """Every step diversion 2 is required at most its maximum (1.5 taf over the
    month's days), and the adjustment takes it there."""
    _, r = capped_run
    days = np.array([h.days_in_month(d) for d in r["dates"]], dtype=float)
    cap = 0.25 * 6.0 * TAF / days
    req = r["div_req"][:, list(r["div_ids"]).index(2)]
    assert np.all(req <= cap * (1.0 + 1e-12))
    assert np.any(np.isclose(req, cap, rtol=1e-12)), "diversion 2 never reached its maximum"
