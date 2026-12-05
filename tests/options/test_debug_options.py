"""Screen, debugging and caching options: simulation KDEB (-1, 0, 1), CACHE
(values held in memory before time series output is written), the groundwater
file's KDEB (print the aquifer parameters at each node) and IHTPFLAG (TecPlot
output of heads or of depths to groundwater).

KDEB and CACHE only change what is echoed and when output buffers are flushed,
so every output file must be identical to the SampleModel's. The aquifer
parameter printout must show the parameters the groundwater file defines (one
parametric node, so the same values at every node and layer, after the
conversion factors). IHTPFLAG 2 must print ground surface elevation minus head
where IHTPFLAG 1 prints the head.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import outputs as out

END = "11/30/1990_24:00"
GW_MAIN = "GW/GW_MAIN.dat"
AQ_HEADER = "AQUIFER PARAMETER VALUES FOR EACH NODE"


@pytest.fixture(scope="module")
def base(scenarios):
    return scenarios.run("opt_base_2mo", end=END)[0]


def _quiet(m):
    m.set_main("KDEB", -1)
    m.set_main("CACHE", 1)
    h.set_tagged_value(m.sim / GW_MAIN, "KDEB", 0)


def _verbose(m):
    m.set_main("KDEB", 1)
    m.set_main("CACHE", 10000000)   # holds the whole run; 1e8 (800 MB a file) fails to allocate with many test workers


@pytest.mark.parametrize("name, setup", [("opt_quiet", _quiet), ("opt_verbose", _verbose)])
def test_outputs_do_not_depend_on_kdeb_and_cache(scenarios, base, name, setup):
    """KDEB -1 with a one-value cache, and KDEB 1 with a large cache: every output
    identical to the run with the SampleModel's KDEB 0 and CACHE 500000."""
    m, _ = scenarios.run(name, setup, end=END)
    diffs = h.output_differences(base.dir / "Results", m.dir / "Results")
    assert not diffs, "; ".join(diffs[:6])


def _parametric_values(path):
    """(PKH, PS, PN, PV, PL) for each layer from the groundwater file's single
    parametric grid node, times the group's factors FKH FS FN FV FL."""
    lines = [l for l in out._lines(path) if l.strip() and not out.is_comment(l)]
    i = next(k for k, l in enumerate(lines) if re.search(r"/\s*NGROUP\b", l))
    assert int(lines[i].split()[0]) == 1, "expected one parametric grid group"
    facts = [float(t) for t in lines[i + 1].split()[1:6]]
    j = next(k for k, l in enumerate(lines) if re.search(r"/\s*NDP\b", l))
    assert int(lines[j].split()[0]) == 1, "expected one parametric grid node"
    k = next(k for k in range(j + 1, len(lines)) if not lines[k].lstrip().startswith("*") and "/" not in lines[k])
    first = [float(t) for t in lines[k].split()[3:8]]
    second = [float(t) for t in lines[k + 1].split()[:5]]
    return np.array([first, second]) * np.array(facts)


def _printed_parameters(log):
    """{node: [[PKH PS PN PV PL] per layer]} from the aquifer parameter printout."""
    i = log.index(AQ_HEADER)
    rows, node = {}, None
    for line in log[i:].splitlines()[4:]:
        toks = line.split()
        if not toks:
            break
        try:
            vals = [float(t) for t in toks]
        except ValueError:
            break
        if len(vals) == 6:
            node = int(vals[0])
            rows[node] = [vals[1:]]
        elif len(vals) == 5 and node is not None:
            rows[node].append(vals)
        else:
            break
    return rows


def test_aquifer_parameters_are_printed(base):
    """Groundwater KDEB 1 (the SampleModel's): the messages list every node's
    parameters in each layer, equal to the parametric grid values times factors."""
    log = (base.dir / "runner.log").read_text(encoding="latin-1")
    assert AQ_HEADER in log
    rows = _printed_parameters(log)
    expected = _parametric_values(base.sim / GW_MAIN)
    n_nodes = len(base.nodes()[0])
    assert sorted(rows) == list(range(1, n_nodes + 1))
    got = np.array([rows[n] for n in sorted(rows)])
    assert got.shape == (n_nodes,) + expected.shape
    np.testing.assert_allclose(got, np.broadcast_to(expected, got.shape), rtol=1e-12)


def test_aquifer_parameters_not_printed_with_kdeb_0(scenarios):
    m, _ = scenarios.run("opt_quiet", _quiet, end=END)
    assert AQ_HEADER not in (m.dir / "runner.log").read_text(encoding="latin-1")


# ----------------------------------------------------------------------
# TecPlot output of depth to groundwater
# ----------------------------------------------------------------------
def _tecplot_zones(path):
    """{zone title (time stamp): values} of TecPlotGW.out. The first zone is in
    POINT format (x, y, one value per layer for each node); the others list the
    values layer by layer (BLOCK format, coordinates shared)."""
    zones, cur = {}, None
    for line in out._lines(path):
        m = re.match(r'\s*ZONE\s+T="([^"]+)"', line)
        if m:
            cur = m.group(1)
            zones[cur] = []
            continue
        if cur is None or not line.strip() or line.lstrip()[:1].isalpha():
            continue
        zones[cur].extend(line.split())
    return zones


def test_tecplot_depth_to_groundwater(scenarios, base):
    """IHTPFLAG 2: each time step's TecPlot values are ground surface elevation minus
    the head at the node and layer (GWHeadAll.out of the same step, 4 decimals;
    TecPlot prints 3). The other outputs do not change."""
    m, _ = scenarios.run("opt_depth", lambda m: h.set_tagged_value(m.sim / GW_MAIN, "IHTPFLAG", 2), end=END)
    diffs = [d for d in h.output_differences(base.dir / "Results", m.dir / "Results")
             if not d.startswith("TecPlotGW.out")]
    assert not diffs, "; ".join(diffs[:6])
    _, gse, _, _ = m.strata()
    n = len(gse)
    zones = _tecplot_zones(m.dir / "Results" / "TecPlotGW.out")
    heads = out.dated_rows(base.dir / "Results" / "GWHeadAll.out")
    checked = 0
    for date, toks in list(zones.items())[1:]:
        assert len(toks) == 2 * n, f"{date}: {len(toks)} values"
        depth, ud = out.tokens_to_arrays(toks)
        head, uh = out.tokens_to_arrays(heads[date])
        assert depth.size == head.size == 2 * n, date
        expected = np.tile(gse, 2) - head
        err = np.abs(depth - expected)
        tol = ud + uh + 1e-9 * np.abs(expected)
        assert np.all(err <= tol), f"{date}: max error {err.max()}"
        checked += 1
    assert checked == 61
