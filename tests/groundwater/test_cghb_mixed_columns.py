"""Constrained general head boundary conditions, some read from time series
columns and some given as constants in the same file.

Class_LayerBC.f90 reads the rows into one work variable and copies it into a
list: a row with time series column 0 must reset the column, or it keeps the
previous row's column and takes its head (and maximum flow) from that time
series instead of its own constant. Here the first row (node 158) takes its
head and maximum flow from time series columns and the second (node 305) has
constants; the same boundary conditions written all as constants give
identical results. The two rows' heads differ (300 and 285 ft), and so do their
maximum flows (3e5 and unlimited), so a second row that read the first row's
columns would change the results.
"""

import iwfm_harness as h
from iwfm_harness import groundwater as gw

END = "10/10/1990_24:00"
N_STEPS = 10
TS_ROW = (158, 1, 300.0, 1e5, 270.0, 3e5)        # node, layer, head, conductance, limiting head, max flow
CONST_ROW = (305, 1, 285.0, 5e4, -1e10, 1e30)
HYD = [(1, 158), (1, 305)]


def _with_hydrographs(m):
    gw.set_boundary_flow_nodes(m, gw.boundary_flow_nodes(m) + HYD)


def _all_constant(m):
    gw.add_constrained_general_head_bc(m, [(n, l, 0, hh, c, lh, 0, q) for n, l, hh, c, lh, q in (TS_ROW, CONST_ROW)])
    _with_hydrographs(m)


def _first_from_time_series(m):
    head, rows = gw.ts_bc(m)
    east = rows[0][1][0]
    n, l, hh, c, lh, q = TS_ROW
    gw.set_ts_bc(m, [(d, [east, hh, q]) for d in gw.daily_dates("10/01/1990", N_STEPS)], head[1], head[2])
    n2, l2, hh2, c2, lh2, q2 = CONST_ROW
    gw.add_constrained_general_head_bc(m, [(n, l, 2, 0.0, c, lh, 3, 0.0), (n2, l2, 0, hh2, c2, lh2, 0, q2)])
    _with_hydrographs(m)


def test_constant_row_after_time_series_row_keeps_its_constants(scenarios):
    a, _ = scenarios.run("cghb_mixed_const", setup=_all_constant, end=END)
    b, _ = scenarios.run("cghb_mixed_ts", setup=_first_from_time_series, end=END)
    diffs = h.output_differences(a.dir / "Results", b.dir / "Results")
    assert not diffs, "; ".join(diffs[:6])
    # both rows act: the boundary flow hydrographs of the two nodes are not zero
    _, q = gw.read_ts_output(a.dir / "Results" / "BoundaryFlow.out")
    assert q.shape[0] == N_STEPS and (q[:, 0, -2] != 0).all() and (q[:, 0, -1] != 0).all()
