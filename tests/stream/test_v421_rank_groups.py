"""Stream v4.21: gw nodes of a stream node flooded in rank groups, with an
earlier stream node that also has several gw nodes.

StrmGWConnector_v421 shares a stream node's wetted perimeter among its gw nodes
rank by rank (gw nodes sorted by rank): each group of equal rank takes its
share of the channel width (rDistFrac: half the length of each grid face to
another of the node's gw nodes) in full while the wetted perimeter lasts; the
group the wetted perimeter runs out in shares the rest in proportion to those
lengths; later ranks get none. The rank of the first group must be taken from
the node's own list: the loop runs over all stream nodes, and the rank the
previous multi-gw-node stream node finished on would otherwise start the
grouping.

Ranks only order the flooding, so their values beyond that order do not
matter. Stream node 1 (gw node 433) gets gw node 432 at rank 2 and a wetted
perimeter of 5000 ft (more than 433's 3281 ft share, so its grouping ends on
rank 2). Stream node 2 (gw node 412, the middle of 411-412-413, one grid
length 6562 ft apart) gets 411 at rank 1 and 413 at rank 2 or, in the other
run, rank 3: with the SampleModel's 150 ft wetted perimeter the rank 1 group
(412 and 411, 9842 ft) is never filled, so 413 is never flooded and the two
runs must be identical. Had stream node 2 started on rank 2 (stream node 1's
last), 412 or 411 alone would make the first group and take the whole wetted
perimeter, and 413 would share with the other: the rank 2 run would differ.
"""

import iwfm_harness as h
from iwfm_harness import stream

END = "10/31/1990_24:00"
A_NODE, A_EXTRA, A_WETPR = 1, 432, "5000.0"
B_NODE, B_EXTRA = 2, (411, 413)


def _wetted_perimeter_v421(m, node, value):
    pp = stream._PPStream(m.pp / stream.PP_FILE)
    for i in dict(pp.table_rows)[node]:
        f = pp.lines[i].split()
        f[-1] = value
        pp.lines[i] = stream._row(f)
    pp.write()


def _bed_parameters(m, node):
    """(CSTRM, DSTRM) of the stream node's first gw node, as text."""
    lines = h._read(stream._main_path(m))
    rows = [l.split() for l in lines if not h._is_comment(l) and len(l.split()) == 4 and l.split()[0] == str(node)]
    assert len(rows) == 1, rows
    return rows[0][2], rows[0][3]


def _add_two_gw_nodes(m, node, gw_nodes, ranks, cstrm, dstrm):
    """As stream.add_gw_node_v421, for two further gw nodes: preprocessor
    ``IR IGW1 IGW2 IGW3 RANK1 RANK2 RANK3``; main file ``IGW CSTRM DSTRM`` rows."""
    # not through stream._PPStream, which expects one gw node per stream node row
    pp_path = m.pp / stream.PP_FILE
    pp_lines = h._read(pp_path)
    hits = [k for k, l in enumerate(pp_lines) if not h._is_comment(l) and l.split()[:1] == [str(node)]
            and len(l.split()) == 2]
    assert len(hits) == 1, hits
    i = hits[0]
    pp_lines[i] = pp_lines[i].rstrip() + "   " + "   ".join(map(str, list(gw_nodes) + list(ranks))) + "\n"
    h._write(pp_path, pp_lines)
    path = stream._main_path(m)
    lines = h._read(path)
    hits = [k for k, l in enumerate(lines) if not h._is_comment(l) and len(l.split()) == 4 and l.split()[0] == str(node)]
    assert len(hits) == 1
    for j, g in enumerate(gw_nodes):
        lines.insert(hits[0] + 1 + j, stream._row([str(g), cstrm, dstrm]))
    h._write(path, lines)


def _setup(third_rank):
    def setup(m):
        stream.convert_to_v421(m)
        _wetted_perimeter_v421(m, A_NODE, A_WETPR)
        ca, da = _bed_parameters(m, A_NODE)
        cb, db = _bed_parameters(m, B_NODE)
        # stream.add_gw_node_v421 parses the stream file, which expects one gw node per
        # stream node: stream node 1's extra node first, then stream node 2's two
        stream.add_gw_node_v421(m, A_NODE, A_EXTRA, (1, 2), ca, da)
        _add_two_gw_nodes(m, B_NODE, B_EXTRA, (1, 1, third_rank), cb, db)
    return setup


def test_unflooded_rank_value_does_not_matter(scenarios):
    a, _ = scenarios.run("v421_ranks_112", _setup(2), end=END)
    b, _ = scenarios.run("v421_ranks_113", _setup(3), end=END)
    diffs = h.output_differences(a.dir / "Results", b.dir / "Results")
    assert not diffs, "; ".join(diffs[:6])
