"""Stream-aquifer interaction options in every stream version.

The SampleModel connects each stream node to one gw node, disconnects stream and
aquifer at the top of the stream bed (INTRCTYPE 1) and applies all of the
stream-aquifer flow to the gw node. These tests turn on what it leaves out
(Class_StrmGWConnector_v4*.f90 / _v50.f90 CompileConductance, ReadFractionsForGW):

- INTRCTYPE 2 (disconnection at the bottom of the bed) with a bed so thick at
  stream node 1 that it reaches below the top aquifer layer: IWFM warns and
  thins the bed to the layer bottom;
- a fraction of the interaction at stream node 8 applied to its gw node
  (NSTRPINT, "partial stream-aquifer interaction" for nodes at the model
  boundary): the stream budget reports the rest as "Gain from GW_Outside
  Model", and the groundwater budget receives only the inside part;
- files written before INTRCTYPE existed (4.x: the main file ends after the bed
  parameters; v5.0: three lines in the FACTK block) run as INTRCTYPE 1;
- bed parameter rows in any order (IWFM finds each row's stream node by its ID);
- v4.21's ranked gw nodes: a second gw node at a stream node is flooded after
  the first (rank 2) or with it (rank 1), sharing the wetted perimeter by the
  length of grid each represents.

The versions are checked against each other where they describe the same system:
v4.1 must reproduce v4.0 exactly and v4.21 v4.2 (iwfm_harness.stream).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import stream

END = "12/31/1990_24:00"    # three months
THICK_NODE = 1              # stream node whose bed is made thicker than the top layer
PARTIAL_NODE = 8            # stream node budget location given a partial interaction
PARTIAL_FRACTION = 0.25
THICK_BED = "5000.0"        # ft


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)[0]


def _setup(*steps):
    def setup(m):
        for s in steps:
            s(m)
    return setup


@pytest.fixture(scope="module")
def pywfm():
    import pywfm
    return pywfm


def _budget(pywfm, model, name):
    """{location name: DataFrame} of a budget file."""
    b = pywfm.IWFMBudget(str(model.dir / "Results" / name))
    try:
        return {n: b.get_values(i) for i, n in enumerate(b.get_location_names(), start=1)}
    finally:
        b.close_budget_file()


def _same_outputs(a, b, ignore=()):
    diffs = [d for d in h.output_differences(a.dir / "Results", b.dir / "Results")
             if not any(d.startswith(p) for p in ignore)]
    assert not diffs, "outputs differ:\n" + "\n".join(diffs[:20])


# ----------------------------------------------------------------------
# INTRCTYPE 2, a bed thicker than the top layer, partial interaction
# ----------------------------------------------------------------------
# column of DSTRM in the bed parameter rows of each version's main file
# (4.0 IR CSTRM DSTRM WETPR, 4.1/5.0 IR CSTRM DSTRM; 4.2 and 4.21 below)
def _thick_bed_4x(column):
    return lambda m: stream.set_bed_parameter(m, THICK_NODE, column, THICK_BED)


def _thick_bed_v42(m):
    path = m.sim / "Stream" / stream.MAIN_FILE
    lines = h._read(path)
    i = stream._v42_bed_row(lines, path, THICK_NODE)        # IR WETPR IGW CSTRM DSTRM
    f = lines[i].split()
    f[4] = THICK_BED
    lines[i] = stream._row(f)
    h._write(path, lines)


def _thick_bed_v421(m):
    path = m.sim / "Stream" / stream.MAIN_FILE
    lines = h._read(path)
    d = stream._data_index(lines)
    k = next(j for j, i in enumerate(d) if stream._tag(lines[i]) == "FACTL")
    i = next(i for i in d[k + 1:] if lines[i].split()[0] == str(THICK_NODE))   # IR IGW CSTRM DSTRM
    f = lines[i].split()
    f[3] = THICK_BED
    lines[i] = stream._row(f)
    h._write(path, lines)


def _options(m):
    stream.set_interaction_type(m, 2)
    stream.set_partial_interaction(m, {PARTIAL_NODE: PARTIAL_FRACTION})


VERSIONS = {
    "4.0": _setup(_options, _thick_bed_4x(2)),
    "4.1": _setup(stream.convert_to_v41, _options, _thick_bed_4x(2)),
    "4.2": _setup(stream.convert_to_v42, _options, _thick_bed_v42),
    "4.21": _setup(stream.convert_to_v421, _options, _thick_bed_v421),
    "5.0": _setup(lambda m: stream.convert_to_v50(m, interaction_type=2),
                  lambda m: stream.set_partial_interaction(m, {PARTIAL_NODE: PARTIAL_FRACTION}),
                  _thick_bed_4x(2)),
}


@pytest.fixture(scope="module")
def options(scenarios):
    return {v: _run(scenarios, f"sgw_opt_{v}", s) for v, s in VERSIONS.items()}


def test_v41_reproduces_v40_with_the_options(options):
    """INTRCTYPE 2, the thinned bed and the partial interaction are the same
    numbers in v4.1 as in v4.0."""
    _same_outputs(options["4.0"], options["4.1"])


def test_v421_reproduces_v42_with_the_options(options):
    _same_outputs(options["4.2"], options["4.21"])


@pytest.mark.parametrize("version", sorted(VERSIONS))
def test_thick_bed_is_thinned_with_a_warning(options, version):
    """With INTRCTYPE 2 a bed reaching below the top aquifer layer is thinned to
    it, with a warning naming the stream node and its gw node (433)."""
    log = (options[version].dir / "runner.log").read_text(encoding="latin-1")
    assert (f"Stream bed thickness at stream node {THICK_NODE} and GW node 433 penetrates "
            "into second active aquifer layer!") in " ".join(log.split()), version
    assert "It is adjusted to penetrate only into the top active layer." in " ".join(log.split())


@pytest.mark.parametrize("version", sorted(VERSIONS))
def test_partial_interaction_splits_the_gain_from_groundwater(options, pywfm, version):
    """At stream node 8 only a quarter of the stream-aquifer flow reaches its gw
    node: in the stream budget the node's flow is split 1:3 between "Gain from
    GW_Inside Model" and "Gain from GW_Outside Model"; every other node has
    nothing outside, and the groundwater budget gains from streams what the
    stream reaches lose inside the model."""
    m = options[version]
    nodes = _budget(pywfm, m, "StrmNodeBud.hdf")
    inside, outside = "Gain from GW_Inside Model (+)", "Gain from GW_Outside Model (+)"
    node = nodes[f"NODE {PARTIAL_NODE}"]
    q_in, q_out = node[inside].to_numpy(), node[outside].to_numpy()
    assert np.abs(q_in).max() > 0
    np.testing.assert_allclose(q_out, 3.0 * q_in, rtol=1e-10, atol=1e-6 * np.abs(q_out).max())
    for name, v in nodes.items():
        if name != f"NODE {PARTIAL_NODE}":
            assert not v[outside].to_numpy().any(), name
    reaches = _budget(pywfm, m, "StrmBud.hdf")
    strm_inside = sum(v[inside].to_numpy() for v in reaches.values())
    gw = _budget(pywfm, m, "GW.hdf")["ENTIRE MODEL AREA"]["Gain from Stream (+)"].to_numpy()
    np.testing.assert_allclose(gw, -strm_inside, rtol=1e-9, atol=1e-9 * np.abs(gw).max())


# ----------------------------------------------------------------------
# files written before INTRCTYPE existed; bed parameter rows in any order
# ----------------------------------------------------------------------
@pytest.fixture(scope="module")
def v40(scenarios):
    return _run(scenarios, "sgw_v40", None)


@pytest.fixture(scope="module")
def v50(scenarios):
    return _run(scenarios, "sgw_v50", stream.convert_to_v50)


def test_v40_main_file_without_interaction_type(v40, scenarios):
    """A v4.0 main file ending after the bed parameters (no INTRCTYPE, no stream
    evaporation section) runs as the SampleModel, whose INTRCTYPE is 1."""
    old = _run(scenarios, "sgw_v40_old_format", stream.truncate_after_bed_parameters)
    _same_outputs(v40, old)


def test_v50_without_interaction_type(v50, scenarios):
    """A v5.0 FACTK block of three lines (no INTRCTYPE) means INTRCTYPE 1."""
    old = _run(scenarios, "sgw_v50_old_format", _setup(stream.convert_to_v50, stream.drop_interaction_type_v50))
    _same_outputs(v50, old)


def test_v40_bed_rows_in_any_order(v40, scenarios):
    rev = _run(scenarios, "sgw_v40_reversed", stream.reverse_bed_rows)
    _same_outputs(v40, rev)


def test_v50_bed_rows_in_any_order(v50, scenarios):
    """v5.0 too: each row's conductance uses the length of its own stream node."""
    rev = _run(scenarios, "sgw_v50_reversed", _setup(stream.convert_to_v50, stream.reverse_bed_rows))
    _same_outputs(v50, rev)


# ----------------------------------------------------------------------
# v4.2: a stream node without conductance
# ----------------------------------------------------------------------
def test_v42_stream_node_without_conductance(scenarios, pywfm):
    """A v4.2 stream node whose (only) gw node has zero conductivity exchanges
    nothing with the aquifer; its neighbours still do."""
    def setup(m):
        stream.convert_to_v42(m)
        path = m.sim / "Stream" / stream.MAIN_FILE
        lines = h._read(path)
        i = stream._v42_bed_row(lines, path, 1)            # IR WETPR IGW CSTRM DSTRM
        f = lines[i].split()
        f[3] = "0.0"
        lines[i] = stream._row(f)
        h._write(path, lines)
    m = _run(scenarios, "sgw_v42_no_conductance", setup)
    nodes = _budget(pywfm, m, "StrmNodeBud.hdf")
    assert not nodes["NODE 1"]["Gain from GW_Inside Model (+)"].to_numpy().any()
    assert nodes["NODE 8"]["Gain from GW_Inside Model (+)"].to_numpy().any()


# ----------------------------------------------------------------------
# v4.21: ranked gw nodes
# ----------------------------------------------------------------------
STRM_NODE, EXTRA_GW_NODE = 1, 432     # stream node 1 sits on gw node 433; 432 is next to it

# outputs that change with the set of gw nodes the streams touch, not with the flows
# (see test_stream_versions.py)
_GW_NODE_LAYOUT = ("GW_ZBud.hdf/Attributes/Layer1_ElemDataColumns", "GW_ZBud.hdf/Layer_1/Streams_",
                   "TecPlotGW.out", "TecPlotGWVelocities.out")


def _two_gw_nodes(ranks):
    def setup(m):
        stream.convert_to_v421(m)
        stream.add_gw_node_v421(m, STRM_NODE, EXTRA_GW_NODE, ranks, "0.0", "1.0")
    return setup


def _wetted_perimeter_v421(node, value):
    """Set the wetted perimeter column of ``node``'s v4.21 rating table."""
    def setup(m):
        pp = stream._PPStream(m.pp / stream.PP_FILE)
        rows = dict(pp.table_rows)[node]
        for i in rows:
            f = pp.lines[i].split()
            f[-1] = value
            pp.lines[i] = stream._row(f)
        pp.write()
    return setup


@pytest.fixture(scope="module")
def v421(scenarios):
    return _run(scenarios, "sgw_v421", stream.convert_to_v421)


def test_v421_second_gw_node_flooded_later_changes_nothing(v421, scenarios):
    """A gw node of rank 2 is flooded only once the rank 1 node's share of the
    channel (half its grid length, far wider than the 150 ft wetted perimeter) is
    under water: never here, so the results are v4.21's with one gw node."""
    two = _run(scenarios, "sgw_v421_rank12", _two_gw_nodes((1, 2)))
    _same_outputs(v421, two, ignore=_GW_NODE_LAYOUT)


def test_v421_gw_nodes_of_one_rank_share_the_wetted_perimeter(scenarios):
    """Two gw nodes of the same rank share the wetted perimeter by the grid length
    each represents: neighbours, so half each. With the second one's conductivity
    zero that is a single gw node with half the wetted perimeter."""
    two = _run(scenarios, "sgw_v421_rank11", _two_gw_nodes((1, 1)))
    half = _run(scenarios, "sgw_v421_wp_half",
                _setup(stream.convert_to_v421, _wetted_perimeter_v421(STRM_NODE, "75.0")))
    _same_outputs(half, two, ignore=_GW_NODE_LAYOUT)
