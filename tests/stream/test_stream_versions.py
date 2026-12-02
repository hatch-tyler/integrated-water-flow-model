"""Stream component v4.1, v4.2 and v4.21, checked against the SampleModel's v4.0.

The SampleModel's stream component is v4.0: one groundwater node per stream
node, a constant wetted perimeter (WETPR) per node. iwfm_harness.stream writes
the same system in the other 4.x versions (see its docstring for what each one
reads):

- v4.1 takes the wetted perimeter from a rating table column; a constant
  column is the v4.0 system, and v4.1 computes it in the same floating point
  operations, so every output must be identical.
- v4.2 lets a stream node interact with several groundwater nodes; with one gw
  node per stream node it is the v4.0 system. v4.2 and v4.21 start the
  Newton iterations from stream heads 2 ft above the stream bed
  (Class_AppStream_v42.f90 and Class_AppStream_v421.f90 SetDynamicComponent)
  where v4.0 and v4.1 start at the bed, so they converge to the same solution
  from a different first guess: equal within the convergence criterion, not
  bit for bit. The first time step already differs (default STOPC 1e-4: a
  diversion at stream node 12 is reported short in v4.2 and not in v4.0); with
  STOPC 1e-9 the outputs agree to round-off.
- v4.21 is v4.2 with the wetted perimeter as a rating table column (as v4.1)
  and gw nodes ranked by flooding order; with a constant column and one gw node
  per stream node it is the v4.2 system with the same starting heads, so its
  outputs must equal v4.2's exactly.

v4.2's several gw nodes per stream node are then checked against edits with
the same effect, and stream evaporation (area = wetted perimeter x length) is
checked in every version, since the SampleModel simulates none.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import stream

END = "03/31/1991_24:00"   # six months: the wet season, irrigation starting
TIGHT_STOPC = "1e-9"       # head convergence (ft) at which v4.2 matches v4.0 to round-off
ET_COLUMN = 7              # ET.dat column used as the stream evaporation rate


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)[0]


def _setup(*steps):
    def setup(m):
        for s in steps:
            s(m)
    return setup


def _tight(m):
    m.set_main("STOPC", TIGHT_STOPC)


def _evap(m):
    stream.add_stream_evaporation(m, ET_COLUMN)


def _stream_version(model):
    """The stream component version recorded in the stream reach budget."""
    data = (model.dir / "Results" / "StrmBud.hdf").read_bytes()
    found = set(re.findall(rb"(\d\.\d+)-\d{4}\.\d+\.\d+", data))
    assert len(found) == 1, found
    return found.pop().decode()


def _assert_same(a, b, ignore=()):
    diffs = [d for d in h.output_differences(a.dir / "Results", b.dir / "Results")
             if not any(d.startswith(p) for p in ignore)]
    assert not diffs, "outputs differ:\n" + "\n".join(diffs[:20])


def _hdf(path):
    import h5py
    out = {}
    with h5py.File(path, "r") as f:
        f.visititems(lambda n, o: out.__setitem__(n, o[()]) if isinstance(o, h5py.Dataset) else None)
    return out


def _assert_close(a, b, rtol):
    """Every numeric HDF dataset of two Results folders equal within rtol times the
    dataset's largest value."""
    bad = []
    for p in sorted((a.dir / "Results").glob("*.hdf")):
        da, db = _hdf(p), _hdf(b.dir / "Results" / p.name)
        assert set(da) == set(db), p.name
        for k, x in da.items():
            y = db[k]
            if x.dtype.kind not in "fiu":
                if not np.array_equal(x, y):
                    bad.append(f"{p.name}/{k}: differs")
                continue
            scale = np.abs(x).max() if x.size else 0.0
            err = np.abs(x.astype(float) - y.astype(float)).max() if x.size else 0.0
            if x.shape != y.shape or err > rtol * scale:
                bad.append(f"{p.name}/{k}: max difference {err:.3g} (largest value {scale:.3g})")
    assert not bad, "outputs differ:\n" + "\n".join(bad[:20])


# ----------------------------------------------------------------------
# scenarios
# ----------------------------------------------------------------------
@pytest.fixture(scope="module")
def v40(scenarios):
    return _run(scenarios, "strm_v40", None)


@pytest.fixture(scope="module")
def v42(scenarios):
    return _run(scenarios, "strm_v42", stream.convert_to_v42)


# ----------------------------------------------------------------------
# v4.1 and v4.21: the wetted perimeter as a rating table column
# ----------------------------------------------------------------------
def test_v41_reproduces_v40(v40, scenarios):
    """A constant wetted perimeter column in v4.1 is v4.0's WETPR."""
    v41 = _run(scenarios, "strm_v41", stream.convert_to_v41)
    assert _stream_version(v41) == "4.1"
    _assert_same(v40, v41)


def test_v41_stream_evaporation_reproduces_v40(scenarios):
    """Stream evaporation over wetted perimeter x length: v4.1 evaluates the
    perimeter from its rating table, v4.0 uses WETPR."""
    v40 = _run(scenarios, "strm_v40_evap", _evap)
    v41 = _run(scenarios, "strm_v41_evap", _setup(stream.convert_to_v41, _evap))
    _assert_same(v40, v41)


def test_v421_reproduces_v42(v42, scenarios):
    """v4.21 with a constant wetted perimeter column and unranked single gw nodes is v4.2."""
    v421 = _run(scenarios, "strm_v421", stream.convert_to_v421)
    assert _stream_version(v421) == "4.21"
    _assert_same(v42, v421)


# ----------------------------------------------------------------------
# v4.2 against v4.0
# ----------------------------------------------------------------------
def test_v42_runs_v42(v42):
    assert _stream_version(v42) == "4.2"


def test_v42_matches_v40_when_converged(scenarios):
    """v4.2 starts from different stream heads (see the module docstring), so it
    matches v4.0 only to the convergence criterion; tightened to 1e-9 ft, to
    round-off."""
    v40 = _run(scenarios, "strm_v40_tight", _tight)
    v42 = _run(scenarios, "strm_v42_tight", _setup(stream.convert_to_v42, _tight))
    _assert_close(v40, v42, rtol=1e-10)


def test_v42_stream_evaporation_reproduces_v421(scenarios):
    """With stream evaporation v4.2 must still be v4.21 (constant wetted perimeter)."""
    v42 = _run(scenarios, "strm_v42_evap", _setup(stream.convert_to_v42, _evap))
    v421 = _run(scenarios, "strm_v421_evap", _setup(stream.convert_to_v421, _evap))
    _assert_same(v421, v42)


# ----------------------------------------------------------------------
# v4.2: several gw nodes at a stream node
# ----------------------------------------------------------------------
STRM_NODE, GW_NODE, EXTRA_GW_NODE = 1, 433, 432   # stream node 1 sits on gw node 433; 432 is next to it

# outputs that change with the set of gw nodes the streams touch, not with the flows:
# the zone budget's stream columns (an element with an extra gw node gets a column, of
# zeros here) and the stream lines drawn in the Tecplot files (test_v42_tecplot_...)
_GW_NODE_LAYOUT = ("GW_ZBud.hdf/Attributes/Layer1_ElemDataColumns", "GW_ZBud.hdf/Layer_1/Streams_",
                   "TecPlotGW.out", "TecPlotGWVelocities.out")


def _assert_zone_budget_streams_same(a, b):
    """GW zone budget stream flows equal, once columns of zeros (elements whose gw
    nodes take no stream flow) are left out."""
    za, zb = _hdf(a.dir / "Results" / "GW_ZBud.hdf"), _hdf(b.dir / "Results" / "GW_ZBud.hdf")
    for k in ("Layer_1/Streams_Inflow (+)", "Layer_1/Streams_Outflow (-)"):
        x, y = za[k], zb[k]
        x, y = x[:, np.any(x != 0, axis=0)], y[:, np.any(y != 0, axis=0)]
        assert x.shape == y.shape and np.array_equal(x, y), k


def _extra_gw_node(wetpr, cstrm):
    def setup(m):
        stream.convert_to_v42(m)
        stream.add_gw_node_v42(m, STRM_NODE, EXTRA_GW_NODE, wetpr, cstrm, "1.0")
    return setup


@pytest.mark.parametrize("wetpr,cstrm", [("150.0", "0.0"), ("0.0", "10.0")],
                         ids=["zero_conductivity", "zero_wetted_perimeter"])
def test_v42_gw_node_without_conductance_changes_nothing(v42, scenarios, wetpr, cstrm):
    """A second gw node at a stream node, with its own wetted perimeter and bed
    parameters but zero conductance, takes no stream flow: the results are v4.2's."""
    two = _run(scenarios, f"strm_v42_two_gw_{cstrm}_{wetpr}", _extra_gw_node(wetpr, cstrm))
    _assert_same(v42, two, ignore=_GW_NODE_LAYOUT)
    _assert_zone_budget_streams_same(v42, two)


def test_v42_wetted_perimeter_distributed_by_length(scenarios):
    """A wetted perimeter given once for a stream node with two gw nodes is split
    between them by the length of grid each represents: two neighbouring nodes get
    half each. With the second node's conductivity zero, that is v4.2 with half
    the wetted perimeter at the stream node."""
    def split(m):
        stream.convert_to_v42(m)
        stream.add_gw_node_v42(m, STRM_NODE, EXTRA_GW_NODE, None, "0.0", "1.0")

    def half(m):
        stream.convert_to_v42(m)
        stream.set_wetted_perimeter_v42(m, STRM_NODE, "75.0")

    a = _run(scenarios, "strm_v42_wp_split", split)
    b = _run(scenarios, "strm_v42_wp_half", half)
    _assert_same(b, a, ignore=_GW_NODE_LAYOUT)
    _assert_zone_budget_streams_same(b, a)


def test_v42_tecplot_stream_lines_with_two_gw_nodes(v42, scenarios):
    """The Tecplot stream lines join the stream nodes' (first) gw nodes; a second gw
    node at stream node 1 must not move them."""
    two = _run(scenarios, "strm_v42_two_gw_0.0_150.0", _extra_gw_node("150.0", "0.0"))
    for name in ("TecPlotGW.out", "TecPlotGWVelocities.out"):
        assert (v42.dir / "Results" / name).read_bytes() == (two.dir / "Results" / name).read_bytes(), name
