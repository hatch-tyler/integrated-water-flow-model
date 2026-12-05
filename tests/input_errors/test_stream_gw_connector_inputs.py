"""Stream-aquifer connector input errors in every stream version.

- With disconnection at the bottom of the stream bed (INTRCTYPE 2) a bed that
  reaches below the top active aquifer layer is thinned to that layer's bottom
  (stream/test_stream_gw_options.py); a stream bottom at the layer bottom
  leaves no bed at all, and the run must stop with a message naming the
  stream node and gw node (Class_StrmGWConnector_v40/v41/v42/v421/v50.f90
  CompileConductance). Stream node 1 (gw node 433, whose layer 1 bottom is at
  0 ft) is given a bottom elevation of 0 ft in the PreProcessor's rating
  tables, which the PreProcessor accepts (the aquifer bottom may equal the
  stream bottom).
- v4.2 lists the bed parameters of a stream node's further gw nodes after its
  first row, with a wetted perimeter for each or for none; a node whose second
  gw node has one and third does not must be refused.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import stream

PHRASE = "Stream bed thickness at stream node 1 and GW node 433 is less than or equal to zero!"


def _bottom_at_layer_bottom(inputs, m):
    inputs.edit(m.pp / stream.PP_FILE, r"^(\s*1\s+)300\.0(\s+0\.0\s+0\.00)", r"\g<1>0.0\2")


VERSIONS = {
    "4.0": lambda m: stream.set_interaction_type(m, 2),
    "4.1": lambda m: (stream.convert_to_v41(m), stream.set_interaction_type(m, 2)),
    "4.2": lambda m: (stream.convert_to_v42(m), stream.set_interaction_type(m, 2)),
    "4.21": lambda m: (stream.convert_to_v421(m), stream.set_interaction_type(m, 2)),
    "5.0": lambda m: stream.convert_to_v50(m, interaction_type=2),
}


@pytest.mark.parametrize("version", sorted(VERSIONS))
def test_stream_bed_without_thickness(inputs, version):
    """INTRCTYPE 2 with the stream bottom at the aquifer layer bottom: no bed left."""
    m = inputs.model(f"sgw_nobed_{version}")
    _bottom_at_layer_bottom(inputs, m)
    VERSIONS[version](m)
    inputs.library_fatal(m, PHRASE)


def test_v42_wetted_perimeter_for_some_gw_nodes(inputs):
    """v4.2: stream node 1 connected to gw nodes 433, 434 and 412; the row of 434
    gives a wetted perimeter, the row of 412 does not."""
    m = inputs.model("sgw_v42_wetpr_mixed")
    stream.convert_to_v42(m)
    inputs.edit(m.pp / stream.PP_FILE, r"^(\s*1\s+433)\s*$", r"\1   434   412\n")
    path = m.sim / "Stream" / stream.MAIN_FILE
    lines = h._read(path)
    i = stream._v42_bed_row(lines, path, 1)
    lines[i + 1:i + 1] = ["      100.0   434   1.0   1.0\n", "      412   1.0   1.0\n"]
    h._write(path, lines)
    inputs.library_fatal(m, "Expecting to read 4 stream bed parameters at stream node 1!")
