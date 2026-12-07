"""Stream v4.1 rating table length factor FACTLT other than 1.0.

In v4.1 (Class_AppStream_v41.f90 ReadStreamRatingTables) FACTLT multiplies
the stream bed elevation BOTR and the depth HRTB and wetted perimeter WPTB
columns of every rating table (FACTQ the flows). The SampleModel's FACTLT is
1.0. Here the v4.1 conversion of the SampleModel gets FACTLT 2.0 and every
BOTR, HRTB and WPTB halved: the same numbers after scaling (halving and
doubling are exact in binary), so every output must be identical to the v4.1
run with FACTLT 1.0. A factor divided instead of multiplied, on any of these
three, would put the bed (or the table) at a quarter of its elevation.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import stream

END = "11/30/1990_24:00"
FACTLT = 2.0


def _half(text):
    return repr(float(text) / FACTLT)


def _factlt_2(m):
    stream.convert_to_v41(m)
    pp = stream._PPStream(m.pp / stream.PP_FILE)
    assert pp.version == "4.1" and pp.factlt == 1.0
    i = pp.factor_rows[0]
    rest = pp.lines[i][pp.lines[i].index("/"):]
    pp.lines[i] = f"    {FACTLT}".ljust(26) + rest
    n_halved = 0
    for _, rows in pp.table_rows:
        for k, i in enumerate(rows):
            f = pp.lines[i].split()
            if k == 0:              # ID BOTR HRTB QRTB WPTB
                assert len(f) == 5, pp.lines[i]
                f[1], f[2], f[4] = _half(f[1]), _half(f[2]), _half(f[4])
            else:                   # HRTB QRTB WPTB
                assert len(f) == 3, pp.lines[i]
                f[0], f[2] = _half(f[0]), _half(f[2])
            pp.lines[i] = "     " + "    ".join(f) + "\n"
            n_halved += 1
    assert n_halved == len(pp.table_rows) * pp.nrtb
    pp.write()


@pytest.fixture(scope="module")
def v41(scenarios):
    return scenarios.run("strm_v41_fact1", stream.convert_to_v41, end=END)[0]


def test_v41_factlt_scales_bed_and_rating_tables(scenarios, v41):
    m = scenarios.run("strm_v41_fact2", _factlt_2, end=END)[0]
    assert float(stream._PPStream(m.pp / stream.PP_FILE).factlt) == FACTLT
    assert not h.output_differences(v41.dir / "Results", m.dir / "Results")
