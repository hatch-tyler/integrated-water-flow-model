"""Groundwater outputs in a simulation that does not track dates
(``iwfm_harness.timesteps``: ten undated daily steps, see
options/test_time_not_tracked.py).

- HEC-DSS records need dates: the heads at all nodes (GWHydrograph.f90
  AllHeadOutFile_New), face flow hydrographs (PrepFaceFlowOutFile), boundary
  node flow hydrographs (Class_AppBC.f90 PrepBCFlowOutFile) and the subsidence
  at all nodes of subsidence v4.1 and v5.1 printed to a DSS file each stop an
  undated run with a message naming the output.
- As text, the v4.1 subsidence at all nodes is printed undated: an initial row
  of zeros labelled with the start time and one row per step, labelled with
  the elapsed time and unit (not a date).
"""
import re

import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, timesteps as ts

N_DAYS = 10
END = "10/10/1990_24:00"
GW_MAIN = gw.Path("GW") / "GW_MAIN.dat"
DSS = r"..\Results\Out.dss"


def _undated(scenarios, name):
    m = scenarios.model(name)
    m.set_end(END)
    ts.set_text_inputs(m)
    ts.set_not_tracked(m, n_days=N_DAYS)
    return m


def _fatal(model, phrase):
    with pytest.raises(RuntimeError) as err:
        model.run(timeout=300)
    text = re.sub(r"\s*\n\s*\*?\s*", " ", str(err.value))
    assert "FATAL" in text and phrase in text, text[-2000:]


CASES = {
    "all_heads": (lambda m: gw.set_entry(m.sim / GW_MAIN, "GWALLOUTFL", DSS),
                  "DSS files for groundwater head printing at all nodes can only be used for time-tracking simulations."),
    "face_flows": (lambda m: gw.set_entry(m.sim / GW_MAIN, "FCHYDOUTFL", DSS),
                   "DSS files for face flow hydrograph printing can only be used for time-tracking simulations."),
    "boundary_flows": (lambda m: gw.set_entry(m.sim / gw.BC_MAIN, "BHYDOUTFL", DSS),
                       "DSS files for boundary node flow hydrograph printing can only be used for time-tracking "
                       "simulations."),
    "subsidence_v41": (lambda m: gw.convert_subsidence(m, "4.1", all_subs_file=DSS),
                       "DSS files for subsidence at all nodes can only be used for time-tracking simulations."),
    "subsidence_v51": (lambda m: gw.convert_subsidence(m, "5.1", all_subs_file=DSS, interbed_dz="1.0",
                                                       kv="1.0", neq="1.0"),
                       "DSS files for subsidence at all nodes can only be used for time-tracking simulations."),
}


@pytest.mark.parametrize("case", sorted(CASES))
def test_dss_output_needs_dates(scenarios, case):
    setup, phrase = CASES[case]
    m = _undated(scenarios, f"gwu_dss_{case}")
    setup(m)
    _fatal(m, phrase)


def test_all_node_subsidence_undated(scenarios):
    """v4.1 subsidence at all nodes as text in an undated run: 11 rows (the start
    and ten steps), labelled '0.00 1DAY' to '10.00 1DAY'; the first is zero."""
    m = _undated(scenarios, "gwu_subs_v41_txt")
    gw.convert_subsidence(m, "4.1", all_subs_file=r"..\Results\SubsAll.out")
    m.run()
    lines = h._read(m.dir / "Results" / "SubsAll.out")
    labels = [re.match(r"\s*(-?\d+\.\d\d)\s+1DAY\b", l) for l in lines if not l.startswith("*")]
    rows = [(float(mt.group(1)), l) for mt, l in zip(labels, [l for l in lines if not l.startswith("*")]) if mt]
    assert [t for t, _ in rows] == [float(k) for k in range(N_DAYS + 1)], [t for t, _ in rows]
    first = rows[0][1].split()[2:]
    assert first and all(float(v) == 0.0 for v in first)
    assert not any(re.search(r"\d\d/\d\d/\d{4}_", l) for l in lines if not l.startswith("*"))
