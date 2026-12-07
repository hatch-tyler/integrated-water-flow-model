"""Groundwater output conversion factors other than 1.0, where no other test
uses one.

- Subsidence at all nodes (v4.1 all-node output file; Class_BaseAppSubsidence.f90
  AllSubsOutFile_PrintResults): values are the cumulative subsidence times the
  subsidence output factor FACTLTOU, as the subsidence hydrographs are. With
  FACTLTOU 12 (ft -> in), the all-node values summed over the layers are the
  hydrographs (both in inches), and the last ones are 12 x (10 ft - the final
  interbed thickness, written in model units). A factor applied the other way
  (divided) would make the all-node values 144 times smaller than the
  hydrographs.
- Heads at a node and layer through the library (IW_Model_GetHydrograph,
  Class_AppGW.f90 GetHydrograph_GivenFile, read from the all-heads HDF file):
  values are multiplied by the caller's length factor. Asked with factors 1,
  0.3048, 1 and 2 in turn, each answer must be the first one times its factor
  (and the first the heads of GWHeadAll.out). Without the factor (a factor
  left unset) the answers would not follow the factors asked for.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw
from iwfm_harness import outputs as out

SUBS_END = "03/31/1991_24:00"
HEADS_END = "10/10/1990_24:00"
ALL_SUBS = r"..\Results\SubsAll.out"
SUBS_FACTLTOU = 12.0
HYD_NODES = {1: 168, 2: 169, 4: 171, 5: 178}     # Subsidence.out columns given by node (3 is x-y)
NODE, LAYER = 2, 1
FACTORS = (1.0, 0.3048, 1.0, 2.0)


def _subs_inches(m):
    gw.convert_subsidence(m, "4.1", ALL_SUBS)
    path = m.sim / gw.SUBS
    assert float(h.get_tagged_value(path, "FACTLTOU")) == 1.0
    h.set_tagged_value(path, "FACTLTOU", SUBS_FACTLTOU)
    h.set_tagged_value(path, "UNITLTOU", "in")


def test_all_node_subsidence_output_factor(scenarios):
    m = scenarios.run("gw_fact_subs_in", _subs_inches, end=SUBS_END)[0]
    res = m.dir / "Results"
    stamps, subs = gw.read_ts_output(res / "SubsAll.out")
    assert subs.shape[1:] == (2, 441) and np.abs(subs).max() > 1e-2
    # layers summed = the hydrographs, both times FACTLTOU (4 decimals; 3 significant digits)
    hyd_stamps, hyd = gw.read_ts_output(res / "Subsidence.out")
    assert hyd_stamps == stamps
    for col, node in HYD_NODES.items():
        total = subs[:, :, node - 1].sum(axis=1)
        ref = hyd[:, 0, col - 1]
        assert np.all(np.abs(total - ref) <= 1e-4 + 5e-4 * np.abs(ref) + 1e-12), (node, total, ref)
    # final interbed thickness (model units, ft) = 10 ft - cumulative subsidence / FACTLTOU
    rows = [l.split() for l in h._read(res / "FinalSubsidence.out") if l[:1] not in "Cc*" and "/" not in l]
    final = np.array([[float(v) for v in r[1:3]] for r in rows if len(r) == 5])
    assert final.shape == (441, 2)
    assert np.abs(SUBS_FACTLTOU * (10.0 - final) - subs[-1].T).max() <= 5.0001e-5 + SUBS_FACTLTOU * 5e-7


def node_heads_by_factor(model):
    tid = int(model.get_location_type_ids()["nodes"])
    r = {}
    for k, f in enumerate((1.0, 0.3048, 1.0, 2.0)):
        dates, values = model._get_hydrograph(tid, 2, 1, None, None, f, 1.0)
        r[f"v{k}"] = np.asarray(values, dtype=float)
        r[f"d{k}"] = np.array([str(d) for d in dates])
    return r


@pytest.fixture(scope="module")
def node_heads(scenarios):
    m = scenarios.run("gw_fact_heads", end=HEADS_END)[0]
    return m, m.run_api(node_heads_by_factor, inquiry=True)


def test_node_head_hydrograph_length_factor(node_heads):
    m, r = node_heads
    base = r["v0"]
    assert base.size >= 10 and np.all(base > 0)
    for k, f in enumerate(FACTORS):
        assert list(r[f"d{k}"]) == list(r["d0"])
        np.testing.assert_allclose(r[f"v{k}"], f * base, rtol=1e-12, err_msg=f"factor {f}")
    # the unit-factor answer is the heads of GWHeadAll.out (4 decimals), node 2 layer 1
    text = out.dated_rows(m.dir / "Results" / "GWHeadAll.out")
    heads = np.array([float(toks[NODE - 1]) for toks in text.values()])
    np.testing.assert_allclose(base, heads[-base.size:], rtol=0, atol=5.0001e-5)
