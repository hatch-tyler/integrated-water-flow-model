"""Subsidence component versions 4.1, 5.0 and 5.1, checked against v4.0.

The SampleModel simulates subsidence with v4.0 (instantaneous compaction of
interbeds: Class_AppSubsidence_v40.f90): one parametric node gives every node
and layer elastic and inelastic storage coefficients 5e-6 and 5e-5 1/ft, a 10
ft interbed (2 ft minimum) and a pre-compaction head of 99999 ft (= the
initial heads).

- v4.1 (Class_AppSubsidence_v41.f90) is v4.0 with one more input line, the
  file for subsidence at every node and layer, read before the v4.0
  configuration; the simulation is v4.0's. So outputs must be identical, plus
  that file when it is named; its values (cumulative subsidence per node and
  layer, 4 decimals) summed over the layers are the subsidence hydrographs
  (Subsidence.out, 3 significant digits), and 10 ft minus them the final
  interbed thickness (FinalSubsidence.out, 6 decimals).
- v5.0 (Class_AppSubsidence_v50.f90) simulates delayed drainage of NEQ
  interbeds, each discretized in sub-layers of about SUBDZ, with vertical
  conductivity KV. The flow between aquifer and interbed and the compaction
  are scaled by NEQ. DC is the thickness of one interbed, so it thins by that
  interbed's compaction, 1/NEQ of the layer's (upstream thins it by all of
  it), and the aquifer's skeletal thickness excludes all NEQ interbeds
  (upstream: one). KV is per time step unless the fork's optional TUNITKV
  line after the factors gives its time unit; it is then converted to the
  time step like the aquifer conductivities.
- v5.0 with NEQ 1 tends to v4.0 as KV grows: the interbed drains with time
  constant S_s (b/2)^2 / KV (b = 10 ft, S_s = 5e-5 1/ft: 1.25e-3 days at
  KV = 1 ft/day), so its lag behind the aquifer, and the difference from
  v4.0's instantaneous compaction, shrink as 1/KV. With KV 100 ft/day the
  subsidence budget is within 1e-5 of v4.0's, and the difference at KV = 1 is
  about 100 times larger.
- v5.1 (Class_AppSubsidence_v51.f90) is v5.0 with the all-node output file
  first: identical to v5.0, plus that file.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, rootzone

END = "03/31/1991_24:00"
N_STEPS = 182
ALL_SUBS = r"..\Results\SubsAll.out"
HYD_NODES = {1: 168, 2: 169, 4: 171, 5: 178}     # Subsidence.out columns given by node (3 is x-y)


def _results(model):
    return model.dir / "Results"


def _run(scenarios, name, setup=None):
    return scenarios.run(name, setup=setup, end=END)[0]


@pytest.fixture(scope="module")
def v40(scenarios):
    return _run(scenarios, "gw_base")


def _v50(kv, neq="1.0", scale=1.0, version="5.0", all_subs=""):
    return lambda m: gw.convert_subsidence(m, version, all_subs, interbed_dz="1.0", kv=kv, neq=neq,
                                           scale_storage=scale)


@pytest.fixture(scope="module")
def v50(scenarios):
    return _run(scenarios, "gw_subs_v50_kv1", _v50("1.0"))


def _only_all_subs(base, m):
    return h.output_differences(_results(base), _results(m)) == [f"SubsAll.out: only in {_results(m)}"]


def test_v41_reproduces_v40(scenarios, v40):
    m = _run(scenarios, "gw_subs_v41", lambda m: gw.convert_subsidence(m, "4.1", ALL_SUBS))
    with open(m.sim / gw.SUBS) as f:
        assert f.readline().strip() == "#4.1"
    assert _only_all_subs(v40, m)


def test_v41_without_all_node_output_reproduces_v40(scenarios, v40):
    m = _run(scenarios, "gw_subs_v41_blank", lambda m: gw.convert_subsidence(m, "4.1", ""))
    assert not h.output_differences(_results(v40), _results(m))


def test_v41_all_node_output(scenarios):
    m = _run(scenarios, "gw_subs_v41", lambda m: gw.convert_subsidence(m, "4.1", ALL_SUBS))
    stamps, subs = gw.read_ts_output(_results(m) / "SubsAll.out")
    n_nodes = 441
    assert len(stamps) == N_STEPS + 1 and stamps[0] == "09/30/1990_24:00" and stamps[-1] == END
    assert subs.shape == (N_STEPS + 1, 2, n_nodes)
    assert not np.any(subs[0])
    assert np.abs(subs).max() > 1e-3
    # layers summed = the hydrographs at nodes
    hyd_stamps, hyd = gw.read_ts_output(_results(m) / "Subsidence.out")
    assert hyd_stamps == stamps
    for col, node in HYD_NODES.items():
        total = subs[:, :, node - 1].sum(axis=1)
        assert np.all(np.abs(total - hyd[:, 0, col - 1]) <= 1e-4 + 5e-4 * np.abs(hyd[:, 0, col - 1]) + 1e-12)
    # final interbed thickness = 10 ft - cumulative subsidence, per layer
    rows = [l.split() for l in h._read(_results(m) / "FinalSubsidence.out") if l[:1] not in "Cc*" and "/" not in l]
    final = np.array([[float(v) for v in r[1:3]] for r in rows if len(r) == 5])
    assert final.shape == (n_nodes, 2)
    assert np.abs((10.0 - final) - subs[-1].T).max() <= 5.0001e-5 + 5e-7


def test_v51_reproduces_v50(scenarios, v50):
    m = _run(scenarios, "gw_subs_v51", _v50("1.0", version="5.1", all_subs=ALL_SUBS))
    with open(m.sim / gw.SUBS) as f:
        assert f.readline().strip() == "#5.1"
    assert _only_all_subs(v50, m)
    _, subs = gw.read_ts_output(_results(m) / "SubsAll.out")
    assert subs.shape == (N_STEPS + 1, 2, 441) and not np.any(subs[0]) and np.abs(subs).max() > 1e-3


def test_v50_interbed_thins_by_its_own_compaction(scenarios):
    """NEQ 2: the final thickness of the representative interbed is 10 ft
    minus half the layer's cumulative subsidence (the compaction of one of the
    two interbeds)."""
    m = _run(scenarios, "gw_subs_v51_neq2", _v50("1.0", neq="2.0", version="5.1", all_subs=ALL_SUBS))
    _, subs = gw.read_ts_output(_results(m) / "SubsAll.out")
    assert np.abs(subs).max() > 1e-3
    rows = [l.split() for l in h._read(_results(m) / "FinalSubsidence.out") if l[:1] not in "Cc*" and "/" not in l]
    final = np.array([[float(v) for v in r[1:3]] for r in rows if len(r) == 5])
    assert final.shape == (441, 2)
    assert np.abs((10.0 - final) - subs[-1].T / 2.0).max() <= 2.5001e-5 + 5e-7


def test_v50_kv_time_unit(scenarios, v50):
    """TUNITKV: KV 1 per 1DAY in a daily model is KV 1 without a time unit,
    bit for bit; KV 700 per 1WEEK is KV 100 per day (to round-off)."""
    m = _run(scenarios, "gw_subs_v50_kv1_day", lambda m: gw.convert_subsidence(
        m, "5.0", interbed_dz="1.0", kv="1.0", neq="1.0", tunit_kv="1DAY"))
    assert not h.output_differences(_results(v50), _results(m))
    m100 = _run(scenarios, "gw_subs_v50_kv100", _v50("100.0"))
    week = _run(scenarios, "gw_subs_v50_kv700_week", lambda m: gw.convert_subsidence(
        m, "5.0", interbed_dz="1.0", kv="700.0", neq="1.0", tunit_kv="1WEEK"))
    assert _subsidence_difference(m100, week) < 1e-9 < _subsidence_difference(v50, m100)  # round-off of 700 / 7


def _subsidence_difference(a, b):
    """Largest difference of the subsidence and cumulative subsidence budget columns
    (GW.hdf, whole model), relative to the column's largest value."""
    ta, tb = rootzone.budget_tables(_results(a) / "GW.hdf")[0], rootzone.budget_tables(_results(b) / "GW.hdf")[0]
    return max(np.abs(ta[c] - tb[c]).max() / np.abs(ta[c]).max() for c in ("Subsidence (+)", "Cumulative Subsidence"))


def test_v50_tends_to_v40_as_interbeds_drain_faster(scenarios, v40, v50):
    m100 = _run(scenarios, "gw_subs_v50_kv100", _v50("100.0"))
    d1, d100 = _subsidence_difference(v40, v50), _subsidence_difference(v40, m100)
    assert d100 < 1e-5, d100
    assert 50 < d1 / d100 < 200, (d1, d100)
    # heads follow: within print precision and solver tolerance of v4.0's
    _, h40 = gw.read_ts_output(_results(v40) / "GWHeadAll.out")
    _, h100 = gw.read_ts_output(_results(m100) / "GWHeadAll.out")
    assert np.abs(h40 - h100).max() <= 5e-4
