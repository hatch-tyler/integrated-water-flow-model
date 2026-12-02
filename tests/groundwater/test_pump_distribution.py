"""The heads pumping is split among element nodes with (fork option PUMPDIST).

Within a layer IWFM splits each element pump's pumping among the element's
nodes by vertex area fraction x horizontal conductivity x saturated
thickness, so the split depends on heads (Class_Pumping.f90
DistributePumpToNodes). It splits at the start of each time step and, with
supply adjustment, again after each adjustment. The fork's PUMPDIST option
in the pumping main file (after PUMPOUTFL; PumpDistribution/) chooses the
heads: 0 the latest heads (IWFM's behaviour, the default), 1 the heads at the
start of the time step, 2 heads recorded in a file (PUMPDISTFL); with options
0 and 1 PUMPDISTFL, if given, records the heads of each step's last split
(flag 0 when they were the start-of-step heads, else flag 1 and the heads).

Without supply adjustment (KOPTDV 00) pumping is split once per step, at the
start, so every option uses the start-of-step heads and must give the
default results exactly:

- option 0 with a record file, and option 1: identical outputs (plus the
  record file);
- option 2 replaying that record (all flags 0: use the run's own heads):
  identical;
- option 2 replaying a file with flag 1 and, for each step, the heads the
  default run split with (recorded through the library,
  IW_Model_GetPumpingDistributionHeads): identical, since those heads are
  the start-of-step heads to the last bit; and the library reports flag 1
  and exactly the replayed heads;
- option 2 replaying other heads (1000 ft everywhere: every node fully
  saturated) changes the split, so the results differ (the heads are used).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw

END = "03/31/1991_24:00"
RECORD = r"..\Results\PumpDist.bin"


def _results(model):
    return model.dir / "Results"


def _no_adjustment(m):
    m.set_main("KOPTDV", "00")


@pytest.fixture(scope="module")
def default(scenarios):
    m = scenarios.model("gw_pd_default")
    m.set_end(END)
    _no_adjustment(m)
    return m, m.run(pump_dist_heads=True)


def _run(scenarios, name, option, file="", setup=None):
    def s(m):
        _no_adjustment(m)
        if setup:
            setup(m)
        gw.set_pump_dist(m, option, file)
    return scenarios.run(name, setup=s, end=END)


def test_default_splits_with_start_of_step_heads(default):
    """The library reports, per step, flag 0 and heads that are the previous step's
    heads (GWHeadAll.out, printed to 1e-4 ft)."""
    m, r = default
    assert not np.any(r["pd_flag"])
    _, printed = gw.read_ts_output(_results(m) / "GWHeadAll.out")
    assert np.abs(r["pd_heads"].transpose(0, 2, 1) - printed[:-1]).max() <= 5.0001e-5


def test_latest_heads_with_record_reproduce_default(scenarios, default):
    m, _ = _run(scenarios, "gw_pd_latest_rec", 0, RECORD)
    assert h.output_differences(_results(default[0]), _results(m)) == \
        [f"PumpDist.bin: only in {_results(m)}"]


def test_start_heads_reproduce_default_without_adjustment(scenarios, default):
    m, _ = _run(scenarios, "gw_pd_start", 1)
    assert not h.output_differences(_results(default[0]), _results(m))


def test_replaying_a_record_of_start_heads_reproduces_default(scenarios, default):
    rec, _ = _run(scenarios, "gw_pd_latest_rec", 0, RECORD)

    def copy(m):
        (m.sim / "PumpDistIn.bin").write_bytes((_results(rec) / "PumpDist.bin").read_bytes())
    m, _ = _run(scenarios, "gw_pd_replay0", 2, "PumpDistIn.bin", copy)
    assert not h.output_differences(_results(default[0]), _results(m))


def test_replaying_recorded_heads_reproduces_default(scenarios, default):
    """Flag 1 with the default run's own split heads: identical."""
    md, rd = default
    m = scenarios.model("gw_pd_replay1")
    m.set_end(END)
    _no_adjustment(m)
    gw.write_pump_dist_heads(m.sim / "PumpDistIn.bin", rd["dates"], list(rd["pd_heads"]))
    gw.set_pump_dist(m, 2, "PumpDistIn.bin")
    r = m.run(pump_dist_heads=True)
    assert np.all(r["pd_flag"] == 1)
    np.testing.assert_array_equal(r["pd_heads"], rd["pd_heads"])
    assert not h.output_differences(_results(md), _results(m))


def test_replayed_heads_are_used(scenarios, default):
    """Heads of 1000 ft (above every layer top) split by conductivity x layer
    thickness instead of saturated thickness: the results change."""
    md, rd = default
    m = scenarios.model("gw_pd_replay_high")
    m.set_end(END)
    _no_adjustment(m)
    gw.write_pump_dist_heads(m.sim / "PumpDistIn.bin", rd["dates"], [np.full_like(x, 1000.0) for x in rd["pd_heads"]])
    gw.set_pump_dist(m, 2, "PumpDistIn.bin")
    r = m.run(pump_dist_heads=True)
    assert np.all(r["pd_heads"] == 1000.0)
    assert "GWHeadAll.out: differs" in h.output_differences(_results(md), _results(m))
