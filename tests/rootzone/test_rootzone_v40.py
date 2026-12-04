"""Root zone v4.0 and v4.01, checked against v4.12 and v4.1.

v4.0 is the root zone without root water uptake from groundwater, riparian
ET from streams, capillary rise and the land use area scaling factor output
(all added in v4.1); v4.01 is v4.0 with the optional Z-Budget output. Both
send all surface flow from an element to one place. The SampleModel uses none
of the v4.1 features (GWUPTK 0, capillary rise 0, no stream nodes for riparian
ET) and drains every land use at an element to the same stream node, so
written as v4.0 or v4.01 (iwfm_harness.rootzone.convert_to_v4x) it describes
the same system:

- against v4.12: as for v4.11 (test_rootzone_v411.py), text outputs and every
  root zone budget column both versions write are identical, and the stream,
  lake and groundwater budgets agree to round-off (stream node inflows summed
  in a different order); the v4.0x budgets have no columns for the v4.1
  processes, which are zero in v4.12's;
- against v4.1: every output other than the root zone budgets (whose layout
  differs) is identical, bit for bit, but for one value: reach 1 return flow
  in the stream budget at one step differs in the last bit (the v4.0 and v4.1
  land use classes are separate code);
- v4.01 writes what v4.0 writes, plus the Z-Budget files.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "03/31/1991_24:00"
STREAM_AQUIFER_OUTPUTS = ("GW.hdf", "GW_ZBud.hdf", "StrmBud.hdf", "StrmNodeBud.hdf", "LakeBud.hdf",
                          "UnsatZoneBud.hdf", "UnsatZone_ZBud.hdf", "SWShed.hdf", "DiverDetail.hdf")
ROOT_ZONE_BUDGETS = ("RootZone.hdf", "LWU.hdf", "RZBud_TO.hdf", "LWU_TO.hdf")


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)[0]


@pytest.fixture(scope="module")
def v412(scenarios):
    return _run(scenarios, "rz_v412", None)


@pytest.fixture(scope="module")
def v41(scenarios):
    return _run(scenarios, "rz_v4.1", lambda m: rootzone.convert_to_v4x(m, "4.1"))


@pytest.fixture(scope="module")
def v401(scenarios):
    return _run(scenarios, "rz_v4.01", lambda m: rootzone.convert_to_v4x(m, "4.01"))


@pytest.fixture(scope="module")
def v40(scenarios):
    return _run(scenarios, "rz_v4.0", lambda m: rootzone.convert_to_v4x(m, "4.0"))


def _results(model):
    return model.dir / "Results"


def _ran_version(model, label):
    with open(_results(model) / "RootZone.hdf", "rb") as f:
        return label in f.read()


def test_v40_ran(v40):
    assert _ran_version(v40, b"v4.0-"), "the converted model did not run root zone v4.0"


def test_v401_ran(v401):
    assert _ran_version(v401, b"v4.01-"), "the converted model did not run root zone v4.01"


def test_v40_reproduces_v41(v41, v40):
    """Everything but the root zone budgets is v4.1's: bit for bit, the stream
    budget to round-off."""
    diffs = h.output_differences(_results(v41), _results(v40))
    assert {d.split("/")[0].split(":")[0] for d in diffs} <= set(ROOT_ZONE_BUDGETS) | {"StrmBud.hdf"}, diffs
    diffs = rootzone.roundoff_differences(_results(v41), _results(v40), ["StrmBud.hdf"], rtol=1e-15)
    assert not diffs, diffs


def test_v401_reproduces_v40(v40, v401):
    """v4.01 writes what v4.0 writes, plus the Z-Budget output."""
    diffs = h.output_differences(_results(v401), _results(v40))
    assert sorted(d.split(":")[0] for d in diffs) == ["LWU_ZBud.hdf", "RootZone_ZBud.hdf"], diffs


@pytest.mark.parametrize("version", ["4.0", "4.01"])
def test_text_outputs_reproduce_v412(v412, v40, v401, version):
    """Heads, hydrographs, pumping and final states: identical (velocities to
    round-off: h.VELOCITY_OUTPUTS)."""
    m = {"4.0": v40, "4.01": v401}[version]
    diffs = h.text_output_differences(_results(v412), _results(m))
    assert not diffs, "outputs differ:\n" + "\n".join(diffs)


@pytest.mark.parametrize("version", ["4.0", "4.01"])
def test_root_zone_budgets_reproduce_v412(v412, v40, v401, version):
    """Root zone, land and water use, crop (TO) and (v4.01) Z-Budget tables: every
    column in both is identical, total storage is moisture plus pond storage,
    and v4.12's columns for processes v4.0 doesn't have are zero."""
    m = {"4.0": v40, "4.01": v401}[version]
    diffs = rootzone.root_zone_differences(_results(v412), _results(m))
    assert not diffs, "\n".join(diffs[:20])


def test_stream_and_aquifer_outputs_reproduce_v412_to_roundoff(v412, v40):
    diffs = rootzone.roundoff_differences(_results(v412), _results(v40), STREAM_AQUIFER_OUTPUTS)
    assert not diffs, "\n".join(diffs[:20])


def test_v40_rejects_v41_features(scenarios):
    """The converter refuses a model that uses what v4.0 can't describe:
    capillary rise and riparian ET from streams."""
    m = scenarios.model("rz_v4.0_cprise")
    path = m.sim / "RootZone" / "RootZone_MAIN.dat"
    lines = h._read(path)
    i = next(k for k, l in enumerate(lines) if not h._is_comment(l) and len(l.split()) == 16 and "/" not in l)
    f = lines[i].split()
    f[8] = "0.5"                                # CPRISE
    lines[i] = "   " + "   ".join(f) + "\n"
    h._write(path, lines)
    with pytest.raises(ValueError, match="capillary rise"):
        rootzone.convert_to_v4x(m, "4.0")
    rootzone.convert_to_v4x(m, "4.1")           # v4.1 has capillary rise


@pytest.mark.parametrize("version", ["4.0", "4.01"])
def test_land_and_water_use_budget_column_titles(v40, v401, version):
    m = {"4.0": v40, "4.01": v401}[version]
    titles = rootzone.budget_tables(_results(m) / "LWU.hdf")[0]
    assert "Urban Inflow as Surface Runoff (-)" in titles, sorted(titles)
