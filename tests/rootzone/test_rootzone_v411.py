"""Root zone v4.11 and v4.1, checked against v4.12.

v4.12 lets the surface flows of ag lands, urban indoors, urban outdoors and
native/riparian lands at an element go to different places; v4.11 and v4.1
send all of an element's surface flow to one place (C2VSimFG, DWR's main model,
uses v4.11). The SampleModel sends every land use at an element to the same
stream node and does not use root water uptake from groundwater or riparian ET
from streams, so written as v4.11 or v4.1 (iwfm_harness.rootzone.convert_to_v4x:
only the root zone main file changes) it describes the same system:

- every text output (heads, hydrographs, pumping, final states, ...) is
  identical, and so is every root zone and land and water use budget column
  that both versions write;
- the stream, lake and groundwater budgets agree to round-off only. Each
  version adds the same element flows into the stream nodes, but in a
  different order: v4.12 (RootZone_v412_GetFlowsToStreams) adds ag flows over
  all elements, then urban, then native/riparian; v4.1x
  (RootZone_v41_GetFlowsToStreams) adds all land uses of one element before
  the next. The node inflows differ in the last bits from the first step
  (stream reach runoff by 1.6e-15 relatively), and that carries through the
  iterative stream-aquifer solution: element flows in the groundwater Z-Budget
  differ by up to 3e-12 of the largest value (checked to 1e-10);
- v4.1 is v4.11 without the Z-Budget output, so its outputs are v4.11's,
  bit for bit, less the two Z-Budget files.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "03/31/1991_24:00"   # six months: the wet season, irrigation starting
# outputs of the stream, lake and aquifer systems, which see the root zone through
# the stream node inflows (see the module docstring)
STREAM_AQUIFER_OUTPUTS = ("GW.hdf", "GW_ZBud.hdf", "StrmBud.hdf", "StrmNodeBud.hdf", "LakeBud.hdf",
                          "UnsatZoneBud.hdf", "UnsatZone_ZBud.hdf", "SWShed.hdf", "DiverDetail.hdf")


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)[0]


@pytest.fixture(scope="module")
def v412(scenarios):
    return _run(scenarios, "rz_v412", None)


@pytest.fixture(scope="module")
def v411(scenarios):
    return _run(scenarios, "rz_v4.11", lambda m: rootzone.convert_to_v4x(m, "4.11"))


@pytest.fixture(scope="module")
def v41(scenarios):
    return _run(scenarios, "rz_v4.1", lambda m: rootzone.convert_to_v4x(m, "4.1"))


def _results(model):
    return model.dir / "Results"


def _ran_version(model, label):
    with open(_results(model) / "RootZone.hdf", "rb") as f:
        return label in f.read()


def test_v411_ran(v411):
    assert _ran_version(v411, b"v4.11-"), "the converted model did not run root zone v4.11"


def test_v41_ran(v41):
    with open(v41.dir / "Simulation" / "RootZone" / "RootZone_MAIN.dat", "rb") as f:
        assert f.readline().strip() == b"#4.1"
    assert not _ran_version(v41, b"v4.11-") and _ran_version(v41, b"v4.1"), "did not run root zone v4.1"


def test_v41_reproduces_v411(v411, v41):
    """v4.1 writes what v4.11 writes, less the Z-Budget output."""
    diffs = h.output_differences(_results(v411), _results(v41))
    assert sorted(d.split(":")[0] for d in diffs) == ["LWU_ZBud.hdf", "RootZone_ZBud.hdf"], diffs


def test_v411_text_outputs_reproduce_v412(v412, v411):
    """Heads, hydrographs, pumping and final states: identical (velocities to
    round-off: h.VELOCITY_OUTPUTS)."""
    diffs = h.text_output_differences(_results(v412), _results(v411))
    assert not diffs, "outputs differ:\n" + "\n".join(diffs)


def test_v411_root_zone_budgets_reproduce_v412(v412, v411):
    """Root zone, land and water use, crop (TO) and Z-Budget tables: every column
    in both is identical; total storage is v4.12's moisture plus pond storage;
    the columns of only one version (surface flow to groundwater, root water
    uptake from groundwater, inflow as surface runoff from other elements) are
    zero."""
    diffs = rootzone.root_zone_differences(_results(v412), _results(v411))
    assert not diffs, "\n".join(diffs[:20])


def test_v411_stream_and_aquifer_outputs_reproduce_v412_to_roundoff(v412, v411):
    """Stream, lake and groundwater budgets: equal to round-off (the stream node
    inflows are summed in a different order, see the module docstring)."""
    diffs = rootzone.roundoff_differences(_results(v412), _results(v411), STREAM_AQUIFER_OUTPUTS)
    assert not diffs, "\n".join(diffs[:20])
    outputs = {p.name for p in _results(v412).iterdir()}
    covered = {n for n in outputs if n.endswith(".out")} | set(STREAM_AQUIFER_OUTPUTS) | {
        "RootZone.hdf", "LWU.hdf", "RZBud_TO.hdf", "LWU_TO.hdf", "RootZone_ZBud.hdf", "LWU_ZBud.hdf"}
    assert outputs <= covered, f"outputs not compared: {sorted(outputs - covered)}"


def test_v411_rejects_different_destinations_per_land_use(scenarios):
    """v4.11 has one surface flow destination per element, so the converter
    refuses a v4.12 model whose land uses at an element drain to different
    places."""
    m = scenarios.model("rz_v4.11_split_dest")
    path = m.sim / "RootZone" / "RootZone_MAIN.dat"
    lines = h._read(path)
    i = next(k for k, l in enumerate(lines) if not h._is_comment(l) and len(l.split()) == 16 and "/" not in l)
    f = lines[i].split()
    f[13] = "2" if f[12] == "1" else "1"      # urban indoors to the other destination column
    lines[i] = "   " + "   ".join(f) + "\n"
    h._write(path, lines)
    with pytest.raises(ValueError, match="drain to different places"):
        rootzone.convert_to_v4x(m, "4.11")


def test_v41_output_names_its_version(v41):
    """The budget files name the root zone version that wrote them."""
    assert _ran_version(v41, b"v4.1-")


def test_v411_crop_budget_column_titles(v411):
    titles = rootzone.budget_tables(_results(v411) / "LWU_TO.hdf")[0]
    assert "Shortage (=)" in titles, sorted(titles)
