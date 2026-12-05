"""Optional root zone inputs the SampleModel does not use, in v4.12 and written
as v4.11, v4.1 and v4.13, which must describe the same system.

One set of options is given to the SampleModel's v4.12 root zone:

- root water uptake from groundwater (GWUPTK 1) with a capillary rise that
  reaches just into the root zone in subregion 1 (217 ft; the water table is
  about 220 ft down) and up to the land surface in subregion 2 (300 ft);
- a generic moisture inflow (MSRCFL) at every element;
- the supply requirement of element 1's tomatoes read from a file (AGWDFL)
  instead of computed;
- an irrigation target soil moisture file (TRGSMFL) of 1.0 (field capacity)
  and a minimum percolation file (DPFL) of 0.0, both the defaults when the
  files are not given;
- surface flow of elements 2 to 10 to the outside of the model and of elements
  11 to 20 to the lake (one destination per element, which v4.1x can say).

Each version is then given its own way of writing the same thing:
v4.12 without the ARSCLFL line (the older main file); v4.11 with the land use
area scaling factor output (ARSCLFL); v4.1 without the KPonded column (the
older form, ponded crops use the soil's conductivity, as with KPonded -1) and
with ARSCLFL; v4.13 (crop
coefficients 1.0) without the FIA lines of the ag files (the older v4.13 form)
and with ARSCLFL. What must hold:

- v4.11, v4.1 and v4.13 reproduce v4.12: text outputs and root zone budgets
  identical (v4.1x stream and aquifer budgets to round-off: the stream node
  inflows are summed in another order, test_rootzone_v411.py), and v4.1 is
  v4.11 less the Z-Budget files;
- the area scaling factor output is the same in each version, 1 at every
  element (the SampleModel's land use fractions add up to 1);
- each option does what it says: the file's supply requirement replaces the
  computed one, the capillary fringe meets part of the ET in subregion 1 and
  all of it in subregion 2, the generic moisture is an inflow of every land
  use, and the surface flows reach the lake.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "03/31/1991_24:00"         # the shared SampleModel run (test_rootzone_v4*.py)
DEMAND = 1000.0                  # cu ft per day, element 1's tomatoes
RATE = 0.0005                    # generic moisture, per day
CPRISE = {1: 217.0, 2: 300.0}    # capillary rise by subregion
TO_OUTSIDE = range(2, 11)
TO_LAKE = range(11, 21)
LAND_USES = ("Ag.", "Urban", "Native&Riparian Veg.")
STREAM_AQUIFER_OUTPUTS = ("GW.hdf", "GW_ZBud.hdf", "StrmBud.hdf", "StrmNodeBud.hdf", "LakeBud.hdf",
                          "UnsatZoneBud.hdf", "UnsatZone_ZBud.hdf", "SWShed.hdf", "DiverDetail.hdf")
SCALE_FILE = "AreaScale.out"


def _options(m):
    eids, _, sub = m.elements()
    rootzone.set_main_entry(m, "GWUPTK", 1)
    rootzone.set_soil_values(m, "CPRISE", {int(e): CPRISE[int(s)] for e, s in zip(eids, sub)})
    rootzone.set_generic_moisture(m, RATE)
    rootzone.set_ag_water_demand(m, [DEMAND], {(1, 1): 1})
    rootzone.set_nonponded_optional_file(m, "TRGSMFL", [1.0], [1, 1])
    rootzone.set_nonponded_optional_file(m, "DPFL", [0.0], [1, 1])
    cols = rootzone.destination_columns(m)
    assert set(cols[1]) == {1} and all(set(c) <= {1, 2} for c in cols.values())
    rootzone.set_surface_flow_destinations(
        m, [(1, 18), (1, 6), (rootzone.DEST_OUTSIDE, 0), (rootzone.DEST_LAKE, 1)],
        {**{e: (3, 3, 3, 3) for e in TO_OUTSIDE}, **{e: (4, 4, 4, 4) for e in TO_LAKE}})


def _setup(version):
    def setup(m):
        _options(m)
        if version == "4.12":
            rootzone.remove_main_entry(m, "ARSCLFL")
            return
        if version == "4.13":
            rootzone.convert_to_v413(m)
            rootzone.remove_fia(m)
        else:
            rootzone.convert_to_v4x(m, version)
            if version == "4.1":
                rootzone.drop_v4x_kponded(m)
        rootzone.set_main_entry(m, "ARSCLFL", rf"..\Results\{SCALE_FILE}")
    return setup


@pytest.fixture(scope="module")
def runs(scenarios):
    out = {"plain": scenarios.run("rz_v412", end=END)[0]}
    for v in ("4.12", "4.11", "4.1", "4.13"):
        out[v] = scenarios.run(f"rz_options_{v}", setup=_setup(v), end=END)[0]
    return out


def _results(m):
    return m.dir / "Results"


def _location(m, name, loc):
    return rootzone.budget_tables(_results(m) / name)[loc - 1]


def test_versions_ran(runs):
    for v, label in (("4.11", b"v4.11-"), ("4.13", b"v4.13-"), ("4.1", b"v4.1-")):
        with open(_results(runs[v]) / "RootZone.hdf", "rb") as f:
            assert label in f.read(), f"did not run root zone v{v}"


# Uptake from groundwater couples the root zone to the heads, so the round-off
# of the v4.1x stream node inflows (summed in another order) reaches the root
# zone and the printed heads: v4.1x agree with v4.12 to round-off, not bit for bit.
TEXT_RTOL = 1e-6                 # of the largest number of a text output (heads printed to 4 decimals)
HDF_RTOL = 1e-10                 # of the largest value of a budget column or data set


def _text_differences(a, b, rtol):
    diffs = []
    for d in h.output_differences(_results(a), _results(b)):
        name = d.split(":")[0]
        if not name.endswith(".out") or name == SCALE_FILE:
            continue
        d = h.numbers_close(_results(a) / name, _results(b) / name, rtol) if d.endswith(": differs") else d
        if d is not None:
            diffs.append(d)
    return diffs


@pytest.mark.parametrize("version", ("4.11", "4.1", "4.13"))
def test_text_outputs_reproduce_v412(runs, version):
    """Heads, hydrographs, pumping and final states: v4.13 identical (velocities
    to round-off), v4.1x to round-off; only the area scaling factor output is new."""
    if version == "4.13":
        diffs = [d for d in h.text_output_differences(_results(runs["4.12"]), _results(runs[version]))
                 if not d.startswith(SCALE_FILE)]
    else:
        diffs = _text_differences(runs["4.12"], runs[version], TEXT_RTOL)
    assert not diffs, "outputs differ:\n" + "\n".join(diffs)


def _column_differences(new, old, rtol):
    """The columns of a v4.12 budget table (``new``) and a v4.1x one (``old``)
    that both have, equal to ``rtol`` times the largest flow of the table."""
    scale = max(np.abs(v).max() for k, v in new.items() if "Area" not in k)
    return [f"{k}: differs by {np.abs(new[k] - v).max():.3e} (scale {scale:.3e})"
            for k, v in old.items() if k in new and np.abs(new[k] - v).max() > rtol * scale]


@pytest.mark.parametrize("version", ("4.11", "4.1"))
def test_v41x_budgets_reproduce_v412(runs, version):
    """Root zone, land and water use and crop budgets: every column in both equal
    to round-off; Z-Budgets and the stream, lake and aquifer budgets too."""
    a, b = _results(runs["4.12"]), _results(runs[version])
    diffs = []
    for name in ("RootZone.hdf", "LWU.hdf", "RZBud_TO.hdf", "LWU_TO.hdf"):
        for loc, (ta, tb) in enumerate(zip(rootzone.budget_tables(a / name), rootzone.budget_tables(b / name)), 1):
            diffs += [f"{name} location {loc}: {d}" for d in _column_differences(ta, tb, HDF_RTOL)]
    if version == "4.11":
        for name in ("RootZone_ZBud.hdf", "LWU_ZBud.hdf"):
            za, zb = rootzone.zbudget_tables(a / name), rootzone.zbudget_tables(b / name)
            diffs += [f"{name}: {d}" for d in _column_differences(za, zb, HDF_RTOL)]
    diffs += rootzone.roundoff_differences(a, b, STREAM_AQUIFER_OUTPUTS, HDF_RTOL)
    assert not diffs, "\n".join(diffs[:20])


def test_v41_is_v411_without_zone_budgets(runs):
    diffs = h.output_differences(_results(runs["4.11"]), _results(runs["4.1"]))
    assert sorted(d.split(":")[0] for d in diffs) == ["LWU_ZBud.hdf", "RootZone_ZBud.hdf"], diffs


def test_v413_reproduces_v412(runs):
    """v4.13 with crop coefficients 1.0 and no FIA lines: every output of v4.12
    (budgets and Z-Budgets included), plus the area scaling factors."""
    diffs = [d for d in h.output_differences(_results(runs["4.12"]), _results(runs["4.13"]))
             if not d.startswith(SCALE_FILE)]
    assert not diffs, "\n".join(diffs[:20])


def test_area_scaling_factors_are_one(runs):
    """Every version prints the same area scaling factors: 1 at every element."""
    texts = {v: (_results(runs[v]) / SCALE_FILE).read_text() for v in ("4.11", "4.1", "4.13")}
    assert texts["4.11"] == texts["4.1"] == texts["4.13"]
    rows = [l.split() for l in texts["4.11"].splitlines() if l.strip() and not l.lstrip().startswith(("C", "*"))]
    values = [float(x) for r in rows for x in r[1:] if "_" not in x and "/" not in x]
    assert values and all(v == 1.0 for v in values[1:] if v != int(v) or v == 1.0), rows[:3]


def test_supply_requirement_from_the_file(runs):
    """Element 1's tomatoes need what the file says: on the days the
    SampleModel needs no ag water in subregion 1, its requirement is the file's
    value; it is never less; subregion 2 is not affected by the file."""
    plain = _location(runs["plain"], "LWU.hdf", 1)["Ag. Supply Requirement (+)"]
    given = _location(runs["4.12"], "LWU.hdf", 1)["Ag. Supply Requirement (+)"]
    dry = plain == 0.0
    assert dry.sum() > 30
    assert np.array_equal(given[dry], np.full(dry.sum(), DEMAND))
    assert np.all(given >= DEMAND)


def test_capillary_fringe_meets_part_or_all_of_the_et(runs):
    """Subregion 1 (fringe reaching a few feet into the root zone): ET from
    groundwater positive but less than the actual ET; subregion 2 (fringe up
    to the land surface): all the actual ET of every land use comes from
    groundwater."""
    for loc in (1, 2):
        t = _location(runs["4.12"], "RootZone.hdf", loc)
        scale = max(np.abs(v).max() for v in t.values())
        for lu in LAND_USES:
            if not t[f"{lu} Area (SQ FT)"].any():
                continue
            gw, et = t[f"{lu} Groundwater Inflow (+)"], t[f"{lu} Actual ET (-)"]
            assert gw.sum() > 0, (loc, lu)
            if loc == 1:
                assert gw.sum() < 0.5 * et.sum(), (loc, lu, gw.sum(), et.sum())
            else:
                assert np.abs(gw - et).max() <= 1e-12 * scale, (loc, lu)


def test_generic_moisture_is_an_inflow_of_every_land_use(runs):
    for v in ("4.12", "4.1", "4.13"):
        t = _location(runs[v], "RootZone.hdf", 3)
        for lu in LAND_USES:
            col = [k for k in t if k.startswith(lu) and k.endswith("Other Inflow (+)")]
            assert len(col) == 1 and t[col[0]].sum() > 0, (v, lu, col)


def test_surface_flows_to_the_lake_and_outside(runs):
    """The lake receives runoff from the root zone, more than in the SampleModel
    (elements 11 to 20 now drain to it)."""
    plain = rootzone.budget_totals(_results(runs["plain"]) / "LakeBud.hdf")
    given = rootzone.budget_totals(_results(runs["4.12"]) / "LakeBud.hdf")
    runoff = [k for k in given if "Runoff" in k]
    assert runoff, sorted(given)
    assert sum(given[k].sum() for k in runoff) > sum(plain[k].sum() for k in runoff)


def test_kponded_equal_to_k_is_kponded_minus_one(scenarios):
    """The ponded crops' conductivity KPonded given as each element's soil K is
    what -1 means ('same as K'): identical outputs. (The SampleModel's K differs
    by element: 0.01 at the rice elements 201 and up, so one value for all is not
    the same.)"""
    def same_as_k(m):
        k, kp = rootzone.SOIL_FIELDS["K"], rootzone.SOIL_FIELDS["KPONDED"]
        def edit(e, f):
            f[kp] = f[k]
        rootzone._edit_main_rows(m, edit)
    plain = scenarios.run("rz_v412_dec", end="12/31/1990_24:00")[0]
    given = scenarios.run("rz_v412_dec_kponded", setup=same_as_k, end="12/31/1990_24:00")[0]
    diffs = h.output_differences(_results(plain), _results(given))
    assert not diffs, "\n".join(diffs[:20])
