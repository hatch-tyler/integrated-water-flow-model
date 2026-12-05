"""Land use options of the v4.1x root zone the SampleModel does not use.

- Irrigation target soil moisture (TRGSMFL; a fraction of field capacity,
  1.0 when not given) and minimum percolation (DPFL; a fraction of the
  infiltrated irrigation water, 0 when not given) of the non-ponded crops.
  Both only act when a crop is irrigated, so the run is the SampleModel's
  until the first irrigation (June in subregion 1); then irrigating to 90% of
  field capacity needs less water, and a minimum percolation of 30% more water
  and more percolation. Subregion 2 grows no non-ponded crops: unchanged.
- A root zone without some land use files (ponded crops and native
  vegetation, or non-ponded crops and native vegetation): the elements of the
  missing land uses are given to the others (the land use areas of an element
  must not add up to zero), so the land use areas still add up to the model
  area; written as v4.11 the same system gives the same outputs.
- Urban demand distributed by urban area (FRACDM -1 at every element) instead
  of by the given fractions: each element's urban supply requirement is its
  share of the urban area, and the total is the same.
- Surface flow of every land use sent to the groundwater under another
  element (v4.12 destination type 5): it arrives in the receiving element's
  land use (all tomatoes) as "Surface Flow to GW" and is what the streams lose.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END_DEC = "12/31/1990_24:00"
END_JUL = "07/31/1991_24:00"     # past the first irrigation of the non-ponded crops (June)
ROUNDOFF = 1e-12
REQ = "Ag. Supply Requirement (+)"


def _results(m):
    return m.dir / "Results"


def _table(m, name, loc):
    return rootzone.budget_tables(_results(m) / name)[loc - 1]


def _scale(table):
    return max(np.abs(v).max() for k, v in table.items() if "Area" not in k)


# ----------------------------------------------------------------------
# irrigation target soil moisture and minimum percolation
# ----------------------------------------------------------------------
@pytest.fixture(scope="module")
def irrigation(scenarios):
    def opt(tag, value):
        return lambda m: rootzone.set_nonponded_optional_file(m, tag, [value], [1, 1])
    return {k: scenarios.run(f"rz_jul_{k}", setup=s, end=END_JUL)[0]
            for k, s in (("plain", None), ("target", opt("TRGSMFL", 0.9)), ("minperc", opt("DPFL", 0.3)))}


def test_options_act_from_the_first_irrigation(irrigation):
    """Until the first day subregion 1 needs irrigation water, the requirements
    are the SampleModel's; that day the target of 90% of field capacity needs
    less, the minimum percolation more."""
    plain = _table(irrigation["plain"], "LWU.hdf", 1)[REQ]
    first = int(np.argmax(plain > 0))
    assert plain[first] > 0 and first > 200, first
    target = _table(irrigation["target"], "LWU.hdf", 1)[REQ]
    minperc = _table(irrigation["minperc"], "LWU.hdf", 1)[REQ]
    assert np.array_equal(target[:first], plain[:first]) and np.array_equal(minperc[:first], plain[:first])
    assert 0 < target[first] < plain[first] < minperc[first]
    assert minperc.sum() > plain.sum()


def test_minimum_percolation_is_imposed(irrigation):
    """With a minimum percolation the ag percolation is never less than the
    SampleModel's, and more in all."""
    a = _table(irrigation["plain"], "RootZone.hdf", 1)["Ag. Percolation (-)"]
    b = _table(irrigation["minperc"], "RootZone.hdf", 1)["Ag. Percolation (-)"]
    assert np.all(b >= a) and b.sum() > a.sum()


def test_options_leave_ponded_crops_alone(irrigation):
    """Subregion 2 grows rice and no non-ponded crops: its land and water use
    budget is the SampleModel's with either option."""
    plain = _table(irrigation["plain"], "LWU.hdf", 2)
    for k in ("target", "minperc"):
        t = _table(irrigation[k], "LWU.hdf", 2)
        assert all(np.array_equal(t[c], plain[c]) for c in plain if c.startswith("Ag.")), k


# ----------------------------------------------------------------------
# land use files left out
# ----------------------------------------------------------------------
# (files left out, the file and columns that take the elements of the missing land uses)
PARTIAL = {"nonponded_urban": (("PFL", "NVRVFL"), "NonPondedAg/CropAreas.dat", [1.0, 0.0], [0, 1, 7]),
           "ponded_urban": (("AGNPFL", "NVRVFL"), "PondedAg/RiceAreas.dat", [0.0, 0.0, 1.0, 0.0, 0.0], [2, 3, 4, 5, 6, 7])}


def _partial(name, version):
    tags, rel, fill, kept = PARTIAL[name]

    def setup(m):
        lu = rootzone.element_land_use(m)
        rootzone.set_land_use_fractions(m, rel, {e: fill for e, x in lu.items() if x[kept].sum() == 0})
        for t in tags:
            rootzone.set_main_entry(m, t, "")
        if version != "4.12":
            rootzone.convert_to_v4x(m, version)
    return setup


@pytest.fixture(scope="module")
def partial(scenarios):
    out = {"plain": scenarios.run("rz_dec_plain", end=END_DEC)[0]}
    for name in PARTIAL:
        for v in ("4.12", "4.11"):
            out[(name, v)] = scenarios.run(f"rz_dec_{name}_{v}", setup=_partial(name, v), end=END_DEC)[0]
    return out


@pytest.mark.parametrize("name", sorted(PARTIAL))
def test_land_uses_given_take_the_whole_area(partial, name):
    """The land uses given cover the elements of those left out: in each
    subregion their areas add up to the SampleModel's total land use area,
    and the land uses left out have none."""
    for loc in (1, 2, 3):
        plain = _table(partial["plain"], "RootZone.hdf", loc)
        t = _table(partial[(name, "4.12")], "RootZone.hdf", loc)
        areas = [k for k in plain if k.endswith("Area (SQ FT)")]
        total = sum(plain[k] for k in areas)
        assert np.abs(sum(t[k] for k in areas) - total).max() <= ROUNDOFF * total.max(), (loc, name)
        assert not t["Native&Riparian Veg. Area (SQ FT)"].any()


@pytest.mark.parametrize("name", sorted(PARTIAL))
def test_v411_without_land_use_files_reproduces_v412(partial, name):
    """Text outputs identical and root zone budgets the same as v4.12's (the
    v4.11 Z-Budget files are written without the missing land uses)."""
    a, b = _results(partial[(name, "4.12")]), _results(partial[(name, "4.11")])
    diffs = h.text_output_differences(a, b)
    assert not diffs, "\n".join(diffs)
    diffs = []
    names = ("RootZone.hdf", "LWU.hdf") + (("RZBud_TO.hdf", "LWU_TO.hdf") if name == "nonponded_urban" else ())
    for f in names:
        for loc, (ta, tb) in enumerate(zip(rootzone.budget_tables(a / f), rootzone.budget_tables(b / f)), 1):
            diffs += [f"{f} location {loc}: {d}" for d in rootzone.column_differences(ta, tb)]
    for f in ("RootZone_ZBud.hdf", "LWU_ZBud.hdf"):
        diffs += [f"{f}: {d}" for d in rootzone.column_differences(rootzone.zbudget_tables(a / f),
                                                                     rootzone.zbudget_tables(b / f))]
    assert not diffs, "\n".join(diffs[:20])


# ----------------------------------------------------------------------
# urban demand by urban area
# ----------------------------------------------------------------------
def _demand_by_area(m):
    path = m.sim / "RootZone" / "Urban" / "Urban_MAIN.dat"
    lines = h._read(path)
    n = 0
    for i, l in enumerate(lines):
        f = l.split()
        if not h._is_comment(l) and "/" not in l and len(f) == 10:   # IE PERV CNURB ICPOPUL ICWTRUSE FRACDM ...
            f[5] = "-1.0"
            lines[i] = "   " + "   ".join(f) + "\n"
            n += 1
    assert n == len(m.elements()[0])
    h._write(path, lines)


def test_urban_demand_by_urban_area(scenarios, partial):
    """FRACDM -1: every element's urban supply requirement is the total times
    its share of the urban area (Z-Budget), and the total is the SampleModel's."""
    m = scenarios.run("rz_dec_fracdm", setup=_demand_by_area, end=END_DEC)[0]
    plain = _table(partial["plain"], "LWU.hdf", 3)["Urban Supply Requirement (+)"]
    total = _table(m, "LWU.hdf", 3)["Urban Supply Requirement (+)"]
    assert np.abs(total - plain).max() <= ROUNDOFF * plain.max() and plain.min() > 0
    z = rootzone.zbudget_tables(_results(m) / "LWU_ZBud.hdf")
    area, req = z["Layer_1/Urban Area"], z["Layer_1/Urban Supply Requirement (+)"]
    share = area / area.sum(axis=1, keepdims=True)
    assert np.abs(req - share * req.sum(axis=1, keepdims=True)).max() <= ROUNDOFF * req.max()


# ----------------------------------------------------------------------
# surface flow to another element's groundwater
# ----------------------------------------------------------------------
def test_surface_flows_to_another_elements_groundwater(scenarios, partial):
    """A tomato element (2), a rice element, an urban element (201) and a
    native vegetation element (400) send their surface flows to the
    groundwater under element 1 (all tomatoes), and a tomato element (3) to
    the rice element's: each arrives in the receiving land use as 'Surface
    Flow to GW' from its land use, and all of it is what the streams lose."""
    def setup(m):
        lu = rootzone.element_land_use(m)
        rice = min(e for e, x in lu.items() if x[2:7].sum() > 0)
        rootzone.set_surface_flow_destinations(
            m, [(1, 18), (1, 6), (rootzone.DEST_GW, 1), (rootzone.DEST_GW, rice)],
            {**{e: (3, 3, 3, 3) for e in (2, rice, 201, 400)}, 3: (4, 4, 4, 4)})
    m = scenarios.run("rz_dec_to_other_gw", setup=setup, end=END_DEC)[0]
    plain = partial["plain"]
    t1 = _table(m, "RootZone.hdf", 1)
    for src in ("Ag", "Urban Indrs", "Urban Outdrs", "Native Veg"):
        assert t1[f"Ag. Surface Flow to GW ({src})"].sum() > 0, src
    total = sum(v for k, v in rootzone.budget_totals(_results(m) / "RootZone.hdf").items()
                if "Surface Flow to GW" in k)
    sa, sb = (rootzone.budget_totals(_results(x) / "StrmBud.hdf") for x in (plain, m))
    lost = sa["Runoff (+)"] + sa["Return Flow (+)"] - sb["Runoff (+)"] - sb["Return Flow (+)"]
    assert np.abs(lost - total).max() <= ROUNDOFF * np.abs(sa["Runoff (+)"]).max()
