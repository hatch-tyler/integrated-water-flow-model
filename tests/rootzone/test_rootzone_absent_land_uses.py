"""Root zones v4.0, v4.01 and v5.0 without some of their land uses.

Each land use group of these root zones is optional: its file name in the
root zone main file is left blank when it is not simulated (non-ponded crops,
ponded crops, urban and native/riparian vegetation in v4.0x; ag, urban and
native/riparian vegetation in v5.0). The SampleModel's root zone is written in
each version (iwfm_harness.rootzone) and some groups are left out
(rootzone.leave_out_land_uses), their area of each element given to another
group, so every element keeps all of its land; the supplies go to ag only
(IrigFrac.dat 1.0) when urban lands are left out and to urban only (0.0) when
ag is left out (urban applied water where there are no urban lands stops the
run: input_errors/test_rootzone_v40_v50_land_use_inputs.py). Each model runs
for ten days through the library, with an end of simulation soil moisture file,
and is loaded for inquiry after the run (May 1991, so that ag lands are
irrigated). What must hold:

- the land uses left out have no area and no flows in the root zone and land
  and water use budgets, and the budgets balance;
- the land uses kept cover the land of each subregion: their areas add up to
  the area of the subregion's elements (less the lake's elements);
- the ag or urban supply requirement of a land use left out is zero, and the
  kept ones' are the land and water use budget's, also for a list of
  subregions; at a lake (no place for a demand) they are refused;
- the land use areas of a period (inquiry) of a land use left out are zero;
  root zone v4.0 refuses general ag, which it doesn't have;
- the Z-Budgets (v4.01, v5.0) with the subregions as zones have no area of
  the land uses left out, and their areas are the budget's;
- the final soil moisture file has tables for the land uses kept only.

Fixed with these tests: v5.0 crashed without urban lands, or without ag or
native vegetation (it took the subregional areas of all three land uses to
split the inflow from upstream; with ifx it ended the run without a message);
v4.0 wrote the native and riparian areas into rows of its land use table
that do not exist without urban lands and set and advanced the areas of land
uses it doesn't simulate, and its demand fractions of an element had room for
every land use only when all of them were simulated (out of bounds); v4.0 and
v5.0 copied the soil moisture of land uses they don't simulate (not
allocated) at the start of each step, and v5.0 also zeroed their moisture
change and added their urban surface flow to groundwater.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

BDT, END = "04/30/1991_24:00", "05/10/1991_24:00"      # irrigation season
N_STEPS = 10
# name: (version, groups left out, (group that gets their area, column), ag fraction of supplies)
SCENARIOS = {
    "v40_ag_only": ("4.0", ("urban", "native"), ("nonponded", 0), 1.0),
    "v40_no_ag": ("4.0", ("nonponded", "ponded"), ("urban", 0), 0.0),
    "v401_nonponded_urban": ("4.01", ("ponded", "native"), ("nonponded", 0), None),
    "v401_nonponded_native": ("4.01", ("ponded", "urban"), ("nonponded", 0), 1.0),
    "v401_ponded_urban": ("4.01", ("nonponded", "native"), ("ponded", 0), None),
    "v50_ag_only": ("5.0", ("urban", "native"), ("ag", 0), 1.0),
    "v50_no_ag": ("5.0", ("ag",), ("urban", 0), 0.0),
}
# budget column prefixes of each group
PREFIX = {"urban": "Urban ", "native": "Native&Riparian Veg. ", "ag": "Ag. "}
# Z-Budget area columns of each group (v4.01, v5.0)
Z_AREAS = {"4.01": {"nonponded": ["Non-ponded Ag. Area (AC)"], "ponded": ["Rice Area (AC)", "Refuge Area (AC)"],
                    "urban": ["Urban Area (AC)"], "native": ["Native&Riparian Veg. Area (AC)"]},
           "5.0": {"ag": ["Ag. Area (AC)"], "urban": ["Urban Area (AC)"],
                   "native": ["Native&Riparian Veg. Area (AC)"]}}
# final soil moisture table titles of each group
MOISTURE_TITLES = {"nonponded": "Non-Ponded", "ponded": "Rice", "urban": "Urban", "native": "Native"}


def _ag_left_out(version, groups):
    return set(groups) >= ({"ag"} if version == "5.0" else {"nonponded", "ponded"})


def _set_ag_fraction(m, frac):
    """Every supply's fraction for ag (both columns of IrigFrac.dat)."""
    path = m.sim / "IrigFrac.dat"
    lines = h._read(path)
    hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and "_24:00" in l]
    assert len(hits) == 1, hits
    lines[hits[0]] = f"  09/30/2500_24:00   {frac}   {frac}\n"
    h._write(path, lines)


# ----------------------------------------------------------------------
# functions run in the model's process
# ----------------------------------------------------------------------
def stepped(model):
    """Run to the end recording the subregional ag and urban supply requirements
    (all subregions, and subregions 2 and 1 as a list); at the first step also
    ask for them at a lake, which is no place for a demand."""
    out = {"ag": [], "urban": [], "ag_list": [], "urban_list": []}
    sub_t, lake_t = model.get_location_type_id_subregion(), model.get_location_type_id_lake()
    msgs = {}
    while True:
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        out["ag"].append(np.asarray(model.get_supply_requirement_ag_subregions(), float))
        out["urban"].append(np.asarray(model.get_supply_requirement_urban_subregions(), float))
        out["ag_list"].append(np.asarray(model._get_supply_requirement_ag(sub_t, [2, 1], 1.0), float))
        out["urban_list"].append(np.asarray(model._get_supply_requirement_urban(sub_t, [2, 1], 1.0), float))
        if not msgs:
            for key, call in (("ag", model._get_supply_requirement_ag), ("urban", model._get_supply_requirement_urban)):
                try:
                    msgs[f"lake_{key}"] = np.asarray(call(lake_t, [1], 1.0), float)
                except Exception as e:
                    msgs[f"lake_{key}_err"] = np.array(str(e)[:400])
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    out = {k: np.array(v) for k, v in out.items()}
    out.update(msgs)
    return out


def inquired(model):
    """Land use areas of the first days and the Z-Budgets of subregion zones."""
    lu = model.get_land_use_type_ids_2()
    out = {}
    for name in ("general_ag", "nonponded_ag", "ponded_ag", "urban", "native_riparian"):
        try:
            a = model.get_land_use_areas_for_time_period(lu[name], 1, end_date="05/03/1991_24:00")
            out["lua_" + name] = a.to_numpy()
        except Exception as e:
            out["luaerr_" + name] = np.array(str(e)[:400])
    zt = model.get_zbudget_type_ids()
    elems = np.asarray(model.get_element_ids())
    zones = np.asarray(model.get_subregions_by_element())
    for key in ("rootzone", "lwu"):
        for zone in (1, 2):
            try:
                ts = model.get_zbudget_time_series(zt[key], zone, "horizontal", elems, np.ones_like(elems), zones)
            except Exception as e:
                out[f"zerr_{key}_{zone}"] = np.array(str(e)[:400])
                continue
            out[f"z_{key}_{zone}_cols"] = np.array([str(c) for c in ts.columns[1:]])
            out[f"z_{key}_{zone}"] = ts.iloc[:, 1:].to_numpy(float)
    return out


# ----------------------------------------------------------------------
# runs
# ----------------------------------------------------------------------
_RUNS = {}


@pytest.fixture(scope="module")
def runs(sample_source, tmp_path_factory):
    def get(name):
        if name not in _RUNS:
            version, groups, into, frac = SCENARIOS[name]
            try:
                m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"rzabs_{name}"))
                m.set_main("BDT", BDT)
                m.set_end(END)
                if version == "5.0":
                    rootzone.convert_to_v50(m)
                else:
                    rootzone.convert_to_v4x(m, version)
                rootzone.leave_out_land_uses(m, groups, into)
                if frac is not None:
                    _set_ag_fraction(m, frac)
                rootzone.set_final_moisture_file(m)
                rec = m.run_api(stepped)
                rec.update(m.run_api(inquired, inquiry=True))
                _RUNS[name] = (m, rec)
            except Exception as e:
                _RUNS[name] = e
        if isinstance(_RUNS[name], Exception):
            raise _RUNS[name]
        return _RUNS[name]
    return get


def _tables(m, name):
    return rootzone.budget_tables(m.dir / "Results" / name)


def _land_area(m):
    """{subregion: area of its elements that are not under the lake}."""
    eids, _, sub = m.elements()
    areas = rootzone.element_areas(m)
    lakes = rootzone.lake_elements(m)
    out = {}
    for e, s in zip(eids, sub):
        if int(e) not in lakes:
            out[int(s)] = out.get(int(s), 0.0) + areas[int(e)]
    return out


# ----------------------------------------------------------------------
# tests
# ----------------------------------------------------------------------
@pytest.mark.parametrize("name", sorted(SCENARIOS))
def test_left_out_land_uses_have_no_flows(runs, name):
    m, rec = runs(name)
    version, groups, _, _ = SCENARIOS[name]
    left_out = [g for g in groups if g in PREFIX]
    if _ag_left_out(version, groups):
        left_out.append("ag")
    assert left_out or version == "4.01"
    for budget in ("RootZone.hdf", "LWU.hdf"):
        for t in _tables(m, budget):
            for g in left_out:
                cols = [c for c in t if c.startswith(PREFIX[g])]
                for c in cols:
                    assert not np.any(t[c]), f"{budget} {c}: {t[c][:3]}"
            for c in [c for c in t if c.endswith("Discrepancy (=)")]:
                storage = np.abs(t[c.replace("Discrepancy (=)", "Beginning Storage (+)")]).max()
                assert np.abs(t[c]).max() <= 1e-9 * max(storage, 1.0), (c, np.abs(t[c]).max())


@pytest.mark.parametrize("name", sorted(SCENARIOS))
def test_kept_land_uses_cover_the_land(runs, name):
    """The areas of the land uses kept add up, in each subregion and at every
    step, to the area of its elements less the lake's."""
    m, _ = runs(name)
    land = _land_area(m)
    tables = _tables(m, "RootZone.hdf")
    for k in (1, 2):
        t = tables[k - 1]
        total = sum(t[c] for c in t if " Area (" in c)
        assert len(total) == N_STEPS
        np.testing.assert_allclose(total, land[k], rtol=1e-9, err_msg=f"subregion {k}")


@pytest.mark.parametrize("name", sorted(SCENARIOS))
def test_supply_requirements(runs, name):
    """The supply requirement of ag or urban lands left out is zero; the kept
    ones' is the land and water use budget's (urban: not zero)."""
    m, rec = runs(name)
    version, groups, _, _ = SCENARIOS[name]
    lwu = _tables(m, "LWU.hdf")
    for key, title, left_out in (("ag", "Ag. Supply Requirement (+)", _ag_left_out(version, groups)),
                                 ("urban", "Urban Supply Requirement (+)", "urban" in groups)):
        if left_out:
            assert not rec[key].any(), key
            continue
        for k in (1, 2):
            np.testing.assert_allclose(rec[key][:, k - 1], lwu[k - 1][title], rtol=1e-12, atol=1e-6,
                                       err_msg=f"{key} subregion {k}")
    if "urban" not in groups:
        assert rec["urban"].max() > 0
    for key in ("ag", "urban"):
        np.testing.assert_array_equal(rec[f"{key}_list"], rec[key][:, ::-1], err_msg=f"{key} for a list")


@pytest.mark.parametrize("name", sorted(SCENARIOS))
def test_no_supply_requirement_at_a_lake(runs, name):
    """A lake is no place for a supply requirement: asking for one is refused,
    but for a land use left out, which has none anywhere (v4.0x: urban; v5.0: ag
    and urban)."""
    _, rec = runs(name)
    version, groups, _, _ = SCENARIOS[name]
    for key, kind in (("ag", "Agricultural"), ("urban", "Urban")):
        left_out = "urban" in groups if key == "urban" else _ag_left_out(version, groups)
        if left_out and (key == "urban" or version == "5.0"):
            np.testing.assert_array_equal(rec[f"lake_{key}"], [0.0])
            continue
        assert f"{kind} water demand cannot be retrieved at the specified location type" in             str(rec.get(f"lake_{key}_err")), (key, rec.get(f"lake_{key}"))


@pytest.mark.parametrize("name", sorted(SCENARIOS))
def test_land_use_areas_for_a_period(runs, name):
    """Inquiry: the element areas of a land use left out are zero for the
    period; those of the kept land use that got the area are not. v4.x has no
    general ag (refused), v5.0 no non-ponded or ponded crops (refused)."""
    _, rec = runs(name)
    version, groups, into, _ = SCENARIOS[name]
    if version == "5.0":
        names = {"ag": "general_ag", "urban": "urban", "native": "native_riparian"}
        refused = ("nonponded_ag", "ponded_ag")
    else:
        names = {"nonponded": "nonponded_ag", "ponded": "ponded_ag", "urban": "urban",
                 "native": "native_riparian"}
        refused = ("general_ag",)
    for g in groups:
        a = rec[f"lua_{names[g]}"]
        assert a.shape == (3, 400) and not a.any(), g
    for r in refused:
        assert "Land use type for which element areas are being retrieved is not recognized" in \
            str(rec[f"luaerr_{r}"]), str(rec.get(f"luaerr_{r}"))
    if version == "5.0":            # v4.x area files hold fractions of the element areas (FACT 0.0)
        assert rec[f"lua_{names[into[0]]}"].max() > 0


@pytest.mark.parametrize("name", [n for n, s in sorted(SCENARIOS.items()) if s[0] != "4.0"])
def test_zone_budget_areas(runs, name):
    """The Z-Budgets with the subregions as zones have no area of the land uses
    left out, and the areas of the kept ones add up to the budget's."""
    m, rec = runs(name)
    version, groups, _, _ = SCENARIOS[name]
    tables = _tables(m, "RootZone.hdf")
    for key in ("rootzone", "lwu"):
        for zone in (1, 2):
            assert f"zerr_{key}_{zone}" not in rec, str(rec[f"zerr_{key}_{zone}"])
            cols = list(rec[f"z_{key}_{zone}_cols"])
            z = rec[f"z_{key}_{zone}"]
            assert z.shape[0] == N_STEPS
            for g in groups:
                for c in Z_AREAS[version][g]:
                    if c in cols:
                        assert not z[:, cols.index(c)].any(), (key, zone, c)
            if key == "rootzone":
                area = sum(z[:, cols.index(c)] for cs in Z_AREAS[version].values() for c in cs)
                t = tables[zone - 1]
                budget = sum(t[c] for c in t if " Area (" in c)
                np.testing.assert_allclose(area, budget, rtol=1e-9, err_msg=f"zone {zone}")


@pytest.mark.parametrize("name", sorted(SCENARIOS))
def test_final_moisture_tables(runs, name):
    m, _ = runs(name)
    version, groups, _, _ = SCENARIOS[name]
    titles = [t for t, _ in rootzone.read_final_moistures(m.dir / "Results" / "FinalRootZoneMoist.out")]
    assert titles, "no tables"
    for g in groups:
        word = "Ag" if g == "ag" else MOISTURE_TITLES[g]
        assert not any(word.lower() in t.lower() for t in titles), (g, titles)
