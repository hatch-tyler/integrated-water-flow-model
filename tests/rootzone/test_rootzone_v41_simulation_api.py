"""Library calls on a root zone v4.1 loaded for simulation, with all land uses
and with some land use files left out (test_rootzone_v41_api.py makes the same
kind of calls on a v4.1 model loaded for inquiry).

The SampleModel's root zone written as v4.1 (iwfm_harness.rootzone
convert_to_v4x) with budgets of every crop (set_budget_crops) is stepped
through the library for ten days; after the fifth step (its outputs printed)
the test's function asks the simulation model for:

- the land use areas of the first days, for every land use type, read through
  the open land use files, and an unknown land use type, which is refused;
- the crop budgets' column titles and time series, which must be what the run
  writes to the crop budget files;
- the ag and urban supply requirements at a list of elements, at an element
  that is not in the model and at a location type that has none: the last two
  must be refused with a message (an element ID not in the model used to be
  read at index 0, out of bounds);
- future demands computed twice to the same date (the second call has
  nothing to do and must not change them) and asked for at a date they were
  not computed for, which is refused;
- nothing else: the run goes on as without the calls.

The same calls are made on v4.1 root zones without some land use files
(test_rootzone_land_use_options.py: the elements of the missing land uses go
to the others): a land use left out has no area and no supply requirement,
and the outputs are those of v4.11 written the same way (v4.1 is v4.11 without
Z-Budgets; test_rootzone_v411.py).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "10/10/1990_24:00"
CALL_STEP = 5
CALL_END = "10/05/1990_24:00"
CROP_FILES = {"npcrop_rz": "RZBud_NP_Crops.hdf", "npcrop_lwu": "LWU_NP_Crops.hdf",
              "pcrop_rz": "RZBud_P_Crops.hdf", "pcrop_lwu": "LWU_P_Crops.hdf"}
LIST_ELEMENTS = [5, 1, 400, 201, 250]

# land use files left out: (main file entries blanked, the file and columns that take
# the elements of the missing land uses, the columns of the land uses kept);
# columns of rootzone.element_land_use: TO AL, five ponded crops, urban, native, riparian
PARTIAL = {"nonponded_urban": (("PFL", "NVRVFL"), "NonPondedAg/CropAreas.dat", [1.0, 0.0], [0, 1, 7]),
           "ponded_urban": (("AGNPFL", "NVRVFL"), "PondedAg/RiceAreas.dat", [0.0, 0.0, 1.0, 0.0, 0.0],
                            [2, 3, 4, 5, 6, 7]),
           "no_urban": (("URBFL",), "NativeVeg/NativeVegArea.dat", [1.0, 0.0], [0, 1, 2, 3, 4, 5, 6, 8, 9])}
# land use types each configuration leaves out
MISSING = {"all": (), "nonponded_urban": ("ponded_ag", "native_riparian"),
           "ponded_urban": ("nonponded_ag", "native_riparian")}


def v41_sim_calls(model):
    """Step to the end; after step CALL_STEP make the calls of the module docstring."""
    out = {}
    with open("../calls.txt") as f:
        n_steps, call_step, call_end, elems = f.read().split(";")
    n_steps, call_step = int(n_steps), int(call_step)
    elems = [int(e) for e in elems.split(",")]

    def rec(key, call):
        try:
            v = call()
            if hasattr(v, "columns"):
                out[key + "_cols"] = np.array([str(c) for c in v.columns])
                v = v.select_dtypes("number").to_numpy(float)
            if isinstance(v, list) and v and isinstance(v[0], str):
                out[key] = np.array(v)
            else:
                out[key] = np.asarray(v, dtype=float)
        except Exception as e:
            out[key + "_err"] = np.array(str(e)[:400])

    for step in range(1, n_steps + 1):
        model.advance_time()
        model.read_timeseries_data()
        model.simulate_for_one_timestep()
        model.print_results()
        if step == call_step:
            lu = model.get_land_use_type_ids_2()
            bt = model.get_budget_type_ids()
            el_t = model.get_location_type_id_element()
            node_t = model.get_location_type_id_node()
            for name, crop in (("nonponded_ag", 1), ("nonponded_ag", 2), ("ponded_ag", 3), ("urban", 1),
                               ("native_riparian", 1), ("native_riparian", 2)):
                rec(f"lua_{name}_{crop}", lambda: model.get_land_use_areas_for_time_period(
                    lu[name], crop, begin_date="10/01/1990_24:00", end_date=call_end))
            rec("lua_unknown", lambda: model.get_land_use_areas_for_time_period(
                99, 1, begin_date="10/01/1990_24:00", end_date=call_end))
            for key in ("npcrop_rz", "npcrop_lwu", "pcrop_rz", "pcrop_lwu"):
                rec(f"titles_{key}", lambda: list(model.get_budget_column_titles(bt[key], 1)))
                rec(f"ts_{key}", lambda: model.get_budget_time_series(bt[key], 1, begin_date="10/01/1990_24:00",
                                                                              end_date=call_end))
            for what in ("ag", "urban"):
                get = getattr(model, f"_get_supply_requirement_{what}")
                rec(f"req_{what}_all", getattr(model, f"get_supply_requirement_{what}_elements"))
                rec(f"req_{what}_list", lambda: get(el_t, elems, 1.0))
                rec(f"req_{what}_unknown_element", lambda: get(el_t, [1, 9999], 1.0))
                rec(f"req_{what}_node", lambda: get(node_t, [1], 1.0))
            div = int(model.get_diversion_ids()[0])
            dates = ("10/06/1990_24:00", "10/08/1990_24:00")
            rec("future_1", lambda: model.compute_future_water_demands(dates[1]) or 0.0)
            rec("future_first", lambda: [model.get_future_water_demand_for_diversion(div, d) for d in dates])
            rec("future_2", lambda: model.compute_future_water_demands(dates[1]) or 0.0)
            rec("future_again", lambda: [model.get_future_water_demand_for_diversion(div, d) for d in dates])
            rec("future_not_computed", lambda: model.get_future_water_demand_for_diversion(div, "10/20/1990_24:00"))
        model.advance_state()
    return out


def _calls_file(m):
    (m.dir / "calls.txt").write_text(f"10;{CALL_STEP};{CALL_END};" + ",".join(map(str, LIST_ELEMENTS)))


def _partial(name):
    """Leave out the land use files of PARTIAL[name] (the v4.12 SampleModel)."""
    tags, rel, fill, kept = PARTIAL[name]

    def setup(m):
        lu = rootzone.element_land_use(m)
        rootzone.set_land_use_fractions(m, rel, {e: fill for e, x in lu.items() if x[kept].sum() == 0})
        for t in tags:
            rootzone.set_main_entry(m, t, "")
    return setup


@pytest.fixture(scope="module")
def runs(sample_source, tmp_path_factory):
    """{config: (v4.1 model, calls)} of the runs through the library (made on first use)."""
    cache = {}

    def get(config):
        if config not in cache:
            m = h.SampleModel(sample_source, tmp_path_factory.mktemp(f"rz41_sim_{config}"))
            m.set_end(END)
            if config != "all":
                _partial(config)(m)
            rootzone.convert_to_v4x(m, "4.1")
            rootzone.set_budget_crops(m)
            _calls_file(m)
            cache[config] = (m, m.run_api(v41_sim_calls))
        return cache[config]
    return get


def _err(r, key):
    return str(r.get(f"{key}_err", ""))


def test_land_use_areas_through_the_open_files(runs):
    """Every land use's areas at the first days are its file's fractions times
    the element areas; an unknown land use type is refused."""
    m, r = runs("all")
    frac = rootzone.element_land_use(m)
    area = rootzone.element_areas(m)
    eids = sorted(frac)
    for name, crop, column in (("nonponded_ag", 1, 0), ("nonponded_ag", 2, 1), ("ponded_ag", 3, 4),
                               ("urban", 1, 7), ("native_riparian", 1, 8), ("native_riparian", 2, 9)):
        key = f"lua_{name}_{crop}"
        assert f"{key}_err" not in r, _err(r, key)
        want = np.array([area[e] * frac[e][column] for e in eids])
        got = r[key]
        assert got.shape == (5, len(eids)), (key, got.shape)
        assert np.abs(got - want).max() <= 1e-9 * max(want.max(), 1.0), key
    assert "Land use type for which element areas are being retrieved is not recognized!" in _err(r, "lua_unknown")


def test_crop_budgets_during_the_run_are_the_files(runs):
    """The crop budgets' titles and their first five days, asked of the
    simulation model, are what the run writes to the files."""
    m, r = runs("all")
    for key, name in CROP_FILES.items():
        assert f"titles_{key}_err" not in r, _err(r, f"titles_{key}")
        assert f"ts_{key}_err" not in r, _err(r, f"ts_{key}")
        table = rootzone.budget_tables(m.dir / "Results" / name)[0]
        assert len(r[f"titles_{key}"]) == len(table), key
        got = r[f"ts_{key}"]
        assert got.shape == (5, len(table)), (key, got.shape)
        want = np.column_stack([table[c][:5] for c in table])
        assert np.abs(got - want).max() <= 1e-12 * max(np.abs(want).max(), 1.0), key


def test_supply_requirements_at_locations(runs):
    """A list of elements gets their entries of the element arrays; an element
    not in the model and a location type without supply requirements (nodes)
    are refused with a message."""
    _, r = runs("all")
    idx = np.array(LIST_ELEMENTS) - 1
    for what in ("ag", "urban"):
        for k in (f"req_{what}_all", f"req_{what}_list"):
            assert f"{k}_err" not in r, _err(r, k)
        assert np.array_equal(r[f"req_{what}_list"], r[f"req_{what}_all"][idx]), what
        assert "One or more elements listed to retrieve water demand are not in the model!" in \
            _err(r, f"req_{what}_unknown_element"), _err(r, f"req_{what}_unknown_element")
        word = "Agricultural" if what == "ag" else "Urban"
        assert f"{word} water demand cannot be retrieved at the specified location type." in \
            _err(r, f"req_{what}_node"), _err(r, f"req_{what}_node")
    assert r["req_ag_all"].sum() + r["req_urban_all"].sum() > 0


def test_future_demands_computed_twice(runs):
    """Computing future demands again to a date they reach has nothing to do:
    the demands are the same; a date they were not computed for is refused."""
    _, r = runs("all")
    for k in ("future_1", "future_first", "future_2", "future_again"):
        assert f"{k}_err" not in r, _err(r, k)
    assert np.array_equal(r["future_first"], r["future_again"])
    assert "Future demands for 10/20/1990_24:00 have not been computed!" in _err(r, "future_not_computed")


@pytest.mark.parametrize("config", ["nonponded_urban", "ponded_urban"])
def test_missing_land_uses_have_no_area_or_requirement(runs, config):
    """A land use left out has no area and the land uses given cover every
    element; without urban lands the urban supply requirement is zero and
    without ag lands the ag one."""
    m, r = runs(config)
    area = rootzone.element_areas(m)
    total = np.zeros(5)
    for name, crop in (("nonponded_ag", 1), ("nonponded_ag", 2), ("ponded_ag", 3), ("urban", 1),
                       ("native_riparian", 1), ("native_riparian", 2)):
        key = f"lua_{name}_{crop}"
        assert f"{key}_err" not in r, _err(r, key)
        if name in MISSING[config]:
            assert not r[key].any(), key
        total += r[key].sum(axis=1)
    # (the files give lake elements land use too; ponded crops other than 3 were
    # not asked for)
    want = sum(area.values())
    if "ponded_ag" not in MISSING[config]:
        assert np.all(total <= want * (1 + 1e-12))
    else:
        assert np.abs(total - want).max() <= 1e-9 * want, (config, total, want)
    for what, gone in (("urban", "urban" in MISSING[config]),
                       ("ag", {"nonponded_ag", "ponded_ag"} <= set(MISSING[config]))):
        for k in (f"req_{what}_all", f"req_{what}_list"):
            assert f"{k}_err" not in r, _err(r, k)
        if gone:
            assert not r[f"req_{what}_all"].any() and not r[f"req_{what}_list"].any(), what


@pytest.mark.parametrize("config", ["nonponded_urban", "ponded_urban"])
def test_v41_without_land_use_files_is_v411(runs, scenarios, config):
    """The v4.1 run through the library prints what v4.11 written the same way
    prints (text outputs identical, root zone and land and water use budgets
    the same)."""
    m41, _ = runs(config)

    def setup(m):
        _partial(config)(m)
        rootzone.convert_to_v4x(m, "4.11")
        rootzone.set_budget_crops(m)
    m411 = scenarios.run(f"rz41_sim_{config}_v4.11", setup=setup, end=END)[0]
    pairs = [(m411, m41)]                       # (newer version, earlier version)
    if config == "no_urban":
        pairs.append((scenarios.run(f"rz41_sim_{config}_v4.12", setup=setup("4.12"), end=END)[0], m411))
    for new, old in pairs:
        rn, ro = new.dir / "Results", old.dir / "Results"
        diffs = h.text_output_differences(rn, ro)
        assert not diffs, "\n".join(diffs)
        for f in ("RootZone.hdf", "LWU.hdf"):
            for loc, (tn, to) in enumerate(zip(rootzone.budget_tables(rn / f), rootzone.budget_tables(ro / f)), 1):
                d = rootzone.column_differences(tn, to)
                assert not d, (f, loc, d[:10])


def test_urban_water_without_urban_lands_is_refused(sample_source, tmp_path_factory):
    """Without the urban land use file the SampleModel still delivers water to
    urban lands (element pumping and diversions); the root zone refuses it, at
    the first step, with a message naming an element."""
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp("rz41_sim_no_urban"))
    m.set_end("10/02/1990_24:00")
    _partial("no_urban")(m)
    rootzone.convert_to_v4x(m, "4.1")
    with pytest.raises(RuntimeError, match=r"Urban applied water at element \d+ cannot be non-zero"):
        m.run()
