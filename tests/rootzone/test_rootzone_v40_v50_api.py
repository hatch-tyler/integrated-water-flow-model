"""Library calls and run control on root zone v4.0 and v5.0 that the other
root zone tests make only on v4.12: restarting a run, future water demands,
crop budgets (v4.0) and land use areas of a period (v5.0).

The SampleModel's root zone is written as v4.0 (iwfm_harness.rootzone
.convert_to_v4x) or as a v5.0 root zone (convert_to_v50). What must hold:

- restart (as options/test_restart.py for v4.12): November restarted from
  the end of October with RESTART 1 is November of the uninterrupted run, in
  every root zone and land and water use budget value (v5.0 to round-off) and
  the end of simulation soil moisture;
- computing future demands (IW_Model_ComputeFutureWaterDemands) works on a
  copy of the root zone and rewinds the root zone time series files, so the
  run goes on as without it: every output is the plain run's;
- v4.0's non-ponded and ponded crop budgets, read through the model loaded
  for inquiry (with an end of simulation moisture file, which the inquiry
  model opens as an input), are the budget files'; a crop budget the model
  doesn't write has no columns;
- v5.0's land use areas of a period are the element area files' (ag:
  AgElemArea.dat; it read the subregional crop area file); a land use type
  v5.0 doesn't have is refused.
"""
import json
import shutil

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

MID = "10/31/1990_24:00"
END = "11/30/1990_24:00"
VERSIONS = ("4.0", "5.0")


def _convert(m, version):
    if version == "5.0":
        rootzone.convert_to_v50(m)
    else:
        rootzone.convert_to_v4x(m, version)


def _model(sample_source, tmp_path_factory, name, version, end=END):
    m = h.SampleModel(sample_source, tmp_path_factory.mktemp(name))
    m.set_end(end)
    _convert(m, version)
    return m


# ----------------------------------------------------------------------
# restart
# ----------------------------------------------------------------------
_RESTART = {}


@pytest.fixture(scope="module")
def restart(sample_source, tmp_path_factory):
    """{version: (uninterrupted model, restarted model)}: October with ISTRT 1,
    then November with RESTART 1 from its restart file; both print the end of
    simulation soil moisture."""
    def get(version):
        if version not in _RESTART:
            full = _model(sample_source, tmp_path_factory, f"rz4050_full_{version}", version)
            rootzone.set_final_moisture_file(full)
            full.run()
            first = _model(sample_source, tmp_path_factory, f"rz4050_oct_{version}", version, end=MID)
            first.set_main("ISTRT", 1)
            first.run()
            second = _model(sample_source, tmp_path_factory, f"rz4050_nov_{version}", version)
            rootzone.set_final_moisture_file(second)
            shutil.copy(first.sim / "IW_Restart.bin", second.sim / "IW_Restart.bin")
            second.set_main("RESTART", 1)
            run = second.run()
            assert run.n_steps == 30 and run["dates"][0] == "11/01/1990_24:00"
            _RESTART[version] = (full, second)
        return _RESTART[version]
    return get


@pytest.mark.parametrize("version", VERSIONS)
@pytest.mark.parametrize("name", ["RootZone.hdf", "LWU.hdf"])
def test_restart_continues_the_root_zone(restart, version, name):
    """v4.0: every value equal. v5.0 (whose restart data hold soil moisture as
    contents, without the moisture depths the fork adds for v4.x): to 1e-13 of
    the largest value of the table."""
    full, second = restart(version)
    a = rootzone.budget_tables(full.dir / "Results" / name)
    b = rootzone.budget_tables(second.dir / "Results" / name)
    rtol = 0.0 if version == "4.0" else 1e-13
    for loc, (ta, tb) in enumerate(zip(a, b), 1):
        scale = max(np.abs(v).max() for v in ta.values())
        for c in ta:
            n = len(tb[c])
            err = np.abs(ta[c][-n:] - tb[c]).max()
            assert err <= rtol * scale, f"{name} location {loc} {c}: differs by {err:.3e}"


@pytest.mark.parametrize("version", VERSIONS)
def test_restart_gives_the_final_moisture(restart, version):
    full, second = restart(version)
    a = (full.dir / "Results" / "FinalRootZoneMoist.out").read_bytes()
    assert a == (second.dir / "Results" / "FinalRootZoneMoist.out").read_bytes()


# ----------------------------------------------------------------------
# future demands
# ----------------------------------------------------------------------
def stepped(model):
    """Step through the run; with ../future.json compute future demands at its
    step and record them for each diversion and date."""
    import json
    import os
    future = json.load(open("../future.json")) if os.path.exists("../future.json") else None
    out, step = {}, 0
    while True:
        model.advance_time()
        step += 1
        model.read_timeseries_data()
        if future is not None and step == future["step"]:
            model.compute_future_water_demands(future["end"])
            model.compute_future_water_demands(future["dates"][0])     # computed already: nothing to do
            out["future"] = np.array([[model.get_future_water_demand_for_diversion(int(d), date)
                                       for d in model.get_diversion_ids()] for date in future["dates"]])
        model.simulate_for_one_timestep()
        model.print_results()
        model.advance_state()
        if model.is_end_of_simulation():
            break
    return out


@pytest.mark.parametrize("version", VERSIONS)
def test_future_demands_leave_the_run_unchanged(sample_source, tmp_path_factory, version):
    ref = _model(sample_source, tmp_path_factory, f"rz4050_ref_{version}", version)
    ref.run_api(stepped)
    m = _model(sample_source, tmp_path_factory, f"rz4050_future_{version}", version)
    (m.dir / "future.json").write_text(json.dumps(dict(
        step=2, end="10/10/1990_24:00", dates=["10/02/1990_24:00", "10/05/1990_24:00"])))
    r = m.run_api(stepped)
    assert r["future"].shape[0] == 2 and np.all(r["future"] >= 0)
    diffs = h.output_differences(ref.dir / "Results", m.dir / "Results")
    assert not diffs, diffs[:20]


# ----------------------------------------------------------------------
# v4.0 crop budgets through the inquiry model
# ----------------------------------------------------------------------
def crop_budgets(model):
    bt = model.get_budget_type_ids()
    out = {}
    for key in ("npcrop_rz", "npcrop_lwu", "pcrop_rz", "pcrop_lwu"):
        for loc in (1, 2, 3):
            tag = f"{key}_{loc}"
            try:
                out[f"{tag}_n"] = np.array(model.get_budget_n_columns(bt[key], loc))
                out[f"{tag}_titles"] = np.array([str(t) for t in model.get_budget_column_titles(bt[key], loc)])
                ts = model.get_budget_time_series(bt[key], loc)
                out[f"{tag}_cols"] = np.array([str(c) for c in ts.columns[1:]])
                out[tag] = ts.iloc[:, 1:].to_numpy(float)
            except Exception as e:
                out[f"{tag}_err"] = np.array(str(e)[:300])
    return out


@pytest.fixture(scope="module")
def v40_crops(sample_source, tmp_path_factory):
    """v4.0 with budgets of both non-ponded crops and the five ponded crops, and
    an end of simulation moisture file; loaded for inquiry after the run."""
    m = _model(sample_source, tmp_path_factory, "rz4050_crops", "4.0")
    files = rootzone.set_budget_crops(m)
    rootzone.set_final_moisture_file(m)
    m.run()
    return m, files, m.run_api(crop_budgets, inquiry=True)


@pytest.mark.parametrize("key,index", [("npcrop_rz", 0), ("npcrop_lwu", 1), ("pcrop_rz", 2), ("pcrop_lwu", 3)])
def test_crop_budgets_through_the_model(v40_crops, key, index):
    m, files, r = v40_crops
    tables = rootzone.budget_tables(files[index])
    for loc in (1, 2, 3):
        tag = f"{key}_{loc}"
        assert f"{tag}_err" not in r, str(r[f"{tag}_err"])
        n = int(r[f"{tag}_n"])
        assert n == len(tables[loc - 1]) == len(r[f"{tag}_titles"]), (n, len(tables[loc - 1]))
        got = r[tag]
        for j, c in enumerate(tables[loc - 1]):
            np.testing.assert_allclose(got[:, j], tables[loc - 1][c], rtol=1e-12, atol=1e-6, err_msg=f"{tag} {c}")


def test_crop_budget_not_written_has_no_columns(sample_source, tmp_path_factory):
    """The SampleModel writes a budget of crop TO only: the ponded crop budgets
    have no columns."""
    m = _model(sample_source, tmp_path_factory, "rz4050_nocrops", "4.0", end="10/05/1990_24:00")
    m.run()
    r = m.run_api(crop_budgets, inquiry=True)
    assert int(r["pcrop_rz_1_n"]) == 0 and int(r["pcrop_lwu_1_n"]) == 0
    assert int(r["npcrop_rz_1_n"]) > 0


# ----------------------------------------------------------------------
# v5.0 land use areas of a period
# ----------------------------------------------------------------------
def v50_areas(model):
    lu = model.get_land_use_type_ids_2()
    out = {}
    for name, key, i in (("ag", "general_ag", 1), ("urban", "urban", 1), ("native", "native_riparian", 1),
                         ("riparian", "native_riparian", 2), ("nonponded", "nonponded_ag", 1)):
        try:
            out[name] = model.get_land_use_areas_for_time_period(lu[key], i, end_date="10/31/1990_24:00").to_numpy()
        except Exception as e:
            out[f"{name}_err"] = np.array(str(e)[:300])
    return out


def test_v50_land_use_areas_for_a_period(sample_source, tmp_path_factory):
    """Each element's ag, urban, native and riparian areas of October 1990 are
    the element area files' (constant); non-ponded crops, which v5.0 doesn't
    have, are refused."""
    m = _model(sample_source, tmp_path_factory, "rz4050_v50_areas", "5.0", end="10/05/1990_24:00")
    m.run()
    r = m.run_api(v50_areas, inquiry=True)
    v50 = m.sim / "RootZone" / "v50"
    files = {"ag": ("AgElemArea.dat", 0), "urban": ("UrbanArea.dat", 0), "native": ("NVRVArea.dat", 0),
             "riparian": ("NVRVArea.dat", 1)}
    for name, (f, col) in files.items():
        assert f"{name}_err" not in r, str(r[f"{name}_err"])
        rows = rootzone._element_rows(v50 / f)
        expected = np.array([rows[e][col] for e in sorted(rows)])
        a = r[name]
        assert a.shape == (31, len(expected)), a.shape
        np.testing.assert_allclose(a, np.tile(expected, (31, 1)), rtol=1e-12, err_msg=name)
    assert "nonponded" not in r
    assert "not recognized" in str(r["nonponded_err"])
