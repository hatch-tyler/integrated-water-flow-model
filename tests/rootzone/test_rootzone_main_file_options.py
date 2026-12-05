"""Entries of the root zone main file that may be left out or given, in v4.1,
v4.11, v4.12 and v4.13 (written by iwfm_harness.rootzone's converters).

- The land use area scaling factor output line (ARSCLFL) came with later
  versions of the main files: v4.1, v4.11 and v4.13 files without it (the
  readers count the lines to tell) describe the same system, so the runs are
  the runs with the line (blank).
- v4.11 without the KPonded column (the ponded crops then use the soil's
  conductivity, as with KPonded -1, the SampleModel's value) is the same
  system too.
- v4.1 and v4.11 can print the final soil moisture (FNSMFL): both print the
  same file (v4.1 is v4.11 without Z-Budgets), with the four land use groups
  and a row per element, and the rest of the outputs are unchanged.
- Each of these models loads for inquiry (the final moisture file is then
  opened for reading), and so does a v4.12 model that prints the area scaling
  factors and crop budgets; a v4.13 model loaded for inquiry refuses an
  unknown land use type when asked for land use areas.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "10/31/1990_24:00"
FINAL = "FinalRootZoneMoist.out"


def _plain(version):
    def setup(m):
        if version == "4.13":
            rootzone.convert_to_v413(m)
        elif version != "4.12":
            rootzone.convert_to_v4x(m, version)
    return setup


def _options(version):
    def setup(m):
        _plain(version)(m)
        rootzone.remove_main_entry(m, "ARSCLFL")
        if version == "4.11":
            rootzone.drop_v4x_kponded(m)
        if version in ("4.1", "4.11"):
            rootzone.set_final_moisture_file(m, FINAL)
    return setup


def _v412_outputs(m):
    rootzone.set_main_entry(m, "ARSCLFL", r"..\Results\AreaScale.out")
    rootzone.set_budget_crops(m)


@pytest.fixture(scope="module")
def runs(scenarios):
    out = {}
    for v in ("4.1", "4.11", "4.13"):
        out[("plain", v)] = scenarios.run(f"rz_main_plain_{v}", setup=_plain(v), end=END)[0]
        out[("options", v)] = scenarios.run(f"rz_main_options_{v}", setup=_options(v), end=END)[0]
    out[("outputs", "4.12")] = scenarios.run("rz_main_outputs_4.12", setup=_v412_outputs, end=END)[0]
    return out


@pytest.mark.parametrize("version", ("4.1", "4.11", "4.13"))
def test_left_out_entries_give_the_same_run(runs, version):
    """Every output is the run's with the entries given (the final moisture
    file is the only new one)."""
    a, b = runs[("plain", version)], runs[("options", version)]
    diffs = [d for d in h.output_differences(a.dir / "Results", b.dir / "Results") if not d.startswith(FINAL)]
    assert not diffs, "\n".join(diffs[:20])


def test_v41_and_v411_print_the_same_final_moisture(runs):
    """The four land use groups with a row of contents per element (element ID
    and, per group, 2 non-ponded crops, 5 ponded crops, urban, native and
    riparian), the same in v4.1 and v4.11, between 0 and 1."""
    paths = [runs[("options", v)].dir / "Results" / FINAL for v in ("4.1", "4.11")]
    assert paths[0].read_bytes() == paths[1].read_bytes()
    tables = rootzone.read_final_moistures(paths[0])
    assert [t for t, _ in tables] == ["Non-Ponded Agricultural Lands", "Ponded Agricultural Lands", "Urban Lands",
                                      "Native and Riparian Vegetation Lands"]
    n = len(runs[("options", "4.1")].elements()[0])
    for (title, rows), width in zip(tables, (3, 6, 2, 3)):
        a = np.array(rows)
        assert a.shape == (n, width), (title, a.shape)
        assert np.array_equal(a[:, 0], np.arange(1, n + 1)), title
        assert np.all((a[:, 1:] >= 0.0) & (a[:, 1:] <= 1.0)), title


def inquiry_calls(model):
    """Land use areas of October 1990 of the first non-ponded crop and of an
    unknown land use type; the number of elements."""
    out = {"n_elements": np.array(model.get_n_elements())}
    lu = model.get_land_use_type_ids_2()
    for name, lut in (("nonponded", lu["nonponded_ag"]), ("unknown", 99)):
        try:
            out[name] = model.get_land_use_areas_for_time_period(lut, 1, end_date="10/31/1990_24:00").to_numpy()
        except Exception as e:
            out[f"{name}_err"] = np.array(str(e)[:400])
    return out


@pytest.mark.parametrize("key", [("options", "4.1"), ("options", "4.11"), ("options", "4.13"),
                                 ("outputs", "4.12")])
def test_loads_for_inquiry(runs, key):
    """The model loads for inquiry; the land use areas are the file's and an
    unknown land use type is refused with a message."""
    m = runs[key]
    r = m.run_api(inquiry_calls, inquiry=True)
    n = int(r["n_elements"])
    assert n == len(m.elements()[0])
    assert "nonponded_err" not in r, str(r["nonponded_err"])
    frac = rootzone.element_land_use(m)
    area = rootzone.element_areas(m)
    want = np.array([area[e] * frac[e][0] for e in sorted(frac)])
    assert r["nonponded"].shape == (31, n)
    assert np.abs(r["nonponded"] - want).max() <= 1e-9 * want.max()
    msg = str(r.get("unknown_err"))
    assert "Land use type for which element areas are being retrieved is not recognized!" in msg, msg
