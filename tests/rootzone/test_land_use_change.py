"""Land use that changes during a run, and the end-of-simulation soil
moisture output, in root zone v4.12, v4.0, v4.1 and v5.0.

The SampleModel's land use never changes (one record of fractions per
element), so the root zone never moves soil moisture between land uses. Here
the land use area files get a second record (iwfm_harness.rootzone
set_land_use_change): from 10/16/1990 a third of the elements keep their land
use, a third switch to another one entirely (urban elements, which have an
urban demand, keep half) and a third split half and half,
along the cycle TO -> rice -> urban -> native -> AL -> riparian -> TO. When a
land use shrinks, its moisture goes to the land uses that grow in the same
element (RedistributeMoist of each version). What must hold:

- the root zone budget's areas are the files' before the change and the new
  ones after, in each subregion (lake elements left out);
- moisture is neither made nor lost: the land uses' "Net Gain from Land
  Expansion" add up to zero in each subregion at the step of the change (and
  are zero at every other step), each land use's storage at the beginning of a
  step is its storage at the end of the one before, and each land use budget
  balances at every step;
- the final soil moisture file (v4.0, v4.1, v5.0) gives contents that, times
  root depth and area (the pervious area for urban land), are the ending
  storage of the root zone budget's last step for ag, urban and native and
  riparian land in each subregion.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "11/30/1990_24:00"
CHANGE = "10/15/1990_24:00"
STEP_OF_CHANGE = 15                     # 10/16/1990, counted from 0
VERSIONS = ("4.12", "4.0", "4.1", "5.0")
FINAL = ("4.0", "4.1", "5.0")
GROUPS = ("Ag. ", "Urban ", "Native&Riparian Veg. ")
NEXT = {0: 2 + 2, 4: 7, 7: 8, 8: 1, 1: 9, 9: 0}    # land use columns (rootzone.LAND_USE_FILES); 4 = rice


def new_land_use(old):
    new = {}
    for e, f in old.items():
        c = int(np.argmax(f))
        assert f[c] == 1.0 and f.sum() == 1.0, (e, f)       # one land use per element
        g = np.zeros_like(f)
        if e % 3 == 0:
            g = f.copy()
        elif e % 3 == 1 and c != 7:         # urban demand needs some urban land
            g[NEXT[c]] = 1.0
        else:
            g[c] = g[NEXT[c]] = 0.5
        new[e] = g
    return new


def _setup(version, expected):
    def setup(m):
        old = rootzone.element_land_use(m)
        new = new_land_use(old)
        expected.update(old=old, new=new)
        if version == "5.0":
            rootzone.convert_to_v50(m)
            rootzone.set_v50_land_use_change(m, CHANGE, new)
        else:
            if version != "4.12":
                rootzone.convert_to_v4x(m, version)
            rootzone.set_land_use_change(m, CHANGE, new)
        if version in FINAL:
            expected["final"] = rootzone.set_final_moisture_file(m)
        if version != "5.0":
            expected["crops"] = rootzone.set_budget_crops(m)
    return setup


@pytest.fixture(scope="module")
def changed(scenarios):
    cache = {}

    def get(version):
        if version not in cache:
            expected = {}
            m, _ = scenarios.run(f"rz_lu_change_{version}", setup=_setup(version, expected), end=END)
            cache[version] = (m, expected)
        return cache[version]
    return get


def _tables(model):
    """The root zone budget tables, v4.12's moisture and pond storage added up."""
    tables = rootzone.budget_tables(model.dir / "Results" / "RootZone.hdf")
    for t in tables:
        for g in GROUPS:
            for total, parts in rootzone.STORAGE_PARTS.items():
                if g + total not in t:
                    t[g + total] = sum(t[g + p] for p in parts)
    return tables


def _region_areas(model, fractions):
    """{subregion: (ag, urban, native and riparian) areas} of element land use
    fractions, lake elements left out."""
    area = rootzone.element_areas(model)
    eids, _, sub = model.elements()
    lakes = rootzone.lake_elements(model)
    out = {k: np.zeros(3) for k in (1, 2)}
    for e, k in zip(eids, sub):
        e = int(e)
        if e in lakes:
            continue
        f = fractions[e]
        out[int(k)] += area[e] * np.array([f[:7].sum(), f[7], f[8:].sum()])
    return out


@pytest.mark.parametrize("version", VERSIONS)
def test_areas_change_at_the_new_record(changed, version):
    m, ex = changed(version)
    tables = _tables(m)
    old, new = _region_areas(m, ex["old"]), _region_areas(m, ex["new"])
    for k in (1, 2):
        for g, group in enumerate(GROUPS):
            a = tables[k - 1][group + "Area (SQ FT)"]
            np.testing.assert_allclose(a[:STEP_OF_CHANGE], old[k][g], rtol=1e-10, atol=1.0, err_msg=f"{k} {group}")
            np.testing.assert_allclose(a[STEP_OF_CHANGE:], new[k][g], rtol=1e-10, atol=1.0, err_msg=f"{k} {group}")
    assert not np.allclose(old[1], new[1])


@pytest.mark.parametrize("version", VERSIONS)
def test_moisture_moves_between_land_uses_without_loss(changed, version):
    m, _ = changed(version)
    for loc, t in enumerate(_tables(m), 1):
        scale = max(t[g + "Beginning Storage (+)"].max() for g in GROUPS)
        gains = np.array([t[g + "Net Gain from Land Expansion (+)"] for g in GROUPS])
        assert np.abs(gains.sum(axis=0)).max() <= 1e-9 * scale, (loc, gains.sum(axis=0))
        others = np.delete(gains, STEP_OF_CHANGE, axis=1)
        assert np.all(others == 0.0), (loc, np.abs(others).max())
        assert np.abs(gains[:, STEP_OF_CHANGE]).max() > 1e-4 * scale, (loc, gains[:, STEP_OF_CHANGE])
        for g in GROUPS:
            begin, end = t[g + "Beginning Storage (+)"], t[g + "Ending Storage (-)"]
            np.testing.assert_allclose(begin[1:], end[:-1], rtol=1e-12, atol=1e-6 * scale,
                                       err_msg=f"location {loc} {g}storage carried over")
            disc = t[g + "Discrepancy (=)"]
            assert np.abs(disc).max() <= 1e-9 * scale, (loc, g, np.abs(disc).max())


def _urban_pervious(model, version):
    """{element (v4.x) or subregion (v5.0): pervious fraction of urban land}."""
    path = model.sim / "RootZone" / ("v50/Urban_MAIN.dat" if version == "5.0" else "Urban/Urban_MAIN.dat")
    n = 7 if version == "5.0" else 10
    rows = [l.split() for l in h._read(path) if not h._is_comment(l) and "/" not in l and len(l.split()) == n]
    return {int(r[0]): float(r[1]) for r in rows}


def _v4_expected_storage(m, ex, version, tables):
    """Subregional ending storage (ag, urban, native+riparian) from the final
    moisture contents of each element and land use."""
    final = rootzone.read_final_moistures(ex["final"])
    titles = [t for t, _ in final]
    assert titles == ["Non-Ponded Agricultural Lands", "Ponded Agricultural Lands", "Urban Lands",
                      "Native and Riparian Vegetation Lands"], titles
    widths = (3, 6, 2, 3)            # element ID and its contents
    eids, _, sub = m.elements()
    for (title, rows), w in zip(final, widths):
        assert len(rows) == len(eids), (title, len(rows))
        assert all(len(r) == w for r in rows), (title, [r for r in rows if len(r) != w][:3])
    content = {}
    for (title, rows) in final:
        for r in rows:
            content.setdefault(int(r[0]), []).extend(r[1:])
    depths = np.array([5.0, 6.0] + [2.0] * 5 + [2.0, 3.0, 3.0])    # TO AL, rice and refuges, urban, NV, RV
    area = rootzone.element_areas(m)
    perv = _urban_pervious(m, version)
    lakes = rootzone.lake_elements(m)
    out = {k: np.zeros(3) for k in (1, 2)}
    for e, k in zip(eids, sub):
        e = int(e)
        if e in lakes:
            continue
        vol = area[e] * ex["new"][e] * np.asarray(content[e]) * depths
        vol[7] *= perv[e]
        out[int(k)] += [vol[:7].sum(), vol[7], vol[8:].sum()]
    return out


def _v50_expected_storage(m, ex, tables):
    final = rootzone.read_final_moistures(ex["final"])
    assert [t for t, _ in final] == ["Agricultural Lands", "Urban Lands", "Native and Riparian Vegetation Lands"]
    (_, ag), (_, urban), (_, nvrv) = final
    perv = _urban_pervious(m, "5.0")
    crops = rootzone._element_rows(m.sim / "RootZone" / "v50" / "CropSubregionArea.dat")
    depths = [c[1] for c in rootzone.V50_CROPS]
    area = rootzone.element_areas(m)
    eids, _, sub = m.elements()
    lakes = rootzone.lake_elements(m)
    native = {k: np.zeros(2) for k in (1, 2)}               # native and riparian areas
    for e, k in zip(eids, sub):
        if int(e) not in lakes:
            native[int(k)] += area[int(e)] * ex["new"][int(e)][8:]
    out = {}
    for k in (1, 2):
        t = tables[k - 1]
        rd = sum(d * a for d, a in zip(depths, crops[k])) / sum(crops[k])        # the average crop's
        (ra,) = [r for r in ag if r[0] == k]
        (ru,) = [r for r in urban if r[0] == k]
        (rn,) = [r for r in nvrv if r[0] == k]
        assert ra[1] == ru[1] == rn[1] == 1                                       # soil type
        out[k] = np.array([ra[2] * rd * t["Ag. Area (SQ FT)"][-1],
                           ru[2] * 2.0 * t["Urban Area (SQ FT)"][-1] * perv[k],
                           3.0 * (rn[2] * native[k][0] + rn[3] * native[k][1])])
    return out


@pytest.mark.parametrize("version", FINAL)
def test_final_moisture_file_is_the_ending_storage(changed, version):
    """(v5.0 prints contents per subregion with three decimals, v4.x per element
    with six.)"""
    m, ex = changed(version)
    tables = _tables(m)
    if version == "5.0":
        expected, rtol = _v50_expected_storage(m, ex, tables), 5e-3
    else:
        expected, rtol = _v4_expected_storage(m, ex, version, tables), 2e-5
    for k in (1, 2):
        for g, group in enumerate(GROUPS):
            end = tables[k - 1][group + "Ending Storage (-)"][-1]
            np.testing.assert_allclose(expected[k][g], end, rtol=rtol, atol=1.0, err_msg=f"subregion {k} {group}")


@pytest.mark.parametrize("version", ("4.12", "4.0", "4.1"))
@pytest.mark.parametrize("budget", ("RootZone", "LWU"))
def test_crop_budgets_add_up_to_ag(changed, version, budget):
    """With every crop given a budget (rootzone.set_budget_crops: the two
    non-ponded crops and the five ponded ones), each flow of the ag land in a
    subregion and in the whole model, in the root zone and the land and water
    use budget, is the sum of the crops' (the crop budgets list each subregion's
    crops in turn, then the whole model's). Rice takes over land at the change,
    so the ponded crop budgets carry flows."""
    m, ex = changed(version)
    rz_np, lwu_np, rz_p, lwu_p = ex["crops"]
    paths = (rz_np, rz_p) if budget == "RootZone" else (lwu_np, lwu_p)
    ag = rootzone.budget_tables(m.dir / "Results" / f"{budget}.hdf")
    crops = [rootzone.budget_tables(p) for p in paths]
    assert [len(c) for c in crops] == [2 * 3, 5 * 3], [len(c) for c in crops]
    checked = set()
    for loc in range(3):
        total = {}
        for tables, n in zip(crops, (2, 5)):
            for t in tables[loc * n:(loc + 1) * n]:
                for c, v in t.items():
                    total[c] = total.get(c, 0.0) + v
        a = ag[loc]
        scale = max(np.abs(v).max() for c, v in a.items() if "Area" not in c)
        for c, v in total.items():
            if c == "Potential CUAW":                # (only in the crop budgets)
                continue
            assert "Ag. " + c in a, (c, [k for k in a if k.startswith("Ag. ")])
            np.testing.assert_allclose(v, a["Ag. " + c], rtol=1e-12, atol=1e-12 * scale,
                                       err_msg=f"location {loc + 1}: {c}")
            checked.add(c)
    rice = crops[1][2 * 5 + 2]["Area (SQ FT)"]          # whole model, RICE_NDC
    assert rice[-1] > rice[0] > 0.0, rice
    assert len(checked) >= (15 if budget == "RootZone" else 9), sorted(checked)
