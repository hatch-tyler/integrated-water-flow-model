"""Root zone v4.0 and v4.01 inputs the SampleModel leaves out.

The SampleModel's root zone is written as v4.0 or v4.01
(iwfm_harness.rootzone.convert_to_v4x) and one optional input is given at a
time (iwfm_harness.rootzone_inputs). What must hold:

- surface flow sent to the lake, out of the model or into groundwater
  (TYPDST 3, 0, 5) leaves the root zone budgets as they are but for where the
  flow goes: all of it into the lake (lake budget runoff and return flow are
  the root zone's), none of it into the streams, or (groundwater) none leaves
  the soil: it infiltrates and percolates instead;
- an agricultural water supply requirement file (AGWDFL) whose column the crop
  files point every crop to sets each ag element's requirement: the land and
  water use budget's ag supply requirement is the file's rate times the number
  of ag elements;
- the 12-column element rows without KPonded, and KPonded given as K, are
  what KPonded -1 means (ponded crops use K): the same results;
- an irrigation target soil moisture file (TRGSMFL) with target 1.0 (of field
  capacity) and a minimum percolation factor file (DPFL) with factor 0 are the
  defaults (the same results); a lower target changes the irrigation, and a
  minimum percolation factor raises ag percolation;
- ponded crop ET columns listed element by element (in reverse order) are
  each element's: the same results as the one row for all elements.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone
from iwfm_harness import rootzone_inputs as ri

END = "11/30/1990_24:00"
IRRIGATION = ("04/30/1991_24:00", "06/30/1991_24:00")    # BDT and EDT of runs with irrigation (from May on)
VERSIONS = ("4.0", "4.01")
LAND_USES = ("Ag.", "Urban", "Native&Riparian Veg.")
ROUNDOFF = 1e-12


def _setup(version, edit=None, bdt=None):
    def f(m):
        rootzone.convert_to_v4x(m, version)
        if bdt is not None:
            m.set_main("BDT", bdt)
        if edit is not None:
            edit(m)
    return f


def _run(scenarios, name, version, edit=None, end=END, bdt=None):
    return scenarios.run(f"rz40in_{name}_{version}", setup=_setup(version, edit, bdt), end=end)[0]


def _run_irrigated(scenarios, name, version, edit=None):
    return _run(scenarios, name, version, edit, end=IRRIGATION[1], bdt=IRRIGATION[0])


def _tables(model, name):
    return rootzone.budget_tables(model.dir / "Results" / name)


def _model_table(model, name):
    """The last location of a budget (the entire model for the root zone and land
    and water use budgets)."""
    return _tables(model, name)[-1]


def _scale(table):
    return max(np.abs(v).max() for v in table.values())


def _close(a, b, scale, what, rtol=ROUNDOFF):
    err = np.abs(np.asarray(a, float) - np.asarray(b, float)).max()
    assert err <= rtol * max(scale, 1.0), f"{what}: differs by {err:.3e} (scale {scale:.3e})"


def _assert_balanced(model):
    for t in _tables(model, "RootZone.hdf"):
        for c in [c for c in t if c.endswith("Discrepancy (=)")]:
            storage = np.abs(t[c.replace("Discrepancy (=)", "Beginning Storage (+)")]).max()
            assert np.abs(t[c]).max() <= 1e-9 * max(storage, 1.0), (c, np.abs(t[c]).max())


def _assert_same(a, b):
    diffs = h.output_differences(a.dir / "Results", b.dir / "Results")
    assert not diffs, "outputs differ:\n" + "\n".join(diffs[:20])


@pytest.fixture(scope="module", params=VERSIONS)
def version(request):
    return request.param


@pytest.fixture(scope="module")
def base(scenarios, version):
    return _run(scenarios, "base", version)


# ----------------------------------------------------------------------
# surface flow destinations
# ----------------------------------------------------------------------
def _all_elements_to(dest):
    return lambda m: ri.set_v40_fields(m, {e: {"TYPDST": dest[0], "DST": dest[1]} for e in ri.element_ids(m)})


def _sum(t, *cols):
    return sum(t[c] for c in cols)


def test_surface_flow_into_the_lake(scenarios, version):
    """Every element drains into lake 1: the lake budget's runoff and return flow
    are the root zone's (all land uses, entire model), the streams get none."""
    m = _run(scenarios, "lake", version, _all_elements_to((3, 1)))
    rz = _model_table(m, "RootZone.hdf")
    lake = _model_table(m, "LakeBud.hdf")
    runoff = _sum(rz, "Ag. Runoff", "Urban Runoff", "Native&Riparian Veg. Runoff")
    returns = _sum(rz, "Ag. Net Return Flow", "Urban Net Return Flow")
    assert runoff.min() > 0 and returns.min() > 0
    _close(lake["Runoff (+)"], runoff, runoff.max(), "lake runoff", 1e-10)
    _close(lake["Return Flow (+)"], returns, returns.max(), "lake return flow", 1e-10)
    for t in _tables(m, "StrmBud.hdf"):
        assert not t["Runoff (+)"].any() and not t["Return Flow (+)"].any()
    _assert_balanced(m)


def test_surface_flow_out_of_the_model(scenarios, version, base):
    """Every element drains out of the model: the root zone runs as before (same
    root zone budget), and neither streams nor lake receive its surface flow."""
    m = _run(scenarios, "outside", version, _all_elements_to((0, 0)))
    a, b = _model_table(base, "RootZone.hdf"), _model_table(m, "RootZone.hdf")
    assert b["Urban Runoff"].min() > 0
    for c in ("Ag. Runoff", "Urban Runoff", "Urban Net Return Flow", "Native&Riparian Veg. Runoff"):
        _close(b[c], a[c], _scale(a), c, 1e-9)
    for t in _tables(m, "StrmBud.hdf"):
        assert not t["Runoff (+)"].any() and not t["Return Flow (+)"].any()
    lake = _model_table(m, "LakeBud.hdf")
    assert not lake["Runoff (+)"].any() and not lake["Return Flow (+)"].any()


def test_surface_flow_into_groundwater(scenarios, version):
    """Every element's surface flow goes into groundwater: no land use has runoff
    or return flow, all precipitation and applied water infiltrate, and the
    streams and lake get no surface flow."""
    m = _run(scenarios, "gw", version, _all_elements_to((5, 0)))
    for t in _tables(m, "RootZone.hdf"):
        for lu in LAND_USES:
            assert not t[f"{lu} Runoff"].any(), lu
            applied = sum(t.get(f"{lu} {c}", 0.0) for c in ("Prime Applied Water", "Reused Water"))
            _close(t[f"{lu} Infiltration (+)"], t[f"{lu} Precipitation"] + applied,
                   t[f"{lu} Precipitation"].max(), f"{lu} infiltration", 1e-10)
        for lu in ("Ag.", "Urban"):
            assert not t[f"{lu} Net Return Flow"].any(), lu
    for t in _tables(m, "StrmBud.hdf"):
        assert not t["Runoff (+)"].any() and not t["Return Flow (+)"].any()
    _assert_balanced(m)


# ----------------------------------------------------------------------
# agricultural water supply requirement file
# ----------------------------------------------------------------------
DEMAND = 1000.0      # cu ft per month, every month


def _set_ag_demand(m):
    ri.write_monthly_file(m.sim / "RootZone" / "AgDemand.dat", [DEMAND], "NDMAG", "FACTDMAG")
    ri.set_entry(m.sim / "RootZone" / "RootZone_MAIN.dat", "AGWDFL", "RootZone\\AgDemand.dat")
    ri.set_nonponded_table(m, "DEMAND", [1, 1])
    ri.set_ponded_table(m, "DEMAND", [1] * 5)


def _ag_elements(m):
    """{subregion: number of elements with ag land use}, lake elements left out."""
    lu = rootzone.element_land_use(m)
    lakes = rootzone.lake_elements(m)
    eids, _, sub = m.elements()
    out = {1: 0, 2: 0}
    for e, k in zip(eids, sub):
        if int(e) not in lakes and lu[int(e)][:7].sum() > 0:
            out[int(k)] += 1
    return out


def test_specified_ag_supply_requirement(scenarios, version):
    """With every crop pointed to the file's column, each ag element requires the
    file's rate: per day, the monthly value over the days of the month."""
    m = _run(scenarios, "agdemand", version, _set_ag_demand)
    n = _ag_elements(m)
    dates = scenarios.run(f"rz40in_agdemand_{version}")[1]["dates"]
    per_day = np.array([DEMAND / h.days_in_month(str(d)) for d in dates])
    tables = _tables(m, "LWU.hdf")
    for k in (1, 2):
        _close(tables[k - 1]["Ag. Supply Requirement (+)"], n[k] * per_day, n[k] * DEMAND, f"subregion {k}", 1e-10)
    _close(tables[-1]["Ag. Supply Requirement (+)"], (n[1] + n[2]) * per_day, DEMAND, "model", 1e-10)
    _assert_balanced(m)


# ----------------------------------------------------------------------
# KPonded
# ----------------------------------------------------------------------
@pytest.mark.parametrize("form", ["no_column", "given_as_k"])
def test_ponded_conductivity_defaults_to_k(scenarios, version, base, form):
    """Rows without KPonded, or KPonded equal to each element's K, give the
    results of KPonded -1."""
    edit = ri.drop_v40_kponded if form == "no_column" else         lambda m: ri.set_v40_fields(m, ri.v40_fields(m, "K"), "KPONDED")
    m = _run(scenarios, f"kponded_{form}", version, edit)
    _assert_same(base, m)


# ----------------------------------------------------------------------
# irrigation target soil moisture and minimum percolation
# ----------------------------------------------------------------------
def _target(value):
    def edit(m):
        ri.write_constant_file(m.sim / "RootZone" / "NonPondedAg" / "Target.dat", [value], "NCOLTSM", None)
        ri.set_nonponded_file_table(m, "TRGSMFL", "RootZone\\NonPondedAg\\Target.dat", [1, 1])
    return edit


def _min_perc(value):
    def edit(m):
        ri.write_constant_file(m.sim / "RootZone" / "NonPondedAg" / "MinPerc.dat", [value], "NCOLDPF", None)
        ri.set_nonponded_file_table(m, "DPFL", "RootZone\\NonPondedAg\\MinPerc.dat", [1, 1])
    return edit


@pytest.mark.parametrize("name,edit", [("target_fc", _target(1.0)), ("min_perc_0", _min_perc(0.0))])
def test_default_target_and_minimum_percolation(scenarios, version, base, name, edit):
    """Target soil moisture 1.0 of field capacity and minimum percolation factor 0
    are the defaults: identical results."""
    m = _run(scenarios, name, version, edit)
    _assert_same(base, m)


@pytest.fixture(scope="module")
def base_irrigated(scenarios, version):
    return _run_irrigated(scenarios, "base_irr", version)


def test_lower_target_changes_irrigation(scenarios, version, base_irrigated):
    """Irrigating the non-ponded crops to 0.9 of field capacity changes their
    irrigation (smaller, more frequent applications): the ag supply requirement
    is not that of irrigating to field capacity, and the budgets close."""
    m = _run_irrigated(scenarios, "target_09", version, _target(0.9))
    a = _model_table(base_irrigated, "LWU.hdf")["Ag. Supply Requirement (+)"]
    b = _model_table(m, "LWU.hdf")["Ag. Supply Requirement (+)"]
    assert a.max() > 0 and b.max() > 0
    assert np.abs(a - b).max() > 1e-3 * a.max()
    _assert_balanced(m)


def test_minimum_percolation_raises_ag_percolation(scenarios, version, base_irrigated):
    """Half of the infiltrated applied water must percolate: ag percolation is
    at least what it was at every step, and more at steps with applied water."""
    base = base_irrigated
    m = _run_irrigated(scenarios, "min_perc_05", version, _min_perc(0.5))
    a, b = _model_table(base, "RootZone.hdf"), _model_table(m, "RootZone.hdf")
    applied = a["Ag. Prime Applied Water"] > 0
    assert applied.any()
    assert np.all(b["Ag. Percolation (-)"] >= a["Ag. Percolation (-)"] * (1 - 1e-12))
    assert np.any(b["Ag. Percolation (-)"][applied] > a["Ag. Percolation (-)"][applied])
    _assert_balanced(m)


# ----------------------------------------------------------------------
# column pointers listed by element
# ----------------------------------------------------------------------
def _ponded_et_by_element(m):
    """The ponded crops' ET columns listed element by element, last element
    first: column 3 (the SampleModel's) where there are ponded crops, column 1
    elsewhere."""
    lu = rootzone.element_land_use(m)
    rows = [(e, [3 if lu[e][2:7].sum() > 0 else 1] * 5) for e in sorted(lu, reverse=True)]
    ri.set_ponded_table(m, "ET", None, element_rows=rows)


def test_ponded_et_columns_listed_by_element(scenarios, version, base):
    """Ponded crop ET columns given element by element, in any order, are each
    element's: listed in reverse order with column 3 for every element that has
    ponded crops, the run is the run of one row with column 3 for all. (v4.0
    took the element of each row from the curve number table read before, so
    the columns went to the elements in the curve number table's order.)"""
    m = _run(scenarios, "ponded_et_by_element", version, _ponded_et_by_element)
    _assert_same(base, m)
