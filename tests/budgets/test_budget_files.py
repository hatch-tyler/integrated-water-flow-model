"""Budget and zone budget output of the SampleModel: the files, the Budget and
ZBudget libraries (through pywfm) and the Budget and ZBudget programs, checked
against each other and against the water balance each budget states."""
import re

import h5py
import numpy as np
import pytest

import iwfm_harness as h

# column types of budget files (Package_Budget/Budget_Parameters.f90)
VR, VLB, VLE, AR, LT = 1, 2, 3, 4, 5
LWU_PUMP, LWU_DIV, LWU_OTHIN = 9, 10, 11          # summed like VR
LWU_SPECIAL = {6, 7, 8}                             # potential CUAW, supply requirement, shortage

BUDGET_FILES = ["GW.hdf", "LWU.hdf", "LWU_TO.hdf", "LakeBud.hdf", "RootZone.hdf", "SWShed.hdf",
                "StrmBud.hdf", "StrmNodeBud.hdf", "UnsatZoneBud.hdf", "DiverDetail.hdf"]


@pytest.fixture(scope="module")
def year(scenarios):
    """The SampleModel as given, 10/1990-9/1991 (shared with the supply adjustment tests)."""
    model, _ = scenarios.run("on_as_given")
    return model


@pytest.fixture(scope="module")
def pywfm():
    import pywfm
    return pywfm


def _budget(pywfm, model, name):
    path = model.dir / "Results" / name
    if not path.exists():
        pytest.skip(f"{name} not written")
    return pywfm.IWFMBudget(str(path)), path


def _col_width_attrs(path):
    with h5py.File(path, "r") as f:
        if "Attributes" not in f:
            return {}
        return {k: np.asarray(v) for k, v in f["Attributes"].attrs.items() if k.endswith("%iColWidth")}


def test_column_widths_are_set(scenarios):
    """Every column of every budget table has a width (the time column
    and one per data column). A width list one short of the columns left
    the last width uninitialized, a different value on each run, e.g. the
    last column of the ag land and water use budget (LWU_TO.hdf)."""
    model, _ = scenarios.run("budgets", end="10/31/1990_24:00")
    files = sorted((model.dir / "Results").glob("*.hdf"))
    checked, bad = 0, []
    for path in files:
        for name, widths in _col_width_attrs(path).items():
            checked += 1
            if widths.size == 0 or np.any((widths < 1) | (widths > 60)):
                bad.append(f"{path.name} {name}: {widths.tolist()}")
    assert checked, "no budget files with column widths in Results"
    assert not bad, "budget column widths not set: " + "; ".join(bad)


def _balance_groups(headers):
    """[(plus columns, minus columns, result column)]: each '(=)' column is the
    '(+)' columns minus the '(-)' columns since the previous '(=)' column."""
    groups, plus, minus = [], [], []
    for c in headers:
        if c.endswith("(+)"):
            plus.append(c)
        elif c.endswith("(-)"):
            minus.append(c)
        elif c.endswith("(=)"):
            groups.append((plus, minus, c))
            plus, minus = [], []
    return groups


@pytest.mark.parametrize("name", BUDGET_FILES)
def test_budget_balances(year, pywfm, name):
    """In every budget, location and time step, each '(=)' column (discrepancy,
    shortage, net inflow) equals its '(+)' columns minus its '(-)' columns."""
    budget, _ = _budget(pywfm, year, name)
    try:
        bad = []
        for loc in range(1, budget.get_n_locations() + 1):
            v = budget.get_values(loc)
            for plus, minus, result in _balance_groups([c for c in v.columns if c != "Time"]):
                terms = v[plus + minus].to_numpy()
                lhs = v[plus].to_numpy().sum(axis=1) - v[minus].to_numpy().sum(axis=1)
                scale = np.abs(terms).max(axis=1) if terms.size else np.zeros(len(v))
                err = np.abs(lhs - v[result].to_numpy())
                tol = 1e-9 * scale + 1e-6
                if np.any(err > tol):
                    i = int(np.argmax(err - tol))
                    bad.append(f"location {loc} '{result}' step {i + 1}: {v[result].iloc[i]!r} "
                               f"vs (+) - (-) = {lhs[i]!r}")
        assert not bad, "; ".join(bad[:5])
    finally:
        budget.close_budget_file()


@pytest.mark.parametrize("name", BUDGET_FILES)
def test_budget_library_returns_the_file(year, pywfm, name):
    """At the simulation time step, the Budget library returns the values stored
    in the file for each location."""
    budget, path = _budget(pywfm, year, name)
    try:
        names = budget.get_location_names()
        with h5py.File(path, "r") as f:
            for loc, loc_name in enumerate(names, start=1):
                raw = f[loc_name][()]
                got = budget.get_values(loc).drop(columns="Time").to_numpy()
                assert got.shape == raw.shape, f"{loc_name}: {got.shape} vs {raw.shape}"
                np.testing.assert_array_equal(got, raw, err_msg=loc_name)
    finally:
        budget.close_budget_file()


def _column_types(path, loc):
    with h5py.File(path, "r") as f:
        a = f["Attributes"].attrs
        key = f"LocationData{loc}%iDataColumnTypes"
        if key not in a:                       # one set of columns for all locations
            key = "LocationData1%iDataColumnTypes"
        return [int(t) for t in a[key]]


def _aggregate(daily, types, groups):
    """Values over each interval from time-step values, by column type: rates
    summed, beginning storage first, ending storage, areas and lengths last."""
    out = []
    for idx in groups:
        rows = daily[idx]
        rec = []
        for j, t in enumerate(types):
            if t in (VR, LWU_PUMP, LWU_DIV, LWU_OTHIN):
                rec.append(rows[:, j].sum())
            elif t == VLB:
                rec.append(rows[0, j])
            else:                              # VLE, AR, LT
                rec.append(rows[-1, j])
        out.append(rec)
    return np.array(out)


@pytest.mark.parametrize("name", BUDGET_FILES)
def test_monthly_budget_aggregates_daily(year, pywfm, name):
    """Monthly values from the Budget library are the daily values aggregated by
    column type (land and water use supply requirement, shortage and potential
    CUAW use a special accumulation and are not checked here)."""
    budget, path = _budget(pywfm, year, name)
    try:
        bad = []
        for loc in range(1, budget.get_n_locations() + 1):
            daily = budget.get_values(loc)
            monthly = budget.get_values(loc, output_interval="1MON")
            types = _column_types(path, loc)
            periods = daily["Time"].dt.to_period("M").to_numpy()
            groups = [np.nonzero(periods == p)[0] for p in dict.fromkeys(periods)]
            expected = _aggregate(daily.drop(columns="Time").to_numpy(), types, groups)
            got = monthly.drop(columns="Time").to_numpy()
            assert got.shape == expected.shape, f"location {loc}: {got.shape} vs {expected.shape}"
            cols = [j for j, t in enumerate(types) if t not in LWU_SPECIAL]
            err = np.abs(got[:, cols] - expected[:, cols])
            tol = 1e-10 * np.abs(expected[:, cols]) + 1e-6
            if np.any(err > tol):
                i, j = np.unravel_index(int(np.argmax(err - tol)), err.shape)
                bad.append(f"location {loc} column '{monthly.columns[cols[j] + 1]}' month {i + 1}: "
                           f"{got[i, cols[j]]!r} vs {expected[i, cols[j]]!r}")
        assert not bad, "; ".join(bad[:5])
    finally:
        budget.close_budget_file()


def test_zone_budget_matches_groundwater_budget(year, pywfm):
    """The groundwater zone budget with one zone per subregion gives each
    subregion's groundwater budget: the same storage change and flows, from a
    separate accounting of element and node flows."""
    zb = pywfm.IWFMZBudget(str(year.dir / "Results" / "GW_ZBud.hdf"))
    gb = pywfm.IWFMBudget(str(year.dir / "Results" / "GW.hdf"))
    try:
        zb.generate_zone_list_from_file(str(_need(year, "ZBudget", "ZoneDef_SRs.dat")))
        names = gb.get_location_names()
        bad = []
        for izone, zone_name in enumerate(zb.get_zone_names(), start=1):
            loc = next(i for i, n in enumerate(names, start=1) if n.startswith(zone_name))
            g = gb.get_values(loc)
            z = zb.get_values_for_a_zone(izone)
            assert len(z) == len(g)

            def net(*prefixes, inflow=True, outflow=True):
                tot = np.zeros(len(z))
                for c in z.columns:
                    if inflow and any(c.startswith(p + "_Inflow") for p in prefixes):
                        tot += z[c].to_numpy()
                    elif outflow and any(c.startswith(p + "_Outflow") for p in prefixes):
                        tot -= z[c].to_numpy()
                return tot

            pumps = ("Pumping by Element", "Pumping by Well")

            between = np.zeros(len(z))
            for c in z.columns:
                if c.startswith("Inflow from zone"):
                    between += z[c].to_numpy()
                elif c.startswith("Outflow to zone"):
                    between -= z[c].to_numpy()
            pairs = {
                "storage change": (g["Beginning Storage (+)"] - g["Ending Storage (-)"], net("GW Storage")),
                "Gain from Stream (+)": (g["Gain from Stream (+)"], net("Streams")),
                "Tile Drain Outflow (-)": (g["Tile Drain Outflow (-)"], -net("Tile Drains")),
                "Subsidence (+)": (g["Subsidence (+)"], net("Subsidence")),
                "Deep Percolation (+)": (g["Deep Percolation (+)"], net("Deep Percolation")),
                "Gain from Lake (+)": (g["Gain from Lake (+)"], net("Lakes")),
                # the groundwater budget counts small watershed percolation as boundary inflow,
                # and injection (negative pumping) with recoverable losses as recharge
                "Boundary Inflow (+)": (g["Boundary Inflow (+)"],
                                        net("Specified Head BC", "Specified Flow BC", "General Head BC",
                                            "Constrained General Head BC", "Small Watershed Baseflow",
                                            "Small Watershed Percolation")),
                "Recharge (+)": (g["Recharge (+)"],
                                 net("Diversion Recoverable Loss", "Bypass Recoverable Loss")
                                 + net(*pumps, outflow=False)),
                "Pumping (-)": (g["Pumping (-)"], -net(*pumps, inflow=False)),
                "GW Return Flow (-)": (g["GW Return Flow (-)"], -net("GW Return Flow")),
                "Outflow to Root Zone (-)": (g["Outflow to Root Zone (-)"], -net("Root Water Uptake")),
                "Net Subsurface Inflow (+)": (g["Net Subsurface Inflow (+)"], between),
                "Ending Storage (-)": (g["Ending Storage (-)"], z["Absolute Storage"]),
            }
            for label, (gv, zv) in pairs.items():
                gv, zv = np.asarray(gv, dtype=float), np.asarray(zv, dtype=float)
                scale = np.abs(g["Beginning Storage (+)"].to_numpy()) * 1e-12 + np.abs(gv) * 1e-9 + 1e-3
                err = np.abs(gv - zv)
                if np.any(err > scale):
                    i = int(np.argmax(err - scale))
                    bad.append(f"{zone_name} {label} step {i + 1}: budget {gv[i]!r} vs zone budget {zv[i]!r}")
        assert not bad, "; ".join(bad[:6])
    finally:
        zb.close_zbudget_file()
        gb.close_budget_file()


def _need(model, folder, name):
    """The sample's Budget/ or ZBudget/ input file, or skip."""
    path = model.dir / folder / name
    if not path.exists():
        pytest.skip(f"the SampleModel has no {folder}/{name}")
    return path


def _bud_row(text, location, date):
    """The numbers on the row for date in the table for location of a Budget text output."""
    i = text.index(f"FOR {location}")
    m = re.search(r"^\s*" + re.escape(date) + r"(.*)$", text[i:], re.M)
    assert m, f"no {date} row for {location}"
    return np.array([float(v) for v in m.group(1).split()])


def test_budget_program_matches_library(year, pywfm):
    """The Budget program, run on the sample's Budget.in for the run's period,
    prints for each subregion the annual groundwater budget the library gives
    (in the output units of Budget.in, to the printed precision)."""
    inp = _need(year, "Budget", "Budget.in")
    h.set_tagged_value(inp, "BDT", "09/30/1990_24:00")
    h.set_tagged_value(inp, "EDT", "09/30/1991_24:00")
    fact = float(h.get_tagged_value(inp, "FACTVLOU"))
    proc = year.run_program("Budget", "Budget", "Budget.in")
    assert proc.returncode == 0, proc.stdout[-2000:] + proc.stderr[-2000:]
    text = (year.dir / "Budget" / "GW.bud").read_text(encoding="latin-1")
    gb = pywfm.IWFMBudget(str(year.dir / "Results" / "GW.hdf"))
    try:
        for loc, name in enumerate(gb.get_location_names(), start=1):
            daily = gb.get_values(loc)
            types = _column_types(year.dir / "Results" / "GW.hdf", loc)
            expected = _aggregate(daily.drop(columns="Time").to_numpy(), types,
                                  [np.arange(len(daily))])[0] * fact
            row = _bud_row(text, name, "09/30/1991_24:00")
            assert row.shape == expected.shape, f"{name}: {row.shape} vs {expected.shape}"
            np.testing.assert_allclose(row, expected, rtol=1e-6, atol=0.051, err_msg=name)
    finally:
        gb.close_budget_file()


def test_zbudget_program_runs(year):
    """The ZBudget program processes the sample's four zone budgets (groundwater,
    land and water use, root zone, unsaturated zone) for the run's period."""
    inp = _need(year, "ZBudget", "ZBudget.in")
    h.set_tagged_value(inp, "BDT", "09/30/1990_24:00")
    h.set_tagged_value(inp, "EDT", "09/30/1991_24:00")
    proc = year.run_program("ZBudget", "ZBudget", "ZBudget.in")
    assert proc.returncode == 0, proc.stdout[-2000:] + proc.stderr[-2000:]
    outs = re.findall(r"^\s*(\S+\.bud)\s+/\s*OUTFILE", inp.read_text(encoding="latin-1"), re.M)
    assert len(outs) == 4
    for o in outs:
        text = (year.dir / "ZBudget" / o).read_text(encoding="latin-1")
        assert re.search(r"^\s*\d\d/\d\d/\d{4}_24:00\s+-?\d", text, re.M), f"{o} has no data rows"
