"""The Budget program writing budget tables to HEC-DSS instead of text.

Budget (Class_Budget.f90 PrintResults_ReadFromHDFFile, DSS branch) writes one
DSS record per location and column, named /IWFM_<budget>/<location>/<unit
kind>/<date>/<interval>/<column>/, with the interval of the print-out (the E
part is rewritten when it is not the simulation time step,
ModifyPathnameEPart), in the output units of the Budget input file.

DSS stores regular time series as 4-byte floats, a block of values in one
record (a decade of monthly values, a year of daily values), so each column's
values over the run can be found in the file as one run of consecutive
floats; except runs of equal values, which DSS 7 stores compressed (the
lake's elevation and storage once it is full, constant daily precipitation),
so columns with repeated values are not looked for. The values must be the
Budget library's values of the HDF budget file (monthly: aggregated by column
type) times the unit factor of the column's kind, to single precision, for
the groundwater budget printed monthly (all locations) and the lake budget
printed daily.
"""
import re

import h5py
import numpy as np
import pytest

import iwfm_harness as h

VR, VLB, VLE, AR, LT = 1, 2, 3, 4, 5
FACTLTOU, FACTAROU, FACTVLOU = 1.0, 0.000022957, 0.000022957

BUDGET_IN = f"""C  Budget tables to HEC-DSS (written by tests/budgets/test_budget_dss.py)
    {FACTLTOU}                           / FACTLTOU
    ft.                           / UNITLTOU
    {FACTAROU}                   / FACTAROU
    acres                         / UNITAROU
    {FACTVLOU}                   / FACTVLOU
    ac.ft.                        / UNITVLOU
    50000                         / CACHE
    09/30/1990_24:00              / BDT
    09/30/1991_24:00              / EDT
     2                            / NBUDGET
    ..\\Results\\GW.hdf             / HDFFILE
    GW.dss                        / OUTFILE
    1mon                          / INTPRNT
    1                             / NLPRNT
    -1                            / LPRNT[1]
    ..\\Results\\LakeBud.hdf        / HDFFILE
    Lake.dss                      / OUTFILE
                                  / INTPRNT
    1                             / NLPRNT
    -1                            / LPRNT[1]
"""


@pytest.fixture(scope="module")
def dss(scenarios):
    """The SampleModel's one-year run (shared), its budgets printed to DSS."""
    if h.executable("Budget") is None:
        pytest.skip("no Budget executable next to the library")
    year, _ = scenarios.run("on_as_given")
    (year.dir / "Budget" / "Budget_DSS.in").write_text(BUDGET_IN, encoding="latin-1")
    proc = year.run_program("Budget", "Budget", "Budget_DSS.in")
    assert proc.returncode == 0, proc.stdout[-2000:]
    return year


def _column_types(path, loc):
    with h5py.File(path, "r") as f:
        a = f["Attributes"].attrs
        key = f"LocationData{loc}%iDataColumnTypes"
        if key not in a:
            key = "LocationData1%iDataColumnTypes"
        return [int(t) for t in a[key]]


def _pathnames(data):
    return set(m.decode() for m in re.findall(rb"/IWFM_[A-Z_&]+/[^/]+/[A-Z]+/[0-9A-Za-z]+/[0-9A-Za-z]+/[A-Z_]+/", data))


def _found(floats, values):
    """Whether values occur in floats as one run of consecutive values (single precision)."""
    from numpy.lib.stride_tricks import sliding_window_view
    w = sliding_window_view(floats, len(values))
    tol = 2e-6 * np.abs(values) + 1e-6 * np.abs(values).max() + 1e-12
    return bool(np.any(np.all(np.abs(w - values) <= tol, axis=1)))


def _check(model, hdf_name, dss_name, interval, e_part, n_values):
    import pywfm
    data = (model.dir / "Budget" / dss_name).read_bytes()
    floats = np.frombuffer(data[:len(data) // 4 * 4], dtype="<f4").astype(float)
    paths = _pathnames(data)
    budget = pywfm.IWFMBudget(str(model.dir / "Results" / hdf_name))
    checked, missing = 0, []
    try:
        names = budget.get_location_names()
        for loc, name in enumerate(names, start=1):
            v = budget.get_values(loc, output_interval=interval) if interval else budget.get_values(loc)
            types = _column_types(model.dir / "Results" / hdf_name, loc)
            loc_paths = [p for p in paths if p.split("/")[2] == name.upper()]
            # one record per column (and per DSS block: daily values are stored by calendar year)
            assert len({p.split("/")[6] for p in loc_paths}) == len(types), (name, sorted(loc_paths))
            assert all(p.split("/")[5] == e_part for p in loc_paths), sorted(loc_paths)
            for j, c in enumerate(v.columns[1:]):
                fact = {LT: FACTLTOU, AR: FACTAROU}.get(types[j], FACTVLOU)
                values = v[c].to_numpy()[:n_values] * fact
                f32 = values.astype(np.float32)
                if not np.any(values) or np.any(f32[1:] == f32[:-1]):
                    continue
                checked += 1
                if not _found(floats, values):
                    missing.append(f"{name} '{c}'")
    finally:
        budget.close_budget_file()
    return checked, missing


def test_monthly_groundwater_budget_in_dss(dss):
    """Every location and column of the groundwater budget, by month (E part
    1Month, rewritten from the daily budget's 1Day): the twelve monthly values."""
    checked, missing = _check(dss, "GW.hdf", "GW.dss", "1MON", "1Month", 12)
    assert checked >= 30, checked
    assert not missing, missing


def test_daily_lake_budget_in_dss(dss):
    """The lake budget at the time step: the daily values of October to December
    1990 (one DSS block)."""
    checked, missing = _check(dss, "LakeBud.hdf", "Lake.dss", None, "1Day", 92)
    assert checked >= 2, checked
    assert not missing, missing
