"""Budget binary files printed to HEC-DSS, the Budget and Z-Budget library
calls that must be refused, and periods shorter than the output interval, on
the budgets of a three-month run (Class_Budget.f90, Class_ZBudget.f90,
IWFM_Budget_Exports_C.f90, IWFM_ZBudget_Exports_C.f90).

- The Budget program prints a budget binary file (iwfm_harness.budget_bin)
  to DSS as it prints the HDF5 file (PrintResults_ReadFromBinFile, DSS
  branch): one record per location and column with the print interval's E
  part, the values those of the HDF5 budget in the output units; the land
  and water use budget (area columns) daily, from both files. The diversion
  detail budget keeps its locations' data separately (one location data per
  diversion), and its binary file gives the same table as its HDF5 file.
- A budget table of a non-time-tracked budget whose print-out begins after
  it ends stops the Budget program with a message (AdjustOutputTimes).
- The library refuses a location that is not in the budget file (number of
  columns, column headers, values, values of a column, title lines): before,
  it indexed its location arrays with it. Title lines take an alternative
  location name. Values over an output interval longer than the file's
  period are none (nothing to accumulate), from the HDF5 and the binary file.
  A file that is not a budget is refused by IW_Budget_OpenFile.
- The Z-Budget library refuses a budget HDF5 file and a non-HDF5 file; it
  can open a file again while one is open, and has no zones before a zone
  list is given.
"""
import ctypes
import json
import os
import shutil
import subprocess
import sys

import numpy as np
import pytest

sys.path[:0] = [os.path.dirname(os.path.dirname(os.path.abspath(__file__)))]   # tests/, when run as the child
import iwfm_harness as h  # noqa: E402
from iwfm_harness.budget_bin import hdf_to_bin  # noqa: E402

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from test_budget_dss import _check  # noqa: E402
from test_budget_program import _budget, _entry, _main  # noqa: E402

NAMES = ("GW", "LWU", "DiverDetail")


@pytest.fixture(scope="module")
def run(scenarios):
    """A three-month run with its budgets also written as binary files."""
    if h.executable("Budget") is None:
        pytest.skip("no Budget executable next to the library")
    m, _ = scenarios.run("budget_bin_3mon", end="12/31/1990_24:00")
    for name in NAMES:
        hdf_to_bin(m.dir / "Results" / f"{name}.hdf", m.dir / "Results" / f"{name}.bin")
    return m


@pytest.fixture(scope="module")
def printed(run):
    m = run
    entries = [_entry("..\\Results\\GW.bin", "GW_bin.dss", "1MON", [-1]),
               _entry("..\\Results\\LWU.bin", "LWU_bin.dss", "", [-1]),
               _entry("..\\Results\\LWU.hdf", "LWU_hdf.dss", "", [-1]),
               _entry("..\\Results\\DiverDetail.bin", "DiverDetail_bin.bud", "1MON", [-1]),
               _entry("..\\Results\\DiverDetail.hdf", "DiverDetail_hdf.bud", "1MON", [-1])]
    proc, log = _budget(m, _main(entries), name="BinToDSS.in")
    assert proc.returncode == 0 and "Program completed successfully" in log, log[-2000:]
    return m


def test_binary_budget_in_dss_by_month(printed):
    """Every location and column of the groundwater budget from its binary file,
    by month (E part 1Month): the three monthly values of the HDF5 budget."""
    checked, missing = _check(printed, "GW.hdf", "GW_bin.dss", "1MON", "1Month", 3)
    assert checked >= 30, checked
    assert not missing, missing


@pytest.mark.parametrize("dss", ["LWU_bin.dss", "LWU_hdf.dss"])
def test_land_and_water_use_budget_in_dss_by_day(printed, dss):
    """The land and water use budget (its areas in area units) at the time step,
    from the binary and the HDF5 file: the 92 daily values of the HDF5 budget."""
    checked, missing = _check(printed, "LWU.hdf", dss, None, "1Day", 92)
    assert checked >= 5, checked
    assert not missing, missing


def test_diversion_detail_from_binary_file(printed):
    """The diversion detail budget (location data kept per diversion) from its
    binary file is the table from its HDF5 file."""
    bud = printed.dir / "Budget"
    text = (bud / "DiverDetail_hdf.bud").read_text(encoding="latin-1")
    assert text == (bud / "DiverDetail_bin.bud").read_text(encoding="latin-1")
    assert text.count("12/31/1990_24:00") >= 5


def test_untracked_budget_printed_backwards_is_refused(run):
    """BDT after EDT (as numbers) for a budget without time tracking stops the
    Budget program with a message naming the budget."""
    import h5py
    m = run
    res = m.dir / "Results"
    shutil.copy(res / "GW.hdf", res / "GWnt_back.hdf")
    with h5py.File(res / "GWnt_back.hdf", "r+") as f:
        f["Attributes"].attrs["TimeStep%TrackTime"] = 0
        f["Attributes"].attrs["TimeStep%BeginTime"] = 1.0
    text = _main([_entry("..\\Results\\GWnt_back.hdf", "GWnt_back.bud", "", [1])], bdt="10.0", edt="3.0")
    proc, log = _budget(m, text, name="Backwards.in")
    msg = " ".join(log.split())
    assert "Starting time for budget table print-out" in msg and "cannot be less than the ending time" in msg, \
        log[-2000:]


# ----------------------------------------------------------------------
# library calls (child process: the libraries keep one open file each)
# ----------------------------------------------------------------------
def _msg(lib):
    buf = ctypes.create_string_buffer(1000)
    lib.IW_GetLastMessage(ctypes.byref(ctypes.c_int(1000)), buf, ctypes.byref(ctypes.c_int(0)))
    return " ".join(buf.value.decode("latin-1").split())


def _s(text):
    return ctypes.create_string_buffer(text.encode(), len(text))


def _child_budget(library, folder):
    from ctypes import byref, c_double, c_int
    lib = ctypes.CDLL(library)
    os.chdir(folder)
    out = {}

    def rec(key, stat):
        out[key] = [stat.value, _msg(lib) if stat.value else ""]
        return stat.value

    def open_file(name):
        st = c_int(-9)
        lib.IW_Budget_OpenFile(_s(name), byref(c_int(len(name))), byref(st))
        return st

    begin, end, ld = _s("10/01/1990_24:00"), _s("12/31/1990_24:00"), c_int(16)
    for name in ("GW.hdf", "GW.bin"):
        assert open_file(name).value == 0, _msg(lib)
        # an interval longer than the period: nothing to accumulate
        vals, nt, st = (c_double * (2 * 10))(), c_int(-9), c_int(-9)
        lib.IW_Budget_GetValues(byref(c_int(1)), byref(c_int(1)), (c_int * 1)(2), begin, end, byref(ld),
                                _s("1YEAR"), byref(c_int(5)), byref(c_double(1.0)), byref(c_double(1.0)),
                                byref(c_double(1.0)), byref(c_int(10)), vals, byref(nt), byref(st))
        rec(f"{name}|year", st)
        out[f"{name}|year|n"] = nt.value
        if name.endswith(".hdf"):
            d, v, nt, st = (c_double * 10)(), (c_double * 10)(), c_int(-9), c_int(-9)
            lib.IW_Budget_GetValues_ForAColumn(byref(c_int(1)), byref(c_int(1)), _s("1YEAR"), byref(c_int(5)), begin,
                                               end, byref(ld), byref(c_double(1.0)), byref(c_double(1.0)),
                                               byref(c_double(1.0)), byref(c_int(10)), byref(nt), d, v, byref(st))
            rec(f"{name}|year_column", st)
            out[f"{name}|year_column|n"] = nt.value
            # title lines with another location name
            nl, tl = c_int(0), c_int(0)
            lib.IW_Budget_GetNTitleLines(byref(nl), byref(st))
            lib.IW_Budget_GetTitleLength(byref(tl), byref(st))
            n = nl.value
            titles, st = ctypes.create_string_buffer(n * tl.value), c_int(-9)
            alt = "SOMEWHERE ELSE"
            for key, loc in (("titles_alt", 1), ("titles_bad", 99)):
                lib.IW_Budget_GetTitleLines(byref(c_int(n)), byref(c_int(loc)), byref(c_double(1.0)), _s("FT"),
                                            _s("AC"), _s("AF"), byref(c_int(2)), _s(alt), byref(c_int(len(alt))),
                                            titles, byref(c_int(n * tl.value)), (c_int * n)(), byref(st))
                rec(key, st)
                out[key + "|text"] = titles.value.decode("latin-1")
        # a location that is not in the file
        nc, st = c_int(-9), c_int(-9)
        lib.IW_Budget_GetNColumns(byref(c_int(99)), byref(nc), byref(st))
        rec(f"{name}|ncols_bad", st)
        assert open_file(name).value == 0, _msg(lib)
        hdr, st = ctypes.create_string_buffer(5000), c_int(-9)
        lib.IW_Budget_GetColumnHeaders(byref(c_int(99)), hdr, byref(c_int(5000)), byref(c_int(30)), _s("FT"), _s("AC"),
                                       _s("AF"), byref(c_int(2)), (c_int * 30)(), byref(st))
        rec(f"{name}|headers_bad", st)
        assert open_file(name).value == 0, _msg(lib)
        vals, nt, st = (c_double * (2 * 100))(), c_int(-9), c_int(-9)
        lib.IW_Budget_GetValues(byref(c_int(99)), byref(c_int(1)), (c_int * 1)(2), begin, end, byref(ld),
                                _s("1DAY"), byref(c_int(4)), byref(c_double(1.0)), byref(c_double(1.0)),
                                byref(c_double(1.0)), byref(c_int(100)), vals, byref(nt), byref(st))
        rec(f"{name}|values_bad", st)
        if name.endswith(".hdf"):
            assert open_file(name).value == 0, _msg(lib)
            d, v, nt, st = (c_double * 100)(), (c_double * 100)(), c_int(-9), c_int(-9)
            lib.IW_Budget_GetValues_ForAColumn(byref(c_int(99)), byref(c_int(1)), _s("1DAY"), byref(c_int(4)), begin,
                                               end, byref(ld), byref(c_double(1.0)), byref(c_double(1.0)),
                                               byref(c_double(1.0)), byref(c_int(100)), byref(nt), d, v, byref(st))
            rec(f"{name}|column_bad", st)
        st = c_int(-9)
        lib.IW_Budget_CloseFile(byref(st))
    # diversion detail: the second diversion's values from both files
    for name in ("DiverDetail.hdf", "DiverDetail.bin"):
        assert open_file(name).value == 0, _msg(lib)
        vals, nt, st = (c_double * (8 * 100))(), c_int(-9), c_int(-9)
        lib.IW_Budget_GetValues(byref(c_int(2)), byref(c_int(7)), (c_int * 7)(*range(1, 8)), begin, end, byref(ld),
                                _s("1DAY"), byref(c_int(4)), byref(c_double(1.0)), byref(c_double(1.0)),
                                byref(c_double(1.0)), byref(c_int(100)), vals, byref(nt), byref(st))
        rec(f"{name}|values", st)
        out[f"{name}|values|data"] = np.array(vals[:]).reshape(100, 8)[:nt.value].tolist()
        lib.IW_Budget_CloseFile(byref(st))
    # files that are not budgets
    for key, name in (("open_zbudget", "GW_ZBud.hdf"), ("open_missing", "NoSuchBudget.hdf")):
        rec(key, open_file(name))
    return out


def _child_zbudget(library, folder, zones_json):
    from ctypes import byref, c_double, c_int
    lib = ctypes.CDLL(library)
    os.chdir(folder)
    out = {}
    elems, subregions = json.loads(zones_json)

    def open_file(key, name):
        st = c_int(-9)
        lib.IW_ZBudget_OpenFile(_s(name), byref(c_int(len(name))), byref(st))
        out[key] = [st.value, _msg(lib) if st.value else ""]
        return st.value

    def zone_list():
        """Zones = subregions."""
        hz, vt, st = c_int(0), c_int(0), c_int(-9)
        lib.IW_GetZoneExtentIDs(byref(hz), byref(vt), byref(st))
        n = len(elems)
        arr = lambda v: (c_int * len(v))(*v)                         # noqa: E731
        names = "SR1SR2"
        lib.IW_ZBudget_GenerateZoneList(byref(hz), byref(c_int(n)), arr(elems), arr([1] * n), arr(subregions),
                                        byref(c_int(2)), arr([1, 2]), byref(c_int(len(names))), _s(names),
                                        arr([1, 4]), byref(st))
        assert st.value == 0, _msg(lib)

    def headers(key, zone, columns, n_max=60):
        hdr, n, st = ctypes.create_string_buffer(20000), c_int(0), c_int(-9)
        locs, div = (c_int * n_max)(), (c_int * n_max)()
        if zone is None:
            lib.IW_ZBudget_GetColumnHeaders_General(byref(c_int(n_max)), _s("AC"), _s("AF"), byref(c_int(2)),
                                                    byref(c_int(20000)), hdr, byref(n), locs, byref(st))
        else:
            lib.IW_ZBudget_GetColumnHeaders_ForAZone(byref(c_int(zone)), byref(c_int(len(columns))),
                                                     (c_int * len(columns))(*columns), byref(c_int(n_max)),
                                                     _s("AC"), _s("AF"), byref(c_int(2)), byref(c_int(20000)), hdr,
                                                     byref(n), locs, div, byref(st))
        text = hdr.value.decode("latin-1")
        k = n.value if st.value == 0 else 0
        cut = [locs[i] - 1 for i in range(k)] + [len(text)]
        out[key] = [st.value, _msg(lib) if st.value else "", [text[cut[i]:cut[i + 1]].strip() for i in range(k)]]

    open_file("open", "GW_ZBud.hdf")
    n, st = c_int(-9), c_int(-9)
    lib.IW_ZBudget_GetNZones(byref(n), byref(st))
    out["nzones"] = [st.value, n.value]
    open_file("open_again", "GW_ZBud.hdf")
    # column headers of zone 1 with only the inflows from, or only the outflows to, adjacent zones
    zone_list()
    headers("general", None, None)
    names = out["general"][2]
    inflow, outflow = names.index("Inflow from adjacent zones (+)") + 1, names.index("Outflow to adjacent zones (-)") + 1
    headers("inflow_only", 1, [1, inflow])
    headers("outflow_only", 1, [1, outflow])
    headers("both", 1, [1, inflow, outflow])
    # values of zone 1 (Time and the first data column) by interval; zones that can't be read
    for key, zone, interval in (("values_day", 1, "1DAY"), ("values_blank", 1, ""), ("values_hour", 1, "1HOUR"),
                                ("values_year", 1, "1YEAR"), ("values_undefined", -99, "1DAY"),
                                ("values_zone7", 7, "1DAY")):
        vals, nt, st = (c_double * (2 * 100))(), c_int(-9), c_int(-9)
        lib.IW_ZBudget_GetValues_ForAZone(byref(c_int(zone)), byref(c_int(2)), (c_int * 2)(1, 2),
                                          _s("10/01/1990_24:00"), _s("12/31/1990_24:00"), byref(c_int(16)),
                                          _s(interval or " "), byref(c_int(len(interval))), byref(c_double(1.0)),
                                          byref(c_double(1.0)), byref(c_int(100)), vals, byref(nt), byref(st))
        k = nt.value if st.value == 0 else 0
        out[key] = [st.value, _msg(lib) if st.value else "", np.array(vals[:2 * k]).reshape(k, 2)[:, 1].tolist()]
    # refused: a column or a zone that isn't there, more columns than the arrays hold
    for key, zone, cols, n_max in (("column_bad", 1, [1, 999], 60), ("zone_bad", 7, [1], 60),
                                   ("general_small", None, None, 2)):
        if open_file("reopen|" + key, "GW_ZBud.hdf") == 0:
            zone_list()
            headers(key, zone, cols, n_max)
    # zone definition files: zone names but no element given a zone, and a file that isn't there
    open_file("reopen|zonefiles", "GW_ZBud.hdf")
    with open("ZoneDef_names_only.dat", "w") as f:
        f.write("     1                 / ZEXTENT\n     1      Region1\n     2      Region2\n")
    for key, name in (("zonefile_no_elements", "ZoneDef_names_only.dat"), ("zonefile_missing", "NoSuchZoneDef.dat")):
        st = c_int(-9)
        lib.IW_ZBudget_GenerateZoneList_FromFile(_s(name), byref(c_int(len(name))), byref(st))
        out[key] = [st.value, _msg(lib) if st.value else ""]
    open_file("open_budget", "GW.hdf")
    open_file("open_not_hdf", "GW.bin")
    lib.IW_ZBudget_CloseFile(byref(st))
    return out


def _run_child(func, folder, *args):
    proc = subprocess.run([sys.executable, __file__, func, str(h.library_path()), str(folder), *args],
                          capture_output=True, text=True, timeout=600, env=h._library_env())
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return json.loads(proc.stdout.strip().splitlines()[-1])


@pytest.fixture(scope="module")
def lib_calls(run):
    return _run_child("_child_budget", run.dir / "Results")


@pytest.mark.parametrize("name", ["GW.hdf", "GW.bin"])
def test_interval_longer_than_the_period_gives_no_values(lib_calls, name):
    r = lib_calls
    assert r[f"{name}|year"][0] == 0 and r[f"{name}|year|n"] == 0, r[f"{name}|year"]
    if name.endswith(".hdf"):
        assert r[f"{name}|year_column"][0] == 0 and r[f"{name}|year_column|n"] == 0


@pytest.mark.parametrize("name,call", [(n, c) for n in ("GW.hdf", "GW.bin")
                                       for c in ("ncols_bad", "headers_bad", "values_bad", "column_bad")
                                       if not (n.endswith(".bin") and c == "column_bad")])   # HDF5 only
def test_location_not_in_the_file_is_refused(lib_calls, name, call):
    key = f"{name}|{call}"
    stat, msg = lib_calls[key]
    assert stat == -1 and "Location 99 is not in the budget file (locations 1 to 3)!" in msg, (key, msg)


def test_title_lines(lib_calls):
    """Title lines with an alternative location name carry that name; for a
    location that is not in the file they are refused."""
    r = lib_calls
    assert r["titles_alt"][0] == 0 and "SOMEWHERE ELSE" in r["titles_alt|text"], r["titles_alt|text"]
    assert r["titles_bad"][0] == -1 and "Location 99 is not in the budget file" in r["titles_bad"][1]


def test_diversion_detail_binary_values_are_the_hdf_values(lib_calls):
    r = lib_calls
    assert r["DiverDetail.hdf|values"][0] == 0 and r["DiverDetail.bin|values"][0] == 0
    a, b = np.array(r["DiverDetail.hdf|values|data"]), np.array(r["DiverDetail.bin|values|data"])
    assert a.shape == (92, 8)
    np.testing.assert_array_equal(a, b)


@pytest.mark.parametrize("key", ["open_zbudget", "open_missing"])
def test_file_that_is_not_a_budget_is_refused(lib_calls, key):
    assert lib_calls[key][0] == -1 and lib_calls[key][1], lib_calls[key]


@pytest.fixture(scope="module")
def zlib_calls(run):
    elems, _, subregions = run.elements()
    return _run_child("_child_zbudget", run.dir / "Results", json.dumps([[int(e) for e in elems],
                                                                        [int(s) for s in subregions]]))


def test_zbudget_file_opened_twice_without_zones(zlib_calls):
    """A Z-Budget file opened, and opened again while open; no zones until a
    zone list is given."""
    r = zlib_calls
    assert r["open"][0] == 0 and r["open_again"][0] == 0, r
    assert r["nzones"] == [0, 0]


def test_zbudget_headers_of_inflows_or_outflows_alone(zlib_calls):
    """Zone 1's column headers with only the inflows from adjacent zones (or only
    the outflows to them) list each adjacent zone's inflow (or outflow) alone;
    with both, the pairs."""
    r = zlib_calls
    for key in ("general", "inflow_only", "outflow_only", "both"):
        assert r[key][0] == 0, (key, r[key][1])
    assert r["inflow_only"][2] == ["Time", "Inflow from zone 2 (+)"], r["inflow_only"]
    assert r["outflow_only"][2] == ["Time", "Outflow to zone 2 (-)"], r["outflow_only"]
    assert r["both"][2] == ["Time", "Inflow from zone 2 (+)", "Outflow to zone 2 (-)"], r["both"]


def test_zbudget_values_by_interval(zlib_calls):
    """Zone 1's values: a blank interval and an interval shorter than the time
    step (1HOUR, with a warning) are the daily values; an interval longer than
    the period gives one value, the whole period (and a warning). The undefined zone -99 and a zone
    that isn't in the list are refused."""
    r = zlib_calls
    for key in ("values_day", "values_blank", "values_hour", "values_year"):
        assert r[key][0] == 0, (key, r[key][1])
    assert len(r["values_day"][2]) == 92 and any(r["values_day"][2])
    assert r["values_blank"][2] == r["values_day"][2]
    assert r["values_hour"][2] == r["values_day"][2]
    # a year is longer than the period: one value, the period's total (with a warning)
    assert len(r["values_year"][2]) == 1
    np.testing.assert_allclose(r["values_year"][2][0], sum(r["values_day"][2]), rtol=1e-9)
    assert r["values_undefined"][0] == -1 and "zone -99 (undefined zone)" in r["values_undefined"][1]
    assert r["values_zone7"][0] == -1 and "Zone number 7 cannot be located" in r["values_zone7"][1]


@pytest.mark.parametrize("key,phrase", [("zonefile_no_elements", "ZoneDef_names_only.dat"),
                                        ("zonefile_missing", "NoSuchZoneDef.dat")])
def test_zone_definition_file_refused(zlib_calls, key, phrase):
    """A zone definition file that gives no element a zone, and one that isn't
    there, are refused (IW_ZBudget_GenerateZoneList_FromFile)."""
    stat, msg = zlib_calls[key]
    assert stat == -1 and phrase in msg, (key, msg)


@pytest.mark.parametrize("key,phrase", [("column_bad", "Column 999 is not a Z-Budget column"),
                                        ("zone_bad", "Zone 7 is not in the zone list!"),
                                        ("general_small", "Z-Budget column headers do not fit in the arrays provided!")])
def test_zbudget_headers_refused(zlib_calls, key, phrase):
    """Column headers for a column or a zone that isn't there, or into arrays too
    small for them, are refused (before, the library indexed past its arrays)."""
    stat, msg, _ = zlib_calls[key]
    assert stat == -1 and phrase in msg, (key, msg)


@pytest.mark.parametrize("key,phrase", [("open_budget", "is not a Z-Budget file type!"),
                                        ("open_not_hdf", "must be an HDF5 file for Z-Budget processing!")])
def test_zbudget_library_refuses_other_files(zlib_calls, key, phrase):
    stat, msg = zlib_calls[key]
    assert stat == -1 and phrase in msg, (key, msg)


if __name__ == "__main__":
    print(json.dumps(globals()[sys.argv[1]](*sys.argv[2:])))
