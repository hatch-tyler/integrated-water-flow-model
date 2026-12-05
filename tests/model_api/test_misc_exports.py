"""Library calls that need no model (IWFM_Misc_Exports_C.f90): time stamp
arithmetic and the argument-passing checks (fooScalar, foo1DArray, ...) a
caller can use to see that it passes arguments as the library expects."""
import ctypes

import numpy as np
import pytest

import iwfm_harness as h


@pytest.fixture(scope="module")
def lib(sample_source):
    return ctypes.CDLL(str(h.library_path()))


def _s(text):
    return ctypes.create_string_buffer(text.encode())


def _last_message(lib):
    buf = ctypes.create_string_buffer(500)
    lib.IW_GetLastMessage(ctypes.byref(ctypes.c_int(500)), buf, ctypes.byref(ctypes.c_int(0)))
    return " ".join(buf.value.decode("latin-1").split())


def _increment(lib, stamp, interval, n):
    d, iv, stat = _s(stamp), _s(interval), ctypes.c_int(-9)
    lib.IW_IncrementTime(ctypes.byref(ctypes.c_int(16)), d, ctypes.byref(ctypes.c_int(len(interval))), iv,
                         ctypes.byref(ctypes.c_int(n)), ctypes.byref(stat))
    return d.value.decode(), stat.value


@pytest.mark.parametrize("stamp,interval,n,expected", [
    ("10/01/1990_24:00", "1DAY", 1, "10/02/1990_24:00"),
    ("10/31/1990_24:00", "1MON", 1, "11/30/1990_24:00"),
    ("01/31/1992_24:00", "1MON", 1, "02/29/1992_24:00"),
    ("09/30/1991_24:00", "1YEAR", -1, "09/30/1990_24:00"),
    ("10/01/1990_24:00", "1HOUR", 3, "10/02/1990_03:00"),
])
def test_increment_time(lib, stamp, interval, n, expected):
    """IW_IncrementTime moves a time stamp by n intervals, months to the month's end."""
    assert _increment(lib, stamp, interval, n) == (expected, 0)


def test_increment_time_refuses_unknown_interval(lib):
    """An interval IWFM doesn't know is refused, the time stamp left as it was."""
    stamp, stat = _increment(lib, "10/01/1990_24:00", "7DAY", 1)
    assert stat == -1 and stamp == "10/01/1990_24:00"
    assert "7DAY is not a recognized time interval!" in _last_message(lib)


def _n_intervals(lib, begin, end, interval):
    n, stat = ctypes.c_int(-9), ctypes.c_int(-9)
    lib.IW_GetNIntervals(_s(begin), _s(end), ctypes.byref(ctypes.c_int(16)), _s(interval),
                         ctypes.byref(ctypes.c_int(len(interval))), ctypes.byref(n), ctypes.byref(stat))
    assert stat.value == 0
    return n.value


def test_number_of_intervals(lib):
    """IW_GetNIntervals counts the intervals between two time stamps, and gives 0
    for an interval it doesn't know."""
    assert _n_intervals(lib, "09/30/1990_24:00", "09/30/1991_24:00", "1DAY") == 365
    assert _n_intervals(lib, "09/30/1990_24:00", "09/30/1991_24:00", "1MON") == 12
    assert _n_intervals(lib, "09/30/1990_24:00", "09/30/1991_24:00", "1YEAR") == 1
    assert _n_intervals(lib, "09/30/1990_24:00", "09/30/1991_24:00", "BAD") == 0


@pytest.mark.parametrize("a,b,expected", [
    ("10/02/1990_24:00", "10/01/1990_24:00", 1), ("10/01/1990_24:00", "10/02/1990_24:00", -1),
    ("10/01/1990_24:00", "10/01/1990_24:00", -1), ("01/01/1991_00:00", "12/31/1990_23:00", 1)])
def test_is_time_greater_than(lib, a, b, expected):
    """IW_IsTimeGreaterThan: 1 if the first time stamp is later, -1 otherwise."""
    flag, stat = ctypes.c_int(0), ctypes.c_int(-9)
    lib.IW_IsTimeGreaterThan(ctypes.byref(ctypes.c_int(16)), _s(a), _s(b), ctypes.byref(flag), ctypes.byref(stat))
    assert (flag.value, stat.value) == (expected, 0)


def test_argument_passing_checks(lib, tmp_path, monkeypatch):
    """fooScalar doubles its arguments; foo1DArray fills its arrays with 5 and
    3.2; foo2DArray sets each row to its (1-based) row number, so the
    column-major Fortran arrays arrive as rows here; fooStrReceived returns a
    fixed text; fooStrPassed writes the string it gets to IW_API_Test.txt."""
    i, d = ctypes.c_int(21), ctypes.c_double(1.25)
    lib.fooScalar(ctypes.byref(i), ctypes.byref(d))
    assert (i.value, d.value) == (42, 2.5)

    ia, da = (ctypes.c_int * 3)(), (ctypes.c_double * 4)()
    lib.foo1DArray(ctypes.byref(ctypes.c_int(3)), ia, ctypes.byref(ctypes.c_int(4)), da)
    assert list(ia) == [5, 5, 5] and list(da) == [3.2] * 4

    i2, d2 = np.zeros((2, 3), dtype=np.int32, order="F"), np.zeros((3, 2), order="F")
    lib.foo2DArray(ctypes.byref(ctypes.c_int(2)), ctypes.byref(ctypes.c_int(3)),
                   i2.ctypes.data_as(ctypes.POINTER(ctypes.c_int)),
                   ctypes.byref(ctypes.c_int(3)), ctypes.byref(ctypes.c_int(2)),
                   d2.ctypes.data_as(ctypes.POINTER(ctypes.c_double)))
    np.testing.assert_array_equal(i2, [[1, 1, 1], [2, 2, 2]])
    np.testing.assert_array_equal(d2, [[1, 1], [2, 2], [3, 3]])

    buf = ctypes.create_string_buffer(40)
    lib.fooStrReceived(ctypes.byref(ctypes.c_int(40)), buf)
    assert buf.value.decode().strip() == "This is another test!"

    monkeypatch.chdir(tmp_path)
    text = b"passed to IWFM"
    lib.fooStrPassed(ctypes.byref(ctypes.c_int(len(text))), ctypes.create_string_buffer(text))
    assert (tmp_path / "IW_API_Test.txt").read_text().strip() == text.decode()
