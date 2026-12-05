"""Zones given to the Z-Budget library as arrays (IW_ZBudget_GenerateZoneList,
Class_ZoneList.f90 GenerateZoneList) on the groundwater zone budget of a
three-month run: zones by layer, elements left out of every zone, and the
zone definitions that must be refused with a message.

- Vertical zones (one zone per layer, every element): two zones that exchange
  water only with each other, so zone 1's flow from zone 2 is zone 2's flow to
  zone 1 and the other way round.
- Elements given no zone form the undefined zone, which is not counted or
  listed as a zone.
"""
import ctypes
import re

import numpy as np
import pytest

import iwfm_harness as h


@pytest.fixture(scope="module")
def zb(scenarios):
    import pywfm
    m, _ = scenarios.run("zbudget_lib_3mon", end="12/31/1990_24:00")
    z = pywfm.IWFMZBudget(str(m.dir / "Results" / "GW_ZBud.hdf"))
    yield m, z
    z.close_zbudget_file()


def _generate(z, extent, elems, layers, zones, zone_ids, names):
    """IW_ZBudget_GenerateZoneList with the zones that have names given
    explicitly; returns (iStat, last message)."""
    n = len(elems)
    arr = lambda v: (ctypes.c_int * len(v))(*[int(x) for x in v])      # noqa: E731
    text = "".join(names)
    locs, pos = [], 1
    for nm in names:
        locs.append(pos)
        pos += len(nm)
    stat = ctypes.c_int(-9)
    z.dll.IW_ZBudget_GenerateZoneList(ctypes.byref(ctypes.c_int(extent)), ctypes.byref(ctypes.c_int(n)), arr(elems),
                                      arr(layers), arr(zones), ctypes.byref(ctypes.c_int(len(zone_ids))),
                                      arr(zone_ids), ctypes.byref(ctypes.c_int(len(text))),
                                      ctypes.create_string_buffer(text.encode()), arr(locs), ctypes.byref(stat))
    msg = ""
    if stat.value != 0:
        msg = " ".join(z.get_last_message().split())
    return stat.value, msg


def _flow(values, pattern):
    cols = [c for c in values.columns if re.search(pattern, str(c), re.I)]
    assert len(cols) == 1, (pattern, list(values.columns))
    return values[cols[0]].to_numpy(dtype=float)


def test_vertical_zones_exchange_water_with_each_other(zb):
    """Zone 1 = layer 1 and zone 2 = layer 2 of every element (ZExtent
    vertical): two zones, adjacent; what zone 1 gets from zone 2 is what zone 2
    gives zone 1, and the other way round, at every time step."""
    m, z = zb
    elems, _, _ = m.elements()
    n = len(elems)
    st, msg = _generate(z, z.get_zone_extent_id_vertical(), list(elems) * 2, [1] * n + [2] * n,
                        [1] * n + [2] * n, [1, 2], ["Layer one", "Layer two"])
    assert st == 0, msg
    assert z.get_n_zones() == 2 and [int(v) for v in z.get_zone_list()] == [1, 2]
    v1, v2 = z.get_values_for_a_zone(1), z.get_values_for_a_zone(2)
    from_2 = _flow(v1, r"zone\s*2\b.*\(\+\)")
    to_2 = _flow(v1, r"zone\s*2\b.*\(-\)")
    from_1 = _flow(v2, r"zone\s*1\b.*\(\+\)")
    to_1 = _flow(v2, r"zone\s*1\b.*\(-\)")
    np.testing.assert_allclose(from_2, to_1, rtol=1e-12, atol=1e-6)
    np.testing.assert_allclose(to_2, from_1, rtol=1e-12, atol=1e-6)
    assert np.any(from_2 + to_2 != 0)


def test_elements_without_a_zone_are_not_a_zone(zb):
    """Only the elements of subregion 1 given zone 1: one zone (the elements
    left out form the undefined zone, which isn't counted or listed)."""
    m, z = zb
    elems, _, sub = m.elements()
    sel = [int(e) for e, s in zip(elems, sub) if s == 1]
    st, msg = _generate(z, z.get_zone_extent_id_horizontal(), sel, [1] * len(sel), [1] * len(sel), [1], ["SR1"])
    assert st == 0, msg
    assert z.get_n_zones() == 1
    assert [int(v) for v in z.get_zone_list()] == [1]


BAD = {
    "element_not_in_model": (lambda e: (1, list(e[:3]) + [99999], [1] * 4, [1] * 4, [1], ["A"]),
                             "One or more element numbers defined for zonation are not in the model!"),
    "layer_too_large": (lambda e: (0, list(e[:2]), [1, 9], [1, 1], [1], ["A"]),
                        "is larger than the simulated number of layers!"),
    "two_names": (lambda e: (1, list(e[:2]), [1, 1], [1, 1], [1, 1], ["A", "B"]),
                  "Zone number 1 is given two seperate names!"),
}


@pytest.mark.parametrize("case", list(BAD))
def test_bad_zone_list_is_refused(zb, case):
    m, z = zb
    elems, _, _ = m.elements()
    args, phrase = BAD[case]
    extent, e, la, zo, ids, names = args(elems)
    ext = z.get_zone_extent_id_horizontal() if extent == 1 else z.get_zone_extent_id_vertical()
    st, msg = _generate(z, ext, e, la, zo, ids, names)
    assert st == -1 and phrase in msg, (case, st, msg)


def test_zone_not_in_the_list_is_refused(zb):
    """The title lines of a zone that is not in the zone list (zone 7, with the
    subregions as zones) are refused with a message naming the zone."""
    m, z = zb
    elems, _, sub = m.elements()
    st, msg = _generate(z, z.get_zone_extent_id_horizontal(), list(elems), [1] * len(elems), list(sub), [1, 2],
                        ["SR1", "SR2"])
    assert st == 0, msg
    n = z.get_n_title_lines()
    stats = {}
    for zone in (1, 7):
        stat = ctypes.c_int(-9)
        z.dll.IW_ZBudget_GetTitleLines(ctypes.byref(ctypes.c_int(n)), ctypes.byref(ctypes.c_int(zone)),
                                       ctypes.byref(ctypes.c_double(1.0)), ctypes.create_string_buffer(b"AC", 2),
                                       ctypes.create_string_buffer(b"AF", 2), ctypes.byref(ctypes.c_int(2)),
                                       ctypes.create_string_buffer(200 * n), ctypes.byref(ctypes.c_int(200 * n)),
                                       (ctypes.c_int * n)(), ctypes.byref(stat))
        stats[zone] = (stat.value, " ".join(z.get_last_message().split()) if stat.value else "")
    assert stats[1][0] == 0, stats
    assert stats[7][0] == -1 and "7 cannot be located in the zone list!" in stats[7][1], stats
