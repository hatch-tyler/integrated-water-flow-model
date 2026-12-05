"""Pumping distribution options against every kind of destination, with
demands by element (root zone v4.12) and by subregion (v5.0).

Pumps that read the same pumping data column share it in proportion to FRACSK
times a weight of the destination they serve (Class_Pumping.f90
ComputerFPumpCol): 1 for IOPTSK 0, else the total area (1), the ag and urban
area (2), the ag area (3) or the urban area (4) of the destination, normalized
over the column; a destination outside the model weighs 1. With demands by
element the areas are those of the destination elements (a subregion: of its
elements); with demands by subregion they are those of the destination
subregions (an element: its subregion). A column whose pumps all weigh zero
pumps nothing.

So, with supply adjustment off, three pumps on column 1 serving two elements
and an element group with IOPTSK 1 pump in the ratio of the element (group)
areas, an element group listing an element twice counts it once, and with
demands by subregion two pumps serving elements of subregions 1 and 2 pump in
the ratio of the subregion areas. Pumps on two added columns of zeros
exercise the other option/destination pairs and a column of zero weight; they
must pump nothing and leave column 1 alone. A destination type -1 is the
pump's own element (Class_ElementPumping.f90, Class_Well.f90). The v5.0 run
pumps through wells (Wells.dat, the element pumps as wells) with an element
pumping file of no pumps, the v4.12 run through element pumps with a well
file of no wells: both empty files must be accepted.
"""
from pathlib import Path

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw, rootzone

END = "10/31/1990_24:00"
TS_PUMP = Path("GW") / "TSPumping.dat"

OUTSIDE, ELEMENT, SUBREGION, GROUP, OWN = 0, 2, 4, 6, -1


def _add_zero_columns(m, n_new):
    """Append ``n_new`` columns of zeros to the pumping data file."""
    path = m.sim / TS_PUMP
    lines = h._read(path)
    ncol = None
    for i, l in enumerate(lines):
        if h._is_comment(l) or not l.strip():
            continue
        if "/ NCOLPUMP" in l:
            ncol = int(l.split()[0])
            lines[i] = f"           {ncol + n_new}".ljust(53) + "/ NCOLPUMP\n"
        elif "_24:00" in l.split()[0]:
            lines[i] = l.rstrip() + "      0.00" * n_new + "\n"
    assert ncol == 2
    h._write(path, lines)


def _write_elem_pumps(m, rows, groups=None):
    """Element pumping file with ``rows`` [(element, column, fraction, option, type, destination)]
    (half of the pumping in each layer, irrigation fraction column 2 (all ag), no adjustment or maximum)
    and element ``groups`` {id: [elements]}."""
    out = ["C  element pumps written by test_pump_destinations.py\n",
           f"     {len(rows)}                          / NSINK\n"]
    for e, col, frac, opt, typ, dest in rows:
        irig = 0 if typ == OUTSIDE else 2          # all ag (IrigFrac.dat); needed inside the model
        out.append(f"  {e}   {col}   {frac}   {opt}   0.5   0.5   {typ}   {dest}   {irig}   0   0   1.0\n")
    groups = groups or {}
    out.append(f"     {len(groups)}                 / NGRP\n")
    for gid, els in groups.items():
        out.append(f"    {gid}   {len(els)}   {els[0]}\n")
        out += [f"                 {e}\n" for e in els[1:]]
    h._write(m.sim / gw.ELEM_PUMP, out)


def _empty_file(m, name, tag):
    h._write(m.sim / "GW" / name, ["C  no pumps\n", f"     0                 / {tag}\n"])
    return str(Path("GW") / name)


def _no_adjustment(m):
    m.set_supply_adjust_flags(["00"] * len(m.supply_adjust_flags()))


# column 1: the area option (checked); columns 3 and 4: zeros (the other pairs)
BY_ELEMENT = [
    (73, 1, 1.0, 1, ELEMENT, 73),
    (193, 1, 1.0, 1, ELEMENT, 193),
    (333, 1, 1.0, 1, GROUP, 1),
    (134, 2, 1.0, 0, OUTSIDE, 0),
    (274, 2, 1.0, 0, OUTSIDE, 0),
    (100, 3, 1.0, 2, ELEMENT, 100),
    (101, 3, 1.0, 3, SUBREGION, 1),
    (102, 3, 1.0, 4, SUBREGION, 2),
    (103, 3, 1.0, 4, OUTSIDE, 0),
    (104, 3, 1.0, 2, OWN, 0),
    (1, 4, 1.0, 4, ELEMENT, 1),           # no urban area: the column weighs zero
]
GROUP_1 = [100, 101, 100]                 # element 100 listed twice

BY_SUBREGION = [
    (73, 1, 1.0, 1, ELEMENT, 73),         # subregion of element 73
    (333, 1, 1.0, 1, ELEMENT, 211),       # subregion of element 211 (rice)
    (193, 1, 1.0, 1, OUTSIDE, 0),         # weighs 1: next to nothing
    (134, 2, 1.0, 0, OUTSIDE, 0),
    (274, 2, 1.0, 0, OUTSIDE, 0),
    (100, 3, 1.0, 2, SUBREGION, 1),
    (101, 3, 1.0, 2, ELEMENT, 101),
    (102, 3, 1.0, 2, OUTSIDE, 0),
    (103, 3, 1.0, 3, SUBREGION, 2),
    (104, 3, 1.0, 3, GROUP, 1),
    (105, 3, 1.0, 3, OUTSIDE, 0),
    (106, 3, 1.0, 4, SUBREGION, 1),
    (107, 3, 1.0, 4, ELEMENT, 107),
    (108, 3, 1.0, 4, OUTSIDE, 0),
    (109, 3, 1.0, 1, OWN, 0),
]
GROUP_1_V50 = [104, 105, 104]


@pytest.fixture(scope="module")
def base(scenarios):
    return scenarios.run("pd_base", _no_adjustment, end=END)[1]


@pytest.fixture(scope="module")
def by_element(scenarios):
    def setup(m):
        _no_adjustment(m)
        _add_zero_columns(m, 2)
        _write_elem_pumps(m, BY_ELEMENT, {1: GROUP_1})
        gw.set_entry(m.sim / gw.PUMP_MAIN, "WELLFL", _empty_file(m, "NoWells.dat", "NWELL"))
    return scenarios.run("pd_by_element", setup, end=END)


@pytest.fixture(scope="module")
def by_subregion(scenarios):
    def setup(m):
        rootzone.convert_to_v50(m)
        _no_adjustment(m)
        _add_zero_columns(m, 1)
        _write_elem_pumps(m, BY_SUBREGION, {1: GROUP_1_V50})
        gw.elem_pumps_to_wells(m)
        gw.set_entry(m.sim / gw.PUMP_MAIN, "ELEMPUMPFL", _empty_file(m, "NoElemPumps.dat", "NSINK"))
    return scenarios.run("pd_by_subregion", setup, end=END)


def _column(run, key, rows, col):
    return run[key][:, [k for k, r in enumerate(rows) if r[1] == col]]


def test_area_option_by_element(by_element, base):
    """IOPTSK 1 with demands by element: column 1 is split in the ratio of the
    areas of elements 73, 193 and the group {100, 101} (100 counted once), and
    its total is that of the SampleModel's pumps."""
    m, r = by_element
    area = rootzone.element_areas(m)
    w = np.array([area[73], area[193], area[100] + area[101]])
    q = _column(r, "elem_req", BY_ELEMENT, 1)
    q0 = base["elem_req"][:, :3]
    assert np.abs(q).max() > 0
    np.testing.assert_allclose(q.sum(axis=1), q0.sum(axis=1), rtol=1e-12)
    np.testing.assert_allclose(q, np.outer(q.sum(axis=1), w / w.sum()), rtol=1e-10)


def test_zero_columns_pump_nothing_by_element(by_element):
    """Pumps on the columns of zeros (every other option/destination pair, a pump
    serving its own element and a column of zero weight) pump nothing."""
    _, r = by_element
    assert r["elem_req"].shape[1] == len(BY_ELEMENT)
    for col in (3, 4):
        assert np.all(_column(r, "elem_req", BY_ELEMENT, col) == 0.0)
        assert np.all(_column(r, "elem_act", BY_ELEMENT, col) == 0.0)
    assert r["well_req"].size == 0


def test_area_option_by_subregion(by_subregion):
    """IOPTSK 1 with demands by subregion (v5.0), through wells: the wells serving
    elements 73 and 211 share column 1 in the ratio of their subregions' areas;
    the one serving outside the model (weight 1) gets a negligible share."""
    m, r = by_subregion
    area = rootzone.element_areas(m)
    eids, _, sub = m.elements()
    sub_of = {int(e): int(s) for e, s in zip(eids, sub)}
    sub_area = {s: sum(a for e, a in area.items() if sub_of[e] == s) for s in set(sub_of.values())}
    q = _column(r, "well_req", BY_SUBREGION, 1)
    assert np.abs(q).max() > 0
    w = np.array([sub_area[sub_of[73]], sub_area[sub_of[211]], 1.0])
    np.testing.assert_allclose(q[:, :2], np.outer(q.sum(axis=1), w[:2] / w.sum()), rtol=1e-9)
    assert np.abs(q[:, 2]).max() <= 1e-6 * np.abs(q).max()


def test_zero_columns_pump_nothing_by_subregion(by_subregion):
    """With demands by subregion the wells of the column of zeros, whatever their
    option and destination, pump nothing; there are no element pumps."""
    _, r = by_subregion
    assert r["well_req"].shape[1] == len(BY_SUBREGION)
    assert np.all(_column(r, "well_req", BY_SUBREGION, 3) == 0.0)
    assert r["elem_req"].size == 0
