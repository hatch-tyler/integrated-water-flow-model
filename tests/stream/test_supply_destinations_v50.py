"""Supplies delivered to one element when water demands are computed by subregion
(root zone v5.0; SupplyDestinationConnector.f90 SupplyToSubregion_New).

Root zone v5.0 computes ag and urban demands by subregion, so a diversion or a
pump delivering to an element serves the demand of the element's subregion. The
SampleModel's root zone written as v5.0 (iwfm_harness.rootzone.convert_to_v50) is
run with diversion 5 delivered to element 211 instead of element group 1 (all in
subregion 2) and element pump 73 delivering to element 73 instead of subregion 1
(its element's subregion): every output must be the same as with the deliveries
written as the subregions.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone

END = "10/31/1990_24:00"        # one month


def _edit(path, pattern, repl, count=1):
    """re.sub on each non-comment line; exactly ``count`` lines must match."""
    lines = h._read(path)
    pat = re.compile(pattern)
    changed = 0
    for i, line in enumerate(lines):
        if h._is_comment(line):
            continue
        if pat.search(line):
            lines[i] = pat.sub(repl, line)
            changed += 1
    if changed != count:
        raise ValueError(f"{path}: pattern {pattern!r} matched {changed} lines, expected {count}")
    h._write(path, lines)


def _deliveries(div5, pump73):
    """Diversion 5 delivered to (TYPDSTDL, DSTDL) ``div5``, element pump 73 to
    (TYPDSTSK, DSTSK) ``pump73``; supply adjustment off."""
    def setup(m):
        rootzone.convert_to_v50(m)
        m.set_main("KOPTDV", "00")
        _edit(m.diversion_spec_file, r"^(\s*5(?:\s+\S+){9}\s+)6(\s+)1(\s)", rf"\g<1>{div5[0]}\g<2>{div5[1]}\3")
        _edit(m.elem_pump_file, r"^(\s*73(?:\s+\S+){5}\s+)4(\s+)1(\s)", rf"\g<1>{pump73[0]}\g<2>{pump73[1]}\3")
    return setup


@pytest.fixture(scope="module")
def runs(scenarios):
    by_region = scenarios.run("supdest_v50_subregions", _deliveries((4, 2), (4, 1)), end=END)
    by_element = scenarios.run("supdest_v50_elements", _deliveries((2, 211), (2, 73)), end=END)
    return by_region, by_element


def test_destination_elements_are_in_those_subregions(runs):
    """The test's premise: element 211 is in subregion 2, element 73 in subregion 1."""
    m, _ = runs[0]
    ids, _, region = m.elements()
    sub = dict(zip(ids, region))
    assert sub[211] == 2 and sub[73] == 1


def test_element_deliveries_serve_their_subregion(runs):
    """Delivered to an element, diversion 5 and pump 73 meet the demand of the
    element's subregion: the same outputs (text and HDF data) as delivered to the
    subregion, and the same required and actual diversions and pumping."""
    (m1, r1), (m2, r2) = runs
    diffs = h.output_differences(m1.dir / "Results", m2.dir / "Results")
    # the diversion details' DSS path names name the destination
    diffs.remove("DiverDetail.hdf/Attributes/DSSOutput%cPathNames: differs")
    assert not diffs, "\n".join(diffs[:20])
    for k in ("div_req", "div_act", "elem_req", "elem_act"):
        np.testing.assert_array_equal(r1[k], r2[k], err_msg=k)
    assert np.abs(r1["elem_act"][:, 0]).max() > 0 and r1["div_act"][:, 4].max() > 0
