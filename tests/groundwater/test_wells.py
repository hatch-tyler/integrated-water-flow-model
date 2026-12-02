"""Element pumping written as wells, and pumping destinations.

The SampleModel pumps (and, from April, injects) at five elements
(Simulation/GW/ElemPump.dat), half of each in each layer. IWFM spreads the
pumping of an element pump and of a well the same way (Class_Pumping.f90
DistributePumpToNodes, called for both): within a layer, among the nodes of
the element the pump or well is in, by vertex area fraction x horizontal
conductivity x saturated thickness; across layers by the pump's layer
factors. An element pump's layer factors are its FRACSKL normalized
(Class_ElementPumping.f90); a well's are computed from its screen
(Class_Well.f90 Well_). The well's location within the element and its
finite element interpolation factors (rNodeFactor) are not used.

So a well at an element's centroid, screened within one layer (layer factor
1 there: one non-zero factor normalized is exactly 1), with the pump's data
columns and destination, describes the same system as an element pump with
FRACSKL 1 in that layer; wells are processed before element pumps, but with
every pump turned into a well the nodal pumping is summed in the same order.
Everything must be identical: required and actual pumping each step, heads,
budgets; only the labels differ (element vs well columns of the pumping
output and of the groundwater Z-Budget).

A well screened through both layers gets layer factors from the screen
lengths (Well_); element pumps with those factors (computed here in Python,
so equal to round-off) must reproduce it to round-off.

The runs cover October to April: pumping (column 1, October-March) and
injection (column 2, April) and the supply adjustment of the SampleModel
(KOPTDV 11; pumps with adjustment columns 1-3).
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw

END = "04/30/1991_24:00"
PUMPS = (73, 193, 333, 134, 274)
WELL_LABELS = [("Pumping by Well", "Pumping by Element")]


def _run(scenarios, name, setup):
    return scenarios.run(name, setup=setup, end=END)


def _results(model):
    return model.dir / "Results"


def _layer1(m):
    gw.set_elem_pump_layer_fractions(m, [1.0, 0.0])


def _layer2(m):
    gw.set_elem_pump_layer_fractions(m, [0.0, 1.0])


@pytest.fixture(scope="module")
def elem_l1(scenarios):
    return _run(scenarios, "gw_elem_l1", _layer1)


@pytest.fixture(scope="module")
def wells_l1(scenarios):
    return _run(scenarios, "gw_wells_l1", lambda m: gw.elem_pumps_to_wells(m, layers=(1,)))


@pytest.fixture(scope="module")
def elem_l2(scenarios):
    return _run(scenarios, "gw_elem_l2", _layer2)


@pytest.fixture(scope="module")
def wells_l2(scenarios):
    return _run(scenarios, "gw_wells_l2", lambda m: gw.elem_pumps_to_wells(m, layers=(2,)))


def _screens(m):
    """Screens from 1 ft below the top of layer 1 to 1 ft above the bottom of layer 2."""
    return {e: (gw.well_screen(m, e, [1])[0], gw.well_screen(m, e, [2])[1]) for e in PUMPS}


@pytest.fixture(scope="module")
def wells_l12(scenarios):
    return _run(scenarios, "gw_wells_l12", lambda m: gw.elem_pumps_to_wells(m, screens=_screens(m)))


@pytest.fixture(scope="module")
def elem_l12(scenarios):
    def setup(m):
        s = _screens(m)
        gw.set_elem_pump_layer_fractions(m, {e: gw.well_layer_factors(m, e, *s[e], 1.0) for e in PUMPS})
    return _run(scenarios, "gw_elem_l12", setup)


def _check_wells_reproduce_elements(elem, wells):
    (me, re), (mw, rw) = elem, wells
    assert re["well_req"].size == 0 and rw["elem_req"].size == 0
    assert rw["well_req"].shape == re["elem_req"].shape == (re.n_steps, len(PUMPS))
    # required and actual pumping, every step, every pump (wells keep the pumps' order)
    np.testing.assert_array_equal(rw["well_req"], re["elem_req"])
    np.testing.assert_array_equal(rw["well_act"], re["elem_act"])
    assert np.abs(re["elem_act"]).max() > 0
    # every output but the pumping table and the Z-Budget pumping labels
    diffs = [d for d in h.output_differences(_results(me), _results(mw))
             if d != "ElemWellPumping.out: differs" and not d.startswith("GW_ZBud.hdf")]
    assert not diffs, diffs
    # groundwater Z-Budget: the well columns hold what the element columns held
    diffs = gw.zbudget_differences(_results(me) / "GW_ZBud.hdf", _results(mw) / "GW_ZBud.hdf", WELL_LABELS)
    assert not diffs, diffs
    # pumping table: each well column is its element's column; element columns are zero
    pe = gw.read_elem_well_pumping(_results(me) / "ElemWellPumping.out")
    pw = gw.read_elem_well_pumping(_results(mw) / "ElemWellPumping.out")
    for use in ("Ag", "Urb"):
        for e in PUMPS:
            np.testing.assert_array_equal(pw[(f"Well_{use}", e)], pe[(f"Elem_{use}", e)])
        assert all(not np.any(v) for (t, _), v in pw.items() if t.startswith("Elem"))
    assert any(np.any(pe[(f"Elem_{use}", e)]) for e in PUMPS for use in ("Ag", "Urb"))


def test_wells_screened_in_layer_1_reproduce_element_pumping(elem_l1, wells_l1):
    """Wells at the pumped elements' centroids screened in layer 1 = element pumps
    with FRACSKL (1, 0): identical in every step and output."""
    _check_wells_reproduce_elements(elem_l1, wells_l1)


def test_wells_screened_in_layer_2_reproduce_element_pumping(elem_l2, wells_l2):
    """The same in layer 2 (FRACSKL (0, 1))."""
    _check_wells_reproduce_elements(elem_l2, wells_l2)


def test_well_layer_factors_follow_the_screen(scenarios, elem_l12, wells_l12):
    """A well screened through both layers: element pumps given the layer factors
    Well_ computes from the screen reproduce it to round-off (pumping to 1e-15 of
    its size, budgets to 1e-10 of the largest value in each file). The factors are not 0.5/0.5 (the screen lengths
    differ and enter through 1 + 7 sqrt(r/2L) cos(pi/2 f)), so a wrong factor
    would show in the per-layer budgets."""
    (me, re), (mw, rw) = elem_l12, wells_l12
    m = scenarios.model("gw_factors_probe")
    s = _screens(m)
    f = np.array([gw.well_layer_factors(m, e, *s[e], 1.0) for e in PUMPS])
    assert np.all(np.abs(f[:, 0] - 0.5) > 1e-4), f
    scale = np.abs(re["elem_req"]).max()
    assert np.abs(rw["well_req"] - re["elem_req"]).max() <= 1e-15 * scale * 10
    assert np.abs(rw["well_act"] - re["elem_act"]).max() <= 1e-15 * scale * 10
    hdf = sorted(p.name for p in _results(me).iterdir() if p.suffix == ".hdf" and p.name != "GW_ZBud.hdf")
    diffs = gw.hdf_roundoff_differences(_results(me), _results(mw), hdf)
    assert not diffs, diffs
    diffs = gw.zbudget_differences(_results(me) / "GW_ZBud.hdf", _results(mw) / "GW_ZBud.hdf", WELL_LABELS, rtol=1e-10)
    assert not diffs, diffs
    text = [d for d in h.output_differences(_results(me), _results(mw))
            if d.endswith(".out: differs") and d.split(":")[0] not in ("ElemWellPumping.out", "TecPlotGWVelocities.out",
                                                                      "GWVelocities.out")]
    assert not text, text


# ----------------------------------------------------------------------
# destinations
# ----------------------------------------------------------------------
@pytest.fixture(scope="module")
def base_pumping(scenarios):
    return _run(scenarios, "gw_pump_base", None)


def test_element_group_destination_reproduces_subregion(scenarios, base_pumping):
    """Pumps 73 and 193 serve subregion 1 and pump 333 subregion 2 (TYPDSTSK 4).
    An element group (TYPDSTSK 6) listing exactly the subregion's elements is the
    same destination: the supply is spread over the same elements, so every
    output must be identical."""
    def setup(m):
        eids, _, sub = m.elements()
        groups = {s: [int(e) for e, r in zip(eids, sub) if r == s] for s in (1, 2)}
        gw.edit_elem_pumps(m, lambda f: f[:6] + (["6"] if f[6] == "4" else [f[6]]) + f[7:], groups)
        assert sum(f[6] == "6" for f in gw.elem_pump_fields(m)) == 3
    m, r = _run(scenarios, "gw_pump_groups", setup)
    mb, rb = base_pumping
    np.testing.assert_array_equal(r["elem_act"], rb["elem_act"])
    diffs = h.output_differences(_results(mb), _results(m))
    assert not diffs, diffs


def test_wells_deliver_to_element_groups_like_element_pumps(scenarios):
    """The same element group destinations given to wells (Class_Well.f90 reads the
    groups as Class_ElementPumping.f90 does): wells in layer 1 still reproduce
    element pumps in layer 1, identically."""
    def groups(m):
        eids, _, sub = m.elements()
        return {s: [int(e) for e, r in zip(eids, sub) if r == s] for s in (1, 2)}

    def elem(m):
        _layer1(m)
        gw.edit_elem_pumps(m, lambda f: f[:6] + (["6"] if f[6] == "4" else [f[6]]) + f[7:], groups(m))

    def wells(m):
        elem(m)
        gw.elem_pumps_to_wells(m, layers=(1,))
    _check_wells_reproduce_elements(_run(scenarios, "gw_elem_l1_groups", elem),
                                    _run(scenarios, "gw_wells_l1_groups", wells))
