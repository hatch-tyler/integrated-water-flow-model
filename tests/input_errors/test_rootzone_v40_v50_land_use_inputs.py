"""Root zone v4.0 and v5.0 land use inputs that must stop the run, beyond
those of test_rootzone_version_inputs.py and
test_rootzone_v40_v50_options_inputs.py: initial soil moisture out of range
or above total porosity (native, riparian and urban lands), urban demand
fractions FRACDM given partly as -1, minimum percolation pointers listed
twice, a root depth of zero during the irrigation period, an indoor urban water use fraction above 1, subregional crop areas of zero where
elements have ag land, an element left without land use, water applied to a
land use an element or subregion does not have and an ag supply requirement
for a subregion without ag.

Each case writes the SampleModel's root zone in the version
(iwfm_harness.rootzone.convert_to_v4x / convert_to_v50), breaks one entry
and requires the run through the library to stop with a fatal message naming
the problem.
"""
import pytest

import iwfm_harness as h
from iwfm_harness import rootzone
from iwfm_harness import rootzone_inputs as ri
from iwfm_harness import timesteps
from test_rootzone_version_inputs import rows
from test_rootzone_v40_v50_options_inputs import _replace_line, _set_file_value

N_ELEMENTS = 400


def _rz(m, *parts):
    p = m.sim / "RootZone"
    for x in parts:
        p = p / x
    return p


def _min_perc_repeated(m):
    """A minimum percolation factor file with its pointer table listed by
    element, element 2's row given for element 1 again."""
    ri.write_constant_file(_rz(m, "NonPondedAg", "MinPerc.dat"), [0.1], "NCOLDPF", None)
    ri.set_nonponded_file_table(m, "DPFL", "RootZone\\NonPondedAg\\MinPerc.dat", [1, 1])
    path = _rz(m, "NonPondedAg", "NonPondedAg_MAIN.dat")
    lines = h._read(path)
    k = next(j for j, x in enumerate(lines) if "/ DPFL" in x)
    i = next(j for j in range(k + 1, len(lines)) if not h._is_comment(lines[j]) and lines[j].split()[:1] == ["0"])
    lines[i:i + 1] = [f"    {1 if e == 2 else e}   1   1\n" for e in range(1, N_ELEMENTS + 1)]
    h._write(path, lines)


def _both(*edits):
    def edit(m):
        for e in edits:
            e(m)
    return edit


def _root_depth_zero(m):
    """TO's root depth 0 (a root depth fraction of 0 means the full depth) and a
    run over the end of April: TO's irrigation period starts in May."""
    rows("NonPondedAg/NonPondedAg_MAIN.dat", 3, 1, {1: 0.0}, which=0)(m)
    m.set_main("BDT", "04/28/1991_24:00")
    m.set_end("05/02/1991_24:00")


def _urban_fracdm(values):
    """FRACDM of the urban element rows (field 5): {element: value}."""
    def edit(m):
        for e, v in values.items():
            rows("Urban/Urban_MAIN.dat", 10, e, {5: v})(m)
    return edit


def _irigfrac(frac):
    """Every supply's fraction for ag (IrigFrac.dat, both columns) ``frac``."""
    def edit(m):
        path = m.sim / "IrigFrac.dat"
        lines = h._read(path)
        for i, l in enumerate(lines):
            if not h._is_comment(l) and "_24:00" in l:
                lines[i] = f"  09/30/2500_24:00   {frac}   {frac}\n"
        h._write(path, lines)
    return edit


def _left_out(groups, into, frac=None):
    """Land use groups left out (their area moved to ``into``), and optionally
    every supply delivered to ag (frac 1) or urban (frac 0)."""
    def edit(m):
        rootzone.leave_out_land_uses(m, groups, into)
        if frac is not None:
            _irigfrac(frac)(m)
    return edit


def _v50_no_ag_in_subregion_2(m):
    """The ag area of subregion 2's elements given to urban lands (v5.0 element
    area files)."""
    eids, _, sub = m.elements()
    sub2 = {int(e) for e, k in zip(eids, sub) if int(k) == 2}
    ag = ri.v50_file(m, "AgElemArea.dat")
    urban = ri.v50_file(m, "UrbanArea.dat")
    ag_rows = rootzone._element_rows(ag)
    moved = {e: v[0] for e, v in ag_rows.items() if e in sub2}
    ri._set_rows(urban, 2, {e: {1: rootzone._element_rows(urban)[e][0] + a} for e, a in moved.items() if e != 1})
    ri._set_rows(ag, 2, {e: {1: 0.0} for e in moved if e != 1})


def _v50_ag_demand_subregion_2(m):
    _v50_no_ag_in_subregion_2(m)
    ri.write_monthly_file(ri.v50_file(m, "AgDemand.dat"), (3.1e6, 6.2e6), "NCOLDM", "FACTDM")
    ri.set_entry(ri.v50_file(m, "Ag_MAIN.dat"), "AGWDFL", "RootZone\\v50\\AgDemand.dat")
    ri.set_v50_ag_supply_table(m, ["1  0  1  1", "2  2  1  1"])


def _blank(main_parts, tags):
    def edit(m):
        for t in tags:
            ri.set_entry(_rz(m, *main_parts), t, "")
    return edit


def _urban_indoor_fraction(value):
    """The urban water use specifications as text (they read HEC-DSS) with the
    indoor fraction ``value``."""
    def edit(m):
        timesteps.set_text_inputs(m)
        _set_file_value(_rz(m, "Urban", "UrbanWaterUseSpecs.dat"), 1, value)
    return edit


V40 = {
    "native_initial_above_one": (rows("NativeVeg/NativeVeg_MAIN.dat", 3, 1, {1: 1.5}),
                                 "Some or all initial root zone moisture contents are less than 0.0 or greater than "
                                 "1.0 for native and riparian vegetation areas!"),
    # (element 311 has native vegetation; the SampleModel has no riparian vegetation: give it some)
    "native_initial_above_porosity": (rows("NativeVeg/NativeVeg_MAIN.dat", 3, 311, {1: 0.5}),
                                      "Initial moisture content for native vegetation at element 311 is greater than "
                                      "total porosity!"),
    "riparian_initial_above_porosity": (_both(rows("NativeVeg/NativeVegArea.dat", 3, 311, {1: 0.5, 2: 0.5}),
                                              rows("NativeVeg/NativeVeg_MAIN.dat", 3, 311, {2: 0.5})),
                                        "Initial moisture content for riparian vegetation at element 311 is greater "
                                        "than total porosity!"),
    "urban_fracdm_mixed": (_urban_fracdm({1: -1.0}),
                           "FRACDM variable in urban main data file must be all specified as either -1.0 or greater "
                           "than (or equal to) zero!"),
    "urban_fracdm_mixed_negative_later": (_urban_fracdm({2: -1.0}),
                                          "FRACDM variable in urban main data file must be all specified as either "
                                          "-1.0 or greater than (or equal to) zero!"),
    "urban_initial_precip_fraction": (rows("Urban/Urban_MAIN.dat", 3, 1, {1: 1.5}),
                                      "Some fractions of initial soil moisture due to precipitation is less than 0.0 "
                                      "or greater than 1.0 for urban areas!"),
    "urban_initial_above_one": (rows("Urban/Urban_MAIN.dat", 3, 1, {2: 1.5}),
                                "Some or all initial root zone moisture contents are less than 0.0 or greater than "
                                "1.0 for urban areas!"),
    "min_perc_repeated": (_min_perc_repeated, "Minimum percolation column pointers for non-ponded crops at element 1 "
                                              "are defined more than once!"),
    "root_depth_zero_when_irrigated": (_root_depth_zero, "Rooting depth for TO cannot be zero during irrigation "
                                                         "period!"),
    "element_without_land_use": (_blank(("RootZone_MAIN.dat",), ("URBFL", "NVRVFL")),
                                 "Total land use area is zero at element 201!"),
    "urban_water_without_urban": (_left_out(("urban", "native"), ("nonponded", 0)),
                                  "Urban applied water at element 400 cannot be non-zero when urban area is zero!"),
    "ag_water_without_ag": (_left_out(("nonponded", "ponded"), ("urban", 0), 1.0),
                            "Agricultural applied water at element 400 cannot be non-zero when agricultural area is "
                            "zero!"),
}

V50 = {
    "urban_initial_repeated": (lambda m: _replace_line(m, "v50/Urban_MAIN.dat", "0  0.9  0.25",
                                                       ["1  0.9  0.25", "1  0.9  0.25"]),
                               "Initial conditions for urban lands for subregion 1 are defined more than once!"),
    "urban_initial_above_porosity": (lambda m: _replace_line(m, "v50/Urban_MAIN.dat", "0  0.9  0.25",
                                                             ["0  0.9  0.5"]),
                                     "Initial moisture content for urban land with soil type 1 at subregion 2 is "
                                     "greater than total porosity!"),
    "native_initial_above_porosity": (lambda m: _replace_line(m, "v50/NVRV_MAIN.dat", "0  0.25  0.25",
                                                              ["0  0.5  0.25"]),
                                      "Initial moisture content for native vegetation with soil type 1 at subregion 2 "
                                      "is greater than total porosity!"),
    "riparian_initial_above_porosity": (_both(rows("v50/NVRVArea.dat", 3, 311, {2: 1.0e6}),
                                              lambda m: _replace_line(m, "v50/NVRV_MAIN.dat", "0  0.25  0.25",
                                                                      ["0  0.25  0.5"])),
                                        "Initial moisture content for riparian vegetation with soil type 1 at "
                                        "subregion 2 is greater than total porosity!"),
    "urban_indoor_fraction_above_one": (_urban_indoor_fraction(1.5),
                                        "Urban indoor water use fraction at subregion 1 is specified as 1.5! It must "
                                        "be between 0.0 and 1.0."),
    "subregion_crop_areas_zero": (rows("v50/CropSubregionArea.dat", 4, 2, {1: 0.0, 2: 0.0, 3: 0.0}),
                                  "Subregional crop areas cannot be all zero in subregion 2"),
    "ag_water_without_ag_area": (_both(_v50_no_ag_in_subregion_2, _irigfrac(1.0)),
                                 "Agricultural applied water in subregion 2 cannot be non-zero when agricultural area "
                                 "is zero!"),
    "ag_demand_without_ag_area": (_v50_ag_demand_subregion_2,
                                  "Agricultural water supply requirement at subregion 2 is greater than zero when "
                                  "agricultural area is zero!"),
    "element_without_land_use": (_blank(("v50", "RootZone_MAIN.dat"), ("URBFL", "NVRVFL")),
                                 "Total land use area is zero at element 201!"),
}

CASES = {}
CASES.update({("4.0", k): c for k, c in V40.items()})
CASES.update({("5.0", k): c for k, c in V50.items()})


@pytest.mark.parametrize("version,case", sorted(CASES), ids=[f"{v}-{c}" for v, c in sorted(CASES)])
def test_rootzone_land_use_input(inputs, version, case):
    """Each broken entry stops the run with its message."""
    edit, phrase = CASES[(version, case)]
    m = inputs.model(f"rzlu{version}_{case}")
    if version == "5.0":
        rootzone.convert_to_v50(m)
    else:
        rootzone.convert_to_v4x(m, version)
    edit(m)
    inputs.library_fatal(m, phrase)
