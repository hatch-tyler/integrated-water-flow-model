"""Stream input errors in every stream version (Class_AppStream_v40/v41/v42/v421/
v50.f90 ReadStreamConfigData, ReadStreamRatingTables, ReadCrossSectionData;
Class_StrmGWConnector_v4*/v50.f90 CompileConductance; ReadFractionsForGW;
Class_StrmEvap.f90; StrmHydrograph.f90; Class_Diversion.f90; Class_Bypass.f90;
Class_StrmReach.f90; Package_AppStream.f90).

Each case writes the SampleModel's streams in a version (iwfm_harness.stream),
breaks one entry of the preprocessor stream file (Preprocessor/Stream.dat) or of
the simulation stream files (Simulation/Stream/) and requires the run through the
library to stop with a fatal message naming the problem.
"""
import re

import pytest

import iwfm_harness as h
from iwfm_harness import stream

CONVERT = {"4.0": None, "4.1": stream.convert_to_v41, "4.2": stream.convert_to_v42,
           "4.21": stream.convert_to_v421, "5.0": stream.convert_to_v50}
ALL = list(CONVERT)
V4 = ["4.0", "4.1", "4.2", "4.21"]


def _model(inputs, case, version):
    m = inputs.model(f"{case}_{version}")
    if CONVERT[version] is not None:
        CONVERT[version](m)
    return m


def _pp(m):
    return m.pp / stream.PP_FILE


def _main(m):
    return m.sim / "Stream" / stream.MAIN_FILE


def set_row(path, nfields, key, values, which=None):
    """Set fields (by index) of the data row of ``path`` with ``nfields`` fields
    and first field ``key`` (the only one, or the ``which``-th)."""
    lines = h._read(path)
    hits = [i for i, line in enumerate(lines)
            if not h._is_comment(line) and "/" not in line and len(line.split()) == nfields
            and line.split()[0] == str(key)]
    if which is None:
        assert len(hits) == 1, (path, nfields, key, len(hits))
        which = 0
    f = lines[hits[which]].split()
    for k, v in values.items():
        f[k] = str(v)
    lines[hits[which]] = "    " + "  ".join(f) + "\n"
    h._write(path, lines)


def _rating_row(m, node, row, column, value):
    """Set ``column`` of row ``row`` (0 = the row with the node ID) of ``node``'s
    rating table."""
    pp = stream._PPStream(_pp(m))
    i = dict(pp.table_rows)[node][row]
    f = pp.lines[i].split()
    f[column] = str(value)
    pp.lines[i] = stream._row(f)
    pp.write()


def _bed_row(m, node, column, value):
    """Set ``column`` of ``node``'s (first) stream bed parameter row in the main file."""
    rows, lines = stream.bed_rows(m)
    hits = [i for i in rows if lines[i].split()[0] == str(node)]
    assert len(hits) == 1, node
    f = lines[hits[0]].split()
    f[column] = str(value)
    lines[hits[0]] = stream._row(f)
    h._write(_main(m), lines)


def _v50_cross_section(m, node, column, value):
    """Set ``column`` of ``node``'s v5.0 cross section row (IR BOTR B0 s n HMAX)."""
    set_row(_main(m), 6, node, {column: value})


def _edit(path, pattern, repl, count=1):
    """re.sub on each non-comment line; exactly ``count`` lines must change."""
    lines = h._read(path)
    pat = re.compile(pattern)
    changed = 0
    for i, line in enumerate(lines):
        if not h._is_comment(line):
            new = pat.sub(repl, line, count=1)
            changed += new != line
            lines[i] = new
    if changed != count:
        raise ValueError(f"{path}: pattern {pattern!r} changed {changed} lines, expected {count}")
    h._write(path, lines)


# ----------------------------------------------------------------------
# preprocessor stream configuration and rating tables, every version
# ----------------------------------------------------------------------
PP_CASES = {
    "reach_id_repeated": (ALL, lambda m: _edit(_pp(m), r"^(\s*)2(\s+6\s+17\s+Reach2)", r"\g<1>1\2"),
                          "Stream reach ID 1 is used more than once!"),
    "stream_node_repeated": (ALL, lambda m: set_row(_pp(m), 2, 2, {0: 1}),
                             "Stream node ID 1 is used more than once!"),
    "unknown_gw_node": (ALL, lambda m: set_row(_pp(m), 2, 2, {1: 9999}),
                        "Groundwater node 9999 listed in stream reach 1"),
    "unknown_outflow_node": (ALL, lambda m: _edit(_pp(m), r"^(\s*2\s+6\s+)17(\s+Reach2)", r"\g<1>99\2"),
                             "Outflow stream node 99 for reach 2"),
    "reach_flows_into_itself": (ALL, lambda m: _edit(_pp(m), r"^(\s*2\s+6\s+)17(\s+Reach2)", r"\g<1>12\2"),
                                "is outflowing back into itself!"),
    "reaches_in_a_loop": (ALL, lambda m: _edit(_pp(m), r"^(\s*3\s+7\s+)0(\s+Reach3)", r"\g<1>11\2"),
                          "Upstream/downstream reaches for the following stream reach IDs cannot be identified"),
    "no_downstream_reach": (ALL, lambda m: (_edit(_pp(m), r"^(\s*3\s+7\s+)0(\s+Reach3)", r"\g<1>11\2"),
                                            _edit(_pp(m), r"^(\s*1\s+10\s+)-1(\s+Reach1)", r"\g<1>11\2")),
                            "Cannot find the most downstream reach(es)."),
    "one_rating_point": (V4, lambda m: _edit(_pp(m), r"^(\s*)5(\s+/ NRTB)", r"\g<1>1\2"),
                         "Number of data points in stream rating tables should be greater than 1!"),
    "rating_time_unit": (V4, lambda m: _edit(_pp(m), r"^(\s*)1min(\s+/ TUNIT)", r"\g<1>1xyz\2"),
                         "is not recognized!"),
    "rating_unknown_node": (V4, lambda m: _rating_row(m, 23, 0, 0, 99),
                            "Stream node ID 99 listed for stream rating tables is not in the model!"),
    "rating_node_repeated": (V4, lambda m: _rating_row(m, 23, 0, 0, 22),
                             "Stream node ID 22 has been assigned rating tables more than once!"),
    "bed_below_aquifer": (V4, lambda m: _rating_row(m, 23, 0, 1, -5000.0),
                          "Aquifer bottom elevation at a stream node should be less than or equal to the stream bed elevation!"),
    "depths_not_increasing": (V4, lambda m: _rating_row(m, 23, 2, 0, 1.0),
                              "The flow depths specified in the rating table for stream node 23 must monotonically increase!"),
    "flows_not_increasing": (V4, lambda m: _rating_row(m, 23, 2, 1, 500.0),
                             "The flows specified in the rating table for stream node 23 must monotonically increase!"),
    "partial_unknown_node": (ALL, lambda m: stream.set_partial_interaction(m, {99: 0.5}),
                             "stream-aquifer interaction is not in the model!"),
    "partial_fraction_above_one": (ALL, lambda m: stream.set_partial_interaction(m, {8: 1.5}),
                                   "corresponding groundwater node must be between 0.0 and 1.0."),
    "partial_node_repeated": (ALL, lambda m: stream.set_partial_interaction(m, [(8, 0.5), (8, 0.5)]),
                              "Stream node 8 is listed more than once for defining"),
}


@pytest.mark.parametrize("version,case", [(v, c) for c, (vs, _, _) in sorted(PP_CASES.items()) for v in vs])
def test_preprocessor_stream_input(inputs, version, case):
    """A repeated reach or stream node ID, an unknown gw node or outflow node, a
    reach flowing into itself, reaches in a loop or with no way out, rating
    tables of one point, with an unknown time unit, for an unknown node or a
    node already given one, below the aquifer, with depths or flows that do
    not increase, and partial stream-aquifer interaction at an unknown node,
    above 1 or given twice each stop the run with their message."""
    _, edit, phrase = PP_CASES[case]
    m = _model(inputs, case, version)
    edit(m)
    inputs.library_fatal(m, phrase)


def test_rating_table_gradient_warning(inputs):
    """A rating table whose flows increase with a gradient that does not keep
    increasing (or decreasing) is accepted with a warning."""
    m = inputs.model("rating_gradient")
    _rating_row(m, 23, 3, 1, 3400.0)          # 0, 734.94, 3299.29, 3400, 41568.45 cfs
    m.run()
    log = " ".join((m.dir / "runner.log").read_text(encoding="latin-1").split())
    assert ("The gradient of the rating table at stream node 23 is not monotonicaly increasing or "
            "decreasing!") in log


# ----------------------------------------------------------------------
# simulation stream main file, every version
# ----------------------------------------------------------------------
# bed parameter rows: 4.0 IR CSTRM DSTRM WETPR, 4.1/5.0 IR CSTRM DSTRM,
# 4.2 IR WETPR IGW CSTRM DSTRM, 4.21 IR IGW CSTRM DSTRM
IGW_COLUMN = {"4.2": 2, "4.21": 1}

MAIN_CASES = {
    "interaction_type": (ALL, lambda m: stream.set_interaction_type(m, 3),
                         "describe hydraulic disconnection between stream and groundwater is not recognized!"),
    "bed_unknown_node": (ALL, lambda m: _bed_row(m, 2, 0, 99),
                         "Stream node 99 listed for stream bed parameters is not in the model!"),
    "bed_node_repeated": (ALL, lambda m: _bed_row(m, 2, 0, 1),
                          "Stream bed parameters for stream node 1 are defined more than once!"),
    "version_mismatch": (ALL, None, "Stream Component versions used in Pre-Processor and Simulation must match!"),
    "version_unknown": (["4.0"], lambda m: _edit(_main(m), r"^#4\.0", "#4.9"),
                        "Stream Component version number is not recognized (4.9)!"),
}


def _mismatch(m, version):
    """The main file's version line set to another version."""
    lines = h._read(_main(m))
    lines[0] = "#4.0\n" if version != "4.0" else "#4.1\n"
    h._write(_main(m), lines)


@pytest.mark.parametrize("version,case", [(v, c) for c, (vs, _, _) in sorted(MAIN_CASES.items()) for v in vs])
def test_stream_main_input(inputs, version, case):
    """An unknown INTRCTYPE, bed parameters for an unknown node or given twice,
    and a main file of another or an unknown version each stop the run."""
    _, edit, phrase = MAIN_CASES[case]
    m = _model(inputs, case, version)
    if edit is None:
        _mismatch(m, version)
    else:
        edit(m)
    inputs.library_fatal(m, phrase)


@pytest.mark.parametrize("version", ["4.2", "4.21"])
@pytest.mark.parametrize("case,value,phrase", [
    ("unknown", 9999, "Groundwater node 9999 listed for stream node 2 for stream bed parameters is not in the model!"),
    ("not_associated", 433, "but this groundwater node is not associated with the stream node!"),
])
def test_bed_parameters_gw_node(inputs, version, case, value, phrase):
    """v4.2 and v4.21 name the gw node of each bed parameter row: an unknown gw
    node, or one the stream node is not connected to, stops the run."""
    m = _model(inputs, f"bed_gw_{case}", version)
    _bed_row(m, 2, IGW_COLUMN[version], value)
    inputs.library_fatal(m, phrase)


# ----------------------------------------------------------------------
# several gw nodes at a stream node (v4.2, v4.21)
# ----------------------------------------------------------------------
def test_v42_partial_interaction_with_two_gw_nodes(inputs):
    """A stream node with two gw nodes can't take a partial interaction."""
    m = _model(inputs, "v42_partial_two_gw", "4.2")
    stream.add_gw_node_v42(m, 1, 432, "150.0", "0.0", "1.0")
    stream.set_partial_interaction(m, {1: 0.5})
    inputs.library_fatal(m, "Stream node 1 has 2 groundwater nodes associated with it.")


@pytest.mark.parametrize("wetpr,phrase", [
    ("150.0", "are listed for groundwater node 431,"),
    (None, "are listed for groundwater node 431,"),
])
def test_v42_second_gw_node_not_connected(inputs, wetpr, phrase):
    """The bed parameters of a second gw node (with or without its own wetted
    perimeter) name a gw node the stream node is not connected to."""
    m = _model(inputs, f"v42_second_gw_{wetpr}", "4.2")
    stream.add_gw_node_v42(m, 1, 432, wetpr, "0.0", "1.0")
    _edit(_main(m), r"^(\s*(?:150\.0\s+)?)432(\s+0\.0\s+1\.0\s*)$", r"\g<1>431\2")
    text = inputs.library_fatal(m, phrase)
    assert "but this groundwater node is not associated with the stream node!" in text


def test_v42_second_gw_node_row_too_short(inputs):
    """A second gw node's bed parameter row needs IGW CSTRM DSTRM (or WETPR first)."""
    m = _model(inputs, "v42_second_gw_short", "4.2")
    stream.add_gw_node_v42(m, 1, 432, None, "0.0", "")
    inputs.library_fatal(m, "Expecting to read 3 stream bed parameters at stream node 1!")


V421_GW = {
    "rank_missing": (r"^(\s*1\s+433)[ \t]*$", r"\1   432   1",
                     "Check that each groundwater node listed for stream node 1 is also given a rank for inundation order."),
    "unknown_second_gw_node": (r"^(\s*1\s+433)[ \t]*$", r"\1   9999   1   2",
                               "Groundwater node 9999 listed in stream reach 1"),
    "not_along_element_faces": (r"^(\s*1\s+433)[ \t]*$", r"\1   9   1   2",
                                "Groundwater nodes listed for stream node 1 are not aligned along element faces!"),
}


@pytest.mark.parametrize("case", sorted(V421_GW))
def test_v421_ranked_gw_nodes(inputs, case):
    """v4.21 lists further gw nodes of a stream node with their ranks: a missing
    rank, an unknown gw node or gw nodes that don't share element faces stop the
    run."""
    pattern, repl, phrase = V421_GW[case]
    m = _model(inputs, f"v421_{case}", "4.21")
    _edit(_pp(m), pattern, repl)
    inputs.library_fatal(m, phrase)


def test_v421_second_gw_node_not_connected(inputs):
    m = _model(inputs, "v421_second_gw_unconnected", "4.21")
    stream.add_gw_node_v421(m, 1, 432, (1, 2), "0.0", "1.0")
    _edit(_main(m), r"^(\s*)432(\s+0\.0\s+1\.0\s*)$", r"\g<1>431\2")
    inputs.library_fatal(m, "are listed for groundwater node 431,")


# ----------------------------------------------------------------------
# v5.0: stream bed factors, cross sections, slopes, initial conditions
# ----------------------------------------------------------------------
def _v50_ic(m, tag, value):
    h.set_tagged_value(_main(m), tag, value)


V50_CASES = {
    "bed_factor_lines": (lambda m: _edit(_main(m), r"^\s*\S+\s+/ (?:FACTL|INTRCTYPE)\b.*$", "C removed", count=2),
                         "An error occured reading conversion factors for stream bed data!"),
    "cross_section_unknown_node": (lambda m: _v50_cross_section(m, 23, 0, 99),
                                   "Stream node ID 99 listed for cross-section parameter defintion is not in the model!"),
    "cross_section_node_repeated": (lambda m: _v50_cross_section(m, 23, 0, 22),
                                    "is listed more than once for cross-section parameter definition!"),
    "cross_section_below_aquifer": (lambda m: _v50_cross_section(m, 23, 1, -5000.0),
                                    "Aquifer bottom elevation at a stream node should be"),
    "negative_max_depth": (lambda m: _v50_cross_section(m, 5, 5, -1.0),
                           "Maximum flow depth at stream node 5 cannot be less than zero!"),
    "no_channel_width": (lambda m: _v50_cross_section(m, 5, 2, 0.0),
                         "B0 and s at stream node 5 cannot be both zero!"),
    "flat_bed": (lambda m: _v50_cross_section(m, 2, 1, 300.0),          # node 1's bottom
                 "Slope at stream node 2 must be greater than zero!"),
    "flat_bed_at_reach_end": (lambda m: _v50_cross_section(m, 10, 1, 284.0),   # node 9's bottom
                              "Slope at stream node 10 must be greater than zero!"),
    "initial_condition_type": (lambda m: _v50_ic(m, "ICTYPE", 3), "Initial condition type 3 is not recognized!"),
    "initial_flow_time_unit": (lambda m: _v50_ic(m, "ICTYPE", 1),
                               "The time unit for stream initial conditions must be specified"),
    # (two-field rows with ID 23: the hydrograph row, then the initial condition row)
    "initial_condition_unknown_node": (lambda m: set_row(_main(m), 2, 23, {0: 99}, which=1),
                                       "Stream node ID 99 listed for initial conditions is not in the model!"),
    "initial_condition_node_repeated": (lambda m: set_row(_main(m), 2, 23, {0: 22}, which=1),
                                        "Stream node ID 22 is listed more than once for initail conditions!"),
}


@pytest.mark.parametrize("case", sorted(V50_CASES))
def test_v50_input(inputs, case):
    """v5.0's stream bed factors (three or four lines), cross sections (known
    nodes, once each, above the aquifer, a non-negative maximum depth, a width or
    side slope), bed slopes that fall downstream, and initial conditions (type,
    a time unit for flows, known nodes once each)."""
    edit, phrase = V50_CASES[case]
    m = _model(inputs, case, "5.0")
    edit(m)
    inputs.library_fatal(m, phrase)


# ----------------------------------------------------------------------
# stream evaporation, hydrographs, diversions, bypasses
# ----------------------------------------------------------------------
def _evaporation_rows(rows, area_file=""):
    """Stream evaporation rows ``[(IR, ICETST, ICARST)]`` and STARFL."""
    def edit(m):
        path = _main(m)
        lines = h._read(path)
        d = stream._data_index(lines)
        starfl = next(i for i in d if stream._tag(lines[i]) == "STARFL")
        lines[starfl] = f"    {area_file:<30}/ STARFL\n"
        lines[starfl + 1:starfl + 1] = [stream._row([str(x) for x in r]) for r in rows]
        h._write(path, lines)
    return edit


def _area_file(m, columns=1):
    stream.write_time_series(m.sim / "Stream" / "StrmArea.dat", "STAR", columns, "1.0",
                             [("09/30/1990_24:00", ["1000.0"] * columns)])


EVAP_ROWS = [(i, 7, 0) for i in range(1, 24)]

OTHER_CASES = {
    "evaporation_unknown_node": (_evaporation_rows(EVAP_ROWS[:-1] + [(99, 7, 0)]),
                                 "Stream node ID 99 listed for stream surface evaporation data is not in the model!"),
    "evaporation_node_repeated": (_evaporation_rows(EVAP_ROWS[:-1] + [(22, 7, 0)]),
                                  "Stream node ID 22 for stream surface evaporation data is listed more than once!"),
    "evaporation_et_column": (_evaporation_rows(EVAP_ROWS[:-1] + [(23, 99, 0)]),
                              "There are not enough data columns in evapotranspiration file"),
    "evaporation_area_without_file": (_evaporation_rows(EVAP_ROWS[:-1] + [(23, 7, 1)]),
                                      "Stream surface area file must be defined when one or more area column"),
    "evaporation_area_column": (lambda m: (_area_file(m), _evaporation_rows(EVAP_ROWS[:-1] + [(23, 7, 2)],
                                                                           "Stream\\StrmArea.dat")(m)),
                                "There are not enough data columns in stream surface area file"),
    "supply_adjustment_file_missing": (lambda m: _edit(m.main, r"^(\s*)SupplyAdjust\.dat(\s+/\s*9:)", r"\g<1>\2"),
                                       "Supply adjustment specifications file must be specified when"),
    "node_budget_unknown_node": (lambda m: _edit(_main(m), r"^(\s*)19(\s*)$", r"\g<1>99\2"),
                                 "Stream node ID 99 listed for stream node budget printing is not in the model!"),
    "node_budget_node_repeated": (lambda m: _edit(_main(m), r"^(\s*)19(\s*)$", r"\g<1>8\2"),
                                  "Some stream node numbers listed for stream node budget print-out are repeated!"),
    "hydrograph_unknown_node": (lambda m: _edit(_main(m), r"^(\s*)23(\s+StrmHyd_23)", r"\g<1>99\2"),
                                "Stream node ID 99 listed for hydrograph printing is not in the model!"),
    "diversion_to_unknown_element": (
        lambda m: _edit(m.sim / "Stream" / "DiverSpecs.dat", r"^(\s*5(?:\s+\S+){9}\s+)6(\s+)1(\s)", r"\g<1>2\g<2>9999\3"),
        "Element 9999 that receives water from diversion 5 is not in the model!"),
    "element_group_repeated": (
        lambda m: (_edit(m.sim / "Stream" / "DiverSpecs.dat", r"^(\s*)1(\s+/ NGRP)", r"\g<1>2\2"),
                   _edit(m.sim / "Stream" / "DiverSpecs.dat", r"^(\s*)300(\s*)$", r"\g<1>300\n     1     1     211\n")),
        "Element group ID 1 for diversion destinations is specified more than once!"),
    "recharge_zone_diversion_repeated": (
        lambda m: _edit(m.sim / "Stream" / "DiverSpecs.dat", r"^(\s*)2(\s+1\s+191\s+1\.0)", r"\g<1>1\2"),
        "Diversion ID 1 is used more than once for recharge zone description!"),
    "bypass_rating_table_from_outside": (
        lambda m: _edit(m.sim / "Stream" / "BypassSpecs.dat", r"^(\s*2\s+)17(\s+1\s+22\s+-4)", r"\g<1>0\2"),
        "outside the model area, cannot be specifed!"),
    "bypass_one_rating_point": (
        lambda m: _edit(m.sim / "Stream" / "BypassSpecs.dat", r"^(\s*2\s+17\s+1\s+22\s+)-4", r"\g<1>-1"),
        "There should be at least 2 rating table points for bypass 2!"),
    "bypass_into_upstream_reach": (
        lambda m: _edit(m.sim / "Stream" / "BypassSpecs.dat", r"^(\s*2\s+17\s+1\s+)22(\s+-4)", r"\g<1>13\2"),
        "Exporting stream node for by-pass 2 must be upstream from the receiving node!"),
}


@pytest.mark.parametrize("case", sorted(OTHER_CASES))
def test_stream_simulation_input(inputs, case):
    """Stream evaporation at an unknown node or given twice, from an ET column
    or an area column beyond their files or an area column without a file; a
    hydrograph at an unknown node; a diversion to an unknown element; an element
    group ID used twice; a recharge zone given twice for a diversion; a rating
    table bypass from outside the model, of one point, or into a reach upstream
    of its own each stop the run."""
    edit, phrase = OTHER_CASES[case]
    m = inputs.model(case)
    edit(m)
    inputs.library_fatal(m, phrase)


def test_empty_element_group(inputs):
    """An element group with no elements can't receive a diversion."""
    m = inputs.model("element_group_empty")
    path = m.sim / "Stream" / "DiverSpecs.dat"
    lines = h._read(path)
    i = next(i for i in h._data_lines(lines) if re.match(r"^\s*1\s+50\s+211\s*$", lines[i]))
    lines[i:i + 50] = ["     1           0\n"]
    h._write(path, lines)
    inputs.library_fatal(m, "Element group 1 as destination for diversion 5 has no elements listed!")


# ----------------------------------------------------------------------
# stream bed reaching the bottom of the top aquifer layer, every version
# ----------------------------------------------------------------------
def _bed_at_layer_bottom(m, version, node=23):
    """Stream node ``node``'s bottom elevation set to the bottom of the top aquifer
    layer at its gw node (allowed: not below it), with the stream and aquifer
    disconnecting at the bottom of the stream bed (INTRCTYPE 2). Returns the gw node."""
    _, gw = stream.reaches(m)
    ids, _, _, bots = m.strata()
    bottom = repr(float(bots[0][list(ids).index(gw[node])]))
    if version == "5.0":
        _v50_cross_section(m, node, 1, bottom)
    else:
        _rating_row(m, node, 0, 1, bottom)
    stream.set_interaction_type(m, 2)
    return gw[node]


@pytest.mark.parametrize("version", ALL)
def test_bed_thinned_to_nothing(inputs, version):
    """With INTRCTYPE 2 a stream bed reaching below the top aquifer layer is thinned
    to the layer bottom (Class_StrmGWConnector_v4*/v50 CompileConductance); when
    the stream bottom is the layer bottom nothing is left of it, and the run stops."""
    m = _model(inputs, "bed_thinned_to_nothing", version)
    gw_node = _bed_at_layer_bottom(m, version)
    inputs.library_fatal(m, f"Stream bed thickness at stream node 23 and GW node {gw_node} is less than or equal "
                            "to zero!")
