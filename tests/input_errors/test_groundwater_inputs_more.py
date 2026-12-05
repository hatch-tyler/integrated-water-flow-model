"""More groundwater input errors (Simulation/GW/*.dat), beyond
test_groundwater_inputs.py: the boundary condition types the SampleModel does
not use (Class_LayerBC.f90, Class_AppBC.f90), aquifer parameter time units,
factors, node-by-node input and overwrite file (Class_AppGW.f90
ReadAquiferParameters, ProcessAquiferParameters, OverwriteParameters),
groundwater return flow destinations (ReadGWReturnFlowDestinations), output
files that must be text files, face flow print-out (GWHydrograph.f90), element
pumping and wells (Class_ElementPumping.f90, Class_Well.f90), the pumping main
file and the heads pumping is split with (Package_AppPumping.f90,
PumpDistribution/), tile drains and subsurface irrigation
(Package_AppTileDrain.f90, TileDrainHydrograph.f90) and subsidence
(Class_AppSubsidence_v40.f90, v50).

Each case edits a copy of the SampleModel; loading or running it through the
library must stop with a fatal message naming the problem.
"""
import re

import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import groundwater as gw

GW_MAIN = ("GW", "GW_MAIN.dat")
TILE = ("GW", "TileDrain.dat")
PUMP_MAIN = ("GW", "Pump_MAIN.dat")
ELEM_PUMP = ("GW", "ElemPump.dat")
SUBS = ("GW", "Subsidence.dat")


def _p(m, parts):
    return m.sim.joinpath(*parts)


def edit(path, pattern, repl, count=1):
    """re.sub(pattern, repl) on each non-comment line of ``path``; exactly
    ``count`` lines must change (as input_errors/conftest.py edit)."""
    lines = h._read(path)
    pat = re.compile(pattern)
    changed = 0
    for i, line in enumerate(lines):
        if h._is_comment(line):
            continue
        new = pat.sub(repl, line, count=1)
        if new != line:
            lines[i] = new
            changed += 1
    if changed != count:
        raise ValueError(f"{path}: pattern {pattern!r} changed {changed} lines, expected {count}")
    h._write(path, lines)


def _edit(parts, pattern, repl, count=1):
    """A setup that applies one edit."""
    return lambda m: edit(_p(m, parts), pattern, repl, count)


def _seq(*setups):
    def setup(m):
        for s in setups:
            s(m)
    return setup


def _set_fields(path, key, n_fields, changes):
    """Set fields of the data line whose first field is ``key`` and that has
    ``n_fields`` fields: changes {field index: text}."""
    lines = h._read(path)
    hits = [i for i, l in enumerate(lines) if not h._is_comment(l) and l.split()[:1] == [str(key)]
            and len(l.split()) == n_fields]
    assert len(hits) == 1, (path, key, n_fields, hits)
    f = lines[hits[0]].split()
    for k, v in changes.items():
        f[k] = str(v)
    lines[hits[0]] = "    " + "   ".join(f) + "\n"
    h._write(path, lines)


# ----------------------------------------------------------------------
# boundary conditions
# ----------------------------------------------------------------------
def _spec_flow(rows, tunit="1day"):
    return lambda m: gw.add_specified_flow_bc(m, rows, tunit=tunit)


def _ghb(rows, tunitc="1day"):
    return lambda m: gw.add_general_head_bc(m, rows, tunitc=tunitc)


def _cghb(rows, tunitvl="1day", tunitc="1day"):
    return lambda m: gw.add_constrained_general_head_bc(m, rows, tunitvl=tunitvl, tunitc=tunitc)


CGHB_ROW = (5, 1, 0, 300.0, 1.0, 250.0, 0, 1000.0)


def _no_ts_bc_file(m):
    gw.set_entry(m.sim / gw.BC_MAIN, "TSBCFL", "")


def _ts_column_as_flow(m):
    """A specified flow at node 5 reading column 1, which the east edge's
    specified heads read too."""
    gw.add_specified_flow_bc(m, [(5, 1, 1, 0.0)])


def _bc_print_one_field(m):
    edit(m.sim / gw.BC_MAIN, r"^(\s*)1(\s+)1(\s+)1(\s+)BCFlow1.*$", r"\g<1>1")


def _bc_print_dss(m):
    gw.set_entry(m.sim / gw.BC_MAIN, "BHYDOUTFL", r"..\Results\BoundaryFlow.dss")


# ----------------------------------------------------------------------
# aquifer parameters
# ----------------------------------------------------------------------
def _gw_tag(tag, value):
    return _edit(GW_MAIN, r"^(\s*)\S+(\s+/\s*" + tag + r"\b)", r"\g<1>" + value + r"\2")


def _node_by_node(first_node=1, second_node=2, first_values="50.0   1.0   0.25   0.2   1.0",
                  first_values_layer2="50.0   1.0   0.25   0.2   1.0"):
    """NGROUP 0 with every node listed (Kh 50, Ss 1, Sy 0.25, aquitard Kv 0.2, Kv 1;
    the factors as given); the first two node IDs as ``first_node``, ``second_node``
    and the first node's layer 1 and 2 values ``first_values``, ``first_values_layer2``."""
    def setup(m):
        path = _p(m, GW_MAIN)
        lines = h._read(path)
        data = [i for i, l in enumerate(lines) if l.strip() and not h._is_comment(l)]
        i_group = next(i for i in data if re.search(r"/\s*NGROUP\b", lines[i]))
        i_tunitl = next(i for i in data if re.search(r"/\s*TUNITL\b", lines[i]))
        i_nebk = next(i for i in data if re.search(r"/\s*NEBK\b", lines[i]))
        lines[i_group] = "     0                          / NGROUP\n"
        ids, _, _ = m.nodes()
        ids = [int(n) for n in ids]
        ids[0], ids[1] = first_node, second_node
        rows = []
        for k, n in enumerate(ids):
            rows.append(f"  {n:5d}   " + (first_values if k == 0 else "50.0   1.0   0.25   0.2   1.0") + "\n")
            rows.append("          " + (first_values_layer2 if k == 0 else "50.0   1.0   0.25   0.2   1.0") + "\n")
        keep = [l for j, l in enumerate(lines[i_tunitl + 1:i_nebk], start=i_tunitl + 1) if j not in data]
        h._write(path, lines[:i_tunitl + 1] + keep + rows + lines[i_nebk:])
    return setup


def _overwrite_file(tunits=("1day", "1day", "1day"), layer=1, subsidence=True):
    """An aquifer parameter overwrite file setting Kh at node 10 (in ``layer``);
    rows have the two subsidence parameters only if ``subsidence``."""
    n_factors = 7
    def setup(m):
        cols = 9 if subsidence else 7
        row = ["10", str(layer), "40.0"] + ["-1"] * (cols - 3)
        text = ["    1                          / NWRITE\n",
                "   " + "   ".join(["1.0"] * n_factors) + "\n",
                f"    {tunits[0]}                      / TUNITKH\n",
                f"    {tunits[1]}                      / TUNITV\n",
                f"    {tunits[2]}                      / TUNITL\n",
                "   " + "   ".join(row) + "\n"]
        h._write(m.sim / "GW" / "Overwrite.dat", text)
        gw.set_entry(_p(m, GW_MAIN), "OVRWRTFL", r"GW\Overwrite.dat")
    return setup


def _return_flow(rows):
    """IFLAGRF 1 with destination rows (node, type, destination) for every node:
    ``rows`` replaces the first ones."""
    def setup(m):
        path = _p(m, GW_MAIN)
        lines = h._read(path)
        i_flag = next(i for i, l in enumerate(lines) if not h._is_comment(l) and "/ IFLAGRF" in l)
        lines[i_flag] = lines[i_flag].replace("0", "1", 1)
        ids, _, _ = m.nodes()
        dest = [(int(n), 0, 0) for n in ids]
        dest[:len(rows)] = rows
        lines[i_flag + 1:i_flag + 1] = [f"   {n}   {t}   {d}\n" for n, t, d in dest]
        h._write(path, lines)
    return setup


def _remove_subsidence(m):
    gw.set_entry(_p(m, GW_MAIN), "SUBSFL", "")


# ----------------------------------------------------------------------
# outputs
# ----------------------------------------------------------------------
def _gw_output(tag, name):
    return lambda m: gw.set_entry(_p(m, GW_MAIN), tag, "..\\Results\\" + name)


def _face_flow_rows(rows):
    def setup(m):
        path = _p(m, GW_MAIN)
        lines = h._read(path)
        idx = [i for i, l in enumerate(lines) if not h._is_comment(l) and re.search(r"FaceFlow\d", l)]
        assert len(idx) == 3, idx
        for i, r in zip(idx, rows):
            lines[i] = r + "\n"
        h._write(path, lines)
    return setup


# ----------------------------------------------------------------------
# pumping
# ----------------------------------------------------------------------
def _elem_pump(element, changes, groups=None):
    """Change fields of the element pump at ``element`` (ElemPump.dat rows have
    12 fields with two layers); ``groups`` replaces the element groups."""
    def setup(m):
        def edit(f):
            if int(f[0]) == element:
                for k, v in changes.items():
                    f[k] = str(v)
            return f
        gw.edit_elem_pumps(m, edit, groups)
    return setup


def _elem_groups(rows):
    """Replace the element pumping file's NGRP 0 by len(rows) groups: ``rows`` text."""
    def setup(m):
        path = _p(m, ELEM_PUMP)
        lines = h._read(path)
        i = next(i for i, l in enumerate(lines) if not h._is_comment(l) and "/ NGRP" in l)
        h._write(path, lines[:i] + [f"    {len(rows)}    / NGRP\n"] + [r + "\n" for r in rows] + lines[i + 1:])
    return setup


def _wells(changes1=None, changes2=None, groups=None):
    """Element pumps as wells (IDs = element IDs); changes1 {well: {field: value}}
    of the location rows (ID X Y RWELL PERFT PERFB), changes2 of the pumping rows
    (ID ICOLWL FRACWL IOPTWL TYPDSTWL DSTWL ICFIRIGWL ICADJWL ICWLMAX FWLMAX);
    ``groups`` text lines replacing the element groups (NGRP ...)."""
    def setup(m):
        gw.elem_pumps_to_wells(m)
        path = m.sim / gw.WELLS
        for w, ch in (changes1 or {}).items():
            _set_fields(path, w, 6, ch)
        for w, ch in (changes2 or {}).items():
            _set_fields(path, w, 10, ch)
        if groups is not None:
            lines = h._read(path)
            i = next(i for i, l in enumerate(lines) if not h._is_comment(l) and "/ NGRP" in l)
            h._write(path, lines[:i] + [g + "\n" for g in groups])
    return setup


def _pump_main(tag, value):
    return lambda m: gw.set_entry(_p(m, PUMP_MAIN), tag, value)


def _pump_dist_file(version=1, nodes=441, layers=2, steps=(1,), stamps=None):
    """PUMPDIST 2 with a heads file of the given header and records (flag 0)."""
    def setup(m):
        stamps_ = stamps or gw.daily_dates("10/01/1990", len(steps))
        with open(m.sim / "PumpDistIn.bin", "wb") as f:
            np.array([version, nodes, layers], dtype=np.int32).tofile(f)
            for step, stamp in zip(steps, stamps_):
                np.array([step], dtype=np.int32).tofile(f)
                f.write(stamp.ljust(16)[:16].encode("ascii"))
                np.array([0], dtype=np.int32).tofile(f)
        gw.set_pump_dist(m, 2, "PumpDistIn.bin")
    return setup


# ----------------------------------------------------------------------
# tile drains and subsurface irrigation
# ----------------------------------------------------------------------
def _subsurface_irrigation(rows, hydrographs=()):
    """NSI rows (ID node elevation conductance), and extra hydrograph rows
    (ID type name) after the six tile drain hydrographs."""
    def setup(m):
        path = _p(m, TILE)
        lines = h._read(path)
        i_nsi = next(i for i, l in enumerate(lines) if not h._is_comment(l) and re.search(r"/\s*NSI\b", l))
        i_tunitsi = next(i for i, l in enumerate(lines) if not h._is_comment(l) and re.search(r"/\s*TUNITSI\b", l))
        i_nout = next(i for i, l in enumerate(lines) if not h._is_comment(l) and re.search(r"/\s*NOUTTD\b", l))
        n_hyd = int(lines[i_nout].split()[0]) + len(hydrographs)
        lines[i_nout] = f"    {n_hyd}                       / NOUTTD\n"
        lines += [f"    {r}\n" for r in hydrographs]
        lines[i_nsi] = f"    {len(rows)}                       / NSI\n"
        lines[i_tunitsi + 1:i_tunitsi + 1] = [f"    {r}\n" for r in rows]
        h._write(path, lines)
    return setup


def _tile_hydrograph(old, new):
    return _edit(TILE, r"^\s*" + old + r"\s*$", "    " + new + "\n")


# ----------------------------------------------------------------------
# subsidence
# ----------------------------------------------------------------------
def _subsidence_ic(rows, version="4.0"):
    """INISUBFL: an initial conditions file with ``rows`` (text) after the factor;
    v5.0: the main file rewritten as v5.0 first."""
    def setup(m):
        if version == "5.0":
            gw.convert_subsidence(m, "5.0", interbed_dz="1.0", kv="1.0", neq="1.0")
        h._write(m.sim / "GW" / "SubsIC.dat", ["    1.0     / FACT\n"] + [f"    {r}\n" for r in rows])
        gw.set_entry(_p(m, SUBS), "INISUBFL", r"GW\SubsIC.dat")
    return setup


def _ic_rows(first, second, n=441, values="10.0  10.0  99999.0  99999.0"):
    ids = [first, second] + list(range(3, n + 1))
    return [f"{i}   {values}" for i in ids]


def _subsidence_params(node, version="4.0"):
    """The parametric grid of the subsidence file replaced by every node listed
    (NGROUP 0), the first as ``node``."""
    def setup(m):
        if version == "5.0":
            gw.convert_subsidence(m, "5.0", interbed_dz="1.0", kv="1.0", neq="1.0")
        path = _p(m, SUBS)
        lines = h._read(path)
        data = [i for i, l in enumerate(lines) if l.strip() and not h._is_comment(l)]
        i_group = next(i for i in data if re.search(r"/\s*NGROUP\b", lines[i]))
        i_fact = next(i for i in data if i > i_group)
        i_end = max(i for i in data if i > i_fact and "/" not in lines[i])
        vals = "5.0   5.0   10.0   2.0   99999.0" + ("   1.0   1.0" if version == "5.0" else "")
        rows = []
        for n in range(1, 442):
            rows.append(f"  {node if n == 1 else n:5d}   {vals}\n")
            rows.append(f"         {vals}\n")
        lines[i_group] = "     0                          / NGROUP\n"
        h._write(path, lines[:i_fact + 1] + rows + lines[i_end + 1:])
    return setup


def _interbed_heads(rows):
    """Subsidence v5.0 with initial interbed heads (FACT and rows) at the end."""
    def setup(m):
        gw.convert_subsidence(m, "5.0", interbed_dz="1.0", kv="1.0", neq="1.0")
        path = _p(m, SUBS)
        lines = h._read(path)
        h._write(path, lines + ["    1.0     / FACTHEAD\n"] + [f"    {r}\n" for r in rows])
    return setup


# (setup, phrase of the fatal message)
CASES = {
    # --- boundary conditions ---
    "spec_flow_time_unit": (_spec_flow([(5, 1, 0, 0.0)], tunit="1fort"),
                            "1fort in Specified Flow Boundary Conditions File is not a recognized time unit!"),
    "spec_flow_unknown_node": (_spec_flow([(9999, 1, 0, 0.0)]),
                               "Node number 9999 listed in groundwater specified flow boundary condition file is not in the model."),
    "spec_flow_layer": (_spec_flow([(5, 3, 0, 0.0)]),
                        "Layer number 3 listed in groundwater specified flow boundary condition file is out of range."),
    "ghb_time_unit": (_ghb([(5, 1, 0, 300.0, 1.0)], tunitc="1fort"),
                      "1fort in General Head Boundary Conditions File is not a recognized time unit!"),
    "ghb_unknown_node": (_ghb([(9999, 1, 0, 300.0, 1.0)]),
                         "Node number 9999 listed in groundwater general head boundary condition file is not in the model."),
    "ghb_layer": (_ghb([(5, 0, 0, 300.0, 1.0)]),
                  "Layer number 0 listed in groundwater general head boundary condition file is out of range."),
    "cghb_flow_time_unit": (_cghb([CGHB_ROW], tunitvl="1fort"),
                            "1fort in Constrained General Head Boundary Conditions File is not a recognized time unit!"),
    "cghb_conductance_time_unit": (_cghb([CGHB_ROW], tunitc="2fort"),
                                   "2fort in Constrained General Head Boundary Conditions File is not a recognized time unit!"),
    "cghb_unknown_node": (_cghb([(9999,) + CGHB_ROW[1:]]),
                          "Node number 9999 listed in groundwater constrained general head boundary condition file is not in the model."),
    "cghb_layer": (_cghb([(5, 3) + CGHB_ROW[2:]]),
                   "Layer number 3 listed in groundwater constrained general head boundary condition file is out of range."),
    "ts_bc_file_missing": (_no_ts_bc_file,
                           "Time Series Boundary Conditions Data File must be specified when one or more time series "
                           "boundary condition data columns are referred!"),
    "ts_column_flow_and_head": (_ts_column_as_flow,
                                "Time series boundary condition column 1 is being used as both flow and head boundary conditions!"),
    "bc_print_entry": (_bc_print_one_field,
                       "Error in data entry for boundary node flow hydrograph specification 1!"),
    # --- aquifer parameters ---
    "kh_time_unit": (_gw_tag("TUNITKH", "1fort"),
                     "Time unit for aquifer horizontal hydraulic conductivity is not valid!"),
    "aquitard_kv_time_unit": (_gw_tag("TUNITV", "1fort"),
                              "Time unit for aquitard vertical conductivity is not valid!"),
    "kv_time_unit": (_gw_tag("TUNITL", "1fort"),
                     "Time unit for aquifer vertical hydraulic conductivity is not valid!"),
    "negative_specific_storage": (_node_by_node(first_values_layer2="50.0   -1.0   0.25   0.2   1.0"),
                                  "Specific storage is less than zero at node 1, layer 2"),
    "negative_specific_yield": (_node_by_node(first_values="50.0   1.0   -0.25   0.2   1.0"),
                                "Specific yield is less than zero at node 1, layer 1"),
    "negative_vertical_leakage": (_node_by_node(first_values_layer2="50.0   1.0   0.25   -0.2   1.0"),
                                  "Vertical leakage is less than zero at node 1, layer 2"),
    "node_by_node_unknown_node": (_node_by_node(first_node=9999),
                                  "Groundwater node ID 9999 listed for aquifer parameters is not in the model!"),
    "node_by_node_node_repeated": (_node_by_node(second_node=1),
                                   "Groundwater node ID 1 is listed more than once for aquifer parameter entry!"),
    "overwrite_kh_time_unit": (_overwrite_file(tunits=("1fort", "1day", "1day")),
                               "Time unit for aquifer horizontal hydraulic conductivity in over-write file is not valid!"),
    "overwrite_aquitard_time_unit": (_overwrite_file(tunits=("1day", "1fort", "1day")),
                                     "Time unit for aquitard vertical conductivity in over-write file is not valid!"),
    "overwrite_kv_time_unit": (_overwrite_file(tunits=("1day", "1day", "1fort")),
                               "Time unit for aquifer vertical hydraulic conductivity in over-write file is not valid!"),
    "overwrite_layer": (_overwrite_file(layer=3),
                        "Layer 3 listed for aquifer parameter overwrite at node 10 is out of range!"),
    "overwrite_layer_without_subsidence": (_seq(_remove_subsidence, _overwrite_file(layer=0, subsidence=False)),
                                           "Layer 0 listed for aquifer parameter overwrite at node 10 is out of range!"),
    # --- groundwater return flow ---
    "return_flow_unknown_node": (_return_flow([(9999, 0, 0)]),
                                 "Node ID 9999 listed for groundwater return flow destination data is not modeled!"),
    "return_flow_node_repeated": (_return_flow([(1, 0, 0), (1, 0, 0)]),
                                  "Node 1 is listed more than once for groundwater return flow destination data!"),
    "return_flow_destination_type": (_return_flow([(1, 4, 1)]),
                                     "Groundwater flow destination type for node 1 is not accepted!"),
    "return_flow_unknown_stream_node": (_return_flow([(1, 1, 99)]),
                                        "Stream node number 99 listed for groundwater node 1 as groundwater return flow "
                                        "destination is not in the model!"),
    "return_flow_unknown_lake": (_return_flow([(1, 3, 2)]),
                                 "Lake number 2 listed for groundwater node 1 as groundwater return flow destination "
                                 "is not in the model!"),
    # --- output files ---
    "final_heads_not_text": (_gw_output("FNGWFL", "FinalGWHeads.hdf"),
                             "End-of-simulation groundwater heads output file must be a text file!"),
    "cell_velocities_not_text": (_gw_output("VELOUTFL", "GWVelocities.hdf"),
                                 "for cell groundwater velocities must be a text file!"),
    "face_flow_entry": (_face_flow_rows(["    1       1          89", "    2   1   91   90   FaceFlow2",
                                         "    3   2   91   90   FaceFlow3"]),
                        "Error in data entry for face flow hydrograph specification 1!"),
    "face_flow_not_sequential": (_face_flow_rows(["    1   1   89   90   FaceFlow1", "    3   1   91   90   FaceFlow2",
                                                  "    2   2   91   90   FaceFlow3"]),
                                 "Face flow hydrograph print-out specifications must be entered sequentially. "
                                 "Expected hydrograph ID = 2 Entered hydrograph ID = 3"),
    "final_subsidence_not_text": (lambda m: gw.set_entry(_p(m, SUBS), "FNSUBFL", r"..\Results\FinalSubs.hdf"),
                                  "End-of-simulation subsidence output file must be a text file!"),
    "final_subsidence_v50_not_text": (_seq(lambda m: gw.convert_subsidence(m, "5.0", interbed_dz="1.0", kv="1.0", neq="1.0"),
                                           lambda m: gw.set_entry(_p(m, SUBS), "FNSUBFL", r"..\Results\FinalSubs.hdf")),
                                      "End-of-simulation subsidence output file must be a text file!"),
    # --- element pumping ---
    "elem_pump_irig_frac_column_zero": (_elem_pump(73, {8: 0}),
                                        "Irrigation fraction column number for element pumping at element 73 must be "
                                        "larger than zero when pumping is delivered within the model domain!"),
    "elem_pump_unknown_destination_element": (_elem_pump(73, {6: 2, 7: 9999}),
                                              "Destination element 9999 listed for pumping at element 73 is not in the model!"),
    "elem_pump_group_repeated": (_edit(ELEM_PUMP, r"^(\s*)0(\s+/\s*NGRP.*)$",
                                       r"\g<1>2\2\n    1   1   5\n    1   1   6"),
                                 "Element group ID 1 for element pumping destinations is specified more than once!"),
    "elem_pump_group_unknown_element": (_elem_pump(73, {6: 6, 7: 1}, {1: [5, 9999]}),
                                        "One or more elements listed in element group ID 1 listed for element pumping "
                                        "destination are not in the model!"),
    "elem_pump_group_undefined": (_elem_pump(73, {6: 6, 7: 2}, {1: [5, 6]}),
                                  "Element group number 2 to which pumping from element 73 is delivered is not defined!"),
    "elem_pump_group_empty": (_seq(_elem_pump(73, {6: 6, 7: 1}),
                                   _elem_groups(["    1   0   0"])),
                              "Element group 1 as destination for pumping from element 73 has no elements listed!"),
    # --- wells ---
    "well_id_repeated": (_wells({193: {0: 73}}), "Well ID 73 is assigned to more than one well!"),
    "well_unknown_in_pumping_rows": (_wells(changes2={193: {0: 9999}}),
                                     "Well ID 9999 listed for well pumping characteristics is not recognized!"),
    "well_repeated_in_pumping_rows": (_wells(changes2={193: {0: 73}}),
                                      "Well ID 73 specified for well pumping characteristics is listed more than once!"),
    "well_irig_frac_column_zero": (_wells(changes2={73: {6: 0}}),
                                   "Irrigation fraction column number for well ID 73 must be larger than zero"),
    "well_distribution_option": (_wells(changes2={73: {3: 7}}),
                                 "Pumping distribution option (IOPTWL) for well ID 73 is not recognized!"),
    "well_destination_type": (_wells(changes2={73: {4: 9}}), "Destination type for well ID 73 is not recognized!"),
    "well_unknown_destination_element": (_wells(changes2={73: {4: 2, 5: 9999}}),
                                         "Destination element 9999 listed for well 73 is not in the model!"),
    "well_unknown_destination_subregion": (_wells(changes2={73: {4: 4, 5: 9}}),
                                           "Destination subregion 9 listed for well 73 is not in the model!"),
    "well_group_repeated": (_wells(groups=["    2    / NGRP", "    1   1   5", "    1   1   6"]),
                            "Element group ID 1 for well pumping destinations is specified more than once!"),
    "well_group_unknown_element": (_wells(changes2={73: {4: 6, 5: 1}},
                                          groups=["    1    / NGRP", "    1   2   5", "        9999"]),
                                   "One or more elements listed in element group ID 1 listed for well pumping "
                                   "destination are not in the model!"),
    "well_group_undefined": (_wells(changes2={73: {4: 6, 5: 2}}, groups=["    1    / NGRP", "    1   1   5"]),
                             "Element group number 2 to which well ID 73 is delivered is not defined!"),
    "well_group_empty": (_wells(changes2={73: {4: 6, 5: 1}}, groups=["    1    / NGRP", "    1   0"]),
                         "Element group 1 as destination for well pumping 73 has no elements listed!"),
    "well_group_unreadable": (_wells(changes2={73: {4: 6, 5: 1}}, groups=["    1    / NGRP", "    1   2"]),
                              "Error in reading the element group data for well pumping destinations: 1 2"),
    "elem_pump_group_unreadable": (_seq(_elem_pump(73, {6: 6, 7: 1}),
                                        _elem_groups(["    1   2"])),
                                   "Error in reading the element group data for element pumping destinations: 1 2"),
    "well_screen_top_above_ground": (_wells({73: {4: "2000.0", 5: "100.0"}}),
                                     "Top elevation of screen for well 73 is not in the vertical extend of the aquifer!"),
    "well_screen_bottom_below_aquifer": (_wells({73: {4: "100.0", 5: "-2000.0"}}),
                                         "Bottom elevation of screen for well 73 is not in the vertical extend of the aquifer!"),
    # --- pumping main file, pumping data, heads to split pumping with ---
    "pumping_factor_negative": (_edit(("GW", "TSPumping.dat"), r"^(\s*)43560000\.0(\s+/\s*FACTPUMP)", r"\g<1>-43560000.0\2"),
                                "To avoid confusion, conversion factor in the timeseries pumping rate file cannot be less than zero!"),
    "elem_pumping_without_data_file": (_pump_main("PUMPFL", ""),
                                       "Time series pumping data must be specified when element pumping refers to a column in this file!"),
    "well_pumping_without_data_file": (_seq(_wells(), _pump_main("PUMPFL", "")),
                                       "Time series pumping data must be specified when well pumping refers to a column in this file!"),
    "pump_dist_unreadable": (lambda m: gw.set_pump_dist(m, "two"),
                             "Error in reading the option for the heads to split pumping with (PUMPDIST)!"),
    "pump_dist_option": (lambda m: gw.set_pump_dist(m, 7),
                         "Option 7 for the heads to split pumping with (PUMPDIST) is not recognized!"),
    "pump_dist_file_missing": (lambda m: gw.set_pump_dist(m, 2),
                               "Pumping distribution heads file (PUMPDISTFL) must be specified when pumping is split "
                               "with recorded heads!"),
    "pump_dist_file_version": (_pump_dist_file(version=2),
                               "Pumping distribution heads file has format version 2; this program reads version 1!"),
    "pump_dist_file_shape": (_pump_dist_file(nodes=440, layers=3),
                             "Pumping distribution heads file is for a model with 440 nodes and 3 layers; "
                             "this model has 441 nodes and 2 layers!"),
    "pump_dist_file_too_short": (_pump_dist_file(steps=(1,)),
                                 "Pumping distribution heads file has no record for time step 2!"),
    "pump_dist_file_wrong_step": (_pump_dist_file(steps=(2,), stamps=["10/02/1990_24:00"]),
                                  "The next record in the pumping distribution heads file is for time step 2 "
                                  "(10/02/1990_24:00); the simulation is at time step 1 (10/01/1990_24:00)!"),
    # --- tile drains, subsurface irrigation ---
    "tile_drain_above_ground": (_edit(TILE, r"^(\s*1\s+6\s+)280\.0", r"\g<1>5000.0"),
                                "Tile drain 1 cannot be assigned a valid aquifer layer! Check its elevation."),
    "subirig_unknown_node": (_subsurface_irrigation(["1   9999   280.0   20000.0"]),
                             "Groundwater node 9999 listed for subsurface irrigation ID 1 is not in the model!"),
    "subirig_id_repeated": (_subsurface_irrigation(["1   100   280.0   20000.0", "1   101   280.0   20000.0"]),
                            "Subsurface irrigation ID number 1 is used more than once!"),
    "tile_hydrograph_unreadable": (_tile_hydrograph(r"1\s+1\s+TDHyd_1", "one   1   TDHyd_1"),
                                   "Error in reading tile drain/subsurface irrigation hydrograph data for hydrograph ID 1!"),
    "tile_hydrograph_type": (_tile_hydrograph(r"1\s+1\s+TDHyd_1", "1   3   TDHyd_1"),
                             "Hydrograph type for tile drain/subsurface irrigation hydrograph printing is not recognized!"),
    "tile_hydrograph_unknown_drain": (_tile_hydrograph(r"1\s+1\s+TDHyd_1", "99   1   TDHyd_1"),
                                      "Tile drain ID 99 listed for hydrograph printing is not simulated!"),
    "subirig_hydrograph_unknown": (_subsurface_irrigation(["1   100   280.0   20000.0"], ["5   2   SI_5"]),
                                   "Subsurface irrigation ID 5 listed for hydrograph printing is not simulated!"),
    # --- subsidence ---
    "subsidence_version": (_edit(SUBS, r"^#4\.0", "#4.5"), "Subsidence Component version number is not recognized (4.5)!"),
    "subsidence_ic_unknown_node": (_subsidence_ic(_ic_rows(9999, 2)),
                                   "Groundwater node ID 9999 listed for subsidence initial conditions is not in the model!"),
    "subsidence_ic_node_repeated": (_subsidence_ic(_ic_rows(1, 1)),
                                    "Groundwater node ID 1 is listed more than once for subsidence initial conditions definitions!"),
    "subsidence_v50_ic_unknown_node": (_subsidence_ic(_ic_rows(9999, 2), "5.0"),
                                       "Groundwater node ID 9999 listed for subsidence initial conditions is not in the model!"),
    "subsidence_v50_ic_node_repeated": (_subsidence_ic(_ic_rows(1, 1), "5.0"),
                                        "Groundwater node ID 1 is listed more than once for subsidence initial conditions definitions!"),
    "subsidence_params_unknown_node": (_subsidence_params(9999),
                                       "Groundwater node ID 9999 listed for subsidence parameters is not in the model!"),
    "subsidence_params_node_repeated": (_subsidence_params(2),
                                        "Groundwater node ID 2 is listed more than once for subsidence parameter definition!"),
    "subsidence_v50_params_unknown_node": (_subsidence_params(9999, "5.0"),
                                           "Groundwater node ID 9999 listed for subsidence parameters is not in the model!"),
    "subsidence_v50_params_node_repeated": (_subsidence_params(2, "5.0"),
                                            "Groundwater node ID 2 is listed more than once for subsidence parameter definition!"),
    "interbed_heads_unknown_node": (_interbed_heads([f"{9999 if n == 1 else n}   280.0   280.0" for n in range(1, 442)]),
                                    "Groundwater node ID 9999 listed for initial interbed heads (for subsidence) is not in the model!"),
    "interbed_heads_node_repeated": (_interbed_heads([f"{1 if n == 2 else n}   280.0   280.0" for n in range(1, 442)]),
                                     "Groundwater node ID 1 is listed more than once for initial interbed heads (for subsidence)!"),
}


# ----------------------------------------------------------------------
# inactive nodes: a layer of zero thickness (Strata.dat: ID GSE W1 L1 W2 L2)
# ----------------------------------------------------------------------
def _inactive(nodes, layers=(2,)):
    """Zero thickness (aquitard and aquifer) of ``layers`` at ``nodes``."""
    def setup(m):
        path = m.pp / "Strata.dat"
        lines = h._read(path)
        for i, l in enumerate(lines):
            f = l.split()
            if not h._is_comment(l) and len(f) == 6 and "/" not in l and int(f[0]) in nodes:
                for k in layers:
                    f[2 * k], f[2 * k + 1] = "0.0", "0.0"
                lines[i] = "    " + "    ".join(f) + "\n"
        h._write(path, lines)
    return setup


INACTIVE = _inactive([262])
CASES.update({
    "spec_flow_inactive_node": (_seq(INACTIVE, _spec_flow([(262, 2, 0, 0.0)])),
                                "Specified flow boundary node 262 in layer 2 is an inactive node!"),
    "spec_head_inactive_node": (_seq(INACTIVE, lambda m: gw.set_specified_heads(
                                    m, gw.specified_heads(m)[0] + [("262", "2", "0", "250.0")])),
                                "Specified head boundary node 262 in layer 2 is an inactive node!"),
    "ghb_inactive_node": (_seq(INACTIVE, _ghb([(262, 2, 0, 300.0, 1.0)])),
                          "General head boundary node 262 in layer 2 is an inactive node!"),
    "cghb_inactive_node": (_seq(INACTIVE, _cghb([(262, 2) + CGHB_ROW[2:]])),
                           "Constrained general head boundary node 262 in layer 2 is an inactive node!"),
    # element 134 (nodes 140, 141, 161, 162) has pumping and no stream or lake node
    "elem_pump_all_nodes_inactive": (_inactive([140, 141, 161, 162], layers=(1, 2)),
                                     "Above elements for pumping have all their surrounding nodes inactive!"),
    # a node with no active layer under a stream or lake node had its layer
    # looked up as -1 and read out of bounds (a crash with one OpenMP thread)
    "strm_node_no_active_layer": (_inactive([97], layers=(1, 2)),
                                  "for stream node 19 has no active aquifer layer!"),
    "lake_node_no_active_layer": (_inactive([178], layers=(1, 2)),
                                  "Groundwater node 178 under lake 1 has no active aquifer layer!"),
})


XFAIL = {}


@pytest.mark.parametrize("case", [pytest.param(c, marks=XFAIL[c]) if c in XFAIL else c
                                  for c in sorted(CASES)])
def test_groundwater_input(inputs, case):
    """Unknown nodes, elements, wells, groups and IDs, repeated IDs, layers out
    of range, time units and options that are not recognized, negative
    parameters, output files of the wrong type, pumping data or heads files that
    are missing or do not fit the model, and out-of-sequence print-out
    specifications each stop the run with their message."""
    setup, phrase = CASES[case]
    m = inputs.model(case)
    setup(m)
    inputs.library_fatal(m, phrase)


# ----------------------------------------------------------------------
# parametric grids (ParametricGrid.f90)
# ----------------------------------------------------------------------
def _param_grid(element=(1, 1, 2, 3, 4), node_ids=(1, 2, 3, 4), margin=1000.0, ndp=None, nep=None):
    """Replace the groundwater parametric grid (one node) by four nodes around the
    model area (``margin`` beyond it, in file units before FX) forming one
    element, the SampleModel's parameters at every node. ``element`` is the
    element row (ID and vertices; none if empty), ``node_ids`` the IDs the node
    rows are written with, ``ndp``/``nep`` the counts written (default 4, 1)."""
    def setup(m):
        path = _p(m, GW_MAIN)
        lines = h._read(path)
        data = h._data_lines(lines)
        i_ndp = next(i for i in data if re.search(r"/\s*NDP\b", lines[i]))
        i_nep = next(i for i in data if re.search(r"/\s*NEP\b", lines[i]))
        nodes = [i for i in data if i > i_nep][:2]
        first, second = lines[nodes[0]].split(), lines[nodes[1]].split()
        assert first[0] == "1" and len(first) == 8 and len(second) == 5
        fact = 3.2808
        _, x, y = m.nodes()
        lo_x, hi_x = x.min() / fact - margin, x.max() / fact + margin
        lo_y, hi_y = y.min() / fact - margin, y.max() / fact + margin
        corners = [(lo_x, lo_y), (hi_x, lo_y), (hi_x, hi_y), (lo_x, hi_y)]
        params1, params2 = "   ".join(first[3:]), "   ".join(second)
        rows = []
        for k, (cx, cy) in zip(node_ids, corners):
            rows.append(f"    {k}   {cx:.3f}   {cy:.3f}   {params1}\n")
            rows.append(f"                                   {params2}\n")
        lines[i_ndp] = f"     {4 if ndp is None else ndp}                          / NDP\n"
        lines[i_nep] = f"     {1 if nep is None else nep}                          / NEP\n"
        if element:
            lines[i_nep] += "     " + "     ".join(str(v) for v in element) + "\n"
        lines[nodes[0]] = "".join(rows)
        lines[nodes[1]] = ""
        h._write(path, lines)
    return setup


def _param_nodes_line(text):
    return _edit(GW_MAIN, r"^(\s*)1-441(\s*)$", r"\g<1>" + text + r"\2")


PARAMETRIC = {
    "unknown_node": (_param_nodes_line("1-440 9999"),
                     "Node ID number 9999, listed in parametric grid number 1 for"),
    "unknown_node_in_range": (_param_nodes_line("1-500"),
                              "Node ID number 442, listed in parametric grid number 1 for"),
    "ndp_without_elements": (_param_grid(nep=0, element=()),
                             "NDP in parameteric group 1 should be zero!"),
    "elements_not_sequential": (_param_grid(element=(2, 1, 2, 3, 4)),
                                "Parametric elements should be entered sequentially! Expected element number = 1 "
                                "Entered element number = 2"),
    "nodes_not_sequential": (_param_grid(node_ids=(1, 3, 2, 4)),
                             "Parametric node data should be entered sequentially! Parametric grid = 1 "
                             "Expected node number = 2 Entered node number = 3"),
    "element_not_convex": (_param_grid(element=(1, 1, 3, 2, 4)),
                           "Parametric element 1 in parametric grid 1 is not convex"),
    "node_outside_grid": (_param_grid(margin=-2000.0),
                          "cannot be located in parametric grid number 1 for"),
}


@pytest.mark.parametrize("case", sorted(PARAMETRIC))
def test_parametric_grid_input(inputs, case):
    """The groundwater parametric grid: FE nodes listed that are not in the model
    (alone or in a range), parametric nodes without elements, elements or nodes
    out of sequence, a parametric element that is not convex and an FE node
    outside the parametric grid each stop the run with their message."""
    setup, phrase = PARAMETRIC[case]
    m = inputs.model("param_" + case)
    setup(m)
    inputs.library_fatal(m, phrase)


def test_parametric_node_list_with_commas_and_singles(inputs):
    """The FE nodes of a parametric grid may be listed as ranges and single IDs
    separated by commas or blanks: the model then loads and runs as with 1-441."""
    m = inputs.model("param_list")
    _param_nodes_line("1-219,220 221   222-441")(m)
    m.run()
