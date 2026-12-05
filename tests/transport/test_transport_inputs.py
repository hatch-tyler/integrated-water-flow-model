"""Transport inputs that must stop the run with a fatal message naming the
problem (the pattern of input_errors/): the transport main file, the common
data file and its saved flow files, the aquifer parameter files (porosity,
dispersivity, initial concentration; per layer or per node), the Lagrangian
solute transport file and the particle tracking file.

Several of these were not caught: an unknown solute transport method (a
crash for SLNTYPE 2, which is not implemented), a missing saved head file name
(a crash at the first time step), a transport end before its beginning, a
non-positive FACTCONC, RELSKIP or OUTSKIP, an unknown TRACKTYPE (the run went
on reading a closed file), source elevations outside the domain (the check
tested x), and too few parcels for any to be released (every concentration
NaN). The time stamp messages named the wrong time. A source outside the
model's mesh crashed the run (its number was written into a one-character
message); a negative dispersivity ratio, a saved head file whose unit is not
feet or meters, and a beginning date (BDT) before the simulation's were not
caught.
"""
import numpy as np
import pytest

import iwfm_harness as h
from iwfm_harness import transport as tr

BDT = "09/30/1990_24:00"
END = "10/03/1990_24:00"
DOMAIN = ((*tr.node_xy(10, 10), 0.0), (*tr.node_xy(14, 14), 1000.0))
SOURCE = (*tr.node_xy(12.5, 11.5), 250.0, 100.0, 50.0, BDT, END)
PT_SOURCE = (*tr.node_xy(12.5, 11.5), 50.0, BDT, END)


def solute(m, coupling=1):
    tr.setup_solute(m, end=END, sources=[SOURCE], domain=DOMAIN, numpar=30, coupling=coupling)
    return tr.case_dir(m, 2)


def saved_flow(m):
    """A Case2 run from saved flow, with stand-in saved files that are read only
    at the first time step."""
    d = solute(m, coupling=2)
    res = m.dir / "Results"
    (res / "TecPlotGWVelocities.out").write_text(
        'TITLE="IWFM RESULTS VISUALIZATION"\nVARIABLES="X","Y"\n'
        'TEXT X=35, Y=70, CS=FRAME, T="09/30/1990_24:00", ZN=1\n'
        'ZONE T="10/01/1990_24:00",DATAPACKING=BLOCK\n0.0 0.0\n'
        'TEXT X=35, Y=70, CS=FRAME, T="10/01/1990_24:00", ZN=2\n', encoding="latin-1")
    (res / "GWHeadAll.out").write_text("*  GROUNDWATER HEAD AT ALL NODES\n*  (UNIT=ft.)\n", encoding="latin-1")
    return d


def _head_unit(m, unit):
    """The saved flow stand-in with its heads' unit (header) set to ``unit``."""
    d = saved_flow(m)
    (m.dir / "Results" / "GWHeadAll.out").write_text(f"*  GROUNDWATER HEAD AT ALL NODES\n*  (UNIT={unit})\n",
                                                     encoding="latin-1")
    return d


def _source_outside_mesh(m):
    """Solute transport with its second source in a notch of the mesh, inside the
    transport domain: node 11 (on the southern boundary, column 10) moved 800 m
    north, so the point 400 ft north of its old position is outside the model."""
    solute(m)
    path = m.pp / "NodeXY.dat"
    lines = h._read(path)
    i = next(k for k in h._data_lines(lines) if lines[k].split()[:1] == ["11"])
    toks = lines[i].split()
    lines[i] = f"    11    {toks[1]}    {float(toks[2]) + 800.0}\n"
    h._write(path, lines)
    lower = (tr.X0 + 0.5 * tr.DXE, tr.Y0 + 0.01 * tr.DXE, 0.0)
    tr.set_domain(_solute_file(m), lower, DOMAIN[1])
    x, y = tr.node_xy(10, 0)
    tr.set_sources(_solute_file(m), [SOURCE, (x, y + 400.0) + SOURCE[2:]])


def tracking(m, case=3, coupling=1):
    tr.setup_tracking(m, case, coupling=coupling, end=END, sources=[PT_SOURCE])
    return tr.case_dir(m, case)


def _solute_file(m):
    return tr.case_dir(m, 2) / "LagrangianSoluteTransport.dat"


def _pt_file(m, case=3):
    return tr.case_dir(m, case) / ("ParticleTrackingBackward.dat" if case == 1 else "ParticleTrackingForward.dat")


def _blank(path, tag):
    lines = h._read(path)
    i = tr.tag_line(path, tag)
    lines[i] = f"        / {tag}\n"
    h._write(path, lines)


def _node_table(m, name, ids):
    """Option 2 table of a Case2 parameter file with the given node IDs."""
    tr.write_layer_values(tr.case_dir(m, 2) / name, 2, np.full((len(ids), 2), 0.3), node_ids=ids)


ALL_IDS = list(range(1, 442))

CASES = {
    # transport main file
    "no_method": (lambda m: (solute(m), tr.set_main_file_names(m, 2)),
                  "Neither solute transport nor particle tracking file is defined"),
    "no_common_file": (lambda m: (solute(m), tr.set_main_file_names(m, 2, solute="SoluteTransportMain.dat", common=None)),
                       "Transport common data file is not defined"),
    "fem_method": (lambda m: (solute(m), h.set_tagged_value(tr.case_dir(m, 2) / "SoluteTransportMain.dat", "SLNTYPE", 2)),
                   "Solute transport solution method (SLNTYPE) 2 is not recognized"),
    # common data and aquifer parameters
    "no_porosity_file": (lambda m: _blank(solute(m) / "TransportCommonData.dat", "AQPORFL"),
                         "No aquifer property file name is specified for Porosity"),
    "porosity_unknown_node": (lambda m: (solute(m), _node_table(m, "Porosity.dat", ALL_IDS[:-1] + [9999])),
                              "Groundwater node ID 9999 listed for aquifer parameters is not in the model"),
    "porosity_node_twice": (lambda m: (solute(m), _node_table(m, "Porosity.dat", ALL_IDS[:-1] + [1])),
                            "Groundwater node ID 1 is listed more than once for aquifer parameter entry"),
    "no_dispersivity_file": (lambda m: _blank(solute(m) / "SoluteTransportMain.dat", "DISPFL"),
                             "No aquifer property file name is specified for Dispersivity"),
    "dispersivity_unknown_node": (lambda m: (solute(m), _node_table(m, "Dispersivity.dat", [9999] + ALL_IDS[1:])),
                                  "Groundwater node ID 9999 listed for aquifer parameters is not in the model"),
    "dispersivity_node_twice": (lambda m: (solute(m), _node_table(m, "Dispersivity.dat", ALL_IDS[:-1] + [7])),
                                "Groundwater node ID 7 is listed more than once for aquifer parameter entry"),
    "no_initial_conc_file": (lambda m: _blank(solute(m) / "SoluteTransportMain.dat", "INICONC"),
                             "No aquifer property file name is specified for InitialConcentration"),
    "initial_conc_unknown_node": (lambda m: (solute(m), _node_table(m, "InitialConc.dat", ALL_IDS[:-1] + [9999])),
                                  "Groundwater node ID 9999 listed for initial concentration is not in the model"),
    "initial_conc_node_twice": (lambda m: (solute(m), _node_table(m, "InitialConc.dat", ALL_IDS[:-1] + [3])),
                                "Groundwater node ID 3 is listed more than once for initial concentration entry"),
    # saved flow (COUPLOPT 2)
    "no_velocity_file": (lambda m: _blank(saved_flow(m) / "TransportCommonData.dat", "VELFL"),
                         "No velocity file name is specified"),
    "velocity_file_format": (lambda m: (saved_flow(m), (m.dir / "Results" / "TecPlotGWVelocities.out").write_text(
                                 'TITLE="x"\nTEXT X=35\nVARIABLES="X"\nTEXT X=35\n', encoding="latin-1")),
                             "Tecplot velocity file format error at the first time step"),
    "velocity_factor": (lambda m: h.set_tagged_value(saved_flow(m) / "TransportCommonData.dat", "FACTVEL", -1.0),
                        "Velocity conversion factor is less than zero"),
    "no_head_file": (lambda m: _blank(saved_flow(m) / "TransportCommonData.dat", "HEADFL"),
                     "No saved head file name is specified"),
    "head_factor": (lambda m: h.set_tagged_value(saved_flow(m) / "TransportCommonData.dat", "FACTHD", -1),
                    "Head conversion factor (FACTHD) must be greater than zero"),
    "head_factor_zero": (lambda m: h.set_tagged_value(saved_flow(m) / "TransportCommonData.dat", "FACTHD", 0.0),
                         "Head conversion factor (FACTHD) must be greater than zero"),
    "head_unit": (lambda m: _head_unit(m, "furlong"),
                  "The unit of the saved heads (furlong) is not recognized"),
    "no_head_unit": (lambda m: (saved_flow(m), (m.dir / "Results" / "GWHeadAll.out").write_text(
                         "*  GROUNDWATER HEAD AT ALL NODES\n", encoding="latin-1")),
                     "The unit of the saved heads () is not recognized"),
    # parameter and saved flow files must be text files (here the simulation's HEC-DSS file)
    "porosity_file_not_text": (lambda m: h.set_tagged_value(solute(m) / "TransportCommonData.dat", "AQPORFL",
                                                            "TSDATA_IN.DSS"),
                               "Transport aquifer porosity file must be a text file!"),
    "dispersivity_file_not_text": (lambda m: h.set_tagged_value(solute(m) / "SoluteTransportMain.dat", "DISPFL",
                                                                "TSDATA_IN.DSS"),
                                   "Solute transport dispersivity file must be a text file!"),
    "initial_conc_file_not_text": (lambda m: h.set_tagged_value(solute(m) / "SoluteTransportMain.dat", "INICONC",
                                                                "TSDATA_IN.DSS"),
                                   "Solute transport initial concentration file must be a text file!"),
    "velocity_file_not_text": (lambda m: h.set_tagged_value(saved_flow(m) / "TransportCommonData.dat", "VELFL",
                                                            "TSDATA_IN.DSS"),
                               "Saved velocity file must be a text file!"),
    # dispersivity ratios (0 is accepted: test_solute_transport.py)
    "horizontal_ratio": (lambda m: h.set_tagged_value(solute(m) / "Dispersivity.dat", "HTRLNGDSPR", -0.1),
                         "Horizontal transverse to longitudinal dispersivity ratio (HTRLNGDSPR) cannot be negative"),
    "vertical_ratio": (lambda m: h.set_tagged_value(solute(m) / "Dispersivity.dat", "VTRLNGDSPR", -1e-3),
                       "Vertical transverse to longitudinal dispersivity ratio (VTRLNGDSPR) cannot be negative"),
    # Lagrangian solute transport file
    "output_skip": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "NTSKIP", 0)),
                    "Output time skip is not defined"),
    "bad_bdt": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "BDT", "09/31/1990")),
                "Beginning time (BDT) should be in MM/DD/YYYY_hh:mm format"),
    "bad_edt": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "EDT", "10/03/1990")),
                "Ending time (EDT) should be in MM/DD/YYYY_hh:mm format"),
    "edt_before_bdt": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "EDT", BDT)),
                       "Solute transport end time is not defined"),
    "bdt_before_simulation": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "BDT", "09/29/1990_24:00")),
                              "Solute transport beginning time (BDT) cannot be earlier than the simulation beginning time"),
    "source_outside_mesh": (_source_outside_mesh, "Location of the source 2 is outside the IWFM domain"),
    "dx": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "DX", 0.0)), "DX is not defined"),
    "dy": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "DY", -5.0)), "DY is not defined"),
    "lower_left_outside": (lambda m: (solute(m), tr.set_domain(_solute_file(m), (tr.X0 - 100.0, tr.Y0, 0.0), DOMAIN[1])),
                           "Lower limit of the transport domain is outside the IWFM domain"),
    "upper_right_outside": (lambda m: (solute(m), tr.set_domain(_solute_file(m), DOMAIN[0], (tr.X0 + 30 * tr.DXE, tr.Y0 + 14 * tr.DXE, 1000.0))),
                            "Upper limit is of the transport domain is outside the IWFM domain"),
    "no_parcels": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "NUMPAR", 0)),
                   "Number of Largangian parcels is not defined"),
    "conc_factor": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "FACTCONC", 0.0)),
                    "Concentration conversion factor not defined or read error"),
    "more_sources_than_parcels": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "NUMPAR", 1),
                                             tr.set_sources(_solute_file(m), [SOURCE, SOURCE])),
                                  "Number of sources (NUMSRC) is greater than number of parcels (NUMPAR)"),
    "source_x": (lambda m: (solute(m), tr.set_sources(_solute_file(m), [SOURCE, (tr.X0 + 9 * tr.DXE,) + SOURCE[1:]])),
                 "X coordinate for source 2 is outside the transport domain"),
    "source_y": (lambda m: (solute(m), tr.set_sources(_solute_file(m), [(SOURCE[0], tr.Y0 + 15 * tr.DXE) + SOURCE[2:]])),
                 "Y coordinate for source 1 is outside the transport domain"),
    "source_z": (lambda m: (solute(m), tr.set_sources(_solute_file(m), [SOURCE[:2] + (1200.0,) + SOURCE[3:]])),
                 "Z coordinate for source 1 is outside the transport domain"),
    "source_start": (lambda m: (solute(m), tr.set_sources(_solute_file(m), [SOURCE[:5] + ("10-01-1990_24:00", END)])),
                     "Starting time of source 1 should be in MM/DD/YYYY_hh:mm format"),
    "source_end": (lambda m: (solute(m), tr.set_sources(_solute_file(m), [SOURCE[:5] + (BDT, "1990-10-03")])),
                   "Ending time of source 1 should be in MM/DD/YYYY_hh:mm format"),
    "no_output_file": (lambda m: _blank(solute(m) / "LagrangianSoluteTransport.dat", "STROFL"),
                       "No solute transport output file name is specified"),
    "too_few_parcels": (lambda m: (solute(m), h.set_tagged_value(_solute_file(m), "NUMPAR", 2)),
                        "No solute transport parcels are released"),
    # particle tracking file
    "release_skip": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "RELSKIP", 0)),
                     "Particle release frequency (RELSKIP) must be greater than zero"),
    "pt_output_skip": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "OUTSKIP", -1)),
                       "Particle tracking output frequency (OUTSKIP) must be greater than zero"),
    "pt_bad_bdt": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "BDT", "09-30-1990_24:00")),
                   "Beginning time (BDT) should be in MM/DD/YYYY_hh:mm format"),
    "pt_bad_edt": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "EDT", "end")),
                   "Ending time (EDT) should be in MM/DD/YYYY_hh:mm format"),
    "pt_edt_before_bdt": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "EDT", "09/01/1990_24:00")),
                          "Particle tracking ending time (EDT) must be later than its beginning time (BDT)"),
    "pt_bdt_before_simulation": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "BDT", "09/01/1990_24:00")),
                                 "Particle tracking beginning time (BDT) cannot be earlier than the simulation beginning time"),
    "pt_no_particles": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "NUMPAR", 0)),
                        "Error Reading Number of Particles"),
    "pt_track_type": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "TRACKTYPE", "SIDEWAYS")),
                      "Particle tracking type (TRACKTYPE) must be FORWARD or BACKWARD"),
    "pt_solution_type": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "SOLNTYPE", 4)),
                         "Error Reading Solution Type"),
    "backward_with_flow": (lambda m: tracking(m, case=1, coupling=1),
                           "Backward particle tracking is not possible with flow simulation"),
    "backward_with_solute": (lambda m: (saved_flow(m), tracking(m, case=1, coupling=2),
                                        tr.set_main_file_names(m, 2, solute="SoluteTransportMain.dat",
                                                               tracking=r"..\Case1\ParticleTrackingBackward.dat"),
                                        tr.use_transport(m, 2)),
                             "Backward particle tracking is not possible with solute transport"),
    "pt_more_sources_than_particles": (lambda m: (tracking(m), h.set_tagged_value(_pt_file(m), "NUMPAR", 1),
                                                  tr.set_sources(_pt_file(m), [PT_SOURCE, PT_SOURCE])),
                                       "Number of sources (NUMSRC) is greater than number of parcels (NUMPAR)"),
    "pt_source_x": (lambda m: (tracking(m), tr.set_domain(_pt_file(m), *DOMAIN),
                               tr.set_sources(_pt_file(m), [(tr.X0 + 2 * tr.DXE,) + PT_SOURCE[1:]])),
                    "X coordinate for source 1 is outside the transport domain"),
    "pt_source_y": (lambda m: (tracking(m), tr.set_domain(_pt_file(m), *DOMAIN),
                               tr.set_sources(_pt_file(m), [PT_SOURCE, (PT_SOURCE[0], tr.Y0) + PT_SOURCE[2:]])),
                    "Y coordinate for source 2 is outside the transport domain"),
    "pt_source_z": (lambda m: (tracking(m), tr.set_sources(_pt_file(m), [PT_SOURCE[:2] + (-500.0,) + PT_SOURCE[3:]])),
                    "Z coordinate for source 1 is outside the transport domain"),
    "pt_source_start": (lambda m: (tracking(m), tr.set_sources(_pt_file(m), [PT_SOURCE[:3] + ("10/01/90", END)])),
                        "Starting time of source 1 should be in MM/DD/YYYY_hh:mm format"),
    "pt_source_end": (lambda m: (tracking(m), tr.set_sources(_pt_file(m), [PT_SOURCE[:3] + (BDT, "10/03/1990-24:00")])),
                      "Ending time of source 1 should be in MM/DD/YYYY_hh:mm format"),
    "pt_source_outside_model": (lambda m: (tracking(m),
                                           tr.set_domain(_pt_file(m), (tr.X0 - 1000.0, tr.Y0, -110.0), DOMAIN[1]),
                                           tr.set_sources(_pt_file(m), [(tr.X0 - 500.0,) + PT_SOURCE[1:]])),
                                "Coordinates for source 1 are outside the transport domain"),
    "pt_no_output_file": (lambda m: _blank(tracking(m) / "ParticleTrackingForward.dat", "PARTRCKOUT"),
                          "No particle tracking output file name is specified"),
}


@pytest.mark.parametrize("name", sorted(CASES))
def test_transport_input_error(transport_inputs, name):
    setup, phrase = CASES[name]
    m = transport_inputs.model(f"tin_{name}")
    setup(m)
    transport_inputs.library_fatal(m, phrase)


def test_simulation_exits_with_status_1(transport_inputs):
    """The Simulation executable stops with exit status 1 on a transport input
    error."""
    m = transport_inputs.model("tin_exe_status")
    solute(m)
    h.set_tagged_value(_solute_file(m), "NUMPAR", 2)
    transport_inputs.simulation_fatal(m, "No solute transport parcels are released")
