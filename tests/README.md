# IWFM behaviour tests

pytest tests that run the IWFM 2026 SampleModel through the fork's library
and check what the model does. Each scenario is a private copy of the
SampleModel with edited inputs, run in its own process (a process can't
load a second simulation model), recorded time step by time step.

```
python -m pytest tests -n auto --dist loadfile   # in parallel (pytest-xdist)
python -m pytest tests                           # one at a time (about 35 minutes)
python -m pytest tests -rxX                      # also list the known failures
```

Needs:

- the library: `Bin/IWFM_C_x64.dll` (Windows) or `Bin/libiwfm_c.so`, or `IWFM_DLL`
- pywfm importable (installed, or its `src/` on `PYTHONPATH`), numpy, h5py, pytest
- the IWFM 2026.0.1848 SampleModel with its time series in HEC-DSS 7:
  `IWFM_SAMPLE_MODEL_DIR`, or `../samplemodel`, `../samplemodel/SampleModel` or
  `../iwfm-2026.0.1848/SampleModel` next to the repository

Tests are skipped when one of these is missing.

With `-n`, `--dist loadfile` keeps each test file on one worker, so the
scenarios a file shares are run once (a scenario shared by several files runs
once per worker that needs it), and each model run gets one OpenMP thread
(`OMP_NUM_THREADS=1` under xdist).

Layout:

- `iwfm_harness/` copies a model, edits its inputs (`set_main("KOPTDV", "00")`,
  `set_supply_adjust_flags`, ...), runs it (`runner.py`) and returns the record:
  required and actual pumping and diversions, diversion data as used, and the
  solves per time step from the messages.
- `conftest.py` caches named scenarios for the session, so tests that need the
  same run share it.
- one folder per component (`supply_adjustment/`, `budgets/`, ...).
- `iwfm_harness/rootzone.py` rewrites the SampleModel's root zone (v4.12) in
  other versions: `convert_to_v413` writes the same system as v4.13 (crop
  coefficients 1.0, so it must reproduce v4.12 exactly), with options for the
  v4.13 features; `convert_to_v4x` writes it as v4.11, v4.1, v4.01 or v4.0 (one
  surface flow destination per element, which the SampleModel allows, and no
  v4.1 features for v4.0x), so these must reproduce v4.12 too: text outputs and
  root zone budgets exactly, stream and aquifer budgets to round-off (stream node
  inflows are summed in a different order); `convert_to_v50` builds a v5.0 root
  zone (one average crop per subregion) from the SampleModel's land use, soil and
  ET data.
- `iwfm_harness/stream.py` rewrites the SampleModel's stream component (v4.0)
  as v4.1, v4.2 or v4.21 (preprocessor `Stream.dat` and `Stream_MAIN.dat`
  together; their versions must match), with helpers to give a v4.2 stream
  node a second gw node and to add stream evaporation. v4.1 must reproduce
  v4.0 exactly and v4.21 v4.2; v4.2 starts its stream heads 2 ft above the
  bed, so it matches v4.0 only once the solution is converged tightly
  (`stream/test_stream_versions.py`). `convert_to_v50` writes it as v5.0
  (storage routing in rectangular channels whose Manning flow reproduces the
  SampleModel's rating tables); `stream/test_stream_v50.py` checks budgets,
  storage, Manning's equation with the bed slope and agreement with v4.0.
- `stream/test_stream_legacy_budgets.py` rewrites the stream budget files in the
  column layouts and with the version titles of earlier IWFM versions
  (`iwfm_harness/budget_legacy.py`) and reads their monthly flows through a model
  loaded from the inquiry data file; `stream/test_no_streams.py` runs the
  SampleModel without streams and makes every stream call of the library on it
  (and asks for diversions that are not simulated); `test_diversion_spills.py`
  spills a diversion into a stream node; `test_diversions_read_zero.py` has
  diversions that read zero or have all fractions zero;
  `test_stream_budgets_not_output.py` asks for stream budgets the model does not
  print; `test_supply_destinations_v50.py` delivers a diversion and a pump to one
  element when root zone v5.0 computes demands by subregion.
- `iwfm_harness/wsa.py` writes water supply adjustment (WSA) inputs (main file,
  ANN parameters, generic and historical flow time series; the format, which has
  no DWR template, is in its docstring) and evaluates the networks in Python;
  `SampleModel.run_api(..., wsa_file=...)` loads the model with IW_Model_WSA_New.
  `wsa/test_wsa.py` runs the v4.2 WSA stream: printed ANN inputs are the model
  quantities, printed WSAs the network's output, the stream applies them (budget
  column, balance), a zero network is plain v4.2, a historical run imposes the
  historical flows, and the Simulation program (WSA file as second argument,
  HEC-DSS output) matches the library; `input_errors/test_wsa_inputs.py` breaks
  the WSA inputs.
- `iwfm_harness/lake.py` rewrites the lake component as v5.0 (outflow rating
  table); with zero outflow and the same maximum elevation it matches v4.0
  (`lake/`).
- `iwfm_harness/groundwater.py` rewrites element pumps as wells, sets up
  pumping distribution records (PUMPDIST), boundary conditions of every type,
  subsidence v4.1/v5.0/v5.1 and small watersheds v4.1 (`groundwater/`), each
  against an equivalent form that must give the same results.
- `rootzone/test_surface_flow_destinations.py` and `test_rootzone_features.py`
  cover v4.12 per-land-use surface flow destinations, riparian ET from
  streams, root water uptake from groundwater, capillary rise, area scaling
  output and ponded crop flows.
- `rootzone/test_land_use_change.py` gives the land use files a second record
  (`rootzone.set_land_use_change`, `set_v50_land_use_change`) in v4.12, v4.0,
  v4.1 and v5.0: the budget areas follow the files, soil moisture moves between
  land uses without loss, the final soil moisture file (`set_final_moisture_file`)
  is the last ending storage, and crop budgets of every crop (`set_budget_crops`)
  add up to the ag budget. `test_generic_moisture.py` adds a generic moisture
  inflow (`set_generic_moisture`): it is the "Other Inflow" of each land use, and
  v4.11, v4.01 and v4.0 reproduce v4.12 with it.
- `rootzone/test_rootzone_api.py` also loads each version for inquiry a second
  time, from the inquiry data file, and requires the same monthly and annual
  budget and Z-Budget flows (read from the files by each version's reader) as
  the root zone object gives, Z-Budget flows by crop group that add up to the
  subregional budget, and the messages that refuse land uses a budget doesn't
  keep.
- `input_errors/test_rootzone_version_inputs.py` breaks root zone v4.0, v4.1 and
  v5.0 inputs (written by the converters) as `test_rootzone_inputs.py` does for
  v4.12; `test_rootzone_v413_inputs.py` breaks the v4.13 initial abstraction
  and root depth scaling factor data sets (`convert_to_v413(ia=...,
  root_scale=...)`) and puts them in a v4.12 root zone, which has none.
- `rootzone/test_rootzone_v413.py` also checks the v4.13 initial abstraction of
  every land use (0.2 given is the default, a negative value is the default, 0
  is kept), root depth scaling factors of every land use (listed per element or
  in one row with element ID 0) against halved root depths, and blank lines
  before these data sets; `test_crop_coefficients_year4000.py` runs v4.12 and
  v4.13 with a year-4000 crop/habitat coefficient file for two water years.
- `rootzone/test_rootzone_v40_inputs.py` and `test_rootzone_v50_inputs.py` give
  root zone v4.0/v4.01 and v5.0 the optional inputs the SampleModel leaves out
  (`iwfm_harness/rootzone_inputs.py`): surface flow into the lake, out of the
  model or into groundwater, an ag supply requirement file, target soil
  moisture, minimum percolation, generic moisture (v5.0), urban runoff to
  another subregion (v5.0); `test_rootzone_v40_v50_api.py` restarts, computes
  future demands, reads v4.0 crop budgets and v5.0 land use areas through the
  library; `test_unsat_zone_inputs.py` writes the unsaturated zone parameters
  as a parametric grid (`iwfm_harness/unsatzone.py`); their input errors are in
  `input_errors/test_rootzone_v40_v50_options_inputs.py` and
  `test_unsatzone_inputs.py`.
- `rootzone/test_rootzone_absent_land_uses.py` leaves land use groups out of
  root zones v4.0, v4.01 and v5.0 (`rootzone.leave_out_land_uses`, their area
  given to another group): no flows for them, the kept ones cover the land,
  requirements, land use areas of a period and Z-Budgets through the library;
  `test_rootzone_v40_v50_wsa.py` checks the WSA network's root zone inputs
  from v4.0 and v5.0, `test_rootzone_v40_v50_undated.py` their budgets in a
  run without dates, `test_rootzone_v40_v50_future.py` future demands with
  the optional time series files and `test_rootzone_v40_v50_urban.py` urban
  demand split by area (v4.0 FRACDM -1) and urban lands without indoors or
  outdoors (v5.0); the matching input errors are in
  `input_errors/test_rootzone_v40_v50_land_use_inputs.py`.
- `input_errors/` breaks one line of a SampleModel input at a time and requires
  the run (library, PreProcessor or Simulation) to stop with a fatal message
  naming the problem: never a crash, a hang or a silent run.
- `options/` checks simulation options against equivalent runs: SOR and PGMRES
  solvers, restart files, output unit factors, DSS hydrograph output, debug
  output and tile drains / subsurface irrigation (`iwfm_harness/outputs.py`
  reads the text outputs). `test_time_not_tracked.py` runs the SampleModel
  without dates (BDT a number; `iwfm_harness/timesteps.py` rewrites every time
  series file without time stamps, NSP the days of each record's interval) and
  requires what the dated run simulates; `test_time_step_units.py` runs it
  monthly, daily and hourly; `test_program_startup.py` checks `-about`, a log
  file that can't be opened and the library's log file.
- `model_api/test_api_exports.py`, `test_api_zbudget.py` and
  `rootzone/test_rootzone_api.py` call the library functions no other test
  calls (type IDs, wells, parametric grids, stream flows, overwriting time
  series data, future demands, zone budgets, root zone getters by version).
- `iwfm2obs/` runs IWFM2OBS (and ResultsExtract) on SampleModel hydrographs
  printed per layer under one well name: transmissivity-weighted heads at
  every time step against values computed from the stratigraphy and
  conductivity, their interpolation to observation times, names starting
  with C, the former `NAME%k` names, and the inputs that must stop the run.
  Needs `IWFM2OBS`, `PreProcessor` and `ResultsExtract` next to the library.
- `transport/` runs the SampleModel's transport cases (Case1 backward particle
  tracking from saved flow, Case2 solute transport from saved flow, Case3
  solute transport and forward particle tracking with flow) for a month, with
  enough parcels to release some and a small concentration grid
  (`iwfm_harness/transport.py` edits the transport files and reads the
  outputs): parcels recovered from the printed concentrations add up to those
  released (less those pumped), with flow and from the saved velocities and
  heads, by layer or by node inputs, sub-time steps and saved data recycled;
  particle paths match an independent Euler / Runge-Kutta integration of the
  TecPlot velocities forward, backward and recycled; the executable matches
  the library; and the transport inputs that must stop the run.
- `SampleModel.run_api(func, inquiry=False)` loads the model through the
  library in its own process and calls a test's function on it
  (`runner_api.py`); `model_api/test_simulation_api.py` uses it to check
  SimulateAll and SimulateForAnInterval against the stepped run, and annual,
  monthly average and other reporting calls against the daily outputs.
  `run_api(..., inquiry=True, keep_inquiry_data=True)` loads the model from
  the inquiry data file an earlier inquiry wrote (Model_ForInquiry) instead
  of deleting it first.
- `model_api/test_inquiry_data_file.py` makes every location, name,
  hydrograph, budget, zone budget and aquifer parameter call three ways on
  one year's run: loaded for inquiry from the inputs, from the inquiry data
  file, and loaded for simulation after simulating; they must agree, and
  match the budget files, the inputs and budget identities.
  `test_inquiry_partial_model.py` checks what the model loaded from the data
  file answers and what it refuses (and why); `test_api_guards.py` the
  exports' checks of the caller's array sizes and the older annual budget
  calls; `test_misc_exports.py` the time stamp calls that need no model.
- `budgets/test_budget_program.py` writes budgets as legacy binary files
  (`iwfm_harness/budget_bin.py`) and requires the same tables and values as
  from the HDF5 files, plus the Budget program's options and input errors;
  `test_zbudget_program.py` and `test_zbudget_library.py` do the same for
  zone budgets (zone lists, DSS output, zone definitions that must be refused).
- `model_api/test_preprocessor_binary.py` runs PreProcessor first, so the
  library reads the PreProcessor binary file: outputs identical to the run
  from the PreProcessor inputs, for streams v4.0/v4.1/v4.21/v5.0 and lakes
  v4.0/v5.0. Needs `PreProcessor` next to the library.
- `groundwater/test_gw_options.py`: pumping distribution options (IOPTSK 1-4,
  demands by element and by subregion), well screens as depths, subsidence
  initial conditions, TecPlot and HDF all-node outputs, v5.0 initial interbed
  heads, the overwrite file without subsidence, a model without pumping, a
  triangular element, face flows at boundary faces, stratigraphy at a point and
  parametric grid inquiries; `lake/test_lake_gw_interaction.py`: lake-aquifer
  flow with the lake or the aquifer below the ground surface;
  `input_errors/test_groundwater_inputs_more.py` and
  `test_lake_swshed_inputs.py`: the groundwater (boundary conditions, aquifer
  parameters, parametric grids, pumping, tile drains, subsidence, inactive
  nodes), lake v4.0/v5.0 and small watershed v4.0/v4.1 input errors.
- `groundwater/test_aquifer_parameters.py`: the parametric grid with an
  aquifer parameter overwrite file (OVRWRTFL) against every node listed
  (NGROUP 0) with a conductivity anomaly (NEBK); `test_gw_return_flow.py`:
  groundwater return flow (IFLAGRF 1) to a stream node and to the lake.
- `groundwater/test_pump_destinations.py`: every pumping distribution option
  against every destination type, demands by element and by subregion, element
  pumps and wells, empty well and element pump files; `test_gw_inquiries.py`:
  parametric grids with elements, initial heads, heads of a layer (HDF, DSS)
  and the ag-pumping weighted depth to groundwater with wells;
  `test_gw_inactive_nodes.py`, `test_gw_limits.py` (interbeds at their minimum
  thickness, small watershed storage limits), `test_gw_main_forms.py` (older
  main file forms), `test_gw_restart_outputs.py`, `test_gw_outputs_undated.py`,
  `test_bc_limits.py`; `lake/test_without_lakes_and_small_watersheds.py`;
  `options/test_newton_convergence.py`; and the input errors
  `input_errors/test_stream_gw_connector_inputs.py`, `test_pumping_output_inputs.py`.

Coverage (Linux, gfortran and gcovr):

```
tests/coverage/run_coverage.sh          # build, run the tests, write coverage-report/
COV_SKIP_BUILD=1 tests/coverage/run_coverage.sh -k supply   # reuse the build
```

It builds the fork in `build-cov/` with `IWFM_COVERAGE=ON` (Debug, library
layout, so the library and the executables share one set of counters), runs
the tests against the instrumented `Bin/libiwfm_c.so` and writes line and
branch coverage per source file to `coverage-report/index.html`. Procedures
that no program or library export can call are left out of the figure:
`coverage/find_unreachable.py` finds them (a call graph over all of
`SourceCode/`, rooted at the programs and the `BIND(C)` exports; any name a
procedure uses counts as a call to every procedure, type-bound binding or
generic of that name, so it can only err towards "reachable") and writes
`coverage/gcovr_unreachable.cfg`, one entry per procedure with its line range
and why it is unreachable (e.g. upstream's Newton line search `BackTrack` is
commented out, so every `ComputeRHS` hanging from it is too). Rerun it after
an upstream merge and review the diff; `COV_COUNT_UNREACHABLE=1` counts
everything. These are upstream procedures (or the fork's versions of them, such
as the DSS-7 wrappers of the legacy heclib calls they make), kept so that
upstream releases merge cleanly; dead code the fork adds is deleted instead.
`COV_BENCHMARK_TESTS=<pyiwfm checkout>` also runs pyiwfm's analytical
benchmarks (`tests/integration/test_benchmarks.py`: Theis, Hantush, stream
depletion, advection-dispersion, Terzaghi, ...) with the instrumented
executables, so they count too (pyiwfm must be installed in the environment).
Configure with `IWFM_RUNTIME_CHECKS=ON` as well to stop at the first
out-of-bounds or shape-mismatch array access (`-fcheck=all`).

A test that documents a known bug is marked `xfail(strict=True)` with the
reason: the suite passes, and the test turns into a failure ("XPASS") when
the bug is fixed, as a reminder to remove the mark.
