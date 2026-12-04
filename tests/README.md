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
- `input_errors/` breaks one line of a SampleModel input at a time and requires
  the run (library, PreProcessor or Simulation) to stop with a fatal message
  naming the problem: never a crash, a hang or a silent run.
- `options/` checks simulation options against equivalent runs: SOR and PGMRES
  solvers, restart files, output unit factors, DSS hydrograph output, debug
  output and tile drains / subsurface irrigation (`iwfm_harness/outputs.py`
  reads the text outputs).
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
- `model_api/test_preprocessor_binary.py` runs PreProcessor first, so the
  library reads the PreProcessor binary file: outputs identical to the run
  from the PreProcessor inputs, for streams v4.0/v4.1/v4.21/v5.0 and lakes
  v4.0/v5.0. Needs `PreProcessor` next to the library.
- `groundwater/test_aquifer_parameters.py`: the parametric grid with an
  aquifer parameter overwrite file (OVRWRTFL) against every node listed
  (NGROUP 0) with a conductivity anomaly (NEBK); `test_gw_return_flow.py`:
  groundwater return flow (IFLAGRF 1) to a stream node and to the lake.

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
