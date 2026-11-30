# IWFM behaviour tests

pytest tests that run the IWFM 2026 SampleModel through the fork's library
and check what the model does. Each scenario is a private copy of the
SampleModel with edited inputs, run in its own process (a process can't
load a second simulation model), recorded time step by time step.

```
python -m pytest tests            # about 2 minutes
python -m pytest tests -rxX       # also list the known failures
```

Needs:

- the library: `Bin/IWFM_C_x64.dll` (Windows) or `Bin/libiwfm_c.so`, or `IWFM_DLL`
- pywfm importable (installed, or its `src/` on `PYTHONPATH`), numpy, h5py, pytest
- the IWFM 2026.0.1848 SampleModel with its time series in HEC-DSS 7:
  `IWFM_SAMPLE_MODEL_DIR`, or `../samplemodel`, `../samplemodel/SampleModel` or
  `../iwfm-2026.0.1848/SampleModel` next to the repository

Tests are skipped when one of these is missing.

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
  v4.13 features; `convert_to_v50` builds a v5.0 root zone (one average crop per
  subregion) from the SampleModel's land use, soil and ET data.

Coverage (Linux, gfortran and gcovr):

```
tests/coverage/run_coverage.sh          # build, run the tests, write coverage-report/
COV_SKIP_BUILD=1 tests/coverage/run_coverage.sh -k supply   # reuse the build
```

It builds the fork in `build-cov/` with `IWFM_COVERAGE=ON` (Debug, library
layout, so the library and the executables share one set of counters), runs
the tests against the instrumented `Bin/libiwfm_c.so` and writes line and
branch coverage per source file to `coverage-report/index.html`. Configure
with `IWFM_RUNTIME_CHECKS=ON` as well to stop at the first out-of-bounds or
shape-mismatch array access (`-fcheck=all`).

A test that documents a known bug is marked `xfail(strict=True)` with the
reason: the suite passes, and the test turns into a failure ("XPASS") when
the bug is fixed, as a reminder to remove the mark.
