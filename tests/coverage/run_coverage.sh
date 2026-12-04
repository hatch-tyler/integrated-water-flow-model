#!/bin/bash
# Code coverage of the IWFM sources by the pytest suite (Linux, gfortran + gcovr).
#
#   tests/coverage/run_coverage.sh [pytest args...]
#
# Builds the fork with IWFM_COVERAGE=ON (Debug, library layout: the kernel is
# compiled once and shared by libiwfm_c.so and the executables), clears the
# counters, runs the tests against the instrumented library and writes
#   $COV_OUT/index.html     line and branch coverage per source file
#   $COV_OUT/summary.txt    per-file summary
#   $COV_OUT/coverage.json  gcovr JSON (for comparing runs)
# Environment: BUILD (default build-cov), COV_OUT (default coverage-report),
# IWFM_SAMPLE_MODEL_DIR, PYTHONPATH (pywfm), FC/CC (default gfortran/gcc),
# COV_SKIP_BUILD=1 to reuse the build, COV_JOBS (default: all cores),
# COV_TEST_JOBS (pytest-xdist workers, default COV_JOBS; 0 = no xdist),
# COV_COUNT_UNREACHABLE=1 to also count the unreachable upstream procedures that
# gcovr_unreachable.cfg leaves out (regenerate it with find_unreachable.py),
# COV_PYWFM_TESTS=<pywfm checkout>/tests to also count pywfm's test suite (it calls
# most library functions; its exact-value regression tests compare against the
# Intel release library, so some of them fail on a gfortran build: only the
# coverage counts, not its exit status),
# COV_BENCHMARK_TESTS=<pyiwfm checkout> to also count pyiwfm's analytical benchmarks
# (tests/integration/test_benchmarks.py: Theis, Hantush, Terzaghi, ...) run with the
# instrumented PreProcessor/Simulation/Budget/ZBudget (pyiwfm and its dependencies
# must be importable; only the coverage counts, not its exit status).
set -euo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
BUILD=${BUILD:-$ROOT/build-cov}
OUT=${COV_OUT:-$ROOT/coverage-report}
JOBS=${COV_JOBS:-$(nproc)}
cd "$ROOT"

# A conda toolchain names its archiver <triplet>-ar; CMake looks for plain ar
AR=${AR:-$(command -v ar || command -v gcc-ar || true)}
RANLIB=${RANLIB:-$(command -v ranlib || command -v gcc-ranlib || true)}
TOOLS=()
if [ -n "$AR" ]; then TOOLS+=(-DCMAKE_AR="$AR"); fi
if [ -n "$RANLIB" ]; then TOOLS+=(-DCMAKE_RANLIB="$RANLIB"); fi

if [ "${COV_SKIP_BUILD:-0}" != 1 ]; then
    cmake -S . -B "$BUILD" -G Ninja -DCMAKE_BUILD_TYPE=Debug "${TOOLS[@]}" \
          -DCMAKE_Fortran_COMPILER="${FC:-gfortran}" -DCMAKE_C_COMPILER="${CC:-gcc}" \
          -DIWFM_COVERAGE=ON -DIWFM_MONOLITHIC_BUILD=OFF -DIWFM_BUILD_DLL_HEAP=OFF -DIWFM_SHARED_RUNTIME=ON \
          -DIWFM_BUILD_TESTS=OFF
    cmake --build "$BUILD" --parallel "$JOBS" \
          --target PreProcessor Simulation Budget ZBudget IWFM_C_DLL
fi

# Start from zero counts
find "$BUILD" -name '*.gcda' -delete

LIB=$(ls "$ROOT"/Bin/libiwfm_c*.so | grep -v heap | head -1)
echo "library: $LIB"
set +e
# Tests in parallel (pytest-xdist), one test file per worker so scenarios a file
# shares run once; COV_TEST_JOBS=0 runs them one at a time
XDIST=(-n "${COV_TEST_JOBS:-$JOBS}" --dist loadfile)
if [ "${COV_TEST_JOBS:-$JOBS}" = 0 ]; then XDIST=(); fi
IWFM_DLL="$LIB" python -m pytest "$ROOT/tests" "${XDIST[@]}" -rxX "$@"
STATUS=$?
if [ -n "${COV_PYWFM_TESTS:-}" ]; then
    echo "pywfm tests: $COV_PYWFM_TESTS"
    (cd "$COV_PYWFM_TESTS/.." && PYWFM_DLL="$LIB" python -m pytest "$COV_PYWFM_TESTS" -q -p no:cacheprovider | tail -3)
fi
if [ -n "${COV_BENCHMARK_TESTS:-}" ]; then
    # pyiwfm looks for PreProcessor, Simulation, ... (no _d suffix of the Debug build)
    BENCH_BIN="$BUILD/benchmark-bin"
    rm -rf "$BENCH_BIN"; mkdir -p "$BENCH_BIN"
    for exe in PreProcessor Simulation Budget ZBudget; do
        src=$(ls "$ROOT"/Bin/${exe}_d "$ROOT"/Bin/${exe} 2>/dev/null | head -1)
        if [ -n "$src" ]; then ln -s "$src" "$BENCH_BIN/$exe"; fi
    done
    echo "benchmark tests: $COV_BENCHMARK_TESTS (executables: $BENCH_BIN)"
    # The instrumented Debug build is several times slower: give the PreProcessor
    # and Simulation runs of the benchmarks 10 times pyiwfm's time limits
    (cd "$COV_BENCHMARK_TESTS" && IWFM_BENCHMARK_BIN="$BENCH_BIN" \
        IWFM_BENCHMARK_TIMEOUT_SCALE="${IWFM_BENCHMARK_TIMEOUT_SCALE:-10}" \
        PYTHONPATH="$COV_BENCHMARK_TESTS/src${PYTHONPATH:+:$PYTHONPATH}" \
        python -m pytest tests/integration/test_benchmarks.py -q -rxX -p no:cacheprovider | tail -15)
fi
set -e

mkdir -p "$OUT"
# Leave out upstream procedures no program or library export can call (find_unreachable.py
# lists them, with the reason for each); COV_COUNT_UNREACHABLE=1 counts them too
EXCL=(--config "$ROOT/tests/coverage/gcovr_unreachable.cfg")
if [ "${COV_COUNT_UNREACHABLE:-0}" = 1 ]; then EXCL=(); fi
gcovr "${EXCL[@]}" --root "$ROOT" --object-directory "$BUILD" --filter "$ROOT/SourceCode/" \
      --gcov-executable "${GCOV:-gcov}" --gcov-ignore-errors=no_working_dir_found \
      --gcov-ignore-parse-errors=suspicious_hits.warn \
      --html-details "$OUT/index.html" --txt "$OUT/summary.txt" --json "$OUT/coverage.json" \
      --print-summary
echo "report: $OUT/index.html (pytest exit status $STATUS)"
exit $STATUS
