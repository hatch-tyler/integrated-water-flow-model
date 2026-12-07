#!/bin/bash
# Which test files execute which source lines (input to mutants.py).
#
#   tests/mutation/map_tests.sh WORK
#
# Builds the coverage configuration of tests/coverage/run_coverage.sh in
# WORK/cov, runs every tests/**/test_*.py file in its own pytest process with
# GCOV_PREFIX=WORK/gcda/<n> (so each file writes its own counters), and writes
#   WORK/map/lines.json   {source path: {line: [test file, ...]}}
#   WORK/map/times.json   {test file: seconds, exit status}
# Environment: as run_coverage.sh (IWFM_SAMPLE_MODEL_DIR, PYTHONPATH with
# pywfm), MAP_JOBS (test files run at once, default nproc), MAP_SKIP_BUILD=1.
set -euo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
WORK=${1:?usage: map_tests.sh WORK}
JOBS=${MAP_JOBS:-$(nproc)}
BUILD=$WORK/cov
mkdir -p "$WORK/map" "$WORK/gcda" "$WORK/logs" "$WORK/pt"

AR=${AR:-$(command -v ar || command -v gcc-ar || true)}
RANLIB=${RANLIB:-$(command -v ranlib || command -v gcc-ranlib || true)}
if [ "${MAP_SKIP_BUILD:-0}" != 1 ]; then
    cmake -S "$ROOT" -B "$BUILD" -G Ninja -DCMAKE_BUILD_TYPE=Debug \
          -DCMAKE_AR="$AR" -DCMAKE_RANLIB="$RANLIB" \
          -DCMAKE_Fortran_COMPILER="${FC:-gfortran}" -DCMAKE_C_COMPILER="${CC:-gcc}" \
          -DIWFM_COVERAGE=ON -DIWFM_MONOLITHIC_BUILD=OFF -DIWFM_BUILD_DLL_HEAP=OFF -DIWFM_SHARED_RUNTIME=ON \
          -DIWFM_BUILD_TESTS=OFF > "$WORK/logs/map_cfg.log"
    cmake --build "$BUILD" --parallel "$(nproc)" \
          --target PreProcessor Simulation Budget ZBudget IWFM_C_DLL > "$WORK/logs/map_build.log"
fi
find "$BUILD" -name '*.gcda' -delete
LIB=$(ls "$ROOT"/Bin/libiwfm_c*.so | grep -v heap | head -1)

# One pytest process per test file; counters go to WORK/gcda/<n>/<build path>
(cd "$ROOT" && find tests -name 'test_*.py' | sort) > "$WORK/map/files.txt"
run_one() {
    local n=$1 f=$2 t0=$SECONDS st
    (cd "$ROOT" && GCOV_PREFIX="$WORK/gcda/$n" IWFM_DLL="$LIB" OMP_NUM_THREADS=1 \
        python -m pytest "$f" -q -p no:cacheprovider --basetemp="$WORK/pt/$n" \
        > "$WORK/logs/test_$n.log" 2>&1) && st=0 || st=$?
    echo "$f $((SECONDS - t0)) $st" > "$WORK/map/time_$n.txt"
    rm -rf "$WORK/pt/$n"
}
export -f run_one
export ROOT WORK LIB
nl -nln -w1 -s' ' "$WORK/map/files.txt" | xargs -P "$JOBS" -L1 bash -c 'run_one "$0" "$1"'

# Lines each file executed: gcov reads a .gcda next to its .gcno, so link the
# .gcno files into each counter tree and run gcovr there
gcov_one() {
    local n=$1 tree=$WORK/gcda/$1$BUILD
    [ -d "$tree" ] || return 0
    (cd "$BUILD" && find . -name '*.gcno' -exec cp -l --parents {} "$tree/" \;)
    gcovr --root "$ROOT" --object-directory "$tree" --filter "$ROOT/SourceCode/" \
          --gcov-ignore-errors=no_working_dir_found --gcov-ignore-parse-errors=suspicious_hits.warn \
          --json "$WORK/map/cov_$n.json" > /dev/null 2>&1 || echo "gcovr failed for $n"
    rm -rf "$WORK/gcda/$1"
}
export -f gcov_one
export BUILD
seq 1 "$(wc -l < "$WORK/map/files.txt")" | xargs -P "$JOBS" -I{} bash -c 'gcov_one {}'
python "$ROOT/tests/mutation/merge_map.py" "$WORK/map"
