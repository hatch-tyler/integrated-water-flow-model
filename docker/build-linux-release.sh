#!/bin/bash
# Build the IWFM Linux release archive in a manylinux_2_28 container (glibc 2.28: runs on
# RHEL/Rocky 8+, Ubuntu 20.04+), with ifx 2026.1.1 (the compiler DWR used for 2026.0.1848)
# and Intel's OpenMP runtime.
#
# Usage, from a host with docker (Git Bash on Windows: prefix with MSYS_NO_PATHCONV=1):
#   mkdir -p WORK/rt
#   git archive <tag> | tar -x -C WORK/src          # (mkdir WORK/src first)
#   pip download --no-deps --only-binary=:all: --platform manylinux_2_28_x86_64 -d WORK/rt \
#       intel-openmp==2026.1.1 intel-fortran-rt==2026.1.1 intel-cmplr-lib-rt==2026.1.1
#   cp docker/build-linux-release.sh WORK/
#   docker run --rm -v "$PWD/WORK:/lw" quay.io/pypa/manylinux_2_28_x86_64 bash /lw/build-linux-release.sh
# Output: WORK/out/IWFM-$VERSION-Linux-x64-Release.tar.gz (VERSION defaults to the tag name below).
#
# Why not build-linux-all.sh: its image is Ubuntu 22.04 (glibc 2.35; binaries don't run on RHEL 8),
# and conda-forge's ifx links LLVM's libomp in place of Intel's libiomp5 (LLVM's frees memory still
# in use when a thread that allocated it ends; see BUILD.md "OpenMP Runtime"). The Intel runtimes
# from PyPI are the real libiomp5; the programs link the Intel runtimes statically, and
# libiwfm_c.so links libiomp5.so, shipped next to it.
set -euo pipefail
VERSION=${VERSION:-2026.0.1848-rev1}
cd /lw

# ifx 2026.1.1, cmake and ninja from conda-forge (skipped if the image already has them)
if [ ! -x /opt/ifx/bin/ifx ]; then
  curl -sL https://micro.mamba.pm/api/micromamba/linux-64/latest | tar -xj -C /usr/local bin/micromamba
  /usr/local/bin/micromamba create -y -q -p /opt/ifx -c conda-forge ifx_linux-64=2026.1.1 cmake ninja > /dev/null
fi
export MAMBA_ROOT_PREFIX=/opt/mamba; set +u; eval "$(/usr/local/bin/micromamba shell hook -s bash)"; micromamba activate /opt/ifx; set -u
export CC=gcc
ifx --version | head -1

# Intel runtimes as pip installs them (not conda-forge's libiomp5.so, a symlink to LLVM libomp.so)
if [ ! -f rtlib/libiomp5.so ]; then
  rm -rf rtlib rtx && mkdir rtlib
  for w in rt/*.whl; do python3 -c "import zipfile,sys;z=zipfile.ZipFile(sys.argv[1]);[z.extract(n,'rtx') for n in z.namelist() if '/data/lib/' in n]" "$w"; done
  cp -a rtx/*/data/lib/* rtlib/
fi

rm -rf build-rel src/Bin
cmake -S src -B build-rel -G Ninja -DCMAKE_BUILD_TYPE=Release -DCMAKE_Fortran_COMPILER=ifx \
  -DIWFM_MONOLITHIC_BUILD=ON -DIWFM_BUILD_TESTS=OFF -DIWFM_BUILD_PARALLEL=ON -DIWFM_BUILD_DLL=ON \
  -DIWFM_BUILD_DLL_HEAP=OFF -DIWFM_BUILD_IWFM2OBS=ON -DIWFM_BUILD_CALCTYPHYD=ON -DIWFM_BUILD_RESULTSEXTRACT=ON \
  -DIWFM_OPENMP_RUNTIME_DIR=/lw/rtlib > cfg.log 2>&1 || { tail -40 cfg.log; exit 1; }
cmake --build build-rel --parallel "$(nproc)" > build.log 2>&1 || { grep -m5 -B2 -A10 -i "error" build.log; tail -20 build.log; exit 1; }

cd src/Bin
FILES="Simulation Simulation_PLL PreProcessor Budget ZBudget IWFM2OBS CalcTypeHyd ResultsExtract libiwfm_c.so libiomp5.so"
for f in $FILES; do
  [ -f "$f" ] || { echo "missing build output: $f"; exit 1; }
  echo "== $f: $(objdump -p "$f" | awk '/NEEDED/ {printf "%s ", $2}')"
done
echo "== newest GLIBC symbol version: $(for f in $FILES; do objdump -T "$f" | grep -o 'GLIBC_[0-9.]*'; done | sort -uV | tail -1)"
mkdir -p /lw/out
tar czf "/lw/out/IWFM-$VERSION-Linux-x64-Release.tar.gz" $FILES
ls -la /lw/out
