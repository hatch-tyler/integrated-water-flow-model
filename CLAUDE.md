# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project Overview

IWFM (Integrated Water Flow Model) is a hydrological simulation software developed by the California Department of Water Resources. Version 2026.0.1848 (kernel 2026.0.264). Written in modern Fortran (F90/F2003), licensed GPL v2.

## Requirements

| Component | Requirement |
|-----------|-------------|
| CMake | 3.20 or later |
| Fortran Compiler | Intel ifx (recommended) or GNU gfortran 9+ |
| C Compiler | Intel icx, MSVC, GCC, or Clang |
| Build Tool | Ninja (recommended) or Make |

Coarray multi-model (`Simulation_MM`) requires Intel compilers. See `BUILD.md` for full platform/feature matrix.

## Build Commands

### Windows (Recommended: PowerShell script)

```powershell
# Build all targets (auto-configures Intel oneAPI environment)
.\build-iwfm.ps1

# Build specific target
.\build-iwfm.ps1 -Target Simulation

# Debug build
.\build-iwfm.ps1 -BuildType Debug

# With OpenMP parallel
.\build-iwfm.ps1 -Parallel

# Clean and rebuild
.\build-iwfm.ps1 -Action Clean
.\build-iwfm.ps1 -Action Build

# Default compiler: ifx 2026.1.1 (the compiler DWR used for the official
# 2026.0.1848 release) from the conda prefix ..\ifx-2026.1.1, with Intel's
# OpenMP runtime from ..\intel-openmp-2026.1.1; build dir build-ifx-2026.1.1.
# Without that prefix the newest system oneAPI ifx is used (build dir "build").
# Pick another ifx (system version folder, ifx.exe path, conda prefix, or
# "system"); each gets its own build dir (build-ifx-<version>):
.\build-iwfm.ps1 -FortranCompiler C:\path\to\ifx-2026.1.1 -OpenMPRuntime C:\path\to\intel-openmp-2026.1.1
# A conda-forge ifx links LLVM libomp, which crashes when a library thread ends
# after a large model was freed; -OpenMPRuntime (CMake IWFM_OPENMP_RUNTIME_DIR)
# links Intel's runtime of the same version instead. See BUILD.md "OpenMP Runtime".

# Other actions: Configure, Test, Package, All
# Additional targets: Simulation_Parallel, Simulation_MM, IWFM_C_DLL, IWFM2OBS, CalcTypeHyd

```

### Windows (batch file, must use cmd.exe not Git Bash)

```batch
build_windows.bat build
build_windows.bat clean
build_windows.bat rebuild
build_windows.bat configure
```

### CMake (Cross-Platform)

```bash
mkdir build && cd build

# Intel ifx (recommended)
cmake .. -G Ninja -DCMAKE_BUILD_TYPE=Release -DCMAKE_Fortran_COMPILER=ifx -DCMAKE_C_COMPILER=icx

# gfortran
cmake .. -G Ninja -DCMAKE_BUILD_TYPE=Release -DCMAKE_Fortran_COMPILER=gfortran -DCMAKE_C_COMPILER=gcc

# Build all
cmake --build .

# Build single target
cmake --build . --target Simulation
```

### Testing

Integration tests require a sample model directory at `../samplemodel`:

```bash
cd build
cmake .. -DIWFM_SAMPLE_MODEL_DIR=/path/to/samplemodel
cmake --build .
ctest -V
```

Tests run sequentially: PreProcessor → Simulation → Budget/ZBudget.

A standalone DSS diagnostic test exists at `SourceCode/tests/test_dss_read.f90` (built as `test_dss_read` when `IWFM_BUILD_TESTS=ON`).

### CMake Options

| Option | Default | Description |
|--------|---------|-------------|
| `IWFM_BUILD_SIMULATION` | ON | Main simulation executable |
| `IWFM_BUILD_PREPROCESSOR` | ON | PreProcessor executable |
| `IWFM_BUILD_BUDGET` | ON | Budget post-processor |
| `IWFM_BUILD_ZBUDGET` | ON | ZBudget post-processor |
| `IWFM_BUILD_DLL` | ON | C-callable shared library |
| `IWFM_BUILD_DLL_HEAP` | ON | Also build `IWFM_C_Heap_x64.dll` / `libiwfm_c_heap.so` with heap-arrays 900 for callers with small stacks (much slower; monolithic builds only) |
| `IWFM_BUILD_PARALLEL` | OFF | OpenMP parallel simulation |
| `IWFM_BUILD_COARRAY` | OFF | Coarray multi-model (Intel only) |
| `IWFM_BUILD_IWFM2OBS` | OFF | PEST hydrograph converter |
| `IWFM_BUILD_CALCTYPHYD` | OFF | Cluster type hydrograph tool |
| `IWFM_BUILD_RESULTSEXTRACT` | OFF | Generalized hydrograph extractor (HEAD/SUBSIDENCE) |
| `IWFM_BUILD_TESTS` | ON | Integration tests (requires sample model) |
| `IWFM_COVERAGE` | OFF | gfortran only: instrument IWFM for gcov line/branch coverage (`tests/coverage/run_coverage.sh`) |
| `IWFM_RUNTIME_CHECKS` | OFF | gfortran only: `-fcheck=all` (bounds, shapes, pointers) |
| `IWFM_USE_SYSTEM_HDF5` | OFF | Use system HDF5 instead of building from source |
| `IWFM_USE_SYSTEM_HECLIB` | OFF | Use system heclib |
| `IWFM_HDF5_VERSION` | 1.14.3 | HDF5 version to download when building from source |

Output binaries go to `Bin/`. Windows names: `*_x64.exe` (release), `*_x64_D.exe` (debug). Linux: no suffix (release), `*_d` (debug).

See `BUILD.md` for exhaustive build instructions, dependency management details, and maintenance guides.

## Repository Layout Notes

- Top-level directories like `Budget/`, `Simulation/`, `PreProcessor/`, `ZBudget/`, `IWFM_DLL/`, `Simulation_MM/`, `Simulation_Parallel/` contain **legacy Visual Studio project files** (`.vfproj`, `.u2d`), not source code. `BuildAll/BuildAll.sln` is the legacy VS solution.
- All Fortran source lives in `SourceCode/`.
- `Bin/` contains built executables — this is the output directory for all build methods.

## Architecture

### Entry Points

- `SourceCode/Simulation/Iwfm_f2.f90` → `PROGRAM IWFM_F2` (standard simulation)
- `SourceCode/PreProcessor/Iwfm_f1.f90` → `PROGRAM IWFM_F1` (pre-processor)
- `SourceCode/Simulation_MM/IWFM_f2_MM.f90` → Multi-model via Fortran co-arrays
- `SourceCode/Budget/Budget.f90` → Budget post-processor
- `SourceCode/ZBudget/ZBudget_Main.f90` → Zone budget post-processor
- `SourceCode/IWFM2OBS/IWFM2OBS_Main.f90` → PEST hydrograph converter (optional)
- `SourceCode/CalcTypeHyd/CalcTypeHyd_Main.f90` → Cluster type hydrograph tool (optional)
- `SourceCode/ResultsExtract/ResultsExtract_Main.f90` → Generalized hydrograph extractor (HEAD/SUBSIDENCE) (optional)

### Central Orchestrator: ModelType

`SourceCode/Package_Model/Package_Model.f90` defines `ModelType`, the central class that composes all simulation components. `Class_Model_ForInquiry.f90` provides a lightweight inquiry-only variant.

- **Physical Components:** `AppGWType` (groundwater), `AppStreamType` (streams/rivers), `AppLakeType` (lakes), `RootZoneType` (land use), `AppUnsatZoneType` (unsaturated zone), `AppSmallWatershedType`
- **Grid & Solver:** `AppGridType` (FE discretization), `StratigraphyType`, `MatrixType` (sparse linear solver)
- **Connectors:** `StrmGWConnectorType`, `LakeGWConnectorType`, `StrmLakeConnectorType`, `SupplyDestinationConnectorType` — these mediate data exchange between loosely-coupled physical components
- **Support:** `PrecipitationType`, `ETType`, `ConvergenceType`, `SupplyAdjustmentType`, `WSA_ANN_Type` (artificial neural network for water supply availability)

### Versioning Pattern (Abstract Base + Version Subdirectories)

Many packages use **abstract base classes** with **version-specific implementations** in subdirectories. This enables runtime model version selection while maintaining consistent interfaces.

Example — `Package_AppStream`:
- **Base:** `Class_BaseAppStream.f90` → `TYPE,ABSTRACT :: BaseAppStreamType`
- **Versions:** `VERSION_4.0/`, `VERSION_4.1/`, `VERSION_4.2/`, `VERSION_4.2_WSA/`, `VERSION_4.21/`, `VERSION_5.0/`
  - Each contains e.g. `Class_AppStream_v40.f90` → `TYPE,EXTENDS(BaseAppStreamType) :: AppStream_v40_Type`

Packages with versions:
- `Package_AppStream` — 6 versions (4.0, 4.1, 4.2, 4.21, 4.2_WSA, 5.0)
- `Package_RootZone` — 7 versions (4.0, 4.01, 4.1, 4.11, 4.12, 4.13, 5.0)
- `Package_AppSubsidence` (inside `Package_AppGW`) — versions 4.0, 5.0
- `Package_AppLake` — versions 4.0, 5.0
- `Package_AppSmallWatershed` — versions 4.0, 4.1
- `StrmGWConnector` (inside `Package_ComponentConnectors`) — versions v40, v41, v42, v421, v50

### Core Packages (in `SourceCode/IWFM-kernel/`)

**Physical Model Components:**
- `Package_AppGW` — Groundwater: pumping, boundary conditions, subsidence, tile drains
- `Package_AppStream` — Stream/river network, diversions, bypasses
- `Package_AppLake` — Lake simulation
- `Package_RootZone` — Root zone water balance, land use (agricultural, urban, native/riparian)
- `Package_AppUnsatZone` — Unsaturated zone (thin wrapper over `Package_UnsatZone`)
- `Package_UnsatZone` — Lower-level unsaturated zone physics (soil, rainfall-runoff)
- `Package_AppSmallWatershed` — Small watershed modeling

**Infrastructure:**
- `Package_Discretization` — Finite element grid, stratigraphy, node/element management
- `Package_Matrix` — Sparse matrix solver (GMRES via `pgmres.f90`, LU via `Ludcmp.f90`/`Lubksb.f90`). Key arrays: `COEFF()`, `RHS()`, `HDelta()` (solution), `NJD()`/`JND()` (sparse structure).
- `Package_ComponentConnectors` — Stream-GW, Lake-GW, Stream-Lake inter-component connectors
- `Package_Supply` — Water supply management and allocation
- `Package_PrecipitationET` — Climate data handling
- `Package_Budget` / `Package_ZBudget` / `Package_GWZBudget` — Water budget accounting
- `Package_Miscellaneous` — Constants, flags, utility types

**Utilities (`IWFM_Util/`):**
- `IOInterface/` — Polymorphic file I/O: `Class_BaseFileType.f90` (abstract), `Class_AsciiFileType.f90`, `Class_HDF5FileType.f90`, `Class_DSSFileType.f90`, `Class_FortBinaryFileType.f90`
- `Utilities/` — `GeneralUtilities.f90` (string/array/file utils), `MessageLogger.f90` (logging), `TimeSeriesUtilities.f90` (time step management), `Class_Version.f90`, `GenericLinkedList.f90`, `Class_BinaryTree.f90`

### HEC-DSS Interface

`SourceCode/IWFM-kernel/heclib_interface/` bridges Fortran to HEC-DSS 7 C library:
- `heclib_c_binding.f90` — `ISO_C_BINDING` interfaces to C functions (zopen, zclose, ztsRetrieve, ztsStore)
- `heclib_compat.f90` — Backward-compatible wrappers using legacy names (ZOPEN, ZCLOSE, ZSRTS, ZRRTS)

**Critical:** HEC-DSS 7 uses `INTEGER(C_LONG_LONG) :: IFLTAB(250)` instead of legacy `INTEGER :: IFLTAB(600)`.

### DLL Interface (C-callable API)

`SourceCode/IWFM_DLL/` exports functions via `BIND(C,NAME='...')`:
- `IWFM_Model_Exports_C.f90` — Model control (supports up to 10 concurrent instances)
- `IWFM_Budget_Exports_C.f90` — Budget queries
- `IWFM_ZBudget_Exports_C.f90` — Zone budget queries
- `IWFM_Misc_Exports_C.f90` — Utilities

### WSA_ANN Component

`SourceCode/WSA_ANN/WSA_ANN.f90` — Artificial Neural Network module for water supply availability analysis. Integrated into `ModelType` as `WSA_ANN_Type`. Outputs to DSS files.

### Version Management

- `SourceCode/IWFM_Version/IWFM_Version.f90` — IWFM application version (`IWFMVersionType`)
- `SourceCode/IWFM-kernel/IWFM_Kernel_Version/` — Kernel version tracking
- CMake version in `CMakeLists.txt` line 13 — keep in sync with `IWFM_Version.f90`

## Troubleshooting (Common Build Issues)

- **"ifx not found"** — Intel compiler environment not set up. Run `setvars.bat` (Windows) or `source /opt/intel/oneapi/setvars.sh` (Linux).
- **HDF5 `__float128` error** (Windows + Intel icx) — CMake config auto-patches this. If it appears, ensure using the latest CMake configuration.
- **Linker errors `__imp_fdopen`, `__imp_read`** (Windows) — CRT mismatch. CMake sets `CMAKE_MSVC_RUNTIME_LIBRARY=MultiThreaded` for static CRT (`/MT`).
- **"sortfiles.c conflicting types"** (heclib) — K&R style C code. CMake config excludes problematic source files automatically.
- **Stack overflow with large models** (C2VSimFG 30K+ nodes) — Executables reserve 256 MB through the linker; on Linux that is ignored, so use `ulimit -s unlimited`. The DLL runs on the caller's stack: pywfm provides a 255 MB thread; other callers with small stacks should use `IWFM_C_Heap_x64.dll` / `libiwfm_c_heap.so` (about 7x slower on C2VSimFG).
- **System HDF5 module mismatch** — System HDF5 must be compiled with the same Fortran compiler as IWFM for `.mod` file compatibility.
- **First build is slow** (~5-10 min) — HDF5 is compiled from source on first build. Subsequent builds reuse it. Use `build-deps.ps1` then `build-iwfm.ps1 -UsePrebuiltDeps` for faster rebuilds.

## Build System Internals

### CMake Structure

The build is split across two CMakeLists files:
- `CMakeLists.txt` (root) — Project definition, options, dependency fetching, compiler flags
- `SourceCode/CMakeLists.txt` — All library and executable target definitions

### CMake Module Structure (`cmake/`)

- `IWFMCompilerFlags.cmake` — Compiler detection (Intel ifx/ifort, gfortran) and flags. Creates `iwfm_compiler_flags` interface library
- `IWFMFetchDependencies.cmake` — Dependency orchestration
- `IWFMFetchHDF5.cmake` — HDF5 via ExternalProject (first build ~5-10 min)
- `IWFMFetchHeclib.cmake` — heclib from HEC-DSS GitHub repo
- `IWFMFetchZlib.cmake` — zlib via FetchContent
- `IWFMFortranModules.cmake` — Fortran `.mod` file management, compilation order helpers

### Build Modes: monolithic (default) vs library

The CMake build supports two layouts. **Monolithic is the default** as
of the eliminate-save-globals branch, and is what `build-iwfm.ps1`
configures unless the user passes `-Library`.

- **Monolithic** (`-DIWFM_MONOLITHIC_BUILD=ON`, the default): each
  executable target compiles its own copy of the kernel sources via
  `iwfm_add_monolithic_executable()` in `cmake/IWFMMonolithic.cmake`.
  The `OPENMP` keyword is applied per-target — `Simulation_Parallel`
  gets `/Qopenmp`, plain `Simulation` does not. The serial exe is
  truly serial: no `libiomp5md.dll` dependency, no OMP runtime, no
  OMP worker threads. Matches the historical Visual Studio
  `.vfproj` build layout.
- **Library** (`-Library` opt-out): a single shared `iwfm_kernel.lib`
  is compiled once and linked by every target. Because
  `Simulation_Parallel` and `IWFM_C_DLL` need OpenMP, the kernel
  library is forced to compile with `/Qopenmp` whenever any of
  `IWFM_BUILD_PARALLEL`, `IWFM_BUILD_COARRAY`, or `IWFM_BUILD_DLL`
  is on (see `SourceCode/IWFM-kernel/CMakeLists.txt:45-59`). The
  serial Simulation exe then inherits the full Intel OpenMP
  runtime, links `libiomp5md.dll`, and runs OMP worker threads
  whenever a kernel routine contains a parallel region. Use this
  mode only if you need to match the historical CMake build layout
  for some specific reason — it has no functional advantage.

### Library Build Graph (library mode only)

```
iwfm_compiler_flags (INTERFACE)
└── iwfm_dependencies (INTERFACE: HDF5 + heclib + zlib + system libs)
    └── iwfm_kernel (STATIC on Windows, OBJECT on Linux/macOS)
        ├── iwfm_version (STATIC)
        ├── iwfm_wsa_ann (STATIC)
        ├── iwfm_model (STATIC: Package_Model/)
        │   ├── Simulation, Simulation_Parallel, Simulation_MM (executables)
        │   └── IWFM_C_DLL (SHARED)
        ├── Budget, ZBudget (link to iwfm_kernel + iwfm_version directly, not iwfm_model)
        └── IWFM2OBS, CalcTypeHyd, ResultsExtract (link to iwfm_kernel + iwfm_version)
```

All Fortran `.mod` files go to `${CMAKE_BINARY_DIR}/modules`.

### Key Compiler Flags

- `/standard-semantics` must come BEFORE `/assume:norealloc_lhs /assume:noieee_compares`; it expands to `/assume` options that would otherwise override them (changes results and slows Simulation ~60%)
- `/fp:consistent` / `-fp-model=consistent` — Reproducible floating point
- `/assume:norealloc_lhs` / `-assume norealloc_lhs` — Disable LHS automatic reallocation
- `/heap-arrays:900` / `-heap-arrays 900` — applied only to the
  `IWFM_C_DLL_Heap` target (`IWFM_C_Heap_x64.dll`, the official
  `IWFM_DLL/IWFM_C_DLL_Heap.vfproj` setting), for callers whose threads have
  small stacks; it makes the library several times slower. `IWFM_C_DLL`
  (`IWFM_C_x64.dll`) is compiled like the executables and needs a large
  caller stack (pywfm runs library calls on a 255 MB thread).
- `-std=legacy` (gfortran only) — Allows obsolete features in solver code (PAUSE, ASSIGN)
- 256MB stack configured via linker flags (`/STACK:256000000` on
  Windows, `-z,stacksize=256000000` on Linux)

### Fortran Source Order Matters

Source files in `SourceCode/IWFM-kernel/CMakeLists.txt` are ordered by module dependency (utilities → base classes → derived classes). Ninja auto-handles this, but the order matters for Make/VS generators. If you get "module not found" errors, check source order.

## Runtime

Executables prompt for input file paths interactively. Use `-about` flag for version info.

Exit status is 1 after a fatal error and 0 otherwise (the shared `MessageLogger` ends the program with `CALL EXIT(1)` when it logs a fatal message; `STOP 1` would also print the stop code and any IEEE flags raised, and gfortran 9 has no `QUIET=`). Official DWR builds exit 0 even after a fatal error, so check the exit status only with fork builds.

Log files created in working directory: `SimulationMessages.out`, `PreprocessorMessages.out`, `BudgetMessages.out`, `ZBudgetMessages.out`.

## Docker

Two container types: full build environment (`docker/Dockerfile`, ~5 GB with Intel oneAPI) and minimal runtime (`docker/Dockerfile.runtime`, ~310 MB multi-stage).

```bash
docker build -t iwfm-runtime:2026.0 -f docker/Dockerfile.runtime .
docker run --rm -v /path/to/model/Simulation:/data iwfm-runtime:2026.0 iwfm-simulation Simulation_MAIN.IN
```

Runtime commands: `iwfm-preprocessor`, `iwfm-simulation`, `iwfm-budget`, `iwfm-zbudget`, `iwfm-iwfm2obs`, `iwfm-calctyphyd`. Full pipeline via `docker compose` — see `docker/README.md`.

## Technical Support

IWFMtechsupport@water.ca.gov
