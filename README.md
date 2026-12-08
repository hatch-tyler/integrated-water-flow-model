# IWFM -- Integrated Water Flow Model

A finite-element hydrological simulation model for conjunctive management of groundwater and surface water resources.

## Overview

IWFM simulates the flow of water through an integrated hydrologic system -- groundwater, streams, lakes, root zone, and unsaturated zone -- under historical or projected conditions. Developed by the California Department of Water Resources (DWR), it is used for water resources planning, groundwater sustainability analysis, and regulatory compliance across California.

This repository is a fork of the official IWFM release (upstream source: <https://data.cnra.ca.gov/dataset/iwfm>). Active development happens on the `2026.0.1848.rev` branch; the `2026.0.1848` branch tracks the unmodified upstream import. Relative to upstream, this fork adds a cross-platform CMake build, additional post-processors, a multi-instance C-callable DLL, modern Fortran cleanup, and pre-built binary [releases](https://github.com/hatch-tyler/integrated-water-flow-model/releases). See [What's in this fork](#whats-in-this-fork) below.

Version **2026.0.1848** (kernel 2026.0.264); binaries on [GitHub Releases](https://github.com/hatch-tyler/integrated-water-flow-model/releases). Written in modern Fortran (F90/F2003).

## What's in this fork

Changes relative to the upstream IWFM 2026.0.1848 release, in descending user impact:

- **Matches the official results within the convergence tolerance** — built with ifx 2026.1.1 (the compiler DWR used for 2026.0.1848), and apart from the changes listed below, Simulation output was byte-identical to the official 2026.0.1848 executable on the release sample model (Windows and Linux) and on C2VSimFG v1.5 (Windows), except the intentional stream hydrograph unit label (`AC-FT/MON` where upstream truncates the input at the `/` to `AC-FT`). Other ifx versions differ at round-off level.
- **Faster matrix solver, results within the solver tolerance** — the PGMRES solver (`MSOLVE` = 2) keeps its ILUT preconditioner across Newton-Raphson iterations instead of recomputing it every iteration, and recomputes it when GMRES slows down. Runs are 7% (serial) to 11% (`Simulation_PLL`) faster on C2VSimFG. GMRES still converges to the same tolerance, but the solution within it differs slightly: heads within 0.004 ft on a 2-year C2VSimFG run and 2e-4 ft on the sample, budgets within a relative 1e-5. As with any change of this size, threshold events such as diversion shortages can flip in some time steps (two months on the monthly sample). The SOR solver (`MSOLVE` = 1) is unchanged.
- **`OMP_NUM_THREADS` is honored** — `Simulation_PLL`, `PreProcessor` and the DLL used to set their own thread count (up to 16, one less than the processors for the DLL) and ignore `OMP_NUM_THREADS`; they now keep it when it is set. Results don't depend on the thread count. More threads help large models only: on a 2-year C2VSimFG run 16 threads are 1.7× faster than one (most of the gain by 4 to 8), but on the daily sample model one thread takes 51 s, four 73 s and sixteen 115 s. Set `OMP_NUM_THREADS=1` for small models and when running several models side by side, e.g. for calibration.
- **Bug fixes that change results for affected models** (results differ from the official release only where the upstream bug applies):
  - *Parametric-grid conversion factors* (subsidence v5.0, unsaturated zone): upstream read past the end of the factor array, silently disabling v5.0 subsidence (final subsidence off by up to 0.22 ft on the sample) and failing at start-up for the unsaturated zone.
  - *Subsidence v5.0 Newton Jacobian*: the derivative of the interbed exchange flow omitted the interbed-head response. Fixing it cuts Newton iterations by about 30% and lets runs converge at tolerances where they previously failed; results move within the convergence tolerance (heads within 3e-4 ft on the sample) and threshold events such as diversion shortages can flip in some years. Subsidence v4.0 models are unaffected.
  - *Supply adjustment* (models with `KOPTDV` other than `00`): a supply serving more than one destination that had no flow lost its supply-to-destination fractions, so it could not be raised again in that time step but still counted as adjusted; and every diversion's required amount was recomputed after each diversion pass, changing non-adjustable diversions by round-off. C2VSimFG 1973–2021: heads differ from the official release by a mean of 0.003 ft (max 4.0 ft), well inside the change from halving `STOPCSP` (mean 0.017 ft, max 19 ft).
  - *Root zone v5.0*: the ag, urban and native/riparian area files were read against the subregions instead of the elements, so a v5.0 model with more elements than subregions stopped at the first time step; and the initial ag soil moisture was used as a depth instead of being converted from a fraction of the root zone.
  - *Root zone v5.0 surface flow destinations*: v5.0 takes the destinations of ag and native/riparian surface flow from the root zone main file (outside, stream node, lake or groundwater; not another subregion) and the destinations of urban surface flow from the urban file, which may also name another subregion (the IDC 2026.0.277 manual, which documents the root zone, describes these files the same way, calls v5.0 a backward-compatible screening tool and recommends v4.12). Four cases lost or misrouted water: ag and native/riparian runoff and return flow sent to groundwater were dropped; urban flow went to the streams and lakes named in the main file instead of those in the urban file (so it was counted twice or lost where the two files differ); urban return flow sent to another subregion was dropped (only its runoff arrived, though a destination applies to all surface flows); and runoff sent to a subregion that contains lake elements lost the lake's share, while the subregion's budget reported all of it. A subregion destination in the main file is now refused with a message naming the urban file, instead of "not recognized".
  - *Root zone v5.0 urban water and land use changes*: with part of the urban land impervious, urban water supply (a depth over the whole urban area) was applied as an outdoor depth over the pervious part and an indoor depth over the impervious part only, so the rest of it was neither infiltrated nor returned (half of it with a pervious fraction of 0.5); each part is now spread over its own area. When a land use's area in a subregion and soil type became zero, its moisture moved to the other land uses but its budget and zone budget showed no loss from land expansion, so their discrepancy was the whole storage.
  - *Root zone v5.0 future diversion demands* (`IW_Model_GetFutureWaterDemand_ForDiversion`): always zero, because v5.0 keeps every diversion destination as a subregion and only element destinations were counted; a diversion now gets its subregion's demand, shared with the other diversions of the same purpose serving it.
  - *Stream nodes and lakes over a groundwater node with no active layer*: read layer -1, so results depended on memory contents; the PreProcessor now stops with a message naming the node.
  - *Model loaded for inquiry from `IW_ModelData_ForInquiry.bin`*: returned blank lake and bypass names, no stream inflows, reaches in a different order than the full model and rating tables in the PreProcessor's time unit. The fork's data file keeps the missing data after the upstream records, with a format version at the end; a file without it (written by the official release or an older fork build, or cut short) is rebuilt from the input files. Specific yield and specific storage from such a model differed from the full model's in the last digit (0.25 came back as 0.24999999999999997); they are now the same.
  - *Root zone v4.01, v4.11, v5.0 zone budgets*: the land and water use and root zone zone budgets never got the element-to-subregion flow columns. Only models that route element surface flow to subregions are affected.
- **Warnings and exit status** — a time step that reaches the maximum number of pumping adjustment iterations (`MXITERSP`) with demand still unmet or over-supplied is reported with the shortage and surplus, instead of ending silently; a confined storage coefficient (specific storage × layer thickness) greater than specific yield, almost always a storativity entered as specific storage, is reported in one warning listing the nodes and layers (it is still set to specific yield, as before; layers whose top is the ground surface are not reported); an error in a time-series input file (e.g. an element that is not in the model) is reported instead of crashing; and every program exits with status 1 after a fatal error, so scripts can tell a failed run from a finished one.
- **Budget output** — six budget tables stored too few or too many column widths in their HDF5 files (`iColWidth`), leaving the last widths as uninitialized memory that changed from run to run; budget data and text outputs are unchanged.
- **Intel OpenMP runtime** — `Simulation_PLL` and the DLL link Intel's OpenMP runtime (`libiomp5md.dll`, shipped with the binaries). LLVM's runtime, which conda-forge's ifx links by default, frees memory still in use when a thread that allocated it ends.
- **Faster simulation, identical results** — the unsaturated-zone moisture solver, ET lookups and matrix assembly do less work per Newton iteration; outputs are byte-identical.
- **Errors reported correctly** — the actual model error (e.g. a convergence failure) is shown and logged in `SimulationMessages.out` / `PreprocessorMessages.out`, not a stale earlier message.
- **HEC-DSS 7** — the fork links HEC-DSS 7 and reads DSS-7 files only. Convert DSS-6 input files (such as the `TSDATA_IN.DSS` shipped with upstream sample models) with HEC-DSSVue before use.
- **Windows-authored models run unchanged on Linux** — `\` path separators in input files are translated at every file open.
- **Multi-instance DLL with handle-based API** — up to 64 concurrent model instances per process; every `IW_Model_*` export takes `iModelID` as its first argument. **Breaking change** for callers of the upstream DLL — see [Using IWFM as a library](#using-iwfm-as-a-library).
- **DLL exports for freezing supply adjustment** — `IW_Model_GetPumpingRequired` / `IW_Model_GetPumpingActual` (pumping at every well or element pump for the current time step, after supply adjustment) and `IW_Model_GetStrmDiversionDataNColumns` / `IW_Model_GetStrmDiversionDataValues` (every diversion data column as the model used it). pywfm's `pywfm.supply` uses them to record a supply adjustment run and write input files that specify those supplies as fixed data. Also fixed: `IW_Model_GetBudget_AnnualCumGWStorChange` read an uninitialized groundwater object (invalid values whenever the full model is loaded), and the four annual cumulative storage change exports copied one value past the kernel's results.
- **Heads used to split pumping among element nodes (optional input, default unchanged)** — within each layer, IWFM splits an element pump's or a well's pumping among the nodes of its element by vertex area fraction × horizontal hydraulic conductivity × saturated thickness: with the heads at the start of the time step, and with supply adjustment again with the heads of each adjustment iteration. Two optional entries after `PUMPOUTFL` in the pumping main file select those heads (`Package_AppPumping/PumpDistribution/`, one version per option):

  ```
      0                          / PUMPDIST   0: latest solution (IWFM, the default); 1: start of the time step, also after supply adjustment; 2: read from PUMPDISTFL
      PumpDistHeads.bin          / PUMPDISTFL with 0 or 1, record the heads of each time step's last split to this file (blank: don't); with 2, read them
  ```

  Option 2 with the file recorded from a supply adjustment run, and that run's adjusted pumping and diversions as fixed data, reproduces the adjusted run to within the solver tolerance (heads within 0.002 ft over 10 years on the daily sample model, against 0.14 ft when the split is left to the frozen run's own heads). Option 1 makes a supply adjustment run and the same run with fixed pumping split pumping the same way, but changes supply adjustment results relative to official IWFM. `IW_Model_GetPumpingDistributionHeads` returns the heads of the current time step; `pywfm.supply` records them and writes the file. Without the entries, results are byte-identical to before.
- **Hold diversions short of stream flow while pumping is adjusted (optional, `KOPTDV` 110 or 111)** — a diversion takes the smaller of its required amount and the flow at its stream node, and that flow includes the runoff and return flow of the same time step. After the diversion adjustment passes, pumping is adjusted; return flow from the extra pumping reaches the stream, a diversion that was short takes it up and delivers it, often back to the elements that pumped, and the next pumping pass sees a surplus. On C2VSimFG, the Colusa Drain diversions and the ~870 elements they serve (most of which drain to the Colusa Drain upstream) flip between two pumping levels until `MXITERSP` stops the step. A leading digit 1 in `KOPTDV` (110: adjust pumping; 111: adjust pumping and diversions) sets each diversion that delivers less than required to require only what it delivers, once the diversion passes are done, so extra return flow flows on downstream. The original requirements are restored when the time step's adjustment ends, so the diversion budgets report the shortage as before. Without the digit, results are unchanged.

  The hold applies to every diversion that is short, including those that supply adjustment does not adjust (`00` in the supply adjustment file). Supply adjustment still never changes their requirements; the hold only keeps them from taking up water that the pumping adjustment created in the same time step. A non-adjustable diversion diverts the smaller of its requirement and the stream flow, so without the hold its delivery rises with each pumping pass. The Colusa Drain diversions are non-adjustable: holding only adjustable diversions leaves the same 11 time steps stopped by `MXITERSP`. Full C2VSimFG (10/1973–09/2021), `KOPTDV` 111 against 11: no time step reaches `MXITERSP` (11 before), 3.16 solves and 86 Newton iterations per time step (3.70 and 106), stream diversions 0.23% lower and pumping 0.09% higher over the run, groundwater heads 0.04 ft different on average (the same order as halving `STOPCSP`). Turning supply adjustment on or off through the library (`IW_Model_TurnSupplyAdjustOnOff`) keeps the hold whenever pumping adjustment is on.
- **Restart file** — `IW_Restart.bin` ends with the root zone moisture depths (so a run continued with `RESTART` 1 reproduces the uninterrupted run exactly) and a footer with a format version and the model's dimensions. The fork checks the footer and stops with a message when the file was written for another model. Official IWFM reads such a file and ignores the trailing data, and the fork reads official files, which have neither. After a restart, the subsidence hydrograph and Tecplot files start with the subsidence at the restart time; upstream printed zero.
- **Main input file names** — a name typed at the prompt is read as a whole line, so relative paths with `/` (such as `Simulation/Simulation_MAIN.IN`), names with blanks, and quoted names work. A name starting with `/` (an absolute path from the root) stops the program with a message: IWFM reads a leading `/` as the start of a comment in its input files, and the main file names follow the same rule.
- **Note on an upstream format change** — between 2025.0.1747 and 2026.0.1848 upstream changed the tile drain hydrograph file (`TileDrainHyd`) from `F10.2` values with `I10` headers to `G11.4` values with `I11`/`I13` headers. The fork keeps the 2026.0.1848 format; scripts that read the old fixed columns need updating.
- **Cross-platform CMake build** — Windows PowerShell driver (`build-iwfm.ps1`), Linux Docker images, and automatic dependency fetch (HDF5, HEC-DSS 7, zlib). See [BUILD.md](BUILD.md).
- **Additional post-processors** in the standard release: `IWFM2OBS` (PEST hydrograph converter), `CalcTypeHyd` (cluster type hydrograph), and `ResultsExtract` (generalized hydrograph extractor with native HDF5 input support).
- **Faster inquiry-mode loads** for pywfm / DLL consumers — C2VSimFG cold load reduced from 30 s to 13 s. See [Fast inquiry-mode loads](#fast-inquiry-mode-loads-pywfm--c-dll-users).
- **Modern Fortran cleanup** — SAVE-global state eliminated from the kernel and DLL layers; `Logger` threaded through every derived type; thread-safe DLL exports under shared CRITICAL / per-thread `THREADPRIVATE` regions; `GOTO` removed from the utility programs (IWFM2OBS, CalcTypeHyd); the kernel keeps DWR's `GOTO`-to-cleanup error exits, so that DWR releases still merge cleanly. See [CLAUDE.md](CLAUDE.md).
- **Pre-built binary releases** for Windows and Linux on [GitHub Releases](https://github.com/hatch-tyler/integrated-water-flow-model/releases).
- **pywfm companion** — Python wrapper with multi-instance support on the [`track7-handle-based-api` branch](https://github.com/SGMOModeling/PyWFM/tree/track7-handle-based-api).
- **Fork-only docs** — `BUILD.md`, `BENCHMARKS.md`, and `CLAUDE.md` (architecture and developer guide).

## Template corrections

The input file templates in DWR's 2026.0.1848 release package (`templates/IWFM/IWFM-2026.0.1848/Simulation/InputFileTemplates/`) have three errors in their comments. IWFM reads the files correctly; only the descriptions are wrong. The templates are not part of this repository; the errors are being reported to DWR.

| Template | What it says | What IWFM reads |
|----------|--------------|-----------------|
| `Transport/TransportCommonData_Template`, `FACTHD` | "Enter 1: Flow model unit is in feet, 2: Flow model unit is in meters" | A conversion factor that multiplies the heads read from the flow model's head file (1.0 for the same unit; 0.3048 to convert feet to meters). A 2 doubles the heads. |
| `RootZone/RootZone_v4.13/Urban/Urban_MAIN_Template`, column header of the element data (line 84) | `IE  PERV  CNURB  ICPOPUL ...` | `IE  PERV  CNURB  IA  ICPOPUL ...`: the initial abstraction parameter `IA` (described in the same file, line 48) comes after `CNURB`. Data entered as the header shows are read one column off. |
| `RootZone/RootZone_v4.13/NativeVeg/NativeRiparianVeg_MAIN_Template`, column header of the element data (line 102) | `IARV[1] .. IARVNRPN]` and `ICCFFRV[1] .. ICCFFRV[RPN]` | `IARV[1] .. IARV[NRPN]` and `ICCFFRV[1] .. ICCFFRV[NRPN]` (typos) |

## Quick Start

### Windows (PowerShell)

```powershell
# Requires Intel oneAPI (ifx) -- the script auto-detects the compiler environment
.\Build-IWFM.ps1
```

### CMake (Cross-Platform)

```bash
mkdir build && cd build
cmake .. -G Ninja -DCMAKE_BUILD_TYPE=Release \
  -DCMAKE_Fortran_COMPILER=ifx -DCMAKE_C_COMPILER=icx
cmake --build .
```

Dependencies (HDF5, HEC-DSS 7, zlib) are fetched and built automatically on first configure. Output binaries go to `Bin/`.

Or skip the build entirely: pre-built Windows and Linux binaries for each release are available on [GitHub Releases](https://github.com/hatch-tyler/integrated-water-flow-model/releases).

## Build Targets

| Target | CMake Option | Description |
|--------|-------------|-------------|
| Simulation | `IWFM_BUILD_SIMULATION` | Standard simulation executable |
| Simulation_Parallel | `IWFM_BUILD_PARALLEL` | OpenMP parallel simulation |
| Simulation_MM | `IWFM_BUILD_COARRAY` | Multi-model via Fortran coarrays (Intel only) |
| PreProcessor | `IWFM_BUILD_PREPROCESSOR` | Model pre-processor |
| Budget | `IWFM_BUILD_BUDGET` | Budget post-processor |
| ZBudget | `IWFM_BUILD_ZBUDGET` | Zone budget post-processor |
| IWFM_C_DLL | `IWFM_BUILD_DLL` | C-callable shared library |
| IWFM2OBS | `IWFM_BUILD_IWFM2OBS` | PEST hydrograph converter |
| CalcTypeHyd | `IWFM_BUILD_CALCTYPHYD` | Cluster type hydrograph tool |
| ResultsExtract | `IWFM_BUILD_RESULTSEXTRACT` | Generalized hydrograph extractor |

## Using IWFM as a library

IWFM ships a C-callable shared library — `IWFM_C_x64.dll` on Windows, `libiwfm_c.so` on Linux — exporting the same `BIND(C)` symbols on both platforms. Any language with a C foreign-function interface can drive a model end-to-end: instantiate inputs, simulate (or load post-run results in inquiry mode), query state, and tear down.

Up to **64 concurrent model instances** coexist in one process. `IW_Model_New` returns an `iModelID`; every other `IW_Model_*` export takes that ID as its first argument. There is no shared "current model" / `IW_Model_Switch` indirection.

| Language | Binding mechanism | Example |
|----------|-------------------|---------|
| Python | `ctypes` (or via [pywfm](https://github.com/SGMOModeling/PyWFM)) | [`verify-dll-regression.py`](verify-dll-regression.py), [pywfm `IWFMModel`](https://github.com/SGMOModeling/PyWFM/blob/track7-handle-based-api/src/pywfm/model.py) |
| C# | P/Invoke (`[DllImport]`, `ref int` / `out int`) | — |
| MATLAB | `loadlibrary` / `calllib` | — |
| C / C++ | direct linkage against the import library | `SourceCode/IWFM_DLL/IWFM_Model_Exports_C.f90` (BIND(C) declarations) |
| R | `.C` / `.Call` via the shared library | — |
| Julia | `ccall` | — |
| Java | JNA or JNI | — |

Two repo-root scripts exercise the DLL ABI from Python and double as templates for downstream consumers: [`verify-dll-regression.py`](verify-dll-regression.py) (DLL-layer byte-identical regression vs. the sample model) and [`time-c2vsim-inquiry.py`](time-c2vsim-inquiry.py) (inquiry-mode cold/warm load timing).

**Breaking change in `v2025.0.1747-rev2`.** Bindings written against earlier IWFM C DLLs that called `IW_Model_Switch` or `IW_Model_GetCurrentModelID` will not link against this release — both exports were removed. Update bindings to (a) capture the `iModelID` returned by `IW_Model_New` and (b) pass it as the first argument to every subsequent `IW_Model_*` call. The pywfm [`track7-handle-based-api` branch](https://github.com/SGMOModeling/PyWFM/tree/track7-handle-based-api) is the reference implementation of the migration.

## Requirements

- **CMake** 3.20+
- **Fortran compiler:** Intel ifx (recommended; ifx 2026.1.1 is the compiler of the official 2026.0.1848 release and reproduces the fork's verified results, other versions differ at round-off level; see `build-iwfm.ps1 -FortranCompiler`; with a conda-forge ifx, also give Intel's OpenMP runtime of the same version, see [BUILD.md](BUILD.md#openmp-runtime)) or GNU gfortran 9+
- **C compiler:** Intel icx, MSVC, GCC, or Clang
- **Build tool:** Ninja (recommended), Make, or Visual Studio

## Docker

```bash
docker build -t iwfm-runtime:2026.0 -f docker/Dockerfile.runtime .
docker run --rm -v /path/to/model:/data iwfm-runtime:2026.0 iwfm-simulation Simulation_MAIN.IN
```

## Fast inquiry-mode loads (pywfm / C-DLL users)

If you use the IWFM C DLL — directly, or through [pywfm](https://github.com/SGMOModeling/PyWFM) — to read simulation results in inquiry mode (`is_for_inquiry=1`), choose **`.hdf`** instead of `.out` or `.dss` for output filenames in your input files. The simulation writes HDF5 natively when the filename ends in `.hdf`; inquiry mode reads it directly with no conversion step.

When the output is `.out` (text) or `.dss`, the first inquiry-mode load after a fresh simulation has to convert it to a sibling `.hdf`. For C2VSimFG (30K nodes × 47 years) this conversion is roughly 15 seconds. Subsequent loads reuse the converted `.hdf` and are fast either way; only the first load suffers.

Output filenames you most likely want to set to `.hdf`:

| Input file | Entry name | Default | Recommended |
|------------|------------|---------|-------------|
| GW main file | `GWALLOUTFL` (heads at every node) | `*.out` | `*.hdf` |
| GW main file | `GWHYDOUTFL` (GW hydrographs at user-defined locations) | `*.out` | `*.hdf` |
| GW main file (subsidence section) | subsidence-at-every-node output | `*.out` | `*.hdf` |
| GW main file (tile drain section) | tile drain hydrograph output | `*.out` | `*.hdf` |
| Stream main file | stream hydrograph output | `*.out` | `*.hdf` |

The simulation also writes smaller binary HDF outputs by default for `*Bud*` (budget) and `*ZBud*` (zone budget) files — those are already HDF and need no change.

If you have an existing `.out`-based model and want fast cold loads without re-running the simulation, the conversion step is automatically performed once and cached, so the **second** inquiry-mode load against the same outputs is fast. The `IW_Model_DeleteInquiryDataFile` DLL function clears only the small `IW_ModelData_ForInquiry.bin` cache; the converted `.hdf` files remain valid as long as the source `.out` is unchanged.

## Documentation

- [BUILD.md](BUILD.md) -- Full build instructions, dependency management, and platform matrix
- [BENCHMARKS.md](BENCHMARKS.md) -- Performance benchmarks
- [CLAUDE.md](CLAUDE.md) -- Architecture reference and developer guide

## License

GPL-2.0. See [LICENSE](LICENSE).

## Contact

IWFMtechsupport@water.ca.gov
