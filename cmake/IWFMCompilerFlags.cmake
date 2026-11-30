#***********************************************************************
#  IWFM CMake - Compiler Flags Module
#
#  Platform and compiler-specific flags for IWFM
#  Supports: Intel ifx/ifort, GNU gfortran
#***********************************************************************

include(CheckFortranCompilerFlag)

# =============================================================================
# Detect Compiler Type
# =============================================================================
set(IWFM_USING_INTEL FALSE)
set(IWFM_USING_IFX FALSE)
set(IWFM_USING_IFORT FALSE)
set(IWFM_USING_GFORTRAN FALSE)

if(CMAKE_Fortran_COMPILER_ID MATCHES "Intel")
    set(IWFM_USING_INTEL TRUE)
    if(CMAKE_Fortran_COMPILER MATCHES "ifx")
        set(IWFM_USING_IFX TRUE)
        message(STATUS "Detected Intel ifx compiler")
    else()
        set(IWFM_USING_IFORT TRUE)
        message(STATUS "Detected Intel ifort compiler")
    endif()
elseif(CMAKE_Fortran_COMPILER_ID MATCHES "GNU")
    set(IWFM_USING_GFORTRAN TRUE)
    message(STATUS "Detected GNU gfortran compiler")
elseif(CMAKE_Fortran_COMPILER_ID MATCHES "Flang")
    message(STATUS "Detected Flang compiler (experimental support)")
else()
    message(WARNING "Untested Fortran compiler: ${CMAKE_Fortran_COMPILER_ID}")
endif()

# =============================================================================
# Create Interface Library for Compiler Flags
# =============================================================================
add_library(iwfm_compiler_flags INTERFACE)
add_library(IWFM::CompilerFlags ALIAS iwfm_compiler_flags)


# =============================================================================
# Profile-Guided Optimization (PGO) Options
# =============================================================================
option(IWFM_PGO_GENERATE "Build with PGO instrumentation (Phase 1: generate profiles)" OFF)
option(IWFM_PGO_USE "Build with PGO optimization (Phase 2: use profiles)" OFF)
set(IWFM_PGO_DIR "${CMAKE_SOURCE_DIR}/pgo_data" CACHE PATH "Directory for PGO profile data (outside build dir to survive cleans)")

# =============================================================================
# Intel Fortran Flags (ifx / ifort)
# =============================================================================
if(IWFM_USING_INTEL)
    # Override CMake's default Release flags for Intel compilers.
    # CMake's platform module sets CMAKE_Fortran_FLAGS to "/nologo /fpp" (Windows)
    # or "-fpp" (Linux). We keep these defaults — /fpp is needed for optimal code
    # generation. The Ninja two-step preprocessing issue is solved by setting
    # CMAKE_Fortran_PREPROCESS OFF in root CMakeLists.txt (not by removing /fpp).
    #
    # Blank CMAKE_Fortran_COMPILE_OPTIONS_PREPROCESS_OFF to prevent CMake from
    # injecting -nofpp (which would override /fpp in the compile flags).
    set(CMAKE_Fortran_COMPILE_OPTIONS_PREPROCESS_OFF "" CACHE STRING "" FORCE)
    if(WIN32)
        set(CMAKE_Fortran_FLAGS_RELEASE "/O2" CACHE STRING
            "Fortran Release flags" FORCE)
        set(CMAKE_C_FLAGS_RELEASE "/O2 /DNDEBUG" CACHE STRING
            "C Release flags" FORCE)
    else()
        set(CMAKE_Fortran_FLAGS_RELEASE "-O2" CACHE STRING
            "Fortran Release flags" FORCE)
        set(CMAKE_C_FLAGS_RELEASE "-O2 -DNDEBUG" CACHE STRING
            "C Release flags" FORCE)
    endif()

    if(WIN32)
        # Windows Intel flags
        # Match the .vfproj: /fp:consistent for reproducible floating-point results.
        # Previous /fp:fast=1 testing showed it was faster, but the comparison was
        # confounded by unconditional /Qopenmp on non-parallel targets. With that
        # fixed, /fp:consistent should match .vfproj performance.
        #
        # ORDER MATTERS: /standard-semantics expands to a set of /assume options
        # that includes realloc_lhs and ieee_compares. Options are processed left
        # to right, so /standard-semantics must come BEFORE the explicit /assume
        # overrides (as in the .vfproj, where F2003Semantics precedes
        # AdditionalOptions). With the reverse order, noieee_compares is silently
        # cancelled and results differ from the official build at round-off
        # level (verified 2026-11-24: 23 of 32 sample-model outputs changed).
        target_compile_options(iwfm_compiler_flags INTERFACE
            /standard-semantics
            /fpp
            /fp:consistent
            /assume:norealloc_lhs
            /assume:noieee_compares
            /Qdiag-disable:10448
        )

        # Static linking - use static runtime libraries
        # /libs:static - link Intel Fortran runtime statically
        # /MT - link C runtime statically (Release)
        # /MTd - link C runtime statically (Debug)
        # IWFM_SHARED_RUNTIME: the DLL forms instead (/libs:dll, /MD).
        if(IWFM_SHARED_RUNTIME)
            target_compile_options(iwfm_compiler_flags INTERFACE
                /libs:dll
                /threads
                $<$<CONFIG:Release>:/MD>
                $<$<CONFIG:Debug>:/MDd>
            )
        else()
            target_compile_options(iwfm_compiler_flags INTERFACE
                /libs:static
                /threads
                $<$<CONFIG:Release>:/MT>
                $<$<CONFIG:Debug>:/MTd>
            )
        endif()

        # Disable specific diagnostics
        target_compile_options(iwfm_compiler_flags INTERFACE
            /Qdiag-disable:5462
        )

        # Debug-specific flags
        target_compile_options(iwfm_compiler_flags INTERFACE
            $<$<CONFIG:Debug>:/debug:full>
            $<$<CONFIG:Debug>:/Od>
            $<$<CONFIG:Debug>:/traceback>
            $<$<CONFIG:Debug>:/check:bounds>
            $<$<CONFIG:Debug>:/warn:unused>
            $<$<CONFIG:Debug>:/warn:interfaces>
            $<$<CONFIG:Debug>:/warn:uncalled>
        )

        # Note: /heap-arrays:900 was removed from global flags — it causes a 3x
        # performance penalty by forcing all arrays >900 bytes onto the heap.
        # The VS solution only applies it to the DLL project (see iwfm_add_dll_flags).
        # The 256MB stack (/STACK:256000000) is sufficient for all EXE targets.

        # Profile-Guided Optimization (PGO)
        # ifx (LLVM-based) uses LLVM-style PGO flags, not classic Intel /Qprof-gen
        if(IWFM_PGO_GENERATE)
            target_compile_options(iwfm_compiler_flags INTERFACE
                $<$<CONFIG:Release>:-fprofile-instr-generate>
            )
            target_link_options(iwfm_compiler_flags INTERFACE
                $<$<CONFIG:Release>:-fprofile-instr-generate>
            )
            message(STATUS "PGO instrumentation enabled (LLVM generate phase)")
        elseif(IWFM_PGO_USE)
            target_compile_options(iwfm_compiler_flags INTERFACE
                $<$<CONFIG:Release>:-fprofile-instr-use=${IWFM_PGO_DIR}/default.profdata>
            )
            target_link_options(iwfm_compiler_flags INTERFACE
                $<$<CONFIG:Release>:-fprofile-instr-use=${IWFM_PGO_DIR}/default.profdata>
            )
            message(STATUS "PGO optimization enabled (LLVM use phase)")
        endif()

        # Linker: 256MB stack
        # Must use LINKER: prefix so CMake passes the flag through to link.exe
        # rather than to the ifx compiler driver (which ignores it with warning #10006)
        target_link_options(iwfm_compiler_flags INTERFACE
            "LINKER:/STACK:256000000"
        )

        # Note: IWFM executables should link IWFM libraries with WHOLE_ARCHIVE
        # to force inclusion of all object files (matching VS .vfproj behavior).
        # This is done per-target using $<LINK_LIBRARY:WHOLE_ARCHIVE,...> in
        # SourceCode/CMakeLists.txt, not globally here (global /WHOLEARCHIVE
        # would also apply to system libraries causing duplicate symbol errors).

    else()
        # Linux/macOS Intel flags
        # Note: Multiple -assume options must be comma-separated or use separate -assume flags
        # -standard-semantics must precede the -assume overrides (see the
        # Windows block above for why order matters).
        # Same floating-point model as the Windows/.vfproj build
        # (/fp:consistent). -fp-model=fast=1 allows value-changing
        # optimizations, so Linux results could not match official IWFM
        # (8 of 32 sample outputs identical vs 32 of 32 with consistent,
        # same ifx 2026.1.1). It was ~17% faster (4m36s vs 5m32s).
        target_compile_options(iwfm_compiler_flags INTERFACE
            -standard-semantics
            -fpp
            -fp-model=consistent
            "-assume" "norealloc_lhs,noieee_compares"
            -diag-disable=10448
            -fPIC  # Required for shared library (IWFM_C_DLL) support
        )

        # Static linking - use static runtime libraries
        # (IWFM_SHARED_RUNTIME: link libifcore, libimf and OpenMP dynamically)
        if(IWFM_SHARED_RUNTIME)
            target_compile_options(iwfm_compiler_flags INTERFACE -shared-intel)
            target_link_options(iwfm_compiler_flags INTERFACE -shared-intel)
        else()
            target_compile_options(iwfm_compiler_flags INTERFACE
                -static-intel
                -qopenmp-link=static
            )
            target_link_options(iwfm_compiler_flags INTERFACE
                -static-intel
            )
        endif()


        # Disable specific diagnostics
        target_compile_options(iwfm_compiler_flags INTERFACE
            -diag-disable=5462
        )

        # Debug-specific flags
        # Note: Multi-word options like "-check bounds" must use SHELL: prefix
        # to prevent CMake from splitting them into separate arguments
        target_compile_options(iwfm_compiler_flags INTERFACE
            $<$<CONFIG:Debug>:-g>
            $<$<CONFIG:Debug>:-O0>
            $<$<CONFIG:Debug>:-traceback>
            "$<$<CONFIG:Debug>:SHELL:-check bounds>"
            "$<$<CONFIG:Debug>:SHELL:-warn unused>"
            "$<$<CONFIG:Debug>:SHELL:-warn interfaces>"
            "$<$<CONFIG:Debug>:SHELL:-warn uncalled>"
        )

        # Release-specific flags. -O2 matches the DWR Visual Studio project.
        # -ipo is kept: with -fp-model=consistent it does not change results
        # (verified 2026-11-24, ifx 2026.1.1: Linux outputs identical to the
        # official Windows 2026.0.1848 exe with or without -ipo) and it is
        # ~13% faster on the sample model (5m32s vs 6m22s).
        target_compile_options(iwfm_compiler_flags INTERFACE
            $<$<CONFIG:Release>:-O2>
            $<$<CONFIG:Release>:-ipo>
        )

        # Note: -heap-arrays 900 was removed from global flags — it causes a 3x
        # performance penalty. Only applied to DLL target (see iwfm_add_dll_flags).

        # Profile-Guided Optimization (PGO)
        if(IWFM_PGO_GENERATE)
            target_compile_options(iwfm_compiler_flags INTERFACE
                $<$<CONFIG:Release>:-fprofile-instr-generate>
            )
            target_link_options(iwfm_compiler_flags INTERFACE
                $<$<CONFIG:Release>:-fprofile-instr-generate>
            )
            message(STATUS "PGO instrumentation enabled (LLVM generate phase)")
        elseif(IWFM_PGO_USE)
            target_compile_options(iwfm_compiler_flags INTERFACE
                $<$<CONFIG:Release>:-fprofile-instr-use=${IWFM_PGO_DIR}/default.profdata>
            )
            target_link_options(iwfm_compiler_flags INTERFACE
                $<$<CONFIG:Release>:-fprofile-instr-use=${IWFM_PGO_DIR}/default.profdata>
            )
            message(STATUS "PGO optimization enabled (LLVM use phase)")
        endif()

        # IPO link: -ipo must also be passed at link time
        target_link_options(iwfm_compiler_flags INTERFACE
            $<$<CONFIG:Release>:-ipo>
        )

        # Linker: 256MB stack (same as Windows)
        # Uses LINKER: prefix so CMake passes the flag through to ld
        target_link_options(iwfm_compiler_flags INTERFACE
            "LINKER:-z,stacksize=256000000"
        )
    endif()

# =============================================================================
# GNU Fortran Flags (gfortran)
# =============================================================================
elseif(IWFM_USING_GFORTRAN)
    # Note: Use -std=legacy to allow obsolete features (PAUSE, ASSIGN, assigned GOTO)
    # that exist in some IWFM source files (e.g., pgmres.f90, Ludcmp.f90)
    # Reallocation on assignment stays on (the standard): IWFM relies on it for
    # deferred-length character variables (cVersion = ALine(...)), which ifx's
    # -assume norealloc_lhs still allocates but gfortran's -fno-realloc-lhs does
    # not. Arrays then differ from ifx only where an allocatable array is assigned
    # one of another shape, itself a bug (Debug -fcheck=bounds shows it).
    target_compile_options(iwfm_compiler_flags INTERFACE
        -std=legacy
        -ffree-line-length-none
        -cpp
        -fall-intrinsics
    )

    # Position-independent code, so the kernel libraries can go into the
    # shared library in the library layout (as for ifx)
    if(NOT WIN32)
        target_compile_options(iwfm_compiler_flags INTERFACE -fPIC)
    endif()

    # Preprocess every source (some use #ifdef _OPENMP). Without this, CMake
    # adds -nocpp to .f90 files after -cpp, and the directives are rejected.
    set(CMAKE_Fortran_PREPROCESS ON)

    # Static linking for gfortran (IWFM_SHARED_RUNTIME: link them dynamically;
    # needed for the shared library on Linux, whose libgfortran.a is not PIC)
    if(NOT IWFM_SHARED_RUNTIME)
        target_link_options(iwfm_compiler_flags INTERFACE
            -static-libgfortran
            -static-libgcc
        )
    endif()

    # Linker: 256MB stack for large models (C2VSimFG has 30,000+ nodes)
    target_link_options(iwfm_compiler_flags INTERFACE
        "LINKER:-z,stacksize=256000000"
    )

    # Debug-specific flags
    target_compile_options(iwfm_compiler_flags INTERFACE
        $<$<CONFIG:Debug>:-g>
        $<$<CONFIG:Debug>:-O0>
        $<$<CONFIG:Debug>:-fbacktrace>
        $<$<CONFIG:Debug>:-fcheck=bounds>
        $<$<CONFIG:Debug>:-Wall>
        $<$<CONFIG:Debug>:-Wextra>
        $<$<CONFIG:Debug>:-Wno-unused-dummy-argument>
    )

    # Release-specific flags
    target_compile_options(iwfm_compiler_flags INTERFACE
        $<$<CONFIG:Release>:-O2>
        $<$<CONFIG:Release>:-march=native>
    )
endif()

# =============================================================================
# Code coverage and runtime checks (gfortran)
# =============================================================================
# IWFM_COVERAGE instruments the IWFM sources (not the dependencies) for gcov:
# running a program writes .gcda files next to the objects, and gcovr turns
# them into a report (see tests/README.md). Use a Debug build: optimization
# merges and drops lines, so the line counts are no longer the source's.
# IWFM_RUNTIME_CHECKS adds -fcheck=all (array bounds and shapes, pointers,
# recursion, ...), which stops the program at the first violation; the notices
# for array temporaries are left out (no-array-temps), as they are not errors.
option(IWFM_COVERAGE "Instrument IWFM for code coverage (gfortran/gcov)" OFF)
option(IWFM_RUNTIME_CHECKS "Check array bounds, shapes and pointers at run time (gfortran -fcheck=all)" OFF)
if(IWFM_COVERAGE OR IWFM_RUNTIME_CHECKS)
    if(NOT IWFM_USING_GFORTRAN)
        message(FATAL_ERROR "IWFM_COVERAGE and IWFM_RUNTIME_CHECKS need gfortran")
    endif()
endif()
if(IWFM_COVERAGE)
    target_compile_options(iwfm_compiler_flags INTERFACE --coverage -fprofile-update=atomic)
    target_link_options(iwfm_compiler_flags INTERFACE --coverage)
    message(STATUS "Code coverage: ON (gcov)")
endif()
if(IWFM_RUNTIME_CHECKS)
    target_compile_options(iwfm_compiler_flags INTERFACE -fcheck=all,no-array-temps -fbacktrace -g)
    message(STATUS "Runtime checks: ON (-fcheck=all)")
endif()

# =============================================================================
# OpenMP Runtime (Intel ifx)
# =============================================================================
# ifx links Intel's OpenMP runtime: libiomp5md.dll on Windows (there is no
# static form), libiomp5.a or libiomp5.so on Linux. The conda-forge ifx
# packages swap in LLVM's libomp (llvm-openmp) instead: their libiomp5md.lib
# is an import library for libomp.dll, their libiomp5md.dll forwards to it,
# and their libiomp5.so is a symlink to libomp.so. The Fortran runtime
# allocates through the OpenMP runtime, and LLVM libomp (23.1.6 and earlier)
# crashes when a thread that ran IWFM code ends after a large model was
# freed: __kmp_finalize_bget reads an allocator pool block that
# __kmp_free_fast_memory has already freed. Intel's runtime does not.
#
# IWFM_OPENMP_RUNTIME_DIR names the Intel runtime to link: an intel-openmp
# install (conda prefix, pip environment, oneAPI compiler folder) or the
# directory that holds libiomp5md.lib / libiomp5.so. Without it, the
# compiler's own runtime is used, and a compiler that ships LLVM libomp is
# refused unless IWFM_ALLOW_LLVM_OPENMP is ON.
set(IWFM_OPENMP_RUNTIME_DIR "" CACHE PATH
    "Intel OpenMP runtime to link the OpenMP targets with (intel-openmp prefix or its library directory)")
option(IWFM_ALLOW_LLVM_OPENMP
    "Allow LLVM libomp as the OpenMP runtime (crashes when a thread ends after a large model was freed)" OFF)

set(IWFM_OPENMP_LIBRARY_DIR "")   # Intel runtime library directory, if given
set(IWFM_OPENMP_DLLS "")          # Windows: runtime DLLs to copy next to OpenMP binaries
set(IWFM_OPENMP_IS_LLVM FALSE)
if(IWFM_USING_INTEL)
    if(WIN32)
        set(_omp_lib "libiomp5md.lib")
        set(_llvm_lib "libomp.lib")
    else()
        set(_omp_lib "libiomp5.so")
        set(_llvm_lib "libomp.so")
    endif()
    get_filename_component(_ifx_bin "${CMAKE_Fortran_COMPILER}" DIRECTORY)
    get_filename_component(_ifx_root "${_ifx_bin}" DIRECTORY)

    if(IWFM_OPENMP_RUNTIME_DIR)
        foreach(_dir "${IWFM_OPENMP_RUNTIME_DIR}" "${IWFM_OPENMP_RUNTIME_DIR}/lib"
                     "${IWFM_OPENMP_RUNTIME_DIR}/Library/lib")
            if(EXISTS "${_dir}/${_omp_lib}")
                get_filename_component(IWFM_OPENMP_LIBRARY_DIR "${_dir}" ABSOLUTE)
                break()
            endif()
        endforeach()
        if(NOT IWFM_OPENMP_LIBRARY_DIR)
            message(FATAL_ERROR "IWFM_OPENMP_RUNTIME_DIR: no ${_omp_lib} in "
                "${IWFM_OPENMP_RUNTIME_DIR}, its lib or its Library/lib directory")
        endif()
        set(_omp_libdir "${IWFM_OPENMP_LIBRARY_DIR}")
        # Library/lib -> Library/bin (conda, pip), lib -> bin (oneAPI)
        get_filename_component(_omp_bindir "${IWFM_OPENMP_LIBRARY_DIR}/../bin" ABSOLUTE)
    else()
        set(_omp_libdir "${_ifx_root}/lib")
        set(_omp_bindir "${_ifx_bin}")
    endif()

    # LLVM libomp sits next to its libiomp5 alias
    if(EXISTS "${_omp_libdir}/${_llvm_lib}" OR (WIN32 AND EXISTS "${_omp_bindir}/libomp.dll"))
        set(IWFM_OPENMP_IS_LLVM TRUE)
    endif()
    if(IWFM_OPENMP_IS_LLVM AND IWFM_OPENMP_RUNTIME_DIR)
        message(FATAL_ERROR "IWFM_OPENMP_RUNTIME_DIR (${IWFM_OPENMP_LIBRARY_DIR}) holds LLVM libomp, "
            "not Intel's runtime. Point it at an intel-openmp install.")
    endif()

    if(IWFM_OPENMP_LIBRARY_DIR)
        if(WIN32)
            # /LIBPATH is searched before LIB (where the compiler's lib is)
            target_link_directories(iwfm_compiler_flags INTERFACE "${IWFM_OPENMP_LIBRARY_DIR}")
        else()
            # An activated conda environment puts -L<env>/lib and
            # -rpath <env>/lib in LDFLAGS, which come before any target's
            # link directories and RPATH, and its lib/libiomp5.so is LLVM
            # libomp. So search Intel's directory first, and make the shared
            # libraries look first next to themselves, where the OpenMP ones
            # get a copy of libiomp5.so (DT_RPATH, which also comes before
            # LD_LIBRARY_PATH).
            string(PREPEND CMAKE_EXE_LINKER_FLAGS "-L${IWFM_OPENMP_LIBRARY_DIR} ")
            string(PREPEND CMAKE_SHARED_LINKER_FLAGS
                "-L${IWFM_OPENMP_LIBRARY_DIR} -Wl,--disable-new-dtags -Wl,-rpath,'\$ORIGIN' ")
        endif()
        message(STATUS "OpenMP runtime: Intel, ${IWFM_OPENMP_LIBRARY_DIR}")
    elseif(IWFM_OPENMP_IS_LLVM)
        message(STATUS "OpenMP runtime: LLVM libomp (${_omp_libdir})")
    else()
        message(STATUS "OpenMP runtime: ${_omp_libdir} (compiler's own)")
    endif()

    if(WIN32)
        set(_dll_names libiomp5md.dll)
        if(IWFM_OPENMP_IS_LLVM)
            list(APPEND _dll_names libomp.dll)
        endif()
        foreach(_name IN LISTS _dll_names)
            if(EXISTS "${_omp_bindir}/${_name}")
                list(APPEND IWFM_OPENMP_DLLS "${_omp_bindir}/${_name}")
            else()
                message(WARNING "${_name} not found in ${_omp_bindir}: the OpenMP binaries "
                    "need it next to them or on PATH")
            endif()
        endforeach()
    endif()
endif()

# =============================================================================
# Function: Add OpenMP Flags to a Target
# =============================================================================
function(iwfm_add_openmp_flags target)
    if(IWFM_USING_INTEL)
        if(IWFM_OPENMP_IS_LLVM AND NOT IWFM_ALLOW_LLVM_OPENMP)
            message(FATAL_ERROR
                "${target} needs OpenMP, and this ifx links LLVM libomp (conda-forge llvm-openmp), "
                "which crashes when a thread ends after a large model was freed. Install Intel's "
                "runtime matching the compiler, e.g.\n"
                "  conda create -p <dir> -c https://software.repos.intel.com/python/conda "
                "--override-channels intel-openmp=<ifx version>\n"
                "and configure with -DIWFM_OPENMP_RUNTIME_DIR=<dir> "
                "(build-iwfm.ps1 -OpenMPRuntime <dir>), or set IWFM_ALLOW_LLVM_OPENMP=ON.")
        endif()
        if(WIN32)
            target_compile_options(${target} PRIVATE /Qopenmp)
            target_link_options(${target} PRIVATE /Qopenmp)
            # No static OpenMP runtime on Windows: copy the DLL(s) alongside
            get_target_property(_type ${target} TYPE)
            if(IWFM_OPENMP_DLLS AND (_type STREQUAL "EXECUTABLE" OR _type STREQUAL "SHARED_LIBRARY"))
                add_custom_command(TARGET ${target} POST_BUILD
                    COMMAND ${CMAKE_COMMAND} -E copy_if_different
                        ${IWFM_OPENMP_DLLS} "$<TARGET_FILE_DIR:${target}>"
                    COMMENT "Copying the OpenMP runtime next to ${target}"
                )
            endif()
        else()
            target_compile_options(${target} PRIVATE -qopenmp)
            target_link_options(${target} PRIVATE -qopenmp)
            get_target_property(_type ${target} TYPE)
            if(_type STREQUAL "SHARED_LIBRARY")
                # Shared libraries link libiomp5.so: the static runtime shuts
                # itself down when the last thread that used OpenMP ends, and a
                # later call from a new thread then restarts it with IWFM's
                # !$OMP CRITICAL locks still pointing at the freed ones (crash
                # in __kmpc_critical_with_hint). The shared runtime shuts down
                # only when it is unloaded. Copy Intel's libiomp5.so alongside,
                # where the library looks first ($ORIGIN, set in the linker
                # flags with IWFM_OPENMP_RUNTIME_DIR above).
                if(IWFM_OPENMP_LIBRARY_DIR)
                    add_custom_command(TARGET ${target} POST_BUILD
                        COMMAND ${CMAKE_COMMAND} -E copy_if_different
                            "${IWFM_OPENMP_LIBRARY_DIR}/libiomp5.so" "$<TARGET_FILE_DIR:${target}>"
                        COMMENT "Copying the OpenMP runtime next to ${target}"
                    )
                endif()
            elseif(NOT IWFM_SHARED_RUNTIME)
                # Executables link libiomp5.a in static runtime builds (their
                # main thread lives until the process exits)
                target_link_options(${target} PRIVATE -qopenmp-link=static)
            endif()
        endif()
    elseif(IWFM_USING_GFORTRAN)
        find_package(OpenMP REQUIRED)
        target_link_libraries(${target} PRIVATE OpenMP::OpenMP_Fortran)
    endif()
    message(STATUS "OpenMP enabled for target: ${target}")
endfunction()

# =============================================================================
# Function: Add Coarray Flags to a Target (Intel only)
# =============================================================================
function(iwfm_add_coarray_flags target)
    if(IWFM_USING_INTEL)
        if(WIN32)
            target_compile_options(${target} PRIVATE /Qcoarray=shared)
            target_link_options(${target} PRIVATE /Qcoarray=shared)
        else()
            target_compile_options(${target} PRIVATE -coarray=shared)
            target_link_options(${target} PRIVATE -coarray=shared)
        endif()
        message(STATUS "Coarray (Intel shared) enabled for target: ${target}")
    elseif(IWFM_USING_GFORTRAN)
        # gfortran requires OpenCoarrays library
        find_package(OpenCoarrays QUIET)
        if(OpenCoarrays_FOUND)
            target_link_libraries(${target} PRIVATE OpenCoarrays::caf_mpi)
            message(STATUS "Coarray (OpenCoarrays) enabled for target: ${target}")
        else()
            message(WARNING "OpenCoarrays not found. Coarray support disabled for ${target}")
            message(WARNING "Install OpenCoarrays or use Intel compiler for coarray support")
        endif()
    else()
        message(WARNING "Coarray Fortran not supported for compiler: ${CMAKE_Fortran_COMPILER_ID}")
    endif()
endfunction()

# =============================================================================
# Function: Add DLL-specific Flags to a Target
# =============================================================================
function(iwfm_add_dll_flags target)
    # Usage: iwfm_add_dll_flags(<target> [HEAP])
    #
    # The library runs on the caller's thread stack; its own /STACK setting
    # has no effect. IWFM_C_DLL is compiled like the executables, without
    # heap-arrays, so the caller must provide a large stack: pywfm runs every
    # library call on a 255 MB thread (the executables reserve 256,000,000
    # bytes). HEAP (IWFM_C_DLL_Heap, the official IWFM_C_DLL_Heap.vfproj
    # setting) adds heap-arrays 900, which puts arrays over 900 KB on the
    # heap for callers with small stacks but makes C2VSimFG ~7x slower
    # through the library.
    cmake_parse_arguments(DLL "HEAP" "" "" ${ARGN})
    if(IWFM_USING_INTEL AND DLL_HEAP)
        if(WIN32)
            target_compile_options(${target} PRIVATE /heap-arrays:900)
        else()
            target_compile_options(${target} PRIVATE "SHELL:-heap-arrays 900")
        endif()
    endif()
    if(IWFM_USING_GFORTRAN)
        target_compile_options(${target} PRIVATE -fPIC)
    endif()
endfunction()

# =============================================================================
# Function: Set Debug/Release Output Names
# =============================================================================
function(iwfm_set_output_name target base_name)
    if(WIN32)
        set_target_properties(${target} PROPERTIES
            OUTPUT_NAME "${base_name}_x64$<$<CONFIG:Debug>:_D>"
        )
    else()
        set_target_properties(${target} PROPERTIES
            OUTPUT_NAME "${base_name}$<$<CONFIG:Debug>:_d>"
        )
    endif()
endfunction()

