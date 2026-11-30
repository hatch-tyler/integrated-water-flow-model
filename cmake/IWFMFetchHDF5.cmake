#***********************************************************************
#  IWFM CMake - HDF5 Dependency Module
#
#  Provides HDF5 with Fortran bindings for IWFM.
#  Requires: IWFMFetchZlib.cmake must be included first.
#
#  Build Methods:
#  - System HDF5: IWFM_USE_SYSTEM_HDF5=ON
#  - ExternalProject (default): Downloads and builds HDF5 separately
#***********************************************************************

include_guard(GLOBAL)

# Verify zlib is available (system HDF5 links it; the ExternalProject build
# below does not use it)
if(IWFM_USE_SYSTEM_HDF5 AND NOT TARGET ZLIB::ZLIBSTATIC)
    message(FATAL_ERROR "IWFMFetchZlib.cmake must be included before IWFMFetchHDF5.cmake")
endif()

# =============================================================================
# Configuration Options
# =============================================================================
option(IWFM_USE_SYSTEM_HDF5 "Use system-installed HDF5" OFF)
set(IWFM_HDF5_VERSION "1.14.3" CACHE STRING "HDF5 version to fetch")
# Build HDF5 from an already unpacked source tree instead of downloading it
# (package builds, which have no network access during the build).
set(IWFM_HDF5_SOURCE_DIR "" CACHE PATH "Local HDF5 source tree (skips the download)")
# Extra -D arguments for the HDF5 configure step, e.g. toolchain settings a
# package build passes to the main project that HDF5 also needs.
set(IWFM_HDF5_EXTRA_CMAKE_ARGS "" CACHE STRING "Extra CMake arguments for the HDF5 build")

# =============================================================================
# Option 1: System HDF5
# =============================================================================
if(IWFM_USE_SYSTEM_HDF5)
    message(STATUS "Looking for pre-built HDF5...")

    # Try config mode first (uses HDF5_ROOT or CMAKE_PREFIX_PATH)
    find_package(HDF5 CONFIG QUIET)

    if(TARGET hdf5_fortran-static)
        # Config mode found HDF5 with proper static targets
        # hdf5_fortran-static chains hdf5_f90cstub-static -> hdf5-static
        add_library(HDF5_Fortran_Interface INTERFACE IMPORTED GLOBAL)
        target_link_libraries(HDF5_Fortran_Interface INTERFACE
            hdf5_fortran-static
            ZLIB::ZLIBSTATIC
        )
        # Find .mod file directory
        get_target_property(_hdf5_inc hdf5_fortran-static INTERFACE_INCLUDE_DIRECTORIES)
        set(HDF5_FORTRAN_MODULE_DIR "${_hdf5_inc}" CACHE PATH "HDF5 Fortran module directory" FORCE)
        message(STATUS "HDF5 found (config mode): hdf5_fortran-static")
    else()
        # Fall back to FindHDF5 module mode
        find_package(HDF5 REQUIRED COMPONENTS Fortran)
        if(NOT TARGET HDF5::Fortran)
            add_library(HDF5::Fortran INTERFACE IMPORTED GLOBAL)
            set_target_properties(HDF5::Fortran PROPERTIES
                INTERFACE_INCLUDE_DIRECTORIES "${HDF5_Fortran_INCLUDE_DIRS}"
                INTERFACE_LINK_LIBRARIES "${HDF5_Fortran_LIBRARIES};ZLIB::ZLIBSTATIC"
            )
        endif()
        set(HDF5_FORTRAN_MODULE_DIR "${HDF5_Fortran_INCLUDE_DIRS}" CACHE PATH "HDF5 Fortran module directory" FORCE)
        message(STATUS "HDF5 found (module mode): ${HDF5_VERSION}")
    endif()

    return()
endif()

# =============================================================================
# Option 2: Build HDF5 from Source via ExternalProject
# =============================================================================
# ExternalProject builds HDF5 as a separate CMake project.
# For static linking on Linux, we apply HDF5 libraries directly to executables
# using iwfm_link_hdf5() function to ensure proper linker flag handling.
# =============================================================================
include(ExternalProject)

message(STATUS "Configuring HDF5 ${IWFM_HDF5_VERSION} via ExternalProject...")

# =============================================================================
# HDF5 Install Location and Library Paths
# =============================================================================
set(HDF5_PREFIX "${CMAKE_BINARY_DIR}/hdf5-install")

# Platform-specific library names and paths
if(WIN32)
    set(HDF5_LIB_PREFIX "lib")
    set(HDF5_LIB_SUFFIX ".lib")
    set(HDF5_LIB_DIR "lib")
else()
    set(HDF5_LIB_PREFIX "lib")
    set(HDF5_LIB_SUFFIX ".a")
    set(HDF5_LIB_DIR "lib")
endif()

# Define library file paths - export as CACHE for use in other CMakeLists
set(IWFM_HDF5_FORTRAN_LIB "${HDF5_PREFIX}/${HDF5_LIB_DIR}/${HDF5_LIB_PREFIX}hdf5_fortran${HDF5_LIB_SUFFIX}" CACHE FILEPATH "HDF5 Fortran library" FORCE)
set(IWFM_HDF5_F90CSTUB_LIB "${HDF5_PREFIX}/${HDF5_LIB_DIR}/${HDF5_LIB_PREFIX}hdf5_f90cstub${HDF5_LIB_SUFFIX}" CACHE FILEPATH "HDF5 F90 C stub library" FORCE)
set(IWFM_HDF5_C_LIB "${HDF5_PREFIX}/${HDF5_LIB_DIR}/${HDF5_LIB_PREFIX}hdf5${HDF5_LIB_SUFFIX}" CACHE FILEPATH "HDF5 C library" FORCE)

set(HDF5_LIBRARIES
    "${IWFM_HDF5_FORTRAN_LIB}"
    "${IWFM_HDF5_F90CSTUB_LIB}"
    "${IWFM_HDF5_C_LIB}"
)

# Include directories
set(HDF5_INCLUDE_DIRS
    "${HDF5_PREFIX}/include"
    "${HDF5_PREFIX}/include/static"
)

# Fortran module directory (where .mod files are installed)
set(HDF5_FORTRAN_MODULE_DIR "${HDF5_PREFIX}/include/static" CACHE PATH "HDF5 Fortran module directory" FORCE)

# =============================================================================
# CMake Arguments for HDF5 Build
# =============================================================================
# CRITICAL: HDF5 Fortran flags must match IWFM's flags to ensure consistent
# symbol mangling. Intel Fortran's -standard-semantics flag affects module
# procedure name mangling (MP vs mp). Without this, IWFM generates symbols
# like h5lib_MP_h5open_f_ but HDF5 generates h5lib_mp_h5open_f_.
# Also need -fPIC on Unix for shared library (IWFM_C_DLL) support.
# =============================================================================
if(IWFM_USING_INTEL)
    if(UNIX)
        set(HDF5_FORTRAN_FLAGS "-standard-semantics -fPIC")
        set(HDF5_C_FLAGS "-fPIC")
    else()
        set(HDF5_FORTRAN_FLAGS "-standard-semantics")
        set(HDF5_C_FLAGS "")
    endif()
else()
    if(UNIX)
        set(HDF5_FORTRAN_FLAGS "-fPIC")
        set(HDF5_C_FLAGS "-fPIC")
    else()
        set(HDF5_FORTRAN_FLAGS "")
        set(HDF5_C_FLAGS "")
    endif()
endif()

# Start from the environment's FFLAGS/CFLAGS, as the main project does
# (CMake reads them into CMAKE_<LANG>_FLAGS). Package builds rely on this:
# conda's ifx activation, for example, puts the include path of ifx's
# intrinsic modules (ISO_C_BINDING...) in FFLAGS. Both are empty in a normal
# build, which then gets exactly the flags above. Quotes are dropped and
# backslashes made forward slashes so the flags survive being passed on the
# HDF5 configure command line.
foreach(_lang Fortran C)
    if(_lang STREQUAL "Fortran")
        set(_env_flags "$ENV{FFLAGS}")
        set(_var HDF5_FORTRAN_FLAGS)
    else()
        set(_env_flags "$ENV{CFLAGS}")
        set(_var HDF5_C_FLAGS)
    endif()
    string(REPLACE "\"" "" _env_flags "${_env_flags}")
    string(REPLACE "\\" "/" _env_flags "${_env_flags}")
    string(STRIP "${_env_flags} ${${_var}}" ${_var})
endforeach()

# Ensure HDF5 is built with optimization in Release mode.
# CMake's default CMAKE_C_FLAGS_RELEASE (/O2 /DNDEBUG) and
# CMAKE_Fortran_FLAGS_RELEASE (/O2) should apply, but we set them
# explicitly to guarantee optimized code even if HDF5's CMake overrides them.
if(WIN32)
    set(HDF5_C_FLAGS_RELEASE "/O2 /DNDEBUG")
    set(HDF5_Fortran_FLAGS_RELEASE "/O2")
else()
    set(HDF5_C_FLAGS_RELEASE "-O2 -DNDEBUG")
    set(HDF5_Fortran_FLAGS_RELEASE "-O2")
endif()

set(hdf5_cmake_args
    # Install location - set BOTH CMAKE_INSTALL_PREFIX and HDF5's internal variable
    # HDF5 uses HDF5_INSTALL_PREFIX which defaults to CMAKE_INSTALL_PREFIX
    -DCMAKE_INSTALL_PREFIX:PATH=${HDF5_PREFIX}
    -DHDF5_INSTALL_PREFIX:PATH=${HDF5_PREFIX}

    # Build configuration
    -DCMAKE_BUILD_TYPE:STRING=Release

    # Compilers - MUST match IWFM's compilers for Fortran module compatibility
    -DCMAKE_C_COMPILER:FILEPATH=${CMAKE_C_COMPILER}
    -DCMAKE_Fortran_COMPILER:FILEPATH=${CMAKE_Fortran_COMPILER}

    # Fortran flags - MUST match IWFM's flags for symbol name mangling
    -DCMAKE_Fortran_FLAGS:STRING=${HDF5_FORTRAN_FLAGS}

    # C flags - need -fPIC on Unix for shared library support
    -DCMAKE_C_FLAGS:STRING=${HDF5_C_FLAGS}

    # Explicitly set Release optimization flags to guarantee /O2 is applied.
    # Without these, HDF5's CMake may end up with no optimization.
    -DCMAKE_C_FLAGS_RELEASE:STRING=${HDF5_C_FLAGS_RELEASE}
    -DCMAKE_Fortran_FLAGS_RELEASE:STRING=${HDF5_Fortran_FLAGS_RELEASE}

    # Static libraries only
    -DBUILD_SHARED_LIBS:BOOL=OFF
    -DBUILD_STATIC_LIBS:BOOL=ON

    # Enable Fortran bindings (required for IWFM)
    -DHDF5_BUILD_FORTRAN:BOOL=ON

    # Disable unnecessary components
    -DHDF5_BUILD_CPP_LIB:BOOL=OFF
    -DHDF5_BUILD_EXAMPLES:BOOL=OFF
    -DHDF5_BUILD_TOOLS:BOOL=OFF
    -DHDF5_BUILD_HL_LIB:BOOL=OFF
    -DHDF5_BUILD_HL_FORTRAN:BOOL=OFF
    -DBUILD_TESTING:BOOL=OFF

    # No compression filters. IWFM writes uncompressed (chunked) datasets.
    # The builds that reproduce the official results already had deflate
    # disabled (HDF5 found no zlib); this makes that explicit so a zlib that
    # happens to be on the system is not picked up.
    -DHDF5_ENABLE_Z_LIB_SUPPORT:BOOL=OFF
    -DHDF5_ENABLE_SZIP_SUPPORT:BOOL=OFF

    # Disable parallel HDF5 (MPI)
    -DHDF5_ENABLE_PARALLEL:BOOL=OFF

    # Suppress warnings and header generation
    -DHDF5_DISABLE_COMPILER_WARNINGS:BOOL=ON
    -DHDF5_GENERATE_HEADERS:BOOL=OFF

    # Disable CPack packaging to avoid install path issues
    -DHDF5_NO_PACKAGES:BOOL=ON
)

# Archiver: pass on the one IWFM found. A cross toolchain on Linux (e.g. conda's
# gcc) has no plain ar on PATH, and HDF5's own search would fail.
if(NOT WIN32 AND CMAKE_AR)
    list(APPEND hdf5_cmake_args -DCMAKE_AR:FILEPATH=${CMAKE_AR})
endif()
if(NOT WIN32 AND CMAKE_RANLIB)
    list(APPEND hdf5_cmake_args -DCMAKE_RANLIB:FILEPATH=${CMAKE_RANLIB})
endif()

# Windows: Use static CRT to match IWFM's /MT runtime
# This avoids linker errors like "unresolved external symbol __imp_fdopen"
# (IWFM_SHARED_RUNTIME: the DLL C runtime, /MD, and /libs:dll for Fortran;
# CMake maps CMAKE_MSVC_RUNTIME_LIBRARY to both for ifx.)
if(WIN32)
    if(IWFM_SHARED_RUNTIME)
        list(APPEND hdf5_cmake_args
            -DCMAKE_MSVC_RUNTIME_LIBRARY:STRING=MultiThreadedDLL
        )
    else()
        list(APPEND hdf5_cmake_args
            -DCMAKE_MSVC_RUNTIME_LIBRARY:STRING=MultiThreaded
        )
    endif()
endif()
if(IWFM_HDF5_EXTRA_CMAKE_ARGS)
    list(APPEND hdf5_cmake_args ${IWFM_HDF5_EXTRA_CMAKE_ARGS})
endif()

# Windows with Intel icx: __float128 is not supported
# Use CMAKE_CACHE_ARGS to force these values before HDF5's CMake runs its detection
# Also force the install prefix via cache to override any HDF5 defaults
set(hdf5_cache_args
    -DCMAKE_INSTALL_PREFIX:PATH=${HDF5_PREFIX}
    -DHDF5_INSTALL_PREFIX:PATH=${HDF5_PREFIX}
)
if(WIN32 AND CMAKE_C_COMPILER_ID MATCHES "IntelLLVM")
    list(APPEND hdf5_cache_args
        -DH5_HAVE___FLOAT128:INTERNAL=0
        -DH5_SIZEOF___FLOAT128:INTERNAL=0
        -DH5_PAC_C_MAX_REAL_PRECISION:INTERNAL=15
    )
endif()

# =============================================================================
# HDF5 Download URL
# =============================================================================
# Use GitHub archive URL (always available for any tag)
string(REPLACE "." "_" HDF5_VERSION_UNDERSCORES "${IWFM_HDF5_VERSION}")
set(HDF5_URL "https://github.com/HDFGroup/hdf5/archive/refs/tags/hdf5-${HDF5_VERSION_UNDERSCORES}.tar.gz")

# =============================================================================
# HDF5 Patch Command for Windows with Intel icx
# =============================================================================
# Intel icx on Windows doesn't support __float128 type. HDF5's configure check
# passes but actual compilation fails. We patch all affected source files to
# replace sizeof(__float128) with sizeof(long double).
# =============================================================================
set(HDF5_PATCH_COMMAND "")
if(WIN32 AND CMAKE_C_COMPILER_ID MATCHES "IntelLLVM")
    # Create a CMake script to patch the files
    set(HDF5_PATCH_SCRIPT "${CMAKE_BINARY_DIR}/patch_hdf5_float128.cmake")
    file(WRITE ${HDF5_PATCH_SCRIPT} "
# Patch HDF5 source files to disable __float128 on Windows with Intel icx
# Files known to use __float128: H5match_types.c, H5_f.c

set(FILES_TO_PATCH
    \"\${SOURCE_DIR}/fortran/src/H5match_types.c\"
    \"\${SOURCE_DIR}/fortran/src/H5_f.c\"
)

foreach(FILE_PATH \${FILES_TO_PATCH})
    if(EXISTS \"\${FILE_PATH}\")
        file(READ \"\${FILE_PATH}\" CONTENT)
        # Replace sizeof(__float128) with sizeof(long double)
        string(REPLACE
            \"sizeof(__float128)\"
            \"sizeof(long double) /* __float128 disabled */\"
            CONTENT \"\${CONTENT}\")
        # Also guard any #if H5_HAVE___FLOAT128 blocks
        string(REPLACE
            \"#if H5_HAVE___FLOAT128\"
            \"#if 0 /* H5_HAVE___FLOAT128 disabled on Windows */\"
            CONTENT \"\${CONTENT}\")
        file(WRITE \"\${FILE_PATH}\" \"\${CONTENT}\")
        message(STATUS \"Patched \${FILE_PATH} to disable __float128\")
    endif()
endforeach()
")
    set(HDF5_PATCH_COMMAND ${CMAKE_COMMAND} -DSOURCE_DIR=<SOURCE_DIR> -P ${HDF5_PATCH_SCRIPT})
endif()

# =============================================================================
# ExternalProject_Add
# =============================================================================
if(IWFM_HDF5_SOURCE_DIR)
    set(_hdf5_source_args SOURCE_DIR "${IWFM_HDF5_SOURCE_DIR}" DOWNLOAD_COMMAND "")
    message(STATUS "  HDF5 source: ${IWFM_HDF5_SOURCE_DIR} (no download)")
else()
    set(_hdf5_source_args URL ${HDF5_URL})
endif()
ExternalProject_Add(HDF5_External
    ${_hdf5_source_args}
    PATCH_COMMAND ${HDF5_PATCH_COMMAND}
    CMAKE_ARGS ${hdf5_cmake_args}
    CMAKE_CACHE_ARGS ${hdf5_cache_args}
    BUILD_BYPRODUCTS ${HDF5_LIBRARIES}
    CONFIGURE_HANDLED_BY_BUILD ON
    USES_TERMINAL_DOWNLOAD ON
    USES_TERMINAL_CONFIGURE ON
    USES_TERMINAL_BUILD ON
    USES_TERMINAL_INSTALL ON
)

# =============================================================================
# Create include directories (required for INTERFACE_INCLUDE_DIRECTORIES)
# =============================================================================
file(MAKE_DIRECTORY "${HDF5_PREFIX}/include")
file(MAKE_DIRECTORY "${HDF5_PREFIX}/include/static")

# =============================================================================
# Create HDF5::HDF5 interface target with includes and libraries
# =============================================================================
# With OBJECT library approach for iwfm_kernel, the linker sees all object files
# directly, so HDF5 symbol references are active when processing HDF5 libraries.
# This should resolve the previous link order issues on Linux.
# =============================================================================
add_library(HDF5::HDF5 INTERFACE IMPORTED GLOBAL)
set_target_properties(HDF5::HDF5 PROPERTIES
    INTERFACE_INCLUDE_DIRECTORIES "${HDF5_INCLUDE_DIRS}"
    INTERFACE_LINK_LIBRARIES "${IWFM_HDF5_FORTRAN_LIB};${IWFM_HDF5_F90CSTUB_LIB};${IWFM_HDF5_C_LIB}"
)
add_dependencies(HDF5::HDF5 HDF5_External)

# Unix system libraries needed by HDF5
if(UNIX)
    set_property(TARGET HDF5::HDF5 APPEND PROPERTY
        INTERFACE_LINK_LIBRARIES "m;dl"
    )
endif()

# Create alias for compatibility with code expecting HDF5::Fortran
add_library(HDF5_Fortran_Interface INTERFACE)
target_link_libraries(HDF5_Fortran_Interface INTERFACE HDF5::HDF5)
target_include_directories(HDF5_Fortran_Interface INTERFACE ${HDF5_INCLUDE_DIRS})
add_library(HDF5::Fortran ALIAS HDF5_Fortran_Interface)

# =============================================================================
# Function: Apply HDF5 linking directly to a target (DEPRECATED)
# =============================================================================
# NOTE: With the OBJECT library approach for iwfm_kernel, this function is
# no longer needed. HDF5 libraries are now linked through the iwfm_dependencies
# interface chain. The OBJECT library ensures all object files are linked
# directly into executables, so HDF5 symbol references are active when the
# linker processes HDF5 static libraries.
#
# This function is kept as a fallback in case the OBJECT library approach
# doesn't work in some environments. To use it, call iwfm_link_hdf5(target)
# for each executable on Unix platforms.
# =============================================================================
function(iwfm_link_hdf5 target)
    if(NOT TARGET HDF5_External)
        message(WARNING "iwfm_link_hdf5: HDF5_External not found, skipping ${target}")
        return()
    endif()

    # Ensure HDF5 is built before the target
    add_dependencies(${target} HDF5_External)

    if(UNIX AND NOT APPLE)
        # Linux: Use --whole-archive to force inclusion of all HDF5 Fortran symbols
        target_link_libraries(${target} PRIVATE
            "-Wl,--whole-archive"
            "${IWFM_HDF5_FORTRAN_LIB}"
            "${IWFM_HDF5_F90CSTUB_LIB}"
            "-Wl,--no-whole-archive"
            "${IWFM_HDF5_C_LIB}"
            m
            dl
        )
        message(STATUS "Applied HDF5 static linking to: ${target}")

    elseif(APPLE)
        # macOS: Use -force_load for each Fortran library
        target_link_libraries(${target} PRIVATE
            "-Wl,-force_load,${IWFM_HDF5_FORTRAN_LIB}"
            "-Wl,-force_load,${IWFM_HDF5_F90CSTUB_LIB}"
            "${IWFM_HDF5_C_LIB}"
            m
        )
        message(STATUS "Applied HDF5 static linking to: ${target}")

    else()
        # Windows: Handled via HDF5::HDF5 interface target
        message(STATUS "HDF5 linking for ${target} handled via interface target")
    endif()
endfunction()

message(STATUS "HDF5 ${IWFM_HDF5_VERSION} configured via ExternalProject")
message(STATUS "  Download URL: ${HDF5_URL}")
message(STATUS "  Install prefix: ${HDF5_PREFIX}")
message(STATUS "  Fortran library: ${IWFM_HDF5_FORTRAN_LIB}")
message(STATUS "  Module directory: ${HDF5_FORTRAN_MODULE_DIR}")
