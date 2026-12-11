# SWIFT cmake, req min v3.20 (ifx, etc. support)
###############################################################
if("${CMAKE_SOURCE_DIR}" STREQUAL "${CMAKE_BINARY_DIR}" OR
   "${CMAKE_SOURCE_DIR}/src" STREQUAL "${CMAKE_BINARY_DIR}")
   message(FATAL_ERROR "'in-source' builds not permitted, e.g. use 'cmake -B build' instead.")
endif()

cmake_minimum_required(VERSION 3.20)

project(swift VERSION 1.0.0 LANGUAGES Fortran)

include(CTest)

if(NOT TAG)
    find_package(Git REQUIRED)
    execute_process(
      COMMAND ${GIT_EXECUTABLE} describe --tags
      WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
      OUTPUT_VARIABLE TAG
      OUTPUT_STRIP_TRAILING_WHITESPACE
    )

    if(TAG STREQUAL "")
    # message(FATAL_ERROR "No tag info found.")
    # this happens when git is not installed or not in the path
      set(TAG "unknown")
    endif()
endif()


# On Windows, link the Fortran and C runtime libraries statically, so the
# program runs without Intel's runtime DLLs installed.
set(CMAKE_MSVC_RUNTIME_LIBRARY "MultiThreaded$<$<CONFIG:Debug>:Debug>")

# Some inherited routines use Fortran's default implicit typing on both compilers.
if (UNIX)
    if(CMAKE_Fortran_COMPILER_ID STREQUAL Intel)
        set(fdialect        "-free -fpe0 -traceback -diag-disable=10448")
        set(fdebug          "-warn all")
        set(frelease        "-O")
        set(FFC             "ifo")
        link_libraries("-static")
    elseif(CMAKE_Fortran_COMPILER_ID STREQUAL IntelLLVM)
        set(fdialect        "-free -fpe0 -traceback")
        set(fdebug          "-warn all -O0")
        set(frelease        "-O")
        set(FFC             "ifx")
        link_libraries("-static")
    elseif(CMAKE_Fortran_COMPILER_ID MATCHES GNU)
        set(fdialect        "-fcheck=all -ffpe-trap=invalid,zero,overflow,underflow -ffree-line-length-none -fbacktrace -finit-local-zero -fno-unsafe-math-optimizations -frounding-math -fsignaling-nans")
        set(fdebug          "-Wall")
        set(frelease        "-O")
        set(FFC             "gnu")
        if(NOT APPLE)
            link_libraries("-static")
        endif()
    endif()
elseif(WIN32)
    if(CMAKE_Fortran_COMPILER_ID STREQUAL Intel)
        set(fdialect        "/free /fpe0 /traceback /Qdiag-disable:all /Qdiag-disable:remarks")
        set(fdebug          "/warn:all")
        set(frelease        "/O")
        set(FFC             "ifo")
        link_libraries("-static")
    elseif(CMAKE_Fortran_COMPILER_ID STREQUAL IntelLLVM)
        set(fdialect        "/free /fpe0 /traceback")
        set(fdebug          "/warn:all")
        set(frelease        "/O")
        set(FFC             "ifx")
        link_libraries("-static")
    elseif(CMAKE_Fortran_COMPILER_ID MATCHES GNU)
        set(fdialect        "-fcheck=all -ffpe-trap=invalid,zero,overflow,underflow -ffree-line-length-none -fbacktrace -finit-local-zero -fno-unsafe-math-optimizations -frounding-math -fsignaling-nans")
        set(fdebug          "-Wall ")
        set(FFC             "gnu")
        set(frelease        "-O")
    endif()
endif()

string(TOLOWER ${CMAKE_HOST_SYSTEM_PROCESSOR} ARCH)
if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
    set(AR "lin_${ARCH}")
elseif(CMAKE_SYSTEM_NAME STREQUAL "Windows")
    set(AR "win_${ARCH}")
elseif(CMAKE_SYSTEM_NAME STREQUAL "Darwin")
    set(AR "mac_${ARCH}")
else()
    set(AR "unknown")
endif()

if(CMAKE_BUILD_TYPE STREQUAL "Release")
    set(TY "-Rel")
elseif(CMAKE_BUILD_TYPE STREQUAL "Debug")
    set(TY "-Dbg")
else()
    set(TY "")
endif()

# SWIFT Version number
set(SWIFT_VERSION ${TAG})
set(SWIFT_EXE "swift-${SWIFT_VERSION}-${FFC}-${AR}${TY}")

# Set this to 'TRUE' to see the fortran command on compile
set(CMAKE_VERBOSE_MAKEFILE FALSE)

set(CMAKE_Fortran_FLAGS         "${CMAKE_Fortran_FLAGS} ${fdialect}")
set(CMAKE_Fortran_FLAGS_DEBUG   "${CMAKE_Fortran_FLAGS_DEBUG} ${fdebug}")
# set(CMAKE_Fortran_FLAGS_RELEASE "${CMAKE_Fortran_FLAGS_RELEASE} ${frelease}")
set(CMAKE_Fortran_FLAGS_RELEASE "${frelease}")

#############################################################################
# Build
# list (SORT _variableNames)
# foreach (_variableName ${_variableNames})
#     message(STATUS "${_variableName}=${${_variableName}}")
# endforeach()

file(GLOB sources src/*.f90)
if(EXISTS "${PROJECT_SOURCE_DIR}/src/main.f90.in")
    # Each compiler build needs its own banner and generated entry point.
    list(REMOVE_ITEM sources "${PROJECT_SOURCE_DIR}/src/main.f90")
    set(generated_main "${PROJECT_BINARY_DIR}/generated/swift_main.f90")
    list(APPEND sources "${generated_main}")
    string(TIMESTAMP ISO   "%Y-%m-%d %H:%M:%S")
    string(TIMESTAMP TODAY "%Y-%m-%d")  # e.g. produces 2023-12-07
    string(TIMESTAMP YEAR  "%Y")

    configure_file(
        "${PROJECT_SOURCE_DIR}/src/main.f90.in"
        "${generated_main}"
    )
endif()

if(EXISTS "${PROJECT_SOURCE_DIR}/ford.md.in")
    configure_file(
        "${PROJECT_SOURCE_DIR}/ford.md.in"
        "${PROJECT_SOURCE_DIR}/ford.md"
    )   
endif()



add_executable(${SWIFT_EXE} ${sources})

#############################################################################
# Install
install(TARGETS ${SWIFT_EXE} DESTINATION RUNTIME DESTINATION ${PROJECT_SOURCE_DIR})


#############################################################################
# Testing
# Python is needed only to run the regression test. The test is registered
# only when its reference data is present; this repository has no SWIFT
# test case yet.
find_package(Python3)

set(spcheck "${PROJECT_SOURCE_DIR}/test/spcheck.py")
set(exe_path "${PROJECT_BINARY_DIR}/${SWIFT_EXE}")
set(test_dir "${PROJECT_BINARY_DIR}/data/Ames_sub1/SWIFT")
set(ref_dir  "${PROJECT_SOURCE_DIR}/data/Ames_sub1/SWIFT")

# error tolerances
set(rerr "0.01")
set(aerr "1e-8")

if(Python3_FOUND AND EXISTS "${ref_dir}")
    add_test(Ames_sub1 ${Python3_EXECUTABLE} ${spcheck} ctest ${exe_path} ${ref_dir} ${test_dir} --abserr ${aerr} --relerr ${rerr})
endif()
# add_test(Ithaca_sub6 python3 ${check_py} ${exe_path} ${ref_dir}/Ithaca_sub6 ${test_dir} ${aerr} ${rerr})

# Small synthetic fixtures checked strictly by test/regress.py (see data/FIXTURES.md).
set(regress "${PROJECT_SOURCE_DIR}/test/regress.py")
foreach(case hru_outlet split_channel_reservoir)
    if(Python3_FOUND AND EXISTS "${PROJECT_SOURCE_DIR}/data/${case}/ref")
        add_test(NAME ${case}
                 COMMAND ${Python3_EXECUTABLE} ${regress} check ${exe_path}
                         ${PROJECT_SOURCE_DIR}/data/${case}
                         ${PROJECT_BINARY_DIR}/test_runs/${case})
    endif()
endforeach()


#############################################################################
# Summary
message( "-- Verbose Makefile   ${CMAKE_VERBOSE_MAKEFILE}")
message( "-- Generator          ${CMAKE_GENERATOR_TOOLSET}")
message( "-- VS Platform        ${CMAKE_VS_PLATFORM_TOOLSET}")
message( "-- Build Type         ${CMAKE_BUILD_TYPE}")
message( "-- Compiler           ${CMAKE_Fortran_COMPILER} (${CMAKE_Fortran_COMPILER_ID} ${CMAKE_Fortran_COMPILER_VERSION})")
message( "-- FFLAGS            ${CMAKE_Fortran_FLAGS}")
message( "--  RELEASE           ${CMAKE_Fortran_FLAGS_RELEASE}")
message( "--  DEBUG             ${CMAKE_Fortran_FLAGS_DEBUG}")
message( "-- PROJECT_DIR        ${PROJECT_SOURCE_DIR}")
message( "-- BINARY_DIR         ${PROJECT_BINARY_DIR}")
message( "-- Install Prefix     ${CMAKE_INSTALL_PREFIX}")
message( "-- Executable         ${SWIFT_EXE}, rev/tag: ${SWIFT_VERSION}")
message( "-- FORD project       ${PROJECT_SOURCE_DIR}/ford.md")
message( "-- Test Data Dir      ${ref_dir}")
message( "--  Abs Error         ${aerr}")
message( "--  Rel Error         ${rerr}")
