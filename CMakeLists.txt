cmake_minimum_required(VERSION 3.27)

project(
    fBoggle
    VERSION 0.1
    DESCRIPTION
        "A Fortran2018 implementation of the word game Boggle - word searcher and raylib game"
    LANGUAGES Fortran)
enable_language(Fortran)
# Compiler checks due to raylib
if(CMAKE_Fortran_COMPILER_ID STREQUAL "GNU")
    if(CMAKE_Fortran_COMPILER_VERSION VERSION_LESS 15)
        message(
            FATAL_ERROR
                "gfortran >= 15 required (found ${CMAKE_Fortran_COMPILER_VERSION})"
        )
    endif()
    set(FVERSION -std=f2018)
    set(BOGGLE_RELEASE_FLAGS -O3 ${FVERSION} -Wall -Wextra
                             -fmax-array-constructor=300000)
    set(BOGGLE_DEBUG_FLAGS
        ${FVERSION}
        -g
        -O0
        -Wall
        -Wextra
        -pedantic
        -fcheck=all
        -fbacktrace
        -fmax-array-constructor=300000)

elseif(CMAKE_Fortran_COMPILER_ID STREQUAL "LLVMFlang")
    if(CMAKE_Fortran_COMPILER_VERSION VERSION_LESS 21)
        message(
            FATAL_ERROR
                "LLVM Flang >= 21 required (found ${CMAKE_Fortran_COMPILER_VERSION})"
        )
    endif()
    set(FVERSION -std=f2018)
    set(BOGGLE_RELEASE_FLAGS -O3 ${FVERSION})
    set(BOGGLE_DEBUG_FLAGS ${FVERSION} -g -O0 -fbacktrace)

elseif(CMAKE_Fortran_COMPILER_ID STREQUAL "IntelLLVM") # ifx
    if(CMAKE_Fortran_COMPILER_VERSION VERSION_LESS 2022.0)
        message(
            FATAL_ERROR
                "ifx >= 2022.0 required (found ${CMAKE_Fortran_COMPILER_VERSION})"
        )
    endif()
    set(FVERSION -stand f18)
    set(BOGGLE_RELEASE_FLAGS -O3 ${FVERSION})
    set(BOGGLE_DEBUG_FLAGS ${FVERSION} -g -O0 -traceback -check all)

elseif(CMAKE_Fortran_COMPILER_ID STREQUAL "Intel") # ifort (classic)
    if(CMAKE_Fortran_COMPILER_VERSION VERSION_LESS 19.0)
        message(
            FATAL_ERROR
                "ifort >= 19.0 required (found ${CMAKE_Fortran_COMPILER_VERSION})"
        )
    endif()
    set(FVERSION -stand f18)
    set(BOGGLE_RELEASE_FLAGS -O3 ${FVERSION})
    set(BOGGLE_DEBUG_FLAGS ${FVERSION} -g -O0 -traceback -check all)

else()
    message(
        WARNING
            "Unsupported Fortran compiler: ${CMAKE_Fortran_COMPILER_ID}; using no extra flags"
    )
    set(BOGGLE_RELEASE_FLAGS "")
    set(BOGGLE_DEBUG_FLAGS "")
endif()

set(CMAKE_RUNTIME_OUTPUT_DIRECTORY "${CMAKE_SOURCE_DIR}/bin")

# raylib
find_package(raylib CONFIG QUIET)

if(NOT TARGET raylib)
    find_library(RAYLIB_LIBRARY NAMES raylib REQUIRED)
    add_library(raylib UNKNOWN IMPORTED)
    set_target_properties(raylib PROPERTIES IMPORTED_LOCATION
                                            "${RAYLIB_LIBRARY}")

    if(WIN32)
        set(_raylib_deps opengl32 gdi32 winmm)
    elseif(APPLE)
        set(_raylib_deps
            "-framework OpenGL" "-framework Cocoa" "-framework IOKit"
            "-framework CoreAudio" "-framework CoreVideo")
    elseif(CMAKE_SYSTEM_NAME STREQUAL "FreeBSD")
        set(_raylib_deps glfw GL pthread m)
    elseif(UNIX)
        option(RAYLIB_WAYLAND "Link Wayland instead of X11" OFF)
        if(RAYLIB_WAYLAND)
            set(_raylib_deps
                GL
                m
                pthread
                dl
                rt
                wayland-client
                wayland-cursor
                wayland-egl
                xkbcommon)
        else()
            set(_raylib_deps GL m pthread dl rt X11)
        endif()
    endif()
    set_target_properties(raylib PROPERTIES INTERFACE_LINK_LIBRARIES
                                            "${_raylib_deps}")
endif()

# fortran-raylib
find_library(FORTRAN_RAYLIB_LIBRARY NAMES fortran-raylib REQUIRED)
find_path(
    FORTRAN_RAYLIB_MOD_DIR
    NAMES raylib.mod
    PATH_SUFFIXES libfortran-raylib REQUIRED)

add_library(fortran-raylib::fortran-raylib STATIC IMPORTED)
set_target_properties(
    fortran-raylib::fortran-raylib
    PROPERTIES IMPORTED_LOCATION "${FORTRAN_RAYLIB_LIBRARY}"
               INTERFACE_INCLUDE_DIRECTORIES "${FORTRAN_RAYLIB_MOD_DIR}"
               INTERFACE_LINK_LIBRARIES raylib)

add_subdirectory(src)
find_package(OpenMP REQUIRED)
target_link_libraries(fboggle PRIVATE OpenMP::OpenMP_Fortran)

target_link_libraries(bogglegame PRIVATE fortran-raylib::fortran-raylib
                                         OpenMP::OpenMP_Fortran)
install(TARGETS fboggle DESTINATION "build")

foreach(tgt fboggle bogglegame)
    target_compile_options(
        ${tgt} PRIVATE "$<$<CONFIG:Debug>:${BOGGLE_DEBUG_FLAGS}>"
                       "$<$<CONFIG:Release>:${BOGGLE_RELEASE_FLAGS}>")
endforeach()

add_subdirectory(benchmarks)
target_compile_options(
    bogglebenchmark PRIVATE "$<$<CONFIG:Debug>:${BOGGLE_DEBUG_FLAGS}>"
                            "$<$<CONFIG:Release>:${BOGGLE_RELEASE_FLAGS}>")
