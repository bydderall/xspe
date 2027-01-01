# SPDX-License-Identifier: GPL-3.0-or-later
# One native runner per derived name. Reuse the parent build's host ctil
# through the cross-build interface, with this host as the target.
cmake_minimum_required(VERSION 3.28)
include("${SRC}/src/os/linux/program.cmake")
xspe_linux_programs("${SRC}/src/sys" programs)
if(NOT programs)
    message(FATAL_ERROR "No Linux program machines found")
endif()
foreach(name IN LISTS programs)
    set(dir "${ROOT}/${name}")
    set(TRIPLE "${${name}_TARGET}")
    message(STATUS "Testing ${name} on ${${name}_BOARD} with ${TRIPLE}")
    execute_process(COMMAND "${CMAKE_COMMAND}" -S "${SRC}" -B "${dir}" -G Ninja
        "-DCMAKE_SYSTEM_NAME=${CMAKE_HOST_SYSTEM_NAME}" "-DCMAKE_SYSTEM_PROCESSOR=${PROCESSOR}"
        "-DCMAKE_C_COMPILER=${CC}" "-DXSPE_HOST_CTIL=${CTIL}" "-DXSPE_MACHINE=${name}"
        -DCMAKE_BUILD_TYPE=RelWithDebInfo -DXSPE_ENABLE_TESTING=OFF -DXSPE_BUILD_XCC=OFF
        -DXSPE_WITH_SDL3=OFF -DXSPE_GPU=sw "-DCPM_SOURCE_CACHE=${CPM}"
        "-DXSPE_CTIL_CACHE=${CACHE_DIR}" "-DXSPE_SEARCH_CACHE=${SEARCH_DIR}"
        COMMAND_ERROR_IS_FATAL ANY)
    execute_process(COMMAND "${CMAKE_COMMAND}" --build "${dir}" --target kit COMMAND_ERROR_IS_FATAL ANY)
    file(GLOB kits "${dir}/kit.*.hle")
    list(LENGTH kits count)
    if(NOT count EQUAL 1)
        message(FATAL_ERROR "${name}: expected one HLE kit, found ${kits}")
    endif()
    set(KIT "${kits}")
    set(OUT "${dir}/linux-line")
    include("${CMAKE_CURRENT_LIST_DIR}/line.cmake")
endforeach()
