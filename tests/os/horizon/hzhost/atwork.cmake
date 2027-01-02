# SPDX-License-Identifier: GPL-3.0-or-later
# atwork.cmake: run KIT on ROOT's atwork.nro, which computes for 2.2 s: its screen shows three pictures, each another, and
# the program returns to its loader with no handle left. -DKIT, -DROOT.
cmake_minimum_required(VERSION 3.28)
set(dir ${ROOT}/dumped)
file(REMOVE_RECURSE ${dir})
file(MAKE_DIRECTORY ${dir})
execute_process(COMMAND ${KIT} --headless --dump-frames ${dir} --fs-root ${ROOT} ${ROOT}/nx/sdmc/switch/atwork.nro
    OUTPUT_VARIABLE out ERROR_VARIABLE out RESULT_VARIABLE rc)
if(NOT out MATCHES "atwork: the work is done" OR out MATCHES "returned to its loader with [0-9]+ handles")
    message(FATAL_ERROR "the program did not end as it should (${rc}):\n${out}")
endif()
file(GLOB shown ${dir}/*.ppm)
set(sums)
foreach(f ${shown})
    file(SHA256 ${f} s)
    list(APPEND sums ${s})
endforeach()
list(REMOVE_DUPLICATES sums)
list(LENGTH sums n)
if(NOT n EQUAL 3)
    message(FATAL_ERROR "the screen showed ${n} different pictures, and awaited are 3:\n${out}")
endif()
