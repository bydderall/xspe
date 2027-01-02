# SPDX-License-Identifier: GPL-3.0-or-later
# xspe_inputs_exist(name input...): stops the configure where test NAME's list has a file that the source tree has not:
# else the test alone says so, when somebody runs it. What the build itself makes is not there yet
function(xspe_inputs_exist name)
    foreach(f IN LISTS ARGN)
        if(NOT EXISTS "${f}")
            string(FIND "${f}" "${PROJECT_SOURCE_DIR}/" in_source)
            string(FIND "${f}" "${PROJECT_BINARY_DIR}/" in_build)
            if(in_source EQUAL 0 AND NOT in_build EQUAL 0)
                message(SEND_ERROR "test ${name}: its list of files has ${f}, which does not exist")
            endif()
        endif()
    endforeach()
endfunction()
