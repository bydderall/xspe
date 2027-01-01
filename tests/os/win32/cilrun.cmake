# SPDX-License-Identifier: GPL-3.0-or-later
# Managed programs in the win32 kit, assembled on every run by cilprog.lisp (the files are a side effect of the
# evaluation, so a cached transcript cannot stand in for it), each with its exit code and a line of its output.
# cmake -DCTIL=... -DCTIL_OPTS=... -DINPUT=<files split by |> -DKIT=... -DSRC=<tests/os/win32> -DOUT=... -P cilrun.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
string(REPLACE "|" ";" INPUT "${INPUT}")
foreach(f hello.exe hello32.exe native.exe dxdev.exe mlib.dll uselib.exe)
    file(REMOVE ${OUT}/${f})
endforeach()
execute_process(COMMAND ${CTIL} ${CTIL_OPTS} --eval ${INPUT} ${SRC}/cliasm.lisp ${SRC}/cilprog.lisp
    WORKING_DIRECTORY ${OUT} OUTPUT_FILE ${OUT}/cilprog.log COMMAND_ERROR_IS_FATAL ANY)
function(run name code line)
    execute_process(COMMAND ${KIT} --no-gpu --deterministic --headless ${OUT}/${name}.exe WORKING_DIRECTORY ${OUT}
        OUTPUT_FILE ${OUT}/${name}.log ERROR_FILE ${OUT}/${name}.err RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL code)
        message(FATAL_ERROR "${name}.exe exited with ${rc}, not ${code}: ${OUT}/${name}.log")
    endif()
    if(NOT line STREQUAL "")
        file(READ ${OUT}/${name}.log log)
        string(FIND "${log}" "${line}" at)
        if(at LESS 0)
            message(FATAL_ERROR "${name}.exe: no \"${line}\" in ${OUT}/${name}.log")
        endif()
    endif()
endfunction()
run(hello 42 "hello managed")
run(hello32 42 "hello managed")
run(native 114 "")
run(dxdev 7 "")
run(uselib 43 "mlib attached")
message(STATUS "PASS: managed programs")
