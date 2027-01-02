# SPDX-License-Identifier: GPL-3.0-or-later
# The programs randprog.py writes for SEEDS print the same at xcc -O2 as built by the host's compiler. The seeds
# hold every kind of statement the generator writes; they overflow signed integers on purpose. KNOWN's programs are also
# about objects that nobody writes.
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
set(SEEDS 17 38 51 82 85 121 122 125 128 132 136 150 160 171 173 175 176 183 186 195 198 199 200 214 216 230 234 236
    243 244 270 289 312 318 330 340 398 415 426 430 433 442 444 463 475)

function(run seed out)
    execute_process(COMMAND ${ARGN} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "seed ${seed}: ${ARGN} failed (rc=${rc}):\n${e}")
    endif()
    set(${out} "${o}" PARENT_SCOPE)
endfunction()

set(KNOWN 1 4 9 33 42 46 73 99 108 113 246 356 382)
list(TRANSFORM KNOWN APPEND " known")
foreach(seed ${SEEDS} ${KNOWN})
    separate_arguments(what UNIX_COMMAND "${seed}")
    execute_process(COMMAND "${PYTHON}" "${GEN}" ${what} OUTPUT_FILE "${OUT}/t.c" RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "seed ${seed}: ${GEN} failed (rc=${rc})")
    endif()
    run(${seed} ignored "${CC}" -w -O1 -fwrapv -fno-strict-aliasing -o "${OUT}/cc" "${OUT}/t.c")
    run(${seed} want "${OUT}/cc")
    run(${seed} ignored "${XCC}" -O2 -o "${OUT}/x" "${OUT}/t.c")
    run(${seed} got "${OUT}/x")
    if(NOT got STREQUAL want)
        message(FATAL_ERROR "seed ${seed} (program left in ${OUT}/t.c): xcc -O2 printed\n${got}\nand the host's compiler\n${want}")
    endif()
endforeach()
