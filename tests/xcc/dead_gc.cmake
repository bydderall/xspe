# SPDX-License-Identifier: GPL-3.0-or-later
# Whole-program dead-function/global GC + word-wide string.c test:
# 1. Verifies dead_gc.c (constructors, weak override/fallback, address-taken callbacks,
#    unreferenced CBCDISP1 dispatch descriptor, word-wide/SWAR string.c edge cases) executes cleanly.
# 2. Verifies dead functions/globals and uncalled libc functions are pruned from the lowered CBC image.
# 3. On Linux, verifies minimal <stdio.h> --standalone binary shrinks well under 256 KiB (down from 939 KiB).
# cmake -DXCC=... -DSTUB=... -DINC=... -DSRC=... -DOUT=... -P dead_gc.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})

file(WRITE ${OUT}/weak_strong.c "int gc_weak_overridden(int x) { return x + 99; }\n")

# 1. Build and run full executable
execute_process(COMMAND ${XCC} --syslib -I ${INC} ${SRC} ${OUT}/weak_strong.c -o ${OUT}/dead_gc
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc dead_gc.c link failed (${rc}):\n${o}${e}")
endif()

execute_process(COMMAND ${OUT}/dead_gc
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT o MATCHES "dead_gc ok")
    message(FATAL_ERROR "dead_gc run failed (${rc}):\n${o}${e}")
endif()

# 2. Inspect lowered CBC image via stub cbcaot: dead symbols & uncalled libc functions must be pruned
execute_process(COMMAND ${XCC} --syslib --cbcaot ${STUB} -I ${INC} ${SRC} ${OUT}/weak_strong.c -o ${OUT}/dead_gc.cbc
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc stub dead_gc.c failed (${rc}):\n${o}${e}")
endif()

file(STRINGS ${OUT}/dead_gc.cbc dead_hits
    REGEX "dead_extern_fn|dead_static_fn|dead_extern_blob|dead_static_blob|unw_dead|pthread_create|strtod|qsort")
if(dead_hits)
    message(FATAL_ERROR "GC failed to prune dead symbols from image: ${dead_hits}")
endif()

file(STRINGS ${OUT}/dead_gc.cbc live_hits
    REGEX "gc_used_sentinel|gc_disp_target|gc_weak_overridden|gc_ctor_init|unw_live")
if(NOT live_hits MATCHES "gc_used_sentinel" OR NOT live_hits MATCHES "gc_disp_target"
   OR NOT live_hits MATCHES "gc_weak_overridden" OR NOT live_hits MATCHES "gc_ctor_init")
    message(FATAL_ERROR "GC pruned a live root symbol: ${live_hits}")
endif()
# an object that may change after all keeps both arms, and so does one whose arm is entered by a label or a case
foreach(name volatile taken table stepped used label case kept twice through)
    if(NOT live_hits MATCHES "unw_live_${name}")
        message(FATAL_ERROR "an arm that runs is gone: unw_live_${name}")
    endif()
endforeach()

# 3. Minimal <stdio.h> standalone executable size check (Linux x86-64)
if(CMAKE_HOST_SYSTEM_NAME STREQUAL "Linux")
    file(WRITE ${OUT}/mini_hello.c "#include <stdio.h>\nint main(void) { puts(\"hello gc\"); return 0; }\n")
    execute_process(COMMAND ${XCC} --standalone ${OUT}/mini_hello.c -o ${OUT}/mini_hello
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc --standalone mini_hello.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND ${OUT}/mini_hello
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0 OR NOT o MATCHES "hello gc")
        message(FATAL_ERROR "mini_hello run failed (${rc}):\n${o}${e}")
    endif()
    file(SIZE ${OUT}/mini_hello mini_sz)
    if(mini_sz GREATER 262144)
        message(FATAL_ERROR "mini_hello --standalone size ${mini_sz} B exceeds 256 KiB (GC not shrinking libc)")
    endif()
endif()
