# SPDX-License-Identifier: GPL-3.0-or-later
# Derived OS libc overlays for lv2 (__PS3__) and horizon (Switch) on xcc's own C library with zero host
# syslibs: header/layer isolation, cross-target compilation, and freestanding native execution via
# cbcaot --exec (static ELF, no PT_INTERP, PATH=/nonexistent).
# cmake -DXCC=... -DCBCAOT=... -DSRC=<tree> -DOUT=<dir> [-DRUN=ON] -P oslibc.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(bad)

function(run ok want)
    execute_process(COMMAND ${ARGN} WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(rc EQUAL 0)
        set(was ON)
    else()
        set(was OFF)
    endif()
    set(at 0)
    if(NOT want STREQUAL "")
        string(FIND "${o}${e}" "${want}" at)
    endif()
    if(NOT was STREQUAL ok OR at EQUAL -1)
        set(bad "${bad}${ARGN}\ngave ${rc}, not '${want}':\n${o}${e}\n" PARENT_SCOPE)
    endif()
endfunction()

# 1. Isolation without --syslib: OS headers and overlay functions stay hidden
file(WRITE ${OUT}/iso_lv2.c "#include <lv2/sys.h>\nint main(void) { return 0; }\n")
file(WRITE ${OUT}/iso_hz.c "#include <horizon/svc.h>\nint main(void) { return 0; }\n")
file(WRITE ${OUT}/iso_strlcpy.c "#include <string.h>\nint main(void) { char b[4]; return (int)strlcpy(b, \"a\", 4); }\n")
run(OFF "not of the C standard, and --syslib gives" ${XCC} --os=lv2 -c iso_lv2.c -o iso_lv2.o)
run(OFF "not of the C standard, and --syslib gives" ${XCC} --os=horizon -c iso_hz.c -o iso_hz.o)
run(OFF "not of the C standard, and --syslib gives" ${XCC} --os=horizon -c iso_strlcpy.c -o iso_strlcpy.o)

# 2. Cross-OS isolation with --syslib: each OS sees only its own headers and derived tables
file(WRITE ${OUT}/probe_hdrs.c "
#if __has_include(<lv2/sys.h>)
lv2
#endif
#if __has_include(<horizon/svc.h>)
horizon
#endif
")
foreach(c "lv2|lv2" "horizon|horizon" "linux|")
    string(REPLACE "|" ";" c "${c}")
    list(GET c 0 os)
    list(GET c 1 want)
    execute_process(COMMAND ${XCC} --os=${os} --syslib -E -P probe_hdrs.c WORKING_DIRECTORY ${OUT}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    string(STRIP "${o}" w)
    if(NOT rc EQUAL 0 OR NOT w STREQUAL want)
        string(APPEND bad "probe_hdrs --os=${os}: rc=${rc} got '${w}', want '${want}'\n${e}\n")
    endif()
endforeach()

# 3. Target programs for lv2 (__PS3__) and horizon
file(WRITE ${OUT}/prog_lv2.c "
#ifndef __PS3__
#error missing __PS3__
#endif
#include <lv2/sys.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/process.h>
#include <sys/sys_time.h>
#include <sys/timer.h>
#include <sys/tty.h>
_Static_assert(LV2_NR_sys_tty_write == 403 && LV2_ARGS_sys_tty_write == 4, \"lv2 tty\");
_Static_assert(LV2_NR__sys_process_exit == 22 && LV2_ARGS__sys_process_exit == 3, \"lv2 exit\");
_Static_assert(LV2_NR_sys_time_get_current_time == 145 && LV2_ARGS_sys_time_get_current_time == 2, \"lv2 time\");
static void must_not_run(void) { _Exit(99); }
int main(void) {
    char buf[16], tmp[8];
    char *end;
    int64_t sec = 0, nsec = 0;
    uint32_t wrote = 0;
    atexit(must_not_run);
    if (strlcpy(buf, \"hello\", 4) != 5 || strcmp(buf, \"hel\") != 0) return 1;
    if (strlcat(buf, \"world\", sizeof buf) != 8 || strcmp(buf, \"helworld\") != 0) return 2;
    end = stpcpy(tmp, \"ps3\");
    if (end != tmp + 3 || strcmp(tmp, \"ps3\") != 0) return 3;
    explicit_bzero(tmp, sizeof tmp);
    for (size_t i = 0; i < sizeof tmp; i++) if (tmp[i] != 0) return 4;
    if (sys_time_get_current_time(&sec, &nsec) != 0 || sec <= 0 || nsec < 0) return 5;
    if (sys_timer_usleep(1000) != 0) return 6;
    if (sys_tty_write(1, \"lv2 ok\\n\", 7, &wrote) != 0 || wrote != 7) return 7;
    sys_process_exit(0);
}
")

file(WRITE ${OUT}/prog_hz.c "
#if !defined(__HORIZON__) || !defined(__SWITCH__)
#error missing Horizon macros
#endif
#include <horizon/svc.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
_Static_assert(HZ_SVCNO_SetHeapSize == 1, \"hz heap\");
_Static_assert(HZ_SVCNO_ExitProcess == 7, \"hz exit\");
_Static_assert(HZ_SVCNO_SleepThread == 11, \"hz sleep\");
static void must_not_run(void) { _Exit(99); }
int main(void) {
    char buf[12], sec[8];
    char *p;
    atexit(must_not_run);
    if (strlcpy(buf, \"horizon\", 5) != 7 || strcmp(buf, \"hori\") != 0) return 1;
    if (strlcat(buf, \"os\", sizeof buf) != 6 || strcmp(buf, \"horios\") != 0) return 2;
    p = stpcpy(buf, \"nx\");
    if (p != buf + 2 || strcmp(buf, \"nx\") != 0) return 3;
    if (memset_s(sec, sizeof sec, 0x5A, 4) != 0) return 4;
    for (int i = 0; i < 4; i++) if ((unsigned char)sec[i] != 0x5A) return 5;
    if (memset_s(sec, sizeof sec, 0xA5, sizeof sec + 3) != 22) return 6;
    for (size_t i = 0; i < sizeof sec; i++) if ((unsigned char)sec[i] != 0xA5) return 7;
    if (memset_s(NULL, 4, 0, 4) != 22) return 8;
    svcSleepThread(0);
    svcSleepThread(-1);
    svcSleepThread(-2);
    svcSleepThread(100000);
    puts(\"horizon ok\");
    fflush(stdout);
    svcExitProcess();
}
")

# Cross-target object compilation with each platform's real ABI
file(WRITE ${OUT}/lv2_ppc64.c "
#include <lv2/sys.h>
#include <string.h>
#include <sys/tty.h>
_Static_assert(LV2_NR_sys_tty_write == 403 && LV2_ARGS_sys_tty_write == 4, \"lv2 tty\");
size_t copy_it(char *d, const char *s, size_t n) { return strlcpy(d, s, n); }
")
run(ON "" ${XCC} -t ppc64-elf --os=lv2 --syslib -c lv2_ppc64.c -o prog_lv2_ppc64.o)
run(ON "" ${XCC} -t aarch64-aapcs --os=horizon --syslib -c prog_hz.c -o prog_hz_a64.o)

# 4. End-to-end freestanding native execution via xcc + cbcaot --exec (zero host syslibs, PATH=/nonexistent)
if(RUN)
    file(GLOB libc_core "${SRC}/tools/xcc/libc/*.c")
    list(SORT libc_core)
    set(libc_unix "${SRC}/src/os/unix/libc/system.c")

    foreach(case "lv2|prog_lv2.c|lv2 ok\n" "horizon|prog_hz.c|horizon ok\n")
        string(REPLACE "|" ";" case "${case}")
        list(GET case 0 os)
        list(GET case 1 src)
        list(GET case 2 want)
        set(obj "${OUT}/run_${os}.o")
        set(img "${OUT}/run_${os}.img")
        set(exe "${OUT}/run_${os}")
        execute_process(COMMAND ${CMAKE_COMMAND} -E env PATH=/nonexistent
            ${XCC} -t x86_64-sysv --os=${os} --syslib --native -c ${src} -o ${obj}
            WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            string(APPEND bad "xcc --os=${os} --syslib -c failed (${rc}):\n${o}${e}\n")
            continue()
        endif()
        execute_process(COMMAND ${CMAKE_COMMAND} -E env PATH=/nonexistent
            ${XCC} -t x86_64-sysv --os=${os} --syslib --native --exe ${img} ${obj} ${libc_core} ${libc_unix}
            WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            string(APPEND bad "xcc --os=${os} --native --exe failed (${rc}):\n${o}${e}\n")
            continue()
        endif()
        execute_process(COMMAND ${CMAKE_COMMAND} -E env PATH=/nonexistent
            ${CBCAOT} --exec ${exe} ${img}
            WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            string(APPEND bad "cbcaot --exec for ${os} failed (${rc}):\n${o}${e}\n")
            continue()
        endif()
        # Verify static ELF (ET_EXEC, PT_PHDR then PT_LOAD, no dynamic interpreter / host libc)
        file(READ ${exe} head LIMIT 124 HEX)
        string(SUBSTRING "${head}" 0 8 magic)
        string(SUBSTRING "${head}" 128 8 ph0)
        string(SUBSTRING "${head}" 240 8 ph1)
        if(NOT magic STREQUAL "7f454c46" OR NOT ph0 STREQUAL "06000000" OR NOT ph1 STREQUAL "01000000")
            string(APPEND bad "${exe} is not a freestanding static ELF: ${head}\n")
            continue()
        endif()
        file(CHMOD ${exe} PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
        execute_process(COMMAND ${exe} WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0 OR NOT o STREQUAL want OR NOT e STREQUAL "")
            string(APPEND bad "${exe} exited ${rc} (want 0), out='${o}' err='${e}', want='${want}'\n")
        endif()
    endforeach()
endif()

if(bad)
    message(FATAL_ERROR "${bad}")
endif()
