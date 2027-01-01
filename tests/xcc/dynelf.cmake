# SPDX-License-Identifier: GPL-3.0-or-later
# Link and execute through the system ELF interpreter. Only the fixture uses the build compiler.
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
find_program(READELF readelf REQUIRED)
if(MODE STREQUAL "own")
    # --own-libc: the program prints by xcc's vprintf (a host's would refuse xcc's va_list), calls a shared library and
    # has a thread, by the runtime that the link leaves beside it (cbcaot --shared-runtime)
    file(WRITE "${OUT}/fixture.c" "int adjust(int n) { return n + 7; }\n")
    execute_process(COMMAND "${CC}" -shared -fPIC -nostdlib -Wl,-soname,libfixture.so.1
        "${OUT}/fixture.c" -o "${OUT}/libfixture.so.1" COMMAND_ERROR_IS_FATAL ANY)
    file(WRITE "${OUT}/main.c" [=[
#include <pthread.h>
#include <stdarg.h>
#include <stdio.h>
int adjust(int);
static void *add(void *p) { *(int *)p = adjust(*(int *)p); return p; }
static void say(const char *f, ...) { va_list a; va_start(a, f); vprintf(f, a); va_end(a); }
int main(void) {
    pthread_t t;
    void *back = 0;
    int n = 28;
    if (pthread_create(&t, 0, add, &n) || pthread_join(t, &back) || back != &n) return 1;
    say("own %d\n", adjust(n));
    return 37;
}
]=])
    execute_process(COMMAND "${XCC}" --syslib -static --own-libc "${OUT}/main.c" "${OUT}/libfixture.so.1" -lm
        -o "${OUT}/exe" COMMAND_ERROR_IS_FATAL ANY)
    execute_process(COMMAND "${READELF}" -W -d "${OUT}/exe" OUTPUT_VARIABLE headers COMMAND_ERROR_IS_FATAL ANY)
    if(NOT headers MATCHES "libfixture.so.1" OR headers MATCHES "libc.so.6|libm.so")
        message(FATAL_ERROR "--own-libc must need libfixture.so.1 and the runtime alone:\n${headers}")
    endif()
    if(NOT headers MATCHES "NEEDED[^\n]*libcbcaot_lib_x64.so" OR NOT EXISTS "${OUT}/libcbcaot_lib_x64.so")
        message(FATAL_ERROR "--own-libc with a shared library must take its runtime from the library beside it:\n${headers}")
    endif()
    execute_process(COMMAND "${CMAKE_COMMAND}" -E env "LD_LIBRARY_PATH=${OUT}" "${OUT}/exe"
        RESULT_VARIABLE rc OUTPUT_VARIABLE out)
    if(NOT rc EQUAL 37 OR NOT out STREQUAL "own 42\n")
        message(FATAL_ERROR "--own-libc program returned ${rc} and printed '${out}'")
    endif()
    return()
endif()
if(MODE STREQUAL "custom")
    file(WRITE "${OUT}/fixture.c" [=[
int delta = 7;
int adjust(int n, int b, int c, int d, int e, int f, int g, int h, int i) {
    return n + delta + g + 2*h + 3*i;
}
]=])
    execute_process(COMMAND "${CC}" -shared -fPIC -Wl,-soname,libfixture.so.1
        "${OUT}/fixture.c" -o "${OUT}/libfixture.so.1" COMMAND_ERROR_IS_FATAL ANY)
    file(WRITE "${OUT}/libgroup.so" "/* local group */ GROUP ( members.ld )")
    file(WRITE "${OUT}/members.ld" "INPUT ( libfixture.so.1 )")
    file(WRITE "${OUT}/main.c" [=[
extern int puts(const char *);
extern int delta;
extern int adjust(int, int, int, int, int, int, int, int, int);
int main(void) {
    delta = 12;
    if (adjust(16, 0, 0, 0, 0, 0, 1, 2, 3) != 42) return 1;
    puts("custom");
    return 37;
}
]=])
    set(libs "-L${OUT}" -lgroup)
    set(needed libfixture.so.1)
    set(symbol adjust)
else()
    file(WRITE "${OUT}/main.c" [=[
extern double cos(double);
extern void *dlopen(const char *, int);
extern int dlclose(void *);
extern int puts(const char *);
int main(void) {
    void *handle = dlopen("libm.so.6", 2);
    volatile double x = cos(0.0);
    if (!handle || x != 1.0 || dlclose(handle)) return 2;
    /* Narrow a resident double in place on the baseline SSE2 path. */
    if ((float)(x + x) != 2.0f) return 3;
    puts("system");
    return 37;
}
]=])
    set(libs -march=x86-64 -lm -ldl -lc)
    set(needed libm.so.6)
    set(symbol cos)
endif()
execute_process(COMMAND "${XCC}" "${OUT}/main.c" ${libs} -o "${OUT}/exe" COMMAND_ERROR_IS_FATAL ANY)
execute_process(COMMAND "${READELF}" -W -l -d -r -D "${OUT}/exe"
    OUTPUT_VARIABLE headers COMMAND_ERROR_IS_FATAL ANY)
foreach(item INTERP ld-linux-x86-64.so.2 DYNAMIC NEEDED libc.so.6 ${needed} SYMTAB STRTAB HASH RELA
        R_X86_64_RELATIVE "R_X86_64_GLOB_DAT.*${symbol}")
    if(NOT headers MATCHES "${item}")
        message(FATAL_ERROR "Missing ${item} in ${headers}")
    endif()
endforeach()
execute_process(COMMAND "${CMAKE_COMMAND}" -E env "LD_LIBRARY_PATH=${OUT}" "${OUT}/exe"
    RESULT_VARIABLE rc OUTPUT_VARIABLE out)
if(NOT rc EQUAL 37 OR NOT out STREQUAL "${MODE}\n")
    message(FATAL_ERROR "Dynamic ${MODE} program returned ${rc} and printed '${out}'")
endif()
if(MODE STREQUAL "custom")
    # A versioned DSO path without the script takes the same import path.
    execute_process(COMMAND "${XCC}" --standalone "${OUT}/main.c" "${OUT}/libfixture.so.1"
        -o "${OUT}/direct" COMMAND_ERROR_IS_FATAL ANY)
    execute_process(COMMAND "${CMAKE_COMMAND}" -E env "LD_LIBRARY_PATH=${OUT}" "${OUT}/direct"
        RESULT_VARIABLE rc OUTPUT_VARIABLE out)
    if(NOT rc EQUAL 37 OR NOT out STREQUAL "custom\n")
        message(FATAL_ERROR "Direct DSO link returned ${rc} and printed '${out}'")
    endif()
    file(WRITE "${OUT}/missing.c" "int missing(void); int main(void) { return missing(); }")
    execute_process(COMMAND "${XCC}" "${OUT}/missing.c" ${libs} -o "${OUT}/unknown"
        RESULT_VARIABLE rc ERROR_VARIABLE err)
    if(rc EQUAL 0 OR NOT err MATCHES "no shared definition of missing")
        message(FATAL_ERROR "Expected an unresolved import diagnostic, got '${err}'")
    endif()
endif()
