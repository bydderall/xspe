# SPDX-License-Identifier: GPL-3.0-or-later
# End-to-end test of cbcaot_a64 --shared (tools/cbcaot/elfso.lisp, N2c):
#   1. Compiles tests/xcc/exec.c + tools/xcc/libc/*.c for aarch64-aapcs with xcc --native --exe.
#   2. Runs cbcaot_a64 --shared to emit an AArch64 ET_DYN shared library (default DT_NEEDED libcbcaot_lib_a64.so)
#      and verifies every ELF header, PHDR, SHDR, .dynamic, .dynsym, SysV .hash, .gnu.hash, .rela.dyn,
#      CBCLINK1 table, cbc_aot_main stub, and .plt stub via a64shared.py.
#   3. Verifies --needed overrides DT_NEEDED, x86-64 cbcaot --shared writes an x86-64 ET_DYN file that needs
#      libcbcaot_lib_x64.so, and --exec + --shared is refused.
#   4. On the host whose runtime is built natively (LIBRT: AArch64's, LIBRT_X64: x86-64's), compiles a dlopen runner,
#      chmod 444s the .so, calls cbc_aot_main(argc, argv, envp), and checks stdout and exit code 7.
# cmake -DXCC=... -DCBCAOT=... -DCBCAOT_A64=... -DPYTHON=... -DSRC=<source tree> -DOUT=<dir> [-DLIBRT=...] [-DLIBRT_X64=...] [-DCC=...] -P a64shared.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
# read-only since the last run (4.)
file(REMOVE "${OUT}/libexec.so" "${OUT}/libexec_x64.so")

file(GLOB libc_srcs "${SRC}/tools/xcc/libc/*.c" "${SRC}/src/os/*/libc/*.c")
list(FILTER libc_srcs EXCLUDE REGEX "/calls\\.c$")
list(SORT libc_srcs)
set(img "${OUT}/exec.img")
execute_process(COMMAND "${XCC}" -t aarch64-aapcs --native --exe "${img}" "${SRC}/tests/xcc/exec.c" ${libc_srcs}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -t aarch64-aapcs --native --exe exec.c failed (${rc}):\n${out}${err}")
endif()

# 1. Default DT_NEEDED (libcbcaot_lib_a64.so)
set(so_default "${OUT}/libexec.so")
execute_process(COMMAND "${CBCAOT_A64}" --shared "${so_default}" "${img}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_a64 --shared failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND "${PYTHON}" "${SRC}/tests/xcc/a64shared.py" "${so_default}" "libcbcaot_lib_a64.so"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "a64shared.py default verification failed (${rc}):\n${out}${err}")
endif()

# The compiler driver used for an on-device kit must select the same ELF writer.
set(driver_so "${OUT}/driver.so")
execute_process(COMMAND "${XCC}" -t aarch64-aapcs -static --aot-shared --cbcaot-a64 "${CBCAOT_A64}"
    "${SRC}/tests/xcc/exec.c" -o "${driver_so}" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 120)
execute_process(COMMAND "${PYTHON}" "${SRC}/tests/xcc/a64shared.py" "${driver_so}" libcbcaot_lib_a64.so
    COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)

# --own-libc: xcc's library stays, and a shared library gives only the name that is neither's (a DT_NEEDED of its
# own, after the runtime's). Without it a shared input takes the host's library, which -static refuses.
set(fixture "${OUT}/libfixture.so")
execute_process(COMMAND "${PYTHON}" "${SRC}/tests/xcc/elfstub.py" "${fixture}" libfixture.so fixture_add
    COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
file(WRITE "${OUT}/own.c" [=[
#include <stdarg.h>
#include <stdio.h>
int fixture_add(int);
static void say(const char *f, ...) { va_list a; va_start(a, f); vprintf(f, a); va_end(a); }
int main(void) { say("%d\n", fixture_add(1)); return 0; }
]=])
set(own_link "${XCC}" -t aarch64-aapcs -static --aot-shared --cbcaot-a64 "${CBCAOT_A64}" "${OUT}/own.c" "${fixture}")
execute_process(COMMAND ${own_link} --own-libc -o "${OUT}/own.so" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 120)
execute_process(COMMAND "${PYTHON}" "${SRC}/tests/xcc/a64shared.py" "${OUT}/own.so" libcbcaot_lib_a64.so,libfixture.so fixture_add
    COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
execute_process(COMMAND ${own_link} -o "${OUT}/nown.so" OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT err MATCHES "conflicts with -static")
    message(FATAL_ERROR "expected a shared input with -static and no --own-libc to be refused (rc=${rc}):\n${out}${err}")
endif()

# A host call's words past X0..X7 lie at [SP] up, SP 16-byte aligned (AAPCS64): sub sp, sp, #16; str x16, [sp, #8],
# the last one first; str x16, [sp]; the call; add sp, sp, #16. A float past the registers is refused by name.
execute_process(COMMAND "${PYTHON}" "${SRC}/tests/xcc/elfstub.py" "${OUT}/libwide.so" libwide.so fixture_ten fixture_nine
    COMMAND_ERROR_IS_FATAL ANY TIMEOUT 60)
file(WRITE "${OUT}/ten.c" [=[
int fixture_ten(int, int, int, int, int, int, int, int, int, int);
int main(void) { return fixture_ten(1, 2, 3, 4, 5, 6, 7, 8, 9, 10); }
]=])
set(wide_link "${XCC}" -t aarch64-aapcs -static --aot-shared --cbcaot-a64 "${CBCAOT_A64}" --own-libc "${OUT}/libwide.so")
execute_process(COMMAND ${wide_link} "${OUT}/ten.c" -o "${OUT}/ten.so" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 120)
file(READ "${OUT}/ten.so" code HEX)
# little-endian words; the guest passed eight in registers, so both are loaded from the area r9 points to:
# ldr x16, [x17] and ldr x16, [x17, #8]
foreach(word ff4300d1 300640f9 f00700f9 300240f9 f00300f9 ff430091)
    if(NOT code MATCHES "${word}")
        message(FATAL_ERROR "no ${word} in ${OUT}/ten.so: the ten-argument host call did not use the stack")
    endif()
endforeach()
file(WRITE "${OUT}/nine.c" [=[
int fixture_nine(double, double, double, double, double, double, double, double, double);
int main(void) { return fixture_nine(1, 2, 3, 4, 5, 6, 7, 8, 9); }
]=])
execute_process(COMMAND ${wide_link} "${OUT}/nine.c" -o "${OUT}/nine.so" OUTPUT_VARIABLE out ERROR_VARIABLE err
    RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${out}${err}" MATCHES "arguments exceed host register count")
    message(FATAL_ERROR "expected nine doubles to be refused (rc=${rc}):\n${out}${err}")
endif()

# 2. Custom --needed override
set(so_custom "${OUT}/libcustom.so")
execute_process(COMMAND "${CBCAOT_A64}" --needed libcustom_rt.so --shared "${so_custom}" "${img}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_a64 --needed --shared failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND "${PYTHON}" "${SRC}/tests/xcc/a64shared.py" "${so_custom}" "libcustom_rt.so"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "a64shared.py --needed verification failed (${rc}):\n${out}${err}")
endif()

# 3. The same program for x86-64, with x86-64's runtime by default; --exec + --shared refused
if(CBCAOT)
    set(img_x64 "${OUT}/exec_x64.img")
    set(so_x64 "${OUT}/libexec_x64.so")
    execute_process(COMMAND "${XCC}" --native --exe "${img_x64}" "${SRC}/tests/xcc/exec.c" ${libc_srcs}
        COMMAND_ERROR_IS_FATAL ANY TIMEOUT 120)
    execute_process(COMMAND "${CBCAOT}" --shared "${so_x64}" "${img_x64}" COMMAND_ERROR_IS_FATAL ANY TIMEOUT 120)
    file(READ "${so_x64}" head OFFSET 16 LIMIT 4 HEX)
    file(STRINGS "${so_x64}" needed REGEX "^libcbcaot_lib_[a-z0-9]+\\.so$")
    if(NOT head STREQUAL "03003e00" OR NOT needed STREQUAL "libcbcaot_lib_x64.so")
        message(FATAL_ERROR "cbcaot --shared wrote e_type and e_machine ${head} (not 03003e00), needing '${needed}'")
    endif()
endif()
execute_process(COMMAND "${CBCAOT_A64}" --exec "${OUT}/bad_both" --shared "${OUT}/bad_both.so" "${img}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
if(rc EQUAL 0 OR NOT "${err}" MATCHES "cannot be combined")
    message(FATAL_ERROR "expected --exec + --shared to be refused (rc=${rc}):\n${out}${err}")
endif()

# 4. dlopen + cbc_aot_main on the host whose runtime is built natively
function(run_library rt so)
    get_filename_component(rt_dir "${rt}" DIRECTORY)
    set(runner_c "${OUT}/runner.c")
    file(WRITE "${runner_c}" [=[
#include <dlfcn.h>
#include <stdio.h>
extern char **environ;
int main(int argc, char **argv)
{
    void *h = dlopen(argv[1], RTLD_NOW);
    if (!h) { fprintf(stderr, "dlopen: %s\n", dlerror()); return 10; }
    int (*entry)(int, char **, char **) = (int (*)(int, char **, char **))dlsym(h, "cbc_aot_main");
    if (!entry) { fprintf(stderr, "dlsym: %s\n", dlerror()); return 11; }
    return entry(argc - 1, argv + 1, environ);
}
]=])
    execute_process(COMMAND "${CC}" -O2 "${runner_c}" -o "${OUT}/runner" -ldl
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "failed to build native dlopen runner (${rc}):\n${out}${err}")
    endif()
    file(CHMOD "${so}" PERMISSIONS OWNER_READ GROUP_READ WORLD_READ)
    # an executable's RUNPATH is not for what its libraries need, and the library has none
    execute_process(COMMAND "${CMAKE_COMMAND}" -E env "LD_LIBRARY_PATH=${rt_dir}" "${OUT}/runner" "${so}" 9 12 15
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 7 OR NOT "${out}" STREQUAL "exec: 4 arguments, 9, sum/3 12, 1/argc 0.250\n")
        message(FATAL_ERROR "native dlopen cbc_aot_main mismatch (rc=${rc}):\nstdout: ${out}\nstderr: ${err}")
    endif()
endfunction()
if(LIBRT AND CC)
    run_library("${LIBRT}" "${so_default}")
endif()
if(LIBRT_X64 AND CC AND CBCAOT)
    run_library("${LIBRT_X64}" "${so_x64}")
endif()
