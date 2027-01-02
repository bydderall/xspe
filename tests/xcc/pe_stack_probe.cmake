# SPDX-License-Identifier: GPL-3.0-or-later
# Regression test for Windows PE/COFF 4 KiB guard-page stack probing (#6407):
#   1. x86-64 PE/COFF --tu-obj emits a 4 KiB probe loop (subq $0x1000, %rsp + testl %eax, (%rsp))
#      in direct and fresh entries for frames >= 4 KiB, and omits it for small frames and ELF output.
#   2. AArch64 PE/COFF --tu-obj emits a 4 KiB probe loop (sub sp, sp, #0x1, lsl #12 + ldr xzr, [sp])
#      in direct and fresh entries for frames >= 4 KiB, and omits it for ELF output.
#   3. On Windows with a C compiler, links the x86-64 COFF object into a native executable that runs
#      bigframe (32 KiB) and bigrec (5 * 16 KiB = 80 KiB) on a fresh CreateThread (4 KiB initial
#      commit) and also runs a full xcc-linked PE executable with the same functions.
# cmake -DXCC=... -DCBCAOT=... [-DCBCAOT_A64=...] [-DCC=...] -DSRC=... -DOUT=... -P pe_stack_probe.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

set(probe_c "${SRC}/tests/xcc/pe_stack_probe.c")
find_program(LLVM_OBJDUMP NAMES llvm-objdump)

# 1. x86-64 PE/COFF (--tu-obj, both Win64 fresh entry and SysV direct+fresh entry) and ELF
set(img_x64 "${OUT}/probe_x64.img")
execute_process(COMMAND "${XCC}" -t x86_64-win64 --native --exe "${img_x64}" "${probe_c}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc x86_64-win64 failed (${rc}):\n${o}${e}")
endif()

set(obj_x64_win "${OUT}/probe_x64_win.obj")
execute_process(COMMAND "${CBCAOT}" --format=coff --tu-obj "${obj_x64_win}" "${img_x64}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot --format=coff --tu-obj failed (${rc}):\n${o}${e}")
endif()

set(obj_x64_sysv "${OUT}/probe_x64_sysv.obj")
execute_process(COMMAND "${CBCAOT}" --format=coff --abi=sysv --tu-obj "${obj_x64_sysv}" "${img_x64}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot --format=coff --abi=sysv --tu-obj failed (${rc}):\n${o}${e}")
endif()

set(obj_x64_elf "${OUT}/probe_x64.o")
execute_process(COMMAND "${CBCAOT}" --format=elf --tu-obj "${obj_x64_elf}" "${img_x64}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot --format=elf --tu-obj failed (${rc}):\n${o}${e}")
endif()

if(LLVM_OBJDUMP)
    execute_process(COMMAND "${LLVM_OBJDUMP}" -d "${obj_x64_win}"
        OUTPUT_VARIABLE d_win ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "llvm-objdump x64 win failed (${rc}):\n${e}")
    endif()
    if(NOT d_win MATCHES "subq[ \t]+\\$0x1000,[ \t]*%rsp" OR NOT d_win MATCHES "testl[ \t]+%eax,[ \t]*\\(%rsp\\)")
        message(FATAL_ERROR "x64 COFF fresh entry missing 4 KiB stack probe loop:\n${d_win}")
    endif()

    execute_process(COMMAND "${LLVM_OBJDUMP}" -d "${obj_x64_sysv}"
        OUTPUT_VARIABLE d_sysv ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "llvm-objdump x64 sysv COFF failed (${rc}):\n${e}")
    endif()
    string(REGEX MATCHALL "subq[ \t]+\\$0x1000,[ \t]*%rsp" x64_probes "${d_sysv}")
    list(LENGTH x64_probes x64_nprobes)
    if(NOT x64_nprobes EQUAL 3)
        message(FATAL_ERROR "expected 3 x64 COFF probe loops (bigframe, bigrec, bigrec fresh), got ${x64_nprobes}")
    endif()

    execute_process(COMMAND "${LLVM_OBJDUMP}" -d "${obj_x64_elf}"
        OUTPUT_VARIABLE d_elf ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "llvm-objdump x64 elf failed (${rc}):\n${e}")
    endif()
    if(d_elf MATCHES "testl[ \t]+%eax,[ \t]*\\(%rsp\\)")
        message(FATAL_ERROR "x64 ELF object unexpectedly emitted Windows stack probe")
    endif()
endif()

# 2. AArch64 PE/COFF (--tu-obj) and ELF
if(CBCAOT_A64 AND EXISTS "${CBCAOT_A64}")
    set(img_a64 "${OUT}/probe_a64.img")
    execute_process(COMMAND "${XCC}" -t aarch64-win64 --native --exe "${img_a64}" "${probe_c}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc aarch64-win64 failed (${rc}):\n${o}${e}")
    endif()

    set(obj_a64_coff "${OUT}/probe_a64.obj")
    execute_process(COMMAND "${CBCAOT_A64}" --format=coff --tu-obj "${obj_a64_coff}" "${img_a64}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot_a64 --format=coff --tu-obj failed (${rc}):\n${o}${e}")
    endif()

    set(obj_a64_elf "${OUT}/probe_a64.o")
    execute_process(COMMAND "${CBCAOT_A64}" --format=elf --tu-obj "${obj_a64_elf}" "${img_a64}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "cbcaot_a64 --format=elf --tu-obj failed (${rc}):\n${o}${e}")
    endif()

    if(LLVM_OBJDUMP)
        execute_process(COMMAND "${LLVM_OBJDUMP}" -d "${obj_a64_coff}"
            OUTPUT_VARIABLE d_a64 ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "llvm-objdump a64 COFF failed (${rc}):\n${e}")
        endif()
        string(REGEX MATCHALL "sub[ \t]+sp,[ \t]*sp,[ \t]*#0x1,[ \t]*lsl[ \t]*#12" a64_probes "${d_a64}")
        list(LENGTH a64_probes a64_nprobes)
        if(NOT a64_nprobes EQUAL 3)
            message(FATAL_ERROR "expected 3 a64 COFF probe loops (bigframe, bigrec, bigrec fresh), got ${a64_nprobes}")
        endif()
        if(NOT d_a64 MATCHES "ldr[ \t]+xzr,[ \t]*\\[sp\\]")
            message(FATAL_ERROR "a64 COFF probe loop missing ldr xzr, [sp]")
        endif()

        execute_process(COMMAND "${LLVM_OBJDUMP}" -d "${obj_a64_elf}"
            OUTPUT_VARIABLE d_a64_elf ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "llvm-objdump a64 ELF failed (${rc}):\n${e}")
        endif()
        if(d_a64_elf MATCHES "ldr[ \t]+xzr,[ \t]*\\[sp\\]")
            message(FATAL_ERROR "a64 ELF object unexpectedly emitted Windows stack probe")
        endif()
    endif()
endif()

# 3. Live Windows execution: fresh CreateThread (4 KiB initial commit) + full xcc PE executable
if(WIN32 AND CC)
    set(drv_c "${OUT}/driver.c")
    file(WRITE "${drv_c}" [=[
#include <stdio.h>
#include <windows.h>

extern int __attribute__((sysv_abi)) smallframe(int n);
extern int __attribute__((sysv_abi)) bigframe(int n);
extern int __attribute__((sysv_abi)) bigrec(int n);

static DWORD WINAPI worker(LPVOID arg)
{
	(void)arg;
	int s = smallframe(10);
	int a = bigframe(20);
	int b = bigrec(4);
	printf("probe: small=%d big=%d rec=%d\n", s, a, b);
	return (s == 21 && a == 63 && b == 11) ? 0 : 1;
}

int main(void)
{
	HANDLE h = CreateThread(NULL, 0, worker, NULL, 0, NULL);
	if (!h)
		return 2;
	WaitForSingleObject(h, INFINITE);
	DWORD code = 99;
	GetExitCodeThread(h, &code);
	CloseHandle(h);
	return (int)code;
}
]=])
    set(live_exe "${OUT}/live_probe.exe")
    execute_process(COMMAND "${CC}" -fuse-ld=lld -O2 "${drv_c}" "${obj_x64_sysv}" -o "${live_exe}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "linking live_probe.exe failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${live_exe}" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    string(REPLACE "\r\n" "\n" o "${o}")
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "probe: small=21 big=63 rec=11\n")
        message(FATAL_ERROR "live_probe.exe failed (rc=${rc}):\nstdout: ${o}\nstderr: ${e}")
    endif()

    set(pe_c "${OUT}/pe_main.c")
    file(WRITE "${pe_c}" [=[
#include <stdio.h>
int smallframe(int n);
int bigframe(int n);
int bigrec(int n);
int main(void)
{
	int s = smallframe(10);
	int a = bigframe(20);
	int b = bigrec(4);
	printf("pe: small=%d big=%d rec=%d\n", s, a, b);
	return (s == 21 && a == 63 && b == 11) ? 0 : 1;
}
]=])
    set(pe_exe "${OUT}/pe_probe.exe")
    execute_process(COMMAND "${XCC}" -t x86_64-win64 -o "${pe_exe}" "${probe_c}" "${pe_c}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc PE build failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${pe_exe}" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
    string(REPLACE "\r\n" "\n" o "${o}")
    if(NOT rc EQUAL 0 OR NOT o STREQUAL "pe: small=21 big=63 rec=11\n")
        message(FATAL_ERROR "pe_probe.exe failed (rc=${rc}):\nstdout: ${o}\nstderr: ${e}")
    endif()
endif()
