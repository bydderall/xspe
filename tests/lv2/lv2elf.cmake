# SPDX-License-Identifier: GPL-3.0-or-later
# End-to-end test for tools/lv2/lv2elf (PPC64 BE static ELF64 linker for PS3 LV2):
#   - Compiles a multi-file PPC64 ELFv2 program exercising .text/.stext/.rodata/.data/.bss/COMMON,
#     .tdata/.tbss TLS (TPREL16_HA/LO/LO_DS), .init_array priority sorting, LV2_OPD + local-entry
#     R_PPC64_REL24, .toc/TOC16_HA/LO/LO_DS, REL16_HA/LO, ADDR32/64, REL32, and lv2_code_bytes.
#   - Links via direct CLI and via @RSPFILE, asserting byte-exact identical output.
#   - Verifies --exec output with tools/lv2/lv2pack.py check (and runs it on KIT when given).
#   - Verifies default image mode (0x20000 / 0x10020000) PHDRs & addresses for run.self.
#   - Enforces a hard memory ceiling (RLIMIT_AS <= 192 MiB on Linux + peak RSS <= 64 MiB).
#   - Verifies that each refusal exits non-zero with one clear diagnostic line: bad inputs, undefined,
#     orphan and duplicate (also absolute) symbols, a value that its 16 bits cannot hold, a symbol of a
#     section that is left out, a relocation past its section's end or across two chunks of it.
#
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> [-DLLD=<ld.lld>] -DLV2ELF=<lv2elf> -DSRC=<src> -DOUT=<dir>
#       [-DKIT=<ps3 kit>] -P lv2elf.cmake
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
find_package(Python3 REQUIRED COMPONENTS Interpreter)

file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(rt ${SRC}/tools/ctil/resolute)

# Generate lv2nums.h and lv2imp.S from the single PS3 descriptions
xspe_lv2_nums(nums_in ${SRC})
xspe_lv2_generate(${OUT}/lv2nums.h "${CTIL}" "${CTIL_OPTS}" ${SRC} "" "" "${nums_in}")

file(WRITE ${OUT}/a.c [=[
#include "lv2prx.h"
#include "lv2sc.h"

__asm__(".globl lv2_code_bytes\n.set lv2_code_bytes, 0x20000\n");
extern uint8_t lv2_codecache[], lv2_codecache_end[];
extern void (*__init_array_start[])(void);
extern void (*__init_array_end[])(void);

extern int helper_add(int x);
extern int helper_tls_check(void);

int common_var;
static int init_order = 0;

__attribute__((constructor(101))) static void ctor_early(void) { init_order = init_order * 10 + 1; }
__attribute__((constructor(200))) static void ctor_mid(void)   { init_order = init_order * 10 + 2; }
__attribute__((constructor))      static void ctor_late(void)  { init_order = init_order * 10 + 3; }

static void say_line(const char *s, uint32_t n) {
    uint32_t done = 0;
    LV2_SC(sys_tty_write, 0, lv2_ptr(s), n, lv2_ptr(&done));
}

int main(void) {
    void (**fn)(void);
    for (fn = __init_array_start; fn < __init_array_end; fn++)
        (*fn)();
    if (init_order != 123)
        return 11;
    if ((uintptr_t)(lv2_codecache_end - lv2_codecache) != 0x20000u)
        return 12;
    if (helper_add(40) != 42)
        return 13;
    if (helper_tls_check() != 0)
        return 14;
    if (common_var != 7)
        return 15;
    say_line("lv2elf: PASS\n", 13);
    return 0;
}
]=])

file(WRITE ${OUT}/b.c [=[
#include <stdint.h>

extern int common_var;
static volatile __thread uint32_t tls_init_val = 0x12345678u;
static volatile __thread uint64_t tls_zero_val;

__attribute__((section(".stext"))) int helper_add(int x) {
    common_var = 7;
    return x + 2;
}

int helper_tls_check(void) {
    if (tls_init_val != 0x12345678u || tls_zero_val != 0)
        return 1;
    tls_zero_val = 99;
    return tls_zero_val == 99 ? 0 : 2;
}
]=])

file(WRITE ${OUT}/dup.c "int helper_add(int x) { return x; }\n")
file(WRITE ${OUT}/undef.c "extern int missing_symbol(void); int call_missing(void) { return missing_symbol(); }\n")
file(WRITE ${OUT}/abs_dup.S ".globl helper_add\n.set helper_add, 64\n")
file(WRITE ${OUT}/abs_a.S ".globl abs_twice\n.set abs_twice, 64\n")
file(WRITE ${OUT}/abs_b.S ".globl abs_twice\n.set abs_twice, 65\n")
# one relocation each, against HERE, the start of its section; the Python below gives it its kind, place and addend
file(WRITE ${OUT}/rel.S ".data\n.balign 16\nhere:\n.reloc 0, R_PPC64_ADDR64, here\n.space 16\n")
file(WRITE ${OUT}/rel_big.S ".data\n.balign 16\nhere:\n.reloc 0, R_PPC64_ADDR64, here\n.space 0x400010\n")
file(WRITE ${OUT}/rel_gone.S ".section .comment\ngone:\n.long 0\n.data\n.reloc 0, R_PPC64_ADDR64, gone\n.space 16\n")
file(WRITE ${OUT}/orphan.c "__attribute__((section(\".weird_orphan\"))) const int orphan_x = 1;\n")

xspe_lv2_imports(imp_in ${SRC})
xspe_lv2_generate(${OUT}/lv2imp.S "${CTIL}" "${CTIL_OPTS}" ${SRC} callers "${rt}/lv2/start.c;${OUT}/a.c" "${imp_in}")

set(cflags ${XSPE_LV2_CFLAGS} -O2 -g0 -fno-builtin -I${OUT} -I${rt}/lv2)
set(objs)
foreach(s ${rt}/lv2/start.c ${OUT}/a.c ${OUT}/b.c ${OUT}/lv2imp.S)
    get_filename_component(bn ${s} NAME_WE)
    set(o ${OUT}/${bn}.o)
    set(extra)
    if(s MATCHES "\\.S$")
        set(extra -x assembler-with-cpp)
    endif()
    execute_process(COMMAND ${CC} ${cflags} ${extra} -c ${s} -o ${o}
        RESULT_VARIABLE rc ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "compiling ${s} failed (${rc}): ${err}")
    endif()
    list(APPEND objs ${o})
endforeach()

foreach(bad dup.c undef.c orphan.c abs_dup.S abs_a.S abs_b.S rel.S rel_big.S rel_gone.S)
    get_filename_component(bn ${bad} NAME_WE)
    execute_process(COMMAND ${CC} ${cflags} -c ${OUT}/${bad} -o ${OUT}/${bn}.o
        RESULT_VARIABLE rc ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "compiling ${bad} failed (${rc}): ${err}")
    endif()
endforeach()

# 1. Link --exec via direct CLI and via @RSPFILE under hard memory ceiling (RLIMIT_AS <= 192 MiB, peak RSS <= 64 MiB)
string(JOIN "\n" rsp_body "--exec" "-o" "${OUT}/prog_rsp.elf" ${objs})
file(WRITE ${OUT}/prog.rsp "${rsp_body}\n")

file(WRITE ${OUT}/check_mem_and_elf.py [=[
import os, resource, struct, subprocess, sys

lv2elf, out_dir = sys.argv[1], sys.argv[2]
objs = sys.argv[3:]

def run_capped(args, expect_ok=True, expect_sub=''):
    def preexec():
        if sys.platform.startswith('linux'):
            lim = 192 * 1024 * 1024
            try:
                resource.setrlimit(resource.RLIMIT_AS, (lim, lim))
            except ValueError:
                pass
    r = subprocess.run([lv2elf] + args, capture_output=True, text=True,
                       preexec_fn=preexec if os.name == 'posix' else None)
    if expect_ok:
        if r.returncode != 0:
            raise SystemExit(f"lv2elf failed ({r.returncode}): {r.stdout}{r.stderr}")
    else:
        if r.returncode == 0:
            raise SystemExit(f"lv2elf unexpectedly succeeded on {args}")
        msg = (r.stdout + r.stderr).strip()
        lines = [ln for ln in msg.splitlines() if ln.strip()]
        if len(lines) != 1 or (expect_sub and expect_sub not in lines[0]):
            raise SystemExit(f"bad refusal for {args}: got {lines!r}, expected 1 line containing {expect_sub!r}")

# Direct CLI --exec + @RSPFILE byte-exact comparison
run_capped(['--exec', '-o', f'{out_dir}/prog.elf'] + objs, expect_ok=True)
run_capped([f'@{out_dir}/prog.rsp'], expect_ok=True)
b1 = open(f'{out_dir}/prog.elf', 'rb').read()
b2 = open(f'{out_dir}/prog_rsp.elf', 'rb').read()
if b1 != b2:
    raise SystemExit("CLI and @RSPFILE outputs differ!")

# Default image mode (0x20000 / 0x10020000 for run.self)
run_capped(['-o', f'{out_dir}/prog_img.elf'] + objs, expect_ok=True)
bi = open(f'{out_dir}/prog_img.elf', 'rb').read()
if bi[:6] != b'\x7fELF\x02\x02':
    raise SystemExit("image ELF bad magic/class/endian")
et, em, _, entry, phoff = struct.unpack_from('>HHIQQ', bi, 16)
phent, phnum = struct.unpack_from('>HH', bi, 54)
if (et, em, phoff, phent, phnum) != (2, 21, 64, 56, 8):
    raise SystemExit(f"unexpected image ELF header: {(et, em, phoff, phent, phnum)}")
phdrs = [struct.unpack_from('>IIQQQQQQ', bi, 64 + 56 * i) for i in range(8)]
if phdrs[0][3] != 0x20000 or phdrs[2][3] != 0x10020000:
    raise SystemExit(f"image bases mismatch: text={phdrs[0][3]:#x} srodata={phdrs[2][3]:#x}")
if not (0x10020000 <= entry < 0x10030000):
    raise SystemExit(f"image entry {entry:#x} not in srodata")
# Verify PT_TLS has filesz >= 4 and memsz >= 16
if phdrs[5][0] != 7 or phdrs[5][5] < 4 or phdrs[5][6] < 16:
    raise SystemExit(f"unexpected PT_TLS: {phdrs[5]}")

# Peak RSS check across child runs (ru_maxrss is KiB on Linux, bytes on macOS)
rss_raw = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss
rss_kib = rss_raw // 1024 if sys.platform == 'darwin' else rss_raw
if rss_kib > 64 * 1024:
    raise SystemExit(f"lv2elf peak RSS {rss_kib} KiB exceeded 64 MiB ceiling!")

# Refusal cases (each must fail with 1 clear diagnostic line)
open(f'{out_dir}/bad_magic.o', 'wb').write(b'NOT_AN_ELF' + b'\x00' * 64)
bad_mach = bytearray(open(objs[0], 'rb').read())
struct.pack_into('>H', bad_mach, 18, 62)  # EM_X86_64 instead of EM_PPC64
open(f'{out_dir}/bad_mach.o', 'wb').write(bad_mach)

run_capped([], expect_ok=False, expect_sub='usage:')
run_capped(['--bogus', '-o', f'{out_dir}/x.elf'] + objs, expect_ok=False, expect_sub='unknown option')
run_capped(['-o', f'{out_dir}/x.elf', f'{out_dir}/bad_magic.o'], expect_ok=False, expect_sub='not an ELF')
run_capped(['-o', f'{out_dir}/x.elf', f'{out_dir}/bad_mach.o'], expect_ok=False, expect_sub='EM_PPC64')
run_capped(['-o', f'{out_dir}/x.elf'] + objs + [f'{out_dir}/orphan.o'], expect_ok=False, expect_sub='orphan section .weird_orphan')
run_capped(['-o', f'{out_dir}/x.elf'] + objs + [f'{out_dir}/undef.o'], expect_ok=False, expect_sub='undefined symbol missing_symbol')
run_capped(['-o', f'{out_dir}/x.elf'] + objs + [f'{out_dir}/dup.o'], expect_ok=False, expect_sub='duplicate symbol helper_add')
run_capped(['-o', f'{out_dir}/x.elf'] + objs + [f'{out_dir}/abs_dup.o'], expect_ok=False, expect_sub='duplicate symbol helper_add')
run_capped(['-o', f'{out_dir}/x.elf', f'{out_dir}/abs_dup.o'] + objs, expect_ok=False, expect_sub='duplicate symbol helper_add')
run_capped(['-o', f'{out_dir}/x.elf'] + objs + [f'{out_dir}/abs_a.o', f'{out_dir}/abs_b.o'], expect_ok=False,
           expect_sub='duplicate symbol abs_twice')
run_capped(['-o', f'{out_dir}/x.elf'] + objs + [f'{out_dir}/abs_a.o', f'{out_dir}/abs_a.o'])
run_capped(['-o', f'{out_dir}/x.elf'] + objs + [f'{out_dir}/rel_gone.o'], expect_ok=False, expect_sub='section that is left out')

def rel(name, kind, off, add, refused=''):
    """link with NAME.o's one relocation made into one of KIND at OFF with the addend ADD"""
    o = bytearray(open(f'{out_dir}/{name}.o', 'rb').read())
    shoff = struct.unpack_from('>Q', o, 40)[0]
    shnum = struct.unpack_from('>H', o, 60)[0]
    at = [struct.unpack_from('>Q', o, shoff + 64 * i + 24)[0] for i in range(shnum)
          if struct.unpack_from('>I', o, shoff + 64 * i + 4)[0] == 4]
    if len(at) != 1:
        raise SystemExit(f'{name}.o has {len(at)} sections of relocations, not one')
    sym = struct.unpack_from('>I', o, at[0] + 8)[0]
    struct.pack_into('>QIIq', o, at[0], off, sym, kind, add)
    open(f'{out_dir}/rel_case.o', 'wb').write(o)
    run_capped(['-o', f'{out_dir}/x.elf'] + objs + [f'{out_dir}/rel_case.o'], expect_ok=refused == '', expect_sub=refused)

ADDR64, REL16, TOC16, TOC16_LO, TOC16_DS, TPREL16, TPREL16_DS = 38, 249, 47, 48, 63, 69, 95
rel('rel', REL16, 0, 0x7fff)
rel('rel', REL16, 0, -0x8000)
rel('rel', REL16, 0, 0x8000, 'R_PPC64_REL16 at')
rel('rel', REL16, 0, -0x8001, 'R_PPC64_REL16 at')
rel('rel', TOC16_LO, 0, 1 << 30)
for kind, what in ((TOC16, 'TOC16'), (TOC16_DS, 'TOC16_DS'), (TPREL16, 'TPREL16'), (TPREL16_DS, 'TPREL16_DS')):
    rel('rel', kind, 0, 1 << 30, f'R_PPC64_{what} at')
rel('rel', ADDR64, 8, 0)
for off in (9, 16, 1 << 40, (1 << 64) - 4):
    rel('rel', ADDR64, off, 0, 'past the end')
rel('rel_big', ADDR64, 0x3ffff8, 0)
rel('rel_big', ADDR64, 0x400000, 0)
rel('rel_big', ADDR64, 0x3ffffc, 0, 'across two chunks')

print(f"lv2elf check_mem_and_elf: PASS (peak RSS {rss_kib} KiB <= 65536 KiB)")
]=])

execute_process(COMMAND ${Python3_EXECUTABLE} ${OUT}/check_mem_and_elf.py ${LV2ELF} ${OUT} ${objs}
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "lv2elf checks failed (${rc}):\n${out}${err}")
endif()
message("${out}")

# 2. Verify --exec output passes lv2pack.py check
execute_process(COMMAND ${Python3_EXECUTABLE} ${SRC}/tools/lv2/lv2pack.py check ${OUT}/prog.elf
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "lv2pack.py check failed (${rc}): ${out}${err}")
endif()

# 3. If PS3 kit is available, execute both the direct --exec ELF and the unsigned image inside run.self
if(KIT)
    file(MAKE_DIRECTORY ${OUT}/fs/app_home ${OUT}/data)
    execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY XDG_DATA_HOME=${OUT}/data
            ${KIT} --no-gpu --deterministic --fs-root ${OUT}/fs --tty ${OUT}/tty.log ${OUT}/prog.elf
        OUTPUT_VARIABLE kout ERROR_VARIABLE kerr RESULT_VARIABLE rc TIMEOUT 60)
    if(NOT rc EQUAL 0 OR NOT "${kout}${kerr}" MATCHES "process exit 0\n")
        message(FATAL_ERROR "PS3 kit direct run failed (${rc}):\n${kout}${kerr}")
    endif()
    file(READ ${OUT}/tty.log tty)
    if(NOT tty STREQUAL "lv2elf: PASS\n")
        message(FATAL_ERROR "unexpected direct TTY output: '${tty}'")
    endif()

    if(LLD)
        execute_process(COMMAND ${CMAKE_COMMAND} -DCTIL=${CTIL} -DCTIL_OPTS=${CTIL_OPTS} -DCC=${CC} -DLLD=${LLD}
                -DSRC=${SRC} -DOUT=${OUT}/run/run.elf -DCODE_MIB=1 -DDATA_MIB=1 -DIMAGE=/app_home/image.elf
                -P ${SRC}/tools/lv2/run.cmake
            ERROR_VARIABLE rerr RESULT_VARIABLE rc)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "building run.elf failed (${rc}): ${rerr}")
        endif()
        file(REMOVE ${OUT}/fs/app_home/image.elf ${OUT}/fs/app_home/run.log ${OUT}/tty_run.log)
        file(COPY_FILE ${OUT}/prog_img.elf ${OUT}/fs/app_home/image.elf)
        execute_process(COMMAND ${CMAKE_COMMAND} -E env --unset=DISPLAY --unset=WAYLAND_DISPLAY XDG_DATA_HOME=${OUT}/data
                ${KIT} --no-gpu --deterministic --fs-root ${OUT}/fs --tty ${OUT}/tty_run.log ${OUT}/run/run.elf
            OUTPUT_VARIABLE kout ERROR_VARIABLE kerr RESULT_VARIABLE rc TIMEOUT 60)
        if(NOT rc EQUAL 0 OR NOT "${kout}${kerr}" MATCHES "process exit 0\n")
            message(FATAL_ERROR "PS3 kit run.self image run failed (${rc}):\n${kout}${kerr}")
        endif()
        file(READ ${OUT}/tty_run.log tty_run)
        if(NOT tty_run STREQUAL "lv2elf: PASS\n")
            message(FATAL_ERROR "unexpected run.self TTY output: '${tty_run}'")
        endif()
        if(EXISTS ${OUT}/fs/app_home/run.log)
            file(READ ${OUT}/fs/app_home/run.log rlog)
            if(rlog)
                message(FATAL_ERROR "unexpected run.log on lv2elf image: '${rlog}'")
            endif()
        endif()
    endif()
endif()
message("lv2elf: PASS")
