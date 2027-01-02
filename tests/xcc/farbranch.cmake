# SPDX-License-Identifier: GPL-3.0-or-later
# far.c: a loop whose conditional branch back goes further than an A64 one reaches (1 MiB): cbcaot_a64 puts a
# jump of its own within reach. ret.c: a short return that cbcaot writes more than once, with a conditional
# branch to the first and 1 MiB of code and more before the last: the branch goes to the one that it reaches.
# With RUN (XSPE_XCC_A64_RUN) the programs run too.
# cmake -DXCC=... -DCBCAOT_A64=... [-DRUN=cmd] -DOUT=dir -P farbranch.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY ${OUT})
# 2^16 lines of two statements are some 2 MiB of code
set(line "    v = v * 5u + 1u; v ^= v >> 7;\n")
foreach(i RANGE 1 16)
    string(APPEND line "${line}")
endforeach()
file(WRITE ${OUT}/far.c "#include <stdio.h>
__attribute__((noinline)) static unsigned f(unsigned v) {
    unsigned n = 0;
    do {
${line}    } while (++n < 3u);
    return v;
}
int main(int argc, char **argv) {
    (void)argv;
    printf(\"%u\\n\", f((unsigned)argc));
    return 0;
}
")
file(WRITE ${OUT}/ret.c "#include <stdio.h>
__attribute__((noinline)) static unsigned g(unsigned v) {
    if (v == 12345u) goto out;
${line}    if (v & 1u) { v += 3u; goto out; }
${line}    if (v & 2u) { v += 7u; goto out; }
${line}out:
    return v;
}
int main(int argc, char **argv) {
    (void)argv;
    for (unsigned k = 0; k < 4u; k++) printf(\"%u \", g((unsigned)argc + k));
    printf(\"%u\\n\", g(12345u));
    return 0;
}
")
set(far_out "2105381464")
set(ret_out "3180378858 4156897340 91526062 1482897196 12345")
foreach(p far ret)
    execute_process(COMMAND ${XCC} -t aarch64-aapcs --cbcaot-a64 ${CBCAOT_A64} -O2 -static ${OUT}/${p}.c -o ${OUT}/${p}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 600)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc ${p}.c failed (${rc}):\n${o}${e}")
    endif()
    if(RUN)
        execute_process(COMMAND ${RUN} ${OUT}/${p} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
        if(NOT rc EQUAL 0 OR NOT o STREQUAL "${${p}_out}\n")
            message(FATAL_ERROR "${p} (${rc}), not ${${p}_out}:\n${o}${e}")
        endif()
    endif()
endforeach()
