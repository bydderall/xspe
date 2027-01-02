# SPDX-License-Identifier: GPL-3.0-or-later
# An image that a C program enters through its thunks, for PowerPC64 under version 2 of the ELF ABI (the PS3 kit's own
# code): cbcaot_ppc64v2 writes the entries of a function of the host's and of one whose address is taken, in an object
# whose e_flags say the ABI; cbcaot_ppc64, whose ABI's entries are descriptors, refuses the same image by name.
# cmake -DXCC=... -DCBCAOT=... -DCBCAOT_V1=... -DOUT=<dir> -P ppc64v2.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")
file(WRITE "${OUT}/kit.c"
    "extern int host_put(int c);\n"
    "extern void host_call(int (*f)(int));\n"
    "extern int host_say(const char *, ...);\n"
    "static int taken(int x) { return host_put(x) + 1; }\n"
    "int kit_main(int argc, char **argv) { host_call(taken); host_say(\"a\"); host_say(\"b\", 1, 2.0); return host_put(argc) + argv[0][0]; }\n")
execute_process(COMMAND "${XCC}" -t ppc64-elfv2 --native --exe "${OUT}/kit.img" "${OUT}/kit.c"
    ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -t ppc64-elfv2 --native --exe failed (${rc}):\n${e}")
endif()
# where the arguments that vary start, if none does too: the callee looks for them in its caller's frame
foreach(sig "w:i." "w:i.id")
    file(STRINGS "${OUT}/kit.img" found REGEX "^${sig}$")
    if(NOT found STREQUAL sig)
        message(FATAL_ERROR "no call in the image has the signature ${sig}")
    endif()
endforeach()
execute_process(COMMAND "${CBCAOT}" --obj "${OUT}/kit.o" "${OUT}/kit.img"
    ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_ppc64v2 failed (${rc}):\n${e}")
endif()
# ELF64, big-endian, ET_REL, EM_PPC64; e_flags 2
file(READ "${OUT}/kit.o" head LIMIT 20 HEX)
file(READ "${OUT}/kit.o" flags OFFSET 48 LIMIT 4 HEX)
if(NOT head MATCHES "^7f454c460202.*00010015$" OR NOT flags STREQUAL "00000002")
    message(FATAL_ERROR "the object's header is ${head}, its e_flags ${flags}")
endif()
file(STRINGS "${OUT}/kit.o" names REGEX "kit_main")
if(NOT names)
    message(FATAL_ERROR "the object has no symbol kit_main")
endif()
execute_process(COMMAND "${CBCAOT_V1}" --obj "${OUT}/v1.o" "${OUT}/kit.img"
    ERROR_VARIABLE e OUTPUT_VARIABLE o RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "no thunk for kit_main: PPC64 ELFv1")
    message(FATAL_ERROR "cbcaot_ppc64 was to refuse the image's entries by name (${rc}):\n${o}${e}")
endif()
