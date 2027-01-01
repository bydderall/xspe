# SPDX-License-Identifier: GPL-3.0-or-later
# The addresses in static data, the thread-local objects, the constructors and the variable arguments of an object by
# xcc -c --tu-obj, linked by the build's compiler as a program whose place the system chooses: what it prints is what the
# same source prints by that compiler (datarel.c), and so its stack (objstack.c).
# cmake -DXCC=... -DCBCAOT=... -DCC=... -DSRC=... -DOUT=... -P datarel.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

function(run)
    execute_process(COMMAND ${ARGV} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        list(JOIN ARGV " " line)
        message(FATAL_ERROR "${line}\nended with ${rc}:\n${o}${e}")
    endif()
    set(o "${o}" PARENT_SCOPE)
endfunction()

set(pie -pie -pthread)
set(defs)
if(CMAKE_HOST_APPLE)
    set(pie)    # every program is one there
    # the system's linker takes a pointer that is not aligned from xcc's object as it does from its own compiler's
    file(WRITE "${OUT}/packed.c" "static int x;
#pragma pack(push, 1)
struct { char c; int *p; } packed = { 1, &x };
#pragma pack(pop)
int main(void) { return packed.p != &x; }
")
    run("${CC}" -O0 -c -o "${OUT}/packed_cc.o" "${OUT}/packed.c")
    run("${XCC}" --cbcaot "${CBCAOT}" --cbcaot-a64 "${CBCAOT}" -O0 -c --tu-obj -o "${OUT}/packed_xcc.o" "${OUT}/packed.c")
    foreach(by cc xcc)
        execute_process(COMMAND "${CC}" -o "${OUT}/packed_${by}" "${OUT}/packed_${by}.o"
            OUTPUT_VARIABLE o_${by} ERROR_VARIABLE e_${by} RESULT_VARIABLE rc_${by} TIMEOUT 120)
    endforeach()
    if(NOT rc_cc EQUAL rc_xcc)
        message(FATAL_ERROR "a pointer that is not aligned: the linker ends with ${rc_cc} for the build's compiler\n${e_cc}\n"
            "and with ${rc_xcc} for xcc\n${e_xcc}")
    endif()
    if(rc_xcc EQUAL 0)
        run("${OUT}/packed_xcc")
    else()
        set(defs -DALIGNED_ONLY)
    endif()
endif()
run("${CC}" -std=gnu11 -O1 -w ${pie} -fPIE ${defs} -o "${OUT}/by_cc" "${SRC}")
run("${OUT}/by_cc")
set(want "${o}")
if(NOT want MATCHES "\ntail 24 3\nconstructors 4: 4 3 1 2\nown 100 210 -1\nown 101 220 -2\nthread 704, here 5 0\n1 two ")
    message(FATAL_ERROR "the build's compiler gives a program that prints:\n${want}")
endif()

foreach(opt -O0 -O2)
    run("${XCC}" --cbcaot "${CBCAOT}" --cbcaot-a64 "${CBCAOT}" ${opt} ${defs} -c --tu-obj
        -o "${OUT}/datarel${opt}.o" "${SRC}")
    run("${CC}" ${pie} -o "${OUT}/by_xcc${opt}" "${OUT}/datarel${opt}.o")
    run("${OUT}/by_xcc${opt}")
    if(NOT o STREQUAL want)
        message(FATAL_ERROR "xcc ${opt} --tu-obj: the program prints\n${o}and the build's compiler's\n${want}")
    endif()
endforeach()

cmake_path(REPLACE_FILENAME SRC objstack.c OUTPUT_VARIABLE stack)
run("${CC}" -std=gnu11 -O1 -w ${pie} -fPIE -o "${OUT}/stack_cc" "${stack}")
run("${OUT}/stack_cc")
set(want "${o}")
foreach(opt -O0 -O2)
    run("${XCC}" --cbcaot "${CBCAOT}" --cbcaot-a64 "${CBCAOT}" ${opt} -c --tu-obj -o "${OUT}/stack${opt}.o" "${stack}")
    run("${CC}" ${pie} -o "${OUT}/stack${opt}" "${OUT}/stack${opt}.o")
    run("${OUT}/stack${opt}")
    if(NOT o STREQUAL want)
        message(FATAL_ERROR "xcc ${opt} --tu-obj: the program of objstack.c prints\n${o}and the build's compiler's\n${want}")
    endif()
endforeach()

# the address one past the last object with a value, in a unit that calls nothing (so nothing follows the object): it is
# that object's, not the start of the zeroed data, which the linker puts somewhere else
file(WRITE "${OUT}/past.c" "static long zeroed[1000];
static struct { long *past; long v[3]; } last = { last.v + 3, { 1, 2, 3 } };
int past(void)
{
	long n = 0, *p;
	for (p = last.v; n < 9 && p != last.past; p++)
		n++;
	return n == 3 && zeroed[7] == 0;
}
")
file(WRITE "${OUT}/pastmain.c" "int past(void);\nlong between[500] = { 1 };\nint main(void) { return !past(); }\n")
foreach(opt -O0 -O2)
    run("${XCC}" --cbcaot "${CBCAOT}" --cbcaot-a64 "${CBCAOT}" ${opt} -c --tu-obj -o "${OUT}/past${opt}.o" "${OUT}/past.c")
    run("${CC}" ${pie} -o "${OUT}/past${opt}" "${OUT}/past${opt}.o" "${OUT}/pastmain.c")
    run("${OUT}/past${opt}")
endforeach()

# a target whose code no translator here writes: refused, not an object of another CPU's code
file(WRITE "${OUT}/one.c" "int one(void) { return 1; }\n")
foreach(t i386-sysv arm-aapcs ppc64le-elfv2)
    execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --cbcaot-a64 "${CBCAOT}" -t ${t} -c --tu-obj -o "${OUT}/one.o" "${OUT}/one.c"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "and the target is ${t}")
        message(FATAL_ERROR "-t ${t} -c --tu-obj: xcc ended with ${rc}, and says\n${o}${e}")
    endif()
endforeach()

# what an object does not do yet stops by its name
file(WRITE "${OUT}/jmp.c" "#include <setjmp.h>\njmp_buf b;\nint f(void) { return setjmp(b); }\n")
execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --cbcaot-a64 "${CBCAOT}" -O2 -c --tu-obj -o "${OUT}/jmp.o" "${OUT}/jmp.c"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "setjmp in an object of --tu-obj is not written yet")
    message(FATAL_ERROR "setjmp in an object: xcc ended with ${rc}, and says\n${o}${e}")
endif()

# a thread-local that starts with an address has no relocation in an object yet: refused, not a wrong pointer
file(WRITE "${OUT}/tls.c" "static int x;\nstatic _Thread_local int *p = &x;\nint *f(void) { return p; }\n")
execute_process(COMMAND "${XCC}" --cbcaot "${CBCAOT}" --cbcaot-a64 "${CBCAOT}" -O2 -c --tu-obj -o "${OUT}/tls.o" "${OUT}/tls.c"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "a thread-local object starts with the address")
    message(FATAL_ERROR "a thread-local that starts with an address: xcc ended with ${rc}, and says\n${o}${e}")
endif()
