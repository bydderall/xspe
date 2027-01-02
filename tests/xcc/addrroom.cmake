# SPDX-License-Identifier: GPL-3.0-or-later
# An object (-c --tu-obj) says which of its words make an address of its image, which loads and stores are volatile, and with
# -g where a line starts. A program has room for as many as its words are: here 300 functions of 1000 statements give more
# than 262144 (2^18) of each, which was the room once.
# cmake -DXCC=... -DCBCAOT=... -DCC=... -DOUT=... -P addrroom.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")

string(REPEAT "    take(&a);\n    v = 1;\n" 1000 body)
set(defs)
set(calls)
foreach(i RANGE 1 300)
    string(APPEND defs "static void f${i}(void) {\n${body}}\n")
    string(APPEND calls "    f${i}();\n")
endforeach()
file(WRITE "${OUT}/rooms.c" "static int a = 1, sum;\nstatic volatile int v;\n
__attribute__((noinline)) static void take(const int *p) { sum += *p; }
${defs}int main(void) {\n${calls}    return sum == 300000 && v == 1 ? 0 : 1;\n}\n")

function(run)
    execute_process(COMMAND ${ARGV} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 300)
    if(NOT rc EQUAL 0)
        list(JOIN ARGV " " line)
        message(FATAL_ERROR "${line}\nended with ${rc}:\n${o}${e}")
    endif()
endfunction()

run("${XCC}" --cbcaot "${CBCAOT}" --cbcaot-a64 "${CBCAOT}" -g -O0 -c --tu-obj -o "${OUT}/rooms.o" "${OUT}/rooms.c")
run("${CC}" -o "${OUT}/rooms" "${OUT}/rooms.o")
run("${OUT}/rooms")
