# SPDX-License-Identifier: GPL-3.0-or-later
# A project that cmake/xcc.cmake builds with xcc (tests/xcc/cmkxcc.cmake): C99 required, a definition, an include
# directory, the flags of a kit's compile and a check of a flag, into objects of xcc -c.
cmake_minimum_required(VERSION 3.20)
project(cmkxcc C)
set(CMAKE_C_STANDARD 99)
set(CMAKE_C_STANDARD_REQUIRED ON)
include(CheckCCompilerFlag)
check_c_compiler_flag(-ffp-contract=off CMKXCC_FP_OK)
if(NOT CMKXCC_FP_OK)
    message(FATAL_ERROR "xcc does not take -ffp-contract=off")
endif()
# what CMake finds out of a compiler by running or reading a program, xcc's files say: the size of a pointer, for
# find_library's lib64, and the threads, which are in its C library
if(NOT CMAKE_SIZEOF_VOID_P EQUAL 8)
    message(FATAL_ERROR "CMAKE_SIZEOF_VOID_P is '${CMAKE_SIZEOF_VOID_P}', and xcc's target here has pointers of 8 bytes")
endif()
find_package(Threads REQUIRED)
if(CMAKE_THREAD_LIBS_INIT)
    message(FATAL_ERROR "FindThreads gives '${CMAKE_THREAD_LIBS_INIT}', and the threads are in xcc's C library")
endif()
add_library(cmkxcc OBJECT ${CMKXCC_SRC}/ccline.c)
target_include_directories(cmkxcc PRIVATE ${CMKXCC_SRC}/inc)
target_compile_definitions(cmkxcc PRIVATE CCLINE_A=5)
target_compile_options(cmkxcc PRIVATE -ffp-contract=off -O2 -Wall -Wextra -Wno-unused-parameter)
