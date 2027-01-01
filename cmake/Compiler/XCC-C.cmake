# SPDX-License-Identifier: GPL-3.0-or-later
# XCC-C.cmake: the flags of tools/xcc as a C compiler of CMake, which CMakeCInformation.cmake includes for the id XCC
# that cmake/xcc.cmake gives ([CMAKE45]; tools/xcc/README.md, "CMake"). Each is a flag that xcc takes
# (tools/xcc/main.c, "The cc command line").
# what xcc reads (README.md, "The cc command line"): C99 to C23, C23 when no -std= is given. CMake records no feature
# of a compiler without a cmake_record_c_compile_features, so these stay
set(CMAKE_C_STANDARD_COMPUTED_DEFAULT 23)
set(CMAKE_C_STANDARD_DEFAULT 23)
set(CMAKE_C90_COMPILE_FEATURES "")
set(CMAKE_C99_COMPILE_FEATURES c_std_99)
set(CMAKE_C11_COMPILE_FEATURES c_std_11)
set(CMAKE_C17_COMPILE_FEATURES c_std_17)
set(CMAKE_C23_COMPILE_FEATURES c_std_23)
set(CMAKE_C_COMPILE_FEATURES c_std_99 c_std_11 c_std_17 c_std_23)
# A try_compile (the test of the compiler, check_c_compiler_flag) makes a static library, not a program: a program's
# link needs cbcaot --exec (L1), which is not there yet. With L1, this line goes
set(CMAKE_TRY_COMPILE_TARGET_TYPE STATIC_LIBRARY)
# CMake reads a pointer's size out of its test program's bytes, and xcc's object is bitcode: xcc says it. Without it
# find_library does not look in lib64, and takes another CPU's library from lib
if(NOT CMAKE_SIZEOF_VOID_P)
    separate_arguments(_xcc_flags NATIVE_COMMAND "${CMAKE_C_FLAGS_INIT} ${CMAKE_C_FLAGS}")
    # of any file: this one is CMake's and includes none
    execute_process(COMMAND "${CMAKE_C_COMPILER}" ${_xcc_flags} -E -dM -x c ${CMAKE_ROOT}/Modules/CMakeCompilerABI.h
        OUTPUT_VARIABLE _xcc_macros ERROR_VARIABLE _xcc_said)
    if(NOT _xcc_macros MATCHES "#define __SIZEOF_POINTER__ ([0-9]+)")
        message(FATAL_ERROR "${CMAKE_C_COMPILER} ${CMAKE_C_FLAGS} does not say a pointer's size: ${_xcc_said}")
    endif()
    set(CMAKE_SIZEOF_VOID_P ${CMAKE_MATCH_1})
    set(CMAKE_C_SIZEOF_DATA_PTR ${CMAKE_MATCH_1})
endif()
# the dependencies of each object: gcc's form, as CMake gives GNU's ([CMAKE45])
set(CMAKE_DEPFILE_FLAGS_C "-MD -MT <DEP_TARGET> -MF <DEP_FILE>")
set(CMAKE_C_DEPFILE_FORMAT gcc)
set(CMAKE_C_DEPENDS_USE_COMPILER TRUE)
foreach(std 99 11 17 23)
    set(CMAKE_C${std}_STANDARD_COMPILE_OPTION "-std=c${std}")
    set(CMAKE_C${std}_EXTENSION_COMPILE_OPTION "-std=gnu${std}")
endforeach()
set(CMAKE_C_COMPILE_OPTIONS_WARNINGS_AS_ERRORS "-Werror")
# The configurations: xcc writes no debug information yet (C4), so no -g; the levels change nothing xcc makes
# the headers and the functions of the target's system beside the C standard's, as a project that looks for them expects
# of a system's compiler (tools/xcc/README.md, "The C library and the system"); without it, take the flag out
string(APPEND CMAKE_C_FLAGS_INIT " --syslib")
string(APPEND CMAKE_C_FLAGS_DEBUG_INIT " -O0")
string(APPEND CMAKE_C_FLAGS_MINSIZEREL_INIT " -Os -DNDEBUG")
string(APPEND CMAKE_C_FLAGS_RELEASE_INIT " -O3 -DNDEBUG")
string(APPEND CMAKE_C_FLAGS_RELWITHDEBINFO_INIT " -O2 -DNDEBUG")
# a program has xcc's own C library, and a shared library of the system's that it names (the Vulkan loader) stands beside
# it (tools/xcc/README.md, "The link"); without -static a -lm alone would take the system's C library
string(APPEND CMAKE_EXE_LINKER_FLAGS_INIT " -static")
if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
    string(APPEND CMAKE_EXE_LINKER_FLAGS_INIT " --own-libc")
endif()
# its C library has the threads of <pthread.h>: FindThreads asks no -lpthread for them. CMake's own check calls
# pthread_cancel, which xcc's library does not have, and its next ones make an archive, in which every -l is there
set(CMAKE_HAVE_LIBC_PTHREAD TRUE)
# the preprocessor alone, for a target's .i (cmake --build ... -t file.i)
set(CMAKE_C_CREATE_PREPROCESSED_SOURCE "<CMAKE_C_COMPILER> <DEFINES> <INCLUDES> <FLAGS> -E <SOURCE> -o <PREPROCESSED_SOURCE>")
# static libraries through xcc's own archiver (A1): works with no system ar or ranlib on PATH
set(CMAKE_C_ARCHIVE_CREATE "<CMAKE_C_COMPILER> --ar qc <TARGET> <LINK_FLAGS> <OBJECTS>")
set(CMAKE_C_ARCHIVE_APPEND "<CMAKE_C_COMPILER> --ar q <TARGET> <LINK_FLAGS> <OBJECTS>")
set(CMAKE_C_ARCHIVE_FINISH "<CMAKE_C_COMPILER> --ar s <TARGET>")
