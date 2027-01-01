# SPDX-License-Identifier: GPL-3.0-or-later
# xspe's own builder (tools/gui, the program xmbtools), which reads the tree's CMake files with no CMake: with SCRIPT, what a
# script prints there is what this CMake prints; with MACHINE, it configures a kit of that machine to its end. A command
# that the tree's files begin to use and the builder does not know stops it, and then no menu can make an emulator.
# With TREE, a folder with a CMakeLists.txt, CMake and the builder configure it with one C compiler and write the same
# answers.txt, by an xcc that needs --xcc-libc too. With COMMANDS, no CMake file on the way to a kit has a command that the
# builder does not know, in the branches of other machines too; those that it never comes to are below, each with its reason.
# With NEXT_CC, a cc that makes no program is passed over for the next one on the PATH, and one asked for by name is not.
# With XCC_FIRST, the compiler that nobody named is xcc, and cc only where -D XSPE_KIT_CC=cc asks for it.
# cmake -DBUILDER=<xmbtools> [-DSCRIPT=<file>] [-DMACHINE=<name> -DSRC=<tree> -DOUT=<dir>]
#   [-DTREE=<folder> -DCC=<C compiler> -DGENERATOR=<CMake's> -DSRC=<tree> -DOUT=<dir>] [-DCOMMANDS=ON -DSRC=<tree>]
#   [-DNEXT_CC=<C compiler> -DSRC=<tree> -DOUT=<dir>] [-DXCC_FIRST=<C compiler> -DOUT=<dir>] -P builder.cmake
cmake_minimum_required(VERSION 3.28)
if(SCRIPT)
    execute_process(COMMAND ${CMAKE_COMMAND} -P ${SCRIPT} RESULT_VARIABLE want_rc OUTPUT_VARIABLE want ERROR_VARIABLE want)
    execute_process(COMMAND ${BUILDER} -P ${SCRIPT} RESULT_VARIABLE got_rc OUTPUT_VARIABLE got ERROR_VARIABLE got)
    string(REGEX REPLACE "(^|\n)[$] [^\n]*" "" got "\n${got}")    # the builder says each program that it starts, CMake does not
    string(REGEX REPLACE "^\n" "" got "${got}")
    if(NOT want_rc EQUAL 0 OR NOT got_rc EQUAL 0 OR want STREQUAL "" OR NOT got STREQUAL want)
        message(FATAL_ERROR "${SCRIPT}:\n--- CMake (${want_rc})\n${want}--- the builder (${got_rc})\n${got}")
    endif()
endif()
if(MACHINE)
    file(REMOVE_RECURSE ${OUT})
    execute_process(COMMAND ${BUILDER} --build ${MACHINE} --configure-only --src ${SRC} --out ${OUT}
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(NOT rc EQUAL 0)
        string(LENGTH "${text}" n)
        if(n GREATER 3000)
            math(EXPR n "${n} - 3000")
            string(SUBSTRING "${text}" ${n} -1 text)
        endif()
        message(FATAL_ERROR "xmbtools --build ${MACHINE} --configure-only: ${rc}\n${text}")
    endif()
endif()
if(TREE)
    file(REMOVE_RECURSE ${OUT})
    file(COPY ${TREE}/ DESTINATION ${OUT}/tree)
    file(MAKE_DIRECTORY ${OUT}/tree/src/sys) # (what the builder knows a source tree by)
    string(ASCII 1 b1)
    string(ASCII 13 cr)
    string(ASCII 195 169 e)
    file(WRITE ${OUT}/text "first;half\n\nlast${e}letter\ttab${b1}after 1${b1}${b1}\n${cr}line${cr}\n Space\nl2\nno end")
    execute_process(COMMAND ${CMAKE_COMMAND} -G ${GENERATOR} -S ${OUT}/tree -B ${OUT}/want -DCMAKE_C_COMPILER=${CC}
            -DXSPE_SRC=${SRC} -DTEXT=${OUT}/text
        RESULT_VARIABLE want_rc OUTPUT_VARIABLE want_text ERROR_VARIABLE want_text)
    execute_process(COMMAND ${BUILDER} --build tree --configure-only --src ${OUT}/tree --out ${OUT}/got
            -D CMAKE_C_COMPILER=${CC} -D XSPE_SRC=${SRC} -D TEXT=${OUT}/text
        RESULT_VARIABLE got_rc OUTPUT_VARIABLE got_text ERROR_VARIABLE got_text)
    if(NOT want_rc EQUAL 0 OR NOT got_rc EQUAL 0)
        message(FATAL_ERROR "${TREE}:\n--- CMake (${want_rc})\n${want_text}--- the builder (${got_rc})\n${got_text}")
    endif()
    file(READ ${OUT}/want/answers.txt want)
    file(READ ${OUT}/got/answers.txt got)
    if(NOT got STREQUAL want)
        message(FATAL_ERROR "${TREE}:\n--- CMake\n${want}--- the builder\n${got}")
    endif()
    # the program to its end, and it runs
    execute_process(COMMAND ${BUILDER} --build tree --src ${OUT}/tree --out ${OUT}/got -D CMAKE_C_COMPILER=${CC}
            -D XSPE_SRC=${SRC} -D TEXT=${OUT}/text
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    string(REGEX MATCH "== made ([^\n]+)" made "${text}")
    if(NOT rc EQUAL 0 OR NOT made)
        message(FATAL_ERROR "${TREE}: the builder's program: ${rc}\n${text}")
    endif()
    execute_process(COMMAND ${CMAKE_MATCH_1} RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(NOT rc EQUAL 0 OR NOT text STREQUAL "TRYCOMPILE:made\n")
        message(FATAL_ERROR "${CMAKE_MATCH_1}: ${rc}\n${text}")
    endif()
    # a target's definitions and include directories in a rule's command are CMake's
    execute_process(COMMAND ${CMAKE_COMMAND} --build ${OUT}/want --target kit
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${TREE}: CMake's program: ${rc}\n${text}")
    endif()
    file(READ ${OUT}/want/given.txt want_given)
    file(READ ${OUT}/got/given.txt got_given)
    if(NOT got_given STREQUAL want_given OR NOT want_given MATCHES "WHAT=0[|]TEXT=\"made\"\n.*[|]BUILD/include]")
        message(FATAL_ERROR "${TREE}, a target's words in a rule:\n--- CMake\n${want_given}--- the builder\n${got_given}")
    endif()
    # an expression that is none, and an option without its value, stop the builder: nothing is read as if they were not there
    foreach(words "REGEX [[(]]" "REGEX" "LIMIT_COUNT" "LIMIT_COUNT few" "LIMIT_COUNT -1")
        file(WRITE ${OUT}/refused.cmake "file(STRINGS ${OUT}/text lines ${words})\nmessage(\"\${lines}\")\n")
        execute_process(COMMAND ${BUILDER} -P ${OUT}/refused.cmake RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
        if(rc EQUAL 0 OR NOT text MATCHES "refused.cmake:1: file\\(\\): (file\\(STRINGS\\)|the regular expression)")
            message(FATAL_ERROR "the builder takes file(STRINGS ... ${words}): ${rc}\n${text}")
        endif()
    endforeach()
    # an xcc whose own folder has no library, as an Android app's: each link gets --xcc-libc's, and no compile does
    file(WRITE ${OUT}/bin/xcc "#!/bin/sh
[ \"$1\" = --version ] && { echo 'xcc (xspe) 1.0'; exit 0; }
link=1 libc= n=$#
while [ $n -gt 0 ]; do
    word=$1
    shift
    n=$((n - 1))
    case $word in
    --libc-dir) libc=$1; shift; n=$((n - 1)); continue ;;
    -static|--syslib) continue ;;
    -c|-E|-S) link=0 ;;
    esac
    set -- \"$@\" \"$word\"
done
[ $link = 1 ] && [ \"$libc\" != '${OUT}/libc' ] && { echo \"no library: '$libc'\" >&2; exit 3; }
[ $link = 0 ] && [ -n \"$libc\" ] && { echo 'a library for a compile' >&2; exit 4; }
exec '${CC}' \"$@\"
")
    file(CHMOD ${OUT}/bin/xcc PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
    set(run ${BUILDER} --build tree --src ${OUT}/tree --out ${OUT}/xcc -D CMAKE_C_COMPILER=${OUT}/bin/xcc
        -D XSPE_SRC=${SRC} -D TEXT=${OUT}/text)
    execute_process(COMMAND ${run} RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(rc EQUAL 0 OR NOT text MATCHES "no library: ''")
        message(FATAL_ERROR "xcc with no library: ${rc}\n${text}")
    endif()
    execute_process(COMMAND ${run} --xcc-libc ${OUT}/libc RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(NOT rc EQUAL 0 OR NOT text MATCHES "== made ")
        message(FATAL_ERROR "xcc with --xcc-libc: ${rc}\n${text}")
    endif()
    file(READ ${OUT}/xcc/answers.txt got)
    if(NOT got STREQUAL want)
        message(FATAL_ERROR "xcc with --xcc-libc:\n--- CMake\n${want}--- the builder\n${got}")
    endif()
endif()
if(XCC_FIRST)
    file(REMOVE_RECURSE ${OUT})
    file(MAKE_DIRECTORY ${OUT}/tree/src/sys ${OUT}/none)
    file(WRITE ${OUT}/tree/CMakeLists.txt "cmake_minimum_required(VERSION 3.28)\nproject(tree C)\nset(XSPE_KIT_CC xcc CACHE STRING \"\")\n"
        "set(XSPE_TOOLS_CC xcc CACHE STRING \"\")\nmessage(STATUS \"kit \${XSPE_KIT_CC}, tools \${XSPE_TOOLS_CC}\")\n")
    file(WRITE ${OUT}/path/cc "#!/bin/sh\nPATH='$ENV{PATH}' exec '${XCC_FIRST}' \"$@\"\n")
    file(WRITE ${OUT}/whole/xcc "#!/bin/sh\n[ \"$1\" = --version ] && { echo 'xcc (xspe) 1.0'; exit 0; }\nPATH='$ENV{PATH}' exec '${XCC_FIRST}' \"$@\"\n")
    file(WRITE ${OUT}/broken/xcc "#!/bin/sh\n[ \"$1\" = --version ] && { echo 'xcc (xspe) 1.0'; exit 0; }\necho 'xcc: no cbcaot' >&2\nexit 3\n")
    file(CHMOD ${OUT}/path/cc ${OUT}/whole/xcc ${OUT}/broken/xcc PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
    foreach(d whole broken none)
        file(COPY_FILE ${BUILDER} ${OUT}/${d}/xmbtools)
        file(CHMOD ${OUT}/${d}/xmbtools PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
    endforeach()
    # the folder of the builder | the PATH | its options | it ends well | what it says
    foreach(case "whole|${OUT}/path||yes|the C compiler: ${OUT}/whole/xcc (XCC "
            "whole|${OUT}/path|CMAKE_C_COMPILER=xcc|yes|the C compiler: ${OUT}/whole/xcc (XCC "
            "whole|${OUT}/path|XSPE_KIT_CC=cc|yes|the C compiler: ${OUT}/path/cc ("
            "whole|${OUT}/path|XSPE_KIT_CC=cc|yes|kit cc, tools cc"
            "whole|${OUT}/path|CMAKE_C_COMPILER=cc|yes|the C compiler: ${OUT}/path/cc ("
            "none|${OUT}/path||yes|${OUT}/path/cc makes the tree's xcc, which compiles kit.c"
            "none|${OUT}/path||yes|kit xcc, tools xcc"
            "none|${OUT}/whole||yes|the C compiler: ${OUT}/whole/xcc (XCC "
            "none|${OUT}/none||no|no xcc is beside this program or on the PATH"
            "broken|${OUT}/path||no|no other compiler is taken in xcc's place (the system's compiler: Settings, Compiler, System cc, or -D XSPE_KIT_CC=cc)")
        string(REPLACE "|" ";" case "${case}")
        list(GET case 0 dir)
        list(GET case 1 path)
        list(GET case 2 option)
        list(GET case 3 well)
        list(GET case 4 want)
        set(ENV{PATH} "${path}")
        if(option)
            set(option -D ${option})
        endif()
        execute_process(COMMAND ${OUT}/${dir}/xmbtools --build tree --configure-only --src ${OUT}/tree --out ${OUT}/kit ${option}
            RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
        string(FIND "${text}" "${want}" at)
        if(at EQUAL -1 OR (rc EQUAL 0 AND NOT well) OR (well AND NOT rc EQUAL 0))
            message(FATAL_ERROR "the builder in ${dir}, PATH=${path} ${option}: ${rc}, and not \"${want}\"\n${text}")
        endif()
    endforeach()
endif()
if(NEXT_CC)
    file(REMOVE_RECURSE ${OUT})
    file(MAKE_DIRECTORY ${OUT}/bad ${OUT}/good)
    file(WRITE ${OUT}/bad/cc "#!/bin/sh\necho \"cannot execute 'cc1'\" >&2\nexit 3\n")
    file(WRITE ${OUT}/good/cc "#!/bin/sh\nexec '${NEXT_CC}' \"$@\"\n")
    file(CHMOD ${OUT}/bad/cc ${OUT}/good/cc PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
    set(ENV{PATH} "${OUT}/bad:${OUT}/good:$ENV{PATH}")
    set(run ${BUILDER} --build subleq --configure-only --src ${SRC} --out ${OUT}/kit)
    execute_process(COMMAND ${run} RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    string(FIND "${text}" "cannot execute 'cc1'\n-- passed over: ${OUT}/bad/cc cannot make a program" passed)
    string(FIND "${text}" "the C compiler: ${OUT}/good/cc (" taken)
    if(NOT rc EQUAL 0 OR passed EQUAL -1 OR taken EQUAL -1)
        message(FATAL_ERROR "a cc that makes no program, and then one that does: ${rc}\n${text}")
    endif()
    file(WRITE ${OUT}/bad/cc "#!/bin/sh\nexit 3\n")
    execute_process(COMMAND ${run} -D CMAKE_C_COMPILER=${OUT}/bad/cc RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(rc EQUAL 0 OR NOT text MATCHES "error: the C compiler cannot make a program of [^\n]*exit status 3 [^\n]*printed nothing")
        message(FATAL_ERROR "a cc by name that makes no program: ${rc}\n${text}")
    endif()

    # This compiler works, but the project's compiler policy rejects its version.
    file(WRITE ${OUT}/bad/cc "#!/bin/sh\nif [ \"$1\" = --version ]; then echo 'clang version 22.1.8'; exit 0; fi\nexec '${NEXT_CC}' \"$@\"\n")
    execute_process(COMMAND ${run} RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    string(FIND "${text}" "-- passed over: ${OUT}/bad/cc (Clang 22.1.8" passed)
    string(FIND "${text}" "the C compiler: ${OUT}/good/cc (" taken)
    if(NOT rc EQUAL 0 OR passed EQUAL -1 OR taken EQUAL -1)
        message(FATAL_ERROR "automatic search did not skip Clang 22: ${rc}\n${text}")
    endif()
    execute_process(COMMAND ${run} -D XSPE_ALLOW_LLVM22=ON RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    string(FIND "${text}" "the C compiler: ${OUT}/bad/cc (Clang 22.1.8)" taken)
    if(NOT rc EQUAL 0 OR taken EQUAL -1)
        message(FATAL_ERROR "explicit opt-in did not allow Clang 22: ${rc}\n${text}")
    endif()
    execute_process(COMMAND ${run} -D CMAKE_C_COMPILER=${OUT}/bad/cc RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(rc EQUAL 0 OR NOT text MATCHES "Clang 22.1.8 .*is refused")
        message(FATAL_ERROR "explicit compiler did not reach the project check: ${rc}\n${text}")
    endif()
    file(COPY ${BUILDER} DESTINATION ${OUT}/bad)
    get_filename_component(name "${BUILDER}" NAME)
    set(ENV{PATH} "${OUT}/bad")
    execute_process(COMMAND ${OUT}/bad/${name} --build subleq --configure-only --src ${SRC} --out ${OUT}/kit
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    if(rc EQUAL 0 OR NOT text MATCHES "no xcc is beside this program or on the PATH.*Clang 22 was refused")
        message(FATAL_ERROR "missing diagnostic for Clang 22 alone: ${rc}\n${text}")
    endif()
    # Keep xcc beside the builder and off PATH. Stop after proving which compiler was selected.
    file(MAKE_DIRECTORY ${OUT}/bundle)
    file(COPY ${BUILDER} DESTINATION ${OUT}/bundle)
    file(WRITE ${OUT}/bundle/xcc "#!/bin/sh\nif [ \"$1\" = --version ]; then echo 'xcc (xspe)'; exit 0; fi\nexit 3\n")
    file(CHMOD ${OUT}/bundle/xcc PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
    execute_process(COMMAND ${OUT}/bundle/${name} --build subleq --configure-only --src ${SRC} --out ${OUT}/kit
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE text)
    string(FIND "${text}" "the C compiler: ${OUT}/bundle/xcc (XCC " taken)
    if(rc EQUAL 0 OR taken EQUAL -1 OR NOT text MATCHES "exit status 3")
        message(FATAL_ERROR "did not try the bundled xcc after Clang 22: ${rc}\n${text}")
    endif()
endif()
if(COMMANDS)
    set(never
        # FFmpeg and what comes through CPM: the builder's kits have XSPE_MEDIA_HOST=none (tools/gui/README.md)
        "cmake/ffmpeg.cmake: externalproject_add"
        "cmake/ffmpeg.cmake: externalproject_add_step"
        "cmake/ffmpeg.cmake: externalproject_add_stepdependencies"
        "cmake/deps_cache.cmake: externalproject_add_step"
        "cmake/cpmutil/CPM.cmake: fetchcontent_declare"
        "cmake/cpmutil/CPM.cmake: fetchcontent_getproperties"
        "cmake/cpmutil/CPM.cmake: fetchcontent_makeavailable"
        "cmake/cpmutil/CPM.cmake: fetchcontent_populate"
        # kits for another system than the menu's own, by a cross compiler
        "cmake/android.cmake: get_target_property"
        "cmake/horizonplat.cmake: get_target_property"
        "cmake/lv2plat.cmake: get_target_property"
        "cmake/win32plat.cmake: get_target_property"
        "tools/ctil/host.cmake: externalproject_add"
        # the kit's twin by xcc is the tests' (kit_twin), and XSPE_TOOLS_CC=xcc a developer's switch
        "cmake/kit.cmake: get_target_property"
        "tools/ctil/CMakeLists.txt: get_target_property"
        # XSPE_BUILD_XMB_LISP: the Lisp menu as a program, which a kit is not
        "tools/gui/src/CMakeLists.txt: get_target_property"
        "tools/gui/src/files.cmake: block"
        "tools/gui/src/files.cmake: endblock")
    file(GLOB_RECURSE files RELATIVE ${SRC} ${SRC}/cmake/*.cmake ${SRC}/src/*.cmake ${SRC}/tools/*.cmake
        ${SRC}/tools/*CMakeLists.txt)
    list(FILTER files EXCLUDE REGEX "/tests/")
    execute_process(COMMAND ${BUILDER} --unknown CMakeLists.txt ${files} WORKING_DIRECTORY ${SRC}
        RESULT_VARIABLE rc OUTPUT_VARIABLE text ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xmbtools --unknown: ${rc}\n${err}")
    endif()
    string(REGEX MATCHALL "[^\n]+" lines "${text}")
    set(bad "")
    set(met "")
    foreach(l IN LISTS lines)
        string(REGEX REPLACE ":[0-9]+: " ": " key "${l}")
        list(APPEND met "${key}")
        if(NOT key IN_LIST never)
            string(APPEND bad "${l}\n")
        endif()
    endforeach()
    list(REMOVE_ITEM never ${met})
    if(NOT bad STREQUAL "" OR NOT never STREQUAL "")
        list(JOIN never "\n" never)
        message(FATAL_ERROR "commands that the menu's builder does not know (add them to tools/gui/cmk.c or modules/, or here "
            "with the reason why no kit of the menu comes to them):\n${bad}\nno longer met, to be taken out here:\n${never}")
    endif()
endif()
