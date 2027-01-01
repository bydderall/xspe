# SPDX-License-Identifier: GPL-3.0-or-later
# A scripted run with a hand on the pad (padlive.lisp, with the unix and vulkan resolutes, no GPU used): a pad
# script drives pad 0 and --pad-live, the tests' hand, presses over it. The guest must get the live press merged
# over the script, each live press said on the error stream, the run's "run: touched by hand: N presses", and in
# --pad-route the route as the guest got it, a pad script; that route, replayed alone, must give the guest the same
# input, touched by hand 0 times. A close by the hand ends a run that says so, with its frame; KIT_PAD_LIVE in the
# environment is no hand (tools/ctil/resolute/common/setting.h: a setting is its option).
# cmake -DCTIL=... -DCC=... -DRT=<resolute dir> -DVKINC=... -DVKLIB=... -DINPUT="files" -DOUT=dir -P padlive.cmake
cmake_minimum_required(VERSION 3.28)
# ctil's options from the test (-DCTIL_OPTS=@<file>, tests/CMakeLists.txt): ctil reads no environment variable
if(CTIL_OPTS)
    list(APPEND CTIL ${CTIL_OPTS})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../caches.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/padlive.c ${ctil_cache_args} -R unix,vulkan ${ctil_prefix} ${INPUT}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed: ${err}")
endif()
set(flags -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label -Wno-unused-parameter
    -Wno-unused-function -Wno-unused-but-set-variable ${cc_prefix})
xspe_cc_build(${OUT}/padlive
    FLAGS ${flags} -I${RT}/common -I${RT}/unix -I${RT}/vulkan -I${VKINC}
    SOURCES ${OUT}/padlive.c ${RT}/unix/unix.c ${RT}/unix/media.c ${RT}/unix/oss.c ${RT}/vulkan/vulkan.c
        ${RT}/vulkan/present.c
    LINK ${VKLIB} -lm -pthread)
file(WRITE ${OUT}/script.pad "5 press cross\n15 release cross\n25 stick L 1 0\n30 neutral\n32 touch front .5 .25\n36 untouch front\n")
# the hand: a press of its own, one of the button the script let go, a stick over the script's, a touch over the script's and
# one alone
file(WRITE ${OUT}/live.pad "10 press circle\n12 release circle\n13 press home\n14 release home\n20 press cross\n22 release cross\n26 stick L -1 0\n28 stick L 0 0\n31 touch rear 1 0\n33 touch front 0 1\n34 untouch front\n35 untouch rear\n37 touch front .2 .8\n38 untouch front\n")
file(REMOVE ${OUT}/route.pad)
execute_process(COMMAND ${OUT}/padlive --no-gpu --deterministic --frames 40 --pad-script ${OUT}/script.pad
        --pad-live ${OUT}/live.pad --pad-route ${OUT}/route.pad image
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("merged run: exit ${rc}\n${out}${err}")
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the merged run ended with status ${rc}")
endif()
foreach(line "pad: live press circle at frame 10" "pad: live press home at frame 13" "pad: live press cross at frame 20"
        "pad: live touch rear at frame 31" "pad: live touch front at frame 33" "pad: live touch front at frame 37")
    string(FIND "${err}" "${line}" at)
    if(at EQUAL -1)
        message(FATAL_ERROR "no \"${line}\" on the error stream")
    endif()
endforeach()
if(NOT out MATCHES "run: touched by hand: 6 presses")
    message(FATAL_ERROR "no \"run: touched by hand: 6 presses\" in the output")
endif()
# what the guest got: the script's cross, the hand's circle beside it, the hand's cross after the script's, the
# hand's stick over the script's, then the script's again
string(REGEX MATCHALL "pad: frame [^\n]*" got "${out}")
string(REPLACE ";" "\n" got "${got}")
set(want "pad: frame 0 buttons 0000 sticks 80808080
pad: frame 5 buttons 4000 sticks 80808080
pad: frame 10 buttons 6000 sticks 80808080
pad: frame 12 buttons 4000 sticks 80808080
pad: frame 15 buttons 0000 sticks 80808080
pad: frame 20 buttons 4000 sticks 80808080
pad: frame 22 buttons 0000 sticks 80808080
pad: frame 25 buttons 0000 sticks 8080FF80
pad: frame 26 buttons 0000 sticks 80800080
pad: frame 28 buttons 0000 sticks 8080FF80
pad: frame 30 buttons 0000 sticks 80808080")
if(NOT got STREQUAL want)
    message(FATAL_ERROR "the guest got\n${got}\nnot\n${want}")
endif()
# the panels: the script's touch, the hand's over it, the script's again
string(REGEX MATCHALL "touch: frame [^\n]*" touched "${out}")
string(REPLACE ";" "\n" touched "${touched}")
set(want_touched "touch: frame 31 front 000000000 rear 1FFFF0000
touch: frame 32 front 180004000 rear 1FFFF0000
touch: frame 33 front 10000FFFF rear 1FFFF0000
touch: frame 34 front 180004000 rear 1FFFF0000
touch: frame 35 front 180004000 rear 000000000
touch: frame 36 front 000000000 rear 000000000
touch: frame 37 front 13333CCCC rear 000000000
touch: frame 38 front 000000000 rear 000000000")
if(NOT touched STREQUAL want_touched)
    message(FATAL_ERROR "the panels were\n${touched}\nnot\n${want_touched}")
endif()
file(READ ${OUT}/route.pad route)
set(want_route "5 press cross
10 press circle
12 release circle
13 press home
14 release home
15 release cross
20 press cross
22 release cross
25 stick L 1.0000 0.0039
26 stick L -1.0000 0.0039
28 stick L 1.0000 0.0039
30 stick L 0.0039 0.0039
31 touch rear 1.000000 0.000000
32 touch front 0.500008 0.250004
33 touch front 0.000000 1.000000
34 touch front 0.500008 0.250004
35 untouch rear
36 untouch front
37 touch front 0.200000 0.800000
38 untouch front
")
if(NOT route STREQUAL want_route)
    message(FATAL_ERROR "the route written is\n${route}\nnot\n${want_route}")
endif()
# the route replayed alone gives the guest the same input, and nothing by hand
execute_process(COMMAND ${CMAKE_COMMAND} -E env
        ${OUT}/padlive --no-gpu --deterministic --frames 40 --pad-script ${OUT}/route.pad image
    OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc)
string(REGEX MATCHALL "pad: frame [^\n]*" got2 "${out2}")
string(REPLACE ";" "\n" got2 "${got2}")
string(REGEX MATCHALL "touch: frame [^\n]*" touched2 "${out2}")
string(REPLACE ";" "\n" touched2 "${touched2}")
if(NOT rc EQUAL 0 OR NOT got2 STREQUAL got OR NOT touched2 STREQUAL touched OR NOT out2 MATCHES "run: touched by hand: 0 presses")
    message(FATAL_ERROR "the route replayed (exit ${rc}) gave the guest\n${got2}\n${touched2}\nnot what the merged run got\n${got}\n${touched}\n${out2}${err2}")
endif()
# a close by the hand during a run (not the control mode): the run ends there and says so
file(WRITE ${OUT}/close.pad "7 close\n")
execute_process(COMMAND ${OUT}/padlive --no-gpu --deterministic --frames 40 --pad-script ${OUT}/script.pad
        --pad-live ${OUT}/close.pad image
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("closed run: exit ${rc}\n${out}${err}")
if(NOT rc EQUAL 0 OR NOT out MATCHES "\nrun: the window was asked to close: the run ends at frame [78]\n")
    message(FATAL_ERROR "a close by the hand (exit ${rc}) is not said with its frame:\n${out}")
endif()
# a close by the hand with --pad-live alone (no --pad-script, e.g. --headless): still ends cleanly at its frame
execute_process(COMMAND ${OUT}/padlive --no-gpu --headless --deterministic --frames 40
        --pad-live ${OUT}/close.pad image
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("closed run (live alone, headless): exit ${rc}\n${out}${err}")
if(NOT rc EQUAL 0 OR NOT out MATCHES "\nrun: the window was asked to close: the run ends at frame [78]\n")
    message(FATAL_ERROR "a headless close by --pad-live alone (exit ${rc}) is not said with its frame:\n${out}")
endif()
# --pad-live and --pad-route without --pad-script (headless): live presses reach the guest and are recorded
file(REMOVE ${OUT}/route-live.pad)
execute_process(COMMAND ${OUT}/padlive --no-gpu --headless --deterministic --frames 40
        --pad-live ${OUT}/live.pad --pad-route ${OUT}/route-live.pad image
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("live alone run: exit ${rc}\n${out}${err}")
if(NOT rc EQUAL 0 OR NOT out MATCHES "run: touched by hand: 6 presses" OR NOT EXISTS ${OUT}/route-live.pad)
    message(FATAL_ERROR "--pad-live alone (exit ${rc}) did not drive the guest or write the route:\n${out}${err}")
endif()
string(REGEX MATCHALL "pad: frame [^\n]*" got_live "${out}")
string(REPLACE ";" "\n" got_live "${got_live}")
set(want_live "pad: frame 0 buttons 0000 sticks 80808080
pad: frame 10 buttons 2000 sticks 80808080
pad: frame 12 buttons 0000 sticks 80808080
pad: frame 20 buttons 4000 sticks 80808080
pad: frame 22 buttons 0000 sticks 80808080
pad: frame 26 buttons 0000 sticks 80800080
pad: frame 28 buttons 0000 sticks 80808080")
if(NOT got_live STREQUAL want_live)
    message(FATAL_ERROR "--pad-live alone gave the guest\n${got_live}\nnot\n${want_live}")
endif()
# the same hand in the environment (KIT_PAD_LIVE, KIT_PAD_ROUTE) sets nothing: the run goes on to its 40 frames,
# touched by hand 0 times, and writes no route
file(REMOVE ${OUT}/route-env.pad)
execute_process(COMMAND ${CMAKE_COMMAND} -E env KIT_PAD_LIVE=${OUT}/close.pad KIT_PAD_ROUTE=${OUT}/route-env.pad
        ${OUT}/padlive --no-gpu --deterministic --frames 40 --pad-script ${OUT}/script.pad image
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
message("a hand in the environment: exit ${rc}\n${out}${err}")
if(NOT rc EQUAL 0 OR out MATCHES "asked to close" OR NOT out MATCHES "run: touched by hand: 0 presses"
        OR EXISTS ${OUT}/route-env.pad)
    message(FATAL_ERROR "KIT_PAD_LIVE and KIT_PAD_ROUTE in the environment (exit ${rc}) were taken as the hand and "
        "the route:\n${out}${err}")
endif()
