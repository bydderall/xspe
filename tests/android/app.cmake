# SPDX-License-Identifier: GPL-3.0-or-later
# app.cmake: an Android app's activity and window (tools/ctil/resolute/android/app.c, window/winand.c) built for the
# building system against ndkfake.h, then app.c's scenes run: again and turn (0), back and quit (the main's
# status, 7), and tool, a main that only computes, with the screen that such a one has in an app (70).
# cmake -DCC=... -DRT=<resolute dir> -DT=<tests/android> -DOUT=<scratch> -P app.cmake
cmake_minimum_required(VERSION 3.28)
foreach(h configuration log looper native_activity native_window)
    file(WRITE ${OUT}/ndk/android/${h}.h "")
endforeach()
file(WRITE ${OUT}/ndk/jni.h "")
include(${RT}/../../../cmake/platforms.cmake)
xspe_platform_tool(tool_defs tool_srcs android/app)
list(TRANSFORM tool_srcs PREPEND ${RT}/)
set(flags -std=gnu11 -O1 -Wall -Wextra -Werror -pthread -D__ANDROID_API__=21 -DCTIL_PREFIX=t_
    "-DCTIL_WINDOW_HOST=\"android_ndk\"" -DCTIL_WINDOW_ANDROID -DCTIL_WINDOW_ANDROID_NDK -DCTIL_WINDOW_NO_VULKAN
    ${tool_defs} -I${OUT}/ndk -I${RT}/common -I${RT}/window -I${RT}/android -include ${T}/ndkfake.h)
# the kit's main is app.c's kit_main: an app's main is a function that the activity's file calls
execute_process(COMMAND ${CC} ${flags} -c ${T}/app.c -o ${OUT}/test.o COMMAND_ERROR_IS_FATAL ANY)
execute_process(COMMAND ${CC} ${flags} -Dmain=kit_main ${RT}/android/app.c ${RT}/window/winand.c
        ${RT}/window/window.c ${tool_srcs} ${OUT}/test.o -o ${OUT}/app
    COMMAND_ERROR_IS_FATAL ANY)
foreach(scene "again|0" "turn|0" "back|7" "quit|7" "tool|70")
    string(REPLACE "|" ";" scene "${scene}")
    list(GET scene 0 name)
    list(GET scene 1 want)
    execute_process(COMMAND ${OUT}/app ${name} OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 60)
    message("${name}: ${rc}\n${out}${err}")
    if(NOT rc STREQUAL want)
        message(SEND_ERROR "android_app ${name}: it ended with ${rc}, not ${want} (99: the process stayed)")
    endif()
endforeach()
