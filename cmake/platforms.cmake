# SPDX-License-Identifier: GPL-3.0-or-later
# platforms.cmake: the systems that a kit or a tool of the build runs on (XSPE_PLATFORM), each declared once, here, with
# what no probe can ask it. cmake/switch.cmake reads it, and so does the script that builds a tool (tools/lv2/tool.cmake).
#
# xspe_platform(<name> TERMINAL yes|no PAGES touched|fault|whole [SCREEN <file>] DOC <text>)
#   <name>    XSPE_PLATFORM's word, with /<variant> where the system starts programs in more than one way
#   TERMINAL  yes: who starts a program reads what it writes while it runs
#   PAGES     when memory that a program asks for becomes the machine's. touched: page by page, where it is touched.
#             whole: all of it at once. fault: at once too, but the program is told of its own page faults, and its host
#             code can give the page then
#   SCREEN    the header, below tools/ctil/resolute, with what the screen of a tool asks of this host
#             (tools/ctil/resolute/common/toolscr.h). Where TERMINAL is no there is one
#
# A tool computes for minutes and draws nothing by itself. What it gets for that follows from these facts alone
# (xspe_platform_tool): the screen where there is no terminal, and pages on demand where the system leaves them to us.
include_guard()
set(XSPE_PLATFORMS "")

function(xspe_platform name)
    cmake_parse_arguments(p "" "TERMINAL;PAGES;SCREEN;DOC" "" ${ARGN})
    if(NOT p_TERMINAL MATCHES "^(yes|no)$")
        message(FATAL_ERROR "platforms.cmake: ${name}: TERMINAL is yes or no, not '${p_TERMINAL}'")
    endif()
    if(NOT p_PAGES MATCHES "^(touched|fault|whole)$")
        message(FATAL_ERROR "platforms.cmake: ${name}: PAGES is touched, fault or whole, not '${p_PAGES}'")
    endif()
    if(p_TERMINAL STREQUAL "no" AND NOT p_SCREEN)
        message(FATAL_ERROR "platforms.cmake: ${name} has no terminal and names no SCREEN: a tool that runs there would show "
            "nothing for minutes (tools/ctil/resolute/common/toolscr.h says what the file holds)")
    endif()
    if(NOT p_DOC)
        message(FATAL_ERROR "platforms.cmake: ${name} has no DOC")
    endif()
    set(XSPE_PLATFORMS ${XSPE_PLATFORMS} ${name} PARENT_SCOPE)
    foreach(k TERMINAL PAGES SCREEN DOC)
        set_property(GLOBAL PROPERTY "XSPE_PLATFORM ${name} ${k}" "${p_${k}}")
    endforeach()
endfunction()

xspe_platform(unix TERMINAL yes PAGES touched DOC "a POSIX system")
xspe_platform(unix/ios TERMINAL no PAGES touched SCREEN unix/toolhost.h DOC "an app of iOS")
xspe_platform(dos TERMINAL yes PAGES whole DOC "MS-DOS, XSPE_HOST=i386, cmake/dosplat.cmake")
xspe_platform(android/app TERMINAL no PAGES touched SCREEN unix/toolhost.h DOC "an app of Android, cmake/android.cmake")
xspe_platform(android/rooted TERMINAL yes PAGES touched DOC "a program that adb's shell starts, cmake/android.cmake")
xspe_platform(win32 TERMINAL yes PAGES touched DOC "Windows by mingw-w64, cmake/win32plat.cmake")
xspe_platform(lv2 TERMINAL no PAGES fault SCREEN lv2/toolhost.h DOC "the PS3's GameOS, XSPE_HOST=ppc, cmake/lv2plat.cmake")
xspe_platform(horizon TERMINAL no PAGES whole SCREEN horizon/toolhost.h DOC "the Switch, XSPE_HOST=a64, cmake/horizonplat.cmake")

# xspe_platform_names(<out>): XSPE_PLATFORM's words, each once
function(xspe_platform_names out)
    set(names ${XSPE_PLATFORMS})
    list(TRANSFORM names REPLACE "/.*" "")
    list(REMOVE_DUPLICATES names)
    set(${out} ${names} PARENT_SCOPE)
endfunction()

# xspe_platform_doc(<out>): each system with what it is, for a message
function(xspe_platform_doc out)
    set(text)
    foreach(name ${XSPE_PLATFORMS})
        xspe_platform_get(doc ${name} DOC)
        string(REGEX REPLACE "/.*" "" word ${name})
        list(APPEND text "${word} (${doc})")
    endforeach()
    list(JOIN text ", " text)
    set(${out} "${text}" PARENT_SCOPE)
endfunction()

# xspe_platform_get(<out> <name> <key>)
function(xspe_platform_get out name key)
    if(NOT name IN_LIST XSPE_PLATFORMS)
        message(FATAL_ERROR "platforms.cmake: no system ${name}: ${XSPE_PLATFORMS}")
    endif()
    get_property(v GLOBAL PROPERTY "XSPE_PLATFORM ${name} ${key}")
    set(${out} "${v}" PARENT_SCOPE)
endfunction()

# xspe_platform_tool(<defs out> <srcs out> <name>): the C's options and files of a tool that computes for long and draws
# nothing by itself, on the system NAME
function(xspe_platform_tool defs_out srcs_out name)
    set(defs)
    set(srcs)
    xspe_platform_get(terminal ${name} TERMINAL)
    xspe_platform_get(pages ${name} PAGES)
    xspe_platform_get(screen ${name} SCREEN)
    if(terminal STREQUAL "no")
        if(NOT EXISTS ${CMAKE_CURRENT_FUNCTION_LIST_DIR}/../tools/ctil/resolute/${screen})
            message(FATAL_ERROR "platforms.cmake: ${name}: no file tools/ctil/resolute/${screen}")
        endif()
        list(APPEND defs -DCTIL_TOOL_SCREEN "-DCTIL_TOOL_HOST=\"../${screen}\"")
        list(APPEND srcs common/toolscr.c)
    endif()
    if(pages STREQUAL "fault")
        list(APPEND defs -DCTIL_PAGES_ON_FAULT)
    endif()
    set(${defs_out} ${defs} PARENT_SCOPE)
    set(${srcs_out} ${srcs} PARENT_SCOPE)
endfunction()
