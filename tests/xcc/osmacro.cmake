# SPDX-License-Identifier: GPL-3.0-or-later
# What a target's system defines (src/os/<os>/cc.lisp), by --os= and by --target=: the macros of each, its version,
# the bytes of wchar_t, -dumpmachine; a system that xcc does not link for; nothing because of the host.
# cmake -DXCC=... -DHOST=<the name of the system xcc runs on: Linux, Darwin, Windows, FreeBSD> -DOUT=<a directory>
#     -P osmacro.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
set(bad)
set(text "#include <stddef.h>\n")
foreach(m __unix__ __unix __linux__ __linux __gnu_linux__ __ELF__ __APPLE__ __MACH__ _WIN32 _WIN64 __FreeBSD__
        __FreeBSD_cc_version __SCE__ __ORBIS__ __PROSPERO__ __HORIZON__ __SWITCH__ __PS3__ __LV2__ __CELLOS_LV2__)
    string(APPEND text "#ifdef ${m}\n\"${m}\"=${m}\n#endif\n")
endforeach()
string(APPEND text "wchar=__SIZEOF_WCHAR_T__\n")
file(WRITE ${OUT}/m.c "${text}")
set(unix "__unix__=1 __unix=1")
set(orbis "${unix} __ELF__=1 __FreeBSD__=9 __FreeBSD_cc_version=900001 __SCE__=1")
set(linux "${unix} __linux__=1 __linux=1 __ELF__=1")
if(HOST STREQUAL "Linux")
    set(host "${linux} wchar=4")
elseif(HOST STREQUAL "Darwin")
    set(host "${unix} __APPLE__=1 __MACH__=1 wchar=4")
elseif(HOST STREQUAL "Windows")
    set(host)
elseif(HOST STREQUAL "FreeBSD")
    set(host "${unix} __ELF__=1 __FreeBSD__=15 __FreeBSD_cc_version=1500001 wchar=4")
else()
    set(host "wchar=4")
endif()
# ARGUMENTS|what -dumpmachine says|the macros
foreach(c "-t x86_64-sysv||${host}" "--os=none|elf|wchar=4" "--target=x86_64-unknown-none-elf|elf|wchar=4"
        "--os=linux|linux|${linux} wchar=4" "--target=x86_64-pc-linux-gnu|linux|${linux} wchar=4"
        "--os=macos|darwin|${unix} __APPLE__=1 __MACH__=1 wchar=4"
        "--os=windows|windows|_WIN32=1 _WIN64=1 wchar=4"
        "--target=x86_64-w64-mingw32|windows|_WIN32=1 _WIN64=1 wchar=4"
        "--os=freebsd|freebsd|${unix} __ELF__=1 __FreeBSD__=15 __FreeBSD_cc_version=1500001 wchar=4"
        "--target=x86_64-unknown-freebsd14.2|freebsd|${unix} __ELF__=1 __FreeBSD__=14 __FreeBSD_cc_version=1400001 wchar=4"
        "--os=orbis|orbis|${orbis} __ORBIS__=1 wchar=2" "--target=x86_64-scei-ps4|orbis|${orbis} __ORBIS__=1 wchar=2"
        "--target=x86_64-sie-ps5|prospero|${orbis} __PROSPERO__=1 wchar=2"
        "--os=horizon|horizon|${unix} __ELF__=1 __HORIZON__=1 __SWITCH__=1 wchar=4"
        "--target=aarch64-unknown-horizon|horizon|${unix} __ELF__=1 __HORIZON__=1 __SWITCH__=1 wchar=4"
        "--os=lv2|lv2|${unix} __ELF__=1 __PS3__=1 __LV2__=1 __CELLOS_LV2__=1 wchar=4"
        "--target=x86_64-unknown-lv2|lv2|${unix} __ELF__=1 __PS3__=1 __LV2__=1 __CELLOS_LV2__=1 wchar=4")
    string(REPLACE "|" ";" c "${c}")
    list(GET c 0 flags)
    list(GET c 1 machine)
    list(GET c 2 want)
    if(want STREQUAL "")
        continue()
    endif()
    separate_arguments(flags)
    execute_process(COMMAND ${XCC} ${flags} -E -P m.c WORKING_DIRECTORY ${OUT} OUTPUT_VARIABLE o ERROR_VARIABLE e
        RESULT_VARIABLE rc)
    string(REGEX REPLACE "\"([A-Za-z0-9_]+)\" ?=" "\\1=" o "${o}")
    string(REGEX REPLACE "^.*typedef[^\n]*;" "" o "${o}")
    string(REGEX REPLACE "= " "=" o "${o}")
    string(REGEX REPLACE " =" "=" o "${o}")
    string(REGEX REPLACE "[ \n]+" " " o "${o}")
    string(STRIP "${o}" o)
    if(NOT rc EQUAL 0 OR NOT o STREQUAL want)
        string(APPEND bad "${flags} gave ${rc},\n  '${o}', not\n  '${want}'\n${e}\n")
    endif()
    if(machine)
        execute_process(COMMAND ${XCC} ${flags} -dumpmachine OUTPUT_VARIABLE o)
        if(NOT o MATCHES "^[a-z0-9_]+-xspe-${machine}\n$")
            string(APPEND bad "${flags} -dumpmachine: '${o}', not ${machine}\n")
        endif()
    endif()
endforeach()

# a program for Orbis compiles, with its wchar_t, into an object that says so; the link is refused by name
file(WRITE ${OUT}/w.c "#include <stddef.h>\n_Static_assert(sizeof(wchar_t) == 2 && (wchar_t)-1 > 0 && sizeof(L\"a\") == 4, \"\");\n\
int main(void) { return 0; }\n")
execute_process(COMMAND ${XCC} --os=orbis -c w.c -o w.o WORKING_DIRECTORY ${OUT} RESULT_VARIABLE rc ERROR_VARIABLE e)
file(STRINGS ${OUT}/w.o head LIMIT_COUNT 1)
if(NOT rc EQUAL 0 OR NOT head MATCHES " os=orbis")
    string(APPEND bad "-c for Orbis gave ${rc}, '${head}'\n${e}\n")
endif()
file(WRITE ${OUT}/w4.c "#include <stddef.h>\n_Static_assert(sizeof(wchar_t) == 4, \"\");\nint main(void) { return 0; }\n")
foreach(c "--os=orbis w.c|the link of a program for orbis: " "--os=none w.o|w.o is an object for orbis, and this run is not"
        "--os=ps5 -c w.c -o p.o|" "--os=horizon -c w4.c -o h.o|" "--os=horizon w4.c|the link of a program for horizon: "
        "--os=lv2 -c w4.c -o l.o|" "--os=lv2 w4.c|the link of a program for lv2: "
        "--os=plan9 -c w.c|unknown OS plan9: expected one of none linux ")
    string(REPLACE "|" ";" c "${c}")
    list(GET c 0 flags)
    list(GET c 1 want)
    separate_arguments(flags)
    execute_process(COMMAND ${XCC} ${flags} WORKING_DIRECTORY ${OUT} RESULT_VARIABLE rc ERROR_VARIABLE e OUTPUT_QUIET)
    if((want AND (rc EQUAL 0 OR NOT e MATCHES "${want}")) OR (NOT want AND NOT rc EQUAL 0))
        string(APPEND bad "${flags} gave ${rc}, not '${want}':\n${e}\n")
    endif()
endforeach()
if(bad)
    message(FATAL_ERROR "${bad}")
endif()
