# SPDX-License-Identifier: GPL-3.0-or-later
# Native Lisp Console OS GUI (tools/gui/src/): one declarative build description for all
# platforms (unix, win32, android, lv2) and all GPU presenters (vk, rsx, dx12, mtl, amdgpu,
# adreno, sw).
include(${CMAKE_CURRENT_LIST_DIR}/files.cmake)

# Declarative per-system table: resolute, host C sources (comma-separated under resolute/),
# screen Lisp file, target rule (exe, android_shared, lv2), and companion target.
set(gui_sys_unix    "unix|unix/unix.c,unix/media.c|mscr.lisp|exe|builder")
set(gui_sys_win32   "win32|win32/win32.c,unix/media.c|mscr.lisp|exe|builder")
set(gui_sys_android "unix|unix/unix.c,unix/media.c|mscr.lisp|android_shared|apk")
set(gui_sys_lv2     "lv2||mscrnone.lisp|lv2|ps3_launch")

if(XSPE_PLATFORM STREQUAL "lv2")
    if(NOT TARGET ${XSPE_PREFIX} OR NOT XSPE_WINDOW_HOST_IS MATCHES "^lv2_" OR NOT XSPE_INPUT_HOST_IS STREQUAL "lv2_pad")
        message(FATAL_ERROR "The bar on LV2 needs the kit's window (${XSPE_WINDOW_HOST_IS}) and pads (${XSPE_INPUT_HOST_IS})")
    endif()
    set(gui_sys_key lv2)
elseif(XSPE_PLATFORM STREQUAL "android")
    if(NOT TARGET ${XSPE_PREFIX} OR XSPE_WINDOW_HOST_IS STREQUAL "sdl3" OR XSPE_INPUT_HOST_IS STREQUAL "sdl3")
        message(FATAL_ERROR "The Lisp frontend needs a native window and input host, not SDL 3")
    endif()
    if(XSPE_ANDROID_ROOTED)
        set(gui_sys_key unix)
    else()
        set(gui_sys_key android)
    endif()
elseif(XSPE_PLATFORM STREQUAL "unix")
    if(NOT TARGET ${XSPE_PREFIX} OR XSPE_WINDOW_HOST_IS STREQUAL "sdl3" OR XSPE_INPUT_HOST_IS STREQUAL "sdl3")
        message(FATAL_ERROR "The Lisp frontend needs a window and an input host of the system's own (Unix, Android, Windows), not SDL 3")
    endif()
    if(XSPE_ON_WINDOWS)
        set(gui_sys_key win32)
    else()
        set(gui_sys_key unix)
    endif()
else()
    message(FATAL_ERROR "Unsupported XSPE_PLATFORM=${XSPE_PLATFORM} for the Lisp frontend")
endif()

string(REPLACE "|" ";" gui_sys_row "${gui_sys_${gui_sys_key}}")
list(GET gui_sys_row 0 system)
list(GET gui_sys_row 1 sys_sources_csv)
string(REPLACE "," ";" sys_sources "${sys_sources_csv}")
list(GET gui_sys_row 2 screen_lisp)
list(GET gui_sys_row 3 target_kind)
list(GET gui_sys_row 4 companion)

set(rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute)
xspe_gui_gpu_spec(${XSPE_GPU} backend resolute_gpu gpu_sources gpu_lisp gpu_deps)
xspe_gui_program(program)

set(extra_core)
set(host_layer)
set(ctil_deps ${gpu_deps})
if(target_kind STREQUAL "lv2")
    # LV2 keeps the build's description behind core (window size and 16 MiB staging) and
    # supplies its host functions in Lisp (src/os/lv2/host.lisp).
    set(extra_core ${XSPE_BUILD_LISP} ${XSPE_BUILD_MODEL_LISP})
    xspe_lv2_lisp_host(host_layer ${PROJECT_SOURCE_DIR})
    if(XSPE_GPU STREQUAL "rsx")
        list(APPEND ctil_deps ${XSPE_PREFIX})
    endif()
endif()

xspe_gui_lisp_list(lisp
    EXTRA_CORE ${extra_core}
    GPU_LISP ${gpu_lisp}
    PROGRAM ${program}
    SCREEN_LISP ${CMAKE_CURRENT_LIST_DIR}/${screen_lisp}
    HOST_LAYER ${host_layer})

set(out ${CMAKE_CURRENT_BINARY_DIR}/xmb.c)
xspe_write_rsp(${out}.rsp ${lisp})
add_custom_command(OUTPUT ${out}
    COMMAND $<TARGET_FILE:ctil> @${xspe_ctilw_rsp} --emit ${out} ${xspe_ctil_cache_args}
            -R ${system},${resolute_gpu} --prefix xmb @${out}.rsp
    DEPENDS ctil ${out}.rsp ${xspe_ctilw_rsp} ${lisp} ${ctil_deps} VERBATIM)

set(app xspe_xmb_lisp)
if(target_kind STREQUAL "lv2")
    # Staging is the window's top sixteenth (src/lib/util.lisp).
    math(EXPR at "${XSPE_HOST_MEM_WINDOW} - ${XSPE_HOST_MEM_WINDOW} / 16" OUTPUT_FORMAT HEXADECIMAL)
    file(CONFIGURE OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/lv2parts.h CONTENT "#define CTIL_LV2_PARTS {0u,1u},{${at}u,16u}\n")
    lv2_program_target(${app} xmb ${app} ${out} ON ${CMAKE_CURRENT_BINARY_DIR})
    add_dependencies(${app} ${XSPE_PREFIX})
    # EBOOT.BIN launcher that starts the menu on the PS3 (tools/lv2/launch.c).
    set(launch ${CMAKE_CURRENT_BINARY_DIR}/launch/launch.elf)
    xspe_lv2_nums(launch_in ${PROJECT_SOURCE_DIR})
    xspe_lv2_imports(launch_imp ${PROJECT_SOURCE_DIR})
    add_custom_command(OUTPUT ${launch}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_rsp} -DCC=${CMAKE_C_COMPILER} -DLLD=${XSPE_LLD}
            -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${launch} -P ${PROJECT_SOURCE_DIR}/tools/lv2/launch.cmake
        DEPENDS ctil ${xspe_ctil_rsp} ${launch_in} ${launch_imp} ${PROJECT_SOURCE_DIR}/tools/lv2/launch.c
            ${PROJECT_SOURCE_DIR}/tools/lv2/launch.cmake ${PROJECT_SOURCE_DIR}/tools/lv2/lv2prog.cmake
            ${rt}/lv2/start.c ${PROJECT_SOURCE_DIR}/tools/lv2/lv2layout.lisp ${PROJECT_SOURCE_DIR}/tools/lv2/lv2ld.lisp
        COMMENT "tools/lv2: the program that starts the menu"
        VERBATIM)
    add_custom_target(xspe_ps3_launch DEPENDS ${launch})
    return()
endif()

set(sources)
foreach(s IN LISTS sys_sources gpu_sources)
    list(APPEND sources ${rt}/${s})
endforeach()
if(backend STREQUAL "metal")
    set_source_files_properties(${rt}/metal/metal.m ${rt}/metal/present.m PROPERTIES COMPILE_OPTIONS "-fno-objc-arc")
endif()
list(APPEND sources ${CMAKE_CURRENT_LIST_DIR}/mscr.c ${PROJECT_SOURCE_DIR}/tools/gui/gscreen.c)

if(target_kind STREQUAL "android_shared")
    add_library(${app} SHARED ${out} ${sources} ${rt}/android/app.c ${rt}/android/state.c)
    target_compile_definitions(${app} PRIVATE CTIL_ANDROID_MENU_APP)
    target_link_libraries(${app} PRIVATE android log)
else()
    add_executable(${app} ${out} ${sources})
endif()
if(XSPE_PLATFORM STREQUAL "android")
    xspe_android_kit(${app})
endif()

if(companion STREQUAL "builder" AND NOT CMAKE_CROSSCOMPILING)
    include(${CMAKE_CURRENT_LIST_DIR}/builder.cmake)
    xspe_gui_builder(xspe_xmb_builder)
    add_dependencies(${app} xspe_xmb_builder)
elseif(companion STREQUAL "apk")
    add_custom_target(xspe_xmb_lisp_apk
        COMMAND ${PROJECT_SOURCE_DIR}/tools/android/apk.sh
                $<TARGET_FILE:${app}> xmb ${CMAKE_CURRENT_BINARY_DIR}
        DEPENDS ${app} ${PROJECT_SOURCE_DIR}/tools/android/apk.sh
        COMMENT "Packaging dev.xspe.xmb Android APK (libxspe_xmb_lisp.so)")
endif()

# Keep input on the same window connection as the configured kit.
get_target_property(inputs ${XSPE_PREFIX} SOURCES)
list(FILTER inputs INCLUDE REGEX "/(hid/hid[^/]+|unix/(evdev|hidraw)|android/ainput|win32/hid[a-z]+)\\.c$")
get_target_property(defs ${XSPE_PREFIX} COMPILE_DEFINITIONS)
list(FILTER defs INCLUDE REGEX "^CTIL_(INPUT_|XCB_|XRAW_|WLRAW_|EVDEV_|HIDRAW_|XINPUT|RAWINPUT_|WINRAW_|MEM_)")
# xspe_xmb_lisp does not load ${XSPE_BUILD_LISP} (:mem-wide), so never inherit the kit's CTIL_MEM_IN_WMEM.
list(FILTER defs EXCLUDE REGEX "^CTIL_MEM_IN_WMEM(=|$)")
target_sources(${app} PRIVATE ${inputs})
target_compile_definitions(${app} PRIVATE CTIL_PREFIX=xmb CTIL_AUDIO_NONE ${defs})
target_include_directories(${app} PRIVATE ${PROJECT_SOURCE_DIR}/tools/gui ${rt}/common ${rt}/unix ${rt}/android ${rt}/win32 ${rt}/${backend} ${XSPE_GEN_DIR})
if(XSPE_ON_WINDOWS)
    target_include_directories(${app} PRIVATE ${PROJECT_SOURCE_DIR}/tools/gui/win)
endif()
target_compile_options(${app} PRIVATE ${XSPE_HOST_C_FLAGS} -ffp-contract=off)
if(MSVC)
    set_source_files_properties(${out} PROPERTIES COMPILE_OPTIONS "/FI${CMAKE_CURRENT_LIST_DIR}/mscr.h")
else()
    set_source_files_properties(${out} PROPERTIES COMPILE_OPTIONS "-include;${CMAKE_CURRENT_LIST_DIR}/mscr.h")
endif()
target_link_options(${app} PRIVATE ${XSPE_HOST_LINK_FLAGS})
set_target_properties(${app} PROPERTIES C_STANDARD 99 C_EXTENSIONS ON)
find_package(Threads REQUIRED)
if(XSPE_ON_WINDOWS)
    target_link_libraries(${app} PRIVATE user32 gdi32 winmm)
    if(XSPE_INPUT_HOST_IS STREQUAL "rawinput_xinput")
        target_link_libraries(${app} PRIVATE ${XSPE_XINPUT_LIB})
    endif()
    if(XSPE_INPUT_HOST_IS MATCHES "^rawinput_hid")
        target_link_libraries(${app} PRIVATE hid)
    endif()
else()
    target_link_libraries(${app} PRIVATE m Threads::Threads)
endif()
xspe_window_target(${app} ${rt} ${rt} OFF)
if(gpu_deps)
    add_dependencies(${app} ${gpu_deps})
endif()
if(backend STREQUAL "vulkan")
    target_include_directories(${app} PRIVATE ${XSPE_VULKAN_INCLUDE})
    target_link_libraries(${app} PRIVATE ${XSPE_VULKAN_LIB})
elseif(backend STREQUAL "dx12")
    target_compile_definitions(${app} PRIVATE CTIL_WINDOW_NO_VULKAN)
    target_link_libraries(${app} PRIVATE d3d12 dxgi)
elseif(backend STREQUAL "metal")
    target_compile_definitions(${app} PRIVATE CTIL_WINDOW_NO_VULKAN)
    target_link_libraries(${app} PRIVATE "-framework Metal" "-framework QuartzCore" "-framework Foundation")
else()
    target_compile_definitions(${app} PRIVATE CTIL_WINDOW_NO_VULKAN)
endif()
if(XSPE_GPU STREQUAL "rsx")
    target_include_directories(${app} PRIVATE ${rt}/rsx)
elseif(XSPE_GPU STREQUAL "amdgpu")
    target_include_directories(${app} PRIVATE ${rt}/amdgpu)
endif()
