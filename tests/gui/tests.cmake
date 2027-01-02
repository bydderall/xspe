# SPDX-License-Identifier: GPL-3.0-or-later
include(${PROJECT_SOURCE_DIR}/tools/gui/src/files.cmake)
get_property(gui_ctil_srcs GLOBAL PROPERTY xspe_ctil_sources)
add_test(NAME gui_ctil0_sources
    COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} "-DCTIL_SRCS=${gui_ctil_srcs}" -P ${CMAKE_CURRENT_LIST_DIR}/ctil0_sources.cmake)
# xspe's own builder (tools/gui: a menu's "Make it", xmb --build) reads the tree's CMake files as CMake does, and configures
# a kit
if((CMAKE_HOST_UNIX OR CMAKE_HOST_WIN32) AND NOT CMAKE_CROSSCOMPILING)
    include(${PROJECT_SOURCE_DIR}/tools/gui/src/builder.cmake)
    xspe_gui_builder(gui_test_builder)
    add_executable(gui_status_text ${CMAKE_CURRENT_LIST_DIR}/status_text.c ${PROJECT_SOURCE_DIR}/tools/gui/proc.c)
    target_include_directories(gui_status_text PRIVATE ${PROJECT_SOURCE_DIR}/tools/gui)
    add_test(NAME gui_builder_status_text COMMAND gui_status_text)
    add_executable(gui_front_conf ${CMAKE_CURRENT_LIST_DIR}/front_conf.c
        ${PROJECT_SOURCE_DIR}/tools/gui/build.c
        ${PROJECT_SOURCE_DIR}/tools/gui/cmk.c
        ${PROJECT_SOURCE_DIR}/tools/gui/tarxz.c
        ${PROJECT_SOURCE_DIR}/tools/gui/gscreen.c
        ${PROJECT_SOURCE_DIR}/tools/gui/mach.c
        ${PROJECT_SOURCE_DIR}/tools/gui/rx.c
        ${PROJECT_SOURCE_DIR}/tools/gui/sexp.c
        ${PROJECT_SOURCE_DIR}/tools/gui/mopts.c
        ${PROJECT_SOURCE_DIR}/tools/gui/proc.c
        ${PROJECT_SOURCE_DIR}/tools/gui/sync.c
        ${PROJECT_SOURCE_DIR}/tools/state/state.c)
    target_include_directories(gui_front_conf PRIVATE ${PROJECT_SOURCE_DIR}/tools/gui)
    target_compile_definitions(gui_front_conf PRIVATE GUI_SRC="${PROJECT_SOURCE_DIR}" GUI_VERSION="test")
    set_target_properties(gui_front_conf PROPERTIES C_STANDARD 99 C_EXTENSIONS OFF)
    if(XSPE_ON_WINDOWS)
        target_sources(gui_front_conf PRIVATE ${PROJECT_SOURCE_DIR}/tools/gui/win/winport.c)
        target_include_directories(gui_front_conf PRIVATE ${PROJECT_SOURCE_DIR}/tools/gui/win)
        target_link_libraries(gui_front_conf PRIVATE ws2_32)
    else()
        target_link_libraries(gui_front_conf PRIVATE m)
    endif()
    add_test(NAME gui_front_conf COMMAND gui_front_conf)
    add_test(NAME gui_builder_winstack
        COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} -P ${CMAKE_CURRENT_LIST_DIR}/winstack.cmake)
    add_test(NAME gui_builder_hostinfo
        COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder>
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-builder-hostinfo
            -P ${CMAKE_CURRENT_LIST_DIR}/hostinfo.cmake)
    if(CMAKE_HOST_UNIX)
        foreach(s cmakeenv cmakeprop cmakepath regex relpath truth)
            add_test(NAME gui_builder_${s}
                COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder>
                    -DSCRIPT=${PROJECT_SOURCE_DIR}/tools/gui/tests/${s}.cmake -P ${CMAKE_CURRENT_LIST_DIR}/builder.cmake)
        endforeach()
        add_test(NAME gui_builder_configures
            COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder> -DMACHINE=subleq -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-builder-kit -P ${CMAKE_CURRENT_LIST_DIR}/builder.cmake)
        add_test(NAME gui_builder_sdl3
            COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder> -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-builder-sdl3 -P ${PROJECT_SOURCE_DIR}/tests/core/sdl3.cmake)
        # and what it answers for try_compile and file(STRINGS) is what CMake answers, the host's network by its headers too
        add_test(NAME gui_builder_trycompile
            COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder> -DTREE=${CMAKE_CURRENT_LIST_DIR}/trycompile
                -DCC=${CMAKE_C_COMPILER} -DGENERATOR=${CMAKE_GENERATOR} -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-builder-trycompile
                -P ${CMAKE_CURRENT_LIST_DIR}/builder.cmake)
        add_test(NAME gui_builder_commands
            COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder> -DCOMMANDS=ON -DSRC=${PROJECT_SOURCE_DIR}
                -P ${CMAKE_CURRENT_LIST_DIR}/builder.cmake)
        add_test(NAME gui_builder_nextcc
            COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder> -DNEXT_CC=${CMAKE_C_COMPILER} -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-builder-nextcc -P ${CMAKE_CURRENT_LIST_DIR}/builder.cmake)
        add_test(NAME gui_builder_xcc_first
            COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder> -DXCC_FIRST=${CMAKE_C_COMPILER}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-builder-xcc-first -P ${CMAKE_CURRENT_LIST_DIR}/builder.cmake)
        add_test(NAME gui_builder_errors
            COMMAND sh ${PROJECT_SOURCE_DIR}/tools/gui/tests/errors.sh $<TARGET_FILE:gui_test_builder>)
        add_test(NAME gui_builder_xcc_rebuild
            COMMAND sh ${PROJECT_SOURCE_DIR}/tools/gui/tests/xcc_rebuild.sh $<TARGET_FILE:gui_test_builder>)
        # it fetches, checks and unpacks a published plan set as CMake does, and says the same (cmake/planset.cmake)
        add_test(NAME gui_builder_planset
            COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder> -DSRC=${PROJECT_SOURCE_DIR}
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-builder-planset -P ${PROJECT_SOURCE_DIR}/tests/isel/plansetauto.cmake)
        add_test(NAME gui_builder_tarxz
            COMMAND ${CMAKE_COMMAND} -DBUILDER=$<TARGET_FILE:gui_test_builder>
                -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-builder-tarxz -P ${CMAKE_CURRENT_LIST_DIR}/tarxz.cmake)
    endif()
endif()
# the menu with the C menu's tree of machines for its tests, which stays as it is when xspe gets another machine
xspe_gui_machines(${CMAKE_CURRENT_BINARY_DIR}/gui-machines-test.lisp ${PROJECT_SOURCE_DIR}/tools/gui/tests/tree)
xspe_gui_options(${CMAKE_CURRENT_BINARY_DIR}/gui-options-test.lisp ${PROJECT_SOURCE_DIR}/tools/gui/tests/tree)
string(REPLACE "/gui-machines.lisp" "/gui-machines-test.lisp" gui_test_tree "${XSPE_GUI}")
string(REPLACE "/gui-options.lisp" "/gui-options-test.lisp" gui_test_tree "${gui_test_tree}")
# the options' generator on the description that the C menu's reader is tested with (tools/gui/tests/mopts.sh), by its text
set(gui_t1 ${PROJECT_SOURCE_DIR}/tools/gui/tests/mopts/src/sys/t1/main.lisp)
file(CONFIGURE OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/gui-options-t1.lisp.txt @ONLY CONTENT "mode hle hle
mode hle services
mode mle mle
mode mle services
mode lle lle
mode lle devices
machine t1
file @gui_t1@
")
xspe_gui_optiongen(${CMAKE_CURRENT_BINARY_DIR}/gui-options-t1.lisp ${gui_t1})
add_custom_target(gui_test_options ALL
    DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/gui-options-test.lisp ${CMAKE_CURRENT_BINARY_DIR}/gui-options-t1.lisp)
add_test(NAME gui_options_same
    COMMAND ${CMAKE_COMMAND} -DGOT=${CMAKE_CURRENT_BINARY_DIR}/gui-options-t1.lisp
        -DWANT=${PROJECT_SOURCE_DIR}/tools/gui/tests/mopts.txt -P ${CMAKE_CURRENT_LIST_DIR}/options.cmake)
# GOT names an output to affected-tests.py, which builds nothing for it: the target is named
set_tests_properties(gui_options_same PROPERTIES LABELS build:gui_test_options)
set(gui_choice_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/choice.lisp)
xspe_eval_test(gui_choice ${gui_choice_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_choice ${gui_choice_in})
# macOS has no /dev/full and no name longer than 1023 bytes: these programs get both from macfiles.c
set(gui_files_run)
if(APPLE AND NOT CMAKE_CROSSCOMPILING)
    add_library(gui_macfiles SHARED ${CMAKE_CURRENT_LIST_DIR}/macfiles.c)
    set(gui_files_run RUN /usr/bin/env DYLD_INSERT_LIBRARIES=$<TARGET_FILE:gui_macfiles>)
endif()
# the lists by the C menu's own text cases (panels.cmake), and on every system
set(gui_panels_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/cases.lisp ${CMAKE_CURRENT_LIST_DIR}/panels.lisp)
xspe_eval_test(gui_panels ${gui_panels_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_panels ${gui_panels_in} ${gui_files_run})
add_test(NAME gui_panels_same
    COMMAND ${CMAKE_COMMAND} -DGOT=${PROJECT_SOURCE_DIR}/tests/golden/gui_panels.out
        -DWANT=${PROJECT_SOURCE_DIR}/tools/gui/tests/xmb.txt
        "-DSKIP=^..(off|item|row|info) (Update xspe sources|Download xspe sources|Sources branch|Look =|Colours =|Background =|Accessibility and layout|Library layout =|Colour vision =|Motion =|Text scale =|Online artwork =|Fetch artwork)" -P ${CMAKE_CURRENT_LIST_DIR}/panels.cmake)
# emulators made from the menu by a builder that is a shell script. Lowered alone: the reference has no children
if(NOT WIN32)
    xspe_lower_run(lower_gui_making gui_making ${XSPE_CORE} ${XSPE_LIB} ${PROJECT_SOURCE_DIR}/src/run/package.lisp
        ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/making.lisp NO_ECL)
    # the sources' update and the branches, by a builder that is a shell script. Apart, for its first case is a menu that finds
    # no sources in its folder and above, and a build folder may be inside them
    xspe_lower_run(lower_gui_sources gui_sources ${XSPE_CORE} ${XSPE_LIB} ${PROJECT_SOURCE_DIR}/src/run/package.lisp
        ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/cases.lisp
        ${CMAKE_CURRENT_LIST_DIR}/sources.lisp NO_ECL APART)
    # the C menu's cases in which an emulator runs, beside the menu
    xspe_lower_run(lower_gui_runs gui_runs ${XSPE_CORE} ${XSPE_LIB} ${PROJECT_SOURCE_DIR}/src/run/package.lisp
        ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/cases.lisp
        ${CMAKE_CURRENT_LIST_DIR}/runs.lisp NO_ECL ${gui_files_run})
endif()
# they use the folder WORK, whose name is in the C menu's texts
foreach(t lower_gui_panels lower_gui_panels_be lower_gui_panels_ecl gui_panels_ecl lower_gui_runs lower_gui_runs_be lower_gui_sources
        lower_gui_sources_be)
    if(TEST ${t})
        set_tests_properties(${t} PROPERTIES RESOURCE_LOCK gui_work_folder)
    endif()
endforeach()
# a home of the test's own: the menu that starts with no words has its settings there (runs.lisp)
foreach(t lower_gui_runs lower_gui_runs_be)
    if(TEST ${t})
        set_tests_properties(${t} PROPERTIES ENVIRONMENT "HOME=${CMAKE_CURRENT_BINARY_DIR}/gui-home;XDG_CONFIG_HOME=")
    endif()
endforeach()
add_test(NAME gui_runs_same
    COMMAND ${CMAKE_COMMAND} -DGOT=${PROJECT_SOURCE_DIR}/tests/golden/lower_gui_runs.out
        -DWANT=${PROJECT_SOURCE_DIR}/tools/gui/tests/xmb.txt -P ${CMAKE_CURRENT_LIST_DIR}/panels.cmake)
set(gui_frames_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/frames.lisp)
xspe_eval_test(gui_frames ${gui_frames_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_frames ${gui_frames_in})
set(gui_kit_touch_in ${XSPE_CORE} ${XSPE_LIB} ${CMAKE_CURRENT_LIST_DIR}/kit_touch.lisp)
xspe_eval_test(gui_kit_touch ${gui_kit_touch_in} ${PROJECT_SOURCE_DIR}/tests/window/run.lisp)
xspe_lower_test(gui_kit_touch ${gui_kit_touch_in})
set(gui_touch_launch_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/touch_launch.lisp)
xspe_eval_test(gui_touch_launch ${gui_touch_launch_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_touch_launch ${gui_touch_launch_in})
set(gui_touch_policy_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/touch_policy.lisp)
xspe_eval_test(gui_touch_policy ${gui_touch_policy_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_touch_policy ${gui_touch_policy_in})
set(gui_mouse_ux_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/mouse_ux.lisp)
xspe_eval_test(gui_mouse_ux ${gui_mouse_ux_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_mouse_ux ${gui_mouse_ux_in})
set(gui_xmb_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/xmb.lisp)
xspe_eval_test(gui_xmb ${gui_xmb_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_xmb ${gui_xmb_in})
set(gui_conf_fault_in ${XSPE_CORE} ${XSPE_LIB} ${PROJECT_SOURCE_DIR}/src/hostisa/body.lisp ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/conf_fault.lisp)
xspe_eval_test(gui_conf_fault ${gui_conf_fault_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
set(gui_pace_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/pace.lisp)
xspe_eval_test(gui_pace ${gui_pace_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_pace ${gui_pace_in})
set(gui_heartbeat_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/heartbeat.lisp)
xspe_eval_test(gui_heartbeat ${gui_heartbeat_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_heartbeat ${gui_heartbeat_in})
set(gui_messages_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/messages.lisp)
xspe_eval_test(gui_messages ${gui_messages_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_messages ${gui_messages_in})
set(gui_stepper_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/stepper.lisp)
xspe_eval_test(gui_stepper ${gui_stepper_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_stepper ${gui_stepper_in})
set(gui_a11y_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/a11y.lisp)
xspe_eval_test(gui_a11y ${gui_a11y_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_a11y ${gui_a11y_in})
set(gui_art_in ${XSPE_CORE} ${XSPE_LIB} ${XSPE_GUI} ${CMAKE_CURRENT_LIST_DIR}/art.lisp)
xspe_eval_test(gui_art ${gui_art_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_art ${gui_art_in})
set(gui_cue_tracks_in ${XSPE_CORE} ${XSPE_LIB} ${XSPE_GUI} ${CMAKE_CURRENT_LIST_DIR}/cue_tracks.lisp)
xspe_eval_test(gui_cue_tracks ${gui_cue_tracks_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_cue_tracks ${gui_cue_tracks_in})
set(gui_pad_reach_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/pad_reach.lisp)
xspe_eval_test(gui_pad_reach ${gui_pad_reach_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_pad_reach ${gui_pad_reach_in})
if(NOT CMAKE_CROSSCOMPILING)
    add_executable(gui_c_messages_bin ${CMAKE_CURRENT_LIST_DIR}/c_messages.c
        ${PROJECT_SOURCE_DIR}/tools/gui/ftlay.c
        ${PROJECT_SOURCE_DIR}/tools/gui/bfont.c
        ${PROJECT_SOURCE_DIR}/tools/gui/draw.c
        ${PROJECT_SOURCE_DIR}/tools/gui/metro.c)
    target_include_directories(gui_c_messages_bin PRIVATE ${PROJECT_SOURCE_DIR}/tools/gui)
    set_target_properties(gui_c_messages_bin PROPERTIES C_STANDARD 99 C_EXTENSIONS OFF)
    add_test(NAME gui_c_messages COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:gui_c_messages_bin> -DMODE= -DINPUT=
        -DEXPECTED=${XSPE_GOLDEN_DIR}/gui_c_messages.out -DGOT=gui_c_messages ${xspe_golden_args} -P ${xspe_tests}/golden.cmake)
    set_tests_properties(gui_c_messages PROPERTIES LABELS golden)
endif()
set(gui_ap_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/android_polish.lisp)
xspe_eval_test(gui_android_polish ${gui_ap_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_android_polish ${gui_ap_in})
set(gui_gfx_dl_in ${XSPE_CORE} ${XSPE_LIB} ${gui_test_tree} ${CMAKE_CURRENT_LIST_DIR}/gfx_dl.lisp)
xspe_eval_test(gui_gfx_dl ${gui_gfx_dl_in} ${CMAKE_CURRENT_LIST_DIR}/run.lisp)
xspe_lower_test(gui_gfx_dl ${gui_gfx_dl_in})
set(gui_gfx_rsx_in ${XSPE_CORE} ${XSPE_LIB} ${PROJECT_SOURCE_DIR}/tools/gui/src/guifmt.lisp
    ${XSPE_RSX} ${XSPE_RSX_HOST} ${XSPE_ISEL_CORE} ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/rsxgrv.lisp ${PROJECT_SOURCE_DIR}/src/isel/rsxfp.lisp
    ${PROJECT_SOURCE_DIR}/src/isel/grvrsx.lisp ${PROJECT_BINARY_DIR}/tests/grvrsxpl.lisp
    ${XSPE_PRESENT_RSX} ${gui_test_tree}
    ${PROJECT_SOURCE_DIR}/tools/gui/src/guigfx.lisp ${CMAKE_CURRENT_LIST_DIR}/gfx_rsx.lisp)
list(REMOVE_DUPLICATES gui_gfx_rsx_in)
xspe_eval_test(gui_gfx_rsx ${gui_gfx_rsx_in})
set_tests_properties(gui_gfx_rsx PROPERTIES LABELS "golden;build:grvrsx_plans")
if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
    add_executable(gui_mscr_bin ${CMAKE_CURRENT_LIST_DIR}/mscr_test.c
        ${PROJECT_SOURCE_DIR}/tools/gui/src/mscr.c ${PROJECT_SOURCE_DIR}/tools/gui/gscreen.c)
    target_compile_definitions(gui_mscr_bin PRIVATE CTIL_PREFIX=mtest GUI_MSCR_MOCK=1)
    target_include_directories(gui_mscr_bin PRIVATE ${PROJECT_SOURCE_DIR}/tools/gui
        ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/common ${PROJECT_SOURCE_DIR}/tools/ctil/resolute/window)
    add_test(NAME gui_mscr COMMAND gui_mscr_bin)
endif()
if(CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT CMAKE_CROSSCOMPILING AND NOT CMAKE_C_COMPILER_ID STREQUAL "XCC")
    include(${PROJECT_SOURCE_DIR}/tools/gui/src/release.cmake)
    xspe_xmb_release_add(linux_x11)
    xspe_xmb_release_add(linux_wayland)
    add_test(NAME gui_linux_release
        COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} -DBIN=${CMAKE_BINARY_DIR}
            -DCC=${CMAKE_C_COMPILER} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-linux-release
            -P ${CMAKE_CURRENT_LIST_DIR}/linux_release.cmake)
    set_tests_properties(gui_linux_release PROPERTIES RUN_SERIAL TRUE)
    # the same by the tree's xcc, as the package is made (tools/dist/dist.sh, #6851)
    if(TARGET xcc AND TARGET cbcaot_exe)
        add_test(NAME gui_linux_release_xcc
            COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} -DBIN=${CMAKE_BINARY_DIR} -DCC=${CMAKE_C_COMPILER}
                -DMENU_CC=$<TARGET_FILE:xcc> "-DMENU_FLAGS=--syslib;-static" -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-linux-release-xcc
                -P ${CMAKE_CURRENT_LIST_DIR}/linux_release.cmake)
        set_tests_properties(gui_linux_release_xcc PROPERTIES RUN_SERIAL TRUE LABELS build:cbcaot)
    endif()
endif()
if((CMAKE_SYSTEM_NAME STREQUAL "Linux" OR CMAKE_SYSTEM_NAME STREQUAL "Darwin")
   AND NOT CMAKE_CROSSCOMPILING AND NOT CMAKE_C_COMPILER_ID STREQUAL "XCC")
    include(${PROJECT_SOURCE_DIR}/tools/gui/src/release.cmake)
    xspe_xmb_release_add(macos)
    set(_gui_macos_darwin 0)
    if(CMAKE_SYSTEM_NAME STREQUAL "Darwin")
        set(_gui_macos_darwin 1)
    endif()
    add_test(NAME gui_macos_release
        COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} -DBIN=${CMAKE_BINARY_DIR}
            -DCC=${CMAKE_C_COMPILER} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-macos-release
            -DDARWIN=${_gui_macos_darwin}
            -P ${CMAKE_CURRENT_LIST_DIR}/macos_release.cmake)
    set_tests_properties(gui_macos_release PROPERTIES RUN_SERIAL TRUE)
    xspe_xmb_release_add(android)
    set(_gui_android_linux 0)
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
        set(_gui_android_linux 1)
    endif()
    add_test(NAME gui_android_release
        COMMAND ${CMAKE_COMMAND} -DSRC=${PROJECT_SOURCE_DIR} -DBIN=${CMAKE_BINARY_DIR}
            -DCC=${CMAKE_C_COMPILER} -DOUT=${CMAKE_CURRENT_BINARY_DIR}/gui-android-release
            -DLINUX=${_gui_android_linux}
            -P ${CMAKE_CURRENT_LIST_DIR}/android_release.cmake)
    set_tests_properties(gui_android_release PROPERTIES RUN_SERIAL TRUE)
endif()
