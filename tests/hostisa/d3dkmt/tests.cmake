# SPDX-License-Identifier: GPL-3.0-or-later
set(d3dkmt_t ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(d3dkmt_kmd ${XSPE_CORE} ${XSPE_HOSTISA_D3DKMT_NV} ${d3dkmt_t}/kmd.lisp)
add_test(NAME d3dkmt_kmd_layout
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/d3dkmt_kmd_layout.rsp ${XSPE_CC_ARG}
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_D3DKMT_NV};${d3dkmt_t}/kmdlayout.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/d3dkmt_kmd_layout -P ${d3dkmt_t}/kmdlayout.cmake)
add_test(NAME d3dkmt_nv_probe
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/d3dkmt_nv_probe.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_D3DKMT_NV};${d3dkmt_t}/probe.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/d3dkmt_nv_probe -P ${d3dkmt_t}/probe.cmake)
set_tests_properties(d3dkmt_nv_probe PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
# the host semaphore alone, on any card from Turing on (CA6F has no other): no compute class is needed
add_test(NAME d3dkmt_nv_sem
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/d3dkmt_nv_probe.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_D3DKMT_NV};${d3dkmt_t}/sem.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/d3dkmt_nv_sem -P ${d3dkmt_t}/probe.cmake)
set_tests_properties(d3dkmt_nv_sem PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
# one EXIT-only grid on a Blackwell card: QMD 05_00, the launch and its release (other chips: SKIP)
add_test(NAME d3dkmt_nv_grid5
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/d3dkmt_nv_probe.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_D3DKMT_NV};${d3dkmt_t}/grid5.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/d3dkmt_nv_grid5 -P ${d3dkmt_t}/probe.cmake)
set_tests_properties(d3dkmt_nv_grid5 PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
# the words of a QMD 05_00 and of SEM_EXECUTE, without a card
xspe_eval_test(d3dkmt_nv_qmd5 ${XSPE_CORE} ${XSPE_HOSTISA_D3DKMT_NV} ${d3dkmt_t}/qmd5.lisp)
xspe_eval_test(isel_hostisa_d3dkmt ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isel/package.lisp ${XSPE_ISEL_GRV} ${XSPE_ISEL_HOSTISA}
    ${PROJECT_SOURCE_DIR}/src/hostisa/gpu/d3dkmt_nv.lisp ${d3dkmt_t}/hostisa.lisp)
xspe_eval_test(d3dkmt_nv_present ${XSPE_CORE} ${XSPE_HOSTISA_D3DKMT_NV}
    ${XSPE_PRESENT_D3DKMT_NV} ${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp
    ${d3dkmt_t}/present.lisp)
# the calls that a raw presenter stands on (src/core/gfx/gpucard.lisp), the same steps on both systems
xspe_eval_test(d3dkmt_nv_card ${XSPE_CORE} ${XSPE_HOSTISA_D3DKMT_NV} ${PROJECT_SOURCE_DIR}/src/core/gfx/gpucard.lisp
    ${PROJECT_SOURCE_DIR}/src/hostisa/d3dkmt/card.lisp ${PROJECT_SOURCE_DIR}/tests/hostisa/gpu/card.lisp ${d3dkmt_t}/card.lisp)
# a machine's draws are the CPU's: present_sw_draw's pictures, pixel for pixel
xspe_eval_test(d3dkmt_nv_present_draw ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/src/isa/rsx/package.lisp
    ${PROJECT_SOURCE_DIR}/src/isa/rsx/format.lisp ${XSPE_HOSTISA_D3DKMT_NV} ${XSPE_PRESENT_D3DKMT_NV}
    ${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp ${PROJECT_SOURCE_DIR}/tests/present/swdraw.lisp
    ${d3dkmt_t}/present_draw.lisp)
# every word that the presenter hands to the card, the same operations on both systems
xspe_eval_test(d3dkmt_nv_present_words ${XSPE_CORE} ${XSPE_HOSTISA_D3DKMT_NV}
    ${XSPE_PRESENT_D3DKMT_NV} ${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp
    ${PROJECT_SOURCE_DIR}/tests/hostisa/gpu/nvwords.lisp ${d3dkmt_t}/present_words.lisp)
xspe_eval_test(d3dkmt_nv_present_grv ${XSPE_CORE} ${XSPE_NVSASS_SM89} ${XSPE_ISEL_CORE} ${XSPE_ISEL_SM89} ${XSPE_ISEL_GRV}
    ${PROJECT_SOURCE_DIR}/src/isel/grvnv.lisp ${grvnv_plans} ${XSPE_HOSTISA_D3DKMT_NV}
    ${XSPE_PRESENT_D3DKMT_NV} ${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp
    ${d3dkmt_t}/present_grv.lisp)
add_test(NAME d3dkmt_nv_present_hw
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/d3dkmt_nv_probe.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
        -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
        "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_D3DKMT_NV};${XSPE_PRESENT_D3DKMT_NV};${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp;${d3dkmt_t}/present_hw.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/d3dkmt_nv_present_hw -P ${d3dkmt_t}/present_hw.cmake)
set_tests_properties(d3dkmt_nv_present_hw PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
# Each live test loads one model and runs only on a matching adapter.
foreach(sm 86 89 120)
    if(sm EQUAL 89)
        set(name d3dkmt_nv_grv_hw)
    else()
        set(name d3dkmt_nv_grv_sm${sm}_hw)
    endif()
    add_test(NAME ${name}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/d3dkmt_nv_probe.rsp
            -DCTIL_GEN_OPTS=@${xspe_ctil_optdir}/sm89_grv.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
            "-DGEN_INPUT=${XSPE_CORE};${XSPE_NVSASS_SM${sm}};${XSPE_ISEL_CORE};${XSPE_ISEL_SM89};${XSPE_ISEL_GRV};${PROJECT_SOURCE_DIR}/src/isel/grvnv.lisp;${grvnv_plans};${d3dkmt_t}/grv_hw_gen.lisp;${d3dkmt_t}/grv_addr_gen.lisp"
            "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_D3DKMT_NV};${d3dkmt_t}/grv_addr.lisp" -DRUNNER=${d3dkmt_t}/grv_hw.lisp
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/${name} -P ${d3dkmt_t}/grv_hw.cmake)
    set_tests_properties(${name} PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
endforeach()
# the presenter's own dispatch of them (nvgrv), on each model
foreach(sm 86 89 120)
    if(sm EQUAL 89)
        set(name d3dkmt_nv_present_grv_hw)
    else()
        set(name d3dkmt_nv_present_grv_sm${sm}_hw)
    endif()
    add_test(NAME ${name}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/d3dkmt_nv_probe.rsp
            -DCTIL_GEN_OPTS=@${xspe_ctil_optdir}/sm89_grv.rsp ${XSPE_CC_ARG} -DPREFIX=${XSPE_PREFIX}
            -DRT=${PROJECT_SOURCE_DIR}/tools/ctil/resolute
            "-DGEN_INPUT=${XSPE_CORE};${XSPE_NVSASS_SM${sm}};${XSPE_ISEL_CORE};${XSPE_ISEL_SM89};${XSPE_ISEL_GRV};${PROJECT_SOURCE_DIR}/src/isel/grvnv.lisp;${grvnv_plans};${d3dkmt_t}/present_grv_hw_gen.lisp"
            "-DINPUT=${XSPE_CORE};${XSPE_HOSTISA_D3DKMT_NV};${XSPE_PRESENT_D3DKMT_NV};${PROJECT_SOURCE_DIR}/src/core/gfx/noraster.lisp"
            -DRUNNER=${d3dkmt_t}/present_grv_hw.lisp
            -DOUT=${CMAKE_CURRENT_BINARY_DIR}/${name} -P ${d3dkmt_t}/present_grv_hw.cmake)
    set_tests_properties(${name} PROPERTIES SKIP_REGULAR_EXPRESSION "SKIP: " RUN_SERIAL TRUE)
endforeach()
