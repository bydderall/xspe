# SPDX-License-Identifier: GPL-3.0-or-later
# Compile the test runner with the same GPU discovery as ctil, including its PCI table on Windows.
function(xspe_gpu_runner dir name)
    set(program ${dir}/${name})
    set(link_libs ${VKLIB} -lm)
    set(flags)
    if(WIN32)
        string(APPEND program ".exe")
        get_filename_component(src ${CTILC}/../../.. ABSOLUTE)
        include(${src}/cmake/nvrmsm.cmake)
        xspe_nvrm_qmd3_devices(${src} ${dir}/nvpci.h C)
        list(APPEND flags -DCTIL_NV_PCI_TABLE=1)
    else()
        list(APPEND link_libs -ldl -lpthread)
    endif()
    xspe_cc_build(${program}
        FLAGS -std=gnu99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-parameter
              -Wno-unused-variable -Wno-unused-label -Wno-unused-function -Wno-unused-but-set-variable
              -DCTIL_HAVE_VULKAN_H=1 "-DCTIL_GPU_BACKENDS=\"${GPU_BACKENDS}\"" "-DCTIL_GPU_DEVICES=\"${GPU_DEVICES}\""
              ${flags} -I${dir} -I${VKINC} -I${CTILC} -I${CTILC}/../../btil/src -I${RT} -I${PLATRES} -I${VKRES}
        SOURCES ${RUNNER} ${CTILC}/gpudisp.c
        LINK ${link_libs})
    set(exe ${program} PARENT_SCOPE)
endfunction()
