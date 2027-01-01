# SPDX-License-Identifier: GPL-3.0-or-later
# xspe_vk_layout_has(<dir with vulkan/vulkan.h> <file>): a header that defines HAS_<type> for each type that vulkan_core.h
# and the video headers it includes declare. C cannot ask whether a type is declared, an extension's macro is there
# before each of its structs is, and a platform's own header (vulkan_win32.h) is not read by the check.
function(xspe_vk_layout_has inc out)
    file(GLOB headers ${inc}/vulkan/vulkan_core.h ${inc}/vk_video/*.h)
    if(NOT headers)
        message(FATAL_ERROR "no vulkan/vulkan_core.h in ${inc}")
    endif()
    set(text "")
    foreach(h ${headers})
        file(STRINGS ${h} lines REGEX "^} [A-Za-z0-9_]+;$|^typedef (struct |union )?[A-Za-z0-9_]+ [A-Za-z0-9_]+;$")
        foreach(l ${lines})
            string(REGEX MATCH "([A-Za-z0-9_]+);?$" l "${l}")
            string(APPEND text "#define HAS_${CMAKE_MATCH_1} 1\n")
        endforeach()
    endforeach()
    file(WRITE ${out} "${text}")
endfunction()
