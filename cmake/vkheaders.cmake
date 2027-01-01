# SPDX-License-Identifier: GPL-3.0-or-later
# vkheaders.cmake: <vulkan/vulkan.h> and <vk_video/...> for a build whose C compiler is xcc, which takes no header of the
# system: derived from the registry (src/isa/vk/gen) by src/isa/vk/cheader.lisp into <build>/gen/vkheaders. Included
# before the first search of a Vulkan header (cmake/vklimits.cmake); a folder that the user names is kept.
#
#   XSPE_VK_HEADERS_OWN   ON: XSPE_VULKAN_INCLUDE is that folder. The configure step does not read it, for ctil writes it
#                         in the build: what it declares is read of the registry (xspe_vk_header_has)
#   XSPE_XCC_IMPORTS      ON: an xcc kit's link can name a shared library of the system, the Vulkan loader: the program
#                         of x86-64 Linux, whose runtime is then a library beside it (xcc --own-libc,
#                         tools/cbcaot/elfso.lisp), and the shared kit of AArch64 (XSPE_XCC_SHARED_KIT)
include_guard(GLOBAL)
set(XSPE_VK_HEADERS_DIR ${PROJECT_BINARY_DIR}/gen/vkheaders)
set(XSPE_VK_HEADERS_OWN OFF)
set(XSPE_XCC_IMPORTS OFF)
if(CMAKE_C_COMPILER_ID STREQUAL "XCC" AND NOT XSPE_PLATFORM STREQUAL "android")    # Android: cmake/android.cmake's
    if(NOT XSPE_VULKAN_INCLUDE OR XSPE_VULKAN_INCLUDE STREQUAL XSPE_VK_HEADERS_DIR)
        set(XSPE_VK_HEADERS_OWN ON)
        foreach(v XSPE_VULKAN_INCLUDE XSPE_VKVIDEO_INCLUDE XSPE_VKVIDEO_VK_INCLUDE)
            set(${v} ${XSPE_VK_HEADERS_DIR} CACHE PATH "the Vulkan headers that the build derives" FORCE)
        endforeach()
    endif()
endif()
if(CMAKE_C_COMPILER_ID STREQUAL "XCC")
    if(XSPE_XCC_SHARED_KIT OR (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT XSPE_PLATFORM STREQUAL "android"
            AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|amd64|AMD64)$"))
        set(XSPE_XCC_IMPORTS ON)
    endif()
endif()

# xspe_vk_header_has(OUT EXTENSION): do the derived headers declare it, and xspe_vk_header_version(OUT): their
# VK_HEADER_VERSION
function(xspe_vk_header_has out ext)
    file(STRINGS ${PROJECT_SOURCE_DIR}/src/isa/vk/gen/providers.lisp got LIMIT_COUNT 1 REGEX "^[(]vk-provider \"${ext}\" ")
    if(got)
        set(${out} 1 PARENT_SCOPE)
    else()
        set(${out} 0 PARENT_SCOPE)
    endif()
endfunction()
function(xspe_vk_header_version out)
    file(STRINGS ${PROJECT_SOURCE_DIR}/src/isa/vk/gen/types.lisp got REGEX "^#define VK_HEADER_VERSION [0-9]+")
    string(REGEX MATCH "[0-9]+" got "${got}")
    set(${out} "${got}" PARENT_SCOPE)
endfunction()

# the Lisp that writes the headers, in load order
set(XSPE_VK_HEADERS_LISP ${PROJECT_SOURCE_DIR}/src/core/package.lisp)
foreach(f package registry gen/enums gen/types gen/structs gen/cmds gen/providers gen/video cheader)
    list(APPEND XSPE_VK_HEADERS_LISP ${PROJECT_SOURCE_DIR}/src/isa/vk/${f}.lisp)
endforeach()

# xspe_vk_headers(TARGET): TARGET's C waits for the derived headers (nothing when the build takes another folder's)
function(xspe_vk_headers target)
    if(NOT XSPE_VK_HEADERS_OWN)
        return()
    endif()
    if(NOT TARGET xspe_vk_headers)
        file(MAKE_DIRECTORY ${XSPE_VK_HEADERS_DIR}/vulkan ${XSPE_VK_HEADERS_DIR}/vk_video)
        set(_vkh_byproducts
            ${XSPE_VK_HEADERS_DIR}/vulkan/vk_platform.h
            ${XSPE_VK_HEADERS_DIR}/vulkan/vulkan_core.h)
        file(STRINGS ${PROJECT_SOURCE_DIR}/src/isa/vk/gen/video.lisp _vkh_vlines
            REGEX "^[(]vk-provider \"vulkan_video_")
        foreach(_vl IN LISTS _vkh_vlines)
            if(_vl MATCHES "^[(]vk-provider \"(vulkan_video_[^\"]+)\"")
                list(APPEND _vkh_byproducts "${XSPE_VK_HEADERS_DIR}/vk_video/${CMAKE_MATCH_1}.h")
            endif()
        endforeach()
        file(STRINGS ${PROJECT_SOURCE_DIR}/src/isa/vk/gen/providers.lisp _vkh_plines
            REGEX ":platform \"[^\"]+\"")
        foreach(_pl IN LISTS _vkh_plines)
            if(_pl MATCHES ":platform \"([^\"]+)\"")
                if(CMAKE_MATCH_1 STREQUAL "provisional")
                    list(APPEND _vkh_byproducts "${XSPE_VK_HEADERS_DIR}/vulkan/vulkan_beta.h")
                else()
                    list(APPEND _vkh_byproducts "${XSPE_VK_HEADERS_DIR}/vulkan/vulkan_${CMAKE_MATCH_1}.h")
                endif()
            endif()
        endforeach()
        list(REMOVE_DUPLICATES _vkh_byproducts)
        add_custom_command(OUTPUT ${XSPE_VK_HEADERS_DIR}/vulkan/vulkan.h
            BYPRODUCTS ${_vkh_byproducts}
            COMMAND $<TARGET_FILE:ctil> --eval ${XSPE_VK_HEADERS_LISP} --set vk-headers=${XSPE_VK_HEADERS_DIR}
            DEPENDS ctil ${XSPE_VK_HEADERS_LISP} VERBATIM
            COMMENT "isa/vk: the Vulkan headers, from the registry")
        add_custom_target(xspe_vk_headers DEPENDS ${XSPE_VK_HEADERS_DIR}/vulkan/vulkan.h)
    endif()
    add_dependencies(${target} xspe_vk_headers)
endfunction()
