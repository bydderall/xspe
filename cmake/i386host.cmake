# SPDX-License-Identifier: GPL-3.0-or-later
# i386host.cmake: the C of a build whose CPU host is IA-32 (XSPE_HOST=i386, src/isa/x86/ia32), included by
# cmake/kit.cmake. The binary is 32-bit (-m32), for the host's -march (XSPE_I386_HOST_MARCH when set,
# i486 on DOS when IA-32 is also a guest so a q35/xbox guest model does not set the DOS host's -march,
# else XSPE_I386_MARCH from XSPE_I386_MODELS in src/isa/x86/files.cmake), and its guest memory is one
# of the layouts of the unix resolute (tools/ctil/resolute/unix/unix.h):
#
#   XSPE_HOST_MEM=window   (the default) XSPE_HOST_MEM_WINDOW bytes, 1 GiB by default, reserved where
#                          the system puts them; an offset past them stops the program. It needs nothing
#                          of the host's own layout, so it works on every system and for every machine
#                          whose offsets (after the host map, XSPE_HOST_MAP) stay under the window.
#   XSPE_HOST_MEM=lines    (the default of a machine that declares its address space, XSPE_MACHINE_SPACE) each line
#                          that it declares, where the plan of src/core/addrspace.lisp puts it: a constant added to
#                          the offset, found so that no line meets the host's own. <build>/gen/hostmap.h has the
#                          base and the lines, and the image is linked where the plan leaves room for it.
#   XSPE_HOST_MEM=regions  the 256 MiB regions of XSPE_HOST_MEM_REGIONS (a mask, bit r for offsets
#                          r << 28 ..) mapped at their own address, each with MAP_FIXED; refused at start
#                          when the host has something there. All 4 GiB of offsets but the host's own:
#                          for a machine whose layout (and an XOR host map) keeps away from them.
#                          On win32 XSPE_HOST_MEM_PLACE may put regions at other host regions instead.
# (XSPE_HOST_MEM and its sizes are declared in cmake/switch.cmake, which gives the build model :mem-size)
set(XSPE_I386_HOST_MARCH "" CACHE STRING
    "C compiler -march for an IA-32 CPU host (empty: i486 on DOS when i386 is also a guest, else XSPE_I386_MARCH from XSPE_I386_MODELS)")
if(XSPE_I386_HOST_MARCH)
    set(XSPE_I386_HOST_MARCH_IS ${XSPE_I386_HOST_MARCH})
elseif(XSPE_PLATFORM STREQUAL "dos" AND "x86" IN_LIST XSPE_GUESTS AND (XSPE_I386_BUS OR XSPE_I386_SYSTEM))
    set(XSPE_I386_HOST_MARCH_IS i486)
else()
    set(XSPE_I386_HOST_MARCH_IS ${XSPE_I386_MARCH})
endif()
if(NOT XSPE_PLATFORM STREQUAL "android")
    include(${CMAKE_CURRENT_LIST_DIR}/i386stack.cmake)
    set(XSPE_HOST_C_FLAGS -m32 -march=${XSPE_I386_HOST_MARCH_IS} ${XSPE_I386_STACK_FLAGS})
    set(XSPE_HOST_LINK_FLAGS -m32)
endif()
if(XSPE_HOST_MEM STREQUAL "window")
    list(APPEND XSPE_HOST_C_FLAGS -DCTIL_MEM_WINDOW=${XSPE_HOST_MEM_WINDOW}u)
elseif(XSPE_HOST_MEM STREQUAL "lines")
    # an image at an address of its own, not one that the system picks
    list(APPEND XSPE_HOST_C_FLAGS -DCTIL_MEM_LINED -fno-pie)
    list(APPEND XSPE_HOST_LINK_FLAGS -no-pie @${XSPE_GEN_DIR}/hostmap.rsp)
elseif(XSPE_HOST_MEM STREQUAL "regions")
    list(APPEND XSPE_HOST_C_FLAGS -DCTIL_MEM_REGIONS=${XSPE_HOST_MEM_REGIONS})
    # the places of the regions not at their own address (XSPE_HOST_MEM_PLACE, cmake/switch.cmake)
    if(xspe_mem_place_c)
        list(APPEND XSPE_HOST_C_FLAGS -DCTIL_MEM_PLACED)   # CTIL_MEM_PLACE in <build>/gen/memplace.h
    endif()
endif()
# no 32-bit Vulkan loader, SDL 3 or FFmpeg here: the binary runs with --no-gpu (src/hostisa/gpu/none.lisp); its media
# host is none (cmake/switch.cmake)
set(XSPE_WITH_VULKAN OFF CACHE BOOL "the binary has the Vulkan presenter (OFF: src/hostisa/gpu/none.lisp, --no-gpu only)" FORCE)
set(XSPE_WITH_SDL3 OFF CACHE BOOL "" FORCE)

# xspe_host_map(<target>): the header (and the linker's options) of the plan, made before TARGET's C is compiled
function(xspe_host_map target)
    if(NOT XSPE_HOST_MEM STREQUAL "lines")
        return()
    endif()
    set(in ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_CORE_ADDRSPACE} ${XSPE_MACHINE_SPACE}
        ${PROJECT_SOURCE_DIR}/src/hostisa/hostmap.lisp)
    add_custom_command(OUTPUT ${XSPE_GEN_DIR}/hostmap.h ${XSPE_GEN_DIR}/hostmap.rsp
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DCTIL_OPTS=@${xspe_ctil_rsp} "-DINPUT=${in}" -DOUT=${XSPE_GEN_DIR}/hostmap.h
            -DLINK=${XSPE_GEN_DIR}/hostmap.rsp -P ${PROJECT_SOURCE_DIR}/cmake/hostmap.cmake
        DEPENDS ctil ${xspe_ctil_rsp} ${in} ${PROJECT_SOURCE_DIR}/cmake/hostmap.cmake
        COMMENT "the way from the ${XSPE_MACHINE_PATH} machine's addresses to this host's" VERBATIM)
    target_sources(${target} PRIVATE ${XSPE_GEN_DIR}/hostmap.h)
    set_property(TARGET ${target} APPEND PROPERTY LINK_DEPENDS ${XSPE_GEN_DIR}/hostmap.rsp)
endfunction()
