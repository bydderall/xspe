# SPDX-License-Identifier: GPL-3.0-or-later
# lv2elf: standalone streaming PPC64 big-endian ELF64 static linker for PS3 LV2
# (tools/lv2/lv2elf.lisp), derived from the single layout source tools/lv2/lv2layout.lisp
# and src/rec/elfout.lisp. Lowered to C99 by ctil; builds on Unix, Win32, and LV2 hosts.
if(NOT XSPE_PLATFORM MATCHES "^(unix|win32|lv2)$")
    return()
endif()
set(lv2elf_gen ${CMAKE_CURRENT_BINARY_DIR})
set(lv2elf_lisp
    ${XSPE_CORE}
    ${PROJECT_SOURCE_DIR}/src/lib/package.lisp
    ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp
    ${PROJECT_SOURCE_DIR}/src/run/package.lisp
    ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp
    ${PROJECT_SOURCE_DIR}/src/rec/elfout.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/lv2layout.lisp
    ${CMAKE_CURRENT_SOURCE_DIR}/lv2elf.lisp)
set(lv2elf_c ${lv2elf_gen}/lv2elf.c)
set(lv2elf_rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute)
add_custom_command(OUTPUT ${lv2elf_c}
    COMMAND $<TARGET_FILE:ctil> ${xspe_ctil_lisp_args} --emit ${lv2elf_c} ${xspe_ctil_cache_args} --prefix lv2elf ${lv2elf_lisp}
    DEPENDS ctil ${lv2elf_lisp} ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
    COMMENT "ctil: tools/lv2/lv2elf (Lisp) to C"
    VERBATIM)
if(WIN32 OR XSPE_PLATFORM STREQUAL "win32")
    add_executable(lv2elf ${lv2elf_c} ${lv2elf_rt}/win32/win32.c ${lv2elf_rt}/unix/media.c)
    target_include_directories(lv2elf PRIVATE ${lv2elf_gen} ${lv2elf_rt}/common ${lv2elf_rt}/win32 ${lv2elf_rt}/unix)
    target_link_libraries(lv2elf PRIVATE ws2_32 winmm)
else()
    add_executable(lv2elf ${lv2elf_c} ${lv2elf_rt}/unix/unix.c ${lv2elf_rt}/unix/media.c ${lv2elf_rt}/unix/oss.c)
    target_include_directories(lv2elf PRIVATE ${lv2elf_gen} ${lv2elf_rt}/common ${lv2elf_rt}/unix)
    find_package(Threads REQUIRED)
    target_link_libraries(lv2elf PRIVATE m Threads::Threads)
endif()
set_target_properties(lv2elf PROPERTIES C_STANDARD 99 C_STANDARD_REQUIRED ON C_EXTENSIONS OFF)
target_compile_options(lv2elf PRIVATE ${XSPE_HOST_C_FLAGS})
set_source_files_properties(${lv2elf_c} PROPERTIES COMPILE_OPTIONS
    "-Wno-unused-variable;-Wno-unused-label;-Wno-unused-parameter;-Wno-unused-function;-Wno-unused-but-set-variable")
# 8 MiB guest staging window: holds path/rsp + 4 MiB streaming I/O + 256 KiB rela/sym + 2 MiB strtab
target_compile_definitions(lv2elf PRIVATE CTIL_PREFIX=lv2elf "CTIL_ENV_PREFIX=\"LV2ELF_\""
    CTIL_MEM_WINDOW=0x800000u CTIL_WINDOW_NO_VULKAN CTIL_AUDIO_NONE CTIL_INPUT_NONE)
