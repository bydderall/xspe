# SPDX-License-Identifier: GPL-3.0-or-later
# lv2mem.cmake: the PS3's main memory as a build for its GameOS shares it out (XSPE_PLATFORM=lv2), included by
# cmake/switch.cmake before it writes the build's model.
#   xspe_lv2_ram_lisp  :host-ram of the model: what a program has, what the kit takes of it, what stays free, and the least
#                      and the most of the recompiler's code region, in MiB, in a kit that recompiles; and whether the
#                      machine's unit runs on an SPU (the switch rec-spu), whose way there is guest memory too
# What the machine's own memory takes is read from its descriptions, the region is what is left, and what that leaves is for the
# blocks kept from run to run (src/core/guestram.lisp).
# The region lies in the program's own code segment, the only memory there that may run (tools/ctil/resolute/lv2/codelv2.c), and
# LV2 gives a program that segment, all of it, before its first instruction: its size is the build's to say, not the run's.

# a console with HEN has 209 (docs/ps3-host.md); 200 leaves room for one that has less
set(XSPE_LV2_RAM_MIB 200 CACHE STRING "LV2: the MiB of main memory to reckon with, of those that GameOS leaves a program")
if(NOT XSPE_LV2_RAM_MIB MATCHES "^[1-9][0-9]*$")
    message(FATAL_ERROR "XSPE_LV2_RAM_MIB=${XSPE_LV2_RAM_MIB}: a number of MiB")
endif()
# the kit itself takes about 12 (its code and data, the recompiler's tables; 11.4 for the N64's, measured), or ~36 with
# the RSX presenter (grv, rsxraster and the fallback swraster pools); 32 more stay free, for its threads' stacks,
# the buffers of the picture and the sound, and what GameOS takes of its own accord
set(xspe_lv2_kit_mib 12)
if(XSPE_GPU STREQUAL "rsx")
    set(xspe_lv2_kit_mib 36)
endif()
# and 3 in a kit that recompiles, for the blocks it keeps from run to run (src/rec/kept.lisp): their index, two parts of 512 KiB,
# a part on its way from the disk and one on its way there. What the code region then leaves has the other parts
if(NOT XSPE_MACHINE_INTERP)
    math(EXPR xspe_lv2_kit_mib "${xspe_lv2_kit_mib} + 3")
endif()
# 48 MiB of code at most: .codecache lives in static R E PT_LOAD Segment 00, which LV2 allocates and zeroes up-front in kernel
# mode (and PS3HEN flips to RWX) before main(). 48 MiB preserves N64 and Wii unchanged while cutting
# 16 MiB off PS2 (64 -> 48 MiB), leaving more headroom during back-to-back title transitions while VSH/webMAN finish
# reclaiming memory from the prior process.
set(xspe_lv2_ram_lisp ":mib ${XSPE_LV2_RAM_MIB} :kit ${xspe_lv2_kit_mib} :free 32")
if(NOT XSPE_MACHINE_INTERP)
    string(APPEND xspe_lv2_ram_lisp " :least 4 :most 48")
endif()
if(XSPE_REC_SPU)
    string(APPEND xspe_lv2_ram_lisp " :units t")
endif()
