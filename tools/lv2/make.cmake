# SPDX-License-Identifier: GPL-3.0-or-later
# make.cmake: make.c, which goes through the steps of something that is made on the console, as an ELF for LV2, to be signed
# as every program of the package is.
# cmake -DCTIL=<ctil> [-DCTIL_OPTS=@<file>] -DCC=<clang> -DLLD=<ld.lld> -DSRC=<source> -DOUT=<make.elf> -P make.cmake
cmake_minimum_required(VERSION 3.28)
include(${SRC}/tools/lv2/lv2prog.cmake)
get_filename_component(dir ${OUT} DIRECTORY)
file(MAKE_DIRECTORY ${dir})
xspe_lv2_program(${OUT} ${CTIL} "${CTIL_OPTS}" ${CC} ${LLD} ${SRC} -fno-builtin -- ${SRC}/tools/lv2/make.c)
