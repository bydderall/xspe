# SPDX-License-Identifier: GPL-3.0-or-later
# What a rule of the project was given of a target, into given.txt of the folder BUILD, whose own path is left out of it
cmake_minimum_required(VERSION 3.28)
string(REPLACE "${BUILD}" "BUILD" incs "${INCS}")
file(WRITE ${BUILD}/given.txt "${DEFS}\n${incs}\n")
file(WRITE ${BUILD}/given.c "extern int given;\n")
