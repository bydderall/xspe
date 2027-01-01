# SPDX-License-Identifier: GPL-3.0-or-later
cmake_minimum_required(VERSION 3.28)
execute_process(COMMAND "${BTIL}" --eval ${SOURCES}
    OUTPUT_VARIABLE probe COMMAND_ERROR_IS_FATAL ANY)
file(CONFIGURE OUTPUT "${OUT}" CONTENT "${probe}" @ONLY NEWLINE_STYLE LF)
