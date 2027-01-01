# SPDX-License-Identifier: GPL-3.0-or-later
# The APE's ADSP: a Cortex-A9 (src/isa/a32, the model a9sys) on the APE's bus
# (sys/nx/soc/ape.lisp), stepped beside the BPMP and the CCPLEX (sys/nx/bpmp,
# which loads after this area and routes the a32 bus by *APE-MASTER*). A
# device area: in the lle mode only.
list(APPEND XSPE_LISP
    ${XSPE_CORE_CPULOOP}
    ${CMAKE_CURRENT_LIST_DIR}/package.lisp
    ${XSPE_A32_SHORT}
    ${CMAKE_CURRENT_LIST_DIR}/adsp.lisp)
