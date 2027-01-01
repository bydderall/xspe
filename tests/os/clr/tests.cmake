# SPDX-License-Identifier: GPL-3.0-or-later
# The managed class library (src/os/clr), evaluated with no system and no image: its methods called by name (kit.lisp).
# clr_text: strings, numbers and encodings; clr_object: casts, delegates, reflection, the collector; clr_coll: the
# collections, spans and vectors; clr_sys: what asks the system, which refuses, then a system of the test's own
block()
    include(${PROJECT_SOURCE_DIR}/src/isa/cil/files.cmake)
    xspe_cil_files(clr_cil "net8")
    set(XSPE_LISP)
    include(${PROJECT_SOURCE_DIR}/src/os/clr/files.cmake)
    foreach(part text object coll sys)
        xspe_eval_test(clr_${part} ${XSPE_CORE} ${XSPE_LIB} ${clr_cil} ${XSPE_LISP} ${CMAKE_CURRENT_LIST_DIR}/kit.lisp
                       ${CMAKE_CURRENT_LIST_DIR}/${part}.lisp)
    endforeach()
endblock()
