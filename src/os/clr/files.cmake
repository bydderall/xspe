# SPDX-License-Identifier: GPL-3.0-or-later
# The managed runtime and the base class library (README.md, package OS.CLR), an area that a machine with the guest
# cil names in its XSPE_MACHINE_HLE_AREAS, before the area that defines its hooks. In load order: every type
# (lib/types.lisp) stands before the first body, and lib/library.lisp, which makes the image, comes last.
set(xspe_clr_libc ${CMAKE_CURRENT_LIST_DIR}/../../lib/libc)
list(APPEND XSPE_LISP
    ${xspe_clr_libc}/package.lisp
    ${xspe_clr_libc}/form.lisp
    ${xspe_clr_libc}/mathform.lisp
    ${xspe_clr_libc}/mathkit.lisp
    ${xspe_clr_libc}/math.lisp)
foreach(f package word decl lib/types image hooks heap types object text runtime mathbind num lib/object lib/seq
          lib/text lib/coll lib/dict lib/math lib/time lib/console lib/thread lib/reflect lib/interop lib/vector lib/library)
    list(APPEND XSPE_LISP ${CMAKE_CURRENT_LIST_DIR}/${f}.lisp)
endforeach()
list(REMOVE_DUPLICATES XSPE_LISP)
