# SPDX-License-Identifier: GPL-3.0-or-later
# C compiler targets for 64-bit and 32-bit PowerPC.
xspe_cabi_target(ppc64-elf
    ABI ppc64-elf
    DEFISA util.lisp
    AOT_MODEL cell
    AOT_TARGET cbcaot_ppc64
    HOST_MACRO __powerpc64__
    PREDEF __powerpc__ 1 __powerpc64__ 1 __PPC__ 1 __PPC64__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(ppc32-eabi
    ABI ppc32-eabi
    DEFISA util.lisp
    HOST_NAME ppc32
    AOT_MODEL gekko
    PREDEF __powerpc__ 1 __PPC__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(ppc64le-elfv2
    ABI ppc64-elfv2
    ENDIAN little
    PREDEF __powerpc__ 1 __powerpc64__ 1 __PPC__ 1 __PPC64__ 1 __LITTLE_ENDIAN__ 1 _CALL_ELF 2)

# its translator is a second one: the ABI is a switch of the host's (src/core/abi.lisp, :host :ppc-elfv2)
xspe_cabi_target(ppc64-elfv2
    ABI ppc64-elfv2
    DEFISA util.lisp
    AOT_MODEL cell
    AOT_TARGET cbcaot_ppc64v2
    AOT_SWITCH ppc-elfv2
    PREDEF __powerpc__ 1 __powerpc64__ 1 __PPC__ 1 __PPC64__ 1 __BIG_ENDIAN__ 1 _CALL_ELF 2)

xspe_cabi_target(ppc32-sysv
    ABI ppc32-sysv
    DEFISA util.lisp
    PREDEF __powerpc__ 1 __PPC__ 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(ppc32-darwin
    ABI ppc32-darwin
    DEFISA util.lisp
    ELF OFF
    PREDEF __ppc__ 1 __POWERPC__ 1 __BIG_ENDIAN__ 1 __APPLE__ 1 __MACH__ 1)

xspe_cabi_target(ppc64-darwin
    ABI ppc64-darwin
    DEFISA util.lisp
    ELF OFF
    PREDEF __ppc64__ 1 __POWERPC__ 1 __LP64__ 1 __BIG_ENDIAN__ 1 __APPLE__ 1 __MACH__ 1)

xspe_cabi_target(ppc32-aix
    ABI ppc32-aix
    DEFISA util.lisp
    ELF OFF
    PREDEF __powerpc__ 1 __PPC__ 1 _AIX 1 __BIG_ENDIAN__ 1)

xspe_cabi_target(ppc64-aix
    ABI ppc64-aix
    DEFISA util.lisp
    ELF OFF
    PREDEF __powerpc__ 1 __powerpc64__ 1 __PPC__ 1 __PPC64__ 1 _AIX 1 __64BIT__ 1 __BIG_ENDIAN__ 1)
