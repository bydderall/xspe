;;;; ppc-gekko.lisp - the lifter of the Gekko's programs (the GameCube's, and the Broadway's of the Wii).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core.dec)

;; MSR[FP]: the floating-point unit usable; HID2[PSE]: paired singles on, as the consoles' operating systems set them
;; *(unverified: from memory)*
(define-dec-lifter gekko :isa isa.ppc:ppu :abi ppc32-eabi
  :assume (((isa.ppc::ppu-msr isa.ppc::cpu) #x2000 #x2000) ((isa.ppc::ppu-hid2 isa.ppc::cpu) #x20000000 #x20000000)))
(define-dec-guest gekko :big-endian t)
