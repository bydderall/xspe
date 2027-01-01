;;;; net8w32.lisp - .NET 8 CLR CIL model of a 32-bit process.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.cil)

(defcilmodel net8w32
  :doc ".NET 8 CLR Common Intermediate Language, 32-bit native int (x86, WoW64)"
  :features (:ovf :unaligned :tail :switches :net8)
  :ptr-bytes 4
  :ecma-edition 6)
