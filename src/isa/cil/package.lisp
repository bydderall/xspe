;;;; package.lisp - package ISA.CIL: .NET Common Intermediate Language (ECMA-335).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :isa.cil
  (:use :cl :core)
  (:export
    #:cil #:make-cil #:cil-state-p
    #:cil-slots #:cil-ap #:cil-lp #:cil-sp #:cil-fp #:cil-depth
    #:cil-pc #:cil-npc #:cil-cb #:cil-mth #:cil-heap #:cil-hend
    #:cil-exc #:cil-xarg #:cil-halt #:cil-steps
    #:+halt-run+ #:+halt-return+ #:+halt-uncaught+ #:+halt-break+
    #:+exc-none+ #:+exc-illegal+ #:+exc-null-ref+ #:+exc-bounds+ #:+exc-div-zero+
    #:+exc-overflow+ #:+exc-unresolved+ #:+exc-refused+ #:+exc-stack+ #:+exc-thrown+ #:+exc-cast+
    #:+exc-array-store+ #:+exc-not-finite+
    #:cil-kinds #:cil-exo #:cil-lmem #:cil-lend #:+k-i8+ #:+k-i4+ #:+k-i+ #:+k-r4+ #:+k-r8+ #:+k-ref+
    #:+k-byref+ #:+k-struct+ #:+k-home+ #:+k-i1+ #:+k-u1+ #:+k-i2+ #:+k-u2+ #:+k-declared+
    #:+frame-link-words+ #:+frame-pc+ #:+frame-ap+ #:+frame-lp+ #:+frame-sp+
    #:+frame-fp+ #:+frame-cb+ #:+frame-mth+ #:+frame-how+ #:+frame-lo+ #:+frame-hi+ #:+frame-lmem+
    #:+how-call+ #:+how-invoke+ #:+how-filter+ #:+how-finally+
    #:+mth-code+ #:+mth-nlocals+ #:+mth-nargs+ #:+mth-max-stack+ #:+mth-ret-kind+ #:+mth-flags+
    #:+mth-owner+ #:+mth-vslot+ #:+mth-eh+ #:+mth-n-eh+ #:+mth-sig+ #:+mth-native+ #:+mth-token+
    #:+mth-module+ #:+mth-inst+ #:+mth-locals-sig+ #:+mth-size+ #:+vslot-none+ #:+ret-void+
    #:+ret-val+ #:+mthf-static+ #:+mthf-virtual+ #:+mthf-pinvoke+ #:+mthf-internal+
    #:+mthf-synchronized+ #:+mthf-no-body+ #:+mthf-init-locals+ #:+mthf-unmanaged+ #:+typ-size+
    #:+typ-flags+ #:+typ-kind+ #:+typ-parent+ #:+typ-vtable+ #:+typ-n-vtable+ #:+typ-ifaces+
    #:+typ-n-ifaces+ #:+typ-elem+ #:+typ-elem-size+ #:+typ-refmap+ #:+typ-statics+ #:+typ-cctor+
    #:+typ-cctor-state+ #:+typ-token+ #:+typ-module+ #:+typ-inst+ #:+typ-name+ #:+typ-namespace+
    #:+typ-fields+ #:+typ-n-fields+ #:+typ-methods+ #:+typ-n-methods+ #:+typ-align+
    #:+typ-record-size+ #:+typf-value+ #:+typf-interface+ #:+typf-abstract+ #:+typf-sealed+
    #:+typf-array+ #:+typf-enum+ #:+typf-delegate+ #:+typf-finalizer+ #:+typf-byref-like+ #:+typf-nullable+ #:+et-end+
    #:+et-void+ #:+et-boolean+ #:+et-char+ #:+et-i1+ #:+et-u1+ #:+et-i2+ #:+et-u2+ #:+et-i4+
    #:+et-u4+ #:+et-i8+ #:+et-u8+ #:+et-r4+ #:+et-r8+ #:+et-string+ #:+et-ptr+ #:+et-byref+
    #:+et-valuetype+ #:+et-class+ #:+et-var+ #:+et-array+ #:+et-genericinst+ #:+et-typedbyref+
    #:+et-i+ #:+et-u+ #:+et-fnptr+ #:+et-object+ #:+et-szarray+ #:+et-mvar+ #:+ehc-flags+
    #:+ehc-try+ #:+ehc-try-len+ #:+ehc-handler+ #:+ehc-handler-len+ #:+ehc-class+ #:+ehc-size+
    #:+eh-catch+ #:+eh-filter+ #:+eh-finally+ #:+eh-fault+ #:+fld-off+ #:+fld-kind+ #:+fld-type+
    #:+fld-flags+ #:+fld-token+ #:+fld-owner+ #:+fld-size+ #:+fldf-static+ #:+fldf-literal+
    #:+fldf-thread+
    #:+obj-type+ #:+obj-len+ #:+obj-header+
    ;; what the loader and the class library define again (hooks.lisp)
    #:cil-resolve-token #:cil-slot-type #:cil-array-type #:cil-native-call #:cil-internal-call
    #:cil-load-string #:cil-alloc-object #:cil-run-cctor #:cil-cast-p #:cil-find-virtual #:cil-throw-kind
    #:cil-unhandled
    #:cil-native-calli #:cil-thread-static #:cil-load-handle #:cil-typedref-type #:cil-synchronize
    ;; what they may call
    #:cil-enter #:cil-invoke #:cil-throw #:cil-ptr-bytes #:cil-type-kind #:cil-type-bytes #:cil-stack-kind
    #:cil-load-value #:cil-store-value #:cil-coerce #:cil-frame-link #:cil-eval-base
    #:cil-vector-code #:cil-vector-run
    #:cil-rec-fetch #:cil-rec-form #:cil-rec-len #:cil-rec-outside-p #:cil-rec-offset #:cil-rec-run
    #:cil-rec-invalidate #:cil-rec-flush
    #:cil-models #:cil-model-isa #:cil-model-prop #:cil-model-has #:with-cil-model
    #:cil-optab #:cil-op #:cil-op-opcode #:cil-op-prefix #:cil-op-mnemonic
    #:cil-op-name #:cil-op-operands #:cil-op-pops #:cil-op-pushes #:cil-op-length
    #:cil-stack-effect #:cil-reset
    #:cil-insn-length #:cil-step #:cil-run
    #:cil-assemble #:cil-seed-method))
