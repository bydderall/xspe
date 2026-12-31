;;;; a32procrechost.lisp - nx_a32proc_rec_host: a32proc.lisp's two-thread 32-bit program under A32's recompiler on
;;;; several host threads (#6352).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :rec)

(define-entry main "main" ()
  (setq *rec-enabled* 1
        os.horizon.kernel::*a32proc-host-threads* 1)
  (os.horizon.kernel::a32proc-tests)
  (host-write-string "host mode: ")
  (host-write-udec (if (sched:sched-host-mode-p) 1 0))
  (host-newline)
  (host-write-string "failures: ")
  (host-write-udec os.horizon.kernel::*fail*)
  (host-newline)
  (host-write-string "native instructions ran: ")
  (host-write-udec (if (> (rec-ran-native) 0) 1 0))
  (host-newline)
  (if (= os.horizon.kernel::*fail* 0) 0 1))
