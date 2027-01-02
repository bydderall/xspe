;;;; statever.lisp - the second that an Android run began at is in its states, and a state from before that is
;;;; refused by name: the guest's time is that second plus the time elapsed, which the state has too, so a
;;;; state without it would set the guest's clock to the hour of the loading plus all the time elapsed.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.android.main)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S want ~S" label got want)))

(defun saved-p (name) (and (member name core::*ctil-state*) (not (member name core::*ctil-state-except*)) t))
(check "the version is in the state" (saved-p '*state-version*) t)
(check "the second the run began at is in the state" (saved-p 'lib:*hle-unix-boot-sec*) t)
(check "a given epoch is the run's own" (and (member 'lib:*hle-unix-epoch* core::*ctil-state-except*) t) t)
(machine-before-save)
(check "a state saved now is accepted" (machine-state-check 0) 0)
(machine-before-load)                   ; a file without a version leaves it at 0
(check "a state without the run's first second is refused" (machine-state-check 0) -4)
(check "a host load error stays" (machine-state-check -1) -1)
