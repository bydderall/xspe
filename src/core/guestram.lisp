;;;; guestram.lisp - where in guest memory a machine has memory at all, read from its own descriptions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host that gives a program little RAM (the PS3's GameOS, docs/ps3-host.md) makes guest memory a window of addresses, and
;;;; puts RAM behind those alone that the machine uses. Nobody lists them. They are
;;;;
;;;;   - the :ram and :rom lines of the machine's bus maps (DEFBUSMAP, busmap.lisp), each at its place and as long as the line,
;;;;     its :mirror or its :limit says, whichever is the least that the build knows;
;;;;   - what the machine keeps there and no such line says: (OWN-MEMORY (BASE SIZE [RAM]) ...), src/lib/util.lisp. RAM is how
;;;;     much of it gets memory where that is short (a cartridge has 252 MiB of addresses, and 64 are filled). It goes before
;;;;     a line that begins in it;
;;;;   - the start of the loader's staging area, as much as the machine's files fill: (OWN-STAGING BYTES), there too;
;;;;   - the :pages of its unit (DEFUNIT, unit.lisp) in a build that runs it on another processor (:units in :host-ram, below).
;;;;
;;;; GUEST-RAM gives them in whole MiB, neighbours joined. A line whose place or length only the run knows, and that no
;;;; OWN-MEMORY has, is refused by name. HOST-CODE-ROOM is what they leave for the recompiler's code of the memory that the
;;;; host has for a program, :host-ram in the build's model (cmake/lv2mem.cmake). (BUILD-CODE-ROOM), the file coderoom.lisp
;;;; between the machine's files and the recompiler's (src/files.cmake), puts it into the model; what is read up to there is also
;;;; what the kit's C gets, as a header (src/hostisa/lv2parts.lisp). (KEPT-GUEST-RAM), in the platform's layer behind the
;;;; recompiler (src/hostisa/platform/lv2body.lisp), refuses a build whose files said more after that.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(guest-area guest-ram host-code-room build-code-room kept-guest-ram))

  (defparameter *guest-areas* nil "((NAME BASE BYTES RAM) ...): what the machine keeps in guest memory, by its own word")
  (defparameter *guest-ram-said* nil "what GUEST-RAM was when the recompiler and the kit's C were given their numbers")

  (defun guest-area (name base bytes &optional (ram bytes))
    (unless (<= 0 ram bytes) (error "~A has ~D bytes at ~8,'0Xh, and RAM behind ~D of them" name bytes base ram))
    (pushnew (list name base bytes ram) *guest-areas* :test #'equal)
    name)

  (defun guest-ram ()
    "where this build's machine needs memory: ((AT BYTES) ...) in whole MiB, from the lowest on, neighbours joined"
    (let* ((build (find-model 'build)) (size (getf build :mem-size #x100000000)) (mib #x100000) (spans nil) (out nil))
      (flet ((span (name at bytes)
               (when (> (+ at bytes) size)
                 (error "~A, ~D bytes at ~8,'0Xh, reaches past this build's ~D bytes of guest memory (XSPE_HOST_MEM_WINDOW)" name bytes at size))
               (when (> bytes 0) (push (cons (floor at mib) (ceiling (+ at bytes) mib)) spans)))
             (area-of (at) (find-if (lambda (a) (and (<= (second a) at) (< at (+ (second a) (third a))))) *guest-areas*)))
        (unless (assoc "staging" *guest-areas* :test #'equal)
          (error "the machine ~A does not say how much of the loader's staging area its files fill: (OWN-STAGING BYTES), src/lib/util.lisp"
                 (getf build :machine)))
        (loop for (name base nil ram) in *guest-areas* do (span name base ram))
        (when (getf (getf build :host-ram) :units)
          (loop for (name . unit) in (symbol-value '*units*)
                for (from to) = (getf unit :pages)
                when from do (span (format nil "the unit ~A's :pages" name) from (- to from))))
        (when (fboundp 'bus-memory)
          (loop for (map line at bytes) in (funcall 'bus-memory)
                unless (and at (area-of at))
                  do (unless (and at bytes)
                       (error "the bus map ~S: ~S is memory, and only the run knows its ~:[place~;length~]: (OWN-MEMORY (BASE SIZE)), src/lib/util.lisp, says it"
                              map line at))
                     (span (format nil "~S of the bus map ~S" line map) at bytes))))
      (dolist (s (sort spans #'< :key #'car))
        (if (and out (<= (car s) (cdar out)))
            (setf (cdar out) (max (cdar out) (cdr s)))
            (push (cons (car s) (cdr s)) out)))
      (loop for (from . to) in (reverse out) collect (list (* from mib) (* (- to from) mib)))))

  (defun guest-ram-mib () "what GUEST-RAM takes, in MiB" (/ (reduce #'+ (mapcar #'second (guest-ram))) #x100000))

  (defun host-code-room ()
    "the bytes of the recompiler's code region on a host that says how much memory a program has, else nil. :host-ram
     (:mib N :kit K :free F :least L :most M :units U): of N MiB, what the machine's memory, the kit's own K and F to stay free
     leave, M at most; with less than L the build is refused. A kit that interprets has no M and no region. U: the machine's
     unit runs on another processor"
    (destructuring-bind (&key mib kit free least most units) (getf (find-model 'build nil) :host-ram)
      (declare (ignore units))
      (when most
        (let* ((parts (guest-ram)) (guest (guest-ram-mib)) (left (- mib guest kit free)))
          (when (< left least)
            (error "~D MiB are left for the recompiler's code, and it needs ~D: ~D that the host has (XSPE_LV2_RAM_MIB) less the machine's ~D (~{~{~8,'0Xh+~D~}~^ ~}), the kit's ~D and ~D to stay free"
                   left least mib guest (mapcar (lambda (p) (list (first p) (/ (second p) #x100000))) parts) kit free))
          (* #x100000 (min most left))))))

  (defun host-room-left ()
    "the bytes that the code region leaves of the memory that HOST-CODE-ROOM shares out, or nil as it"
    (let ((code (host-code-room)))
      (when code
        (destructuring-bind (&key mib kit free &allow-other-keys) (getf (find-model 'build nil) :host-ram)
          (- (* #x100000 (- mib (guest-ram-mib) kit free)) code))))))

(defmacro build-code-room ()
  "HOST-CODE-ROOM is the build model's :code-size, which the recompiler takes (+CODE-SIZE+, src/rec/hosts.lisp), and what it
   leaves is :room-left, for the blocks kept from run to run (+REC-KEPT-PARTS+, src/rec/kept.lisp)"
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *guest-ram-said* (guest-ram))
     (when (host-code-room)
       (register-model 'build (list* :code-size (host-code-room) :room-left (host-room-left) (find-model 'build))))))

(defmacro kept-guest-ram ()
  "refuses a build in which the machine said more of its memory after BUILD-CODE-ROOM: no RAM would be there, and the
   recompiler has its place"
  (when *guest-ram-said*
    (let ((more (set-difference (guest-ram) *guest-ram-said* :test #'equal)))
      (when more
        (error "~{~{~8,'0Xh+~D~}~^ ~}: the machine says this memory after src/core/coderoom.lisp, which has given the recompiler and the kit's C theirs: OWN-MEMORY and bus maps come before it"
               (mapcar (lambda (p) (list (first p) (/ (second p) #x100000))) more))))))
