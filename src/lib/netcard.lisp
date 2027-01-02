;;;; netcard.lisp - network card declaration (DEFINE-NET-CARD): the four edges and TX queue depth.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every emulated Ethernet card in src/dev/net/ shares the same four edges
;;;; (sent frame, received frame, MAC address, link state) and a hardware TX
;;;; queue depth. Declaring them once with DEFINE-NET-CARD derives the card's
;;;; default notinline <NAME>-TX-HOOK and records its metadata so DEFNET-PORT
;;;; (src/lib/vnet.lisp) can bind any card to a VNet without per-card glue.
;;;;
;;;;   (define-net-card rtl8139
;;;;     :tx (aref (rtl8139-tx-buf c) i)   ; byte I of the frame that card C sends
;;;;     :rx (rtl8139-receive 4096)        ; receive fn (1 = taken or dropped by card, 0 = no buffer now)
;;;;     :mac rtl8139-set-mac              ; (fn card b0 b1 b2 b3 b4 b5)
;;;;     :link nil                         ; optional (fn card up), nil if link is fixed up
;;;;     :tx-queue 16)                     ; power-of-two hardware TX FIFO / ring batch depth
;;;;
;;;; Optional :TYPE names the card's struct type when it differs from NAME
;;;; (for example, virtnet uses dev.bus.virtio:vio). A machine without
;;;; DEFNET-PORT keeps the no-op default hook and pays nothing.

(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *net-cards* nil
    "Alist of (NAME . plist) recorded by DEFINE-NET-CARD.")

  (defun net-card-pow2-p (n)
    "T when N is a positive power-of-two integer."
    (and (integerp n) (> n 0) (= (logand n (1- n)) 0)))

  (defun net-card-info (name)
    "Return the plist declared by DEFINE-NET-CARD for NAME, or signal an error."
    (let ((hit (or (assoc name *net-cards*)
                   (assoc (symbol-name name) *net-cards* :key #'symbol-name :test #'string=))))
      (unless hit
        (error "no network card ~S (DEFINE-NET-CARD); known: ~{~A~^, ~}"
               name (mapcar #'car *net-cards*)))
      (cdr hit)))

  (defun net-card-list ()
    "Names of all network cards declared by DEFINE-NET-CARD."
    (mapcar #'car *net-cards*))

  (defun net-card-register (name plist)
    "Record or update network card NAME in *NET-CARDS*."
    (let ((hit (assoc name *net-cards*)))
      (if hit
          (setf (cdr hit) plist)
          (push (cons name plist) *net-cards*)))
    name))

(defmacro define-net-card (name &rest args &key type tx rx mac (link nil) tx-queue)
  "Declare Ethernet card NAME's four edges (:TX, :RX, :MAC, :LINK) and hardware :TX-QUEUE depth.
   Emits the default notinline <NAME>-TX-HOOK and records NAME for DEFNET-PORT."
  (when (oddp (length args))
    (error "DEFINE-NET-CARD ~S: odd keyword list ~S" name args))
  (loop for (k) on args by #'cddr
        unless (member k '(:type :tx :rx :mac :link :tx-queue))
          do (error "DEFINE-NET-CARD ~S: unknown keyword ~S" name k))
  (unless (symbolp name)
    (error "DEFINE-NET-CARD: card name ~S must be a symbol" name))
  (unless tx
    (error "DEFINE-NET-CARD ~S: :tx byte expression is required" name))
  (unless (and (consp rx) (= (length rx) 2) (symbolp (first rx))
               (integerp (second rx)) (>= (second rx) 2048))
    (error "DEFINE-NET-CARD ~S: :rx must be (FN BUF-SIZE) with BUF-SIZE >= 2048, got ~S" name rx))
  (unless (and mac (symbolp mac))
    (error "DEFINE-NET-CARD ~S: :mac must be a function symbol, got ~S" name mac))
  (unless (or (null link) (symbolp link))
    (error "DEFINE-NET-CARD ~S: :link must be NIL or a function symbol, got ~S" name link))
  (unless (net-card-pow2-p tx-queue)
    (error "DEFINE-NET-CARD ~S: :tx-queue must be a positive power of two, got ~S" name tx-queue))
  (let* ((pkg (symbol-package name))
         (sname (symbol-name name))
         (stype (or type name))
         (tx-hook (intern (format nil "~A-TX-HOOK" sname) pkg))
         (tx-frames (intern (format nil "~A-TX-FRAMES" sname) pkg))
         (rx-frames (intern (format nil "~A-RX-FRAMES" sname) pkg))
         (c-sym (intern "C" pkg))
         (i-sym (intern "I" pkg))
         (spec (list :name name
                     :type stype
                     :package (package-name pkg)
                     :tx tx
                     :c-sym c-sym
                     :i-sym i-sym
                     :tx-hook tx-hook
                     :rx-fn (first rx)
                     :rx-size (second rx)
                     :mac mac
                     :link link
                     :tx-queue tx-queue
                     :tx-frames tx-frames
                     :rx-frames rx-frames)))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (net-card-register ',name ',spec))
       (declaim (notinline ,tx-hook))
       (defun ,tx-hook (,c-sym len)
         (declare (type ,stype ,c-sym) (type u32 len) (ignore ,c-sym len))
         nil))))
