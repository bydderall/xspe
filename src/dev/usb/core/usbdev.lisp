;;;; usbdev.lisp - declarative USB devices (defusb-device) and static dispatch over the machine's list.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A host controller serves a USB device on one of its ports ([USB20] chapter 9). This file holds what every
;;;; device shares: its address, configuration, per-endpoint halt state, and the standard control endpoint
;;;; requests. Each device is declared with DEFUSB-DEVICE:
;;;;
;;;;   (defusb-device NAME
;;;;     :describe FN   ; (fn d type index) -> nil; put bytes with USB-DEV-PUT, none put stalls
;;;;     :asked    FN   ; (fn d lo hi) -> nil; class/vendor IN request, put bytes with USB-DEV-PUT
;;;;     :told     FN   ; (fn d lo hi a n) -> nil; class/vendor OUT request, N bytes at bus address A
;;;;     :in       FN   ; (fn d ep a max) -> bytes written (OR +USB-END+ when packet ends at MAX),
;;;;                    ;                    +USB-NAK+ for none now, +USB-STALL+ for stall
;;;;     :out      FN)  ; (fn d ep a n) -> 1 taken, 0 not now, +USB-STALL+ for stall
;;;;
;;;; The machine lists the devices it uses with (DEFINE-USB-DEVICES NAME ...). One device compiles to a direct
;;;; call with no dispatch overhead; several compile to a dense CASE on USB-DEV-KIND (0 = detached, 1..N = device).

(in-package :dev.usb.core)

(defconstant +usb-nak+ #xFFFFFFFF)
(defconstant +usb-stall+ #xFFFFFFFE)
(defconstant +usb-end+ #x40000000)       ; OR with :IN byte count when the transfer ends at MAX (short TD on chained TRBs)

(defstruct (usb-dev (:conc-name usb-dev-))
  (kind 0 :type (unsigned-byte 32))       ; 0: detached, 1..N: index in machine's DEFINE-USB-DEVICES list
  (port 0 :type (unsigned-byte 32))       ; root-hub port carrying this device
  (addr 0 :type (unsigned-byte 32))
  (new-addr 0 :type (unsigned-byte 32))   ; SET_ADDRESS's, taken when its status stage ends
  (cfg 0 :type (unsigned-byte 32))
  (lo 0 :type (unsigned-byte 32))         ; the SETUP's eight bytes
  (hi 0 :type (unsigned-byte 32))
  (n 0 :type (unsigned-byte 32))          ; the answer's bytes, and how many are sent
  (at 0 :type (unsigned-byte 32))
  (stall 0 :type (unsigned-byte 32))      ; 1: EP0 request stalled
  (halted 0 :type (unsigned-byte 32))     ; bit EP (OUT 0..15) and bit 16+EP (IN 0..15) halted ([USB20] 9.4.1)
  (buf (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (256))))

;;; ---- declarative device table and static dispatch generation --------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; Compile-time tables kept on USB-DEV's property list so dev/usb/core holds no runtime globals.
  (defun usb-device-entry (name)
    (let ((devs (get 'usb-dev :devices)))
      (or (assoc name devs)
          (assoc (symbol-name name) devs :key #'symbol-name :test #'string=)
          (error "DEFUSB-DEVICE: unknown USB device ~S; declared: ~{~A~^, ~}"
                 name (mapcar #'car devs)))))

  (defun usb-device-register (name plist)
    (let* ((devs (get 'usb-dev :devices))
           (hit (assoc name devs)))
      (if hit
          (setf (cdr hit) plist)
          (setf (get 'usb-dev :devices) (cons (cons name plist) devs))))
    name)

  (defun usb-dispatch-body (names key d-sym args default)
    (cond ((null names)
           `(progn ,d-sym ,@args ,default))
          ((null (cdr names))
           (let ((fn (getf (cdr (usb-device-entry (car names))) key)))
             (if fn `(,fn ,d-sym ,@args) `(progn ,d-sym ,@args ,default))))
          (t
           (let ((arms nil))
             (loop for nm in names for id from 1 do
               (let ((fn (getf (cdr (usb-device-entry nm)) key)))
                 (when fn (push `(,id (,fn ,d-sym ,@args)) arms))))
             `(case (usb-dev-kind ,d-sym)
                ,@(nreverse arms)
                (t ,default)))))))

;; Internal dispatch entry points (redefined once by DEFINE-USB-DEVICES for machines that attach USB devices;
;; machines with no USB devices keep these zero-work defaults).
(declaim (notinline usb-dev-call-describe usb-dev-call-asked usb-dev-call-told usb-dev-call-in usb-dev-call-out))
(defun usb-dev-call-describe (d type index)
  (declare (type usb-dev d) (type u32 type index) (ignore d type index))
  nil)
(defun usb-dev-call-asked (d lo hi)
  (declare (type usb-dev d) (type u32 lo hi) (ignore d lo hi))
  nil)
(defun usb-dev-call-told (d lo hi a n)
  (declare (type usb-dev d) (type u32 lo hi n) (type u64 a) (ignore d lo hi a n))
  nil)
(defun usb-dev-call-in (d ep a max)
  (declare (type usb-dev d) (type u32 ep max) (type u64 a) (ignore d ep a max))
  +usb-nak+)
(defun usb-dev-call-out (d ep a n)
  (declare (type usb-dev d) (type u32 ep n) (type u64 a) (ignore d ep a n))
  1)

(defmacro defusb-device (name &rest args &key describe asked told in out)
  "Declare USB device NAME with optional handler functions :DESCRIBE, :ASKED, :TOLD, :IN and :OUT."
  (when (oddp (length args))
    (error "DEFUSB-DEVICE ~S: odd keyword list ~S" name args))
  (loop for (k) on args by #'cddr
        unless (member k '(:describe :asked :told :in :out))
          do (error "DEFUSB-DEVICE ~S: unknown keyword ~S" name k))
  (unless (symbolp name)
    (error "DEFUSB-DEVICE: device name ~S must be a symbol" name))
  (dolist (pair (list (cons :describe describe) (cons :asked asked) (cons :told told)
                      (cons :in in) (cons :out out)))
    (unless (or (null (cdr pair)) (symbolp (cdr pair)))
      (error "DEFUSB-DEVICE ~S: ~S must be NIL or a function symbol, got ~S" name (car pair) (cdr pair))))
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (usb-device-register ',name (list :describe ',describe :asked ',asked :told ',told :in ',in :out ',out))
     ',name))

(defmacro define-usb-devices (&rest names)
  "Bind the machine's USB devices NAMES (IDs 1..N; 0 = detached) and emit static dispatch:
   a direct call for one device, a dense CASE on USB-DEV-KIND for several."
  (let ((seen nil))
    (dolist (nm names)
      (unless (symbolp nm) (error "DEFINE-USB-DEVICES: ~S is not a symbol" nm))
      (usb-device-entry nm)
      (when (member nm seen) (error "DEFINE-USB-DEVICES: duplicate device ~S" nm))
      (push nm seen)))
  (setf (get 'usb-dev :machine-devices) names)
  (let ((d (gensym "D")) (tp (gensym "TYPE")) (ix (gensym "INDEX"))
        (lo (gensym "LO")) (hi (gensym "HI")) (ep (gensym "EP"))
        (a (gensym "A")) (n (gensym "N")))
    `(progn
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setf (get 'usb-dev :machine-devices) ',names))
       (defun usb-dev-call-describe (,d ,tp ,ix)
         (declare (type usb-dev ,d) (type u32 ,tp ,ix) (ignorable ,d ,tp ,ix))
         ,(usb-dispatch-body names :describe d (list tp ix) nil))
       (defun usb-dev-call-asked (,d ,lo ,hi)
         (declare (type usb-dev ,d) (type u32 ,lo ,hi) (ignorable ,d ,lo ,hi))
         ,(usb-dispatch-body names :asked d (list lo hi) nil))
       (defun usb-dev-call-told (,d ,lo ,hi ,a ,n)
         (declare (type usb-dev ,d) (type u32 ,lo ,hi ,n) (type u64 ,a) (ignorable ,d ,lo ,hi ,a ,n))
         ,(usb-dispatch-body names :told d (list lo hi a n) nil))
       (defun usb-dev-call-in (,d ,ep ,a ,n)
         (declare (type usb-dev ,d) (type u32 ,ep ,n) (type u64 ,a) (ignorable ,d ,ep ,a ,n))
         ,(usb-dispatch-body names :in d (list ep a n) '+usb-nak+))
       (defun usb-dev-call-out (,d ,ep ,a ,n)
         (declare (type usb-dev ,d) (type u32 ,ep ,n) (type u64 ,a) (ignorable ,d ,ep ,a ,n))
         ,(usb-dispatch-body names :out d (list ep a n) 1)))))

(defmacro usb-device-id (name)
  "Compile-time 1-based device ID of NAME in DEFINE-USB-DEVICES."
  (let* ((devs (get 'usb-dev :machine-devices))
         (pos (or (position name devs)
                  (position (symbol-name name) devs :key #'symbol-name :test #'string=))))
    (unless pos
      (error "USB-DEVICE-ID: ~S is not in DEFINE-USB-DEVICES ~S" name devs))
    (1+ pos)))

;;; ---- EP0 buffer, reset, per-endpoint halt state and standard requests -----------------------

(defun usb-dev-put (d v)
  "the byte V behind the answer so far"
  (declare (type usb-dev d) (type u32 v))
  (when (< (usb-dev-n d) 256)
    (setf (aref (usb-dev-buf d) (usb-dev-n d)) (logand v #xFF) (usb-dev-n d) (+ (usb-dev-n d) 1)))
  nil)

(defun usb-dev-ep-bit (ep dir-in)
  "bit mask for endpoint EP (0..15) and direction DIR-IN (0 OUT, nonzero IN)"
  (declare (type u32 ep dir-in))
  (ash 1 (logior (logand ep 15) (if (/= dir-in 0) 16 0))))

(defun usb-dev-set-halt (d ep dir-in)
  "mark endpoint EP (0..15, DIR-IN 0 OUT / 1 IN) halted on device D"
  (declare (type usb-dev d) (type u32 ep dir-in))
  (setf (usb-dev-halted d) (logior (usb-dev-halted d) (usb-dev-ep-bit ep dir-in)))
  nil)

(defun usb-dev-clear-halt (d ep dir-in)
  "clear endpoint EP halt on device D"
  (declare (type usb-dev d) (type u32 ep dir-in))
  (setf (usb-dev-halted d) (logand (usb-dev-halted d) (lognot (usb-dev-ep-bit ep dir-in))))
  nil)

(defun usb-dev-halted-p (d ep dir-in)
  "T when endpoint EP (0..15, DIR-IN 0 OUT / 1 IN) is halted on device D"
  (declare (type usb-dev d) (type u32 ep dir-in))
  (/= (logand (usb-dev-halted d) (usb-dev-ep-bit ep dir-in)) 0))

(defun usb-dev-reset (d)
  "a reset on its port: address 0, not configured, no endpoint halted (keeps KIND and PORT)"
  (declare (type usb-dev d))
  (setf (usb-dev-addr d) 0 (usb-dev-new-addr d) 0 (usb-dev-cfg d) 0 (usb-dev-lo d) 0 (usb-dev-hi d) 0
        (usb-dev-n d) 0 (usb-dev-at d) 0 (usb-dev-stall d) 0 (usb-dev-halted d) 0)
  nil)

;;; The standard requests ([USB20] table 9-4) by their bRequest; a class's or a vendor's goes to the device's handlers.

(defcommands usb-standard
  :width 8 :state (usb-dev d) :with ((v u32)) :unknown (nil)
  :doc "the standard requests of the control endpoint; V is wValue")
(definsn usb-standard get-status "00000000" (:doc "GET_STATUS")
  (let ((rec (logand (usb-dev-lo d) #x1F)) (idx (usb-setup-windex (usb-dev-hi d))))
    (declare (type u32 rec idx))
    (usb-dev-put d (if (and (= rec 2) (usb-dev-halted-p d (logand idx 15) (ldb (byte 1 7) idx))) 1 0))
    (usb-dev-put d 0)))
(definsn usb-standard clear-feature "00000001" (:doc "CLEAR_FEATURE: ENDPOINT_HALT ([USB20] 9.4.1)")
  (when (and (= (logand (usb-dev-lo d) #x1F) 2) (= v 0))
    (let ((idx (usb-setup-windex (usb-dev-hi d))))
      (declare (type u32 idx))
      (usb-dev-clear-halt d (logand idx 15) (ldb (byte 1 7) idx)))))
(definsn usb-standard set-feature "00000011" (:doc "SET_FEATURE: ENDPOINT_HALT ([USB20] 9.4.9)")
  (when (and (= (logand (usb-dev-lo d) #x1F) 2) (= v 0))
    (let ((idx (usb-setup-windex (usb-dev-hi d))))
      (declare (type u32 idx))
      (usb-dev-set-halt d (logand idx 15) (ldb (byte 1 7) idx)))))
(definsn usb-standard set-address "00000101" (:doc "SET_ADDRESS") (setf (usb-dev-new-addr d) (logand v 127)))
(definsn usb-standard get-descriptor "00000110" (:doc "GET_DESCRIPTOR: type, then index")
  (usb-dev-call-describe d (ash v -8) (logand v 255)))
(definsn usb-standard get-config "00001000" (:doc "GET_CONFIGURATION") (usb-dev-put d (usb-dev-cfg d)))
(definsn usb-standard set-config "00001001" (:doc "SET_CONFIGURATION") (setf (usb-dev-cfg d) v (usb-dev-halted d) 0))
(definsn usb-standard get-interface "00001010" (:doc "GET_INTERFACE") (usb-dev-put d 0))
(define-commands usb-standard :run usb-standard-request)

(defun usb-dev-setup (d lo hi)
  "a SETUP of the control endpoint: the answer made ready, or what is asked done, but for a request that brings bytes"
  (declare (type usb-dev d) (type u32 lo hi))
  (let ((in (logbitp 7 lo)) (kind (ldb (byte 2 5) lo)) (req (usb-setup-brequest lo)) (v (usb-setup-wvalue lo)) (len (usb-setup-wlength hi)))
    (declare (type u32 kind req v len))
    (setf (usb-dev-lo d) lo (usb-dev-hi d) hi (usb-dev-n d) 0 (usb-dev-at d) 0 (usb-dev-stall d) 0 (usb-dev-new-addr d) (usb-dev-addr d))
    (cond ((= kind 0) (usb-standard-request d v req))
          (in (usb-dev-call-asked d lo hi))
          ((= len 0) (usb-dev-call-told d lo hi 0 0)))
    (when (and in (/= len 0) (= (usb-dev-n d) 0)) (setf (usb-dev-stall d) 1))
    (setf (usb-dev-n d) (min (usb-dev-n d) len)))
  nil)

(defun usb-dev-ep0-left (d) (declare (type usb-dev d)) (- (usb-dev-n d) (usb-dev-at d)))
(defun usb-dev-ep0-take (d)
  (declare (type usb-dev d))
  (let ((v (aref (usb-dev-buf d) (logand (usb-dev-at d) 255))))
    (setf (usb-dev-at d) (+ (usb-dev-at d) 1))
    v))
(defun usb-dev-ep0-done (d)
  "the status stage: a new address counts from here"
  (declare (type usb-dev d))
  (setf (usb-dev-addr d) (usb-dev-new-addr d))
  nil)
