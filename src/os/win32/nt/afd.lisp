;;;; afd.lisp - \Device\Afd: the sockets of a process, and their I/O that ends later.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A Windows socket is a file object of the device Afd. ws2_32.dll opens the device and does everything else with
;;;; NtDeviceIoControlFile; the codes and their structures are those of Wine's ws2_32.dll ([WINE1118]
;;;; include/wine/afd.h; what each does: server/sock.c, dlls/ntdll/unix/socket.c; facts only). Below it are the
;;;; sockets of src/lib/net.lisp, which never block and know no machine: `--net' says what they reach.
;;;;
;;;; A call that cannot end at once is a request (the tables AQ): its parameters are copied, since the caller's may be
;;;; gone when it ends, and the call gives STATUS_PENDING. AFD-SERVICE tries each request again: after every call of
;;;; this file, at the end of a thread's slice, and while every thread waits (nt/thread.lisp, *IO-LIVE*). A request
;;;; that ends writes its IO_STATUS_BLOCK, signals its event, and puts a packet on the completion port its socket is
;;;; attached to (NtSetInformationFile, FileCompletionInformation), when it has an APC context. A call that is done
;;;; at once does the same, unless FILE_SKIP_COMPLETION_PORT_ON_SUCCESS is set; one that fails at once does not.
;;;;
;;;; Not here, each said once: an APC routine (WSARecv's completion routine), out-of-band data, TransmitFile, the
;;;; window messages of WSAAsyncSelect, ConnectEx with data, and the options NET has not.

(in-package :os.win32)

(defconstant +afd-max+ lib:+net-sockets+)
(defconstant +aq-max+ 64)                       ; the requests that wait
(defconstant +aq-iovs+ 16)                      ; a request's buffers
(defconstant +aq-polls+ 64)                     ; a poll's sockets (FD_SETSIZE)

;; the statuses only sockets give ([WINESRC] include/ntstatus.h)
(defconstant +status-device-not-ready+ #xC00000A3)
(defconstant +status-pipe-disconnected+ #xC00000B0)
(defconstant +status-io-timeout+ #xC00000B5)
(defconstant +status-network-busy+ #xC00000BF)
(defconstant +status-too-many-opened-files+ #xC000011F)
(defconstant +status-cancelled+ #xC0000120)
(defconstant +status-invalid-connection+ #xC0000140)
(defconstant +status-invalid-address-component+ #xC0000207)
(defconstant +status-connection-reset+ #xC000020D)
(defconstant +status-connection-refused+ #xC0000236)
(defconstant +status-connection-active+ #xC000023B)
(defconstant +status-network-unreachable+ #xC000023C)
(defconstant +status-host-unreachable+ #xC000023D)
(defconstant +status-connection-aborted+ #xC0000241)

;; a socket's state
(defconstant +af-new+ 0)
(defconstant +af-unconnected+ 1)
(defconstant +af-listening+ 2)
(defconstant +af-connecting+ 3)
(defconstant +af-connected+ 4)
(defconstant +af-connectionless+ 5)

;; AFD_POLL_*
(defconstant +afd-read+ 1)
(defconstant +afd-write+ 4)
(defconstant +afd-hup+ 8)
(defconstant +afd-closed+ #x20)
(defconstant +afd-connect+ #x40)
(defconstant +afd-accept+ #x80)
(defconstant +afd-connect-err+ #x100)

;; what a request waits for
(defconstant +aq-recv+ 1)
(defconstant +aq-send+ 2)
(defconstant +aq-connect+ 3)
(defconstant +aq-accept+ 4)
(defconstant +aq-accept-into+ 5)
(defconstant +aq-poll+ 6)

(defmacro define-afd-tables (size type &rest names)
  "the tables NAMES of SIZE cells of TYPE, all 0"
  `(progn (declaim (type (simple-array ,type (,(eval size))) ,@names))
          ,@(loop for n in names
                  collect `(defparameter ,n (make-array ,size :element-type ',type :initial-element 0)))))

;; the sockets; a payload of +OBJ-SOCK+ is an index here. PORT and EVENT are slots of nt/sync.lisp plus 1, 0 none
(define-afd-tables +afd-max+ u32 *af-used* *af-id* *af-state* *af-bound* *af-nonblock* *af-type* *af-mask* *af-event*
  *af-pending* *af-reported* *af-port* *af-skip* *af-error*)
(define-afd-tables +afd-max+ u64 *af-key*)
;; where a connect goes: the call's address of NET, kept until it is done
(define-afd-tables +afd-max+ u32 *af-to-family* *af-to-port* *af-to-a4* *af-to-flow* *af-to-scope*)
(define-afd-tables +afd-max+ u64 *af-to-hi* *af-to-lo*)

;; the requests
(define-afd-tables +aq-max+ u32 *aq-kind* *aq-sock* *aq-event* *aq-iov-n* *aq-flags* *aq-to* *aq-arg* *aq-phase*
  *aq-len* *aq-len2*)
(define-afd-tables +aq-max+ u64 *aq-io* *aq-ctx* *aq-apc* *aq-until* *aq-done* *aq-addr* *aq-addr-len* *aq-flags-at* *aq-out*)
(define-afd-tables +aq-max+ u32 *aq-to-family* *aq-to-port* *aq-to-a4* *aq-to-flow* *aq-to-scope*)
(define-afd-tables +aq-max+ u64 *aq-to-hi* *aq-to-lo*)
(define-afd-tables (* +aq-max+ +aq-iovs+) u64 *aq-iov-at*)
(define-afd-tables (* +aq-max+ +aq-iovs+) u32 *aq-iov-len*)
(define-afd-tables (* +aq-max+ +aq-polls+) u64 *aq-poll-h*)
(define-afd-tables (* +aq-max+ +aq-polls+) u32 *aq-poll-s* *aq-poll-f*)

(declaim (type u64 *af-info*) (type u32 *af-said*))
(defparameter *af-info* 0)                      ; the Information of the call that is done
(defparameter *af-said* 0)

(defmacro afd-gap (bit status &rest items)
  "ITEMS said at the first time, a gap of this file; STATUS"
  `(progn (when (not (logbitp ,bit *af-said*))
            (setq *af-said* (logior *af-said* ,(ash 1 bit)))
            (say 0 "win32: afd: " ,@items))
          ,status))

(defun afd-reset ()
  "no socket and no request (a boot)"
  (dotimes (s +afd-max+) (setf (aref *af-used* s) 0))
  (dotimes (q +aq-max+) (setf (aref *aq-kind* q) 0))
  (setq *af-said* 0 *io-live* 0 *io-wake-at* 0)
  nil)

(defmacro af-keep-to (table i)
  "the call's address of NET kept at I of the tables *TABLE-TO-...*"
  (flet ((name (x) (intern (format nil "*~A-TO-~A*" table x) :os.win32)))
    `(setf (aref ,(name "FAMILY") ,i) lib:*net-family* (aref ,(name "PORT") ,i) lib:*net-port*
           (aref ,(name "A4") ,i) lib:*net-a4* (aref ,(name "HI") ,i) lib:*net-a6-hi*
           (aref ,(name "LO") ,i) lib:*net-a6-lo* (aref ,(name "FLOW") ,i) lib:*net-flow*
           (aref ,(name "SCOPE") ,i) lib:*net-scope*)))
(defmacro af-use-to (table i)
  "the address kept at I is the call's address of NET"
  (flet ((name (x) (intern (format nil "*~A-TO-~A*" table x) :os.win32)))
    `(if (= (aref ,(name "FAMILY") ,i) lib:+net-inet+)
         (lib:net-addr-v4 (aref ,(name "A4") ,i) (aref ,(name "PORT") ,i))
         (lib:net-addr-v6 (aref ,(name "HI") ,i) (aref ,(name "LO") ,i) (aref ,(name "PORT") ,i)
                          (aref ,(name "FLOW") ,i) (aref ,(name "SCOPE") ,i)))))

(defun afd-status (e)
  "NET's error number E (Linux's) as the status it is to a Windows program ([WINE1118] server/sock.c,
   sock_get_ntstatus)"
  (declare (type u32 e))
  (case e
    (0 +status-success+)
    (9 +status-invalid-handle+)
    (13 +status-access-denied+)
    (14 +status-access-violation+)
    ((22 89 92) +status-invalid-parameter+)
    (24 +status-too-many-opened-files+)
    ((11 115) +status-device-not-ready+)
    (114 +status-network-busy+)
    (88 +status-object-type-mismatch+)
    (90 +status-buffer-overflow+)
    ((91 93 94 95 96 97) +status-not-supported+)
    (98 +status-sharing-violation+)
    (99 +status-invalid-address-component+)
    (108 +status-pipe-disconnected+)
    (107 +status-invalid-connection+)
    (110 +status-io-timeout+)
    (101 +status-network-unreachable+)
    (113 +status-host-unreachable+)
    (100 +status-network-busy+)
    ((32 104) +status-connection-reset+)
    (103 +status-connection-aborted+)
    (111 +status-connection-refused+)
    (106 +status-connection-active+)
    (12 +status-no-memory+)
    (105 +status-insufficient-resources+)
    (t +status-unsuccessful+)))

(defun afd-error () "the status of NET's refusal" (afd-status lib:*net-error*))

;;; ---- a socket's object ---------------------------------------------------------------------------------------

(defun afd-name-p (oa)
  "1 when the name of OBJECT_ATTRIBUTES OA is the device's, \\Device\\Afd, or one below it"
  (declare (type u64 oa))
  (let ((name (if (= oa 0) 0 (oa-name oa))))
    (declare (type u64 name))
    (if (and (/= name 0) (= (oa-root oa) 0) (>= (ustr-len name) 22)
             (wstr-literal-ieq (ustr-buf name) 22 "\\Device\\Afd")
             (or (= (ustr-len name) 22) (= (mem-read 16 (+ (ustr-buf name) 22) :le) 92)))
        1 0)))

(defun afd-slot-new ()
  "a free socket slot, taken and empty, +AFD-MAX+ when none is left"
  (let ((r +afd-max+))
    (declare (type u32 r))
    (dotimes (s +afd-max+) (when (and (= r +afd-max+) (= (aref *af-used* s) 0)) (setq r s)))
    (when (< r +afd-max+)
      (setf (aref *af-used* r) 1 (aref *af-id* r) lib:+net-fail+ (aref *af-state* r) +af-new+ (aref *af-bound* r) 0
            (aref *af-nonblock* r) 0 (aref *af-type* r) 0 (aref *af-mask* r) 0 (aref *af-event* r) 0
            (aref *af-pending* r) 0 (aref *af-reported* r) 0 (aref *af-port* r) 0 (aref *af-skip* r) 0
            (aref *af-error* r) 0 (aref *af-key* r) 0))
    r))

(defun afd-open (handle-out access io)
  "NtOpenFile of the device: a socket that is not created yet, its handle at HANDLE-OUT -> the status"
  (declare (type u64 handle-out io) (type u32 access))
  (let ((s (afd-slot-new)) (st +status-too-many-opened-files+))
    (declare (type u32 s st))
    (when (< s +afd-max+)
      (let ((h (obj-new +obj-sock+ s access)))
        (declare (type u64 h))
        (if (= h 0)
            (setf (aref *af-used* s) 0)
            (progn (nt-set-ptr handle-out h) (setq st +status-success+)))))
    ;; FILE_OPENED
    (iosb-set io st (if (= st 0) 1 0))
    st))

(defun afd-slot (h)
  "the socket handle H names, +AFD-MAX+ when it names none"
  (declare (type u64 h))
  (if (= (obj-kind h) +obj-sock+) (obj-payload h) +afd-max+))

(defun afd-release (s)
  "no handle names socket S any more: closed, its requests cancelled"
  (declare (type u32 s))
  (dotimes (q +aq-max+)
    (when (and (/= (aref *aq-kind* q) 0) (= (aref *aq-sock* q) s)) (afd-finish q +status-cancelled+ 0)))
  (unless (= (aref *af-id* s) lib:+net-fail+) (lib:net-close (aref *af-id* s)))
  (setf (aref *af-used* s) 0)
  (afd-service)
  nil)

;;; ---- the end of an I/O ---------------------------------------------------------------------------------------

(defun afd-done (s event apc ctx io st info)
  "an I/O of socket S is done: its IO_STATUS_BLOCK, its event (a slot plus 1), its packet"
  (declare (type u32 s event st) (type u64 apc ctx io info))
  (iosb-set io st info)
  (when (/= event 0) (sync-event-set (- event 1)))
  (cond ((/= apc 0) (afd-gap 0 nil "a completion routine is not called (an APC)"))
        ((and (/= ctx 0) (/= (aref *af-port* s) 0))
         (let ((port (- (aref *af-port* s) 1)))
           (declare (type u32 port))
           (when (= (aref *sy-kind* port) +obj-iocp+)
             (when (= (sy-io-put port (aref *af-key* s) ctx st info) 0)
               (say 0 "win32: afd: the completion port's queue is full: a packet is lost"))))))
  (thread-wake +wait-objects+ 0)
  nil)

(defun afd-finish (q st info)
  "request Q, whose call gave STATUS_PENDING, is done with ST and INFO"
  (declare (type u32 q st) (type u64 info))
  (setf (aref *aq-kind* q) 0)
  (afd-done (aref *aq-sock* q) (aref *aq-event* q) (aref *aq-apc* q) (aref *aq-ctx* q) (aref *aq-io* q) st info))

(defun afd-result (s event apc ctx io st info)
  "a call that is done at once: the status it returns. One that failed changes nothing of its caller's"
  (declare (type u32 s event st) (type u64 apc ctx io info))
  (when (< st #xC0000000)
    (afd-done s event apc (if (logbitp 0 (aref *af-skip* s)) 0 ctx) io st info))
  st)

;;; ---- a socket's events ---------------------------------------------------------------------------------------

(defun afd-step-connect (s)
  "socket S connects: asked again whether it is done"
  (declare (type u32 s))
  (when (= (aref *af-state* s) +af-connecting+)
    (af-use-to "AF" s)
    (if (= (lib:net-connect (aref *af-id* s)) 0)
        (setf (aref *af-state* s) +af-connected+)
        (unless (or (= lib:*net-error* 11) (= lib:*net-error* 114) (= lib:*net-error* 115))
          (setf (aref *af-error* s) (if (= lib:*net-error* 0) 111 lib:*net-error*)
                (aref *af-state* s) +af-unconnected+))))
  nil)

(defun afd-flags (s)
  "the AFD_POLL_ events of socket S now ([WINE1118] server/sock.c, get_poll_flags). A stream that is not connected
   has no write and no hang-up; one whose other end is done sending, and that has no bytes left, is hung up"
  (declare (type u32 s))
  (let ((st (aref *af-state* s)) (f 0) (ev 0) (id (aref *af-id* s)))
    (declare (type u32 st f ev id))
    (cond ((or (= (aref *af-used* s) 0) (= id lib:+net-fail+)) (setq f +afd-closed+))
          (t (setq ev (lib:net-events id))
             (when (and (/= (aref *af-error* s) 0) (= st +af-unconnected+)) (setq f +afd-connect-err+))
             (when (/= (logand ev lib:+net-pollin+) 0)
               (setq f (logior f (cond ((= st +af-listening+) +afd-accept+)
                                       ((and (= st +af-connected+) (= (lib:net-pending id) 0)) +afd-hup+)
                                       ((or (= st +af-unconnected+) (= st +af-connecting+)) 0)
                                       (t +afd-read+)))))
             (when (or (= st +af-connected+) (= st +af-connectionless+))
               (when (/= (logand ev lib:+net-pollout+) 0) (setq f (logior f +afd-write+)))
               (when (/= (logand ev lib:+net-pollhup+) 0) (setq f (logior f +afd-hup+))))
             (when (= st +af-connected+) (setq f (logior f +afd-connect+)))))
    f))

(defun afd-again (s bits)
  "the events BITS of socket S can be told again: the program did what re-enables them"
  (declare (type u32 s bits))
  (setf (aref *af-pending* s) (logand (aref *af-pending* s) (lognot bits))
        (aref *af-reported* s) (logand (aref *af-reported* s) (lognot bits)))
  nil)

(defun afd-select-step (s)
  "the events of socket S that WSAEventSelect asked for and that are new: kept for WSAEnumNetworkEvents, and the
   event object signalled"
  (declare (type u32 s))
  (let ((new (logand (afd-flags s) (aref *af-mask* s) (lognot (aref *af-reported* s)))))
    (declare (type u32 new))
    (when (/= new 0)
      (setf (aref *af-pending* s) (logior (aref *af-pending* s) new)
            (aref *af-reported* s) (logior (aref *af-reported* s) new))
      (when (/= (aref *af-event* s) 0)
        (sync-event-set (- (aref *af-event* s) 1))
        (thread-wake +wait-objects+ 0))))
  nil)

;;; ---- the requests --------------------------------------------------------------------------------------------

(defun afd-iov-total (q)
  "the bytes of request Q's buffers"
  (declare (type u32 q))
  (let ((n 0))
    (declare (type u64 n))
    (dotimes (i (aref *aq-iov-n* q)) (setq n (+ n (aref *aq-iov-len* (+ (* q +aq-iovs+) i)))))
    (wrap 32 (min n #x7FFFFFFF))))

(defun afd-iov-copy (q stage n out)
  "N bytes between the staging area at STAGE and request Q's buffers: into the buffers when OUT is 1"
  (declare (type u32 q stage n out))
  (let ((at 0))
    (declare (type u32 at))
    (dotimes (i (aref *aq-iov-n* q))
      (let* ((k (+ (* q +aq-iovs+) i)) (m (min (aref *aq-iov-len* k) (- n at))))
        (declare (type u32 k m))
        (when (> m 0)
          (if (= out 1)
              (guest-move (aref *aq-iov-at* k) (+ stage at) m)
              (guest-move (+ stage at) (aref *aq-iov-at* k) m))
          (setq at (+ at m))))))
  nil)

(defun afd-recv-into (q id n flags)
  "at most N bytes of socket ID into request Q's buffers -> NET's answer"
  (declare (type u32 q id n flags))
  (if (<= (aref *aq-iov-n* q) 1)
      (ws-recv-buf id (aref *aq-iov-at* (* q +aq-iovs+)) n flags)
      (let* ((top *stage-top*) (m (min n #x10000)) (stage (stage-alloc m)) (r lib:+net-fail+))
        (declare (type u32 top m stage r))
        (if (= stage 0)
            (setq lib:*net-error* 12)
            (progn (setq r (lib:net-recv id stage m flags))
                   (unless (= r lib:+net-fail+) (afd-iov-copy q stage r 1))))
        (setq *stage-top* top)
        r)))

(defun afd-try-recv (q)
  "request Q receives -> its status, STATUS_PENDING while there is nothing"
  (declare (type u32 q))
  (let* ((s (aref *aq-sock* q)) (id (aref *af-id* s)) (n (afd-iov-total q)) (dgram (/= (aref *af-type* s) 1)) (more 0) (r 0))
    (declare (type u32 s id n more r))
    ;; a read of no bytes waits for data as any other: it is how a program asks to be told
    (if (and (= n 0) (not dgram) (= (logand (afd-flags s) (logior +afd-read+ +afd-hup+)) 0) (= (aref *af-state* s) +af-connected+))
        +status-pending+
        (progn
          (when dgram
            (let ((next (lib:net-pending id)))
              (declare (type u32 next))
              (when (and (/= next lib:+net-fail+) (> next n)) (setq more 1))))
          (setq r (afd-recv-into q id n (aref *aq-flags* q)))
          (cond ((/= r lib:+net-fail+)
                 (when (and dgram (/= (aref *aq-addr* q) 0) (/= (aref *aq-addr-len* q) 0))
                   (ws-write-sockaddr (aref *aq-addr* q) (aref *aq-addr-len* q)))
                 (put-u32 (aref *aq-flags-at* q) 0)
                 (afd-again s +afd-read+)
                 (setq *af-info* r)
                 (if (= more 1) +status-buffer-overflow+ +status-success+))
                ((= lib:*net-error* 11) +status-pending+)
                (t (afd-error)))))))

(defun afd-try-send (q)
  "request Q sends -> its status; a stream's that has no room for all goes on later"
  (declare (type u32 q))
  (let* ((s (aref *aq-sock* q)) (id (aref *af-id* s)) (n (afd-iov-total q)) (st +status-success+))
    (declare (type u32 s id n st))
    (if (/= (aref *af-type* s) 1)
        ;; a datagram: whole, or not at all
        (let ((r 0) (to (aref *aq-to* q)))
          (declare (type u32 r to))
          (when (= to 1) (af-use-to "AQ" q))
          (if (<= (aref *aq-iov-n* q) 1)
              (setq r (ws-send-buf id (aref *aq-iov-at* (* q +aq-iovs+)) n 0 to))
              (let* ((top *stage-top*) (stage (if (> n #x10000) 0 (stage-alloc n))))
                (declare (type u32 top stage))
                (if (= stage 0)
                    (setq r lib:+net-fail+ lib:*net-error* 90)
                    (progn (afd-iov-copy q stage n 0)
                           (setq r (lib:net-send id stage n 0 to))))
                (setq *stage-top* top)))
          (if (= r lib:+net-fail+)
              (setq st (if (= lib:*net-error* 11) +status-pending+ (afd-error)))
              (setf (aref *af-bound* s) 1 (aref *aq-done* q) r)))
        (let ((at 0) (go 1))
          (declare (type u64 at) (type u32 go))
          (dotimes (i (aref *aq-iov-n* q))
            (let* ((k (+ (* q +aq-iovs+) i)) (len (aref *aq-iov-len* k)))
              (declare (type u32 k len))
              (loop while (and (= go 1) (< (aref *aq-done* q) (+ at len))) do
                (let* ((off (- (aref *aq-done* q) at))
                       (r (ws-send-buf id (+ (aref *aq-iov-at* k) off) (wrap 32 (- len off)) 0 0)))
                  (declare (type u64 off) (type u32 r))
                  (cond ((= r lib:+net-fail+)
                         (setq go 0 st (if (= lib:*net-error* 11) +status-pending+ (afd-error))))
                        ((= r 0) (setq go 0 st +status-pending+))
                        (t (setf (aref *aq-done* q) (+ (aref *aq-done* q) r))))))
              (setq at (+ at len))))))
    (when (= st +status-pending+)
      (afd-again s +afd-write+)
      ;; a non-blocking stream takes what there is room for
      (when (and (> (aref *aq-done* q) 0) (= (aref *aq-phase* q) 1)) (setq st +status-success+)))
    (setq *af-info* (aref *aq-done* q))
    st))

(defun afd-accept-slot (l)
  "the connection that waited longest at socket L, as a new socket slot; +AFD-MAX+ when none (NET's error says why)"
  (declare (type u32 l))
  (let ((id (lib:net-accept (aref *af-id* l))) (s +afd-max+))
    (declare (type u32 id s))
    (unless (= id lib:+net-fail+)
      (setq s (afd-slot-new))
      (if (= s +afd-max+)
          (progn (lib:net-close id) (setq lib:*net-error* 24))
          (progn
            (lib:net-set-nonblock id 1)
            ;; it has the listener's events ([WINE1118] server/sock.c, accept_socket)
            (setf (aref *af-id* s) id (aref *af-state* s) +af-connected+ (aref *af-bound* s) 1 (aref *af-type* s) 1
                  (aref *af-nonblock* s) (aref *af-nonblock* l) (aref *af-mask* s) (aref *af-mask* l)
                  (aref *af-event* s) (aref *af-event* l))
            (afd-again l +afd-accept+))))
    s))

(defun afd-try-accept (q)
  "request Q accepts -> its status; the new socket's handle goes out"
  (declare (type u32 q))
  (let ((s (afd-accept-slot (aref *aq-sock* q))))
    (declare (type u32 s))
    (if (= s +afd-max+)
        (if (= lib:*net-error* 11) +status-pending+ (afd-error))
        (let ((h (obj-new +obj-sock+ s #xC0100000)))
          (declare (type u64 h))
          (if (= h 0)
              (progn (afd-release s) +status-insufficient-resources+)
              (progn (put-u32 (aref *aq-out* q) h) (setq *af-info* 4) +status-success+))))))

(defun afd-put-name (at cap)
  "AcceptEx's form of the call's address of NET at AT: its length, then the sockaddr, when CAP has room"
  (declare (type u64 at) (type u32 cap))
  (when (>= cap 4)
    (put-u32 at (- cap 4))
    (ws-write-sockaddr (+ at 4) at))
  nil)

(defun afd-try-accept-into (q)
  "request Q accepts into the socket *AQ-ARG* names, and waits for the first bytes when it asked for some ([WINE1118]
   server/sock.c, IOCTL_AFD_WINE_ACCEPT_INTO)"
  (declare (type u32 q))
  (let* ((a (aref *aq-arg* q)) (len (aref *aq-len* q)) (local (aref *aq-len2* q)) (out (aref *aq-out* q)) (st +status-success+))
    (declare (type u32 a len local st) (type u64 out))
    (when (= (aref *aq-phase* q) 0)
      (let ((s (afd-accept-slot (aref *aq-sock* q))))
        (declare (type u32 s))
        (if (= s +afd-max+)
            (setq st (if (= lib:*net-error* 11) +status-pending+ (afd-error)))
            (let ((old (aref *af-id* a)))
              (declare (type u32 old))
              (unless (= old lib:+net-fail+) (lib:net-close old))
              (setf (aref *af-id* a) (aref *af-id* s) (aref *af-state* a) +af-connected+ (aref *af-bound* a) 1
                    (aref *af-used* s) 0 (aref *aq-phase* q) 1)))))
    (when (= st +status-success+)
      (let ((id (aref *af-id* a)) (got 0))
        (declare (type u32 id got))
        (when (> len 0)
          (setq got (ws-recv-buf id out len 0))
          (when (= got lib:+net-fail+)
            (setq got 0 st (if (= lib:*net-error* 11) +status-pending+ (afd-error)))))
        (when (= st +status-success+)
          (lib:net-name id)
          (afd-put-name (+ out len) local)
          (lib:net-peer-name id)
          (afd-put-name (+ out len local) (wrap 32 (- (aref *aq-done* q) len local)))
          (setq *af-info* got))))
    st))

(defun afd-try-poll (q)
  "request Q polls -> its status; the sockets with an event, and their number, go out"
  (declare (type u32 q))
  (let ((n 0) (out (aref *aq-out* q)) (w (+ (nt-fact-word-bytes) 8)))
    (declare (type u32 n w) (type u64 out))
    (dotimes (i (aref *aq-iov-n* q))
      (let* ((k (+ (* q +aq-polls+) i)) (s (aref *aq-poll-s* k)) (got (logand (afd-flags s) (aref *aq-poll-f* k)))
             (at (+ out 16 (* n w))))
        (declare (type u32 k s got) (type u64 at))
        (when (/= got 0)
          (nt-set-ptr at (aref *aq-poll-h* k))
          (put-u32 (+ at (nt-fact-word-bytes)) got)
          (put-u32 (+ at (nt-fact-word-bytes) 4)
                   (if (/= (logand got +afd-connect-err+) 0) (afd-status (aref *af-error* s)) 0))
          (setq n (+ n 1)))))
    (setq *af-info* (+ 16 (* n w)))
    (if (> n 0) (progn (put-u32 (+ out 8) n) +status-success+) +status-pending+)))

(defun afd-try (q)
  "request Q tried -> its status, STATUS_PENDING while it waits; *AF-INFO* its Information"
  (declare (type u32 q))
  (setq *af-info* 0)
  (let ((s (aref *aq-sock* q)) (kind (aref *aq-kind* q)))
    (declare (type u32 s kind))
    (cond ((= kind +aq-recv+) (afd-try-recv q))
          ((= kind +aq-send+) (afd-try-send q))
          ((= kind +aq-accept+) (afd-try-accept q))
          ((= kind +aq-accept-into+) (afd-try-accept-into q))
          ((= kind +aq-poll+) (afd-try-poll q))
          ((= (aref *af-state* s) +af-connecting+) +status-pending+)
          ((= (aref *af-state* s) +af-connected+) +status-success+)
          (t (afd-status (aref *af-error* s))))))

(defun afd-timed-out (q)
  "request Q's time is over"
  (declare (type u32 q))
  (if (= (aref *aq-kind* q) +aq-poll+)
      (progn (put-u32 (+ (aref *aq-out* q) 8) 0) (afd-finish q +status-timeout+ 16))
      (afd-finish q +status-io-timeout+ 0)))

(defun afd-service ()
  "every connect, request and selected event looked at again, and the scheduler told whether any is left"
  (let ((live 0) (at 0) (now (w32-usec)))
    (declare (type u32 live) (type u64 at now))
    (dotimes (s +afd-max+)
      (when (and (= (aref *af-used* s) 1) (= (aref *af-state* s) +af-connecting+))
        (afd-step-connect s)
        (setq live 1)))
    (dotimes (q +aq-max+)
      (when (/= (aref *aq-kind* q) 0)
        (let ((st (afd-try q)) (until (aref *aq-until* q)))
          (declare (type u32 st) (type u64 until))
          (cond ((/= st +status-pending+) (afd-finish q st *af-info*))
                ((and (/= until 0) (>= now until)) (afd-timed-out q))
                (t (setq live 1)
                   (when (and (/= until 0) (or (= at 0) (< until at))) (setq at until)))))))
    (dotimes (s +afd-max+)
      (when (and (= (aref *af-used* s) 1) (/= (aref *af-mask* s) 0))
        (setq live 1)
        (afd-select-step s)))
    (setq *io-live* live *io-wake-at* at))
  nil)

(defun afd-outside-p ()
  "1 when what the requests wait for can come from outside the process: the host's network"
  (if (or (= lib:*net-mode* lib:+net-mode-lan+) (= lib:*net-mode* lib:+net-mode-host+)) 1 0))

(defun afd-request (kind s event apc ctx io)
  "a request of KIND for socket S, empty but for what every one has -> its index, +AQ-MAX+ when none is left"
  (declare (type u32 kind s event) (type u64 apc ctx io))
  (let ((q +aq-max+))
    (declare (type u32 q))
    (dotimes (k +aq-max+) (when (and (= q +aq-max+) (= (aref *aq-kind* k) 0)) (setq q k)))
    (if (= q +aq-max+)
        (afd-gap 1 nil "64 requests wait: no room for another")
        (setf (aref *aq-kind* q) kind (aref *aq-sock* q) s (aref *aq-event* q) event (aref *aq-apc* q) apc
              (aref *aq-ctx* q) ctx (aref *aq-io* q) io (aref *aq-until* q) 0 (aref *aq-done* q) 0 (aref *aq-phase* q) 0
              (aref *aq-iov-n* q) 0 (aref *aq-to* q) 0 (aref *aq-addr* q) 0 (aref *aq-addr-len* q) 0
              (aref *aq-flags-at* q) 0 (aref *aq-flags* q) 0))
    q))

(defun afd-go (q wait usec)
  "request Q tried for the first time -> the call's status. It waits, for at most USEC microseconds (0: no limit),
   when WAIT is 1; else what cannot be done now is STATUS_DEVICE_NOT_READY"
  (declare (type u32 q wait) (type u64 usec))
  (let ((st (afd-try q)) (s (aref *aq-sock* q)))
    (declare (type u32 st s))
    (cond ((/= st +status-pending+)
           (setf (aref *aq-kind* q) 0)
           (afd-result s (aref *aq-event* q) (aref *aq-apc* q) (aref *aq-ctx* q) (aref *aq-io* q) st *af-info*))
          ((= wait 0)
           (setf (aref *aq-kind* q) 0)
           +status-device-not-ready+)
          (t (setf (aref *aq-until* q) (if (= usec 0) 0 (wrap 64 (+ (w32-usec) usec))))
             +status-pending+))))

(defun afd-buffers (q at n)
  "the N WSABUFs at AT are request Q's -> 1, or 0 when they are too many"
  (declare (type u32 q n) (type u64 at))
  (if (> n +aq-iovs+)
      (afd-gap 2 0 "more than 16 buffers in one call")
      (progn
        (dotimes (i n)
          (let ((b (+ at (* i 2 (nt-fact-word-bytes)))) (k (+ (* q +aq-iovs+) i)))
            (declare (type u64 b) (type u32 k))
            (setf (aref *aq-iov-len* k) (mem-read 32 b :le)
                  (aref *aq-iov-at* k) (nt-ptr (+ b (nt-fact-word-bytes))))))
        (when (= n 0) (setf (aref *aq-iov-len* (* q +aq-iovs+)) 0 (aref *aq-iov-at* (* q +aq-iovs+)) 0))
        (setf (aref *aq-iov-n* q) n)
        1)))

;;; ---- the codes ([WINE1118] include/wine/afd.h) ------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun afd-code (name)
    "IOCTL_AFD_NAME's number: a function of Windows' own (FILE_DEVICE_BEEP), or of Wine's (FILE_DEVICE_NETWORK)"
    (let ((own '(:bind (#x800 3) :listen (#x802 3) :recv (#x805 3) :poll (#x809 0) :getsockname (#x80B 3)
                 :event-select (#x821 3) :get-events (#x822 3)))
          (wine '(:create 200 :accept 201 :accept-into 202 :connect 203 :shutdown 204 :recvmsg 205 :sendmsg 206
                  :transmit 207 :address-list-change 208 :fionbio 209 :complete-async 210 :fionread 211
                  :keepalive-vals 214 :message-select 215 :getpeername 216 :get-info 218
                  :get-acceptconn 219 :get-error 222 :get-linger 225 :set-linger 226
                  :set-rcvtimeo 231 :get-rcvtimeo 232 :get-sndtimeo 237 :set-sndtimeo 238
                  :set-member 239 :drop-member 244 :get-exclusive 297 :set-exclusive 298)))
      (cond ((getf own name)
             (destructuring-bind (f method) (getf own name) (logior (ash 1 16) (ash f 2) method)))
            ((getf wine name) (logior (ash #x12 16) (ash (getf wine name) 2)))
            (t (error "afd: no code ~S" name)))))
  ;; the options that are one int: the function that reads it, the one that sets it, NET's level and name
  (defparameter *afd-int-options*
    '((220 221 1 6)                             ; SO_BROADCAST
      (223 224 1 9)                             ; SO_KEEPALIVE
      (227 228 1 10)                            ; SO_OOBINLINE
      (230 229 1 8)                             ; SO_RCVBUF
      (233 234 1 2)                             ; SO_REUSEADDR
      (236 235 1 7)                             ; SO_SNDBUF
      (248 249 0 32)                            ; IP_MULTICAST_IF
      (250 251 0 34)                            ; IP_MULTICAST_LOOP
      (252 253 0 33)                            ; IP_MULTICAST_TTL
      (258 259 0 1)                             ; IP_TOS
      (260 261 0 2)                             ; IP_TTL
      (279 280 41 26)                           ; IPV6_V6ONLY
      (284 285 6 1))))                          ; TCP_NODELAY

(defmacro afd-case (code &rest clauses)
  "CASE of an IOCTL code by the names of AFD-CODE"
  `(case ,code
     ,@(loop for (k . body) in clauses
             collect `(,(if (eq k t) t (if (listp k) (mapcar #'afd-code k) (afd-code k))) ,@body))))

(defmacro afd-int-option (code want)
  "NET's option for CODE, as (level << 16) + name, when it is one that WANT (:get or :set); else #xFFFFFFFF"
  `(case ,code
     ,@(loop for (g s level name) in *afd-int-options*
             collect `(,(logior (ash #x12 16) (ash (if (eq want :get) g s) 2)) ,(logior (ash level 16) name)))
     (t #xFFFFFFFF)))

(defun afd-create (s in insz)
  "IOCTL_AFD_WINE_CREATE: socket S of the family, type and protocol at IN"
  (declare (type u32 s insz) (type u64 in))
  (cond ((< insz 16) +status-invalid-parameter+)
        ((/= (aref *af-state* s) +af-new+) +status-access-denied+)
        (t (let* ((type (mem-read 32 (+ in 4) :le)) (family (ws-af-to-net (mem-read 32 in :le)))
                  (id (if (= family 0) lib:+net-fail+ (lib:net-open family type (mem-read 32 (+ in 8) :le)))))
             (declare (type u32 type family id))
             (cond ((= family 0) +status-not-supported+)
                   ((= id lib:+net-fail+) (afd-error))
                   (t (lib:net-set-nonblock id 1)
                      (setf (aref *af-id* s) id (aref *af-type* s) type
                            (aref *af-state* s) (if (= type 1) +af-unconnected+ +af-connectionless+))
                      +status-success+))))))

(defun afd-name-out (out outsz)
  "the call's address of NET at OUT, as a sockaddr -> the status"
  (declare (type u64 out) (type u32 outsz))
  (let ((n (if (= lib:*net-family* lib:+net-inet+) 16 28)))
    (declare (type u32 n))
    (cond ((< outsz n) +status-buffer-too-small+)
          (t (ws-put-sockaddr out) (setq *af-info* n) +status-success+))))

(defun afd-bind (s in insz out outsz)
  "IOCTL_AFD_BIND: an int, then the sockaddr; the address it has is the answer"
  (declare (type u32 s insz outsz) (type u64 in out))
  (cond ((or (< insz 6) (= (aref *af-bound* s) 1)) +status-invalid-parameter+)
        ((= (ws-read-sockaddr (+ in 4) (- insz 4)) 0) +status-invalid-address-component+)
        ((/= (lib:net-bind (aref *af-id* s)) 0) (afd-error))
        (t (setf (aref *af-bound* s) 1)
           (lib:net-name (aref *af-id* s))
           (if (>= outsz (if (= lib:*net-family* lib:+net-inet+) 16 28)) (afd-name-out out outsz) +status-success+))))

(defun afd-connect (s event apc ctx io in insz)
  "IOCTL_AFD_WINE_CONNECT: the sockaddr's length, whether connect() asks (else ConnectEx), the sockaddr, then the
   data to send"
  (declare (type u32 s event insz) (type u64 apc ctx io in))
  (let* ((n (if (< insz 8) 0 (mem-read 32 in :le))) (sync (if (< insz 8) 0 (mem-read 32 (+ in 4) :le)))
         (state (aref *af-state* s)))
    (declare (type u32 n sync state))
    (cond ((or (< insz 8) (< (- insz 8) n)) +status-buffer-too-small+)
          ((and (= sync 0) (= (aref *af-bound* s) 0)) +status-invalid-parameter+)
          ((= state +af-listening+) +status-invalid-parameter+)
          ;; STATUS_ADDRESS_ALREADY_ASSOCIATED: WSAEALREADY
          ((= state +af-connecting+) (if (/= sync 0) #xC0000238 +status-invalid-parameter+))
          ((= state +af-connected+) +status-connection-active+)
          ((> (- insz 8) n) (afd-gap 3 +status-not-supported+ "ConnectEx with data to send"))
          ((= (ws-read-sockaddr (+ in 8) n) 0) +status-invalid-parameter+)
          (t
           (af-keep-to "AF" s)
           (setf (aref *af-error* s) 0)
           (afd-again s (logior +afd-connect-err+ +afd-connect+))
           (let ((r (lib:net-connect (aref *af-id* s))) (e lib:*net-error*))
             (declare (type u32 r e))
             (cond ((and (/= r 0) (/= e 11) (/= e 115)) (afd-status e))
                   ((= (aref *af-type* s) 1)
                    (setf (aref *af-bound* s) 1 (aref *af-state* s) (if (= r 0) +af-connected+ +af-connecting+))
                    (let ((q (afd-request +aq-connect+ s event apc ctx io)))
                      (declare (type u32 q))
                      (if (= q +aq-max+)
                          +status-insufficient-resources+
                          (afd-go q (if (and (/= sync 0) (= (aref *af-nonblock* s) 1)) 0 1) 0))))
                   (t (setf (aref *af-bound* s) 1)
                      (afd-result s event apc ctx io +status-success+ 0))))))))

(defun afd-recvmsg (s event apc ctx io in insz)
  "IOCTL_AFD_WINE_RECVMSG (struct afd_recvmsg_params)"
  (declare (type u32 s event insz) (type u64 apc ctx io in))
  (if (< insz 48)
      +status-invalid-parameter+
      (let* ((flags-at (mem-read 64 (+ in 24) :le)) (flags (if (= flags-at 0) 0 (mem-read 32 flags-at :le)))
             (force (mem-read 32 (+ in 32) :le)) (q (afd-request +aq-recv+ s event apc ctx io)))
        (declare (type u64 flags-at) (type u32 flags force q))
        (cond ((= q +aq-max+) +status-insufficient-resources+)
              ((/= (logand flags 1) 0)
               (setf (aref *aq-kind* q) 0)
               (afd-gap 4 +status-not-supported+ "out-of-band data"))
              ((= (afd-buffers q (mem-read 64 (+ in 40) :le) (mem-read 32 (+ in 36) :le)) 0)
               (setf (aref *aq-kind* q) 0)
               +status-insufficient-resources+)
              (t (setf (aref *aq-addr* q) (mem-read 64 (+ in 8) :le) (aref *aq-addr-len* q) (mem-read 64 (+ in 16) :le)
                       (aref *aq-flags-at* q) flags-at (aref *aq-flags* q) (ws-map-flags flags))
                 (afd-go q (if (and (= force 0) (= (aref *af-nonblock* s) 1)) 0 1)
                         (if (= force 0) (lib:net-rcvtimeo (aref *af-id* s)) 0)))))))

(defun afd-sendmsg (s event apc ctx io in insz)
  "IOCTL_AFD_WINE_SENDMSG (struct afd_sendmsg_params)"
  (declare (type u32 s event insz) (type u64 apc ctx io in))
  (if (< insz 32)
      +status-invalid-parameter+
      (let* ((addr (mem-read 64 in :le)) (addr-len (mem-read 32 (+ in 8) :le)) (flags (mem-read 32 (+ in 12) :le))
             (force (mem-read 32 (+ in 16) :le)) (q (afd-request +aq-send+ s event apc ctx io))
             (wait (if (and (= force 0) (= (aref *af-nonblock* s) 1)) 0 1)))
        (declare (type u64 addr) (type u32 addr-len flags force q wait))
        (cond ((= q +aq-max+) +status-insufficient-resources+)
              ((/= (logand flags 1) 0)
               (setf (aref *aq-kind* q) 0)
               (afd-gap 4 +status-not-supported+ "out-of-band data"))
              ((= (afd-buffers q (mem-read 64 (+ in 24) :le) (mem-read 32 (+ in 20) :le)) 0)
               (setf (aref *aq-kind* q) 0)
               +status-insufficient-resources+)
              ((and (/= addr 0) (/= (aref *af-type* s) 1) (= (ws-read-sockaddr addr addr-len) 0))
               (setf (aref *aq-kind* q) 0)
               +status-invalid-parameter+)
              (t (when (and (/= addr 0) (/= (aref *af-type* s) 1))
                   (af-keep-to "AQ" q)
                   (setf (aref *aq-to* q) 1))
                 (setf (aref *aq-phase* q) (- 1 wait))
                 (afd-go q wait (if (= force 0) (lib:net-sndtimeo (aref *af-id* s)) 0)))))))

(defun afd-recv (s event apc ctx io in insz)
  "IOCTL_AFD_RECV (struct afd_recv_params): a program that uses the device itself"
  (declare (type u32 s event insz) (type u64 apc ctx io in))
  (let ((w (nt-fact-word-bytes)))
    (declare (type u32 w))
    (if (< insz (+ w 12))
        +status-invalid-parameter+
        (let* ((msg (mem-read 32 (+ in w 8) :le)) (force (logand (mem-read 32 (+ in w 4) :le) 2))
               (q (if (= (logand msg #x60) #x20) (afd-request +aq-recv+ s event apc ctx io) +aq-max+)))
          (declare (type u32 msg force q))
          (cond ((or (= (logand msg #x60) 0) (= (logand msg #x60) #x60)) +status-invalid-parameter+)
                ((= (logand msg #x60) #x40) (afd-gap 4 +status-not-supported+ "out-of-band data"))
                ((= q +aq-max+) +status-insufficient-resources+)
                ((= (afd-buffers q (nt-ptr in) (mem-read 32 (+ in w) :le)) 0)
                 (setf (aref *aq-kind* q) 0)
                 +status-insufficient-resources+)
                (t (setf (aref *aq-flags* q) (if (/= (logand msg #x80) 0) lib:+net-msg-peek+ 0))
                   (afd-go q (if (and (= force 0) (= (aref *af-nonblock* s) 1)) 0 1) 0)))))))

(defun afd-accept (s event apc ctx io out outsz)
  "IOCTL_AFD_WINE_ACCEPT: a new socket's handle, 4 bytes, at OUT"
  (declare (type u32 s event outsz) (type u64 apc ctx io out))
  (cond ((/= outsz 4) +status-buffer-too-small+)
        ((/= (aref *af-state* s) +af-listening+) +status-invalid-parameter+)
        (t (let ((q (afd-request +aq-accept+ s event apc ctx io)))
             (declare (type u32 q))
             (if (= q +aq-max+)
                 +status-insufficient-resources+
                 (progn (setf (aref *aq-out* q) out)
                        (afd-go q (- 1 (aref *af-nonblock* s)) 0)))))))

(defun afd-accept-into (s event apc ctx io in insz out outsz)
  "IOCTL_AFD_WINE_ACCEPT_INTO (AcceptEx): the socket to accept into, the bytes to wait for, the local address's room"
  (declare (type u32 s event insz outsz) (type u64 apc ctx io in out))
  (if (/= insz 12)
      +status-buffer-too-small+
      (let ((a (afd-slot (mem-read 32 in :le))) (len (mem-read 32 (+ in 4) :le)) (local (mem-read 32 (+ in 8) :le)))
        (declare (type u32 a len local))
        (cond ((or (< outsz len) (< (- outsz len) local)) +status-buffer-too-small+)
              ((< (- outsz len local) 4) +status-invalid-parameter+)
              ((= a +afd-max+) +status-invalid-handle+)
              ((/= (aref *af-state* s) +af-listening+) +status-invalid-parameter+)
              (t (let ((q (afd-request +aq-accept-into+ s event apc ctx io)))
                   (declare (type u32 q))
                   (if (= q +aq-max+)
                       +status-insufficient-resources+
                       (progn (setf (aref *aq-arg* q) a (aref *aq-len* q) len (aref *aq-len2* q) local
                                    (aref *aq-out* q) out (aref *aq-done* q) outsz)
                              (afd-go q 1 0)))))))))

(defun afd-poll (s event apc ctx io in insz out outsz)
  "IOCTL_AFD_POLL (struct afd_poll_params): the time limit, the count, then each socket's handle, events and status"
  (declare (type u32 s event insz outsz) (type u64 apc ctx io in out))
  (let* ((n (if (< insz 16) 0 (mem-read 32 (+ in 8) :le))) (w (+ (nt-fact-word-bytes) 8)) (bad 0) (q +aq-max+))
    (declare (type u32 n w bad q))
    (cond ((or (= n 0) (< outsz insz) (> n +aq-polls+) (< insz (+ 16 (* n w)))) +status-invalid-parameter+)
          (t
           (setq q (afd-request +aq-poll+ s event apc ctx io))
           (if (= q +aq-max+)
               +status-insufficient-resources+
               (progn
                 (dotimes (i n)
                   (let* ((at (+ in 16 (* i w))) (k (+ (* q +aq-polls+) i)) (h (nt-ptr at)) (p (afd-slot h)))
                     (declare (type u64 at h) (type u32 k p))
                     (if (= p +afd-max+)
                         (setq bad 1)
                         (setf (aref *aq-poll-h* k) h (aref *aq-poll-s* k) p
                               (aref *aq-poll-f* k) (mem-read 32 (+ at (nt-fact-word-bytes)) :le)))))
                 (if (= bad 1)
                     (progn (setf (aref *aq-kind* q) 0) +status-invalid-handle+)
                     (let* ((limit (mem-read 64 in :le))
                            (usec (case limit
                                    ((0 #x7FFFFFFFFFFFFFFF) 0)
                                    (t (nt-timeout-usec in)))))
                       (declare (type u64 limit usec))
                       (setf (aref *aq-iov-n* q) n (aref *aq-out* q) out)
                       (unless (= in out) (guest-move out in 16))
                       (let ((st (afd-go q (if (= limit 0) 0 1) usec)))
                         (declare (type u32 st))
                         (if (= st +status-device-not-ready+)
                             ;; no time limit to wait for: no socket has an event
                             (progn (put-u32 (+ out 8) 0)
                                    (afd-result s event apc ctx io +status-success+ 16))
                             st))))))))))

(defun afd-event-select (s in insz)
  "IOCTL_AFD_EVENT_SELECT: an event object and the events that signal it; the socket does not block any more"
  (declare (type u32 s insz) (type u64 in))
  (if (< insz (+ (nt-fact-word-bytes) 4))
      +status-invalid-parameter+
      (let ((h (nt-ptr in)) (mask (mem-read 32 (+ in (nt-fact-word-bytes)) :le)))
        (declare (type u64 h) (type u32 mask))
        (if (and (or (/= h 0) (/= mask 0)) (/= (obj-kind h) +obj-event+))
            +status-invalid-parameter+
            (progn
              (setf (aref *af-event* s) (if (= h 0) 0 (+ (obj-payload h) 1)) (aref *af-mask* s) mask
                    (aref *af-nonblock* s) 1)
              (when (and (/= h 0) (/= (logand (aref *af-pending* s) mask) 0))
                (sync-event-set (obj-payload h))
                (thread-wake +wait-objects+ 0))
              +status-success+)))))

(defun afd-get-events (s reset out outsz)
  "IOCTL_AFD_GET_EVENTS: the events since the last call and each one's status; the event object RESET is reset"
  (declare (type u32 s outsz) (type u64 reset out))
  (if (< outsz 56)
      +status-invalid-parameter+
      (let ((got (logand (aref *af-pending* s) (aref *af-mask* s))))
        (declare (type u32 got))
        (put-u32 out got)
        (dotimes (i 13)
          (put-u32 (+ out 4 (* 4 i)) (case i
                                       ((6 8) (afd-status (aref *af-error* s)))
                                       (t 0))))
        (setf (aref *af-pending* s) (logand (aref *af-pending* s) (lognot (aref *af-mask* s))))
        (when (and (/= reset 0) (= (obj-kind reset) +obj-event+)) (setf (aref *sy-state* (obj-payload reset)) 0))
        (setq *af-info* 0)
        +status-success+)))

(defun afd-get-option (s code out outsz)
  "a question with an int for an answer, at OUT -> the status"
  (declare (type u32 s code outsz) (type u64 out))
  (let ((id (aref *af-id* s)) (opt (afd-int-option code :get)) (v 0) (st +status-success+))
    (declare (type u32 id opt v st))
    (afd-case code
      (:fionread (setq v (lib:net-pending id)) (when (= v lib:+net-fail+) (setq st (afd-error))))
      (:get-acceptconn (setq v (if (= (aref *af-state* s) +af-listening+) 1 0)))
      (:get-error
       (lib:net-getopt id 1 4)
       (setq v (if (/= lib:*net-opt-value* 0) (ws-errno-to-wsa lib:*net-opt-value*) (ws-errno-to-wsa (aref *af-error* s)))))
      (:get-rcvtimeo (setq v (wrap 32 (floor (lib:net-rcvtimeo id) 1000))))
      (:get-sndtimeo (setq v (wrap 32 (floor (lib:net-sndtimeo id) 1000))))
      (:get-linger
       (lib:net-getopt id 1 13)
       (setq v (logior (if (= lib:*net-opt-value* 0) 0 1) (ash (logand (lib:net-linger-secs id) #xFFFF) 16))))
      (:get-exclusive (setq v 0))
      (t (cond
           ((= opt #xFFFFFFFF)
             (setq st (afd-gap 5 +status-not-supported+ "the code " (hex code 1) " is not made")))
           ((= (lib:net-getopt id (ash opt -16) (logand opt #xFFFF)) 0) (setq v lib:*net-opt-value*))
           (t (setq st (afd-error))))))
    (cond ((/= st 0) st)
          ((< outsz 4) +status-buffer-too-small+)
          (t (put-u32 out v) (setq *af-info* 4) +status-success+))))

(defun afd-set-option (s code in insz out outsz)
  "an option set from the int at IN, or AFD-GET-OPTION's answer when CODE is a question"
  (declare (type u32 s code insz outsz) (type u64 in out))
  (let ((id (aref *af-id* s)) (opt (afd-int-option code :set)) (v (if (< insz 4) 0 (mem-read 32 in :le))))
    (declare (type u32 id opt v))
    (flet ((end (r) (if (= r 0) +status-success+ (afd-error))))
      (afd-case code
        ((:set-rcvtimeo :set-sndtimeo)
         (end (lib:net-set-timeo id (if (= code (macrolet ((c () (afd-code :set-rcvtimeo))) (c))) 20 21)
                                 (* 1000 (the u64 v)))))
        (:set-linger (end (lib:net-set-linger id (logand v #xFFFF) (ash v -16))))
        ;; a struct ip_mreq: the group first, in the network's order
        ((:set-member :drop-member)
         (end (lib:net-setopt id 0 (if (= code (macrolet ((c () (afd-code :set-member))) (c))) 35 36)
                              (if (< insz 4) 0 (mem-read 32 in :be)))))
        (:keepalive-vals (end (lib:net-setopt id 1 9 v)))
        (:set-exclusive +status-success+)
        (t (cond
             ((= opt #xFFFFFFFF) (afd-get-option s code out outsz))
             ((< insz 4) +status-buffer-too-small+)
             (t (end (lib:net-setopt id (ash opt -16) (logand opt #xFFFF) v)))))))))

(defun afd-shutdown (s how)
  (declare (type u32 s how))
  (cond ((> how 2) +status-invalid-parameter+)
        ((= (aref *af-state* s) +af-connectionless+) +status-success+)
        ((/= (aref *af-state* s) +af-connected+) +status-invalid-connection+)
        ((= (lib:net-shutdown (aref *af-id* s) how) 0) +status-success+)
        (t (afd-error))))

(defun afd-control (s event apc ctx io code in insz out outsz)
  "the code CODE for socket S -> the call's status"
  (declare (type u32 s event code insz outsz) (type u64 apc ctx io in out))
  (setq *af-info* 0)
  (if (and (= (aref *af-state* s) +af-new+) (/= code (macrolet ((c () (afd-code :create))) (c)))
           (/= code (macrolet ((c () (afd-code :poll))) (c))))
      +status-invalid-device-request+
      (afd-case code
        (:recvmsg (afd-recvmsg s event apc ctx io in insz))
        (:sendmsg (afd-sendmsg s event apc ctx io in insz))
        (:recv (afd-recv s event apc ctx io in insz))
        (:connect (afd-connect s event apc ctx io in insz))
        (:accept (afd-accept s event apc ctx io out outsz))
        (:accept-into (afd-accept-into s event apc ctx io in insz out outsz))
        (:poll (afd-poll s event apc ctx io in insz out outsz))
        (:transmit (afd-gap 6 +status-not-supported+ "TransmitFile"))
        (:message-select (afd-gap 7 +status-not-supported+ "WSAAsyncSelect"))
        (:address-list-change (afd-gap 8 +status-not-supported+ "a change of the host's addresses"))
        (t
         (let ((st (afd-case code
                     (:create (afd-create s in insz))
                     (:bind (afd-bind s in insz out outsz))
                     (:listen
                      (cond ((< insz 12) +status-invalid-parameter+)
                            ((/= (aref *af-type* s) 1) +status-not-supported+)
                            ((= (aref *af-bound* s) 0) +status-invalid-parameter+)
                            ((/= (lib:net-listen (aref *af-id* s) (mem-read 32 (+ in 4) :le)) 0) (afd-error))
                            (t (setf (aref *af-state* s) +af-listening+) +status-success+)))
                     (:getsockname
                      (cond ((= (aref *af-bound* s) 0) +status-invalid-parameter+)
                            ((/= (lib:net-name (aref *af-id* s)) 0) (afd-error))
                            (t (afd-name-out out outsz))))
                     (:getpeername
                      (if (/= (lib:net-peer-name (aref *af-id* s)) 0) (afd-error) (afd-name-out out outsz)))
                     (:fionbio
                      (cond ((< insz 4) +status-buffer-too-small+)
                            ((/= (mem-read 32 in :le) 0) (setf (aref *af-nonblock* s) 1) +status-success+)
                            ((/= (aref *af-mask* s) 0) +status-invalid-parameter+)
                            (t (setf (aref *af-nonblock* s) 0) +status-success+)))
                     (:shutdown (if (< insz 4) +status-buffer-too-small+ (afd-shutdown s (mem-read 32 in :le))))
                     (:event-select (afd-event-select s in insz))
                     (:get-events (afd-get-events s in out outsz))
                     (:complete-async (if (/= insz 4) +status-buffer-too-small+ (mem-read 32 in :le)))
                     (:get-info
                      (if (< outsz 12)
                          +status-buffer-too-small+
                          (let ((id (aref *af-id* s)))
                            (declare (type u32 id))
                            (put-u32 out (ws-af-from-net (lib:net-domain id)))
                            (put-u32 (+ out 4) (aref *af-type* s))
                            (put-u32 (+ out 8) (let ((p (lib:net-proto id)))
                                                 (declare (type u32 p))
                                                 (cond ((/= p 0) p) ((= (aref *af-type* s) 1) 6) ((= (aref *af-type* s) 2) 17) (t 0))))
                            (setq *af-info* 12)
                            +status-success+)))
                     (t (afd-set-option s code in insz out outsz)))))
           (declare (type u32 st))
           (afd-result s event apc ctx io st *af-info*))))))

(defun afd-ioctl (handle event apc ctx io code in insz out outsz)
  "NtDeviceIoControlFile on a socket's HANDLE -> the status"
  (declare (type u64 handle event apc ctx io in out) (type u32 code insz outsz))
  (let ((s (afd-slot handle)))
    (declare (type u32 s))
    (if (and (/= event 0) (/= (obj-kind event) +obj-event+))
        +status-object-type-mismatch+
        (let ((e (if (= event 0) 0 (+ (obj-payload event) 1))))
          (declare (type u32 e))
          ;; the event is not signalled while the I/O goes on
          (when (/= e 0) (setf (aref *sy-state* (- e 1)) 0))
          (let ((st (afd-control s e apc ctx io code in insz out outsz)))
            (declare (type u32 st))
            (say 2 "win32: afd: socket " (hex handle 1) ", code " (hex code 1) ": " (hex st 1))
            (afd-service)
            st)))))

(defun afd-cancel (handle io)
  "the requests of the socket HANDLE names cancelled: those with the IO_STATUS_BLOCK IO, all when it is 0 -> the status"
  (declare (type u64 handle io))
  (let ((s (afd-slot handle)) (n 0))
    (declare (type u32 s n))
    (dotimes (q +aq-max+)
      (when (and (/= (aref *aq-kind* q) 0) (= (aref *aq-sock* q) s) (or (= io 0) (= (aref *aq-io* q) io)))
        (afd-finish q +status-cancelled+ 0)
        (setq n (+ n 1))))
    (if (= n 0) +status-not-found+ +status-success+)))

(defun afd-set-info (handle ptr len cls)
  "NtSetInformationFile on a socket: the completion port it is attached to, and when that gets a packet"
  (declare (type u64 handle ptr) (type u32 len cls))
  (let ((s (afd-slot handle)))
    (declare (type u32 s))
    (cond ((= cls 30)                           ; FileCompletionInformation: the port's handle and the key
           (let ((port (if (< len (* 2 (nt-fact-word-bytes))) 0 (nt-ptr ptr))))
             (declare (type u64 port))
             (cond ((< len (* 2 (nt-fact-word-bytes))) +status-info-length-mismatch+)
                   ((/= (obj-kind port) +obj-iocp+) +status-invalid-handle+)
                   ((/= (aref *af-port* s) 0) +status-invalid-parameter+)
                   (t (setf (aref *af-port* s) (+ (obj-payload port) 1)
                            (aref *af-key* s) (nt-ptr (+ ptr (nt-fact-word-bytes))))
                      +status-success+))))
          ((= cls 41)                           ; FileIoCompletionNotificationInformation
           (if (< len 4)
               +status-info-length-mismatch+
               (progn (setf (aref *af-skip* s) (logior (aref *af-skip* s) (logand (mem-read 32 ptr :le) 7)))
                      +status-success+)))
          (t (afd-gap 9 +status-not-implemented+ "NtSetInformationFile of a socket, class " (udec cls))))))
