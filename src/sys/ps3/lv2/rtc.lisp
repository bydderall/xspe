;;;; rtc.lisp - cellRtc: the clock and the calendar.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A tick is a microsecond since 0001-01-01 00:00:00 of the proleptic
;;;; Gregorian calendar; the Unix epoch is tick 62135596800000000. A
;;;; CellRtcDateTime is year, month, day, hour, minute, second (u16 each)
;;;; and microsecond (u32). The current time is LV2's
;;;; (sys_time_get_current_time: the host's clock at the reset plus the
;;;; virtual clock), local time adds LV2's time zone and summer time
;;;; (sys_time_get_timezone, both 0 here). Tick, epoch, structures, error
;;;; codes and checks as RPCS3's cellRtc.cpp and cellRtc.h read them
;;;; [RPCS3] (facts only); the calendar is the Gregorian rule (a leap year
;;;; every 4, not every 100, every 400).

(in-package :sys.ps3.lv2)

(defconstant cell_rtc_error_invalid_pointer #x80010602)
(defconstant cell_rtc_error_invalid_value #x80010603)

(defconstant rtc-unix-epoch 62135596800000000)   ; the tick of 1970-01-01 00:00:00
(defconstant rtc-usec-per-day 86400000000)

(define-guest-struct cell-rtc-date-time
  (year u16) (month u16) (day u16) (hour u16) (minute u16) (second u16) (microsecond u32))

(defun rtc-date-tick (dt)
  "the tick of the CellRtcDateTime at DT; a month outside 1..12 is taken as
   the nearest, and said"
  (declare (type (unsigned-byte 32) dt))
  (let ((y (guest-ref cell-rtc-date-time year dt)) (m (guest-ref cell-rtc-date-time month dt)))
    (when (or (= m 0) (> m 12))
      (lib:say 1 "cellRtc: month " (udec m) " of a date is taken as " (udec (if (= m 0) 1 12)))
      (setq m (if (= m 0) 1 12)))
    (+ (* (civil-to-days y m (guest-ref cell-rtc-date-time day dt) +civil-epoch-0001+)
          rtc-usec-per-day)
       (* (guest-ref cell-rtc-date-time hour dt) 3600000000)
       (* (guest-ref cell-rtc-date-time minute dt) 60000000)
       (* (guest-ref cell-rtc-date-time second dt) 1000000)
       (guest-ref cell-rtc-date-time microsecond dt))))

(defun rtc-set-tick (dt tick)
  "write TICK at DT as a CellRtcDateTime"
  (declare (type (unsigned-byte 32) dt) (type (unsigned-byte 64) tick))
  (let* ((days (floor tick rtc-usec-per-day))
         (us (mod tick rtc-usec-per-day))
         (ymd (days-to-civil days +civil-epoch-0001+)))
    (declare (type (signed-byte 64) ymd))
    (guest-set cell-rtc-date-time year dt (civil-year ymd))
    (guest-set cell-rtc-date-time month dt (civil-month ymd))
    (guest-set cell-rtc-date-time day dt (civil-day ymd))
    (guest-set cell-rtc-date-time hour dt (floor us 3600000000))
    (guest-set cell-rtc-date-time minute dt (mod (floor us 60000000) 60))
    (guest-set cell-rtc-date-time second dt (mod (floor us 1000000) 60))
    (guest-set cell-rtc-date-time microsecond dt (mod us 1000000))))

(defun rtc-now ()
  "the current tick, UTC"
  (+ rtc-unix-epoch *clock-epoch* (clock-now)))

(defhle "cellRtc" "cellRtcGetCurrentClock" ((clock u32) (time-zone s32))
  (cond ((= clock 0) cell_rtc_error_invalid_pointer)
        (t (rtc-set-tick clock (+ (rtc-now) (* time-zone 60000000))) cell_ok)))

(defhle "cellRtc" "cellRtcGetCurrentClockLocalTime" ((clock u32))
  (cond ((= clock 0) cell_rtc_error_invalid_pointer)
        (t (rtc-set-tick clock (+ (rtc-now) (* (lv2-total-tz-minutes) 60000000))) cell_ok)))

(defhle "cellRtc" "cellRtcGetTick" ((time u32) (tick u32))
  (cond ((or (= time 0) (= tick 0)) cell_rtc_error_invalid_pointer)
        ((let ((y (guest-ref cell-rtc-date-time year time))) (or (= y 0) (>= y 10000)))
         cell_rtc_error_invalid_value)
        (t (mem-write 64 tick (rtc-date-tick time)) cell_ok)))

(defhle "cellRtc" "cellRtcSetTick" ((time u32) (tick u32))
  (cond ((or (= time 0) (= tick 0)) cell_rtc_error_invalid_pointer)
        (t (rtc-set-tick time (mem-read 64 tick)) cell_ok)))

(defhle "cellRtc" "cellRtcSetTime_t" ((time u32) (t-time u64))
  (cond ((= time 0) cell_rtc_error_invalid_pointer)
        (t (rtc-set-tick time (wrap 64 (+ (* t-time 1000000) rtc-unix-epoch))) cell_ok)))

(defhle "cellRtc" "cellRtcGetTime_t" ((time u32) (t-time u32))
  (cond ((or (= time 0) (= t-time 0)) cell_rtc_error_invalid_pointer)
        ((let ((y (guest-ref cell-rtc-date-time year time))) (or (= y 0) (>= y 10000)))
         (mem-write 64 t-time 0)
         cell_rtc_error_invalid_value)
        (t (let ((k (rtc-date-tick time)))
             (cond ((< k rtc-unix-epoch) (mem-write 64 t-time 0) cell_rtc_error_invalid_value)
                   (t (mem-write 64 t-time (floor (- k rtc-unix-epoch) 1000000)) cell_ok))))))

(defhle "cellRtc" "cellRtcGetDayOfWeek" ((year s32) (month s32) (day s32))
  ;; 0 Sunday .. 6 Saturday; 0001-01-01 was a Monday
  (if (or (< year 1) (< month 1) (> month 12) (< day 1))
      (progn (lib:say 1 "cellRtc: no weekday for " (dec year) "-" (dec month) "-" (dec day) ": 0 (Sunday) given")
             0)
      (mod (+ (civil-to-days year month day +civil-epoch-0001+) 1) 7)))


;; the current tick, UTC, as RPCS3's Modules/cellRtc.cpp has it: an address the guest cannot
;; write is refused (here the null one)
(defhle "cellRtc" "cellRtcGetCurrentTick" ((tick u32))
  (cond ((= tick 0) cell_rtc_error_invalid_pointer)
        (t (mem-write 64 tick (rtc-now)) cell_ok)))

;; Additional cellRtc & cellRtcAlarm functions ([RPCS3] Modules/cellRtc.cpp,
;; cellRtc.h, [CHONKYPS3], facts only).
(defconstant cell_rtc_error_not_initialized #x80010601)
(defconstant cell_rtc_error_invalid_arg #x80010604)
(defconstant cell_rtc_error_invalid_year #x80010621)
(defconstant cell_rtc_error_invalid_month #x80010622)
(defconstant cell_rtc_error_invalid_day #x80010623)
(defconstant cell_rtc_error_invalid_hour #x80010624)
(defconstant cell_rtc_error_invalid_minute #x80010625)
(defconstant cell_rtc_error_invalid_second #x80010626)
(defconstant cell_rtc_error_invalid_microsecond #x80010627)
(defconstant rtc-win32-epoch 50491123200000000) ; 1601-01-01 00:00:00 in ticks
(defconstant rtc-ps3-epoch 63082281600000000)   ; 2000-01-01 00:00:00 in ticks (730119 * 86400s)

(declaim (type (unsigned-byte 8) *rtc-said*))
(defparameter *rtc-said* 0)

(defun rtc-reset ()
  (setq *rtc-said* 0)
  nil)

(defun rtc-leap-p (year)
  (declare (type (signed-byte 32) year))
  (and (= (mod year 4) 0) (or (/= (mod year 100) 0) (= (mod year 400) 0))))

(defun rtc-days-in-month (year month)
  (declare (type (signed-byte 32) year month))
  (case month
    ((1 3 5 7 8 10 12) 31)
    ((4 6 9 11) 30)
    (2 (if (rtc-leap-p year) 29 28))
    (otherwise 0)))

(defhle "cellRtc" "cellRtcGetTickResolution" ()
  (:returns u32)
  1000000)

(defhle "cellRtc" "cellRtcIsLeapYear" ((year s32))
  (if (or (< year 1) (> year 9999))
      cell_rtc_error_invalid_value
      (if (rtc-leap-p year) 1 0)))

(defhle "cellRtc" "cellRtcGetDaysInMonth" ((year s32) (month s32))
  (cond ((or (< year 1) (> year 9999)) cell_rtc_error_invalid_value)
        ((or (< month 1) (> month 12)) cell_rtc_error_invalid_value)
        (t (rtc-days-in-month year month))))

(defhle "cellRtc" "cellRtcCheckValid" ((dt u32))
  (when (= dt 0) (return-from hle cell_rtc_error_invalid_pointer))
  (let ((y (guest-ref cell-rtc-date-time year dt))
        (mo (guest-ref cell-rtc-date-time month dt))
        (d (guest-ref cell-rtc-date-time day dt))
        (h (guest-ref cell-rtc-date-time hour dt))
        (mi (guest-ref cell-rtc-date-time minute dt))
        (s (guest-ref cell-rtc-date-time second dt))
        (us (guest-ref cell-rtc-date-time microsecond dt)))
    (cond ((or (< y 1) (> y 9999)) cell_rtc_error_invalid_year)
          ((or (< mo 1) (> mo 12)) cell_rtc_error_invalid_month)
          ((or (< d 1) (> d (rtc-days-in-month y mo))) cell_rtc_error_invalid_day)
          ((>= h 24) cell_rtc_error_invalid_hour)
          ((>= mi 60) cell_rtc_error_invalid_minute)
          ((>= s 60) cell_rtc_error_invalid_second)
          ((>= us 1000000) cell_rtc_error_invalid_microsecond)
          (t cell_ok))))

(defhle "cellRtc" "cellRtcCompareTick" ((t0 u32) (t1 u32))
  (cond ((or (= t0 0) (= t1 0)) cell_rtc_error_invalid_pointer)
        (t (let ((a (mem-read 64 t0)) (b (mem-read 64 t1)))
             (cond ((< a b) -1) ((> a b) 1) (t 0))))))

(defun rtc-add-delta (dst src delta)
  (declare (type (unsigned-byte 32) dst src) (type (signed-byte 64) delta))
  (if (or (= dst 0) (= src 0))
      cell_rtc_error_invalid_pointer
      (progn (mem-write 64 dst (wrap 64 (+ (mem-read 64 src) delta))) cell_ok)))

(defhle "cellRtc" "cellRtcTickAddTicks" ((dst u32) (src u32) (n s64))
  (rtc-add-delta dst src n))
(defhle "cellRtc" "cellRtcTickAddMicroseconds" ((dst u32) (src u32) (n s64))
  (rtc-add-delta dst src n))
(defhle "cellRtc" "cellRtcTickAddSeconds" ((dst u32) (src u32) (n s64))
  (rtc-add-delta dst src (sext 64 (wrap 64 (* n 1000000)))))
(defhle "cellRtc" "cellRtcTickAddMinutes" ((dst u32) (src u32) (n s64))
  (rtc-add-delta dst src (sext 64 (wrap 64 (* n 60000000)))))
(defhle "cellRtc" "cellRtcTickAddHours" ((dst u32) (src u32) (n s32))
  (rtc-add-delta dst src (sext 64 (wrap 64 (* n 3600000000)))))
(defhle "cellRtc" "cellRtcTickAddDays" ((dst u32) (src u32) (n s32))
  (rtc-add-delta dst src (sext 64 (wrap 64 (* n rtc-usec-per-day)))))
(defhle "cellRtc" "cellRtcTickAddWeeks" ((dst u32) (src u32) (n s32))
  (rtc-add-delta dst src (sext 64 (wrap 64 (* (wrap 64 (* n 7)) rtc-usec-per-day)))))

(defun rtc-add-ym (dst src add-months)
  (declare (type (unsigned-byte 32) dst src) (type (signed-byte 64) add-months))
  (when (or (= dst 0) (= src 0)) (return-from rtc-add-ym cell_rtc_error_invalid_pointer))
  (let* ((tick (mem-read 64 src))
         (days (floor tick rtc-usec-per-day))
         (us (mod tick rtc-usec-per-day))
         (ymd (days-to-civil days +civil-epoch-0001+))
         (y (civil-year ymd))
         (m (civil-month ymd))
         (d (civil-day ymd))
         (tot (+ (* (- y 1) 12) (- m 1) add-months)))
    (declare (type (unsigned-byte 64) tick days us) (type (signed-byte 64) ymd tot)
             (type (signed-byte 32) y m d))
    (when (or (< tot 0) (> tot 119999)) (return-from rtc-add-ym cell_rtc_error_invalid_value))
    (let* ((ny (+ (floor tot 12) 1))
           (nm (+ (mod tot 12) 1))
           (nd (min d (rtc-days-in-month ny nm))))
      (declare (type (signed-byte 32) ny nm nd))
      (when (> ny 9999) (return-from rtc-add-ym cell_rtc_error_invalid_value))
      (mem-write 64 dst (wrap 64 (+ (* (civil-to-days ny nm nd +civil-epoch-0001+) rtc-usec-per-day) us)))
      cell_ok)))

(defhle "cellRtc" "cellRtcTickAddMonths" ((dst u32) (src u32) (n s32))
  (rtc-add-ym dst src n))

(defhle "cellRtc" "cellRtcTickAddYears" ((dst u32) (src u32) (n s32))
  (rtc-add-ym dst src (sext 64 (wrap 64 (* n 12)))))

(defhle "cellRtc" "cellRtcConvertUtcToLocalTime" ((utc u32) (local u32))
  (rtc-add-delta local utc (sext 64 (wrap 64 (* (wrap 64 (lv2-total-tz-minutes)) 60000000)))))

(defhle "cellRtc" "cellRtcConvertLocalTimeToUtc" ((local u32) (utc u32))
  (rtc-add-delta utc local (sext 64 (wrap 64 (- 0 (wrap 64 (* (wrap 64 (lv2-total-tz-minutes)) 60000000)))))))

(defhle "cellRtc" "cellRtcGetCurrentSecureTick" ((tick u32))
  (if (= tick 0) cell_rtc_error_invalid_pointer (progn (mem-write 64 tick (rtc-now)) cell_ok)))

(defhle "cellRtc" "cellRtcGetSystemTime" ((dt u32) (t-time u32))
  (cond ((or (= dt 0) (= t-time 0)) cell_rtc_error_invalid_pointer)
        ((let ((y (guest-ref cell-rtc-date-time year dt))) (or (= y 0) (>= y 10000)))
         (mem-write 64 t-time 0)
         cell_rtc_error_invalid_value)
        (t (let ((k (rtc-date-tick dt)))
             (cond ((< k rtc-ps3-epoch) (mem-write 64 t-time 0) cell_rtc_error_invalid_value)
                   (t (mem-write 64 t-time (floor (- k rtc-ps3-epoch) 1000000)) cell_ok))))))

(defhle "cellRtc" "cellRtcSetSystemTime" ((dt u32) (t-time u64))
  (cond ((= dt 0) cell_rtc_error_invalid_pointer)
        (t (rtc-set-tick dt (wrap 64 (+ (wrap 64 (* t-time 1000000)) rtc-ps3-epoch))) cell_ok)))

(defhle "cellRtc" "cellRtcSetCurrentTick" ((tick u32))
  (cond ((= tick 0) cell_rtc_error_invalid_pointer)
        (t (unless (logbitp 0 *rtc-said*)
             (setq *rtc-said* (logior *rtc-said* 1))
             (lib:say 0 "lv2: cellRtcSetCurrentTick: virtual clock is not modified (answered CELL_OK)"))
           cell_ok)))

(defhle "cellRtc" "cellRtcSetCurrentSecureTick" ((tick u32))
  (cond ((= tick 0) cell_rtc_error_invalid_pointer)
        (t (unless (logbitp 1 *rtc-said*)
             (setq *rtc-said* (logior *rtc-said* 2))
             (lib:say 0 "lv2: cellRtcSetCurrentSecureTick: virtual clock is not modified (answered CELL_OK)"))
           cell_ok)))

(defhle "cellRtc" "cellRtcSetConf" ((a1 u32) (a2 u32) (tz s32) (st s32))
  (declare (ignorable a1 a2))
  (setq *lv2-timezone* tz *lv2-summertime* st *lv2-tz-set* 1)
  cell_ok)

(defhle "cellRtc" "cellRtcGetDosTime" ((dt u32) (dos u32))
  (when (or (= dt 0) (= dos 0)) (return-from hle cell_rtc_error_invalid_pointer))
  (let ((y (guest-ref cell-rtc-date-time year dt))
        (mo (guest-ref cell-rtc-date-time month dt))
        (d (guest-ref cell-rtc-date-time day dt))
        (h (guest-ref cell-rtc-date-time hour dt))
        (mi (guest-ref cell-rtc-date-time minute dt))
        (s (guest-ref cell-rtc-date-time second dt)))
    (cond ((or (< y 1980) (> y 2107)) (mem-write 32 dos 0) cell_rtc_error_invalid_value)
          (t (mem-write 32 dos (logior (ash (- y 1980) 25) (ash mo 21) (ash d 16)
                                       (ash h 11) (ash mi 5) (ash s -1)))
             cell_ok))))

(defhle "cellRtc" "cellRtcSetDosTime" ((dt u32) (dos u32))
  (when (= dt 0) (return-from hle cell_rtc_error_invalid_pointer))
  (guest-set cell-rtc-date-time year dt (+ 1980 (ldb (byte 7 25) dos)))
  (guest-set cell-rtc-date-time month dt (ldb (byte 4 21) dos))
  (guest-set cell-rtc-date-time day dt (ldb (byte 5 16) dos))
  (guest-set cell-rtc-date-time hour dt (ldb (byte 5 11) dos))
  (guest-set cell-rtc-date-time minute dt (ldb (byte 6 5) dos))
  (guest-set cell-rtc-date-time second dt (* 2 (ldb (byte 5 0) dos)))
  (guest-set cell-rtc-date-time microsecond dt 0)
  cell_ok)

(defhle "cellRtc" "cellRtcGetWin32FileTime" ((dt u32) (ft u32))
  (when (or (= dt 0) (= ft 0)) (return-from hle cell_rtc_error_invalid_pointer))
  (let ((k (rtc-date-tick dt)))
    (if (< k rtc-win32-epoch)
        (progn (mem-write 64 ft 0) cell_rtc_error_invalid_value)
        (progn (mem-write 64 ft (wrap 64 (* (- k rtc-win32-epoch) 10))) cell_ok))))

(defhle "cellRtc" "cellRtcSetWin32FileTime" ((dt u32) (ft u64))
  (when (= dt 0) (return-from hle cell_rtc_error_invalid_pointer))
  (rtc-set-tick dt (wrap 64 (+ rtc-win32-epoch (floor ft 10))))
  cell_ok)

(defun rtc-put-dec (ea off val width)
  (declare (type (unsigned-byte 32) ea off val width))
  (let ((v val))
    (declare (type (unsigned-byte 32) v))
    (dotimes (i width)
      (mem-write 8 (+ ea off (- width 1 i)) (+ 48 (mod v 10)))
      (setq v (floor v 10))))
  (+ off width))

(defun rtc-put-3ch (ea off c0 c1 c2)
  (declare (type (unsigned-byte 32) ea off) (type (unsigned-byte 8) c0 c1 c2))
  (mem-write 8 (+ ea off) c0)
  (mem-write 8 (+ ea off 1) c1)
  (mem-write 8 (+ ea off 2) c2)
  (+ off 3))

(defun rtc-put-wday (ea off wd)
  "3-letter English weekday name (0 = Sun .. 6 = Sat)"
  (declare (type (unsigned-byte 32) ea off wd))
  (case wd
    (0 (rtc-put-3ch ea off 83 117 110)) ; Sun
    (1 (rtc-put-3ch ea off 77 111 110)) ; Mon
    (2 (rtc-put-3ch ea off 84 117 101)) ; Tue
    (3 (rtc-put-3ch ea off 87 101 100)) ; Wed
    (4 (rtc-put-3ch ea off 84 104 117)) ; Thu
    (5 (rtc-put-3ch ea off 70 114 105)) ; Fri
    (t (rtc-put-3ch ea off 83 97 116)))) ; Sat

(defun rtc-put-month (ea off mo)
  "3-letter English month name (1 = Jan .. 12 = Dec)"
  (declare (type (unsigned-byte 32) ea off mo))
  (case mo
    (1  (rtc-put-3ch ea off 74 97 110))  ; Jan
    (2  (rtc-put-3ch ea off 70 101 98))  ; Feb
    (3  (rtc-put-3ch ea off 77 97 114))  ; Mar
    (4  (rtc-put-3ch ea off 65 112 114)) ; Apr
    (5  (rtc-put-3ch ea off 77 97 121))  ; May
    (6  (rtc-put-3ch ea off 74 117 110)) ; Jun
    (7  (rtc-put-3ch ea off 74 117 108)) ; Jul
    (8  (rtc-put-3ch ea off 65 117 103)) ; Aug
    (9  (rtc-put-3ch ea off 83 101 112)) ; Sep
    (10 (rtc-put-3ch ea off 79 99 116))  ; Oct
    (11 (rtc-put-3ch ea off 78 111 118)) ; Nov
    (t  (rtc-put-3ch ea off 68 101 99)))) ; Dec

(defun rtc-format-rfc3339 (buf tick tz-min)
  (declare (type (unsigned-byte 32) buf) (type (unsigned-byte 64) tick) (type (signed-byte 32) tz-min))
  (let* ((adj (wrap 64 (+ tick (sext 64 (wrap 64 (* tz-min 60000000))))))
         (days (floor adj rtc-usec-per-day))
         (us (mod adj rtc-usec-per-day))
         (ymd (days-to-civil days +civil-epoch-0001+))
         (p 0))
    (declare (type (unsigned-byte 64) adj days us) (type (signed-byte 64) ymd) (type (unsigned-byte 32) p))
    (setq p (rtc-put-dec buf p (civil-year ymd) 4))
    (mem-write 8 (+ buf p) 45) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (civil-month ymd) 2))
    (mem-write 8 (+ buf p) 45) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (civil-day ymd) 2))
    (mem-write 8 (+ buf p) 84) (setq p (+ p 1)) ; T
    (setq p (rtc-put-dec buf p (floor us 3600000000) 2))
    (mem-write 8 (+ buf p) 58) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (mod (floor us 60000000) 60) 2))
    (mem-write 8 (+ buf p) 58) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (mod (floor us 1000000) 60) 2))
    (mem-write 8 (+ buf p) 46) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (floor (mod us 1000000) 10000) 2))
    (if (= tz-min 0)
        (progn (mem-write 8 (+ buf p) 90) (setq p (+ p 1))) ; Z
        (let ((az (if (< tz-min 0) (wrap 32 (- 0 tz-min)) (wrap 32 tz-min))))
          (declare (type (unsigned-byte 32) az))
          (mem-write 8 (+ buf p) (if (< tz-min 0) 45 43)) (setq p (+ p 1))
          (setq p (rtc-put-dec buf p (floor az 60) 2))
          (mem-write 8 (+ buf p) 58) (setq p (+ p 1))
          (setq p (rtc-put-dec buf p (mod az 60) 2))))
    (mem-write 8 (+ buf p) 0)
    cell_ok))

(defun rtc-format-rfc2822 (buf tick tz-min)
  "format TICK + TZ-MIN as RFC 2822: 'Day, DD Mon YYYY HH:MM:SS +HHMM'"
  (declare (type (unsigned-byte 32) buf) (type (unsigned-byte 64) tick) (type (signed-byte 32) tz-min))
  (let* ((adj (wrap 64 (+ tick (sext 64 (wrap 64 (* tz-min 60000000))))))
         (days (floor adj rtc-usec-per-day))
         (us (mod adj rtc-usec-per-day))
         (ymd (days-to-civil days +civil-epoch-0001+))
         (wd (ldb (byte 32 0) (mod (+ days 1) 7)))
         (az (if (< tz-min 0) (wrap 32 (- 0 tz-min)) (wrap 32 tz-min)))
         (p 0))
    (declare (type (unsigned-byte 64) adj days us) (type (signed-byte 64) ymd)
             (type (unsigned-byte 32) wd az p))
    (setq p (rtc-put-wday buf p wd))
    (mem-write 8 (+ buf p) 44) (setq p (+ p 1)) ; ,
    (mem-write 8 (+ buf p) 32) (setq p (+ p 1)) ; space
    (setq p (rtc-put-dec buf p (civil-day ymd) 2))
    (mem-write 8 (+ buf p) 32) (setq p (+ p 1))
    (setq p (rtc-put-month buf p (civil-month ymd)))
    (mem-write 8 (+ buf p) 32) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (civil-year ymd) 4))
    (mem-write 8 (+ buf p) 32) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (floor us 3600000000) 2))
    (mem-write 8 (+ buf p) 58) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (mod (floor us 60000000) 60) 2))
    (mem-write 8 (+ buf p) 58) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (mod (floor us 1000000) 60) 2))
    (mem-write 8 (+ buf p) 32) (setq p (+ p 1))
    (mem-write 8 (+ buf p) (if (< tz-min 0) 45 43)) (setq p (+ p 1))
    (setq p (rtc-put-dec buf p (floor az 60) 2))
    (setq p (rtc-put-dec buf p (mod az 60) 2))
    (mem-write 8 (+ buf p) 0)
    cell_ok))

(defhle "cellRtc" "cellRtcFormatRfc3339" ((buf u32) (tick u32) (tz s32))
  (if (or (= buf 0) (= tick 0))
      cell_rtc_error_invalid_pointer
      (rtc-format-rfc3339 buf (mem-read 64 tick) tz)))

(defhle "cellRtc" "cellRtcFormatRfc3339LocalTime" ((buf u32) (tick u32))
  (if (or (= buf 0) (= tick 0))
      cell_rtc_error_invalid_pointer
      (rtc-format-rfc3339 buf (mem-read 64 tick) (lv2-total-tz-minutes))))

(defhle "cellRtc" "cellRtcFormatRfc2822" ((buf u32) (tick u32) (tz s32))
  (if (or (= buf 0) (= tick 0))
      cell_rtc_error_invalid_pointer
      (rtc-format-rfc2822 buf (mem-read 64 tick) tz)))

(defhle "cellRtc" "cellRtcFormatRfc2822LocalTime" ((buf u32) (tick u32))
  (if (or (= buf 0) (= tick 0))
      cell_rtc_error_invalid_pointer
      (rtc-format-rfc2822 buf (mem-read 64 tick) (lv2-total-tz-minutes))))

;; cellRtcAlarm: no wake alarms scheduled ([RPCS3] Modules/cellRtcAlarm.cpp, facts only).
(defhle "cellRtcAlarm" "cellRtcAlarmRegister" ((id u32) (param u32))
  (cond ((or (= id 0) (= param 0)) cell_rtc_error_invalid_pointer)
        (t (unless (logbitp 2 *rtc-said*)
             (setq *rtc-said* (logior *rtc-said* 4))
             (lib:say 0 "lv2: cellRtcAlarmRegister: wake alarms are not scheduled (answered CELL_OK)"))
           (mem-write 32 id 1)
           cell_ok)))
(defun rtc-say-alarm ()
  (unless (logbitp 3 *rtc-said*)
    (setq *rtc-said* (logior *rtc-said* 8))
    (lib:say 0 "lv2: cellRtcAlarm: wake alarms are not scheduled (answered CELL_OK)")))

(defhle "cellRtcAlarm" "cellRtcAlarmUnregister" ((id u32))
  (declare (ignorable id)) (rtc-say-alarm) cell_ok)
(defhle "cellRtcAlarm" "cellRtcAlarmGetStatus" ((id u32) (status u32))
  (declare (ignorable id))
  (if (= status 0) cell_rtc_error_invalid_pointer (progn (mem-write 32 status 0) cell_ok)))
(defhle "cellRtcAlarm" "cellRtcAlarmStopRunning" ((id u32))
  (declare (ignorable id)) (rtc-say-alarm) cell_ok)
(defhle "cellRtcAlarm" "cellRtcAlarmNotification" ((id u32))
  (declare (ignorable id)) (rtc-say-alarm) cell_ok)
