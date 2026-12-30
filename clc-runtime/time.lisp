;;; -*- mode: lisp; -*-
;;; Time: universal time, internal time, SLEEP, and TIME's report.

(in-package "DJOS-SYSTEM")

;;; ---- time (CLHS 25.1.4): the CMOS real-time clock (taken as UTC) and the time-stamp counter

(defconstant internal-time-units-per-second 1000
  "Scale factor for converting internal clock counts to seconds.")

(defun leap-year? (year)
  "Return true if YEAR is a Gregorian leap year."
  (and (zerop (mod year 4)) (or (not (zerop (mod year 100))) (zerop (mod year 400)))))

(defun days-before-year (year)
  "Count days from 1 January 1900 to the start of YEAR."
  ;; days from 1900-01-01 to YEAR-01-01
  (let ((y (- year 1)))
    (- (+ (* 365 (- year 1900)) (floor y 4) (- (floor y 100)) (floor y 400))
       (+ (floor 1899 4) (- (floor 1899 100)) (floor 1899 400)))))

(defun days-before-month (month year)
  "Count days from the start of YEAR to the first day of MONTH, accounting for leap years."
  (+ (svref #(0 31 59 90 120 151 181 212 243 273 304 334) (- month 1))
     (if (and (> month 2) (leap-year? year)) 1 0)))

(defun encode-universal-time (second minute hour date month year &optional time-zone)
  "Convert a calendar time to seconds since 1900 UTC.  TIME-ZONE is hours west of UTC, default
zero; a two-digit year is taken within 50 years of the current year."
  (let* ((year (if (< year 100)
                   ;; the year within 50 years of the current one
                   (let* ((current (nth-value 5 (decode-universal-time (get-universal-time) 0)))
                          (candidate (+ year (* 100 (floor current 100)))))
                     (cond ((> (- candidate current) 50) (- candidate 100))
                           ((> (- current candidate) 50) (+ candidate 100))
                           (t candidate)))
                   year))
         (zone (or time-zone 0))
         (days (+ (days-before-year year) (days-before-month month year) (- date 1))))
    (+ (* days 86400) (* hour 3600) (* minute 60) second (rational (* zone 3600)))))

(defun decode-universal-time (universal-time &optional time-zone)
  "Return second, minute, hour, date, month, year, weekday (Monday is zero), NIL for daylight
saving and the zone in hours west of UTC (default zero)."
  (let* ((zone (or time-zone 0))
         (local (- universal-time (rational (* zone 3600)))))
    (multiple-value-bind (days seconds) (floor local 86400)
      (let ((year 1900))
        (do () (nil)
          (let ((length (if (leap-year? year) 366 365)))
            (if (< days length) (return) (setq days (- days length) year (+ year 1)))))
        (let ((month 1))
          (do () ((or (= month 12) (< days (days-before-month (+ month 1) year))))
            (setq month (+ month 1)))
          (multiple-value-bind (hour rest) (floor seconds 3600)
            (multiple-value-bind (minute second) (floor rest 60)
              (values second minute hour (+ 1 (- days (days-before-month month year))) month year
                      (mod (+ (floor local 86400) 0) 7) nil zone))))))))

(defun bcd (byte binary)
  "Decode a packed decimal RTC byte, or return BYTE unchanged in binary mode."
  (if binary byte (+ (* 10 (ash byte -4)) (logand byte 15))))

(defun read-cmos (register)
  "The byte in REGISTER of the CMOS clock.  It is selected through one port and read through another, so under the
kernel lock: another CPU selecting a register in between would give this one the wrong field."
  (%with-kernel-lock (%cmos-read register)))

(defun read-rtc ()
  "Wait for two matching CMOS readings and return second, minute, hour, date, month and year,
assuming the century starts in 2000."
  (flet ((read-once ()
           (do () ((zerop (logand (read-cmos #x0A) #x80))))
           (let* ((status (read-cmos #x0B)) (binary (logbitp 2 status)) (hour (read-cmos 4)))
             (list (bcd (read-cmos 0) binary) (bcd (read-cmos 2) binary)
                   (let ((h (bcd (logand hour #x7F) binary)))
                     (if (or (logbitp 1 status) (not (logbitp 7 hour))) h (+ 12 (mod h 12))))
                   (bcd (read-cmos 7) binary) (bcd (read-cmos 8) binary)
                   (+ 2000 (bcd (read-cmos 9) binary))))))
    (do () (nil)
      (let ((a (read-once)) (b (read-once)))
        (when (equal a b) (return (values-list a)))))))

(defun get-universal-time ()
  "Return seconds since 1 January 1900 UTC, taking the CMOS clock as UTC."
  (multiple-value-bind (second minute hour date month year) (read-rtc)
    (encode-universal-time second minute hour date month year 0)))

(defun get-decoded-time ()
  "Return the current UTC calendar fields as nine values like DECODE-UNIVERSAL-TIME."
  (decode-universal-time (get-universal-time)))

(defvar *tsc-origin* nil "Reading of READ-TSC at internal time zero, or NIL before calibration.")
(defvar *tsc-per-second* nil
  "Calibrated READ-TSC units per second (one quarter of the hardware counter frequency).")

(defun calibrate-tsc ()
  "Set the internal time origin and counter rate using kernel calibration or one RTC second."
  ;; the kernel's calibration (PIT or Hyper-V) when it has one, otherwise the time-stamp counts
  ;; over one second of the real-time clock
  (let ((per-ms (interrupt-field #.(djos-constants:interrupt-offset :tsc-per-ms))))
    (when (plusp per-ms)
      (return-from calibrate-tsc
        ;; READ-TSC counts a quarter of the time-stamp counter, to stay a fixnum
        (setq *tsc-per-second* (* per-ms 250) *tsc-origin* (read-tsc)))))
  (flet ((next-second ()
           (let ((s (read-rtc)))
             (do () ((not (eql (read-rtc) s)) (read-tsc))))))
    (let* ((a (next-second)) (b (next-second)))
      (setq *tsc-per-second* (max 1 (- b a)) *tsc-origin* b))))

(defun get-internal-real-time ()
  "Return elapsed milliseconds since counter calibration, calibrating on first use."
  (unless *tsc-per-second* (calibrate-tsc))
  (values (floor (* (- (read-tsc) *tsc-origin*) internal-time-units-per-second) *tsc-per-second*)))

(defun get-internal-run-time ()
  "Return internal real time in lieu of a separate CPU time measurement."
  (get-internal-real-time))

(defun sleep (seconds)
  "Wait for SECONDS of real time, polling if there is no scheduler, then return NIL."
  (unless (and (realp seconds) (>= seconds 0)) (error 'type-error :datum seconds :expected-type '(real 0)))
  (let ((end (+ (get-internal-real-time) (ceiling (* seconds internal-time-units-per-second)))))
    ;; the thread blocks (D47): on the word of vector 0, which never counts, for at most 10 ticks at
    ;; a time, since ticks only approximate real time (under TCG QEMU drops some); without a
    ;; scheduler %WAIT-WORD returns at once and this polls
    (let ((word (interrupt-counter-address 0)))
      (do () (nil)
        (let ((left (- end (get-internal-real-time))))
          (when (<= left 0) (return nil))
          (%wait-word word (%mem-ref32 word)
                      (max 1 (min 10 (floor (* left 1000) internal-time-units-per-second)))))))))

(defun time-thunk (thunk)
  "Call THUNK, report elapsed time and collections to *TRACE-OUTPUT*, and return all its values."
  (let* ((start (get-internal-real-time))
         (gcs (gc-count-or-zero))
         (values (multiple-value-list (funcall thunk)))
         (elapsed (- (get-internal-real-time) start)))
    (format *trace-output* "~&Evaluation took:~%  ~,3F seconds of real time~%  ~D garbage collections~%"
            (/ elapsed internal-time-units-per-second) (- (gc-count-or-zero) gcs))
    (values-list values)))

(defun gc-count-or-zero ()
  "Return the collection count, or zero if GC-COUNT is not yet available."
  (if (fboundp 'gc-count) (funcall 'gc-count) 0))
