;;; -*- mode: lisp; -*-
;;;; Dates and times of the C runtime and KERNEL32 (D150; split from win32-crt.lisp).

(in-package "DJOS-SYSTEM")

;;; ---- dates and times

(defparameter +w-days+ '("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday") "The days' names, tm_wday's order.")
(defparameter +w-months+ '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December")
  "The months' names.")

(defun w-write-tm (address time)
  "Write the Unix TIME, UTC, as a struct tm at ADDRESS."
  (let ((universal (max 0 (+ time 2208988800))) (b (make-array 36 :element-type '(unsigned-byte 8) :initial-element 0)))
    (multiple-value-bind (second minute hour date month year day) (decode-universal-time universal 0)
      (for-each-from 0 1 (list second minute hour date (1- month) (- year 1900) (mod (1+ day) 7)
                           (floor (- universal (encode-universal-time 0 0 0 1 1 year 0)) 86400) 0)
        (lambda (k v) (put-u32 b (* 4 k) v)))
      (w-write address b)
      address)))
(defun w-read-tm (address)
  "The nine ints of the struct tm at ADDRESS."
  (map-range 0 9 (lambda (k) (w-s32 (w-u32 (+ address (* 4 k)))))))
(define-win32 w-gmtime ("ucrtbase.dll" "_gmtime64") (address) "A time as a struct tm, UTC." (w-write-tm (w-tm-address) (w-s64 (w-u64 address))))
(define-win32 w-localtime-s ("ucrtbase.dll" "_localtime64_s" "_gmtime64_s") (result address) "A time as the caller's struct tm; local time is UTC."
  (w-write-tm result (w-s64 (w-u64 address))) 0)
(define-win32 w-mktime ("ucrtbase.dll" "_mktime64" "_mkgmtime64" "mktime") (address) "A struct tm's time; its fields are put in range."
  (destructuring-bind (second minute hour date month year &rest others) (w-read-tm address)
    (declare (ignore others))
    (multiple-value-bind (years month) (floor month 12)
      (let ((time (+ (encode-universal-time 0 0 0 1 (1+ month) (max 1900 (+ 1900 year years)) 0) (* 86400 (1- date)) (* 3600 hour) (* 60 minute)
                     second -2208988800)))
        (w-write-tm address time)
        time))))
(define-win32 w-difftime ("ucrtbase.dll" :double "_difftime64" "difftime") (later earlier) "The seconds between two times." (w-bits-of-double (- (w-s64 later) (w-s64 earlier))))
(define-win32 w-clock ("ucrtbase.dll" "clock") () "Milliseconds since DJOS started." (floor (* (get-internal-real-time) 1000) internal-time-units-per-second))
(defun w-time-text (tm)
  "asctime's text of a struct tm's ints."
  (destructuring-bind (second minute hour date month year day &rest others) tm
    (declare (ignore others))
    (format nil "~A ~A ~2D ~2,'0D:~2,'0D:~2,'0D ~D~%" (subseq (nth day +w-days+) 0 3) (subseq (nth month +w-months+) 0 3) date hour minute second (+ 1900 year))))
(define-win32 w-asctime ("ucrtbase.dll" "asctime") (address) "A struct tm in words."
  (w-put-cstring (w-cached :asctime (lambda () (w-allocate 32))) (w-octets (w-time-text (w-read-tm address)))) (w-cached :asctime (lambda () 0)))
(define-win32 w-ctime ("ucrtbase.dll" "_ctime64") (address) "A time in words."
  (let ((tm (w-write-tm (w-tm-address) (w-s64 (w-u64 address)))))
    (w-put-cstring (w-cached :asctime (lambda () (w-allocate 32))) (w-octets (w-time-text (w-read-tm tm)))) (w-cached :asctime (lambda () 0))))
(defun w-strftime-text (format tm)
  "strftime's text of FORMAT, in the C locale."
  (destructuring-bind (second minute hour date month year day yday &rest others) tm
    (declare (ignore others))
    (let ((hour12 (1+ (mod (1- hour) 12))) (full (+ 1900 year)))
      (with-output-to-string (out)
        (do ((i 0 (1+ i))) ((>= i (length format)))
          (let ((c (char format i)))
            (if (or (char/= c #\%) (>= (1+ i) (length format)))
                (write-char c out)
                (flet ((two (n) (format out "~2,'0D" n)))
                  (incf i)
                  (when (and (char= (char format i) #\#) (< (1+ i) (length format))) (incf i))
                  (case (char format i)
                    (#\Y (format out "~D" full)) (#\y (two (mod full 100))) (#\C (two (floor full 100))) (#\m (two (1+ month))) (#\d (two date))
                    (#\e (format out "~2D" date)) (#\H (two hour)) (#\I (two hour12)) (#\M (two minute)) (#\S (two second)) (#\j (format out "~3,'0D" (1+ yday)))
                    (#\p (write-string (if (< hour 12) "AM" "PM") out)) (#\a (write-string (nth day +w-days+) out :end 3)) (#\A (write-string (nth day +w-days+) out))
                    ((#\b #\h) (write-string (nth month +w-months+) out :end 3)) (#\B (write-string (nth month +w-months+) out))
                    (#\w (format out "~D" day)) (#\u (format out "~D" (if (= day 0) 7 day)))
                    (#\F (format out "~D-~2,'0D-~2,'0D" full (1+ month) date)) ((#\D #\x) (format out "~2,'0D/~2,'0D/~2,'0D" (1+ month) date (mod full 100)))
                    ((#\T #\X) (format out "~2,'0D:~2,'0D:~2,'0D" hour minute second)) (#\R (format out "~2,'0D:~2,'0D" hour minute))
                    (#\r (format out "~2,'0D:~2,'0D:~2,'0D ~A" hour12 minute second (if (< hour 12) "AM" "PM")))
                    (#\c (write-string (string-right-trim '(#\Newline) (w-time-text tm)) out))
                    (#\z (write-string "+0000" out)) (#\Z (write-string "UTC" out)) (#\n (terpri out)) (#\t (write-char #\Tab out)) (t (write-char (char format i) out)))))))))))
(define-win32-both w-strftime ("ucrtbase.dll" ("strftime") ("wcsftime")) (buffer size (format :text) tm) "A struct tm by a format: its length, zero when it does not fit."
  (let ((s (w-strftime-text format (w-read-tm tm)))) (if (< (length s) size) (progn (w-put-text buffer s wide?) (length s)) 0)))

;; for the C++ library's locales, which have only the C locale's names here: the last argument of _Strftime is _Gettnames's
(define-win32-both w-formatted-time ("ucrtbase.dll" ("_Strftime") ("_Wcsftime")) () "strftime." (if wide? (w-strftime-wide) (w-strftime)))
(define-win32-both w-day-names ("ucrtbase.dll" ("_Getdays") ("_W_Getdays")) () "The days' names, short and long, a colon before each, in a new block."
  (w-new-text (format nil "~{:~A:~A~}" (mapcan (lambda (day) (list (subseq day 0 3) day)) +w-days+)) wide?))
(define-win32-both w-month-names ("ucrtbase.dll" ("_Getmonths") ("_W_Getmonths")) () "The months' names, short and long, a colon before each, in a new block."
  (w-new-text (format nil "~{:~A:~A~}" (mapcan (lambda (month) (list (subseq month 0 3) month)) +w-months+)) wide?))
(define-win32 w-time-names ("ucrtbase.dll" "_Gettnames" "_W_Gettnames") () "A block that stands for the locale's names." (w-allocate 16 t))

(defun w-write-system-time (address filetime)
  "Write the FILETIME as a SYSTEMTIME at ADDRESS; one."
  (multiple-value-bind (seconds ticks) (floor filetime 10000000)
    (multiple-value-bind (second minute hour date month year day) (decode-universal-time (max 0 (- seconds 9435484800)) 0)
      (let ((b (make-array 16 :element-type '(unsigned-byte 8))))
        (for-each-from 0 2 (list year month (mod (1+ day) 7) date hour minute second (floor ticks 10000))
          (lambda (o v) (put-u16 b o v)))
        (w-write address b)
        1))))
(defun w-read-system-time (address)
  "The SYSTEMTIME at ADDRESS, now for zero, as a list: year month day-of-week day hour minute second milliseconds."
  (when (= address 0)
    (multiple-value-bind (second minute hour date month year day) (decode-universal-time (get-universal-time) 0)
      (return-from w-read-system-time (list year month (mod (1+ day) 7) date hour minute second 0))))
  (let ((b (w-read address 16))) (map-range 0 16 (lambda (o) (u16 b o)) 2)))
(define-win32 w-filetime-to-system-time ("kernel32.dll" "FileTimeToSystemTime") (filetime result) "A FILETIME's date and time." (w-write-system-time result (w-u64 filetime)))
(define-win32 w-system-time-to-filetime ("kernel32.dll" "SystemTimeToFileTime") (address result) "A date and time as a FILETIME."
  (destructuring-bind (year month day date hour minute second milliseconds) (w-read-system-time address)
    (declare (ignore day))
    (cond ((not (and (<= 1900 year) (<= 1 month 12) (<= 1 date 31) (< hour 24) (< minute 60) (< second 60))) (w-fail 87))
          (t (w-put-u64 result (+ (* 10000 milliseconds) (w-date-filetime (encode-universal-time second minute hour date month year 0)))) 1))))
(define-win32 w-filetime-to-local ("kernel32.dll" "FileTimeToLocalFileTime" "LocalFileTimeToFileTime") (address result) "Local time is UTC." (w-put-u64 result (w-u64 address)) 1)
(define-win32 w-to-local-time ("kernel32.dll" "SystemTimeToTzSpecificLocalTime" "TzSpecificLocalTimeToSystemTime") (nil address result) "Local time is UTC." (w-write result (w-read address 16)) 1)
(define-win32 w-get-local-time ("kernel32.dll" "GetLocalTime" "GetSystemTime") (result) "The date and time, UTC." (w-write-system-time result (w-filetime)))
(define-win32 w-precise-time ("kernel32.dll" "GetSystemTimePreciseAsFileTime") (result) "Now as a FILETIME, from the realtime clock." (w-put-u64 result (+ (floor (realtime-ns) 100) 116444736000000000)) 0)
(define-win32 w-compare-filetime ("kernel32.dll" "CompareFileTime") (left right) "-1, 0 or 1 as LEFT is earlier, the same or later." (let ((l (w-u64 left)) (r (w-u64 right))) (cond ((< l r) -1) ((= l r) 0) (t 1))))
(define-win32 w-time-zone ("kernel32.dll" "GetTimeZoneInformation" "GetDynamicTimeZoneInformation") (result) "UTC, which has no summer time."
  (w-write result (make-array 172 :element-type '(unsigned-byte 8) :initial-element 0)) (w-put-wstring (+ result 4) "UTC") 0)

(defun w-picture (picture time)
  "The date or time TIME (W-READ-SYSTEM-TIME) by Windows' PICTURE: d dd ddd dddd M MM MMM MMMM yy yyyy h hh H HH m mm s ss t tt, text in ' '."
  (destructuring-bind (year month day date hour minute second milliseconds) time
    (declare (ignore milliseconds))
    (with-output-to-string (out)
      (let ((i 0) (n (length picture)))
        (do () ((>= i n))
          (let* ((c (char picture i)) (end (or (position c picture :start i :test #'char/=) n)) (count (- end i)))
            (flet ((number (v) (format out (if (= count 1) "~D" "~2,'0D") v)))
              (case c
                (#\' (let ((close (or (position #\' picture :start (1+ i)) n)))
                       (write-string (if (= close (1+ i)) "'" (subseq picture (1+ i) close)) out) (setq end (min n (1+ close)))))
                (#\d (cond ((< count 3) (number date)) (t (write-string (nth day +w-days+) out :end (if (= count 3) 3 nil)))))
                (#\M (cond ((< count 3) (number month)) (t (write-string (nth (1- month) +w-months+) out :end (if (= count 3) 3 nil)))))
                (#\y (if (< count 3) (format out "~2,'0D" (mod year 100)) (format out "~4,'0D" year)))
                (#\h (number (1+ (mod (1- hour) 12)))) (#\H (number hour)) (#\m (number minute)) (#\s (number second))
                (#\t (write-string (if (< hour 12) "AM" "PM") out :end (min count 2)))
                (t (write-string picture out :start i :end end))))
            (setq i end)))))))
(defun w-return-counted (string buffer size)
  "Give STRING and its NUL in the wide BUFFER of SIZE: the count with the NUL, which a size of zero asks for."
  (let ((n (1+ (length string))))
    (cond ((= size 0) n) ((> n size) (w-fail 122)) (t (w-put-wstring buffer string) n))))
(define-win32 w-get-date-format ("kernel32.dll" "GetDateFormatW" "GetDateFormatEx") (nil (flags :uint) time (picture :wide) buffer (size :int)) "A date by a picture, M/d/yyyy or a long one."
  (w-return-counted (w-picture (or picture (if (logtest flags 2) "dddd, MMMM d, yyyy" "M/d/yyyy")) (w-read-system-time time)) buffer size))
(define-win32 w-get-time-format ("kernel32.dll" "GetTimeFormatW" "GetTimeFormatEx") (nil (flags :uint) time (picture :wide) buffer (size :int)) "A time by a picture, or h:mm:ss tt."
  (w-return-counted (w-picture (or picture (if (logtest flags 2) "h:mm tt" "h:mm:ss tt")) (w-read-system-time time)) buffer size))
(define-win32 w-get-locale-info ("kernel32.dll" "GetLocaleInfoW" "GetLocaleInfoEx") (nil (kind :uint) buffer (size :int)) "What the English locale says of separators and formats."
  (let ((text (case (logand kind #xFFFF) (#xC ",") (#xE ".") (#xF ",") (#x10 "3;0") (#x11 "2") (#x1D "/") (#x1E ":") (#x1F "M/d/yyyy") (#x20 "dddd, MMMM d, yyyy")
                 (#x21 "0") (#x23 "0") (#x25 "0") (#x28 "AM") (#x29 "PM") (#x59 "en") (#x5A "US") (#x5C "en-US") (#x79 "h:mm tt") (#x1002 "United States")
                 (#x1001 "English") (#x1003 "h:mm:ss tt") (#x1004 "65001") (#xB "65001") (t nil))))
    (cond ((null text) (w-fail 87))
          ((logtest kind #x20000000)      ; LOCALE_RETURN_NUMBER
           (unless (= size 0) (w-put-u32 buffer (or (parse-integer text :junk-allowed t) 0))) 2)
          (t (w-return-counted text buffer size)))))
(define-win32 w-locale-id ("kernel32.dll" "GetUserDefaultLCID" "GetSystemDefaultLCID" "GetThreadLocale" "GetUserDefaultLangID" "GetSystemDefaultLangID" "GetUserDefaultUILanguage" "GetSystemDefaultUILanguage" "LocaleNameToLCID" "SetThreadUILanguage")
    () "U.S. English." #x409)
(define-win32 w-locale-name ("kernel32.dll" "GetUserDefaultLocaleName" "GetSystemDefaultLocaleName") (buffer (size :int)) "U.S. English's name." (w-return-counted "en-US" buffer size))
