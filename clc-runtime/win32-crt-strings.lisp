;;; -*- mode: lisp; -*-
;;;; The C runtime's strings (D150; split from win32-crt.lisp), with KERNEL32's: comparing, copying, searching,
;;;; tokens, and numbers in text.

(in-package "DJOS-SYSTEM")

;;; ---- strings

(defun w-order (left right fold &optional limit)
  "C's comparison of the strings LEFT and RIGHT, LIMIT characters at most, letters' case ignored with FOLD."
  (let ((left (if limit (subseq left 0 (min limit (length left))) left))
        (right (if limit (subseq right 0 (min limit (length right))) right)))
    (cond ((if fold (string-lessp left right) (string< left right)) -1)
          ((if fold (string-equal left right) (string= left right)) 0)
          (t 1))))

(define-win32 w-wcscmp ("ucrtbase.dll" "wcscmp" "wcscoll") ((left :wide) (right :wide)) "Compare wide strings." (w-order left right nil))
(define-win32 w-wcsicmp ("ucrtbase.dll" "_wcsicmp" "_wcsicoll") ((left :wide) (right :wide)) "Compare wide strings in any case."
  (w-order left right t))
(define-win32 w-wcsncmp ("ucrtbase.dll" "wcsncmp") ((left :wide) (right :wide) n) "Compare the starts of wide strings."
  (w-order left right nil n))
(define-win32 w-wcsnicmp ("ucrtbase.dll" "_wcsnicmp") ((left :wide) (right :wide) n) "Compare the starts of wide strings in any case."
  (w-order left right t n))
(define-win32 w-strcoll ("ucrtbase.dll" "strcoll") ((left :narrow) (right :narrow)) "strcmp: the locale is C." (w-order left right nil))
(define-win32 w-lstrcmp ("kernel32.dll" "lstrcmpW") ((left :wide) (right :wide)) "Compare strings, a small letter before its capital."
  (- (w-collate left right nil) 2))
(define-win32 w-lstrcmpi ("kernel32.dll" "lstrcmpiW") ((left :wide) (right :wide)) "Compare strings in any case." (w-order (or left "") (or right "") t))
(define-win32 w-lstrcmp-a ("kernel32.dll" "lstrcmpA") ((left :narrow) (right :narrow)) "Compare narrow strings, a small letter before its capital."
  (- (w-collate left right nil) 2))
(define-win32 w-lstrcmpi-a ("kernel32.dll" "lstrcmpiA") ((left :narrow) (right :narrow)) "Compare narrow strings in any case."
  (w-order (or left "") (or right "") t))

(defun w-collate (left right ignore-case)
  "CompareString's answer, 1, 2 or 3 for less, equal or greater: case counts only between strings that are
the same without it, a small letter first."
  (let ((order (w-order left right t)))
    (+ 2 (if (or (/= order 0) ignore-case) order (- (w-order left right nil))))))
(defun w-counted (address count)
  "The COUNT characters at ADDRESS, a negative count's up to the NUL."
  (if (< count 0) (w-wstring address) (w-read-units address count)))
(define-win32 w-compare-string ("kernel32.dll" "CompareStringW" "CompareStringEx") (nil (flags :uint) left (left-count :int) right (right-count :int))
  "Compare counted strings." (w-collate (w-counted left left-count) (w-counted right right-count) (logtest flags #x10000011)))
(define-win32 w-compare-string-ordinal ("kernel32.dll" "CompareStringOrdinal") (left (left-count :int) right (right-count :int) (fold :int))
  "Compare counted strings by their characters' codes."
  (+ 2 (w-order (w-counted left left-count) (w-counted right right-count) (/= fold 0))))
(define-win32 w-lc-map-string ("kernel32.dll" "LCMapStringW" "LCMapStringEx") (nil (flags :uint) source (count :int) buffer (size :int))
  "A counted string in lower or upper case, or a copy; its length."
  (let* ((s (w-counted-units source count))
         (s (cond ((logtest flags #x200) (string-upcase s)) ((logtest flags #x100) (string-downcase s)) (t s))))
    (cond ((= size 0) (length s))
          ((> (length s) size) (w-fail 122))
          (t (w-write buffer (w-wide-octets s) 0 (* 2 (length s))) (length s)))))

(define-win32 w-wcslen ("ucrtbase.dll" "wcslen") ((s :wide)) "A wide string's length." (length s))
(define-win32 w-lstrlen ("kernel32.dll" "lstrlenW") ((s :wide)) "A wide string's length, zero for a null pointer." (length s))
(define-win32 w-lstrlen-a ("kernel32.dll" "lstrlenA") ((s :narrow)) "A string's length, zero for a null pointer." (length s))
(define-win32-both w-strnlen ("ucrtbase.dll" ("strnlen") ("wcsnlen")) (address n)
  "A string's length, N at most; only N characters are looked at."
  (do ((k 0 (1+ k)))
      ((or (>= k n) (every #'zerop (w-read (+ address (* k (w-unit wide?))) (w-unit wide?)))) k)))
(define-win32 w-wcscpy ("ucrtbase.dll" "wcscpy") (to (s :wide)) "Copy a wide string." (w-put-wstring to s) to)
(define-win32 w-lstrcpy ("kernel32.dll" "lstrcpyW") (to (s :wide)) "Copy a wide string." (w-put-wstring to s) to)
(define-win32 w-wcscat ("ucrtbase.dll" "wcscat") (to (s :wide)) "Append a wide string."
  (w-put-wstring (+ to (* 2 (length (w-wstring to)))) s) to)
(define-win32 w-lstrcat ("kernel32.dll" "lstrcatW") (to (s :wide)) "Append a wide string."
  (w-put-wstring (+ to (* 2 (length (w-wstring to)))) s) to)
(define-win32 w-lstrcpyn ("kernel32.dll" "lstrcpynW") (to (s :wide) (n :int)) "Copy a wide string into N characters."
  (when (> n 0) (w-put-wstring to (subseq s 0 (min (length s) (1- n))))) to)
(define-win32 w-wcsncpy ("ucrtbase.dll" "wcsncpy") (to from n) "Copy N characters of a wide string, padded with NULs."
  (let ((s (w-wstring from)))
    (when (> n 0) (w-write to (w-wide-octets (concatenate 'string (subseq s 0 (min n (length s)))
                                                          (make-string (max 0 (- n (length s))) :initial-element (code-char 0))))
                           0 (* 2 n)))
    to))
(define-win32-both w-strncat ("ucrtbase.dll" ("strncat") ("wcsncat")) (to (s :text) n) "Append N characters at most, and a NUL."
  (w-put-text (+ to (* (w-unit wide?) (length (w-text to wide?)))) (subseq s 0 (min n (length s))) wide?) to)

;; the _s functions: EINVAL or ERANGE and an empty string when it does not fit
(defun w-put-checked (to size string wide?)
  "Write STRING at TO, SIZE characters long: zero, or ERANGE (34) and an empty string there."
  (cond ((< (length string) size) (w-put-text to string wide?) 0)
        (t (when (> size 0) (w-put-text to "" wide?)) (w-errno 34) 34)))
(define-win32-both w-strcpy-s ("ucrtbase.dll" ("strcpy_s") ("wcscpy_s")) (to size (s :text)) "Copy a string that fits."
  (w-put-checked to size s wide?))
(define-win32-both w-strcat-s ("ucrtbase.dll" ("strcat_s") ("wcscat_s")) (to size (s :text)) "Append a string that fits."
  (w-put-checked to size (concatenate 'string (w-text to wide?) s) wide?))
(define-win32-both w-strncpy-s ("ucrtbase.dll" ("strncpy_s") ("wcsncpy_s")) (to size (s :text) n) "Copy N characters at most, cut to fit for _TRUNCATE."
  (let ((truncate (= n #xFFFFFFFFFFFFFFFF)))
    (w-put-checked to size (subseq s 0 (min (length s) (if truncate (max 0 (1- size)) n))) wide?)))
(define-win32 w-memcpy-s ("ucrtbase.dll" "memcpy_s" "memmove_s") (to size from count) "Copy bytes that fit."
  (cond ((> count size) (w-errno 34) 34) (t (when (> count 0) (w-write to (w-read from count))) 0)))
(define-win32 w-wmemcpy ("ucrtbase.dll" "wmemcpy" "wmemmove") (to from count) "Copy wide characters."
  (when (> count 0) (w-write to (w-read from (* 2 count)))) to)

(define-win32 w-wcschr ("ucrtbase.dll" "wcschr") (address (c :uint)) "The first C in a wide string, or zero."
  (let* ((s (w-wstring address)) (p (if (= (logand c #xFFFF) 0) (length s) (position (code-char (logand c #xFFFF)) s))))
    (if p (+ address (* 2 p)) 0)))
(define-win32 w-wcsrchr ("ucrtbase.dll" "wcsrchr") (address (c :uint)) "The last C in a wide string, or zero."
  (let* ((s (w-wstring address)) (p (if (= (logand c #xFFFF) 0) (length s) (position (code-char (logand c #xFFFF)) s :from-end t))))
    (if p (+ address (* 2 p)) 0)))
(define-win32 w-wcsstr ("ucrtbase.dll" "wcsstr") (address (part :wide)) "The first PART in a wide string, or zero."
  (let ((p (search part (w-wstring address)))) (if p (+ address (* 2 p)) 0)))
(define-win32 w-memchr ("ucrtbase.dll" "memchr") (address (c :uint) n) "The first byte C of N, or zero."
  (let ((p (and (> n 0) (position (logand c 255) (w-read address n))))) (if p (+ address p) 0)))
(define-win32-both w-strpbrk ("ucrtbase.dll" ("strpbrk") ("wcspbrk")) (address (set :text)) "The first character of a SET, or zero."
  (let ((p (position-if (lambda (c) (find c set)) (w-text address wide?)))) (if p (+ address (* (w-unit wide?) p)) 0)))
(define-win32-both w-strspn ("ucrtbase.dll" ("strspn") ("wcsspn")) ((s :text) (set :text)) "How many characters of a SET it begins with."
  (or (position-if-not (lambda (c) (find c set)) s) (length s)))
(define-win32 w-wcscspn ("ucrtbase.dll" "wcscspn") ((s :wide) (set :wide)) "How many characters outside a SET it begins with."
  (or (position-if (lambda (c) (find c set)) s) (length s)))

(defun w-next-token (address set cell wide?)
  "strtok: the next token from ADDRESS, or for zero from where the last one ended, which is kept at CELL."
  (let* ((at (if (= address 0) (w-u64 cell) address)) (s (if (= at 0) "" (w-text at wide?)))
         (start (position-if-not (lambda (c) (find c set)) s)) (unit (w-unit wide?)))
    (cond ((null start) (w-put-u64 cell 0) 0)
          (t (let ((end (position-if (lambda (c) (find c set)) s :start start)))
               (cond (end (w-write (+ at (* unit end)) (make-array unit :element-type '(unsigned-byte 8) :initial-element 0))
                          (w-put-u64 cell (+ at (* unit (1+ end)))))
                     (t (w-put-u64 cell 0)))
               (+ at (* unit start)))))))
(defconstant +w-strtok+ #x740 "strtok's place: a pointer in the data page (D150).")
(defconstant +w-commode+ #x748 "_commode, an int in the data page (D150).")
(define-win32 w-strtok ("ucrtbase.dll" "strtok") (address (set :narrow)) "The next token." (w-next-token address set (+ +w-data+ +w-strtok+) nil))
(define-win32 w-msvcrt-wcstok ("msvcrt.dll" "wcstok") (address (set :wide)) "The next wide token." (w-next-token address set (+ +w-data+ +w-strtok+) t))
(define-win32-both w-strtok-s ("ucrtbase.dll" ("strtok_s") ("wcstok_s" "wcstok")) (address (set :text) cell) "The next token, its place the caller's."
  (w-next-token address set cell wide?))

(define-win32 w-wcsdup ("ucrtbase.dll" "_wcsdup" "wcsdup") ((s :wide)) "A copy of a wide string, or zero." (if s (w-new-text s t) 0))
(defun w-rewrite (address function wide?)
  "Replace the string at ADDRESS by FUNCTION's of it, as long; the address."
  (w-put-text address (funcall function (w-text address wide?)) wide?) address)
(define-win32 w-wcslwr ("ucrtbase.dll" "_wcslwr") (address) "A wide string to lower case, in place." (w-rewrite address #'string-downcase t))
(define-win32-both w-strupr ("ucrtbase.dll" ("_strupr") ("_wcsupr")) (address) "A string to upper case, in place." (w-rewrite address #'string-upcase wide?))
(define-win32-both w-strrev ("ucrtbase.dll" ("_strrev") ("_wcsrev")) (address) "A string reversed, in place." (w-rewrite address #'reverse wide?))

;;; numbers

(defun w-parse-bounded (address end base wide? low high)
  "strtol's work for a type from LOW to HIGH: the number at ADDRESS, the address after it at END."
  (multiple-value-bind (value index) (w-parse-integer (w-units-octets (w-text address wide?)) 0 base)
    (unless (= end 0) (w-put-u64 end (+ address (* (w-unit wide?) index))))
    (cond ((null value) 0)
          ((> value high) (w-errno 34) high)
          ((< value (if (= low 0) (- high) low)) (w-errno 34) (if (= low 0) high low))
          (t value))))
(define-win32 w-wcstol ("ucrtbase.dll" "wcstol") (address end (base :int)) "A long in wide text."
  (w-parse-bounded address end base t (- (ash 1 31)) (1- (ash 1 31))))
(define-win32 w-wcstoul ("ucrtbase.dll" "wcstoul") (address end (base :int)) "An unsigned long in wide text."
  (ldb (byte 32 0) (w-parse-bounded address end base t 0 (1- (ash 1 32)))))
(define-win32-both w-strtoll ("ucrtbase.dll" ("strtoll" "_strtoi64" "strtoimax") ("wcstoll" "_wcstoi64" "wcstoimax")) (address end (base :int))
  "A 64-bit integer in text." (w-parse-bounded address end base wide? (- (ash 1 63)) (1- (ash 1 63))))
(define-win32-both w-strtoull ("ucrtbase.dll" ("strtoull" "_strtoui64" "strtoumax") ("wcstoull" "_wcstoui64" "wcstoumax")) (address end (base :int))
  "An unsigned 64-bit integer in text." (ldb (byte 64 0) (w-parse-bounded address end base wide? 0 (1- (ash 1 64)))))
(define-win32-both w-atoll ("ucrtbase.dll" ("_atoi64" "atoll" "atol") ("_wtoi64" "_wtoll" "_wtoi" "_wtol")) (address) "A decimal integer in text."
  (w-parse-bounded address 0 10 wide? (- (ash 1 63)) (1- (ash 1 63))))
(define-win32 w-wcstod ("ucrtbase.dll" :double "wcstod") (address end) "A double in wide text."
  (multiple-value-bind (x index) (w-parse-float (w-units-octets (w-wstring address)) 0)
    (unless (= end 0) (w-put-u64 end (+ address (* 2 index))))
    (w-bits-of-double (or x 0d0))))

(define-win32 w-strtof ("ucrtbase.dll" :double "strtof") () "A float in text." (w-single-bits (w-strtod)))
(define-win32 w-wcstof ("ucrtbase.dll" :double "wcstof") () "A float in wide text." (w-single-bits (w-wcstod)))
(define-win32 w-strncnt ("ucrtbase.dll" "__strncnt") ((s :narrow) limit) "A string's length, at most LIMIT." (min (length s) limit))
(define-win32 w-rand-s ("ucrtbase.dll" "rand_s") (result) "Store 32 random bits." (w-put-u32 result (secure-random-integer (ash 1 32))) 0)

(defun w-number-text (value radix bits signed)
  "VALUE's low BITS in RADIX, in small letters; a minus sign only for radix 10 when SIGNED."
  (let* ((n (ldb (byte bits 0) value)) (n (if (and signed (= radix 10) (logbitp (1- bits) n)) (- n (ash 1 bits)) n)))
    (string-downcase (write-to-string n :base radix :radix nil))))
(define-win32-both w-itoa ("ucrtbase.dll" ("_itoa" "_ltoa") ("_itow" "_ltow")) (value to (radix :int)) "An int's digits."
  (w-put-text to (w-number-text value radix 32 t) wide?) to)
(define-win32-both w-ultoa ("ucrtbase.dll" ("_ultoa") ("_ultow")) (value to (radix :int)) "An unsigned long's digits."
  (w-put-text to (w-number-text value radix 32 nil) wide?) to)
(define-win32-both w-i64toa ("ucrtbase.dll" ("_i64toa") ("_i64tow")) (value to (radix :int)) "A 64-bit integer's digits."
  (w-put-text to (w-number-text value radix 64 t) wide?) to)
(define-win32-both w-ui64toa ("ucrtbase.dll" ("_ui64toa") ("_ui64tow")) (value to (radix :int)) "An unsigned 64-bit integer's digits."
  (w-put-text to (w-number-text value radix 64 nil) wide?) to)
(define-win32-both w-itoa-s ("ucrtbase.dll" ("_itoa_s" "_ltoa_s") ("_itow_s" "_ltow_s")) (value to size (radix :int)) "An int's digits, if they fit."
  (w-put-checked to size (w-number-text value radix 32 t) wide?))
(define-win32 w-abs ("ucrtbase.dll" "abs" "labs") ((n :int)) "An int's absolute value." (abs n))
