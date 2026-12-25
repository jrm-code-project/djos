;;; -*- mode: lisp; -*-
;;;; Win32 programs: the printf and scanf families of msvcrt.
;;;; Part of the Win32 runtime begun in win32.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- printf and scanf

(defun w-digits (n base upper)
  "Render N in BASE without a radix prefix, using uppercase letters when UPPER is true."
  (string-downcase-if (not upper) (write-to-string n :base base :radix nil)))

(defun string-downcase-if (down string)
  "Return STRING converted to lowercase if DOWN is true, otherwise STRING itself."
  (if down (string-downcase string) string))

(defun w-fixed (x precision)
  "|X| (a rational) to PRECISION decimals, as a string."
  (let* ((scaled (round (* (abs x) (expt 10 precision))))
         (digits (format nil "~D" scaled)))
    (if (= precision 0)
        digits
        (let ((digits (if (<= (length digits) precision)
                          (concatenate 'string (make-string (- (1+ precision) (length digits)) :initial-element #\0) digits)
                          digits)))
          (concatenate 'string (subseq digits 0 (- (length digits) precision)) "."
                       (subseq digits (- (length digits) precision)))))))

(defun w-exponent-form (x precision upper)
  "|X| (a rational, not 0) as d.ddde+XX with PRECISION decimals; and the exponent."
  (let ((x (abs x)) (e 0))
    (let next () (when (>= x 10) (setq x (/ x 10) e (1+ e)) (next)))
    (let next () (when (< x 1) (setq x (* x 10) e (1- e)) (next)))
    (let ((m (round (* x (expt 10 precision)))))
      (when (>= m (expt 10 (1+ precision))) (setq m (round m 10) e (1+ e)))
      (let* ((digits (format nil "~D" m))
             (mantissa (if (= precision 0) digits
                           (concatenate 'string (subseq digits 0 1) "." (subseq digits 1)))))
        (values (format nil "~A~A~A~2,'0D" mantissa (if upper "E" "e") (if (< e 0) "-" "+") (abs e))
                e)))))

(defun w-trim-zeros (s)
  "Strip trailing fractional zeros and an empty decimal point from the decimal string S."
  (let ((dot (position #\. s)))
    (if (null dot) s
        (let ((end (length s)))
          (let next () (when (char= (char s (1- end)) #\0) (decf end) (next)))
          (when (char= (char s (1- end)) #\.) (decf end))
          (subseq s 0 end)))))

(defun w-format-float (x conversion precision alternate)
  "The digits of |X| (a double) for %f, %e or %g (CONVERSION a lower or upper case letter)."
  (let ((upper (upper-case-p conversion))
        (c (char-downcase conversion))
        (precision (or precision 6)))
    (cond ((/= x x) (if upper "NAN" "nan"))
          ((> (abs x) most-positive-double-float) (if upper "INF" "inf"))
          ((char= c #\f) (w-fixed (rational x) precision))
          ((char= c #\e) (if (zerop x)
                             (format nil "~A~A+00" (w-fixed 0 precision) (if upper "E" "e"))
                             (values (w-exponent-form (rational x) precision upper))))
          (t (let ((p (if (= precision 0) 1 precision)))
               (if (zerop x)
                   (if alternate (w-fixed 0 (1- p)) "0")
                   (let ((e (nth-value 1 (w-exponent-form (rational x) (1- p) upper))))
                     (let ((s (if (and (< e p) (>= e -4))
                                  (w-fixed (rational x) (- p 1 e))
                                  (w-exponent-form (rational x) (1- p) upper))))
                       (if alternate s
                           (let ((epos (position-if (lambda (ch) (char-equal ch #\e)) s)))
                             (if epos
                                 (concatenate 'string (w-trim-zeros (subseq s 0 epos)) (subseq s epos))
                                 (w-trim-zeros s))))))))))))

(defun w-format (format next &optional wide swapped)
  "The bytes printf makes of FORMAT (an octet vector) with the arguments NEXT gives, one 64-bit word
at each call.  With WIDE (wsprintfW and the like), %s is a UTF-16 string and %S a narrow one, as in
Windows' wide functions; %ls and %hs choose for themselves.  Characters above 255 lose their high
bits, unless WIDE is :UTF-8 (D150): then a string's UTF-16 units come out in UTF-8 (W-UNITS-OCTETS).
SWAPPED makes a plain %s narrow all the same, ISO C's rule for the wide functions."
  (let ((out (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (i 0) (n (length format)))
    (flet ((emit (s) (if (stringp s)
                         (if (eq wide :utf-8)
                             (map nil (lambda (b) (vector-push-extend b out)) (w-units-octets s))
                             (map nil (lambda (ch) (vector-push-extend (logand (char-code ch) 255) out)) s))
                         (map nil (lambda (b) (vector-push-extend b out)) s))))
      (let next ()
        (when (< i n)
          (let ((ch (aref format i)))
            (if (/= ch 37)                  ; %
                (progn (vector-push-extend ch out) (incf i))
                (let ((left nil) (plus nil) (space nil) (alternate nil) (zero nil)
                      (width nil) (precision nil) (size 4) (string-kind nil))
                  (incf i)
                  (let next ()
                    (when (and (< i n)
                               (case (code-char (aref format i))
                                 (#\- (setq left t)) (#\+ (setq plus t)) (#\Space (setq space t))
                                 (#\# (setq alternate t)) (#\0 (setq zero t))
                                 (t nil)))
                      (incf i)
                      (next)))
                  (if (and (< i n) (= (aref format i) 42))
                      (let ((w (ldb (byte 32 0) (funcall next))))
                        (incf i)
                        (setq width (if (logbitp 31 w) (- w #x100000000) w))
                        (when (< width 0) (setq left t width (- width))))
                      (let next ()
                        (when (and (< i n) (<= 48 (aref format i) 57))
                          (setq width (+ (* 10 (or width 0)) (- (aref format i) 48)))
                          (incf i)
                          (next))))
                  (when (and (< i n) (= (aref format i) 46))
                    (incf i)
                    (setq precision 0)
                    (if (and (< i n) (= (aref format i) 42))
                        (let ((p (ldb (byte 32 0) (funcall next))))
                          (incf i)
                          (setq precision (if (logbitp 31 p) nil p)))
                        (let next ()
                          (when (and (< i n) (<= 48 (aref format i) 57))
                            (setq precision (+ (* 10 precision) (- (aref format i) 48)))
                            (incf i)
                            (next)))))
                  ;; length: hh h l ll L I64 I32 I z j t q
                  (let next ()
                    (when (and (< i n)
                               (let ((c (code-char (aref format i))))
                                 (cond ((char= c #\h) (setq size (if (= size 2) 1 2) string-kind :narrow) (incf i))
                                       ((char= c #\l) (setq size (if (eql size 5) 8 5) string-kind :wide) (incf i))
                                       ((char= c #\w) (setq string-kind :wide) (incf i))
                                       ((member c '(#\L #\q #\j #\z #\t)) (setq size 8) (incf i))
                                       ((char= c #\I)
                                        (incf i)
                                        (cond ((and (< (1+ i) n) (= (aref format i) 54) (= (aref format (1+ i)) 52))
                                               (setq size 8) (incf i 2))
                                              ((and (< (1+ i) n) (= (aref format i) 51) (= (aref format (1+ i)) 50))
                                               (setq size 4) (incf i 2))
                                              (t (setq size 8))))
                                       (t nil))))
                      (next)))
                  (when (eql size 5) (setq size 4)) ; long is 32 bits on Windows
                  (when (< i n)
                    (let* ((conversion (code-char (aref format i)))
                           (body nil) (prefix ""))
                      (incf i)
                      (case conversion
                        (#\% (setq body "%"))
                        ((#\d #\i)
                         (let* ((w (ldb (byte (* 8 size) 0) (funcall next)))
                                (v (if (logbitp (1- (* 8 size)) w) (- w (ash 1 (* 8 size))) w)))
                           (setq prefix (cond ((< v 0) "-") (plus "+") (space " ") (t ""))
                                 body (if (and (eql precision 0) (= v 0)) "" (format nil "~D" (abs v))))))
                        ((#\u #\x #\X #\o)
                         (let ((v (ldb (byte (* 8 size) 0) (funcall next))))
                           (setq body (if (and (eql precision 0) (= v 0)) ""
                                          (w-digits v (case conversion (#\u 10) (#\o 8) (t 16)) (char= conversion #\X))))
                           (when (and alternate (/= v 0))
                             (setq prefix (case conversion (#\x "0x") (#\X "0X") (#\o "0") (t ""))))))
                        (#\p (setq body (format nil "~16,'0X" (ldb (byte 64 0) (funcall next)))))
                        (#\c (setq body (string (code-char (logand (funcall next) (if (eq wide :utf-8) #xFFFF 255))))))
                        ((#\s #\S)
                         (let ((address (funcall next))
                               (utf-16 (case string-kind (:wide t) (:narrow nil)
                                         (t (let ((wide (if swapped (not wide) wide))) (if (char= conversion #\s) wide (not wide)))))))
                           (setq body (cond ((eql address 0) "(null)")
                                            ((and utf-16 (eq wide :utf-8)) (w-wstring address))
                                            ((eq wide :utf-8) (w-octets-units (w-cbytes address)))
                                            (utf-16 (map 'string (lambda (c) (if (< (char-code c) 256) c #\?))
                                                         (w-wstring address)))
                                            (t (map 'string #'code-char (w-cbytes address)))))
                           (when (and precision (> (length body) precision)) (setq body (subseq body 0 precision)))))
                        (#\n (w-put-u32 (funcall next) (length out)) (setq body ""))
                        ((#\f #\F #\e #\E #\g #\G)
                         (let ((x (w-double-bits (funcall next))))
                           (setq prefix (cond ((minusp (float-sign x)) "-") (plus "+") (space " ") (t ""))
                                 body (w-format-float x conversion precision alternate))))
                        (t (setq body (string conversion))))
                      (when (and precision (member conversion '(#\d #\i #\u #\x #\X #\o))
                                 (< (length body) precision))
                        (setq body (concatenate 'string (make-string (- precision (length body)) :initial-element #\0) body)))
                      (let ((pad (- (or width 0) (length prefix) (length body))))
                        (cond ((<= pad 0) (emit prefix) (emit body))
                              (left (emit prefix) (emit body) (emit (make-string pad :initial-element #\Space)))
                              ((and zero (not (and precision (member conversion '(#\d #\i #\u #\x #\X #\o))))
                                    (not (member conversion '(#\s #\c #\%))))
                               (emit prefix) (emit (make-string pad :initial-element #\0)) (emit body))
                              (t (emit (make-string pad :initial-element #\Space)) (emit prefix) (emit body)))))))))
          (next))))
    out))

(defun w-arguments-from (k)
  "A function giving the call's arguments from the K-th on, one at each call."
  (lambda () (prog1 (%w-arg k) (incf k))))

(defun w-va-list (address)
  "A function giving the words of the va_list at ADDRESS, one at each call."
  (lambda () (prog1 (w-u64 address) (incf address 8))))

(defun w-printf ()
  "Format the variadic arguments to stdout and return the byte count or -1."
  (let ((b (w-format (w-cbytes (%w-arg 0)) (w-arguments-from 1)))) (w-file-write (w-stdout) b)))
(defun w-fprintf ()
  "Format variadic arguments to the specified FILE and return the write result."
  (let ((b (w-format (w-cbytes (%w-arg 1)) (w-arguments-from 2)))) (w-file-write (w-file-of (%w-arg 0)) b)))
(defun w-vfprintf ()
  "Format the supplied va_list to the specified FILE and return the write result."
  (let ((b (w-format (w-cbytes (%w-arg 1)) (w-va-list (%w-arg 2))))) (w-file-write (w-file-of (%w-arg 0)) b)))
(defun w-vprintf ()
  "Format the supplied va_list to stdout and return the byte count or -1."
  (let ((b (w-format (w-cbytes (%w-arg 0)) (w-va-list (%w-arg 1))))) (w-file-write (w-stdout) b)))

(defun w-sprintf ()
  "Format variadic arguments into a NUL-terminated program buffer, returning the length excluding
NUL."
  (let ((b (w-format (w-cbytes (%w-arg 1)) (w-arguments-from 2))))
    (w-put-cstring (%w-arg 0) b)
    (length b)))

(defun w-vsprintf ()
  "Format a va_list into the caller's C string buffer and return the length excluding NUL."
  (let ((b (w-format (w-cbytes (%w-arg 1)) (w-va-list (%w-arg 2)))))
    (w-put-cstring (%w-arg 0) b)
    (length b)))

(defun w-bounded (buffer n b)
  "msvcrt's _snprintf: at most N bytes; the count, or -1 when B did not fit."
  (cond ((< (length b) n) (w-put-cstring buffer b) (length b))
        ((= (length b) n) (when (> n 0) (w-write buffer b)) (length b))
        (t (when (> n 0) (w-write buffer b 0 n)) -1)))

(defun w-snprintf ()
  "Format variadic arguments using the CRT's bounded write rules, returning -1 on truncation."
  (w-bounded (%w-arg 0) (%w-arg 1) (w-format (w-cbytes (%w-arg 2)) (w-arguments-from 3))))
(defun w-vsnprintf ()
  "Format a va_list with the CRT byte limit, omitting NUL if the output exactly fills the buffer."
  (w-bounded (%w-arg 0) (%w-arg 1) (w-format (w-cbytes (%w-arg 2)) (w-va-list (%w-arg 3)))))

(defun w-space? (c)
  "Test whether C is an ASCII space or one of the five whitespace control characters."
  (member c '(32 9 10 11 12 13)))

(defun w-parse-integer (b start base)
  "C's strtol: from START in the octets B, skipping white space; the value (unbounded) and the index
after it, or NIL and START when there is no number."
  (let ((i start) (n (length b)) (negative nil) (value 0) (any nil))
    (let next () (when (and (< i n) (w-space? (aref b i))) (incf i) (next)))
    (when (and (< i n) (member (aref b i) '(43 45))) (setq negative (= (aref b i) 45)) (incf i))
    (when (and (member base '(0 16)) (< (1+ i) n) (= (aref b i) 48) (member (aref b (1+ i)) '(120 88))
               (< (+ i 2) n) (digit-char-p (code-char (aref b (+ i 2))) 16))
      (setq base 16 i (+ i 2)))
    (when (= base 0) (setq base (if (and (< i n) (= (aref b i) 48)) 8 10)))
    (let next ()
      (let ((d (and (< i n) (digit-char-p (code-char (aref b i)) base))))
        (when d
          (setq value (+ (* value base) d) any t)
          (incf i)
          (next))))
    (if any (values (if negative (- value) value) i) (values nil start))))

(defun w-parse-float (b start)
  "C's strtod: a double from START in the octets B, and the index after it; NIL and START when none."
  (let ((i start) (n (length b)) (negative nil) (mantissa 0) (scale 0) (any nil))
    (let next () (when (and (< i n) (w-space? (aref b i))) (incf i) (next)))
    (when (and (< i n) (member (aref b i) '(43 45))) (setq negative (= (aref b i) 45)) (incf i))
    (let ((rest (map 'string #'code-char (subseq b i (min n (+ i 8))))))
      (cond ((and (>= (length rest) 3) (string-equal rest "inf" :end1 3))
             (return-from w-parse-float
               (values (if negative most-negative-double-float most-positive-double-float)
                       (+ i (if (and (>= (length rest) 8) (string-equal rest "infinity")) 8 3)))))
            ((and (>= (length rest) 3) (string-equal rest "nan" :end1 3))
             (return-from w-parse-float (values 0d0 (+ i 3))))))
    (let next ()
      (when (and (< i n) (<= 48 (aref b i) 57))
        (setq mantissa (+ (* 10 mantissa) (- (aref b i) 48)) any t)
        (incf i)
        (next)))
    (when (and (< i n) (= (aref b i) 46))
      (incf i)
      (let next ()
        (when (and (< i n) (<= 48 (aref b i) 57))
          (setq mantissa (+ (* 10 mantissa) (- (aref b i) 48)) scale (1- scale) any t)
          (incf i)
          (next))))
    (unless any (return-from w-parse-float (values nil start)))
    (when (and (< i n) (member (aref b i) '(101 69)))
      (multiple-value-bind (e next) (w-parse-integer b (1+ i) 10)
        (when (and e (not (w-space? (aref b (1+ i)))))
          (setq scale (+ scale e) i next))))
    (let ((x (coerce (* mantissa (expt 10 scale)) 'double-float)))
      (values (if negative (- x) x) i))))

(defun w-strtol-like (unsigned)
  "Parse a signed or unsigned 32-bit long, updating the optional end pointer and setting ERANGE on
overflow."
  (let* ((address (%w-arg 0)) (b (w-cbytes address)))
    (multiple-value-bind (v end) (w-parse-integer b 0 (w-int 2))
      (unless (eql (%w-arg 1) 0) (w-put-u64 (%w-arg 1) (+ address end)))
      (cond ((null v) 0)
            (unsigned (if (> (abs v) #xFFFFFFFF) (progn (w-errno 34) #xFFFFFFFF) (ldb (byte 32 0) v)))
            ((> v #x7FFFFFFF) (w-errno 34) #x7FFFFFFF)
            ((< v (- #x80000000)) (w-errno 34) (- #x80000000))
            (t v)))))

(defun w-strtol ()
  "Convert the caller's C string in the requested base to a signed Windows long."
  (w-strtol-like nil))
(defun w-strtoul ()
  "Convert the caller's C string in the requested base to an unsigned Windows long."
  (w-strtol-like t))
(defun w-atoi ()
  "Interpret the decimal prefix as a signed 32-bit integer, returning zero if no number was found."
  (let ((v (w-parse-integer (w-cbytes (%w-arg 0)) 0 10)))
    (if v (let ((low (ldb (byte 32 0) v))) (if (logbitp 31 low) (- low #x100000000) low)) 0)))

(defun w-strtod ()
  "Parse a double, store the optional end pointer and return the result's bits, using zero for no
conversion."
  (let* ((address (%w-arg 0)) (b (w-cbytes address)))
    (multiple-value-bind (x end) (w-parse-float b 0)
      (unless (eql (%w-arg 1) 0) (w-put-u64 (%w-arg 1) (+ address end)))
      (w-bits-of-double (or x 0d0)))))

(defun w-atof ()
  "Return the double-precision bits of the numeric prefix of the C string, or zero if absent."
  (w-bits-of-double (or (w-parse-float (w-cbytes (%w-arg 0)) 0) 0d0)))

(defun w-ldexp ()
  "Scale the first double by two to the signed exponent argument and return the result's bits."
  ;; ldexp(double, int): the double's bits came in R10 (the stub's MOVQ), the int in EDX
  (let ((x (w-double-bits (%w-arg 0))))
    (w-bits-of-double (if (zerop x) x (scale-float x (w-int 1))))))

(defun w-sscanf ()
  "sscanf(string, format, ...): the count of fields assigned, or -1 when the input ended first."
  (nth-value 0 (w-scan (w-cbytes (%w-arg 0)) (w-cbytes (%w-arg 1)) (w-arguments-from 2))))

(defun w-scan (input format next)
  "scanf's work on the octets INPUT and FORMAT, storing where NEXT's words say: %d %i %u %x %o %c %s
%[...] %n %f %e %g, with *, widths and the length modifiers; returns the count of fields assigned, or -1
when the input ended first, how many octets it took, and whether it looked past the input's end (D150)."
  (let* ((i 0) (j 0) (assigned 0) (n (length input)) (m (length format)) (exact nil) (ended? nil))
    (flet ((store (address value bytes)
             (let ((b (make-array bytes :element-type '(unsigned-byte 8))))
               (dotimes (k bytes) (setf (aref b k) (ldb (byte 8 (* 8 k)) value)))
               (w-write address b))))
      (let next ()                            ; each step says whether to go on
        (when (and (< j m)
                   (let ((f (aref format j)))
                     (setq exact (not (w-space? f)))   ; a literal or %c needs no look at what follows
                     (cond ((w-space? f)
                            (let next () (when (and (< i n) (w-space? (aref input i))) (incf i) (next)))
                            (incf j))
                           ((/= f 37)
                            (and (< i n) (= (aref input i) f) (incf i) (incf j)))
                           ((and (< (1+ j) m) (= (aref format (1+ j)) 37))
                            (and (< i n) (= (aref input i) 37) (incf i) (incf j 2)))
                           (t
                            (incf j)
                            (let ((suppress nil) (width nil) (size 4))
                              (when (and (< j m) (= (aref format j) 42)) (setq suppress t) (incf j))
                              (let next ()
                                (when (and (< j m) (<= 48 (aref format j) 57))
                                  (setq width (+ (* 10 (or width 0)) (- (aref format j) 48)))
                                  (incf j)
                                  (next)))
                              (let next ()
                                (when (and (< j m)
                                           (case (code-char (aref format j))
                                             (#\h (setq size (if (= size 2) 1 2)))
                                             (#\l (setq size (if (eql size 5) 8 5)))
                                             ((#\L #\q #\j #\z #\t) (setq size 8))
                                             (#\I (when (and (< (+ j 2) m) (= (aref format (1+ j)) 54)) (incf j 2)) (setq size 8))
                                             (t nil)))
                                  (incf j)
                                  (next)))
                              (when (< j m)
                                (let ((conversion (code-char (aref format j))))
                                  (incf j)
                                  (unless (member conversion '(#\c #\[ #\n))
                                    (let next () (when (and (< i n) (w-space? (aref input i))) (incf i) (next))))
                                  (cond ((and (>= i n) (not (eql conversion #\n))) (setq ended? t) nil)
                                        (t
                                         (setq exact (eql conversion #\c))
                                         (let ((limit (if width (min n (+ i width)) n)))
                                           (case conversion
                                             ((#\d #\i #\u #\x #\X #\o)
                                              (multiple-value-bind (v end)
                                                  (w-parse-integer (subseq input 0 limit) i
                                                                    (case conversion ((#\d #\u) 10) (#\i 0) (#\o 8) (t 16)))
                                                (when v
                                                  (setq i end)
                                                  (unless suppress
                                                    (store (funcall next) v (if (eql size 5) 4 size))
                                                    (incf assigned))
                                                  t)))
                                             ((#\f #\e #\g #\E #\G #\a)
                                              (multiple-value-bind (x end) (w-parse-float (subseq input 0 limit) i)
                                                (when x
                                                  (setq i end)
                                                  (unless suppress
                                                    (if (member size '(5 8))
                                                        (store (funcall next) (w-bits-of-double x) 8)
                                                        (store (funcall next) (%single-bits (coerce x 'single-float)) 4))
                                                    (incf assigned))
                                                  t)))
                                             (#\c
                                              (let ((end (min n (+ i (or width 1)))))
                                                (unless suppress
                                                  (w-write (funcall next) (subseq input i end))
                                                  (incf assigned))
                                                (setq i end)))
                                             (#\s
                                              (let ((end (or (position-if #'w-space? input :start i :end limit) limit)))
                                                (unless suppress
                                                  (w-put-cstring (funcall next) (subseq input i end))
                                                  (incf assigned))
                                                (setq i end)))
                                             (#\[
                                              (let ((negate nil) (set '()))
                                                (when (and (< j m) (= (aref format j) 94)) (setq negate t) (incf j))
                                                (when (and (< j m) (= (aref format j) 93)) (push 93 set) (incf j))
                                                (let next ()
                                                  (when (and (< j m) (/= (aref format j) 93))
                                                    (if (and (< (+ j 2) m) (= (aref format (1+ j)) 45) (/= (aref format (+ j 2)) 93))
                                                        (progn (for-each-in-range (aref format j) (1+ (aref format (+ j 2)))
                                                                 (lambda (c) (push c set)))
                                                               (incf j 3))
                                                        (progn (push (aref format j) set) (incf j)))
                                                    (next)))
                                                (incf j)
                                                (let ((end (or (position-if (lambda (c) (if negate (member c set) (not (member c set))))
                                                                            input :start i :end limit)
                                                               limit)))
                                                  (unless (= end i)
                                                    (unless suppress
                                                      (w-put-cstring (funcall next) (subseq input i end))
                                                      (incf assigned))
                                                    (setq i end)
                                                    t))))
                                             (#\n (unless suppress (store (funcall next) i 4)) t)
                                             (t nil))))))))))))
          (next)))
      (if ended?
          (values (if (= assigned 0) -1 assigned) i t)
          (values assigned i (and (>= i n) (not exact)))))))

