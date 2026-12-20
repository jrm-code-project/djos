;;; -*- mode: lisp; -*-
;;; The Lisp printer (CLHS 22.1): WRITE and friends, the printer control variables, *PRINT-CIRCLE*
;;; labels, level and length abbreviation, and the printed representation of every built-in type.
;;; With *PRINT-PRETTY* the pretty printer (pprint.lisp) takes over through the pprint dispatch table.

(in-package "DJOS-SYSTEM")

(defvar *print-array* t
  "Whether to print array contents rather than an unreadable description.")
(defvar *print-base* 10
  "Radix for printing integers and the components of ratios.")
(defvar *print-case* :upcase
  "Preferred letter case for printing symbol names.")
(defvar *print-circle* nil
  "Whether to label shared objects and print references to them.")
(defvar *print-escape* t
  "Whether to use escape syntax such as string quotes and package prefixes.")
(defvar *print-gensym* t
  "Whether escaped output prefixes uninterned symbols with #:.")
(defvar *print-length* nil
  "Maximum elements to show per sequence before abbreviation, or NIL for no limit.")
(defvar *print-level* nil
  "Nesting depth at which to abbreviate compound objects with #, or NIL for no limit.")
(defvar *print-lines* nil
  "Maximum number of pretty-printed lines, or NIL for no line limit.")
(defvar *print-miser-width* nil
  "Remaining width at which a pretty-print block enters miser mode, or NIL to disable it.")
(defvar *print-pretty* nil
  "Whether to use the pretty-print dispatch table when printing objects.")
(defvar *print-radix* nil
  "Whether to mark the radix of printed integers and ratios explicitly.")
(defvar *print-readably* nil
  "Request readable output without abbreviation and reject unreadable representations.")
(defvar *print-right-margin* nil
  "Target line width for pretty printing, or NIL to use the default margin.")
(defvar *print-pprint-dispatch* nil
  "Current table of type-specific pretty printers.")

(defvar *read-default-float-format* 'single-float
  "Float format assumed by the reader when the token does not specify precision.")

(defvar *current-level* 0
  "Current printer nesting depth for comparison with *PRINT-LEVEL*.")
(defvar *circle-table* nil
  "EQ table mapping objects to NIL on first sight, T if shared, then a label number.")   ; object -> NIL (seen once), T (shared, unlabelled) or label number
(defvar *circle-counter* 0
  "Last label number assigned in the current circularity scan and print operation.")
(defvar *circle-scratch* nil
  "When formatting, reuse a private bucket array between independent printer directives.")

;;; ---- entry points

(defun write (object &key (stream nil) (escape *print-escape*) (radix *print-radix*) (base *print-base*)
                          (circle *print-circle*) (pretty *print-pretty*) (level *print-level*)
                          (length *print-length*) (case *print-case*) (gensym *print-gensym*)
                          (array *print-array*) (readably *print-readably*) (lines *print-lines*)
                          (right-margin *print-right-margin*) (miser-width *print-miser-width*)
                          (pprint-dispatch *print-pprint-dispatch*))
  "Print OBJECT to STREAM with the specified dynamic printer controls and return OBJECT."
  (let ((*print-escape* escape) (*print-radix* radix) (*print-base* base) (*print-circle* circle)
        (*print-pretty* pretty) (*print-level* level) (*print-length* length) (*print-case* case)
        (*print-gensym* gensym) (*print-array* array) (*print-readably* readably) (*print-lines* lines)
        (*print-right-margin* right-margin) (*print-miser-width* miser-width)
        (*print-pprint-dispatch* pprint-dispatch))
    (write-top object (resolve-output-stream stream)))
  object)

(defun prin1 (object &optional stream)
  "Print OBJECT with escapes enabled and return it."
  (let ((*print-escape* t)) (write-top object (resolve-output-stream stream)))
  object)

(defun princ (object &optional stream)
  "Print OBJECT without escapes or a readability requirement and return it."
  (let ((*print-escape* nil) (*print-readably* nil)) (write-top object (resolve-output-stream stream)))
  object)

(defun print (object &optional stream)
  "Write a newline, the PRIN1 representation of OBJECT and a space, returning OBJECT."
  (let ((s (resolve-output-stream stream)))
    (stream-write-char s #\Newline)
    (prin1 object s)
    (stream-write-char s #\Space)
    object))

(defun pprint (object &optional stream)
  "Start a new line, pretty-print OBJECT with escapes and return no values."
  (let ((s (resolve-output-stream stream)) (*print-escape* t) (*print-pretty* t))
    (stream-write-char s #\Newline)
    (write-top object s)
    (values)))

(defun write-to-string (object &rest keys)
  "Return the output of WRITE as a string using the supplied printer options."
  (with-output-to-string (s) (apply #'write object :stream s keys)))
(defun prin1-to-string (object)
  "Return the escaped PRIN1 representation of OBJECT as a string."
  (with-output-to-string (s) (prin1 object s)))
(defun princ-to-string (object)
  "Return the unescaped PRINC representation of OBJECT as a string."
  (with-output-to-string (s) (princ object s)))

(defun write-top (object stream)
  "Print OBJECT, establishing a fresh sharing scan only for an outer circularity-aware write."
  (if (and *print-circle* (null *circle-table*) (circle-candidate? object)
           (or (consp object) (and (arrayp object) (not (stringp object)) (not (bit-vector-p object)))
               (and (instance? object) (structure? object))))
      (let ((*circle-table* (if (hash-table-p *circle-scratch*)
                                (clrhash *circle-scratch*)
                                (make-hash-table :test 'eq)))
            (*circle-counter* 0))
        (when *circle-scratch* (setq *circle-scratch* *circle-table*))
        (circle-scan object)
        (output-object object stream))
      (output-object object stream)))

;;; ---- *print-circle*

(defun circle-candidate? (x)
  "Test whether X needs identity tracking for shared or circular output."
  (not (or (null x) (eq x t) (fixnum? x) (characterp x) (numberp x)
           (and (symbolp x) (symbol-package x)))))

(defun circle-scan (x &optional (depth 0))
  "Mark repeated objects in the circle table, accounting for printer abbreviation limits."
  ;; marks the objects the printer will reach twice; it stops where the printer stops, at
  ;; *PRINT-LEVEL* and *PRINT-LENGTH*, so that only objects printed twice get labels
  (let ((limits (not *print-readably*)))
    (when (and (circle-candidate? x)
               (not (and limits *print-level* (or (consp x) (and (arrayp x) (not (stringp x)) (not (bit-vector-p x))))
                         (>= depth *print-level*))))
      (multiple-value-bind (state seen) (gethash x *circle-table*)
        (if seen
            (unless state (setf (gethash x *circle-table*) t))
            (progn
              (setf (gethash x *circle-table*) nil)
              (cond ((consp x)
                     (let ((cell x) (count 0))
                       (do () (nil)
                         (when (and limits *print-length* (>= count *print-length*)) (return))
                         (circle-scan (car cell) (+ depth 1))
                         (setq count (+ count 1))
                         ;; past *PRINT-LENGTH* the rest is "...": not printed, not scanned
                         (when (and limits *print-length* (>= count *print-length*)) (return))
                         (let ((next (cdr cell)))
                           (cond ((atom next) (circle-scan next (+ depth 1)) (return))
                                 ((nth-value 1 (gethash next *circle-table*))
                                  (setf (gethash next *circle-table*) t) (return))
                                 (t (setf (gethash next *circle-table*) nil) (setq cell next)))))))
                    ((and (vectorp x) (not (stringp x)) (not (bit-vector-p x)))
                     (dotimes (i (if (and limits *print-length*) (min *print-length* (length x)) (length x)))
                       (circle-scan (aref x i) (+ depth 1))))
                    ((and (arrayp x) (not (vectorp x)))
                     (dotimes (i (array-total-size x)) (circle-scan (row-major-aref x i) (+ depth 1))))
                    ((and (instance? x) (structure? x))
                     (dotimes (i (- (%object-length x) 1)) (circle-scan (%object-ref x (+ i 1)) (+ depth 1)))))))))))

(defun circle-check (x stream)
  "Prints a #n# reference and returns T, or prints the #n= label if X is shared and returns NIL."
  (if (and *circle-table* (circle-candidate? x))
      (let ((state (gethash x *circle-table*)))
        (cond ((null state) nil)
              ((eq state t)
               (setq *circle-counter* (+ *circle-counter* 1))
               (setf (gethash x *circle-table*) *circle-counter*)
               (stream-write-char stream #\#)
               (write-decimal *circle-counter* stream)
               (stream-write-char stream #\=)
               nil)
              (t (stream-write-char stream #\#)
                 (write-decimal state stream)
                 (stream-write-char stream #\#)
                 t)))
      nil))

(defun write-decimal (n stream)
  "Emit N in decimal without radix markers regardless of the printer base."
  (let ((s (integer-to-string n 10)))
    (dotimes (i (length s)) (stream-write-char stream (char s i)))))

(defun write-raw (string stream)
  "Send the characters of STRING directly to STREAM without escaping them."
  (dotimes (i (length string)) (stream-write-char stream (char string i))))

;;; ---- dispatch

(defvar *circle-checked* nil
  "Object already checked for labels before entering a pretty-print block.")  ; the object OUTPUT-OBJECT has just labelled, if any

(defun output-object (x stream)
  "Handle sharing labels and dispatch X to a pretty printer or the built-in printer."
  (cond ((circle-check x stream) nil)
        (t (let ((*circle-checked* x))
             ;; a logical block for X itself (a pprint dispatch function's) must not label X again
             (if (and *print-pretty* (pprint-dispatch-function x))
                 (funcall (pprint-dispatch-function x) stream x)
                 (dispatch-print-object x stream))))))

;; PPRINT-DISPATCH-FUNCTION: pprint.lisp

(defun dispatch-print-object (x stream)
  "Select the built-in representation of X according to its runtime type."
  (cond ((fixnum? x) (print-integer x stream))
        ((characterp x) (print-character x stream))
        ((symbolp x) (print-symbol x stream))
        ((consp x) (print-list x stream))
        ((simple-string-representation? x) (print-string x stream))
        ((functionp x) (print-function-object x stream))
        ((integerp x) (print-integer x stream))
        ((ratio? x) (print-ratio x stream))
        ((floatp x) (print-float x stream))
        ((complexp x) (print-complex x stream))
        ((stringp x) (print-string x stream))
        ((bit-vector-p x) (print-bit-vector x stream))
        ((vectorp x) (print-vector x stream))
        ((arrayp x) (print-array x stream))
        ((packagep x) (write-unreadable-object x stream nil nil
                                                 (lambda () (write-raw "PACKAGE " stream) (print-string (package-name x) stream))))
        ((instance? x) (print-instance x stream))
        (t (write-raw "#<unknown object>" stream))))

(defun print-object (object stream)
  "Print OBJECT using the built-in type dispatcher and return OBJECT."
  (dispatch-print-object object stream) object)

(defun write-unreadable-object (object stream type identity body)
  "Write a #<...> description with optional type, body and identity, or reject readable output."
  (let ((stream (resolve-output-stream stream)))
    (when *print-readably* (error 'print-not-readable :object object))
    (write-raw "#<" stream)
    (when type
      (let ((*print-escape* nil)) (output-object (type-of-name object) stream))
      (stream-write-char stream #\Space))
    (when body (funcall body))
    (when identity
      ;; separated from the body, or from #< itself (as SBCL prints: "#< {..}")
      (when (or body (not type)) (stream-write-char stream #\Space))
      (write-raw "{" stream) (write-raw (integer-to-string (object-identity object) 16) stream) (write-raw "}" stream))
    (stream-write-char stream #\>)
    nil))

(defun type-of-name (object)
  "Return the leading type name of the type specifier reported for OBJECT."
  (let ((type (type-of object))) (if (consp type) (car type) type)))

(defvar *identity-counter* 4096
  "Counter advanced by sixteen for each new unreadable-object identity.")
(defun object-identity (object)
  "Return a stable display number once weak cells are available during boot."
  (if (fboundp 'weak-object-identity)
      (weak-object-identity object)
      (incf *identity-counter* 16)))

;;; ---- numbers

(defun print-radix-prefix (stream)
  "Write the reader radix prefix for *PRINT-BASE*, omitting it for decimal."
  (case *print-base*
    (2 (write-raw "#b" stream))
    (8 (write-raw "#o" stream))
    (16 (write-raw "#x" stream))
    (10 nil)
    (t (stream-write-char stream #\#) (write-decimal *print-base* stream) (stream-write-char stream #\r))))

(defun print-integer (n stream)
  "Write N in the current base with an optional prefix or trailing decimal point."
  (when (and *print-radix* (/= *print-base* 10)) (print-radix-prefix stream))
  (write-raw (integer-to-string n *print-base*) stream)
  (when (and *print-radix* (= *print-base* 10)) (stream-write-char stream #\.)))

(defun print-ratio (q stream)
  "Write numerator and denominator in the current base with a single optional radix prefix."
  (when *print-radix*
    (if (= *print-base* 10) (write-raw "#10r" stream) (print-radix-prefix stream)))
  (write-raw (integer-to-string (numerator q) *print-base*) stream)
  (stream-write-char stream #\/)
  (write-raw (integer-to-string (denominator q) *print-base*) stream))

(defun print-complex (z stream)
  "Write the real and imaginary parts of Z in #C syntax."
  (write-raw "#C(" stream)
  (output-object (realpart z) stream)
  (stream-write-char stream #\Space)
  (output-object (imagpart z) stream)
  (stream-write-char stream #\)))

(defun decimal-float-digits (x)
  "(values digits k): the shortest decimal DIGITS (a string) with 0.DIGITS * 10^K reading back as X > 0."
  (let* ((r (rational x))
         (k (let ((guess (floor (* (- (integer-length (numerator r)) (integer-length (denominator r))) 30103) 100000)))
              ;; make 10^(k-1) <= r < 10^k
              (do () (nil)
                (cond ((< r (expt 10 (- guess 1))) (setq guess (- guess 1)))
                      ((>= r (expt 10 guess)) (setq guess (+ guess 1)))
                      (t (return guess)))))))
    (do ((n 1 (+ n 1))) (nil)
      (let* ((scale (expt 10 (- n k)))
             (m (round (* r scale))))
        ;; a candidate past the format's range (rounding up the largest floats) does not read back
        (when (or (and (< (/ m scale) (if (double? x)   ; the largest float plus half an ulp
                                                     (+ (rational most-positive-double-float) (expt 2 969))
                                                     (+ (rational most-positive-single-float) (expt 2 103))))
                       (= (float-like (/ m scale) x) x))
                  (>= n 17))
          (when (= m (expt 10 n)) (setq m (expt 10 (- n 1)) k (+ k 1)))
          (let ((digits (integer-to-string m 10)))
            (let ((end (length digits)))
              (do () ((or (<= end 1) (char/= (char digits (- end 1)) #\0)))
                (setq end (- end 1)))
              (return (values (subseq digits 0 end) k)))))))))

(defun float-exponent-marker (x)
  "Return the precision marker for X, or NIL when the default float format suffices."
  (if (if (double? x)
          (member *read-default-float-format* '(double-float long-float))
          (member *read-default-float-format* '(single-float short-float)))
      nil
      (if (double? x) #\d #\f)))

(defun print-float (x stream)
  "Write X with its sign and precision, handling infinities and NaNs separately."
  (let ((marker (float-exponent-marker x)))
    (cond ((float-infinity? x)
           (write-raw (if (double? x)
                           (if (plusp x) "#.DOUBLE-FLOAT-POSITIVE-INFINITY" "#.DOUBLE-FLOAT-NEGATIVE-INFINITY")
                           (if (plusp x) "#.SINGLE-FLOAT-POSITIVE-INFINITY" "#.SINGLE-FLOAT-NEGATIVE-INFINITY"))
                       stream))
          ((float-nan? x) (write-raw "#<NaN>" stream))
          (t
           (when (float-fields x) (stream-write-char stream #\-))
           (if (zerop x)
               (progn (write-raw "0.0" stream)
                      (when marker (stream-write-char stream marker) (stream-write-char stream #\0)))
               (multiple-value-bind (digits k) (decimal-float-digits (abs x))
                 (let ((len (length digits)) (ax (abs x)))
                   (if (and (>= ax 1/1000) (< ax 10000000))
                       (progn
                         (cond ((<= k 0)
                                (write-raw "0." stream)
                                (dotimes (i (- k)) (stream-write-char stream #\0))
                                (write-raw digits stream))
                               ((>= k len)
                                (write-raw digits stream)
                                (dotimes (i (- k len)) (stream-write-char stream #\0))
                                (write-raw ".0" stream))
                               (t (write-raw (subseq digits 0 k) stream)
                                  (stream-write-char stream #\.)
                                  (write-raw (subseq digits k) stream)))
                         (when marker (stream-write-char stream marker) (stream-write-char stream #\0)))
                       (progn
                         (stream-write-char stream (char digits 0))
                         (stream-write-char stream #\.)
                         (if (> len 1) (write-raw (subseq digits 1) stream) (stream-write-char stream #\0))
                         (stream-write-char stream (or marker #\e))
                         (write-raw (integer-to-string (- k 1) 10) stream))))))))))

;;; ---- characters and strings

(defun print-character (c stream)
  "Write C literally or in escaped character syntax according to the printer controls."
  (if (or *print-escape* *print-readably*)
      (progn
        (write-raw "#\\" stream)
        ;; as SBCL: a space is #\  except when printing readably
        (let ((name (and (not (and (graphic-char-p c) (or (char/= c #\Space) (not *print-readably*)))) (char-name c))))
          (if name (write-raw name stream) (stream-write-char stream c))))
      (stream-write-char stream c)))

(defun print-string (s stream)
  "Write S literally or quote it and escape embedded quotes and backslashes."
  (if (or *print-escape* *print-readably*)
      (progn
        (stream-write-char stream #\")
        (dotimes (i (length s))
          (let ((c (char s i)))
            (when (or (char= c #\") (char= c #\\)) (stream-write-char stream #\\))
            (stream-write-char stream c)))
        (stream-write-char stream #\"))
      (dotimes (i (length s)) (stream-write-char stream (char s i)))))

;;; ---- symbols

(defun symbol-accessible? (symbol package)
  "Test whether lookup by name in PACKAGE finds this exact symbol."
  (multiple-value-bind (found status) (find-symbol (symbol-name symbol) package)
    (and status (eq found symbol))))

(defun print-symbol (symbol stream)
  "Write SYMBOL with the package or uninterned prefix required by the current controls."
  (let ((name (symbol-name symbol)) (package (symbol-package symbol)))
    (when (or *print-escape* *print-readably*)
      (cond ((null package)
             (when (or *print-gensym* *print-readably*) (write-raw "#:" stream)))
            ((eq package (find-package "KEYWORD")) (stream-write-char stream #\:))
            ((symbol-accessible? symbol *package*))
            (t (print-symbol-name (package-name package) stream)
               (if (eq (nth-value 1 (find-symbol name package)) :external)
                   (stream-write-char stream #\:)
                   (write-raw "::" stream)))))
    (print-symbol-name name stream)))

;; printing readably assumes the standard readtable, as the reader of the text will (SBCL too)
(defun readtable-case-now ()
  "Return the active readtable case, assuming :UPCASE for readable or early output."
  (if (and (not *print-readably*) (fboundp 'readtable-case)) (readtable-case *readtable*) :upcase))

(defun symbol-char-needs-escape (c)
  "Test whether syntax or case conversion could change C in an unescaped symbol name."
  ;; also a character the reader would change: lower case under :UPCASE, upper case under :DOWNCASE
  (or (member c '(#\( #\) #\' #\; #\" #\` #\, #\| #\\ #\:))
      (whitespace-char? c)
      (not (graphic-char-p c))
      (case (readtable-case-now)
        (:upcase (lower-case-p c))
        (:downcase (upper-case-p c))
        (t nil))))

(defun symbol-name-needs-escape (name)
  "Test whether NAME must be quoted to avoid tokenization or interpretation as a number."
  (or (= (length name) 0)
      (char= (char name 0) #\#)
      (dotimes (i (length name) nil) (when (symbol-char-needs-escape (char name i)) (return t)))
      (every (lambda (c) (char= c #\.)) name)
      (potential-number? name)))

(defun potential-number? (name)
  "Recognize numeric and potentially numeric names in the printer base."
  ;; CLHS 2.3.1.1: a token that could be a number in some implementation must be escaped
  (or (let ((*read-base* *print-base*)) (nth-value 1 (parse-number-token name)))
      (let ((n (length name)) (base *print-base*))
        (flet ((digit (c) (digit-char-p c (max base 10)))
               (letter (c) (and (alpha-char-p c) (not (digit-char-p c base)))))
          (and (> n 0)
               (every (lambda (c) (or (digit c) (alpha-char-p c) (find c "+-/.^_"))) name)
               (some #'digit name)
               (let ((c (char name 0))) (or (digit c) (find c "+-.^_")))
               (not (find (char name (- n 1)) "+-"))
               ;; a letter next to another letter is never a number marker
               (dotimes (i (- n 1) t)
                 (when (and (letter (char name i)) (letter (char name (+ i 1)))) (return nil))))))))

(defun print-symbol-name (name stream)
  "Write NAME with vertical-bar escaping or appropriate case conversion."
  (if (and (or *print-escape* *print-readably*) (symbol-name-needs-escape name))
      (progn
        (stream-write-char stream #\|)
        (dotimes (i (length name))
          (let ((c (char name i)))
            (when (or (char= c #\|) (char= c #\\)) (stream-write-char stream #\\))
            (stream-write-char stream c)))
        (stream-write-char stream #\|))
      ;; CLHS 22.1.3.3.2: *PRINT-CASE* applies to the characters the readtable case would
      ;; produce (upper case under :UPCASE, lower case under :DOWNCASE)
      (let* ((readtable-case (readtable-case-now))
             (invert (and (eq readtable-case :invert)
                          (not (and (some #'upper-case-p name) (some #'lower-case-p name)))))
             (start-of-word t))
        (dotimes (i (length name))
          (let* ((c (char name i))
                 (out (cond
                        (invert (cond ((upper-case-p c) (char-downcase c)) ((lower-case-p c) (char-upcase c)) (t c)))
                        ((and (eq readtable-case :upcase) (upper-case-p c))
                         (case *print-case*
                           (:downcase (char-downcase c))
                           (:capitalize (if start-of-word c (char-downcase c)))
                           (t c)))
                        ((and (eq readtable-case :downcase) (lower-case-p c))
                         (case *print-case*
                           (:upcase (char-upcase c))
                           (:capitalize (if start-of-word (char-upcase c) c))
                           (t c)))
                        (t c))))
            (setq start-of-word (not (alphanumericp c)))
            (stream-write-char stream out))))))



;;; ---- lists, vectors and arrays

(defun print-list (x stream)
  "Write a list with abbreviation limits and dotted notation for improper or shared tails."
  (if (and *print-level* (not *print-readably*) (>= *current-level* *print-level*))
      (stream-write-char stream #\#)
      (let ((*current-level* (+ *current-level* 1)))
        (stream-write-char stream #\()
        (let ((count 0) (tail x))
          (do () (nil)
            (when (and *print-length* (not *print-readably*) (>= count *print-length*))
              (write-raw "..." stream)
              (return))
            (output-object (car tail) stream)
            (setq count (+ count 1) tail (cdr tail))
            (cond ((null tail) (return))
                  ((or (atom tail)
                       (and *circle-table* (gethash tail *circle-table*)))
                   (write-raw " . " stream)
                   (output-object tail stream)
                   (return))
                  (t (stream-write-char stream #\Space)))))
        (stream-write-char stream #\)))))

(defun print-vector (v stream)
  "Write vector elements in #() syntax subject to abbreviation and readability controls."
  (cond ((and *print-readably* (not (eq (array-element-type v) t)))
         ;; #( and #nA read back as element type T: not similar (CLHS 22.1.3.7)
         (error 'print-not-readable :object v))
        ((and (not *print-array*) (not *print-readably*))
         (write-unreadable-object v stream t t nil))
        ((and *print-level* (not *print-readably*) (>= *current-level* *print-level*)) (stream-write-char stream #\#))
        (t (let ((*current-level* (+ *current-level* 1)))
             (write-raw "#(" stream)
             (dotimes (i (length v))
               (when (> i 0) (stream-write-char stream #\Space))
               (when (and *print-length* (not *print-readably*) (>= i *print-length*))
                 (write-raw "..." stream)
                 (return))
               (output-object (aref v i) stream))
             (stream-write-char stream #\))))))

(defun print-bit-vector (v stream)
  "Write V in #* syntax when showing array contents, otherwise print its identity."
  (if (or *print-array* *print-readably*)
      (progn (write-raw "#*" stream)
             (dotimes (i (length v)) (stream-write-char stream (if (eql (aref v i) 0) #\0 #\1))))
      (write-unreadable-object v stream t t nil)))

(defun dimensions-lost? (a)
  "Test whether a positive dimension following a zero would be lost in #nA notation."
  ;; #nA syntax cannot show the dimensions after a zero one: (0 2) prints as #2A(), which is (0 0)
  (let ((tail (member 0 (array-dimensions a))))
    (and tail (some #'plusp (cdr tail)))))

(defun print-array (a stream)
  "Write a rank-prefixed array in row-major order, rejecting lossy syntax in readable mode."
  (cond
    ((and *print-readably* (or (not (eq (array-element-type a) t)) (dimensions-lost? a)))
     ;; #( and #nA read back as element type T: not similar (CLHS 22.1.3.7); #2A() is 0 by 0
     (error 'print-not-readable :object a))
    ((and (not *print-array*) (not *print-readably*))
     (write-unreadable-object a stream t t nil))
    ;; an array beyond *PRINT-LEVEL* is just # (CLHS 22.1.3.4)
    ((and (array-dimensions a) *print-level* (not *print-readably*) (>= *current-level* *print-level*))
     (stream-write-char stream #\#))
    (t
      (let ((dims (array-dimensions a)) (index 0))
        (stream-write-char stream #\#)
        (write-decimal (length dims) stream)
        (stream-write-char stream #\A)
        (labels ((walk (dims)
                   (cond ((null dims) (output-object (row-major-aref a index) stream) (setq index (+ index 1)))
                         ((and *print-level* (not *print-readably*) (>= *current-level* *print-level*))
                          (stream-write-char stream #\#)
                          (setq index (+ index (fold-left #'* 1 dims))))
                         (t (let ((*current-level* (+ *current-level* 1)))
                              (stream-write-char stream #\()
                              (dotimes (i (car dims))
                                (when (> i 0) (stream-write-char stream #\Space))
                                (when (and *print-length* (not *print-readably*) (>= i *print-length*))
                                  (write-raw "..." stream)
                                  (setq index (+ index (* (- (car dims) i) (fold-left #'* 1 (cdr dims)))))
                                  (return))
                                (walk (cdr dims)))
                              (stream-write-char stream #\)))))))
          (walk dims))))))

;;; ---- functions and instances

(defun print-function-object (f stream)
  "Delegate funcallable instances to PRINT-OBJECT and describe other functions by name if known."
  ;; a funcallable instance (a generic function) is a standard object: PRINT-OBJECT prints it
  (when (and (funcallable-instance? f) (fboundp 'print-object))
    (return-from print-function-object (print-object f stream)))
  (let ((name (printed-function-name f)))
    (write-unreadable-object f stream nil nil
                              (lambda ()
                                (write-raw "FUNCTION" stream)
                                (when name (stream-write-char stream #\Space) (output-object name stream))))))

(defun printed-function-name (f)
  "Return NIL until function name lookup is available."
  (declare (ignore f)) nil)

(defun structure? (x)
  "Recognize instances whose first slot holds a simple-vector structure layout."
  (and (instance? x) (simple-vector-p (%object-ref x 0))))

(defun print-instance (x stream)
  "Select a custom, condition, restart or default representation for an instance."
  (cond ((not (structure? x)) (print-standard-object x stream))
        ((and (fboundp 'print-object-method?) (print-object-method? x)) (print-object x stream))
        ((typep x 'condition)
         (if (or *print-escape* *print-readably*)
             (write-unreadable-object x stream t t nil)
             (report-condition x stream)))
        ((typep x 'restart)
         (if (or *print-escape* *print-readably*)
             (write-unreadable-object x stream t t (lambda () (prin1 (restart-name x) stream)))
             (print-restart x stream)))
        ((typep x 'stream) (write-unreadable-object x stream t t nil))
        ((typep x 'hash-table)
         (write-unreadable-object x stream t t
                                   (lambda () (let ((*print-escape* t))
                                                (write-raw ":TEST " stream) (output-object (hash-table-test x) stream)
                                                (write-raw " :COUNT " stream) (output-object (hash-table-count x) stream)))))
        (t (let* ((layout (%object-ref x 0)) (printer (svref layout 5)))
             (cond ((eq printer :object) (print-object x stream))
                   (printer (funcall printer x stream *current-level*))
                   (t (print-structure-default x stream)))))))

(defun print-structure-default (x stream)
  "Write the structure name and keyword slot/value pairs in #S syntax, respecting print limits."
  (if (and *print-level* (not *print-readably*) (>= *current-level* *print-level*))
      (stream-write-char stream #\#)
      (let* ((*current-level* (+ *current-level* 1))
             (layout (%object-ref x 0)) (names (svref layout 4)) (i 1))
        (write-raw "#S(" stream)
        (output-object (svref layout 0) stream)
        (dolist (name names)
          (when (and *print-length* (not *print-readably*) (>= (- i 1) *print-length*))
            (write-raw " ..." stream)
            (return))
          (write-raw " :" stream)
          (let ((*print-escape* nil)) (print-symbol-name (symbol-name name) stream))
          (stream-write-char stream #\Space)
          (output-object (%object-ref x i) stream)
          (setq i (+ i 1)))
        (stream-write-char stream #\)))))

(defun print-standard-object (x stream)
  "Write the fallback unreadable INSTANCE description and object identity."
  (write-unreadable-object x stream nil t (lambda () (write-raw "INSTANCE" stream))))

;;; ---- the test harness's report line

(defun report-test-values (id values)
  "Emit a CLC-TEST console record for ID and VALUES, handling printer errors locally."
  (let ((*print-pretty* nil) (*print-circle* nil) (*print-readably* nil) (*print-escape* t)
        (*package* (find-package "COMMON-LISP-USER")))
    (bootstrap-write-string "CLC-TEST ")
    (write-fixnum id)
    (bootstrap-write-char #\Space)
    (handler-case (prin1 values *console*)
      (error (e) (bootstrap-write-string "#<error printing: ") (early-print (type-of e))
        (bootstrap-write-string " ") (early-print (condition-early-datum e)) (bootstrap-write-string ">")))
    (bootstrap-write-char #\Newline)))

(defun report-guarded (id thunk)
  "Run THUNK and report its result or an error message without aborting the test run."
  ;; an error in the test form is reported as "ERROR message", as the host side does, and the run
  ;; goes on
  (let ((result (handler-case (cons :ok (funcall thunk))
                  (error (e) (cons :error (handler-case (princ-to-string e)
                                            (error () "<unprintable condition>")))))))
    (if (eq (car result) :ok)
        (report-test-values id (cdr result))
        (progn (bootstrap-write-string "CLC-TEST ")
               (write-fixnum id)
               (bootstrap-write-string " ERROR ")
               (bootstrap-write-string (cdr result))
               (bootstrap-write-char #\Newline)))))
