;;; -*- mode: lisp; -*-
;;; The Lisp reader (CLHS 2, 23): readtables, the reader algorithm, token interpretation
;;; (numbers, symbols, package markers), the standard macro characters and the # dispatch
;;; macros, #n= / #n# labels and feature expressions.  Backquote is expanded at read time into
;;; LIST*, APPEND and QUOTE forms (CLHS 2.4.6.1 allows that).

(in-package "DJOS-SYSTEM")

(defstruct (readtable (:conc-name readtable/)
                      (:constructor make-readtable) (:copier nil) (:predicate readtablep))
  "Reader syntax, macro character handlers and case conversion rules for parsing Lisp input."
  (%case :upcase)                 ; READTABLE-CASE, which checks its arguments
  (syntax (%make-vector 256) :read-only t)     ; per character: :whitespace :constituent :terminating
                                  ; :non-terminating :single-escape :multiple-escape :invalid
  (macros (%make-vector 256) :read-only t)     ; reader macro function per character
  (dispatch nil)                  ; alist (char . simple-vector 256 of sub-character functions)
  (wide nil))                     ; characters from code 256 up: alist (char syntax . macro), and
                                  ; ((disp-char . sub-char) . function) for their dispatch functions

;;; Characters below 256 are looked up in the vectors, the rest in WIDE (a wide character not there
;;; is a constituent with no macro function).
(defun wide-entry (char readtable)
  "Find the syntax and macro entry for a character outside the byte range."
  (assoc char (readtable/wide readtable)))

(defun set-syntax (readtable char syntax)
  "Store the syntax class of CHAR, creating a wide-character entry if needed."
  (let ((code (char-code char)))
    (if (< code 256)
        (%svset (readtable/syntax readtable) code syntax)
        (let ((entry (wide-entry char readtable)))
          (if entry
              (setf (car (cdr entry)) syntax)
              (setf (readtable/wide readtable) (cons (list* char syntax nil) (readtable/wide readtable))))))))

(defun reader-macro-function (char readtable)
  "Look up the reader function for CHAR without consulting its syntax class."
  (let ((code (char-code char)))
    (if (< code 256) (svref (readtable/macros readtable) code) (cddr (wide-entry char readtable)))))

(defun set-reader-macro-function (readtable char function)
  "Store FUNCTION for CHAR without changing an existing syntax class."
  (let ((code (char-code char)))
    (if (< code 256)
        (%svset (readtable/macros readtable) code function)
        (let ((entry (wide-entry char readtable)))
          (if entry
              (setf (cdr (cdr entry)) function)
              (setf (readtable/wide readtable)
                    (cons (list* char :constituent function) (readtable/wide readtable))))))))

(defun sub-function (disp-char sub-char readtable)
  "Look up a dispatch handler using an already normalized subcharacter."
  (let ((code (char-code sub-char)))
    (if (< code 256)
        (svref (dispatch-table disp-char readtable) code)
        (progn (dispatch-table disp-char readtable)
               (cdr (assoc (cons disp-char sub-char) (readtable/wide readtable) :test #'equal))))))

(defun set-sub-function (disp-char sub-char readtable function)
  "Install FUNCTION in the byte table or wide dispatch alist for DISP-CHAR."
  (let ((code (char-code sub-char)) (table (dispatch-table disp-char readtable)))
    (if (< code 256)
        (%svset table code function)
        (let ((entry (assoc (cons disp-char sub-char) (readtable/wide readtable) :test #'equal)))
          (if entry
              (setf (cdr entry) function)
              (setf (readtable/wide readtable)
                    (cons (cons (cons disp-char sub-char) function) (readtable/wide readtable))))))))

(defun readtable-case (readtable)
  "Return the case conversion mode for unescaped token characters."
  (unless (readtablep readtable) (error 'type-error :datum readtable :expected-type 'readtable))
  (readtable/%case readtable))

(defun (setf readtable-case) (case readtable)
  "Set and return the validated case conversion mode of READTABLE."
  (unless (readtablep readtable) (error 'type-error :datum readtable :expected-type 'readtable))
  (unless (member case '(:upcase :downcase :preserve :invert))
    (error 'type-error :datum case :expected-type '(member :upcase :downcase :preserve :invert)))
  (setf (readtable/%case readtable) case))

(defvar *read-base* 10
  "Default radix for integer and ratio tokens without a radix prefix.")
(defvar *read-eval* t
  "Whether the #. reader macro may evaluate the form it reads.")
(defvar *read-suppress* nil
  "When true, consume input for a skipped form without interpreting ordinary tokens.")
(defvar *features* '(:common-lisp :ansi-cl :djos :sb-thread :x86-64 :64-bit :ieee-floating-point :little-endian)
  "Feature names tested by the #+ and #- conditional reader macros.")
(defvar *labels* nil
  "Associations from #n= numbers to placeholder/object pairs for the current read.")            ; #n= labels: alist n -> (placeholder . object)
(defvar *backquote-depth* 0
  "Number of enclosing backquotes not cancelled by commas.")

(defun syntax (char readtable)
  "Return the syntax class of CHAR, treating unknown wide characters as constituents."
  (let ((code (char-code char)))
    (if (< code 256)
        (svref (readtable/syntax readtable) code)
        (let ((entry (wide-entry char readtable))) (if entry (cadr entry) :constituent)))))

(defun init-readtable (rt)
  "Populate RT with the standard character syntax, macros and dispatch handlers."
  (let ((syntax (readtable/syntax rt)) (macros (readtable/macros rt)))
    (dotimes (i 256)
      (%svset syntax i (if (or (< i 32) (= i 127)) :invalid :constituent))
      (%svset macros i nil))
    (dolist (c '(9 10 11 12 13 32)) (%svset syntax c :whitespace))
    ;; backspace and rubout are constituents with the invalid trait (CLHS 2.1.4.2)
    (%svset syntax (char-code #\\) :single-escape)
    (%svset syntax (char-code #\|) :multiple-escape)
    (flet ((macro (char function terminating)
             (%svset syntax (char-code char) (if terminating :terminating :non-terminating))
             (%svset macros (char-code char) function)))
      (macro #\( #'read-list t)
      (macro #\) #'read-right-paren t)
      (macro #\' #'read-quote t)
      (macro #\; #'read-comment t)
      (macro #\" #'read-string t)
      (macro #\` #'read-backquote t)
      (macro #\, #'read-comma t)
      (macro #\# #'read-dispatch nil))
    (let ((table (%make-vector 256)))
      (dotimes (i 256) (%svset table i nil))
      (setf (readtable/dispatch rt) (list (cons #\# table)))
      (flet ((sub (char function) (%svset table (char-code (char-upcase char)) function)))
        (sub #\\ #'read-sharp-backslash)
        (sub #\' #'read-sharp-quote)
        (sub #\( #'read-sharp-paren)
        (sub #\* #'read-sharp-star)
        (sub #\: #'read-sharp-colon)
        (sub #\. #'read-sharp-dot)
        (sub #\b #'read-sharp-b)
        (sub #\o #'read-sharp-o)
        (sub #\x #'read-sharp-x)
        (sub #\r #'read-sharp-r)
        (sub #\c #'read-sharp-c)
        (sub #\a #'read-sharp-a)
        (sub #\s #'read-sharp-s)
        (sub #\p #'read-sharp-p)
        (sub #\+ #'read-sharp-plus)
        (sub #\- #'read-sharp-minus)
        (sub #\| #'read-sharp-bar)
        (sub #\= #'read-sharp-equal)
        (sub #\# #'read-sharp-sharp)))
    rt))

(defvar *standard-readtable* nil
  "Cached template for copies of the standard reader syntax.")
(defun standard-readtable ()
  "Return the shared standard readtable, initializing it on first use."
  (or *standard-readtable* (setq *standard-readtable* (init-readtable (make-readtable)))))

(defun copy-readtable (&optional (from *readtable*) to)
  "Copy FROM into TO or a new readtable; NIL as FROM selects standard syntax."
  (let* ((from (or from (standard-readtable)))
         (to (or to (make-readtable))))
    (setf (readtable-case to) (readtable-case from))
    (dotimes (i 256)
      (%svset (readtable/syntax to) i (svref (readtable/syntax from) i))
      (%svset (readtable/macros to) i (svref (readtable/macros from) i)))
    (setf (readtable/dispatch to)
          (mapcar (lambda (entry) (cons (car entry) (copy-seq (cdr entry)))) (readtable/dispatch from)))
    (setf (readtable/wide to)
          (mapcar (lambda (entry) (if (consp (car entry)) (cons (car entry) (cdr entry)) (list* (car entry) (cadr entry) (cddr entry))))
                  (readtable/wide from)))
    to))

(defun designated-readtable (rt)
  "Resolve NIL to the standard readtable and otherwise return RT unchanged."
  (if (null rt) (standard-readtable) rt))

(defun set-syntax-from-char (to-char from-char &optional (to-readtable *readtable*) from-readtable)
  "Copy syntax and macro behavior from FROM-CHAR to TO-CHAR and return T."
  (let ((from (designated-readtable from-readtable)))
    (set-syntax to-readtable to-char (syntax from-char from))
    (set-reader-macro-function to-readtable to-char (reader-macro-function from-char from))
    (let ((dispatch (assoc from-char (readtable/dispatch from))))
      (when dispatch
        (setf (readtable/dispatch to-readtable)
              (cons (cons to-char (copy-seq (cdr dispatch))) (readtable/dispatch to-readtable)))))
    t))

(defun set-macro-character (char function &optional non-terminating-p (readtable *readtable*))
  "Install FUNCTION for CHAR with the requested termination behavior and return T."
  (set-syntax readtable char (if non-terminating-p :non-terminating :terminating))
  (set-reader-macro-function readtable char function)
  t)

(defun get-macro-character (char &optional readtable)
  "Return the reader function for CHAR and whether it is non-terminating."
  (let* ((rt (designated-readtable (or readtable *readtable*))) (syntax (syntax char rt)))
    (if (member syntax '(:terminating :non-terminating))
        (values (reader-macro-function char rt) (eq syntax :non-terminating))
        (values nil nil))))

(defun make-dispatch-macro-character (char &optional non-terminating-p (readtable *readtable*))
  "Give CHAR a fresh dispatch vector and install the dispatch reader."
  (let ((table (%make-vector 256)))
    (dotimes (i 256) (%svset table i nil))
    (setf (readtable/dispatch readtable) (cons (cons char table) (readtable/dispatch readtable)))
    (set-macro-character char #'read-dispatch non-terminating-p readtable)))

(defun dispatch-table (char readtable)
  "Return the dispatch vector for CHAR or signal an error if none exists."
  (or (cdr (assoc char (readtable/dispatch readtable)))
      (error "~S is not a dispatching macro character." char)))

(defun set-dispatch-macro-character (disp-char sub-char function &optional (readtable *readtable*))
  "Register FUNCTION under the uppercase form of SUB-CHAR and return T."
  (set-sub-function disp-char (char-upcase sub-char) readtable function)
  t)

(defun get-dispatch-macro-character (disp-char sub-char &optional readtable)
  "Look up a dispatch function ignoring subcharacter case; digits return NIL."
  (let ((rt (designated-readtable (or readtable *readtable*))))
    (if (digit-char-p sub-char) nil (sub-function disp-char (char-upcase sub-char) rt))))

;;; ---- the reader algorithm (CLHS 2.2)

(defun signal-reader-error (stream control &rest arguments)
  "Signal a formatted SIMPLE-READER-ERROR associated with STREAM."
  (error 'simple-reader-error :stream stream :format-control control :format-arguments arguments))

(defvar *preserve-whitespace* nil
  "Whether to push back whitespace that terminates a token.")

(defun read (&optional stream (eof-error-p t) eof-value recursive-p)
  "Read one object from STREAM, resolving label references at the outermost read."
  (let ((s (resolve-input-stream stream)))
    (if recursive-p
        (read-object s eof-error-p eof-value t)
        (let ((*labels* nil) (*preserve-whitespace* nil))
          (let ((object (read-object s eof-error-p eof-value nil)))
            (if *labels* (patch-labels object) object))))))

(defun read-preserving-whitespace (&optional stream (eof-error-p t) eof-value recursive-p)
  "Read one object like READ but leave token-terminating whitespace on STREAM."
  (let ((s (resolve-input-stream stream)))
    (if recursive-p
        (let ((*preserve-whitespace* t)) (read-object s eof-error-p eof-value t))
        (let ((*labels* nil) (*preserve-whitespace* t))
          (let ((object (read-object s eof-error-p eof-value nil)))
            (if *labels* (patch-labels object) object))))))

(defvar *eof-marker* (make-symbol "EOF")
  "Private sentinel distinguishing end of input from any object read.")

(defun read-object (stream eof-error-p eof-value recursive-p)
  "Reads one object, skipping macro characters that return no values."
  (do () (nil)
    (multiple-value-bind (object found) (read-1 stream)
      (cond ((eq object *eof-marker*)
             (return (if (or eof-error-p recursive-p)
                         (error 'end-of-file :stream stream)
                         eof-value)))
            (found (return object))))))

(defun read-1 (stream &optional first)
  "Read one token or macro starting with FIRST if already consumed. Return the object and
T, NIL and NIL if a macro returned no values, or the EOF marker."
  (let ((rt *readtable*))
    (do () (nil)
      (let ((c (or first (stream-read-char stream))))
        (setq first nil)
        (when (null c) (return (values *eof-marker* t)))
        (let ((syntax (syntax c rt)))
          (case syntax
            (:whitespace)
            (:invalid (signal-reader-error stream "Invalid character ~S." c))
            ((:terminating :non-terminating)
             (let ((values (multiple-value-list (funcall (reader-macro-function c rt) stream c))))
               (return (if values (values (car values) t) (values nil nil)))))
            (t (return (values (read-token stream c rt) t)))))))))

(defun read-token-chars (stream first rt)
  "(values string escaped-flags any-escape): the characters of a token, with case conversion."
  (let ((chars (make-array 16 :element-type 'character :fill-pointer 0 :adjustable t))
        (escapes (make-array 16 :fill-pointer 0 :adjustable t))
        (any-escape nil))
    (do ((c first (stream-read-char stream))) ((null c))
      (let ((syntax (syntax c rt)))
        (case syntax
          (:single-escape
           (let ((next (stream-read-char stream)))
             (unless next (error 'end-of-file :stream stream))
             (vector-push-extend next chars) (vector-push-extend t escapes) (setq any-escape t)))
          (:multiple-escape
           (setq any-escape t)
           (do () (nil)
             (let ((next (stream-read-char stream)))
               (unless next (error 'end-of-file :stream stream))
               (case (syntax next rt)
                 (:multiple-escape (return))
                 (:single-escape
                  (let ((n2 (stream-read-char stream)))
                    (unless n2 (error 'end-of-file :stream stream))
                    (vector-push-extend n2 chars) (vector-push-extend t escapes)))
                 (t (vector-push-extend next chars) (vector-push-extend t escapes))))))
          (:whitespace
           ;; READ discards the whitespace ending a token; READ-PRESERVING-WHITESPACE keeps it
           (when *preserve-whitespace* (stream-unread-char stream c))
           (return))
          (:terminating
           (stream-unread-char stream c)
           (return))
          (:invalid (signal-reader-error stream "Invalid character ~S." c))
          (t (vector-push-extend c chars) (vector-push-extend nil escapes)))))
    (apply-readtable-case chars escapes (readtable-case rt))
    (values (coerce chars 'simple-string) escapes any-escape)))

(defun apply-readtable-case (chars escapes case)
  "Convert unescaped characters in place according to the readtable case mode."
  (case case
    (:upcase (dotimes (i (length chars)) (unless (aref escapes i) (setf (aref chars i) (char-upcase (aref chars i))))))
    (:downcase (dotimes (i (length chars)) (unless (aref escapes i) (setf (aref chars i) (char-downcase (aref chars i))))))
    (:preserve nil)
    (:invert
     (let ((upper nil) (lower nil))
       (dotimes (i (length chars))
         (unless (aref escapes i)
           (when (upper-case-p (aref chars i)) (setq upper t))
           (when (lower-case-p (aref chars i)) (setq lower t))))
       (unless (and upper lower)
         (dotimes (i (length chars))
           (unless (aref escapes i)
             (let ((c (aref chars i)))
               (setf (aref chars i) (if (upper-case-p c) (char-downcase c) (char-upcase c)))))))))))

(defun read-token (stream first rt)
  "Interpret a token starting with FIRST as a number or symbol, rejecting stray dots."
  (multiple-value-bind (name escapes any-escape) (read-token-chars stream first rt)
    (unless (or any-escape *read-suppress*)
      (multiple-value-bind (number ok) (parse-number-token name)
        (case ok
          (:zero-denominator (signal-reader-error stream "Zero denominator in ~S." name))
          (:float-overflow (signal-reader-error stream "~A is too large for a float of its format." name)))
        (when ok (return-from read-token number))))
    (cond (*read-suppress* nil)
          ((and (not any-escape) (> (length name) 0) (every (lambda (c) (char= c #\.)) name))
           (if (= (length name) 1)
               (signal-reader-error stream "Dot context error.")
               (signal-reader-error stream "Too many dots: ~S" name)))
          (t (intern-token stream name escapes)))))

(defun intern-token (stream name escapes)
  "Resolve NAME using unescaped package markers and check external symbol access."
  (let ((colon nil) (double nil))
    (dotimes (i (length name))
      (when (and (char= (char name i) #\:) (not (aref escapes i)))
        (cond ((null colon) (setq colon i))
              ((and (= i (+ colon 1)) (not double)) (setq double t))
              (t (signal-reader-error stream "Too many colons in ~S." name)))))
    (cond ((null colon) (values (intern name *package*)))
          ((= colon 0) (values (intern (subseq name (if double 2 1)) "KEYWORD")))
          (t (let* ((package-name (subseq name 0 colon))
                    (symbol-name (subseq name (+ colon (if double 2 1))))
                    (package (find-package package-name)))
               (unless package
                 (error 'simple-reader-package-error :stream stream :package package-name
                        :format-control "Package ~A does not exist." :format-arguments (list package-name)))
               (if double
                   (values (intern symbol-name package))
                   (multiple-value-bind (symbol status) (find-symbol symbol-name package)
                     (cond ((eq status :external) symbol)
                           ((eq package (find-package "KEYWORD")) (values (intern symbol-name package)))
                           (t (error 'simple-reader-package-error :stream stream :package package
                                     :format-control "Symbol ~S is not external in ~A."
                                     :format-arguments (list symbol-name (package-name package))))))))))))

;;; ---- numbers (CLHS 2.3.1)

(defun parse-number-token (token)
  "Return a number and T, two NILs for a non-number, or NIL and the reason why a number's syntax has
no value: :ZERO-DENOMINATOR or :FLOAT-OVERFLOW."
  (let ((n (length token)))
    (if (= n 0)
        (values nil nil)
        (multiple-value-bind (number ok) (parse-integer-or-ratio token *read-base*)
          (if ok
              (values number ok)
              (multiple-value-bind (number ok) (parse-float-token token)
                (values number ok)))))))

(defun digits? (token start end base)
  "True if the characters of TOKEN from START below END are all digits in BASE."
  (do ((k start (+ k 1))) ((>= k end) t)
    (unless (digit-char-p (char token k) base) (return nil))))

(defun parse-integer-or-ratio (token base)
  "Parse a signed rational, returning a second value of T or :ZERO-DENOMINATOR on recognition."
  (let* ((n (length token)) (i 0) (sign 1))
    (when (member (char token 0) '(#\+ #\-))
      (when (char= (char token 0) #\-) (setq sign -1))
      (setq i 1))
    (when (>= i n) (return-from parse-integer-or-ratio nil))
    ;; decimal integer with a trailing point
    (when (and (char= (char token (- n 1)) #\.) (> (- n 1) i)
               (digits? token i (- n 1) 10))
      (return-from parse-integer-or-ratio
        (values (* sign (digits-value token i (- n 1) 10)) t)))
    (let ((slash (position #\/ token)))
      (if slash
          (when (and (> slash i) (< (+ slash 1) n)
                     (digits? token i slash base)
                     (digits? token (+ slash 1) n base))
            (let ((d (digits-value token (+ slash 1) n base)))
              (if (zerop d)
                  (values nil :zero-denominator)
                  (values (/ (* sign (digits-value token i slash base)) d) t))))
          (when (digits? token i n base)
            (values (* sign (digits-value token i n base)) t))))))

(defun digits-value (token start end base)
  "Accumulate the unsigned value of validated digits from START up to but excluding END."
  (let ((v 0))
    (do ((k start (+ k 1))) ((>= k end) v)
      (setq v (+ (* v base) (digit-char-p (char token k) base))))))

(defun parse-float-token (token)
  "Parse a decimal float token with optional sign and exponent.  The second value is T on success,
:FLOAT-OVERFLOW for a float too large for its format, or NIL if TOKEN is no float."
  (let* ((n (length token)) (i 0) (sign 1)
         (int-start 0) (int-end 0) (frac-start 0) (frac-end 0) (marker nil) (exponent 0))
    (when (member (char token 0) '(#\+ #\-))
      (when (char= (char token 0) #\-) (setq sign -1))
      (setq i 1))
    (setq int-start i)
    (do () ((or (>= i n) (not (digit-char-p (char token i) 10)))) (setq i (+ i 1)))
    (setq int-end i)
    (when (and (< i n) (char= (char token i) #\.))
      (setq i (+ i 1) frac-start i)
      (do () ((or (>= i n) (not (digit-char-p (char token i) 10)))) (setq i (+ i 1)))
      (setq frac-end i))
    (when (and (< i n) (member (char-upcase (char token i)) '(#\E #\S #\F #\D #\L)))
      (setq marker (char-upcase (char token i)) i (+ i 1))
      (let ((esign 1) (estart 0))
        (when (and (< i n) (member (char token i) '(#\+ #\-)))
          (when (char= (char token i) #\-) (setq esign -1))
          (setq i (+ i 1)))
        (setq estart i)
        (do () ((or (>= i n) (not (digit-char-p (char token i) 10)))) (setq i (+ i 1)))
        (when (= estart i) (return-from parse-float-token nil))
        (setq exponent (* esign (digits-value token estart i 10)))))
    (when (< i n) (return-from parse-float-token nil))
    (let ((int-digits (- int-end int-start)) (frac-digits (- frac-end frac-start)))
      ;; a float needs fraction digits, or an exponent after some digits
      (unless (or (> frac-digits 0) (and marker (> (+ int-digits frac-digits) 0)))
        (return-from parse-float-token nil))
      (let* ((mantissa (+ (* (if (> int-digits 0) (digits-value token int-start int-end 10) 0) (expt 10 frac-digits))
                          (if (> frac-digits 0) (digits-value token frac-start frac-end 10) 0)))
             (scale (- exponent frac-digits))
             ;; the decimal point's place, which bounds the value before EXPT makes a huge integer
             (magnitude (+ scale int-digits frac-digits))
             (double (case marker
                       ((#\D #\L) t)
                       ((#\S #\F) nil)
                       (t (member *read-default-float-format* '(double-float long-float))))))
        (cond ((zerop mantissa)
               (let ((f (rational-to-float 0 (and double t)))) (values (if (minusp sign) (float-negate f) f) t)))
              ((> scale 400) (values nil :float-overflow))
              (t (handler-case
                     ;; below 1E-400 every value rounds as 1E-400 does
                     (values (rational-to-float (* sign (if (< magnitude -400) (expt 10 -400) (* mantissa (expt 10 scale))))
                                                (and double t))
                             t)
                   (floating-point-overflow () (values nil :float-overflow)))))))))

;;; ---- standard macro characters

(defun read-right-paren (stream char)
  "Signal a reader error for an unmatched closing parenthesis."
  (declare (ignore char))
  (signal-reader-error stream "Unmatched close parenthesis."))

(defun skip-whitespace (stream)
  "Consume and return the next non-whitespace character, or NIL at end of input."
  (do ((c (stream-read-char stream) (stream-read-char stream)))
      ((or (null c) (not (eq (syntax c *readtable*) :whitespace))) c)))

(defun read-list (stream char)
  "Read a parenthesized list, permitting a final dotted tail."
  (declare (ignore char))
  (read-delimited stream #\) t))

(defun read-delimited (stream end dotted-ok)
  "Collect objects through END, allowing dotted syntax only when DOTTED-OK is true."
  (let ((result nil) (tail nil))
    (do () (nil)
      (let ((c (skip-whitespace stream)))
        (cond ((null c) (error 'end-of-file :stream stream))
              ;; with *READ-SUPPRESS* a list reads as NIL, dots and all (CLHS 2.4.1)
              ((char= c end) (return (if *read-suppress* nil result)))
              ((and dotted-ok (not *read-suppress*) (char= c #\.) (dot-alone? stream))
               (when (null result) (signal-reader-error stream "Nothing before . in list."))
               (let ((last (read-object stream t nil t)))
                 (rplacd tail last)
                 (let ((close (skip-whitespace-and-macros stream)))
                   (unless (and close (char= close end)) (signal-reader-error stream "More than one object after . in list."))
                   (return result))))
              (t (multiple-value-bind (object found) (read-1 stream c)
                   (when (eq object *eof-marker*) (error 'end-of-file :stream stream))
                   (when found
                     (let ((cell (list object)))
                       (if tail (rplacd tail cell) (setq result cell))
                       (setq tail cell))))))))))

(defun skip-whitespace-and-macros (stream)
  "Skip whitespace and no-value macros after a dotted tail and return the next character."
  ;; after the object following a dot: skip whitespace and comments
  (do ((c (skip-whitespace stream) (skip-whitespace stream)))
      ((not (and c
                 (member (syntax c *readtable*) '(:terminating :non-terminating))
                 (not (char= c #\)))))
       c)
    (let ((values (multiple-value-list (funcall (reader-macro-function c *readtable*) stream c))))
      (when values (signal-reader-error stream "More than one object after . in list.")))))

(defun dot-alone? (stream)
  "Test whether the just-read dot ends a token. Only unread the lookahead, never the dot."
  (let ((next (stream-read-char stream)))
    (cond ((null next) t)
          ((member (syntax next *readtable*) '(:whitespace :terminating)) (stream-unread-char stream next) t)
          (t (stream-unread-char stream next) nil))))

(defun read-delimited-list (char &optional stream recursive-p)
  "Read objects into a list through the delimiter CHAR without dotted-tail syntax."
  (declare (ignore recursive-p))
  (read-delimited (resolve-input-stream stream) char nil))

(defun read-quote (stream char)
  "Wrap the next object in a QUOTE form."
  (declare (ignore char))
  (list 'quote (read-object stream t nil t)))

(defun read-comment (stream char)
  "Skip through the next newline or end of input and return no values."
  (declare (ignore char))
  (do ((c (stream-read-char stream) (stream-read-char stream)))
      ((or (null c) (char= c #\Newline))))
  (values))

(defun read-string-run (stream char)
  "The characters of STREAM before the next CHAR, escape or end, taken at once when STREAM reads a simple
character string (D231); otherwise an empty string, with nothing read."
  (if (and (string-input-buffer? stream) (not (stream/pending stream))
           (simple-character-string? (string-input-buffer/string stream)))
      (let* ((string (string-input-buffer/string stream)) (rt *readtable*)
             (start (string-input-buffer/index stream)) (end (string-input-buffer/end stream))
             (lines (stream/line-number stream)) (i start))
        (do () ((or (>= i end) (char= (schar string i) char) (eq (syntax (schar string i) rt) :single-escape)))
          (when (char= (schar string i) #\Newline) (setq lines (+ lines 1)))
          (setq i (+ i 1)))
        (setf (string-input-buffer/index stream) i (stream/line-number stream) lines)
        (subseq string start i))
      (make-string 0)))

(defun read-string (stream char)
  "Read a string literal, taking singly escaped characters literally."
  (let ((run (read-string-run stream char)) (c (stream-read-char stream)))
    (if (and c (char= c char))
        run
        (let ((buffer (make-array (+ 16 (* 2 (length run))) :element-type 'character :fill-pointer (length run)
                                                            :adjustable t)))
          (replace buffer run)
          (do ((c c (stream-read-char stream)))
              ((and c (char= c char)) (coerce buffer 'simple-string))
            (cond ((null c) (error 'end-of-file :stream stream))
                  ((eq (syntax c *readtable*) :single-escape)
                   (let ((next (stream-read-char stream)))
                     (unless next (error 'end-of-file :stream stream))
                     (vector-push-extend next buffer)))
                  (t (vector-push-extend c buffer))))))))

;;; backquote

(defun read-backquote (stream char)
  "Read one form at increased backquote depth and expand it immediately."
  (declare (ignore char))
  (let ((form (let ((*backquote-depth* (+ *backquote-depth* 1))) (read-object stream t nil t))))
    (backquote-expand form)))

(defun read-comma (stream char)
  "Mark an ordinary or splicing unquote and read its operand one backquote level out."
  (declare (ignore char))
  (when (<= *backquote-depth* 0)
    (unless *read-suppress* (signal-reader-error stream "Comma not inside a backquote.")))
  (let* ((next (stream-read-char stream))
         (kind (cond ((eql next #\@) '%unquote-splicing)
                     ((eql next #\.) '%unquote-nsplicing)
                     (t (when next (stream-unread-char stream next)) '%unquote))))
    (list kind (let ((*backquote-depth* (- *backquote-depth* 1))) (read-object stream t nil t)))))

(defun unquote? (x)
  "Recognize the internal forms produced by comma, comma-at and comma-dot."
  (and (consp x) (member (car x) '(%unquote %unquote-splicing %unquote-nsplicing))))

(defun backquote-expand (x)
  "Translate a backquoted object into code, rejecting top-level splicing."
  (cond ((and (consp x) (eq (car x) '%unquote)) (second x))
        ((unquote? x) (error 'simple-reader-error :format-control ",@ after backquote in ~S." :format-arguments (list x)))
        ((consp x) (backquote-list x))
        ((simple-vector-p x) (list 'apply '#'vector (backquote-list (coerce x 'list))))
        ((or (symbolp x) (consp x)) (list 'quote x))
        (t x)))

(defun backquote-list (x)
  "Assemble list-building forms for a backquoted list, including splices and dotted tails."
  ;; (append piece1 piece2 ... tail)
  (let ((pieces nil))
    (do ((x x (cdr x))) ((null x))
      (cond ((or (atom x) (eq (car x) '%unquote))
             ;; dotted tail, or `(a . ,b)
             (push (backquote-expand x) pieces)
             (return))
            ((and (consp (car x)) (eq (caar x) '%unquote-splicing))
             (push (list 'copy-list (second (car x))) pieces))
            ((and (consp (car x)) (eq (caar x) '%unquote-nsplicing))
             (push (second (car x)) pieces))
            (t (push (list 'list (backquote-expand (car x))) pieces))))
    (setq pieces (nreverse pieces))
    (if (and pieces (null (cdr pieces)) (consp (car pieces)) (eq (caar pieces) 'list))
        (car pieces)
        (cons 'append pieces))))

;;; ---- # dispatch

(defun read-dispatch (stream char)
  "Read an optional decimal parameter and call the handler for the next subcharacter."
  (let ((parameter nil) (sub nil))
    (do () (nil)
      (let ((c (stream-read-char stream)))
        (unless c (error 'end-of-file :stream stream))
        (let ((d (digit-char-p c 10)))
          (if d
              (setq parameter (+ (* (or parameter 0) 10) d))
              (progn (setq sub c) (return))))))
    (let ((function (sub-function char (char-upcase sub) *readtable*)))
      (unless function (signal-reader-error stream "No dispatch function for #~A." sub))
      (funcall function stream sub parameter))))

(defun read-extended-token (stream)
  "Read the next token as a string using the readtable case mode, or return an empty string at EOF."
  (let ((c (stream-read-char stream)))
    (if (null c) "" (values (read-token-chars stream c *readtable*)))))

(defun read-sharp-backslash (stream sub parameter)
  "Read a character literal, resolving a multi-character name with NAME-CHAR."
  (declare (ignore sub parameter))
  (let ((first (stream-read-char stream)))
    (unless first (error 'end-of-file :stream stream))
    (let ((next (stream-read-char stream)))
      (if (or (null next) (not (member (syntax next *readtable*) '(:constituent :non-terminating :single-escape :multiple-escape))))
          (progn (when next (stream-unread-char stream next)) (if *read-suppress* nil first))
          (let ((rest (let ((*readtable* (reader-case-preserving *readtable*)))
                        (read-token-chars stream next *readtable*))))
            (if *read-suppress*
                nil
                (let ((name (concatenate 'string (string first) rest)))
                  (or (name-char name) (signal-reader-error stream "Unknown character name ~S." name)))))))))

(defun reader-case-preserving (rt)
  "Return RT if it preserves case, otherwise a case-preserving copy."
  (if (eq (readtable-case rt) :preserve) rt (let ((copy (copy-readtable rt))) (setf (readtable-case copy) :preserve) copy)))

(defun read-sharp-quote (stream sub parameter)
  "Wrap the next object in a FUNCTION form unless reading is suppressed."
  (declare (ignore sub parameter))
  (let ((object (read-object stream t nil t)))
    (if *read-suppress* nil (list 'function object))))

(defun read-sharp-paren (stream sub parameter)
  "Read a simple vector and repeat its last supplied element to fill an explicit length."
  (declare (ignore sub))
  (let ((elements (read-delimited stream #\) nil)))
    (cond (*read-suppress* nil)
          ((null parameter) (coerce elements 'simple-vector))
          (t (let ((v (%make-vector parameter)) (last nil))
               (when (> (length elements) parameter) (signal-reader-error stream "Too many elements in #~D(...)." parameter))
               (dotimes (i parameter v)
                 (when elements (setq last (pop elements)))
                 (%svset v i last)))))))

(defun read-sharp-star (stream sub parameter)
  "Read a bit vector, extending the final bit to the requested length if necessary."
  (declare (ignore sub))
  (let* ((token (read-extended-token stream))
         (bits (if *read-suppress* '() (map 'list (lambda (c) (case c (#\0 0) (#\1 1) (t (signal-reader-error stream "Bad bit ~S." c)))) token))))
    (cond (*read-suppress* nil)
          ((null parameter) (make-array (length bits) :element-type 'bit :initial-contents bits))
          (t (when (and (null bits) (> parameter 0)) (signal-reader-error stream "#~D* needs at least one bit." parameter))
             (when (> (length bits) parameter) (signal-reader-error stream "Too many bits."))
             (let ((v (make-array parameter :element-type 'bit :initial-element (if bits (car (last bits)) 0))))
               (let ((i 0)) (dolist (b bits) (setf (aref v i) b) (setq i (+ i 1))))
               v)))))

(defun read-sharp-colon (stream sub parameter)
  "Make a fresh uninterned symbol from the next token, rejecting package markers."
  (declare (ignore sub parameter))
  (let ((c (stream-read-char stream)))
    (multiple-value-bind (name escapes) (if c (read-token-chars stream c *readtable*) (values "" #()))
      (cond (*read-suppress* nil)
            ;; a package marker in the name is an error (CLHS 2.4.8.5)
            ((dotimes (i (length name) nil)
               (when (and (char= (char name i) #\:) (not (aref escapes i))) (return t)))
             (signal-reader-error stream "Package marker in the uninterned symbol #:~A." name))
            (t (make-symbol name))))))

(defun read-sharp-dot (stream sub parameter)
  "Read and evaluate a form when permitted by *READ-EVAL* and *READ-SUPPRESS*."
  (declare (ignore sub parameter))
  (let ((form (read-object stream t nil t)))
    (cond (*read-suppress* nil)
          ((not *read-eval*) (signal-reader-error stream "#. while *READ-EVAL* is false."))
          (t (eval form)))))

(defun read-radix (stream base)
  "Read a rational token in BASE and signal a reader error on invalid syntax or a zero denominator."
  (let ((token (read-extended-token stream)))
    (if *read-suppress*
        nil
        (multiple-value-bind (value ok) (parse-integer-or-ratio token base)
          (if (and ok (not (eq ok :zero-denominator))) value (signal-reader-error stream "Bad number ~S in radix ~D." token base))))))

(defun read-sharp-b (stream sub parameter)
  "Read a binary integer or ratio following #B."
  (declare (ignore sub parameter)) (read-radix stream 2))
(defun read-sharp-o (stream sub parameter)
  "Read an octal integer or ratio following #O."
  (declare (ignore sub parameter)) (read-radix stream 8))
(defun read-sharp-x (stream sub parameter)
  "Read a hexadecimal integer or ratio following #X."
  (declare (ignore sub parameter)) (read-radix stream 16))
(defun read-sharp-r (stream sub parameter)
  "Read a rational in the explicit radix preceding R, which must be from 2 through 36."
  (declare (ignore sub))
  (if *read-suppress*
      (progn (read-extended-token stream) nil)
      (progn
        (unless (and parameter (<= 2 parameter 36)) (signal-reader-error stream "Bad radix ~S." parameter))
        (read-radix stream parameter))))

(defun read-sharp-c (stream sub parameter)
  "Construct a complex number from the next pair of real and imaginary parts."
  (declare (ignore sub parameter))
  (let ((parts (read-object stream t nil t)))
    (if *read-suppress* nil (complex (first parts) (second parts)))))

(defun read-sharp-a (stream sub parameter)
  "Infer dimensions from nested contents and construct an array of the indicated rank."
  (declare (ignore sub))
  (let ((contents (read-object stream t nil t)))
    (if *read-suppress*
        nil
        (let ((dims (let ((d nil) (c contents))
                      (dotimes (i (or parameter 0) (nreverse d))
                        (push (length c) d)
                        (setq c (if (> (length c) 0) (elt c 0) nil))))))
          (make-array dims :initial-contents contents)))))

(defun read-sharp-s (stream sub parameter)
  "Read a structure description and invoke its constructor with keyword slot arguments."
  (declare (ignore sub parameter))
  (let ((spec (read-object stream t nil t)))
    (if *read-suppress*
        nil
        (let* ((layout (find-layout (car spec) nil))
               (constructor (and layout (layout-extra layout :constructor))))
          (unless constructor (signal-reader-error stream "~S is not a structure with a constructor." (car spec)))
          (apply constructor
                 (do ((tail (cdr spec) (cddr tail))
                      (arguments '() (list* (second tail) (intern (string (first tail)) "KEYWORD") arguments)))
                     ((atom tail) (nreverse arguments))))))))

(defun read-sharp-p (stream sub parameter)
  "Parse the following namestring as a pathname."
  (declare (ignore sub parameter))
  (let ((namestring (read-object stream t nil t)))
    (if *read-suppress* nil (parse-namestring namestring))))

(defun feature-true? (expression)
  "Test a feature name or a nested AND, OR or NOT expression against *FEATURES*."
  (cond ((symbolp expression) (and (member expression *features*) t))
        ((consp expression)
         (let ((op (car expression)))
           (cond ((string= (symbol-name op) "NOT") (not (feature-true? (second expression))))
                 ((string= (symbol-name op) "AND") (every #'feature-true? (cdr expression)))
                 ((string= (symbol-name op) "OR") (some #'feature-true? (cdr expression)))
                 (t (error "Bad feature expression ~S." expression)))))
        (t (error "Bad feature expression ~S." expression))))

(defun read-feature (stream)
  "Read a feature expression in the KEYWORD package with suppression disabled."
  (let ((*package* (find-package "KEYWORD")) (*read-suppress* nil))
    (read-object stream t nil t)))

(defun read-sharp-plus (stream sub parameter)
  "Read the next form if the feature expression holds, otherwise consume it without a value."
  (declare (ignore sub parameter))
  (if (feature-true? (read-feature stream))
      (read-object stream t nil t)
      (let ((*read-suppress* t)) (read-object stream t nil t) (values))))

(defun read-sharp-minus (stream sub parameter)
  "Read the next form only if the feature expression is false, skipping it otherwise."
  (declare (ignore sub parameter))
  (if (feature-true? (read-feature stream))
      (let ((*read-suppress* t)) (read-object stream t nil t) (values))
      (read-object stream t nil t)))

(defun read-sharp-bar (stream sub parameter)
  "Consume a nested block comment through its matching terminator and return no values."
  (declare (ignore sub parameter))
  (let ((depth 1) (previous nil))
    (do () (nil)
      (let ((c (stream-read-char stream)))
        (unless c (error 'end-of-file :stream stream))
        (cond ((and (eql previous #\|) (char= c #\#))
               (setq depth (- depth 1) c nil)
               (when (= depth 0) (return)))
              ((and (eql previous #\#) (char= c #\|))
               (setq depth (+ depth 1) c nil)))
        (setq previous c)))
    (values)))

(defun read-sharp-equal (stream sub parameter)
  "Reserve a label before reading its object so references may form cycles."
  (declare (ignore sub))
  (if *read-suppress*
      (read-object stream t nil t)
      (progn
        (when (assoc parameter *labels*) (signal-reader-error stream "Label #~D= defined twice." parameter))
        (let* ((placeholder (make-symbol "LABEL")) (entry (cons placeholder placeholder)))
          (push (cons parameter entry) *labels*)
          (let ((object (read-object stream t nil t)))
            (rplacd entry object)
            object)))))

(defun read-sharp-sharp (stream sub parameter)
  "Resolve a label to its object or its placeholder if the definition is in progress."
  (declare (ignore sub))
  (if *read-suppress*
      nil
      (let ((entry (cdr (assoc parameter *labels*))))
        (unless entry (signal-reader-error stream "Undefined label #~D#." parameter))
        ;; the object if already read, else its placeholder (patched after the outermost read)
        (if (eq (car entry) (cdr entry)) (car entry) (cdr entry)))))

(defun patch-labels (object)
  "Replace label placeholders in conses, arrays and structures and return the resolved root."
  (let ((map (mapcar (lambda (e) (cons (cadr e) (cddr e))) *labels*))
        (seen (make-hash-table :test 'eq)))
    (labels ((fix (x)
               (let ((entry (assoc x map :test #'eq))) (if entry (cdr entry) x)))
             (walk (x)
               (unless (or (gethash x seen) (not (or (consp x) (and (arrayp x) (not (stringp x))) (structure? x))))
                 (setf (gethash x seen) t)
                 (cond ((consp x) (rplaca x (fix (car x))) (rplacd x (fix (cdr x))) (walk (car x)) (walk (cdr x)))
                       ((arrayp x) (dotimes (i (array-total-size x))
                                     (setf (row-major-aref x i) (fix (row-major-aref x i)))
                                     (walk (row-major-aref x i))))
                       (t (dotimes (i (- (%object-length x) 1))
                            (setf (%object-ref x (+ i 1)) (fix (%object-ref x (+ i 1))))
                            (walk (%object-ref x (+ i 1)))))))))
      (let ((top (fix object))) (walk top) top))))

;;; ---- conveniences

(defun read-from-string (string &optional (eof-error-p t) eof-value &key (start 0) end preserve-whitespace)
  "Read one object from the selected substring and return it and the next input index."
  (let ((s (make-string-input-stream string start end)))
    (values (if preserve-whitespace
                (read-preserving-whitespace s eof-error-p eof-value)
                (read s eof-error-p eof-value))
            (string-input-buffer/index s))))

(defvar *readtable* (copy-readtable nil)
  "Active character syntax and macro definitions used by the reader.")
