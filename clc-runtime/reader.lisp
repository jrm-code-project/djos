;;; -*- mode: lisp; -*-
;;; The Lisp reader (CLHS 2, 23): readtables, the reader algorithm, token interpretation
;;; (numbers, symbols, package markers), the standard macro characters and the # dispatch
;;; macros, #n= / #n# labels and feature expressions.  Backquote is expanded at read time into
;;; LIST*, APPEND and QUOTE forms (CLHS 2.4.6.1 allows that).

(in-package "DJOS-SYSTEM")

(defstruct (readtable (:constructor %make-readtable) (:copier nil) (:predicate readtablep))
  (%case :upcase)                 ; READTABLE-CASE, which checks its arguments
  (syntax (%make-vector 256))     ; per character: :whitespace :constituent :terminating
                                  ; :non-terminating :single-escape :multiple-escape :invalid
  (macros (%make-vector 256))     ; reader macro function per character
  (dispatch nil)                  ; alist (char . simple-vector 256 of sub-character functions)
  (wide nil))                     ; characters from code 256 up: alist (char syntax . macro), and
                                  ; ((disp-char . sub-char) . function) for their dispatch functions

;;; Characters below 256 are looked up in the vectors, the rest in WIDE (a wide character not there
;;; is a constituent with no macro function).
(defun %wide-entry (char readtable) (assoc char (readtable-wide readtable)))

(defun %set-syntax (readtable char syntax)
  (let ((code (char-code char)))
    (if (< code 256)
        (%svset (readtable-syntax readtable) code syntax)
        (let ((entry (%wide-entry char readtable)))
          (if entry
              (setf (car (cdr entry)) syntax)
              (push (list* char syntax nil) (readtable-wide readtable)))))))

(defun %reader-macro-function (char readtable)
  (let ((code (char-code char)))
    (if (< code 256) (svref (readtable-macros readtable) code) (cddr (%wide-entry char readtable)))))

(defun %set-reader-macro-function (readtable char function)
  (let ((code (char-code char)))
    (if (< code 256)
        (%svset (readtable-macros readtable) code function)
        (let ((entry (%wide-entry char readtable)))
          (if entry
              (setf (cdr (cdr entry)) function)
              (push (list* char :constituent function) (readtable-wide readtable)))))))

(defun %sub-function (disp-char sub-char readtable)
  (let ((code (char-code sub-char)))
    (if (< code 256)
        (svref (%dispatch-table disp-char readtable) code)
        (progn (%dispatch-table disp-char readtable)
               (cdr (assoc (cons disp-char sub-char) (readtable-wide readtable) :test #'equal))))))

(defun %set-sub-function (disp-char sub-char readtable function)
  (let ((code (char-code sub-char)) (table (%dispatch-table disp-char readtable)))
    (if (< code 256)
        (%svset table code function)
        (let ((entry (assoc (cons disp-char sub-char) (readtable-wide readtable) :test #'equal)))
          (if entry
              (setf (cdr entry) function)
              (push (cons (cons disp-char sub-char) function) (readtable-wide readtable)))))))

(defun readtable-case (readtable)
  (unless (readtablep readtable) (error 'type-error :datum readtable :expected-type 'readtable))
  (readtable-%case readtable))

(defun (setf readtable-case) (case readtable)
  (unless (readtablep readtable) (error 'type-error :datum readtable :expected-type 'readtable))
  (unless (member case '(:upcase :downcase :preserve :invert))
    (error 'type-error :datum case :expected-type '(member :upcase :downcase :preserve :invert)))
  (setf (readtable-%case readtable) case))

(defvar *read-base* 10)
(defvar *read-eval* t)
(defvar *read-suppress* nil)
(defvar *features* '(:common-lisp :ansi-cl :djos :x86-64 :64-bit :ieee-floating-point :little-endian))
(defvar %*labels* nil)            ; #n= labels: alist n -> (placeholder . object)
(defvar %*backquote-depth* 0)

(defun %syntax (char readtable)
  (let ((code (char-code char)))
    (if (< code 256)
        (svref (readtable-syntax readtable) code)
        (let ((entry (%wide-entry char readtable))) (if entry (cadr entry) :constituent)))))

(defun %init-readtable (rt)
  (let ((syntax (readtable-syntax rt)) (macros (readtable-macros rt)))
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
      (macro #\( #'%read-list t)
      (macro #\) #'%read-right-paren t)
      (macro #\' #'%read-quote t)
      (macro #\; #'%read-comment t)
      (macro #\" #'%read-string t)
      (macro #\` #'%read-backquote t)
      (macro #\, #'%read-comma t)
      (macro #\# #'%read-dispatch nil))
    (let ((table (%make-vector 256)))
      (dotimes (i 256) (%svset table i nil))
      (setf (readtable-dispatch rt) (list (cons #\# table)))
      (flet ((sub (char function) (%svset table (char-code (char-upcase char)) function)))
        (sub #\\ #'%read-sharp-backslash)
        (sub #\' #'%read-sharp-quote)
        (sub #\( #'%read-sharp-paren)
        (sub #\* #'%read-sharp-star)
        (sub #\: #'%read-sharp-colon)
        (sub #\. #'%read-sharp-dot)
        (sub #\b #'%read-sharp-b)
        (sub #\o #'%read-sharp-o)
        (sub #\x #'%read-sharp-x)
        (sub #\r #'%read-sharp-r)
        (sub #\c #'%read-sharp-c)
        (sub #\a #'%read-sharp-a)
        (sub #\s #'%read-sharp-s)
        (sub #\p #'%read-sharp-p)
        (sub #\+ #'%read-sharp-plus)
        (sub #\- #'%read-sharp-minus)
        (sub #\| #'%read-sharp-bar)
        (sub #\= #'%read-sharp-equal)
        (sub #\# #'%read-sharp-sharp)))
    rt))

(defvar %*standard-readtable* nil)
(defun %standard-readtable ()
  (or %*standard-readtable* (setq %*standard-readtable* (%init-readtable (%make-readtable)))))

(defun copy-readtable (&optional (from *readtable*) to)
  (let* ((from (or from (%standard-readtable)))
         (to (or to (%make-readtable))))
    (setf (readtable-case to) (readtable-case from))
    (dotimes (i 256)
      (%svset (readtable-syntax to) i (svref (readtable-syntax from) i))
      (%svset (readtable-macros to) i (svref (readtable-macros from) i)))
    (setf (readtable-dispatch to)
          (mapcar (lambda (entry) (cons (car entry) (copy-seq (cdr entry)))) (readtable-dispatch from)))
    (setf (readtable-wide to)
          (mapcar (lambda (entry) (if (consp (car entry)) (cons (car entry) (cdr entry)) (list* (car entry) (cadr entry) (cddr entry))))
                  (readtable-wide from)))
    to))

(defun %designated-readtable (rt) (if (null rt) (%standard-readtable) rt))

(defun set-syntax-from-char (to-char from-char &optional (to-readtable *readtable*) from-readtable)
  (let ((from (%designated-readtable from-readtable)))
    (%set-syntax to-readtable to-char (%syntax from-char from))
    (%set-reader-macro-function to-readtable to-char (%reader-macro-function from-char from))
    (let ((dispatch (assoc from-char (readtable-dispatch from))))
      (when dispatch
        (push (cons to-char (copy-seq (cdr dispatch))) (readtable-dispatch to-readtable))))
    t))

(defun set-macro-character (char function &optional non-terminating-p (readtable *readtable*))
  (%set-syntax readtable char (if non-terminating-p :non-terminating :terminating))
  (%set-reader-macro-function readtable char function)
  t)

(defun get-macro-character (char &optional readtable)
  (let* ((rt (%designated-readtable (or readtable *readtable*))) (syntax (%syntax char rt)))
    (if (member syntax '(:terminating :non-terminating))
        (values (%reader-macro-function char rt) (eq syntax :non-terminating))
        (values nil nil))))

(defun make-dispatch-macro-character (char &optional non-terminating-p (readtable *readtable*))
  (let ((table (%make-vector 256)))
    (dotimes (i 256) (%svset table i nil))
    (push (cons char table) (readtable-dispatch readtable))
    (set-macro-character char #'%read-dispatch non-terminating-p readtable)))

(defun %dispatch-table (char readtable)
  (or (cdr (assoc char (readtable-dispatch readtable)))
      (error "~S is not a dispatching macro character." char)))

(defun set-dispatch-macro-character (disp-char sub-char function &optional (readtable *readtable*))
  (%set-sub-function disp-char (char-upcase sub-char) readtable function)
  t)

(defun get-dispatch-macro-character (disp-char sub-char &optional readtable)
  (let ((rt (%designated-readtable (or readtable *readtable*))))
    (if (digit-char-p sub-char) nil (%sub-function disp-char (char-upcase sub-char) rt))))

;;; ---- the reader algorithm (CLHS 2.2)

(defun %reader-error (stream control &rest arguments)
  (error 'simple-reader-error :stream stream :format-control control :format-arguments arguments))

(defvar %*preserve-whitespace* nil)

(defun read (&optional stream (eof-error-p t) eof-value recursive-p)
  (let ((s (%input-stream stream)))
    (if recursive-p
        (%read s eof-error-p eof-value t)
        (let ((%*labels* nil) (%*preserve-whitespace* nil))
          (let ((object (%read s eof-error-p eof-value nil)))
            (if %*labels* (%patch-labels object) object))))))

(defun read-preserving-whitespace (&optional stream (eof-error-p t) eof-value recursive-p)
  (let ((s (%input-stream stream)))
    (if recursive-p
        (let ((%*preserve-whitespace* t)) (%read s eof-error-p eof-value t))
        (let ((%*labels* nil) (%*preserve-whitespace* t))
          (let ((object (%read s eof-error-p eof-value nil)))
            (if %*labels* (%patch-labels object) object))))))

(defvar %*eof-marker* (make-symbol "EOF"))

(defun %read (stream eof-error-p eof-value recursive-p)
  "Reads one object, skipping macro characters that return no values."
  (loop
    (multiple-value-bind (object found) (%read-1 stream)
      (cond ((eq object %*eof-marker*)
             (return (if (or eof-error-p recursive-p)
                         (error 'end-of-file :stream stream)
                         eof-value)))
            (found (return object))))))

(defun %read-1 (stream)
  "(values object T), (values NIL NIL) if a macro returned no values, or the EOF marker."
  (let ((rt *readtable*))
    (loop
      (let ((c (%stream-read-char stream)))
        (when (null c) (return (values %*eof-marker* t)))
        (let ((syntax (%syntax c rt)))
          (case syntax
            (:whitespace)
            (:invalid (%reader-error stream "Invalid character ~S." c))
            ((:terminating :non-terminating)
             (let ((values (multiple-value-list (funcall (%reader-macro-function c rt) stream c))))
               (return (if values (values (car values) t) (values nil nil)))))
            (t (return (values (%read-token stream c rt) t)))))))))

(defun %read-token-chars (stream first rt)
  "(values string escaped-flags any-escape): the characters of a token, with case conversion."
  (let ((chars (make-array 16 :element-type 'character :fill-pointer 0 :adjustable t))
        (escapes (make-array 16 :fill-pointer 0 :adjustable t))
        (any-escape nil) (c first))
    (loop
      (when (null c) (return))
      (let ((syntax (%syntax c rt)))
        (case syntax
          (:single-escape
           (let ((next (%stream-read-char stream)))
             (unless next (error 'end-of-file :stream stream))
             (vector-push-extend next chars) (vector-push-extend t escapes) (setq any-escape t)))
          (:multiple-escape
           (setq any-escape t)
           (loop (let ((next (%stream-read-char stream)))
                   (unless next (error 'end-of-file :stream stream))
                   (case (%syntax next rt)
                     (:multiple-escape (return))
                     (:single-escape
                      (let ((n2 (%stream-read-char stream)))
                        (unless n2 (error 'end-of-file :stream stream))
                        (vector-push-extend n2 chars) (vector-push-extend t escapes)))
                     (t (vector-push-extend next chars) (vector-push-extend t escapes))))))
          (:whitespace
           ;; READ discards the whitespace ending a token; READ-PRESERVING-WHITESPACE keeps it
           (when %*preserve-whitespace* (%stream-unread-char stream c))
           (return))
          (:terminating
           (%stream-unread-char stream c)
           (return))
          (:invalid (%reader-error stream "Invalid character ~S." c))
          (t (vector-push-extend c chars) (vector-push-extend nil escapes))))
      (setq c (%stream-read-char stream)))
    (%apply-readtable-case chars escapes (readtable-case rt))
    (values (coerce chars 'simple-string) escapes any-escape)))

(defun %apply-readtable-case (chars escapes case)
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

(defun %read-token (stream first rt)
  (multiple-value-bind (name escapes any-escape) (%read-token-chars stream first rt)
    (unless (or any-escape *read-suppress*)
      (multiple-value-bind (number ok) (%parse-number-token name)
        (when (eq ok :zero-denominator) (%reader-error stream "Zero denominator in ~S." name))
        (when ok (return-from %read-token number))))
    (cond (*read-suppress* nil)
          ((and (not any-escape) (> (length name) 0) (every (lambda (c) (char= c #\.)) name))
           (if (= (length name) 1)
               (%reader-error stream "Dot context error.")
               (%reader-error stream "Too many dots: ~S" name)))
          (t (%intern-token stream name escapes)))))

(defun %intern-token (stream name escapes)
  (let ((colon nil) (double nil))
    (dotimes (i (length name))
      (when (and (char= (char name i) #\:) (not (aref escapes i)))
        (cond ((null colon) (setq colon i))
              ((and (= i (+ colon 1)) (not double)) (setq double t))
              (t (%reader-error stream "Too many colons in ~S." name)))))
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

(defun %parse-number-token (token)
  "(values number T) if TOKEN has number syntax in the current *READ-BASE*, else (values NIL NIL)."
  (let ((n (length token)))
    (if (= n 0)
        (values nil nil)
        (multiple-value-bind (number ok) (%parse-integer-or-ratio token *read-base*)
          (if ok
              (values number ok)
              (multiple-value-bind (number ok) (%parse-float-token token)
                (if ok (values number t) (values nil nil))))))))

(defun %digit-value (c base) (digit-char-p c base))

(defun %parse-integer-or-ratio (token base)
  (let* ((n (length token)) (i 0) (sign 1))
    (when (member (char token 0) '(#\+ #\-))
      (when (char= (char token 0) #\-) (setq sign -1))
      (setq i 1))
    (when (>= i n) (return-from %parse-integer-or-ratio nil))
    ;; decimal integer with a trailing point
    (when (and (char= (char token (- n 1)) #\.) (> (- n 1) i)
               (loop for k from i below (- n 1) always (digit-char-p (char token k) 10)))
      (return-from %parse-integer-or-ratio
        (values (* sign (%digits-value token i (- n 1) 10)) t)))
    (let ((slash (position #\/ token)))
      (if slash
          (when (and (> slash i) (< (+ slash 1) n)
                     (loop for k from i below slash always (%digit-value (char token k) base))
                     (loop for k from (+ slash 1) below n always (%digit-value (char token k) base)))
            (let ((d (%digits-value token (+ slash 1) n base)))
              (if (zerop d)
                  (values nil :zero-denominator)
                  (values (/ (* sign (%digits-value token i slash base)) d) t))))
          (when (loop for k from i below n always (%digit-value (char token k) base))
            (values (* sign (%digits-value token i n base)) t))))))

(defun %digits-value (token start end base)
  (let ((v 0))
    (do ((k start (+ k 1))) ((>= k end) v)
      (setq v (+ (* v base) (digit-char-p (char token k) base))))))

(defun %parse-float-token (token)
  (let* ((n (length token)) (i 0) (sign 1)
         (int-start 0) (int-end 0) (frac-start 0) (frac-end 0) (marker nil) (exponent 0))
    (when (member (char token 0) '(#\+ #\-))
      (when (char= (char token 0) #\-) (setq sign -1))
      (setq i 1))
    (setq int-start i)
    (loop while (and (< i n) (digit-char-p (char token i) 10)) do (setq i (+ i 1)))
    (setq int-end i)
    (when (and (< i n) (char= (char token i) #\.))
      (setq i (+ i 1) frac-start i)
      (loop while (and (< i n) (digit-char-p (char token i) 10)) do (setq i (+ i 1)))
      (setq frac-end i))
    (when (and (< i n) (member (char-upcase (char token i)) '(#\E #\S #\F #\D #\L)))
      (setq marker (char-upcase (char token i)) i (+ i 1))
      (let ((esign 1) (estart 0))
        (when (and (< i n) (member (char token i) '(#\+ #\-)))
          (when (char= (char token i) #\-) (setq esign -1))
          (setq i (+ i 1)))
        (setq estart i)
        (loop while (and (< i n) (digit-char-p (char token i) 10)) do (setq i (+ i 1)))
        (when (= estart i) (return-from %parse-float-token nil))
        (setq exponent (* esign (%digits-value token estart i 10)))))
    (when (< i n) (return-from %parse-float-token nil))
    (let ((int-digits (- int-end int-start)) (frac-digits (- frac-end frac-start)))
      ;; a float needs fraction digits, or an exponent after some digits
      (unless (or (> frac-digits 0) (and marker (> (+ int-digits frac-digits) 0)))
        (return-from %parse-float-token nil))
      (let* ((mantissa (+ (* (if (> int-digits 0) (%digits-value token int-start int-end 10) 0) (expt 10 frac-digits))
                          (if (> frac-digits 0) (%digits-value token frac-start frac-end 10) 0)))
             (value (* sign mantissa (expt 10 (- exponent frac-digits))))
             (double (case marker
                       ((#\D #\L) t)
                       ((#\S #\F) nil)
                       (t (member *read-default-float-format* '(double-float long-float))))))
        (values (let ((f (%rational-to-float value (and double t))))
                  (if (and (minusp sign) (zerop mantissa)) (%float-negate f) f))
                t)))))

;;; ---- standard macro characters

(defun %read-right-paren (stream char)
  (declare (ignore char))
  (%reader-error stream "Unmatched close parenthesis."))

(defun %skip-whitespace (stream)
  (loop (let ((c (%stream-read-char stream)))
          (cond ((null c) (return nil))
                ((not (eq (%syntax c *readtable*) :whitespace)) (return c))))))

(defun %read-list (stream char)
  (declare (ignore char))
  (%read-delimited stream #\) t))

(defun %read-delimited (stream end dotted-ok)
  (let ((result nil) (tail nil))
    (loop
      (let ((c (%skip-whitespace stream)))
        (cond ((null c) (error 'end-of-file :stream stream))
              ;; with *READ-SUPPRESS* a list reads as NIL, dots and all (CLHS 2.4.1)
              ((char= c end) (return (if *read-suppress* nil result)))
              ((and dotted-ok (not *read-suppress*) (char= c #\.) (%dot-alone-p stream))
               (when (null result) (%reader-error stream "Nothing before . in list."))
               (let ((last (%read stream t nil t)))
                 (rplacd tail last)
                 (let ((close (%skip-whitespace-and-macros stream)))
                   (unless (and close (char= close end)) (%reader-error stream "More than one object after . in list."))
                   (return result))))
              (t (%stream-unread-char stream c)
                 (multiple-value-bind (object found) (%read-1 stream)
                   (when (eq object %*eof-marker*) (error 'end-of-file :stream stream))
                   (when found
                     (let ((cell (list object)))
                       (if tail (rplacd tail cell) (setq result cell))
                       (setq tail cell))))))))))

(defun %skip-whitespace-and-macros (stream)
  ;; after the object following a dot: skip whitespace and comments
  (loop
    (let ((c (%skip-whitespace stream)))
      (cond ((null c) (return nil))
            ((and (member (%syntax c *readtable*) '(:terminating :non-terminating))
                  (not (char= c #\))))
             (let ((values (multiple-value-list (funcall (%reader-macro-function c *readtable*) stream c))))
               (when values (%reader-error stream "More than one object after . in list."))))
            (t (return c))))))

(defun %dot-alone-p (stream)
  (let ((next (%stream-read-char stream)))
    (cond ((null next) t)
          ((member (%syntax next *readtable*) '(:whitespace :terminating)) (%stream-unread-char stream next) t)
          (t (%stream-unread-char stream next) (%stream-unread-char stream #\.) nil))))

(defun read-delimited-list (char &optional stream recursive-p)
  (declare (ignore recursive-p))
  (%read-delimited (%input-stream stream) char nil))

(defun %read-quote (stream char)
  (declare (ignore char))
  (list 'quote (%read stream t nil t)))

(defun %read-comment (stream char)
  (declare (ignore char))
  (loop (let ((c (%stream-read-char stream)))
          (when (or (null c) (char= c #\Newline)) (return))))
  (values))

(defun %read-string (stream char)
  (let ((buffer (make-array 16 :element-type 'character :fill-pointer 0 :adjustable t)))
    (loop (let ((c (%stream-read-char stream)))
            (cond ((null c) (error 'end-of-file :stream stream))
                  ((char= c char) (return (coerce buffer 'simple-string)))
                  ((eq (%syntax c *readtable*) :single-escape)
                   (let ((next (%stream-read-char stream)))
                     (unless next (error 'end-of-file :stream stream))
                     (vector-push-extend next buffer)))
                  (t (vector-push-extend c buffer)))))))

;;; backquote

(defun %read-backquote (stream char)
  (declare (ignore char))
  (let ((form (let ((%*backquote-depth* (+ %*backquote-depth* 1))) (%read stream t nil t))))
    (%backquote-expand form)))

(defun %read-comma (stream char)
  (declare (ignore char))
  (when (<= %*backquote-depth* 0)
    (unless *read-suppress* (%reader-error stream "Comma not inside a backquote.")))
  (let* ((next (%stream-read-char stream))
         (kind (cond ((eql next #\@) '%unquote-splicing)
                     ((eql next #\.) '%unquote-nsplicing)
                     (t (when next (%stream-unread-char stream next)) '%unquote))))
    (list kind (let ((%*backquote-depth* (- %*backquote-depth* 1))) (%read stream t nil t)))))

(defun %unquote-p (x) (and (consp x) (member (car x) '(%unquote %unquote-splicing %unquote-nsplicing))))

(defun %backquote-expand (x)
  (cond ((and (consp x) (eq (car x) '%unquote)) (second x))
        ((%unquote-p x) (error 'simple-reader-error :format-control ",@ after backquote in ~S." :format-arguments (list x)))
        ((consp x) (%backquote-list x))
        ((simple-vector-p x) (list 'apply '#'vector (%backquote-list (coerce x 'list))))
        ((or (symbolp x) (consp x)) (list 'quote x))
        (t x)))

(defun %backquote-list (x)
  ;; (append piece1 piece2 ... tail)
  (let ((pieces nil))
    (loop
      (cond ((null x) (return))
            ((or (atom x) (eq (car x) '%unquote))
             ;; dotted tail, or `(a . ,b)
             (push (%backquote-expand x) pieces)
             (return))
            ((and (consp (car x)) (eq (caar x) '%unquote-splicing))
             (push (list 'copy-list (second (car x))) pieces))
            ((and (consp (car x)) (eq (caar x) '%unquote-nsplicing))
             (push (second (car x)) pieces))
            (t (push (list 'list (%backquote-expand (car x))) pieces)))
      (setq x (cdr x)))
    (setq pieces (nreverse pieces))
    (if (and pieces (null (cdr pieces)) (consp (car pieces)) (eq (caar pieces) 'list))
        (car pieces)
        (cons 'append pieces))))

;;; ---- # dispatch

(defun %read-dispatch (stream char)
  (let ((parameter nil) (sub nil))
    (loop (let ((c (%stream-read-char stream)))
            (unless c (error 'end-of-file :stream stream))
            (let ((d (digit-char-p c 10)))
              (if d
                  (setq parameter (+ (* (or parameter 0) 10) d))
                  (progn (setq sub c) (return))))))
    (let ((function (%sub-function char (char-upcase sub) *readtable*)))
      (unless function (%reader-error stream "No dispatch function for #~A." sub))
      (funcall function stream sub parameter))))

(defun %read-extended-token (stream)
  "The next token as a string, upcased per the readtable (for #\\, #:, #b and friends)."
  (let ((c (%stream-read-char stream)))
    (if (null c) "" (values (%read-token-chars stream c *readtable*)))))

(defun %read-sharp-backslash (stream sub parameter)
  (declare (ignore sub parameter))
  (let ((first (%stream-read-char stream)))
    (unless first (error 'end-of-file :stream stream))
    (let ((next (%stream-read-char stream)))
      (if (or (null next) (not (member (%syntax next *readtable*) '(:constituent :non-terminating :single-escape :multiple-escape))))
          (progn (when next (%stream-unread-char stream next)) (if *read-suppress* nil first))
          (let ((rest (let ((*readtable* (%case-preserving *readtable*)))
                        (%read-token-chars stream next *readtable*))))
            (if *read-suppress*
                nil
                (let ((name (concatenate 'string (string first) rest)))
                  (or (name-char name) (%reader-error stream "Unknown character name ~S." name)))))))))

(defun %case-preserving (rt)
  (if (eq (readtable-case rt) :preserve) rt (let ((copy (copy-readtable rt))) (setf (readtable-case copy) :preserve) copy)))

(defun %read-sharp-quote (stream sub parameter)
  (declare (ignore sub parameter))
  (let ((object (%read stream t nil t)))
    (if *read-suppress* nil (list 'function object))))

(defun %read-sharp-paren (stream sub parameter)
  (declare (ignore sub))
  (let ((elements (%read-delimited stream #\) nil)))
    (cond (*read-suppress* nil)
          ((null parameter) (coerce elements 'simple-vector))
          (t (let ((v (%make-vector parameter)) (last nil))
               (when (> (length elements) parameter) (%reader-error stream "Too many elements in #~D(...)." parameter))
               (dotimes (i parameter v)
                 (when elements (setq last (pop elements)))
                 (%svset v i last)))))))

(defun %read-sharp-star (stream sub parameter)
  (declare (ignore sub))
  (let* ((token (%read-extended-token stream))
         (bits (if *read-suppress* '() (map 'list (lambda (c) (case c (#\0 0) (#\1 1) (t (%reader-error stream "Bad bit ~S." c)))) token))))
    (cond (*read-suppress* nil)
          ((null parameter) (make-array (length bits) :element-type 'bit :initial-contents bits))
          (t (when (and (null bits) (> parameter 0)) (%reader-error stream "#~D* needs at least one bit." parameter))
             (when (> (length bits) parameter) (%reader-error stream "Too many bits."))
             (let ((v (make-array parameter :element-type 'bit :initial-element (if bits (car (last bits)) 0))))
               (let ((i 0)) (dolist (b bits) (setf (aref v i) b) (setq i (+ i 1))))
               v)))))

(defun %read-sharp-colon (stream sub parameter)
  (declare (ignore sub parameter))
  (let ((c (%stream-read-char stream)))
    (multiple-value-bind (name escapes) (if c (%read-token-chars stream c *readtable*) (values "" #()))
      (cond (*read-suppress* nil)
            ;; a package marker in the name is an error (CLHS 2.4.8.5)
            ((dotimes (i (length name) nil)
               (when (and (char= (char name i) #\:) (not (aref escapes i))) (return t)))
             (%reader-error stream "Package marker in the uninterned symbol #:~A." name))
            (t (make-symbol name))))))

(defun %read-sharp-dot (stream sub parameter)
  (declare (ignore sub parameter))
  (let ((form (%read stream t nil t)))
    (cond (*read-suppress* nil)
          ((not *read-eval*) (%reader-error stream "#. while *READ-EVAL* is false."))
          (t (eval form)))))

(defun %read-radix (stream base)
  (let ((token (%read-extended-token stream)))
    (if *read-suppress*
        nil
        (multiple-value-bind (value ok) (%parse-integer-or-ratio token base)
          (if (and ok (not (eq ok :zero-denominator))) value (%reader-error stream "Bad number ~S in radix ~D." token base))))))

(defun %read-sharp-b (stream sub parameter) (declare (ignore sub parameter)) (%read-radix stream 2))
(defun %read-sharp-o (stream sub parameter) (declare (ignore sub parameter)) (%read-radix stream 8))
(defun %read-sharp-x (stream sub parameter) (declare (ignore sub parameter)) (%read-radix stream 16))
(defun %read-sharp-r (stream sub parameter)
  (declare (ignore sub))
  (if *read-suppress*
      (progn (%read-extended-token stream) nil)
      (progn
        (unless (and parameter (<= 2 parameter 36)) (%reader-error stream "Bad radix ~S." parameter))
        (%read-radix stream parameter))))

(defun %read-sharp-c (stream sub parameter)
  (declare (ignore sub parameter))
  (let ((parts (%read stream t nil t)))
    (if *read-suppress* nil (complex (first parts) (second parts)))))

(defun %read-sharp-a (stream sub parameter)
  (declare (ignore sub))
  (let ((contents (%read stream t nil t)))
    (if *read-suppress*
        nil
        (let ((dims (let ((d nil) (c contents))
                      (dotimes (i (or parameter 0) (nreverse d))
                        (push (length c) d)
                        (setq c (if (> (length c) 0) (elt c 0) nil))))))
          (make-array dims :initial-contents contents)))))

(defun %read-sharp-s (stream sub parameter)
  (declare (ignore sub parameter))
  (let ((spec (%read stream t nil t)))
    (if *read-suppress*
        nil
        (let* ((layout (%find-layout (car spec) nil))
               (constructor (and layout (%layout-extra layout :constructor))))
          (unless constructor (%reader-error stream "~S is not a structure with a constructor." (car spec)))
          (apply constructor
                 (loop for (key value) on (cdr spec) by #'cddr
                       append (list (intern (string key) "KEYWORD") value)))))))

(defun %read-sharp-p (stream sub parameter)
  (declare (ignore sub parameter))
  (let ((namestring (%read stream t nil t)))
    (if *read-suppress* nil (parse-namestring namestring))))

(defun %feature-true-p (expression)
  (cond ((symbolp expression) (and (member expression *features*) t))
        ((consp expression)
         (let ((op (car expression)))
           (cond ((string= (symbol-name op) "NOT") (not (%feature-true-p (second expression))))
                 ((string= (symbol-name op) "AND") (every #'%feature-true-p (cdr expression)))
                 ((string= (symbol-name op) "OR") (some #'%feature-true-p (cdr expression)))
                 (t (error "Bad feature expression ~S." expression)))))
        (t (error "Bad feature expression ~S." expression))))

(defun %read-feature (stream)
  (let ((*package* (find-package "KEYWORD")) (*read-suppress* nil))
    (%read stream t nil t)))

(defun %read-sharp-plus (stream sub parameter)
  (declare (ignore sub parameter))
  (if (%feature-true-p (%read-feature stream))
      (%read stream t nil t)
      (let ((*read-suppress* t)) (%read stream t nil t) (values))))

(defun %read-sharp-minus (stream sub parameter)
  (declare (ignore sub parameter))
  (if (%feature-true-p (%read-feature stream))
      (let ((*read-suppress* t)) (%read stream t nil t) (values))
      (%read stream t nil t)))

(defun %read-sharp-bar (stream sub parameter)
  (declare (ignore sub parameter))
  (let ((depth 1) (previous nil))
    (loop (let ((c (%stream-read-char stream)))
            (unless c (error 'end-of-file :stream stream))
            (cond ((and (eql previous #\|) (char= c #\#))
                   (setq depth (- depth 1) c nil)
                   (when (= depth 0) (return)))
                  ((and (eql previous #\#) (char= c #\|))
                   (setq depth (+ depth 1) c nil)))
            (setq previous c)))
    (values)))

(defun %read-sharp-equal (stream sub parameter)
  (declare (ignore sub))
  (if *read-suppress*
      (%read stream t nil t)
      (progn
        (when (assoc parameter %*labels*) (%reader-error stream "Label #~D= defined twice." parameter))
        (let* ((placeholder (make-symbol "LABEL")) (entry (cons placeholder placeholder)))
          (push (cons parameter entry) %*labels*)
          (let ((object (%read stream t nil t)))
            (rplacd entry object)
            object)))))

(defun %read-sharp-sharp (stream sub parameter)
  (declare (ignore sub))
  (if *read-suppress*
      nil
      (let ((entry (cdr (assoc parameter %*labels*))))
        (unless entry (%reader-error stream "Undefined label #~D#." parameter))
        ;; the object if already read, else its placeholder (patched after the outermost read)
        (if (eq (car entry) (cdr entry)) (car entry) (cdr entry)))))

(defun %patch-labels (object)
  (let ((map (mapcar (lambda (e) (cons (cadr e) (cddr e))) %*labels*))
        (seen (make-hash-table :test 'eq)))
    (labels ((fix (x)
               (let ((entry (assoc x map :test #'eq))) (if entry (cdr entry) x)))
             (walk (x)
               (unless (or (gethash x seen) (not (or (consp x) (and (arrayp x) (not (stringp x))) (%structure-p x))))
                 (setf (gethash x seen) t)
                 (cond ((consp x) (rplaca x (fix (car x))) (rplacd x (fix (cdr x))) (walk (car x)) (walk (cdr x)))
                       ((arrayp x) (dotimes (i (array-total-size x))
                                     (setf (row-major-aref x i) (fix (row-major-aref x i)))
                                     (walk (row-major-aref x i))))
                       (t (dotimes (i (- (%object-length x) 1))
                            (%object-set x (+ i 1) (fix (%object-ref x (+ i 1))))
                            (walk (%object-ref x (+ i 1)))))))))
      (let ((top (fix object))) (walk top) top))))

;;; ---- conveniences

(defun read-from-string (string &optional (eof-error-p t) eof-value &key (start 0) end preserve-whitespace)
  (let ((s (make-string-input-stream string start end)))
    (values (if preserve-whitespace
                (read-preserving-whitespace s eof-error-p eof-value)
                (read s eof-error-p eof-value))
            (%string-input-stream-index s))))

(defun readtable-case* (rt) (readtable-case rt))

(defvar *readtable* (copy-readtable nil))
