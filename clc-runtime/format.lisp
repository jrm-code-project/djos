;;; -*- mode: lisp; -*-
;;; FORMAT (CLHS 22.3), an interpreter over a parsed directive tree.  FORMATTER returns a closure
;;; that interprets its control string.  The pretty-printing directives (~< ~:>, ~_, ~I, ~:T)
;;; go through the pretty printer's entry points in pprint.lisp.

(in-package "DJOS-SYSTEM")

(defstruct (format-directive (:conc-name format-directive/) (:predicate format-directive?)
                             (:constructor make-directive (char parameters colon at start end)))
  "Parsed FORMAT directive with parameters, modifiers, source bounds and any nested clauses."
  (char nil :read-only t) (parameters nil :read-only t) (colon nil :read-only t)
  (at nil :read-only t) (start nil :read-only t) (end nil :read-only t)
  (clauses nil) (separators nil) (close nil))

(defvar *format-control* ""
  "Current control string used to locate FORMAT errors.")
(defvar *format-arguments* nil
  "Unconsumed tail of the argument list at this FORMAT level.")    ; the remaining arguments
(defvar *format-pprint-stream* nil
  "Pretty stream whose logical block tracks argument consumption, or NIL outside such a block.") ; inside ~<...~:>: the pretty stream whose arguments are popped
(defvar *format-pprint-count* 0
  "Number of argument pops counted for the current FORMAT logical block.")
(defvar *format-all-arguments* nil
  "Complete argument list at this level, used for repositioning the argument cursor.") ; all the arguments of the current level (for ~* and ~#)

(defun signal-format-error (position control &rest arguments)
  "Signal FORMAT-ERROR with POSITION as an offset into the current control string."
  (error 'format-error :control-string *format-control* :offset position
                       :format-control control :format-arguments arguments))

;;; ---- parsing

(defun parse-format (string)
  "A list of strings and directives; nested constructs collect their clauses."
  (let ((items '()) (i 0) (n (length string)))
    (do () ((>= i n))
      (let ((tilde (position #\~ string :start i)))
        (when (null tilde)
          (push (subseq string i) items)
          (return))
        (when (> tilde i) (push (subseq string i tilde) items))
        (multiple-value-bind (directive next) (parse-directive string tilde)
          (push directive items)
          (setq i next))))
    (nest-directives (nreverse items) string)))

(defun parse-directive (string start)
  "Parse one directive at START and return it and the position just past it."
  (let ((i (+ start 1)) (n (length string)) (parameters '()) (colon nil) (at nil))
    ;; parameters: each is a number, 'c, V, # or empty, separated by commas
    (do () (nil)
      (when (>= i n) (signal-format-error start "Unterminated directive."))
      (let ((c (char string i)) (parameter :none))
        (cond ((or (digit-char-p c) (and (member c '(#\+ #\-)) (< (+ i 1) n) (digit-char-p (char string (+ i 1)))))
               (let ((j (+ i 1)))
                 (do () ((or (>= j n) (not (digit-char-p (char string j))))) (setq j (+ j 1)))
                 (setq parameter (parse-integer string :start i :end j) i j)))
              ((char= c #\') (setq parameter (char string (+ i 1)) i (+ i 2)))
              ((char-equal c #\v) (setq parameter :v i (+ i 1)))
              ((char= c #\#) (setq parameter :count i (+ i 1))))
        (if (and (< i n) (char= (char string i) #\,))
            (progn (push (if (eq parameter :none) nil parameter) parameters) (setq i (+ i 1)))
            (progn (unless (eq parameter :none) (push parameter parameters)) (return)))))
    (setq parameters (nreverse parameters))
    ;; modifiers
    (do () (nil)
      (when (>= i n) (signal-format-error start "Unterminated directive."))
      (let ((c (char string i)))
        (cond ((char= c #\:) (when colon (signal-format-error i "Too many colons.")) (setq colon t i (+ i 1)))
              ((char= c #\@) (when at (signal-format-error i "Too many at-signs.")) (setq at t i (+ i 1)))
              (t (return)))))
    (let ((char (char string i)))
      (if (char= char #\/)
          (let ((close (position #\/ string :start (+ i 1))))
            (unless close (signal-format-error i "Unterminated ~~/."))
            (let ((d (make-directive #\/ parameters colon at start (+ close 1))))
              (setf (format-directive/clauses d) (subseq string (+ i 1) close))
              (values d (+ close 1))))
          (values (make-directive (char-upcase char) parameters colon at start (+ i 1)) (+ i 1))))))

(defun nest-directives (items string)
  "Match paired directives and collect clauses and separators under each opening directive."
  (declare (ignore string))
  (let ((stack (list (list :top nil))))   ; each frame: (opening-directive clauses-in-reverse current-clause-in-reverse)
    (setq stack (list (list nil '() '())))
    (dolist (item items)
      (if (and (format-directive? item) (member (format-directive/char item) '(#\[ #\( #\{ #\<)))
          (push (list item '() '()) stack)
          (if (and (format-directive? item) (member (format-directive/char item) '(#\] #\) #\} #\>)))
              (let* ((frame (pop stack)) (open (first frame)))
                (unless (and open (char= (format-directive/char item)
                                         (case (format-directive/char open) (#\[ #\]) (#\( #\)) (#\{ #\}) (t #\>))))
                  (signal-format-error (format-directive/start item) "Unmatched ~~~A." (format-directive/char item)))
                (setf (format-directive/clauses open) (nreverse (cons (nreverse (third frame)) (second frame))))
                (setf (format-directive/close open) item)
                (push open (third (first stack))))
              (if (and (format-directive? item) (char= (format-directive/char item) #\;) (first (first stack)))
                  (let ((frame (first stack)))
                    (setf (second frame) (cons (nreverse (third frame)) (second frame)))
                    (setf (third frame) '())
                    (setf (format-directive/separators (first frame))
                          (append (format-directive/separators (first frame)) (list item))))
                  (push item (third (first stack)))))))
    (when (cdr stack)
      (signal-format-error (format-directive/start (first (first stack))) "Unterminated ~~~A." (format-directive/char (first (first stack)))))
    (nreverse (third (first stack)))))

;;; ---- entry points

(defun format (destination control &rest arguments)
  "Format ARGUMENTS using CONTROL; return a string for NIL or write to DESTINATION and return NIL."
  (cond ((null destination)
         (with-output-to-string (s) (format-to s control arguments)))
        ((eq destination t) (format-to (resolve-output-stream nil) control arguments) nil)
        ((native-stream? destination) (format-to destination control arguments) nil)
        ((and (stringp destination) (array-has-fill-pointer-p destination))
         (let ((s (make-fill-pointer-output-stream destination)))
           (format-to s control arguments))
         nil)
        (t (format-to (resolve-output-stream destination) control arguments) nil)))

(defun make-fill-pointer-output-stream (string)
  "Make a character sink that extends STRING at its fill pointer."
  (let ((s (make-string-output-stream)))
    (setf (stream/out s) (lambda (c) (vector-push-extend c string)))
    s))

(defun format-to (stream control arguments)
  "Apply a formatter function or parse and interpret a control string on STREAM."
  (if (functionp control)
      (apply control stream arguments)
      (let ((*format-control* control) (*circle-scratch* t))
        (format-items stream (parse-format control) arguments))))

(defun format-items (stream items arguments)
  "Interprets ITEMS with ARGUMENTS; returns the unused arguments."
  (let ((*format-arguments* arguments) (*format-all-arguments* arguments))
    (catch 'format-up
      (interpret-format stream items))
    *format-arguments*))

(defmacro formatter (control)
  "Expand to a function of a stream and arguments that formats them and returns the unused tail."
  (let ((stream (gensym "STREAM")) (arguments (gensym "ARGUMENTS")))
    `(lambda (,stream &rest ,arguments)
       (let ((*format-control* ,control))
         (format-items ,stream (parse-format ,control) ,arguments)))))

(defun next-argument (directive)
  "Pop the next argument after logical block checks, reporting exhaustion at DIRECTIVE."
  (when *format-pprint-stream* (format-pprint-pop))
  (when (null *format-arguments*)
    (signal-format-error (format-directive/start directive) "No more arguments."))
  (pop *format-arguments*))

(defun format-parameter-value (directive index default)
  "Resolve a directive parameter by index, including V, remaining count and omitted values."
  (let ((p (nth index (format-directive/parameters directive))))
    (cond ((eq p :v) (let ((v (next-argument directive))) (if (null v) default v)))
          ((eq p :count) (length *format-arguments*))
          ((null p) default)
          (t p))))

(defun interpret-format (stream items)
  "Write literal text and execute parsed directives in order on STREAM."
  (dolist (item items)
    (if (stringp item)
        (write-string item stream)
        (interpret-directive stream item))))

;;; ---- the directives

(defun interpret-directive (stream d)
  "Dispatch one parsed directive by its control character and modifiers."
  (case (format-directive/char d)
    (#\A (format-object stream d nil))
    (#\S (format-object stream d t))
    (#\W (let ((x (next-argument d)))
           (let ((*print-pretty* (or (format-directive/colon d) *print-pretty*))
                 (*print-level* (if (format-directive/at d) nil *print-level*))
                 (*print-length* (if (format-directive/at d) nil *print-length*)))
             (write x :stream stream))))
    (#\D (format-integer stream d 10))
    (#\B (format-integer stream d 2))
    (#\O (format-integer stream d 8))
    (#\X (format-integer stream d 16))
    (#\R (format-radix stream d))
    (#\P (format-plural stream d))
    (#\C (format-character stream d))
    (#\F (format-fixed stream d))
    (#\E (format-exponential stream d))
    (#\G (format-general stream d))
    (#\$ (format-dollars stream d))
    (#\% (dotimes (i (format-parameter-value d 0 1)) (terpri stream)))
    (#\& (let ((n (format-parameter-value d 0 1)))
           (when (> n 0) (fresh-line stream) (dotimes (i (- n 1)) (terpri stream)))))
    (#\| (dotimes (i (format-parameter-value d 0 1)) (write-char (code-char 12) stream)))
    (#\~ (dotimes (i (format-parameter-value d 0 1)) (write-char #\~ stream)))
    (#\Newline (cond ((format-directive/at d) (terpri stream))
                     (t nil)))
    (#\T (format-tabulate stream d))
    (#\* (format-goto d))
    (#\? (format-indirect stream d))
    (#\( (format-case stream d))
    (#\[ (format-conditional stream d))
    (#\{ (format-iteration stream d))
    (#\< (format-justification stream d))
    (#\^ (format-up d))
    (#\_ (format-newline stream d))
    (#\I (format-indent stream d))
    (#\/ (format-call stream d))
    (#\; (signal-format-error (format-directive/start d) "~~; outside a construct."))
    (t (signal-format-error (format-directive/start d) "Unknown directive ~~~A." (format-directive/char d)))))

(defun pad (stream string mincol colinc minpad padchar left)
  "Write STRING with at least MINPAD padding and add COLINC multiples to reach MINCOL."
  (let* ((length (+ (length string) minpad))
         (extra (if (< length mincol) (* colinc (ceiling (- mincol length) colinc)) 0))
         (padding (+ minpad extra)))
    (unless left (write-string string stream))
    (dotimes (i padding) (write-char padchar stream))
    (when left (write-string string stream))))

(defun resolved-parameters (d)
  "The parameters of directive D with V and # replaced by their values.  They come before the argument
the directive formats, so callers must take that one afterwards."
  (mapcar (lambda (p) (cond ((eq p :v) (next-argument d)) ((eq p :count) (length *format-arguments*)) (t p)))
          (format-directive/parameters d)))

(defun format-object (stream d escape)
  "Write the next argument for ~A, or for ~S if ESCAPE."
  (let* ((parameters (resolved-parameters d)) (object (next-argument d)))
    (format-write stream
                  (make-directive (format-directive/char d) parameters (format-directive/colon d)
                                  (format-directive/at d) (format-directive/start d) (format-directive/end d))
                  object escape)))

(defun format-write (stream d object escape)
  "Render OBJECT for ~A or ~S with optional padding and special handling of NIL."
  (let ((empty (and (null object) (format-directive/colon d))))
    (cond ((format-directive/parameters d)
           (pad stream (cond (empty "()") (escape (prin1-to-string object)) (t (princ-to-string object)))
                (format-parameter-value d 0 0) (format-parameter-value d 1 1)
                (format-parameter-value d 2 0) (format-parameter-value d 3 #\Space)
                (format-directive/at d)))
          (empty (write-string "()" stream))
          (escape (prin1 object stream))
          (t (princ object stream)))))

(defun format-integer (stream d base)
  "Resolve V and # parameters before consuming the value to print in BASE."
  (let* ((mincol (format-parameter-value d 0 0)) (padchar (format-parameter-value d 1 #\Space))
         (commachar (format-parameter-value d 2 #\,)) (interval (format-parameter-value d 3 3))
         (x (next-argument d)))
    (if (integerp x)
        (let* ((digits (integer-to-string (abs x) base))
               (digits (if (format-directive/colon d) (group-digits digits commachar interval) digits))
               (string (cond ((minusp x) (concatenate 'string "-" digits))
                             ((format-directive/at d) (concatenate 'string "+" digits))
                             (t digits))))
          (pad stream string mincol 1 0 padchar t))
        (let ((*print-base* base) (*print-radix* nil))
          (pad stream (princ-to-string x) mincol 1 0 padchar t)))))

(defun group-digits (digits commachar interval)
  "Insert COMMACHAR between groups of INTERVAL digits counted from the right."
  (let ((result nil) (count 0))
    (do ((i (- (length digits) 1) (- i 1))) ((< i 0))
      (when (and (> count 0) (= (mod count interval) 0)) (push commachar result))
      (push (char digits i) result)
      (setq count (+ count 1)))
    (coerce result 'string)))

(defun format-radix (stream d)
  "Implement ~R using an explicit base, English words or Roman numerals."
  (if (format-directive/parameters d)
      (let* ((base (format-parameter-value d 0 10))
             (d2 (make-directive #\D (cdr (format-directive/parameters d)) (format-directive/colon d) (format-directive/at d) (format-directive/start d) (format-directive/end d))))
        (format-integer stream d2 base))
      (let ((n (next-argument d)))
        (cond ((format-directive/at d) (write-string (roman n (format-directive/colon d)) stream))
              ((format-directive/colon d) (write-string (english-ordinal n) stream))
              (t (write-string (english-cardinal n) stream))))))

(defun roman (n old)
  "Spell an integer from 1 to 3999 in Roman numerals, using additive notation when OLD is true."
  (unless (and (integerp n) (< 0 n 4000)) (signal-format-error 0 "~D cannot be written in Roman numerals." n))
  (let ((result "")
        (table (if old
                   '((1000 . "M") (500 . "D") (100 . "C") (50 . "L") (10 . "X") (5 . "V") (1 . "I"))
                   '((1000 . "M") (900 . "CM") (500 . "D") (400 . "CD") (100 . "C") (90 . "XC")
                     (50 . "L") (40 . "XL") (10 . "X") (9 . "IX") (5 . "V") (4 . "IV") (1 . "I")))))
    (dolist (entry table result)
      (do () ((< n (car entry)))
        (setq result (concatenate 'string result (cdr entry)) n (- n (car entry)))))))

(defparameter *cardinal-ones* #("" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten"
                                "eleven" "twelve" "thirteen" "fourteen" "fifteen" "sixteen" "seventeen" "eighteen" "nineteen")
  "English cardinal names for one through nineteen, with an empty entry at zero.")
(defparameter *cardinal-tens* #("" "" "twenty" "thirty" "forty" "fifty" "sixty" "seventy" "eighty" "ninety")
  "English names for multiples of ten from twenty to ninety, indexed by tens digit.")
(defparameter *ordinal-ones* #("" "first" "second" "third" "fourth" "fifth" "sixth" "seventh" "eighth" "ninth" "tenth"
                               "eleventh" "twelfth" "thirteenth" "fourteenth" "fifteenth" "sixteenth" "seventeenth" "eighteenth" "nineteenth")
  "English ordinal names for first through nineteenth, indexed by number.")
(defparameter *ordinal-tens* #("" "" "twentieth" "thirtieth" "fortieth" "fiftieth" "sixtieth" "seventieth" "eightieth" "ninetieth")
  "English ordinal names for whole tens starting at twentieth, indexed by tens digit.")
(defparameter *cardinal-periods* #("" " thousand" " million" " billion" " trillion" " quadrillion" " quintillion"
                                   " sextillion" " septillion" " octillion" " nonillion" " decillion" " undecillion"
                                   " duodecillion" " tredecillion" " quattuordecillion" " quindecillion" " sexdecillion"
                                   " septendecillion" " octodecillion" " novemdecillion" " vigintillion")
  "Scale words for successive groups of three decimal digits, including leading spaces.")

(defun cardinal-below-1000 (n)
  "Spell one three-digit group in English cardinal words."
  (let ((hundreds (floor n 100)) (rest (mod n 100)) (parts nil))
    (when (> hundreds 0) (push (concatenate 'string (svref *cardinal-ones* hundreds) " hundred") parts))
    (when (> rest 0)
      (push (if (< rest 20)
                (svref *cardinal-ones* rest)
                (let ((tens (svref *cardinal-tens* (floor rest 10))) (ones (mod rest 10)))
                  (if (> ones 0) (concatenate 'string tens "-" (svref *cardinal-ones* ones)) tens)))
            parts))
    (join (nreverse parts) " ")))

(defun join (strings separator)
  "Concatenate STRINGS with SEPARATOR between adjacent strings."
  (let ((result ""))
    (dolist (s strings result)
      (setq result (if (string= result "") s (concatenate 'string result separator s))))))

(defun english-cardinal (n)
  "Spell N as an English cardinal using groups of three digits."
  (cond ((zerop n) "zero")
        ((minusp n) (concatenate 'string "negative " (english-cardinal (- n))))
        (t (let ((parts nil) (period 0))
             (do () ((zerop n))
               (let ((chunk (mod n 1000)))
                 (when (> chunk 0)
                   (when (>= period (length *cardinal-periods*))
                     (signal-format-error 0 "Number too large to print in English."))
                   (push (concatenate 'string (cardinal-below-1000 chunk) (svref *cardinal-periods* period)) parts)))
               (setq n (floor n 1000) period (+ period 1)))
             (join parts " ")))))

(defun english-ordinal (n)
  "Spell N as an English ordinal, converting the final numeric group to ordinal form."
  (cond ((zerop n) "zeroth")
        ((minusp n) (concatenate 'string "negative " (english-ordinal (- n))))
        (t (let* ((high (* (floor n 100) 100)) (low (mod n 100))
                  (prefix (if (> high 0) (english-cardinal high) ""))
                  (suffix (cond ((= low 0) nil)
                                ((< low 20) (svref *ordinal-ones* low))
                                ((= (mod low 10) 0) (svref *ordinal-tens* (floor low 10)))
                                (t (concatenate 'string (svref *cardinal-tens* (floor low 10)) "-"
                                                (svref *ordinal-ones* (mod low 10)))))))
             (cond ((null suffix) (concatenate 'string prefix "th"))
                   ((> high 0) (concatenate 'string prefix " " suffix))
                   (t suffix))))))

(defun format-plural (stream d)
  "Write the ~P suffix for the next or previous argument, treating only integer one as singular."
  (when (format-directive/colon d)
    ;; back up one argument
    (format-back-up 1))
  (let ((x (next-argument d)))
    (if (format-directive/at d)
        (write-string (if (eql x 1) "y" "ies") stream)
        (unless (eql x 1) (write-char #\s stream)))))

(defun format-back-up (n)
  "Move the argument cursor back by N without backing up past the first argument."
  (let ((used (- (length *format-all-arguments*) (length *format-arguments*))))
    (setq *format-arguments* (nthcdr (max 0 (- used n)) *format-all-arguments*))))

(defun format-character (stream d)
  "Write a character literally, by name or in reader syntax according to the ~C modifiers."
  (let ((c (next-argument d)))
    (unless (characterp c) (error 'type-error :datum c :expected-type 'character))
    (cond ((and (format-directive/colon d) (format-directive/at d)) (write-string (or (char-name c) (string c)) stream))
          ((format-directive/colon d)
           (if (and (graphic-char-p c) (char/= c #\Space)) (write-char c stream) (write-string (char-name c) stream)))
          ((format-directive/at d) (prin1 c stream))
          (t (write-char c stream)))))

;;; ---- floating point directives

(defun fixed-digits (x d)
  "Render the magnitude of X rounded half up to D decimal places, or use shortest float digits for NIL."
  (let ((r (rational (abs x))))
    (if d
        (let* ((scaled (floor (+ (* r (expt 10 d)) 1/2)))  ; half up, on the decimal digits
               (digits (integer-to-string scaled 10)))
          (when (< (length digits) (+ d 1))
            (setq digits (concatenate 'string (make-string (- (+ d 1) (length digits)) :initial-element #\0) digits)))
          (concatenate 'string (subseq digits 0 (- (length digits) d)) "." (subseq digits (- (length digits) d))))
        (if (zerop r)
            "0.0"
            (multiple-value-bind (digits k) (if (floatp x) (decimal-float-digits (abs x)) (decimal-float-digits (to-single (abs x))))
              (cond ((<= k 0) (concatenate 'string "0." (make-string (- k) :initial-element #\0) digits))
                    ((>= k (length digits)) (concatenate 'string digits (make-string (- k (length digits)) :initial-element #\0) ".0"))
                    (t (concatenate 'string (subseq digits 0 k) "." (subseq digits k)))))))))

(defun format-fixed (stream d)
  "Format the next argument according to the fixed-point ~F parameters."
  (let* ((w (format-parameter-value d 0 nil)) (digits (format-parameter-value d 1 nil)) (k (format-parameter-value d 2 0))
         (overflow (format-parameter-value d 3 nil)) (pad (format-parameter-value d 4 #\Space))
         (x (next-argument d)))
    (if (not (realp x))
        (format-write stream (make-directive #\D (list w) nil nil 0 0) x nil)
        (let ((x (if (floatp x) x (to-single x))))
          (write-string (fixed-string x w digits k overflow pad (format-directive/at d)) stream)))))

(defun decimal-rational (x)
  "The rational of a float's shortest printed digits (the value format rounds), else X."
  (if (and (floatp x) (not (zerop x)))
      (multiple-value-bind (digits k) (decimal-float-digits (abs x))
        (let ((r (* (parse-integer digits) (expt 10 (- k (length digits))))))
          (if (minusp x) (- r) r)))
      (rational x)))

(defun fixed-string (x w d k overflow pad plus)
  "Construct fixed-point text with scaling, sign, width, padding and overflow handling."
  (let* ((value (* (if d (rational x) (decimal-rational x)) (expt 10 k)))   ; D digits: the exact value rounded, as SBCL
         (sign (cond ((minusp x) "-") (plus "+") (t "")))
         (body (cond (d (fixed-digits value d))
                     ((and w (null d))
                      ;; as many fraction digits as fit
                      (let* ((int (integer-to-string (floor (abs value)) 10))
                             (room (- w (length sign) (length int) 1)))
                        (if (> room 0)
                            (let ((s (fixed-digits value room)))
                              (string-right-trim "0" s))
                            (fixed-digits value 0))))
                     (t (fixed-digits (if (zerop k) x value) nil)))))
    (when (and w d (> (+ (length sign) (length body)) w) (> (length body) 1) (string= (subseq body 0 2) "0."))
      (setq body (subseq body 1)))
    (when (and (null d) (> (length body) 0) (char= (char body (- (length body) 1)) #\.)) (setq body (concatenate 'string body "0")))
    (let ((s (concatenate 'string sign body)))
      (cond ((null w) s)
            ((> (length s) w) (if overflow (make-string w :initial-element overflow) s))
            (t (concatenate 'string (make-string (- w (length s)) :initial-element pad) s))))))

(defun format-exponential (stream d)
  "Interpret ~E field and exponent parameters and emit exponential notation."
  (let* ((w (format-parameter-value d 0 nil)) (digits (format-parameter-value d 1 nil)) (e (format-parameter-value d 2 nil))
         (k (format-parameter-value d 3 1)) (overflow (format-parameter-value d 4 nil)) (pad (format-parameter-value d 5 #\Space))
         (marker (format-parameter-value d 6 nil))
         (x (next-argument d)))
    (if (not (realp x))
        (format-write stream (make-directive #\D (list w) nil nil 0 0) x nil)
        (let ((x (if (floatp x) x (to-single x))))
          (write-string (exponential-string x w digits e k overflow pad marker (format-directive/at d)) stream)))))

(defun exponential-string (x w d e k overflow pad marker plus)
  "Build a scaled mantissa and exponent string with the specified marker and field constraints."
  (let* ((sign (cond ((minusp x) "-") (plus "+") (t "")))
         (r (abs (decimal-rational x)))
         (exponent (if (zerop r) 0
                       (multiple-value-bind (digits kk) (decimal-float-digits (abs x)) (declare (ignore digits)) kk)))
         (scale (- exponent k))
         (mantissa (* r (expt 10 (- scale))))
         (fraction-digits (cond (d (if (> k 0) (- d (- k 1)) d))
                                (t nil)))
         (body (if fraction-digits
                   (fixed-digits mantissa (max fraction-digits 0))
                   (let ((s (fixed-digits (float-like mantissa x) nil))) s))))
    ;; rounding may carry into a new digit
    (when (and fraction-digits (not (zerop r)))
      (let ((int-part (subseq body 0 (position #\. body))))
        (when (if (> k 0) (> (length int-part) k) (string/= int-part "0"))
          (setq scale (+ scale 1) mantissa (* r (expt 10 (- scale)))
                body (fixed-digits mantissa (max fraction-digits 0))))))
    (let* ((exp-digits (integer-to-string (abs scale) 10))
           (exp-digits (if (and e (< (length exp-digits) e))
                           (concatenate 'string (make-string (- e (length exp-digits)) :initial-element #\0) exp-digits)
                           exp-digits))
           (marker (or marker (or (float-exponent-marker x) #\e)))
           (s (concatenate 'string sign body (string marker) (if (minusp scale) "-" "+") exp-digits)))
      (cond ((null w) s)
            ((and (> (length s) w) overflow) (make-string w :initial-element overflow))
            ((> (length s) w) s)
            (t (concatenate 'string (make-string (- w (length s)) :initial-element pad) s))))))

(defun format-general (stream d)
  "Select fixed or exponential output for ~G based on the decimal exponent and precision."
  (let* ((w (format-parameter-value d 0 nil)) (digits (format-parameter-value d 1 nil)) (e (format-parameter-value d 2 nil))
         (k (format-parameter-value d 3 1)) (overflow (format-parameter-value d 4 nil)) (pad (format-parameter-value d 5 #\Space))
         (marker (format-parameter-value d 6 nil))
         (x (next-argument d)))
    (if (not (realp x))
        (format-write stream (make-directive #\D (list w) nil nil 0 0) x nil)
        (let* ((x (if (floatp x) x (to-single x)))
               (n (if (zerop x) 0 (nth-value 1 (decimal-float-digits (abs x)))))
               (ee (if e (+ e 2) 4))
               (ww (if w (- w ee) nil))
               (dd (or digits (max (length (float-digits-or-zero x)) (min n 7))))
               (dd2 (- dd n)))
          (if (<= 0 dd2 dd)
              (progn (write-string (fixed-string x ww dd2 0 overflow pad (format-directive/at d)) stream)
                     (dotimes (i ee) (write-char #\Space stream)))
              (write-string (exponential-string x w digits e k overflow pad marker (format-directive/at d)) stream))))))

(defun float-digits-or-zero (x)
  "Return a single zero digit for zero or the shortest digits and decimal position of the magnitude."
  (if (zerop x) "0" (decimal-float-digits (abs x))))

(defun format-dollars (stream d)
  "Write a monetary field with the requested fractional digits, minimum integer digits and sign placement."
  (let* ((digits (format-parameter-value d 0 2)) (n (format-parameter-value d 1 1)) (w (format-parameter-value d 2 0)) (pad (format-parameter-value d 3 #\Space))
         (x (next-argument d)))
    (if (not (realp x))
        (format-write stream (make-directive #\D (list w) nil nil 0 0) x nil)
        (let* ((sign (cond ((minusp x) "-") ((format-directive/at d) "+") (t "")))
               (body (fixed-digits (rational (abs x)) digits))
               (point (position #\. body))
               (body (if (< point n) (concatenate 'string (make-string (- n point) :initial-element #\0) body) body))
               (total (+ (length sign) (length body))))
          (if (format-directive/colon d)
              (progn (write-string sign stream) (dotimes (i (- w total)) (write-char pad stream)))
              (progn (dotimes (i (- w total)) (write-char pad stream)) (write-string sign stream)))
          (write-string body stream)))))

;;; ---- layout

(defun format-tabulate (stream d)
  "Handle ~T by emitting spaces or requesting a pretty-print tab."
  (if (or (format-directive/colon d) (pretty-stream? (resolve-output-stream stream)))
      (pprint-tab-directive stream d)
      (let ((colnum (format-parameter-value d 0 1)) (colinc (format-parameter-value d 1 1))
            (column (current-stream-column (resolve-output-stream stream))))
        (if (format-directive/at d)
            (let* ((spaces (+ column colnum))
                   (spaces (if (> colinc 0) (* colinc (ceiling spaces colinc)) spaces)))
              (dotimes (i (- spaces column)) (write-char #\Space stream)))
            (cond ((< column colnum) (dotimes (i (- colnum column)) (write-char #\Space stream)))
                  ((> colinc 0)
                   (let ((k (- colinc (mod (- column colnum) colinc))))
                     (unless (= k colinc) (dotimes (i k) (write-char #\Space stream)))
                     (when (= k colinc) nil))))))))

(defun format-goto (d)
  "Reposition the argument cursor relatively or absolutely according to the ~* modifiers."
  (cond ((format-directive/at d)
         (let ((n (format-parameter-value d 0 0)))
           (when (or (< n 0) (> n (length *format-all-arguments*)))
             (signal-format-error (format-directive/start d) "Argument index ~D out of range." n))
           (setq *format-arguments* (nthcdr n *format-all-arguments*))))
        ((format-directive/colon d) (format-back-up (format-parameter-value d 0 1)))
        (t (dotimes (i (format-parameter-value d 0 1)) (next-argument d)))))

(defun format-indirect (stream d)
  "Interpret an indirect control with a separate argument list or the remaining arguments."
  (let ((control (next-argument d)))
    (if (format-directive/at d)
        (let ((*format-control* control))
          (if (functionp control)
              (setq *format-arguments* (apply control stream *format-arguments*))
              (catch 'format-up (interpret-format stream (parse-format control)))))
        (let ((arguments (next-argument d)))
          (format-to stream control arguments)))))

(defun format-case (stream d)
  "Capture a clause and convert its letter case according to the opening modifiers."
  (let* ((text (with-output-to-string (s)
                 (interpret-format s (first (format-directive/clauses d)))))
         (result (cond ((and (format-directive/colon d) (format-directive/at d)) (string-upcase text))
                       ((format-directive/colon d) (string-capitalize text))
                       ((format-directive/at d) (let ((s (string-downcase text)))
                                            (let ((i (position-if #'alpha-char-p s)))
                                              (when i (setf (char s i) (char-upcase (char s i)))))
                                            s))
                       (t (string-downcase text)))))
    (write-string result stream)))

(defun format-conditional (stream d)
  "Choose a clause by numeric index, truth value or the presence of a non-NIL argument."
  (let ((clauses (format-directive/clauses d)))
    (cond ((format-directive/colon d)
           (let ((x (next-argument d)))
             (interpret-format stream (if x (second clauses) (first clauses)))))
          ((format-directive/at d)
           (let ((x (next-argument d)))
             (when x
               (format-back-up 1)
               (interpret-format stream (first clauses)))))
          (t (let* ((n (if (format-directive/parameters d) (format-parameter-value d 0 nil) (next-argument d)))
                    (default (let ((last (car (last (format-directive/separators d)))))
                               (and last (format-directive/colon last))))
                    (clause (cond ((and (integerp n) (>= n 0) (< n (length clauses))
                                        (not (and default (= n (- (length clauses) 1)))))
                                   (nth n clauses))
                                  (default (car (last clauses)))
                                  (t nil))))
               (interpret-format stream clause))))))

(defun format-iteration (stream d)
  "Repeat a clause over arguments or sublists, observing the iteration bound and escape directives."
  (let* ((limit (format-parameter-value d 0 nil))
         (body (or (first (format-directive/clauses d)) (parse-format (next-argument d))))
         (at-least-once (format-directive/colon (format-directive/close d)))
         (count 0))
    (flet ((run-body (arguments)
             ;; returns the unused arguments; ~^ ends this pass
             (let ((*format-arguments* arguments) (*format-all-arguments* arguments)
                   (*format-pprint-stream* nil))
               (catch 'format-up (interpret-format stream body))
               *format-arguments*)))
      (block iteration
        (if (format-directive/at d)
            ;; the remaining arguments
            (do () ((or (and limit (>= count limit))
                        (and (null *format-arguments*) (not (and at-least-once (= count 0))))))
              (if (format-directive/colon d)
                  (let ((sublist (next-argument d)))
                    (when (eq (catch '%format-colon-up (run-body sublist) nil) :stop) (return-from iteration)))
                  (setq *format-arguments*
                        (let ((*format-arguments* *format-arguments*) (*format-all-arguments* *format-arguments*))
                          (catch 'format-up (interpret-format stream body))
                          *format-arguments*)))
              (setq count (+ count 1)))
            (let ((arguments (next-argument d)))
              (do () ((or (and limit (>= count limit))
                          (and (null arguments) (not (and at-least-once (= count 0))))))
                (if (format-directive/colon d)
                    (let ((sublist (pop arguments)))
                      (when (eq (catch '%format-colon-up (run-body sublist) nil) :stop) (return-from iteration)))
                    (setq arguments (run-body arguments)))
                (setq count (+ count 1)))))))))

(defun format-up (d)
  "Test the ~^ escape condition and leave the corresponding formatting or iteration context."
  (let* ((parameters (format-directive/parameters d))
         (stop (case (length parameters)
                 (0 (null *format-arguments*))
                 (1 (eql (format-parameter-value d 0 nil) 0))
                 (2 (eql (format-parameter-value d 0 nil) (format-parameter-value d 1 nil)))
                 (t (<= (format-parameter-value d 0 nil) (format-parameter-value d 1 nil) (format-parameter-value d 2 nil))))))
    (when stop
      (if (format-directive/colon d)
          (throw '%format-colon-up :stop)
          (throw 'format-up nil)))))

(defun format-justification (stream d)
  "Distribute padding among rendered clauses or delegate a ~:> ending to logical block layout."
  (if (format-directive/colon (format-directive/close d))
      (format-logical-block stream d)
      (let* ((clauses (format-directive/clauses d))
             (first-separator (first (format-directive/separators d)))
             (overflow-clause (and first-separator (format-directive/colon first-separator)))
             (texts nil))
        (catch 'format-up
          (dolist (clause clauses)
            (push (with-output-to-string (s) (interpret-format s clause)) texts)))
        (setq texts (nreverse texts))
        (let* ((prefix (when overflow-clause (pop texts)))
               (mincol (format-parameter-value d 0 0)) (colinc (format-parameter-value d 1 1))
               (minpad (format-parameter-value d 2 0)) (padchar (format-parameter-value d 3 #\Space))
               (pad-before (format-directive/colon d)) (pad-after (format-directive/at d))
               (segments texts)
               (gaps (+ (- (length segments) 1) (if pad-before 1 0) (if pad-after 1 0)))
               (gaps (if (and (= gaps 0) (not pad-after)) 1 gaps))
               (text-length (fold-left (lambda (size segment) (+ size (length segment))) 0 segments))
               (total (+ text-length (* minpad (max 0 (- (length segments) 1)))))
               (width (if (<= total mincol) mincol (+ mincol (* colinc (ceiling (- total mincol) colinc)))))
               (padding (- width text-length)))
          (when prefix
            (let ((line-width (or *print-right-margin* 72))
                  (column (current-stream-column (resolve-output-stream stream))))
              (when (> (+ column width) line-width) (write-string prefix stream))))
          (let ((pad-list (let ((base (floor padding gaps)) (extra (mod padding gaps)) (l nil))
                            (dotimes (i gaps (nreverse l))
                              (push (+ base (if (< i extra) 1 0)) l)))))
            ;; single segment without modifiers is right-justified
            (when (and (= (length segments) 1) (not pad-before) (not pad-after))
              (dotimes (i padding) (write-char padchar stream))
              (write-string (car segments) stream)
              (return-from format-justification nil))
            (when pad-before (dotimes (i (pop pad-list)) (write-char padchar stream)))
            (do ((tail segments (cdr tail))) ((atom tail))
              (write-string (car tail) stream)
              (when (or (cdr tail) pad-after)
                (dotimes (i (or (pop pad-list) 0)) (write-char padchar stream)))))))))

(defun format-call (stream d)
  "Invoke a named formatter with STREAM, the next argument, modifiers and resolved parameters."
  (let* ((name (format-directive/clauses d))
         (colon (position #\: name))
         (symbol (if colon
                     (intern (string-upcase (subseq name (if (and (< (+ colon 1) (length name)) (char= (char name (+ colon 1)) #\:)) (+ colon 2) (+ colon 1))))
                             (string-upcase (subseq name 0 colon)))
                     (intern (string-upcase name) "COMMON-LISP-USER")))
         (parameters (resolved-parameters d))
         (argument (next-argument d)))
    (apply (fdefinition symbol) stream argument (format-directive/colon d) (format-directive/at d) parameters)))

;;; the pretty-printing directives (pprint.lisp does the work)
(defun format-newline (stream d)
  "Translate ~_ modifiers into a pretty-print break kind."
  (pprint-newline (cond ((and (format-directive/colon d) (format-directive/at d)) :mandatory)
                        ((format-directive/colon d) :fill)
                        ((format-directive/at d) :miser)
                        (t :linear))
                  stream))
(defun format-indent (stream d)
  "Request ~I indentation relative to the current column or the logical block start."
  (pprint-indent (if (format-directive/colon d) :current :block) (format-parameter-value d 0 0) stream))
(defun pprint-tab-directive (stream d)
  "Translate ~T modifiers and parameters into a line or section tab request."
  (pprint-tab (if (format-directive/colon d)
                  (if (format-directive/at d) :section-relative :section)
                  (if (format-directive/at d) :line-relative :line))
              (format-parameter-value d 0 (if (format-directive/at d) 1 1)) (format-parameter-value d 1 1) stream))
(defun format-logical-block (stream d)
  "Pass a parsed logical block to the pretty printer for interpretation."
  (format-pprint-block stream d))
