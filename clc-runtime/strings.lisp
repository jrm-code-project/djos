;;; -*- mode: lisp; -*-
;;; Characters (CLHS 13) and strings (CLHS 16).  The character set is Unicode (CHAR-CODE-LIMIT
;;; #x110000).  Case follows Latin-1 below 256 (U+00C0-U+00DE <-> U+00E0-U+00FE, except
;;; U+00D7/U+00F7) and above it Unicode's one-to-one case pairs (CLHS 13.1.4.3), taken with the
;;; alphabetic ranges from the host's Unicode data when this file is read; U+00FF pairs with U+0178.

(in-package "DJOS-SYSTEM")

(defun check-char (c)
  "Return C if it is a character, otherwise signal a type error."
  (if (characterp c) c (error 'type-error :datum c :expected-type 'character)))

(defun character (designator)
  "Resolve a character, one-character string or symbol with a one-character name to its character."
  (cond ((characterp designator) designator)
        ((and (stringp designator) (= (length designator) 1)) (char designator 0))
        ((and (symbolp designator) (= (length (symbol-name designator)) 1)) (char (symbol-name designator) 0))
        (t (error 'type-error :datum designator :expected-type 'character-designator))))

(defun char-int (c)
  "Return the integer character code of C, checking that C is a character."
  (char-code (check-char c)))

;;; The tables are computed when this file is read and written as strings of six hex digits per
;;; code (a string literal is compact; a constant vector is built element by element), decoded
;;; when the runtime loads.
;;; (It runs while this file loads, before DIGIT-CHAR-P and PARSE-INTEGER work: it reads the digits
;;; itself.)
(defun decode-code-table (hex)
  "Decode groups of six uppercase hexadecimal digits into a vector of character codes during bootstrap."
  (let* ((n (floor (length hex) 6)) (table (make-array n)) (i 0) (j 0))
    (do () ((>= i n) table)
      (let ((code 0) (k 0))
        (do () ((>= k 6))
          (let ((d (char-code (schar hex j))))
            (setq code (+ (* code 16) (if (< d 65) (- d 48) (- d 55)))))
          (setq j (1+ j) k (1+ k)))
        (setf (svref table i) code))
      (setq i (1+ i)))))

(defparameter *upper-to-lower*
  ;; (upper lower ...) sorted by upper: the case pairs with a code from 256 up
  (decode-code-table
   #.(cl:let ((pairs '()))
       (cl:do ((n 256 (cl:1+ n))) ((cl:>= n cl:char-code-limit))
         (cl:let ((c (cl:code-char n)))
           (cl:when (cl:and c (cl:upper-case-p c))
             (cl:push (cl:cons n (cl:char-code (cl:char-downcase c))) pairs))))
       (cl:format cl:nil "~{~6,'0X~}" (cl:mapcan (cl:lambda (pair) (cl:list (cl:car pair) (cl:cdr pair)))
                                                 (cl:sort pairs #'cl:< :key #'cl:car)))))
  "Alternating uppercase and lowercase codes sorted by uppercase code, for uppercase codes at or above U+0100.")
(defparameter *lower-to-upper*
  ;; (lower upper ...) sorted by lower; U+00FF is lower case, its partner U+0178
  (decode-code-table
   #.(cl:let ((pairs '()))
       (cl:do ((n 255 (cl:1+ n))) ((cl:>= n cl:char-code-limit))
         (cl:let ((c (cl:code-char n)))
           (cl:when (cl:and c (cl:lower-case-p c))
             (cl:push (cl:cons n (cl:char-code (cl:char-upcase c))) pairs))))
       (cl:format cl:nil "~{~6,'0X~}" (cl:mapcan (cl:lambda (pair) (cl:list (cl:car pair) (cl:cdr pair)))
                                                 (cl:sort pairs #'cl:< :key #'cl:car)))))
  "Alternating lowercase and uppercase codes sorted by lowercase code, including U+00FF and its partner U+0178.")
(defparameter *alphabetic-ranges*
  ;; (first last ...): the inclusive ranges of alphabetic codes from 256 up
  (decode-code-table
   #.(cl:let ((result '()) (start nil))
       (cl:do ((n 256 (cl:1+ n))) ((cl:> n cl:char-code-limit))
         (cl:let ((a (cl:and (cl:< n cl:char-code-limit) (cl:code-char n) (cl:alpha-char-p (cl:code-char n)))))
           (cl:cond ((cl:and a (cl:not start)) (cl:setq start n))
                    ((cl:and (cl:not a) start) (cl:push start result) (cl:push (cl:1- n) result) (cl:setq start nil)))))
       (cl:format cl:nil "~{~6,'0X~}" (cl:nreverse result))))
  "Sorted inclusive start and end code pairs for alphabetic characters above Latin-1.")

(defun pair-partner (table code)
  "Binary-search alternating key and partner codes in TABLE for CODE and return its partner or NIL."
  ;; binary search of a (key partner ...) vector: the partner of CODE, or NIL
  (let ((low 0) (high (1- (floor (length table) 2))))
    (do () ((> low high) nil)
      (let* ((mid (floor (+ low high) 2)) (key (svref table (* 2 mid))))
        (cond ((= key code) (return (svref table (1+ (* 2 mid)))))
              ((< key code) (setq low (1+ mid)))
              (t (setq high (1- mid))))))))

(defun in-ranges? (table code)
  "Test whether CODE lies in any of the sorted inclusive ranges stored in TABLE."
  (let ((low 0) (high (1- (floor (length table) 2))))
    (do () ((> low high) nil)
      (let ((mid (floor (+ low high) 2)))
        (cond ((< code (svref table (* 2 mid))) (setq high (1- mid)))
              ((> code (svref table (1+ (* 2 mid)))) (setq low (1+ mid)))
              (t (return t)))))))

;;; For the codes below #x10000, a byte each in a string: 1 upper case, 2 lower case, 4 alphabetic.
;;; The reader and printer ask about every character of a token, and most characters from 256 up
;;; have no case: the byte answers at once, and the tables are searched only for a partner.
(defparameter *bmp-flags*
  (let ((flags (%make-string 65536)) (i 0))
    (do () ((>= i 65536))
      (setf (schar flags i) (code-char 0))
      (setq i (+ i 1)))
    (flet ((add (code bit)
             (when (< code 65536)
               (setf (schar flags code) (code-char (logior (char-code (schar flags code)) bit))))))
      (let ((j 0) (n (length *upper-to-lower*)))
        (do () ((>= j n)) (add (svref *upper-to-lower* j) 1) (setq j (+ j 2))))
      (let ((j 0) (n (length *lower-to-upper*)))
        (do () ((>= j n)) (add (svref *lower-to-upper* j) 2) (setq j (+ j 2))))
      (let ((j 0) (n (length *alphabetic-ranges*)))
        (do () ((>= j n))
          (let ((code (svref *alphabetic-ranges* j)) (last (svref *alphabetic-ranges* (+ j 1))))
            (do () ((or (> code last) (>= code 65536)))
              (add code 4)
              (setq code (+ code 1))))
          (setq j (+ j 2)))))
    flags)
  "Character codes in this string encode flags for BMP case and alphabetic lookup: upper 1, lower 2, alphabetic 4.")

(defun bmp-flag? (n bit)
  "Test mask BIT in the cached character flags for code N from U+0100 through U+FFFF."
  ;; whether code N (256 <= N < #x10000) has flag BIT
  (/= 0 (logand (char-code (schar *bmp-flags* n)) bit)))

(defun upcase-code (n)
  "Return the uppercase partner code of lowercase N, or NIL when there is no such mapping."
  ;; the upper-case partner of code N, or NIL when N is not lower case
  (cond ((<= 97 n 122) (- n 32))
        ((and (<= 224 n 254) (/= n 247)) (- n 32))
        ((< n 255) nil)
        ((and (< n 65536) (not (bmp-flag? n 2))) nil)
        (t (pair-partner *lower-to-upper* n))))
(defun downcase-code (n)
  "Return the lowercase partner code of uppercase N, or NIL when there is no such mapping."
  (cond ((<= 65 n 90) (+ n 32))
        ((and (<= 192 n 222) (/= n 215)) (+ n 32))
        ((< n 256) nil)
        ((and (< n 65536) (not (bmp-flag? n 1))) nil)
        (t (pair-partner *upper-to-lower* n))))

(defun upper-case-p (c)
  "Test whether C has a lowercase partner in the runtime's case mapping."
  (if (downcase-code (char-code (check-char c))) t nil))
(defun lower-case-p (c)
  "Test whether C has an uppercase partner in the runtime's case mapping."
  (if (upcase-code (char-code (check-char c))) t nil))
(defun both-case-p (c)
  "Test whether C belongs to either side of a case pair."
  (or (upper-case-p c) (lower-case-p c)))
(defun char-upcase (c)
  "Return the uppercase partner of C, or C if it has none."
  (let ((u (upcase-code (char-code (check-char c))))) (if u (code-char u) c)))
(defun char-downcase (c)
  "Return the lowercase partner of C, or C if it has none."
  (let ((l (downcase-code (char-code (check-char c))))) (if l (code-char l) c)))

(defun alpha-char-p (c)
  "Test C for alphabetic status using Latin-1 rules and the host-derived Unicode tables."
  (let ((n (char-code (check-char c))))
    (if (< n 256)
        (or (<= 65 n 90) (<= 97 n 122) (= n 170) (= n 181) (= n 186)
            (and (<= 192 n 255) (/= n 215) (/= n 247)))
        (if (< n 65536) (bmp-flag? n 4) (in-ranges? *alphabetic-ranges* n)))))
(defun alphanumericp (c)
  "Test whether C is alphabetic or an ASCII decimal digit."
  (or (alpha-char-p c) (<= 48 (char-code c) 57)))
(defun graphic-char-p (c)
  "Recognize printable ASCII including space and all characters from U+00A0 upward."
  ;; as in SBCL: every character from U+00A0 up is graphic
  (let ((n (char-code (check-char c)))) (or (<= 32 n 126) (>= n 160))))
(defun standard-char-p (c)
  "Recognize printable ASCII including space, plus newline."
  (let ((n (char-code (check-char c)))) (or (<= 32 n 126) (= n 10))))
(defun whitespace-char? (c)
  "Recognize space and ASCII control codes 9 through 13 as whitespace."
  (member (char-code c) '(9 10 11 12 13 32)))

(defun digit-char-p (c &optional (radix 10))
  "Return the weight of ASCII digit or letter C in RADIX, ignoring case, or NIL for an invalid digit."
  (let* ((n (char-code (check-char c)))
         (d (cond ((<= 48 n 57) (- n 48))
                  ((<= 65 n 90) (- n 55))
                  ((<= 97 n 122) (- n 87))
                  (t nil))))
    (if (and d (< d radix)) d nil)))

(defun digit-char (weight &optional (radix 10))
  "Return the digit for WEIGHT in RADIX, using uppercase letters, or NIL outside the radix."
  (if (and (>= weight 0) (< weight radix))
      (char "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ" weight)
      nil))

(defparameter *char-names*
  '((0 . "Nul") (7 . "Bel") (8 . "Backspace") (9 . "Tab") (10 . "Newline") (11 . "Vt")
    (12 . "Page") (13 . "Return") (27 . "Esc") (32 . "Space") (127 . "Rubout")
    (133 . "Next-Line") (160 . "NO-BREAK_SPACE") (12288 . "IDEOGRAPHIC_SPACE"))
  "Association list mapping selected character codes to their preferred names.")

(defparameter *char-name-aliases*
  '(("Null" . 0) ("Linefeed" . 10) ("Escape" . 27) ("Delete" . 127) ("Del" . 127) ("Bell" . 7)
    ("Lf" . 10) ("Cr" . 13) ("Formfeed" . 12) ("Ff" . 12) ("Bs" . 8) ("Sp" . 32) ("Ht" . 9))
  "Alternative character names and their codes accepted by NAME-CHAR.")

(defun char-name (c)
  "Return the preferred name of C, a U+ hexadecimal name for selected codes, or NIL if unnamed."
  (let* ((n (char-code (check-char c))) (entry (assoc n *char-names*)))
    (cond (entry (cdr entry))
          ;; the control characters, and from 256 up every character: "U+" and the code in hex
          ;; (NAME-CHAR reads such a name back)
          ((or (< n 32) (<= 127 n 160) (>= n 256))
           (concatenate 'string "U+" (integer-to-string n 16)))
          (t nil))))

(defun name-char (name)
  "Resolve a character name, alias, U+ hexadecimal code or single-character string, returning NIL if unknown."
  (let ((name (string name)))
    (or (dolist (e *char-names* nil) (when (string-equal (cdr e) name) (return (code-char (car e)))))
        (dolist (e *char-name-aliases* nil) (when (string-equal (car e) name) (return (code-char (cdr e)))))
        (and (> (length name) 2) (string-equal (subseq name 0 2) "U+")
             (let ((code (parse-integer name :start 2 :radix 16 :junk-allowed t)))
               (and code (< code char-code-limit) (code-char code))))
        (and (= (length name) 1) (char name 0)))))

(macrolet ((define-char-comparison (name test key)
             `(defun ,name (c &rest more)
                ,(case name
                   (char= "Test whether all characters have the same code.")
                   (char< "Test whether character codes strictly increase.")
                   (char> "Test whether character codes strictly decrease.")
                   (char<= "Test whether character codes are nondecreasing.")
                   (char>= "Test whether character codes are nonincreasing.")
                   (char-equal "Test whether all characters match after uppercasing.")
                   (char-lessp "Test whether uppercased character codes strictly increase.")
                   (char-greaterp "Test whether uppercased character codes strictly decrease.")
                   (char-not-greaterp "Test whether uppercased character codes are nondecreasing.")
                   (char-not-lessp "Test whether uppercased character codes are nonincreasing."))
                (let ((a (,key (check-char c))))
                  (dolist (d more t)
                    (let ((b (,key (check-char d))))
                      (unless (,test a b) (return nil))
                      (setq a b)))))))
  (define-char-comparison char= = char-code)
  (define-char-comparison char< < char-code)
  (define-char-comparison char> > char-code)
  (define-char-comparison char<= <= char-code)
  (define-char-comparison char>= >= char-code)
  (define-char-comparison char-equal = folded-code)
  (define-char-comparison char-lessp < folded-code)
  (define-char-comparison char-greaterp > folded-code)
  (define-char-comparison char-not-greaterp <= folded-code)
  (define-char-comparison char-not-lessp >= folded-code))

(defun folded-code (c)
  "Return the code of C after uppercasing for case-insensitive comparisons."
  (char-code (char-upcase c)))

(defun char/= (c &rest more)
  "Test whether all characters are pairwise distinct, distinguishing case."
  (let ((all (cons c more)))
    (do () ((null all) t)
      (when (member (car all) (cdr all) :test #'char=) (return nil))
      (setq all (cdr all)))))
(defun char-not-equal (c &rest more)
  "Test whether all characters are pairwise distinct after case folding."
  (let ((all (cons c more)))
    (do () ((null all) t)
      (when (member (car all) (cdr all) :test #'char-equal) (return nil))
      (setq all (cdr all)))))

;;; ---- strings

(defun string (x)
  "Return X if a string, a symbol's name or a one-character string for a character."
  (cond ((stringp x) x)
        ((symbolp x) (symbol-name x))
        ((characterp x) (let ((s (new-string 1 (if (< (char-code x) 256) 'base-char 'character)))) (%set-schar s 0 x) s))
        (t (error 'type-error :datum x :expected-type 'string-designator))))

(defun make-string (size &key (initial-element (code-char 0)) (element-type 'character))
  "Allocate a simple string of SIZE characters filled with INITIAL-ELEMENT, defaulting to character code zero."
  (let ((s (new-string size (if (eq (upgrade-element-type element-type) 'base-char) 'base-char 'character))))
    (dotimes (i size s) (%set-schar s i initial-element))))

(defun string-case (string start end function copy)
  "Apply FUNCTION to characters from START below END, writing into a copy if COPY is true or into STRING otherwise."
  (let* ((s (if copy (copy-seq (string string)) string)))
    (multiple-value-bind (start end) (bounds s start end)
      (do ((i start (+ i 1))) ((>= i end) s)
        (setf (char s i) (funcall function (char s i)))))))

(defun string-upcase (string &key (start 0) end)
  "Return a copy with characters in the selected range converted to uppercase."
  (string-case string start end #'char-upcase t))
(defun string-downcase (string &key (start 0) end)
  "Return a copy with characters in the selected range converted to lowercase."
  (string-case string start end #'char-downcase t))
(defun nstring-upcase (string &key (start 0) end)
  "Uppercase the selected characters of STRING in place and return STRING."
  (string-case string start end #'char-upcase nil))
(defun nstring-downcase (string &key (start 0) end)
  "Lowercase the selected characters of STRING in place and return STRING."
  (string-case string start end #'char-downcase nil))

(defun capitalize-range (s start end)
  "In the selected range of S, uppercase the first character of each alphanumeric run and lowercase the rest in place."
  (multiple-value-bind (start end) (bounds s start end)
    (let ((in-word nil))
      (do ((i start (+ i 1))) ((>= i end) s)
        (let ((c (char s i)))
          (if (alphanumericp c)
              (progn (setf (char s i) (if in-word (char-downcase c) (char-upcase c)))
                     (setq in-word t))
              (setq in-word nil)))))))
(defun string-capitalize (string &key (start 0) end)
  "Return a copy with alphanumeric words capitalized, treating START as a word boundary."
  (capitalize-range (copy-seq (string string)) start end))
(defun nstring-capitalize (string &key (start 0) end)
  "Capitalize alphanumeric words in the selected range in place and return STRING."
  (capitalize-range string start end))

(defun string-left-trim (bag string)
  "Remove the longest prefix consisting entirely of characters in BAG."
  (let* ((s (string string)) (n (length s)) (i 0))
    (do () ((or (>= i n) (not (find (char s i) bag)))) (setq i (+ i 1)))
    (if (= i 0) s (subseq s i))))
(defun string-right-trim (bag string)
  "Remove the longest suffix consisting entirely of characters in BAG."
  (let* ((s (string string)) (n (length s)) (j n))
    (do () ((or (<= j 0) (not (find (char s (- j 1)) bag)))) (setq j (- j 1)))
    (if (= j n) s (subseq s 0 j))))
(defun string-trim (bag string)
  "Strip characters in BAG from both ends of the designated string."
  (string-left-trim bag (string-right-trim bag string)))

(defun string-compare (string1 string2 start1 end1 start2 end2 fold)
  "Compare the selected ranges, ignoring case if FOLD is true. Return -1, 0 or 1 and the
first mismatch index in STRING1, or its range end when the ranges match."
  (let ((s1 (string string1)) (s2 (string string2)))
    (multiple-value-bind (start1 end1) (bounds s1 start1 end1)
      (multiple-value-bind (start2 end2) (bounds s2 start2 end2)
        (let ((i start1) (j start2))
          (do () ((or (>= i end1) (>= j end2))
                  ;; both ended: equal; only STRING1 ended: less
                  (values (cond ((< i end1) 1) ((< j end2) -1) (t 0)) i))
            (let ((a (char-code (if fold (char-upcase (char s1 i)) (char s1 i))))
                  (b (char-code (if fold (char-upcase (char s2 j)) (char s2 j)))))
              (cond ((< a b) (return (values -1 i)))
                    ((> a b) (return (values 1 i)))))
            (setq i (+ i 1) j (+ j 1))))))))

(macrolet ((define-string-comparison (name fold test)
             `(defun ,name (string1 string2 &key (start1 0) end1 (start2 0) end2)
                ,(case name
                   (string< "Return the mismatch index in STRING1 if its range precedes STRING2's, else NIL.")
                   (string> "Return the mismatch index in STRING1 if its range follows STRING2's, else NIL.")
                   (string<= "Return the mismatch index in STRING1 if less, its range end if equal, or NIL if greater.")
                   (string>= "Return the mismatch index in STRING1 if greater, its range end if equal, or NIL if less.")
                   (string/= "Return the first mismatch index in STRING1 or NIL if the selected ranges match exactly.")
                   (string-lessp "Ignoring case, return the mismatch index in STRING1 if its range precedes STRING2's, else NIL.")
                   (string-greaterp "Ignoring case, return the mismatch index in STRING1 if its range follows STRING2's, else NIL.")
                   (string-not-greaterp "Ignoring case, return the mismatch index in STRING1 if less, its range end if equal, else NIL.")
                   (string-not-lessp "Ignoring case, return the mismatch index in STRING1 if greater, its range end if equal, else NIL.")
                   (string-not-equal "Return the first mismatch index in STRING1 after folding case, or NIL for equal ranges."))
                (multiple-value-bind (order index) (string-compare string1 string2 start1 end1 start2 end2 ,fold)
                  (if ,test index nil)))))
  (define-string-comparison string< nil (< order 0))
  (define-string-comparison string> nil (> order 0))
  (define-string-comparison string<= nil (<= order 0))
  (define-string-comparison string>= nil (>= order 0))
  (define-string-comparison string/= nil (/= order 0))
  (define-string-comparison string-lessp t (< order 0))
  (define-string-comparison string-greaterp t (> order 0))
  (define-string-comparison string-not-greaterp t (<= order 0))
  (define-string-comparison string-not-lessp t (>= order 0))
  (define-string-comparison string-not-equal t (/= order 0)))

(defun string= (string1 string2 &key (start1 0) end1 (start2 0) end2)
  "Test whether the selected ranges of STRING1 and STRING2 match exactly, including case."
  (= (string-compare string1 string2 start1 end1 start2 end2 nil) 0))
(defun string-equal (string1 string2 &key (start1 0) end1 (start2 0) end2)
  "Test whether the selected ranges of STRING1 and STRING2 match after uppercasing."
  (= (string-compare string1 string2 start1 end1 start2 end2 t) 0))

;;; EQUAL on non-simple strings and bit vectors
(defun equal-hook (x y)
  "Extend EQUAL to strings, bit vectors and pathnames, returning NIL for other pairs."
  (cond ((and (stringp x) (stringp y)) (string= x y))
        ((and (bit-vector-p x) (bit-vector-p y))
         (and (= (length x) (length y)) (every #'eql x y)))
        ((and (pathname-object? x) (pathname-object? y)) (pathname-equal x y))
        (t nil)))

;; PATHNAMEP is defined by pathnames.lisp, which loads later
(defun pathname-object? (x)
  "Test for a pathname instance, returning NIL before PATHNAMEP has been loaded."
  (and (instance? x) (fboundp 'pathnamep) (pathnamep x)))
