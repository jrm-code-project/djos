;;; -*- mode: lisp; -*-
;;; Characters (CLHS 13) and strings (CLHS 16).  The character set is Unicode (CHAR-CODE-LIMIT
;;; #x110000).  Case follows Latin-1 below 256 (U+00C0-U+00DE <-> U+00E0-U+00FE, except
;;; U+00D7/U+00F7) and above it Unicode's one-to-one case pairs (CLHS 13.1.4.3), taken with the
;;; alphabetic ranges from the host's Unicode data when this file is read; U+00FF pairs with U+0178.

(in-package "DJOS-SYSTEM")

(defun %check-char (c) (if (characterp c) c (error 'type-error :datum c :expected-type 'character)))

(defun character (designator)
  (cond ((characterp designator) designator)
        ((and (stringp designator) (= (length designator) 1)) (char designator 0))
        ((and (symbolp designator) (= (length (symbol-name designator)) 1)) (char (symbol-name designator) 0))
        (t (error 'type-error :datum designator :expected-type 'character-designator))))

(defun char-int (c) (char-code (%check-char c)))

;;; The tables are computed when this file is read and written as strings of six hex digits per
;;; code (a string literal is compact; a constant vector is built element by element), decoded
;;; when the runtime loads.
;;; (It runs while this file loads, before DIGIT-CHAR-P and PARSE-INTEGER work: it reads the digits
;;; itself.)
(defun %decode-code-table (hex)
  (let* ((n (floor (length hex) 6)) (table (make-array n)) (i 0) (j 0))
    (loop (when (>= i n) (return table))
          (let ((code 0) (k 0))
            (loop (when (>= k 6) (return))
                  (let ((d (char-code (schar hex j))))
                    (setq code (+ (* code 16) (if (< d 65) (- d 48) (- d 55)))))
                  (setq j (1+ j) k (1+ k)))
            (setf (svref table i) code))
          (setq i (1+ i)))))

(defparameter %*upper-to-lower*
  ;; (upper lower ...) sorted by upper: the case pairs with a code from 256 up
  (%decode-code-table
   #.(cl:let ((pairs (cl:loop for n from 256 below cl:char-code-limit
                              for c = (cl:code-char n)
                              when (cl:and c (cl:upper-case-p c))
                                collect (cl:cons n (cl:char-code (cl:char-downcase c))))))
       (cl:format cl:nil "~{~6,'0X~}" (cl:loop for (u . l) in (cl:sort pairs #'cl:< :key #'cl:car) collect u collect l)))))
(defparameter %*lower-to-upper*
  ;; (lower upper ...) sorted by lower; U+00FF is lower case, its partner U+0178
  (%decode-code-table
   #.(cl:let ((pairs (cl:loop for n from 255 below cl:char-code-limit
                              for c = (cl:code-char n)
                              when (cl:and c (cl:lower-case-p c))
                                collect (cl:cons n (cl:char-code (cl:char-upcase c))))))
       (cl:format cl:nil "~{~6,'0X~}" (cl:loop for (l . u) in (cl:sort pairs #'cl:< :key #'cl:car) collect l collect u)))))
(defparameter %*alphabetic-ranges*
  ;; (first last ...): the inclusive ranges of alphabetic codes from 256 up
  (%decode-code-table
   #.(cl:let ((result '()) (start nil))
       (cl:loop for n from 256 to cl:char-code-limit
                for a = (cl:and (cl:< n cl:char-code-limit) (cl:code-char n) (cl:alpha-char-p (cl:code-char n)))
                do (cl:cond ((cl:and a (cl:not start)) (cl:setq start n))
                            ((cl:and (cl:not a) start) (cl:push start result) (cl:push (cl:1- n) result) (cl:setq start nil))))
       (cl:format cl:nil "~{~6,'0X~}" (cl:nreverse result)))))

(defun %pair-partner (table code)
  ;; binary search of a (key partner ...) vector: the partner of CODE, or NIL
  (let ((low 0) (high (1- (floor (length table) 2))))
    (loop (when (> low high) (return nil))
          (let* ((mid (floor (+ low high) 2)) (key (svref table (* 2 mid))))
            (cond ((= key code) (return (svref table (1+ (* 2 mid)))))
                  ((< key code) (setq low (1+ mid)))
                  (t (setq high (1- mid))))))))

(defun %in-ranges-p (table code)
  (let ((low 0) (high (1- (floor (length table) 2))))
    (loop (when (> low high) (return nil))
          (let ((mid (floor (+ low high) 2)))
            (cond ((< code (svref table (* 2 mid))) (setq high (1- mid)))
                  ((> code (svref table (1+ (* 2 mid)))) (setq low (1+ mid)))
                  (t (return t)))))))

;;; For the codes below #x10000, a byte each in a string: 1 upper case, 2 lower case, 4 alphabetic.
;;; The reader and printer ask about every character of a token, and most characters from 256 up
;;; have no case: the byte answers at once, and the tables are searched only for a partner.
(defparameter %*bmp-flags*
  (let ((flags (%make-string 65536)) (i 0))
    (loop (when (>= i 65536) (return))
          (setf (schar flags i) (code-char 0))
          (setq i (+ i 1)))
    (flet ((add (code bit)
             (when (< code 65536)
               (setf (schar flags code) (code-char (logior (char-code (schar flags code)) bit))))))
      (let ((j 0) (n (length %*upper-to-lower*)))
        (loop (when (>= j n) (return)) (add (svref %*upper-to-lower* j) 1) (setq j (+ j 2))))
      (let ((j 0) (n (length %*lower-to-upper*)))
        (loop (when (>= j n) (return)) (add (svref %*lower-to-upper* j) 2) (setq j (+ j 2))))
      (let ((j 0) (n (length %*alphabetic-ranges*)))
        (loop (when (>= j n) (return))
              (let ((code (svref %*alphabetic-ranges* j)) (last (svref %*alphabetic-ranges* (+ j 1))))
                (loop (when (or (> code last) (>= code 65536)) (return))
                      (add code 4)
                      (setq code (+ code 1))))
              (setq j (+ j 2)))))
    flags))

(defun %bmp-flag-p (n bit)
  ;; whether code N (256 <= N < #x10000) has flag BIT
  (/= 0 (logand (char-code (schar %*bmp-flags* n)) bit)))

(defun %upcase-code (n)
  ;; the upper-case partner of code N, or NIL when N is not lower case
  (cond ((<= 97 n 122) (- n 32))
        ((and (<= 224 n 254) (/= n 247)) (- n 32))
        ((< n 255) nil)
        ((and (< n 65536) (not (%bmp-flag-p n 2))) nil)
        (t (%pair-partner %*lower-to-upper* n))))
(defun %downcase-code (n)
  (cond ((<= 65 n 90) (+ n 32))
        ((and (<= 192 n 222) (/= n 215)) (+ n 32))
        ((< n 256) nil)
        ((and (< n 65536) (not (%bmp-flag-p n 1))) nil)
        (t (%pair-partner %*upper-to-lower* n))))

(defun upper-case-p (c) (if (%downcase-code (char-code (%check-char c))) t nil))
(defun lower-case-p (c) (if (%upcase-code (char-code (%check-char c))) t nil))
(defun both-case-p (c) (or (upper-case-p c) (lower-case-p c)))
(defun char-upcase (c)
  (let ((u (%upcase-code (char-code (%check-char c))))) (if u (code-char u) c)))
(defun char-downcase (c)
  (let ((l (%downcase-code (char-code (%check-char c))))) (if l (code-char l) c)))

(defun alpha-char-p (c)
  (let ((n (char-code (%check-char c))))
    (if (< n 256)
        (or (<= 65 n 90) (<= 97 n 122) (= n 170) (= n 181) (= n 186)
            (and (<= 192 n 255) (/= n 215) (/= n 247)))
        (if (< n 65536) (%bmp-flag-p n 4) (%in-ranges-p %*alphabetic-ranges* n)))))
(defun alphanumericp (c) (or (alpha-char-p c) (<= 48 (char-code c) 57)))
(defun graphic-char-p (c)
  ;; as in SBCL: every character from U+00A0 up is graphic
  (let ((n (char-code (%check-char c)))) (or (<= 32 n 126) (>= n 160))))
(defun standard-char-p (c)
  (let ((n (char-code (%check-char c)))) (or (<= 32 n 126) (= n 10))))
(defun whitespace-char-p (c)
  (member (char-code c) '(9 10 11 12 13 32)))

(defun digit-char-p (c &optional (radix 10))
  (let* ((n (char-code (%check-char c)))
         (d (cond ((<= 48 n 57) (- n 48))
                  ((<= 65 n 90) (- n 55))
                  ((<= 97 n 122) (- n 87))
                  (t nil))))
    (if (and d (< d radix)) d nil)))

(defun digit-char (weight &optional (radix 10))
  (if (and (>= weight 0) (< weight radix))
      (char "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ" weight)
      nil))

(defparameter *char-names*
  '((0 . "Nul") (7 . "Bel") (8 . "Backspace") (9 . "Tab") (10 . "Newline") (12 . "Page")
    (13 . "Return") (27 . "Esc") (32 . "Space") (127 . "Rubout")))

(defparameter *char-name-aliases*
  '(("Null" . 0) ("Linefeed" . 10) ("Escape" . 27) ("Delete" . 127) ("Del" . 127) ("Bell" . 7)
    ("Lf" . 10) ("Cr" . 13) ("Formfeed" . 12) ("Ff" . 12) ("Bs" . 8) ("Sp" . 32) ("Ht" . 9)))

(defun char-name (c)
  (let* ((n (char-code (%check-char c))) (entry (assoc n *char-names*)))
    (cond (entry (cdr entry))
          ;; the control characters, and from 256 up every character: "U+" and the code in hex
          ;; (NAME-CHAR reads such a name back)
          ((or (< n 32) (<= 127 n 160) (>= n 256))
           (concatenate 'string "U+" (%integer-to-string n 16)))
          (t nil))))

(defun name-char (name)
  (let ((name (string name)))
    (or (dolist (e *char-names* nil) (when (string-equal (cdr e) name) (return (code-char (car e)))))
        (dolist (e *char-name-aliases* nil) (when (string-equal (car e) name) (return (code-char (cdr e)))))
        (and (> (length name) 2) (string-equal (subseq name 0 2) "U+")
             (let ((code (parse-integer name :start 2 :radix 16 :junk-allowed t)))
               (and code (< code char-code-limit) (code-char code))))
        (and (= (length name) 1) (char name 0)))))

(macrolet ((define-char-comparison (name test key)
             `(defun ,name (c &rest more)
                (let ((a (,key (%check-char c))))
                  (dolist (d more t)
                    (let ((b (,key (%check-char d))))
                      (unless (,test a b) (return nil))
                      (setq a b)))))))
  (define-char-comparison char= = char-code)
  (define-char-comparison char< < char-code)
  (define-char-comparison char> > char-code)
  (define-char-comparison char<= <= char-code)
  (define-char-comparison char>= >= char-code)
  (define-char-comparison char-equal = %folded-code)
  (define-char-comparison char-lessp < %folded-code)
  (define-char-comparison char-greaterp > %folded-code)
  (define-char-comparison char-not-greaterp <= %folded-code)
  (define-char-comparison char-not-lessp >= %folded-code))

(defun %folded-code (c) (char-code (char-upcase c)))

(defun char/= (c &rest more)
  (let ((all (cons c more)))
    (loop (when (null all) (return t))
          (when (member (car all) (cdr all) :test #'char=) (return nil))
          (setq all (cdr all)))))
(defun char-not-equal (c &rest more)
  (let ((all (cons c more)))
    (loop (when (null all) (return t))
          (when (member (car all) (cdr all) :test #'char-equal) (return nil))
          (setq all (cdr all)))))

;;; ---- strings

(defun string (x)
  (cond ((stringp x) x)
        ((symbolp x) (symbol-name x))
        ((characterp x) (let ((s (%new-string 1 (if (< (char-code x) 256) 'base-char 'character)))) (%set-schar s 0 x) s))
        (t (error 'type-error :datum x :expected-type 'string-designator))))

(defun make-string (size &key (initial-element (code-char 0)) (element-type 'character))
  (let ((s (%new-string size (if (eq (%upgrade-element-type element-type) 'base-char) 'base-char 'character))))
    (dotimes (i size s) (%set-schar s i initial-element))))

(defun %string-case (string start end function copy)
  (let* ((s (if copy (copy-seq (string string)) string)))
    (multiple-value-bind (start end) (%bounds s start end)
      (do ((i start (+ i 1))) ((>= i end) s)
        (setf (char s i) (funcall function (char s i)))))))

(defun string-upcase (string &key (start 0) end) (%string-case string start end #'char-upcase t))
(defun string-downcase (string &key (start 0) end) (%string-case string start end #'char-downcase t))
(defun nstring-upcase (string &key (start 0) end) (%string-case string start end #'char-upcase nil))
(defun nstring-downcase (string &key (start 0) end) (%string-case string start end #'char-downcase nil))

(defun %capitalize (s start end)
  (multiple-value-bind (start end) (%bounds s start end)
    (let ((in-word nil))
      (do ((i start (+ i 1))) ((>= i end) s)
        (let ((c (char s i)))
          (if (alphanumericp c)
              (progn (setf (char s i) (if in-word (char-downcase c) (char-upcase c)))
                     (setq in-word t))
              (setq in-word nil)))))))
(defun string-capitalize (string &key (start 0) end) (%capitalize (copy-seq (string string)) start end))
(defun nstring-capitalize (string &key (start 0) end) (%capitalize string start end))

(defun string-left-trim (bag string)
  (let* ((s (string string)) (n (length s)) (i 0))
    (loop (when (or (>= i n) (not (find (char s i) bag))) (return)) (setq i (+ i 1)))
    (if (= i 0) s (subseq s i))))
(defun string-right-trim (bag string)
  (let* ((s (string string)) (n (length s)) (j n))
    (loop (when (or (<= j 0) (not (find (char s (- j 1)) bag))) (return)) (setq j (- j 1)))
    (if (= j n) s (subseq s 0 j))))
(defun string-trim (bag string) (string-left-trim bag (string-right-trim bag string)))

(defun %string-compare (string1 string2 start1 end1 start2 end2 fold)
  "(values order index): ORDER is -1, 0 or 1; INDEX is the mismatch index in STRING1."
  (let ((s1 (string string1)) (s2 (string string2)))
    (multiple-value-bind (start1 end1) (%bounds s1 start1 end1)
      (multiple-value-bind (start2 end2) (%bounds s2 start2 end2)
        (let ((i start1) (j start2))
          (loop
            (cond ((and (>= i end1) (>= j end2)) (return (values 0 i)))
                  ((>= i end1) (return (values -1 i)))
                  ((>= j end2) (return (values 1 i))))
            (let ((a (char-code (if fold (char-upcase (char s1 i)) (char s1 i))))
                  (b (char-code (if fold (char-upcase (char s2 j)) (char s2 j)))))
              (cond ((< a b) (return (values -1 i)))
                    ((> a b) (return (values 1 i)))))
            (setq i (+ i 1) j (+ j 1))))))))

(macrolet ((define-string-comparison (name fold test)
             `(defun ,name (string1 string2 &key (start1 0) end1 (start2 0) end2)
                (multiple-value-bind (order index) (%string-compare string1 string2 start1 end1 start2 end2 ,fold)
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
  (= (%string-compare string1 string2 start1 end1 start2 end2 nil) 0))
(defun string-equal (string1 string2 &key (start1 0) end1 (start2 0) end2)
  (= (%string-compare string1 string2 start1 end1 start2 end2 t) 0))

;;; EQUAL on non-simple strings and bit vectors
(defun %equal-hook (x y)
  (cond ((and (stringp x) (stringp y)) (string= x y))
        ((and (bit-vector-p x) (bit-vector-p y))
         (and (= (length x) (length y)) (every #'eql x y)))
        ((and (%pathname-object-p x) (%pathname-object-p y)) (%pathname-equal x y))
        (t nil)))

;; PATHNAMEP is defined by pathnames.lisp, which loads later
(defun %pathname-object-p (x) (and (%instancep x) (fboundp 'pathnamep) (pathnamep x)))
