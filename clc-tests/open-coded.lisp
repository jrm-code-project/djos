(in-package "DJOS-CL-USER")

;;; Division, EQL and AREF with two subscripts, open-coded (D181), at the edges of their fast paths.
;;; The operands come through functions so that neither compiler knows them.

(progn (defun oc-id (x) x) (declaim (notinline oc-id)) (defun oc-div (a b) (/ (oc-id a) (oc-id b))) (defun oc-eql (a b) (eql (oc-id a) (oc-id b))) nil)
(progn (defun oc-try (f &rest args) (handler-case (apply f args) (division-by-zero () :zero) (floating-point-overflow () :overflow) (type-error () :type) (error () :error))) nil)
;; fixnums: exact, ratios, signs, zero, the one quotient that is no fixnum, bignums
(mapcar #'oc-div '(6 7 -6 6 -7 0 0 1 -1 1024 6 -9) '(3 2 3 -3 -2 5 -5 -1 -1 2 4 -6))
(list (oc-div (- (expt 2 62)) -1) (oc-div (- (expt 2 62)) 1) (oc-div (- (expt 2 62)) 2) (oc-div (1- (expt 2 62)) -1) (oc-div (- (expt 2 62)) (- (expt 2 62))) (oc-div (expt 2 62) 2) (oc-div 3 (expt 2 62)) (oc-div (expt 2 80) (expt 2 70)))
(list (oc-try #'oc-div 1 0) (oc-try #'oc-div 0 0) (oc-try #'oc-div 1.5 0) (oc-try #'oc-div 1.5 0.0) (oc-try #'oc-div 1d0 0d0) (oc-try #'oc-div 'a 2) (oc-try #'oc-div 2 'a) (oc-try #'oc-div 1/2 0))
(list (oc-div 1/2 3) (oc-div 3 1/2) (oc-div 1/2 1/2) (oc-div #c(1 2) 2) (oc-div 1/2 0.5) (oc-div 1 2.0) (oc-div 1.0 3) (oc-div 1.0 3.0) (oc-div 1d0 3) (oc-div 1.0 3d0) (oc-div -7.5 2.5) (oc-div 0 2.5) (oc-div 2.5 -10))
(list (oc-div 16777217 2.0) (oc-div 1.0 16777217) (oc-div (1+ (expt 2 53)) 2d0) (oc-div 1d0 (expt 2 60)) (oc-try #'oc-div 1e38 1e-5) (oc-try #'oc-div 1d300 1d-300) (multiple-value-list (integer-decode-float (oc-div 1.5e-38 3.0))) (oc-div 1e10 1e-10))
(list (/ 6 3) (/ 2) (/ 2.0) (/ 60 2 3 5) (/ 7 2 0.5) (funcall #'/ 6 4) (apply #'/ '(6 3 2)) (reduce #'/ '(120 2 3)) (let ((n 0)) (list (/ (incf n) (incf n)) n)))
(let ((s 0)) (do ((a -20 (+ a 1))) ((> a 20) s) (do ((b -7 (+ b 1))) ((> b 7)) (unless (= b 0) (let ((q (/ a b))) (unless (= (* q b) a) (setq s :wrong)) (when (integerp q) (incf s)))))))
;; quotients of many floats, single and double, some subnormal, bit for bit: a hash of their parts
(let ((x 12345) (h 0)) (flet ((next () (setq x (mod (+ (* x 1103515245) 12345) 2147483648)))) (dotimes (i 4000 h) (let* ((a (scale-float (float (1+ (mod (next) 16777215)) 1.0) (- (mod (next) 60) 100))) (b (scale-float (float (1+ (mod (next) 16777215)) 1.0) (- (mod (next) 60) 10))) (q (oc-div a b)) (d (oc-div (float a 1d0) (float (- b) 1d0)))) (dolist (f (list q d)) (multiple-value-bind (m e s) (if (zerop f) (values 0 0 1) (integer-decode-float f)) (setq h (mod (+ (* h 31) (* s m) (* 7 (+ e (integer-length m)))) 1000000007))))))))
;; EQL: symbols, characters, fixnums, and numbers that are not EQ
(list (oc-eql 'a 'a) (oc-eql 'a 'b) (oc-eql nil nil) (oc-eql 0 0) (oc-eql 0 0.0) (oc-eql 1.5 1.5) (oc-eql 0.0 -0.0) (oc-eql #\a #\a) (oc-eql #\a 97) (oc-eql "a" (copy-seq "a")) (oc-eql 1 'a))
(list (oc-eql (expt 2 70) (expt 2 70)) (oc-eql (expt 2 70) (expt 2 71)) (oc-eql 1.5d0 (* 3 0.5d0)) (oc-eql 1.5d0 1.5) (oc-eql 0d0 -0d0) (oc-eql 1/3 (/ 2 6)) (oc-eql 1/3 2/3) (oc-eql #c(1 2) (complex 1 2)) (oc-eql #c(1 2.0) #c(1.0 2.0)) (oc-eql (expt 2 70) 1) (oc-eql 1 (expt 2 70)))
(mapcar (lambda (x) (list (eql x 0) (eql 'a x) (eql x #\a) (eql x nil) (eql x 1180591620717411303424) (eql 1.5d0 x) (case x (0 :zero) ((a b) :symbol) (#\a :character) (1180591620717411303424 :big) (1.5d0 :double) (t :other)))) (list 0 'a #\a nil (expt 2 70) (* 3 0.5d0) 1))
;; AREF with two subscripts: shapes, bounds, other ranks and storage
(progn (defun oc-ref (a i j) (aref a i j)) (defun oc-set (a i j v) (setf (aref a i j) v)) nil)
(let ((a (make-array '(3 4) :initial-element 0))) (dotimes (i 3) (dotimes (j 4) (oc-set a i j (+ (* 10 i) j)))) (list a (oc-ref a 2 3) (oc-ref a 0 0) (oc-ref a 1 0) (row-major-aref a 7) (oc-set a 1 1 :x) a))
(let ((a (make-array '(3 4) :initial-element 0))) (list (oc-try #'oc-ref a 3 0) (oc-try #'oc-ref a 0 4) (oc-try #'oc-ref a -1 0) (oc-try #'oc-ref a 0 -1) (oc-try #'oc-ref a 1.0 0) (oc-try #'oc-ref a 0 'x) (oc-try #'oc-ref a (expt 2 70) 0) (oc-try #'oc-set a 3 0 1) (oc-try #'oc-set a 0 4 1) (oc-try #'oc-set a nil 0 1) a))
(list (not (integerp (oc-try #'oc-ref (vector 1 2 3) 0 0))) (not (integerp (oc-try #'oc-ref (make-array '(2 2 2) :initial-element 0) 0 0))) (not (integerp (oc-try #'oc-ref (make-array '() :initial-element 0) 0 0))) (not (integerp (oc-try #'oc-ref (make-array 4 :adjustable t :initial-element 0) 0 0))) (oc-try #'oc-ref 'a 0 0) (oc-try #'oc-ref nil 0 0) (oc-try #'oc-ref (make-array '(0 5)) 0 0) (oc-try #'oc-ref (make-array '(5 0)) 0 0))
(list (let ((a (make-array '(2 3) :element-type '(unsigned-byte 8) :initial-element 7))) (oc-set a 1 2 255) (list (oc-ref a 1 2) (oc-ref a 0 0) (oc-try #'oc-set a 0 0 256))) (let ((a (make-array '(2 3) :element-type 'character :initial-element #\a))) (oc-set a 1 2 #\z) (list (oc-ref a 1 2) (oc-ref a 0 0))) (let ((a (make-array '(2 3) :element-type 'bit :initial-element 0))) (oc-set a 1 2 1) (list a (oc-try #'oc-set a 0 0 2) (oc-ref a 1 2))) (let ((a (make-array '(2 2) :element-type 'fixnum :initial-element 0))) (oc-set a 1 0 5) (list a (oc-try #'oc-set a 0 0 'x))))
(let* ((a (make-array '(3 4) :initial-element 0)) (d (make-array '(2 3) :displaced-to a :displaced-index-offset 2)) (g (make-array '(2 2) :adjustable t :initial-element 1))) (oc-set d 1 2 :end) (oc-set g 1 1 9) (setq g (adjust-array g '(3 3) :initial-element 2)) (oc-set g 2 2 8) (list a (oc-ref d 1 2) (oc-ref a 1 3) g (oc-ref g 1 1) (oc-ref g 2 2)))
(let ((a (make-array '(2 2) :initial-element 0)) (log '())) (list (aref a (progn (push 1 log) 1) (progn (push 2 log) 0)) (setf (aref a (progn (push 3 log) 1) (progn (push 4 log) 1)) (progn (push 5 log) :v)) (reverse log) (incf (aref a 0 1) 5) a))
;; stores of young objects into an old matrix
(let ((a (make-array '(50 60) :initial-element nil)) (ok t)) (dotimes (r 20) (dotimes (i 50) (dotimes (j 60) (setf (aref a i j) (list r i j)))) (make-list 20000)) (dotimes (i 50 ok) (dotimes (j 60) (unless (equal (aref a i j) (list 19 i j)) (setq ok (list i j))))))
;; arithmetic with more than two arguments, nested from the left (D182): order, contagion, overflow, errors
(progn (defun oc-many (a b c) (list (+ a b c) (- a b c) (* a b c))) (defun oc-bits (a b c d) (list (logand a b c d) (logior a b c d) (logxor a b c d))) nil)
(list (oc-many 1 2 3) (oc-many 1 2 0.5) (oc-many 0.5 1/2 2) (oc-many 1d0 2.0 3) (oc-many 1/2 1/3 1/6) (oc-many #c(1 2) 3 #c(0 -2)) (oc-many -0.0 -0.0 -0.0) (oc-many (1- (expt 2 62)) 1 -1) (oc-many (- (expt 2 62)) -1 1) (oc-many (expt 2 100) 1 (- (expt 2 100))))
(list (oc-many 16777216.0 1.0 1.0) (+ 1 2 0.1 0.2) (+ 0.1 0.2 1 2) (- 1e8 1 1 1 1) (* 1/3 3 0.1) (/ 1 3 0.5) (+ 1 2 3 4 5 6 7 8 9 10) (- 10 1 2 3) (apply #'+ '(1 2 3)))
(list (oc-bits 255 -2 1020 7) (oc-bits (expt 2 70) -1 (1+ (expt 2 70)) 3) (oc-try #'oc-bits 1 2 3 'a) (oc-try #'oc-bits 1.0 2 3 4) (oc-try #'oc-many 'a 1 2) (oc-try #'oc-many 1 2 'a) (oc-try #'oc-many 1 nil 2))
(let ((a 1) (log '())) (list (+ a (setq a 10) a) (- (progn (push :a log) 9) (progn (push :b log) 2) (progn (push :c log) 1) (progn (push :d log) 1)) (reverse log) (+ (values 1 2) (values 3 4) (values 5 6))))
;; AREF and CHAR of strings, narrow and wide, with a fill pointer, displaced, and out of range; STRING
(progn (defun oc-at (s i) (aref s i)) (defun oc-char (s i) (char s i)) (defun oc-string (x) (string x)) nil)
(let ((wide (make-string 3 :initial-element #\c))) (setf (char wide 1) (code-char 955)) (list (oc-at "abc" 0) (oc-at "abc" 2) (oc-char "abc" 1) (char-code (oc-at wide 1)) (char-code (oc-char wide 1)) (oc-char wide 2) (char-code (oc-char (string (code-char 233)) 0)) (oc-at (vector 1 2) 1)))
(let ((base (coerce "abcdef" 'simple-base-string)) (f (make-array 5 :element-type 'character :fill-pointer 2 :initial-element #\z)) (d (make-array 3 :element-type 'character :displaced-to (copy-seq "hello") :displaced-index-offset 2))) (list (oc-at base 5) (oc-char base 0) (oc-at f 4) (oc-char f 1) (oc-at d 0) (oc-char d 2) (oc-string f) (oc-string d) (eq (oc-string base) base) (eq (oc-string f) f)))
(mapcar (lambda (s) (list (oc-try #'oc-at s 3) (oc-try #'oc-at s -1) (oc-try #'oc-at s 1.0) (oc-try #'oc-at s nil) (oc-try #'oc-at s (expt 2 70)))) (list (copy-seq "abc") (coerce "abc" 'simple-base-string) (vector 1 2 3)))
(list (oc-try #'oc-at "" 0) (oc-try #'oc-at 'abc 0) (oc-try #'oc-at nil 0) (oc-try #'oc-at 5 0) (oc-string 'foo) (oc-string nil) (oc-string t) (oc-string :key) (oc-string #\x) (oc-string "s") (oc-string '#:gone) (oc-try #'oc-string 5) (oc-try #'oc-string '(a)) (oc-try #'oc-string 1.5) (eq (oc-string 'foo) (symbol-name 'foo)))
(let ((s (make-string 300)) (n 0)) (dotimes (i 300) (setf (char s i) (code-char i))) (dotimes (i 300 n) (when (and (eql (char-code (oc-at s i)) i) (eql (oc-char s i) (oc-at s i))) (incf n))))
