;;; -*- mode: lisp; -*-

(in-package "DJOS-CL-USER")

;;; Inlining (D75): LAMBDAs called in place and local functions called once, which CLC's optimizer
;;; replaces by their bodies.  Each form's values are compared with SBCL's.

;; required, optional (with defaults and supplied-p), rest, key and aux parameters
((lambda (a b) (list b a)) 1 2)
((lambda (a &optional (b (* a 10)) (c nil c-p)) (list a b c c-p)) 1)
((lambda (a &optional (b (* a 10)) (c nil c-p)) (list a b c c-p)) 1 2 3)
(funcall (lambda (&rest r) (reverse r)) 1 2 3)
(funcall (lambda (a &rest r) (list a r (length r))) :x)
((lambda (&key (x 1) (y x y-p) ((:zed z) 3)) (list x y y-p z)) :y 5 :zed 7)
((lambda (&key x &allow-other-keys) x) :x 1 :other 2)
((lambda (a &aux (b (* a 2))) (+ a b)) 21)
;; a rest list made in place is a fresh list each time
(let ((lists '())) (dotimes (i 3) (push ((lambda (&rest r) r) i i) lists)) (list lists (eq (first lists) (second lists))))
;; arguments are evaluated once, left to right
(let ((trace '())) ((lambda (a b c) (list a b c (reverse trace))) (progn (push 1 trace) 'a) (progn (push 2 trace) 'b) (progn (push 3 trace) 'c)))
(let ((n 0)) ((lambda (x) (list x x)) (incf n)))
;; wrong argument counts still signal
(handler-case ((lambda (x) x)) (program-error () :too-few))
(handler-case ((lambda (x) x) 1 2) (program-error () :too-many))
(handler-case ((lambda (&key x) x) :y 1) (program-error () :bad-key))
;; multiple values through the inlined body, and an assigned parameter
(multiple-value-list ((lambda (a) (values a (1+ a) (* a a))) 5))
((lambda (x) (setq x (* x 3)) (incf x) x) 4)
;; a special parameter is bound dynamically for the body only
(defvar *inl-special* :global)
(defun inl-read-special () *inl-special*)
(list ((lambda (*inl-special*) (inl-read-special)) :bound) (inl-read-special))
;; closures over parameters of an inlined lambda, one per iteration
(mapcar #'funcall (loop for i below 3 collect ((lambda (j) (lambda () (* j 10))) i)))
(let ((counter ((lambda (n) (lambda () (incf n))) 0))) (list (funcall counter) (funcall counter)))
;; non-local exits out of the inlined body, local after inlining
(block out ((lambda (x) (when (> x 1) (return-from out :early)) :late) 2))
(block out ((lambda (x) (when (> x 1) (return-from out :early)) :late) 1))
(let ((i 0)) (tagbody top ((lambda () (incf i) (when (< i 5) (go top))))) i)
(catch 'done ((lambda (x) (throw 'done (list :thrown x))) 7))
(let ((log '())) (block b (unwind-protect ((lambda () (return-from b :exited))) (push :cleanup log))) log)
;; a lambda in a loop by tail recursion stays a loop
(defun inl-loop (n acc) (if (= n 0) acc ((lambda (m) (inl-loop m (+ acc 1))) (- n 1))))
(inl-loop 1000000 0)
;; local functions called once, nested, and through FUNCALL of #'
(flet ((square (x) (* x x))) (square 12))
(flet ((outer (x) (flet ((inner (y) (list :inner y))) (inner (list :outer x))))) (outer 1))
(flet ((f (a &optional (b 2)) (list a b))) (funcall #'f 1))
(defun inl-fact (n) (flet ((inl-step (k acc) (if (= k 0) acc (inl-fact-acc (- k 1) (* acc k))))) (inl-step n 1)))
(defun inl-fact-acc (k acc) (if (= k 0) acc (inl-fact-acc (- k 1) (* acc k))))
(inl-fact 20)
;; a local function used twice, or passed as a value, is not inlined, and still works
(flet ((twice (x) (* 2 x))) (list (twice 1) (twice 2)))
(flet ((pick (x) (car x))) (mapcar #'pick '((1) (2) (3))))
;; RETURN-FROM the local function's own block
(flet ((find-even (list) (dolist (x list :none) (when (evenp x) (return-from find-even x))))) (find-even '(1 3 4 5)))
;; constant arguments fold the parameters' tests
((lambda (flag) (if flag :yes :no)) nil)
((lambda (flag) (if (not flag) :no :yes)) t)
;; LABELS functions called once are inlined; recursive ones, and ones called twice, are kept
(labels ((inl-helper (x) (list :helper x))) (inl-helper 5))
(labels ((inl-a (x) (inl-b (* x 2))) (inl-b (y) (list :b y))) (inl-a 4))
(labels ((inl-unused () (error "never called"))) :fine)
(labels ((inl-count (n acc) (if (zerop n) acc (inl-count (1- n) (1+ acc))))) (inl-count 1000000 0))
(labels ((inl-ev (n) (if (zerop n) t (inl-od (1- n)))) (inl-od (n) (if (zerop n) nil (inl-ev (1- n)))))
  (list (inl-ev 10) (inl-od 7)))
(labels ((inl-twice (x) (* x 2))) (+ (inl-twice 1) (inl-twice 2)))
(labels ((inl-key (x &key (scale 10)) (* x scale))) (funcall #'inl-key 3 :scale 5))
;; a closure over the inlined function's parameter, made in a loop
(mapcar #'funcall (let ((fns '())) (dotimes (i 3) (labels ((inl-make (j) (lambda () (list j i)))) (push (inl-make (* i 10)) fns))) fns))
;; RETURN-FROM its own block, and GO out of an inlined LABELS function
(labels ((inl-first-odd (list) (dolist (x list nil) (when (oddp x) (return-from inl-first-odd x))))) (inl-first-odd '(2 4 7 8)))
(let ((n 0)) (tagbody again (labels ((inl-bump () (when (< (incf n) 4) (go again)))) (inl-bump))) n)

;;; Open-coded ATOM, ENDP and LIST (D170), and the global functions behind them
(mapcar (lambda (x) (list (atom x) (if (atom x) :atom :cons) (if (not (atom x)) :cons :atom))) (list nil t 1 'a "s" #\c 1.5 '(1) '(1 . 2)))
(mapcar #'atom '(nil 1 (2)))
(list (endp nil) (endp '(1)) (if (endp '()) :end :more) (mapcar #'endp '(nil (1))))
(handler-case (endp 5) (type-error (c) (list (type-error-datum c) (type-error-expected-type c))))
(handler-case (endp 'a) (type-error (c) (type-error-datum c)))
(handler-case (endp "x") (type-error (c) (type-error-datum c)))
(handler-case (funcall #'endp 7) (type-error (c) (list (type-error-datum c) (type-error-expected-type c))))
(list (list) (list 1) (list 1 2 3 4 5 6 7 8 9 10 11 12) (list (values 1 2) (values)) (apply #'list 1 2 '(3 4)) (funcall #'list :a :b))
(length (macrolet ((many (n) (cons 'list (let ((l nil)) (dotimes (i n l) (push i l)))))) (append (many 63) (many 64) (many 65))))
(let ((trace '())) (list (progn (push 1 trace) :a) (list (progn (push 2 trace) :b) (progn (push 3 trace) :c)) (progn (push 4 trace) :d) (reverse trace)))
(let ((a (list 1 2)) (b (list 1 2))) (setf (car a) 9 (cddr b) (list 3)) (list a b (eq a b)))
(block out (list 1 2 (return-from out (list :left)) 4))
(let ((n 0)) (list (catch 'k (list 1 (throw 'k :thrown))) (dolist (x '(1 2 3) (list n)) (incf n (length (list x x x))))))
(multiple-value-list (list 1 2))
(locally (declare (notinline atom endp list)) (list (atom 1) (endp nil) (list 2 3)))
;; more lists than a chunk or a nursery half holds, of lengths that do not divide a chunk, all live data intact
(let ((keep '()) (ok t))
  (dotimes (i 300000) (let ((l (list i (list i i i) (list i i i i i)))) (when (zerop (mod i 1000)) (push l keep))))
  (dolist (l keep (list ok (length keep)))
    (let ((i (first l))) (unless (equal l (list i (list i i i) (list i i i i i))) (setq ok nil)))))
;; EQUAL's shortcuts
(let ((things (list nil t 'a :a 1 1.5 1.5d0 (expt 2 80) (expt 2 80) 3/4 3/4 #c(1 2) #c(1 2) #\a #\A "ab" "ab" "aB" ""
                    (copy-seq "a") (make-array 2 :element-type 'character :adjustable t :fill-pointer 2 :initial-contents "ab")
                    #*101 #*101 #*100 (vector 1 2) (vector 1 2) (list 1 "ab") (list 1 "ab") (cons 1 "ab") 0.0 -0.0
                    (make-pathname :name "x") (make-pathname :name "x") #'car)))
  (mapcar (lambda (x) (mapcar (lambda (y) (if (equal x y) 1 0)) things)) things))

;;; ASSOC and MEMBER with a constant :TEST (D171)
(let ((l '(a b c b))) (list (member 'b l :test #'eq) (member 'b l :test 'eq) (member 'z l :test #'eq) (member 'a nil :test #'eq)
                            (eq (member 'c l :test #'eq) (cddr l)) (if (member 'c l :test #'eq) :in :out)))
(let ((al '((a . 1) nil (b . 2) (nil . 3) (b . 4)))) (list (assoc 'b al :test #'eq) (assoc nil al :test #'eq) (assoc 'z al :test 'eq)
                                                         (eq (assoc 'b al :test #'eq) (third al)) (assoc 'a '() :test #'eq)))
(list (member "b" '("a" "b" "c") :test #'string=) (assoc "B" '(("a" . 1) ("b" . 2)) :test 'string-equal)
      (member '(1) '((0) (1) (2)) :test #'equal) (assoc 2.0 '((1 . a) (2 . b)) :test #'=) (member 1.5d0 '(1 1.5d0 2) :test #'eql))
;; the item is the test's first argument, the element or key its second
(list (member 3 '(1 2 3 4 5) :test #'<) (assoc 3 '((1 . a) (4 . b)) :test '<))
(let ((trace '())) (flet ((note (x v) (push x trace) v)) (list (member (note :item 2) (note :list '(1 2 3)) :test #'eql) (reverse trace))))
(let ((n 0)) (list (assoc (incf n) '((1 . a) (2 . b)) :test #'eql) n))
;; errors: a dotted end, not a list, an alist element that is no list
(handler-case (member 'z '(a b . c) :test #'eq) (type-error (c) (type-error-datum c)))
(member 'b '(a b . c) :test #'eq)
(handler-case (assoc 'z 5 :test #'eq) (type-error (c) (type-error-datum c)))
(handler-case (assoc 'z '((a . 1) 7) :test #'eq) (type-error (c) (type-error-datum c)))
;; a lexical test function, a quoted name beside one, and variables and exits around the loop
(flet ((near (a b) (<= (abs (- a b)) 1))) (list (member 5 '(1 9 4 8) :test #'near) (assoc 5 '((9 . x) (6 . y)) :test #'near)))
(progn (defun inl-same (a b) (eql a b)) (flet ((inl-same (a b) (declare (ignore a b)) t)) (list (member 2 '(1 2 3) :test 'inl-same) (member 2 '(1 2 3) :test #'inl-same))))
(let ((x 'c) (l '((a b) (c d)))) (dolist (item l :none) (when (member x item :test #'eq) (return (list x item)))))
(mapcar (lambda (k) (cdr (assoc k '((x . 1) (y . 2)) :test #'eq))) '(y x z))
(member (car (member 'b '(a b c) :test #'eq)) (cdr (assoc 'k '((k a b c)) :test #'eq)) :test #'eq)
(multiple-value-list (assoc 'a '((a . 1)) :test #'eq))
(locally (declare (notinline member assoc)) (list (member 2 '(1 2 3) :test #'eql) (assoc 2 '((2 . 3)) :test #'eql)))
;; long lists, across collections
(let ((l '()) (hits 0)) (dotimes (i 20000) (push (cons i (list i)) l)) (dolist (k '(0 1 19999 20000) hits) (when (equal (assoc k l :test #'eql) (list k k)) (incf hits)) (unless (member k l :test #'eq) (incf hits 10))))

;;; NUMBERP and GET (D172)
(mapcar (lambda (x) (list (numberp x) (if (numberp x) :n :other) (if (not (numberp x)) :other :n)))
        (list 0 -1 most-positive-fixnum most-negative-fixnum (expt 2 80) (- (expt 2 80)) 3/4 1.5 -0.0 1.5d0 #c(1 2) #c(1.0 2.0) #c(1d0 2d0)))
(mapcar (lambda (x) (numberp x))
        (list nil t 'a :a #\a #\1 "1" "" #*1 (vector 1) (list 1) #'car (make-hash-table) (find-package "CL") (make-pathname :name "x")
              (make-array 2 :element-type 'double-float :initial-element 1d0) (make-array '(1 1)) (find-class 't) *standard-output*))
(list (mapcar #'numberp '(1 a 2.0)) (funcall 'numberp 1/2) (count-if #'numberp '(1 x 2 y)) (locally (declare (notinline numberp)) (numberp 1)))
(progn (setf (get 'inl-sym 'a) 1 (get 'inl-sym 'b) nil (get 'inl-sym 'c) '(3)) (symbol-name 'inl-sym))
(list (get 'inl-sym 'a) (get 'inl-sym 'b :none) (get 'inl-sym 'c) (get 'inl-sym 'd) (get 'inl-sym 'd :none) (get 'inl-none 'a) (get 'inl-none 'a 7))
(eq (get 'inl-sym 'c) (getf (symbol-plist 'inl-sym) 'c))
(progn (setf (get nil 'inl-p) :of-nil (get t 'inl-p) :of-t) (list (get nil 'inl-p) (get t 'inl-p) (get nil 'inl-q 5) (get t 'inl-q)))
(list (not (remprop nil 'inl-p)) (not (remprop t 'inl-p)) (get nil 'inl-p) (get t 'inl-p))
(progn (setf (get :inl-key 'p) "k") (incf (get 'inl-sym 'n 10)) (push 1 (get 'inl-sym 'l)) (push 2 (get 'inl-sym 'l)) (list (get :inl-key 'p) (get 'inl-sym 'n) (get 'inl-sym 'l)))
;; arguments once and in order, the default even when it is not needed
(let ((trace '())) (flet ((note (x) (push x trace) x)) (list (get (note 'inl-sym) (note 'a) (note :default)) (reverse trace))))
(mapcar (lambda (x) (handler-case (get x 'a) (type-error () :type-error))) (list 5 "s" '(a) #\a 1.5))
(list (funcall #'get 'inl-sym 'a) (apply 'get 'inl-sym '(zz 9)) (locally (declare (notinline get)) (get 'inl-sym 'a)))
(multiple-value-list (get 'inl-sym 'a))
(let ((s (gensym))) (dotimes (i 300) (setf (get s i) (* i i))) (list (get s 0) (get s 150) (get s 299) (get s 300)))

;;; ASSOC and MEMBER without :TEST, by EQL (D173)
(let* ((big (expt 2 80)) (items (list 'b nil t :k #\b 2 -1 most-negative-fixnum big (- big) 1/2 1.5 2.0 1.5d0 #c(1 2) (copy-seq "s")))
       (l (list 'a 'b nil :k #\b 2 -1 most-negative-fixnum (expt 2 80) (/ 2 4) 1.5 1.5d0 #c(1 2) (copy-seq "s") 'b)))
  (list (mapcar (lambda (x) (length (member x l))) items) (mapcar (lambda (x) (length (member x l :test #'eql))) items)
        (mapcar (lambda (x) (cdr (assoc x (mapcar (lambda (k) (cons k (list k))) l)))) items)))
;; (equal literals of one unit may be one object, so the strings are copies)
(let ((s (copy-seq "s")) (other (copy-seq "s"))) (list (member s (list other s)) (assoc s (list (cons other 1) (cons s 2))) (member '(1) '((1)))))
(list (member 'c '(a b c d)) (member :x '(:y)) (member #\b '(#\a #\b)) (member 2 '(1 2 3)) (member 2 '(2.0)) (member nil '(a nil b)) (member t '(t)))
(list (assoc 'b '((a . 1) nil (b . 2))) (assoc nil '(nil (nil . 3))) (assoc 4611686018427387903 '((4611686018427387903 . :top))) (assoc 4611686018427387904 '((4611686018427387904 . :big))))
(list (member -0.0 '(0.0 -0.0)) (member 0.0d0 '(-0.0d0 0.0 0.0d0)) (member 1 '(1.0 1)) (assoc 1/3 '((0.3 . a) (1/3 . b))))
(list (handler-case (member 'z '(a . b)) (type-error (c) (type-error-datum c))) (handler-case (assoc 'z '(5)) (type-error (c) (type-error-datum c))) (handler-case (member 1 2) (type-error (c) (type-error-datum c))))
(let ((trace '())) (flet ((note (x) (push x trace) x)) (list (member (note 2) (note '(1 2 3))) (assoc (note 'k) (note '((k . v)))) (reverse trace))))
(list (locally (declare (notinline member assoc)) (list (member 2 '(1 2)) (assoc 2 '((2 . 1))))) (locally (declare (notinline eql)) (member 2 '(1 2))) (apply #'member 2 '((1 2 3))) (funcall 'assoc 'a '((a))))
(let ((x 'b)) (list (when (member x '(a b)) :yes) (if (not (member x '(c))) :no) (let ((l (member x '(a b c)))) (setq x 'q) (list x l))))
(let ((l (loop for i from 0 below 5000 collect (cons (* i (expt 2 70)) i)))) (list (cdr (assoc (* 4999 (expt 2 70)) l)) (assoc (1+ (expt 2 70)) l) (length (member (car l) l))))

;;; float arithmetic without the generic functions, 1+ and its like, AREF with two subscripts (D176)
(progn (defun inl-ops (a b) (list (+ a b) (- a b) (* a b) (< a b) (> a b) (<= a b) (>= a b) (= a b) (if (< a b) :less :not-less))) 'inl-ops)
;; Exact values, since denormals have several correct printed forms, but as residues and lengths: hundreds of
;; digits each made the listener test M8-EXIT read so slowly that it lost the guest's last lines.
(progn (defun inl-exact (results)
         (flet ((digest (n) (list (mod n 1000000007) (integer-length n))))
           (mapcar (lambda (x)
                     (if (floatp x)
                         (let ((r (rational x))) (list (digest (numerator r)) (digest (denominator r)) (float-sign x)))
                         x))
                   results)))
       'inl-exact)
(let ((l (list 0.0 -0.0 1.0 -1.5 0.1 3.1415927 1e-3 1.7e10 -2.5e-20 1.1754944e-38 1e-45 16777216.0)))
  (mapcar (lambda (a) (mapcar (lambda (b) (inl-exact (inl-ops a b))) l)) l))
(let ((l (list 0d0 -0d0 1d0 -1.5d0 0.1d0 3.141592653589793d0 1d-3 1.7d100 -2.5d-120 2.2250738585072014d-308 4.9406564584124654d-324 9007199254740992d0)))
  (mapcar (lambda (a) (mapcar (lambda (b) (inl-exact (inl-ops a b))) l)) l))
;; a float and an integer, around the largest ones each format holds exactly
(let ((l (list 0 1 -3 16777215 16777216 16777217 -16777216 -16777217 33554432 33554433 9007199254740991 9007199254740992 9007199254740993 -9007199254740993 most-positive-fixnum most-negative-fixnum))
      (floats (list 0.0 -0.0 1.5 -2.5e-20 16777216.0 33554432.0 1e18 0d0 -0d0 2.5d0 16777216d0 9007199254740992d0 9.223372036854775807d18)))
  (mapcar (lambda (i) (mapcar (lambda (f) (list (inl-exact (inl-ops i f)) (inl-exact (inl-ops f i)))) floats)) l))
(let ((f #'+)) (list (funcall f -0.0 -0.0) (funcall f -0.0) (funcall f -0d0 -0d0 -0d0) (funcall f) (apply f '(1 2 3)) (reduce f '(-0.0 -0.0)) (+ -0.0) (+ -0.0 -0.0 -0.0)
                      (handler-case (funcall f 'x) (type-error (c) (type-error-datum c))) (handler-case (funcall f 1 'y) (type-error (c) (type-error-datum c)))))
;; other mixtures go to the generic functions
(let ((l (list 2 -3 1/3 (expt 2 70) 1.5 -0.25 1.5d0 -0.25d0))) (mapcar (lambda (a) (mapcar (lambda (b) (inl-ops a b)) l)) l))
(let ((l (list 2 1.5 2.5d0 #c(1 2) #c(1.5 2.5)))) (mapcar (lambda (a) (mapcar (lambda (b) (list (+ a b) (- a b) (* a b) (= a b))) l)) l))
;; a result too large is an error, from the generic function
(flet ((try (f a b) (handler-case (funcall f a b) (floating-point-overflow () :overflow) (type-error (c) (list :type (type-error-datum c))))))
  (let ((add (lambda (a b) (+ a b))) (subtract (lambda (a b) (- a b))) (multiply (lambda (a b) (* a b))) (less (lambda (a b) (< a b))))
    (list (try add most-positive-single-float most-positive-single-float) (try subtract most-negative-single-float most-positive-single-float)
          (try multiply 1e30 1e30) (try multiply -1e30 1e30) (try add most-positive-double-float most-positive-double-float) (try multiply 1d200 -1d200)
          (try add most-positive-single-float 1.0) (try multiply 1d-200 1d-200) (try multiply 1e-30 1e-30)
          (try add 1.5 'x) (try add 'x 1.5) (try multiply "s" 1d0) (try less 1.5 'x) (try less nil 1.5d0) (try add '(1) '(2)))))
;; boxed doubles across collections, accumulated exactly
(let ((sum 0d0) (keep '())) (dotimes (i 200000) (setq sum (+ sum (* 0.5d0 (- (float i 1d0) 1d0)))) (when (= (mod i 50000) 0) (push sum keep))) (list sum keep))
(let ((x 1.0) (y 0.0)) (dotimes (i 1000) (let ((nx (- (* x 0.999) (* y 0.01))) (ny (+ (* y 0.999) (* x 0.01)))) (setq x nx y ny))) (list x y))
(let ((trace '())) (flet ((note (x) (push x trace) x)) (list (+ (note 1.5) (note 2.5)) (< (note 1d0) (note 2d0)) (reverse trace))))
(list (sort (list 3.5 -1.25 0.0 2.5 -7.0) #'<) (max 1.5 2.5 -3.5) (min 1d0 -2d0) (reduce #'+ '(1.5 2.5 3.5)) (funcall #'* 1.5 2.0) (apply '- '(1.5d0 2d0)))
(locally (declare (notinline + < 1+)) (list (+ 1.5 2.5) (< 1.5 2.5) (1+ 1.5)))
(progn (defun inl-steps (x) (list (1+ x) (1- x) (zerop x) (if (zerop x) :zero :other))) (mapcar #'inl-steps (list 0 5 -1 most-positive-fixnum most-negative-fixnum (expt 2 80) 1/2 0.0 -0.0 1.5 0d0 -2.5d0 #c(1 2))))
(mapcar (lambda (x) (list (plusp x) (minusp x))) (list 0 5 -1 (expt 2 80) (- (expt 2 80)) -1/2 0.0 -0.0 1.5 -1.5 2.5d0 -2.5d0))
(mapcar (lambda (f) (handler-case (funcall f 'x) (type-error (c) (type-error-datum c)))) (list (lambda (x) (1+ x)) (lambda (x) (1- x)) (lambda (x) (zerop x)) (lambda (x) (plusp x)) (lambda (x) (minusp x))))
(list (mapcar #'1+ '(1 2)) (funcall '1- 5) (count-if #'zerop '(0 1 0.0)) (locally (declare (notinline 1- zerop)) (list (1- 3) (zerop 0))) (flet ((1+x (n) (* n 2))) (1+x 4)))
;; every kind of two-dimensional array
(let ((results '()))
  (dolist (type '(t fixnum single-float double-float character bit (unsigned-byte 8)) (nreverse results))
    (let* ((values (case type (character '(#\a #\b #\c)) (bit '(0 1 1)) (single-float '(1.5 -2.5 0.25)) (double-float '(1.5d0 -2.5d0 0.25d0)) (t '(7 200 3))))
           (a (make-array '(3 4) :element-type type :initial-element (first values))))
      (dotimes (i 3) (dotimes (j 4) (setf (aref a i j) (nth (mod (+ i j) 3) values))))
      (push (let ((l '())) (dotimes (i 3 (nreverse l)) (dotimes (j 4) (push (aref a i j) l)))) results)
      (push (equal (aref a 2 3) (row-major-aref a 11)) results))))
(let* ((a (make-array '(2 6) :initial-contents '((0 1 2 3 4 5) (6 7 8 9 10 11)))) (b (make-array '(3 3) :displaced-to a :displaced-index-offset 2)))
  (setf (aref b 1 1) :new) (incf (aref a 0 0) 10) (push 1 (aref b 2 2)) (list a b (aref b 0 0) (aref b 2 2)))
(let ((a (make-array '(2 2) :adjustable t :initial-element 0))) (setf (aref a 1 1) 5) (setq a (adjust-array a '(3 3) :initial-element 9)) (list (aref a 1 1) (aref a 2 2) (setf (aref a 0 2) 4) a))
(let ((a (make-array '(2 3) :initial-element 0)) (v (vector 1 2 3)) (c (make-array '(2 2 2) :initial-element 5)))
  (flet ((bad (f) (handler-case (progn (funcall f) :no-error) (error () :error))))
    (list (bad (lambda () (aref a 2 0))) (bad (lambda () (aref a 0 3))) (bad (lambda () (aref a -1 0))) (bad (lambda () (aref a 0 'x))) (bad (lambda () (aref v 0 0)))
          (bad (lambda () (aref c 0 0))) (bad (lambda () (aref 'x 0 0))) (bad (lambda () (setf (aref a 0 3) 1))) (bad (lambda () (setf (aref v 0 0) 1))) (aref c 1 1 1) a)))
(let ((a (make-array '(2 2) :element-type '(unsigned-byte 8) :initial-element 1))) (list (handler-case (setf (aref a 0 0) 256) (type-error () :type-error)) (aref a 0 0)))
(let ((trace '()) (a (make-array '(2 2) :initial-element 0))) (flet ((note (x) (push x trace) x)) (setf (aref (progn (note :a) a) (note 0) (note 1)) (note 9)) (list (aref a 0 1) (reverse trace))))
(let ((a (make-array '(2 2) :initial-element 3))) (list (apply #'aref a '(1 1)) (funcall #'aref a 0 0) (funcall #'(setf aref) 8 a 1 0) (locally (declare (notinline aref)) (aref a 1 0)) (multiple-value-list (aref a 0 1))))
;; young objects stored into an old matrix survive collections
(let ((a (make-array '(50 50) :initial-element nil))) (dotimes (r 40) (dotimes (i 50) (dotimes (j 50) (setf (aref a i j) (list i j r))))) (let ((ok t)) (dotimes (i 50 ok) (dotimes (j 50) (unless (equal (aref a i j) (list i j 39)) (setq ok nil))))))
