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
