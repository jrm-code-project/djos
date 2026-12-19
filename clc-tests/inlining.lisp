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
