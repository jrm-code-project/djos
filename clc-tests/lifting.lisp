(in-package "DJOS-CL-USER")

;;; Lambda lifting and drifting (D178): local functions called with their free variables as further
;;; arguments, and closures made once.

;; parameters: a loop over free variables, a million deep; mutual recursion; what a callee needs
(progn (defun lift-sum (n step) (labels ((next (i acc) (if (>= i n) acc (next (+ i step) (+ acc i))))) (next 0 0))) (lift-sum 1000000 1))
(progn (defun lift-parity (n yes no) (labels ((ev (i) (if (= i 0) yes (od (- i 1)))) (od (i) (if (= i 0) no (ev (- i 1))))) (list (ev n) (od n)))) (lift-parity 100001 :even :odd))
(progn (defun lift-chain (a b c) (flet ((f (x) (list a x))) (flet ((g (x) (list b (f x)))) (labels ((h (n) (if (= n 0) (list c (g n)) (h (- n 1))))) (list (h 3) (g 9) (f 8) (f 7)))))) (lift-chain 1 2 3))
(let ((order '())) (flet ((note (x) (push x order) x)) (let ((k 10)) (labels ((f (a b) (if (> a 50) (list a b k) (f (+ a k) (- b k))))) (list (f (note 1) (note 2)) (f (note 3) (note 4)) (reverse order))))))
;; shadowing, nested functions and recursion inside a lifted function
(progn (defun lift-nest (x) (labels ((f (y) (let ((x (* 2 y))) (labels ((g (z) (if (> z 100) (list x y z) (g (+ z x 1))))) (if (> y 3) (g y) (list (g y) (f (+ y 1)) x)))))) (list x (f 1) (f 4) x))) (lift-nest 7))
(progn (defun lift-tree (tree k) (labels ((walk (x) (cond ((consp x) (cons (walk (car x)) (walk (cdr x)))) ((integerp x) (* x k)) (t x)))) (walk tree))) (lift-tree '(1 (2 a (3)) . 4) 5))
;; assigned variables stay shared
(progn (defun lift-count (n) (let ((c 0)) (labels ((f (i) (incf c i) (if (> i 0) (f (- i 1)) c))) (list (f n) c (f n) c)))) (lift-count 10))
(let ((total 0) (k 3)) (labels ((add (x) (setq total (+ total (scale x)))) (scale (x) (* x k))) (add 1) (add 2) (list total (scale 5))))
;; optional, rest and key parameters, and counts
(flet ((f (&optional (a 1) (b a b-p)) (list a b b-p)) (g (&rest l) l) (h (&key x (y 2)) (list x y))) (list (f) (f 5) (f 5 6) (g) (g 1 2 3) (g) (h) (h :y 9) (h :x 1)))
(let ((k 4)) (flet ((f (&optional (a k) (b a b-p)) (list a b b-p k)) (g (&rest l) (cons k l)) (h (&key x (y k)) (list x y))) (list (f) (f 5) (f 5 6) (g) (g 1 2 3) (h) (h :y 9) (h :x 1))))
(let ((k 4)) (declare (ignorable k)) (flet ((f (a) (list a k))) (declare (notinline f)) (list (handler-case (funcall #'f) (error () :too-few)) (handler-case (apply #'f '(1 2)) (error () :too-many)) (f 1))))
;; as values
(progn (defun lift-map (l) (labels ((f (x) (if (consp x) (mapcar #'f x) (list x)))) (f l))) (lift-map '(1 (2 3) ((4)))))
(progn (defun lift-map2 (l k) (labels ((f (x) (if (consp x) (mapcar #'f x) (list x k)))) (list (f l) (funcall #'f 1) (f 2)))) (lift-map2 '(1 (2 3) ((4))) :k))
(list (mapcar (lambda (x) (* x x)) '(1 2 3)) (sort (list 3 1 2) (lambda (a b) (< a b))) (reduce (lambda (a b) (+ a b)) '(1 2 3) :initial-value 10))
(progn (defun lift-adders (n) (let ((l '())) (dotimes (i n (reverse l)) (let ((j i)) (push (lambda (x) (+ x j)) l))))) (mapcar (lambda (f) (funcall f 10)) (lift-adders 4)))
(progn (defun lift-shared (n) (let ((c 0) (l '())) (dotimes (i n) (push (lambda () (incf c)) l)) (list (mapcar #'funcall l) c))) (lift-shared 4))
(progn (defun lift-loop-var (n) (let ((l '())) (do ((i 0 (+ i 1))) ((= i n)) (push (lambda () i) l)) (mapcar #'funcall l))) (lift-loop-var 3))
(progn (defun lift-in-loop (rows k) (let ((r '())) (dolist (row rows (reverse r)) (push (mapcar (lambda (x) (* x k)) row) r)))) (lift-in-loop '((1 2) (3) () (4 5 6)) 3))
(progn (defun lift-inner (n) (let ((r '())) (dotimes (i n (reverse r)) (dotimes (j 2) (push (mapcar (lambda (x) (list x i)) '(a)) r))))) (lift-inner 2))
;; exits, specials and cleanups
(progn (defun lift-exit (l k) (block out (flet ((f (x) (if (eql x k) (return-from out (list :found x)) x))) (dolist (x l :none) (f x) (f x))))) (list (lift-exit '(1 2 3) 2) (lift-exit '(1 2 3) 9)))
(progn (defun lift-go (n) (let ((i 0)) (tagbody again (flet ((f () (incf i) (if (< i n) (go again)))) (f) (f))) i)) (lift-go 5))
(progn (defun lift-return (n) (labels ((f (i) (dotimes (j 10 (f (+ i 1))) (when (= (+ i j) n) (return-from f (list i j)))))) (f 0))) (lift-return 13))
(defvar *lift-special* 1)
(progn (defun lift-special (k) (flet ((f () (list *lift-special* k))) (let ((*lift-special* 2)) (list (f) (let ((*lift-special* 3)) (f)) (f))))) (list (lift-special 7) *lift-special*))
(let ((log '()) (k 2)) (flet ((f (x) (unwind-protect (if (= x k) (throw 'lift x) x) (push x log)))) (list (catch 'lift (f 1) (f 2) (f 3)) log)))
(progn (defun lift-values (n k) (labels ((f (i) (if (= i n) (values i k :end) (f (+ i 1))))) (list (multiple-value-list (f 0)) (multiple-value-call #'list (f 1) (f 2)) (nth-value 1 (f 0))))) (lift-values 3 :k))
;; many free variables, floats and boxed values across collections
(let ((a 1) (b 2) (c 3) (d 4) (e 5) (f 6) (g 7) (h 8) (i 9)) (labels ((l8 (x) (if (= x 0) (list a b c d e f g h) (l8 (- x 1)))) (l9 (x) (if (= x 0) (list a b c d e f g h i) (l9 (- x 1))))) (list (l8 3) (l9 3) (l8 0) (l9 0))))
(progn (defun lift-garbage (n k) (labels ((f (i keep) (if (= i n) (list (length keep) (first keep) k) (f (+ i 1) (if (= 0 (mod i 1000)) (cons (list i (+ k (float i 1d0))) keep) (progn (make-string 20) keep)))))) (f 0 '()))) (lift-garbage 100000 0.5d0))
;; a local function in a method, a macro's gensym and a compiled lambda
(list (funcall (let ((k 3)) (lambda (x) (labels ((f (y) (if (> y 20) y (f (* y k))))) (f x)))) 1) (loop for x in '(1 2 3) collect (flet ((f (y) (* x y))) (+ (f 1) (f 2)))))
(let ((fs (loop for k from 1 to 3 collect (lambda (n) (labels ((f (i acc) (if (= i 0) acc (f (- i 1) (* acc k))))) (f n 1)))))) (mapcar (lambda (f) (funcall f 5)) fs))
;; a tail call of itself reuses the frame: arguments that change places, a parameter of the same name passed
;; elsewhere, variables captured anew at each step, and one step inside a cleanup, which is no tail call
(progn (defun lift-swap (n k) (labels ((f (i a b c) (if (= i 0) (list a b c k) (f (- i 1) b c (cons a k))))) (f n 1 2 3))) (list (lift-swap 1 :k) (lift-swap 5 :k)))
(progn (defun lift-exchange (x y) (labels ((f (i p q) (if (= i 0) (list p q x y) (f (- i 1) (list q x) y)))) (f 3 y x))) (lift-exchange 1 2))
(progn (defun lift-capture (n k) (labels ((f (i l) (if (= i n) (mapcar #'funcall l) (f (+ i 1) (cons (lambda () (list i k)) l))))) (f 0 '()))) (lift-capture 4 :k))
(progn (defun lift-capture-set (n k) (labels ((f (i l) (if (= i n) (list (mapcar #'funcall l) (mapcar #'funcall l)) (f (+ i 1) (cons (lambda () (setq i (+ i k))) l))))) (f 0 '()))) (lift-capture-set 3 10))
(progn (defun lift-cleanup (n k) (let ((log (list nil))) (labels ((f (i) (if (= i n) (list i k) (unwind-protect (f (+ i 1)) (push i (car log)))))) (list (f 0) log)))) (lift-cleanup 4 :k))
(progn (defun lift-nested-loops (n k) (labels ((outer (i acc) (if (= i n) acc (outer (+ i 1) (let ((r (list i))) (labels ((inner (j) (if (= j 3) r (progn (push (+ j k) (cdr r)) (inner (+ j 1)))))) (cons (inner 0) acc))))))) (outer 0 '()))) (lift-nested-loops 3 100))

;;; Lambda drifting (D179): closures made only on the paths that use them

(progn (defun drift-arm (n p) (let ((f (lambda (x) (list x n)))) (if p (mapcar f '(1 2)) n))) (list (drift-arm 7 t) (drift-arm 7 nil)))
;; the variable is assigned between the closure's place in the source and its use
(progn (defun drift-assigned (n p) (let* ((c n) (f (lambda (x) (setq c (+ c x))))) (setq c (* c 10)) (if p (progn (setq c (+ c 1)) (mapc f '(1 2)) c) c))) (list (drift-assigned 7 t) (drift-assigned 7 nil)))
(progn (defun drift-exit (n p) (let ((f (lambda (x) (list x n)))) (when p (return-from drift-exit :left)) (mapcar f (list n p)))) (list (drift-exit 7 t) (drift-exit 7 nil)))
(progn (defun drift-chain (n p) (let* ((f (lambda (x) (+ x n))) (g (lambda (y) (mapcar f y)))) (cond ((eq p :one) (funcall g '(1 2))) ((eq p :two) (list n)) (t (block b (if p (return-from b 5)) 6))))) (list (drift-chain 1 :one) (drift-chain 1 :two) (drift-chain 1 t) (drift-chain 1 nil)))
(progn (defun drift-labels (tree n p) (labels ((f (x) (if (consp x) (mapcar #'g x) (+ x n))) (g (x) (if (consp x) (mapcar #'f x) (- x n)))) (if p (list (mapcar #'f tree) (mapcar #'g tree)) :none))) (list (drift-labels '(1 (2 (3))) 10 t) (drift-labels '(1) 10 nil)))
(defvar *drift-special* 1)
(progn (defun drift-dynamic (n p) (let ((f (lambda () (list *drift-special* n)))) (let ((*drift-special* 2)) (if p (list (funcall f) (mapcar (lambda (x) (cons x (funcall f))) '(a))) 0)))) (list (drift-dynamic 7 t) (drift-dynamic 7 nil) *drift-special*))
(progn (defun drift-loop (l n) (let ((f (lambda (x) (* x n))) (r '())) (dolist (x l (reverse r)) (if (consp x) (push (mapcar f x) r) (push x r))))) (drift-loop '(1 (2 3) 4 (5)) 10))
(progn (defun drift-cleanup (n p) (let ((log '())) (let ((f (lambda (x) (push (+ x n) log)))) (catch 'out (unwind-protect (if p (throw 'out (mapc f '(1 2))) 3) (if p (mapc f '(5)) nil)))) log)) (list (drift-cleanup 10 t) (drift-cleanup 10 nil)))

;;; Lifted functions that share assigned variables through their value cells (D180)

;; the variable changes behind its binder's back: not its initial value, nor a fixnum once tested
(progn (defun share-constant (n) (let ((c 0) (v (vector 'a 'b 'c 'd))) (labels ((f (i) (setq c i) (if (< i n) (f (+ i 1)) i))) (let ((before c)) (f 1) (list before c (aref v c) (+ c 1)))))) (share-constant 3))
(progn (defun share-guard (n) (let ((c n)) (labels ((f (i) (if (= i 0) (setq c (list c i)) (f (- i 1))))) (if (typep c 'fixnum) (progn (f 2) (handler-case (+ c 1) (type-error () (list :not-a-number c)))) :other)))) (share-guard 5))
(progn (defun share-read (n) (let ((c 0)) (labels ((look (i) (if (= i 0) c (look (- i 1))))) (let ((a (look 2))) (setq c n) (let ((b (look 2))) (incf c) (list a b (look 0) c)))))) (share-read 9))
;; an accumulator, a loop a million deep, two functions with one variable, and one that calls the other
(progn (defun share-flatten (tree) (let ((r '())) (labels ((walk (x) (cond ((null x) nil) ((consp x) (walk (car x)) (walk (cdr x))) (t (push x r))))) (walk tree)) (reverse r))) (share-flatten '(1 (2 (3 4) 5) ((6)) 7)))
(progn (defun share-deep (n) (let ((c 0)) (labels ((f (i) (if (= i n) c (progn (incf c i) (f (+ i 1)))))) (list (f 0) c)))) (share-deep 1000000))
(progn (defun share-two (n) (let ((a 0) (b 100)) (labels ((up (i) (incf a) (if (> i 0) (down (- i 1)) (list a b))) (down (i) (decf b) (if (> i 0) (up (- i 1)) (list a b)))) (list (up n) a b (down n) a b)))) (share-two 5))
(progn (defun share-count-atoms (tree) (let ((atoms 0) (conses 0)) (labels ((walk (x) (if (consp x) (progn (incf conses) (walk (car x)) (walk (cdr x))) (incf atoms)))) (walk tree) (list atoms conses)))) (share-count-atoms '((a b) (c (d)) e)))
;; arguments that assign the variable they are passed beside
(progn (defun share-order (n) (let ((c 1)) (labels ((f (x y) (setq c (+ c x)) (if (> c 20) (list x y c) (f (setq c (* c 2)) c)))) (list (f n (incf c)) c)))) (share-order 3))
;; each binding has its own cell; closures made in the lifted function, and beside it, share it
(progn (defun share-fresh (n) (let ((l '())) (dotimes (i n (mapcar #'funcall (reverse l))) (let ((c i)) (labels ((f (k) (incf c 10) (if (> k 0) (f (- k 1)) c))) (f 1) (push (lambda () (incf c)) l)))))) (share-fresh 3))
(progn (defun share-captured (n) (let ((c 0) (fs '())) (labels ((f (i) (push (lambda (d) (incf c d)) fs) (if (> i 0) (f (- i 1)) c))) (f n) (setq c 100) (list (mapcar (lambda (g) (funcall g 1)) fs) c)))) (share-captured 3))
(progn (defun share-nested (n) (let ((c 0)) (labels ((outer (i) (let ((d 0)) (labels ((inner (j) (incf c) (incf d j) (if (> j 0) (inner (- j 1)) (list c d)))) (let ((r (inner i))) (if (> i 0) (cons (list r d) (outer (- i 1))) (list r c))))))) (list (outer n) c)))) (share-nested 3))
;; a function that keeps its closure, called by lifted ones; the variable of an MVBIND; a parameter
(progn (defun share-kept (tree k) (let ((n 0)) (labels ((g (x) (incf n) (if (consp x) (mapcar #'g x) (* x k))) (f (i acc) (if (= i 0) (list acc n) (f (- i 1) (g tree))))) (f 2 nil)))) (share-kept '(1 (2 3)) 10))
(progn (defun share-values (x) (multiple-value-bind (q r) (floor x 4) (labels ((f (i) (setq q (+ q r)) (if (> i 0) (f (- i 1)) (list q r)))) (list (f 3) q)))) (share-values 11))
(progn (defun share-parameter (x &optional (y x) &rest z) (labels ((f (i) (if (= i 0) (list x y z) (progn (setq x (cons i x)) (push i z) (setq y i) (f (- i 1)))))) (list (f 2) x y z))) (list (share-parameter 1) (share-parameter 1 2 3)))
;; declared types, exits and cleanups
(progn (defun share-typed (n) (let ((c 0) (d 1.5d0)) (declare (type fixnum c) (type double-float d)) (labels ((f (i) (setq c (+ c i)) (setq d (* d 2)) (if (> i 0) (f (- i 1)) (list c d)))) (list (f n) c d)))) (share-typed 4))
(progn (defun share-exit (l) (let ((n 0)) (labels ((f (x) (incf n) (if (consp x) (progn (f (car x)) (f (cdr x))) (when (eql x 3) (throw 'found n))))) (list (catch 'found (f l) :none) n)))) (list (share-exit '(1 (2 3) 4)) (share-exit '(1 2))))
(progn (defun share-cleanup (n) (let ((log '())) (labels ((f (i) (unwind-protect (if (= i 0) (throw 'share i) (f (- i 1))) (push i log)))) (list (catch 'share (f n)) log)))) (share-cleanup 3))
;; cells that move while a lifted function runs, and hold young objects when old
(progn (defun share-garbage (n) (let ((keep '()) (last nil)) (labels ((f (i) (setq last (list i (make-string 10))) (when (= 0 (mod i 5000)) (push (list i (float i 1d0)) keep)) (if (= i n) (first last) (f (+ i 1))))) (list (f 0) (length keep) (first keep) (first (reverse keep)) (first last))))) (share-garbage 200000))
;; more variables than are passed, some assigned
(let ((a 1) (b 2) (c 3) (d 4) (e 5) (f 6) (g 7) (h 8) (i 9)) (labels ((l8 (x) (incf a) (setq h (list x)) (if (= x 0) (list a b c d e f g h) (l8 (- x 1)))) (l9 (x) (incf i) (if (= x 0) (list a b c d e f g h i) (l9 (- x 1))))) (list (l8 3) (l9 3) (l8 0) a h i)))
