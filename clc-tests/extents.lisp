(in-package "DJOS-CL-USER")

;;; Extents (D235): closures and value cells made in frames, and those that must not be.

(defvar *extent-keep* nil)
(defun extent-keep (f) (setq *extent-keep* f))
(defun extent-churn (n) (let ((l '())) (dotimes (i n (length l)) (push (make-array 20 :initial-element i) l) (when (> (length l) 5) (setq l '())))))
(defun extent-bury (n) (if (= n 0) 0 (+ 1 (extent-bury (- n 1)))))

;; cells and closures in the frame, across collections
(progn (defun extent-sum (l) (let ((c 0)) (mapc (lambda (x) (extent-churn 50) (setq c (+ c x))) l) c)) (extent-sum '(1 2 3)))
(progn (defun extent-cells (l k) (let ((a '()) (b (list k)) (n 0)) (dolist (x l) (mapc (lambda (y) (push (list x y k) a) (incf n) (extent-churn 2000) (setq b (cons n b))) l)) (list a b n))) (extent-cells '(1 2 3) "k"))
(progn (defun extent-double (l) (let ((s 0d0)) (mapc (lambda (x) (setq s (+ s x))) l) s)) (extent-double '(1d0 2.5d0)))
(progn (defun extent-nested (l k) (let ((n 0)) (list (mapcar (lambda (x) (reduce (lambda (a b) (incf n) (+ a b k)) x :key (lambda (v) (incf n 10) (* v k)))) l) n))) (extent-nested '((1 2 3) (4 5)) 2))
(progn (defun extent-keys (x l k) (list (member x l :key (lambda (y) (+ y k))) (find x l :test (lambda (a b) (= a (- b k)))) (sort (copy-list l) (lambda (a b) (< (mod a k) (mod b k)))) (count-if (lambda (y) (> y k)) l :key (lambda (y) (* y k))))) (extent-keys 7 '(9 4 7 5) 3))
;; tail position: the frame is gone when they run
(progn (defun extent-tail (l n) (mapcar (lambda (x) (extent-bury 50) (+ x n)) l)) (extent-tail '(1 2) 5))
(progn (defun extent-tail-cell (l n) (let ((c n)) (mapcar (lambda (x) (extent-churn 100) (setq c (+ c x))) l))) (extent-tail-cell '(1 2 3) 5))
(progn (defun extent-tail-apply (l n) (let ((c n)) (apply (lambda (x &rest y) (extent-bury 50) (incf c x) (list x y c n)) l))) (extent-tail-apply '(1 2 3) 5))
(progn (defun extent-tail-callee (n p) (block b (labels ((f (x) (extent-bury 30) (cond ((> x n) (return-from b (list :out x n))) ((eq p x) (list x n)) (t (f (+ x 1)))))) (let ((r (f 0))) (list r (f 1)))))) (list (extent-tail-callee 5 nil) (extent-tail-callee 5 2)))
(progn (defun extent-tail-more (k) (labels ((f (g x) (if (= x 0) (funcall g 1) (f g (- x 1))))) (let ((c k)) (f (lambda (y) (extent-bury 40) (incf c y) (list c k)) 5)))) (extent-tail-more 7))
;; kept by a function called elsewhere than in tail position
(progn (defun extent-kept (n) (let ((c n)) (extent-keep (lambda (x) (incf c x))) (incf c) c)) (list (extent-kept 5) (extent-bury 100) (funcall *extent-keep* 1) (funcall *extent-keep* 1)))
(progn (defun extent-kept-local (n) (flet ((k (f x) (setq *extent-keep* f) (funcall f x))) (list (k (lambda (y) (+ y n)) 1) (k (lambda (y) (* y n)) 2)))) (list (extent-kept-local 5) (extent-bury 100) (funcall *extent-keep* 3)))
(progn (defun extent-kept-in-closure (n) (let* ((c 0) (f (lambda (x) (incf c x) (* n c)))) (mapc f '(1 2)) (extent-keep (lambda () (funcall f 1))) (list c))) (list (extent-kept-in-closure 5) (extent-bury 100) (funcall *extent-keep*) (funcall *extent-keep*)))
(progn (defun extent-kept-list (n) (let ((f (lambda (x) (+ x n)))) (mapcar f '(1)) (list 1 f))) (let ((r (extent-kept-list 5))) (extent-bury 100) (funcall (second r) 3)))
(progn (defun extent-kept-assigned (n) (let ((g nil)) (dotimes (i 3) (let ((j i)) (let ((f (lambda (x) (list x j n)))) (when (= i 1) (setq g f)) (mapcar f '(1))))) (list (funcall g 0)))) (extent-kept-assigned 9))
(progn (defun extent-returned (n) (let ((f (block b (dotimes (i 5) (let ((j i)) (when (= i 3) (return-from b (lambda (x) (list x j n))))))))) (list (extent-bury 20) (mapcar f '(1 2)) (extent-churn 10)))) (extent-returned 8))
;; a cell made in the frame and one made in the heap, given to the same function
(progn (defun extent-mixed (n) (let ((a 0) (b 0)) (extent-keep (lambda () b)) (labels ((f (i) (if (= i 0) (list a b) (progn (incf a i) (setq b (list i b)) (extent-churn 20) (f (- i 1)))))) (list (f n) (f 1) a b (funcall *extent-keep*))))) (extent-mixed 3))
(progn (defun extent-given (n) (let ((c (list n))) (labels ((f (i) (push i c) (mapc (lambda (x) (extent-churn 200) (push (* x i) c)) '(1 2)) (if (> i 0) (f (- i 1)) c))) (list (length (f n)) (f 1))))) (extent-given 2))
;; loops: closures that are the same in every turn, and those that are not
(progn (defun extent-loop (n l) (labels ((next (i acc) (if (= i n) (reverse acc) (next (+ i 1) (cons (mapcar (lambda (x) (+ x n)) l) acc))))) (next 0 '()))) (extent-loop 3 '(1 2)))
(progn (defun extent-loop-varies (n l) (labels ((next (i acc) (if (= i n) (reverse acc) (next (+ i 1) (cons (mapcar (lambda (x) (+ x i)) l) acc))))) (next 0 '()))) (extent-loop-varies 3 '(1 2)))
(progn (defun extent-loop-passed (n k) (labels ((next (i f) (if (= i n) (mapcar f '(1 2)) (progn (extent-bury 9) (next (+ i 1) (lambda (x) (list x k))))))) (next 0 #'list))) (list (extent-loop-passed 3 :k) (extent-loop-passed 0 :k)))
(progn (defun extent-loop-previous (n) (labels ((next (i f) (if (= i n) (list (mapcar f '(1 2)) i) (next (+ i 1) (lambda (x) (list x i (length (mapcar f '(0))))))))) (list (next 0 #'list)))) (extent-loop-previous 4))
(progn (defun extent-loop-kept (n k) (labels ((next (i acc) (if (= i n) acc (next (+ i 1) (cons (lambda (x) (+ x k)) acc))))) (next 0 '()))) (let ((l (extent-loop-kept 3 5))) (extent-bury 50) (mapcar (lambda (f) (funcall f 1)) l)))
(progn (defun extent-loop-cell (n) (let ((c 0)) (labels ((next (i) (if (= i n) c (progn (mapc (lambda (x) (incf c x)) '(1 2)) (next (+ i 1)))))) (list (next 0) c)))) (extent-loop-cell 1000))
(progn (defun extent-loop-tree (tree k) (let ((n 0)) (labels ((walk (x) (when (some (lambda (y) (eql y k)) x) (incf n)) (when (consp (car x)) (walk (car x))) (if (cdr x) (walk (cdr x)) n))) (list (walk tree) n)))) (extent-loop-tree '((1 2 (3)) 3 (3 (3 4)) 3) 3))
(progn (defun extent-loop-deep (n k) (labels ((next (i c) (declare (fixnum i)) (if (= i n) c (next (+ i 1) (if (every (lambda (x) (< x k)) '(1 2)) (+ c 1) c))))) (next 0 0))) (extent-loop-deep 300000 3))
(progn (defun extent-loop-float (n k) (labels ((next (i s) (declare (double-float s)) (if (= i n) s (progn (mapc (lambda (x) (list x k)) '(1)) (next (+ i 1) (+ s 0.5d0)))))) (+ 1d0 (next 0 0d0)))) (extent-loop-float 100 3))
(progn (defun extent-tagbody (n) (let ((r '()) (prev nil)) (do ((i 0 (+ i 1))) ((= i n) (list r (length prev))) (let ((j (* i 10))) (setq prev (mapcar (lambda (x) (incf j x) (push j r) j) '(1 2))))))) (extent-tagbody 3))
;; exits and cleanups
(progn (defun extent-exit (l k) (let ((n 0)) (list (block b (mapc (lambda (x) (incf n) (when (eql x k) (return-from b (list :found x n)))) l) :none) n))) (list (extent-exit '(1 2 3) 2) (extent-exit '(1 2 3) 9)))
(progn (defun extent-cleanup (l) (let ((n 0)) (list (catch 'extent (unwind-protect (mapc (lambda (x) (incf n x) (when (= x 2) (throw 'extent n))) l) (mapc (lambda (x) (incf n x)) l))) n))) (extent-cleanup '(1 2 3)))
(progn (defun extent-arity (l n) (handler-case (list (mapcar (lambda (x y) (list x y n)) l)) (program-error (c) c))) (let ((c (extent-arity '(1) 2))) (extent-bury 50) (extent-churn 5000) (typep c 'program-error)))
;; functions called in place
(progn (defun extent-apply (a l) (list (apply (lambda (x y) (list x y a)) l) (apply (lambda (x y z) (setq a (list x y z)) a) 0 l) (apply (lambda () a) '()) (apply (lambda (x) x) 1 nil))) (extent-apply :a '(1 2)))
(progn (defun extent-apply-tail (a l) (apply (lambda (x y) (extent-bury 9) (list x y a)) l)) (list (extent-apply-tail 3 '(1 2)) (handler-case (extent-apply-tail 3 '(1)) (error () :few)) (handler-case (extent-apply-tail 3 '(1 2 3)) (error () :many))))
(let ((log '())) (list (apply (lambda (x y z) (list x y z)) (progn (push 1 log) 1) (progn (push 2 log) '(2 3))) log))
(let ((k 3)) (funcall (lambda (x &optional (y k)) (list x y k)) 1))
