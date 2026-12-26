(in-package "DJOS-CL-USER")

;;; Type inference and unboxed double-floats (D217): loops, arguments and results, what forces an object, the edges of the
;;; format, and integers whose ranges are inferred.  Test UNBOXED-CODE checks that the code allocates nothing, and wrong
;;; declarations.

;; checked declarations prove types, so the code for floats relies on them (D223)
(declaim (optimize (safety 3)))
(progn (defun uf-id (x) x) (declaim (notinline uf-id)) (defvar *uf-seen* nil) (defun uf-try (f &rest args) (handler-case (apply f args) (division-by-zero () :zero) (floating-point-overflow () :overflow) (type-error (c) (list :type (type-error-datum c))) (error () :error))) nil)
;; loops with declared and with inferred variables
(progn (defun uf-sum (n) (declare (fixnum n)) (let ((s 0d0)) (declare (double-float s)) (dotimes (i n s) (incf s (* i 0.25d0))))) (defun uf-product (n) (let ((x 1d0)) (dotimes (i n x) (setq x (* x 1.0625d0))))) (defun uf-do (n) (do ((i 0 (1+ i)) (a 1d0 b) (b 1.5d0 (- (* a 0.5d0) b))) ((>= i n) (list i a b)))) nil)
(list (uf-sum 0) (uf-sum 1) (uf-sum 1000) (uf-product 0) (uf-product 100) (uf-do 0) (uf-do 7) (uf-do 50))
(progn (defun uf-mandelbrot (cr ci) (declare (double-float cr ci)) (let ((zr 0d0) (zi 0d0)) (dotimes (i 200 200) (let ((r2 (* zr zr)) (i2 (* zi zi))) (when (> (+ r2 i2) 4d0) (return i)) (setq zi (+ (* 2d0 zr zi) ci) zr (+ (- r2 i2) cr)))))) (defun uf-polynomial (coefficients x) (declare (double-float x)) (let ((acc 0d0)) (declare (double-float acc)) (dolist (c coefficients acc) (setq acc (+ (* acc x) (the double-float c)))))) nil)
(list (uf-mandelbrot 0d0 0d0) (uf-mandelbrot 0.3d0 0.5d0) (uf-mandelbrot -0.75d0 0.1d0) (uf-mandelbrot 1d0 1d0) (uf-mandelbrot 0.26d0 0d0) (uf-polynomial '(1d0 -2d0 3d0) 0.1d0) (uf-polynomial '() 2d0))
;; arguments and results of local functions, and loops by tail calls
(progn (defun uf-labels (n) (declare (fixnum n)) (labels ((next (i a b) (if (= i n) (list a b) (next (1+ i) (+ a (* b 0.5d0)) (- b a))))) (next 0 1d0 0d0))) (defun uf-result (x) (declare (double-float x)) (labels ((square (y) (* y y)) (scaled (y k) (if (plusp k) (scaled (* y 0.5d0) (1- k)) (square y)))) (+ (square x) (scaled x 3) (square (- x 1d0))))) nil)
(progn (defun uf-mutual (n) (labels ((ping (i x) (if (zerop i) x (pong (1- i) (+ x 0.5d0)))) (pong (i x) (if (zerop i) (- x) (ping (1- i) (- x 0.25d0))))) (list (ping n 0d0) (ping (1+ n) 0d0)))) (defun uf-leave (n) (labels ((next (i x) (cond ((= i n) x) ((> x 1d6) (uf-id :big)) (t (next (1+ i) (* x 1.5d0)))))) (next 0 1d0))) nil)
(list (uf-labels 0) (uf-labels 1) (uf-labels 30) (uf-result 3d0) (uf-result -0.1d0) (uf-mutual 1000000) (uf-leave 5) (uf-leave 100))
;; several values, exits and cleanups
(progn (defun uf-values (x) (declare (double-float x)) (labels ((both (y) (values (* y 2d0) y)) (one (y) (+ y 1d0))) (list (multiple-value-list (both x)) (multiple-value-list (one x)) (multiple-value-bind (a b) (values (* x 3d0) (one x)) (declare (double-float b)) (setq a (+ a b)) (list a b))))) (defun uf-exits (x) (declare (double-float x)) (let ((s 0d0)) (declare (double-float s)) (list (block out (dotimes (i 100 s) (incf s x) (when (> s 5d0) (return-from out (* s 2d0))))) (catch 'uf (incf s 1d0) (throw 'uf (* s x))) (unwind-protect (setq s (* s x)) (incf s 0.5d0)) s))) nil)
(list (uf-values 1.5d0) (uf-exits 0.7d0) (uf-exits 0.01d0) (let ((x (* 2d0 (uf-id 1.5d0)))) (list (setq x (/ x 4d0)) (progn (setq x (+ x 1d0))) x)))
;; closures, special variables and a variable of several types keep objects
(progn (defun uf-closure (x) (declare (double-float x)) (let* ((s (* x 2d0)) (add (lambda (y) (declare (double-float y)) (setq s (+ s y))))) (funcall add 1d0) (funcall add 0.5d0) (let ((read (lambda () s))) (funcall add 2d0) (list s (funcall read))))) (defun uf-special (x) (declare (double-float x)) (let ((*uf-seen* (* x 0.5d0))) (declare (special *uf-seen*)) (list (uf-id *uf-seen*) (symbol-value '*uf-seen*)))) (defun uf-mixed (n) (let ((x 0)) (dotimes (i n x) (setq x (if (evenp i) (+ x 1) (* x 0.5d0)))))) (defun uf-maybe (x) (let ((y (if x (* x 1.5d0) nil))) (if y (+ y 1d0) :none))) nil)
(list (uf-closure 1.25d0) (uf-special 3d0) (mapcar #'uf-mixed '(0 1 2 3 4)) (uf-maybe nil) (uf-maybe 2d0) (uf-maybe 2) (uf-maybe 0.5))
;; an optional and a rest argument, and one stored in a structure
(progn (defstruct uf-point (x 0d0 :type double-float) (y 0d0 :type double-float)) (defun uf-move (p dx) (declare (double-float dx)) (let ((nx (+ (uf-point-x p) dx)) (ny (- (uf-point-y p) dx))) (declare (double-float nx ny)) (setf (uf-point-x p) nx (uf-point-y p) ny) (+ (* nx nx) (* ny ny)))) (defun uf-lists (x) (declare (double-float x)) (labels ((f (y &optional (z (* y 2d0))) (+ y z)) (g (y &rest more) (cons (* y 0.5d0) more))) (list (f x) (f x 1d0) (g x) (g (+ x 1d0) x)))) nil)
(list (let ((p (make-uf-point :x 1d0 :y 2d0))) (list (uf-move p 0.5d0) (uf-move p 0.5d0) (uf-point-x p) (uf-point-y p))) (uf-lists 3d0))
;; roots, signs, absolute values and conversions in place
(progn (defun uf-norm (x y) (declare (double-float x y)) (let ((r (sqrt (+ (* x x) (* y y))))) (if (zerop r) :zero (list r (/ x r) (- r) (abs (- (/ y r))))))) (defun uf-root (x) (declare (double-float x)) (sqrt x)) (defun uf-root+1 (x) (declare (double-float x)) (+ 1d0 (sqrt (- x 1d0)))) (defun uf-single (s) (declare (single-float s)) (list (sqrt (* s s)) (- s) (abs s) (coerce s 'double-float) (float s 1d0) (sqrt (abs s)))) (defun uf-convert (i d) (declare (fixnum i) (double-float d)) (list (coerce i 'double-float) (* d (coerce i 'double-float)) (float i 1d0) (coerce d 'single-float) (* 2.0 (coerce d 'single-float)) (float i 1.0) (coerce i 'single-float))) nil)
(list (uf-norm 3d0 -4d0) (uf-norm 0d0 0d0) (uf-norm 1d-160 0d0) (uf-root 2d0) (uf-root -4d0) (uf-root -0d0) (uf-root 0d0) (uf-root+1 5d0) (uf-root+1 -3d0) (uf-single 1.5) (uf-single -2.0) (uf-single 0.1) (uf-convert 3 0.1d0) (uf-convert -123456789 1.5d0) (uf-convert 4611686018427387903 -2.5d0) (uf-convert 9007199254740993 1d0))
(list (- (uf-id 0d0)) (let ((z (* -1d0 (uf-id 0d0)))) (list z (- z) (abs z) (* z 0.5d0))) (- (uf-id 0.0)) (abs (uf-id -0.0)) (- (uf-id 5)) (abs (uf-id -5/3)) (- (uf-id #c(1d0 2d0))))
;; overflow in a loop is still an error, and what was computed before it stands
(list (uf-try (lambda () (let ((x 2d0)) (dotimes (i 2000 x) (setq x (* x x)))))) (uf-try (lambda (y) (declare (double-float y)) (let ((s 1d0)) (dotimes (i 3 s) (setq s (/ s y))))) 0d0) (let ((x 2d0)) (list (uf-try (lambda () (dotimes (i 2000) (setq x (* x x))))) x)))
;; small denormalized numbers, whose bits look like addresses, across collections (as rationals: SBCL prints more digits)
(progn (defun uf-halve (n) (declare (fixnum n)) (let ((x 1d0) (y 4.9406564584124654d-324) (junk nil)) (dotimes (i n) (setq x (* x 0.5d0)) (when (zerop (mod i 7)) (setq junk (make-array 3000 :initial-element i))) (when (< x 1d-300) (setq y (+ y y)))) (list (rational x) (rational y) (length junk)))) nil)
(list (uf-halve 10) (uf-halve 1020) (uf-halve 1030) (uf-halve 1040) (uf-halve 1060) (uf-halve 1074) (uf-halve 1075))
(progn (defun uf-kept (x) (declare (double-float x)) (labels ((next (i y) (if (zerop i) y (progn (uf-id (make-array 2000)) (next (1- i) (+ y 4.9406564584124654d-324)))))) (next 3000 x))) (mapcar #'rational (list (uf-kept 0d0) (uf-kept 1d-310) (uf-kept 6.953355807d-310))))
;; declarations are still checked in a loop
(list (uf-try (lambda (list) (let ((s 0d0)) (declare (double-float s)) (dolist (x list s) (setq s (* s x))))) '(1d0 2 0.5)) (uf-try (lambda (x) (let ((s 0d0)) (declare (double-float s)) (dotimes (i 2 s) (setq s x)))) 1d0))
;; inferred ranges of integers: a fixnum loop that leaves them, and the products and sums of one
(list (do ((i (- most-positive-fixnum 2) (1+ i)) (n 0 (1+ n))) ((= n 5) (list i n))) (do ((i (+ most-negative-fixnum 2) (1- i)) (n 0 (1+ n))) ((= n 5) (list i n))) (let ((x 1)) (dotimes (i 70 x) (setq x (* x 2)))) (let ((x 1)) (dotimes (i 70 x) (setq x (+ x x)))) (let ((x 0)) (dotimes (i 5 x) (setq x (- x most-positive-fixnum)))))
(progn (defun uf-ranges (n) (let ((r '())) (dotimes (i n) (let ((j (* i i)) (k (- i n))) (dotimes (m 3) (push (+ (* j k) m) r)))) (nreverse r))) (defun uf-below (x limit) (list (if (< x limit) (+ x 1) :no) (if (<= limit x) :no (+ x 1)) (if (> limit x) (1+ x) :no) (if (>= x limit) :no (1+ x)) (if (= x limit) (1+ x) :no))) (defun uf-masked (x) (let ((y (logand x 255))) (list (* y y) (logior y 256) (logxor y 15) (- y 300)))) nil)
(list (uf-ranges 4) (uf-below 3 5) (uf-below most-positive-fixnum (1+ most-positive-fixnum)) (uf-below (expt 2 70) (expt 2 71)) (uf-below 1/2 3) (uf-below 2.5d0 3) (uf-below 3 3.5) (uf-below most-positive-fixnum most-positive-fixnum) (uf-masked -1) (uf-masked (expt 7 40)) (uf-try #'uf-below 'a 3) (uf-try #'uf-below 1 nil))
(progn (defun uf-count (n) (let ((c 0)) (dotimes (i n) (when (oddp i) (incf c i))) c)) (defun uf-typed (x) (cond ((typep x 'fixnum) (+ x 1)) ((typep x 'double-float) (* x 2d0)) ((typep x 'single-float) (- x)) (t :other))) (list (uf-count 10) (uf-count 1000) (uf-typed 1) (uf-typed most-positive-fixnum) (uf-typed 1.5d0) (uf-typed 1.5) (uf-typed "s")))
(progn (defun uf-negative (x) (declare (double-float x)) (list (if (< x 0) :complex (sqrt x)) (if (>= x 0d0) (sqrt x) (sqrt (- x))) (if (> 0 x) (- x) x))) (list (uf-negative 4d0) (uf-negative -4d0) (uf-negative 0d0)))
;; functions of the library in a loop
(let ((s 0d0)) (declare (double-float s)) (dotimes (i 4 s) (setq s (+ (sin (* i 0.5d0)) (max s 0.25d0)))) (< 1d0 s 3d0))
;; INCF's temporary gives its place to the delta, but not past what the delta changes
(progn (defun uf-dot (a b) (declare (type (simple-array double-float (*)) a b)) (let ((s 0d0)) (declare (double-float s)) (dotimes (i (length a) s) (incf s (* (aref a i) (aref b i)))))) (defun uf-order (x) (let ((s x) (log '())) (incf s (progn (setq s (* s 10)) (push :delta log) s)) (decf s (let ((f (lambda () (setq s 100)))) (funcall f) 1)) (list s log))) nil)
(let ((v (make-array 5 :element-type 'double-float :initial-contents '(1d0 2d0 3d0 4d0 5.5d0)))) (list (uf-dot v v) (uf-order 1) (uf-order 1.5d0)))
(declaim (optimize (safety 1)))
