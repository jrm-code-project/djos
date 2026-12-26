;;; -*- mode: lisp; -*-
;;;; The C runtime's mathematics (D150; split from win32-crt.lisp).

(in-package "DJOS-SYSTEM")

;;; ---- mathematics

(defun w-single-bits (bits)
  "The bits of the float nearest to the double whose bits are BITS."
  (let ((x (w-double-bits bits)) (sign (ash (ldb (byte 1 63) bits) 31)))
    (cond ((/= x x) #x7FC00000)
          ((not (<= (abs x) 3.4028235677973366d38)) (logior sign #x7F800000))
          ((< (abs x) 1.1754943508222875d-38) (logior sign (round (* (rational (abs x)) (expt 2 149)))))
          (t (ldb (byte 32 0) (%single-bits (coerce x 'single-float)))))))
(defun w-single (bits)
  "The float whose bits are the low 32 of BITS, as a double's bits."
  (let ((sign (ash (ldb (byte 1 31) bits) 63)) (exponent (ldb (byte 8 23) bits)) (fraction (ldb (byte 23 0) bits)))
    (case exponent
      (255 (logior sign (ash #x7FF 52) (ash fraction 29)))
      (0 (logior sign (w-bits-of-double (scale-float (coerce fraction 'double-float) -149))))
      (t (logior sign (ash (+ exponent 896) 52) (ash fraction 29))))))
(defun w-log-gamma (x)
  "The natural logarithm of the magnitude of the gamma function of the double X (Lanczos' approximation)."
  (if (< x 1/2)
      (- (log (abs (/ pi (sin (* pi x))))) (w-log-gamma (- 1 x)))
      (let* ((x (- x 1)) (t0 (+ x 7.5d0))
             (sum (fold-left (lambda (sum c i) (+ sum (/ c (+ x i))))
                             0.99999999999980993d0
                             '(676.5203681218851d0 -1259.1392167224028d0 771.32342877765313d0 -176.61502916214059d0
                               12.507343278686905d0 -0.13857109526572012d0 9.9843695780195716d-6 1.5056327351493116d-7)
                             '(1 2 3 4 5 6 7 8))))
        (+ (* 0.5d0 (log (* 2 pi))) (* (+ x 0.5d0) (log t0)) (- t0) (log sum)))))

(defun w-calculate (thunk)
  "THUNK's number as a double's bits, NaN's when the operation has no value."
  (handler-case (let ((x (funcall thunk))) (if (complexp x) #x7FF8000000000000 (w-bits-of-double x)))
    (error () #x7FF8000000000000)))
(defun w-finite? (x) "Whether the double X is neither infinite nor NaN." (and (= x x) (<= (abs x) most-positive-double-float)))

(defmacro define-win32-math (kind variables &rest entries)
  "ENTRIES are (name (import...) expression): functions of the doubles VARIABLES, called through stubs of KIND."
  `(progn ,@(mapcar (lambda (entry)
                      `(define-win32 ,(first entry) ("ucrtbase.dll" ,kind ,@(second entry)) ,(mapcar (lambda (v) (list v :double)) variables)
                         "This function of doubles; NaN where it has no value." (w-calculate (lambda () ,(third entry)))))
                    entries)))
(define-win32-math :ldexp (x)
  (w-sin ("sin") (sin x)) (w-cos ("cos") (cos x)) (w-tan ("tan") (tan x)) (w-asin ("asin") (asin x)) (w-acos ("acos") (acos x))
  (w-atan ("atan") (atan x)) (w-sinh ("sinh") (sinh x)) (w-cosh ("cosh") (cosh x)) (w-tanh ("tanh") (tanh x)) (w-exp ("exp") (exp x))
  (w-log2 ("log2") (/ (log x) (log 2d0))) (w-exp2 ("exp2") (expt 2d0 x)) (w-sqrt ("sqrt") (if (< x 0) (error "Of a negative number.") (sqrt x)))
  (w-cbrt ("cbrt") (if (< x 0) (- (expt (- x) (/ 1d0 3))) (expt x (/ 1d0 3)))) (w-fabs ("fabs") (abs x))
  (w-floor ("floor") (if (w-finite? x) (floor x) x)) (w-ceil ("ceil") (if (w-finite? x) (ceiling x) x))
  (w-trunc ("trunc") (if (w-finite? x) (truncate x) x)) (w-rint ("rint" "nearbyint") (if (w-finite? x) (round x) x))
  (w-round ("round") (if (w-finite? x) (* (if (< x 0) -1 1) (floor (+ (rational (abs x)) 1/2))) x)))
(defun w-log-bits (x scale)
  "The bits of X's logarithm times SCALE: minus infinity's of zero, NaN's of a negative number."
  (cond ((= x 0) #xFFF0000000000000) ((< x 0) #x7FF8000000000000) (t (w-calculate (lambda () (* scale (log x)))))))
(define-win32 w-log ("ucrtbase.dll" :ldexp "log") ((x :double)) "The natural logarithm." (w-log-bits x 1d0))
(define-win32 w-log10 ("ucrtbase.dll" :ldexp "log10") ((x :double)) "The decimal logarithm." (w-log-bits x (/ (log 10d0))))
(define-win32-math :math2 (x y)
  (w-pow ("pow") (cond ((= y 0) 1) ((and (= y (ffloor y)) (< (abs y) 1024)) (expt x (floor y))) (t (expt x y))))
  (w-atan2 ("atan2") (atan x y)) (w-hypot ("hypot" "_hypot") (sqrt (+ (* x x) (* y y)))) (w-fmod ("fmod") (rem (rational x) (rational y)))
  (w-fmax ("fmax") (max x y)) (w-fmin ("fmin") (min x y)) (w-copysign ("copysign" "_copysign") (float-sign y (abs x))))
(define-win32 w-modf ("ucrtbase.dll" :ldexp "modf") ((x :double) result) "A double's fraction; its whole part is stored."
  (multiple-value-bind (whole part) (if (w-finite? x) (truncate x) (values x 0)) (w-put-u64 result (w-bits-of-double whole)) (w-bits-of-double part)))
(define-win32 w-frexp ("ucrtbase.dll" :ldexp "frexp") ((x :double) result) "A double's fraction from 1/2 to 1; its power of two is stored."
  (if (or (= x 0) (not (w-finite? x)))
      (progn (w-put-u32 result 0) (w-bits-of-double x))
      (multiple-value-bind (fraction exponent sign) (decode-float x) (w-put-u32 result exponent) (w-bits-of-double (* sign fraction)))))
(define-win32 w-lgamma ("ucrtbase.dll" :ldexp "lgamma" "lgammal") ((x :double)) "The gamma function's logarithm; infinity's bits at its poles."
  (if (and (w-finite? x) (<= x 0) (= x (ffloor x))) #x7FF0000000000000 (w-calculate (lambda () (w-log-gamma x)))))
(define-win32 w-lgammaf ("ucrtbase.dll" :ldexp "lgammaf") (bits) "The gamma function's logarithm, of a float."
  (let ((x (w-double-bits (w-single bits)))) (w-single-bits (if (and (w-finite? x) (<= x 0) (= x (ffloor x))) #x7FF0000000000000 (w-calculate (lambda () (w-log-gamma x)))))))
(define-win32 w-powf ("ucrtbase.dll" :math2 "powf") (left right) "A float to the power of another."
  (let ((x (w-double-bits (w-single left))) (y (w-double-bits (w-single right))))
    (w-single-bits (w-calculate (lambda () (cond ((= y 0) 1) ((= y (ffloor y)) (expt x (floor y))) (t (expt x y))))))))
(define-win32 w-dsign ("ucrtbase.dll" :ldexp "_dsign") (bits) "A double's sign bit, #x8000 when it is set." (ash (ldb (byte 1 63) bits) 15))
(define-win32 w-fdsign ("ucrtbase.dll" :ldexp "_fdsign") (bits) "A float's sign bit, #x8000 when it is set." (ash (ldb (byte 1 31) bits) 15))
(define-win32 w-fdclass ("ucrtbase.dll" :ldexp "_fdclass") (bits) "_dclass, of a float."
  (let ((exponent (ldb (byte 8 23) bits)) (fraction (ldb (byte 23 0) bits)))
    (case exponent (255 (if (= fraction 0) 1 2)) (0 (if (= fraction 0) 0 -2)) (t -1))))
(define-win32 w-isnan ("ucrtbase.dll" :ldexp "_isnan") ((x :double)) "Whether a double is NaN." (w-truth (/= x x)))
(define-win32 w-finite ("ucrtbase.dll" :ldexp "_finite") ((x :double)) "Whether a double is finite." (w-truth (w-finite? x)))
(define-win32 w-dclass ("ucrtbase.dll" :ldexp "_dclass") ((x :double)) "FP_NAN, FP_INFINITE, FP_ZERO, FP_SUBNORMAL or FP_NORMAL."
  (cond ((/= x x) 2) ((not (w-finite? x)) 1) ((= x 0) 0) ((< (abs x) 2.2250738585072014d-308) -2) (t -1)))
