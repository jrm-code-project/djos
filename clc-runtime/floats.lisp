;;; -*- mode: lisp; -*-
;;; Floats and complexes (CLHS 12), second stage of the numeric tower.
;;;
;;; SINGLE-FLOAT is an immediate (IEEE single bits in the high half); DOUBLE-FLOAT is a boxed
;;; object whose two elements are the high and low halves of its IEEE bits as fixnums (D38).
;;; SHORT-FLOAT is SINGLE-FLOAT and LONG-FLOAT is DOUBLE-FLOAT.  The hardware does + - * / and
;;; sqrt in double precision (single results are rounded from the double result, which is exact
;;; for these operations); conversions from rationals are exact and correctly rounded in Lisp,
;;; and the transcendental functions are computed in double precision by range reduction and series.
;;; A COMPLEX is an object with the COMPLEX widetag and two elements, real and imaginary part.

(in-package "DJOS-SYSTEM")

;; At compile time only: PROCLAIM (eval.lisp) does not exist yet when this file loads.
(eval-when (:compile-toplevel) (proclaim '(inline double?)))
(defun double? (x)
  "Test whether X has the boxed double-float representation."
  (widetag-is x #.(djos-constants:widetag :double-float)))
(defun floatp (x)
  "Recognize both immediate single floats and boxed double floats."
  (or (single-float? x) (double? x)))
(eval-when (:compile-toplevel) (proclaim '(inline complexp)))
(defun complexp (x)
  "Test whether X is a complex object with real and imaginary components."
  (widetag-is x #.(djos-constants:widetag :complex)))

(defun make-double-from-halves (hi lo)
  "Construct a boxed IEEE double from its high and low 32-bit words."
  (let ((d (%make-object #.(djos-constants:widetag :double-float) 2)))
    (setf (%object-ref d 0) hi)
    (setf (%object-ref d 1) lo)
    d))

;;; ---- IEEE fields: (values negative biased-exponent mantissa)

(defun float-fields (x)
  "Return the sign-bit flag, biased exponent and stored fraction bits of float X."
  (if (double? x)
      (let ((hi (%object-ref x 0)) (lo (%object-ref x 1)))
        (values (>= hi 2147483648)
                (logand (%fx-ash hi -20) 2047)
                (+ (%fx-ash (logand hi 1048575) 32) lo)))
      (let ((bits (%single-bits x)))
        (values (>= bits 2147483648)
                (logand (%fx-ash bits -23) 255)
                (logand bits 8388607)))))

(defun make-float-from-fields (double negative biased mantissa)
  "Pack the sign flag, biased exponent and fraction into a double when DOUBLE is true, else a single."
  (if double
      (make-double-from-halves (+ (if negative 2147483648 0) (%fx-ash biased 20) (%fx-ash mantissa -32))
                                (logand mantissa 4294967295))
      (%make-single (+ (if negative 2147483648 0) (%fx-ash biased 23) mantissa))))

(defun float-max-biased (x)
  "Return the all-ones exponent field reserved for infinities and NaNs in X's format."
  (if (double? x) 2047 255))

(defun float-infinity? (x)
  "Test whether X is a floating-point infinity of either sign."
  (and (floatp x)
       (multiple-value-bind (negative biased mantissa) (float-fields x)
         (declare (ignore negative))
         (and (= biased (float-max-biased x)) (= mantissa 0)))))

(defun float-nan? (x)
  "Test whether X is a float with an all-ones exponent and nonzero fraction."
  (and (floatp x)
       (multiple-value-bind (negative biased mantissa) (float-fields x)
         (declare (ignore negative))
         (and (= biased (float-max-biased x)) (/= mantissa 0)))))

(defun float-finite? (x)
  "Test whether float X is neither an infinity nor a NaN."
  (multiple-value-bind (negative biased) (float-fields x)
    (declare (ignore negative))
    (/= biased (float-max-biased x))))

;;; ---- exact conversion from rationals, correctly rounded (round half to even)

(defun rational-to-float (q double)
  "Round rational Q to a double or single, breaking ties toward even and signaling overflow."
  (let ((precision (if double 53 24))
        (minimum-exponent (if double -1074 -149))
        (offset (if double 1075 150))
        (max-biased (if double 2047 255)))
    (if (eql q 0)
        (make-float-from-fields double nil 0 0)
        (let* ((negative (minusp q))
               (a (abs (numerator q)))
               (b (denominator q))
               (e (max minimum-exponent (- (integer-length a) (integer-length b) precision)))
               (limit (ash 1 precision)))
          (do () (nil)                      ; no closure: every float conversion comes here
            (multiple-value-bind (m r)
                (if (>= e 0) (floor a (ash b e)) (floor (ash a (- e)) b))
              (if (>= m limit)
                  (setq e (+ e 1))
                  (let* ((d (if (>= e 0) (ash b e) b))
                         (twice (* 2 r)))
                    (when (or (> twice d) (and (= twice d) (oddp m)))
                      (setq m (+ m 1)))
                    (when (= m limit) (setq m (ash m -1) e (+ e 1)))
                    (return
                      (if (< m (ash limit -1))
                          (make-float-from-fields double negative 0 m)
                          (let ((biased (+ e offset)))
                            (if (>= biased max-biased)
                                (error 'floating-point-overflow :operation 'float :operands (list q))
                                (make-float-from-fields double negative biased (- m (ash limit -1)))))))))))))))

(defun to-double (x)
  "Convert real X to double precision, using exact rational rounding for large integers and ratios."
  (cond ((double? x) x)
        ((single-float? x) (%single-to-double x))
        ((and (fixnum? x) (< (abs x) 9007199254740992)) (%fixnum-to-double x))
        ((rationalp x) (rational-to-float x t))
        (t (error 'type-error :datum x :expected-type 'real))))

(defun to-single (x)
  "Convert real X to single precision, rounding large integers and ratios directly to that format."
  (cond ((single-float? x) x)
        ((double? x) (%double-to-single x))
        ((and (fixnum? x) (< (abs x) 16777216)) (%double-to-single (%fixnum-to-double x)))
        ((rationalp x) (rational-to-float x nil))
        (t (error 'type-error :datum x :expected-type 'real))))

(defun float (number &optional (prototype nil prototype-p))
  "Convert NUMBER to the format of PROTOTYPE; without it, keep floats unchanged and convert rationals to singles."
  (cond (prototype-p
         (cond ((double? prototype) (to-double number))
               ((single-float? prototype) (to-single number))
               (t (error 'type-error :datum prototype :expected-type 'float))))
        ((floatp number) number)
        (t (to-single number))))

(defun float-like (x prototype)
  "Convert X to double precision for a double PROTOTYPE and to single precision otherwise."
  (if (double? prototype) (to-double x) (to-single x)))

;;; ---- decoding

(defun integer-decode-float (x)
  "Return integers M, E and SIGN such that finite X equals SIGN times M times 2^E."
  (unless (floatp x) (error 'type-error :datum x :expected-type 'float))
  (multiple-value-bind (negative biased mantissa) (float-fields x)
    (let ((double (double? x)) (sign (if negative -1 1)))
      (cond ((= biased (float-max-biased x)) (error 'arithmetic-error :operation 'integer-decode-float :operands (list x)))
            ((= biased 0)
             (if (= mantissa 0)
                 (values 0 0 sign)
                 (values mantissa (if double -1074 -149) sign)))
            (t (values (+ mantissa (if double 4503599627370496 8388608))
                       (- biased (if double 1075 150))
                       sign))))))

(defun rational (x)
  "Return the exact rational value of X, including every significant bit of a finite float."
  (cond ((rationalp x) x)
        ((floatp x)
         (multiple-value-bind (m e sign) (integer-decode-float x)
           (if (>= e 0) (* sign m (ash 1 e)) (/ (* sign m) (ash 1 (- e))))))
        (t (error 'type-error :datum x :expected-type 'real))))

(defun simplest-rational (lo hi)
  "Find a rational with smallest denominator in the closed interval from positive LO to HI."
  ;; the rational with the smallest denominator in [LO, HI], 0 < LO <= HI
  (let ((fl (floor lo)))
    (cond ((= fl lo) fl)
          ((< fl (floor hi)) (+ fl 1))
          (t (+ fl (/ 1 (simplest-rational (/ 1 (- hi fl)) (/ 1 (- lo fl)))))))))

(defun rationalize (x)
  "Return a simple rational that rounds to X, preserving rational inputs unchanged."
  (cond ((rationalp x) x)
        ((floatp x)
         (multiple-value-bind (m e sign) (integer-decode-float x)
           (cond
             ((= m 0) 0)
             ;; an integral float is that integer (as in SBCL; EQUALP tables rely on it)
             ((>= e 0) (* sign (ash m e)))
             (t
               ;; the simplest rational that reads back as X: within half a gap to either
               ;; neighbour (the gap below a power of two is half as wide); a midpoint reads back
               ;; as X only when M is even (ties to even), so for odd M the bounds are left out
               (let* ((ulp (if (>= e 0) (ash 1 e) (/ 1 (ash 1 (- e)))))
                      (v (rational (abs x)))
                      (lowest (and (= m (ash 1 (- (float-digits x) 1))) (> e (if (double? x) -1074 -149))))
                      (below (if lowest (/ ulp 4) (/ ulp 2)))
                      (above (/ ulp 2))
                      (shrink (if (oddp m) (/ ulp (ash 1 20)) 0)))
                 (* sign (simplest-rational (+ (- v below) shrink) (- (+ v above) shrink))))))))
        (t (error 'type-error :datum x :expected-type 'real))))

(defun float-radix (x)
  "Return the radix of float X, which is two for both supported formats."
  (unless (floatp x) (error 'type-error :datum x :expected-type 'float)) 2)
(defun float-digits (x)
  "Return the significand width of X's format: 53 bits for double, 24 for single."
  (unless (floatp x) (error 'type-error :datum x :expected-type 'float)) (if (double? x) 53 24))
(defun float-precision (x)
  "Return the number of significant bits in finite X, reduced for subnormals and zero for zero."
  (multiple-value-bind (m) (integer-decode-float x)
    (if (= m 0) 0 (integer-length m))))

(defun float-sign (x &optional (y (float 1 x) y-p))
  "Give the magnitude of Y, defaulting to one in X's format, the sign bit of X."
  (declare (ignore y-p))
  (let ((negative (float-fields x)) (magnitude (abs y)))
    (if negative (float-negate magnitude) magnitude)))

(defun decode-float (x)
  "Return the nonnegative fractional significand, binary exponent and floating sign of finite X."
  (multiple-value-bind (m e sign) (integer-decode-float x)
    (if (= m 0)
        (values (float 0 x) 0 (float-sign x))
        (let ((len (integer-length m)))
          (values (float-like (/ m (ash 1 len)) x) (+ e len) (float sign x))))))

(defun scale-float (x k)
  "Multiply X by 2^K in its own format, preserving signed zeros, infinities and NaNs."
  (cond ((or (float-infinity? x) (float-nan? x) (zerop x)) x)
        (t (float-like (* (rational x) (expt 2 k)) x))))

(defun float-negate (x)
  "Flip the sign bit of X without altering its exponent or fraction."
  (multiple-value-bind (negative biased mantissa) (float-fields x)
    (make-float-from-fields (double? x) (not negative) biased mantissa)))

(defun float-abs (x)
  "Clear the sign bit of X, including for negative zero."
  (multiple-value-bind (negative biased mantissa) (float-fields x)
    (declare (ignore negative))
    (make-float-from-fields (double? x) nil biased mantissa)))

;;; ---- arithmetic and comparison (called from the generic operations in numbers.lisp)

(defun float-op (op a b)
  "Compute addition (0), subtraction (1), multiplication (2) or division (3) in double precision and narrow if needed."
  (let* ((double (or (double? a) (double? b)))
         (x (if double (to-double a) (%single-to-double (to-single a))))
         (y (if double (to-double b) (%single-to-double (to-single b)))))
    (when (and (= op 3) (%d= y 0d0))
      (error 'division-by-zero :operation '/ :operands (list a b)))
    ;; computed in doubles: a single result can overflow only when narrowed
    (let* ((r (case op (0 (%d+ x y)) (1 (%d- x y)) (2 (%d* x y)) (t (%d/ x y))))
           (result (if double r (%double-to-single r))))
      (when (and (float-infinity? result) (float-finite? x) (float-finite? y))
        (error 'floating-point-overflow :operation (svref #(+ - * /) op) :operands (list a b)))
      result)))

(defun float-compare (a b)
  "Compare reals involving a float, using exact rationals for mixed finite operands. Return -1, 0 or 1."
  (if (and (floatp a) (floatp b))
      (let ((x (to-double a)) (y (to-double b)))
        (cond ((%d< x y) -1) ((%d= x y) 0) (t 1)))
      (cond ((and (floatp a) (not (float-finite? a))) (if (float-fields a) -1 1))
            ((and (floatp b) (not (float-finite? b))) (if (float-fields b) 1 -1))
            (t (real-compare (rational a) (rational b))))))

(defun float-truncate (number divisor)
  "Divide via exact rationals and return the integer quotient toward zero and a floating remainder."
  (let ((prototype (if (or (double? number) (double? divisor)) 1d0 1.0)))
    (when (zerop divisor) (error 'division-by-zero :operation 'truncate :operands (list number divisor)))
    (let* ((n (rational number)) (d (rational divisor))
           (q (truncate (/ n d))))
      (values q (float-like (- n (* q d)) prototype)))))

;;; ---- constants

(defconstant most-positive-double-float 1.7976931348623157d308
  "Finite positive double-float value farthest from zero.")
(defconstant most-negative-double-float -1.7976931348623157d308
  "Finite negative double-float value farthest from zero.")
(defconstant least-positive-double-float 4.9406564584124654d-324
  "Nonzero positive double-float value closest to zero, including subnormals.")
(defconstant least-negative-double-float -4.9406564584124654d-324
  "Nonzero negative double-float value closest to zero, including subnormals.")
(defconstant least-positive-normalized-double-float 2.2250738585072014d-308
  "Normalized positive double-float value closest to zero.")
(defconstant least-negative-normalized-double-float -2.2250738585072014d-308
  "Normalized negative double-float value closest to zero.")
(defconstant double-float-epsilon 1.1102230246251568d-16
  "Smallest positive double-float that increases one when added to it in this format.")
(defconstant double-float-negative-epsilon 5.551115123125784d-17
  "Smallest positive double-float that decreases one when subtracted from it in this format.")
(defconstant most-positive-single-float 3.4028235e38
  "Finite positive single-float value farthest from zero.")
(defconstant most-negative-single-float -3.4028235e38
  "Finite negative single-float value farthest from zero.")
(defconstant least-positive-single-float 1.4012985e-45
  "Nonzero positive single-float value closest to zero, including subnormals.")
(defconstant least-negative-single-float -1.4012985e-45
  "Nonzero negative single-float value closest to zero, including subnormals.")
(defconstant least-positive-normalized-single-float 1.1754944e-38
  "Normalized positive single-float value closest to zero.")
(defconstant least-negative-normalized-single-float -1.1754944e-38
  "Normalized negative single-float value closest to zero.")
(defconstant single-float-epsilon 5.960465e-8
  "Smallest positive single-float that increases one when added to it in this format.")
(defconstant single-float-negative-epsilon 2.9802326e-8
  "Smallest positive single-float that decreases one when subtracted from it in this format.")
(defconstant most-positive-short-float 3.4028235e38
  "Finite positive short-float value farthest from zero.")
(defconstant most-negative-short-float -3.4028235e38
  "Finite negative short-float value farthest from zero.")
(defconstant least-positive-short-float 1.4012985e-45
  "Nonzero positive short-float value closest to zero, including subnormals.")
(defconstant least-negative-short-float -1.4012985e-45
  "Nonzero negative short-float value closest to zero, including subnormals.")
(defconstant least-positive-normalized-short-float 1.1754944e-38
  "Normalized positive short-float value closest to zero.")
(defconstant least-negative-normalized-short-float -1.1754944e-38
  "Normalized negative short-float value closest to zero.")
(defconstant short-float-epsilon 5.960465e-8
  "Smallest positive short-float that increases one when added to it in this format.")
(defconstant short-float-negative-epsilon 2.9802326e-8
  "Smallest positive short-float that decreases one when subtracted from it in this format.")
(defconstant most-positive-long-float 1.7976931348623157d308
  "Finite positive long-float value farthest from zero.")
(defconstant most-negative-long-float -1.7976931348623157d308
  "Finite negative long-float value farthest from zero.")
(defconstant least-positive-long-float 4.9406564584124654d-324
  "Nonzero positive long-float value closest to zero, including subnormals.")
(defconstant least-negative-long-float -4.9406564584124654d-324
  "Nonzero negative long-float value closest to zero, including subnormals.")
(defconstant least-positive-normalized-long-float 2.2250738585072014d-308
  "Normalized positive long-float value closest to zero.")
(defconstant least-negative-normalized-long-float -2.2250738585072014d-308
  "Normalized negative long-float value closest to zero.")
(defconstant long-float-epsilon 1.1102230246251568d-16
  "Smallest positive long-float that increases one when added to it in this format.")
(defconstant long-float-negative-epsilon 5.551115123125784d-17
  "Smallest positive long-float that decreases one when subtracted from it in this format.")
(defconstant pi 3.141592653589793d0
  "Double-precision approximation of the ratio of a circle's circumference to its diameter.")

;;; ---- complexes

(defun complex (realpart &optional (imagpart 0))
  "Combine two reals in a common precision, reducing a rational with zero rational imaginary part to a real."
  (unless (realp realpart) (error 'type-error :datum realpart :expected-type 'real))
  (unless (realp imagpart) (error 'type-error :datum imagpart :expected-type 'real))
  (cond ((and (rationalp realpart) (eql imagpart 0)) realpart)
        (t (let ((c (%make-object #.(djos-constants:widetag :complex) 2)))
             (if (or (floatp realpart) (floatp imagpart))
                 (let ((prototype (if (or (double? realpart) (double? imagpart)) 1d0 1.0)))
                   (setf (%object-ref c 0) (float-like realpart prototype))
                   (setf (%object-ref c 1) (float-like imagpart prototype)))
                 (progn (setf (%object-ref c 0) realpart) (setf (%object-ref c 1) imagpart)))
             c))))

(defun realpart (z)
  "Return the real component of Z, or Z itself for a real number."
  (cond ((complexp z) (%object-ref z 0))
        ((realp z) z)
        (t (error 'type-error :datum z :expected-type 'number))))

(defun imagpart (z)
  "Return the imaginary component of Z, using zero for reals and multiplication by zero for floats."
  (cond ((complexp z) (%object-ref z 1))
        ((floatp z) (* 0 z))
        ((realp z) 0)
        (t (error 'type-error :datum z :expected-type 'number))))

(defun conjugate (z)
  "Negate the imaginary component of Z, leaving real numbers unchanged."
  (if (complexp z) (complex (realpart z) (- (imagpart z))) z))

(defun complex-op (op a b)
  "Add, subtract, multiply or divide A and B by operating on their real and imaginary components."
  (let ((ar (realpart a)) (ai (imagpart a)) (br (realpart b)) (bi (imagpart b)))
    (case op
      (+ (complex (+ ar br) (+ ai bi)))
      (- (complex (- ar br) (- ai bi)))
      (* (complex (- (* ar br) (* ai bi)) (+ (* ar bi) (* ai br))))
      (t (let ((d (+ (* br br) (* bi bi))))
           (complex (/ (+ (* ar br) (* ai bi)) d) (/ (- (* ai br) (* ar bi)) d)))))))

(defun complex-abs (z)
  "Compute the magnitude of Z by scaling both components relative to the larger absolute value."
  (let ((x (abs (realpart z))) (y (abs (imagpart z))))
    (when (< x y) (psetq x y y x))
    (if (zerop x)
        (float x (realpart z))
        (let ((r (/ y x))) (* x (sqrt (+ 1 (* r r))))))))

(defun phase (z)
  "Return the angle of Z in radians, using pi for negative reals and zero for other reals."
  (if (complexp z) (atan (imagpart z) (realpart z)) (if (minusp z) (if (floatp z) (float pi z) (to-single pi)) (float 0 (if (floatp z) z 1.0)))))
(defun cis (x)
  "Return the complex number with real part cos(X) and imaginary part sin(X), with X in radians."
  (complex (cos x) (sin x)))

;;; ---- transcendental functions, in double precision

(defconstant +ln2-hi+ 0.6931471803691238d0
  "Leading part of log(2) multiplied by the binary exponent when reconstructing a logarithm.")
(defconstant +ln2-lo+ 1.9082149292705877d-10
  "Residual of log(2) after removing +LN2-HI+, added with the smaller logarithm terms.")
(defconstant +ln2+ 0.6931471805599453d0
  "Double-precision natural logarithm of two for converting binary exponents to natural logs.")
(defconstant +pi/2+ 1.5707963267948966d0
  "Double-precision quarter turn in radians, used to select a trigonometric quadrant.")
(defconstant +pi/2-hi+ 1.5707963267341256d0
  "Leading part of pi/2 subtracted first during trigonometric argument reduction.")
(defconstant +pi/2-lo+ 6.077100506506192d-11
  "First correction to +PI/2-HI+ when subtracting whole quarter turns.")
(defconstant +pi/2-lo2+ 2.0222662487959506d-21
  "Final correction after the high and low parts of pi/2 in argument reduction.")
(defconstant +rational-pi+ 314159265358979323846264338327950288419716939937510582097494459230781640628620899/100000000000000000000000000000000000000000000000000000000000000000000000000000000
  "High-precision rational approximation to pi for reducing large angles without losing the remainder.")

(defun result-float (x)
  "Return a unit float to select double precision for a double X and single precision otherwise."
  (if (double? x) 1d0 1.0))

(eval-when (:compile-toplevel) (proclaim '(inline as-double)))
(defun as-double (x)
  "Convert X to double precision for the transcendental kernels."
  (to-double x))

(defun float-series (x terms)
  "Evaluate a polynomial at X by Horner's rule with double coefficients in ascending degree order."
  ;; sum of TERMS[i] * x^i by Horner's rule, TERMS a list of double coefficients
  (let ((acc 0d0))
    (dolist (c (reverse terms) acc) (setq acc (%d+ (%d* acc x) c)))))

(defconstant +ln2-fixed+ 235865763225513294137944142764154484399
  "Natural logarithm of two scaled by 2^128 for fixed-point exponential range reduction.") ; ln 2 * 2^128

(defun dexp (x)
  "Approximate e raised to X as a double using reduction by log(2) and a fixed-point series."
  ;; in 128-bit fixed point, so the result is the correctly rounded double (but for ties within
  ;; 2^-120)
  (cond ((%d< 709.8d0 x) (error 'floating-point-overflow :operation 'exp :operands (list x)))
        ((%d< x -745.2d0) 0d0)
        (t (let* ((one (ash 1 128))
                  (fx (round (* (rational x) one)))
                  (k (round fx +ln2-fixed+))
                  (r (- fx (* k +ln2-fixed+)))   ; |r| <= ln2/2
                  (term one) (sum one))
             (do ((i 1 (+ i 1))) ((zerop term))
               (setq term (truncate (* term r) (* i one)))
               (setq sum (+ sum term)))
             (rational-to-float (* sum (expt 2 (- k 128))) t)))))

(defun dlog (x)
  "Compute the natural logarithm of positive finite X using binary scaling and an odd-power series."
  ;; x > 0, finite
  (multiple-value-bind (m e) (integer-decode-float x)
    (let* ((len (integer-length m))
           (exponent (+ e len))
           (f (rational-to-float (/ m (ash 1 len)) t)))  ; f in [1/2, 1)
      (when (%d< f 0.7071067811865476d0) (setq f (%d* f 2d0) exponent (- exponent 1)))
      (let* ((s (%d/ (%d- f 1d0) (%d+ f 1d0)))
             (s2 (%d* s s))
             (sum 0d0) (power s))
        (do ((k 1 (+ k 2))) ((> k 41))
          (setq sum (%d+ sum (%d/ power (%fixnum-to-double k))))
          (setq power (%d* power s2)))
        (%d+ (%d* (%fixnum-to-double exponent) +ln2-hi+)
             (%d+ (%d* (%fixnum-to-double exponent) +ln2-lo+) (%d* 2d0 sum)))))))

(defun round-double (x)
  "ROUND of a double small enough for a fixnum: to the nearest integer, and to the even one from halfway."
  (let* ((k (%double-to-fixnum x)) (rest (%d- x (%fixnum-to-double k))))   ; exact
    (cond ((%d< 0.5d0 rest) (+ k 1))
          ((%d< rest -0.5d0) (- k 1))
          ((eql (logand k 1) 0) k)
          ((%d= rest 0.5d0) (+ k 1))
          ((%d= rest -0.5d0) (- k 1))
          (t k))))

(defun reduce-pi/2 (x)
  "Return the reduced angle R and integer K such that X is approximately R + K*pi/2 and |R| is at most about pi/4."
  ;; (values r k): x = r + k*pi/2 with |r| <= pi/4 (roughly)
  (if (and (%d< x 1d6) (%d< -1d6 x))
      (let* ((k (round-double (%d/ x +pi/2+)))
             (kd (%fixnum-to-double k)))
        (values (%d- (%d- (%d- x (%d* kd +pi/2-hi+)) (%d* kd +pi/2-lo+)) (%d* kd +pi/2-lo2+)) k))
      (let* ((q (rational x)) (half-pi (/ +rational-pi+ 2))
             (k (round q half-pi)))
        (values (to-double (- q (* k half-pi))) k))))

(defun dsin-kernel (r)
  "Approximate sine of the reduced angle R by its odd Taylor series through degree 27."
  (let ((r2 (%d* r r)) (term r) (sum r))
    (do ((i 3 (+ i 2))) ((> i 27) sum)
      (setq term (%d/ (%d- 0d0 (%d* term r2)) (%fixnum-to-double (* i (- i 1)))))
      ;; a term that leaves the sum as it is ends the series: the rest are smaller still
      (let ((next (%d+ sum term)))
        (when (%d= next sum) (return next))
        (setq sum next)))))

(defun dcos-kernel (r)
  "Approximate cosine of the reduced angle R by its even Taylor series through degree 28."
  (let ((r2 (%d* r r)) (term 1d0) (sum 1d0))
    (do ((i 2 (+ i 2))) ((> i 28) sum)
      (setq term (%d/ (%d- 0d0 (%d* term r2)) (%fixnum-to-double (* i (- i 1)))))
      ;; a term that leaves the sum as it is ends the series: the rest are smaller still
      (let ((next (%d+ sum term)))
        (when (%d= next sum) (return next))
        (setq sum next)))))

(defun dsin (x)
  "Compute double-precision sine of X radians by selecting a kernel and sign by quadrant."
  (multiple-value-bind (r k) (reduce-pi/2 x)
    (case (mod k 4)
      (0 (dsin-kernel r)) (1 (dcos-kernel r))
      (2 (%d- 0d0 (dsin-kernel r))) (t (%d- 0d0 (dcos-kernel r))))))

(defun dcos (x)
  "Compute double-precision cosine of X radians using reduction to a quadrant and a small angle."
  (multiple-value-bind (r k) (reduce-pi/2 x)
    (case (mod k 4)
      (0 (dcos-kernel r)) (1 (%d- 0d0 (dsin-kernel r)))
      (2 (%d- 0d0 (dcos-kernel r))) (t (dsin-kernel r)))))

(defun datan (x)
  "Approximate arctangent in double precision by reducing X before evaluating an alternating series."
  (cond ((%d< x 0d0) (%d- 0d0 (datan (%d- 0d0 x))))
        ((%d< 1d0 x) (%d- +pi/2+ (datan (%d/ 1d0 x))))
        ((%d< 0.2679491924311227d0 x)
         (let ((sqrt3 1.7320508075688772d0))
           (%d+ 0.5235987755982988d0 (datan (%d/ (%d- (%d* x sqrt3) 1d0) (%d+ sqrt3 x))))))
        (t (let ((x2 (%d* x x)) (power x) (sum 0d0))
             (do ((k 1 (+ k 2)) (sign 1 (- sign))) ((> k 45) sum)
               (setq sum (if (> sign 0) (%d+ sum (%d/ power (%fixnum-to-double k))) (%d- sum (%d/ power (%fixnum-to-double k)))))
               (setq power (%d* power x2)))))))

(defun datan2 (y x)
  "Return the angle of the point (X,Y) in radians, using the signs of both coordinates to select the quadrant."
  (cond ((%d< 0d0 x) (datan (%d/ y x)))
        ((%d< x 0d0) (if (float-fields y)
                         (%d- (datan (%d/ y x)) 3.141592653589793d0)
                         (%d+ (datan (%d/ y x)) 3.141592653589793d0)))
        ((%d< 0d0 y) +pi/2+)
        ((%d< y 0d0) (%d- 0d0 +pi/2+))
        ((float-fields x) (if (float-fields y) -3.141592653589793d0 3.141592653589793d0))
        (t y)))

(defmacro with-real-result ((var x) &body body)
  "Bind VAR to X as a double, then convert the result of BODY to single precision unless X was double."
  ;; BODY computes a double from the double VAR; the result has X's float format
  `(let ((,var (as-double ,x))) (float-like (progn ,@body) (result-float ,x))))

(defun exp (z)
  "Compute e raised to Z, using the imaginary part as the angle for complex inputs."
  (if (complexp z)
      (let ((m (exp (realpart z))) (a (imagpart z)))
        (complex (* m (cos a)) (* m (sin a))))
      (let ((r (with-real-result (x z) (dexp x))))
        (when (and (float-infinity? r) (or (rationalp z) (float-finite? z)))
          (error 'floating-point-overflow :operation 'exp :operands (list z)))
        r)))

(defun log (z &optional (base nil base-p))
  "Return the natural logarithm of Z or its logarithm to BASE, using complex values for negative arguments."
  (if base-p
      (cond ((zerop base) (if (zerop z) 0 (float 0 (result-float z))))
            ;; a double on either side computes both logs in double precision
            ((or (double? z) (double? base)
                 (and (complexp z) (double? (realpart z))) (and (complexp base) (double? (realpart base))))
             (/ (log (if (rationalp z) (to-double z) z)) (log (if (rationalp base) (to-double base) base))))
            (t (/ (log z) (log base))))
      (cond ((complexp z) (complex (log (abs z)) (phase z)))
            ((zerop z) (error 'division-by-zero :operation 'log :operands (list z)))
            ((minusp z) (complex (log (- z)) (float pi (result-float z))))
            ((and (rationalp z) (> (integer-length (numerator z)) 1000))
             ;; past the double range: log(n/d) = log n - log d by scaling
             (let* ((n (numerator z)) (d (denominator z))
                    (sn (max 0 (- (integer-length n) 900))) (sd (max 0 (- (integer-length d) 900))))
               (to-single (%d+ (%d- (dlog (to-double (ash n (- sn)))) (dlog (to-double (ash d (- sd)))))
                                (%d* (%fixnum-to-double (- sn sd)) +ln2+)))))
            (t (with-real-result (x z) (dlog x))))))

(defun sqrt (z)
  "Return a square root of Z, using the positive imaginary root for negative real arguments."
  (cond ((complexp z)
         (if (zerop z)
            z
            ;; sqrt(x+iy) = sqrt((|z|+x)/2) + i sign(y) sqrt((|z|-x)/2), in double precision
            (let* ((x (as-double (realpart z))) (y (as-double (imagpart z)))
                   (r (%dsqrt (%d+ (%d* x x) (%d* y y))))
                   (a (%dsqrt (%d* 0.5d0 (%d+ r (if (%d< x 0d0) (%d- 0d0 x) x)))))
                   (b (%d/ y (%d* 2d0 a)))
                   (prototype (result-float (realpart z))))
              (if (%d< x 0d0)
                  (complex (float-like (if (%d< b 0d0) (%d- 0d0 b) b) prototype) (float-like (if (%d< y 0d0) (%d- 0d0 a) a) prototype))
                  (complex (float-like a prototype) (float-like b prototype))))))
        ((minusp z) (complex (float 0 (result-float z)) (sqrt (- z))))
        (t (with-real-result (x z) (%dsqrt x)))))

(defun sin (z)
  "Compute sine of Z in radians, using hyperbolic functions for the imaginary component."
  (if (complexp z)
      (let ((x (realpart z)) (y (imagpart z)))
        (complex (* (sin x) (cosh y)) (* (cos x) (sinh y))))
      (with-real-result (x z) (dsin x))))

(defun cos (z)
  "Compute cosine of Z in radians, extending to complex arguments with hyperbolic functions."
  (if (complexp z)
      (let ((x (realpart z)) (y (imagpart z)))
        (complex (* (cos x) (cosh y)) (- (* (sin x) (sinh y)))))
      (with-real-result (x z) (dcos x))))

(defun tan (z)
  "Return the tangent of Z in radians as the quotient of sine and cosine."
  (/ (sin z) (cos z)))

(defun atan (y &optional (x nil x-p))
  "Return the arctangent of Y or, with X supplied, the angle of the point (X,Y) in radians."
  (cond ((and x-p (floatp y) (zerop y) (realp x))
         ;; a signed zero Y: zero of Y's sign toward a positive X (or +0.0), else pi of Y's sign
         (let ((prototype (if (or (double? y) (double? x)) 1d0 1.0)))
           (if (or (plusp x) (and (zerop x) (or (rationalp x) (plusp (float-sign x)))))
               (float-sign y (float 0 prototype))
               (float-sign y (float pi prototype)))))
        (x-p
         (let ((prototype (if (or (double? y) (double? x)) 1d0 1.0)))
           (float-like (datan2 (as-double y) (as-double x)) prototype)))
        ((complexp y)
         ;; atan z = (log(1+iz) - log(1-iz)) / 2i
         (let ((iz (* #c(0 1) y)))
           (/ (- (log (+ 1 iz)) (log (- 1 iz))) #c(0 2))))
        (t (with-real-result (v y) (datan v)))))

(defun asin (z)
  "Compute arcsine in radians, using a complex logarithm outside the real interval [-1,1]."
  (cond
    ;; ASIN is odd; with a positive imaginary part the sum below cancels to nothing
    ((and (complexp z) (plusp (imagpart z))) (- (asin (- z))))
    ((or (complexp z) (> (abs z) 1))
      ;; -i log(iz + sqrt(1 - z^2))
      (* #c(0 -1) (log (+ (* #c(0 1) z) (sqrt (- 1 (* z z)))))))
    (t
      (with-real-result (x z) (datan2 x (%dsqrt (%d- 1d0 (%d* x x))))))))

(defun acos (z)
  "Compute arccosine in radians, using pi/2 minus arcsine for complex or out-of-range real arguments."
  (if (or (complexp z) (> (abs z) 1))
      (- (/ (float pi (if (complexp z) (result-float (realpart z)) (result-float z))) 2) (asin z))
      (with-real-result (x z) (datan2 (%dsqrt (%d- 1d0 (%d* x x))) x))))

(defun sinh (z)
  "Compute hyperbolic sine, using a power series for real arguments of magnitude below one."
  (if (and (realp z) (< (abs z) 1))
      (with-real-result (x z)
        (let ((x2 (%d* x x)) (term x) (sum x))
          (do ((i 3 (+ i 2))) ((> i 29) sum)
            (setq term (%d/ (%d* term x2) (%fixnum-to-double (* i (- i 1)))))
            (setq sum (%d+ sum term)))))
      (/ (- (exp z) (exp (- z))) 2)))

(defun cosh (z)
  "Return the hyperbolic cosine of Z as the average of exp(Z) and exp(-Z)."
  (/ (+ (exp z) (exp (- z))) 2))

(defun tanh (z)
  "Compute hyperbolic tangent, returning the floating sign for real arguments of magnitude above 20."
  (cond ((and (realp z) (> (abs z) 20)) (float (signum z) (result-float z)))
        (t (/ (sinh z) (cosh z)))))

(defun asinh (z)
  "Compute inverse hyperbolic sine, using odd symmetry to avoid cancellation for negative real parts."
  ;; ASINH is odd; with a negative real part the sum below cancels
  (if (minusp (realpart z))
      (- (asinh (- z)))
      (log (+ z (sqrt (+ (* z z) 1))))))

(defun acosh (z)
  "Compute inverse hyperbolic cosine via a logarithm and the square roots of Z+1 and Z-1."
  (log (+ z (* (sqrt (+ z 1)) (sqrt (- z 1))))))

(defun atanh (z)
  "Compute inverse hyperbolic tangent from logarithms of expressions involving 1+Z and 1-Z."
  (if (and (realp z) (< (abs z) 1))
      (/ (log (/ (+ 1 z) (- 1 z))) 2)
      (/ (- (log (+ 1 z)) (log (- 1 z))) 2)))

;;; ---- random numbers (a 62-bit xorshift; RANDOM-STATE objects hold the state)

(defstruct (random-state (:conc-name random-state/)
                         (:constructor build-random-state (seed)) (:constructor random-state-from-slots) (:copier nil))
  "Mutable seed of the pseudorandom sequence advanced by RANDOM."
  seed)

(defvar *random-state* (build-random-state 88172645463325252)
  "Default mutable xorshift state advanced by RANDOM when no explicit state is supplied.")

(defun make-random-state (&optional state)
  "Copy STATE or the default state for NIL. T creates a new state seeded from the strong generator."
  (cond ((null state) (build-random-state (random-state/seed *random-state*)))
        ((eq state t) (build-random-state (+ 1 (logand (random-seed-clock) 4611686018427387903))))
        ((random-state-p state) (build-random-state (random-state/seed state)))
        (t (error 'type-error :datum state :expected-type '(or random-state null (eql t))))))

(defun random-seed-clock ()
  "Return a seed for a fresh random state: 62 random bits from the strong generator of random.lisp
once it is loaded, else a fixed placeholder."
  (if (fboundp (quote secure-random-bits)) (funcall (quote secure-random-bits) 62) 12345))

(defun next-random (state)
  "Advance STATE by one xorshift step and return the updated seed."
  (let ((x (random-state/seed state)))
    (setq x (logxor x (logand (ash x 13) 4611686018427387903)))
    (setq x (logxor x (ash x -7)))
    (setq x (logxor x (logand (ash x 17) 4611686018427387903)))
    (setf (random-state/seed state) x)
    x))

(defun random (limit &optional (state *random-state*))
  "Advance STATE to generate an integer modulo positive LIMIT or a scaled fraction in the float format of LIMIT."
  (cond ((and (integerp limit) (plusp limit))
         (let ((bits (integer-length limit)) (acc 0) (have 0))
           (do () ((>= have (+ bits 8)) (mod acc limit))
             (setq acc (+ (ash acc 60) (logand (next-random state) 1152921504606846975)) have (+ have 60)))))
        ((and (floatp limit) (plusp limit))
         (* limit (float-like (/ (random 9007199254740992 state) 9007199254740992) limit)))
        (t (error 'type-error :datum limit :expected-type '(or (integer 1) (float (0)))))))
