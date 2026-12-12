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

(defun %double-p (x) (%widetag-is x #.(djos-constants:widetag :double-float)))
(defun floatp (x) (or (%single-float-p x) (%double-p x)))
(defun complexp (x) (%widetag-is x #.(djos-constants:widetag :complex)))

(defun %make-double-from-halves (hi lo)
  (let ((d (%make-object #.(djos-constants:widetag :double-float) 2)))
    (%object-set d 0 hi)
    (%object-set d 1 lo)
    d))

;;; ---- IEEE fields: (values negative biased-exponent mantissa)

(defun %float-fields (x)
  (if (%double-p x)
      (let ((hi (%object-ref x 0)) (lo (%object-ref x 1)))
        (values (>= hi 2147483648)
                (logand (%fx-ash hi -20) 2047)
                (+ (%fx-ash (logand hi 1048575) 32) lo)))
      (let ((bits (%single-bits x)))
        (values (>= bits 2147483648)
                (logand (%fx-ash bits -23) 255)
                (logand bits 8388607)))))

(defun %make-float-from-fields (double negative biased mantissa)
  (if double
      (%make-double-from-halves (+ (if negative 2147483648 0) (%fx-ash biased 20) (%fx-ash mantissa -32))
                                (logand mantissa 4294967295))
      (%make-single (+ (if negative 2147483648 0) (%fx-ash biased 23) mantissa))))

(defun %float-max-biased (x) (if (%double-p x) 2047 255))

(defun float-infinity-p (x)
  (and (floatp x)
       (multiple-value-bind (negative biased mantissa) (%float-fields x)
         (declare (ignore negative))
         (and (= biased (%float-max-biased x)) (= mantissa 0)))))

(defun float-nan-p (x)
  (and (floatp x)
       (multiple-value-bind (negative biased mantissa) (%float-fields x)
         (declare (ignore negative))
         (and (= biased (%float-max-biased x)) (/= mantissa 0)))))

(defun %float-finite-p (x)
  (multiple-value-bind (negative biased) (%float-fields x)
    (declare (ignore negative))
    (/= biased (%float-max-biased x))))

;;; ---- exact conversion from rationals, correctly rounded (round half to even)

(defun %rational-to-float (q double)
  (let ((precision (if double 53 24))
        (minimum-exponent (if double -1074 -149))
        (offset (if double 1075 150))
        (max-biased (if double 2047 255)))
    (if (eql q 0)
        (%make-float-from-fields double nil 0 0)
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
                          (%make-float-from-fields double negative 0 m)
                          (let ((biased (+ e offset)))
                            (if (>= biased max-biased)
                                (error 'floating-point-overflow :operation 'float :operands (list q))
                                (%make-float-from-fields double negative biased (- m (ash limit -1)))))))))))))))

(defun %to-double (x)
  (cond ((%double-p x) x)
        ((%single-float-p x) (%single-to-double x))
        ((and (%fixnump x) (< (abs x) 9007199254740992)) (%fixnum-to-double x))
        ((rationalp x) (%rational-to-float x t))
        (t (error 'type-error :datum x :expected-type 'real))))

(defun %to-single (x)
  (cond ((%single-float-p x) x)
        ((%double-p x) (%double-to-single x))
        ((and (%fixnump x) (< (abs x) 16777216)) (%double-to-single (%fixnum-to-double x)))
        ((rationalp x) (%rational-to-float x nil))
        (t (error 'type-error :datum x :expected-type 'real))))

(defun float (number &optional (prototype nil prototype-p))
  (cond (prototype-p
         (cond ((%double-p prototype) (%to-double number))
               ((%single-float-p prototype) (%to-single number))
               (t (error 'type-error :datum prototype :expected-type 'float))))
        ((floatp number) number)
        (t (%to-single number))))

(defun %float-like (x prototype) (if (%double-p prototype) (%to-double x) (%to-single x)))

;;; ---- decoding

(defun integer-decode-float (x)
  (unless (floatp x) (error 'type-error :datum x :expected-type 'float))
  (multiple-value-bind (negative biased mantissa) (%float-fields x)
    (let ((double (%double-p x)) (sign (if negative -1 1)))
      (cond ((= biased (%float-max-biased x)) (error 'arithmetic-error :operation 'integer-decode-float :operands (list x)))
            ((= biased 0)
             (if (= mantissa 0)
                 (values 0 0 sign)
                 (values mantissa (if double -1074 -149) sign)))
            (t (values (+ mantissa (if double 4503599627370496 8388608))
                       (- biased (if double 1075 150))
                       sign))))))

(defun rational (x)
  (cond ((rationalp x) x)
        ((floatp x)
         (multiple-value-bind (m e sign) (integer-decode-float x)
           (if (>= e 0) (* sign m (ash 1 e)) (/ (* sign m) (ash 1 (- e))))))
        (t (error 'type-error :datum x :expected-type 'real))))

(defun %simplest-rational (lo hi)
  ;; the rational with the smallest denominator in [LO, HI], 0 < LO <= HI
  (let ((fl (floor lo)))
    (cond ((= fl lo) fl)
          ((< fl (floor hi)) (+ fl 1))
          (t (+ fl (/ 1 (%simplest-rational (/ 1 (- hi fl)) (/ 1 (- lo fl)))))))))

(defun rationalize (x)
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
                      (lowest (and (= m (ash 1 (- (float-digits x) 1))) (> e (if (%double-p x) -1074 -149))))
                      (below (if lowest (/ ulp 4) (/ ulp 2)))
                      (above (/ ulp 2))
                      (shrink (if (oddp m) (/ ulp (ash 1 20)) 0)))
                 (* sign (%simplest-rational (+ (- v below) shrink) (- (+ v above) shrink))))))))
        (t (error 'type-error :datum x :expected-type 'real))))

(defun float-radix (x) (unless (floatp x) (error 'type-error :datum x :expected-type 'float)) 2)
(defun float-digits (x) (unless (floatp x) (error 'type-error :datum x :expected-type 'float)) (if (%double-p x) 53 24))
(defun float-precision (x)
  (multiple-value-bind (m) (integer-decode-float x)
    (if (= m 0) 0 (integer-length m))))

(defun float-sign (x &optional (y (float 1 x) y-p))
  (declare (ignore y-p))
  (let ((negative (%float-fields x)) (magnitude (abs y)))
    (if negative (%float-negate magnitude) magnitude)))

(defun decode-float (x)
  (multiple-value-bind (m e sign) (integer-decode-float x)
    (if (= m 0)
        (values (float 0 x) 0 (float-sign x))
        (let ((len (integer-length m)))
          (values (%float-like (/ m (ash 1 len)) x) (+ e len) (float sign x))))))

(defun scale-float (x k)
  (cond ((or (float-infinity-p x) (float-nan-p x) (zerop x)) x)
        (t (%float-like (* (rational x) (expt 2 k)) x))))

(defun %float-negate (x)
  (multiple-value-bind (negative biased mantissa) (%float-fields x)
    (%make-float-from-fields (%double-p x) (not negative) biased mantissa)))

(defun %float-abs (x)
  (multiple-value-bind (negative biased mantissa) (%float-fields x)
    (declare (ignore negative))
    (%make-float-from-fields (%double-p x) nil biased mantissa)))

;;; ---- arithmetic and comparison (called from the generic operations in numbers.lisp)

(defun %float-op (op a b)
  (let* ((double (or (%double-p a) (%double-p b)))
         (x (if double (%to-double a) (%single-to-double (%to-single a))))
         (y (if double (%to-double b) (%single-to-double (%to-single b)))))
    (when (and (= op 3) (%d= y 0d0))
      (error 'division-by-zero :operation '/ :operands (list a b)))
    ;; computed in doubles: a single result can overflow only when narrowed
    (let* ((r (case op (0 (%d+ x y)) (1 (%d- x y)) (2 (%d* x y)) (t (%d/ x y))))
           (result (if double r (%double-to-single r))))
      (when (and (float-infinity-p result) (%float-finite-p x) (%float-finite-p y))
        (error 'floating-point-overflow :operation (svref #(+ - * /) op) :operands (list a b)))
      result)))

(defun %float-compare (a b)
  (if (and (floatp a) (floatp b))
      (let ((x (%to-double a)) (y (%to-double b)))
        (cond ((%d< x y) -1) ((%d= x y) 0) (t 1)))
      (cond ((and (floatp a) (not (%float-finite-p a))) (if (%float-fields a) -1 1))
            ((and (floatp b) (not (%float-finite-p b))) (if (%float-fields b) 1 -1))
            (t (%real-compare (rational a) (rational b))))))

(defun %float-truncate (number divisor)
  (let ((prototype (if (or (%double-p number) (%double-p divisor)) 1d0 1.0)))
    (when (zerop divisor) (error 'division-by-zero :operation 'truncate :operands (list number divisor)))
    (let* ((n (rational number)) (d (rational divisor))
           (q (truncate (/ n d))))
      (values q (%float-like (- n (* q d)) prototype)))))

;;; ---- constants

(defconstant most-positive-double-float 1.7976931348623157d308)
(defconstant most-negative-double-float -1.7976931348623157d308)
(defconstant least-positive-double-float 4.9406564584124654d-324)
(defconstant least-negative-double-float -4.9406564584124654d-324)
(defconstant least-positive-normalized-double-float 2.2250738585072014d-308)
(defconstant least-negative-normalized-double-float -2.2250738585072014d-308)
(defconstant double-float-epsilon 1.1102230246251568d-16)
(defconstant double-float-negative-epsilon 5.551115123125784d-17)
(defconstant most-positive-single-float 3.4028235e38)
(defconstant most-negative-single-float -3.4028235e38)
(defconstant least-positive-single-float 1.4012985e-45)
(defconstant least-negative-single-float -1.4012985e-45)
(defconstant least-positive-normalized-single-float 1.1754944e-38)
(defconstant least-negative-normalized-single-float -1.1754944e-38)
(defconstant single-float-epsilon 5.960465e-8)
(defconstant single-float-negative-epsilon 2.9802326e-8)
(defconstant most-positive-short-float 3.4028235e38)
(defconstant most-negative-short-float -3.4028235e38)
(defconstant least-positive-short-float 1.4012985e-45)
(defconstant least-negative-short-float -1.4012985e-45)
(defconstant least-positive-normalized-short-float 1.1754944e-38)
(defconstant least-negative-normalized-short-float -1.1754944e-38)
(defconstant short-float-epsilon 5.960465e-8)
(defconstant short-float-negative-epsilon 2.9802326e-8)
(defconstant most-positive-long-float 1.7976931348623157d308)
(defconstant most-negative-long-float -1.7976931348623157d308)
(defconstant least-positive-long-float 4.9406564584124654d-324)
(defconstant least-negative-long-float -4.9406564584124654d-324)
(defconstant least-positive-normalized-long-float 2.2250738585072014d-308)
(defconstant least-negative-normalized-long-float -2.2250738585072014d-308)
(defconstant long-float-epsilon 1.1102230246251568d-16)
(defconstant long-float-negative-epsilon 5.551115123125784d-17)
(defconstant pi 3.141592653589793d0)

;;; ---- complexes

(defun complex (realpart &optional (imagpart 0))
  (unless (realp realpart) (error 'type-error :datum realpart :expected-type 'real))
  (unless (realp imagpart) (error 'type-error :datum imagpart :expected-type 'real))
  (cond ((and (rationalp realpart) (eql imagpart 0)) realpart)
        (t (let ((c (%make-object #.(djos-constants:widetag :complex) 2)))
             (if (or (floatp realpart) (floatp imagpart))
                 (let ((prototype (if (or (%double-p realpart) (%double-p imagpart)) 1d0 1.0)))
                   (%object-set c 0 (%float-like realpart prototype))
                   (%object-set c 1 (%float-like imagpart prototype)))
                 (progn (%object-set c 0 realpart) (%object-set c 1 imagpart)))
             c))))

(defun realpart (z)
  (cond ((complexp z) (%object-ref z 0))
        ((realp z) z)
        (t (error 'type-error :datum z :expected-type 'number))))

(defun imagpart (z)
  (cond ((complexp z) (%object-ref z 1))
        ((floatp z) (* 0 z))
        ((realp z) 0)
        (t (error 'type-error :datum z :expected-type 'number))))

(defun conjugate (z) (if (complexp z) (complex (realpart z) (- (imagpart z))) z))

(defun %complex-op (op a b)
  (let ((ar (realpart a)) (ai (imagpart a)) (br (realpart b)) (bi (imagpart b)))
    (case op
      (+ (complex (+ ar br) (+ ai bi)))
      (- (complex (- ar br) (- ai bi)))
      (* (complex (- (* ar br) (* ai bi)) (+ (* ar bi) (* ai br))))
      (t (let ((d (+ (* br br) (* bi bi))))
           (complex (/ (+ (* ar br) (* ai bi)) d) (/ (- (* ai br) (* ar bi)) d)))))))

(defun %complex-abs (z)
  (let ((x (abs (realpart z))) (y (abs (imagpart z))))
    (when (< x y) (psetq x y y x))
    (if (zerop x)
        (float x (realpart z))
        (let ((r (/ y x))) (* x (sqrt (+ 1 (* r r))))))))

(defun phase (z) (if (complexp z) (atan (imagpart z) (realpart z)) (if (minusp z) (if (floatp z) (float pi z) (%to-single pi)) (float 0 (if (floatp z) z 1.0)))))
(defun cis (x) (complex (cos x) (sin x)))

;;; ---- transcendental functions, in double precision

(defconstant +ln2-hi+ 0.6931471803691238d0)
(defconstant +ln2-lo+ 1.9082149292705877d-10)
(defconstant +ln2+ 0.6931471805599453d0)
(defconstant +pi/2+ 1.5707963267948966d0)
(defconstant +pi/2-hi+ 1.5707963267341256d0)
(defconstant +pi/2-lo+ 6.077100506506192d-11)
(defconstant +pi/2-lo2+ 2.0222662487959506d-21)
(defconstant +rational-pi+ 314159265358979323846264338327950288419716939937510582097494459230781640628620899/100000000000000000000000000000000000000000000000000000000000000000000000000000000)

(defun %result-float (x) (if (%double-p x) 1d0 1.0))

(defun %d (x) (%to-double x))

(defun %series (x terms)
  ;; sum of TERMS[i] * x^i by Horner's rule, TERMS a list of double coefficients
  (let ((acc 0d0))
    (dolist (c (reverse terms) acc) (setq acc (%d+ (%d* acc x) c)))))

(defconstant +ln2-fixed+ 235865763225513294137944142764154484399) ; ln 2 * 2^128

(defun %dexp (x)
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
             (%rational-to-float (* sum (expt 2 (- k 128))) t)))))

(defun %dlog (x)
  ;; x > 0, finite
  (multiple-value-bind (m e) (integer-decode-float x)
    (let* ((len (integer-length m))
           (exponent (+ e len))
           (f (%rational-to-float (/ m (ash 1 len)) t)))  ; f in [1/2, 1)
      (when (%d< f 0.7071067811865476d0) (setq f (%d* f 2d0) exponent (- exponent 1)))
      (let* ((s (%d/ (%d- f 1d0) (%d+ f 1d0)))
             (s2 (%d* s s))
             (sum 0d0) (power s))
        (do ((k 1 (+ k 2))) ((> k 41))
          (setq sum (%d+ sum (%d/ power (%fixnum-to-double k))))
          (setq power (%d* power s2)))
        (%d+ (%d* (%fixnum-to-double exponent) +ln2-hi+)
             (%d+ (%d* (%fixnum-to-double exponent) +ln2-lo+) (%d* 2d0 sum)))))))

(defun %reduce-pi/2 (x)
  ;; (values r k): x = r + k*pi/2 with |r| <= pi/4 (roughly)
  (if (%d< (%float-abs x) 1d6)
      (let* ((k (round (rational (%d/ x +pi/2+))))
             (kd (%fixnum-to-double k)))
        (values (%d- (%d- (%d- x (%d* kd +pi/2-hi+)) (%d* kd +pi/2-lo+)) (%d* kd +pi/2-lo2+)) k))
      (let* ((q (rational x)) (half-pi (/ +rational-pi+ 2))
             (k (round q half-pi)))
        (values (%to-double (- q (* k half-pi))) k))))

(defun %dsin-kernel (r)
  (let ((r2 (%d* r r)) (term r) (sum r))
    (do ((i 3 (+ i 2))) ((> i 27) sum)
      (setq term (%d/ (%d- 0d0 (%d* term r2)) (%fixnum-to-double (* i (- i 1)))))
      (setq sum (%d+ sum term)))))

(defun %dcos-kernel (r)
  (let ((r2 (%d* r r)) (term 1d0) (sum 1d0))
    (do ((i 2 (+ i 2))) ((> i 28) sum)
      (setq term (%d/ (%d- 0d0 (%d* term r2)) (%fixnum-to-double (* i (- i 1)))))
      (setq sum (%d+ sum term)))))

(defun %dsin (x)
  (multiple-value-bind (r k) (%reduce-pi/2 x)
    (case (mod k 4)
      (0 (%dsin-kernel r)) (1 (%dcos-kernel r))
      (2 (%d- 0d0 (%dsin-kernel r))) (t (%d- 0d0 (%dcos-kernel r))))))

(defun %dcos (x)
  (multiple-value-bind (r k) (%reduce-pi/2 x)
    (case (mod k 4)
      (0 (%dcos-kernel r)) (1 (%d- 0d0 (%dsin-kernel r)))
      (2 (%d- 0d0 (%dcos-kernel r))) (t (%dsin-kernel r)))))

(defun %datan (x)
  (cond ((%d< x 0d0) (%d- 0d0 (%datan (%d- 0d0 x))))
        ((%d< 1d0 x) (%d- +pi/2+ (%datan (%d/ 1d0 x))))
        ((%d< 0.2679491924311227d0 x)
         (let ((sqrt3 1.7320508075688772d0))
           (%d+ 0.5235987755982988d0 (%datan (%d/ (%d- (%d* x sqrt3) 1d0) (%d+ sqrt3 x))))))
        (t (let ((x2 (%d* x x)) (power x) (sum 0d0))
             (do ((k 1 (+ k 2)) (sign 1 (- sign))) ((> k 45) sum)
               (setq sum (if (> sign 0) (%d+ sum (%d/ power (%fixnum-to-double k))) (%d- sum (%d/ power (%fixnum-to-double k)))))
               (setq power (%d* power x2)))))))

(defun %datan2 (y x)
  (cond ((%d< 0d0 x) (%datan (%d/ y x)))
        ((%d< x 0d0) (if (%float-fields y)
                         (%d- (%datan (%d/ y x)) 3.141592653589793d0)
                         (%d+ (%datan (%d/ y x)) 3.141592653589793d0)))
        ((%d< 0d0 y) +pi/2+)
        ((%d< y 0d0) (%d- 0d0 +pi/2+))
        ((%float-fields x) (if (%float-fields y) -3.141592653589793d0 3.141592653589793d0))
        (t y)))

(defmacro %with-real-result ((var x) &body body)
  ;; BODY computes a double from the double VAR; the result has X's float format
  `(let ((,var (%d ,x))) (%float-like (progn ,@body) (%result-float ,x))))

(defun exp (z)
  (if (complexp z)
      (let ((m (exp (realpart z))) (a (imagpart z)))
        (complex (* m (cos a)) (* m (sin a))))
      (let ((r (%with-real-result (x z) (%dexp x))))
        (when (and (float-infinity-p r) (or (rationalp z) (%float-finite-p z)))
          (error 'floating-point-overflow :operation 'exp :operands (list z)))
        r)))

(defun log (z &optional (base nil base-p))
  (if base-p
      (cond ((zerop base) (if (zerop z) 0 (float 0 (%result-float z))))
            ;; a double on either side computes both logs in double precision
            ((or (%double-p z) (%double-p base)
                 (and (complexp z) (%double-p (realpart z))) (and (complexp base) (%double-p (realpart base))))
             (/ (log (if (rationalp z) (%to-double z) z)) (log (if (rationalp base) (%to-double base) base))))
            (t (/ (log z) (log base))))
      (cond ((complexp z) (complex (log (abs z)) (phase z)))
            ((zerop z) (error 'division-by-zero :operation 'log :operands (list z)))
            ((minusp z) (complex (log (- z)) (float pi (%result-float z))))
            ((and (rationalp z) (> (integer-length (numerator z)) 1000))
             ;; past the double range: log(n/d) = log n - log d by scaling
             (let* ((n (numerator z)) (d (denominator z))
                    (sn (max 0 (- (integer-length n) 900))) (sd (max 0 (- (integer-length d) 900))))
               (%to-single (%d+ (%d- (%dlog (%to-double (ash n (- sn)))) (%dlog (%to-double (ash d (- sd)))))
                                (%d* (%fixnum-to-double (- sn sd)) +ln2+)))))
            (t (%with-real-result (x z) (%dlog x))))))

(defun sqrt (z)
  (cond ((complexp z)
         (if (zerop z)
            z
            ;; sqrt(x+iy) = sqrt((|z|+x)/2) + i sign(y) sqrt((|z|-x)/2), in double precision
            (let* ((x (%d (realpart z))) (y (%d (imagpart z)))
                   (r (%dsqrt (%d+ (%d* x x) (%d* y y))))
                   (a (%dsqrt (%d* 0.5d0 (%d+ r (if (%d< x 0d0) (%d- 0d0 x) x)))))
                   (b (%d/ y (%d* 2d0 a)))
                   (prototype (%result-float (realpart z))))
              (if (%d< x 0d0)
                  (complex (%float-like (if (%d< b 0d0) (%d- 0d0 b) b) prototype) (%float-like (if (%d< y 0d0) (%d- 0d0 a) a) prototype))
                  (complex (%float-like a prototype) (%float-like b prototype))))))
        ((minusp z) (complex (float 0 (%result-float z)) (sqrt (- z))))
        (t (%with-real-result (x z) (%dsqrt x)))))

(defun sin (z)
  (if (complexp z)
      (let ((x (realpart z)) (y (imagpart z)))
        (complex (* (sin x) (cosh y)) (* (cos x) (sinh y))))
      (%with-real-result (x z) (%dsin x))))

(defun cos (z)
  (if (complexp z)
      (let ((x (realpart z)) (y (imagpart z)))
        (complex (* (cos x) (cosh y)) (- (* (sin x) (sinh y)))))
      (%with-real-result (x z) (%dcos x))))

(defun tan (z) (/ (sin z) (cos z)))

(defun atan (y &optional (x nil x-p))
  (cond ((and x-p (floatp y) (zerop y) (realp x))
         ;; a signed zero Y: zero of Y's sign toward a positive X (or +0.0), else pi of Y's sign
         (let ((prototype (if (or (%double-p y) (%double-p x)) 1d0 1.0)))
           (if (or (plusp x) (and (zerop x) (or (rationalp x) (plusp (float-sign x)))))
               (float-sign y (float 0 prototype))
               (float-sign y (float pi prototype)))))
        (x-p
         (let ((prototype (if (or (%double-p y) (%double-p x)) 1d0 1.0)))
           (%float-like (%datan2 (%d y) (%d x)) prototype)))
        ((complexp y)
         ;; atan z = (log(1+iz) - log(1-iz)) / 2i
         (let ((iz (* #c(0 1) y)))
           (/ (- (log (+ 1 iz)) (log (- 1 iz))) #c(0 2))))
        (t (%with-real-result (v y) (%datan v)))))

(defun asin (z)
  (cond
    ;; ASIN is odd; with a positive imaginary part the sum below cancels to nothing
    ((and (complexp z) (plusp (imagpart z))) (- (asin (- z))))
    ((or (complexp z) (> (abs z) 1))
      ;; -i log(iz + sqrt(1 - z^2))
      (* #c(0 -1) (log (+ (* #c(0 1) z) (sqrt (- 1 (* z z)))))))
    (t
      (%with-real-result (x z) (%datan2 x (%dsqrt (%d- 1d0 (%d* x x))))))))

(defun acos (z)
  (if (or (complexp z) (> (abs z) 1))
      (- (/ (float pi (if (complexp z) (%result-float (realpart z)) (%result-float z))) 2) (asin z))
      (%with-real-result (x z) (%datan2 (%dsqrt (%d- 1d0 (%d* x x))) x))))

(defun sinh (z)
  (if (and (realp z) (< (abs z) 1))
      (%with-real-result (x z)
        (let ((x2 (%d* x x)) (term x) (sum x))
          (do ((i 3 (+ i 2))) ((> i 29) sum)
            (setq term (%d/ (%d* term x2) (%fixnum-to-double (* i (- i 1)))))
            (setq sum (%d+ sum term)))))
      (/ (- (exp z) (exp (- z))) 2)))

(defun cosh (z) (/ (+ (exp z) (exp (- z))) 2))

(defun tanh (z)
  (cond ((and (realp z) (> (abs z) 20)) (float (signum z) (%result-float z)))
        (t (/ (sinh z) (cosh z)))))

(defun asinh (z)
  ;; ASINH is odd; with a negative real part the sum below cancels
  (if (minusp (realpart z))
      (- (asinh (- z)))
      (log (+ z (sqrt (+ (* z z) 1))))))

(defun acosh (z) (log (+ z (* (sqrt (+ z 1)) (sqrt (- z 1))))))

(defun atanh (z)
  (if (and (realp z) (< (abs z) 1))
      (/ (log (/ (+ 1 z) (- 1 z))) 2)
      (/ (- (log (+ 1 z)) (log (- 1 z))) 2)))

;;; ---- random numbers (a 62-bit xorshift; RANDOM-STATE objects hold the state)

(defstruct (random-state (:constructor %make-random-state (seed)) (:constructor %random-state-from-slots) (:copier nil)) seed)

(defvar *random-state* (%make-random-state 88172645463325252))

(defun make-random-state (&optional state)
  (cond ((null state) (%make-random-state (random-state-seed *random-state*)))
        ((eq state t) (%make-random-state (+ 1 (logand (%clock) 4611686018427387903))))
        ((random-state-p state) (%make-random-state (random-state-seed state)))
        (t (error 'type-error :datum state :expected-type '(or random-state null (eql t))))))

(defun %clock () 12345)

(defun %next-random (state)
  (let ((x (random-state-seed state)))
    (setq x (logxor x (logand (ash x 13) 4611686018427387903)))
    (setq x (logxor x (ash x -7)))
    (setq x (logxor x (logand (ash x 17) 4611686018427387903)))
    (setf (random-state-seed state) x)
    x))

(defun random (limit &optional (state *random-state*))
  (cond ((and (integerp limit) (plusp limit))
         (let ((bits (integer-length limit)) (acc 0) (have 0))
           (do () ((>= have (+ bits 8)) (mod acc limit))
             (setq acc (+ (ash acc 60) (logand (%next-random state) 1152921504606846975)) have (+ have 60)))))
        ((and (floatp limit) (plusp limit))
         (* limit (%float-like (/ (random 9007199254740992 state) 9007199254740992) limit)))
        (t (error 'type-error :datum limit :expected-type '(or (integer 1) (float (0)))))))
