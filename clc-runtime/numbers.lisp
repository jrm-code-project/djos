;;; -*- mode: lisp; -*-
;;; Numbers (CLHS 12), first stage: integers (fixnums and bignums) and ratios.
;;;
;;; A bignum is an other-pointer object with the BIGNUM widetag whose elements are the sign (1 or
;;; -1) and then the magnitude's digits, base 2^30, least significant first, as fixnums (the
;;; collector scans every word of such an object, so digits must look like fixnums).  It is
;;; normalised: no leading zero digit, and never a value a fixnum can hold.  A ratio has the RATIO
;;; widetag and two elements, numerator and denominator (> 1, coprime).  Internally a magnitude is a
;;; simple-vector of digits ("mag").

(in-package "DJOS-SYSTEM")

(defconstant most-positive-fixnum 4611686018427387903
  "Largest integer representable directly in a tagged fixnum without allocating a bignum.")
(defconstant most-negative-fixnum -4611686018427387904
  "Smallest signed integer representable directly in a tagged fixnum.")
(defconstant +digit-bits+ 30
  "Number of value bits in one bignum digit, leaving room for products and carries.")
(defconstant +digit-base+ 1073741824
  "Radix of the bignum magnitude; a carry to the next digit represents this factor.")
(defconstant +digit-mask+ 1073741823
  "Mask extracting the low bignum digit from a partial result.")

;; At compile time only: PROCLAIM (eval.lisp) does not exist yet when this file loads.
(eval-when (:compile-toplevel) (proclaim '(inline bignum? integerp ratio? complexp integer-sign digit-count)))
(defun bignum? (x)
  "Test whether X is a boxed integer outside the fixnum range."
  (widetag-is x #.(djos-constants:widetag :bignum)))
(defun ratio? (x)
  "Recognize a boxed ratio, excluding integers."
  (widetag-is x #.(djos-constants:widetag :ratio)))
(defun integerp (x)
  "Recognize both immediate fixnums and boxed bignums."
  (or (fixnum? x) (bignum? x)))
(defun rationalp (x)
  "Test whether X is an integer or a ratio."
  (or (integerp x) (ratio? x)))
(defun complexp (x)
  "Test whether X is a complex object with real and imaginary components."
  (widetag-is x #.(djos-constants:widetag :complex)))
(defun realp (x)
  "Test whether X is rational or floating-point, excluding complex objects."
  (or (rationalp x) (floatp x)))
(defun numberp (x)
  "Recognize the real and complex values of the numeric tower."
  (numberp x))

;;; ---- magnitudes

(defun mag-length (m)
  "Count significant base-2^30 digits of M, ignoring leading zeros."
  (let ((n (%vector-length m)))
    (do () ((or (= n 0) (/= (svref m (- n 1)) 0)) n) (setq n (- n 1)))))

(defun fixnum-mag (n)
  "Split the magnitude of fixnum N into three low-first digits, handling MOST-NEGATIVE-FIXNUM specially."
  (let ((m (%make-vector 3)) (a (if (or (>= n 0) (eq n most-negative-fixnum)) n (- 0 n))))
    (if (< a 0)
        ;; most-negative-fixnum, whose negation is no fixnum (generic - would come back here):
        ;; its magnitude is 2^62
        (progn (%svset m 0 0) (%svset m 1 0) (%svset m 2 4))
        (progn (%svset m 0 (logand a +digit-mask+))
               (%svset m 1 (logand (%fx-ash a -30) +digit-mask+))
               (%svset m 2 (%fx-ash a -60))))
    m))

(defun integer-mag (x)
  "Copy the unsigned magnitude of integer X into a low-first vector of 30-bit digits."
  (if (fixnum? x)
      (fixnum-mag x)
      (let* ((n (- (%object-length x) 1)) (m (%make-vector n)))
        (dotimes (i n m) (%svset m i (%object-ref x (+ i 1)))))))

(defun integer-sign (x)
  "Return -1 for negative X and 1 otherwise, including for zero."
  (if (fixnum? x) (if (< x 0) -1 1) (%object-ref x 0)))

(defun make-integer (mag sign)
  "The normalised integer of sign SIGN and magnitude MAG."
  (let ((n (mag-length mag)))
    (cond ((= n 0) 0)
          ((and (<= n 2) t)
           (let ((v (+ (svref mag 0) (if (= n 2) (%fx-ash (svref mag 1) 30) 0))))
             (if (< sign 0) (- 0 v) v)))
          ((and (= n 3) (< (svref mag 2) 4))
           (let ((v (+ (svref mag 0) (%fx-ash (svref mag 1) 30) (%fx-ash (svref mag 2) 60))))
             (if (< sign 0) (- 0 v) v)))
          ((and (= n 3) (= (svref mag 2) 4) (= (svref mag 1) 0) (= (svref mag 0) 0) (< sign 0))
           most-negative-fixnum)
          (t (let ((b (%make-object #.(djos-constants:widetag :bignum) (+ n 1))))
               (setf (%object-ref b 0) sign)
               (dotimes (i n b) (setf (%object-ref b (+ i 1)) (svref mag i))))))))

(defun mag-compare (a b)
  "Compare unsigned magnitudes A and B, returning -1, 0 or 1 for less, equal or greater."
  (let ((na (mag-length a)) (nb (mag-length b)))
    (cond ((< na nb) -1)
          ((> na nb) 1)
          (t (do ((i (- na 1) (- i 1))) ((< i 0) 0)
               (let ((x (svref a i)) (y (svref b i)))
                 (cond ((< x y) (return -1)) ((> x y) (return 1)))))))))

(defun mag-add (a b)
  "Add magnitudes A and B into a new vector with room for a final carry."
  (let* ((na (mag-length a)) (nb (mag-length b)) (n (+ (max na nb) 1))
         (r (%make-vector n)) (carry 0))
    (dotimes (i n r)
      (let ((s (+ (if (< i na) (svref a i) 0) (if (< i nb) (svref b i) 0) carry)))
        (%svset r i (logand s +digit-mask+))
        (setq carry (%fx-ash s -30))))))

(defun %mag-sub (a b)
  "Subtract magnitude B from A with borrow, assuming A is at least B."
  ;; |A| >= |B|
  (let* ((na (mag-length a)) (nb (mag-length b)) (r (%make-vector (max na 1))) (borrow 0))
    (dotimes (i na r)
      (let ((d (- (svref a i) (if (< i nb) (svref b i) 0) borrow)))
        (if (< d 0)
            (progn (%svset r i (+ d +digit-base+)) (setq borrow 1))
            (progn (%svset r i d) (setq borrow 0)))))))

(defun mag-mul (a b)
  "Multiply magnitudes by accumulating digit products and carries in a new vector."
  (let* ((na (mag-length a)) (nb (mag-length b)) (r (%make-vector (+ na nb 1))))
    (dotimes (i (+ na nb 1)) (%svset r i 0))
    (dotimes (i na r)
      (let ((carry 0) (x (svref a i)))
        (dotimes (j nb)
          (let ((s (+ (* x (svref b j)) (svref r (+ i j)) carry)))
            (%svset r (+ i j) (logand s +digit-mask+))
            (setq carry (%fx-ash s -30))))
        (let ((k (+ i nb)))
          (do () ((= carry 0))
            (let ((s (+ (svref r k) carry)))
              (%svset r k (logand s +digit-mask+))
              (setq carry (%fx-ash s -30) k (+ k 1)))))))))

(defun mag-div-small (a d)
  "Divide magnitude A by a positive 30-bit digit D; return a quotient vector and a fixnum remainder."
  (let* ((n (mag-length a)) (q (%make-vector (max n 1))) (r 0))
    (do ((i (- n 1) (- i 1))) ((< i 0) (values q r))
      (let ((cur (+ (%fx-ash r 30) (svref a i))))
        (multiple-value-bind (qd rd) (%fx-truncate cur d)
          (%svset q i qd)
          (setq r rd))))))

(defun mag-shift-left (a bits)
  "Shift magnitude A left by 0 to 29 bits, saving the carry in an extra digit."
  ;; A * 2^BITS, 0 <= BITS < 30
  (let* ((n (mag-length a)) (r (%make-vector (+ n 1))) (carry 0))
    (dotimes (i n) (let ((v (+ (%fx-ash (svref a i) bits) carry)))
                     (%svset r i (logand v +digit-mask+)) (setq carry (%fx-ash v -30))))
    (%svset r n carry)
    r))

(defun mag-shift-right (a bits &optional (digits 0))
  "Discard DIGITS low digits of magnitude A, then shift right by another 0 to 29 bits."
  (let* ((n (mag-length a)) (r (%make-vector (max 0 (- n digits)))))
    (let next ((i digits))
      (when (< i n)
        (let ((low (%fx-ash (svref a i) (- bits)))
              (high (if (or (zerop bits) (= (1+ i) n)) 0
                        (logand (%fx-ash (svref a (1+ i)) (- +digit-bits+ bits)) +digit-mask+))))
          (%svset r (- i digits) (logior low high)))
        (next (1+ i))))
    r))

(defun mag-divmod (a b)
  "Quotient and remainder magnitudes of A / B (Knuth, algorithm D)."
  (let ((nb (mag-length b)) (na (mag-length a)))
    (cond ((= nb 0) (error 'division-by-zero :operation 'truncate :operands (list a b)))
          ((< (mag-compare a b) 0) (values (vector 0) a))
          ((= nb 1) (multiple-value-bind (q r) (mag-div-small a (svref b 0)) (values q (vector r))))
          (t
           (let* ((shift (let ((top (svref b (- nb 1))) (s 0))
                           (do () ((>= top 536870912) s) (setq top (%fx-ash top 1) s (+ s 1)))))
                  (v (mag-shift-left b shift))
                  (u (mag-shift-left a shift))
                  (n nb) (m (- na nb))
                  (q (%make-vector (+ m 1)))
                  (vtop (svref v (- n 1))) (vnext (svref v (- n 2))))
             (when (< (%vector-length u) (+ na 1))
               (let ((u2 (%make-vector (+ na 1)))) (dotimes (i (+ na 1)) (%svset u2 i (if (< i (%vector-length u)) (svref u i) 0))) (setq u u2)))
             (do ((j m (- j 1))) ((< j 0))
               (let* ((num (+ (%fx-ash (svref u (+ j n)) 30) (svref u (+ j n -1))))
                      (qhat 0) (rhat 0))
                 (multiple-value-setq (qhat rhat) (%fx-truncate num vtop))
                 (do () ((not (or (>= qhat +digit-base+)
                                  (> (* qhat vnext) (+ (%fx-ash rhat 30) (svref u (+ j n -2)))))))
                   (setq qhat (- qhat 1) rhat (+ rhat vtop))
                   (when (>= rhat +digit-base+) (return)))
                 ;; u[j..j+n] -= qhat * v
                 (let ((borrow 0) (carry 0))
                   (dotimes (i n)
                     (let* ((p (+ (* qhat (svref v i)) carry))
                            (t1 (- (svref u (+ i j)) (logand p +digit-mask+) borrow)))
                       (setq carry (%fx-ash p -30))
                       (if (< t1 0)
                           (progn (%svset u (+ i j) (+ t1 +digit-base+)) (setq borrow 1))
                           (progn (%svset u (+ i j) t1) (setq borrow 0)))))
                   (let ((t1 (- (svref u (+ j n)) carry borrow)))
                     (if (< t1 0)
                         (progn
                           ;; add back
                           (%svset u (+ j n) (+ t1 +digit-base+))
                           (setq qhat (- qhat 1))
                           (let ((c 0))
                             (dotimes (i n)
                               (let ((s (+ (svref u (+ i j)) (svref v i) c)))
                                 (%svset u (+ i j) (logand s +digit-mask+))
                                 (setq c (%fx-ash s -30))))
                             (%svset u (+ j n) (logand (+ (svref u (+ j n)) c) +digit-mask+))))
                         (%svset u (+ j n) t1))))
                 (%svset q j qhat)))
             (values q (mag-shift-right u shift)))))))

;;; ---- integer arithmetic

;;; Sums and products with a bignum are made in place, from the operands' digits to the result's. A digit stays a
;;; fixnum throughout, twice its value, so the products and carries below are twice theirs too.

(defun digit-count (x)
  "The number of digits of the integer X's magnitude, at least one."
  (cond ((not (fixnum? x)) (- (%object-length x) 1))
        ((and (< x #.(ash 1 30)) (> x #.(- (ash 1 30)))) 1)
        ((and (< x #.(ash 1 60)) (> x #.(- (ash 1 60)))) 2)
        (t 3)))

(defmacro %lap-on-digits ((bignum other result &rest more) &rest instructions)
  "Run INSTRUCTIONS with RSI at the digits of BIGNUM, RDI at those of the integer OTHER, a fixnum's being put on the stack,
RBX at those of RESULT, a new bignum, whose sign is set to the product of theirs, and the inputs MORE. RCX and R11 have
the digit counts of OTHER and BIGNUM."
  `(%lap ((:rsi ,bignum) (:rdi ,other) (:rbx ,result) (:rcx (digit-count ,other) :raw) (:r11 (digit-count ,bignum) :raw) ,@more) nil
     (mov :r8d 2)
     (mov :rax :rdi)
     (test :al 1)
     (jne :other-is-bignum)
     (test :rax :rax)
     (jns :positive)
     (xor :eax :eax)
     (sub :rax :rdi)                    ; twice the magnitude: below 2^64 even for the most negative fixnum
     (mov :r8 -2)
     (:label :positive)
     (mov :r9 :rax)
     (shr :r9 60)
     (and :r9d -2)
     (mov :rdx :rax)
     (shr :rdx 30)
     (and :edx #x7FFFFFFE)
     (and :eax #x7FFFFFFE)
     (jmp :spill)
     (:label :other-is-bignum)
     (mov :r8 (@ (+ :rdi 1)))
     (:label :spill)
     (push :r9) (push :rdx) (push :rax)
     (mov :eax :edi)
     (test :al 1)
     (lea :rdi (@ (+ :rdi 9)))
     (jne :digits)
     (mov :rdi :rsp)
     (:label :digits)
     (mov :eax 2)
     (cmp :r8 (@ (+ :rsi 1)))
     (je :same-signs)
     (mov :rax -2)
     (:label :same-signs)
     (mov (@ (+ :rbx 1)) :rax)
     (add :rsi 9)
     (add :rbx 9)
     (xor :r8d :r8d)
     ,@instructions
     (pop :rax) (pop :rax) (pop :rax)))

(defun without-top-digit (n)
  "The new bignum N, whose highest digit is zero, normalised."
  (%lap ((:rcx n)) nil
    (mov :rax (@ (+ :rcx -7)))
    (test :al 2)
    (je :same-size)
    ;; an object's size is even in words, so this one's end becomes an empty simple vector
    (mov :qword (@ (+ :rcx (* :rax 4) -7)) #.(djos-constants:widetag :simple-vector))
    (mov :qword (@ (+ :rcx (* :rax 4) 1)) 0)
    (:label :same-size)
    (sub :qword (@ (+ :rcx -7)) 2))
  n)

(defun bignum-sum (a b)
  "The sum of the bignum A and the integer B, which has the same sign and no more digits."
  (let* ((n (digit-count a))
         ;; without room for a carry if the highest digits show that there is none; a fixnum's third is at most 4
         (room (if (< (+ (%object-ref a n) (cond ((< (digit-count b) n) 0) ((fixnum? b) 4) (t (%object-ref b n)))) +digit-mask+) 0 1))
         (sum (%make-object #.(djos-constants:widetag :bignum) (+ n room 1))))
    (%lap-on-digits (a b sum (:r10 (- 0 room)))
      (sub :r11 :rcx)                   ; the digits only A has
      (:label :both)
      (mov :rax (@ :rsi))
      (add :rax (@ :rdi))
      (add :rax :r8)
      (mov :r8 :rax)
      (and :eax #x7FFFFFFE)
      (mov (@ :rbx) :rax)
      (shr :r8 31)
      (add :r8 :r8)
      (add :rsi 8) (add :rdi 8) (add :rbx 8)
      (sub :rcx 1)
      (jne :both)
      (test :r11 :r11)
      (je :summed)
      (:label :rest)
      (mov :rax (@ :rsi))
      (add :rax :r8)
      (mov :r8 :rax)
      (and :eax #x7FFFFFFE)
      (mov (@ :rbx) :rax)
      (shr :r8 31)
      (add :r8 :r8)
      (add :rsi 8) (add :rbx 8)
      (sub :r11 1)
      (jne :rest)
      (:label :summed)
      (test :r10 :r10)
      (je :no-room)
      (mov (@ :rbx) :r8)
      (:label :no-room))
    (setf (%object-ref sum 0) (%object-ref a 0))
    (if (= 0 (%object-ref sum (+ n room))) (without-top-digit sum) sum)))

(defun bignum-product (a b)
  "The product of the bignum A and the integer B, neither 0 nor -1."
  (let* ((n (+ (digit-count a) (digit-count b)))
         (product (%make-object #.(djos-constants:widetag :bignum) (+ n 1))))
    (%lap-on-digits (a b product)
      ;; one row for each digit of B
      (:label :row)
      (mov :r9 (@ :rdi))
      (shr :r9 1)
      (xor :r8d :r8d)
      (xor :r10d :r10d)
      (:label :column)
      (mov :rax (@ (+ :rsi (* :r10 8))))
      (imul :rax :r9)
      (add :rax (@ (+ :rbx (* :r10 8))))
      ;; the carry, not a fixnum, comes last: each digit waits for the one before only here and in the shift
      (lea :rax (@ (+ :rax (* :r8 2))))
      (mov :r8 :rax)
      (and :eax #x7FFFFFFE)
      (mov (@ (+ :rbx (* :r10 8))) :rax)
      (shr :r8 31)
      (add :r10 1)
      (cmp :r10 :r11)
      (jb :column)
      (add :r8 :r8)
      (mov (@ (+ :rbx (* :r10 8))) :r8)
      (add :rdi 8) (add :rbx 8)
      (sub :rcx 1)
      (jne :row))
    (if (= 0 (%object-ref product n)) (without-top-digit product) product)))

(defun fixnum-product (a b)
  "The product of two fixnums if it is one, else NIL."
  (%lap ((:rax a :raw) (:rcx b)) (:rax)
    (imul :rax :rcx)
    (jno :fixnum)
    (mov :eax #.djos-constants:+nil-descriptor+)
    (:label :fixnum)))

(defun int-add (a b)
  "Add signed integers, combining or subtracting magnitudes outside the small fixnum path."
  (cond ((and (fixnum? a) (fixnum? b) (< (abs-fixnum a) 2305843009213693952) (< (abs-fixnum b) 2305843009213693952))
         (%fx+ a b))
        ((and (not (and (fixnum? a) (fixnum? b))) (= (integer-sign a) (integer-sign b)))
         (if (< (digit-count a) (digit-count b)) (bignum-sum b a)
             ;; as many digits do not make a fixnum a bignum
             (if (fixnum? a) (bignum-sum b a) (bignum-sum a b))))
        (t (let ((sa (integer-sign a)) (sb (integer-sign b)) (ma (integer-mag a)) (mb (integer-mag b)))
             (if (= sa sb)
                 (make-integer (mag-add ma mb) sa)
                 (if (>= (mag-compare ma mb) 0)
                     (make-integer (%mag-sub ma mb) sa)
                     (make-integer (%mag-sub mb ma) sb)))))))

(defun abs-fixnum (x)
  "Return the nonnegative magnitude of fixnum X for arithmetic range checks."
  (if (< x 0) (- 0 x) x))

(defun int-negate (a)
  "Negate integer A, promoting the most negative fixnum to a bignum."
  (if (and (fixnum? a) (/= a most-negative-fixnum))
      (- 0 a)
      (make-integer (integer-mag a) (- 0 (integer-sign a)))))

(defun int-sub (a b)
  "Subtract integer B from A by adding its negation."
  (int-add a (int-negate b)))

(defun int-mul (a b)
  "Multiply signed integers, using magnitude arithmetic when a small product is not assured."
  (cond ((and (fixnum? a) (fixnum? b))
         (or (fixnum-product a b)
             (make-integer (mag-mul (integer-mag a) (integer-mag b)) (* (integer-sign a) (integer-sign b)))))
        ((fixnum? a) (int-mul b a))
        ((eq b 0) 0)
        ;; the one product that may be a fixnum
        ((eq b -1) (int-negate a))
        (t (bignum-product a b))))

(defun int-compare (a b)
  "Return -1, 0 or 1 according as signed integer A is below, equal to or above B."
  (if (and (fixnum? a) (fixnum? b))
      (cond ((< a b) -1) ((> a b) 1) (t 0))
      ;; a bignum lies beyond every fixnum, and beyond every bignum of its sign with fewer digits
      (let ((sa (integer-sign a)) (sb (integer-sign b)))
        (cond ((fixnum? a) (- 0 sb))
              ((fixnum? b) sa)
              ((/= sa sb) sa)
              (t (let ((na (%object-length a)) (nb (%object-length b)))
                   (cond ((< na nb) (- 0 sa))
                         ((> na nb) sa)
                         (t (do ((i (- na 1) (- i 1))) ((= i 0) 0)
                              (let ((x (%object-ref a i)) (y (%object-ref b i)))
                                (cond ((< x y) (return (- 0 sa))) ((> x y) (return sa)))))))))))))

(defun int-truncate (a b)
  "Divide integers toward zero and return the quotient and signed remainder."
  (when (eql b 0) (error 'division-by-zero :operation 'truncate :operands (list a b)))
  (if (and (fixnum? a) (fixnum? b) (not (and (= a most-negative-fixnum) (= b -1))))
      (%fx-truncate a b)
      (multiple-value-bind (q r) (mag-divmod (integer-mag a) (integer-mag b))
        (values (make-integer q (* (integer-sign a) (integer-sign b)))
                (make-integer r (integer-sign a))))))

(defun int-gcd (a b)
  "Compute the nonnegative greatest common divisor of two integers by Euclidean division."
  (let ((a (if (minusp a) (- a) a)) (b (if (minusp b) (- b) b)))
    (do () ((eql b 0) a)
      (psetq a b b (nth-value 1 (int-truncate a b))))))

;;; ---- ratios

(defun make-ratio (n d)
  "Reduce N/D with a positive denominator, returning an integer if the denominator becomes one."
  (when (eql d 0) (error 'division-by-zero :operation '/ :operands (list n d)))
  (when (minusp d) (setq n (- n) d (- d)))
  (let ((g (int-gcd n d)))
    (unless (eql g 1) (setq n (int-truncate n g) d (int-truncate d g)))
    (if (eql d 1)
        n
        (let ((r (%make-object #.(djos-constants:widetag :ratio) 2)))
          (setf (%object-ref r 0) n)
          (setf (%object-ref r 1) d)
          r))))

(defun numerator (q)
  "Return the signed numerator of rational Q in lowest terms, or Q itself for an integer."
  (if (ratio? q) (%object-ref q 0) (progn (check-rational q) q)))
(defun denominator (q)
  "Return the positive denominator of rational Q in lowest terms, or one for an integer."
  (if (ratio? q) (%object-ref q 1) (progn (check-rational q) 1)))
(defun check-rational (q)
  "Signal a type error unless Q is an integer or ratio."
  (unless (rationalp q) (error 'type-error :datum q :expected-type 'rational)))

;;; ---- generic two-argument operations (the slow paths of the compiled + - * and comparisons)

(defun number-type-error (x)
  "Signal a type error identifying X as an invalid numeric operand."
  (error 'type-error :datum x :expected-type 'number))

(defun contagion (a b)
  "Validate A and B and select their common arithmetic domain: :INTEGER, :RATIONAL, :FLOAT or :COMPLEX."
  (flet ((kind (x) (cond ((integerp x) 0) ((ratio? x) 1) ((floatp x) 2) ((complexp x) 3) (t (number-type-error x)))))
    (let ((ka (kind a)) (kb (kind b)))
      (case (if (> ka kb) ka kb) (0 :integer) (1 :rational) (2 :float) (t :complex)))))

(defun two-arg-+ (a b)
  "Add A and B in their common numeric domain, cross-multiplying rational operands as needed."
  (case (if (and (integerp a) (integerp b)) :integer (contagion a b))
    (:integer (int-add a b))
    (:rational (make-ratio (int-add (int-mul (numerator a) (denominator b)) (int-mul (numerator b) (denominator a)))
                            (int-mul (denominator a) (denominator b))))
    (:float (float-op 0 a b))
    (t (complex-op '+ a b))))

(defun two-arg-- (a b)
  "Subtract B from A using integer, reduced rational, floating-point or complex arithmetic."
  (case (contagion a b)
    (:integer (int-sub a b))
    (:rational (make-ratio (int-sub (int-mul (numerator a) (denominator b)) (int-mul (numerator b) (denominator a)))
                            (int-mul (denominator a) (denominator b))))
    (:float (float-op 1 a b))
    (t (complex-op '- a b))))

(defun two-arg-* (a b)
  "Multiply A and B, reducing the product of rational numerators and denominators for exact reals."
  (case (if (and (integerp a) (integerp b)) :integer (contagion a b))
    (:integer (int-mul a b))
    (:rational (make-ratio (int-mul (numerator a) (numerator b)) (int-mul (denominator a) (denominator b))))
    (:float (float-op 2 a b))
    (t (complex-op '* a b))))

(defun two-arg-/ (a b)
  "Divide A by B, retaining an exact quotient for rational operands."
  (case (contagion a b)
    ((:integer :rational)
     (when (eql b 0) (error 'division-by-zero :operation '/ :operands (list a b)))
     (make-ratio (int-mul (numerator a) (denominator b)) (int-mul (denominator a) (numerator b))))
    (:float (float-op 3 a b))
    (t (complex-op '/ a b))))

(defun real-compare (a b)
  "Compare two reals, returning -1, 0 or 1 and rejecting complex operands."
  (case (if (and (integerp a) (integerp b)) :integer (contagion a b))
    (:integer (int-compare a b))
    (:rational (int-compare (int-mul (numerator a) (denominator b)) (int-mul (numerator b) (denominator a))))
    (:float (float-compare a b))
    (t (error 'type-error :datum (if (realp a) b a) :expected-type 'real))))

(defun two-arg-< (a b)
  "Test whether real A is strictly less than B."
  (< (real-compare a b) 0))
(defun two-arg-> (a b)
  "Test whether real A is strictly greater than B."
  (> (real-compare a b) 0))
(defun two-arg-<= (a b)
  "Test whether real A is less than or equal to B."
  (<= (real-compare a b) 0))
(defun two-arg->= (a b)
  "Test whether real A is greater than or equal to B."
  (>= (real-compare a b) 0))
(defun two-arg-= (a b)
  "Compare numbers by value, comparing both components if either operand is complex."
  (cond ((and (integerp a) (integerp b)) (if (or (fixnum? a) (fixnum? b)) (eq a b) (= (int-compare a b) 0)))
        ((or (complexp a) (complexp b)) (and (= (realpart a) (realpart b)) (= (imagpart a) (imagpart b))))
        (t (= (real-compare a b) 0))))

;;; ---- the n-ary functions (compiled calls with two arguments use the primitives directly)

(defun + (&rest numbers)
  "Sum NUMBERS from left to right, returning zero for no arguments."
  ;; from the first number, not from 0: (+ 0 -0.0) is 0.0
  (cond ((null numbers) 0)
        ((numberp (car numbers))
         (let ((acc (car numbers))) (dolist (n (cdr numbers) acc) (setq acc (+ acc n)))))
        (t (number-type-error (car numbers)))))
(defun * (&rest numbers)
  "Multiply NUMBERS from left to right, returning one for no arguments."
  (let ((acc 1)) (dolist (n numbers acc) (setq acc (* acc n)))))
(defun - (number &rest more)
  "Negate NUMBER alone, or subtract the remaining arguments from it in order."
  (if (null more)
      (if (floatp number) (float-negate number) (- 0 number))
      (let ((acc number)) (dolist (n more acc) (setq acc (- acc n))))))
(defun / (number &rest more)
  "Return the reciprocal of NUMBER alone, or divide it successively by the remaining arguments."
  (if (null more)
      (two-arg-/ 1 number)
      (let ((acc number)) (dolist (n more acc) (setq acc (two-arg-/ acc n))))))

(macrolet ((define-comparison (name)
             `(defun ,name (number &rest more)
                ,(case name
                   (< "Test whether the real arguments are strictly increasing.")
                   (> "Test whether the real arguments are strictly decreasing.")
                   (<= "Test whether the real arguments are in nondecreasing order.")
                   (>= "Test whether the real arguments are in nonincreasing order.")
                   (= "Test whether all arguments are numerically equal."))
                (unless (numberp number) (number-type-error number))
                (let ((ok t))
                  (dolist (n more ok)
                    (unless (,name number n) (setq ok nil))
                    (setq number n))))))
  (define-comparison <)
  (define-comparison >)
  (define-comparison <=)
  (define-comparison >=)
  (define-comparison =))

(defun /= (number &rest more)
  "Test whether all arguments are pairwise distinct under numeric equality."
  (unless (numberp number) (number-type-error number))
  (let ((all (cons number more)))
    (do () ((null all) t)
      (dolist (n (cdr all)) (when (= (car all) n) (return-from /= nil)))
      (setq all (cdr all)))))

(defun 1+ (n)
  "Return N increased by one."
  (+ n 1))
(defun 1- (n)
  "Return N decreased by one."
  (- n 1))
(defun zerop (n)
  "Test whether N equals zero numerically, including complex zero."
  (= n 0))
(defun plusp (n)
  "Test whether real N is strictly positive."
  (> n 0))
(defun minusp (n)
  "Test whether real N is strictly negative."
  (< n 0))
(defun evenp (n)
  "Test whether integer N has a clear low bit."
  (unless (integerp n) (error 'type-error :datum n :expected-type 'integer))
  (if (fixnum? n) (= (logand n 1) 0) (= (logand (%object-ref n 1) 1) 0)))
(defun oddp (n)
  "Test whether integer N is not divisible by two."
  (not (evenp n)))
(defun abs (n)
  "Return the absolute value of a real number or the magnitude of a complex number."
  (cond ((complexp n) (complex-abs n)) ((floatp n) (float-abs n)) ((minusp n) (- n)) (t n)))
(defun signum (n)
  "Return zero for zero, otherwise the sign of a real N or the unit complex number in N's direction."
  (cond ((rationalp n) (cond ((plusp n) 1) ((minusp n) -1) (t 0)))
        ((floatp n) (cond ((plusp n) (float 1 n)) ((minusp n) (float -1 n)) (t n)))
        ((complexp n) (if (zerop n) n (/ n (abs n))))
        (t (number-type-error n))))
(defun max (number &rest more)
  "Return the greatest real argument, keeping the first in case of a tie."
  (unless (realp number) (error 'type-error :datum number :expected-type 'real))
  (dolist (n more number) (when (> n number) (setq number n))))
(defun min (number &rest more)
  "Return the least real argument, keeping the first in case of a tie."
  (unless (realp number) (error 'type-error :datum number :expected-type 'real))
  (dolist (n more number) (when (< n number) (setq number n))))

;;; ---- division

(defun truncate (number &optional (divisor 1))
  "Return the integer quotient of NUMBER by DIVISOR rounded toward zero and the corresponding remainder."
  (cond ((and (integerp number) (integerp divisor)) (int-truncate number divisor))
        ((and (rationalp number) (rationalp divisor))
         (let ((q (int-truncate (* (numerator number) (denominator divisor))
                                 (* (denominator number) (numerator divisor)))))
           (values q (- number (* q divisor)))))
        ((and (realp number) (realp divisor)) (float-truncate number divisor))
        (t (error 'type-error :datum (if (realp number) divisor number) :expected-type 'real))))

(defun floor (number &optional (divisor 1))
  "Return the quotient rounded down to an integer and a remainder of DIVISOR's sign or zero."
  (multiple-value-bind (q r) (truncate number divisor)
    (if (and (not (zerop r)) (if (minusp divisor) (plusp r) (minusp r)))
        (values (- q 1) (+ r divisor))
        (values q r))))

(defun ceiling (number &optional (divisor 1))
  "Return the quotient rounded up to an integer and a remainder of opposite sign to DIVISOR or zero."
  (multiple-value-bind (q r) (truncate number divisor)
    (if (and (not (zerop r)) (if (minusp divisor) (minusp r) (plusp r)))
        (values (+ q 1) (- r divisor))
        (values q r))))

(defun round (number &optional (divisor 1))
  "Return the nearest integer quotient, breaking ties toward even, and the corresponding remainder."
  (multiple-value-bind (q r) (truncate number divisor)
    (let* ((twice (abs (* 2 r))) (d (abs divisor)))
      (cond ((or (> twice d) (and (= twice d) (oddp q)))
             (if (eq (minusp r) (minusp divisor))
                 (values (+ q 1) (- r divisor))
                 (values (- q 1) (+ r divisor))))
            (t (values q r))))))

(defun mod (number divisor)
  "Return the remainder from FLOOR division, with the sign of DIVISOR when nonzero."
  (nth-value 1 (floor number divisor)))
(defun rem (number divisor)
  "Return the remainder from TRUNCATE division, with the sign of NUMBER when nonzero."
  (nth-value 1 (truncate number divisor)))

(defun float-quotient (number divisor divide)
  "DIVIDE's two values for NUMBER and DIVISOR, the quotient as a float, of NUMBER's format if that is one."
  (multiple-value-bind (quotient remainder) (funcall divide number divisor)
    (values (float quotient (if (floatp number) number 1.0)) remainder)))
(defun ffloor (number &optional (divisor 1))
  "Return the FLOOR quotient as a float and its remainder unchanged."
  (float-quotient number divisor #'floor))
(defun fceiling (number &optional (divisor 1))
  "Return the CEILING quotient as a float and its remainder unchanged."
  (float-quotient number divisor #'ceiling))
(defun ftruncate (number &optional (divisor 1))
  "Return the quotient rounded toward zero as a float and the TRUNCATE remainder."
  (float-quotient number divisor #'truncate))
(defun fround (number &optional (divisor 1))
  "Return the nearest ties-to-even quotient as a float and the ROUND remainder."
  (float-quotient number divisor #'round))

(defun gcd (&rest integers)
  "Return the nonnegative greatest common divisor of INTEGERS, or zero for no arguments."
  (let ((g 0)) (dolist (n integers g) (setq g (int-gcd g (check-integer n))))))
(defun lcm (&rest integers)
  "Return the nonnegative least common multiple of INTEGERS, or one for no arguments."
  (mapc #'check-integer integers)
  (if (null integers)
      1
      (let ((l (abs (car integers))))
        (dolist (n (cdr integers) l)
          (setq l (if (or (zerop l) (zerop n)) 0 (truncate (abs (* l n)) (int-gcd l n))))))))

(defun expt (base power)
  "Raise BASE to POWER, using repeated squaring for integer powers to preserve exact arithmetic."
  (cond ((integerp power)
         ;; repeated squaring; an exact base (rational, or complex rational) gives an exact result
         (cond ((minusp power) (/ 1 (expt base (- power))))
               ((zerop power)
                (cond ((rationalp base) 1)
                      ((floatp base) (float 1 base))
                      ((rationalp (realpart base)) 1)
                      (t (complex (float 1 (realpart base)) (float 0 (realpart base))))))
               (t (do ((result 1)) (nil)    ; no closure: TYPEP of (UNSIGNED-BYTE N) calls EXPT per element
                    (when (oddp power) (setq result (* result base)))
                    (setq power (ash power -1))
                    (when (zerop power) (return result))
                    (setq base (* base base))))))
        ((and (floatp power) (zerop power))
         ;; one, in the type contagion gives BASE and POWER (CLHS EXPT)
         (+ (* 0 base) (float 1 power)))
        ((zerop base) (if (plusp (realpart power)) (* base power) (error 'division-by-zero :operation 'expt :operands (list base power))))
        (t (exp (* power (log base))))))

(defun isqrt (n)
  "Return the largest integer whose square does not exceed nonnegative integer N."
  (unless (and (integerp n) (>= n 0)) (error 'type-error :datum n :expected-type 'unsigned-byte))
  (if (< n 2)
      n
      (let ((x (ash 1 (ceiling (integer-length n) 2))))
        (do () (nil)
          (let ((y (ash (+ x (floor n x)) -1)))
            (when (>= y x) (return x))
            (setq x y))))))

;;; ---- bits

(defun twos (x n)
  "The N-digit two's complement digit vector of the integer X."
  (let* ((mag (integer-mag x)) (r (%make-vector n)) (len (%vector-length mag)))
    (dotimes (i n) (%svset r i (if (< i len) (svref mag i) 0)))
    (when (minusp x)
      (let ((carry 1))
        (dotimes (i n)
          (let ((v (+ (logxor (svref r i) +digit-mask+) carry)))
            (%svset r i (logand v +digit-mask+))
            (setq carry (%fx-ash v -30))))))
    r))

(defun from-twos (r)
  "Decode a low-first vector of 30-bit two's complement digits as a signed integer."
  (let* ((n (%vector-length r)) (negative (>= (svref r (- n 1)) 536870912)))
    (if negative
        (let ((m (%make-vector n)) (carry 1))
          (dotimes (i n)
            (let ((v (+ (logxor (svref r i) +digit-mask+) carry)))
              (%svset m i (logand v +digit-mask+))
              (setq carry (%fx-ash v -30))))
          (make-integer m -1))
        (make-integer r 1))))

(defun digits-needed (x)
  "Estimate a sufficient number of 30-bit digits to represent X with its sign."
  (if (fixnum? x) 3 (%object-length x)))

(defun logop (op a b)
  "Combine integers A and B by AND (0), inclusive OR (1) or XOR (2), sign-extending bignums."
  (unless (integerp a) (error 'type-error :datum a :expected-type 'integer))
  (unless (integerp b) (error 'type-error :datum b :expected-type 'integer))
  (if (and (fixnum? a) (fixnum? b))
      (case op (0 (logand a b)) (1 (logior a b)) (t (logxor a b)))
      (let* ((n (+ (max (digits-needed a) (digits-needed b)) 1))
             (x (twos a n)) (y (twos b n)) (r (%make-vector n)))
        (dotimes (i n (from-twos r))
          (%svset r i (case op (0 (logand (svref x i) (svref y i)))
                              (1 (logior (svref x i) (svref y i)))
                              (t (logxor (svref x i) (svref y i)))))))))

(defun two-arg-logand (a b)
  "Return the bitwise intersection of integer operands A and B."
  (logop 0 a b))
(defun two-arg-logior (a b)
  "Return the bitwise union of integer operands A and B."
  (logop 1 a b))
(defun two-arg-logxor (a b)
  "Set each result bit where the corresponding bits of A and B differ."
  (logop 2 a b))
(defun logand (&rest integers)
  "Retain bits set in every integer argument, returning -1 for no arguments."
  (let ((acc -1)) (dolist (n integers acc) (setq acc (logop 0 acc n)))))
(defun logior (&rest integers)
  "Set bits present in any integer argument, returning zero for no arguments."
  (let ((acc 0)) (dolist (n integers acc) (setq acc (logop 1 acc n)))))
(defun logxor (&rest integers)
  "Set bits present in an odd number of integer arguments, returning zero for no arguments."
  (let ((acc 0)) (dolist (n integers acc) (setq acc (logop 2 acc n)))))
(defun logeqv (&rest integers)
  "Fold bitwise equivalence over INTEGERS starting with all bits set."
  (let ((acc -1)) (dolist (n integers acc) (setq acc (lognot (logop 2 acc n))))))
(defun check-integer (n)
  "Return N if it is an integer, otherwise signal a type error."
  (unless (integerp n) (error 'type-error :datum n :expected-type 'integer)) n)
(defun lognot (n)
  "Complement every bit of integer N, including its sign extension."
  (- -1 (check-integer n)))
(defun lognand (a b)
  "Return the complement of the bitwise intersection of A and B."
  (lognot (logand a b)))
(defun lognor (a b)
  "Return the complement of the bitwise union of A and B."
  (lognot (logior a b)))
(defun logandc1 (a b)
  "Retain the bits of B that are clear in A."
  (logand (lognot a) (check-integer b)))
(defun logandc2 (a b)
  "Retain the bits of A that are clear in B."
  (logand (check-integer a) (lognot b)))
(defun logorc1 (a b)
  "Set bits that are clear in A or set in B."
  (logior (lognot a) (check-integer b)))
(defun logorc2 (a b)
  "Set bits that are set in A or clear in B."
  (logior (check-integer a) (lognot b)))
(defun logtest (a b)
  "Test whether integers A and B have any set bit in common."
  (not (zerop (logand a b))))
(defun logbitp (index n)
  "Test bit INDEX of N, counting from zero at the low end and extending the sign indefinitely."
  ;; INDEX may be far beyond N's length (a bignum): bits there are N's sign
  (unless (and (integerp index) (>= index 0)) (error 'type-error :datum index :expected-type 'unsigned-byte))
  (unless (integerp n) (error 'type-error :datum n :expected-type 'integer))
  (if (>= index (integer-length n)) (minusp n) (oddp (ash n (- index)))))
(defun boole (op a b)
  "Apply the bitwise Boolean operation selected by a BOOLE constant to integers A and B."
  (unless (and (integerp op) (<= 0 op 15)) (error 'type-error :datum op :expected-type '(integer 0 15)))
  (check-integer a)
  (check-integer b)
  (case op
    (0 0) (1 -1) (2 a) (3 b) (4 (lognot a)) (5 (lognot b)) (6 (logand a b)) (7 (logior a b))
    (8 (logxor a b)) (9 (logeqv a b)) (10 (lognand a b)) (11 (lognor a b)) (12 (logandc1 a b))
    (13 (logandc2 a b)) (14 (logorc1 a b)) (15 (logorc2 a b))))
(defconstant boole-clr 0
  "BOOLE operation clearing every bit, independent of the operands.")
(defconstant boole-set 1
  "BOOLE operation setting every bit, yielding -1 regardless of the operands.")
(defconstant boole-1 2
  "BOOLE operation returning the first integer unchanged.")
(defconstant boole-2 3
  "BOOLE operation returning the second integer unchanged.")
(defconstant boole-c1 4
  "BOOLE operation selecting NOT A bitwise for integer operands A and B.")
(defconstant boole-c2 5
  "BOOLE operation selecting NOT B bitwise for integer operands A and B.")
(defconstant boole-and 6
  "BOOLE operation selecting A AND B bitwise for integer operands A and B.")
(defconstant boole-ior 7
  "BOOLE operation selecting A OR B bitwise for integer operands A and B.")
(defconstant boole-xor 8
  "BOOLE operation selecting A XOR B bitwise for integer operands A and B.")
(defconstant boole-eqv 9
  "BOOLE operation selecting NOT (A XOR B) bitwise for integer operands A and B.")
(defconstant boole-nand 10
  "BOOLE operation selecting NOT (A AND B) bitwise for integer operands A and B.")
(defconstant boole-nor 11
  "BOOLE operation selecting NOT (A OR B) bitwise for integer operands A and B.")
(defconstant boole-andc1 12
  "BOOLE operation selecting (NOT A) AND B bitwise for integer operands A and B.")
(defconstant boole-andc2 13
  "BOOLE operation selecting A AND (NOT B) bitwise for integer operands A and B.")
(defconstant boole-orc1 14
  "BOOLE operation selecting (NOT A) OR B bitwise for integer operands A and B.")
(defconstant boole-orc2 15
  "BOOLE operation selecting A OR (NOT B) bitwise for integer operands A and B.")

(defun integer-length (n)
  "Count the significant bits of N if nonnegative, or of its complement if negative."
  (unless (integerp n) (error 'type-error :datum n :expected-type 'integer))
  (let ((n (if (minusp n) (lognot n) n)))
    (if (fixnum? n)
        (let ((len 0)) (do () ((eql n 0) len) (setq n (%fx-ash n -1) len (+ len 1))))
        (let* ((digits (- (%object-length n) 1)) (top (%object-ref n digits)) (len 0))
          (do () ((eql top 0) (+ len (* 30 (- digits 1)))) (setq top (%fx-ash top -1) len (+ len 1)))))))

(defun ash (n count)
  "Shift integer N left by COUNT bits, shifting right with sign extension for negative counts."
  (unless (integerp n) (error 'type-error :datum n :expected-type 'integer))
  (unless (integerp count) (error 'type-error :datum count :expected-type 'integer))
  (cond ((eql n 0) 0)
        ((eql count 0) n)
        ((and (fixnum? n) (< count 0) (> count -64)) (%fx-ash n count))
        ((< count 0)
         ;; Arithmetic right shift commutes with complement, even across digit boundaries.
         (cond ((minusp n) (lognot (ash (lognot n) count)))
               ((<= count (- (integer-length n))) 0)
               (t (multiple-value-bind (digits bits) (floor (- count) +digit-bits+)
                    (make-integer (mag-shift-right (integer-mag n) bits digits) 1)))))
        ((and (fixnum? n) (< (+ (integer-length n) count) 61)) (%fx-ash n count))
        (t (multiple-value-bind (digits bits) (floor count 30)
             (let* ((mag (integer-mag n)) (len (mag-length mag))
                    (shifted (mag-shift-left mag bits))
                    (r (%make-vector (+ len digits 1))))
               (dotimes (i (+ len digits 1)) (%svset r i 0))
               (dotimes (i (+ len 1)) (when (< i (%vector-length shifted)) (%svset r (+ i digits) (svref shifted i))))
               (make-integer r (integer-sign n)))))))

(defun logcount (n)
  "Count one bits in a nonnegative integer or zero bits in a negative integer."
  (let ((n (if (minusp n) (lognot n) n)) (count 0))
    (do () ((zerop n) count)
      (when (oddp n) (setq count (+ count 1)))
      (setq n (ash n -1)))))

(defun byte (size position)
  "Describe a field of SIZE bits starting POSITION bits above the least significant bit."
  (cons size position))
(defun byte-size (spec)
  "Return the width in bits of the field described by SPEC."
  (car spec))
(defun byte-position (spec)
  "Return the low bit index of the field described by SPEC."
  (cdr spec))
(defun ldb (spec n)
  "Extract the field specified by SPEC from N as a right-aligned unsigned integer."
  (logand (ash n (- (byte-position spec))) (1- (ash 1 (byte-size spec)))))
(defun ldb-test (spec n)
  "Test whether any bit in the specified field of N is set."
  (not (zerop (ldb spec n))))
(defun mask-field (spec n)
  "Keep only the specified field of N, leaving its bits in their original positions."
  (logand n (ash (1- (ash 1 (byte-size spec))) (byte-position spec))))
(defun dpb (new spec n)
  "Return N with the specified field replaced by the low bits of NEW."
  (let ((mask (ash (1- (ash 1 (byte-size spec))) (byte-position spec))))
    (logior (logand n (lognot mask)) (logand (ash new (byte-position spec)) mask))))
(defun deposit-field (new spec n)
  "Return N with the specified field replaced by the same bit positions from NEW."
  (let ((mask (ash (1- (ash 1 (byte-size spec))) (byte-position spec))))
    (logior (logand n (lognot mask)) (logand new mask))))

;;; ---- printing and parsing integers

(defun integer-to-string (n base)
  "Format N in BASE with uppercase digits and a leading minus sign for negative values."
  (if (eql n 0)
      "0"
      (let ((digits nil) (negative (minusp n)))
        (if (fixnum? n)
            (let ((a (if (and negative (not (eq n most-negative-fixnum))) (- 0 n) n)))
              (if (< a 0)   ; most-negative-fixnum: no fixnum negation
                  (return-from integer-to-string (integer-to-string-big n base))
                  (do () ((eql a 0))
                    (multiple-value-bind (q r) (%fx-truncate a base)
                      (push (schar "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ" r) digits)
                      (setq a q)))))
            (return-from integer-to-string (integer-to-string-big n base)))
        (when negative (push #\- digits))
        (sequence-like "" digits))))

(defun integer-to-string-big (n base)
  "Format nonzero N by repeatedly dividing its magnitude by BASE, avoiding fixnum overflow."
  (let ((mag (integer-mag n)) (digits nil))
    (do () ((= (mag-length mag) 0))
      (multiple-value-bind (q r) (mag-div-small mag base)
        (push (schar "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ" r) digits)
        (setq mag q)))
    (when (minusp (integer-sign n)) (push #\- digits))
    (sequence-like "" digits)))

(defun parse-integer (string &key (start 0) end (radix 10) junk-allowed)
  "Parse a signed integer in RADIX and return it and the stopping index. With JUNK-ALLOWED, no digits yields NIL."
  (let* ((end (or end (length string))) (i start) (sign 1) (value 0) (any nil))
    (do () ((or (>= i end) (not (whitespace-char? (char string i))))) (setq i (+ i 1)))
    (when (and (< i end) (member (char string i) '(#\+ #\-)))
      (when (eql (char string i) #\-) (setq sign -1))
      (setq i (+ i 1)))
    (do () ((>= i end))
      (let ((d (digit-char-p (char string i) radix)))
        (unless d (return))
        (setq value (+ (* value radix) d) any t i (+ i 1))))
    (let ((j i))
      (do () ((or (>= j end) (not (whitespace-char? (char string j))))) (setq j (+ j 1)))
      (cond ((and any (= j end)) (values (* sign value) j))
            (junk-allowed (values (if any (* sign value) nil) i))
            (t (error 'simple-parse-error :format-control "Junk in ~S" :format-arguments (list string)))))))


