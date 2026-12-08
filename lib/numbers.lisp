;;; Library member 1: integer functions (LIBRARY.md).  Arithmetic is on fixnums; a result beyond
;;; them is an overflow trap.  PRIMES-BELOW calls RANGE from member 0 through the loader's symbol
;;; resolution.

(defun gcd (a b)
  (if (= b 0) (if (< a 0) (- 0 a) a) (gcd b (rem a b))))

(defun lcm (a b)
  (if (or (= a 0) (= b 0))
      0
      (let ((m (* (truncate a (gcd a b)) b))) (if (< m 0) (- 0 m) m))))

;;; (expt base power) for a non-negative integer POWER, by repeated squaring
(defun expt (base power)
  (let ((r 1))
    (progn (while (> power 0)
             (if (= (rem power 2) 1) (setq r (* r base)) nil)
             (setq power (truncate power 2))
             (if (> power 0) (setq base (* base base)) nil))
           r)))

(defun factorial (n) (if (< n 2) 1 (* n (factorial (- n 1)))))

(defun fibonacci (n)
  (let ((a 0) (b 1) (i 0))
    (progn (while (< i n)
             (let ((c (+ a b))) (progn (setq a b) (setq b c)))
             (setq i (+ i 1)))
           a)))

;;; (isqrt n): the greatest integer whose square is at most N (Newton's method)
(defun isqrt (n)
  (if (< n 2)
      n
      (let ((x n) (y (truncate (+ n 1) 2)))
        (progn (while (< y x)
                 (setq x y)
                 (setq y (truncate (+ x (truncate n x)) 2)))
               x))))

(defun primep (n)
  (if (< n 2)
      nil
      (let ((d 2) (r t))
        (progn (while (and r (<= (* d d) n))
                 (if (= (rem n d) 0) (setq r nil) nil)
                 (setq d (+ d 1)))
               r))))

(defun primes-below (n) (remove-if-not (function primep) (range 2 n)))
