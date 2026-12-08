;;; Cold member 0: arithmetic helpers.

(defun square (x) (* x x))

(defun sum-to (n) (if (< n 1) 0 (+ n (sum-to (- n 1)))))

