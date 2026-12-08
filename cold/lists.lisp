;;; Cold member 1: list helpers.

(defun count-list (list) (if (null list) 0 (+ 1 (count-list (cdr list)))))

(defun iota-list (n) (if (< n 1) nil (cons n (iota-list (- n 1)))))

