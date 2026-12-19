;;; -*- mode: lisp; -*-

(in-package "DJOS-CL-USER")

;;; Proper tail calls (D46): each loop below runs a million calls deep, past what the stack holds
;;; unless every call in tail position replaces its caller's frame.

(defun tail-count (n acc) (if (= n 0) acc (tail-count (- n 1) (+ acc 1))))
(tail-count 1000000 0)
(defun tail-even? (n) (if (= n 0) t (tail-odd? (- n 1))))
(defun tail-odd? (n) (if (= n 0) nil (tail-even? (- n 1))))
(list (tail-even? 1000000) (tail-odd? 1000001) (tail-even? 999999))
(labels ((down (n) (if (zerop n) 'done (down (1- n))))) (down 1000000))
(labels ((ping (n) (if (zerop n) :ping (pong (1- n))))
         (pong (n) (if (zerop n) :pong (ping (1- n)))))
  (list (ping 1000000) (ping 1000001)))
;; through LET, PROGN, COND, AND, OR, WHEN, CASE and a local BLOCK
(defun tail-forms (n)
  (let ((m (- n 1)))
    (progn
      (cond ((< n 0) 'negative)
            ((= n 0) (block found (return-from found 'zero)))
            ((evenp n) (when t (tail-forms m)))
            (t (case (mod n 3)
                 (0 (or nil (tail-forms m)))
                 (t (and t (tail-forms m)))))))))
(tail-forms 1000000)
;; more and fewer arguments than the caller took, optional and rest parameters
(defun tail-wide (a b c d e f g h n) (if (= n 0) (list a b c d e f g h) (tail-narrow (+ a b c d e f g h) n)))
(defun tail-narrow (x n) (tail-wide 1 x 2 3 4 5 6 (mod x 7) (- n 1)))
(tail-wide 0 0 0 0 0 0 0 0 1000000)
(defun tail-optional (n &optional (acc 0) (step 1)) (if (= n 0) (list acc step) (tail-optional (- n 1) (+ acc step))))
(tail-optional 1000000)
(defun tail-rest (n &rest more) (if (= n 0) more (apply #'tail-rest (- n 1) (if (oddp n) (list n) more))))
(tail-rest 1000000)
(defun tail-keys (&key (n 0) (acc nil)) (if (= n 0) acc (tail-keys :acc (not acc) :n (- n 1))))
(tail-keys :n 1000001)
;; FUNCALL, APPLY and MULTIPLE-VALUE-CALL
(defun tail-funcall (f n) (if (= n 0) 'funcalled (funcall f f (- n 1))))
(tail-funcall #'tail-funcall 1000000)
(defun tail-apply (n &rest args) (if (= n 0) (length args) (apply #'tail-apply (- n 1) args)))
(tail-apply 1000000 'a 'b 'c)
(defun tail-apply-spread (n a b) (if (= n 0) (+ a b) (apply #'tail-apply-spread (- n 1) b (list a))))
(tail-apply-spread 1000001 1 2)
(defun tail-mv (n a b) (if (= n 0) (list a b) (multiple-value-call #'tail-mv (- n 1) (values b a))))
(tail-mv 1000001 'x 'y)
(defun tail-mv-many (n &rest xs) (if (= n 0) xs (multiple-value-call #'tail-mv-many (- n 1) (values-list (reverse xs)))))
(tail-mv-many 1000001 1 2 3 4 5 6 7 8 9 10)
;; closures and a call through a variable
(let ((loop nil))
  (setq loop (lambda (n acc) (if (= n 0) acc (funcall loop (- n 1) (cons n (if (> (length acc) 3) nil acc))))))
  (funcall loop 1000000 nil))
(defun tail-make-counter (limit) (labels ((next (n) (if (>= n limit) n (next (+ n 1))))) #'next))
(funcall (tail-make-counter 1000000) 0)
;; not in tail position: the result is still right
(defun tail-not (n) (if (= n 0) 0 (+ 1 (tail-not (- n 1)))))
(tail-not 10000)
(defun tail-under-catch (n) (if (= n 0) (throw 'tail-tag 'thrown) (catch 'tail-inner (tail-under-catch (- n 1)))))
(catch 'tail-tag (tail-under-catch 1000))
(defvar *tail-special* 0)
(defun tail-under-binding (n) (if (= n 0) *tail-special* (let ((*tail-special* n)) (tail-under-binding (- n 1)))))
(tail-under-binding 1000)
