;;; -*- mode: lisp; -*-

(in-package "DJOS-CL-USER")

;;; Proper tail calls through generic function dispatch, method combination and the interpreter
;;; (D46): each loop runs 300,000 calls deep.  A generic function call takes two frames or more, so
;;; without proper tail calls even 16-byte frames would overflow thread 0's 8 MiB stack.

(defgeneric tail-gf-count (n acc))
(defmethod tail-gf-count ((n integer) acc) (if (= n 0) acc (tail-gf-count (- n 1) (+ acc 1))))
(tail-gf-count 300000 0)
;; dispatch alternating between classes
(defclass tail-node () ((next :initarg :next :accessor tail-next)))
(defclass tail-red (tail-node) ())
(defclass tail-blue (tail-node) ())
(defgeneric tail-walk (node n))
(defmethod tail-walk ((node tail-red) n) (if (= n 0) :red (tail-walk (tail-next node) (- n 1))))
(defmethod tail-walk ((node tail-blue) n) (if (= n 0) :blue (tail-walk (tail-next node) (- n 1))))
(let* ((red (make-instance 'tail-red)) (blue (make-instance 'tail-blue :next red)))
  (setf (tail-next red) blue)
  (list (tail-walk red 300000) (tail-walk red 300001)))
;; CALL-NEXT-METHOD in tail position, and :AROUND methods
(defclass tail-base () ())
(defclass tail-derived (tail-base) ())
(defgeneric tail-next-method (x n))
(defmethod tail-next-method ((x tail-base) n) (if (= n 0) :base (tail-next-method x (- n 1))))
(defmethod tail-next-method ((x tail-derived) n) (call-next-method x n))
(defmethod tail-next-method :around ((x tail-derived) n) (call-next-method))
(tail-next-method (make-instance 'tail-derived) 300000)
;; a primary method after :BEFORE methods
(defvar *tail-befores* 0)
(defgeneric tail-before (n))
(defmethod tail-before :before ((n integer)) (setq *tail-befores* (+ *tail-befores* 1)))
(defmethod tail-before ((n integer)) (if (= n 0) *tail-befores* (tail-before (- n 1))))
(tail-before 300000)
;; PROGN, AND and OR method combinations: the last method is the tail call
(defgeneric tail-progn (x n) (:method-combination progn))
(defmethod tail-progn progn ((x integer) n) n)
(defmethod tail-progn progn ((x number) n) (if (= n 0) (values :progn n) (tail-progn x (- n 1))))
(multiple-value-list (tail-progn 1 300000))
(defgeneric tail-and (x n) (:method-combination and))
(defmethod tail-and and ((x integer) n) t)
(defmethod tail-and and ((x number) n) (if (= n 0) :and (tail-and x (- n 1))))
(tail-and 1 300000)
(defgeneric tail-or (x n) (:method-combination or))
(defmethod tail-or or ((x integer) n) nil)
(defmethod tail-or or ((x number) n) (if (= n 0) :or (tail-or x (- n 1))))
(tail-or 1 300000)
;; a method combination of DEFINE-METHOD-COMBINATION's long form
(define-method-combination tail-last ()
  ((methods ()))
  `(progn ,@(mapcar (lambda (m) `(call-method ,m)) methods)))
(defgeneric tail-long (x n) (:method-combination tail-last))
(defmethod tail-long ((x integer) n) (if (= n 0) :long (tail-long x (- n 1))))
(tail-long 1 300000)
;; APPLY and FUNCALL of a generic function
(defgeneric tail-apply-gf (n &rest more))
(defmethod tail-apply-gf ((n integer) &rest more) (if (= n 0) more (apply #'tail-apply-gf (- n 1) more)))
(tail-apply-gf 300000 'a 'b)
;; interpreted code
(eval '(defun tail-interpreted (n acc) (if (= n 0) acc (tail-interpreted (- n 1) (+ acc 1)))))
(tail-interpreted 300000 0)
(eval '(labels ((down (n) (cond ((zerop n) 'interpreted) (t (let ((m (1- n))) (down m))))))
        (down 300000)))
(eval '(let ((f nil)) (setq f (lambda (n) (if (zerop n) :closure (funcall f (1- n))))) (funcall f 300000)))
(eval '(defun tail-interpreted-exit (n) (if (= n 0) (return-from tail-interpreted-exit :exited) (tail-interpreted-exit (- n 1)))))
(tail-interpreted-exit 100)
(eval '(block nil (dolist (x '(1 2 3)) (when (= x 2) (return x)))))
;; A macro can introduce a named exit without mentioning its target at the call site.
(defmacro tail-next-clause () '(return-from clause (values :next 42)))
(eval '(block clause (tail-next-clause) :missed))
(eval '(macrolet ((leave () '(return-from outer :left)))
         (block outer (leave) :missed)))
;; three mutually tail-recursive generic functions, each reached through a different path: a class
;; specializer, an EQL specializer with CALL-NEXT-METHOD, and an :AROUND method over an AND combination
(defclass tail-token () ((n :initarg :n :reader tail-token-n)))
(defgeneric tail-one (x n))
(defgeneric tail-two (x n))
(defgeneric tail-three (x n) (:method-combination and))
(defmethod tail-one ((x tail-token) n) (if (= n 0) (list :one (tail-token-n x)) (tail-two :go (- n 1))))
(defmethod tail-two ((x symbol) n) (if (= n 0) :two (tail-three 3 (- n 1))))
(defmethod tail-two ((x (eql :go)) n) (call-next-method))
(defmethod tail-three and ((x integer) n) (if (= n 0) :three (tail-one (make-instance 'tail-token :n x) (- n 1))))
(defmethod tail-three :around ((x integer) n) (call-next-method))
(list (tail-one (make-instance 'tail-token :n 0) 300000)
      (tail-one (make-instance 'tail-token :n 0) 300001)
      (tail-one (make-instance 'tail-token :n 0) 1000002))
;; interpreted APPLY in tail position
(eval '(defun tail-interpreted-apply (n &rest more) (if (= n 0) more (apply #'tail-interpreted-apply (- n 1) more))))
(tail-interpreted-apply 300000 'p 'q)
;; a RETURN-FROM inside a lambda inside the block still gets its catch
(eval '(defun tail-fn-exit (n) (mapc (lambda (x) (when (= x n) (return-from tail-fn-exit (list :found x)))) '(1 2 3)) :none))
(list (tail-fn-exit 2) (tail-fn-exit 7))
