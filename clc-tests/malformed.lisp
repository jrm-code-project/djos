(in-package "DJOS-CL-USER")

;;; Malformed code (D223) signals a PROGRAM-ERROR when it runs: evaluated, inside an evaluated function, and compiled.

(defmacro outcome (form) `(handler-case (multiple-value-list ,form) (program-error () :malformed) (error () :error)))
(defun evaluated (form)
  (handler-bind ((warning #'muffle-warning))
    (let ((*error-output* (make-broadcast-stream))) (outcome (eval form)))))

;; special forms with too few or too many operands
(mapcar #'evaluated
        '((if) (if 1) (if 1 2 3 4) (if nil 2) (let) (let*) (flet) (block) (catch) (throw 1) (go) (return-from) (the integer)
          (the integer 1 2) (unwind-protect) (multiple-value-call) (multiple-value-prog1) (progv '())
          (symbol-macrolet) (progn) (locally) (tagbody) (setq)))
;; bindings
(mapcar #'evaluated
        '((let ((x 1 2)) x) (let ((x 1) (x 2)) x) (let* ((x 1) (x (+ x 1))) x) (let ((t 1)) t) (let ((nil 1)) 1) (let ((:a 1)) :a)
          (let ((pi 3)) pi) (let ("a") 1) (let ((5 1)) 1) (let x) (let ((x)) x) (let (x) x) (let* ((x 1 2)) x) (let* ((pi 1)) 1)
          (multiple-value-bind (a a) (values 1 2) a) (multiple-value-bind (pi) 1 2) (multiple-value-bind (a b) (values 1 2) (list a b))
          (flet ((f)) 1) (flet (f) 1) (labels ((f (x x) x)) (f 1 2)) (flet ((5 () 1)) 1)
          (symbol-macrolet ((a)) a) (macrolet ((m)) 1)))
;; assignment
(mapcar #'evaluated
        '((setq nil 1) (setq t 1) (setq :a 1) (setq pi 3) (setq 5 1) (setf pi 3) (let ((x 1)) (setq x 2 x) x)
          (let ((x 1)) (setq x 2 x 3) x)))
;; lambda lists
(mapcar #'evaluated
        '((funcall (lambda (x x) x) 1 2) ((lambda (x x) x) 1 2) ((lambda (x) x) 1) (funcall (lambda (x &optional x) x) 1)
          (funcall (lambda (x &key ((:y x))) x) 1) (funcall (lambda (t) 1) 1) (funcall (lambda (:a) 1) 1) (funcall (lambda (5) 1) 1)
          (funcall (lambda (&rest) 1)) (funcall (lambda (&rest a b) a)) (funcall (lambda (&key a &optional b) a))
          (funcall (lambda (&optional (a 1 b c)) a)) (funcall (lambda (&optional (a 1 b)) (list a b)))
          (funcall (lambda (&key a &allow-other-keys) a) :b 1 :a 2) (funcall (lambda (a . b) a) 1) (funcall (lambda x x) 1) (lambda)
          (funcall (lambda (&key ((:k v) 3 p) &aux (w v)) (list v p w)) :k 4)))
;; other names, declarations and operators
(mapcar #'evaluated
        '((block 5 1) (return-from nowhere 1) (go nowhere) (tagbody a a) (tagbody (go 5) (error "no") 5)
          (eval-when (:sometimes) 1) (eval-when 5 1) (eval-when (:execute) 1) (function 5) (function (car)) ((1 2) 3) (5 6) ("a")
          (locally (declare (special 5)) 1) (progn (declare (special x)) 1)
          (funcall (lambda (x) "text" (declare (ignorable x)) x) 1)))
;; macros
(mapcar #'evaluated '((when) (dolist (x) 1) (dolist x 1) (setf (car (list 1 2))) (defun) (do 5) (case)))

;; what was not reached does no harm, and what came before it was done
(let ((steps '())) (declare (special steps)) (list (evaluated '(if t 1 (if))) (evaluated '(progn (push 1 steps) (if) (push 2 steps))) steps))
(progn (eval '(defun malformed-inside (x) (if x (let ((y 1 2)) y) :fine))) (list (malformed-inside nil) (outcome (malformed-inside t))))

;; compiled
(list (outcome (if)) (outcome (let ((x 1 2)) x)) (outcome (let ((x 1) (x 2)) x)) (outcome (let ((t 1)) t)) (outcome (setq nil 1))
      (outcome (funcall (lambda (x x) x) 1 2)) (outcome (list 1 . 2)) (outcome ((1 2) 3)) (outcome (go nowhere))
      (outcome (return-from nowhere 1)) (outcome (let ((pi 3)) pi)) (outcome (when))
      (outcome (progn (declare (special x)) 1)) (outcome (flet ((f (x x) x)) (f 1 2))) (outcome (if t 1 (if))))
