;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;;; Browsing lexical environments and closures (D186).  ENVIRONMENT-BINDINGS lists what is visible
;;;; in an environment, innermost first, whichever of these holds it:
;;;;   an EVAL-ENV               interpreted code's environment (eval.lisp)
;;;;   a function                what it is closed over: an interpreted function's EVAL-ENV, or
;;;;                             compiled code's captured values, named by DBG1 (D184)
;;;;   a FRAME-ENVIRONMENT       the variables of a suspended compiled call, in the debugger
;;;;   a COMPILER-ENVIRONMENT    the list a macro gets as &ENVIRONMENT from the compiler (CLC)
;;;; The inspector (inspect.lisp) shows them as parts; the debugger's :ENV enters it.
;;;; WALK-ENVIRONMENT goes on into the closures bound in an environment, and theirs.
;;;; Compiled code keeps only the variables it uses, so its environments lack the others.

(defstruct (binding (:conc-name binding/) (:copier nil) (:predicate nil)
                    (:constructor make-binding (kind name value &key cell missing)))
  "A name's meaning in an environment. KIND is :VARIABLE, :SPECIAL, :SYMBOL-MACRO, :FUNCTION, :MACRO,
:BLOCK, :TAG or :DECLARATIONS. NAME is a string if it comes from DBG1. CELL is the cons whose CAR
holds an assignable variable. MISSING says why there is no value."
  (kind nil :read-only t) (name nil :read-only t) (value nil :read-only t) (cell nil :read-only t)
  (missing nil :read-only t) (shadowed? nil))

(defstruct (frame-environment (:conc-name frame-environment/) (:copier nil) (:predicate frame-environment?)
                              (:constructor make-frame-environment (name rbp pc)))
  "A call of the function NAME suspended at PC in this thread. Its words may be read only while LIVE?."
  (name nil :read-only t) (rbp nil :read-only t) (pc nil :read-only t) (live? t))

(defstruct (compiler-environment (:conc-name compiler-environment/) (:copier nil) (:predicate compiler-environment?)
                                 (:constructor make-compiler-environment (entries)))
  "An environment of the compiler: ENTRIES are lists of a kind, a name and the compiler's object."
  (entries nil :read-only t))

(set-structure-printer 'eval-env
  (lambda (env stream depth)
    (declare (ignore depth))
    (format stream "#<lexical environment of ~D variable~:P and ~D function~:P>"
            (length (eval-env/vars env)) (length (eval-env/funs env)))))
(set-structure-printer 'frame-environment
  (lambda (env stream depth)
    (declare (ignore depth))
    (format stream "#<environment of a call of ~S>" (frame-environment/name env))))
(set-structure-printer 'compiler-environment
  (lambda (env stream depth)
    (declare (ignore depth))
    (format stream "#<compiler environment of ~D entr~:@P>" (length (compiler-environment/entries env)))))

(defun variable-binding (name value &optional cell)
  "A lexical variable's binding; VALUE may be the unbound marker, before LABELS or the like sets it."
  (if (eq value (unbound-marker))
      (make-binding :variable name nil :cell cell :missing "unbound")
      (make-binding :variable name value :cell cell)))

(defun eval-env-bindings (env)
  "The bindings of interpreted code, each kind innermost first."
  (append
   (mapcar (lambda (entry)
             (let ((name (car entry)) (meaning (cdr entry)))
               (cond ((and (eq meaning :special) (boundp name)) (make-binding :special name (symbol-value name)))
                     ((eq meaning :special) (make-binding :special name nil :missing "unbound"))
                     ((eq (car meaning) :symbol-macro) (make-binding :symbol-macro name (cdr meaning)))
                     (t (variable-binding name (car meaning) meaning)))))
           (eval-env/vars env))
   (mapcar (lambda (entry)
             (let ((name (car entry)) (meaning (cdr entry)))
               (if (consp meaning)
                   (make-binding :macro name (cdr meaning))
                   (make-binding :function name meaning))))
           (eval-env/funs env))
   (mapcar (lambda (entry) (make-binding :block (car entry) nil :missing "an exit")) (eval-env/blocks env))
   ;; a tag's value: the forms after it
   (mapcar (lambda (entry) (make-binding :tag (car entry) (cddr entry))) (eval-env/tags env))))

(defun compiled-closure-bindings (function)
  "The values captured by compiled code. An odd DBG1 kind marks one kept in a cons, being assigned."
  (multiple-value-bind (entry end) (code-extent (%function-entry function))
    (let ((records (and entry (frame-records entry end))) (bindings nil))
      ;; a closure's words are its entry, its unit's constants, then the captures
      (do ((i 2 (1+ i))) ((>= i (%object-length function)) (nreverse bindings))
        (let* ((record (find-if (lambda (r) (and (= (ash (third r) -3) i) (<= 4 (logand (third r) 7) 5))) records))
               (word (%object-ref function i))
               (name (if record (cdddr record) (format nil "capture ~D" (- i 2)))))
          (push (if (and record (oddp (third record)))
                    (variable-binding name (car word) word)
                    (variable-binding name word))
                bindings))))))

(defun frame-bindings (frame)
  "The arguments, locals and captures live in a suspended call, innermost scope first."
  (unless (frame-environment/live? frame) (error "This call is no longer suspended in the debugger."))
  (let* ((rbp (frame-environment/rbp frame)) (pc (frame-environment/pc frame))
         (known? (and (frame-locations pc) (< (%frame-pointer) rbp (control-stack-high))))
         (count (and known? (%stack-object (- rbp 16))))
         (variables nil) (arguments nil))
    (when (and (typep count 'fixnum) (<= 0 count) (<= (+ rbp 16 (* 8 count)) (control-stack-high)))
      ;; an inner scope's records cover less code
      (dolist (record (stable-sort (frame-records pc (1+ pc)) #'< :key (lambda (r) (- (second r) (first r)))))
        (let* ((location (third record)) (name (cdddr record)) (index (ash (descriptor-location location) -3)))
          (cond ((<= 2 (logand location 7) 5)
                 (let ((word (%frame-variable-word rbp location)))
                   (push (if (oddp location) (variable-binding name (car word) word) (variable-binding name word))
                         variables)))
                ((and (= (logand location 7) 1) (< index count))
                 (push (variable-binding name (%frame-argument rbp count index (raw-location? location))) arguments)))))
      ;; a parameter in use has a slot too, which holds its current value
      (append (reverse variables)
              (remove-if (lambda (a) (find (binding/name a) variables :key #'binding/name :test #'equal))
                         (nreverse arguments))))))

(defun compiler-environment-bindings (environment)
  "The entries of a compiler environment, whose values are macros, expansions or the compiler's objects."
  (mapcar (lambda (entry)
            (let ((kind (first entry)))
              (make-binding (case kind (:var :variable) (:fun :function) (t kind)) (second entry) (third entry)
                            :missing (if (cddr entry) nil "special"))))
          (compiler-environment/entries environment)))

(defun mark-shadowed (bindings)
  "Mark each binding whose name has an earlier one in the same namespace. Return BINDINGS."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (b bindings bindings)
      (let ((key (cons (case (binding/kind b)
                         ((:variable :special :symbol-macro) :variable)
                         ((:function :macro) :function)
                         (t (binding/kind b)))
                       (binding/name b))))
        (unless (eq (binding/kind b) :declarations)
          (if (gethash key seen)
              (setf (binding/shadowed? b) t)
              (setf (gethash key seen) t)))))))

(defun environment-of (object)
  "The environment to look into for OBJECT: an interpreted function's own, else OBJECT itself."
  (let ((source (and (functionp object) (not (funcallable-instance? object)) (function-source object))))
    (if source (interpreted/env source) object)))

(defun environment-bindings (object)
  "The bindings visible in an environment, or in what a function is closed over, innermost first."
  (let ((env (environment-of object)))
    (mark-shadowed
     (cond ((null env) nil)
           ((eval-env? env) (eval-env-bindings env))
           ((frame-environment? env) (frame-bindings env))
           ((compiler-environment? env) (compiler-environment-bindings env))
           ;; a generic function's dispatch code is not the user's
           ((funcallable-instance? env) nil)
           ((functionp env) (compiled-closure-bindings env))
           (t (error 'type-error :datum object :expected-type '(or function eval-env)))))))

(defun walk-environment (function object)
  "Call FUNCTION with the kind, name, value and depth of each binding of OBJECT, an environment or a
function, innermost first. After a binding whose value is a closure or an environment come its own,
one deeper; each environment is entered once, so cycles end."
  (let ((entered (make-hash-table :test 'eq)))
    (labels ((walk (object depth)
               (let ((env (environment-of (if (listp object) (make-compiler-environment object) object))))
                 (unless (or (null env) (gethash env entered))
                   (setf (gethash env entered) t)
                   (dolist (b (environment-bindings env))
                     (let ((value (binding/value b)))
                       (funcall function (binding/kind b) (binding/name b) value depth)
                       (when (or (functionp value) (eval-env? value)) (walk value (1+ depth)))))))))
      (walk object 0)
      nil)))

(defun print-environment (object)
  "Print the bindings WALK-ENVIRONMENT finds in OBJECT as an indented tree."
  (let ((any? nil))
    (walk-environment (lambda (kind name value depth)
                        (setq any? t)
                        (fresh-line)
                        (dotimes (i (* 2 (1+ depth))) (write-char #\Space))
                        (format t "~:[~(~A~) ~;~*~]~A = " (eq kind :variable) kind name)
                        (debugger-value value)
                        (terpri))
                      object)
    (unless any? (format t "~&  No lexical bindings.~%"))))

(defun eval-in-scope (form object)
  "Evaluate FORM in the scope of OBJECT, a function or an environment, and return its values. Names
from DBG1 are taken in the current package. Compiled code shares only the cells of variables that are
both assigned and captured; report an assignment to another, which changes nothing there."
  (let ((env (environment-of object)))
    (if (or (null env) (eval-env? env))
        (eval-in-environment form env)
        (let ((vars nil) (copies nil))
          (when (compiler-environment? env) (error "A compiler environment has no values to evaluate forms with."))
          (dolist (b (environment-bindings env))
            (unless (binding/missing b)
              (let ((entry (cons (intern (string (binding/name b))) (or (binding/cell b) (list (binding/value b))))))
                (push entry vars)
                (unless (binding/cell b) (push (cons entry (binding/value b)) copies)))))
          (multiple-value-prog1 (eval-in-environment form (make-env (nreverse vars) nil nil nil))
            (dolist (copy copies)
              (unless (eq (cadr (car copy)) (cdr copy))
                (format t "~&; ~A was not changed: compiled code keeps it by value.~%" (caar copy)))))))))

(defun inspect-environment (object)
  "Inspect the lexical environment of a function, or one a macro got as its &ENVIRONMENT."
  (inspect (cond ((listp object) (make-compiler-environment object))
                 (t (or (environment-of object) (make-compiler-environment nil))))))

(defun frame-scope (frame)
  "The environment of the compiled code of FRAME, one of the debugger's.  Whoever makes it ends its life with the
frame's."
  (make-frame-environment (frame/name frame) (frame/rbp frame) (frame-pc frame)))

(defun call-with-frame-scope (frame kind receiver)
  "Call RECEIVER with the environment of FRAME, which can be read only until it returns."
  (multiple-value-bind (form environment) (if (eq kind :form) (frame-form frame) (values nil nil))
    (declare (ignore form))
    (if environment
        (funcall receiver environment)
        (let ((environment (frame-scope frame)))
          (unwind-protect (funcall receiver environment)
            (setf (frame-environment/live? environment) nil))))))

(defun interpreter-environment (frames)
  "The environment of the innermost interpreted code among FRAMES, or NIL. The interpreter's own
functions keep it in a variable."
  (dolist (frame frames nil)
    (let ((b (find-if (lambda (b) (eval-env? (binding/value b)))
                      (handler-case (frame-bindings (frame-scope frame))
                        (error () nil)))))
      (when b (return (binding/value b))))))

(import '(inspect-environment print-environment walk-environment) "COMMON-LISP-USER")
