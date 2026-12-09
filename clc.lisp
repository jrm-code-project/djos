;;; -*- mode: lisp; -*-
;;; CLC: the Common Lisp compiler (COMPILER.md, DECISIONS.md D38).
;;;
;;; Unlike the M1 subset compiler (compiler.lisp), CLC compiles Common Lisp: every special operator
;;; of CLHS 3.1.2.1.2.1, macros (global, MACROLET, SYMBOL-MACROLET), full ordinary lambda lists,
;;; multiple values, special variables with dynamic binding, and non-local exits (BLOCK/RETURN-FROM
;;; and TAGBODY/GO across closures, CATCH/THROW, UNWIND-PROTECT).  The standard macros and the
;;; library are Lisp source compiled by CLC itself (clc-runtime/).  It runs on the host as a cross
;;; compiler; its front end is written so that it can later run on the target.
;;;
;;; Pipeline: toplevel processing (COMPILE-FILE semantics: PROGN, EVAL-WHEN, DEFMACRO, ...) ->
;;; CONVERT (source -> IR tree, lexical environments, closure analysis) -> CG (IR -> LAP) -> COFF.
;;;
;;; Calling convention (an interim subset of REGISTERS.md 4-5, recorded in D38): the caller pushes
;;; every argument, first argument first, then calls with RAX = the function and RCX = the argument
;;; count as a fixnum; it pops the arguments after the return.  The callee returns the primary value
;;; in RDX (NIL for zero values) and the value count, as a fixnum, in RCX; when the count is not 1, all
;;; the values are also in the values buffer (static space).  All registers are caller-saved.
;;;
;;; A function object is a closure: header, length, raw entry, the unit's constant vector, then the
;;; closed-over values (or value cells, for variables that are both closed over and assigned).
;;; Frame: [RBP-8] the closure, [RBP-16] the argument count, [RBP-24] the constant vector, then
;;; variable and temporary slots, all tagged (zeroed at entry, so the collector's stack scan is safe).

(defpackage "DJOS-CLC"
  (:use "COMMON-LISP")
  (:export "COMPILE-UNIT-TO-LAP" "COMPILE-UNIT-TO-OBJECT" "READ-SOURCE-FILE" "*HOST-TO-TARGET-PACKAGES*"))

;;; Target internals: the runtime's own functions and the compiler's primitives live in DJOS-SYSTEM,
;;; on the host and on the target alike.
(defpackage "DJOS-SYSTEM"
  (:use "COMMON-LISP"))

;;; The metaobject protocol (D40): the runtime defines SB-MOP's own symbols, which the target's
;;; SB-MOP package exports as SBCL's does.
#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (do-external-symbols (s "SB-MOP")
    (unless (eq (symbol-package s) (find-package "COMMON-LISP")) (import s "DJOS-SYSTEM"))))

;;; Host package of user code; its symbols are COMMON-LISP-USER's on the target.
(defpackage "DJOS-CL-USER"
  (:use "COMMON-LISP"))

(in-package "DJOS-CLC")

(defparameter *host-to-target-packages*
  '(("DJOS-CL-USER" . "COMMON-LISP-USER"))
  "Host package names whose symbols belong to a differently named package on the target.")

(defun target-package-name (symbol)
  (let ((package (symbol-package symbol)))
    (and package
         (let ((name (package-name package)))
           (or (cdr (assoc name *host-to-target-packages* :test #'string=)) name)))))

(defun sys (name) (intern name "DJOS-SYSTEM"))

;;; ------------------------------------------------------------------------------------------
;;; Global compile-time environment

(defvar *macros* (make-hash-table :test #'eq) "symbol -> expander (lambda (form env)).")
(defvar *symbol-macros* (make-hash-table :test #'eq))
(defvar *specials* (make-hash-table :test #'eq) "Symbols proclaimed special.")
(defvar *constants* (make-hash-table :test #'eq) "symbol -> value of DEFCONSTANT.")
(defvar *setf-functions* (make-hash-table :test #'equal))

;;; On the target the compiler also sees the running image: its global specials, constants, symbol
;;; macros and macros are those of the image (CLC compiled them, or the runtime's own definitions
;;; made them), besides the ones noted while compiling.

(defun special-variable? (symbol)
  (or (gethash symbol *specials*)
      #-sbcl (and (symbolp symbol) (djos-system::%globally-special-p symbol))))

(defun global-constant (symbol)
  "The value of the global constant SYMBOL, and whether it is one."
  (multiple-value-bind (value found) (gethash symbol *constants*)
    (cond (found (values value t))
          #-sbcl
          ((and (symbolp symbol) symbol (not (eq symbol t)) (not (keywordp symbol))
                (logtest (djos-system::%symbol-flags symbol) 4) (boundp symbol))
           (values (symbol-value symbol) t))
          (t (values nil nil)))))

(defun global-symbol-macro (symbol)
  "The expansion of the global symbol macro SYMBOL, and whether it is one."
  (multiple-value-bind (expansion found) (gethash symbol *symbol-macros*)
    (cond (found (values expansion t))
          #-sbcl
          ((get symbol 'djos-system::%symbol-macro)
           (values (car (get symbol 'djos-system::%symbol-macro)) t))
          (t (values nil nil)))))

(defun global-macro-function (symbol)
  (or (gethash symbol *macros*)
      #-sbcl (macro-function symbol)))

;;; ------------------------------------------------------------------------------------------
;;; IR structures

(defstruct (var (:constructor make-var (name &optional special)))
  name special captured assigned owner (slot nil) ignorable)

(defstruct fn
  name parent body (free '()) (nreq 0) (nopt 0) rest-p raw label lambda-list compiled)

(defstruct blk name owner nonlocal idvar exit (base nil) (depth 0) ctx (entries 0))

(defstruct tb owner nonlocal idvar tags (base nil) (depth 0) resume (entries 0))

(defstruct tag name tb index label)

(defvar *current-fn* nil)
(defvar *ltv-forms* nil "Load-time-value forms of the unit: (slot-node . converted-form).")

(defun var-boxed? (var) (and (var-captured var) (var-assigned var) (not (var-special var))))

;;; ------------------------------------------------------------------------------------------
;;; Environments: a list of entries, innermost first.
;;;   (:var name var) (:fun name var) (:macro name expander) (:symbol-macro name expansion)
;;;   (:special name) (:block name blk) (:tag name tag) (:lambda fn) (:dynamic)

(defun lookup (kind name env)
  "The entry of KIND for NAME (EQ), the functions whose boundaries lie between it and the
reference (innermost first), and whether a dynamic-state boundary lies between them."
  (let ((crossed '()) (dynamic nil))
    (dolist (entry env (values nil crossed dynamic))
      (case (first entry)
        (:lambda (push (second entry) crossed))
        (:dynamic (setf dynamic t))
        (t (when (and (equal (second entry) name) ; function names may be (SETF F)
                      (or (eq (first entry) kind)
                          ;; a lexical variable binding shadows specials, symbol macros and so on
                          (and (member kind '(:var :symbol-macro :special))
                               (member (first entry) '(:var :symbol-macro :special)))
                          (and (member kind '(:fun :macro))
                               (member (first entry) '(:fun :macro)))))
             (return (values entry (nreverse crossed) dynamic))))))))

(defun note-capture (var crossed)
  "VAR is referenced from inside the functions CROSSED: each of them closes over it."
  (when crossed
    (setf (var-captured var) t)
    (dolist (fn crossed)
      (unless (member var (fn-free fn))
        (setf (fn-free fn) (append (fn-free fn) (list var)))))))

;;; ------------------------------------------------------------------------------------------
;;; Bodies and declarations

(defun parse-body (body &optional documentation-allowed)
  "Declarations, forms and documentation string of BODY."
  (let ((decls '()) (doc nil))
    (loop
      (cond ((and (consp (first body)) (eq (car (first body)) 'declare))
             (setf decls (append decls (cdr (pop body)))))
            ((and documentation-allowed (stringp (first body)) (rest body) (null doc))
             (setf doc (pop body)))
            (t (return (values decls body doc)))))))

(defun declared-specials (decls)
  (loop for d in decls
        when (and (consp d) (eq (car d) 'special)) append (cdr d)))

(defun special-binding? (name specials)
  (or (member name specials) (special-variable? name)))

;;; ------------------------------------------------------------------------------------------
;;; Macroexpansion

(defun macro-function-in (symbol env)
  (multiple-value-bind (entry) (lookup :macro symbol env)
    (cond ((and entry (eq (first entry) :macro)) (third entry))
          (entry nil)
          (t (global-macro-function symbol)))))

(defun expand-macro-form (expander form env)
  "The expansion of FORM; if the expander signals an error (a malformed form), code that signals a
PROGRAM-ERROR when it runs instead, as a compiler does for a form it cannot compile."
  (handler-case (funcall expander form env)
    (error (e)
      (let ((message (or (ignore-errors (princ-to-string e)) "error while expanding a macro")))
        (format *error-output* "~&; CLC: expanding ~S signalled: ~A~%" (if (consp form) (car form) form) message)
        `(error ',(sys "SIMPLE-PROGRAM-ERROR") :format-control "~A" :format-arguments '(,message))))))

(defun clc-macroexpand-1 (form env)
  (cond ((symbolp form)
         (multiple-value-bind (entry) (lookup :symbol-macro form env)
           (cond ((and entry (eq (first entry) :symbol-macro)) (values (third entry) t))
                 (entry (values form nil))
                 ((nth-value 1 (global-symbol-macro form))
                  (values (global-symbol-macro form) t))
                 (t (values form nil)))))
        ((and (consp form) (symbolp (car form)))
         (let ((expander (macro-function-in (car form) env)))
           (if expander
               (values (expand-macro-form expander form env) t)
               (values form nil))))
        (t (values form nil))))

(defun clc-macroexpand (form env)
  (let ((expanded nil))
    (loop (multiple-value-bind (new more) (clc-macroexpand-1 form env)
            (unless more (return (values form expanded)))
            (setf form new expanded t)))))

(defvar *expander-sources* (make-hash-table :test #'eq #+sbcl :weakness #+sbcl :key)
  "Host macro expander -> (source-lambda local-macro-environment), for compiling it for the target.")

(defun macro-lambda (lambda-list body &optional (name nil name-p) lexical-env)
  "A host expander (lambda (form env)) for a macro lambda list (with &whole, &environment); the
body is in an implicit block NAME.  LEXICAL-ENV is the environment of a MACROLET: its symbol
macros are visible to the expander (CLHS MACROLET)."
  (let ((form (gensym "FORM")) (env (gensym "ENV")) (whole nil) (environment nil) (ll '()))
    (loop while lambda-list
          do (if (atom lambda-list)
                 ;; a dotted tail is &rest
                 (setf ll (append ll (list '&rest lambda-list)) lambda-list nil)
                 (let ((item (pop lambda-list)))
                   (cond ((eq item '&whole) (setf whole (pop lambda-list)))
                         ((eq item '&environment) (setf environment (pop lambda-list)))
                         (t (setf ll (append ll (list item))))))))
    (multiple-value-bind (decls forms) (parse-body body t)
      (let* ((body-forms (if name-p `((block ,name ,@forms)) forms))
             (inner `(destructuring-bind ,ll (cdr ,form)
                       (declare ,@(remove-if-not (lambda (d) (and (consp d) (member (car d) '(ignore ignorable special type))))
                                                 decls))
                       ,@body-forms))
             ;; &whole may be a destructuring pattern
             (inner (if (consp whole) `(destructuring-bind ,whole ,form ,inner) inner))
             (symbol-macros (let ((seen '()) (result '()))
                              (dolist (entry lexical-env (nreverse result))
                                (when (and (consp entry) (member (first entry) '(:var :symbol-macro))
                                           (symbolp (second entry)) (not (member (second entry) seen)))
                                  (push (second entry) seen)
                                  (when (eq (first entry) :symbol-macro)
                                    (push (list (second entry) (third entry)) result))))))
             (inner (if symbol-macros `(symbol-macrolet ,symbol-macros ,inner) inner))
             (source `(lambda (,form ,env)
                        (declare (ignorable ,form ,env))
                        (let (,@(when (and whole (symbolp whole)) `((,whole ,form)))
                              ,@(when environment `((,environment ,env))))
                          ,inner)))
             (expander (compile nil `(lambda (,form ,env)
                                       (declare (ignorable ,form ,env))
                                       (let (,@(when (and whole (symbolp whole)) `((,whole ,form)))
                                             ,@(when environment `((,environment ,env))))
                                         ,(host-form inner))))))
        ;; the target can have this expander too, should it become a literal (MACRO-FUNCTION of a
        ;; local macro, quoted into code): its source and the local macros it may use
        (setf (gethash expander *expander-sources*)
              (list source (remove-if-not (lambda (entry) (and (consp entry) (member (first entry) '(:macro :symbol-macro))))
                                          lexical-env)))
        expander))))

(defun define-host-macro (name lambda-list body)
  (setf (gethash name *macros*) (macro-lambda lambda-list body name))
  name)

;;; ------------------------------------------------------------------------------------------
;;; Quasiquote (the host reader's: SBCL reads `x as (SB-INT:QUASIQUOTE x) with comma structures;
;;; the target's reader expands backquote as it reads, so on the target there are none)

(defun comma? (x) #+sbcl (typep x 'sb-impl::comma) #-sbcl (progn x nil))
(defun comma-kind (x) #+sbcl (sb-impl::comma-kind x) #-sbcl (progn x 0))
(defun comma-expr (x) #+sbcl (sb-impl::comma-expr x) #-sbcl x)
(defun make-comma (expr kind) #+sbcl (sb-impl::unquote expr kind) #-sbcl (progn kind expr))
(defun quasiquote-form? (x) (and (consp x) #+sbcl (eq (car x) 'sb-int:quasiquote) #-sbcl nil))

(defun qq-expand (x)
  (cond ((comma? x)
         (if (zerop (comma-kind x))
             (comma-expr x)
             (error ",@ or ,. outside a list: ~S" x)))
        ((quasiquote-form? x)
         (qq-expand (qq-expand (second x))))
        ((consp x)
         (let ((items '()) (tail x))
           (loop while (consp tail)
                 do (let ((item (car tail)))
                      (push (if (and (comma? item) (plusp (comma-kind item)))
                                (list :splice (comma-expr item))
                                (list :one (qq-expand item)))
                            items))
                    (setf tail (cdr tail))
                    (when (comma? tail)
                      (return)))
           (let ((result (cond ((null tail) nil)
                               ((comma? tail) (comma-expr tail))
                               (t (list 'quote tail)))))
             (dolist (item items result)
               (setf result
                     (if (eq (first item) :splice)
                         (if (null result) (second item) `(append ,(second item) ,result))
                         (if (null result) `(list ,(second item)) `(cons ,(second item) ,result))))))))
        ((simple-vector-p x) `(coerce ,(qq-expand (coerce x 'list)) 'simple-vector))
        ((or (symbolp x) (consp x)) (list 'quote x))
        (t x)))

;;; ------------------------------------------------------------------------------------------
;;; Conversion: source form -> IR
;;;
;;; IR nodes are lists headed by a keyword:
;;;   (:const object) (:ref var) (:set var node) (:gref symbol) (:gset symbol node)
;;;   (:if test then else) (:seq node...) (:bind vars inits body) (:mvbind vars form body)
;;;   (:closure fn) (:call fnode args) (:gcall symbol args) (:gfun symbol) (:prim name args)
;;;   (:block blk body) (:return blk idnode value) (:tagbody tb items) (:go tag idnode)
;;;   (:catch tag body) (:throw tag value) (:uwp protected cleanup)
;;;   (:mvcall fnode args) (:mvprog1 first rest) (:progv symbols values body) (:const-slot k)

(defun const (x)
  ;; a literal pathname is rebuilt from its namestring when evaluated (pathnames are not dumpable)
  (cond ((pathnamep x)
         (list :gcall 'parse-namestring (list (list :const (namestring x)))))
        ((and (typep x 'class) (class-name x) (eq (find-class (class-name x) nil) x))
         ;; a literal class (from #. in the source) is looked up by name
         (list :gcall 'find-class (list (list :const (class-name x)))))
        ((and (arrayp x) (not (simple-vector-p x)) (not (stringp x)))
         ;; a multidimensional or specialised array literal: rebuilt from its contents when evaluated
         (labels ((contents (dims index)
                    (if (null dims)
                        (row-major-aref x index)
                        (let ((step (reduce #'* (cdr dims))))
                          (loop for i below (car dims) collect (contents (cdr dims) (+ index (* i step))))))))
           (list :gcall 'make-array
                 (list (list :const (array-dimensions x)) (list :const :element-type)
                       (list :const (array-element-type x)) (list :const :initial-contents)
                       (const (contents (array-dimensions x) 0))))))
        ((and (or (consp x) (simple-vector-p x)) (rebuilt-literal-inside? x))
         ;; a list or vector holding such a literal: built by code too
         (if (consp x)
             (list :gcall 'cons (list (const (car x)) (const (cdr x))))
             (list :gcall 'coerce (list (const (coerce x 'list)) (list :const 'simple-vector)))))
        (t (list :const x))))

(defun rebuilt-literal-inside? (x)
  "True if the list or vector X holds a literal CONST rebuilds with code (a pathname, or an array
other than a simple vector or a string)."
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((walk (y)
               (cond ((or (pathnamep y) (typep y 'class)) t)
                     ((and (arrayp y) (not (simple-vector-p y)) (not (stringp y))) t)
                     ((gethash y seen) nil)
                     ((consp y) (setf (gethash y seen) t) (or (walk (car y)) (walk (cdr y))))
                     ((simple-vector-p y) (setf (gethash y seen) t) (some #'walk y))
                     (t nil))))
      (walk x))))
(defparameter +nil-node+ '(:const nil))

(defvar *special-operators* (make-hash-table :test #'eq))

(defmacro define-special (name (form env) &body body)
  `(setf (gethash ',name *special-operators*) (lambda (,form ,env) ,@body)))

(defvar *primitives* (make-hash-table :test #'eq) "symbol -> (min-args max-args emitter)")

(defun primitive? (symbol nargs)
  (let ((p (gethash symbol *primitives*)))
    (and p (<= (first p) nargs) (or (null (second p)) (<= nargs (second p))))))

(defun convert-body (forms env)
  (cond ((null forms) +nil-node+)
        ((null (rest forms)) (convert (first forms) env))
        (t (cons :seq (mapcar (lambda (f) (convert f env)) forms)))))

(defun convert (form env)
  (cond ((null form) +nil-node+)
        ((eq form t) (const t))
        ((keywordp form) (const form))
        ((symbolp form) (convert-symbol form env))
        ((host-global-function-name form) (convert-global-function-literal form env))
        ((packagep form) (convert-package-literal form env))
        ((gethash form *expander-sources*) (convert-expander-literal form))
        ((atom form) (const form))
        ((and (consp (car form)) (eq (caar form) 'lambda))
         (convert `(funcall ,(car form) ,@(cdr form)) env))
        ((not (symbolp (car form))) (error "Illegal function call ~S" form))
        ((quasiquote-form? form) (convert (qq-expand (second form)) env))
        (t (convert-compound form env))))

(defun convert-symbol (symbol env)
  (multiple-value-bind (entry crossed) (lookup :var symbol env)
    (cond ((and entry (eq (first entry) :var))
           (let ((var (third entry)))
             (if (var-special var)
                 (list :gref symbol)
                 (progn (note-capture var crossed) (list :ref var)))))
          ((and entry (eq (first entry) :symbol-macro)) (convert (third entry) env))
          (entry (list :gref symbol))       ; locally declared special
          ((nth-value 1 (global-symbol-macro symbol)) (convert (global-symbol-macro symbol) env))
          ((nth-value 1 (global-constant symbol))
           (let ((value (global-constant symbol)))
             (if (or (numberp value) (characterp value) (symbolp value) (stringp value))
                 (const value)
                 (list :gref symbol))))
          (t (list :gref symbol)))))

(defun convert-compound (form env)
  (let ((op (car form)))
    (multiple-value-bind (entry crossed) (lookup :fun op env)
      (cond ((and entry (eq (first entry) :fun))
             (let ((var (third entry)))
               (note-capture var crossed)
               (list :call (list :ref var) (mapcar (lambda (a) (convert a env)) (cdr form)))))
            ((and entry (eq (first entry) :macro))
             (convert (expand-macro-form (third entry) form env) env))
            ((gethash op *special-operators*)
             (funcall (gethash op *special-operators*) form env))
            ((global-macro-function op)
             (convert (expand-macro-form (global-macro-function op) form env) env))
            ((primitive? op (length (cdr form)))
             (list :prim op (mapcar (lambda (a) (convert a env)) (cdr form))))
            (t (list :gcall op (mapcar (lambda (a) (convert a env)) (cdr form))))))))

;;; ---- the special operators

(define-special quote (form env)
  (cond ((host-global-function-name (second form)) (convert-global-function-literal (second form) env))
        ((packagep (second form)) (convert-package-literal (second form) env))
        ((and (functionp (second form)) (gethash (second form) *expander-sources*))
         (convert-expander-literal (second form)))
        (t (const (unquasiquote (second form))))))

;;; A function is no externalizable object (CLHS 3.2.4), but a literal one that is the global
;;; definition of a name on the host (#.(SYMBOL-FUNCTION 'F) read while the unit's forms are also
;;; evaluated on the host) stands for that name's definition on the target, fetched where it is used
(defun host-global-function-name (x)
  (and (functionp x)
       (let ((name (nth-value 2 (function-lambda-expression x))))
         (and (or (and (symbolp name) name) (and (consp name) (eq (car name) 'setf) (symbolp (second name))))
              (fboundp name) (not (and (symbolp name) (or (macro-function name) (special-operator-p name))))
              (eq (fdefinition name) x)
              name))))

(defun convert-global-function-literal (x env)
  (convert `(fdefinition ',(host-global-function-name x)) env))

;;; A literal package (a macro may splice one into its expansion, as ansi-test's DEF-PPRINT-TEST
;;; does): the target package of that name, looked up when the code runs
(defun convert-package-literal (x env)
  (let ((name (package-name x)))
    (convert `(find-package ,(or (cdr (assoc name *host-to-target-packages* :test #'string=)) name)) env)))

;;; A literal host expander of a local macro (MACRO-FUNCTION with a MACROLET's environment, quoted
;;; into the expansion): the same expander compiled for the target, from its source.  A MACROLET's
;;; expander is defined in the null lexical environment but for local macro definitions (CLHS
;;; MACROLET), so only those come along; one closure per evaluation, as a function literal is one
;;; object per evaluation of its code
(defun convert-expander-literal (x)
  (destructuring-bind (source macros) (gethash x *expander-sources*)
    (convert `(function ,source) macros)))

(defun contains-quasiquote? (x)
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((walk (x)
               (cond ((or (comma? x) (quasiquote-form? x)) t)
                     ((and (consp x) (not (gethash x seen)))
                      (setf (gethash x seen) t)
                      (or (walk (car x)) (walk (cdr x))))
                     ((and (simple-vector-p x) (not (gethash x seen)))
                      (setf (gethash x seen) t)
                      (some #'walk x))
                     (t nil))))
      (walk x))))

(defun unquasiquote (x)
  "Quoted data X with the host reader's quasiquote structures replaced by their expansions, as
the target reader expands backquote (code quoted for EVAL on the target)."
  (if (contains-quasiquote? x)
      (labels ((walk (x)
                 (cond ((quasiquote-form? x) (walk (qq-expand (second x))))
                       ((consp x) (cons (walk (car x)) (walk (cdr x))))
                       ((simple-vector-p x) (map 'simple-vector #'walk x))
                       (t x))))
        (walk x))
      x))

(define-special if (form env)
  (list :if (convert (second form) env) (convert (third form) env) (convert (fourth form) env)))

(define-special progn (form env)
  (convert-body (cdr form) env))

(define-special setq (form env)
  (let ((pairs (cdr form)) (nodes '()))
    (loop while pairs
          do (let ((name (pop pairs)) (value (pop pairs)))
               (push (convert-setq name value env) nodes)))
    (cond ((null nodes) +nil-node+)
          ((null (rest nodes)) (first nodes))
          (t (cons :seq (nreverse nodes))))))

(defun convert-setq (name value env)
  (multiple-value-bind (entry crossed) (lookup :var name env)
    (cond ((and entry (eq (first entry) :var) (not (var-special (third entry))))
           (let ((var (third entry)))
             (note-capture var crossed)
             (setf (var-assigned var) t)
             (list :set var (convert value env))))
          ((and entry (eq (first entry) :symbol-macro))
           (convert `(setf ,(third entry) ,value) env))
          ((and (null entry) (nth-value 1 (global-symbol-macro name)))
           (convert `(setf ,(global-symbol-macro name) ,value) env))
          (t (list :gset name (convert value env))))))

(defun bind-environment (vars env specials)
  "ENV extended with VARS and the free special declarations SPECIALS; a dynamic boundary if any
of the variables is special."
  (let ((env env))
    (dolist (v vars) (push (list :var (var-name v) v) env))
    (dolist (s specials)
      (unless (find s vars :key #'var-name) (push (list :special s) env)))
    (when (some #'var-special vars) (push (list :dynamic) env))
    env))

(defun new-var (name specials)
  (let ((v (make-var name (and (special-binding? name specials) t))))
    (setf (var-owner v) *current-fn*)
    v))

(define-special let (form env)
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (let* ((specials (declared-specials decls))
           (bindings (second form))
           (names (mapcar (lambda (b) (if (consp b) (first b) b)) bindings))
           (inits (mapcar (lambda (b) (if (and (consp b) (rest b)) (convert (second b) env) +nil-node+)) bindings))
           (vars (mapcar (lambda (n) (new-var n specials)) names)))
      (list :bind vars inits (convert-body body (bind-environment vars env specials))))))

(define-special let* (form env)
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (convert-let* (second form) body (declared-specials decls) env)))

(defun convert-let* (bindings body specials env)
  (if (null bindings)
      (convert-body body (bind-environment '() env specials))
      (let* ((b (first bindings))
             (name (if (consp b) (first b) b))
             (init (if (and (consp b) (rest b)) (convert (second b) env) +nil-node+))
             (var (new-var name specials))
             (inner (bind-environment (list var) env '())))
        (list :bind (list var) (list init) (convert-let* (rest bindings) body specials inner)))))

(define-special djos-system::%target-code (form env)
  ;; like PROGN, but at toplevel never evaluated by the host, even in compile-time-too mode
  (convert-body (cdr form) env))

(define-special locally (form env)
  (multiple-value-bind (decls body) (parse-body (cdr form))
    (convert-body body (bind-environment '() env (declared-specials decls)))))

(define-special the (form env)
  (convert (third form) env))

(define-special eval-when (form env)
  (if (intersection (second form) '(:execute eval))
      (convert-body (cddr form) env)
      +nil-node+))

(define-special block (form env)
  (let* ((blk (make-blk :name (second form) :owner *current-fn*))
         (body (convert-body (cddr form) (cons (list :block (second form) blk) env))))
    (list :block blk body)))

(define-special return-from (form env)
  (multiple-value-bind (entry crossed dynamic) (lookup :block (second form) env)
    (unless entry (error "RETURN-FROM unknown block ~S" (second form)))
    (let ((blk (third entry)))
      (when (or crossed dynamic) (setf (blk-nonlocal blk) t))
      (list :return blk (and (or crossed dynamic) (id-reference blk crossed))
            (convert (third form) env)))))

(defun id-reference (thing crossed)
  "A :REF node for the identity variable of the block or tagbody THING, closed over by CROSSED."
  (let ((var (if (blk-p thing) (blk-idvar thing) (tb-idvar thing))))
    (unless var
      (setf var (make-var (gensym "EXIT")))
      (setf (var-owner var) (if (blk-p thing) (blk-owner thing) (tb-owner thing)))
      (if (blk-p thing) (setf (blk-idvar thing) var) (setf (tb-idvar thing) var)))
    (note-capture var crossed)
    (list :ref var)))

(define-special tagbody (form env)
  (let* ((tb (make-tb :owner *current-fn*))
         (index -1)
         (tags (loop for item in (cdr form)
                     when (or (symbolp item) (integerp item))
                       collect (make-tag :name item :tb tb :index (incf index))))
         (env (append (mapcar (lambda (tag) (list :tag (tag-name tag) tag)) tags) env)))
    (setf (tb-tags tb) tags)
    (list :tagbody tb
          (loop for item in (cdr form)
                collect (if (or (symbolp item) (integerp item))
                            (find item tags :key #'tag-name)
                            (convert item env))))))

(define-special go (form env)
  (multiple-value-bind (entry crossed dynamic)
      (let ((name (second form)))
        ;; tags are compared with EQL: integers are tags too
        (let ((crossed '()) (dynamic nil))
          (dolist (e env (values nil crossed dynamic))
            (case (first e)
              (:lambda (push (second e) crossed))
              (:dynamic (setf dynamic t))
              (:tag (when (eql (second e) name) (return (values e (nreverse crossed) dynamic))))))))
    (unless entry (error "GO to unknown tag ~S" (second form)))
    (let* ((tag (third entry)) (tb (tag-tb tag)))
      (when (or crossed dynamic) (setf (tb-nonlocal tb) t))
      (list :go tag (and (or crossed dynamic) (id-reference tb crossed))))))

(define-special catch (form env)
  (list :catch (convert (second form) env) (convert-body (cddr form) (cons (list :dynamic) env))))

(define-special throw (form env)
  (list :throw (convert (second form) env) (convert (third form) env)))

(define-special unwind-protect (form env)
  (list :uwp (convert (second form) (cons (list :dynamic) env))
        (convert-body (cddr form) env)))

(define-special multiple-value-call (form env)
  (list :mvcall (convert-function-designator (second form) env)
        (mapcar (lambda (f) (convert f env)) (cddr form))))

(define-special multiple-value-prog1 (form env)
  (list :mvprog1 (convert (second form) env) (convert-body (cddr form) env)))

(define-special progv (form env)
  (list :progv (convert (second form) env) (convert (third form) env)
        (convert-body (cdddr form) (cons (list :dynamic) env))))

(define-special load-time-value (form env)
  (declare (ignore env))
  ;; a constant slot of the unit, set when the toplevel form containing this one is loaded
  (let* ((placeholder (list :ltv))
         (k (progn (push placeholder *unit-constant-list*)
                   (setf (gethash placeholder *unit-constants*) (hash-table-count *unit-constants*))))
         (node (list :const-slot k)))
    (push (cons node (second form)) *ltv-forms*)
    node))

(defun add-toplevel-node (node)
  "Adds NODE to the unit's toplevel code, preceded by the load-time-value forms it contains."
  (let ((inits '()))
    (loop while *ltv-forms*
          do (destructuring-bind (ltv . form) (pop *ltv-forms*)
               (push (list :set-const-slot (second ltv) (convert form nil)) inits)))
    (dolist (i (reverse inits)) (push i *toplevel-nodes*))
    (push node *toplevel-nodes*)))

(define-special function (form env)
  (let ((name (second form)))
    (cond ((and (consp name) (eq (car name) 'lambda))
           (convert-lambda (second name) (cddr name) env nil))
          ((and (consp name) (eq (car name) (sys "NAMED-LAMBDA")))
           (convert-lambda (third name) (cdddr name) env (second name)))
          ((and (consp name) (eq (car name) 'setf) (not (lookup :fun name env)))
           (list :gfun (setf-function-symbol (second name))))
          (t (multiple-value-bind (entry crossed) (lookup :fun name env)
               (if (and entry (eq (first entry) :fun))
                   (progn (note-capture (third entry) crossed) (list :ref (third entry)))
                   (list :gfun name)))))))

(defun setf-function-symbol (name)
  "The symbol whose function cell holds #'(SETF NAME): |(SETF name)| in the name's package."
  (or (gethash name *setf-functions*)
      (setf (gethash name *setf-functions*)
            ;; the same name %SETF-FUNCTION-SYMBOL computes on the target
            (let ((package (target-package-name name)))
              (intern (if (member package '(nil "COMMON-LISP" "DJOS-SYSTEM") :test #'equal)
                          (format nil "(SETF ~A)" (symbol-name name))
                          (format nil "(SETF ~A::~A)" package (symbol-name name)))
                      (find-package "DJOS-SYSTEM"))))))

(defun convert-function-designator (form env)
  (convert form env))

(defun local-function-body (name body)
  "BODY of the local function NAME inside the implicit block NAME (the second element of a
(SETF F) name), its declarations kept outside."
  (multiple-value-bind (decls forms) (parse-body body t)
    `(,@(when decls `((declare ,@decls))) (block ,(if (consp name) (second name) name) ,@forms))))

(define-special flet (form env)
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (let* ((definitions (second form))
           (vars (mapcar (lambda (d) (let ((v (make-var (first d)))) (setf (var-owner v) *current-fn*) v)) definitions))
           (closures (mapcar (lambda (d) (convert-lambda (second d) (local-function-body (first d) (cddr d)) env (first d))) definitions))
           (inner (append (mapcar (lambda (v) (list :fun (var-name v) v)) vars) env)))
      (list :bind vars closures
            (convert-body body (bind-environment '() inner (declared-specials decls)))))))

(define-special labels (form env)
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (let* ((definitions (second form))
           (vars (mapcar (lambda (d) (let ((v (make-var (first d)))) (setf (var-owner v) *current-fn*) v)) definitions))
           (inner (append (mapcar (lambda (v) (list :fun (var-name v) v)) vars) env))
           (closures (mapcar (lambda (d) (convert-lambda (second d) (local-function-body (first d) (cddr d)) inner (first d))) definitions)))
      ;; each function is created in the scope of all of them; the variables are assigned once
      (dolist (v vars) (setf (var-assigned v) t))
      (list :bind vars (mapcar (lambda (v) (declare (ignore v)) +nil-node+) vars)
            (cons :seq (append (mapcar (lambda (v c) (list :set v c)) vars closures)
                               (list (convert-body body (bind-environment '() inner (declared-specials decls))))))))))

(define-special macrolet (form env)
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (let ((inner (append (mapcar (lambda (d) (list :macro (first d) (macro-lambda (second d) (cddr d) (first d) env)))
                                 (second form))
                         env)))
      (convert-body body (bind-environment '() inner (declared-specials decls))))))

(define-special symbol-macrolet (form env)
  (multiple-value-bind (decls body) (parse-body (cddr form))
    ;; a special variable or constant cannot be a symbol macro, nor declared special in one
    (let ((bad (find-if (lambda (name) (or (special-variable? name) (nth-value 1 (global-constant name))
                                           (member name (declared-specials decls))
                                           (keywordp name) (member name '(t nil))))
                        (mapcar #'first (second form)))))
      (if bad
          (convert `(error ',(sys "SIMPLE-PROGRAM-ERROR") :format-control "~S cannot be a symbol macro."
                           :format-arguments '(,bad))
                   env)
          (let ((inner (append (mapcar (lambda (d) (list :symbol-macro (first d) (second d))) (second form)) env)))
            (convert-body body (bind-environment '() inner (declared-specials decls))))))))

;;; Not special operators in CL, but special to CLC.

(define-special funcall (form env)
  (let ((f (second form)))
    (cond ((null (cdr form))
           ;; (FUNCALL) is a call with too few arguments
           (convert '(error 'program-error) env))
          ((and (consp f) (eq (car f) 'function) (symbolp (second f))
                (not (lookup :fun (second f) env)))
           (convert `(,(second f) ,@(cddr form)) env))
          (t (list :call (convert f env) (mapcar (lambda (a) (convert a env)) (cddr form)))))))

(define-special lambda (form env)
  (convert `(function ,form) env))

(define-special multiple-value-bind (form env)
  ;; (multiple-value-bind (var...) values-form decl* form*)
  (multiple-value-bind (decls body) (parse-body (cdddr form))
    (let* ((specials (declared-specials decls))
           (vars (mapcar (lambda (n) (new-var n specials)) (second form))))
      (list :mvbind vars (convert (third form) env)
            (convert-body body (bind-environment vars env specials))))))

(define-special values (form env)
  (list :prim 'values (mapcar (lambda (a) (convert a env)) (cdr form))))

;;; ---- lambda

(defun parse-lambda-list (lambda-list)
  "Required, optional ((name init supplied)...), rest, key-p, keys (((keyword name) init supplied)...),
allow-other-keys, aux ((name init)...)."
  (let ((state :required) required optional rest key-p keys allow aux)
    (dolist (item lambda-list)
      (case item
        (&optional (setf state :optional))
        ((&rest &body) (setf state :rest))
        (&key (setf state :key key-p t))
        (&allow-other-keys (setf allow t))
        (&aux (setf state :aux))
        (t (ecase state
             (:required (push item required))
             (:optional (push (if (consp item)
                                  (list (first item) (second item) (third item))
                                  (list item nil nil))
                              optional))
             (:rest (setf rest item))
             (:key (push (let* ((spec (if (consp item) (first item) item))
                                (name (if (consp spec) (second spec) spec))
                                (keyword (if (consp spec) (first spec) (intern (symbol-name spec) "KEYWORD"))))
                           (list (list keyword name)
                                 (and (consp item) (second item))
                                 (and (consp item) (third item))))
                         keys))
             (:aux (push (if (consp item) (list (first item) (second item)) (list item nil)) aux))))))
    (values (nreverse required) (nreverse optional) rest key-p (nreverse keys) allow (nreverse aux))))

(defun convert-lambda (lambda-list body env name &key raw)
  "A (:closure fn) node for (lambda LAMBDA-LIST . BODY) in ENV."
  (let* ((fn (make-fn :name name :parent *current-fn* :raw raw :lambda-list lambda-list))
         (*current-fn* fn))
    (multiple-value-bind (required optional rest key-p keys allow aux) (parse-lambda-list lambda-list)
      (multiple-value-bind (decls forms doc) (parse-body body t)
        (declare (ignore doc))
        (setf (fn-nreq fn) (length required)
              (fn-nopt fn) (length optional)
              (fn-rest-p fn) (or (and rest t) key-p))
        (let* ((index -1)
               (keys-var (and key-p (or rest (gensym "KEYS"))))
               (bindings
                 (append
                  (mapcar (lambda (r) `(,r (,(sys "%ARG") ,(incf index)))) required)
                  (loop for (o init supplied) in optional
                        for i = (incf index)
                        collect `(,o (if (,(sys "%ARG-SUPPLIED-P") ,i) (,(sys "%ARG") ,i) ,init))
                        when supplied collect `(,supplied (,(sys "%ARG-SUPPLIED-P") ,i)))
                  (when (or rest key-p) `((,(or rest keys-var) (,(sys "%REST-LIST") ,(incf index)))))
                  (when key-p
                    `((,(gensym "CHECK") (,(sys "%CHECK-KEYS") ,keys-var
                                           ',(mapcar #'caar keys) ,(if allow 't 'nil)))))
                  (loop for ((keyword name) init supplied) in keys
                        for cell = (gensym "CELL")
                        collect `(,cell (,(sys "%KEY-CELL") ,keys-var ',keyword))
                        collect `(,name (if ,cell (car (cdr ,cell)) ,init))
                        when supplied collect `(,supplied (if ,cell t nil)))
                  aux))
               (inner (cons (list :lambda fn) env)))
          (setf (fn-body fn)
                (convert `(let* ,bindings (declare ,@decls) ,@forms) inner)))))
    (list :closure fn)))

;;; ------------------------------------------------------------------------------------------
;;; Toplevel forms (CLHS 3.2.3.1)

(defvar *toplevel-nodes* nil)
(defvar *toplevel-fn* nil)

(defun host-eval (form)
  (eval (host-form form)))

(defun host-macroexpand-1 (form &optional env) (clc-macroexpand-1 form env))
(defun host-macroexpand (form &optional env)
  (let ((expanded-any nil))
    (loop (multiple-value-bind (new expanded) (clc-macroexpand-1 form env)
            (unless expanded (return (values form expanded-any)))
            (setf form new expanded-any t)))))
(defun host-get-setf-expansion (place &optional env)
  (funcall (find-symbol "%SETF-EXPANSION" "DJOS-SYSTEM") place env))

(defun host-macro-function (symbol &optional env) (macro-function-in symbol env))
(defun host-upgraded-array-element-type (type &optional env)
  (declare (ignore env)) (upgraded-array-element-type type))
(defun host-upgraded-complex-part-type (type &optional env)
  (declare (ignore env)) (upgraded-complex-part-type type))
(defun host-typep (object type &optional env) (declare (ignore env)) (typep object type))
(defun host-subtypep (a b &optional env) (declare (ignore env)) (subtypep a b))
(defun host-constantp (form &optional env) (declare (ignore env)) (constantp form))
(defun host-compiler-macro-function (name &optional env) (declare (ignore env)) (compiler-macro-function name))

(defparameter *host-environment-functions*
  '((macroexpand . host-macroexpand) (macroexpand-1 . host-macroexpand-1)
    (get-setf-expansion . host-get-setf-expansion) (macro-function . host-macro-function)
    (upgraded-array-element-type . host-upgraded-array-element-type)
    (upgraded-complex-part-type . host-upgraded-complex-part-type)
    (typep . host-typep) (subtypep . host-subtypep) (constantp . host-constantp)
    (compiler-macro-function . host-compiler-macro-function))
  "CL functions that take a lexical environment: code the host evaluates calls CLC's versions,
since the environments it receives are CLC's.")

(defun host-form (form)
  "FORM as the host evaluates it: calls of the CL functions that take a lexical environment (the
head of a call, or #'NAME) go to CLC's versions, since the environments the code receives are
CLC's.  A constant the unit defined, which the host does not have, is replaced by its value (the
host compiling a file defines its constants only for CLC, in *CONSTANTS*; a later DEFCONSTANT's
value form may use them).  Quoted data and backquote templates are left alone, except the
expressions under commas."
  (labels ((rename (symbol) (or (cdr (assoc symbol *host-environment-functions*)) symbol))
           (code (x)
             (cond ((and x (symbolp x) (not (keywordp x)) (not (boundp x)))
                    (multiple-value-bind (value found) (gethash x *constants*)
                      (if found (list 'quote value) x)))
                   ((atom x) (if (comma? x) (template x) x))
                   ((eq (car x) 'quote) x)
                   ;; (FUNCTION name): only a list of two, since the walker also passes through
                   ;; lambda lists, where FUNCTION may be a parameter's name
                   ((and (eq (car x) 'function) (consp (cdr x)) (null (cddr x)))
                    (if (symbolp (second x)) (list 'function (rename (second x))) (list 'function (code (second x)))))
                   ((quasiquote-form? x) (list (car x) (template (second x))))
                   ((symbolp (car x)) (cons (rename (car x)) (rest-code (cdr x))))
                   (t (cons (code (car x)) (rest-code (cdr x))))))
           (rest-code (x)
             (cond ((consp x) (cons (code (car x)) (rest-code (cdr x))))
                   (t (code x))))
           (template (x)
             ;; SBCL reads ,EXPR inside a backquote into a comma object
             (cond ((comma? x) (make-comma (code (comma-expr x)) (comma-kind x)))
                   ((consp x) (cons (template (car x)) (template (cdr x))))
                   ((simple-vector-p x) (map 'vector #'template x))
                   (t x))))
    (code form)))

(defvar *toplevel-mode* :normal
  "How PROCESS-TOPLEVEL treats forms.  :NORMAL compiles them with their compile-time effects.
:HOST-ONLY keeps only the compile-time effects (the first pass over the runtime's macro files,
which defines their macros for the compiler).  :TARGET-ONLY keeps only the code, and turns
compile-time-only forms into load-time code (the second pass over the macro files, at the end of
the runtime, which gives the target the expanders and their helpers); the compiler's own notes
(%NOTE-...) still act on the host there.")

(defun note-form? (form)
  (and (consp form) (symbolp (car form))
       (eq (symbol-package (car form)) (find-package "DJOS-SYSTEM"))
       (eql 0 (search "%NOTE-" (symbol-name (car form))))))

(defun add-code-node (form env)
  (unless (eq *toplevel-mode* :host-only)
    (add-toplevel-node (convert form env))))

(defun standard-macro-form? (form)
  "True if FORM's operator is a macro of the COMMON-LISP package (not a special operator)."
  (and (consp form) (symbolp (car form))
       (eq (symbol-package (car form)) (find-package "COMMON-LISP"))
       (not (special-operator-p (car form)))
       (macro-function (car form))
       t))

(defun process-toplevel (form env compile-time-too)
  ;; a form of a standard macro (DEFUN, DEFMACRO, DEFTYPE, DEFCONSTANT, WHEN, ...) the compiler also
  ;; evaluates (in an EVAL-WHEN with :COMPILE-TOPLEVEL): the host evaluates it as written, with its
  ;; own macro (CLC's expansion is target code, and a function defined so may use a macro or type
  ;; defined so), and the target gets the expansion compiled; the expansion's notes (%NOTE-MACRO,
  ;; %NOTE-CONSTANT, ...) still act on the host
  (when (and compile-time-too (standard-macro-form? form) (not (eq *toplevel-mode* :target-only)))
    (host-eval form)
    (setq compile-time-too nil))
  (let ((form (clc-macroexpand form env)))
    (cond ((atom form) (when form (add-code-node form env)))
          ((eq (car form) 'progn)
           (dolist (f (cdr form)) (process-toplevel f env compile-time-too)))
          ((eq (car form) 'locally)
           (add-code-node form env))
          ((eq (car form) (sys "%TARGET-CODE"))
           (add-code-node form env))
          ((eq (car form) 'macrolet)
           (let ((inner (append (mapcar (lambda (d) (list :macro (first d) (macro-lambda (second d) (cddr d) (first d) env)))
                                        (second form))
                                env)))
             (dolist (f (nth-value 1 (parse-body (cddr form))))
               (process-toplevel f inner compile-time-too))))
          ((eq (car form) 'symbol-macrolet)
           (let ((inner (append (mapcar (lambda (d) (list :symbol-macro (first d) (second d))) (second form)) env)))
             (dolist (f (nth-value 1 (parse-body (cddr form))))
               (process-toplevel f inner compile-time-too))))
          ((eq (car form) 'eval-when)
           (let* ((situations (second form))
                  (ct (or (member :compile-toplevel situations) (member 'compile situations)))
                  (lt (or (member :load-toplevel situations) (member 'load situations)))
                  (ex (or (member :execute situations) (member 'eval situations))))
             (cond ((and ct lt) (dolist (f (cddr form)) (process-toplevel f env t)))
                   ((and lt (not ct) ex compile-time-too) (dolist (f (cddr form)) (process-toplevel f env t)))
                   (lt (dolist (f (cddr form)) (process-toplevel f env nil)))
                   ((or ct (and ex compile-time-too))
                    (dolist (f (cddr form))
                      (if (and (eq *toplevel-mode* :target-only) (not (note-form? f)))
                          (process-toplevel f env nil)
                          (host-eval f)))))))
          (t (when (and compile-time-too (not (eq *toplevel-mode* :target-only))) (host-eval form))
             (add-code-node form env)))))

;;; Compile-time side effects of the defining macros: (djos-system::%compile-time kind ...) forms are
;;; executed by the host when they appear in (eval-when (:compile-toplevel) ...).

(defun djos-system::%note-macro (name lambda-list body)
  (define-host-macro name lambda-list body))

(defun djos-system::%note-special (name) (setf (gethash name *specials*) t) name)

(defun djos-system::%note-constant (name value)
  (setf (gethash name *constants*) value (gethash name *specials*) t)
  name)

(defun djos-system::%note-symbol-macro (name expansion)
  (setf (gethash name *symbol-macros*) expansion)
  name)

;;; ------------------------------------------------------------------------------------------
;;; Built-in defining macros (the bootstrap: the rest of the standard macros are Lisp source,
;;; clc-runtime/macros.lisp, whose DEFMACROs these make available to the compiler).

(defmacro define-builtin-macro (name lambda-list &body body)
  `(setf (gethash ',name *macros*)
         (lambda (form env)
           (declare (ignorable env))
           (destructuring-bind ,lambda-list (cdr form) ,@body))))

(defvar *dump-macros* nil
  "Whether DEFMACRO also compiles the expander for the target (needs the runtime's DESTRUCTURING-BIND).")

(define-builtin-macro defmacro (name lambda-list &rest body)
  `(progn (eval-when (:compile-toplevel) (,(sys "%NOTE-MACRO") ',name ',lambda-list ',body))
          ,@(when (or *dump-macros* (eq *toplevel-mode* :target-only))
              ;; never evaluated by the host, even in compile-time-too mode; run when the
              ;; DEFMACRO is not at toplevel too
              `((,(sys "%TARGET-CODE") ,(target-macro-installation name lambda-list body))))
          ',name))

(defun target-macro-installation (name lambda-list body)
  "A form that makes NAME a macro on the target, with primitives only (it may run early in the
runtime): the expander in the function cell and flag 8."
  (let ((form (gensym "FORM")) (env (gensym "ENV")))
    `(progn (,(sys "%SYMBOL-SET") ',name 1
             (function (,(sys "NAMED-LAMBDA") ,name (,form ,env)
                        (declare (ignorable ,env))
                        (,(sys "%DESTRUCTURE-MACRO-FORM") ,form ,env ,lambda-list
                         ;; declarations (around a documentation string) first, then the body in
                         ;; the block NAME
                         ,@(multiple-value-bind (decls forms) (parse-body body t)
                             `(,@(when decls `((declare ,@decls)))
                               (block ,(function-block-name name) ,@forms)))))))
            (,(sys "%SYMBOL-SET") ',name 5 (logior (,(sys "%SYMBOL-REF") ',name 5) 8)))))

(define-builtin-macro djos-system::%define-target-macro (name lambda-list &rest body)
  ;; a macro only the target has (the target's versions of this file's builtin macros)
  `(progn ,(target-macro-installation name lambda-list body) ',name))

(defun split-environment-parameter (lambda-list)
  "LAMBDA-LIST without &ENVIRONMENT var (at its top level), and var."
  (let ((items '()) (env nil))
    (loop (cond ((atom lambda-list) (return (values (append (nreverse items) lambda-list) env)))
                ((eq (car lambda-list) '&environment)
                 (setf env (second lambda-list) lambda-list (cddr lambda-list)))
                (t (push (pop lambda-list) items))))))

(define-builtin-macro djos-system::%destructure-macro-form (form env lambda-list &rest body)
  ;; FORM destructured by the macro lambda list LAMBDA-LIST around BODY, with the runtime's
  ;; DESTRUCTURING-BIND
  (multiple-value-bind (lambda-list env-var) (split-environment-parameter lambda-list)
    (let ((whole nil))
      (when (and (consp lambda-list) (eq (car lambda-list) '&whole))
        (setf whole (second lambda-list) lambda-list (cddr lambda-list)))
      `(let* (,@(when whole `((,whole ,form))) ,@(when env-var `((,env-var ,env))))
         (destructuring-bind ,lambda-list (cdr ,form) ,@body)))))

(define-builtin-macro djos-system::%compile-mode (mode &key (dump-macros nil dump-p))
  ;; switches *TOPLEVEL-MODE* (and *DUMP-MACROS*) for the forms after it in the unit
  (setf *toplevel-mode* mode)
  (when dump-p (setf *dump-macros* dump-macros))
  '(progn))

(defun function-block-name (name) (if (consp name) (second name) name))

(define-builtin-macro defun (name lambda-list &rest body)
  (multiple-value-bind (decls forms doc) (parse-body body t)
    (declare (ignore doc))
    (let ((symbol (if (consp name) (setf-function-symbol (second name)) name)))
      `(progn (,(sys "%SYMBOL-SET") ',symbol 1
               (function (,(sys "NAMED-LAMBDA") ,name ,lambda-list
                          (declare ,@decls)
                          (block ,(function-block-name name) ,@forms))))
              ',name))))

(define-builtin-macro djos-system::named-lambda (name lambda-list &rest body)
  `(function (,(sys "NAMED-LAMBDA") ,name ,lambda-list ,@body)))

(defun variable-documentation-form (name documentation)
  "Records DOCUMENTATION of the variable NAME, once the runtime's DOCUMENTATION table exists
(%NOTE-DOCUMENTATION, clos.lisp; earlier runtime files keep none)."
  (when documentation
    `((if (,(sys "%SYMBOL-REF") ',(sys "%NOTE-DOCUMENTATION") 1)
          (,(sys "%NOTE-DOCUMENTATION") ',name 'variable ,documentation)
          nil))))

(define-builtin-macro defvar (name &optional (value nil value-p) documentation)
  `(progn (eval-when (:compile-toplevel) (,(sys "%NOTE-SPECIAL") ',name))
          ,@(when value-p
              ;; the value in this thread, as SBCL's BOUNDP and SET see it (THREADS.md 4)
              `((if (eq (,(sys "%SYMBOL-DYNAMIC-VALUE") ',name) (,(sys "%UNBOUND-MARKER")))
                    (,(sys "%SET-SYMBOL-DYNAMIC-VALUE") ',name ,value)
                    nil)))
          (,(sys "%PROCLAIM-SPECIAL") ',name)
          ,@(variable-documentation-form name documentation)
          ',name))

(define-builtin-macro defparameter (name value &optional documentation)
  `(progn (eval-when (:compile-toplevel) (,(sys "%NOTE-SPECIAL") ',name))
          (,(sys "%SET-SYMBOL-DYNAMIC-VALUE") ',name ,value)
          (,(sys "%PROCLAIM-SPECIAL") ',name)
          ,@(variable-documentation-form name documentation)
          ',name))

(define-builtin-macro defconstant (name value &optional documentation)
  `(progn (eval-when (:compile-toplevel) (,(sys "%NOTE-CONSTANT") ',name ,value))
          (,(sys "%SYMBOL-SET") ',name 0 ,value)
          (,(sys "%PROCLAIM-CONSTANT") ',name)
          ,@(variable-documentation-form name documentation)
          ',name))

(define-builtin-macro define-symbol-macro (name expansion)
  `(progn (eval-when (:compile-toplevel) (,(sys "%NOTE-SYMBOL-MACRO") ',name ',expansion))
          ',name))

(define-builtin-macro declaim (&rest specs)
  `(progn (eval-when (:compile-toplevel)
            ,@(loop for spec in specs
                    when (and (consp spec) (eq (car spec) 'special))
                      append (mapcar (lambda (n) `(,(sys "%NOTE-SPECIAL") ',n)) (cdr spec))))
          ,@(loop for spec in specs
                  when (and (consp spec) (eq (car spec) 'special))
                    append (mapcar (lambda (n) `(,(sys "%PROCLAIM-SPECIAL") ',n)) (cdr spec)))
          nil))

(define-builtin-macro in-package (name)
  ;; at compile time the host package changes (macros such as DEFSTRUCT intern their names in it);
  ;; the unit binds *PACKAGE*, so this lasts to the end of the unit or the next IN-PACKAGE
  ;; inside a function, as an ordinary form, it sets *PACKAGE* when evaluated (EVAL-WHEN
  ;; :EXECUTE runs only when not at toplevel)
  `(progn (eval-when (:compile-toplevel)
            (,(sys "%NOTE-PACKAGE") ,(string name)))
          (eval-when (:execute)
            (setq *package* (,(sys "%FIND-PACKAGE-OR-DIE") ,(string name))))))

;;; Host only: on the target the runtime's own %DEFPACKAGE (environment.lisp) is the compile-time
;;; effect, and this definition, compiled into the target's compiler, would replace it with one that
;;; evaluates DEFPACKAGE, which calls %DEFPACKAGE again: an endless recursion.
#+sbcl
(defun djos-system::%defpackage (name options)
  "DEFPACKAGE's compile-time effect on the host (the runtime's DEFPACKAGE evaluates this at compile
time, CLHS DEFPACKAGE): the host package NAME, made or brought in line with OPTIONS, so that later
forms of the file can be read and compiled in it.  Target package names are the host's (the target's
COMMON-LISP-USER is DJOS-CL-USER)."
  (flet ((host-name (designator)
           (let ((name (string designator)))
             (or (car (rassoc name *host-to-target-packages* :test #'string=)) name))))
    (eval `(defpackage ,(host-name name)
             ,@(loop for (key . arguments) in options
                     collect (case key
                               ((:use) (cons key (mapcar #'host-name arguments)))
                               ((:import-from :shadowing-import-from)
                                (list* key (host-name (first arguments)) (rest arguments)))
                               (t (cons key arguments))))))))

(defun djos-system::%note-package (name)
  (setf *package* (or (find-package name) (error "No package ~A." name))))

(define-special djos-system::%raw-call (form env)
  (list :prim (sys "%RAW-CALL") (cons (const (second form)) (mapcar (lambda (a) (convert a env)) (cddr form)))))

;; The runtime's macros expand places through this.  On the target it replaces the runtime's own
;; (eval.lisp), which the interpreter also calls, with its environments (%ENV structures): those
;; go to the runtime's MACROEXPAND-1.
(defun djos-system::%macroexpand-1 (form env)
  (if (listp env) (clc-macroexpand-1 form env) (macroexpand-1 form env)))
