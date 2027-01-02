;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; CLC: the Common Lisp compiler (COMPILER.md, DECISIONS.md D38).
;;;
;;; Unlike the M1 subset compiler (compiler.lisp), CLC compiles Common Lisp: every special operator
;;; of CLHS 3.1.2.1.2.1, macros (global, MACROLET, SYMBOL-MACROLET), full ordinary lambda lists,
;;; multiple values, special variables with dynamic binding, and non-local exits (BLOCK/RETURN-FROM
;;; and TAGBODY/GO across closures, CATCH/THROW, UNWIND-PROTECT).  The standard macros and the
;;; library are Lisp source compiled by CLC itself (clc-runtime/).  It runs on the host as a cross
;;; compiler; its front end is written so that it can later run on the target.
;;;
;;; Pipeline (D74), each phase in its own file:
;;;   toplevel processing (this file: COMPILE-FILE semantics, PROGN, EVAL-WHEN, DEFMACRO, ...; the
;;;     compile-time environment and macroexpansion)
;;;   -> conversion (clc-convert.lisp: source -> IR, the IR being defined in clc-ir.lisp)
;;;   -> analysis (clc-analyze.lisp: closures, assignments, non-local exits)
;;;   -> optimization (clc-optimize.lisp: IR -> IR, then analysis again; D75)
;;;   -> versions (clc-versions.lisp: assigned variables in single-assignment form, until types are inferred; D236)
;;;   -> lambda lifting and drifting (clc-lift.lisp: IR -> IR, then analysis again; D178-D180)
;;;   -> extents (clc-extent.lisp: which closures and value cells the frame can hold; D235)
;;;   -> code generation (clc-codegen.lisp: IR -> LAP)
;;;   -> registers (clc-registers.lisp: LAP -> LAP, copies of frame slots in registers; D237) -> LAP:ASSEMBLE -> COFF (clc-asm.lisp),
;;; driven per unit by clc-unit.lisp.
;;;
;;; Calling convention (an interim subset of REGISTERS.md 4-5, recorded in D38): the caller pushes
;;; every argument, first argument first, then calls with RAX = the function and RCX = the argument
;;; count as a fixnum; it pops the arguments after the return.  The callee returns the primary value
;;; in RDX (NIL for zero values) and the value count, as a fixnum, in RCX; when the count is not 1, all
;;; the values are also in the values buffer (static space).  All registers are caller-saved.
;;;
;;; A function object is a closure: header, length, raw entry, the unit's constant vector, then the
;;; closed-over values (or value cells, for variables that are both closed over and assigned).
;;; Frame: [RBP-8] the closure, [RBP-16] the argument count, [RBP-24] the constant vector,
;;; [RBP-32] the entry interrupt mask for debuggable functions, then
;;; variable and temporary slots, all tagged (zeroed at entry, so the collector's stack scan is safe).

(defpackage "DJOS-CLC"
  (:documentation "Common Lisp compiler shared by the host and DJOS. Its public entry points read sources and
emit LAP or a relocatable COFF unit.")
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "COMPILE-UNIT-TO-LAP" "COMPILE-UNIT-TO-OBJECT" "READ-SOURCE-FILE" "*HOST-TO-TARGET-PACKAGES*"))

;;; Target internals: the runtime's own functions and the compiler's primitives live in DJOS-SYSTEM,
;;; on the host and on the target alike.
(defpackage "DJOS-SYSTEM"
  (:documentation "Home of runtime internals and primitive names. Sharing these symbols lets CLC recognize
operations in both host-read and target-read sources.")
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "COMPILER-LET" "FOLD-LEFT" "FOLD-RIGHT"))

;;; The metaobject protocol (D40): the runtime defines SB-MOP's own symbols, which the target's
;;; SB-MOP package exports as SBCL's does.
#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (do-external-symbols (s "SB-MOP")
    (unless (eq (symbol-package s) (find-package "COMMON-LISP")) (import s "DJOS-SYSTEM"))))

;;; Host package of user code; its symbols are COMMON-LISP-USER's on the target.
(defpackage "DJOS-CL-USER"
  (:documentation "Host reading environment for programs destined for COMMON-LISP-USER, isolated from extensions
in the host's own user package.")
  (:import-from "DJOS-LET" "COMPILER-LET")
  (:use "COMMON-LISP"))

(in-package "DJOS-CLC")

(defparameter *host-to-target-packages*
  '(("DJOS-CL-USER" . "COMMON-LISP-USER"))
  "Host package names whose symbols belong to a differently named package on the target.")

(defparameter *host-symbol-aliases*
  '(("DJOS-LET" "LET" . "COMMON-LISP")
    ("DJOS-LET" "COMPILER-LET" . "DJOS-SYSTEM")
    ("DJOS-LET" "FOLD-LEFT" . "DJOS-SYSTEM")
    ("DJOS-LET" "FOLD-RIGHT" . "DJOS-SYSTEM"))
  "(host-package symbol-name . target-package): host symbols that are another package's on the
target, one way only.  DJOS-LET:LET, the host's LET with the named form (named-let.lisp), is CL:LET
there; COMPILER-LET and the folds, DJOS-LET:FOLD-LEFT and FOLD-RIGHT, have their home in
DJOS-SYSTEM (the target's DJOS-LET exports them), so CLC built on the host names them as CLC built
on the target does.  Unlike
*HOST-TO-TARGET-PACKAGES*, never mapped back (APPLY-PACKAGE-OPTIONS would make a target COMMON-LISP the
host's DJOS-LET).")

(defun target-package-name (symbol)
  "Return the package name to emit for SYMBOL, applying whole-package mappings before individual
aliases. Uninterned symbols have no target package."
  (let ((package (symbol-package symbol)))
    (and package
         (let ((name (package-name package)))
           (or (cdr (assoc name *host-to-target-packages* :test #'string=))
               (cddr (find-if (lambda (alias)
                                (and (string= (first alias) name) (string= (second alias) (symbol-name symbol))))
                              *host-symbol-aliases*))
               name)))))

(defun target-symbol (symbol)
  "The host symbol that is SYMBOL's symbol on the target: for one of *HOST-SYMBOL-ALIASES*, the symbol
of that name in the target package (DJOS-LET:LET is CL:LET), else SYMBOL.  Constants are kept under
it, so DJOS-LET:LET and CL:LET are one constant as they are one symbol on the target."
  (let* ((package (symbol-package symbol))
         (alias (and package
                     (find-if (lambda (alias)
                                (and (string= (first alias) (package-name package))
                                     (string= (second alias) (symbol-name symbol))))
                              *host-symbol-aliases*))))
    (or (and alias (find-symbol (symbol-name symbol) (cddr alias))) symbol)))

(defun sys (name)
  "Intern NAME in DJOS-SYSTEM so generated forms refer to the same primitive or runtime symbol as
the target source."
  (intern name "DJOS-SYSTEM"))

;;; ------------------------------------------------------------------------------------------
;;; Global compile-time environment

(defvar *macros* (make-hash-table :test #'eq)
  "Map global macro names to expanders taking the whole source form and its CLC lexical environment.")

;;; Host packages shadow LET with DJOS-LET:LET (named-let.lisp), which takes Scheme's named form as
;;; CLC's own LET does: CLC compiles it as CL:LET, so forms written in those packages compile for
;;; the target unchanged.
#+sbcl
(let ((host-let (and (find-package "DJOS-LET") (find-symbol "LET" "DJOS-LET"))))
  (when (and host-let (not (eq host-let 'cl:let)))
    (setf (gethash host-let *macros*) (lambda (form env) (declare (ignore env)) (cons 'cl:let (rest form))))))
(defvar *symbol-macros* (make-hash-table :test #'eq)
  "Global symbol-macro expansions recorded during compilation. A present entry can expand to NIL;
lexical variable bindings take precedence.")
(defvar *specials* (make-hash-table :test #'eq)
  "Set of globally special names known to CLC, including proclamations from earlier compilation units.")
(defvar *inline-policies* nil "Function declarations in source order in the current compilation unit.")
(defvar *inline-definitions* nil
  "The converted definitions this unit's INLINE calls may copy: function name -> FN, or NIL for one it may not.  A name
that is absent has no definition in this unit so far (INLINE-DEFINITION).")
(defvar *inline-bodies* nil
  "While units are compiled as one build, the runtime's: the saved bodies (SAVED-BODY) of the functions declaimed INLINE
in the units before, by name.  Such a build must not depend on the system that runs it, so it takes no body and no
declaration from there, and its units save none for when they are loaded.")
(defvar *structure-functions* nil
  "The slot readers, writers and predicates of the structures this unit has defined so far (D177): name
-> (primitive layout-cell index).")

(defun inline-name (name)
  "Use the same key for a SETF function name and its backing function cell."
  (if (and (consp name) (eq (first name) 'setf)) (setf-function-symbol (second name)) name))

(defun djos-system::note-inline-policy (spec)
  "Apply a top-level INLINE or NOTINLINE declaration to subsequent forms."
  (dolist (name (rest spec))
    (setf (gethash (inline-name name) *inline-policies*) (first spec))))

(defvar *source-policy* nil
  "True where every function records the source of its expressions (D196): under a DECLAIM of an
OPTIMIZE quality DEBUG of 3.  A function's own declaration says so for it and what is inside it.")
(defvar *source-forms* nil
  "While converting a function that records its source, an EQ table of the conses it was written with.
What a macro makes is not in it, so that code counts as the macro call's.")

(defun records-source? (decls)
  "True if DECLS, declaration specifiers, ask for an OPTIMIZE quality DEBUG of 3."
  (some (lambda (decl)
          (and (consp decl) (eq (first decl) 'optimize)
               (some (lambda (quality) (member quality '(debug (debug 3)) :test #'equal)) (rest decl))))
        decls))

(defvar *unit-safety* 1 "The quality SAFETY of code in this unit whose declarations give none.")
(defvar *unit-speed* 1 "The quality SPEED of code in this unit whose declarations give none.")

(defun djos-system::note-optimize-policy (spec)
  "Apply the qualities DEBUG, SAFETY and SPEED of a top-level OPTIMIZE declaration to subsequent code."
  (when (some (lambda (quality) (eq (if (consp quality) (first quality) quality) 'debug)) (rest spec))
    (setf *source-policy* (records-source? (list spec))))
  (setf *unit-safety* (or (djos-system::declared-quality 'safety (list spec)) *unit-safety*)
        *unit-speed* (or (djos-system::declared-quality 'speed (list spec)) *unit-speed*)))

(defun optimize-quality (quality decls env)
  "The value of the OPTIMIZE QUALITY, SAFETY or SPEED, in the scope of the specifiers DECLS inside ENV."
  (or (djos-system::declared-quality quality decls)
      (some (lambda (entry)
              (and (eq (first entry) :declarations) (djos-system::declared-quality quality (third entry))))
            env)
      (ecase quality (safety *unit-safety*) (speed *unit-speed*))))

(defun declared-type-use (decls env)
  "What to do with the types declared under DECLS inside ENV (D223): :CHECK them where SAFETY is 3, else :TRUST them
where SPEED is above 1, else NIL, take them as hints."
  (cond ((= (optimize-quality 'safety decls env) 3) :check)
        ((> (optimize-quality 'speed decls env) 1) :trust)))

(defun host-proclaim (spec)
  "Keep compile-time inlining directives in CLC, not in the cross-compiler's host Lisp."
  (if (and *inline-policies* (consp spec) (member (first spec) '(inline notinline)))
      (djos-system::note-inline-policy spec)
      (proclaim spec)))

(defun inline-policy (name env)
  "Look up the innermost declaration, stopping at a fresh local function binding."
  (let ((key (inline-name name)))
    (let next ((entries env))
      (if (endp entries)
          (or (and *inline-policies* (gethash key *inline-policies*))
              (if *inline-bodies*
                  (and (gethash key *inline-bodies*) 'inline)
                  #+sbcl nil #-sbcl (get key 'djos-system::inline-policy)))
          (let ((entry (first entries)))
            (case (first entry)
              (:declarations
               (or (some (lambda (spec)
                           (and (consp spec) (member (first spec) '(inline notinline))
                                (member key (rest spec) :key #'inline-name) (first spec)))
                         (third entry))
                   (next (rest entries))))
              ((:fun :macro) (unless (equal name (second entry)) (next (rest entries))))
              (t (next (rest entries)))))))))
(defvar *constants* (make-hash-table :test #'eq)
  "Map DEFCONSTANT names to their compile-time values. Test for presence independently of a NIL value.")
(defvar *setf-functions* (make-hash-table :test #'equal)
  "Cache the target function-cell symbol for each accessor whose (SETF name) definition or
reference has been compiled.")

;;; On the target the compiler also sees the running image: its global specials, constants, symbol
;;; macros and macros are those of the image (CLC compiled them, or the runtime's own definitions
;;; made them), besides the ones noted while compiling.

(defun special-variable? (symbol)
  "Test whether SYMBOL has been proclaimed special in the compile-time environment or, when
compiling on DJOS, in the running image."
  (or (gethash symbol *specials*)
      #-sbcl (and (symbolp symbol) (djos-system::globally-special? symbol))))

(defun global-constant (symbol)
  "Return the constant value and a presence flag. A compiler definition takes precedence
over a constant already bound in the target image."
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
  "Return the compiler's registered macro expander for SYMBOL, falling back on DJOS to the
running image's macro definition."
  (or (gethash symbol *macros*)
      #-sbcl (macro-function symbol)))

;;; ------------------------------------------------------------------------------------------
;;; Environments: a list of entries, innermost first.
;;;   (:var name var) (:fun name var) (:macro name expander) (:symbol-macro name expansion)
;;;   (:special name) (:block name blk) (:tag name tag)
;;; They are pure name scopes: which references cross a function's boundary or a dynamic-state
;;; boundary is the analysis phase's to find (clc-analyze.lisp), from the IR.

(defun lookup (kind name env)
  "The entry of KIND for NAME (EQUAL: function names may be (SETF F), tags integers), or NIL."
  (dolist (entry env nil)
    (when (and (equal (second entry) name)
               (or (eq (first entry) kind)
                   ;; a lexical variable binding shadows specials, symbol macros and so on
                   (and (member kind '(:var :symbol-macro :special))
                        (member (first entry) '(:var :symbol-macro :special)))
                   (and (member kind '(:fun :macro))
                        (member (first entry) '(:fun :macro)))))
      (return entry))))

;;; ------------------------------------------------------------------------------------------
;;; Bodies and declarations

(defun parse-body (body &optional documentation-allowed)
  "Return declaration specifiers, executable forms and the optional documentation string.
When DOCUMENTATION-ALLOWED is true, recognize a leading string among the declarations
only if another form follows, so a function returning a literal string keeps its value."
  (let ((decls '()) (doc nil))
    (do () (nil)
      (cond ((and (consp (first body)) (eq (car (first body)) 'declare))
             (setf decls (append decls (cdr (pop body)))))
            ((and documentation-allowed (stringp (first body)) (rest body) (null doc))
             (setf doc (pop body)))
            (t (return (values decls body doc)))))))

(defun declared-specials (decls)
  "Collect variable names from SPECIAL declaration specifiers in DECLS without modifying their
source lists."
  (mapcan (lambda (d) (when (and (consp d) (eq (car d) 'special)) (copy-list (cdr d)))) decls))

(defun special-binding? (name specials)
  "Decide whether a binding of NAME needs dynamic storage, combining local SPECIAL declarations
with global proclamations."
  (or (member name specials) (special-variable? name)))

;;; ------------------------------------------------------------------------------------------
;;; Macroexpansion

(defun macro-function-in (symbol &optional env)
  "Resolve SYMBOL as a macro in ENV. A local function binding hides any outer or global macro of
the same name."
  (multiple-value-bind (entry) (lookup :macro symbol env)
    (cond ((and entry (eq (first entry) :macro)) (third entry))
          (entry nil)
          (t (global-macro-function symbol)))))

(defun malformed-code (control &rest arguments)
  "Warn of code that cannot be compiled, and return a form to compile in its place: it signals a PROGRAM-ERROR with the
same message when it runs.  The WARNING makes COMPILE-FILE and COMPILE report failure."
  (let ((message (apply #'format nil control arguments)))
    (warn "CLC: ~A" message)
    `(error ',(sys "SIMPLE-PROGRAM-ERROR") :format-control "~A" :format-arguments '(,message))))

(defun unassignable? (symbol)
  "Is SYMBOL a constant, which no code may bind or assign?"
  (or (null symbol) (eq symbol t) (keywordp symbol) (nth-value 1 (global-constant symbol))))

(defun malformed-replacement (form)
  "NIL if the compound FORM is well formed, else what MALFORMED-CODE gives instead of it."
  (let ((problem (djos-system::form-problem form #'unassignable?)))
    (when problem (malformed-code "Malformed code: ~A in ~S." problem form))))

(defun expand-macro-form (expander form env)
  "The expansion of FORM; if the expander signals an error (a malformed form), code that signals a
PROGRAM-ERROR when it runs instead, as a compiler does for a form it cannot compile."
  (handler-case (funcall expander form env)
    (error (e)
      (malformed-code "Expanding ~S signalled: ~A" (if (consp form) (car form) form)
                      (or (ignore-errors (princ-to-string e)) "an error")))))

(defun clc-macroexpand-1 (form &optional env)
  "Expand one outer macro or symbol macro in ENV. Return the replacement and a success flag, or
the original form and NIL."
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

(defun clc-macroexpand (form &optional env)
  "Expand the outermost form repeatedly in ENV until stable, returning the final form and whether
any expansion occurred."
  (do ((expanded nil t)) (nil)
    (multiple-value-bind (new more) (clc-macroexpand-1 form env)
      (unless more (return (values form expanded)))
      (setf form new))))

(defvar *expander-sources* (make-hash-table :test #'eq #+sbcl :weakness #+sbcl :key)
  "Host macro expander -> (source-lambda local-macro-environment), for compiling it for the target.")

(defun macro-lambda (lambda-list body &optional (name nil name-p) lexical-env)
  "A host expander (lambda (form env)) for a macro lambda list (with &whole, &environment); the
body is in an implicit block NAME.  LEXICAL-ENV is the environment of a MACROLET: its symbol
macros are visible to the expander (CLHS MACROLET)."
  (let ((form (gensym "FORM")) (env (gensym "ENV")) (whole nil) (environment nil) (ll '()))
    (do () ((null lambda-list))
      (if (atom lambda-list)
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
             (bindings `(,@(when (and whole (symbolp whole)) `((,whole ,form)))
                         ,@(when environment `((,environment ,env)))))
             (source `(lambda (,form ,env) (declare (ignorable ,form ,env)) (let ,bindings ,inner)))
             ;; the constants are looked up now, outside the expander: when it runs, the host may have defined
             ;; them, and then refuses them as symbol macros
             (expander (funcall (compile nil `(lambda ()
                                                ,(with-noted-constants
                                                   `(function (lambda (,form ,env)
                                                      (declare (ignorable ,form ,env))
                                                      (let ,bindings ,(host-form inner))))))))))
        ;; the target can have this expander too, should it become a literal (MACRO-FUNCTION of a
        ;; local macro, quoted into code): its source and the local macros it may use
        (setf (gethash expander *expander-sources*)
              (list source (remove-if-not (lambda (entry) (and (consp entry) (member (first entry) '(:macro :symbol-macro))))
                                          lexical-env)))
        expander))))

(defun define-host-macro (name lambda-list body)
  "Build and register a compile-time expander from LAMBDA-LIST and BODY for subsequent forms, and
return NAME."
  (setf (gethash name *macros*) (macro-lambda lambda-list body name))
  name)

;;; ------------------------------------------------------------------------------------------
;;; Quasiquote (the host reader's: SBCL reads `x as (SB-INT:QUASIQUOTE x) with comma structures;
;;; the target's reader expands backquote as it reads, so on the target there are none)

(defun comma? (x)
  "Recognize SBCL's reader representation of an unquote. DJOS expands backquotes while reading
and never produces this object."
  #+sbcl (typep x 'sb-impl::comma) #-sbcl (progn x nil))
(defun comma-kind (x)
  "Read the SBCL unquote discriminator that distinguishes ordinary commas from splicing forms.
Return zero on the target."
  #+sbcl (sb-impl::comma-kind x) #-sbcl (progn x 0))
(defun comma-expr (x)
  "Extract the expression inside an SBCL comma object. On DJOS the reader has already exposed the
expression."
  #+sbcl (sb-impl::comma-expr x) #-sbcl x)
(defun make-comma (expr kind)
  "Rebuild an SBCL unquote around EXPR while preserving its splicing kind. On DJOS return EXPR
directly."
  #+sbcl (sb-impl::unquote expr kind) #-sbcl (progn kind expr))
(defun quasiquote-form? (x)
  "Recognize a list headed by SBCL's internal quasiquote operator, which is absent from target
reader output."
  (and (consp x) #+sbcl (eq (car x) 'sb-int:quasiquote) #-sbcl nil))

(defun qq-expand (x)
  "Translate the contents of a host backquote into constructor calls and unquoted expressions.
Reject splicing outside a list."
  (cond ((comma? x)
         (if (zerop (comma-kind x))
             (comma-expr x)
             (error ",@ or ,. outside a list: ~S" x)))
        ((quasiquote-form? x)
         (qq-expand (qq-expand (second x))))
        ((consp x)
         (let ((items '()) (tail x))
           (do () ((not (consp tail)))
             (let ((item (car tail)))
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
;;; Toplevel forms (CLHS 3.2.3.1)

(defvar *toplevel-nodes* nil
  "Initialization nodes collected for the current compilation unit, in reverse order until the
unit assembles its executable body.")

(defun host-eval (form)
  "Evaluate a compile-time form after adapting its constants and environment-sensitive calls to
the compiler's host representation."
  (eval (with-noted-constants (host-form form))))

(defun host-get-setf-expansion (place &optional env)
  "Ask the runtime's place expander for the five SETF expansion values using the compiler's
lexical ENV."
  (funcall (find-symbol "SETF-EXPANSION" "DJOS-SYSTEM") place env))

(defun host-upgraded-array-element-type (type &optional env)
  "Return the host's storage element type for TYPE without passing it a CLC lexical environment."
  (declare (ignore env)) (upgraded-array-element-type type))
(defun host-upgraded-complex-part-type (type &optional env)
  "Ask the host for the upgraded complex component type, ignoring the incompatible compiler ENV."
  (declare (ignore env)) (upgraded-complex-part-type type))
(defun host-type? (object type &optional env)
  "Test OBJECT against TYPE on the host; the optional CLC environment is not a host type
environment."
  (declare (ignore env)) (typep object type))
(defun host-subtype? (a b &optional env)
  "Return the host's subtype answer and certainty flag for A and B without forwarding CLC's
environment."
  (declare (ignore env)) (subtypep a b))
(defun host-constant? (form &optional env)
  "Use the host's global constant test for FORM when a compile-time helper supplies a CLC
environment."
  (declare (ignore env)) (constantp form))
(defun compiler-macro-visible? (name env)
  "Only an unshadowed global call without NOTINLINE may use its compiler macro."
  (not (or (lookup :fun name env) (eq (inline-policy name env) 'notinline))))

(defun host-compiler-macro-function (name &optional env)
  "Hide compiler macros for shadowed and explicitly out-of-line calls."
  (when (compiler-macro-visible? name env)
    (compiler-macro-function name)))

(defparameter *host-environment-functions*
  '((macroexpand . clc-macroexpand) (macroexpand-1 . clc-macroexpand-1)
    (get-setf-expansion . host-get-setf-expansion) (macro-function . macro-function-in)
    (upgraded-array-element-type . host-upgraded-array-element-type)
    (upgraded-complex-part-type . host-upgraded-complex-part-type)
    (typep . host-type?) (subtypep . host-subtype?) (constantp . host-constant?)
    (compiler-macro-function . host-compiler-macro-function)
    (proclaim . host-proclaim))
  "CL functions that take a lexical environment: code the host evaluates calls CLC's versions,
since the environments it receives are CLC's.")

(defun host-form (form)
  "FORM as the host evaluates it: calls of the CL functions that take a lexical environment (the
head of a call, or #'NAME) go to CLC's versions, since the environments the code receives are
CLC's.  Quoted data and backquote templates are left alone, except the expressions under commas."
  (labels ((rename (symbol) (or (cdr (assoc symbol *host-environment-functions*)) symbol))
           (code (x)
             (cond ((atom x) (if (comma? x) (template x) x))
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

(defun with-noted-constants (form)
  "FORM, for the host to evaluate, with the values of the constants that the host does not have: compiling a file defines
its constants only for CLC, in *CONSTANTS*, and a later DEFCONSTANT's value form may use them.  Only references to the
variable are replaced, since the same symbol can also name a function, a slot or a key of CASE, or be the constant that
FORM defines again."
  (let ((names '()))
    (labels ((collect (x)
               (cond ((comma? x) (collect (comma-expr x)))
                     ((simple-vector-p x) (map nil #'collect x))
                     ((consp x)
                      (unless (eq (car x) 'quote)
                        (do ((tail x (cdr tail))) ((atom tail) (collect tail)) (collect (car tail)))))
                     ((and x (symbolp x) (not (keywordp x)) (not (boundp x)) (nth-value 1 (gethash x *constants*)))
                      (pushnew x names)))))
      (collect form))
    (if names
        ;; the PROGN: SBCL takes a DECLAIM right after the definitions for a mistyped DECLARE
        `(symbol-macrolet ,(mapcar (lambda (name) `(,name ',(gethash name *constants*))) names) (progn ,form))
        form)))

(defvar *toplevel-mode* :normal
  "How PROCESS-TOPLEVEL treats forms.  :NORMAL compiles them with their compile-time effects.
:HOST-ONLY keeps only the compile-time effects (the first pass over the runtime's macro files,
which defines their macros for the compiler).  :TARGET-ONLY keeps only the code, and turns
compile-time-only forms into load-time code (the second pass over the macro files, at the end of
the runtime, which gives the target the expanders and their helpers); the compiler's own notes
(NOTE-...) still act on the host there.")

(defun note-form? (form)
  "Recognize a DJOS-SYSTEM NOTE- call that updates the compiler environment even when the
enclosing expansion is target-only."
  (and (consp form) (symbolp (car form))
       (eq (symbol-package (car form)) (find-package "DJOS-SYSTEM"))
       (eql 0 (search "NOTE-" (symbol-name (car form))))))

(defun add-code-node (form env)
  "Convert FORM in ENV and enqueue its initialization code unless the current pass is processing
host-only definitions."
  (unless (eq *toplevel-mode* :host-only)
    (add-toplevel-node (convert-toplevel form env))))

(defun standard-macro-form? (form)
  "True if FORM's operator is a macro of the COMMON-LISP package (not a special operator)."
  (and (consp form) (symbolp (car form))
       (eq (symbol-package (car form)) (find-package "COMMON-LISP"))
       (not (special-operator-p (car form)))
       (macro-function (car form))
       t))

(defun call-with-compiler-let (form env receiver)
  "Evaluate initializers in the compiler's global environment, then process
the body under parallel dynamic bindings. Only declarations extend ENV."
  (destructuring-bind (operator bindings &rest body) form
    (declare (ignore operator))
    (let ((names (mapcar (lambda (binding)
                           (let ((name (if (consp binding) (first binding) binding)))
                             (unless (and (symbolp name) name (not (eq name t)) (not (keywordp name))
                                          (or (atom binding) (null (cdr binding))
                                              (and (consp (cdr binding)) (null (cddr binding)))))
                               (error "Invalid COMPILER-LET binding: ~S" binding))
                             name))
                         bindings)))
      (progv names (mapcar (lambda (binding)
                             (when (consp binding) (host-eval (second binding))))
                           bindings)
        (multiple-value-bind (decls forms) (parse-body body)
          (funcall receiver forms (bind-environment nil env decls)))))))

(defun macrolet-environment (definitions env)
  "ENV with the local macros of a MACROLET's DEFINITIONS, whose expanders see ENV."
  (append (mapcar (lambda (d) (list :macro (first d) (macro-lambda (second d) (cddr d) (first d) env))) definitions) env))

(defun symbol-macrolet-environment (definitions env)
  "ENV with the symbol macros of a SYMBOL-MACROLET's DEFINITIONS."
  (append (mapcar (lambda (d) (list :symbol-macro (first d) (second d))) definitions) env))

(defun process-toplevel-forms (forms env compile-time-too)
  "PROCESS-TOPLEVEL each of FORMS in order."
  (dolist (form forms) (process-toplevel form env compile-time-too)))

(defun process-toplevel (form env compile-time-too)
  "Process FORM in its lexical environment, separating host evaluation from emitted target
initialization. COMPILE-TIME-TOO carries the enclosing EVAL-WHEN requirement into nested
forms."
  ;; a form of a standard macro (DEFUN, DEFMACRO, DEFTYPE, DEFCONSTANT, WHEN, ...) the compiler also
  ;; evaluates (in an EVAL-WHEN with :COMPILE-TOPLEVEL): the host evaluates it as written, with its
  ;; own macro (CLC's expansion is target code, and a function defined so may use a macro or type
  ;; defined so), and the target gets the expansion compiled; the expansion's notes (NOTE-MACRO,
  ;; NOTE-CONSTANT, ...) still act on the host
  (when (and compile-time-too (standard-macro-form? form) (not (eq *toplevel-mode* :target-only)))
    (host-eval form)
    (setq compile-time-too nil))
  (let* ((form (clc-macroexpand form env))
         (replacement (and (consp form) (malformed-replacement form))))
    (cond (replacement (add-code-node replacement env))
          ((atom form) (when form (add-code-node form env)))
          ((eq (car form) 'progn)
           (process-toplevel-forms (cdr form) env compile-time-too))
          ((eq (car form) 'djos-let:compiler-let)
           (call-with-compiler-let form env
             (lambda (forms inner)
               (process-toplevel-forms forms inner compile-time-too))))
          ((eq (car form) 'locally)
           (multiple-value-bind (decls body) (parse-body (cdr form))
             (process-toplevel-forms body (bind-environment nil env decls) compile-time-too)))
          ((eq (car form) (sys "TARGET-CODE"))
           (add-code-node form env))
          ((eq (car form) 'macrolet)
           (let ((inner (macrolet-environment (second form) env)))
             (multiple-value-bind (decls body) (parse-body (cddr form))
               (process-toplevel-forms body (bind-environment nil inner decls) compile-time-too))))
          ((eq (car form) 'symbol-macrolet)
           (multiple-value-bind (decls body) (parse-body (cddr form))
             (process-toplevel-forms body (bind-environment nil (symbol-macrolet-environment (second form) env) decls)
                                     compile-time-too)))
          ((eq (car form) 'eval-when)
           (let* ((situations (second form))
                  (ct (or (member :compile-toplevel situations) (member 'compile situations)))
                  (lt (or (member :load-toplevel situations) (member 'load situations)))
                  (ex (or (member :execute situations) (member 'eval situations)))
                  (evaluate? (or ct (and ex compile-time-too))))
             (cond (lt (process-toplevel-forms (cddr form) env evaluate?))
                   (evaluate?
                    (dolist (f (cddr form))
                      (if (and (eq *toplevel-mode* :target-only) (not (note-form? f)))
                          (process-toplevel f env nil)
                          (host-eval f)))))))
          (t (when (and compile-time-too (not (eq *toplevel-mode* :target-only))) (host-eval form))
             (add-code-node form env)))))

;;; Compile-time side effects of the defining macros: (djos-system::%compile-time kind ...) forms are
;;; executed by the host when they appear in (eval-when (:compile-toplevel) ...).

(defun djos-system::note-macro (name lambda-list body)
  "Install the macro expander used for later forms while processing a DEFMACRO expansion at
compile time."
  (define-host-macro name lambda-list body))

(defun djos-system::note-special (name)
  "Record NAME as globally special for subsequent binding and reference conversion and return
NAME."
  (setf (gethash name *specials*) t) name)

(defun djos-system::note-constant (name value)
  "Record VALUE for compile-time references to NAME, mark the symbol special and return its name."
  (setf (gethash name *constants*) value (gethash name *specials*) t)
  name)

(defun djos-system::note-symbol-macro (name expansion)
  "Save the unevaluated EXPANSION of NAME in the global compiler environment, including NIL
expansions."
  (setf (gethash name *symbol-macros*) expansion)
  name)

;;; ------------------------------------------------------------------------------------------
;;; Built-in defining macros (the bootstrap: the rest of the standard macros are Lisp source,
;;; clc-runtime/macros.lisp, whose DEFMACROs these make available to the compiler).

(defmacro define-builtin-macro (name lambda-list &body body)
  "Register a core expander before the runtime macros are available. Its lambda list destructures
the operands of the complete call in FORM, with ENV available for lexical lookup.
An optional initial string documents the expander rather than the destructuring body."
  (let ((doc (when (and (stringp (first body)) (rest body)) (pop body))))
    `(setf (gethash ',name *macros*)
           (lambda (form env)
             ,@(when doc (list doc))
             (declare (ignorable env))
             (destructuring-bind ,lambda-list (cdr form) ,@body)))))

(defvar *dump-macros* nil
  "Whether DEFMACRO also compiles the expander for the target (needs the runtime's DESTRUCTURING-BIND).")

(define-builtin-macro defmacro (name lambda-list &rest body)
  "Register the expander during compilation and emit a target installation when dumping
macros or building the target-only pass of a runtime macro file."
  `(progn (eval-when (:compile-toplevel) (,(sys "NOTE-MACRO") ',name ',lambda-list ',body))
          ,@(when (or *dump-macros* (eq *toplevel-mode* :target-only))
              ;; never evaluated by the host, even in compile-time-too mode; run when the
              ;; DEFMACRO is not at toplevel too
              `((,(sys "TARGET-CODE") ,(target-macro-installation name lambda-list body))))
          ',name))

(defun target-macro-installation (name lambda-list body)
  "Install the target expander and macro flag through the bootstrap-aware definition writer."
  (let ((form (gensym "FORM")) (env (gensym "ENV")))
    `(,(sys "INSTALL-DEFINITION") ',name
             (function (,(sys "NAMED-LAMBDA") ,name (,form ,env)
                        (declare (ignorable ,env))
                        (,(sys "DESTRUCTURE-MACRO-FORM") ,form ,env ,lambda-list
                         ;; declarations (around a documentation string) first, then the body in
                         ;; the block NAME
                         ,@(multiple-value-bind (decls forms) (parse-body body t)
                             `(,@(when decls `((declare ,@decls)))
                               (block ,(function-block-name name) ,@forms))))))
      t)))

(define-builtin-macro djos-system::define-target-macro (name lambda-list &rest body)
  "Install a target expander without replacing the compiler's own bootstrap macro of the same name."
  `(progn ,(target-macro-installation name lambda-list body) ',name))

(defun split-environment-parameter (lambda-list)
  "LAMBDA-LIST without &ENVIRONMENT var (at its top level), and var."
  (let ((items '()) (env nil))
    (do () (nil)
      (cond ((atom lambda-list) (return (values (append (nreverse items) lambda-list) env)))
            ((eq (car lambda-list) '&environment)
             (setf env (second lambda-list) lambda-list (cddr lambda-list)))
            (t (push (pop lambda-list) items))))))

(define-builtin-macro djos-system::destructure-macro-form (form env lambda-list &rest body)
  "Bind the macro's whole-form and environment parameters separately, then destructure the
operands of FORM around BODY using the runtime's DESTRUCTURING-BIND."
  (multiple-value-bind (lambda-list env-var) (split-environment-parameter lambda-list)
    (let ((whole nil))
      (when (and (consp lambda-list) (eq (car lambda-list) '&whole))
        (setf whole (second lambda-list) lambda-list (cddr lambda-list)))
      `(let* (,@(when whole `((,whole ,form))) ,@(when env-var `((,env-var ,env))))
         (destructuring-bind ,lambda-list (cdr ,form) ,@body)))))

(define-builtin-macro djos-system::compile-mode (mode &key (dump-macros nil dump-p))
  "Change top-level processing for subsequent forms of this unit. Leave the current macro
dumping policy unchanged unless DUMP-MACROS is supplied."
  (setf *toplevel-mode* mode)
  (when dump-p (setf *dump-macros* dump-macros))
  '(progn))

(defun function-block-name (name)
  "Return the implicit block name of a function definition, using the accessor symbol for a (SETF
accessor) name."
  (if (consp name) (second name) name))

(define-builtin-macro defun (name lambda-list &rest body)
  "Install a named closure in the target function cell, mapping SETF names to their backing
symbols while retaining the accessor name for the implicit block."
  (multiple-value-bind (decls forms doc) (parse-body body t)
    (declare (ignore doc))
    (let ((symbol (if (consp name) (setf-function-symbol (second name)) name)))
      `(progn (,(sys "INSTALL-DEFINITION") ',symbol
               (function (,(sys "NAMED-LAMBDA") ,name ,lambda-list
                          (declare ,@decls)
                          (block ,(function-block-name name) ,@forms))) nil)
              ',name))))

(define-builtin-macro djos-system::named-lambda (name lambda-list &rest body)
  "Produce a FUNCTION form that retains NAME for the closure and its implicit block."
  `(function (,(sys "NAMED-LAMBDA") ,name ,lambda-list ,@body)))

(defun variable-documentation-form (name documentation)
  "Records DOCUMENTATION of the variable NAME, once the runtime's DOCUMENTATION table exists
(NOTE-DOCUMENTATION, clos.lisp; earlier runtime files keep none)."
  (when documentation
    `((if (,(sys "%SYMBOL-REF") ',(sys "NOTE-DOCUMENTATION") 1)
          (,(sys "NOTE-DOCUMENTATION") ',name 'variable ,documentation)
          nil))))

(defun check-variable-name (name)
  "Signal an error unless a global variable or constant can be defined as NAME.  NIL and T are static and
have no symbol's slots: storing a value there would stop the kernel."
  (when (or (not (symbolp name)) (member name '(nil t)))
    (error "~S cannot be defined as a variable or constant." name)))

(define-builtin-macro defvar (name &optional (value nil value-p) documentation)
  "Mark NAME special during compilation and at load time. Run the initializer only if
supplied and the current dynamic value is still unbound."
  (check-variable-name name)
  `(progn (eval-when (:compile-toplevel) (,(sys "NOTE-SPECIAL") ',name))
          ,@(when value-p
              ;; the value in this thread, as SBCL's BOUNDP and SET see it (THREADS.md 4)
              `((if (eq (,(sys "%SYMBOL-DYNAMIC-VALUE") ',name) (,(sys "UNBOUND-MARKER")))
                    (,(sys "%SET-SYMBOL-DYNAMIC-VALUE") ',name ,value)
                    nil)))
          (,(sys "PROCLAIM-SPECIAL") ',name)
          ,@(variable-documentation-form name documentation)
          ',name))

(define-builtin-macro defparameter (name value &optional documentation)
  "Register NAME as special and replace its dynamic value whenever this definition loads."
  (check-variable-name name)
  `(progn (eval-when (:compile-toplevel) (,(sys "NOTE-SPECIAL") ',name))
          (,(sys "%SET-SYMBOL-DYNAMIC-VALUE") ',name ,value)
          (,(sys "PROCLAIM-SPECIAL") ',name)
          ,@(variable-documentation-form name documentation)
          ',name))

(define-builtin-macro defconstant (name value &optional documentation)
  "Record the constant for subsequent compilation and initialize the target's global
value cell and constant flag at load time."
  (check-variable-name name)
  `(progn (eval-when (:compile-toplevel) (,(sys "NOTE-CONSTANT") ',name ,value))
          (,(sys "%SYMBOL-SET") ',name 0 ,value)
          (,(sys "PROCLAIM-CONSTANT") ',name)
          ,@(variable-documentation-form name documentation)
          ',name))

(define-builtin-macro define-symbol-macro (name expansion)
  "Record EXPANSION during compilation and install it unevaluated when the unit loads."
  `(progn (eval-when (:compile-toplevel) (,(sys "NOTE-SYMBOL-MACRO") ',name ',expansion))
          (setf (get ',name 'djos-system::%symbol-macro) (list ',expansion))
          ',name))

(define-builtin-macro declaim (&rest specs)
  "Apply SPECIAL and function inlining policies at compile time and when loaded."
  `(progn (eval-when (:compile-toplevel)
            ,@(mapcan (lambda (spec)
                        (case (car spec)
                          (special (mapcar (lambda (n) `(,(sys "NOTE-SPECIAL") ',n)) (cdr spec)))
                          ((inline notinline) `((,(sys "NOTE-INLINE-POLICY") ',spec)))
                          (optimize `((,(sys "NOTE-OPTIMIZE-POLICY") ',spec)))))
                      specs))
          ,@(mapcan (lambda (spec)
                      (case (car spec)
                        (special (mapcar (lambda (n) `(,(sys "PROCLAIM-SPECIAL") ',n)) (cdr spec)))
                        ((inline notinline) `((proclaim ',spec)))))
                    specs)
          nil))

(define-builtin-macro in-package (name)
  "Change the compiler's package for later top-level forms and arrange the corresponding
package selection when evaluated on the target."
  ;; at compile time the host package changes (macros such as DEFSTRUCT intern their names in it);
  ;; the unit binds *PACKAGE*, so this lasts to the end of the unit or the next IN-PACKAGE
  ;; inside a function, as an ordinary form, it sets *PACKAGE* when evaluated (EVAL-WHEN
  ;; :EXECUTE runs only when not at toplevel)
  `(progn (eval-when (:compile-toplevel)
            (,(sys "NOTE-PACKAGE") ,(string name)))
          (eval-when (:execute)
            (setq *package* (,(sys "FIND-PACKAGE-OR-DIE") ,(string name))))))

#+sbcl
(defun host-package-name (designator)
  "Use the same host package for DEFPACKAGE and for names interned by macros after IN-PACKAGE."
  (let ((name (string designator)))
    (or (car (rassoc name *host-to-target-packages* :test #'string=)) name)))

;;; Host only: on the target the runtime's own APPLY-PACKAGE-OPTIONS (environment.lisp) is the compile-time
;;; effect, and this definition, compiled into the target's compiler, would replace it with one that
;;; evaluates DEFPACKAGE, which calls APPLY-PACKAGE-OPTIONS again: an endless recursion.
#+sbcl
(defun djos-system::apply-package-options (name options)
  "DEFPACKAGE's compile-time effect on the host (the runtime's DEFPACKAGE evaluates this at compile
time, CLHS DEFPACKAGE): the host package NAME, made or brought in line with OPTIONS, so that later
forms of the file can be read and compiled in it.  Target package names are the host's (the target's
COMMON-LISP-USER is DJOS-CL-USER)."
  (eval `(defpackage ,(host-package-name name)
           ,@(mapcar (lambda (option)
                       (let ((key (car option)) (arguments (cdr option)))
                         (case key
                           ((:use) (cons key (mapcar #'host-package-name arguments)))
                           ((:import-from :shadowing-import-from)
                            (list* key (host-package-name (first arguments)) (rest arguments)))
                           (t (cons key arguments)))))
                     options))))

(defun djos-system::note-package (name)
  "Select NAME for compile-time interning, translating the target package to its host counterpart
and rejecting unknown packages."
  (setf *package* (or (find-package #+sbcl (host-package-name name) #-sbcl name)
                      (error "No package ~A." name))))

;; The runtime's macros expand places through this.  On the target it replaces the runtime's own
;; (eval.lisp), which the interpreter also calls, with its environments (EVAL-ENV structures): those
;; go to the runtime's MACROEXPAND-1.
(defun djos-system::expand-once-in-environment (form env)
  "Dispatch a single expansion to CLC for list environments or to the host macro expander for
native environments."
  (if (listp env) (clc-macroexpand-1 form env) (macroexpand-1 form env)))
