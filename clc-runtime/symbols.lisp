;;; -*- mode: lisp; -*-
;;; Symbols and global definitions (CLHS 10, 5.3): value and function cells, property lists,
;;; FDEFINITION with (SETF name) function names, macro functions and special operators.
;;;
;;; Symbol slots: 0 value, 1 function, 2 plist, 3 name, 4 package, 5 flags (1 keyword, 2 special,
;;; 4 constant, 8 macro: the function cell holds the macro function).  (SETF NAME) functions live
;;; in the function cell of the DJOS-SYSTEM symbol "(SETF NAME)" ("(SETF PACKAGE::NAME)" unless
;;; NAME is in COMMON-LISP or DJOS-SYSTEM), as the compiler names them.

(in-package "DJOS-SYSTEM")

(defun boundp (symbol)
  "Test whether SYMBOL has a value in the current dynamic environment."
  ;; NIL and T are static: their values are themselves
  (if (or (null symbol) (eq symbol t)) t (not (eq (%symbol-dynamic-value (check-symbol symbol)) (unbound-marker)))))
(defun check-symbol* (s)
  "Accept NIL and T directly and check that any other S is a symbol."
  (cond ((null s) nil) ((eq s t) t) (t (check-symbol s))))

(defun set (symbol value)
  "Store VALUE in SYMBOL's current binding, rejecting constants."
  (check-symbol symbol)
  (when (logtest (%symbol-flags symbol) 4)
    (error "~S is a constant and cannot be set." symbol))
  (%set-symbol-dynamic-value symbol value))
(defun (setf symbol-value) (value symbol)
  "Set SYMBOL's dynamic value and return VALUE."
  (set symbol value))
(defun makunbound (symbol)
  "Mark SYMBOL's current binding unbound and return SYMBOL; reject NIL and T."
  (check-symbol symbol)
  (when (or (null symbol) (eq symbol t)) (error 'simple-error :format-control "~S is a constant." :format-arguments (list symbol)))
  (%set-symbol-dynamic-value symbol (unbound-marker))
  symbol)

(defun %symbol-flags (symbol)
  "Read the symbol flag bits, supplying the constant bit for NIL and T."
  (if (or (null symbol) (eq symbol t)) 4 (%symbol-ref symbol 5)))

(defvar *static-plists* (list nil nil)
  "Property lists for the two slotless symbols, NIL followed by T.")  ; NIL's, then T's
(defun symbol-plist (symbol)
  "Return the property list associated with SYMBOL."
  (if (or (null symbol) (eq symbol t)) (static-plist symbol) (%symbol-ref (check-symbol symbol) 2)))
(defun (setf symbol-plist) (plist symbol)
  "Replace SYMBOL's entire property list and return PLIST."
  (check-symbol symbol)
  ;; the static NIL and T have no slots: their plists are kept aside
  (if (or (null symbol) (eq symbol t))
      (setq *static-plists* (if symbol (list (car *static-plists*) plist) (list plist (cadr *static-plists*))))
      (%symbol-set symbol 2 plist))
  plist)
(defun static-plist (symbol)
  "Fetch the separate property list for the static symbol NIL or T."
  (if symbol (cadr *static-plists*) (car *static-plists*)))

(defun get (symbol indicator &optional default)
  "Return the first property with an indicator EQ to INDICATOR, or DEFAULT."
  (let ((plist (symbol-plist symbol)))
    (do () ((null plist) default)
      (when (eq (car plist) indicator) (return (cadr plist)))
      (setq plist (cddr plist)))))
(defun (setf get) (value symbol indicator &optional default)
  "Store and return VALUE under INDICATOR on SYMBOL, ignoring DEFAULT."
  (declare (ignore default))
  (check-symbol symbol)
  (if (or (null symbol) (eq symbol t))
      (progn (setf (symbol-plist symbol) (putf (symbol-plist symbol) indicator value)) value)
      (put-symbol-property symbol indicator value)))
(defun remprop (symbol indicator)
  "Remove the first property matching INDICATOR by EQ and report whether it existed."
  (let ((plist (symbol-plist symbol)) (previous nil))
    (do () ((null plist) nil)
      (when (eq (car plist) indicator)
        (if previous (rplacd (cdr previous) (cddr plist)) (setf (symbol-plist symbol) (cddr plist)))
        (return t))
      (setq previous plist plist (cddr plist)))))

(defun copy-symbol (symbol &optional copy-properties)
  "Make an uninterned namesake, optionally copying bindings and the plist spine."
  (let ((new (make-symbol (symbol-name symbol))))
    (when copy-properties
      (when (boundp symbol) (%symbol-set new 0 (symbol-value symbol)))
      (%symbol-set new 1 (%symbol-ref symbol 1))
      (%symbol-set new 2 (copy-list (symbol-plist symbol))))
    new))

;;; ---- function names

(defun setter-function-name (name)
  "The compiler's spelling of the SETF function for the symbol NAME."
  (let* ((package (symbol-package name))
         (package-name (and package (package-name package))))
    (if (or (null package) (equal package-name "COMMON-LISP") (equal package-name "DJOS-SYSTEM"))
        (concatenate 'string "(SETF " (symbol-name name) ")")
        (concatenate 'string "(SETF " package-name "::" (symbol-name name) ")"))))

(defun function-name-symbol (name &optional (intern? t))
  "Resolve a symbol or (SETF symbol) name to its function-cell symbol.  A SETF function's is in DJOS-SYSTEM; if it is not
there yet, it is interned, or the value is NIL if INTERN? is false."
  (cond ((symbolp name) name)
        ((and (consp name) (eq (car name) 'setf) (consp (cdr name)) (symbolp (cadr name)) (null (cddr name)))
         (let ((spelling (setter-function-name (cadr name))))
           (values (if intern? (intern spelling "DJOS-SYSTEM") (find-symbol spelling "DJOS-SYSTEM")))))
        (t (error 'type-error :datum name :expected-type '(or symbol (cons (eql setf) (cons symbol null)))))))

(defun fboundp (name)
  "Test for a global function, macro or special operator named NAME."
  ;; interning nothing: CODE-NAMES asks for every symbol's SETF function, and used to add as many symbols each time
  (let ((s (function-name-symbol name nil)))
    (and s (not (eq s t)) (or (%symbol-ref s 1) (special-operator-p s)) t)))

(defun fdefinition (name)
  "Return NAME's global definition; macro and special operator stand-ins fail when called."
  (let* ((s (function-name-symbol name)) (f (and s (not (eq s t)) (%symbol-ref s 1))))
    (cond ((and f (not (logtest (%symbol-flags s) 8))) f)
          (f (lambda (&rest arguments) (declare (ignore arguments)) (error (quote undefined-function) :name name)))
          ((and (symbolp name) (special-operator-p name))
           (lambda (&rest arguments) (declare (ignore arguments)) (error (quote undefined-function) :name name)))
          (t (error 'undefined-function :name name)))))

(defun symbol-function (symbol)
  "Read SYMBOL's global function definition, signaling UNDEFINED-FUNCTION if absent."
  (fdefinition (check-symbol symbol)))

(defun (setf fdefinition) (function name)
  "Install FUNCTION under NAME, clearing any macro flag, and return FUNCTION."
  (install-definition (function-name-symbol name) function nil))
(defun (setf symbol-function) (function symbol)
  "Replace SYMBOL's global definition with FUNCTION and return it."
  (setf (fdefinition symbol) function))
;; the setters SETF expands to (macros.lisp)
(defun set-fdefinition (name function)
  "Set NAME's definition with the argument order used by SETF expansions."
  (funcall #'(setf fdefinition) function name))
(defun set-symbol-function (symbol function)
  "Check SYMBOL and install FUNCTION using SETF expansion argument order."
  (funcall #'(setf fdefinition) function (check-symbol symbol)))

(defun fmakunbound (name)
  "Clear NAME's function cell and macro flag and return NAME."
  (install-definition (function-name-symbol name) nil nil)
  name)

;;; ---- macros and special operators

(defparameter *special-operators*
  '(block catch compiler-let eval-when flet function go if labels let let* load-time-value locally macrolet
    multiple-value-call multiple-value-prog1 progn progv quote return-from setq symbol-macrolet
    tagbody the throw unwind-protect)
  "Symbols recognized as Common Lisp special operators.")

(defun special-operator-p (symbol)
  "Test whether SYMBOL names a special operator."
  (and (member (check-symbol* symbol) *special-operators*) t))

(defun macro-function (symbol &optional environment)
  "Look up SYMBOL's macro expander, respecting lexical shadowing in ENVIRONMENT."
  (let ((local (and environment (environment-macro environment symbol))))
    (cond (local (if (eq local :shadowed) nil local))
          ((and symbol (not (eq symbol t)) (logtest (%symbol-flags (check-symbol symbol)) 8)) (%symbol-ref symbol 1))
          (t nil))))

;; ENVIRONMENT-MACRO and SYMBOL-MACRO-EXPANSION are in eval.lisp, with the environments

(defun set-macro-function (symbol function)
  "Install FUNCTION as a global macro expander and return SYMBOL."
  (install-definition symbol function t)
  symbol)

(defun (setf macro-function) (function symbol &optional environment)
  "Set the global macro expander for SYMBOL and return FUNCTION."
  (declare (ignore environment))
  (set-macro-function symbol function)
  function)

(defvar *compiler-macros* nil
  "Association list of global function names and their compiler macro expanders.")
(defvar *compiler-macro-visible?* nil
  "CLC's visibility check for compiler macros queried with a compiler environment.")
(defun compiler-macro-function (name &optional environment)
  "Return the global expander unless a local function or NOTINLINE hides it."
  (let ((expander (cdr (assoc name *compiler-macros* :test #'equal))))
    (when (and expander
               (if (and *compiler-macro-visible?* (listp environment))
                   (funcall *compiler-macro-visible?* name environment)
                   (not (or (and environment (env-fun environment name))
                            (eq (get (function-name-symbol name) 'inline-policy) 'notinline)))))
      expander)))
(defun (setf compiler-macro-function) (function name &optional environment)
  "Replace NAME's global compiler macro entry and return FUNCTION."
  (declare (ignore environment))
  (setq *compiler-macros* (cons (cons name function) (remove name *compiler-macros* :key #'car :test #'equal)))
  function)

(defun function-lambda-expression (function)
  "Validate FUNCTION and return NIL, T, NIL because no source or name is retained here."
  (unless (functionp function) (error 'type-error :datum function :expected-type 'function))
  (values nil t nil))

(defun constantp (form &optional environment)
  "Recognize constant symbols, quoted objects and self-evaluating atoms."
  (declare (ignore environment))
  (cond ((symbolp form) (or (null form) (eq form t) (keywordp form) (logtest (%symbol-flags form) 4)))
        ((consp form) (and (eq (car form) 'quote) (consp (cdr form)) (null (cddr form))))
        (t t)))

(defvar *macroexpand-hook* 'funcall
  "Function designator called with a macro expander, its form and environment.")

(defun macroexpand-1 (form &optional environment)
  "Expand one outer macro or symbol macro and report expansion as a second value."
  (cond ((and (consp form) (symbolp (car form)) (macro-function (car form) environment))
         (values (funcall *macroexpand-hook* (macro-function (car form) environment) form environment) t))
        ((and (symbolp form) form (symbol-macro-expansion form environment))
         (values (car (symbol-macro-expansion form environment)) t))
        (t (values form nil))))

(defun macroexpand (form &optional environment)
  "Repeat outermost expansion and return the result and whether any expansion occurred."
  (let next ((form form) (expanded-any nil))
    (multiple-value-bind (new expanded) (macroexpand-1 form environment)
      (if expanded (next new t) (values form expanded-any)))))
