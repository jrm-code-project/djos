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
  ;; NIL and T are static: their values are themselves
  (if (or (null symbol) (eq symbol t)) t (not (eq (%symbol-dynamic-value (%check-symbol symbol)) (%unbound-marker)))))
(defun %check-symbol* (s)
  (cond ((null s) nil) ((eq s t) t) (t (%check-symbol s))))

(defun set (symbol value)
  (%check-symbol symbol)
  (when (logtest (%symbol-flags symbol) 4)
    (error "~S is a constant and cannot be set." symbol))
  (%set-symbol-dynamic-value symbol value))
(defun (setf symbol-value) (value symbol) (set symbol value))
(defun makunbound (symbol)
  (%check-symbol symbol)
  (when (or (null symbol) (eq symbol t)) (error 'simple-error :format-control "~S is a constant." :format-arguments (list symbol)))
  (%set-symbol-dynamic-value symbol (%unbound-marker))
  symbol)

(defun %symbol-flags (symbol) (if (or (null symbol) (eq symbol t)) 4 (%symbol-ref symbol 5)))

(defvar %*static-plists* (list nil nil))  ; NIL's, then T's
(defun symbol-plist (symbol) (if (or (null symbol) (eq symbol t)) (%static-plist symbol) (%symbol-ref (%check-symbol symbol) 2)))
(defun (setf symbol-plist) (plist symbol)
  (%check-symbol symbol)
  ;; the static NIL and T have no slots: their plists are kept aside
  (if (or (null symbol) (eq symbol t))
      (setq %*static-plists* (if symbol (list (car %*static-plists*) plist) (list plist (cadr %*static-plists*))))
      (%symbol-set symbol 2 plist))
  plist)
(defun %static-plist (symbol) (if symbol (cadr %*static-plists*) (car %*static-plists*)))

(defun get (symbol indicator &optional default)
  (let ((plist (symbol-plist symbol)))
    (loop (when (null plist) (return default))
          (when (eq (car plist) indicator) (return (cadr plist)))
          (setq plist (cddr plist)))))
(defun (setf get) (value symbol indicator &optional default)
  (declare (ignore default))
  (%check-symbol symbol)
  (if (or (null symbol) (eq symbol t))
      (progn (setf (symbol-plist symbol) (%putf (symbol-plist symbol) indicator value)) value)
      (%put symbol indicator value)))
(defun remprop (symbol indicator)
  (let ((plist (symbol-plist symbol)) (previous nil))
    (loop (when (null plist) (return nil))
          (when (eq (car plist) indicator)
            (if previous (rplacd (cdr previous) (cddr plist)) (setf (symbol-plist symbol) (cddr plist)))
            (return t))
          (setq previous plist plist (cddr plist)))))

(defun copy-symbol (symbol &optional copy-properties)
  (let ((new (make-symbol (symbol-name symbol))))
    (when copy-properties
      (when (boundp symbol) (%symbol-set new 0 (symbol-value symbol)))
      (%symbol-set new 1 (%symbol-ref symbol 1))
      (%symbol-set new 2 (copy-list (symbol-plist symbol))))
    new))

;;; ---- function names

(defun %setf-function-symbol (name)
  (let* ((package (symbol-package name))
         (package-name (and package (package-name package))))
    (intern (if (or (null package) (equal package-name "COMMON-LISP") (equal package-name "DJOS-SYSTEM"))
                (concatenate 'string "(SETF " (symbol-name name) ")")
                (concatenate 'string "(SETF " package-name "::" (symbol-name name) ")"))
            "DJOS-SYSTEM")))

(defun %function-name-symbol (name)
  (cond ((symbolp name) name)
        ((and (consp name) (eq (car name) 'setf) (consp (cdr name)) (symbolp (cadr name)) (null (cddr name)))
         (%setf-function-symbol (cadr name)))
        (t (error 'type-error :datum name :expected-type '(or symbol (cons (eql setf) (cons symbol null)))))))

(defun fboundp (name)
  (let ((s (%function-name-symbol name)))
    (and s (not (eq s t)) (or (%symbol-ref s 1) (special-operator-p s)) t)))

(defun fdefinition (name)
  (let* ((s (%function-name-symbol name)) (f (and s (not (eq s t)) (%symbol-ref s 1))))
    (cond ((and f (not (logtest (%symbol-flags s) 8))) f)
          (f (lambda (&rest arguments) (declare (ignore arguments)) (error (quote undefined-function) :name name)))
          ((and (symbolp name) (special-operator-p name))
           (lambda (&rest arguments) (declare (ignore arguments)) (error (quote undefined-function) :name name)))
          (t (error 'undefined-function :name name)))))

(defun symbol-function (symbol) (fdefinition (%check-symbol symbol)))

(defun (setf fdefinition) (function name)
  (let ((s (%function-name-symbol name)))
    (%symbol-set s 5 (logand (%symbol-flags s) (lognot 8)))
    (%symbol-set s 1 function)
    function))
(defun (setf symbol-function) (function symbol) (setf (fdefinition symbol) function))
;; the setters SETF expands to (macros.lisp)
(defun %set-fdefinition (name function) (funcall #'(setf fdefinition) function name))
(defun %set-symbol-function (symbol function) (funcall #'(setf fdefinition) function (%check-symbol symbol)))

(defun fmakunbound (name)
  (let ((s (%function-name-symbol name)))
    (%symbol-set s 1 nil)
    (%symbol-set s 5 (logand (%symbol-flags s) (lognot 8)))
    name))

;;; ---- macros and special operators

(defparameter *special-operators*
  '(block catch eval-when flet function go if labels let let* load-time-value locally macrolet
    multiple-value-call multiple-value-prog1 progn progv quote return-from setq symbol-macrolet
    tagbody the throw unwind-protect))

(defun special-operator-p (symbol)
  (and (member (%check-symbol* symbol) *special-operators*) t))

(defun macro-function (symbol &optional environment)
  (let ((local (and environment (%environment-macro environment symbol))))
    (cond (local (if (eq local :shadowed) nil local))
          ((and symbol (not (eq symbol t)) (logtest (%symbol-flags (%check-symbol symbol)) 8)) (%symbol-ref symbol 1))
          (t nil))))

;; %ENVIRONMENT-MACRO and %SYMBOL-MACRO-EXPANSION are in eval.lisp, with the environments

(defun %set-macro-function (symbol function)
  (%symbol-set symbol 1 function)
  (%symbol-set symbol 5 (logior (%symbol-flags symbol) 8))
  symbol)

(defun (setf macro-function) (function symbol &optional environment)
  (declare (ignore environment))
  (%set-macro-function symbol function)
  function)

(defvar %*compiler-macros* nil)
(defun compiler-macro-function (name &optional environment)
  (declare (ignore environment))
  (cdr (assoc name %*compiler-macros* :test #'equal)))
(defun (setf compiler-macro-function) (function name &optional environment)
  (declare (ignore environment))
  (setq %*compiler-macros* (cons (cons name function) (remove name %*compiler-macros* :key #'car :test #'equal)))
  function)

(defun function-lambda-expression (function)
  (unless (functionp function) (error 'type-error :datum function :expected-type 'function))
  (values nil t nil))

(defun constantp (form &optional environment)
  (declare (ignore environment))
  (cond ((symbolp form) (or (null form) (eq form t) (keywordp form) (logtest (%symbol-flags form) 4)))
        ((consp form) (and (eq (car form) 'quote) (consp (cdr form)) (null (cddr form))))
        (t t)))

(defvar *macroexpand-hook* 'funcall)

(defun macroexpand-1 (form &optional environment)
  (cond ((and (consp form) (symbolp (car form)) (macro-function (car form) environment))
         (values (funcall *macroexpand-hook* (macro-function (car form) environment) form environment) t))
        ((and (symbolp form) form (%symbol-macro-expansion form environment))
         (values (car (%symbol-macro-expansion form environment)) t))
        (t (values form nil))))

(defun macroexpand (form &optional environment)
  (let ((expanded-any nil))
    (loop (multiple-value-bind (new expanded) (macroexpand-1 form environment)
            (unless expanded (return (values form expanded-any)))
            (setq form new expanded-any t)))))
