;;; -*- mode: lisp; -*-
;;; CLC on the target (D42).  Only the compiler source the target compiles holds this file
;;; (/src/compiler.lisp: constants.lisp, clc.lisp, clc-ir.lisp, clc-convert.lisp, clc-analyze.lisp,
;;; clc-optimize.lisp, clc-codegen.lisp (and its parts), clc-asm.lisp, clc-unit.lisp, clc-build.lisp,
;;; then this): loaded on the target, it makes COMPILE-FILE compile natively, and lets the runtime's
;;; macros look things up in CLC's lexical environments.

(in-package "DJOS-CLC")

(setq djos-system::*compiler-macro-visible?* #'compiler-macro-visible?)

;;; The runtime's macros receive CLC's environments as &ENVIRONMENT (eval.lisp, foreign
;;; environments): CLC answers for its local macros and symbol macros, and for the macros it noted.
(setq djos-system::*foreign-environment-macro*
      (lambda (environment symbol)
        (let ((entry (lookup :macro symbol environment)))
          (cond ((and entry (eq (first entry) :macro)) (third entry))
                (entry :shadowed)
                (t (gethash symbol *macros*))))))

(setq djos-system::*foreign-environment-symbol-macro*
      (lambda (environment symbol)
        (let ((entry (lookup :symbol-macro symbol environment)))
          (cond ((and entry (eq (first entry) :symbol-macro)) (list (third entry)))
                (entry :shadowed)
                ((nth-value 1 (gethash symbol *symbol-macros*)) (list (gethash symbol *symbol-macros*)))
                (t nil)))))

(defun native-compile-file (input-file &key output-file (verbose *compile-verbose*) print external-format)
  "COMPILE-FILE on the target: the forms of INPUT-FILE, each read after the one before it has been
processed, compiled into one unit named after the file, written as a native FASL (one member).
Gensym names start from 0, so compiling the same file twice gives the same bytes.  The second and third values say
whether there were warnings, and whether any was more than a STYLE-WARNING."
  (declare (ignore external-format))
  (let* ((input (merge-pathnames input-file))
         (output (compile-file-pathname input :output-file output-file))
         (*compile-file-pathname* input)
         (*compile-file-truename* (truename input))
         (*gensym-counter* 0)
         ;; a DEFMACRO also compiles the code that installs the macro when the FASL is loaded
         (*dump-macros* t)
         (*package* *package*)
         (*readtable* *readtable*)
         (eof (list nil)) (warnings? nil) (failure? nil))
    (when verbose (format t "~&; compiling ~A~%" (namestring input)))
    (let ((bytes (with-open-file (in input)
                  (handler-bind ((warning (lambda (warning)
                                            (setq warnings? t)
                                            (unless (typep warning 'style-warning) (setq failure? t)))))
                   (unit-object-bytes (lambda ()
                                        (let ((form (read in nil eof)))
                                          ;; PRINT: each toplevel form's operator and name, as it is reached
                                          (when (and print (consp form))
                                            (format t "~&; ~S~@[ ~S~]~%" (car form)
                                                    (and (consp (cdr form)) (atom (cadr form)) (cadr form)))
                                            (finish-output))
                                          (if (eq form eof) (values nil t) (values form nil))))
                                      :name (string-upcase (pathname-name input)))))))
      (djos-system::write-file-bytes output (djos-system::fasl-bundle-bytes (list bytes)))
      (when verbose (format t "~&; wrote ~A, ~D bytes~%" (namestring output) (+ 16 (length bytes))))
      (values (truename output) warnings? failure?))))

(setf (fdefinition 'compile-file) #'native-compile-file)

(defun definition-warnings (definition)
  "COMPILE's check of a lambda expression: convert it as COMPILE-FILE would, for the warnings, and throw the result away.
Return whether there were any, and whether any was more than a STYLE-WARNING."
  (let ((warnings? nil) (failure? nil) (top (make-fn :name "COMPILE")))
    (handler-bind ((warning (lambda (warning)
                              (setq warnings? t)
                              (unless (typep warning 'style-warning) (setq failure? t)))))
      (let ((djos-system::*definition-checker* nil) (*gensym-counter* *gensym-counter*)
            (*unit-safety* djos-system::*safety*) (*unit-speed* djos-system::*speed*)
            (*inline-policies* (make-hash-table :test #'eq)) (*inline-definitions* (make-hash-table :test #'eq))
            (*structure-functions* (make-hash-table :test #'eq))
            (*toplevel-nodes* '()) (*ltv-forms* '()) (*ltv-cells* '()) (*literal-cells* nil) (*source-forms* nil)
            (*current-fn* top))
        ;; the evaluator takes some definitions the compiler does not: those are no worse for it
        (handler-case (convert `(function ,definition) nil) (error () nil))))
    (values warnings? failure?)))

(setq djos-system::*definition-checker* #'definition-warnings)
