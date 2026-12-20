(defpackage "TRIVIAL-CLTL2"
  (:use "COMMON-LISP")
  (:import-from "DJOS-LET" "COMPILER-LET")
  (:export "COMPILER-LET" "DEFINE-DECLARATION" "DECLARATION-INFORMATION"
           "VARIABLE-INFORMATION" "FUNCTION-INFORMATION" "AUGMENT-ENVIRONMENT"
           "PARSE-MACRO" "ENCLOSE"))

(in-package "TRIVIAL-CLTL2")

(defvar *handlers* (make-hash-table :test #'eq))

(defmacro define-declaration (name parameters &body body)
  "Register a handler for free declarations in CLC macro environments."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (proclaim '(declaration ,name))
     (setf (gethash ',name *handlers*) (lambda ,parameters ,@body))
     ',name))

(defun optimization-policy (environment)
  "Merge lexical OPTIMIZE declarations, defaulting unspecified qualities to 1."
  (let ((policy (mapcar (lambda (name) (list name 1))
                        '(speed safety space debug compilation-speed))))
    (when (listp environment)
      (dolist (entry (reverse environment))
        (when (eq (first entry) :declarations)
          (dolist (spec (third entry))
            (when (and (consp spec) (eq (first spec) 'optimize))
              (dolist (quality (rest spec))
                (let ((setting (assoc (if (consp quality) (first quality) quality) policy)))
                  (when setting
                    (setf (second setting) (if (consp quality) (second quality) 3))))))))))
    policy))

(defun declaration-information (name &optional environment)
  "Return the optimization policy or the innermost matching :DECLARE value."
  (when (eq name 'optimize)
    (return-from declaration-information (optimization-policy environment)))
  (let ((handler (gethash name *handlers*)))
    (when (and handler (listp environment))
      (dolist (entry environment)
        (when (eq (first entry) :declarations)
          (dolist (spec (third entry))
            (when (and (consp spec) (eq (first spec) name))
              (multiple-value-bind (kind information) (funcall handler spec environment)
                (when (and (eq kind :declare) (eq (car information) name))
                  (return-from declaration-information (cdr information)))))))))))
