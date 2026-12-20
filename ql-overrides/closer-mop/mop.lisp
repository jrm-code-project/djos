;;; -*- mode: lisp; -*-

(defpackage "CLOSER-MOP"
  (:nicknames "C2MOP")
  (:use "COMMON-LISP" "SB-MOP")
  (:export "DEFCLASS" "DEFGENERIC" "DEFMETHOD" "DEFINE-METHOD-COMBINATION"
           "TYPEP" "SUBTYPEP" "CLASSP" "ENSURE-FINALIZED" "SUBCLASSP"
           "REQUIRED-ARGS" "ENSURE-METHOD" "FIX-SLOT-INITARGS"
           "COMPUTE-EFFECTIVE-METHOD-FUNCTION" "WARN-ON-DEFMETHOD-WITHOUT-GENERIC-FUNCTION"))
(in-package "CLOSER-MOP")

(do-external-symbols (symbol "SB-MOP")
  (export (list symbol) "CLOSER-MOP"))

(defpackage "CLOSER-COMMON-LISP"
  (:nicknames "C2CL")
  (:use "COMMON-LISP" "CLOSER-MOP"))

(dolist (source '("COMMON-LISP" "CLOSER-MOP"))
  (do-external-symbols (symbol source)
    (export (list symbol) "CLOSER-COMMON-LISP")))

(defpackage "CLOSER-COMMON-LISP-USER"
  (:nicknames "C2CL-USER")
  (:use "CLOSER-COMMON-LISP"))

(define-symbol-macro warn-on-defmethod-without-generic-function nil)

(defun classp (object)
  "Recognize a class metaobject, not a class name."
  (typep object 'class))

(defun ensure-finalized (class &optional (errorp t))
  "Finalize CLASS if needed, optionally tolerating a non-class argument."
  (cond ((classp class) (unless (class-finalized-p class) (finalize-inheritance class)))
        (errorp (error 'type-error :datum class :expected-type 'class)))
  class)

(defun subclassp (class superclass)
  "Test the direct superclass graph without forcing class finalization."
  (let ((target (if (symbolp superclass) (find-class superclass) superclass))
        (seen nil))
    (let visit ((current (if (symbolp class) (find-class class) class)))
      (or (eq current target)
          (unless (member current seen)
            (push current seen)
            (some #'visit (class-direct-superclasses current)))))))

(defun required-args (lambda-list &optional (collector #'identity))
  "Map COLLECTOR over the required parameters of LAMBDA-LIST."
  (mapcar collector (ldiff lambda-list (member-if (lambda (arg) (member arg lambda-list-keywords))
                                                 lambda-list))))

(defun ensure-method (gf expression &key (method-class (generic-function-method-class gf))
                                     qualifiers (lambda-list (second expression))
                                     (specializers (required-args lambda-list (constantly (find-class t)))))
  "Install EXPRESSION using GF's method construction protocol and return the method."
  (multiple-value-bind (body initargs)
      (make-method-lambda gf (class-prototype method-class) expression nil)
    (let ((method (djos-system::make-method-object
                   method-class (list* :function (compile nil body) :lambda-list lambda-list
                                       :qualifiers qualifiers :specializers specializers initargs))))
      (add-method gf method)
      method)))

(defun fix-slot-initargs (initargs)
  "DJOS already supplies slot initialization arguments in standard form."
  initargs)

(defgeneric compute-effective-method-function (gf form options)
  (:documentation "Turn a computed effective method form into a variadic function.")
  (:method ((gf generic-function) form options)
    (when options (error "Unsupported method combination options: ~S" options))
    (let ((invoke (djos-system::emf-closure form)))
      (lambda (&rest args) (funcall invoke args)))))

(pushnew :closer-mop *features*)
