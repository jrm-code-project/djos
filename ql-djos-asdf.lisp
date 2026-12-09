;;; -*- mode: lisp; -*-
;;; Quicklisp on DJOS (DECISIONS.md D56): package ASDF, until ASDF itself runs on the target.
;;;
;;; The Quicklisp client names a few of ASDF's functions, variables and conditions.  This file gives
;;; them a package to be read into, and definitions that are right for a Lisp with no systems: no
;;; system is found, so QUICKLOAD finds Quicklisp's own, installs their releases (download, gunzip,
;;; untar) and then stops where ASDF would load them.  It is replaced when ASDF and UIOP load.
;;; Cross-compiled with the client, before its package.lisp.  The host loads it too, as it loads each
;;; client file, while its own ASDF is renamed aside (clc-quicklisp.lisp).

(defpackage "ASDF"
  (:use "COMMON-LISP")
  (:export "*SYSTEM-DEFINITION-SEARCH-FUNCTIONS*" "CLEAR-SYSTEM" "COMPONENT-NAME" "FIND-SYSTEM"
           "INITIALIZE-SOURCE-REGISTRY" "LOAD-SYSTEM" "MAP-SYSTEMS" "MISSING-DEPENDENCY"
           "MISSING-DEPENDENCY-OF-VERSION" "SYSTEM" "SYSTEM-SOURCE-DIRECTORY"))

(in-package "ASDF")

(defvar *system-definition-search-functions* '()
  "Functions of a system's name that return its system definition file, or NIL.")

(defclass system ()
  ((name :initarg :name :reader component-name)))

(define-condition missing-dependency (error)
  ((required-by :initarg :required-by :reader missing-required-by)
   (requires :initarg :requires :reader missing-requires))
  (:report (lambda (c s) (format s "Component ~S not found, required by ~S"
                                 (missing-requires c) (missing-required-by c)))))

(define-condition missing-dependency-of-version (missing-dependency) ())

(defun %no-asdf (what)
  (error "ASDF is not on DJOS yet: cannot ~A." what))

(defvar %*asdf-system* (make-instance 'system :name "asdf")
  "ASDF's own system, which every system depends on (Quicklisp's systems.txt lists it).")

(defun find-system (name &optional (error-p t))
  "ASDF's own system for \"asdf\"; no other system is defined (with ERROR-P, an error)."
  (cond ((string-equal (if (typep name 'system) (component-name name) (string name)) "asdf")
         %*asdf-system*)
        (error-p (%no-asdf (format nil "find system ~A" name)))
        (t nil)))

(defun clear-system (name)
  (declare (ignore name))
  nil)

(defun map-systems (function)
  (declare (ignore function))
  nil)

(defun initialize-source-registry (&optional parameter)
  (declare (ignore parameter))
  nil)

(defun load-system (name &rest keys)
  (declare (ignore keys))
  (%no-asdf (format nil "load system ~A" name)))

(defun system-source-directory (system)
  (declare (ignore system))
  nil)
