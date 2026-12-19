;;; -*- mode: lisp; -*-
;;;; DJOS port of trivial-garbage's API. Weak tables remain ordinary hash tables.

(defpackage #:trivial-garbage
  (:use #:cl)
  (:import-from "DJOS-SYSTEM" "MAKE-WEAK-POINTER" "WEAK-POINTER-VALUE"
                "FINALIZE" "CANCEL-FINALIZATION")
  (:shadow #:make-hash-table)
  (:nicknames #:tg)
  (:export #:gc
           #:make-weak-pointer
           #:weak-pointer-value
           #:weak-pointer-p
           #:make-weak-hash-table
           #:hash-table-weakness
           #:finalize
           #:cancel-finalization))

(in-package #:trivial-garbage)

(defun weak-pointer-p (object)
  "Implement the Trivial Garbage predicate with DJOS's weak pointer test."
  (djos-system::weak-pointer? object))

(defun gc (&key full verbose)
  "Collect the nursery, or every generation with FULL. Finalizers run asynchronously."
  (declare (ignore verbose))
  (djos-system::%gc (if full 3 0))
  nil)

(defun make-weak-hash-table (&rest args &key weakness weakness-matters &allow-other-keys)
  "An ordinary hash table: WEAKNESS is accepted and ignored."
  (declare (ignore weakness weakness-matters))
  (let ((args (copy-list args)))
    (remf args :weakness)
    (remf args :weakness-matters)
    (apply #'cl:make-hash-table args)))

(defun make-hash-table (&rest args)
  (apply #'make-weak-hash-table args))

(defun hash-table-weakness (hash-table)
  (declare (ignore hash-table))
  nil)
