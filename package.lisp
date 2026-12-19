;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

(defpackage "DJOS"
  (:shadowing-import-from "FUNCTION" "COMPOSE" "INVERSE")
  (:shadowing-import-from "NAMED-LET" "LET" "NAMED-LAMBDA")
  (:shadowing-import-from "SERIES"
                          "DEFUN"
                          "FUNCALL"
                          ;; "LET"
                          "LET*"
                          "MULTIPLE-VALUE-BIND")
  (:use "COMMON-LISP" "ALEXANDRIA" "FOLD" "FUNCTION" "NAMED-LET" "SERIES"))
