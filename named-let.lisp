;;; -*- mode: lisp; -*-
;;; DJOS-LET: a LET that also takes Scheme's named form on the host.  SBCL's package lock keeps
;;; CL:LET as it is, so a package that wants the named form shadows LET with this one:
;;;
;;;   (defpackage "MY-PACKAGE" (:use "COMMON-LISP") (:shadowing-import-from "DJOS-LET" "LET"))
;;;
;;; CLC's own LET takes the named form already (clc-convert.lisp NAMED-LET-FORM); CLC compiles
;;; DJOS-LET:LET as CL:LET, and on the target DJOS-LET:LET is CL:LET itself.

(defpackage "DJOS-LET"
  (:use "COMMON-LISP")
  (:shadow "LET")
  (:export "LET"))

(in-package "DJOS-LET")

(defmacro let (bindings-or-name &body body)
  "CL's LET, or, when BINDINGS-OR-NAME is a symbol other than NIL, Scheme's named LET:
(LET NAME ((VAR INIT) ...) DECLARATION* FORM*).  The INITs are evaluated left to right outside the
scope of NAME and the VARs; BODY then runs with each VAR bound to its value and NAME bound, as a
local function, to a function of the VARs that runs BODY again with new values.  A call to NAME in
tail position loops: SBCL merges tail calls unless DEBUG is 3, but does not promise to, so a loop
that may run millions of times on the host belongs in DO or DOTIMES.  A binding may be a bare VAR
or (VAR), bound to NIL.  Returns the values of BODY."
  (if (and bindings-or-name (symbolp bindings-or-name))
      (destructuring-bind (bindings &rest forms) body
        (cl:let ((vars (mapcar (lambda (b) (if (consp b) (first b) b)) bindings))
                 (inits (mapcar (lambda (b) (if (consp b) (second b) nil)) bindings)))
          `((lambda ,vars (labels ((,bindings-or-name ,vars ,@forms)) (,bindings-or-name ,@vars)))
            ,@inits)))
      `(cl:let ,bindings-or-name ,@body)))
