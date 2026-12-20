;;; -*- mode: lisp; -*-
;;; DJOS-LET: a LET that also takes Scheme's named form on the host.  SBCL's package lock keeps
;;; CL:LET as it is, so a package that wants the named form shadows LET with this one, and imports
;;; the folds:
;;;
;;;   (defpackage "MY-PACKAGE" (:use "COMMON-LISP")
;;;     (:shadowing-import-from "DJOS-LET" "LET") (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))
;;;
;;; CLC's own LET takes the named form already (clc-convert.lisp NAMED-LET-FORM); CLC compiles
;;; DJOS-LET:LET as CL:LET, and on the target DJOS-LET:LET is CL:LET itself.
;;;
;;; FOLD-LEFT and FOLD-RIGHT, the list folds, are here too; on the target they are the runtime's
;;; (lists.lisp), which the target's DJOS-LET exports. COMPILER-LET names
;;; CLC's special operator so the host can read explicitly qualified forms.

(defpackage "DJOS-LET"
  (:use "COMMON-LISP")
  (:shadow "LET")
  (:export "LET" "COMPILER-LET" "FOLD-LEFT" "FOLD-RIGHT"))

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

(defun fold-left (function initial list &rest lists)
  "Collapses the lists from the left: FUNCTION is called with the state so far and the next element
of each list, (FUNCTION STATE ITEM1 ... ITEMN), starting from INITIAL, and its value is the next
state; the last state is returned, INITIAL for an empty list.  Stops at the end of the shortest list.
The state comes first, as INITIAL comes before the lists."
  (if (endp lists)
      (let next ((state initial) (list list))
        (if (endp list) state (next (funcall function state (first list)) (rest list))))
      (let next ((state initial) (lists (cons list lists)))
        (if (some #'endp lists)
            state
            (next (apply function state (mapcar #'first lists)) (mapcar #'rest lists))))))

(defun fold-right (function list &rest lists-and-final)
  "(FOLD-RIGHT FUNCTION LIST1 ... LISTN FINAL): collapses the lists from the right, (FUNCTION ITEM1
... ITEMN STATE) with the state so far last, starting from FINAL, and returns the last state.  The
elements of each list are taken up to the length of the shortest.  The state comes last, as FINAL
comes after the lists.  Runs in constant stack (on reversed copies of the lists)."
  (let ((lists (cons list (butlast lists-and-final)))
        (final (first (last lists-and-final))))
    (if (endp lists-and-final)
        (error "FOLD-RIGHT needs a list and a final value.")
        (if (endp (rest lists))
            (fold-left (lambda (state item) (funcall function item state)) final (reverse list))
            (let ((count (fold-left (lambda (n items) (min n (length items)))
                                    (length list) (rest lists))))
              (apply #'fold-left
                     (lambda (state &rest items) (apply function (append items (list state))))
                     final
                     (mapcar (lambda (l) (reverse (subseq l 0 count))) lists)))))))
