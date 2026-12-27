;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; What the scripts beside this file (build.lisp, run-tests.lisp, make-*-disk.lisp) load first: Quicklisp, and the
;;; directories of DJOS and LAP for ASDF.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(defparameter cl-user::*djos-directory*
  (make-pathname :name nil :type nil :version nil :defaults *load-truename*)
  "The repository's root.")

(dolist (dir (list (merge-pathnames "../lap/" cl-user::*djos-directory*) cl-user::*djos-directory*))
  (pushnew (truename dir) asdf:*central-registry* :test #'equal))
