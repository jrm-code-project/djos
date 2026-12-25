;;; -*- mode: lisp; -*-
;;; Quicklisp on DJOS (DECISIONS.md D44): QL-SETUP, what the client's own setup.lisp would define.
;;;
;;; That file finds the home directory and loads ASDF and the client; here the client is linked from
;;; FASLs instead, so only the home directory and its two functions are needed.  Loaded on the target
;;; right after the client's package.lisp: the network files use QMERGE when they load (http.lisp's
;;; *PROXY-URL* reads the proxy-url configuration value).

(in-package "QL-SETUP")

(defvar *quicklisp-home* #p"/quicklisp/"
  "Where Quicklisp keeps its files on the target: the volume in memory.")

(defun qmerge (pathname)
  "PATHNAME merged with the base Quicklisp directory."
  (merge-pathnames pathname *quicklisp-home*))

(defun qenough (pathname)
  "PATHNAME relative to the Quicklisp home."
  (enough-namestring pathname *quicklisp-home*))
