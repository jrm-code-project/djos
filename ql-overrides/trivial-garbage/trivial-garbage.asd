;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

;;;; DJOS override of trivial-garbage (public domain API by Luis Oliveira).

(defsystem trivial-garbage
  :description "DJOS finalizers and weak pointers; hash tables retain strong references."
  :licence "Public Domain"
  :components ((:file "trivial-garbage")))
