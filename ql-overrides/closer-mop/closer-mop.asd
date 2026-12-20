;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "closer-mop"
  :description "Closer-MOP interface to DJOS's native metaobject protocol."
  :version "1.0.0"
  :components ((:file "mop")))
