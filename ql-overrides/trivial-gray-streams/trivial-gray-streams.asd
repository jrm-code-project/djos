;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "trivial-gray-streams"
  :description "DJOS extensible streams for binary and character I/O."
  :components ((:file "streams")))
