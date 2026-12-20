;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "flexi-streams"
  :description "DJOS subset: in-memory octet input and UTF-8 and Latin-1 conversions."
  :components ((:file "input")))
