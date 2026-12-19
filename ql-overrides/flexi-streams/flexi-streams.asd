;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "flexi-streams"
  :description "DJOS subset: in-memory octet input for Smart Buffer and Dexador."
  :components ((:file "input")))
