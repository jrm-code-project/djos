;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "djos"
  :description "A Common Lisp operating system"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :License "MIT"
  :depends-on ("alexandria" "fold" "function" "named-let" "series")
  :components ((:file "package")))
