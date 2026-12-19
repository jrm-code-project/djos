;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "djos-let"
  :description "DJOS-LET:LET, a LET that also takes Scheme's named form, for host packages to shadow CL:LET with"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :components ((:file "named-let")))
