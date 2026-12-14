;;; -*- mode: lisp; -*-
(defsystem "djos-kernel"
  :description "The DJOS UEFI kernel image"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("lap" "sysraw" "djos-constants" "djos-let" "djos-clc")
  :components ((:file "font")
               (:file "kernel-sys")
               (:file "kernel" :depends-on ("font" "kernel-sys"))))
