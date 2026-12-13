;;; -*- mode: lisp; -*-
(defsystem "djos-kernel"
  :description "The DJOS UEFI kernel image"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("lap" "sysraw" "djos-constants" "djos-let")
  :components ((:file "font")
               (:file "kernel" :depends-on ("font"))))
