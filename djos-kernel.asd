;;; -*- mode: lisp; -*-

(defsystem "djos-kernel"
  :description "First-cut DJOS UEFI kernel image"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("lap" "sysraw" "djos-compiler" "djos-constants" "djos-let")
  :components ((:file "font")
               (:file "kernel" :depends-on ("font"))
               (:file "cold" :depends-on ("kernel"))
               (:file "fasl-writer" :depends-on ("cold"))
               (:file "cold-fasload" :depends-on ("fasl-writer"))))

(defsystem "djos-kernel/test"
  :description "Boots the DJOS kernel in QEMU and checks the serial output"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-kernel" "djos-os" "fiveam")
  :components ((:file "kernel-test")))
