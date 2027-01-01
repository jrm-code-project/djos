;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "djos-kernel"
  :description "The DJOS UEFI kernel image"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("lap" "sysraw" "djos-constants" "djos-let" "djos-clc")
  :components
  ((:file "font")
   (:module "kernel" :depends-on ("font")
    :components ((:file "kernel-sys")
                 (:file "kernel" :depends-on ("kernel-sys"))
                 (:file "kernel-tables" :depends-on ("kernel"))
                 (:file "kernel-cpu" :depends-on ("kernel-tables"))
                 (:file "kernel-smp" :depends-on ("kernel-cpu"))
                 (:file "kernel-interrupts" :depends-on ("kernel-smp"))
                 (:file "kernel-exports" :depends-on ("kernel-interrupts"))
                 (:file "kernel-image" :depends-on ("kernel-exports"))
                 (:file "kernel-boot" :depends-on ("kernel-image"))
                 (:file "kernel-collector" :depends-on ("kernel-image"))
                 (:file "kernel-allocation" :depends-on ("kernel-image"))
                 (:file "kernel-program" :depends-on ("kernel-boot" "kernel-collector" "kernel-allocation"))
                 (:file "direct-loader" :depends-on ("kernel-program"))))))
