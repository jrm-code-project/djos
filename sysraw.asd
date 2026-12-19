;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "sysraw"
  :description "Machine-code templates for the SYS-RAW intrinsics"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("lap" "djos-let" "djos-constants")
  :components ((:file "sysraw")))

(defsystem "sysraw/test"
  :description "Golden-bytes tests for the SYS-RAW intrinsics"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("sysraw" "djos-let" "fiveam")
  :components ((:file "sysraw-test")))
