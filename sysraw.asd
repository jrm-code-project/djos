;;; -*- mode: lisp; -*-

(defsystem "sysraw"
  :description "Machine-code templates for the SYS-RAW intrinsics"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("lap")
  :components ((:file "sysraw")))

(defsystem "sysraw/test"
  :description "Golden-bytes tests for the SYS-RAW intrinsics"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("sysraw" "fiveam")
  :components ((:file "sysraw-test")))
