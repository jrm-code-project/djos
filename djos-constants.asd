;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "djos-constants"
  :description "ABI constants shared by the compiler, runtime core and tests"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-let")
  :components ((:file "constants")))

(defsystem "djos-constants/test"
  :description "Tests for the ABI constants"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-constants" "djos-let" "fiveam")
  :components ((:file "constants-test"))
  :perform (test-op (o c) (symbol-call :fiveam :run! (find-symbol "CONSTANTS" "djos-constants/test"))))
