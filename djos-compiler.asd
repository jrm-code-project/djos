;;; -*- mode: lisp; -*-

(defsystem "djos-compiler"
  :description "DJOS cross-compiler (M1 slice)"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("lap" "sysraw" "djos-constants" "djos-let")
  :components ((:file "compiler")
               (:file "packages" :depends-on ("compiler"))))

(defsystem "djos-compiler/test"
  :description "Tests for the DJOS cross-compiler"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-compiler" "fiveam")
  :components ((:file "compiler-test")))
