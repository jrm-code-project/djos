;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "djos-gc-sim"
  :description "Host-side simulation of the DJOS copying collector (M4 step 1)"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-constants" "djos-let")
  :components ((:module "gc-sim"
                :components ((:file "gc-sim")
                             (:file "gc-gen-sim")))))

(defsystem "djos-gc-sim/test"
  :description "Tests for the collector simulation"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-gc-sim" "fiveam")
  :components ((:module "gc-sim"
                :components ((:file "gc-sim-test")
                             (:file "gc-gen-sim-test")))))

