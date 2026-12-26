;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "djos-clc"
  :description "CLC, the DJOS Common Lisp compiler (COMPILER.md, DECISIONS.md D38)"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-constants" "djos-let" "lap")
  :components
  ((:module "clc"
    :components ((:file "clc")
                 (:file "clc-ir" :depends-on ("clc"))
                 (:file "clc-convert" :depends-on ("clc-ir"))
                 (:file "clc-analyze" :depends-on ("clc-ir"))
                 (:file "clc-optimize" :depends-on ("clc-analyze"))
                 (:file "clc-lift" :depends-on ("clc-optimize"))
                 (:file "clc-types" :depends-on ("clc-lift"))
                 (:file "clc-codegen" :depends-on ("clc-convert" "clc-types"))
                 (:file "clc-codegen-nodes" :depends-on ("clc-codegen"))
                 (:file "clc-prims" :depends-on ("clc-codegen-nodes"))
                 (:file "clc-floats" :depends-on ("clc-prims"))
                 (:file "clc-prims-data" :depends-on ("clc-floats"))
                 (:file "clc-prims-system" :depends-on ("clc-prims-data"))
                 (:file "clc-asm" :depends-on ("clc"))
                 (:file "clc-unit" :depends-on ("clc-lift" "clc-prims-system" "clc-asm"))
                 (:file "clc-build" :depends-on ("clc-unit"))))))

(defsystem "djos-clc/test"
  :description "CLC tests: host-side, and on the target in QEMU against the host's results"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-clc" "djos-kernel" "djos-disk" "fiveam")
  :components
  ((:module "clc-runtime" :components ((:file "sha256")))
   (:module "clc" :depends-on ("clc-runtime")
    :components ((:file "clc-test")
                 (:file "thread-tests" :depends-on ("clc-test"))
                 (:file "clc-stress" :depends-on ("clc-test"))
                 (:file "clc-selfhost" :depends-on ("clc-test"))
                 (:file "clc-genesis" :depends-on ("clc-selfhost"))
                 (:file "clc-quicklisp" :depends-on ("clc-selfhost" "clc-lfs"))
                 (:file "clc-lfs" :depends-on ("clc-genesis"))
                 (:file "clc-ntfs" :depends-on ("clc-lfs"))
                 (:file "clc-security" :depends-on ("clc-lfs"))
                 (:file "clc-keyboard" :depends-on ("clc-lfs"))
                 (:file "clc-graphics" :depends-on ("clc-genesis"))
                 (:file "clc-pe" :depends-on ("clc-lfs"))
                 (:file "clc-programs" :depends-on ("clc-lfs" "clc-pe"))
                 (:file "clc-programs-linux" :depends-on ("clc-programs"))
                 (:file "clc-programs-hyperv" :depends-on ("clc-programs-linux"))
                 (:file "clc-programs-nt" :depends-on ("clc-programs-hyperv"))
                 (:file "clc-programs-nt-edu" :depends-on ("clc-programs-nt"))
                 (:file "clc-programs-win32" :depends-on ("clc-programs-nt-edu"))
                 (:file "clc-smoke" :depends-on ("clc-programs-win32"))
                 (:file "clc-tls" :depends-on ("clc-security" "clc-programs-win32"))))))
