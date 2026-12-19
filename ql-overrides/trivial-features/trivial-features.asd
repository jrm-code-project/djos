;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

;;;; DJOS override of trivial-features: *FEATURES* on DJOS already carries :x86-64, :64-bit and
;;;; :little-endian (reader.lisp), so the system has nothing to add.  The dist's .asd signals an
;;;; error on any implementation it does not know.

(defsystem trivial-features
  :description "Ensures consistent *FEATURES* across multiple CLs (DJOS: nothing to add)."
  :licence "MIT"
  :components ())
