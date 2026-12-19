;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "cl+ssl"
  :description "DJOS OpenSSL 3 client streams for Dexador."
  :components ((:file "client")))
