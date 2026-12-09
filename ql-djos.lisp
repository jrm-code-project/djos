;;; -*- mode: lisp; -*-
;;; Quicklisp on DJOS (DECISIONS.md D44): DJOS as one of the client's implementations.
;;;
;;; Quicklisp knows its implementations by feature (its impl.lisp, DEFINE-IMPLEMENTATION-PACKAGE);
;;; for one it does not know, *IMPLEMENTATION* stays NIL and OPEN-CONNECTION says "not supported".
;;; This file is loaded on the target after the client's network.lisp: it makes DJOS an
;;; implementation and gives it a network connection, the runtime's binary TCP stream (net.lisp),
;;; for which the default READ-OCTETS, WRITE-OCTETS and CLOSE-CONNECTION (READ-SEQUENCE,
;;; WRITE-SEQUENCE plus FINISH-OUTPUT, CLOSE) are right.  QL-SETUP is ql-djos-setup.lisp's.

(in-package "QL-IMPL")

(defclass djos (lisp) ())

(setf *implementation* (make-instance 'djos))

(in-package "QL-NETWORK")

(defimplementation (open-connection :for ql-impl::djos) (host port)
  (djos-system::open-tcp-stream host port))
