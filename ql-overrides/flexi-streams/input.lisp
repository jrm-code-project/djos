;;; -*- mode: lisp; -*-
(defpackage "FLEXI-STREAMS"
  (:nicknames "FLEX")
  (:use "COMMON-LISP")
  (:export "MAKE-IN-MEMORY-INPUT-STREAM"))
(in-package "FLEXI-STREAMS")

(defun make-in-memory-input-stream (octets &key (start 0) (end (length octets)))
  "Read the octets from START through END (exclusive) without copying the vector."
  (check-type octets vector)
  (unless (<= 0 start end (length octets))
    (error "Invalid octet range ~D to ~D" start end))
  (let ((stream (djos-system::make-callback-stream)))
    (setf (djos-system::stream/etype stream) '(unsigned-byte 8)
          (djos-system::stream/listen-fn stream) (lambda () (< start end))
          (djos-system::stream/in stream)
          (lambda () (when (< start end) (prog1 (aref octets start) (incf start)))))
    stream))
