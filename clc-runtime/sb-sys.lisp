;;; -*- mode: lisp; -*-
;;; SB-SYS: the names of SBCL's that programs use to read floats in octet vectors (D230).

(in-package "DJOS-SYSTEM")

;;; A SAP is the vector's own octets, not an address: the collector does not pin objects, and keeps a reference right when
;;; it moves them.  Every access is checked.

(defmacro with-pinned-objects (objects &body body)
  "Evaluate OBJECTS, then BODY; nothing needs pinning, as a SAP is not an address."
  `(progn ,@objects ,@body))

(defun vector-sap (vector)
  "The octets of VECTOR, an array of (UNSIGNED-BYTE 8) that is not displaced, as what SAP-REF-SINGLE takes."
  (cond ((octets? vector) vector)
        ((%octet-data vector))
        (t (error 'type-error :datum vector :expected-type '(simple-array (unsigned-byte 8) (*))))))

(declaim (inline sap-ref-single))
(defun sap-ref-single (sap offset)
  "The little-endian single float at byte OFFSET of SAP."
  (%make-single (logior (%octet-ref sap offset)
                        (ash (%octet-ref sap (+ offset 1)) 8)
                        (ash (%octet-ref sap (+ offset 2)) 16)
                        (ash (%octet-ref sap (+ offset 3)) 24))))

(defun (setf sap-ref-single) (value sap offset)
  "Store the single float VALUE little-endian at byte OFFSET of SAP."
  (check-type value single-float)
  (let ((bits (%single-bits value)))
    (dotimes (i 4 value)
      (%octet-set sap (+ offset i) (ldb (byte 8 (* 8 i)) bits)))))

(let ((package (or (find-package "SB-SYS") (make-package "SB-SYS" :use nil)))
      (symbols '(with-pinned-objects vector-sap sap-ref-single without-interrupts)))
  (import symbols package)
  (export symbols package))
