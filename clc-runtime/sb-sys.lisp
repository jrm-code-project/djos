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

;;; Sums over the single floats in octet vectors, four at a time (D231): SB-SIMD's place for a program that scans many.

(defconstant +float-section+ 4096 "The most floats summed in one pseudo-atomic section, about a microsecond.")

(defmacro define-float-sum (name documentation packed-term scalar-term)
  "Define NAME to sum a term over COUNT pairs of little-endian single floats in two octet vectors.
PACKED-TERM (four floats) and SCALAR-TERM (one) are instructions that leave the term of XMM0 and XMM1 in XMM0."
  (flet ((add-term (offset accumulator)
           `((movups :xmm0 (@ (+ :rsi :rax ,offset))) (movups :xmm1 (@ (+ :rdi :rax ,offset)))
             ,@packed-term (addps ,accumulator :xmm0))))
    `(defun ,name (left left-start right right-start count)
       ,documentation
       (check-type count (integer 0))
       (unless (and (<= 0 left-start (+ left-start (* 4 count)) (length left))
                    (<= 0 right-start (+ right-start (* 4 count)) (length right)))
         (error "~D floats from bytes ~D and ~D are outside vectors of ~D and ~D bytes"
                count left-start right-start (length left) (length right)))
       (let ((left (vector-sap left)) (right (vector-sap right)))
         (let next ((done 0) (sum 0d0))
           (if (= done count)
               sum
               (let ((n (min +float-section+ (- count done))))
                 (next (+ done n)
                       (+ sum
                          (%make-single
                           (%lap ((:rsi left) (:rdi right) (:rax (+ left-start (* 4 done)) :raw)
                                  (:rdx (+ right-start (* 4 done)) :raw) (:rcx n :raw))
                               (:rax :raw)
                             (lea :rsi (@ (+ :rsi :rax #.(- 16 djos-constants:+other-lowtag+))))
                             (lea :rdi (@ (+ :rdi :rdx #.(- 16 djos-constants:+other-lowtag+))))
                             (xor :eax :eax)
                             (xorps :xmm2 :xmm2) (xorps :xmm3 :xmm3) (xorps :xmm4 :xmm4) (xorps :xmm5 :xmm5)
                             (:label :sixteen)
                             (cmp :rcx 16) (jb :rest)
                             ,@(add-term 0 :xmm2) ,@(add-term 16 :xmm3) ,@(add-term 32 :xmm4) ,@(add-term 48 :xmm5)
                             (add :rax 64) (sub :rcx 16) (jmp :sixteen)
                             (:label :rest)
                             (test :rcx :rcx) (je :total)
                             (movss :xmm0 (@ (+ :rsi :rax))) (movss :xmm1 (@ (+ :rdi :rax)))
                             ,@scalar-term (addss :xmm2 :xmm0)
                             (add :rax 4) (sub :rcx 1) (jmp :rest)
                             (:label :total)
                             (addps :xmm2 :xmm3) (addps :xmm4 :xmm5) (addps :xmm2 :xmm4)
                             (movaps :xmm0 :xmm2) (shufps :xmm0 :xmm2 #x4E) (addps :xmm2 :xmm0)
                             (movaps :xmm0 :xmm2) (shufps :xmm0 :xmm2 #xB1) (addps :xmm2 :xmm0)
                             (movd :eax :xmm2))))))))))))

(define-float-sum float-octets-dot-product
  "The dot product, a double, of the COUNT single floats at byte LEFT-START of LEFT and at RIGHT-START of RIGHT."
  ((mulps :xmm0 :xmm1)) ((mulss :xmm0 :xmm1)))

(define-float-sum float-octets-squared-distance
  "The squared Euclidean distance, a double, between the COUNT single floats at byte LEFT-START of LEFT
and those at RIGHT-START of RIGHT."
  ((subps :xmm0 :xmm1) (mulps :xmm0 :xmm0)) ((subss :xmm0 :xmm1) (mulss :xmm0 :xmm0)))

(let ((package (or (find-package "SB-SYS") (make-package "SB-SYS" :use nil)))
      (symbols '(with-pinned-objects vector-sap sap-ref-single without-interrupts)))
  (import symbols package)
  (export symbols package))
