;;; -*- mode: lisp; -*-

(defpackage "DJOS-COMPILER-TEST"
  (:use "COMMON-LISP" "FIVEAM" "DJOS-COMPILER")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-COMPILER-TEST")

(def-suite compiler :description "M1 cross-compiler slice")
(in-suite compiler)

(defun code-of (form)
  (let ((image (lap::assemble-sections (compile-defun-to-lap form))))
    (lap::section-image-bytes (first (lap::object-image-sections image)))))

(defun u32 (bytes offset)
  (let ((value 0))
    (dotimes (i 4 value)
      (incf value (ash (aref bytes (+ offset i)) (* 8 i))))))

;;; Expected bytes come from the Intel SDM.
(test add-one
  (let ((code (code-of '(defun f (x) (+ x 1)))))
    ;; mov rax,rdx; add rax,2; jo rel32 (relocated); mov rdx,rax; ret
    (is (equalp #(#x48 #x89 #xD0 #x48 #x83 #xC0 #x02 #x0F #x80) (subseq code 0 9)))
    (is (equalp #(#x48 #x89 #xC2 #xC3) (subseq code 13)))))

(test nested-and-arguments
  (let ((code (code-of '(defun g (a b) (- a (+ b 3))))))
    (is (< 0 (length code)))
    (is (= #xC3 (aref code (1- (length code))))))
  (signals error (compile-defun-to-lap '(defun h (x) (floor x 2 3 4 5 6 7))))
  (signals error (compile-defun-to-lap '(defun h (x) y))))

(test object-roundtrip
  (let ((path (merge-pathnames "djos-f.obj" (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (compile-defun-to-object '(defun f (x) (+ x 1)) path)
           (with-open-file (s path :element-type '(unsigned-byte 8))
             (let ((bytes (make-array (file-length s) :element-type '(unsigned-byte 8))))
               (read-sequence bytes s)
               (is (= #x8664 (logior (aref bytes 0) (ash (aref bytes 1) 8))))
               (is (= 1 (aref bytes 2)))
               ;; F (global function) and the undefined GENERIC-ARITH-TRAP
               (is (= 2 (u32 bytes 12))))))
      (ignore-errors (delete-file path)))))

(test conditionals
  (is (< 0 (length (code-of '(defun m (a b) (if (<= a b) (if (= a 0) 1 2) (+ a b)))))))
  (signals error (compile-defun-to-lap '(defun m (a) (if b 1 2)))))

(test let-frame
  (let ((code (code-of '(defun l (a) (let ((x a)) (+ x 1))))))
    (is (= #x55 (aref code 0)))
    (is (= #xC3 (aref code (1- (length code)))))))

(test calls
  (let ((code (code-of '((defun f (x) (g x 1)) (defun g (a b) (+ a b))))))
    (is (< 0 (length code))))
  (is (< 0 (length (code-of '(defun f (x) (g x))))))      ; unknown name: a late-bound fdefn call
  (signals error (compile-defun-to-lap '((defun f (x) (g x)) (defun g (a b) (+ a b))))))

(test mutation-has-card-mark
  (let ((code (code-of '(defun m (a b) (rplaca a b)))))
    ;; shr rax,9 followed by mov byte [r12+rax],0
    (is (search #(#x48 #xC1 #xE8 #x09 #x41 #xC6 #x04 #x04 #x00) code))))
