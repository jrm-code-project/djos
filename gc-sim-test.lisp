;;; -*- mode: lisp; -*-

(defpackage "DJOS-GC-SIM-TEST"
  (:use "COMMON-LISP" "FIVEAM" "DJOS-GC-SIM" "DJOS-CONSTANTS")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-GC-SIM-TEST")

(def-suite gc-sim :description "Copying collector simulation (STRATEGY.md M4 step 1)")
(in-suite gc-sim)

(defun fixnum-of (n)
  "The descriptor of the fixnum N."
  (* 2 n))

(defun build-list (heap numbers)
  "The descriptor of a new list of the integers NUMBERS in HEAP."
  (let ((list +nil-descriptor+))
    (dolist (n (reverse numbers) list)
      (setf list (sim-allocate-cons heap (fixnum-of n) list)))))

(defun read-list (heap descriptor)
  "The integers in the simulated list DESCRIPTOR of HEAP."
  (let next ((numbers '()) (descriptor descriptor))
    (if (= descriptor +nil-descriptor+)
        (nreverse numbers)
        (next (cons (/ (sim-car heap descriptor) 2) numbers) (sim-cdr heap descriptor)))))

(test list-survives-and-moves
  (let ((heap (make-sim-heap)))
    (sim-set-root heap 0 (build-list heap '(1 2 3 4 5)))
    (let ((before (sim-root heap 0)))
      (is (= 80 (sim-collect heap)))
      (is (/= before (sim-root heap 0)))
      (is (equal '(1 2 3 4 5) (read-list heap (sim-root heap 0))))
      (is (sim-verify heap)))))

(test garbage-is-reclaimed
  (let ((heap (make-sim-heap)))
    (build-list heap (let ((numbers '())) (dotimes (i 100 (nreverse numbers)) (push i numbers))))
    (sim-set-root heap 1 (build-list heap '(7 8)))
    (is (= 1632 (sim-used-bytes heap)))
    (is (= 32 (sim-collect heap)))
    (is (= 32 (sim-used-bytes heap)))
    (is (equal '(7 8) (read-list heap (sim-root heap 1))))))

(test sharing-and-cycles-preserved
  (let* ((heap (make-sim-heap))
         (shared (build-list heap '(9)))
         (a (sim-allocate-cons heap shared shared))
         (cycle (sim-allocate-cons heap (fixnum-of 1) +nil-descriptor+)))
    (sim-rplacd heap cycle cycle)
    (sim-set-root heap 0 a)
    (sim-set-root heap 1 cycle)
    (is (= 48 (sim-collect heap)))
    (let ((a (sim-root heap 0)) (cycle (sim-root heap 1)))
      (is (= (sim-car heap a) (sim-cdr heap a)))
      (is (= cycle (sim-cdr heap cycle)))
      (is (= (fixnum-of 9) (sim-car heap (sim-car heap a)))))
    (is (sim-verify heap))))

(test immediates-are-not-moved
  (let ((heap (make-sim-heap)))
    (sim-set-root heap 0 (sim-allocate-cons heap +t-descriptor+ +nil-descriptor+))
    (sim-collect heap)
    (is (= +t-descriptor+ (sim-car heap (sim-root heap 0))))
    (is (= +nil-descriptor+ (sim-cdr heap (sim-root heap 0))))))

(test out-of-memory-then-collect
  (let ((heap (make-sim-heap :semispace-bytes 256)))
    (sim-set-root heap 0 (build-list heap '(1 2)))
    (signals sim-out-of-memory (do () (nil) (sim-allocate-cons heap 0 +nil-descriptor+)))
    (sim-collect heap)
    (is (= 32 (sim-used-bytes heap)))
    (finishes (build-list heap '(1 2 3)))))

;;; Random mutator against a host-side model: each root holds a list of numbers that is
;;; extended, truncated and re-shared at random, with a collection whenever allocation fails.
(test stress-against-model
  (let* ((state (sb-ext:seed-random-state 42))
         (heap (make-sim-heap :semispace-bytes 2048 :root-count 4))
         (model (make-array 4 :initial-element nil)))
    (dotimes (step 4000)
      (let ((root (random 4 state)))
        (flet ((attempt (thunk)
                 (handler-case (funcall thunk)
                   (sim-out-of-memory ()
                     (sim-collect heap)
                     (sim-verify heap)
                     (funcall thunk)))))
          (case (random 3 state)
            (0 (let ((n (random 1000 state)))
                 (attempt (lambda ()
                            (sim-set-root heap root
                                          (sim-allocate-cons heap (fixnum-of n)
                                                             (sim-root heap root)))))
                 (push n (aref model root))))
            (1 (when (aref model root)
                 (sim-set-root heap root (sim-cdr heap (sim-root heap root)))
                 (pop (aref model root))))
            (2 (let ((from (random 4 state)))
                 (setf (aref model root) (aref model from))
                 (sim-set-root heap root (sim-root heap from))))))))
    (is (< 0 (sim-collection-count heap)))
    (dotimes (i 4)
      (is (equal (aref model i) (read-list heap (sim-root heap i)))))
    (sim-collect heap)
    (is (sim-verify heap))
    (dotimes (i 4)
      (is (equal (aref model i) (read-list heap (sim-root heap i)))))))
