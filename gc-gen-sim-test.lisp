;;; -*- mode: lisp; -*-

(defpackage "DJOS-GC-GEN-SIM-TEST"
  (:use "COMMON-LISP" "FIVEAM" "DJOS-GC-GEN-SIM" "DJOS-CONSTANTS")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-GC-GEN-SIM-TEST")

(def-suite gc-gen-sim :description "Generational collector simulation (STRATEGY.md M4 steps 2-3)")
(in-suite gc-gen-sim)

(defun fixnum-of (n)
  "The descriptor of the fixnum N."
  (* 2 n))

(defun read-list (heap descriptor)
  "The integers in the simulated list DESCRIPTOR of HEAP."
  (let next ((numbers '()) (descriptor descriptor))
    (if (= descriptor +nil-descriptor+)
        (nreverse numbers)
        (next (cons (/ (gen-car heap descriptor) 2) numbers) (gen-cdr heap descriptor)))))

(defun push-number! (heap root n)
  "Push the fixnum N onto the list in HEAP's root number ROOT, collecting when there is no room."
  (gen-with-gc! heap
                (lambda ()
                  (gen-set-root! heap root
                                 (gen-allocate-cons! heap (fixnum-of n) (gen-root heap root))))))

(defun make-vector-root! (heap root n)
  "Put a new vector of N elements, all NIL, in HEAP's root number ROOT."
  (gen-with-gc! heap (lambda () (gen-set-root! heap root (gen-allocate-vector! heap n))))
  (dotimes (i n) (gen-svset! heap (gen-root heap root) i +nil-descriptor+)))

(defun read-string (heap descriptor)
  "The simulated string DESCRIPTOR of HEAP as a Lisp string."
  (let ((string (make-string (gen-string-length heap descriptor))))
    (dotimes (i (length string) string)
      (setf (char string i) (code-char (gen-schar heap descriptor i))))))

(test promotion-through-the-generations
  (let ((heap (make-gen-heap)))
    (dolist (n '(3 2 1)) (push-number! heap 0 n))
    (is (= 0 (gen-generation-of heap (gen-root heap 0))))
    (dotimes (g 4)
      (gen-collect! heap g)
      (is (= (min 3 (1+ g)) (gen-generation-of heap (gen-root heap 0))))
      (is (equal '(1 2 3) (read-list heap (gen-root heap 0))))
      (is (zerop (gen-verify heap))))
    (is (= 48 (gen-generation-bytes heap 3)))
    (is (zerop (gen-generation-bytes heap 0)))))

(test old-to-young-pointer-needs-the-barrier
  (let ((heap (make-gen-heap)))
    (push-number! heap 0 1)
    (gen-collect! heap)
    (let ((young (gen-allocate-cons! heap (fixnum-of 99) +nil-descriptor+)))
      (gen-rplacd! heap (gen-root heap 0) young)
      (is (= 1 (gen-dirty-card-count heap)))
      (is (zerop (gen-verify heap)))
      (gen-collect! heap)
      (is (equal '(1 99) (read-list heap (gen-root heap 0))))
      (is (zerop (gen-verify heap)))
      (is (zerop (gen-dirty-card-count heap))))))

(test missing-barrier-is-detected
  (let ((heap (make-gen-heap)))
    (push-number! heap 0 1)
    (gen-collect! heap)
    (gen-raw-rplaca! heap (gen-root heap 0)
                     (gen-allocate-cons! heap (fixnum-of 5) +nil-descriptor+))
    (is (< 0 (gen-verify heap)))))

(test vectors-and-strings-survive
  (let ((heap (make-gen-heap)))
    (make-vector-root! heap 0 5)
    (gen-with-gc! heap (lambda () (gen-set-root! heap 1 (gen-allocate-string! heap 20))))
    (dotimes (i 20) (gen-string-set! heap (gen-root heap 1) i (+ 65 i)))
    (dotimes (i 5)
      (gen-svset! heap (gen-root heap 0) i (fixnum-of (* i i))))
    (dotimes (g 4) (gen-collect! heap g))
    (is (= 3 (gen-generation-of heap (gen-root heap 0))))
    (is (equal '(0 1 4 9 16)
               (mapcar (lambda (i) (/ (gen-svref heap (gen-root heap 0) i) 2)) '(0 1 2 3 4))))
    (is (string= "ABCDEFGHIJKLMNOPQRST" (read-string heap (gen-root heap 1))))
    (is (zerop (gen-verify heap)))))

(test old-vector-to-young-via-svset
  (let ((heap (make-gen-heap)))
    (make-vector-root! heap 0 100)           ; spans several cards
    (gen-collect! heap 1)
    (is (= 2 (gen-generation-of heap (gen-root heap 0))))
    (push-number! heap 1 77)
    (gen-svset! heap (gen-root heap 0) 90 (gen-root heap 1))
    (gen-set-root! heap 1 +nil-descriptor+)
    (gen-collect! heap)
    (is (= 1 (gen-generation-of heap (gen-svref heap (gen-root heap 0) 90))))
    (is (equal '(77) (read-list heap (gen-svref heap (gen-root heap 0) 90))))
    (is (zerop (gen-verify heap)))
    (gen-collect! heap 1)
    (is (= 2 (gen-generation-of heap (gen-svref heap (gen-root heap 0) 90))))
    (is (zerop (gen-verify heap)))))

(test large-vectors-go-to-generation-3
  (let ((heap (make-gen-heap)))
    (make-vector-root! heap 0 600)           ; 4816 bytes > half the nursery
    (is (= 3 (gen-generation-of heap (gen-root heap 0))))
    (push-number! heap 1 5)
    (gen-svset! heap (gen-root heap 0) 599 (gen-root heap 1))
    (gen-collect! heap)
    (is (equal '(5) (read-list heap (gen-svref heap (gen-root heap 0) 599))))
    (is (zerop (gen-verify heap)))))

(test major-collection-swaps-the-spare
  (let ((heap (make-gen-heap)))
    (make-vector-root! heap 0 600)
    (let ((before (gen-root heap 0)))
      (gen-collect! heap 3)
      (is (/= before (gen-root heap 0)))
      (is (= 3 (gen-generation-of heap (gen-root heap 0))))
      (is (= 1 (gen-generation-count heap 3)))
      (is (zerop (gen-verify heap))))
    (gen-set-root! heap 0 +nil-descriptor+)
    (gen-collect! heap 3)
    (is (zerop (gen-generation-bytes heap 3)))))

(test full-cascade-fits
  "D169: with both aging generations exactly at their triggers and a full nursery, all of it live,
the cascade's copies fit (COLLECT-GENERATION! asserts it)."
  (let ((heap (make-gen-heap :unit 4096)))
    (flet ((fill-root! (root count)
             (dotimes (i count) (push-number! heap root i))))
      (fill-root! 0 64)                      ; U/4 in generation 2
      (gen-collect! heap 1)
      (fill-root! 1 64)                      ; U/4 in generation 1
      (gen-collect! heap)
      (is (equal '(0 1024 1024 0) (mapcar (lambda (g) (gen-generation-bytes heap g)) '(0 1 2 3))))
      (fill-root! 2 256)                     ; the nursery's whole cons half
      (is (= 4096 (gen-generation-bytes heap 0)))
      (gen-collect! heap)
      (is (= 6144 (gen-generation-bytes heap 3)))
      (is (zerop (gen-verify heap)))
      (is (equal '(64 64 256)
                 (mapcar (lambda (root) (length (read-list heap (gen-root heap root)))) '(0 1 2)))))))

(test out-of-memory
  (let ((heap (make-gen-heap)))
    (signals gen-out-of-memory
      (dotimes (i 100) (make-vector-root! heap (mod i 8) 600)))))

;;; Random mutator over host mirrors of lists of numbers, a vector of lists and strings.
(test stress-against-model
  (let* ((state (sb-ext:seed-random-state 7))
         (heap (make-gen-heap :root-count 6))
         (model (make-array 4 :initial-element nil))
         (slots (make-array 8 :initial-element nil))
         (string-model ""))
    (make-vector-root! heap 4 8)
    (flet ((check ()
             (dotimes (i 4)
               (is (equal (aref model i) (read-list heap (gen-root heap i)))))
             (dotimes (i 8)
               (is (equal (aref slots i) (read-list heap (gen-svref heap (gen-root heap 4) i)))))
             (is (string= string-model (if (= (gen-root heap 5) +nil-descriptor+)
                                           ""
                                           (read-string heap (gen-root heap 5)))))))
      (dotimes (step 30000)
        (let ((root (random 4 state)))
          (ecase (random 12 state)
            ((0 1) (let ((n (random 1000 state)))
                     (push-number! heap root n)
                     (push n (aref model root))))
            ((2 3 4) (when (aref model root)
                       (gen-set-root! heap root (gen-cdr heap (gen-root heap root)))
                       (pop (aref model root))))
            (5 (let ((from (random 4 state)))
                 (setf (aref model root) (aref model from))
                 (gen-set-root! heap root (gen-root heap from))))
            ((6 7) (let ((length (length (aref model root))))
                     (when (plusp length)
                       (let* ((k (random length state))
                              (n (random 1000 state))
                              (cell (gen-root heap root)))
                         (dotimes (i k) (setf cell (gen-cdr heap cell)))
                         (gen-rplaca! heap cell (fixnum-of n))
                         (setf (car (nthcdr k (aref model root))) n)))))
            (8 (let ((slot (random 8 state)))
                 (gen-svset! heap (gen-root heap 4) slot (gen-root heap root))
                 (setf (aref slots slot) (aref model root))))
            (9 (let ((slot (random 8 state)))
                 (gen-set-root! heap root (gen-svref heap (gen-root heap 4) slot))
                 (setf (aref model root) (aref slots slot))))
            (10 (let ((n (random 40 state)))
                  (gen-with-gc! heap (lambda () (gen-set-root! heap 5 (gen-allocate-string! heap n))))
                  (setf string-model (make-string n))
                  (dotimes (i n)
                    (let ((code (+ 32 (random 90 state))))
                      (gen-string-set! heap (gen-root heap 5) i code)
                      (setf (char string-model i) (code-char code))))))
            (11 (when (zerop (random 100 state))
                  (gen-collect! heap (random 4 state))))))
        (when (zerop (mod step 250))
          (is (zerop (gen-verify heap)))))
      (dotimes (g 4) (is (< 0 (gen-generation-count heap g))))
      (is (< (* 4 (gen-generation-count heap 3)) (gen-generation-count heap 0)))
      (check)
      (gen-collect! heap 3)
      (is (zerop (gen-verify heap)))
      (check))))
