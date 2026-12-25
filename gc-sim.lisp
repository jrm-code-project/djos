;;; -*- mode: lisp; -*-

;;; M4 step 1 (STRATEGY.md): a host-side simulation of the stop-the-world copying collector of
;;; GC.md 6 for a single generation and cons cells, working on a byte vector with the real
;;; descriptor encodings (OBJECT-LAYOUT.md 2, 5) and forwarding representation (GC.md 6.6).
;;; The two semispaces live back to back at ARENA_BASE.  Objects outside the arena (NIL, T,
;;; fixnums) are never moved.  The target implementation mirrors these routines.

(defpackage "DJOS-GC-SIM"
  (:use "COMMON-LISP" "DJOS-CONSTANTS")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "MAKE-SIM-HEAP" "SIM-ALLOCATE-CONS" "SIM-CAR" "SIM-CDR" "SIM-RPLACA" "SIM-RPLACD"
           "SIM-COLLECT" "SIM-VERIFY" "SIM-USED-BYTES" "SIM-ROOT" "SIM-SET-ROOT"
           "SIM-OUT-OF-MEMORY" "SIM-COLLECTION-COUNT"))

(in-package "DJOS-GC-SIM")

(define-condition sim-out-of-memory (error) ()
  (:documentation "Signaled when a collection leaves no room for a cons."))

(defstruct (sim-heap (:conc-name sim-heap/) (:predicate sim-heap?) (:constructor %make-sim-heap))
  "A simulated heap of two semispaces in MEMORY; conses are allocated at FREE in the one at FROM-BASE."
  (memory nil :read-only t)
  (semispace-bytes 0 :read-only t)
  (roots nil :read-only t)
  (from-base 0)
  (free 0)
  (collection-count 0))

(defun make-sim-heap (&key (semispace-bytes 4096) (root-count 8))
  "An empty heap of two semispaces of SEMISPACE-BYTES each, with ROOT-COUNT roots holding NIL."
  (let ((heap (%make-sim-heap
               :memory (make-array (* 2 semispace-bytes) :element-type '(unsigned-byte 8))
               :semispace-bytes semispace-bytes
               :roots (make-array root-count :initial-element +nil-descriptor+))))
    (setf (sim-heap/from-base heap) +arena-base+
          (sim-heap/free heap) +arena-base+)
    heap))

(defun sim-collection-count (heap)
  "How many collections HEAP has had."
  (sim-heap/collection-count heap))

(defun sim-root (heap index)
  "The descriptor in HEAP's root number INDEX."
  (aref (sim-heap/roots heap) index))

(defun sim-set-root (heap index descriptor)
  "Put DESCRIPTOR in HEAP's root number INDEX."
  (setf (aref (sim-heap/roots heap) index) descriptor))

(defun word (heap address)
  "The 64-bit word at ADDRESS of HEAP."
  (let ((offset (- address +arena-base+))
        (memory (sim-heap/memory heap)))
    (let ((sum 0))
      (dotimes (i 8 sum) (incf sum (ash (aref memory (+ offset i)) (* 8 i)))))))

(defun set-word! (heap address value)
  "Store the 64-bit word VALUE at ADDRESS of HEAP."
  (let ((offset (- address +arena-base+))
        (memory (sim-heap/memory heap)))
    (dotimes (i 8)
      (setf (aref memory (+ offset i)) (ldb (byte 8 (* 8 i)) value)))))

(defun in-arena? (heap address)
  "Whether ADDRESS lies in one of HEAP's semispaces."
  (<= +arena-base+ address (+ +arena-base+ (* 2 (sim-heap/semispace-bytes heap)) -1)))

(defun cons-descriptor? (heap descriptor)
  "Whether DESCRIPTOR points to a cons in HEAP."
  (and (= (logand descriptor +lowtag-mask+) +list-lowtag+)
       (in-arena? heap descriptor)))

(defun car-address (descriptor)
  "The address of the car of the cons DESCRIPTOR."
  (- descriptor +list-lowtag+))

(defun cdr-address (descriptor)
  "The address of the cdr of the cons DESCRIPTOR."
  (+ 8 (- descriptor +list-lowtag+)))

(defun sim-car (heap descriptor)
  "The car of the cons DESCRIPTOR in HEAP."
  (word heap (car-address descriptor)))

(defun sim-cdr (heap descriptor)
  "The cdr of the cons DESCRIPTOR in HEAP."
  (word heap (cdr-address descriptor)))

(defun from-limit (heap)
  "The end of the semispace HEAP allocates in."
  (+ (sim-heap/from-base heap) (sim-heap/semispace-bytes heap)))

(defun to-base (heap)
  "The start of the semispace HEAP does not allocate in."
  (if (= (sim-heap/from-base heap) +arena-base+)
      (+ +arena-base+ (sim-heap/semispace-bytes heap))
      +arena-base+))

(defun sim-used-bytes (heap)
  "The bytes of conses allocated in HEAP since the last collection or kept by it."
  (- (sim-heap/free heap) (sim-heap/from-base heap)))

(defun sim-allocate-cons (heap car cdr)
  "Bump-allocate a cons; signals SIM-OUT-OF-MEMORY when the semispace is full (the caller
decides when to collect, as the target's allocation trap would)."
  (let ((address (sim-heap/free heap)))
    (when (> (+ address 16) (from-limit heap))
      (error 'sim-out-of-memory))
    (setf (sim-heap/free heap) (+ address 16))
    (set-word! heap address car)
    (set-word! heap (+ address 8) cdr)
    (+ address +list-lowtag+)))

;;; The mutator-visible stores of the simulator keep no card table: with a single generation
;;; the barrier has nothing to record (GC.md 4, M4 step 2 adds it).
(defun sim-rplaca (heap descriptor value)
  "Replace the car of the cons DESCRIPTOR in HEAP by VALUE."
  (set-word! heap (car-address descriptor) value))

(defun sim-rplacd (heap descriptor value)
  "Replace the cdr of the cons DESCRIPTOR in HEAP by VALUE."
  (set-word! heap (cdr-address descriptor) value))

(defun forwarded? (heap descriptor)
  "Whether the cons DESCRIPTOR in HEAP has been moved: its car is a forwarding marker."
  (= (word heap (car-address descriptor)) (widetag :forwarding-marker)))

(defun evacuate (heap descriptor to-free)
  "GC.md 6.5.  Returns the new descriptor and the new to-space free pointer."
  (cond ((not (cons-descriptor? heap descriptor)) (values descriptor to-free))
        ((forwarded? heap descriptor)
         (values (word heap (cdr-address descriptor)) to-free))
        (t
         (let ((new to-free)
               (old (car-address descriptor)))
           (set-word! heap new (word heap old))
           (set-word! heap (+ new 8) (word heap (+ old 8)))
           (let ((new-descriptor (+ new +list-lowtag+)))
             (set-word! heap old (widetag :forwarding-marker))
             (set-word! heap (+ old 8) new-descriptor)
             (values new-descriptor (+ to-free 16)))))))

(defun sim-collect (heap)
  "Cheney collection of the from-space into the other semispace; the roots are the only
roots.  Returns the number of bytes surviving."
  (let* ((start (to-base heap))
         (free start)
         (scan start))
    (let ((roots (sim-heap/roots heap)))
      (dotimes (i (length roots))
        (multiple-value-bind (descriptor new-free) (evacuate heap (aref roots i) free)
          (setf (aref roots i) descriptor free new-free))))
    (do () ((>= scan free))
      (dolist (slot (list scan (+ scan 8)))
        (multiple-value-bind (descriptor new-free) (evacuate heap (word heap slot) free)
          (set-word! heap slot descriptor)
          (setf free new-free)))
      (incf scan 16))
    (setf (sim-heap/from-base heap) start
          (sim-heap/free heap) free)
    (incf (sim-heap/collection-count heap))
    (- free start)))

(defun valid-slot? (heap descriptor)
  "Whether DESCRIPTOR may stand in a live slot of HEAP: a fixnum, NIL, T, or an allocated cons."
  (or (evenp descriptor)                          ; fixnum
      (= descriptor +nil-descriptor+)
      (= descriptor +t-descriptor+)
      (and (cons-descriptor? heap descriptor)
           (let ((address (car-address descriptor)))
             (and (<= (sim-heap/from-base heap) address)
                  (< address (sim-heap/free heap))
                  (zerop (mod address 16)))))))

(defun sim-verify (heap)
  "GC.md 10 items 1, 2, 4, 5 for this heap: whole objects, valid slots, no forwarding
markers, nothing pointing into the other semispace.  Returns T or signals an error."
  (let ((used (sim-used-bytes heap)))
    (unless (zerop (mod used 16)) (error "Used region does not parse into whole conses"))
    (do ((address (sim-heap/from-base heap) (+ address 16))
         (end (sim-heap/free heap)))
        ((>= address end))
      (when (= (word heap address) (widetag :forwarding-marker))
        (error "Forwarding marker left at ~X" address))
      (dolist (slot (list address (+ address 8)))
        (unless (valid-slot? heap (word heap slot))
          (error "Bad slot at ~X: ~X" slot (word heap slot)))))
    (map nil (lambda (descriptor) (unless (valid-slot? heap descriptor) (error "Bad root ~X" descriptor)))
         (sim-heap/roots heap))
    t))
