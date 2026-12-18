;;; -*- mode: lisp; -*-

;;; M4 steps 2 and 3 (STRATEGY.md), host-side: the generational collector that kernel.lisp runs
;;; on target (GC.md 4-6 and 13), on a byte vector with the real descriptor, forwarding and
;;; card-table encodings.
;;;
;;; Layout from ARENA_BASE: [gen0 U][gen1 2U][gen2 4U][gen3 12U][spare 12U].  Every region has a
;;; cons half and a vector half (vectors and strings) with separate bump pointers.  Collecting
;;; generation G condemns only G and copies its survivors to G+1 (generation 3 into the spare,
;;; after which the two swap).  A cascade then collects G+1 if its used cons or vector half is
;;; over its trigger (half(G+1) - half(G)), or if the caller forces it.  Roots are the root
;;; vector plus every non-clean card of the generations above G, scanned over their used
;;; extents; vector areas are entered through the first-object table (one entry per card: the
;;; object covering the card's first byte).  Card states: 0 dirty, 1 clean, and 2 / 3 while a
;;; collection runs (scanned without / with a pointer to a younger generation).  Vectors larger
;;; than half the nursery are allocated directly in generation 3.

(defpackage "DJOS-GC-GEN-SIM"
  (:use "COMMON-LISP" "DJOS-CONSTANTS")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "MAKE-GEN-HEAP" "GEN-ALLOCATE-CONS!" "GEN-ALLOCATE-VECTOR!" "GEN-ALLOCATE-STRING!"
           "GEN-CAR" "GEN-CDR" "GEN-RPLACA!" "GEN-RPLACD!" "GEN-SVREF" "GEN-SVSET!"
           "GEN-VECTOR-LENGTH" "GEN-STRING-LENGTH" "GEN-SCHAR" "GEN-STRING-SET!"
           "GEN-ROOT" "GEN-SET-ROOT!" "GEN-COLLECT!" "GEN-WITH-GC!" "GEN-VERIFY"
           "GEN-RAW-RPLACA!" "GEN-GENERATION-OF" "GEN-GENERATION-COUNT" "GEN-GENERATION-BYTES"
           "GEN-TOTAL-COUNT" "GEN-DIRTY-CARD-COUNT"
           "GEN-ALLOCATION-FAILED" "GEN-OUT-OF-MEMORY"))

(in-package "DJOS-GC-GEN-SIM")

(define-condition gen-out-of-memory (error) ())

(define-condition gen-allocation-failed (error)
  ((large? :initarg :large? :reader get-large?))
  (:documentation "Collect and retry: the nursery (or, for LARGE?, generation 3) is full."))

(defstruct (region (:conc-name region/) (:predicate region?) (:constructor make-region (base size trigger
                                              &aux (cons-free base)
                                                (vec-free (+ base (floor size 2))))))
  (base 0 :read-only t)
  (size 0 :read-only t)
  (trigger 0 :read-only t)
  (cons-free 0)
  (vec-free 0))

(defstruct (gen-heap (:conc-name gen-heap/) (:predicate gen-heap?) (:constructor %make-gen-heap))
  (memory nil :read-only t)
  (cards nil :read-only t)
  (first-objects nil :read-only t)
  (regions nil :read-only t)           ; 5 entries; 3 and 4 are exchanged by a major collection
  (counts nil :read-only t)            ; per generation (0-4), by table position
  (roots nil :read-only t)
  (total-count 0))

(defun make-gen-heap (&key (unit 4096) (root-count 8))
  "UNIT is the nursery size U in bytes (a multiple of 1024)."
  (assert (zerop (mod unit 1024)))
  (let* ((total (* 31 unit))
         (cards (ceiling total +card-bytes+)))
    (flet ((region-at (multiple size-multiple trigger)
             (make-region (+ +arena-base+ (* multiple unit)) (* size-multiple unit) trigger)))
      (%make-gen-heap
       :memory (make-array total :element-type '(unsigned-byte 8) :initial-element 0)
       :cards (make-array cards :element-type '(unsigned-byte 8) :initial-element +card-clean+)
       :first-objects (make-array cards :initial-element 0)
       :regions (vector (region-at 0 1 0)
                        (region-at 1 2 (floor unit 2))
                        (region-at 3 4 unit)
                        (region-at 7 12 (floor (* 5 unit) 2))
                        (region-at 19 12 (floor (* 5 unit) 2)))
       :counts (make-array 5 :initial-element 0)
       :roots (make-array root-count :initial-element +nil-descriptor+)))))

(defun region-vec-base (region) (+ (region/base region) (floor (region/size region) 2)))
(defun region-end (region) (+ (region/base region) (region/size region)))
(defun region-cons-used (region) (- (region/cons-free region) (region/base region)))
(defun region-vec-used (region) (- (region/vec-free region) (region-vec-base region)))
(defun region (heap generation) (svref (gen-heap/regions heap) generation))

(defun over-trigger? (region)
  (or (> (region-cons-used region) (region/trigger region))
      (> (region-vec-used region) (region/trigger region))))

(defun gen-total-count (heap) (gen-heap/total-count heap))
(defun gen-generation-count (heap generation) (svref (gen-heap/counts heap) generation))
(defun gen-generation-bytes (heap generation)
  (let ((region (region heap generation)))
    (+ (region-cons-used region) (region-vec-used region))))
(defun gen-root (heap index) (aref (gen-heap/roots heap) index))
(defun gen-set-root! (heap index descriptor) (setf (aref (gen-heap/roots heap) index) descriptor))

;;; Memory

(defun word (heap address)
  (let ((offset (- address +arena-base+)) (memory (gen-heap/memory heap)))
    (let ((sum 0))
      (dotimes (i 8 sum) (incf sum (ash (aref memory (+ offset i)) (* 8 i)))))))

(defun set-word! (heap address value)
  (let ((offset (- address +arena-base+)) (memory (gen-heap/memory heap)))
    (dotimes (i 8) (setf (aref memory (+ offset i)) (ldb (byte 8 (* 8 i)) value)))))

(defun zero-bytes! (heap address count)
  (fill (gen-heap/memory heap) 0 :start (- address +arena-base+)
                                 :end (+ (- address +arena-base+) count)))

(defun copy-bytes! (heap from to count)
  (replace (gen-heap/memory heap) (gen-heap/memory heap)
           :start1 (- to +arena-base+) :start2 (- from +arena-base+)
           :end2 (+ (- from +arena-base+) count)))

(defun tag-of (descriptor) (logand descriptor +lowtag-mask+))
(defun pointer? (descriptor) (= (logand descriptor 3) 3))
(defun car-address (descriptor) (- descriptor +list-lowtag+))
(defun object-address (descriptor) (- descriptor +other-lowtag+))
(defun gen-car (heap descriptor) (word heap (car-address descriptor)))
(defun gen-cdr (heap descriptor) (word heap (+ 8 (car-address descriptor))))

;;; Cards and the first-object table

(defun card-index (address) (ash (- address +arena-base+) (- +card-shift+)))
(defun card-state (heap address) (aref (gen-heap/cards heap) (card-index address)))
(defun set-card-state! (heap address state)
  (setf (aref (gen-heap/cards heap) (card-index address)) state))
(defun mark-card! (heap address) (set-card-state! heap address +card-dirty+))
(defun gen-dirty-card-count (heap) (count +card-dirty+ (gen-heap/cards heap)))

(defun note-object! (heap address size)
  "Record ADDRESS as the object covering the first byte of every card that starts inside it."
  (do ((card (ceiling (- address +arena-base+) +card-bytes+) (1+ card))
       (last-card (ash (- (+ address size) 1 +arena-base+) (- +card-shift+))))
      ((> card last-card))
    (setf (aref (gen-heap/first-objects heap) card) address)))

;;; Objects

(defun object-bytes (kind n)
  (ecase kind
    (:vector (* 8 (logand (+ n 3) -2)))
    (:string (+ 16 (logand (+ n 16) -16)))))

(defun header-bytes (heap address)
  "Size of the vector or string object at ADDRESS, from its header."
  (let ((n (ash (word heap (+ address 8)) -1)))
    (if (= (word heap address) (widetag :simple-base-string))
        (object-bytes :string n)
        (object-bytes :vector n))))

(defun string-object? (heap address) (= (word heap address) (widetag :simple-base-string)))

(defun allocate-object! (heap kind n)
  (let* ((size (object-bytes kind n))
         (nursery (region heap 0))
         (large? (> size (floor (region/size nursery) 2)))
         (target (if large? (region heap 3) nursery))
         (address (region/vec-free target))
         (limit (if large? (+ (region-vec-base target) (region/trigger target)) (region-end target))))
    (when (> (+ address size) limit) (error 'gen-allocation-failed :large? large?))
    (setf (region/vec-free target) (+ address size))
    (zero-bytes! heap address size)
    (set-word! heap address (widetag (ecase kind (:vector :simple-vector) (:string :simple-base-string))))
    (set-word! heap (+ address 8) (* 2 n))
    (when large? (note-object! heap address size))
    (+ address +other-lowtag+)))

(defun gen-allocate-vector! (heap n) (allocate-object! heap :vector n))
(defun gen-allocate-string! (heap n) (allocate-object! heap :string n))

(defun gen-allocate-cons! (heap car cdr)
  (let* ((nursery (region heap 0)) (address (region/cons-free nursery)))
    (when (> (+ address 16) (region-vec-base nursery))
      (error 'gen-allocation-failed :large? nil))
    (setf (region/cons-free nursery) (+ address 16))
    (set-word! heap address car)
    (set-word! heap (+ address 8) cdr)
    (+ address +list-lowtag+)))

(defun gen-rplaca! (heap descriptor value)
  "Store plus the write barrier (GC.md 4.3)."
  (set-word! heap (car-address descriptor) value)
  (mark-card! heap (car-address descriptor)))

(defun gen-rplacd! (heap descriptor value)
  (set-word! heap (+ 8 (car-address descriptor)) value)
  (mark-card! heap (car-address descriptor)))

(defun gen-raw-rplaca! (heap descriptor value)
  "A store that omits the barrier: for testing that the verifier catches the omission."
  (set-word! heap (car-address descriptor) value))

(defun gen-vector-length (heap descriptor) (ash (word heap (+ (object-address descriptor) 8)) -1))
(defun gen-string-length (heap descriptor) (gen-vector-length heap descriptor))

(defun element-address (heap descriptor index)
  (unless (< -1 index (gen-vector-length heap descriptor)) (error "Index ~D out of range" index))
  (+ (object-address descriptor) 16 (* 8 index)))

(defun gen-svref (heap descriptor index) (word heap (element-address heap descriptor index)))

(defun gen-svset! (heap descriptor index value)
  (let ((address (element-address heap descriptor index)))
    (set-word! heap address value)
    (mark-card! heap address)))

(defun gen-schar (heap descriptor index)
  (unless (< -1 index (gen-string-length heap descriptor)) (error "Index ~D out of range" index))
  (aref (gen-heap/memory heap) (- (+ (object-address descriptor) 16 index) +arena-base+)))

(defun gen-string-set! (heap descriptor index code)
  (unless (< -1 index (gen-string-length heap descriptor)) (error "Index ~D out of range" index))
  (setf (aref (gen-heap/memory heap) (- (+ (object-address descriptor) 16 index) +arena-base+))
        (ldb (byte 8 0) code)))

;;; Generations of addresses

(defun region-index-of (heap address)
  (dotimes (i 5)
    (let ((region (region heap i)))
      (when (and (<= (region/base region) address) (< address (region-end region)))
        (return i)))))

(defun gen-generation-of (heap descriptor)
  "0-3 for a pointer into a generation, else -1."
  (let ((index (and (pointer? descriptor)
                    (region-index-of heap (- descriptor (tag-of descriptor))))))
    (if (and index (< index 4)) index -1)))

;;; Collection

(defun collect-generation! (heap g)
  "Copy the live objects of generation G into generation G+1 (GC.md 6)."
  (let* ((source (region heap g))
         (dest (region heap (1+ g)))
         (from-low (region/base source))
         (from-high (region-end source))
         (cons-scan (region/cons-free dest))
         (vec-scan (region/vec-free dest))
         (cons-free cons-scan)
         (vec-free vec-scan))
    (labels ((condemned? (address) (and (<= from-low address) (< address from-high)))
             (evacuate-cons (descriptor)
               (let ((old (car-address descriptor)))
                 (cond ((not (condemned? old)) descriptor)
                       ((= (word heap old) (widetag :forwarding-marker))
                        (word heap (+ old 8)))
                       (t (copy-bytes! heap old cons-free 16)
                          (let ((new (+ cons-free +list-lowtag+)))
                            (set-word! heap old (widetag :forwarding-marker))
                            (set-word! heap (+ old 8) new)
                            (incf cons-free 16)
                            new)))))
             (evacuate-object (descriptor)
               (let ((old (object-address descriptor)))
                 (cond ((not (condemned? old)) descriptor)
                       ((= (word heap old) (widetag :forwarding-marker))
                        (word heap (+ old 8)))
                       (t (let ((size (header-bytes heap old)))
                            (copy-bytes! heap old vec-free size)
                            (note-object! heap vec-free size)
                            (let ((new (+ vec-free +other-lowtag+)))
                              (set-word! heap old (widetag :forwarding-marker))
                              (set-word! heap (+ old 8) new)
                              (incf vec-free size)
                              new))))))
             (evacuate (value)
               (let ((tag (tag-of value)))
                 (cond ((= tag +list-lowtag+) (evacuate-cons value))
                       ((= tag +other-lowtag+) (evacuate-object value))
                       (t value))))
             (forward-slot! (address)
               (set-word! heap address (evacuate (word heap address))))
             (scan-slot! (address threshold)
               ;; a card slot: evacuate, then record whether it still points to a younger
               ;; generation than the one holding it (card 3) or not (card 2 if it was dirty)
               (let ((new (evacuate (word heap address))))
                 (set-word! heap address new)
                 (if (and (pointer? new) (<= +arena-base+ new) (< new threshold))
                     (set-card-state! heap address 3)
                     (when (= (card-state heap address) +card-dirty+)
                       (set-card-state! heap address 2)))))
             (scan-cons-cards! (start end threshold)
               (let ((address start))
                 (do () ((>= address end))
                   (if (= (card-state heap address) +card-clean+)
                       (setf address (* +card-bytes+ (1+ (floor address +card-bytes+))))
                       (progn (scan-slot! address threshold) (incf address 8))))))
             (scan-vector-cards! (start end threshold)
               (do ((card-start start (+ card-start +card-bytes+))) ((>= card-start end))
                 (unless (= (card-state heap card-start) +card-clean+)
                   (let ((card-end (+ card-start +card-bytes+))
                         (object (aref (gen-heap/first-objects heap)
                                       (card-index card-start))))
                     (do () ((not (and (< object card-end) (< object end))))
                       (let ((size (header-bytes heap object)))
                         (unless (string-object? heap object)
                           (do ((slot (max (+ object 16) card-start) (+ slot 8))
                                (slot-end (min (+ object size) card-end)))
                               ((>= slot slot-end))
                             (scan-slot! slot threshold)))
                         (incf object size)))))))
             (scan-older-generations! ()
               (do ((k (1+ g) (1+ k))) ((> k 3))
                 (let ((region (region heap k)))
                   (scan-cons-cards! (region/base region) (region/cons-free region)
                                     (region/base region))
                   (scan-vector-cards! (region-vec-base region) (region/vec-free region)
                                       (region/base region)))))
             (clean-cards! (start end)
               (do ((address start (+ address +card-bytes+))) ((>= address end))
                 (case (card-state heap address)
                   (2 (set-card-state! heap address +card-clean+))
                   (3 (set-card-state! heap address +card-dirty+)))))
             (cheney! ()
               ;; until both scan pointers catch up with their free pointers
               (do () ((and (>= cons-scan cons-free) (>= vec-scan vec-free)))
                 (if (< cons-scan cons-free)
                     (progn (forward-slot! cons-scan)
                            (forward-slot! (+ cons-scan 8))
                            (incf cons-scan 16))
                     (let ((size (header-bytes heap vec-scan)))
                       (unless (string-object? heap vec-scan)
                         (do ((slot (+ vec-scan 16) (+ slot 8))
                              (slot-end (+ vec-scan size)))
                             ((>= slot slot-end))
                           (forward-slot! slot)))
                       (incf vec-scan size))))))
      (let ((roots (gen-heap/roots heap)))
        (dotimes (i (length roots))
          (setf (aref roots i) (evacuate (aref roots i)))))
      (scan-older-generations!)
      (cheney!)
      (do ((k (1+ g) (1+ k))) ((> k 3))
        (let ((region (region heap k)))
          (clean-cards! (region/base region) (region/cons-free region))
          (clean-cards! (region-vec-base region) (region/vec-free region))))
      (setf (region/cons-free dest) cons-free
            (region/vec-free dest) vec-free
            (region/cons-free source) (region/base source)
            (region/vec-free source) (region-vec-base source))
      (incf (svref (gen-heap/counts heap) g))
      (incf (gen-heap/total-count heap))
      (when (= g 3)
        (rotatef (svref (gen-heap/regions heap) 3) (svref (gen-heap/regions heap) 4))))))

(defun gen-collect! (heap &optional (force 0))
  "Minor collection plus the cascade: each older generation is collected if its used half is
over its trigger or its number is at most FORCE.  Signals GEN-OUT-OF-MEMORY if generation 3
is still over its trigger afterwards."
  (let next ((g 0))
    (collect-generation! heap g)
    (when (and (< g 3)
               (or (<= (1+ g) force) (over-trigger? (region heap (1+ g)))))
      (next (1+ g))))
  (when (over-trigger? (region heap 3)) (error 'gen-out-of-memory))
  heap)

(defun gen-with-gc! (heap function)
  "Calls FUNCTION; if an allocation fails, collects (fully for a large object) and retries once."
  (handler-case (funcall function)
    (gen-allocation-failed (condition)
      (gen-collect! heap (if (get-large? condition) 3 0))
      (handler-case (funcall function)
        (gen-allocation-failed () (error 'gen-out-of-memory))))))

;;; Verification (GC.md 10)

(defun gen-verify (heap)
  "Returns the number of inconsistencies: forwarding markers left behind, pointers outside the
used area of their kind or into the spare space, a younger-generation pointer on a clean card,
and first-object table entries that do not name the object covering the card start."
  (let ((errors 0))
    (labels ((check-slot (slot generation)
               (let ((value (word heap slot)))
                 (when (and (pointer? value) (<= +arena-base+ value))
                   (let ((j (region-index-of heap (- value (tag-of value)))))
                     (when j
                       (let ((target (region heap j)))
                         (cond ((= j 4) (incf errors))
                               ((if (= (tag-of value) +list-lowtag+)
                                    (not (and (<= (region/base target) (car-address value))
                                              (< (car-address value) (region/cons-free target))))
                                    (not (and (<= (region-vec-base target) (object-address value))
                                              (< (object-address value) (region/vec-free target)))))
                                (incf errors))
                               ((and (< j generation) (/= (card-state heap slot) +card-dirty+))
                                (incf errors))))))))))
      (dotimes (generation 4)
        (let ((region (region heap generation)))
          (do ((address (region/base region) (+ address 16))
               (end (region/cons-free region)))
              ((>= address end))
            (when (= (word heap address) (widetag :forwarding-marker)) (incf errors))
            (check-slot address generation)
            (check-slot (+ address 8) generation))
          (let ((address (region-vec-base region)))
            (do () ((>= address (region/vec-free region)))
              (let ((header (word heap address)))
                (unless (or (= header (widetag :simple-vector))
                            (= header (widetag :simple-base-string)))
                  (incf errors)
                  (return))
                (let ((size (header-bytes heap address)))
                  (unless (string-object? heap address)
                    (do ((slot (+ address 16) (+ slot 8))
                         (end (+ address size)))
                        ((>= slot end))
                      (check-slot slot generation)))
                  (when (plusp generation)  ; nursery objects are not indexed
                    (do ((card (ceiling (- address +arena-base+) +card-bytes+) (1+ card))
                         (last-card (ash (- (+ address size) 1 +arena-base+) (- +card-shift+))))
                        ((> card last-card))
                      (unless (= (aref (gen-heap/first-objects heap) card) address)
                        (incf errors))))
                  (incf address size)))))))
      (map nil (lambda (descriptor)
                 (when (and (pointer? descriptor) (<= +arena-base+ descriptor)
                            (not (<= 0 (gen-generation-of heap descriptor) 3)))
                   (incf errors)))
           (gen-heap/roots heap)))
    errors))
