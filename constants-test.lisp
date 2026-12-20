;;; -*- mode: lisp; -*-

(defpackage "DJOS-CONSTANTS-TEST"
  (:use "COMMON-LISP" "FIVEAM" "DJOS-CONSTANTS")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-CONSTANTS-TEST")

(def-suite constants :description "ABI constants (STRATEGY.md M0)")
(in-suite constants)

(test lowtags-distinguish-pointers
  (dolist (tag (list +instance-lowtag+ +list-lowtag+ +fun-lowtag+ +other-lowtag+))
    (is (pointer-descriptor? tag)))
  (dolist (tag (list +other-immediate-0-lowtag+ +other-immediate-1-lowtag+
                     +other-immediate-2-lowtag+ +other-immediate-3-lowtag+))
    (is (not (pointer-descriptor? tag)))
    (is (= 1 (ldb (byte 2 0) tag))))
  (is (not (pointer-descriptor? (fixnum-descriptor 12345))))
  (is (not (pointer-descriptor? (fixnum-descriptor -1)))))

(test widetags-are-immediates
  (let ((values (mapcar #'cdr widetags)))
    (is (= (length values) (length (remove-duplicates values))))
    (dolist (w values)
      (is (<= w +widetag-mask+))
      (is (not (pointer-descriptor? w)))
      (is (member (tag-of w) (list +other-immediate-0-lowtag+ +other-immediate-1-lowtag+
                                   +other-immediate-2-lowtag+ +other-immediate-3-lowtag+))))))

(test fixnum-range
  (is (= (fixnum-descriptor 1) 2))
  (is (= (fixnum-descriptor -1) #xFFFFFFFFFFFFFFFE))
  (signals error (fixnum-descriptor (expt 2 62))))

(test card-geometry
  (is (= (ash 1 +card-shift+) +card-bytes+))
  (is (zerop (mod +page-bytes+ +card-bytes+)))
  (is (= (card-index (+ +arena-base+ +card-bytes+)) (1+ (card-index +arena-base+))))
  ;; Biased base: [r12 + (addr >> 9)] lands at card_table[(addr - arena) >> 9].
  (let ((table #x70000000))
    (is (= table (+ (biased-card-table-base table) (card-index +arena-base+))))))

(test memory-map
  (is (zerop (mod +arena-base+ +page-bytes+)))
  (is (< (+ +static-size+ +immobile-size+) (expt 2 31)))
  (is (>= +phys-map-base+ (+ +arena-base+ (expt 2 32))))
  (is (= +region-base+ (+ +immobile-space-start+ +immobile-space-size+)))
  (is (= (+ +region-base+ +region-window-bytes+) (ash 33 +pml4-shift+)))
  (is (<= (+ +dynamic-space-start+ +dynamic-space-size+) +phys-map-base+))
  (is (= +first-object-base+ (+ +card-table-base+ (card-index +dynamic-space-size+))))
  (is (>= +region-base+ (expt 2 39)))
  (is (<= (+ +region-base+ +region-window-bytes+) +phys-map-base+))
  (is (= +per-cpu-block-bytes+ (* 20 1024)))
  (is (< +thread-header-bytes+ +thread-block-bytes+)))

(defun plist-split (plist)
  "The keys of PLIST and its values, as two lists in order."
  (let next ((rest plist) (keys '()) (values '()))
    (if (endp rest)
        (values (nreverse keys) (nreverse values))
        (next (cddr rest) (cons (first rest) keys) (cons (second rest) values)))))

(defun layout-sound? (table limit)
  "True when TABLE's field names and offsets are each distinct, and every offset is below LIMIT."
  (multiple-value-bind (names offsets) (plist-split table)
    (and (= (length names) (length (remove-duplicates names)))
         (= (length offsets) (length (remove-duplicates offsets)))
         (every (lambda (offset) (and (integerp offset) (<= 0 offset) (< offset limit))) offsets))))

(test layouts
  "The shared layouts (kernel, compilers, runtime): no two fields of a table share a name or an
offset, and each table fits its block.  The thread block's header lies below the TLS area, the
values buffer at its top; the frame is the registers, the vector and the CPU's five words, 8 bytes
apart; the static blocks lie in static space below the arena."
  (is (layout-sound? *thread-fields* +tls-start+))
  (is (layout-sound? *cpu-fields* (* 64 1024)))
  (is (layout-sound? *interrupt-fields* 1024) "below the event counters at +1024")
  (is (layout-sound? *console-fields* 4096))
  (is (layout-sound? *frame-fields* +frame-bytes+))
  (is (layout-sound? *unwind-fields* +unwind-bytes+))
  (is (equal (mapcar #'unwind-offset '(:previous :tag :frame :bindings :resume :kind :mask))
             '(0 8 16 24 32 40 44)))
  (is (= (+ 4 (unwind-offset :mask)) +unwind-bytes+))
  (is (layout-sound? *static-roots* +static-root-count+))
  (is (= +user-limit+ (ash +user-pml4-entries+ +pml4-shift+)))
  (is (zerop (logand +pte-frame-mask+ +hw-page-mask+)))
  (is (layout-sound? *static-fields* +static-size+))
  (is (= +tls-start+ +thread-header-bytes+))
  (is (= +thread-block-bytes+ (+ +values-offset+ (* 8 +values-slots+))) "the values buffer ends the block")
  (is (= +tls-slots+ (/ (- +values-offset+ +tls-start+) 8)))
  (is (equal (nth-value 1 (plist-split *frame-fields*))
             (let next ((offset (- +frame-bytes+ 8)) (offsets '()))
               (if (minusp offset) offsets (next (- offset 8) (cons offset offsets))))))
  (is (= +frame-bytes+ (* 8 22)))
  (is (= (frame-offset :vector) 128))
  (is (= (static-root-address :syscall) (+ +static-base+ 1024 (* 8 15))))
  (is (< (static-address :interrupt-state) +arena-base+))
  (signals error (thread-offset :no-such-field)))
