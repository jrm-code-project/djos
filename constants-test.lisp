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
  ;; the region window has a PML4 entry of its own, apart from the identity map's and the physmap's
  (is (zerop (mod +region-base+ (expt 2 39))))
  (is (= +region-window-bytes+ (expt 2 39)))
  (is (>= +region-base+ (expt 2 39)))
  (is (<= (+ +region-base+ +region-window-bytes+) +phys-map-base+))
  (is (= +per-cpu-block-bytes+ (* 20 1024)))
  (is (< +thread-header-bytes+ +thread-block-bytes+)))
