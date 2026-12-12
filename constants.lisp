;;; -*- mode: lisp; -*-
;;; The constants module (STRATEGY.md M0): every ABI number lives here.
;;; Values come from README.md "Canonical shared constants" and the document
;;; named in each comment. Widetag numbers are not fixed by OBJECT-LAYOUT.md
;;; (only the structure is normative), so they are chosen here.

(defpackage "DJOS-CONSTANTS"
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "+WORD-BYTES+" "+OBJECT-ALIGNMENT+" "+FIXNUM-TAG-BITS+"
           "+LOWTAG-BITS+" "+LOWTAG-MASK+"
           "+INSTANCE-LOWTAG+" "+LIST-LOWTAG+" "+FUN-LOWTAG+" "+OTHER-LOWTAG+"
           "+OTHER-IMMEDIATE-0-LOWTAG+" "+OTHER-IMMEDIATE-1-LOWTAG+"
           "+OTHER-IMMEDIATE-2-LOWTAG+" "+OTHER-IMMEDIATE-3-LOWTAG+"
           "+WIDETAG-MASK+" "WIDETAGS" "WIDETAG"
           "+PAGE-BYTES+" "+CARD-BYTES+" "+CARD-SHIFT+"
           "+CARD-DIRTY+" "+CARD-CLEAN+"
           "+GENERATION-COUNT+" "+GEN-IMMOBILE+" "+GEN-SCRATCH+" "+GEN-PSEUDO-STATIC+"
           "+SAVED-HEAP-GENERATION+"
           "+ARENA-BASE+" "+STATIC-BASE+" "+NIL-ADDRESS+" "+NIL-DESCRIPTOR+" "+T-ADDRESS+" "+T-DESCRIPTOR+" "+STATIC-SIZE+" "+IMMOBILE-SIZE+" "+PHYS-MAP-BASE+"
           "+REGION-BASE+" "+REGION-WINDOW-BYTES+" "+ENTRY-AREA-BASE+"
           "+THREAD-BLOCK-BYTES+" "+THREAD-HEADER-BYTES+"
           "+PER-CPU-STRUCT-BYTES+" "+INTERRUPT-STACK-BYTES+" "+PER-CPU-BLOCK-BYTES+"
           "+ALIEN-STACK-BYTES+" "+DMA-POOL-DEFAULT+" "+NT-POOL-DEFAULT+"
           "+RESERVE-PAGES+" "+SECTION-NAME-MAX+"
           "TAG-OF" "POINTER-DESCRIPTOR?" "FIXNUM-DESCRIPTOR"
           "CARD-INDEX" "BIASED-CARD-TABLE-BASE"))

(in-package "DJOS-CONSTANTS")

;;; OBJECT-LAYOUT.md 1, 2
(defconstant +word-bytes+ 8)
(defconstant +object-alignment+ 16)
(defconstant +fixnum-tag-bits+ 1)
(defconstant +lowtag-bits+ 4)
(defconstant +lowtag-mask+ #xF)
(defconstant +instance-lowtag+ #b0011)
(defconstant +list-lowtag+ #b0111)
(defconstant +fun-lowtag+ #b1011)
(defconstant +other-lowtag+ #b1111)
(defconstant +other-immediate-0-lowtag+ #b0001)
(defconstant +other-immediate-1-lowtag+ #b0101)
(defconstant +other-immediate-2-lowtag+ #b1001)
(defconstant +other-immediate-3-lowtag+ #b1101)
(defconstant +widetag-mask+ #xFF)

;;; Widetag i is 4i+1: its low nibble is always an other-immediate lowtag, so
;;; a heap walker can tell headers from pointers and fixnums (OBJECT-LAYOUT.md 4).
(defparameter *widetag-names*
  '(:character :single-float :unbound-marker :no-tls-value-marker :forwarding-marker
    :filler :instance :symbol :bignum :ratio :complex :double-float
    :code :simple-fun :closure :funcallable-instance :fdefn :value-cell
    :simple-vector :simple-array-unsigned-byte-8 :simple-array-unsigned-byte-16
    :simple-array-unsigned-byte-32 :simple-array-unsigned-byte-64
    :simple-array-signed-byte-64 :simple-array-single-float
    :simple-array-double-float :simple-base-string :simple-character-string
    :simple-bit-vector :complex-array :complex-vector :complex-base-string
    :complex-character-string :weak-pointer :layout))

(defparameter widetags
  (let ((i -1))
    (mapcar (lambda (name) (cons name (+ 1 (* 4 (incf i))))) *widetag-names*)))

(defun widetag (name)
  (or (cdr (assoc name widetags))
      (error "Unknown widetag ~S" name)))

;;; GC.md 2.1, 4.2, 5.1, 12; BOOT.md 4.1, 5.2
(defconstant +page-bytes+ 32768)
(defconstant +card-bytes+ 512)
(defconstant +card-shift+ 9)
(defconstant +card-dirty+ 0)
(defconstant +card-clean+ 1)
(defconstant +generation-count+ 6)
(defconstant +gen-immobile+ #xFD)
(defconstant +gen-scratch+ #xFE)
(defconstant +gen-pseudo-static+ #xFF)
(defconstant +saved-heap-generation+ 5)
(defconstant +arena-base+ #x10000000)
(defconstant +static-size+ (* 16 1024 1024))
;;; Interim static space (BOOT.md 4): the 16 MiB just below the arena.  NIL's cons-shaped words start at
;;; B = base + 16 (a pad word precedes the symbol at B - 8, OBJECT-LAYOUT.md 5); D = B + 7.
(defconstant +static-base+ (- +arena-base+ +static-size+))
(defconstant +nil-address+ (+ +static-base+ 16))
(defconstant +nil-descriptor+ (+ +nil-address+ +list-lowtag+))
;;; The symbol T: an ordinary 48-byte symbol object, 16-byte aligned, after NIL's.
(defconstant +t-address+ (+ +static-base+ 64))
(defconstant +t-descriptor+ (+ +t-address+ +other-lowtag+))
(defconstant +immobile-size+ (* 256 1024 1024))

;;; OS.md 9 (D33)
(defconstant +phys-map-base+ #x0000200000000000)
;;; OS.md 9.1 (D70): the window of memory regions, mapped in 4 KiB pages; PML4 slot 32
(defconstant +region-base+ #x0000100000000000)
(defconstant +region-window-bytes+ (expt 2 39))
;;; D85 (STRATEGY.md M11 step 1): the entry area, PML4 slot 511 (canonical #xFFFFFF8000000000), which
;;; every address space will share: the per-CPU blocks and the IDT.  Negative, so it is a fixnum.
(defconstant +entry-area-base+ (- (expt 2 39)))

;;; THREADS.md 2-5; OS.md 3.2
(defconstant +thread-block-bytes+ (* 32 1024))
(defconstant +thread-header-bytes+ #x100)
(defconstant +per-cpu-struct-bytes+ 4096)
(defconstant +interrupt-stack-bytes+ (* 16 1024))
(defconstant +per-cpu-block-bytes+ (+ +per-cpu-struct-bytes+ +interrupt-stack-bytes+))
(defconstant +alien-stack-bytes+ (* 1024 1024))

;;; BOOT.md 12; WINDRV.md 6.1; RUNTIME.md 4; COFF.md 1
(defconstant +dma-pool-default+ (* 16 1024 1024))
(defconstant +nt-pool-default+ (* 32 1024 1024))
(defconstant +reserve-pages+ 64)
(defconstant +section-name-max+ 8)

;;; Tagging helpers shared by the compiler, the runtime and the tests.
(defun tag-of (descriptor)
  (ldb (byte +lowtag-bits+ 0) descriptor))

(defun pointer-descriptor? (descriptor)
  "A descriptor is a pointer iff its low two bits are #b11."
  (= (ldb (byte 2 0) descriptor) #b11))

(defun fixnum-descriptor (n)
  (unless (<= (- (expt 2 62)) n (1- (expt 2 62)))
    (error "~D is not a 63-bit fixnum" n))
  (ldb (byte 64 0) (ash n +fixnum-tag-bits+)))

;;; GC.md 4.2: one byte per arena card; R12 is biased so the barrier is
;;; `shr tmp, 9; mov byte [r12+tmp], 0`.
(defun card-index (address)
  (ash address (- +card-shift+)))

(defun biased-card-table-base (card-table-address &optional (arena-base +arena-base+))
  (- card-table-address (card-index arena-base)))
