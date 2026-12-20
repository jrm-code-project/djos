;;; -*- mode: lisp; -*-
;;;; The kernel: the collector state layout, the exports, the boot information and the boot-time linker.
;;;; Part of the kernel begun in kernel.lisp.

(in-package "DJOS-KERNEL")

(defun running-stack-words (name)
  "RCX = the words of the running thread's stack from RSI up to its top, which a collection scans: on
a ring-3 thread (D85) only up to its user area, which holds ring 3's registers.  NAME makes the
label unique.  Keeps every other register."
  (let ((label (intern (format nil "STACK-WORDS-~A" name) "KEYWORD")))
    `((mov :rcx ,(thread-field :control-stack-high))
      (cmp :qword ,(thread-field :cr3) 0)
      (je ,label)
      (sub :rcx ,+user-area-bytes+)
      (:label ,label)
      (sub :rcx :rsi)
      (shr :rcx 3))))

(defun thread-field (field)
  "Memory operand for FIELD of the running thread's block."
  `(@ (+ :r13 ,(thread-offset field))))

(defparameter *gc-state* (static-address :gc-state)
  "Address of the GC state block; the generation table follows at +128.")

;;; Offsets from *GC-STATE* (RBX during collection).
(defconstant +gc-unit+ 8
  "GC state offset of the page-aligned nursery size in bytes, the unit used to size all generations.")
(defconstant +gc-first-object-table+ 16
  "GC state offset of the biased table base. Index by absolute card number to find the
vector-area object covering the start of that card.")
(defconstant +gc-stack-top+ 24
  "GC state offset of the saved upper stack boundary for the bootstrap root scan.")
(defconstant +gc-weak-head+ 32
  "GC state offset of the raw chain of copied weak pointers awaiting forwarding decisions.")
(defconstant +gc-vector-scan+ 40
  "GC state offset of the next copied vector-area object whose references need scanning.")
(defconstant +gc-vector-free+ 48
  "GC state offset of the next free byte in the destination vector half during evacuation.
The scanner catches up to this moving boundary as it traces copied objects.")
(defconstant +gc-generation+ 80
  "GC state offset of the untagged generation number currently being evacuated in a cascade.")
(defconstant +gc-source+ 88
  "GC state offset of the address of the generation table entry being emptied.")
(defconstant +gc-destination+ 96
  "GC state offset of the entry address receiving survivors: the next generation or the
spare space when collecting the oldest generation.")
(defconstant +gc-force-until+ 104
  "GC state offset of the highest generation a collection request requires the cascade to
visit, even if earlier promotions do not exceed their triggers.")
(defconstant +gc-scan-generation+ 120
  "GC state scratch offset holding the older generation whose dirty cards are being scanned.")
(defconstant +gc-table+ 128
  "Byte offset from GC state to the first generation entry, followed by older entries and the spare.")

;;; Offsets within one entry, used both by GC-ENTRY and by dynamic walks.
(defconstant +gen-shift+ 6
  "Left shift converting an untagged generation number to a byte displacement within the table.")
(defconstant +gen-bytes+ (ash 1 +gen-shift+)
  "Stride in bytes between successive generation entries, including reserved space.")
(defconstant +gen-base+ 0
  "Entry offset of the generation's first byte, also the start of its cons half.")
(defconstant +gen-size+ 8
  "Entry offset of the generation's total byte capacity, split equally between conses and vectors.")
(defconstant +gen-cons-free+ 16
  "Entry offset of the first unreserved byte in the cons half, including all thread reservations below it.")
(defconstant +gen-vector-free+ 24
  "Entry offset of the upper bound of allocated or reserved vector space, including region fillers.")
(defconstant +gen-trigger+ 32
  "Entry offset of the byte threshold applied independently to each half when deciding whether to collect.")
(defconstant +gen-collections+ 40
  "Entry offset of the tagged fixnum counting completed evacuations of this generation.")
(defconstant +nursery+ 0
  "Generation supplying new thread allocation regions and the first source of every collection cascade.")
(defconstant +old-generation+ 3
  "Last live generation. A major collection copies its survivors to the spare instead of promoting them.")
(defconstant +spare-generation+ (1+ +old-generation+)
  "Table index of the inactive major-collection space, which exchanges storage with the old generation.")
(defconstant +card-pending-clean+ 2
  "Temporary card state after scanning finds no younger reference so far. Finalize as clean after evacuation.")
(defconstant +card-pending-dirty+ 3
  "Temporary card state recording a surviving younger reference. Keep the card dirty for the next collection.")

(defun gc-entry (generation field)
  "Offset from the GC state block of FIELD in the table entry of GENERATION (0-4)."
  (+ +gc-table+ (* +gen-bytes+ generation) field))

(defparameter *kernel-exports*
  '(("GENERIC-ALLOC-TRAP" :generic-alloc-trap)
    ("GENERIC-VECTOR-ALLOC" :vector-alloc)
    ("GENERIC-STRING-ALLOC" :string-alloc)
    ("GENERIC-GC" :gc-forced)
    ("GENERIC-GC-VERIFY" :gc-verify)
    ("GENERIC-GENERATION-OF" :generation-of)
    ("GENERIC-GENERATION-COUNT" :generation-count)
    ("GENERIC-GENERATION-BYTES" :generation-bytes)
    ("GENERIC-WRITE-STRING" :write-string)
    ("GENERIC-RESET-SYSTEM" :reset-system)
    ("GENERIC-DMA-ALLOCATE" :dma-allocate)
    ("GENERIC-CODE-ALLOCATE" :code-allocate)
    ("GENERIC-MAP-MMIO" :map-mmio)
    ("GENERIC-ABORT" :trap-recover)
    ("GENERIC-CRC32" :crc32)
    ("GENERIC-IMAGE-SNAPSHOT" :image-snapshot)
    ("GENERIC-IMAGE-READ" :image-read)
    ("GENERIC-IMAGE-RELEASE" :image-release)
    ("GENERIC-IMAGE-INSTALL" :image-install)
    ("GENERIC-CONSOLE-FONT" :console-font-address)
    ("GENERIC-RUNLIGHT" :runlight-set)
    ("GENERIC-THREAD-YIELD" :thread-yield)
    ("GENERIC-PA-YIELD" :pa-yield)
    ("GENERIC-WAIT-WORD" :wait-word)
    ("GENERIC-KERNEL-LOCK" :klock)
    ("GENERIC-KERNEL-UNLOCK" :kunlock)
    ("GENERIC-TLB-SHOOTDOWN" :tlb-shootdown)
    ("GENERIC-INTERRUPT-KICK" :interrupt-kick)
    ("GENERIC-THREAD-ENQUEUE" :thread-enqueue)
    ("GENERIC-UNMAP-2M" :unmap-2m-export)
    ("GENERIC-THREAD-START" :thread-start)
    ("GENERIC-HEAP-USAGE" :heap-usage)))

(defparameter *member-table* (static-address :member-table)
  "Loaded bundle members: a count, then (object address, text address) pairs (COLD.md 6.3).")
(defconstant +member-limit+ 64
  "Maximum number of COFF members the boot linker can record in the fixed-size static member table.")
(defparameter *boot-member-count* (static-address :boot-member-count)
  "The number of members the kernel linked at boot, just below the member table.  Since D97 the kernel
links only at boot (the runtime's FASLOAD links later units itself), so it equals the member count.")
(defparameter *image-scratch* (static-address :image-scratch)
  "Twelve words of scratch for :IMAGE-SNAPSHOT and :IMAGE-INSTALL (SAVE-RESTORE.md 8).")
(defparameter *export-thunks* (static-address :export-thunks)
  "The address of the export thunks (D58): one 16-byte `jmp [rip+0]; dq address' per kernel export, in
the order of *KERNEL-EXPORTS*, immediately before the boot code.  GENESIS-RESOLVE-NAME returns a thunk, not the
routine: linked code lives in the boot heap and reaches it with REL32, but UEFI may load the kernel
image more than 2 GiB above the boot heap (any machine with more than about 2 GiB below 4 GiB).")
(defparameter *boot-info* (static-address :boot-info)
  "The boot information block (BOOT.md 2, COLD.md 4.4), 80 bytes written right after ExitBootServices
in every build: +0 magic \"DJOSBOOT\", +8 version (2), +16 address and +24 length of the warm bundle
the UEFI stage staged from \\warm.bundle on the boot volume (0 if none), +32 its CRC-32, +40 flags
(bit 0: a warm bundle is present; bit 1: an image is present), +48 the physical address of the ACPI
RSDP from the UEFI configuration table (0 if none; HAL.md H2), +56 address and +64 length of the image
a kernel with an IMAGE-FILE staged from the first volume holding it (0 if none, D67), +72 its CRC-32.  Version 3 (D68): +80 address and +88 length of the kernel's own EFI file, which an image
saved by this kernel carries (0 if unknown).")
(defparameter *boot-info-magic*
  (let ((name "DJOSBOOT") (word 0))
    (dotimes (k (length name) word)
      (incf word (ash (char-code (char name k)) (* 8 k)))))
  "\"DJOSBOOT\" as a little-endian 64-bit word.")

(defun snapshot-cell (offset)
  "Byte offset in the static snapshot descriptor. The first 160 bytes are the on-disk layout."
  (+ (static-address :snapshot) offset))

(defun image-cell (k)
  "Scratch word K of the image routines: 0/1 saved cons base/bytes, 2/3 saved vector base/bytes,
4 member count, 6 header payload, 8/9 cons/vector deltas, 10 member entries."
  (+ *image-scratch* (* 8 k)))

;;; Boot linker (D125). The same builder runs on SBCL and on DJOS.

(defun boot-u16 (bytes at)
  "Read a little-endian COFF halfword."
  (+ (aref bytes at) (ash (aref bytes (1+ at)) 8)))

(defun boot-u32 (bytes at)
  "Read a little-endian COFF word."
  (+ (boot-u16 bytes at) (ash (boot-u16 bytes (+ at 2)) 16)))

(defun boot-word-bytes (word)
  "Encode the low 32 bits of a directory field or REL32 adjustment."
  (mapcar (lambda (shift) (ldb (byte 8 shift) word)) '(0 8 16 24)))

(defun boot-symbol-name (bytes symbol strings end)
  "Decode a COFF inline or string-table name within one bundle member."
  (let* ((long (zerop (boot-u32 bytes symbol)))
         (start (if long (+ strings (boot-u32 bytes (+ symbol 4))) symbol))
         (limit (if long end (+ symbol 8)))
         (stop (or (position 0 bytes :start start :end limit)
                   (unless long limit)
                   (error "Unterminated boot symbol at ~D." start))))
    (map 'string #'code-char (subseq bytes start stop))))

(defun boot-definitions (bytes symbols strings end base)
  "External definitions in COFF order, the first being the member's entry."
  (let collect ((symbol symbols) (exports nil))
    (cond ((= symbol strings)
           (unless exports (error "No external entry in boot object."))
           (nreverse exports))
          ((and (= (boot-u16 bytes (+ symbol 12)) 1) (= (aref bytes (+ symbol 16)) 2))
           (collect (+ symbol 18)
                    (cons (cons (boot-symbol-name bytes symbol strings end)
                                (+ base (boot-u32 bytes (+ symbol 8)))) exports)))
          (t (collect (+ symbol 18) exports)))))

(defun boot-relocations (bytes object end base definitions)
  "Resolve one CLC object at BASE relative to the first thunk. Return its patch
records, first external entry and definitions in symbol order. Only earlier
members participate in undefined lookups; local references use this member."
  (let* ((size (boot-u32 bytes (+ object 36)))
         (symbols (+ object (boot-u32 bytes (+ object 8))))
         (count (boot-u32 bytes (+ object 12)))
         (strings (+ symbols (* count 18)))
         (relocs (+ object (boot-u32 bytes (+ object 44))))
         (n (boot-u16 bytes (+ object 52))))
    (unless (and (= (boot-u16 bytes object) #x8664) (= (boot-u16 bytes (+ object 2)) 1)
                 (<= (+ object (boot-u32 bytes (+ object 40)) size) end)
                 (<= strings end) (<= (+ relocs (* n 10)) end))
      (error "Invalid single-section AMD64 boot object at ~D." object))
    (let ((exports (boot-definitions bytes symbols strings end base)))
      (let patch ((i (1- n)) (records nil))
        (if (minusp i)
            (values records (cdar exports) exports)
            (let* ((r (+ relocs (* i 10))) (offset (boot-u32 bytes r))
                   (index (boot-u32 bytes (+ r 4))) (sym (+ symbols (* index 18))))
              (unless (and (= (boot-u16 bytes (+ r 8)) 4) (< index count) (<= (+ offset 4) size))
                (error "Invalid boot REL32 at ~D." r))
              (let* ((target (if (zerop (boot-u16 bytes (+ sym 12)))
                                 (let ((name (boot-symbol-name bytes sym strings end)))
                                   (or (cdr (assoc name definitions :test #'string=))
                                       (error "Unresolved boot symbol ~A." name)))
                                 (+ base (boot-u32 bytes (+ sym 8)))))
                     (site (+ base offset))
                     (delta (- target site 4)))
                (unless (typep delta '(signed-byte 32)) (error "Boot REL32 out of range."))
                (patch (1- i) (append (boot-word-bytes site) (boot-word-bytes delta) records)))))))))

(defun boot-member-copy (object length slot raw size aligned)
  "Check the original frame CRC and copy its text to the next aligned boot address."
  `((lea :rsi (@ (+ :rbx ,object)))
    (mov (@ ,slot) :rsi)
    (mov :rax ,djos-constants:+immobile-space-start+)
    (add :rax :r15)
    (mov (@ ,(+ slot 8)) :rax)
    (mov :ecx ,length)
    (call :crc32)
    (cmp :eax (@ (+ :rbx ,(+ (- object +lfb-header-bytes+) +lfb-crc+))))
    (jne :bundle-crc-panic)
    (lea :rsi (@ (+ :rbx ,(+ object raw))))
    (mov :rdi :r15)
    (mov :ecx ,size)
    (cld)
    (rep (movs :byte))
    (add :r15 ,aligned)))

(defun boot-link (bytes)
  "Plan the embedded bundle at build time. The original objects and CRCs stay
intact for image identity. Thunks and texts move together, so no boot address
is needed for a REL32. Return startup instructions and immutable link data."
  (let next ((cursor 0) (index 0) (base (* 16 (length *kernel-exports*)))
             (definitions (mapcar (lambda (export i) (cons (first export) (* 16 i)))
                                  *kernel-exports* (integer-range 0 (length *kernel-exports*))))
             (copies nil) (patches nil) (entry nil))
    (if (= cursor (length bytes))
        (progn
          (unless entry (error "Empty boot bundle."))
          (values
           `((lea :rbx (@ :fasl))
             ,@(apply #'append (nreverse copies))
             (mov :qword (@ ,*member-table*) ,index)
             (mov :qword (@ ,*boot-member-count*) ,index)
             (lea :rsi (@ :boot-symbols))
             (mov (@ ,(static-address :boot-symbols)) :rsi)
             (lea :rsi (@ :boot-patches))
             (mov :rcx ,(/ (length patches) 8))
             (mov :rbx (@ ,*export-thunks*))
             (:label :boot-patch)
             (test :rcx :rcx)
             (je :boot-linked)
             (mov :eax (@ :rsi))
             (mov :edx (@ (+ :rsi 4)))
             (add (@ (+ :rbx :rax)) :edx)
             (add :rsi 8)
             (dec :rcx)
             (jmp :boot-patch)
             (:label :boot-linked)
             (lea :rax (@ (+ :rbx ,entry))))
           `((:label :boot-patches) ,@(when patches `((:data :byte ,@patches)))
             (:label :boot-symbols)
             ,@(mapcar (lambda (pair)
                         `(:data :byte ,@(boot-word-bytes (+ 9 (length (car pair))))
                                 ,@(boot-word-bytes (cdr pair)) ,@(map 'list #'char-code (car pair)) 0))
                       definitions)
             (:data :byte 0 0 0 0))))
        (let* ((object (+ cursor +lfb-header-bytes+))
               (length (if (<= object (length bytes)) (boot-u32 bytes (+ cursor +lfb-length+)) 0))
               (end (+ object length)) (slot (+ *member-table* 8 (* index +boot-member-bytes+))))
          (unless (and (< index +member-limit+) (<= 60 length) (<= end (length bytes))
                       (= (boot-u32 bytes cursor) +lfb-magic+))
            (error "Invalid boot bundle frame at ~D." cursor))
          (multiple-value-bind (records address exports)
              (boot-relocations bytes object end base definitions)
            (let* ((size (boot-u32 bytes (+ object 36))) (aligned (* 16 (ceiling size 16))))
              (next end (1+ index) (+ base aligned) (append definitions exports)
                    (cons (boot-member-copy object length slot (boot-u32 bytes (+ object 40))
                                            size aligned) copies)
                    (nconc records patches) address)))))))

