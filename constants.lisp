;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; The constants module (STRATEGY.md M0): every ABI number lives here.
;;; Values come from README.md "Canonical shared constants" and the document
;;; named in each comment. Widetag numbers are not fixed by OBJECT-LAYOUT.md
;;; (only the structure is normative), so they are chosen here.

(defpackage "DJOS-CONSTANTS"
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "+WORD-BYTES+" "+FIXNUM-TAG-BITS+"
           "+LOWTAG-BITS+" "+LOWTAG-MASK+"
           "+INSTANCE-LOWTAG+" "+LIST-LOWTAG+" "+FUN-LOWTAG+" "+OTHER-LOWTAG+"
           "+OTHER-IMMEDIATE-0-LOWTAG+" "+OTHER-IMMEDIATE-1-LOWTAG+"
           "+OTHER-IMMEDIATE-2-LOWTAG+" "+OTHER-IMMEDIATE-3-LOWTAG+"
           "+WIDETAG-MASK+" "WIDETAGS" "WIDETAG"
           "+PAGE-BYTES+" "+CARD-BYTES+" "+CARD-SHIFT+"
           "+CARD-DIRTY+" "+CARD-CLEAN+"
           "+GC-COUNT-OFFSET+" "+GC-UNIT+" "+STATIC-ROOT-COUNT+" "+FRAME-COUNT-SHIFT+"
           "+ROOM-TYPE-SLOTS+" "+ROOM-SLOTS+"
           "+REGION-ENTRY-SHIFT+" "+REGION-ENTRY-BYTES+" "+REGION-END+" "+REGION-COUNTS+" "+REGION-NEXT+"
           "+ENTRY-PML4-SLOT+" "+VKBD-RING-PAGES+" "+VKBD-DATA-BYTES+"
           "+LFB-MAGIC+" "+LFB-LENGTH+" "+LFB-INDEX+" "+LFB-CRC+" "+LFB-HEADER-BYTES+"
           "+SNAPSHOT-ROOT-COUNT+" "+SNAPSHOT-HEADER-BYTES+" "+IMAGE-HEADER-BYTES+" "+IMAGE-MEMBER-BYTES+"
           "+BOOT-MEMBER-BYTES+" "+IMAGE-IN-PLACE-VERSION+" "+IMAGE-UNIT-FRAME+"
           "+IMAGE-IN-PLACE-CODE-FRAME+" "+IMAGE-IN-PLACE-UNIT-FRAME+" "+UNIT-RECORD-BYTES+" "+INITIAL-UNIT-TABLE-BYTES+"
           "+SECTOR-BYTES+" "+FAT32-MINIMUM-CLUSTERS+" "+FAT32-MASK+" "+FAT32-EOC-MIN+" "+FAT32-EOC+"
           "+FAT-RESERVED-SECTORS+" "+FAT-COUNT+"
           "+FAT-DIRENT-BYTES+" "+FAT-NAME-BYTES+" "+FAT-ATTR-OFFSET+" "+FAT-DELETED+"
           "+LFN-UNITS+" "+LFN-ATTR+" "+LFN-CHECKSUM-OFFSET+"
           "+HW-PAGE-SHIFT+" "+HW-PAGE-BYTES+" "+HW-PAGE-MASK+" "+HW-PAGE-WORDS+"
           "+PT-INDEX-BITS+" "+PT-ENTRIES+" "+PT-INDEX-MASK+" "+USER-PML4-ENTRIES+"
           "+LARGE-PAGE-SHIFT+" "+LARGE-PAGE-BYTES+" "+LARGE-PAGE-MASK+" "+PDPT-SHIFT+" "+PML4-SHIFT+"
           "+ARENA-BASE+" "+STATIC-BASE+" "+NIL-ADDRESS+" "+NIL-DESCRIPTOR+" "+T-ADDRESS+" "+T-DESCRIPTOR+" "+STATIC-SIZE+" "+IMMOBILE-SIZE+" "+PHYS-MAP-BASE+"
           "+IMMOBILE-SPACE-START+" "+IMMOBILE-SPACE-SIZE+" "+DYNAMIC-SPACE-START+"
           "+DYNAMIC-SPACE-SIZE+" "+CARD-TABLE-BASE+" "+FIRST-OBJECT-BASE+"
           "+REGION-BASE+" "+CODE-ALIAS-BASE+" "+REGION-WINDOW-BYTES+"
           "+MODEL-WINDOW-BASE+" "+MODEL-WINDOW-BYTES+" "+ENTRY-AREA-BASE+"
           "+SLS-BASE+" "+SLS-TOTAL-BYTES+" "+SLS-SUPERBLOCK-BYTES+" "+SLS-TRACKED+"
           "+SLS-SB-MAGIC+" "+SLS-SB-GEN+" "+SLS-SB-PAGES+" "+SLS-SB-RSP+"
           "+SLS-SB-CR3+" "+SLS-SB-STATIC+" "+SLS-SB-IMMOBILE+" "+SLS-SB-CARDS+"
           "+SLS-SB-LOG+" "+SLS-SB-HASH+" "SLS-INITIAL-HEADER" "SLS-PAGE-LBA"
           "+SLS-RESUME-SECTOR+" "+SLS-RESUME-MAGIC+" "+SLS-IMAGE-LBA+" "+SLS-IMAGE-SECTORS+"
           "+SLS-PACKED-LENGTH-OFFSET+" "+SLS-CODEC-OFFSET+" "+SLS-LZ-CODEC+" "+SLS-RAW-CODEC+" "+SLS-ATTEMPT-SECTOR+" "+SLS-ATTEMPT-MAGIC+" "+SLS-IMAGE-LIMIT+"
           "+SLS-BANK-BYTES+" "+SLS-EXPANDED-LENGTH-OFFSET+" "+SLS-VERSION-TAG+" "+SLS-PAGE-START+"
           "+THREAD-BLOCK-BYTES+" "+THREAD-HEADER-BYTES+"
           "+TCB-PSEUDO-ATOMIC-DEPTH-OFFSET+" "+TCB-INTERRUPT-PENDING-OFFSET+"
           "+TCB-INTERRUPT-QUEUE-OFFSET+" "+TCB-INTERRUPTED-STATE-OFFSET+"
           "TAG-OF" "POINTER-DESCRIPTOR?" "FIXNUM-DESCRIPTOR"
           "CARD-INDEX" "BIASED-CARD-TABLE-BASE"
           ;; the layouts the kernel, the compilers and the runtime share
           "*STATIC-FIELDS*" "STATIC-OFFSET" "STATIC-ADDRESS" "*STATIC-ROOTS*" "STATIC-ROOT" "STATIC-ROOT-ADDRESS"
           "*CONSOLE-FIELDS*" "CONSOLE-OFFSET" "+CELL-WIDTH+" "+CELL-HEIGHT+" "+CELL-BYTES+" "+UART-LINE-BYTES+" "*KEYBOARD-LAYOUTS*" "KEYMAP-BYTES" "KEYMAP-OCTETS" "*INTERRUPT-FIELDS*" "INTERRUPT-OFFSET"
           "*BOOT-PHASES*" "BOOT-STAMP-ADDRESS"
           "*CPU-FIELDS*" "CPU-OFFSET" "*THREAD-FIELDS*" "THREAD-OFFSET" "*FRAME-FIELDS*" "FRAME-OFFSET"
           "*UNWIND-FIELDS*" "UNWIND-OFFSET" "+UNWIND-BYTES+" "+UNWIND-WORDS+" "UNWIND-KIND"
           "+FRAME-SYSTEM-CALL+" "+FRAME-EXCEPTION+" "+FRAME-SIGNAL+" "+FRAME-SIGRETURN+"
           "+FRAME-BYTES+" "+CPU-BLOCK-BYTES+" "+DEVICE-COUNTERS-OFFSET+" "+DEVICE-VECTOR-START+" "+DEVICE-VECTOR-END+" "+PTE-FRAME-MASK+" "+PTE-COPY-ON-WRITE+" "+PTE-DEVICE+" "+PTE-OWNED+" "+PTE-REGION+" "+USER-LIMIT+" "+VALUES-OFFSET+" "+VALUES-SLOTS+" "+RAW-DOUBLE-LOCATION+" "+CALLER-WORD-LOCATION+" "+TLS-START+" "+TLS-SLOTS+" "+THREAD-STACK-BYTES+" "+STACK-SOFT-LIMIT-BYTES+" "+STACK-HANDLER-LIMIT-BYTES+" "+THREAD-RUNNING+" "+THREAD-BLOCKED+" "+THREAD-DEAD+" "+USER-FXSAVE-BYTES+" "+USER-XSAVE-BYTES+" "+XSAVE-HEADER-OFFSET+" "+AVX-STATE-OFFSET+" "+AVX-STATE-BYTES+" "+XSTATE-AVX+" "+XSTATE-AVX-512+" "+XSTATE-COMPACT+" "+AVX-512-STATE-OFFSET+" "+AVX-512-STATE-BYTES+" "+USER-AREA-BYTES+"
           "+PE-CORE-MAGIC+"))

(in-package "DJOS-CONSTANTS")

;;; D100: the 16 bytes before a listener kernel's image section descriptor (kernel-boot.lisp :PE-CORE): a
;;; delta from the descriptor to the image's bytes in the loaded kernel, then their length, both 0
;;; in a plain kernel.  SAVE-LISP-AND-DIE :EXECUTABLE T fills them in.
(defparameter +pe-core-magic+ "DJOS-PE-CORE-V1."
  "The ASCII signature that marks a kernel's image section descriptor (D100).")

;;; OBJECT-LAYOUT.md 1, 2
(defconstant +word-bytes+ 8 "Bytes in a machine word, which a descriptor fills.")

;;; x86-64 translation, not GC.md's +PAGE-BYTES+. Each level indexes
;;; one page of 64-bit entries; a large mapping stops at the directory.
(defconstant +hw-page-shift+ 12 "Log2 of the CPU's page size.")
(defconstant +hw-page-bytes+ (ash 1 +hw-page-shift+) "The CPU's page size: 4 KiB.")
(defconstant +hw-page-mask+ (1- +hw-page-bytes+)
  "The bits of an address that are its offset in a 4 KiB page.")
(defconstant +hw-page-words+ (/ +hw-page-bytes+ +word-bytes+) "Words in a 4 KiB page.")
(defconstant +frame-count-shift+ (- 2 +hw-page-shift+)
  "Shift a byte distance to its offset in the array of 32-bit frame reference counts.")
;;; :HIGH-REGIONS records start with the physical base, then these fields.
(defconstant +region-entry-shift+ 5 "Log2 of the size of a :HIGH-REGIONS record.")
(defconstant +region-entry-bytes+ (ash 1 +region-entry-shift+)
  "The size of a :HIGH-REGIONS record: 32 bytes.")
(defconstant +region-end+ 8 "Offset in a :HIGH-REGIONS record of the physical address after the region.")
(defconstant +region-counts+ 16
  "Offset in a :HIGH-REGIONS record of the address of the region's frame reference counts, 0 until its first
use.")
(defconstant +region-next+ 24
  "Offset in a :HIGH-REGIONS record of the physical address of the next frames to hand out.")
(defconstant +pt-entries+ +hw-page-words+ "Entries in a page table of any level: 512.")
(defconstant +pt-index-mask+ (1- +pt-entries+) "The mask of an index into a page table.")
(defconstant +pt-index-bits+ (integer-length +pt-index-mask+)
  "Address bits that each level of the page tables translates: 9.")
(defconstant +large-page-shift+ (+ +hw-page-shift+ +pt-index-bits+)
  "Log2 of the size of a large page, which one page directory entry maps.")
(defconstant +large-page-bytes+ (ash 1 +large-page-shift+) "The size of a large page: 2 MiB.")
(defconstant +large-page-mask+ (1- +large-page-bytes+)
  "The bits of an address that are its offset in a large page.")
(defconstant +pdpt-shift+ (+ +large-page-shift+ +pt-index-bits+)
  "Log2 of what one page directory pointer entry maps: 1 GiB.")
(defconstant +pml4-shift+ (+ +pdpt-shift+ +pt-index-bits+) "Log2 of what one PML4 entry maps: 512 GiB.")
(defconstant +user-pml4-entries+ (/ +pt-entries+ 2) "PML4 entries for ring 3's addresses: the lower half.")
(defconstant +entry-pml4-slot+ (1- +pt-entries+) "Kernel entry area shared by all address spaces.")

(defconstant +vkbd-ring-pages+ 17 "Hyper-V keyboard: one control page and sixteen data pages per direction.")
(defconstant +vkbd-data-bytes+ (* (1- +vkbd-ring-pages+) +hw-page-bytes+)
  "The Hyper-V keyboard's data bytes per direction: its ring without the control page.")

(defconstant +fixnum-tag-bits+ 1
  "Low bits of a fixnum that are its tag, always 0: the value is shifted left by this.")
(defconstant +lowtag-bits+ 4 "Low bits of a descriptor that are its lowtag.")
(defconstant +lowtag-mask+ #xF "The mask of a descriptor's lowtag.")
(defconstant +instance-lowtag+ #b0011 "The lowtag of a pointer to a structure or other instance.")
(defconstant +list-lowtag+ #b0111 "The lowtag of a pointer to a cons, and of NIL.")
(defconstant +fun-lowtag+ #b1011 "The lowtag of a pointer to a function.")
(defconstant +other-lowtag+ #b1111
  "The lowtag of a pointer to any other heap object, such as a vector or a symbol.")
(defconstant +other-immediate-0-lowtag+ #b0001
  "The first of the four low nibbles of headers and immediates, which are no pointers or fixnums.")
(defconstant +other-immediate-1-lowtag+ #b0101 "The second low nibble of headers and immediates.")
(defconstant +other-immediate-2-lowtag+ #b1001 "The third low nibble of headers and immediates.")
(defconstant +other-immediate-3-lowtag+ #b1101 "The fourth low nibble of headers and immediates.")
(defconstant +widetag-mask+ #xFF "The mask of the widetag, the low byte of a header or immediate.")
(defconstant +room-type-slots+ (* 2 (1+ +widetag-mask+)) "Byte and object counts per header byte.")
(defconstant +room-slots+ (+ +room-type-slots+ (* 4 4))
  "Type counts followed by cons bytes, vector bytes, capacity and collections for each generation.")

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
    :complex-character-string :weak-pointer :layout)
  "The kinds of header and immediate words, in the order of their widetags.")

(defparameter widetags
  (let ((i -1))
    (mapcar (lambda (name) (cons name (+ 1 (* 4 (incf i))))) *widetag-names*))
  "An alist from each kind of *WIDETAG-NAMES* to its widetag: 1, 5, 9 and so on.")

(defun widetag (name)
  "The widetag of the kind NAME, a keyword of *WIDETAG-NAMES*; an error for another."
  (or (cdr (assoc name widetags))
      (error "Unknown widetag ~S" name)))

;;; GC.md 2.1, 4.2, 5.1, 12; BOOT.md 4.1, 5.2
(defconstant +page-bytes+ 32768 "The size of a GC page (GC.md 2.1): 32 KiB, not the CPU's page.")
(defconstant +card-shift+ 9 "Log2 of the size of a card.")
(defconstant +card-bytes+ (ash 1 +card-shift+)
  "Bytes of the heap that one byte of the card table stands for: 512.")
(defconstant +card-dirty+ 0 "The card table's byte for a card that was stored to.")
(defconstant +card-clean+ 1 "The card table's byte for a card without stores since it was last cleaned.")
(defconstant +arena-base+ #x10000000 "Where the arena starts, just above static space.")
(defconstant +sls-base+ +arena-base+ "The address the single-level store's window starts at.")
(defconstant +sls-total-bytes+ (* 500 1024 1024 1024) "The most a single-level store holds: 500 GiB.")
(defconstant +sls-superblock-bytes+ +page-bytes+
  "The size of the single-level store's superblock, before the redo log: 32 KiB.")
(defconstant +sls-tracked+ #x200 "Bit 9 on a non-present SLS leaf without a resident frame.")
(defconstant +sls-sb-magic+ 0 "Offset in the superblock of its ASCII signature.")
(defconstant +sls-sb-gen+ #x10 "Offset in the superblock of the generation, which counts the commits.")
(defconstant +sls-sb-pages+ #x18 "Offset in the superblock of the number of 4 KiB pages after it.")
(defconstant +sls-sb-rsp+ #x20 "Offset in the superblock reserved for a saved RSP; nothing uses it.")
(defconstant +sls-sb-cr3+ #x28 "Offset in the superblock reserved for a saved CR3; nothing uses it.")
(defconstant +sls-sb-static+ #x30 "Offset in the superblock reserved for static space; nothing uses it.")
(defconstant +sls-sb-immobile+ #x38 "Offset in the superblock reserved for immobile space; nothing uses it.")
(defconstant +sls-sb-cards+ #x40 "Offset in the superblock reserved for the card table; nothing uses it.")
(defconstant +sls-sb-log+ #x48
  "Offset in the superblock of the redo log's first sector, 0 when there is nothing to redo.")
(defconstant +sls-sb-hash+ #x50
  "Offset in the superblock of the anchor's SHA-256 hash; the version tag follows its 32 bytes.")
(defconstant +sls-version-tag+ #x3256
  "\"V2\" as a little-endian u16 at +SLS-SB-HASH+ + 32: the D168 layout with 4 GiB checkpoint banks.
D144's \"V1\" disks keep mapped pages where bank A now lies, so neither EFI nor MOUNT-SLS takes them.")
;;; D168 disk layout (512-byte sectors): the superblock's 32 KiB (anchor at sector 0, the resume
;;; descriptor at 8, the redo anchor at 32), the redo log from sector 64 (65536 records of nine
;;; sectors, to 288 MiB), checkpoint bank A at 320 MiB and bank B 4 GiB above it (both 2 MiB
;;; aligned, ending at 8512 MiB), then mapped pages from window address +SLS-PAGE-START+.
(defconstant +sls-resume-sector+ 8 "The sector of the descriptor of the checkpoint to resume.")
(defconstant +sls-resume-magic+ #x324D5352534F4A44 "DJOSRSM2: the D168 descriptor with 64-bit lengths.")
(defconstant +sls-bank-bytes+ #x100000000 "One checkpoint bank: 4 GiB (D168; 192 MiB before).")
(defconstant +sls-image-lba+ (* 320 2048) "Bank A's first sector; bank B follows it directly.")
(defconstant +sls-image-sectors+ (/ +sls-bank-bytes+ 512) "One bank in 512-byte sectors (8388608).")
(defconstant +sls-expanded-length-offset+ 32 "u64: the original image's byte count.")
(defconstant +sls-packed-length-offset+ 40 "u64: the byte count in the bank, always positive.")
(defconstant +sls-codec-offset+ 24 "u32: how the bank holds the image, +SLS-RAW-CODEC+ or +SLS-LZ-CODEC+.")
(defconstant +sls-lz-codec+ 1 "D145 literal runs and backward copies, which nothing writes any more (D238).")
(defconstant +sls-raw-codec+ 2 "D238: the image as it is.")
(defconstant +sls-attempt-sector+ 9
  "D238: the sector where the UEFI stage notes the checkpoint it resumes without having checked it.  The runtime clears
it once it has checked the bank, or when the system ends properly; a checkpoint still noted there is checked before it is
resumed.")
(defconstant +sls-attempt-magic+ #x31595254534F4A44 "DJOSTRY1, then the CRC-32 of the checkpoint's descriptor.")
(defconstant +sls-image-limit+ +sls-bank-bytes+ "Maximum expanded listener image staged by EFI.")
(defconstant +sls-page-start+ (* 9 1024 1024 1024)
  "The lowest SLS window address of a mapped page, GiB-aligned: its sector (SLS-PAGE-LBA) lies
above bank B's end.  D144 used 1 GiB.")

(defun sls-page-lba (address)
  "First 512-byte sector of the hardware page containing ADDRESS, excluding the anchor."
  (unless (<= +sls-base+ address (1- (+ +sls-base+ +sls-total-bytes+)))
    (error "Outside the SLS arena: ~S" address))
  (ash (+ +sls-superblock-bytes+ (logandc2 (- address +sls-base+) +hw-page-mask+)) -9))

(defun sls-initial-header (bytes)
  "Generation zero for a BYTES-byte whole disk. No saved CPU or commit hash yet."
  (unless (and (<= (+ +sls-superblock-bytes+ +hw-page-bytes+) bytes +sls-total-bytes+)
               (zerop (mod bytes +hw-page-bytes+)))
    (error "Invalid SLS disk capacity: ~S" bytes))
  (let ((header (make-array +sls-superblock-bytes+ :element-type '(unsigned-byte 8) :initial-element 0))
        (pages (ash (- bytes +sls-superblock-bytes+) (- +hw-page-shift+))))
    ;; The proposed ASCII signature is 18 bytes; keep the generation at #x10.
    (replace header (map 'vector #'char-code "DJOS-ORTHOGONAL-") :start1 +sls-sb-magic+)
    (setf (aref header (+ +sls-sb-hash+ 32)) (ldb (byte 8 0) +sls-version-tag+)
          (aref header (+ +sls-sb-hash+ 33)) (ldb (byte 8 8) +sls-version-tag+))
    (dotimes (i 8 header)
      (setf (aref header (+ +sls-sb-pages+ i)) (ldb (byte 8 (* 8 i)) pages)))))
(defconstant +static-size+ (* 16 1024 1024) "The size of static space: 16 MiB.")
;;; Interim static space (BOOT.md 4): the 16 MiB just below the arena.  NIL's cons-shaped words start at
;;; B = base + 16 (a pad word precedes the symbol at B - 8, OBJECT-LAYOUT.md 5); D = B + 7.
(defconstant +static-base+ (- +arena-base+ +static-size+) "The address static space starts at.")
(defconstant +nil-address+ (+ +static-base+ 16)
  "The address of NIL's words that read as a cons, whose car and cdr are NIL.")
(defconstant +nil-descriptor+ (+ +nil-address+ +list-lowtag+) "NIL as a descriptor.")
;;; The symbol T: an ordinary 48-byte symbol object, 16-byte aligned, after NIL's.
(defconstant +t-address+ (+ +static-base+ 64) "The address of the symbol T.")
(defconstant +t-descriptor+ (+ +t-address+ +other-lowtag+) "T as a descriptor.")
(defconstant +immobile-size+ (* 256 1024 1024)
  "The specification's default size of immobile space, 256 MiB (BOOT.md 12); the kernel's is
+IMMOBILE-SPACE-SIZE+.")

;;; D143: each window owns a PML4 slot. The D108 write alias is an offset from RX.
(defconstant +immobile-space-start+ (ash 32 +pml4-shift+)
  "The address of immobile space, where compiled code runs: PML4 slot 32.")
(defconstant +immobile-space-size+ (ash 1 31)
  "The size of immobile space: 2 GiB, so that 32-bit relative calls reach all of it.")
(defconstant +code-alias-base+ (ash 1 +pml4-shift+)
  "What to add to an address in immobile space for its writable alias (D108).")
(defconstant +region-base+ (+ +immobile-space-start+ +immobile-space-size+)
  "The address of the window that memory regions are mapped in, right after immobile space.")
(defconstant +dynamic-space-start+ (ash 64 +pml4-shift+)
  "The address of the garbage-collected heap: PML4 slot 64.")
(defconstant +dynamic-space-size+ (ash 1 37) "The most address space the heap uses: 128 GiB.")
(defconstant +phys-map-base+ (ash 65 +pml4-shift+)
  "The address that physical address 0 is mapped at: PML4 slot 65.")
(defconstant +card-table-base+ (ash 96 +pml4-shift+) "The address of the heap's card table: PML4 slot 96.")
(defconstant +first-object-base+ (+ +card-table-base+ (ash +dynamic-space-size+ (- +card-shift+)))
  "The address of the table of the first object on each card, after the largest card table.")
(defconstant +region-window-bytes+ (- (ash 1 +pml4-shift+) +immobile-space-size+)
  "The size of the memory regions' window: the rest of immobile space's PML4 slot.")
(defconstant +model-window-base+ #x3000000000
  "The address of the model disk's first byte (D241): 192 GiB, above the RAM and devices that PML4 slot 0 identity-maps.")
(defconstant +model-window-bytes+ (- (ash 1 +pml4-shift+) +model-window-base+)
  "The largest model disk: 320 GiB, the rest of PML4 slot 0.")
;;; D85 (STRATEGY.md M11 step 1): the entry area, PML4 slot 511 (canonical #xFFFFFF8000000000), which
;;; every address space will share: the per-CPU blocks and the IDT.  Negative, so it is a fixnum.
(defconstant +entry-area-base+ (- (expt 2 39))
  "The address of the kernel entry area, PML4 slot 511, as a signed number.")

;;; THREADS.md 2-5; OS.md 3.2
(defconstant +thread-block-bytes+ (* 32 1024)
  "The size of a thread's block, which R13 points to: header, TLS cells and values buffer.")
(defconstant +thread-stack-bytes+ (* 4 1024 1024)
  "Control stack of a thread other than thread 0 (THREADS.md 5); thread 0 keeps the kernel's
STACK-BYTES.")

(defconstant +stack-soft-limit-bytes+ (* 256 1024)
  "D115 (OS.md 4.6): a thread's :STACK-LIMIT lies this far above the end of its control stack (its
guard's top).  A compiled function entered with RSP below the limit signals CONTROL-STACK-EXHAUSTED.")

(defconstant +stack-handler-limit-bytes+ (* 32 1024)
  "D115: where :STACK-LIMIT stands while CONTROL-STACK-EXHAUSTED is being handled, above the end of
the stack; above the kernel's reserves (kernel.lisp +INTERRUPT-STACK-RESERVE-BYTES+).  An unwind to a
frame above the soft limit puts it back.")

(defconstant +thread-running+ 1 "THREADS.md 10: runnable or running.")
(defconstant +thread-blocked+ 3
  "THREADS.md 10: waiting until a word changes or a tick count passes (:WAIT-WORD).")
(defconstant +thread-dead+ 5 "THREADS.md 10: finished; its area waits on the free list.")
(defconstant +user-fxsave-bytes+ 512
  "The x87/SSE state, FXSAVE64's image: the start of a save area of +USER-XSAVE-BYTES+.")
(defconstant +xsave-header-offset+ +user-fxsave-bytes+
  "Offset in a save area of XSAVE's 64-byte header, whose first word, XSTATE_BV, has the bit
+XSTATE-AVX+ when the AVX state is not the initial one, all zero.")
(defconstant +avx-state-offset+ 576
  "Offset in a save area of the high halves of YMM0-15, 16 bytes each, as in every CPU's standard format.")
(defconstant +avx-state-bytes+ 256 "The size of the high halves of YMM0-15.")
(defconstant +xstate-avx+ 4 "The AVX state's bit in XCR0, XSTATE_BV and XSAVE's mask.")
(defconstant +xstate-avx-512+ #xE0
  "The bits, as +XSTATE-AVX+, of AVX-512's three components: K0-7, the high halves of ZMM0-15, and ZMM16-31.")
(defconstant +xstate-compact+ #x8000000000000000
  "The bit of an XSAVE header's second word, XCOMP_BV, that says the area has XSAVEC's compact format.")
(defconstant +avx-512-state-offset+ (+ +avx-state-offset+ +avx-state-bytes+)
  "D228: offset in a save area of AVX-512's components, in XSAVEC's compact format, which is the same on
every CPU; in the standard format they are where CPUID says, one after another (:CPU-TABLES-LOAD checks that).")
(defconstant +avx-512-state-bytes+ (+ 64 512 1024) "The size of AVX-512's components, which have no gaps.")
(defconstant +user-xsave-bytes+ (+ +avx-512-state-offset+ +avx-512-state-bytes+)
  "D85, D226, D228: a save area, 64-byte aligned: FXSAVE64's image, then XSAVE's header, the AVX state and
AVX-512's, unused where the CPU has none.  Ring 3's is at the very top of a ring-3 thread's kernel stack, above its user
frame.  Saved at every entry from ring 3 and restored at every exit to it, so Lisp, which keeps no
float in XMM across a preemption, may use the registers in between.")
(defconstant +tcb-pseudo-atomic-depth-offset+ #x100
  "Offset in the thread block of the number of pseudo-atomic sections the thread is in.")
(defconstant +tcb-interrupt-pending-offset+ #x108
  "Offset in the thread block of the flag that an interrupt for the thread waits.")
(defconstant +tcb-interrupt-queue-offset+ #x110
  "Offset in the thread block of the list of functions INTERRUPT-THREAD queued, or NIL.")
(defconstant +tcb-interrupted-state-offset+ #x118
  "Offset in the thread block of the flag that an interrupt ended the thread's last wait.")
(defconstant +thread-header-bytes+ #x180 "The size of the thread block's header; the TLS cells follow it.")


;;; Tagging helpers shared by the compiler, the runtime and the tests.
(defun tag-of (descriptor)
  "The lowtag of DESCRIPTOR."
  (ldb (byte +lowtag-bits+ 0) descriptor))

(defun pointer-descriptor? (descriptor)
  "A descriptor is a pointer iff its low two bits are #b11."
  (= (ldb (byte 2 0) descriptor) #b11))

(defun fixnum-descriptor (n)
  "The descriptor of the fixnum N as an unsigned 64-bit word; an error when N needs more than 63 bits."
  (unless (<= (- (expt 2 62)) n (1- (expt 2 62)))
    (error "~D is not a 63-bit fixnum" n))
  (ldb (byte 64 0) (ash n +fixnum-tag-bits+)))

;;; GC.md 4.2: one byte per arena card; R12 is biased so the barrier is
;;; `shr tmp, 9; mov byte [r12+tmp], 0`.
(defun card-index (address)
  "The number of the card that holds ADDRESS, counted from address 0."
  (ash address (- +card-shift+)))

(defun biased-card-table-base (card-table-address &optional (arena-base +arena-base+))
  "What R12 holds for a card table at CARD-TABLE-ADDRESS: adding an arena address's card index gives its
card."
  (- card-table-address (card-index arena-base)))

;;; ---- Layouts the kernel, the compilers and the runtime share
;;;
;;; Each table is a plist of field names and byte offsets; FOO-OFFSET looks a field up and signals
;;; an error for a name the table lacks.  The kernel builds memory operands from them (kernel.lisp
;;; THREAD-FIELD, CPU-FIELD, INTERRUPT-FIELD, CONSOLE), CLC names its thread-block constants with
;;; them (clc-codegen.lisp), and the runtime reads them at read time, #.(djos-constants:...), so its
;;; code holds the same immediates it would with the numbers written out.

(defun field-offset (table field what)
  "The offset of FIELD in the layout TABLE, a plist; an error naming the table as WHAT when it has no such
field."
  (or (getf table field) (error "No ~A field ~S." what field)))

(defparameter *static-fields*
  '(:gc-state 128                        ; the GC state block, then the generation table (kernel.lisp)
    :snapshot 640                        ; frozen extents, roots, CRCs and page lease (through +191)
    :heap-physical 832 :dynamic-end 840 :metadata-end 848 :heap-faults 856
    :roots 1024                          ; the 18 static root slots, 8 bytes each (*STATIC-ROOTS*)
    :boot-member-count 2040              ; members the kernel linked at boot (COLD.md 6.3)
    :member-table 2048                   ; loaded members: a count, then (object, text) address pairs
    :runtime-load-heap 3264              ; R15 while LOAD-BUNDLE runs for compiled code, else 0
    :image-scratch 3280                  ; twelve words for :IMAGE-SNAPSHOT/:IMAGE-INSTALL
    :boot-symbols 3376                   ; immutable directory of names and thunk-relative offsets
    :export-thunks 3384                  ; the export thunks' address (D58)
    :boot-info 3392                      ; the boot information block (BOOT.md 2)
    :console 4096                        ; the console block (*CONSOLE-FIELDS*)
    :tls-next 8192                       ; the next TLS index to hand out (D45 step 3)
    :tls-lock 8200                       ; the lock over it
    :interrupt-state 12288)              ; the interrupt state block (*INTERRUPT-FIELDS*)
  "Byte offsets from +STATIC-BASE+ of the blocks in static space.")

(defun static-offset (field)
  "The offset from +STATIC-BASE+ of FIELD of *STATIC-FIELDS*."
  (field-offset *static-fields* field "static-space"))

(defun static-address (field)
  "The address in static space of FIELD of *STATIC-FIELDS*."
  (+ +static-base+ (static-offset field)))

(defconstant +gc-unit+ 8
  "Raw offset within :GC-STATE of U, half the nursery's bytes, the unit that sizes every generation.")
(defconstant +gc-count-offset+ 56 "Fixnum collection count within :GC-STATE, saved with the heap.")
(defconstant +static-root-count+ 18 "Root words scanned by the collector.")

;;; FASL.md 11: little-endian LFB1 frame header, then the payload.
(defconstant +lfb-magic+ #x3142464C
  "What an LFB1 frame starts with: its name in ASCII as a little-endian u32.")
(defconstant +lfb-length+ 4 "Offset in the frame header of the payload's length.")
(defconstant +lfb-index+ 8 "Offset in the frame header of the frame's index.")
(defconstant +lfb-crc+ 12 "Offset in the frame header of the payload's CRC-32.")
(defconstant +lfb-header-bytes+ 16 "The size of the frame header; the payload follows it.")

;;; SAVE-RESTORE.md 9: the image prepends four words to the snapshot's
;;; four extent words and static roots. Its member records follow those roots.
(defconstant +snapshot-root-count+ 16
  "Image versions 2 and 3 omit the interrupt and step dispatchers, reinstalled by init hooks.")
(defconstant +snapshot-header-bytes+ (* +word-bytes+ (+ 4 +snapshot-root-count+))
  "The size of a snapshot's header: four extent words and the static roots.")
(defconstant +image-header-bytes+ (+ (* 4 +word-bytes+) +snapshot-header-bytes+)
  "The size of an image's header: four words, then the snapshot's header.")
(defconstant +image-member-bytes+ (* 4 +word-bytes+) "Saved code, size, CRC and relocated code.")
(defconstant +image-in-place-version+ 4
  "D238: a checkpoint's image, whose heap halves and code lie at their own addresses modulo 2 MiB, so that the pages they
are read to can be mapped where they were saved from.  Its frames: header, conses, padding, vectors, padding, code, the
first-object table's words for the vectors, the units, the kernel.")
(defconstant +image-unit-frame+ 3 "The first unit's frame in an image of version 2 or 3.")
(defconstant +image-in-place-code-frame+ 5 "The linked code's frame in an image of version 4.")
(defconstant +image-in-place-unit-frame+ 7 "The first unit's frame in an image of version 4.")
(defconstant +boot-member-bytes+ (* 2 +word-bytes+) "Object and text addresses in :MEMBER-TABLE.")
(defconstant +unit-record-bytes+ (* 4 +word-bytes+) "Code, size, object and length in :UNIT-TABLE.")
(defconstant +initial-unit-table-bytes+ (* 64 1024) "The first record holds count and capacity.")

;;; DATA-DISK.md 6: the disk builders and mounted volumes use the same
;;; directory entries. A long name spans entries of 13 UTF-16 code units.
(defconstant +sector-bytes+ 512 "The size of a disk sector.")
(defconstant +fat-reserved-sectors+ 32 "Default reserved area when formatting a FAT32 volume.")
(defconstant +fat-count+ 2 "Number of FAT copies written by the formatters.")
(defconstant +fat32-minimum-clusters+ 65525 "Below this count a FAT volume is FAT12 or FAT16.")
(defconstant +fat32-mask+ #x0FFFFFFF "Only the low 28 bits of a FAT32 entry belong to the chain.")
(defconstant +fat32-eoc-min+ #x0FFFFFF8 "First value accepted as end-of-chain.")
(defconstant +fat32-eoc+ #x0FFFFFFF "End-of-chain marker written by DJOS.")
(defconstant +fat-dirent-bytes+ 32 "The size of a FAT directory entry.")
(defconstant +fat-name-bytes+ 11
  "Bytes of an 8.3 name in a directory entry, padded with spaces, without the dot.")
(defconstant +fat-attr-offset+ +fat-name-bytes+ "Offset in a directory entry of the attribute byte.")
(defconstant +fat-deleted+ #xE5 "The first name byte of a deleted directory entry.")
(defconstant +lfn-units+ 13 "UTF-16 code units of the name that one long-name entry holds.")
(defconstant +lfn-attr+ #x0F "The attribute byte that marks a long-name entry.")
(defconstant +lfn-checksum-offset+ 13
  "Offset in a long-name entry of the checksum of the short name it belongs to.")

(defparameter *static-roots*
  '(:packages 0 :current-package 1 :gensym-counter 2 :keyword 3 :common-lisp 4 ; an image's roots
    ;; 5-8: free
    :array-layout 9                      ; CLC: the layout of ARRAY-HEADER, for open-coded AREF (D181)
    :runtime-registry 10                 ; CLC: the runtime's package registry
    :runtime-error 11                    ; CLC: the function a runtime error calls
    :unit-table 12                       ; CLC: the units linked (D65)
    :image-start 13                      ; CLC: what a saved image runs first (D65)
    :region-fault 14                     ; the function a page fault in the region window calls (D70)
    :syscall 15                          ; the function a ring-3 thread's entries call (D85)
    :interrupt 16                        ; the function that runs a Lisp thread's interrupts (D135)
    :step 17)                            ; the function a single-stepped thread stops in (D196)
  "The static root slots (GC roots at STATIC-ADDRESS :ROOTS), by name.")

(defun static-root (name)
  "The index of the static root slot NAME."
  (field-offset *static-roots* name "static root"))

(defun static-root-address (name)
  "The address of the static root slot NAME."
  (+ (static-address :roots) (* +word-bytes+ (static-root name))))

(defconstant +cell-width+ 10 "The width in pixels of a cell of the console's text grid, and of its font.")
(defconstant +cell-height+ 20 "The height in pixels of a cell of the console's text grid, and of its font.")
(defconstant +cell-bytes+ (* 2 +cell-height+)
  "The bytes of a cell of the console's font: two a row, bit 7 of the first leftmost.")

(defconstant +uart-line-bytes+ 64 "The size of the console block's field :UART-LINE.")

(defparameter *console-fields*
  '(:flags 0                             ; UART 1, framebuffer 2, keyboard 4, text console 8
    :fb-base 8 :stride 16 :cols 24 :rows 32 :col 40 :row 48 :shadow 56 :width 64 :height 72
    :last-output 112                     ; last byte sent to the UART (for LF -> CRLF)
    :uart-line 256                       ; +UART-LINE-BYTES+ bytes on their way to the UART (D238)
    :runtime 128                         ; EFI_RUNTIME_SERVICES, for ResetSystem
    :foreground 144 :background 152
    :guard 160                           ; the unmapped 2 MiB page below the Lisp stack (or 0)
    :dma-next 168 :dma-limit 176         ; the DMA pool (DATA-DISK.md 10.1): next free byte, end
    :map-extra 184                       ; page attribute bits :MAP-RANGE adds (#x18 = uncached)
    :code-next 192                       ; D108: the lowest byte of code handed out (0 before the first)
    :dma-base 200                        ; D110: the DMA pool's first byte (0 without a pool)
    :pixel-format 208                    ; the GOP mode's PixelFormat: 0 RGBX, 1 BGRX (D82)
    :keymap 216                          ; the keyboard layout: its index in *KEYBOARD-LAYOUTS* (D84)
    ;; the runlight (D83): on (0/1), the pill's top left pixel, the framebuffer's stride and pixel
    ;; format, the state shown (#xFF none), and how often each state 0-4 was painted
    :runlight-on 2048 :runlight-address 2056 :runlight-stride 2064 :runlight-format 2072
    :runlight-state 2080 :runlight-counts 2088)
  "Byte offsets of the console block's fields.  The gaps at 80-104, 120, 136 and 320-1279
held the kernel's line discipline and keyboard state, which the runtime keeps since D97 (streams.lisp).")

(defun console-offset (field)
  "The offset of FIELD in the console block."
  (field-offset *console-fields* field "console"))

(defparameter *keyboard-layouts*
  '((:qwerty                             ; US
     ("1234567890-=" "!@#$%^&*()_+") ("qwertyuiop[]" "QWERTYUIOP{}")
     ("asdfghjkl;'`" "ASDFGHJKL:\"~") ("\\zxcvbnm,./" "|ZXCVBNM<>?"))
    (:lisp-dvorak                        ; US Dvorak with the parentheses unshifted (D84): ( ) and
                                         ; [ ] on the keys right of L (Dvorak's / = and ? +), / = and
                                         ; ? + on the top row's last two (its [ ] and { }), { } on
                                         ; shift-9 and shift-0 (its ( ))
     ("1234567890/=" "!@#$%^&*{}?+") ("',.pyfgcrl()" "\"<>PYFGCRL[]")
     ("aoeuidhtns-`" "AOEUIDHTNS_~") ("\\;qjkxbmwvz" "|:QJKXBMWVZ")))
  "Keyboard layouts: for each, the characters of the four rows of keys (scan codes #x02, #x10, #x1E
and #x2B on), unshifted and shifted.  The runtime's console input (streams.lisp) carries all of
them; the console field :KEYMAP selects one (its index here), which the kernel sets at boot.")

(defun keymap-bytes (shifted &optional (layout :qwerty))
  "The 128-byte table, as a list, from a scan-code set 1 make code to a character (0 = none) in
LAYOUT, unshifted or SHIFTED."
  (let ((table (make-array 128 :initial-element 0)))
    (setf (aref table #x01) 27 (aref table #x0E) 8 (aref table #x0F) 9 (aref table #x1C) 13
          (aref table #x37) (char-code #\*) (aref table #x39) 32)
    (mapc (lambda (start row)            ; row = (normal shifted)
            (let ((keys (if shifted (second row) (first row))))
              (dotimes (i (length keys))
                (setf (aref table (+ start i)) (char-code (aref keys i))))))
          '(#x02 #x10 #x1E #x2B)
          (rest (assoc layout *keyboard-layouts*)))
    (coerce table 'list)))

(defun keymap-octets ()
  "Every layout's unshifted then shifted KEYMAP-BYTES, in the order of *KEYBOARD-LAYOUTS*: 256 bytes
per layout."
  (mapcan (lambda (layout) (append (keymap-bytes nil (first layout)) (keymap-bytes t (first layout))))
          *keyboard-layouts*))

(defparameter *interrupt-fields*
  '(:ticks 0                             ; timer interrupts taken
    :lapic-mode 8                        ; 0 no local APIC, 1 xAPIC (MMIO), 2 x2APIC (MSRs)
    :lapic-base 16                       ; xAPIC register window (physical = virtual, uncached)
    :lapic-per-ms 24                     ; local APIC timer counts per millisecond (divide by 1)
    :tsc-per-ms 32                       ; time-stamp counts per millisecond, or 0 if unknown
    :unexpected 40                       ; interrupts taken on a vector nothing handles
    :last-vector 48                      ; the last such vector
    :enabled 56                          ; 1 once the timer runs and RFLAGS.IF is set
    :source 64                           ; calibration: 0 none (guessed), 1 PIT, 2 Hyper-V MSRs
    ;; the scheduler (D45 steps 4-5; OS.md 6)
    :scheduler 72                        ; 1 once the scheduler runs (GS = the CPU's block)
    :thread-zero 80                      ; thread 0's block
    :thread-count 88                     ; threads in the ring
    :heap-next 96                        ; boot heap for thread areas (R15 stays thread 0's)
    :heap-limit 104                      ; end of the boot heap's region (at most static space)
    :free-areas 112                      ; blocks of dead threads, linked through word 0
    :next-thread-id 120
    :switches 128                        ; context switches so far
    ;; SMP (D45 step 5; OS.md 3, 7, 8)
    :kernel-lock 136                     ; the per-CPU block holding the kernel lock, or 0
    :kernel-lock-depth 144               ; its nesting depth
    :kernel-lock-flags 152               ; the holder's RFLAGS from before it took the lock
    :sched-lock 160                      ; raw spinlock over the ring and each thread's CPU
    :stop-requested 168                  ; 1 while a collection stops the world
    :cpus-online 176
    :cpu-next 184                        ; per-CPU blocks handed out (the BSP's is 0)
    :cpu-base 192                        ; the per-CPU blocks, +MAX-CPUS+ of +CPU-BLOCK-BYTES+ (D85: in the entry area)
    :idtr 200                            ; the BSP's IDTR (10 bytes), for the APs
    :klock-waiters 212                   ; D190: CPUs waiting for the kernel lock (32 bits)
    :gdtr 216                            ; the BSP's GDTR (10 bytes)
    :avx 228                             ; D226: the components beyond SSE that save areas hold (32 bits):
                                         ; 0, +XSTATE-AVX+, or with +XSTATE-AVX-512+ too (D228)
    :card-base 232                       ; R12 (the biased card table), for the APs
    :trampoline 240                      ; the AP start-up page below 1 MiB, or 0
    ;; device interrupts (D47; OS.md 4.1, HAL.md 6.4)
    :next-vector 248                     ; the next device vector to hand out
    ;; TLB (D64): bumped by each unmap; a CPU behind it flushes before it switches to a thread
    :tlb-generation 256
    ;; memory regions (D70; OS.md 9.1)
    :region-frames 264                   ; frames of the pool mapped by regions now
    :frame-next 272                      ; the frame pool's current 2 MiB chunk: next frame
    :frame-limit 280                     ; and its end
    :free-frames 288                     ; frames given back by unmaps, linked through word 0
    :nx 296                              ; 1 when EFER.NXE is on, so a PTE may carry XD
    :tlb-shootdowns 304                  ; synchronous shootdowns (TLB-SHOOTDOWN) so far
    :frames-used 312                     ; frames of the pool handed out and not given back (D86)
    :frame-counts 320                    ; D89: a 32-bit reference count per frame of the pool, or 0
    :frame-counts-base 328               ; the first frame address it covers
    ;; D90: conventional memory above 4 GiB, identity-mapped like 0-4 GiB, for the frame pool
    :high-count 336                      ; regions recorded (at most +HIGH-REGIONS+)
    :high-regions 344                    ; 32 bytes each: start, end (2 MiB-aligned), the counts
                                         ; table at its start (0 until made), the next 2 MiB chunk
    ;; D98: level-triggered lines
    :io-apic-lock 600                    ; raw spinlock over the I/O APICs' register select windows
    :io-apics 608                        ; 8 words: the mapped register windows of the I/O APICs
                                         ; level routes name (an index here), 0 when unused
    ;; D117: the kernel lock's use, counted under it (outermost acquisitions only)
    :klock-acquired 672                  ; acquisitions
    :klock-contended 680                 ; acquisitions that waited for another CPU
    :klock-wait-cycles 688               ; TSC cycles those waits took, all CPUs together
    :klock-wait-gc-cycles 696            ; the part of them taken by waits a collection ran in
    :klock-held-cycles 704               ; TSC cycles it was held, outermost acquisition to release
    :klock-taken-at 712                  ; the TSC when the holder took it
    :tlb-shootdown-cycles 720            ; TSC cycles TLB-SHOOTDOWN took (under the kernel lock)
    :sls-start 736 :sls-end 744          ; vacant arena interval reserved for SLS faults, else zero
    :boot-stamps 752                     ; quarter-TSC samples, up to KLOCK-TURN
    :klock-turn 1016                     ; D190: the per-CPU block the kernel lock was released to, or 0
    :heap-low 728)                       ; 1 while a heap-low signal (HEAP-EXHAUSTED) has been raised and
                                         ; the old generation has not yet ended under its trigger
  "Byte offsets of the interrupt state block's fields.")

(defun interrupt-offset (field)
  "The offset of FIELD in the interrupt state block."
  (field-offset *interrupt-fields* field "interrupt"))

(defparameter *boot-phases*
  '(:entry :firmware-setup :find-file-image :find-checkpoint :check-checkpoint
    :read-checkpoint :stage-initrd :exit-boot-services :boot-info :bundle-crc :memory-and-tables :kernel-startup :genesis
    :check-bundle :initrd-modules :find-boot-volume :volume-modules
    :check-image-frames :relink-units :install-heap :reset-boot-state
    :listener-start :hypervisor :vmbus :console :mount-disks :mount-stores :quicklisp :listener-ready :restore-stack)
  "Ordered boot milestones. Zero samples denote skipped stages. The first eight start on the EFI stack.")

(defun boot-stamp-address (phase)
  "Address of PHASE's per-boot sample outside the restored heap."
  (let ((offset (+ (interrupt-offset :boot-stamps) (* 8 (position phase *boot-phases*)))))
    (unless (< offset (interrupt-offset :klock-turn)) (error "Boot timestamps overlap the next field"))
    (+ (static-address :interrupt-state) offset)))

(defconstant +device-vector-start+ 48
  "The first device vector (OS.md 4.1).  #x30 itself is Hyper-V's SINT2 (system.lisp),
which is counted like a device's but never handed out.")
(defconstant +device-vector-end+ 240 "Device vectors are below this (OS.md 4.1).")

(defconstant +user-limit+ #x800000000000
  "The end of ring 3's addresses: the lower half's canonical limit (D85).")
(defconstant +pte-copy-on-write+ #x800
  "Software bit 11 of a ring-3 page-table entry (D89): the frame is shared with another address
space, so the entry is read-only until %USER-UNSHARE gives the page a frame of its own.")
(defconstant +pte-owned+ #x200
  "Software bit 9 of a region page's entry (D70): its frame came from the frame pool and goes back to
it when the page is unmapped.")
(defconstant +pte-region+ #x400
  "Software bit 10 of a region page's entry (D70): a region maps the page, present or not.")
(defconstant +pte-device+ #x400
  "Software bit 10 of a ring-3 page-table entry (D133): the page is device memory (the framebuffer
mapped through /dev/fb0), not a frame of the pool, so unmapping, freeing and forking never count it.")
(defconstant +pte-frame-mask+ #x000FFFFFFFFFF000 "The frame address bits of a page-table entry.")

(defconstant +device-counters-offset+ 1024
  "Offset in the interrupt state block of the 256 event counters, one 8-byte word per vector (D47):
the raw handler of a device vector adds 1 to the low 32 bits of its word.  The high 32 bits are the
vector's level route (D98), 0 for an edge-triggered source: bit 31 set, bits 24-26 the I/O APIC's
index in interrupt field :IO-APICS, bits 16-23 its pin, bit 13 the polarity (1 active low, as in a
redirection entry).  The raw handler masks such a pin before it acknowledges the vector; the driver
unmasks it once it has quieted its device.")

(defparameter *cpu-fields*
  '(:self #x00 :cpu-id #x08 :apic-id #x10 :current-thread #x18 :idle-thread #x20
    :online #x58 :slice #x60 :parked #x70 :tlb-generation #x78
    :kernel-cr3 #x80 :entry-top #x88 :entry-scratch #x90 :user-cr3 #x98 :exit-rsp #xA0
    :alias-delta #xA8 :pcid-on #xB0 :pcid-next #xB8 :klock-waiting #xC0 :pcid-slots #x200
    :gdt #x100 :gdtr #x140 :tss #x180 :idle-block #x400 :exit-stack #x1000
    :idle-stack #x5000 :ist-stack #x9000)
  "Byte offsets in a per-CPU block (OS.md 3.2); GS holds the running CPU's.  :CURRENT-THREAD is the
thread block in R13 on this CPU, :IDLE-THREAD the block (at :IDLE-BLOCK) of the thread that halts
when nothing else can run, :SLICE the ticks left of the running thread's slice, :PARKED 1 while
its thread waits for another CPU's collection.  The stacks grow down from the offsets given.  D85
(entry and exit at CPL 3): :KERNEL-CR3 the kernel's CR3, :ENTRY-TOP the top of this CPU's entry
stack (TSS.RSP0), :ENTRY-SCRATCH a word the entry code saves a register in, :USER-CR3 and :EXIT-RSP
what the exit to ring 3 loads, :ALIAS-DELTA what is added to a kernel-text address to give its
alias in the entry area.  D90: :PCID-ON 1 when CR4.PCIDE is on, :PCID-SLOTS 8 slots of 16 bytes
(a PML4, then the TLB generation when its PCID, the slot's number plus 1, was last flushed),
:PCID-NEXT the slot taken last.  D190: :KLOCK-WAITING 1 while this CPU waits for the kernel lock.")

(defun cpu-offset (field)
  "The offset of FIELD in a CPU's block."
  (field-offset *cpu-fields* field "per-CPU"))

(defconstant +cpu-block-bytes+ #x9000
  "A per-CPU block (OS.md 3.2): its fields, GDT, TSS, idle thread block and a small stack for an
exiting thread in the first 4 KiB, then the idle thread's 16 KiB stack (top at #x5000) and the
16 KiB IST stack (top at #x9000).")

(defparameter *thread-fields*
  `(:cons-free #x00 :cons-end #x08 :boxed-free #x10 :boxed-end #x18 :unboxed-free #x20 :unboxed-end #x28
    :preemption-pending #x30 :binding-sp #x38 :self #x40 :lisp-thread #x48 :catch-block #x50 :unwind-block #x58
    :wake #x60 :signal #x64 :foreign-sp #x68 :fault #x78 :kill #x7C :cons-start #x80 :fault-code #x88 :fault-address #x90 :stack-limit #x98
    :control-stack-high #xA0 :control-stack-guard #xA8 :cr3 #xB0 :fs-base #xB8 :cpu #xC0
    :wait-address #xC8 :wait-value #xD0 :wait-deadline #xD8 :saved-context #xE0 :thread-id #xE8 :state #xEC :runlight #x70
    :next-thread #xF0 :prev-thread #xF8
    :pseudo-atomic-depth ,+tcb-pseudo-atomic-depth-offset+
    :interrupt-pending ,+tcb-interrupt-pending-offset+
    :interrupt-queue ,+tcb-interrupt-queue-offset+
    :interrupted-state ,+tcb-interrupted-state-offset+
    :interrupt-mask #x120 :interrupt-rip #x128
    :step-state #x130 :step-return #x138 :step-frame #x140 :step-last-rip #x148 :step-last-rsp #x150
    :step-rip #x158 :step-skip #x160 :step-called #x168 :step-trampoline #x170)
  "Byte offsets of the thread block's header fields (THREADS.md 3).  R13 holds the running thread's
block.  The kernel and the compilers use :CONS-FREE/:CONS-END (the cons region; the nursery's cons
half for thread 0), :SELF and :LISP-THREAD; CLC also keeps its unwind chain in :CATCH-BLOCK and its
binding chain in :BINDING-SP, and its values buffer at +VALUES-OFFSET+ (D45).  :CR3 is 0 for a
Lisp thread and the PML4 of a ring-3 thread's address space (D85), whose FS base is :FS-BASE.
A ring-3 thread's last exception is in :FAULT (its vector, a 32-bit word), :FAULT-CODE (the error
code) and :FAULT-ADDRESS (CR2); :KILL (32 bits), once not 0, ends it at its next return to ring 3
(D86).  :SIGNAL (32 bits), once not 0, sends its next return to ring 3 to the system-call function
instead, to deliver a signal; :WAKE (32 bits) is the word its waits in Lisp block on (D87).  :STACK-LIMIT (D115) is the
lowest RSP a compiled function may be entered with (0: no limit): +STACK-SOFT-LIMIT-BYTES+ above the
stack's end, +STACK-HANDLER-LIMIT-BYTES+ while CONTROL-STACK-EXHAUSTED is handled.  :FOREIGN-SP
(D120, WINDRV.md 4.4) is not 0 while the thread runs a Windows driver on its alien stack: the Lisp
RSP it left, where a collection scans its stack from.  :INTERRUPT-PENDING (D135) is 1 while a function posted
by INTERRUPT-THREAD waits for the thread; :INTERRUPT-MASK (32 bits) counts the reasons not to run it
now (WITHOUT-INTERRUPTS, a running interrupt); :INTERRUPT-RIP is the RIP a diverted thread was
interrupted at, which :INTERRUPT-ENTRY pushes (the interrupted stack's top cannot take it while the
interrupt frame, aligned down, may be right below it).  The :STEP fields are single stepping's (D196,
kernel-interrupts.lisp STEP-ROUTINES): :STEP-STATE is 0 when the thread is not stepped, 1 to run calls
without stopping, 2 to stop in the function called; :STEP-RETURN is the return address a call that runs
without stopping goes back to by way of :STEP-RETURN's kernel routine, whose address is then in
:STEP-TRAMPOLINE, and :STEP-FRAME its caller's RBP; :STEP-LAST-RIP and -RSP are from before the last
instruction; :STEP-RIP is where a stopped thread resumes, and :STEP-SKIP says that the instruction
there has not run yet; :STEP-CALLED is 1 if a call led to where the thread stops.")

(defun thread-offset (field)
  "The offset of FIELD in a thread's block."
  (field-offset *thread-fields* field "thread"))

(defconstant +values-offset+ #x7800
  "Offset of CLC's values buffer (256 words) in the thread block: the top 2 KiB of the TLS area.")

(defconstant +tls-start+ +thread-header-bytes+ "The TLS area's first cell (THREADS.md 4).")
(defconstant +values-slots+ 256 "Words in the values buffer.")

(defconstant +raw-double-location+ #x40000000
  "Bit of a DBG1 location: the word it designates is an unboxed double-float, its IEEE bits inverted (D217).")
(defconstant +caller-word-location+ #x20000000
  "Bit of a DBG1 location: slot N is numbered -N-1, below zero, a word the caller pushed: an argument left there (D234).")
(defconstant +tls-slots+ (/ (- +values-offset+ +tls-start+) 8) "TLS cells: 3792.")

(defparameter *unwind-fields*
  '(:previous 0 :tag 8 :frame 16 :bindings 24 :resume 32 :kind 40 :mask 44)
  "CLC exit record. The last word packs the tagged kind and the raw interrupt mask.")
(defconstant +unwind-words+ 6 "Words in a CLC exit record (*UNWIND-FIELDS*).")
(defconstant +unwind-bytes+ (* +unwind-words+ +word-bytes+) "The size of a CLC exit record.")

(defun unwind-offset (field)
  "Byte offset from the base of a CLC exit record."
  (field-offset *unwind-fields* field "unwind"))

(defun unwind-kind (kind)
  "The tagged fixnum stored in the low dword, not the ordinal."
  (ash (ecase kind (:catch 0) (:lexical 1) (:protect 2)) +fixnum-tag-bits+))

(defparameter *frame-fields*
  '(:rax 0 :rcx 8 :rdx 16 :rbx 24
    :rsp-slot 32                         ; 0: the interrupted RSP is the CPU's, at :RSP
    :rbp 40 :rsi 48 :rdi 56 :r8 64 :r9 72 :r10 80 :r11 88 :r12 96 :r13 104 :r14 112 :r15 120
    :vector 128                          ; the vector; for a ring-3 thread's entry to Lisp its kind:
                                         ; 0 a system call, #x100 an exception, #x101 a signal
    :rip 136 :cs 144 :rflags 152 :rsp 160 :ss 168) ; the CPU's interrupt frame
  "Byte offsets in the frame :IRQ-COMMON builds on an interrupt (and :ISR-COMMON on an exception,
and :SYSCALL-ENTRY on a system call, in the same shape): the registers as THREADS.md 9's context
record has them, the vector, then the CPU's frame.  A ring-3 thread's entry leaves it at the top of
its kernel stack (+FRAME-BYTES+), and the runtime's system-call function reads and
sets it (processes.lisp %FRAME-WORD).")

(defconstant +frame-bytes+ 176 "The size of a frame laid out as *FRAME-FIELDS*.")

(defconstant +user-area-bytes+ (+ +frame-bytes+ +user-xsave-bytes+)
  "D85: the top of a ring-3 thread's kernel stack that holds ring 3's state (the save area, then
below it the user frame), which no collection scans.")

(defun frame-offset (field)
  "The offset of FIELD in the frame the system call entry saves."
  (field-offset *frame-fields* field "frame"))

;;; What a ring-3 thread's entry to the runtime's system-call function (static root :SYSCALL) has
;;; in its frame's :VECTOR slot (D85-D87; processes.lisp %SYSCALL)
(defconstant +frame-system-call+ 0 "A SYSCALL instruction.")
(defconstant +frame-exception+ #x100 "An exception in ring 3; its vector is in the thread block (D86).")
(defconstant +frame-signal+ #x101 "A signal to deliver before the thread returns to ring 3 (D87).")
(defconstant +frame-sigreturn+ #x102 "Set by rt_sigreturn: the kernel keeps RAX as restored (D87).")
