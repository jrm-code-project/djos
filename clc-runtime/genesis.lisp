;;; -*- mode: lisp; -*-
;;; Genesis: the cold loader of the split runtime (COLD.md 6.9, DECISIONS.md D43).
;;;
;;; A genesis boot links only the first part of the runtime into the kernel (the genesis unit:
;;; boot.lisp, the primitives' functions and this file); every later runtime file is a warm module,
;;; a native FASL in the initrd that the UEFI stage staged from the boot volume.  %GENESIS-LOAD
;;; walks the initrd and links and runs each .fasl file in initrd order, which the host builder
;;; makes the runtime's load order (lists ... packages ... reader ... eval ... system, then the
;;; macros, then whatever follows, such as the compiler).
;;;
;;; When the staged bundle is an image instead (D65, SAVE-RESTORE.md 9), %GENESIS-RESTORE relinks
;;; the code of its units, installs its heap and calls its startup function: no module is loaded.
;;;
;;; Nothing here may use a function a warm module defines, and nothing here conses: the code runs
;;; on primitives and boot.lisp alone, reads the staged bytes where they lie, and keeps its tables
;;; (the per-unit name cache, the list of loaded modules, the unit table) in the DMA pool.  Any
;;; failure prints "DJOS: genesis: <message>" and halts.

(in-package "DJOS-SYSTEM")

(defun genesis-fail (message)
  "Print MESSAGE with the genesis diagnostic prefix and halt the processor."
  (bootstrap-write-string "DJOS: genesis: ")
  (bootstrap-write-string message)
  (bootstrap-write-char #\Newline)
  (%halt))

(defun genesis-no-room (header)
  "Halt because generation 3 cannot take the image whose frame 0 payload is at HEADER: print, in bytes, what each
half holds already, what the image adds to it and the unit U; a half may hold 3.5U (D207)."
  (let* ((state #.(djos-constants:static-address :gc-state))
         (entry (%fx+ state #.(+ 128 (* 3 64))))
         (start (%genesis-word entry))
         (middle (%fx+ start (%fx-ash (%genesis-word (%fx+ entry 8)) -1))))
    (bootstrap-write-string "DJOS: genesis: conses ")
    (write-fixnum (%fx- (%genesis-word (%fx+ entry 16)) start))
    (bootstrap-write-string " + ")
    (write-fixnum (%genesis-word (%fx+ header 40)))
    (bootstrap-write-string ", vectors ")
    (write-fixnum (%fx- (%genesis-word (%fx+ entry 24)) middle))
    (bootstrap-write-string " + ")
    (write-fixnum (%genesis-word (%fx+ header 56)))
    (bootstrap-write-string ", U ")
    (write-fixnum (%genesis-word (%fx+ state #.djos-constants:+gc-unit+)))
    (bootstrap-write-char #\Newline)
    (genesis-fail "generation 3 has no room for the image; the machine needs more memory")))

(defun %genesis-u16 (address)
  "Read an unsigned little-endian 16-bit field at ADDRESS."
  (%fx+ (%mem-ref8 address) (%fx-ash (%mem-ref8 (%fx+ address 1)) 8)))

(defun %genesis-word (address)
  "Read a little-endian machine word at ADDRESS whose value fits a fixnum."
  (%fx+ (%mem-ref32 address) (%fx-ash (%mem-ref32 (%fx+ address 4)) 32)))

(defun %genesis-set-word (address value)
  "Store VALUE as two little-endian 32-bit halves at ADDRESS."
  (%mem-set32 address (logand value #xFFFFFFFF))
  (%mem-set32 (%fx+ address 4) (%fx-ash value -32)))

(defun %genesis-allocate (bytes)
  "Reserve BYTES in the DMA pool and return the address, halting on exhaustion."
  (let ((address (%dma-allocate bytes)))
    (if (%fx= address 0) (genesis-fail "the DMA pool is exhausted") address)))

(defun %genesis-code-allocate (bytes)
  "Reserve executable code space and return its execution address, not its writable alias."
  ;; D108: code memory, executed where it is and written at its address plus +CODE-ALIAS-BASE+
  (let ((address (%code-allocate bytes)))
    (if (%fx= address 0) (genesis-fail "the DMA pool has no room for code") address)))

(defun %genesis-bytes= (address string)
  "Test whether the bytes at ADDRESS match STRING exactly over the length of STRING."
  (let ((n (%string-length string)) (i 0) (same t))
    (tagbody
     next
       (if (if same (%fx< i n) nil)
           (progn (if (%fx= (%mem-ref8 (%fx+ address i)) (char-code (schar string i))) nil (setq same nil))
                  (setq i (%fx+ i 1))
                  (go next))))
    same))

(defun %genesis-write-bytes (address count)
  "Emit COUNT bytes starting at ADDRESS without constructing a Lisp string."
  (let ((i 0))
    (tagbody
     next
       (if (%fx< i count)
           (progn (bootstrap-write-char (code-char (%mem-ref8 (%fx+ address i)))) (setq i (%fx+ i 1)) (go next))))))

;;; ---- the unit table (D65): every unit linked into the DMA pool, in link order, so that an image
;;; can link their code again wherever the pool is.  A DMA block whose address static root slot 12
;;; holds (a fixnum; 0 before the first unit): word 0 the count, word 1 the capacity, then from +32
;;; 32 bytes per unit: its code's address and size, and the address and length of its COFF object,
;;; which stays in memory (in the initrd, in the staged image, or copied into the DMA pool).

(defun unit-table-growth (table)
  "DMA bytes needed before the next append, shared with the warm linker's capacity check."
  (if (%fx= table 0)
      #.djos-constants:+initial-unit-table-bytes+
      (let ((capacity (%genesis-word (%fx+ table 8))))
        (if (%fx< (%genesis-word table) capacity)
            0
            (%fx* #.(* 2 djos-constants:+unit-record-bytes+) (%fx+ capacity 1))))))

(defun genesis-record-unit (code size object length)
  "Append the code and COFF ranges to the unit table for subsequent image saves."
  (let ((table (%static-ref #.(djos-constants:static-root :unit-table))))
    (if (%fx= table 0)
        (progn (setq table (%genesis-allocate (unit-table-growth table)))
               (%genesis-set-word (%fx+ table 8) #.(1- (/ djos-constants:+initial-unit-table-bytes+ djos-constants:+unit-record-bytes+)))
               (%static-set #.(djos-constants:static-root :unit-table) table)))
    (let ((count (%genesis-word table)))
      (if (%fx< count (%genesis-word (%fx+ table 8)))
          nil
          ;; full: one twice the size, the entries copied
          (let* ((capacity (%genesis-word (%fx+ table 8)))
                 (bigger (%genesis-allocate (unit-table-growth table)))
                 (i 0)
                 (n (%fx+ #.djos-constants:+unit-record-bytes+ (%fx* #.djos-constants:+unit-record-bytes+ count))))
            (tagbody
             copy
               (if (%fx< i n)
                   (progn (%mem-set32 (%fx+ bigger i) (%mem-ref32 (%fx+ table i))) (setq i (%fx+ i 4)) (go copy))))
            (%genesis-set-word (%fx+ bigger 8) (%fx+ (%fx* 2 capacity) 1))
            (%static-set #.(djos-constants:static-root :unit-table) bigger)
            (setq table bigger)))
      (let ((entry (%fx+ table (%fx+ #.djos-constants:+unit-record-bytes+ (%fx* #.djos-constants:+unit-record-bytes+ count)))))
        (%genesis-set-word entry code)
        (%genesis-set-word (%fx+ entry 8) size)
        (%genesis-set-word (%fx+ entry 16) object)
        (%genesis-set-word (%fx+ entry 24) length)
        (%genesis-set-word table (%fx+ count 1))
        code))))

;;; ---- linking one CLC unit (the one-section COFF object of COMPILE-UNIT-TO-LAP)

(defun boot-name=? (left right)
  "Compare two NUL-terminated names without allocating, even before warm load."
  (let ((byte (%mem-ref8 left)))
    (if (%fx= byte (%mem-ref8 right))
        (if (%fx= byte 0) t (boot-name=? (%fx+ left 1) (%fx+ right 1)))
        nil)))

(defun %boot-symbol-address (name entry)
  "Search the builder's directory: record size, thunk-relative offset, name and NUL."
  (let ((size (%mem-ref32 entry)))
    (if (%fx= size 0) 0
        (if (boot-name=? name (%fx+ entry 8))
            (%fx+ (%genesis-word #.(djos-constants:static-address :export-thunks))
                  (%mem-ref32 (%fx+ entry 4)))
            (%boot-symbol-address name (%fx+ entry size))))))

(defun genesis-resolve-name (name)
  "Address of the named kernel export or boot member definition, or zero."
  (%boot-symbol-address name (%genesis-word #.(djos-constants:static-address :boot-symbols))))

(defun genesis-resolve (symbol strings scratch)
  "Resolve an undefined COFF symbol against kernel and genesis names, using SCRATCH for short names."
  ;; the address of the undefined COFF symbol at SYMBOL: a kernel export or a function of the
  ;; genesis unit.  A long name is NUL-terminated in the string table already; a short one (at most
  ;; 8 bytes in the symbol record) is copied to SCRATCH first.
  (let ((name (if (%fx= (%mem-ref32 symbol) 0)
                  (%fx+ strings (%mem-ref32 (%fx+ symbol 4)))
                  (let ((i 0))
                    (tagbody
                     next
                       (if (%fx< i 8)
                           (progn (%mem-set8 (%fx+ scratch i) (%mem-ref8 (%fx+ symbol i))) (setq i (%fx+ i 1)) (go next))))
                    (%mem-set8 (%fx+ scratch 8) 0)
                    scratch))))
    (let ((address (genesis-resolve-name name)))
      (if (%fx= address 0)
          (progn (bootstrap-write-string "DJOS: genesis: unresolved symbol ")
                 (%genesis-write-bytes name (let ((n 0))
                                              (tagbody
                                               next
                                                 (if (%fx= (%mem-ref8 (%fx+ name n)) 0) nil (progn (setq n (%fx+ n 1)) (go next))))
                                              n))
                 (bootstrap-write-char #\Newline)
                 (%halt))
          address))))

(defun %genesis-link-unit (start length scratch)
  "Copy and relocate one COFF unit, record it for image saves and return its entry address."
  ;; links the COFF object at START, LENGTH bytes long: copies its code to code memory of the DMA pool
  ;; (through its writable alias, D108), applies its REL32 relocations, records it in the unit table
  ;; and returns the address of its entry (its first external symbol)
  (if (%fx= (%genesis-u16 start) #x8664) nil (genesis-fail "a module member is not an x86-64 COFF object"))
  (if (%fx= (%genesis-u16 (%fx+ start 2)) 1) nil (genesis-fail "a module member has more than one section"))
  (let* ((symbols (%fx+ start (%mem-ref32 (%fx+ start 8))))
         (symbol-count (%mem-ref32 (%fx+ start 12)))
         (strings (%fx+ symbols (%fx* 18 symbol-count)))
         (section (%fx+ start 20))
         (size (%mem-ref32 (%fx+ section 16)))
         (raw (%fx+ start (%mem-ref32 (%fx+ section 20))))
         (relocations (%fx+ start (%mem-ref32 (%fx+ section 24))))
         (relocation-count (%genesis-u16 (%fx+ section 32)))
         (code (%genesis-code-allocate (%fx+ size 16)))
         (alias #.djos-constants:+code-alias-base+)
         ;; the resolved address of each undefined symbol, by symbol index; 0 until looked up
         (cache (%genesis-allocate (%fx* 8 (%fx+ symbol-count 1))))
         (i 0)
         (entry 0))
    ;; the code, four bytes at a time (the block has 16 bytes to spare)
    (tagbody
     copy
       (if (%fx< i size)
           (progn (%mem-set32 (%fx+ alias (%fx+ code i)) (%mem-ref32 (%fx+ raw i))) (setq i (%fx+ i 4)) (go copy))))
    (setq i 0)
    (tagbody
     relocate
       (if (%fx< i relocation-count)
           (let* ((r (%fx+ relocations (%fx* 10 i)))
                  (place (%fx+ code (%mem-ref32 r)))
                  (index (%mem-ref32 (%fx+ r 4)))
                  (symbol (%fx+ symbols (%fx* 18 index)))
                  (target (if (%fx= (%genesis-u16 (%fx+ symbol 12)) 0)
                              (let ((cached (%genesis-word (%fx+ cache (%fx* 8 index)))))
                                (if (%fx= cached 0)
                                    (let ((address (genesis-resolve symbol strings scratch)))
                                      (%mem-set32 (%fx+ cache (%fx* 8 index)) (logand address #xFFFFFFFF))
                                      (%mem-set32 (%fx+ cache (%fx+ (%fx* 8 index) 4)) (%fx-ash address -32))
                                      address)
                                    cached))
                              (%fx+ code (%mem-ref32 (%fx+ symbol 8)))))
                  (addend (let ((a (%mem-ref32 place))) (if (%fx< a #x80000000) a (%fx- a #x100000000))))
                  (value (%fx+ addend (%fx- target (%fx+ place 4)))))
             (if (%fx= (%genesis-u16 (%fx+ r 8)) 4) nil (genesis-fail "unsupported relocation type"))
             (if (if (%fx< value #x80000000) (%fx< (%fx- 0 #x80000001) value) nil)
                 nil
                 (genesis-fail "relocation out of range"))
             (%mem-set32 (%fx+ alias place) (logand value #xFFFFFFFF))
             (setq i (%fx+ i 1))
             (go relocate))))
    (setq i 0)
    (tagbody
     find
       (if (if (%fx= entry 0) (%fx< i symbol-count) nil)
           (let ((symbol (%fx+ symbols (%fx* 18 i))))
             (if (if (%fx= (%genesis-u16 (%fx+ symbol 12)) 1) (%fx= (%mem-ref8 (%fx+ symbol 16)) 2) nil)
                 (setq entry (%fx+ code (%mem-ref32 (%fx+ symbol 8)))))
             (setq i (%fx+ i 1))
             (go find))))
    (if (%fx= entry 0) (genesis-fail "a module member defines no external symbol"))
    (genesis-record-unit code size start length)
    entry))

(defun genesis-load-module (data length scratch)
  "Link and run the LFB1 members in the LENGTH bytes starting at DATA, in file order."
  (let ((p data) (end (%fx+ data length)) (index 0))
    (tagbody
     member
       (if (%fx< p end)
           (let ((size (%mem-ref32 (%fx+ p #.djos-constants:+lfb-length+))))
             (if (%fx= (%mem-ref32 p) #.djos-constants:+lfb-magic+) nil (genesis-fail "a module has a bad frame"))
             (if (%fx< end (%fx+ (%fx+ p #.djos-constants:+lfb-header-bytes+) size)) (genesis-fail "a module member is truncated"))
             (if (%fx= (%mem-ref32 (%fx+ p #.djos-constants:+lfb-index+)) index) nil (genesis-fail "a module's members are out of order"))
             (if (%fx= (%kernel-crc32 (%fx+ p #.djos-constants:+lfb-header-bytes+) size)
                       (%mem-ref32 (%fx+ p #.djos-constants:+lfb-crc+)))
                 nil
                 (genesis-fail "a module member fails its CRC-32"))
             (%call-unit-entry (%genesis-link-unit (%fx+ p #.djos-constants:+lfb-header-bytes+) size scratch))
             (setq p (%fx+ (%fx+ p #.djos-constants:+lfb-header-bytes+) size) index (%fx+ index 1))
             (go member))))
    index))

;;; ---- the initrd ("DJOSINRD", u32 version, u32 file count, then per file u32 name length, u32 data
;;; length, the name, the data, zeros to a multiple of 8 bytes) described by the boot information
;;; block (+16 base, +24 length, +32 CRC-32, +40 flags)

(defun genesis-fasl-name? (name length)
  "Test the last five bytes of a length-delimited filename for the lowercase .fasl suffix."
  (if (%fx< length 5) nil (%genesis-bytes= (%fx+ name (%fx- length 5)) ".fasl")))

(defun %genesis-load ()
  "Loads every .fasl file of the staged initrd, in order.  Records the data address of each in a
DMA table, word 0 the count, whose address is the value of *GENESIS-MODULES* (LOAD-WARM-MODULES
skips them).  Returns the number of modules.  When the staged bundle is an image, boots it instead
(%GENESIS-RESTORE) and returns what its startup returns.  When the kernel also staged an image found
on a volume (flags bit 1, D67), boots that if it can (GENESIS-IMAGE-PROBLEM); otherwise says why
and loads the initrd."
  (%genesis-set-word #.(djos-constants:boot-stamp-address :genesis) (read-tsc))
  (let ((info (boot-info-address)))
    (if (%genesis-bytes= info "DJOSBOOT") nil (genesis-fail "no boot information block"))
    (let ((flags (%genesis-word (%fx+ info 40)))
          (scratch (%genesis-allocate 16)))
      (if (if (%fx= (logand flags 2) 0) nil (genesis-staged-image? info (%fx= (logand flags 4) 0)))
          (%genesis-restore (%genesis-word (%fx+ info 56)) (%genesis-word (%fx+ info 64)) scratch)
          (progn
            (if (%fx= (logand flags 1) 0) (genesis-fail "no initrd was staged"))
            (let ((base (%genesis-word (%fx+ info 16)))
                  (length (%genesis-word (%fx+ info 24))))
              (if (%fx= (%kernel-crc32 base length) (%mem-ref32 (%fx+ info 32)))
                  nil
                  (genesis-fail "the staged bundle fails its CRC-32"))
              (%genesis-set-word #.(djos-constants:boot-stamp-address :check-bundle) (read-tsc))
              (if (if (%genesis-bytes= base "LFB1") (%genesis-bytes= (%fx+ base #.djos-constants:+lfb-header-bytes+) "DJOSCORE") nil)
                  (progn (genesis-check-image base length) (%genesis-restore base length scratch))
                  (%genesis-load-initrd base length scratch))))))))

(defun genesis-staged-image? (info check-crcs?)
  "Whether the image that boot INFO describes (+56 address, +64 length) can boot; says why if not.  With CHECK-CRCS? its
frames' CRC-32s count too; otherwise the kernel has checked all its bytes already (flags bit 2, D238)."
  (let ((problem (genesis-image-problem (%genesis-word (%fx+ info 56)) (%genesis-word (%fx+ info 64)) check-crcs?)))
    (%genesis-set-word #.(djos-constants:boot-stamp-address :check-image-frames) (read-tsc))
    (if problem
        (progn (bootstrap-write-string "DJOS: genesis: not booting the image staged from a volume: ")
               (bootstrap-write-string problem)
               (bootstrap-write-char #\Newline)
               nil)
        t)))

(defun genesis-check-image (base length)
  "Halt, saying why, unless the image staged in place of the bundle at BASE, LENGTH bytes, can boot."
  (let ((problem (genesis-image-problem base length t)))
    (%genesis-set-word #.(djos-constants:boot-stamp-address :check-image-frames) (read-tsc))
    (if problem
        (progn (bootstrap-write-string "DJOS: genesis: the image cannot boot: ")
               (bootstrap-write-string problem)
               (bootstrap-write-char #\Newline)
               (%halt)))))

(defun %genesis-load-initrd (base length scratch)
  "Walk the staged initrd in order, recording and running its FASLs; return the module count."
  (if (%genesis-bytes= base "DJOSINRD") nil (genesis-fail "the staged bundle is neither an initrd nor an image"))
  (let* ((count (%mem-ref32 (%fx+ base 12)))
         (table (%genesis-allocate (%fx* 8 (%fx+ count 1))))
         (p (%fx+ base 16))
         (i 0)
         (modules 0))
    (%symbol-set '*genesis-modules* 0 table)
    (bootstrap-write-string "DJOS: genesis: initrd of ")
    (write-fixnum length)
    (bootstrap-write-string " bytes, ")
    (write-fixnum count)
    (bootstrap-write-string " files")
    (bootstrap-write-char #\Newline)
    (tagbody
     file
       (if (%fx< i count)
           (let* ((name-length (%mem-ref32 p))
                  (data-length (%mem-ref32 (%fx+ p 4)))
                  (name (%fx+ p 8))
                  (data (%fx+ name name-length)))
             (if (%fx< (%fx+ base length) (%fx+ data data-length)) (genesis-fail "the initrd is truncated"))
             (if (genesis-fasl-name? name name-length)
                 ;; recorded before it runs: a module's toplevel may call LOAD-WARM-MODULES
                 (progn (setq modules (%fx+ modules 1))
                        (%mem-set32 table modules)
                        (%mem-set32 (%fx+ table (%fx* 8 modules)) data)
                        (genesis-load-module data data-length scratch)
                        (bootstrap-write-string "DJOS: fasloaded ")
                        (%genesis-write-bytes name name-length)
                        (bootstrap-write-string ", ")
                        (write-fixnum data-length)
                        (bootstrap-write-string " bytes")
                        (bootstrap-write-char #\Newline)))
             ;; the next file starts at the next multiple of 8 bytes from the base
             (setq p (%fx+ base (%fx* 8 (%fx-truncate (%fx+ (%fx- (%fx+ data data-length) base) 7) 8))))
             (setq i (%fx+ i 1))
             (go file))))
    modules))

;;; ---- booting an image (D65, SAVE-RESTORE.md 9): LFB1 frames; frame 0 the header (D37's layout,
;;; magic "DJOSCORE", version 2 to 4), frames 1 and 2 the heap's conses and vectors, then the COFF object
;;; of each unit the saving system had linked into its DMA pool, in link order.  The header's members
;;; are the boot members (the genesis unit, in the kernel) and then those units: text address, text
;;; bytes, CRC-32 of the COFF object, load address.  After them: the TLS counter and the collection
;;; count when the image was saved.  A version 3 image ends with one more frame, the EFI file of the
;;; kernel it was saved under (D68).  So does one of version 4, a checkpoint's (D238), which has more frames before the
;;; units (+IMAGE-IN-PLACE-VERSION+), and after the collection count the address and size of the code that it has linked
;;; and the address of the kernel's export thunks.

(defun genesis-unit-frame (version)
  "The index of the first unit's frame in an image of VERSION."
  (if (%fx= version #.djos-constants:+image-in-place-version+)
      #.djos-constants:+image-in-place-unit-frame+
      #.djos-constants:+image-unit-frame+))

(defun %genesis-skip-frames (p count)
  "The address COUNT whole frames after the frame at P."
  (if (%fx= count 0) p
      (%genesis-skip-frames (%fx+ (%fx+ p #.djos-constants:+lfb-header-bytes+) (%mem-ref32 (%fx+ p #.djos-constants:+lfb-length+)))
                            (%fx- count 1))))

(defun genesis-boot-members-in-place? (table boot)
  "Whether the BOOT members at the start of the image's member TABLE have their code where it was."
  (if (%fx= boot 0) t
      (if (%fx= (%genesis-word table) (%genesis-word (%fx+ table 24)))
          (genesis-boot-members-in-place? (%fx+ table #.djos-constants:+image-member-bytes+) (%fx- boot 1))
          nil)))

(defun genesis-code-in-place? (base table boot extra)
  "Map the linked code of the version 4 image at BASE where it was saved from, if that memory is free and the kernel's
entries and the BOOT members, which it calls, are where they were too; return whether it is.  EXTRA is the address of the words
after the member TABLE."
  (let* ((code (%genesis-word (%fx+ extra 16)))
         (bytes (%genesis-word (%fx+ extra 24)))
         (low (%fx- code #.djos-constants:+immobile-space-start+))
         (console #.(djos-constants:static-address :console))
         (top (logand (%genesis-word (%fx+ console #.(djos-constants:console-offset :dma-limit)))
                      #.(- djos-constants:+large-page-bytes+)))
         (staged (%fx+ (%genesis-skip-frames base #.djos-constants:+image-in-place-code-frame+)
                       #.djos-constants:+lfb-header-bytes+)))
    (if (if (%fx= (%genesis-word (%fx+ extra 32)) (%genesis-word #.(djos-constants:static-address :export-thunks)))
            (if (genesis-boot-members-in-place? table boot)
                (if (%fx= (%genesis-word (%fx+ console #.(djos-constants:console-offset :code-next))) 0)
                    (if (%fx= (%fx+ low bytes) top)
                        (if (%fx< (%genesis-word (%fx+ console #.(djos-constants:console-offset :dma-next)))
                                  (logand low #.(- djos-constants:+large-page-bytes+)))
                            (%fx= (logand (%fx- staged low) #.djos-constants:+large-page-mask+) 0))))))
        (progn (%genesis-code-allocate bytes)
               (%code-map code bytes staged)
               t)
        nil)))

(defun genesis-image-problem (base length check-crcs?)
  "NIL if the image at BASE, LENGTH bytes, can boot under this kernel: every frame whole, in order and, with CHECK-CRCS?,
matching its CRC-32, version 2, 3 or 4, as many frames as its header has units (and from version 3
its kernel's EFI file last, D68), and the same boot members as
this kernel's (the genesis unit: its object's CRC-32 and text size).  Otherwise why not, a string."
  (let ((end (%fx+ base length)) (header (%fx+ base #.djos-constants:+lfb-header-bytes+)) (frames 0) (p base) (problem nil))
    (if (if (%genesis-bytes= base "LFB1") (%genesis-bytes= header "DJOSCORE") nil)
        nil
        (setq problem "it is not an image"))
    (tagbody
     frame
       (if (if problem nil (%fx< p end))
           (let ((size (%mem-ref32 (%fx+ p #.djos-constants:+lfb-length+))))
             (if (%fx= (%mem-ref32 p) #.djos-constants:+lfb-magic+)
                 (if (%fx< end (%fx+ (%fx+ p #.djos-constants:+lfb-header-bytes+) size))
                     (setq problem "it is truncated")
                     (if (%fx= (%mem-ref32 (%fx+ p #.djos-constants:+lfb-index+)) frames)
                         (if (if check-crcs?
                                 (%fx= (%kernel-crc32 (%fx+ p #.djos-constants:+lfb-header-bytes+) size)
                                       (%mem-ref32 (%fx+ p #.djos-constants:+lfb-crc+)))
                                 t)
                             (progn (setq p (%fx+ (%fx+ p #.djos-constants:+lfb-header-bytes+) size))
                                    (setq frames (%fx+ frames 1)))
                             (setq problem "a frame fails its CRC-32"))
                         (setq problem "its frames are out of order")))
                 (setq problem "it has a bad frame"))
             (go frame))))
    (if problem
        problem
        (let ((static (static-space-base))
              (boot (%genesis-word (%fx+ header 16)))
              (members (%genesis-word (%fx+ header 24)))
              (i 0))
          (let ((version (%genesis-word (%fx+ header 8))))
            (if (if (%fx< version 2) t (%fx< #.djos-constants:+image-in-place-version+ version))
                (setq problem "it is not of version 2, 3 or 4"))
            (if problem nil
                (if (%fx= frames (%fx+ (%fx+ (genesis-unit-frame version) (%fx- members boot)) (if (%fx= version 2) 0 1)))
                    nil
                    (setq problem "its frames do not match its header"))))
          (if problem nil
              (if (%fx= boot (%genesis-word (%fx+ static #.(djos-constants:static-offset :boot-member-count)))) nil (setq problem "it was saved by another kernel")))
          ;; the boot members: the same object (its frame's CRC-32 and its text size)
          (tagbody
           member
             (if (if problem nil (%fx< i boot))
                 (let ((entry (%fx+ (%fx+ header #.djos-constants:+image-header-bytes+) (%fx* #.djos-constants:+image-member-bytes+ i)))
                       (object (%genesis-word
                                (%fx+ static (%fx+ #.(+ (djos-constants:static-offset :member-table)
                                                       djos-constants:+word-bytes+)
                                                  (%fx* #.djos-constants:+boot-member-bytes+ i))))))
                   (if (if (%fx= (%mem-ref32 (%fx+ object 36)) (%genesis-word (%fx+ entry 8)))
                           (%fx= (%mem-ref32 (%fx- object 4)) (%genesis-word (%fx+ entry 16)))
                           nil)
                       nil
                       (setq problem "it was saved by another kernel"))
                   (setq i (%fx+ i 1))
                   (go member))))
          problem))))

(defun %genesis-restore (base length scratch)
  "Boots the image at BASE, LENGTH bytes, which GENESIS-IMAGE-PROBLEM has found good: links the code of its units into the DMA pool again, has the kernel install
its heap (relocated: by each heap half's move, and by each member's for pointers into its code), takes
up its TLS counter and makes the collection count larger than any the image saw (address-hashed tables
rehash), then calls its startup function, static root slot 13, and returns its value."
  (let ((header (%fx+ base #.djos-constants:+lfb-header-bytes+)) (p base))
    (let* ((static (static-space-base))
           (boot (%genesis-word (%fx+ header 16)))
           (members (%genesis-word (%fx+ header 24)))
           (table (%fx+ header #.djos-constants:+image-header-bytes+))
           (extra (%fx+ table (%fx* #.djos-constants:+image-member-bytes+ members)))
           (version (%genesis-word (%fx+ header 8)))
           (linked? nil)
           (i 0))
      ;; the boot members (checked by GENESIS-IMAGE-PROBLEM): their load address is where the kernel
      ;; put their text this time
      (tagbody
       member
         (if (%fx< i boot)
             (let ((entry (%fx+ table (%fx* #.djos-constants:+image-member-bytes+ i)))
                   (text (%genesis-word
                          (%fx+ static (%fx+ #.(+ (djos-constants:static-offset :member-table)
                                                 (* 2 djos-constants:+word-bytes+))
                                            (%fx* #.djos-constants:+boot-member-bytes+ i))))))
               (%genesis-set-word (%fx+ entry 24) text)
               (setq i (%fx+ i 1))
               (go member))))
      ;; the units in order, linked again unless the image has their linked code for this very place; where each one's
      ;; code is now is its load address
      (setq linked? (if (%fx= version #.djos-constants:+image-in-place-version+)
                        (genesis-code-in-place? base table boot extra)
                        nil))
      (setq p (%genesis-skip-frames base (genesis-unit-frame version)))
      (setq i boot)
      (tagbody
       unit
         (if (%fx< i members)
             (let* ((size (%mem-ref32 (%fx+ p #.djos-constants:+lfb-length+)))
                    (entry (%fx+ table (%fx* #.djos-constants:+image-member-bytes+ i))))
               (if linked?
                   (genesis-record-unit (%genesis-word entry) (%genesis-word (%fx+ entry 8))
                                        (%fx+ p #.djos-constants:+lfb-header-bytes+) size)
                   (%genesis-link-unit (%fx+ p #.djos-constants:+lfb-header-bytes+) size scratch))
               (let* ((units (%static-ref #.(djos-constants:static-root :unit-table)))
                      (record (%fx+ units (%fx* #.djos-constants:+unit-record-bytes+ (%genesis-word units)))))
                 (if (%fx= (%genesis-word (%fx+ record 8)) (%genesis-word (%fx+ entry 8)))
                     nil
                     (genesis-fail "a unit's code does not match the image"))
                 (%genesis-set-word (%fx+ entry 24) (%genesis-word record)))
               (setq p (%fx+ (%fx+ p #.djos-constants:+lfb-header-bytes+) size))
               (setq i (%fx+ i 1))
               (go unit))))
      (%genesis-set-word #.(djos-constants:boot-stamp-address :relink-units) (read-tsc))
      (bootstrap-write-string "DJOS: genesis: image of ")
      (write-fixnum length)
      (bootstrap-write-string " bytes, ")
      (write-fixnum (%fx- members boot))
      (bootstrap-write-string " units")
      (bootstrap-write-char #\Newline)
      (if (%fx= (%image-install base) 0) nil (genesis-no-room (%fx+ base #.djos-constants:+lfb-header-bytes+)))
      (%genesis-set-word #.(djos-constants:boot-stamp-address :install-heap) (read-tsc))
      ;; how far the heap's halves moved (the kernel's image cells 8 and 9) and the first unit's code
      (bootstrap-write-string "DJOS: genesis: heap moved by ")
      (write-fixnum (%genesis-word (%fx+ static #.(+ (djos-constants:static-offset :image-scratch) 64))))
      (bootstrap-write-string " (conses) and ")
      (write-fixnum (%genesis-word (%fx+ static #.(+ (djos-constants:static-offset :image-scratch) 72))))
      (bootstrap-write-string " (vectors) bytes, code by ")
      (write-fixnum (if (%fx< boot members)
                         (%fx- (%genesis-word (%fx+ table (%fx+ (%fx* #.djos-constants:+image-member-bytes+ boot) 24)))
                               (%genesis-word (%fx+ table (%fx* #.djos-constants:+image-member-bytes+ boot))))
                         0))
      (bootstrap-write-char #\Newline)
      (%genesis-set-word (%fx+ static #.(djos-constants:static-offset :tls-next)) (%genesis-word extra))
      ;; the kernel keeps the count tagged (a collection adds 2), so the next count is 2 more
      (let ((saved (%genesis-word (%fx+ extra 8)))
            (now (%genesis-word (%fx+ static #.(+ (djos-constants:static-offset :gc-state)
                                                  djos-constants:+gc-count-offset+)))))
        (%genesis-set-word (%fx+ static #.(+ (djos-constants:static-offset :gc-state) djos-constants:+gc-count-offset+))
                           (%fx+ (if (%fx< now saved) saved now) 2)))
      (funcall (%static-ref #.(djos-constants:static-root :image-start))))))
