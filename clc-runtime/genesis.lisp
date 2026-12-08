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
;;; Nothing here may use a function a warm module defines, and nothing here conses: the code runs
;;; on primitives and boot.lisp alone, reads the staged bytes where they lie, and keeps its tables
;;; (the CRC table, the per-unit name cache, the list of loaded modules) in the DMA pool.  Any
;;; failure prints "DJOS: genesis: <message>" and halts.

(in-package "DJOS-SYSTEM")

(defun %genesis-fail (message)
  (%write-string "DJOS: genesis: ")
  (%write-string message)
  (%write-char #\Newline)
  (%halt))

(defun %genesis-u16 (address) (%fx+ (%mem-ref8 address) (%fx-ash (%mem-ref8 (%fx+ address 1)) 8)))

(defun %genesis-word (address)
  (%fx+ (%mem-ref32 address) (%fx-ash (%mem-ref32 (%fx+ address 4)) 32)))

(defun %genesis-allocate (bytes)
  (let ((address (%dma-allocate bytes)))
    (if (%fx= address 0) (%genesis-fail "the DMA pool is exhausted") address)))

(defun %genesis-bytes= (address string)
  ;; true when the bytes at ADDRESS are the characters of STRING
  (let ((n (%string-length string)) (i 0) (same t))
    (tagbody
     next
       (if (if same (%fx< i n) nil)
           (progn (if (%fx= (%mem-ref8 (%fx+ address i)) (char-code (schar string i))) nil (setq same nil))
                  (setq i (%fx+ i 1))
                  (go next))))
    same))

(defun %genesis-write-bytes (address count)
  (let ((i 0))
    (tagbody
     next
       (if (%fx< i count)
           (progn (%write-char (code-char (%mem-ref8 (%fx+ address i)))) (setq i (%fx+ i 1)) (go next))))))

;;; ---- CRC-32 (reflected, polynomial #xEDB88320), the table in the DMA pool

(defun %genesis-crc-table ()
  (let ((table (%genesis-allocate 1024)) (n 0))
    (tagbody
     entry
       (if (%fx< n 256)
           (let ((c n) (k 0))
             (tagbody
              bit
                (if (%fx< k 8)
                    (progn (setq c (if (%fx= (logand c 1) 0)
                                       (%fx-ash c -1)
                                       (logxor #xEDB88320 (%fx-ash c -1))))
                           (setq k (%fx+ k 1))
                           (go bit))))
             (%mem-set32 (%fx+ table (%fx* 4 n)) c)
             (setq n (%fx+ n 1))
             (go entry))))
    table))

(defun %genesis-crc32 (table address count)
  (let ((c #xFFFFFFFF) (i 0))
    (tagbody
     next
       (if (%fx< i count)
           (progn (setq c (logxor (%mem-ref32 (%fx+ table (%fx* 4 (logand (logxor c (%mem-ref8 (%fx+ address i))) 255))))
                                  (%fx-ash c -8)))
                  (setq i (%fx+ i 1))
                  (go next))))
    (logxor c #xFFFFFFFF)))

;;; ---- linking one CLC unit (the one-section COFF object of COMPILE-UNIT-TO-LAP)

(defun %genesis-resolve (symbol strings scratch)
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
    (let ((address (%resolve-name name)))
      (if (%fx= address 0)
          (progn (%write-string "DJOS: genesis: unresolved symbol ")
                 (%genesis-write-bytes name (let ((n 0))
                                              (tagbody
                                               next
                                                 (if (%fx= (%mem-ref8 (%fx+ name n)) 0) nil (progn (setq n (%fx+ n 1)) (go next))))
                                              n))
                 (%write-char #\Newline)
                 (%halt))
          address))))

(defun %genesis-link-unit (start scratch)
  ;; links the COFF object at START: copies its code to the DMA pool, applies its REL32 relocations
  ;; and returns the address of its entry (its first external symbol)
  (if (%fx= (%genesis-u16 start) #x8664) nil (%genesis-fail "a module member is not an x86-64 COFF object"))
  (if (%fx= (%genesis-u16 (%fx+ start 2)) 1) nil (%genesis-fail "a module member has more than one section"))
  (let* ((symbols (%fx+ start (%mem-ref32 (%fx+ start 8))))
         (symbol-count (%mem-ref32 (%fx+ start 12)))
         (strings (%fx+ symbols (%fx* 18 symbol-count)))
         (section (%fx+ start 20))
         (size (%mem-ref32 (%fx+ section 16)))
         (raw (%fx+ start (%mem-ref32 (%fx+ section 20))))
         (relocations (%fx+ start (%mem-ref32 (%fx+ section 24))))
         (relocation-count (%genesis-u16 (%fx+ section 32)))
         (code (%genesis-allocate (%fx+ size 16)))
         ;; the resolved address of each undefined symbol, by symbol index; 0 until looked up
         (cache (%genesis-allocate (%fx* 8 (%fx+ symbol-count 1))))
         (i 0)
         (entry 0))
    ;; the code, four bytes at a time (the DMA block is page-aligned and rounded up to a page)
    (tagbody
     copy
       (if (%fx< i size)
           (progn (%mem-set32 (%fx+ code i) (%mem-ref32 (%fx+ raw i))) (setq i (%fx+ i 4)) (go copy))))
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
                                    (let ((address (%genesis-resolve symbol strings scratch)))
                                      (%mem-set32 (%fx+ cache (%fx* 8 index)) (logand address #xFFFFFFFF))
                                      (%mem-set32 (%fx+ cache (%fx+ (%fx* 8 index) 4)) (%fx-ash address -32))
                                      address)
                                    cached))
                              (%fx+ code (%mem-ref32 (%fx+ symbol 8)))))
                  (addend (let ((a (%mem-ref32 place))) (if (%fx< a #x80000000) a (%fx- a #x100000000))))
                  (value (%fx+ addend (%fx- target (%fx+ place 4)))))
             (if (%fx= (%genesis-u16 (%fx+ r 8)) 4) nil (%genesis-fail "unsupported relocation type"))
             (if (if (%fx< value #x80000000) (%fx< (%fx- 0 #x80000001) value) nil)
                 nil
                 (%genesis-fail "relocation out of range"))
             (%mem-set32 place (logand value #xFFFFFFFF))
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
    (if (%fx= entry 0) (%genesis-fail "a module member defines no external symbol") entry)))

(defun %genesis-load-module (data length crc-table scratch)
  ;; links and runs each member of the native FASL (LFB1 frames) at DATA
  (let ((p data) (end (%fx+ data length)) (index 0))
    (tagbody
     member
       (if (%fx< p end)
           (let ((size (%mem-ref32 (%fx+ p 4))))
             (if (%fx= (%mem-ref32 p) #x3142464C) nil (%genesis-fail "a module has a bad frame"))
             (if (%fx< end (%fx+ (%fx+ p 16) size)) (%genesis-fail "a module member is truncated"))
             (if (%fx= (%mem-ref32 (%fx+ p 8)) index) nil (%genesis-fail "a module's members are out of order"))
             (if (%fx= (%genesis-crc32 crc-table (%fx+ p 16) size) (%mem-ref32 (%fx+ p 12)))
                 nil
                 (%genesis-fail "a module member fails its CRC-32"))
             (%call-unit-entry (%genesis-link-unit (%fx+ p 16) scratch))
             (setq p (%fx+ (%fx+ p 16) size) index (%fx+ index 1))
             (go member))))
    index))

;;; ---- the initrd ("DJOSINRD", u32 version, u32 file count, then per file u32 name length, u32 data
;;; length, the name, the data, zeros to a multiple of 8 bytes) described by the boot information
;;; block (+16 base, +24 length, +32 CRC-32, +40 flags)

(defun %genesis-fasl-name-p (name length)
  (if (%fx< length 5) nil (%genesis-bytes= (%fx+ name (%fx- length 5)) ".fasl")))

(defun %genesis-load ()
  "Loads every .fasl file of the staged initrd, in order.  Records the data address of each in a
DMA table, word 0 the count, whose address is the value of %*GENESIS-MODULES* (LOAD-WARM-MODULES
skips them).  Returns the number of modules."
  (let ((info (%boot-info)))
    (if (%genesis-bytes= info "DJOSBOOT") nil (%genesis-fail "no boot information block"))
    (if (%fx= (logand (%genesis-word (%fx+ info 40)) 1) 0) (%genesis-fail "no initrd was staged"))
    (let* ((base (%genesis-word (%fx+ info 16)))
           (length (%genesis-word (%fx+ info 24)))
           (crc-table (%genesis-crc-table))
           (scratch (%genesis-allocate 16)))
      (if (%genesis-bytes= base "DJOSINRD") nil (%genesis-fail "the staged bundle is not an initrd"))
      (if (%fx= (%genesis-crc32 crc-table base length) (%mem-ref32 (%fx+ info 32)))
          nil
          (%genesis-fail "the initrd fails its CRC-32"))
      (let* ((count (%mem-ref32 (%fx+ base 12)))
             (table (%genesis-allocate (%fx* 8 (%fx+ count 1))))
             (p (%fx+ base 16))
             (i 0)
             (modules 0))
        (%symbol-set '%*genesis-modules* 0 table)
        (%write-string "DJOS: genesis: initrd of ")
        (%write-fixnum length)
        (%write-string " bytes, ")
        (%write-fixnum count)
        (%write-string " files")
        (%write-char #\Newline)
        (tagbody
         file
           (if (%fx< i count)
               (let* ((name-length (%mem-ref32 p))
                      (data-length (%mem-ref32 (%fx+ p 4)))
                      (name (%fx+ p 8))
                      (data (%fx+ name name-length)))
                 (if (%fx< (%fx+ base length) (%fx+ data data-length)) (%genesis-fail "the initrd is truncated"))
                 (if (%genesis-fasl-name-p name name-length)
                     ;; recorded before it runs: a module's toplevel may call LOAD-WARM-MODULES
                     (progn (setq modules (%fx+ modules 1))
                            (%mem-set32 table modules)
                            (%mem-set32 (%fx+ table (%fx* 8 modules)) data)
                            (%genesis-load-module data data-length crc-table scratch)
                            (%write-string "DJOS: fasloaded ")
                            (%genesis-write-bytes name name-length)
                            (%write-string ", ")
                            (%write-fixnum data-length)
                            (%write-string " bytes")
                            (%write-char #\Newline)))
                 ;; the next file starts at the next multiple of 8 bytes from the base
                 (setq p (%fx+ base (%fx* 8 (%fx-truncate (%fx+ (%fx- (%fx+ data data-length) base) 7) 8))))
                 (setq i (%fx+ i 1))
                 (go file))))
        modules))))
