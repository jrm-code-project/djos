;;; -*- mode: lisp; -*-
;;; LAP owns instruction encoding and layout. CLC writes the resulting single
;;; section directly into memory on both the host and the target.
(in-package "DJOS-CLC")

(defun asm-fail (control &rest arguments)
  "Signal an object-writer error, formatting CONTROL and ARGUMENTS with a prefix that
distinguishes layout failures from LAP diagnostics."
  (error "CLC object writer: ~A" (apply #'format nil control arguments)))

;;; COFF (COFF.md; the layout LAP's WRITE-OBJECT-IMAGE produces for one .text section)

(defun asm-object-bytes (items)
  "Assemble ITEMS into a single-section x86-64 COFF object and return its octets.
Only REL32 relocations are supported; reject objects exceeding the 16-bit relocation count."
  (multiple-value-bind (code labels relocations) (lap:assemble items :relocatable t)
    (dolist (record relocations)
      (unless (eq (third record) :rel32)
        (asm-fail "unsupported relocation ~S" record)))
    (let* ((global-table (let ((h (make-hash-table :test #'eq)))
                           (dolist (item items h)
                             (when (and (consp item) (eq (first item) :global))
                               (dolist (name (rest item)) (setf (gethash name h) t))))))
           ;; symbols: (name value section class)
           (symbols (mapcar (lambda (entry)
                              (list (symbol-name (car entry)) (cdr entry) 1 (if (gethash (car entry) global-table) 2 3)))
                            labels))
           (known (let ((h (make-hash-table :test #'equal))) (dolist (s symbols h) (setf (gethash (first s) h) t))))
           (undefined '()))
      (when (> (length relocations) #xFFFF) (asm-fail "too many relocations"))
      (dolist (r relocations)
        (let ((name (symbol-name (second r))))
          (unless (gethash name known)
            (setf (gethash name known) t)
            (push (list name 0 0 2) undefined))))
      (let* ((symbols (coerce (append symbols (nreverse undefined)) 'simple-vector))
             (index (let ((h (make-hash-table :test #'equal)))
                      (dotimes (i (length symbols) h) (setf (gethash (first (svref symbols i)) h) i))))
             (code-size (length code))
             (raw-pointer (+ 20 40))
             (relocation-pointer (+ raw-pointer (* 4 (ceiling code-size 4))))
             (symbol-pointer (+ relocation-pointer (* 10 (length relocations))))
             (string-size (let ((n 4))
                            (dotimes (i (length symbols) n)
                              (let ((name (first (svref symbols i))))
                                (when (> (length name) 8) (setq n (+ n (length name) 1)))))))
             (total (+ symbol-pointer (* 18 (length symbols)) string-size))
             (out (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
             (pos 0))
        (labels ((u8 (v) (setf (aref out pos) (ldb (byte 8 0) v)) (setq pos (+ pos 1)))
                 (u16 (v) (u8 v) (u8 (ash v -8)))
                 (u32 (v) (u16 (ldb (byte 16 0) v)) (u16 (ldb (byte 16 16) v)))
                 (chars (s) (dotimes (i (length s)) (u8 (char-code (char s i))))))
          ;; file header
          (u16 #x8664) (u16 1) (u32 0) (u32 symbol-pointer) (u32 (length symbols)) (u16 0) (u16 0)
          ;; section header
          (chars ".text") (u8 0) (u8 0) (u8 0)
          (u32 0) (u32 0) (u32 code-size) (u32 raw-pointer)
          (u32 (if relocations relocation-pointer 0)) (u32 0)
          (u16 (length relocations)) (u16 0) (u32 #x60500020)
          ;; raw data, padded to 4 bytes
          (replace out code :start1 pos)
          (setq pos relocation-pointer)
          (dolist (r relocations)
            (u32 (first r)) (u32 (gethash (symbol-name (second r)) index)) (u16 4))
          ;; symbols, long names in the string table
          (let ((string-offset 4))
            (dotimes (i (length symbols))
              (destructuring-bind (name value section class) (svref symbols i)
                (if (> (length name) 8)
                    (progn (u32 0) (u32 string-offset) (setq string-offset (+ string-offset (length name) 1)))
                    (progn (chars name) (dotimes (k (- 8 (length name))) (u8 0))))
                (u32 value) (u16 section) (u16 0) (u8 class) (u8 0))))
          (u32 string-size)
          (dotimes (i (length symbols))
            (let ((name (first (svref symbols i))))
              (when (> (length name) 8) (chars name) (u8 0))))
          out)))))

;;; ------------------------------------------------------------------------------------------
;;; PE32+ executables (M7): the image LAP's ASSEMBLE-PE-EXECUTABLE writes for a program without
;;; imports (lap-pe.lisp): .text at RVA #x1000, then an .idata section of an empty import
;;; directory; headers in the first 512 bytes, sections aligned to #x1000 in memory and #x200 in
;;; the file.  The kernel is position-independent: its code has no absolute label references, so
;;; the code assembled at 0 is the code at #x1000.

(defun asm-round-up (n alignment)
  "Return the smallest multiple of positive ALIGNMENT not below N, for aligned file offsets and
section sizes."
  (* alignment (ceiling n alignment)))

(defun asm-pe-bytes (items &key (entry :main) (image-base #x140000000) (subsystem :efi-application))
  "The PE32+ image of the program ITEMS whose entry point is the label ENTRY, as an octet vector."
  (multiple-value-bind (text labels) (lap:assemble items)
    (let* ((text-rva #x1000)
           (entry-address (or (cdr (assoc entry labels)) (asm-fail "entry label ~S is not defined" entry)))
           (idata (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))
           (idata-rva (+ text-rva (asm-round-up (length text) #x1000)))
           ;; name rva bytes characteristics
           (sections (list (list ".text" text-rva text #x60000020) (list ".idata" idata-rva idata #xC0000040)))
           (headers-size (asm-round-up (+ #x40 4 20 240 (* 40 (length sections))) #x200))
           (raw-size (lambda (section) (asm-round-up (length (third section)) #x200)))
           (code-size (reduce #'+ (remove-if-not (lambda (s) (logtest #x20 (fourth s))) sections) :key raw-size))
           (data-size (reduce #'+ (remove-if (lambda (s) (logtest #x20 (fourth s))) sections) :key raw-size))
           (last-section (car (last sections)))
           (image-size (+ (second last-section) (asm-round-up (length (third last-section)) #x1000)))
           (directories (list (list 1 idata-rva 20) (list 12 (+ idata-rva 24) 0)))
           (out (make-array (+ headers-size (reduce #'+ sections :key raw-size))
                            :element-type '(unsigned-byte 8) :initial-element 0))
           (position 0))
      (labels ((put (value size) (dotimes (k size) (setf (aref out position) (ldb (byte 8 (* 8 k)) value)) (incf position)))
               (skip (n) (incf position n))
               (put-bytes (bytes) (replace out bytes :start1 position) (incf position (length bytes))))
        ;; DOS header, PE signature, COFF header
        (put #x5A4D 2) (skip 58) (put #x40 4)
        (put #x00004550 4) (put #x8664 2) (put (length sections) 2) (put 0 4) (put 0 4) (put 0 4) (put 240 2)
        ;; an EFI image has RELOCS_STRIPPED clear (LAP)
        (put (if (eq subsystem :efi-application) #x0022 #x0023) 2)
        ;; optional header (PE32+)
        (put #x20B 2) (put 14 1) (put 0 1) (put code-size 4) (put data-size 4) (put 0 4)
        (put (+ text-rva entry-address) 4) (put text-rva 4) (put image-base 8) (put #x1000 4) (put #x200 4)
        (dolist (version '(6 0 0 0 6 0)) (put version 2))
        (put 0 4) (put image-size 4) (put headers-size 4) (put 0 4)
        (put (ecase subsystem (:gui 2) (:console 3) (:efi-application 10)) 2)
        (put #x8100 2) (put #x100000 8) (put #x1000 8) (put #x100000 8) (put #x1000 8) (put 0 4) (put 16 4)
        (dotimes (index 16)
          (let ((d (assoc index directories)))
            (put (if d (second d) 0) 4) (put (if d (third d) 0) 4)))
        ;; section headers
        (let ((raw-offset headers-size))
          (dolist (section sections)
            (let ((name (first section)))
              (put-bytes (map 'vector #'char-code name)) (skip (- 8 (length name)))
              (put (length (third section)) 4) (put (second section) 4) (put (funcall raw-size section) 4)
              (put raw-offset 4) (skip 12) (put (fourth section) 4)
              (incf raw-offset (funcall raw-size section)))))
        (setq position headers-size)
        (dolist (section sections)
          (put-bytes (third section))
          (skip (- (funcall raw-size section) (length (third section))))))
      out)))
