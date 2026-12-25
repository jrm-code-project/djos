;;; -*- mode: lisp; -*-
;;; NT drivers (M10, WINDRV.md).  N0 (D119): the PE loader.  A PE32+ image (machine #x8664,
;;; subsystem NATIVE) is laid out in a memory region (D70) at its section RVAs, relocated
;;; (IMAGE_REL_BASED_DIR64, HIGHLOW, ABSOLUTE) to wherever the region is, its imports resolved
;;; against the personality's export tables (strictly: a driver with a missing import is not
;;; loaded, and the names are reported), and each section given the protection its
;;; characteristics ask for (code read and execute, data read and write, the rest read only:
;;; never written and executed both, D107/D108).  NT-START-DRIVER builds a DRIVER_OBJECT
;;; (Windows 10 1809's layout, WINDRV.md 5.3) and calls DriverEntry through a call-out stub that
;;; aligns the stack and leaves the 32 bytes of shadow space the Microsoft x64 convention wants.
;;;
;;; N1 (D120): the bridge.  A driver runs on its thread's alien stack, outside pseudo-atomic
;;; sections; the personality's exports are leaf stubs in machine code or Lisp functions reached
;;; through export stubs (WINDRV.md 4); T0's first exports (DbgPrint, the pool, devices and IRPs,
;;; Rtl strings and memory, KeBugCheckEx).

(in-package "DJOS-SYSTEM")

(define-condition nt-load-error (error)
  ((name :initarg :name :reader nt-load-error-name)
   (problem :initarg :problem :reader nt-load-error-problem))
  (:documentation "A PE image could not be loaded. NAME identifies the image and PROBLEM describes the failure.")
  (:report (lambda (c s) (format s "Cannot load the driver ~A: ~A" (nt-load-error-name c) (nt-load-error-problem c)))))

(defun nt-fail (name control &rest arguments)
  "Signal NT-LOAD-ERROR for NAME with a problem description formatted from CONTROL and ARGUMENTS."
  (error 'nt-load-error :name name :problem (apply #'format nil control arguments)))

;;; ---- the PE file

(defstruct (nt-section (:conc-name nt-section/) (:predicate nt-section?)
                       (:constructor make-nt-section (name rva size raw-offset raw-size characteristics)))
  "A PE section's image-relative byte address and virtual size, file offset and raw size in bytes, and flags."
  (name nil :read-only t) (rva nil :read-only t) (size nil :read-only t)
  (raw-offset nil :read-only t) (raw-size nil :read-only t) (characteristics nil :read-only t))

(defstruct (nt-pe (:conc-name nt-pe/) (:predicate nt-pe?) (:constructor make-nt-pe))
  "Parsed PE headers, including the preferred load address, section table and data directory entries."
  (image-base nil :read-only t) (image-size nil :read-only t) (headers-size nil :read-only t)
  (entry-rva nil :read-only t) (subsystem nil :read-only t) (characteristics nil :read-only t)
  (sections nil :read-only t)
  (directories nil :read-only t))                          ; a vector of 16 (rva . size)

(defun nt-ascii (octets start &optional (end (length octets)))
  "The ASCII string at START of OCTETS, up to a zero byte or END."
  (let ((stop (or (position 0 octets :start start :end end) end)))
    (map 'string #'code-char (subseq octets start stop))))

(defun nt-parse-pe (octets &optional (name "driver"))
  "The headers of the PE32+ image OCTETS, as an NT-PE; signals NT-LOAD-ERROR for anything else."
  (unless (and (> (length octets) #x200) (= (u16 octets 0) #x5A4D))
    (nt-fail name "not a PE file (no MZ header)"))
  (let ((pe (little-endian-u32 octets #x3C)))
    (unless (and (< (+ pe 24) (length octets)) (= (little-endian-u32 octets pe) #x4550))
      (nt-fail name "not a PE file (no PE signature)"))
    (let* ((machine (u16 octets (+ pe 4)))
           (count (u16 octets (+ pe 6)))
           (optional-size (u16 octets (+ pe 20)))
           (characteristics (u16 octets (+ pe 22)))
           (optional (+ pe 24))
           (magic (u16 octets optional)))
      (unless (= machine #x8664) (nt-fail name "machine ~X, not x86-64" machine))
      (unless (= magic #x20B) (nt-fail name "optional header magic ~X, not PE32+" magic))
      (let ((directories (make-array 16 :initial-element nil))
            (count-of-directories (min 16 (little-endian-u32 octets (+ optional 108)))))
        (dotimes (k count-of-directories)
          (let ((at (+ optional 112 (* 8 k))))
            (setf (aref directories k) (cons (little-endian-u32 octets at) (little-endian-u32 octets (+ at 4))))))
        (make-nt-pe
         :image-base (u64 octets (+ optional 24))
         :image-size (little-endian-u32 octets (+ optional 56))
         :headers-size (little-endian-u32 octets (+ optional 60))
         :entry-rva (little-endian-u32 octets (+ optional 16))
         :subsystem (u16 octets (+ optional 68))
         :characteristics characteristics
         :directories directories
         :sections (let ((sections '()))
                     (dotimes (k count (nreverse sections))
                       (let ((at (+ optional optional-size (* 40 k))))
                         (push (make-nt-section (nt-ascii octets at (+ at 8))
                                                 (little-endian-u32 octets (+ at 12)) (little-endian-u32 octets (+ at 8))
                                                 (little-endian-u32 octets (+ at 20)) (little-endian-u32 octets (+ at 16))
                                                 (little-endian-u32 octets (+ at 36)))
                               sections)))))))))

(defun nt-directory (pe index)
  "The (rva . size) of data directory INDEX of PE, or NIL when it is empty."
  (let ((d (aref (nt-pe/directories pe) index)))
    (and d (plusp (car d)) (plusp (cdr d)) d)))

;;; ---- the stubs
;;;
;;; The machine code of the bridge (ENTER, RESUME, EXPORT-COMMON, below) and of the leaf exports,
;;; by name: clc-programs.lisp NT-BRIDGE-LAP is their source (CLC test NT-BRIDGE-GOLDEN-BYTES).  The
;;; absolute addresses in them are the interrupt state's :CARD-BASE and :HEAP-NEXT, the offset
;;; #x68 thread field :FOREIGN-SP and #x18 CPU field :CURRENT-THREAD.  DPC-INSERT's immediate
;;; (bytes 2-9) is replaced by the data page's address when the stub is written.

(defparameter +nt-stub-code+
  '((:enter #x55 #x49 #x89 #x65 #x68 #x4C #x89 #xD4 #x48 #x83 #xE4 #xF0 #x53 #x48 #x83 #xEC #x28
            #x44 #xF #x22 #xC3 #xFF #xD0 #x44 #xF #x20 #xC1 #x31 #xD2 #x44 #xF #x22 #xC2 #x65 #x4C
            #x8B #x2C #x25 #x18 #x0 #x0 #x0 #x4C #x8B #x24 #x25 #xE8 #x30 #x0 #xF #xFC #x49 #x8B
            #x65 #x68 #x49 #xC7 #x45 #x68 #x0 #x0 #x0 #x0 #x89 #xC0 #x48 #xC1 #xE1 #x20 #x48 #x9
            #xC8 #x48 #xD1 #xE0 #x5D #xC3)
    (:resume #x55 #x49 #x89 #x65 #x68 #x48 #x89 #xC4 #x48 #x8B #x44 #x24 #x28 #x44 #xF #x22 #xC0 #x48
             #x89 #xC8 #x48 #x83 #xC4 #x30 #x48 #xF #xAE #xC #x24 #x48 #x81 #xC4 #x8 #x2 #x0 #x0 #x41
             #x5F #x41 #x5E #x41 #x5D #x41 #x5C #x5E #x5F #x5D #x5B #xC3)
    (:export-common #x53 #x55 #x57 #x56 #x41 #x54 #x41 #x55 #x41 #x56 #x41 #x57 #x48 #x81 #xEC #x8 #x2 #x0
                    #x0 #x48 #xF #xAE #x4 #x24 #x48 #x83 #xEC #x30 #x48 #x89 #x4 #x24 #x44 #xF #x20 #xC0
                    #x48 #x89 #x44 #x24 #x28 #x31 #xC0 #x44 #xF #x22 #xC0 #x48 #x89 #x4C #x24 #x8 #x48 #x89
                    #x54 #x24 #x10 #x4C #x89 #x44 #x24 #x18 #x4C #x89 #x4C #x24 #x20 #xFC #x65 #x4C #x8B
                    #x2C #x25 #x18 #x0 #x0 #x0 #x4C #x8B #x24 #x25 #xE8 #x30 #x0 #xF #x4C #x8B #x3C #x25
                    #x60 #x30 #x0 #xF #x48 #x8D #x44 #x24 #x1 #x49 #x8B #x65 #x68 #x49 #xC7 #x45 #x68 #x0
                    #x0 #x0 #x0 #x5D #xC3)
    (:memcpy #x57 #x56 #x48 #x89 #xC8 #x48 #x89 #xCF #x48 #x89 #xD6 #x4C #x89 #xC1 #xF3 #xA4 #x5E
             #x5F #xC3)
    (:memmove #x57 #x56 #x48 #x89 #xC8 #x48 #x89 #xCF #x48 #x89 #xD6 #x4C #x89 #xC1 #x48 #x39 #xF7
              #x76 #x1F #x49 #x89 #xF1 #x49 #x1 #xC9 #x4C #x39 #xCF #x73 #x14 #x48 #x1 #xCE #x48 #x83
              #xEE #x1 #x48 #x1 #xCF #x48 #x83 #xEF #x1 #xFD #xF3 #xA4 #xFC #xEB #x2 #xF3 #xA4 #x5E
              #x5F #xC3)
    (:memset #x57 #x49 #x89 #xC9 #x48 #x89 #xCF #x89 #xD0 #x4C #x89 #xC1 #xF3 #xAA #x4C #x89 #xC8
             #x5F #xC3)
    (:irql-get #x44 #xF #x20 #xC0 #xC3)
    (:irql-raise #xF #xB6 #xC9 #x44 #xF #x20 #xC0 #x44 #xF #x22 #xC1 #xC3)
    (:irql-lower #xF #xB6 #xC9 #x44 #xF #x22 #xC1 #xC3)
    (:irql-raise-to-dpc #x44 #xF #x20 #xC0 #xB9 #x2 #x0 #x0 #x0 #x44 #xF #x22 #xC1 #xC3)
    (:spin-acquire-raise #x44 #xF #x20 #xC0 #xBA #x2 #x0 #x0 #x0 #x44 #xF #x22 #xC2 #xF0 #x48 #xF #xBA #x29 #x0
                         #x73 #x9 #xF3 #x90 #xF6 #x1 #x1 #x75 #xF9 #xEB #xEF #xC3)
    (:spin-acquire #xF0 #x48 #xF #xBA #x29 #x0 #x73 #x9 #xF3 #x90 #xF6 #x1 #x1 #x75 #xF9 #xEB #xEF #xC3)
    (:spin-try #xF0 #x48 #xF #xBA #x29 #x0 #xB8 #x0 #x0 #x0 #x0 #x72 #x5 #xB8 #x1 #x0 #x0 #x0 #xC3)
    (:spin-release-lower #x48 #xC7 #x1 #x0 #x0 #x0 #x0 #xF #xB6 #xD2 #x44 #xF #x22 #xC2 #xC3)
    (:spin-release #x48 #xC7 #x1 #x0 #x0 #x0 #x0 #xC3)
    (:event-set #xB8 #x1 #x0 #x0 #x0 #x87 #x41 #x4 #xC3)
    (:event-reset #x31 #xC0 #x87 #x41 #x4 #xC3)
    (:event-clear #xC7 #x41 #x4 #x0 #x0 #x0 #x0 #xC3)
    (:event-read #x8B #x41 #x4 #xC3)
    (:dpc-insert #x49 #xBA #x88 #x77 #x66 #x55 #x44 #x33 #x22 #x11 #x31 #xC0 #x49 #xC7 #xC1 #x1 #x0 #x0
                 #x0 #xF0 #x4C #xF #xB1 #x49 #x38 #x75 #x21 #x48 #x89 #x51 #x28 #x4C #x89 #x41 #x30 #x49
                 #x8B #x2 #x48 #x89 #x41 #x8 #xF0 #x49 #xF #xB1 #xA #x75 #xF5 #xF0 #x4D #x1 #x4A #x8 #xB8
                 #x1 #x0 #x0 #x0 #xC3 #x31 #xC0 #xC3)
    (:sync-execute #x53 #x56 #x48 #x83 #xEC #x28 #x48 #x89 #xCB #x44 #xF #x20 #xC6 #x48 #x8B #x43 #x10 #x44
                   #xF #x22 #xC0 #xF0 #x48 #xF #xBA #x6B #x8 #x0 #x73 #xA #xF3 #x90 #xF6 #x43 #x8 #x1 #x75
                   #xF8 #xEB #xED #x4C #x89 #xC1 #xFF #xD2 #x48 #xC7 #x43 #x8 #x0 #x0 #x0 #x0 #x44 #xF #x22
                   #xC6 #x48 #x83 #xC4 #x28 #x5E #x5B #xC3)
    (:isr-call #x53 #x48 #x83 #xEC #x20 #x48 #x89 #xCB #xF0 #x48 #xF #xBA #x6B #x8 #x0 #x73 #xA #xF3
               #x90 #xF6 #x43 #x8 #x1 #x75 #xF8 #xEB #xED #x48 #x89 #xD9 #x48 #x8B #x53 #x20 #xFF #x53
               #x18 #x48 #xC7 #x43 #x8 #x0 #x0 #x0 #x0 #xF #xB6 #xC0 #x48 #x83 #xC4 #x20 #x5B #xC3)
    (:invalid-request #xB8 #x10 #x0 #x0 #xC0 #xC3))
  "Named machine-code sequences for the driver bridge and leaf exports, assembled from
NT-BRIDGE-LAP.")

(defparameter +nt-rtl-init-unicode-string+
  ;; RtlInitUnicodeString (RCX = the UNICODE_STRING, RDX = the string or NULL): Length the bytes
  ;; before its zero, MaximumLength two more, Buffer the string; all zero for NULL
  '(#x31 #xC0  #x48 #x85 #xD2  #x74 #x1C
    #x66 #x83 #x3C #x02 #x00  #x74 #x06  #x48 #x83 #xC0 #x02  #xEB #xF3
    #x66 #x89 #x01  #x83 #xC0 #x02  #x66 #x89 #x41 #x02  #x48 #x89 #x51 #x08  #xC3
    #x48 #x89 #x01  #x48 #x89 #x41 #x08  #xC3)
  "Leaf code for RtlInitUnicodeString: describe the caller's buffer without copying it, or clear the
descriptor for NULL.")

(defvar *nt-exports* '()
  "The personality's exports: (module-name (export-name . address) ...), modules compared without
case, names with it.")

(defvar *nt-images* '() "The images loaded, newest first.")
(defvar *nt-stub-addresses* '() "(stub name . address) of the bridge's and the leaf exports' stubs.")
(defvar *nt-lisp-exports* nil "The Lisp exports, (name . function), by the index their stub passes.")
(defvar *nt-stub-regions* '() "The regions holding stubs.")
(defvar *nt-data* nil
  "A read-write page of the personality's: +0 the DPC list's head (the newest first, linked
through DpcListEntry), +8 the DPC thread's wake word.")
(defvar *nt-dpc-thread* nil "The thread that runs DPCs and fires timers.")
(defvar *nt-timers* '() "The set timers, (due timer period), by due time (internal real time).")
(defvar *nt-interrupts* '() "The connected interrupts: (KINTERRUPT address . nt-interrupt-state).")


;;; ---- loading

(defstruct (nt-image (:conc-name nt-image/) (:predicate nt-image?) (:constructor make-nt-image))
  "A loaded driver with its PE headers, backing region, actual base and entry addresses, and resolved imports."
  (name nil :read-only t) (pe nil :read-only t) (region nil :read-only t) (base nil :read-only t)
  (entry nil :read-only t) (imports nil :read-only t))    ; imports: ((module . name) . address)

(defun nt-image-protection (image rva)
  "The protection of IMAGE's page holding RVA (:READ, :READ-WRITE, :READ-EXECUTE ...)."
  (memory-region-protection (nt-image/region image) rva))

(defun nt-section-protection (characteristics)
  "Choose a readable region protection from PE section flags, preferring execution over writing."
  (cond ((logtest characteristics #x20000000) :read-execute)  ; IMAGE_SCN_MEM_EXECUTE
        ((logtest characteristics #x80000000) :read-write)    ; IMAGE_SCN_MEM_WRITE
        (t :read)))

(defun nt-relocate (name pe base)
  "Applies PE's base relocations for the image laid out at BASE."
  (let ((delta (- base (nt-pe/image-base pe)))
        (directory (nt-directory pe 5)))
    (when directory
      (let ((at (car directory)) (end (+ (car directory) (cdr directory))))
        (do () ((>= at end))
          (let ((page (%mem-ref32 (+ base at))) (size (%mem-ref32 (+ base at 4))))
            (when (< size 8) (nt-fail name "a base relocation block of ~D bytes" size))
            (do ((entry (+ at 8) (+ entry 2))) ((>= entry (+ at size)))
              (let* ((word (%mem-ref16 (+ base entry)))
                     (kind (ash word -12))
                     (target (+ base page (logand word #xFFF))))
                (case kind
                  (0)                   ; IMAGE_REL_BASED_ABSOLUTE: padding
                  (3 (%mem-set32 target (logand (+ (%mem-ref32 target) delta) #xFFFFFFFF)))
                  (10 (%mem-set64 target (logand (+ (%word target) delta) #xFFFFFFFFFFFFFFFF)))
                  (t (nt-fail name "base relocation type ~D" kind)))))
            (incf at size)))))))

(defun nt-bind-imports (name pe base)
  "Fills PE's import address tables at BASE; returns the imports, ((module . name) . address).
Signals NT-LOAD-ERROR naming every import the personality lacks."
  (let ((directory (nt-directory pe 1)) (bound '()) (missing '()))
    (when directory
      (do ((descriptor (+ base (car directory)) (+ descriptor 20)))
          ((zerop (%mem-ref32 (+ descriptor 12))))
        (let* ((module (with-output-to-string (s)
                         (do ((a (+ base (%mem-ref32 (+ descriptor 12))) (+ a 1)))
                             ((zerop (%mem-ref8 a)))
                           (write-char (code-char (%mem-ref8 a)) s))))
               (iat (+ base (%mem-ref32 (+ descriptor 16))))
               (lookup (if (zerop (%mem-ref32 descriptor)) iat (+ base (%mem-ref32 descriptor)))))
          (do ((k 0 (+ k 1))) ((zerop (%word (+ lookup (* 8 k)))))
            (let* ((entry (%word (+ lookup (* 8 k))))
                   (import (if (logbitp 63 entry)
                               (format nil "#~D" (logand entry #xFFFF))
                               (with-output-to-string (s)
                                 (do ((a (+ base (logand entry #x7FFFFFFF) 2) (+ a 1)))
                                     ((zerop (%mem-ref8 a)))
                                   (write-char (code-char (%mem-ref8 a)) s)))))
                   (address (nt-resolve-import module import)))
              (cond (address (%mem-set64 (+ iat (* 8 k)) address)
                             (push (cons (cons module import) address) bound))
                    (t (push (format nil "~A!~A" module import) missing))))))))
    (when missing
      (nt-fail name "missing import~P ~{~A~^, ~}" (length missing) (reverse missing)))
    (nreverse bound)))

(defun nt-load-image (octets &key (name "driver"))
  "Loads the PE32+ driver image OCTETS (WINDRV.md 3): a region of its image size with headers and
sections at their RVAs, relocated, imports bound, sections protected; returns an NT-IMAGE."
  (nt-setup)
  (let* ((pe (nt-parse-pe octets name)))
    (unless (= (nt-pe/subsystem pe) 1)
      (nt-fail name "subsystem ~D, not NATIVE" (nt-pe/subsystem pe)))
    (let* ((region (make-memory-region (nt-pe/image-size pe)))
           (base (memory-region/address region)))
      (handler-bind ((error (lambda (c) (declare (ignore c)) (destroy-memory-region region))))
        (replace-memory-region region (subseq octets 0 (min (length octets) (nt-pe/headers-size pe))))
        (dolist (section (nt-pe/sections pe))
          (let ((size (min (nt-section/raw-size section) (nt-section/size section))))
            (when (> (+ (nt-section/rva section) (max size (nt-section/size section))) (nt-pe/image-size pe))
              (nt-fail name "section ~A lies past the image's end" (nt-section/name section)))
            (when (plusp size)
              (replace-memory-region region (subseq octets (nt-section/raw-offset section)
                                                    (+ (nt-section/raw-offset section) size))
                                     :start (nt-section/rva section)))))
        (nt-relocate name pe base)
        (let ((imports (nt-bind-imports name pe base)))
          (protect-memory-region region :read :start 0 :end (nt-pe/headers-size pe))
          (dolist (section (nt-pe/sections pe))
            (when (plusp (nt-section/size section))
              (protect-memory-region region (nt-section-protection (nt-section/characteristics section))
                                     :start (nt-section/rva section)
                                     :end (+ (nt-section/rva section) (nt-section/size section)))))
          (let ((image (make-nt-image :name name :pe pe :region region :base base
                                       :entry (+ base (nt-pe/entry-rva pe)) :imports imports)))
            (push image *nt-images*)
            image))))))

;;; ---- starting a driver

(defun nt-utf16-into (region offset string)
  "Writes STRING as UTF-16 with a zero after it at OFFSET of REGION; returns its length in bytes."
  (dotimes (k (length string))
    (setf (memory-region-ref16 region (+ offset (* 2 k))) (char-code (char string k))))
  (setf (memory-region-ref16 region (+ offset (* 2 (length string)))) 0)
  (* 2 (length string)))

(defun nt-start-driver (image)
  "Builds IMAGE's DRIVER_OBJECT (with its DRIVER_EXTENSION, name and registry path) and calls its
DriverEntry; returns the NTSTATUS and the DRIVER_OBJECT's address."
  (nt-setup)
  (let* ((objects (make-memory-region 4096))
         (object (memory-region/address objects))
         (extension (+ object #x150))
         (name (format nil "\\Driver\\~A" (nt-image/name image)))
         (path (format nil "\\Registry\\Machine\\System\\CurrentControlSet\\Services\\~A" (nt-image/name image)))
         (name-bytes (nt-utf16-into objects #x400 name))
         (path-bytes (nt-utf16-into objects #x800 path)))
    (setf (memory-region-ref16 objects 0) 4             ; IO_TYPE_DRIVER
          (memory-region-ref16 objects 2) #x150)
    (%mem-set64 (+ object #x18) (nt-image/base image))  ; DriverStart
    (%mem-set32 (+ object #x20) (nt-pe/image-size (nt-image/pe image)))
    (%mem-set64 (+ object #x30) extension)
    (setf (memory-region-ref16 objects #x38) name-bytes ; DriverName
          (memory-region-ref16 objects #x3A) (+ name-bytes 2))
    (%mem-set64 (+ object #x40) (+ object #x400))
    (%mem-set64 (+ object #x58) (nt-image/entry image)) ; DriverInit
    (dotimes (k 28)                                     ; MajorFunction
      (%mem-set64 (+ object #x70 (* 8 k)) (nt-stub :invalid-request)))
    (%mem-set64 extension object)                       ; DRIVER_EXTENSION.DriverObject
    ;; the registry path, a UNICODE_STRING at #x200
    (setf (memory-region-ref16 objects #x200) path-bytes
          (memory-region-ref16 objects #x202) (+ path-bytes 2))
    (%mem-set64 (+ object #x208) (+ object #x800))
    (values (nt-call (nt-image/entry image) object (+ object #x200)) object)))

;;; ---- calling a driver: the bridge (N1, D120; WINDRV.md 4)
;;;
;;; A driver runs on its thread's alien stack, a memory region of its own: ENTER stores the Lisp
;;; RSP in thread field :FOREIGN-SP and switches.  While :FOREIGN-SP is not 0 a collection scans the
;;; thread's stack from there, never the driver's frames, which hold no Lisp references
;;; (WINDRV.md 7), so the driver runs outside any pseudo-atomic section and its thread can be
;;; preempted and parked.  An export written in Lisp is a stub that jumps to EXPORT-COMMON, which
;;; saves the driver's callee-saved registers and its x87/SSE state on the alien stack, reloads R12,
;;; R13 and R15, and returns to Lisp from the ENTER (or RESUME) that started the driver, with the
;;; export frame's address: the export's function runs as ordinary Lisp, on the thread's stack
;;; where the driver was entered, and RESUME takes its result back to the driver.  A driver function
;;; the export calls in turn (NT-CALL from Lisp again) runs on the alien stack below the frame.

(defvar *nt-lock* (make-mutex :name "NT personality")
  "Guards the stubs, the export tables, the alien stacks, the pool and the device list.")

(defvar *nt-alien-stacks* '() "(thread . region): each thread's alien stack, made by its first call.")

(defvar *nt-frame* nil
  "Bound, while a Lisp export runs, to its frame on the alien stack: a driver this thread calls
meanwhile runs below it.")

(defconstant +nt-alien-stack-bytes+ (* 128 1024)
  "An alien stack (WINDRV.md 4.4 asks 64 KiB for the driver; interrupts land on it too).")

(defun nt-alien-top ()
  "Where the next driver call of this thread starts its stack."
  (or *nt-frame*
      (let ((thread (current-thread)))
        (call-with-mutex *nt-lock*
          (lambda ()
            (let ((region (cdr (assoc thread *nt-alien-stacks*))))
              (unless region
                (setq region (make-memory-region +nt-alien-stack-bytes+))
                (push (cons thread region) *nt-alien-stacks*))
              (+ (memory-region/address region) +nt-alien-stack-bytes+)))))))

(defun nt-signed (value)
  "VALUE, an integer of 64 bits signed or unsigned, as a signed one (what a register holds)."
  (cond ((null value) 0)
        ((eq value t) 1)
        ((>= value (ash 1 63)) (- value (ash 1 64)))
        (t value)))

(defun nt-enter (irql function a b c d top)
  "Enter FUNCTION at IRQL with arguments A through D on the alien stack ending at TOP."
  (djos-system::%lap ((:rax function :raw) (:rbx irql :raw) (:rcx a :raw) (:rdx b :raw) (:r8 c :raw)
                      (:r9 d :raw) (:r10 top :raw) (:r11 (nt-stub :enter) :raw))
      (:rax :raw :pa nil)
    (call :r11)))

(defun nt-resume (frame result)
  "Resume the driver at its saved export FRAME with RESULT as the export's return value."
  (djos-system::%lap ((:rax frame :raw) (:rcx result :raw) (:r11 (nt-stub :resume) :raw))
      (:rax :raw :pa nil)
    (call :r11)))

(defun nt-argument (frame index)
  "Argument INDEX (from 0) of the export call whose frame is FRAME, as a 64-bit unsigned integer:
the first four from the registers the stub saved, the rest from the driver's stack."
  (%word (if (< index 4)
             (+ frame 8 (* 8 index))
             (+ frame 672 (* 8 (- index 4))))))

(defun nt-call-export (index frame)
  "Calls Lisp export INDEX with FRAME.  A Lisp error in it does not unwind into the driver's frames:
the driver gets STATUS_UNSUCCESSFUL (WINDRV.md 6.5), and the error is logged; a bug check goes on."
  (let ((entry (aref *nt-lisp-exports* index)))
    (handler-case (funcall (cdr entry) frame)
      (error (c)
        (when (typep c 'nt-bugcheck) (error c))
        (nt-message (format nil "DJOS: ~A failed: ~A" (car entry) c))
        #xC0000001))))

(defun %nt-run (value irql)
  "Runs a driver from what ENTER or RESUME returned until its function returns; serves its calls of
Lisp exports meanwhile.  Returns the function's 32-bit result.  A function that returns at another
IRQL than IRQL is a bug check."
  (let next ((value value))
    (if (evenp value)
        (let ((result (ash value -1)))
          (unless (= (ash result -32) irql)
            (signal-nt-bugcheck #x4A 0 (ash result -32) irql 0))   ; IRQL_GT_ZERO_AT_SYSTEM_SERVICE
          (logand result #xFFFFFFFF))
        (let* ((frame (- value 1))
               (result (let ((*nt-frame* frame))
                         (nt-signed (nt-call-export (%mem-ref32 frame) frame)))))
          (next (nt-resume frame result))))))

(defun nt-call-at (irql function &optional (a 0) (b 0) (c 0) (d 0))
  "Calls the Microsoft x64 FUNCTION (an address) at IRQL (CR8) with up to four integer arguments
on this thread's alien stack; returns RAX's low 32 bits (an NTSTATUS, say) as an unsigned integer."
  (nt-setup)
  (%nt-run (nt-enter irql function (nt-signed a) (nt-signed b) (nt-signed c) (nt-signed d)
                      (nt-alien-top))
           irql))

(defun nt-call (function &optional (a 0) (b 0) (c 0) (d 0))
  "Call the driver FUNCTION at PASSIVE_LEVEL with integer arguments A through D and return the low
32 bits of RAX."
  (nt-call-at 0 function a b c d))

;;; ---- strings in driver memory

(defun nt-ascii-at (address &optional (limit 4096))
  "Read up to LIMIT bytes as characters, stopping at NUL; return (null) for address zero."
  (if (zerop address)
      "(null)"
      (with-output-to-string (s)
        (do ((a address (+ a 1)) (n 0 (+ n 1)))
            ((or (= n limit) (zerop (%mem-ref8 a))))
          (write-char (code-char (%mem-ref8 a)) s)))))

(defun nt-utf16-at (address &optional count)
  "The UTF-16 string at ADDRESS: COUNT code units, or up to a zero one."
  (if (zerop address)
      "(null)"
      (with-output-to-string (s)
        (do ((a address (+ a 2)) (n 0 (+ n 1)))
            ((or (and count (= n count)) (and (null count) (or (= n 4096) (zerop (%mem-ref16 a))))))
          (write-char (code-char (%mem-ref16 a)) s)))))

(defun nt-unicode-string (address)
  "The text of the UNICODE_STRING at ADDRESS (Length bytes from Buffer)."
  (if (zerop address)
      "(null)"
      (nt-utf16-at (%word (+ address 8)) (floor (%mem-ref16 address) 2))))

;;; ---- DbgPrint (a printf of its own)

(defvar *nt-messages* '() "DbgPrint's messages, newest first (at most 1000).")

(defvar *nt-debug-output* nil "When a stream, DbgPrint's messages are written to it as well.")

(defun nt-pad (text width left zero)
  "Pad TEXT to WIDTH, right-padding with spaces for LEFT or inserting zeros after a minus sign for
ZERO."
  (let ((pad (max 0 (- width (length text)))))
    (cond ((zerop pad) text)
          (left (concatenate 'string text (make-string pad :initial-element #\Space)))
          ((and zero (plusp (length text)) (char= (char text 0) #\-))
           (concatenate 'string "-" (make-string pad :initial-element #\0) (subseq text 1)))
          (t (concatenate 'string (make-string pad :initial-element (if zero #\0 #\Space)) text)))))

(defun nt-format (frame index)
  "The message DbgPrint's format string, argument INDEX of FRAME's call, makes of the arguments
after it: flags - 0, a width (or *), a precision, sizes h l ll I64 I32 w z, conversions d i u x X
o p c s S Z and %."
  (let* ((control (nt-ascii-at (nt-argument frame index)))
         (next (+ index 1))
         (end (length control)))
    (flet ((argument () (prog1 (nt-argument frame next) (incf next))))
      (with-output-to-string (out)
        (do ((k 0)) ((>= k end))
          (let ((c (char control k)))
            (incf k)
            (if (char/= c #\%)
                (write-char c out)
                (let ((left nil) (zero nil) (width 0) (wide nil) (long nil))
                  (do () ((or (>= k end) (not (find (char control k) "-0+ #"))))
                    (case (char control k) (#\- (setq left t)) (#\0 (setq zero t)))
                    (incf k))
                  (if (and (< k end) (char= (char control k) #\*))
                      (progn (setq width (logand (argument) #xFFFFFFFF)) (incf k))
                      (do () ((or (>= k end) (not (digit-char-p (char control k)))))
                        (setq width (+ (* 10 width) (digit-char-p (char control k))))
                        (incf k)))
                  (when (and (< k end) (char= (char control k) #\.))
                    (incf k)
                    (do () ((or (>= k end) (not (digit-char-p (char control k))))) (incf k)))
                  (let next ()
                    (when (and (< k end)
                               (cond ((char= (char control k) #\h) (incf k))
                                     ((char= (char control k) #\w) (setq wide t) (incf k))
                                     ((char= (char control k) #\z) (setq long t) (incf k))
                                     ((char= (char control k) #\l)
                                      (when (and (< (+ k 1) end) (char= (char control (+ k 1)) #\l)) (setq long t) (incf k))
                                      (incf k))
                                     ((and (char= (char control k) #\I) (<= (+ k 3) end)
                                           (string= control "I64" :start1 k :end1 (+ k 3)))
                                      (setq long t) (incf k 3))
                                     ((and (char= (char control k) #\I) (<= (+ k 3) end)
                                           (string= control "I32" :start1 k :end1 (+ k 3)))
                                      (incf k 3))
                                     (t nil)))
                      (next)))
                  (when (< k end)
                    (let ((conversion (char control k)))
                      (incf k)
                      (flet ((value () (let ((v (argument))) (if long v (logand v #xFFFFFFFF))))
                             (put (text) (write-string (nt-pad text width left zero) out)))
                        (case conversion
                          (#\% (write-char #\% out))
                          ((#\d #\i) (let ((v (value)))
                                       (put (princ-to-string
                                             (if long
                                                 (nt-signed v)
                                                 (if (logbitp 31 v) (- v (ash 1 32)) v))))))
                          (#\u (put (princ-to-string (value))))
                          (#\x (put (string-downcase (write-to-string (value) :base 16 :radix nil))))
                          (#\X (put (write-to-string (value) :base 16 :radix nil)))
                          (#\o (put (write-to-string (value) :base 8 :radix nil)))
                          (#\p (put (nt-pad (write-to-string (argument) :base 16 :radix nil) 16 nil t)))
                          (#\c (put (string (code-char (logand (argument) (if wide #xFFFF #xFF))))))
                          (#\s (put (if wide (nt-utf16-at (argument)) (nt-ascii-at (argument)))))
                          (#\S (put (nt-utf16-at (argument))))
                          (#\Z (let ((s (argument)))
                                 (put (cond ((zerop s) "(null)")
                                            (wide (nt-unicode-string s))
                                            (t (nt-ascii-at (%word (+ s 8)) (%mem-ref16 s)))))))
                          (t (write-char #\% out) (write-char conversion out))))))))))))))

(defun nt-message (text)
  "Append TEXT to the bounded debug log, echo it to *NT-DEBUG-OUTPUT* if set, and return zero."
  (call-with-mutex *nt-lock*
    (lambda ()
      (push text *nt-messages*)
      (when (> (length *nt-messages*) 1000)
        (setq *nt-messages* (subseq *nt-messages* 0 1000)))))
  (when *nt-debug-output*
    (format *nt-debug-output* "~&~A~%" (string-right-trim '(#\Newline) text)))
  0)

(defun nt-debug-messages ()
  "DbgPrint's messages since the last call, oldest first; empties the log."
  (call-with-mutex *nt-lock*
    (lambda () (prog1 (reverse *nt-messages*) (setq *nt-messages* '())))))

(defun nt-dbg-print (frame)
  "Format and log a DbgPrint call using the first argument of FRAME as its format string."
  (nt-message (nt-format frame 0)))
(defun nt-dbg-print-ex (frame)
  "Log DbgPrintEx's message, skipping the component and level arguments in FRAME."
  (nt-message (nt-format frame 2)))

;;; ---- the pool (ExAllocatePool*; WINDRV.md 6.1)

(defvar *nt-pool-free* '() "The pool's free blocks, (address . bytes), by address.")
(defvar *nt-pool-blocks* nil "A hash table: an allocated block's address -> (bytes . tag).")
(defvar *nt-pool-regions* '() "The regions the pool carves blocks from.")

(defconstant +nt-pool-region-bytes+ (* 4 1024 1024)
  "Minimum size in bytes of a new driver pool region; a larger allocation gets at least its aligned size.")

(defun nt-pool-allocate (bytes tag zero)
  "A block of at least BYTES (16-byte aligned), zeroed when ZERO; 0 when BYTES is 0 or too big."
  (let ((size (* 16 (max 1 (ceiling bytes 16)))))
    (if (or (zerop bytes) (> size (* 256 1024 1024)))
        0
        (let ((address
                (call-with-mutex *nt-lock*
                  (lambda ()
                    (unless *nt-pool-blocks* (setq *nt-pool-blocks* (make-hash-table)))
                    (let ((free (find-if (lambda (f) (>= (cdr f) size)) *nt-pool-free*)))
                      (unless free
                        (let ((region (make-memory-region (max +nt-pool-region-bytes+ size))))
                          (push region *nt-pool-regions*)
                          (setq free (cons (memory-region/address region) (memory-region/size region)))
                          (setq *nt-pool-free* (merge 'list *nt-pool-free* (list free) #'< :key #'car))))
                      (let ((address (car free)))
                        (if (= (cdr free) size)
                            (setq *nt-pool-free* (remove free *nt-pool-free* :test #'eq))
                            (setf (car free) (+ address size) (cdr free) (- (cdr free) size)))
                        (setf (gethash address *nt-pool-blocks*) (cons size tag))
                        address))))))
          (when zero (nt-call (nt-resolve-import "ntoskrnl.exe" "memset") address 0 size))
          address))))

(defun nt-pool-free (address)
  "Gives the block at ADDRESS back; NIL when ADDRESS is no block of the pool."
  (call-with-mutex *nt-lock*
    (lambda ()
      (let ((block (and *nt-pool-blocks* (gethash address *nt-pool-blocks*))))
        (when block
          (remhash address *nt-pool-blocks*)
          (let* ((size (car block))
                 (free (merge 'list *nt-pool-free* (list (cons address size)) #'< :key #'car)))
            ;; join neighbours (regions are never adjacent: a guard page follows each)
            (do ((tail free))
                ((null (cdr tail)))
              (if (= (+ (car (first tail)) (cdr (first tail))) (car (second tail)))
                  (progn (incf (cdr (first tail)) (cdr (second tail)))
                         (setf (cdr tail) (cddr tail)))
                  (setq tail (cdr tail))))
            (setq *nt-pool-free* free)
            t))))))

(defun nt-pool-blocks ()
  "The pool's allocated blocks, ((address bytes . tag) ...), by address."
  (call-with-mutex *nt-lock*
    (lambda ()
      (let ((blocks '()))
        (when *nt-pool-blocks*
          (maphash (lambda (k v) (push (cons k v) blocks)) *nt-pool-blocks*))
        (sort blocks #'< :key #'car)))))

(defun nt-ex-allocate-pool-with-tag (frame)
  "Allocate uninitialized pool storage using the size and 32-bit tag in FRAME."
  (nt-pool-allocate (logand (nt-argument frame 1) #xFFFFFFFFFFFF) (logand (nt-argument frame 2) #xFFFFFFFF) nil))
(defun nt-ex-allocate-pool (frame)
  "Allocate the requested pool bytes with tag zero and no clearing."
  (nt-pool-allocate (logand (nt-argument frame 1) #xFFFFFFFFFFFF) 0 nil))
(defun nt-ex-allocate-pool-2 (frame)        ; POOL_FLAG_UNINITIALIZED (2) leaves it as it was
  "Allocate tagged pool storage, clearing it unless FRAME specifies POOL_FLAG_UNINITIALIZED."
  (nt-pool-allocate (logand (nt-argument frame 1) #xFFFFFFFFFFFF) (logand (nt-argument frame 2) #xFFFFFFFF)
                     (not (logtest (nt-argument frame 0) 2))))
(defun nt-ex-free-pool (frame)
  "Release the pool block named by FRAME or raise BAD_POOL_CALLER for an unknown address."
  (unless (nt-pool-free (nt-argument frame 0))
    (signal-nt-bugcheck #xC2 7 0 (nt-argument frame 0) 0))   ; BAD_POOL_CALLER: not a block
  0)

;;; ---- bug checks

(define-condition nt-bugcheck (error)
  ((code :initarg :code :reader nt-bugcheck-code)
   (parameters :initarg :parameters :reader nt-bugcheck-parameters))
  (:documentation "A driver requested a bug check. The condition carries its stop code and parameters to Lisp.")
  (:report (lambda (c s)
             (format s "A Windows driver stopped the system: bug check ~8,'0X (~{~X~^, ~})"
                     (nt-bugcheck-code c) (nt-bugcheck-parameters c)))))

(defun signal-nt-bugcheck (code &rest parameters)
  "Abandon the driver call by signalling NT-BUGCHECK with CODE and PARAMETERS."
  ;; WINDRV.md 6.6, 9.4: the driver's frames are abandoned, and the Lisp that called it unwinds
  (error 'nt-bugcheck :code code :parameters parameters))

(defun nt-ke-bug-check-ex (frame)
  "Raise a bug check with the 32-bit code and four parameters supplied to KeBugCheckEx."
  (signal-nt-bugcheck (logand (nt-argument frame 0) #xFFFFFFFF)
                (nt-argument frame 1) (nt-argument frame 2) (nt-argument frame 3) (nt-argument frame 4)))

;;; ---- devices and IRPs (Windows 10 1809's layouts, WINDRV.md 5.3)

(defvar *nt-devices* '() "(name . DEVICE_OBJECT address) of the devices drivers made, newest first.")
(defvar *nt-completed-irps* '() "The IRPs IofCompleteRequest completed that their sender has not looked at.")

(defun nt-devices ()
  "Return a shallow copy of the device list, newest first, as (name . DEVICE_OBJECT address) pairs."
  (call-with-mutex *nt-lock* (lambda () (copy-list *nt-devices*))))

(defun nt-device-named (name)
  "The address of the DEVICE_OBJECT named NAME, or NIL."
  (cdr (assoc name (nt-devices) :test #'string=)))

(defun nt-io-create-device (frame)
  "Allocate a device and extension, link it to its driver and write its address on success; return
NTSTATUS."
  (let* ((driver (nt-argument frame 0))
         (extension (logand (nt-argument frame 1) #xFFFFFFFF))
         (name-string (nt-argument frame 2))
         (name (if (zerop name-string) nil (nt-unicode-string name-string)))
         (type (logand (nt-argument frame 3) #xFFFFFFFF))
         (characteristics (logand (nt-argument frame 4) #xFFFFFFFF))
         (exclusive (logtest (nt-argument frame 5) #xFF))
         (result (nt-argument frame 6)))
    (if (and name (nt-device-named name))
        #xC0000035                       ; STATUS_OBJECT_NAME_COLLISION
        (let ((device (nt-pool-allocate (+ #x150 extension) #x76654444 t)))
          (if (zerop device)
              #xC000009A                 ; STATUS_INSUFFICIENT_RESOURCES
              (progn
                (%mem-set16 device 3)                       ; IO_TYPE_DEVICE
                (%mem-set16 (+ device 2) (min #xFFFF (+ #x150 extension)))
                (%mem-set64 (+ device 8) driver)
                (%mem-set64 (+ device #x10) (%word (+ driver 8)))   ; NextDevice
                (%mem-set32 (+ device #x30) (logior #x80 (if exclusive 8 0)))   ; DO_DEVICE_INITIALIZING
                (%mem-set32 (+ device #x34) characteristics)
                (%mem-set64 (+ device #x40) (if (zerop extension) 0 (+ device #x150)))
                (%mem-set32 (+ device #x48) type)
                (%mem-set8 (+ device #x4C) 1)                ; StackSize
                (%mem-set64 (+ driver 8) device)             ; DRIVER_OBJECT.DeviceObject
                (call-with-mutex *nt-lock*
                  (lambda () (push (cons (or name "") device) *nt-devices*)))
                (%mem-set64 result device)
                0))))))

(defun nt-io-delete-device (frame)
  "Unlink the device from its driver and the global device list, then free its pool block."
  (let* ((device (nt-argument frame 0))
         (driver (%word (+ device 8))))
    ;; out of the driver's list
    (do ((link (+ driver 8) (+ (%word link) #x10)))
        ((zerop (%word link)))
      (when (= (%word link) device)
        (%mem-set64 link (%word (+ device #x10)))
        (return)))
    (call-with-mutex *nt-lock*
      (lambda () (setq *nt-devices* (remove device *nt-devices* :key #'cdr))))
    (nt-pool-free device)
    0))

(defun nt-iof-complete-request (frame)
  "Record the IRP as complete for its sender to inspect after dispatch returns."
  ;; N1: no completion routines yet (N2); the sender looks at the IRP once the dispatch returns
  (let ((irp (nt-argument frame 0)))
    (call-with-mutex *nt-lock* (lambda () (push irp *nt-completed-irps*)))
    0))

(defun nt-device-control (device code input &key (output-length (length input)))
  "Sends DEVICE (a DEVICE_OBJECT's address) an IRP_MJ_DEVICE_CONTROL request with IoControlCode
CODE and the octets INPUT, METHOD_BUFFERED; returns the dispatch routine's NTSTATUS, the IRP's
IoStatus.Information, the octets the driver left in the buffer (at most OUTPUT-LENGTH and
Information) and whether the driver completed the IRP."
  (nt-setup)
  (let* ((irp (nt-pool-allocate (+ #xD0 #x48) #x20707249 t))
         (buffer (nt-pool-allocate (max 1 (length input) output-length) #x66754249 t))
         (stack (+ irp #xD0))
         (driver (%word (+ device 8))))
    (dotimes (k (length input)) (%mem-set8 (+ buffer k) (aref input k)))
    (%mem-set16 irp 6)                                  ; IO_TYPE_IRP
    (%mem-set16 (+ irp 2) (+ #xD0 #x48))
    (%mem-set64 (+ irp #x18) buffer)                     ; AssociatedIrp.SystemBuffer
    (%mem-set8 (+ irp #x42) 1)                           ; StackCount
    (%mem-set8 (+ irp #x43) 1)                           ; CurrentLocation
    (%mem-set64 (+ irp #xB8) stack)                      ; Tail.Overlay.CurrentStackLocation
    (%mem-set8 stack #x0E)                               ; IRP_MJ_DEVICE_CONTROL
    (%mem-set32 (+ stack #x08) output-length)
    (%mem-set32 (+ stack #x10) (length input))
    (%mem-set32 (+ stack #x18) code)
    (%mem-set64 (+ stack #x28) device)
    (unwind-protect
         (let* ((status (nt-call (%word (+ driver #x70 (* 8 #x0E))) device irp))
                (completed (call-with-mutex *nt-lock*
                             (lambda ()
                               (prog1 (member irp *nt-completed-irps*)
                                 (setq *nt-completed-irps* (remove irp *nt-completed-irps*))))))
                (information (%word (+ irp #x38)))
                (count (min information output-length))
                (output (make-array count :element-type '(unsigned-byte 8))))
           (dotimes (k count) (setf (aref output k) (%mem-ref8 (+ buffer k))))
           (values status information output (and completed t)))
      (nt-pool-free buffer)
      (nt-pool-free irp))))

(defun nt-unload-driver (object)
  "Calls the DriverUnload routine of the DRIVER_OBJECT at OBJECT, if it set one; true if it did."
  (let ((unload (%word (+ object #x68))))
    (unless (zerop unload)
      (nt-call unload object)
      t)))

;;; ---- strings and memory (Rtl*)

(defun nt-rtl-copy-unicode-string (frame)
  "Copy a UNICODE_STRING up to the destination's capacity, updating Length and adding a NUL if it
fits."
  (let* ((destination (nt-argument frame 0))
         (source (nt-argument frame 1))
         (count (if (zerop source) 0 (min (%mem-ref16 source) (%mem-ref16 (+ destination 2)))))
         (to (%word (+ destination 8))))
    (dotimes (k count)
      (%mem-set8 (+ to k) (%mem-ref8 (+ (%word (+ source 8)) k))))
    (%mem-set16 destination count)
    (when (<= (+ count 2) (%mem-ref16 (+ destination 2)))
      (%mem-set16 (+ to count) 0))
    0))

(defun nt-rtl-equal-unicode-string (frame)
  "Return one for equal UNICODE_STRINGs, ignoring case when requested, or zero otherwise."
  (let ((a (nt-unicode-string (nt-argument frame 0)))
        (b (nt-unicode-string (nt-argument frame 1))))
    (if (if (logtest (nt-argument frame 2) #xFF) (string-equal a b) (string= a b)) 1 0)))

(defun nt-rtl-compare-memory (frame)
  "Count matching leading bytes of the two buffers up to the length in FRAME."
  (let ((a (nt-argument frame 0)) (b (nt-argument frame 1)) (n (nt-argument frame 2)))
    (do ((k 0 (+ k 1)))
        ((or (= k n) (/= (%mem-ref8 (+ a k)) (%mem-ref8 (+ b k)))) k))))

;;; ---- the export tables

(defparameter +nt-lisp-export-table+
  '(("ntoskrnl.exe" "DbgPrint" nt-dbg-print)
    ("ntoskrnl.exe" "DbgPrintEx" nt-dbg-print-ex)
    ("ntoskrnl.exe" "ExAllocatePoolWithTag" nt-ex-allocate-pool-with-tag)
    ("ntoskrnl.exe" "ExAllocatePool" nt-ex-allocate-pool)
    ("ntoskrnl.exe" "ExAllocatePool2" nt-ex-allocate-pool-2)
    ("ntoskrnl.exe" "ExFreePoolWithTag" nt-ex-free-pool)
    ("ntoskrnl.exe" "ExFreePool" nt-ex-free-pool)
    ("ntoskrnl.exe" "KeBugCheckEx" nt-ke-bug-check-ex)
    ("ntoskrnl.exe" "IoCreateDevice" nt-io-create-device)
    ("ntoskrnl.exe" "IoDeleteDevice" nt-io-delete-device)
    ("ntoskrnl.exe" "IofCompleteRequest" nt-iof-complete-request)
    ("ntoskrnl.exe" "RtlCopyUnicodeString" nt-rtl-copy-unicode-string)
    ("ntoskrnl.exe" "RtlEqualUnicodeString" nt-rtl-equal-unicode-string)
    ("ntoskrnl.exe" "RtlCompareMemory" nt-rtl-compare-memory)
    ("ntoskrnl.exe" "KeInitializeEvent" nt-ke-initialize-event)
    ("ntoskrnl.exe" "KeInitializeSemaphore" nt-ke-initialize-semaphore)
    ("ntoskrnl.exe" "KeReleaseSemaphore" nt-ke-release-semaphore)
    ("ntoskrnl.exe" "KeWaitForSingleObject" nt-ke-wait-for-single-object)
    ("ntoskrnl.exe" "KeDelayExecutionThread" nt-ke-delay-execution-thread)
    ("ntoskrnl.exe" "KeStallExecutionProcessor" nt-ke-stall-execution-processor)
    ("ntoskrnl.exe" "KeQueryPerformanceCounter" nt-ke-query-performance-counter)
    ("ntoskrnl.exe" "KeQuerySystemTimePrecise" nt-ke-query-system-time-precise)
    ("ntoskrnl.exe" "KeInitializeDpc" nt-ke-initialize-dpc)
    ("ntoskrnl.exe" "KeRemoveQueueDpc" nt-ke-remove-queue-dpc)
    ("ntoskrnl.exe" "KeInitializeTimer" nt-ke-initialize-timer)
    ("ntoskrnl.exe" "KeInitializeTimerEx" nt-ke-initialize-timer-ex)
    ("ntoskrnl.exe" "KeSetTimer" nt-ke-set-timer)
    ("ntoskrnl.exe" "KeSetTimerEx" nt-ke-set-timer-ex)
    ("ntoskrnl.exe" "KeCancelTimer" nt-ke-cancel-timer)
    ("ntoskrnl.exe" "IoConnectInterrupt" nt-io-connect-interrupt)
    ("ntoskrnl.exe" "IoDisconnectInterrupt" nt-io-disconnect-interrupt)
    ("ntoskrnl.exe" "MmMapIoSpace" nt-mm-map-io-space)
    ("ntoskrnl.exe" "MmUnmapIoSpace" nt-mm-unmap-io-space))
  "The personality's exports written in Lisp (T0 of WINDRV.md 5.2, so far): module, name and the
function, called with the export frame (NT-ARGUMENT reads its arguments), whose integer result
goes to RAX.")

(defparameter +nt-leaf-export-table+
  '(("ntoskrnl.exe" "memcpy" :memcpy)
    ("ntoskrnl.exe" "memmove" :memmove)
    ("ntoskrnl.exe" "RtlMoveMemory" :memmove)
    ("ntoskrnl.exe" "memset" :memset)
    ("ntoskrnl.exe" "RtlInitUnicodeString" :rtl-init-unicode-string)
    ("ntoskrnl.exe" "KeGetCurrentIrql" :irql-get)
    ("ntoskrnl.exe" "KfRaiseIrql" :irql-raise)
    ("ntoskrnl.exe" "KeRaiseIrqlToDpcLevel" :irql-raise-to-dpc)
    ("ntoskrnl.exe" "KeLowerIrql" :irql-lower)
    ("ntoskrnl.exe" "KfLowerIrql" :irql-lower)
    ("ntoskrnl.exe" "KeAcquireSpinLockRaiseToDpc" :spin-acquire-raise)
    ("ntoskrnl.exe" "KeReleaseSpinLock" :spin-release-lower)
    ("ntoskrnl.exe" "KeAcquireSpinLockAtDpcLevel" :spin-acquire)
    ("ntoskrnl.exe" "KeReleaseSpinLockFromDpcLevel" :spin-release)
    ("ntoskrnl.exe" "KeTryToAcquireSpinLockAtDpcLevel" :spin-try)
    ("ntoskrnl.exe" "KeSetEvent" :event-set)
    ("ntoskrnl.exe" "KeResetEvent" :event-reset)
    ("ntoskrnl.exe" "KeClearEvent" :event-clear)
    ("ntoskrnl.exe" "KeReadStateEvent" :event-read)
    ("ntoskrnl.exe" "KeReadStateTimer" :event-read)
    ("ntoskrnl.exe" "KeInsertQueueDpc" :dpc-insert)
    ("ntoskrnl.exe" "KeSynchronizeExecution" :sync-execute))
  "The leaf exports (WINDRV.md 4.3): module, name and the stub of +NT-STUB-CODE+.")

(defvar *nt-added-exports* '()
  "Exports NT-DEFINE-EXPORT added, (module name function), oldest first: made again at each boot.")


(defun nt-stub (name)
  "Return the installed address of bridge or leaf stub NAME, or NIL if absent."
  (cdr (assoc name *nt-stub-addresses*)))

(defun nt-export-stub-bytes (index stub common)
  "Encode a stub at STUB that loads INDEX into EAX and jumps to the shared handler at COMMON."
  ;; mov eax, INDEX; jmp COMMON
  (let ((relative (logand (- common (+ stub 10)) #xFFFFFFFF)))
    (list #xB8 (ldb (byte 8 0) index) (ldb (byte 8 8) index) (ldb (byte 8 16) index) (ldb (byte 8 24) index)
          #xE9 (ldb (byte 8 0) relative) (ldb (byte 8 8) relative) (ldb (byte 8 16) relative)
          (ldb (byte 8 24) relative))))

(defun nt-add-export (module name address)
  "Bind NAME to ADDRESS in MODULE's exports, replacing any previous binding of that exact name."
  (let ((entry (assoc module *nt-exports* :test #'string-equal)))
    (if entry
        (setf (cdr entry) (cons (cons name address) (remove name (cdr entry) :key #'car :test #'string=)))
        (push (list module (cons name address)) *nt-exports*))))

(defun nt-make-lisp-stubs (definitions)
  "Writes a stub for each (module name function) of DEFINITIONS into a new region, read and
execute once written, and enters them in the export tables.  Under *NT-LOCK*."
  (when definitions
    (let* ((region (make-memory-region (* 16 (length definitions))))
           (base (memory-region/address region)))
      (do ((d definitions (cdr d)) (at 0 (+ at 16)))
          ((null d))
        (destructuring-bind (module name function) (car d)
          (let ((index (fill-pointer *nt-lisp-exports*)))
            (vector-push-extend (cons name (if (symbolp function) (symbol-function function) function))
                                *nt-lisp-exports*)
            (replace-memory-region region (coerce (nt-export-stub-bytes index (+ base at) (nt-stub :export-common))
                                                  '(vector (unsigned-byte 8)))
                                   :start at)
            (nt-add-export module name (+ base at)))))
      (protect-memory-region region :read-execute)
      (push region *nt-stub-regions*))))


(defun nt-setup ()
  "Makes the stubs and the export tables, once a boot."
  (unless *nt-stub-addresses*
    (call-with-mutex *nt-lock*
      (lambda ()
        (unless *nt-stub-addresses*
          (let* ((stubs (make-memory-region 4096))
                 (base (memory-region/address stubs))
                 (at 0)
                 (addresses '()))
            (setq *nt-data* (make-memory-region 4096))
            (flet ((stub (name bytes)
                     (when (eq name :dpc-insert)  ; MOV R10, the data page
                       (setq bytes (copy-list bytes))
                       (dotimes (k 8)
                         (setf (nth (+ 2 k) bytes) (ldb (byte 8 (* 8 k)) (memory-region/address *nt-data*)))))
                     (replace-memory-region stubs (coerce bytes '(vector (unsigned-byte 8))) :start at)
                     (push (cons name (+ base at)) addresses)
                     (setq at (* 16 (ceiling (+ at (length bytes)) 16)))))
              (dolist (entry +nt-stub-code+) (stub (car entry) (cdr entry)))
              (stub :rtl-init-unicode-string +nt-rtl-init-unicode-string+))
            (protect-memory-region stubs :read-execute)
            (setq *nt-stub-regions* (list stubs)
                  *nt-exports* '()
                  *nt-lisp-exports* (make-array 32 :adjustable t :fill-pointer 0)
                  *nt-stub-addresses* addresses)
            (dolist (entry +nt-leaf-export-table+)
              (nt-add-export (first entry) (second entry) (nt-stub (third entry))))
            (nt-make-lisp-stubs (append +nt-lisp-export-table+ *nt-added-exports*))
            (setq *nt-dpc-thread* (make-thread #'nt-dpc-loop :name "NT DPCs")))))))
  t)

(defun nt-define-export (module name function)
  "Adds (or replaces) the export NAME of MODULE: FUNCTION, called with the export frame (read its
arguments with NT-ARGUMENT), returns the integer the driver gets in RAX.  Images loaded before keep
what they bound."
  (nt-setup)
  (call-with-mutex *nt-lock*
    (lambda ()
      (setq *nt-added-exports*
            (append (remove-if (lambda (d) (and (string-equal (first d) module) (string= (second d) name)))
                               *nt-added-exports*)
                    (list (list module name function))))
      (nt-make-lisp-stubs (list (list module name function)))))
  name)

(defun nt-resolve-import (module name)
  "The address an import of NAME (a string) from MODULE resolves to, or NIL (WINDRV.md 3.4)."
  (nt-setup)
  (let ((table (cdr (assoc module *nt-exports* :test #'string-equal))))
    (cdr (assoc name table :test #'string=))))

;;; ---- IRQL, dispatcher objects, DPCs, timers and interrupts (N2, D121; WINDRV.md 6.2-6.4)
;;;
;;; IRQL is CR8, as on Windows x64 (drivers read and write it inline): the kernel does not preempt
;;; a thread at DISPATCH_LEVEL or above, and the TPR masks device vectors by class.  Lisp runs at
;;; PASSIVE_LEVEL: EXPORT-COMMON keeps the driver's IRQL in the export frame and RESUME restores
;;; it.  Dispatcher objects keep their state in SignalState (the DISPATCHER_HEADER's word at +4),
;;; which leaf stubs change and a Lisp wait blocks on (%WAIT-WORD).  DPCs go onto a list in a page
;;; of the personality's (KeInsertQueueDpc is a leaf stub, so an ISR may call it) and run on the
;;; personality's DPC thread at DISPATCH_LEVEL, which also fires timers.  An interrupt connected by
;;; IoConnectInterrupt is served by a thread of its own that waits on the vector's counter (D47)
;;; and calls the service routine at its IRQL under the KINTERRUPT's spin lock.

(defstruct (nt-interrupt-state (:conc-name nt-interrupt-state/) (:predicate nt-interrupt-state?)
                               (:constructor make-nt-interrupt (object vector irql seen)))
  "A KINTERRUPT connection and its service thread. SEEN is the vector count at connection;
CALLS counts invocations of the service routine, which may serve several interrupts at once."
  (object nil :read-only t) (vector nil :read-only t) (irql nil :read-only t)
  (seen nil :read-only t) (stop nil) (thread nil) (calls 0))

(defun nt-cas32 (address old new)
  "Stores NEW in the 32-bit word at ADDRESS if it holds OLD, atomically; true if it did."
  (= 1 (djos-system::%lap ((:rcx address :raw) (:rax old :raw) (:rdx new :raw)) (:rax :raw)
         (lock (cmpxchg (@ :rcx) :edx))
         (mov :eax 0)
         (jne :changed)
         (mov :eax 1)
         (:label :changed))))

(defun nt-cas64 (address old new)
  "Stores NEW in the 64-bit word at ADDRESS if it holds OLD, atomically; true if it did."
  (= 1 (djos-system::%lap ((:rcx address :raw) (:rax old :raw) (:rdx new :raw)) (:rax :raw)
         (lock (cmpxchg (@ :rcx) :rdx))
         (mov :eax 0)
         (jne :changed)
         (mov :eax 1)
         (:label :changed))))

(defun nt-swap64 (address new)
  "Stores NEW in the 64-bit word at ADDRESS atomically; returns what it held (an address)."
  (djos-system::%lap ((:rcx address :raw) (:rax new :raw)) (:rax :raw)
    (xchg (@ :rcx) :rax)))

(defun nt-wake ()
  "Counts the DPC thread's wake word up, so it looks at its DPCs and timers again."
  (djos-system::%lap ((:rcx (+ (memory-region/address *nt-data*) 8) :raw) (:rax 1 :raw)) nil
    (lock (xadd (@ :rcx) :eax))))

(defun nt-now ()
  "Return the current time in the internal real-time units used for NT deadlines."
  (get-internal-real-time))

(defun nt-ticks-until (deadline)
  "Timer ticks (1000 a second) until DEADLINE (internal real time), at least 1 and at most 10."
  (max 1 (min 10 (ceiling (* 1000 (- deadline (nt-now))) internal-time-units-per-second))))

(defun nt-system-time ()
  "Windows system time: 100 ns units since 1601."
  (* 10000000 (+ (get-universal-time) 9435484800)))

(defun nt-due (time)
  "The internal real time a Windows due time TIME (signed: negative relative in 100 ns units,
else absolute system time) stands for."
  (+ (nt-now)
     (ceiling (* (if (minusp time) (- time) (max 0 (- time (nt-system-time))))
                 internal-time-units-per-second)
              10000000)))

(defun nt-timeout (pointer)
  "The deadline a wait's PLARGE_INTEGER timeout stands for; NIL without one."
  (if (zerop pointer) nil (nt-due (nt-signed (%word pointer)))))

;;; dispatcher objects

(defun nt-header (object type size state)
  "Initialize OBJECT's dispatcher header with TYPE, SIZE in 32-bit words, STATE and an empty wait
list."
  (%mem-set8 object type)
  (%mem-set8 (+ object 1) 0)
  (%mem-set8 (+ object 2) size)                         ; in 32-bit words
  (%mem-set8 (+ object 3) 0)
  (%mem-set32 (+ object 4) state)
  (%mem-set64 (+ object 8) (+ object 8))                ; WaitListHead: empty
  (%mem-set64 (+ object 16) (+ object 8)))

(defun nt-ke-initialize-event (frame)
  "Initialize a notification or synchronization event with the requested initial signal state."
  ;; NotificationEvent 0, SynchronizationEvent 1
  (nt-header (nt-argument frame 0) (logand (nt-argument frame 1) 1) 6 (if (logtest (nt-argument frame 2) #xFF) 1 0))
  0)

(defun nt-ke-initialize-semaphore (frame)
  "Set up a semaphore with the initial count and maximum count in FRAME."
  (let ((semaphore (nt-argument frame 0)))
    (nt-header semaphore 5 8 (logand (nt-argument frame 1) #xFFFFFFFF))
    (%mem-set32 (+ semaphore #x18) (logand (nt-argument frame 2) #xFFFFFFFF))   ; Limit
    0))

(defun nt-ke-release-semaphore (frame)
  "Atomically add the adjustment and return the previous count; bug check if the limit would be
exceeded."
  (let ((state (+ (nt-argument frame 0) 4))
        (adjustment (logand (nt-argument frame 2) #xFFFFFFFF)))
    (let next ()
      (let ((count (%mem-ref32 state)))
        (when (> (+ count adjustment) (%mem-ref32 (+ (nt-argument frame 0) #x18)))
          (signal-nt-bugcheck #x40 (nt-argument frame 0) count adjustment 0))   ; SEMAPHORE_LIMIT_EXCEEDED
        (if (nt-cas32 state count (+ count adjustment)) count (next))))))

(defun nt-consume (object)
  "Satisfies a wait on OBJECT if it is signalled (taking what a synchronization object gives);
true if it did."
  (let ((state (+ object 4)))
    (case (%mem-ref8 object)
      ((0 8) (/= 0 (%mem-ref32 state)))               ; notification events and timers
      ((1 9) (let next ()                               ; synchronization events and timers
               (let ((s (%mem-ref32 state)))
                 (cond ((zerop s) nil)
                       ((nt-cas32 state s 0) t)
                       (t (next))))))
      (5 (let next ()                                   ; semaphores
           (let ((s (%mem-ref32 state)))
             (cond ((zerop s) nil)
                   ((nt-cas32 state s (- s 1)) t)
                   (t (next))))))
      (t (error "DJOS cannot wait for a dispatcher object of type ~D" (%mem-ref8 object))))))

(defun nt-wait (object deadline)
  "Waits until OBJECT is signalled (STATUS_SUCCESS, consuming it) or DEADLINE passes
(STATUS_TIMEOUT)."
  (let next ()
    (cond ((nt-consume object) 0)
          ((and deadline (>= (nt-now) deadline)) #x102)
          (t (%wait-word (+ object 4) (%mem-ref32 (+ object 4)) (if deadline (nt-ticks-until deadline) 10))
             (next)))))

(defun nt-ke-wait-for-single-object (frame)
  "Wait for the dispatcher object in FRAME using its optional timeout and return the wait status."
  (nt-wait (nt-argument frame 0) (nt-timeout (nt-argument frame 4))))

(defun nt-ke-delay-execution-thread (frame)
  "Block the calling thread until the Windows interval or absolute deadline in FRAME expires."
  (let ((deadline (nt-timeout (nt-argument frame 2))))
    (when deadline
      (do () ((>= (nt-now) deadline))
        (%wait-word (interrupt-counter-address 0) (interrupt-count 0) (nt-ticks-until deadline))))
    0))

(defun nt-ke-stall-execution-processor (frame)
  "Busy-wait on the timestamp counter for the requested number of microseconds."
  (let* ((per-ms (max 1 (interrupt-field #.(djos-constants:interrupt-offset :tsc-per-ms))))
         (end (+ (read-tsc) (ceiling (* (logand (nt-argument frame 0) #xFFFFFFFF) per-ms) 1000))))
    (do () ((>= (read-tsc) end)))
    0))

(defun nt-ke-query-performance-counter (frame)
  "Return the timestamp counter and optionally store its calibrated frequency in ticks per second."
  (let ((frequency (nt-argument frame 0)))
    (unless (zerop frequency)
      (%mem-set64 frequency (* 1000 (interrupt-field #.(djos-constants:interrupt-offset :tsc-per-ms)))))
    (read-tsc)))

(defun nt-ke-query-system-time-precise (frame)
  "Store the current Windows time in 100 ns units at the address supplied by the caller."
  (%mem-set64 (nt-argument frame 0) (nt-system-time))
  0)

;;; DPCs

(defun nt-ke-initialize-dpc (frame)
  "Initialize an unqueued medium-importance DPC with the supplied deferred routine and context."
  (let ((dpc (nt-argument frame 0)))
    (%mem-set8 dpc #x13)                                ; DpcObject
    (%mem-set8 (+ dpc 1) 1)                             ; MediumImportance
    (%mem-set16 (+ dpc 2) 0)
    (%mem-set32 (+ dpc 4) 0)
    (%mem-set64 (+ dpc 8) 0)                            ; DpcListEntry
    (%mem-set64 (+ dpc #x10) 0)
    (%mem-set64 (+ dpc #x18) (nt-argument frame 1))     ; DeferredRoutine
    (%mem-set64 (+ dpc #x20) (nt-argument frame 2))     ; DeferredContext
    (%mem-set64 (+ dpc #x28) 0)
    (%mem-set64 (+ dpc #x30) 0)
    (%mem-set64 (+ dpc #x38) 0)                         ; DpcData: 0 not queued, 1 queued, 2 removed
    0))

(defun nt-ke-remove-queue-dpc (frame)
  "Mark a queued DPC for the worker to skip; return one if the mark was set, zero otherwise."
  ;; the DPC thread skips a removed DPC (and only then can it be queued again)
  (if (nt-cas64 (+ (nt-argument frame 0) #x38) 1 2) 1 0))

(defun nt-call-dpc (dpc argument-1 argument-2)
  "Call DPC's routine at DISPATCH_LEVEL with its context and both arguments, logging any error."
  (handler-case (nt-call-at 2 (%word (+ dpc #x18)) dpc (%word (+ dpc #x20)) argument-1 argument-2)
    (error (c) (nt-message (format nil "DJOS: a DPC (routine #x~X) failed: ~A" (%word (+ dpc #x18)) c)))))

(defun nt-run-dpcs ()
  "Detach the pending DPC list and serve it oldest first, releasing cancelled entries without
calling them."
  (let ((dpcs '()))
    ;; the list, oldest first; each DPC's fields read before its DpcData lets it be queued again
    (do ((dpc (nt-swap64 (memory-region/address *nt-data*) 0) (%word (+ dpc 8))))
        ((zerop dpc))
      (push (list dpc (%word (+ dpc #x28)) (%word (+ dpc #x30))) dpcs))
    (dolist (entry dpcs)
      (destructuring-bind (dpc argument-1 argument-2) entry
        (if (nt-cas64 (+ dpc #x38) 1 0)
            (nt-call-dpc dpc argument-1 argument-2)
            (nt-cas64 (+ dpc #x38) 2 0))))))

;;; timers (KTIMER: the header, DueTime +#x18, Dpc +#x30, Period +#x3C)

(defun nt-ke-initialize-timer (frame)
  "Initialize an unsignalled notification timer with no associated DPC."
  (nt-header (nt-argument frame 0) 8 16 0)            ; NotificationTimer
  (%mem-set64 (+ (nt-argument frame 0) #x30) 0)
  0)

(defun nt-ke-initialize-timer-ex (frame)
  "Initialize an unsignalled timer of the requested kind and clear its DPC pointer."
  (nt-header (nt-argument frame 0) (+ 8 (logand (nt-argument frame 1) 1)) 16 0)
  (%mem-set64 (+ (nt-argument frame 0) #x30) 0)
  0)

(defun nt-cancel-timer (timer)
  "Remove TIMER from the pending list and return true if it was scheduled."
  (call-with-mutex *nt-lock*
    (lambda ()
      (let ((entry (find timer *nt-timers* :key #'second)))
        (setq *nt-timers* (remove entry *nt-timers*))
        (and entry t)))))

(defun nt-ke-set-timer-ex (frame)
  "Arm the timer with an optional DPC and millisecond period; return one if it was already set, else
zero."
  (let* ((timer (nt-argument frame 0))
         (due (nt-due (nt-signed (nt-argument frame 1))))
         (period (logand (nt-argument frame 2) #xFFFFFFFF))
         (was-set (nt-cancel-timer timer)))
    (%mem-set32 (+ timer 4) 0)
    (%mem-set64 (+ timer #x30) (nt-argument frame 3))
    (%mem-set32 (+ timer #x3C) period)
    (call-with-mutex *nt-lock*
      (lambda ()
        (setq *nt-timers* (merge 'list *nt-timers* (list (list due timer period)) #'< :key #'first))))
    (nt-wake)
    (if was-set 1 0)))

(defun nt-ke-set-timer (frame)
  "Schedule a one-shot timer with an optional DPC; return one if it replaced a pending timer, else
zero."
  ;; KeSetTimer (timer, due, dpc): KeSetTimerEx without a period
  (let* ((timer (nt-argument frame 0))
         (due (nt-due (nt-signed (nt-argument frame 1))))
         (was-set (nt-cancel-timer timer)))
    (%mem-set32 (+ timer 4) 0)
    (%mem-set64 (+ timer #x30) (nt-argument frame 2))
    (%mem-set32 (+ timer #x3C) 0)
    (call-with-mutex *nt-lock*
      (lambda ()
        (setq *nt-timers* (merge 'list *nt-timers* (list (list due timer 0)) #'< :key #'first))))
    (nt-wake)
    (if was-set 1 0)))

(defun nt-ke-cancel-timer (frame)
  "Cancel the timer specified in FRAME, returning one if it was pending or zero otherwise."
  (if (nt-cancel-timer (nt-argument frame 0)) 1 0))

(defun nt-run-timers ()
  "Signal due timers and invoke their DPCs, rescheduling periodic timers from their previous
deadlines."
  (let next ()
    (let ((entry (call-with-mutex *nt-lock*
                   (lambda ()
                     (let ((first (first *nt-timers*)))
                       (when (and first (<= (first first) (nt-now)))
                         (pop *nt-timers*)
                         (when (plusp (third first))       ; periodic: due again a period later
                           (setq *nt-timers*
                                 (merge 'list *nt-timers*
                                        (list (list (+ (first first) (ceiling (* (third first) internal-time-units-per-second) 1000))
                                                    (second first) (third first)))
                                        #'< :key #'first)))
                         first))))))
      (when entry
        (let* ((timer (second entry)) (dpc (%word (+ timer #x30))))
          (%mem-set32 (+ timer 4) 1)
          (unless (zerop dpc) (nt-call-dpc dpc 0 0)))
        (next)))))

(defun nt-dpc-loop ()
  "Service DPCs and timers repeatedly, waiting on the wake word between passes."
  (let ((wake (+ (memory-region/address *nt-data*) 8)))
    (let next ()
      (let ((seen (%mem-ref32 wake)))
        (nt-run-dpcs)
        (nt-run-timers)
        (let ((due (first (first *nt-timers*))))
          (%wait-word wake seen (if due (nt-ticks-until due) 10)))
        (next)))))

;;; interrupts

(defun nt-interrupt-loop (interrupt)
  "Run INTERRUPT's service routine at its IRQL when the vector count changes, until disconnected."
  ;; SEEN is the count when the interrupt was connected: one that arrives before this thread runs
  ;; is served too
  (let* ((vector (nt-interrupt-state/vector interrupt))
         (seen (nt-interrupt-state/seen interrupt)))
    (do () ((nt-interrupt-state/stop interrupt))
      (let ((count (interrupt-count vector)))
        (if (= count seen)
            (%wait-word (interrupt-counter-address vector) (logand count #xFFFFFFFF) 10)
            (progn
              (setq seen count)
              (incf (nt-interrupt-state/calls interrupt))
              (handler-case (nt-call-at (nt-interrupt-state/irql interrupt) (nt-stub :isr-call)
                                        (nt-interrupt-state/object interrupt))
                (error (c) (nt-message (format nil "DJOS: an interrupt service routine failed: ~A" c))))))))))

(defun nt-io-connect-interrupt (frame)
  "Create a KINTERRUPT and start a thread to serve its vector; write the object address and return
NTSTATUS."
  ;; (InterruptObject*, ServiceRoutine, ServiceContext, SpinLock, Vector, Irql, SynchronizeIrql,
  ;;  InterruptMode, ShareVector, ProcessorEnableMask, FloatingSave): VECTOR is a vector of this
  ;; system's that the device's interrupts arrive on (N3's resources will give it)
  (let* ((vector (logand (nt-argument frame 4) #xFF))
         (irql (logand (nt-argument frame 5) #xFF))
         (object (nt-pool-allocate #x80 #x746E4949 t)))
    (if (zerop object)
        #xC000009A
        (let ((interrupt (make-nt-interrupt object vector irql (interrupt-count vector))))
          (%mem-set8 object #x16)                       ; InterruptObject
          (%mem-set64 (+ object #x10) (max irql (logand (nt-argument frame 6) #xFF)))
          (%mem-set64 (+ object #x18) (nt-argument frame 1))
          (%mem-set64 (+ object #x20) (nt-argument frame 2))
          (%mem-set64 (+ object #x28) vector)
          (%mem-set64 (+ object #x30) irql)
          (call-with-mutex *nt-lock* (lambda () (push (cons object interrupt) *nt-interrupts*)))
          (setf (nt-interrupt-state/thread interrupt)
                (make-thread #'nt-interrupt-loop :name "NT interrupt" :arguments (list interrupt)))
          (%mem-set64 (nt-argument frame 0) object)
          0))))

(defun nt-io-disconnect-interrupt (frame)
  "Remove the interrupt registration, stop and join its service thread, then free the KINTERRUPT."
  (let* ((object (nt-argument frame 0))
         (interrupt (call-with-mutex *nt-lock*
                      (lambda ()
                        (let ((entry (assoc object *nt-interrupts*)))
                          (setq *nt-interrupts* (remove entry *nt-interrupts*))
                          (cdr entry))))))
    (when interrupt
      (setf (nt-interrupt-state/stop interrupt) t)
      (join-thread (nt-interrupt-state/thread interrupt) :default nil)
      (nt-pool-free object))
    0))

(defun nt-interrupt-calls (object)
  "How often the service routine of the KINTERRUPT at OBJECT was called."
  (let ((interrupt (cdr (assoc object (call-with-mutex *nt-lock* (lambda () (copy-list *nt-interrupts*)))))))
    (and interrupt (nt-interrupt-state/calls interrupt))))

(defun nt-mm-map-io-space (frame)
  "Map the requested physical device range uncached at its own address, ignoring the cache type."
  ;; (PhysicalAddress, NumberOfBytes, CacheType): device memory is mapped uncached at its own address
  (%map-mmio (nt-argument frame 0) (max 1 (nt-argument frame 1))))

(defun nt-mm-unmap-io-space (frame)
  "Leave the identity mapping of device memory in place and return zero."
  (declare (ignore frame)) 0)
