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
  (:report (lambda (c s) (format s "Cannot load the driver ~A: ~A" (nt-load-error-name c) (nt-load-error-problem c)))))

(defun %nt-fail (name control &rest arguments)
  (error 'nt-load-error :name name :problem (apply #'format nil control arguments)))

;;; ---- the PE file

(defstruct (nt-section (:constructor %make-nt-section (name rva size raw-offset raw-size characteristics)))
  name rva size raw-offset raw-size characteristics)

(defstruct (nt-pe (:constructor %make-nt-pe))
  image-base image-size headers-size entry-rva subsystem characteristics sections
  directories)                          ; a vector of 16 (rva . size)

(defun %nt-ascii (octets start &optional (end (length octets)))
  "The ASCII string at START of OCTETS, up to a zero byte or END."
  (let ((stop (or (position 0 octets :start start :end end) end)))
    (map 'string #'code-char (subseq octets start stop))))

(defun nt-parse-pe (octets &optional (name "driver"))
  "The headers of the PE32+ image OCTETS, as an NT-PE; signals NT-LOAD-ERROR for anything else."
  (unless (and (> (length octets) #x200) (= (%u16 octets 0) #x5A4D))
    (%nt-fail name "not a PE file (no MZ header)"))
  (let ((pe (%u32 octets #x3C)))
    (unless (and (< (+ pe 24) (length octets)) (= (%u32 octets pe) #x4550))
      (%nt-fail name "not a PE file (no PE signature)"))
    (let* ((machine (%u16 octets (+ pe 4)))
           (count (%u16 octets (+ pe 6)))
           (optional-size (%u16 octets (+ pe 20)))
           (characteristics (%u16 octets (+ pe 22)))
           (optional (+ pe 24))
           (magic (%u16 octets optional)))
      (unless (= machine #x8664) (%nt-fail name "machine ~X, not x86-64" machine))
      (unless (= magic #x20B) (%nt-fail name "optional header magic ~X, not PE32+" magic))
      (let ((directories (make-array 16 :initial-element nil))
            (count-of-directories (min 16 (%u32 octets (+ optional 108)))))
        (dotimes (k count-of-directories)
          (let ((at (+ optional 112 (* 8 k))))
            (setf (aref directories k) (cons (%u32 octets at) (%u32 octets (+ at 4))))))
        (%make-nt-pe
         :image-base (%u64 octets (+ optional 24))
         :image-size (%u32 octets (+ optional 56))
         :headers-size (%u32 octets (+ optional 60))
         :entry-rva (%u32 octets (+ optional 16))
         :subsystem (%u16 octets (+ optional 68))
         :characteristics characteristics
         :directories directories
         :sections (let ((sections '()))
                     (dotimes (k count (nreverse sections))
                       (let ((at (+ optional optional-size (* 40 k))))
                         (push (%make-nt-section (%nt-ascii octets at (+ at 8))
                                                 (%u32 octets (+ at 12)) (%u32 octets (+ at 8))
                                                 (%u32 octets (+ at 20)) (%u32 octets (+ at 16))
                                                 (%u32 octets (+ at 36)))
                               sections)))))))))

(defun %nt-directory (pe index)
  "The (rva . size) of data directory INDEX of PE, or NIL when it is empty."
  (let ((d (aref (nt-pe-directories pe) index)))
    (and d (plusp (car d)) (plusp (cdr d)) d)))

;;; ---- the stubs
;;;
;;; The machine code of the bridge (ENTER, RESUME, EXPORT-COMMON, below) and of the leaf exports,
;;; by name: clc-programs.lisp NT-BRIDGE-LAP is their source (CLC test NT-BRIDGE-GOLDEN-BYTES).  The
;;; absolute addresses in them are the interrupt state's :CARD-BASE and :HEAP-NEXT, the offset
;;; #x68 thread field :FOREIGN-SP and #x18 CPU field :CURRENT-THREAD.

(defparameter %+nt-stub-code+
  '((:enter #x55 #x49 #x89 #x65 #x68 #x4C #x89 #xD4 #x48 #x83 #xE4 #xF0 #x48 #x83 #xEC #x20 #xFF
            #xD0 #x65 #x4C #x8B #x2C #x25 #x18 #x0 #x0 #x0 #x4C #x8B #x24 #x25 #xE8 #x30 #x0 #xF
            #xFC #x49 #x8B #x65 #x68 #x49 #xC7 #x45 #x68 #x0 #x0 #x0 #x0 #x89 #xC0 #x48 #xD1 #xE0
            #x5D #xC3)
    (:resume #x55 #x49 #x89 #x65 #x68 #x48 #x89 #xC4 #x48 #x89 #xC8 #x48 #x83 #xC4 #x30 #x48 #xF #xAE
             #xC #x24 #x48 #x81 #xC4 #x8 #x2 #x0 #x0 #x41 #x5F #x41 #x5E #x41 #x5D #x41 #x5C #x5E
             #x5F #x5D #x5B #xC3)
    (:export-common #x53 #x55 #x57 #x56 #x41 #x54 #x41 #x55 #x41 #x56 #x41 #x57 #x48 #x81 #xEC #x8 #x2 #x0
                    #x0 #x48 #xF #xAE #x4 #x24 #x48 #x83 #xEC #x30 #x48 #x89 #x4 #x24 #x48 #x89 #x4C #x24
                    #x8 #x48 #x89 #x54 #x24 #x10 #x4C #x89 #x44 #x24 #x18 #x4C #x89 #x4C #x24 #x20 #xFC #x65
                    #x4C #x8B #x2C #x25 #x18 #x0 #x0 #x0 #x4C #x8B #x24 #x25 #xE8 #x30 #x0 #xF #x4C #x8B
                    #x3C #x25 #x60 #x30 #x0 #xF #x48 #x8D #x44 #x24 #x1 #x49 #x8B #x65 #x68 #x49 #xC7 #x45
                    #x68 #x0 #x0 #x0 #x0 #x5D #xC3)
    (:memcpy #x57 #x56 #x48 #x89 #xC8 #x48 #x89 #xCF #x48 #x89 #xD6 #x4C #x89 #xC1 #xF3 #xA4 #x5E
             #x5F #xC3)
    (:memmove #x57 #x56 #x48 #x89 #xC8 #x48 #x89 #xCF #x48 #x89 #xD6 #x4C #x89 #xC1 #x48 #x39 #xF7
              #x76 #x1F #x49 #x89 #xF1 #x49 #x1 #xC9 #x4C #x39 #xCF #x73 #x14 #x48 #x1 #xCE #x48 #x83
              #xEE #x1 #x48 #x1 #xCF #x48 #x83 #xEF #x1 #xFD #xF3 #xA4 #xFC #xEB #x2 #xF3 #xA4 #x5E
              #x5F #xC3)
    (:memset #x57 #x49 #x89 #xC9 #x48 #x89 #xCF #x89 #xD0 #x4C #x89 #xC1 #xF3 #xAA #x4C #x89 #xC8
             #x5F #xC3)
    (:irql-passive #x31 #xC0 #xC3)
    (:invalid-request #xB8 #x10 #x0 #x0 #xC0 #xC3)))

(defparameter %+nt-rtl-init-unicode-string+
  ;; RtlInitUnicodeString (RCX = the UNICODE_STRING, RDX = the string or NULL): Length the bytes
  ;; before its zero, MaximumLength two more, Buffer the string; all zero for NULL
  '(#x31 #xC0  #x48 #x85 #xD2  #x74 #x1C
    #x66 #x83 #x3C #x02 #x00  #x74 #x06  #x48 #x83 #xC0 #x02  #xEB #xF3
    #x66 #x89 #x01  #x83 #xC0 #x02  #x66 #x89 #x41 #x02  #x48 #x89 #x51 #x08  #xC3
    #x48 #x89 #x01  #x48 #x89 #x41 #x08  #xC3))

(defvar %*nt-exports* '()
  "The personality's exports: (module-name (export-name . address) ...), modules compared without
case, names with it.")

(defvar %*nt-images* '() "The images loaded, newest first.")
(defvar %*nt-stub-addresses* '() "(stub name . address) of the bridge's and the leaf exports' stubs.")
(defvar %*nt-lisp-exports* nil "The Lisp exports' functions, by the index their stub passes.")
(defvar %*nt-stub-regions* '() "The regions holding stubs.")

;;; ---- loading

(defstruct (nt-image (:constructor %make-nt-image))
  name pe region base entry imports)    ; imports: ((module . name) . address)

(defun nt-image-protection (image rva)
  "The protection of IMAGE's page holding RVA (:READ, :READ-WRITE, :READ-EXECUTE ...)."
  (memory-region-protection (nt-image-region image) rva))

(defun %nt-section-protection (characteristics)
  (cond ((logtest characteristics #x20000000) :read-execute)  ; IMAGE_SCN_MEM_EXECUTE
        ((logtest characteristics #x80000000) :read-write)    ; IMAGE_SCN_MEM_WRITE
        (t :read)))

(defun %nt-relocate (name pe base)
  "Applies PE's base relocations for the image laid out at BASE."
  (let ((delta (- base (nt-pe-image-base pe)))
        (directory (%nt-directory pe 5)))
    (when directory
      (let ((at (car directory)) (end (+ (car directory) (cdr directory))))
        (do () ((>= at end))
          (let ((page (%mem-ref32 (+ base at))) (size (%mem-ref32 (+ base at 4))))
            (when (< size 8) (%nt-fail name "a base relocation block of ~D bytes" size))
            (do ((entry (+ at 8) (+ entry 2))) ((>= entry (+ at size)))
              (let* ((word (%mem-ref16 (+ base entry)))
                     (kind (ash word -12))
                     (target (+ base page (logand word #xFFF))))
                (case kind
                  (0)                   ; IMAGE_REL_BASED_ABSOLUTE: padding
                  (3 (%mem-set32 target (logand (+ (%mem-ref32 target) delta) #xFFFFFFFF)))
                  (10 (%mem-set64 target (logand (+ (%word target) delta) #xFFFFFFFFFFFFFFFF)))
                  (t (%nt-fail name "base relocation type ~D" kind)))))
            (incf at size)))))))

(defun %nt-bind-imports (name pe base)
  "Fills PE's import address tables at BASE; returns the imports, ((module . name) . address).
Signals NT-LOAD-ERROR naming every import the personality lacks."
  (let ((directory (%nt-directory pe 1)) (bound '()) (missing '()))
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
      (%nt-fail name "missing import~P ~{~A~^, ~}" (length missing) (reverse missing)))
    (nreverse bound)))

(defun nt-load-image (octets &key (name "driver"))
  "Loads the PE32+ driver image OCTETS (WINDRV.md 3): a region of its image size with headers and
sections at their RVAs, relocated, imports bound, sections protected; returns an NT-IMAGE."
  (%nt-setup)
  (let* ((pe (nt-parse-pe octets name)))
    (unless (= (nt-pe-subsystem pe) 1)
      (%nt-fail name "subsystem ~D, not NATIVE" (nt-pe-subsystem pe)))
    (let* ((region (make-memory-region (nt-pe-image-size pe)))
           (base (memory-region-address region)))
      (handler-bind ((error (lambda (c) (declare (ignore c)) (destroy-memory-region region))))
        (replace-memory-region region (subseq octets 0 (min (length octets) (nt-pe-headers-size pe))))
        (dolist (section (nt-pe-sections pe))
          (let ((size (min (nt-section-raw-size section) (nt-section-size section))))
            (when (> (+ (nt-section-rva section) (max size (nt-section-size section))) (nt-pe-image-size pe))
              (%nt-fail name "section ~A lies past the image's end" (nt-section-name section)))
            (when (plusp size)
              (replace-memory-region region (subseq octets (nt-section-raw-offset section)
                                                    (+ (nt-section-raw-offset section) size))
                                     :start (nt-section-rva section)))))
        (%nt-relocate name pe base)
        (let ((imports (%nt-bind-imports name pe base)))
          (protect-memory-region region :read :start 0 :end (nt-pe-headers-size pe))
          (dolist (section (nt-pe-sections pe))
            (when (plusp (nt-section-size section))
              (protect-memory-region region (%nt-section-protection (nt-section-characteristics section))
                                     :start (nt-section-rva section)
                                     :end (+ (nt-section-rva section) (nt-section-size section)))))
          (let ((image (%make-nt-image :name name :pe pe :region region :base base
                                       :entry (+ base (nt-pe-entry-rva pe)) :imports imports)))
            (push image %*nt-images*)
            image))))))

;;; ---- starting a driver

(defun %nt-utf16-into (region offset string)
  "Writes STRING as UTF-16 with a zero after it at OFFSET of REGION; returns its length in bytes."
  (dotimes (k (length string))
    (setf (memory-region-ref16 region (+ offset (* 2 k))) (char-code (char string k))))
  (setf (memory-region-ref16 region (+ offset (* 2 (length string)))) 0)
  (* 2 (length string)))

(defun nt-start-driver (image)
  "Builds IMAGE's DRIVER_OBJECT (with its DRIVER_EXTENSION, name and registry path) and calls its
DriverEntry; returns the NTSTATUS and the DRIVER_OBJECT's address."
  (%nt-setup)
  (let* ((objects (make-memory-region 4096))
         (object (memory-region-address objects))
         (extension (+ object #x150))
         (name (format nil "\\Driver\\~A" (nt-image-name image)))
         (path (format nil "\\Registry\\Machine\\System\\CurrentControlSet\\Services\\~A" (nt-image-name image)))
         (name-bytes (%nt-utf16-into objects #x400 name))
         (path-bytes (%nt-utf16-into objects #x800 path)))
    (setf (memory-region-ref16 objects 0) 4             ; IO_TYPE_DRIVER
          (memory-region-ref16 objects 2) #x150)
    (%mem-set64 (+ object #x18) (nt-image-base image))  ; DriverStart
    (%mem-set32 (+ object #x20) (nt-pe-image-size (nt-image-pe image)))
    (%mem-set64 (+ object #x30) extension)
    (setf (memory-region-ref16 objects #x38) name-bytes ; DriverName
          (memory-region-ref16 objects #x3A) (+ name-bytes 2))
    (%mem-set64 (+ object #x40) (+ object #x400))
    (%mem-set64 (+ object #x58) (nt-image-entry image)) ; DriverInit
    (dotimes (k 28)                                     ; MajorFunction
      (%mem-set64 (+ object #x70 (* 8 k)) (%nt-stub :invalid-request)))
    (%mem-set64 extension object)                       ; DRIVER_EXTENSION.DriverObject
    ;; the registry path, a UNICODE_STRING at #x200
    (setf (memory-region-ref16 objects #x200) path-bytes
          (memory-region-ref16 objects #x202) (+ path-bytes 2))
    (%mem-set64 (+ object #x208) (+ object #x800))
    (values (nt-call (nt-image-entry image) object (+ object #x200)) object)))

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

(defvar %*nt-lock* (make-mutex :name "NT personality")
  "Guards the stubs, the export tables, the alien stacks, the pool and the device list.")

(defvar %*nt-alien-stacks* '() "(thread . region): each thread's alien stack, made by its first call.")

(defvar %*nt-frame* nil
  "Bound, while a Lisp export runs, to its frame on the alien stack: a driver this thread calls
meanwhile runs below it.")

(defconstant %+nt-alien-stack-bytes+ (* 128 1024)
  "An alien stack (WINDRV.md 4.4 asks 64 KiB for the driver; interrupts land on it too).")

(defun %nt-alien-top ()
  "Where the next driver call of this thread starts its stack."
  (or %*nt-frame*
      (let ((thread (current-thread)))
        (call-with-mutex %*nt-lock*
          (lambda ()
            (let ((region (cdr (assoc thread %*nt-alien-stacks*))))
              (unless region
                (setq region (make-memory-region %+nt-alien-stack-bytes+))
                (push (cons thread region) %*nt-alien-stacks*))
              (+ (memory-region-address region) %+nt-alien-stack-bytes+)))))))

(defun %nt-signed (value)
  "VALUE, an integer of 64 bits signed or unsigned, as a signed one (what a register holds)."
  (cond ((null value) 0)
        ((eq value t) 1)
        ((>= value (ash 1 63)) (- value (ash 1 64)))
        (t value)))

(defun %nt-enter (function a b c d top)
  (djos-system::%lap ((:rax function :raw) (:rcx a :raw) (:rdx b :raw) (:r8 c :raw) (:r9 d :raw)
                      (:r10 top :raw) (:r11 (%nt-stub :enter) :raw))
      (:rax :raw :pa nil)
    (call :r11)))

(defun %nt-resume (frame result)
  (djos-system::%lap ((:rax frame :raw) (:rcx result :raw) (:r11 (%nt-stub :resume) :raw))
      (:rax :raw :pa nil)
    (call :r11)))

(defun nt-argument (frame index)
  "Argument INDEX (from 0) of the export call whose frame is FRAME, as a 64-bit unsigned integer:
the first four from the registers the stub saved, the rest from the driver's stack."
  (%word (if (< index 4)
             (+ frame 8 (* 8 index))
             (+ frame 672 (* 8 (- index 4))))))

(defun %nt-run (value)
  "Runs a driver from what ENTER or RESUME returned until its function returns; serves its calls of
Lisp exports meanwhile.  Returns the function's 32-bit result."
  (loop
    (when (evenp value) (return (ash value -1)))
    (let* ((frame (- value 1))
           (function (aref %*nt-lisp-exports* (%mem-ref32 frame)))
           (result (let ((%*nt-frame* frame))
                     (%nt-signed (funcall function frame)))))
      (setq value (%nt-resume frame result)))))

(defun nt-call (function &optional (a 0) (b 0) (c 0) (d 0))
  "Calls the Microsoft x64 FUNCTION (an address) with up to four integer arguments on this thread's
alien stack; returns RAX's low 32 bits (an NTSTATUS, say) as an unsigned integer."
  (%nt-setup)
  (%nt-run (%nt-enter function (%nt-signed a) (%nt-signed b) (%nt-signed c) (%nt-signed d)
                      (%nt-alien-top))))

;;; ---- strings in driver memory

(defun %nt-ascii-at (address &optional (limit 4096))
  (if (zerop address)
      "(null)"
      (with-output-to-string (s)
        (do ((a address (+ a 1)) (n 0 (+ n 1)))
            ((or (= n limit) (zerop (%mem-ref8 a))))
          (write-char (code-char (%mem-ref8 a)) s)))))

(defun %nt-utf16-at (address &optional count)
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
      (%nt-utf16-at (%word (+ address 8)) (floor (%mem-ref16 address) 2))))

;;; ---- DbgPrint (a printf of its own)

(defvar %*nt-messages* '() "DbgPrint's messages, newest first (at most 1000).")

(defvar *nt-debug-output* nil "When a stream, DbgPrint's messages are written to it as well.")

(defun %nt-pad (text width left zero)
  (let ((pad (max 0 (- width (length text)))))
    (cond ((zerop pad) text)
          (left (concatenate 'string text (make-string pad :initial-element #\Space)))
          ((and zero (plusp (length text)) (char= (char text 0) #\-))
           (concatenate 'string "-" (make-string pad :initial-element #\0) (subseq text 1)))
          (t (concatenate 'string (make-string pad :initial-element (if zero #\0 #\Space)) text)))))

(defun %nt-format (frame index)
  "The message DbgPrint's format string, argument INDEX of FRAME's call, makes of the arguments
after it: flags - 0, a width (or *), a precision, sizes h l ll I64 I32 w z, conversions d i u x X
o p c s S Z and %."
  (let* ((control (%nt-ascii-at (nt-argument frame index)))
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
                  (loop
                    (cond ((>= k end) (return))
                          ((char= (char control k) #\h) (incf k))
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
                          (t (return))))
                  (when (< k end)
                    (let ((conversion (char control k)))
                      (incf k)
                      (flet ((value () (let ((v (argument))) (if long v (logand v #xFFFFFFFF))))
                             (put (text) (write-string (%nt-pad text width left zero) out)))
                        (case conversion
                          (#\% (write-char #\% out))
                          ((#\d #\i) (let ((v (value)))
                                       (put (princ-to-string
                                             (if long
                                                 (%nt-signed v)
                                                 (if (logbitp 31 v) (- v (ash 1 32)) v))))))
                          (#\u (put (princ-to-string (value))))
                          (#\x (put (string-downcase (write-to-string (value) :base 16 :radix nil))))
                          (#\X (put (write-to-string (value) :base 16 :radix nil)))
                          (#\o (put (write-to-string (value) :base 8 :radix nil)))
                          (#\p (put (%nt-pad (write-to-string (argument) :base 16 :radix nil) 16 nil t)))
                          (#\c (put (string (code-char (logand (argument) (if wide #xFFFF #xFF))))))
                          (#\s (put (if wide (%nt-utf16-at (argument)) (%nt-ascii-at (argument)))))
                          (#\S (put (%nt-utf16-at (argument))))
                          (#\Z (let ((s (argument)))
                                 (put (cond ((zerop s) "(null)")
                                            (wide (nt-unicode-string s))
                                            (t (%nt-ascii-at (%word (+ s 8)) (%mem-ref16 s)))))))
                          (t (write-char #\% out) (write-char conversion out))))))))))))))

(defun %nt-message (text)
  (call-with-mutex %*nt-lock*
    (lambda ()
      (push text %*nt-messages*)
      (when (> (length %*nt-messages*) 1000)
        (setq %*nt-messages* (subseq %*nt-messages* 0 1000)))))
  (when *nt-debug-output*
    (format *nt-debug-output* "~&~A~%" (string-right-trim '(#\Newline) text)))
  0)

(defun nt-debug-messages ()
  "DbgPrint's messages since the last call, oldest first; empties the log."
  (call-with-mutex %*nt-lock*
    (lambda () (prog1 (reverse %*nt-messages*) (setq %*nt-messages* '())))))

(defun %nt-dbg-print (frame) (%nt-message (%nt-format frame 0)))
(defun %nt-dbg-print-ex (frame) (%nt-message (%nt-format frame 2)))

;;; ---- the pool (ExAllocatePool*; WINDRV.md 6.1)

(defvar %*nt-pool-free* '() "The pool's free blocks, (address . bytes), by address.")
(defvar %*nt-pool-blocks* nil "A hash table: an allocated block's address -> (bytes . tag).")
(defvar %*nt-pool-regions* '() "The regions the pool carves blocks from.")

(defconstant %+nt-pool-region-bytes+ (* 4 1024 1024))

(defun %nt-pool-allocate (bytes tag zero)
  "A block of at least BYTES (16-byte aligned), zeroed when ZERO; 0 when BYTES is 0 or too big."
  (let ((size (* 16 (max 1 (ceiling bytes 16)))))
    (if (or (zerop bytes) (> size (* 256 1024 1024)))
        0
        (let ((address
                (call-with-mutex %*nt-lock*
                  (lambda ()
                    (unless %*nt-pool-blocks* (setq %*nt-pool-blocks* (make-hash-table)))
                    (let ((free (find-if (lambda (f) (>= (cdr f) size)) %*nt-pool-free*)))
                      (unless free
                        (let ((region (make-memory-region (max %+nt-pool-region-bytes+ size))))
                          (push region %*nt-pool-regions*)
                          (setq free (cons (memory-region-address region) (memory-region-size region)))
                          (setq %*nt-pool-free* (merge 'list %*nt-pool-free* (list free) #'< :key #'car))))
                      (let ((address (car free)))
                        (if (= (cdr free) size)
                            (setq %*nt-pool-free* (remove free %*nt-pool-free* :test #'eq))
                            (setf (car free) (+ address size) (cdr free) (- (cdr free) size)))
                        (setf (gethash address %*nt-pool-blocks*) (cons size tag))
                        address))))))
          (when zero (nt-call (nt-resolve-import "ntoskrnl.exe" "memset") address 0 size))
          address))))

(defun %nt-pool-free (address)
  "Gives the block at ADDRESS back; NIL when ADDRESS is no block of the pool."
  (call-with-mutex %*nt-lock*
    (lambda ()
      (let ((block (and %*nt-pool-blocks* (gethash address %*nt-pool-blocks*))))
        (when block
          (remhash address %*nt-pool-blocks*)
          (let* ((size (car block))
                 (free (merge 'list %*nt-pool-free* (list (cons address size)) #'< :key #'car)))
            ;; join neighbours (regions are never adjacent: a guard page follows each)
            (do ((tail free))
                ((null (cdr tail)))
              (if (= (+ (car (first tail)) (cdr (first tail))) (car (second tail)))
                  (progn (incf (cdr (first tail)) (cdr (second tail)))
                         (setf (cdr tail) (cddr tail)))
                  (setq tail (cdr tail))))
            (setq %*nt-pool-free* free)
            t))))))

(defun nt-pool-blocks ()
  "The pool's allocated blocks, ((address bytes . tag) ...), by address."
  (call-with-mutex %*nt-lock*
    (lambda ()
      (let ((blocks '()))
        (when %*nt-pool-blocks*
          (maphash (lambda (k v) (push (cons k v) blocks)) %*nt-pool-blocks*))
        (sort blocks #'< :key #'car)))))

(defun %nt-ex-allocate-pool-with-tag (frame)
  (%nt-pool-allocate (logand (nt-argument frame 1) #xFFFFFFFFFFFF) (logand (nt-argument frame 2) #xFFFFFFFF) nil))
(defun %nt-ex-allocate-pool (frame)
  (%nt-pool-allocate (logand (nt-argument frame 1) #xFFFFFFFFFFFF) 0 nil))
(defun %nt-ex-allocate-pool-2 (frame)        ; POOL_FLAG_UNINITIALIZED (2) leaves it as it was
  (%nt-pool-allocate (logand (nt-argument frame 1) #xFFFFFFFFFFFF) (logand (nt-argument frame 2) #xFFFFFFFF)
                     (not (logtest (nt-argument frame 0) 2))))
(defun %nt-ex-free-pool (frame)
  (unless (%nt-pool-free (nt-argument frame 0))
    (%nt-bugcheck #xC2 7 0 (nt-argument frame 0) 0))   ; BAD_POOL_CALLER: not a block
  0)

;;; ---- bug checks

(define-condition nt-bugcheck (error)
  ((code :initarg :code :reader nt-bugcheck-code)
   (parameters :initarg :parameters :reader nt-bugcheck-parameters))
  (:report (lambda (c s)
             (format s "A Windows driver stopped the system: bug check ~8,'0X (~{~X~^, ~})"
                     (nt-bugcheck-code c) (nt-bugcheck-parameters c)))))

(defun %nt-bugcheck (code &rest parameters)
  ;; WINDRV.md 6.6, 9.4: the driver's frames are abandoned, and the Lisp that called it unwinds
  (error 'nt-bugcheck :code code :parameters parameters))

(defun %nt-ke-bug-check-ex (frame)
  (%nt-bugcheck (logand (nt-argument frame 0) #xFFFFFFFF)
                (nt-argument frame 1) (nt-argument frame 2) (nt-argument frame 3) (nt-argument frame 4)))

;;; ---- devices and IRPs (Windows 10 1809's layouts, WINDRV.md 5.3)

(defvar %*nt-devices* '() "(name . DEVICE_OBJECT address) of the devices drivers made, newest first.")
(defvar %*nt-completed-irps* '() "The IRPs IofCompleteRequest completed that their sender has not looked at.")

(defun nt-devices () (call-with-mutex %*nt-lock* (lambda () (copy-list %*nt-devices*))))

(defun nt-device-named (name)
  "The address of the DEVICE_OBJECT named NAME, or NIL."
  (cdr (assoc name (nt-devices) :test #'string=)))

(defun %nt-io-create-device (frame)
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
        (let ((device (%nt-pool-allocate (+ #x150 extension) #x76654444 t)))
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
                (call-with-mutex %*nt-lock*
                  (lambda () (push (cons (or name "") device) %*nt-devices*)))
                (%mem-set64 result device)
                0))))))

(defun %nt-io-delete-device (frame)
  (let* ((device (nt-argument frame 0))
         (driver (%word (+ device 8))))
    ;; out of the driver's list
    (do ((link (+ driver 8) (+ (%word link) #x10)))
        ((zerop (%word link)))
      (when (= (%word link) device)
        (%mem-set64 link (%word (+ device #x10)))
        (return)))
    (call-with-mutex %*nt-lock*
      (lambda () (setq %*nt-devices* (remove device %*nt-devices* :key #'cdr))))
    (%nt-pool-free device)
    0))

(defun %nt-iof-complete-request (frame)
  ;; N1: no completion routines yet (N2); the sender looks at the IRP once the dispatch returns
  (let ((irp (nt-argument frame 0)))
    (call-with-mutex %*nt-lock* (lambda () (push irp %*nt-completed-irps*)))
    0))

(defun nt-device-control (device code input &key (output-length (length input)))
  "Sends DEVICE (a DEVICE_OBJECT's address) an IRP_MJ_DEVICE_CONTROL request with IoControlCode
CODE and the octets INPUT, METHOD_BUFFERED; returns the dispatch routine's NTSTATUS, the IRP's
IoStatus.Information, the octets the driver left in the buffer (at most OUTPUT-LENGTH and
Information) and whether the driver completed the IRP."
  (%nt-setup)
  (let* ((irp (%nt-pool-allocate (+ #xD0 #x48) #x20707249 t))
         (buffer (%nt-pool-allocate (max 1 (length input) output-length) #x66754249 t))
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
                (completed (call-with-mutex %*nt-lock*
                             (lambda ()
                               (prog1 (member irp %*nt-completed-irps*)
                                 (setq %*nt-completed-irps* (remove irp %*nt-completed-irps*))))))
                (information (%word (+ irp #x38)))
                (count (min information output-length))
                (output (make-array count :element-type '(unsigned-byte 8))))
           (dotimes (k count) (setf (aref output k) (%mem-ref8 (+ buffer k))))
           (values status information output (and completed t)))
      (%nt-pool-free buffer)
      (%nt-pool-free irp))))

(defun nt-unload-driver (object)
  "Calls the DriverUnload routine of the DRIVER_OBJECT at OBJECT, if it set one; true if it did."
  (let ((unload (%word (+ object #x68))))
    (unless (zerop unload)
      (nt-call unload object)
      t)))

;;; ---- strings and memory (Rtl*)

(defun %nt-rtl-copy-unicode-string (frame)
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

(defun %nt-rtl-equal-unicode-string (frame)
  (let ((a (nt-unicode-string (nt-argument frame 0)))
        (b (nt-unicode-string (nt-argument frame 1))))
    (if (if (logtest (nt-argument frame 2) #xFF) (string-equal a b) (string= a b)) 1 0)))

(defun %nt-rtl-compare-memory (frame)
  (let ((a (nt-argument frame 0)) (b (nt-argument frame 1)) (n (nt-argument frame 2)))
    (do ((k 0 (+ k 1)))
        ((or (= k n) (/= (%mem-ref8 (+ a k)) (%mem-ref8 (+ b k)))) k))))

;;; ---- the export tables

(defparameter %+nt-lisp-export-table+
  '(("ntoskrnl.exe" "DbgPrint" %nt-dbg-print)
    ("ntoskrnl.exe" "DbgPrintEx" %nt-dbg-print-ex)
    ("ntoskrnl.exe" "ExAllocatePoolWithTag" %nt-ex-allocate-pool-with-tag)
    ("ntoskrnl.exe" "ExAllocatePool" %nt-ex-allocate-pool)
    ("ntoskrnl.exe" "ExAllocatePool2" %nt-ex-allocate-pool-2)
    ("ntoskrnl.exe" "ExFreePoolWithTag" %nt-ex-free-pool)
    ("ntoskrnl.exe" "ExFreePool" %nt-ex-free-pool)
    ("ntoskrnl.exe" "KeBugCheckEx" %nt-ke-bug-check-ex)
    ("ntoskrnl.exe" "IoCreateDevice" %nt-io-create-device)
    ("ntoskrnl.exe" "IoDeleteDevice" %nt-io-delete-device)
    ("ntoskrnl.exe" "IofCompleteRequest" %nt-iof-complete-request)
    ("ntoskrnl.exe" "RtlCopyUnicodeString" %nt-rtl-copy-unicode-string)
    ("ntoskrnl.exe" "RtlEqualUnicodeString" %nt-rtl-equal-unicode-string)
    ("ntoskrnl.exe" "RtlCompareMemory" %nt-rtl-compare-memory))
  "The personality's exports written in Lisp (T0 of WINDRV.md 5.2, so far): module, name and the
function, called with the export frame (NT-ARGUMENT reads its arguments), whose integer result
goes to RAX.")

(defparameter %+nt-leaf-export-table+
  '(("ntoskrnl.exe" "memcpy" :memcpy)
    ("ntoskrnl.exe" "memmove" :memmove)
    ("ntoskrnl.exe" "RtlMoveMemory" :memmove)
    ("ntoskrnl.exe" "memset" :memset)
    ("ntoskrnl.exe" "KeGetCurrentIrql" :irql-passive)
    ("ntoskrnl.exe" "RtlInitUnicodeString" :rtl-init-unicode-string))
  "The leaf exports (WINDRV.md 4.3): module, name and the stub of %+NT-STUB-CODE+.")

(defvar %*nt-added-exports* '()
  "Exports NT-DEFINE-EXPORT added, (module name function), oldest first: made again at each boot.")


(defun %nt-stub (name) (cdr (assoc name %*nt-stub-addresses*)))

(defun %nt-export-stub-bytes (index stub common)
  ;; mov eax, INDEX; jmp COMMON
  (let ((relative (logand (- common (+ stub 10)) #xFFFFFFFF)))
    (list #xB8 (ldb (byte 8 0) index) (ldb (byte 8 8) index) (ldb (byte 8 16) index) (ldb (byte 8 24) index)
          #xE9 (ldb (byte 8 0) relative) (ldb (byte 8 8) relative) (ldb (byte 8 16) relative)
          (ldb (byte 8 24) relative))))

(defun %nt-add-export (module name address)
  (let ((entry (assoc module %*nt-exports* :test #'string-equal)))
    (if entry
        (setf (cdr entry) (cons (cons name address) (remove name (cdr entry) :key #'car :test #'string=)))
        (push (list module (cons name address)) %*nt-exports*))))

(defun %nt-make-lisp-stubs (definitions)
  "Writes a stub for each (module name function) of DEFINITIONS into a new region, read and
execute once written, and enters them in the export tables.  Under %*NT-LOCK*."
  (when definitions
    (let* ((region (make-memory-region (* 16 (length definitions))))
           (base (memory-region-address region)))
      (do ((d definitions (cdr d)) (at 0 (+ at 16)))
          ((null d))
        (destructuring-bind (module name function) (car d)
          (let ((index (fill-pointer %*nt-lisp-exports*)))
            (vector-push-extend (if (symbolp function) (symbol-function function) function) %*nt-lisp-exports*)
            (replace-memory-region region (coerce (%nt-export-stub-bytes index (+ base at) (%nt-stub :export-common))
                                                  '(vector (unsigned-byte 8)))
                                   :start at)
            (%nt-add-export module name (+ base at)))))
      (protect-memory-region region :read-execute)
      (push region %*nt-stub-regions*))))


(defun %nt-setup ()
  "Makes the stubs and the export tables, once a boot."
  (unless %*nt-stub-addresses*
    (call-with-mutex %*nt-lock*
      (lambda ()
        (unless %*nt-stub-addresses*
          (let* ((stubs (make-memory-region 4096))
                 (base (memory-region-address stubs))
                 (at 0)
                 (addresses '()))
            (flet ((stub (name bytes)
                     (replace-memory-region stubs (coerce bytes '(vector (unsigned-byte 8))) :start at)
                     (push (cons name (+ base at)) addresses)
                     (setq at (* 16 (ceiling (+ at (length bytes)) 16)))))
              (dolist (entry %+nt-stub-code+) (stub (car entry) (cdr entry)))
              (stub :rtl-init-unicode-string %+nt-rtl-init-unicode-string+))
            (protect-memory-region stubs :read-execute)
            (setq %*nt-stub-regions* (list stubs)
                  %*nt-exports* '()
                  %*nt-lisp-exports* (make-array 32 :adjustable t :fill-pointer 0)
                  %*nt-stub-addresses* addresses)
            (dolist (entry %+nt-leaf-export-table+)
              (%nt-add-export (first entry) (second entry) (%nt-stub (third entry))))
            (%nt-make-lisp-stubs (append %+nt-lisp-export-table+ %*nt-added-exports*)))))))
  t)

(defun nt-define-export (module name function)
  "Adds (or replaces) the export NAME of MODULE: FUNCTION, called with the export frame (read its
arguments with NT-ARGUMENT), returns the integer the driver gets in RAX.  Images loaded before keep
what they bound."
  (%nt-setup)
  (call-with-mutex %*nt-lock*
    (lambda ()
      (setq %*nt-added-exports*
            (append (remove-if (lambda (d) (and (string-equal (first d) module) (string= (second d) name)))
                               %*nt-added-exports*)
                    (list (list module name function))))
      (%nt-make-lisp-stubs (list (list module name function)))))
  name)

(defun nt-resolve-import (module name)
  "The address an import of NAME (a string) from MODULE resolves to, or NIL (WINDRV.md 3.4)."
  (%nt-setup)
  (let ((table (cdr (assoc module %*nt-exports* :test #'string-equal))))
    (cdr (assoc name table :test #'string=))))
