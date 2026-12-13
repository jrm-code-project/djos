;;; -*- mode: lisp; -*-
;;; NT drivers (M10, WINDRV.md), step N0 (D119): the PE loader.  A PE32+ image (machine #x8664,
;;; subsystem NATIVE) is laid out in a memory region (D70) at its section RVAs, relocated
;;; (IMAGE_REL_BASED_DIR64, HIGHLOW, ABSOLUTE) to wherever the region is, its imports resolved
;;; against the personality's export tables (strictly: a driver with a missing import is not
;;; loaded, and the names are reported), and each section given the protection its
;;; characteristics ask for (code read and execute, data read and write, the rest read only:
;;; never written and executed both, D107/D108).  NT-START-DRIVER builds a DRIVER_OBJECT
;;; (Windows 10 1809's layout, WINDRV.md 5.3) and calls DriverEntry through a call-out stub that
;;; aligns the stack and leaves the 32 bytes of shadow space the Microsoft x64 convention wants.
;;;
;;; N0's exports are leaf stubs (WINDRV.md 4.3) written as machine code: no Lisp runs on behalf of
;;; a driver yet, and the driver runs on the calling thread's stack inside one pseudo-atomic
;;; section, so no collection can start meanwhile.  The bridge (export stubs into Lisp, the alien
;;; stack, thread states) is N1.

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

;;; ---- the export tables and their stubs

(defvar %*nt-stubs* nil
  "The region holding the export stubs, the call-out stub and the default dispatch routine (read
and execute once written), or NIL before the first driver.")

(defvar %*nt-log* nil
  "A one-page region DbgPrint's stub records the format strings of its calls in: a count, then up
to 63 addresses.")

(defvar %*nt-exports* '()
  "The personality's exports: (module-name (export-name . address) ...), modules and names
compared without case for modules and with it for names.")

(defvar %*nt-call-out* 0 "The call-out stub's address.")
(defvar %*nt-default-dispatch* 0 "The address of a dispatch routine that refuses every request.")

(defvar %*nt-images* '() "The images loaded, newest first.")

(defun %nt-dbgprint-bytes (log)
  ;; mov rax, LOG; mov rdx, [rax]; cmp rdx, 63; jae done; mov [rax+rdx*8+8], rcx; add rdx, 1;
  ;; mov [rax], rdx; done: xor eax, eax; ret
  (append '(#x48 #xB8) (loop for k below 8 collect (ldb (byte 8 (* 8 k)) log))
          '(#x48 #x8B #x10  #x48 #x83 #xFA #x3F  #x73 #x0C  #x48 #x89 #x4C #xD0 #x08
            #x48 #x83 #xC2 #x01  #x48 #x89 #x10  #x31 #xC0  #xC3)))

(defparameter %+nt-rtl-init-unicode-string+
  ;; RtlInitUnicodeString (RCX = the UNICODE_STRING, RDX = the string or NULL): Length the bytes
  ;; before its zero, MaximumLength two more, Buffer the string; all zero for NULL
  '(#x31 #xC0  #x48 #x85 #xD2  #x74 #x1C
    #x66 #x83 #x3C #x02 #x00  #x74 #x06  #x48 #x83 #xC0 #x02  #xEB #xF3
    #x66 #x89 #x01  #x83 #xC0 #x02  #x66 #x89 #x41 #x02  #x48 #x89 #x51 #x08  #xC3
    #x48 #x89 #x01  #x48 #x89 #x41 #x08  #xC3))

(defparameter %+nt-call-out+
  ;; the call-out (RAX = the function, RCX RDX R8 R9 its arguments): push rbp; mov rbp, rsp;
  ;; and rsp, -16; sub rsp, 32; call rax; mov rsp, rbp; pop rbp; ret
  '(#x55  #x48 #x89 #xE5  #x48 #x83 #xE4 #xF0  #x48 #x83 #xEC #x20  #xFF #xD0
    #x48 #x89 #xEC  #x5D  #xC3))

(defun %nt-setup ()
  "Makes the stub region, the DbgPrint log and the export tables, once."
  (unless %*nt-stubs*
    (let* ((log (make-memory-region 4096))
           (stubs (make-memory-region 4096))
           (base (memory-region-address stubs))
           (at 0)
           (exports '()))
      (flet ((stub (bytes &optional name)
               ;; each stub 16-byte aligned
               (let ((address (+ base at)))
                 (replace-memory-region stubs (coerce bytes '(vector (unsigned-byte 8))) :start at)
                 (setq at (* 16 (ceiling (+ at (length bytes)) 16)))
                 (when name (push (cons name address) exports))
                 address)))
        (setq %*nt-call-out* (stub %+nt-call-out+))
        ;; mov eax, STATUS_INVALID_DEVICE_REQUEST; ret
        (setq %*nt-default-dispatch* (stub '(#xB8 #x10 #x00 #x00 #xC0 #xC3)))
        (stub (%nt-dbgprint-bytes (memory-region-address log)) "DbgPrint")
        (stub %+nt-rtl-init-unicode-string+ "RtlInitUnicodeString")
        ;; KeGetCurrentIrql: PASSIVE_LEVEL, the only level N0 has
        (stub '(#x31 #xC0 #xC3) "KeGetCurrentIrql"))
      (protect-memory-region stubs :read-execute)
      (setq %*nt-log* log
            %*nt-exports* (list (cons "ntoskrnl.exe" (nreverse exports)))
            %*nt-stubs* stubs)))
  t)

(defun nt-resolve-import (module name)
  "The address an import of NAME (a string) from MODULE resolves to, or NIL (WINDRV.md 3.4)."
  (%nt-setup)
  (let ((table (cdr (assoc module %*nt-exports* :test #'string-equal))))
    (cdr (assoc name table :test #'string=))))

(defun nt-debug-messages ()
  "The format strings DbgPrint was called with since the last call, oldest first; empties the log."
  (%nt-setup)
  (let* ((log (memory-region-address %*nt-log*))
         (count (%word log))
         (messages (loop for k below count
                         collect (let ((address (%word (+ log 8 (* 8 k)))))
                                   (with-output-to-string (s)
                                     (do ((a address (+ a 1)))
                                         ((zerop (%mem-ref8 a)))
                                       (write-char (code-char (%mem-ref8 a)) s)))))))
    (%word-set log 0)
    messages))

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

;;; ---- calling a driver

(defun nt-call (function &optional (a 0) (b 0) (c 0) (d 0))
  "Calls the Microsoft x64 FUNCTION (an address) with up to four integer arguments; returns RAX's
low 32 bits (an NTSTATUS, say) as an unsigned integer.  The driver runs on this thread's stack,
in one pseudo-atomic section (N0)."
  (%nt-setup)
  (djos-system::%lap ((:rax function :raw) (:rcx a :raw) (:rdx b :raw) (:r8 c :raw) (:r9 d :raw)
                      (:r10 %*nt-call-out* :raw))
      (:rax :raw)
    (call :r10)
    (mov :eax :eax)))

(defun %nt-utf16-into (region offset string)
  "Writes STRING as UTF-16 with a zero after it at OFFSET of REGION; returns its length in bytes."
  (dotimes (k (length string))
    (setf (memory-region-ref16 region (+ offset (* 2 k))) (char-code (char string k))))
  (setf (memory-region-ref16 region (+ offset (* 2 (length string)))) 0)
  (* 2 (length string)))

(defun nt-start-driver (image)
  "Builds IMAGE's DRIVER_OBJECT (with its DRIVER_EXTENSION, name and registry path) and calls its
DriverEntry; returns the NTSTATUS and the DRIVER_OBJECT's address."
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
      (%mem-set64 (+ object #x70 (* 8 k)) %*nt-default-dispatch*))
    (%mem-set64 extension object)                       ; DRIVER_EXTENSION.DriverObject
    ;; the registry path, a UNICODE_STRING at #x200
    (setf (memory-region-ref16 objects #x200) path-bytes
          (memory-region-ref16 objects #x202) (+ path-bytes 2))
    (%mem-set64 (+ object #x208) (+ object #x800))
    (values (nt-call (nt-image-entry image) object (+ object #x200)) object)))
