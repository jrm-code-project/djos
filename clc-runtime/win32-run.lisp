;;; -*- mode: lisp; -*-
;;;; Win32 programs: PE images and running a program.
;;;; Part of the Win32 runtime begun in win32.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- PE images

(defun w-pe-header (bytes)
  "Check the MZ and PE signatures and x64 PE32+ header in BYTES, returning the PE offset or
signalling an error."
  (unless (and (> (length bytes) #x40) (= (aref bytes 0) 77) (= (aref bytes 1) 90))
    (error "Not a PE image: no MZ header."))
  (let ((pe (little-endian-u32 bytes #x3C)))
    (unless (and (< (+ pe 24) (length bytes)) (= (little-endian-u32 bytes pe) #x4550))
      (error "Not a PE image: no PE signature."))
    (unless (= (u16 bytes (+ pe 4)) #x8664) (error "Not an x64 image."))
    (unless (= (u16 bytes (+ pe 24)) #x20B) (error "Not a PE32+ image."))
    pe))

(defun w-directory (image pe k)
  "The RVA and size of data directory K."
  (values (little-endian-u32 image (+ pe 24 112 (* 8 k))) (little-endian-u32 image (+ pe 24 112 (* 8 k) 4))))

(defun w-image (bytes)
  "The PE file BYTES laid out at its RVAs: an octet vector of SizeOfImage bytes; and the offset of
its PE header."
  (let* ((pe (w-pe-header bytes))
         (sections (u16 bytes (+ pe 6)))
         (table (+ pe 24 (u16 bytes (+ pe 20))))
         (image (make-array (little-endian-u32 bytes (+ pe 24 56)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace image bytes :end2 (min (length bytes) (little-endian-u32 bytes (+ pe 24 60))))
    (dotimes (k sections)
      (let* ((s (+ table (* 40 k)))
             (rva (little-endian-u32 bytes (+ s 12))) (raw-size (little-endian-u32 bytes (+ s 16))) (raw (little-endian-u32 bytes (+ s 20)))
             (size (min raw-size (max (little-endian-u32 bytes (+ s 8)) raw-size))))
        (when (> raw-size 0)
          (when (> (+ rva size) (length image)) (error "A section lies outside the image."))
          (replace image bytes :start1 rva :start2 raw :end2 (min (length bytes) (+ raw size))))))
    (values image pe)))

(defun w-relocate (image pe delta)
  "Apply IMAGE's 64-bit and 32-bit base relocations in place for DELTA using the header at PE."
  (multiple-value-bind (rva size) (w-directory image pe 5)
    (when (and (/= delta 0) (= rva 0))
      (error "The image cannot go at its preferred base and has no relocations."))
    (when (/= delta 0)
      (let ((at rva))
        (loop while (< at (+ rva size))
              do (let ((page (little-endian-u32 image at)) (block (little-endian-u32 image (+ at 4))))
                   (when (< block 8) (return))
                   (loop for e from (+ at 8) below (+ at block) by 2
                         do (let* ((entry (u16 image e)) (where (+ page (logand entry 4095))))
                              (case (ash entry -12)
                                (10 (put-u64 image where (ldb (byte 64 0) (+ (u64 image where) delta))))
                                (3 (put-u32 image where (ldb (byte 32 0) (+ (little-endian-u32 image where) delta))))
                                (0)
                                (t (error "A relocation of type ~D." (ash entry -12))))))
                   (incf at block)))))))

(defun w-cstring-in (image at)
  "Read a byte string from offset AT in IMAGE up to the first NUL or the end of the image."
  (map 'string #'code-char (subseq image at (position 0 image :start at))))

(defun w-exports (image pe base module)
  "Index the PE exports in IMAGE by name and ordinal in MODULE, converting RVAs to addresses using
BASE."
  (multiple-value-bind (rva size) (w-directory image pe 0)
    (declare (ignore size))
    (unless (= rva 0)
      (let ((ordinal-base (little-endian-u32 image (+ rva 16))) (functions (little-endian-u32 image (+ rva 20)))
            (names (little-endian-u32 image (+ rva 24))) (function-table (little-endian-u32 image (+ rva 28)))
            (name-table (little-endian-u32 image (+ rva 32))) (ordinal-table (little-endian-u32 image (+ rva 36))))
        (dotimes (k functions)
          (let ((f (little-endian-u32 image (+ function-table (* 4 k)))))
            (unless (= f 0) (setf (gethash (+ ordinal-base k) (w-module/ordinals module)) (+ base f)))))
        (dotimes (k names)
          (let ((name (w-cstring-in image (little-endian-u32 image (+ name-table (* 4 k)))))
                (index (u16 image (+ ordinal-table (* 2 k)))))
            (setf (gethash name (w-module/exports module))
                  (+ base (little-endian-u32 image (+ function-table (* 4 index)))))))))))

(defun w-section-protection (characteristics)
  "Derive mapping permission bits from PE section CHARACTERISTICS, adding read access for executable
code."
  (logior (if (logtest characteristics #x40000000) 1 0)
          (if (logtest characteristics #x80000000) 2 0)
          (if (logtest characteristics #x20000000) 5 0)))

(defun w-load-module (process w name path key)
  "Loads the PE image in the file KEY (Windows path PATH) into PROCESS, its DLLs first; returns its
W-MODULE."
  (let ((bytes (w-file-octets key)))
    (unless bytes (error "There is no file ~A." path))
    (multiple-value-bind (image pe) (w-image bytes)
      (let* ((preferred (u64 image (+ pe 24 24)))
             (size (little-endian-u32 image (+ pe 24 56)))
             (dll (logtest (u16 image (+ pe 22)) #x2000))
             (base (let ((b preferred))
                     (loop while (some (lambda (m) (and (not (w-module/system m))
                                                        (< b (+ (w-module/base m) (w-module/size m)))
                                                        (< (w-module/base m) (+ b size))))
                                       (win32/modules w))
                           do (setq b (+ b #x10000000)))
                     b))
             (module (make-w-module (string-downcase name) path base size))
             (missing '()))
        (setf (w-module/dll module) dll (w-module/image module) image)
        (w-relocate image pe (- base preferred))
        (w-exports image pe base module)
        ;; its imports, each DLL loaded first
        (multiple-value-bind (rva isize) (w-directory image pe 1)
          (declare (ignore isize))
          (unless (= rva 0)
            (loop for d from rva by 20
                  until (= (little-endian-u32 image (+ d 12)) 0)
                  do (let* ((dll-name (w-cstring-in image (little-endian-u32 image (+ d 12))))
                            (target (or (let ((*w* w)) (w-module-named dll-name))
                                        (let* ((dir (subseq path 0 (1+ (position #\\ path :from-end t))))
                                               (dll-path (concatenate 'string dir dll-name))
                                               (dll-key (let ((*w* w)) (w-find-file dll-path))))
                                          (if dll-key
                                              (w-load-module process w dll-name dll-path dll-key)
                                              (progn (push (format nil "~A (the DLL)" dll-name) missing) nil)))))
                            (thunks (let ((ilt (little-endian-u32 image d))) (if (= ilt 0) (little-endian-u32 image (+ d 16)) ilt)))
                            (iat (little-endian-u32 image (+ d 16))))
                       (when target
                         (loop for k from 0
                               for entry = (u64 image (+ thunks (* 8 k)))
                               until (= entry 0)
                               do (let* ((by-ordinal (logbitp 63 entry))
                                         (import (if by-ordinal (logand entry #xFFFF)
                                                     (w-cstring-in image (+ (logand entry #x7FFFFFFF) 2))))
                                         (address (if by-ordinal
                                                      (gethash import (w-module/ordinals target))
                                                      (gethash import (w-module/exports target)))))
                                    (if address
                                        (put-u64 image (+ iat (* 8 k)) address)
                                        (push (format nil "~A!~A" dll-name import) missing)))))))))
        (when missing
          (error "~A cannot be loaded; missing: ~{~A~^, ~}" path (reverse missing)))
        ;; TLS: the template, the index's address and the callbacks
        (multiple-value-bind (rva tsize) (w-directory image pe 9)
          (declare (ignore tsize))
          (unless (= rva 0)
            (setf (w-module/tls module)
                  (list (u64 image rva) (u64 image (+ rva 8)) (u64 image (+ rva 16)) (little-endian-u32 image (+ rva 32))))
            (let ((callbacks (u64 image (+ rva 24))))
              (unless (= callbacks 0)
                (setf (w-module/callbacks module)
                      (loop for at from (- callbacks base) by 8
                            for c = (u64 image at)
                            until (= c 0) collect c))))))
        (let ((entry (little-endian-u32 image (+ pe 24 16))))
          (unless (= entry 0) (setf (w-module/entry module) (+ base entry))))
        ;; into ring 3: written, then each section's protection
        (let ((space (process/space process)))
          (unless (map-user-range space base (+ base (page-up size)))
            (error "No memory left for ~A." path))
          (w-write base image)
          (protect-pages space base (+ base (page-up (little-endian-u32 image (+ pe 24 60)))) 1)
          (setf (process/maps process)
                (cons (make-vma base (+ base (page-up (little-endian-u32 image (+ pe 24 60)))) 1) (process/maps process)))
          (let ((table (+ pe 24 (u16 image (+ pe 20)))))
            (dotimes (k (u16 image (+ pe 6)))
              (let* ((s (+ table (* 40 k)))
                     (start (+ base (little-endian-u32 image (+ s 12))))
                     (end (+ start (page-up (max (little-endian-u32 image (+ s 8)) (little-endian-u32 image (+ s 16))))))
                     (protection (w-section-protection (little-endian-u32 image (+ s 36)))))
                (when (> end start)
                  (protect-pages space start end protection)
                  (setf (process/maps process) (cons (make-vma start end protection) (process/maps process))))))))
        (setf (win32/modules w) (append (win32/modules w) (list module)))
        module))))

;;; ---- running a program

(defun w-map (process start end protection)
  "Map the user range from START to END in PROCESS and record its PROTECTION, signalling an error if
memory runs out."
  (let ((space (process/space process)))
    (unless (map-user-range space start end) (error "No memory left for the program."))
    (setf (process/maps process) (cons (make-vma start end protection) (process/maps process)))))

(defun w-quote-argument (s)
  "Enclose S in double quotes for the command line if it is empty or contains a space."
  (if (or (= (length s) 0) (find #\Space s)) (format nil "\"~A\"" s) s))

(defun w-prepare (process w exe-path exe-key)
  "Lays out PROCESS's address space for the program EXE-KEY: the system image, its images, the TEB,
PEB, TLS, heap, stack and start table.  Returns the first RIP and RSP."
  (let ((*w* w) (*w-process* process) (*demand-process* process))
    (setf (win32/modules w) (w-system-modules))
    ;; the system image: the ring-3 code and the stubs, read and execute; the data page
    (let ((code (make-array #x10000 :element-type '(unsigned-byte 8) :initial-element #xCC)))
      (replace code +w-ring3-code+)
      (dotimes (index (length *w-functions*))
        (let ((kind (third (aref *w-functions* index))))
          (unless (member kind '(:code :data))
            (replace code (w-stub-bytes index kind) :start1 (+ #x1000 (* 32 index))))))
      (w-map process +w-system-base+ (+ +w-system-base+ #x10000) 5)
      (w-write +w-system-base+ code)
      (protect-pages (process/space process) +w-system-base+ (+ +w-system-base+ #x10000) 5))
    (w-map process +w-data+ (+ +w-data+ #x1000) 3)
    (w-map process +w-teb+ (+ +w-peb+ #x1000) 3)
    ;; the heap and the stack: pages filled on first touch
    (setf (process/maps process)
          (cons (make-vma +w-heap-base+ (+ +w-heap-base+ +w-heap-bytes+) 3) (process/maps process)))
    (setf (process/maps process)
          (cons (make-vma (- +stack-top+ +stack-bytes+) +stack-top+ 3) (process/maps process)))
    (map-user-range (process/space process) (- +stack-top+ #x10000) +stack-top+)
    ;; the standard FILEs and descriptors 0-2
    (dotimes (k 3)
      (let ((file (make-w-file nil (case k (0 :input) (1 :output) (t :error)))))
        (setf (gethash (+ +w-data+ +w-iob+ (* 48 k)) (win32/files w)) file)
        (vector-push-extend file (win32/descriptors w))
        (w-put-u32 (+ +w-data+ +w-iob+ (* 48 k) 24) k)))
    (w-set-arguments)
    (let* ((exe (w-load-module process w (subseq exe-path (1+ (position #\\ exe-path :from-end t))) exe-path exe-key))
           (images (remove-if #'w-module/system (win32/modules w)))
           (with-tls (remove-if-not #'w-module/tls images))
           (tls-array (w-allocate (* 8 (max 1 (length with-tls)))))
           (table (list (list 0 (w-module/entry exe) +w-peb+ (w-system-address
                                                                 (position "ExitProcess" *w-functions* :key #'second :test #'string=))))))
      ;; TLS: each image's block, its index written where the image says
      (loop for m in with-tls for index from 0
            do (destructuring-bind (start end index-address zero-fill) (w-module/tls m)
                 (let ((block (w-allocate (+ (- end start) zero-fill 16) t)))
                   (when (> end start) (w-write block (w-read start (- end start))))
                   (w-put-u64 (+ tls-array (* 8 index)) block)
                   (unless (= index-address 0) (w-put-u32 index-address index)))))
      ;; the start table: the DLLs (dependencies first), then the program's own TLS callbacks
      (dolist (m (reverse images))
        (let ((entries (append (mapcar (lambda (c) (list c (w-module/base m) 1 0)) (w-module/callbacks m))
                               (when (and (w-module/dll m) (/= (w-module/entry m) 0))
                                 (list (list (w-module/entry m) (w-module/base m) 1 0))))))
          (setq table (append entries table))))
      (let ((b (make-array (* 32 (length table)) :element-type '(unsigned-byte 8) :initial-element 0)))
        (when (> (length b) #x400) (error "Too many modules to start."))
        (loop for entry in table for k from 0
              do (loop for word in entry for j from 0 do (put-u64 b (+ (* 32 k) (* 8 j)) word)))
        (w-write +w-data+ b))
      ;; the TEB (NT_TIB, ClientId, TLS array, PEB) and the PEB (ImageBaseAddress)
      (let ((teb (make-array #x100 :element-type '(unsigned-byte 8) :initial-element 0)))
        (put-u64 teb #x08 +stack-top+)
        (put-u64 teb #x10 (- +stack-top+ +stack-bytes+))
        (put-u64 teb #x30 +w-teb+)
        (put-u64 teb #x40 (process/pid process))
        (put-u64 teb #x48 (process/pid process))
        (put-u64 teb #x58 tls-array)
        (put-u64 teb #x60 +w-peb+)
        (w-write +w-teb+ teb))
      (w-put-u64 (+ +w-peb+ #x10) (w-module/base exe))
      (w-put-u64 (+ +w-peb+ #x30) +w-heap-base+)          ; ProcessHeap
      (values (+ +w-system-base+ (cdr (assoc :start +w-ring3-entries+)))
              (- +stack-top+ 64)))))

(defun run-windows-program (program &key arguments environment (root "/") (directory "/") (wait t)
                                         (output *standard-output*) (error-output *error-output*))
  "Runs PROGRAM, a Win32 x64 console or GUI program (a Windows path on drive C:, whose root is the DJOS
directory ROOT), in ring 3 with ARGUMENTS after argv[0] and ENVIRONMENT (\"NAME=value\" strings),
in the working DIRECTORY (in the drive's terms). Imports resolve against the built-in system DLLs
or PE files beside the program. What it writes to stdout and stderr goes to OUTPUT and
ERROR-OUTPUT.  With WAIT, returns its exit code once it ends (NIL and the signal when an exception
ended it); without, the PROCESS (D122)."
  (let* ((root (normalize-path (namestring root) "/"))
         (w (make-win32 root (normalize-path directory "/") (cons program arguments) environment))
         (exe-key (let ((*w* w)) (w-find-file program)))
         (space (progn (unless exe-key (error 'file-error :pathname program))
                       (address-space-create))))
    (when (eql space 0) (error "No memory left for an address space."))
    (let ((thread (build-thread program nil))
          (process nil) (started nil))
      (unwind-protect
           (progn
             (setq process (make-process space program thread output error-output))
             (setf (process/win32 process) w
                   (process/pid process) (call-with-mutex *process-lock* (lambda () (prog1 *next-pid* (incf *next-pid*)))))
             (setf (process/pgid process) (process/pid process) (process/sid process) (process/pid process))
             (multiple-value-bind (start rsp)
                 (w-prepare process w (w-windows-path (let ((*w* w)) (w-drive-path program))) exe-key)
               (let ((task (make-task process thread (process/pid process))))
                 (setf (process/tasks process) (list task))
                 (call-with-mutex *process-lock* (lambda () (push (cons thread task) *processes*)))
                 (let ((block (%thread-create-any nil thread space start rsp +w-teb+ nil)))
                   (when (eql block 0) (error "Cannot make the program's thread: no room left for its stack."))
                   (setf (thread/block thread) block
                         (thread/id thread) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id)))
                         (process-task/block task) block
                         started t)))))
        (unless started
          (when process
            (call-with-mutex *process-lock*
                             (lambda () (setq *processes* (remove thread *processes* :key #'car)))))
          (%address-space-free space)))
      (if wait
          (progn (process-wait process)
                 (values (process/exit-code process) (process/signal process)))
          process))))

(import '(run-windows-program) "COMMON-LISP-USER")
