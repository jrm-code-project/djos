;;; -*- mode: lisp; -*-
;;;; Win32 programs: PE images (read by pe.lisp, D214) and running a program.
;;;; Part of the Win32 runtime begun in win32.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- PE images

(defconstant +w-missing-stubs+ #x12000 "The system image's offset of the stubs of missing imports, past its data page (D150, D151).")
(defconstant +w-missing-limit+ 512 "The stubs of missing imports a program can have (D150).")
(defconstant +w-callback-stubs+ #x16000 "The system image's offset of a foreign library's stubs of Lisp callbacks (D153).")
(defconstant +w-callback-limit+ 256 "The Lisp callbacks a foreign library's process can have stubs for (D153).")
(defconstant +w-ring3-functions+ #x300 "The system image's offset of the RUNTIME_FUNCTIONs of +W-RING3-CODE+ (D151);
win32-exceptions.lisp writes them.")

(defun w-write-code (process address octets)
  "Writes OCTETS, whole stubs, at ADDRESS in the system image, whose pages stay read and execute."
  (let ((page (logandc2 address 4095)) (space (process/space process)))
    (protect-pages space page (+ page 4096) 3)
    (w-write address octets)
    (protect-pages space page (+ page 4096) 5)))

(defun w-missing-stub (process w dll name)
  "The address of the stub for the import NAME of the system DLL named DLL, which DJOS lacks (D150): a call
of it ends the program with a message (W-CALL-MISSING), so that a program runs which imports more than it
calls."
  (let* ((missing (win32/missing w))
         (k (or (position-if (lambda (m) (and (string= (car m) dll) (equal (cdr m) name))) missing)
                (progn (when (>= (length missing) +w-missing-limit+) (error "Too many imports DJOS lacks."))
                       (vector-push-extend (cons dll name) missing)
                       (1- (length missing)))))
         (address (+ +w-system-base+ +w-missing-stubs+ (* 32 k))))
    (w-write-code process address (coerce (w-stub-bytes (+ +w-missing-index+ k) :int) '(vector (unsigned-byte 8))))
    address))

(defun w-own-runtime? (w path name)
  "Whether the DLL NAME that the image at PATH wants is Microsoft's VCRUNTIME, not loaded yet, whose file is
there: it is better than the few functions of it that UCRTBASE stands in for, having the C++ exceptions (D151)."
  (let ((*w* w))
    (and (string-prefix? "vcruntime" (string-downcase name))
         (not (find (string-downcase name) (win32/modules w) :key #'w-module/name :test #'string=))
         (or (w-find-file (concatenate 'string (subseq path 0 (1+ (position #\\ path :from-end t))) name))
             (w-find-file (concatenate 'string "C:\\Windows\\System32\\" name))))))

(defun w-add-mapping (process start end protection)
  "Record a mapping of PROCESS, whose other threads may change the list too (D151)."
  (call-with-mutex (process/memory-lock process)
                   (lambda () (setf (process/maps process) (cons (make-vma start end protection) (process/maps process))))))

(defun w-claim-base (w preferred size)
  "Claim SIZE bytes of the program's address space for an image: at PREFERRED, or as many steps of 256 MiB above it
as it takes to miss the other images.  Returns the address.  An image claims it before the DLLs it needs load."
  (let next ((base preferred))
    (cond ((some (lambda (claim) (and (< base (cdr claim)) (< (car claim) (+ base size)))) (win32/claims w))
           (next (+ base #x10000000)))
          (t (push (cons base (+ base size)) (win32/claims w)) base))))

(defun w-library-wanted (process w path name)
  "The module of the DLL NAME that the image at the Windows path PATH wants: one loaded already or Windows' own, else
the file beside the image or in System32, loaded now; NIL when there is none."
  (or (and (not (w-own-runtime? w path name)) (w-module-named name))
      (some (lambda (directory)
              (let* ((file (concatenate 'string directory name)) (key (w-find-file file)))
                (and key (w-load-module process w name file key))))
            (list (subseq path 0 (1+ (position #\\ path :from-end t))) "C:\\Windows\\System32\\"))))

(defun w-import-resolver (process w path)
  "BIND-PE-IMPORTS's resolver for the image at the Windows path PATH: each DLL is loaded first.  What a system DLL
lacks, for the image or for a forwarded export of the DLL it imports from, is a stub (W-MISSING-STUB)."
  (lambda (library)
    (let ((wanted (w-library-wanted process w path library)))
      (and wanted
           (lambda (import)
             (multiple-value-bind (address module name) (w-export wanted import)
               (or address
                   (and module (w-module/system module)
                        (w-missing-stub process w (if (eq module wanted) library (w-module/name module)) name)))))))))

(defun w-record-exports (module)
  "Enter the exports of MODULE's image in its tables, by name and by ordinal: addresses, and the texts of forwarded
ones, which W-EXPORT follows."
  (for-each-pe-export (w-module/image module) (w-module/pe module)
    (lambda (export target)
      (setf (gethash export (if (integerp export) (w-module/ordinals module) (w-module/exports module)))
            (if (stringp target) target (+ (w-module/base module) target))))))

(defun w-load-forwarded-libraries (process w module)
  "Load the DLLs that MODULE's forwarded exports name and put them before it among the modules, as the DLLs it imports
from are.  Windows loads one when an export forwarded to it is first asked for; here GetProcAddress cannot, since it
may not call DllMain.  MODULE is one of the modules already, so DLLs that forward to each other end.  One that cannot
be loaded is reported, and what is forwarded to it is no export."
  (let ((libraries '()))
    (flet ((note (export target)
             "Collect the DLL that TARGET, if it is a forwarder, names."
             (declare (ignore export))
             (let ((library (and (stringp target) (parse-pe-forwarder target))))
               (when library (pushnew (w-library-file-name library) libraries :test #'string-equal)))))
      (maphash #'note (w-module/ordinals module))
      (maphash #'note (w-module/exports module)))
    (when libraries
      (dolist (library (sort libraries #'string<))
        (handler-case (w-library-wanted process w (w-module/path module) library)
          (error (condition) (format (process/error-output process) "~&DJOS: ~A~%" condition))))
      (setf (win32/modules w) (append (remove module (win32/modules w)) (list module))))))

(defun w-record-tls (module)
  "Enter MODULE's thread-local storage, from its laid-out and relocated image: the template, the index's address and
the zeros after the template, and the callbacks."
  (let* ((image (w-module/image module)) (rva (pe-directory (w-module/pe module) +pe-tls-directory+)))
    (when rva
      (setf (w-module/tls module)
            (list (u64 image rva) (u64 image (+ rva 8)) (u64 image (+ rva 16)) (little-endian-u32 image (+ rva 32))))
      (let ((callbacks (u64 image (+ rva 24))))
        (unless (zerop callbacks)
          (setf (w-module/callbacks module)
                (let next ((at (- callbacks (w-module/base module))) (found '()))
                  (let ((callback (u64 image at)))
                    (if (zerop callback) (nreverse found) (next (+ at 8) (cons callback found)))))))))))

(defun w-map-module (process module)
  "Put MODULE's image into PROCESS's memory, each part with the rights that its section asks for."
  (let ((space (process/space process)) (base (w-module/base module)))
    (unless (map-user-range space base (+ base (page-up (w-module/size module))))
      (error "No memory left for ~A." (w-module/path module)))
    (w-write base (w-module/image module))
    (for-each-pe-mapping (w-module/pe module)
      (lambda (start end rights)
        (protect-pages space (+ base start) (+ base end) rights)
        (w-add-mapping process (+ base start) (+ base end) rights)))))

(defun w-load-module (process w name path key)
  "Loads the PE image in the file KEY (Windows path PATH), or the octets KEY, into PROCESS, its DLLs
first; returns its W-MODULE."
  (let ((bytes (if (stringp key) (w-file-octets key) key)) (*w* w))
    (unless bytes (error "There is no file ~A." path))
    (handler-case
        (let* ((pe (parse-pe bytes)) (image (lay-out-pe bytes pe))
               (base (w-claim-base w (pe/preferred-base pe) (pe/size pe)))
               (module (make-w-module (string-downcase name) path base (pe/size pe))))
          (setf (w-module/dll module) (pe-dll? pe) (w-module/pe module) pe (w-module/image module) image)
          (relocate-pe image pe base)
          (w-record-exports module)
          (bind-pe-imports image pe (w-import-resolver process w path))
          (w-record-tls module)
          (unless (zerop (pe/entry-rva pe)) (setf (w-module/entry module) (+ base (pe/entry-rva pe))))
          (w-map-module process module)
          (setf (win32/modules w) (append (win32/modules w) (list module)))
          (w-load-forwarded-libraries process w module)
          module)
      (pe-error (condition) (error "~A cannot be loaded: ~A" path condition)))))

;;; ---- running a program

(defun w-map (process start end protection)
  "Map the user range from START to END in PROCESS and record its PROTECTION, signalling an error if
memory runs out."
  (let ((space (process/space process)))
    (unless (map-user-range space start end) (error "No memory left for the program."))
    (w-add-mapping process start end protection)))

(defun w-quote-argument (s)
  "S as an argument on the command line: in double quotes if it is empty or has a space, a tab or a quote,
with the backslashes that Microsoft's rules want before a quote (W-PARSE-COMMAND-LINE reads it back)."
  (if (and (> (length s) 0) (notany (lambda (c) (find c '(#\Space #\Tab #\"))) s))
      s
      (with-output-to-string (out)
        (let ((slashes 0))
          (flet ((flush (n) (dotimes (i n) (write-char #\\ out)) (setq slashes 0)))
            (write-char #\" out)
            (dotimes (i (length s))
              (let ((c (char s i)))
                (cond ((char= c #\\) (incf slashes))
                      ((char= c #\") (flush (1+ (* 2 slashes))) (write-char c out))
                      (t (flush slashes) (write-char c out)))))
            (flush (* 2 slashes))
            (write-char #\" out))))))

(defun w-parse-command-line (line)
  "The arguments of the command line LINE by the C runtime's rules (D150): the program's name to a space or
its closing quote, then each argument, where 2N backslashes before a quote are N and the quote toggles
quoting, and 2N+1 are N and a quote; two quotes inside quotes are one."
  (let ((arguments '()) (i 0) (n (length line)))
    (flet ((space? (c) (find c '(#\Space #\Tab)))
           (finish (out) (push (get-output-stream-string out) arguments)))
      (let ((out (make-string-output-stream)) (quoted nil))
        (do () ((or (>= i n) (and (not quoted) (space? (char line i)))))
          (if (char= (char line i) #\") (setq quoted (not quoted)) (write-char (char line i) out))
          (incf i))
        (finish out))
      (do () (nil)
        (do () ((or (>= i n) (not (space? (char line i))))) (incf i))
        (when (>= i n) (return))
        (let ((out (make-string-output-stream)) (quoted nil))
          (do () ((or (>= i n) (and (not quoted) (space? (char line i)))))
            (let* ((end (or (position #\\ line :start i :test #'char/=) n)) (slashes (- end i)))
              (setq i end)
              (cond ((and (< i n) (char= (char line i) #\"))
                     (dotimes (k (floor slashes 2)) (write-char #\\ out))
                     (cond ((oddp slashes) (write-char #\" out))
                           ((and quoted (< (1+ i) n) (char= (char line (1+ i)) #\")) (write-char #\" out) (incf i))
                           (t (setq quoted (not quoted))))
                     (incf i))
                    (t (dotimes (k slashes) (write-char #\\ out))
                       (when (and (= slashes 0) (< i n)) (write-char (char line i) out) (incf i))))))
          (finish out))))
    (nreverse arguments)))

(defconstant +w-tls-slots+ 64 "The TLS blocks a program's images can have, those loaded later included.")

(defun w-install-tls (thread module index)
  "Makes THREAD's TLS block of MODULE, a copy of its template, the INDEXth of the thread's array,
and writes the index where the image says."
  (when (>= index +w-tls-slots+) (error "Too many modules with thread-local storage."))
  (destructuring-bind (start end index-address zero-fill) (w-module/tls module)
    (let ((block (w-allocate (+ (- end start) zero-fill 16) t)))
      (when (> end start) (w-write block (w-read start (- end start))))
      (push block (w-thread/tls-blocks thread))
      (w-put-u64 (+ (w-thread/tls-array thread) (* 8 index)) block)
      (unless (= index-address 0) (w-put-u32 index-address index)))))

(defun w-fill-teb (thread stack-top stack-bytes pid tid)
  "Write THREAD's TEB (NT_TIB, ClientId, TLS array, PEB), the rest of its pages zero (D151)."
  (let ((teb (make-array +w-teb-bytes+ :element-type '(unsigned-byte 8) :initial-element 0)) (address (w-thread/teb thread)))
    (mapc (lambda (entry)
            (destructuring-bind (at word) entry
              (put-u64 teb at word)))
          (list (list #x08 stack-top) (list #x10 (- stack-top stack-bytes)) (list #x30 address)
                (list #x40 pid) (list #x48 tid) (list #x58 (w-thread/tls-array thread)) (list #x60 +w-peb+)
                (list #x1478 (- stack-top stack-bytes))))
    (w-write address teb)))

(defun w-notifications (w reason)
  "The calls (function base reason 0) that tell the modules of W of the process (REASON 1) or a thread (2)
starting, dependencies first, or ending (0 and 3), dependencies last: their TLS callbacks and DllMains (D151)."
  (let ((calls (mapcan (lambda (m)
                         (append (mapcar (lambda (c) (list c (w-module/base m) reason 0)) (w-module/callbacks m))
                                 (when (and (w-module/dll m) (/= (w-module/entry m) 0))
                                   (list (list (w-module/entry m) (w-module/base m) reason 0)))))
                       (remove-if #'w-module/system (win32/modules w)))))
    (if (member reason '(0 3)) (reverse calls) calls)))

;;; ---- KUSER_SHARED_DATA: the clocks a program reads without a call, one page that every program maps (D152)

(defconstant +w-shared-data+ #x7FFE0000 "Where a program finds KUSER_SHARED_DATA.")
(defvar *w-shared-frame* 0 "The frame of KUSER_SHARED_DATA, or 0 before the first program.")
(defvar *w-shared-programs* '() "The processes that map it, while the thread that keeps its clocks runs.")
(defvar *w-shared-lock* (make-mutex :name "win32 shared data") "Over *W-SHARED-PROGRAMS* and the frame's making.")
(defvar *w-realtime-base* nil "The FILETIME, in 100 ns units, at monotonic time zero.")

(defun w-shared-set-time (frame at value)
  "Write VALUE as the KSYSTEM_TIME at AT in FRAME, in the order a reader that loops on High1Time = High2Time needs."
  (%mem-set32 (+ frame at 8) (ldb (byte 32 32) value))
  (%mem-set32 (+ frame at) (ldb (byte 32 0) value))
  (%mem-set32 (+ frame at 4) (ldb (byte 32 32) value)))

(defun w-shared-tick (frame)
  "Bring FRAME's clocks to now: interrupt time and system time in 100 ns units, the tick count in milliseconds."
  (let ((now (floor (monotonic-ns) 100)))
    (unless *w-realtime-base* (setq *w-realtime-base* (- (+ (* (+ (w-unix-time) 11644473600) 10000000)) now)))
    (w-shared-set-time frame #x08 now)
    (w-shared-set-time frame #x14 (+ *w-realtime-base* now))
    (w-shared-set-time frame #x320 (floor now 10000))
    (%mem-set32 frame (ldb (byte 32 0) (floor now 10000)))))

(defun w-shared-frame ()
  "The frame of KUSER_SHARED_DATA, made and filled the first time."
  (when (= *w-shared-frame* 0)
    (let ((frame (%with-kernel-lock (%frame-allocate))))
      (when (= frame 0) (error "No frame is left for KUSER_SHARED_DATA."))
      (do ((at 0 (+ at 4))) ((>= at 4096)) (%mem-set32 (+ frame at) 0))
      (%mem-set32 (+ frame 4) #x01000000)                 ; TickCountMultiplier: the tick count is in ms
      (%mem-set32 (+ frame #x260) 19045)                  ; NtBuildNumber
      (%mem-set32 (+ frame #x264) 1)                      ; NtProductType: a workstation
      (%mem-set32 (+ frame #x268) 1)                      ; ProductTypeIsValid
      (%mem-set32 (+ frame #x26C) 10)                     ; NtMajorVersion
      (%mem-set32 (+ frame #x270) 0)                      ; NtMinorVersion
      (%mem-set32 (+ frame #x2C0) 64)                     ; ActiveProcessorCount... of the processors' bits, enough
      (w-shared-tick frame)
      (setq *w-shared-frame* frame)))
  *w-shared-frame*)

(defun w-map-shared-data (process)
  "Map KUSER_SHARED_DATA into PROCESS, read-only, and keep its clocks while a program maps it."
  (call-with-mutex *w-shared-lock*
    (lambda ()
      (%user-map-frame (process/space process) +w-shared-data+ (w-shared-frame))
      (unless *w-shared-programs*
        (make-thread #'w-shared-clock :name "win32 clocks"))
      (push process *w-shared-programs*))))

(defun w-program-over? (process)
  "Whether PROCESS, which may not have started its threads yet, has ended."
  (and (or (process/tasks process) (process/exit-code process) (process/signal process)) (process-done? process)))

(defun w-shared-clock ()
  "Keep KUSER_SHARED_DATA's clocks every millisecond while a program that maps it runs."
  (let next ()
    (when (call-with-mutex *w-shared-lock*
            (lambda ()
              (setq *w-shared-programs* (remove-if #'w-program-over? *w-shared-programs*))
              (when (and *w-shared-programs* (/= *w-shared-frame* 0))
                (w-shared-tick *w-shared-frame*)
                t)))
      (sleep 1/1000)
      (next))))

(defun w-shared-forget (process)
  "PROCESS has ended: it no longer keeps KUSER_SHARED_DATA, whose frame goes back with the last program's mapping."
  (call-with-mutex *w-shared-lock*
    (lambda ()
      (setq *w-shared-programs* (remove process *w-shared-programs*))
      (when (and (null *w-shared-programs*) (/= *w-shared-frame* 0))
        (let ((frame *w-shared-frame*))
          (setq *w-shared-frame* 0)
          (%with-kernel-lock (%frame-release frame)))))))

(defun w-prepare (process w thread exe-path exe-key files)
  "Lays out PROCESS's address space for the program EXE-KEY, a file's key or octets: the system image, its
images, THREAD's TEB, the PEB, TLS, heap, stack and start table.  FILES are its standard W-FILEs or NIL (D150).
Returns the first RIP and RSP."
  (let ((*w* w) (*w-process* process) (*w-thread* thread) (*demand-process* process))
    (setf (win32/modules w) (w-system-modules))
    ;; the system image: the ring-3 code and the stubs, read and execute; the data page
    (let ((code (make-array #x10000 :element-type '(unsigned-byte 8) :initial-element #xCC)))
      (when (> (* 32 (length *w-functions*)) #xF000) (error "Too many system functions for their stubs."))
      (replace code +w-ring3-code+)
      (replace code (w-ring3-unwind-octets) :start1 +w-ring3-functions+)
      (dotimes (index (length *w-functions*))
        (let ((kind (third (aref *w-functions* index))))
          (unless (member kind '(:code :data))
            (replace code (w-stub-bytes index kind) :start1 (+ #x1000 (* 32 index))))))
      (w-map process +w-system-base+ (+ +w-system-base+ #x10000) 5)
      (w-write +w-system-base+ code)
      (protect-pages (process/space process) +w-system-base+ (+ +w-system-base+ #x10000) 5))
    (w-map process +w-data+ (+ +w-data+ #x1000) 3)
    (w-map process (+ +w-system-base+ +w-missing-stubs+) (+ +w-system-base+ +w-missing-stubs+ (* 32 +w-missing-limit+)) 5)
    (when (win32/library w)
      (w-map process (+ +w-system-base+ +w-callback-stubs+) (+ +w-system-base+ +w-callback-stubs+ (* 32 +w-callback-limit+)) 5))
    (w-map process +w-teb+ (+ +w-peb+ #x1000) 3)
    (w-map-shared-data process)
    ;; the heap and the stack: pages filled on first touch
    (setf (process/maps process)
          (cons (make-vma +w-heap-base+ (+ +w-heap-base+ +w-heap-bytes+) 3) (process/maps process)))
    (setf (process/maps process)
          (cons (make-vma (- +stack-top+ +stack-bytes+) +stack-top+ 3) (process/maps process)))
    (map-user-range (process/space process) (- +stack-top+ #x10000) +stack-top+)
    ;; the standard FILEs and descriptors 0-2
    (dotimes (k 3)
      (let ((file (or (nth k files) (make-w-file nil (case k (0 :input) (1 :output) (t :error))))))
        (setf (gethash (nth k (win32/standard w)) (win32/handles w)) (w-file-keep file))
        (setf (gethash (+ +w-data+ +w-iob+ (* 48 k)) (win32/files w)) file)
        (vector-push-extend (w-file-keep file) (win32/descriptors w))
        (w-put-u32 (+ +w-data+ +w-iob+ (* 48 k) 24) k)))
    (w-set-arguments)
    (let* ((exe (w-load-module process w (subseq exe-path (1+ (position #\\ exe-path :from-end t))) exe-path exe-key))
           (images (remove-if #'w-module/system (win32/modules w)))
           (with-tls (remove-if-not #'w-module/tls images))
           ;; a program's entry; a foreign library's process serves Lisp's calls instead, once its DllMains have run (D153)
           (table (list (if (win32/library w)
                            (list 0 (w-function-address "DjosLibraryServe") 0 (w-function-address "ExitProcess"))
                            (list 0 (w-module/entry exe) +w-peb+ (w-function-address "ExitProcess"))))))
      (setf (w-thread/tls-array thread) (w-allocate (* 8 +w-tls-slots+) t)
            (w-thread/id thread) (process/pid process))
      ;; TLS: each image's block, its index written where the image says
      (for-each-from 0 1 with-tls (lambda (index m) (w-install-tls thread m index)))
      ;; the start table: the DLLs (dependencies first), then the program's own TLS callbacks
      (setq table (append (w-notifications w 1) table))
      (let ((b (make-array (* 32 (length table)) :element-type '(unsigned-byte 8) :initial-element 0)))
        (when (> (length b) #x400) (error "Too many modules to start."))
        (for-each-from 0 1 table
          (lambda (k entry) (for-each-from 0 1 entry (lambda (j word) (put-u64 b (+ (* 32 k) (* 8 j)) word)))))
        (w-write +w-data+ b))
      ;; the TEB, and the PEB (ImageBaseAddress)
      (w-fill-teb thread +stack-top+ +stack-bytes+ (process/pid process) (process/pid process))
      (w-put-u64 (+ +w-peb+ #x10) (w-module/base exe))
      (w-put-u64 (+ +w-peb+ #x30) +w-heap-base+)          ; ProcessHeap
      ;; ProcessParameters, in the PEB's page: Microsoft's CRT reads its Flags at exit (D150)
      (w-put-u64 (+ +w-peb+ #x20) (+ +w-peb+ #x800))
      (for-each-from #x20 8 (win32/standard w) (lambda (o handle) (w-put-u64 (+ +w-peb+ #x800 o) handle)))
      (values (+ +w-system-base+ (cdr (assoc :start +w-ring3-entries+)))
              (- +stack-top+ 64)))))

(defparameter *w-default-environment*
  '("COMSPEC=C:\\Windows\\System32\\cmd.exe" "PATH=C:\\Windows\\System32;C:\\Windows;C:\\"
    "PATHEXT=.COM;.EXE;.BAT;.CMD" "SystemDrive=C:" "SystemRoot=C:\\Windows" "windir=C:\\Windows"
    "TEMP=C:\\Temp" "TMP=C:\\Temp" "OS=Windows_NT" "USERNAME=djos" "USERPROFILE=C:\\")
  "The environment a Windows program gets when RUN-WINDOWS-PROGRAM is given none (D150).")

(defun run-windows-program (program &key arguments (environment *w-default-environment*) (root "/")
                                         (directory "/") (wait t) input
                                         (terminal nil terminal-supplied?)
                                         (output *standard-output* output-supplied?)
                                         (error-output *error-output* error-output-supplied?))
  "Runs PROGRAM, a Win32 x64 console or GUI program (a Windows path on drive C:, whose root is the DJOS
directory ROOT, or a PE file's octets), in ring 3 with ARGUMENTS after argv[0], a list, or a string: the
rest of the command line as it is, which cmd.exe's /c takes better than quoted words; and ENVIRONMENT
(\"NAME=value\" strings), in the working DIRECTORY (in the drive's terms). Imports resolve against the
built-in system DLLs or PE files beside the program; calling one of a system DLL that DJOS lacks ends the
program, which says so. What it writes to stdout and stderr goes to OUTPUT and ERROR-OUTPUT, and what it
reads from stdin comes from the stream INPUT (NIL: it is at its end).  With TERMINAL, all three are the
console; it defaults to true as RUN-PROGRAM's does.  With WAIT, returns its exit code once it ends (NIL
and the signal when an exception or Ctrl-C ended it); without, the PROCESS (D122, D150)."
  (let* ((root (normalize-path (namestring root) "/"))
         (name (if (typep program '(or string pathname)) (namestring program) "C:\\program.exe"))
         ;; a program looks for switches after a "/" in its command line
         (name (if (string-prefix? "/" name) (w-windows-path name) name))
         (w (make-win32 root (normalize-path directory "/")
                        (if (stringp arguments)
                            (w-parse-command-line (concatenate 'string (w-quote-argument name) " " arguments))
                            (cons name arguments))
                        environment))
         (terminal (and (if terminal-supplied?
                            terminal
                            (and *debugger-interactive* wait (null input)
                                 (not output-supplied?) (not error-output-supplied?)))
                        (console-tty)))
         (holder nil) (started nil)
         (process (unwind-protect
                       (prog1 (w-start w name (if (typep program '(or string pathname)) nil program) output error-output
                                       (lambda (process)
                                         (when (stringp arguments)
                                           (setf (win32/command-line w)
                                                 (concatenate 'string (w-quote-argument name) " " arguments)))
                                         (when input (setf (process/input process) (list input)))
                                         (when terminal
                                           (setq holder process)
                                           (tty-attach terminal process))))
                         (setq started t))
                    (when (and holder (not started)) (tty-detach terminal holder))))
         (tty-thread (and terminal (tty-start-input terminal))))
    (cond (wait (process-wait process)
                (when tty-thread (join-thread tty-thread))
                (values (process/exit-code process) (process/signal process)))
          (t process))))

(defun w-start (w program image output error-output receiver &optional files)
  "Starts PROGRAM, a Windows path, or the PE file's octets IMAGE, with the state W, as a new process with
its streams OUTPUT and ERROR-OUTPUT; calls RECEIVER with the process before its thread runs, and returns
it.  FILES are the W-FILEs of its stdin, stdout and stderr, NIL for the console's (D150)."
  (let* ((exe-key (if image nil (let ((*w* w)) (or (w-find-file program) (error 'file-error :pathname program)))))
         (space (address-space-create)))
    (when (eql space 0) (error "No memory left for an address space."))
    (let* ((thread (build-thread program nil))
           (w-thread (make-w-thread +w-teb+))
           (process (make-process space program thread output error-output))
           (started nil))
      (unwind-protect
           (let ((pid (next-pid)))
             (setf (process/win32 process) w
                   (process/pid process) pid (process/pgid process) pid (process/sid process) pid)
             (funcall receiver process)
             (multiple-value-bind (start rsp)
                 (w-prepare process w w-thread (w-windows-path (let ((*w* w)) (w-drive-path program))) (or image exe-key) files)
               (let ((task (make-task process thread pid)))
                 (setf (process/tasks process) (list task)
                       (process-task/win32 task) w-thread
                       (w-thread/task w-thread) task
                       (win32/threads w) (list w-thread))
                 (call-with-mutex *process-lock* (lambda () (push (cons thread task) *processes*)))
                 (when (eql 0 (start-task task (lambda () (%thread-create-any nil thread space start rsp +w-teb+ nil))))
                   (error "Cannot make the program's thread: no room left for its stack."))
                 (setq started t))))
        (unless started
          (w-shared-forget process)
          (w-release-handles w)
          (let ((parent (process/parent process)))
            (when parent (setf (process/children parent) (remove process (process/children parent)))))
          (call-with-mutex *process-lock*
                           (lambda () (setq *processes* (remove thread *processes* :key #'car))))
          (%address-space-free space)))
      process)))

(import '(run-windows-program) "COMMON-LISP-USER")
