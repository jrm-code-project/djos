;;; -*- mode: lisp; -*-
;;;; win32.lisp -- Win32 console programs in ring 3 (D122): PE images (an .exe and the DLLs it
;;;; names) loaded into an address space of their own, run by a ring-3 thread whose GS base is its
;;;; TEB, as on Windows x64.  KERNEL32.dll, msvcrt.dll and USER32.dll are this file's: each of their
;;;; functions is a stub in the system image that enters the kernel with SYSCALL (RAX its index, R10
;;;; the first argument, as NT's own stubs do) and is done here in Lisp, on the process as a
;;;; processes.lisp PROCESS (its mappings, demand paging, exceptions, PROCESS-WAIT); the functions
;;;; that call the program back (_initterm, qsort) and the start, which calls the TLS callbacks,
;;;; each DllMain and the entry point, are ring-3 machine code (+W-RING3-CODE+, from clc-programs.lisp
;;;; WIN32-RING3-LAP).  A program's paths are Windows paths on drive C:, whose root is a directory of
;;;; DJOS's (RUN-WINDOWS-PROGRAM's :ROOT).  The heap's blocks are kept in Lisp, by address.

(in-package "DJOS-SYSTEM")

;;; ---- what the native API (NTSTATUS) and COM (HRESULT) answer, where more than one file does; the tables that turn
;;; one kind of code into another keep the numbers

(defconstant +w-status-access-violation+ #xC0000005 "STATUS_ACCESS_VIOLATION.")
(defconstant +w-status-invalid-handle+ #xC0000008 "STATUS_INVALID_HANDLE.")
(defconstant +w-status-invalid-parameter+ #xC000000D "STATUS_INVALID_PARAMETER.")
(defconstant +w-status-access-denied+ #xC0000022 "STATUS_ACCESS_DENIED.")
(defconstant +w-status-name-not-found+ #xC0000034 "STATUS_OBJECT_NAME_NOT_FOUND.")
(defconstant +w-e-invalid-argument+ #x80070057 "E_INVALIDARG.")
(defconstant +w-e-fail+ #x80004005 "E_FAIL.")
(defconstant +w-e-no-interface+ #x80004002 "E_NOINTERFACE.")
(defconstant +w-e-not-implemented+ #x80004001 "E_NOTIMPL.")
(defconstant +w-status-pending+ #x103 "STATUS_PENDING.")
(defconstant +w-status-buffer-overflow+ #x80000005 "STATUS_BUFFER_OVERFLOW.")
(defconstant +w-status-unsuccessful+ #xC0000001 "STATUS_UNSUCCESSFUL.")
(defconstant +w-status-end-of-file+ #xC0000011 "STATUS_END_OF_FILE.")
(defconstant +w-status-io-timeout+ #xC00000B5 "STATUS_IO_TIMEOUT.")
(defconstant +w-status-stack-overflow+ #xC00000FD "STATUS_STACK_OVERFLOW.")
(defconstant +w-status-cancelled+ #xC0000120 "STATUS_CANCELLED.")
(defconstant +w-status-invalid-connection+ #xC0000140 "STATUS_INVALID_CONNECTION.")
(defconstant +w-status-pipe-broken+ #xC000014B "STATUS_PIPE_BROKEN.")
(defconstant +w-status-pipe-disconnected+ #xC00000B0 "STATUS_PIPE_DISCONNECTED.")
(defconstant +w-status-graceful-disconnect+ #xC000020C "STATUS_CONNECTION_DISCONNECTED.")
(defconstant +w-status-connection-reset+ #xC000020D "STATUS_CONNECTION_RESET.")
(defconstant +w-status-not-found+ #xC0000225 "STATUS_NOT_FOUND.")
(defconstant +w-e-pointer+ #x80004003 "E_POINTER.")
(defconstant +w-e-not-supported+ #x80070032 "HRESULT_FROM_WIN32 (ERROR_NOT_SUPPORTED).")
(defconstant +w-e-unexpected+ #x8000FFFF "E_UNEXPECTED.")
(defconstant +w-e-out-of-memory+ #x8007000E "E_OUTOFMEMORY.")

;;; ---- the address space

(defconstant +w-system-base+ #x7FF000000000 "The system image: the ring-3 code, then the stubs.")
(defconstant +w-stubs+ (+ #x7FF000000000 #x1000) "The functions' stubs, 32 bytes each.")
(defconstant +w-data+ (+ #x7FF000000000 #x10000) "The system image's data page.")
(defconstant +w-teb+ (+ #x7FF000000000 #x20000) "The thread's TEB (its GS base).")
(defconstant +w-peb+ (+ #x7FF000000000 #x22000) "The PEB.")
(defconstant +w-tebs+ (+ #x7FF000000000 #x24000) "The TEBs of the threads after the first, +W-TEB-BYTES+ each (D151).")
(defconstant +w-teb-bytes+ #x2000 "A thread's TEB and, from +W-THREAD-STRERROR+, what the C runtime keeps per thread.")
(defconstant +w-thread-strerror+ #x1E00 "In a TEB's pages: strerror's buffer, 256 bytes (D151).")
(defconstant +w-thread-tm+ #x1F80 "In a TEB's pages: localtime's struct tm.")
(defconstant +w-thread-errno+ #x1FF0 "In a TEB's pages: the C runtime's errno.")
(defconstant +w-heap-base+ #x10000000000 "The heap's first byte.")
(defconstant +w-heap-bytes+ (* 4 1024 1024 1024) "The heap's mapping, filled on first touch.")

;;; the data page: the start table at 0, then
(defconstant +w-iob+ #x400 "stdin, stdout, stderr: three FILEs of 48 bytes.")
(defconstant +w-fmode+ #x508 "Byte offset reserved for _fmode, the CRT's default file mode, in the system data page.")
(defconstant +w-acmdln+ #x510 "Byte offset of the narrow command line pointer in the system data page.")
(defconstant +w-initenv+ #x518 "Byte offset of the initial environment vector pointer in the system data page.")
(defconstant +w-argc+ #x520 "__argc, an int.")
(defconstant +w-argv+ #x528 "__argv, a char **.")
(defconstant +w-environ+ #x530 "_environ, a char **.")
(defconstant +w-wargv+ #x700 "__wargv, a wchar_t ** (D123).")
(defconstant +w-wenviron+ #x708 "_wenviron, a wchar_t **.")
(defconstant +w-wcmdln+ #x710 "GetCommandLineW's string.")

(defparameter +w-ring3-code+
  '(#x48 #x83 #xEC #x20 #x48 #xBB #x0 #x0 #x1 #x0 #xF0 #x7F #x0 #x0 #x48 #x8B #x3 #x48 #x85 #xC0
    #x74 #x14 #x48 #x8B #x4B #x8 #x48 #x8B #x53 #x10 #x4C #x8B #x43 #x18 #x48 #x83 #xC3 #x20 #xFF
    #xD0 #xEB #xE4 #x48 #x8B #x43 #x8 #x48 #x8B #x4B #x10 #xFF #xD0 #x89 #xC1 #x48 #x8B #x43 #x18
    #xFF #xD0 #xEB #xFE #x53 #x56 #x48 #x83 #xEC #x28 #x48 #x89 #xCB #x48 #x89 #xD6 #x48 #x39 #xF3
    #x73 #x10 #x48 #x8B #x3 #x48 #x85 #xC0 #x74 #x2 #xFF #xD0 #x48 #x83 #xC3 #x8 #xEB #xEB #x48 #x83
    #xC4 #x28 #x5E #x5B #xC3 #x53 #x56 #x57 #x41 #x54 #x41 #x55 #x41 #x56 #x41 #x57 #x48 #x83 #xEC
    #x20 #x49 #x89 #xCC #x49 #x89 #xD5 #x4D #x89 #xC6 #x4D #x89 #xCF #xBB #x1 #x0 #x0 #x0 #x4C #x39
    #xEB #x73 #x50 #x48 #x89 #xDE #x48 #x85 #xF6 #x74 #x42 #x48 #x89 #xF0 #x48 #x83 #xE8 #x1 #x49
    #xF #xAF #xC6 #x49 #x8D #x3C #x4 #x48 #x89 #xF9 #x4A #x8D #x14 #x37 #x41 #xFF #xD7 #x85 #xC0
    #x7E #x25 #x4E #x8D #x14 #x37 #x4D #x89 #xF3 #x8A #x7 #x41 #x8A #xA #x88 #xF #x41 #x88 #x2 #x48
    #x83 #xC7 #x1 #x49 #x83 #xC2 #x1 #x49 #x83 #xEB #x1 #x75 #xE8 #x48 #x83 #xEE #x1 #xEB #xB9 #x48
    #x83 #xC3 #x1 #xEB #xAB #x48 #x83 #xC4 #x20 #x41 #x5F #x41 #x5E #x41 #x5D #x41 #x5C #x5F #x5E
    #x5B #xC3 #xF #x5 #x4D #x85 #xD2 #x74 #x16 #x48 #x83 #xEC #x28 #xFF #xD0 #x48 #x83 #xC4 #x28
    #x49 #x89 #xC2 #xB8 #xFF #xFF #x0 #x0 #xF #x5 #xEB #xE5 #xC3)
  "WIN32-RING3-LAP (clc-programs.lisp) assembled at the system image's base.")

(defparameter +w-ring3-entries+ '((:start . 0) (:start-next . 14) (:initterm . 62) (:qsort . 102) (:callback-entry . 235))
  "The offsets of the ring-3 routines in +W-RING3-CODE+.")

;;; ---- a program's state

(defstruct (w-module (:conc-name w-module/)
                     (:predicate w-module?) (:constructor make-w-module (name path base size)) (:copier nil))
  "A program's executable or DLL, with its address range, exports, TLS initialization data and resource image."
  (name nil :read-only t)                                  ; its file name, lower case ("libtcc.dll")
  (path nil :read-only t)                                  ; its Windows path
  (base nil :read-only t) (size nil :read-only t)
  (entry 0)                             ; its entry point's address, or 0
  (exports (make-hash-table :test 'equal) :read-only t) ; name -> address, or a forwarder's text (W-EXPORT)
  (ordinals (make-hash-table) :read-only t)          ; ordinal -> the same
  (tls nil)                             ; (template-start template-end index-address zero-fill)
  (callbacks '())                       ; the TLS callbacks' addresses
  (system nil)                          ; true for this file's DLLs
  (dll nil)
  (pe nil)                              ; its headers, a PE (D214), and
  (image nil))                          ; its image as laid out (octets), for its resources; both NIL for a system DLL

(defstruct (w-file (:conc-name w-file/)
                   (:predicate w-file?) (:constructor make-w-file (key console)) (:copier nil))
  "An open CRT file or console stream. For a disk file, POSITION is a byte offset in the buffered data
and DIRTY marks changes that still need writing to the volume. PENDING holds a console's octets taken
from its input and not read, and what ungetc pushed back (D150)."
  (key nil :read-only t)                                   ; the DJOS path, or NIL for the console
  (console nil :read-only t)                               ; :INPUT, :OUTPUT, :ERROR, :NULL, :DIRECTORY, :PIPE-READ, :PIPE-WRITE or NIL
  (pending nil)
  (refs 0)                              ; the handles and descriptors that hold it, in every program (D150)
  (data nil)                            ; the file's bytes, an adjustable octet vector, or a PIPE
  (position 0)
  (writable nil) (dirty nil) (append nil) (eof nil)
  (completion nil) (modes 0))           ; where its operations are told of, and how (D152)

(defstruct (win32 (:conc-name win32/) (:predicate win32?)
                  (:constructor make-win32 (root cwd arguments environment)) (:copier nil))
  "Per-process Windows state, including the drive mapping, loaded modules, heap, files and callback mailboxes."
  (root nil :read-only t)                                  ; the DJOS directory that is C:\ ("/" or "/w")
  (cwd nil)                                                ; the working directory in the drive's terms ("/tcc")
  (arguments nil :read-only t)                             ; argv, argv[0] first
  (environment nil)                                        ; strings "NAME=value"
  (command-line nil)                    ; the command line as CreateProcess had it (D150), or NIL: made from argv
  (missing (make-array 0 :adjustable t :fill-pointer 0) :read-only t) ; (dll . name) of the imports bound to a
                                        ; stub that ends the program (D150)
  (handles (make-hash-table) :read-only t)           ; KERNEL32 handle -> W-FILE, PROCESS or another object (D150)
  (next-handle #x100)
  (reservations (make-hash-table) :read-only t)      ; VirtualAlloc's: address -> bytes (D150)
  (standard (list #x10 #x14 #x18) :read-only t)      ; the handles of stdin, stdout and stderr (D150)
  (exit-functions '())                  ; atexit's, the last registered first (D150)
  (modules '())                         ; the PE images and system DLLs, in load order
  (heap-next +w-heap-base+)
  (blocks (make-hash-table) :read-only t)            ; address -> size of a block in use
  (global-sizes (make-hash-table) :read-only t)      ; address -> the size GlobalAlloc or LocalAlloc was asked for (D162)
  (com-objects (make-hash-table) :read-only t)       ; D163: DJOS's own COM objects by address (W-COM), and their vtables by kind
  (free (make-hash-table) :read-only t)              ; size -> addresses of free blocks of that size
  (files (make-hash-table) :read-only t)             ; FILE address -> W-FILE
  (descriptors (make-array 8 :initial-element nil :adjustable t :fill-pointer 0) :read-only t)
  (tls-slots (make-array 1088 :initial-element nil) :read-only t) ; TlsAlloc's: NIL, T or FlsAlloc's callback (D151)
  (lock (make-mutex :name "win32 calls") :read-only t) ; held while Lisp does a call of the program's (D151)
  (threads '())                         ; its W-THREADs that have not ended (D151)
  (free-tebs '()) (next-teb +w-tebs+)   ; TEBs of threads that ended, and the first never used
  (service nil)                         ; its W-SERVICE: operations under way, alarms, the thread pool (D152)
  (works (make-hash-table) :read-only t) ; the thread pool's work by address (win32-threads.lisp)
  (parked '())                          ; (key woken) of the threads in WaitOnAddress or on a condition variable
  (claims '())                          ; the addresses its images take: (start . end)
  (function-tables '())                 ; RtlAddFunctionTable's: (table count base)
  (vectored '())                        ; AddVectoredExceptionHandler's functions, in calling order
  (exiting nil)                         ; true once ExitProcess was called
  (filter 0)                            ; SetUnhandledExceptionFilter's
  (gui nil)                             ; the first W-GUI of its threads', which holds what they share (win32-gui.lisp, D123)
  (guis '())                            ; the W-GUIs of its threads that have not ended, oldest first
  (library nil))                        ; a W-LIBRARY when the process only serves a foreign library's calls (D153)

(defstruct (w-thread (:conc-name w-thread/) (:predicate w-thread?) (:constructor make-w-thread (teb)) (:copier nil))
  "A thread of a Win32 program (D151): its TEB, stack and TLS blocks, the Lisp thread that does the calls
which call the program back, and how it ended."
  (teb nil :read-only t)                ; its address
  (id 0)                                ; its thread id
  (task nil)                            ; its PROCESS-TASK, once it runs
  (tls-array 0)                         ; its array of TLS blocks, +W-TLS-SLOTS+ long (D150)
  (tls-blocks '())                      ; those blocks, for the heap
  (last-error nil)                      ; the error a running call set, for the TEB (W-WITH-ERROR), or NIL
  (to-lisp (cons nil (make-waitqueue)) :read-only t)     ; the mailboxes between the program's thread and its Lisp
  (to-program (cons nil (make-waitqueue)) :read-only t)  ; thread, which runs the calls that call it back (D123)
  (lisp-thread nil)
  (apcs '())                            ; (function . arguments) queued to it (D152)
  (mutexes '())                         ; the mutexes it owns
  (under '())                           ; (rsp context dispatcher) of the calls handling an exception makes
  (stack nil)                           ; (start . bytes) of a stack made for it
  (start nil)                           ; (rsp table) until it runs
  (suspended 0)                         ; its suspend count while it has not run
  (exit-code nil)
  (gui nil)                             ; its W-GUI: windows, message queue, input state (win32-gui.lisp)
  (name ""))

(defvar *w* nil "The running program's WIN32, during one of its calls.")
(defvar *w-process* nil "The running program's PROCESS.")
(defvar *w-frame* nil "The frame of the call, or NIL in the program's Lisp thread (D123).")
(defvar *w-args* '() "The call's first 12 arguments, in the program's Lisp thread (D123).")
(defvar *w-thread* nil "The running thread's W-THREAD, during one of its calls (D151).")
(defvar *w-invokes* '() "In a Lisp thread: the calls it does, innermost first: (rsp frame block), which is also
the catch tag that ends the call (D151).")
(defvar *w-block* 0 "The thread block of the program's thread, during one of its calls.")

(defun %w-space ()
  "Return the current Windows process's address space for user memory operations."
  (process/space *w-process*))

;;; ---- the calls

(defun %w-arg (k)
  "The K-th integer argument of the call, as a 64-bit word: R10 (RCX), RDX, R8, R9, then the stack
above the return address and the shadow space. On the Lisp thread use the saved argument list instead."
  (let ((frame *w-frame*))
    (if (null frame)
        (or (nth k *w-args*) 0)
    (case k
      (0 (%frame-word frame #.(djos-constants:frame-offset :r10)))
      (1 (%frame-word frame #.(djos-constants:frame-offset :rdx)))
      (2 (%frame-word frame #.(djos-constants:frame-offset :r8)))
      (3 (%frame-word frame #.(djos-constants:frame-offset :r9)))
      (t (or (user-u64 (%w-space) (+ (%frame-word frame #.(djos-constants:frame-offset :rsp)) 8 (* 8 k)))
             0))))))

(defun w-int (k)
  "The K-th argument as a C int (32 bits, signed)."
  (let ((low (ldb (byte 32 0) (%w-arg k)))) (if (logbitp 31 low) (- low #x100000000) low)))

(defun w-uint (k)
  "Read argument K as an unsigned 32-bit C integer."
  (ldb (byte 32 0) (%w-arg k)))

(defun w-double-bits (bits)
  "Interpret the low 64 bits of BITS as a double-precision floating-point value."
  (make-double-from-halves (ldb (byte 32 32) bits) (ldb (byte 32 0) bits)))

(defun w-bits-of-double (x)
  "Convert X to double precision and return its 64-bit representation as an integer."
  (let ((x (coerce x 'double-float)))
    (+ (ash (%object-ref x 0) 32) (%object-ref x 1))))

(define-condition w-fault (error)
  ((address :initarg :address :reader w-fault-address) (write :initarg :write :reader w-fault-write))
  (:report (lambda (c stream) (format stream "The program's memory at ~X is not ~:[readable~;writable~]."
                                      (w-fault-address c) (w-fault-write c))))
  (:documentation "A call was given an address the program cannot use: an access violation of its own (D151)."))

(defun call-with-w-lock (w thunk)
  "Call THUNK holding the lock of the program W's calls, which the thread may hold already (D151)."
  (call-with-recursive-mutex (win32/lock w) thunk))

(defvar *w-keep-lock* nil "True where W-UNLOCKED is not to let the lock go: what is done there does not wait (D152).")

(defun w-unlocked (thunk)
  "Call THUNK, which may wait, without the program's lock, so that its other threads' calls go on (D151)."
  (let ((lock (win32/lock *w*)))
    (if (and (holding-mutex? lock) (not *w-keep-lock*))
        (progn (release-mutex lock) (unwind-protect (funcall thunk) (grab-mutex lock)))
        (funcall thunk))))

(defun %win32-call (task frame block)
  "A Win32 program's SYSCALL: its function, by the index in RAX; the result goes to the frame's RAX
whole (64 bits), which the kernel keeps.  A function that gives :RESUMED has set the frame itself, and one
that gives :ENDED ends the thread (D151)."
  (let* ((*w-process* (process-task/process task)) (*w* (process/win32 *w-process*)) (*w-thread* (process-task/win32 task))
         (*w-frame* frame) (*w-block* block)
         (index (ldb (byte 32 0) (%frame-word frame #.(djos-constants:frame-offset :rax))))
         (entry (and (< index (length *w-functions*)) (aref *w-functions* index))))
    ;; a call that may call the program back, or the result of such a callback (D123)
    (cond ((= index #xFFFF) (%w-resume (list :result (%frame-word frame #.(djos-constants:frame-offset :r10))
                                             ;; XMM0, a floating-point result (D153)
                                             (ldb (byte 64 0) (%frame-word (- block #.djos-constants:+user-fxsave-bytes+) 160)))))
          ;; a Lisp callback of a foreign library's (D153): its id in RAX's high half, and XMM0-3 for its arguments
          ((and entry (eq (fourth entry) 'w-lisp-callback))
           (w-invoke 'w-lisp-callback
                     (list* (ldb (byte 32 32) (%frame-word frame #.(djos-constants:frame-offset :rax)))
                            (append (map-range 0 4 (lambda (k) (user-xmm block k)))
                                    (map-range 0 12 (lambda (k) (%w-arg k)))))))
          ((and entry (eq (third entry) :callback)) (w-invoke (fourth entry)))
          (t
           (let ((result (handler-case
                             (call-with-w-lock *w* (lambda () (if entry (w-traced entry (fourth entry)) (w-call-missing *w-process* index))))
                           (w-fault (c) (return-from %win32-call
                                          (w-invoke 'w-raise-fault (list (w-fault-address c) (if (w-fault-write c) 1 0))))))))
             (case (if (consp result) (first result) result)
               ;; it may call the program back after all, and begins again where it can
               (:callback (w-invoke (second result)))
               (:resumed (%frame-set frame #.(djos-constants:frame-offset :vector) +process-frame-sigreturn+) t)
               (:ended nil)
               (t (%frame-result frame result))))))))

(defvar *w-trace* nil "True to have every call of a Win32 program's printed on its error output, with its arguments and result.")

(defun w-traced (entry function)
  "W-WITH-ERROR of FUNCTION, the function of the table's ENTRY, printed when *W-TRACE*."
  (if (not *w-trace*)
      (w-with-error function)
      (let ((arguments (map-range 0 6 (lambda (k) (ldb (byte 64 0) (%w-arg k))))))
        (let ((result (w-with-error function)))
          (ignore-errors
           (format (process/error-output *w-process*) "~&[~D ~A~{ ~X~}] ~S ~A~%" (w-thread/id *w-thread*) (second entry) arguments
                   (if (integerp result) (ldb (byte 64 0) result) result) (or (w-thread/last-error *w-thread*) "")))
          result))))

(defun w-with-error (function)
  "The value of FUNCTION, zero for NIL.  An error it set goes to the TEB, where a program may look for it
without a call, as Windows' own GetLastError does (D150)."
  (let ((thread *w-thread*))
    (setf (w-thread/last-error thread) nil)
    (let ((result (or (funcall function) 0)))
      (when (w-thread/last-error thread) (w-put-u32 (+ (w-thread/teb thread) #x68) (w-thread/last-error thread)))
      result)))

(defconstant +w-missing-index+ #x10000 "The index in RAX of a program's first missing import (D150).")

(defun w-call-missing (process index)
  "A program called an import DJOS lacks (D150): says which, and ends it with Windows' status for an
entry point not found, since no result could be right."
  (let* ((missing (win32/missing (process/win32 process))) (k (- index +w-missing-index+))
         (import (if (< -1 k (length missing)) (aref missing k) (cons "function" index))))
    (format (process/error-output process) "~&DJOS: ~A called ~A!~A, which DJOS lacks; the program ends~%"
            (process/path process) (car import) (cdr import))
    (process-end process #xC0000139 nil)
    0))

(defun %win32-exception (task frame block)
  "An exception of a Win32 program's thread: a page of its mappings is filled, as for any program;
anything else is a structured exception, for the program's handlers (D151, win32-exceptions.lisp)."
  (let* ((process (process-task/process task))
         (vector (%mem-ref32 (+ block #.(djos-constants:thread-offset :fault))))
         (code (%frame-word block #.(djos-constants:thread-offset :fault-code)))
         (address (ldb (byte 64 0) (%frame-word block #.(djos-constants:thread-offset :fault-address)))))
    (case (fill-faulted-page process vector code address)
      ((t) t)
      (:none (process-end process nil +sigkill+) nil)
      (t (let ((*w-process* process) (*w* (process/win32 process)) (*w-thread* (process-task/win32 task))
               (*w-frame* frame) (*w-block* block))
           (w-invoke 'w-hardware-exception (list vector code address)
                     (ldb (byte 64 0) (%frame-word frame #.(djos-constants:frame-offset :rsp)))))))))

;;; ---- calls that call the program back (D123): KeUserModeCallback's job, done by a Lisp thread
;;; of the program's own.  The call runs there; to call a window procedure it hands the program's
;;; thread (:CALL function a b c d), which CALLBACK-ENTRY calls and whose result comes back as
;;; system call #xFFFF.  The two threads take turns through one-slot mailboxes.

(defun w-post (box message)
  "Place MESSAGE in the single-slot mailbox BOX, replacing its contents."
  (setf (car box) message)
  (condition-notify (cdr box)))

(defun w-take (box)
  "The message in BOX once there is one; throws to %W-STOP once the program or the thread has ended.  It
yields for a while, then sleeps until W-POST, or 10 ms to look whether the program has ended."
  (let ((process *w-process*))
    (let next ((looks 1))
      (let ((m (car box)))
        (cond (m (setf (car box) nil) m)
              ((or (process/exit-code process) (process/signal process) (process/released process) (w-thread/exit-code *w-thread*))
               (throw '%w-stop nil))
              (t
               (if (< looks 2000)
                   (thread-yield)
                   (await-notification (cdr box) (+ (get-internal-real-time) 10) (lambda () (car box))))
               (next (1+ looks))))))))

(defvar *w-return-xmm0* nil "Set by a call on the Lisp thread whose result is floating point: XMM0's bits (D153).")

(defvar *w-error-backtrace* nil
  "True to have a Lisp error in a Win32 function print the stack's function names before it is reported.")

(defun %w-run-invoke (message)
  "Do the call in MESSAGE, (:INVOKE function arguments frame block rsp), and return the answer for the
program's thread: (:RETURN value rsp), or (:RESUME context) when the call was left for another place in the
program (W-RESUME-AT, D151)."
  (destructuring-bind (function arguments frame block rsp) (rest message)
    (let* ((tag (list rsp frame block)) (*w-invokes* (cons tag *w-invokes*)) (*w-args* arguments) (under (w-thread/under *w-thread*))
           (*w-return-xmm0* nil))
      (catch tag
        (unwind-protect
             (list :return
                   (call-with-w-lock *w*
                                     (lambda ()
                                       (handler-case (handler-bind ((error (lambda (c)
                                                                             (when *w-error-backtrace*
                                                                               (ignore-errors
                                                                                (format (process/error-output *w-process*) "~&DJOS: ~A: ~A~%~{  ~S~%~}"
                                                                                        function c (let ((names (backtrace-names))) (subseq names 0 (min 24 (length names))))))))))
                                                       (w-with-error function))
                                         (w-fault (c)
                                           (setq *w-args* (list (w-fault-address c) (if (w-fault-write c) 1 0)))
                                           (w-raise-fault))
                                         (error (c)
                                           (ignore-errors (format (process/error-output *w-process*) "~&DJOS: ~A failed: ~A~%" function c))
                                           0))))
                   rsp
                   *w-return-xmm0*)
          (setf (w-thread/under *w-thread*) under))))))

(defun w-lisp-thread-loop (w process thread)
  "Serve the callback requests of PROCESS's THREAD on its Lisp thread and remove its GUI windows when the
process ends."
  (let ((*w* w) (*w-process* process) (*w-thread* thread) (*w-frame* nil) (*demand-process* process))
    (catch '%w-stop
      (let next ()
        (let ((m (w-take (w-thread/to-lisp thread))))
          (w-post (w-thread/to-program thread) (%w-run-invoke m)))
        (next)))
    ;; the program has ended: its windows go (win32-focus.lisp)
    (when (and (or (process/exit-code process) (process/signal process)) (fboundp 'w-gui-process-ended))
      (funcall 'w-gui-process-ended w))))

(defun w-call-words (function words &optional xmm)
  "%W-CALL-BACK of FUNCTION with the argument WORDS, those after the fourth on the program's stack (D152), and XMM."
  (destructuring-bind (&optional (a 0) (b 0) (c 0) (d 0) &rest more) words
    (if (endp more)
        (%w-call-back function a b c d nil nil xmm)
        ;; CALLBACK-ENTRY takes #x28 for the shadow space: the fifth argument is at its end
        (let ((rsp (- (first (first *w-invokes*)) (* 16 (1+ (ceiling (length more) 2))))))
          (for-each-from (- rsp 8) 8 more (lambda (at word) (w-put-u64 at (ldb (byte 64 0) word))))
          (%w-call-back function a b c d nil rsp xmm)))))

(defvar *w-update* nil
  "While WM_PAINT is done, the rectangles of the screen the window's controls are drawn in again; NIL: everywhere.")
(defvar *w-painting* nil
  "True while Lisp draws controls on the paint path, where ring 3 may be called (D160: owner and custom drawing,
virtual list views' texts); a call into ring 3 binds it false again for the calls nested in it.")

(defun %w-call-back (function &optional (a 0) (b 0) (c 0) (d 0) under at xmm)
  "From a Lisp thread of the program's: calls FUNCTION (a ring-3 address) with A B C D on the program's
thread, serving the calls it makes meanwhile; returns its result (a 64-bit word) and XMM0's low 64 bits.  UNDER,
(rsp context dispatcher), makes the call at the stack pointer rsp, which is 8 more than a multiple of 16, as if
from the place the context describes: an unwinder that comes to the call goes on there (D151, W-PLACE-OF).  AT is
a stack pointer alone.  XMM, (index . bits) each, sets XMM registers 0-3 for floating-point arguments (D153)."
  (let ((thread *w-thread*) (*w-painting* nil) (*w-update* nil))
    (when under (push under (w-thread/under thread)))
    (multiple-value-prog1
        (w-unlocked
            (lambda ()
              (w-post (w-thread/to-program thread) (list :call function a b c d (cond (under (car under)) (at at) (t (first (first *w-invokes*)))) xmm))
              (let next ()
                (let ((m (w-take (w-thread/to-lisp thread))))
                  (cond ((eq (first m) :result) (values (second m) (third m)))
                        (t (w-post (w-thread/to-program thread) (%w-run-invoke m))
                           (next)))))))
      (when under (pop (w-thread/under thread))))))

(defun w-invoke (function &optional (arguments (map-range 0 12 (lambda (k) (%w-arg k))))
                                    (rsp (ldb (byte 64 0) (%frame-word *w-frame* #.(djos-constants:frame-offset :rsp)))))
  "On the program's thread: have its Lisp thread do FUNCTION with ARGUMENTS, where it may call the program
back.  RSP is the program's stack pointer: at a return address, or anywhere for an exception."
  (%w-resume (list :invoke function arguments *w-frame* *w-block* rsp)))

(defparameter +w-context-registers+ '#.(mapcar #'djos-constants:frame-offset '(:rax :rcx :rdx :rbx :rsp :rbp :rsi :rdi :r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15))
  "Where the kernel's frame has the 16 registers a CONTEXT keeps from its byte #x78, in their order.")

(defun w-apply-context (context frame block)
  "Set the thread's registers in FRAME and its x87/SSE state in BLOCK from CONTEXT, a CONTEXT's 1232 octets (D151)."
  (for-each-from #x78 8 +w-context-registers+
    (lambda (at register) (%frame-set frame register (u64 context at))))
  (%frame-set frame #.(djos-constants:frame-offset :rip) (u64 context #xF8))
  ;; RFLAGS: the bits a program may change, IF on
  (%frame-set frame #.(djos-constants:frame-offset :rflags) (logior #x202 (logand (little-endian-u32 context #x44) #xDD5)))
  (let ((image (- block #.djos-constants:+user-fxsave-bytes+)))
    (for-each-in-range 0 #.djos-constants:+user-fxsave-bytes+
      (lambda (i)
        (%mem-set32 (+ image i) (little-endian-u32 context (+ #x100 i))))
      4)
    (%mem-set32 (+ image 24) (logand (little-endian-u32 context #x34) #xFFFF))      ; MXCSR: a reserved bit would fault
    (%mem-set32 (+ image 28) 0)))

(defun %w-resume (message)
  "On the program's thread: passes MESSAGE to its Lisp thread (started the first time), waits for the
answer and sets the frame for CALLBACK-ENTRY: a return (R10 = 0, RAX) or a callback (R10 = 1, RAX
the function, RCX RDX R8 R9 its arguments); or for the context the program goes on in (D151)."
  (let ((w *w*) (process *w-process*) (thread *w-thread*) (frame *w-frame*))
    (unless (w-thread/lisp-thread thread)
      (setf (w-thread/lisp-thread thread)
            (make-thread (lambda () (w-lisp-thread-loop w process thread)) :name "win32 calls")))
    (w-post (w-thread/to-lisp thread) message)
    (let ((answer (catch '%w-stop (w-take (w-thread/to-program thread)))))
      (flet ((set-word (register value) (%frame-set frame register (ldb (byte 64 0) value))))
        (case (first answer)
          (:resume (w-apply-context (second answer) frame *w-block*))
          (:call
           (destructuring-bind (function a b c d rsp &optional xmm) (rest answer)
             ;; floating-point arguments: the low 64 bits of XMM0-3 in the image the return to ring 3 loads (D153)
             (dolist (entry xmm) (user-xmm-set *w-block* (car entry) (cdr entry)))
             (set-word #.(djos-constants:frame-offset :rax) function)
             (set-word #.(djos-constants:frame-offset :rcx) a)
             (set-word #.(djos-constants:frame-offset :rdx) b)
             (set-word #.(djos-constants:frame-offset :r8) c)
             (set-word #.(djos-constants:frame-offset :r9) d)
             (set-word #.(djos-constants:frame-offset :r10) 1)
             (set-word #.(djos-constants:frame-offset :rsp) rsp)))
          (:return
           (set-word #.(djos-constants:frame-offset :rax) (second answer))
           ;; a floating-point result of a Lisp callback (D153)
           (when (fourth answer) (user-xmm-set *w-block* 0 (fourth answer)))
           (set-word #.(djos-constants:frame-offset :r10) 0)
           (set-word #.(djos-constants:frame-offset :rsp) (third answer))))
        (when (member (first answer) '(:call :return))
          (set-word #.(djos-constants:frame-offset :rip) (+ +w-system-base+ 2 (cdr (assoc :callback-entry +w-ring3-entries+))))))
      (%frame-set frame #.(djos-constants:frame-offset :vector) +process-frame-sigreturn+)
      ;; no answer: the program, or this thread, has ended
      (and answer t))))

;;; ---- ring-3 memory

(defun w-read (address count)
  "Copy COUNT bytes from program ADDRESS into an octet vector, signalling an error if unreadable."
  (or (user-read (%w-space) address count)
      (error 'w-fault :address address :write nil)))

(defun w-write (address octets &optional (start 0) (end (length octets)))
  "Copy OCTETS from START up to END to program ADDRESS, signalling an error if unwritable."
  (or (user-write (%w-space) address octets :start start :end end)
      (error 'w-fault :address address :write t)))

(defun w-u32 (address)
  "Read an unsigned little-endian 32-bit word from program ADDRESS."
  (little-endian-u32 (w-read address 4) 0))
(defun w-u64 (address)
  "Read an unsigned little-endian 64-bit word from program ADDRESS."
  (u64 (w-read address 8) 0))
(defun w-put-u32 (address value)
  "Store VALUE's low 32 bits in little-endian order at program ADDRESS."
  (let ((b (make-array 4 :element-type '(unsigned-byte 8)))) (put-u32 b 0 (ldb (byte 32 0) value)) (w-write address b)))
(defun w-put-u64 (address value)
  "Store VALUE's low 64 bits in little-endian order at program ADDRESS."
  (let ((b (make-array 8 :element-type '(unsigned-byte 8)))) (put-u64 b 0 (ldb (byte 64 0) value)) (w-write address b)))
(defun w-put-u16 (address value)
  "Write the low 16 bits of VALUE as two little-endian bytes at program ADDRESS."
  (w-write address (let ((b (make-array 2 :element-type '(unsigned-byte 8))))
                      (setf (aref b 0) (ldb (byte 8 0) value) (aref b 1) (ldb (byte 8 8) value)) b)))
(defun w-put-u8 (address value)
  "Write the low byte of VALUE to program ADDRESS."
  (w-write address (make-array 1 :element-type '(unsigned-byte 8) :initial-element (ldb (byte 8 0) value))))

(defun w-cbytes (address &optional (limit (* 16 1024 1024)))
  "The bytes of the NUL-terminated string at ADDRESS, without the NUL, an octet vector."
  (let ((out (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (let next ((a address))
      (let* ((n (min (- 4096 (logand a 4095)) 512))
             (b (w-read a n))
             (nul (position 0 b)))
        (dotimes (i (or nul n)) (vector-push-extend (aref b i) out))
        (unless nul
          (let ((a (+ a n)))
            (when (> (- a address) limit) (error "A string at ~X has no end." address))
            (next a)))))
    (let ((v (make-array (length out) :element-type '(unsigned-byte 8))))
      (replace v out)
      v)))

(defun w-string (address)
  "Read a C string at program ADDRESS as one character per byte, returning NIL for a null pointer."
  (if (eql address 0) nil (map 'string #'code-char (w-cbytes address))))

(defun w-wstring (address &optional (limit (* 1024 1024)))
  "The NUL-terminated UTF-16 string at ADDRESS (surrogates kept as two characters), or NIL for 0."
  (if (eql address 0)
      nil
      (let ((out (make-string-output-stream)))
        (let next ((a address))
          (let* ((n (min (- 4096 (logand a 4095)) 512))
                 (b (w-read a n))
                 (nul (do ((k 0 (+ k 2))) ((>= k n) nil)
                        (let ((unit (logior (aref b k) (ash (aref b (1+ k)) 8))))
                          (when (= unit 0) (return k))
                          (write-char (code-char unit) out)))))
            (if nul
                (get-output-stream-string out)
                (let ((a (+ a n)))
                  (when (> (- a address) limit) (error "A string at ~X has no end." address))
                  (next a))))))))

(defun w-wide-octets (string)
  "Encode the low 16 bits of each character in STRING in little-endian order, followed by a wide
NUL."
  (let ((v (make-array (* 2 (1+ (length string))) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (i (length string) v)
      (let ((c (logand (char-code (char string i)) #xFFFF)))
        (setf (aref v (* 2 i)) (ldb (byte 8 0) c) (aref v (1+ (* 2 i))) (ldb (byte 8 8) c))))))

(defun w-put-wstring (address string)
  "Write STRING at program ADDRESS as NUL-terminated little-endian 16-bit code units."
  (w-write address (w-wide-octets string)))

(defun w-octets (string)
  "Return an octet vector containing the low byte of each character in STRING, without a
terminator."
  (let ((v (make-array (length string) :element-type '(unsigned-byte 8))))
    (dotimes (i (length string) v) (setf (aref v i) (logand (char-code (char string i)) 255)))))

(defun w-units-octets (string)
  "STRING, whose characters are UTF-16 units (or code points), in UTF-8."
  (let ((out (octet-buffer '#())) (n (length string)) (i 0))
    (flet ((put (b) (vector-push-extend b out)))
      (do () ((>= i n))
        (let ((c (char-code (char string i))))
          (incf i)
          (when (and (<= #xD800 c #xDBFF) (< i n) (<= #xDC00 (char-code (char string i)) #xDFFF))
            (setq c (+ #x10000 (ash (- c #xD800) 10) (- (char-code (char string i)) #xDC00)))
            (incf i))
          (cond ((< c #x80) (put c))
                ((< c #x800) (put (logior #xC0 (ash c -6))) (put (logior #x80 (logand c 63))))
                ((< c #x10000) (put (logior #xE0 (ash c -12))) (put (logior #x80 (logand (ash c -6) 63)))
                 (put (logior #x80 (logand c 63))))
                (t (put (logior #xF0 (ash c -18))) (put (logior #x80 (logand (ash c -12) 63)))
                   (put (logior #x80 (logand (ash c -6) 63))) (put (logior #x80 (logand c 63))))))))
    (octet-subseq out 0 (length out))))

(defun w-octets-units (octets)
  "The UTF-8 OCTETS as a string of UTF-16 units; a byte that is no UTF-8 is U+FFFD."
  (let ((n (length octets)) (i 0))
    (with-output-to-string (out)
      (do () ((>= i n))
        (let* ((b (aref octets i))
               (more (cond ((< b #x80) 0) ((<= #xC2 b #xDF) 1) ((<= #xE0 b #xEF) 2) ((<= #xF0 b #xF4) 3) (t -1)))
               (end (+ i more 1)))
          (cond ((= more 0) (write-char (code-char b) out) (incf i))
                ((or (< more 0) (> end n)
                     (do ((k (1+ i) (1+ k))) ((= k end) nil) (unless (= (logand (aref octets k) #xC0) #x80) (return t))))
                 (write-char (code-char #xFFFD) out) (incf i))
                (t (let ((c (logand b (ash #x3F (- more)))))
                     (do ((k (1+ i) (1+ k))) ((= k end)) (setq c (logior (ash c 6) (logand (aref octets k) 63))))
                     (cond ((< c #x10000) (write-char (code-char c) out))
                           (t (write-char (code-char (+ #xD800 (ash (- c #x10000) -10))) out)
                              (write-char (code-char (+ #xDC00 (logand (- c #x10000) #x3FF))) out)))
                     (setq i end)))))))))

(defun w-narrow-text (octets)
  "The narrow window text OCTETS as a string of UTF-16 units: UTF-8, DJOS's code page, or a character a byte when they
are no UTF-8 (a program written for another code page)."
  (if (every (lambda (b) (< b #x80)) octets)
      (map 'string #'code-char octets)
      (let ((units (w-octets-units octets)))
        (if (equalp (w-units-octets units) octets) units (map 'string #'code-char octets)))))

(defun w-utf-8-string (address)
  "The NUL-terminated narrow window text at ADDRESS (W-NARROW-TEXT), or NIL for a null pointer."
  (if (eql address 0) nil (w-narrow-text (w-cbytes address))))

(defun w-window-text (address wide?)
  "The NUL-terminated text of a window function at ADDRESS, UTF-16 when WIDE?, else narrow; NIL for a null pointer."
  (if wide? (w-wstring address) (w-utf-8-string address)))

(defun w-put-cstring (address octets)
  "Writes OCTETS and a NUL at ADDRESS."
  (let ((v (make-array (1+ (length octets)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace v octets)
    (w-write address v)))

;;; ---- the heap: blocks in a mapping filled on first touch, kept here by address

(defun w-allocate (n &optional zero)
  "A block of at least N bytes in the program's heap (16-byte aligned), or 0.  With ZERO its bytes
are 0 (a fresh block's are)."
  (let* ((w *w*)
         (size (max 16 (* 16 (ceiling n 16))))
         (free (gethash size (win32/free w))))
    (cond (free
           (setf (gethash size (win32/free w)) (cdr free))
           (setf (gethash (car free) (win32/blocks w)) size)
           (when zero (w-write (car free) (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
           (car free))
          ((> (+ (win32/heap-next w) size) (+ +w-heap-base+ +w-heap-bytes+)) 0)
          (t (let ((a (win32/heap-next w)))
               (setf (win32/heap-next w) (+ a size))
               (setf (gethash a (win32/blocks w)) size)
               a)))))

(defun w-free (address)
  "Return a live block at ADDRESS to its heap size class; ignore unknown addresses and return zero."
  (let* ((w *w*) (size (gethash address (win32/blocks w))))
    (when size
      (remhash address (win32/blocks w))
      (push address (gethash size (win32/free w))))
    0))

(defun w-allocate-string (string)
  "Allocate a NUL-terminated byte copy of STRING in the program heap and return its address."
  (let* ((o (w-octets string)) (a (w-allocate (1+ (length o)))))
    (w-put-cstring a o)
    a))

(defun w-malloc ()
  "Allocate the requested byte count on the program heap and return its address or zero."
  (w-allocate (%w-arg 0)))
(defun w-calloc ()
  "Allocate a zeroed array using the caller's element count and size; return its address or zero."
  (w-allocate (* (%w-arg 0) (%w-arg 1)) t))
(defun w-free-call ()
  "Release the heap block passed to the CRT free function, ignoring NULL."
  (w-free (%w-arg 0)))

(defun w-realloc ()
  "Resize a CRT allocation, allocating for NULL and freeing a non-null block for size zero. Failed
growth leaves the old block intact."
  (let* ((old (%w-arg 0)) (n (%w-arg 1))
         (size (and (/= old 0) (gethash old (win32/blocks *w*)))))
    (cond ((eql old 0) (w-allocate n))
          ((eql n 0) (w-free old) 0)
          ((null size) 0)
          ((<= n size) old)
          (t (let ((new (w-allocate n)))
               (unless (eql new 0)
                 (w-write new (w-read old size))
                 (w-free old))
               new)))))

;;; ---- paths

(defun w-drive-path (name)
  "The Windows path NAME in the drive's terms (\"/tcc/include/stdio.h\"), normalized."
  (let* ((name (substitute #\/ #\\ name))
         (name (if (string-prefix? "//?/" name) (subseq name 4) name))   ; \\?\C:\..., D150
         (name (if (and (>= (length name) 2) (char= (char name 1) #\:) (alpha-char-p (char name 0)))
                   (subseq name 2)
                   name)))
    (normalize-path name (win32/cwd *w*))))

(defun w-real-path (drive-path)
  "Resolve DRIVE-PATH under the current program's DJOS drive root."
  (real-path (let ((root (win32/root *w*))) (if (string= root "/") nil root)) drive-path))

(defun w-windows-path (drive-path)
  "Render a normalized drive path with a C: prefix and Windows backslashes."
  (concatenate 'string "C:" (substitute #\\ #\/ drive-path)))

(defun w-find-path (name)
  "The DJOS path of the existing file or directory the Windows path NAME names, or NIL, and whether it
is a directory.  Names may differ in case, as on Windows (D150): where the path as given is not there,
each component is looked for in its directory."
  (let* ((drive-path (w-drive-path name)) (key (w-real-path drive-path)) (colon (position #\: name)))
    (cond ((and colon (> colon 0) (char-not-equal (char name (1- colon)) #\C)) nil)      ; there is only drive C:
          ((path-file-size key) (values key nil))
          ((path-directory? key) (values key t))
          (t (let ((at (w-real-path "/")))
               (dolist (part (remove "" (split-string drive-path #\/) :test #'string=)
                             (if (path-file-size at) (values at nil) (values at (path-directory? at))))
                 (let ((found (find part (w-directory-names at) :test #'string-equal)))
                   (unless found (return nil))
                   (setq at (concatenate 'string (if (string= at "/") "" at) "/" found)))))))))

(defun w-directory-names (path)
  "The names in the directory PATH, as DIRECTORY-NAMES, with the empty directories made in the volume in
memory."
  (let ((names (directory-names path)) (key (directory-key path)))
    (maphash (lambda (k v)
               (declare (ignore v))
               (when (and (> (length k) (length key)) (string-prefix? key k))
                 (pushnew (subseq k (length key) (position #\/ k :start (length key))) names :test #'string=)))
             *directories*)
    (sort (copy-list names) #'string-lessp)))

(defun w-find-file (name)
  "The DJOS path of the existing file the Windows path NAME names, in any case, or NIL."
  (multiple-value-bind (key directory) (w-find-path name) (and key (not directory) key)))

(defun w-new-path (name)
  "The DJOS path a file to be made as the Windows path NAME gets: the existing one, else the name as
given in its directory, found in any case; NIL when that directory is not there."
  (or (w-find-path name)
      (let* ((drive-path (w-drive-path name)) (slash (position #\/ drive-path :from-end t)))
        (multiple-value-bind (directory there) (w-find-path (subseq drive-path 0 (max 1 slash)))
          (and there (concatenate 'string (if (string= directory "/") "" directory) (subseq drive-path slash)))))))

