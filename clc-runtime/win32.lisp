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

;;; ---- the address space

(defconstant +w-system-base+ #x7FF000000000 "The system image: the ring-3 code, then the stubs.")
(defconstant +w-stubs+ (+ #x7FF000000000 #x1000) "The functions' stubs, 32 bytes each.")
(defconstant +w-data+ (+ #x7FF000000000 #x10000) "The system image's data page.")
(defconstant +w-teb+ (+ #x7FF000000000 #x20000) "The thread's TEB (its GS base).")
(defconstant +w-peb+ (+ #x7FF000000000 #x21000) "The PEB.")
(defconstant +w-heap-base+ #x10000000000 "The heap's first byte.")
(defconstant +w-heap-bytes+ (* 4 1024 1024 1024) "The heap's mapping, filled on first touch.")

;;; the data page: the start table at 0, then
(defconstant +w-iob+ #x400 "stdin, stdout, stderr: three FILEs of 48 bytes.")
(defconstant +w-errno+ #x500 "Byte offset of the CRT's 32-bit errno in the system data page.")
(defconstant +w-fmode+ #x508 "Byte offset reserved for _fmode, the CRT's default file mode, in the system data page.")
(defconstant +w-acmdln+ #x510 "Byte offset of the narrow command line pointer in the system data page.")
(defconstant +w-initenv+ #x518 "Byte offset of the initial environment vector pointer in the system data page.")
(defconstant +w-argc+ #x520 "__argc, an int.")
(defconstant +w-argv+ #x528 "__argv, a char **.")
(defconstant +w-environ+ #x530 "_environ, a char **.")
(defconstant +w-tm+ #x540 "localtime's struct tm.")
(defconstant +w-strerror+ #x600 "strerror's buffer, 256 bytes.")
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

(defparameter +w-ring3-entries+ '((:start . 0) (:initterm . 62) (:qsort . 102) (:callback-entry . 235))
  "The offsets of the ring-3 routines in +W-RING3-CODE+.")

;;; ---- a program's state

(defstruct (w-module (:conc-name w-module/)
                     (:predicate w-module?) (:constructor make-w-module (name path base size)) (:copier nil))
  "A program's executable or DLL, with its address range, exports, TLS initialization data and resource image."
  (name nil :read-only t)                                  ; its file name, lower case ("libtcc.dll")
  (path nil :read-only t)                                  ; its Windows path
  (base nil :read-only t) (size nil :read-only t)
  (entry 0)                             ; its entry point's address, or 0
  (exports (make-hash-table :test 'equal) :read-only t) ; name -> address
  (ordinals (make-hash-table) :read-only t)          ; ordinal -> address
  (tls nil)                             ; (template-start template-end index-address zero-fill)
  (callbacks '())                       ; the TLS callbacks' addresses
  (system nil)                          ; true for this file's DLLs
  (dll nil)
  (image nil))                          ; its image as laid out (octets), for its resources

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
  (writable nil) (dirty nil) (append nil) (eof nil))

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
  (standard (list #x10 #x14 #x18))      ; the handles of stdin, stdout and stderr (D150)
  (tls-array 0)                         ; the thread's array of TLS blocks, +W-TLS-SLOTS+ long (D150)
  (exit-functions '())                  ; atexit's, the last registered first (D150)
  (modules '())                         ; the PE images and system DLLs, in load order
  (heap-next +w-heap-base+)
  (blocks (make-hash-table) :read-only t)            ; address -> size of a block in use
  (free (make-hash-table) :read-only t)              ; size -> addresses of free blocks of that size
  (files (make-hash-table) :read-only t)             ; FILE address -> W-FILE
  (descriptors (make-array 8 :initial-element nil :adjustable t :fill-pointer 0) :read-only t)
  (tls-values (make-array 8 :initial-element 0 :adjustable t :fill-pointer 0) :read-only t)
  (last-error nil)                      ; the error a running call set, for the TEB (W-WITH-ERROR), or NIL
  (filter 0)                            ; SetUnhandledExceptionFilter's
  (gui nil)                             ; windows, messages and GDI objects (win32-gui.lisp, D123)
  (to-lisp (list nil) :read-only t)                  ; the mailboxes between the program's thread and its Lisp
  (to-program (list nil) :read-only t)               ; thread, which runs the calls that call it back (D123)
  (lisp-thread nil))

(defvar *w* nil "The running program's WIN32, during one of its calls.")
(defvar *w-process* nil "The running program's PROCESS.")
(defvar *w-frame* nil "The frame of the call, or NIL in the program's Lisp thread (D123).")
(defvar *w-args* '() "The call's first 12 arguments, in the program's Lisp thread (D123).")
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

(defun %win32-call (task frame block)
  "A Win32 program's SYSCALL: its function, by the index in RAX; the result goes to the frame's RAX
whole (64 bits), which the kernel keeps."
  (let* ((process (process-task/process task))
         (index (ldb (byte 32 0) (%frame-word frame #.(djos-constants:frame-offset :rax))))
         (entry (and (< index (length *w-functions*)) (aref *w-functions* index))))
    ;; a call that may call the program back, or the result of such a callback (D123)
    (cond ((= index #xFFFF)
           (return-from %win32-call
             (%w-resume process frame (list :result (%frame-word frame #.(djos-constants:frame-offset :r10))))))
          ((and entry (eq (third entry) :callback))
           (return-from %win32-call
             (%w-resume process frame
                        (list :invoke (fourth entry)
                              (let ((*w-frame* frame) (*w-process* process))
                                (loop for k from 0 below 12 collect (%w-arg k))))))))
    (let ((result
            (if (null entry)
                (w-call-missing process index)
                (let ((*w* (process/win32 process)) (*w-process* process) (*w-frame* frame) (*w-block* block))
                  (w-with-error (fourth entry))))))
      (%frame-result frame result))))

(defun w-with-error (function)
  "The value of FUNCTION, zero for NIL.  An error it set goes to the TEB, where a program may look for it
without a call, as Windows' own GetLastError does (D150)."
  (let ((w *w*))
    (setf (win32/last-error w) nil)
    (let ((result (or (funcall function) 0)))
      (when (win32/last-error w) (w-put-u32 (+ +w-teb+ #x68) (win32/last-error w)))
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
anything else ends it, reported."
  (or (%user-exception task frame block)
      (let ((process (process-task/process task)))
        (ignore-errors
         (format (process/error-output process)
                 "~&DJOS: ~A took exception ~D at RIP ~X (address ~X); the program ends~%"
                 (process/path process) (%mem-ref32 (+ block #.(djos-constants:thread-offset :fault)))
                 (%frame-word frame #.(djos-constants:frame-offset :rip))
                 (%frame-word block #.(djos-constants:thread-offset :fault-address))))
        nil)))

;;; ---- calls that call the program back (D123): KeUserModeCallback's job, done by a Lisp thread
;;; of the program's own.  The call runs there; to call a window procedure it hands the program's
;;; thread (:CALL function a b c d), which CALLBACK-ENTRY calls and whose result comes back as
;;; system call #xFFFF.  The two threads take turns through one-slot mailboxes.

(defun w-post (box message)
  "Place MESSAGE in the single-slot mailbox BOX, replacing its contents."
  (setf (car box) message))

(defun w-take (box process)
  "The message in BOX once there is one; throws to %W-STOP once PROCESS has ended.  It yields for a
while, then sleeps between looks (a program waiting for input leaves its Lisp thread here)."
  (let ((looks 0))
    (loop
      (let ((m (car box)))
        (when m (setf (car box) nil) (return m)))
      (when (or (process/exit-code process) (process/signal process) (process/released process))
        (throw '%w-stop nil))
      (if (< (incf looks) 2000) (thread-yield) (sleep 1/500)))))

(defun %w-run-invoke (message)
  "Invoke the Lisp function in MESSAGE with its saved Win32 arguments, reporting errors and
returning zero on failure."
  (let ((*w-args* (third message)))
    (handler-case (w-with-error (second message))
      (error (c)
        (ignore-errors (format (process/error-output *w-process*) "~&DJOS: ~A failed: ~A~%" (second message) c))
        0))))

(defun w-lisp-thread-loop (w process)
  "Serve PROCESS's callback requests on its Lisp thread and remove its GUI windows when the process
ends."
  (let ((*w* w) (*w-process* process) (*w-frame* nil) (*demand-process* process))
    (catch '%w-stop
      (loop
        (let ((m (w-take (win32/to-lisp w) process)))
          (w-post (win32/to-program w) (list :return (%w-run-invoke m))))))
    ;; the program has ended: its windows go (win32-gui.lisp)
    (when (fboundp 'w-gui-process-ended) (funcall 'w-gui-process-ended w))))

(defun %w-call-back (function &optional (a 0) (b 0) (c 0) (d 0))
  "From the program's Lisp thread: calls FUNCTION (a ring-3 address) with A B C D on the program's
thread, serving the calls it makes meanwhile; returns its result (a 64-bit word)."
  (let ((w *w*) (process *w-process*))
    (w-post (win32/to-program w) (list :call function a b c d))
    (loop
      (let ((m (w-take (win32/to-lisp w) process)))
        (if (eq (first m) :result)
            (return (second m))
            (w-post (win32/to-program w) (list :return (%w-run-invoke m))))))))

(defun %w-resume (process frame message)
  "On the program's thread: passes MESSAGE to its Lisp thread (started the first time), waits for the
answer and sets the frame for CALLBACK-ENTRY: a return (R10 = 0, RAX) or a callback (R10 = 1, RAX
the function, RCX RDX R8 R9 its arguments)."
  (let ((w (process/win32 process)))
    (unless (win32/lisp-thread w)
      (setf (win32/lisp-thread w)
            (make-thread (lambda () (w-lisp-thread-loop w process)) :name "win32 calls")))
    (w-post (win32/to-lisp w) message)
    (let ((answer (catch '%w-stop (w-take (win32/to-program w) process))))
      (flet ((set (register value) (%frame-set frame register (ldb (byte 64 0) value))))
        (if (and answer (eq (first answer) :call))
            (destructuring-bind (function a b c d) (rest answer)
              (set #.(djos-constants:frame-offset :rax) function)
              (set #.(djos-constants:frame-offset :rcx) a)
              (set #.(djos-constants:frame-offset :rdx) b)
              (set #.(djos-constants:frame-offset :r8) c)
              (set #.(djos-constants:frame-offset :r9) d)
              (set #.(djos-constants:frame-offset :r10) 1))
            (progn (set #.(djos-constants:frame-offset :rax) (if answer (second answer) 0))
                   (set #.(djos-constants:frame-offset :r10) 0))))
      (%frame-set frame #.(djos-constants:frame-offset :vector) +process-frame-sigreturn+)
      t)))

;;; ---- ring-3 memory

(defun w-read (address count)
  "Copy COUNT bytes from program ADDRESS into an octet vector, signalling an error if unreadable."
  (or (user-read (%w-space) address count)
      (error "The program's memory at ~X is not readable." address)))

(defun w-write (address octets &optional (start 0) (end (length octets)))
  "Copy OCTETS from START up to END to program ADDRESS, signalling an error if unwritable."
  (or (user-write (%w-space) address octets :start start :end end)
      (error "The program's memory at ~X is not writable." address)))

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
  (let ((out (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (a address))
    (loop
      (let* ((n (min (- 4096 (logand a 4095)) 512))
             (b (w-read a n))
             (nul (position 0 b)))
        (dotimes (i (or nul n)) (vector-push-extend (aref b i) out))
        (when nul (return))
        (setq a (+ a n))
        (when (> (- a address) limit) (error "A string at ~X has no end." address))))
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
      (let ((out (make-string-output-stream)) (a address))
        (loop
          (let* ((n (min (- 4096 (logand a 4095)) 512))
                 (b (w-read a n)))
            (do ((k 0 (+ k 2))) ((>= k n))
              (let ((unit (logior (aref b k) (ash (aref b (1+ k)) 8))))
                (when (= unit 0) (return-from w-wstring (get-output-stream-string out)))
                (write-char (code-char unit) out)))
            (setq a (+ a n))
            (when (> (- a address) limit) (error "A string at ~X has no end." address)))))))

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

