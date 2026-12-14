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

(defstruct (w-module (:constructor make-w-module (name path base size)) (:copier nil))
  "A program's executable or DLL, with its address range, exports, TLS initialization data and resource image."
  name                                  ; its file name, lower case ("libtcc.dll")
  path                                  ; its Windows path
  base size
  (entry 0)                             ; its entry point's address, or 0
  (exports (make-hash-table :test 'equal)) ; name -> address
  (ordinals (make-hash-table))          ; ordinal -> address
  (tls nil)                             ; (template-start template-end index-address zero-fill)
  (callbacks '())                       ; the TLS callbacks' addresses
  (system nil)                          ; true for this file's DLLs
  (dll nil)
  (image nil))                          ; its image as laid out (octets), for its resources

(defstruct (w-file (:constructor make-w-file (key console)) (:copier nil))
  "An open CRT file or console stream. For a disk file, POSITION is a byte offset in the buffered data
and DIRTY marks changes that still need writing to the volume."
  key                                   ; the DJOS path, or NIL for the console
  console                               ; :INPUT, :OUTPUT, :ERROR or NIL
  (data nil)                            ; the file's bytes, an adjustable octet vector
  (position 0)
  (writable nil) (dirty nil) (append nil) (eof nil))

(defstruct (win32 (:constructor make-win32 (root cwd arguments environment)) (:copier nil))
  "Per-process Windows state, including the drive mapping, loaded modules, heap, files and callback mailboxes."
  root                                  ; the DJOS directory that is C:\ ("/" or "/w")
  cwd                                   ; the working directory in the drive's terms ("/tcc")
  arguments                             ; argv, argv[0] first
  environment                           ; strings "NAME=value"
  (modules '())                         ; the PE images and system DLLs, in load order
  (heap-next +w-heap-base+)
  (blocks (make-hash-table))            ; address -> size of a block in use
  (free (make-hash-table))              ; size -> addresses of free blocks of that size
  (files (make-hash-table))             ; FILE address -> W-FILE
  (descriptors (make-array 8 :initial-element nil :adjustable t :fill-pointer 0))
  (tls-values (make-array 8 :initial-element 0 :adjustable t :fill-pointer 0))
  (last-error 0)
  (filter 0)                            ; SetUnhandledExceptionFilter's
  (gui nil)                             ; windows, messages and GDI objects (win32-gui.lisp, D123)
  (to-lisp (list nil))                  ; the mailboxes between the program's thread and its Lisp
  (to-program (list nil))               ; thread, which runs the calls that call it back (D123)
  (lisp-thread nil))

(defvar *w* nil "The running program's WIN32, during one of its calls.")
(defvar *w-process* nil "The running program's PROCESS.")
(defvar *w-frame* nil "The frame of the call, or NIL in the program's Lisp thread (D123).")
(defvar *w-args* '() "The call's first 12 arguments, in the program's Lisp thread (D123).")
(defvar *w-block* 0 "The thread block of the program's thread, during one of its calls.")

(defun %w-space ()
  "Return the current Windows process's address space for user memory operations."
  (process-space *w-process*))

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
  (let* ((process (process-task-process task))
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
                (progn (format (process-error-output process) "~&DJOS: no Win32 function ~D~%" index) 0)
                (let ((*w* (process-win32 process)) (*w-process* process) (*w-frame* frame) (*w-block* block))
                  (or (funcall (fourth entry)) 0)))))
      (%frame-set frame #.(djos-constants:frame-offset :rax) (ldb (byte 64 0) result))
      (%frame-set frame #.(djos-constants:frame-offset :vector) +process-frame-sigreturn+)
      t)))

(defun %win32-exception (task frame block)
  "An exception of a Win32 program's thread: a page of its mappings is filled, as for any program;
anything else ends it, reported."
  (or (%user-exception task frame block)
      (let ((process (process-task-process task)))
        (ignore-errors
         (format (process-error-output process)
                 "~&DJOS: ~A took exception ~D at RIP ~X (address ~X); the program ends~%"
                 (process-path process) (%mem-ref32 (+ block #.(djos-constants:thread-offset :fault)))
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
      (when (or (process-exit-code process) (process-signal process) (process-released process))
        (throw '%w-stop nil))
      (if (< (incf looks) 2000) (thread-yield) (sleep 1/500)))))

(defun %w-run-invoke (message)
  "Invoke the Lisp function in MESSAGE with its saved Win32 arguments, reporting errors and
returning zero on failure."
  (let ((*w-args* (third message)))
    (handler-case (or (funcall (second message)) 0)
      (error (c)
        (ignore-errors (format (process-error-output *w-process*) "~&DJOS: ~A failed: ~A~%" (second message) c))
        0))))

(defun w-lisp-thread-loop (w process)
  "Serve PROCESS's callback requests on its Lisp thread and remove its GUI windows when the process
ends."
  (let ((*w* w) (*w-process* process) (*w-frame* nil) (*demand-process* process))
    (catch '%w-stop
      (loop
        (let ((m (w-take (win32-to-lisp w) process)))
          (w-post (win32-to-program w) (list :return (%w-run-invoke m))))))
    ;; the program has ended: its windows go (win32-gui.lisp)
    (when (fboundp 'w-gui-process-ended) (funcall 'w-gui-process-ended w))))

(defun %w-call-back (function &optional (a 0) (b 0) (c 0) (d 0))
  "From the program's Lisp thread: calls FUNCTION (a ring-3 address) with A B C D on the program's
thread, serving the calls it makes meanwhile; returns its result (a 64-bit word)."
  (let ((w *w*) (process *w-process*))
    (w-post (win32-to-program w) (list :call function a b c d))
    (loop
      (let ((m (w-take (win32-to-lisp w) process)))
        (if (eq (first m) :result)
            (return (second m))
            (w-post (win32-to-program w) (list :return (%w-run-invoke m))))))))

(defun %w-resume (process frame message)
  "On the program's thread: passes MESSAGE to its Lisp thread (started the first time), waits for the
answer and sets the frame for CALLBACK-ENTRY: a return (R10 = 0, RAX) or a callback (R10 = 1, RAX
the function, RCX RDX R8 R9 its arguments)."
  (let ((w (process-win32 process)))
    (unless (win32-lisp-thread w)
      (setf (win32-lisp-thread w)
            (make-thread (lambda () (w-lisp-thread-loop w process)) :name "win32 calls")))
    (w-post (win32-to-lisp w) message)
    (let ((answer (catch '%w-stop (w-take (win32-to-program w) process))))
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
         (free (gethash size (win32-free w))))
    (cond (free
           (setf (gethash size (win32-free w)) (cdr free))
           (setf (gethash (car free) (win32-blocks w)) size)
           (when zero (w-write (car free) (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
           (car free))
          ((> (+ (win32-heap-next w) size) (+ +w-heap-base+ +w-heap-bytes+)) 0)
          (t (let ((a (win32-heap-next w)))
               (setf (win32-heap-next w) (+ a size))
               (setf (gethash a (win32-blocks w)) size)
               a)))))

(defun w-free (address)
  "Return a live block at ADDRESS to its heap size class; ignore unknown addresses and return zero."
  (let* ((w *w*) (size (gethash address (win32-blocks w))))
    (when size
      (remhash address (win32-blocks w))
      (push address (gethash size (win32-free w))))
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
         (size (and (/= old 0) (gethash old (win32-blocks *w*)))))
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
         (name (if (and (>= (length name) 2) (char= (char name 1) #\:) (alpha-char-p (char name 0)))
                   (subseq name 2)
                   name)))
    (normalize-path name (win32-cwd *w*))))

(defun w-real-path (drive-path)
  "Resolve DRIVE-PATH under the current program's DJOS drive root."
  (real-path (let ((root (win32-root *w*))) (if (string= root "/") nil root)) drive-path))

(defun w-windows-path (drive-path)
  "Render a normalized drive path with a C: prefix and Windows backslashes."
  (concatenate 'string "C:" (substitute #\\ #\/ drive-path)))

(defun w-find-file (name)
  "The DJOS path of the existing file the Windows path NAME names, or NIL; a name in the volume in
memory may differ in case, as on Windows."
  (let ((key (w-real-path (w-drive-path name))))
    (cond ((path-file-size key) key)
          ((mount-of key) nil)
          (t (let ((found nil))
               (maphash (lambda (k v) (declare (ignore v)) (when (and (null found) (string-equal k key)) (setq found k)))
                        *files*)
               found)))))

;;; ---- files

(defun w-file-octets (key)
  "The bytes of the file KEY, or NIL.  A file of the volume in memory whose contents are a string of
characters below 256 (an initrd's file) is those bytes, not their UTF-8."
  (if (mount-of key)
      (path-file-octets key)
      (let ((entry (gethash key *files*)))
        (and entry
             (let ((contents (car entry)))
               (if (and (stringp contents) (every (lambda (c) (< (char-code c) 256)) contents))
                   (let ((v (make-array (length contents) :element-type '(unsigned-byte 8))))
                     (dotimes (i (length contents) v) (setf (aref v i) (char-code (char contents i)))))
                   (path-file-octets key)))))))

(defun w-errno (n)
  "Store N in the program's CRT errno cell and return N."
  (w-put-u32 (+ +w-data+ +w-errno+) n) n)

(defun w-file-open (name mode-string)
  "A W-FILE for the Windows path NAME opened as the fopen mode MODE-STRING (r, w, a, +), or NIL."
  (let* ((read (find #\r mode-string)) (append (find #\a mode-string))
         (update (find #\+ mode-string))
         (key (or (w-find-file name) (w-real-path (w-drive-path name))))
         (existing (w-file-octets key)))
    (when (and read (null existing))
      (w-errno 2)
      (return-from w-file-open nil))
    (let ((file (make-w-file key nil))
          (data (make-array (if (and existing (or read append)) (length existing) 0)
                            :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
      (when (and existing (or read append))
        (setf (fill-pointer data) (length existing))
        (replace data existing))
      (setf (w-file-data file) data
            (w-file-writable file) (or (not read) update)
            (w-file-append file) append
            (w-file-dirty file) (not (or read append)))
      (when (w-file-dirty file) (w-file-store file))
      file)))

(defun w-file-store (file)
  "Persist FILE's buffered bytes if it has a backing path and unsaved changes, then clear its dirty
flag."
  (when (and (w-file-key file) (w-file-dirty file))
    (let* ((data (w-file-data file))
           (v (make-array (length data) :element-type '(unsigned-byte 8))))
      (replace v data)
      (store-file (w-file-key file) v)
      (setf (w-file-dirty file) nil))))

(defun w-console-write (file octets)
  "Write OCTETS as characters to the associated output or error stream and force output under the
output lock."
  (let ((stream (if (eq (w-file-console file) :error)
                    (process-error-output *w-process*)
                    (process-output *w-process*)))
        (text (map 'string #'code-char octets)))
    (call-with-mutex *output-lock* (lambda () (write-string text stream) (force-output stream)))))

(defun w-file-write (file octets)
  "Writes OCTETS at FILE's position; returns their count, or -1."
  (cond ((member (w-file-console file) '(:output :error)) (w-console-write file octets) (length octets))
        ((not (w-file-writable file)) -1)
        (t (let* ((data (w-file-data file))
                  (at (if (w-file-append file) (length data) (w-file-position file)))
                  (end (+ at (length octets))))
             (when (> end (array-dimension data 0))
               (setq data (adjust-array data (max end (* 2 (array-dimension data 0))) :fill-pointer (length data)))
               (setf (w-file-data file) data))
             (when (> end (length data))
               (let ((old (length data)))
                 (setf (fill-pointer data) end)
                 (fill data 0 :start old :end at)))
             (replace data octets :start1 at)
             (setf (w-file-position file) end (w-file-dirty file) t)
             (length octets)))))

(defun w-file-read (file count)
  "Up to COUNT bytes from FILE's position, an octet vector (empty at the end)."
  (if (w-file-console file)
      (make-array 0 :element-type '(unsigned-byte 8))
      (let* ((data (w-file-data file))
             (at (min (w-file-position file) (length data)))
             (n (max 0 (min count (- (length data) at))))
             (v (make-array n :element-type '(unsigned-byte 8))))
        (replace v data :start2 at :end2 (+ at n))
        (setf (w-file-position file) (+ at n))
        (when (< n count) (setf (w-file-eof file) t))
        v)))

(defun w-file-seek (file offset whence)
  "Seek FILE relative to start, current position or end according to WHENCE. Clear EOF and return
the new position, or -1 for a negative target."
  (let ((to (case whence (0 offset) (1 (+ (w-file-position file) offset))
              (t (+ (if (w-file-data file) (length (w-file-data file)) 0) offset)))))
    (if (< to 0) -1 (progn (setf (w-file-position file) to (w-file-eof file) nil) to))))

(defun w-new-fd (file)
  "Assign FILE the first unused descriptor, extending the program's descriptor table if necessary."
  (let ((table (win32-descriptors *w*)))
    (let ((free (position nil table)))
      (if free
          (progn (setf (aref table free) file) free)
          (progn (vector-push-extend file table) (1- (length table)))))))

(defun w-fd (n)
  "Return the file for descriptor N, or NIL if the slot is empty or out of range."
  (let ((table (win32-descriptors *w*)))
    (and (<= 0 n) (< n (length table)) (aref table n))))

(defun w-file-of (address)
  "The W-FILE of the FILE at ADDRESS."
  (or (gethash address (win32-files *w*))
      (error "~X is not an open FILE." address)))

(defun w-new-stream (file)
  "A FILE (48 bytes in the heap) for FILE; its _file field is a descriptor of it."
  (let ((address (w-allocate 48 t)))
    (setf (gethash address (win32-files *w*)) file)
    (w-put-u32 (+ address 24) (w-new-fd file))
    address))

(defun w-fopen ()
  "Open the supplied Windows path in the given CRT mode and return a FILE pointer, or zero on
failure."
  (let ((file (w-file-open (w-string (%w-arg 0)) (w-string (%w-arg 1)))))
    (if file (w-new-stream file) 0)))

(defun w-fdopen ()
  "Wrap an existing descriptor's file in a new FILE, returning zero for an invalid descriptor."
  (let ((file (w-fd (w-int 0))))
    (if file (w-new-stream file) 0)))

(defun w-fclose ()
  "Flush the FILE and release its stream and matching descriptor unless it is a console stream."
  (let* ((address (%w-arg 0)) (file (w-file-of address)))
    (w-file-store file)
    (unless (w-file-console file)
      (remhash address (win32-files *w*))
      (let ((fd (w-u32 (+ address 24))))
        (when (eq (w-fd fd) file) (setf (aref (win32-descriptors *w*) fd) nil)))
      (w-free address))
    0))

(defun w-fflush ()
  "Store pending writes for one FILE, or for all registered streams when given NULL."
  (let ((address (%w-arg 0)))
    (if (eql address 0)
        (maphash (lambda (a file) (declare (ignore a)) (w-file-store file)) (win32-files *w*))
        (w-file-store (w-file-of address)))
    0))

(defun w-fwrite ()
  "Write the requested elements from program memory to a FILE; return the element count or zero on
failure."
  (let* ((size (%w-arg 1)) (count (%w-arg 2)) (bytes (* size count)))
    (if (eql bytes 0)
        0
        (let ((n (w-file-write (w-file-of (%w-arg 3)) (w-read (%w-arg 0) bytes))))
          (if (< n 0) 0 count)))))

(defun w-fread ()
  "Read bytes into the program buffer and return the number of complete elements obtained."
  (let* ((size (%w-arg 1)) (count (%w-arg 2)))
    (if (eql (* size count) 0)
        0
        (let ((v (w-file-read (w-file-of (%w-arg 3)) (* size count))))
          (when (> (length v) 0) (w-write (%w-arg 0) v))
          (floor (length v) size)))))

(defun w-fseek ()
  "Seek a stream by a signed 32-bit offset and return zero on success or -1 on failure."
  (if (< (w-file-seek (w-file-of (%w-arg 0)) (w-int 1) (w-int 2)) 0) -1 0))

(defun w-ftell ()
  "Return the byte position of the supplied FILE."
  (w-file-position (w-file-of (%w-arg 0))))

(defun w-fputc ()
  "Write the low byte of the character argument to the supplied FILE and return that byte."
  (let ((c (logand (w-int 0) 255)))
    (w-file-write (w-file-of (%w-arg 1)) (make-array 1 :element-type '(unsigned-byte 8) :initial-element c))
    c))

(defun w-fputs ()
  "Write a C string to the supplied stream without its terminator or an added newline, then return
zero."
  (w-file-write (w-file-of (%w-arg 1)) (w-cbytes (%w-arg 0))) 0)

(defun w-stdout ()
  "Return the file backing stdout, the second entry of the CRT's _iob array."
  (gethash (+ +w-data+ +w-iob+ 48) (win32-files *w*)))

(defun w-puts ()
  "Write the supplied C string followed by a line feed to stdout and return zero."
  (let* ((b (w-cbytes (%w-arg 0)))
         (v (make-array (1+ (length b)) :element-type '(unsigned-byte 8) :initial-element 10)))
    (replace v b)
    (w-file-write (w-stdout) v)
    0))

(defun w-putchar ()
  "Write the low byte of the character argument to stdout and return that byte."
  (let ((c (logand (w-int 0) 255)))
    (w-file-write (w-stdout) (make-array 1 :element-type '(unsigned-byte 8) :initial-element c))
    c))

(defun w-fgets ()
  "Read through a newline or the buffer limit, reserving space for NUL. Return the buffer pointer,
or zero for EOF, console input or no space."
  (let* ((buffer (%w-arg 0)) (n (w-int 1)) (file (w-file-of (%w-arg 2))))
    (if (or (< n 1) (w-file-console file))
        0
        (let* ((data (w-file-data file))
               (at (min (w-file-position file) (length data)))
               (end (min (length data) (+ at (- n 1))))
               (newline (position 10 data :start at :end end))
               (stop (if newline (1+ newline) end)))
          (if (= at (length data))
              (progn (setf (w-file-eof file) t) 0)
              (let ((v (make-array (- stop at) :element-type '(unsigned-byte 8))))
                (replace v data :start2 at :end2 stop)
                (setf (w-file-position file) stop)
                (w-put-cstring buffer v)
                buffer))))))

(defun w-open ()
  "Translate CRT open flags to a stream mode and return a new descriptor, or -1 on failure."
  ;; _open(path, flags, mode): O_WRONLY 1, O_RDWR 2, O_APPEND 8, O_CREAT #x100, O_TRUNC #x200
  (let* ((flags (w-int 1))
         (mode (cond ((logtest flags #x200) (if (logtest flags 2) "w+" "w"))
                     ((logtest flags 8) "a")
                     ((logtest flags 2) (if (or (logtest flags #x100) (w-find-file (w-string (%w-arg 0)))) "r+" "w+"))
                     ((logtest flags 1) (if (w-find-file (w-string (%w-arg 0))) "r+" "w"))
                     (t "r")))
         (file (w-file-open (w-string (%w-arg 0)) mode)))
    (if file (w-new-fd file) -1)))

(defun w-read-fd ()
  "Read from a descriptor into program memory and return the byte count, or set EBADF and return -1
if invalid."
  (let ((file (w-fd (w-int 0))))
    (if (null file)
        (progn (w-errno 9) -1)
        (let ((v (w-file-read file (w-uint 2))))
          (when (> (length v) 0) (w-write (%w-arg 1) v))
          (length v)))))

(defun w-write-fd ()
  "Write bytes from program memory to a descriptor, returning the count or -1 and setting EBADF for
a bad descriptor."
  (let ((file (w-fd (w-int 0))))
    (if (null file)
        (progn (w-errno 9) -1)
        (w-file-write file (w-read (%w-arg 1) (w-uint 2))))))

(defun w-lseek ()
  "Seek a descriptor by the supplied signed offset, returning the new position or -1."
  (let ((file (w-fd (w-int 0))))
    (if file (w-file-seek file (w-int 1) (w-int 2)) -1)))

(defun w-close ()
  "Store any pending changes and release the descriptor, returning -1 if it was not open."
  (let ((file (w-fd (w-int 0))))
    (if (null file)
        -1
        (progn (w-file-store file)
               (setf (aref (win32-descriptors *w*) (w-int 0)) nil)
               0))))

(defun w-dup ()
  "Allocate another descriptor sharing the original file and position, or return -1 if invalid."
  (let ((file (w-fd (w-int 0))))
    (if file (w-new-fd file) -1)))

(defun w-unlink ()
  "Delete the named file and return zero, or set errno to ENOENT and return -1 on failure."
  (let ((key (w-find-file (w-string (%w-arg 0)))))
    (if (and key (ignore-errors (delete-file key) t)) 0 (progn (w-errno 2) -1))))

(defun w-getcwd ()
  "Write the current Windows directory into the supplied buffer and return its address, or zero if
too small."
  (let ((buffer (%w-arg 0)) (path (w-octets (w-windows-path (win32-cwd *w*)))))
    (if (< (length path) (w-int 1)) (progn (w-put-cstring buffer path) buffer) 0)))

;;; ---- printf and scanf

(defun w-digits (n base upper)
  "Render N in BASE without a radix prefix, using uppercase letters when UPPER is true."
  (string-downcase-if (not upper) (write-to-string n :base base :radix nil)))

(defun string-downcase-if (down string)
  "Return STRING converted to lowercase if DOWN is true, otherwise STRING itself."
  (if down (string-downcase string) string))

(defun w-fixed (x precision)
  "|X| (a rational) to PRECISION decimals, as a string."
  (let* ((scaled (round (* (abs x) (expt 10 precision))))
         (digits (format nil "~D" scaled)))
    (if (= precision 0)
        digits
        (let ((digits (if (<= (length digits) precision)
                          (concatenate 'string (make-string (- (1+ precision) (length digits)) :initial-element #\0) digits)
                          digits)))
          (concatenate 'string (subseq digits 0 (- (length digits) precision)) "."
                       (subseq digits (- (length digits) precision)))))))

(defun w-exponent-form (x precision upper)
  "|X| (a rational, not 0) as d.ddde+XX with PRECISION decimals; and the exponent."
  (let ((x (abs x)) (e 0))
    (loop while (>= x 10) do (setq x (/ x 10) e (1+ e)))
    (loop while (< x 1) do (setq x (* x 10) e (1- e)))
    (let ((m (round (* x (expt 10 precision)))))
      (when (>= m (expt 10 (1+ precision))) (setq m (round m 10) e (1+ e)))
      (let* ((digits (format nil "~D" m))
             (mantissa (if (= precision 0) digits
                           (concatenate 'string (subseq digits 0 1) "." (subseq digits 1)))))
        (values (format nil "~A~A~A~2,'0D" mantissa (if upper "E" "e") (if (< e 0) "-" "+") (abs e))
                e)))))

(defun w-trim-zeros (s)
  "Strip trailing fractional zeros and an empty decimal point from the decimal string S."
  (let ((dot (position #\. s)))
    (if (null dot) s
        (let ((end (length s)))
          (loop while (char= (char s (1- end)) #\0) do (decf end))
          (when (char= (char s (1- end)) #\.) (decf end))
          (subseq s 0 end)))))

(defun w-format-float (x conversion precision alternate)
  "The digits of |X| (a double) for %f, %e or %g (CONVERSION a lower or upper case letter)."
  (let ((upper (upper-case-p conversion))
        (c (char-downcase conversion))
        (precision (or precision 6)))
    (cond ((/= x x) (if upper "NAN" "nan"))
          ((> (abs x) most-positive-double-float) (if upper "INF" "inf"))
          ((char= c #\f) (w-fixed (rational x) precision))
          ((char= c #\e) (if (zerop x)
                             (format nil "~A~A+00" (w-fixed 0 precision) (if upper "E" "e"))
                             (values (w-exponent-form (rational x) precision upper))))
          (t (let ((p (if (= precision 0) 1 precision)))
               (if (zerop x)
                   (if alternate (w-fixed 0 (1- p)) "0")
                   (let ((e (nth-value 1 (w-exponent-form (rational x) (1- p) upper))))
                     (let ((s (if (and (< e p) (>= e -4))
                                  (w-fixed (rational x) (- p 1 e))
                                  (w-exponent-form (rational x) (1- p) upper))))
                       (if alternate s
                           (let ((epos (position-if (lambda (ch) (char-equal ch #\e)) s)))
                             (if epos
                                 (concatenate 'string (w-trim-zeros (subseq s 0 epos)) (subseq s epos))
                                 (w-trim-zeros s))))))))))))

(defun w-format (format next &optional wide)
  "The bytes printf makes of FORMAT (an octet vector) with the arguments NEXT gives, one 64-bit word
at each call.  With WIDE (wsprintfW and the like), %s is a UTF-16 string and %S a narrow one, as in
Windows' wide functions; %ls and %hs choose for themselves.  Characters above 255 come out as ?."
  (let ((out (make-array 64 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (i 0) (n (length format)))
    (flet ((emit (s) (if (stringp s)
                         (loop for ch across s do (vector-push-extend (logand (char-code ch) 255) out))
                         (loop for b across s do (vector-push-extend b out)))))
      (loop
        (when (>= i n) (return))
        (let ((ch (aref format i)))
          (if (/= ch 37)                  ; %
              (progn (vector-push-extend ch out) (incf i))
              (let ((left nil) (plus nil) (space nil) (alternate nil) (zero nil)
                    (width nil) (precision nil) (size 4) (string-kind nil))
                (incf i)
                (loop while (< i n)
                      do (case (code-char (aref format i))
                           (#\- (setq left t)) (#\+ (setq plus t)) (#\Space (setq space t))
                           (#\# (setq alternate t)) (#\0 (setq zero t))
                           (t (return)))
                         (incf i))
                (if (and (< i n) (= (aref format i) 42))
                    (let ((w (ldb (byte 32 0) (funcall next))))
                      (incf i)
                      (setq width (if (logbitp 31 w) (- w #x100000000) w))
                      (when (< width 0) (setq left t width (- width))))
                    (loop while (and (< i n) (<= 48 (aref format i) 57))
                          do (setq width (+ (* 10 (or width 0)) (- (aref format i) 48))) (incf i)))
                (when (and (< i n) (= (aref format i) 46))
                  (incf i)
                  (setq precision 0)
                  (if (and (< i n) (= (aref format i) 42))
                      (let ((p (ldb (byte 32 0) (funcall next))))
                        (incf i)
                        (setq precision (if (logbitp 31 p) nil p)))
                      (loop while (and (< i n) (<= 48 (aref format i) 57))
                            do (setq precision (+ (* 10 precision) (- (aref format i) 48))) (incf i))))
                ;; length: hh h l ll L I64 I32 I z j t q
                (loop while (< i n)
                      do (let ((c (code-char (aref format i))))
                           (cond ((char= c #\h) (setq size (if (= size 2) 1 2) string-kind :narrow) (incf i))
                                 ((char= c #\l) (setq size (if (eql size 5) 8 5) string-kind :wide) (incf i))
                                 ((char= c #\w) (setq string-kind :wide) (incf i))
                                 ((member c '(#\L #\q #\j #\z #\t)) (setq size 8) (incf i))
                                 ((char= c #\I)
                                  (incf i)
                                  (cond ((and (< (1+ i) n) (= (aref format i) 54) (= (aref format (1+ i)) 52))
                                         (setq size 8) (incf i 2))
                                        ((and (< (1+ i) n) (= (aref format i) 51) (= (aref format (1+ i)) 50))
                                         (setq size 4) (incf i 2))
                                        (t (setq size 8))))
                                 (t (return)))))
                (when (eql size 5) (setq size 4)) ; long is 32 bits on Windows
                (when (>= i n) (return))
                (let* ((conversion (code-char (aref format i)))
                       (body nil) (prefix ""))
                  (incf i)
                  (case conversion
                    (#\% (setq body "%"))
                    ((#\d #\i)
                     (let* ((w (ldb (byte (* 8 size) 0) (funcall next)))
                            (v (if (logbitp (1- (* 8 size)) w) (- w (ash 1 (* 8 size))) w)))
                       (setq prefix (cond ((< v 0) "-") (plus "+") (space " ") (t ""))
                             body (if (and (eql precision 0) (= v 0)) "" (format nil "~D" (abs v))))))
                    ((#\u #\x #\X #\o)
                     (let ((v (ldb (byte (* 8 size) 0) (funcall next))))
                       (setq body (if (and (eql precision 0) (= v 0)) ""
                                      (w-digits v (case conversion (#\u 10) (#\o 8) (t 16)) (char= conversion #\X))))
                       (when (and alternate (/= v 0))
                         (setq prefix (case conversion (#\x "0x") (#\X "0X") (#\o "0") (t ""))))))
                    (#\p (setq body (format nil "~16,'0X" (ldb (byte 64 0) (funcall next)))))
                    (#\c (setq body (string (code-char (logand (funcall next) 255)))))
                    ((#\s #\S)
                     (let ((address (funcall next))
                           (utf-16 (case string-kind (:wide t) (:narrow nil)
                                     (t (if (char= conversion #\s) wide (not wide))))))
                       (setq body (cond ((eql address 0) "(null)")
                                        (utf-16 (map 'string (lambda (c) (if (< (char-code c) 256) c #\?))
                                                     (w-wstring address)))
                                        (t (map 'string #'code-char (w-cbytes address)))))
                       (when (and precision (> (length body) precision)) (setq body (subseq body 0 precision)))))
                    (#\n (w-put-u32 (funcall next) (length out)) (setq body ""))
                    ((#\f #\F #\e #\E #\g #\G)
                     (let ((x (w-double-bits (funcall next))))
                       (setq prefix (cond ((minusp (float-sign x)) "-") (plus "+") (space " ") (t ""))
                             body (w-format-float x conversion precision alternate))))
                    (t (setq body (string conversion))))
                  (when (and precision (member conversion '(#\d #\i #\u #\x #\X #\o))
                             (< (length body) precision))
                    (setq body (concatenate 'string (make-string (- precision (length body)) :initial-element #\0) body)))
                  (let ((pad (- (or width 0) (length prefix) (length body))))
                    (cond ((<= pad 0) (emit prefix) (emit body))
                          (left (emit prefix) (emit body) (emit (make-string pad :initial-element #\Space)))
                          ((and zero (not (and precision (member conversion '(#\d #\i #\u #\x #\X #\o))))
                                (not (member conversion '(#\s #\c #\%))))
                           (emit prefix) (emit (make-string pad :initial-element #\0)) (emit body))
                          (t (emit (make-string pad :initial-element #\Space)) (emit prefix) (emit body))))))))))
    out))

(defun w-arguments-from (k)
  "A function giving the call's arguments from the K-th on, one at each call."
  (lambda () (prog1 (%w-arg k) (incf k))))

(defun w-va-list (address)
  "A function giving the words of the va_list at ADDRESS, one at each call."
  (lambda () (prog1 (w-u64 address) (incf address 8))))

(defun w-printf ()
  "Format the variadic arguments to stdout and return the byte count or -1."
  (let ((b (w-format (w-cbytes (%w-arg 0)) (w-arguments-from 1)))) (w-file-write (w-stdout) b)))
(defun w-fprintf ()
  "Format variadic arguments to the specified FILE and return the write result."
  (let ((b (w-format (w-cbytes (%w-arg 1)) (w-arguments-from 2)))) (w-file-write (w-file-of (%w-arg 0)) b)))
(defun w-vfprintf ()
  "Format the supplied va_list to the specified FILE and return the write result."
  (let ((b (w-format (w-cbytes (%w-arg 1)) (w-va-list (%w-arg 2))))) (w-file-write (w-file-of (%w-arg 0)) b)))
(defun w-vprintf ()
  "Format the supplied va_list to stdout and return the byte count or -1."
  (let ((b (w-format (w-cbytes (%w-arg 0)) (w-va-list (%w-arg 1))))) (w-file-write (w-stdout) b)))

(defun w-sprintf ()
  "Format variadic arguments into a NUL-terminated program buffer, returning the length excluding
NUL."
  (let ((b (w-format (w-cbytes (%w-arg 1)) (w-arguments-from 2))))
    (w-put-cstring (%w-arg 0) b)
    (length b)))

(defun w-vsprintf ()
  "Format a va_list into the caller's C string buffer and return the length excluding NUL."
  (let ((b (w-format (w-cbytes (%w-arg 1)) (w-va-list (%w-arg 2)))))
    (w-put-cstring (%w-arg 0) b)
    (length b)))

(defun w-bounded (buffer n b)
  "msvcrt's _snprintf: at most N bytes; the count, or -1 when B did not fit."
  (cond ((< (length b) n) (w-put-cstring buffer b) (length b))
        ((= (length b) n) (when (> n 0) (w-write buffer b)) (length b))
        (t (when (> n 0) (w-write buffer b 0 n)) -1)))

(defun w-snprintf ()
  "Format variadic arguments using the CRT's bounded write rules, returning -1 on truncation."
  (w-bounded (%w-arg 0) (%w-arg 1) (w-format (w-cbytes (%w-arg 2)) (w-arguments-from 3))))
(defun w-vsnprintf ()
  "Format a va_list with the CRT byte limit, omitting NUL if the output exactly fills the buffer."
  (w-bounded (%w-arg 0) (%w-arg 1) (w-format (w-cbytes (%w-arg 2)) (w-va-list (%w-arg 3)))))

(defun w-space-p (c)
  "Test whether C is an ASCII space or one of the five whitespace control characters."
  (member c '(32 9 10 11 12 13)))

(defun w-parse-integer (b start base)
  "C's strtol: from START in the octets B, skipping white space; the value (unbounded) and the index
after it, or NIL and START when there is no number."
  (let ((i start) (n (length b)) (negative nil) (value 0) (any nil))
    (loop while (and (< i n) (w-space-p (aref b i))) do (incf i))
    (when (and (< i n) (member (aref b i) '(43 45))) (setq negative (= (aref b i) 45)) (incf i))
    (when (and (member base '(0 16)) (< (1+ i) n) (= (aref b i) 48) (member (aref b (1+ i)) '(120 88))
               (< (+ i 2) n) (digit-char-p (code-char (aref b (+ i 2))) 16))
      (setq base 16 i (+ i 2)))
    (when (= base 0) (setq base (if (and (< i n) (= (aref b i) 48)) 8 10)))
    (loop while (< i n)
          do (let ((d (digit-char-p (code-char (aref b i)) base)))
               (unless d (return))
               (setq value (+ (* value base) d) any t)
               (incf i)))
    (if any (values (if negative (- value) value) i) (values nil start))))

(defun w-parse-float (b start)
  "C's strtod: a double from START in the octets B, and the index after it; NIL and START when none."
  (let ((i start) (n (length b)) (negative nil) (mantissa 0) (scale 0) (any nil))
    (loop while (and (< i n) (w-space-p (aref b i))) do (incf i))
    (when (and (< i n) (member (aref b i) '(43 45))) (setq negative (= (aref b i) 45)) (incf i))
    (let ((rest (map 'string #'code-char (subseq b i (min n (+ i 8))))))
      (cond ((and (>= (length rest) 3) (string-equal rest "inf" :end1 3))
             (return-from w-parse-float
               (values (if negative most-negative-double-float most-positive-double-float)
                       (+ i (if (and (>= (length rest) 8) (string-equal rest "infinity")) 8 3)))))
            ((and (>= (length rest) 3) (string-equal rest "nan" :end1 3))
             (return-from w-parse-float (values 0d0 (+ i 3))))))
    (loop while (and (< i n) (<= 48 (aref b i) 57))
          do (setq mantissa (+ (* 10 mantissa) (- (aref b i) 48)) any t) (incf i))
    (when (and (< i n) (= (aref b i) 46))
      (incf i)
      (loop while (and (< i n) (<= 48 (aref b i) 57))
            do (setq mantissa (+ (* 10 mantissa) (- (aref b i) 48)) scale (1- scale) any t) (incf i)))
    (unless any (return-from w-parse-float (values nil start)))
    (when (and (< i n) (member (aref b i) '(101 69)))
      (multiple-value-bind (e next) (w-parse-integer b (1+ i) 10)
        (when (and e (not (w-space-p (aref b (1+ i)))))
          (setq scale (+ scale e) i next))))
    (let ((x (coerce (* mantissa (expt 10 scale)) 'double-float)))
      (values (if negative (- x) x) i))))

(defun w-strtol-like (unsigned)
  "Parse a signed or unsigned 32-bit long, updating the optional end pointer and setting ERANGE on
overflow."
  (let* ((address (%w-arg 0)) (b (w-cbytes address)))
    (multiple-value-bind (v end) (w-parse-integer b 0 (w-int 2))
      (unless (eql (%w-arg 1) 0) (w-put-u64 (%w-arg 1) (+ address end)))
      (cond ((null v) 0)
            (unsigned (if (> (abs v) #xFFFFFFFF) (progn (w-errno 34) #xFFFFFFFF) (ldb (byte 32 0) v)))
            ((> v #x7FFFFFFF) (w-errno 34) #x7FFFFFFF)
            ((< v (- #x80000000)) (w-errno 34) (- #x80000000))
            (t v)))))

(defun w-strtol ()
  "Convert the caller's C string in the requested base to a signed Windows long."
  (w-strtol-like nil))
(defun w-strtoul ()
  "Convert the caller's C string in the requested base to an unsigned Windows long."
  (w-strtol-like t))
(defun w-atoi ()
  "Interpret the decimal prefix as a signed 32-bit integer, returning zero if no number was found."
  (let ((v (w-parse-integer (w-cbytes (%w-arg 0)) 0 10)))
    (if v (let ((low (ldb (byte 32 0) v))) (if (logbitp 31 low) (- low #x100000000) low)) 0)))

(defun w-strtod ()
  "Parse a double, store the optional end pointer and return the result's bits, using zero for no
conversion."
  (let* ((address (%w-arg 0)) (b (w-cbytes address)))
    (multiple-value-bind (x end) (w-parse-float b 0)
      (unless (eql (%w-arg 1) 0) (w-put-u64 (%w-arg 1) (+ address end)))
      (w-bits-of-double (or x 0d0)))))

(defun w-atof ()
  "Return the double-precision bits of the numeric prefix of the C string, or zero if absent."
  (w-bits-of-double (or (w-parse-float (w-cbytes (%w-arg 0)) 0) 0d0)))

(defun w-ldexp ()
  "Scale the first double by two to the signed exponent argument and return the result's bits."
  ;; ldexp(double, int): the double's bits came in R10 (the stub's MOVQ), the int in EDX
  (let ((x (w-double-bits (%w-arg 0))))
    (w-bits-of-double (if (zerop x) x (scale-float x (w-int 1))))))

(defun w-sscanf ()
  "sscanf(string, format, ...): %d %i %u %x %o %c %s %[...] %n %f %e %g, with *, widths and the
length modifiers; returns the count of fields assigned, or -1 when the input ended first."
  (let* ((input (w-cbytes (%w-arg 0))) (format (w-cbytes (%w-arg 1)))
         (next (w-arguments-from 2))
         (i 0) (j 0) (assigned 0) (n (length input)) (m (length format)))
    (flet ((store (address value bytes)
             (let ((b (make-array bytes :element-type '(unsigned-byte 8))))
               (dotimes (k bytes) (setf (aref b k) (ldb (byte 8 (* 8 k)) value)))
               (w-write address b))))
      (loop
        (when (>= j m) (return))
        (let ((f (aref format j)))
          (cond ((w-space-p f)
                 (loop while (and (< i n) (w-space-p (aref input i))) do (incf i))
                 (incf j))
                ((/= f 37)
                 (if (and (< i n) (= (aref input i) f)) (progn (incf i) (incf j)) (return)))
                ((and (< (1+ j) m) (= (aref format (1+ j)) 37))
                 (if (and (< i n) (= (aref input i) 37)) (progn (incf i) (incf j 2)) (return)))
                (t
                 (incf j)
                 (let ((suppress nil) (width nil) (size 4))
                   (when (and (< j m) (= (aref format j) 42)) (setq suppress t) (incf j))
                   (loop while (and (< j m) (<= 48 (aref format j) 57))
                         do (setq width (+ (* 10 (or width 0)) (- (aref format j) 48))) (incf j))
                   (loop while (< j m)
                         do (case (code-char (aref format j))
                              (#\h (setq size (if (= size 2) 1 2)))
                              (#\l (setq size (if (eql size 5) 8 5)))
                              ((#\L #\q #\j #\z #\t) (setq size 8))
                              (#\I (when (and (< (+ j 2) m) (= (aref format (1+ j)) 54)) (incf j 2)) (setq size 8))
                              (t (return)))
                            (incf j))
                   (when (>= j m) (return))
                   (let ((conversion (code-char (aref format j))))
                     (incf j)
                     (unless (member conversion '(#\c #\[ #\n))
                       (loop while (and (< i n) (w-space-p (aref input i))) do (incf i)))
                     (when (and (>= i n) (not (eql conversion #\n)))
                       (return-from w-sscanf (if (= assigned 0) -1 assigned)))
                     (let ((limit (if width (min n (+ i width)) n)))
                       (case conversion
                         ((#\d #\i #\u #\x #\X #\o)
                          (multiple-value-bind (v end)
                              (w-parse-integer (subseq input 0 limit) i
                                                (case conversion ((#\d #\u) 10) (#\i 0) (#\o 8) (t 16)))
                            (unless v (return))
                            (setq i end)
                            (unless suppress
                              (store (funcall next) v (if (eql size 5) 4 size))
                              (incf assigned))))
                         ((#\f #\e #\g #\E #\G #\a)
                          (multiple-value-bind (x end) (w-parse-float (subseq input 0 limit) i)
                            (unless x (return))
                            (setq i end)
                            (unless suppress
                              (if (member size '(5 8))
                                  (store (funcall next) (w-bits-of-double x) 8)
                                  (store (funcall next) (%single-bits (coerce x 'single-float)) 4))
                              (incf assigned))))
                         (#\c
                          (let ((end (min n (+ i (or width 1)))))
                            (unless suppress
                              (w-write (funcall next) (subseq input i end))
                              (incf assigned))
                            (setq i end)))
                         (#\s
                          (let ((end (or (position-if #'w-space-p input :start i :end limit) limit)))
                            (unless suppress
                              (w-put-cstring (funcall next) (subseq input i end))
                              (incf assigned))
                            (setq i end)))
                         (#\[
                          (let ((negate nil) (set '()))
                            (when (and (< j m) (= (aref format j) 94)) (setq negate t) (incf j))
                            (when (and (< j m) (= (aref format j) 93)) (push 93 set) (incf j))
                            (loop while (and (< j m) (/= (aref format j) 93))
                                  do (if (and (< (+ j 2) m) (= (aref format (1+ j)) 45) (/= (aref format (+ j 2)) 93))
                                         (progn (loop for c from (aref format j) to (aref format (+ j 2)) do (push c set))
                                                (incf j 3))
                                         (progn (push (aref format j) set) (incf j))))
                            (incf j)
                            (let ((end (or (position-if (lambda (c) (if negate (member c set) (not (member c set))))
                                                        input :start i :end limit)
                                           limit)))
                              (when (= end i) (return))
                              (unless suppress
                                (w-put-cstring (funcall next) (subseq input i end))
                                (incf assigned))
                              (setq i end))))
                         (#\n (unless suppress (store (funcall next) i 4)))
                         (t (return))))))))))
      assigned)))

;;; ---- strings and memory

(defun w-compare (a b n fold)
  "C's comparison of the octet vectors A and B (their first N bytes at most)."
  (dotimes (k n 0)
    (let ((x (if (< k (length a)) (aref a k) 0)) (y (if (< k (length b)) (aref b k) 0)))
      (when fold
        (when (<= 65 x 90) (incf x 32))
        (when (<= 65 y 90) (incf y 32)))
      (cond ((/= x y) (return (if (< x y) -1 1)))
            ((= x 0) (return 0))))))

(defun w-strcmp ()
  "Compare two C strings by unsigned byte value and return -1, 0 or 1."
  (let ((a (w-cbytes (%w-arg 0))) (b (w-cbytes (%w-arg 1)))) (w-compare a b (1+ (max (length a) (length b))) nil)))
(defun w-stricmp ()
  "Compare two C strings after folding ASCII uppercase letters to lowercase."
  (let ((a (w-cbytes (%w-arg 0))) (b (w-cbytes (%w-arg 1)))) (w-compare a b (1+ (max (length a) (length b))) t)))
(defun w-strncmp ()
  "Compare two C strings bytewise up to the requested length or a terminating NUL."
  (w-compare (w-cbytes (%w-arg 0)) (w-cbytes (%w-arg 1)) (%w-arg 2) nil))
(defun w-strnicmp ()
  "Compare at most the requested number of bytes of two C strings, ignoring ASCII letter case."
  (w-compare (w-cbytes (%w-arg 0)) (w-cbytes (%w-arg 1)) (%w-arg 2) t))

(defun w-memcmp ()
  "Compare two memory ranges as unsigned bytes including embedded zeros, returning -1, 0 or 1."
  (let ((n (%w-arg 2)))
    (if (= n 0) 0
        (let ((a (w-read (%w-arg 0) n)) (b (w-read (%w-arg 1) n)))
          (dotimes (k n 0)
            (when (/= (aref a k) (aref b k)) (return (if (< (aref a k) (aref b k)) -1 1))))))))

(defun w-memmove ()
  "Copy bytes between possibly overlapping program buffers and return the destination address."
  (let ((n (%w-arg 2)))
    (when (> n 0) (w-write (%w-arg 0) (w-read (%w-arg 1) n)))
    (%w-arg 0)))

(defun w-memset ()
  "Fill the destination range with the low byte of the second argument and return its address."
  (let ((n (%w-arg 2)))
    (when (> n 0) (w-write (%w-arg 0) (make-array n :element-type '(unsigned-byte 8) :initial-element (logand (%w-arg 1) 255))))
    (%w-arg 0)))

(defun w-strlen ()
  "Count bytes before the first NUL in the supplied C string."
  (length (w-cbytes (%w-arg 0))))

(defun w-strchr ()
  "Return the address of the first matching byte in the C string, including its terminator, or
zero."
  (let* ((s (%w-arg 0)) (b (w-cbytes s)) (c (logand (w-int 1) 255)))
    (if (= c 0) (+ s (length b)) (let ((p (position c b))) (if p (+ s p) 0)))))

(defun w-strrchr ()
  "Return the address of the last matching byte in the C string, including its terminator, or zero."
  (let* ((s (%w-arg 0)) (b (w-cbytes s)) (c (logand (w-int 1) 255)))
    (if (= c 0) (+ s (length b)) (let ((p (position c b :from-end t))) (if p (+ s p) 0)))))

(defun w-strstr ()
  "Return the address of the first occurrence of the second C string in the first, or zero."
  (let* ((s (%w-arg 0)) (p (search (w-cbytes (%w-arg 1)) (w-cbytes s)))) (if p (+ s p) 0)))

(defun w-strcpy ()
  "Copy the source C string including NUL and return the destination pointer."
  (w-put-cstring (%w-arg 0) (w-cbytes (%w-arg 1))) (%w-arg 0))

(defun w-strcat ()
  "Append the second C string at the first string's terminator and return the first pointer."
  (let ((d (%w-arg 0)))
    (w-put-cstring (+ d (length (w-cbytes d))) (w-cbytes (%w-arg 1)))
    d))

(defun w-strncpy ()
  "Copy exactly the specified byte count, padding a shorter C string with zeros but not terminating
a full buffer."
  (let* ((n (%w-arg 2)) (b (w-cbytes (%w-arg 1)))
         (v (make-array n :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace v b)
    (when (> n 0) (w-write (%w-arg 0) v))
    (%w-arg 0)))

(defun w-strdup ()
  "Allocate a separate NUL-terminated copy of the supplied C string and return its address."
  (let* ((b (w-cbytes (%w-arg 0))) (a (w-allocate (1+ (length b)))))
    (w-put-cstring a b)
    a))

(defun w-strlwr ()
  "Lowercase ASCII letters in place and return the original string pointer."
  (let ((b (w-cbytes (%w-arg 0))))
    (dotimes (k (length b)) (when (<= 65 (aref b k) 90) (incf (aref b k) 32)))
    (w-write (%w-arg 0) b)
    (%w-arg 0)))

(defun w-isspace ()
  "Return the CRT whitespace flag 8 for ASCII whitespace and zero otherwise."
  (if (w-space-p (w-int 0)) 8 0))
(defun w-islower ()
  "Return the CRT lowercase flag 2 for ASCII a through z and zero otherwise."
  (if (<= 97 (w-int 0) 122) 2 0))
(defun w-isupper ()
  "Return the CRT uppercase flag 1 for ASCII A through Z and zero otherwise."
  (if (<= 65 (w-int 0) 90) 1 0))
(defun w-isdigit ()
  "Return the CRT digit flag 4 for ASCII decimal digits and zero otherwise."
  (if (<= 48 (w-int 0) 57) 4 0))
(defun w-isalpha ()
  "Return the CRT alphabetic mask #x103 for ASCII letters and zero otherwise."
  (if (or (<= 97 (w-int 0) 122) (<= 65 (w-int 0) 90)) #x103 0))
(defun w-tolower ()
  "Convert an ASCII uppercase code to lowercase and leave other integers unchanged."
  (let ((c (w-int 0))) (if (<= 65 c 90) (+ c 32) c)))
(defun w-toupper ()
  "Convert an ASCII lowercase code to uppercase and leave other integers unchanged."
  (let ((c (w-int 0))) (if (<= 97 c 122) (- c 32) c)))

(defun w-strerror ()
  "Write a description of the supplied errno to the CRT's shared error buffer and return its
address."
  (let ((a (+ +w-data+ +w-strerror+)))
    (w-put-cstring a (w-octets (case (w-int 0) (2 "No such file or directory") (9 "Bad file descriptor")
                                   (12 "Not enough space") (13 "Permission denied") (22 "Invalid argument")
                                   (t (format nil "Unknown error ~D" (w-int 0))))))
    a))

;;; ---- time

(defun w-unix-time ()
  "Return the current whole seconds since the Unix epoch."
  (- (get-universal-time) 2208988800))

(defun w-time ()
  "Return Unix time in seconds and store it as a 64-bit value if a pointer was supplied."
  (let ((now (w-unix-time)))
    (unless (eql (%w-arg 0) 0) (w-put-u64 (%w-arg 0) now))
    now))

(defun w-localtime ()
  "Decode the pointed-to Unix time, or now for NULL, into the shared struct tm using UTC and return
its address."
  (let ((time (if (eql (%w-arg 0) 0) (w-unix-time) (w-u64 (%w-arg 0))))
        (a (+ +w-data+ +w-tm+)))
    (multiple-value-bind (second minute hour date month year day) (decode-universal-time (+ time 2208988800) 0)
      (let ((b (make-array 36 :element-type '(unsigned-byte 8) :initial-element 0))
            (yday (- (floor (- (+ time 2208988800) (encode-universal-time 0 0 0 1 1 year 0)) 86400) 0)))
        (loop for v in (list second minute hour date (1- month) (- year 1900) (mod (1+ day) 7) yday 0)
              for k from 0 do (put-u32 b (* 4 k) v))
        (w-write a b)))
    a))

(defun w-filetime ()
  "Now as a FILETIME: 100 ns units since 1601."
  (* (+ (w-unix-time) 11644473600) 10000000))

;;; ---- the process

(defun w-exit-with (code)
  "End the current Windows process with the low 32 bits of CODE as its exit status."
  (process-end *w-process* (ldb (byte 32 0) code) nil)
  0)

(defun w-exit ()
  "Flush buffered files and end the current process with the CRT exit status."
  (w-close-all) (w-exit-with (w-int 0)))

(defun w-close-all ()
  "Persist pending writes for all streams and descriptors before process exit."
  (maphash (lambda (a file) (declare (ignore a)) (w-file-store file)) (win32-files *w*))
  (loop for file across (win32-descriptors *w*) when file do (w-file-store file)))

(defun w-abort ()
  "Report abnormal termination on stderr and end the program with status 3."
  (w-console-write (gethash (+ +w-data+ +w-iob+ 96) (win32-files *w*))
                    (w-octets (format nil "~%abnormal program termination~%")))
  (w-exit-with 3))

(defun w-amsg-exit ()
  "Print the numbered CRT runtime error on stderr and exit with status 255."
  (w-console-write (gethash (+ +w-data+ +w-iob+ 96) (win32-files *w*))
                    (w-octets (format nil "~%runtime error R60~2,'0D~%" (w-int 0))))
  (w-exit-with 255))

(defun w-string-vector (strings)
  "A NULL-terminated vector of the STRINGS in the heap, each its own block."
  (let ((v (w-allocate (* 8 (1+ (length strings))))))
    (loop for s in strings for k from 0 do (w-put-u64 (+ v (* 8 k)) (w-allocate-string s)))
    (w-put-u64 (+ v (* 8 (length strings))) 0)
    v))

(defun w-set-arguments ()
  "Initialize the CRT argument count, narrow and wide argument and environment vectors, and both
command lines."
  (let ((w *w*))
    (w-put-u32 (+ +w-data+ +w-argc+) (length (win32-arguments w)))
    (w-put-u64 (+ +w-data+ +w-argv+) (w-string-vector (win32-arguments w)))
    (let ((envp (w-string-vector (win32-environment w))))
      (w-put-u64 (+ +w-data+ +w-environ+) envp)
      (w-put-u64 (+ +w-data+ +w-initenv+) envp))
    (w-put-u64 (+ +w-data+ +w-acmdln+)
                (w-allocate-string (format nil "~{~A~^ ~}" (mapcar #'w-quote-argument (win32-arguments w)))))
    ;; the wide ones (D123)
    (flet ((wide (string) (let* ((o (w-wide-octets string)) (a (w-allocate (length o)))) (w-write a o) a))
           (wide-vector (strings)
             (let ((v (w-allocate (* 8 (1+ (length strings))))))
               (loop for s in strings for k from 0 do (w-put-u64 (+ v (* 8 k)) (let* ((o (w-wide-octets s)) (a (w-allocate (length o)))) (w-write a o) a)))
               (w-put-u64 (+ v (* 8 (length strings))) 0)
               v)))
      (w-put-u64 (+ +w-data+ +w-wargv+) (wide-vector (win32-arguments w)))
      (w-put-u64 (+ +w-data+ +w-wenviron+) (wide-vector (win32-environment w)))
      (w-put-u64 (+ +w-data+ +w-wcmdln+)
                  (wide (format nil "~{~A~^ ~}" (mapcar #'w-quote-argument (win32-arguments w))))))))

(defun w-getmainargs ()
  "Store the startup argument count, narrow argument vector and environment at the three supplied
addresses."
  ;; __getmainargs(&argc, &argv, &env, glob, &startinfo)
  (w-put-u32 (%w-arg 0) (w-u32 (+ +w-data+ +w-argc+)))
  (w-put-u64 (%w-arg 1) (w-u64 (+ +w-data+ +w-argv+)))
  (w-put-u64 (%w-arg 2) (w-u64 (+ +w-data+ +w-environ+)))
  0)

(defun w-getenv ()
  "Look up an environment name without regard to case and return a heap copy of its value, or zero
if absent."
  (let* ((name (w-string (%w-arg 0)))
         (entry (find-if (lambda (e) (and (> (length e) (length name)) (char= (char e (length name)) #\=)
                                          (string-equal name e :end2 (length name))))
                         (win32-environment *w*))))
    (if entry (w-allocate-string (subseq entry (1+ (length name)))) 0)))

(defun w-errno-address ()
  "Return the program address of the CRT's errno cell."
  (+ +w-data+ +w-errno+))
(defun w-iob ()
  "Return the base address of the CRT array of standard FILE objects."
  (+ +w-data+ +w-iob+))
(defun w-zero ()
  "Supply a zero result for Win32 and CRT imports implemented as no-ops."
  0)
(defun w-one ()
  "Report unconditional success for imports that expect a nonzero result."
  1)
(defun w-minus-one ()
  "Set errno to ENOENT and return -1 for the unsupported _spawnvp and _cwait calls."
  (w-errno 2) -1)
(defun w-first-argument ()
  "Pass the first argument through unchanged as the imported function's result."
  (%w-arg 0))
(defun w-controlfp ()
  "Report a fixed floating-point control word without modifying the processor state."
  #x9001F)

;;; ---- KERNEL32

(defun w-module-named (name)
  "The module whose file name is NAME (any case, \".dll\" added without an extension), or NIL."
  (let* ((name (string-downcase (subseq name (1+ (or (position-if (lambda (c) (member c '(#\\ #\/))) name :from-end t) -1)))))
         (name (if (position #\. name) name (concatenate 'string name ".dll"))))
    (find name (win32-modules *w*) :key #'w-module-name :test #'string=)))

(defun w-module-at (handle)
  "Find the loaded module whose base equals HANDLE, or return NIL."
  (find handle (win32-modules *w*) :key #'w-module-base))

(defun w-exe ()
  "Return the executable module rather than one of the process's DLLs."
  (find-if-not #'w-module-dll (win32-modules *w*)))

(defun w-get-module-handle ()
  "Look up a module by narrow name, using the executable for NULL and setting error 126 on failure."
  (let ((name (%w-arg 0)))
    (if (eql name 0)
        (w-module-base (w-exe))
        (let ((m (w-module-named (w-string name))))
          (if m (w-module-base m) (progn (setf (win32-last-error *w*) 126) 0))))))

(defun w-load-library ()
  "Return an already loaded library's base; set error 126 and return zero rather than loading an
unknown DLL."
  (let ((m (w-module-named (w-string (%w-arg 0)))))
    (if m (w-module-base m) (progn (setf (win32-last-error *w*) 126) 0))))

(defun w-get-module-file-name ()
  "Copy a module's narrow path into the caller's buffer, reporting error 122 and the buffer size on
truncation."
  (let* ((handle (%w-arg 0))
         (m (if (eql handle 0) (w-exe) (w-module-at handle)))
         (size (w-uint 2)))
    (if (or (null m) (= size 0))
        0
        (let ((path (w-octets (w-module-path m))))
          (if (< (length path) size)
              (progn (w-put-cstring (%w-arg 1) path) (length path))
              (progn (w-put-cstring (%w-arg 1) (subseq path 0 (1- size))) (setf (win32-last-error *w*) 122) size))))))

(defun w-get-proc-address ()
  "Resolve an export by name or ordinal, setting error 127 and returning zero if it cannot be
found."
  (let* ((m (w-module-at (%w-arg 0))) (name (%w-arg 1)))
    (or (and m (if (< name #x10000)
                   (gethash name (w-module-ordinals m))
                   (gethash (w-string name) (w-module-exports m))))
        (progn (setf (win32-last-error *w*) 127) 0))))

(defun w-get-last-error ()
  "Return the current program's saved Win32 error code."
  (win32-last-error *w*))
(defun w-set-last-error ()
  "Replace the saved Win32 error code with the caller's unsigned 32-bit value."
  (setf (win32-last-error *w*) (w-uint 0)) 0)
(defun w-current-process ()
  "Return the all-ones pseudo-handle for the current Windows process."
  #xFFFFFFFFFFFFFFFF)
(defun w-pid ()
  "Return the DJOS process identifier assigned to the running Windows program."
  (process-pid *w-process*))

(defun w-get-startup-info ()
  "Write a zeroed STARTUPINFO with its size field set to 104 bytes."
  (let ((b (make-array 104 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u32 b 0 104)
    (w-write (%w-arg 0) b)
    0))

(defun w-get-system-time-as-file-time ()
  "Store the current 64-bit Windows FILETIME at the caller's address."
  (w-put-u64 (%w-arg 0) (w-filetime)) 0)
(defun w-get-tick-count ()
  "Return elapsed internal real time in milliseconds modulo 2^32."
  (ldb (byte 32 0) (floor (* (get-internal-real-time) 1000) internal-time-units-per-second)))
(defun w-query-performance-counter ()
  "Store the internal real-time counter in microseconds and return success."
  (w-put-u64 (%w-arg 0) (floor (* (get-internal-real-time) 1000000) internal-time-units-per-second)) 1)
(defun w-query-performance-frequency ()
  "Report one million performance-counter ticks per second and return success."
  (w-put-u64 (%w-arg 0) 1000000) 1)
(defun w-sleep ()
  "Suspend the caller for the requested unsigned number of milliseconds."
  (sleep (/ (w-uint 0) 1000)) 0)
(defun w-terminate-process ()
  "Flush the current program's files and terminate it with the supplied exit code, ignoring the
process handle."
  (w-close-all) (w-exit-with (w-uint 1)) 1)
(defun w-set-unhandled-exception-filter ()
  "Replace the program's unhandled-exception filter and return its previous address."
  (prog1 (win32-filter *w*) (setf (win32-filter *w*) (%w-arg 0))))

(defun w-tls-alloc ()
  "Append a zero-initialized TLS slot to the program's vector and return its index."
  (vector-push-extend 0 (win32-tls-values *w*))
  (1- (length (win32-tls-values *w*))))
(defun w-tls-get-value ()
  "Read the requested TLS slot, returning zero for an out-of-range index."
  (let ((v (win32-tls-values *w*)) (i (w-uint 0)))
    (if (< i (length v)) (aref v i) 0)))
(defun w-tls-set-value ()
  "Store a word in an existing TLS slot and return one, or zero for an invalid index."
  (let ((v (win32-tls-values *w*)) (i (w-uint 0)))
    (if (< i (length v)) (progn (setf (aref v i) (%w-arg 1)) 1) 0)))

(defun w-protection (page-protection)
  "A mapping's protection bits (read 1, write 2, execute 4) for a PAGE_ constant."
  (case (logand page-protection #xFF)
    (1 0) (2 1) ((4 8) 3) (#x10 5) (#x20 5) ((#x40 #x80) 7) (t 3)))

(defun w-page-protection (protection)
  "Translate mapping permission bits to a Windows PAGE_ constant, defaulting to PAGE_READWRITE."
  (case protection (0 1) (1 2) (3 4) (5 #x20) (7 #x40) (4 #x10) (t 4)))

(defun w-virtual-protect ()
  "Change protection for all pages touched by the range and optionally report the first page's
previous protection."
  (let* ((start (logandc2 (%w-arg 0) 4095))
         (end (page-up (+ (%w-arg 0) (%w-arg 1))))
         (protection (w-protection (w-uint 2)))
         (process *w-process*)
         (old (let ((v (vma-at process start))) (if v (vma-protection v) 3))))
    (call-with-mutex (process-memory-lock process)
                     (lambda ()
                       (let ((v (vma-at process start)))
                         (vma-add process start end protection (and v (vma-source v))))
                       (protect-pages (process-space process) start end protection)))
    (unless (eql (%w-arg 3) 0) (w-put-u32 (%w-arg 3) (w-page-protection old)))
    1))

(defun w-virtual-query ()
  "Write a 48-byte MEMORY_BASIC_INFORMATION for the queried page and its remaining mapping, or one
free page."
  (let* ((address (%w-arg 0)) (page (logandc2 address 4095))
         (v (vma-at *w-process* page))
         (b (make-array 48 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u64 b 0 page)
    (when v
      (put-u64 b 8 (vma-start v))
      (put-u32 b 16 (w-page-protection (vma-protection v))))
    (put-u64 b 24 (if v (- (vma-end v) page) 4096))
    (put-u32 b 32 (if v #x1000 #x10000))
    (put-u32 b 36 (if v (w-page-protection (vma-protection v)) 1))
    (put-u32 b 40 (if v #x20000 0))
    (w-write (%w-arg 1) b)
    48))

(defun w-get-system-directory ()
  "Copy the fixed Windows System32 path if it fits, otherwise return the required size including
NUL."
  (let ((path (w-octets "C:\\Windows\\System32")))
    (if (< (length path) (w-uint 1)) (progn (w-put-cstring (%w-arg 0) path) (length path)) (1+ (length path)))))

(defun w-message-box ()
  "Print the narrow caption and message to stderr in lieu of a dialog and return IDOK."
  (w-console-write (gethash (+ +w-data+ +w-iob+ 96) (win32-files *w*))
                    (w-octets (format nil "~&~A: ~A~%" (or (w-string (%w-arg 2)) "Error") (or (w-string (%w-arg 1)) ""))))
  1)

(defun w-write-console ()
  "Route a standard-handle write to stdout or stderr and optionally store the number of bytes
written."
  ;; WriteFile / WriteConsoleA (handle, buffer, count, &written, ...) to a standard handle
  (let* ((handle (%w-arg 0)) (count (w-uint 2))
         (file (gethash (+ +w-data+ +w-iob+ (if (eql handle #xFFFFFFFFFFFFFFF4) 96 48)) (win32-files *w*))))
    (w-file-write file (w-read (%w-arg 1) count))
    (unless (eql (%w-arg 3) 0) (w-put-u32 (%w-arg 3) count))
    1))

(defun w-get-std-handle ()
  "Use the standard stream selector itself as its Windows handle."
  (%w-arg 0))

;;; ---- the function table

(defparameter +w-functions+
  '(("kernel32.dll" "DeleteCriticalSection" :int w-zero)
    ("kernel32.dll" "EnterCriticalSection" :int w-zero)
    ("kernel32.dll" "InitializeCriticalSection" :int w-zero)
    ("kernel32.dll" "LeaveCriticalSection" :int w-zero)
    ("kernel32.dll" "ExitProcess" :int w-exit)
    ("kernel32.dll" "FreeLibrary" :int w-one)
    ("kernel32.dll" "GetCurrentProcess" :int w-current-process)
    ("kernel32.dll" "GetCurrentProcessId" :int w-pid)
    ("kernel32.dll" "GetCurrentThreadId" :int w-pid)
    ("kernel32.dll" "GetLastError" :int w-get-last-error)
    ("kernel32.dll" "SetLastError" :int w-set-last-error)
    ("kernel32.dll" "GetModuleFileNameA" :int w-get-module-file-name)
    ("kernel32.dll" "GetModuleHandleA" :int w-get-module-handle)
    ("kernel32.dll" "GetProcAddress" :int w-get-proc-address)
    ("kernel32.dll" "GetStartupInfoA" :int w-get-startup-info)
    ("kernel32.dll" "GetSystemDirectoryA" :int w-get-system-directory)
    ("kernel32.dll" "GetSystemTimeAsFileTime" :int w-get-system-time-as-file-time)
    ("kernel32.dll" "GetTickCount" :int w-get-tick-count)
    ("kernel32.dll" "LoadLibraryA" :int w-load-library)
    ("kernel32.dll" "QueryPerformanceCounter" :int w-query-performance-counter)
    ("kernel32.dll" "QueryPerformanceFrequency" :int w-query-performance-frequency)
    ("kernel32.dll" "RtlAddFunctionTable" :int w-one)
    ("kernel32.dll" "RtlDeleteFunctionTable" :int w-one)
    ("kernel32.dll" "RtlCaptureContext" :int w-zero)
    ("kernel32.dll" "RtlLookupFunctionEntry" :int w-zero)
    ("kernel32.dll" "RtlVirtualUnwind" :int w-zero)
    ("kernel32.dll" "SearchPathA" :int w-zero)
    ("kernel32.dll" "SetUnhandledExceptionFilter" :int w-set-unhandled-exception-filter)
    ("kernel32.dll" "UnhandledExceptionFilter" :int w-zero)
    ("kernel32.dll" "Sleep" :int w-sleep)
    ("kernel32.dll" "TerminateProcess" :int w-terminate-process)
    ("kernel32.dll" "TlsAlloc" :int w-tls-alloc)
    ("kernel32.dll" "TlsGetValue" :int w-tls-get-value)
    ("kernel32.dll" "TlsSetValue" :int w-tls-set-value)
    ("kernel32.dll" "VirtualProtect" :int w-virtual-protect)
    ("kernel32.dll" "VirtualQuery" :int w-virtual-query)
    ("kernel32.dll" "GetStdHandle" :int w-get-std-handle)
    ("kernel32.dll" "WriteFile" :int w-write-console)
    ("kernel32.dll" "WriteConsoleA" :int w-write-console)
    ("user32.dll" "MessageBoxA" :int w-message-box)
    ("msvcrt.dll" "__dllonexit" :int w-first-argument)
    ("msvcrt.dll" "_onexit" :int w-first-argument)
    ("msvcrt.dll" "atexit" :int w-zero)
    ("msvcrt.dll" "__getmainargs" :int w-getmainargs)
    ("msvcrt.dll" "__initenv" :data #x518)
    ("msvcrt.dll" "__argc" :data #x520)
    ("msvcrt.dll" "__argv" :data #x528)
    ("msvcrt.dll" "_environ" :data #x530)
    ("msvcrt.dll" "_acmdln" :data #x510)
    ("msvcrt.dll" "_fmode" :data #x508)
    ("msvcrt.dll" "__iob_func" :int w-iob)
    ("msvcrt.dll" "_iob" :data #x400)
    ("msvcrt.dll" "__lconv_init" :int w-zero)
    ("msvcrt.dll" "__set_app_type" :int w-zero)
    ("msvcrt.dll" "__setusermatherr" :int w-zero)
    ("msvcrt.dll" "_amsg_exit" :int w-amsg-exit)
    ("msvcrt.dll" "_cexit" :int w-zero)
    ("msvcrt.dll" "_controlfp" :int w-controlfp)
    ("msvcrt.dll" "_cwait" :int w-minus-one)
    ("msvcrt.dll" "_spawnvp" :int w-minus-one)
    ("msvcrt.dll" "_initterm" :code :initterm)
    ("msvcrt.dll" "qsort" :code :qsort)
    ("msvcrt.dll" "_lock" :int w-zero)
    ("msvcrt.dll" "_unlock" :int w-zero)
    ("msvcrt.dll" "_setjmp" :int w-zero)
    ("msvcrt.dll" "_errno" :int w-errno-address)
    ("msvcrt.dll" "exit" :int w-exit)
    ("msvcrt.dll" "_exit" :int w-exit)
    ("msvcrt.dll" "abort" :int w-abort)
    ("msvcrt.dll" "signal" :int w-zero)
    ("msvcrt.dll" "raise" :int w-abort)
    ("msvcrt.dll" "malloc" :int w-malloc)
    ("msvcrt.dll" "calloc" :int w-calloc)
    ("msvcrt.dll" "realloc" :int w-realloc)
    ("msvcrt.dll" "free" :int w-free-call)
    ("msvcrt.dll" "fopen" :int w-fopen)
    ("msvcrt.dll" "_fdopen" :int w-fdopen)
    ("msvcrt.dll" "fclose" :int w-fclose)
    ("msvcrt.dll" "fflush" :int w-fflush)
    ("msvcrt.dll" "fwrite" :int w-fwrite)
    ("msvcrt.dll" "fread" :int w-fread)
    ("msvcrt.dll" "fseek" :int w-fseek)
    ("msvcrt.dll" "ftell" :int w-ftell)
    ("msvcrt.dll" "fputc" :int w-fputc)
    ("msvcrt.dll" "putc" :int w-fputc)
    ("msvcrt.dll" "fputs" :int w-fputs)
    ("msvcrt.dll" "fgets" :int w-fgets)
    ("msvcrt.dll" "puts" :int w-puts)
    ("msvcrt.dll" "putchar" :int w-putchar)
    ("msvcrt.dll" "printf" :int w-printf)
    ("msvcrt.dll" "fprintf" :int w-fprintf)
    ("msvcrt.dll" "vfprintf" :int w-vfprintf)
    ("msvcrt.dll" "vprintf" :int w-vprintf)
    ("msvcrt.dll" "sprintf" :int w-sprintf)
    ("msvcrt.dll" "vsprintf" :int w-vsprintf)
    ("msvcrt.dll" "_snprintf" :int w-snprintf)
    ("msvcrt.dll" "_vsnprintf" :int w-vsnprintf)
    ("msvcrt.dll" "sscanf" :int w-sscanf)
    ("msvcrt.dll" "_open" :int w-open)
    ("msvcrt.dll" "_read" :int w-read-fd)
    ("msvcrt.dll" "_write" :int w-write-fd)
    ("msvcrt.dll" "_lseek" :int w-lseek)
    ("msvcrt.dll" "_close" :int w-close)
    ("msvcrt.dll" "_dup" :int w-dup)
    ("msvcrt.dll" "_unlink" :int w-unlink)
    ("msvcrt.dll" "remove" :int w-unlink)
    ("msvcrt.dll" "_getcwd" :int w-getcwd)
    ("msvcrt.dll" "getenv" :int w-getenv)
    ("msvcrt.dll" "strchr" :int w-strchr)
    ("msvcrt.dll" "strrchr" :int w-strrchr)
    ("msvcrt.dll" "strstr" :int w-strstr)
    ("msvcrt.dll" "strcmp" :int w-strcmp)
    ("msvcrt.dll" "strncmp" :int w-strncmp)
    ("msvcrt.dll" "_stricmp" :int w-stricmp)
    ("msvcrt.dll" "_strnicmp" :int w-strnicmp)
    ("msvcrt.dll" "strcpy" :int w-strcpy)
    ("msvcrt.dll" "strncpy" :int w-strncpy)
    ("msvcrt.dll" "strcat" :int w-strcat)
    ("msvcrt.dll" "strlen" :int w-strlen)
    ("msvcrt.dll" "_strdup" :int w-strdup)
    ("msvcrt.dll" "_strlwr" :int w-strlwr)
    ("msvcrt.dll" "memcmp" :int w-memcmp)
    ("msvcrt.dll" "memmove" :int w-memmove)
    ("msvcrt.dll" "memcpy" :int w-memmove)
    ("msvcrt.dll" "memset" :int w-memset)
    ("msvcrt.dll" "isspace" :int w-isspace)
    ("msvcrt.dll" "islower" :int w-islower)
    ("msvcrt.dll" "isupper" :int w-isupper)
    ("msvcrt.dll" "isdigit" :int w-isdigit)
    ("msvcrt.dll" "isalpha" :int w-isalpha)
    ("msvcrt.dll" "tolower" :int w-tolower)
    ("msvcrt.dll" "toupper" :int w-toupper)
    ("msvcrt.dll" "atoi" :int w-atoi)
    ("msvcrt.dll" "strtol" :int w-strtol)
    ("msvcrt.dll" "strtoul" :int w-strtoul)
    ("msvcrt.dll" "strtod" :double w-strtod)
    ("msvcrt.dll" "atof" :double w-atof)
    ("msvcrt.dll" "ldexp" :ldexp w-ldexp)
    ("msvcrt.dll" "strerror" :int w-strerror)
    ("msvcrt.dll" "_time64" :int w-time)
    ("msvcrt.dll" "time" :int w-time)
    ("msvcrt.dll" "_localtime64" :int w-localtime)
    ("msvcrt.dll" "localtime" :int w-localtime))
  "The system DLLs' functions: (dll name kind lisp-function).  KIND :INT returns RAX; :DOUBLE returns
the double whose bits the function gives in XMM0; :LDEXP takes a double in XMM0 (as its first
argument's bits) and an int; :CODE is ring-3 code (the function's name is its entry in
+W-RING3-ENTRIES+); :DATA is a variable at an offset in the data page.")

(defvar *w-functions* (coerce +w-functions+ 'vector)
  "The functions by the index their stubs pass in RAX.")

(defun w-stub-bytes (index kind)
  "Encode the ring-3 stub for function INDEX, adapting register transfers or callback entry to
KIND."
  (let ((i (list (ldb (byte 8 0) index) (ldb (byte 8 8) index) (ldb (byte 8 16) index) (ldb (byte 8 24) index))))
    (if (eq kind :callback)
        ;; mov r10, rcx; mov eax, index; jmp CALLBACK-ENTRY (D123)
        (let ((rel (ldb (byte 32 0) (- (+ +w-system-base+ (cdr (assoc :callback-entry +w-ring3-entries+)))
                                       (+ +w-stubs+ (* 32 index) 13)))))
          (append '(#x4C #x8B #xD1 #xB8) i (list #xE9 (ldb (byte 8 0) rel) (ldb (byte 8 8) rel)
                                                 (ldb (byte 8 16) rel) (ldb (byte 8 24) rel))))
    (append (if (eq kind :ldexp)
                '(#x66 #x49 #x0F #x7E #xC2)      ; movq r10, xmm0
                '(#x4C #x8B #xD1))               ; mov r10, rcx
            (list #xB8) i                        ; mov eax, index
            '(#x0F #x05)                         ; syscall
            (if (member kind '(:double :ldexp))
                '(#x66 #x48 #x0F #x6E #xC0 #xC3) ; movq xmm0, rax; ret
                '(#xC3))))))

(defun w-system-address (index)
  "The address a program binds the system function INDEX to."
  (destructuring-bind (dll name kind function) (aref *w-functions* index)
    (declare (ignore dll name))
    (case kind
      (:code (+ +w-system-base+ (cdr (assoc function +w-ring3-entries+))))
      (:data (+ +w-data+ function))
      (t (+ +w-stubs+ (* 32 index))))))

(defun w-system-modules ()
  "Modules for this file's DLLs, their exports their functions' addresses."
  (let ((modules '()) (k 0))
    (dotimes (index (length *w-functions*))
      (let ((dll (first (aref *w-functions* index))))
        (let ((m (or (find dll modules :key #'w-module-name :test #'string=)
                     (let ((m (make-w-module dll (concatenate 'string "C:\\Windows\\System32\\" dll)
                                              (+ +w-system-base+ #x800 (* 16 (incf k))) 0)))
                       (setf (w-module-system m) t (w-module-dll m) t)
                       (push m modules)
                       m))))
          (setf (gethash (second (aref *w-functions* index)) (w-module-exports m)) (w-system-address index)))))
    (nreverse modules)))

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
            (unless (= f 0) (setf (gethash (+ ordinal-base k) (w-module-ordinals module)) (+ base f)))))
        (dotimes (k names)
          (let ((name (w-cstring-in image (little-endian-u32 image (+ name-table (* 4 k)))))
                (index (u16 image (+ ordinal-table (* 2 k)))))
            (setf (gethash name (w-module-exports module))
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
                     (loop while (some (lambda (m) (and (not (w-module-system m))
                                                        (< b (+ (w-module-base m) (w-module-size m)))
                                                        (< (w-module-base m) (+ b size))))
                                       (win32-modules w))
                           do (setq b (+ b #x10000000)))
                     b))
             (module (make-w-module (string-downcase name) path base size))
             (missing '()))
        (setf (w-module-dll module) dll (w-module-image module) image)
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
                                                      (gethash import (w-module-ordinals target))
                                                      (gethash import (w-module-exports target)))))
                                    (if address
                                        (put-u64 image (+ iat (* 8 k)) address)
                                        (push (format nil "~A!~A" dll-name import) missing)))))))))
        (when missing
          (error "~A cannot be loaded; missing: ~{~A~^, ~}" path (reverse missing)))
        ;; TLS: the template, the index's address and the callbacks
        (multiple-value-bind (rva tsize) (w-directory image pe 9)
          (declare (ignore tsize))
          (unless (= rva 0)
            (setf (w-module-tls module)
                  (list (u64 image rva) (u64 image (+ rva 8)) (u64 image (+ rva 16)) (little-endian-u32 image (+ rva 32))))
            (let ((callbacks (u64 image (+ rva 24))))
              (unless (= callbacks 0)
                (setf (w-module-callbacks module)
                      (loop for at from (- callbacks base) by 8
                            for c = (u64 image at)
                            until (= c 0) collect c))))))
        (let ((entry (little-endian-u32 image (+ pe 24 16))))
          (unless (= entry 0) (setf (w-module-entry module) (+ base entry))))
        ;; into ring 3: written, then each section's protection
        (let ((space (process-space process)))
          (unless (map-user-range space base (+ base (page-up size)))
            (error "No memory left for ~A." path))
          (w-write base image)
          (protect-pages space base (+ base (page-up (little-endian-u32 image (+ pe 24 60)))) 1)
          (push (make-vma base (+ base (page-up (little-endian-u32 image (+ pe 24 60)))) 1) (process-maps process))
          (let ((table (+ pe 24 (u16 image (+ pe 20)))))
            (dotimes (k (u16 image (+ pe 6)))
              (let* ((s (+ table (* 40 k)))
                     (start (+ base (little-endian-u32 image (+ s 12))))
                     (end (+ start (page-up (max (little-endian-u32 image (+ s 8)) (little-endian-u32 image (+ s 16))))))
                     (protection (w-section-protection (little-endian-u32 image (+ s 36)))))
                (when (> end start)
                  (protect-pages space start end protection)
                  (push (make-vma start end protection) (process-maps process)))))))
        (setf (win32-modules w) (append (win32-modules w) (list module)))
        module))))

;;; ---- running a program

(defun w-map (process start end protection)
  "Map the user range from START to END in PROCESS and record its PROTECTION, signalling an error if
memory runs out."
  (let ((space (process-space process)))
    (unless (map-user-range space start end) (error "No memory left for the program."))
    (push (make-vma start end protection) (process-maps process))))

(defun w-quote-argument (s)
  "Enclose S in double quotes for the command line if it is empty or contains a space."
  (if (or (= (length s) 0) (find #\Space s)) (format nil "\"~A\"" s) s))

(defun w-prepare (process w exe-path exe-key)
  "Lays out PROCESS's address space for the program EXE-KEY: the system image, its images, the TEB,
PEB, TLS, heap, stack and start table.  Returns the first RIP and RSP."
  (let ((*w* w) (*w-process* process) (*demand-process* process))
    (setf (win32-modules w) (w-system-modules))
    ;; the system image: the ring-3 code and the stubs, read and execute; the data page
    (let ((code (make-array #x10000 :element-type '(unsigned-byte 8) :initial-element #xCC)))
      (replace code +w-ring3-code+)
      (dotimes (index (length *w-functions*))
        (let ((kind (third (aref *w-functions* index))))
          (unless (member kind '(:code :data))
            (replace code (w-stub-bytes index kind) :start1 (+ #x1000 (* 32 index))))))
      (w-map process +w-system-base+ (+ +w-system-base+ #x10000) 5)
      (w-write +w-system-base+ code)
      (protect-pages (process-space process) +w-system-base+ (+ +w-system-base+ #x10000) 5))
    (w-map process +w-data+ (+ +w-data+ #x1000) 3)
    (w-map process +w-teb+ (+ +w-peb+ #x1000) 3)
    ;; the heap and the stack: pages filled on first touch
    (push (make-vma +w-heap-base+ (+ +w-heap-base+ +w-heap-bytes+) 3) (process-maps process))
    (push (make-vma (- +stack-top+ +stack-bytes+) +stack-top+ 3) (process-maps process))
    (map-user-range (process-space process) (- +stack-top+ #x10000) +stack-top+)
    ;; the standard FILEs and descriptors 0-2
    (dotimes (k 3)
      (let ((file (make-w-file nil (case k (0 :input) (1 :output) (t :error)))))
        (setf (gethash (+ +w-data+ +w-iob+ (* 48 k)) (win32-files w)) file)
        (vector-push-extend file (win32-descriptors w))
        (w-put-u32 (+ +w-data+ +w-iob+ (* 48 k) 24) k)))
    (w-set-arguments)
    (let* ((exe (w-load-module process w (subseq exe-path (1+ (position #\\ exe-path :from-end t))) exe-path exe-key))
           (images (remove-if #'w-module-system (win32-modules w)))
           (with-tls (remove-if-not #'w-module-tls images))
           (tls-array (w-allocate (* 8 (max 1 (length with-tls)))))
           (table (list (list 0 (w-module-entry exe) +w-peb+ (w-system-address
                                                                 (position "ExitProcess" *w-functions* :key #'second :test #'string=))))))
      ;; TLS: each image's block, its index written where the image says
      (loop for m in with-tls for index from 0
            do (destructuring-bind (start end index-address zero-fill) (w-module-tls m)
                 (let ((block (w-allocate (+ (- end start) zero-fill 16) t)))
                   (when (> end start) (w-write block (w-read start (- end start))))
                   (w-put-u64 (+ tls-array (* 8 index)) block)
                   (unless (= index-address 0) (w-put-u32 index-address index)))))
      ;; the start table: the DLLs (dependencies first), then the program's own TLS callbacks
      (dolist (m (reverse images))
        (let ((entries (append (mapcar (lambda (c) (list c (w-module-base m) 1 0)) (w-module-callbacks m))
                               (when (and (w-module-dll m) (/= (w-module-entry m) 0))
                                 (list (list (w-module-entry m) (w-module-base m) 1 0))))))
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
        (put-u64 teb #x40 (process-pid process))
        (put-u64 teb #x48 (process-pid process))
        (put-u64 teb #x58 tls-array)
        (put-u64 teb #x60 +w-peb+)
        (w-write +w-teb+ teb))
      (w-put-u64 (+ +w-peb+ #x10) (w-module-base exe))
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
             (setf (process-win32 process) w
                   (process-pid process) (call-with-mutex *process-lock* (lambda () (prog1 *next-pid* (incf *next-pid*)))))
             (setf (process-pgid process) (process-pid process) (process-sid process) (process-pid process))
             (multiple-value-bind (start rsp)
                 (w-prepare process w (w-windows-path (let ((*w* w)) (w-drive-path program))) exe-key)
               (let ((task (make-task process thread (process-pid process))))
                 (setf (process-tasks process) (list task))
                 (call-with-mutex *process-lock* (lambda () (push (cons thread task) *processes*)))
                 (let ((block (%thread-create-any nil thread space start rsp +w-teb+ nil)))
                   (when (eql block 0) (error "Cannot make the program's thread: no room left for its stack."))
                   (setf (thread-block thread) block
                         (thread-id thread) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id)))
                         (process-task-block task) block
                         started t)))))
        (unless started
          (when process
            (call-with-mutex *process-lock*
                             (lambda () (setq *processes* (remove thread *processes* :key #'car)))))
          (%address-space-free space)))
      (if wait
          (progn (process-wait process)
                 (values (process-exit-code process) (process-signal process)))
          process))))

(import '(run-windows-program) "COMMON-LISP-USER")
