;;; -*- mode: lisp; -*-
;;;; Win32 programs: the KERNEL32 functions and the function table.
;;;; Part of the Win32 runtime begun in win32.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- KERNEL32

(defun w-module-named (name)
  "The module whose file name is NAME (any case, \".dll\" added without an extension), or NIL."
  (let* ((name (string-downcase (subseq name (1+ (or (position-if (lambda (c) (member c '(#\\ #\/))) name :from-end t) -1)))))
         (name (if (position #\. name) name (concatenate 'string name ".dll"))))
    (or (find name (win32/modules *w*) :key #'w-module/name :test #'string=)
        (let ((system (w-system-name name)))
          (and system (w-system-module system))))))

(defparameter +w-system-names+
  '("kernel32" "ntdll" "msvcrt" "ucrtbase" "user32" "gdi32" "advapi32" "comctl32" "shell32" "ole32" "oleaut32"
    "ws2_32" "wsock32" "iphlpapi" "secur32" "setupapi" "netapi32" "version" "winmm" "psapi" "shlwapi" "userenv"
    "bcrypt" "bcryptprimitives" "crypt32" "comdlg32" "dbghelp" "rpcrt4" "powrprof" "dnsapi" "mpr" "imm32")
  "The DLLs that are Windows' own (D150): a program may import them whatever DJOS has of them.")

(defun w-system-name (name)
  "The system DLL that the module NAME (lower case, with its extension) stands for (D150), or NIL: the API
sets and KERNELBASE are KERNEL32 or the C runtime, and VCRUNTIME140's functions are the C runtime's."
  (flet ((begins (prefix) (string-prefix? prefix name)))
    (cond ((or (begins "api-ms-win-crt-") (begins "vcruntime")) "ucrtbase.dll")
          ((or (begins "api-ms-win-") (begins "ext-ms-win-") (string= name "kernelbase.dll")) "kernel32.dll")
          ((and (> (length name) 4) (string= name ".dll" :start1 (- (length name) 4))
                (member (subseq name 0 (- (length name) 4)) +w-system-names+ :test #'string=))
           name)
          (t nil))))

(defun w-system-module (name)
  "The program's module for the system DLL NAME, an empty one made the first time DJOS has none of its
functions (D150)."
  (let ((w *w*))
    (or (find name (win32/modules w) :key #'w-module/name :test #'string=)
        (let ((m (make-w-module name (concatenate 'string "C:\\Windows\\System32\\" name)
                                (+ +w-system-base+ #x800 (* 16 (1+ (count-if #'w-module/system (win32/modules w))))) 0)))
          (setf (w-module/system m) t (w-module/dll m) t)
          (setf (win32/modules w) (append (win32/modules w) (list m)))
          m))))

(defun w-export (module name)
  "The address of MODULE's export NAME (a string or an ordinal), or NIL.  The C runtimes export each
other's functions, and so do KERNEL32 and NTDLL (D150): MSVCRT and UCRTBASE differ in which they have,
not in what one of a name does.  KERNEL32 stands for KERNELBASE, which has some of USER32 and ADVAPI32."
  (or (gethash name (if (integerp name) (w-module/ordinals module) (w-module/exports module)))
      (and (w-module/system module) (stringp name)
           (some (lambda (twin) (gethash name (w-module/exports (w-system-module twin))))
                 (rest (assoc (w-module/name module)
                              '(("msvcrt.dll" "ucrtbase.dll") ("ucrtbase.dll" "msvcrt.dll")
                                ("kernel32.dll" "ntdll.dll" "user32.dll" "advapi32.dll") ("ntdll.dll" "kernel32.dll"))
                              :test #'string=))))))

(defun w-module-at (handle)
  "Find the loaded module whose base equals HANDLE, or return NIL."
  (find handle (win32/modules *w*) :key #'w-module/base))

(defun w-exe ()
  "Return the executable module rather than one of the process's DLLs."
  (find-if-not #'w-module/dll (win32/modules *w*)))

(defun w-get-module-handle ()
  "Look up a module by narrow name, using the executable for NULL and setting error 126 on failure."
  (let ((name (%w-arg 0)))
    (if (eql name 0)
        (w-module/base (w-exe))
        (let ((m (w-module-named (w-string name))))
          (if m (w-module/base m) (progn (setf (win32/last-error *w*) 126) 0))))))

(defun w-get-module-file-name ()
  "Copy a module's narrow path into the caller's buffer, reporting error 122 and the buffer size on
truncation."
  (let* ((handle (%w-arg 0))
         (m (if (eql handle 0) (w-exe) (w-module-at handle)))
         (size (w-uint 2)))
    (if (or (null m) (= size 0))
        0
        (let ((path (w-octets (w-module/path m))))
          (if (< (length path) size)
              (progn (w-put-cstring (%w-arg 1) path) (length path))
              (progn (w-put-cstring (%w-arg 1) (subseq path 0 (1- size))) (setf (win32/last-error *w*) 122) size))))))

(defun w-get-proc-address ()
  "Resolve an export by name or ordinal, setting error 127 and returning zero if it cannot be
found."
  (let* ((m (w-module-at (%w-arg 0))) (name (%w-arg 1)))
    (or (and m (w-export m (if (< name #x10000) name (w-string name))))
        (progn (setf (win32/last-error *w*) 127) 0))))

(defun w-get-last-error ()
  "Return the current program's saved Win32 error code, the TEB's."
  (w-u32 (+ +w-teb+ #x68)))
(defun w-set-last-error ()
  "Replace the saved Win32 error code with the caller's unsigned 32-bit value."
  (setf (win32/last-error *w*) (w-uint 0)) 0)
(defun w-current-process ()
  "Return the all-ones pseudo-handle for the current Windows process."
  #xFFFFFFFFFFFFFFFF)
(defun w-pid ()
  "Return the DJOS process identifier assigned to the running Windows program."
  (process/pid *w-process*))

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
  "Suspend the caller for the requested unsigned number of milliseconds, or until Ctrl-C or the end of
the program (D150)."
  (let ((milliseconds (w-uint 0)))
    (if (= milliseconds 0)
        (thread-yield)
        (task-wait *w-block* (if (= milliseconds #xFFFFFFFF) nil (deadline-after (* milliseconds 1000000)))
                   (lambda () nil)))
    0))
(defun w-terminate-process ()
  "Flush the current program's files and terminate it with the supplied exit code, ignoring the
process handle."
  (w-close-all) (w-exit-with (w-uint 1)) 1)
(defun w-set-unhandled-exception-filter ()
  "Replace the program's unhandled-exception filter and return its previous address."
  (prog1 (win32/filter *w*) (setf (win32/filter *w*) (%w-arg 0))))

(defun w-tls-alloc ()
  "Append a zero-initialized TLS slot to the program's vector and return its index."
  (vector-push-extend 0 (win32/tls-values *w*))
  (1- (length (win32/tls-values *w*))))
(defun w-tls-get-value ()
  "Read the requested TLS slot, returning zero for an out-of-range index."
  (let ((v (win32/tls-values *w*)) (i (w-uint 0)))
    (if (< i (length v)) (aref v i) 0)))
(defun w-tls-set-value ()
  "Store a word in an existing TLS slot and return one, or zero for an invalid index."
  (let ((v (win32/tls-values *w*)) (i (w-uint 0)))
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
         (old (let ((v (vma-at process start))) (if v (vma/protection v) 3))))
    (call-with-mutex (process/memory-lock process)
                     (lambda ()
                       (let ((v (vma-at process start)))
                         (vma-add process start end protection (and v (vma/source v))))
                       (protect-pages (process/space process) start end protection)))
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
      (put-u64 b 8 (vma/start v))
      (put-u32 b 16 (w-page-protection (vma/protection v))))
    (put-u64 b 24 (if v (- (vma/end v) page) 4096))
    (put-u32 b 32 (if v #x1000 #x10000))
    (put-u32 b 36 (if v (w-page-protection (vma/protection v)) 1))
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
  (w-console-write (gethash (+ +w-data+ +w-iob+ 96) (win32/files *w*))
                    (w-octets (format nil "~&~A: ~A~%" (or (w-string (%w-arg 2)) "Error") (or (w-string (%w-arg 1)) ""))))
  1)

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
    ("kernel32.dll" "QueryPerformanceCounter" :int w-query-performance-counter)
    ("kernel32.dll" "QueryPerformanceFrequency" :int w-query-performance-frequency)
    ("kernel32.dll" "RtlAddFunctionTable" :int w-one)
    ("kernel32.dll" "RtlDeleteFunctionTable" :int w-one)
    ("kernel32.dll" "RtlCaptureContext" :int w-zero)
    ("kernel32.dll" "RtlLookupFunctionEntry" :int w-zero)
    ("kernel32.dll" "RtlVirtualUnwind" :int w-zero)
    ("kernel32.dll" "SetUnhandledExceptionFilter" :int w-set-unhandled-exception-filter)
    ("kernel32.dll" "UnhandledExceptionFilter" :int w-zero)
    ("kernel32.dll" "Sleep" :int w-sleep)
    ("kernel32.dll" "TerminateProcess" :int w-terminate-process)
    ("kernel32.dll" "TlsAlloc" :int w-tls-alloc)
    ("kernel32.dll" "TlsGetValue" :int w-tls-get-value)
    ("kernel32.dll" "TlsSetValue" :int w-tls-set-value)
    ("kernel32.dll" "VirtualProtect" :int w-virtual-protect)
    ("kernel32.dll" "VirtualQuery" :int w-virtual-query)
    ("user32.dll" "MessageBoxA" :int w-message-box)
    ("msvcrt.dll" "__dllonexit" :int w-first-argument)
    ("msvcrt.dll" "_onexit" :int w-on-exit)
    ("msvcrt.dll" "atexit" :int w-at-exit)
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
    ("msvcrt.dll" "_initterm" :code :initterm)
    ("msvcrt.dll" "qsort" :code :qsort)
    ("msvcrt.dll" "_lock" :int w-zero)
    ("msvcrt.dll" "_unlock" :int w-zero)
    ("msvcrt.dll" "_errno" :int w-errno-address)
    ("msvcrt.dll" "exit" :callback w-exit-running-functions)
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
argument's bits) and an int; :MATH2 takes two doubles (D150); :CODE is ring-3 code (the function's name is its entry in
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
                (if (eq kind :math2)
                    '(#x66 #x49 #x0F #x7E #xC2 #x66 #x48 #x0F #x7E #xCA) ; movq r10, xmm0; movq rdx, xmm1
                    '(#x4C #x8B #xD1)))          ; mov r10, rcx
            (list #xB8) i                        ; mov eax, index
            '(#x0F #x05)                         ; syscall
            (if (member kind '(:double :ldexp :math2))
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
        (let ((m (or (find dll modules :key #'w-module/name :test #'string=)
                     (let ((m (make-w-module dll (concatenate 'string "C:\\Windows\\System32\\" dll)
                                              (+ +w-system-base+ #x800 (* 16 (incf k))) 0)))
                       (setf (w-module/system m) t (w-module/dll m) t)
                       (push m modules)
                       m))))
          (setf (gethash (second (aref *w-functions* index)) (w-module/exports m)) (w-system-address index)))))
    (nreverse modules)))

