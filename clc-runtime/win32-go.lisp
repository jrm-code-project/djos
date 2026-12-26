;;; -*- mode: lisp; -*-
;;;; What Go's runtime asks of the system besides asynchronous I/O (D152; split from win32-async.lisp).

(in-package "DJOS-SYSTEM")

;;; ---- what Go's runtime asks of the system besides

(define-win32 w-nt-query-file ("ntdll.dll" "NtQueryInformationFile") (handle block information (length :uint) (class :uint))
  "FileModeInformation (16): a socket's or a pipe's operations may be overlapped, a file's and the console's are
synchronous (FILE_SYNCHRONOUS_IO_NONALERT); FilePositionInformation (14)."
  (let ((object (w-handle-object handle)))
    (flet ((answer (bytes) (w-write information bytes) (w-put-u64 block 0) (w-put-u64 (+ block 8) (length bytes)) 0)
           (word (n size) (let ((b (make-array size :element-type '(unsigned-byte 8) :initial-element 0))) (put-u32 b 0 (ldb (byte 32 0) n)) (when (= size 8) (put-u32 b 4 (ash n -32))) b)))
      (cond ((null object) +w-status-invalid-handle+)
            ((and (= class 16) (>= length 4)) (answer (word (if (or (w-socket? object) (and (w-file? object) (eq (w-file/console object) :afd))) 0 #x20) 4)))
            ((and (= class 14) (>= length 8) (w-file? object)) (answer (word (w-file/position object) 8)))
            ((< length 4) #xC0000004)
            (t #xC0000003)))))
(define-win32 w-protocol-by-name ("ws2_32.dll" "getprotobyname") ((name :narrow))
  "The protocols by name: a PROTOENT for tcp, udp, icmp or ip, kept in the data page's scratch; else NULL."
  (let ((number (cdr (assoc name '(("ip" . 0) ("icmp" . 1) ("tcp" . 6) ("udp" . 17) ("ipv6" . 41) ("icmpv6" . 58)) :test #'string-equal))))
    (cond ((null number) (w-fail 11004))
          (t (let ((entry (w-allocate 64 t)))
               (w-put-cstring (+ entry 32) (w-octets (string-downcase name)))
               (w-put-u64 entry (+ entry 32)) (w-put-u64 (+ entry 8) (+ entry 24)) (w-put-u64 (+ entry 24) 0)
               (w-put-u32 (+ entry 16) number)
               entry)))))

(define-win32 w-error-mode ("kernel32.dll" "GetErrorMode") () "No error boxes are shown." 3)
(define-win32 w-wer-flags ("kernel32.dll" "WerSetFlags" "WerGetFlags") () "There is no error reporting: S_OK." 0)
(define-win32 w-priority-boost ("kernel32.dll" "SetProcessPriorityBoost") () "Priorities have no effect." 1)
(define-win32 w-thread-context-refused ("kernel32.dll" "GetThreadContext" "SetThreadContext") ()
  "Another thread's registers cannot be had, since it cannot be suspended while it runs (SuspendThread)." (w-fail 5))
(define-win32 w-fail-fast ("kernel32.dll" "RaiseFailFastException") () "End the program at once, as an unhandled exception would."
  (w-exit-process-with #xC0000602))
(define-win32 w-current-peb ("ntdll.dll" "RtlGetCurrentPeb") () "The PEB's address." +w-peb+)
(define-win32 w-time-period ("winmm.dll" "timeBeginPeriod" "timeEndPeriod") () "The timer runs at 1000 Hz anyway: TIMERR_NOERROR." 0)
(define-win32 w-power-notification ("powrprof.dll" "PowerRegisterSuspendResumeNotification") (nil nil result)
  "The machine is not suspended under a program: a handle that hears nothing."
  (w-put-u64 result 1) 0)
(define-win32 w-power-notification-end ("powrprof.dll" "PowerUnregisterSuspendResumeNotification") () "Nothing to stop." 0)
