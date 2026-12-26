;;; -*- mode: lisp; -*-
;;;; What a console program asks Windows itself (D150; split from win32-crt.lisp): error messages, SHELL32, the machine,
;;;; and the version of Windows.

(in-package "DJOS-SYSTEM")

;;; ---- messages

(defparameter +w-error-texts+
  '((258 . "The wait operation timed out.")
    (231 . "All pipe instances are busy.")
    (995 . "The I/O operation has been aborted because of either a thread exit or an application request.")
    (996 . "Overlapped I/O event is not in a signaled state.")
    (997 . "Overlapped I/O operation is in progress.")
    (1168 . "Element not found.")
    (1225 . "The remote computer refused the network connection.")
    (10004 . "A blocking operation was interrupted by a call to WSACancelBlockingCall.")
    (10013 . "An attempt was made to access a socket in a way forbidden by its access permissions.")
    (10014 . "The system detected an invalid pointer address in attempting to use a pointer argument in a call.")
    (10022 . "An invalid argument was supplied.")
    (10035 . "A non-blocking socket operation could not be completed immediately.")
    (10038 . "An operation was attempted on something that is not a socket.")
    (10040 . "A message sent on a datagram socket was larger than the internal message buffer or some other network limit, or the buffer used to receive a datagram into was smaller than the datagram itself.")
    (10045 . "The attempted operation is not supported for the type of object referenced.")
    (10047 . "An address incompatible with the requested protocol was used.")
    (10048 . "Only one usage of each socket address (protocol/network address/port) is normally permitted.")
    (10049 . "The requested address is not valid in its context.")
    (10050 . "A socket operation encountered a dead network.")
    (10051 . "A socket operation was attempted to an unreachable network.")
    (10053 . "An established connection was aborted by the software in your host machine.")
    (10054 . "An existing connection was forcibly closed by the remote host.")
    (10056 . "A connect request was made on an already connected socket.")
    (10057 . "A request to send or receive data was disallowed because the socket is not connected and (when sending on a datagram socket using a sendto call) no address was supplied.")
    (10058 . "A request to send or receive data was disallowed because the socket had already been shut down in that direction with a previous shutdown call.")
    (10060 . "A connection attempt failed because the connected party did not properly respond after a period of time, or established connection failed because connected host has failed to respond.")
    (10061 . "No connection could be made because the target machine actively refused it.")
    (10065 . "A socket operation was attempted to an unreachable host.")
    (11001 . "No such host is known.")
    (11004 . "The requested name is valid, but no data of the requested type was found.")
    (0 . "The operation completed successfully.") (1 . "Incorrect function.") (2 . "The system cannot find the file specified.")
    (3 . "The system cannot find the path specified.") (5 . "Access is denied.") (6 . "The handle is invalid.")
    (8 . "Not enough memory resources are available to process this command.") (18 . "There are no more files.")
    (50 . "The request is not supported.") (80 . "The file exists.") (87 . "The parameter is incorrect.") (109 . "The pipe has been ended.")
    (122 . "The data area passed to a system call is too small.") (126 . "The specified module could not be found.")
    (127 . "The specified procedure could not be found.") (145 . "The directory is not empty.")
    (183 . "Cannot create a file when that file already exists.") (193 . "%1 is not a valid Win32 application.")
    (203 . "The system could not find the environment option that was entered.") (232 . "The pipe is being closed.")
    (267 . "The directory name is invalid."))
  "The system's messages for the errors these functions set.")

(defun w-insert-message (format insert)
  "FORMAT with FormatMessage's inserts: %1!format! by INSERT (a function of the number and the printf
conversion, NIL without one), %n a new line, %0 the end, %% and %c the character."
  (let ((i 0) (n (length format)))
    (with-output-to-string (out)
      (do () ((>= i n))
        (let ((c (char format i)) (next (if (< (1+ i) n) (char format (1+ i)) nil)))
          (cond ((or (char/= c #\%) (null next)) (write-char c out) (incf i))
                ((char= next #\0) (setq i n))
                ((char= next #\n) (write-char #\Return out) (write-char #\Newline out) (incf i 2))
                ((char= next #\r) (write-char #\Return out) (incf i 2))
                ((digit-char-p next)
                 (let* ((end (or (position-if-not #'digit-char-p format :start (1+ i) :end (min n (+ i 3))) (min n (+ i 3))))
                        (number (parse-integer format :start (1+ i) :end end)))
                   (let ((close (and (< end n) (char= (char format end) #\!) (position #\! format :start (1+ end)))))
                     (write-string (funcall insert number (and close (subseq format (1+ end) close))) out)
                     (setq i (if close (1+ close) end)))))
                (t (write-char next out) (incf i 2))))))))

(define-win32-both w-format-message ("kernel32.dll" ("FormatMessageA") ("FormatMessageW")) ((flags :uint) source (id :uint) nil buffer (size :uint) arguments)
  "A message from the caller's text or for a system error, with its inserts."
  (let* ((from-string (logtest flags #x400))
         (text (cond (from-string (w-text source wide?))
                     ((and (logtest flags #x1000) (assoc id +w-error-texts+))
                      (format nil "~A~C~C" (cdr (assoc id +w-error-texts+)) #\Return #\Newline))
                     (t nil)))
         (words (cond ((= arguments 0) 0) ((logtest flags #x2000) arguments) (t (w-u64 arguments))))
         (message (and text
                       (if (or (logtest flags #x200) (= words 0))
                           (if from-string text (w-insert-message text (lambda (k conversion) (declare (ignore conversion)) (format nil "%~D" k))))
                           (w-insert-message text
                                             (lambda (k conversion)
                                               (w-octets-units
                                                (w-format (w-octets (concatenate 'string "%" (or conversion "s")))
                                                          (w-va-list (+ words (* 8 (1- k)))) (if wide? :utf-8 nil)))))))))
    (cond ((null message) (w-fail 317))
          ((logtest flags #x100)          ; FORMAT_MESSAGE_ALLOCATE_BUFFER
           (w-put-u64 buffer (w-new-text message wide?)) (length message))
          (t (if wide? (w-return-message message buffer size) (w-return-narrow message buffer size))))))
(defun w-return-message (message buffer size)
  "Give MESSAGE in the wide BUFFER of SIZE: its length, or zero with error 122."
  (cond ((< (length message) size) (w-put-wstring buffer message) (length message)) (t (w-fail 122))))

;;; ---- the shell

(define-win32 w-command-line-to-argv ("shell32.dll" "CommandLineToArgvW") ((line :wide) count) "A command line's arguments: one block with their pointers and texts."
  (let* ((words (if (string= line "") (list (w-module/path (w-exe))) (w-parse-command-line line)))
         (at (* 8 (1+ (length words)))) (address (w-allocate (+ at (* 2 (fold-left (lambda (sum s) (+ sum 1 (length s))) 0 words))))))
    (for-each-from 0 1 words
      (lambda (k word)
        (w-put-u64 (+ address (* 8 k)) (+ address at))
        (w-put-wstring (+ address at) word)
        (incf at (* 2 (1+ (length word))))))
    (w-put-u64 (+ address (* 8 (length words))) 0)
    (w-put-u32 count (length words))
    address))
(define-win32 w-sh-get-file-info ("shell32.dll" "SHGetFileInfoW") ((name :wide) nil nil nil (flags :uint)) "With SHGFI_EXETYPE, a program's signature, its subsystem version above it when it has windows; else zero."
  (let* ((key (and (logtest flags #x2000) (w-find-file name))) (b (and key (w-file-octets key)))
         (pe (and b (> (length b) 256) (= (u16 b 0) #x5A4D) (little-endian-u32 b #x3C))))
    (cond ((not (and pe (< (+ pe 96) (length b)) (= (little-endian-u32 b pe) #x4550))) 0)
          ((= (u16 b (+ pe 24 68)) 2) (logior #x4550 (ash (logior (ash (u16 b (+ pe 24 48)) 8) (u16 b (+ pe 24 50))) 16)))
          (t #x4550))))
(define-win32 w-find-executable ("shell32.dll" "FindExecutableW") ((name :wide) (directory :wide) result) "A program's path; 31 (no association) for another file, 2 for none."
  (let ((path (w-search-path name (if directory (cons directory (w-search-directories)) (w-search-directories)) ".exe")))
    (cond ((null path) 2)
          ((search ".exe" path :test #'char-equal) (w-put-wstring result path) 33)
          (t 31))))

(defun w-delete-tree (key)
  "Delete the file or directory KEY, a DJOS path, and what is in it; true."
  (cond ((path-directory? key)
         (dolist (name (w-directory-names key)) (w-delete-tree (concatenate 'string (directory-key key) name)))
         (ignore-errors (delete-directory (directory-key key))))
        (t (delete-file key)))
  t)
(define-win32 w-sh-file-operation ("shell32.dll" "SHFileOperationW") (operation) "FO_DELETE (3), directories' contents too: zero, or an error."
  (let ((key (w-find-path (w-wstring (w-u64 (+ operation 16))))))
    (cond ((/= (w-u32 (+ operation 8)) 3) 120) ((null key) 2) ((eql (w-changing (w-delete-tree key)) 1) 0) (t 5))))
(define-win32 w-reg-no-more ("advapi32.dll" "RegEnumKeyExW" "RegEnumValueW") () "No more items: the registry here is not listed." 259)
(define-win32 w-reg-not-there ("advapi32.dll" "RegDeleteKeyW" "RegDeleteValueW" "RegDeleteTreeW") () "File not found: nothing is deleted from the registry." 2)
(define-win32 w-no-security ("advapi32.dll" "GetFileSecurityW" "GetSecurityDescriptorOwner" "LookupAccountSidW" "OpenProcessToken" "OpenThreadToken" "GetTokenInformation")
    () "Fail with error 50: files and processes have no Windows security here." (w-fail 50))

;;; ---- what a program can ask of the machine and is told little about

(define-win32 w-unsupported ("kernel32.dll" "OpenProcess" "OpenThread" "GetFileInformationByHandleEx" "SetFileInformationByHandle" "DeviceIoControl"
                             "CreateSymbolicLinkW" "CreateHardLinkW" "SetVolumeLabelW" "GetConsoleScreenBufferInfoEx" "GetCurrentConsoleFont" "GetCurrentConsoleFontEx"
                             "AllocConsole" "AttachConsole" "FreeConsole" "GenerateConsoleCtrlEvent" "PeekConsoleInputW" "PeekConsoleInputA" "CreateToolhelp32Snapshot" "ReadDirectoryChangesW" "FindResourceW" "FindResourceExW")
    () "Fail with error 50 (not supported): these have no counterpart." (w-fail 50))
(define-win32 w-affinity ("kernel32.dll" "GetProcessAffinityMask") (nil process-mask system-mask) "The program may use every processor."
  (let ((mask (1- (ash 1 (min 64 (w-processors)))))) (w-put-u64 process-mask mask) (w-put-u64 system-mask mask) 1))
(define-win32 w-process-times ("kernel32.dll" "GetProcessTimes" "GetThreadTimes") (nil created ended system user) "Zero times but now for the start."
  (w-put-u64 created (w-filetime)) (w-put-u64 ended 0) (w-put-u64 system 0) (w-put-u64 user 0) 1)
(define-win32 w-memory-status ("kernel32.dll" "GlobalMemoryStatusEx") (result) "2 GiB, half of them free."
  (w-put-u32 (+ result 4) 50)
  (for-each-in-range 8 56
    (lambda (o)
      (w-put-u64 (+ result o) (ash 1 31))
      (w-put-u64 (+ result o 8) (ash 1 30)))
    16)
  (w-put-u64 (+ result 56) 0) 1)
(define-win32 w-drive-strings ("kernel32.dll" "GetLogicalDriveStringsW") ((size :uint) buffer) "Drive C:." (when (> size 4) (w-write buffer (w-wide-octets (format nil "C:\\~C" (code-char 0))))) 4)
(define-win32 w-image-name ("kernel32.dll" "QueryFullProcessImageNameW") (nil nil buffer size) "The program's path."
  (let ((path (w-module/path (w-exe)))) (cond ((< (length path) (w-u32 size)) (w-put-wstring buffer path) (w-put-u32 size (length path)) 1) (t (w-fail 122)))))
(define-win32 w-mul-div ("kernel32.dll" "MulDiv") ((a :int) (b :int) (c :int)) "A times B over C, rounded." (if (= c 0) -1 (round (* a b) c)))

;;; ---- the version of Windows, compared

(define-win32 w-ver-set-condition-mask ("kernel32.dll" "VerSetConditionMask") (mask (type :uint) (condition :uint))
  "MASK with CONDITION (3 bits) for each VER_ field of TYPE, at three times the field's bit's position."
  (let ((mask (ldb (byte 64 0) mask)))
    (dotimes (bit 8 mask)
      (when (logbitp bit type) (setq mask (dpb condition (byte 3 (* 3 bit)) mask))))))
(defun w-version-compare? (ours theirs condition)
  "Whether OURS stands to THEIRS (lists compared in order) as the VER_ CONDITION says."
  (let ((order (do ((a ours (rest a)) (b theirs (rest b))) ((or (null a) (/= (first a) (first b))) (cond ((null a) 0) ((< (first a) (first b)) -1) (t 1))))))
    (case condition (1 (= order 0)) (2 (> order 0)) (3 (>= order 0)) (4 (< order 0)) (5 (<= order 0)) (t nil))))
(define-win32-both w-verify-version-info ("kernel32.dll" ("VerifyVersionInfoA") ("VerifyVersionInfoW")) (info (type :uint) mask)
  "Compare Windows 10.0.19045, workstation, no service pack, with the OSVERSIONINFOEX's fields TYPE names, by the
conditions of MASK: major, minor and service pack together, by the first condition given, the others alone."
  (let* ((mask (ldb (byte 64 0) mask))
         (sp (if wide? 276 148))
         (fields (list (list 2 10 (w-u32 (+ info 4))) (list 1 0 (w-u32 (+ info 8)))
                       (list #x20 0 (w-u16 (+ info sp))) (list #x10 0 (w-u16 (+ info sp 2)))))
         (chosen (remove-if-not (lambda (f) (logtest type (first f))) fields))
         (condition-of (lambda (bit) (ldb (byte 3 (* 3 (1- (integer-length bit)))) mask)))
         (ok (and (or (null chosen)
                      (w-version-compare? (mapcar #'second chosen) (mapcar #'third chosen) (funcall condition-of (first (first chosen)))))
                  (or (not (logtest type 4)) (w-version-compare? '(19045) (list (w-u32 (+ info 12))) (funcall condition-of 4)))
                  (or (not (logtest type 8)) (w-version-compare? '(2) (list (w-u32 (+ info 16))) (funcall condition-of 8)))
                  (or (not (logtest type #x80)) (w-version-compare? '(1) (list (aref (w-read (+ info sp 6) 1) 0)) (funcall condition-of #x80))))))
    (if ok 1 (w-fail 1150 0))))
