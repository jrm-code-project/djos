;;; -*- mode: lisp; -*-
;;;; win32-console.lisp -- what console programs need of KERNEL32 beyond D122's functions (D150):
;;;; handles, files and directories, pipes, the console, child processes, memory and the system.
;;;; Part of the Win32 runtime begun in win32.lisp.  A function is declared with its imports and its
;;;; arguments' types by DEFINE-WIN32; win32-crt.lisp, the last file, puts all of them in *W-FUNCTIONS*.

(in-package "DJOS-SYSTEM")

(defvar *w-more-functions* '() "The entries DEFINE-WIN32 made, as +W-FUNCTIONS+ has them, the last first.")

(defmacro define-win32 (name (dll &rest imports) arguments documentation &body body)
  "Defines the function NAME that does the DLL's functions IMPORTS (names; a keyword before them is their
kind in +W-FUNCTIONS+, :INT unless given).  ARGUMENTS are the C arguments in order: a symbol is the 64-bit
word; (symbol type) is an :INT, a :UINT, a :WIDE or a :NARROW string (NIL for a null pointer) or a :DOUBLE;
NIL skips one.  The body's value is the function's result."
  (let ((kind (if (keywordp (first imports)) (first imports) :int))
        (imports (if (keywordp (first imports)) (rest imports) imports))
        (bindings '()) (k -1))
    (dolist (argument arguments)
      (incf k)
      (when argument
        (push (if (symbolp argument)
                  `(,argument (%w-arg ,k))
                  (list (first argument)
                        (ecase (second argument)
                          (:int `(w-int ,k))
                          (:uint `(w-uint ,k))
                          (:wide `(w-wstring (%w-arg ,k)))
                          (:narrow `(w-string (%w-arg ,k)))
                          (:double `(w-double-bits (%w-arg ,k))))))
              bindings)))
    `(progn
       (defun ,name () ,documentation (let* ,(reverse bindings) ,@body))
       (dolist (import ',imports) (push (list ,dll import ,kind ',name) *w-more-functions*)))))

;;; ---- results and errors

(defun w-fail (code &optional (result 0))
  "Set the program's last error to CODE and return RESULT, a failure's."
  (setf (win32/last-error *w*) code) result)

(defconstant +w-invalid-handle+ #xFFFFFFFFFFFFFFFF "INVALID_HANDLE_VALUE, and a call's failure as -1.")

(defun w-truth (value)
  "A BOOL: one when VALUE is true, else zero."
  (if value 1 0))

(defun w-return-wide (string buffer size)
  "Give STRING in the wide BUFFER of SIZE characters, as GetFullPathNameW does: the length, or with
error 122 the size needed when it does not fit."
  (cond ((< (length string) size) (w-put-wstring buffer string) (length string))
        (t (w-fail 122 (1+ (length string))))))

(defun w-return-narrow (string buffer size)
  "W-RETURN-WIDE for a narrow buffer of SIZE bytes."
  (cond ((< (length string) size) (w-put-cstring buffer (w-octets string)) (length string))
        (t (w-fail 122 (1+ (length string))))))

(defun w-put-when (address value)
  "Store VALUE as 32 bits at ADDRESS unless that is a null pointer."
  (unless (eql address 0) (w-put-u32 address value)))

;;; ---- handles

(defun w-add-handle (object)
  "A new handle of OBJECT in the running program."
  (let ((handle (win32/next-handle *w*)))
    (setf (win32/next-handle *w*) (+ handle 4)
          (gethash handle (win32/handles *w*)) (if (w-file? object) (w-file-keep object) object))
    handle))

(defun w-handle-object (handle)
  "The object of HANDLE: a W-FILE, a PROCESS, (:THREAD . process), an event or a mutex; the running
program for its pseudo-handle -1, or NIL."
  (if (eql (ldb (byte 64 0) handle) +w-invalid-handle+)
      *w-process*
      (gethash (ldb (byte 32 0) handle) (win32/handles *w*))))

(defun w-handle-file (handle)
  "The W-FILE of HANDLE, or NIL with error 6 (invalid handle)."
  (let ((object (w-handle-object handle)))
    (if (w-file? object) object (w-fail 6 nil))))

(defun w-file-handle (file)
  "A handle of FILE: the one the program has, else a new one."
  (maphash (lambda (handle object) (when (eq object file) (return-from w-file-handle handle))) (win32/handles *w*))
  (w-add-handle file))

(defun w-release-handles (w)
  "The program W has ended: its handles and descriptors close, so that the readers of its pipes see their
end."
  (maphash (lambda (handle object) (declare (ignore handle)) (when (w-file? object) (w-file-drop object)))
           (win32/handles w))
  (clrhash (win32/handles w))
  (let ((table (win32/descriptors w)))
    (dotimes (fd (length table))
      (let ((file (aref table fd)))
        (when file (setf (aref table fd) nil) (w-file-drop file))))))

(define-win32 w-close-handle ("kernel32.dll" "CloseHandle" "FindClose") (handle)
  "Close a handle; a file's bytes are stored."
  (let ((object (w-handle-object handle)))
    (cond ((null object) (w-fail 6))
          (t (when (w-file? object) (w-file-drop object))
             (remhash (ldb (byte 32 0) handle) (win32/handles *w*))
             1))))

(define-win32 w-duplicate-handle ("kernel32.dll" "DuplicateHandle") (nil handle nil result nil nil (options :uint))
  "Make another handle of the same object, closing the first when the options have DUPLICATE_CLOSE_SOURCE."
  (let ((object (w-handle-object handle)))
    (cond ((null object) (w-fail 6))
          (t (w-put-u64 result (w-add-handle object))
             (when (logtest options 1) (w-close-handle-value handle))
             1))))

(defun w-close-handle-value (handle)
  "Close HANDLE, a value rather than the call's argument."
  (let ((object (w-handle-object handle)))
    (when (w-file? object) (w-file-drop object))
    (remhash (ldb (byte 32 0) handle) (win32/handles *w*))))

(defun w-standard-index (selector)
  "Which standard handle STD_INPUT_HANDLE (-10), STD_OUTPUT_HANDLE or STD_ERROR_HANDLE names: 0, 1 or 2."
  (let ((k (- #xFFFFFFF6 selector))) (and (<= 0 k 2) k)))

(define-win32 w-get-std-handle ("kernel32.dll" "GetStdHandle") ((selector :uint))
  "Return a standard handle, or INVALID_HANDLE_VALUE for an unknown selector."
  (let ((k (w-standard-index selector)))
    (if k (nth k (win32/standard *w*)) (w-fail 6 +w-invalid-handle+))))

(define-win32 w-set-std-handle ("kernel32.dll" "SetStdHandle") ((selector :uint) handle)
  "Replace a standard handle, which the programs started after inherit."
  (let ((k (w-standard-index selector)))
    (cond ((null k) (w-fail 6))
          (t (setf (nth k (win32/standard *w*)) (ldb (byte 32 0) handle)) 1))))

(define-win32 w-handle-information ("kernel32.dll" "SetHandleInformation") ()
  "Accept a handle's flags: which handles a child inherits is decided by its STARTUPINFO here."
  1)

;;; ---- files

(defconstant +w-attribute-directory+ #x10 "FILE_ATTRIBUTE_DIRECTORY.")
(defconstant +w-attribute-archive+ #x20 "FILE_ATTRIBUTE_ARCHIVE, a plain file's.")

(defun w-date-filetime (date)
  "The FILETIME of the universal time DATE, or zero for an unknown (zero) one."
  (if (= date 0) 0 (* (+ date 9435484800) 10000000)))

(defun w-open-file (name access disposition directory-allowed)
  "CreateFile's work: a W-FILE for the Windows path NAME, or NIL with the last error set."
  (let ((writable (logtest access #x50000116)))   ; GENERIC_WRITE or _ALL, FILE_WRITE_DATA, _APPEND_DATA, ...
    (cond
      ((w-null-device? name) (make-w-file nil :null))
      ((member name '("CONIN$" "CON") :test #'string-equal)
       (make-w-file nil (if (and writable (not (logtest access #x80000000))) :output :input)))
      ((string-equal name "CONOUT$") (make-w-file nil :output))
      (t
       (multiple-value-bind (key directory) (w-find-path name)
         (cond
           ((and directory (not directory-allowed)) (w-fail 5 nil))
           (directory (make-w-file key :directory))
           ((and key (= disposition 1)) (w-fail 80 nil))
           ((and (null key) (member disposition '(3 5)))
            (w-fail (if (w-new-path name) 2 3) nil))
           (t
            (let ((path (or key (w-new-path name))) (truncate (or (null key) (member disposition '(2 5)))))
              (if (null path)
                  (w-fail 3 nil)
                  (let ((file (make-w-file path nil)))
                    (setf (w-file/data file) (octet-buffer (if truncate '#() (w-file-octets path)))
                          (w-file/writable file) writable
                          (w-file/append file) (and (logtest access 4) (not (logtest access #x40000002)))
                          (w-file/dirty file) truncate)
                    (setf (win32/last-error *w*) (if (and key (member disposition '(2 4))) 183 0))
                    (handler-case (progn (w-file-store file) file)
                      (error () (w-fail 5 nil)))))))))))))

(define-win32 w-create-file ("kernel32.dll" "CreateFileW")
    ((name :wide) (access :uint) nil nil (disposition :uint) (flags :uint))
  "Open or make a file, a directory (with FILE_FLAG_BACKUP_SEMANTICS) or a console device."
  (let ((file (w-open-file name access disposition (logtest flags #x02000000))))
    (if file (w-add-handle file) +w-invalid-handle+)))

(define-win32 w-create-file-a ("kernel32.dll" "CreateFileA")
    ((name :narrow) (access :uint) nil nil (disposition :uint) (flags :uint))
  "CreateFileW with a narrow name."
  (let ((file (w-open-file name access disposition (logtest flags #x02000000))))
    (if file (w-add-handle file) +w-invalid-handle+)))

(defun w-terminal-of (file)
  "The terminal that the console FILE is, or NIL: the program's output is redirected, or FILE is no
console's."
  (and file (member (w-file/console file) '(:input :output :error)) (process/terminal *w-process*)))

(defun w-crlf (octets)
  "OCTETS, a line from the terminal, with its LF as CR LF, as a console handle reads it."
  (let ((n (length octets)))
    (if (and (> n 0) (= (aref octets (1- n)) 10))
        (concatenate '(vector (unsigned-byte 8)) (subseq octets 0 (1- n)) '(13 10))
        octets)))

(defun w-handle-read (file count)
  "What ReadFile gives of FILE, COUNT octets at most: a terminal's line ends in CR LF."
  (let ((terminal (w-terminal-of file)))
    (if (and terminal (logtest (tty/lflag terminal) +icanon+))
        (w-crlf (w-file-read file (max 1 (1- count))))
        (w-file-read file count))))

(define-win32 w-read-file ("kernel32.dll" "ReadFile") (handle buffer (count :uint) result)
  "Read bytes at a file's position, from a pipe or from the console; zero bytes and success at the end, but
error 109 at the end of a pipe."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          (t (let ((v (w-handle-read file count)))
               (when (> (length v) 0) (w-write buffer v))
               (w-put-when result (length v))
               (if (and (= (length v) 0) (> count 0) (eq (w-file/console file) :pipe-read)) (w-fail 109) 1))))))

(define-win32 w-write-file ("kernel32.dll" "WriteFile" "WriteConsoleA") (handle buffer (count :uint) result)
  "Write bytes at a file's position, into a pipe or on the console."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          (t (let ((n (w-file-write file (w-read buffer count))))
               (w-put-when result (max n 0))
               (if (< n 0) (w-fail (if (pipe? (w-file/data file)) 232 5)) 1))))))

(define-win32 w-nt-write-file ("ntdll.dll" "NtWriteFile") (handle nil nil nil status buffer (count :uint) offset)
  "NtWriteFile, synchronous: the status block gets the status and the count."
  (let ((file (w-handle-file handle)))
    (when (and file (/= offset 0) (null (w-file/console file))) (w-file-seek file (w-u64 offset) 0))
    (let ((n (if file (w-file-write file (w-read buffer count)) -1)))
      (w-put-u64 status (if (< n 0) #xC0000008 0))
      (w-put-u64 (+ status 8) (max n 0))
      (if (< n 0) #xC0000008 0))))

(define-win32 w-nt-read-file ("ntdll.dll" "NtReadFile") (handle nil nil nil status buffer (count :uint) offset)
  "NtReadFile, synchronous: STATUS_END_OF_FILE at the end."
  (let ((file (w-handle-file handle)))
    (when (and file (/= offset 0) (null (w-file/console file))) (w-file-seek file (w-u64 offset) 0))
    (let* ((v (if file (w-handle-read file count) '#()))
           (code (cond ((null file) #xC0000008) ((and (= (length v) 0) (> count 0)) #xC0000011) (t 0))))
      (when (> (length v) 0) (w-write buffer v))
      (w-put-u64 status code)
      (w-put-u64 (+ status 8) (length v))
      code)))

(define-win32 w-nt-status-error ("ntdll.dll" "RtlNtStatusToDosError") ((status :uint))
  "The Win32 error of an NTSTATUS these functions give."
  (case status (0 0) (#xC0000008 6) (#xC0000011 38) (#xC0000022 5) (#xC0000034 2) (t 317)))

(defun w-file-length (file)
  "The bytes in FILE, zero for a console or a pipe."
  (let ((data (w-file/data file))) (if (vectorp data) (length data) 0)))

(define-win32 w-set-file-pointer ("kernel32.dll" "SetFilePointer") (handle (low :int) high (method :uint))
  "Move a file's position by a 32-bit distance, or a 64-bit one with its high half at HIGH; the new
position's low half."
  (let ((file (w-handle-file handle)))
    (if (null file)
        #xFFFFFFFF
        (let* ((distance (if (= high 0) low (+ (ash (w-s32 (w-u32 high)) 32) (ldb (byte 32 0) low))))
               (to (w-file-seek file distance method)))
          (cond ((< to 0) (w-fail 131 #xFFFFFFFF))
                (t (w-put-when high (ash to -32)) (setf (win32/last-error *w*) 0) (ldb (byte 32 0) to)))))))

(define-win32 w-set-file-pointer-ex ("kernel32.dll" "SetFilePointerEx") (handle distance result (method :uint))
  "Move a file's position by a 64-bit distance."
  (let* ((file (w-handle-file handle))
         (to (if file (w-file-seek file (if (logbitp 63 distance) (- (ldb (byte 64 0) distance) (ash 1 64)) distance) method) -1)))
    (cond ((null file) 0)
          ((< to 0) (w-fail 131))
          (t (unless (= result 0) (w-put-u64 result to)) 1))))

(define-win32 w-get-file-size ("kernel32.dll" "GetFileSize") (handle high)
  "The size of a file, its high half at HIGH."
  (let ((file (w-handle-file handle)))
    (cond ((null file) #xFFFFFFFF)
          (t (w-put-when high 0) (setf (win32/last-error *w*) 0) (w-file-length file)))))

(define-win32 w-get-file-size-ex ("kernel32.dll" "GetFileSizeEx") (handle result)
  "Store the 64-bit size of a file."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0) (t (w-put-u64 result (w-file-length file)) 1))))

(define-win32 w-set-end-of-file ("kernel32.dll" "SetEndOfFile") (handle)
  "Make a file end at its position."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          ((not (w-file/writable file)) (w-fail 5))
          (t (let ((v (make-array (w-file/position file) :element-type '(unsigned-byte 8) :initial-element 0)))
               (replace v (w-file/data file))
               (setf (w-file/data file) (octet-buffer v) (w-file/dirty file) t)
               1)))))

(define-win32 w-flush-file-buffers ("kernel32.dll" "FlushFileBuffers") (handle)
  "Store a file's bytes on its volume."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0) (t (unless (w-file/console file) (w-file-store file)) 1))))

(define-win32 w-get-file-type ("kernel32.dll" "GetFileType") (handle)
  "FILE_TYPE_DISK, _CHAR for a terminal or NUL, or _PIPE for redirected standard streams and pipes."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          ((member (w-file/console file) '(nil :directory)) 1)
          ((or (w-terminal-of file) (eq (w-file/console file) :null)) 2)
          (t 3))))

(defun w-put-file-data (octets at key directory)
  "Put in OCTETS at AT the attributes, three FILETIMEs and size of KEY, as WIN32_FIND_DATA begins and
WIN32_FILE_ATTRIBUTE_DATA is."
  (let ((time (w-date-filetime (path-date key))) (size (if directory 0 (or (path-file-size key) 0))))
    (put-u32 octets at (if directory +w-attribute-directory+ +w-attribute-archive+))
    (dolist (o '(4 12 20)) (put-u64 octets (+ at o) time))
    (put-u32 octets (+ at 28) (ash size -32))
    (put-u32 octets (+ at 32) (ldb (byte 32 0) size))))

(defun w-attributes (name)
  "The attributes of the Windows path NAME, or #xFFFFFFFF with error 2."
  (multiple-value-bind (key directory) (w-find-path name)
    (cond ((null key) (w-fail 2 #xFFFFFFFF))
          (directory +w-attribute-directory+)
          (t +w-attribute-archive+))))

(define-win32 w-get-file-attributes ("kernel32.dll" "GetFileAttributesW") ((name :wide))
  "A file's attributes."
  (w-attributes name))
(define-win32 w-get-file-attributes-a ("kernel32.dll" "GetFileAttributesA") ((name :narrow))
  "A file's attributes, its name narrow."
  (w-attributes name))

(define-win32 w-get-file-attributes-ex ("kernel32.dll" "GetFileAttributesExW") ((name :wide) nil result)
  "Store a file's attributes, times and size."
  (multiple-value-bind (key directory) (w-find-path name)
    (cond ((null key) (w-fail 2))
          (t (let ((b (make-array 36 :element-type '(unsigned-byte 8) :initial-element 0)))
               (w-put-file-data b 0 key directory)
               (w-write result b)
               1)))))

(define-win32 w-set-file-attributes ("kernel32.dll" "SetFileAttributesW") ((name :wide))
  "Accept a file's attributes, which DJOS's volumes do not keep, when it is there."
  (if (w-find-path name) 1 (w-fail 2)))

(define-win32 w-get-file-information ("kernel32.dll" "GetFileInformationByHandle") (handle result)
  "Store a file's attributes, times, size and identity."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          (t (let ((b (make-array 52 :element-type '(unsigned-byte 8) :initial-element 0))
                   (directory (eq (w-file/console file) :directory)))
               (put-u32 b 0 (if directory +w-attribute-directory+ +w-attribute-archive+))
               (when (w-file/key file)
                 (let ((time (w-date-filetime (path-date (w-file/key file)))))
                   (dolist (o '(4 12 20)) (put-u64 b o time)))
                 (put-u32 b 48 (logand (sxhash (w-file/key file)) #x7FFFFFFF)))
               (put-u32 b 36 (w-file-length file))
               (put-u32 b 40 1)
               (w-write result b)
               1)))))

(define-win32 w-get-file-time ("kernel32.dll" "GetFileTime") (handle created accessed written)
  "Store a file's times, all of them its last change's."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          (t (let ((time (if (w-file/key file) (w-date-filetime (path-date (w-file/key file))) 0)))
               (dolist (address (list created accessed written) 1)
                 (unless (= address 0) (w-put-u64 address time))))))))
(define-win32 w-set-file-time ("kernel32.dll" "SetFileTime") ()
  "Accept a file's times; DJOS's volumes date a file when it is stored."
  1)

(defmacro w-changing (&body body)
  "The value of BODY as a BOOL, a change of the volume: error 5 when it signals an error."
  `(handler-case (w-truth (progn ,@body)) (error () (w-fail 5))))

(defun w-delete (name)
  "Delete the file the Windows path NAME names: a BOOL."
  (let ((key (w-find-file name))) (if key (w-changing (delete-file key)) (w-fail 2))))
(define-win32 w-delete-file ("kernel32.dll" "DeleteFileW") ((name :wide)) "Delete a file." (w-delete name))
(define-win32 w-delete-file-a ("kernel32.dll" "DeleteFileA") ((name :narrow)) "Delete a file, its name narrow."
  (w-delete name))

(defun w-make-directory (name)
  "Make the directory the Windows path NAME names: a BOOL."
  (cond ((w-find-path name) (w-fail 183))
        (t (let ((key (w-new-path (string-right-trim "\\/" name))))
             (if key (w-changing (ensure-directories-exist (directory-key key)) t) (w-fail 3))))))
(define-win32 w-create-directory ("kernel32.dll" "CreateDirectoryW") ((name :wide)) "Make a directory."
  (w-make-directory name))
(define-win32 w-create-directory-a ("kernel32.dll" "CreateDirectoryA") ((name :narrow))
  "Make a directory, its name narrow." (w-make-directory name))

(defun w-remove-directory-named (name)
  "Remove the empty directory the Windows path NAME names: a BOOL."
  (multiple-value-bind (key directory) (w-find-path name)
    (cond ((not directory) (w-fail (if key 267 2)))
          ((w-directory-names key) (w-fail 145))
          (t (w-changing (delete-directory (directory-key key)))))))
(define-win32 w-remove-directory ("kernel32.dll" "RemoveDirectoryW") ((name :wide)) "Remove an empty directory."
  (w-remove-directory-named name))

(defun w-move (from to replace)
  "Rename the file FROM as TO (Windows paths), over an existing one when REPLACE: a BOOL.  A directory is
moved file by file."
  (multiple-value-bind (key directory) (w-find-path from)
    (let ((there (w-find-path to)) (new (w-new-path to)))
      (cond ((null key) (w-fail 2))
            ((null new) (w-fail 3))
            ((and there (string/= there key) (not replace)) (w-fail 183))
            (directory (w-changing (w-move-tree key new)))
            (t (w-changing (let ((octets (w-file-octets key)))
                             (unless (string= key new)
                               (store-file new octets)
                               (delete-file key))
                             t)))))))

(defun w-move-tree (from to)
  "Move the directory FROM and what is under it to TO, DJOS paths; true."
  (ensure-directories-exist (directory-key to))
  (dolist (name (w-directory-names from))
    (let ((old (concatenate 'string (directory-key from) name)) (new (concatenate 'string (directory-key to) name)))
      (if (path-directory? old)
          (w-move-tree old new)
          (progn (store-file new (w-file-octets old)) (delete-file old)))))
  (ignore-errors (delete-directory (directory-key from)))
  t)

(define-win32 w-move-file ("kernel32.dll" "MoveFileW") ((from :wide) (to :wide)) "Rename a file or directory."
  (w-move from to nil))
(define-win32 w-move-file-ex ("kernel32.dll" "MoveFileExW") ((from :wide) (to :wide) (flags :uint))
  "Rename a file or directory, over an existing file with MOVEFILE_REPLACE_EXISTING."
  (w-move from to (logtest flags 1)))

(define-win32 w-copy-file ("kernel32.dll" "CopyFileW") ((from :wide) (to :wide) (fail-if-there :int))
  "Copy a file."
  (let ((key (w-find-file from)) (new (w-new-path to)))
    (cond ((null key) (w-fail 2))
          ((null new) (w-fail 3))
          ((and (/= fail-if-there 0) (w-find-path to)) (w-fail 80))
          (t (w-changing (store-file new (w-file-octets key)) t)))))

;;; directories' contents

(defun w-matches? (pattern name &optional (p 0) (n 0))
  "Whether NAME matches the Windows PATTERN of * and ?, letters in any case, from P and N on."
  (cond ((= p (length pattern)) (= n (length name)))
        ((char= (char pattern p) #\*)
         (or (w-matches? pattern name (1+ p) n)
             (and (< n (length name)) (w-matches? pattern name p (1+ n)))))
        ((= n (length name))
         ;; trailing ? and "." of "name.*" match nothing
         (every (lambda (c) (find c "?.*")) (subseq pattern p)))
        ((or (char= (char pattern p) #\?) (char-equal (char pattern p) (char name n)))
         (w-matches? pattern name (1+ p) (1+ n)))
        (t nil)))

(defun w-find-entries (pattern)
  "What the Windows path PATTERN matches: a list of (name key directory), . and .. first in a directory that
is not the root; NIL with the last error set when nothing does."
  (let* ((slash (position-if (lambda (c) (find c "\\/:")) pattern :from-end t))
         (names (subseq pattern (if slash (1+ slash) 0)))
         (place (if slash (subseq pattern 0 (1+ slash)) ".")))
    (multiple-value-bind (directory there) (w-find-path place)
      (if (not there)
          (w-fail 3 nil)
          (or (if (find-if (lambda (c) (find c "*?")) names)
                  (loop for name in (append (unless (string= (w-drive-path place) "/") '("." ".."))
                                            (w-directory-names directory))
                        for key = (normalize-path name directory)
                        when (w-matches? names name) collect (list name key (path-directory? key)))
                  (multiple-value-bind (key is-directory) (w-find-path pattern)
                    (and key (not (string= names ""))
                         (list (list (subseq key (1+ (position #\/ key :from-end t))) key is-directory)))))
              (w-fail 2 nil))))))

(defun w-put-find-data (address entry wide)
  "Write WIN32_FIND_DATAW (or A) for ENTRY at ADDRESS."
  (destructuring-bind (name key directory) entry
    (let ((b (make-array (if wide 592 320) :element-type '(unsigned-byte 8) :initial-element 0)))
      (w-put-file-data b 0 key directory)
      (replace b (if wide (w-wide-octets name) (w-units-octets name))
               :start1 44 :end1 (if wide 562 303))
      (w-write address b))))

(defun w-find-first (pattern address wide)
  "FindFirstFile: the handle of a search of PATTERN, its first entry at ADDRESS."
  (let ((entries (w-find-entries pattern)))
    (cond ((null entries) +w-invalid-handle+)
          (t (w-put-find-data address (first entries) wide)
             (w-add-handle (list :find (rest entries)))))))

(defun w-find-next (handle address wide)
  "FindNextFile: the search HANDLE's next entry at ADDRESS, or error 18 after the last."
  (let ((search (w-handle-object handle)))
    (cond ((not (and (consp search) (eq (first search) :find))) (w-fail 6))
          ((null (second search)) (w-fail 18))
          (t (w-put-find-data address (pop (second search)) wide) 1))))

(define-win32 w-find-first-file ("kernel32.dll" "FindFirstFileW") ((pattern :wide) result)
  "Begin a search of a directory." (w-find-first pattern result t))
(define-win32 w-find-first-file-ex ("kernel32.dll" "FindFirstFileExW") ((pattern :wide) nil result)
  "Begin a search of a directory, its options ignored." (w-find-first pattern result t))
(define-win32 w-find-next-file ("kernel32.dll" "FindNextFileW") (handle result)
  "Give a search's next entry." (w-find-next handle result t))
(define-win32 w-find-first-file-a ("kernel32.dll" "FindFirstFileA") ((pattern :narrow) result)
  "Begin a search of a directory, narrow." (w-find-first pattern result nil))
(define-win32 w-find-next-file-a ("kernel32.dll" "FindNextFileA") (handle result)
  "Give a search's next entry, narrow." (w-find-next handle result nil))

;;; names

(defun w-full-path (name)
  "The full Windows path of NAME, a slash at its end kept."
  (if (w-null-device? name)
      "\\\\.\\NUL"
      (let ((path (w-windows-path (w-drive-path name))) (n (length name)))
        (if (and (> n 0) (find (char name (1- n)) "\\/") (char/= (char path (1- (length path))) #\\))
            (concatenate 'string path "\\")
            path))))

(define-win32 w-get-full-path-name ("kernel32.dll" "GetFullPathNameW") ((name :wide) (size :uint) buffer part)
  "A path made absolute, and the address of its last component in the buffer."
  (let* ((path (w-full-path name)) (slash (position #\\ path :from-end t)) (n (w-return-wide path buffer size)))
    (when (and (/= part 0) (< (length path) size))
      (w-put-u64 part (if (= slash (1- (length path))) 0 (+ buffer (* 2 (1+ slash))))))
    n))
(define-win32 w-get-full-path-name-a ("kernel32.dll" "GetFullPathNameA") ((name :narrow) (size :uint) buffer part)
  "GetFullPathNameW, narrow."
  (let* ((path (w-full-path name)) (slash (position #\\ path :from-end t)) (n (w-return-narrow path buffer size)))
    (when (and (/= part 0) (< (length path) size))
      (w-put-u64 part (if (= slash (1- (length path))) 0 (+ buffer (1+ slash)))))
    n))

(define-win32 w-get-short-path-name ("kernel32.dll" "GetShortPathNameW" "GetLongPathNameW") ((name :wide) buffer (size :uint))
  "The path itself: a volume's short names are not shown."
  (if (w-find-path name) (w-return-wide name buffer size) (w-fail 2)))

(define-win32 w-get-final-path ("kernel32.dll" "GetFinalPathNameByHandleW") (handle buffer (size :uint))
  "An open file's path."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          ((null (w-file/key file)) (w-fail 1))
          (t (w-return-wide (concatenate 'string "\\\\?\\" (w-windows-path (w-view-path (w-file/key file)))) buffer size)))))

(defun w-view-path (key)
  "The drive's path of the DJOS path KEY."
  (view-path (let ((root (win32/root *w*))) (if (string= root "/") nil root)) key))

(define-win32 w-get-current-directory ("kernel32.dll" "GetCurrentDirectoryW") ((size :uint) buffer)
  "The working directory." (w-return-wide (w-windows-path (win32/cwd *w*)) buffer size))
(define-win32 w-get-current-directory-a ("kernel32.dll" "GetCurrentDirectoryA") ((size :uint) buffer)
  "The working directory, narrow." (w-return-narrow (w-windows-path (win32/cwd *w*)) buffer size))

(defun w-change-directory (name)
  "Make the Windows path NAME the working directory: a BOOL."
  (multiple-value-bind (key directory) (w-find-path name)
    (cond ((not directory) (w-fail (if key 267 2)))
          (t (setf (win32/cwd *w*) (w-view-path key)) 1))))
(define-win32 w-set-current-directory ("kernel32.dll" "SetCurrentDirectoryW") ((name :wide))
  "Change the working directory." (w-change-directory name))
(define-win32 w-set-current-directory-a ("kernel32.dll" "SetCurrentDirectoryA") ((name :narrow))
  "Change the working directory, its name narrow." (w-change-directory name))

(define-win32 w-get-system-directory-w ("kernel32.dll" "GetSystemDirectoryW") (buffer (size :uint))
  "Windows' system directory." (w-return-wide "C:\\Windows\\System32" buffer size))
(define-win32 w-get-windows-directory ("kernel32.dll" "GetWindowsDirectoryW" "GetSystemWindowsDirectoryW")
    (buffer (size :uint))
  "Windows' directory." (w-return-wide "C:\\Windows" buffer size))

(defun w-temporary-directory ()
  "The directory for temporary files, C:\\Temp or the environment's, made when it is not there."
  (let ((name (or (w-environment-value "TMP") (w-environment-value "TEMP") "C:\\Temp")))
    (unless (w-find-path name) (ignore-errors (w-make-directory name)))
    (string-right-trim "\\" name)))
(define-win32 w-get-temp-path ("kernel32.dll" "GetTempPathW" "GetTempPath2W") ((size :uint) buffer)
  "The directory for temporary files, with a slash at its end."
  (w-return-wide (concatenate 'string (w-temporary-directory) "\\") buffer size))
(define-win32 w-get-temp-file-name ("kernel32.dll" "GetTempFileNameW") ((directory :wide) (prefix :wide) (unique :uint) buffer)
  "A name for a temporary file, which is made, empty, unless the caller chose its number."
  (do ((k (if (= unique 0) (1+ (random #xFFFF)) (logand unique #xFFFF)) (1+ k))) (nil)
    (let ((name (format nil "~A\\~A~(~X~).tmp" (string-right-trim "\\" directory)
                        (subseq (or prefix "") 0 (min 3 (length (or prefix "")))) k)))
      (when (or (/= unique 0) (not (w-find-path name)))
        (when (= unique 0)
          (let ((key (w-new-path name)))
            (unless key (return (w-fail 3)))
            (store-file key (make-array 0 :element-type '(unsigned-byte 8)))))
        (w-put-wstring buffer name)
        (return k)))))

(defun w-search-path (name directories extension)
  "The full path of the file NAME, with EXTENSION when it has none, in the working directory or the first of
DIRECTORIES (Windows paths) that has it, or NIL; a NAME with a directory is looked for only there."
  (let ((names (list name (concatenate 'string name (or extension "")))))
    (when (find #\. name :start (1+ (or (position-if (lambda (c) (find c "\\/")) name :from-end t) -1)))
      (setq names (list name)))
    (dolist (directory (if (find-if (lambda (c) (find c "\\/:")) name) '("") directories) nil)
      (dolist (n names)
        (let* ((path (if (string= directory "") n (concatenate 'string (string-right-trim "\\/" directory) "\\" n))))
          (when (w-find-file path) (return-from w-search-path (w-full-path path))))))))

(defun w-search-directories ()
  "Where Windows looks for a program: the running one's directory, the working one, the system's, PATH."
  (let ((exe (w-module/path (w-exe))))
    (list* (subseq exe 0 (position #\\ exe :from-end t)) "." "C:\\Windows\\System32" "C:\\Windows"
           (remove "" (split-string (or (w-environment-value "PATH") "") #\;) :test #'string=))))

(define-win32 w-search-path-w ("kernel32.dll" "SearchPathW")
    ((path :wide) (name :wide) (extension :wide) (size :uint) buffer part)
  "Find a file in a list of directories."
  (let ((found (w-search-path name (if path (split-string path #\;) (w-search-directories)) extension)))
    (cond ((null found) (w-fail 2))
          (t (when (and (/= part 0) (< (length found) size))
               (w-put-u64 part (+ buffer (* 2 (1+ (position #\\ found :from-end t))))))
             (w-return-wide found buffer size)))))
(define-win32 w-search-path-a ("kernel32.dll" "SearchPathA")
    ((path :narrow) (name :narrow) (extension :narrow) (size :uint) buffer part)
  "SearchPathW, narrow."
  (let ((found (w-search-path name (if path (split-string path #\;) (w-search-directories)) extension)))
    (cond ((null found) (w-fail 2))
          (t (when (and (/= part 0) (< (length found) size))
               (w-put-u64 part (+ buffer 1 (position #\\ found :from-end t))))
             (w-return-narrow found buffer size)))))

(define-win32 w-get-drive-type ("kernel32.dll" "GetDriveTypeW") ((name :wide))
  "DRIVE_FIXED for C:, else DRIVE_NO_ROOT_DIR."
  (if (or (null name) (w-find-path name)) 3 1))
(define-win32 w-get-logical-drives ("kernel32.dll" "GetLogicalDrives") () "The mask of drive C: alone." 4)
(define-win32 w-get-volume-information ("kernel32.dll" "GetVolumeInformationW")
    (nil name (name-size :uint) serial component flags system (system-size :uint))
  "Drive C:'s label and file system."
  (when (and (/= name 0) (> name-size 4)) (w-put-wstring name "DJOS"))
  (w-put-when serial #xD1050150)
  (w-put-when component 255)
  (w-put-when flags 6)
  (when (and (/= system 0) (> system-size 5)) (w-put-wstring system "FAT32"))
  1)
(define-win32 w-get-disk-free-space ("kernel32.dll" "GetDiskFreeSpaceExW") (nil available total free)
  "Fail with error 50, zeros stored: a volume's free space is not known here."
  (dolist (address (list available total free) (w-fail 50)) (unless (= address 0) (w-put-u64 address 0))))

;;; ---- the environment

(defun w-environment-entry (name)
  "The string of the program's environment for NAME, in any case, or NIL."
  (find-if (lambda (e) (and (> (length e) (length name)) (char= (char e (length name)) #\=)
                            (string-equal name e :end2 (length name))))
           (win32/environment *w*)))
(defun w-environment-value (name)
  "The value of the program's environment variable NAME, or NIL."
  (let ((entry (w-environment-entry name))) (and entry (subseq entry (1+ (length name))))))
(defun w-set-environment-value (name value)
  "Give the environment variable NAME the VALUE, or remove it for NIL; the CRT's vector is not changed."
  (setf (win32/environment *w*)
        (append (remove (w-environment-entry name) (win32/environment *w*))
                (and value (list (concatenate 'string name "=" value)))))
  1)

(define-win32 w-get-environment-variable ("kernel32.dll" "GetEnvironmentVariableW") ((name :wide) buffer (size :uint))
  "An environment variable's value, or error 203."
  (let ((value (w-environment-value name))) (if value (w-return-wide value buffer size) (w-fail 203))))
(define-win32 w-get-environment-variable-a ("kernel32.dll" "GetEnvironmentVariableA")
    ((name :narrow) buffer (size :uint))
  "An environment variable's value, narrow."
  (let ((value (w-environment-value name))) (if value (w-return-narrow value buffer size) (w-fail 203))))
(define-win32 w-set-environment-variable ("kernel32.dll" "SetEnvironmentVariableW") ((name :wide) (value :wide))
  "Set or remove an environment variable." (w-set-environment-value name value))
(define-win32 w-set-environment-variable-a ("kernel32.dll" "SetEnvironmentVariableA") ((name :narrow) (value :narrow))
  "Set or remove an environment variable, narrow." (w-set-environment-value name value))
(define-win32 w-get-environment-strings ("kernel32.dll" "GetEnvironmentStringsW") ()
  "A block of the environment's strings, each with its NUL, and a NUL."
  (let* ((octets (w-wide-octets (format nil "~{~A~C~}" (loop for e in (win32/environment *w*) collect e collect (code-char 0)))))
         (address (w-allocate (+ 2 (length octets)))))
    (w-write address octets)
    address))
(define-win32 w-free-environment-strings ("kernel32.dll" "FreeEnvironmentStringsW") (address)
  "Free GetEnvironmentStringsW's block." (w-free address) 1)

(defun w-environment-block (address wide)
  "The strings of the environment block at ADDRESS, wide or narrow."
  (let ((strings '()))
    (do () (nil)
      (let ((s (if wide (w-wstring address) (w-string address))))
        (when (string= s "") (return (nreverse strings)))
        (push s strings)
        (incf address (* (if wide 2 1) (1+ (length s))))))))

(define-win32 w-expand-environment-strings ("kernel32.dll" "ExpandEnvironmentStringsW") ((source :wide) buffer (size :uint))
  "SOURCE with each %NAME% that is set replaced by its value; the size with the NUL."
  (let ((result (with-output-to-string (out)
                  (let ((i 0) (n (length source)))
                    (do () ((>= i n))
                      (let* ((end (and (char= (char source i) #\%) (position #\% source :start (1+ i))))
                             (value (and end (w-environment-value (subseq source (1+ i) end)))))
                        (cond (value (write-string value out) (setq i (1+ end)))
                              (t (write-char (char source i) out) (incf i)))))))))
    (when (< (length result) size) (w-put-wstring buffer result))
    (1+ (length result))))

;;; ---- the console

(defun w-console-input-mode (terminal)
  "TERMINAL's modes as a console input mode: ENABLE_PROCESSED_INPUT 1, _LINE_INPUT 2, _ECHO_INPUT 4."
  (let ((l (tty/lflag terminal)))
    (logior (if (logtest l +isig+) 1 0) (if (logtest l +icanon+) 2 0) (if (logtest l +echo+) 4 0))))

(define-win32 w-get-console-mode ("kernel32.dll" "GetConsoleMode") (handle result)
  "A console's mode; error 6 for a handle that is not the terminal's, which is how a program finds that its
output is redirected."
  (let* ((file (w-handle-file handle)) (terminal (w-terminal-of file)))
    (cond ((null terminal) (w-fail 6))
          (t (w-put-u32 result (if (eq (w-file/console file) :input) (w-console-input-mode terminal) 7)) 1))))

(define-win32 w-set-console-mode ("kernel32.dll" "SetConsoleMode") (handle (mode :uint))
  "Set the terminal's line input, echo and Ctrl-C from a console input mode."
  (let* ((file (w-handle-file handle)) (terminal (w-terminal-of file)))
    (cond ((null terminal) (w-fail 6))
          (t (when (eq (w-file/console file) :input)
               (setf (tty/lflag terminal)
                     (logior (logandc2 (tty/lflag terminal) (logior +isig+ +icanon+ +echo+))
                             (if (logtest mode 1) +isig+ 0) (if (logtest mode 2) +icanon+ 0) (if (logtest mode 4) +echo+ 0))))
             1))))

(define-win32 w-read-console ("kernel32.dll" "ReadConsoleW") (handle buffer (count :uint) result)
  "Read a line, or keys when line input is off, as UTF-16."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          (t (let ((units (w-octets-units (w-handle-read file count))))
               (when (> (length units) 0) (w-write buffer (w-wide-octets units) 0 (* 2 (length units))))
               (w-put-when result (length units))
               1)))))
(define-win32 w-read-console-a ("kernel32.dll" "ReadConsoleA") (handle buffer (count :uint) result)
  "Read a line, or keys, as bytes."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          (t (let ((v (w-handle-read file count)))
               (when (> (length v) 0) (w-write buffer v))
               (w-put-when result (length v))
               1)))))

(define-win32 w-write-console-w ("kernel32.dll" "WriteConsoleW") (handle buffer (count :uint) result)
  "Write UTF-16 on the console, which takes UTF-8."
  (let ((file (w-handle-file handle)))
    (cond ((null file) 0)
          ((not (member (w-file/console file) '(:output :error))) (w-fail 6))
          (t (w-console-write file (w-units-octets (w-read-units buffer count)))
             (w-put-when result count)
             1))))

(defun w-console-text (string)
  "Send STRING, a terminal's control sequence, when the program has the terminal; one."
  (when (process/terminal *w-process*)
    (w-console-write (make-w-file nil :output) (w-octets string)))
  1)

(define-win32 w-console-screen-buffer-info ("kernel32.dll" "GetConsoleScreenBufferInfo") (handle result)
  "The terminal's size; its cursor is not known and is said to be at the top left."
  (let ((terminal (w-terminal-of (w-handle-file handle))))
    (cond ((null terminal) (w-fail 6))
          (t (let ((b (make-array 22 :element-type '(unsigned-byte 8) :initial-element 0))
                   (columns (tty/columns terminal)) (rows (tty/rows terminal)))
               (loop for (o v) on (list 0 columns 2 rows 8 7 14 (1- columns) 16 (1- rows) 18 columns 20 rows) by #'cddr
                     do (put-u16 b o v))
               (w-write result b)
               1)))))

(define-win32 w-set-console-cursor ("kernel32.dll" "SetConsoleCursorPosition") (nil (position :uint))
  "Move the terminal's cursor (ECMA-48 CUP)."
  (w-console-text (format nil "~C[~D;~DH" (code-char 27) (1+ (ash position -16)) (1+ (logand position #xFFFF)))))
(define-win32 w-fill-console ("kernel32.dll" "FillConsoleOutputCharacterW" "FillConsoleOutputCharacterA")
    (nil (character :uint) (count :uint) (position :uint) result)
  "Clear the terminal when the whole screen is filled with spaces from its top left; other fills do nothing."
  (when (and (= (logand character #xFFFF) 32) (= position 0) (process/terminal *w-process*)
             (>= count (* (tty/rows (process/terminal *w-process*)) (tty/columns (process/terminal *w-process*)))))
    (w-console-text (format nil "~C[2J" (code-char 27))))
  (w-put-when result count)
  1)
(define-win32 w-fill-console-attribute ("kernel32.dll" "FillConsoleOutputAttribute") (nil nil (count :uint) nil result)
  "Accept colours, which the terminal does not show." (w-put-when result count) 1)
(define-win32 w-console-accepted ("kernel32.dll" "SetConsoleTextAttribute" "SetConsoleTitleW" "SetConsoleTitleA" "SetConsoleCP"
                                  "SetConsoleOutputCP" "SetConsoleCursorInfo")
    ()
  "Accept a console setting that has no effect here: colours, a title, a code page (it is UTF-8)."
  1)
(define-win32 w-set-ctrl-handler ("kernel32.dll" "SetConsoleCtrlHandler") (nil (add :int))
  "A program with a Ctrl-C handler is not ended by Ctrl-C, but its handler is not called; without, it is."
  (setf (aref (process/actions *w-process*) +sigint+) (and (/= add 0) (list +sig-ign+ 0 0 0)))
  1)
(define-win32 w-console-code-page ("kernel32.dll" "GetConsoleCP" "GetConsoleOutputCP" "GetACP" "GetOEMCP") ()
  "Every code page is UTF-8." 65001)
(define-win32 w-get-console-title ("kernel32.dll" "GetConsoleTitleW") (buffer (size :uint))
  "The console's title, the program's path." (w-return-wide (process/path *w-process*) buffer size))
(define-win32 w-get-console-window ("kernel32.dll" "GetConsoleWindow") () "The console has no window." 0)

(defun w-typed-count (file)
  "How many octets a read of the terminal FILE would find now."
  (let ((terminal (w-terminal-of file)))
    (+ (length (w-file/pending file)) (if terminal (tty-available terminal) 0))))
(define-win32 w-console-events ("kernel32.dll" "GetNumberOfConsoleInputEvents") (handle result)
  "How many keys wait, each a byte."
  (let ((file (w-handle-file handle))) (cond ((null file) 0) (t (w-put-u32 result (w-typed-count file)) 1))))
(define-win32 w-flush-console-input ("kernel32.dll" "FlushConsoleInputBuffer") (handle)
  "Forget what was typed and not read."
  (let* ((file (w-handle-file handle)) (terminal (w-terminal-of file)))
    (cond ((null file) 0)
          (t (setf (w-file/pending file) nil)
             (when terminal
               (call-with-mutex (tty/lock terminal) (lambda () (setf (tty/queue terminal) '() (tty/line terminal) '()))))
             1))))

(defun w-read-key (file)
  "One key from the console FILE, without echo or a line's end: its byte, or -1 at the end."
  (let* ((terminal (w-terminal-of file)) (modes (and terminal (tty/lflag terminal))))
    (unwind-protect
         (progn (when terminal (setf (tty/lflag terminal) (logandc2 modes (logior +icanon+ +echo+))))
                (let ((v (w-file-read file 1)))
                  (cond ((= (length v) 0) -1) ((= (aref v 0) 10) 13) (t (aref v 0)))))
      (when terminal (setf (tty/lflag terminal) modes)))))

(define-win32 w-read-console-input ("kernel32.dll" "ReadConsoleInputW" "ReadConsoleInputA") (handle records nil result)
  "Wait for one key and give it as a KEY_EVENT record."
  (let* ((file (w-handle-file handle)) (key (if file (w-read-key file) -1)))
    (cond ((null file) 0)
          (t (let ((b (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)))
               (put-u16 b 0 1)
               (put-u32 b 4 1)
               (put-u16 b 8 1)
               (put-u16 b 10 (let ((k (max key 0))) (if (<= 97 k 122) (- k 32) k)))
               (put-u16 b 14 (max key 0))
               (if (< key 0) (w-put-u32 result 0) (progn (w-write records b) (w-put-u32 result 1)))
               1)))))

;;; ---- pipes

(defun w-make-pipe ()
  "The two ends of a new pipe, W-FILEs: the reader and the writer."
  (let ((pipe (make-pipe)) (reader (make-w-file nil :pipe-read)) (writer (make-w-file nil :pipe-write)))
    (setf (w-file/data reader) pipe (w-file/data writer) pipe (w-file/writable writer) t)
    (values reader writer)))

(define-win32 w-create-pipe ("kernel32.dll" "CreatePipe") (read-handle write-handle)
  "Make a pipe and store its two handles."
  (multiple-value-bind (reader writer) (w-make-pipe)
    (w-put-u64 read-handle (w-add-handle reader))
    (w-put-u64 write-handle (w-add-handle writer))
    1))

(define-win32 w-peek-named-pipe ("kernel32.dll" "PeekNamedPipe") (handle nil nil nil available left)
  "How much a pipe holds, or error 109 when it is empty and its writers are gone; none of it is given."
  (let* ((file (w-handle-file handle)) (pipe (and file (w-file/data file)))
         (count (if (pipe? pipe) (+ (pipe/count pipe) (length (w-file/pending file))) 0)))
    (cond ((null file) 0)
          ((not (pipe? pipe)) (w-fail 6))
          ((and (= count 0) (= (pipe/writers pipe) 0)) (w-fail 109))
          (t (w-put-when available count) (w-put-when left 0) 1))))

;;; ---- child processes

(defun w-exit-code (process)
  "PROCESS's exit code as Windows gives it: STILL_ACTIVE (259) while it runs; for a signal, Ctrl-C's status
or an access violation's."
  (cond ((process/exit-code process))
        ((null (process/signal process)) 259)
        ((= (process/signal process) +sigint+) #xC000013A)
        (t #xC0000005)))

(defun w-spawn (program command-line directory environment files)
  "Start the Windows program at the path PROGRAM as a child of the running one, with its COMMAND-LINE,
working DIRECTORY in the drive's terms, ENVIRONMENT strings and standard FILES (a list of three, NIL for
the console's); its PROCESS, or NIL with the last error set."
  (let* ((parent *w-process*) (parent-w *w*)
         (key (w-find-file program))
         (bytes (and key (w-file-octets key))))
    (cond
      ((null key) (w-fail 2 nil))
      ((not (and (> (length bytes) 64) (= (aref bytes 0) 77) (= (aref bytes 1) 90))) (w-fail 193 nil))
      (t
       (let ((w (make-win32 (win32/root parent-w) directory (w-parse-command-line command-line) environment)))
         (setf (win32/command-line w) command-line)
         ;; what the parent has written is there for the child
         (maphash (lambda (handle object)
                    (declare (ignore handle))
                    (when (and (w-file? object) (null (w-file/console object))) (w-file-store object)))
                  (win32/handles parent-w))
         (handler-case
             (w-start w program nil (process/output parent) (process/error-output parent)
                      (lambda (child)
                        (setf (process/input child) (process/input parent)
                              (process/terminal child) (process/terminal parent)
                              (process/pgid child) (process/pgid parent)
                              (process/sid child) (process/sid parent)
                              (process/parent child) parent)
                        (push child (process/children parent)))
                      files)
           (error (condition)
             (format (process/error-output parent) "~&DJOS: ~A cannot start: ~A~%" program condition)
             (w-fail 193 nil))))))))

(defun w-find-program (command-line)
  "The program the first argument of COMMAND-LINE names, where Windows looks for it, .exe added when it has
no extension: its path, or NIL."
  (w-search-path (or (first (w-parse-command-line command-line)) "") (w-search-directories) ".exe"))

(defun w-create-process-named (application command-line environment directory startup result)
  "CreateProcess's work once its strings are read; STARTUP and RESULT are the addresses of the STARTUPINFO
and the PROCESS_INFORMATION."
  (let* ((flags (w-u32 (+ startup 60)))
         (handles (if (logtest flags #x100)                ; STARTF_USESTDHANDLES
                      (loop for o in '(80 88 96) collect (w-u64 (+ startup o)))
                      (win32/standard *w*)))
         (files (mapcar (lambda (h) (let ((o (w-handle-object h))) (if (w-file? o) o (make-w-file nil :null)))) handles))
         (program (or application (w-find-program command-line)))
         (place (if directory (multiple-value-bind (key there) (w-find-path directory) (and there (w-view-path key)))
                    (win32/cwd *w*)))
         (child (cond ((null program) (w-fail 2 nil))
                      ((null place) (w-fail 267 nil))
                      (t (w-spawn program (or command-line (w-quote-argument application)) place environment files)))))
    (cond ((null child) 0)
          (t (w-put-u64 result (w-add-handle child))
             (w-put-u64 (+ result 8) (w-add-handle (cons :thread child)))
             (w-put-u32 (+ result 16) (process/pid child))
             (w-put-u32 (+ result 20) (process/pid child))
             1))))

(define-win32 w-create-process ("kernel32.dll" "CreateProcessW")
    ((application :wide) (command-line :wide) nil nil nil (flags :uint) environment (directory :wide) startup result)
  "Run a program as a child."
  (w-create-process-named application command-line
                          (if (= environment 0)
                              (win32/environment *w*)
                              (w-environment-block environment (logtest flags #x400)))
                          directory startup result))
(define-win32 w-create-process-a ("kernel32.dll" "CreateProcessA")
    ((application :narrow) (command-line :narrow) nil nil nil (flags :uint) environment (directory :narrow) startup result)
  "Run a program as a child, its strings narrow."
  (w-create-process-named application command-line
                          (if (= environment 0)
                              (win32/environment *w*)
                              (w-environment-block environment (logtest flags #x400)))
                          directory startup result))

(define-win32 w-get-exit-code-process ("kernel32.dll" "GetExitCodeProcess" "GetExitCodeThread") (handle result)
  "Store a process's exit code, STILL_ACTIVE while it runs."
  (let* ((object (w-handle-object handle)) (process (if (consp object) (cdr object) object)))
    (cond ((not (process? process)) (w-fail 6))
          (t (w-put-u32 result (w-exit-code process)) 1))))

(define-win32 w-terminate-process-handle ("kernel32.dll" "TerminateProcess") (handle (code :uint))
  "End a process with an exit code."
  (let ((process (w-handle-object handle)))
    (cond ((not (process? process)) (w-fail 6))
          ((eq process *w-process*) (w-close-all) (w-exit-with code) 1)
          (t (process-end process code nil) 1))))

(define-win32 w-resume-thread ("kernel32.dll" "ResumeThread") () "A child's thread already runs: it was suspended once." 1)
(define-win32 w-get-process-id ("kernel32.dll" "GetProcessId") (handle)
  "A process's identifier."
  (let ((process (w-handle-object handle))) (if (process? process) (process/pid process) (w-fail 6))))

;;; ---- waiting

(defun w-signaled? (object take)
  "Whether a wait for OBJECT ends now; with TAKE it does, which resets an auto-reset event."
  (cond ((process? object) (process-done? object))
        ((and (consp object) (eq (car object) :thread)) (process-done? (cdr object)))
        ((and (consp object) (eq (car object) :event))
         (and (second object)
              (progn (when (and take (not (third object))) (setf (second object) nil)) t)))
        ((and (w-file? object) (eq (w-file/console object) :input)) (> (w-typed-count object) 0))
        (t t)))

(defun w-reap (process)
  "The child PROCESS has ended and was waited for: its address space is given back."
  (process-wait process)
  (let ((parent (process/parent process)))
    (when (eq parent *w-process*)
      (setf (process/children parent) (remove process (process/children parent))
            (process/parent process) nil))))

(defun w-wait-for (objects all milliseconds)
  "Wait until one of OBJECTS (every one with ALL) is signalled: its index, 258 when MILLISECONDS (NIL: no
limit) pass first, or #xFFFFFFFF when the wait is interrupted."
  (flet ((ready () (if all
                       (every (lambda (o) (w-signaled? o nil)) objects)
                       (some (lambda (o) (w-signaled? o nil)) objects))))
    (case (task-wait *w-block* (and milliseconds (deadline-after (* milliseconds 1000000))) #'ready)
      (:done (let ((index (if all 0 (position-if (lambda (o) (w-signaled? o nil)) objects))))
               (dolist (o (if all objects (list (nth index objects))))
                 (w-signaled? o t)
                 (when (process? o) (w-reap o)))
               index))
      (:timeout 258)
      (t #xFFFFFFFF))))

(defun w-milliseconds (n) "A wait's limit N, NIL for INFINITE." (if (= n #xFFFFFFFF) nil n))

(define-win32 w-wait-for-single-object ("kernel32.dll" "WaitForSingleObject" "WaitForSingleObjectEx") (handle (limit :uint))
  "Wait for a process to end, an event or a mutex."
  (let ((object (w-handle-object handle)))
    (if object (w-wait-for (list object) nil (w-milliseconds limit)) (w-fail 6 #xFFFFFFFF))))
(define-win32 w-wait-for-multiple-objects ("kernel32.dll" "WaitForMultipleObjects" "WaitForMultipleObjectsEx")
    ((count :uint) handles (all :int) (limit :uint))
  "Wait for one or all of several objects."
  (let ((objects (loop for k below count collect (w-handle-object (w-u64 (+ handles (* 8 k)))))))
    (if (member nil objects) (w-fail 6 #xFFFFFFFF) (w-wait-for objects (/= all 0) (w-milliseconds limit)))))

(define-win32 w-create-event ("kernel32.dll" "CreateEventW" "CreateEventA") (nil (manual :int) (state :int))
  "Make an event: (:EVENT signalled manual-reset)."
  (w-add-handle (list :event (/= state 0) (/= manual 0))))
(define-win32 w-set-event ("kernel32.dll" "SetEvent") (handle)
  "Signal an event."
  (let ((event (w-handle-object handle)))
    (cond ((and (consp event) (eq (car event) :event)) (setf (second event) t) 1) (t (w-fail 6)))))
(define-win32 w-reset-event ("kernel32.dll" "ResetEvent") (handle)
  "Reset an event."
  (let ((event (w-handle-object handle)))
    (cond ((and (consp event) (eq (car event) :event)) (setf (second event) nil) 1) (t (w-fail 6)))))
(define-win32 w-create-mutex ("kernel32.dll" "CreateMutexW" "CreateMutexA" "CreateMutexExW") ()
  "Make a mutex, which a program's one thread always gets." (w-add-handle (list :mutex)))
(define-win32 w-sleep-ex ("kernel32.dll" "SleepEx") () "Sleep." (w-sleep))

;;; ---- modules

(defun w-attach-modules (modules)
  "Call the TLS callbacks and DllMain of MODULES, just loaded, dependencies first; on the program's Lisp
thread."
  (dolist (m modules)
    (when (w-module/tls m)
      (w-install-tls *w* m (count-if #'w-module/tls (ldiff (win32/modules *w*) (member m (win32/modules *w*))))))
    (dolist (c (w-module/callbacks m)) (%w-call-back c (w-module/base m) 1 0))
    (when (and (w-module/dll m) (/= (w-module/entry m) 0)) (%w-call-back (w-module/entry m) (w-module/base m) 1 0))))

(defun w-load-library-named (name)
  "LoadLibrary: the base of the module NAME, loaded from where Windows looks when it is not there; zero with
error 126 when there is none, or 193 when it cannot be loaded, which is reported."
  (let* ((name (if (find #\. name :start (1+ (or (position-if (lambda (c) (find c "\\/")) name :from-end t) -1)))
                   name
                   (concatenate 'string name ".dll")))
         (have (w-module-named name))
         (path (and (null have) (w-search-path name (w-search-directories) nil))))
    (cond (have (w-module/base have))
          ((null path) (w-fail 126))
          (t (let ((before (win32/modules *w*)))
               (handler-case
                   (let ((module (w-load-module *w-process* *w* (subseq path (1+ (position #\\ path :from-end t))) path
                                                (w-find-file path))))
                     (w-attach-modules (remove-if (lambda (m) (or (w-module/system m) (member m before))) (win32/modules *w*)))
                     (w-module/base module))
                 (error (condition)
                   (format (process/error-output *w-process*) "~&DJOS: ~A~%" condition)
                   (w-fail 193))))))))
(define-win32 w-load-library ("kernel32.dll" :callback "LoadLibraryA" "LoadLibraryExA") ((name :narrow))
  "Load a DLL." (w-load-library-named name))
(define-win32 w-load-library-w ("kernel32.dll" :callback "LoadLibraryW" "LoadLibraryExW") ((name :wide))
  "Load a DLL, its name wide." (w-load-library-named name))

(define-win32 w-get-module-handle-ex ("kernel32.dll" "GetModuleHandleExW") ((flags :uint) name result)
  "Store the base of a loaded module, by its name or an address in it."
  (let ((m (cond ((= name 0) (w-exe))
                 ((logtest flags 4)
                  (find-if (lambda (m) (and (not (w-module/system m))
                                            (<= (w-module/base m) name) (< name (+ (w-module/base m) (w-module/size m)))))
                           (win32/modules *w*)))
                 (t (w-module-named (w-wstring name))))))
    (w-put-u64 result (if m (w-module/base m) 0))
    (if m 1 (w-fail 126))))
(define-win32 w-get-module-file-name-w ("kernel32.dll" "GetModuleFileNameW") (handle buffer (size :uint))
  "A module's path."
  (let ((m (if (= handle 0) (w-exe) (w-module-at handle))))
    (cond ((null m) (w-fail 126))
          ((< (length (w-module/path m)) size) (w-put-wstring buffer (w-module/path m)) (length (w-module/path m)))
          (t (when (> size 0) (w-put-wstring buffer (subseq (w-module/path m) 0 (1- size)))) (w-fail 122 size)))))
(define-win32 w-get-command-line-a ("kernel32.dll" "GetCommandLineA") () "The narrow command line."
  (w-u64 (+ +w-data+ +w-acmdln+)))

;;; ---- memory

(defun w-with-memory (thunk)
  "Call THUNK holding the program's memory lock, over its mappings."
  (call-with-mutex (process/memory-lock *w-process*) thunk))

(define-win32 w-virtual-alloc ("kernel32.dll" "VirtualAlloc") (address size (type :uint) (protection :uint))
  "Reserve (MEM_RESERVE) and commit (MEM_COMMIT) pages, zeroed on their first touch; their address or zero."
  (let* ((process *w-process*) (committed (if (logtest type #x1000) (w-protection protection) 0)) (limit (ash 1 46)))
    (cond
      ((or (= size 0) (>= size limit)) (w-fail 87))
      (t
       (w-with-memory
        (lambda ()
          (if (or (= address 0) (logtest type #x2000))
              (let* ((bytes (* 65536 (ceiling size 65536)))
                     (start (if (= address 0) (* 65536 (ceiling (process/map-next process) 65536)) (logandc2 address 65535))))
                (cond ((or (overlapping-mapping (process/maps process) start (+ start bytes)) (>= (+ start bytes) (ash 1 47)))
                       (w-fail 487))
                      (t (when (= address 0) (setf (process/map-next process) (+ start bytes 65536)))
                         (vma-add process start (+ start bytes) committed)
                         (setf (gethash start (win32/reservations *w*)) bytes)
                         start)))
              (let ((start (logandc2 address 4095)) (end (page-up (+ address size))))
                (cond ((null (vma-at process start)) (w-fail 487))
                      (t (vma-add process start end committed)
                         (protect-pages (process/space process) start end committed)
                         start))))))))))

(define-win32 w-virtual-free ("kernel32.dll" "VirtualFree") (address size (type :uint))
  "Give pages back (MEM_DECOMMIT), or a whole reservation (MEM_RELEASE)."
  (let* ((process *w-process*) (reserved (gethash address (win32/reservations *w*))))
    (w-with-memory
     (lambda ()
       (cond ((logtest type #x8000)
              (cond ((null reserved) (w-fail 487))
                    (t (remhash address (win32/reservations *w*)) (sys-munmap process address reserved) 1)))
             (t (let ((start (logandc2 address 4095)) (end (page-up (+ address (if (= size 0) (or reserved 0) size)))))
                  (when (< start end)
                    (sys-munmap process start (- end start))
                    (vma-add process start end 0))
                  1)))))))

(define-win32 w-local-alloc ("kernel32.dll" "LocalAlloc" "GlobalAlloc") ((flags :uint) size)
  "Allocate from the program's heap, zeroed with LMEM_ZEROINIT." (w-allocate size (logtest flags #x40)))
(define-win32 w-local-free ("kernel32.dll" "LocalFree" "GlobalFree") (address)
  "Free LocalAlloc's block; zero for success." (w-free address) 0)
(define-win32 w-heap-size ("kernel32.dll" "HeapSize") (nil nil address)
  "The bytes a heap block has, or -1." (or (gethash address (win32/blocks *w*)) +w-invalid-handle+))
(define-win32 w-heap-create ("kernel32.dll" "HeapCreate") () "The program's one heap." +w-heap-base+)

;;; ---- a program's one thread: locks and slots that need no waiting

(define-win32 w-init-lock ("kernel32.dll" "InitializeCriticalSectionEx" "InitializeCriticalSectionAndSpinCount"
                           "TryEnterCriticalSection" "TryAcquireSRWLockExclusive" "TryAcquireSRWLockShared")
    ()
  "A lock is made or taken: there is one thread." 1)
(define-win32 w-no-lock ("kernel32.dll" "InitializeSRWLock" "AcquireSRWLockExclusive" "ReleaseSRWLockExclusive"
                         "AcquireSRWLockShared" "ReleaseSRWLockShared" "InitializeConditionVariable"
                         "WakeConditionVariable" "WakeAllConditionVariable" "WakeByAddressAll" "WakeByAddressSingle")
    ()
  "A lock needs nothing: there is one thread." 0)
(define-win32 w-release-mutex ("kernel32.dll" "ReleaseMutex" "SwitchToThread" "TlsFree" "FlsFree" "SetThreadStackGuarantee"
                               "SetThreadPriority" "HeapDestroy" "HeapSetInformation" "HeapValidate" "IsValidCodePage"
                               "AddVectoredExceptionHandler" "SetHandleCount")
    ()
  "Success without an effect." 1)
(define-win32 w-nothing ("kernel32.dll" "IsBadStringPtrW" "IsBadStringPtrA" "IsBadReadPtr" "IsDebuggerPresent"
                         "OutputDebugStringA" "OutputDebugStringW" "SetErrorMode" "InterlockedFlushSList"
                         "GetProcessWindowStation" "RemoveVectoredExceptionHandler" "CreateFileMappingW" "MapViewOfFile")
    ()
  "Zero: no, nothing, or a failure the program must expect." 0)
(define-win32 w-fls-alloc ("kernel32.dll" "FlsAlloc") () "Fiber-local slots are thread-local ones." (w-tls-alloc))
(define-win32 w-fls-get ("kernel32.dll" "FlsGetValue") () "Read a fiber-local slot." (w-tls-get-value))
(define-win32 w-fls-set ("kernel32.dll" "FlsSetValue") () "Store in a fiber-local slot." (w-tls-set-value))
(define-win32 w-identity ("kernel32.dll" "EncodePointer" "DecodePointer") (pointer) "A pointer as it is." pointer)
(define-win32 w-initialize-list ("kernel32.dll" "InitializeSListHead") (address)
  "Make an empty interlocked list." (w-put-u64 address 0) (w-put-u64 (+ address 8) 0) 0)
(define-win32 w-current-thread ("kernel32.dll" "GetCurrentThread") () "The thread's pseudo-handle, -2." #xFFFFFFFFFFFFFFFE)
(define-win32 w-init-once ("kernel32.dll" :callback "InitOnceExecuteOnce") (once function parameter context)
  "Call an initialization function the first time."
  (cond ((/= (w-u64 once) 0) 1)
        ((/= (ldb (byte 32 0) (%w-call-back function once parameter context)) 0) (w-put-u64 once 2) 1)
        (t 0)))
(define-win32 w-raise-exception ("kernel32.dll" "RaiseException") ((code :uint))
  "End the program with the exception's code: exceptions are not handled by programs here."
  (format (process/error-output *w-process*) "~&DJOS: ~A raised exception ~X; the program ends~%"
          (process/path *w-process*) code)
  (w-close-all)
  (w-exit-with code))

;;; ---- the system

(define-win32 w-get-tick-count-64 ("kernel32.dll" "GetTickCount64") () "Milliseconds since DJOS started."
  (floor (* (get-internal-real-time) 1000) internal-time-units-per-second))
(define-win32 w-processor-feature ("kernel32.dll" "IsProcessorFeaturePresent") ((feature :uint))
  "Whether the processor has a feature: MMX, SSE, RDTSC, PAE, NX, SSE2 and CMPXCHG16B, which every x64 has."
  (w-truth (member feature '(3 6 8 9 10 12 14))))
(define-win32 w-get-system-info ("kernel32.dll" "GetSystemInfo" "GetNativeSystemInfo") (result)
  "The page size, the address range and one processor, for the program's one thread."
  (let ((b (make-array 48 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u16 b 0 9)
    (put-u32 b 4 4096)
    (put-u64 b 8 #x10000)
    (put-u64 b 16 #x7FFFFFFEFFFF)
    (put-u64 b 24 1)
    (put-u32 b 32 1)
    (put-u32 b 36 8664)
    (put-u32 b 40 65536)
    (w-write result b)
    0))
(define-win32 w-rtl-get-version ("ntdll.dll" "RtlGetVersion") (result)
  "Say Windows 10.0.19045; zero is success."
  (loop for v in '(10 0 19045 2) for o from 4 by 4 do (w-put-u32 (+ result o) v))
  0)
(define-win32 w-get-version-ex ("kernel32.dll" "GetVersionExW" "GetVersionExA") (result)
  "RtlGetVersion's answer; one is success."
  (loop for v in '(10 0 19045 2) for o from 4 by 4 do (w-put-u32 (+ result o) v))
  1)
(define-win32 w-get-version ("kernel32.dll" "GetVersion") () "Windows 10.0.19045." (logior 10 (ash 19045 16)))
(define-win32 w-get-computer-name ("kernel32.dll" "GetComputerNameW") (buffer size)
  "The machine's name."
  (let ((name (string-upcase (or (ignore-errors (machine-instance)) "DJOS"))) (room (w-u32 size)))
    (w-put-u32 size (length name))
    (cond ((< (length name) room) (w-put-wstring buffer name) 1) (t (w-fail 111)))))
(define-win32 w-get-computer-name-ex ("kernel32.dll" "GetComputerNameExW") (nil buffer size)
  "The machine's name, whatever form is asked for."
  (let ((name "DJOS") (room (w-u32 size)))
    (cond ((< (length name) room) (w-put-wstring buffer name) (w-put-u32 size (length name)) 1)
          (t (w-put-u32 size (1+ (length name))) (w-fail 234)))))
(define-win32 w-get-user-name ("advapi32.dll" "GetUserNameW") (buffer size)
  "The user's name."
  (let ((name (or (w-environment-value "USERNAME") "djos")))
    (cond ((< (length name) (w-u32 size)) (w-put-wstring buffer name) (w-put-u32 size (1+ (length name))) 1)
          (t (w-put-u32 size (1+ (length name))) (w-fail 122)))))
(define-win32 w-get-user-name-ex ("secur32.dll" "GetUserNameExW") (nil buffer size)
  "The user's name with the machine's."
  (let ((name (format nil "DJOS\\~A" (or (w-environment-value "USERNAME") "djos"))))
    (cond ((< (length name) (w-u32 size)) (w-put-wstring buffer name) (w-put-u32 size (length name)) 1)
          (t (w-put-u32 size (1+ (length name))) (w-fail 234)))))
(define-win32 w-get-user-profile ("userenv.dll" "GetUserProfileDirectoryW") (nil buffer size)
  "The user's directory."
  (let ((name (or (w-environment-value "USERPROFILE") "C:\\")))
    (cond ((< (length name) (w-u32 size)) (w-put-wstring buffer name) (w-put-u32 size (1+ (length name))) 1)
          (t (w-put-u32 size (1+ (length name))) (w-fail 122)))))
(define-win32 w-process-random ("bcryptprimitives.dll" "ProcessPrng") (buffer size)
  "Fill a buffer from the strong generator." (when (> size 0) (w-write buffer (secure-random-octets size))) 1)
(define-win32 w-system-function-036 ("advapi32.dll" "SystemFunction036") (buffer (size :uint))
  "RtlGenRandom: fill a buffer from the strong generator." (when (> size 0) (w-write buffer (secure-random-octets size))) 1)
(define-win32 w-bcrypt-random ("bcrypt.dll" "BCryptGenRandom") (nil buffer (size :uint))
  "Fill a buffer from the strong generator; zero is success."
  (when (> size 0) (w-write buffer (secure-random-octets size))) 0)
