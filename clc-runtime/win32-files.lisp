;;; -*- mode: lisp; -*-
;;;; Win32 programs: the file functions (CreateFile, ReadFile, directories, handles).
;;;; Part of the Win32 runtime begun in win32.lisp.

(in-package "DJOS-SYSTEM")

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
    (call-with-masked-mutex *output-lock* (lambda () (write-string text stream) (force-output stream)))))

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

