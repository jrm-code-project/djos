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
  (w-put-u32 (w-errno-address) n) n)

(defun w-text-octets (octets)
  "OCTETS with each CR LF as LF, as the CRT reads a text file (D150)."
  (if (search '(13 10) octets)
      (let ((out (octet-buffer '#())) (n (length octets)))
        (dotimes (i n (octet-subseq out 0 (length out)))
          (unless (and (= (aref octets i) 13) (< (1+ i) n) (= (aref octets (1+ i)) 10))
            (vector-push-extend (aref octets i) out))))
      octets))

(defun w-null-device? (name)
  "Whether the Windows path NAME is the device NUL, in any directory."
  (string-equal "NUL" (subseq name (1+ (or (position-if (lambda (c) (find c "\\/")) name :from-end t) -1)))))

(defun w-file-open (name mode-string)
  "A W-FILE for the Windows path NAME opened as the fopen mode MODE-STRING (r, w, a, +; t for text), or
NIL."
  (let* ((read (find #\r mode-string)) (append (find #\a mode-string))
         (update (find #\+ mode-string))
         (key (w-new-path name))
         (existing (and key (w-file-octets key))))
    (when (w-null-device? name) (return-from w-file-open (make-w-file nil :null)))
    (when (member name '("CON" "CONIN$" "CONOUT$") :test #'string-equal)
      (return-from w-file-open (make-w-file nil (if read :input :output))))
    (when (or (null key) (and read (null existing)))
      (w-errno 2)
      (return-from w-file-open nil))
    ;; text read only (D150): the CRT gives LF for CR LF
    (when (and existing read (not update) (find #\t mode-string))
      (setq existing (w-text-octets existing)))
    (let ((file (make-w-file key nil))
          (data (make-array (if (and existing (or read append)) (length existing) 0)
                            :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
      (when (and existing (or read append))
        (setf (fill-pointer data) (length existing))
        (replace data existing))
      (setf (w-file/data file) data
            (w-file/writable file) (or (not read) update)
            (w-file/append file) append
            (w-file/dirty file) (not (or read append)))
      (when (w-file/dirty file) (w-file-store file))
      file)))

(defun w-file-store (file)
  "Persist FILE's buffered bytes if it has a backing path and unsaved changes, then clear its dirty
flag."
  (when (and (w-file/key file) (w-file/dirty file))
    (let* ((data (w-file/data file))
           (v (make-array (length data) :element-type '(unsigned-byte 8))))
      (replace v data)
      (store-file (w-file/key file) v)
      (setf (w-file/dirty file) nil))))

(defun w-console-write (file octets)
  "Write OCTETS as characters to the associated output or error stream and force output under the
output lock; to the console as they are when it is the program's terminal (D150)."
  (when (process/terminal *w-process*)
    (w-unlocked
     (lambda ()
       (call-with-masked-mutex *output-lock* (lambda () (dotimes (i (length octets)) (console-output-byte (aref octets i)))))))
    (return-from w-console-write nil))
  (let ((stream (if (eq (w-file/console file) :error)
                    (process/error-output *w-process*)
                    (process/output *w-process*)))
        (text (map 'string #'code-char octets)))
    (w-unlocked (lambda () (call-with-masked-mutex *output-lock* (lambda () (write-string text stream) (force-output stream)))))))

(defun w-file-write (file octets)
  "Writes OCTETS at FILE's position; returns their count, or -1."
  (cond ((member (w-file/console file) '(:output :error)) (w-console-write file octets) (length octets))
        ((eq (w-file/console file) :null) (length octets))
        ((pipe? (w-file/data file)) (w-pipe-write file octets))
        ((not (w-file/writable file)) -1)
        (t (let* ((data (w-file/data file))
                  (at (if (w-file/append file) (length data) (w-file/position file)))
                  (end (+ at (length octets))))
             (when (> end (array-dimension data 0))
               (setq data (adjust-array data (max end (* 2 (array-dimension data 0))) :fill-pointer (length data)))
               (setf (w-file/data file) data))
             (when (> end (length data))
               (let ((old (length data)))
                 (setf (fill-pointer data) end)
                 (fill data 0 :start old :end at)))
             (replace data octets :start1 at)
             (setf (w-file/position file) end (w-file/dirty file) t)
             (length octets)))))

(defun w-pipe-wait (pipe test)
  "PIPE-WAIT for the running thread, without the program's lock (D151)."
  (w-unlocked (lambda () (pipe-wait pipe (w-thread/task *w-thread*) test))))

(defun w-pipe-read (file count)
  "Up to COUNT octets of the pipe FILE reads, waiting for some; NIL at the end or when interrupted (D150)."
  (let ((pipe (w-file/data file)))
    (do () (nil)
      (multiple-value-bind (bytes end) (pipe-take pipe count)
        (when bytes (return bytes))
        (when (or end (eq (w-pipe-wait pipe (lambda () (or (> (pipe/count pipe) 0) (= (pipe/writers pipe) 0))))
                          :interrupted))
          (setf (w-file/eof file) t)
          (return nil))))))

(defun w-pipe-write (file octets)
  "Writes all of OCTETS into the pipe FILE writes, waiting for room; their count, or -1 when no reader is
left (D150)."
  (let ((pipe (w-file/data file)) (done 0))
    (do () ((>= done (length octets)) done)
      (let ((n (pipe-put pipe octets done)))
        (when (null n) (return -1))
        (incf done n)
        (when (and (< done (length octets))
                   (eq (w-pipe-wait pipe (lambda () (or (< (pipe/count pipe) 65536) (= (pipe/readers pipe) 0))))
                       :interrupted))
          (return -1))))))

(defvar *w-files-lock* (make-mutex :name "win32 files") "Over the counts of W-FILEs' holders.")

(defun w-file-keep (file)
  "One more handle or descriptor of a program holds FILE: a pipe's end stays open (D150)."
  (call-with-mutex *w-files-lock* (lambda () (incf (w-file/refs file))))
  file)

(defun w-file-drop (file)
  "A handle or descriptor of FILE closed: its bytes are stored, and a pipe's end closes with its last."
  (let ((pipe (w-file/data file))
        (left (call-with-mutex *w-files-lock* (lambda () (decf (w-file/refs file))))))
    (if (pipe? pipe)
        (when (= left 0)
          (call-with-mutex (pipe/lock pipe)
                           (lambda () (if (eq (w-file/console file) :pipe-read)
                                          (setf (pipe/readers pipe) 0)
                                          (setf (pipe/writers pipe) 0))))
          (pipe-wake pipe))
        (w-file-store file))))

(defun w-console-fetch (file)
  "Puts the console's next octets in FILE's PENDING (D150): the terminal's next line, or its next keys when
it reads raw, or the next line of the program's input stream.  NIL at the end or when interrupted."
  (let* ((process *w-process*) (terminal (process/terminal process))
         (octets (cond ((not (eq (w-file/console file) :input)) nil)
                       ((null terminal) (w-unlocked (lambda () (process-input-octets process 65536))))
                       (t (let ((r (w-unlocked (lambda () (tty-read-octets process (w-thread/task *w-thread*) terminal 65536 nil)))))
                            (and (vectorp r) r))))))
    (if (and octets (> (length octets) 0))
        (setf (w-file/pending file) octets)
        (progn (setf (w-file/eof file) t) nil))))

(defun w-console-read (file count)
  "Up to COUNT of the console's octets, waiting for some; none at the end."
  (let* ((have (or (w-file/pending file)
                   (and (> count 0) (not (pipe? (w-file/data file))) (w-console-fetch file))
                   (and (> count 0) (pipe? (w-file/data file)) (w-pipe-read file (max count 4096)))
                   (make-array 0 :element-type '(unsigned-byte 8))))
         (n (min count (length have))))
    (setf (w-file/pending file) (and (< n (length have)) (octet-subseq have n (length have))))
    (octet-subseq have 0 n)))

(defun w-file-line (file limit)
  "FILE's octets up to and with its next LF, LIMIT of them at most; none at the end."
  (if (or (w-file/console file) (w-file/pending file))
      (let ((out (octet-buffer '#())))
        (do ((b nil)) ((or (eql b 10) (>= (length out) limit)))
          (let ((v (w-file-read file 1)))
            (when (= (length v) 0) (return))
            (setq b (aref v 0))
            (vector-push-extend b out)))
        (octet-subseq out 0 (length out)))
      (let* ((data (w-file/data file)) (at (min (w-file/position file) (length data)))
             (end (min (length data) (+ at limit)))
             (newline (position 10 data :start at :end end)))
        (w-file-read file (- (if newline (1+ newline) end) at)))))

(defun w-file-read (file count)
  "Up to COUNT bytes from FILE's position, an octet vector (empty at the end)."
  (if (or (w-file/console file) (w-file/pending file))
      (w-console-read file count)
      (let* ((data (w-file/data file))
             (at (min (w-file/position file) (length data)))
             (n (max 0 (min count (- (length data) at))))
             (v (make-array n :element-type '(unsigned-byte 8))))
        (replace v data :start2 at :end2 (+ at n))
        (setf (w-file/position file) (+ at n))
        (when (< n count) (setf (w-file/eof file) t))
        v)))

(defun w-file-seek (file offset whence)
  "Seek FILE relative to start, current position or end according to WHENCE. Clear EOF and return
the new position, or -1 for a negative target."
  (let ((to (case whence (0 offset) (1 (+ (w-file/position file) offset))
              (t (+ (if (w-file/data file) (length (w-file/data file)) 0) offset)))))
    (if (< to 0) -1 (progn (setf (w-file/position file) to (w-file/eof file) nil) to))))

(defun w-new-fd (file)
  "Assign FILE the first unused descriptor, extending the program's descriptor table if necessary."
  (let ((table (win32/descriptors *w*)))
    (let ((free (position nil table)))
      (w-file-keep file)
      (if free
          (progn (setf (aref table free) file) free)
          (progn (vector-push-extend file table) (1- (length table)))))))

(defun w-fd (n)
  "Return the file for descriptor N, or NIL if the slot is empty or out of range."
  (let ((table (win32/descriptors *w*)))
    (and (<= 0 n) (< n (length table)) (aref table n))))

(defun w-file-of (address)
  "The W-FILE of the FILE at ADDRESS."
  (or (gethash address (win32/files *w*))
      (error "~X is not an open FILE." address)))

(defun w-new-stream (file &optional fd)
  "A FILE (48 bytes in the heap) for FILE; its _file field is a descriptor of it, a new one unless FD is
given."
  (let ((address (w-allocate 48 t)))
    (setf (gethash address (win32/files *w*)) file)
    (w-put-u32 (+ address 24) (or fd (w-new-fd file)))
    address))

(defun w-fopen ()
  "Open the supplied Windows path in the given CRT mode and return a FILE pointer, or zero on
failure."
  (w-fopen-named (w-string (%w-arg 0)) (w-string (%w-arg 1))))

(defun w-fopen-named (name mode)
  "A new FILE for the Windows path NAME opened in the fopen MODE, text unless MODE has b (D150), or zero."
  (let ((file (w-file-open name (if (find #\b mode) (remove #\t mode) (concatenate 'string mode "t")))))
    (if file (w-new-stream file) 0)))

(defun w-fdopen ()
  "Wrap an existing descriptor's file in a new FILE, returning zero for an invalid descriptor."
  (let ((file (w-fd (w-int 0))))
    (if file (w-new-stream file (w-int 0)) 0)))

(defun w-fclose ()
  "Flush the FILE and release its stream and matching descriptor unless it is a console stream."
  (let* ((address (%w-arg 0)) (file (w-file-of address)))
    (w-file-store file)
    (unless (member (w-file/console file) '(:input :output :error))
      (remhash address (win32/files *w*))
      (let ((fd (w-u32 (+ address 24))))
        (when (eq (w-fd fd) file) (setf (aref (win32/descriptors *w*) fd) nil) (w-file-drop file)))
      (w-free address))
    0))

(defun w-fflush ()
  "Store pending writes for one FILE, or for all registered streams when given NULL."
  (let ((address (%w-arg 0)))
    (if (eql address 0)
        (maphash (lambda (a file) (declare (ignore a)) (w-file-store file)) (win32/files *w*))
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
        (let ((file (w-file-of (%w-arg 3))) (total (* size count)) (done 0))
          ;; a console, or a file ungetc pushed back into, gives less than asked for before its end
          (do () ((>= done total))
            (let ((v (w-file-read file (- total done))))
              (when (= (length v) 0) (return))
              (w-write (+ (%w-arg 0) done) v)
              (incf done (length v))))
          (floor done size)))))

(defun w-fseek ()
  "Seek a stream by a signed 32-bit offset and return zero on success or -1 on failure."
  (if (< (w-file-seek (w-file-of (%w-arg 0)) (w-int 1) (w-int 2)) 0) -1 0))

(defun w-ftell ()
  "Return the byte position of the supplied FILE."
  (w-file/position (w-file-of (%w-arg 0))))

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
  (gethash (+ +w-data+ +w-iob+ 48) (win32/files *w*)))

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
or zero for EOF or no space."
  (let* ((buffer (%w-arg 0)) (n (w-int 1)) (file (w-file-of (%w-arg 2))))
    (if (< n 1)
        0
        (let ((v (w-file-line file (- n 1))))
          (cond ((and (= (length v) 0) (> n 1)) (setf (w-file/eof file) t) 0)
                (t (w-put-cstring buffer v) buffer))))))

(defun w-open ()
  "Translate CRT open flags to a stream mode and return a new descriptor, or -1 on failure."
  ;; _open(path, flags, mode): O_WRONLY 1, O_RDWR 2, O_APPEND 8, O_CREAT #x100, O_TRUNC #x200
  (let* ((flags (w-int 1))
         (mode (cond ((logtest flags #x200) (if (logtest flags 2) "w+" "w"))
                     ((logtest flags 8) "a")
                     ((logtest flags 2) (if (or (logtest flags #x100) (w-find-file (w-string (%w-arg 0)))) "r+" "w+"))
                     ((logtest flags 1) (if (w-find-file (w-string (%w-arg 0))) "r+" "w"))
                     (t "r")))
         (file (w-file-open (w-string (%w-arg 0)) (if (logtest flags #x4000) (concatenate 'string mode "t") mode))))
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
        (progn (w-file-drop file)
               (setf (aref (win32/descriptors *w*) (w-int 0)) nil)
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
  (let ((buffer (%w-arg 0)) (path (w-octets (w-windows-path (win32/cwd *w*)))))
    (if (< (length path) (w-int 1)) (progn (w-put-cstring buffer path) buffer) 0)))

