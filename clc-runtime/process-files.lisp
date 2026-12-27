;;; -*- mode: lisp; -*-
;;;; Foreign programs: paths, devices, pipes, open files (D90) and descriptors.
;;;; Part of the foreign-program runtime begun in processes.lisp.

(in-package "DJOS-SYSTEM")

;;; Paths and files

(defun normalize-path (path cwd)
  "PATH (absolute, or relative to the directory CWD) without . and .. and repeated slashes, as
\"/a/b\"; the root is \"/\"."
  (let ((reversed (fold-left (lambda (parents part)
                               (cond ((or (string= part "") (string= part ".")) parents)
                                     ((string= part "..") (rest parents))
                                     (t (cons part parents))))
                             '()
                             (split-string (if (and (> (length path) 0) (char= (char path 0) #\/))
                                               path
                                               (concatenate 'string cwd "/" path))
                                           #\/))))
    (if reversed (format nil "~{/~A~}" (reverse reversed)) "/")))

(defun directory-key (path)
  "Convert a normalized path to a directory key with one trailing slash, preserving the root."
  (if (string= path "/") "/" (concatenate 'string path "/")))

(defun real-path (root path)
  "The path in DJOS's tree of PATH, a normalized path of a program whose root is ROOT (D88)."
  (cond ((null root) path)
        ((string= path "/") root)
        (t (concatenate 'string root path))))

(defun view-path (root path)
  "The normalized PATH of DJOS's tree as a program whose root is ROOT names it: \"/\" for the root
itself, and for anything outside it."
  (cond ((null root) path)
        ((and (> (length path) (length root)) (string= root path :end2 (length root))
              (char= (char path (length root)) #\/))
         (subseq path (length root)))
        (t "/")))

(defun path-file-octets (path)
  "The bytes of the file PATH (a normalized path), or NIL when there is none."
  (unless (string= path "/")
    (let ((mount (mount-of path)))
      (and (not (and mount (string= (directory-key path) (car mount))))
           (entry-octets path mount)))))

(defun path-directory? (path)
  "Return true for the root, a mount point or an existing directory at normalized PATH."
  (let ((key (directory-key path)))
    (or (string= key "/")
        (and (find key *mounts* :key #'car :test #'string=) t)
        (and (directory-exists? key) t))))

(defun path-date (path)
  "Look up PATH's timestamp on its mount or in memory: zero without one, or after an error, which is reported."
  (let ((mount (mount-of path)))
    (or (reporting-errors "reading a file's date" (if mount (mount-call mount :date path) (cdr (gethash path *files*))))
        0)))

(defun directory-names (path)
  "The names in the directory PATH: its files and subdirectories (those that hold a file, and mount
points), sorted."
  (let* ((key (directory-key path)) (names '()))
    (flet ((add-rest (rest)
             (let ((slash (position #\/ rest)))
               (pushnew (if slash (subseq rest 0 slash) rest) names :test #'string=))))
      (maphash (lambda (file entry)
                 (declare (ignore entry))
                 (when (and (> (length file) (length key)) (string= key file :end2 (length key)))
                   (add-rest (subseq file (length key)))))
               *files*)
      (dolist (mount *mounts*)
        (let ((point (car mount)))
          (cond ((string= point key)
                 (dolist (rest (reporting-errors "listing a volume" (funcall (cdr mount) :files "" t))) (add-rest rest)))
                ((and (> (length point) (length key)) (string= key point :end2 (length key)))
                 (add-rest (subseq point (length key))))
                ((and (> (length key) (length point)) (string= point key :end2 (length point)))
                 (let ((start (subseq key (length point))))
                   (dolist (rest (reporting-errors "listing a volume" (funcall (cdr mount) :files start t)))
                     (add-rest (if (and (>= (length rest) (length start)) (string= start rest :end2 (length start)))
                                   (subseq rest (length start))
                                   rest)))))))))
    (sort (remove "" names :test #'string=) #'string<)))

;;; Devices and /proc/self (D89), in the program's terms: opened or stated before its root is looked at

(defun string-prefix? (prefix string)
  "Test whether STRING begins with PREFIX, comparing characters case-sensitively."
  (and (>= (length string) (length prefix)) (string= prefix string :end2 (length prefix))))

(defun fd-path-number (view)
  "N for /dev/fd/N and /proc/self/fd/N, else NIL."
  (let ((prefix (cond ((string-prefix? "/dev/fd/" view) "/dev/fd/") ((string-prefix? "/proc/self/fd/" view) "/proc/self/fd/"))))
    (and prefix (> (length view) (length prefix))
         (every #'digit-char-p (subseq view (length prefix)))
         (parse-integer view :start (length prefix)))))

(defun maps-text (process)
  "/proc/self/maps: a line per mapping, in address order."
  (with-output-to-string (out)
    (dolist (v (sort (copy-list (process/maps process)) #'< :key #'vma/start))
      (let ((p (vma/protection v)))
        (format out "~(~12,'0X-~12,'0X~) ~A~A~Ap ~8,'0X 00:00 0~%"
                (vma/start v) (vma/end v)
                (if (logbitp 0 p) "r" "-") (if (logbitp 1 p) "w" "-") (if (logbitp 2 p) "x" "-")
                (vma/offset v))))))

(defun open-special (process view flags)
  "openat of a device or of /proc/self (D89): a descriptor, a negative errno, or NIL when VIEW is
neither."
  (declare (ignore flags))
  (flet ((same (fd) (let ((d (process-fd process fd))) (if d (fd-install process d) (- +enoent+))))
         (text (string)
           (fd-install process (make-file-descriptor :kind :file :path view
                                                       :data (octet-buffer (map 'vector #'char-code string))))))
    (let ((n (fd-path-number view)))
      (cond ((string= view "/dev/null") (fd-install process (make-file-descriptor :kind :null :path view :writable t)))
            ((string= view "/dev/tty")
             (fd-install process (make-file-descriptor :kind :console :path view :writable t :direction :output
                                                         :terminal (process/terminal process))))
            ((string= view "/dev/stdin") (same 0))
            ((string= view "/dev/stdout") (same 1))
            ((string= view "/dev/stderr") (same 2))
            (n (same n))
            ((member view '("/dev/fd" "/proc/self/fd") :test #'string=)
             (let* ((table (process/descriptors process))
                    (names (remove nil (map-range 0 (length table)
                                                  (lambda (fd) (and (aref table fd) (format nil "~D" fd)))))))
               (fd-install process (make-file-descriptor :kind :directory :path view
                                                           :names (coerce (list* "." ".." names) 'vector)))))
            ((string= view "/dev/fb0")
             (if (framebuffer)
                 (fd-install process (make-file-descriptor :kind :framebuffer :path view :writable t))
                 (- +enoent+)))
            ((string= view "/proc/self/maps") (text (maps-text process)))
            ((string= view "/proc/self/exe") (open-path process (real-path (process/root process) (process/exe process)) 0))
            (t nil)))))

(defun special-stat (process view)
  "The stat bytes of a device or of /proc/self (D89), or NIL when VIEW is neither."
  (cond ((member view '("/dev/null" "/dev/tty") :test #'string=) (stat-bytes :console nil 0))
        ((and (string= view "/dev/fb0") (framebuffer)) (stat-bytes :console nil 0))
        ((member view '("/dev/stdin" "/dev/stdout" "/dev/stderr") :test #'string=)
         (let ((d (process-fd process (position view '("/dev/stdin" "/dev/stdout" "/dev/stderr") :test #'string=))))
           (and d (fd-stat d))))
        ((fd-path-number view) (let ((d (process-fd process (fd-path-number view)))) (and d (fd-stat d))))
        ((member view '("/dev" "/dev/fd" "/proc" "/proc/self" "/proc/self/fd") :test #'string=)
         (stat-bytes :directory nil 4096))
        ((string= view "/proc/self/maps") (stat-bytes :file nil 0))
        ((string= view "/proc/self/exe") (path-stat (real-path (process/root process) (process/exe process))))
        (t nil)))

;;; Pipes (D89): a 64 KiB circular buffer between the descriptions of its two ends

(defstruct (pipe (:conc-name pipe/) (:predicate pipe?) (:constructor make-pipe ()) (:copier nil))
  "A pipe's shared circular byte buffer, counts of open descriptions at each end and blocked tasks."
  (buffer (make-array 65536 :element-type '(unsigned-byte 8)) :read-only t)
  (start 0) (count 0)                   ; COUNT bytes from START, circular
  (readers 1) (writers 1)               ; the descriptions open on each end
  (puts 0) (takes 0)                    ; how many times bytes went in and out, for edge-triggered epoll
  (waiters '())                         ; the tasks blocked on it
  (lock (make-mutex :name "pipe") :read-only t))

(defun pipe-wake (pipe)
  "Wakes every task blocked on PIPE, so that it looks again."
  (dolist (task (call-with-mutex (pipe/lock pipe) (lambda () (pipe/waiters pipe))))
    (wake-task task)))

(defun pipe-wait (pipe task test)
  "Blocks TASK on PIPE until TEST is true (:DONE), or a signal or the end of its process interrupts
it (:INTERRUPTED)."
  (call-with-mutex (pipe/lock pipe) (lambda () (setf (pipe/waiters pipe) (cons task (pipe/waiters pipe)))))
  (unwind-protect (task-wait (process-task/block task) nil test)
    (call-with-mutex (pipe/lock pipe)
                     (lambda () (setf (pipe/waiters pipe) (remove task (pipe/waiters pipe) :count 1))))))

(defun pipe-take (pipe count)
  "Up to COUNT of the octets in PIPE, or NIL when it is empty, and whether that is the end: no writer is
left."
  (let ((bytes nil) (end nil))
    (call-with-mutex
     (pipe/lock pipe)
     (lambda ()
       (let ((n (min count (pipe/count pipe))))
         (cond ((> n 0)
                (let ((buffer (pipe/buffer pipe)) (start (pipe/start pipe)))
                  (setq bytes (make-array n :element-type '(unsigned-byte 8)))
                  (let ((first (min n (- 65536 start))))
                    (replace bytes buffer :start2 start :end2 (+ start first))
                    (replace bytes buffer :start1 first :end2 (- n first)))
                  (setf (pipe/start pipe) (logand (+ start n) 65535)
                        (pipe/count pipe) (- (pipe/count pipe) n))
                  (incf (pipe/takes pipe))))
               ((= (pipe/writers pipe) 0) (setq end t))))))
    (when bytes (pipe-wake pipe))
    (values bytes end)))

(defun pipe-put (pipe bytes start)
  "Copies into PIPE what it has room for of BYTES from START; how many went, or NIL when no reader is left."
  (prog1 (call-with-mutex
          (pipe/lock pipe)
          (lambda ()
            (if (= (pipe/readers pipe) 0)
                nil
                (let* ((n (min (- (length bytes) start) (- 65536 (pipe/count pipe))))
                       (buffer (pipe/buffer pipe))
                       (end (logand (+ (pipe/start pipe) (pipe/count pipe)) 65535))
                       (first (min n (- 65536 end))))
                  (replace buffer bytes :start1 end :start2 start :end2 (+ start first))
                  (replace buffer bytes :start2 (+ start first) :end2 (+ start n))
                  (setf (pipe/count pipe) (+ (pipe/count pipe) n))
                  (when (> n 0) (incf (pipe/puts pipe)))
                  n))))
    (pipe-wake pipe)))

(defun read-from-pipe (process task descriptor address count)
  "read of a pipe: what is there, up to COUNT bytes; 0 at the end (no writer left); else it waits."
  (let ((pipe (file-descriptor/pipe descriptor)))
    (do () (nil)
      (multiple-value-bind (bytes end) (pipe-take pipe count)
        (cond (bytes (return (if (user-write (process/space process) address bytes) (length bytes) (- +efault+))))
              ((or end (<= count 0)) (return 0))
              ((file-descriptor/nonblock descriptor) (return (- +eagain+)))
              ((eq (pipe-wait pipe task (lambda () (or (> (pipe/count pipe) 0) (= (pipe/writers pipe) 0))))
                   :interrupted)
               (return (- +eintr+))))))))

(defun write-to-pipe (task descriptor bytes)
  "write to a pipe: every byte, waiting for room; -EPIPE and SIGPIPE when no reader is left."
  (let ((pipe (file-descriptor/pipe descriptor)) (done 0) (total (length bytes)))
    (do () (nil)
      (let* ((n (pipe-put pipe bytes done)) (broken (null n)))
        (when n (incf done n))
        (cond (broken (signal-task task +sigpipe+)
                      (return (if (> done 0) done (- +epipe+))))
              ((>= done total) (return total))
              ((file-descriptor/nonblock descriptor) (return (if (> done 0) done (- +eagain+))))
              ((eq (pipe-wait pipe task (lambda () (or (< (pipe/count pipe) 65536) (= (pipe/readers pipe) 0))))
                   :interrupted)
               (return (if (> done 0) done (- +eintr+)))))))))

(defun current-task ()
  "Return the running thread's registered task, or NIL outside a program."
  (task-of-thread (current-thread-object)))

;;; Open files (D90): one per real path for every process, shared by the descriptions open on it;
;;; the bytes stay on the volume, read and written by range

(defstruct (open-file-state (:conc-name open-file-state/) (:predicate open-file-state?)
                            (:constructor make-open-file (path size)) (:copier nil))
  "File length and read window shared by open descriptions of the same volume path across processes."
  (path nil :read-only t)                                  ; the real path, a key of the volume
  size                                  ; the file's length in bytes
  (refs 0)                              ; the descriptions open on it
  (records nil)                         ; (pid type start end), half-open POSIX byte ranges
  (window nil) (window-start 0)         ; the bytes last read from the volume, and their offset
  (lock (make-mutex :name "open file") :read-only t))

(defvar *open-files* '() "The open files of programs: (real path . OPEN-FILE-STATE), one per path (D90).")
(defvar *open-files-lock* (make-mutex :name "open files")
  "Mutex protecting lookup and reference counting in the shared open-file registry.")

(defconstant +read-window+ 131072 "The bytes a read of an open file takes from the volume at least.")
(defconstant +read-limit+ 16777216
  "The most bytes one read of an open file returns (D90): a larger request is a short read, as past
Linux's own limit, so that a file larger than the heap is never read whole.")

(defun path-file-size (path)
  "The length of the file PATH (a normalized path), or NIL when there is none."
  (unless (string= path "/")
    (let ((mount (mount-of path)))
      (and (not (and mount (string= (directory-key path) (car mount))))
           (file-size path)))))

(defun open-file-acquire (path)
  "The open file of the existing file PATH, made when no description has it open, with one more
description counted."
  (call-with-mutex *open-files-lock*
                   (lambda ()
                     (let ((of (cdr (assoc path *open-files* :test #'string=))))
                       (unless of
                         (setq of (make-open-file path (or (path-file-size path) 0)))
                         (push (cons path of) *open-files*))
                       (incf (open-file-state/refs of))
                       of))))

(defun open-file-release (of)
  "A description open on OF closed: forgotten after the last."
  (call-with-mutex *open-files-lock*
                   (lambda ()
                     (when (<= (decf (open-file-state/refs of)) 0)
                       (setq *open-files* (remove of *open-files* :key #'cdr))))))

(defun open-file-read (of offset count)
  "Up to COUNT bytes of OF from OFFSET, an octet vector (none at or past its end)."
  (call-with-mutex
   (open-file-state/lock of)
   (lambda ()
     (let ((end (min (open-file-state/size of) (+ offset (max count 0)))))
       (if (>= offset end)
           (make-array 0 :element-type '(unsigned-byte 8))
           (let ((window (open-file-state/window of)) (start (open-file-state/window-start of)))
             (unless (and window (<= start offset) (<= end (+ start (length window))))
               (setq window (or (file-read-range (open-file-state/path of) offset (max (- end offset) +read-window+))
                                (make-array 0 :element-type '(unsigned-byte 8)))
                     start offset)
               (setf (open-file-state/window of) window (open-file-state/window-start of) start))
             (octet-subseq window (min (- offset start) (length window))
                            (max (min (- offset start) (length window)) (min (length window) (- end start))))))))))

(defun open-file-write (of offset bytes append)
  "Writes BYTES into OF at OFFSET, or at its end when APPEND (taken under its lock); the offset
after them."
  (call-with-mutex
   (open-file-state/lock of)
   (lambda ()
     (let ((at (if append (open-file-state/size of) offset)))
       (setf (open-file-state/window of) nil)
       (file-write-range (open-file-state/path of) at bytes)
       (setf (open-file-state/size of) (max (open-file-state/size of) (+ at (length bytes))))
       (+ at (length bytes))))))

(defun open-file-truncate (of size)
  "Makes OF SIZE bytes long."
  (call-with-mutex (open-file-state/lock of)
                   (lambda ()
                     (setf (open-file-state/window of) nil)
                     (file-truncate (open-file-state/path of) size)
                     (setf (open-file-state/size of) size))))

;;; Descriptors

(defstruct (file-descriptor (:conc-name file-descriptor/) (:predicate file-descriptor?) (:copier nil))
  "An open file description shared by descriptor numbers after duplication or fork, including the
current position and status flags. Close-on-exec belongs to each descriptor number separately."
  (kind nil :read-only t)                                  ; :console, :file, :directory, :null, :pipe-read, :pipe-write, ...
  (refs 0)                              ; the descriptors, in every process, that hold it (D89)
  (pipe nil :read-only t)                            ; a pipe end's PIPE
  (path nil :read-only t)
  (file nil)                            ; a regular file's OPEN-FILE-STATE (D90)
  (data nil)                            ; a :file without one: its bytes, an octet vector (/proc/self/maps)
  (position 0)
  (writable nil :read-only t)
  (append nil)
  (names nil)                           ; a directory's entries, from getdents64's first call
  (direction :output :read-only t)                   ; a console's: :input, :output or :error
  (terminal nil :read-only t)                        ; a console's TTY when it is one (D91)
  (nonblock nil)                        ; O_NONBLOCK
  (count 0) (semaphore nil :read-only t)             ; an eventfd's counter and EFD_SEMAPHORE (D87)
  (puts 0)                              ; how many times an eventfd was written, for edge-triggered epoll
  (interest '()))                       ; an epoll's: (fd events data last), (D87)

(defun process-fd (process fd)
  "Return PROCESS's open description at FD, or NIL for a closed or invalid descriptor number."
  (let ((table (process/descriptors process)))
    (and (integerp fd) (<= 0 fd) (< fd (length table)) (aref table fd))))

(defun fd-install (process descriptor &optional (minimum 0))
  "Install DESCRIPTOR in the first free slot at or above MINIMUM, growing the table if needed.
Count the reference and return the slot number."
  (let* ((table (process/descriptors process))
         (fd (or (and (< minimum (length table)) (position nil table :start minimum))
                 (let ((n (max (length table) minimum)))
                   (setf (process/descriptors process) (setq table (adjust-array table (* 2 (+ n 1)) :initial-element nil)))
                   n))))
    (setf (aref table fd) descriptor)
    (when descriptor (incf (file-descriptor/refs descriptor)))
    fd))

(defun fdes-release (descriptor)
  "One descriptor of DESCRIPTOR's was closed: when no descriptor holds it any more, a pipe end
closes (D89), and a file's open file counts one description less (D90)."
  (when (<= (decf (file-descriptor/refs descriptor)) 0)
    (let ((pipe (file-descriptor/pipe descriptor)) (file (file-descriptor/file descriptor)))
      (when file
        (setf (file-descriptor/file descriptor) nil)
        (open-file-release file))
      (when pipe
        (call-with-mutex (pipe/lock pipe)
                         (lambda ()
                           (if (eq (file-descriptor/kind descriptor) :pipe-read)
                               (decf (pipe/readers pipe))
                               (decf (pipe/writers pipe)))))
        (pipe-wake pipe)))))

(defun replace-record-range (records pid type start end)
  "Split only this owner's overlapping locks. Linux F_UNLCK (2) leaves the interval empty."
  (fold-left
   (lambda (kept record)
     (destructuring-bind (owner mode low high) record
       (if (and (= pid owner) (< low end) (< start high))
           (progn
             (when (< low start) (push (list owner mode low start) kept))
             (when (< end high) (push (list owner mode end high) kept))
             kept)
           (cons record kept))))
   (unless (= type 2) (list (list pid type start end))) records))

(defun file-record-lock (process descriptor command address)
  "Linux x86-64 struct flock, SEEK_SET and nonnegative offsets, as used by SQLite."
  (let* ((of (and descriptor (file-descriptor/file descriptor)))
         (space (process/space process)) (pid (process/pid process))
         (bytes (and of (user-read space address 32))))
    (unless of (return-from file-record-lock (- +ebadf+)))
    (unless bytes (return-from file-record-lock (- +efault+)))
    (let* ((mode (u16 bytes 0)) (start (u64 bytes 8)) (len (u64 bytes 16))
           (limit (ash 1 63)) (end (if (zerop len) limit (+ start len))))
      (unless (and (zerop (u16 bytes 2)) (<= mode (if (= command +f-getlk+) 1 2))
                   (< len limit) (< start end) (<= end limit))
        (return-from file-record-lock (- +einval+)))
      (when (and (= command +f-setlk+) (= mode 1) (not (file-descriptor/writable descriptor)))
        (return-from file-record-lock (- +ebadf+)))
      (let ((conflict
              (call-with-mutex (open-file-state/lock of)
                (lambda ()
                  (let ((other
                          (unless (= mode 2)
                            (find-if (lambda (record)
                                       (destructuring-bind (owner kind low high) record
                                         (and (/= owner pid) (or (= mode 1) (= kind 1))
                                              (< low end) (< start high))))
                                     (open-file-state/records of)))))
                    (when (and (= command +f-setlk+) (not other))
                      (setf (open-file-state/records of)
                            (replace-record-range (open-file-state/records of) pid mode start end)))
                    other)))))
        (if (= command +f-setlk+)
            (if conflict (- +eagain+) 0)
            (progn
              (if conflict
                  (destructuring-bind (owner kind low high) conflict
                    (put-u16 bytes 0 kind)
                    (put-u64 bytes 8 low)
                    (put-u64 bytes 16 (if (= high limit) 0 (- high low)))
                    (put-u32 bytes 24 owner))
                  (put-u16 bytes 0 2))
              (if (user-write space address bytes) 0 (- +efault+))))))))

(defun fd-close (process fd)
  "close: 0, or -EBADF when FD is not open."
  (let ((d (process-fd process fd)))
    (cond ((null d) (- +ebadf+))
          (t (let ((of (file-descriptor/file d)))
               (when of
                 (call-with-mutex (open-file-state/lock of)
                   (lambda ()
                     (setf (open-file-state/records of)
                           (remove (process/pid process) (open-file-state/records of) :key #'first))))))
             (setf (aref (process/descriptors process) fd) nil)
             (remhash fd (process/cloexec process))
             (fdes-release d)
             0))))

(defun process-close-all (process)
  "Attempt to close every descriptor in PROCESS, continuing past individual close errors."
  (dotimes (fd (length (process/descriptors process)))
    (reporting-errors "closing a program's descriptor" (fd-close process fd)))
  (when (process/win32 process)
    (w-stop-service (process/win32 process))   ; its service thread, before the handles and the memory go (D152)
    (w-shared-forget process)
    (w-release-handles (process/win32 process))))

(defun octet-buffer (bytes)
  "Copy BYTES into an adjustable octet vector with its fill pointer at the end."
  (let ((v (make-array (length bytes) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer (length bytes))))
    (replace v bytes)
    v))

(defun open-path (process path flags)
  "openat's work: a descriptor for the normalized PATH, or a negative errno."
  (let* ((access (logand flags +o-accmode+))
         (create (logtest flags +o-creat+)) (exclusive (logtest flags +o-excl+))
         (truncate (logtest flags +o-trunc+)) (append (logtest flags +o-append+))
         (directory-only (logtest flags +o-directory+))
         (directory (path-directory? path))
         (exists (and (not directory) (path-file-size path))))
    (cond (directory
           (if (/= access 0)
               (- +eisdir+)
               (fd-install process (make-file-descriptor :kind :directory :path path))))
          (directory-only (if exists (- +enotdir+) (- +enoent+)))
          ((and exists create exclusive) (- +eexist+))
          ((and (null exists) (not create)) (- +enoent+))
          ((and (null exists) (not (path-directory? (normalize-path ".." path)))) (- +enoent+))
          (t (let ((writable (/= access 0)))
               ;; the file made when absent, then its open file (D90), truncated by O_TRUNC
               (unless exists (store-file path (make-array 0 :element-type '(unsigned-byte 8))))
               (let ((file (open-file-acquire path)))
                 (when (and writable truncate (/= (open-file-state/size file) 0))
                   (open-file-truncate file 0))
                 (fd-install process
                              (make-file-descriptor :kind :file :path path :writable writable :append append
                                                     :file file))))))))

(defun fdes-size (descriptor)
  "The length of the file of DESCRIPTOR, a :FILE: its open file's, or its bytes'."
  (let ((file (file-descriptor/file descriptor)))
    (if file (open-file-state/size file) (length (file-descriptor/data descriptor)))))

(defun fdes-range (descriptor offset count)
  "Up to COUNT bytes of the file of DESCRIPTOR, a :FILE, from OFFSET: an octet vector."
  (let ((file (file-descriptor/file descriptor)))
    (if file
        (open-file-read file offset (min count +read-limit+))
        (let* ((data (file-descriptor/data descriptor)) (start (min offset (length data))))
          (octet-subseq data start (min (length data) (+ start count)))))))

(defun input-line-octets (stream)
  "The octets of STREAM's next line, its newline included, or at most 64 KiB of it; NIL at the end.
A character stream's characters are bytes, as a program's output is (CONSOLE-WRITE-STREAM); one
above 255 is its UTF-8 sequence (D150)."
  (let ((out (octet-buffer '#())) (characters (subtypep (stream-element-type stream) 'character)))
    (flet ((add (octet) (vector-push-extend octet out)))
      (do ((item nil)) ((or (eql item 10) (>= (length out) 65536)))
        (setq item (if characters (read-char stream nil nil) (read-byte stream nil nil)))
        (cond ((null item) (return))
              ((not characters) (add item))
              (t (setq item (char-code item))
                 (if (< item 256)
                     (add item)
                     (let ((extra (cond ((< item #x800) 1) ((< item #x10000) 2) (t 3))))
                       (add (logior (logand #xFF (ash #xF00 (- extra))) (ash item (* -6 extra))))
                       (do ((k (1- extra) (1- k))) ((< k 0))
                         (add (logior #x80 (logand #x3F (ash item (* -6 k))))))))))))
    (and (> (length out) 0) (octet-subseq out 0 (length out)))))

(defun process-input-octets (process count)
  "Up to COUNT octets of PROCESS's input stream (D150), an octet vector: what is left of the line
last taken, else the next line, which may wait for whoever writes the stream; none at its end."
  (let* ((input (process/input process))
         (have (or (cdr input) (and input (input-line-octets (car input)))
                   (make-array 0 :element-type '(unsigned-byte 8))))
         (n (min count (length have))))
    (when input (setf (cdr input) (and (< n (length have)) (octet-subseq have n (length have)))))
    (octet-subseq have 0 n)))

(defun fd-read (process descriptor address count)
  "Read up to COUNT bytes from DESCRIPTOR into PROCESS at ADDRESS.  Return the byte count, zero at
EOF or a negative errno."
  (case (file-descriptor/kind descriptor)
    (:eventfd (eventfd-read process descriptor address count))
    (:epoll (- +einval+))
    (:console (let ((terminal (file-descriptor/terminal descriptor)))  ; without a terminal: the input stream
                (if terminal
                    (tty-read process (current-task) terminal address count (file-descriptor/nonblock descriptor))
                    (let ((bytes (process-input-octets process count)))
                      (if (user-write (process/space process) address bytes) (length bytes) (- +efault+))))))
    (:null 0)
    (:pipe-read (read-from-pipe process (current-task) descriptor address count))
    (:pipe-write (- +ebadf+))
    (:directory (- +eisdir+))
    (t (let* ((file (file-descriptor/file descriptor))
              (position (file-descriptor/position descriptor))
              (data (if file
                        (open-file-read file position (min count +read-limit+))
                        (file-descriptor/data descriptor)))
              (start (if file 0 position))
              (n (max 0 (min count (- (length data) start)))))
         (if (= n 0)
             0
             (if (user-write (process/space process) address data :start start :end (+ start n))
                 (progn (setf (file-descriptor/position descriptor) (+ position n)) n)
                 (- +efault+)))))))

(defun console-write (process descriptor bytes)
  "Send terminal bytes directly to the console; otherwise use PROCESS's redirected stream."
  (if (file-descriptor/terminal descriptor)
      ;; the terminal's bytes are already UTF-8: to the console as they are (D91); the console
      ;; itself makes LF CR LF, which is ONLCR
      (call-with-masked-mutex *output-lock* (lambda () (dotimes (i (length bytes)) (console-output-byte (aref bytes i)))))
      (console-write-stream process descriptor bytes)))

(defun console-write-stream (process descriptor bytes)
  "Write BYTES as character codes to PROCESS's output or error stream and flush under the output
lock."
  (let ((stream (if (eq (file-descriptor/direction descriptor) :error)
                    (process/error-output process)
                    (process/output process)))
        (text (map 'string #'code-char bytes)))
    ;; one write appears whole, as on a terminal, even with other programs writing
    (call-with-masked-mutex *output-lock* (lambda () (write-string text stream) (force-output stream)))))

(defun fd-write (process descriptor address count)
  "Copy COUNT bytes from ADDRESS in PROCESS to DESCRIPTOR, returning a byte count or negative
errno."
  (let ((bytes (user-read (process/space process) address count)))
    (if bytes (fd-write-octets process descriptor bytes) (- +efault+))))

(defun fd-write-octets (process descriptor bytes)
  "Writes the octet vector BYTES to DESCRIPTOR; returns the count written or a negative errno."
  (let ((count (length bytes)))
    (cond ((eq (file-descriptor/kind descriptor) :console) (console-write process descriptor bytes) count)
          ((eq (file-descriptor/kind descriptor) :null) count)
          ((eq (file-descriptor/kind descriptor) :pipe-write) (write-to-pipe (current-task) descriptor bytes))
          ((eq (file-descriptor/kind descriptor) :pipe-read) (- +ebadf+))
          ((eq (file-descriptor/kind descriptor) :eventfd) (eventfd-write process descriptor bytes))
          ((eq (file-descriptor/kind descriptor) :epoll) (- +einval+))
          ((eq (file-descriptor/kind descriptor) :directory) (- +eisdir+))
          ((eq (file-descriptor/kind descriptor) :framebuffer) (- +einval+))   ; pixels are written through the mapping
          ((not (file-descriptor/writable descriptor)) (- +ebadf+))
          ((file-descriptor/file descriptor)          ; through to the volume (D90)
           (handler-case
               (progn (setf (file-descriptor/position descriptor)
                            (open-file-write (file-descriptor/file descriptor) (file-descriptor/position descriptor) bytes
                                              (file-descriptor/append descriptor)))
                      count)
             (file-error () (- +eio+))))
          (t (let* ((data (file-descriptor/data descriptor))
                    (position (if (file-descriptor/append descriptor) (length data) (file-descriptor/position descriptor)))
                    (end (+ position count)))
               (when (> end (length data))
                 (when (> end (array-dimension data 0))
                   (setq data (adjust-array data (max end (* 2 (array-dimension data 0)))))
                   (setf (file-descriptor/data descriptor) data))
                 (let ((old (fill-pointer data)))
                   (setf (fill-pointer data) end)
                   (fill data 0 :start old :end end)))
               (replace data bytes :start1 position)
               (setf (file-descriptor/position descriptor) end)
               count)))))

(defun stat-bytes (kind path size)
  "Linux's struct stat (144 bytes) for a :file, :directory, :console or :fifo; PATH NIL for one
that is none of DJOS's files (D89)."
  (let ((b (zero-octets 144))
        (mtime (max 0 (- (if (or (eq kind :console) (null path)) 0 (path-date path)) 2208988800))))
    (put-u64 b 0 1)                                         ; st_dev
    (put-u64 b 8 (1+ (logand (sxhash (or path "")) #xFFFFFFF))) ; st_ino
    (put-u64 b 16 (if (eq kind :directory) 2 1))            ; st_nlink
    (put-u32 b 24 (case kind (:directory #o40755) (:console #o20620) (:fifo #o10600) (t #o100644)))
    (put-u64 b 48 size)
    (put-u64 b 56 4096)
    (put-u64 b 64 (ceiling size 512))
    (dolist (o '(72 88 104)) (put-u64 b o mtime))
    b))

(defun path-stat (path)
  "The stat bytes of the normalized PATH, or NIL when nothing is there."
  (cond ((path-directory? path) (stat-bytes :directory path 4096))
        (t (let ((size (path-file-size path)))
             (and size (stat-bytes :file path size))))))

(defun fd-stat (descriptor)
  "Build Linux stat bytes for DESCRIPTOR, using the current size for regular files."
  (case (file-descriptor/kind descriptor)
    (:console (stat-bytes :console nil 0))
    (:directory (stat-bytes :directory (file-descriptor/path descriptor) 4096))
    (:file (stat-bytes :file (file-descriptor/path descriptor) (fdes-size descriptor)))
    ((:pipe-read :pipe-write) (stat-bytes :fifo nil 0))
    (t (stat-bytes :console nil 0))))

(defun getdents (process descriptor address count)
  "getdents64: as many entries as fit in COUNT bytes, \".\" and \"..\" first."
  (unless (eq (file-descriptor/kind descriptor) :directory) (return-from getdents (- +enotdir+)))
  (unless (file-descriptor/names descriptor)
    (setf (file-descriptor/names descriptor) (coerce (list* "." ".." (directory-names (file-descriptor/path descriptor))) 'vector)))
  (let* ((names (file-descriptor/names descriptor)) (out (zero-octets count))
         (used 0) (i (file-descriptor/position descriptor)))
    (do () ((>= i (length names)))
      (let* ((name (aref names i))
             (reclen (round-up (+ 19 (length name) 1) 8))
             (path (normalize-path name (file-descriptor/path descriptor))))
        (when (> (+ used reclen) count) (return))
        (put-u64 out used (1+ (logand (sxhash path) #xFFFFFFF)))
        (put-u64 out (+ used 8) (1+ i))
        (setf (aref out (+ used 16)) (logand reclen 255) (aref out (+ used 17)) (ash reclen -8))
        (setf (aref out (+ used 18)) (if (or (< i 2) (path-directory? path)) 4 8))   ; DT_DIR, DT_REG
        (dotimes (k (length name)) (setf (aref out (+ used 19 k)) (logand (char-code (char name k)) 255)))
        (incf used reclen)
        (incf i)))
    (when (and (= used 0) (< i (length names))) (return-from getdents (- +einval+)))
    (setf (file-descriptor/position descriptor) i)
    (if (user-write (process/space process) address out :end used) used (- +efault+))))
