;;;; Foreign programs (D85, D86; STRATEGY.md M11 steps 3-5): Linux x86-64 ELF executables, each run by
;;;; one ring-3 thread in an address space of its own.  RUN-PROGRAM maps an ET_EXEC file's PT_LOAD
;;;; segments, builds the initial stack (argc, argv, envp, the auxiliary vector) and waits for the
;;;; program's exit status.  A program's SYSCALL arrives at %SYSCALL (static root slot 15), on the
;;;; program's own thread, whose Lisp object finds its process.
;;;;
;;;; Ring-3 memory is reached only through the kernel's GENERIC-USER-COPY (%USER-COPY-IN/-OUT), page
;;;; by page through the frames' identity addresses, so SMEP and SMAP stay on.  Descriptors are
;;;; files of the mount table (%*MOUNTS*) or the volume in memory, read whole when opened and
;;;; written back whole when closed (as CL's file streams do), directories, and the console.
;;;;
;;;; Memory (D86): a process's mappings (%VMA) say what each range of ring 3 may hold and how it is
;;;; protected; the image's segments and the top of the stack are mapped at load, everything else
;;;; (anonymous mmap, the brk heap, the rest of the stack) on the first touch, when the page fault
;;;; arrives here from the kernel.  Another exception, or a fault outside a mapping or against its
;;;; protection, ends the process with a signal.  When it has ended, every frame of its address
;;;; space goes back to the pool (%ADDRESS-SPACE-FREE).

(in-package "DJOS-SYSTEM")

(defstruct (process (:constructor %make-process (space path thread output error-output)) (:copier nil))
  space                                 ; the PML4's address
  path                                  ; the program's name, argv[0]
  thread                                ; the THREAD object of its ring-3 thread
  output error-output                   ; the streams of descriptors 1 and 2
  (exit-code nil)                       ; its exit status, once it called exit
  (signal nil)                          ; the signal that ended it, if one did
  (released nil)                        ; true once its address space went back to the pool
  (maps '())                            ; its mappings (%VMA), unordered
  (pid 0)
  (descriptors (make-array 16 :initial-element nil :adjustable t))
  (cwd "/")
  (break-start 0) (break 0)             ; brk: the heap's first byte and its end
  (map-next #x100000000000))            ; where the next anonymous mmap goes

(defvar %*processes* '() "The running programs: (thread . process).")
(defvar %*process-lock* (make-mutex :name "processes"))
(defvar %*output-lock* (make-mutex :name "program output"))
(defvar %*next-pid* 2)

(defun %process-of-thread (thread)
  (call-with-mutex %*process-lock* (lambda () (cdr (assoc thread %*processes*)))))

;;; Linux's numbers

(defconstant %+enoent+ 2) (defconstant %+ebadf+ 9) (defconstant %+enomem+ 12) (defconstant %+efault+ 14)
(defconstant %+eexist+ 17) (defconstant %+enotdir+ 20) (defconstant %+eisdir+ 21) (defconstant %+einval+ 22)
(defconstant %+enotty+ 25) (defconstant %+erange+ 34) (defconstant %+enosys+ 38) (defconstant %+enodev+ 19)
(defconstant %+at-fdcwd+ -100)

;;; Ring-3 memory

(defvar %*demand-process* nil
  "The process whose system call runs (bound by %SYSCALL): a copy that meets a page of its mappings
not yet filled fills it, as the program's own touch would (D86).")

(defun %user-fill (address count write)
  "Fills the pages of %*DEMAND-PROCESS*'s mappings in [ADDRESS, ADDRESS + COUNT) that are not there
yet, where the mapping allows the access (WRITE or read); true when it filled any."
  (let ((process %*demand-process*) (filled nil))
    (when process
      (loop for page from (logandc2 address 4095) below (+ address count) by 4096
            do (let* ((v (%vma-at process page)) (protection (if v (%vma-protection v) 0)))
                 (unless (if write (logbitp 1 protection) (/= protection 0)) (return))
                 (when (eql 0 (%user-query (process-space process) page))
                   (when (eql 0 (%user-map (process-space process) page)) (return))
                   (unless (= protection 7) (%protect-pages (process-space process) page (+ page 4096) protection))
                   (setq filled t)))))
    filled))

(defun %user-read (space address count)
  "COUNT bytes of SPACE's ring-3 memory from ADDRESS, an octet vector, or NIL when a page of them is
not mapped."
  (let ((bytes (make-array count :element-type '(unsigned-byte 8))))
    (flet ((copy () (= (%user-copy-in (%octet-data bytes) space address count) count)))
      (and (or (= count 0) (copy) (and (%user-fill address count nil) (copy)))
           bytes))))

(defun %user-write (space address bytes &key (start 0) (end (length bytes)))
  "Writes BYTES from START to END into SPACE's ring-3 memory at ADDRESS; NIL when a page is not
mapped, else T."
  (let* ((count (- end start))
         (data (or (and (= start 0) (%octet-data bytes))
                   (let ((copy (make-array count :element-type '(unsigned-byte 8))))
                     (replace copy bytes :start2 start :end2 end)
                     (%octet-data copy)))))
    ;; the kernel copies from the octet vector's start: an array's data begins at its index 0
    (flet ((copy () (= (%user-copy-out data space address count) count)))
      (or (= count 0) (copy) (and (%user-fill address count t) (copy))))))

(defun %user-write-u64 (space address value)
  (let ((b (make-array 8 :element-type '(unsigned-byte 8))))
    (%put-u64 b 0 (ldb (byte 64 0) value))
    (%user-write space address b)))

(defun %user-u64 (space address)
  "The unsigned 64-bit word at ADDRESS in ring 3, or NIL."
  (let ((b (%user-read space address 8)))
    (and b (%le b 0 8))))

(defun %user-string (space address &optional (limit 4096))
  "The NUL-terminated string at ADDRESS in ring 3 (bytes as Latin-1 characters), or NIL when it is
not mapped or longer than LIMIT."
  (let ((out (make-string-output-stream)) (a address))
    (loop
      (let* ((n (min (- 4096 (logand a 4095)) 256))
             (b (%user-read space a n)))
        (unless b (return nil))
        (let ((nul (position 0 b)))
          (loop for i below (or nul n) do (write-char (code-char (aref b i)) out))
          (when nul (return (get-output-stream-string out))))
        (setq a (+ a n))
        (when (> (- a address) limit) (return nil))))))

;;; Loading

(defun %le (bytes start count)
  "The little-endian unsigned integer of COUNT bytes of BYTES from START."
  (let ((value 0))
    (dotimes (k count value)
      (setq value (logior value (ash (aref bytes (+ start k)) (* 8 k)))))))

(defun %map-user-range (space start end)
  "Maps zeroed pages for ring 3 over [START, END) where none is mapped; NIL when memory runs out."
  (loop for page from (logandc2 start 4095) below end by 4096
        always (/= 0 (%user-map space page))))

;;; Mappings (D86)

(defstruct (%vma (:constructor %make-vma (start end protection)) (:copier nil))
  start end                             ; page-aligned: [start, end)
  protection)                           ; bit 0 read, 1 write, 2 execute; 0 none

(defun %page-up (n) (* 4096 (ceiling n 4096)))

(defun %vma-at (process address)
  (find-if (lambda (v) (and (<= (%vma-start v) address) (< address (%vma-end v)))) (process-maps process)))

(defun %vma-remove (process start end)
  "Takes [START, END) out of PROCESS's mappings, splitting those that straddle it."
  (let ((kept '()))
    (dolist (v (process-maps process))
      (let ((a (%vma-start v)) (b (%vma-end v)))
        (if (or (<= b start) (<= end a))
            (push v kept)
            (progn (when (< a start) (push (%make-vma a start (%vma-protection v)) kept))
                   (when (< end b) (push (%make-vma end b (%vma-protection v)) kept))))))
    (setf (process-maps process) kept)))

(defun %vma-add (process start end protection)
  (%vma-remove process start end)
  (push (%make-vma start end protection) (process-maps process)))

(defun %protect-pages (space start end protection)
  (when (< start end)
    (%user-protect space start (floor (- end start) 4096) protection)))

(defun %elf-load (space bytes)
  "Maps the PT_LOAD segments of the ELF executable BYTES into SPACE.  Returns its entry point, the
ring-3 address of its program headers (0 when no segment holds them), their number and the end of
the highest segment."
  (unless (and (>= (length bytes) 64) (= (%le bytes 0 4) #x464C457F)
               (= (aref bytes 4) 2) (= (aref bytes 5) 1))
    (error "Not a 64-bit little-endian ELF file."))
  (unless (= (%le bytes 18 2) #x3E)
    (error "Not an x86-64 ELF file."))
  (unless (= (%le bytes 16 2) 2)
    (error "Only ET_EXEC executables run so far (STRATEGY.md M11 step 7)."))
  (let ((entry (%le bytes 24 8)) (phoff (%le bytes 32 8))
        (phentsize (%le bytes 54 2)) (phnum (%le bytes 56 2)) (phdr 0) (top 0)
        (pages (make-hash-table)))       ; page -> the union of its segments' protections
    (when (> (+ phoff (* phnum phentsize)) (length bytes))
      (error "The program headers lie outside the file."))
    (dotimes (i phnum)
      (let* ((h (+ phoff (* i phentsize)))
             (offset (%le bytes (+ h 8) 8)) (vaddr (%le bytes (+ h 16) 8))
             (filesz (%le bytes (+ h 32) 8)) (memsz (%le bytes (+ h 40) 8)))
        (when (= (%le bytes h 4) 1)            ; PT_LOAD
          (when (or (> (+ offset filesz) (length bytes)) (> filesz memsz)
                    (>= (+ vaddr memsz) #x800000000000))
            (error "Segment ~D of the program is malformed." i))
          ;; zeroed pages, so the part beyond the file's bytes (.bss) reads 0
          (unless (%map-user-range space vaddr (+ vaddr memsz))
            (error "No memory left for the program."))
          (unless (%user-write space vaddr bytes :start offset :end (+ offset filesz))
            (error "Segment ~D of the program cannot be written." i))
          (setq top (max top (+ vaddr memsz)))
          ;; p_flags: 1 execute, 2 write, 4 read
          (let* ((flags (%le bytes (+ h 4) 4))
                 (protection (logior (if (logtest flags 4) 1 0) (if (logtest flags 2) 2 0) (if (logtest flags 1) 4 0))))
            (loop for page from (logandc2 vaddr 4095) below (+ vaddr memsz) by 4096
                  do (setf (gethash page pages) (logior protection (gethash page pages 0)))))
          (when (and (<= offset phoff) (< phoff (+ offset filesz)))
            (setq phdr (+ vaddr (- phoff offset)))))))
    ;; the protections once every segment is written; one mapping per page
    (let ((maps '()))
      (maphash (lambda (page protection)
                 (unless (= protection 7) (%protect-pages space page (+ page 4096) protection))
                 (push (%make-vma page (+ page 4096) protection) maps))
               pages)
      (values entry phdr phnum top maps))))

(defconstant %+stack-top+ #x7FFFFFFFF000 "The top of a program's stack (ring 3).")
(defconstant %+stack-bytes+ (* 8 1024 1024) "The size of a program's stack mapping (RLIMIT_STACK's usual).")

(defun %initial-stack (space arguments environment entry phdr phnum)
  "Maps the stack of SPACE and writes the System V initial stack: argc, the argv and envp pointers
(each list ends in 0), the auxiliary vector, and above them the strings and 16 random bytes.
Returns the stack pointer, 16-byte aligned."
  ;; the pages the initial stack takes are mapped now, the rest of the stack on first touch
  (let ((bytes (+ 4096 (reduce #'+ (mapcar (lambda (s) (+ 9 (length s))) (append arguments environment))))))
    (unless (%map-user-range space (- %+stack-top+ (%page-up (* 2 bytes))) %+stack-top+)
      (error "No memory left for the program's stack.")))
  (let ((top %+stack-top+))
    (flet ((put-string (string)
             (let ((b (make-array (1+ (length string)) :element-type '(unsigned-byte 8) :initial-element 0)))
               (dotimes (k (length string)) (setf (aref b k) (logand (char-code (char string k)) 255)))
               (setq top (- top (length b)))
               (%user-write space top b)
               top)))
      (let* ((argv (mapcar #'put-string arguments))
             (envp (mapcar #'put-string environment))
             (platform (put-string "x86_64"))
             (random (let ((b (make-array 16 :element-type '(unsigned-byte 8))))
                       (dotimes (k 16) (setf (aref b k) (random 256)))
                       (setq top (logandc2 (- top 16) 15))
                       (%user-write space top b)
                       top))
             ;; AT_PHDR AT_PHENT AT_PHNUM AT_PAGESZ AT_ENTRY AT_UID AT_EUID AT_GID AT_EGID AT_SECURE
             ;; AT_RANDOM AT_PLATFORM AT_NULL
             (items (append (list (length argv)) argv (list 0) envp (list 0)
                            (list 3 phdr 4 56 5 phnum 6 4096 9 entry 11 0 12 0 13 0 14 0 23 0
                                  25 random 15 platform 0 0)))
             (rsp (logandc2 (- top (* 8 (length items))) 15))
             (block (make-array (* 8 (length items)) :element-type '(unsigned-byte 8))))
        (loop for item in items for i from 0 do (%put-u64 block (* 8 i) item))
        (%user-write space rsp block)
        rsp))))

;;; Paths and files

(defun %normalize-path (path cwd)
  "PATH (absolute, or relative to the directory CWD) without . and .. and repeated slashes, as
\"/a/b\"; the root is \"/\"."
  (let ((parts '()))
    (dolist (part (%split-string (if (and (> (length path) 0) (char= (char path 0) #\/))
                                     path
                                     (concatenate 'string cwd "/" path))
                                 #\/))
      (cond ((or (string= part "") (string= part ".")))
            ((string= part "..") (pop parts))
            (t (push part parts))))
    (if parts (format nil "~{/~A~}" (reverse parts)) "/")))

(defun %directory-key (path) (if (string= path "/") "/" (concatenate 'string path "/")))

(defun %path-file-octets (path)
  "The bytes of the file PATH (a normalized path), or NIL when there is none."
  (unless (string= path "/")
    (let ((mount (%mount-of path)))
      (and (not (and mount (string= (%directory-key path) (car mount))))
           (%file-octets path mount)))))

(defun %path-directory-p (path)
  (let ((key (%directory-key path)))
    (or (string= key "/")
        (and (find key %*mounts* :key #'car :test #'string=) t)
        (and (%directory-exists-p key) t))))

(defun %path-date (path)
  (let ((mount (%mount-of path)))
    (or (ignore-errors (if mount (%mount-call mount :date path) (cdr (gethash path %*files*))))
        0)))

(defun %directory-names (path)
  "The names in the directory PATH: its files and subdirectories (those that hold a file, and mount
points), sorted."
  (let* ((key (%directory-key path)) (names '()))
    (flet ((add-rest (rest)
             (let ((slash (position #\/ rest)))
               (pushnew (if slash (subseq rest 0 slash) rest) names :test #'string=))))
      (maphash (lambda (file entry)
                 (declare (ignore entry))
                 (when (and (> (length file) (length key)) (string= key file :end2 (length key)))
                   (add-rest (subseq file (length key)))))
               %*files*)
      (dolist (mount %*mounts*)
        (let ((point (car mount)))
          (cond ((string= point key)
                 (dolist (rest (ignore-errors (funcall (cdr mount) :files "" t))) (add-rest rest)))
                ((and (> (length point) (length key)) (string= key point :end2 (length key)))
                 (add-rest (subseq point (length key))))
                ((and (> (length key) (length point)) (string= point key :end2 (length point)))
                 (let ((start (subseq key (length point))))
                   (dolist (rest (ignore-errors (funcall (cdr mount) :files start t)))
                     (add-rest (if (and (>= (length rest) (length start)) (string= start rest :end2 (length start)))
                                   (subseq rest (length start))
                                   rest)))))))))
    (sort (remove "" names :test #'string=) #'string<)))

;;; Descriptors

(defstruct (%file-descriptor (:conc-name %fdes-) (:copier nil))
  kind                                  ; :console, :file or :directory
  path
  (data nil)                            ; a file's bytes, an adjustable octet vector
  (position 0)
  (writable nil)
  (append nil)
  (dirty nil)
  (names nil)                           ; a directory's entries, from getdents64's first call
  (direction :output))                  ; a console's: :input, :output or :error

(defun %process-fd (process fd)
  (let ((table (process-descriptors process)))
    (and (integerp fd) (<= 0 fd) (< fd (length table)) (aref table fd))))

(defun %fd-install (process descriptor &optional (minimum 0))
  (let* ((table (process-descriptors process))
         (fd (or (loop for i from minimum below (length table) unless (aref table i) return i)
                 (let ((n (max (length table) minimum)))
                   (setf (process-descriptors process) (setq table (adjust-array table (* 2 (+ n 1)) :initial-element nil)))
                   n))))
    (setf (aref table fd) descriptor)
    fd))

(defun %fd-flush (descriptor)
  (when (%fdes-dirty descriptor)
    (%store-file (%fdes-path descriptor) (coerce (%fdes-data descriptor) '(simple-array (unsigned-byte 8) (*))))
    (setf (%fdes-dirty descriptor) nil)))

(defun %process-close-all (process)
  (let ((table (process-descriptors process)))
    (dotimes (fd (length table))
      (let ((d (aref table fd)))
        (when d (ignore-errors (%fd-flush d)) (setf (aref table fd) nil))))))

(defun %octet-buffer (bytes)
  (let ((v (make-array (length bytes) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer (length bytes))))
    (replace v bytes)
    v))

(defun %open-path (process path flags)
  "openat's work: a descriptor for the normalized PATH, or a negative errno."
  (let* ((access (logand flags 3))
         (create (logtest flags #o100)) (exclusive (logtest flags #o200))
         (truncate (logtest flags #o1000)) (append (logtest flags #o2000))
         (directory-only (logtest flags #o200000))
         (directory (%path-directory-p path))
         (bytes (and (not directory) (%path-file-octets path))))
    (cond (directory
           (if (/= access 0)
               (- %+eisdir+)
               (%fd-install process (make-%file-descriptor :kind :directory :path path))))
          (directory-only (if bytes (- %+enotdir+) (- %+enoent+)))
          ((and bytes create exclusive) (- %+eexist+))
          ((and (null bytes) (not create)) (- %+enoent+))
          ((and (null bytes) (not (%path-directory-p (%normalize-path ".." path)))) (- %+enoent+))
          (t (let ((writable (/= access 0)))
               (%fd-install process
                            (make-%file-descriptor
                             :kind :file :path path :writable writable :append append
                             :data (%octet-buffer (if (or truncate (null bytes)) #() bytes))
                             :dirty (and writable (or truncate (null bytes))))))))))

(defun %fd-read (process descriptor address count)
  (case (%fdes-kind descriptor)
    (:console 0)                        ; no console input for programs yet: end of file
    (:directory (- %+eisdir+))
    (t (let* ((data (%fdes-data descriptor)) (position (%fdes-position descriptor))
              (n (max 0 (min count (- (length data) position)))))
         (if (= n 0)
             0
             (if (%user-write (process-space process) address data :start position :end (+ position n))
                 (progn (setf (%fdes-position descriptor) (+ position n)) n)
                 (- %+efault+)))))))

(defun %console-write (process descriptor bytes)
  (let ((stream (if (eq (%fdes-direction descriptor) :error)
                    (process-error-output process)
                    (process-output process)))
        (text (map 'string #'code-char bytes)))
    ;; one write appears whole, as on a terminal, even with other programs writing
    (call-with-mutex %*output-lock* (lambda () (write-string text stream) (force-output stream)))))

(defun %fd-write (process descriptor address count)
  (let ((bytes (%user-read (process-space process) address count)))
    (cond ((null bytes) (- %+efault+))
          ((eq (%fdes-kind descriptor) :console) (%console-write process descriptor bytes) count)
          ((eq (%fdes-kind descriptor) :directory) (- %+eisdir+))
          ((not (%fdes-writable descriptor)) (- %+ebadf+))
          (t (let* ((data (%fdes-data descriptor))
                    (position (if (%fdes-append descriptor) (length data) (%fdes-position descriptor)))
                    (end (+ position count)))
               (when (> end (length data))
                 (when (> end (array-dimension data 0))
                   (setq data (adjust-array data (max end (* 2 (array-dimension data 0)))))
                   (setf (%fdes-data descriptor) data))
                 (let ((old (fill-pointer data)))
                   (setf (fill-pointer data) end)
                   (fill data 0 :start old :end end)))
               (replace data bytes :start1 position)
               (setf (%fdes-position descriptor) end (%fdes-dirty descriptor) t)
               count)))))

(defun %stat-bytes (kind path size)
  "Linux's struct stat (144 bytes) for a :file, :directory or :console."
  (let ((b (make-array 144 :element-type '(unsigned-byte 8) :initial-element 0))
        (mtime (max 0 (- (if (eq kind :console) 0 (%path-date path)) 2208988800))))
    (%put-u64 b 0 1)                                         ; st_dev
    (%put-u64 b 8 (1+ (logand (sxhash (or path "")) #xFFFFFFF))) ; st_ino
    (%put-u64 b 16 (if (eq kind :directory) 2 1))            ; st_nlink
    (%put-u32 b 24 (case kind (:directory #o40755) (:console #o20620) (t #o100644)))
    (%put-u64 b 48 size)
    (%put-u64 b 56 4096)
    (%put-u64 b 64 (ceiling size 512))
    (dolist (o '(72 88 104)) (%put-u64 b o mtime))
    b))

(defun %path-stat (path)
  "The stat bytes of the normalized PATH, or NIL when nothing is there."
  (cond ((%path-directory-p path) (%stat-bytes :directory path 4096))
        (t (let ((bytes (%path-file-octets path)))
             (and bytes (%stat-bytes :file path (length bytes)))))))

(defun %fd-stat (descriptor)
  (case (%fdes-kind descriptor)
    (:console (%stat-bytes :console nil 0))
    (:directory (%stat-bytes :directory (%fdes-path descriptor) 4096))
    (t (%stat-bytes :file (%fdes-path descriptor) (length (%fdes-data descriptor))))))

(defun %getdents (process descriptor address count)
  "getdents64: as many entries as fit in COUNT bytes, \".\" and \"..\" first."
  (unless (eq (%fdes-kind descriptor) :directory) (return-from %getdents (- %+enotdir+)))
  (unless (%fdes-names descriptor)
    (setf (%fdes-names descriptor) (coerce (list* "." ".." (%directory-names (%fdes-path descriptor))) 'vector)))
  (let* ((names (%fdes-names descriptor)) (out (make-array count :element-type '(unsigned-byte 8) :initial-element 0))
         (used 0) (i (%fdes-position descriptor)))
    (loop while (< i (length names))
          do (let* ((name (aref names i))
                    (reclen (* 8 (ceiling (+ 19 (length name) 1) 8)))
                    (path (%normalize-path name (%fdes-path descriptor))))
               (when (> (+ used reclen) count) (return))
               (%put-u64 out used (1+ (logand (sxhash path) #xFFFFFFF)))
               (%put-u64 out (+ used 8) (1+ i))
               (setf (aref out (+ used 16)) (logand reclen 255) (aref out (+ used 17)) (ash reclen -8))
               (setf (aref out (+ used 18)) (if (or (< i 2) (%path-directory-p path)) 4 8))   ; DT_DIR, DT_REG
               (dotimes (k (length name)) (setf (aref out (+ used 19 k)) (logand (char-code (char name k)) 255)))
               (incf used reclen)
               (incf i)))
    (when (and (= used 0) (< i (length names))) (return-from %getdents (- %+einval+)))
    (setf (%fdes-position descriptor) i)
    (if (%user-write (process-space process) address out :end used) used (- %+efault+))))

;;; System calls

(defun %frame-word (frame offset)
  "The signed 64-bit word at OFFSET in a system call's frame (RAX 0, RCX 8, RDX 16, RBX 24, RBP 40,
RSI 48, RDI 56, R8 64, R9 72, R10 80, R11 88)."
  (let ((low (%mem-ref32 (+ frame offset))) (high (%mem-ref32 (+ frame offset 4))))
    (+ low (ash (if (logbitp 31 high) (- high #x100000000) high) 32))))

(defun %syscall (frame block)
  "Static root slot 15: a ring-3 thread's SYSCALL, with its frame's address and its block.  Returns
the call's result, or NIL to end the thread."
  (let ((process (%process-of-thread (%current-thread-object)))
        (exception (/= 0 (%frame-word frame 128))))
    (cond ((and exception (null process))
           ;; a ring-3 thread without a process (the kernel's tests): reported, and it ends
           (format *error-output* "~&DJOS: a thread took exception ~D at RIP ~X, CR2 ~X; the thread ends~%"
                   (%mem-ref32 (+ block #x78)) (%frame-word frame 136) (%frame-word block #x90))
           nil)
          ((null process) (- %+enosys+))
          (exception
           (handler-case (%user-exception process frame block)
             (error (condition)
               (ignore-errors (format *error-output* "~&;; an exception of ~A: ~A~%" (process-path process) condition))
               (%process-finish process nil 11)
               nil)))
          (t
           (handler-case (let ((%*demand-process* process)) (%syscall-dispatch process frame block))
             (error (condition)
               (ignore-errors
                (format *error-output* "~&;; system call ~D of ~A failed: ~A~%"
                        (%frame-word frame 0) (process-path process) condition))
               (- %+efault+)))))))

(defun %syscall-dispatch (process frame block)
  (let* ((number (%frame-word frame 0))
         (a0 (%frame-word frame 56)) (a1 (%frame-word frame 48)) (a2 (%frame-word frame 16))
         (a3 (%frame-word frame 80)) (a4 (%frame-word frame 64)) (a5 (%frame-word frame 72))
         (space (process-space process)))
    (declare (ignorable a4 a5))
    (flet ((fd (n) (%process-fd process n))
           (path-at (dirfd address)
             (let ((name (%user-string space address)))
               (cond ((null name) nil)
                     ((or (= dirfd %+at-fdcwd+) (and (> (length name) 0) (char= (char name 0) #\/)))
                      (%normalize-path name (process-cwd process)))
                     (t (let ((d (%process-fd process dirfd)))
                          (and d (eq (%fdes-kind d) :directory) (%normalize-path name (%fdes-path d))))))))
           (put-bytes (address bytes) (if (%user-write space address bytes) 0 (- %+efault+))))
      (case number
        (0 (let ((d (fd a0))) (if d (%fd-read process d a1 a2) (- %+ebadf+))))           ; read
        (1 (let ((d (fd a0))) (if d (%fd-write process d a1 a2) (- %+ebadf+))))          ; write
        ((2 257)                                                                           ; open, openat
         (let ((path (if (= number 2) (path-at %+at-fdcwd+ a0) (path-at a0 a1))))
           (if path (%open-path process path (if (= number 2) a1 a2)) (- %+enoent+))))
        (3 (let ((d (fd a0)))                                                              ; close
             (cond ((null d) (- %+ebadf+))
                   (t (%fd-flush d) (setf (aref (process-descriptors process) a0) nil) 0))))
        ((4 6) (let* ((path (path-at %+at-fdcwd+ a0)) (stat (and path (%path-stat path))))  ; stat, lstat
                 (if stat (put-bytes a1 stat) (- %+enoent+))))
        (5 (let ((d (fd a0))) (if d (put-bytes a1 (%fd-stat d)) (- %+ebadf+))))           ; fstat
        (262 (let ((name (%user-string space a1)))                                        ; newfstatat
               (if (and (logtest a3 #x1000) (equal name ""))                             ; AT_EMPTY_PATH
                   (let ((d (fd a0))) (if d (put-bytes a2 (%fd-stat d)) (- %+ebadf+)))
                   (let* ((path (path-at a0 a1)) (stat (and path (%path-stat path))))
                     (if stat (put-bytes a2 stat) (- %+enoent+))))))
        (8 (let ((d (fd a0)))                                                              ; lseek
             (cond ((null d) (- %+ebadf+))
                   ((not (eq (%fdes-kind d) :file)) (- %+einval+))
                   (t (let ((new (case a2 (0 a1) (1 (+ (%fdes-position d) a1))
                                   (2 (+ (length (%fdes-data d)) a1)) (t -1))))
                        (if (< new 0) (- %+einval+) (setf (%fdes-position d) new)))))))
        (9 (%sys-mmap process a0 a1 a2 a3))                                                 ; mmap
        (10 (%sys-mprotect process a0 a1 a2))                                              ; mprotect
        (11 (%sys-munmap process a0 a1))                                                   ; munmap
        (28 0)                                                                             ; madvise
        (12 (%sys-brk process a0))                                                         ; brk
        ((13 14 131) 0)                                                                    ; rt_sigaction, rt_sigprocmask, sigaltstack
        (16 (- %+enotty+))                                                                 ; ioctl: no terminal
        ((19 20) (let ((d (fd a0)) (total 0))                                              ; readv, writev
                   (if (null d)
                       (- %+ebadf+)
                       (dotimes (i a2 total)
                         (let* ((base (%user-u64 space (+ a1 (* 16 i))))
                                (length (%user-u64 space (+ a1 (* 16 i) 8))))
                           (unless (and base length) (return (- %+efault+)))
                           (when (> length 0)
                             (let ((n (if (= number 19) (%fd-read process d base length) (%fd-write process d base length))))
                               (when (< n 0) (return (if (= total 0) n total)))
                               (incf total n)
                               (when (< n length) (return total)))))))))
        ((21 269) (let ((path (if (= number 21) (path-at %+at-fdcwd+ a0) (path-at a0 a1))))  ; access, faccessat
                    (if (and path (or (%path-directory-p path) (%path-file-octets path))) 0 (- %+enoent+))))
        ((32 33 292) (let ((d (fd a0)))                                                    ; dup, dup2, dup3
                       (cond ((null d) (- %+ebadf+))
                             ((= number 32) (%fd-install process d))
                             ((= a0 a1) a1)
                             ((< a1 0) (- %+ebadf+))
                             (t (let ((old (fd a1))) (when old (%fd-flush old)))
                                (loop while (>= a1 (length (process-descriptors process)))
                                      do (%fd-install process nil (length (process-descriptors process))))
                                (setf (aref (process-descriptors process) a1) d)
                                a1))))
        (39 (process-pid process))                                                         ; getpid
        ((60 231) (%process-finish process (logand a0 255) nil) nil)                       ; exit, exit_group
        (63 (let ((b (make-array 390 :element-type '(unsigned-byte 8) :initial-element 0)))  ; uname
              (loop for field in '("Linux" "djos" "5.15.0-djos" "#1 DJOS" "x86_64" "(none)")
                    for i from 0
                    do (dotimes (k (length field)) (setf (aref b (+ (* 65 i) k)) (char-code (char field k)))))
              (put-bytes a0 b)))
        (72 (case a1                                                                       ; fcntl
              ((0 1030) (if (fd a0) (%fd-install process (fd a0) (max a2 0)) (- %+ebadf+)))  ; F_DUPFD(_CLOEXEC)
              (3 (let ((d (fd a0))) (if d (if (%fdes-writable d) 2 0) (- %+ebadf+))))      ; F_GETFL
              (t (if (fd a0) 0 (- %+ebadf+)))))
        (79 (let* ((cwd (process-cwd process))                                             ; getcwd
                   (b (make-array (1+ (length cwd)) :element-type '(unsigned-byte 8) :initial-element 0)))
              (dotimes (k (length cwd)) (setf (aref b k) (char-code (char cwd k))))
              (cond ((> (length b) a1) (- %+erange+))
                    ((%user-write space a0 b) (length b))
                    (t (- %+efault+)))))
        (80 (let ((path (path-at %+at-fdcwd+ a0)))                                         ; chdir
              (cond ((null path) (- %+enoent+))
                    ((%path-directory-p path) (setf (process-cwd process) path) 0)
                    (t (- %+enotdir+)))))
        ((89 267) (- %+einval+))                                                           ; readlink(at): no links
        (96 (let ((b (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))  ; gettimeofday
              (%put-u64 b 0 (- (get-universal-time) 2208988800))
              (if (= a0 0) 0 (put-bytes a0 b))))
        ((102 104 107 108) 0)                                                              ; getuid ... getegid
        (110 1)                                                                            ; getppid
        (158 (case a0                                                                      ; arch_prctl
               (#x1002 (%mem-set32 (+ block #xB8) (ldb (byte 32 0) a1))                    ; ARCH_SET_FS
                       (%mem-set32 (+ block #xBC) (ldb (byte 32 32) a1))
                       0)
               (#x1003 (if (%user-write-u64 space a1 (+ (%mem-ref32 (+ block #xB8))      ; ARCH_GET_FS
                                                        (ash (%mem-ref32 (+ block #xBC)) 32)))
                           0 (- %+efault+)))
               (t (- %+einval+))))
        ((186 218) (process-pid process))                                                  ; gettid, set_tid_address
        (201 (let ((now (- (get-universal-time) 2208988800)))                              ; time
               (if (or (= a0 0) (%user-write-u64 space a0 now)) now (- %+efault+))))
        (217 (let ((d (fd a0))) (if d (%getdents process d a1 a2) (- %+ebadf+))))         ; getdents64
        (228 (let ((b (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))  ; clock_gettime
               (if (member a0 '(0 5 8 11))  ; REALTIME and its coarse and alarm clocks
                   (%put-u64 b 0 (- (get-universal-time) 2208988800))
                   (multiple-value-bind (seconds rest) (floor (get-internal-real-time) internal-time-units-per-second)
                     (%put-u64 b 0 seconds)
                     (%put-u64 b 8 (floor (* rest 1000000000) internal-time-units-per-second))))
               (put-bytes a1 b)))
        (318 (let ((b (make-array (max a1 0) :element-type '(unsigned-byte 8))))            ; getrandom
               (dotimes (k (length b)) (setf (aref b k) (random 256)))
               (if (%user-write space a0 b) (length b) (- %+efault+))))
        (t (- %+enosys+))))))

(defun %sys-brk (process address)
  "brk: moves the break to ADDRESS when it lies above the heap's start, within a GiB of it, and
clear of other mappings; returns the break.  The heap's pages are filled on first touch."
  (let ((start (process-break-start process)) (old (process-break process)))
    (when (and (>= address start) (< address (+ start #x40000000)))
      (let ((old-end (%page-up old)) (new-end (%page-up address)))
        (cond ((> new-end old-end)
               (unless (find-if (lambda (v) (and (< (%vma-start v) new-end) (< old-end (%vma-end v))))
                                (process-maps process))
                 (%vma-add process start new-end 3)
                 (setf (process-break process) address)))
              (t (when (< new-end old-end)
                   (%user-unmap (process-space process) new-end (floor (- old-end new-end) 4096)))
                 (%vma-remove process new-end old-end)
                 (when (> new-end start) (%vma-add process start new-end 3))
                 (setf (process-break process) address)))))
    (process-break process)))

(defun %linux-protection (prot)
  "PROT_READ 1, PROT_WRITE 2, PROT_EXEC 4: the same bits as a mapping's."
  (logand prot 7))

(defun %sys-mmap (process address length prot flags)
  "Anonymous memory only, filled with zeros on first touch: at ADDRESS with MAP_FIXED (whatever was
there unmapped), else above the last."
  (cond ((not (logtest flags #x20)) (- %+enodev+))          ; MAP_ANONYMOUS
        ((<= length 0) (- %+einval+))
        (t (let* ((size (%page-up length))
                  (start (if (logtest flags #x10)          ; MAP_FIXED
                             address
                             (prog1 (process-map-next process)
                               (incf (process-map-next process) (+ size 4096))))))
             (cond ((or (/= 0 (logand start 4095)) (>= (+ start size) #x800000000000)) (- %+einval+))
                   (t (when (logtest flags #x10) (%sys-munmap process start size))
                      (%vma-add process start (+ start size) (%linux-protection prot))
                      start))))))

(defun %sys-munmap (process address length)
  (cond ((or (/= 0 (logand address 4095)) (<= length 0)) (- %+einval+))
        (t (let ((end (+ address (%page-up length))))
             (%user-unmap (process-space process) address (floor (- end address) 4096))
             (%vma-remove process address end)
             0))))

(defun %sys-mprotect (process address length prot)
  "Changes the protection of the mapped part of the range; -ENOMEM when part of it is unmapped."
  (let ((end (+ address (%page-up length))) (protection (%linux-protection prot)))
    (cond ((/= 0 (logand address 4095)) (- %+einval+))
          ((loop for a from address below end by 4096 thereis (null (%vma-at process a))) (- %+enomem+))
          (t (%vma-add process address end protection)
             (%protect-pages (process-space process) address end protection)
             0))))

;;; Exceptions (D86)

(defun %exception-signal (vector)
  "The signal Linux sends for an exception's VECTOR."
  (case vector
    ((0 16 19) 8)                       ; #DE, #MF, #XM: SIGFPE
    (6 4)                               ; #UD: SIGILL
    ((1 3) 5)                           ; #DB, #BP: SIGTRAP
    (17 7)                              ; #AC: SIGBUS
    (t 11)))                            ; SIGSEGV

(defun %user-exception (process frame block)
  "An exception PROCESS's thread took in ring 3: a page fault in a mapping that allows the access
gets its page and the thread goes on (T); anything else ends the process with a signal (NIL)."
  (let* ((vector (%mem-ref32 (+ block #x78)))
         (code (%frame-word block #x88))
         (address (%frame-word block #x90))
         (v (and (= vector 14) (%vma-at process address)))
         (protection (if v (%vma-protection v) 0)))
    (declare (ignore frame))
    (cond ((and v (not (logbitp 0 code))           ; not present
                (if (logbitp 1 code) (logbitp 1 protection) (/= protection 0))
                (or (not (logbitp 4 code)) (logbitp 2 protection)))
           (let* ((space (process-space process)) (page (logandc2 address 4095)))
             (when (eql 0 (%user-map space page))
               (%process-finish process nil 9)      ; no memory: Linux's OOM killer sends SIGKILL
               (return-from %user-exception nil))
             (unless (= protection 7) (%protect-pages space page (+ page 4096) protection))
             t))
          (t (%process-finish process nil (%exception-signal vector))
             nil))))

(defun %process-finish (process exit-code signal)
  "Records how PROCESS ended and closes its descriptors; the first of several endings counts."
  (unless (or (process-exit-code process) (process-signal process))
    (setf (process-exit-code process) exit-code (process-signal process) signal))
  (%process-close-all process)
  (let ((thread (process-thread process)))
    (setf (thread-results thread) (list exit-code)
          (thread-finished thread) t)))

(defun %syscall-install ()
  (%static-set 15 #'%syscall))

(%syscall-install)
(push '%syscall-install *init-hooks*)

;;; Running a program

(defun %program-octets (pathname)
  "The bytes of the file PATHNAME, through mapped-files.lisp's %FILE-OCTETS (a mounted volume, or
the volume in memory, where a file may be text)."
  (let* ((key (%file-key pathname))
         (bytes (%file-octets key (%mount-of key))))
    (unless bytes (error 'file-error :pathname pathname))
    bytes))

(defun run-program (program &key arguments environment (directory "/") (wait t)
                                 (output *standard-output*) (error-output *error-output*))
  "Runs PROGRAM, a Linux x86-64 executable (its pathname, or its bytes), in ring 3 with ARGUMENTS
after argv[0] and ENVIRONMENT (strings \"NAME=value\"), in the working DIRECTORY; what it writes on
descriptors 1 and 2 goes to OUTPUT and ERROR-OUTPUT.  With WAIT (the default), waits for it and
returns its exit status, or NIL and the signal when a signal ended it; without, returns the
PROCESS, for PROCESS-WAIT, PROCESS-KILL and PROCESS-STATUS."
  (let* ((path (if (typep program '(or string pathname)) (namestring program) "program"))
         (bytes (if (typep program '(or string pathname)) (%program-octets program) program))
         (space (%address-space-create)))
    (when (eql space 0) (error "No memory left for an address space."))
    (let ((thread (%make-thread path nil)) (process nil) (started nil))
      (unwind-protect
           (multiple-value-bind (entry phdr phnum top maps) (%elf-load space bytes)
             (let ((rsp (%initial-stack space (cons path arguments) environment entry phdr phnum)))
               (setq process (%make-process space path thread output error-output))
               (setf (process-pid process) (call-with-mutex %*process-lock* (lambda () (prog1 %*next-pid* (incf %*next-pid*))))
                     (process-cwd process) (%normalize-path directory "/")
                     (process-break-start process) (%page-up top)
                     (process-break process) (%page-up top)
                     (process-maps process)
                     (cons (%make-vma (- %+stack-top+ %+stack-bytes+) %+stack-top+ 3) maps))
               (dotimes (fd 3)
                 (%fd-install process (make-%file-descriptor :kind :console :writable (/= fd 0)
                                                             :direction (case fd (0 :input) (1 :output) (t :error)))))
               ;; registered before the thread runs: its first system call looks for it
               (call-with-mutex %*process-lock* (lambda () (push (cons thread process) %*processes*)))
               (let ((block (%user-thread-create space entry rsp thread)))
                 (when (eql block 0) (error "Cannot make the program's thread: no room left for its stack."))
                 (setf (thread-block thread) block
                       (thread-id thread) (%mem-ref32 (+ block #xE8))
                       started t))))
        (unless started
          (when process
            (call-with-mutex %*process-lock*
                             (lambda () (setq %*processes* (remove thread %*processes* :key #'car)))))
          (%address-space-free space)))
      (if wait
          (progn (process-wait process)
                 (values (process-exit-code process) (process-signal process)))
          process))))

(defun process-wait (process)
  "Waits until PROCESS has ended, then gives its address space back (D86); returns PROCESS."
  (let ((thread (process-thread process)))
    (loop until (%thread-done-p thread) do (sleep 1/100))
    ;; done may come a moment before the thread leaves the CPU: its block ends up dead or reused
    (loop until (%thread-gone-p thread) do (sleep 1/1000))
    (call-with-mutex
     %*process-lock*
     (lambda ()
       (unless (process-released process)
         (unless (or (process-exit-code process) (process-signal process))
           ;; the kernel ended it without Lisp knowing why (PROCESS-KILL, or an exception Lisp did
           ;; not see): SIGKILL
           (setf (process-signal process) 9))
         (%process-close-all process)
         (%address-space-free (process-space process))
         (setf (process-released process) t)
         (setq %*processes* (remove thread %*processes* :key #'car)))))
    process))

(defun process-kill (process &optional (signal 9))
  "Ends PROCESS as SIGNAL would (only SIGKILL's ending so far): its thread leaves at its next return
to ring 3, within a timer tick if it runs there."
  (let ((block (thread-block (process-thread process))))
    (call-with-mutex %*process-lock*
                     (lambda ()
                       (unless (or (process-exit-code process) (process-signal process))
                         (setf (process-signal process) signal))))
    (unless (%thread-done-p (process-thread process))
      (%mem-set32 (+ block #x7C) 1))
    process))

(defun process-status (process)
  ":RUNNING, :EXITED or :SIGNALED, as SBCL's SB-EXT:PROCESS-STATUS."
  (cond ((not (%thread-done-p (process-thread process))) :running)
        ((process-exit-code process) :exited)
        (t :signaled)))

(defun process-alive-p (process) (eq (process-status process) :running))

(defun pool-frames-used ()
  "Frames of the kernel's frame pool in use: page tables and pages of address spaces, and of memory
regions (D70, D86)."
  (%interrupt-field 312))

(import '(run-program process process-p process-status process-exit-code process-signal process-path
          process-pid process-wait process-kill process-alive-p pool-frames-used)
        "COMMON-LISP-USER")
