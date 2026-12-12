;;;; Foreign programs (D85; STRATEGY.md M11 step 3): Linux x86-64 ELF executables, each run by one
;;;; ring-3 thread in an address space of its own.  RUN-PROGRAM maps an ET_EXEC file's PT_LOAD
;;;; segments, builds the initial stack (argc, argv, envp, the auxiliary vector) and waits for the
;;;; program's exit status.  A program's SYSCALL arrives at %SYSCALL (static root slot 15), on the
;;;; program's own thread, whose Lisp object finds its process.  So far: write to descriptors 1 and 2,
;;;; exit and exit_group; any other call returns -ENOSYS.  Ring-3 memory is reached by translating
;;;; its pages (%USER-QUERY); nothing unmaps a program's pages yet (step 5), and step 4 replaces the
;;;; translation by a kernel copy routine.

(in-package "DJOS-SYSTEM")

(defstruct (process (:constructor %make-process (space path thread)) (:copier nil))
  space                                 ; the PML4's address
  path                                  ; the program's name, argv[0]
  thread                                ; the THREAD object of its ring-3 thread
  (status nil))                         ; its exit status, once it exited

(defvar %*processes* '() "The running programs: (thread . process).")
(defvar %*process-lock* (make-mutex :name "processes"))
(defvar %*output-lock* (make-mutex :name "program output"))

(defun %process-of-thread (thread)
  (call-with-mutex %*process-lock* (lambda () (cdr (assoc thread %*processes*)))))

;;; Ring-3 memory, through the identity addresses of its frames

(defun %user-address (space address)
  "The identity address of ADDRESS in SPACE's ring-3 memory, or NIL when no page is mapped there."
  (let ((frame (%user-query space (logandc2 address 4095))))
    (and (/= frame 0) (+ frame (logand address 4095)))))

(defun %user-read (space address count)
  "COUNT bytes of SPACE's ring-3 memory from ADDRESS, or NIL when a page of them is not mapped."
  (let ((bytes (make-array count :element-type '(unsigned-byte 8))) (i 0))
    (loop while (< i count)
          do (let* ((a (+ address i)) (p (%user-address space a)))
               (unless p (return-from %user-read nil))
               (let ((n (min (- count i) (- 4096 (logand a 4095)))))
                 (dotimes (k n) (setf (aref bytes (+ i k)) (%mem-ref8 (+ p k))))
                 (setq i (+ i n)))))
    bytes))

(defun %user-write (space address bytes &key (start 0) (end (length bytes)))
  "Writes BYTES from START to END into SPACE's ring-3 memory at ADDRESS; NIL when a page is not
mapped, else T."
  (let ((i start))
    (loop while (< i end)
          do (let* ((a (+ address (- i start))) (p (%user-address space a)))
               (unless p (return-from %user-write nil))
               (let ((n (min (- end i) (- 4096 (logand a 4095)))))
                 (dotimes (k n) (%mem-set8 (+ p k) (aref bytes (+ i k))))
                 (setq i (+ i n)))))
    t))

(defun %user-write-u64 (space address value)
  (let ((b (make-array 8 :element-type '(unsigned-byte 8))))
    (dotimes (k 8) (setf (aref b k) (ldb (byte 8 (* 8 k)) value)))
    (%user-write space address b)))

;;; Loading

(defun %le (bytes start count)
  "The little-endian unsigned integer of COUNT bytes of BYTES from START."
  (let ((value 0))
    (dotimes (k count value)
      (setq value (logior value (ash (aref bytes (+ start k)) (* 8 k)))))))

(defun %elf-load (space bytes)
  "Maps the PT_LOAD segments of the ELF executable BYTES into SPACE.  Returns its entry point, the
ring-3 address of its program headers (0 when no segment holds them) and their number."
  (unless (and (>= (length bytes) 64) (= (%le bytes 0 4) #x464C457F)
               (= (aref bytes 4) 2) (= (aref bytes 5) 1))
    (error "Not a 64-bit little-endian ELF file."))
  (unless (= (%le bytes 18 2) #x3E)
    (error "Not an x86-64 ELF file."))
  (unless (= (%le bytes 16 2) 2)
    (error "Only ET_EXEC executables run so far (STRATEGY.md M11 step 7)."))
  (let ((entry (%le bytes 24 8)) (phoff (%le bytes 32 8))
        (phentsize (%le bytes 54 2)) (phnum (%le bytes 56 2)) (phdr 0))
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
          (loop for page from (logandc2 vaddr 4095) below (+ vaddr memsz) by 4096
                do (when (eql 0 (%user-map space page))
                     (error "No memory left for the program.")))
          (%user-write space vaddr bytes :start offset :end (+ offset filesz))
          (when (and (<= offset phoff) (< phoff (+ offset filesz)))
            (setq phdr (+ vaddr (- phoff offset)))))))
    (values entry phdr phnum)))

(defconstant %+stack-top+ #x7FFFFFFFF000 "The top of a program's stack (ring 3).")
(defconstant %+stack-pages+ 32 "The pages of a program's stack, mapped at its start.")

(defun %initial-stack (space arguments environment entry phdr phnum)
  "Maps the stack of SPACE and writes the System V initial stack: argc, the argv and envp pointers
(each list ends in 0), the auxiliary vector, and above them the strings and 16 random bytes.
Returns the stack pointer, 16-byte aligned."
  (loop for k from 1 to %+stack-pages+
        do (when (eql 0 (%user-map space (- %+stack-top+ (* k 4096))))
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
             (random (let ((b (make-array 16 :element-type '(unsigned-byte 8))))
                       (dotimes (k 16) (setf (aref b k) (random 256)))
                       (setq top (logandc2 (- top 16) 15))
                       (%user-write space top b)
                       top))
             (items (append (list (length argv)) argv (list 0) envp (list 0)
                            (list 3 phdr 4 56 5 phnum 6 4096 9 entry 25 random 0 0)))
             (rsp (logandc2 (- top (* 8 (length items))) 15)))
        (loop for item in items for a from rsp by 8 do (%user-write-u64 space a item))
        rsp))))

;;; System calls

(defun %frame-word (frame offset)
  "The signed 64-bit word at OFFSET in a system call's frame (RAX 0, RCX 8, RDX 16, RBX 24, RBP 40,
RSI 48, RDI 56, R8 64, R9 72, R10 80, R11 88)."
  (let ((low (%mem-ref32 (+ frame offset))) (high (%mem-ref32 (+ frame offset 4))))
    (+ low (ash (if (logbitp 31 high) (- high #x100000000) high) 32))))

(defun %syscall (frame block)
  "Static root slot 15: a ring-3 thread's SYSCALL, with its frame's address and its block.  Returns
the call's result, or NIL to end the thread."
  (declare (ignore block))
  (let ((process (%process-of-thread (%current-thread-object))))
    (if (null process)
        -38
        (handler-case (%syscall-dispatch process frame)
          (error (condition)
            (ignore-errors
             (format *error-output* "~&;; system call ~D of ~A failed: ~A~%"
                     (%frame-word frame 0) (process-path process) condition))
            -14)))))                    ; EFAULT

(defun %syscall-dispatch (process frame)
  (let ((number (%frame-word frame 0))
        (a0 (%frame-word frame 56)) (a1 (%frame-word frame 48)) (a2 (%frame-word frame 16)))
    (case number
      (1 (%sys-write process a0 a1 a2))
      ((60 231) (%process-exit process (logand a0 255)) nil)
      (t -38))))                        ; ENOSYS

(defun %sys-write (process fd address count)
  (cond ((not (member fd '(1 2))) -9)   ; EBADF
        ((< count 0) -22)               ; EINVAL
        (t (let ((bytes (%user-read (process-space process) address count)))
             (if (null bytes)
                 -14                    ; EFAULT
                 (let ((stream (if (= fd 1) *standard-output* *error-output*))
                       (text (map 'string #'code-char bytes)))
                   ;; one write appears whole, as on a terminal, even with other programs writing
                   (call-with-mutex %*output-lock*
                                    (lambda () (write-string text stream) (force-output stream)))
                   count))))))

(defun %process-exit (process status)
  (setf (process-status process) status)
  (let ((thread (process-thread process)))
    (setf (thread-results thread) (list status)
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

(defun run-program (program &key arguments environment)
  "Runs PROGRAM, a Linux x86-64 executable (its pathname, or its bytes), in ring 3 with ARGUMENTS
after argv[0] and ENVIRONMENT (strings \"NAME=value\"), waits for it and returns its exit status, or
NIL when the kernel ended it (an exception it took)."
  (let* ((path (if (typep program '(or string pathname)) (namestring program) "program"))
         (bytes (if (typep program '(or string pathname)) (%program-octets program) program))
         (space (%address-space-create)))
    (when (eql space 0) (error "No memory left for an address space."))
    (multiple-value-bind (entry phdr phnum) (%elf-load space bytes)
      (let* ((rsp (%initial-stack space (cons path arguments) environment entry phdr phnum))
             (thread (%make-thread path nil))
             (process (%make-process space path thread)))
        ;; registered before the thread runs: its first system call looks for it
        (call-with-mutex %*process-lock* (lambda () (push (cons thread process) %*processes*)))
        (unwind-protect
             (let ((block (%user-thread-create space entry rsp thread)))
               (when (eql block 0) (error "Cannot make the program's thread: no room left for its stack."))
               (setf (thread-block thread) block
                     (thread-id thread) (%mem-ref32 (+ block #xE8)))
               (loop until (%thread-done-p thread) do (sleep 1/100))
               (process-status process))
          (call-with-mutex %*process-lock*
                           (lambda () (setq %*processes* (remove thread %*processes* :key #'car)))))))))

(import '(run-program process process-p process-status process-path) "COMMON-LISP-USER")
