;;; A persistent Linux task runs the distribution loader, libc and the requested DSO.
(in-package "DJOS-SYSTEM")

(defstruct (linux-rpc (:conc-name linux-rpc/) (:predicate linux-rpc?) (:copier nil))
  "One outstanding request. The caller holds the cage lock across each exchange."
  (lock (make-mutex :name "Linux library mailbox") :read-only t)
  (writable-data nil :read-only t)
  (state :starting)
  (lookup nil)
  (trampoline nil)
  (request nil)
  (result nil)
  (fault nil)
  (diagnostic nil))

(defun cage-linux-root (cage)
  "Return the distribution root, or NIL for a freestanding library."
  (let ((process (cffi-cage/linux-process cage))) (and process (process/root process))))

(defun cage-writable-data? (cage)
  "Whether this cage may create regular files in its private /data directory."
  (let ((process (cffi-cage/linux-process cage)))
    (and process (linux-rpc/writable-data (process/library-rpc process)))))

(defun library-writable-path? (process view)
  "Accept only simple filenames directly below /data on a flush-capable volume."
  (and (linux-rpc/writable-data (process/library-rpc process))
       (> (length view) 6) (string= view "/data/" :end1 6)
       (every (lambda (ch) (or (alphanumericp ch) (find ch "-_."))) (subseq view 6))
       (native-operation? (mount-of (real-path (process/root process) view)) :flush)))

(defun record-library-fault (rpc vector frame address code)
  "Record a non-demand fault before the kernel releases the user frame."
  (setf (linux-rpc/fault rpc)
        (list vector (%frame-word frame #.(djos-constants:frame-offset :rip))
              (if (= vector 14) (ldb (byte 64 0) address) 0) code)))

(defun library-rendezvous (rpc frame block number)
  "Park at startup or RET. Only the worker writes its live syscall frame."
  (let ((arg (%frame-word frame #.(djos-constants:frame-offset :rdi))))
    (call-with-mutex (linux-rpc/lock rpc)
      (lambda ()
        (cond ((and (= number #xcf11) (eq (linux-rpc/state rpc) :starting))
               (let ((stub (%frame-word frame #.(djos-constants:frame-offset :rsi))))
                 (unless (and (< 0 arg +process-user-limit+) (< 0 stub +process-user-limit+))
                   (return-from library-rendezvous nil))
                 (setf (linux-rpc/lookup rpc) arg (linux-rpc/trampoline rpc) stub)))
              ((and (= number #xcf10) (eq (linux-rpc/state rpc) :running)
                    (= (%frame-word frame #.(djos-constants:frame-offset :rip))
                       (+ 10 (linux-rpc/trampoline rpc))))
               (setf (linux-rpc/result rpc)
                     (cons arg (%frame-word (- block #.djos-constants:+user-fxsave-bytes+) 160))))
              (t (return-from library-rendezvous nil)))
        (setf (linux-rpc/state rpc) :idle))))
  (when (eq :done (task-wait block nil (lambda () (not (eq (linux-rpc/state rpc) :idle)))))
    (call-with-mutex (linux-rpc/lock rpc)
      (lambda ()
        (case (linux-rpc/state rpc)
          (:closing 0)                 ; fall through to libc exit and its finalizers
          (:pending
           (destructuring-bind (rip rsp registers) (linux-rpc/request rpc)
             (setf (linux-rpc/state rpc) :running (linux-rpc/request rpc) nil)
             (%frame-set frame #.(djos-constants:frame-offset :rip) rip)
             (%frame-set frame #.(djos-constants:frame-offset :rsp) rsp)
             (dolist (entry registers) (%frame-set frame (car entry) (cdr entry)))
             (%frame-result frame (%frame-word frame #.(djos-constants:frame-offset :rax))))))))))

(defun linux-library-syscall (task frame block)
  "Permit loader and computation services. Writes require an explicit data grant."
  (let* ((process (process-task/process task)) (rpc (process/library-rpc process))
         (number (%frame-word frame #.(djos-constants:frame-offset :rax)))
         (a0 (%frame-word frame #.(djos-constants:frame-offset :rdi)))
         (a1 (%frame-word frame #.(djos-constants:frame-offset :rsi)))
         (a2 (%frame-word frame #.(djos-constants:frame-offset :rdx))))
    (flet ((dispatch () (%syscall-dispatch task frame block)))
      (constant-case number
        ((#xcf10 #xcf11) (library-rendezvous rpc frame block number))
        (#xcf12 (setf (linux-rpc/diagnostic rpc) (user-string (process/space process) a0)) nil)
        (+sys-unlink+
         (let* ((name (user-string (process/space process) a0))
                (view (and name (normalize-path name (process/cwd process)))))
           (cond ((not view) (- +efault+))
                 ((not (library-writable-path? process view)) (- +eacces+))
                 (t (let ((path (real-path (process/root process) view)))
                      (if (path-file-size path)
                          (handler-case (progn (delete-file path) 0) (error () (- +eio+)))
                          (- +enoent+)))))))
        ((+sys-pwrite64+ +sys-write+ +sys-ftruncate+)
         (let ((d (process-fd process (int32 a0))))
           (if (and d (file-descriptor/file d) (file-descriptor/writable d) (linux-rpc/writable-data rpc)
                    (or (= number +sys-ftruncate+) (<= 0 a2 #x1000000)))
               (dispatch) (- +eacces+))))
        (+sys-fcntl+
         (if (member a1 (list +f-getfd+ +f-setfd+ +f-getfl+ +f-setfl+ +f-getlk+ +f-setlk+))
             (dispatch) (- +einval+)))
        ((+sys-mmap+ +sys-mprotect+ +sys-munmap+ +sys-madvise+)
         (let ((start (if (and (= number +sys-mmap+)
                               (not (logtest +map-fixed-any+ (%frame-word frame #.(djos-constants:frame-offset :r10)))))
                          (process/map-next process) a0)))
           (if (or (minusp start) (not (<= 0 a1 #x40000000))
                   (> (+ start a1) +process-user-limit+)
                   (and (< start (+ +cage-window+ +cage-window-size+)) (> (+ start a1) +cage-window+))
                   (and (or (= number +sys-mmap+) (= number +sys-mprotect+)) (= (logand a2 6) 6)))
               (- +eperm+) (dispatch))))
        ((+sys-read+ +sys-pread64+) (if (<= 0 a2 #x1000000) (dispatch) (- +einval+)))
        ((+sys-open+ +sys-openat+ +sys-close+ +sys-stat+ +sys-lstat+ +sys-fstat+ +sys-newfstatat+ +sys-lseek+
          +sys-fsync+ +sys-fdatasync+ +sys-access+ +sys-faccessat+ +sys-getcwd+
          +sys-brk+ +sys-arch-prctl+ +sys-set-tid-address+ +sys-set-robust-list+ +sys-rseq+
          +sys-prlimit64+ +sys-getrlimit+ +sys-uname+ +sys-futex+
          +sys-getpid+ +sys-gettid+ +sys-getuid+ +sys-getgid+ +sys-geteuid+ +sys-getegid+
          +sys-rt-sigprocmask+ +sys-clock-gettime+ +sys-gettimeofday+ +sys-time+
          +sys-sched-yield+ +sys-getrandom+ +sys-exit+ +sys-exit-group+)
         (dispatch))
        (t (- +enosys+))))))

(defun wait-linux-library (process)
  "Return true at the next rendezvous. Stop and reap the worker on timeout, keeping its mappings."
  (let ((rpc (process/library-rpc process))
        (deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second))))
    (let wait ()
      (cond ((eq (linux-rpc/state rpc) :idle) t)
            ((process-done? process) nil)
            ((>= (get-internal-real-time) deadline)
             (call-with-mutex (linux-rpc/lock rpc)
               (lambda ()
                 (setf (linux-rpc/state rpc) :stop (linux-rpc/fault rpc) (list -2 0 0 0))))
             (unless (process-done? process) (process-end process nil +sigkill+))
             (let drain ()
               (unless (process-done? process) (thread-yield) (drain)))
             nil)
            (t (thread-yield) (wait))))))

(defun stop-linux-library (process)
  "Let a parked task exit through libc before reclaiming its address space."
  (let ((rpc (process/library-rpc process)))
    (unless (process-done? process)
      (call-with-mutex (linux-rpc/lock rpc)
        (lambda ()
          (setf (linux-rpc/state rpc) :closing)
          (wake-task (first (process/tasks process)))))
      (wait-linux-library process))
    (process-wait process)))

(defun start-linux-library (root path writable-data)
  "Start the helper below ROOT and let its own libc bind PATH and dependencies."
  (when (zerop (interrupt-field #.(djos-constants:interrupt-offset :nx)))
    (error "Linux libraries require NX"))
  (let* ((rpc (make-linux-rpc :writable-data writable-data))
         (process (run-program "/bin/djos-cffi" :arguments (list path) :root root
                               :library-rpc rpc :terminal nil :wait nil))
         (ready nil))
    (unwind-protect
         (progn
           (unless (wait-linux-library process)
             (error "Cannot load ~A: ~A" path (or (linux-rpc/diagnostic rpc) (linux-rpc/fault rpc)
                                                (process/exit-code process) "loader stopped")))
           (setq ready (make-cffi-cage :library-name path :pml4-root (process/space process)
                                       :linux-process process :trampoline-rip (linux-rpc/trampoline rpc))))
      (unless ready (stop-linux-library process)))))

(defun run-linux-call (cage rip rsp registers)
  "Resume the same libc thread, including its TLS. On failure quiesce it before unwinding buffers."
  (let* ((process (cffi-cage/linux-process cage)) (rpc (process/library-rpc process)))
    (without-interrupts
      (call-with-mutex (linux-rpc/lock rpc)
        (lambda ()
          (unless (eq (linux-rpc/state rpc) :idle) (error "Linux library not ready"))
          (setf (linux-rpc/result rpc) nil
                (linux-rpc/request rpc) (list rip rsp registers)
                (linux-rpc/state rpc) :pending)
          (wake-task (first (process/tasks process)))))
      (unless (wait-linux-library process)
        (setf (cffi-cage/failed cage) t)
        (setf (linux-rpc/result rpc) nil)))
    (or (linux-rpc/result rpc)
        (signal-cage-fault cage (or (linux-rpc/fault rpc) (list -3 rip 0 0))))))
