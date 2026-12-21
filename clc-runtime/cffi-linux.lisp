;;; -*- mode: lisp; -*-
;;; One Linux process per DSO; libc creates a pthread and TLS for each leased stack.
(in-package "DJOS-SYSTEM")

(defstruct (linux-rpc (:conc-name linux-rpc/) (:predicate linux-rpc?) (:copier nil))
  "One task's private rendezvous. The initial task creates workers on demand."
  (lock (make-mutex :name "Linux library mailbox") :read-only t)
  (writable-data nil :read-only t)
  (state :starting)
  (task nil)
  (factory nil)
  (lookup nil)
  (trampoline nil)
  (request nil)
  (result nil)
  (fault nil)
  (diagnostic nil)
  (callback nil)                        ; (task FOREIGN-CALLBACK gp xmm rsp): a callback its pthread made (D153)
  (callback-result nil))                ; (bits), or (:failed)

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

(defun library-rendezvous (task rpc frame block number)
  "Park at startup or RET. Only the worker writes its live syscall frame."
  (let ((arg (%frame-word frame #.(djos-constants:frame-offset :rdi))))
    (call-with-mutex (linux-rpc/lock rpc)
      (lambda ()
        (cond ((and (= number #xcf13) (not (process-task/library-rpc task))
                    (member (linux-rpc/state rpc) '(:starting :creating)))
               (setf (linux-rpc/factory rpc) t (linux-rpc/task rpc) task
                     (linux-rpc/result rpc) (%frame-word frame #.(djos-constants:frame-offset :rdx))))
              ((and (= number #xcf11) (eq (linux-rpc/state rpc) :starting))
               (let ((stub (%frame-word frame #.(djos-constants:frame-offset :rsi))))
                 (unless (and (< 0 arg +process-user-limit+) (< 0 stub +process-user-limit+))
                   (return-from library-rendezvous nil))
                 (setf (linux-rpc/task rpc) task
                       (linux-rpc/lookup rpc) arg (linux-rpc/trampoline rpc) stub)))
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
          (:spawn (setf (linux-rpc/state rpc) :creating) 1)
          (:pending
           (destructuring-bind (rip rsp registers) (linux-rpc/request rpc)
             (setf (linux-rpc/state rpc) :running (linux-rpc/request rpc) nil)
             (%frame-set frame #.(djos-constants:frame-offset :rip) rip)
             (%frame-set frame #.(djos-constants:frame-offset :rsp) rsp)
             (dolist (entry registers) (%frame-set frame (car entry) (cdr entry)))
             (%frame-result frame (%frame-word frame #.(djos-constants:frame-offset :rax))))))))))

(defun linux-library-syscall (task frame block)
  "Permit loader and computation services. Writes require an explicit data grant."
  (let* ((process (process-task/process task))
         (rpc (or (process-task/library-rpc task) (process/library-rpc process)))
         (number (%frame-word frame #.(djos-constants:frame-offset :rax)))
         (a0 (%frame-word frame #.(djos-constants:frame-offset :rdi)))
         (a1 (%frame-word frame #.(djos-constants:frame-offset :rsi)))
         (a2 (%frame-word frame #.(djos-constants:frame-offset :rdx))))
    ;; a stub of a Lisp callback (D153): its index in RAX's high half
    (when (= (ldb (byte 32 0) number) #xcf05)
      (return-from linux-library-syscall (linux-library-callback task rpc frame block (ldb (byte 32 32) number))))
    (flet ((dispatch () (%syscall-dispatch task frame block)))
      (constant-case number
        ((#xcf10 #xcf11 #xcf13) (library-rendezvous task rpc frame block number))
        (+sys-clone+
         ;; Only a requested pthread creation may consume a mailbox. Never fork here.
         (if (and (eq task (linux-rpc/task rpc)) (linux-rpc/factory rpc)
                  (eq (linux-rpc/state rpc) :creating) (linux-rpc/request rpc)
                  (logtest a0 +clone-vm+) (logtest a0 +clone-thread+) (logtest a0 +clone-settls+))
             (let ((child (linux-rpc/request rpc)))
               (setf (linux-rpc/request rpc) nil)
               (sys-clone task block a0 a1 a2
                          (%frame-word frame #.(djos-constants:frame-offset :r10))
                          (%frame-word frame #.(djos-constants:frame-offset :r8)) child))
             (- +enosys+)))
        (+sys-rt-sigaction+
         (if (eq (linux-rpc/state rpc) :creating) (dispatch) (- +enosys+)))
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
                   (> (+ start a1) #x100000000)
                   (and (< start (+ +cage-window+ #x8000000)) (> (+ start a1) +cage-window+))
                   (and (< start +cage-stack+)
                        (> (+ start a1) (- +cage-stack+ (* +cage-stack-stride+ +cage-slot-count+))))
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

(defun linux-library-callback (task rpc frame block index)
  "On a library's pthread: hand the callback INDEX to the Lisp thread waiting for its call and give ring 3 the
result; NIL (the pthread ends) when Lisp left the callback another way or the wait was interrupted."
  (let ((callback (and (< index (length *foreign-callbacks*)) (aref *foreign-callbacks* index))))
    (when callback
      (call-with-mutex (linux-rpc/lock rpc)
        (lambda ()
          (setf (linux-rpc/callback-result rpc) nil
                (linux-rpc/callback rpc) (cons task (callback-registers callback frame block)))))
      (when (eq :done (task-wait block nil (lambda () (linux-rpc/callback-result rpc))))
        (let ((answer (shiftf (linux-rpc/callback-result rpc) nil)))
          (unless (eq (first answer) :failed)
            (callback-return callback frame block (first answer))))))))

(defun run-linux-callback (rpc)
  "On the Lisp thread waiting for RPC's call: run the callback its pthread made, in the current library, and
wake the pthread with the result; leaving it another way fails the call and the library."
  (destructuring-bind (task . request) (shiftf (linux-rpc/callback rpc) nil)
    (let ((answer nil) (cage (foreign-cage)))
      (unwind-protect (setq answer (list (call-foreign-callback cage request)))
        (unless answer (setf (cffi-cage/failed cage) t))
        (call-with-mutex (linux-rpc/lock rpc)
          (lambda () (setf (linux-rpc/callback-result rpc) (or answer (list :failed)))))
        (wake-task task)))))

(defun wait-linux-library (process &optional (rpc (process/library-rpc process)))
  "Return true at the next rendezvous, running the callbacks the call makes meanwhile. Stop and reap the worker
on timeout, keeping its mappings."
  (let ((deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second))))
    (let wait ()
      (cond ((eq (linux-rpc/state rpc) :idle) t)
            ((process-done? process) nil)
            ((linux-rpc/callback rpc)
             (run-linux-callback rpc)
             (setq deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second)))
             (wait))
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
          (when (linux-rpc/task rpc) (wake-task (linux-rpc/task rpc)))))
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

(defun %linux-slot-worker (cage)
  "With the cage locked, have libc create one pthread. Old single-task helpers support slot zero only."
  (let* ((process (cffi-cage/linux-process cage)) (factory (process/library-rpc process))
         (rpc (make-linux-rpc :writable-data (linux-rpc/writable-data factory))))
    (unless (linux-rpc/factory factory)
      (when (cffi-cage/slots cage) (error "Rebuild /bin/djos-cffi for concurrent calls"))
      (return-from %linux-slot-worker factory))
    (call-with-mutex (linux-rpc/lock factory)
      (lambda ()
        (setf (linux-rpc/request factory) rpc (linux-rpc/state factory) :spawn)
        (wake-task (linux-rpc/task factory))))
    (unless (wait-linux-library process factory)
      (setf (cffi-cage/failed cage) t)
      (error "Foreign pthread factory stopped"))
    (unless (zerop (linux-rpc/result factory))
      (error "Foreign pthread_create failed: ~D" (linux-rpc/result factory)))
    (unless (wait-linux-library process rpc)
      (setf (cffi-cage/failed cage) t)
      (error "Foreign pthread stopped during startup"))
    rpc))

(defun run-linux-call (cage rpc rip rsp registers)
  "Resume only the leased pthread. Quiesce the group on terminal failure before unwinding buffers."
  (let ((process (cffi-cage/linux-process cage)))
    (without-interrupts
      (call-with-mutex (linux-rpc/lock rpc)
        (lambda ()
          (unless (eq (linux-rpc/state rpc) :idle) (error "Linux library not ready"))
          (setf (linux-rpc/result rpc) nil
                (linux-rpc/request rpc) (list rip rsp registers)
                (linux-rpc/state rpc) :pending)
          (wake-task (linux-rpc/task rpc))))
      (unless (wait-linux-library process rpc)
        (setf (cffi-cage/failed cage) t)
        (setf (linux-rpc/result rpc) nil)))
    (or (linux-rpc/result rpc)
        (signal-cage-fault cage (or (linux-rpc/fault rpc) (list -3 rip 0 0))))))
