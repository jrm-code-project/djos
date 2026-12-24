;;; -*- mode: lisp; -*-
;;;; Foreign programs: the system-call dispatcher (%SYSCALL) and the calls themselves.
;;;; Part of the foreign-program runtime begun in processes.lisp.

(in-package "DJOS-SYSTEM")

;;; System calls

(defun %frame-word (frame offset)
  "The signed 64-bit word at OFFSET in a system call's frame (DJOS-CONSTANTS:*FRAME-FIELDS*); also
used for the 64-bit fields of a thread block."
  (let ((low (%mem-ref32 (+ frame offset))) (high (%mem-ref32 (+ frame offset 4))))
    (+ low (ash (if (logbitp 31 high) (- high #x100000000) high) 32))))

(defun %frame-set (frame offset value)
  "Sets the 64-bit word at OFFSET in a frame (as %FRAME-WORD reads it)."
  (%mem-set32 (+ frame offset) (ldb (byte 32 0) value))
  (%mem-set32 (+ frame offset 4) (ldb (byte 32 32) value)))

(defun %frame-result (frame result)
  "Write the low 64 bits of RESULT into a live system-call FRAME and tell the kernel to keep RAX."
  (%frame-set frame #.(djos-constants:frame-offset :rax) result)
  (%frame-set frame #.(djos-constants:frame-offset :vector) +process-frame-sigreturn+)
  t)

(defun %syscall (frame block)
  "Static root slot 15: a ring-3 thread's SYSCALL (vector slot 0), exception (#x100, D86) or signal
to deliver (#x101, D87), with its frame's address and its block. Returns a fixnum result, T to
resume with the frame's RAX (including bignum results), or NIL to end the thread."
  (let ((thread (current-thread-object)))
    (when (and (thread? thread) (thread/foreign-call thread))
      (return-from %syscall
        (handler-case (cage-dispatch (thread/foreign-call thread) frame block)
          (serious-condition () nil)))))
  (let* ((task (task-of-thread (current-thread-object)))
         (process (and task (process-task/process task)))
         (kind (%frame-word frame #.(djos-constants:frame-offset :vector))))
    (when (and task (eql (process-task/block task) 0)) (setf (process-task/block task) block))
    (cond ((and (/= kind +process-frame-system-call+) (null process))
           ;; a ring-3 thread without a process (the kernel's tests): reported, and it ends
           (format *error-output* "~&DJOS: a thread took exception ~D at RIP ~X, CR2 ~X; the thread ends~%"
                   (%mem-ref32 (+ block #.(djos-constants:thread-offset :fault)))
                   (%frame-word frame #.(djos-constants:frame-offset :rip))
                   (%frame-word block #.(djos-constants:thread-offset :fault-address)))
           nil)
          ((null process) (- +enosys+))
          (t
           (let ((result
                   (handler-case
                       (let ((*demand-process* process))
                         (constant-case kind
                           (+process-frame-system-call+
                            (if (process/win32 process)
                                (%win32-call task frame block)
                                (let ((value (if (process/library-rpc process)
                                                 (linux-library-syscall task frame block)
                                                 (%syscall-dispatch task frame block))))
                                  (if (bignum? value) (%frame-result frame value) value))))
                           (+process-frame-exception+ (if (process/win32 process)
                                                   (%win32-exception task frame block)
                                                   (%user-exception task frame block)))
                           (t (deliver-signal task frame block))))
                     ;; a serious condition: CONTROL-STACK-EXHAUSTED is not an error (D115)
                     (serious-condition (condition)
                       (ignore-errors
                        (format *error-output* "~&;; ~:[system call ~D~;~*an exception~] of ~A failed: ~A~%"
                                (/= kind +process-frame-system-call+) (%frame-word frame #.(djos-constants:frame-offset :rax)) (process/path process) condition))
                       (if (= kind +process-frame-system-call+)
                           (- +efault+)
                           (progn (process-end process nil +sigsegv+) nil))))))
             (when result (signal-update task))
             result)))))

(defun int32 (n)
  "The low 32 bits of the argument N as a signed int: a descriptor is an int, and glibc leaves the
register's upper half as it was (AT_FDCWD arrives as #xFFFFFF9C)."
  (let ((low (ldb (byte 32 0) n))) (if (logbitp 31 low) (- low #x100000000) low)))

(defun statx-bytes (stat)
  "Linux's struct statx (256 bytes) for the struct stat bytes STAT (D88)."
  (let ((b (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u32 b 0 +statx-basic-stats+)                      ; stx_mask
    (put-u32 b 4 (little-endian-u32 stat 56))                           ; stx_blksize
    (put-u32 b 16 (little-endian-u32 stat 16))                          ; stx_nlink
    (put-u32 b 28 (u16 stat 24))                          ; stx_mode (16 bits; the next field 0)
    (put-u64 b 32 (u64 stat 8))                           ; stx_ino
    (put-u64 b 40 (u64 stat 48))                          ; stx_size
    (put-u64 b 48 (u64 stat 64))                          ; stx_blocks
    (dolist (o '(64 80 96 112)) (put-u64 b o (u64 stat 88))) ; atime, btime, ctime, mtime: st_mtime
    (put-u32 b 140 1)                                       ; stx_dev_minor, as st_dev
    b))

(defun statfs-bytes ()
  "Linux's struct statfs (120 bytes) of any DJOS volume: a FAT-like file system of 4 KiB blocks."
  (let ((b (make-array 120 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u64 b 0 +msdos-super-magic+)                      ; f_type
    (put-u64 b 8 4096)                                      ; f_bsize
    (put-u64 b 64 255)                                      ; f_namelen
    (put-u64 b 72 4096)                                     ; f_frsize
    b))

(defun %syscall-dispatch (task frame block)
  "Dispatch TASK's Linux system call using the number and arguments in FRAME.  Return the result or
negative errno, or NIL to end the thread."
  (let* ((process (process-task/process task))
         (number (%frame-word frame #.(djos-constants:frame-offset :rax)))
         (a0 (%frame-word frame #.(djos-constants:frame-offset :rdi)))
         (a1 (%frame-word frame #.(djos-constants:frame-offset :rsi)))
         (a2 (%frame-word frame #.(djos-constants:frame-offset :rdx)))
         (a3 (%frame-word frame #.(djos-constants:frame-offset :r10)))
         (a4 (%frame-word frame #.(djos-constants:frame-offset :r8)))
         (a5 (%frame-word frame #.(djos-constants:frame-offset :r9)))
         (space (process/space process))
         (root (process/root process)))
    (declare (ignorable a4 a5))
    (labels ((fd (n) (process-fd process (int32 n)))
             (view-at (dirfd address)
               ;; the path in the program's terms (D88), or NIL
               (let ((name (user-string space address)) (dirfd (int32 dirfd)))
                 (cond ((null name) nil)
                       ((or (= dirfd +at-fdcwd+) (and (> (length name) 0) (char= (char name 0) #\/)))
                        (normalize-path name (process/cwd process)))
                       (t (let ((d (process-fd process dirfd)))
                            (and d (eq (file-descriptor/kind d) :directory) (file-descriptor/path d)
                                 (normalize-path name (view-path root (file-descriptor/path d)))))))))
             (path-at (dirfd address)
               ;; found under the program's root
               (let ((view (view-at dirfd address))) (and view (real-path root view))))
             (stat-at (dirfd address)
               ;; the stat bytes of the path, a device or /proc/self's included (D89), or NIL
               (let ((view (view-at dirfd address)))
                 (and view (or (special-stat process view) (path-stat (real-path root view))))))
             (cloexec (fd flag)
               (if flag (setf (gethash fd (process/cloexec process)) t) (remhash fd (process/cloexec process)))
               fd)
             (put-bytes (address bytes) (if (user-write space address bytes) 0 (- +efault+))))
      (constant-case number
        (+sys-read+ (let ((d (fd a0))) (if d (fd-read process d a1 a2) (- +ebadf+))))
        (+sys-write+ (let ((d (fd a0))) (if d (fd-write process d a1 a2) (- +ebadf+))))
        ((+sys-open+ +sys-openat+)
         (let ((view (if (= number +sys-open+) (view-at +at-fdcwd+ a0) (view-at a0 a1)))
               (flags (if (= number +sys-open+) a1 a2)))
           (cond ((null view) (- +enoent+))
                 ((and (process/library-rpc process)
                       (logtest (logior +o-accmode+ +o-creat+ +o-trunc+) flags)
                       (not (library-writable-path? process view))) (- +eacces+))
                 (t (let ((fd (or (unless (process/library-rpc process) (open-special process view flags))
                                  (open-path process (real-path root view) flags))))
                      (if (>= fd 0) (cloexec fd (logtest flags +o-cloexec+)) fd))))))
        (+sys-close+ (fd-close process (int32 a0)))
        ((+sys-stat+ +sys-lstat+)
         (let ((stat (stat-at +at-fdcwd+ a0)))
           (if stat (put-bytes a1 stat) (- +enoent+))))
        (+sys-fstat+ (let ((d (fd a0))) (if d (put-bytes a1 (fd-stat d)) (- +ebadf+))))
        (+sys-newfstatat+
         (let ((name (user-string space a1)))
           (if (and (logtest a3 +at-empty-path+) (equal name ""))
               (let ((d (fd a0))) (if d (put-bytes a2 (fd-stat d)) (- +ebadf+)))
               (let ((stat (stat-at a0 a1)))
                 (if stat (put-bytes a2 stat) (- +enoent+))))))
        (+sys-lseek+
         (let ((d (fd a0)))
           (cond ((null d) (- +ebadf+))
                 ((not (eq (file-descriptor/kind d) :file)) (- +einval+))
                 (t (let ((new (constant-case a2
                                 (+seek-set+ a1)
                                 (+seek-cur+ (+ (file-descriptor/position d) a1))
                                 (+seek-end+ (+ (fdes-size d) a1))
                                 (t -1))))
                      (cond ((< new 0) (- +einval+))
                            ((> new #x7FFFFFFFFFFFFFFF) (- +eoverflow+))
                            (t (setf (file-descriptor/position d) new))))))))
        ((+sys-mmap+ +sys-mprotect+ +sys-munmap+ +sys-brk+)
         (call-with-mutex (process/memory-lock process)
                          (lambda ()
                            (constant-case number
                              (+sys-mmap+ (sys-mmap process a0 a1 a2 a3 a4 a5))
                              (+sys-mprotect+ (sys-mprotect process a0 a1 a2))
                              (+sys-munmap+ (sys-munmap process a0 a1))
                              (t (sys-brk process a0))))))
        (+sys-madvise+
         (cond
           ((not (user-span? a0 (page-up a1))) (- +einval+))
           ((and (member a2 '(4 8)) (= 0 (logand a0 #.djos-constants:+hw-page-mask+)) (> a1 0))
             ;; MADV_DONTNEED (4), MADV_FREE (8): the pages go and come back zero on their next
             ;; touch, which the Go runtime counts on when it reuses memory it gave back
             (call-with-mutex (process/memory-lock process)
                              (lambda ()
                                (%user-unmap (process/space process) a0 (floor (page-up a1) #.djos-constants:+hw-page-bytes+))
                                0)))
           (t 0)))
        (+sys-prctl+ (if (= a0 +pr-set-name+) 0 (- +einval+)))                  ; PR_SET_NAME only
        (+sys-rt-sigaction+ (sys-sigaction task a0 a1 a2))
        (+sys-rt-sigprocmask+ (sys-sigprocmask task a0 a1 a2))
        (+sys-rt-sigreturn+ (sys-sigreturn task frame block))
        (+sys-sigaltstack+ (sys-sigaltstack task frame a0 a1))
        (+sys-sched-yield+ (thread-yield) 0)
        (+sys-nanosleep+ (sys-sleep task block (user-timespec space a0) nil))
        (+sys-clock-nanosleep+
         (sys-sleep task block (user-timespec space a2) (and (logtest a1 +timer-abstime+) a0)))
        (+sys-clock-getres+
         (if (= a1 0) 0 (put-bytes a1 (let ((b (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
                                        (put-u64 b 8 1) b))))
        (+sys-clone+ (sys-clone task block a0 a1 a2 a3 a4))
        (+sys-kill+ (sys-kill process a0 a1))
        (+sys-tkill+ (sys-tgkill process nil a0 a1))
        (+sys-tgkill+ (sys-tgkill process a0 a1 a2))
        (+sys-futex+ (sys-futex task block a0 a1 a2 a3 a4 a5))
        (+sys-sched-setaffinity+ 0)
        (+sys-sched-getaffinity+
         (if (< a1 8) (- +einval+)
             (let ((b (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
               (put-u64 b 0 (1- (ash 1 (max 1 (min 64 (interrupt-field #.(djos-constants:interrupt-offset :cpus-online)))))))
               (if (user-write space a2 b) 8 (- +efault+)))))
        (+sys-getrlimit+ (put-rlimit space a0 a1))
        (+sys-setrlimit+ 0)
        (+sys-prlimit64+ (if (= a3 0) 0 (put-rlimit space a1 a3)))
        ((+sys-eventfd+ +sys-eventfd2+)
         (fd-install process (make-file-descriptor
                               :kind :eventfd :writable t :count a0
                               :nonblock (and (= number +sys-eventfd2+) (logtest a1 +o-nonblock+))
                               :semaphore (and (= number +sys-eventfd2+) (logtest a1 +efd-semaphore+)))))
        ((+sys-epoll-create+ +sys-epoll-create1+) (fd-install process (make-file-descriptor :kind :epoll)))
        (+sys-epoll-ctl+ (sys-epoll-ctl process a0 a1 a2 a3))
        ((+sys-epoll-wait+ +sys-epoll-pwait+) (sys-epoll-wait task block a0 a1 a2 (if (< a3 0) nil a3)))
        (+sys-poll+ (sys-poll task block a0 a1 (if (< (int32 a2) 0) nil (* (int32 a2) 1000000))))
        (+sys-ppoll+
         (multiple-value-bind (ns failure) (poll-timeout space a2)
           (or failure (sys-poll task block a0 a1 ns))))
        (+sys-epoll-pwait2+
         (multiple-value-bind (ns failure) (poll-timeout space a3)
           (or failure (sys-epoll-wait task block a0 a1 a2 (and ns (ceiling ns 1000000))))))
        (+sys-ioctl+
         (let ((d (fd a0)))
           (cond ((null d) (- +ebadf+))
                 ((eq (file-descriptor/kind d) :framebuffer) (fb-ioctl process a1 a2))
                 ((not (eq (file-descriptor/kind d) :console)) (- +enotty+))
                 ((file-descriptor/terminal d) (tty-ioctl process (file-descriptor/terminal d) a1 a2))
                 ((= a1 +tiocgpgrp+) (if (user-write-u32 space a2 (process/pgid process)) 0 (- +efault+)))
                 ((= a1 +tiocspgrp+) 0)
                 (t (- +enotty+)))))                                      ; TCGETS: no terminal modes
        ((+sys-readv+ +sys-writev+)
         (let ((d (fd a0)) (total 0))
           (if (null d)
               (- +ebadf+)
               (dotimes (i a2 total)
                 (let* ((base (user-u64 space (+ a1 (* 16 i))))
                        (length (user-u64 space (+ a1 (* 16 i) 8))))
                   (unless (and base length) (return (- +efault+)))
                   (when (> length 0)
                     (let ((n (if (= number +sys-readv+) (fd-read process d base length) (fd-write process d base length))))
                       (when (< n 0) (return (if (= total 0) n total)))
                       (incf total n)
                       (when (< n length) (return total)))))))))
        ((+sys-access+ +sys-faccessat+)
         (if (if (= number +sys-access+) (stat-at +at-fdcwd+ a0) (stat-at a0 a1)) 0 (- +enoent+)))
        ((+sys-dup+ +sys-dup2+ +sys-dup3+)
         (let ((d (fd a0)) (new (int32 a1)))
           (cond ((null d) (- +ebadf+))
                 ((= number +sys-dup+) (fd-install process d))
                 ((= (int32 a0) new) (if (= number +sys-dup3+) (- +einval+) new))
                 ((< new 0) (- +ebadf+))
                 (t (fd-close process new)
                    ;; the lowest free slot from NEW is NEW itself now
                    (fd-install process d new)
                    (cloexec new (and (= number +sys-dup3+) (logtest a2 +o-cloexec+)))))))
        ((+sys-pipe+ +sys-pipe2+)
         (let* ((flags (if (= number +sys-pipe2+) a1 0))
                (pipe (make-pipe))
                (nonblock (logtest flags +o-nonblock+))
                (r (fd-install process (make-file-descriptor :kind :pipe-read :pipe pipe :nonblock nonblock)))
                (w (fd-install process (make-file-descriptor :kind :pipe-write :pipe pipe :writable t
                                                               :nonblock nonblock)))
                (b (make-array 8 :element-type '(unsigned-byte 8))))
           (cloexec r (logtest flags +o-cloexec+))
           (cloexec w (logtest flags +o-cloexec+))
           (put-u32 b 0 r)
           (put-u32 b 4 w)
           (if (user-write space a0 b) 0 (progn (fd-close process r) (fd-close process w) (- +efault+)))))
        ((+sys-fork+ +sys-vfork+) (sys-fork task block 0 0))
        (+sys-execve+
         (let ((view (view-at +at-fdcwd+ a0))
               (arguments (user-strings space a1))
               (environment (user-strings space a2)))
           (cond ((null view) (- +efault+))
                 ((or (eq arguments :fault) (eq environment :fault)) (- +efault+))
                 (t (sys-execve task frame block view arguments environment)))))
        (+sys-wait4+ (sys-wait4 task (int32 a0) a1 a2))
        (+sys-setpgid+ (sys-setpgid process (int32 a0) (int32 a1)))
        (+sys-getpgid+
         (let ((target (if (= (int32 a0) 0) process (process-by-pid (int32 a0)))))
           (if target (process/pgid target) (- +esrch+))))
        (+sys-setsid+
         (if (= (process/pgid process) (process/pid process))
             (- +eperm+)
             (setf (process/sid process) (process/pid process) (process/pgid process) (process/pid process))))
        (+sys-getsid+
         (let ((target (if (= (int32 a0) 0) process (process-by-pid (int32 a0)))))
           (if target (process/sid target) (- +esrch+))))
        (+sys-getpid+ (process/pid process))
        (+sys-exit+ (task-exit task (logand a0 255)))
        (+sys-exit-group+ (process-end process (logand a0 255) nil) nil)
        (+sys-uname+
         (let ((b (make-array 390 :element-type '(unsigned-byte 8) :initial-element 0)))
           (let ((i 0))
             (dolist (field '("Linux" "djos" "5.15.0-djos" "#1 DJOS" "x86_64" "(none)"))
               (dotimes (k (length field)) (setf (aref b (+ (* 65 i) k)) (char-code (char field k))))
               (incf i)))
           (put-bytes a0 b)))
        (+sys-fcntl+
         (constant-case a1
           ((+f-getlk+ +f-setlk+) (file-record-lock process (fd a0) a1 a2))
           ((+f-dupfd+ +f-dupfd-cloexec+)
            (if (fd a0) (cloexec (fd-install process (fd a0) (max a2 0)) (= a1 +f-dupfd-cloexec+)) (- +ebadf+)))
           (+f-getfd+ (if (fd a0) (if (gethash (int32 a0) (process/cloexec process)) +fd-cloexec+ 0) (- +ebadf+)))
           (+f-setfd+ (if (fd a0) (progn (cloexec (int32 a0) (logtest a2 +fd-cloexec+)) 0) (- +ebadf+)))
           (+f-getfl+ (let ((d (fd a0)))
                         (if d
                             (logior (if (file-descriptor/writable d) +o-rdwr+ 0) (if (file-descriptor/nonblock d) +o-nonblock+ 0))
                             (- +ebadf+))))
           (+f-setfl+ (let ((d (fd a0)))
                         (cond ((null d) (- +ebadf+)) (t (setf (file-descriptor/nonblock d) (logtest a2 +o-nonblock+)) 0))))
           (t (if (fd a0) 0 (- +ebadf+)))))
        (+sys-getcwd+
         (let* ((cwd (process/cwd process))
                (b (make-array (1+ (length cwd)) :element-type '(unsigned-byte 8) :initial-element 0)))
           (dotimes (k (length cwd)) (setf (aref b k) (char-code (char cwd k))))
           (cond ((> (length b) a1) (- +erange+))
                 ((user-write space a0 b) (length b))
                 (t (- +efault+)))))
        (+sys-chdir+
         (let ((path (path-at +at-fdcwd+ a0)))
           (cond ((null path) (- +enoent+))
                 ((path-directory? path) (setf (process/cwd process) (view-path root path)) 0)
                 (t (- +enotdir+)))))
        ((+sys-readlink+ +sys-readlinkat+)
         (let ((name (user-string space (if (= number +sys-readlink+) a0 a1)))
               (buffer (if (= number +sys-readlink+) a1 a2)) (size (if (= number +sys-readlink+) a2 a3)))
           ;; no links but the program's own path (D88)
           (if (equal name "/proc/self/exe")
               (let* ((exe (map '(vector (unsigned-byte 8)) #'char-code (process/exe process)))
                      (n (max 0 (min size (length exe)))))
                 (if (user-write space buffer exe :end n) n (- +efault+)))
               (- +einval+))))
        ((+sys-pread64+ +sys-pwrite64+)
         (let ((d (fd a0)))
           (cond ((null d) (- +ebadf+))
                 ((not (eq (file-descriptor/kind d) :file)) (- +espipe+))
                 ((< a3 0) (- +einval+))
                 (t (let ((position (file-descriptor/position d)) (append (file-descriptor/append d)))
                      (setf (file-descriptor/position d) a3 (file-descriptor/append d) nil)
                      (unwind-protect (if (= number +sys-pread64+) (fd-read process d a1 a2) (fd-write process d a1 a2))
                        (setf (file-descriptor/position d) position (file-descriptor/append d) append)))))))
        (+sys-set-robust-list+ 0)
        (+sys-rt-sigsuspend+ (sys-sigsuspend task block (user-u64 space a0)))
        (+sys-sendfile+
         (let ((out (fd a0)) (in (fd a1)))
           (cond ((or (null out) (null in)) (- +ebadf+))
                 ((not (eq (file-descriptor/kind in) :file)) (- +einval+))
                 (t (let* ((start (if (= a2 0) (file-descriptor/position in) (user-u64 space a2)))
                           (data (and start (fdes-range in start (max a3 0)))))
                      (cond ((null start) (- +efault+))
                            ((= (length data) 0) 0)
                            (t (let ((n (fd-write-octets process out data)))
                                 (when (> n 0)
                                   (if (= a2 0)
                                       (setf (file-descriptor/position in) (+ start n))
                                       (user-write-u64 space a2 (+ start n))))
                                 n))))))))
        (+sys-statx+
         (let* ((name (user-string space a1))
                (stat (if (and (logtest a2 +at-empty-path+) (equal name ""))
                          (let ((d (fd a0))) (and d (fd-stat d)))
                          (stat-at a0 a1))))
           (if stat (put-bytes a4 (statx-bytes stat)) (- +enoent+))))
        (+sys-statfs+
         (let ((path (path-at +at-fdcwd+ a0)))
           (if (and path (or (path-directory? path) (path-file-size path)))
               (put-bytes a1 (statfs-bytes))
               (- +enoent+))))
        (+sys-fstatfs+ (if (fd a0) (put-bytes a1 (statfs-bytes)) (- +ebadf+)))
        (+sys-fadvise64+ (if (fd a0) 0 (- +ebadf+)))                            ; advice taken
        (+sys-ftruncate+                                                          ; D90
         (let ((d (fd a0)))
           (cond ((null d) (- +ebadf+))
                 ((or (not (file-descriptor/file d)) (not (file-descriptor/writable d))) (- +einval+))
                 ((< a1 0) (- +einval+))
                 (t (open-file-truncate (file-descriptor/file d) a1) 0))))
        (+sys-truncate+                                                           ; D90
         (let ((path (path-at +at-fdcwd+ a0)))
           (cond ((or (null path) (null (path-file-size path))) (- +enoent+))
                 ((< a1 0) (- +einval+))
                 (t (let ((file (open-file-acquire path)))
                      (unwind-protect (open-file-truncate file a1) (open-file-release file)))
                    0))))
        ((+sys-fsync+ +sys-fdatasync+)
         (let* ((d (fd a0)) (path (and d (file-descriptor/path d))) (mount (and path (mount-of path))))
           (cond ((null d) (- +ebadf+))
                 ((native-operation? mount :flush)
                  (handler-case (progn (mount-call mount :flush path) 0) (error () (- +eio+))))
                 ((process/library-rpc process) (- +eio+))
                 (t 0))))
        (+sys-getpgrp+ (process/pgid process))
        (+sys-umask+ (prog1 (process/umask process) (setf (process/umask process) (logand a0 #o777))))
        (+sys-socket+ (- +eafnosupport+))
        ((+sys-getsockname+ +sys-getpeername+) (- +enotsock+))
        (+sys-rseq+ (- +enosys+))                                               ; the C library goes on without
        (+sys-gettimeofday+
         (let ((b (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
               (now (realtime-ns)))
           (put-u64 b 0 (floor now 1000000000))
           (put-u64 b 8 (floor (mod now 1000000000) 1000))
           (if (= a0 0) 0 (put-bytes a0 b))))
        ((+sys-getuid+ +sys-getgid+ +sys-geteuid+ +sys-getegid+) 0)
        (+sys-getppid+ (let ((parent (process/parent process))) (if parent (process/pid parent) 1)))
        (+sys-arch-prctl+
         (constant-case a0
           (+arch-set-fs+ (cond ((not (user-span? a1 0)) (- +eperm+))
                                (t (%frame-set block #.(djos-constants:thread-offset :fs-base) a1) 0)))
           (+arch-get-fs+ (if (user-write-u64 space a1 (+ (%mem-ref32 (+ block #.(djos-constants:thread-offset :fs-base)))
                                                            (ash (%mem-ref32 (+ block #.(+ (djos-constants:thread-offset :fs-base) 4))) 32)))
                               0 (- +efault+)))
           (t (- +einval+))))
        (+sys-gettid+ (process-task/tid task))
        (+sys-set-tid-address+ (setf (process-task/clear-tid task) a0) (process-task/tid task))
        (+sys-time+
         (let ((now (- (get-universal-time) 2208988800)))
           (if (or (= a0 0) (user-write-u64 space a0 now)) now (- +efault+))))
        (+sys-getdents64+ (let ((d (fd a0))) (if d (getdents process d a1 a2) (- +ebadf+))))
        (+sys-clock-gettime+
         (let ((b (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
               ;; CLOCK_REALTIME (0) and its kin, _COARSE (5), _ALARM (8) and CLOCK_TAI (11);
               ;; every other clock is the monotonic one
               (ns (if (member a0 '(0 5 8 11)) (realtime-ns) (monotonic-ns))))
           (put-u64 b 0 (floor ns 1000000000))
           (put-u64 b 8 (mod ns 1000000000))
           (put-bytes a1 b)))
        (+sys-getrandom+
         (cond ((or (minusp a1) (not (zerop (logandc2 a2 7)))) (- +einval+))
               (t (let ((b (secure-random-octets (min a1 65536))))
                    (if (user-write space a0 b) (length b) (- +efault+))))))
        (t (unless (member number (process/unknown process))
             (setf (process/unknown process) (cons number (process/unknown process)))
             ;; once per program and call, whole, as the program's own writes are
             (ignore-errors
              (call-with-masked-mutex *output-lock*
                               (lambda ()
                                 (format *error-output* "~&;; DJOS lacks system call ~D (~A)~%" number (process/path process))
                                 (force-output *error-output*)))))
           (- +enosys+))))))

(defun sys-brk (process address)
  "brk: moves the break to ADDRESS when it lies above the heap's start, within a GiB of it, in ring 3's half and
clear of other mappings; returns the break.  The heap's pages are filled on first touch."
  (let ((start (process/break-start process)) (old (process/break process)))
    (when (and (>= address start) (< address (+ start #x40000000)) (<= (page-up address) +process-user-limit+))
      (let ((old-end (page-up old)) (new-end (page-up address)))
        (cond ((> new-end old-end)
               (unless (overlapping-mapping (process/maps process) old-end new-end)
                 (vma-add process start new-end 3)
                 (setf (process/break process) address)))
              (t (when (< new-end old-end)
                   (%user-unmap (process/space process) new-end (floor (- old-end new-end) #.djos-constants:+hw-page-bytes+)))
                 (vma-remove process new-end old-end)
                 (when (> new-end start) (vma-add process start new-end 3))
                 (setf (process/break process) address)))))
    (process/break process)))

(defun linux-protection (prot)
  "PROT_READ 1, PROT_WRITE 2, PROT_EXEC 4: the same bits as a mapping's."
  (logand prot 7))

(defun fb-var-screeninfo (fb)
  "Linux's 160-byte struct fb_var_screeninfo for FB: 32 bits per pixel, no virtual screen beyond it,
the colour fields in FB's byte order (:RGBX has red in the lowest byte)."
  (let ((b (make-array 160 :element-type '(unsigned-byte 8) :initial-element 0))
        (red (if (eq (framebuffer/format fb) :rgbx) 0 16)))
    (put-u32 b 0 (framebuffer/width fb))                      ; xres
    (put-u32 b 4 (framebuffer/height fb))                     ; yres
    (put-u32 b 8 (framebuffer/width fb))                      ; xres_virtual
    (put-u32 b 12 (framebuffer/height fb))                    ; yres_virtual
    (put-u32 b 24 32)                                         ; bits_per_pixel
    (put-u32 b 32 red) (put-u32 b 36 8)                       ; red: offset, length
    (put-u32 b 44 8) (put-u32 b 48 8)                         ; green
    (put-u32 b 56 (- 16 red)) (put-u32 b 60 8)                ; blue
    b))

(defun fb-fix-screeninfo (fb)
  "Linux's 80-byte struct fb_fix_screeninfo for FB: packed pixels, true colour."
  (let ((b (make-array 80 :element-type '(unsigned-byte 8) :initial-element 0))
        (id "djos-fb"))
    (dotimes (i (length id)) (setf (aref b i) (char-code (char id i))))
    (put-u64 b 16 (framebuffer/address fb))                   ; smem_start
    (put-u32 b 24 (* (framebuffer/height fb) (framebuffer/pitch fb))) ; smem_len
    (put-u32 b 28 0)                                          ; type: FB_TYPE_PACKED_PIXELS
    (put-u32 b 36 2)                                          ; visual: FB_VISUAL_TRUECOLOR
    (put-u32 b 48 (framebuffer/pitch fb))                     ; line_length
    b))

(defun fb-ioctl (process request address)
  "ioctl REQUEST on /dev/fb0 (D133): the screen information structures are written at ADDRESS in
PROCESS; anything else is -ENOTTY."
  (let ((fb (framebuffer)) (space (process/space process)))
    (cond ((null fb) (- +enodev+))
          ((= request +fbioget-vscreeninfo+) (if (user-write space address (fb-var-screeninfo fb)) 0 (- +efault+)))
          ((= request +fbioget-fscreeninfo+) (if (user-write space address (fb-fix-screeninfo fb)) 0 (- +efault+)))
          (t (- +enotty+)))))

(defun sys-mmap (process address length prot flags fd offset)
  "Anonymous memory, filled with zeros on first touch, or a file's (D88): a private copy of the
bytes of descriptor FD from OFFSET, filled on first touch too.  At ADDRESS with MAP_FIXED (whatever
was there unmapped; MAP_FIXED_NOREPLACE refuses to replace), else above the last."
  (let* ((anonymous (logtest flags +map-anonymous+))
         (d (and (not anonymous) (process-fd process fd)))
         (fixed (logtest flags +map-fixed-any+)))
    (cond ((<= length 0) (- +einval+))
          ((and (not anonymous) (null d)) (- +ebadf+))
          ((and d (not (member (file-descriptor/kind d) '(:file :framebuffer)))) (- +enodev+))
          ((and d (/= 0 (logand offset #.djos-constants:+hw-page-mask+))) (- +einval+))
          ((and d (eq (file-descriptor/kind d) :framebuffer) (not (framebuffer-mapping-valid? offset length))) (- +einval+))
          ((and d (eq (file-descriptor/kind d) :file) (= (logand flags +map-type+) +map-shared+) (logtest prot +prot-write+)) (- +enodev+))
          (t (let* ((size (page-up length))
                    (start (if fixed
                               address
                               (prog1 (process/map-next process)
                                 (setf (process/map-next process)
                                       (+ (process/map-next process) (+ size #.djos-constants:+hw-page-bytes+)))))))
               (cond ((or (/= 0 (logand start #.djos-constants:+hw-page-mask+)) (minusp start) (>= (+ start size) +process-user-limit+)) (- +einval+))
                     ((and (logtest flags +map-fixed-noreplace+)
                           (overlapping-mapping (process/maps process) start (+ start size)))
                      (- +eexist+))
                     (t (when fixed (sys-munmap process start size))
                        (vma-add process start (+ start size) (linux-protection prot)
                                  (and d (if (eq (file-descriptor/kind d) :framebuffer) :framebuffer (or (file-descriptor/file d) (file-descriptor/data d))))
                                  (if d offset 0))
                        (cond ((and d (eq (file-descriptor/kind d) :framebuffer)
                                    (not (do ((page start (+ page #.djos-constants:+hw-page-bytes+)))
                                             ((>= page (+ start size)) t)
                                           (unless (fill-page (process/space process) (vma-at process page) page)
                                             (return nil)))))
                               (sys-munmap process start size)
                               (- +enomem+))
                              (t start)))))))))

(defun sys-munmap (process address length)
  "Unmap LENGTH bytes rounded up to pages and remove their mapping records.  Return -EINVAL for an
unaligned ADDRESS, a nonpositive LENGTH or a range not in ring 3's half, otherwise zero."
  (cond ((or (/= 0 (logand address #.djos-constants:+hw-page-mask+)) (<= length 0)
             (not (user-span? address (page-up length))))
         (- +einval+))
        (t (let ((end (+ address (page-up length))))
             (%user-unmap (process/space process) address (floor (- end address) #.djos-constants:+hw-page-bytes+))
             (vma-remove process address end)
             0))))

(defun sys-mprotect (process address length prot)
  "Changes the protection of the mapped part of the range; -ENOMEM when part of it is unmapped."
  (let ((end (+ address (page-up length))) (protection (linux-protection prot)))
    (cond ((/= 0 (logand address #.djos-constants:+hw-page-mask+)) (- +einval+))
          ((= length 0) 0)
          ((not (user-span? address (page-up length))) (- +enomem+))
          ((let gap? ((a address))
             (when (< a end)
               (let ((v (vma-at process a)))
                 (or (null v) (gap? (vma/end v))))))
           (- +enomem+))
          (t ;; each piece keeps its source (D88)
             (let ((pieces '()))
               (dolist (v (process/maps process))
                 (let ((a (max (vma/start v) address)) (b (min (vma/end v) end)))
                   (when (< a b) (push (vma-piece v a b protection) pieces))))
               (vma-remove process address end)
               (setf (process/maps process) (nconc pieces (process/maps process))))
             (protect-pages (process/space process) address end protection)
             0))))
