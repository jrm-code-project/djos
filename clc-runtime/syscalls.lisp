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
          (serious-condition (condition) (report-failure "a foreign library's call" condition))))))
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
                                (/= kind +process-frame-system-call+)
                                (%frame-word frame #.(djos-constants:frame-offset :rax)) (process/path process) condition))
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

(defun set-cloexec (process fd flag)
  "Mark or unmark PROCESS's descriptor FD close-on-exec, as FLAG says, and return FD."
  (if flag (setf (gethash fd (process/cloexec process)) t) (remhash fd (process/cloexec process)))
  fd)

(defun user-put-octets (space address octets)
  "Write OCTETS at ADDRESS in SPACE for a system call: its result, 0 or -EFAULT."
  (if (user-write space address octets) 0 (- +efault+)))

(defun process-view-at (process dirfd address)
  "The path at ADDRESS in the program's terms (D88), relative to the directory DIRFD, or NIL."
  (let ((name (user-string (process/space process) address)) (dirfd (int32 dirfd)))
    (cond ((null name) nil)
          ((or (= dirfd +at-fdcwd+) (and (> (length name) 0) (char= (char name 0) #\/)))
           (normalize-path name (process/cwd process)))
          (t (let ((d (process-fd process dirfd)))
               (and d (eq (file-descriptor/kind d) :directory) (file-descriptor/path d)
                    (normalize-path name (view-path (process/root process) (file-descriptor/path d)))))))))

(defun process-path-at (process dirfd address)
  "The path at ADDRESS found under the program's root, or NIL."
  (let ((view (process-view-at process dirfd address))) (and view (real-path (process/root process) view))))

(defun process-stat-at (process dirfd address)
  "The struct stat bytes of the path at ADDRESS, a device or /proc/self's included (D89), or NIL."
  (let ((view (process-view-at process dirfd address)))
    (and view (or (special-stat process view) (path-stat (real-path (process/root process) view))))))

;;; ---- the system calls

(defconstant +system-call-limit+ 512 "One more than the largest number *SYSTEM-CALLS* has room for.")

(defvar *system-calls* (make-array +system-call-limit+ :initial-element nil)
  "The function of each Linux system call by its number, called with the task, its frame and its block, or NIL.")

(defun enter-system-call (numbers function)
  "Make FUNCTION do the Linux system calls NUMBERS."
  (dolist (number numbers) (setf (svref *system-calls* number) function)))

(defmacro define-system-call (name numbers (&rest variables) documentation &body body)
  "Define SYSTEM-CALL-NAME, which does the Linux system calls NUMBERS, and enter it in *SYSTEM-CALLS*.  BODY's value is
the call's result, a negated errno, or NIL to end the thread.  VARIABLES are those of these names that BODY uses: TASK,
the calling PROCESS-TASK; its FRAME and BLOCK; its PROCESS, with its address SPACE and ROOT; the call's NUMBER; and its
arguments A0 to A5."
  (let ((function (intern (concatenate 'string "SYSTEM-CALL-" (symbol-name name))
                          (symbol-package 'define-system-call))))
    (flet ((binding (variable)
             (list variable
                   (ecase variable
                     (process '(process-task/process task))
                     (space '(process/space (process-task/process task)))
                     (root '(process/root (process-task/process task)))
                     (number '(%frame-word frame #.(djos-constants:frame-offset :rax)))
                     (a0 '(%frame-word frame #.(djos-constants:frame-offset :rdi)))
                     (a1 '(%frame-word frame #.(djos-constants:frame-offset :rsi)))
                     (a2 '(%frame-word frame #.(djos-constants:frame-offset :rdx)))
                     (a3 '(%frame-word frame #.(djos-constants:frame-offset :r10)))
                     (a4 '(%frame-word frame #.(djos-constants:frame-offset :r8)))
                     (a5 '(%frame-word frame #.(djos-constants:frame-offset :r9)))))))
      `(progn
         (defun ,function (task frame block)
           ,documentation
           (declare (ignorable task frame block))
           (let ,(mapcar #'binding (remove-if (lambda (variable) (member variable '(task frame block))) variables))
             ,@body))
         (enter-system-call (list ,@numbers) #',function)))))

(defun %syscall-dispatch (task frame block)
  "Do TASK's Linux system call, whose number and arguments are in FRAME.  Return the result or
negative errno, or NIL to end the thread."
  (let* ((number (%frame-word frame #.(djos-constants:frame-offset :rax)))
         (function (and (< -1 number +system-call-limit+) (svref *system-calls* number))))
    (if function
        (funcall function task frame block)
        (unknown-system-call (process-task/process task) number))))

(defun unknown-system-call (process number)
  "Say, once per program and call, that DJOS has no system call NUMBER; -ENOSYS."
  (unless (member number (process/unknown process))
    (setf (process/unknown process) (cons number (process/unknown process)))
    ;; whole, as the program's own writes are
    (ignore-errors
     (call-with-masked-mutex *output-lock*
                             (lambda ()
                               (format *error-output* "~&;; DJOS lacks system call ~D (~A)~%" number (process/path process))
                               (force-output *error-output*)))))
  (- +enosys+))

(define-system-call read (+sys-read+) (process a0 a1 a2)
  "Read into the buffer A1, at most A2 bytes, from the descriptor A0."
  (let ((d (process-fd process (int32 a0)))) (if d (fd-read process d a1 a2) (- +ebadf+))))

(define-system-call write (+sys-write+) (process a0 a1 a2)
  "Write A2 bytes from A1 to the descriptor A0."
  (let ((d (process-fd process (int32 a0)))) (if d (fd-write process d a1 a2) (- +ebadf+))))

(define-system-call open (+sys-open+ +sys-openat+) (process root number a0 a1 a2)
  "open and openat: a descriptor for the path, a device or /proc/self's included."
  (let ((view (if (= number +sys-open+) (process-view-at process +at-fdcwd+ a0) (process-view-at process a0 a1)))
        (flags (if (= number +sys-open+) a1 a2)))
    (cond ((null view) (- +enoent+))
          ((and (process/library-rpc process)
                (logtest (logior +o-accmode+ +o-creat+ +o-trunc+) flags)
                (not (library-writable-path? process view))) (- +eacces+))
          (t (let ((fd (or (unless (process/library-rpc process) (open-special process view flags))
                           (open-path process (real-path root view) flags))))
               (if (>= fd 0) (set-cloexec process fd (logtest flags +o-cloexec+)) fd))))))

(define-system-call close (+sys-close+) (process a0)
  "Close the descriptor A0."
  (fd-close process (int32 a0)))

(define-system-call stat (+sys-stat+ +sys-lstat+) (process space a0 a1)
  "stat and lstat (there are no links to follow) of the path A0 into A1."
  (let ((stat (process-stat-at process +at-fdcwd+ a0)))
    (if stat (user-put-octets space a1 stat) (- +enoent+))))

(define-system-call fstat (+sys-fstat+) (process space a0 a1)
  "The struct stat of the descriptor A0 into A1."
  (let ((d (process-fd process (int32 a0)))) (if d (user-put-octets space a1 (fd-stat d)) (- +ebadf+))))

(define-system-call newfstatat (+sys-newfstatat+) (process space a0 a1 a2 a3)
  "The struct stat of the path A1 from the directory A0, or with AT_EMPTY_PATH of A0 itself, into A2."
  (let ((name (user-string space a1)))
    (if (and (logtest a3 +at-empty-path+) (equal name ""))
        (let ((d (process-fd process (int32 a0)))) (if d (user-put-octets space a2 (fd-stat d)) (- +ebadf+)))
        (let ((stat (process-stat-at process a0 a1)))
          (if stat (user-put-octets space a2 stat) (- +enoent+))))))

(define-system-call lseek (+sys-lseek+) (process a0 a1 a2)
  "Move the position of the file A0 by A1 from where A2 says."
  (let ((d (process-fd process (int32 a0))))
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

(define-system-call mmap (+sys-mmap+ +sys-mprotect+ +sys-munmap+ +sys-brk+) (process number a0 a1 a2 a3 a4 a5)
  "mmap, mprotect, munmap and brk, which change the process's mappings under their lock."
  (call-with-mutex (process/memory-lock process)
                   (lambda ()
                     (constant-case number
                       (+sys-mmap+ (sys-mmap process a0 a1 a2 a3 a4 a5))
                       (+sys-mprotect+ (sys-mprotect process a0 a1 a2))
                       (+sys-munmap+ (sys-munmap process a0 a1))
                       (t (sys-brk process a0))))))

(define-system-call madvise (+sys-madvise+) (process a0 a1 a2)
  "Advice about A1 bytes at A0: only MADV_DONTNEED and MADV_FREE do something."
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

(define-system-call prctl (+sys-prctl+) (a0)
  "PR_SET_NAME is accepted; nothing else is."
  (if (= a0 +pr-set-name+) 0 (- +einval+)))

(define-system-call rt-sigaction (+sys-rt-sigaction+) (task a0 a1 a2)
  "A signal's handler."
  (sys-sigaction task a0 a1 a2))

(define-system-call rt-sigprocmask (+sys-rt-sigprocmask+) (task a0 a1 a2)
  "The thread's blocked signals."
  (sys-sigprocmask task a0 a1 a2))

(define-system-call rt-sigreturn (+sys-rt-sigreturn+) (task frame block)
  "Resume what a signal's handler interrupted."
  (sys-sigreturn task frame block))

(define-system-call sigaltstack (+sys-sigaltstack+) (task frame a0 a1)
  "The thread's alternate signal stack."
  (sys-sigaltstack task frame a0 a1))

(define-system-call sched-yield (+sys-sched-yield+) ()
  "Let another thread run."
  (thread-yield) 0)

(define-system-call nanosleep (+sys-nanosleep+) (task block space a0)
  "Sleep for the timespec A0."
  (sys-sleep task block (user-timespec space a0) nil))

(define-system-call clock-nanosleep (+sys-clock-nanosleep+) (task block space a0 a1 a2)
  "Sleep for, or with TIMER_ABSTIME until, the timespec A2 of the clock A0."
  (sys-sleep task block (user-timespec space a2) (and (logtest a1 +timer-abstime+) a0)))

(define-system-call clock-getres (+sys-clock-getres+) (space a1)
  "Every clock's resolution is given as 1 ns."
  (if (= a1 0) 0 (user-put-octets space a1 (let ((b (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
                                 (put-u64 b 8 1) b))))

(define-system-call clone (+sys-clone+) (task block a0 a1 a2 a3 a4)
  "A new thread, or a process."
  (sys-clone task block a0 a1 a2 a3 a4))

(define-system-call kill (+sys-kill+) (process a0 a1)
  "Send the signal A1 to the process or group A0."
  (sys-kill process a0 a1))

(define-system-call tkill (+sys-tkill+) (process a0 a1)
  "Send the signal A1 to the thread A0."
  (sys-tgkill process nil a0 a1))

(define-system-call tgkill (+sys-tgkill+) (process a0 a1 a2)
  "Send the signal A2 to the thread A1 of the process A0."
  (sys-tgkill process a0 a1 a2))

(define-system-call futex (+sys-futex+) (task block a0 a1 a2 a3 a4 a5)
  "Wait on or wake waiters of the word A0."
  (sys-futex task block a0 a1 a2 a3 a4 a5))

(define-system-call sched-setaffinity (+sys-sched-setaffinity+) ()
  "Accepted and ignored."
  0)

(define-system-call sched-getaffinity (+sys-sched-getaffinity+) (space a1 a2)
  "The CPUs online, as a mask of 8 bytes at A2."
  (if (< a1 8) (- +einval+)
      (let ((b (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
        (put-u64 b 0 (1- (ash 1 (max 1 (min 64 (interrupt-field #.(djos-constants:interrupt-offset :cpus-online)))))))
        (if (user-write space a2 b) 8 (- +efault+)))))

(define-system-call getrlimit (+sys-getrlimit+) (space a0 a1)
  "The limit A0 into A1."
  (put-rlimit space a0 a1))

(define-system-call setrlimit (+sys-setrlimit+) ()
  "Accepted and ignored."
  0)

(define-system-call prlimit64 (+sys-prlimit64+) (space a1 a3)
  "The limit A1 into A3, if it is not 0; a new limit is ignored."
  (if (= a3 0) 0 (put-rlimit space a1 a3)))

(define-system-call eventfd (+sys-eventfd+ +sys-eventfd2+) (process number a0 a1)
  "eventfd and eventfd2: a counter that starts at A0."
  (fd-install process (make-file-descriptor
                        :kind :eventfd :writable t :count a0
                        :nonblock (and (= number +sys-eventfd2+) (logtest a1 +o-nonblock+))
                        :semaphore (and (= number +sys-eventfd2+) (logtest a1 +efd-semaphore+)))))

(define-system-call epoll-create (+sys-epoll-create+ +sys-epoll-create1+) (process)
  "epoll_create and epoll_create1."
  (fd-install process (make-file-descriptor :kind :epoll)))

(define-system-call epoll-ctl (+sys-epoll-ctl+) (process a0 a1 a2 a3)
  "Add, change or remove what an epoll descriptor watches."
  (sys-epoll-ctl process a0 a1 a2 a3))

(define-system-call epoll-wait (+sys-epoll-wait+ +sys-epoll-pwait+) (task block a0 a1 a2 a3)
  "epoll_wait and epoll_pwait, with a timeout in milliseconds."
  (sys-epoll-wait task block a0 a1 a2 (if (< a3 0) nil a3)))

(define-system-call poll (+sys-poll+) (task block a0 a1 a2)
  "Wait for one of A1 descriptors, with a timeout in milliseconds."
  (sys-poll task block a0 a1 (if (< (int32 a2) 0) nil (* (int32 a2) 1000000))))

(define-system-call ppoll (+sys-ppoll+) (task block space a0 a1 a2)
  "POLL with a timespec."
  (multiple-value-bind (ns failure) (poll-timeout space a2)
    (or failure (sys-poll task block a0 a1 ns))))

(define-system-call epoll-pwait2 (+sys-epoll-pwait2+) (task block space a0 a1 a2 a3)
  "EPOLL-WAIT with a timespec."
  (multiple-value-bind (ns failure) (poll-timeout space a3)
    (or failure (sys-epoll-wait task block a0 a1 a2 (and ns (ceiling ns 1000000))))))

(define-system-call ioctl (+sys-ioctl+) (process space a0 a1 a2)
  "A device's own requests: the framebuffer's, a terminal's, the console's."
  (let ((d (process-fd process (int32 a0))))
    (cond ((null d) (- +ebadf+))
          ((eq (file-descriptor/kind d) :framebuffer) (fb-ioctl process a1 a2))
          ((not (eq (file-descriptor/kind d) :console)) (- +enotty+))
          ((file-descriptor/terminal d) (tty-ioctl process (file-descriptor/terminal d) a1 a2))
          ((= a1 +tiocgpgrp+) (if (user-write-u32 space a2 (process/pgid process)) 0 (- +efault+)))
          ((= a1 +tiocspgrp+) 0)
          (t (- +enotty+)))))

(define-system-call readv (+sys-readv+ +sys-writev+) (process space number a0 a1 a2)
  "readv and writev: the A2 pieces described at A1, until one falls short."
  (let ((d (process-fd process (int32 a0))) (total 0))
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

(define-system-call access (+sys-access+ +sys-faccessat+) (process number a0 a1)
  "access and faccessat: whether the path exists, since everything may be read and written."
  (if (if (= number +sys-access+) (process-stat-at process +at-fdcwd+ a0) (process-stat-at process a0 a1))
      0
      (- +enoent+)))

(define-system-call dup (+sys-dup+ +sys-dup2+ +sys-dup3+) (process number a0 a1 a2)
  "dup, dup2 and dup3."
  (let ((d (process-fd process (int32 a0))) (new (int32 a1)))
    (cond ((null d) (- +ebadf+))
          ((= number +sys-dup+) (fd-install process d))
          ((= (int32 a0) new) (if (= number +sys-dup3+) (- +einval+) new))
          ((< new 0) (- +ebadf+))
          (t (fd-close process new)
             ;; the lowest free slot from NEW is NEW itself now
             (fd-install process d new)
             (set-cloexec process new (and (= number +sys-dup3+) (logtest a2 +o-cloexec+)))))))

(define-system-call pipe (+sys-pipe+ +sys-pipe2+) (process space number a0 a1)
  "pipe and pipe2: the descriptors of the two ends into A0."
  (let* ((flags (if (= number +sys-pipe2+) a1 0))
         (pipe (make-pipe))
         (nonblock (logtest flags +o-nonblock+))
         (r (fd-install process (make-file-descriptor :kind :pipe-read :pipe pipe :nonblock nonblock)))
         (w (fd-install process (make-file-descriptor :kind :pipe-write :pipe pipe :writable t
                                                        :nonblock nonblock)))
         (b (make-array 8 :element-type '(unsigned-byte 8))))
    (set-cloexec process r (logtest flags +o-cloexec+))
    (set-cloexec process w (logtest flags +o-cloexec+))
    (put-u32 b 0 r)
    (put-u32 b 4 w)
    (if (user-write space a0 b) 0 (progn (fd-close process r) (fd-close process w) (- +efault+)))))

(define-system-call fork (+sys-fork+ +sys-vfork+) (task block)
  "fork and vfork."
  (sys-fork task block 0 0))

(define-system-call execve (+sys-execve+) (task frame block process space a0 a1 a2)
  "Replace the program by A0, with the arguments A1 and environment A2."
  (let ((view (process-view-at process +at-fdcwd+ a0))
        (arguments (user-strings space a1))
        (environment (user-strings space a2)))
    (cond ((null view) (- +efault+))
          ((or (eq arguments :fault) (eq environment :fault)) (- +efault+))
          (t (sys-execve task frame block view arguments environment)))))

(define-system-call wait4 (+sys-wait4+) (task a0 a1 a2)
  "Wait for a child process."
  (sys-wait4 task (int32 a0) a1 a2))

(define-system-call setpgid (+sys-setpgid+) (process a0 a1)
  "Move a process to a process group."
  (sys-setpgid process (int32 a0) (int32 a1)))

(define-system-call getpgid (+sys-getpgid+) (process a0)
  "The process group of the process A0."
  (let ((target (if (= (int32 a0) 0) process (process-by-pid (int32 a0)))))
    (if target (process/pgid target) (- +esrch+))))

(define-system-call setsid (+sys-setsid+) (process)
  "Make the process the leader of a new session, unless it leads a process group."
  (if (= (process/pgid process) (process/pid process))
      (- +eperm+)
      (setf (process/sid process) (process/pid process) (process/pgid process) (process/pid process))))

(define-system-call getsid (+sys-getsid+) (process a0)
  "The session of the process A0."
  (let ((target (if (= (int32 a0) 0) process (process-by-pid (int32 a0)))))
    (if target (process/sid target) (- +esrch+))))

(define-system-call getpid (+sys-getpid+) (process)
  "The process's number."
  (process/pid process))

(define-system-call exit (+sys-exit+) (task a0)
  "End the calling thread."
  (task-exit task (logand a0 255)))

(define-system-call exit-group (+sys-exit-group+) (process a0)
  "End the process."
  (process-end process (logand a0 255) nil) nil)

(define-system-call uname (+sys-uname+) (space a0)
  "The struct utsname into A0."
  (let ((b (make-array 390 :element-type '(unsigned-byte 8) :initial-element 0)))
    (let ((i 0))
      (dolist (field '("Linux" "djos" "5.15.0-djos" "#1 DJOS" "x86_64" "(none)"))
        (dotimes (k (length field)) (setf (aref b (+ (* 65 i) k)) (char-code (char field k))))
        (incf i)))
    (user-put-octets space a0 b)))

(define-system-call fcntl (+sys-fcntl+) (process a0 a1 a2)
  "A descriptor's locks, copies, flags and mode."
  (let ((d (process-fd process (int32 a0))))
    (if (null d)
        (- +ebadf+)
        (constant-case a1
          ((+f-getlk+ +f-setlk+) (file-record-lock process d a1 a2))
          ((+f-dupfd+ +f-dupfd-cloexec+)
           (set-cloexec process (fd-install process d (max a2 0)) (= a1 +f-dupfd-cloexec+)))
          (+f-getfd+ (if (gethash (int32 a0) (process/cloexec process)) +fd-cloexec+ 0))
          (+f-setfd+ (set-cloexec process (int32 a0) (logtest a2 +fd-cloexec+)) 0)
          (+f-getfl+ (logior (if (file-descriptor/writable d) +o-rdwr+ 0)
                             (if (file-descriptor/nonblock d) +o-nonblock+ 0)))
          (+f-setfl+ (setf (file-descriptor/nonblock d) (logtest a2 +o-nonblock+)) 0)
          (t 0)))))

(define-system-call getcwd (+sys-getcwd+) (process space a0 a1)
  "The working directory into A0."
  (let* ((cwd (process/cwd process))
         (b (make-array (1+ (length cwd)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (k (length cwd)) (setf (aref b k) (char-code (char cwd k))))
    (cond ((> (length b) a1) (- +erange+))
          ((user-write space a0 b) (length b))
          (t (- +efault+)))))

(define-system-call chdir (+sys-chdir+) (process root a0)
  "Make A0 the working directory."
  (let ((path (process-path-at process +at-fdcwd+ a0)))
    (cond ((null path) (- +enoent+))
          ((path-directory? path) (setf (process/cwd process) (view-path root path)) 0)
          (t (- +enotdir+)))))

(define-system-call readlink (+sys-readlink+ +sys-readlinkat+) (process space number a0 a1 a2 a3)
  "readlink and readlinkat: the only link is /proc/self/exe, the program's own path (D88)."
  (let ((name (user-string space (if (= number +sys-readlink+) a0 a1)))
        (buffer (if (= number +sys-readlink+) a1 a2)) (size (if (= number +sys-readlink+) a2 a3)))
    ;; no links but the program's own path (D88)
    (if (equal name "/proc/self/exe")
        (let* ((exe (ascii-octets (process/exe process)))
               (n (max 0 (min size (length exe)))))
          (if (user-write space buffer exe :end n) n (- +efault+)))
        (- +einval+))))

(define-system-call pread64 (+sys-pread64+ +sys-pwrite64+) (process number a0 a1 a2 a3)
  "pread64 and pwrite64: read or write at A3 and leave the position alone."
  (let ((d (process-fd process (int32 a0))))
    (cond ((null d) (- +ebadf+))
          ((not (eq (file-descriptor/kind d) :file)) (- +espipe+))
          ((< a3 0) (- +einval+))
          (t (let ((position (file-descriptor/position d)) (append (file-descriptor/append d)))
               (setf (file-descriptor/position d) a3 (file-descriptor/append d) nil)
               (unwind-protect (if (= number +sys-pread64+) (fd-read process d a1 a2) (fd-write process d a1 a2))
                 (setf (file-descriptor/position d) position (file-descriptor/append d) append)))))))

(define-system-call set-robust-list (+sys-set-robust-list+) ()
  "Accepted and ignored."
  0)

(define-system-call rt-sigsuspend (+sys-rt-sigsuspend+) (task block space a0)
  "Wait for a signal with another mask."
  (sys-sigsuspend task block (user-u64 space a0)))

(define-system-call sendfile (+sys-sendfile+) (process space a0 a1 a2 a3)
  "Copy A3 bytes from the file A1 to the descriptor A0."
  (let ((out (process-fd process (int32 a0))) (in (process-fd process (int32 a1))))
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

(define-system-call statx (+sys-statx+) (process space a0 a1 a2 a4)
  "The struct statx of a path or descriptor into A4."
  (let* ((name (user-string space a1))
         (stat (if (and (logtest a2 +at-empty-path+) (equal name ""))
                   (let ((d (process-fd process (int32 a0)))) (and d (fd-stat d)))
                   (process-stat-at process a0 a1))))
    (if stat (user-put-octets space a4 (statx-bytes stat)) (- +enoent+))))

(define-system-call statfs (+sys-statfs+) (process space a0 a1)
  "The struct statfs of the volume of the path A0 into A1."
  (let ((path (process-path-at process +at-fdcwd+ a0)))
    (if (and path (or (path-directory? path) (path-file-size path)))
        (user-put-octets space a1 (statfs-bytes))
        (- +enoent+))))

(define-system-call fstatfs (+sys-fstatfs+) (process space a0 a1)
  "The struct statfs of the volume of the descriptor A0 into A1."
  (if (process-fd process (int32 a0)) (user-put-octets space a1 (statfs-bytes)) (- +ebadf+)))

(define-system-call fadvise64 (+sys-fadvise64+) (process a0)
  "Advice, taken and ignored."
  (if (process-fd process (int32 a0)) 0 (- +ebadf+)))

(define-system-call ftruncate (+sys-ftruncate+) (process a0 a1)
  "Make the open file A0 A1 bytes long (D90)."
  (let ((d (process-fd process (int32 a0))))
    (cond ((null d) (- +ebadf+))
          ((or (not (file-descriptor/file d)) (not (file-descriptor/writable d))) (- +einval+))
          ((< a1 0) (- +einval+))
          (t (open-file-truncate (file-descriptor/file d) a1) 0))))

(define-system-call truncate (+sys-truncate+) (process a0 a1)
  "Make the file at the path A0 A1 bytes long (D90)."
  (let ((path (process-path-at process +at-fdcwd+ a0)))
    (cond ((or (null path) (null (path-file-size path))) (- +enoent+))
          ((< a1 0) (- +einval+))
          (t (let ((file (open-file-acquire path)))
               (unwind-protect (open-file-truncate file a1) (open-file-release file)))
             0))))

(define-system-call fsync (+sys-fsync+ +sys-fdatasync+) (process a0)
  "fsync and fdatasync: write out the volume of the descriptor A0."
  (let* ((d (process-fd process (int32 a0))) (path (and d (file-descriptor/path d))) (mount (and path (mount-of path))))
    (cond ((null d) (- +ebadf+))
          ((native-operation? mount :flush)
           (handler-case (progn (mount-call mount :flush path) 0) (error () (- +eio+))))
          ((process/library-rpc process) (- +eio+))
          (t 0))))

(define-system-call getpgrp (+sys-getpgrp+) (process)
  "The caller's process group."
  (process/pgid process))

(define-system-call umask (+sys-umask+) (process a0)
  "Set the process's umask, returning the old one."
  (prog1 (process/umask process) (setf (process/umask process) (logand a0 #o777))))

(define-system-call socket (+sys-socket+) ()
  "There are no sockets."
  (- +eafnosupport+))

(define-system-call getsockname (+sys-getsockname+ +sys-getpeername+) ()
  "getsockname and getpeername: no descriptor is a socket."
  (- +enotsock+))

(define-system-call rseq (+sys-rseq+) ()
  "Not there: the C library goes on without."
  (- +enosys+))

(define-system-call gettimeofday (+sys-gettimeofday+) (space a0)
  "The time into A0."
  (let ((b (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
        (now (realtime-ns)))
    (put-u64 b 0 (floor now 1000000000))
    (put-u64 b 8 (floor (mod now 1000000000) 1000))
    (if (= a0 0) 0 (user-put-octets space a0 b))))

(define-system-call getuid (+sys-getuid+ +sys-getgid+ +sys-geteuid+ +sys-getegid+) ()
  "getuid, getgid, geteuid and getegid: every program runs as root."
  0)

(define-system-call getppid (+sys-getppid+) (process)
  "The parent's number, or 1."
  (let ((parent (process/parent process))) (if parent (process/pid parent) 1)))

(define-system-call arch-prctl (+sys-arch-prctl+) (block space a0 a1)
  "Set or get the thread's FS base."
  (constant-case a0
    (+arch-set-fs+ (cond ((not (user-span? a1 0)) (- +eperm+))
                         (t (%frame-set block #.(djos-constants:thread-offset :fs-base) a1) 0)))
    (+arch-get-fs+ (if (user-write-u64 space a1 (+ (%mem-ref32 (+ block #.(djos-constants:thread-offset :fs-base)))
                                                     (ash (%mem-ref32 (+ block #.(+ (djos-constants:thread-offset :fs-base) 4))) 32)))
                        0 (- +efault+)))
    (t (- +einval+))))

(define-system-call gettid (+sys-gettid+) (task)
  "The thread's number."
  (process-task/tid task))

(define-system-call set-tid-address (+sys-set-tid-address+) (task a0)
  "Where to write 0 and wake a waiter when the thread ends."
  (setf (process-task/clear-tid task) a0) (process-task/tid task))

(define-system-call time (+sys-time+) (space a0)
  "The time in seconds."
  (let ((now (- (get-universal-time) 2208988800)))
    (if (or (= a0 0) (user-write-u64 space a0 now)) now (- +efault+))))

(define-system-call getdents64 (+sys-getdents64+) (process a0 a1 a2)
  "The next entries of the directory A0."
  (let ((d (process-fd process (int32 a0)))) (if d (getdents process d a1 a2) (- +ebadf+))))

(define-system-call clock-gettime (+sys-clock-gettime+) (space a0 a1)
  "The time of the clock A0 into A1."
  (let ((b (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
        ;; CLOCK_REALTIME (0) and its kin, _COARSE (5), _ALARM (8) and CLOCK_TAI (11);
        ;; every other clock is the monotonic one
        (ns (if (member a0 '(0 5 8 11)) (realtime-ns) (monotonic-ns))))
    (put-u64 b 0 (floor ns 1000000000))
    (put-u64 b 8 (mod ns 1000000000))
    (user-put-octets space a1 b)))

(define-system-call getrandom (+sys-getrandom+) (space a0 a1 a2)
  "Fill A0 with A1 random bytes."
  (cond ((or (minusp a1) (not (zerop (logandc2 a2 7)))) (- +einval+))
        (t (let ((b (secure-random-octets (min a1 65536))))
             (if (user-write space a0 b) (length b) (- +efault+))))))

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
          ((and d (eq (file-descriptor/kind d) :framebuffer) (not (framebuffer-mapping-valid? offset length)))
           (- +einval+))
          ((and d (eq (file-descriptor/kind d) :file) (= (logand flags +map-type+) +map-shared+)
                (logtest prot +prot-write+))
           (- +enodev+))
          (t (let* ((size (page-up length))
                    (start (if fixed
                               address
                               (prog1 (process/map-next process)
                                 (setf (process/map-next process)
                                       (+ (process/map-next process) (+ size #.djos-constants:+hw-page-bytes+)))))))
               (cond ((or (/= 0 (logand start #.djos-constants:+hw-page-mask+)) (minusp start)
                          (>= (+ start size) +process-user-limit+))
                      (- +einval+))
                     ((and (logtest flags +map-fixed-noreplace+)
                           (overlapping-mapping (process/maps process) start (+ start size)))
                      (- +eexist+))
                     (t (when fixed (sys-munmap process start size))
                        (vma-add process start (+ start size) (linux-protection prot)
                                  (and d (if (eq (file-descriptor/kind d) :framebuffer)
                                               :framebuffer
                                               (or (file-descriptor/file d) (file-descriptor/data d))))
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
