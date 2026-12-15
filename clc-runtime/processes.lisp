;;;; Foreign programs (D85, D86, D87; STRATEGY.md M11 steps 3-6): Linux x86-64 ELF executables, each run by
;;;; one ring-3 thread in an address space of its own.  RUN-PROGRAM maps an ET_EXEC file's PT_LOAD
;;;; segments, builds the initial stack (argc, argv, envp, the auxiliary vector) and waits for the
;;;; program's exit status.  A program's SYSCALL arrives at %SYSCALL (static root slot 15), on the
;;;; program's own thread, whose Lisp object finds its process.
;;;;
;;;; Ring-3 memory is reached only through the kernel's GENERIC-USER-COPY (%USER-COPY-IN/-OUT), page
;;;; by page through the frames' identity addresses, so SMEP and SMAP stay on.  Descriptors are
;;;; files of the mount table (*MOUNTS*) or the volume in memory, read whole when opened and
;;;; written back whole when closed (as CL's file streams do), directories, and the console.
;;;;
;;;; Memory (D86): a process's mappings (VMA) say what each range of ring 3 may hold and how it is
;;;; protected; the image's segments and the top of the stack are mapped at load, everything else
;;;; (anonymous mmap, the brk heap, the rest of the stack) on the first touch, when the page fault
;;;; arrives here from the kernel.  Another exception, or a fault outside a mapping or against its
;;;; protection, ends the process with a signal.  When it has ended, every frame of its address
;;;; space goes back to the pool (%ADDRESS-SPACE-FREE).
;;;;
;;;; Threads and signals (D87): a process has one task (PROCESS-TASK) per ring-3 thread; clone makes
;;;; another in the same address space (%USER-THREAD-CLONE).  A task blocks in Lisp (futex, sleeps,
;;;; epoll, eventfd) on the :WAKE word of its thread block, which wakers, signals and kills change.
;;;; A signal sent to a task sets its :SIGNAL word when it is not blocked; the kernel then hands its
;;;; next return to ring 3 to %SYSCALL (vector slot #x101), which pushes Linux's signal frame on the
;;;; program's stack (or its alternate stack) and enters the handler; rt_sigreturn restores the
;;;; frame.

(in-package "DJOS-SYSTEM")

(defstruct (process (:constructor make-process (space path thread output error-output)) (:copier nil))
  "A ring-3 program's address space and shared resources, tasks, process relationships and termination status."
  space                                 ; the PML4's address
  path                                  ; the program's name, argv[0]
  thread                                ; the THREAD object of its first ring-3 thread
  (tasks '())                           ; its threads (PROCESS-TASK), the first last
  (actions (make-array 65 :initial-element nil)) ; per signal: NIL (default) or (handler flags restorer mask)
  (lock (make-mutex :name "process"))   ; over tasks, signals and futexes
  (memory-lock (make-mutex :name "process memory")) ; over the mappings and the filling of pages
  (futexes (make-hash-table))           ; address -> the tasks waiting there, first first
  (unknown '())                         ; system calls it made that DJOS lacks, reported once each
  output error-output                   ; the streams of descriptors 1 and 2
  (exit-code nil)                       ; its exit status, once it called exit
  (signal nil)                          ; the signal that ended it, if one did
  (released nil)                        ; true once its address space went back to the pool
  (maps '())                            ; its mappings (VMA), unordered
  (pid 0)
  (descriptors (make-array 16 :initial-element nil :adjustable t))
  (cwd "/")                             ; in the program's terms (its root's)
  (root nil)                            ; the directory that is its "/" (D88), or NIL: DJOS's own
  (exe "")                              ; the program's path in its root, for /proc/self/exe
  (umask #o022)                         ; kept for umask; files have no modes to apply it to
  (parent nil)                          ; the process that forked it (D89), or NIL
  (children '())                        ; the children it has not waited for
  (pgid 0) (sid 0)                      ; its process group and session
  (terminal nil)                        ; its controlling terminal, a TTY (D91), or NIL
  (stopped nil)                         ; the stop signal it is stopped by (D92), or NIL
  (report nil)                          ; for its parent's wait4: (:STOPPED . signal), :CONTINUED or NIL
  (cloexec (make-hash-table))           ; fd -> T for the descriptors closed at execve
  (break-start 0) (break 0)             ; brk: the heap's first byte and its end
  (map-next #x100000000000)             ; where the next anonymous mmap goes
  (win32 nil))                          ; a Win32 program's state (win32.lisp, D122), or NIL

(defvar *processes* '() "The ring-3 threads of the running programs: (thread . task).")
(defvar *process-lock* (make-mutex :name "processes")
  "Mutex protecting the thread-to-task registry and allocation of process IDs.")
(defvar *output-lock* (make-mutex :name "program output")
  "Mutex keeping each console or redirected program write together across threads.")
(defvar *next-pid* 2
  "Next process or thread ID to allocate under *PROCESS-LOCK*.")

(defstruct (process-task (:constructor make-task (process thread tid)) (:copier nil))
  "One ring-3 thread of a process, with its Linux TID, signal masks, alternate stack and blocking state."
  process thread tid
  (block 0)                             ; its thread block, once it has one
  (mask 0)                              ; blocked signals: bit N-1 for signal N
  (pending 0)                           ; signals sent and not delivered
  (altstack-sp 0) (altstack-size 0) (altstack-flags 2) ; sigaltstack: SS_DISABLE at first
  (clear-tid 0)                         ; CLONE_CHILD_CLEARTID / set_tid_address
  (futex nil)                           ; the address it waits on in futex
  (woken nil)                           ; true once a FUTEX_WAKE chose it
  (exited nil)                          ; true once it called exit
  (saved-mask nil))                     ; the mask rt_sigsuspend replaced, for the handler's frame (D89)

(defun task-of-thread (thread)
  "Look up THREAD in the process registry, returning its ring-3 task or NIL."
  (call-with-mutex *process-lock* (lambda () (cdr (assoc thread *processes*)))))

(defun process-of-thread (thread)
  "Return the process owning THREAD's registered task, or NIL if it has none."
  (let ((task (task-of-thread thread))) (and task (process-task-process task))))

;;; Linux's numbers

(defmacro constant-case (key &body clauses)
  "CASE whose keys are evaluated: numbers, or names of the constants below.  CASE does not evaluate
its keys, so (CASE N (+SYS-READ+ ...)) would compare N with the symbol +SYS-READ+ and never
match.  The expansion is CASE's own (macros.lisp) with each key as written where CASE quotes it, so
a constant's name compiles to its value and the code is CASE's."
  (let ((k (gensym "KEY")))
    `(let ((,k ,key))
       (cond ,@(mapcar (lambda (clause)
                         (let ((keys (first clause)))
                           (cond ((member keys '(t otherwise)) `(t ,@(or (rest clause) '(nil))))
                                 ((listp keys) `((or ,@(mapcar (lambda (x) `(eql ,k ,x)) keys)) ,@(or (rest clause) '(nil))))
                                 (t `((eql ,k ,keys) ,@(or (rest clause) '(nil)))))))
                       clauses)))))

;; errno: a system call returns its negation
(defconstant +enoent+ 2 "Linux errno: no such file or directory.")
(defconstant +ebadf+ 9 "Linux errno: invalid file descriptor.")
(defconstant +enomem+ 12 "Linux errno: insufficient memory or address space.")
(defconstant +efault+ 14 "Linux errno: inaccessible user address.")
(defconstant +eexist+ 17 "Linux errno: the requested file already exists.")
(defconstant +enotdir+ 20 "Linux errno: a directory was required.")
(defconstant +eisdir+ 21 "Linux errno: the target is a directory.")
(defconstant +einval+ 22 "Linux errno: invalid argument.")
(defconstant +enotty+ 25 "Linux errno: ioctl request inappropriate for this device.")
(defconstant +erange+ 34 "Linux errno: result out of range or destination buffer too small.")
(defconstant +enosys+ 38 "Linux errno: system call not implemented.")
(defconstant +eoverflow+ 75 "Linux errno: the result does not fit the destination type.")
(defconstant +enodev+ 19 "Linux errno: no such device or the file does not support the requested mapping.")
(defconstant +fbioget-vscreeninfo+ #x4600 "Linux ioctl FBIOGET_VSCREENINFO: the variable screen information.")
(defconstant +fbioget-fscreeninfo+ #x4602 "Linux ioctl FBIOGET_FSCREENINFO: the fixed screen information.")
(defconstant +at-fdcwd+ -100 "Directory descriptor sentinel for paths relative to the current working directory.")
(defconstant +eperm+ 1 "Linux errno: operation not permitted.")
(defconstant +esrch+ 3 "Linux errno: no matching process or thread.")
(defconstant +eintr+ 4 "Linux errno: a signal interrupted the call.")
(defconstant +eagain+ 11 "Linux errno: temporarily unavailable; retry the operation.")
(defconstant +etimedout+ 110 "Linux errno: the wait deadline expired.")
(defconstant +espipe+ 29 "Linux errno: attempted to seek on a nonseekable descriptor.")
(defconstant +eio+ 5 "Linux errno: input or output error.")
(defconstant +echild+ 10 "Linux errno: no matching child to wait for.")
(defconstant +epipe+ 32 "Linux errno: write to a pipe with no readers.")
(defconstant +enoexec+ 8 "Linux errno: unrecognized executable format.")
(defconstant +eacces+ 13 "Linux errno: permission denied.")
(defconstant +enotsock+ 88 "Linux errno: socket operation on a descriptor that is not a socket.")
(defconstant +eafnosupport+ 97 "Linux errno: unsupported socket address family.")

;; system call numbers (x86-64), as %SYSCALL-DISPATCH takes them from RAX
(defconstant +sys-read+ 0 "Linux x86-64 syscall number for reading bytes from a descriptor.")
(defconstant +sys-write+ 1 "Linux x86-64 syscall number for writing bytes to a descriptor.")
(defconstant +sys-open+ 2 "Linux x86-64 syscall number for opening a path as a file descriptor.")
(defconstant +sys-close+ 3 "Linux x86-64 syscall number for releasing a descriptor.")
(defconstant +sys-stat+ 4 "Linux x86-64 syscall number for looking up file metadata by path.")
(defconstant +sys-fstat+ 5 "Linux x86-64 syscall number for looking up file metadata by descriptor.")
(defconstant +sys-lstat+ 6 "Linux x86-64 syscall number for requesting metadata without following the final symlink.")
(defconstant +sys-poll+ 7 "Linux x86-64 syscall number for polling descriptors with a timeout in milliseconds.")
(defconstant +sys-lseek+ 8 "Linux x86-64 syscall number for repositioning a file by byte offset.")
(defconstant +sys-mmap+ 9 "Linux x86-64 syscall number for mapping a file or anonymous memory.")
(defconstant +sys-mprotect+ 10 "Linux x86-64 syscall number for changing a memory range's access rights.")
(defconstant +sys-munmap+ 11 "Linux x86-64 syscall number for removing a virtual memory mapping.")
(defconstant +sys-brk+ 12 "Linux x86-64 syscall number for adjusting the end of the process heap.")
(defconstant +sys-rt-sigaction+ 13 "Linux x86-64 syscall number for querying or changing a signal's disposition.")
(defconstant +sys-rt-sigprocmask+ 14 "Linux x86-64 syscall number for querying or changing the thread's signal mask.")
(defconstant +sys-rt-sigreturn+ 15 "Linux x86-64 syscall number for restoring the interrupted context after a handler.")
(defconstant +sys-ioctl+ 16 "Linux x86-64 syscall number for descriptor-specific control requests.")
(defconstant +sys-pread64+ 17 "Linux x86-64 syscall number for reading at a byte offset without moving the file position.")
(defconstant +sys-pwrite64+ 18 "Linux x86-64 syscall number for writing at a byte offset without moving the file position.")
(defconstant +sys-readv+ 19 "Linux x86-64 syscall number for scattering a read across buffers.")
(defconstant +sys-writev+ 20 "Linux x86-64 syscall number for gathering a write from multiple buffers.")
(defconstant +sys-access+ 21 "Linux x86-64 syscall number for checking access to a path.")
(defconstant +sys-pipe+ 22 "Linux x86-64 syscall number for creating a pipe's read and write descriptors.")
(defconstant +sys-sched-yield+ 24 "Linux x86-64 syscall number for voluntarily yielding the CPU.")
(defconstant +sys-madvise+ 28 "Linux x86-64 syscall number for advising how to manage a range of pages.")
(defconstant +sys-dup+ 32 "Linux x86-64 syscall number for duplicating a descriptor into the lowest free slot.")
(defconstant +sys-dup2+ 33 "Linux x86-64 syscall number for duplicating a descriptor into a specified slot.")
(defconstant +sys-nanosleep+ 35 "Linux x86-64 syscall number for sleeping for a relative timespec interval.")
(defconstant +sys-getpid+ 39 "Linux x86-64 syscall number for retrieving the calling process ID.")
(defconstant +sys-sendfile+ 40 "Linux x86-64 syscall number for transferring file bytes directly between descriptors.")
(defconstant +sys-socket+ 41 "Linux x86-64 syscall number for requesting a socket descriptor.")
(defconstant +sys-getsockname+ 51 "Linux x86-64 syscall number for requesting a socket's local address.")
(defconstant +sys-getpeername+ 52 "Linux x86-64 syscall number for requesting a socket's peer address.")
(defconstant +sys-clone+ 56 "Linux x86-64 syscall number for creating a task with selected resources shared.")
(defconstant +sys-fork+ 57 "Linux x86-64 syscall number for creating a child with a copy of the address space.")
(defconstant +sys-vfork+ 58 "Linux x86-64 syscall number for vfork, handled here like fork.")
(defconstant +sys-execve+ 59 "Linux x86-64 syscall number for replacing the process image, arguments and environment.")
(defconstant +sys-exit+ 60 "Linux x86-64 syscall number for ending the calling thread.")
(defconstant +sys-wait4+ 61 "Linux x86-64 syscall number for waiting for a child process to change state.")
(defconstant +sys-kill+ 62 "Linux x86-64 syscall number for sending a signal to a process or process group.")
(defconstant +sys-uname+ 63 "Linux x86-64 syscall number for requesting system and machine identification.")
(defconstant +sys-fcntl+ 72 "Linux x86-64 syscall number for descriptor duplication and flag operations.")
(defconstant +sys-fsync+ 74 "Linux x86-64 syscall number for requesting synchronization of file data and metadata.")
(defconstant +sys-fdatasync+ 75 "Linux x86-64 syscall number for requesting synchronization of file data.")
(defconstant +sys-truncate+ 76 "Linux x86-64 syscall number for setting a file's byte length by path.")
(defconstant +sys-ftruncate+ 77 "Linux x86-64 syscall number for setting a file's byte length by descriptor.")
(defconstant +sys-getcwd+ 79 "Linux x86-64 syscall number for retrieving the working directory path.")
(defconstant +sys-chdir+ 80 "Linux x86-64 syscall number for changing the working directory.")
(defconstant +sys-readlink+ 89 "Linux x86-64 syscall number for reading a symbolic link's target.")
(defconstant +sys-umask+ 95 "Linux x86-64 syscall number for setting the file creation mask.")
(defconstant +sys-gettimeofday+ 96 "Linux x86-64 syscall number for reading wall time in seconds and microseconds.")
(defconstant +sys-getrlimit+ 97 "Linux x86-64 syscall number for querying soft and hard resource limits.")
(defconstant +sys-getuid+ 102 "Linux x86-64 syscall number for querying the real user ID.")
(defconstant +sys-getgid+ 104 "Linux x86-64 syscall number for querying the real group ID.")
(defconstant +sys-geteuid+ 107 "Linux x86-64 syscall number for querying the effective user ID.")
(defconstant +sys-getegid+ 108 "Linux x86-64 syscall number for querying the effective group ID.")
(defconstant +sys-setpgid+ 109 "Linux x86-64 syscall number for changing process group membership.")
(defconstant +sys-getppid+ 110 "Linux x86-64 syscall number for retrieving the parent process ID.")
(defconstant +sys-getpgrp+ 111 "Linux x86-64 syscall number for querying the caller's process group ID.")
(defconstant +sys-setsid+ 112 "Linux x86-64 syscall number for starting a new session and process group.")
(defconstant +sys-getpgid+ 121 "Linux x86-64 syscall number for looking up a process group by PID.")
(defconstant +sys-getsid+ 124 "Linux x86-64 syscall number for looking up a session ID by PID.")
(defconstant +sys-rt-sigsuspend+ 130 "Linux x86-64 syscall number for waiting for a signal with a temporary mask.")
(defconstant +sys-sigaltstack+ 131 "Linux x86-64 syscall number for configuring the thread's alternate signal stack.")
(defconstant +sys-statfs+ 137 "Linux x86-64 syscall number for querying file system statistics by path.")
(defconstant +sys-fstatfs+ 138 "Linux x86-64 syscall number for querying file system statistics by descriptor.")
(defconstant +sys-prctl+ 157 "Linux x86-64 syscall number for process controls such as setting a thread name.")
(defconstant +sys-arch-prctl+ 158 "Linux x86-64 syscall number for architecture controls such as setting the FS base.")
(defconstant +sys-setrlimit+ 160 "Linux x86-64 syscall number for requesting new soft and hard resource limits.")
(defconstant +sys-gettid+ 186 "Linux x86-64 syscall number for retrieving the calling thread ID.")
(defconstant +sys-tkill+ 200 "Linux x86-64 syscall number for sending a signal by thread ID alone.")
(defconstant +sys-time+ 201 "Linux x86-64 syscall number for reading elapsed seconds since the Unix epoch.")
(defconstant +sys-futex+ 202 "Linux x86-64 syscall number for waiting and waking on a user-space word.")
(defconstant +sys-sched-setaffinity+ 203 "Linux x86-64 syscall number for setting CPU affinity; accepted as a no-op.")
(defconstant +sys-sched-getaffinity+ 204 "Linux x86-64 syscall number for querying a thread's allowed CPU mask.")
(defconstant +sys-epoll-create+ 213 "Linux x86-64 syscall number for creating an epoll instance with a size hint.")
(defconstant +sys-getdents64+ 217 "Linux x86-64 syscall number for reading directory entries in linux_dirent64 format.")
(defconstant +sys-set-tid-address+ 218 "Linux x86-64 syscall number for registering a word to clear on thread exit.")
(defconstant +sys-fadvise64+ 221 "Linux x86-64 syscall number for advising access patterns over a file range.")
(defconstant +sys-clock-gettime+ 228 "Linux x86-64 syscall number for reading a clock in seconds and nanoseconds.")
(defconstant +sys-clock-getres+ 229 "Linux x86-64 syscall number for querying a clock's resolution as a timespec.")
(defconstant +sys-clock-nanosleep+ 230 "Linux x86-64 syscall number for sleeping by interval or deadline on a chosen clock.")
(defconstant +sys-exit-group+ 231 "Linux x86-64 syscall number for ending all threads in the process.")
(defconstant +sys-epoll-wait+ 232 "Linux x86-64 syscall number for collecting epoll events with a millisecond timeout.")
(defconstant +sys-epoll-ctl+ 233 "Linux x86-64 syscall number for changing an epoll instance's watched descriptors.")
(defconstant +sys-tgkill+ 234 "Linux x86-64 syscall number for sending a signal by thread group and thread ID.")
(defconstant +sys-openat+ 257 "Linux x86-64 syscall number for opening a path relative to a directory descriptor.")
(defconstant +sys-newfstatat+ 262 "Linux x86-64 syscall number for querying metadata relative to a directory descriptor.")
(defconstant +sys-readlinkat+ 267 "Linux x86-64 syscall number for reading a link relative to a directory descriptor.")
(defconstant +sys-faccessat+ 269 "Linux x86-64 syscall number for checking access relative to a directory descriptor.")
(defconstant +sys-ppoll+ 271 "Linux x86-64 syscall number for polling with a timespec timeout and optional signal mask.")
(defconstant +sys-set-robust-list+ 273 "Linux x86-64 syscall number for robust futex list registration; a no-op here.")
(defconstant +sys-epoll-pwait+ 281 "Linux x86-64 syscall number for an epoll wait with an optional signal mask.")
(defconstant +sys-eventfd+ 284 "Linux x86-64 syscall number for creating a descriptor backed by an event counter.")
(defconstant +sys-eventfd2+ 290 "Linux x86-64 syscall number for creating an event counter descriptor with flags.")
(defconstant +sys-epoll-create1+ 291 "Linux x86-64 syscall number for creating an epoll instance with flags.")
(defconstant +sys-dup3+ 292 "Linux x86-64 syscall number for duplicating a descriptor at a given number with flags.")
(defconstant +sys-pipe2+ 293 "Linux x86-64 syscall number for creating a pipe with descriptor flags.")
(defconstant +sys-prlimit64+ 302 "Linux x86-64 syscall number for querying or setting a process's 64-bit resource limits.")
(defconstant +sys-getrandom+ 318 "Linux x86-64 syscall number for requesting random bytes.")
(defconstant +sys-statx+ 332 "Linux x86-64 syscall number for requesting selected extended file metadata.")
(defconstant +sys-rseq+ 334 "Linux x86-64 syscall number for restartable sequences; returns -ENOSYS here.")
(defconstant +sys-epoll-pwait2+ 441 "Linux x86-64 syscall number for an epoll wait with a timespec timeout and signal mask.")

;; what the kernel hands %SYSCALL, in the frame's vector slot (D85, D86, D87)
(defconstant +process-frame-system-call+ #.djos-constants:+frame-system-call+ "A SYSCALL instruction.")
(defconstant +process-frame-exception+ #.djos-constants:+frame-exception+ "An exception in ring 3; its vector is in the thread block (D86).")
(defconstant +process-frame-signal+ #.djos-constants:+frame-signal+ "A signal to deliver before the thread returns to ring 3 (D87).")
(defconstant +process-frame-sigreturn+ #.djos-constants:+frame-sigreturn+ "Keep the RAX supplied by Lisp for rt_sigreturn or a full-width result.")
(defconstant +process-user-limit+ #.djos-constants:+user-limit+ "The end of ring 3's addresses: the lower half's canonical limit.")

;; open and fcntl
(defconstant +o-accmode+ 3 "Mask selecting the access mode from open flags.")
(defconstant +o-rdwr+ 2 "Access mode granting both reads and writes.")
(defconstant +o-creat+ #o100 "Open flag requesting creation if the file is absent.")
(defconstant +o-excl+ #o200 "With O_CREAT, fail if the path already exists.")
(defconstant +o-trunc+ #o1000 "Open flag requesting truncation to zero bytes.")
(defconstant +o-append+ #o2000 "File status flag directing each write to the current end of the file.")
(defconstant +o-nonblock+ #o4000 "File status flag requesting I/O without waiting for readiness.")
(defconstant +o-directory+ #o200000 "Open flag requiring the target to be a directory.")
(defconstant +o-cloexec+ #o2000000 "Creation flag setting close-on-exec on the new descriptor.")
(defconstant +at-empty-path+ #x1000 "Allow an empty path to refer to the object named by the directory descriptor itself.")
(defconstant +f-dupfd+ 0 "fcntl command to duplicate a descriptor at or above a specified minimum number.")
(defconstant +f-getfd+ 1 "fcntl command to retrieve descriptor flags, including close-on-exec.")
(defconstant +f-setfd+ 2 "fcntl command to set flags on this descriptor alone.")
(defconstant +f-getfl+ 3 "fcntl command to retrieve access mode and file status flags.")
(defconstant +f-setfl+ 4 "fcntl command to change status flags shared by an open file description.")
(defconstant +f-dupfd-cloexec+ 1030 "fcntl command like F_DUPFD but with close-on-exec set on the duplicate.")
(defconstant +fd-cloexec+ 1 "Descriptor flag requesting closure on successful execve.")
(defconstant +seek-set+ 0 "Seek origin: byte zero of the file.")
(defconstant +seek-cur+ 1 "Seek origin: the current byte position.")
(defconstant +seek-end+ 2 "Seek origin: the byte position just past the file's last byte.")
(defconstant +efd-semaphore+ 1 "eventfd flag making a successful read return one and decrement the counter by one.")
(defconstant +epoll-ctl-add+ 1 "epoll_ctl operation to register a descriptor for events.")
(defconstant +epoll-ctl-del+ 2 "epoll_ctl operation to remove a watched descriptor.")
(defconstant +epoll-ctl-mod+ 3 "epoll_ctl operation to replace a watch's event mask and user data.")

;; poll's (and epoll's) event bits
(defconstant +pollin+ 1 "Poll event bit indicating readiness to read.")
(defconstant +pollout+ 4 "Poll event bit indicating readiness to write.")
(defconstant +pollerr+ 8 "Poll event bit indicating an error on the descriptor.")
(defconstant +pollhup+ 16 "Poll event bit indicating hangup, even if unread data remains.")
(defconstant +pollnval+ 32 "Poll event bit indicating an invalid descriptor.")
(defconstant +poll-in-out+ 5 "POLLIN and POLLOUT: a descriptor always ready.")
(defconstant +poll-in-hup+ 17 "POLLIN and POLLHUP: a pipe whose writers are gone.")
(defconstant +poll-always+ 56 "POLLERR, POLLHUP and POLLNVAL: reported whether asked for or not.")
(defconstant +epoll-always+ #x18 "EPOLLERR and EPOLLHUP: reported whether asked for or not.")

;; terminal ioctls (D91)
(defconstant +tcgets+ #x5401 "Terminal ioctl to retrieve termios settings.")
(defconstant +tcsets+ #x5402 "Terminal ioctl to apply termios settings immediately.")
(defconstant +tcsetsw+ #x5403 "Terminal ioctl to apply termios settings after output drains.")
(defconstant +tcsetsf+ #x5404 "Terminal ioctl like TCSETSW that also discards unread input.")
(defconstant +tcsbrk+ #x5409 "Terminal ioctl requesting a break or output drain; a no-op here.")
(defconstant +tcxonc+ #x540A "Terminal ioctl requesting flow control; a no-op here.")
(defconstant +tcflsh+ #x540B "Terminal ioctl requesting that queued input, output or both be discarded.")
(defconstant +tiocsctty+ #x540E "Terminal ioctl requesting a controlling terminal; a no-op here.")
(defconstant +tiocgpgrp+ #x540F "Terminal ioctl to retrieve the foreground process group ID.")
(defconstant +tiocspgrp+ #x5410 "Terminal ioctl to set the foreground process group ID.")
(defconstant +tiocgwinsz+ #x5413 "Terminal ioctl to read the window size in rows and columns.")
(defconstant +tiocswinsz+ #x5414 "Terminal ioctl to set the window size in rows and columns.")
(defconstant +fionread+ #x541B "Terminal ioctl to read the number of input bytes available.")
(defconstant +tiocnotty+ #x5422 "Terminal ioctl requesting detachment from the controlling terminal; a no-op here.")
(defconstant +tcsbrkp+ #x5425 "Terminal ioctl requesting a timed break; a no-op here.")
(defconstant +tiocgsid+ #x5429 "Terminal ioctl to retrieve the controlling session ID.")
;; termios: c_iflag and c_lflag bits, c_cc indexes
(defconstant +inlcr+ #o100 "termios input flag mapping newline to carriage return.")
(defconstant +igncr+ #o200 "termios input flag discarding carriage returns.")
(defconstant +icrnl+ #o400 "termios input flag mapping carriage return to newline unless IGNCR is set.")
(defconstant +isig+ 1 "termios local flag enabling signal generation by terminal control characters.")
(defconstant +icanon+ 2 "termios local flag enabling line editing and line-oriented input.")
(defconstant +echo+ #o10 "termios local flag enabling input echo.")
(defconstant +echonl+ #o100 "termios local flag requesting newline echo even with ECHO off in canonical mode.")
(defconstant +noflsh+ #o200 "termios local flag retaining queued input when a control character generates a signal.")
(defconstant +echoctl+ #o1000 "termios local flag requesting caret notation when echoing control characters.")
(defconstant +vintr+ 0 "termios c_cc index of the interrupt character (SIGINT).")
(defconstant +vquit+ 1 "termios c_cc index of the quit character (SIGQUIT).")
(defconstant +verase+ 2 "termios c_cc index of the character that erases the previous input character.")
(defconstant +vkill+ 3 "termios c_cc index of the character that discards the current input line.")
(defconstant +veof+ 4 "termios c_cc index of the end-of-file character in canonical mode.")
(defconstant +vsusp+ 10 "termios c_cc index of the suspend character (SIGTSTP).")
(defconstant +veol+ 11 "termios c_cc index of an additional canonical line delimiter.")
(defconstant +vwerase+ 14 "termios c_cc index of the character that erases the previous word.")
(defconstant +veol2+ 16 "termios c_cc index of the second additional canonical line delimiter.")

;; memory
(defconstant +prot-write+ 2 "Memory protection bit requesting write access.")
(defconstant +map-shared+ 1 "mmap type requesting shared updates; writable shared file mappings are unsupported.")
(defconstant +map-type+ 3 "Mask selecting the low two sharing-mode bits from mmap flags.")
(defconstant +map-anonymous+ #x20 "mmap flag requesting zero-filled storage rather than a file mapping.")
(defconstant +map-fixed-noreplace+ #x100000 "mmap flag requiring the specified address without replacing existing mappings.")
(defconstant +map-fixed-any+ #x100010 "MAP_FIXED or MAP_FIXED_NOREPLACE.")

;; processes, threads and futexes
(defconstant +clone-vm+ #x100 "clone flag requesting that the child share the caller's address space.")
(defconstant +clone-thread+ #x10000 "clone flag placing the new task in the caller's thread group.")
(defconstant +clone-settls+ #x80000 "clone flag supplying the child's FS base for thread-local storage.")
(defconstant +clone-parent-settid+ #x100000 "clone flag requesting the new TID be written to the parent's TID word.")
(defconstant +clone-child-cleartid+ #x200000 "clone flag requesting a TID word clear and futex wake on child exit.")
(defconstant +clone-child-settid+ #x1000000 "clone flag requesting the new TID be written to the child's TID word.")
(defconstant +wnohang+ 1 "wait4 flag requesting an immediate return if no child status is ready.")
(defconstant +wuntraced+ 2 "wait4 flag requesting reports of stopped children.")
(defconstant +wcontinued+ 8 "wait4 flag requesting reports of children resumed by SIGCONT.")
(defconstant +futex-wait+ 0 "Futex operation to block if the word still holds the expected value.")
(defconstant +futex-wake+ 1 "Futex operation to wake up to the requested number of waiters.")
(defconstant +futex-requeue+ 3 "Futex operation to wake some waiters and move others to a second queue.")
(defconstant +futex-cmp-requeue+ 4 "Futex requeue operation conditional on the source word matching an expected value.")
(defconstant +futex-wait-bitset+ 9 "Futex wait with an optional absolute deadline; DJOS ignores the selection mask.")
(defconstant +futex-wake-bitset+ 10 "Masked futex wake; DJOS treats this as FUTEX_WAKE without filtering waiters.")
(defconstant +futex-command+ 127 "The bits of a futex op that name the operation.")
(defconstant +futex-clock-realtime+ 256 "Futex flag selecting the real-time clock rather than the monotonic clock.")
(defconstant +arch-set-fs+ #x1002 "arch_prctl operation to set the calling thread's FS base address.")
(defconstant +arch-get-fs+ #x1003 "arch_prctl operation to store the calling thread's FS base at a user address.")
(defconstant +pr-set-name+ 15 "prctl operation requesting a new name for the calling thread.")
(defconstant +rlimit-stack+ 3 "Resource limit selector for maximum stack size in bytes.")
(defconstant +rlimit-nofile+ 7 "Resource limit selector for one past the largest available file descriptor number.")
(defconstant +timer-abstime+ 1 "clock_nanosleep flag interpreting the timespec as an absolute deadline.")

;; signals
(defconstant +sigint+ 2 "Linux signal number for a terminal interrupt.")
(defconstant +sigquit+ 3 "Linux signal number for a terminal quit request.")
(defconstant +sigill+ 4 "Linux signal number for an illegal instruction.")
(defconstant +sigtrap+ 5 "Linux signal number for a breakpoint or trace trap.")
(defconstant +sigbus+ 7 "Linux signal number for a bus error such as an alignment fault.")
(defconstant +sigfpe+ 8 "Linux signal number for arithmetic exceptions, including integer division faults.")
(defconstant +sigkill+ 9 "Linux signal number for unconditional process termination.")
(defconstant +sigsegv+ 11 "Linux signal number for an invalid memory reference.")
(defconstant +sigpipe+ 13 "Linux signal number for writing to a pipe with no readers.")
(defconstant +sigchld+ 17 "Linux signal number notifying a parent of a child status change.")
(defconstant +sigcont+ 18 "Linux signal number for resuming a stopped process.")
(defconstant +sigstop+ 19 "Linux signal number for an unconditional process stop.")
(defconstant +sigtstp+ 20 "Linux signal number for a terminal suspend request.")
(defconstant +sigttin+ 21 "Linux signal number for a background job attempting terminal input.")
(defconstant +sigttou+ 22 "Linux signal number for a background job attempting restricted terminal output.")
(defconstant +sig-block+ 0 "rt_sigprocmask operation to add signals to the blocked set.")
(defconstant +sig-unblock+ 1 "rt_sigprocmask operation to remove signals from the blocked set.")
(defconstant +sig-setmask+ 2 "rt_sigprocmask operation to replace the blocked set.")
(defconstant +sig-dfl+ 0 "An action's handler: the default.") (defconstant +sig-ign+ 1 "An action's handler: ignored.")
(defconstant +sa-nocldstop+ 1 "Signal action flag suppressing SIGCHLD notifications for child stops and resumes.")
(defconstant +sa-onstack+ #x08000000 "Signal action flag requesting delivery on the alternate stack if enabled.")
(defconstant +sa-nodefer+ #x40000000 "Signal action flag preventing automatic blocking of the signal during its handler.")
(defconstant +sa-resethand+ #x80000000 "Signal action flag restoring the default disposition on handler entry.")
(defconstant +ss-onstack+ 1 "sigaltstack status bit indicating execution on the alternate signal stack.")
(defconstant +ss-disable+ 2 "sigaltstack flag disabling the alternate signal stack.")
(defconstant +segv-maperr+ 1 "SIGSEGV si_code for an address outside any mapping.")
(defconstant +segv-accerr+ 2 "SIGSEGV si_code for access denied by a mapping's protection.")
(defconstant +si-kernel+ #x80 "siginfo si_code identifying a kernel-generated signal.")
(defconstant +si-tkill+ -6 "Signed siginfo si_code identifying a thread-directed signal from tkill or tgkill.")

;; ELF
(defconstant +elf-magic+ #x464C457F "The bytes #x7F, E, L, F: the file's first word, little-endian.")
(defconstant +elfclass64+ 2 "ELF identification class for the 64-bit file format.")
(defconstant +elfdata2lsb+ 1 "ELF data encoding for little-endian fields.")
(defconstant +et-dyn+ 3 "ELF file type for shared objects and position-independent executables.")
(defconstant +em-x86-64+ #x3E "ELF machine identifier for x86-64.")
(defconstant +pt-load+ 1 "ELF program header type for a segment to map into the process.")
(defconstant +pt-interp+ 3 "ELF program header type specifying the interpreter pathname.")
(defconstant +pt-phdr+ 6 "ELF program header type locating the program header table in memory.")
(defconstant +pt-gnu-stack+ #x6474E551 "ELF program header type whose flags specify whether the stack is executable.")
(defconstant +pf-x+ 1 "ELF segment permission bit for execution.")
(defconstant +pf-w+ 2 "ELF segment permission bit for writing.")
(defconstant +pf-r+ 4 "ELF segment permission bit for reading.")
;; the auxiliary vector's types
(defconstant +at-null+ 0 "Tag terminating the ELF auxiliary vector on the initial stack.")
(defconstant +at-phdr+ 3 "Auxiliary vector tag for the address of the executable's program header table.")
(defconstant +at-phent+ 4 "Auxiliary vector tag for the size in bytes of one program header.")
(defconstant +at-phnum+ 5 "Auxiliary vector tag for the number of program headers.")
(defconstant +at-pagesz+ 6 "Auxiliary vector tag for the hardware page size in bytes.")
(defconstant +at-base+ 7 "Auxiliary vector tag for the interpreter's load base, or zero without an interpreter.")
(defconstant +at-flags+ 8 "Auxiliary vector tag for execution flags, supplied as zero.")
(defconstant +at-entry+ 9 "Auxiliary vector tag for the executable's entry address, distinct from the interpreter's.")
(defconstant +at-uid+ 11 "Auxiliary vector tag for the real user ID.")
(defconstant +at-euid+ 12 "Auxiliary vector tag for the effective user ID.")
(defconstant +at-gid+ 13 "Auxiliary vector tag for the real group ID.")
(defconstant +at-egid+ 14 "Auxiliary vector tag for the effective group ID.")
(defconstant +at-platform+ 15 "Auxiliary vector tag for the address of the platform name string.")
(defconstant +at-hwcap+ 16 "Auxiliary vector tag for CPU feature bits from CPUID leaf 1, EDX.")
(defconstant +at-clktck+ 17 "Auxiliary vector tag for the number of process accounting clock ticks per second.")
(defconstant +at-secure+ 23 "Auxiliary vector tag for the secure execution indicator, supplied as zero.")
(defconstant +at-random+ 25 "Auxiliary vector tag for the address of 16 random bytes on the initial stack.")
(defconstant +at-execfn+ 31 "Auxiliary vector tag for the address of the executable pathname string.")

;; file systems
(defconstant +statx-basic-stats+ #x7FF "statx mask covering the basic stat fields, excluding birth time.")
(defconstant +msdos-super-magic+ #x4D44 "Linux FAT file system type reported in statfs's f_type field.")

;;; Ring-3 memory

(defvar *demand-process* nil
  "The process whose system call runs (bound by %SYSCALL): a copy that meets a page of its mappings
not yet filled fills it, as the program's own touch would (D86).")

(defun user-fill (address count write)
  "Fills the pages of *DEMAND-PROCESS*'s mappings in [ADDRESS, ADDRESS + COUNT) that are not there
yet, where the mapping allows the access (WRITE or read); true when it filled any."
  (let ((process *demand-process*) (filled nil))
    (when process
      (call-with-mutex (process-memory-lock process) (lambda ()
      (do ((page (logandc2 address #.djos-constants:+hw-page-mask+) (+ page #.djos-constants:+hw-page-bytes+)))
          ((>= page (+ address count)))
        (let* ((v (vma-at process page)) (protection (if v (vma-protection v) 0)))
          (unless (if write (logbitp 1 protection) (/= protection 0)) (return))
          (cond ((eql 0 (%user-query (process-space process) page))
                 (unless (fill-page (process-space process) v page) (return))
                 (setq filled t))
                ;; a page shared since a fork gets a frame of its own (D89)
                ((and write (eql 1 (%user-unshare (process-space process) page)))
                 (setq filled t))))))))
    filled))

(defun user-read (space address count)
  "COUNT bytes of SPACE's ring-3 memory from ADDRESS, an octet vector, or NIL when a page of them is
not mapped."
  (let ((bytes (make-array count :element-type '(unsigned-byte 8))))
    (flet ((copy () (= (%user-copy-in (%octet-data bytes) space address count) count)))
      (and (or (= count 0) (copy) (and (user-fill address count nil) (copy)))
           bytes))))

(defun user-write (space address bytes &key (start 0) (end (length bytes)))
  "Writes BYTES from START to END into SPACE's ring-3 memory at ADDRESS; NIL when a page is not
mapped, else T."
  (let* ((count (- end start))
         (data (or (and (= start 0) (%octet-data bytes))
                   (let ((copy (make-array count :element-type '(unsigned-byte 8))))
                     (replace copy bytes :start2 start :end2 end)
                     (%octet-data copy)))))
    ;; the kernel copies from the octet vector's start: an array's data begins at its index 0
    (flet ((copy () (= (%user-copy-out data space address count) count)))
      (or (= count 0) (copy) (and (user-fill address count t) (copy))))))

(defun user-write-u64 (space address value)
  "Write the low 64 bits of VALUE at ADDRESS in SPACE, returning NIL if the copy fails."
  (let ((b (make-array 8 :element-type '(unsigned-byte 8))))
    (put-u64 b 0 (ldb (byte 64 0) value))
    (user-write space address b)))

(defun user-u64 (space address)
  "The unsigned 64-bit word at ADDRESS in ring 3, or NIL."
  (let ((b (user-read space address 8)))
    (and b (u64 b 0))))

(defun user-u32 (space address)
  "Read an unsigned 32-bit word at ADDRESS in SPACE, or return NIL if the copy fails."
  (let ((b (user-read space address 4)))
    (and b (little-endian-u32 b 0))))

(defun user-write-u32 (space address value)
  "Store a 32-bit word at ADDRESS in SPACE and return whether the copy succeeded."
  (let ((b (make-array 4 :element-type '(unsigned-byte 8))))
    (put-u32 b 0 value)
    (user-write space address b)))

(defun user-string (space address &optional (limit 4096))
  "The NUL-terminated string at ADDRESS in ring 3 (bytes as Latin-1 characters), or NIL when it is
not mapped or a chunk ends beyond LIMIT without finding a terminator."
  (let ((out (make-string-output-stream)) (a address))
    (do () (nil)
      (let* ((n (min (- #.djos-constants:+hw-page-bytes+ (logand a #.djos-constants:+hw-page-mask+)) 256))
             (b (user-read space a n)))
        (unless b (return nil))
        (let ((nul (position 0 b)))
          (dotimes (i (or nul n)) (write-char (code-char (aref b i)) out))
          (when nul (return (get-output-stream-string out))))
        (setq a (+ a n))
        (when (> (- a address) limit) (return nil))))))

;;; Loading

(defun map-user-range (space start end)
  "Maps zeroed pages for ring 3 over [START, END) where none is mapped; NIL when memory runs out."
  (do ((page (logandc2 start #.djos-constants:+hw-page-mask+) (+ page #.djos-constants:+hw-page-bytes+)))
      ((>= page end) t)
    (when (= 0 (%user-map space page)) (return nil))))

;;; Mappings (D86)

(defstruct (vma (:constructor make-vma (start end protection &optional source (offset 0))) (:copier nil))
  "A page-aligned virtual address interval [START, END) with common access rights. Pages draw
from SOURCE starting at byte OFFSET, or start zero-filled when SOURCE is NIL."
  start end                             ; page-aligned: [start, end)
  protection                            ; bit 0 read, 1 write, 2 execute; 0 none
  source                                ; a file mapping's (D88): its OPEN-FILE-STATE (D90) or an octet
                                        ; vector of its bytes; NIL: zeros
  offset)                               ; the file offset of START in SOURCE

(defun page-up (n)
  "Round N up to a multiple of the hardware page size."
  (* #.djos-constants:+hw-page-bytes+ (ceiling n #.djos-constants:+hw-page-bytes+)))

(defun vma-at (process address)
  "Return the mapping in PROCESS containing ADDRESS, or NIL for a gap."
  (find-if (lambda (v) (and (<= (vma-start v) address) (< address (vma-end v)))) (process-maps process)))

(defun vma-remove (process start end)
  "Takes [START, END) out of PROCESS's mappings, splitting those that straddle it."
  (let ((kept '()))
    (dolist (v (process-maps process))
      (let ((a (vma-start v)) (b (vma-end v)))
        (if (or (<= b start) (<= end a))
            (push v kept)
            (progn (when (< a start) (push (vma-piece v a start (vma-protection v)) kept))
                   (when (< end b) (push (vma-piece v end b (vma-protection v)) kept))))))
    (setf (process-maps process) kept)))

(defun vma-piece (v start end protection)
  "The part [START, END) of the mapping V with PROTECTION, its source kept and offset adjusted for START (D88)."
  (make-vma start end protection (vma-source v) (+ (vma-offset v) (- start (vma-start v)))))

(defun vma-add (process start end protection &optional source (offset 0))
  "Replace the mapping records over [START, END) with one using PROTECTION and the given SOURCE and
OFFSET, without touching page tables."
  (vma-remove process start end)
  (push (make-vma start end protection source offset) (process-maps process)))

(defun fill-page (space v page)
  "Maps a page of ring 3 at PAGE for the mapping V: zeros, or its file's bytes there (zeros past
the file's end, D88), then V's protection.  NIL when memory runs out.  The caller holds the
process's memory lock.  A page with bytes is filled before it is mapped, so another thread never
reads it half filled; a page of an open file is shared through the page cache (D93)."
  (let ((source (vma-source v)))
    (cond ((eq source :framebuffer) (fill-framebuffer-page space v page))
          ((null source)
           (and (not (eql 0 (%user-map space page))) (protect-filled space v page)))
          ((open-file-state-p source) (fill-shared-page space v page source))
          (t (let* ((from (+ (vma-offset v) (- page (vma-start v))))
                    (frame (filled-frame (octet-subseq source (min from (length source))
                                                         (min (length source) (+ from #.djos-constants:+hw-page-bytes+)))
                                          nil)))
               (install-frame space v page frame))))))

(defun fill-framebuffer-page (space v page)
  "Maps the framebuffer's physical page for PAGE of the /dev/fb0 mapping V, then V's protection (D133);
NIL when there is no framebuffer or the tables cannot be made.  The caller holds the process's memory lock."
  (let ((fb (framebuffer)))
    (and fb
         (not (eql 0 (%user-map-device space page
                                       (+ (framebuffer-address fb) (vma-offset v) (- page (vma-start v))))))
         (protect-filled space v page))))

(defun framebuffer-mapping-valid? (offset length)
  "True when there is a framebuffer, page aligned, and [OFFSET, OFFSET + LENGTH) lies within its pages."
  (let ((fb (framebuffer)))
    (and fb
         (zerop (logand (framebuffer-address fb) #.djos-constants:+hw-page-mask+))
         (<= 0 offset)
         (<= (+ offset length) (page-up (* (framebuffer-height fb) (framebuffer-pitch fb)))))))

;;; Shared file pages (D93)

(defvar *fill-space* nil
  "An address space no thread runs in, where a page is filled before a process maps its frame.")
(defvar *fill-lock* (make-mutex :name "page fill")
  "Mutex serializing use of the scratch address space while filling frames.")
(defconstant +fill-page+ #x1000 "Where *FILL-SPACE* holds the page being filled.")

(defun filled-frame (bytes keep)
  "A frame of the pool holding BYTES (an octet vector of at most 4096) then zeros, filled in
*FILL-SPACE*, with one count for a caller to map it by (INSTALL-FRAME) and, with KEEP, one more
(the page cache's); NIL when memory runs out."
  (call-with-mutex
   *fill-lock*
   (lambda ()
     (unless *fill-space*
       (let ((space (address-space-create)))
         (unless (eql space 0) (setq *fill-space* space))))
     (let ((frame (and *fill-space* (%user-map *fill-space* +fill-page+))))
       (when (and frame (not (eql frame 0)))
         (when (> (length bytes) 0)
           (%user-copy-out (%octet-data bytes) *fill-space* +fill-page+ (length bytes)))
         (%frame-retain frame)                ; the mapping's
         (when keep (%frame-retain frame))    ; the cache's
         (%user-unmap *fill-space* +fill-page+ 1)
         frame)))))

(defun install-frame (space v page frame)
  "Maps FRAME, which FILLED-FRAME counted for it, at PAGE, then V's protection; NIL when it could
not (FRAME's count goes back)."
  (cond ((null frame) nil)
        ((eql 0 (%user-map-frame space page frame)) (%frame-release frame) nil)
        (t (%frame-release frame)             ; %USER-MAP-FRAME counted the mapping
           (protect-filled space v page))))

(defun page-cache-frames ()
  "The frames the page cache keeps: its pages, and *FILL-SPACE*'s PML4 and three tables, once made
(one page at +FILL-PAGE+ needs one table at each level).  Tests that expect the frame pool to end
where it began leave these aside."
  (+ *page-cache-count* (if *fill-space* 4 0)))

(defconstant +page-cache-limit+ 16384 "The frames the page cache holds at most: 64 MiB.")
(defvar *page-cache* nil "File key -> a hash table of page offset -> frame; NIL until first used.")
(defvar *page-cache-count* 0 "The frames *PAGE-CACHE* holds.")
(defvar *page-cache-hits* 0 "The pages filled from the cache.")
(defvar *page-cache-generation* 0 "Moved by every change of a file: a fill that began before does not add.")
(defvar *page-cache-lock* (make-mutex :name "page cache")
  "Mutex protecting cached frame references, cache counters and the file change generation.")

(defun page-cache-lookup (key offset)
  "The cached frame of file KEY's page at OFFSET, or NIL; and the cache's generation."
  (call-with-mutex *page-cache-lock*
                   (lambda ()
                     (let ((pages (and *page-cache* (gethash key *page-cache*))))
                       (values (and pages (gethash offset pages)) *page-cache-generation*)))))

(defun page-cache-add (key offset frame generation)
  "Records FRAME, of which the cache now holds a count, as file KEY's page at OFFSET, unless the
file changed since GENERATION or the page is there already: then the count goes back."
  (let ((keep nil) (release '()))
    (call-with-mutex
     *page-cache-lock*
     (lambda ()
       (unless *page-cache* (setq *page-cache* (make-hash-table :test 'equal)))
       (when (>= *page-cache-count* +page-cache-limit+)
         ;; full: let go of everything (mapped frames stay, by their own counts)
         (maphash (lambda (k pages) (declare (ignore k))
                    (maphash (lambda (o f) (declare (ignore o)) (push f release)) pages))
                  *page-cache*)
         (clrhash *page-cache*)
         (setq *page-cache-count* 0))
       (when (= generation *page-cache-generation*)
         (let ((pages (or (gethash key *page-cache*)
                          (setf (gethash key *page-cache*) (make-hash-table)))))
           (unless (gethash offset pages)
             (setf (gethash offset pages) frame)
             (incf *page-cache-count*)
             (setq keep t))))))
    (unless keep (push frame release))
    (dolist (f release) (%frame-release f))))

(defun page-cache-forget (key)
  "File KEY is about to change: the cache lets go of its pages."
  (let ((release '()))
    (call-with-mutex
     *page-cache-lock*
     (lambda ()
       (setq *page-cache-generation* (+ *page-cache-generation* 1))
       (let ((pages (and *page-cache* (gethash key *page-cache*))))
         (when pages
           (maphash (lambda (o f) (declare (ignore o)) (push f release)) pages)
           (decf *page-cache-count* (hash-table-count pages))
           (remhash key *page-cache*)))))
    (dolist (f release) (%frame-release f))))

(pushnew 'page-cache-forget *file-change-hooks*)

(defun fill-shared-page (space v page source)
  "FILL-PAGE for a page of the open file SOURCE: its cached frame, else a frame filled with the
file's bytes there, which the cache then keeps too; mapped read-only and copy-on-write."
  (let* ((key (open-file-state-path source))
         (offset (+ (vma-offset v) (- page (vma-start v)))))
    (multiple-value-bind (frame generation) (page-cache-lookup key offset)
      (if (and frame (not (eql 0 (%user-map-frame space page frame))))
          (progn (incf *page-cache-hits*) (protect-filled space v page))
          (let ((filled (filled-frame (or (if (> (open-file-state-refs source) 0)
                                               (open-file-read source offset #.djos-constants:+hw-page-bytes+)
                                               (file-read-range key offset #.djos-constants:+hw-page-bytes+))
                                           (make-array 0 :element-type '(unsigned-byte 8)))
                                       t)))
            (when filled (page-cache-add key offset filled generation))
            (install-frame space v page filled))))))

(defun protect-filled (space v page)
  "Apply V's permissions to the newly filled PAGE in SPACE unless unrestricted, then return T."
  (unless (= (vma-protection v) 7)
    (protect-pages space page (+ page #.djos-constants:+hw-page-bytes+) (vma-protection v)))
  t)

(defun protect-pages (space start end protection)
  "Set PROTECTION on mapped pages in the page-aligned range [START, END) of SPACE."
  (when (< start end)
    (%user-protect space start (floor (- end start) #.djos-constants:+hw-page-bytes+) protection)))

(defconstant +program-base+ #x555555554000 "Where an ET_DYN program's lowest page goes (D88).")
(defconstant +interpreter-base+ #x7FFFF7000000 "Where a program's interpreter's lowest page goes (D88).")

(defun elf-load (space bytes &optional (base +program-base+) key)
  "Maps the PT_LOAD segments of the ELF executable BYTES into SPACE: an ET_EXEC file where it says,
an ET_DYN file with its lowest page at BASE (D88).  Returns its entry point, the ring-3 address of
its program headers (0 when no segment holds them), their number, the end of the highest segment,
the mappings made, the path its PT_INTERP names (or NIL), whether PT_GNU_STACK asks for an
executable stack, and the bias added to its addresses.  With KEY, the file's real path, a page that
lies wholly in one segment's file bytes is not written now: its mapping's source is the file, and
it is filled on first touch through the page cache (D93)."
  (unless (and (>= (length bytes) 64) (= (little-endian-u32 bytes 0) +elf-magic+)
               (= (aref bytes 4) +elfclass64+) (= (aref bytes 5) +elfdata2lsb+))
    (error "Not a 64-bit little-endian ELF file."))
  (unless (= (u16 bytes 18) +em-x86-64+)
    (error "Not an x86-64 ELF file."))
  (unless (member (u16 bytes 16) '(2 3))
    (error "Not an executable: neither ET_EXEC nor ET_DYN."))
  (let* ((dynamic (= (u16 bytes 16) +et-dyn+))
         (phoff (u64 bytes 32)) (phentsize (u16 bytes 54)) (phnum (u16 bytes 56))
         (headers '()) (low nil) (phdr nil) (top 0) (interp nil) (exec-stack t)
         (pages (make-hash-table)))      ; page -> the union of its segments' protections
    (when (> (+ phoff (* phnum phentsize)) (length bytes))
      (error "The program headers lie outside the file."))
    (dotimes (i phnum)
      (let ((h (+ phoff (* i phentsize))))
        (push (list (little-endian-u32 bytes h) (little-endian-u32 bytes (+ h 4)) (u64 bytes (+ h 8)) (u64 bytes (+ h 16))
                    (u64 bytes (+ h 32)) (u64 bytes (+ h 40)))
              headers)))
    (setq headers (nreverse headers))
    (dolist (h headers)
      (destructuring-bind (type flags offset vaddr filesz memsz) h
        (constant-case type
          (+pt-load+ (setq low (min (or low vaddr) (logandc2 vaddr #.djos-constants:+hw-page-mask+))))
          (+pt-interp+
           (when (> (+ offset filesz) (length bytes))
             (error "The program's interpreter lies outside the file."))
           (setq interp (map 'string #'code-char
                             (subseq bytes offset (or (position 0 bytes :start offset :end (+ offset filesz))
                                                      (+ offset filesz))))))
          (+pt-gnu-stack+ (setq exec-stack (logtest flags +pf-x+))))
        (when (= type +pt-phdr+) (setq phdr vaddr))
        (when (and (= type +pt-load+) (null phdr) (<= offset phoff) (< phoff (+ offset filesz)))
          (setq phdr (+ vaddr (- phoff offset))))
        (when (> memsz (* 1024 1024 1024 64)) (error "A segment of the program is too large."))))
    (unless low (error "The program has no segment to load."))
    (let ((bias (if dynamic (- base low) 0))
          (segments (make-hash-table))  ; page -> how many segments it is in
          (lazy (make-hash-table))      ; page -> its file offset, for a page filled on first touch
          (source (and key (make-open-file key (length bytes)))))
      (dolist (h headers)
        (destructuring-bind (type flags offset vaddr filesz memsz) h
          (when (= type +pt-load+)
            (let ((vaddr (+ vaddr bias)))
              (when (or (> (+ offset filesz) (length bytes)) (> filesz memsz)
                        (>= (+ vaddr memsz) +process-user-limit+))
                (error "A segment of the program is malformed."))
              (setq top (max top (+ vaddr memsz)))
              ;; p_flags as a mapping's protection bits: read 1, write 2, execute 4
              (let ((protection (logior (if (logtest flags +pf-r+) 1 0) (if (logtest flags +pf-w+) 2 0)
                                        (if (logtest flags +pf-x+) 4 0))))
                (do ((page (logandc2 vaddr #.djos-constants:+hw-page-mask+) (+ page #.djos-constants:+hw-page-bytes+)))
                    ((>= page (+ vaddr memsz)))
                  (setf (gethash page pages) (logior protection (gethash page pages 0)))
                  (setf (gethash page segments) (1+ (gethash page segments 0)))
                  (when (and source (= (logand (- offset vaddr) #.djos-constants:+hw-page-mask+) 0)
                             (<= vaddr page) (<= (+ page #.djos-constants:+hw-page-bytes+) (+ vaddr filesz)))
                    (setf (gethash page lazy) (+ offset (- page vaddr))))))))))
      (maphash (lambda (page n) (when (> n 1) (remhash page lazy))) segments)
      ;; the other pages now: zeroed, so the part beyond the file's bytes (.bss) reads 0
      (dolist (h headers)
        (destructuring-bind (type flags offset vaddr filesz memsz) h
          (declare (ignore flags))
          (when (= type +pt-load+)
            (let ((vaddr (+ vaddr bias)))
              (do ((page (logandc2 vaddr #.djos-constants:+hw-page-mask+) (+ page #.djos-constants:+hw-page-bytes+)))
                  ((>= page (+ vaddr memsz)))
                (unless (gethash page lazy)
                  (when (and (eql 0 (%user-query space page)) (eql 0 (%user-map space page)))
                    (error "No memory left for the program."))
                  (let ((from (max vaddr page)) (to (min (+ vaddr filesz) (+ page #.djos-constants:+hw-page-bytes+))))
                    (when (and (< from to)
                               (not (user-write space from bytes :start (+ offset (- from vaddr))
                                                                  :end (+ offset (- to vaddr)))))
                      (error "A segment of the program cannot be written.")))))))))
      ;; the protections once every segment is written; one mapping per page
      (let ((maps '()))
        (maphash (lambda (page protection)
                   (let ((at (gethash page lazy)))
                     (if at
                         (push (make-vma page (+ page #.djos-constants:+hw-page-bytes+) protection source at) maps)
                         (progn
                           (unless (= protection 7) (protect-pages space page (+ page #.djos-constants:+hw-page-bytes+) protection))
                           (push (make-vma page (+ page #.djos-constants:+hw-page-bytes+) protection) maps)))))
                 pages)
        (values (+ (u64 bytes 24) bias) (if phdr (+ phdr bias) 0) phnum top maps interp exec-stack bias)))))

(defconstant +stack-top+ #x7FFFFFFFF000 "The top of a program's stack (ring 3).")
(defconstant +stack-bytes+ (* 8 1024 1024) "The size of a program's stack mapping (RLIMIT_STACK's usual).")

(defun initial-stack (space arguments environment auxiliary execfn)
  "Maps the stack of SPACE and writes the System V initial stack: argc, the argv and envp pointers
(each list ends in 0), the auxiliary vector (AUXILIARY, a list of type and value, then AT_RANDOM,
AT_PLATFORM and AT_EXECFN, the string EXECFN), and above them the strings and 16 random bytes.
Returns the stack pointer, 16-byte aligned."
  ;; the pages the initial stack takes are mapped now, the rest of the stack on first touch
  (let ((bytes (+ 4096 (reduce #'+ (mapcar (lambda (s) (+ 9 (length s))) (append arguments environment))))))
    (unless (map-user-range space (- +stack-top+ (page-up (* 2 bytes))) +stack-top+)
      (error "No memory left for the program's stack.")))
  (let ((top +stack-top+))
    (flet ((put-string (string)
             (let ((b (make-array (1+ (length string)) :element-type '(unsigned-byte 8) :initial-element 0)))
               (dotimes (k (length string)) (setf (aref b k) (logand (char-code (char string k)) 255)))
               (setq top (- top (length b)))
               (user-write space top b)
               top)))
      (let* ((execfn (put-string execfn))
             (argv (mapcar #'put-string arguments))
             (envp (mapcar #'put-string environment))
             (platform (put-string "x86_64"))
             (random (let ((b (make-array 16 :element-type '(unsigned-byte 8))))
                       (dotimes (k 16) (setf (aref b k) (random 256)))
                       (setq top (logandc2 (- top 16) 15))
                       (user-write space top b)
                       top))
             ;; then AT_RANDOM AT_PLATFORM AT_EXECFN AT_NULL
             (items (append (list (length argv)) argv (list 0) envp (list 0)
                            auxiliary (list +at-random+ random +at-platform+ platform +at-execfn+ execfn +at-null+ 0)))
             (rsp (logandc2 (- top (* 8 (length items))) 15))
             (block (make-array (* 8 (length items)) :element-type '(unsigned-byte 8))))
        (let ((i 0))
          (dolist (item items) (put-u64 block (* 8 i) item) (incf i)))
        (user-write space rsp block)
        rsp))))

;;; Paths and files

(defun normalize-path (path cwd)
  "PATH (absolute, or relative to the directory CWD) without . and .. and repeated slashes, as
\"/a/b\"; the root is \"/\"."
  (let ((parts '()))
    (dolist (part (split-string (if (and (> (length path) 0) (char= (char path 0) #\/))
                                     path
                                     (concatenate 'string cwd "/" path))
                                 #\/))
      (cond ((or (string= part "") (string= part ".")))
            ((string= part "..") (pop parts))
            (t (push part parts))))
    (if parts (format nil "~{/~A~}" (reverse parts)) "/")))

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
           (file-octets path mount)))))

(defun path-directory-p (path)
  "Return true for the root, a mount point or an existing directory at normalized PATH."
  (let ((key (directory-key path)))
    (or (string= key "/")
        (and (find key *mounts* :key #'car :test #'string=) t)
        (and (directory-exists-p key) t))))

(defun path-date (path)
  "Look up PATH's timestamp on its mount or in memory, returning zero if unavailable."
  (let ((mount (mount-of path)))
    (or (ignore-errors (if mount (mount-call mount :date path) (cdr (gethash path *files*))))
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

;;; Devices and /proc/self (D89), in the program's terms: opened or stated before its root is looked at

(defun string-prefix-p (prefix string)
  "Test whether STRING begins with PREFIX, comparing characters case-sensitively."
  (and (>= (length string) (length prefix)) (string= prefix string :end2 (length prefix))))

(defun fd-path-number (view)
  "N for /dev/fd/N and /proc/self/fd/N, else NIL."
  (let ((prefix (cond ((string-prefix-p "/dev/fd/" view) "/dev/fd/") ((string-prefix-p "/proc/self/fd/" view) "/proc/self/fd/"))))
    (and prefix (> (length view) (length prefix))
         (every #'digit-char-p (subseq view (length prefix)))
         (parse-integer view :start (length prefix)))))

(defun maps-text (process)
  "/proc/self/maps: a line per mapping, in address order."
  (with-output-to-string (out)
    (dolist (v (sort (copy-list (process-maps process)) #'< :key #'vma-start))
      (let ((p (vma-protection v)))
        (format out "~(~12,'0X-~12,'0X~) ~A~A~Ap ~8,'0X 00:00 0~%"
                (vma-start v) (vma-end v)
                (if (logbitp 0 p) "r" "-") (if (logbitp 1 p) "w" "-") (if (logbitp 2 p) "x" "-")
                (vma-offset v))))))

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
                                                         :terminal (process-terminal process))))
            ((string= view "/dev/stdin") (same 0))
            ((string= view "/dev/stdout") (same 1))
            ((string= view "/dev/stderr") (same 2))
            (n (same n))
            ((member view '("/dev/fd" "/proc/self/fd") :test #'string=)
             (let ((names '()) (table (process-descriptors process)))
               (dotimes (fd (length table)) (when (aref table fd) (push (format nil "~D" fd) names)))
               (fd-install process (make-file-descriptor :kind :directory :path view
                                                           :names (coerce (list* "." ".." (nreverse names)) 'vector)))))
            ((string= view "/dev/fb0")
             (if (framebuffer)
                 (fd-install process (make-file-descriptor :kind :framebuffer :path view :writable t))
                 (- +enoent+)))
            ((string= view "/proc/self/maps") (text (maps-text process)))
            ((string= view "/proc/self/exe") (open-path process (real-path (process-root process) (process-exe process)) 0))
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
        ((string= view "/proc/self/exe") (path-stat (real-path (process-root process) (process-exe process))))
        (t nil)))

;;; Pipes (D89): a 64 KiB circular buffer between the descriptions of its two ends

(defstruct (pipe (:constructor make-pipe ()) (:copier nil))
  "A pipe's shared circular byte buffer, counts of open descriptions at each end and blocked tasks."
  (buffer (make-array 65536 :element-type '(unsigned-byte 8)))
  (start 0) (count 0)                   ; COUNT bytes from START, circular
  (readers 1) (writers 1)               ; the descriptions open on each end
  (waiters '())                         ; the tasks blocked on it
  (lock (make-mutex :name "pipe")))

(defun pipe-wake (pipe)
  "Wakes every task blocked on PIPE, so that it looks again."
  (dolist (task (call-with-mutex (pipe-lock pipe) (lambda () (pipe-waiters pipe))))
    (wake-task task)))

(defun pipe-wait (pipe task test)
  "Blocks TASK on PIPE until TEST is true (:DONE), or a signal or the end of its process interrupts
it (:INTERRUPTED)."
  (call-with-mutex (pipe-lock pipe) (lambda () (push task (pipe-waiters pipe))))
  (unwind-protect (task-wait (process-task-block task) nil test)
    (call-with-mutex (pipe-lock pipe)
                     (lambda () (setf (pipe-waiters pipe) (remove task (pipe-waiters pipe) :count 1))))))

(defun read-from-pipe (process task descriptor address count)
  "read of a pipe: what is there, up to COUNT bytes; 0 at the end (no writer left); else it waits."
  (let ((pipe (fdes-pipe descriptor)))
    (do () (nil)
      (let ((bytes nil) (end nil))
        (call-with-mutex
         (pipe-lock pipe)
         (lambda ()
           (let ((n (min count (pipe-count pipe))))
             (cond ((> n 0)
                    (let ((buffer (pipe-buffer pipe)) (start (pipe-start pipe)))
                      (setq bytes (make-array n :element-type '(unsigned-byte 8)))
                      (dotimes (i n) (setf (aref bytes i) (aref buffer (logand (+ start i) 65535))))
                      (setf (pipe-start pipe) (logand (+ start n) 65535)
                            (pipe-count pipe) (- (pipe-count pipe) n))))
                   ((= (pipe-writers pipe) 0) (setq end t))))))
        (cond (bytes (pipe-wake pipe)
                     (return (if (user-write (process-space process) address bytes) (length bytes) (- +efault+))))
              ((or end (<= count 0)) (return 0))
              ((fdes-nonblock descriptor) (return (- +eagain+)))
              ((eq (pipe-wait pipe task (lambda () (or (> (pipe-count pipe) 0) (= (pipe-writers pipe) 0))))
                   :interrupted)
               (return (- +eintr+))))))))

(defun write-to-pipe (task descriptor bytes)
  "write to a pipe: every byte, waiting for room; -EPIPE and SIGPIPE when no reader is left."
  (let ((pipe (fdes-pipe descriptor)) (done 0) (total (length bytes)))
    (do () (nil)
      (let ((broken nil))
        (call-with-mutex
         (pipe-lock pipe)
         (lambda ()
           (if (= (pipe-readers pipe) 0)
               (setq broken t)
               (let ((n (min (- total done) (- 65536 (pipe-count pipe))))
                     (buffer (pipe-buffer pipe))
                     (end (+ (pipe-start pipe) (pipe-count pipe))))
                 (dotimes (i n) (setf (aref buffer (logand (+ end i) 65535)) (aref bytes (+ done i))))
                 (setf (pipe-count pipe) (+ (pipe-count pipe) n))
                 (setq done (+ done n))))))
        (pipe-wake pipe)
        (cond (broken (signal-task task +sigpipe+)
                      (return (if (> done 0) done (- +epipe+))))
              ((>= done total) (return total))
              ((fdes-nonblock descriptor) (return (if (> done 0) done (- +eagain+))))
              ((eq (pipe-wait pipe task (lambda () (or (< (pipe-count pipe) 65536) (= (pipe-readers pipe) 0))))
                   :interrupted)
               (return (if (> done 0) done (- +eintr+)))))))))

(defun current-task ()
  "Return the running thread's registered task, or NIL outside a program."
  (task-of-thread (current-thread-object)))

;;; Open files (D90): one per real path for every process, shared by the descriptions open on it;
;;; the bytes stay on the volume, read and written by range

(defstruct (open-file-state (:constructor make-open-file (path size)) (:copier nil))
  "File length and read window shared by open descriptions of the same volume path across processes."
  path                                  ; the real path, a key of the volume
  size                                  ; the file's length in bytes
  (refs 0)                              ; the descriptions open on it
  (window nil) (window-start 0)         ; the bytes last read from the volume, and their offset
  (lock (make-mutex :name "open file")))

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
                       (incf (open-file-state-refs of))
                       of))))

(defun open-file-release (of)
  "A description open on OF closed: forgotten after the last."
  (call-with-mutex *open-files-lock*
                   (lambda ()
                     (when (<= (decf (open-file-state-refs of)) 0)
                       (setq *open-files* (remove of *open-files* :key #'cdr))))))

(defun open-file-read (of offset count)
  "Up to COUNT bytes of OF from OFFSET, an octet vector (none at or past its end)."
  (call-with-mutex
   (open-file-state-lock of)
   (lambda ()
     (let ((end (min (open-file-state-size of) (+ offset (max count 0)))))
       (if (>= offset end)
           (make-array 0 :element-type '(unsigned-byte 8))
           (let ((window (open-file-state-window of)) (start (open-file-state-window-start of)))
             (unless (and window (<= start offset) (<= end (+ start (length window))))
               (setq window (or (file-read-range (open-file-state-path of) offset (max (- end offset) +read-window+))
                                (make-array 0 :element-type '(unsigned-byte 8)))
                     start offset)
               (setf (open-file-state-window of) window (open-file-state-window-start of) start))
             (octet-subseq window (min (- offset start) (length window))
                            (max (min (- offset start) (length window)) (min (length window) (- end start))))))))))

(defun open-file-write (of offset bytes append)
  "Writes BYTES into OF at OFFSET, or at its end when APPEND (taken under its lock); the offset
after them."
  (call-with-mutex
   (open-file-state-lock of)
   (lambda ()
     (let ((at (if append (open-file-state-size of) offset)))
       (setf (open-file-state-window of) nil)
       (file-write-range (open-file-state-path of) at bytes)
       (setf (open-file-state-size of) (max (open-file-state-size of) (+ at (length bytes))))
       (+ at (length bytes))))))

(defun open-file-truncate (of size)
  "Makes OF SIZE bytes long."
  (call-with-mutex (open-file-state-lock of)
                   (lambda ()
                     (setf (open-file-state-window of) nil)
                     (file-truncate (open-file-state-path of) size)
                     (setf (open-file-state-size of) size))))

;;; Descriptors

(defstruct (file-descriptor (:conc-name fdes-) (:copier nil))
  "An open file description shared by descriptor numbers after duplication or fork, including the
current position and status flags. Close-on-exec belongs to each descriptor number separately."
  kind                                  ; :console, :file, :directory, :null, :pipe-read, :pipe-write, ...
  (refs 0)                              ; the descriptors, in every process, that hold it (D89)
  (pipe nil)                            ; a pipe end's PIPE
  path
  (file nil)                            ; a regular file's OPEN-FILE-STATE (D90)
  (data nil)                            ; a :file without one: its bytes, an octet vector (/proc/self/maps)
  (position 0)
  (writable nil)
  (append nil)
  (names nil)                           ; a directory's entries, from getdents64's first call
  (direction :output)                   ; a console's: :input, :output or :error
  (terminal nil)                        ; a console's TTY when it is one (D91)
  (nonblock nil)                        ; O_NONBLOCK
  (count 0) (semaphore nil)             ; an eventfd's counter and EFD_SEMAPHORE (D87)
  (interest '()))                       ; an epoll's: (fd events data last), (D87)

(defun process-fd (process fd)
  "Return PROCESS's open description at FD, or NIL for a closed or invalid descriptor number."
  (let ((table (process-descriptors process)))
    (and (integerp fd) (<= 0 fd) (< fd (length table)) (aref table fd))))

(defun fd-install (process descriptor &optional (minimum 0))
  "Install DESCRIPTOR in the first free slot at or above MINIMUM, growing the table if needed.
Count the reference and return the slot number."
  (let* ((table (process-descriptors process))
         (fd (or (and (< minimum (length table)) (position nil table :start minimum))
                 (let ((n (max (length table) minimum)))
                   (setf (process-descriptors process) (setq table (adjust-array table (* 2 (+ n 1)) :initial-element nil)))
                   n))))
    (setf (aref table fd) descriptor)
    (when descriptor (incf (fdes-refs descriptor)))
    fd))

(defun fdes-release (descriptor)
  "One descriptor of DESCRIPTOR's was closed: when no descriptor holds it any more, a pipe end
closes (D89), and a file's open file counts one description less (D90)."
  (when (<= (decf (fdes-refs descriptor)) 0)
    (let ((pipe (fdes-pipe descriptor)) (file (fdes-file descriptor)))
      (when file
        (setf (fdes-file descriptor) nil)
        (open-file-release file))
      (when pipe
        (call-with-mutex (pipe-lock pipe)
                         (lambda ()
                           (if (eq (fdes-kind descriptor) :pipe-read)
                               (decf (pipe-readers pipe))
                               (decf (pipe-writers pipe)))))
        (pipe-wake pipe)))))

(defun fd-close (process fd)
  "close: 0, or -EBADF when FD is not open."
  (let ((d (process-fd process fd)))
    (cond ((null d) (- +ebadf+))
          (t (setf (aref (process-descriptors process) fd) nil)
             (remhash fd (process-cloexec process))
             (fdes-release d)
             0))))

(defun process-close-all (process)
  "Attempt to close every descriptor in PROCESS, continuing past individual close errors."
  (dotimes (fd (length (process-descriptors process)))
    (ignore-errors (fd-close process fd))))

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
         (directory (path-directory-p path))
         (exists (and (not directory) (path-file-size path))))
    (cond (directory
           (if (/= access 0)
               (- +eisdir+)
               (fd-install process (make-file-descriptor :kind :directory :path path))))
          (directory-only (if exists (- +enotdir+) (- +enoent+)))
          ((and exists create exclusive) (- +eexist+))
          ((and (null exists) (not create)) (- +enoent+))
          ((and (null exists) (not (path-directory-p (normalize-path ".." path)))) (- +enoent+))
          (t (let ((writable (/= access 0)))
               ;; the file made when absent, then its open file (D90), truncated by O_TRUNC
               (unless exists (store-file path (make-array 0 :element-type '(unsigned-byte 8))))
               (let ((file (open-file-acquire path)))
                 (when (and writable truncate (/= (open-file-state-size file) 0))
                   (open-file-truncate file 0))
                 (fd-install process
                              (make-file-descriptor :kind :file :path path :writable writable :append append
                                                     :file file))))))))

(defun fdes-size (descriptor)
  "The length of the file of DESCRIPTOR, a :FILE: its open file's, or its bytes'."
  (let ((file (fdes-file descriptor)))
    (if file (open-file-state-size file) (length (fdes-data descriptor)))))

(defun fdes-range (descriptor offset count)
  "Up to COUNT bytes of the file of DESCRIPTOR, a :FILE, from OFFSET: an octet vector."
  (let ((file (fdes-file descriptor)))
    (if file
        (open-file-read file offset (min count +read-limit+))
        (let* ((data (fdes-data descriptor)) (start (min offset (length data))))
          (octet-subseq data start (min (length data) (+ start count)))))))

(defun fd-read (process descriptor address count)
  "Read up to COUNT bytes from DESCRIPTOR into PROCESS at ADDRESS.  Return the byte count, zero at
EOF or a negative errno."
  (case (fdes-kind descriptor)
    (:eventfd (eventfd-read process descriptor address count))
    (:epoll (- +einval+))
    (:console (let ((terminal (fdes-terminal descriptor)))  ; without a terminal: end of file
                (if terminal
                    (tty-read process (current-task) terminal address count (fdes-nonblock descriptor))
                    0)))
    (:null 0)
    (:pipe-read (read-from-pipe process (current-task) descriptor address count))
    (:pipe-write (- +ebadf+))
    (:directory (- +eisdir+))
    (t (let* ((file (fdes-file descriptor))
              (position (fdes-position descriptor))
              (data (if file
                        (open-file-read file position (min count +read-limit+))
                        (fdes-data descriptor)))
              (start (if file 0 position))
              (n (max 0 (min count (- (length data) start)))))
         (if (= n 0)
             0
             (if (user-write (process-space process) address data :start start :end (+ start n))
                 (progn (setf (fdes-position descriptor) (+ position n)) n)
                 (- +efault+)))))))

(defun console-write (process descriptor bytes)
  "Send terminal bytes directly to the console; otherwise use PROCESS's redirected stream."
  (if (fdes-terminal descriptor)
      ;; the terminal's bytes are already UTF-8: to the console as they are (D91); the console
      ;; itself makes LF CR LF, which is ONLCR
      (call-with-mutex *output-lock* (lambda () (dotimes (i (length bytes)) (console-output-byte (aref bytes i)))))
      (console-write-stream process descriptor bytes)))

(defun console-write-stream (process descriptor bytes)
  "Write BYTES as character codes to PROCESS's output or error stream and flush under the output
lock."
  (let ((stream (if (eq (fdes-direction descriptor) :error)
                    (process-error-output process)
                    (process-output process)))
        (text (map 'string #'code-char bytes)))
    ;; one write appears whole, as on a terminal, even with other programs writing
    (call-with-mutex *output-lock* (lambda () (write-string text stream) (force-output stream)))))

(defun fd-write (process descriptor address count)
  "Copy COUNT bytes from ADDRESS in PROCESS to DESCRIPTOR, returning a byte count or negative
errno."
  (let ((bytes (user-read (process-space process) address count)))
    (if bytes (fd-write-octets process descriptor bytes) (- +efault+))))

(defun fd-write-octets (process descriptor bytes)
  "Writes the octet vector BYTES to DESCRIPTOR; returns the count written or a negative errno."
  (let ((count (length bytes)))
    (cond ((eq (fdes-kind descriptor) :console) (console-write process descriptor bytes) count)
          ((eq (fdes-kind descriptor) :null) count)
          ((eq (fdes-kind descriptor) :pipe-write) (write-to-pipe (current-task) descriptor bytes))
          ((eq (fdes-kind descriptor) :pipe-read) (- +ebadf+))
          ((eq (fdes-kind descriptor) :eventfd) (eventfd-write process descriptor bytes))
          ((eq (fdes-kind descriptor) :epoll) (- +einval+))
          ((eq (fdes-kind descriptor) :directory) (- +eisdir+))
          ((eq (fdes-kind descriptor) :framebuffer) (- +einval+))   ; pixels are written through the mapping
          ((not (fdes-writable descriptor)) (- +ebadf+))
          ((fdes-file descriptor)          ; through to the volume (D90)
           (handler-case
               (progn (setf (fdes-position descriptor)
                            (open-file-write (fdes-file descriptor) (fdes-position descriptor) bytes
                                              (fdes-append descriptor)))
                      count)
             (file-error () (- +eio+))))
          (t (let* ((data (fdes-data descriptor))
                    (position (if (fdes-append descriptor) (length data) (fdes-position descriptor)))
                    (end (+ position count)))
               (when (> end (length data))
                 (when (> end (array-dimension data 0))
                   (setq data (adjust-array data (max end (* 2 (array-dimension data 0)))))
                   (setf (fdes-data descriptor) data))
                 (let ((old (fill-pointer data)))
                   (setf (fill-pointer data) end)
                   (fill data 0 :start old :end end)))
               (replace data bytes :start1 position)
               (setf (fdes-position descriptor) end)
               count)))))

(defun stat-bytes (kind path size)
  "Linux's struct stat (144 bytes) for a :file, :directory, :console or :fifo; PATH NIL for one
that is none of DJOS's files (D89)."
  (let ((b (make-array 144 :element-type '(unsigned-byte 8) :initial-element 0))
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
  (cond ((path-directory-p path) (stat-bytes :directory path 4096))
        (t (let ((size (path-file-size path)))
             (and size (stat-bytes :file path size))))))

(defun fd-stat (descriptor)
  "Build Linux stat bytes for DESCRIPTOR, using the current size for regular files."
  (case (fdes-kind descriptor)
    (:console (stat-bytes :console nil 0))
    (:directory (stat-bytes :directory (fdes-path descriptor) 4096))
    (:file (stat-bytes :file (fdes-path descriptor) (fdes-size descriptor)))
    ((:pipe-read :pipe-write) (stat-bytes :fifo nil 0))
    (t (stat-bytes :console nil 0))))

(defun getdents (process descriptor address count)
  "getdents64: as many entries as fit in COUNT bytes, \".\" and \"..\" first."
  (unless (eq (fdes-kind descriptor) :directory) (return-from getdents (- +enotdir+)))
  (unless (fdes-names descriptor)
    (setf (fdes-names descriptor) (coerce (list* "." ".." (directory-names (fdes-path descriptor))) 'vector)))
  (let* ((names (fdes-names descriptor)) (out (make-array count :element-type '(unsigned-byte 8) :initial-element 0))
         (used 0) (i (fdes-position descriptor)))
    (do () ((>= i (length names)))
      (let* ((name (aref names i))
             (reclen (* 8 (ceiling (+ 19 (length name) 1) 8)))
             (path (normalize-path name (fdes-path descriptor))))
        (when (> (+ used reclen) count) (return))
        (put-u64 out used (1+ (logand (sxhash path) #xFFFFFFF)))
        (put-u64 out (+ used 8) (1+ i))
        (setf (aref out (+ used 16)) (logand reclen 255) (aref out (+ used 17)) (ash reclen -8))
        (setf (aref out (+ used 18)) (if (or (< i 2) (path-directory-p path)) 4 8))   ; DT_DIR, DT_REG
        (dotimes (k (length name)) (setf (aref out (+ used 19 k)) (logand (char-code (char name k)) 255)))
        (incf used reclen)
        (incf i)))
    (when (and (= used 0) (< i (length names))) (return-from getdents (- +einval+)))
    (setf (fdes-position descriptor) i)
    (if (user-write (process-space process) address out :end used) used (- +efault+))))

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
  (let* ((task (task-of-thread (current-thread-object)))
         (process (and task (process-task-process task)))
         (kind (%frame-word frame #.(djos-constants:frame-offset :vector))))
    (when (and task (eql (process-task-block task) 0)) (setf (process-task-block task) block))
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
                            (if (process-win32 process)
                                (%win32-call task frame block)
                                (let ((value (%syscall-dispatch task frame block)))
                                  (if (bignump value) (%frame-result frame value) value))))
                           (+process-frame-exception+ (if (process-win32 process)
                                                   (%win32-exception task frame block)
                                                   (%user-exception task frame block)))
                           (t (deliver-signal task frame block))))
                     ;; a serious condition: CONTROL-STACK-EXHAUSTED is not an error (D115)
                     (serious-condition (condition)
                       (ignore-errors
                        (format *error-output* "~&;; ~:[system call ~D~;~*an exception~] of ~A failed: ~A~%"
                                (/= kind +process-frame-system-call+) (%frame-word frame #.(djos-constants:frame-offset :rax)) (process-path process) condition))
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
  (let* ((process (process-task-process task))
         (number (%frame-word frame #.(djos-constants:frame-offset :rax)))
         (a0 (%frame-word frame #.(djos-constants:frame-offset :rdi)))
         (a1 (%frame-word frame #.(djos-constants:frame-offset :rsi)))
         (a2 (%frame-word frame #.(djos-constants:frame-offset :rdx)))
         (a3 (%frame-word frame #.(djos-constants:frame-offset :r10)))
         (a4 (%frame-word frame #.(djos-constants:frame-offset :r8)))
         (a5 (%frame-word frame #.(djos-constants:frame-offset :r9)))
         (space (process-space process))
         (root (process-root process)))
    (declare (ignorable a4 a5))
    (labels ((fd (n) (process-fd process (int32 n)))
             (view-at (dirfd address)
               ;; the path in the program's terms (D88), or NIL
               (let ((name (user-string space address)) (dirfd (int32 dirfd)))
                 (cond ((null name) nil)
                       ((or (= dirfd +at-fdcwd+) (and (> (length name) 0) (char= (char name 0) #\/)))
                        (normalize-path name (process-cwd process)))
                       (t (let ((d (process-fd process dirfd)))
                            (and d (eq (fdes-kind d) :directory) (fdes-path d)
                                 (normalize-path name (view-path root (fdes-path d)))))))))
             (path-at (dirfd address)
               ;; found under the program's root
               (let ((view (view-at dirfd address))) (and view (real-path root view))))
             (stat-at (dirfd address)
               ;; the stat bytes of the path, a device or /proc/self's included (D89), or NIL
               (let ((view (view-at dirfd address)))
                 (and view (or (special-stat process view) (path-stat (real-path root view))))))
             (cloexec (fd flag)
               (if flag (setf (gethash fd (process-cloexec process)) t) (remhash fd (process-cloexec process)))
               fd)
             (put-bytes (address bytes) (if (user-write space address bytes) 0 (- +efault+))))
      (constant-case number
        (+sys-read+ (let ((d (fd a0))) (if d (fd-read process d a1 a2) (- +ebadf+))))
        (+sys-write+ (let ((d (fd a0))) (if d (fd-write process d a1 a2) (- +ebadf+))))
        ((+sys-open+ +sys-openat+)
         (let ((view (if (= number +sys-open+) (view-at +at-fdcwd+ a0) (view-at a0 a1)))
               (flags (if (= number +sys-open+) a1 a2)))
           (if (null view)
               (- +enoent+)
               (let ((fd (or (open-special process view flags) (open-path process (real-path root view) flags))))
                 (if (>= fd 0) (cloexec fd (logtest flags +o-cloexec+)) fd)))))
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
                 ((not (eq (fdes-kind d) :file)) (- +einval+))
                 (t (let ((new (constant-case a2
                                 (+seek-set+ a1)
                                 (+seek-cur+ (+ (fdes-position d) a1))
                                 (+seek-end+ (+ (fdes-size d) a1))
                                 (t -1))))
                      (cond ((< new 0) (- +einval+))
                            ((> new #x7FFFFFFFFFFFFFFF) (- +eoverflow+))
                            (t (setf (fdes-position d) new))))))))
        ((+sys-mmap+ +sys-mprotect+ +sys-munmap+ +sys-brk+)
         (call-with-mutex (process-memory-lock process)
                          (lambda ()
                            (constant-case number
                              (+sys-mmap+ (sys-mmap process a0 a1 a2 a3 a4 a5))
                              (+sys-mprotect+ (sys-mprotect process a0 a1 a2))
                              (+sys-munmap+ (sys-munmap process a0 a1))
                              (t (sys-brk process a0))))))
        (+sys-madvise+
         (if (and (member a2 '(4 8)) (= 0 (logand a0 #.djos-constants:+hw-page-mask+)) (> a1 0))
             ;; MADV_DONTNEED (4), MADV_FREE (8): the pages go and come back zero on their next
             ;; touch, which the Go runtime counts on when it reuses memory it gave back
             (call-with-mutex (process-memory-lock process)
                              (lambda ()
                                (%user-unmap (process-space process) a0 (floor (page-up a1) #.djos-constants:+hw-page-bytes+))
                                0))
             0))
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
        (+sys-ppoll+                                                                ; its mask unused
         (if (and (/= a2 0) (null (user-timespec space a2)))
             (- +efault+)
             (sys-poll task block a0 a1 (and (/= a2 0) (user-timespec space a2)))))
        (+sys-epoll-pwait2+
         (sys-epoll-wait task block a0 a1 a2
                          (if (= a3 0) nil (let ((ns (user-timespec space a3))) (and ns (ceiling ns 1000000))))))
        (+sys-ioctl+
         (let ((d (fd a0)))
           (cond ((null d) (- +ebadf+))
                 ((eq (fdes-kind d) :framebuffer) (fb-ioctl process a1 a2))
                 ((not (eq (fdes-kind d) :console)) (- +enotty+))
                 ((fdes-terminal d) (tty-ioctl process (fdes-terminal d) a1 a2))
                 ((= a1 +tiocgpgrp+) (if (user-write-u32 space a2 (process-pgid process)) 0 (- +efault+)))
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
           (if target (process-pgid target) (- +esrch+))))
        (+sys-setsid+
         (if (= (process-pgid process) (process-pid process))
             (- +eperm+)
             (setf (process-sid process) (process-pid process) (process-pgid process) (process-pid process))))
        (+sys-getsid+
         (let ((target (if (= (int32 a0) 0) process (process-by-pid (int32 a0)))))
           (if target (process-sid target) (- +esrch+))))
        (+sys-getpid+ (process-pid process))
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
           ((+f-dupfd+ +f-dupfd-cloexec+)
            (if (fd a0) (cloexec (fd-install process (fd a0) (max a2 0)) (= a1 +f-dupfd-cloexec+)) (- +ebadf+)))
           (+f-getfd+ (if (fd a0) (if (gethash (int32 a0) (process-cloexec process)) +fd-cloexec+ 0) (- +ebadf+)))
           (+f-setfd+ (if (fd a0) (progn (cloexec (int32 a0) (logtest a2 +fd-cloexec+)) 0) (- +ebadf+)))
           (+f-getfl+ (let ((d (fd a0)))
                         (if d
                             (logior (if (fdes-writable d) +o-rdwr+ 0) (if (fdes-nonblock d) +o-nonblock+ 0))
                             (- +ebadf+))))
           (+f-setfl+ (let ((d (fd a0)))
                         (cond ((null d) (- +ebadf+)) (t (setf (fdes-nonblock d) (logtest a2 +o-nonblock+)) 0))))
           (t (if (fd a0) 0 (- +ebadf+)))))
        (+sys-getcwd+
         (let* ((cwd (process-cwd process))
                (b (make-array (1+ (length cwd)) :element-type '(unsigned-byte 8) :initial-element 0)))
           (dotimes (k (length cwd)) (setf (aref b k) (char-code (char cwd k))))
           (cond ((> (length b) a1) (- +erange+))
                 ((user-write space a0 b) (length b))
                 (t (- +efault+)))))
        (+sys-chdir+
         (let ((path (path-at +at-fdcwd+ a0)))
           (cond ((null path) (- +enoent+))
                 ((path-directory-p path) (setf (process-cwd process) (view-path root path)) 0)
                 (t (- +enotdir+)))))
        ((+sys-readlink+ +sys-readlinkat+)
         (let ((name (user-string space (if (= number +sys-readlink+) a0 a1)))
               (buffer (if (= number +sys-readlink+) a1 a2)) (size (if (= number +sys-readlink+) a2 a3)))
           ;; no links but the program's own path (D88)
           (if (equal name "/proc/self/exe")
               (let* ((exe (map '(vector (unsigned-byte 8)) #'char-code (process-exe process)))
                      (n (max 0 (min size (length exe)))))
                 (if (user-write space buffer exe :end n) n (- +efault+)))
               (- +einval+))))
        ((+sys-pread64+ +sys-pwrite64+)
         (let ((d (fd a0)))
           (cond ((null d) (- +ebadf+))
                 ((not (eq (fdes-kind d) :file)) (- +espipe+))
                 ((< a3 0) (- +einval+))
                 (t (let ((position (fdes-position d)) (append (fdes-append d)))
                      (setf (fdes-position d) a3 (fdes-append d) nil)
                      (unwind-protect (if (= number +sys-pread64+) (fd-read process d a1 a2) (fd-write process d a1 a2))
                        (setf (fdes-position d) position (fdes-append d) append)))))))
        (+sys-set-robust-list+ 0)
        (+sys-rt-sigsuspend+ (sys-sigsuspend task block (user-u64 space a0)))
        (+sys-sendfile+
         (let ((out (fd a0)) (in (fd a1)))
           (cond ((or (null out) (null in)) (- +ebadf+))
                 ((not (eq (fdes-kind in) :file)) (- +einval+))
                 (t (let* ((start (if (= a2 0) (fdes-position in) (user-u64 space a2)))
                           (data (and start (fdes-range in start (max a3 0)))))
                      (cond ((null start) (- +efault+))
                            ((= (length data) 0) 0)
                            (t (let ((n (fd-write-octets process out data)))
                                 (when (> n 0)
                                   (if (= a2 0)
                                       (setf (fdes-position in) (+ start n))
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
           (if (and path (or (path-directory-p path) (path-file-size path)))
               (put-bytes a1 (statfs-bytes))
               (- +enoent+))))
        (+sys-fstatfs+ (if (fd a0) (put-bytes a1 (statfs-bytes)) (- +ebadf+)))
        (+sys-fadvise64+ (if (fd a0) 0 (- +ebadf+)))                            ; advice taken
        (+sys-ftruncate+                                                          ; D90
         (let ((d (fd a0)))
           (cond ((null d) (- +ebadf+))
                 ((or (not (fdes-file d)) (not (fdes-writable d))) (- +einval+))
                 ((< a1 0) (- +einval+))
                 (t (open-file-truncate (fdes-file d) a1) 0))))
        (+sys-truncate+                                                           ; D90
         (let ((path (path-at +at-fdcwd+ a0)))
           (cond ((or (null path) (null (path-file-size path))) (- +enoent+))
                 ((< a1 0) (- +einval+))
                 (t (let ((file (open-file-acquire path)))
                      (unwind-protect (open-file-truncate file a1) (open-file-release file)))
                    0))))
        ((+sys-fsync+ +sys-fdatasync+) (if (fd a0) 0 (- +ebadf+)))              ; written through
        (+sys-getpgrp+ (process-pgid process))
        (+sys-umask+ (prog1 (process-umask process) (setf (process-umask process) (logand a0 #o777))))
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
        (+sys-getppid+ (let ((parent (process-parent process))) (if parent (process-pid parent) 1)))
        (+sys-arch-prctl+
         (constant-case a0
           (+arch-set-fs+ (%mem-set32 (+ block #.(djos-constants:thread-offset :fs-base)) (ldb (byte 32 0) a1))
                           (%mem-set32 (+ block #.(+ (djos-constants:thread-offset :fs-base) 4)) (ldb (byte 32 32) a1))
                           0)
           (+arch-get-fs+ (if (user-write-u64 space a1 (+ (%mem-ref32 (+ block #.(djos-constants:thread-offset :fs-base)))
                                                            (ash (%mem-ref32 (+ block #.(+ (djos-constants:thread-offset :fs-base) 4))) 32)))
                               0 (- +efault+)))
           (t (- +einval+))))
        (+sys-gettid+ (process-task-tid task))
        (+sys-set-tid-address+ (setf (process-task-clear-tid task) a0) (process-task-tid task))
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
         (let ((b (make-array (max a1 0) :element-type '(unsigned-byte 8))))
           (dotimes (k (length b)) (setf (aref b k) (random 256)))
           (if (user-write space a0 b) (length b) (- +efault+))))
        (t (unless (member number (process-unknown process))
             (push number (process-unknown process))
             ;; once per program and call, whole, as the program's own writes are
             (ignore-errors
              (call-with-mutex *output-lock*
                               (lambda ()
                                 (format *error-output* "~&;; DJOS lacks system call ~D (~A)~%" number (process-path process))
                                 (force-output *error-output*)))))
           (- +enosys+))))))

(defun sys-brk (process address)
  "brk: moves the break to ADDRESS when it lies above the heap's start, within a GiB of it, and
clear of other mappings; returns the break.  The heap's pages are filled on first touch."
  (let ((start (process-break-start process)) (old (process-break process)))
    (when (and (>= address start) (< address (+ start #x40000000)))
      (let ((old-end (page-up old)) (new-end (page-up address)))
        (cond ((> new-end old-end)
               (unless (find-if (lambda (v) (and (< (vma-start v) new-end) (< old-end (vma-end v))))
                                (process-maps process))
                 (vma-add process start new-end 3)
                 (setf (process-break process) address)))
              (t (when (< new-end old-end)
                   (%user-unmap (process-space process) new-end (floor (- old-end new-end) #.djos-constants:+hw-page-bytes+)))
                 (vma-remove process new-end old-end)
                 (when (> new-end start) (vma-add process start new-end 3))
                 (setf (process-break process) address)))))
    (process-break process)))

(defun linux-protection (prot)
  "PROT_READ 1, PROT_WRITE 2, PROT_EXEC 4: the same bits as a mapping's."
  (logand prot 7))

(defun fb-var-screeninfo (fb)
  "Linux's 160-byte struct fb_var_screeninfo for FB: 32 bits per pixel, no virtual screen beyond it,
the colour fields in FB's byte order (:RGBX has red in the lowest byte)."
  (let ((b (make-array 160 :element-type '(unsigned-byte 8) :initial-element 0))
        (red (if (eq (framebuffer-format fb) :rgbx) 0 16)))
    (put-u32 b 0 (framebuffer-width fb))                      ; xres
    (put-u32 b 4 (framebuffer-height fb))                     ; yres
    (put-u32 b 8 (framebuffer-width fb))                      ; xres_virtual
    (put-u32 b 12 (framebuffer-height fb))                    ; yres_virtual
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
    (put-u64 b 16 (framebuffer-address fb))                   ; smem_start
    (put-u32 b 24 (* (framebuffer-height fb) (framebuffer-pitch fb))) ; smem_len
    (put-u32 b 28 0)                                          ; type: FB_TYPE_PACKED_PIXELS
    (put-u32 b 36 2)                                          ; visual: FB_VISUAL_TRUECOLOR
    (put-u32 b 48 (framebuffer-pitch fb))                     ; line_length
    b))

(defun fb-ioctl (process request address)
  "ioctl REQUEST on /dev/fb0 (D133): the screen information structures are written at ADDRESS in
PROCESS; anything else is -ENOTTY."
  (let ((fb (framebuffer)) (space (process-space process)))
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
          ((and d (not (member (fdes-kind d) '(:file :framebuffer)))) (- +enodev+))
          ((and d (/= 0 (logand offset #.djos-constants:+hw-page-mask+))) (- +einval+))
          ((and d (eq (fdes-kind d) :framebuffer) (not (framebuffer-mapping-valid? offset length))) (- +einval+))
          ((and d (eq (fdes-kind d) :file) (= (logand flags +map-type+) +map-shared+) (logtest prot +prot-write+)) (- +enodev+))
          (t (let* ((size (page-up length))
                    (start (if fixed
                               address
                               (prog1 (process-map-next process)
                                 (incf (process-map-next process) (+ size #.djos-constants:+hw-page-bytes+))))))
               (cond ((or (/= 0 (logand start #.djos-constants:+hw-page-mask+)) (>= (+ start size) +process-user-limit+)) (- +einval+))
                     ((and (logtest flags +map-fixed-noreplace+)
                           (find-if (lambda (v) (and (< (vma-start v) (+ start size)) (< start (vma-end v))))
                                    (process-maps process)))
                      (- +eexist+))
                     (t (when fixed (sys-munmap process start size))
                        (vma-add process start (+ start size) (linux-protection prot)
                                  (and d (if (eq (fdes-kind d) :framebuffer) :framebuffer (or (fdes-file d) (fdes-data d))))
                                  (if d offset 0))
                        (cond ((and d (eq (fdes-kind d) :framebuffer)
                                    (not (do ((page start (+ page #.djos-constants:+hw-page-bytes+)))
                                             ((>= page (+ start size)) t)
                                           (unless (fill-page (process-space process) (vma-at process page) page)
                                             (return nil)))))
                               (sys-munmap process start size)
                               (- +enomem+))
                              (t start)))))))))

(defun sys-munmap (process address length)
  "Unmap LENGTH bytes rounded up to pages and remove their mapping records.  Return -EINVAL for an
unaligned ADDRESS or nonpositive LENGTH, otherwise zero."
  (cond ((or (/= 0 (logand address #.djos-constants:+hw-page-mask+)) (<= length 0)) (- +einval+))
        (t (let ((end (+ address (page-up length))))
             (%user-unmap (process-space process) address (floor (- end address) #.djos-constants:+hw-page-bytes+))
             (vma-remove process address end)
             0))))

(defun sys-mprotect (process address length prot)
  "Changes the protection of the mapped part of the range; -ENOMEM when part of it is unmapped."
  (let ((end (+ address (page-up length))) (protection (linux-protection prot)))
    (cond ((/= 0 (logand address #.djos-constants:+hw-page-mask+)) (- +einval+))
          ((do ((a address (+ a #.djos-constants:+hw-page-bytes+))) ((>= a end) nil) (unless (vma-at process a) (return t)))
           (- +enomem+))
          (t ;; each piece keeps its source (D88)
             (let ((pieces '()))
               (dolist (v (process-maps process))
                 (let ((a (max (vma-start v) address)) (b (min (vma-end v) end)))
                   (when (< a b) (push (vma-piece v a b protection) pieces))))
               (vma-remove process address end)
               (setf (process-maps process) (nconc pieces (process-maps process))))
             (protect-pages (process-space process) address end protection)
             0))))

;;; Exceptions (D86)

(defun exception-signal (vector)
  "The signal Linux sends for an exception's VECTOR."
  (case vector
    ((0 16 19) +sigfpe+)               ; #DE, #MF, #XM
    (6 +sigill+)                       ; #UD
    ((1 3) +sigtrap+)                  ; #DB, #BP
    (17 +sigbus+)                      ; #AC
    (t +sigsegv+)))

(defun %user-exception (task frame block)
  "An exception TASK took in ring 3: a page fault in a mapping that allows the access gets its page
and the thread goes on (T); anything else is a signal, which a handler the program installed takes,
else it ends the process (NIL)."
  (let* ((process (process-task-process task))
         (vector (%mem-ref32 (+ block #.(djos-constants:thread-offset :fault))))
         (code (%frame-word block #.(djos-constants:thread-offset :fault-code)))
         (address (%frame-word block #.(djos-constants:thread-offset :fault-address))))
    (when (= vector 14)
      (let ((filled
              (call-with-mutex
               (process-memory-lock process)
               (lambda ()
                 (let* ((v (vma-at process address))
                        (protection (if v (vma-protection v) 0))
                        (space (process-space process))
                        (page (logandc2 address #.djos-constants:+hw-page-mask+)))
                   (cond ((and v (logbitp 0 code) (logbitp 1 code) (logbitp 1 protection))
                          ;; a write to a page shared since a fork (D89): a frame of its own
                          (eql 1 (%user-unshare space page)))
                         ((not (and v (not (logbitp 0 code))           ; not present
                                    (if (logbitp 1 code) (logbitp 1 protection) (/= protection 0))
                                    (or (not (logbitp 4 code)) (logbitp 2 protection))))
                          nil)
                         ((/= 0 (%user-query space page)) t)         ; another thread filled it first
                         ((fill-page space v page) t)
                         (t :none)))))))
        (case filled
          ((t) (return-from %user-exception t))
          (:none (process-end process nil +sigkill+)      ; no memory: as Linux's OOM killer
                 (return-from %user-exception nil)))))
    (let* ((signal (exception-signal vector))
           (action (aref (process-actions process) signal)))
      (if (and action (> (first action) +sig-ign+) (not (logbitp (1- signal) (process-task-mask task))))
          (push-signal-frame task frame block signal action
                              ;; si_code: the page fault's, else the kernel's
                              (if (= vector 14) (if (logbitp 0 code) +segv-accerr+ +segv-maperr+) +si-kernel+)
                              (if (= vector 14) address (%frame-word frame #.(djos-constants:frame-offset :rip))))
          (progn (format *error-output* "~&DJOS: ~A ends on exception ~D (code ~X) at RIP ~X, address ~X, signal ~D~%"
                         (process-path process) vector code
                         (%frame-word frame #.(djos-constants:frame-offset :rip)) address signal)
                 (process-end process nil signal) nil)))))

(defun process-end (process exit-code signal)
  "Records how PROCESS ended, the first of several endings, and ends each of its threads at its
next return to ring 3 (D86, D87)."
  (let ((first nil))
    (call-with-mutex (process-lock process)
                     (lambda ()
                       (unless (or (process-exit-code process) (process-signal process))
                         (setf (process-exit-code process) exit-code (process-signal process) signal
                               first t))))
    (dolist (task (process-tasks process)) (kill-task task))
    ;; its descriptors close as it ends, not when it is released: a reader of a pipe it wrote to
    ;; sees the end before anyone waits for it (D89)
    (when first (process-close-all process))
    ;; its parent learns of it: SIGCHLD (ignored unless caught) and a wake-up for wait4 (D89)
    (let ((parent (process-parent process)))
      (when (and first parent)
        (signal-process parent +sigchld+)
        (wake-process parent)))))

(defun kill-task (task)
  "Mark TASK's thread for termination on return to user mode and wake it if it has a block."
  (let ((block (process-task-block task)))
    (unless (eql block 0)
      (%mem-set32 (+ block #.(djos-constants:thread-offset :kill)) 1)
      (wake-task task))))

;;; Waiting (D87): a task blocks on its thread block's :WAKE word, which every waker changes

(defvar *wake-lock* (make-mutex :name "wake words")
  "Mutex serializing increments of the wake words in program thread blocks.")

(defun wake-task (task)
  "Changes TASK's :WAKE word, so that a wait of it looks again."
  (let ((block (process-task-block task)))
    (unless (eql block 0)
      (call-with-mutex *wake-lock*
                       (lambda () (%mem-set32 (+ block #.(djos-constants:thread-offset :wake)) (logand (1+ (%mem-ref32 (+ block #.(djos-constants:thread-offset :wake)))) #xFFFFFFFF)))))))

(defun task-wait (block deadline test)
  "Blocks the running task, whose thread block is BLOCK, until TEST returns true (:DONE), a signal to
deliver or the end of its process interrupts (:INTERRUPTED) or the monotonic clock passes DEADLINE
(nanoseconds; :TIMEOUT; NIL waits without one)."
  (do () (nil)
    (let ((seen (%mem-ref32 (+ block #.(djos-constants:thread-offset :wake)))))
      (cond ((funcall test) (return :done))
            ((or (/= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :kill)))) (/= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :signal)))))
             ;; a stop is taken in place, and the wait goes on after SIGCONT (D92)
             (unless (and (= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :kill)))) (stops-in-wait block))
               (return :interrupted)))
            ((and deadline (>= (monotonic-ns) deadline)) (return :timeout))
            ;; at most 10 ticks at a time: a tick only approximates a millisecond (as in SLEEP)
            (t (%wait-word (+ block #.(djos-constants:thread-offset :wake)) seen
                           (if deadline (max 1 (min 10 (ceiling (- deadline (monotonic-ns)) 1000000))) 10)))))))

;;; Clocks

(defvar *realtime-offset* nil "Nanoseconds from the Unix epoch to the monotonic clock's zero.")

(defun monotonic-ns ()
  "Return elapsed nanoseconds since the timestamp counter's calibration origin."
  (unless *tsc-per-second* (calibrate-tsc))
  (floor (* (- (read-tsc) *tsc-origin*) 1000000000) *tsc-per-second*))

(defun realtime-ns ()
  "Return nanoseconds since the Unix epoch using a wall-clock offset sampled on first use."
  (unless *realtime-offset*
    (setq *realtime-offset* (- (* (- (get-universal-time) 2208988800) 1000000000) (monotonic-ns))))
  (+ *realtime-offset* (monotonic-ns)))

(defun user-timespec (space address)
  "The struct timespec at ADDRESS in nanoseconds, or NIL."
  (let ((seconds (user-u64 space address)) (nanoseconds (user-u64 space (+ address 8))))
    (and seconds nanoseconds (+ (* seconds 1000000000) nanoseconds))))

(defun deadline-after (nanoseconds)
  "The monotonic clock's reading NANOSECONDS from now."
  (+ (monotonic-ns) (max 0 nanoseconds)))

(defun sys-sleep (task block nanoseconds absolute-clock)
  "nanosleep and clock_nanosleep: 0, or -EINTR when a signal comes first."
  (declare (ignore task))
  (cond ((null nanoseconds) (- +efault+))
        (t (let* ((relative (if absolute-clock
                                (- nanoseconds (if (member absolute-clock '(0 5 8 11)) (realtime-ns) (monotonic-ns)))
                                nanoseconds))
                  (how (task-wait block (deadline-after relative) (lambda () nil))))
             (if (eq how :interrupted) (- +eintr+) 0)))))

(defun put-rlimit (space resource address)
  "Write soft and hard limits for RESOURCE at ADDRESS in SPACE, using infinity for unmodeled
resources.  Return zero or -EFAULT."
  (let ((b (make-array 16 :element-type '(unsigned-byte 8))) (infinity #xFFFFFFFFFFFFFFFF))
    (multiple-value-bind (soft hard)
        (constant-case resource
          (+rlimit-stack+ (values (* 8 1024 1024) infinity))
          (+rlimit-nofile+ (values 1024 4096))
          (t (values infinity infinity)))
      (put-u64 b 0 soft)
      (put-u64 b 8 hard))
    (if (user-write space address b) 0 (- +efault+))))

;;; Threads (D87)

(defun sys-clone (task block flags stack parent-tid child-tid tls)
  "clone: a thread with CLONE_VM and CLONE_THREAD; a child process without CLONE_VM (D89)."
  (unless (logtest flags +clone-vm+)
    (return-from sys-clone (sys-fork task block flags child-tid)))
  (unless (logtest flags +clone-thread+)
    (return-from sys-clone (- +enosys+)))             ; a process sharing memory: not yet
  (let* ((process (process-task-process task))
         (space (process-space process))
         (tid (call-with-mutex *process-lock* (lambda () (prog1 *next-pid* (incf *next-pid*)))))
         (thread (build-thread (format nil "~A ~D" (process-path process) tid) nil))
         (child (make-task process thread tid)))
    (setf (process-task-mask child) (process-task-mask task))
    (when (logtest flags +clone-child-cleartid+) (setf (process-task-clear-tid child) child-tid))
    (when (logtest flags +clone-parent-settid+) (user-write-u32 space parent-tid tid))
    (when (logtest flags +clone-child-settid+) (user-write-u32 space child-tid tid))
    (call-with-mutex *process-lock* (lambda () (push (cons thread child) *processes*)))
    (call-with-mutex (process-lock process) (lambda () (push child (process-tasks process))))
    (let ((new (%user-thread-clone space stack
                                   (if (logtest flags +clone-settls+)
                                       tls
                                       (+ (%mem-ref32 (+ block #.(djos-constants:thread-offset :fs-base))) (ash (%mem-ref32 (+ block #.(+ (djos-constants:thread-offset :fs-base) 4))) 32)))
                                   thread)))
      (cond ((eql new 0)
             (call-with-mutex *process-lock* (lambda () (setq *processes* (remove thread *processes* :key #'car))))
             (call-with-mutex (process-lock process) (lambda () (setf (process-tasks process) (remove child (process-tasks process)))))
             (- +eagain+))
            (t (setf (thread-block thread) new
                     (thread-id thread) (%mem-ref32 (+ new #xE8))
                     (process-task-block child) new)
               (when (or (process-exit-code process) (process-signal process)) (kill-task child))
               tid)))))

(defun task-exit (task code)
  "exit: TASK's thread ends (NIL); the last one to end ends the process with CODE."
  (let* ((process (process-task-process task)) (address (process-task-clear-tid task)))
    (unless (eql address 0)
      (user-write-u32 (process-space process) address 0)
      (futex-wake process address 1))
    (when (call-with-mutex (process-lock process)
                           (lambda ()
                             (setf (process-task-exited task) t)
                             (every #'process-task-exited (process-tasks process))))
      (process-end process code nil))
    nil))

;;; Futexes (D87): waiters queue in Lisp per address; each blocks on its own :WAKE word

(defun futex-dequeue (process task)
  "Remove TASK from its futex queue in PROCESS and discard the queue if it becomes empty."
  (let ((address (process-task-futex task)))
    (when address
      (setf (gethash address (process-futexes process)) (remove task (gethash address (process-futexes process))))
      (when (null (gethash address (process-futexes process))) (remhash address (process-futexes process)))
      (setf (process-task-futex task) nil))))

(defun futex-wake (process address count &optional requeue-address (requeue 0))
  "Wakes up to COUNT tasks waiting at ADDRESS, then moves up to REQUEUE of the rest to
REQUEUE-ADDRESS; returns how many it woke and moved."
  (let ((woken '()) (moved 0))
    (call-with-mutex
     (process-lock process)
     (lambda ()
       (let ((queue (gethash address (process-futexes process))))
         (do () ((not (and queue (< (length woken) count))))
           (let ((task (pop queue)))
             (setf (process-task-woken task) t (process-task-futex task) nil)
             (push task woken)))
         (when requeue-address
           (do () ((not (and queue (< moved requeue))))
             (let ((task (pop queue)))
               (setf (process-task-futex task) requeue-address)
               (setf (gethash requeue-address (process-futexes process))
                     (append (gethash requeue-address (process-futexes process)) (list task)))
               (incf moved))))
         (if queue
             (setf (gethash address (process-futexes process)) queue)
             (remhash address (process-futexes process))))))
    (dolist (task woken) (wake-task task))
    (+ (length woken) moved)))

(defun futex-wait (task block address value deadline)
  "Queue TASK only if the word at ADDRESS still matches VALUE.  Return zero on wake or a negative
errno on mismatch, fault, timeout or interruption."
  (let* ((process (process-task-process task))
         (queued (call-with-mutex
                  (process-lock process)
                  (lambda ()
                    (let ((now (user-u32 (process-space process) address)))
                      (cond ((null now) :fault)
                            ((/= now (logand value #xFFFFFFFF)) :again)
                            (t (setf (process-task-woken task) nil (process-task-futex task) address)
                               (setf (gethash address (process-futexes process))
                                     (append (gethash address (process-futexes process)) (list task)))
                               t)))))))
    (case queued
      (:fault (- +efault+))
      (:again (- +eagain+))
      (t (let ((how (task-wait block deadline (lambda () (process-task-woken task)))))
           (if (eq how :done)
               0
               (call-with-mutex (process-lock process)
                                (lambda ()
                                  (cond ((process-task-woken task) 0)   ; the wake came meanwhile: it counts
                                        (t (futex-dequeue process task)
                                           (if (eq how :timeout) (- +etimedout+) (- +eintr+))))))))))))

(defun sys-futex (task block address op value timeout address2 value3)
  "Dispatch Linux futex waits, wakes and requeues for process-local addresses.  Bitset waits use
absolute deadlines; bit masks do not filter waiters."
  (let* ((process (process-task-process task)) (space (process-space process))
         (command (logand op +futex-command+)))
    (flet ((deadline (absolute)
             (if (eql timeout 0)
                 nil
                 (let ((ns (user-timespec space timeout)))
                   (cond ((null ns) nil)
                         ((not absolute) (deadline-after ns))
                         ((logtest op +futex-clock-realtime+) (deadline-after (- ns (realtime-ns))))
                         (t (deadline-after (- ns (monotonic-ns)))))))))
      (cond ((/= 0 (logand address 3)) (- +einval+))
            (t (constant-case command
                 (+futex-wait+ (futex-wait task block address value (deadline nil)))
                 (+futex-wait-bitset+ (futex-wait task block address value (deadline t)))
                 ((+futex-wake+ +futex-wake-bitset+) (futex-wake process address (max value 0)))
                 (+futex-requeue+ (futex-wake process address (max value 0) address2 (max timeout 0)))
                 (+futex-cmp-requeue+
                  (let ((now (user-u32 space address)))
                    (cond ((null now) (- +efault+))
                          ((/= now (logand value3 #xFFFFFFFF)) (- +eagain+))
                          (t (futex-wake process address (max value 0) address2 (max timeout 0))))))
                 (t (- +enosys+))))))))

;;; Signals (D87)

(defconstant +unblockable+ (logior (ash 1 8) (ash 1 18)) "SIGKILL and SIGSTOP's bits.")

(defun default-ignored-p (signal)
  "Test for a signal ignored by default, including SIGCONT despite its separate resume effect."
  ;; SIGCHLD, SIGCONT (which continues a stopped process all the same, D92), SIGURG, SIGWINCH
  (member signal '(17 18 23 28)))

(defun %signal-update-locked (task)
  "Under the process lock, set TASK's :SIGNAL word and wake it for a pending unblocked signal or a
stopped process.  Otherwise clear the word."
  (let ((block (process-task-block task)))
    (unless (eql block 0)
      (let ((ready (or (/= 0 (logandc2 (process-task-pending task) (process-task-mask task)))
                       (process-stopped (process-task-process task)))))
        (%mem-set32 (+ block #.(djos-constants:thread-offset :signal)) (if ready 1 0))
        (when ready (wake-task task))))))

(defun signal-update (task)
  "Refresh TASK's signal notification under the process lock and wake it if attention is needed."
  (call-with-mutex (process-lock (process-task-process task)) (lambda () (%signal-update-locked task))))

(defun signal-task (task signal)
  "Sends SIGNAL to TASK: pending until it does not block it."
  (let* ((process (process-task-process task))
         ;; D92: a stop from the terminal is discarded in an orphaned group
         (discard (and (member signal '(20 21 22)) (default-action-p process signal)
                       (orphaned-group-p (process-pgid process) (process-sid process)))))
    (cond ((= signal +sigkill+) (process-end process nil +sigkill+))
          (t
           (when (= signal +sigcont+) (process-continue process))
           (call-with-mutex
            (process-lock process)
            (lambda ()
              (when (stop-signal-p signal)    ; a stop forgets a pending SIGCONT
                (dolist (k (process-tasks process)) (setf (process-task-pending k) (logandc2 (process-task-pending k) (ash 1 17)))))
              (let ((action (aref (process-actions process) signal)))
                (unless (or discard
                            (and action (eql (first action) +sig-ign+))
                            (and (or (null action) (eql (first action) +sig-dfl+)) (default-ignored-p signal)))
                  (setf (process-task-pending task) (logior (process-task-pending task) (ash 1 (1- signal))))
                  (%signal-update-locked task)))))))))

;;; Job control (D92)

(defconstant +stop-bits+ (ash #b1111 18) "The pending bits of SIGSTOP, SIGTSTP, SIGTTIN and SIGTTOU.")

(defun stop-signal-p (signal)
  "Recognize SIGSTOP, SIGTSTP, SIGTTIN and SIGTTOU as job-control stop signals."
  (member signal '(19 20 21 22)))

(defun default-action-p (process signal)
  "Test whether PROCESS uses the default disposition for SIGNAL."
  (let ((action (aref (process-actions process) signal)))
    (or (null action) (eql (first action) +sig-dfl+))))

(defun orphaned-group-p (pgid sid)
  "True when no live process of group PGID has a live parent in another group of session SID:
POSIX's orphaned process group, which nothing could continue once stopped (D92)."
  (notany (lambda (p)
            (and (= (process-pgid p) pgid) (not (process-ended-p p))
                 (let ((parent (process-parent p)))
                   (and parent (not (process-ended-p parent))
                        (/= (process-pgid parent) pgid) (= (process-sid parent) sid)))))
          (all-processes)))

(defun notify-parent (process)
  "PROCESS stopped or continued: its parent gets SIGCHLD, unless its action has SA_NOCLDSTOP, and a
wake-up for wait4."
  (let ((parent (process-parent process)))
    (when (and parent (not (process-ended-p parent)))
      (let ((action (aref (process-actions parent) +sigchld+)))
        (unless (and action (logtest (second action) +sa-nocldstop+))
          (signal-process parent +sigchld+)))
      (wake-process parent))))

(defun process-stop (process signal)
  "Stops PROCESS by SIGNAL, unless it is stopped or ended: each of its threads stops at its next
return to ring 3 or in the wait it is blocked in (D92)."
  (let ((first nil))
    (call-with-mutex (process-lock process)
                     (lambda ()
                       (unless (or (process-stopped process) (process-ended-p process))
                         (setf (process-stopped process) signal
                               (process-report process) (cons :stopped signal)
                               first t)
                         (dolist (k (process-tasks process)) (%signal-update-locked k)))))
    (when first (notify-parent process))))

(defun process-continue (process)
  "SIGCONT: PROCESS forgets its pending stop signals and, if stopped, runs again (D92)."
  (let ((was nil))
    (call-with-mutex (process-lock process)
                     (lambda ()
                       (dolist (k (process-tasks process))
                         (setf (process-task-pending k) (logandc2 (process-task-pending k) +stop-bits+)))
                       (when (process-stopped process)
                         (setf (process-stopped process) nil (process-report process) :continued was t))
                       (dolist (k (process-tasks process)) (%signal-update-locked k))))
    (when was
      (wake-process process)
      (notify-parent process))))

(defun stopped-wait (task)
  "Blocks TASK while its process is stopped: until SIGCONT or the process's end."
  (let ((block (process-task-block task)) (process (process-task-process task)))
    (do () ((or (not (process-stopped process)) (/= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :kill))))))
      (let ((seen (%mem-ref32 (+ block #.(djos-constants:thread-offset :wake)))))
        (when (and (process-stopped process) (= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :kill)))))
          (%wait-word (+ block #.(djos-constants:thread-offset :wake)) seen 100))))))

(defun job-control-point (task)
  "Where TASK would take a signal: a pending stop signal with the default action that it does not
block stops its process, and TASK waits while the process is stopped.  True when it stopped."
  (let ((process (process-task-process task)) (stop nil))
    (call-with-mutex (process-lock process)
                     (lambda ()
                       (let ((ready (logandc2 (process-task-pending task) (process-task-mask task))))
                         (dolist (signal '(19 20 21 22))
                           (when (and (logbitp (1- signal) ready) (default-action-p process signal))
                             (setf (process-task-pending task) (logandc2 (process-task-pending task) (ash 1 (1- signal))))
                             (unless stop (setq stop signal)))))))
    (when stop (process-stop process stop))
    (let ((stopped (process-stopped process)))
      (when stopped (stopped-wait task))
      (signal-update task)
      (or stop stopped))))

(defun stops-in-wait (block)
  "TASK-WAIT was interrupted: true when that was only a stop, taken here, so the wait goes on."
  (let ((task (task-of-thread (current-thread-object))))
    (and task (eql (process-task-block task) block)
         (job-control-point task)
         (= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :signal))))
         (= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :kill)))))))

(defun live-tasks (process)
  "Return PROCESS's tasks excluding those that exited or lost their kernel thread blocks."
  (remove-if (lambda (task) (or (process-task-exited task) (thread-gone-p (process-task-thread task)))) (process-tasks process)))

(defun signal-process (process signal)
  "Sends SIGNAL to PROCESS: to its first thread that does not block it, else its first thread."
  (let ((tasks (reverse (live-tasks process))))   ; the first thread first
    (when tasks
      (signal-task (or (find-if-not (lambda (task) (logbitp (1- signal) (process-task-mask task))) tasks)
                        (first tasks))
                    signal))))

(defun all-processes ()
  "The processes with a thread registered: running, or ended and not yet released."
  (call-with-mutex *process-lock*
                   (lambda () (remove-duplicates (mapcar (lambda (entry) (process-task-process (cdr entry))) *processes*)))))

(defun process-by-pid (pid)
  "Find a registered process by PID, including an ended process not yet released, or return NIL."
  (find pid (all-processes) :key #'process-pid))

(defun sys-kill (process pid signal)
  "kill: PID a process, 0 the caller's group, -1 every process, below -1 the group -PID (D89)."
  (let ((targets (cond ((= pid (process-pid process)) (list process))
                       ((> pid 0) (let ((p (process-by-pid pid))) (and p (list p))))
                       ((= pid 0) (remove (process-pgid process) (all-processes) :key #'process-pgid :test #'/=))
                       ((= pid -1) (all-processes))
                       (t (remove (- pid) (all-processes) :key #'process-pgid :test #'/=)))))
    (cond ((not (<= 0 signal 64)) (- +einval+))
          ((null targets) (- +esrch+))
          ((= signal 0) 0)
          (t (dolist (target targets) (signal-process target signal)) 0))))

;;; Processes (D89): fork, execve, wait4

(defun process-ended-p (process)
  "Return the recorded exit code or terminating signal, or NIL if neither has been recorded."
  (or (process-exit-code process) (process-signal process)))

(defun next-pid ()
  "Reserve and return the next process ID under the registry lock."
  (call-with-mutex *process-lock* (lambda () (prog1 *next-pid* (incf *next-pid*)))))

(defun sys-fork (task block flags child-tid)
  "fork, vfork and clone without CLONE_VM: a child process on a copy-on-write copy of the caller's
memory (%ADDRESS-SPACE-FORK), whose one thread returns 0 from the call; the child's pid, or a
negative errno."
  (let* ((parent (process-task-process task))
         (space (call-with-mutex (process-memory-lock parent)
                                 (lambda () (%address-space-fork (process-space parent))))))
    (if (eql space 0)
        (- +enomem+)
        (let* ((pid (next-pid))
               (thread (build-thread (format nil "~A ~D" (process-path parent) pid) nil))
               (child (make-process space (process-path parent) thread
                                     (process-output parent) (process-error-output parent)))
               (child-task (make-task child thread pid)))
          (setf (process-pid child) pid
                (process-parent child) parent
                (process-root child) (process-root parent)
                (process-exe child) (process-exe parent)
                (process-cwd child) (process-cwd parent)
                (process-umask child) (process-umask parent)
                (process-pgid child) (process-pgid parent)
                (process-sid child) (process-sid parent)
                (process-terminal child) (process-terminal parent)
                (process-break-start child) (process-break-start parent)
                (process-break child) (process-break parent)
                (process-map-next child) (process-map-next parent)
                (process-maps child) (copy-list (process-maps parent))
                (process-actions child) (copy-seq (process-actions parent))
                (process-descriptors child) (copy-seq (process-descriptors parent)))
          (maphash (lambda (fd value) (setf (gethash fd (process-cloexec child)) value)) (process-cloexec parent))
          (let ((table (process-descriptors child)))
            (dotimes (fd (length table))
              (when (aref table fd) (incf (fdes-refs (aref table fd))))))
          (setf (process-task-mask child-task) (process-task-mask task)
                (process-task-altstack-sp child-task) (process-task-altstack-sp task)
                (process-task-altstack-size child-task) (process-task-altstack-size task)
                (process-task-altstack-flags child-task) (process-task-altstack-flags task)
                (process-tasks child) (list child-task))
          (when (logtest flags +clone-child-cleartid+) (setf (process-task-clear-tid child-task) child-tid))
          (when (logtest flags +clone-child-settid+)
            (let ((*demand-process* child)) (user-write-u32 space child-tid pid)))
          (call-with-mutex *process-lock* (lambda () (push (cons thread child-task) *processes*)))
          (call-with-mutex (process-lock parent) (lambda () (push child (process-children parent))))
          (let ((new (%user-thread-clone space 0 (+ (%mem-ref32 (+ block #.(djos-constants:thread-offset :fs-base))) (ash (%mem-ref32 (+ block #.(+ (djos-constants:thread-offset :fs-base) 4))) 32))
                                         thread)))
            (cond ((eql new 0)
                   (call-with-mutex *process-lock* (lambda () (setq *processes* (remove thread *processes* :key #'car))))
                   (call-with-mutex (process-lock parent)
                                    (lambda () (setf (process-children parent) (remove child (process-children parent)))))
                   (process-close-all child)
                   (%address-space-free space)
                   (- +eagain+))
                  (t (setf (thread-block thread) new
                           (thread-id thread) (%mem-ref32 (+ new #xE8))
                           (process-task-block child-task) new)
                     pid)))))))

(defun user-strings (space address)
  "The strings of the NULL-terminated array of string pointers at ADDRESS (argv, envp), or :FAULT."
  (if (= address 0)
      '()
      (do ((i 0 (1+ i)) (strings '()))
          ((> i 4096) :fault)
        (let ((pointer (user-u64 space (+ address (* 8 i)))))
          (cond ((null pointer) (return :fault))
                ((= pointer 0) (return (nreverse strings)))
                (t (let ((string (user-string space pointer 131072)))
                     (unless string (return :fault))
                     (push string strings))))))))

(defun sys-execve (task frame block view arguments environment)
  "execve (D89): the program at VIEW (a path in the process's root) replaces the process's, on the
calling thread, which returns to ring 3 at its start; a negative errno while the old program goes
on.  A \"#!\" script runs its interpreter."
  (let* ((process (process-task-process task))
         (root (process-root process))
         (exe view)
         (bytes (path-file-octets (real-path root view))))
    (cond ((path-directory-p (real-path root view)) (return-from sys-execve (- +eacces+)))
          ((null bytes) (return-from sys-execve (- +enoent+))))
    ;; #!interpreter [argument]
    (when (and (> (length bytes) 2) (= (aref bytes 0) 35) (= (aref bytes 1) 33))
      (let* ((end (or (position 10 bytes :end (min (length bytes) 256)) (min (length bytes) 256)))
             (line (string-trim '(#\Space #\Tab #\Return) (map 'string #'code-char (subseq bytes 2 end))))
             (space (position-if (lambda (c) (member c '(#\Space #\Tab))) line))
             (interpreter (if space (subseq line 0 space) line))
             (argument (and space (string-trim '(#\Space #\Tab) (subseq line space)))))
        (setq exe (normalize-path interpreter (process-cwd process))
              arguments (append (list interpreter) (and argument (string/= argument "") (list argument))
                                (list view) (rest arguments))
              bytes (path-file-octets (real-path root exe)))
        (unless bytes (return-from sys-execve (- +enoent+)))))
    (let ((space (address-space-create)))
      (when (eql space 0) (return-from sys-execve (- +enomem+)))
      (multiple-value-bind (start rsp top maps)
          (handler-case (let ((*demand-process* nil)) ; its pages are mapped as it writes them
                          (prepare-image space root bytes (or (first arguments) exe) exe (rest arguments) environment
                                          (real-path root exe)))
            (error () (%address-space-free space) (return-from sys-execve (- +enoexec+))))
        ;; no way back from here: the other threads end, the process takes the new image
        (let ((old (process-space process))
              (others (remove task (process-tasks process))))
          (dolist (other others) (setf (process-task-exited other) t) (kill-task other))
          (call-with-mutex
           (process-memory-lock process)
           (lambda ()
             (setf (process-space process) space
                   (process-maps process) maps
                   (process-break-start process) (page-up top)
                   (process-break process) (page-up top)
                   (process-map-next process) #x100000000000
                   (process-exe process) exe
                   (process-path process) exe)))
          (call-with-mutex
           (process-lock process)
           (lambda ()
             ;; caught signals go back to their defaults; ignored ones stay ignored
             (let ((actions (process-actions process)))
               (dotimes (i (length actions))
                 (let ((action (aref actions i)))
                   (unless (and action (eql (first action) +sig-ign+)) (setf (aref actions i) nil)))))
             (setf (process-tasks process) (list task))))
          (setf (process-task-clear-tid task) 0 (process-task-altstack-sp task) 0 (process-task-altstack-size task) 0
                (process-task-altstack-flags task) +ss-disable+)
          (let ((closing '()))
            (maphash (lambda (fd value) (declare (ignore value)) (push fd closing)) (process-cloexec process))
            (dolist (fd closing) (fd-close process fd)))
          ;; the thread: the new address space (loaded at its next return to ring 3), registers,
          ;; x87/SSE state and FS base
          (%frame-set block #.(djos-constants:thread-offset :cr3) space)
          (%frame-set block #.(djos-constants:thread-offset :fs-base) 0)
          (dolist (offset '#.(mapcar #'djos-constants:frame-offset '(:rax :rcx :rdx :rbx :rbp :rsi :rdi :r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15))) (%frame-set frame offset 0))
          (%frame-set frame #.(djos-constants:frame-offset :rip) start)
          (%frame-set frame #.(djos-constants:frame-offset :rflags) #x202)
          (%frame-set frame #.(djos-constants:frame-offset :rsp) rsp)
          (let ((image (- block #.djos-constants:+user-fxsave-bytes+)))
            (dotimes (i #.(/ djos-constants:+user-fxsave-bytes+ 4)) (%mem-set32 (+ image (* 4 i)) 0))
            (%mem-set32 image #x37F)                        ; FCW
            (%mem-set32 (+ image 24) #x1F80))               ; MXCSR
          ;; the old address space, once no thread runs in it
          (if (every (lambda (other) (thread-gone-p (process-task-thread other))) others)
              (%address-space-free old)
              (make-thread (lambda ()
                             (do () ((every (lambda (other) (thread-gone-p (process-task-thread other))) others))
                               (sleep 1/100))
                             (%address-space-free old))
                           :name "execve: old address space"))
          0)))))

(defun sys-wait4 (task pid status-address options)
  "wait4: a child that ended (PID -1 any, a pid, 0 the caller's group, below -1 the group -PID),
released, its status written Linux's way, or under WUNTRACED/WCONTINUED one that stopped or
continued (D92); 0 with WNOHANG while none has; -ECHILD without one."
  (let* ((process (process-task-process task)) (space (process-space process)))
    (flet ((reportable (child)
             (let ((report (process-report child)))
               (or (and (consp report) (logtest options +wuntraced+))
                   (and (eq report :continued) (logtest options +wcontinued+)))))
           (candidates ()
             (remove-if-not (lambda (child)
                              (cond ((> pid 0) (= (process-pid child) pid))
                                    ((= pid -1) t)
                                    ((= pid 0) (= (process-pgid child) (process-pgid process)))
                                    (t (= (process-pgid child) (- pid)))))
                            (process-children process))))
      (do () (nil)
        (let* ((all (call-with-mutex (process-lock process) #'candidates))
               (ended (find-if #'process-ended-p all))
               (reported (and (not ended) (find-if #'reportable all))))
          (cond ((null all) (return (- +echild+)))
                (reported
                 ;; WUNTRACED, WCONTINUED (D92): reported once, not reaped
                 (let ((report nil))
                   (call-with-mutex (process-lock reported)
                                    (lambda () (when (reportable reported)
                                                 (setq report (process-report reported))
                                                 (setf (process-report reported) nil))))
                   (when report
                     (return
                       (if (or (= status-address 0)
                               (user-write-u32 space status-address
                                                (if (consp report) (logior (ash (cdr report) 8) #x7F) #xFFFF)))
                           (process-pid reported)
                           (- +efault+))))))
                (ended
                 (process-wait ended)
                 (call-with-mutex (process-lock process)
                                  (lambda () (setf (process-children process) (remove ended (process-children process)))))
                 (return
                   (if (or (= status-address 0)
                           (user-write-u32 space status-address
                                            (if (process-exit-code ended)
                                                (ash (logand (process-exit-code ended) 255) 8)
                                                (logand (process-signal ended) 127))))
                       (process-pid ended)
                       (- +efault+))))
                ((logtest options +wnohang+) (return 0))
                ((eq (task-wait (process-task-block task) nil
                                 (lambda () (some (lambda (child) (or (process-ended-p child) (reportable child))) all)))
                     :interrupted)
                 (return (- +eintr+)))))))))

(defun sys-setpgid (process pid pgid)
  "Set the group of PROCESS or one of its children.  PID zero selects PROCESS and PGID zero uses
the selected process's PID."
  (let ((target (cond ((or (= pid 0) (= pid (process-pid process))) process)
                      (t (find pid (process-children process) :key #'process-pid)))))
    (cond ((null target) (- +esrch+))
          ((< pgid 0) (- +einval+))
          (t (setf (process-pgid target) (if (= pgid 0) (process-pid target) pgid)) 0))))

(defun sys-tgkill (process tgid tid signal)
  "Send SIGNAL to live thread TID in PROCESS after checking TGID if supplied.  Signal zero only
checks the target."
  (let ((task (find tid (live-tasks process) :key #'process-task-tid)))
    (cond ((or (null task) (and tgid (/= tgid (process-pid process)))) (- +esrch+))
          ((not (<= 0 signal 64)) (- +einval+))
          ((= signal 0) 0)
          (t (signal-task task signal) 0))))

(defun sys-sigaction (task signal new old)
  "Report the previous disposition at OLD and install the one at NEW when those addresses are
nonzero.  Drop pending instances of a newly ignored signal."
  (let* ((process (process-task-process task)) (space (process-space process)))
    (cond ((not (<= 1 signal 64)) (- +einval+))
          ((and (/= new 0) (member signal '(9 19))) (- +einval+))
          (t (let ((previous (aref (process-actions process) signal)))
               (when (/= old 0)
                 (let ((b (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
                   (when previous
                     (let ((i 0))
                       (dolist (value previous) (put-u64 b (* 8 i) value) (incf i))))
                   (unless (user-write space old b) (return-from sys-sigaction (- +efault+)))))
               (when (/= new 0)
                 (let ((b (user-read space new 32)))
                   (unless b (return-from sys-sigaction (- +efault+)))
                   (let ((action (list (u64 b 0) (u64 b 8) (u64 b 16) (logandc2 (u64 b 24) +unblockable+))))
                     (call-with-mutex
                      (process-lock process)
                      (lambda ()
                        (setf (aref (process-actions process) signal) (if (eql (first action) +sig-dfl+) nil action))
                        ;; ignored now: whatever is pending is dropped
                        (when (or (eql (first action) +sig-ign+)
                                  (and (eql (first action) +sig-dfl+) (default-ignored-p signal)))
                          (dolist (other (process-tasks process))
                            (setf (process-task-pending other) (logandc2 (process-task-pending other) (ash 1 (1- signal)))))))))))
               0)))))

(defun sys-sigprocmask (task how new old)
  "Optionally save TASK's mask at OLD, then block, unblock or replace signals from NEW according to
HOW.  SIGKILL and SIGSTOP remain unblocked."
  (let ((space (process-space (process-task-process task))))
    (when (/= old 0)
      (let ((b (make-array 8 :element-type '(unsigned-byte 8))))
        (put-u64 b 0 (process-task-mask task))
        (unless (user-write space old b) (return-from sys-sigprocmask (- +efault+)))))
    (if (= new 0)
        0
        (let ((set (user-u64 space new)))
          (cond ((null set) (- +efault+))
                ((not (<= +sig-block+ how +sig-setmask+)) (- +einval+))
                (t (let ((set (logand set #xFFFFFFFFFFFFFFFF)))
                     (call-with-mutex
                      (process-lock (process-task-process task))
                      (lambda ()
                        (setf (process-task-mask task)
                              (logandc2 (constant-case how
                                          (+sig-block+ (logior (process-task-mask task) set))
                                          (+sig-unblock+ (logandc2 (process-task-mask task) set))
                                          (t set))
                                        +unblockable+))
                        (%signal-update-locked task))))
                   0))))))

(defun sys-sigsuspend (task block mask)
  "rt_sigsuspend (D89): waits under MASK for a signal; the handler's frame records the mask from
before, which its sigreturn restores.  -EINTR, or -EFAULT when MASK could not be read (NIL)."
  (if (null mask)
      (- +efault+)
      (progn
        (call-with-mutex (process-lock (process-task-process task))
                         (lambda ()
                           (setf (process-task-saved-mask task) (process-task-mask task)
                                 (process-task-mask task) (logandc2 mask +unblockable+))
                           (%signal-update-locked task)))
        (task-wait block nil (lambda () nil))
        (- +eintr+))))

(defun on-altstack-p (task sp)
  "Test whether SP lies on TASK's enabled alternate signal stack, including its initial top."
  (and (/= (process-task-altstack-flags task) +ss-disable+)
       (< (process-task-altstack-sp task) sp (+ (process-task-altstack-sp task) (process-task-altstack-size task) 1))))

(defun altstack-bytes (task sp)
  "stack_t for TASK's alternate stack as SP sees it."
  (let ((b (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u64 b 0 (process-task-altstack-sp task))
    (put-u32 b 8 (cond ((on-altstack-p task sp) +ss-onstack+)
                        ((= (process-task-altstack-flags task) +ss-disable+) +ss-disable+)
                        (t 0)))
    (put-u64 b 16 (process-task-altstack-size task))
    b))

(defun sys-sigaltstack (task frame new old)
  "Query or change TASK's alternate signal stack using user stack_t records.  Refuse changes while
running on that stack."
  (let ((space (process-space (process-task-process task))) (sp (%frame-word frame #.(djos-constants:frame-offset :rsp))))
    (when (and (/= old 0) (not (user-write space old (altstack-bytes task sp))))
      (return-from sys-sigaltstack (- +efault+)))
    (if (= new 0)
        0
        (let ((b (user-read space new 24)))
          (cond ((null b) (- +efault+))
                ((on-altstack-p task sp) (- +eperm+))
                ((logtest (little-endian-u32 b 8) +ss-disable+)
                 (setf (process-task-altstack-flags task) +ss-disable+ (process-task-altstack-sp task) 0 (process-task-altstack-size task) 0)
                 0)
                ((< (u64 b 16) 2048) (- +enomem+))
                (t (setf (process-task-altstack-sp task) (u64 b 0)
                         (process-task-altstack-size task) (u64 b 16)
                         (process-task-altstack-flags task) 0)
                   0))))))

;; struct sigcontext's general registers, in its order, as offsets in the kernel's frame: R8-R15,
;; RDI, RSI, RBP, RBX, RDX, RAX, RCX, RSP, RIP, RFLAGS
(defparameter *sigcontext-registers* '#.(mapcar #'djos-constants:frame-offset
                   '(:r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15 :rdi :rsi :rbp :rbx :rdx :rax :rcx :rsp :rip :rflags))
  "Offsets in the kernel frame ordered as the general registers and flags in Linux sigcontext.")

(defun fxsave-image (block)
  "The 512 bytes of ring 3's x87/SSE state, saved at the top of the thread's kernel stack."
  (let ((b (make-array #.djos-constants:+user-fxsave-bytes+ :element-type '(unsigned-byte 8))))
    (dotimes (i #.(/ djos-constants:+user-fxsave-bytes+ 4) b)
      (put-u32 b (* 4 i) (%mem-ref32 (+ (- block #.djos-constants:+user-fxsave-bytes+) (* 4 i)))))))

(defun push-signal-frame (task frame block signal action code address)
  "Builds Linux's rt_sigframe for SIGNAL on TASK's stack (its alternate stack for SA_ONSTACK) and
points the frame at the handler of ACTION; T, or NIL (and the process ends) when the stack cannot
take it."
  (destructuring-bind (handler flags restorer mask) action
    (let* ((process (process-task-process task))
           (space (process-space process))
           (rsp (%frame-word frame #.(djos-constants:frame-offset :rsp)))
           (alternate (and (logtest flags +sa-onstack+) (/= (process-task-altstack-flags task) +ss-disable+)
                           (not (on-altstack-p task rsp))))
           (top (if alternate (+ (process-task-altstack-sp task) (process-task-altstack-size task)) (- rsp 128)))
           (fpstate (logandc2 (- top #.djos-constants:+user-fxsave-bytes+) 63))
           (start (- (logandc2 (- fpstate 440) 15) 8))
           (b (make-array 440 :element-type '(unsigned-byte 8) :initial-element 0))
           (vector (%mem-ref32 (+ block #.(djos-constants:thread-offset :fault)))))
      (put-u64 b 0 restorer)                                  ; the handler's return address
      (put-u64 b 8 6)                                         ; uc_flags: UC_SIGCONTEXT_SS, UC_STRICT_RESTORE_SS
      (replace b (altstack-bytes task rsp) :start1 24)        ; uc_stack
      (let ((i 0))
        (dolist (offset *sigcontext-registers*)
          (put-u64 b (+ 48 (* 8 i)) (%frame-word frame offset))
          (incf i)))
      (put-u64 b (+ 48 144) (logior (%frame-word frame #.(djos-constants:frame-offset :cs)) (ash (%frame-word frame #.(djos-constants:frame-offset :ss)) 48)))
      (put-u64 b (+ 48 152) (if (= code +si-kernel+) 0 (%frame-word block #.(djos-constants:thread-offset :fault-code))))   ; err
      (put-u64 b (+ 48 160) (if (= code +si-kernel+) 0 vector))                       ; trapno
      (put-u64 b (+ 48 168) (or (process-task-saved-mask task) (process-task-mask task)))     ; oldmask
      (put-u64 b (+ 48 176) address)                                           ; cr2
      (put-u64 b (+ 48 184) fpstate)
      (put-u64 b 304 (or (process-task-saved-mask task) (process-task-mask task))) ; uc_sigmask: sigreturn restores it
      (put-u32 b 312 signal)                                  ; siginfo: si_signo, si_errno, si_code
      (put-u32 b 320 (ldb (byte 32 0) code))
      (put-u64 b 328 address)                                 ; si_addr, or si_pid and si_uid
      (unless (and (user-write space start b) (user-write space fpstate (fxsave-image block)))
        (process-end process nil +sigsegv+)
        (return-from push-signal-frame nil))
      (%frame-set frame #.(djos-constants:frame-offset :rip) handler)
      (%frame-set frame #.(djos-constants:frame-offset :rsp) start)
      (%frame-set frame #.(djos-constants:frame-offset :rdi) signal)
      (%frame-set frame #.(djos-constants:frame-offset :rsi) (+ start 312))
      (%frame-set frame #.(djos-constants:frame-offset :rdx) (+ start 8))
      (%frame-set frame #.(djos-constants:frame-offset :rax) 0)
      (%frame-set frame #.(djos-constants:frame-offset :rflags) (logior #x202 (logandc2 (%frame-word frame #.(djos-constants:frame-offset :rflags)) #x40500)))   ; no DF, TF or AC
      (call-with-mutex
       (process-lock process)
       (lambda ()
         (setf (process-task-saved-mask task) nil)                       ; in the frame now
         (setf (process-task-mask task)
               (logandc2 (logior (process-task-mask task) mask
                                 (if (logtest flags +sa-nodefer+) 0 (ash 1 (1- signal))))
                         +unblockable+))
         (when (logtest flags +sa-resethand+)
           (setf (aref (process-actions process) signal) nil))
         (%signal-update-locked task)))
      t)))

(defun deliver-signal (task frame block)
  "The kernel's return to ring 3 found TASK's :SIGNAL word set: the lowest signal it does not block
goes to its handler (T), is dropped (T), or ends the process (NIL)."
  (let* ((process (process-task-process task)) (signal nil) (action nil))
    (job-control-point task)
    (call-with-mutex
     (process-lock process)
     (lambda ()
       (let ((ready (logandc2 (process-task-pending task) (process-task-mask task))))
         (unless (zerop ready)
           (setq signal (integer-length (logand ready (- ready))))
           (setf (process-task-pending task) (logandc2 (process-task-pending task) (ash 1 (1- signal))))
           (setq action (aref (process-actions process) signal))))
       (%signal-update-locked task)))
    (unless (and signal action (not (member (first action) '(0 1))))
      ;; no handler runs: a mask rt_sigsuspend replaced comes back now (D89)
      (call-with-mutex (process-lock process)
                       (lambda ()
                         (when (process-task-saved-mask task)
                           (setf (process-task-mask task) (process-task-saved-mask task) (process-task-saved-mask task) nil)
                           (%signal-update-locked task)))))
    (cond ((null signal) t)
          ((and action (eql (first action) +sig-ign+)) t)
          ((and (stop-signal-p signal) (or (null action) (eql (first action) +sig-dfl+)))
           (process-stop process signal)
           (stopped-wait task)
           t)
          ((or (null action) (eql (first action) +sig-dfl+))
           (if (default-ignored-p signal) t (progn (process-end process nil signal) nil)))
          (t (%mem-set32 (+ block #.(djos-constants:thread-offset :fault)) 0)
             ;; from this process
             (push-signal-frame task frame block signal action (ldb (byte 32 0) +si-tkill+) (process-pid process))))))

(defun sys-sigreturn (task frame block)
  "rt_sigreturn: the registers, signal mask, alternate stack and x87/SSE state the signal frame at
the stack pointer saved, the handler's changes included.  The frame's vector slot tells the kernel
to keep RAX as restored."
  (let* ((process (process-task-process task)) (space (process-space process))
         (uc (%frame-word frame #.(djos-constants:frame-offset :rsp)))
         (b (user-read space uc 304)))
    (unless b
      (process-end process nil +sigsegv+)
      (return-from sys-sigreturn nil))
    (let ((i 0))
      (dolist (offset *sigcontext-registers*)
        (unless (= offset 152)
          (%frame-set frame offset (u64 b (+ 40 (* 8 i)))))
        (incf i)))
    ;; RFLAGS: the bits a program may change (CF PF AF ZF SF TF DF OF AC), IF on
    (%frame-set frame #.(djos-constants:frame-offset :rflags) (logior #x202 (logand (u64 b (+ 40 (* 8 17))) #x40DD5)))
    (let ((fpstate (u64 b (+ 40 184))))
      (unless (eql fpstate 0)
        (let ((image (user-read space fpstate #.djos-constants:+user-fxsave-bytes+)))
          (unless image
            (process-end process nil +sigsegv+)
            (return-from sys-sigreturn nil))
          (put-u32 image 24 (logand (little-endian-u32 image 24) #xFFFF))   ; MXCSR: no reserved bit, or FXRSTOR faults
          (put-u32 image 28 0)
          (dotimes (i #.(/ djos-constants:+user-fxsave-bytes+ 4))
            (%mem-set32 (+ (- block #.djos-constants:+user-fxsave-bytes+) (* 4 i)) (little-endian-u32 image (* 4 i)))))))
    (call-with-mutex
     (process-lock process)
     (lambda ()
       (setf (process-task-mask task) (logandc2 (u64 b 296) +unblockable+))
       (%signal-update-locked task)))
    (unless (on-altstack-p task (%frame-word frame #.(djos-constants:frame-offset :rsp)))
      (if (logtest (little-endian-u32 b 24) +ss-disable+)
          (setf (process-task-altstack-flags task) +ss-disable+)
          (when (>= (u64 b 32) 2048)
            (setf (process-task-altstack-sp task) (u64 b 16) (process-task-altstack-size task) (u64 b 32)
                  (process-task-altstack-flags task) 0))))
    (%frame-set frame #.(djos-constants:frame-offset :vector) +process-frame-sigreturn+)
    t))

;;; The console as a terminal (D91): termios, a line discipline run by an input thread while a
;;; program holds the console, and reads that block on the task's wake word

(defun tty-default-cc ()
  "Linux's default c_cc: VINTR ^C, VQUIT ^\\, VERASE DEL, VKILL ^U, VEOF ^D, VMIN 1, VSTART ^Q,
VSTOP ^S, VSUSP ^Z, VREPRINT ^R, VDISCARD ^O, VWERASE ^W, VLNEXT ^V."
  (let ((cc (make-array 19 :element-type '(unsigned-byte 8) :initial-element 0)))
    (do ((pairs '(0 3 1 28 2 127 3 21 4 4 6 1 8 17 9 19 10 26 12 18 13 15 14 23 15 22) (cddr pairs)))
        ((null pairs) cc)
      (setf (aref cc (first pairs)) (second pairs)))))

(defstruct (tty (:constructor make-tty ()) (:copier nil))
  "The console terminal's termios settings, dimensions, job control state and line discipline buffers."
  ;; Linux's defaults: ICRNL IXON; OPOST ONLCR; B38400 CS8 CREAD; ISIG ICANON ECHO ECHOE ECHOK
  ;; IEXTEN ECHOCTL ECHOKE
  (iflag #x500) (oflag #x5) (cflag #xBF) (lflag #x8A3B)
  (cc (tty-default-cc))
  (rows 24) (columns 80)
  (pgrp 0) (sid 0)                      ; the foreground process group and the session
  (line '())                            ; the canonical line being edited, its bytes last first
  (queue '())                           ; what readers take: octet vectors and :EOF, first first
  (waiters '())                         ; the tasks blocked on it
  (leader nil)                          ; the process holding the console: input runs while it lives
  (lock (make-mutex :name "terminal")))

(defvar *console-tty* nil "The console's TTY, made when a program first holds it (D91).")

(defun console-tty ()
  "Return the shared console terminal, creating it on first use."
  (or *console-tty* (setq *console-tty* (make-tty))))

(defun console-held? ()
  "True while a program holds the console's terminal: its input thread then owns the keyboards,
and the listener's reader must not take bytes meant for the program."
  (let ((leader (and *console-tty* (tty-leader *console-tty*))))
    (and leader (not (process-ended-p leader)))))
(defun tty-wake (terminal)
  "Wake all tasks on TERMINAL's waiter list so they can recheck input availability."
  (dolist (task (call-with-mutex (tty-lock terminal) (lambda () (tty-waiters terminal))))
    (wake-task task)))

(defun tty-echo (bytes)
  "Writes BYTES (a list of octets) on the console, as the terminal's echo."
  (when bytes
    (call-with-mutex *output-lock* (lambda () (dolist (b bytes) (console-output-byte b))))))

(defun tty-signal (terminal signal)
  "Sends SIGNAL to every live process of the terminal's foreground process group."
  (let ((pgrp (tty-pgrp terminal)))
    (dolist (p (all-processes))
      (when (and (= (process-pgid p) pgrp) (not (process-ended-p p)))
        (signal-process p signal)))))

(defun tty-input (terminal byte)
  "One byte typed on the console, through the line discipline (D91): ICRNL, the signal characters
under ISIG, editing and lines under ICANON, else the byte as it is; echoed under ECHO."
  (let* ((iflag (tty-iflag terminal)) (lflag (tty-lflag terminal)) (cc (tty-cc terminal))
         (echo-on (logtest lflag +echo+)) (echo '()) (signal nil))
    (flet ((is (index) (and (/= (aref cc index) 0) (= byte (aref cc index))))
           (show (b)                     ; a byte as echoed: ^X for a control character under ECHOCTL
             (if (and (< b 32) (/= b 9) (/= b 10) (logtest lflag +echoctl+)) (list 94 (+ b 64)) (list b))))
      (cond ((and (= byte 13) (logtest iflag +igncr+)) (setq byte nil))
            ((and (= byte 13) (logtest iflag +icrnl+)) (setq byte 10))
            ((and (= byte 10) (logtest iflag +inlcr+)) (setq byte 13)))
      (when byte
        (call-with-mutex
         (tty-lock terminal)
         (lambda ()
           (flet ((deliver (item) (setf (tty-queue terminal) (append (tty-queue terminal) (list item))))
                  (line () (coerce (reverse (tty-line terminal)) '(simple-array (unsigned-byte 8) (*)))))
             (cond ((and (logtest lflag +isig+) (or (is +vintr+) (is +vquit+) (is +vsusp+)))
                    (setq signal (cond ((is +vintr+) +sigint+) ((is +vquit+) +sigquit+) (t +sigtstp+)))
                    (unless (logtest lflag +noflsh+) (setf (tty-line terminal) '()))
                    (when echo-on (setq echo (show byte))))
                   ((not (logtest lflag +icanon+))                                 ; raw
                    (deliver (make-array 1 :element-type '(unsigned-byte 8) :initial-element byte))
                    (when echo-on (setq echo (show byte))))
                   ((or (is +verase+) (= byte 8))
                    (when (tty-line terminal)
                      (let ((b (pop (tty-line terminal))))
                        (when echo-on
                          (setq echo (if (and (< b 32) (logtest lflag +echoctl+)) '(8 8 32 32 8 8) '(8 32 8)))))))
                   ((or (is +vkill+) (is +vwerase+))
                    ;; VKILL erases the line; VWERASE the spaces before the cursor, then the word
                    (let ((word (is +vwerase+)) (seen-word nil))
                      (do () ((or (null (tty-line terminal))
                                  (and word seen-word (= (first (tty-line terminal)) 32))))
                        (when (/= (pop (tty-line terminal)) 32) (setq seen-word t))
                        (when echo-on (setq echo (append echo '(8 32 8)))))))
                   ((is +veof+)
                    (deliver (if (tty-line terminal) (line) :eof))
                    (setf (tty-line terminal) '()))
                   ((or (= byte 10) (is +veol+) (is +veol2+))                     ; a line's end
                    (push byte (tty-line terminal))
                    (deliver (line))
                    (setf (tty-line terminal) '())
                    (when (or echo-on (logtest lflag +echonl+)) (setq echo (list 10))))
                   (t (push byte (tty-line terminal))
                      (when echo-on (setq echo (show byte))))))))
        (tty-echo echo)
        (when signal (tty-signal terminal signal))
        (tty-wake terminal)))))

(defun tty-run-input (terminal)
  "The terminal's input thread: the console's bytes through TTY-INPUT while the process that
holds the console lives.  It polls as CONSOLE-READ-BYTE does, waking at least every 10 ticks to
look whether that process ended, so it never takes a byte meant for the listener."
  (let ((leader (tty-leader terminal)))
    (do () ((or (null leader) (process-ended-p leader)))
      (let ((flag *console-event-flag*))
        (when flag (%mem-set32 (car flag) (logand (%mem-ref32 (car flag)) (lognot (cdr flag))))))
      (let* ((word (interrupt-counter-address *console-vector*))
             (seen (%mem-ref32 word))
             (b (input-poll)))
        (if (>= b 0) (tty-input terminal b) (%wait-word word seen 10))))))

(defun tty-attach (terminal process)
  "Makes PROCESS hold the console's TERMINAL: the leader of its session, its group the foreground,
the terminal's modes back to Linux's defaults and nothing typed pending; then starts its input
thread, which it returns."
  (call-with-mutex (tty-lock terminal)
                   (lambda ()
                     (let ((fresh (make-tty)))
                       (setf (tty-iflag terminal) (tty-iflag fresh)
                             (tty-oflag terminal) (tty-oflag fresh)
                             (tty-cflag terminal) (tty-cflag fresh)
                             (tty-lflag terminal) (tty-lflag fresh)
                             (tty-cc terminal) (tty-cc fresh)))
                     (setf (tty-pgrp terminal) (process-pgid process)
                           (tty-sid terminal) (process-sid process)
                           (tty-line terminal) '()
                           (tty-queue terminal) '()
                           (tty-leader terminal) process)))
  (setf (process-terminal process) terminal)
  (make-thread (lambda () (tty-run-input terminal)) :name "terminal input"))

(defun tty-available (terminal)
  "The bytes a read could take now (FIONREAD): the first line, canonical, else all."
  (let ((queue (tty-queue terminal)))
    (if (logtest (tty-lflag terminal) +icanon+)
        (if (vectorp (first queue)) (length (first queue)) 0)
        (let ((n 0)) (dolist (item queue n) (if (vectorp item) (incf n (length item)) (return n)))))))

(defun tty-read (process task terminal address count nonblock)
  "read of the terminal (D91): canonical, from one line; raw, what there is up to COUNT bytes, at
least one.  End of file once for VEOF on an empty line; else it waits, and a signal interrupts it.
A process outside the foreground group stops by SIGTTIN first (D92)."
  (do () (nil)
    (let ((bytes nil) (eof nil) (check (tty-background-read process task terminal)))
     (cond
      ((integerp check) (return check))
      ((eq check :again))
      (t
      (call-with-mutex
       (tty-lock terminal)
       (lambda ()
         (let ((queue (tty-queue terminal)))
           (cond ((null queue))
                 ((eq (first queue) :eof) (pop (tty-queue terminal)) (setq eof t))
                 ((<= count 0))
                 ((logtest (tty-lflag terminal) +icanon+)
                  (let ((chunk (first queue)))
                    (if (<= (length chunk) count)
                        (setq bytes chunk queue (rest queue))
                        (setq bytes (octet-subseq chunk 0 count)
                              queue (cons (octet-subseq chunk count (length chunk)) (rest queue))))
                    (setf (tty-queue terminal) queue)))
                 (t (let ((taken '()) (n 0))
                      (do () ((or (null queue) (not (vectorp (first queue))) (>= n count)))
                        (let ((chunk (pop queue)))
                          (if (<= (+ n (length chunk)) count)
                              (progn (push chunk taken) (incf n (length chunk)))
                              (progn (push (octet-subseq chunk 0 (- count n)) taken)
                                     (push (octet-subseq chunk (- count n) (length chunk)) queue)
                                     (setq n count)))))
                      (setf (tty-queue terminal) queue)
                      (setq bytes (let ((out (make-array n :element-type '(unsigned-byte 8))) (at 0))
                                    (dolist (chunk (nreverse taken) out)
                                      (replace out chunk :start1 at)
                                      (incf at (length chunk)))))))))))
      (cond (bytes (return (if (user-write (process-space process) address bytes) (length bytes) (- +efault+))))
            ((or eof (<= count 0)) (return 0))
            (nonblock (return (- +eagain+)))
            (t (call-with-mutex (tty-lock terminal) (lambda () (push task (tty-waiters terminal))))
               (let ((outcome (unwind-protect (task-wait (process-task-block task) nil
                                                          (lambda () (or (tty-queue terminal)
                                                                         (tty-background-p process terminal))))
                                (call-with-mutex (tty-lock terminal)
                                                 (lambda () (setf (tty-waiters terminal)
                                                                  (remove task (tty-waiters terminal) :count 1)))))))
                 (when (eq outcome :interrupted) (return (- +eintr+)))))))))))

(defun tty-background-p (process terminal)
  "Test whether TERMINAL controls PROCESS but its foreground group differs from PROCESS's group."
  (and (eq (process-terminal process) terminal) (/= (process-pgid process) (tty-pgrp terminal))))

(defun tty-background-read (process task terminal)
  "NIL when PROCESS may read TERMINAL now; else SIGTTIN goes to its group and the stop is taken
here (:AGAIN, when continued), or what the read returns: -EIO when SIGTTIN is ignored or blocked
or the group is orphaned (D92)."
  (cond ((not (tty-background-p process terminal)) nil)
        ((or (let ((action (aref (process-actions process) +sigttin+))) (and action (eql (first action) +sig-ign+)))
             (logbitp 20 (process-task-mask task))                     ; SIGTTIN's
             (orphaned-group-p (process-pgid process) (process-sid process)))
         (- +eio+))
        (t (sys-kill process (- (process-pgid process)) +sigttin+)
           (if (and (default-action-p process +sigttin+) (job-control-point task)
                    (= 0 (%mem-ref32 (+ (process-task-block task) #x64)))
                    (= 0 (%mem-ref32 (+ (process-task-block task) #x7C))))
               :again
               (- +eintr+)))))

(defun tty-termios (terminal)
  "Linux's struct termios (36 bytes) of TERMINAL."
  (let ((b (make-array 36 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u32 b 0 (tty-iflag terminal))
    (put-u32 b 4 (tty-oflag terminal))
    (put-u32 b 8 (tty-cflag terminal))
    (put-u32 b 12 (tty-lflag terminal))
    (replace b (tty-cc terminal) :start1 17)
    b))

(defun tty-set-termios (terminal b flush)
  "Takes TERMINAL's modes from the struct termios B; FLUSH drops what was typed and not read.  A
line being edited goes to readers when canonical mode ends."
  (call-with-mutex (tty-lock terminal)
                   (lambda ()
                     (setf (tty-iflag terminal) (little-endian-u32 b 0)
                           (tty-oflag terminal) (little-endian-u32 b 4)
                           (tty-cflag terminal) (little-endian-u32 b 8)
                           (tty-lflag terminal) (little-endian-u32 b 12)
                           (tty-cc terminal) (octet-subseq b 17 36))
                     (cond (flush (setf (tty-queue terminal) '() (tty-line terminal) '()))
                           ((and (not (logtest (little-endian-u32 b 12) +icanon+)) (tty-line terminal))
                            (setf (tty-queue terminal)
                                  (append (tty-queue terminal)
                                          (list (coerce (reverse (tty-line terminal))
                                                        '(simple-array (unsigned-byte 8) (*)))))
                                  (tty-line terminal) '())))))
  (tty-wake terminal)
  0)

(defun tty-ioctl (process terminal request argument)
  "ioctl of a descriptor that is the terminal (D91)."
  (let ((space (process-space process)))
    (flet ((put (b) (if (user-write space argument b) 0 (- +efault+))))
      (constant-case request
        (+tcgets+ (put (tty-termios terminal)))
        ((+tcsets+ +tcsetsw+ +tcsetsf+)
         (let ((b (user-read space argument 36)))
           (if b (tty-set-termios terminal b (= request +tcsetsf+)) (- +efault+))))
        (+tiocgwinsz+ (let ((b (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0)))
                         (put-u16 b 0 (tty-rows terminal))
                         (put-u16 b 2 (tty-columns terminal))
                         (put b)))
        (+tiocswinsz+ (let ((b (user-read space argument 8)))
                         (if b
                             (progn (setf (tty-rows terminal) (u16 b 0) (tty-columns terminal) (u16 b 2)) 0)
                             (- +efault+))))
        (+tiocgpgrp+ (if (user-write-u32 space argument (tty-pgrp terminal)) 0 (- +efault+)))
        (+tiocspgrp+ (let ((pgrp (user-u32 space argument)))
                        (cond ((null pgrp) (- +efault+))
                              (t (setf (tty-pgrp terminal) pgrp) 0))))
        (+tiocgsid+ (if (user-write-u32 space argument (tty-sid terminal)) 0 (- +efault+)))
        (+fionread+ (if (user-write-u32 space argument (tty-available terminal)) 0 (- +efault+)))
        (+tcflsh+ (when (member argument '(0 2))                ; TCIFLUSH, TCIOFLUSH
                     (call-with-mutex (tty-lock terminal)
                                      (lambda () (setf (tty-queue terminal) '() (tty-line terminal) '()))))
                   0)
        ((+tiocsctty+ +tiocnotty+ +tcsbrk+ +tcxonc+ +tcsbrkp+) 0)
        (t (- +enotty+))))))

(defun fd-poll-state (descriptor)
  "What poll reports of DESCRIPTOR now."
  (case (fdes-kind descriptor)
    (:console (let ((terminal (fdes-terminal descriptor)))
                (if terminal (logior +pollout+ (if (tty-queue terminal) +pollin+ 0)) +poll-in-out+)))
    (:pipe-read (let ((pipe (fdes-pipe descriptor)))
                  (logior (if (> (pipe-count pipe) 0) +pollin+ 0) (if (= (pipe-writers pipe) 0) +poll-in-hup+ 0))))
    (:pipe-write (let ((pipe (fdes-pipe descriptor)))
                   (cond ((= (pipe-readers pipe) 0) +pollerr+)
                         ((< (pipe-count pipe) 65536) +pollout+)
                         (t 0))))
    (:eventfd (logior +pollout+ (if (> (fdes-count descriptor) 0) +pollin+ 0)))
    (:epoll 0)
    (t +poll-in-out+)))

(defun sys-poll (task block address count nanoseconds)
  "poll and ppoll (D91): the ready descriptors of COUNT struct pollfd at ADDRESS, waiting up to
NANOSECONDS (NIL: without a limit) for one, in slices of 10 ms; -EINTR when a signal comes first."
  (let* ((process (process-task-process task)) (space (process-space process))
         (deadline (and nanoseconds (deadline-after nanoseconds)))
         (b (if (> count 0) (user-read space address (* 8 count)) (make-array 0 :element-type '(unsigned-byte 8)))))
    (if (null b)
        (- +efault+)
        (flet ((look ()
                 (let ((ready 0))
                   (dotimes (k count ready)
                     (let* ((fd (int32 (little-endian-u32 b (* 8 k))))
                            (events (u16 b (+ (* 8 k) 4)))
                            (d (and (>= fd 0) (process-fd process fd)))
                            (state (cond ((< fd 0) 0) ((null d) +pollnval+) (t (fd-poll-state d))))
                            (revents (logand state (logior events +poll-always+))))
                       (put-u16 b (+ (* 8 k) 6) revents)
                       (when (/= revents 0) (incf ready)))))))
          (do () (nil)
            (let ((ready (look)))
              (cond ((or (> ready 0) (and deadline (>= (monotonic-ns) deadline)))
                     (return (if (or (= count 0) (user-write space address b)) ready (- +efault+))))
                    ((eq (task-wait block (let ((slice (deadline-after 10000000)))
                                             (if deadline (min deadline slice) slice))
                                     (lambda () (> (look) 0)))
                         :interrupted)
                     (return (- +eintr+))))))))))

;;; epoll and eventfd (D87): enough for the Go runtime's poller, which its timers sleep in

(defun wake-process (process)
  "Notify every task in PROCESS to recheck its wait condition."
  (dolist (task (process-tasks process)) (wake-task task)))

(defun current-block ()
  "Return the kernel thread block address recorded for the running Lisp thread."
  (thread-block (current-thread)))

(defun eventfd-read (process descriptor address count)
  "Take the counter, or one in semaphore mode, and write it at ADDRESS.  An empty counter blocks or
gives -EAGAIN for a nonblocking descriptor."
  (if (< count 8)
      (- +einval+)
      (let ((block (current-block)))
        (do () (nil)
          (let ((taken nil))
            (call-with-mutex (process-lock process)
                             (lambda ()
                               (let ((n (fdes-count descriptor)))
                                 (when (> n 0)
                                   (setq taken (if (fdes-semaphore descriptor) 1 n))
                                   (setf (fdes-count descriptor) (- n taken))))))
            (cond (taken
                   (let ((b (make-array 8 :element-type '(unsigned-byte 8))))
                     (put-u64 b 0 taken)
                     (wake-process process)
                     (return (if (user-write (process-space process) address b) 8 (- +efault+)))))
                  ((fdes-nonblock descriptor) (return (- +eagain+)))
                  ((eq (task-wait block nil (lambda () (> (fdes-count descriptor) 0))) :interrupted)
                   (return (- +eintr+)))))))))

(defun eventfd-write (process descriptor bytes)
  "Add the first unsigned 64-bit word of BYTES to the counter and wake PROCESS's tasks.  Return 8
or -EINVAL for short input or an all-ones word."
  (if (< (length bytes) 8)
      (- +einval+)
      (let ((value (u64 bytes 0)))
        (if (= value #xFFFFFFFFFFFFFFFF)
            (- +einval+)
            (progn (call-with-mutex (process-lock process)
                                    (lambda () (incf (fdes-count descriptor) value)))
                   (wake-process process)
                   8)))))

(defun sys-epoll-ctl (process epfd op fd event)
  "Add, modify or delete FD in EPFD's interest list, reading the event mask and user data from
EVENT for additions and changes.  Return zero or a negative errno."
  (let ((epoll (process-fd process epfd)) (target (process-fd process fd)))
    (cond ((or (null epoll) (null target)) (- +ebadf+))
          ((not (eq (fdes-kind epoll) :epoll)) (- +einval+))
          (t (let ((entry (assoc fd (fdes-interest epoll)))
                   (b (and (/= op +epoll-ctl-del+) (user-read (process-space process) event 12))))
               (cond ((and (/= op +epoll-ctl-del+) (null b)) (- +efault+))
                     ((= op +epoll-ctl-add+) (if entry
                                                  (- +eexist+)
                                                  (progn (push (list fd (little-endian-u32 b 0) (u64 b 4) 0) (fdes-interest epoll)) 0)))
                     ((null entry) (- +enoent+))
                     ((= op +epoll-ctl-del+) (setf (fdes-interest epoll) (remove entry (fdes-interest epoll))) 0)
                     ((= op +epoll-ctl-mod+) (setf (second entry) (little-endian-u32 b 0) (third entry) (u64 b 4) (fourth entry) 0) 0)
                     (t (- +einval+))))))))

(defun epoll-ready (process epoll)
  "The ready events of EPOLL's interest list: (events data) each.  An edge-triggered entry reports
what became ready since it last reported."
  (let ((ready '()))
    (dolist (entry (fdes-interest epoll) (nreverse ready))
      (destructuring-bind (fd events data last) entry
        (let* ((d (process-fd process fd))
               (state (if (null d)
                          0
                          (case (fdes-kind d)
                            (:eventfd (logior +pollout+ (if (> (fdes-count d) 0) +pollin+ 0)))
                            (:console (if (eq (fdes-direction d) :input) 0 +pollout+))
                            (:epoll 0)
                            (t +poll-in-out+))))
               (mask (logand state (logior events +epoll-always+))))
          (if (logbitp 31 events)                            ; EPOLLET
              (let ((mark (+ mask (if (and d (eq (fdes-kind d) :eventfd)) (* 64 (fdes-count d)) 0))))
                (when (and (/= mask 0) (/= mark last)) (push (list mask data) ready))
                (setf (fourth entry) mark))
              (when (/= mask 0) (push (list mask data) ready))))))))

(defun sys-epoll-wait (task block epfd address count timeout)
  "epoll_wait and its kin; TIMEOUT in milliseconds, NIL for none."
  (let* ((process (process-task-process task)) (epoll (process-fd process epfd)))
    (cond ((or (null epoll) (not (eq (fdes-kind epoll) :epoll))) (- +ebadf+))
          ((<= count 0) (- +einval+))
          (t (let ((ready nil))
               (flet ((look () (setq ready (call-with-mutex (process-lock process)
                                                            (lambda () (epoll-ready process epoll))))))
                 (unless (or (look) (eql timeout 0))
                   (when (eq (task-wait block (and timeout (deadline-after (* timeout 1000000))) #'look)
                             :interrupted)
                     (return-from sys-epoll-wait (- +eintr+)))))
               (let* ((ready (subseq ready 0 (min count (length ready))))
                      (b (make-array (* 12 (length ready)) :element-type '(unsigned-byte 8))))
                 (let ((i 0))
                   (dolist (entry ready)
                     (put-u32 b (* 12 i) (first entry))           ; events
                     (put-u64 b (+ (* 12 i) 4) (second entry))    ; data
                     (incf i)))
                 (if (or (null ready) (user-write (process-space process) address b))
                     (length ready)
                     (- +efault+))))))))

(defun syscall-install ()
  "Register %SYSCALL in the kernel's static root for dispatch from ring 3."
  (%static-set #.(djos-constants:static-root :syscall) #'%syscall))

(syscall-install)
(push 'syscall-install *init-hooks*)

;;; Running a program

(defun program-octets (pathname)
  "The bytes of the file PATHNAME, through mapped-files.lisp's FILE-OCTETS (a mounted volume, or
the volume in memory, where a file may be text)."
  (let* ((key (file-key pathname))
         (bytes (file-octets key (mount-of key))))
    (unless bytes (error 'file-error :pathname pathname))
    bytes))

(defun prepare-image (space root bytes path exe arguments environment &optional key)
  "Loads the executable BYTES into SPACE, with the dynamic loader it names, read from ROOT (D88),
and writes its initial stack: ARGUMENTS are argv (PATH first), EXE its own path; KEY is the real
path BYTES were read from, when they were (D93: its pages are then shared).  Returns the
first RIP, the first RSP, the end of its image (where brk starts) and its mappings, the stack's
included."
  (multiple-value-bind (entry phdr phnum top maps interp exec-stack) (elf-load space bytes +program-base+ key)
    ;; a dynamically linked program starts in its interpreter, loaded beside it (D88)
    (multiple-value-bind (start interp-maps interp-base)
        (if interp
            (let* ((interp-key (real-path root (normalize-path interp "/")))
                   (interp-bytes (path-file-octets interp-key)))
              (unless interp-bytes (error "The program's interpreter ~A is not there." interp))
              (multiple-value-bind (i-entry i-phdr i-phnum i-top i-maps i-interp i-exec bias)
                  (elf-load space interp-bytes +interpreter-base+ interp-key)
                (declare (ignore i-phdr i-phnum i-top i-interp i-exec))
                (values i-entry i-maps bias)))
            (values entry '() 0))
      (let ((rsp (initial-stack
                  space (cons path arguments) environment
                  (list +at-phdr+ phdr +at-phent+ 56 +at-phnum+ phnum +at-pagesz+ #.djos-constants:+hw-page-bytes+
                        +at-base+ interp-base +at-flags+ 0 +at-entry+ entry +at-uid+ 0 +at-euid+ 0
                        +at-gid+ 0 +at-egid+ 0 +at-secure+ 0 +at-hwcap+ (%cpuid 1 0 3) +at-clktck+ 100)
                  exe))
            (stack-protection (if exec-stack 7 3)))
        ;; PT_GNU_STACK: the stack's pages mapped so far get its protection too
        (unless exec-stack
          (protect-pages space (- +stack-top+ +stack-bytes+) +stack-top+ stack-protection))
        (values start rsp top
                (cons (make-vma (- +stack-top+ +stack-bytes+) +stack-top+ stack-protection)
                      (append maps interp-maps)))))))

(defun run-program (program &key arguments environment (directory "/") root (wait t) terminal
                                 (output *standard-output*) (error-output *error-output*))
  "Runs PROGRAM, a Linux x86-64 executable (its pathname, or its bytes), in ring 3 with ARGUMENTS
after argv[0] and ENVIRONMENT (strings \"NAME=value\"), in the working DIRECTORY; what it writes on
descriptors 1 and 2 goes to OUTPUT and ERROR-OUTPUT.  ROOT, a directory, is the program's \"/\"
(D88): PROGRAM, DIRECTORY, the dynamic loader it names and every path it gives are found under it.
With WAIT (the default), waits for it and returns its exit status, or NIL and the signal when a
signal ended it; without, returns the PROCESS, for PROCESS-WAIT, PROCESS-KILL and PROCESS-STATUS.
With TERMINAL, the program holds the console as its terminal (D91): descriptors 0, 1 and 2 are the
terminal, which it reads what is typed from, and its group is the terminal's foreground."
  (let* ((path (if (typep program '(or string pathname)) (namestring program) "program"))
         (root (and root (let ((r (normalize-path (namestring root) "/"))) (and (string/= r "/") r))))
         (exe (if (typep program '(or string pathname)) (normalize-path path "/") path))
         (bytes (cond ((not (typep program '(or string pathname))) program)
                      ((null root) (program-octets program))
                      (t (or (path-file-octets (real-path root exe))
                             (error 'file-error :pathname program)))))
         (space (address-space-create)))
    (when (eql space 0) (error "No memory left for an address space."))
    (let ((thread (build-thread path nil)) (process nil) (started nil) (input nil))
      (unwind-protect
           (multiple-value-bind (start rsp top maps)
               (prepare-image space root bytes path exe arguments environment
                               (cond ((not (typep program '(or string pathname))) nil)
                                     ((null root) (file-key program))
                                     (t (real-path root exe))))
             (setq process (make-process space path thread output error-output))
             (let ((pid (call-with-mutex *process-lock* (lambda () (prog1 *next-pid* (incf *next-pid*))))))
               (setf (process-pid process) pid
                     (process-pgid process) pid
                     (process-sid process) pid
                     (process-root process) root
                     (process-exe process) exe
                     (process-cwd process) (normalize-path directory "/")
                     (process-break-start process) (page-up top)
                     (process-break process) (page-up top)
                     (process-maps process) maps))
             (let ((terminal (and terminal (console-tty))))
               (when terminal (setf (process-terminal process) terminal))
               (dotimes (fd 3)
                 (fd-install process (make-file-descriptor :kind :console :writable (/= fd 0) :terminal terminal
                                                             :direction (case fd (0 :input) (1 :output) (t :error))))))
             ;; registered before the thread runs: its first system call looks for it
             (let ((task (make-task process thread (process-pid process))))
               (setf (process-tasks process) (list task))
               (call-with-mutex *process-lock* (lambda () (push (cons thread task) *processes*)))
               (let ((block (%user-thread-create space start rsp thread)))
                 (when (eql block 0) (error "Cannot make the program's thread: no room left for its stack."))
                 (setf (thread-block thread) block
                       (thread-id thread) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id)))
                       (process-task-block task) block
                       started t))))
        (when (and started (process-terminal process))
          (setq input (tty-attach (process-terminal process) process)))
        (unless started
          (when process
            (call-with-mutex *process-lock*
                             (lambda () (setq *processes* (remove thread *processes* :key #'car)))))
          (%address-space-free space)))
      (if wait
          (progn (process-wait process)
                 ;; the input thread ends within 10 ticks of the program: then the listener reads
                 (when input (join-thread input))
                 (values (process-exit-code process) (process-signal process)))
          process))))

(defun process-done-p (process)
  "Whether every thread of PROCESS has left its CPU for good (its block dead or reused)."
  (every (lambda (task) (thread-gone-p (process-task-thread task))) (process-tasks process)))

(defun process-wait (process)
  "Waits until every thread of PROCESS has ended, then gives its address space back (D86); returns
PROCESS.  Its children become orphans, each released by a thread of its own when it ends (D89)."
  (do () ((process-done-p process)) (sleep 1/100))
  (let ((orphans '()))
    (call-with-mutex
     *process-lock*
     (lambda ()
       (unless (process-released process)
         (unless (or (process-exit-code process) (process-signal process))
           ;; the kernel ended it without Lisp knowing why (an exception Lisp did not see)
           (setf (process-signal process) +sigkill+))
         (process-close-all process)
         (%address-space-free (process-space process))
         (setf (process-released process) t
               orphans (process-children process)
               (process-children process) '())
         (setq *processes* (remove-if (lambda (entry) (eq (process-task-process (cdr entry)) process)) *processes*)))))
    (dolist (child orphans)
      (setf (process-parent child) nil)
      (let ((child child))
        (make-thread (lambda () (process-wait child)) :name "orphan"))))
  process)

(defun process-kill (process &optional (signal +sigkill+))
  "Sends SIGNAL (SIGKILL by default) to PROCESS, as kill(2) would.  SIGKILL ends every thread of it
at its next return to ring 3, within a timer tick if it runs there."
  (unless (process-done-p process)
    (sys-kill process (process-pid process) signal))
  process)

(defun process-status (process)
  ":RUNNING, :EXITED or :SIGNALED, as SBCL's SB-EXT:PROCESS-STATUS."
  (cond ((not (process-done-p process)) :running)
        ((process-exit-code process) :exited)
        (t :signaled)))

(defun process-alive-p (process)
  "Return true while PROCESS has :RUNNING status, including a job-control stop."
  (eq (process-status process) :running))

(defun pool-frames-used ()
  "Frames of the kernel's frame pool in use: page tables and pages of address spaces, and of memory
regions (D70, D86)."
  (interrupt-field #.(djos-constants:interrupt-offset :frames-used)))

(import '(run-program process process-p process-status process-exit-code process-signal process-path
          process-pid process-wait process-kill process-alive-p pool-frames-used)
        "COMMON-LISP-USER")
