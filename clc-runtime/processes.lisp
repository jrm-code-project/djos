;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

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
;;;;
;;;; This file holds the process structures and Linux's numbers.  The rest follows in load order:
;;;; process-memory (ring-3 memory, loading, mappings), process-files (paths, pipes, descriptors),
;;;; syscalls (%SYSCALL), process-signals (exceptions, waits, threads, futexes, signals, job control),
;;;; process-fork (fork, execve, wait4), process-terminal, process-epoll and run-program.

(defstruct (process (:conc-name process/) (:predicate process?)
                    (:constructor make-process (space path thread output error-output)) (:copier nil))
  "A ring-3 program's address space and shared resources, tasks, process relationships and termination status."
  space                                 ; the PML4's address
  path                                  ; the program's name, argv[0]
  (thread nil :read-only t)                                ; the THREAD object of its first ring-3 thread
  (tasks '())                           ; its threads (PROCESS-TASK), the first last
  (actions (make-array 65 :initial-element nil)) ; per signal: NIL (default) or (handler flags restorer mask)
  (lock (make-mutex :name "process") :read-only t)   ; over tasks, signals and futexes
  (memory-lock (make-mutex :name "process memory") :read-only t) ; over the mappings and the filling of pages
  (futexes (make-hash-table) :read-only t)           ; address -> the tasks waiting there, first first
  (unknown '())                         ; system calls it made that DJOS lacks, reported once each
  (output nil :read-only t) (error-output nil :read-only t)                   ; the streams of descriptors 1 and 2
  (input nil)                           ; descriptor 0's (stream . octets taken and not yet read), which
                                        ; forks and Win32 children share (D150), or NIL: at its end
  (exit-code nil)                       ; its exit status, once it called exit
  (signal nil)                          ; the signal that ended it, if one did
  (released nil)                        ; :FREEING while its address space goes back to the pool, then T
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
  (cloexec (make-hash-table) :read-only t)           ; fd -> T for the descriptors closed at execve
  (break-start 0) (break 0)             ; brk: the heap's first byte and its end
  (map-next #x100000000000)             ; where the next anonymous mmap goes
  (library-rpc nil)                     ; persistent CFFI worker, not an ordinary program
  (win32 nil))                          ; a Win32 program's state (win32.lisp, D122), or NIL

(defvar *processes* '() "The ring-3 threads of the running programs: (thread . task).")
(defvar *process-lock* (make-mutex :name "processes")
  "Mutex protecting the thread-to-task registry and allocation of process IDs.")
(defvar *output-lock* (make-mutex :name "program output")
  "Mutex keeping each console or redirected program write together across threads.")
(defvar *next-pid* 2
  "Next process or thread ID to allocate under *PROCESS-LOCK*.")

(defstruct (process-task (:conc-name process-task/) (:predicate process-task?)
                         (:constructor make-task (process thread tid)) (:copier nil))
  "One ring-3 thread of a process, with its Linux TID, signal masks, alternate stack and blocking state."
  (process nil :read-only t) (thread nil :read-only t) (tid nil :read-only t)
  (library-rpc nil)                     ; private mailbox of a CFFI pthread
  (block 0)                             ; its thread block, once it has one
  (mask 0)                              ; blocked signals: bit N-1 for signal N
  (pending 0)                           ; signals sent and not delivered
  (altstack-sp 0) (altstack-size 0) (altstack-flags 2) ; sigaltstack: SS_DISABLE at first
  (clear-tid 0)                         ; CLONE_CHILD_CLEARTID / set_tid_address
  (futex nil)                           ; the address it waits on in futex
  (woken nil)                           ; true once a FUTEX_WAKE chose it
  (exited nil)                          ; true once it called exit
  (saved-mask nil)                      ; the mask rt_sigsuspend replaced, for the handler's frame (D89)
  (win32 nil))                          ; a Win32 program's thread: its W-THREAD (D151)

(defun task-of-thread (thread)
  "Look up THREAD in the process registry, returning its ring-3 task or NIL."
  (call-with-mutex *process-lock* (lambda () (cdr (assoc thread *processes*)))))

(defun process-of-thread (thread)
  "Return the process owning THREAD's registered task, or NIL if it has none."
  (let ((task (task-of-thread thread))) (and task (process-task/process task))))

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
(defconstant +sys-unlink+ 87 "Remove a directory entry for a file.")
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
(defconstant +f-getlk+ 5 "Query a conflicting POSIX record lock.")
(defconstant +f-setlk+ 6 "Set or release a POSIX record lock without waiting.")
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
