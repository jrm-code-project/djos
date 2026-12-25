;;; -*- mode: lisp; -*-
;;;; Foreign programs: RUN-PROGRAM and the program loader entry points.
;;;; Part of the foreign-program runtime begun in processes.lisp.

(in-package "DJOS-SYSTEM")

;;; Running a program

(defun program-octets (pathname)
  "The bytes of the file PATHNAME, through mapped-files.lisp's FILE-OCTETS (a mounted volume, or
the volume in memory, where a file may be text)."
  (let* ((key (file-key pathname))
         (bytes (file-octets key (mount-of key))))
    (unless bytes (error 'file-error :pathname pathname))
    bytes))

(defun prepare-image (space root bytes path exe arguments environment &optional key library-rpc
                      &aux (stack-top (if library-rpc #xFFFFF000 +stack-top+)))
  "Loads the executable BYTES into SPACE, with the dynamic loader it names, read from ROOT (D88),
and writes its initial stack: ARGUMENTS are argv (PATH first), EXE its own path; KEY is the real
path BYTES were read from, when they were (D93: its pages are then shared).  Returns the
first RIP, the first RSP, the end of its image (where brk starts) and its mappings, the stack's
included."
  (multiple-value-bind (entry phdr phnum top maps interp exec-stack)
      (elf-load space bytes (if library-rpc #x10000000 +program-base+) key)
    ;; a dynamically linked program starts in its interpreter, loaded beside it (D88)
    (multiple-value-bind (start interp-maps interp-base)
        (if interp
            (let* ((interp-key (real-path root (normalize-path interp "/")))
                   (interp-bytes (path-file-octets interp-key)))
              (unless interp-bytes (error "The program's interpreter ~A is not there." interp))
              (multiple-value-bind (i-entry i-phdr i-phnum i-top i-maps i-interp i-exec bias)
                  (elf-load space interp-bytes (if library-rpc #xF8000000 +interpreter-base+) interp-key)
                (declare (ignore i-phdr i-phnum i-top i-interp i-exec))
                (values i-entry i-maps bias)))
            (values entry '() 0))
      (let ((rsp (initial-stack
                  space (cons path arguments) environment
                  (list +at-phdr+ phdr +at-phent+ 56 +at-phnum+ phnum +at-pagesz+ #.djos-constants:+hw-page-bytes+
                        +at-base+ interp-base +at-flags+ 0 +at-entry+ entry +at-uid+ 0 +at-euid+ 0
                        +at-gid+ 0 +at-egid+ 0 +at-secure+ 0 +at-hwcap+ (%cpuid 1 0 3) +at-clktck+ 100)
                  exe stack-top))
            (stack-protection (if exec-stack 7 3)))
        ;; PT_GNU_STACK: the stack's pages mapped so far get its protection too
        (unless exec-stack
          (protect-pages space (- stack-top +stack-bytes+) stack-top stack-protection))
        (values start rsp top
                (cons (make-vma (- stack-top +stack-bytes+) stack-top stack-protection)
                      (append maps interp-maps)))))))

(defun pe-program? (program key)
  "Whether PROGRAM, a file's octets, or the file KEY when it is a path, is a PE image: it begins with
MZ (D150)."
  (let ((magic (if (typep program '(or string pathname))
                   (and (path-file-size key) (file-read-range key 0 2))
                   program)))
    (and magic (>= (length magic) 2) (eql (aref magic 0) 77) (eql (aref magic 1) 90))))

(defun run-program (program &key arguments (environment '() environment-supplied?)
                                 (directory "/") root (wait t) library-rpc input
                                 (terminal nil terminal-supplied?)
                                 (output *standard-output* output-supplied?)
                                 (error-output *error-output* error-output-supplied?))
  "Runs PROGRAM, a Linux x86-64 executable or a Windows x64 console program (its pathname, or its
bytes), in ring 3 with ARGUMENTS after argv[0] and ENVIRONMENT (strings \"NAME=value\"), in the working
DIRECTORY; what it writes on descriptors 1 and 2 goes to OUTPUT and ERROR-OUTPUT, and what it reads on
descriptor 0 comes from the stream INPUT (D150; NIL: it is at its end).  ROOT, a directory, is the
program's \"/\" (D88), or its drive C: for a PE image, which RUN-WINDOWS-PROGRAM runs (D122, D150; its
ARGUMENTS may be a string, the rest of the command line as it is):
PROGRAM, DIRECTORY, the dynamic loader it names and every path it gives are found under it.
With WAIT (the default), waits for it and returns its exit status, or NIL and the signal when a
signal ended it; without, returns the PROCESS, for PROCESS-WAIT, PROCESS-KILL and PROCESS-STATUS.
With TERMINAL, the program holds the console as its terminal (D91): descriptors 0, 1 and 2 are the
terminal, which it reads what is typed from, and its group is the terminal's foreground.
TERMINAL defaults to true when the listener calls this (it binds `*debugger-interactive*`), the
call waits and INPUT, OUTPUT and ERROR-OUTPUT are not given: Ctrl-C then reaches the program as SIGINT,
so a program that never reads cannot hold the listener."
  (let* ((terminal (if terminal-supplied?
                       terminal
                       (and *debugger-interactive* wait (null input)
                            (not output-supplied?) (not error-output-supplied?))))
         (path (if (typep program '(or string pathname)) (namestring program) "program"))
         (root (and root (let ((r (normalize-path (namestring root) "/"))) (and (string/= r "/") r))))
         (exe (if (typep program '(or string pathname)) (normalize-path path "/") path))
         (key (cond ((not (typep program '(or string pathname))) nil)
                    ((null root) (file-key program))
                    (t (real-path root exe)))))
    (if (pe-program? program key)
        (apply #'run-windows-program (cond ((null key) program) (root exe) (t key))
               :arguments arguments :directory directory :root (or root "/") :wait wait
               :input input :terminal terminal :output output :error-output error-output
               (and environment-supplied? (list :environment environment)))
        (run-linux-program program path root exe key arguments environment directory wait library-rpc
                           terminal input output error-output))))

(defun run-linux-program (program path root exe key arguments environment directory wait library-rpc
                          terminal input output error-output)
  "RUN-PROGRAM of the ELF image PROGRAM: PATH is argv[0], EXE its path under ROOT and KEY its real path,
NIL when PROGRAM is its octets."
  (let* ((bytes (cond ((null key) program)
                      ((null root) (program-octets program))
                      (t (or (path-file-octets key)
                             (error 'file-error :pathname program)))))
         (space (address-space-create)))
    (when (eql space 0) (error "No memory left for an address space."))
    (let ((thread (build-thread path nil)) (process nil) (started nil) (tty-thread nil))
      (unwind-protect
           (multiple-value-bind (start rsp top maps)
               (prepare-image space root bytes path exe arguments environment
                               key library-rpc)
             (setq process (make-process space path thread output error-output))
             (when input (setf (process/input process) (list input)))
             (when library-rpc (setf (process/map-next process) #x20000000))
             (let ((pid (call-with-mutex *process-lock* (lambda () (prog1 *next-pid* (incf *next-pid*))))))
               (setf (process/library-rpc process) library-rpc
                     (process/pid process) pid
                     (process/pgid process) pid
                     (process/sid process) pid
                     (process/root process) root
                     (process/exe process) exe
                     (process/cwd process) (normalize-path directory "/")
                     (process/break-start process) (page-up top)
                     (process/break process) (page-up top)
                     (process/maps process) maps))
             (let ((terminal (and terminal (console-tty))))
               (when terminal (setf (process/terminal process) terminal))
               (dotimes (fd 3)
                 (fd-install process (make-file-descriptor :kind :console :writable (/= fd 0) :terminal terminal
                                                             :direction (case fd (0 :input) (1 :output) (t :error))))))
             ;; registered before the thread runs: its first system call looks for it
             (let ((task (make-task process thread (process/pid process))))
               (setf (process/tasks process) (list task))
               (call-with-mutex *process-lock* (lambda () (push (cons thread task) *processes*)))
               (when (process/terminal process) (tty-attach (process/terminal process) process))
               (let ((block (%user-thread-create space start rsp thread)))
                 (when (eql block 0) (error "Cannot make the program's thread: no room left for its stack."))
                 (setf (thread/block thread) block
                       (thread/id thread) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id)))
                       (process-task/block task) block
                       started t))))
        (when (and started (process/terminal process))
          (setq tty-thread (tty-start-input (process/terminal process))))
        (unless started
          (when process
            (when (process/terminal process) (tty-detach (process/terminal process) process))
            (call-with-mutex *process-lock*
                             (lambda () (setq *processes* (remove thread *processes* :key #'car)))))
          (%address-space-free space)))
      (if wait
          (progn (process-wait process)
                 ;; the input thread ends within 10 ticks of the program: then the listener reads
                 (when tty-thread (join-thread tty-thread))
                 (values (process/exit-code process) (process/signal process)))
          process))))

(defun process-done? (process)
  "Whether every thread of PROCESS has left its CPU for good (its block dead or reused)."
  (every (lambda (task) (thread-gone? (process-task/thread task))) (process/tasks process)))

(defun process-wait (process)
  "Waits until every thread of PROCESS has ended, then gives its address space back (D86); returns
PROCESS.  Its children become orphans, each released by a thread of its own when it ends (D89).  The
first caller frees the memory without *PROCESS-LOCK*, which every system call takes; others wait for it (D192)."
  (do () ((process-done? process)) (sleep 1/100))
  ;; a Win32 program's windows are gone before anyone hears of its end (win32-gui.lisp)
  (when (and (process/win32 process) (fboundp 'w-gui-process-ended)) (funcall 'w-gui-process-ended (process/win32 process)))
  (let ((orphans '()) (first? nil))
    (call-with-mutex
     *process-lock*
     (lambda ()
       (unless (process/released process)
         (unless (or (process/exit-code process) (process/signal process))
           ;; the kernel ended it without Lisp knowing why (an exception Lisp did not see)
           (setf (process/signal process) +sigkill+))
         (process-close-all process)
         (setf (process/released process) :freeing
               first? t
               orphans (process/children process)
               (process/children process) '())
         (setq *processes* (remove-if (lambda (entry) (eq (process-task/process (cdr entry)) process)) *processes*)))))
    (if first?
        (unwind-protect (%address-space-free (process/space process))
          (setf (process/released process) t))
        (do () ((eq (process/released process) t)) (sleep 1/1000)))
    (dolist (child orphans)
      (setf (process/parent child) nil)
      (let ((child child))
        (make-thread (lambda () (process-wait child)) :name "orphan"))))
  process)

(defun process-kill (process &optional (signal +sigkill+))
  "Sends SIGNAL (SIGKILL by default) to PROCESS, as kill(2) would.  SIGKILL ends every thread of it
at its next return to ring 3, within a timer tick if it runs there."
  (unless (process-done? process)
    (sys-kill process (process/pid process) signal))
  process)

(defun process-status (process)
  ":RUNNING, :EXITED or :SIGNALED, as SBCL's SB-EXT:PROCESS-STATUS."
  (cond ((not (process-done? process)) :running)
        ((process/exit-code process) :exited)
        (t :signaled)))

(defun process-alive? (process)
  "Return true while PROCESS has :RUNNING status, including a job-control stop."
  (eq (process-status process) :running))

(defun pool-frames-used ()
  "Frames of the kernel's frame pool in use: page tables and pages of address spaces, and of memory
regions (D70, D86)."
  (interrupt-field #.(djos-constants:interrupt-offset :frames-used)))

(import '(run-program process process? process-status process/exit-code process/signal process/path
          process/pid process-wait process-kill process-alive? pool-frames-used)
        "COMMON-LISP-USER")
