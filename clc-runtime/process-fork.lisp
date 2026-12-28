;;; -*- mode: lisp; -*-
;;;; Foreign programs: fork, execve and wait4 (D89).
;;;; Part of the foreign-program runtime begun in processes.lisp.

(in-package "DJOS-SYSTEM")

;;; Processes (D89): fork, execve, wait4

(defun process-ended? (process)
  "Return the recorded exit code or terminating signal, or NIL if neither has been recorded."
  (or (process/exit-code process) (process/signal process)))

(defun next-pid ()
  "Reserve and return the next process ID under the registry lock."
  (call-with-mutex *process-lock* (lambda () (prog1 *next-pid* (incf *next-pid*)))))

(defun sys-fork (task block flags child-tid)
  "fork, vfork and clone without CLONE_VM: a child process on a copy-on-write copy of the caller's
memory (%ADDRESS-SPACE-FORK), whose one thread returns 0 from the call; the child's pid, or a
negative errno."
  (let* ((parent (process-task/process task))
         (maps '())                       ; the mappings of the same moment as the pages (D191)
         (space (call-with-mutex (process/memory-lock parent)
                                 (lambda ()
                                   (setq maps (copy-list (process/maps parent)))
                                   (%address-space-fork (process/space parent))))))
    (if (eql space 0)
        (- +enomem+)
        (let* ((pid (next-pid))
               (thread (build-thread (format nil "~A ~D" (process/path parent) pid) nil))
               (child (make-process space (process/path parent) thread
                                     (process/output parent) (process/error-output parent)))
               (child-task (make-task child thread pid)))
          (setf (process/pid child) pid
                (process/input child) (process/input parent)
                (process/parent child) parent
                (process/root child) (process/root parent)
                (process/exe child) (process/exe parent)
                (process/cwd child) (process/cwd parent)
                (process/umask child) (process/umask parent)
                (process/pgid child) (process/pgid parent)
                (process/sid child) (process/sid parent)
                (process/terminal child) (process/terminal parent)
                (process/break-start child) (process/break-start parent)
                (process/break child) (process/break parent)
                (process/map-next child) (process/map-next parent)
                (process/maps child) maps
                (process/actions child) (copy-seq (process/actions parent))
                (process/descriptors child) (copy-seq (process/descriptors parent)))
          (maphash (lambda (fd value) (setf (gethash fd (process/cloexec child)) value)) (process/cloexec parent))
          (let ((table (process/descriptors child)))
            (dotimes (fd (length table))
              (let ((descriptor (aref table fd)))
                (when descriptor (incf (file-descriptor/refs descriptor))))))
          (setf (process-task/mask child-task) (process-task/mask task)
                (process-task/altstack-sp child-task) (process-task/altstack-sp task)
                (process-task/altstack-size child-task) (process-task/altstack-size task)
                (process-task/altstack-flags child-task) (process-task/altstack-flags task)
                (process/tasks child) (list child-task))
          (when (logtest flags +clone-child-cleartid+) (setf (process-task/clear-tid child-task) child-tid))
          (when (logtest flags +clone-child-settid+)
            (let ((*demand-process* child)) (user-write-u32 space child-tid pid)))
          (register-task child-task)
          (call-with-mutex (process/lock parent) (lambda () (setf (process/children parent)
                                                                  (cons child (process/children parent)))))
          (let ((new (start-task child-task
                                 (lambda ()
                                   (%user-thread-clone space 0 (%word (+ block #.(djos-constants:thread-offset :fs-base)))
                                                       thread)))))
            (cond ((eql new 0)
                   (unregister-thread thread)
                   (call-with-mutex (process/lock parent)
                                    (lambda () (setf (process/children parent) (remove child (process/children parent)))))
                   (process-close-all child)
                   (%address-space-free space)
                   (- +eagain+))
                  (t pid)))))))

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
  (let* ((process (process-task/process task))
         (root (process/root process))
         (exe view)
         (bytes (path-file-octets (real-path root view))))
    (cond ((path-directory? (real-path root view)) (return-from sys-execve (- +eacces+)))
          ((null bytes) (return-from sys-execve (- +enoent+))))
    ;; #!interpreter [argument]
    (when (and (> (length bytes) 2) (= (aref bytes 0) 35) (= (aref bytes 1) 33))
      (let* ((end (or (position 10 bytes :end (min (length bytes) 256)) (min (length bytes) 256)))
             (line (string-trim '(#\Space #\Tab #\Return) (map 'string #'code-char (subseq bytes 2 end))))
             (space (position-if (lambda (c) (member c '(#\Space #\Tab))) line))
             (interpreter (if space (subseq line 0 space) line))
             (argument (and space (string-trim '(#\Space #\Tab) (subseq line space)))))
        (setq exe (normalize-path interpreter (process/cwd process))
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
        (let ((old (process/space process))
              (others (remove task (process/tasks process))))
          (dolist (other others) (setf (process-task/exited other) t) (kill-task other))
          (call-with-mutex
           (process/memory-lock process)
           (lambda ()
             (setf (process/space process) space
                   (process/maps process) maps
                   (process/break-start process) (page-up top)
                   (process/break process) (page-up top)
                   (process/map-next process) #x100000000000
                   (process/exe process) exe
                   (process/path process) exe)))
          (call-with-mutex
           (process/lock process)
           (lambda ()
             ;; caught signals go back to their defaults; ignored ones stay ignored
             (let ((actions (process/actions process)))
               (dotimes (i (length actions))
                 (let ((action (aref actions i)))
                   (unless (and action (eql (first action) +sig-ign+)) (setf (aref actions i) nil)))))
             (setf (process/tasks process) (list task))))
          (setf (process-task/clear-tid task) 0 (process-task/altstack-sp task) 0 (process-task/altstack-size task) 0
                (process-task/altstack-flags task) +ss-disable+)
          (let ((closing '()))
            (maphash (lambda (fd value) (declare (ignore value)) (push fd closing)) (process/cloexec process))
            (dolist (fd closing) (fd-close process fd)))
          ;; the thread: the new address space (loaded at its next return to ring 3), registers,
          ;; x87, SSE, AVX and AVX-512 state and FS base
          (%frame-set block #.(djos-constants:thread-offset :cr3) space)
          (%frame-set block #.(djos-constants:thread-offset :fs-base) 0)
          (dolist (offset '#.(mapcar #'djos-constants:frame-offset '(:rax :rcx :rdx :rbx :rbp :rsi :rdi :r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15))) (%frame-set frame offset 0))
          (%frame-set frame #.(djos-constants:frame-offset :rip) start)
          (%frame-set frame #.(djos-constants:frame-offset :rflags) #x202)
          (%frame-set frame #.(djos-constants:frame-offset :rsp) rsp)
          (let ((image (- block #.djos-constants:+user-xsave-bytes+)))
            (dotimes (i #.(/ djos-constants:+user-fxsave-bytes+ 4)) (%mem-set32 (+ image (* 4 i)) 0))
            (%mem-set32 image #x37F)                        ; FCW
            (%mem-set32 (+ image 24) #x1F80))               ; MXCSR
          (user-avx-state-set block nil)
          ;; the old address space, once no thread runs in it
          (if (every (lambda (other) (thread-gone? (process-task/thread other))) others)
              (%address-space-free old)
              (make-thread (lambda ()
                             (do () ((every (lambda (other) (thread-gone? (process-task/thread other))) others))
                               (sleep 1/100))
                             (%address-space-free old))
                           :name "execve: old address space"))
          0)))))

(defun sys-wait4 (task pid status-address options)
  "wait4: a child that ended (PID -1 any, a pid, 0 the caller's group, below -1 the group -PID),
released, its status written Linux's way, or under WUNTRACED/WCONTINUED one that stopped or
continued (D92); 0 with WNOHANG while none has; -ECHILD without one."
  (let* ((process (process-task/process task)) (space (process/space process)))
    (flet ((reportable (child)
             (let ((report (process/report child)))
               (or (and (consp report) (logtest options +wuntraced+))
                   (and (eq report :continued) (logtest options +wcontinued+)))))
           (candidates ()
             (remove-if-not (lambda (child)
                              (cond ((> pid 0) (= (process/pid child) pid))
                                    ((= pid -1) t)
                                    ((= pid 0) (= (process/pgid child) (process/pgid process)))
                                    (t (= (process/pgid child) (- pid)))))
                            (process/children process))))
      (do () (nil)
        (let* ((all (call-with-mutex (process/lock process) #'candidates))
               (ended (find-if #'process-ended? all))
               (reported (and (not ended) (find-if #'reportable all))))
          (cond ((null all) (return (- +echild+)))
                (reported
                 ;; WUNTRACED, WCONTINUED (D92): reported once, not reaped
                 (let ((report nil))
                   (call-with-mutex (process/lock reported)
                                    (lambda () (when (reportable reported)
                                                 (setq report (process/report reported))
                                                 (setf (process/report reported) nil))))
                   (when report
                     (return
                       (if (or (= status-address 0)
                               (user-write-u32 space status-address
                                                (if (consp report) (logior (ash (cdr report) 8) #x7F) #xFFFF)))
                           (process/pid reported)
                           (- +efault+))))))
                (ended
                 (process-wait ended)
                 (call-with-mutex (process/lock process)
                                  (lambda () (setf (process/children process) (remove ended (process/children process)))))
                 (return
                   (if (or (= status-address 0)
                           (user-write-u32 space status-address
                                            (if (process/exit-code ended)
                                                (ash (logand (process/exit-code ended) 255) 8)
                                                (logand (process/signal ended) 127))))
                       (process/pid ended)
                       (- +efault+))))
                ((logtest options +wnohang+) (return 0))
                ((eq (task-wait (process-task/block task) nil
                                 (lambda () (some (lambda (child) (or (process-ended? child) (reportable child))) all)))
                     :interrupted)
                 (return (- +eintr+)))))))))

(defun sys-setpgid (process pid pgid)
  "Set the group of PROCESS or one of its children.  PID zero selects PROCESS and PGID zero uses
the selected process's PID."
  (let ((target (cond ((or (= pid 0) (= pid (process/pid process))) process)
                      (t (find pid (process/children process) :key #'process/pid)))))
    (cond ((null target) (- +esrch+))
          ((< pgid 0) (- +einval+))
          (t (setf (process/pgid target) (if (= pgid 0) (process/pid target) pgid)) 0))))

(defun sys-tgkill (process tgid tid signal)
  "Send SIGNAL to live thread TID in PROCESS after checking TGID if supplied.  Signal zero only
checks the target."
  (let ((task (find tid (live-tasks process) :key #'process-task/tid)))
    (cond ((or (null task) (and tgid (/= tgid (process/pid process)))) (- +esrch+))
          ((not (<= 0 signal 64)) (- +einval+))
          ((= signal 0) 0)
          (t (signal-task task signal) 0))))

(defun sys-sigaction (task signal new old)
  "Report the previous disposition at OLD and install the one at NEW when those addresses are
nonzero.  Drop pending instances of a newly ignored signal."
  (let* ((process (process-task/process task)) (space (process/space process)))
    (cond ((not (<= 1 signal 64)) (- +einval+))
          ((and (/= new 0) (member signal '(9 19))) (- +einval+))
          (t (let ((previous (aref (process/actions process) signal)))
               (when (/= old 0)
                 (let ((b (zero-octets 32)))
                   (when previous
                     (let ((i 0))
                       (dolist (value previous) (put-u64 b (* 8 i) value) (incf i))))
                   (unless (user-write space old b) (return-from sys-sigaction (- +efault+)))))
               (when (/= new 0)
                 (let ((b (user-read space new 32)))
                   (unless b (return-from sys-sigaction (- +efault+)))
                   (let ((action (list (u64 b 0) (u64 b 8) (u64 b 16) (logandc2 (u64 b 24) +unblockable+))))
                     (call-with-mutex
                      (process/lock process)
                      (lambda ()
                        (setf (aref (process/actions process) signal) (if (eql (first action) +sig-dfl+) nil action))
                        ;; ignored now: whatever is pending is dropped
                        (when (or (eql (first action) +sig-ign+)
                                  (and (eql (first action) +sig-dfl+) (default-ignored? signal)))
                          (dolist (other (process/tasks process))
                            (setf (process-task/pending other) (logandc2 (process-task/pending other) (ash 1 (1- signal)))))))))))
               0)))))

(defun sys-sigprocmask (task how new old)
  "Optionally save TASK's mask at OLD, then block, unblock or replace signals from NEW according to
HOW.  SIGKILL and SIGSTOP remain unblocked."
  (let ((space (process/space (process-task/process task))))
    (when (/= old 0)
      (let ((b (make-array 8 :element-type '(unsigned-byte 8))))
        (put-u64 b 0 (process-task/mask task))
        (unless (user-write space old b) (return-from sys-sigprocmask (- +efault+)))))
    (if (= new 0)
        0
        (let ((set (user-u64 space new)))
          (cond ((null set) (- +efault+))
                ((not (<= +sig-block+ how +sig-setmask+)) (- +einval+))
                (t (let ((set (logand set #xFFFFFFFFFFFFFFFF)))
                     (call-with-mutex
                      (process/lock (process-task/process task))
                      (lambda ()
                        (setf (process-task/mask task)
                              (logandc2 (constant-case how
                                          (+sig-block+ (logior (process-task/mask task) set))
                                          (+sig-unblock+ (logandc2 (process-task/mask task) set))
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
        (call-with-mutex (process/lock (process-task/process task))
                         (lambda ()
                           (setf (process-task/saved-mask task) (process-task/mask task)
                                 (process-task/mask task) (logandc2 mask +unblockable+))
                           (%signal-update-locked task)))
        (task-wait block nil (lambda () nil))
        (- +eintr+))))

(defun on-altstack? (task sp)
  "Test whether SP lies on TASK's enabled alternate signal stack, including its initial top."
  (and (/= (process-task/altstack-flags task) +ss-disable+)
       (< (process-task/altstack-sp task) sp (+ (process-task/altstack-sp task) (process-task/altstack-size task) 1))))

(defun altstack-bytes (task sp)
  "stack_t for TASK's alternate stack as SP sees it."
  (let ((b (zero-octets 24)))
    (put-u64 b 0 (process-task/altstack-sp task))
    (put-u32 b 8 (cond ((on-altstack? task sp) +ss-onstack+)
                        ((= (process-task/altstack-flags task) +ss-disable+) +ss-disable+)
                        (t 0)))
    (put-u64 b 16 (process-task/altstack-size task))
    b))

(defun sys-sigaltstack (task frame new old)
  "Query or change TASK's alternate signal stack using user stack_t records.  Refuse changes while
running on that stack."
  (let ((space (process/space (process-task/process task))) (sp (%frame-word frame #.(djos-constants:frame-offset :rsp))))
    (when (and (/= old 0) (not (user-write space old (altstack-bytes task sp))))
      (return-from sys-sigaltstack (- +efault+)))
    (if (= new 0)
        0
        (let ((b (user-read space new 24)))
          (cond ((null b) (- +efault+))
                ((on-altstack? task sp) (- +eperm+))
                ((logtest (little-endian-u32 b 8) +ss-disable+)
                 (setf (process-task/altstack-flags task) +ss-disable+ (process-task/altstack-sp task) 0 (process-task/altstack-size task) 0)
                 0)
                ((< (u64 b 16) 2048) (- +enomem+))
                (t (setf (process-task/altstack-sp task) (u64 b 0)
                         (process-task/altstack-size task) (u64 b 16)
                         (process-task/altstack-flags task) 0)
                   0))))))

;; struct sigcontext's general registers, in its order, as offsets in the kernel's frame: R8-R15,
;; RDI, RSI, RBP, RBX, RDX, RAX, RCX, RSP, RIP, RFLAGS
(defparameter *sigcontext-registers* '#.(mapcar #'djos-constants:frame-offset
                   '(:r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15 :rdi :rsi :rbp :rbx :rdx :rax :rcx :rsp :rip :rflags))
  "Offsets in the kernel frame ordered as the general registers and flags in Linux sigcontext.")

(defconstant +fp-xstate-magic1+ #x46505853
  "Linux's FP_XSTATE_MAGIC1, at +FP-SW-BYTES+: an XSAVE area follows the FXSAVE image.")
(defconstant +fp-xstate-magic2+ #x46505845 "Linux's FP_XSTATE_MAGIC2, the word after the XSAVE area.")
(defconstant +fp-sw-bytes+ 464
  "Offset in a signal frame's FXSAVE image of Linux's struct _fpx_sw_bytes: the magic, the size with the
second magic, the state components (64 bits) and the XSAVE area's size.")
(defconstant +uc-fp-xstate+ 1 "Linux's UC_FP_XSTATE in uc_flags: the signal frame has an XSAVE area.")
(defparameter *avx-components*
  '#.(list (list djos-constants:+xstate-avx+ djos-constants:+avx-state-offset+ djos-constants:+avx-state-bytes+)
           (list djos-constants:+xstate-avx-512+ djos-constants:+avx-512-state-offset+ djos-constants:+avx-512-state-bytes+))
  "The state beyond SSE: components (bits in XCR0), offset in a save area, size.")

(defun copy-avx-components (from from-offset to to-offset components)
  "Copy the state of COMPONENTS between a USER-AVX-STATE and a signal frame's XSAVE area.  FROM-OFFSET and
TO-OFFSET are functions from an offset in a save area to the one in FROM and in TO.  TO."
  (dolist (part *avx-components* to)
    (destructuring-bind (bits offset size) part
      (when (logtest components bits)
        (let ((start (funcall from-offset offset)))
          (replace to from :start1 (funcall to-offset offset) :start2 start :end2 (+ start size)))))))

(defun avx-state-place (offset)
  "Where the save area's OFFSET is in a USER-AVX-STATE."
  (- offset #.djos-constants:+xsave-header-offset+))

(defvar *avx-512-standard-offset* nil
  "Where AVX-512's components start in the standard XSAVE format of this boot's CPU, or NIL before it is asked.")

(defun standard-xsave-place (offset)
  "Where the component at OFFSET in a save area is in the standard format, by which programs read a signal frame."
  (if (>= offset #.djos-constants:+avx-512-state-offset+)
      (+ offset (- (or *avx-512-standard-offset* (setq *avx-512-standard-offset* (%cpuid #xD 5 1)))
                   #.djos-constants:+avx-512-state-offset+))
      offset))

(defun standard-xsave-size ()
  "The size of an XSAVE area in the standard format, as CPUID gives it to programs."
  (if (avx-512?)
      (standard-xsave-place #.djos-constants:+user-xsave-bytes+)
      #.djos-constants:+avx-512-state-offset+))

(defun signal-float-size ()
  "The size of a signal frame's x87, SSE, AVX and AVX-512 state."
  (if (avx?) (+ (standard-xsave-size) 4) #.djos-constants:+user-fxsave-bytes+))

(defconstant +signal-frame-bytes+ 440 "The size of Linux's struct rt_sigframe: return address, ucontext and siginfo.")

(defun signal-stack-size ()
  "The most a signal frame takes of an alternate stack, with its alignment: AT_MINSIGSTKSZ."
  (+ (signal-float-size) 63 +signal-frame-bytes+ 15 8))

(defun signal-float-state (block)
  "Ring 3's x87, SSE, AVX and AVX-512 state as a Linux signal frame has it: the FXSAVE image, and with AVX
(D226, D228) the rest of the XSAVE area, in the standard format, and the second magic."
  (let ((b (zero-octets (signal-float-size))))
    (dotimes (i #.(/ djos-constants:+user-fxsave-bytes+ 4))
      (put-u32 b (* 4 i) (%mem-ref32 (+ (- block #.djos-constants:+user-xsave-bytes+) (* 4 i)))))
    (when (avx?)
      (let* ((high (user-avx-state block)) (used (if high (aref high 0) 0)) (size (standard-xsave-size)))
        (put-u32 b +fp-sw-bytes+ +fp-xstate-magic1+)
        (put-u32 b (+ +fp-sw-bytes+ 4) (length b))
        (put-u64 b (+ +fp-sw-bytes+ 8) (logior 3 (saved-components)))
        (put-u32 b (+ +fp-sw-bytes+ 16) size)
        (put-u64 b #.djos-constants:+xsave-header-offset+ (logior 3 used))
        (copy-avx-components high #'avx-state-place b #'standard-xsave-place used)
        (put-u32 b size +fp-xstate-magic2+)))
    b))

(defun signal-avx-state (space fpstate image)
  "The USER-AVX-STATE in the signal frame's state at FPSTATE, whose FXSAVE image is IMAGE; NIL, all zero,
when it has none, as Linux takes it.  Components it leaves out are zero."
  (when (and (avx?) (= (little-endian-u32 image +fp-sw-bytes+) +fp-xstate-magic1+))
    (let* ((size (standard-xsave-size)) (b (user-read space fpstate (+ size 4))))
      (when (and b (= (little-endian-u32 b size) +fp-xstate-magic2+))
        (let ((used (logand (saved-components) (little-endian-u32 image (+ +fp-sw-bytes+ 8))
                            (little-endian-u32 b #.djos-constants:+xsave-header-offset+))))
          (unless (zerop used)
            (let ((state (zero-octets (avx-state-size used))))
              (put-u64 state 0 used)
              (when (avx-512?) (put-u64 state 8 (logior #.djos-constants:+xstate-compact+ (saved-components))))
              (copy-avx-components b #'standard-xsave-place state #'avx-state-place used))))))))

(defun push-signal-frame (task frame block signal action code address)
  "Builds Linux's rt_sigframe for SIGNAL on TASK's stack (its alternate stack for SA_ONSTACK) and
points the frame at the handler of ACTION; T, or NIL (and the process ends) when the stack cannot
take it."
  (destructuring-bind (handler flags restorer mask) action
    (let* ((process (process-task/process task))
           (space (process/space process))
           (rsp (%frame-word frame #.(djos-constants:frame-offset :rsp)))
           (alternate (and (logtest flags +sa-onstack+) (/= (process-task/altstack-flags task) +ss-disable+)
                           (not (on-altstack? task rsp))))
           (top (if alternate (+ (process-task/altstack-sp task) (process-task/altstack-size task)) (- rsp 128)))
           (floats (signal-float-state block))
           (fpstate (logandc2 (- top (length floats)) 63))
           (start (- (logandc2 (- fpstate +signal-frame-bytes+) 15) 8))
           (b (zero-octets +signal-frame-bytes+))
           (vector (%mem-ref32 (+ block #.(djos-constants:thread-offset :fault)))))
      (put-u64 b 0 restorer)                                  ; the handler's return address
      (put-u64 b 8 (if (avx?) (logior 6 +uc-fp-xstate+) 6))    ; uc_flags: UC_SIGCONTEXT_SS, UC_STRICT_RESTORE_SS
      (replace b (altstack-bytes task rsp) :start1 24)        ; uc_stack
      (let ((i 0))
        (dolist (offset *sigcontext-registers*)
          (put-u64 b (+ 48 (* 8 i)) (%frame-word frame offset))
          (incf i)))
      (put-u64 b (+ 48 144) (logior (%frame-word frame #.(djos-constants:frame-offset :cs)) (ash (%frame-word frame #.(djos-constants:frame-offset :ss)) 48)))
      (put-u64 b (+ 48 152) (if (= code +si-kernel+) 0 (%frame-word block #.(djos-constants:thread-offset :fault-code))))   ; err
      (put-u64 b (+ 48 160) (if (= code +si-kernel+) 0 vector))                       ; trapno
      (put-u64 b (+ 48 168) (or (process-task/saved-mask task) (process-task/mask task)))     ; oldmask
      (put-u64 b (+ 48 176) address)                                           ; cr2
      (put-u64 b (+ 48 184) fpstate)
      (put-u64 b 304 (or (process-task/saved-mask task) (process-task/mask task))) ; uc_sigmask: sigreturn restores it
      (put-u32 b 312 signal)                                  ; siginfo: si_signo, si_errno, si_code
      (put-u32 b 320 (ldb (byte 32 0) code))
      (put-u64 b 328 address)                                 ; si_addr, or si_pid and si_uid
      ;; a frame that does not fit the alternate stack would run into what is below it
      (unless (and (or (not alternate) (>= start (process-task/altstack-sp task)))
                   (user-write space start b) (user-write space fpstate floats))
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
       (process/lock process)
       (lambda ()
         (setf (process-task/saved-mask task) nil)                       ; in the frame now
         (setf (process-task/mask task)
               (logandc2 (logior (process-task/mask task) mask
                                 (if (logtest flags +sa-nodefer+) 0 (ash 1 (1- signal))))
                         +unblockable+))
         (when (logtest flags +sa-resethand+)
           (setf (aref (process/actions process) signal) nil))
         (%signal-update-locked task)))
      t)))

(defun deliver-signal (task frame block)
  "The kernel's return to ring 3 found TASK's :SIGNAL word set: the lowest signal it does not block
goes to its handler (T), is dropped (T), or ends the process (NIL)."
  (let* ((process (process-task/process task)) (signal nil) (action nil))
    (job-control-point task)
    (call-with-mutex
     (process/lock process)
     (lambda ()
       (let ((ready (logandc2 (process-task/pending task) (process-task/mask task))))
         (unless (zerop ready)
           (setq signal (integer-length (logand ready (- ready))))
           (setf (process-task/pending task) (logandc2 (process-task/pending task) (ash 1 (1- signal))))
           (setq action (aref (process/actions process) signal))))
       (%signal-update-locked task)))
    (unless (and signal action (not (member (first action) '(0 1))))
      ;; no handler runs: a mask rt_sigsuspend replaced comes back now (D89)
      (call-with-mutex (process/lock process)
                       (lambda ()
                         (when (process-task/saved-mask task)
                           (setf (process-task/mask task) (process-task/saved-mask task) (process-task/saved-mask task) nil)
                           (%signal-update-locked task)))))
    (cond ((null signal) t)
          ((and action (eql (first action) +sig-ign+)) t)
          ((and (stop-signal? signal) (or (null action) (eql (first action) +sig-dfl+)))
           (process-stop process signal)
           (stopped-wait task)
           t)
          ((or (null action) (eql (first action) +sig-dfl+))
           (if (default-ignored? signal) t (progn (process-end process nil signal) nil)))
          (t (%mem-set32 (+ block #.(djos-constants:thread-offset :fault)) 0)
             ;; from this process
             (push-signal-frame task frame block signal action (ldb (byte 32 0) +si-tkill+) (process/pid process))))))

(defun sys-sigreturn (task frame block)
  "rt_sigreturn: the registers, signal mask, alternate stack and x87, SSE, AVX and AVX-512 state the signal frame at
the stack pointer saved, the handler's changes included.  The frame's vector slot tells the kernel
to keep RAX as restored."
  (let* ((process (process-task/process task)) (space (process/space process))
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
            (%mem-set32 (+ (- block #.djos-constants:+user-xsave-bytes+) (* 4 i)) (little-endian-u32 image (* 4 i))))
          (user-avx-state-set block (signal-avx-state space fpstate image)))))
    (call-with-mutex
     (process/lock process)
     (lambda ()
       (setf (process-task/mask task) (logandc2 (u64 b 296) +unblockable+))
       (%signal-update-locked task)))
    (unless (on-altstack? task (%frame-word frame #.(djos-constants:frame-offset :rsp)))
      (if (logtest (little-endian-u32 b 24) +ss-disable+)
          (setf (process-task/altstack-flags task) +ss-disable+)
          (when (>= (u64 b 32) 2048)
            (setf (process-task/altstack-sp task) (u64 b 16) (process-task/altstack-size task) (u64 b 32)
                  (process-task/altstack-flags task) 0))))
    (%frame-set frame #.(djos-constants:frame-offset :vector) +process-frame-sigreturn+)
    t))
