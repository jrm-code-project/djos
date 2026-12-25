;;; -*- mode: lisp; -*-
;;;; Foreign programs: exceptions, waiting, clocks, threads, futexes, signals and job control (D86, D87, D92).
;;;; Part of the foreign-program runtime begun in processes.lisp.

(in-package "DJOS-SYSTEM")

;;; Exceptions (D86)

(defun exception-signal (vector)
  "The signal Linux sends for an exception's VECTOR."
  (case vector
    ((0 16 19) +sigfpe+)               ; #DE, #MF, #XM
    (6 +sigill+)                       ; #UD
    ((1 3) +sigtrap+)                  ; #DB, #BP
    (17 +sigbus+)                      ; #AC
    (t +sigsegv+)))

(defun fill-faulted-page (process vector code address)
  "The exception VECTOR with CODE at ADDRESS in PROCESS: T when it is a page fault in a mapping that allows
the access, whose page is there now; :NONE when no memory is left for it; else NIL."
  (and (= vector 14)
       (call-with-mutex
        (process/memory-lock process)
        (lambda ()
          (let* ((v (vma-at process address))
                 (protection (if v (vma/protection v) 0))
                 (space (process/space process))
                 (page (logandc2 address #.djos-constants:+hw-page-mask+)))
            (cond ((and v (logbitp 0 code) (logbitp 1 code) (logbitp 1 protection))
                   ;; a write to a page shared since a fork (D89): a frame of its own
                   (or (eql 1 (%user-unshare space page))
                       (user-page-writable? space page)))   ; another thread was first (D191)
                  ((not (and v (not (logbitp 0 code))           ; not present
                             (if (logbitp 1 code) (logbitp 1 protection) (/= protection 0))
                             (or (not (logbitp 4 code)) (logbitp 2 protection))))
                   nil)
                  ((/= 0 (%user-query space page)) t)         ; another thread filled it first
                  ((fill-page space v page) t)
                  (t :none)))))))

(defun %user-exception (task frame block)
  "An exception TASK took in ring 3: a page fault in a mapping that allows the access gets its page
and the thread goes on (T); anything else is a signal, which a handler the program installed takes,
else it ends the process (NIL)."
  (let* ((process (process-task/process task))
         (vector (%mem-ref32 (+ block #.(djos-constants:thread-offset :fault))))
         (code (%frame-word block #.(djos-constants:thread-offset :fault-code)))
         (address (%frame-word block #.(djos-constants:thread-offset :fault-address))))
    (case (fill-faulted-page process vector code address)
      ((t) (return-from %user-exception t))
      (:none (process-end process nil +sigkill+)      ; no memory: as Linux's OOM killer
             (return-from %user-exception nil)))
    (when (process/library-rpc process)
      (record-library-fault (or (process-task/library-rpc task) (process/library-rpc process))
                            vector frame address code)
      (process-end process nil (exception-signal vector))
      (return-from %user-exception nil))
    (let* ((signal (exception-signal vector))
           (action (aref (process/actions process) signal)))
      (if (and action (> (first action) +sig-ign+) (not (logbitp (1- signal) (process-task/mask task))))
          (push-signal-frame task frame block signal action
                              ;; si_code: the page fault's, else the kernel's
                              (if (= vector 14) (if (logbitp 0 code) +segv-accerr+ +segv-maperr+) +si-kernel+)
                              (if (= vector 14) address (%frame-word frame #.(djos-constants:frame-offset :rip))))
          (progn (format *error-output* "~&DJOS: ~A ends on exception ~D (code ~X) at RIP ~X, address ~X, signal ~D~%"
                         (process/path process) vector code
                         (%frame-word frame #.(djos-constants:frame-offset :rip)) address signal)
                 (process-end process nil signal) nil)))))

(defun process-end (process exit-code signal)
  "Records how PROCESS ended, the first of several endings, and ends each of its threads at its
next return to ring 3 (D86, D87)."
  (let ((first nil))
    (call-with-mutex (process/lock process)
                     (lambda ()
                       (unless (or (process/exit-code process) (process/signal process))
                         (setf (process/exit-code process) exit-code (process/signal process) signal
                               first t))))
    (dolist (task (process/tasks process)) (kill-task task))
    ;; its descriptors close as it ends, not when it is released: a reader of a pipe it wrote to
    ;; sees the end before anyone waits for it (D89)
    (when first (process-close-all process))
    ;; its parent learns of it: SIGCHLD (ignored unless caught) and a wake-up for wait4 (D89)
    (let ((parent (process/parent process)))
      (when (and first parent)
        (signal-process parent +sigchld+)
        (wake-process parent)))))

(defun call-with-task-block (task function)
  "Call FUNCTION with the address of TASK's thread block, holding the kernel lock, or return NIL if TASK has
no thread yet or its thread is gone.  A dead thread's block goes to the next thread made, perhaps another
program's, and only under the kernel lock: a write outside it could reach that thread (D209)."
  (%with-kernel-lock
    (let ((block (process-task/block task)))
      (unless (or (eql block 0) (thread-gone? (process-task/thread task)))
        (funcall function block)))))

(defun start-task (task make-block)
  "Call MAKE-BLOCK, which makes TASK's ring-3 thread and returns its block or 0, and record the thread before
the block can be reused.  Return the block or 0."
  (let ((thread (process-task/thread task)))
    (%with-kernel-lock
      (let ((block (funcall make-block)))
        (unless (eql block 0)
          (setf (thread/id thread) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id)))
                (thread/block thread) block
                (process-task/block task) block))
        block))))

(defun kill-task (task)
  "Mark TASK's thread for termination on return to user mode and wake it if it has a block."
  (call-with-task-block task
    (lambda (block)
      (%mem-set32 (+ block #.(djos-constants:thread-offset :kill)) 1)
      (%wake-block block))))

;;; Waiting (D87): a task blocks on its thread block's :WAKE word, which every waker changes

(defun %wake-block (block)
  "Change the :WAKE word of the thread block BLOCK.  Under the kernel lock, which serializes the changes."
  (let ((word (+ block #.(djos-constants:thread-offset :wake))))
    (%mem-set32 word (logand (1+ (%mem-ref32 word)) #xFFFFFFFF))))

(defun wake-task (task)
  "Changes TASK's :WAKE word, so that a wait of it looks again."
  (call-with-task-block task #'%wake-block))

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

(defun poll-timeout (space address)
  "Decode one optional relative timespec. Only a null pointer means infinity.
Return nanoseconds and a separate negative errno on failure."
  (when (zerop address) (return-from poll-timeout (values nil nil)))
  (let ((bytes (user-read space address 16)))
    (unless bytes (return-from poll-timeout (values nil (- +efault+))))
    (let ((seconds (u64 bytes 0)) (nanos (u64 bytes 8)))
      (if (or (logbitp 63 seconds) (>= nanos 1000000000))
          (values nil (- +einval+))
          (values (+ (* seconds 1000000000) nanos) nil)))))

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

(defun sys-clone (task block flags stack parent-tid child-tid tls &optional library-rpc)
  "clone: a thread with CLONE_VM and CLONE_THREAD; a child process without CLONE_VM (D89)."
  (unless (logtest flags +clone-vm+)
    (return-from sys-clone (sys-fork task block flags child-tid)))
  (unless (logtest flags +clone-thread+)
    (return-from sys-clone (- +enosys+)))             ; a process sharing memory: not yet
  (unless (or (not (logtest flags +clone-settls+)) (user-span? tls 0))
    (return-from sys-clone (- +eperm+)))              ; an FS base no WRMSR takes (D191)
  (let* ((process (process-task/process task))
         (space (process/space process))
         (tid (call-with-mutex *process-lock* (lambda () (prog1 *next-pid* (incf *next-pid*)))))
         (thread (build-thread (format nil "~A ~D" (process/path process) tid) nil))
         (child (make-task process thread tid)))
    (setf (process-task/mask child) (process-task/mask task)
          (process-task/library-rpc child) library-rpc)
    (when (logtest flags +clone-child-cleartid+) (setf (process-task/clear-tid child) child-tid))
    (when (logtest flags +clone-parent-settid+) (user-write-u32 space parent-tid tid))
    (when (logtest flags +clone-child-settid+) (user-write-u32 space child-tid tid))
    (call-with-mutex *process-lock* (lambda () (push (cons thread child) *processes*)))
    (call-with-mutex (process/lock process) (lambda () (setf (process/tasks process)
                                                             (cons child (process/tasks process)))))
    (let ((new (start-task child
                           (lambda ()
                             (%user-thread-clone
                              space stack
                              (if (logtest flags +clone-settls+)
                                  tls
                                  (+ (%mem-ref32 (+ block #.(djos-constants:thread-offset :fs-base))) (ash (%mem-ref32 (+ block #.(+ (djos-constants:thread-offset :fs-base) 4))) 32)))
                              thread)))))
      (cond ((eql new 0)
             (call-with-mutex *process-lock* (lambda () (setq *processes* (remove thread *processes* :key #'car))))
             (call-with-mutex (process/lock process) (lambda () (setf (process/tasks process) (remove child (process/tasks process)))))
             (- +eagain+))
            (t (when (or (process/exit-code process) (process/signal process)) (kill-task child))
               tid)))))

(defun task-exit (task code)
  "exit: TASK's thread ends (NIL); the last one to end ends the process with CODE."
  (let* ((process (process-task/process task)) (address (process-task/clear-tid task)))
    (unless (eql address 0)
      (user-write-u32 (process/space process) address 0)
      (futex-wake process address 1))
    (when (call-with-mutex (process/lock process)
                           (lambda ()
                             (setf (process-task/exited task) t)
                             (every #'process-task/exited (process/tasks process))))
      (process-end process code nil))
    nil))

;;; Futexes (D87): waiters queue in Lisp per address; each blocks on its own :WAKE word

(defun futex-dequeue (process task)
  "Remove TASK from its futex queue in PROCESS and discard the queue if it becomes empty."
  (let ((address (process-task/futex task)))
    (when address
      (setf (gethash address (process/futexes process)) (remove task (gethash address (process/futexes process))))
      (when (null (gethash address (process/futexes process))) (remhash address (process/futexes process)))
      (setf (process-task/futex task) nil))))

(defun futex-wake (process address count &optional requeue-address (requeue 0))
  "Wakes up to COUNT tasks waiting at ADDRESS, then moves up to REQUEUE of the rest to
REQUEUE-ADDRESS; returns how many it woke and moved."
  (let ((woken '()) (moved 0))
    (call-with-mutex
     (process/lock process)
     (lambda ()
       (let ((queue (gethash address (process/futexes process))))
         (do () ((not (and queue (< (length woken) count))))
           (let ((task (pop queue)))
             (setf (process-task/woken task) t (process-task/futex task) nil)
             (push task woken)))
         (when requeue-address
           (do () ((not (and queue (< moved requeue))))
             (let ((task (pop queue)))
               (setf (process-task/futex task) requeue-address)
               (setf (gethash requeue-address (process/futexes process))
                     (append (gethash requeue-address (process/futexes process)) (list task)))
               (incf moved))))
         (if queue
             (setf (gethash address (process/futexes process)) queue)
             (remhash address (process/futexes process))))))
    (dolist (task woken) (wake-task task))
    (+ (length woken) moved)))

(defun futex-wait (task block address value deadline)
  "Queue TASK only if the word at ADDRESS still matches VALUE.  Return zero on wake or a negative
errno on mismatch, fault, timeout or interruption."
  (let* ((process (process-task/process task))
         (queued (call-with-mutex
                  (process/lock process)
                  (lambda ()
                    (let ((now (user-u32 (process/space process) address)))
                      (cond ((null now) :fault)
                            ((/= now (logand value #xFFFFFFFF)) :again)
                            (t (setf (process-task/woken task) nil (process-task/futex task) address)
                               (setf (gethash address (process/futexes process))
                                     (append (gethash address (process/futexes process)) (list task)))
                               t)))))))
    (case queued
      (:fault (- +efault+))
      (:again (- +eagain+))
      (t (let ((how (task-wait block deadline (lambda () (process-task/woken task)))))
           (if (eq how :done)
               0
               (call-with-mutex (process/lock process)
                                (lambda ()
                                  (cond ((process-task/woken task) 0)   ; the wake came meanwhile: it counts
                                        (t (futex-dequeue process task)
                                           (if (eq how :timeout) (- +etimedout+) (- +eintr+))))))))))))

(defun sys-futex (task block address op value timeout address2 value3)
  "Dispatch Linux futex waits, wakes and requeues for process-local addresses.  Bitset waits use
absolute deadlines; bit masks do not filter waiters."
  (let* ((process (process-task/process task)) (space (process/space process))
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

(defun default-ignored? (signal)
  "Test for a signal ignored by default, including SIGCONT despite its separate resume effect."
  ;; SIGCHLD, SIGCONT (which continues a stopped process all the same, D92), SIGURG, SIGWINCH
  (member signal '(17 18 23 28)))

(defun %signal-update-locked (task)
  "Under the process lock, set TASK's :SIGNAL word and wake it for a pending unblocked signal or a
stopped process.  Otherwise clear the word."
  (let ((ready (or (/= 0 (logandc2 (process-task/pending task) (process-task/mask task)))
                   (process/stopped (process-task/process task)))))
    (call-with-task-block task
      (lambda (block)
        (%mem-set32 (+ block #.(djos-constants:thread-offset :signal)) (if ready 1 0))
        (when ready (%wake-block block))))))

(defun signal-update (task)
  "Refresh TASK's signal notification under the process lock and wake it if attention is needed."
  (call-with-mutex (process/lock (process-task/process task)) (lambda () (%signal-update-locked task))))

(defun signal-task (task signal)
  "Sends SIGNAL to TASK: pending until it does not block it."
  (let* ((process (process-task/process task))
         ;; D92: a stop from the terminal is discarded in an orphaned group
         (discard (and (member signal '(20 21 22)) (default-action? process signal)
                       (orphaned-group? (process/pgid process) (process/sid process)))))
    (cond ((= signal +sigkill+) (process-end process nil +sigkill+))
          (t
           (when (= signal +sigcont+) (process-continue process))
           (call-with-mutex
            (process/lock process)
            (lambda ()
              (when (stop-signal? signal)    ; a stop forgets a pending SIGCONT
                (dolist (k (process/tasks process)) (setf (process-task/pending k) (logandc2 (process-task/pending k) (ash 1 17)))))
              (let ((action (aref (process/actions process) signal)))
                (unless (or discard
                            (and action (eql (first action) +sig-ign+))
                            (and (or (null action) (eql (first action) +sig-dfl+)) (default-ignored? signal)))
                  (setf (process-task/pending task) (logior (process-task/pending task) (ash 1 (1- signal))))
                  (%signal-update-locked task)))))))))

;;; Job control (D92)

(defconstant +stop-bits+ (ash #b1111 18) "The pending bits of SIGSTOP, SIGTSTP, SIGTTIN and SIGTTOU.")

(defun stop-signal? (signal)
  "Recognize SIGSTOP, SIGTSTP, SIGTTIN and SIGTTOU as job-control stop signals."
  (member signal '(19 20 21 22)))

(defun default-action? (process signal)
  "Test whether PROCESS uses the default disposition for SIGNAL."
  (let ((action (aref (process/actions process) signal)))
    (or (null action) (eql (first action) +sig-dfl+))))

(defun orphaned-group? (pgid sid)
  "True when no live process of group PGID has a live parent in another group of session SID:
POSIX's orphaned process group, which nothing could continue once stopped (D92)."
  (notany (lambda (p)
            (and (= (process/pgid p) pgid) (not (process-ended? p))
                 (let ((parent (process/parent p)))
                   (and parent (not (process-ended? parent))
                        (/= (process/pgid parent) pgid) (= (process/sid parent) sid)))))
          (all-processes)))

(defun notify-parent (process)
  "PROCESS stopped or continued: its parent gets SIGCHLD, unless its action has SA_NOCLDSTOP, and a
wake-up for wait4."
  (let ((parent (process/parent process)))
    (when (and parent (not (process-ended? parent)))
      (let ((action (aref (process/actions parent) +sigchld+)))
        (unless (and action (logtest (second action) +sa-nocldstop+))
          (signal-process parent +sigchld+)))
      (wake-process parent))))

(defun process-stop (process signal)
  "Stops PROCESS by SIGNAL, unless it is stopped or ended: each of its threads stops at its next
return to ring 3 or in the wait it is blocked in (D92)."
  (let ((first nil))
    (call-with-mutex (process/lock process)
                     (lambda ()
                       (unless (or (process/stopped process) (process-ended? process))
                         (setf (process/stopped process) signal
                               (process/report process) (cons :stopped signal)
                               first t)
                         (dolist (k (process/tasks process)) (%signal-update-locked k)))))
    (when first (notify-parent process))))

(defun process-continue (process)
  "SIGCONT: PROCESS forgets its pending stop signals and, if stopped, runs again (D92)."
  (let ((was nil))
    (call-with-mutex (process/lock process)
                     (lambda ()
                       (dolist (k (process/tasks process))
                         (setf (process-task/pending k) (logandc2 (process-task/pending k) +stop-bits+)))
                       (when (process/stopped process)
                         (setf (process/stopped process) nil (process/report process) :continued was t))
                       (dolist (k (process/tasks process)) (%signal-update-locked k))))
    (when was
      (wake-process process)
      (notify-parent process))))

(defun stopped-wait (task)
  "Blocks TASK while its process is stopped: until SIGCONT or the process's end."
  (let ((block (process-task/block task)) (process (process-task/process task)))
    (do () ((or (not (process/stopped process)) (/= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :kill))))))
      (let ((seen (%mem-ref32 (+ block #.(djos-constants:thread-offset :wake)))))
        (when (and (process/stopped process) (= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :kill)))))
          (%wait-word (+ block #.(djos-constants:thread-offset :wake)) seen 100))))))

(defun job-control-point (task)
  "Where TASK would take a signal: a pending stop signal with the default action that it does not
block stops its process, and TASK waits while the process is stopped.  True when it stopped."
  (let ((process (process-task/process task)) (stop nil))
    (call-with-mutex (process/lock process)
                     (lambda ()
                       (let ((ready (logandc2 (process-task/pending task) (process-task/mask task))))
                         (dolist (signal '(19 20 21 22))
                           (when (and (logbitp (1- signal) ready) (default-action? process signal))
                             (setf (process-task/pending task) (logandc2 (process-task/pending task) (ash 1 (1- signal))))
                             (unless stop (setq stop signal)))))))
    (when stop (process-stop process stop))
    (let ((stopped (process/stopped process)))
      (when stopped (stopped-wait task))
      (signal-update task)
      (or stop stopped))))

(defun stops-in-wait (block)
  "TASK-WAIT was interrupted: true when that was only a stop, taken here, so the wait goes on."
  (let ((task (task-of-thread (current-thread-object))))
    (and task (eql (process-task/block task) block)
         (job-control-point task)
         (= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :signal))))
         (= 0 (%mem-ref32 (+ block #.(djos-constants:thread-offset :kill)))))))

(defun live-tasks (process)
  "Return PROCESS's tasks excluding those that exited or lost their kernel thread blocks."
  (remove-if (lambda (task) (or (process-task/exited task) (thread-gone? (process-task/thread task)))) (process/tasks process)))

(defun signal-process (process signal)
  "Sends SIGNAL to PROCESS: to its first thread that does not block it, else its first thread."
  (let ((tasks (reverse (live-tasks process))))   ; the first thread first
    (when tasks
      (signal-task (or (find-if-not (lambda (task) (logbitp (1- signal) (process-task/mask task))) tasks)
                        (first tasks))
                    signal))))

(defun all-processes ()
  "The processes with a thread registered: running, or ended and not yet released."
  (call-with-mutex *process-lock*
                   (lambda () (remove-duplicates (mapcar (lambda (entry) (process-task/process (cdr entry))) *processes*)))))

(defun process-by-pid (pid)
  "Find a registered process by PID, including an ended process not yet released, or return NIL."
  (find pid (all-processes) :key #'process/pid))

(defun sys-kill (process pid signal)
  "kill: PID a process, 0 the caller's group, -1 every process, below -1 the group -PID (D89)."
  (let ((targets (cond ((= pid (process/pid process)) (list process))
                       ((> pid 0) (let ((p (process-by-pid pid))) (and p (list p))))
                       ((= pid 0) (remove (process/pgid process) (all-processes) :key #'process/pgid :test #'/=))
                       ((= pid -1) (all-processes))
                       (t (remove (- pid) (all-processes) :key #'process/pgid :test #'/=)))))
    (cond ((not (<= 0 signal 64)) (- +einval+))
          ((null targets) (- +esrch+))
          ((= signal 0) 0)
          (t (dolist (target targets) (signal-process target signal)) 0))))
