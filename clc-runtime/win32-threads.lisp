;;; -*- mode: lisp; -*-
;;;; win32-threads.lisp -- threads of Win32 programs (D151): waiting, KERNEL32's threads, events, mutexes,
;;;; semaphores and timers, thread-local slots, critical sections, slim locks, condition variables,
;;;; WaitOnAddress, one-time initialization, interlocked lists, and how a thread and
;;;; the process end.  Part of the Win32 runtime begun in win32.lisp.
;;;;
;;;; Lisp does one call of a program at a time, holding the program's lock (WIN32/LOCK), so the functions here
;;;; read and change what threads share without more care; whatever may wait lets the lock go (W-UNLOCKED).

(in-package "DJOS-SYSTEM")

(defconstant +w-tls-values+ #x1480 "In a TEB: the values of the first 64 slots.")
(defconstant +w-tls-more+ #x1780 "In a TEB: the address of the other 1024 slots' values, once there is one.")

;;; ---- waiting

(defvar *w-waiters* '() "(task . keys) of each thread of a Win32 program that waits (D152).")
(defvar *w-waiters-lock* (make-mutex :name "win32 waiters") "Over changes of *W-WAITERS*.")
(defvar *w-alertable* nil "True in a wait that a queued function (an APC) of the thread's ends; :APC once one has.")

(defun w-wait-until (test milliseconds &rest keys)
  "Block the running thread until TEST, called holding the program's lock, is true (:DONE), MILLISECONDS
(NIL: no limit) pass (:TIMEOUT), an APC ends an alertable wait (:APC), or a signal or its end interrupts it
(:INTERRUPTED).  W-NOTIFY of one of KEYS makes it look at once; without, it looks every 10 ms."
  (flet ((apc? () (and *w-alertable* (w-thread/apcs *w-thread*) (setq *w-alertable* :apc))))
    ;; as Windows does, queued functions come before a signalled object
    (cond ((apc?) :apc)
          ((funcall test) :done)
          (t (let* ((w *w*) (task (w-thread/task *w-thread*)) (entry (cons task (cons *w-thread* keys))))
               (call-with-mutex *w-waiters-lock* (lambda () (push entry *w-waiters*)))
               (unwind-protect
                    (let ((how (w-unlocked
                                (lambda ()
                                  (task-wait (process-task/block task) (and milliseconds (deadline-after (floor (* milliseconds 1000000))))
                                             (lambda () (call-with-w-lock w (lambda () (or (apc?) (funcall test))))))))))
                      (if (and (eq how :done) (eq *w-alertable* :apc)) :apc how))
                 (call-with-mutex *w-waiters-lock* (lambda () (setq *w-waiters* (remove entry *w-waiters*))))))))))

(defun w-notify (key)
  "Something changed that the threads waiting with KEY, of any program, want to see."
  (dolist (entry *w-waiters*) (when (member key (rest entry)) (wake-task (first entry))))
  (w-poke-services key))

(defvar *w-objects-lock* (make-mutex :name "win32 objects") "Over the state of events, mutexes, semaphores and timers, which programs may share.")

(defun w-signaled? (object take)
  "Whether a wait for OBJECT ends now; with TAKE it does: an auto-reset event or timer is reset, a semaphore
counted down, a mutex owned."
  (cond ((process? object) (process-done? object))
        ((w-thread? object) (and (w-thread/exit-code object) t))
        ((w-file? object) (or (not (eq (w-file/console object) :input)) (> (w-typed-count object) 0)))
        ((atom object) t)
        (t (case (first object)
             (:thread (process-done? (cdr object)))
             (:event (and (second object)
                          (progn (when (and take (not (third object))) (setf (second object) nil)) t)))
             (:semaphore (and (> (second object) 0) (progn (when take (decf (second object))) t)))
             (:mutex (and (or (null (second object)) (eq (second object) *w-thread*))
                          (progn (when take (w-own-mutex object *w-thread*)) t)))
             (:timer (destructuring-bind (due period manual?) (rest object)
                       (and due (>= (monotonic-ns) due)
                            (progn (when (and take (not manual?))
                                     (setf (second object) (and (> period 0) (+ due (* period 1000000)))))
                                   t))))
             (t t)))))

(defun w-own-mutex (mutex thread)
  "THREAD takes MUTEX, once more if it has it."
  (unless (second mutex) (push mutex (w-thread/mutexes thread)))
  (setf (second mutex) thread)
  (incf (third mutex)))

(defun w-acquire (objects all)
  "If one of OBJECTS (every one with ALL) is signalled, end a wait for it: its index, plus 128 for a mutex whose
owner ended without releasing it; else NIL."
  (dolist (o objects) (when (and (consp o) (eq (first o) :event) (fourth o)) (w-check-socket-events o))) ; WSAEventSelect's
  (call-with-mutex *w-objects-lock*
    (lambda ()
      (flet ((signaled? (o) (w-signaled? o nil)))
        (let ((index (if all (and (every #'signaled? objects) 0) (position-if #'signaled? objects))) (abandoned 0))
          (when index
            (dolist (o (if all objects (list (nth index objects))) (+ index abandoned))
              (when (and (consp o) (eq (first o) :mutex) (fourth o)) (setf (fourth o) nil abandoned 128))
              (w-signaled? o t))))))))

(defun w-timers-due (objects)
  "Milliseconds until the first of OBJECTS that are timers is due, or NIL."
  (let ((times (mapcan (lambda (o)
                         (if (and (consp o) (eq (first o) :timer) (second o))
                             (list (second o))
                             '()))
                       objects)))
    (and times (max 0 (/ (- (fold-left #'min (first times) (rest times)) (monotonic-ns)) 1000000)))))

(defun w-wait-for (objects all milliseconds &optional input?)
  "Wait until one of OBJECTS (every one with ALL) is signalled: W-ACQUIRE's value; 258 when MILLISECONDS (NIL: no
limit) pass first, 192 when an APC ends the wait, or #xFFFFFFFF when it is interrupted.  The function INPUT? is one
more object, after the others, signalled when it returns true: it comes before them, and with ALL is waited for too."
  (let ((index nil) (deadline (and milliseconds (+ (monotonic-ns) (* milliseconds 1000000)))))
    (let next ()
      (let* ((left (and deadline (max 0 (/ (- deadline (monotonic-ns)) 1000000)))) (due (w-timers-due objects))
             (how (apply #'w-wait-until
                         (lambda ()
                           (setq index (let ((input (and input? (funcall input?))))
                                         (cond ((and input (not all)) (length objects))
                                               ((and input? all (not input)) nil)
                                               (t (w-acquire objects all))))))
                         (cond ((null due) left) ((null left) (max due 1/10)) (t (min left (max due 1/10)))) objects)))
        (case how
          (:done (dolist (o (if all objects (list (nth (logand index 127) objects))))
                   (when (process? o) (w-unlocked (lambda () (w-reap o)))))
                 index)
          (:timeout (if (and deadline (>= (monotonic-ns) deadline)) 258 (next)))
          (:apc 192)
          (t #xFFFFFFFF))))))

(defun w-milliseconds (n) "A wait's limit N, NIL for INFINITE." (if (= n #xFFFFFFFF) nil n))

(defun w-wait-single (handle limit)
  "Wait for HANDLE's object, LIMIT milliseconds at most: WaitForSingleObject's value."
  (let ((object (w-handle-object handle)))
    (if object (w-wait-for (list object) nil (w-milliseconds limit)) (w-fail 6 #xFFFFFFFF))))
(defun w-wait-multiple (count handles all limit &optional input?)
  "Wait for one, or if ALL is not zero for all, of the COUNT handles at HANDLES: WaitForMultipleObjects' value.  With
INPUT? (see W-WAIT-FOR) there may be none, and at most 63."
  (if (not (if input? (<= count 63) (<= 1 count 64)))
      (w-fail 87 #xFFFFFFFF)
      (let ((objects (map-range 0 count (lambda (k) (w-handle-object (w-u64 (+ handles (* 8 k))))))))
        (if (member nil objects)
            (w-fail 6 #xFFFFFFFF)
            (w-wait-for objects (/= all 0) (w-milliseconds limit) input?)))))

(define-win32 w-wait-for-single-object ("kernel32.dll" "WaitForSingleObject") (handle (limit :uint))
  "Wait for a process or a thread to end, an event, a mutex, a semaphore or a timer." (w-wait-single handle limit))
(define-win32 w-wait-for-multiple-objects ("kernel32.dll" "WaitForMultipleObjects") ((count :uint) handles (all :int) (limit :uint))
  "Wait for one or all of several objects." (w-wait-multiple count handles all limit))

(defun w-alertably (alertable? wait)
  "WAIT's value; when ALERTABLE?, functions queued to the thread (APCs) end the wait and are called, for which the
call goes to the thread's Lisp thread first (D152)."
  (cond ((not alertable?) (funcall wait))
        (*w-frame* (list :callback (lambda () (w-alertably t wait))))
        (t (let* ((*w-alertable* t) (result (funcall wait)))
             (when (eq *w-alertable* :apc) (setq *w-alertable* nil) (w-run-apcs))
             result))))
(defun w-run-apcs ()
  "Call the functions queued to the running thread, on its Lisp thread."
  (do () ((null (w-thread/apcs *w-thread*)))
    (apply #'%w-call-back (pop (w-thread/apcs *w-thread*)))))
(defun w-queue-apc (thread function &rest arguments)
  "Queue the program's FUNCTION, to be called with up to four ARGUMENTS in THREAD's next alertable wait."
  (setf (w-thread/apcs thread) (append (w-thread/apcs thread) (list (cons function arguments))))
  (w-notify thread))

(define-win32 w-wait-for-single-object-ex ("kernel32.dll" "WaitForSingleObjectEx") (handle (limit :uint) (alertable :int))
  "Wait for an object, or for a queued function." (w-alertably (/= alertable 0) (lambda () (w-wait-single handle limit))))
(define-win32 w-wait-for-multiple-objects-ex ("kernel32.dll" "WaitForMultipleObjectsEx") ((count :uint) handles (all :int) (limit :uint) (alertable :int))
  "Wait for several objects, or for a queued function." (w-alertably (/= alertable 0) (lambda () (w-wait-multiple count handles all limit))))

(defun w-message-wait (count handles limit mask flags)
  "MsgWaitForMultipleObjectsEx: wait for the COUNT handles at HANDLES or a message of the kinds in MASK (QS_ bits) that
came since the thread last looked at its queue; COUNT for a message.  FLAGS: 1 waits for all and a message, 2 for
queued functions too, 4 counts messages already looked at."
  (let ((gui (current-w-gui)))
    (w-alertably (logtest flags 2)
                 (lambda ()
                   (w-wait-multiple count handles (logand flags 1) limit
                                    (lambda ()
                                      (w-animate-cursor gui)
                                      (multiple-value-bind (all new) (w-queue-bits gui)
                                        (logtest mask (if (logtest flags 4) all new)))))))))

(define-win32 w-message-wait-for-multiple-objects ("user32.dll" "MsgWaitForMultipleObjects")
    ((count :uint) handles (all :int) (limit :uint) (mask :uint))
  "Wait for one of several objects or a new message; with ALL for every object and a message."
  (w-message-wait count handles limit mask (if (= all 0) 0 1)))
(define-win32 w-message-wait-for-multiple-objects-ex ("user32.dll" "MsgWaitForMultipleObjectsEx")
    ((count :uint) handles (limit :uint) (mask :uint) (flags :uint))
  "Wait for several objects, a message or a queued function (W-MESSAGE-WAIT)."
  (w-message-wait count handles limit mask flags))
(define-win32 w-wait-message ("user32.dll" "WaitMessage") () "Wait for a new message of any kind."
  (if (= (w-message-wait 0 0 #xFFFFFFFF #x5FF 0) 0) 1 0))
(define-win32 w-get-queue-status ("user32.dll" "GetQueueStatus") ((mask :uint))
  "The kinds of messages in the queue (high word) and of those new since the last look (low word), which this is."
  (multiple-value-bind (all new) (w-queue-bits (current-w-gui) mask)
    (logior (ash (logand all mask #xFFFF) 16) (logand new mask #xFFFF))))

(define-win32 w-sleep-ex ("kernel32.dll" "SleepEx") ((limit :uint) (alertable :int)) "Sleep, until a queued function comes."
  (w-alertably (/= alertable 0) (lambda () (if (eq (w-wait-until (lambda () nil) (w-milliseconds limit)) :apc) 192 0))))
(define-win32 w-queue-user-apc ("kernel32.dll" "QueueUserAPC") (function handle value) "Queue a function to a thread."
  (let ((thread (w-handle-object handle)))
    (cond ((not (w-thread? thread)) (w-fail 6)) ((w-thread/exit-code thread) (w-fail 31)) (t (w-queue-apc thread function value) 1))))
(define-win32 w-signal-and-wait ("kernel32.dll" "SignalObjectAndWait") (signal handle (limit :uint) (alertable :int)) "Signal one object and wait for another."
  (let ((object (w-handle-object signal)))
    (when *w-frame*
      (case (and (consp object) (first object))
        (:event (w-signal-event object)) (:mutex (w-give-mutex object)) (:semaphore (w-count-up object 1)) (t (return-from w-signal-and-wait (w-fail 6 #xFFFFFFFF)))))
    (w-alertably (/= alertable 0) (lambda () (w-wait-single handle limit)))))
(define-win32 w-switch-to-thread ("kernel32.dll" "SwitchToThread") () "Let another thread run." (w-unlocked #'thread-yield) 1)

;;; ---- events, semaphores, mutexes and timers

(defun w-object-of (handle kind)
  "HANDLE's object, a list whose first element is KIND, or NIL with error 6."
  (let ((object (w-handle-object handle)))
    (if (and (consp object) (eq (first object) kind)) object (progn (w-fail 6) nil))))

;;; Their names are one table for every program (D152); Windows keeps one for each session and one for all.

(defvar *w-names* '() "(name object handles) of the objects with a name, HANDLES counting those of every program.")
(defvar *w-names-lock* (make-mutex :name "win32 names") "Over *W-NAMES*.")
(defun call-with-w-names (thunk)
  "Call THUNK holding the lock of the names."
  (call-with-recursive-mutex *w-names-lock* thunk))
(defun w-keep-name (object)
  "Another handle has OBJECT, which may have a name."
  (when *w-names* (call-with-w-names (lambda () (let ((entry (find object *w-names* :key #'second))) (when entry (incf (third entry))))))))
(defun w-drop-name (object)
  "A handle of OBJECT has closed; a name goes with the last."
  (when *w-names*
    (call-with-w-names (lambda ()
                         (let ((entry (find object *w-names* :key #'second)))
                           (when (and entry (<= (decf (third entry)) 0)) (setq *w-names* (remove entry *w-names*))))))))
(defun w-plain-name (name)
  "NAME without its session, NIL for none."
  (cond ((or (null name) (string= name "")) nil)
        ((eql (mismatch "Global\\" name) 7) (subseq name 7))
        ((eql (mismatch "Local\\" name) 6) (subseq name 6))
        (t name)))

(defun w-create-named (name object)
  "A handle of the object called NAME, with error 183 if there is one; else of OBJECT, a list, which gets the name
unless that is NIL."
  (let ((name (w-plain-name name)))
    (call-with-w-names
     (lambda ()
       (let ((entry (and name (assoc name *w-names* :test #'string=))))
         (cond ((null entry)
                (when name (push (list name object 0) *w-names*))
                (when (and (eq (first object) :mutex) (second object)) (push object (w-thread/mutexes *w-thread*)))
                (w-fail 0 (w-add-handle object)))
               ((not (eq (first (second entry)) (first object))) (w-fail 6))
               (t (w-fail 183 (w-add-handle (second entry))))))))))
(defun w-open-named (name kind)
  "A handle of the object of KIND called NAME, or zero with an error."
  (call-with-w-names
   (lambda ()
     (let ((entry (assoc (w-plain-name name) *w-names* :test #'equal)))
       (cond ((null entry) (w-fail 2)) ((not (eq (first (second entry)) kind)) (w-fail 6)) (t (w-add-handle (second entry))))))))
(define-win32-both w-open-event ("kernel32.dll" ("OpenEventA") ("OpenEventW")) (nil nil (name :text)) "A handle of a named event." (w-open-named name :event))
(define-win32-both w-open-mutex ("kernel32.dll" ("OpenMutexA") ("OpenMutexW")) (nil nil (name :text)) "A handle of a named mutex." (w-open-named name :mutex))
(define-win32-both w-open-semaphore ("kernel32.dll" ("OpenSemaphoreA") ("OpenSemaphoreW")) (nil nil (name :text)) "A handle of a named semaphore."
  (w-open-named name :semaphore))
(define-win32-both w-open-timer ("kernel32.dll" ("OpenWaitableTimerA") ("OpenWaitableTimerW")) (nil nil (name :text)) "A handle of a named timer."
  (w-open-named name :timer))

(define-win32-both w-create-event ("kernel32.dll" ("CreateEventA") ("CreateEventW")) (nil (manual :int) (state :int) (name :text))
  "Make an event: (:EVENT signalled manual-reset)."
  (w-create-named name (list :event (/= state 0) (/= manual 0))))
(define-win32-both w-create-event-ex ("kernel32.dll" ("CreateEventExA") ("CreateEventExW")) (nil (name :text) (flags :uint))
  "Make an event, manual-reset and signalled by the flags 1 and 2."
  (w-create-named name (list :event (logtest flags 2) (logtest flags 1))))
(defun w-signal-event (event)
  "Signal EVENT, a list."
  (setf (second event) t)
  (w-notify event))
(define-win32 w-set-event ("kernel32.dll" "SetEvent") (handle) "Signal an event."
  (let ((event (w-object-of handle :event))) (when event (w-signal-event event) 1)))
(define-win32 w-reset-event ("kernel32.dll" "ResetEvent") (handle) "Reset an event."
  (let ((event (w-object-of handle :event))) (when event (setf (second event) nil) 1)))

(define-win32-both w-create-semaphore ("kernel32.dll" ("CreateSemaphoreA" "CreateSemaphoreExA") ("CreateSemaphoreW" "CreateSemaphoreExW")) (nil (count :int) (limit :int) (name :text))
  "Make a semaphore: (:SEMAPHORE count limit)."
  (if (and (<= 0 count limit) (> limit 0)) (w-create-named name (list :semaphore count limit)) (w-fail 87)))
(defun w-count-up (semaphore count)
  "Count SEMAPHORE up by COUNT: what it was; NIL if it would pass its limit."
  (prog1 (call-with-mutex *w-objects-lock*
                          (lambda () (and (<= 1 count (- (third semaphore) (second semaphore)))
                                          (prog1 (second semaphore) (incf (second semaphore) count)))))
    (w-notify semaphore)))
(define-win32 w-release-semaphore ("kernel32.dll" "ReleaseSemaphore") (handle (count :int) previous)
  "Count a semaphore up, unless it would pass its limit."
  (let* ((semaphore (w-object-of handle :semaphore)) (was (and semaphore (w-count-up semaphore count))))
    (cond ((null semaphore) 0)
          ((null was) (w-fail 298))
          (t (when (/= previous 0) (w-put-u32 previous was)) 1))))

(defun w-new-mutex (name owned?)
  "A handle of the mutex NAME, or a new one: (:MUTEX owner count abandoned), the running thread's when OWNED?."
  (w-create-named name (list :mutex (and owned? *w-thread*) (if owned? 1 0) nil)))
(define-win32-both w-create-mutex ("kernel32.dll" ("CreateMutexA") ("CreateMutexW")) (nil (owned :int) (name :text)) "Make a mutex." (w-new-mutex name (/= owned 0)))
(define-win32-both w-create-mutex-ex ("kernel32.dll" ("CreateMutexExA") ("CreateMutexExW")) (nil (name :text) (flags :uint)) "Make a mutex." (w-new-mutex name (logtest flags 1)))
(defun w-give-mutex (mutex)
  "The running thread gives MUTEX up, for others once as often as it took it: a BOOL."
  (cond ((not (eq (second mutex) *w-thread*)) (w-fail 288))
        (t (when (= (decf (third mutex)) 0)
             (setf (w-thread/mutexes *w-thread*) (remove mutex (w-thread/mutexes *w-thread*)) (second mutex) nil)
             (w-notify mutex))
           1)))
(defun w-abandon-mutexes (thread)
  "THREAD has ended: who takes one of its mutexes next is told so."
  (dolist (mutex (shiftf (w-thread/mutexes thread) '()))
    (setf (third mutex) 0 (fourth mutex) t (second mutex) nil)
    (w-notify mutex)))
(define-win32 w-release-mutex ("kernel32.dll" "ReleaseMutex") (handle) "Give a mutex up, once for each time it was taken."
  (let ((mutex (w-object-of handle :mutex))) (if mutex (w-give-mutex mutex) 0)))

(define-win32-both w-create-timer ("kernel32.dll" ("CreateWaitableTimerA") ("CreateWaitableTimerW")) (nil (manual :int) (name :text))
  "Make a timer: (:TIMER due period manual-reset), due by the monotonic clock." (w-create-named name (list :timer nil 0 (/= manual 0))))
(define-win32-both w-create-timer-ex ("kernel32.dll" ("CreateWaitableTimerExA") ("CreateWaitableTimerExW")) (nil (name :text) (flags :uint)) "Make a timer."
  (w-create-named name (list :timer nil 0 (logtest flags 1))))
(defun w-due (time)
  "The monotonic clock's time, in ns, for a FILETIME, or for a negative one's absolute value from now."
  (let ((time (w-s64 time))) (+ (monotonic-ns) (* 100 (max 0 (if (<= time 0) (- time) (- time (w-filetime))))))))
(define-win32 w-set-timer-object ("kernel32.dll" "SetWaitableTimer" "SetWaitableTimerEx") (handle due (period :int) routine value)
  "Start a timer: a negative time is relative, in 100 ns units.  ROUTINE is queued to the thread each time it is due."
  (let ((timer (w-object-of handle :timer)) (period (max 0 period)) (thread *w-thread*))
    (when timer
      (let ((at (w-due (w-u64 due))))
        (setf (second timer) at (third timer) period)
        (w-forget-alarm timer)
        (when (/= routine 0)
          (w-set-alarm timer at period (lambda () (let ((now (w-filetime))) (w-queue-apc thread routine value (ldb (byte 32 0) now) (ash now -32)))))))
      (w-notify timer)
      1)))
(define-win32 w-cancel-timer ("kernel32.dll" "CancelWaitableTimer") (handle) "Stop a timer."
  (let ((timer (w-object-of handle :timer))) (when timer (setf (second timer) nil) (w-forget-alarm timer) 1)))

;;; ---- ending the process and a thread

(defun w-write-table (address calls function value then)
  "Write at ADDRESS a table for the ring-3 code at :START-NEXT (W-START's): CALLS, (function a b c) each, then
FUNCTION, an address, called with VALUE, whose result goes to the system function named THEN."
  (let* ((rows (append calls (list (list 0 function value (w-function-address then)))))
         (b (make-array (* 32 (length rows)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (for-each-from 0 32 rows
      (lambda (at row) (for-each-from 0 8 row (lambda (j word) (put-u64 b (+ at j) (ldb (byte 64 0) word))))))
    (w-write address b)))

(defun w-run-table (calls value then)
  "On the program's thread: have it make CALLS, (function a b c) each, and then call the system function named
THEN with VALUE, instead of returning from its call.  The table goes on its stack."
  (let* ((frame *w-frame*)
         (table (logandc2 (- (ldb (byte 64 0) (%frame-word frame #.(djos-constants:frame-offset :rsp))) (* 32 (1+ (length calls))) 64) 15)))
    (w-write-table table calls (w-function-address "EncodePointer") value then)
    (w-put-u64 (- table 16) 0)          ; where the code's return address would be: the last frame
    (%frame-set frame #.(djos-constants:frame-offset :rbx) table)
    (%frame-set frame #.(djos-constants:frame-offset :rsp) (- table 48))
    (%frame-set frame #.(djos-constants:frame-offset :rip) (+ +w-system-base+ (cdr (assoc :start-next +w-ring3-entries+))))
    :resumed))

(define-win32 w-end-process ("kernel32.dll" "DjosEndProcess") ((code :uint))
  "The process ends: the last thing ExitProcess does."
  (w-close-all) (w-exit-with code) :ended)

(defun w-exit-process-with (code)
  "ExitProcess: the other threads end where they are, then the modules hear of it (TLS callbacks and DllMain
with DLL_PROCESS_DETACH) on this one, and the process ends with CODE."
  (let ((calls (and (not (win32/exiting *w*)) (append (w-fls-calls *w-thread*) (w-notifications *w* 0)))))
    (setf (win32/exiting *w*) t)
    (dolist (thread (win32/threads *w*))
      (unless (or (eq thread *w-thread*) (null (w-thread/task thread)))
        (setf (w-thread/exit-code thread) code)
        (kill-task (w-thread/task thread))))
    (if calls (w-run-table calls code "DjosEndProcess") (progn (w-close-all) (w-exit-with code) :ended))))

(define-win32 w-exit-process ("kernel32.dll" "ExitProcess") ((code :uint)) "End the process." (w-exit-process-with code))
(define-win32 w-crt-end ("ucrtbase.dll" "_exit" "_Exit") ((code :uint)) "End the process without the functions atexit was given."
  (w-exit-process-with code))
(define-win32 w-exit ("ucrtbase.dll" "exit") ((code :uint))
  "Call the functions atexit was given, the last first, then end the process (D150)."
  (let ((functions (win32/exit-functions *w*)))
    (setf (win32/exit-functions *w*) '())
    ;; again afterwards: they may have given it more
    (if functions
        (w-run-table (mapcar (lambda (f) (list f 0 0 0)) functions) code "exit")
        (w-exit-process-with code))))

(defun w-finish-thread (thread code)
  "THREAD has ended with CODE: its windows go, its mutexes are abandoned, and those that wait for it go on."
  (let ((w *w*))
    (w-gui-thread-ended thread)
    (setf (w-thread/exit-code thread) code
          (win32/threads w) (remove thread (win32/threads w)))
    (w-abandon-mutexes thread)
    (w-notify thread)))

(define-win32 w-end-thread ("kernel32.dll" "DjosEndThread") ((code :uint))
  "The thread ends, the last thing ExitThread does: its TLS blocks, TEB and stack are given back."
  (let ((thread *w-thread*) (process *w-process*))
    (mapc #'w-free (w-thread/tls-blocks thread))
    (w-free (w-thread/tls-array thread))
    (let ((more (w-u64 (+ (w-thread/teb thread) +w-tls-more+)))) (when (/= more 0) (w-free more)))
    (w-finish-thread thread code)
    (unless (= (w-thread/teb thread) +w-teb+) (push (w-thread/teb thread) (win32/free-tebs *w*)))
    (let ((stack (w-thread/stack thread)))
      (when stack (w-with-memory (lambda () (sys-munmap process (car stack) (cdr stack))))))
    (task-exit (w-thread/task thread) code)
    :ended))

(defun w-exit-thread-with (code)
  "ExitThread: the thread's FLS callbacks and the modules' DLL_THREAD_DETACH, then its end with CODE; the end of
the last thread is the process's."
  (if (null (rest (win32/threads *w*)))
      (w-exit-process-with code)
      (let ((calls (append (w-fls-calls *w-thread*) (w-notifications *w* 3))))
        (w-run-table calls code "DjosEndThread"))))
(define-win32 w-exit-thread ("kernel32.dll" "ExitThread") ((code :uint)) "End the running thread." (w-exit-thread-with code))
(define-win32 w-free-library-and-exit ("kernel32.dll" "FreeLibraryAndExitThread") (nil (code :uint))
  "End the running thread; modules stay loaded." (w-exit-thread-with code))
(define-win32 w-crt-end-thread ("ucrtbase.dll" "_endthreadex") ((code :uint)) "End the running thread." (w-exit-thread-with code))
(define-win32 w-crt-end-thread-0 ("ucrtbase.dll" "_endthread") () "End the running thread." (w-exit-thread-with 0))

(define-win32 w-terminate-thread ("kernel32.dll" "TerminateThread") (handle (code :uint))
  "End a thread where it is: nothing of it is cleaned up."
  (let ((thread (w-handle-object handle)))
    (cond ((not (w-thread? thread)) (w-fail 6))
          ((w-thread/exit-code thread) (w-fail 5))
          ((eq thread *w-thread*) (w-finish-thread thread code) (task-exit (w-thread/task thread) code) :ended)
          (t (w-finish-thread thread code)
             (when (w-thread/task thread)
               (setf (process-task/exited (w-thread/task thread)) t)
               (kill-task (w-thread/task thread)))
             1))))

;;; ---- starting threads

(defun w-processors ()
  "The number of CPUs a program is told of."
  (max 1 (interrupt-field #.(djos-constants:interrupt-offset :cpus-online))))

(defun w-default-stack-bytes ()
  "The stack the program's header asks for."
  (let* ((image (w-module/image (w-exe))) (pe (little-endian-u32 image #x3C))) (u64 image (+ pe 24 72))))

(defun w-forget-ended-tasks (process)
  "Drop from PROCESS the tasks whose threads are gone, so that a program may start any number in its life."
  (flet ((gone? (task) (and (process-task/exited task) (thread-gone? (process-task/thread task)))))
    (let ((gone (remove-if-not #'gone? (process/tasks process))))
      (when gone
        (call-with-mutex (process/lock process)
                         (lambda () (setf (process/tasks process) (remove-if (lambda (task) (member task gone)) (process/tasks process)))))
        (call-with-mutex *process-lock*
                         (lambda () (setq *processes* (remove-if (lambda (entry) (member (cdr entry) gone)) *processes*))))))))

(defun w-launch-thread (thread)
  "Run THREAD, made by W-NEW-THREAD: true, or NIL when there is no room for the kernel's side of it."
  (destructuring-bind (rsp table) (w-thread/start thread)
    (let* ((process *w-process*) (id (w-thread/id thread))
           (lisp-object (build-thread (format nil "~A ~D" (process/path process) id) nil))
           (task (make-task process lisp-object id)))
      (w-forget-ended-tasks process)
      (setf (process-task/win32 task) thread (w-thread/task thread) task (w-thread/start thread) nil)
      (call-with-mutex *process-lock* (lambda () (push (cons lisp-object task) *processes*)))
      (call-with-mutex (process/lock process) (lambda () (push task (process/tasks process))))
      ;; its first call waits for the program's lock, which is held here until the block is known
      (let ((block (%thread-create-any nil lisp-object (process/space process)
                                       (+ +w-system-base+ (cdr (assoc :start-next +w-ring3-entries+))) rsp (w-thread/teb thread) nil
                                       (lambda (frame) (%frame-set frame #.(djos-constants:frame-offset :rbx) table)))))
        (cond ((eql block 0)
               (setf (process-task/exited task) t (w-thread/task thread) nil)
               (call-with-mutex *process-lock* (lambda () (setq *processes* (remove lisp-object *processes* :key #'car))))
               (call-with-mutex (process/lock process) (lambda () (setf (process/tasks process) (remove task (process/tasks process)))))
               nil)
              (t (setf (thread/block lisp-object) block
                       (thread/id lisp-object) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id)))
                       (process-task/block task) block)
                 (when (or (process/exit-code process) (process/signal process)) (kill-task task))
                 t))))))

(defun w-new-thread (function value &key (calls '()) (stack 0) suspended?)
  "A new thread of the program, a W-THREAD: it hears of its start (TLS callbacks and DllMain with
DLL_THREAD_ATTACH), makes CALLS and calls FUNCTION with VALUE, whose result is its exit code.  STACK is the bytes
asked for, 0 for the program's usual.  NIL with error 8 when there is no room."
  (let* ((w *w*) (process *w-process*)
         (bytes (* 65536 (ceiling (max 65536 (if (> stack 0) stack (w-default-stack-bytes))) 65536)))
         (teb (or (pop (win32/free-tebs w))
                  (let ((address (win32/next-teb w)))
                    (w-map process address (+ address +w-teb-bytes+) 3)
                    (setf (win32/next-teb w) (+ address +w-teb-bytes+))
                    address)))
         (thread (make-w-thread teb))
         (base (w-with-memory (lambda ()
                                (let ((start (* 65536 (ceiling (process/map-next process) 65536))))
                                  (setf (process/map-next process) (+ start bytes 65536))
                                  (vma-add process start (+ start bytes) 3)
                                  start))))
         (top (+ base bytes))
         (id (call-with-mutex *process-lock* (lambda () (prog1 *next-pid* (incf *next-pid*)))))
         (calls (append (w-notifications w 2) calls))
         (table (- top 64 (* 32 (1+ (length calls))))))
    (setf (w-thread/stack thread) (cons base bytes)
          (w-thread/id thread) id
          (w-thread/tls-array thread) (w-allocate (* 8 +w-tls-slots+) t))
    (for-each-from 0 1 (remove-if-not #'w-module/tls (win32/modules w))
      (lambda (index m) (w-install-tls thread m index)))
    (w-fill-teb thread top bytes (process/pid process) id)
    (w-write-table table calls function value "ExitThread")
    (setf (w-thread/start thread) (list (- table 48) table)
          (w-thread/suspended thread) (if suspended? 1 0))
    (cond ((or suspended? (w-launch-thread thread)) (push thread (win32/threads w)) thread)
          (t (w-with-memory (lambda () (sys-munmap process base bytes)))
             (push teb (win32/free-tebs w))
             (w-fail 8)
             nil))))

(defun w-thread-handle (thread id-address)
  "A handle of THREAD, whose id goes to ID-ADDRESS unless that is zero; zero for NIL."
  (cond ((null thread) 0)
        (t (when (/= id-address 0) (w-put-u32 id-address (w-thread/id thread)))
           (w-add-handle thread))))
(define-win32 w-create-thread ("kernel32.dll" "CreateThread") (nil stack function parameter (flags :uint) id)
  "Start a thread, or with CREATE_SUSPENDED (4) make it."
  (w-thread-handle (w-new-thread function parameter :stack stack :suspended? (logtest flags 4)) id))
(define-win32 w-begin-thread-ex ("ucrtbase.dll" "_beginthreadex") (nil (stack :uint) function parameter (flags :uint) id)
  "Start a thread."
  (w-thread-handle (w-new-thread function parameter :stack stack :suspended? (logtest flags 4)) id))
(define-win32 w-begin-thread ("ucrtbase.dll" "_beginthread") (function (stack :uint) parameter)
  "Start a thread; -1 when it does not start."
  (let ((thread (w-new-thread function parameter :stack stack))) (if thread (w-add-handle thread) +w-invalid-handle+)))

(define-win32 w-resume-thread ("kernel32.dll" "ResumeThread") (handle)
  "Run a thread made suspended: its suspend count before.  A child process's thread already runs."
  (let ((thread (w-handle-object handle)))
    (cond ((and (consp thread) (eq (first thread) :thread)) 1)
          ((not (w-thread? thread)) (w-fail 6 #xFFFFFFFF))
          ((= (w-thread/suspended thread) 0) 0)
          (t (prog1 (w-thread/suspended thread)
               (when (= (decf (w-thread/suspended thread)) 0) (w-launch-thread thread)))))))
(define-win32 w-suspend-thread ("kernel32.dll" "SuspendThread") (handle)
  "Only a thread that has not run can be suspended again: its count before, else -1."
  (let ((thread (w-handle-object handle)))
    (if (and (w-thread? thread) (> (w-thread/suspended thread) 0))
        (1- (incf (w-thread/suspended thread)))
        (w-fail 5 #xFFFFFFFF))))

(define-win32 w-get-exit-code-thread ("kernel32.dll" "GetExitCodeThread") (handle result)
  "Store a thread's exit code, STILL_ACTIVE while it runs."
  (let ((thread (w-handle-object handle)))
    (cond ((w-thread? thread) (w-put-u32 result (or (w-thread/exit-code thread) 259)) 1)
          ((and (consp thread) (eq (first thread) :thread)) (w-put-u32 result (w-exit-code (cdr thread))) 1)
          (t (w-fail 6)))))
(define-win32 w-current-thread ("kernel32.dll" "GetCurrentThread") () "The thread's pseudo-handle, -2." #xFFFFFFFFFFFFFFFE)
(define-win32 w-current-thread-id ("kernel32.dll" "GetCurrentThreadId") () "The thread's id." (w-thread/id *w-thread*))
(define-win32 w-thread-id ("kernel32.dll" "GetThreadId") (handle) "The id of a handle's thread."
  (let ((thread (w-handle-object handle))) (if (w-thread? thread) (w-thread/id thread) (w-fail 6))))
(define-win32 w-set-thread-name ("kernel32.dll" "SetThreadDescription") (handle (name :wide)) "Name a thread; zero is success."
  (let ((thread (w-handle-object handle))) (when (w-thread? thread) (setf (w-thread/name thread) (or name ""))) 0))
(define-win32 w-get-thread-name ("kernel32.dll" "GetThreadDescription") (handle result) "A copy of a thread's name, for LocalFree."
  (let ((thread (w-handle-object handle))) (w-put-u64 result (w-new-text (if (w-thread? thread) (w-thread/name thread) "") t)) 0))
(define-win32 w-stack-limits ("kernel32.dll" "GetCurrentThreadStackLimits") (low high) "Store the ends of the thread's stack."
  (w-put-u64 low (w-u64 (+ (w-thread/teb *w-thread*) #x10))) (w-put-u64 high (w-u64 (+ (w-thread/teb *w-thread*) 8))) 0)

(define-win32 w-processor-information ("kernel32.dll" "GetLogicalProcessorInformationEx") ((relation :uint) buffer length)
  "The processors: a core each (RelationProcessorCore, 0), one package (3) and one group (RelationGroup, 4)."
  (let* ((n (min 64 (w-processors)))
         (rows (case relation
                 (0 (map-range 0 n
                      (lambda (k)
                        (let ((b (make-array 48 :element-type '(unsigned-byte 8) :initial-element 0)))
                          (put-u32 b 4 48) (put-u16 b 30 1) (put-u64 b 32 (ash 1 k)) b))))
                 (3 (let ((b (make-array 48 :element-type '(unsigned-byte 8) :initial-element 0)))
                      (put-u32 b 0 3) (put-u32 b 4 48) (put-u16 b 30 1) (put-u64 b 32 (1- (ash 1 n)))
                      (list b)))
                 (4 (let ((b (make-array 80 :element-type '(unsigned-byte 8) :initial-element 0)))
                      (put-u32 b 0 4) (put-u32 b 4 80) (put-u16 b 8 1) (put-u16 b 10 1)
                      (setf (aref b 32) n (aref b 33) n)
                      (put-u64 b 72 (1- (ash 1 n)))
                      (list b)))))
         (size (fold-left (lambda (sum b) (+ sum (length b))) 0 rows)) (room (w-u32 length)))
    (w-put-u32 length size)
    (cond ((null rows) (w-fail 87))
          ((< room size) (w-fail 122))
          (t (fold-left (lambda (at b) (w-write at b) (+ at (length b))) buffer rows) 1))))


;;; ---- thread-local and fiber-local slots, in the TEB

(defun w-tls-cell (thread index make?)
  "Where THREAD keeps slot INDEX's value; NIL for a slot past the 64th before a value is set, unless MAKE?."
  (if (< index 64)
      (+ (w-thread/teb thread) +w-tls-values+ (* 8 index))
      (let ((block (w-u64 (+ (w-thread/teb thread) +w-tls-more+))))
        (when (and (= block 0) make?)
          (setq block (w-allocate 8192 t))
          (w-put-u64 (+ (w-thread/teb thread) +w-tls-more+) block))
        (and (/= block 0) (+ block (* 8 (- index 64)))))))
(defun w-slot-allocate (use)
  "A free slot's index, marked as in USE: T, or a callback's address; -1 when all are taken."
  (let ((index (position nil (win32/tls-slots *w*))))
    (cond ((null index) (w-fail 259 #xFFFFFFFF))
          (t (setf (aref (win32/tls-slots *w*) index) use) index))))
(defun w-slot-value (index)
  "The running thread's value of slot INDEX."
  (setf (w-thread/last-error *w-thread*) 0) ; how a program tells a zero value from a failure
  (let ((cell (and (< index 1088) (w-tls-cell *w-thread* index nil))))
    (cond (cell (w-u64 cell)) ((< index 1088) 0) (t (w-fail 87)))))
(define-win32 w-tls-alloc ("kernel32.dll" "TlsAlloc") () "Take a slot." (w-slot-allocate t))
(define-win32 w-tls-get-value ("kernel32.dll" "TlsGetValue" "FlsGetValue") ((index :uint)) "The thread's value in a slot." (w-slot-value index))
(define-win32 w-tls-set-value ("kernel32.dll" "TlsSetValue" "FlsSetValue") ((index :uint) value) "Set the thread's value in a slot."
  (cond ((>= index 1088) (w-fail 87)) (t (w-put-u64 (w-tls-cell *w-thread* index t) value) 1)))
(defun w-slot-free (index)
  "Give slot INDEX back, its values zero for its next use."
  (dolist (thread (win32/threads *w*))
    (let ((cell (w-tls-cell thread index nil))) (when cell (w-put-u64 cell 0))))
  (setf (aref (win32/tls-slots *w*) index) nil)
  1)
(define-win32 w-tls-free ("kernel32.dll" "TlsFree") ((index :uint)) "Give a slot back."
  (if (and (< index 1088) (aref (win32/tls-slots *w*) index)) (w-slot-free index) (w-fail 87)))
(define-win32 w-fls-alloc ("kernel32.dll" "FlsAlloc") (callback) "Take a slot whose values go to CALLBACK as their threads end."
  (w-slot-allocate (if (= callback 0) t callback)))
(define-win32 w-fls-free ("kernel32.dll" :callback "FlsFree") ((index :uint)) "Give a slot back, its values to its callback first."
  (let ((use (and (< index 1088) (aref (win32/tls-slots *w*) index))))
    (cond ((null use) (w-fail 87))
          (t (when (integerp use)
               (dolist (thread (win32/threads *w*))
                 (let* ((cell (w-tls-cell thread index nil)) (value (if cell (w-u64 cell) 0)))
                   (when (/= value 0) (w-put-u64 cell 0) (%w-call-back use value)))))
             (w-slot-free index)))))
(defun w-fls-calls (thread)
  "The calls (function value 0 0) that give THREAD's fiber-local values, now zero, to their slots' callbacks."
  (let ((calls '()))
    (dotimes (index 1088 calls)
      (let ((use (aref (win32/tls-slots *w*) index)))
        (when (integerp use)
          (let* ((cell (w-tls-cell thread index nil)) (value (if cell (w-u64 cell) 0)))
            (when (/= value 0) (w-put-u64 cell 0) (push (list use value 0 0) calls))))))))

;;; ---- critical sections: the owner's id at +16, how often it entered at +12

(define-win32 w-init-section ("kernel32.dll" "InitializeCriticalSection" "InitializeCriticalSectionEx" "InitializeCriticalSectionAndSpinCount") (section)
  "Make a critical section."
  (let ((b (make-array 40 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u64 b 0 +w-invalid-handle+) (put-u32 b 8 #xFFFFFFFF)
    (w-write section b)
    1))
(define-win32 w-delete-section ("kernel32.dll" "DeleteCriticalSection") () "A critical section holds nothing of the system's." 0)
(defun w-try-section (section)
  "Enter SECTION if it is free or the thread's own; once the process ends, its owner is gone."
  (let ((owner (w-u64 (+ section 16))) (me (w-thread/id *w-thread*)))
    (cond ((= owner me) (w-put-u32 (+ section 12) (1+ (w-u32 (+ section 12)))) t)
          ((or (= owner 0) (win32/exiting *w*)) (w-put-u64 (+ section 16) me) (w-put-u32 (+ section 12) 1) t))))
(defun w-enter-section (section)
  "Enter SECTION, waiting for it."
  (w-wait-until (lambda () (w-try-section section)) nil section))
(defun w-leave-section (section)
  "Leave SECTION, for others once as often as it was entered."
  (let ((count (1- (w-u32 (+ section 12)))))
    (w-put-u32 (+ section 12) (max 0 count))
    (when (<= count 0) (w-put-u64 (+ section 16) 0) (w-notify section))))
(define-win32 w-enter-critical-section ("kernel32.dll" "EnterCriticalSection") (section) "Enter a critical section." (w-enter-section section) 0)
(define-win32 w-try-enter ("kernel32.dll" "TryEnterCriticalSection") (section) "Enter a critical section if nobody else is in it."
  (w-truth (w-try-section section)))
(define-win32 w-leave-critical-section ("kernel32.dll" "LeaveCriticalSection") (section) "Leave a critical section." (w-leave-section section) 0)

;;; ---- slim locks, a word: 0 free, 1 held, else twice the number of readers; condition variables

(define-win32 w-init-slim ("kernel32.dll" "InitializeSRWLock" "InitializeConditionVariable" "InitOnceInitialize") (address)
  "Make a lock, a condition variable or a one-time initialization: a zero word." (w-put-u64 address 0) 0)
(defun w-try-slim (lock shared?)
  "Take the slim LOCK if it can be had now."
  (let ((word (w-u64 lock)))
    (cond (shared? (when (or (evenp word) (win32/exiting *w*)) (w-put-u64 lock (+ word 2)) t))
          ((or (= word 0) (win32/exiting *w*)) (w-put-u64 lock 1) t))))
(defun w-take-slim (lock shared?)
  "Take the slim LOCK, waiting for it."
  (w-wait-until (lambda () (w-try-slim lock shared?)) nil lock))
(defun w-drop-slim (lock shared?)
  "Give the slim LOCK up."
  (let ((word (if shared? (max 0 (- (w-u64 lock) 2)) 0)))
    (w-put-u64 lock word)
    (when (= word 0) (w-notify lock))))
(define-win32 w-lock-slim ("kernel32.dll" "AcquireSRWLockExclusive") (lock) "Take a slim lock." (w-take-slim lock nil) 0)
(define-win32 w-lock-slim-shared ("kernel32.dll" "AcquireSRWLockShared") (lock) "Take a slim lock to read." (w-take-slim lock t) 0)
(define-win32 w-unlock-slim ("kernel32.dll" "ReleaseSRWLockExclusive") (lock) "Give a slim lock up." (w-drop-slim lock nil) 0)
(define-win32 w-unlock-slim-shared ("kernel32.dll" "ReleaseSRWLockShared") (lock) "Give a reader's slim lock up." (w-drop-slim lock t) 0)
(define-win32 w-try-lock-slim ("kernel32.dll" "TryAcquireSRWLockExclusive") (lock) "Take a slim lock if it is free." (w-truth (w-try-slim lock nil)))
(define-win32 w-try-lock-slim-shared ("kernel32.dll" "TryAcquireSRWLockShared") (lock) "Take a slim lock to read if it can be had."
  (w-truth (w-try-slim lock t)))

(defun w-park (key milliseconds release retake)
  "Wait for a W-UNPARK of KEY, having called RELEASE, and call RETAKE afterwards: one, or zero with error 1460
when MILLISECONDS pass."
  (let ((entry (list key nil)))
    (setf (win32/parked *w*) (append (win32/parked *w*) (list entry)))
    (funcall release)
    (let ((how (w-wait-until (lambda () (second entry)) milliseconds entry)))
      (setf (win32/parked *w*) (remove entry (win32/parked *w*)))
      (funcall retake)
      (if (eq how :timeout) (w-fail 1460) 1))))
(defun w-unpark (key all?)
  "Let the thread that has waited longest for KEY go on, or ALL? of them."
  (dolist (entry (win32/parked *w*))
    (when (and (eql (first entry) key) (not (second entry)))
      (setf (second entry) t)
      (w-notify entry)
      (unless all? (return))))
  0)
(define-win32 w-sleep-slim ("kernel32.dll" "SleepConditionVariableSRW") (variable lock (limit :uint) (flags :uint))
  "Give a slim lock up until the condition variable is woken."
  (let ((shared? (logtest flags 1)))
    (w-park variable (w-milliseconds limit) (lambda () (w-drop-slim lock shared?)) (lambda () (w-take-slim lock shared?)))))
(define-win32 w-sleep-section ("kernel32.dll" "SleepConditionVariableCS") (variable section (limit :uint))
  "Leave a critical section until the condition variable is woken."
  (w-park variable (w-milliseconds limit) (lambda () (w-leave-section section)) (lambda () (w-enter-section section))))
(define-win32 w-wait-on-address ("kernel32.dll" "WaitOnAddress") (address expected size (limit :uint))
  "Wait until the bytes at ADDRESS are said to have changed from those at EXPECTED."
  (if (equalp (w-read address size) (w-read expected size))
      (w-park address (w-milliseconds limit) (lambda () nil) (lambda () nil))
      1))
(define-win32 w-wake-one ("kernel32.dll" "WakeConditionVariable" "WakeByAddressSingle") (key) "Let one waiting thread go on." (w-unpark key nil))
(define-win32 w-wake-all ("kernel32.dll" "WakeAllConditionVariable" "WakeByAddressAll") (key) "Let every waiting thread go on." (w-unpark key t))

;;; ---- one-time initialization, a word: 0 not begun, 1 under way, else the context and 2

(defun w-begin-once (once)
  "Whether the running thread is to do the initialization ONCE; waits while another does."
  (w-wait-until (lambda () (/= (w-u64 once) 1)) nil once)
  (when (= (w-u64 once) 0) (w-put-u64 once 1) t))
(defun w-end-once (once word)
  "The initialization ONCE is done, or for WORD zero to be tried again."
  (w-put-u64 once word)
  (w-notify once))
(define-win32 w-init-once ("kernel32.dll" :callback "InitOnceExecuteOnce") (once function parameter context)
  "Call an initialization function the first time."
  (cond ((not (w-begin-once once)) (when (/= context 0) (w-put-u64 context (logandc2 (w-u64 once) 3))) 1)
        ((/= (ldb (byte 32 0) (%w-call-back function once parameter context)) 0)
         (w-end-once once (logior 2 (if (= context 0) 0 (logandc2 (w-u64 context) 3))))
         1)
        (t (w-end-once once 0) 0)))
(define-win32 w-init-once-begin ("kernel32.dll" "InitOnceBeginInitialize") (once (flags :uint) pending context)
  "Say whether the caller is to initialize; else give the context."
  (cond ((and (logtest flags 1) (not (logtest (w-u64 once) 2))) (w-put-u32 pending 1) (w-fail 31))
        ((and (not (logtest flags 1)) (w-begin-once once)) (w-put-u32 pending 1) 1)
        (t (w-put-u32 pending 0) (when (/= context 0) (w-put-u64 context (logandc2 (w-u64 once) 3))) 1)))
(define-win32 w-init-once-complete ("kernel32.dll" "InitOnceComplete") (once (flags :uint) context) "The caller has initialized, or failed to."
  (w-end-once once (if (logtest flags 4) 0 (logior 2 (logandc2 context 3)))) 1)

;;; ---- interlocked lists: the depth in the header's first word, the first entry in its second

(define-win32 w-init-list ("kernel32.dll" "InitializeSListHead") (list) "Make an empty list."
  (w-put-u64 list 0) (w-put-u64 (+ list 8) 0) 0)
(define-win32 w-push-entry ("kernel32.dll" "InterlockedPushEntrySList") (list entry) "Put an entry first: the one that was."
  (let ((first (w-u64 (+ list 8))))
    (w-put-u64 entry first) (w-put-u64 (+ list 8) entry) (w-put-u64 list (1+ (w-u64 list))) first))
(define-win32 w-pop-entry ("kernel32.dll" "InterlockedPopEntrySList") (list) "Take the first entry, or zero."
  (let ((first (w-u64 (+ list 8))))
    (when (/= first 0) (w-put-u64 (+ list 8) (w-u64 first)) (w-put-u64 list (1- (w-u64 list))))
    first))
(define-win32 w-flush-list ("kernel32.dll" "InterlockedFlushSList") (list) "Take every entry: the first."
  (prog1 (w-u64 (+ list 8)) (w-put-u64 list 0) (w-put-u64 (+ list 8) 0)))
(define-win32 w-list-depth ("kernel32.dll" "QueryDepthSList") (list) "The number of entries." (logand (w-u64 list) #xFFFF))
