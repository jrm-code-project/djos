;;; -*- mode: lisp; -*-
;;;; The thread pool of Win32 programs (D152; split from win32-async.lisp): work, timers, waits and I/O, whose callbacks
;;;; pool threads run, timer queues, and registered waits.

(in-package "DJOS-SYSTEM")

;;; ---- the thread pool: pool threads take work from the program's queue; ten seconds idle, one ends

(defstruct (w-pool (:conc-name w-pool/) (:constructor make-w-pool ()) (:copier nil))
  "The program's pool threads and their work."
  (queue '())                           ; (work function arguments instance) of callbacks to call
  (idle 0) (count 0) (maximum 512 :read-only t))

(defstruct (w-work (:conc-name w-work/) (:constructor make-w-work (kind callback context address)) (:copier nil)
                   (:predicate w-work?))
  "A piece of the thread pool's work, a timer, a wait or I/O, known to the program by the block at ADDRESS."
  (kind nil :read-only t) (callback 0 :read-only t) (context 0 :read-only t) (address 0 :read-only t)
  (pending 0)                           ; its callbacks queued or running
  (group nil) (cancel 0)                ; its cleanup group, and the group's cancel callback
  (object nil) (deadline nil) (period 0) (once nil) (armed nil) ; a wait's, a timer's
  (closed nil))

(defun w-works-if (predicate)
  "The program's W-WORKs for which PREDICATE is true, in the table's order."
  (let ((works '()))
    (maphash (lambda (address work)
               (declare (ignore address))
               (when (and (w-work? work) (funcall predicate work)) (push work works)))
             (win32/works *w*))
    (reverse works)))

(defun w-pool-queue (work function &rest arguments)
  "Have a pool thread call the program's FUNCTION with ARGUMENTS (up to six) for WORK, which may be NIL."
  (let* ((service (w-service)) (pool (w-service/pool service)))
    (when work (incf (w-work/pending work)))
    (setf (w-pool/queue pool) (nconc (w-pool/queue pool) (list (list work function arguments))))
    (when (and (< (w-pool/idle pool) (length (w-pool/queue pool))) (< (w-pool/count pool) (w-pool/maximum pool)))
      (incf (w-pool/count pool))
      (unless (w-new-thread (w-function-address "DjosPoolWorker") 0)
        (decf (w-pool/count pool))))
    (w-notify pool)))

(define-win32 w-pool-worker ("kernel32.dll" :callback "DjosPoolWorker") ()
  "A pool thread: call the callbacks of the queue's work as it comes; end after ten seconds without."
  (let* ((service (w-service)) (pool (w-service/pool service)))
    (let next ()
      (incf (w-pool/idle pool))
      (let ((how (w-wait-until (lambda () (w-pool/queue pool)) 10000 pool)))
        (decf (w-pool/idle pool))
        (cond ((and (eq how :done) (w-pool/queue pool))
               (destructuring-bind (work function arguments) (pop (w-pool/queue pool))
                 (let ((instance (w-allocate 64 t)))
                   (setf (gethash instance (win32/works *w*)) (list :instance))
                   (unwind-protect (apply (if (> (length arguments) 4) #'w-call-back-more #'%w-call-back) function
                                          (mapcar (lambda (a) (if (eq a :instance) instance a)) arguments))
                     (w-instance-done instance)
                     (when work (decf (w-work/pending work)) (w-notify work)))))
               (next))
              (t (decf (w-pool/count pool)) 0))))))

(defun w-instance-done (instance)
  "A callback whose instance is INSTANCE has returned: what it asked to be done then is done."
  (dolist (action (rest (gethash instance (win32/works *w*))))
    (ignore-errors (funcall action)))
  (remhash instance (win32/works *w*))
  (w-free instance))

(defun w-when-returns (instance action)
  "Do ACTION when the callback of INSTANCE returns."
  (let ((entry (gethash instance (win32/works *w*))))
    (when entry (setf (cdr (last entry)) (list action))))
  0)
(define-win32 w-set-event-on-return ("kernel32.dll" "SetEventWhenCallbackReturns") (instance handle) "Signal an event when the callback returns."
  (let ((event (w-object-of handle :event))) (w-when-returns instance (lambda () (when event (w-signal-event event))))))
(define-win32 w-release-semaphore-on-return ("kernel32.dll" "ReleaseSemaphoreWhenCallbackReturns") (instance handle (count :uint))
  "Count a semaphore up when the callback returns."
  (let ((semaphore (w-object-of handle :semaphore))) (w-when-returns instance (lambda () (when semaphore (w-count-up semaphore count))))))
(define-win32 w-release-mutex-on-return ("kernel32.dll" "ReleaseMutexWhenCallbackReturns") (instance handle) "Give a mutex up when the callback returns."
  (let ((mutex (w-object-of handle :mutex)) (thread *w-thread*))
    (w-when-returns instance (lambda () (when mutex (let ((*w-thread* thread)) (w-give-mutex mutex)))))))
(define-win32 w-leave-section-on-return ("kernel32.dll" "LeaveCriticalSectionWhenCallbackReturns") (instance section) "Leave a critical section when the callback returns."
  (w-when-returns instance (lambda () (w-leave-section section))))
(define-win32 w-callback-accepted ("kernel32.dll" "FreeLibraryWhenCallbackReturns" "DisassociateCurrentThreadFromCallback") () "Nothing to do." 0)
(define-win32 w-may-run-long ("kernel32.dll" "CallbackMayRunLong") () "Another pool thread can always be had." 1)

(defun w-environment-group (environment)
  "The cleanup group of the TP_CALLBACK_ENVIRON at ENVIRONMENT, and its cancel callback."
  (if (= environment 0) (values nil 0) (values (let ((g (w-u64 (+ environment 16)))) (and (/= g 0) g)) (w-u64 (+ environment 24)))))

(defun w-new-work (kind callback context environment)
  "A new W-WORK of KIND, known by a block of the program's heap, a member of ENVIRONMENT's cleanup group: its address."
  (let* ((address (w-allocate 64 t)) (work (make-w-work kind callback context address)))
    (multiple-value-bind (group cancel) (w-environment-group environment)
      (setf (w-work/group work) group (w-work/cancel work) cancel))
    (setf (gethash address (win32/works *w*)) work)
    address))

(defun w-work-at (address &optional kind)
  "The W-WORK of the block at ADDRESS, of KIND unless that is NIL."
  (let ((work (gethash address (win32/works *w*)))) (and (w-work? work) (or (null kind) (eq (w-work/kind work) kind)) work)))

(defun w-wait-callbacks (work cancel?)
  "Wait until WORK's callbacks have returned; with CANCEL? those not yet begun are not called."
  (when cancel?
    (let ((pool (w-service/pool (w-service))))
      (setf (w-pool/queue pool) (remove-if (lambda (item) (when (eq (first item) work) (decf (w-work/pending work)) t)) (w-pool/queue pool)))))
  (w-wait-until (lambda () (<= (w-work/pending work) 0)) nil work)
  0)

(defun w-close-work (work)
  "WORK will not be used again: its alarm and wait stop, and its block goes once its callbacks have returned."
  (setf (w-work/closed work) t)
  (w-disarm work)
  (remhash (w-work/address work) (win32/works *w*))
  0)

(define-win32 w-create-work ("kernel32.dll" "CreateThreadpoolWork") (callback context environment) "Make a piece of work."
  (w-new-work :work callback context environment))
(define-win32 w-submit-work ("kernel32.dll" "SubmitThreadpoolWork") (address) "Have the work done once more."
  (let ((work (w-work-at address :work))) (when work (w-pool-queue work (w-work/callback work) :instance (w-work/context work) address)) 0))
(define-win32 w-wait-for-work ("kernel32.dll" "WaitForThreadpoolWorkCallbacks" "WaitForThreadpoolTimerCallbacks" "WaitForThreadpoolWaitCallbacks" "WaitForThreadpoolIoCallbacks")
    (address (cancel :int))
  "Wait until the callbacks of a piece of work, a timer, a wait or an I/O have returned."
  (let ((work (w-work-at address))) (when work (w-wait-callbacks work (/= cancel 0))) 0))
(define-win32 w-close-pool-object ("kernel32.dll" "CloseThreadpoolWork" "CloseThreadpoolTimer" "CloseThreadpoolWait" "CloseThreadpoolIo") (address)
  "Close a piece of work, a timer, a wait or an I/O."
  (let ((work (w-work-at address))) (when work (w-close-work work)) 0))
(define-win32 w-submit-callback ("kernel32.dll" "TrySubmitThreadpoolCallback") (callback context nil) "Have a function called once."
  (w-pool-queue nil callback :instance context) 1)
(define-win32 w-queue-work-item ("kernel32.dll" "QueueUserWorkItem") (function context nil) "Have a function called once."
  (w-pool-queue nil function context) 1)

;;; timers: an alarm of the service's

(defun w-set-alarm (key due period action)
  "Have the service call ACTION at DUE (monotonic ns), then every PERIOD ms if that is not zero; KEY names the alarm."
  (let ((service (w-service)))
    (w-forget-alarm key)
    (setf (w-service/alarms service) (cons (list due period action key) (w-service/alarms service)))
    (w-poke service)))
(defun w-forget-alarm (key)
  "Stop the alarm KEY."
  (let ((service (win32/service *w*)))
    (when service (setf (w-service/alarms service) (remove key (w-service/alarms service) :key #'fourth)))))
(defun w-disarm (work)
  "Stop WORK's alarm, and its wait."
  (w-forget-alarm work)
  (setf (w-work/armed work) nil)
  (let ((service (win32/service *w*))) (when service (setf (w-service/waits service) (remove work (w-service/waits service))))))

(define-win32 w-create-pool-timer ("kernel32.dll" "CreateThreadpoolTimer") (callback context environment) "Make a timer of the thread pool."
  (w-new-work :timer callback context environment))
(define-win32 w-set-pool-timer ("kernel32.dll" "SetThreadpoolTimer" "SetThreadpoolTimerEx") (address due (period :uint) nil)
  "Start a timer, due at a FILETIME (negative: from now) and then every PERIOD ms; a null time stops it.  Ex says
whether it was set."
  (let ((work (w-work-at address :timer)))
    (cond ((null work) 0)
          (t (prog1 (w-truth (w-work/armed work))
               (w-disarm work)
               (unless (= due 0)
                 (setf (w-work/armed work) t)
                 (w-set-alarm work (w-due (w-u64 due)) period
                              (lambda ()
                                (when (= period 0) (setf (w-work/armed work) nil))
                                (w-pool-queue work (w-work/callback work) :instance (w-work/context work) address)))))))))
(define-win32 w-pool-timer-set? ("kernel32.dll" "IsThreadpoolTimerSet") (address) "Whether a timer is set."
  (let ((work (w-work-at address :timer))) (w-truth (and work (w-work/armed work)))))

;;; waits: the service looks at their objects

(defun w-check-wait (work now)
  "Call WORK's callback if its object is signalled (WAIT_OBJECT_0) or its time has passed (WAIT_TIMEOUT)."
  (let ((outcome (cond ((w-acquire (list (w-work/object work)) nil) 0)
                       ((and (w-work/deadline work) (>= now (w-work/deadline work))) 258))))
    (when outcome
      (let ((service (w-service)))
        (if (or (w-work/once work) (eq (w-work/kind work) :wait))
            (progn (setf (w-work/armed work) nil) (setf (w-service/waits service) (remove work (w-service/waits service))))
            (setf (w-work/deadline work) (and (w-work/period work) (+ now (* (w-work/period work) 1000000))))))
      (if (eq (w-work/kind work) :wait)
          (w-pool-queue work (w-work/callback work) :instance (w-work/context work) (w-work/address work) outcome)
          (w-pool-queue work (w-work/callback work) (w-work/context work) (if (= outcome 258) 1 0))))))

(defun w-arm-wait (work object deadline)
  "Have the service watch OBJECT for WORK until DEADLINE (monotonic ns, NIL: none)."
  (let ((service (w-service)))
    (setf (w-work/object work) object (w-work/deadline work) deadline (w-work/armed work) t)
    (push work (w-service/waits service))
    (w-poke service)))

(define-win32 w-create-pool-wait ("kernel32.dll" "CreateThreadpoolWait") (callback context environment) "Make a wait of the thread pool."
  (w-new-work :wait callback context environment))
(define-win32 w-set-pool-wait ("kernel32.dll" "SetThreadpoolWait" "SetThreadpoolWaitEx") (address handle timeout)
  "Watch an object once, until a FILETIME (negative: from now; null: none); a null handle stops it."
  (let ((work (w-work-at address :wait)))
    (cond ((null work) 0)
          (t (prog1 (w-truth (w-work/armed work))
               (w-disarm work)
               (unless (= handle 0)
                 (let ((object (w-handle-object handle)))
                   (when object (w-arm-wait work object (if (= timeout 0) nil (w-due (w-u64 timeout))))))))))))

(define-win32 w-register-wait ("kernel32.dll" "RegisterWaitForSingleObject") (result handle callback context (limit :uint) (flags :uint))
  "Call CALLBACK(context, timed-out) on a pool thread each time an object is signalled, once with WT_EXECUTEONLYONCE (8)."
  (let ((object (w-handle-object handle)))
    (cond ((null object) (w-fail 6))
          (t (let* ((address (w-new-work :registered callback context 0)) (work (w-work-at address)))
               (setf (w-work/once work) (logtest flags 8) (w-work/period work) (w-milliseconds limit))
               (w-arm-wait work object (and (w-milliseconds limit) (+ (monotonic-ns) (* limit 1000000))))
               (w-put-u64 result address)
               1)))))
(defun w-unregister (address completion)
  "Stop the registered wait at ADDRESS; COMPLETION: 0 returns at once, -1 waits for its callbacks, an event is
signalled once they have returned."
  (let ((work (w-work-at address)))
    (cond ((null work) (w-fail 6))
          (t (w-disarm work)
             (remhash address (win32/works *w*))
             (cond ((w-invalid-handle? completion) (w-wait-callbacks work nil) 1)
                   ((/= completion 0)
                    (let ((event (w-object-of completion :event)))
                      (if (<= (w-work/pending work) 0)
                          (when event (w-signal-event event))
                          (w-pool-queue nil (w-function-address "SetEvent") completion))
                      1))
                   ((> (w-work/pending work) 0) (w-fail 997))
                   (t 1))))))
(define-win32 w-unregister-wait ("kernel32.dll" "UnregisterWait") (address) "Stop a registered wait." (w-unregister address 0))
(define-win32 w-unregister-wait-ex ("kernel32.dll" "UnregisterWaitEx") (address completion) "Stop a registered wait." (w-unregister address completion))

;;; I/O: a handle's operations end in a callback of the pool

(define-win32 w-create-pool-io ("kernel32.dll" "CreateThreadpoolIo") (handle callback context environment)
  "Have a pool thread call CALLBACK(instance, context, overlapped, result, bytes, io) as each of a handle's operations ends."
  (let ((object (w-handle-object handle)))
    (cond ((null object) (w-fail 6))
          ((w-completion-target object) (w-fail 87))
          (t (let ((address (w-new-work :io callback context environment)))
               (w-set-completion-target object (w-work-at address))
               (setf (w-work/object (w-work-at address)) object)
               address)))))
(define-win32 w-start-pool-io ("kernel32.dll" "StartThreadpoolIo" "CancelThreadpoolIo") () "Operations are counted as they end." 0)
(defun w-work-io-done (work overlapped status bytes)
  "An operation of WORK, a thread pool's I/O, has ended: its callback, or BindIoCompletionCallback's."
  (unless (w-work/closed work)
    (if (eq (w-work/kind work) :bound)
        (w-pool-queue work (w-work/callback work) (w-status-error status) bytes overlapped)
        (w-pool-queue work (w-work/callback work) :instance (w-work/context work) overlapped (w-status-error status) bytes (w-work/address work)))))
(define-win32 w-bind-io ("kernel32.dll" "BindIoCompletionCallback") (handle callback nil)
  "Have a pool thread call CALLBACK(error, bytes, overlapped) as each of a handle's operations ends."
  (let ((object (w-handle-object handle)))
    (cond ((null object) (w-fail 6))
          ((w-completion-target object) (w-fail 87))
          (t (w-set-completion-target object (w-work-at (w-new-work :bound callback 0 0))) 1))))

;;; pools and cleanup groups: one pool, whose size is taken as it is said

(define-win32 w-create-pool ("kernel32.dll" "CreateThreadpool" "CreateThreadpoolCleanupGroup") () "A block standing for a pool or a group."
  (w-allocate 64 t))
(define-win32 w-pool-accepted ("kernel32.dll" "SetThreadpoolThreadMaximum" "CloseThreadpool" "SetThreadpoolStackInformation" "QueryThreadpoolStackInformation") ()
  "The program's one pool grows as it needs to." 0)
(define-win32 w-pool-minimum ("kernel32.dll" "SetThreadpoolThreadMinimum") () "The program's one pool grows as it needs to." 1)
(define-win32 w-close-group-members ("kernel32.dll" :callback "CloseThreadpoolCleanupGroupMembers") (group (cancel :int) context)
  "Wait for the callbacks of the group's members, calling the cancel callback of each one not begun when CANCEL; then
close them."
  (let ((members (w-works-if (lambda (work) (eql (w-work/group work) group)))))
    (dolist (work members)
      (w-disarm work)
      (when (and (/= cancel 0) (/= (w-work/cancel work) 0) (> (w-work/pending work) 0))
        (%w-call-back (w-work/cancel work) (w-work/context work) context))
      (w-wait-callbacks work (/= cancel 0))
      (w-close-work work))
    0))
(define-win32 w-close-group ("kernel32.dll" "CloseThreadpoolCleanupGroup") (group) "Forget a group." (w-free group) 0)

;;; timer queues: each timer is a W-WORK, its handle the address of its block

(define-win32 w-create-timer-queue ("kernel32.dll" "CreateTimerQueue") () "A block standing for a timer queue." (w-allocate 16 t))
(define-win32 w-create-queue-timer ("kernel32.dll" "CreateTimerQueueTimer") (result nil callback parameter (due :uint) (period :uint) nil)
  "Call CALLBACK(parameter, TRUE) on a pool thread after DUE ms, then every PERIOD ms if that is not zero."
  (let* ((address (w-new-work :queue-timer callback parameter 0)) (work (w-work-at address)))
    (w-arm-queue-timer work due period)
    (w-put-u64 result address)
    1))
(defun w-arm-queue-timer (work due period)
  "Set the timer queue's timer WORK for DUE ms from now, then every PERIOD ms."
  (setf (w-work/armed work) t)
  (w-set-alarm work (+ (monotonic-ns) (* due 1000000)) period
               (lambda () (w-pool-queue work (w-work/callback work) (w-work/context work) 1))))
(define-win32 w-change-queue-timer ("kernel32.dll" "ChangeTimerQueueTimer") (nil address (due :uint) (period :uint)) "Set a timer queue's timer again."
  (let ((work (w-work-at address :queue-timer))) (cond ((null work) (w-fail 6)) (t (w-arm-queue-timer work due period) 1))))
(define-win32 w-delete-queue-timer ("kernel32.dll" "DeleteTimerQueueTimer") (nil address completion) "Stop and forget a timer queue's timer."
  (w-unregister address completion))
(define-win32 w-delete-timer-queue ("kernel32.dll" "DeleteTimerQueueEx" "DeleteTimerQueue") (queue) "Forget a timer queue; its timers stop."
  (declare (ignorable queue))
  (mapc #'w-disarm (w-works-if (lambda (work) (eq (w-work/kind work) :queue-timer))))
  1)
