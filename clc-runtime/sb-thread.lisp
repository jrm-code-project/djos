;;; -*- mode: lisp; -*-
;;;; SB-THREAD's public threading operations over the DJOS scheduler.

(in-package "DJOS-SYSTEM")

(define-condition thread-error (error)
  ((thread :initarg :thread :reader thread-error-thread))
  (:documentation "An error of an operation on a thread."))

(define-condition join-thread-error (thread-error)
  ((problem :initarg :problem :reader join-thread-problem))
  (:report (lambda (c s)
             (format s "Cannot join ~S: ~S." (thread-error-thread c) (join-thread-problem c))))
  (:documentation "Signaled when JOIN-THREAD's thread did not return normally or in time."))

(define-condition interrupt-thread-error (thread-error) ()
  (:report (lambda (c s) (format s "Cannot interrupt ~S." (thread-error-thread c))))
  (:documentation "Signaled when INTERRUPT-THREAD's thread has ended."))

(define-condition symbol-value-in-thread-error (thread-error cell-error) ()
  (:report (lambda (c s) (format s "No local binding of ~S in ~S."
                                 (cell-error-name c) (thread-error-thread c))))
  (:documentation "Signaled when the thread has no binding of its own of the symbol."))

(defun join-thread-error-thread (condition)
  "The thread that could not be joined."
  (thread-error-thread condition))

(defun interrupt-thread-error-thread (condition)
  "The thread that could not be interrupted."
  (thread-error-thread condition))

(defun main-thread ()
  "The thread the system started with."
  *main-thread*)

(defun main-thread-p (&optional (thread *current-thread*))
  "Whether THREAD is the thread the system started with."
  (eq thread *main-thread*))

(defun thread-name (thread)
  "THREAD's name."
  (thread/name thread))

(defun (setf thread-name) (name thread)
  "Name THREAD NAME."
  (setf (thread/name thread) name))

(defun thread-os-tid (thread)
  "THREAD's number."
  (thread/id thread))

(defun thread-alive-p (thread)
  "Whether THREAD has not ended."
  (thread-alive? thread))

(defun thread-local-value (symbol thread errorp &optional (value nil write?))
  "Read or replace an existing dynamic binding, never a global cell. The kernel
lock prevents recycling the block; CMPXCHG avoids overwriting a concurrent unbind."
  (check-type symbol symbol)
  (check-type thread thread)
  (let ((result
          (%with-kernel-lock
            (if (or (null symbol) (eq symbol t) (zerop (thread/block thread)) (thread-done? thread))
                (unbound-marker)
                (%lap ((:rcx symbol) (:rdx (thread/block thread) :raw) (:r8 value) (:r9 write?)) (:rax)
                  (mov :rcx (@ (+ :rcx #.(- djos-constants:+other-lowtag+))))
                  (shr :rcx 32)
                  (je :absent)
                  (add :rdx :rcx)
                  (mov :rax (@ :rdx))
                  (cmp :rax #.(djos-constants:widetag :no-tls-value-marker))
                  (je :absent)
                  (cmp :r9 #.djos-constants:+nil-descriptor+)
                  (je :done)
                  (lock (cmpxchg (@ :rdx) :r8))
                  (jne :absent)
                  (mov :rax :r8)
                  (jmp :done)
                  (:label :absent)
                  (mov :eax #.(djos-constants:widetag :unbound-marker))
                  (:label :done))))))
    (cond ((not (eq result (unbound-marker))) (values result t))
          (errorp (error 'symbol-value-in-thread-error :name symbol :thread thread))
          (t (values nil nil)))))

(defun symbol-value-in-thread (symbol thread &optional (errorp t))
  "SYMBOL's value bound in THREAD, and T; without a binding there an error, or two NILs unless ERRORP."
  (thread-local-value symbol thread errorp))

(defun (setf symbol-value-in-thread) (value symbol thread &optional (errorp t))
  "Make VALUE the value of SYMBOL's binding in THREAD; without a binding there an error if ERRORP."
  (thread-local-value symbol thread errorp value))

(defun list-all-threads ()
  "Snapshot the scheduler ring. Holding the kernel lock prevents block reuse during traversal."
  (%with-kernel-lock
    (let ((start (current-thread-block)))
      (let next ((block start) (threads nil))
        (let ((object (%lap ((:rax block :raw)) (:rax)
                        (mov :rax (@ (+ :rax #.(djos-constants:thread-offset :lisp-thread))))))
              (following (%mem-ref-word (+ block #.(djos-constants:thread-offset :next-thread)))))
          (when (and (thread? object) (thread-alive? object)) (push object threads))
          (if (or (zerop following) (= start following)) (nreverse threads)
              (next following threads)))))))

(defun thread-deadline (timeout)
  "Convert a relative timeout in seconds to an absolute internal time."
  (when timeout
    (check-type timeout (real 0 *))
    (+ (get-internal-real-time) (ceiling (* timeout internal-time-units-per-second)))))

(defun sb-join-thread (thread &key (default nil supplied?) timeout)
  "Return all thread results or distinguish timeout, abnormal exit and self-join."
  (when (eq thread (current-thread))
    (error 'join-thread-error :thread thread :problem :self-join))
  (let ((problem (cond ((not (await-thread thread (thread-deadline timeout))) :timeout)
                       ((thread/failure thread) :abort))))
    (cond ((not problem) (values-list (thread/results thread)))
          (supplied? (values default problem))
          (t (error 'join-thread-error :thread thread :problem problem)))))

(defun sb-interrupt-thread (thread function)
  "Post an asynchronous callback or report that the target cannot receive it."
  (unless (interrupt-thread thread function)
    (error 'interrupt-thread-error :thread thread))
  nil)

(defmacro return-from-thread (values-form &key allow-exit)
  "Unwind the worker, preserving every value of VALUES-FORM."
  `(let ((results (multiple-value-list ,values-form)))
     (if (main-thread-p)
         (if ,allow-exit (quit) (error "Cannot return from the main thread."))
         (throw '%thread-destroyed results))))

(defun abort-thread (&key allow-exit)
  "Unwind the worker and make a subsequent join report :ABORT."
  (if (main-thread-p)
      (if allow-exit (quit) (error "Cannot abort the main thread."))
      (progn
        (setf (thread/failure (current-thread)) :abort)
        (throw '%thread-destroyed nil))))

(defun terminate-thread (thread)
  "Ask THREAD to abort in its own context, running unwind cleanups."
  (sb-interrupt-thread thread (lambda () (abort-thread :allow-exit t))))

(defun mutex-name (mutex)
  "MUTEX's name."
  (mutex/name mutex))

(defun (setf mutex-name) (name mutex)
  "Name MUTEX NAME."
  (setf (mutex/name mutex) name))

(defun mutex-owner (mutex)
  "The thread that holds MUTEX, or NIL."
  (mutex/owner mutex))

(defun holding-mutex-p (mutex)
  "Whether the running thread holds MUTEX."
  (holding-mutex? mutex))

(defun waitqueue-name (queue)
  "The name of the condition variable QUEUE."
  (waitqueue/name queue))

(defun sb-grab-mutex (mutex &key (waitp t) timeout)
  "Acquire MUTEX, optionally limiting the wait in seconds."
  (when (holding-mutex? mutex) (error "Recursive acquisition of ~S." mutex))
  (grab-mutex mutex :waitp waitp :deadline (thread-deadline timeout)))

(defun sb-release-mutex (mutex &key (if-not-owner :punt))
  "Never drop another thread's mutex unless explicitly forced."
  (cond ((holding-mutex? mutex) (release-mutex mutex))
        (t (ecase if-not-owner
             (:punt nil)
             (:warn (warn "Not the owner of ~S." mutex))
             (:error (error "Not the owner of ~S." mutex))
             (:force (release-mutex mutex))))))

(defun call-with-sb-mutex (mutex recursive? wait-p timeout value thunk)
  "Do not release an outer recursive hold or a lock lost to a timed-out wait."
  (when (and value (not (eq value (current-thread))))
    (error "Invalid mutex owner ~S." value))
  (cond ((not (holding-mutex? mutex))
         (call-with-lock-attempts mutex (lambda (m) (grab-mutex m :waitp nil))
                                  #'sb-release-mutex (thread-deadline (if wait-p timeout 0)) thunk))
        (recursive? (funcall thunk))
        (t (error "Recursive acquisition of ~S." mutex))))

(defmacro with-mutex ((mutex &key (wait-p t) timeout value) &body body)
  "Execute BODY only if MUTEX is acquired, releasing it on all exits."
  `(call-with-sb-mutex ,mutex nil ,wait-p ,timeout ,value (lambda () ,@body)))

(defmacro with-recursive-lock ((mutex &key (wait-p t) timeout) &body body)
  "Allow nested calls by the current owner of MUTEX."
  `(call-with-sb-mutex ,mutex t ,wait-p ,timeout nil (lambda () ,@body)))

(defun sb-condition-wait (queue mutex &key timeout)
  "Publish a waiter before releasing MUTEX. Timeout covers reacquisition too."
  (unless (holding-mutex? mutex) (error "CONDITION-WAIT requires ownership of ~S." mutex))
  (let ((deadline (thread-deadline timeout)) (ticket (list nil)))
    (unwind-protect
         (progn
           (%with-kernel-lock (push ticket (waitqueue/waiters queue)))
           (release-mutex mutex)
           (and (await-notification queue deadline (lambda () (car ticket)))
                (grab-mutex mutex :deadline deadline)))
      (unless (car ticket)
        (%with-kernel-lock
          (setf (waitqueue/waiters queue) (delete ticket (waitqueue/waiters queue))))))))

(defun sb-condition-notify (queue &optional (n 1))
  "Wake up to N registered waiters without accumulating future notifications."
  (check-type n (integer 0 *))
  (%with-kernel-lock
    (let wake ((left n))
      (when (and (plusp left) (waitqueue/waiters queue))
        (setf (car (pop (waitqueue/waiters queue))) t)
        (wake (1- left)))))
  (notify-parked (waitqueue/wake-offset queue))
  nil)

(defun sb-condition-broadcast (queue)
  "Wake every registered waiter."
  (sb-condition-notify queue most-positive-fixnum))

(defstruct (semaphore (:conc-name semaphore/) (:constructor build-semaphore (name count)) (:copier nil))
  "A count that threads wait on until it is above zero."
  (name nil :read-only t)
  (count 0)
  (lock (make-mutex) :read-only t)
  (queue (make-waitqueue) :read-only t))

(defstruct (semaphore-notification (:conc-name semaphore-notification/) (:copier nil))
  "Says whether a wait on a semaphore got it, also when the wait is left early."
  (status nil))

(defun make-semaphore (&key name (count 0))
  "Create a counting semaphore with COUNT available permits."
  (check-type count (integer 0 *))
  (build-semaphore name count))

(defun semaphore-name (semaphore)
  "SEMAPHORE's name."
  (semaphore/name semaphore))

(defun semaphore-count (semaphore)
  "SEMAPHORE's count."
  (semaphore/count semaphore))

(defun semaphore-notification-status (notification)
  "Whether the wait given NOTIFICATION got its semaphore."
  (semaphore-notification/status notification))

(defun clear-semaphore-notification (notification)
  "Make NOTIFICATION fit for another wait."
  (setf (semaphore-notification/status notification) nil))

(defun signal-semaphore (semaphore &optional (n 1))
  "Return N permits and wake waiters, which may require different counts."
  (check-type n (integer 1 *))
  (call-with-masked-mutex
   (semaphore/lock semaphore)
   (lambda ()
     (incf (semaphore/count semaphore) n)
     (condition-broadcast (semaphore/queue semaphore)))))

(defun wait-on-semaphore (semaphore &key (n 1) timeout notification)
  "Atomically take N permits and return the remaining count, or NIL on timeout."
  (check-type n (integer 1 *))
  (let ((deadline (thread-deadline timeout)) (lock (semaphore/lock semaphore)))
    (call-with-mutex
     lock
     (lambda ()
       (let retry ()
         (cond ((>= (semaphore/count semaphore) n)
                (without-interrupts
                  (when notification
                    (when (semaphore-notification/status notification)
                      (error "Semaphore notification already set."))
                    (setf (semaphore-notification/status notification) t))
                  (decf (semaphore/count semaphore) n)))
               ((condition-wait (semaphore/queue semaphore) lock deadline) (retry)))))
     deadline)))

(defun try-semaphore (semaphore &optional (n 1) notification)
  "Attempt to take N permits without waiting."
  (wait-on-semaphore semaphore :n n :notification notification :timeout 0))

(defmacro barrier ((kind) &body forms)
  "Preserve the values of FORMS and issue a full hardware fence on x86-64."
  (unless (member kind '(:compiler :memory :read :write :data-dependency))
    (error "Unknown barrier kind ~S." kind))
  `(multiple-value-prog1 (progn ,@forms) (mfence)))

(defstruct (rwlock (:conc-name rwlock/) (:copier nil))
  "Shared readers or one exclusive writer, serialized by a short internal mutex."
  (lock (make-mutex) :read-only t)
  (queue (make-waitqueue) :read-only t)
  (readers nil)
  (writer nil))

(defun acquire-rwlock (lock exclusive?)
  "Wait until LOCK admits the requested access and record the caller's hold."
  (call-with-mutex
   (rwlock/lock lock)
   (lambda ()
     (let retry ()
       (cond ((or (eq (rwlock/writer lock) (current-thread))
                  (and exclusive? (member (current-thread) (rwlock/readers lock))))
              (error "Cannot recursively acquire a write lock."))
             ((or (rwlock/writer lock) (and exclusive? (rwlock/readers lock)))
              (condition-wait (rwlock/queue lock) (rwlock/lock lock))
              (retry))
             (exclusive? (setf (rwlock/writer lock) (current-thread)))
             (t (push (current-thread) (rwlock/readers lock)))))
     t)))

(defun rwlock-rdlock (lock)
  "Take LOCK for reading, beside other readers."
  (acquire-rwlock lock nil))

(defun rwlock-wrlock (lock)
  "Take LOCK for writing, alone."
  (acquire-rwlock lock t))

(defun rwlock-unlock (lock)
  "Release a read or write hold owned by the calling thread."
  (call-with-masked-mutex
   (rwlock/lock lock)
   (lambda ()
     (cond ((eq (rwlock/writer lock) (current-thread)) (setf (rwlock/writer lock) nil))
           ((member (current-thread) (rwlock/readers lock))
            (setf (rwlock/readers lock) (delete (current-thread) (rwlock/readers lock) :count 1)))
           (t (error "No read or write hold to release.")))
     (unless (rwlock/readers lock) (condition-broadcast (rwlock/queue lock)))
     t)))

(let ((package (or (find-package "SB-THREAD") (make-package "SB-THREAD" :use nil)))
      (symbols '(*current-thread* thread make-thread thread-name thread-os-tid thread-alive-p
                 thread-yield main-thread main-thread-p list-all-threads terminate-thread
                 return-from-thread abort-thread thread-error thread-error-thread
                 join-thread-error join-thread-error-thread join-thread-problem
                 interrupt-thread-error interrupt-thread-error-thread
                 symbol-value-in-thread symbol-value-in-thread-error
                 make-rwlock rwlock-rdlock rwlock-wrlock rwlock-unlock
                 mutex make-mutex mutex-name mutex-owner holding-mutex-p with-mutex with-recursive-lock
                 waitqueue make-waitqueue waitqueue-name semaphore make-semaphore semaphore-name
                 semaphore-count wait-on-semaphore try-semaphore signal-semaphore
                 semaphore-notification make-semaphore-notification semaphore-notification-status
                 clear-semaphore-notification barrier)))
  (import symbols package)
  (export symbols package)
  ;; Keep the original DJOS API's signatures and failure behavior for existing callers.
  (dolist (pair '((join-thread sb-join-thread) (interrupt-thread sb-interrupt-thread)
                  (destroy-thread terminate-thread) (grab-mutex sb-grab-mutex)
                  (release-mutex sb-release-mutex) (condition-wait sb-condition-wait)
                  (condition-notify sb-condition-notify) (condition-broadcast sb-condition-broadcast)))
    (let ((symbol (intern (symbol-name (first pair)) package)))
      (setf (symbol-function symbol) (symbol-function (second pair)))
      (export (list symbol) package))))
