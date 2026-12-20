;;; -*- mode: lisp; -*-
;;;; Threads (D45 steps 4-5; THREADS.md 11; OS.md 6-7): Lisp threads on the kernel's preemptive
;;;; scheduler, on every CPU.  The names follow SBCL's SB-THREAD.  A thread's Lisp object is a
;;;; THREAD structure; its block (THREADS.md 2) holds the object in LISP_THREAD, so the collector
;;;; keeps it while the thread runs.  Thread 0 gets its object the first time CURRENT-THREAD asks.

(in-package "DJOS-SYSTEM")

(defstruct (thread (:conc-name thread/)
                   (:predicate thread?) (:constructor build-thread (name function)) (:copier nil))
  "Lisp execution state, including the entry function and completion information used by JOIN-THREAD."
  (name nil)
  (function nil :read-only t)
  (foreign-call nil)                    ; only a dedicated ring-3 CFFI worker
  (results nil)                         ; the function's values, once it returns
  (finished nil)                        ; true once the function returned or failed
  (failure nil)                         ; the error that ended it, if one did
  (block 0)                             ; the kernel's thread block (a fixnum address)
  (id -1))                              ; its thread id there

(defun thread-gone? (thread)
  "Test whether THREAD's kernel block is dead or has been reused, regardless of how THREAD ended."
  (let ((block (thread/block thread)))
    (and (/= block 0)
         (or (/= (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id))) (thread/id thread))
             (= (%mem-ref32 (+ block #.(djos-constants:thread-offset :state))) 5)))))

(defun thread-done? (thread)
  "Test whether THREAD finished, recording a failure if the kernel ended it unexpectedly."
  ;; A thread sets FINISHED before the kernel ends it, so a block found gone is a trap only if
  ;; FINISHED is still false afterwards: on another CPU the thread may finish between the reads.
  (or (thread/finished thread)
      (when (thread-gone? thread)
        (unless (thread/finished thread)
          (setf (thread/failure thread) "the kernel ended it (a trap)"
                (thread/finished thread) t))
        t)))

(defmethod print-object ((thread thread) stream)
  "Show the thread name and whether execution has finished."
  (print-unreadable-object (thread stream :type t :identity t)
    (format stream "~S ~A" (thread/name thread) (if (thread/finished thread) "finished" "alive"))))

(defun current-thread ()
  "The running thread's THREAD object."
  (let ((object (current-thread-object)))
    (if (thread? object)
        object
        (let ((main (build-thread "main thread" nil))
              (block (current-thread-block)))
          (setf (thread/block main) block
                (thread/id main) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id))))
          (%set-current-thread-object main)
          main))))

(defvar *current-thread* (current-thread)
  "The initial thread globally, dynamically bound by each Lisp worker.")
(defvar *main-thread* *current-thread*)

(defun initialize-main-thread ()
  "Replace the saved thread object after an image restore."
  (setq *current-thread* (current-thread) *main-thread* *current-thread*))
(push 'initialize-main-thread *init-hooks*)

(defun run-thread (thread arguments)
  "The body of every thread but thread 0: calls its function and records how that ended.  The kernel
ends the thread when this returns."
  (handler-case
      (let ((*current-thread* thread))
        (setf (thread/results thread)
              (catch '%thread-destroyed
                (call-with-interrupts
                 (lambda () (multiple-value-list (apply (thread/function thread) arguments)))))))
    ;; a serious condition, not only an error: CONTROL-STACK-EXHAUSTED is a STORAGE-CONDITION (D115)
    (serious-condition (condition)
      (setf (thread/failure thread) condition)
      (ignore-errors
       (format *error-output* "~&;; thread ~S failed: ~A~%" (thread/name thread) condition))))
  (setf (thread/finished thread) t)
  nil)

(defun make-thread (function &key name arguments)
  "A new thread that applies FUNCTION to ARGUMENTS (a list, or one argument); it starts at once."
  (let* ((thread (build-thread name function))
         (arguments (if (listp arguments) arguments (list arguments)))
         (block (%with-kernel-lock
                  (let ((block (create-thread-block (lambda () (run-thread thread arguments)) thread)))
                    (unless (zerop block)
                      (setf (thread/block thread) block
                            (thread/id thread) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id)))))
                    block))))
    (when (eql block 0)
      (error "Cannot make another thread: ~:[the kernel has no scheduler~;no room left for its stack~]"
             (thread-create-possible?)))
    thread))

(defun thread-create-possible? ()
  "Return true if the kernel scheduler is active, regardless of available stack space."
  ;; whether the kernel runs a scheduler at all (its running thread is in the interrupt state block)
  (/= (interrupt-field #.(djos-constants:interrupt-offset :scheduler)) 0))

(defun thread-yield ()
  "Lets the other runnable threads run before this one goes on."
  (%thread-yield))

(defun thread-alive? (thread)
  "Return true until THREAD finishes or the kernel ends it."
  (not (thread-done? thread)))

;;; Interrupts (D135).  INTERRUPT-THREAD queues a function for the target and posts the target's
;;; block field INTERRUPT-PENDING, then kicks its CPU with an IPI.  The kernel (kernel-interrupts.lisp,
;;; INTERRUPT-DELIVERY) diverts the target, at a timer tick or the IPI, only where it would also
;;; preempt it (outside kernel text, not pseudo-atomic, CR8 < 2, ring 0, no driver code), and only
;;; while the block's INTERRUPT-MASK is 0.  The diversion raises the mask and calls %RUN-INTERRUPTS
;;; (static root :interrupt) on the target's own stack; the stub or the unwinder restores the mask.
;;; Code that must not be abandoned
;;; halfway (mutex and table internals) runs under WITHOUT-INTERRUPTS.

(defun call-without-interrupts (function)
  "Call FUNCTION with interrupts for this thread held back until it returns or leaves."
  (%interrupt-mask-up)
  (unwind-protect (funcall function)
    (%interrupt-mask-down)))

(defmacro without-interrupts (&body body)
  "Run BODY with interrupts for this thread held back."
  `(call-without-interrupts (lambda () ,@body)))

(defun call-with-interrupts (function)
  "Call FUNCTION with the interrupt mask cleared (also inside WITHOUT-INTERRUPTS), then restore it."
  (let ((mask (%interrupt-mask)))
    (unwind-protect (progn (%interrupt-mask-set 0) (funcall function))
      ;; CLC removes one level of cleanup inhibition on normal fall-through.
      (%interrupt-mask-set (1+ mask)))))

(defmacro with-interrupts (&body body)
  "Run BODY with interrupts enabled, even inside WITHOUT-INTERRUPTS."
  `(call-with-interrupts (lambda () ,@body)))

(defun %interrupt-queue (block)
  "Read the live block's tagged FIFO root with the kernel lock held."
  (%lap ((:rax block :raw)) (:rax)
        (mov :rax (@ (+ :rax #.(djos-constants:thread-offset :interrupt-queue))))))

(defun %set-interrupt-queue (block queue)
  "Publish the live block's tagged FIFO and its pending flag under the kernel lock."
  (%lap ((:rax block :raw) (:rcx queue)) nil
        (mov (@ (+ :rax #.(djos-constants:thread-offset :interrupt-queue))) :rcx))
  (%mem-set-word (+ block #.(djos-constants:thread-offset :interrupt-pending)) (if queue 1 0)))

(defun %run-interrupts ()
  "Called only by the interrupt stub with delivery masked. Re-arm before calling out so that
a non-local exit cannot strand the rest of the queue."
  (let ((block (current-thread-block)))
    (let dispatch ()
      (let ((function
              (%with-kernel-lock
                (let ((queue (%interrupt-queue block)))
                  (%set-interrupt-queue block (cdr queue))
                  (car queue)))))
        (when function
          (funcall function)
          (dispatch))))))

(defun interrupt-install ()
  "Put %RUN-INTERRUPTS where the kernel's delivery code finds it."
  (%static-set #.(djos-constants:static-root :interrupt) #'%run-interrupts))
(interrupt-install)
(push 'interrupt-install *init-hooks*)

(defun interrupt-thread (thread function)
  "Run FUNCTION (no arguments) in THREAD asynchronously, as soon as the thread is outside code that
masks interrupts. Return NIL for a finished or foreign thread. Self-delivery also respects the mask."
  (declare (type thread thread) (type function function))
  (let ((entry (list function)))
    ;; The same lock serializes dequeue and block recycling. Never wait for
    ;; another lock while posting to ourselves in a nested kernel section.
    (%with-kernel-lock
      (let ((block (thread/block thread)))
        (unless (or (zerop block) (thread-done? thread)
                    (not (zerop (%mem-ref-word (+ block #.(djos-constants:thread-offset :cr3))))))
          (%set-interrupt-queue block (nconc (%interrupt-queue block) entry))
          (%interrupt-kick block)
          t)))))

(defun destroy-thread (thread)
  "Ends THREAD asynchronously: an interrupt throws out of its function, running its cleanup forms,
once it is outside WITHOUT-INTERRUPTS.  Returns true, or NIL when THREAD has finished."
  (and (thread/function thread)
       (interrupt-thread thread (lambda () (throw '%thread-destroyed nil)))))

(defun check-interrupts ()
  "Obsolete since interrupts are asynchronous; kept so callers still link.  Returns NIL."
  nil)

(defun join-thread (thread &key (default nil default-p))
  "Waits for THREAD to finish and returns its function's values.  If an error ended it, returns
DEFAULT when one is given, else signals an error."
  (do () ((thread-done? thread)) (thread-yield))
  (cond ((null (thread/failure thread)) (values-list (thread/results thread)))
        (default-p default)
        (t (error "Thread ~S failed: ~A" (thread/name thread) (thread/failure thread)))))

;;; Mutexes and condition variables (OS.md 7, built in Lisp).  XCHG makes taking a mutex one
;;; indivisible step on any number of CPUs.

(defstruct (mutex (:conc-name mutex/) (:predicate mutex?) (:constructor make-mutex (&key name)) (:copier nil))
  "Mutual exclusion lock recording its owner and tracking abandonment when the owner exits."
  (name nil)
  (word (list 0) :read-only t)                       ; car: 0 free, 1 held
  (owner nil)
  (recovery (list 0) :read-only t)                   ; car: 1 while a thread takes the mutex over from a dead owner
  (abandoned 0))                        ; how many times a dead owner's hold was taken over

(defun %take-abandoned-mutex (mutex owner)
  "Try to take MUTEX from its dead OWNER, counting the takeover and returning T on success."
  ;; D79: OWNER, which holds MUTEX, has ended without releasing it (a trap ended its thread, or its
  ;; function returned holding it).  One thread at a time looks, under the RECOVERY word; whoever
  ;; still finds OWNER there takes the hold over.  The word stays 1 throughout, so nobody else can
  ;; have taken the mutex meanwhile.  What the mutex guarded may be half changed: the new owner
  ;; sees ABANDONED go up.
  (when (eql (%swap-car-fixnum (mutex/recovery mutex) 1) 0)
    (let ((taken (when (eq (mutex/owner mutex) owner)
                   (setf (mutex/owner mutex) (current-thread))
                   (incf (mutex/abandoned mutex))
                   t)))
      (%swap-car-fixnum (mutex/recovery mutex) 0)
      taken)))

(defun grab-mutex (mutex &key (waitp t))
  "Takes MUTEX, waiting (yielding) while another thread holds it; with WAITP false, returns NIL
instead of waiting.  A mutex whose owner's thread has ended is taken over (MUTEX/ABANDONED counts
those)."
  (do () (nil)
    (%interrupt-mask-up)
    (let ((taken (eql (%swap-car-fixnum (mutex/word mutex) 1) 0)))
      (when taken (setf (mutex/owner mutex) (current-thread)))
      (%interrupt-mask-down)
      (when taken (return t)))
    (let ((owner (mutex/owner mutex)))
      (when (and (thread? owner) (not (eq owner (current-thread))) (thread-done? owner)
                 (without-interrupts (%take-abandoned-mutex mutex owner)))
        (return t)))
    (unless waitp (return nil))
    (thread-yield)))

(defun release-mutex (mutex)
  "Clear the owner of MUTEX and make it available to other threads.  Return NIL."
  (%interrupt-mask-up)
  (setf (mutex/owner mutex) nil)
  (%swap-car-fixnum (mutex/word mutex) 0)
  (%interrupt-mask-down)
  nil)

(defun holding-mutex? (mutex)
  "Return true if the calling thread owns MUTEX."
  (eq (mutex/owner mutex) (current-thread)))

(defun call-with-lock-attempts (lock try-acquire release deadline thunk)
  "Try without blocking under the mask; wait outside it. Only reopen delivery after
the release cleanup is installed. DEADLINE is absolute internal time, or NIL."
  (let retry ()
    (%interrupt-mask-up)
    (if (funcall try-acquire lock)
        (unwind-protect (progn (%interrupt-mask-down) (funcall thunk))
          (funcall release lock))
        (progn
          (%interrupt-mask-down)
          (unless (and deadline (>= (get-internal-real-time) deadline))
            (thread-yield)
            (retry))))))

(defun call-with-mutex (mutex function &optional deadline)
  "Call FUNCTION holding MUTEX, releasing it even on an asynchronous non-local exit."
  (call-with-lock-attempts mutex (lambda (m) (grab-mutex m :waitp nil))
                           #'release-mutex deadline function))

(defun call-with-masked-mutex (mutex thunk)
  "Defer async callbacks from acquisition through release, including any non-local exit."
  (without-interrupts (call-with-mutex mutex thunk)))

(setq *link-lock* (make-mutex :name "FASL linker"))

(defstruct (waitqueue (:conc-name waitqueue/)
                      (:predicate waitqueue?) (:constructor make-waitqueue (&key name)) (:copier nil))
  "Condition wait set whose generation counter changes when a notification is issued."
  (name nil :read-only t)
  (generation 0)                        ; counts notifications
  (waiters nil))                        ; individually addressable SB-THREAD waiters

(defun condition-wait (queue mutex &optional deadline)
  "Release MUTEX until notification or an absolute internal-time DEADLINE. Always retake it."
  (let ((generation (waitqueue/generation queue)))
    (unwind-protect
         (progn
           (release-mutex mutex)
           (let wait ()
             (cond ((/= generation (waitqueue/generation queue)) t)
                   ((and deadline (>= (get-internal-real-time) deadline)) nil)
                   (t (thread-yield) (wait)))))
      (unless (holding-mutex? mutex) (grab-mutex mutex)))))

(defun condition-notify (queue)
  "Advance QUEUE's generation so that all threads waiting on the old generation can proceed."
  (incf (waitqueue/generation queue))
  nil)

(defun condition-broadcast (queue)
  "Notify every waiter on QUEUE; CONDITION-NOTIFY has the same effect here."
  (condition-notify queue))

(import '(thread current-thread make-thread join-thread thread-yield thread-alive? thread/name
          interrupt-thread destroy-thread check-interrupts without-interrupts with-interrupts
          mutex make-mutex grab-mutex release-mutex holding-mutex? call-with-mutex mutex/abandoned
          waitqueue make-waitqueue condition-wait condition-notify condition-broadcast)
        "COMMON-LISP-USER")
