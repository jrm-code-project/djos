;;; -*- mode: lisp; -*-
;;;; Threads (D45 steps 4-5; THREADS.md 11; OS.md 6-7): Lisp threads on the kernel's preemptive
;;;; scheduler, on every CPU.  The names follow SBCL's SB-THREAD.  A thread's Lisp object is a
;;;; THREAD structure; its block (THREADS.md 2) holds the object in LISP_THREAD, so the collector
;;;; keeps it while the thread runs.  Thread 0 gets its object the first time CURRENT-THREAD asks.

(in-package "DJOS-SYSTEM")

(defstruct (thread (:constructor build-thread (name function)) (:copier nil))
  "Lisp execution state, including the entry function and completion information used by JOIN-THREAD."
  name
  function
  (results nil)                         ; the function's values, once it returns
  (finished nil)                        ; true once the function returned or failed
  (failure nil)                         ; the error that ended it, if one did
  (block 0)                             ; the kernel's thread block (a fixnum address)
  (id -1))                              ; its thread id there

(defun thread-gone-p (thread)
  "Test whether THREAD's kernel block is dead or has been reused, regardless of how THREAD ended."
  (let ((block (thread-block thread)))
    (and (/= block 0)
         (or (/= (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id))) (thread-id thread))
             (= (%mem-ref32 (+ block #.(djos-constants:thread-offset :state))) 5)))))

(defun thread-done-p (thread)
  "Test whether THREAD finished, recording a failure if the kernel ended it unexpectedly."
  ;; A thread sets FINISHED before the kernel ends it, so a block found gone is a trap only if
  ;; FINISHED is still false afterwards: on another CPU the thread may finish between the reads.
  (or (thread-finished thread)
      (when (thread-gone-p thread)
        (unless (thread-finished thread)
          (setf (thread-failure thread) "the kernel ended it (a trap)"
                (thread-finished thread) t))
        t)))

(defmethod print-object ((thread thread) stream)
  "Show the thread name and whether execution has finished."
  (print-unreadable-object (thread stream :type t :identity t)
    (format stream "~S ~A" (thread-name thread) (if (thread-finished thread) "finished" "alive"))))

(defun current-thread ()
  "The running thread's THREAD object."
  (let ((object (current-thread-object)))
    (if (thread-p object)
        object
        (let ((main (build-thread "main thread" nil)))
          (%set-current-thread-object main)
          main))))

(defun run-thread (thread arguments)
  "The body of every thread but thread 0: calls its function and records how that ended.  The kernel
ends the thread when this returns."
  (handler-case
      (setf (thread-results thread) (multiple-value-list (apply (thread-function thread) arguments)))
    ;; a serious condition, not only an error: CONTROL-STACK-EXHAUSTED is a STORAGE-CONDITION (D115)
    (serious-condition (condition)
      (setf (thread-failure thread) condition)
      (ignore-errors
       (format *error-output* "~&;; thread ~S failed: ~A~%" (thread-name thread) condition))))
  (setf (thread-finished thread) t)
  nil)

(defun make-thread (function &key name arguments)
  "A new thread that applies FUNCTION to ARGUMENTS (a list, or one argument); it starts at once."
  (let* ((thread (build-thread name function))
         (arguments (if (listp arguments) arguments (list arguments)))
         (block (create-thread-block (lambda () (run-thread thread arguments)) thread)))
    (when (eql block 0)
      (error "Cannot make another thread: ~:[the kernel has no scheduler~;no room left for its stack~]"
             (thread-create-possible-p)))
    (setf (thread-block thread) block
          (thread-id thread) (%mem-ref32 (+ block #.(djos-constants:thread-offset :thread-id))))
    thread))

(defun thread-create-possible-p ()
  "Return true if the kernel scheduler is active, regardless of available stack space."
  ;; whether the kernel runs a scheduler at all (its running thread is in the interrupt state block)
  (/= (interrupt-field #.(djos-constants:interrupt-offset :scheduler)) 0))

(defun thread-yield ()
  "Lets the other runnable threads run before this one goes on."
  (%thread-yield))

(defun thread-alive-p (thread)
  "Return true until THREAD finishes or the kernel ends it."
  (not (thread-done-p thread)))

(defun join-thread (thread &key (default nil default-p))
  "Waits for THREAD to finish and returns its function's values.  If an error ended it, returns
DEFAULT when one is given, else signals an error."
  (do () ((thread-done-p thread)) (thread-yield))
  (cond ((null (thread-failure thread)) (values-list (thread-results thread)))
        (default-p default)
        (t (error "Thread ~S failed: ~A" (thread-name thread) (thread-failure thread)))))

;;; Mutexes and condition variables (OS.md 7, built in Lisp).  XCHG makes taking a mutex one
;;; indivisible step on any number of CPUs.

(defstruct (mutex (:constructor make-mutex (&key name)) (:copier nil))
  "Mutual exclusion lock recording its owner and tracking abandonment when the owner exits."
  name
  (word (list 0))                       ; car: 0 free, 1 held
  (owner nil)
  (recovery (list 0))                   ; car: 1 while a thread takes the mutex over from a dead owner
  (abandoned 0))                        ; how many times a dead owner's hold was taken over

(defun %take-abandoned-mutex (mutex owner)
  "Try to take MUTEX from its dead OWNER, counting the takeover and returning T on success."
  ;; D79: OWNER, which holds MUTEX, has ended without releasing it (a trap ended its thread, or its
  ;; function returned holding it).  One thread at a time looks, under the RECOVERY word; whoever
  ;; still finds OWNER there takes the hold over.  The word stays 1 throughout, so nobody else can
  ;; have taken the mutex meanwhile.  What the mutex guarded may be half changed: the new owner
  ;; sees ABANDONED go up.
  (when (eql (%swap-car-fixnum (mutex-recovery mutex) 1) 0)
    (let ((taken (when (eq (mutex-owner mutex) owner)
                   (setf (mutex-owner mutex) (current-thread)
                         (mutex-abandoned mutex) (1+ (mutex-abandoned mutex)))
                   t)))
      (%swap-car-fixnum (mutex-recovery mutex) 0)
      taken)))

(defun grab-mutex (mutex &key (waitp t))
  "Takes MUTEX, waiting (yielding) while another thread holds it; with WAITP false, returns NIL
instead of waiting.  A mutex whose owner's thread has ended is taken over (MUTEX-ABANDONED counts
those)."
  (do () (nil)
    (when (eql (%swap-car-fixnum (mutex-word mutex) 1) 0)
      (setf (mutex-owner mutex) (current-thread))
      (return t))
    (let ((owner (mutex-owner mutex)))
      (when (and (thread-p owner) (not (eq owner (current-thread))) (thread-done-p owner)
                 (%take-abandoned-mutex mutex owner))
        (return t)))
    (unless waitp (return nil))
    (thread-yield)))

(defun release-mutex (mutex)
  "Clear the owner of MUTEX and make it available to other threads.  Return NIL."
  (setf (mutex-owner mutex) nil)
  (%swap-car-fixnum (mutex-word mutex) 0)
  nil)

(defun holding-mutex-p (mutex)
  "Return true if the calling thread owns MUTEX."
  (eq (mutex-owner mutex) (current-thread)))

(defun call-with-mutex (mutex function)
  "Call FUNCTION with no arguments while holding MUTEX and release it even on a nonlocal exit."
  (grab-mutex mutex)
  (unwind-protect (funcall function) (release-mutex mutex)))

(defstruct (waitqueue (:constructor make-waitqueue (&key name)) (:copier nil))
  "Condition wait set whose generation counter changes when a notification is issued."
  name
  (generation 0))                       ; counts notifications

(defun condition-wait (queue mutex)
  "Releases MUTEX, waits until QUEUE is notified, then takes MUTEX again."
  (let ((generation (waitqueue-generation queue)))
    (release-mutex mutex)
    (do () ((not (eql generation (waitqueue-generation queue)))) (thread-yield))
    (grab-mutex mutex)
    t))

(defun condition-notify (queue)
  "Advance QUEUE's generation so that all threads waiting on the old generation can proceed."
  (setf (waitqueue-generation queue) (1+ (waitqueue-generation queue)))
  nil)

(defun condition-broadcast (queue)
  "Notify every waiter on QUEUE; CONDITION-NOTIFY has the same effect here."
  (condition-notify queue))

(import '(thread current-thread make-thread join-thread thread-yield thread-alive-p thread-name
          mutex make-mutex grab-mutex release-mutex holding-mutex-p call-with-mutex mutex-abandoned
          waitqueue make-waitqueue condition-wait condition-notify condition-broadcast)
        "COMMON-LISP-USER")
