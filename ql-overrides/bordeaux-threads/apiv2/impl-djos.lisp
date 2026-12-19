;;; -*- mode: lisp; -*-
;;;; -*- indent-tabs-mode: nil -*-
;;;; Bordeaux-Threads 2 on DJOS: the runtime's threads, mutexes and wait queues (clc-runtime/threads.lisp).
;;;; Waiting yields and polls deadlines.  INTERRUPT-THREAD and DESTROY-THREAD are asynchronous (D135): the
;;;; target is interrupted outside WITHOUT-INTERRUPTS, wherever it runs.  WITH-TIMEOUT is the portable
;;;; one of timeout-interrupt.lisp.

(in-package :bordeaux-threads-2)

(defun %deadline (timeout)
  (when timeout
    (+ (get-internal-real-time) (ceiling (* timeout internal-time-units-per-second)))))

(defun %deadline-passed? (deadline)
  (and deadline (>= (get-internal-real-time) deadline)))

;;; Threads

(deftype native-thread ()
  'djos-system::thread)

(defvar *registry-lock* (djos-system::make-mutex :name "thread registry"))
(defvar *registry* '())

(defun %make-thread (function name)
  (let ((thread (djos-system::make-thread function :name name)))
    (djos-system::call-with-mutex
     *registry-lock*
     (lambda ()
       (setf *registry* (cons thread (remove-if-not #'djos-system::thread-alive? *registry*)))))
    thread))

(defun %current-thread ()
  (djos-system::current-thread))

(defun %thread-name (thread)
  (djos-system::thread/name thread))

(defun %join-thread (thread)
  (djos-system::join-thread thread :default nil))

(defun %thread-yield ()
  (djos-system::thread-yield))

;;; Introspection

(defun %all-threads ()
  (let ((main (%current-thread)))
    (djos-system::call-with-mutex
     *registry-lock*
     (lambda ()
       (let ((live (remove-if-not #'djos-system::thread-alive? *registry*)))
         (if (member main live) live (cons main live)))))))

(defun %interrupt-thread (thread function)
  (djos-system::interrupt-thread thread function))

(defun %destroy-thread (thread)
  (djos-system::destroy-thread thread))

(defun %thread-alive-p (thread)
  (djos-system::thread-alive? thread))

;;; Non-recursive locks

(deftype native-lock ()
  'djos-system::mutex)

(defun %make-lock (name)
  (djos-system::make-mutex :name name))

(defun %acquire-lock (lock waitp timeout)
  (cond
    ((not waitp)
     (djos-system::grab-mutex lock :waitp nil))
    (t
     (let ((deadline (%deadline timeout)))
       (loop
         (when (djos-system::grab-mutex lock :waitp nil)
           (return t))
         (when (%deadline-passed? deadline)
           (return nil))
         (djos-system::thread-yield))))))

(defun %release-lock (lock)
  (djos-system::release-mutex lock))

(defmacro %with-lock ((lock timeout) &body body)
  `(djos-system::call-with-mutex ,lock (lambda () ,@body) (%deadline ,timeout)))

;;; Recursive locks

(defstruct (native-recursive-lock (:conc-name native-recursive-lock/)
            (:constructor %make-recursive-lock (name &aux (mutex (djos-system::make-mutex :name name))))
            (:predicate nil)
            (:copier nil))
  (name nil :read-only t)
  (mutex nil :read-only t)
  (count 0))

(defun %acquire-recursive-lock (lock waitp timeout)
  (cond
    ((djos-system::holding-mutex? (native-recursive-lock/mutex lock))
     (incf (native-recursive-lock/count lock))
     t)
    ((%acquire-lock (native-recursive-lock/mutex lock) waitp timeout)
     (setf (native-recursive-lock/count lock) 1)
     t)
    (t nil)))

(defun %release-recursive-lock (lock)
  (when (zerop (decf (native-recursive-lock/count lock)))
    (djos-system::release-mutex (native-recursive-lock/mutex lock))))

(defmacro %with-recursive-lock ((lock timeout) &body body)
  `(djos-system::call-with-lock-attempts
    ,lock (lambda (item) (%acquire-recursive-lock item nil nil))
    #'%release-recursive-lock (%deadline ,timeout) (lambda () ,@body)))

;;; Semaphores: the portable implementation of api-semaphores.lisp.

;;; Condition variables

(deftype condition-variable ()
  'djos-system::waitqueue)

(defun %make-condition-variable (name)
  (djos-system::make-waitqueue :name name))

(defun %condition-wait (cv lock timeout)
  "Release LOCK, wait for a notification of CV or the TIMEOUT, take LOCK again.  True if notified."
  (djos-system::condition-wait cv lock (%deadline timeout)))

(defun %condition-notify (cv)
  (djos-system::condition-notify cv))

(defun %condition-broadcast (cv)
  (djos-system::condition-broadcast cv))
