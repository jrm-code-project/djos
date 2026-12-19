;;; -*- mode: lisp; -*-
;;;; -*- indent-tabs-mode: nil -*-
;;;; Bordeaux-Threads 1 on DJOS: the runtime's threads, mutexes and wait queues (clc-runtime/threads.lisp).
;;;; Waiting yields and polls.  INTERRUPT-THREAD and DESTROY-THREAD are asynchronous (D135).
;;;; Semaphores and timeouts come from default-implementations.lisp.

(in-package #:bordeaux-threads)

(deftype thread ()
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

(defun current-thread ()
  (djos-system::current-thread))

(defun threadp (object)
  (typep object 'djos-system::thread))

(defun thread-name (thread)
  (djos-system::thread/name thread))

;;; Locks

(deftype lock () 'djos-system::mutex)

(defstruct (recursive-lock (:conc-name recursive-lock/)
            (:constructor make-recursive-lock (&optional name &aux (mutex (djos-system::make-mutex :name name))))
            (:copier nil))
  (name nil :read-only t)
  (mutex nil :read-only t)
  (count 0))

(defun lock-p (object)
  (typep object 'djos-system::mutex))

(defun make-lock (&optional name)
  (djos-system::make-mutex :name (or name "Anonymous lock")))

(defun acquire-lock (lock &optional (wait-p t))
  (loop
    (when (djos-system::grab-mutex lock :waitp nil)
      (return t))
    (unless wait-p
      (return nil))
    (djos-system::thread-yield)))

(defun release-lock (lock)
  (djos-system::release-mutex lock))

(defmacro with-lock-held ((place) &body body)
  `(djos-system::call-with-mutex ,place (lambda () ,@body)))

(defun acquire-recursive-lock (lock &optional (wait-p t))
  (cond
    ((djos-system::holding-mutex? (recursive-lock/mutex lock))
     (incf (recursive-lock/count lock)))
    ((djos-system::grab-mutex (recursive-lock/mutex lock) :waitp wait-p)
     (setf (recursive-lock/count lock) 1))
    (t (return-from acquire-recursive-lock nil)))
  t)

(defun release-recursive-lock (lock)
  (when (zerop (decf (recursive-lock/count lock)))
    (djos-system::release-mutex (recursive-lock/mutex lock))))

(defmacro with-recursive-lock-held ((place &key timeout) &body body)
  (declare (ignore timeout))
  `(djos-system::call-with-lock-attempts
    ,place (lambda (item) (acquire-recursive-lock item nil))
    #'release-recursive-lock nil (lambda () ,@body)))

;;; Condition variables

(defun make-condition-variable (&key name)
  (djos-system::make-waitqueue :name (or name "Anonymous condition variable")))

(defun condition-wait (condition-variable lock &key timeout)
  (djos-system::condition-wait
   condition-variable lock
   (when timeout (+ (get-internal-real-time) (ceiling (* timeout internal-time-units-per-second))))))

(defun condition-notify (condition-variable)
  (djos-system::condition-notify condition-variable))

(defun thread-yield ()
  (djos-system::thread-yield))

;;; Introspection

(defun all-threads ()
  (let ((main (current-thread)))
    (djos-system::call-with-mutex
     *registry-lock*
     (lambda ()
       (let ((live (remove-if-not #'djos-system::thread-alive? *registry*)))
         (if (member main live) live (cons main live)))))))

(defun interrupt-thread (thread function &rest args)
  (djos-system::interrupt-thread thread (if args (lambda () (apply function args)) function))
  thread)

(defun destroy-thread (thread)
  (djos-system::destroy-thread thread)
  thread)

(defun thread-alive-p (thread)
  (djos-system::thread-alive? thread))

(defun join-thread (thread)
  (djos-system::join-thread thread))

(mark-supported)
