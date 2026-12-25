;;; -*- mode: lisp; -*-
;;;; SB-CONCURRENCY mailboxes over DJOS mutexes and condition waits.

(in-package "DJOS-SYSTEM")

(defstruct (mailbox (:conc-name mailbox/) (:predicate mailboxp) (:copier nil)
                    (:constructor build-mailbox (name head tail count)))
  "A queue of messages between threads: a linked list from HEAD to TAIL, under LOCK, with READY signaled for
each message."
  (name nil :read-only t)
  (lock (make-mutex) :read-only t)
  (ready (make-waitqueue) :read-only t)
  head tail count)

(defun make-mailbox (&key name initial-contents)
  "Create a FIFO with a private copy of the initial message sequence."
  (let ((messages (map 'list #'identity initial-contents)))
    (build-mailbox name messages (last messages) (length messages))))

(defun mailbox-name (mailbox)
  "MAILBOX's name."
  (mailbox/name mailbox))

(defun mailbox-count (mailbox)
  "The number of messages in MAILBOX."
  (mailbox/count mailbox))

(defun mailbox-empty-p (mailbox)
  "Whether MAILBOX has no messages."
  (zerop (mailbox-count mailbox)))

(defun list-mailbox-messages (mailbox)
  "Snapshot pending messages in delivery order."
  (call-with-mutex (mailbox/lock mailbox) (lambda () (copy-list (mailbox/head mailbox)))))

(defun send-message (mailbox message)
  "Append MESSAGE and wake receivers, including when MESSAGE is NIL."
  (let ((cell (list message)))
    (call-with-masked-mutex
     (mailbox/lock mailbox)
     (lambda ()
       (if (mailbox/tail mailbox)
           (setf (cdr (mailbox/tail mailbox)) cell)
           (setf (mailbox/head mailbox) cell))
       (setf (mailbox/tail mailbox) cell)
       (incf (mailbox/count mailbox))
       (condition-notify (mailbox/ready mailbox))))))

(defun %take-messages (mailbox n)
  "Detach the first N cells. Caller holds the mutex with interrupts masked, 0 <= N <= count."
  (when (plusp n)
    (let* ((head (mailbox/head mailbox))
           (tail (if (= n (mailbox/count mailbox)) (mailbox/tail mailbox) (nthcdr (1- n) head))))
      (setf (mailbox/head mailbox) (cdr tail)
            (cdr tail) nil)
      (when (zerop (decf (mailbox/count mailbox) n))
        (setf (mailbox/tail mailbox) nil))
      head)))

(defun receive-pending-messages (mailbox &optional n)
  "Return up to N pending messages, or all of them when N is NIL."
  (when n (check-type n (integer 0 *)))
  (call-with-masked-mutex
   (mailbox/lock mailbox)
   (lambda ()
     (let ((count (mailbox/count mailbox)))
       (%take-messages mailbox (if n (min n count) count))))))

(defun receive-message (mailbox &key timeout)
  "Return a message and T, or NIL and NIL after TIMEOUT seconds."
  (let* ((deadline (thread-deadline timeout))
         (lock (mailbox/lock mailbox))
         (cell (call-with-mutex
                lock
                (lambda ()
                  (let retry ()
                    (cond ((mailbox/head mailbox)
                           (without-interrupts (%take-messages mailbox 1)))
                          ((condition-wait (mailbox/ready mailbox) lock deadline) (retry)))))
                deadline)))
    (values (car cell) (not (null cell)))))

(defun receive-message-no-hang (mailbox)
  "Try to receive one message without waiting."
  (receive-message mailbox :timeout 0))

(let ((package (or (find-package "SB-CONCURRENCY") (make-package "SB-CONCURRENCY" :use nil)))
      (symbols '(mailbox mailboxp make-mailbox mailbox-name mailbox-count mailbox-empty-p
                 list-mailbox-messages send-message receive-message receive-message-no-hang
                 receive-pending-messages)))
  (import symbols package)
  (export symbols package))

(provide :sb-concurrency)
