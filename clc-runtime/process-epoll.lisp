;;; -*- mode: lisp; -*-
;;;; Foreign programs: epoll and eventfd (D87).
;;;; Part of the foreign-program runtime begun in processes.lisp.

(in-package "DJOS-SYSTEM")

;;; epoll and eventfd (D87): enough for the Go runtime's poller, which its timers sleep in

(defun wake-process (process)
  "Notify every task in PROCESS to recheck its wait condition."
  (dolist (task (process/tasks process)) (wake-task task)))

(defun current-block ()
  "Return the kernel thread block address recorded for the running Lisp thread."
  (thread/block (current-thread)))

(defun eventfd-read (process descriptor address count)
  "Take the counter, or one in semaphore mode, and write it at ADDRESS.  An empty counter blocks or
gives -EAGAIN for a nonblocking descriptor."
  (if (< count 8)
      (- +einval+)
      (let ((block (current-block)))
        (do () (nil)
          (let ((taken nil))
            (call-with-mutex (process/lock process)
                             (lambda ()
                               (let ((n (file-descriptor/count descriptor)))
                                 (when (> n 0)
                                   (setq taken (if (file-descriptor/semaphore descriptor) 1 n))
                                   (setf (file-descriptor/count descriptor) (- n taken))))))
            (cond (taken
                   (let ((b (make-array 8 :element-type '(unsigned-byte 8))))
                     (put-u64 b 0 taken)
                     (wake-process process)
                     (return (if (user-write (process/space process) address b) 8 (- +efault+)))))
                  ((file-descriptor/nonblock descriptor) (return (- +eagain+)))
                  ((eq (task-wait block nil (lambda () (> (file-descriptor/count descriptor) 0))) :interrupted)
                   (return (- +eintr+)))))))))

(defun eventfd-write (process descriptor bytes)
  "Add the first unsigned 64-bit word of BYTES to the counter and wake PROCESS's tasks.  Return 8
or -EINVAL for short input or an all-ones word."
  (if (< (length bytes) 8)
      (- +einval+)
      (let ((value (u64 bytes 0)))
        (if (= value #xFFFFFFFFFFFFFFFF)
            (- +einval+)
            (progn (call-with-mutex (process/lock process)
                                    (lambda ()
                                      (incf (file-descriptor/count descriptor) value)
                                      (incf (file-descriptor/puts descriptor))))
                   (wake-process process)
                   8)))))

(defun sys-epoll-ctl (process epfd op fd event)
  "Add, modify or delete FD in EPFD's interest list, reading the event mask and user data from
EVENT for additions and changes.  Return zero or a negative errno."
  (let ((epoll (process-fd process epfd)) (target (process-fd process fd)))
    (cond ((or (null epoll) (null target)) (- +ebadf+))
          ((not (eq (file-descriptor/kind epoll) :epoll)) (- +einval+))
          (t (let ((entry (assoc fd (file-descriptor/interest epoll)))
                   (b (and (/= op +epoll-ctl-del+) (user-read (process/space process) event 12))))
               (cond ((and (/= op +epoll-ctl-del+) (null b)) (- +efault+))
                     ((= op +epoll-ctl-add+) (if entry
                                                  (- +eexist+)
                                                  (progn (setf (file-descriptor/interest epoll)
                                                               (cons (list fd (little-endian-u32 b 0) (u64 b 4) 0) (file-descriptor/interest epoll))) 0)))
                     ((null entry) (- +enoent+))
                     ((= op +epoll-ctl-del+) (setf (file-descriptor/interest epoll) (remove entry (file-descriptor/interest epoll))) 0)
                     ((= op +epoll-ctl-mod+) (setf (second entry) (little-endian-u32 b 0) (third entry) (u64 b 4) (fourth entry) 0) 0)
                     (t (- +einval+))))))))

(defun fd-arrivals (descriptor)
  "A count that changes whenever something arrives that DESCRIPTOR waits for: data, or room in a pipe."
  (case (file-descriptor/kind descriptor)
    (:pipe-read (pipe/puts (file-descriptor/pipe descriptor)))
    (:pipe-write (pipe/takes (file-descriptor/pipe descriptor)))
    (:console (let ((terminal (file-descriptor/terminal descriptor))) (if terminal (tty/puts terminal) 0)))
    (t (file-descriptor/puts descriptor))))

(defun epoll-ready (process epoll)
  "The ready events of EPOLL's interest list: (events data) each, ready as POLL sees it (FD-POLL-STATE).  An
edge-triggered entry reports what became ready or arrived since it was last looked at."
  (let ((ready '()))
    (dolist (entry (file-descriptor/interest epoll) (nreverse ready))
      (destructuring-bind (fd events data last) entry
        (let* ((d (process-fd process fd))
               ;; counted before the state is read: what arrives in between is reported again, not lost
               (arrivals (if d (fd-arrivals d) 0))
               (state (if d (fd-poll-state d) 0))
               (mask (logand state (logior events +epoll-always+))))
          (if (logbitp 31 events)                            ; EPOLLET
              (let ((mark (+ mask (* 64 arrivals)))) ; MASK is below 64
                (when (and (/= mask 0) (/= mark last)) (push (list mask data) ready))
                (setf (fourth entry) mark))
              (when (/= mask 0) (push (list mask data) ready))))))))

(defun sys-epoll-wait (task block epfd address count timeout)
  "epoll_wait and its kin; TIMEOUT in milliseconds, NIL for none."
  (let* ((process (process-task/process task)) (epoll (process-fd process epfd)))
    (cond ((or (null epoll) (not (eq (file-descriptor/kind epoll) :epoll))) (- +ebadf+))
          ((<= count 0) (- +einval+))
          (t (let ((ready nil))
               (flet ((look () (setq ready (call-with-mutex (process/lock process)
                                                            (lambda () (epoll-ready process epoll))))))
                 (unless (or (look) (eql timeout 0))
                   (when (eq (task-wait block (and timeout (deadline-after (* timeout 1000000))) #'look)
                             :interrupted)
                     (return-from sys-epoll-wait (- +eintr+)))))
               (let* ((ready (subseq ready 0 (min count (length ready))))
                      (b (make-array (* 12 (length ready)) :element-type '(unsigned-byte 8))))
                 (let ((i 0))
                   (dolist (entry ready)
                     (put-u32 b (* 12 i) (first entry))           ; events
                     (put-u64 b (+ (* 12 i) 4) (second entry))    ; data
                     (incf i)))
                 (if (or (null ready) (user-write (process/space process) address b))
                     (length ready)
                     (- +efault+))))))))

(defun syscall-install ()
  "Register %SYSCALL in the kernel's static root for dispatch from ring 3."
  (%static-set #.(djos-constants:static-root :syscall) #'%syscall))

(syscall-install)
(push 'syscall-install *init-hooks*)
