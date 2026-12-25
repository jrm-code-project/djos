;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;;; I/O completion ports (D78): completed work goes to a port, and worker threads take it from
;;;; there, in the manner of Windows NT's completion ports (KQUEUE).  A port keeps
;;;; - a FIFO queue of completion packets, taken in the order they arrived;
;;;; - a LIFO stack of waiting workers: the worker that waited last is woken first, because its
;;;;   cache is the warmest;
;;;; - a concurrency ceiling: the number of workers it counts as running.  A worker counts from the
;;;;   moment it receives a packet until it next asks the port for one, or leaves it.  A packet
;;;;   goes to a worker only while the count is below the ceiling.
;;;;
;;;; A waiting worker blocks in the kernel (%WAIT-WORD, D47) on a 32-bit wake word of its own in
;;;; DMA memory.  The poster gives the worker its packet under the port's lock, then changes the
;;;; word, so the worker wakes with the packet already in hand.
;;;;
;;;; Four changes from the usual pseudocode, each closing a race or a leak:
;;;; - GET-COMPLETION lowers the running count only for a thread the port counts.  The pseudocode
;;;;   lowers it on every call, so a worker's first call drives the count below zero.
;;;; - A worker whose wait times out checks for a packet first, under the lock.  The poster may
;;;;   have handed it one between the timeout and the lock, and that packet would otherwise be lost.
;;;; - A worker that finds packets queued takes one only below the ceiling; otherwise it waits like
;;;;   any other.  The pseudocode takes one regardless and exceeds the ceiling.
;;;; - When a slot frees without a post (a worker leaves the port, or its thread ends), queued
;;;;   packets go to waiting workers then, not at the next post.
;;;;
;;;; Requests (the IRP's part): ISSUE-IO runs an operation on the port's I/O thread and returns at
;;;; once with an IO-STATUS whose state is :PENDING.  When the operation returns, COMPLETE-IO sets
;;;; the result and posts the packet.  DJOS has no driver stack: drivers are Lisp functions that
;;;; block their thread on device interrupts.  So "asynchronous" means the caller does not wait;
;;;; the I/O thread does.  Buffers need no MDL: device transfers already go through DMA memory
;;;; outside the heap.  A packet's context may be a function, the continuation of the operation.
;;;; RUN-COMPLETION-WORKER calls it with the packet, so the work resumes on the worker with no
;;;; further hand-off.
;;;;
;;;; Containment (D79): an operation's error, any SERIOUS-CONDITION, ends its request with :ERROR.
;;;; A trap that ends the I/O thread itself (an exception in compiled code, a stack overflow) fails
;;;; the running request with a DRIVER-FAILURE, and a new I/O thread takes the requests after it.
;;;; Threads notice when they next use the port; waiters look every 10 ms.

;;; Wake words: 32-bit words in DMA pages, each lent to one waiter at a time.  Pages are never
;;; returned to the DMA pool; their words are reused.

(defvar *wake-words* '() "Free wake words: addresses of 32-bit words in DMA memory.")
(defvar *wake-words-lock* (make-mutex :name "wake words")
  "Mutex protecting the shared free list of DMA wake words.")

(defun take-wake-word ()
  "Borrow a wake word address, allocating a page of words if the free list is empty."
  (call-with-masked-mutex *wake-words-lock*
    (lambda ()
      (unless *wake-words*
        (let ((page (%dma-allocate 4096)))
          (when (eql page 0) (error "No DMA memory left for a completion port's wake words"))
          (do ((offset 4092 (- offset 4))) ((< offset 0)) (push (+ page offset) *wake-words*))))
      (pop *wake-words*))))

(defun give-wake-word (word)
  "Return the wake word at WORD to the free list for another waiter."
  (call-with-masked-mutex *wake-words-lock* (lambda () (push word *wake-words*))))

;;; Ports, packets and waiters

(defstruct (completion-port (:conc-name completion-port/) (:predicate completion-port?)
                            (:constructor build-completion-port (name concurrency)) (:copier nil))
  "Queue of completion packets and waiting workers with a limit on concurrently running workers."
  (name nil :read-only t)
  (concurrency 1 :read-only t)                       ; the most workers counted as running
  (running '())                         ; the threads counted as running
  (lock (make-mutex :name "completion port") :read-only t)
  (head '())                            ; the queued packets, oldest first...
  (tail '())                            ; ...and the last cons of HEAD, for appending
  (waiters '())                         ; waiting workers, the latest first
  (io-thread nil)                       ; the thread ISSUE-IO runs operations on, once made
  (io-requests '())                     ; operations for it, oldest first
  (io-tail nil)                         ; last cons of IO-REQUESTS under IO-LOCK
  (io-lock (make-mutex :name "completion port requests") :read-only t)
  (io-word 0)                           ; the I/O thread's wake word, once made
  (io-current nil))                     ; the request the I/O thread is running

(defmethod print-object ((port completion-port) stream)
  "Report the port name, worker utilization and queued and waiting counts."
  (print-unreadable-object (port stream :type t :identity t)
    (format stream "~S ~D/~D running, ~D queued, ~D waiting" (completion-port/name port)
            (length (completion-port/running port)) (completion-port/concurrency port)
            (length (completion-port/head port)) (length (completion-port/waiters port)))))

(defstruct (completion (:conc-name completion/) (:predicate completion?)
                       (:constructor make-completion (key bytes context status)) (:copier nil))
  "Packet identifying a completed operation by key and context, with transferred byte count and status."
  (key nil :read-only t)                                   ; the completion key: which file or object it is about
  (bytes nil :read-only t)                                 ; how many bytes the operation transferred
  (context nil :read-only t)                               ; the caller's context: often a continuation
  (status nil :read-only t))                               ; the IO-STATUS, when the packet completes a request

(defstruct (waiter (:conc-name waiter/)
                   (:predicate waiter?) (:constructor make-waiter (thread word)) (:copier nil))
  "Thread waiting on a completion port and the word used to wake it."
  (thread nil :read-only t)
  (word nil :read-only t)                                  ; its wake word
  (packet nil))                         ; set, under the port's lock, by the poster that wakes it

(defun make-completion-port (&key name (concurrency 1))
  "A completion port that counts at most CONCURRENCY workers as running at once."
  (unless (and (integerp concurrency) (plusp concurrency))
    (error 'type-error :datum concurrency :expected-type '(integer 1)))
  (build-completion-port name concurrency))

(defun %port-enqueue (port packet)
  "Append PACKET to the FIFO while holding PORT's lock, without waking a worker."
  (let ((cell (list packet)))
    (if (completion-port/head port)
        (setf (cdr (completion-port/tail port)) cell)
        (setf (completion-port/head port) cell))
    (setf (completion-port/tail port) cell)))

(defun %port-forget-dead (port)
  "Reclaim running slots on PORT from threads that have finished."
  ;; a thread that ended while counted no longer runs: free its slot
  (setf (completion-port/running port)
        (delete-if (lambda (thread) (and (not (eq thread (current-thread))) (thread-done? thread)))
                   (completion-port/running port))))

(defun %port-dispatch (port)
  "Under PORT's lock, wake the newest waiters with the oldest packets up to the concurrency limit."
  ;; under the lock: gives queued packets, oldest first, to waiting workers, latest first, while
  ;; the running count is below the ceiling
  (do ()
      ((not (and (completion-port/head port) (completion-port/waiters port)
                 (progn (when (>= (length (completion-port/running port)) (completion-port/concurrency port))
                          (%port-forget-dead port))
                        (< (length (completion-port/running port)) (completion-port/concurrency port))))))
    (let ((waiter (first (completion-port/waiters port)))
          (packet (first (completion-port/head port))))
      (setf (completion-port/waiters port) (rest (completion-port/waiters port))
            (completion-port/head port) (rest (completion-port/head port)))
      (setf (completion-port/running port) (cons (waiter/thread waiter) (completion-port/running port)))
      (setf (waiter/packet waiter) packet)
      (let ((word (waiter/word waiter)))
        (%mem-set32 word (logand (1+ (%mem-ref32 word)) #xFFFFFFFF))))))

(defun post-completion (port key &key (bytes 0) context status)
  "Queues a completion packet on PORT, or hands it at once to the worker that waited last if the
port's running count allows.  Returns the packet."
  (let ((packet (make-completion key bytes context status)))
    (call-with-masked-mutex (completion-port/lock port)
      (lambda ()
        (%port-enqueue port packet)
        (%port-dispatch port)))
    packet))

(defun wait-for-packet (port waiter deadline)
  "Wait for WAITER's packet or an internal real time DEADLINE (NIL for none), checking for I/O
thread failure periodically."
  ;; blocks until a poster sets the waiter's packet or DEADLINE (internal real time; NIL: none)
  ;; passes.  %WAIT-WORD may return early, so the loop checks again.
  (let ((word (waiter/word waiter)))
    (do () (nil)
      (let ((seen (%mem-ref32 word)))
        (when (waiter/packet waiter) (return))
        (check-io-thread port)
        (let ((ticks (if deadline
                         (let ((left (- deadline (get-internal-real-time))))
                           (when (<= left 0) (return))
                           (max 1 (min 10 (ceiling (* left 1000) internal-time-units-per-second))))
                         10)))
          (%wait-word word seen ticks))))))

(defun %port-stop-running (port thread)
  "Under PORT's lock, count THREAD no longer as running."
  (setf (completion-port/running port) (delete thread (completion-port/running port))))

(defun %port-take (port)
  "Under PORT's lock, end the running thread's work on its last packet and take the oldest one queued, if the
concurrency limit allows.  Return it or NIL."
  (let ((me (current-thread)))
    (%port-stop-running port me)
    (when (>= (length (completion-port/running port)) (completion-port/concurrency port))
      (%port-forget-dead port))
    (prog1 (when (and (completion-port/head port)
                      (< (length (completion-port/running port)) (completion-port/concurrency port)))
             (push me (completion-port/running port))
             (pop (completion-port/head port)))
      ;; the slot this thread gave up may let a waiter take one
      (%port-dispatch port))))

(defun %port-forget-waiter (port waiter finished?)
  "Under PORT's lock, end WAITER's wait.  Unless FINISHED?, its thread was thrown out of the wait: a packet a
poster handed it meanwhile goes back to the head of the queue, and its slot to another worker."
  (setf (completion-port/waiters port) (delete waiter (completion-port/waiters port)))
  (let ((packet (waiter/packet waiter)))
    (when (and packet (not finished?))
      (%port-stop-running port (waiter/thread waiter))
      (unless (completion-port/head port) (setf (completion-port/tail port) nil))
      (push packet (completion-port/head port))
      (unless (completion-port/tail port) (setf (completion-port/tail port) (completion-port/head port)))
      (%port-dispatch port))))

(defun %port-await (port deadline)
  "Wait on PORT until a packet comes, returning it, or DEADLINE passes, returning NIL."
  ;; the wake word first: making one can fail, and nothing is held here
  (let ((waiter (make-waiter (current-thread) (take-wake-word)))
        (lock (completion-port/lock port))
        (finished? nil))
    (unwind-protect
         (progn
           ;; a packet posted since %PORT-TAKE looked is this thread's at once
           (call-with-masked-mutex lock
             (lambda ()
               (push waiter (completion-port/waiters port))
               (%port-dispatch port)))
           (wait-for-packet port waiter deadline)
           (setq finished? t))
      ;; a poster may have handed over a packet between a timeout and here: it still counts
      (call-with-masked-mutex lock (lambda () (%port-forget-waiter port waiter finished?)))
      (give-wake-word (waiter/word waiter)))
    (waiter/packet waiter)))

(defun get-completion (port &key timeout)
  "Takes the oldest completion packet from PORT.  If none is queued, or the port already counts as
many running workers as its concurrency allows, the thread waits, blocked.  TIMEOUT is in seconds
(NIL: wait as long as it takes; 0: do not wait).  Returns the packet, or NIL on timeout.  From the
packet until its next call, the thread counts as one of the port's running workers.  A thread thrown
out of the wait takes nothing: a packet it had been given goes to another worker (D209)."
  (let ((deadline (when timeout
                    (+ (get-internal-real-time) (ceiling (* timeout internal-time-units-per-second))))))
    (check-io-thread port)
    (or (call-with-masked-mutex (completion-port/lock port) (lambda () (%port-take port)))
        (if (and timeout (<= timeout 0)) nil (%port-await port deadline)))))

(defun leave-completion-port (port)
  "The running thread stops counting as one of PORT's workers; its slot may go to a waiting one."
  (call-with-masked-mutex (completion-port/lock port)
    (lambda ()
      (setf (completion-port/running port) (delete (current-thread) (completion-port/running port)))
      (%port-dispatch port)))
  nil)

(defun completion-port-running-count (port)
  "Return the number of threads currently counted against PORT's concurrency limit."
  (length (completion-port/running port)))
(defun completion-port-queued-count (port)
  "Count completion packets on PORT not yet assigned to a worker."
  (length (completion-port/head port)))
(defun completion-port-waiting-count (port)
  "Count workers on PORT's wait stack, excluding those already handed a packet."
  (length (completion-port/waiters port)))

;;; Requests

(defstruct (io-status (:conc-name io-status/)
                      (:predicate io-status?) (:constructor make-io-status ()) (:copier nil))
  "Shared request state, initially :PENDING, recording the final byte count or error."
  (state :pending)                      ; :PENDING, then :SUCCESS or :ERROR
  (information 0)                       ; the bytes transferred
  (values '()))                         ; the operation's values, or the error that ended it

(defun complete-io (port key status &key (bytes 0) context values (state :success))
  "Ends a request: sets STATUS's result, then posts the packet to PORT (when there is one)."
  (setf (io-status/values status) values
        (io-status/information status) bytes
        (io-status/state status) state)
  (when port (post-completion port key :bytes bytes :context context :status status))
  status)

(define-condition driver-failure (error)
  ((port :initarg :port :reader driver-failure-port)
   (key :initarg :key :reader driver-failure-key)
   (reason :initarg :reason :reader driver-failure-reason))
  (:report (lambda (condition stream)
             (format stream "The I/O operation ~S of ~S did not finish: ~A" (driver-failure-key condition)
                     (driver-failure-port condition) (driver-failure-reason condition))))
  (:documentation "The status of a request whose I/O thread ended while running it (D79).")
  (:documentation "An I/O operation failed to finish; the port, request key and reason identify the failure."))

(defun io-thread-loop (port)
  "Run PORT's requests in order until :STOP, posting results or serious conditions as completions."
  (let ((word (completion-port/io-word port))
        (lock (completion-port/io-lock port)))
    (do () (nil)
      (let* ((seen (%mem-ref32 word))
             (request (call-with-masked-mutex lock
                        (lambda ()
                          (let ((requests (completion-port/io-requests port)))
                            (unless (rest requests) (setf (completion-port/io-tail port) nil))
                            (setf (completion-port/io-requests port) (rest requests)
                                  (completion-port/io-current port) (first requests)))))))
        (cond
          ((null request) (%wait-word word seen 10))
          ((eq request :stop)
           (call-with-masked-mutex lock (lambda () (setf (completion-port/io-current port) nil)))
           (return nil))
          (t
            (destructuring-bind (key operation context status) request
              (handler-case
                  (let* ((results (multiple-value-list (funcall operation)))
                         (bytes (if (integerp (first results)) (first results) 0)))
                    (complete-io port key status :bytes bytes :context context :values results))
                (serious-condition (condition)
                  (complete-io port key status :context context :values (list condition) :state :error))))
            (call-with-masked-mutex lock (lambda () (setf (completion-port/io-current port) nil)))))))))

(defun start-io-thread (port)
  "Start and record PORT's request thread.  The caller holds the I/O lock."
  ;; under the I/O lock
  (setf (completion-port/io-thread port)
        (make-thread (lambda () (io-thread-loop port))
                     :name (format nil "I/O for ~A" (or (completion-port/name port) "a completion port")))))

(defun check-io-thread (port)
  "If PORT's I/O thread died, fail its pending operation and restart processing if requests remain."
  ;; D79: if the I/O thread has ended without being stopped (a trap ended it), the request it was
  ;; running fails with a DRIVER-FAILURE, and a new thread runs the requests issued after it
  (let ((thread (completion-port/io-thread port)))
    (when (and thread (thread-done? thread))
      (let ((failed nil))
        (call-with-masked-mutex (completion-port/io-lock port)
          (lambda ()
            (when (eq (completion-port/io-thread port) thread)
              (setf failed (completion-port/io-current port)
                    (completion-port/io-current port) nil
                    (completion-port/io-thread port) nil))))
        ;; the failure is posted first, so that packets keep the order of their requests
        (when (consp failed)
          (destructuring-bind (key operation context status) failed
            (declare (ignore operation))
            (when (eq (io-status/state status) :pending)
              (complete-io port key status :context context :state :error
                           :values (list (make-condition 'driver-failure :port port :key key
                                                         :reason (or (thread/failure thread) "its thread ended")))))))
        (call-with-masked-mutex (completion-port/io-lock port)
          (lambda ()
            (when (and (null (completion-port/io-thread port)) (completion-port/io-requests port))
              (start-io-thread port))))))))

(defun io-request (port request)
  "Queue REQUEST on PORT and wake its I/O thread, creating the thread and wake word as needed."
  ;; appends REQUEST to the I/O thread's requests, making the thread first if needed
  (check-io-thread port)
  (call-with-masked-mutex (completion-port/io-lock port)
    (lambda ()
      ;; the wake word first: making one can fail, and then nothing is queued
      (when (eql (completion-port/io-word port) 0)
        (setf (completion-port/io-word port) (take-wake-word)))
      (let ((cell (list request)))
        (if (completion-port/io-tail port)
            (setf (cdr (completion-port/io-tail port)) cell)
            (setf (completion-port/io-requests port) cell))
        (setf (completion-port/io-tail port) cell))
      (unless (completion-port/io-thread port) (start-io-thread port))
      (let ((word (completion-port/io-word port)))
        (%mem-set32 word (logand (1+ (%mem-ref32 word)) #xFFFFFFFF))))))

(defun close-completion-port (port)
  "Stops PORT's I/O thread, once the operations issued before have run, and waits for it.  Packets
still queued stay queued."
  (let ((thread (completion-port/io-thread port)))
    (when thread
      (io-request port :stop)
      (join-thread thread :default nil)
      (call-with-masked-mutex (completion-port/io-lock port)
        (lambda () (setf (completion-port/io-thread port) nil)))))
  nil)

(defun issue-io (port key operation &key context)
  "Starts OPERATION, a function of no arguments that performs an I/O operation, on PORT's I/O
thread, and returns at once with its IO-STATUS (state :PENDING).  When OPERATION returns, its values
go to the status (the first, if an integer, is the bytes transferred) and a packet with KEY, CONTEXT
and the status is posted to PORT; if it signals an error, the status's state is :ERROR and its
values the condition.  Operations run in the order they were issued."
  (let ((status (make-io-status)))
    (io-request port (list key operation context status))
    status))

;;; Workers

(defun run-completion-worker (port &key (until (constantly nil)))
  "A worker's loop: takes packets from PORT and, for each whose context is a function, calls it with
the packet (the continuation of the operation).  Returns when UNTIL, called with each packet, is
true; the thread then leaves the port."
  (do () (nil)
    (let ((packet (get-completion port)))
      (when (functionp (completion/context packet))
        (funcall (completion/context packet) packet))
      (when (funcall until packet)
        (leave-completion-port port)
        (return packet)))))

(import '(completion-port make-completion-port post-completion get-completion leave-completion-port
          completion-port-running-count completion-port-queued-count completion-port-waiting-count
          completion completion/key completion/bytes completion/context completion/status
          io-status io-status/state io-status/information io-status/values
          complete-io issue-io close-completion-port run-completion-worker
          driver-failure driver-failure-key driver-failure-reason)
        "COMMON-LISP-USER")
