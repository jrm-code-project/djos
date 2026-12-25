;;; -*- mode: lisp; -*-
;;;; win32-async.lisp -- asynchronous I/O of Win32 programs (D152): completion ports, overlapped operations on
;;;; sockets, files and pipes, AcceptEx and its kind, the AFD poll of tokio and libuv, named pipes, the thread
;;;; pool (work, timers, waits, I/O), timer queues and registered waits.  Part of the Win32 runtime begun in
;;;; win32.lisp.
;;;;
;;;; A program's operations under way, its alarms and its registered waits are its W-SERVICE's, which a Lisp
;;;; thread of the program's serves holding the program's lock: it tries the operations again whenever W-NOTIFY
;;;; says something changed (a socket, a pipe), and at their deadlines.  An operation is finished the way
;;;; Windows finishes one: the status block written, the event signalled, a packet to the completion port or a
;;;; completion routine queued to the thread.  The thread pool's callbacks run on pool threads, ring-3 threads of
;;;; the program that wait in DjosPoolWorker for work.  *W-PUMP* handles the network for every program while one of
;;;; their sockets is on it, and tells the waiters after each frame.

(in-package "DJOS-SYSTEM")

;;; ---- statuses: an operation's result is an NTSTATUS, which a call turns into its own kind of error

(defparameter +w-statuses+
  '((0 0 0) (#x103 997 997) (#xC0000120 995 995) (#xC000020D 64 10054) (#xC0000236 1225 10061) (#xC00000B5 121 10060)
    (#x80000005 234 10040) (#xC0000011 38 10101) (#xC000014B 109 10058) (#xC000023C 1231 10051) (#xC000023D 1232 10065)
    (#xC0000140 2250 10057) (#xC0000241 1236 10053) (#xC000000D 87 10022) (#xC0000005 998 10014) (#xC00000B0 233 10058)
    (#xC0000207 1214 10049) (#xC0000008 6 10038) (#xC0000023 122 10055) (#xC00000BB 50 10045) (#xC0000034 2 2)
    (#xC0000022 5 10013) (#xC000020C 64 10058) (#xC00000AE 231 231) (#xC0000033 123 123) (#xC0000035 183 10048)
    (#xC00000AB 535 535) (#xC0000128 6 10038) (#xC0000017 8 10055) (#xC0000001 31 10022))
  "(NTSTATUS win32-error winsock-error) of the statuses operations end with.")

(defun w-status-error (status)
  "The Windows error of the NTSTATUS STATUS."
  (or (second (assoc status +w-statuses+)) 317))
(defun w-status-wsa (status)
  "The Winsock error of the NTSTATUS STATUS."
  (or (third (assoc status +w-statuses+)) 10022))
(defun w-wsa-status (code)
  "An NTSTATUS for the Winsock error CODE."
  (or (first (find code +w-statuses+ :key #'third)) #xC0000001))
(defun w-error-status (code)
  "An NTSTATUS for the Windows error CODE."
  (or (first (find code +w-statuses+ :key #'second)) #xC0000001))

;;; ---- completion ports

(defstruct (w-port (:conc-name w-port/) (:predicate w-port?) (:constructor make-w-port ()) (:copier nil))
  "An I/O completion port: packets in the order they came, and whether its last handle has closed."
  (packets '())                         ; (key overlapped status bytes), oldest first
  (refs 0)
  (closed nil))

(defun w-port-drop (port)
  "A handle of PORT has closed; with the last, its waiters hear of it."
  (when (<= (decf (w-port/refs port)) 0) (setf (w-port/closed port) t) (w-notify port)))

(defun w-post-packet (port key overlapped status bytes)
  "Queue a packet to PORT."
  (unless (w-port/closed port)
    (setf (w-port/packets port) (nconc (w-port/packets port) (list (list key overlapped status bytes))))
    (w-notify port)))

(defun w-completion-target (object)
  "Where OBJECT's operations are told of: (port key), a W-WORK for the thread pool, or NIL."
  (cond ((w-socket? object) (w-socket/completion object))
        ((w-file? object) (w-file/completion object))))
(defun w-completion-modes (object)
  "SetFileCompletionNotificationModes' flags for OBJECT."
  (cond ((w-socket? object) (w-socket/modes object))
        ((w-file? object) (w-file/modes object))
        (t 0)))

(define-win32 w-create-port ("kernel32.dll" "CreateIoCompletionPort") (handle port key nil)
  "Make a completion port, or tell one of a file's or a socket's operations under KEY: the port's handle."
  (let ((object (and (not (w-invalid-handle? handle)) (w-handle-object handle))))
    (cond ((w-invalid-handle? handle) (w-add-handle (make-w-port)))
          ((null object) (w-fail 6))
          ((not (w-port? (w-handle-object port))) (w-fail 87))
          ((w-completion-target object) (w-fail 87))
          (t (w-set-completion-target object (list (w-handle-object port) key)) port))))

(defun w-set-completion-target (object target)
  "Tell TARGET of OBJECT's operations."
  (cond ((w-socket? object) (setf (w-socket/completion object) target))
        ((w-file? object) (setf (w-file/completion object) target))))

(define-win32 w-completion-modes-set ("kernel32.dll" "SetFileCompletionNotificationModes") (handle (flags :uint))
  "Skip the packet, or the event, of an operation that finishes at once (1, 2)."
  (let ((object (w-handle-object handle)))
    (cond ((w-socket? object) (setf (w-socket/modes object) flags) 1)
          ((w-file? object) (setf (w-file/modes object) flags) 1)
          (t (w-fail 6)))))

(defun w-take-packets (port count)
  "Up to COUNT of PORT's packets, oldest first."
  (let ((packets (w-port/packets port)))
    (setf (w-port/packets port) (nthcdr count packets))
    (subseq packets 0 (min count (length packets)))))

(defun w-wait-packets (port count limit)
  "Wait for PORT's packets, LIMIT milliseconds at most, and take up to COUNT: :DONE, :TIMEOUT, :APC, :CLOSED or
:INTERRUPTED, and the packets.  The wait's test takes them itself: W-WAIT-UNTIL lets the program's lock go
between its test and its return, and another thread could take what the test only saw (D209)."
  (let* ((packets '())
         (how (w-wait-until (lambda () (or (setq packets (w-take-packets port count)) (w-port/closed port)))
                            (w-milliseconds limit) port)))
    (values (if (and (eq how :done) (null packets)) :closed how) packets)))

(defun w-port-wait-error (how)
  "The error of a wait for packets that gave none."
  (case how (:timeout 258) (:apc 192) (:closed 735) (t 995)))

(define-win32 w-get-packet ("kernel32.dll" "GetQueuedCompletionStatus") (handle bytes key overlapped (limit :uint))
  "Take a packet: TRUE for an operation that succeeded; FALSE with its error for one that failed, or with *OVERLAPPED
zero when none came."
  (let ((port (w-handle-object handle)))
    (cond ((not (w-port? port)) (w-fail 6))
          (t (multiple-value-bind (how packets) (w-wait-packets port 1 limit)
               (cond ((not (eq how :done)) (w-put-u64 overlapped 0) (w-fail (w-port-wait-error how)))
                     (t (destructuring-bind (k ov status n) (first packets)
                          (w-put-u64 key k) (w-put-u64 overlapped ov) (w-put-u32 bytes n)
                          (if (logbitp 31 status) (w-fail (w-status-error status)) 1)))))))))

(define-win32 w-get-packets ("kernel32.dll" "GetQueuedCompletionStatusEx") (handle entries (count :uint) removed (limit :uint) (alertable :int))
  "Take up to COUNT packets as OVERLAPPED_ENTRYs: key, overlapped, its status and bytes."
  (let ((port (w-handle-object handle)))
    (if (not (w-port? port))
        (w-fail 6)
        (w-alertably (/= alertable 0)
                     (lambda ()
                       (multiple-value-bind (how packets) (w-wait-packets port (max 1 count) limit)
                         (cond ((not (eq how :done)) (w-put-u32 removed 0) (w-fail (w-port-wait-error how)))
                               (t (for-each-from entries 32 packets
                                    (lambda (at entry)
                                      (destructuring-bind (k ov status n) entry
                                        (w-put-u64 at k)
                                        (w-put-u64 (+ at 8) ov)
                                        (w-put-u64 (+ at 16) status)
                                        (w-put-u64 (+ at 24) n))))
                                  (w-put-u32 removed (length packets))
                                  1))))))))

(define-win32 w-post-status ("kernel32.dll" "PostQueuedCompletionStatus") (handle (bytes :uint) key overlapped) "Queue a packet."
  (let ((port (w-handle-object handle)))
    (cond ((not (w-port? port)) (w-fail 6)) (t (w-post-packet port key overlapped 0 bytes) 1))))

;;; ---- operations

(defstruct (w-operation (:conc-name w-operation/) (:constructor make-w-operation (object direction overlapped block try)) (:copier nil))
  "An operation under way: what it is on, its OVERLAPPED (the packet's pointer) and its status block, and TRY, called
holding the program's lock, which finishes it: NIL while it cannot, else its status, its bytes and an action that
writes the program's memory once it has finished."
  (object nil :read-only t)
  (direction nil :read-only t)          ; :IN, :OUT or :OTHER: operations of one direction finish in order
  (overlapped 0 :read-only t) (block 0 :read-only t)
  (try nil :read-only t)
  (event nil) (routine 0) (thread nil) (target nil) (context 0)
  (deadline nil)                        ; when it ends with STATUS_TIMEOUT, or NIL
  (cancelled nil))

(defstruct (w-service (:conc-name w-service/) (:constructor make-w-service ()) (:copier nil))
  "What a program's service thread looks after."
  (wake (make-waitqueue :name "win32 service") :read-only t)
  (operations '())                      ; W-OPERATIONs in the order they began
  (alarms '())                          ; (due period action key) of timers whose time is kept here
  (waits '())                           ; registered waits: W-WORKs
  (pool (make-w-pool) :read-only t)
  (thread nil) (poked nil) (closed nil))

(defvar *w-services* '() "(service . win32) of every program with a service thread.")
(defvar *w-services-lock* (make-mutex :name "win32 services") "Over *W-SERVICES*.")

(defun w-service ()
  "The running program's W-SERVICE, made with its thread the first time."
  (let ((w *w*))
    (or (win32/service w)
        (let ((service (make-w-service)) (process *w-process*))
          (setf (win32/service w) service)
          (call-with-mutex *w-services-lock* (lambda () (push (cons service w) *w-services*)))
          (setf (w-service/thread service) (make-thread (lambda () (w-serve w process service)) :name "win32 service"))
          service))))

(defun w-poke-services (key)
  "Tell the service threads that wait for something that KEY may have changed."
  (dolist (entry *w-services*)
    (let ((service (car entry)))
      (when (or (w-service/waits service) (and (w-service/operations service) (or (eq key :sockets) (not (consp key)))))
        (setf (w-service/poked service) t)
        (condition-notify (w-service/wake service))))))

(defun w-poke (service)
  "Have SERVICE look again at once."
  (setf (w-service/poked service) t)
  (condition-notify (w-service/wake service)))

(defun w-stop-service (w)
  "The program W has ended: its service thread stops before its memory goes."
  (let ((service (win32/service w)))
    (when service
      (setf (w-service/closed service) t)
      (condition-notify (w-service/wake service))
      ;; once the lock is had, the thread touches the program no more
      (call-with-w-lock w (lambda () nil))
      (call-with-mutex *w-services-lock* (lambda () (setq *w-services* (remove service *w-services* :key #'car)))))))

(defun w-serve (w process service)
  "The service thread of the program W: holding its lock, finish what can be finished, then wait for a change or
the next deadline."
  (let ((*w* w) (*w-process* process) (*w-thread* nil) (*w-frame* nil) (*demand-process* process) (*w-keep-lock* t))
    (call-with-mutex
     (win32/lock w)
     (lambda ()
       (let next ()
         (unless (or (w-service/closed service) (process/exit-code process) (process/signal process))
           (setf (w-service/poked service) nil)
           (handler-case (w-service-round service)
             (error (c) (ignore-errors (format (process/error-output process) "~&DJOS: the Win32 service failed: ~A~%" c))))
           (unless (w-service/poked service)
             (condition-wait (w-service/wake service) (win32/lock w)
                             (+ (get-internal-real-time) (w-service-sleep service))))
           (next)))))))

(defun w-service-sleep (service)
  "Milliseconds the service may sleep: until its next deadline, at most 100; 10 while it watches objects or pipes."
  (let ((now (monotonic-ns))
        (deadlines (append (mapcar #'first (w-service/alarms service))
                           (remove nil (mapcar #'w-operation/deadline (w-service/operations service)))
                           (remove nil (mapcar #'w-work/deadline (w-service/waits service))))))
    (max 1 (min (if (or (w-service/waits service) (some (lambda (op) (w-file? (w-operation/object op))) (w-service/operations service))) 10 100)
                (if deadlines (ceiling (- (fold-left #'min (first deadlines) (rest deadlines)) now) 1000000) 100)))))

(defun w-service-round (service)
  "Finish the operations that can be, ring the alarms that are due and end the waits whose objects are signalled."
  (let ((blocked '()) (now (monotonic-ns)))
    (dolist (op (w-service/operations service))
      (let ((lane (cons (w-operation/object op) (w-operation/direction op))))
        (unless (and (not (eq (cdr lane) :other)) (member lane blocked :test #'equal))
          (unless (w-attempt op)
            (if (and (w-operation/deadline op) (>= now (w-operation/deadline op)))
                (w-finish op #x102 0 nil)
                (push lane blocked))))))
    (dolist (alarm (w-service/alarms service))
      (destructuring-bind (due period action key) alarm
        (declare (ignore key))
        (when (>= now due)
          (if (> period 0)
              (setf (first alarm) (max (+ due (* period 1000000)) (- now (* period 1000000))))
              (setf (w-service/alarms service) (remove alarm (w-service/alarms service))))
          (funcall action))))
    (dolist (work (w-service/waits service)) (w-check-wait work now))))

(defun w-attempt (op)
  "Try OP: true once it has finished."
  (multiple-value-bind (status bytes action)
      (if (w-operation/cancelled op)
          #xC0000120
          (handler-case (funcall (w-operation/try op))
            (w-fault () #xC0000005)))
    (when status (w-finish op status (or bytes 0) action) t)))

(defun w-finish (op status bytes action &optional at-once)
  "OP has finished with STATUS and BYTES: ACTION writes what it read, then the status block, the event, the port or
the pool, and the completion routine hear of it.  AT-ONCE when it finished in the call that began it."
  (let* ((service (win32/service *w*)) (object (w-operation/object op)) (modes (w-completion-modes object))
         (target (w-operation/target op)))
    (when service (setf (w-service/operations service) (remove op (w-service/operations service))))
    (when action (handler-case (funcall action) (w-fault () (setq status #xC0000005 bytes 0))))
    (let ((block (w-operation/block op)))
      (unless (= block 0)
        (w-put-u64 (+ block 8) bytes)
        (w-put-u64 block status)))
    (unless (and at-once (= status 0) (logtest modes 2))
      (when (w-operation/event op) (call-with-mutex *w-objects-lock* (lambda () (w-signal-event (w-operation/event op))))))
    (unless (and at-once (or (logbitp 31 status) (and (= status 0) (logtest modes 1))))
      (cond ((consp target) (w-post-packet (first target) (second target) (w-operation/context op) status bytes))
            ((w-work? target) (w-work-io-done target (w-operation/context op) status bytes))))
    (when (and (/= (w-operation/routine op) 0) (not (and at-once (logbitp 31 status))))
      (w-queue-apc (w-operation/thread op) (w-operation/routine op) (w-status-wsa status) bytes (w-operation/overlapped op) 0))
    (w-notify (w-operation/overlapped op))
    (w-notify :operations)))

(defun w-begin (object direction overlapped try &key (block overlapped) (context overlapped) (event :overlapped) (routine 0) deadline)
  "Begin an operation on OBJECT through the OVERLAPPED at its address: its status, #x103 (STATUS_PENDING) when it goes on
after the call.  EVENT is the event's handle, :OVERLAPPED for the OVERLAPPED's own; one with its low bit set sends
no packet."
  (let* ((event-handle (if (eq event :overlapped) (if (= overlapped 0) 0 (w-u64 (+ overlapped 24))) event))
         (target (and (not (logbitp 0 event-handle)) (w-completion-target object)))
         (op (make-w-operation object direction overlapped block try))
         (service (w-service)))
    (when (and (w-socket? object) (w-from-network? object)) (w-on-network object))
    (setf (w-operation/event op) (and (> event-handle 1) (w-object-of (logandc2 event-handle 1) :event))
          (w-operation/routine op) routine (w-operation/thread op) *w-thread* (w-operation/target op) target
          (w-operation/context op) context (w-operation/deadline op) deadline)
    (unless (= block 0) (w-put-u64 block #x103) (w-put-u64 (+ block 8) 0))
    (when (w-operation/event op) (call-with-mutex *w-objects-lock* (lambda () (setf (second (w-operation/event op)) nil))))
    (let ((waiting (and (not (eq direction :other))
                        (find-if (lambda (o) (and (eq (w-operation/object o) object) (eq (w-operation/direction o) direction)))
                                 (w-service/operations service)))))
      (multiple-value-bind (status bytes action) (if waiting nil (let ((*w-keep-lock* t)) (handler-case (funcall try) (w-fault () #xC0000005))))
        (cond (status (w-finish op status (or bytes 0) action t) status)
              (t (setf (w-service/operations service) (append (w-service/operations service) (list op)))
                 (w-poke service)
                 #x103))))))

(defun w-overlapped-result (status bytes result)
  "A BOOL for ReadFile and its kind: TRUE when STATUS is success, BYTES stored at RESULT; else FALSE with the error,
ERROR_IO_PENDING (997) for an operation that goes on."
  (cond ((= status 0) (w-put-when result bytes) 1)
        (t (w-fail (w-status-error status)))))
(defun w-wsa-result (status bytes result)
  "Zero for WSASend and its kind when STATUS is success, BYTES stored at RESULT; else SOCKET_ERROR with the error."
  (cond ((= status 0) (w-put-when result bytes) 0)
        (t (w-fail (w-status-wsa status) +w-socket-error+))))

(defun w-op-done? (overlapped)
  "Whether the operation of the OVERLAPPED at its address has finished."
  (/= (ldb (byte 32 0) (w-u64 overlapped)) #x103))

(defun w-overlapped-status (overlapped wait limit)
  "The status of the OVERLAPPED's operation, waiting for it, LIMIT milliseconds at most, when WAIT; NIL if it goes on,
:APC when an APC came first."
  (let ((how (if (and wait (not (w-op-done? overlapped)))
                 (w-wait-until (lambda () (w-op-done? overlapped)) limit overlapped)
                 :done)))
    (cond ((eq how :apc) :apc)
          ((w-op-done? overlapped) (ldb (byte 32 0) (w-u64 overlapped)))
          (t nil))))

(define-win32 w-get-overlapped ("kernel32.dll" "GetOverlappedResult") (nil overlapped result (wait :int))
  "The outcome of an operation: its bytes, or its error; ERROR_IO_INCOMPLETE while it goes on."
  (let ((status (w-overlapped-status overlapped (/= wait 0) nil)))
    (cond ((null status) (w-fail 996))
          (t (w-put-u32 result (w-u64 (+ overlapped 8))) (if (= status 0) 1 (w-fail (w-status-error status)))))))
(define-win32 w-get-overlapped-ex ("kernel32.dll" "GetOverlappedResultEx") (nil overlapped result (limit :uint) (alertable :int))
  "GetOverlappedResult with a time limit, alertable."
  (w-alertably (/= alertable 0)
               (lambda ()
                 (let ((status (w-overlapped-status overlapped (/= limit 0) (w-milliseconds limit))))
                   (cond ((eq status :apc) (w-fail 192))
                         ((null status) (w-fail (if (= limit 0) 996 258)))
                         (t (w-put-u32 result (w-u64 (+ overlapped 8))) (if (= status 0) 1 (w-fail (w-status-error status)))))))))
(define-win32 w-wsa-get-overlapped ("ws2_32.dll" "WSAGetOverlappedResult") (nil overlapped result (wait :int) flags)
  "The outcome of a socket's operation."
  (let ((status (w-overlapped-status overlapped (/= wait 0) nil)))
    (cond ((null status) (w-fail 996))
          (t (w-put-u32 result (w-u64 (+ overlapped 8))) (w-put-when flags 0)
             (if (= status 0) 1 (w-fail (w-status-wsa status)))))))

(defun w-cancel (object overlapped)
  "Cancel OBJECT's operations, or the one of OVERLAPPED unless it is zero: a BOOL, ERROR_NOT_FOUND when there was none."
  (let* ((service (win32/service *w*))
         (ops (and service (remove-if-not (lambda (op) (and (eq (w-operation/object op) object)
                                                             (or (= overlapped 0) (= (w-operation/overlapped op) overlapped)
                                                                 (= (w-operation/block op) overlapped))))
                                          (w-service/operations service)))))
    (dolist (op ops) (setf (w-operation/cancelled op) t))
    (cond ((null ops) (w-fail 1168))
          (t (w-poke service) 1))))
(define-win32 w-cancel-io-ex ("kernel32.dll" "CancelIoEx") (handle overlapped) "Cancel a handle's operations, or one."
  (let ((object (w-handle-object handle))) (if object (w-cancel object overlapped) (w-fail 6))))
(define-win32 w-cancel-io ("kernel32.dll" "CancelIo") (handle) "Cancel the operations of a handle that the thread began."
  (let ((object (w-handle-object handle))) (if object (progn (w-cancel object 0) 1) (w-fail 6))))
(define-win32 w-cancel-synchronous ("kernel32.dll" "CancelSynchronousIo") () "No call waits that this could end." (w-fail 1168))
(define-win32 w-nt-cancel ("ntdll.dll" "NtCancelIoFileEx") (handle block status) "Cancel an operation of a handle by its status block."
  (let* ((object (w-handle-object handle)) (done (and object (= (w-cancel object block) 1))))
    (unless (= status 0) (w-put-u64 status (if done 0 #xC0000225)) (w-put-u64 (+ status 8) 0))
    (cond ((null object) #xC0000008) (done 0) (t #xC0000225))))

;;; ---- sockets' operations

(defun w-receive-try (socket parts flags from-address from-length)
  "A function that receives into PARTS, (address . size) each, from SOCKET with the MSG_ FLAGS: NIL while nothing is
there; its status, the octets' count and an action that stores them, and a datagram's sender."
  (lambda ()
    (w-settle socket)
    (let ((size (fold-left (lambda (sum part) (+ sum (cdr part))) 0 parts)))
      (cond ((eq (w-socket/state socket) :closed) #xC0000120)
            ((and (w-socket/stream? socket) (not (eq (w-socket/state socket) :connected))) #xC0000140)
            ((not (w-readable? socket)) nil)
            ((w-socket/stream? socket)
             (let ((octets (if (and (= size 0) (not (w-end? socket))) '#() (w-take-stream socket (max size 0)))))
               (w-notify :sockets)
               (cond ((integerp octets) (w-wsa-status octets))
                     ((and (eq (w-socket/family socket) :pipe) (= (length octets) 0) (> size 0)) #xC000014B) ; its other end closed
                     (t (when (and (logtest flags 2) (> (length octets) 0))
                          (setf (w-socket/ahead socket) (concatenate '(vector (unsigned-byte 8)) octets (or (w-socket/ahead socket) '#()))))
                        (values 0 (length octets) (lambda () (w-scatter parts octets)))))))
            (t (multiple-value-bind (octets address port) (w-take-datagram socket)
                 (cond ((null octets) nil)
                       (t (when (logtest flags 2)
                            (call-with-sockets (lambda () (push (list octets address port) (w-socket/queue socket)))))
                          (values (if (> (length octets) size) #x80000005 0) (min size (length octets))
                                  (lambda ()
                                    (w-scatter parts octets)
                                    (when (and address (/= from-address 0) (/= from-length 0))
                                      (let ((b (w-sockaddr (w-socket/family socket) address port)))
                                        (when (>= (w-u32 from-length) (length b)) (w-write from-address b) (w-put-u32 from-length (length b)))))))))))))))

(defun w-scatter (parts octets)
  "Write OCTETS into PARTS, (address . size) each, in order."
  (let next ((parts parts) (at 0))
    (when (and parts (< at (length octets)))
      (let ((end (min (length octets) (+ at (cdr (first parts))))))
        (when (< at end) (w-write (car (first parts)) octets at end))
        (next (rest parts) end)))))

(defun w-send-try (socket octets &optional address port)
  "A function that sends OCTETS on SOCKET, every one of a stream's, a datagram to PORT at ADDRESS or the peer's."
  (let ((sent 0))
    (lambda ()
      (w-settle socket)
      (cond ((eq (w-socket/state socket) :closed) #xC0000120)
            ((not (w-socket/stream? socket))
             (let ((n (if (or address (w-socket/peer socket))
                          (w-send-datagram socket octets (or address (w-socket/peer socket)) (if address port (w-socket/peer-port socket)))
                          (w-fail 10057 +w-socket-error+))))
               (if (eql n +w-socket-error+) (w-wsa-status (w-thread-error 10065)) (values 0 n))))
            ((not (eq (w-socket/state socket) :connected)) #xC0000140)
            (t (let ((n (if (= sent (length octets)) 0 (w-send-some socket octets sent))))
                 (when (and n (> n 0)) (incf sent n) (w-notify :sockets))
                 (cond ((null n) (if (w-socket/finished? socket) #xC000020C #xC000020D))
                       ((= sent (length octets)) (values 0 sent))
                       (t nil))))))))

(defun w-thread-error (default)
  "The error the running call set, or DEFAULT where there is no thread to keep it."
  (or (and *w-thread* (w-thread/last-error *w-thread*)) default))

(defun w-socket-operation (handle overlapped routine direction try-maker)
  "Begin the operation that TRY-MAKER makes for HANDLE's socket: an overlapped one when OVERLAPPED is not zero, else
waited for when the socket blocks: (values status bytes)."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) (values #xC0000008 0))
          ((or (/= overlapped 0) (/= routine 0))
           (let ((status (w-begin socket direction overlapped (funcall try-maker socket) :routine routine)))
             (values status (if (or (= overlapped 0) (= status #x103)) 0 (w-u64 (+ overlapped 8))))))
          (t (let* ((try (funcall try-maker socket)) (result nil)
                    (how (multiple-value-bind (status bytes action) (funcall try)
                           (if status
                               (progn (setq result (list status bytes action)) :done)
                               (if (w-socket/blocking? socket)
                                   (w-socket-wait (list socket)
                                                  (lambda () (multiple-value-bind (status bytes action) (funcall try)
                                                               (and status (setq result (list status bytes action)))))
                                                  (if (eq direction :in) (w-socket/receive-limit socket) (w-socket/send-limit socket)))
                                   :would-block)))))
               (case how
                 (:done (destructuring-bind (status bytes action) result
                          (when action (funcall action))
                          (values status (or bytes 0))))
                 (:would-block (setf (w-socket/told socket) (logandc2 (w-socket/told socket) (if (eq direction :in) 1 2)))
                               (values (w-wsa-status 10035) 0))
                 (:timeout (values #xC00000B5 0))
                 (t (values #xC0000120 0))))))))

(define-win32 w-wsa-send ("ws2_32.dll" "WSASend") (handle buffers (count :uint) result nil overlapped routine)
  "Send several buffers, overlapped or not."
  (multiple-value-bind (status bytes)
      (w-socket-operation handle overlapped routine :out (lambda (socket) (w-send-try socket (w-buffers-octets (w-buffers buffers count)))))
    (w-wsa-result status bytes result)))
(define-win32 w-wsa-send-to ("ws2_32.dll" "WSASendTo") (handle buffers (count :uint) result nil address nil overlapped routine)
  "Send a datagram, overlapped or not."
  (multiple-value-bind (to port) (if (= address 0) nil (w-read-sockaddr address))
    (multiple-value-bind (status bytes)
        (w-socket-operation handle overlapped routine :out (lambda (socket) (w-send-try socket (w-buffers-octets (w-buffers buffers count)) to port)))
      (w-wsa-result status bytes result))))
(define-win32 w-wsa-recv ("ws2_32.dll" "WSARecv") (handle buffers (count :uint) result flags overlapped routine)
  "Receive into several buffers, overlapped or not."
  (let ((parts (w-buffers buffers count)) (how (if (= flags 0) 0 (w-u32 flags))))
    (multiple-value-bind (status bytes) (w-socket-operation handle overlapped routine :in (lambda (socket) (w-receive-try socket parts how 0 0)))
      (when (and (/= flags 0) (/= status #x103)) (w-put-u32 flags 0))
      (w-wsa-result status bytes result))))
(define-win32 w-wsa-recv-from ("ws2_32.dll" "WSARecvFrom") (handle buffers (count :uint) result flags from length overlapped routine)
  "Receive a datagram into several buffers, and from whom, overlapped or not."
  (let ((parts (w-buffers buffers count)) (how (if (= flags 0) 0 (w-u32 flags))))
    (multiple-value-bind (status bytes) (w-socket-operation handle overlapped routine :in (lambda (socket) (w-receive-try socket parts how from length)))
      (when (and (/= flags 0) (/= status #x103)) (w-put-u32 flags 0))
      (w-wsa-result status bytes result))))

(defun w-message (address)
  "The WSAMSG at ADDRESS: its name and the name's size, its buffers, and the address of its flags."
  (values (w-u64 address) (w-u32 (+ address 8)) (w-buffers (w-u64 (+ address 16)) (w-u32 (+ address 24))) (+ address 48)))
(defun w-recv-msg (handle message result overlapped routine)
  "WSARecvMsg: a datagram, its sender to the message's name; no control data."
  (multiple-value-bind (name name-size parts flags) (w-message message)
    (w-put-u64 (+ message 40) 0)          ; Control.len: none
    (let ((length (+ message 8)))
      (declare (ignorable name-size))
      (multiple-value-bind (status bytes)
          (w-socket-operation handle overlapped routine :in (lambda (socket) (w-receive-try socket parts (w-u32 flags) name length)))
        (unless (= status #x103) (w-put-u32 flags (if (= status #x80000005) #x100 0)))
        (w-wsa-result (if (= status #x80000005) 0 status) bytes result)))))
(defun w-send-msg (handle message result overlapped routine)
  "WSASendMsg: a datagram to the message's name, or the peer."
  (multiple-value-bind (name name-size parts) (w-message message)
    (declare (ignore name-size))
    (multiple-value-bind (to port) (if (= name 0) nil (w-read-sockaddr name))
      (multiple-value-bind (status bytes)
          (w-socket-operation handle overlapped routine :out (lambda (socket) (w-send-try socket (w-buffers-octets parts) to port)))
        (w-wsa-result status bytes result)))))
(define-win32 w-wsa-send-msg ("ws2_32.dll" "WSASendMsg") (handle message nil result overlapped routine) "Send a datagram from a WSAMSG."
  (w-send-msg handle message result overlapped routine))
(define-win32 w-wsa-recv-msg ("ws2_32.dll" "DjosRecvMsg") (handle message result overlapped routine) "Receive a datagram into a WSAMSG."
  (w-recv-msg handle message result overlapped routine))

(defun w-accept-try (listener accept buffer size local remote)
  "A function that accepts a connection to LISTENER as the socket ACCEPT: then, when SIZE is not zero, waits for its
first octets, which go to BUFFER, and puts the two addresses after them."
  (let ((connection nil))
    (lambda ()
      (cond ((eq (w-socket/state listener) :closed) #xC0000120)
            ((eq (w-socket/state accept) :closed) #xC0000120)
            ((and (null connection) (null (setq connection (w-next-connection listener)))) nil)
            (t (when (eq (w-socket/state accept) :new) (w-adopt accept connection))
               (let ((octets (cond ((= size 0) '#())
                                   ((or (w-readable? accept) (w-end? accept)) (w-take-stream accept size))
                                   (t nil))))
                 (cond ((null octets) nil)
                       ((integerp octets) (w-wsa-status octets))
                       (t (values 0 (length octets)
                                  (lambda ()
                                    (when (> (length octets) 0) (w-write buffer octets))
                                    (w-write (+ buffer size) (w-sockaddr (w-socket/family accept) (w-socket/address accept) (w-socket/port accept)))
                                    (w-write (+ buffer size local) (w-sockaddr (w-socket/family accept) (w-socket/peer accept) (w-socket/peer-port accept)))
                                    (w-put-u32 (+ buffer size local remote -4) 0)))))))))))

(defun w-adopt (socket connection)
  "Make SOCKET, a new one, the connected CONNECTION, which an accept made."
  (setf (w-socket/state socket) :connected (w-socket/address socket) (w-socket/address connection) (w-socket/port socket) (w-socket/port connection)
        (w-socket/peer socket) (w-socket/peer connection) (w-socket/peer-port socket) (w-socket/peer-port connection)
        (w-socket/in socket) (w-socket/in connection) (w-socket/out socket) (w-socket/out connection)
        (w-socket/tcb socket) (w-socket/tcb connection) (w-socket/ahead socket) (w-socket/ahead connection))
  (when (w-socket/tcb socket) (w-on-network socket)))

(define-win32 w-accept-ex ("mswsock.dll" "AcceptEx") (handle accept-handle buffer (size :uint) (local :uint) (remote :uint) result overlapped)
  "Accept a connection as a socket made beforehand, and its first octets."
  (let ((listener (w-socket-of handle)) (accept (w-handle-object accept-handle)))
    (cond ((null listener) 0)
          ((not (w-socket? accept)) (w-fail 10038))
          ((not (eq (w-socket/state listener) :listening)) (w-fail 10022))
          ((< (min local remote) (+ 16 (if (= (w-socket/family listener) 2) 16 28))) (w-fail 10014))
          (t (let ((try (w-accept-try listener accept buffer size local remote)))
               (if (= overlapped 0)
                   (let ((result-status nil))
                     (w-socket-wait (list listener) (lambda () (multiple-value-bind (status bytes action) (funcall try)
                                                                 (when status (when action (funcall action)) (setq result-status (list status bytes)))))
                                    nil)
                     (if result-status (w-overlapped-result (first result-status) (second result-status) result) (w-fail 995)))
                   (w-overlapped-result (w-begin listener :accept overlapped try) (w-u64 (+ overlapped 8)) result)))))))

(define-win32 w-accept-addresses ("mswsock.dll" "GetAcceptExSockaddrs") (buffer (size :uint) (local :uint) nil local-address local-length remote-address remote-length)
  "The addresses AcceptEx put after the octets."
  (flet ((give (at to length)
           (let ((n (if (= (w-u16 at) 2) 16 28)))
             (w-put-u64 to at) (w-put-u32 length n))))
    (give (+ buffer size) local-address local-length)
    (give (+ buffer size local) remote-address remote-length)
    0))

(defun w-u16 (address) "The 16-bit word at ADDRESS." (u16 (w-read address 2) 0))

(defun w-connect-try (socket octets)
  "A function that finishes SOCKET's connection, then sends OCTETS on it."
  (let ((send nil))
    (lambda ()
      (w-settle socket)
      (case (w-socket/state socket)
        (:connecting nil)
        (:connected (if (= (length octets) 0)
                        0
                        (funcall (or send (setq send (w-send-try socket octets))))))
        (:closed #xC0000120)
        (t (w-wsa-status (if (= (w-socket/failure socket) 0) 10061 (w-socket/failure socket))))))))

(define-win32 w-connect-ex ("mswsock.dll" "DjosConnectEx") (handle address nil buffer (size :uint) result overlapped)
  "Connect a bound socket, then send its first octets."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) 0)
          ((= (w-socket/port socket) 0) (w-fail 10022))
          ((not (eq (w-socket/state socket) :new)) (w-fail (if (eq (w-socket/state socket) :connected) 10056 10022)))
          (t (multiple-value-bind (to port) (w-read-sockaddr address)
               (let* ((to (cond ((null to) nil) ((= to 0) +w-localhost+) ((= to +w-ip6-flag+) +w-localhost-6+) (t to))) (octets (w-read buffer size))
                      (code (cond ((null to) 10047)
                                  ((= port 0) 10049)
                                  ((w-own-address? to) (w-connect-here socket to port))
                                  (t (let ((blocking (w-socket/blocking? socket)))
                                       (setf (w-socket/blocking? socket) nil)
                                       (prog1 (w-connect-out socket to port) (setf (w-socket/blocking? socket) blocking)))))))
                 (w-notify :sockets)
                 (if (member code '(0 10035))
                     (w-overlapped-result (w-begin socket :out overlapped (w-connect-try socket octets)) (w-u64 (+ overlapped 8)) result)
                     (w-fail code))))))))

(define-win32 w-disconnect-ex ("mswsock.dll" "DjosDisconnectEx") (handle overlapped (flags :uint))
  "End a connection; with TF_REUSE_SOCKET (2) the socket may connect or accept again."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) 0)
          ((not (eq (w-socket/state socket) :connected)) (w-fail 10057))
          (t (let ((tcb (w-socket/tcb socket)))
               (cond ((w-socket/out socket) (setf (w-channel/ended (w-socket/out socket)) t (w-channel/broken (w-socket/in socket)) t))
                     (tcb (make-thread (lambda () (ignore-errors (tcp-close tcb))) :name "win32 socket closing")))
               (setf (w-socket/tcb socket) nil (w-socket/in socket) nil (w-socket/out socket) nil (w-socket/ahead socket) nil
                     (w-socket/finished? socket) nil (w-socket/state socket) (if (logtest flags 2) :new :closed))
               (w-notify :sockets)
               (if (= overlapped 0) 1 (w-overlapped-result (w-begin socket :other overlapped (lambda () 0)) 0 0)))))))

(define-win32 w-transmit-file ("mswsock.dll" "TransmitFile") (handle file-handle (count :uint) nil overlapped buffers (flags :uint))
  "Send the head, a file's bytes from its position (or the OVERLAPPED's offset), and the tail of TRANSMIT_FILE_BUFFERS."
  (let ((file (and (/= file-handle 0) (w-handle-file file-handle))))
    (flet ((piece (at) (if (= buffers 0) '#() (let ((address (w-u64 (+ buffers at)))) (if (= address 0) '#() (w-read address (w-u32 (+ buffers at 8))))))))
      (let* ((start (if (and file (/= overlapped 0)) (+ (w-u32 (+ overlapped 16)) (ash (w-u32 (+ overlapped 20)) 32)) (and file (w-file/position file))))
             (data (if file (let* ((all (w-file/data file)) (end (if (= count 0) (length all) (min (length all) (+ start count)))))
                              (subseq all (min start end) end))
                       '#()))
             (octets (concatenate '(vector (unsigned-byte 8)) (piece 0) data (piece 16))))
        (declare (ignorable flags))
        (when (and file (= overlapped 0)) (setf (w-file/position file) (+ start (length data))))
        (multiple-value-bind (status bytes) (w-socket-operation handle overlapped 0 :out (lambda (socket) (w-send-try socket octets)))
          (w-overlapped-result status bytes 0))))))

;;; WSAIoctl: the extension functions by GUID, the AFD's base handle, and the other commands

(defparameter +w-extensions+
  '(("b5367df1cbac11cf95ca00805f48a192" . "AcceptEx") ("25a207b9ddf346608ee976e58c74063e" . "DjosConnectEx")
    ("7fda2e118630436fa031f536a6eec157" . "DjosDisconnectEx") ("b5367df2cbac11cf95ca00805f48a192" . "GetAcceptExSockaddrs")
    ("b5367df0cbac11cf95ca00805f48a192" . "TransmitFile") ("f689d7c86f1f436b8a53e54fe351c322" . "DjosRecvMsg")
    ("a441e712754f43ca84a70dee44cf606d" . "WSASendMsg"))
  "The GUIDs of the Winsock extension functions, as hex in GUID's text order, and the system functions they are.")

(defun w-guid-text (address)
  "The GUID at ADDRESS as 32 hex digits in its text's order."
  (let ((b (w-read address 16)))
    (format nil "~(~8,'0X~4,'0X~4,'0X~{~2,'0X~}~)" (little-endian-u32 b 0) (u16 b 4) (u16 b 6) (coerce (subseq b 8 16) 'list))))

(define-win32 w-wsa-ioctl ("ws2_32.dll" "WSAIoctl") (handle (command :uint) in (in-size :uint) out (out-size :uint) result overlapped)
  "The extension functions (SIO_GET_EXTENSION_FUNCTION_POINTER), the base handle, FIONBIO and FIONREAD; keep-alive's
times are taken as they are."
  (let ((socket (w-socket-of handle)))
    (flet ((answer (word size)
             (cond ((< out-size size) (w-fail 10014 +w-socket-error+))
                   (t (case size (8 (w-put-u64 out word)) (4 (w-put-u32 out word))) (w-put-when result size)
                      (if (= overlapped 0) 0 (progn (w-begin socket :other overlapped (lambda () (values 0 size))) 0))))))
      (cond ((null socket) +w-socket-error+)
            ((= command #xC8000006)
             (let ((name (and (>= in-size 16) (cdr (assoc (w-guid-text in) +w-extensions+ :test #'string=)))))
               (if name (answer (w-function-address name) 8) (w-fail 10022 +w-socket-error+))))
            ((member command '(#x48000022 #x48000019 #x4800001D #x4800001C)) (answer handle 8)) ; the base handle, and the providers'
            ((= command #x98000004) (answer 0 0))
            ((= command #x8004667E) (setf (w-socket/blocking? socket) (= (w-u32 in) 0)) (answer 0 0))
            ((= command #x4004667F) (answer (length (w-socket/ahead socket)) 4))
            ((= command #x98000012) (answer 0 0))            ; SIO_LOOPBACK_FAST_PATH
            ((member command '(#x9800000C #x9800000F)) (answer 0 0)) ; SIO_UDP_CONNRESET, SIO_UDP_NETRESET
            (t (w-fail 10045 +w-socket-error+))))))

(define-win32 w-protocols ("ws2_32.dll" "WSAEnumProtocolsW" "WSAEnumProtocolsA") (nil buffer length)
  "The four protocols: TCP and UDP over IPv4 and IPv6, as WSAPROTOCOL_INFOWs whose handles are the system's (XP1_IFS_HANDLES)."
  (let ((rows (map-from 1 1 '((2 1 6 "MSAFD Tcpip [TCP/IP]") (2 2 17 "MSAFD Tcpip [UDP/IP]")
                              (23 1 6 "MSAFD Tcpip [TCP/IPv6]") (23 2 17 "MSAFD Tcpip [UDP/IPv6]"))
                (lambda (k entry)
                  (destructuring-bind (family type protocol name) entry
                    (let ((b (make-array 628 :element-type '(unsigned-byte 8) :initial-element 0)))
                      (put-u32 b 0 (logior #x20000 #x20 (if (= type 1) #x66 #x609)))
                      (put-u32 b 36 (+ 1000 k)) (put-u32 b 40 1)
                      (put-u32 b 72 2) (put-u32 b 76 family) (put-u32 b 80 (if (= family 2) 16 28)) (put-u32 b 84 (if (= family 2) 16 28))
                      (put-u32 b 88 type) (put-u32 b 92 protocol) (put-u32 b 108 (if (= type 1) 0 65527))
                      (replace b (w-wide-octets name) :start1 116)
                      b))))))
    (cond ((< (w-u32 length) (* 628 4)) (w-put-u32 length (* 628 4)) (w-fail 10055 +w-socket-error+))
          (t (for-each-from buffer 628 rows (lambda (at b) (w-write at b))) (length rows)))))

;;; ---- the AFD, which tokio's mio and libuv poll sockets with (IOCTL_AFD_POLL)

(defconstant +w-afd-poll+ #x12024 "IOCTL_AFD_POLL.")

(define-win32 w-nt-create-file ("ntdll.dll" "NtCreateFile") (result nil attributes block)
  "Open \\Device\\Afd, the socket driver, for its polls; no other name here."
  (let* ((name-address (w-u64 (+ attributes 16)))
         (name (if (= name-address 0) "" (w-read-units (w-u64 (+ name-address 8)) (floor (w-u16 name-address) 2)))))
    (cond ((eql (search "\\Device\\Afd" name) 0)
           (w-put-u64 result (w-add-handle (make-w-file nil :afd)))
           (w-put-u64 block 0) (w-put-u64 (+ block 8) 0)
           0)
          (t #xC0000034))))

(defun w-afd-events (socket wanted)
  "The AFD_POLL_ events of WANTED that SOCKET has now."
  (w-settle socket)
  (let* ((state (w-socket/state socket)) (failed? (/= (w-socket/failure socket) 0)) (end? (and (w-socket/stream? socket) (w-end? socket)))
         (now (logior (if (eq state :closed) #x20 0)
                      (if (and (eq state :listening) (w-readable? socket)) #x80 0)
                      (if (and (member state '(:connected :new)) (w-readable? socket) (not end?)) 1 0)
                      (if (and (eq state :connected) end?) 8 0)
                      (if (and (eq state :connected) (w-writable? socket)) 4 0)
                      (if (and (not (w-socket/stream? socket)) (not (eq state :closed))) 4 0)
                      (if (and failed? (eq state :new) (w-socket/stream? socket)) #x100 0)
                      (if (and (eq state :connected) (w-socket/tcb socket)
                               (eq (tcp-connection-state (w-socket/tcb socket)) :closed) (nth-value 1 (tcp-connection-state (w-socket/tcb socket))))
                          #x10 0))))
    (logand now (logior wanted #x20))))

(defun w-afd-poll-try (rows)
  "A function that finishes an AFD poll once one of ROWS, (socket events address), has an event it waits for."
  (lambda ()
    (let ((answers (mapcar (lambda (row)
                             (let ((socket (first row)))
                               (if (w-socket? socket) (w-afd-events socket (second row)) #x20)))
                           rows)))
      (when (some #'plusp answers)
        (values 0 (+ 16 (* 16 (count-if #'plusp answers)))
                (lambda ()
                  (let ((ready (mapcan (lambda (row answer)
                                         (if (plusp answer)
                                             (list (cons (third row) answer))
                                             '()))
                                       rows
                                       answers)))
                    (w-put-u32 (+ (fourth (first rows)) 8) (length ready))
                    (for-each-from (+ (fourth (first rows)) 16) 16 ready
                      (lambda (at entry)
                        (destructuring-bind (handle . events) entry
                          (w-put-u64 at handle)
                          (w-put-u32 (+ at 8) events)
                          (w-put-u32 (+ at 12) 0)))))))))))

(define-win32 w-nt-device-control ("ntdll.dll" "NtDeviceIoControlFile") (handle event nil context block (code :uint) in (in-size :uint) out)
  "IOCTL_AFD_POLL on an AFD handle: an operation that ends when one of its sockets has an event it waits for."
  (let ((afd (w-handle-object handle)))
    (cond ((not (and (w-file? afd) (eq (w-file/console afd) :afd))) #xC0000008)
          ((/= code +w-afd-poll+) #xC0000010)
          ((< in-size 32) #xC000000D)
          (t (let* ((count (w-u32 (+ in 8)))
                    (rows (map-range 0 count
                            (lambda (k)
                              (let* ((at (+ in 16 (* 16 k))) (h (w-u64 at)))
                                (list (w-handle-object h) (w-u32 (+ at 8)) h out)))))
                    (timeout (w-s64 (w-u64 in)))
                    (deadline (and (/= timeout #x7FFFFFFFFFFFFFFF) (w-due timeout))))
               (w-poll-network (remove-if-not #'w-socket? (mapcar #'first rows)))
               (w-begin afd :other 0 (w-afd-poll-try rows) :block block :context context :event event :deadline deadline))))))

;;; ---- files' and pipes' operations: ReadFile and WriteFile, overlapped or not, on sockets too

(defun w-file-offset (overlapped)
  "The offset in the OVERLAPPED at its address."
  (+ (w-u32 (+ overlapped 16)) (ash (w-u32 (+ overlapped 20)) 32)))

(defun w-file-read-try (file buffer count offset)
  "A function that reads COUNT octets of FILE into BUFFER, from OFFSET (NIL: its position): a pipe's when it has some."
  (lambda ()
    (let ((data (w-file/data file)))
      (cond ((w-socket? data) (funcall (w-receive-try data (list (cons buffer count)) 0 0 0)))
            ((pipe? data)
             (multiple-value-bind (bytes end) (pipe-take data count)
               (cond (bytes (values 0 (length bytes) (lambda () (w-write buffer bytes))))
                     ((or end (<= (w-file/refs file) 0)) #xC000014B)
                     (t nil))))
            ((w-file/console file) (let ((v (w-handle-read file count))) (values 0 (length v) (lambda () (when (> (length v) 0) (w-write buffer v))))))
            (t (when offset (setf (w-file/position file) offset))
               (let ((v (w-file-read file count)))
                 (if (and (= (length v) 0) (> count 0))
                     #xC0000011
                     (values 0 (length v) (lambda () (w-write buffer v))))))))))

(defun w-file-write-try (file octets offset)
  "A function that writes OCTETS to FILE at OFFSET (NIL: its position), to a pipe as room comes."
  (let ((done 0))
    (lambda ()
      (let ((data (w-file/data file)))
        (cond ((w-socket? data) (funcall (w-send-try data octets)))
              ((pipe? data)
               (let ((n (pipe-put data octets done)))
                 (cond ((null n) #xC000014B)
                       (t (incf done n) (when (> n 0) (pipe-wake data)) (if (>= done (length octets)) (values 0 done) nil)))))
              (t (when offset (setf (w-file/position file) offset))
                 (let ((n (w-file-write file octets))) (if (< n 0) #xC0000022 (values 0 n)))))))))

(define-win32 w-read-file ("kernel32.dll" "ReadFile") (handle buffer (count :uint) result overlapped)
  "Read bytes at a file's position or the OVERLAPPED's offset, from a pipe, a socket or the console; zero bytes and
success at the end of a file read at its position, ERROR_HANDLE_EOF overlapped, and error 109 at the end of a pipe."
  (let ((object (w-handle-object handle)))
    (cond ((w-socket? object)
           (multiple-value-bind (status bytes) (w-socket-operation handle overlapped 0 :in (lambda (socket) (w-receive-try socket (list (cons buffer count)) 0 0 0)))
             (w-overlapped-result (if (= status #xC0000140) #xC000014B status) bytes result)))
          ((not (w-file? object)) (w-fail 6))
          ((/= overlapped 0)
           (let ((status (w-begin object :in overlapped (w-file-read-try object buffer count (and (null (w-file/console object)) (w-file-offset overlapped))))))
             (when (= status #x103) (w-put-when result 0))
             (w-overlapped-result status (w-u64 (+ overlapped 8)) result)))
          (t (let ((v (w-handle-read object count)))
               (when (> (length v) 0) (w-write buffer v))
               (w-put-when result (length v))
               (if (and (= (length v) 0) (> count 0) (eq (w-file/console object) :pipe-read)) (w-fail 109) 1))))))

(define-win32 w-write-file ("kernel32.dll" "WriteFile" "WriteConsoleA") (handle buffer (count :uint) result overlapped)
  "Write bytes at a file's position or the OVERLAPPED's offset, into a pipe, on a socket or the console."
  (let ((object (w-handle-object handle)))
    (cond ((w-socket? object)
           (multiple-value-bind (status bytes) (w-socket-operation handle overlapped 0 :out (lambda (socket) (w-send-try socket (w-read buffer count))))
             (w-overlapped-result status bytes result)))
          ((not (w-file? object)) (w-fail 6))
          ((and (/= overlapped 0) (not (member (w-file/console object) '(:output :error :null))))
           (let ((status (w-begin object :out overlapped (w-file-write-try object (w-read buffer count) (and (null (w-file/console object)) (w-file-offset overlapped))))))
             (w-overlapped-result status (if (= status 0) (w-u64 (+ overlapped 8)) 0) result)))
          (t (let ((n (w-file-write object (w-read buffer count))))
               (w-put-when result (max n 0))
               (when (/= overlapped 0) (w-put-u64 (+ overlapped 8) (max n 0)) (w-put-u64 overlapped 0))
               (if (< n 0) (w-fail (if (pipe? (w-file/data object)) 232 5)) 1))))))

(defun w-routine-operation (handle buffer count overlapped routine direction)
  "ReadFileEx or WriteFileEx: the operation's completion routine is queued to the thread."
  (let ((object (w-handle-object handle)))
    (cond ((null object) (w-fail 6))
          ((w-socket? object)
           (w-socket-operation handle overlapped routine direction
                               (lambda (socket) (if (eq direction :in) (w-receive-try socket (list (cons buffer count)) 0 0 0) (w-send-try socket (w-read buffer count)))))
           1)
          (t (let ((offset (and (null (w-file/console object)) (w-file-offset overlapped))))
               (w-begin object direction overlapped
                        (if (eq direction :in) (w-file-read-try object buffer count offset) (w-file-write-try object (w-read buffer count) offset))
                        :routine routine :event 1)
               1)))))
(define-win32 w-read-file-ex ("kernel32.dll" "ReadFileEx") (handle buffer (count :uint) overlapped routine) "Read, calling a routine when done."
  (w-routine-operation handle buffer count overlapped routine :in))
(define-win32 w-write-file-ex ("kernel32.dll" "WriteFileEx") (handle buffer (count :uint) overlapped routine) "Write, calling a routine when done."
  (w-routine-operation handle buffer count overlapped routine :out))

;;; ---- named pipes: a pipe's two ends are W-SOCKETs whose family is :PIPE, connected by two channels

(define-win32-both w-create-named-pipe ("kernel32.dll" ("CreateNamedPipeA") ("CreateNamedPipeW")) ((name :text) (open-mode :uint) (pipe-mode :uint) (instances :uint))
  "Make an instance of a named pipe for a client to connect to."
  (let* ((name (w-pipe-name (or name ""))) (taken (and name (count name *w-ports* :key #'w-socket/name :test #'equal))))
    (cond ((null name) (w-fail 123 +w-invalid-handle+))
          ((and (> taken 0) (logtest open-mode #x80000)) (w-fail 5 +w-invalid-handle+)) ; FILE_FLAG_FIRST_PIPE_INSTANCE
          ((and (< instances 255) (>= taken instances)) (w-fail 231 +w-invalid-handle+))
          (t (let ((pipe (make-w-socket :pipe t)))
               (setf (w-socket/name pipe) name (w-socket/state pipe) :listening (w-socket/message? pipe) (logtest pipe-mode 2)
                     (w-socket/blocking? pipe) (not (logtest pipe-mode 1)))
               (call-with-sockets (lambda () (push pipe *w-ports*)))
               (w-add-handle pipe))))))

(defun w-pipe-connect (name)
  "The client's end of a connection to a free instance of the pipe NAME, or NIL with ERROR_PIPE_BUSY or
ERROR_FILE_NOT_FOUND."
  (call-with-sockets
   (lambda ()
     (let* ((instances (remove name *w-ports* :key #'w-socket/name :test-not #'equal))
            (free (find :listening instances :key #'w-socket/state)))
       (cond ((null instances) (w-fail 2 nil))
             ((null free) (w-fail 231 nil))
             (t (let ((client (make-w-socket :pipe t)) (there (make-w-channel)) (back (make-w-channel)))
                  (setf (w-socket/out client) there (w-socket/in client) back (w-socket/out free) back (w-socket/in free) there
                        (w-socket/state client) :connected (w-socket/state free) :connected (w-socket/name client) name
                        (w-socket/message? client) (w-socket/message? free))
                  (w-notify :sockets)
                  client)))))))

(define-win32 w-connect-named-pipe ("kernel32.dll" "ConnectNamedPipe") (handle overlapped) "Wait for a client to connect to an instance."
  (let ((pipe (w-handle-object handle)))
    (flet ((try () (case (w-socket/state pipe) (:connected 0) (:listening nil) (t #xC00000B0))))
      (cond ((not (and (w-socket? pipe) (eq (w-socket/family pipe) :pipe))) (w-fail 6))
            ((eq (w-socket/state pipe) :connected) (w-fail 535))
            ((/= overlapped 0) (w-overlapped-result (w-begin pipe :other overlapped #'try) 0 0))
            ((not (w-socket/blocking? pipe)) (w-fail 536))
            (t (case (w-wait-until (lambda () (not (eq (w-socket/state pipe) :listening))) nil :sockets)
                 (:done (if (eq (w-socket/state pipe) :connected) 1 (w-fail 232)))
                 (t (w-fail 995))))))))
(define-win32 w-disconnect-named-pipe ("kernel32.dll" "DisconnectNamedPipe") (handle) "Break a connection; the instance can take another."
  (let ((pipe (w-handle-object handle)))
    (cond ((not (and (w-socket? pipe) (eq (w-socket/family pipe) :pipe))) (w-fail 6))
          (t (call-with-sockets (lambda ()
                                  (when (w-socket/out pipe) (setf (w-channel/ended (w-socket/out pipe)) t (w-channel/broken (w-socket/in pipe)) t))
                                  (setf (w-socket/in pipe) nil (w-socket/out pipe) nil (w-socket/state pipe) :listening)))
             (w-notify :sockets)
             1))))
(define-win32-both w-wait-named-pipe ("kernel32.dll" ("WaitNamedPipeA") ("WaitNamedPipeW")) ((name :text) (limit :uint))
  "Wait until an instance of a pipe is free."
  (let ((name (w-pipe-name (or name ""))))
    (flet ((free? () (find-if (lambda (s) (and (equal (w-socket/name s) name) (eq (w-socket/state s) :listening))) *w-ports*)))
      (cond ((null (find name *w-ports* :key #'w-socket/name :test #'equal)) (w-fail 2))
            ((eq (w-wait-until #'free? (if (= limit 0) 50 (w-milliseconds limit)) :sockets) :done) 1)
            (t (w-fail 121))))))
(define-win32 w-pipe-state ("kernel32.dll" "SetNamedPipeHandleState") (handle mode nil nil) "Read messages (2), or bytes; wait or not (1)."
  (let ((pipe (w-handle-object handle)))
    (cond ((not (w-socket? pipe)) (w-fail 6))
          (t (when (/= mode 0)
               (setf (w-socket/message? pipe) (logtest (w-u32 mode) 2) (w-socket/blocking? pipe) (not (logtest (w-u32 mode) 1))))
             1))))
(define-win32 w-pipe-information ("kernel32.dll" "GetNamedPipeInfo") (handle flags out-size in-size instances) "What kind of end a pipe's handle is."
  (let ((pipe (w-handle-object handle)))
    (cond ((not (w-socket? pipe)) (w-fail 6))
          (t (w-put-when flags (logior (if (eq (w-socket/state pipe) :connected) 0 1) (if (w-socket/message? pipe) 4 0)))
             (w-put-when out-size +w-channel-bytes+) (w-put-when in-size +w-channel-bytes+) (w-put-when instances 255)
             1))))
(define-win32 w-pipe-client-id ("kernel32.dll" "GetNamedPipeClientProcessId" "GetNamedPipeServerProcessId") (nil result) "The other process: this one, as far as it can be told."
  (w-put-u32 result (process/pid *w-process*)) 1)
(define-win32 w-peek-named-pipe ("kernel32.dll" "PeekNamedPipe") (handle buffer (size :uint) result available left)
  "What a pipe has, copied but not taken."
  (let ((object (w-handle-object handle)))
    (cond ((w-socket? object)
           (let* ((in (w-socket/in object)) (have (if in (w-channel/count in) 0)) (octets (if (and in (> size 0)) (w-channel-peek in size) '#())))
             (when (> (length octets) 0) (w-write buffer octets))
             (w-put-when result (length octets)) (w-put-when available have) (w-put-when left 0)
             (if (and in (= have 0) (w-channel/ended in)) (w-fail 109) 1)))
          ((w-file? object)
           (let ((data (w-file/data object)))
             (w-put-when result 0) (w-put-when left 0)
             (w-put-when available (cond ((pipe? data) (pipe/count data)) ((eq (w-file/console object) :input) (w-typed-count object)) (t 0)))
             (if (and (pipe? data) (= (pipe/count data) 0) (= (pipe/writers data) 0)) (w-fail 109) 1)))
          (t (w-fail 6)))))

(defun w-channel-peek (channel count)
  "Up to COUNT of CHANNEL's octets, which stay."
  (call-with-sockets
   (lambda ()
     (let ((out (make-array (min count (w-channel/count channel)) :element-type '(unsigned-byte 8))) (at 0))
       (dolist (chunk (w-channel/chunks channel) out)
         (when (>= at (length out)) (return out))
         (let ((n (min (length chunk) (- (length out) at)))) (replace out chunk :start1 at :end2 n) (incf at n)))))))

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

;;; ---- the network pump: while a socket of a program is on the network, a thread handles its frames

(defvar *w-pump* nil "The thread that handles the network for the Win32 programs' sockets, or NIL.")
(defvar *w-net-sockets* '() "The Win32 programs' sockets whose state the network changes.")
(defvar *w-pump-lock* (make-mutex :name "win32 pump") "Over *W-PUMP* and *W-NET-SOCKETS*.")

(defun w-on-network (socket)
  "SOCKET's state is changed by the network: have the pump run."
  (when *interface*
    (call-with-mutex *w-pump-lock*
                     (lambda ()
                       (pushnew socket *w-net-sockets*)
                       (unless *w-pump* (setq *w-pump* (make-thread #'w-run-pump :name "win32 network")))))))
(defun w-off-network (socket)
  "SOCKET has closed: the pump forgets it."
  (call-with-mutex *w-pump-lock* (lambda () (setq *w-net-sockets* (delete socket *w-net-sockets*)))))

(defun w-run-pump ()
  "Handle the network's frames while a socket wants them, telling the programs' waiters of each."
  (let ((interface *interface*))
    (let next ((seen -1))
      (cond ((call-with-mutex *w-pump-lock* (lambda () (or *w-net-sockets* (progn (setq *w-pump* nil) nil))))
             (net-wait (lambda () (/= seen (network-interface/frames-in interface))) 100 interface)
             (w-notify :sockets)
             (next (network-interface/frames-in interface)))))))

;;; ---- what Go's runtime asks of the system besides

(define-win32 w-nt-query-file ("ntdll.dll" "NtQueryInformationFile") (handle block information (length :uint) (class :uint))
  "FileModeInformation (16): a socket's or a pipe's operations may be overlapped, a file's and the console's are
synchronous (FILE_SYNCHRONOUS_IO_NONALERT); FilePositionInformation (14)."
  (let ((object (w-handle-object handle)))
    (flet ((answer (bytes) (w-write information bytes) (w-put-u64 block 0) (w-put-u64 (+ block 8) (length bytes)) 0)
           (word (n size) (let ((b (make-array size :element-type '(unsigned-byte 8) :initial-element 0))) (put-u32 b 0 (ldb (byte 32 0) n)) (when (= size 8) (put-u32 b 4 (ash n -32))) b)))
      (cond ((null object) #xC0000008)
            ((and (= class 16) (>= length 4)) (answer (word (if (or (w-socket? object) (and (w-file? object) (eq (w-file/console object) :afd))) 0 #x20) 4)))
            ((and (= class 14) (>= length 8) (w-file? object)) (answer (word (w-file/position object) 8)))
            ((< length 4) #xC0000004)
            (t #xC0000003)))))
(define-win32 w-protocol-by-name ("ws2_32.dll" "getprotobyname") ((name :narrow))
  "The protocols by name: a PROTOENT for tcp, udp, icmp or ip, kept in the data page's scratch; else NULL."
  (let ((number (cdr (assoc name '(("ip" . 0) ("icmp" . 1) ("tcp" . 6) ("udp" . 17) ("ipv6" . 41) ("icmpv6" . 58)) :test #'string-equal))))
    (cond ((null number) (w-fail 11004))
          (t (let ((entry (w-allocate 64 t)))
               (w-put-cstring (+ entry 32) (w-octets (string-downcase name)))
               (w-put-u64 entry (+ entry 32)) (w-put-u64 (+ entry 8) (+ entry 24)) (w-put-u64 (+ entry 24) 0)
               (w-put-u32 (+ entry 16) number)
               entry)))))

(define-win32 w-error-mode ("kernel32.dll" "GetErrorMode") () "No error boxes are shown." 3)
(define-win32 w-wer-flags ("kernel32.dll" "WerSetFlags" "WerGetFlags") () "There is no error reporting: S_OK." 0)
(define-win32 w-priority-boost ("kernel32.dll" "SetProcessPriorityBoost") () "Priorities have no effect." 1)
(define-win32 w-thread-context-refused ("kernel32.dll" "GetThreadContext" "SetThreadContext") ()
  "Another thread's registers cannot be had, since it cannot be suspended while it runs (SuspendThread)." (w-fail 5))
(define-win32 w-fail-fast ("kernel32.dll" "RaiseFailFastException") () "End the program at once, as an unhandled exception would."
  (w-exit-process-with #xC0000602))
(define-win32 w-current-peb ("ntdll.dll" "RtlGetCurrentPeb") () "The PEB's address." +w-peb+)
(define-win32 w-time-period ("winmm.dll" "timeBeginPeriod" "timeEndPeriod") () "The timer runs at 1000 Hz anyway: TIMERR_NOERROR." 0)
(define-win32 w-power-notification ("powrprof.dll" "PowerRegisterSuspendResumeNotification") (nil nil result)
  "The machine is not suspended under a program: a handle that hears nothing."
  (w-put-u64 result 1) 0)
(define-win32 w-power-notification-end ("powrprof.dll" "PowerUnregisterSuspendResumeNotification") () "Nothing to stop." 0)
