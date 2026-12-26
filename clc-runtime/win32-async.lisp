;;; -*- mode: lisp; -*-
;;;; Asynchronous I/O of Win32 programs (D152).  Part of the Win32 runtime begun in win32.lisp.  This file has
;;;; statuses, completion ports and overlapped operations; the rest follows, in this order:
;;;;   win32-async-sockets  sockets' operations, AcceptEx and its kind, the AFD poll of tokio and libuv, the pump
;;;;   win32-async-files    ReadFile and WriteFile, and named pipes
;;;;   win32-thread-pool    the thread pool (work, timers, waits, I/O), timer queues and registered waits
;;;;   win32-go             what else Go's runtime asks of the system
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
