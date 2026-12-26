;;; -*- mode: lisp; -*-
;;;; ReadFile and WriteFile, overlapped or not, and named pipes (D152; split from win32-async.lisp).

(in-package "DJOS-SYSTEM")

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
                     ((or end (<= (w-file/refs file) 0)) +w-status-pipe-broken+)
                     (t nil))))
            ((w-file/console file) (let ((v (w-handle-read file count))) (values 0 (length v) (lambda () (when (> (length v) 0) (w-write buffer v))))))
            (t (when offset (setf (w-file/position file) offset))
               (let ((v (w-file-read file count)))
                 (if (and (= (length v) 0) (> count 0))
                     +w-status-end-of-file+
                     (values 0 (length v) (lambda () (w-write buffer v))))))))))

(defun w-file-write-try (file octets offset)
  "A function that writes OCTETS to FILE at OFFSET (NIL: its position), to a pipe as room comes."
  (let ((done 0))
    (lambda ()
      (let ((data (w-file/data file)))
        (cond ((w-socket? data) (funcall (w-send-try data octets)))
              ((pipe? data)
               (let ((n (pipe-put data octets done)))
                 (cond ((null n) +w-status-pipe-broken+)
                       (t (incf done n) (when (> n 0) (pipe-wake data)) (if (>= done (length octets)) (values 0 done) nil)))))
              (t (when offset (setf (w-file/position file) offset))
                 (let ((n (w-file-write file octets))) (if (< n 0) +w-status-access-denied+ (values 0 n)))))))))

(define-win32 w-read-file ("kernel32.dll" "ReadFile") (handle buffer (count :uint) result overlapped)
  "Read bytes at a file's position or the OVERLAPPED's offset, from a pipe, a socket or the console; zero bytes and
success at the end of a file read at its position, ERROR_HANDLE_EOF overlapped, and error 109 at the end of a pipe."
  (let ((object (w-handle-object handle)))
    (cond ((w-socket? object)
           (multiple-value-bind (status bytes) (w-socket-operation handle overlapped 0 :in (lambda (socket) (w-receive-try socket (list (cons buffer count)) 0 0 0)))
             (w-overlapped-result (if (= status +w-status-invalid-connection+) +w-status-pipe-broken+ status) bytes result)))
          ((not (w-file? object)) (w-fail 6))
          ((/= overlapped 0)
           (let ((status (w-begin object :in overlapped (w-file-read-try object buffer count (and (null (w-file/console object)) (w-file-offset overlapped))))))
             (when (= status +w-status-pending+) (w-put-when result 0))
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
    (flet ((try () (case (w-socket/state pipe) (:connected 0) (:listening nil) (t +w-status-pipe-disconnected+))))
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
