;;; -*- mode: lisp; -*-
;;;; Overlapped operations on Win32 programs' sockets (D152; split from win32-async.lisp): sending and receiving,
;;;; AcceptEx, ConnectEx and their kind, WSAIoctl, the AFD poll of tokio and libuv, and the network pump.

(in-package "DJOS-SYSTEM")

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
    (cond ((null socket) (values +w-status-invalid-handle+ 0))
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
          (t +w-status-name-not-found+))))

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
    (cond ((not (and (w-file? afd) (eq (w-file/console afd) :afd))) +w-status-invalid-handle+)
          ((/= code +w-afd-poll+) #xC0000010)
          ((< in-size 32) +w-status-invalid-parameter+)
          (t (let* ((count (w-u32 (+ in 8)))
                    (rows (map-range 0 count
                            (lambda (k)
                              (let* ((at (+ in 16 (* 16 k))) (h (w-u64 at)))
                                (list (w-handle-object h) (w-u32 (+ at 8)) h out)))))
                    (timeout (w-s64 (w-u64 in)))
                    (deadline (and (/= timeout #x7FFFFFFFFFFFFFFF) (w-due timeout))))
               (w-poll-network (remove-if-not #'w-socket? (mapcar #'first rows)))
               (w-begin afd :other 0 (w-afd-poll-try rows) :block block :context context :event event :deadline deadline))))))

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
