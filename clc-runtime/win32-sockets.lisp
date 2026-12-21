;;; -*- mode: lisp; -*-
;;;; win32-sockets.lisp -- WS2_32 for Win32 programs (D151): stream and datagram sockets over IPv4 and IPv6,
;;;; blocking or not, select, WSAPoll and event objects, names and addresses.  Part of the Win32 runtime begun
;;;; in win32.lisp, and its last file: its end puts every function in *W-FUNCTIONS*.
;;;;
;;;; The machine's own addresses are served here, between the sockets of all Win32 programs, whether or not there
;;;; is a network; other addresses by net.lisp.  Not here: overlapped operations and completion ports.
;;;;
;;;; Locks: a call holds its program's (win32-threads.lisp); *W-SOCKET-LOCK* guards what sockets of different
;;;; programs share, and nothing else is taken while it is held; the interface's (net.lisp) comes between.

(in-package "DJOS-SYSTEM")

;;; ---- sockets

(defvar *w-socket-lock* (make-mutex :name "win32 sockets") "Guards *W-PORTS*, listeners' queues, channels and datagrams.")
(defvar *w-ports* '() "The bound sockets of every Win32 program.")
(defvar *w-next-port* 49151 "The last port given to a socket that asked for any.")

(defstruct (w-channel (:conc-name w-channel/) (:constructor make-w-channel ()) (:copier nil))
  "One direction of a stream between two of the machine's sockets."
  (chunks '())                          ; octet vectors sent and not received, oldest first
  (count 0)                             ; their octets
  (ended nil)                           ; true once the sender will send no more
  (broken nil))                         ; true once the receiver has closed

(defconstant +w-channel-bytes+ 65536 "How much a channel holds before its sender waits.")

(defstruct (w-socket (:conc-name w-socket/) (:predicate w-socket?) (:constructor make-w-socket (family stream?)) (:copier nil))
  "A Windows socket.  Addresses are net.lisp's integers.  A connected stream has its two channels, or its TCB; a
listener its queue of connected sockets and, when the network is to reach it, its net.lisp listener."
  (family nil :read-only t)             ; 2: IPv4, 23: IPv6
  (stream? nil :read-only t)            ; else datagrams
  (refs 0)                              ; its handles, in every program
  (state :new)                          ; :NEW, :LISTENING, :CONNECTING, :CONNECTED or :CLOSED
  (address 0) (port 0)                  ; its own; port 0: not bound
  (peer nil) (peer-port 0)
  (in nil) (out nil)                    ; the channels
  (tcb nil)
  (queue '()) (backlog 0)               ; connections to accept; or datagrams, (octets address port)
  (listener nil)
  (open-port? nil)                      ; whether net.lisp's UDP port is open for it
  (ahead nil)                           ; octets received and only peeked at
  (blocking? t) (receive-limit nil) (send-limit nil) ; milliseconds, NIL: none
  (failure 0)                           ; the error that ended an attempt to connect (SO_ERROR)
  (finished? nil)                       ; true once shut down for sending
  (options '())                         ; what setsockopt set: ((level . name) . value)
  (event nil) (mask 0)                  ; WSAEventSelect's event object and what it wants to hear of
  (events 0) (told 0))                  ; what happened since it asked, and what is not said again yet

(defun call-with-sockets (thunk)
  "Call THUNK holding the lock of what the programs' sockets share."
  (if (holding-mutex? *w-socket-lock*) (funcall thunk) (call-with-mutex *w-socket-lock* thunk)))

(defun w-socket-keep (socket)
  "Another handle has SOCKET, which is returned."
  (incf (w-socket/refs socket)) socket)

(defun w-socket-drop (socket)
  "A handle of SOCKET has closed; with the last, the socket does."
  (when (<= (decf (w-socket/refs socket)) 0) (w-socket-close socket)))

(defun w-socket-close (socket)
  "Close SOCKET: its peer sees the end, and its port is free."
  (let ((tcb (w-socket/tcb socket)) (listener (w-socket/listener socket)))
    (call-with-sockets
     (lambda ()
       (setf (w-socket/state socket) :closed *w-ports* (remove socket *w-ports*))
       (when (w-socket/out socket) (setf (w-channel/ended (w-socket/out socket)) t (w-channel/broken (w-socket/in socket)) t))))
    (when (w-socket/stream? socket) (dolist (waiting (w-socket/queue socket)) (w-socket-close waiting)))
    (when (w-socket/open-port? socket) (ignore-errors (udp-close (w-socket/port socket))))
    (when listener (ignore-errors (tcp-unlisten listener)))
    ;; net.lisp waits for the peer to close too, which is nothing to the program
    (when tcb (make-thread (lambda () (ignore-errors (tcp-close tcb))) :name "win32 socket closing"))
    (when *w* (w-notify :sockets))))

(defun w-socket-of (handle)
  "The socket of HANDLE, or NIL with WSAENOTSOCK."
  (let ((object (w-handle-object handle))) (if (w-socket? object) object (w-fail 10038 nil))))

(defun w-socket-fail (code) "Set the error CODE; SOCKET_ERROR." (w-fail code +w-invalid-handle+))

;;; ---- addresses

(defconstant +w-ip6-flag+ (ash 1 128) "What net6.lisp adds to an IPv6 address.")
(defconstant +w-localhost+ #x7F000001 "127.0.0.1.")
(defconstant +w-localhost-6+ (+ (ash 1 128) 1) "::1.")

(defun w-own-address? (address)
  "Whether ADDRESS is this machine's: loopback, or its interface's."
  (or (= address +w-localhost-6+)
      (and (not (ipv6-address? address)) (= (ash address -24) 127))
      (and *interface* (member address (list (network-interface/address *interface*) (network-interface/ip6-link-local *interface*)
                                             (network-interface/ip6-global *interface*)))
           (/= address 0) t)))
(defun w-any-address? (address) "Whether ADDRESS is 0.0.0.0 or ::." (or (= address 0) (= address +w-ip6-flag+)))

(defun w-read-sockaddr (address)
  "The address and port of the SOCKADDR at ADDRESS, or NIL for a family DJOS lacks.  An IPv4 address in IPv6's form
is the IPv4 one."
  (case (u16 (w-read address 2) 0)
    (2 (let ((b (w-read address 8))) (values (be32 b 4) (be16 b 2))))
    (23 (let* ((b (w-read address 24)) (word (loop with n = 0 for i from 8 below 24 do (setq n (+ (* 256 n) (aref b i))) finally (return n))))
          (values (if (= (ash word -32) #xFFFF) (ldb (byte 32 0) word) (+ word +w-ip6-flag+)) (be16 b 2))))))

(defun w-sockaddr (family address port)
  "The octets of the SOCKADDR of FAMILY with ADDRESS, in IPv6's form if it is IPv4's, and PORT."
  (let ((b (make-array (if (= family 2) 16 28) :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u16 b 0 family)
    (put-be16 b 2 port)
    (if (= family 2)
        (put-be32 b 4 (ldb (byte 32 0) address))
        (let ((word (cond ((ipv6-address? address) (ldb (byte 128 0) address)) ((= address 0) 0) (t (+ address (ash #xFFFF 32))))))
          (dotimes (i 16) (setf (aref b (+ 8 i)) (ldb (byte 8 (* 8 (- 15 i))) word)))))
    b))

(defun w-store-sockaddr (socket address port result length)
  "Store the SOCKADDR of ADDRESS and PORT, as SOCKET's family has it, at RESULT, whose size is at LENGTH; zero, or
WSAEFAULT's failure."
  (let ((b (w-sockaddr (w-socket/family socket) address port)))
    (cond ((= result 0) 0)
          ((< (w-u32 length) (length b)) (w-socket-fail 10014))
          (t (w-write result b) (w-put-u32 length (length b)) 0))))

(defun w-parse-address (text family)
  "The address the string TEXT says, of FAMILY (0: either), or NIL."
  (flet ((octet (part) (and (<= 1 (length part) 3) (every #'digit-char-p part) (let ((n (parse-integer part))) (and (< n 256) n)))))
    (cond ((find #\: text) (and (/= family 2) (ignore-errors (parse-ipv6-address (subseq text 0 (position #\% text))))))
          ((= family 23) nil)
          (t (let* ((ends (loop for i = (position #\. text) then (position #\. text :start (1+ i)) while i collect i))
                    (octets (loop for start in (cons 0 (mapcar #'1+ ends)) for end in (append ends (list (length text)))
                                  collect (octet (subseq text start end)))))
               (and (= (length octets) 4) (notany #'null octets) (fold-left (lambda (n o) (+ (* 256 n) o)) 0 octets)))))))

;;; ---- ports

(defun w-port-taken? (stream? port)
  "Whether a socket of this kind has PORT."
  (some (lambda (s) (and (eq (w-socket/stream? s) stream?) (= (w-socket/port s) port))) *w-ports*))

(defun w-bind-socket (socket address port)
  "Give SOCKET its ADDRESS and PORT (0: any that is free): zero, or an error's code."
  (call-with-sockets
   (lambda ()
     (when (= port 0)
       (do () ((and (/= port 0) (not (w-port-taken? (w-socket/stream? socket) port))))
         (setq port (setf *w-next-port* (if (>= *w-next-port* 65535) 49152 (1+ *w-next-port*))))))
     (cond ((/= (w-socket/port socket) 0) 10022)
           ((not (or (w-any-address? address) (w-own-address? address))) 10049)
           ((and (w-port-taken? (w-socket/stream? socket) port) (not (assoc '(#xFFFF . 4) (w-socket/options socket) :test #'equal))) 10048)
           (t (setf (w-socket/address socket) address (w-socket/port socket) port)
              (push socket *w-ports*)
              0)))))

(defun w-bound (socket)
  "Give SOCKET a port if it has none."
  (when (= (w-socket/port socket) 0)
    (w-bind-socket socket (if (= (w-socket/family socket) 2) 0 +w-ip6-flag+) 0)))

(defun w-outside? (socket)
  "Whether the network is to reach the bound SOCKET, if there is one."
  (and *interface* (let ((a (w-socket/address socket))) (or (w-any-address? a) (not (or (= a +w-localhost-6+) (= (ash a -24) 127)))))))

(defun w-open-datagrams (socket)
  "Have net.lisp take datagrams for SOCKET's port, if the network is to reach it."
  (when (and (w-outside? socket) (not (w-socket/open-port? socket)))
    (setf (w-socket/open-port? socket) (and (ignore-errors (udp-open (w-socket/port socket))) t))))

(defun w-listening-socket (stream? address port)
  "The socket of any program that ADDRESS, the machine's own, and PORT reach."
  (find-if (lambda (s) (and (eq (w-socket/stream? s) stream?) (= (w-socket/port s) port)
                            (or (not stream?) (eq (w-socket/state s) :listening))
                            (or (= (w-socket/address s) address)
                                (= (w-socket/address s) +w-ip6-flag+)
                                (and (= (w-socket/address s) 0) (not (ipv6-address? address))))))
           *w-ports*))

;;; ---- what a socket is ready for

(defun w-tcp-code (error)
  "WinSock's number for the reason net.lisp gives for a connection's end."
  (case error (:refused 10061) (:timed-out 10060) ((nil) 0) (t 10054)))

(defun w-settle (socket)
  "Look whether the network has answered SOCKET's attempt to connect."
  (when (eq (w-socket/state socket) :connecting)
    (multiple-value-bind (state error) (tcp-connection-state (w-socket/tcb socket))
      (case state
        (:syn-sent)
        (:closed (setf (w-socket/failure socket) (let ((code (w-tcp-code error))) (if (= code 0) 10061 code))
                       (w-socket/state socket) :new (w-socket/tcb socket) nil))
        (t (setf (w-socket/state socket) :connected))))))

(defun w-datagram? (socket)
  "Whether a datagram waits for SOCKET."
  (or (w-socket/queue socket)
      (and (w-socket/open-port? socket) *interface*
           (call-with-net *interface* (lambda () (gethash (w-socket/port socket) (network-interface/udp *interface*)))))))

(defun w-end? (socket)
  "Whether SOCKET's peer has sent its last, and all of it was received."
  (let ((in (w-socket/in socket)) (tcb (w-socket/tcb socket)))
    (and (null (w-socket/ahead socket))
         (cond (in (and (= (w-channel/count in) 0) (w-channel/ended in)))
               (tcb (call-with-mutex (tcb/lock tcb)
                                     (lambda () (and (= (tcb/buffered tcb) 0) (or (tcb/fin-received tcb) (eq (tcb/state tcb) :closed))))))))))

(defun w-readable? (socket)
  "Whether receiving from SOCKET, or accepting, would give something, an end or a failure at once."
  (w-settle socket)
  (and (or (not (w-socket/stream? socket)) (not (member (w-socket/state socket) '(:connecting :new))))
       (or (eq (w-socket/state socket) :closed)
           (w-socket/ahead socket)
           (if (w-socket/stream? socket)
               (or (w-socket/queue socket)
                   (and (w-socket/listener socket) (tcp-listener-state/queue (w-socket/listener socket)))
                   (and (w-socket/in socket) (or (> (w-channel/count (w-socket/in socket)) 0) (w-channel/ended (w-socket/in socket))))
                   (let ((tcb (w-socket/tcb socket)))
                     (and tcb (call-with-mutex (tcb/lock tcb) (lambda () (%tcp-readable? tcb))))))
               (w-datagram? socket)))
       t))

(defun w-room (socket)
  "How many octets SOCKET takes now; NIL when its connection has ended."
  (let ((out (w-socket/out socket)) (tcb (w-socket/tcb socket)))
    (cond ((or (w-socket/finished? socket) (eq (w-socket/state socket) :closed)) nil)
          (out (if (w-channel/broken out) nil (max 0 (- +w-channel-bytes+ (w-channel/count out)))))
          (tcb (call-with-mutex (tcb/lock tcb)
                                (lambda () (if (member (tcb/state tcb) '(:established :close-wait)) (max 0 (%tcp-room tcb)) nil))))
          (t 0))))

(defun w-writable? (socket)
  "Whether sending on SOCKET would take something or fail at once."
  (w-settle socket)
  (if (w-socket/stream? socket)
      (case (w-socket/state socket) ((:connected :closed) (not (eql (w-room socket) 0))))
      t))

(defun w-from-network? (socket)
  "Whether what SOCKET waits for may come from the network."
  (or (w-socket/tcb socket) (w-socket/listener socket) (w-socket/open-port? socket)))

(defun w-socket-wait (sockets ready? milliseconds)
  "Wait until READY? is true (:DONE), MILLISECONDS (NIL: no limit) pass (:TIMEOUT) or the thread is interrupted
(:INTERRUPTED), handling the network meanwhile when one of SOCKETS is on it."
  (let ((interface *interface*) (block (process-task/block (w-thread/task *w-thread*))))
    (cond ((funcall ready?) :done)
          ((and interface (some #'w-from-network? sockets))
           (w-unlocked
            (lambda ()
              (let ((deadline (and milliseconds (deadline-after (* milliseconds 1000000)))))
                (task-wait block deadline
                           (lambda ()
                             (net-wait ready? (if deadline (min 50 (max 0 (floor (- deadline (monotonic-ns)) 1000000))) 50) interface)))))))
          (t (w-wait-until ready? milliseconds :sockets)))))

;;; ---- starting, making and closing

(define-win32 w-startup ("ws2_32.dll" "WSAStartup") ((version :uint) result) "Say that WinSock is version 2.2."
  (let ((b (make-array 408 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u16 b 0 (min version #x202)) (put-u16 b 2 #x202)
    (replace b (w-octets "WinSock 2.0") :start1 16)
    (replace b (w-octets "Running") :start1 273)
    (w-write result b)
    0))
(define-win32 w-cleanup ("ws2_32.dll" "WSACleanup") () "Nothing to give back." 0)
(define-win32 w-socket-error ("ws2_32.dll" "WSAGetLastError") () "The thread's last error." (w-get-last-error))
(define-win32 w-set-socket-error ("ws2_32.dll" "WSASetLastError") ((code :uint)) "Set the thread's last error." (w-fail code))

(define-win32 w-make-socket ("ws2_32.dll" "socket" "WSASocketW" "WSASocketA") ((family :uint) (type :uint) (protocol :uint))
  "Make a stream (1) or datagram (2) socket over IPv4 or IPv6."
  (let ((type (if (= type 0) (if (= protocol 17) 2 1) type)))
    (cond ((not (member family '(0 2 23))) (w-socket-fail 10047))
          ((not (member type '(1 2))) (w-socket-fail 10044))
          (t (w-add-handle (make-w-socket (if (= family 23) 23 2) (= type 1)))))))
(define-win32 w-close-socket ("ws2_32.dll" "closesocket") (handle) "Close a socket."
  (if (w-socket-of handle) (progn (w-close-handle-value handle) 0) +w-invalid-handle+))

(define-win32 w-bind ("ws2_32.dll" "bind") (handle address) "Give a socket an address and a port."
  (let ((socket (w-socket-of handle)))
    (if (null socket)
        +w-invalid-handle+
        (multiple-value-bind (address port) (w-read-sockaddr address)
          (let ((code (if address (w-bind-socket socket address port) 10047)))
            (cond ((/= code 0) (w-socket-fail code))
                  (t (unless (w-socket/stream? socket) (w-open-datagrams socket)) 0)))))))

(define-win32 w-listen ("ws2_32.dll" "listen") (handle (backlog :uint)) "Take connections to a socket's port."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((not (w-socket/stream? socket)) (w-socket-fail 10045))
          ((or (= (w-socket/port socket) 0) (not (member (w-socket/state socket) '(:new :listening)))) (w-socket-fail 10022))
          (t (let ((backlog (max 1 (min backlog 128))))
               (setf (w-socket/state socket) :listening (w-socket/backlog socket) backlog)
               (when (and (w-outside? socket) (not (w-socket/listener socket)))
                 (setf (w-socket/listener socket) (ignore-errors (tcp-listen (w-socket/port socket) :backlog backlog))))
               0)))))

;;; ---- connecting

(defun w-connect-here (socket address port)
  "Connect SOCKET to the socket of a program here that listens on PORT: zero, or an error's code."
  (call-with-sockets
   (lambda ()
     (let ((listener (w-listening-socket t address port)))
       (cond ((or (null listener) (>= (length (w-socket/queue listener)) (w-socket/backlog listener))) 10061)
             (t (let ((peer (make-w-socket (w-socket/family listener) t)) (there (make-w-channel)) (back (make-w-channel)))
                  (setf (w-socket/out socket) there (w-socket/in socket) back
                        (w-socket/out peer) back (w-socket/in peer) there
                        (w-socket/peer socket) address (w-socket/peer-port socket) port
                        (w-socket/address socket) address
                        (w-socket/address peer) address (w-socket/port peer) port
                        (w-socket/peer peer) address (w-socket/peer-port peer) (w-socket/port socket)
                        (w-socket/state socket) :connected (w-socket/state peer) :connected
                        (w-socket/queue listener) (append (w-socket/queue listener) (list peer)))
                  0)))))))

(defun w-connect-out (socket address port)
  "Connect SOCKET over the network: zero, or an error's code; a socket that does not block is left connecting."
  (let ((tcb (and *interface* (w-unlocked (lambda () (ignore-errors (tcp-connect-start address port)))))))
    (cond ((null tcb) 10051)
          (t (setf (w-socket/tcb socket) tcb (w-socket/state socket) :connecting
                   (w-socket/peer socket) address (w-socket/peer-port socket) port
                   (w-socket/address socket) (tcb/local tcb) (w-socket/port socket) (tcb/local-port tcb))
             (cond ((not (w-socket/blocking? socket)) 10035)
                   (t (w-socket-wait (list socket) (lambda () (w-settle socket) (not (eq (w-socket/state socket) :connecting))) 21000)
                      (case (w-socket/state socket)
                        (:connected 0)
                        (:connecting (ignore-errors (tcp-abort tcb)) (setf (w-socket/state socket) :new (w-socket/tcb socket) nil) 10060)
                        (t (w-socket/failure socket)))))))))

(define-win32 w-connect ("ws2_32.dll" "connect" "WSAConnect") (handle address) "Connect a socket, or say whom its datagrams go to."
  (let ((socket (w-socket-of handle)))
    (if (null socket)
        +w-invalid-handle+
        (multiple-value-bind (address port) (w-read-sockaddr address)
          (w-settle socket)
          (let* ((address (cond ((null address) nil) ((= address 0) +w-localhost+) ((= address +w-ip6-flag+) +w-localhost-6+) (t address)))
                 (code (cond ((null address) 10047)
                             ((not (w-socket/stream? socket))
                              (w-bound socket)
                              (unless (w-own-address? address) (w-open-datagrams socket))
                              (setf (w-socket/peer socket) address (w-socket/peer-port socket) port)
                              0)
                             ((eq (w-socket/state socket) :connected) 10056)
                             ((eq (w-socket/state socket) :connecting) 10037)
                             ((not (eq (w-socket/state socket) :new)) 10022)
                             ((= port 0) 10049)
                             ((w-own-address? address) (w-bound socket) (w-connect-here socket address port))
                             (t (w-connect-out socket address port)))))
            (w-notify :sockets)
            (if (= code 0) 0 (w-socket-fail code)))))))

(defun w-next-connection (listener)
  "Take the oldest connection to the listening socket LISTENER, a new socket; NIL when there is none."
  (or (call-with-sockets (lambda () (pop (w-socket/queue listener))))
      (let ((from (w-socket/listener listener)))
        (when (and from (tcp-listener-state/queue from))
          (let ((tcb (ignore-errors (tcp-accept from :timeout 0))) (socket (make-w-socket (w-socket/family listener) t)))
            (when tcb
              (setf (w-socket/tcb socket) tcb (w-socket/state socket) :connected
                    (w-socket/address socket) (tcb/local tcb) (w-socket/port socket) (tcb/local-port tcb)
                    (w-socket/peer socket) (tcb/remote tcb) (w-socket/peer-port socket) (tcb/remote-port tcb))
              socket))))))

(define-win32 w-accept ("ws2_32.dll" "accept" "WSAAccept") (handle address length) "The next connection to a listening socket, as a new one."
  (let ((listener (w-socket-of handle)))
    (cond ((null listener) +w-invalid-handle+)
          ((not (eq (w-socket/state listener) :listening)) (w-socket-fail 10022))
          (t (let ((connection nil))
               (setf (w-socket/told listener) (logandc2 (w-socket/told listener) 8))
               (when (or (w-readable? listener) (w-socket/blocking? listener))
                 (w-socket-wait (list listener)
                                (lambda () (or (eq (w-socket/state listener) :closed) (setq connection (w-next-connection listener)))) nil))
               (cond ((null connection) (w-socket-fail (if (w-socket/blocking? listener) 10004 10035)))
                     (t (setf (w-socket/blocking? connection) (w-socket/blocking? listener))
                        (when (/= address 0) (w-store-sockaddr connection (w-socket/peer connection) (w-socket/peer-port connection) address length))
                        (w-add-handle connection))))))))

;;; ---- sending and receiving

(defun w-send-some (socket octets start)
  "Send what fits now of OCTETS from START on the stream SOCKET: how many, or NIL when its connection has ended."
  (let ((out (w-socket/out socket)) (tcb (w-socket/tcb socket)))
    (if out
        (call-with-sockets
         (lambda ()
           (let* ((room (w-room socket)) (n (and room (min room (- (length octets) start)))))
             (when (and n (> n 0))
               (setf (w-channel/chunks out) (append (w-channel/chunks out) (list (subseq octets start (+ start n)))))
               (incf (w-channel/count out) n))
             n)))
        (let* ((room (w-room socket)) (n (and room (min room (- (length octets) start)))))
          (cond ((null n) nil)
                ((= n 0) 0)
                (t (handler-case (w-unlocked (lambda () (tcp-write tcb octets :start start :end (+ start n)))) (error () nil))))))))

(defun w-send-stream (socket octets)
  "Send OCTETS on the stream SOCKET, all of them if it blocks: how many went, or SOCKET_ERROR."
  (w-settle socket)
  (if (not (eq (w-socket/state socket) :connected))
      (w-socket-fail 10057)
      (let next ((sent 0))
        (let ((n (if (= sent (length octets)) 0 (w-send-some socket octets sent))))
          (when (and n (> n 0)) (w-notify :sockets))
          (cond ((null n) (w-socket-fail (if (w-socket/finished? socket) 10058 10054)))
                ((= (+ sent n) (length octets)) (+ sent n))
                ((> n 0) (if (w-socket/blocking? socket) (next (+ sent n)) (+ sent n)))
                ((not (w-socket/blocking? socket))
                 (setf (w-socket/told socket) (logandc2 (w-socket/told socket) 2))
                 (if (= sent 0) (w-socket-fail 10035) sent))
                (t (case (w-socket-wait (list socket) (lambda () (w-writable? socket)) (w-socket/send-limit socket))
                     (:done (next sent))
                     (:timeout (w-socket-fail 10060))
                     (t (w-socket-fail 10004)))))))))

(defun w-send-datagram (socket octets address port)
  "Send OCTETS as a datagram from SOCKET to PORT at ADDRESS: how many, or SOCKET_ERROR."
  (w-bound socket)
  (cond ((> (length octets) 65507) (w-socket-fail 10040))
        ((w-own-address? address)
         (call-with-sockets
          (lambda ()
            (let ((there (w-listening-socket nil address port)))
              (when (and there (< (length (w-socket/queue there)) 256))
                (setf (w-socket/queue there)
                      (append (w-socket/queue there) (list (list octets (if (ipv6-address? address) +w-localhost-6+ +w-localhost+) (w-socket/port socket)))))))))
         (w-notify :sockets)
         (length octets))
        ((null *interface*) (w-socket-fail 10051))
        (t (w-open-datagrams socket)
           (cond ((> (length octets) (if (ipv6-address? address) 1452 1472)) (w-socket-fail 10040))
                 ((w-unlocked (lambda () (ignore-errors (udp-send address port octets :source-port (w-socket/port socket))))) (length octets))
                 (t (w-socket-fail 10065))))))

(defun w-send-octets (socket octets &optional address port)
  "Send OCTETS on SOCKET, a datagram to PORT at ADDRESS or to its peer: how many, or SOCKET_ERROR."
  (cond ((w-socket/stream? socket) (w-send-stream socket octets))
        (address (w-send-datagram socket octets address port))
        ((w-socket/peer socket) (w-send-datagram socket octets (w-socket/peer socket) (w-socket/peer-port socket)))
        (t (w-socket-fail 10057))))

(defun w-channel-take (channel count)
  "Up to COUNT octets out of CHANNEL."
  (call-with-sockets
   (lambda ()
     (let* ((n (min count (w-channel/count channel))) (b (make-array n :element-type '(unsigned-byte 8))))
       (let next ((at 0))
         (when (< at n)
           (let* ((chunk (pop (w-channel/chunks channel))) (some (min (- n at) (length chunk))))
             (replace b chunk :start1 at)
             (when (< some (length chunk)) (push (subseq chunk some) (w-channel/chunks channel)))
             (next (+ at some)))))
       (decf (w-channel/count channel) n)
       b))))

(defun w-take-stream (socket count)
  "Up to COUNT octets the stream SOCKET has, none at its end; or an error's code."
  (let ((ahead (w-socket/ahead socket)) (in (w-socket/in socket)) (tcb (w-socket/tcb socket)))
    (cond (ahead (setf (w-socket/ahead socket) (and (< count (length ahead)) (subseq ahead count)))
                 (subseq ahead 0 (min count (length ahead))))
          (in (w-channel-take in count))
          (t (let ((b (make-array (min count 65536) :element-type '(unsigned-byte 8))))
               (handler-case (subseq b 0 (w-unlocked (lambda () (tcp-read tcb b :timeout 1))))
                 (error () (let ((code (w-tcp-code (nth-value 1 (tcp-connection-state tcb))))) (if (= code 0) 10054 code)))))))))

(defun w-take-datagram (socket)
  "The next datagram for SOCKET: its octets, address and port."
  (let ((here (call-with-sockets (lambda () (pop (w-socket/queue socket))))))
    (if here (values-list here) (udp-receive (w-socket/port socket) :timeout 0))))

(defun w-receive-octets (socket count flags)
  "Receive up to COUNT octets from SOCKET with the MSG_ FLAGS: the octets, and a datagram's address and port; or NIL
with the error set."
  (w-settle socket)
  (setf (w-socket/told socket) (logandc2 (w-socket/told socket) 1))
  (cond ((and (w-socket/stream? socket) (not (eq (w-socket/state socket) :connected))) (w-fail 10057 nil))
        ((and (not (w-socket/stream? socket)) (= (w-socket/port socket) 0)) (w-fail 10022 nil))
        (t (let ((how (cond ((w-readable? socket) :done)
                            ((and (not (w-socket/blocking? socket)) (w-from-network? socket) *interface*)
                             (net-poll *interface* 64)
                             (if (w-readable? socket) :done :would-block))
                            ((not (w-socket/blocking? socket)) :would-block)
                            (t (w-socket-wait (list socket) (lambda () (w-readable? socket)) (w-socket/receive-limit socket))))))
             (cond ((eq how :would-block) (w-fail 10035 nil))
                   ((eq how :timeout) (w-fail 10060 nil))
                   ((or (eq how :interrupted) (eq (w-socket/state socket) :closed)) (w-fail 10004 nil))
                   ((w-socket/stream? socket)
                    (let ((octets (w-take-stream socket count)))
                      (w-notify :sockets)
                      (cond ((integerp octets) (w-fail octets nil))
                            (t (when (and (logtest flags 2) (> (length octets) 0))
                                 (setf (w-socket/ahead socket) (concatenate '(vector (unsigned-byte 8)) octets (or (w-socket/ahead socket) '#()))))
                               ;; MSG_WAITALL
                               (if (and (logtest flags 8) (w-socket/blocking? socket) (< 0 (length octets) count))
                                   (let ((more (w-receive-octets socket (- count (length octets)) flags)))
                                     (if more (concatenate '(vector (unsigned-byte 8)) octets more) octets))
                                   octets)))))
                   (t (multiple-value-bind (octets address port) (w-take-datagram socket)
                        (when (logtest flags 2)
                          (call-with-sockets (lambda () (push (list octets address port) (w-socket/queue socket)))))
                        (values octets address port))))))))

(defun w-receive (socket parts flags address length)
  "Receive into PARTS, (address . size) each, with FLAGS, and store a datagram's sender: how many octets, or
SOCKET_ERROR."
  (let ((size (loop for (nil . n) in parts sum n)))
    (multiple-value-bind (octets from port) (w-receive-octets socket size flags)
      (cond ((null octets) +w-invalid-handle+)
            (t (let next ((parts parts) (at 0))
                 (when (and parts (< at (length octets)))
                   (let ((end (min (length octets) (+ at (cdr (first parts))))))
                     (when (< at end) (w-write (car (first parts)) octets at end))
                     (next (rest parts) end))))
               (when (and from (/= address 0)) (w-store-sockaddr socket from port address length))
               (if (> (length octets) size) (w-socket-fail 10040) (length octets)))))))

(defun w-buffers (address count)
  "The WSABUFs at ADDRESS as (address . size)."
  (loop for k below count for at = (+ address (* 16 k)) collect (cons (w-u64 (+ at 8)) (w-u32 at))))
(defun w-buffers-octets (parts)
  "The octets of PARTS, one after another."
  (apply #'concatenate '(vector (unsigned-byte 8)) (loop for (address . size) in parts when (> size 0) collect (w-read address size))))

(define-win32 w-send-call ("ws2_32.dll" "send") (handle buffer (count :uint)) "Send on a connected socket."
  (let ((socket (w-socket-of handle)))
    (if socket (w-send-octets socket (w-buffers-octets (list (cons buffer count)))) +w-invalid-handle+)))
(define-win32 w-send-to ("ws2_32.dll" "sendto") (handle buffer (count :uint) nil address) "Send a datagram to an address."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          (t (multiple-value-bind (address port) (if (= address 0) nil (w-read-sockaddr address))
               (w-send-octets socket (w-buffers-octets (list (cons buffer count))) address port))))))
(define-win32 w-recv ("ws2_32.dll" "recv") (handle buffer (count :uint) (flags :uint)) "Receive; zero at the end."
  (let ((socket (w-socket-of handle)))
    (if socket (w-receive socket (list (cons buffer count)) flags 0 0) +w-invalid-handle+)))
(define-win32 w-recv-from ("ws2_32.dll" "recvfrom") (handle buffer (count :uint) (flags :uint) address length) "Receive, and from whom."
  (let ((socket (w-socket-of handle)))
    (if socket (w-receive socket (list (cons buffer count)) flags address length) +w-invalid-handle+)))

(defun w-sent (n result)
  "WSASend's and WSARecv's answer for N octets, stored at RESULT: zero, or SOCKET_ERROR."
  (cond ((eql n +w-invalid-handle+) n) (t (when (/= result 0) (w-put-u32 result n)) 0)))
(define-win32 w-wsa-send ("ws2_32.dll" "WSASend") (handle buffers (count :uint) result nil overlapped) "Send several buffers."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((/= overlapped 0) (w-socket-fail 10045))
          (t (w-sent (w-send-octets socket (w-buffers-octets (w-buffers buffers count))) result)))))
(define-win32 w-wsa-send-to ("ws2_32.dll" "WSASendTo") (handle buffers (count :uint) result nil address nil overlapped) "Send a datagram."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((/= overlapped 0) (w-socket-fail 10045))
          (t (multiple-value-bind (address port) (if (= address 0) nil (w-read-sockaddr address))
               (w-sent (w-send-octets socket (w-buffers-octets (w-buffers buffers count)) address port) result))))))
(define-win32 w-wsa-recv ("ws2_32.dll" "WSARecv") (handle buffers (count :uint) result flags overlapped) "Receive into several buffers."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((/= overlapped 0) (w-socket-fail 10045))
          (t (w-sent (w-receive socket (w-buffers buffers count) (w-u32 flags) 0 0) result)))))
(define-win32 w-wsa-recv-from ("ws2_32.dll" "WSARecvFrom") (handle buffers (count :uint) result flags address length overlapped)
  "Receive into several buffers, and from whom."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((/= overlapped 0) (w-socket-fail 10045))
          (t (w-sent (w-receive socket (w-buffers buffers count) (w-u32 flags) address length) result)))))

(define-win32 w-shutdown ("ws2_32.dll" "shutdown") (handle (how :uint)) "Say that nothing more will be sent (1, 2)."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((and (w-socket/stream? socket) (not (eq (w-socket/state socket) :connected))) (w-socket-fail 10057))
          (t (when (and (>= how 1) (not (w-socket/finished? socket)))
               (setf (w-socket/finished? socket) t)
               (cond ((w-socket/out socket) (setf (w-channel/ended (w-socket/out socket)) t))
                     ((w-socket/tcb socket) (ignore-errors (tcp-finish (w-socket/tcb socket)))))
               (w-notify :sockets))
             0))))

;;; ---- select, WSAPoll and event objects

(defun w-poll-network (sockets)
  "Handle what the network has for SOCKETS."
  (when (and *interface* (some #'w-from-network? sockets)) (net-poll *interface* 64)))

(defun w-read-set (address)
  "The handles in the fd_set at ADDRESS."
  (if (= address 0) '() (loop for k below (min 64 (w-u32 address)) collect (w-u64 (+ address 8 (* 8 k))))))
(define-win32 w-select ("ws2_32.dll" "select") (nil readers writers failed limit) "Wait until one of some sockets is ready, and keep in the sets those that are."
  (let* ((sets (mapcar #'w-read-set (list readers writers failed)))
         (sockets (mapcar (lambda (set) (mapcar #'w-handle-object set)) sets))
         (all (apply #'append sockets)) (ready '())
         (milliseconds (and (/= limit 0) (+ (* 1000 (w-s32 (w-u32 limit))) (ceiling (w-s32 (w-u32 (+ limit 4))) 1000)))))
    (flet ((look ()
             (setq ready (loop for set in sets for objects in sockets
                               for ready? in (list #'w-readable? #'w-writable? (lambda (s) (w-settle s) (/= (w-socket/failure s) 0)))
                               collect (loop for handle in set for s in objects when (funcall ready? s) collect handle)))
             (some #'identity ready)))
      (cond ((null all) (w-socket-fail 10022))
            ((notevery #'w-socket? all) (w-socket-fail 10038))
            (t (w-poll-network all)
               (let ((how (w-socket-wait all #'look milliseconds)))
                 (cond ((eq how :interrupted) (w-socket-fail 10004))
                       (t (loop for address in (list readers writers failed) for handles in ready
                                unless (= address 0)
                                  do (w-put-u32 address (length handles))
                                     (loop for handle in handles for at from (+ address 8) by 8 do (w-put-u64 at handle)))
                          (loop for handles in ready sum (length handles))))))))))
(define-win32 w-in-set ("ws2_32.dll" "__WSAFDIsSet") (handle set) "Whether an fd_set has a socket." (w-truth (member handle (w-read-set set))))

(define-win32 w-wsa-poll ("ws2_32.dll" "WSAPoll") (entries (count :uint) (limit :int)) "Wait until something wanted of some sockets happens."
  (let* ((rows (loop for k below count for b = (w-read (+ entries (* 16 k)) 16) collect (list (w-handle-object (u64 b 0)) (u16 b 8))))
         (sockets (remove-if-not #'w-socket? (mapcar #'first rows))) (answers '()))
    (flet ((look ()
             (setq answers
                   (loop for (s wanted) in rows
                         collect (cond ((not (w-socket? s)) 4)
                                       (t (logior (if (w-readable? s) (logand wanted #x300) 0)
                                                  (if (w-writable? s) (logand wanted #x10) 0)
                                                  (if (/= (w-socket/failure s) 0) 3 0)
                                                  (if (w-end? s) 2 0))))))
             (some #'plusp answers)))
      (w-poll-network sockets)
      (cond ((eq (w-socket-wait sockets #'look (and (>= limit 0) limit)) :interrupted) (w-socket-fail 10004))
            (t (loop for answer in answers for at from (+ entries 10) by 16 do (w-put-u16 at answer))
               (count-if #'plusp answers))))))

(define-win32 w-make-socket-event ("ws2_32.dll" "WSACreateEvent") () "Make a manual-reset event." (w-add-handle (list :event nil t)))
(define-win32 w-close-socket-event ("ws2_32.dll" "WSACloseEvent") (handle) "Close an event." (if (w-object-of handle :event) (progn (w-close-handle-value handle) 1) 0))
(define-win32 w-set-socket-event ("ws2_32.dll" "WSASetEvent") () "Signal an event." (w-set-event))
(define-win32 w-reset-socket-event ("ws2_32.dll" "WSAResetEvent") () "Reset an event." (w-reset-event))
(define-win32 w-wait-for-socket-events ("ws2_32.dll" "WSAWaitForMultipleEvents") () "Wait for one or all of several events." (w-wait-for-multiple-objects))

(defun w-note-events (socket)
  "Record what has happened to SOCKET that its event object wants to hear of, and signal that."
  (let* ((connecting? (eq (w-socket/state socket) :connecting)) (end? (progn (w-settle socket) (w-end? socket)))
         (now (logior (if (and (w-readable? socket) (not end?)) (if (eq (w-socket/state socket) :listening) 8 1) 0)
                      (if (and (w-writable? socket) (not (eq (w-socket/state socket) :closed))) 2 0)
                      (if (and connecting? (not (eq (w-socket/state socket) :connecting))) 16 0)
                      (if end? 32 0)))
         (new (logandc2 (logand now (w-socket/mask socket)) (w-socket/told socket))))
    (when (/= new 0)
      (setf (w-socket/events socket) (logior (w-socket/events socket) new)
            (w-socket/told socket) (logior (w-socket/told socket) new))
      (w-signal-event (w-socket/event socket)))))

(defun w-check-socket-events (event)
  "Look at the sockets that signal EVENT (W-SIGNALED?)."
  (let ((sockets (remove :closed (fourth event) :key #'w-socket/state)))
    (setf (fourth event) sockets)
    (w-poll-network sockets)
    (mapc #'w-note-events sockets)))

(define-win32 w-event-select ("ws2_32.dll" "WSAEventSelect") (handle event (mask :uint)) "Have an event signalled by what happens to a socket, which blocks no more."
  (let ((socket (w-socket-of handle)) (object (and (/= event 0) (w-handle-object event))))
    (cond ((null socket) +w-invalid-handle+)
          ((and (/= mask 0) (not (and (consp object) (eq (first object) :event)))) (w-socket-fail 10022))
          (t (let ((old (w-socket/event socket))) (when old (setf (fourth old) (remove socket (fourth old)))))
             (setf (w-socket/mask socket) mask (w-socket/events socket) 0 (w-socket/told socket) 0 (w-socket/blocking? socket) nil
                   (w-socket/event socket) (and (/= mask 0) object))
             (when (/= mask 0)
               (unless (nthcdr 3 object) (setf (cdr (last object)) (list '())))
               (push socket (fourth object)))
             0))))
(define-win32 w-network-events ("ws2_32.dll" "WSAEnumNetworkEvents") (handle event result) "Store what happened to a socket, and reset its event."
  (let ((socket (w-socket-of handle)) (b (make-array 44 :element-type '(unsigned-byte 8) :initial-element 0)))
    (cond ((null socket) +w-invalid-handle+)
          (t (when (w-socket/event socket) (w-note-events socket))
             (when (/= event 0) (let ((object (w-object-of event :event))) (when object (setf (second object) nil))))
             (put-u32 b 0 (w-socket/events socket))
             (when (logtest (w-socket/events socket) 16) (put-u32 b (+ 4 (* 4 4)) (w-socket/failure socket)))
             (setf (w-socket/events socket) 0)
             (w-write result b)
             0))))

;;; ---- settings

(define-win32 w-ioctl-socket ("ws2_32.dll" "ioctlsocket") (handle (command :uint) argument) "FIONBIO: whether a socket blocks; FIONREAD: what it has."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((= command #x8004667E) (setf (w-socket/blocking? socket) (= (w-u32 argument) 0)) 0)
          ((= command #x4004667F)
           (w-poll-network (list socket))
           (w-put-u32 argument (cond ((w-socket/queue socket) (if (w-socket/stream? socket) 0 (length (first (first (w-socket/queue socket))))))
                                     (t (+ (length (w-socket/ahead socket))
                                           (cond ((w-socket/in socket) (w-channel/count (w-socket/in socket)))
                                                 ((w-socket/tcb socket) (tcb/buffered (w-socket/tcb socket)))
                                                 (t 0))))))
           0)
          ((= command #x40047307) (w-put-u32 argument 1) 0)
          (t (w-socket-fail 10022)))))
(define-win32 w-wsa-ioctl ("ws2_32.dll" "WSAIoctl") (handle (command :uint) in nil out nil result) "Keep-alive's times are taken as they are; ioctlsocket's commands; no extensions."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((= command #x98000004) (when (/= result 0) (w-put-u32 result 0)) 0)
          ((= command #x8004667E) (setf (w-socket/blocking? socket) (= (w-u32 in) 0)) 0)
          ((= command #x4004667F) (w-put-u32 out (length (w-socket/ahead socket))) 0)
          (t (w-socket-fail 10022)))))

(define-win32 w-set-option ("ws2_32.dll" "setsockopt") (handle (level :uint) (name :uint) value (length :uint))
  "Set an option; the time limits and SO_REUSEADDR have an effect."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          (t (let ((n (cond ((>= length 4) (w-u32 value)) ((> length 0) (aref (w-read value 1) 0)) (t 0))) (key (cons level name)))
               (when (= level #xFFFF)
                 (case name
                   (#x1006 (setf (w-socket/receive-limit socket) (and (/= n 0) n)))
                   (#x1005 (setf (w-socket/send-limit socket) (and (/= n 0) n)))))
               (setf (w-socket/options socket) (remove key (w-socket/options socket) :key #'car :test #'equal))
               (unless (and (= n 0) (equal key '(#xFFFF . 4))) (push (cons key n) (w-socket/options socket))))
             0))))
(define-win32 w-get-option ("ws2_32.dll" "getsockopt") (handle (level :uint) (name :uint) result length) "An option's value: what was set, or the usual."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          (t (w-settle socket)
             (let ((n (or (and (= level #xFFFF)
                               (case name
                                 (#x1007 (prog1 (w-socket/failure socket) (setf (w-socket/failure socket) 0)))
                                 (#x1008 (if (w-socket/stream? socket) 1 2))
                                 (2 (if (eq (w-socket/state socket) :listening) 1 0))))
                          (cdr (assoc (cons level name) (w-socket/options socket) :test #'equal))
                          (if (and (= level #xFFFF) (member name '(#x1001 #x1002))) +w-channel-bytes+ 0))))
               (cond ((>= (w-u32 length) 4) (w-put-u32 result n) (w-put-u32 length 4))
                     (t (w-put-u8 result n) (w-put-u32 length 1))))
             0))))

(define-win32 w-socket-name ("ws2_32.dll" "getsockname") (handle result length) "A socket's own address."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((= (w-socket/port socket) 0) (w-socket-fail 10022))
          (t (w-store-sockaddr socket (w-socket/address socket) (w-socket/port socket) result length)))))
(define-win32 w-peer-name ("ws2_32.dll" "getpeername") (handle result length) "The address a socket is connected to."
  (let ((socket (w-socket-of handle)))
    (cond ((null socket) +w-invalid-handle+)
          ((or (null (w-socket/peer socket)) (member (w-socket/state socket) '(:connecting))) (w-socket-fail 10057))
          (t (w-store-sockaddr socket (w-socket/peer socket) (w-socket/peer-port socket) result length)))))

;;; ---- byte order and the text of addresses

(defun w-swap (n octets) "The number of N's OCTETS in the other order." (loop with r = 0 for i below octets do (setq r (+ (* 256 r) (ldb (byte 8 (* 8 i)) n))) finally (return r)))
(define-win32 w-swap-long ("ws2_32.dll" "htonl" "ntohl") ((n :uint)) "The four octets in the other order." (w-swap n 4))
(define-win32 w-swap-short ("ws2_32.dll" "htons" "ntohs") ((n :uint)) "The two octets in the other order." (w-swap (logand n #xFFFF) 2))
(define-win32 w-inet-addr ("ws2_32.dll" "inet_addr") ((text :narrow)) "An IPv4 address, or INADDR_NONE."
  (let ((address (w-parse-address (or text "") 2))) (if address (w-swap address 4) #xFFFFFFFF)))
(define-win32 w-inet-ntoa ("ws2_32.dll" "inet_ntoa") ((address :uint)) "An IPv4 address' text, in the thread's strerror buffer."
  (let ((at (+ (w-thread/teb *w-thread*) +w-thread-strerror+))) (w-put-cstring at (w-octets (ip-address-string (w-swap address 4)))) at))
(define-win32-both w-inet-pton ("ws2_32.dll" ("inet_pton") ("InetPtonW")) ((family :uint) (text :text) result) "Store the address a text says; zero when it says none."
  (let ((address (w-parse-address (or text "") family)))
    (cond ((not (member family '(2 23))) (w-socket-fail 10047))
          ((null address) 0)
          (t (let ((b (w-sockaddr family address 0))) (if (= family 2) (w-write result b 4 8) (w-write result b 8 24))) 1))))
(define-win32-both w-inet-ntop ("ws2_32.dll" ("inet_ntop") ("InetNtopW")) ((family :uint) address buffer size) "An address' text."
  (let* ((value (if (= family 2)
                    (be32 (w-read address 4) 0)
                    (let ((b (w-read address 16)) (n 1)) (dotimes (i 16 n) (setq n (+ (* 256 n) (aref b i)))))))
         (text (ip-address-string value)))
    (cond ((not (member family '(2 23))) (w-fail 10047))
          ((>= (length text) size) (w-fail 87))
          (t (w-put-text buffer text wide?) buffer))))

;;; ---- names

(defparameter +w-services+ '(("echo" . 7) ("ftp" . 21) ("ssh" . 22) ("telnet" . 23) ("smtp" . 25) ("domain" . 53) ("http" . 80) ("pop3" . 110)
                             ("ntp" . 123) ("imap" . 143) ("ldap" . 389) ("https" . 443))
  "The services whose names are known, and their ports.")
(defun w-service-port (text)
  "The port the string TEXT, a number or a service's name, says; NIL for none."
  (cond ((or (null text) (string= text "")) 0)
        ((every #'digit-char-p text) (let ((n (parse-integer text))) (and (< n 65536) n)))
        (t (cdr (assoc text +w-services+ :test #'string-equal)))))

(defun w-machine-name () "This machine's name." (or (ignore-errors (machine-instance)) "djos"))

(defun w-host-addresses (name family)
  "The addresses of the host NAME of FAMILY (0: IPv4, or else IPv6)."
  (let ((literal (w-parse-address name family)))
    (cond (literal (list literal))
          ((or (string-equal name "localhost") (and (null *interface*) (string-equal name (w-machine-name))))
           (list (if (= family 23) +w-localhost-6+ +w-localhost+)))
          ((null *interface*) '())
          ((string-equal name (w-machine-name)) (list (network-interface/address *interface*)))
          (t (flet ((ask (type)
                      (w-unlocked (lambda ()
                                    (ignore-errors (multiple-value-bind (address all) (resolve-host name :type type)
                                                     (and address (if (consp all) all (list address)))))))))
               (or (and (/= family 23) (ask 1)) (and (/= family 2) (ipv6-configured? *interface*) (ask 28))))))))

(define-win32-both w-get-address-info ("ws2_32.dll" ("getaddrinfo") ("GetAddrInfoW")) ((name :text) (service :text) hints result)
  "Store a list of ADDRINFOs, one block of the program's heap, for a host and a service: zero, or an error."
  (destructuring-bind (flags family type protocol) (if (= hints 0) '(0 0 0 0) (loop for at from hints by 4 repeat 4 collect (w-u32 at)))
    (let* ((port (w-service-port service))
           (addresses (cond (name (if (and (logtest flags 4) (null (w-parse-address name 0))) '() (w-host-addresses name family)))
                            ((logtest flags 1) (list (if (= family 23) +w-ip6-flag+ 0)))
                            (t (list (if (= family 23) +w-localhost-6+ +w-localhost+)))))
           (code (cond ((not (member family '(0 2 23))) 10047) ((null port) 10109) ((and (null name) (null service)) 11001) ((null addresses) 11001) (t 0))))
      (cond ((/= code 0) (w-put-u64 result 0) (w-fail code code))
            (t (let* ((canonical (and (logtest flags 2) name)) (unit (w-unit wide?)) (size 80) (n (length addresses))
                      (block (w-allocate (+ (* size n) (* unit (1+ (length canonical)))) t)))
                 (loop for address in addresses for k from 0 for at = (+ block (* size k))
                       for v6? = (or (= family 23) (ipv6-address? address))
                       for sockaddr = (w-sockaddr (if v6? 23 2) address port)
                       do (loop for word in (list 0 (if v6? 23 2) type protocol) for o from 0 by 4 do (w-put-u32 (+ at o) word))
                          (w-put-u64 (+ at 16) (length sockaddr))
                          (w-put-u64 (+ at 24) (if (and canonical (= k 0)) (+ block (* size n)) 0))
                          (w-put-u64 (+ at 32) (+ at 48))
                          (w-put-u64 (+ at 40) (if (= k (1- n)) 0 (+ at size)))
                          (w-write (+ at 48) sockaddr))
                 (when canonical (w-put-text (+ block (* size n)) canonical wide?))
                 (w-put-u64 result block)
                 0))))))
(define-win32 w-free-address-info ("ws2_32.dll" "freeaddrinfo" "FreeAddrInfoW") (block) "Free getaddrinfo's list." (w-free block) 0)

(define-win32-both w-get-name-info ("ws2_32.dll" ("getnameinfo") ("GetNameInfoW")) (address nil host (host-size :uint) service (service-size :uint))
  "The text of an address and a port, in numbers."
  (multiple-value-bind (value port) (w-read-sockaddr address)
    (if (null value)
        10047
        (let ((host-text (ip-address-string value)) (service-text (format nil "~D" port)))
          (cond ((or (and (/= host 0) (> host-size 0) (>= (length host-text) host-size))
                     (and (/= service 0) (> service-size 0) (>= (length service-text) service-size)))
                 122)
                (t (when (and (/= host 0) (> host-size 0)) (w-put-text host host-text wide?))
                   (when (and (/= service 0) (> service-size 0)) (w-put-text service service-text wide?))
                   0))))))
(define-win32-both w-get-host-name ("ws2_32.dll" ("gethostname") ("GetHostNameW")) (buffer (size :uint)) "This machine's name."
  (let ((name (w-machine-name))) (if (< (length name) size) (progn (w-put-text buffer name wide?) 0) (w-socket-fail 10014))))

(define-win32 w-get-host-by-name ("ws2_32.dll" "gethostbyname") ((name :narrow)) "A HOSTENT with a host's IPv4 addresses, in a block that stays."
  (let ((addresses (w-host-addresses (or name (w-machine-name)) 2)))
    (cond ((null addresses) (w-fail 11001))
          (t (let* ((n (length addresses)) (block (w-allocate (+ 48 (* 12 n)) t)) (list (+ block 32)) (words (+ list (* 8 (1+ n)))))
               (w-put-u64 block (w-allocate-string (or name (w-machine-name))))
               (w-put-u64 (+ block 8) (+ list (* 8 n))) ; no aliases: the list's end
               (w-put-u16 (+ block 16) 2) (w-put-u16 (+ block 18) 4)
               (w-put-u64 (+ block 24) list)
               (loop for address in addresses for k from 0
                     do (w-put-u64 (+ list (* 8 k)) (+ words (* 4 k))) (w-put-u32 (+ words (* 4 k)) (w-swap address 4)))
               block)))))
(define-win32 w-get-service-by-name ("ws2_32.dll" "getservbyname") ((name :narrow) (protocol :narrow)) "A SERVENT, in a block that stays."
  (let ((entry (assoc (or name "") +w-services+ :test #'string-equal)))
    (cond ((null entry) (w-fail 11004))
          (t (let ((block (w-allocate 48 t)))
               (w-put-u64 block (w-allocate-string (car entry)))
               (w-put-u64 (+ block 8) (+ block 40))
               (w-put-u64 (+ block 16) (w-allocate-string (or protocol "tcp")))
               (w-put-u16 (+ block 24) (w-swap (cdr entry) 2))
               block)))))

;;; ---- the table: a later entry of a name is the one a program gets (W-SYSTEM-MODULES)

(setq *w-functions* (coerce (append +w-functions+ +w-gui-functions+ (reverse *w-more-functions*)) 'vector))
