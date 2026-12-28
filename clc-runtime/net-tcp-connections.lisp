;;; -*- mode: lisp; -*-
;;; TCP for its users (D44, D102), over net-tcp.lisp: TCP-CONNECT, TCP-WRITE, TCP-READ, TCP-CLOSE,
;;; TCP-LISTEN and TCP-ACCEPT, what becomes of connections in a saved image, and binary streams over connections.

(in-package "DJOS-SYSTEM")

(define-condition tcp-timeout (simple-error)
  ()
  (:documentation "The peer of a TCP connection did not answer, send or take data in time.  An HTTP client must tell it from
a connection that was closed: only then may it send its request again."))

(defun tcp-check (tcb)
  "Signal any recorded connection failure on TCB with the remote address, port and reason."
  (let ((error (tcb/error tcb)))
    (when error
      (error (if (eq error :timed-out) 'tcp-timeout 'simple-error)
             :format-control "TCP connection to ~A:~D ~A."
             :format-arguments (list (ip-address-string (tcb/remote tcb)) (tcb/remote-port tcb)
                                     (case error (:refused "refused") (:reset "reset by the peer") (:timed-out "timed out")
                                       (:lost "was open when the system was saved, and is lost")
                                       (t (string-downcase (string error)))))))))

(defun forget-network ()
  "Called when an image starts, before *INTERFACE* is forgotten: the connections and listeners of the boot that
saved it are over (D205).  Whoever still holds one gets an error at once, or the end of a TCP-CLOSE, and
the NIC, whose memory is no longer its own, is left alone.  No other thread runs yet."
  (let ((interface *interface*))
    (when interface
      (dolist (tcb (network-interface/tcp interface))
        (setf (tcb/state tcb) :closed (tcb/error tcb) :lost
              (tcb/unacked tcb) '() (tcb/outgoing tcb) '()))
      (dolist (listener (network-interface/listeners interface))
        (setf (tcp-listener-state/open listener) nil (tcp-listener-state/queue listener) '()))
      (setf (network-interface/tcp interface) '() (network-interface/listeners interface) '()
            (network-interface/timer interface) nil (network-interface/lost interface) t))))

(defun tcp-connect-start (host port)
  "Begins TCP-CONNECT: the connection, whose state is :SYN-SENT until the peer answers."
  (call-with-net (current-interface) (lambda ()
    (let* ((interface (current-interface)) (remote (host-address host))
           (tcb (make-tcb interface (%tcp-local-port interface) remote port))
           (iss (logand (* 4 (read-tsc)) #xFFFFFFFF)))
      (setf (tcb/snd-una tcb) iss (tcb/snd-nxt tcb) iss (tcb/state tcb) :syn-sent
            (tcb/local tcb) (ip-source-address interface remote))
      (%tcp-register tcb)
      (call-with-tcp tcb (lambda () (%tcp-transmit tcb +tcp-syn+ #() (tcp-syn-options remote t))))
      tcb))))

(defun tcp-connect (host port &key (timeout 10))
  "Opens a TCP connection to PORT on HOST (a host name, or an IPv4 or IPv6 address as a string or an integer);
the connection, or an error if it is refused or not answered within TIMEOUT seconds."
  (call-with-net (current-interface) (lambda ()
    (let ((tcb (tcp-connect-start host port)))
      (net-wait (lambda () (not (eq (tcp-connection-state tcb) :syn-sent))) (* 1000 timeout) (tcb/interface tcb))
      (call-with-tcp tcb
        (lambda ()
          (when (eq (tcb/state tcb) :syn-sent) (%tcp-end tcb :timed-out))
          (tcp-check tcb)))
      tcb))))

(defun %tcp-room (tcb)
  "With TCB locked, check for closure and return the space for the next segment."
  (tcp-check tcb)
  (unless (member (tcb/state tcb) '(:established :close-wait))
    (error "TCP connection is closing: no more data can be sent."))
  (if (< (length (tcb/unacked tcb)) 256)
      (- (min (tcb/snd-wnd tcb) (tcb/cwnd tcb)) (seq- (tcb/snd-nxt tcb) (tcb/snd-una tcb)))
      0))

(defun tcp-write (tcb data &key (start 0) (end (length data)) (timeout 30))
  "Sends the bytes of DATA from START to END on the connection TCB, as the peer's window allows;
returns the number of bytes, once all of them are sent (not necessarily acknowledged)."
  (let next ((i start))
    (if (>= i end) (- end start)
        (let ((n (call-with-tcp tcb
                   (lambda ()
                     (let ((n (min (tcb/mss tcb) (- end i) (%tcp-room tcb))))
                       (when (plusp n)
                         (%tcp-transmit tcb (logior +tcp-ack+ (if (= (+ i n) end) +tcp-psh+ 0))
                                        (subseq data i (+ i n)))
                         n))))))
          (cond (n (net-poll (tcb/interface tcb)) (next (+ i n)))
                ((net-wait (lambda () (call-with-tcb-lock tcb (lambda () (plusp (%tcp-room tcb)))))
                           (* 1000 timeout) (tcb/interface tcb))
                 (next i))
                (t (error 'tcp-timeout :format-control "TCP connection to ~A:~D: the peer's window stayed closed."
                                       :format-arguments (list (ip-address-string (tcb/remote tcb)) (tcb/remote-port tcb)))))))))

(defun tcp-read (tcb buffer &key (start 0) (end (length buffer)) (timeout 30))
  "Reads into BUFFER from START to END what the connection TCB has received, waiting up to TIMEOUT
seconds for the first byte; returns the number of bytes read, 0 at the end of the stream.
Signals TCP-TIMEOUT if none comes, or an error on a connection failure after buffered data has been consumed."
  (let ((deadline (+ (get-internal-real-time) (* 1000 timeout))))
    (let next ()
      (or (call-with-tcp tcb (lambda () (%tcp-read-ready tcb buffer start end)))
          (if (net-wait (lambda () (call-with-tcb-lock tcb (lambda () (%tcp-readable? tcb))))
                        (- deadline (get-internal-real-time)) (tcb/interface tcb))
              (next)
              (error 'tcp-timeout :format-control "TCP connection to ~A:~D: nothing received in ~D seconds."
                                  :format-arguments (list (ip-address-string (tcb/remote tcb)) (tcb/remote-port tcb)
                                                          timeout)))))))

(defun %tcp-readable? (tcb)
  "With TCB locked, check for queued data, EOF or failure."
  (or (plusp (tcb/buffered tcb)) (tcb/fin-received tcb) (eq (tcb/state tcb) :closed)))

(defun %tcp-read-ready (tcb buffer start end)
  "Consume buffered data inside CALL-WITH-TCP, returning NIL if another reader got there first."
  (when (%tcp-readable? tcb)
    (when (zerop (tcb/buffered tcb)) (tcp-check tcb))
    (let ((i start))
      (do () ((not (and (< i end) (tcb/chunks tcb))))
        (let* ((chunk (first (tcb/chunks tcb)))
               (bytes (car chunk)) (from (cdr chunk))
               (n (min (- end i) (- (length bytes) from))))
          (replace buffer bytes :start1 i :end1 (+ i n) :start2 from)
          (setq i (+ i n))
          (if (= (+ from n) (length bytes))
              (unless (setf (tcb/chunks tcb) (rest (tcb/chunks tcb)))
                (setf (tcb/chunks-tail tcb) nil))
              (setf (cdr chunk) (+ from n)))))
      (setf (tcb/buffered tcb) (- (tcb/buffered tcb) (- i start)))
      ;; a window that was nearly shut and has opened again is announced
      (when (and (< (tcb/advertised tcb) (* 2 (tcb/mss tcb))) (>= (tcp-window tcb) (* 2 (tcb/mss tcb)))
                 (not (eq (tcb/state tcb) :closed)))
        (%tcp-ack tcb))
      (- i start))))

(defun tcp-finish (tcb)
  "Says on the connection TCB that no more data will be sent (FIN), after the data already sent; what the peer
sends can still be read."
  (call-with-net (tcb/interface tcb) (lambda ()
    (call-with-tcp tcb
      (lambda ()
        (when (and (member (tcb/state tcb) '(:established :close-wait)) (not (tcb/fin-sent tcb)))
          (setf (tcb/fin-sent tcb) t)
          (%tcp-transmit tcb (logior +tcp-fin+ +tcp-ack+) #())
          (%tcp-update-state tcb)))))))

(defun tcp-close (tcb &key (timeout 5))
  "Closes the connection TCB: sends FIN after the data already sent and waits up to TIMEOUT seconds for
the peer to acknowledge it and close too (data still arriving meanwhile is dropped); after that the
connection is reset.  Returns T."
  (call-with-net (tcb/interface tcb) (lambda ()
    (tcp-finish tcb)
    (net-wait (lambda ()
                 (call-with-tcb-lock tcb
                   (lambda ()
                     (setf (tcb/chunks tcb) nil (tcb/chunks-tail tcb) nil (tcb/buffered tcb) 0)
                     (eq (tcb/state tcb) :closed))))
               (* 1000 timeout) (tcb/interface tcb))
    (tcp-abort tcb))))

(defun tcp-abort (tcb)
  "Resets the connection TCB at once."
  (call-with-net (tcb/interface tcb) (lambda ()
    (call-with-tcp tcb
      (lambda ()
        (unless (eq (tcb/state tcb) :closed)
          (%tcp-output tcb +tcp-rst+ (tcb/snd-nxt tcb) #())
          (%tcp-end tcb nil))))
    t)))

(defun tcp-connection-state (tcb)
  "The state of the connection TCB, a keyword, and why it ended, if it has."
  (call-with-tcb-lock tcb (lambda () (values (tcb/state tcb) (tcb/error tcb)))))

(defun tcp-connection-peer (tcb)
  "The address (a dotted-quad string) and port of the other end of the connection TCB."
  (values (ip-address-string (tcb/remote tcb)) (tcb/remote-port tcb)))

(defun tcp-listen (port &key (backlog 16))
  "Listens for TCP connections to PORT on the interface; a listener for TCP-ACCEPT.  At most BACKLOG
connections wait to be accepted (half-open ones included); TCP-UNLISTEN stops listening."
  (call-with-net (current-interface) (lambda ()
    (let ((interface (current-interface)))
      (unless (and (integerp port) (< 0 port 65536)) (error "~S is not a TCP port." port))
      (when (find port (network-interface/listeners interface) :key #'tcp-listener-state/port)
        (error "TCP port ~D is already listened on." port))
      (let ((listener (make-listener interface port (max 1 backlog))))
        (setf (network-interface/listeners interface) (cons listener (network-interface/listeners interface)))
        listener)))))

(defun tcp-accept (listener &key timeout)
  "The oldest connection to LISTENER not yet accepted, waiting for one up to TIMEOUT seconds (NIL:
for ever); NIL when the time passes.  The peer may already have closed or reset the connection: what
it sent can still be read."
  (call-with-net (tcp-listener-state/interface listener) (lambda ()
    (let ((interface (tcp-listener-state/interface listener))
          (deadline (and timeout (+ (get-internal-real-time) (* 1000 timeout)))))
      (do () ((tcp-listener-state/queue listener))
        (unless (tcp-listener-state/open listener) (error "The TCP listener on port ~D is closed." (tcp-listener-state/port listener)))
        (let ((left (if deadline (- deadline (get-internal-real-time)) 60000)))
          (when (<= left 0) (return-from tcp-accept nil))
          (net-wait (lambda () (or (tcp-listener-state/queue listener) (not (tcp-listener-state/open listener))))
                     (min left 60000) interface)))
      (let* ((queue (tcp-listener-state/queue listener))
             (tcb (first queue)))
        (setf (tcp-listener-state/queue listener) (rest queue))
        (setf (tcb/listener tcb) nil)
        tcb)))))

(defun tcp-unlisten (listener)
  "Stops LISTENER: its port refuses connections again, and those not yet accepted are reset.  T."
  (call-with-net (tcp-listener-state/interface listener) (lambda ()
    (let ((interface (tcp-listener-state/interface listener)))
      (setf (tcp-listener-state/open listener) nil
            (network-interface/listeners interface) (remove listener (network-interface/listeners interface))
            (tcp-listener-state/queue listener) '())
      (dolist (tcb (network-interface/tcp interface))
        (when (eq (tcb/listener tcb) listener)
          (setf (tcb/listener tcb) nil)
          (tcp-abort tcb)))
      t))))

(defun tcp-listener-port (listener)
  "The port LISTENER listens on."
  (tcp-listener-state/port listener))

;;; ---- TCP streams: a binary stream ((UNSIGNED-BYTE 8)) over a connection, buffered both ways

(defstruct (tcp-stream (:conc-name tcp-stream/) (:predicate tcp-stream?)
                       (:include stream) (:constructor make-tcp-stream (connection timeout)))
  "A bidirectional binary stream over one TCP connection, with separate input and output
buffers and a read timeout in seconds."
  (connection nil :read-only t) timeout
  (input (make-array 65536 :element-type '(unsigned-byte 8)) :read-only t) (input-index 0)
  (input-end 0)
  (output (make-array 16384 :element-type '(unsigned-byte 8)) :read-only t) (output-fill 0))

(defun tcps-next-byte (s)
  "The next byte received on the TCP stream S, or NIL at the end of the stream."
  (when (>= (tcp-stream/input-index s) (tcp-stream/input-end s))
    (let ((n (tcp-read (tcp-stream/connection s) (tcp-stream/input s) :timeout (tcp-stream/timeout s))))
      (setf (tcp-stream/input-index s) 0 (tcp-stream/input-end s) n)))
  (let ((i (tcp-stream/input-index s)))
    (when (< i (tcp-stream/input-end s))
      (setf (tcp-stream/input-index s) (+ i 1))
      (aref (tcp-stream/input s) i))))

(defun tcps-send (s)
  "Flush pending TCP stream output by resetting the fill count and writing the occupied prefix to
the connection."
  (let ((fill (tcp-stream/output-fill s)))
    (when (plusp fill)
      (setf (tcp-stream/output-fill s) 0)
      (tcp-write (tcp-stream/connection s) (tcp-stream/output s) :end fill))))

(defun open-tcp-stream (host port &key (timeout 60) (connect-timeout 10))
  "A bidirectional binary stream of (UNSIGNED-BYTE 8) over a new TCP connection to PORT on HOST
(TCP-CONNECTION-STREAM)."
  (tcp-connection-stream (tcp-connect host port :timeout connect-timeout) :timeout timeout))

(defun tcp-connection-stream (connection &key (timeout 60))
  "A bidirectional binary stream of (UNSIGNED-BYTE 8) over CONNECTION (from TCP-CONNECT or TCP-ACCEPT).
Output is buffered until FINISH-OUTPUT or FORCE-OUTPUT (or a full buffer); a read waits up to TIMEOUT
seconds.  CLOSE sends what is buffered and closes the connection; with :ABORT it drops what is buffered."
  (let ((s (make-tcp-stream connection timeout)))
    (setf (stream/etype s) '(unsigned-byte 8)
          (stream/in s) (lambda () (tcps-next-byte s))
          (stream/out s) (lambda (byte)
                           (when (= (tcp-stream/output-fill s) (length (tcp-stream/output s))) (tcps-send s))
                           (setf (aref (tcp-stream/output s) (tcp-stream/output-fill s)) byte)
                           (incf (tcp-stream/output-fill s))
                           byte)
          (stream/flush-fn s) (lambda () (tcps-send s))
          (stream/listen-fn s) (lambda ()
                                 (or (< (tcp-stream/input-index s) (tcp-stream/input-end s))
                                     (progn (net-poll (tcb/interface (tcp-stream/connection s)))
                                            (plusp (tcb/buffered (tcp-stream/connection s))))))
          (stream/close-fn s) (lambda ()
                                (unwind-protect (reporting-errors "sending a closing stream's last bytes" (tcps-send s))
                                  (tcp-close (tcp-stream/connection s))))
          (stream/abort-fn s) (lambda ()
                                (setf (tcp-stream/output-fill s) 0)
                                (tcp-close (tcp-stream/connection s))))
    s))
