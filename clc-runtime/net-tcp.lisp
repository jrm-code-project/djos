;;; -*- mode: lisp; -*-
;;; TCP's protocol machine (D44, D102; split from net.lisp); what programs call is in net-tcp-connections.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- TCP (RFC 9293): connections that TCP-CONNECT opens and that TCP-ACCEPT takes from a listener
;;;
;;; A connection is a transmission control block, a TCB.  Segments are sent at once (no Nagle, no
;;; delayed ACK); every segment that takes sequence space waits in UNACKED until it is acknowledged,
;;; and the oldest is sent again when its retransmission timeout passes (doubling, from 1 s, at most
;;; 8 times).  Received data is taken in order only, into a buffer of +TCP-BUFFER+ bytes whose free
;;; space is the advertised window; a segment out of order is dropped and acknowledged, which asks
;;; for the missing data again.  There is no window scaling, SACK or timestamps, and no TIME-WAIT (a
;;; connection is forgotten once both FINs are acknowledged).  A listener (TCP-LISTEN) answers a SYN
;;; to its port with SYN-ACK; the connection, in SYN-RECEIVED, joins the listener's queue once its
;;; SYN is acknowledged, and TCP-ACCEPT takes it from there.  At most BACKLOG connections wait,
;;; half-open or queued; a SYN beyond that is dropped, and the peer sends it again.

(defconstant +ip-tcp+ 6 "Protocol number for TCP in the IPv4 header and checksum pseudo-header.")
(defconstant +tcp-buffer+ 65535 "Bytes a connection buffers for TCP-READ: the largest window.")
(defconstant +tcp-fin+ 1 "TCP flag marking the end of the sender's data; consumes one sequence number.")
(defconstant +tcp-syn+ 2 "TCP flag synchronizing initial sequence numbers; consumes one sequence number.")
(defconstant +tcp-rst+ 4 "TCP reset flag for refusing or aborting a connection.")
(defconstant +tcp-psh+ 8 "TCP push flag requesting prompt delivery of buffered data to the receiving application.")
(defconstant +tcp-ack+ 16 "TCP flag indicating that the acknowledgment number is valid.")

(defun seq+ (a n)
  "Advance TCP sequence number A by N modulo 2^32."
  (logand (+ a n) #xFFFFFFFF))
(defun seq< (a b)
  "Test whether A precedes B in TCP sequence space, with a forward distance strictly below half
the 32-bit range."
  (let ((d (logand (- b a) #xFFFFFFFF))) (and (/= d 0) (< d #x80000000))))
(defun seq<= (a b)
  "Return true for equal TCP sequence numbers or when A precedes B in wraparound order."
  (or (= a b) (seq< a b)))

(defstruct (tcb (:conc-name tcb/)
                (:predicate tcb?) (:constructor make-tcb (interface local-port remote remote-port)))
  "Control block for a TCP connection between a local port and a remote IPv4 address and port.
It tracks sequence numbers, windows, unread bytes and segments awaiting acknowledgment or retransmission."
  (interface nil :read-only t) (local-port nil :read-only t) (remote nil :read-only t)
  (remote-port nil :read-only t)
  (lock (make-mutex :name "TCP connection") :read-only t)
  (outgoing '())        ; completed segments, newest first, until handed to IP
  (local 0)             ; our address on this connection (the one the peer sent to, or the one we chose)
  (state :closed)       ; :syn-sent :syn-received :established :fin-wait :close-wait :closing :closed
  (listener nil)        ; the TCP-LISTENER-STATE of a connection not yet accepted, else NIL
  (snd-una 0)           ; the oldest sequence number not acknowledged
  (snd-nxt 0)           ; the next sequence number to send
  (snd-wnd 0)           ; the peer's window
  (mss 536)             ; the largest segment the peer takes
  (rcv-nxt 0)           ; the next sequence number expected
  (chunks '())          ; received data not yet read: (vector . start) each, oldest first
  (chunks-tail nil)     ; last cons of CHUNKS, or NIL when drained
  (buffered 0)          ; the bytes in CHUNKS
  (advertised 0)        ; the window last advertised
  (unacked '())         ; segments not yet acknowledged, oldest first: (seq flags data options sent tries)
  (rto 1000)            ; the retransmission timeout, milliseconds
  (fin-sent nil) (fin-received nil)
  (error nil))          ; NIL, or why the connection ended: :refused :reset :timed-out :lost

(defun tcp-window (tcb)
  "Return the remaining receive buffer capacity in bytes for TCB, bounded below by zero."
  (max 0 (- +tcp-buffer+ (tcb/buffered tcb))))

(defun call-with-tcb-lock (tcb function &optional deadline)
  "Call FUNCTION, which must not wait, holding TCB's lock: the only way to take it.  No handler or debugger runs
with the lock held (CALL-WITH-IO-MUTEX), so a program that hears of a broken connection can close it (D210)."
  (call-with-io-mutex (tcb/lock tcb) function deadline))

(defun call-with-tcp (tcb function &optional deadline)
  "Run a protocol step holding only TCB's lock unless dispatch already holds the interface.
Drain queued segments in sequence order under the interface lock. IP may wait for ARP or NDP
and reenter receive dispatch, so release the TCB before taking that lock or calling IP."
  (let ((interface (tcb/interface tcb)) (send nil))
    (multiple-value-prog1
        (call-with-tcb-lock tcb
          (lambda ()
            (multiple-value-prog1 (funcall function)
              (setq send (tcb/outgoing tcb))))
          deadline)
      (when send
        (call-with-net interface
          (lambda ()
            (let ((segments (call-with-tcb-lock tcb
                              (lambda () (prog1 (tcb/outgoing tcb) (setf (tcb/outgoing tcb) nil))))))
              (dolist (segment (nreverse segments))
                (%ip-send interface (tcb/remote tcb) +ip-tcp+ segment)))))))))

(defun %tcp-output (tcb flags seq data &optional options)
  "Queue one segment inside CALL-WITH-TCP, snapshotting the acknowledgment and window."
  (let* ((header (+ 20 (length options)))
         (segment (make-array (+ header (length data)) :element-type '(unsigned-byte 8) :initial-element 0))
         (window (tcp-window tcb)))
    (put-be16 segment 0 (tcb/local-port tcb))
    (put-be16 segment 2 (tcb/remote-port tcb))
    (put-be32 segment 4 seq)
    (when (logtest flags +tcp-ack+) (put-be32 segment 8 (tcb/rcv-nxt tcb)))
    (put-be16 segment 12 (logior (ash (/ header 4) 12) flags))
    (put-be16 segment 14 window)
    (replace segment options :start1 20)
    (replace segment data :start1 header)
    (put-be16 segment 16 (pseudo-checksum (tcb/local tcb) (tcb/remote tcb) +ip-tcp+ segment))
    (setf (tcb/advertised tcb) window
          (tcb/outgoing tcb) (cons segment (tcb/outgoing tcb)))))

(defun %tcp-transmit (tcb flags data &optional options)
  "Sends a segment of new data (or SYN or FIN) at SND-NXT, keeping it for retransmission."
  (let* ((seq (tcb/snd-nxt tcb))
         (length (+ (length data) (if (logtest flags +tcp-syn+) 1 0) (if (logtest flags +tcp-fin+) 1 0))))
    (setf (tcb/unacked tcb)
          (append (tcb/unacked tcb) (list (list seq flags data options (get-internal-real-time) 0))))
    (setf (tcb/snd-nxt tcb) (seq+ seq length))
    (%tcp-output tcb flags seq data options)))

(defun %tcp-ack (tcb)
  "Sends a bare acknowledgment: RCV-NXT and the window."
  (%tcp-output tcb +tcp-ack+ (tcb/snd-nxt tcb) #()))

(defun %tcp-end (tcb error)
  "With both locks held, deregister TCB and record ERROR (NIL for an orderly close)."
  (setf (tcb/state tcb) :closed (tcb/unacked tcb) nil)
  (when error (setf (tcb/error tcb) error))
  (let ((interface (tcb/interface tcb)))
    (setf (network-interface/tcp interface) (remove tcb (network-interface/tcp interface)))))

(defun %tcp-reset-reply (interface source destination segment flags seq ack length)
  "Answers a segment that belongs to no connection with RST (unless it is itself a RST)."
  (unless (logtest flags +tcp-rst+)
    (let ((reply (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)))
      (put-be16 reply 0 (be16 segment 2))
      (put-be16 reply 2 (be16 segment 0))
      (if (logtest flags +tcp-ack+)
          (progn (put-be32 reply 4 ack) (put-be16 reply 12 (logior (ash 5 12) +tcp-rst+)))
          (progn (put-be32 reply 8 (seq+ seq length)) (put-be16 reply 12 (logior (ash 5 12) +tcp-rst+ +tcp-ack+))))
      (put-be16 reply 16 (pseudo-checksum destination source +ip-tcp+ reply))
      (%ip-send interface source +ip-tcp+ reply))))

(defun tcp-mss-option (segment header)
  "The MSS option among the options of SEGMENT (HEADER bytes long), or NIL."
  (let next ((i 20))
    (when (< i header)
      (let ((kind (aref segment i)))
        (cond ((= kind 0) nil)
              ((= kind 1) (next (+ i 1)))
              ((>= (+ i 1) header) nil)
              ((and (= kind 2) (= (aref segment (+ i 1)) 4) (<= (+ i 4) header))
               (be16 segment (+ i 2)))
              (t (next (+ i (max 2 (aref segment (+ i 1)))))))))))

(defun %tcp-receive (interface source destination segment)
  "Check the segment checksum and dispatch by connection state. For an unknown connection, pass
an initial SYN to its listener or apply the reset reply rules."
  (when (and (>= (length segment) 20) (zerop (pseudo-checksum source destination +ip-tcp+ segment)))
    (let* ((source-port (be16 segment 0)) (port (be16 segment 2))
           (seq (be32 segment 4)) (ack (be32 segment 8))
           (header (* 4 (ash (aref segment 12) -4)))
           (flags (logand (aref segment 13) #x3F))
           (window (be16 segment 14))
           (data (if (<= 20 header (length segment)) (subseq segment header) #()))
           (length (+ (length data) (if (logtest flags +tcp-syn+) 1 0) (if (logtest flags +tcp-fin+) 1 0)))
           (tcb (find-if (lambda (c) (and (= (tcb/local-port c) port) (= (tcb/remote c) source)
                                          (= (tcb/remote-port c) source-port)))
                         (network-interface/tcp interface))))
      (cond ((< header 20))
            ((null tcb)
             (let ((listener (and (= (logand flags (logior +tcp-syn+ +tcp-ack+ +tcp-rst+)) +tcp-syn+)
                                  (find port (network-interface/listeners interface) :key #'tcp-listener-state/port))))
               (if listener
                   (%tcp-listener-syn listener source source-port seq destination segment)
                   (%tcp-reset-reply interface source destination segment flags seq ack length))))
            (t (call-with-tcp tcb
                 (lambda ()
                   (case (tcb/state tcb)
                     (:syn-sent (%tcp-syn-sent tcb flags seq ack window segment header))
                     (:syn-received (%tcp-syn-received tcb flags seq ack window data))
                     (otherwise (%tcp-synchronized tcb flags seq ack window data))))))))))

(defun tcp-max-mss (remote)
  "The largest segment DJOS sends to or accepts from REMOTE: 1460 bytes over IPv4, 1440 over IPv6."
  (if (ipv6-address? remote) 1440 1460))

(defun tcp-mss-octets (remote)
  "The MSS option DJOS sends with SYN to REMOTE."
  (let ((o (make-array 4 :element-type '(unsigned-byte 8))) (mss (tcp-max-mss remote)))
    (setf (aref o 0) 2 (aref o 1) 4 (aref o 2) (ash mss -8) (aref o 3) (logand mss 255))
    o))

(defstruct (tcp-listener-state (:conc-name tcp-listener-state/) (:predicate tcp-listener-state?)
                               (:constructor make-listener (interface port backlog)))
  "A listening TCP port. BACKLOG limits the combined number of half-open connections and established connections
waiting for TCP-ACCEPT; only the latter enter the FIFO queue."
  (interface nil :read-only t) (port nil :read-only t) (backlog nil :read-only t)
  (queue '())           ; connections established and not yet accepted, oldest first
  (open t))

(defun listener-waiting (listener)
  "The connections of LISTENER not yet accepted: half-open, or queued."
  (count listener (network-interface/tcp (tcp-listener-state/interface listener)) :key #'tcb/listener))

(defun %tcp-listener-syn (listener source source-port seq destination segment)
  "A SYN from SOURCE to DESTINATION (our address) at the port of LISTENER: a new connection in SYN-RECEIVED that answers SYN-ACK, unless
BACKLOG connections already wait (then the SYN is dropped and the peer tries again)."
  (when (< (listener-waiting listener) (tcp-listener-state/backlog listener))
    (let* ((interface (tcp-listener-state/interface listener))
           (tcb (make-tcb interface (tcp-listener-state/port listener) source source-port))
           (header (* 4 (ash (aref segment 12) -4)))
           (iss (logand (* 4 (read-tsc)) #xFFFFFFFF)))
      (setf (tcb/listener tcb) listener
            (tcb/local tcb) destination
            (tcb/state tcb) :syn-received
            (tcb/snd-una tcb) iss (tcb/snd-nxt tcb) iss
            (tcb/rcv-nxt tcb) (seq+ seq 1)
            (tcb/snd-wnd tcb) (be16 segment 14)
            (tcb/mss tcb) (min (tcp-max-mss source) (or (tcp-mss-option segment header) 536)))
      (%tcp-register tcb)
      (call-with-tcp tcb
        (lambda () (%tcp-transmit tcb (logior +tcp-syn+ +tcp-ack+) #() (tcp-mss-octets source)))))))

(defun %tcp-syn-received (tcb flags seq ack window data)
  "Handle a passive open's reset, repeated SYN or final ACK. Queue the established connection for
acceptance and process any accompanying data."
  (cond ((logtest flags +tcp-rst+)
         ;; the peer gave up: forget the connection (the listener goes on)
         (when (seq<= (tcb/rcv-nxt tcb) seq) (%tcp-end tcb nil)))
        ((logtest flags +tcp-syn+)
         ;; the SYN again: our SYN-ACK was lost
         (when (= (seq+ seq 1) (tcb/rcv-nxt tcb))
           (%tcp-output tcb (logior +tcp-syn+ +tcp-ack+) (tcb/snd-una tcb) #() (tcp-mss-octets (tcb/remote tcb)))))
        ((not (logtest flags +tcp-ack+)))
        ((/= ack (tcb/snd-nxt tcb))
         (%tcp-output tcb +tcp-rst+ ack #()))
        (t
         ;; established: queued for TCP-ACCEPT, then the segment's data and FIN as in any state
         (let ((listener (tcb/listener tcb)))
           (setf (tcb/state tcb) :established (tcb/snd-wnd tcb) window)
           (setf (tcp-listener-state/queue listener) (append (tcp-listener-state/queue listener) (list tcb)))
           (%tcp-synchronized tcb flags seq ack window data)))))

(defun %tcp-syn-sent (tcb flags seq ack window segment header)
  "Process the reply to an active open, checking the acknowledgment and handling refusal or
completing the handshake with the peer's window and MSS."
  (let ((acceptable (and (logtest flags +tcp-ack+) (= ack (tcb/snd-nxt tcb)))))
    (cond ((and (logtest flags +tcp-ack+) (not acceptable))
           (unless (logtest flags +tcp-rst+)
             (%tcp-output tcb +tcp-rst+ ack #())))
          ((logtest flags +tcp-rst+)
           (when acceptable (%tcp-end tcb :refused)))
          ((and (logtest flags +tcp-syn+) acceptable)
           (setf (tcb/rcv-nxt tcb) (seq+ seq 1)
                 (tcb/snd-una tcb) ack
                 (tcb/unacked tcb) '()
                 (tcb/snd-wnd tcb) window
                 (tcb/mss tcb) (min (tcp-max-mss (tcb/remote tcb)) (or (tcp-mss-option segment header) 536))
                 (tcb/rto tcb) 1000
                 (tcb/state tcb) :established)
           (%tcp-ack tcb)))))

(defun %tcp-synchronized (tcb flags seq ack window data)
  "Process a segment after synchronization, handling resets, acknowledgments, window changes,
incoming data and FIN before updating the connection state."
  (cond
    ((logtest flags +tcp-rst+)
     ;; a reset counts if it lies in the window
     (when (seq<= (tcb/rcv-nxt tcb) seq) (%tcp-end tcb :reset)))
    ((logtest flags +tcp-syn+)
     (%tcp-ack tcb))                     ; a SYN-ACK again: our ACK was lost
    ((not (logtest flags +tcp-ack+)))
    (t
     ;; the acknowledgment
     (when (and (seq<= (tcb/snd-una tcb) ack) (seq<= ack (tcb/snd-nxt tcb)))
       (when (seq< (tcb/snd-una tcb) ack)
         (setf (tcb/snd-una tcb) ack
               (tcb/rto tcb) 1000
               (tcb/unacked tcb)
               (remove-if (lambda (u)
                            (let ((end (seq+ (first u) (+ (length (third u))
                                                            (if (logtest (second u) +tcp-syn+) 1 0)
                                                            (if (logtest (second u) +tcp-fin+) 1 0)))))
                              (seq<= end ack)))
                          (tcb/unacked tcb))))
       (setf (tcb/snd-wnd tcb) window))
     ;; the data, and the peer's FIN, taken in order
     (let ((fin (logtest flags +tcp-fin+)))
       (when (or (plusp (length data)) fin)
         (let* ((rcv-nxt (tcb/rcv-nxt tcb))
                (skip (logand (- rcv-nxt seq) #xFFFFFFFF)))   ; bytes already received
           (when (and (not (tcb/fin-received tcb)) (<= skip (length data)) (seq<= seq rcv-nxt))
             (let* ((room (tcp-window tcb))
                    (take (min room (- (length data) skip))))
               (when (plusp take)
                 (let ((cell (list (cons (subseq data skip (+ skip take)) 0))))
                   (if (tcb/chunks-tail tcb)
                       (setf (cdr (tcb/chunks-tail tcb)) cell)
                       (setf (tcb/chunks tcb) cell))
                   (setf (tcb/chunks-tail tcb) cell))
                 (setf (tcb/buffered tcb) (+ (tcb/buffered tcb) take)
                       (tcb/rcv-nxt tcb) (seq+ rcv-nxt take)))
               (when (and fin (= (+ skip take) (length data)))
                 (setf (tcb/rcv-nxt tcb) (seq+ (tcb/rcv-nxt tcb) 1)
                       (tcb/fin-received tcb) t))))
           (%tcp-ack tcb))))
     (%tcp-update-state tcb))))

(defun %tcp-update-state (tcb)
  "Recompute TCB's state from the close handshake unless it is already closed."
  (unless (eq (tcb/state tcb) :closed)
    (%tcp-update-open-state tcb)))

(defun %tcp-update-open-state (tcb)
  "Select the established or closing state from the FINs sent, acknowledged and received, ending
TCB once both sides have finished."
  (let ((fin-acked (and (tcb/fin-sent tcb) (= (tcb/snd-una tcb) (tcb/snd-nxt tcb)))))
    (cond ((and fin-acked (tcb/fin-received tcb)) (%tcp-end tcb nil))
          ((tcb/fin-sent tcb) (setf (tcb/state tcb) (if (tcb/fin-received tcb) :closing :fin-wait)))
          ((tcb/fin-received tcb) (setf (tcb/state tcb) :close-wait))
          (t (setf (tcb/state tcb) :established)))))

(defun tcp-timer-worker (interface)
  "Poll for ACKs before checking deadlines. Retire under the registration lock when idle."
  (let next ()
    (sleep 1/50)
    (when (call-with-net interface
            (lambda ()
              (cond ((and (eq interface *interface*) (network-interface/tcp interface))
                     (net-poll interface 64)
                     (%tcp-timers interface)
                     t)
                    (t (setf (network-interface/timer interface) nil)))))
      (next))))

(defun %tcp-register (tcb)
  "Publish TCB with the interface locked, starting its interface's worker on first use."
  (let ((interface (tcb/interface tcb)))
    (when (and (thread-create-possible?) (not (network-interface/timer interface)))
      (setf (network-interface/timer interface)
            (make-thread #'tcp-timer-worker :arguments (list interface) :name "TCP timers")))
    (push tcb (network-interface/tcp interface))))

(defun %tcp-timers (interface)
  "With the interface locked, retry expired segments. Skip busy connections until the next tick."
  (dolist (tcb (network-interface/tcp interface))
    (call-with-tcp tcb
      (lambda ()
        (let ((oldest (first (tcb/unacked tcb))))
          (when (and oldest (> (- (get-internal-real-time) (fifth oldest)) (tcb/rto tcb)))
            (if (>= (sixth oldest) 8)
                (%tcp-end tcb :timed-out)
                (destructuring-bind (seq flags data options sent tries) oldest
                  (declare (ignore sent))
                  (setf (first (tcb/unacked tcb)) (list seq flags data options (get-internal-real-time) (+ tries 1))
                        (tcb/rto tcb) (min 16000 (* 2 (tcb/rto tcb))))
                  (%tcp-output tcb flags seq data options))))))
      0)))

(defun %tcp-local-port (interface)
  "Find an ephemeral local TCP port used by neither a connection nor a listener on INTERFACE."
  (let ((port (+ 49152 (mod (read-tsc) 16000))))
    (do () ((not (or (find port (network-interface/tcp interface) :key #'tcb/local-port)
                     (find port (network-interface/listeners interface) :key #'tcp-listener-state/port))))
      (setq port (+ 49152 (mod (+ port 1) 16000))))
    port))
