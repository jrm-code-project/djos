;;; -*- mode: lisp; -*-
;;; TCP's protocol machine (D44, D102; split from net.lisp); what programs call is in net-tcp-connections.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- TCP (RFC 9293): connections that TCP-CONNECT opens and that TCP-ACCEPT takes from a listener
;;;
;;; A connection is a transmission control block, a TCB.  Segments are sent at once (no Nagle, no
;;; delayed ACK) as far as the peer's window and the congestion window allow; every segment that takes
;;; sequence space waits in UNACKED until it is acknowledged.  The oldest is sent again after three
;;; duplicate acknowledgments, and when the retransmission timeout passes, which follows the measured
;;; round trip (RFC 6298) and doubles at each try, at most 8 times; the congestion window is NewReno's
;;; (RFC 5681, 6582; D219).  Received data is read in order, from a buffer whose free space is the
;;; advertised window; a segment beyond the next one expected is kept in EARLY until the gap is filled,
;;; and acknowledged, which tells the peer of the gap.  Windows are scaled when the peer can (RFC 7323),
;;; and a closed one is probed.  There is no SACK or timestamps, and no TIME-WAIT (a
;;; connection is forgotten once both FINs are acknowledged).  A listener (TCP-LISTEN) answers a SYN
;;; to its port with SYN-ACK; the connection, in SYN-RECEIVED, joins the listener's queue once its
;;; SYN is acknowledged, and TCP-ACCEPT takes it from there.  At most BACKLOG connections wait,
;;; half-open or queued; a SYN beyond that is dropped, and the peer sends it again.

(defconstant +ip-tcp+ 6 "Protocol number for TCP in the IPv4 header and checksum pseudo-header.")
(defconstant +tcp-buffer+ 65535 "Bytes a connection buffers for TCP-READ: the largest window of a peer that cannot scale it.")
(defconstant +tcp-window-shift+ 2 "The power of two by which DJOS scales the windows it advertises (RFC 7323).")
(defconstant +tcp-rto-initial+ 1000 "The retransmission timeout, in milliseconds, before a round trip was measured.")
(defconstant +tcp-rto-minimum+ 200 "The shortest retransmission timeout, in milliseconds.")
(defconstant +tcp-rto-maximum+ 16000 "The longest retransmission timeout, in milliseconds.")
(defconstant +tcp-early-limit+ 512 "The most segments kept while one before them is missing.")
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
(defun seq- (a b)
  "The distance from B forward to A in TCP sequence space."
  (logand (- a b) #xFFFFFFFF))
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
  (snd-wnd 0)           ; the peer's window, in bytes
  (snd-shift 0)         ; the power of two its windows are scaled by
  (rcv-shift 0)         ; the one ours are scaled by; 0 unless both ends scale
  (cwnd 14600)          ; the congestion window, in bytes
  (ssthresh 1073741824) ; the congestion window at which it stops growing fast
  (duplicates 0)        ; acknowledgments in a row that acknowledged nothing new
  (recover nil)         ; while lost segments are sent again: SND-NXT when that began
  (srtt nil)            ; the smoothed round trip in milliseconds, or NIL until one was measured
  (rttvar 0)            ; its variation
  (probed 0)            ; when a closed window was last probed, or found closed; 0: it is open
  (mss 536)             ; the largest segment the peer takes
  (rcv-nxt 0)           ; the next sequence number expected
  (chunks '())          ; received data not yet read: (vector . start) each, oldest first
  (chunks-tail nil)     ; last cons of CHUNKS, or NIL when drained
  (buffered 0)          ; the bytes in CHUNKS
  (early '())           ; segments beyond RCV-NXT, in sequence: (seq data fin?) each
  (advertised 0)        ; the window last advertised
  (unacked '())         ; segments not yet acknowledged, oldest first: (seq flags data options sent tries)
  (rto +tcp-rto-initial+) ; the retransmission timeout, milliseconds
  (fin-sent nil) (fin-received nil)
  (error nil))          ; NIL, or why the connection ended: :refused :reset :timed-out :lost

(defun tcp-window (tcb)
  "Return the remaining receive buffer capacity in bytes for TCB, bounded below by zero."
  (max 0 (- (ash +tcp-buffer+ (tcb/rcv-shift tcb)) (tcb/buffered tcb))))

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
         ;; the window of a SYN is never scaled
         (shift (if (logtest flags +tcp-syn+) 0 (tcb/rcv-shift tcb)))
         (window (min 65535 (ash (tcp-window tcb) (- shift)))))
    (put-be16 segment 0 (tcb/local-port tcb))
    (put-be16 segment 2 (tcb/remote-port tcb))
    (put-be32 segment 4 seq)
    (when (logtest flags +tcp-ack+) (put-be32 segment 8 (tcb/rcv-nxt tcb)))
    (put-be16 segment 12 (logior (ash (/ header 4) 12) flags))
    (put-be16 segment 14 window)
    (replace segment options :start1 20)
    (replace segment data :start1 header)
    (put-be16 segment 16 (pseudo-checksum (tcb/local tcb) (tcb/remote tcb) +ip-tcp+ segment))
    (setf (tcb/advertised tcb) (ash window shift)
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
  (setf (tcb/state tcb) :closed (tcb/unacked tcb) nil (tcb/early tcb) nil)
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

(defun tcp-option (segment header kind length)
  "The index of the option KIND, LENGTH bytes long, among the options of SEGMENT (HEADER bytes long), or NIL."
  (let next ((i 20))
    (when (< i header)
      (let ((found (aref segment i)))
        (cond ((= found 0) nil)
              ((= found 1) (next (+ i 1)))
              ((>= (+ i 1) header) nil)
              ((and (= found kind) (= (aref segment (+ i 1)) length) (<= (+ i length) header)) i)
              (t (next (+ i (max 2 (aref segment (+ i 1)))))))))))

(defun %tcp-take-options (tcb segment header)
  "Set from the options of the peer's SYN, SEGMENT, what TCB may send at once, and whether both ends scale windows:
only if the peer said that it does."
  (let ((mss (tcp-option segment header 2 4)) (scale (tcp-option segment header 3 3)))
    (setf (tcb/mss tcb) (min (tcp-max-mss (tcb/remote tcb)) (if mss (max 1 (be16 segment (+ mss 2))) 536))
          (tcb/cwnd tcb) (* 10 (tcb/mss tcb))
          (tcb/snd-shift tcb) (if scale (min 14 (aref segment (+ scale 2))) 0)
          (tcb/rcv-shift tcb) (if scale +tcp-window-shift+ 0))))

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
                     (:syn-received (%tcp-syn-received tcb flags seq ack (ash window (tcb/snd-shift tcb)) data))
                     (otherwise (%tcp-synchronized tcb flags seq ack (ash window (tcb/snd-shift tcb)) data))))))))))

(defun tcp-max-mss (remote)
  "The largest segment DJOS sends to or accepts from REMOTE: 1460 bytes over IPv4, 1440 over IPv6."
  (if (ipv6-address? remote) 1440 1460))

(defun tcp-syn-options (remote scale?)
  "The options DJOS sends with SYN to REMOTE: its MSS and, with SCALE?, the shift of its windows."
  (let ((mss (tcp-max-mss remote)))
    (coerce `(2 4 ,(ash mss -8) ,(logand mss 255) ,@(when scale? `(1 3 3 ,+tcp-window-shift+)))
            '(simple-array (unsigned-byte 8) (*)))))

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
            (tcb/snd-wnd tcb) (be16 segment 14))
      (%tcp-take-options tcb segment header)
      (%tcp-register tcb)
      (call-with-tcp tcb
        (lambda () (%tcp-transmit tcb (logior +tcp-syn+ +tcp-ack+) #() (tcp-syn-options source (plusp (tcb/rcv-shift tcb)))))))))

(defun %tcp-syn-received (tcb flags seq ack window data)
  "Handle a passive open's reset, repeated SYN or final ACK. Queue the established connection for
acceptance and process any accompanying data."
  (cond ((logtest flags +tcp-rst+)
         ;; the peer gave up: forget the connection (the listener goes on)
         (when (seq<= (tcb/rcv-nxt tcb) seq) (%tcp-end tcb nil)))
        ((logtest flags +tcp-syn+)
         ;; the SYN again: our SYN-ACK was lost
         (when (= (seq+ seq 1) (tcb/rcv-nxt tcb))
           (%tcp-output tcb (logior +tcp-syn+ +tcp-ack+) (tcb/snd-una tcb) #()
                        (tcp-syn-options (tcb/remote tcb) (plusp (tcb/rcv-shift tcb))))))
        ((not (logtest flags +tcp-ack+)))
        ((/= ack (tcb/snd-nxt tcb))
         (%tcp-output tcb +tcp-rst+ ack #()))
        (t
         ;; established: queued for TCP-ACCEPT, then the segment's data and FIN as in any state
         (let ((listener (tcb/listener tcb)))
           (setf (tcb/state tcb) :established)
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
           (%tcp-take-options tcb segment header)
           (setf (tcb/rcv-nxt tcb) (seq+ seq 1) (tcb/state tcb) :established)
           (%tcp-take-ack tcb ack window nil)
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
     (let ((fin? (logtest flags +tcp-fin+)))
       (when (and (seq<= (tcb/snd-una tcb) ack) (seq<= ack (tcb/snd-nxt tcb)))
         (%tcp-take-ack tcb ack window (not (or fin? (plusp (length data))))))
       (cond ((or fin? (plusp (length data)))
              (%tcp-take-data tcb seq data fin?)
              (%tcp-ack tcb))
             ;; an old sequence number and nothing else: a probe, answered with what we expect
             ((seq< seq (tcb/rcv-nxt tcb)) (%tcp-ack tcb))))
     (%tcp-update-state tcb))))

(defun %tcp-take-data (tcb seq data fin?)
  "Buffer the DATA that starts at SEQ, and note the peer's FIN after it, if it comes next, and then what was kept in
EARLY and follows; keep it there if something before it is missing.  What the window has no room for is dropped."
  (let* ((expected (tcb/rcv-nxt tcb)) (skip (seq- expected seq)))
    (cond ((tcb/fin-received tcb))
          ((seq< expected seq) (%tcp-keep-early tcb seq data fin?))
          ((<= skip (length data))
           (let ((take (min (tcp-window tcb) (- (length data) skip))))
             (when (plusp take)
               (let ((cell (list (cons (subseq data skip (+ skip take)) 0))))
                 (if (tcb/chunks-tail tcb)
                     (setf (cdr (tcb/chunks-tail tcb)) cell)
                     (setf (tcb/chunks tcb) cell))
                 (setf (tcb/chunks-tail tcb) cell))
               (setf (tcb/buffered tcb) (+ (tcb/buffered tcb) take)
                     (tcb/rcv-nxt tcb) (seq+ expected take)))
             (when (and fin? (= (+ skip take) (length data)))
               (setf (tcb/rcv-nxt tcb) (seq+ (tcb/rcv-nxt tcb) 1)
                     (tcb/fin-received tcb) t
                     (tcb/early tcb) '())))
           (let ((next (first (tcb/early tcb))))
             (when (and next (seq<= (first next) (tcb/rcv-nxt tcb)))
               (pop (tcb/early tcb))
               (destructuring-bind (seq data fin?) next (%tcp-take-data tcb seq data fin?))))))))

(defun %tcp-keep-early (tcb seq data fin?)
  "Keep a segment beyond the next one expected, in sequence, if it lies in the window and is not there already."
  (let ((early (tcb/early tcb)))
    (when (and (<= (+ (seq- seq (tcb/rcv-nxt tcb)) (length data)) (tcp-window tcb))
               (< (length early) +tcp-early-limit+)
               (not (find-if (lambda (kept) (and (= (first kept) seq) (>= (length (second kept)) (length data)) (or (third kept) (not fin?))))
                             early)))
      (setf (tcb/early tcb) (merge 'list early (list (list seq data fin?)) #'seq< :key #'first)))))

(defun segment-end (segment)
  "The sequence number after the entry SEGMENT of a TCB's UNACKED."
  (destructuring-bind (seq flags data &rest rest) segment
    (declare (ignore rest))
    (seq+ seq (+ (length data) (if (logtest flags +tcp-syn+) 1 0) (if (logtest flags +tcp-fin+) 1 0)))))

(defun %tcp-measure (tcb sample)
  "Take SAMPLE, a round trip in milliseconds, into TCB's estimate (RFC 6298)."
  (let ((srtt (tcb/srtt tcb)))
    (if srtt
        (setf (tcb/rttvar tcb) (/ (+ (* 3 (tcb/rttvar tcb)) (abs (- srtt sample))) 4d0)
              (tcb/srtt tcb) (/ (+ (* 7 srtt) sample) 8d0))
        (setf (tcb/srtt tcb) sample (tcb/rttvar tcb) (/ sample 2d0)))))

(defun %tcp-timeout (tcb)
  "The retransmission timeout that follows from the round trips measured."
  (if (tcb/srtt tcb)
      (max +tcp-rto-minimum+ (min +tcp-rto-maximum+ (ceiling (+ (tcb/srtt tcb) (* 4 (tcb/rttvar tcb))))))
      +tcp-rto-initial+))

(defun %tcp-send-again (tcb)
  "Send the oldest segment not acknowledged again, counting the try."
  (destructuring-bind (seq flags data options sent tries) (first (tcb/unacked tcb))
    (declare (ignore sent))
    (setf (first (tcb/unacked tcb)) (list seq flags data options (get-internal-real-time) (+ tries 1)))
    (%tcp-output tcb flags seq data options)))

(defun %tcp-slow-down (tcb)
  "A segment was lost: halve what may be on its way at once, and begin to repair the loss."
  (setf (tcb/ssthresh tcb) (max (* 2 (tcb/mss tcb)) (floor (seq- (tcb/snd-nxt tcb) (tcb/snd-una tcb)) 2))
        (tcb/recover tcb) (tcb/snd-nxt tcb)))

(defun %tcp-take-ack (tcb ack window pure?)
  "Take the acknowledgment ACK, between SND-UNA and SND-NXT, and the peer's WINDOW, of a segment that is PURE? when it
carries nothing else.  New data acknowledged opens the congestion window; the third duplicate has the segment it asks
for sent again, and so has, while a loss is repaired, an acknowledgment of only part of what was sent before (NewReno)."
  (let ((mss (tcb/mss tcb)) (bytes (seq- ack (tcb/snd-una tcb))))
    (cond ((plusp bytes)
           (let* ((acked (remove-if-not (lambda (segment) (seq<= (segment-end segment) ack)) (tcb/unacked tcb)))
                  (newest (first (last acked))))
             ;; a segment sent twice says nothing about the round trip (Karn)
             (when (and newest (every (lambda (segment) (zerop (sixth segment))) acked))
               (%tcp-measure tcb (- (get-internal-real-time) (fifth newest))))
             (setf (tcb/snd-una tcb) ack
                   (tcb/duplicates tcb) 0
                   (tcb/unacked tcb) (nthcdr (length acked) (tcb/unacked tcb))
                   (tcb/rto tcb) (%tcp-timeout tcb)))
           (let ((recover (tcb/recover tcb)) (cwnd (tcb/cwnd tcb)))
             (cond ((and recover (seq<= recover ack))
                    (setf (tcb/recover tcb) nil (tcb/cwnd tcb) (max mss (min cwnd (tcb/ssthresh tcb)))))
                   (t (setf (tcb/cwnd tcb)
                            (cond ((< cwnd (tcb/ssthresh tcb)) (+ cwnd (min bytes (* 2 mss))))
                                  (recover (max mss (+ (- cwnd bytes) mss)))
                                  (t (+ cwnd (max 1 (floor (* mss mss) cwnd))))))
                      (when (and recover (tcb/unacked tcb)) (%tcp-send-again tcb))))))
          ((and pure? (tcb/unacked tcb) (= window (tcb/snd-wnd tcb)))
           (incf (tcb/duplicates tcb))
           (cond ((tcb/recover tcb) (incf (tcb/cwnd tcb) mss))      ; another segment has left the network
                 ((= (tcb/duplicates tcb) 3)
                  (%tcp-slow-down tcb)
                  (setf (tcb/cwnd tcb) (+ (tcb/ssthresh tcb) (* 3 mss)))
                  (%tcp-send-again tcb)))))
    (setf (tcb/snd-wnd tcb) window)
    (when (and (plusp window) (plusp (tcb/probed tcb)))
      (setf (tcb/probed tcb) 0 (tcb/rto tcb) (%tcp-timeout tcb)))))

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
        (let ((oldest (first (tcb/unacked tcb))) (now (get-internal-real-time)))
          (cond (oldest
                 (when (> (- now (fifth oldest)) (tcb/rto tcb))
                   (cond ((>= (sixth oldest) 8) (%tcp-end tcb :timed-out))
                         (t (unless (logtest (second oldest) +tcp-syn+)     ; no window to speak of yet
                              (%tcp-slow-down tcb)
                              (setf (tcb/cwnd tcb) (tcb/mss tcb) (tcb/duplicates tcb) 0))
                            (setf (tcb/rto tcb) (min +tcp-rto-maximum+ (* 2 (tcb/rto tcb))))
                            (%tcp-send-again tcb)))))
                ((and (zerop (tcb/snd-wnd tcb)) (member (tcb/state tcb) '(:established :close-wait)))
                 (%tcp-probe tcb now)))))
      0)))

(defun %tcp-probe (tcb now)
  "The peer's window is closed and nothing is on its way that would bring news of it: ask for an acknowledgment now
and then, since the one that opened the window may have been lost."
  (cond ((zerop (tcb/probed tcb)) (setf (tcb/probed tcb) now (tcb/rto tcb) (max +tcp-rto-initial+ (tcb/rto tcb))))
        ((> (- now (tcb/probed tcb)) (tcb/rto tcb))
         (setf (tcb/probed tcb) now (tcb/rto tcb) (min +tcp-rto-maximum+ (* 2 (tcb/rto tcb))))
         (%tcp-output tcb +tcp-ack+ (seq+ (tcb/snd-una tcb) -1) #()))))

(defun %tcp-local-port (interface)
  "Find an ephemeral local TCP port used by neither a connection nor a listener on INTERFACE."
  (let ((port (+ 49152 (mod (read-tsc) 16000))))
    (do () ((not (or (find port (network-interface/tcp interface) :key #'tcb/local-port)
                     (find port (network-interface/listeners interface) :key #'tcp-listener-state/port))))
      (setq port (+ 49152 (mod (+ port 1) 16000))))
    port))
