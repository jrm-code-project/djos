;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;; NetVSC (DRIVERS.md 11a; DECISIONS.md D66): the Hyper-V synthetic network adapter in Common Lisp,
;;; below net.lisp's NIC interface, so that NETWORK-START, DHCP, DNS and TCP work in a Hyper-V
;;; generation 2 VM, which has no virtio-net.  Its message layouts follow the Linux (hv_netvsc) and
;;; FreeBSD (hn) drivers.  It runs on the VMBus connection of system.lisp (VMBUS-START) and the
;;; channel code of storvsc.lisp (VMBUS-SEND, VMBUS-READ, VMBUS-WAIT).
;;;
;;; Two protocols, one inside the other:
;;; - NVSP, the channel's own messages, in-band: version negotiation, the NDIS configuration and
;;;   version, and the receive buffer, a GPADL the host carves into sections;
;;; - RNDIS, inside NVSP message 107 (SEND_RNDIS_PKT): control messages (initialize, query the MAC
;;;   address, set the packet filter) and data (PACKET_MSG, one Ethernet frame each).
;;; DJOS sends an RNDIS message from one of 256 send slots, described by a GPA direct range; the host
;;; completes each send, which frees its slot.  That can take long: when the frame is a TCP segment
;;; for a program on the host, Windows keeps it until the program has read it.  So the slots are taken
;;; in any order, and there are many: with 16, taken in turn, a program that did not read because it was
;;; waiting for DJOS to take its data stopped both for 5 s (DECISIONS.md D213).  The host sends RNDIS
;;; messages as transfer page packets naming ranges of the receive buffer; each such packet is
;;; acknowledged with NVSP message 108 under the packet's own transaction ID, which gives its sections
;;; back.
;;;
;;; The channel's inbound interrupt is masked, as StorVSC's: whatever waits for the network blocks on
;;; the inbound ring's write index (the NIC's WAIT-WORD, D47's %WAIT-WORD).  Frames are queued as they
;;; are drained, so a send that waits for a free slot loses none.

(defparameter +netvsc-class+ '(#x63 #x51 #x61 #xF8 #x3E #xDF #xC5 #x46 #x91 #x3F #xF2 #xD2 #xF9 #x65 #xED #x0E)
  "The network adapter's interface class F8615163-DF3E-46C5-913F-F2D2F965ED0E, as bytes.")

(defconstant +netvsc-receive-pages+ 512 "Pages of the receive buffer (2 MiB).")
(defconstant +netvsc-slots+ 256 "Send slots, one RNDIS message each.")
(defconstant +netvsc-slot-bytes+ 2048 "The bytes of a send slot: a frame and its header; half a page, so that it is in one.")
(defconstant +netvsc-slot-transaction+ (ash 1 32)
  "The transaction ID of a send from slot 0, and the other slots' follow: more than the channel's other messages reach.")
(defconstant +rndis-packet-header+ 44 "Bytes of an RNDIS PACKET_MSG before its frame.")

(defvar *netvsc-nic* nil "The Hyper-V network adapter's NIC once NETVSC-START has started it.")
(defvar *netvsc-trace* 0 "How many more packets NETVSC-DRAIN describes on the console (debugging).")
(defvar *netvsc-versions* '(#x60000 #x40000 #x30002 2)
  "The NVSP protocol versions NETVSC-OPEN offers, newest first.  Not 6.1 (#x60001): Hyper-V accepts it,
then leaves RNDIS INITIALIZE unanswered (Linux sends 6.1's capabilities, RSC, which DJOS lacks).")

(defstruct (netvsc (:conc-name netvsc/)
                   (:predicate netvsc?) (:constructor make-netvsc (channel receive send)) (:copier nil))
  "A Hyper-V network channel with a shared receive buffer and send slots.
Incoming Ethernet frames and RNDIS control replies wait in separate queues."
  (channel nil :read-only t)                               ; the VMBUS-CHANNEL
  (receive nil :read-only t)                               ; the receive buffer's address
  (send nil :read-only t)                                  ; the send slots' address
  (frames '()) (last nil)               ; frames received and not yet taken: a queue and its last cons
  (control '())                         ; RNDIS control completions received, as octet vectors
  (busy (make-array +netvsc-slots+ :initial-element nil) :read-only t)   ; per send slot, whether the host has it
  (next 0)                              ; the send slot to use next, or to look for a free one from
  (request 1))                          ; the next RNDIS request ID

(defun packet-transaction (packet)
  "Read the 64-bit transaction ID from the VMBus packet descriptor at PACKET."
  (+ (%mem-ref32 (+ packet 8)) (ash (%mem-ref32 (+ packet 12)) 32)))

(defun signal-host (ch)
  "Notify the host of activity on CH with a fast HvSignalEvent hypercall using its connection ID."
  (%hypercall-fast *hv-hypercall* (+ 93 (ash 1 16)) (vmbus-channel/connection ch)))   ; HvSignalEvent

;;; ---- NVSP messages: a 32-bit type, then the message, sent as 40 bytes of in-band payload

(defun nvsp-start (ch type)
  "Clear the 40-byte NVSP message area after CH's packet header, set TYPE and return the message
address."
  (let ((p (+ (vmbus-channel/packet ch) 16)))
    (%mem-zero p 40) (%mem-set32 p type)
    p))

(defun nvsp-call (ch)
  "Sends the NVSP message NVSP-START built, completion requested, and waits: the address of the
completion's message, or NIL if the ring was full."
  (let ((transaction (vmbus-send ch 6 16 40)))
    (and transaction (vmbus-wait ch transaction))))

(defun nvsp-tell (ch)
  "Sends the NVSP message NVSP-START built, no completion requested."
  (vmbus-send ch 6 16 40 0))

;;; ---- the data path

(defun netvsc-message (nv m)
  "Takes the RNDIS message at M in the receive buffer: a frame is queued, a control completion kept."
  (let ((type (%mem-ref32 m)))
    (cond ((= type 1)                                       ; PACKET_MSG
           (let ((cell (list (%memory-bytes (+ m 8 (%mem-ref32 (+ m 8))) (%mem-ref32 (+ m 12))))))
             (if (netvsc/frames nv)
                 (setf (cdr (netvsc/last nv)) cell)
                 (setf (netvsc/frames nv) cell))
             (setf (netvsc/last nv) cell)))
          ((member type '(#x80000002 #x80000004 #x80000005))  ; INITIALIZE, QUERY, SET completions
           (setf (netvsc/control nv)
                 (cons (%memory-bytes m (min 4096 (%mem-ref32 (+ m 4)))) (netvsc/control nv)))))))

(defun netvsc-ack (nv transaction)
  "Completes the host's transfer page packet TRANSACTION (NVSP 108, success), so the host reuses its
sections of the receive buffer."
  (let ((ch (netvsc/channel nv))
        (deadline (+ (get-internal-real-time) internal-time-units-per-second)))
    (do () (nil)
      (let ((p (+ (vmbus-channel/packet ch) 16)))
        (%mem-set32 p 108) (%mem-set32 (+ p 4) 1)
        (when (vmbus-send ch 11 16 8 0 transaction) (return)))
      (when (> (get-internal-real-time) deadline)
        (error "NetVSC: no room in the ring to complete a receive")))))

(defun netvsc-drain (nv)
  "Takes every packet the host has sent: frames are queued, RNDIS control completions kept, send
completions free their slots, and each transfer page packet is acknowledged.  The number of packets."
  (let* ((ch (netvsc/channel nv)) (to (+ (vmbus-channel/packet ch) 4096)) (count 0))
    (do ((type (vmbus-read ch) (vmbus-read ch)))
        ((zerop type))
      (incf count)
      (when (plusp *netvsc-trace*)
        (decf *netvsc-trace*)
        (format t "~&NETVSC packet type ~D, offset ~D, length ~D, flags ~D, transaction ~D, NVSP ~D~%"
                type (* 8 (%mem-ref16 (+ to 2))) (* 8 (%mem-ref16 (+ to 4))) (%mem-ref16 (+ to 6))
                (packet-transaction to) (%mem-ref32 (+ to (* 8 (%mem-ref16 (+ to 2))))))
        (when (= type 7)
          (dotimes (i (min 4 (%mem-ref32 (+ to 20))))
            (let* ((range (+ to 24 (* 8 i))) (m (+ (netvsc/receive nv) (%mem-ref32 (+ range 4)))))
              (format t "~&NETVSC   range ~D bytes at ~D: message #x~X, ~D bytes, ~D ~D~%"
                      (%mem-ref32 range) (%mem-ref32 (+ range 4)) (%mem-ref32 m) (%mem-ref32 (+ m 4))
                      (%mem-ref32 (+ m 8)) (%mem-ref32 (+ m 12)))))))
      (case type
        (11 (let ((slot (- (packet-transaction to) +netvsc-slot-transaction+)))
              (when (< -1 slot +netvsc-slots+) (setf (aref (netvsc/busy nv) slot) nil))))
        (7 (let ((transaction (packet-transaction to)))
             (when (= (%mem-ref32 (+ to (* 8 (%mem-ref16 (+ to 2))))) 107)
               ;; the ranges: byte count and offset in the receive buffer, from +24
               (dotimes (i (%mem-ref32 (+ to 20)))
                 (let ((range (+ to 24 (* 8 i))))
                   (netvsc-message nv (+ (netvsc/receive nv) (%mem-ref32 (+ range 4)))))))
             (netvsc-ack nv transaction)))))
    (when (plusp count) (signal-host ch))                  ; room in the inbound ring again
    count))

(defun netvsc-wait (nv predicate seconds)
  "Drains NV until PREDICATE returns true (its value) or SECONDS pass (NIL), blocking between packets."
  (let ((in (channel-in (netvsc/channel nv)))
        (deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (do () (nil)
      (let ((seen (%mem-ref32 in)))
        (netvsc-drain nv)
        (let ((value (funcall predicate)))
          (when value (return value)))
        (when (> (get-internal-real-time) deadline) (return nil))
        (%wait-word in seen 1)))))

(defun netvsc-slot-address (nv)
  "The address of the send slot NETVSC/NEXT of NV."
  (+ (netvsc/send nv) (* +netvsc-slot-bytes+ (netvsc/next nv))))

(defun netvsc-slot (nv)
  "The address of a free send slot, from now on NETVSC/NEXT, as soon as the host has given one back."
  (let ((busy (netvsc/busy nv)))
    (flet ((free-slot ()
             (or (position nil busy :start (netvsc/next nv)) (position nil busy))))
      (setf (netvsc/next nv) (or (free-slot)
                                 (netvsc-wait nv #'free-slot 5)
                                 (error "NetVSC: the host did not complete a send")))
      (netvsc-slot-address nv))))

(defun netvsc-post (nv length channel-type)
  "Sends the RNDIS message of LENGTH bytes in the next send slot (CHANNEL-TYPE 0 data, 1 control):
NVSP 107 with a GPA direct range for the slot, completion requested."
  (let* ((ch (netvsc/channel nv)) (slot (netvsc/next nv)) (address (netvsc-slot-address nv))
         (packet (vmbus-channel/packet ch))
         (deadline (+ (get-internal-real-time) internal-time-units-per-second)))
    (do () (nil)
      (%mem-set32 (+ packet 16) 0)                          ; reserved, one range
      (%mem-set32 (+ packet 20) 1)
      (%mem-set32 (+ packet 24) length)                     ; the range: bytes, offset, page
      (%mem-set32 (+ packet 28) (logand address 4095))
      (%mem-set64 (+ packet 32) (ash address -12))
      (let ((n (+ packet 40)))
        (%mem-zero n 32)
        (%mem-set32 n 107)
        (%mem-set32 (+ n 4) channel-type)
        (%mem-set32 (+ n 8) #xFFFFFFFF))                    ; no send buffer section
      (when (vmbus-send ch 9 40 32 1 (+ +netvsc-slot-transaction+ slot))
        (setf (aref (netvsc/busy nv) slot) t
              (netvsc/next nv) (mod (+ slot 1) +netvsc-slots+))
        (return t))
      (when (> (get-internal-real-time) deadline) (error "NetVSC: the ring stays full"))
      (netvsc-drain nv))))

(defun netvsc-send-frame (nic frame)
  "NIC-SEND for a NetVSC adapter: FRAME as an RNDIS PACKET_MSG; T."
  (let* ((nv (nic/rx nic)) (page (netvsc-slot nv)) (n (length frame)))
    (when (> n 1514) (error "Frame of ~D bytes is too long." n))
    (%mem-zero page +rndis-packet-header+)
    (%mem-set32 page 1)                                     ; PACKET_MSG
    (%mem-set32 (+ page 4) (+ +rndis-packet-header+ n))
    (%mem-set32 (+ page 8) (- +rndis-packet-header+ 8))   ; data offset, from +8
    (%mem-set32 (+ page 12) n)
    (dotimes (i n) (%mem-set8 (+ page +rndis-packet-header+ i) (aref frame i)))
    (netvsc-post nv (+ +rndis-packet-header+ n) 0)))

(defun netvsc-receive-frame (nic)
  "NIC-RECEIVE for a NetVSC adapter: the next frame received, or NIL."
  (let ((nv (nic/rx nic)))
    (unless (netvsc/frames nv) (netvsc-drain nv))
    (let ((items (netvsc/frames nv)))
      (setf (netvsc/frames nv) (cdr items))
      (car items))))

;;; ---- RNDIS control

(defun rndis-request (nv type words)
  "Sends RNDIS control message TYPE whose fields after the request ID are WORDS (32-bit each) and
waits for its completion: the completion, an octet vector whose status (at 12) was 0."
  (let* ((id (netvsc/request nv)) (page (netvsc-slot nv)) (length (+ 12 (* 4 (length words)))))
    (setf (netvsc/request nv) (+ id 1))
    (%mem-set32 page type)
    (%mem-set32 (+ page 4) length)
    (%mem-set32 (+ page 8) id)
    (do ((ws words (cdr ws)) (i 12 (+ i 4))) ((null ws)) (%mem-set32 (+ page i) (car ws)))
    (netvsc-post nv length 1)
    (let ((reply (netvsc-wait nv (lambda () (find id (netvsc/control nv) :key (lambda (r) (little-endian-u32 r 8))))
                               5)))
      (cond ((null reply)
             (let ((ch (netvsc/channel nv)))
               (error "no answer to RNDIS message ~D (outbound ring write ~D read ~D, inbound write ~D read ~D)"
                      type (%mem-ref32 (vmbus-channel/rings ch)) (%mem-ref32 (+ (vmbus-channel/rings ch) 4))
                      (%mem-ref32 (channel-in ch)) (%mem-ref32 (+ (channel-in ch) 4)))))
            ((/= (little-endian-u32 reply 12) 0)
             (error "RNDIS message ~D failed, status #x~X" type (little-endian-u32 reply 12)))
            (t (setf (netvsc/control nv) (remove reply (netvsc/control nv)))
               reply)))))

;;; ---- starting the adapter

(defun netvsc-open (relid connection)
  "Starts the adapter on channel RELID: its NIC, or a string saying why not."
  (let ((rings (hv-open relid)))
    (unless rings (return-from netvsc-open "the NetVSC channel did not open"))
    (let* ((ch (make-vmbus-channel relid connection rings))
           (version (dolist (v *netvsc-versions* nil)
                      (let ((p (nvsp-start ch 1)))                                 ; INIT: minimum, maximum
                        (%mem-set32 (+ p 4) v)
                        (%mem-set32 (+ p 8) v)
                        (let ((r (nvsp-call ch)))                                  ; INIT_COMPLETE, status 1
                          (when (and r (= (%mem-ref32 r) 2) (= (%mem-ref32 (+ r 12)) 1))
                            (return v)))))))
      (unless version (return-from netvsc-open "no NVSP version accepted"))
      (when (plusp *netvsc-trace*) (format t "~&NETVSC NVSP version #x~X~%" version))
      (when (>= version #x30002)                            ; NDIS configuration: MTU, VLAN capability
        (let ((p (nvsp-start ch 125)))
          (%mem-set32 (+ p 4) 1514)
          (%mem-set64 (+ p 12) 8)
          (nvsp-tell ch)))
      (let ((p (nvsp-start ch 100)))                       ; the NDIS version: 6.1, or 6.30 after NVSP 4
        (%mem-set32 (+ p 4) 6)
        (%mem-set32 (+ p 8) (if (<= version #x40000) 1 30))
        (nvsp-tell ch))
      (let* ((receive (dma-allocate (* 4096 +netvsc-receive-pages+)))
             (handle (hv-gpadl relid receive +netvsc-receive-pages+)))
        (when (zerop handle)
          (return-from netvsc-open (format nil "the receive buffer's GPADL failed: ~A" *hv-gpadl-problem*)))
        (let ((p (nvsp-start ch 101)))                     ; SEND_RECV_BUF: the GPADL, ID #xCAFE
          (%mem-set32 (+ p 4) handle)
          (%mem-set16 (+ p 8) #xCAFE)
          (let ((r (nvsp-call ch)))
            (unless (and r (= (%mem-ref32 r) 102) (= (%mem-ref32 (+ r 4)) 1))
              (return-from netvsc-open "the receive buffer was refused"))
            (when (plusp *netvsc-trace*)
              (format t "~&NETVSC receive buffer: ~D sections, the first ~D allocations of ~D bytes~%"
                      (%mem-ref32 (+ r 8)) (%mem-ref32 (+ r 20)) (%mem-ref32 (+ r 16))))))
        (let ((nv (make-netvsc ch receive (dma-allocate (* +netvsc-slots+ +netvsc-slot-bytes+)))))
          (rndis-request nv 2 '(1 0 #x4000))               ; INITIALIZE: RNDIS 1.0, 16 KiB transfers
          (let* ((r (rndis-request nv 4 '(#x01010101 0 20 0)))   ; QUERY OID_802_3_PERMANENT_ADDRESS
                 (at (+ 8 (little-endian-u32 r 20)))
                 (mac 0))
            (when (< (little-endian-u32 r 16) 6) (return-from netvsc-open "no MAC address"))
            (dotimes (i 6) (setq mac (+ (ash mac 8) (aref r (+ at i)))))
            ;; SET OID_GEN_CURRENT_PACKET_FILTER: directed, multicast, broadcast
            (rndis-request nv 5 '(#x0001010E 4 20 0 #x0B))
            (let ((nic (make-nic (format nil "Hyper-V NetVSC ~D (NVSP #x~X)" relid version) mac nv nil 0)))
              (setf (nic/wait-word nic) (channel-in ch)
                    (nic/receive-fn nic) #'netvsc-receive-frame
                    (nic/send-fn nic) #'netvsc-send-frame)
              nic)))))))

(defun hv-close (relid)
  "CLOSECHANNEL for RELID (no answer comes)."
  (let ((p (hv-message-start 7)))
    (%mem-set32 (+ p 8) relid)
    (hv-post *hv-connection* 12)))

(defun netvsc-start ()
  "Under Hyper-V, the first network adapter's NIC, started once a boot; a string saying why not; NIL
without a VMBus.  NETWORK-START tries it after virtio-net and e1000."
  (or *netvsc-nic*
      (when (vmbus-start)
        (let ((offer (find-if (lambda (o) (and (equal (first o) +netvsc-class+) (zerop (fourth o))))
                              *hv-offers*)))
          (if (null offer)
              "no network device (no virtio-net function, no Hyper-V network adapter)"
              (let ((nic (handler-case (netvsc-open (second offer) (third offer))
                           (error (e) (format nil "NetVSC: ~A" e)))))
                (if (stringp nic)
                    (hv-close (second offer))                  ; so that a later call starts afresh
                    (setq *netvsc-nic* nic))
                nic))))))
