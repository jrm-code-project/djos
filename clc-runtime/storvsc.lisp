;;; -*- mode: lisp; -*-
;;; StorVSC (DATA-DISK.md 8-9; M6; DECISIONS.md D53): the Hyper-V synthetic SCSI controller in Common
;;; Lisp, below the block interface of block.lisp.  Each direct-access LUN with 512-byte sectors
;;; becomes a BLOCK-DEVICE whose requests go through STORVSC-REQUEST, so BLOCK-READ, BLOCK-WRITE,
;;; BLOCK-FLUSH, GPT and FAT32 work on it unchanged.  It is the old compiler's driver (vmbus.lisp),
;;; whose message layouts follow the Linux and FreeBSD drivers, on the VMBus connection of
;;; system.lisp (VMBUS-START).
;;;
;;; The channel's rings are 64 KiB each way, its inbound interrupt is masked: a thread waiting for
;;; a completion blocks on the inbound ring's write index (D47's %WAIT-WORD), which the host changes
;;; when it adds a packet.  One command is in flight per channel, under its mutex (its LUNs share
;;; it).  Data moves through the device's 64 KiB DMA buffer, described by a GPA direct range.

(in-package "DJOS-SYSTEM")

(defparameter +storvsc-class+ '(#xD9 #x63 #x61 #xBA #xA1 #x04 #x29 #x4D #xB6 #x05 #x72 #xE2 #xFF #xB1 #xDC #x7F)
  "The SCSI controller's interface class BA6163D9-04A1-4D29-B605-72E2FFB1DC7F, as bytes.")

(defconstant +ring-bytes+ 65536 "Data bytes of each ring (HV-OPEN: 16 pages after the header page).")

(defstruct (vmbus-channel (:conc-name vmbus-channel/) (:predicate vmbus-channel?)
                          (:constructor make-vmbus-channel (relid connection rings)) (:copier nil))
  "An open Hyper-V channel with outbound and inbound rings, packet workspace and transaction
counter. StorVSC serializes its LUNs' use of the shared data buffer with the channel mutex."
  (relid nil :read-only t) (connection nil :read-only t)
  (rings nil :read-only t)                                 ; outbound ring header; the inbound one is 17 pages on
  (packet (dma-allocate 8192) :read-only t)              ; the packet being built at 0, the last one read at 4096
  (request (dma-allocate 4096) :read-only t)             ; the last reply's vstor packet at 0, scratch beyond
  (transaction 1)
  (max-bytes +block-buffer+)
  (buffer (dma-allocate +block-buffer+) :read-only t)   ; data, shared by the channel's LUNs
  (mutex (make-mutex :name "StorVSC channel") :read-only t))

(defun channel-in (ch)
  "Return the address of CH's inbound ring header, immediately after the outbound ring."
  (+ (vmbus-channel/rings ch) (* 17 4096)))

(defun ring-copy (header offset address n into-ring-p)
  "Copies N bytes between ADDRESS and the ring at HEADER from OFFSET, wrapping at its end; the
offset after them."
  (let* ((data (+ header 4096)) (first (min n (- +ring-bytes+ offset))))
    (if into-ring-p
        (progn (%mem-move (+ data offset) address first)
               (when (< first n) (%mem-move data (+ address first) (- n first))))
        (progn (%mem-move address (+ data offset) first)
               (when (< first n) (%mem-move (+ address first) data (- n first)))))
    (mod (+ offset n) +ring-bytes+)))

(defun vmbus-send (ch type descriptor payload &optional (flags 1) transaction)
  "Sends the packet built in the channel's packet page (DESCRIPTOR bytes of header, then PAYLOAD
bytes) with FLAGS (1: completion requested) and TRANSACTION, by default the channel's next
transaction ID; the transaction ID, or NIL if the ring is full."
  (let* ((packet (vmbus-channel/packet ch)) (out (vmbus-channel/rings ch))
         (total (* 8 (ceiling (+ descriptor payload) 8)))
         (write (%mem-ref32 out)) (read (%mem-ref32 (+ out 4)))
         (free (if (>= write read) (- +ring-bytes+ (- write read)) (- read write))))
    (when (> free (+ total 8))
      (let ((transaction (or transaction (vmbus-channel/transaction ch))))
        (when (= transaction (vmbus-channel/transaction ch))
          (setf (vmbus-channel/transaction ch) (+ transaction 1)))
        (%mem-set16 packet type)
        (%mem-set16 (+ packet 2) (floor descriptor 8))
        (%mem-set16 (+ packet 4) (floor total 8))
        (%mem-set16 (+ packet 6) flags)
        (%mem-set64 (+ packet 8) transaction)
        (%mem-set32 (+ packet total) 0)                   ; the trailer: the old write index << 32
        (%mem-set32 (+ packet total 4) write)
        (ring-copy out write packet (+ total 8) t)
        (mfence)
        (%mem-set32 out (mod (+ write total 8) +ring-bytes+))
        (mfence)
        (%hypercall-fast *hv-hypercall* (+ 93 (ash 1 16)) (vmbus-channel/connection ch))   ; HvSignalEvent
        transaction))))

(defun vmbus-read (ch)
  "The next inbound packet, copied to the packet page + 4096: its type, or 0 if the ring is empty."
  (let* ((in (channel-in ch)) (to (+ (vmbus-channel/packet ch) 4096))
         (write (%mem-ref32 in)) (read (%mem-ref32 (+ in 4))))
    (if (= write read)
        0
        (progn (ring-copy in read to 16 nil)
               (let ((total (* 8 (%mem-ref16 (+ to 4)))))
                 (when (> total 4096) (error "VMBus: an inbound packet of ~D bytes" total))
                 (ring-copy in read to total nil)
                 (mfence)
                 (%mem-set32 (+ in 4) (mod (+ read total 8) +ring-bytes+))
                 (%mem-ref16 to))))))

(defun vmbus-wait (ch transaction)
  "Waits for the completion of TRANSACTION, skipping other packets: the address of its payload."
  (let ((in (channel-in ch)) (to (+ (vmbus-channel/packet ch) 4096))
        (deadline (+ (get-internal-real-time) (* 60 internal-time-units-per-second))))
    (do () (nil)
      (let* ((seen (%mem-ref32 in)) (type (vmbus-read ch)))
        (cond ((and (= type 11) (= (+ (%mem-ref32 (+ to 8)) (ash (%mem-ref32 (+ to 12)) 32)) transaction))
               (return (+ to (* 8 (%mem-ref16 (+ to 2))))))
              ((/= type 0))
              ((> (get-internal-real-time) deadline)
               (error "VMBus: transaction ~D timed out" transaction))
              (t (%wait-word in seen 10)))))))

;;; ---- vstor packets: operation, flags (1 = completion requested), status, then 52 bytes of body

(defun vstor-start (ch operation)
  "Clear CH's outgoing vstor payload, set OPERATION and the completion request flag, and return the
payload address."
  (let ((v (+ (vmbus-channel/packet ch) 16)))
    (%mem-zero v 64) (%mem-set32 v operation) (%mem-set32 (+ v 4) 1)
    v))

(defun vstor-call (ch)
  "Sends the vstor packet VSTOR-START built, in-band, and waits: the reply's status (0 success),
or -1."
  (let ((transaction (vmbus-send ch 6 16 64)))
    (if (null transaction)
        -1
        (let ((reply (vmbus-wait ch transaction)))
          (if (= (%mem-ref32 reply) 1) (%mem-ref32 (+ reply 8)) -1)))))

(defun storvsc-initialize (ch)
  "Negotiate a storage protocol version on CH and limit transfers to the controller's reported
maximum when applicable."
  (vstor-start ch 7)
  (unless (zerop (vstor-call ch)) (error "StorVSC: BEGIN_INITIALIZATION refused"))
  (unless (dolist (version '(#x0602 #x0600 #x0501) nil)
            (let ((v (vstor-start ch 9)))
              (%mem-set16 (+ v 12) version)
              (when (zerop (vstor-call ch)) (return t))))
    (error "StorVSC: no protocol version accepted"))
  (vstor-start ch 10)                                    ; QUERY_PROPERTIES: the maximum transfer
  (when (zerop (vstor-call ch))
    (let* ((to (+ (vmbus-channel/packet ch) 4096))
           (max (%mem-ref32 (+ to (* 8 (%mem-ref16 (+ to 2))) 24))))
      (when (and (>= max 4096) (< max +block-buffer+))
        (setf (vmbus-channel/max-bytes ch) (logand max (lognot 4095))))))
  (vstor-start ch 8)
  (unless (zerop (vstor-call ch)) (error "StorVSC: END_INITIALIZATION refused")))

(defun scsi (ch lun cdb direction address count)
  "One SCSI command (DATA-DISK.md 9.3): CDB a list of bytes, DIRECTION 0 write, 1 read, 2 none,
COUNT bytes at ADDRESS.  Returns the SRB status (1 success) and keeps the reply at the channel's
request page."
  (let ((v (vstor-start ch 3)) (packet (vmbus-channel/packet ch)))
    (%mem-set16 (+ v 12) 52)                              ; length
    (%mem-set8 (+ v 19) lun)
    (%mem-set8 (+ v 20) (length cdb))
    (%mem-set8 (+ v 21) 20)                               ; sense-info length
    (%mem-set8 (+ v 22) direction)
    (%mem-set32 (+ v 24) count)
    (do ((bytes cdb (cdr bytes)) (i 28 (+ i 1))) ((null bytes)) (%mem-set8 (+ v i) (car bytes)))
    (%mem-set8 (+ v 51) 32)                               ; queue action: simple tag
    (%mem-set32 (+ v 52) (logior 10 (case direction (0 128) (1 64) (t 0))))
    (%mem-set32 (+ v 56) 60)                              ; timeout, seconds
    (let ((transaction
            (if (zerop count)
                (vmbus-send ch 6 16 64)
                ;; GPA direct: reserved, range count, then the byte count, the offset and the pages;
                ;; the vstor packet moves after the range
                (let* ((offset (logand address 4095))
                       (pages (ceiling (+ offset count) 4096))
                       (descriptor (+ 32 (* 8 pages)))
                       (scratch (+ (vmbus-channel/request ch) 512)))
                  (%mem-move scratch v 64)
                  (%mem-move (+ packet descriptor) scratch 64)
                  (%mem-set32 (+ packet 16) 0)
                  (%mem-set32 (+ packet 20) 1)
                  (%mem-set32 (+ packet 24) count)
                  (%mem-set32 (+ packet 28) offset)
                  (dotimes (k pages) (%mem-set64 (+ packet 32 (* 8 k)) (+ (ash address -12) k)))
                  (vmbus-send ch 9 descriptor 64)))))
      (if (null transaction)
          0
          (let ((reply (vmbus-wait ch transaction)))
            (%mem-move (vmbus-channel/request ch) reply 64)
            (logand (%mem-ref8 (+ reply 14)) 63))))))

(defun scsi-ok? (ch lun cdb direction address count)
  "SCSI, retried once after UNIT ATTENTION; true on success."
  (or (= (scsi ch lun cdb direction address count) 1)
      (let ((r (vmbus-channel/request ch)))
        (and (= (%mem-ref8 (+ r 15)) 2)                   ; CHECK CONDITION
             (= (logand (%mem-ref8 (+ r 30)) 15) 6)       ; sense key UNIT ATTENTION
             (= (scsi ch lun cdb direction address count) 1)))))

(defun be-bytes (n count)
  "Return the low COUNT bytes of N as a list in big-endian order for a SCSI command."
  (let ((bytes '()))
    (dotimes (i count bytes) (push (logand (ash n (* -8 i)) 255) bytes))))

(defun mem-be32 (a)
  "Read an unsigned big-endian 32-bit integer from memory at A."
  (+ (ash (%mem-ref8 a) 24) (ash (%mem-ref8 (+ a 1)) 16) (ash (%mem-ref8 (+ a 2)) 8) (%mem-ref8 (+ a 3))))

(defun storvsc-request (d lun type sector bytes)
  "Block layer request TYPE (0 read, 1 write, 4 flush) of BYTES in the buffer from SECTOR on LUN of
D's channel (D's QUEUE slot)."
  (let* ((ch (block-device/queue d)) (buffer (vmbus-channel/buffer ch)))
    (unless (case type
              (4 (scsi-ok? ch lun '(#x35 0 0 0 0 0 0 0 0 0) 2 0 0))          ; SYNCHRONIZE CACHE(10)
              (t (let ((count (floor bytes +block-sector-bytes+)))                  ; READ(16), WRITE(16)
                   (scsi-ok? ch lun (append (list (if (= type 0) #x88 #x8A) 0) (be-bytes sector 8)
                                              (be-bytes count 4) (list 0 0))
                               (if (= type 0) 1 0) buffer bytes))))
      (error "~A: request ~D at sector ~D failed (SRB status ~D, SCSI status ~D)" (block-device/name d)
             type sector (logand (%mem-ref8 (+ (vmbus-channel/request ch) 14)) 63)
             (%mem-ref8 (+ (vmbus-channel/request ch) 15))))
    nil))

(defun storvsc-luns (ch relid)
  "The direct-access LUNs of target 0 with 512-byte sectors, as BLOCK-DEVICEs."
  (let ((buffer (+ (vmbus-channel/request ch) 1024)) (devices '()))
    (dotimes (lun 16 (nreverse devices))
      (let ((d (progn
                 (%mem-zero buffer 64)
                 (when (and (scsi-ok? ch lun '(18 0 0 0 36 0) 1 buffer 36)               ; INQUIRY
                            (zerop (%mem-ref8 buffer)))                                ; direct access
                   (%mem-zero buffer 64)
                   (when (scsi-ok? ch lun '(#x9E #x10 0 0 0 0 0 0 0 0 0 0 0 32 0 0) 1 buffer 32) ; READ CAPACITY(16)
                     (let ((last (+ (ash (mem-be32 buffer) 32) (mem-be32 (+ buffer 4))))
                           (block-bytes (mem-be32 (+ buffer 8))))
                       (if (/= block-bytes 512)
                           (format nil "LUN ~D has ~D-byte sectors (512 only)" lun block-bytes)
                           (let ((d (make-block-device (format nil "Hyper-V SCSI ~D, LUN ~D" relid lun)
                                                        ch (+ last 1) nil 0 nil (vmbus-channel/buffer ch))))
                             (setf (block-device/mutex d) (vmbus-channel/mutex ch)
                                   (block-device/max-bytes d) (vmbus-channel/max-bytes ch)
                                   (block-device/request-fn d)
                                   (let ((lun lun)) (lambda (d type sector bytes) (storvsc-request d lun type sector bytes))))
                             d))))))))
        (cond ((stringp d) (format t "~&DJOS: block: ~A~%" d))
              (d (push d devices)))))))

(defun storvsc-devices ()
  "Under Hyper-V, opens each SCSI controller's primary channel; their LUNs as BLOCK-DEVICEs (BLOCK-DEVICES
calls this)."
  (when (vmbus-start)
    (let ((devices '()))
      (dolist (offer *hv-offers* devices)
        (destructuring-bind (class relid connection sub-channel &rest more) offer
          (declare (ignore more))
          (when (and (equal class +storvsc-class+) (zerop sub-channel))
            (setq devices
                  (append devices
                          (handler-case
                              (let ((rings (hv-open relid)))
                                (if (null rings)
                                    (progn (format t "~&DJOS: block: the SCSI channel ~D did not open~%" relid) '())
                                    (let ((ch (make-vmbus-channel relid connection rings)))
                                      (storvsc-initialize ch)
                                      (let ((ds (storvsc-luns ch relid)))
                                        (dolist (d ds ds)
                                          (format t "~&DJOS: block: ~A, ~D sectors (~D MiB)~%" (block-device/name d)
                                                  (block-device/sectors d) (floor (block-device/sectors d) 2048)))))))
                            (error (e) (format t "~&DJOS: block: SCSI channel ~D: ~A~%" relid e) '()))))))))))
