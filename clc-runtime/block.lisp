;;; -*- mode: lisp; -*-
;;; Block devices (DRIVERS.md 9.2, 14; M6): a virtio-blk driver in Common Lisp, on the virtio PCI
;;; transport of virtio.lisp.  Requests complete by MSI-X: the thread that made one blocks on its
;;; queue's interrupt counter (D47) until the device has used it.  A function without MSI-X
;;; interrupts on its INTx line, level-triggered (D98): the driver reads the ISR status to quiet it and
;;; unmasks the line before it waits; without either it polls.  One request is in flight per device,
;;; under the device's mutex.
;;;
;;; A request is a chain of three descriptors in the queue's page: the 16-byte header (type,
;;; reserved, first sector), the data (in the device's DMA buffer, at most +BLOCK-BUFFER+ bytes per
;;; request; longer transfers are split), and the status byte.  A flush has no data descriptor.
;;;
;;; The interface is synchronous and counts 512-byte sectors: BLOCK-READ returns an octet vector,
;;; BLOCK-WRITE takes one.  The block layer of DRIVERS.md 14 (4 KiB blocks, continuations), GPT and
;;; the file systems come above it.

(in-package "DJOS-SYSTEM")

(defconstant +block-sector-bytes+ #.djos-constants:+sector-bytes+
  "Bytes per logical sector, the unit of block device capacities and request addresses.")
(defconstant +block-buffer+ (* 64 1024) "Bytes of data in one request: 128 sectors.")

(defstruct (block-device (:conc-name block-device/) (:predicate block-device?)
                         (:constructor make-block-device (name queue sectors read-only vector request buffer))
                         (:copier nil))
  "A disk addressed in 512-byte sectors. Requests use the device's virtqueue unless a driver
supplies a request function for another transport."
  (name nil :read-only t)
  (queue nil :read-only t)                                 ; its virtqueue (one)
  (sectors nil :read-only t)                               ; capacity in 512-byte sectors
  (read-only nil :read-only t)
  (vector nil :read-only t)                                ; the queue's MSI-X vector, its INTx line's vector, or 0 (polled)
  (request nil :read-only t)                               ; DMA: the header at 0, the status byte at 16
  buffer                                ; DMA: +BLOCK-BUFFER+ bytes of data
  (mutex (make-mutex :name "block device"))
  (reads 0) (writes 0)
  (request-fn nil)                      ; another driver's (lambda (d type sector bytes)), e.g. NVMe
  (max-bytes +block-buffer+)           ; data bytes in one request (at most +BLOCK-BUFFER+)
  (isr nil))                            ; virtio's ISR status (INTx, D98): reading it deasserts the line

(defmethod print-object ((d block-device) stream)
  "Print the device name and sector count, marking read-only disks."
  (print-unreadable-object (d stream :type t)
    (format stream "~A, ~D sectors~:[~; read-only~]" (block-device/name d) (block-device/sectors d)
            (block-device/read-only d))))

(defun virtio-blk-functions ()
  "The virtio-blk functions: vendor 1AF4, device 1042 (modern) or 1001 (transitional)."
  (remove-if-not (lambda (f) (member (fourth f) '(#x10421AF4 #x10011AF4))) (pci-functions)))

(defun virtio-isr (bus device function)
  "The mapped ISR status byte of a modern virtio function (capability type 3), or NIL."
  (some-pci-capability
   bus device function
   (lambda (cap)
     (when (and (= (pci-read8 bus device function cap) 9) (= (pci-read8 bus device function (+ cap 3)) 3))
       (let ((base (pci-bar bus device function (pci-read8 bus device function (+ cap 4)))))
         (and (plusp base) (%map-mmio (+ base (pci-read32 bus device function (+ cap 8))) 4096)))))))

(defun block-queue-setup (common notify multiplier msix &optional (interrupts (/= msix #xFFFF)))
  "Sets up queue 0 for requests of three descriptors, interrupting through MSI-X entry MSIX
(#xFFFF: none), or on INTx when INTERRUPTS without an entry; the queue (its BUFFERS slot unused)."
  (%mem-set16 (+ common 22) 0)
  (let ((size (min 64 (%mem-ref16 (+ common 24)))))
    (when (< size 3) (error "virtio-blk: queue 0 has ~D entries" size))
    (let ((page (dma-allocate 4096)))
      (%mem-set16 (+ common 24) size)
      (%mem-set16 (+ common 26) msix)
      (%mem-set64 (+ common 32) page)
      (%mem-set64 (+ common 40) (+ page 1024))
      (%mem-set64 (+ common 48) (+ page 2048))
      (%mem-set16 (+ page 1024) (if interrupts 0 1))          ; available ring: NO_INTERRUPT unless
      (%mem-set16 (+ common 28) 1)                            ; enable
      (make-virtqueue 0 size page 0 (+ notify (* multiplier (%mem-ref16 (+ common 30))))))))

(defun virtio-blk-attach (bus device function)
  "Starts the virtio-blk function: the BLOCK-DEVICE, or a string saying why not."
  ;; memory decoding, bus mastering, INTx off
  (pci-enable-bus-master bus device function)
  (let ((regions (virtio-regions bus device function))
        (vector (allocate-vector)))
    (unless regions (return-from virtio-blk-attach "virtio capabilities missing"))
    (destructuring-bind (common notify multiplier config) regions
      (flet ((status (s) (%mem-set8 (+ common 20) s))
             (features (select) (%mem-set32 common select) (%mem-ref32 (+ common 4))))
        (status 0)                                              ; reset
        (call-until-true 1 (lambda () (zerop (%mem-ref8 (+ common 20)))))
        (status 1)                                              ; ACKNOWLEDGE
        (status 3)                                              ; DRIVER
        (let ((low (features 0)) (high (features 1)))
          (unless (logbitp 0 high) (return-from virtio-blk-attach "VIRTIO_F_VERSION_1 not offered"))
          (%mem-set32 (+ common 8) 0)
          (%mem-set32 (+ common 12) (logand low (logior (ash 1 5) (ash 1 9))))   ; RO, FLUSH if offered
          (%mem-set32 (+ common 8) 1)
          ;; VIRTIO_F_VERSION_1, and VIRTIO_F_ACCESS_PLATFORM if offered: the device's DMA then goes
          ;; through the IOMMU (D110), whose domain maps the DMA pool at its own addresses
          (%mem-set32 (+ common 12) (logior 1 (logand high 2)))
          (status 11)                                           ; FEATURES_OK
          (unless (logbitp 3 (%mem-ref8 (+ common 20))) (return-from virtio-blk-attach "features refused"))
          (%mem-set16 (+ common 16) #xFFFF)                     ; no MSI-X vector for configuration
          (let* ((msix (and (plusp vector) (pci-msix-enable bus device function vector)))
                 (isr (and (not msix) (virtio-isr bus device function)))
                 (intx (if isr (pci-intx-vector bus device function) 0)))
            (unless msix (setq vector intx))
            (when (plusp intx)                                  ; INTx on (D98)
              (pci-write32 bus device function 4 (logand (pci-read32 bus device function 4) #xFBFF)))
            (let ((queue (block-queue-setup common notify multiplier (if msix 0 #xFFFF) (plusp vector)))
                  (sectors (%word config)))
              (status 15)                                       ; DRIVER_OK
              (%mem-set16 (+ common 22) 0)
              ;; the device answers #xFFFF if it could not take the MSI-X entry
              (when (and msix (= (%mem-ref16 (+ common 26)) #xFFFF))
                (setq vector 0))
              (let ((d (make-block-device (format nil "virtio-blk at ~D:~D.~D" bus device function)
                                           queue sectors (logbitp 5 low) vector
                                           (dma-allocate 64) (dma-allocate +block-buffer+))))
                (when (and (plusp vector) (not msix)) (setf (block-device/isr d) isr))
                d))))))))

(defvar *block-devices* :unknown "The block devices once BLOCK-DEVICES has looked for them.")

(defun attach-block-controllers (functions kind interrupt attach)
  "Call ATTACH with the bus, device and function of each of the PCI FUNCTIONS, controllers of the KIND named; the
BLOCK-DEVICEs of all.  ATTACH returns a list of them, or a string saying why there are none, as an error it signals
does.  Each is reported, with INTERRUPT, the name of what announces its completions."
  (mapcan (lambda (f)
            (destructuring-bind (bus device function &rest id) f
              (declare (ignore id))
              (let ((devices (handler-case (funcall attach bus device function)
                               (error (e) (format nil "~A" e)))))
                (cond ((stringp devices)
                       (format t "~&DJOS: block: ~A at ~D:~D.~D: ~A~%" kind bus device function devices)
                       '())
                      (t (dolist (d devices (copy-list devices))
                           (format t "~&DJOS: block: ~A, ~D sectors (~D MiB), ~:[polled~;~A vector ~D~]~%"
                                   (block-device/name d) (block-device/sectors d) (floor (block-device/sectors d) 2048)
                                   (plusp (block-device/vector d)) interrupt (block-device/vector d))))))))
          functions))

(defun block-devices ()
  "The block devices (virtio-blk, then NVMe namespaces, nvme.lisp, then SATA disks, ahci.lisp,
then Hyper-V SCSI LUNs, storvsc.lisp), started the first time this is called."
  (when (eq *block-devices* :unknown)
    (setq *block-devices*
          (append
          (mapcan
            (lambda (f)
              (destructuring-bind (bus device function &rest more) f   ; more: the PCI ID
                (declare (ignore more))
                (let ((d (virtio-blk-attach bus device function)))
                  (if (stringp d)
                      (progn (format t "~&DJOS: block: ~D:~D.~D: ~A~%" bus device function d) '())
                      (progn
                        (format t "~&DJOS: block: ~A, ~D sectors (~D MiB)~:[~;, read-only~], ~:[polled~;~:[MSI-X~;INTx~] vector ~D~]~%"
                                (block-device/name d) (block-device/sectors d)
                                (floor (block-device/sectors d) 2048) (block-device/read-only d)
                                (plusp (block-device/vector d)) (block-device/isr d) (block-device/vector d))
                        (list d))))))
            (virtio-blk-functions))
          (and (fboundp 'nvme-devices) (funcall 'nvme-devices))
          (and (fboundp 'ahci-devices) (funcall 'ahci-devices))
          (and (fboundp 'storvsc-devices) (funcall 'storvsc-devices)))))
  *block-devices*)

(defun block-request (d type sector bytes)
  "Makes one request of TYPE (0 read, 1 write, 4 flush) for BYTES of data in D's buffer from SECTOR
and waits for it; signals an error unless the device reports success.  The runlight shows I."
  (call-with-runlight 2 (lambda () (block-request-1 d type sector bytes))))

(defun block-request-1 (d type sector bytes)
  "Invoke D's request callback or submit a virtio descriptor chain and wait for completion,
checking for timeout and device errors."
  (when (block-device/request-fn d)
    (return-from block-request-1 (funcall (block-device/request-fn d) d type sector bytes)))
  (let* ((q (block-device/queue d)) (page (virtqueue/page q))
         (request (block-device/request d)) (vector (block-device/vector d)))
    (%mem-set32 request type)
    (%mem-set32 (+ request 4) 0)
    (%mem-set64 (+ request 8) sector)
    (%mem-set8 (+ request 16) #xFF)
    (flet ((descriptor (i address length flags next)
             (let ((p (+ page (* 16 i))))
               (%mem-set64 p address) (%mem-set32 (+ p 8) length)
               (%mem-set16 (+ p 12) flags) (%mem-set16 (+ p 14) next))))
      ;; flags: 1 NEXT, 2 WRITE (the device writes the buffer)
      (if (= type 4)
          (descriptor 0 request 16 1 2)
          (progn (descriptor 0 request 16 1 1)
                 (descriptor 1 (block-device/buffer d) bytes (if (= type 0) 3 1) 2)))
      (descriptor 2 (+ request 16) 1 2 0))
    (let ((seen (and (plusp vector) (interrupt-count vector)))
          (isr (block-device/isr d))
          (deadline (+ (get-internal-real-time) 30000)))
      (%virtqueue-publish q 0)
      (%virtqueue-kick q)
      (do () ((%virtqueue-next-used q))
        (when (> (get-internal-real-time) deadline)
          (error "~A: request ~D at sector ~D timed out" (block-device/name d) type sector))
        (if seen
            (progn (when isr (%mem-ref8 isr) (level-unmask vector))   ; INTx: quiet, then unmask (D98)
                   (%wait-word (interrupt-counter-address vector) seen 100)
                   (setq seen (interrupt-count vector)))
            (thread-yield)))
      (when isr (%mem-ref8 isr) (level-unmask vector)))
    (let ((status (%mem-ref8 (+ request 16))))
      (unless (zerop status)
        (error "~A: request ~D at sector ~D failed (status ~D)" (block-device/name d) type sector status)))))

(defun check-sectors (d first count)
  "Reject noninteger, negative or out-of-bounds ranges of COUNT sectors from FIRST on D."
  (unless (and (integerp first) (integerp count) (>= first 0) (>= count 0)
               (<= (+ first count) (block-device/sectors d)))
    (error "~A: sectors ~D to ~D are outside its ~D" (block-device/name d) first (+ first count)
           (block-device/sectors d))))

(defun resolve-block-device (d)
  "Resolve D as a block device or a zero-based index into BLOCK-DEVICES, signaling an error
otherwise."
  (cond ((block-device? d) d)
        ((and (integerp d) (< -1 d (length (block-devices)))) (nth d (block-devices)))
        (t (error "~S is not a block device" d))))

(defun block-read-into (device first offset out start count)
  "Store in OUT, an octet vector that is not displaced, from index START the COUNT bytes of DEVICE that begin OFFSET
bytes after the start of sector FIRST, and return OUT.  They go there from the device's buffer, with no vector between."
  (let* ((d (resolve-block-device device)) (end (+ offset count)) (sectors (ceiling end +block-sector-bytes+))
         (buffer (block-device/buffer d)))
    (check-sectors d first sectors)
    (unless (and (%octet-data out) (>= offset 0) (>= count 0) (<= 0 start (+ start count) (length out)))
      (error "~D bytes from index ~S do not fit the octet vector to read into" count start))
    (call-with-io-mutex (block-device/mutex d)
      (lambda ()
        (do ((done 0)) ((>= done sectors))
          (let* ((n (min (- sectors done) (floor (block-device/max-bytes d) +block-sector-bytes+)))
                 (base (* done +block-sector-bytes+)) (bytes (* n +block-sector-bytes+))
                 (from (max offset base)) (to (min end (+ base bytes))))
            (block-request d 0 (+ first done) bytes)
            (when (< from to)
              (%lap ((:rsi (+ buffer (- from base)) :raw) (:rdi (%octet-data out)) (:rdx (+ start (- from offset)) :raw)
                     (:rcx (- to from) :raw))
                  nil
                (add :rdi #.(- 16 djos-constants:+other-lowtag+))
                (add :rdi :rdx)
                (rep (movs :byte))))
            (incf done n)))
        (setf (block-device/reads d) (+ (block-device/reads d) sectors))))
    out))

(defun call-with-block-input (device first count function)
  "Read COUNT sectors of DEVICE from sector FIRST, no more than one request takes, and call FUNCTION with the address of
the device's buffer, which holds them until FUNCTION returns.  Return its value."
  (check-sectors device first count)
  (call-with-io-mutex (block-device/mutex device)
    (lambda ()
      (block-request device 0 first (* count +block-sector-bytes+))
      (setf (block-device/reads device) (+ (block-device/reads device) count))
      (funcall function (block-device/buffer device)))))

(defun block-read (device first count)
  "The COUNT sectors of DEVICE (a BLOCK-DEVICE, or its index in BLOCK-DEVICES) from sector FIRST, as
an octet vector."
  (check-sectors (resolve-block-device device) first count)
  (let ((bytes (* count +block-sector-bytes+)))
    (block-read-into device first 0 (make-array bytes :element-type '(unsigned-byte 8)) 0 bytes)))

(defun call-with-block-output (device producer consume)
  "Lease DEVICE's pinned request buffer to PRODUCER. CONSUME must submit each
filled buffer synchronously without reentering the block layer on this controller."
  (when (block-device/read-only device) (error "~A is read-only" (block-device/name device)))
  (call-with-io-mutex (block-device/mutex device)
    (lambda ()
      (funcall producer (block-device/buffer device) (block-device/max-bytes device) consume))))

(defun %block-write-buffer! (device first offset bytes)
  "Submit a sector-aligned slice under CALL-WITH-BLOCK-OUTPUT. Submit slices
in increasing order: fragmented writes slide the next run down to the DMA base."
  (unless (and (<= 0 offset (+ offset bytes) (block-device/max-bytes device))
               (plusp bytes) (zerop (mod bytes +block-sector-bytes+)))
    (error "Invalid block output range"))
  (let ((count (floor bytes +block-sector-bytes+)))
    (check-sectors device first count)
    (when (plusp offset)
      (let ((base (block-device/buffer device)))
        (%lap ((:rdi base :raw) (:rsi (+ base offset) :raw) (:rcx bytes :raw))
            nil (rep (movs :byte)))))
    (block-request device 1 first bytes)
    (setf (block-device/writes device) (+ (block-device/writes device) count))
    count))

(defun block-write (device first octets)
  "Writes OCTETS, a whole number of sectors, to DEVICE from sector FIRST; returns the sector count."
  (let* ((d (resolve-block-device device))
         (length (length octets))
         (count (floor length +block-sector-bytes+))
         (buffer (block-device/buffer d)))
    (unless (zerop (mod length +block-sector-bytes+))
      (error "~D bytes are not a whole number of sectors" length))
    (when (block-device/read-only d) (error "~A is read-only" (block-device/name d)))
    (check-sectors d first count)
    (call-with-io-mutex (block-device/mutex d)
      (lambda ()
        (do ((done 0)) ((>= done count))
          (let* ((n (min (- count done) (floor (block-device/max-bytes d) +block-sector-bytes+)))
                 (bytes (* n +block-sector-bytes+))
                 (base (* done +block-sector-bytes+)))
            (let ((data (%octet-data octets)))
              (if data
                  (%octets-to-memory data base buffer (ash bytes -2))
                  (dotimes (i bytes) (%mem-set8 (+ buffer i) (aref octets (+ base i))))))
            (block-request d 1 (+ first done) bytes)
            (incf done n)))
        (setf (block-device/writes d) (+ (block-device/writes d) count))))
    count))

(defun block-flush (device)
  "Request a cache flush on DEVICE and return T after the driver completes it. The command is
virtio-blk FLUSH, NVMe Flush, ATA FLUSH CACHE EXT or SCSI SYNCHRONIZE CACHE."
  (let ((d (resolve-block-device device)))
    (call-with-io-mutex (block-device/mutex d) (lambda () (block-request d 4 0 0)))
    t))

(import '(block-devices block-device block-device? block-device/name block-device/sectors
          block-device/read-only block-read block-write block-flush)
        "COMMON-LISP-USER")
