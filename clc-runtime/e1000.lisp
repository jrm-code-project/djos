;;; -*- mode: lisp; -*-
;;; e1000.lisp: Intel's 8254x gigabit NICs (QEMU's e1000) and the 82574L (QEMU's e1000e) behind
;;; net.lisp's NIC (DECISIONS.md D105; DRIVERS.md 11; STRATEGY.md M9).
;;;
;;; Legacy descriptors only, which every member of the family takes: a receive ring of
;;; +E1000-RX-COUNT+ 2 KiB buffers and a transmit ring of +E1000-TX-COUNT+, both in the DMA pool.
;;; The device's MAC address is the one the EEPROM loaded into receive address 0 (else it is read
;;; through EERD).  Received frames interrupt by MSI where the function offers it, else on its INTx
;;; line (level-triggered, D98): an empty receive ring reads ICR, which quiets the device, and then
;;; unmasks the line.  NIC-START tries it after virtio-net.

(in-package "DJOS-SYSTEM")

(defconstant +e1000-rx-count+ 64 "Receive descriptors in the ring, including the slot withheld from hardware.")
(defconstant +e1000-tx-count+ 16 "Transmit descriptors in the ring, each with its own DMA buffer.")
(defconstant +e1000-buffer+ 2048 "Bytes reserved for a frame at each receive or transmit descriptor.")

;; registers (8254x Software Developer's Manual, 13)
(defconstant +e1000-ctrl+ #x0000 "BAR 0 byte offset of device control, including reset and link setup.")
(defconstant +e1000-status+ #x0008 "BAR 0 byte offset of device status, including link state and speed.")
(defconstant +e1000-eerd+ #x0014 "BAR 0 byte offset for requesting and reading a 16-bit EEPROM word.")
(defconstant +e1000-icr+ #x00C0 "BAR 0 byte offset of interrupt causes; a read acknowledges pending causes.")
(defconstant +e1000-ims+ #x00D0 "BAR 0 byte offset for enabling selected interrupt sources by writing ones.")
(defconstant +e1000-imc+ #x00D8 "BAR 0 byte offset for disabling selected interrupt sources by writing ones.")
(defconstant +e1000-rctl+ #x0100 "BAR 0 byte offset of receive control: filtering, buffer size and CRC stripping.")
(defconstant +e1000-tctl+ #x0400 "BAR 0 byte offset of transmit control: enable, padding and collision settings.")
(defconstant +e1000-tipg+ #x0410 "BAR 0 byte offset of the transmit interpacket gap settings.")
(defconstant +e1000-rdbal+ #x2800 "BAR 0 byte offset for the low 32 bits of the receive ring's DMA address.")
(defconstant +e1000-rdbah+ #x2804 "BAR 0 byte offset for the high 32 bits of the receive ring's DMA address.")
(defconstant +e1000-rdlen+ #x2808 "BAR 0 byte offset of the receive descriptor ring length in bytes.")
(defconstant +e1000-rdh+ #x2810 "BAR 0 byte offset of the next receive descriptor index for hardware.")
(defconstant +e1000-rdt+ #x2818 "BAR 0 byte offset of the receive tail index advanced to return buffers.")
(defconstant +e1000-rdtr+ #x2820 "BAR 0 byte offset of the receive interrupt delay timer, set to zero.")
(defconstant +e1000-tdbal+ #x3800 "BAR 0 byte offset for the low 32 bits of the transmit ring's DMA address.")
(defconstant +e1000-tdbah+ #x3804 "BAR 0 byte offset for the high 32 bits of the transmit ring's DMA address.")
(defconstant +e1000-tdlen+ #x3808 "BAR 0 byte offset of the transmit descriptor ring length in bytes.")
(defconstant +e1000-tdh+ #x3810 "BAR 0 byte offset of the next transmit descriptor index for hardware.")
(defconstant +e1000-tdt+ #x3818 "BAR 0 byte offset of the transmit tail index advanced to submit frames.")
(defconstant +e1000-mta+ #x5200 "BAR 0 byte offset of the first 32-bit word of the multicast filter table.")
(defconstant +e1000-ral+ #x5400 "BAR 0 byte offset of receive address zero's first four MAC octets.")
(defconstant +e1000-rah+ #x5404 "BAR 0 byte offset of receive address zero's last two MAC octets and valid bit.")

(defparameter *e1000-devices*
  '(#x1004 #x1008 #x1009 #x100C #x100D #x100E #x100F #x1010 #x1011 #x1012 #x1015 #x1016 #x1017
    #x1019 #x101A #x101D #x1026 #x1027 #x1028 #x1075 #x1076 #x1077 #x1078 #x1079 #x107A #x107B
    #x107C #x10D3)
  "The Intel device IDs the driver takes: the 8254x family, and the 82574L (10D3).")

(defstruct (e1000 (:conc-name e1000/) (:predicate e1000?)
                  (:constructor make-e1000 (registers rx-ring rx-buffers tx-ring tx-buffers vector eerd-82574)))
  "One Intel adapter's MMIO window, legacy descriptor rings and DMA buffers. RX-NEXT indexes
the next frame to collect and TX-NEXT the next descriptor to fill."
  (registers nil :read-only t)             ; the mapped register window (BAR 0)
  (rx-ring nil :read-only t) (rx-buffers nil :read-only t) (rx-next 0)
  (tx-ring nil :read-only t) (tx-buffers nil :read-only t) (tx-next 0)
  (vector nil :read-only t)                ; the interrupt vector, or 0 (polled)
  (eerd-82574 nil :read-only t))           ; EERD's layout: the 82574's, or the 8254x's

(defun e1000-functions ()
  "List enumerated PCI functions with Intel's vendor ID and a supported e1000 device ID."
  (remove-if-not (lambda (f) (and (= (logand (fourth f) #xFFFF) #x8086)
                                  (member (ash (fourth f) -16) *e1000-devices*)))
                 (pci-functions)))

(defun %e1000-ref (e register)
  "Read the 32-bit register at byte offset REGISTER in adapter E's MMIO window."
  (%mem-ref32 (+ (e1000/registers e) register)))
(defun %e1000-set (e register value)
  "Store VALUE in adapter E's 32-bit MMIO register at byte offset REGISTER."
  (%mem-set32 (+ (e1000/registers e) register) value))

(defun e1000-eeprom-word (e address)
  "Word ADDRESS of the EEPROM, read through EERD; NIL if the read does not finish."
  (multiple-value-bind (start done shift)
      (if (e1000/eerd-82574 e) (values 1 2 2) (values 1 16 8))
    (%e1000-set e +e1000-eerd+ (logior start (ash address shift)))
    (let ((deadline (+ (get-internal-real-time) 100)))
      (do () ((> (get-internal-real-time) deadline) nil)
        (let ((v (%e1000-ref e +e1000-eerd+)))
          (when (logtest v done) (return (ldb (byte 16 16) v))))))))

(defun e1000-mac (e)
  "Read the MAC from receive address 0 if valid and nonzero. Otherwise load it from EEPROM
and program receive address 0, returning NIL if any EEPROM read fails."
  (let ((low (%e1000-ref e +e1000-ral+)) (high (%e1000-ref e +e1000-rah+)))
    (if (and (logbitp 31 high) (or (plusp low) (plusp (logand high #xFFFF))))
        (logior (ash (ldb (byte 8 0) low) 40) (ash (ldb (byte 8 8) low) 32) (ash (ldb (byte 8 16) low) 24)
                (ash (ldb (byte 8 24) low) 16) (ash (ldb (byte 8 0) high) 8) (ldb (byte 8 8) high))
        (let ((w0 (e1000-eeprom-word e 0)) (w1 (e1000-eeprom-word e 1)) (w2 (e1000-eeprom-word e 2)))
          (when (and w0 w1 w2)
            (%e1000-set e +e1000-ral+ (logior w0 (ash w1 16)))
            (%e1000-set e +e1000-rah+ (logior w2 (ash 1 31)))
            (logior (ash (ldb (byte 8 0) w0) 40) (ash (ldb (byte 8 8) w0) 32) (ash (ldb (byte 8 0) w1) 24)
                    (ash (ldb (byte 8 8) w1) 16) (ash (ldb (byte 8 0) w2) 8) (ldb (byte 8 8) w2)))))))

(defun e1000-attach (bus device function)
  "Starts the e1000 function: the NIC, or a string saying why not."
  (let* ((id (ash (pci-read32 bus device function 0) -16))
         (base (pci-bar bus device function 0))
         (registers (%map-mmio base #x20000))
         (vector (allocate-vector))
         (msi (and (plusp vector) (pci-msi-enable bus device function vector)))
         (intx (if msi 0 (pci-intx-vector bus device function))))
    (unless msi (setq vector intx))
    ;; memory decoding and bus mastering; INTx only when the line is what interrupts
    (pci-write32 bus device function 4
                  (logior (logand (pci-read32 bus device function 4) #xFBFF) 6 (if (plusp intx) 0 #x400)))
    (let ((e (make-e1000 registers (net-dma (* 16 +e1000-rx-count+)) (net-dma (* +e1000-rx-count+ +e1000-buffer+))
                          (net-dma (* 16 +e1000-tx-count+)) (net-dma (* +e1000-tx-count+ +e1000-buffer+))
                          vector (= id #x10D3))))
      ;; interrupts off, then a reset
      (%e1000-set e +e1000-imc+ #xFFFFFFFF)
      (%e1000-set e +e1000-ctrl+ (logior (%e1000-ref e +e1000-ctrl+) (ash 1 26)))
      (let ((deadline (+ (get-internal-real-time) 100)))
        (do () ((or (not (logbitp 26 (%e1000-ref e +e1000-ctrl+))) (> (get-internal-real-time) deadline)))))
      (when (logbitp 26 (%e1000-ref e +e1000-ctrl+))
        (return-from e1000-attach "the reset did not finish"))
      (%e1000-set e +e1000-imc+ #xFFFFFFFF)
      (%e1000-ref e +e1000-icr+)
      ;; link up (SLU), speed detected; no link reset, no PHY reset, no VLANs, no loss-of-signal inversion
      (%e1000-set e +e1000-ctrl+ (logand (logior (%e1000-ref e +e1000-ctrl+) (ash 1 6) (ash 1 5))
                                          (lognot (logior (ash 1 3) (ash 1 7) (ash 1 30) (ash 1 31)))))
      (let ((mac (e1000-mac e)))
        (unless mac (return-from e1000-attach "no MAC address"))
        (dotimes (i 32) (%e1000-set e (+ +e1000-mta+ (* 4 i)) 0))
        ;; receive: every descriptor holds a buffer; the device owns all but one
        (let ((ring (e1000/rx-ring e)))
          (dotimes (i +e1000-rx-count+)
            (let ((d (+ ring (* 16 i))))
              (%mem-set64 d (+ (e1000/rx-buffers e) (* i +e1000-buffer+)))
              (%mem-set64 (+ d 8) 0)))
          (%e1000-set e +e1000-rdbal+ (logand ring #xFFFFFFFF))
          (%e1000-set e +e1000-rdbah+ (ash ring -32))
          (%e1000-set e +e1000-rdlen+ (* 16 +e1000-rx-count+))
          (%e1000-set e +e1000-rdh+ 0)
          (%e1000-set e +e1000-rdt+ (- +e1000-rx-count+ 1))
          (%e1000-set e +e1000-rdtr+ 0))
        ;; RCTL: enable, all multicast (IPv6 neighbor discovery), broadcast accept, 2048-byte buffers, strip the CRC
        (%e1000-set e +e1000-rctl+ (logior (ash 1 1) (ash 1 4) (ash 1 15) (ash 1 26)))
        ;; transmit
        (let ((ring (e1000/tx-ring e)))
          (dotimes (i +e1000-tx-count+)
            (let ((d (+ ring (* 16 i))))
              (%mem-set64 d (+ (e1000/tx-buffers e) (* i +e1000-buffer+)))
              (%mem-set64 (+ d 8) (ash 1 32))))     ; status DD: free
          (%e1000-set e +e1000-tdbal+ (logand ring #xFFFFFFFF))
          (%e1000-set e +e1000-tdbah+ (ash ring -32))
          (%e1000-set e +e1000-tdlen+ (* 16 +e1000-tx-count+))
          (%e1000-set e +e1000-tdh+ 0)
          (%e1000-set e +e1000-tdt+ 0))
        ;; TCTL: enable, pad short packets, collision threshold 15, collision distance 64; IPG 10/8/6
        (%e1000-set e +e1000-tctl+ (logior (ash 1 1) (ash 1 3) (ash #x0F 4) (ash #x40 12)))
        (%e1000-set e +e1000-tipg+ (logior 10 (ash 8 10) (ash 6 20)))
        ;; interrupts: receive timer, overrun, descriptors low, link status
        (when (plusp vector)
          (%e1000-set e +e1000-ims+ (logior (ash 1 7) (ash 1 6) (ash 1 4) (ash 1 2))))
        (let ((nic (make-nic (format nil "e1000 ~(~4,'0X~) at ~D:~D.~D~:[~; (MSI)~]~:[~; (INTx)~]"
                                      id bus device function msi (plusp intx))
                              mac e nil vector)))
          (setf (nic/receive-fn nic) #'e1000-receive
                (nic/send-fn nic) #'e1000-send)
          (when (plusp vector) (setf (nic/wait-word nic) (interrupt-counter-address vector)))
          nic)))))

(defun e1000-next-frame (e)
  "The frame in the next receive descriptor, if the device has filled it (the descriptor goes back to
the device), or NIL."
  (let* ((i (e1000/rx-next e))
         (d (+ (e1000/rx-ring e) (* 16 i)))
         (status (%mem-ref8 (+ d 12))))
    (when (logbitp 0 status)                    ; DD
      (let* ((length (%mem-ref16 (+ d 8)))
             (errors (%mem-ref8 (+ d 13)))
             (start (+ (e1000/rx-buffers e) (* i +e1000-buffer+)))
             (frame (if (or (plusp errors) (not (logbitp 1 status)))    ; an error, or not EOP: dropped
                        (make-array 0 :element-type '(unsigned-byte 8))
                        (let ((f (make-array length :element-type '(unsigned-byte 8))))
                          (dotimes (k length f) (setf (aref f k) (%mem-ref8 (+ start k))))))))
        (%mem-set64 (+ d 8) 0)
        (setf (e1000/rx-next e) (mod (+ i 1) +e1000-rx-count+))
        (%e1000-set e +e1000-rdt+ i)
        frame))))

(defun e1000-receive (nic)
  "The next frame NIC has received, or NIL.  With the ring empty, ICR is read (the device stops
asserting its interrupt) and an INTx line unmasked, then the ring is looked at once more."
  (let ((e (nic/rx nic)))
    (or (e1000-next-frame e)
        (progn (%e1000-ref e +e1000-icr+)
               (when (plusp (e1000/vector e)) (level-unmask (e1000/vector e)))
               (e1000-next-frame e)))))

(defun e1000-send (nic frame)
  "Sends FRAME in the next transmit descriptor and waits until the device has sent it; T, or NIL after
a second."
  (let* ((e (nic/rx nic))
         (i (e1000/tx-next e))
         (d (+ (e1000/tx-ring e) (* 16 i)))
         (buffer (+ (e1000/tx-buffers e) (* i +e1000-buffer+)))
         (length (length frame)))
    (when (> length 1514) (error "Frame of ~D bytes is too long." length))
    (let ((deadline (+ (get-internal-real-time) 1000)))
      (do () ((logbitp 0 (%mem-ref8 (+ d 12))))
        (when (> (get-internal-real-time) deadline) (return-from e1000-send nil))))
    (dotimes (k length) (%mem-set8 (+ buffer k) (aref frame k)))
    ;; length; command EOP, IFCS, RS; status cleared
    (%mem-set64 (+ d 8) (logior length (ash (logior 1 2 8) 24)))
    (mfence)
    (setf (e1000/tx-next e) (mod (+ i 1) +e1000-tx-count+))
    (%e1000-set e +e1000-tdt+ (e1000/tx-next e))
    (let ((deadline (+ (get-internal-real-time) 1000)))
      (do () ((logbitp 0 (%mem-ref8 (+ d 12))) t)
        (when (> (get-internal-real-time) deadline) (return nil))))))

(defun e1000-start ()
  "Try the first supported Intel function. Return its NIC, a failure string, or NIL if absent."
  (let ((f (first (e1000-functions))))
    (when f
      (destructuring-bind (bus device function id) f
        (declare (ignore id))
        (e1000-attach bus device function)))))
