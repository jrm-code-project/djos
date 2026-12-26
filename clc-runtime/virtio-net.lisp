;;; -*- mode: lisp; -*-
;;; The virtio-net driver (DECISIONS.md D44, DRIVERS.md 11; split from net.lisp), and the NIC, which is what every
;;; network driver (e1000.lisp, netvsc.lisp too) hands net.lisp.
;;;
;;; The driver is the modern (virtio 1.x) PCI transport only (virtio.lisp), VIRTIO_F_VERSION_1 required: the
;;; same steps as the OS session's virtio-blk (storage.lisp), with a receive queue kept full of
;;; buffers and a transmit queue used one frame at a time.

(in-package "DJOS-SYSTEM")

;;; ---- virtio-net (virtio 1.x, 5.1)

(defstruct (nic (:conc-name nic/) (:predicate nic?) (:constructor make-nic (name mac rx tx vector)))
  "An Ethernet adapter using virtio queues or driver-supplied receive and send functions.
WAIT-WORD is the address to watch for incoming frames, or zero for polling."
  (name nil :read-only t) (mac nil :read-only t) (rx nil :read-only t) (tx nil :read-only t)
  (vector nil :read-only t)                                ; the interrupt vector of its receive queue, or 0 (polled)
  (wait-word 0)                         ; a 32-bit word that changes when a frame may have arrived, or 0
  (receive-fn nil)                      ; for another kind of device (Hyper-V's NetVSC, netvsc.lisp):
  (send-fn nil))                        ; functions of the NIC (and the frame) for NIC-RECEIVE, NIC-SEND

(defun virtio-net-functions ()
  "The virtio-net functions: vendor 1AF4, device 1041 (modern) or 1000 (transitional)."
  (remove-if-not (lambda (f) (member (fourth f) '(#x10411AF4 #x10001AF4))) (pci-functions)))

(defun virtio-net-attach (bus device function)
  "Starts the virtio-net function: the NIC, or a string saying why not."
  ;; memory decoding, bus mastering, INTx off
  (pci-enable-bus-master bus device function)
  (let ((regions (virtio-regions bus device function))
        (vector (allocate-vector)))
    (unless regions (return-from virtio-net-attach "virtio capabilities missing"))
    (destructuring-bind (common notify multiplier config) regions
      (flet ((status (s) (%mem-set8 (+ common 20) s))
             (features (select) (%mem-set32 common select) (%mem-ref32 (+ common 4))))
        (status 0)                                              ; reset
        (call-until-true 1 (lambda () (zerop (%mem-ref8 (+ common 20)))))
        (status 1)                                              ; ACKNOWLEDGE
        (status 3)                                              ; DRIVER
        (let ((low (features 0)) (high (features 1)))
          (unless (logbitp 0 high) (return-from virtio-net-attach "VIRTIO_F_VERSION_1 not offered"))
          (%mem-set32 (+ common 8) 0)
          (%mem-set32 (+ common 12) (logand low 32))            ; VIRTIO_NET_F_MAC, if offered
          (%mem-set32 (+ common 8) 1)
          ;; VIRTIO_F_VERSION_1, and VIRTIO_F_ACCESS_PLATFORM if offered: the device's DMA then goes
          ;; through the IOMMU (D110), whose domain maps the DMA pool at its own addresses
          (%mem-set32 (+ common 12) (logior 1 (logand high 2)))
          (status 11)                                           ; FEATURES_OK
          (unless (logbitp 3 (%mem-ref8 (+ common 20))) (return-from virtio-net-attach "features refused"))
          (%mem-set16 (+ common 16) #xFFFF)                     ; no MSI-X vector for configuration
          ;; received frames interrupt through MSI-X entry 0 (D47), when there is a vector for it
          (unless (and (plusp vector) (pci-msix-enable bus device function vector))
            (setq vector 0))
          (let* ((receive (virtqueue-setup common notify multiplier 0 64 (if (plusp vector) 0 #xFFFF)))
                 (transmit (virtqueue-setup common notify multiplier 1 64))
                 (mac (if (logbitp 5 low)
                          (let ((m 0)) (dotimes (i 6 m) (setq m (+ (ash m 8) (%mem-ref8 (+ config i))))))
                          #x525400DA05EE)))
            ;; receive buffers are device-writable, and all of them are the device's
            (dotimes (i (virtqueue/size receive))
              (%mem-set16 (+ (virtqueue/page receive) (* 16 i) 12) 2)
              (%virtqueue-publish receive i))
            (status 15)                                         ; DRIVER_OK
            (%virtqueue-kick receive)
            ;; the device answers #xFFFF if it could not take the MSI-X entry
            (%mem-set16 (+ common 22) 0)
            (when (and (plusp vector) (= (%mem-ref16 (+ common 26)) #xFFFF))
              (setq vector 0))
            (let ((nic (make-nic (format nil "virtio-net at ~D:~D.~D" bus device function) mac receive transmit
                                  vector)))
              (when (plusp vector) (setf (nic/wait-word nic) (interrupt-counter-address vector)))
              nic)))))))

(defun nic-receive (nic)
  "The next frame NIC has received (a byte vector, without the virtio header), or NIL."
  (when (nic/receive-fn nic) (return-from nic-receive (funcall (nic/receive-fn nic) nic)))
  (let* ((q (nic/rx nic)) (element (%virtqueue-next-used q)))
    (when element
      (let* ((descriptor (car element))
             (length (max 0 (- (cdr element) +net-header+)))
             (start (+ (virtqueue/buffers q) (* descriptor +net-buffer+) +net-header+))
             (frame (make-array length :element-type '(unsigned-byte 8))))
        (dotimes (i length) (setf (aref frame i) (%mem-ref8 (+ start i))))
        (%virtqueue-publish q descriptor)                       ; the buffer goes back to the device
        (%virtqueue-kick q)
        frame))))

(defun nic-send (nic frame)
  "Send the Ethernet frame FRAME through NIC with the I/O runlight lit. Return the driver's
send result; the virtio path returns T on completion or NIL after a second."
  (call-with-runlight 2 (lambda () (%nic-send-1 nic frame))))

(defun %nic-send-1 (nic frame)
  "Delegate FRAME to NIC's send function if present. Otherwise prepend a zeroed virtio header,
publish the transmit descriptor and poll for completion for up to a second."
  (when (nic/send-fn nic) (return-from %nic-send-1 (funcall (nic/send-fn nic) nic frame)))
  (let* ((q (nic/tx nic))
         (descriptor (mod (virtqueue/avail q) (virtqueue/size q)))
         (buffer (+ (virtqueue/buffers q) (* descriptor +net-buffer+)))
         (length (length frame)))
    (when (> length (- +net-buffer+ +net-header+)) (error "Frame of ~D bytes is too long." length))
    (dotimes (i +net-header+) (%mem-set8 (+ buffer i) 0))
    (dotimes (i length) (%mem-set8 (+ buffer +net-header+ i) (aref frame i)))
    (%mem-set32 (+ (virtqueue/page q) (* 16 descriptor) 8) (+ +net-header+ length))
    (%virtqueue-publish q descriptor)
    (%virtqueue-kick q)
    (let ((deadline (+ (get-internal-real-time) 1000)))
      (do () ((%virtqueue-next-used q) t)
        (when (> (get-internal-real-time) deadline) (return nil))))))
