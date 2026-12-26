;;; -*- mode: lisp; -*-
;;; The virtio 1.x PCI transport (split from net.lisp) of virtio-net.lisp and block.lisp: the structures a
;;; device's vendor capabilities point at, and split virtqueues.

(in-package "DJOS-SYSTEM")

;;; ---- virtio over PCI (virtio 1.x, 4.1): the structures the vendor capabilities point at

(defun virtio-regions (bus device function)
  "The common configuration, notify base, notify multiplier and device configuration of a modern
virtio function, each mapped; NIL if a capability is missing."
  (let ((common nil) (notify nil) (multiplier 0) (config nil))
    (some-pci-capability
     bus device function
     (lambda (cap)
       (when (= (pci-read8 bus device function cap) 9)               ; vendor-specific
         (let* ((bar (pci-read8 bus device function (+ cap 4)))
                (base (pci-bar bus device function bar))
                (offset (pci-read32 bus device function (+ cap 8)))
                (length (pci-read32 bus device function (+ cap 12)))
                (address (and (plusp base) (%map-mmio (+ base offset) length))))
           (case (pci-read8 bus device function (+ cap 3))
             (1 (setq common address))
             (2 (setq notify address multiplier (pci-read32 bus device function (+ cap 16))))
             (4 (setq config address)))))
       nil))                                                         ; go on to the next
    (and common notify config (list common notify multiplier config))))

;;; A virtqueue in one DMA page: SIZE descriptors at 0 (16 bytes each), the available ring at 1024,
;;; the used ring at 2048 (SIZE at most 64), and SIZE buffers of +NET-BUFFER+ bytes elsewhere.

(defconstant +net-buffer+ 2048 "Bytes in each receive and transmit buffer: a frame and its header.")
(defconstant +net-header+ 12 "The virtio-net header before each frame (struct virtio_net_hdr, VERSION_1).")

(defstruct (virtqueue (:conc-name virtqueue/)
                      (:predicate virtqueue?) (:constructor make-virtqueue (index size page buffers notify)))
  "A split virtio queue with descriptors and both rings in one DMA page. AVAIL and USED track
the driver's progress publishing buffers and consuming completions, respectively."
  (index nil :read-only t) (size nil :read-only t) (page nil :read-only t)
  (buffers nil :read-only t) (notify nil :read-only t)
  (avail 0)                             ; the next available index the driver will publish
  (used 0))                             ; the used index the driver has seen

(defun virtqueue-setup (common notify multiplier index size-limit &optional (msix #xFFFF))
  "Sets up queue INDEX with at most SIZE-LIMIT entries, interrupting through MSI-X entry MSIX
(#xFFFF: none); the queue."
  (%mem-set16 (+ common 22) index)
  (let ((size (min size-limit (%mem-ref16 (+ common 24)))))
    (when (zerop size) (error "virtio: queue ~D does not exist" index))
    (let ((page (dma-allocate 4096)) (buffers (dma-allocate (* size +net-buffer+))))
      (%mem-set16 (+ common 24) size)
      (%mem-set16 (+ common 26) msix)
      (%mem-set64 (+ common 32) page)
      (%mem-set64 (+ common 40) (+ page 1024))
      (%mem-set64 (+ common 48) (+ page 2048))
      (%mem-set16 (+ page 1024) (if (= msix #xFFFF) 1 0))     ; available ring: NO_INTERRUPT unless
      (dotimes (i size)
        (let ((d (+ page (* 16 i))))
          (%mem-set64 d (+ buffers (* i +net-buffer+)))
          (%mem-set32 (+ d 8) +net-buffer+)))
      (%mem-set16 (+ common 28) 1)                            ; enable
      (make-virtqueue index size page buffers
                       (+ notify (* multiplier (%mem-ref16 (+ common 30))))))))

(defun %virtqueue-publish (q descriptor)
  "Makes DESCRIPTOR available to the device (it is notified separately)."
  (let ((page (virtqueue/page q)) (avail (virtqueue/avail q)))
    (%mem-set16 (+ page 1024 4 (* 2 (mod avail (virtqueue/size q)))) descriptor)
    (mfence)
    (setq avail (logand (+ avail 1) #xFFFF))
    (%mem-set16 (+ page 1024 2) avail)
    (setf (virtqueue/avail q) avail)))

(defun %virtqueue-kick (q)
  "Tells the device that queue Q has new available buffers."
  (mfence)
  (%mem-set16 (virtqueue/notify q) (virtqueue/index q)))

(defun %virtqueue-next-used (q)
  "The next element the device has used, as (descriptor . length), or NIL."
  (let ((page (virtqueue/page q)) (used (virtqueue/used q)))
    (unless (= used (%mem-ref16 (+ page 2048 2)))
      (let ((element (+ page 2048 4 (* 8 (mod used (virtqueue/size q))))))
        (setf (virtqueue/used q) (logand (+ used 1) #xFFFF))
        (cons (%mem-ref32 element) (%mem-ref32 (+ element 4)))))))
