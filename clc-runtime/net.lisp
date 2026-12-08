;;; -*- mode: lisp; -*-
;;; The network, first part (DECISIONS.md D44, DRIVERS.md 11): a virtio-net driver over PCI and the
;;; link and network layers above it, Ethernet, ARP, IPv4 and ICMP echo, in Common Lisp.
;;;
;;; Everything is polled, as the Hyper-V keyboard is (system.lisp): the device gets no interrupt
;;; (INTx disabled, no MSI-X vector, the rings' NO_INTERRUPT flag), and whatever waits for the
;;; network calls %NET-POLL, which takes every frame the device has received and answers or records
;;; it.  The driver is the modern (virtio 1.x) PCI transport only, VIRTIO_F_VERSION_1 required: the
;;; same steps as the OS session's virtio-blk (storage.lisp), with a receive queue kept full of
;;; buffers and a transmit queue used one frame at a time.
;;;
;;; Addresses are integers: an IPv4 address the 32-bit number of its four bytes (10.0.2.15 is
;;; #x0A00020F), a MAC address the 48-bit number of its six.  Until DHCP comes, NETWORK-START takes
;;; the address and gateway it is given, by default those of QEMU's user network (10.0.2.15 on
;;; 10.0.2.0/24, gateway 10.0.2.2, DNS 10.0.2.3).

(in-package "DJOS-SYSTEM")

;;; ---- PCI configuration space (mechanism 1: ports CF8 and CFC)

(defun %pci-address (bus device function offset)
  (logior #x80000000 (ash bus 16) (ash device 11) (ash function 8) (logand offset #xFC)))

(defun %pci-read32 (bus device function offset)
  (%io-out32 #xCF8 (%pci-address bus device function offset))
  (%io-in32 #xCFC))

(defun %pci-write32 (bus device function offset value)
  (%io-out32 #xCF8 (%pci-address bus device function offset))
  (%io-out32 #xCFC value))

(defun %pci-read8 (bus device function offset)
  (ldb (byte 8 (* 8 (logand offset 3))) (%pci-read32 bus device function offset)))

(defun %pci-functions ()
  "The PCI functions present: a list of (bus device function vendor-and-device-id)."
  (let ((found '()))
    (dotimes (bus 256 (nreverse found))
      (dotimes (device 32)
        (let ((id (%pci-read32 bus device 0 0)))
          (unless (= (logand id #xFFFF) #xFFFF)
            (push (list bus device 0 id) found)
            (when (logbitp 7 (%pci-read8 bus device 0 14))      ; multi-function
              (loop for function from 1 below 8
                    do (let ((id (%pci-read32 bus device function 0)))
                         (unless (= (logand id #xFFFF) #xFFFF)
                           (push (list bus device function id) found)))))))))))

(defun %pci-bar (bus device function bar)
  "The base address in BAR (a 64-bit memory BAR spans two registers)."
  (let ((low (%pci-read32 bus device function (+ 16 (* 4 bar)))))
    (if (= (logand low 6) 4)
        (+ (ash (%pci-read32 bus device function (+ 20 (* 4 bar))) 32) (logand low (lognot 15)))
        (logand low (lognot 15)))))

;;; ---- virtio over PCI (virtio 1.x, 4.1): the structures the vendor capabilities point at

(defun %virtio-regions (bus device function)
  "The common configuration, notify base, notify multiplier and device configuration of a modern
virtio function, each mapped; NIL if a capability is missing."
  (let ((common nil) (notify nil) (multiplier 0) (config nil)
        (cap (if (logbitp 20 (%pci-read32 bus device function 4))   ; capability list present
                 (logand (%pci-read8 bus device function #x34) #xFC)
                 0)))
    (loop while (plusp cap)
          do (when (= (%pci-read8 bus device function cap) 9)        ; vendor-specific
               (let* ((bar (%pci-read8 bus device function (+ cap 4)))
                      (base (%pci-bar bus device function bar))
                      (offset (%pci-read32 bus device function (+ cap 8)))
                      (length (%pci-read32 bus device function (+ cap 12)))
                      (address (and (plusp base) (%map-mmio (+ base offset) length))))
                 (case (%pci-read8 bus device function (+ cap 3))
                   (1 (setq common address))
                   (2 (setq notify address multiplier (%pci-read32 bus device function (+ cap 16))))
                   (4 (setq config address)))))
             (setq cap (logand (%pci-read8 bus device function (+ cap 1)) #xFC)))
    (and common notify config (list common notify multiplier config))))

;;; A virtqueue in one DMA page: SIZE descriptors at 0 (16 bytes each), the available ring at 1024,
;;; the used ring at 2048 (SIZE at most 64), and SIZE buffers of %+NET-BUFFER+ bytes elsewhere.

(defconstant %+net-buffer+ 2048 "Bytes in each receive and transmit buffer: a frame and its header.")
(defconstant %+net-header+ 12 "The virtio-net header before each frame (struct virtio_net_hdr, VERSION_1).")

(defstruct (%virtqueue (:constructor %make-virtqueue (index size page buffers notify)))
  index size page buffers notify
  (avail 0)                             ; the next available index the driver will publish
  (used 0))                             ; the used index the driver has seen

(defun %virtqueue-setup (common notify multiplier index size-limit)
  "Sets up queue INDEX with at most SIZE-LIMIT entries; the queue."
  (%mem-set16 (+ common 22) index)
  (let ((size (min size-limit (%mem-ref16 (+ common 24)))))
    (when (zerop size) (error "virtio: queue ~D does not exist" index))
    (let ((page (%net-dma 4096)) (buffers (%net-dma (* size %+net-buffer+))))
      (%mem-set16 (+ common 24) size)
      (%mem-set16 (+ common 26) #xFFFF)                       ; no MSI-X vector
      (%mem-set64 (+ common 32) page)
      (%mem-set64 (+ common 40) (+ page 1024))
      (%mem-set64 (+ common 48) (+ page 2048))
      (%mem-set16 (+ page 1024) 1)                            ; available ring: NO_INTERRUPT
      (dotimes (i size)
        (let ((d (+ page (* 16 i))))
          (%mem-set64 d (+ buffers (* i %+net-buffer+)))
          (%mem-set32 (+ d 8) %+net-buffer+)))
      (%mem-set16 (+ common 28) 1)                            ; enable
      (%make-virtqueue index size page buffers
                       (+ notify (* multiplier (%mem-ref16 (+ common 30))))))))

(defun %net-dma (bytes)
  (let ((address (%dma-allocate bytes)))
    (when (zerop address) (error "The DMA pool is exhausted."))
    address))

(defun %virtqueue-publish (q descriptor)
  "Makes DESCRIPTOR available to the device (it is notified separately)."
  (let ((page (%virtqueue-page q)) (avail (%virtqueue-avail q)))
    (%mem-set16 (+ page 1024 4 (* 2 (mod avail (%virtqueue-size q)))) descriptor)
    (%mfence)
    (setq avail (logand (+ avail 1) #xFFFF))
    (%mem-set16 (+ page 1024 2) avail)
    (setf (%virtqueue-avail q) avail)))

(defun %virtqueue-kick (q)
  "Tells the device that queue Q has new available buffers."
  (%mfence)
  (%mem-set16 (%virtqueue-notify q) (%virtqueue-index q)))

(defun %virtqueue-next-used (q)
  "The next element the device has used, as (descriptor . length), or NIL."
  (let ((page (%virtqueue-page q)) (used (%virtqueue-used q)))
    (unless (= used (%mem-ref16 (+ page 2048 2)))
      (let ((element (+ page 2048 4 (* 8 (mod used (%virtqueue-size q))))))
        (setf (%virtqueue-used q) (logand (+ used 1) #xFFFF))
        (cons (%mem-ref32 element) (%mem-ref32 (+ element 4)))))))

;;; ---- virtio-net (virtio 1.x, 5.1)

(defstruct (%nic (:constructor %make-nic (name mac rx tx)))
  name mac rx tx)

(defun %virtio-net-functions ()
  "The virtio-net functions: vendor 1AF4, device 1041 (modern) or 1000 (transitional)."
  (remove-if-not (lambda (f) (member (fourth f) '(#x10411AF4 #x10001AF4))) (%pci-functions)))

(defun %virtio-net-attach (bus device function)
  "Starts the virtio-net function: the NIC, or a string saying why not."
  ;; memory decoding, bus mastering, INTx off
  (%pci-write32 bus device function 4 (logior (logand (%pci-read32 bus device function 4) #xFFFF) 6 #x400))
  (let ((regions (%virtio-regions bus device function)))
    (unless regions (return-from %virtio-net-attach "virtio capabilities missing"))
    (destructuring-bind (common notify multiplier config) regions
      (flet ((status (s) (%mem-set8 (+ common 20) s))
             (features (select) (%mem-set32 common select) (%mem-ref32 (+ common 4))))
        (status 0)                                              ; reset
        (let ((deadline (+ (get-internal-real-time) 1000)))
          (loop until (or (zerop (%mem-ref8 (+ common 20))) (> (get-internal-real-time) deadline))))
        (status 1)                                              ; ACKNOWLEDGE
        (status 3)                                              ; DRIVER
        (let ((low (features 0)) (high (features 1)))
          (unless (logbitp 0 high) (return-from %virtio-net-attach "VIRTIO_F_VERSION_1 not offered"))
          (%mem-set32 (+ common 8) 0)
          (%mem-set32 (+ common 12) (logand low 32))            ; VIRTIO_NET_F_MAC, if offered
          (%mem-set32 (+ common 8) 1)
          (%mem-set32 (+ common 12) 1)                          ; VIRTIO_F_VERSION_1
          (status 11)                                           ; FEATURES_OK
          (unless (logbitp 3 (%mem-ref8 (+ common 20))) (return-from %virtio-net-attach "features refused"))
          (%mem-set16 (+ common 16) #xFFFF)                     ; no MSI-X vector for configuration
          (let* ((receive (%virtqueue-setup common notify multiplier 0 64))
                 (transmit (%virtqueue-setup common notify multiplier 1 64))
                 (mac (if (logbitp 5 low)
                          (let ((m 0)) (dotimes (i 6 m) (setq m (+ (ash m 8) (%mem-ref8 (+ config i))))))
                          #x525400DA05EE)))
            ;; receive buffers are device-writable, and all of them are the device's
            (dotimes (i (%virtqueue-size receive))
              (%mem-set16 (+ (%virtqueue-page receive) (* 16 i) 12) 2)
              (%virtqueue-publish receive i))
            (status 15)                                         ; DRIVER_OK
            (%virtqueue-kick receive)
            (%make-nic (format nil "virtio-net at ~D:~D.~D" bus device function) mac receive transmit)))))))

(defun %nic-receive (nic)
  "The next frame NIC has received (a byte vector, without the virtio header), or NIL."
  (let* ((q (%nic-rx nic)) (element (%virtqueue-next-used q)))
    (when element
      (let* ((descriptor (car element))
             (length (max 0 (- (cdr element) %+net-header+)))
             (start (+ (%virtqueue-buffers q) (* descriptor %+net-buffer+) %+net-header+))
             (frame (make-array length :element-type '(unsigned-byte 8))))
        (dotimes (i length) (setf (aref frame i) (%mem-ref8 (+ start i))))
        (%virtqueue-publish q descriptor)                       ; the buffer goes back to the device
        (%virtqueue-kick q)
        frame))))

(defun %nic-send (nic frame)
  "Sends FRAME (a byte vector, at most 1514 bytes) and waits until the device has taken it; T, or
NIL after a second."
  (let* ((q (%nic-tx nic))
         (descriptor (mod (%virtqueue-avail q) (%virtqueue-size q)))
         (buffer (+ (%virtqueue-buffers q) (* descriptor %+net-buffer+)))
         (length (length frame)))
    (when (> length (- %+net-buffer+ %+net-header+)) (error "Frame of ~D bytes is too long." length))
    (dotimes (i %+net-header+) (%mem-set8 (+ buffer i) 0))
    (dotimes (i length) (%mem-set8 (+ buffer %+net-header+ i) (aref frame i)))
    (%mem-set32 (+ (%virtqueue-page q) (* 16 descriptor) 8) (+ %+net-header+ length))
    (%virtqueue-publish q descriptor)
    (%virtqueue-kick q)
    (let ((deadline (+ (get-internal-real-time) 1000)))
      (loop (when (%virtqueue-next-used q) (return t))
            (when (> (get-internal-real-time) deadline) (return nil))))))

;;; ---- bytes in network order

(defun %get16 (v i) (+ (ash (aref v i) 8) (aref v (+ i 1))))
(defun %get32 (v i) (+ (ash (%get16 v i) 16) (%get16 v (+ i 2))))
(defun %get48 (v i) (+ (ash (%get16 v i) 32) (%get32 v (+ i 2))))
(defun %put16 (v i n) (setf (aref v i) (ldb (byte 8 8) n) (aref v (+ i 1)) (ldb (byte 8 0) n)))
(defun %put32 (v i n) (%put16 v i (ldb (byte 16 16) n)) (%put16 v (+ i 2) (ldb (byte 16 0) n)))
(defun %put48 (v i n) (%put16 v i (ldb (byte 16 32) n)) (%put32 v (+ i 2) (ldb (byte 32 0) n)))

(defun internet-checksum (bytes &optional (start 0) (end (length bytes)))
  "The Internet checksum (RFC 1071) of BYTES from START to END: the complement of the ones'
complement sum of its 16-bit words."
  (let ((sum 0) (i start))
    (loop while (< (+ i 1) end)
          do (setq sum (+ sum (%get16 bytes i)) i (+ i 2)))
    (when (< i end) (setq sum (+ sum (ash (aref bytes i) 8))))
    (loop while (> sum #xFFFF) do (setq sum (+ (logand sum #xFFFF) (ash sum -16))))
    (logxor sum #xFFFF)))

(defun parse-ip-address (string)
  "The IPv4 address written in dotted-quad STRING, as an integer."
  (let ((address 0) (start 0))
    (dotimes (k 4 address)
      (let ((end (or (position #\. string :start start) (length string))))
        (let ((byte (parse-integer string :start start :end end)))
          (unless (<= 0 byte 255) (error "Bad IPv4 address: ~A" string))
          (setq address (+ (ash address 8) byte) start (+ end 1)))
        (when (and (< k 3) (>= start (length string))) (error "Bad IPv4 address: ~A" string))))))

(defun ip-address-string (address)
  (format nil "~D.~D.~D.~D" (ldb (byte 8 24) address) (ldb (byte 8 16) address)
          (ldb (byte 8 8) address) (ldb (byte 8 0) address)))

(defun mac-address-string (mac)
  (string-downcase (format nil "~{~2,'0X~^:~}" (loop for shift from 40 downto 0 by 8 collect (ldb (byte 8 shift) mac)))))

(defun %ip-designator (x) (if (stringp x) (parse-ip-address x) x))

;;; ---- the interface: the NIC and its addresses

(defstruct (%interface (:constructor %make-interface (nic mac address netmask gateway dns)))
  nic mac address netmask gateway dns
  (arp (make-hash-table))               ; IPv4 address -> MAC address
  (echo-replies '())                    ; (identifier sequence time) of echo replies not yet claimed
  (ip-id 0)
  (frames-in 0) (frames-out 0))

(defvar %*interface* nil "The network interface once NETWORK-START has found one, else NIL.")

(defun %interface ()
  (or %*interface* (error "The network is not started: call (network-start).")))

(defun network-start (&key (address "10.0.2.15") (netmask "255.255.255.0") (gateway "10.0.2.2") (dns "10.0.2.3"))
  "Finds the first virtio-net device, starts it, and gives it ADDRESS (by default QEMU's user
network).  Returns the interface's MAC address as a string, or NIL when there is no device."
  (let ((functions (%virtio-net-functions)))
    (when (null functions)
      (write-line "DJOS: network: no virtio-net device")
      (return-from network-start nil))
    (destructuring-bind (bus device function id) (first functions)
      (declare (ignore id))
      (let ((nic (%virtio-net-attach bus device function)))
        (when (stringp nic)
          (format t "~&DJOS: network: ~A~%" nic)
          (return-from network-start nil))
        (setq %*interface* (%make-interface nic (%nic-mac nic) (%ip-designator address) (%ip-designator netmask)
                                            (%ip-designator gateway) (%ip-designator dns)))
        (format t "~&DJOS: network: ~A, MAC ~A, address ~A, gateway ~A~%" (%nic-name nic)
                (mac-address-string (%nic-mac nic)) (ip-address-string (%interface-address %*interface*))
                (ip-address-string (%interface-gateway %*interface*)))
        (mac-address-string (%nic-mac nic))))))

;;; ---- Ethernet

(defconstant %+ethertype-ip+ #x0800)
(defconstant %+ethertype-arp+ #x0806)
(defconstant %+broadcast-mac+ #xFFFFFFFFFFFF)

(defun %ethernet-send (interface destination type payload)
  (let ((frame (make-array (max 60 (+ 14 (length payload))) :element-type '(unsigned-byte 8) :initial-element 0)))
    (%put48 frame 0 destination)
    (%put48 frame 6 (%interface-mac interface))
    (%put16 frame 12 type)
    (replace frame payload :start1 14)
    (incf (%interface-frames-out interface))
    (%nic-send (%interface-nic interface) frame)))

(defun %net-poll (&optional (interface (%interface)))
  "Takes every frame the device has received and handles it; the number of frames."
  (let ((count 0))
    (loop (let ((frame (%nic-receive (%interface-nic interface))))
            (unless frame (return count))
            (incf count)
            (incf (%interface-frames-in interface))
            (when (>= (length frame) 14)
              (let ((destination (%get48 frame 0)))
                (when (or (= destination (%interface-mac interface)) (= destination %+broadcast-mac+))
                  (case (%get16 frame 12)
                    (#x0806 (%arp-receive interface frame))
                    (#x0800 (%ip-receive interface frame))))))))))

(defun %net-wait (predicate timeout-ms &optional (interface (%interface)))
  "Polls the network until PREDICATE returns true (its value) or TIMEOUT-MS milliseconds pass (NIL)."
  (let ((deadline (+ (get-internal-real-time) timeout-ms)))
    (loop (%net-poll interface)
          (let ((value (funcall predicate)))
            (when value (return value)))
          (when (> (get-internal-real-time) deadline) (return nil)))))

;;; ---- ARP (RFC 826), for IPv4 over Ethernet

(defun %arp-send (interface operation target-mac target-ip destination)
  (let ((p (make-array 28 :element-type '(unsigned-byte 8))))
    (%put16 p 0 1) (%put16 p 2 %+ethertype-ip+) (setf (aref p 4) 6 (aref p 5) 4)
    (%put16 p 6 operation)
    (%put48 p 8 (%interface-mac interface)) (%put32 p 14 (%interface-address interface))
    (%put48 p 18 target-mac) (%put32 p 24 target-ip)
    (%ethernet-send interface destination %+ethertype-arp+ p)))

(defun %arp-receive (interface frame)
  (when (and (>= (length frame) 42) (= (%get16 frame 14) 1) (= (%get16 frame 16) %+ethertype-ip+))
    (let ((operation (%get16 frame 20))
          (sender-mac (%get48 frame 22)) (sender-ip (%get32 frame 28)) (target-ip (%get32 frame 38)))
      (when (= target-ip (%interface-address interface))
        (setf (gethash sender-ip (%interface-arp interface)) sender-mac)
        (when (= operation 1)                                   ; a request for our address: reply
          (%arp-send interface 2 sender-mac sender-ip sender-mac))))))

(defun arp-resolve (ip &key (timeout 3))
  "The MAC address of the host at IP on the local network (an integer), or NIL after TIMEOUT seconds."
  (let* ((interface (%interface)) (ip (%ip-designator ip)) (table (%interface-arp interface)))
    (or (gethash ip table)
        (let ((deadline (+ (get-internal-real-time) (* 1000 timeout))))
          (loop (%arp-send interface 1 0 ip %+broadcast-mac+)
                (let ((mac (%net-wait (lambda () (gethash ip table))
                                      (min 500 (max 0 (- deadline (get-internal-real-time)))) interface)))
                  (when mac (return mac)))
                (when (>= (get-internal-real-time) deadline) (return nil)))))))

;;; ---- IPv4 (RFC 791): no options, no fragments

(defconstant %+ip-icmp+ 1)

(defun %ip-next-hop (interface destination)
  (let ((mask (%interface-netmask interface)))
    (if (= (logand destination mask) (logand (%interface-address interface) mask))
        destination
        (%interface-gateway interface))))

(defun %ip-send (interface destination protocol payload)
  "Sends PAYLOAD to DESTINATION in one IPv4 datagram; T, or NIL when the next hop does not answer ARP."
  (let ((mac (arp-resolve (%ip-next-hop interface destination))))
    (when mac
      (let* ((length (+ 20 (length payload)))
             (p (make-array length :element-type '(unsigned-byte 8) :initial-element 0)))
        (setf (aref p 0) #x45)
        (%put16 p 2 length)
        (%put16 p 4 (setf (%interface-ip-id interface) (logand (+ (%interface-ip-id interface) 1) #xFFFF)))
        (%put16 p 6 #x4000)                                     ; don't fragment
        (setf (aref p 8) 64 (aref p 9) protocol)
        (%put32 p 12 (%interface-address interface))
        (%put32 p 16 destination)
        (%put16 p 10 (internet-checksum p 0 20))
        (replace p payload :start1 20)
        (%ethernet-send interface mac %+ethertype-ip+ p)))))

(defun %ip-receive (interface frame)
  (when (>= (length frame) 34)
    (let* ((header-length (* 4 (logand (aref frame 14) 15)))
           (total (%get16 frame 16))
           (destination (%get32 frame 30)))
      (when (and (= (ash (aref frame 14) -4) 4) (>= header-length 20) (<= (+ 14 total) (length frame))
                 (>= total header-length)
                 (zerop (internet-checksum frame 14 (+ 14 header-length)))
                 (zerop (logand (%get16 frame 20) #x3FFF))      ; not a fragment
                 (or (= destination (%interface-address interface)) (= destination #xFFFFFFFF)))
        (let ((source (%get32 frame 26))
              (data (subseq frame (+ 14 header-length) (+ 14 total))))
          (case (aref frame 23)
            (1 (%icmp-receive interface source data))))))))

;;; ---- ICMP (RFC 792): echo

(defun %icmp-receive (interface source data)
  (when (and (>= (length data) 8) (zerop (internet-checksum data)))
    (case (aref data 0)
      (8 (let ((reply (copy-seq data)))                         ; echo request: reply in kind
           (setf (aref reply 0) 0)
           (%put16 reply 2 0)
           (%put16 reply 2 (internet-checksum reply))
           (%ip-send interface source %+ip-icmp+ reply)))
      (0 (push (list source (%get16 data 4) (%get16 data 6) (get-internal-real-time))   ; echo reply
               (%interface-echo-replies interface))))))

(defun ping (host &key (count 3) (timeout 2))
  "Sends COUNT ICMP echo requests to HOST (an IPv4 address, as a string or an integer), a second
apart, each waiting up to TIMEOUT seconds for its reply; prints each reply and returns the number
received."
  (let* ((interface (%interface)) (destination (%ip-designator host))
         (identifier (logand (get-internal-real-time) #xFFFF)) (received 0))
    (loop for sequence from 1 to count
          do (let ((request (make-array 40 :element-type '(unsigned-byte 8) :initial-element 0))
                   (sent (get-internal-real-time)))
               (setf (aref request 0) 8)
               (%put16 request 4 identifier)
               (%put16 request 6 sequence)
               (dotimes (i 32) (setf (aref request (+ 8 i)) (+ 97 (mod i 23))))
               (%put16 request 2 (internet-checksum request))
               (if (not (%ip-send interface destination %+ip-icmp+ request))
                   (format t "~&ping ~A: no route (ARP got no answer)~%" (ip-address-string destination))
                   (let ((reply (%net-wait (lambda ()
                                             (find-if (lambda (r) (and (= (first r) destination) (= (second r) identifier)
                                                                       (= (third r) sequence)))
                                                      (%interface-echo-replies interface)))
                                           (* 1000 timeout) interface)))
                     (cond (reply
                            (setf (%interface-echo-replies interface) (remove reply (%interface-echo-replies interface)))
                            (incf received)
                            (format t "~&~D bytes from ~A: icmp_seq=~D time=~D ms~%" (length request)
                                    (ip-address-string destination) sequence (- (fourth reply) sent)))
                           (t (format t "~&ping ~A: icmp_seq=~D timed out~%" (ip-address-string destination) sequence)))))
               (when (< sequence count)
                 (%net-wait (lambda () nil) (max 0 (- (+ sent 1000) (get-internal-real-time))) interface))))
    received))

(defun network-status ()
  "A plist describing the interface, or NIL when the network is not started."
  (let ((i %*interface*))
    (and i (list :device (%nic-name (%interface-nic i)) :mac (mac-address-string (%interface-mac i))
                 :address (ip-address-string (%interface-address i))
                 :netmask (ip-address-string (%interface-netmask i))
                 :gateway (ip-address-string (%interface-gateway i))
                 :dns (ip-address-string (%interface-dns i))
                 :frames-in (%interface-frames-in i) :frames-out (%interface-frames-out i)))))

(import '(network-start network-status ping arp-resolve) "COMMON-LISP-USER")
