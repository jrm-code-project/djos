;;; -*- mode: lisp; -*-
;;; The network (DECISIONS.md D44, DRIVERS.md 11): a virtio-net driver over PCI and the layers above
;;; it, Ethernet, ARP, IPv4, ICMP echo, UDP, DHCP, DNS and TCP, in Common Lisp.
;;;
;;; Network waiters and the TCP timer worker call NET-POLL to dispatch received frames.
;;; The driver is the modern (virtio 1.x) PCI transport only, VIRTIO_F_VERSION_1 required: the
;;; same steps as the OS session's virtio-blk (storage.lisp), with a receive queue kept full of
;;; buffers and a transmit queue used one frame at a time.
;;;
;;; Addresses are integers: an IPv4 address the 32-bit number of its four bytes (10.0.2.15 is
;;; #x0A00020F), a MAC address the 48-bit number of its six.  NETWORK-START asks DHCP for the
;;; interface's address, netmask, gateway and DNS server, unless it is given an address.
;;;
;;; Above IPv4: UDP (ports with receive queues), the DHCP client, a DNS resolver (A records) and TCP,
;;; connections opened by TCP-CONNECT and accepted from TCP-LISTEN's listeners.

(in-package "DJOS-SYSTEM")

;;; ---- PCI configuration space (mechanism 1: ports CF8 and CFC)

(defun pci-address (bus device function offset)
  "Encode a PCI configuration address for BUS:DEVICE.FUNCTION, rounding OFFSET down to a
doubleword boundary and setting the enable bit."
  (logior #x80000000 (ash bus 16) (ash device 11) (ash function 8) (logand offset #xFC)))

(defun pci-read32 (bus device function offset)
  "Select the configuration doubleword containing OFFSET through port #xCF8 and read it from
#xCFC."
  (%io-out32 #xCF8 (pci-address bus device function offset))
  (%io-in32 #xCFC))

(defun pci-write32 (bus device function offset value)
  "Write VALUE through port #xCFC to the PCI configuration doubleword containing OFFSET."
  (%io-out32 #xCF8 (pci-address bus device function offset))
  (%io-out32 #xCFC value))

(defun pci-read8 (bus device function offset)
  "Extract the configuration byte at OFFSET from its enclosing PCI doubleword."
  (ldb (byte 8 (* 8 (logand offset 3))) (pci-read32 bus device function offset)))

(defun pci-functions ()
  "The PCI functions present: a list of (bus device function vendor-and-device-id)."
  (let ((found '()))
    (dotimes (bus 256 (nreverse found))
      (dotimes (device 32)
        (let ((id (pci-read32 bus device 0 0)))
          (unless (= (logand id #xFFFF) #xFFFF)
            (push (list bus device 0 id) found)
            (when (logbitp 7 (pci-read8 bus device 0 14))      ; multi-function
              (do ((function 1 (+ function 1))) ((>= function 8))
                (let ((id (pci-read32 bus device function 0)))
                  (unless (= (logand id #xFFFF) #xFFFF)
                    (push (list bus device function id) found)))))))))))

(defun pci-functions-of-class (class)
  "Those of PCI-FUNCTIONS whose class, subclass and programming interface are the three octets of CLASS."
  (remove-if-not (lambda (f)
                   (destructuring-bind (bus device function id) f
                     (declare (ignore id))
                     (= (ash (pci-read32 bus device function 8) -8) class)))
                 (pci-functions)))

(defun pci-enable-bus-master (bus device function)
  "Let the function decode memory and master the bus, with INTx off."
  (pci-write32 bus device function 4 (logior (logand (pci-read32 bus device function 4) #xFFFF) 6 #x400)))

(defun some-pci-capability (bus device function receiver)
  "The first true value RECEIVER returns for the configuration-space offset of one of the function's capabilities, or NIL."
  (let next ((offset (if (logbitp 20 (pci-read32 bus device function 4))       ; capability list present
                         (logand (pci-read8 bus device function #x34) #xFC)
                         0)))
    (if (plusp offset)
        (or (funcall receiver offset)
            (next (logand (pci-read8 bus device function (+ offset 1)) #xFC)))
        nil)))

(defun pci-capability (bus device function id)
  "The offset of the function's first capability ID, or NIL."
  (some-pci-capability bus device function
                       (lambda (offset) (and (= (pci-read8 bus device function offset) id) offset))))

(defun pci-bar (bus device function bar)
  "The base address in BAR (a 64-bit memory BAR spans two registers)."
  (let ((low (pci-read32 bus device function (+ 16 (* 4 bar)))))
    (if (= (logand low 6) 4)
        (+ (ash (pci-read32 bus device function (+ 20 (* 4 bar))) 32) (logand low (lognot 15)))
        (logand low (lognot 15)))))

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

(defun pci-msix-enable (bus device function vector)
  "Points entry 0 of the function's MSI-X table at the boot CPU with VECTOR (fixed, edge; HAL.md 6.6)
and enables MSI-X with every other entry masked; true, or NIL without an MSI-X capability."
  (let ((cap (pci-capability bus device function #x11)))
    (when cap
      (let* ((header (pci-read32 bus device function cap))
             (entries (1+ (logand (ash header -16) #x7FF)))
             (place (pci-read32 bus device function (+ cap 4)))
             (table (%map-mmio (+ (pci-bar bus device function (logand place 7)) (logand place (lognot 7)))
                               (* 16 entries)))
             ;; the boot CPU's APIC ID, in its per-CPU block (kernel.lisp *CPU-FIELDS*)
             (apic-id (%mem-ref32 (+ (interrupt-field #.(djos-constants:interrupt-offset :cpu-base)) #.(djos-constants:cpu-offset :apic-id)))))
        (dotimes (i entries) (%mem-set32 (+ table (* 16 i) 12) 1))
        (%mem-set32 table (logior #xFEE00000 (ash apic-id 12)))
        (%mem-set32 (+ table 4) 0)
        (%mem-set32 (+ table 8) vector)
        (%mem-set32 (+ table 12) 0)
        ;; MSI-X enable (bit 15 of message control), function mask (bit 14) clear
        (pci-write32 bus device function cap (logior (logand header (lognot (ash 1 30))) (ash 1 31)))
        t))))

(defun pci-msi-enable (bus device function vector)
  "Points the function's MSI (capability 5; one message, 32- or 64-bit address, per-vector mask
cleared) at the boot CPU with VECTOR (fixed, edge; HAL.md 6.6) and enables it; true, or NIL
without an MSI capability."
  (let ((cap (pci-capability bus device function 5)))
    (when cap
      (let* ((header (pci-read32 bus device function cap))
             (control (ash header -16))
             (wide (logbitp 7 control))         ; 64-bit message address
             (data (+ cap (if wide 12 8)))
             (apic-id (%mem-ref32 (+ (interrupt-field #.(djos-constants:interrupt-offset :cpu-base)) #.(djos-constants:cpu-offset :apic-id)))))
        ;; disabled while it is changed
        (pci-write32 bus device function cap (logand header (lognot (ash 1 16))))
        (pci-write32 bus device function (+ cap 4) (logior #xFEE00000 (ash apic-id 12)))
        (when wide (pci-write32 bus device function (+ cap 8) 0))
        (pci-write32 bus device function data vector)
        (when (logbitp 8 control)               ; per-vector masking: the mask bits follow the data
          (pci-write32 bus device function (+ data 4) 0))
        ;; one message (Multiple Message Enable 0), MSI enable (bit 0 of message control)
        (pci-write32 bus device function cap
                      (logior (logand header (lognot (ash #x70 16))) (ash 1 16)))
        t))))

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

;;; ---- bytes in network order: bytes.lisp (BE16, PUT-BE16, ...)

(defun internet-checksum (bytes &optional (start 0) (end (length bytes)))
  "The Internet checksum (RFC 1071) of BYTES from START to END: the complement of the ones'
complement sum of its 16-bit words."
  (let ((sum 0) (i start))
    (do () ((>= (+ i 1) end))
      (setq sum (+ sum (be16 bytes i)) i (+ i 2)))
    (when (< i end) (setq sum (+ sum (ash (aref bytes i) 8))))
    (do () ((<= sum #xFFFF)) (setq sum (+ (logand sum #xFFFF) (ash sum -16))))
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
  "Format an IPv6 ADDRESS (net6.lisp) in its compressed form, else the low 32 bits of ADDRESS as four
decimal IPv4 octets, most significant first."
  (if (ipv6-address? address)
      (ipv6-address-string address)
      (format nil "~D.~D.~D.~D" (ldb (byte 8 24) address) (ldb (byte 8 16) address)
              (ldb (byte 8 8) address) (ldb (byte 8 0) address))))

(defun mac-address-string (mac)
  "Render the 48-bit MAC as six colon-separated lowercase hexadecimal octets."
  (string-downcase (format nil "~{~2,'0X~^:~}" (mapcar (lambda (shift) (ldb (byte 8 shift) mac)) '(40 32 24 16 8 0)))))

(defun ip-designator (x)
  "Parse a dotted IPv4 or a colon-separated IPv6 string, or pass a non-string address through unchanged."
  (cond ((not (stringp x)) x)
        ((find #\: x) (parse-ipv6-address x))
        (t (parse-ip-address x))))

(defun host-address (host)
  "The address of HOST: an integer (IPv4, or IPv6 as net6.lisp represents it), an IPv4 dotted quad or
IPv6 literal, or a host name, resolved by DNS to an A record, else to an AAAA record when this
interface has an IPv6 address."
  (cond ((integerp host) host)
        ((find #\: host) (parse-ipv6-address host))
        (t (or (resolve-host host)
               (and (ipv6-configured? (current-interface)) (resolve-host host :type 28))
               (error "Unknown host: ~A" host)))))

;;; ---- the interface: the NIC and its addresses

(defstruct (network-interface (:conc-name network-interface/) (:predicate network-interface?)
                              (:constructor make-interface (nic mac address netmask gateway dns)))
  "IPv4 configuration and protocol state for one adapter. The interface lock protects the
NIC, ARP cache, pending replies, UDP queues, TCP registry and listeners, not TCP buffers."
  (nic nil :read-only t) (mac nil :read-only t) address netmask gateway dns
  (ip6-link-local 0)                    ; the fe80::/64 address (net6.lisp), or 0 while IPv6 is off
  (ip6-global 0)                        ; the address SLAAC made from a router's prefix, or 0
  (ip6-prefix 0)                        ; that prefix (a /64) as an IPv6 address
  (ip6-router 0)                        ; the default router's link-local address, or 0
  (ip6-dns 0)                           ; the first recursive DNS server a router advertised, or 0
  (ip6-neighbors (make-hash-table) :read-only t)     ; IPv6 address -> MAC address (the neighbor cache)
  (ip6-dad-failed nil)                  ; true when another node answered our duplicate address detection
  (arp (make-hash-table) :read-only t)               ; IPv4 address -> MAC address
  (echo-replies '())                    ; (identifier sequence time) of echo replies not yet claimed
  (ip-id 0)
  (udp (make-hash-table) :read-only t)               ; local UDP port -> datagrams queued, (data source port) each
  (next-port 0)                         ; the last ephemeral port given out
  (dns-cache (make-hash-table :test 'equal) :read-only t)   ; lower-case name -> (address expiry-time)
  (lease nil)                           ; the DHCP lease in seconds, or NIL for a static address
  (tcp '())                             ; the TCP connections (TCB) not yet closed
  (timer nil)                           ; one worker while connections are registered
  (listeners '())                       ; the listening TCP ports (TCP-LISTENER-STATE)
  (frames-in 0) (frames-out 0)
  (lost nil)                            ; true once an image started without it: its NIC must not be touched
  (lock (make-mutex :name "network") :read-only t))

(defvar *interface* nil "The network interface once NETWORK-START has found one, else NIL.")

(defun current-interface ()
  "Return the active network interface, signalling an error if NETWORK-START has not installed
one."
  (or *interface* (error "The network is not started: call (network-start).")))

(defun nic-start ()
  "The first network device started: the first virtio-net function, else the first Intel e1000
(e1000.lisp), else (under Hyper-V) the first NetVSC adapter (netvsc.lisp); a NIC, or a string
saying why there is none."
  (let ((functions (virtio-net-functions)))
    (cond (functions
           (destructuring-bind (bus device function id) (first functions)
             (declare (ignore id))
             (virtio-net-attach bus device function)))
          ((and (fboundp 'e1000-start) (funcall 'e1000-start)))
          ((fboundp 'netvsc-start) (or (funcall 'netvsc-start) "no network device"))
          (t "no network device"))))

(defun network-start (&key address (netmask "255.255.255.0") gateway dns (dhcp-timeout 10) (ipv6 t))
  "Finds the first network device (virtio-net, Intel's e1000, or Hyper-V's NetVSC) and starts it.  With ADDRESS
(and NETMASK, GATEWAY and DNS, dotted-quad strings or integers) the IPv4 configuration is static;
without, DHCP provides it.  Unless IPV6 is NIL the interface also gets an IPv6 link-local address
and, from a router's advertisement, a global one (IPV6-START, net6.lisp).  Returns the interface's
IPv4 address as a string (its IPv6 address when it has no IPv4 one), or NIL when there is no
device or no address could be configured within DHCP-TIMEOUT seconds."
  (let ((nic (nic-start)))
    (when (stringp nic)
      (format t "~&DJOS: network: ~A~%" nic)
      (return-from network-start nil))
    (let ((interface (make-interface nic (nic/mac nic) 0 0 0 0)))
      (setq *interface* interface)
      (format t "~&DJOS: network: ~A, MAC ~A~%" (nic/name nic) (mac-address-string (nic/mac nic)))
      (when ipv6 (ipv6-start interface))
      (cond (address
             (setf (network-interface/address interface) (ip-designator address)
                   (network-interface/netmask interface) (ip-designator netmask)
                   (network-interface/gateway interface) (if gateway (ip-designator gateway) 0)
                   (network-interface/dns interface) (if dns (ip-designator dns) 0)))
            ((not (dhcp interface dhcp-timeout))
             (cond ((plusp (network-interface/ip6-global interface))
                    (write-line "DJOS: network: no answer from DHCP: IPv6 only"))
                   (t (write-line "DJOS: network: no answer from DHCP")
                      (return-from network-start nil)))))
      (when (plusp (network-interface/address interface))
        (format t "~&DJOS: network: address ~A~A, netmask ~A, gateway ~A, DNS ~A~%"
                (ip-address-string (network-interface/address interface)) (if address "" " (DHCP)")
                (ip-address-string (network-interface/netmask interface)) (ip-address-string (network-interface/gateway interface))
                (ip-address-string (network-interface/dns interface))))
      (if (plusp (network-interface/address interface))
          (ip-address-string (network-interface/address interface))
          (ip-address-string (network-interface/ip6-global interface))))))

;;; ---- Ethernet

(defconstant +ethertype-ip+ #x0800 "Ethernet type field for an IPv4 packet.")
(defconstant +ethertype-arp+ #x0806 "Ethernet type field for an ARP request or reply.")
(defconstant +broadcast-mac+ #xFFFFFFFFFFFF "The 48-bit destination address for all stations on the local link.")

(defun %ethernet-send (interface destination type payload)
  "Wrap PAYLOAD in an Ethernet frame of the given TYPE, pad to at least 60 bytes, count the
outgoing frame and transmit it to DESTINATION."
  (let ((frame (make-array (max 60 (+ 14 (length payload))) :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-be48 frame 0 destination)
    (put-be48 frame 6 (network-interface/mac interface))
    (put-be16 frame 12 type)
    (replace frame payload :start1 14)
    (incf (network-interface/frames-out interface))
    (nic-send (network-interface/nic interface) frame)))

(defun net-poll (&optional (interface (current-interface)) limit)
  "Dispatch received frames and return their count. LIMIT bounds a background poll."
  (when (network-interface/lost interface) (return-from net-poll 0))
  (call-with-net interface (lambda ()
    (let ((count 0))
      (do ((frame (nic-receive (network-interface/nic interface)) (nic-receive (network-interface/nic interface))))
          ((null frame) count)
        (incf count)
        (incf (network-interface/frames-in interface))
        (when (>= (length frame) 14)
          (let ((destination (be48 frame 0)))
            (when (or (= destination (network-interface/mac interface)) (= destination +broadcast-mac+)
                      (= (ash destination -32) #x3333))         ; IPv6 multicast (net6.lisp)
              (case (be16 frame 12)
                (#x0806 (%arp-receive interface frame))
                (#x0800 (%ip-receive interface frame))
                (#x86DD (%ip6-receive interface frame))))))
        (when (and limit (>= count limit)) (return count)))))))

(defun call-with-net (interface function)
  "Call FUNCTION under the reentrant interface lock. Never acquire it holding a TCB lock.  An error is
signalled again once the lock is free (D210); interrupts still arrive, as FUNCTION may wait for the network."
  (let ((lock (network-interface/lock interface)))
    (if (holding-mutex? lock)
        (funcall function)
        (call-and-resignal (lambda () (call-with-mutex lock function))))))

(defun net-wait (predicate timeout-ms &optional (interface (current-interface)))
  "Handles the network until PREDICATE returns true (its value) or TIMEOUT-MS milliseconds pass
(NIL).  With a NIC wait word the thread blocks between frames (D47), for at most 10 ticks to
notice state changes made by other threads; otherwise it yields. It polls and calls PREDICATE holding
the interface's lock, and lets the lock go while it blocks (even when the caller held it, so that
other threads' connections go on meanwhile); it returns with the lock as the caller had it, and
signals PREDICATE's errors again then (D210).  The runlight shows I."
  (let* ((deadline (+ (get-internal-real-time) timeout-ms))
         (word (if (network-interface/lost interface) 0 (nic/wait-word (network-interface/nic interface))))
         (lock (network-interface/lock interface))
         (held (holding-mutex? lock))
         (have held))
    (call-and-resignal
     (lambda ()
       (call-with-runlight
        2 (lambda ()
            (unwind-protect
                 (do () (nil)
                   (unless have (grab-mutex lock) (setq have t))
                   (let ((seen (and (plusp word) (%mem-ref32 word))))
                     (net-poll interface)
                     (unless (thread-create-possible?) (%tcp-timers interface))
                     (let ((value (funcall predicate)))
                       (when value (return value)))
                     (let ((left (- deadline (get-internal-real-time))))
                       (when (< left 0) (return nil))
                       (release-mutex lock)
                       (setq have nil)
                       (if seen
                           (%wait-word word seen (max 1 (min 10 left)))
                           (thread-yield)))))
              ;; the lock as the caller had it
              (cond ((and held (not have)) (grab-mutex lock))
                    ((and have (not held)) (release-mutex lock))))))))))

;;; ---- ARP (RFC 826), for IPv4 over Ethernet

(defun %arp-send (interface operation target-mac target-ip destination)
  "Send an Ethernet/IPv4 ARP packet with OPERATION and the specified target addresses to the
Ethernet address DESTINATION."
  (let ((p (make-array 28 :element-type '(unsigned-byte 8))))
    (put-be16 p 0 1) (put-be16 p 2 +ethertype-ip+) (setf (aref p 4) 6 (aref p 5) 4)
    (put-be16 p 6 operation)
    (put-be48 p 8 (network-interface/mac interface)) (put-be32 p 14 (network-interface/address interface))
    (put-be48 p 18 target-mac) (put-be32 p 24 target-ip)
    (%ethernet-send interface destination +ethertype-arp+ p)))

(defun %arp-receive (interface frame)
  "For Ethernet/IPv4 ARP packets targeting our address, cache the sender's mapping and answer
requests directly."
  (when (and (>= (length frame) 42) (= (be16 frame 14) 1) (= (be16 frame 16) +ethertype-ip+))
    (let ((operation (be16 frame 20))
          (sender-mac (be48 frame 22)) (sender-ip (be32 frame 28)) (target-ip (be32 frame 38)))
      (when (= target-ip (network-interface/address interface))
        (setf (gethash sender-ip (network-interface/arp interface)) sender-mac)
        (when (= operation 1)                                   ; a request for our address: reply
          (%arp-send interface 2 sender-mac sender-ip sender-mac))))))

(defun arp-resolve (ip &key (timeout 3))
  "The MAC address of the host at IP on the local network (an integer), or NIL after TIMEOUT seconds."
  (call-with-net (current-interface) (lambda ()
    (let* ((interface (current-interface)) (ip (ip-designator ip)) (table (network-interface/arp interface)))
      (or (gethash ip table)
          (let ((deadline (+ (get-internal-real-time) (* 1000 timeout))))
            (do () (nil)
              (%arp-send interface 1 0 ip +broadcast-mac+)
              (let ((mac (net-wait (lambda () (gethash ip table))
                                    (min 500 (max 0 (- deadline (get-internal-real-time)))) interface)))
                (when mac (return mac)))
              (when (>= (get-internal-real-time) deadline) (return nil)))))))))

;;; ---- IPv4 (RFC 791): no options, no fragments

(defconstant +ip-icmp+ 1 "IPv4 protocol number for ICMP, including echo requests and replies.")
(defconstant +ip6-icmp+ 58 "IPv6 next header value for ICMPv6: echo and Neighbor Discovery (net6.lisp).")
(defconstant +ethertype-ip6+ #x86DD "Ethernet type field for an IPv6 packet.")

(defun ip-next-hop (interface destination)
  "Return DESTINATION for a host on the local subnet or the interface gateway for an off-link
host."
  (let ((mask (network-interface/netmask interface)))
    (if (= (logand destination mask) (logand (network-interface/address interface) mask))
        destination
        (network-interface/gateway interface))))

(defun ip-source-address (interface destination)
  "The address of INTERFACE to send from when talking to DESTINATION: the IPv4 address, or for an
IPv6 destination the link-local or global address that fits its scope (net6.lisp)."
  (if (ipv6-address? destination)
      (ip6-source-address interface destination)
      (network-interface/address interface)))

(defun %ip-send (interface destination protocol payload)
  "Sends PAYLOAD to DESTINATION in one IP datagram (IPv6, net6.lisp, when DESTINATION is an IPv6
address, else IPv4); T, or NIL when the next hop does not answer ARP or neighbor discovery.
The limited broadcast address 255.255.255.255 goes to every host on the link."
  (when (ipv6-address? destination)
    (return-from %ip-send (%ip6-send interface destination protocol payload)))
  (let ((mac (if (= destination #xFFFFFFFF)
                 +broadcast-mac+
                 (arp-resolve (ip-next-hop interface destination)))))
    (when mac
      (let* ((length (+ 20 (length payload)))
             (p (make-array length :element-type '(unsigned-byte 8) :initial-element 0)))
        (setf (aref p 0) #x45)
        (put-be16 p 2 length)
        (put-be16 p 4 (setf (network-interface/ip-id interface) (logand (+ (network-interface/ip-id interface) 1) #xFFFF)))
        (put-be16 p 6 #x4000)                                     ; don't fragment
        (setf (aref p 8) 64 (aref p 9) protocol)
        (put-be32 p 12 (network-interface/address interface))
        (put-be32 p 16 destination)
        (put-be16 p 10 (internet-checksum p 0 20))
        (replace p payload :start1 20)
        (%ethernet-send interface mac +ethertype-ip+ p)))))

(defun %ip-receive (interface frame)
  "Check IPv4 lengths, checksum and destination, discard fragments and dispatch accepted payloads
to ICMP, TCP or UDP."
  (when (>= (length frame) 34)
    (let* ((header-length (* 4 (logand (aref frame 14) 15)))
           (total (be16 frame 16))
           (destination (be32 frame 30)))
      (when (and (= (ash (aref frame 14) -4) 4) (>= header-length 20) (<= (+ 14 total) (length frame))
                 (>= total header-length)
                 (zerop (internet-checksum frame 14 (+ 14 header-length)))
                 (zerop (logand (be16 frame 20) #x3FFF))      ; not a fragment
                 (ip-for-us? interface destination))
        (let ((source (be32 frame 26))
              (data (subseq frame (+ 14 header-length) (+ 14 total))))
          (case (aref frame 23)
            (1 (%icmp-receive interface source data))
            (6 (%tcp-receive interface source destination data))
            (17 (%udp-receive interface source destination data))))))))

(defun ip-for-us? (interface destination)
  "True when a datagram to DESTINATION is ours: our address, a broadcast, or anything while we have no
address yet (DHCP)."
  (let ((address (network-interface/address interface)) (mask (network-interface/netmask interface)))
    (or (zerop address)
        (= destination address)
        (= destination #xFFFFFFFF)
        (and (plusp mask) (= destination (logior (logand address mask) (logand (lognot mask) #xFFFFFFFF)))))))

;;; ---- ICMP (RFC 792): echo

(defun %icmp-receive (interface source data)
  "Check the ICMP checksum, answer echo requests and record echo replies with their source,
identifier, sequence and arrival time."
  (when (and (>= (length data) 8) (zerop (internet-checksum data)))
    (case (aref data 0)
      (8 (let ((reply (copy-seq data)))                         ; echo request: reply in kind
           (setf (aref reply 0) 0)
           (put-be16 reply 2 0)
           (put-be16 reply 2 (internet-checksum reply))
           (%ip-send interface source +ip-icmp+ reply)))
      (0 (setf (network-interface/echo-replies interface)
               (cons (list source (be16 data 4) (be16 data 6) (get-internal-real-time))
                     (network-interface/echo-replies interface)))))))

(defun ping (host &key (count 3) (timeout 2))
  "Sends COUNT ICMP (ICMPv6 for an IPv6 destination) echo requests to HOST (a host name, or an IPv4 or IPv6 address as a string or an integer), a second
apart, each waiting up to TIMEOUT seconds for its reply; prints each reply and returns the number
received."
  (call-with-net (current-interface) (lambda ()
    (let* ((interface (current-interface)) (destination (host-address host))
           (identifier (logand (get-internal-real-time) #xFFFF)) (received 0))
      (do ((sequence 1 (+ sequence 1))) ((> sequence count))
        (let ((request (make-array 40 :element-type '(unsigned-byte 8) :initial-element 0))
              (sent (get-internal-real-time)))
          (setf (aref request 0) (if (ipv6-address? destination) 128 8))   ; echo request
          (put-be16 request 4 identifier)
          (put-be16 request 6 sequence)
          (dotimes (i 32) (setf (aref request (+ 8 i)) (+ 97 (mod i 23))))
          (put-be16 request 2 (if (ipv6-address? destination)
                                  (pseudo-checksum (ip-source-address interface destination) destination
                                                   +ip6-icmp+ request)
                                  (internet-checksum request)))
          (if (not (%ip-send interface destination (if (ipv6-address? destination) +ip6-icmp+ +ip-icmp+) request))
              (format t "~&ping ~A: no route (no answer from the next hop)~%" (ip-address-string destination))
              (let ((reply (net-wait (lambda ()
                                        (find-if (lambda (r) (and (= (first r) destination) (= (second r) identifier)
                                                                  (= (third r) sequence)))
                                                 (network-interface/echo-replies interface)))
                                      (* 1000 timeout) interface)))
                (cond (reply
                       (setf (network-interface/echo-replies interface) (remove reply (network-interface/echo-replies interface)))
                       (incf received)
                       (format t "~&~D bytes from ~A: icmp_seq=~D time=~D ms~%" (length request)
                               (ip-address-string destination) sequence (- (fourth reply) sent)))
                      (t (format t "~&ping ~A: icmp_seq=~D timed out~%" (ip-address-string destination) sequence)))))
          (when (< sequence count)
            (net-wait (lambda () nil) (max 0 (- (+ sent 1000) (get-internal-real-time))) interface))))
      received))))

;;; ---- UDP (RFC 768)

(defconstant +ip-udp+ 17 "Protocol number for UDP in the IPv4 header and checksum pseudo-header.")

(defun pseudo-checksum (source destination protocol segment &optional (length (length segment)))
  "The Internet checksum over the IPv4 pseudo-header (SOURCE, DESTINATION, PROTOCOL, LENGTH) and the
first LENGTH bytes of SEGMENT: what UDP and TCP put in their checksum fields (0 if they are right)."
  (if (ipv6-address? source)
      ;; the IPv6 pseudo-header (RFC 8200, 8.1): both addresses, a 32-bit length, the next header
      (let ((bytes (make-array (+ 40 length (logand length 1)) :element-type '(unsigned-byte 8) :initial-element 0)))
        (put-be128 bytes 0 source)
        (put-be128 bytes 16 destination)
        (put-be32 bytes 32 length)
        (setf (aref bytes 39) protocol)
        (replace bytes segment :start1 40 :end2 length)
        (internet-checksum bytes))
      (let ((bytes (make-array (+ 12 length (logand length 1)) :element-type '(unsigned-byte 8) :initial-element 0)))
        (put-be32 bytes 0 source)
        (put-be32 bytes 4 destination)
        (setf (aref bytes 9) protocol)
        (put-be16 bytes 10 length)
        (replace bytes segment :start1 12 :end2 length)
        (internet-checksum bytes))))

(defun udp-checksum (source destination segment)
  "The UDP checksum of SEGMENT (header and data) between SOURCE and DESTINATION; 0 becomes #xFFFF."
  (let ((sum (pseudo-checksum source destination +ip-udp+ segment)))
    (if (zerop sum) #xFFFF sum)))

(defun udp-open (&optional port)
  "Opens the local UDP PORT, or else a free ephemeral port, for UDP-RECEIVE; returns the port."
  (call-with-net (current-interface) (lambda ()
    (let* ((interface (current-interface)) (table (network-interface/udp interface)))
      (unless port
        (do () (nil)
          (let ((next (network-interface/next-port interface)))
            (setq next (if (or (< next 49152) (>= next 65535))
                           (+ 49152 (mod (get-internal-real-time) 1000))
                           (+ next 1)))
            (setf (network-interface/next-port interface) next)
            (unless (nth-value 1 (gethash next table))
              (return (setq port next))))))
      (when (nth-value 1 (gethash port table)) (error "UDP port ~D is already open." port))
      (setf (gethash port table) '())
      port))))

(defun udp-close (port)
  "Closes the local UDP PORT; datagrams still queued for it are dropped."
  (call-with-net (current-interface) (lambda ()
    (remhash port (network-interface/udp (current-interface)))
    nil)))

(defun udp-send (destination destination-port data &key source-port)
  "Sends DATA (a byte vector, at most 1472 bytes) to DESTINATION (a host name, or an IPv4 address as a
string or an integer) at DESTINATION-PORT, from SOURCE-PORT (by default an ephemeral port, not opened).  T, or NIL
when the next hop does not answer ARP."
  (call-with-net (current-interface) (lambda ()
    (let* ((interface (current-interface)) (destination (host-address destination))
           (length (+ 8 (length data)))
           (segment (make-array length :element-type '(unsigned-byte 8) :initial-element 0)))
      (when (> length (if (ipv6-address? destination) 1452 1480)) (error "UDP datagram of ~D bytes is too long." (length data)))
      (put-be16 segment 0 (or source-port (+ 49152 (mod (get-internal-real-time) 16384))))
      (put-be16 segment 2 destination-port)
      (put-be16 segment 4 length)
      (replace segment data :start1 8)
      (put-be16 segment 6 (udp-checksum (ip-source-address interface destination) destination segment))
      (%ip-send interface destination +ip-udp+ segment)))))

(defun %udp-receive (interface source destination segment)
  "Check UDP length and any nonzero checksum, then queue the payload and sender information if
the destination port is open."
  (when (>= (length segment) 8)
    (let ((length (be16 segment 4)) (checksum (be16 segment 6)))
      (when (and (<= 8 length (length segment))
                 (or (zerop checksum)                  ; the sender computed none
                     (zerop (pseudo-checksum source destination +ip-udp+ segment length))))
        (let* ((table (network-interface/udp interface)) (port (be16 segment 2)))
          (multiple-value-bind (queue open) (gethash port table)
            (when open                                  ; datagrams to closed ports are dropped
              (setf (gethash port table)
                    (append queue (list (list (subseq segment 8 length) source (be16 segment 0))))))))))))

(defun udp-receive (port &key (timeout 2))
  "The next datagram received on the open local PORT, waiting up to TIMEOUT seconds: its data (a
byte vector), source address and source port as three values, or NIL on timeout."
  (call-with-net (current-interface) (lambda ()
    (let* ((interface (current-interface)) (table (network-interface/udp interface)))
      (unless (nth-value 1 (gethash port table)) (error "UDP port ~D is not open." port))
      (if (net-wait (lambda () (gethash port table)) (round (* 1000 timeout)) interface)
          (let ((datagram (pop (gethash port table))))
            (values (first datagram) (second datagram) (third datagram)))
          nil)))))

;;; ---- DHCP (RFC 2131, 2132): DISCOVER, OFFER, REQUEST, ACK; the lease is not renewed

(defun dhcp-message (interface xid type &optional requested server)
  "Build a broadcast DHCP client message for INTERFACE with transaction XID, message TYPE and
optional requested address and server identifier."
  (let* ((options (append (list 53 1 type)
                          (when requested (list* 50 4 (mapcar (lambda (s) (ldb (byte 8 s) requested)) '(24 16 8 0))))
                          (when server (list* 54 4 (mapcar (lambda (s) (ldb (byte 8 s) server)) '(24 16 8 0))))
                          (list 55 4 1 3 6 51            ; ask for netmask, router, DNS server, lease time
                                255)))
         (m (make-array (+ 240 (length options)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref m 0) 1 (aref m 1) 1 (aref m 2) 6)        ; BOOTREQUEST, Ethernet
    (put-be32 m 4 xid)
    (put-be16 m 10 #x8000)                                  ; broadcast the reply: we have no address
    (put-be48 m 28 (network-interface/mac interface))
    (put-be32 m 236 #x63825363)                             ; the magic cookie
    (replace m options :start1 240)
    m))

(defun dhcp-options (m)
  "The options of DHCP message M: an alist of (code . data bytes)."
  (let ((i 240) (options '()))
    (when (and (> (length m) 240) (= (be32 m 236) #x63825363))
      (do () ((>= i (length m)))
        (let ((code (aref m i)))
          (cond ((= code 255) (return))
                ((= code 0) (setq i (+ i 1)))
                ((>= (+ i 1) (length m)) (return))
                (t (let ((n (aref m (+ i 1))))
                     (when (> (+ i 2 n) (length m)) (return))
                     (push (cons code (subseq m (+ i 2) (+ i 2 n))) options)
                     (setq i (+ i 2 n))))))))
    (nreverse options)))

(defun dhcp-option32 (options code)
  "Read the first four bytes of DHCP option CODE as a network-order integer, or return NIL if
absent or too short."
  (let ((data (cdr (assoc code options))))
    (and data (>= (length data) 4) (be32 data 0))))

(defun dhcp-exchange (interface port xid type requested server timeout-ms)
  "Broadcasts a DHCP message of TYPE and waits for the server's reply to XID: (address options), or NIL."
  (udp-send #xFFFFFFFF 67 (dhcp-message interface xid type requested server) :source-port 68)
  (let ((deadline (+ (get-internal-real-time) timeout-ms)))
    (do () (nil)
      (let ((m (udp-receive port :timeout (/ (max 0 (- deadline (get-internal-real-time))) 1000))))
        (cond ((null m) (return nil))
              ((and (>= (length m) 240) (= (aref m 0) 2) (= (be32 m 4) xid))
               (return (list (be32 m 16) (dhcp-options m)))))))))

(defun dhcp (interface timeout)
  "Configures INTERFACE by DHCP within TIMEOUT seconds; true on success."
  (setf (network-interface/address interface) 0)
  (let ((port (progn (udp-close 68) (udp-open 68)))
        (deadline (+ (get-internal-real-time) (* 1000 timeout)))
        (xid (logand (+ (read-tsc) (network-interface/mac interface)) #xFFFFFFFF)))
    (unwind-protect
         (do () (nil)
           (when (>= (get-internal-real-time) deadline) (return nil))
           (let ((offer (dhcp-exchange interface port xid 1 nil nil 2000)))
             (when (and offer (eql (aref (or (cdr (assoc 53 (second offer))) #(0)) 0) 2))
               (destructuring-bind (address options) offer
                 (let* ((server (dhcp-option32 options 54))
                        (ack (dhcp-exchange interface port xid 3 address server 2000))
                        (ack-options (second ack)))
                   (when (and ack (eql (aref (or (cdr (assoc 53 ack-options)) #(0)) 0) 5))
                     (setf (network-interface/address interface) (first ack)
                           (network-interface/netmask interface) (or (dhcp-option32 ack-options 1) #xFFFFFF00)
                           (network-interface/gateway interface) (or (dhcp-option32 ack-options 3) 0)
                           (network-interface/dns interface) (or (dhcp-option32 ack-options 6) 0)
                           (network-interface/lease interface) (dhcp-option32 ack-options 51))
                     (return t)))))
             (setq xid (logand (+ xid 1) #xFFFFFFFF))))
      (udp-close port))))

;;; ---- DNS (RFC 1035): A records, over UDP to the interface's DNS server

(defun dns-query (id name &optional (type 1))
  "Encode a recursive DNS query of TYPE (1 = A, 28 = AAAA) for NAME with transaction ID, rejecting
labels longer than 63 characters."
  (let ((labels '()))
    (let next ((start 0))
      (let ((dot (position #\. name :start start)))
        (push (subseq name start dot) labels)
        (when dot (next (+ dot 1)))))
    (setq labels (remove "" (nreverse labels) :test #'string=))
    (when (some (lambda (l) (> (length l) 63)) labels) (error "DNS label too long in ~A" name))
    (let* ((length (fold-left (lambda (size label) (+ size 1 (length label))) (+ 12 1 4) labels))
           (q (make-array length :element-type '(unsigned-byte 8) :initial-element 0))
           (i 12))
      (put-be16 q 0 id)
      (put-be16 q 2 #x0100)                                 ; a standard query, recursion desired
      (put-be16 q 4 1)
      (dolist (l labels)
        (setf (aref q i) (length l))
        (dotimes (k (length l)) (setf (aref q (+ i 1 k)) (logand (char-code (char l k)) #x7F)))
        (setq i (+ i 1 (length l))))
      (setf (aref q i) 0)
      (put-be16 q (+ i 1) type)
      (put-be16 q (+ i 3) 1)                                ; class IN
      q)))

(defun dns-skip-name (m i)
  "The index after the (possibly compressed) domain name at I in message M."
  (let next ((i i))
    (when (>= i (length m)) (error "DNS: truncated name"))
    (let ((n (aref m i)))
      (cond ((zerop n) (+ i 1))
            ((= (logand n #xC0) #xC0) (+ i 2))                ; a pointer ends the name
            (t (next (+ i 1 n)))))))

(defun dns-answer (m id &optional (type 1))
  "The A (TYPE 1) or AAAA (TYPE 28) records in reply M to query ID: (values addresses minimum-ttl rcode), or NIL if M is not that reply."
  (when (and (>= (length m) 12) (= (be16 m 0) id) (logbitp 15 (be16 m 2)))
    (let ((rcode (logand (be16 m 2) 15))
          (questions (be16 m 4)) (answers (be16 m 6))
          (i 12) (addresses '()) (ttl 3600))
      (dotimes (k questions) (setq i (+ (dns-skip-name m i) 4)))
      (dotimes (k answers)
        (setq i (dns-skip-name m i))
        (when (> (+ i 10) (length m)) (return))
        (let ((rtype (be16 m i)) (class (be16 m (+ i 2))) (record-ttl (be32 m (+ i 4)))
              (length (be16 m (+ i 8))))
          (when (> (+ i 10 length) (length m)) (return))
          (when (and (= class 1) (= rtype type) (= length (if (= type 28) 16 4)))
            (push (if (= type 28) (make-ipv6-address (be128 m (+ i 10))) (be32 m (+ i 10))) addresses)
            (setq ttl (min ttl record-ttl)))
          (setq i (+ i 10 length))))
      (values (nreverse addresses) ttl rcode))))

(defun resolve-host (name &key server (port 53) (timeout 2) (attempts 3) (type 1))
  "The IPv4 address of host NAME, as an integer: NAME itself when it is a dotted quad, else asked of
the DNS SERVER (by default the interface's, from DHCP, or the IPv6 server of a router advertisement
when there is no IPv4 one) and cached for the answer's TTL.  TYPE 28 asks for AAAA records and
gives IPv6 addresses (net6.lisp), TYPE 1 for A records.  The second
value is the list of all the addresses.  NIL when the name has no address (:NOT-FOUND as the second
value) or no server answers (:NO-ANSWER)."
  (call-with-net (current-interface) (lambda ()
    (when (and (= type 1) (plusp (length name)) (every (lambda (c) (or (digit-char-p c) (char= c #\.))) name)
               (= 3 (count #\. name)))
      (let ((address (parse-ip-address name))) (return-from resolve-host (values address (list address)))))
    (let* ((interface (current-interface))
           (host (string-downcase (string-right-trim "." name)))
           (key (if (= type 28) (format nil "6:~A" host) host))
           (cached (and (null server) (gethash key (network-interface/dns-cache interface)))))
      (when (and cached (< (get-internal-real-time) (second cached)))
        (return-from resolve-host (values (first (first cached)) (first cached))))
      (let ((server (cond (server (ip-designator server))
                          ((and (zerop (network-interface/dns interface)) (plusp (network-interface/ip6-dns interface)))
                           (network-interface/ip6-dns interface))
                          (t (network-interface/dns interface))))
            (local (udp-open)))
        (when (zerop server) (udp-close local) (error "No DNS server is configured."))
        (unwind-protect
             (dotimes (attempt attempts (values nil :no-answer))
               (let* ((id (logand (+ (read-tsc) attempt) #xFFFF)) (query (dns-query id host type))
                      (deadline (+ (get-internal-real-time) (* 1000 timeout))))
                 (udp-send server port query :source-port local)
                 (do () (nil)
                   (let ((m (udp-receive local :timeout (/ (max 0 (- deadline (get-internal-real-time))) 1000))))
                     (unless m (return))
                     (multiple-value-bind (addresses ttl rcode) (dns-answer m id type)
                       (when rcode                        ; the reply to this query
                         (when (or (/= rcode 0) (null addresses))
                           (return-from resolve-host (values nil :not-found)))
                         (setf (gethash key (network-interface/dns-cache interface))
                               (list addresses (+ (get-internal-real-time) (* 1000 (max 1 ttl)))))
                         (return-from resolve-host (values (first addresses) addresses))))))))
          (udp-close local)))))))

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

(defun tcp-check (tcb)
  "Signal any recorded connection failure on TCB with the remote address, port and reason."
  (let ((error (tcb/error tcb)))
    (when error
      (error "TCP connection to ~A:~D ~A." (ip-address-string (tcb/remote tcb)) (tcb/remote-port tcb)
             (case error (:refused "refused") (:reset "reset by the peer") (:timed-out "timed out")
               (:lost "was open when the system was saved, and is lost")
               (t (string-downcase (string error))))))))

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
      (call-with-tcp tcb (lambda () (%tcp-transmit tcb +tcp-syn+ #() (tcp-mss-octets remote))))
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
  (if (< (length (tcb/unacked tcb)) 32)
      (- (tcb/snd-wnd tcb) (logand (- (tcb/snd-nxt tcb) (tcb/snd-una tcb)) #xFFFFFFFF))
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
                (t (error "TCP connection to ~A:~D: the peer's window stayed closed."
                          (ip-address-string (tcb/remote tcb)) (tcb/remote-port tcb))))))))

(defun tcp-read (tcb buffer &key (start 0) (end (length buffer)) (timeout 30))
  "Reads into BUFFER from START to END what the connection TCB has received, waiting up to TIMEOUT
seconds for the first byte; returns the number of bytes read, 0 at the end of the stream.
Signals an error on timeout or a connection failure after buffered data has been consumed."
  (let ((deadline (+ (get-internal-real-time) (* 1000 timeout))))
    (let next ()
      (or (call-with-tcp tcb (lambda () (%tcp-read-ready tcb buffer start end)))
          (if (net-wait (lambda () (call-with-tcb-lock tcb (lambda () (%tcp-readable? tcb))))
                        (- deadline (get-internal-real-time)) (tcb/interface tcb))
              (next)
              (error "TCP connection to ~A:~D: nothing received in ~D seconds."
                     (ip-address-string (tcb/remote tcb)) (tcb/remote-port tcb) timeout))))))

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
                                (unwind-protect (ignore-errors (tcps-send s))
                                  (tcp-close (tcp-stream/connection s))))
          (stream/abort-fn s) (lambda ()
                                (setf (tcp-stream/output-fill s) 0)
                                (tcp-close (tcp-stream/connection s))))
    s))

;;; ---- HTTP (RFC 9110, 9112): a small server over TCP-LISTEN, one request per connection
;;;
;;; HTTP-SERVE accepts connections one after another and, on each, reads one request (its head up to
;;; +HTTP-HEAD-LIMIT+ bytes, then a body of its Content-Length), calls the handler and answers with
;;; Content-Length and "Connection: close".  The handler gets an HTTP-REQUEST and returns the body (a
;;; string, sent as UTF-8, or octets), and optionally the status and an alist of headers; a body of
;;; NIL is 404 Not Found, and an error in the handler 500.  No chunked bodies, no keep-alive.

(defconstant +http-head-limit+ 16384 "The largest request head HTTP-SERVE reads.")

(defstruct (http-request (:conc-name http-request/) (:predicate http-request?)
                         (:constructor make-http-request (method target version headers body peer)))
  "A parsed request for an HTTP-SERVE handler. TARGET includes the query, headers retain wire
order with lower-case names, BODY holds octets and PEER is the client's dotted IPv4 address."
  (method nil :read-only t)                ; a string, "GET" ...
  (target nil :read-only t)                ; the request target as sent: "/path?query"
  (version nil :read-only t)               ; "HTTP/1.1" ...
  (headers nil :read-only t)               ; an alist of (lower-case name . value), in the order received
  (body nil :read-only t)                  ; octets
  (peer nil :read-only t))                 ; the client's address, a dotted-quad string

(defun http-request-path (request)
  "The path of REQUEST's target, without its query."
  (let ((target (http-request/target request)))
    (subseq target 0 (or (position #\? target) (length target)))))

(defun http-request-query (request)
  "The query of REQUEST's target (after ?), or NIL."
  (let* ((target (http-request/target request)) (q (position #\? target)))
    (and q (subseq target (+ q 1)))))

(defun http-header (request name)
  "The value of REQUEST's header NAME (any case), or NIL."
  (cdr (assoc (string-downcase name) (http-request/headers request) :test #'string=)))

(defun http-reason (status)
  "Return the HTTP reason phrase for STATUS, falling back to the word Status for an unknown code."
  (case status
    (200 "OK") (201 "Created") (204 "No Content") (301 "Moved Permanently") (302 "Found")
    (304 "Not Modified") (400 "Bad Request") (403 "Forbidden") (404 "Not Found")
    (405 "Method Not Allowed") (408 "Request Timeout") (411 "Length Required")
    (413 "Content Too Large") (431 "Request Header Fields Too Large") (500 "Internal Server Error")
    (501 "Not Implemented") (503 "Service Unavailable") (t "Status")))

(defun http-head-end (data)
  "The index after the blank line ending the head in DATA, or NIL."
  (let ((n (length data)))
    (do ((i 3 (+ i 1))) ((>= i n) nil)
      (when (and (= (aref data i) 10) (= (aref data (- i 1)) 13) (= (aref data (- i 2)) 10) (= (aref data (- i 3)) 13))
        (return (+ i 1))))))

(defun http-lines (data end)
  "The lines of DATA below END, split at CRLF, as strings of the bytes' codes."
  (let ((lines '()) (start 0))
    (do ((i 0 (+ i 1))) ((>= i (- end 1)) (nreverse lines))
      (when (and (= (aref data i) 13) (= (aref data (+ i 1)) 10))
        (let ((line (make-string (- i start))))
          (dotimes (k (- i start)) (setf (char line k) (code-char (aref data (+ start k)))))
          (push line lines))
        (setq start (+ i 2))))))

(defun http-read-request (tcb timeout)
  "The request on TCB, an HTTP-REQUEST, or the status of an answer to give instead (an integer), or
NIL when the client sent nothing."
  (let ((data (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (buffer (make-array 4096 :element-type '(unsigned-byte 8)))
        (end nil))
    (do () (end)
      (let ((n (handler-case (tcp-read tcb buffer :timeout timeout) (error () -1))))
        (cond ((< n 0) (return-from http-read-request (if (plusp (length data)) 408 nil)))
              ((zerop n) (return-from http-read-request (if (plusp (length data)) 400 nil))))
        (dotimes (i n) (vector-push-extend (aref buffer i) data))
        (setq end (http-head-end data))
        (when (and (null end) (> (length data) +http-head-limit+))
          (return-from http-read-request 431))))
    (let* ((lines (http-lines data end))
           (request-line (first lines))
           (s1 (position #\Space request-line))
           (s2 (and s1 (position #\Space request-line :start (+ s1 1))))
           (headers '()))
      (unless (and s1 s2) (return-from http-read-request 400))
      (dolist (line (remove "" (rest lines) :test #'string=))   ; the blank line ending the head
        (let ((colon (position #\: line)))
          (unless colon (return-from http-read-request 400))
          (push (cons (string-downcase (subseq line 0 colon)) (string-trim " 	" (subseq line (+ colon 1))))
                headers)))
      (setq headers (nreverse headers))
      (when (assoc "transfer-encoding" headers :test #'string=) (return-from http-read-request 501))
      (let* ((length-header (cdr (assoc "content-length" headers :test #'string=)))
             (length (if length-header (parse-integer length-header :junk-allowed t) 0)))
        (unless (and length (<= 0 length)) (return-from http-read-request 400))
        (when (> length 67108864) (return-from http-read-request 413))
        (let ((body (make-array length :element-type '(unsigned-byte 8)))
              (have (min length (- (length data) end))))
          (replace body data :start2 end :end2 (+ end have))
          (do () ((>= have length))
            (let ((n (handler-case (tcp-read tcb body :start have :timeout timeout) (error () 0))))
              (when (zerop n) (return-from http-read-request 400))
              (setq have (+ have n))))
          (make-http-request (subseq request-line 0 s1) (subseq request-line (+ s1 1) s2)
                              (subseq request-line (+ s2 1)) headers body
                              (values (tcp-connection-peer tcb))))))))

(defun http-octets (body)
  "Encode a string BODY as UTF-8, use an empty octet array for NIL and pass other bodies through
unchanged."
  (cond ((null body) (make-array 0 :element-type '(unsigned-byte 8)))
        ((stringp body) (utf-8-octets body))
        (t body)))

(defun http-respond (tcb status headers body head-only)
  "Writes the response to TCB: the status line, HEADERS (an alist), Content-Type when HEADERS has
none, Content-Length, Connection: close, then BODY unless HEAD-ONLY."
  (let* ((octets (http-octets body))
         (crlf (coerce '(#\Return #\Newline) 'string))
         (head (with-output-to-string (s)
                 (format s "HTTP/1.1 ~D ~A~A" status (http-reason status) crlf)
                 (dolist (h headers) (format s "~A: ~A~A" (car h) (cdr h) crlf))
                 (unless (assoc "content-type" headers :test #'string-equal)
                   (format s "Content-Type: text/plain; charset=utf-8~A" crlf))
                 (format s "Content-Length: ~D~AConnection: close~A~A" (length octets) crlf crlf crlf))))
    (tcp-write tcb (utf-8-octets head))
    (unless (or head-only (zerop (length octets)))
      (tcp-write tcb octets))))

(defun http-handle (tcb handler timeout log)
  "Serves the one request on TCB, then closes it; the status answered, or NIL."
  (let ((request (http-read-request tcb timeout)) (status nil))
    (cond ((null request))
          ((integerp request)
           (setq status request)
           (http-respond tcb status '() (format nil "~D ~A~%" status (http-reason status)) nil))
          (t
           (multiple-value-bind (body code headers)
               (handler-case (funcall handler request)
                 (error (e) (values (format nil "500 Internal Server Error~%~A~%" e) 500)))
             (setq status (or code (if body 200 404)))
             (http-respond tcb status headers (or body (format nil "~D ~A~%" status (http-reason status)))
                            (string= (http-request/method request) "HEAD")))))
    (when (and log status)
      (format log "~&~A ~A ~A ~D~%" (values (tcp-connection-peer tcb))
              (if (http-request? request) (http-request/method request) "-")
              (if (http-request? request) (http-request/target request) "-") status)
      (force-output log))
    (tcp-close tcb)
    status))

(defun http-default-handler (request)
  "A page that says what answers: DJOS, the Lisp, the address and the request's path."
  (let ((status (network-status)))
    (format nil "Hello from DJOS.~%~A ~A, at ~A~%You asked for ~A~%"
            (lisp-implementation-type) (lisp-implementation-version) (getf status :address)
            (http-request/target request))))

(defun http-serve (&key (handler #'http-default-handler) (port 80) count (timeout 10) (backlog 16) log)
  "Serves HTTP on PORT: each connection gets one request, which HANDLER answers (see
HTTP-DEFAULT-HANDLER).  Stops after COUNT connections (NIL: never); TIMEOUT is the seconds a client
may take to send its request; LOG, a stream, gets a line per request.  Returns the number of
connections served."
  (let ((listener (tcp-listen port :backlog backlog)) (served 0))
    (unwind-protect
         (do () ((and count (>= served count)) served)
           (let ((tcb (tcp-accept listener)))
             (handler-case (http-handle tcb handler timeout log)
               (error (e)
                 (when log (format log "~&HTTP connection from ~A: ~A~%" (values (tcp-connection-peer tcb)) e))
                 (tcp-abort tcb)))
             (setq served (+ served 1))))
      (tcp-unlisten listener))))

(defun network-status ()
  "A plist describing the interface, or NIL when the network is not started."
  (let ((i *interface*))
    (and i (list :device (nic/name (network-interface/nic i)) :mac (mac-address-string (network-interface/mac i))
                 :ipv6 (list :link-local (ipv6-slot-string (network-interface/ip6-link-local i))
                             :address (ipv6-slot-string (network-interface/ip6-global i))
                             :router (ipv6-slot-string (network-interface/ip6-router i))
                             :dns (ipv6-slot-string (network-interface/ip6-dns i)))
                 :address (ip-address-string (network-interface/address i))
                 :netmask (ip-address-string (network-interface/netmask i))
                 :gateway (ip-address-string (network-interface/gateway i))
                 :dns (ip-address-string (network-interface/dns i))
                 :lease (network-interface/lease i)
                 :frames-in (network-interface/frames-in i) :frames-out (network-interface/frames-out i)))))

(import '(network-start network-status ping arp-resolve resolve-host udp-open udp-close udp-send udp-receive
          tcp-connect tcp-write tcp-read tcp-close tcp-abort tcp-connection-state open-tcp-stream
          tcp-listen tcp-accept tcp-unlisten tcp-listener-port tcp-connection-peer tcp-connection-stream
          http-serve http-default-handler http-request http-request? http-request/method http-request/target
          http-request/version http-request/headers http-request/body http-request/peer http-request-path
          http-request-query http-header
          ip-address-string parse-ip-address parse-ipv6-address ipv6-address-string ipv6-address?)
        "COMMON-LISP-USER")
