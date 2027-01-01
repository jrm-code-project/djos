;;; -*- mode: lisp; -*-
;;; The network (DECISIONS.md D44, DRIVERS.md 11), in Common Lisp.  This file has addresses, the interface, Ethernet,
;;; ARP, IPv4 and ICMP echo.  Below it are pci.lisp, virtio.lisp and virtio-net.lisp; above it, in this order:
;;;   net-udp              UDP (ports with receive queues), the DHCP client and a DNS resolver
;;;   net-tcp              TCP's connections, listeners, segments and timers
;;;   net-tcp-connections  TCP for its users: connecting, reading, writing, closing, listening, streams
;;;   net-http             a small HTTP server; it also gives COMMON-LISP-USER the network's names
;;;   net6                 IPv6
;;;
;;; Network waiters and the TCP timer worker call NET-POLL to dispatch received frames.
;;;
;;; Addresses are integers: an IPv4 address the 32-bit number of its four bytes (10.0.2.15 is
;;; #x0A00020F), a MAC address the 48-bit number of its six.  NETWORK-START asks DHCP for the
;;; interface's address, netmask, gateway and DNS server, unless it is given an address.

(in-package "DJOS-SYSTEM")

;;; ---- bytes in network order: bytes.lisp (BE16, PUT-BE16, ...)

(defun internet-checksum (bytes &optional (start 0) (end (length bytes)) (sum 0))
  "The Internet checksum (RFC 1071) of BYTES from START to END: the complement of the ones'
complement sum of its 16-bit words, and of SUM, that of words before them."
  (let ((i start))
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
  (ip6-optimistic nil)                  ; true while that detection runs and the addresses are used already (RFC 4429)
  (ip6-settling nil)                    ; true until it has ended and a router has answered or had time to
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

(defun network-start (&key address (netmask "255.255.255.0") gateway dns (dhcp-timeout 10) (ipv6 t) (wait t))
  "Finds the first network device (virtio-net, Intel's e1000, or Hyper-V's NetVSC) and starts it.  With ADDRESS
(and NETMASK, GATEWAY and DNS, dotted-quad strings or integers) the IPv4 configuration is static;
without, DHCP provides it.  Unless IPV6 is NIL the interface also gets an IPv6 link-local address
and, from a router's advertisement, a global one (IPV6-START, net6.lisp).  Unless WAIT is NIL it waits up to two
seconds for that advertisement if DHCP was faster.  Returns the interface's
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
             (when ipv6 (ipv6-await-router interface))
             (cond ((plusp (network-interface/ip6-global interface))
                    (write-line "DJOS: network: no answer from DHCP: IPv6 only"))
                   (t (write-line "DJOS: network: no answer from DHCP")
                      (return-from network-start nil)))))
      (when ipv6
        (when wait (ipv6-await-router interface))
        (ipv6-report interface))
      (when (plusp (network-interface/address interface))
        (format t "~&DJOS: network: address ~A~A, netmask ~A, gateway ~A, DNS ~A~%"
                (ip-address-string (network-interface/address interface)) (if address "" " (DHCP)")
                (ip-address-string (network-interface/netmask interface)) (ip-address-string (network-interface/gateway interface))
                (ip-address-string (network-interface/dns interface))))
      (if (plusp (network-interface/address interface))
          (ip-address-string (network-interface/address interface))
          (ip-address-string (network-interface/ip6-global interface))))))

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

;;; ---- Ethernet

(defconstant +ethertype-ip+ #x0800 "Ethernet type field for an IPv4 packet.")
(defconstant +ethertype-arp+ #x0806 "Ethernet type field for an ARP request or reply.")
(defconstant +broadcast-mac+ #xFFFFFFFFFFFF "The 48-bit destination address for all stations on the local link.")

(defun %ethernet-send (interface destination type payload)
  "Wrap PAYLOAD in an Ethernet frame of the given TYPE, pad to at least 60 bytes, count the
outgoing frame and transmit it to DESTINATION."
  (let ((frame (zero-octets (max 60 (+ 14 (length payload))))))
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
             (p (zero-octets length)))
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
        (let ((request (zero-octets 40))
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
