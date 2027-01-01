;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;; IPv6 for the network stack of net.lisp: addresses, the IPv6 header (RFC 8200), ICMPv6 echo
;;; (RFC 4443), Neighbor Discovery (RFC 4861: neighbor and router solicitations and advertisements,
;;; in place of ARP) and stateless address autoconfiguration (RFC 4862: a link-local address, then a
;;; global one from a router's prefix, with duplicate address detection for the link-local one).
;;;
;;; An IPv6 address is an integer of 129 bits: the 128 bits of the address with bit 128 set.  The
;;; marker keeps IPv4 and IPv6 addresses apart (IPV6-ADDRESS?) while both stay plain integers that
;;; = and EQUAL hash tables compare, so UDP, TCP, DNS and the ping code of net.lisp serve both
;;; protocols and only choose the IP layer by the destination's kind (%IP-SEND).  UDP and TCP over
;;; IPv6 differ only in the pseudo-header of the checksum (PSEUDO-CHECKSUM) and the MSS.
;;;
;;; Not here: fragmentation (a datagram that is not a whole packet is dropped, as for IPv4), the
;;; expiry of prefixes and routers (their lifetimes are read, not counted), DHCPv6, privacy
;;; addresses (the interface identifier is the EUI-64 of the MAC), and neighbor cache aging.

(defun make-ipv6-address (bits)
  "The IPv6 address of the 128 bits BITS, in the representation of this file."
  (logior (ash 1 128) bits))

(defun ipv6-address? (x)
  "True when X is an IPv6 address (net6.lisp's representation), false for an IPv4 address."
  (and (integerp x) (> x #xFFFFFFFF)))

(defun ipv6-bits (address)
  "The 128 bits of the IPv6 ADDRESS."
  (ldb (byte 128 0) address))

(defun be128 (bytes i)
  "The 128-bit network-order integer in BYTES at I."
  (let ((value 0))
    (dotimes (k 16 value)
      (setq value (+ (ash value 8) (aref bytes (+ i k)))))))

(defun put-be128 (bytes i value)
  "Store the low 128 bits of VALUE (an IPv6 address, with or without its marker) in BYTES at I, network order."
  (dotimes (k 16)
    (setf (aref bytes (+ i k)) (ldb (byte 8 (* 8 (- 15 k))) value))))

;;; ---- text

(defun parse-ipv6-address (string)
  "The IPv6 address written in STRING (RFC 4291, 2.2): eight groups of up to four hexadecimal digits,
one run of zero groups written ::, and optionally a dotted IPv4 address in place of the last two
groups; a zone (%eth0) is ignored."
  (let* ((zone (position #\% string))
         (string (if zone (subseq string 0 zone) string))
         (double (search "::" string)))
    (flet ((bad () (error "Bad IPv6 address: ~A" string)))
      (when (and double (search "::" string :start2 (+ double 1))) (bad))
      (flet ((groups (text)
               (let ((result '()) (start 0))
                 (when (plusp (length text))
                   (do () (nil)
                     (let* ((end (or (position #\: text :start start) (length text)))
                            (part (subseq text start end)))
                       (cond ((find #\. part)
                              (unless (= end (length text)) (bad))
                              (let ((v4 (parse-ip-address part)))
                                (push (ldb (byte 16 16) v4) result)
                                (push (ldb (byte 16 0) v4) result)))
                             (t (unless (and (<= 1 (length part) 4) (every (lambda (c) (digit-char-p c 16)) part))
                                  (bad))
                                (push (parse-integer part :radix 16) result)))
                       (when (= end (length text)) (return))
                       (setq start (+ end 1)))))
                 (nreverse result))))
        (let* ((head (groups (if double (subseq string 0 double) string)))
               (tail (if double (groups (subseq string (+ double 2))) '()))
               (missing (- 8 (length head) (length tail))))
          (if double
              (when (< missing 1) (bad))
              (unless (zerop missing) (bad)))
          (let ((bits 0))
            (dolist (group (append head (make-list missing :initial-element 0) tail))
              (setq bits (+ (ash bits 16) group)))
            (make-ipv6-address bits)))))))

(defun ipv6-address-string (address)
  "ADDRESS in the compressed form of RFC 5952: lower-case hexadecimal groups without leading zeros,
the longest run of two or more zero groups (the first, if there are two) written ::."
  (let ((bits (ipv6-bits address)) (groups '()) (best-start 0) (best-length 0))
    (dotimes (i 8) (push (ldb (byte 16 (* 16 i)) bits) groups))
    (do ((i 0)) ((>= i 8))
      (if (zerop (nth i groups))
          (let ((j i))
            (do () ((or (>= j 8) (/= 0 (nth j groups)))) (setq j (+ j 1)))
            (when (> (- j i) best-length) (setq best-start i best-length (- j i)))
            (setq i j))
          (setq i (+ i 1))))
    (flet ((hex (group) (string-downcase (format nil "~X" group))))
      (if (< best-length 2)
          (format nil "~{~A~^:~}" (mapcar #'hex groups))
          (format nil "~{~A~^:~}::~{~A~^:~}"
                  (mapcar #'hex (subseq groups 0 best-start))
                  (mapcar #'hex (subseq groups (+ best-start best-length))))))))

(defun ipv6-slot-string (address)
  "ADDRESS as text, or \"none\" for 0 (an interface slot that is not set)."
  (if (zerop address) "none" (ip-address-string address)))

;;; ---- address kinds

(defun ipv6-multicast? (address)
  "True for a multicast address (ff00::/8)."
  (= (ldb (byte 8 120) address) #xFF))

(defun ip6-link-local-scope? (address)
  "True for an address that stays on the link: fe80::/10, or multicast of scope 2 (ff02::/16)."
  (let ((bits (ipv6-bits address)))
    (or (= (ash bits -118) #x3FA) (= (ash bits -112) #xFF02))))

(defun ipv6-all-nodes ()
  "The all-nodes link-local multicast address, ff02::1."
  (make-ipv6-address (logior (ash #xFF02 112) 1)))

(defun ipv6-all-routers ()
  "The all-routers link-local multicast address, ff02::2."
  (make-ipv6-address (logior (ash #xFF02 112) 2)))

(defun ipv6-solicited-node (address)
  "The solicited-node multicast address of ADDRESS: ff02::1:ff00:0 with the low 24 bits of ADDRESS."
  (make-ipv6-address (logior (ash #xFF02 112) (ash 1 32) (ash #xFF00 16) (ldb (byte 24 0) address))))

(defun ipv6-multicast-mac (address)
  "The Ethernet multicast address of the IPv6 multicast ADDRESS: 33:33 and its low 32 bits."
  (logior #x333300000000 (ldb (byte 32 0) address)))

(defun eui64-identifier (mac)
  "The modified EUI-64 interface identifier of the 48-bit MAC (RFC 4291, appendix A): FF FE in the middle,
the universal/local bit inverted."
  (+ (ash (logxor (ldb (byte 24 24) mac) #x020000) 40) (ash #xFFFE 24) (ldb (byte 24 0) mac)))

(defun ipv6-configured? (interface)
  "True when INTERFACE has an IPv6 link-local address."
  (plusp (network-interface/ip6-link-local interface)))

(defun ip6-ours? (interface address)
  "True when ADDRESS is a unicast address of INTERFACE."
  (or (= address (network-interface/ip6-link-local interface))
      (and (plusp (network-interface/ip6-global interface)) (= address (network-interface/ip6-global interface)))))

(defun ip6-for-us? (interface destination)
  "True when a packet to DESTINATION is for INTERFACE: one of its addresses, all nodes, or the solicited-node
multicast address of one of them."
  (let ((global (network-interface/ip6-global interface)))
    (or (ip6-ours? interface destination)
        (= destination (ipv6-all-nodes))
        (= destination (ipv6-solicited-node (network-interface/ip6-link-local interface)))
        (and (plusp global) (= destination (ipv6-solicited-node global))))))

(defun ip6-on-link? (interface address)
  "True when ADDRESS is on the link of INTERFACE: link-local, or in the /64 of its global prefix."
  (let ((prefix (network-interface/ip6-prefix interface)))
    (or (ip6-link-local-scope? address)
        (and (plusp prefix) (= (ash (ipv6-bits address) -64) (ash (ipv6-bits prefix) -64))))))

(defun ip6-source-address (interface destination)
  "The address of INTERFACE to send to DESTINATION from: the link-local address for a destination
on the link by scope, else the global one when it has it."
  (let ((link-local (network-interface/ip6-link-local interface)) (global (network-interface/ip6-global interface)))
    (when (zerop link-local) (error "IPv6 is not configured: this interface has no IPv6 address."))
    (if (or (zerop global) (ip6-link-local-scope? destination)) link-local global)))

;;; ---- the IPv6 layer

(defun ip6-next-hop (interface destination)
  "DESTINATION when it is on the link, else the default router, else NIL."
  (cond ((ip6-on-link? interface destination) destination)
        ((plusp (network-interface/ip6-router interface)) (network-interface/ip6-router interface))
        (t nil)))

(defun ip6-neighbor-resolve (interface address timeout)
  "The MAC address of the neighbor at ADDRESS: from the cache, else asked by neighbor solicitation
for up to TIMEOUT seconds; NIL when it does not answer.  An address whose duplicate detection still runs may not
solicit (RFC 4429, 3.2), so a neighbor not in the cache then waits for its end."
  (let ((table (network-interface/ip6-neighbors interface)))
    (or (gethash address table)
        (when (network-interface/ip6-optimistic interface)
          (net-wait (lambda () (or (gethash address table) (not (network-interface/ip6-optimistic interface)))) 1500 interface)
          (gethash address table))
        (let ((deadline (+ (get-internal-real-time) (* 1000 timeout))))
          (do () (nil)
            (%ndp-solicit interface address (ip6-source-address interface address))
            (let ((mac (net-wait (lambda () (gethash address table))
                                 (min 500 (max 0 (- deadline (get-internal-real-time)))) interface)))
              (when mac (return mac)))
            (when (>= (get-internal-real-time) deadline) (return nil)))))))

(defun %ip6-send (interface destination protocol payload &optional (hop-limit 64) source)
  "Sends PAYLOAD to the IPv6 DESTINATION in one packet with next header PROTOCOL, from SOURCE (by default
the address that fits DESTINATION); T, or NIL when the next hop does not answer neighbor discovery.
Neighbor discovery messages go with HOP-LIMIT 255, which receivers check to know they come from the link."
  (let ((mac (if (ipv6-multicast? destination)
                 (ipv6-multicast-mac destination)
                 (let ((next (ip6-next-hop interface destination)))
                   (and next (ip6-neighbor-resolve interface next 3))))))
    (when mac
      (let* ((length (length payload))
             (p (zero-octets (+ 40 length))))
        (setf (aref p 0) #x60)
        (put-be16 p 4 length)
        (setf (aref p 6) protocol (aref p 7) hop-limit)
        (put-be128 p 8 (or source (ip6-source-address interface destination)))
        (put-be128 p 24 destination)
        (replace p payload :start1 40)
        (%ethernet-send interface mac +ethertype-ip6+ p)))))

(defun %ip6-receive (interface frame)
  "Check the IPv6 header of FRAME and that the packet is for INTERFACE, learn the sender's MAC address
when it is on the link, skip hop-by-hop, routing and destination option headers, and hand the payload
to ICMPv6, TCP or UDP.  Fragments and other headers are dropped."
  (when (and (>= (length frame) 54) (= (ash (aref frame 14) -4) 6) (ipv6-configured? interface))
    (let ((end (+ 54 (be16 frame 18))))
      (when (<= end (length frame))
        (let ((source (make-ipv6-address (be128 frame 22)))
              (destination (make-ipv6-address (be128 frame 38)))
              (next (aref frame 20)) (start 54))
          (when (ip6-for-us? interface destination)
            (do () ((not (member next '(0 43 60))))
              (when (> (+ start 8) end) (return-from %ip6-receive nil))
              (let ((following (aref frame start)))
                (setq start (+ start (* 8 (+ 1 (aref frame (+ start 1)))))
                      next following)))
            (when (<= start end)
              (when (and (plusp (ipv6-bits source)) (not (ipv6-multicast? source)) (ip6-on-link? interface source))
                (setf (gethash source (network-interface/ip6-neighbors interface)) (be48 frame 6)))
              (let ((data (subseq frame start end)))
                (case next
                  (58 (%icmp6-receive interface source destination (be48 frame 6) (aref frame 21) data))
                  (6 (%tcp-receive interface source destination data))
                  (17 (%udp-receive interface source destination data)))))))))))

;;; ---- ICMPv6 (RFC 4443)

(defun %icmp6-receive (interface source destination mac hop-limit data)
  "Check the ICMPv6 checksum of DATA and answer echo requests, record echo replies like ICMP's, and
pass Neighbor Discovery messages (valid only with HOP-LIMIT 255) to their handlers.  MAC is the
sender's Ethernet address."
  (when (and (>= (length data) 8) (zerop (pseudo-checksum source destination +ip6-icmp+ data)))
    (let ((type (aref data 0)))
      (cond ((= type 128)
             (let ((reply (copy-seq data))
                   (us (if (ipv6-multicast? destination) (ip6-source-address interface source) destination)))
               (setf (aref reply 0) 129)
               (put-be16 reply 2 0)
               (put-be16 reply 2 (pseudo-checksum us source +ip6-icmp+ reply))
               (%ip6-send interface source +ip6-icmp+ reply 64 us)))
            ((= type 129)
             (setf (network-interface/echo-replies interface)
                   (cons (list source (be16 data 4) (be16 data 6) (get-internal-real-time)) (network-interface/echo-replies interface))))
            ((/= hop-limit 255))
            ((= type 134) (%ndp-router-advertisement interface source mac data))
            ((= type 135) (%ndp-neighbor-solicitation interface source mac data))
            ((= type 136) (%ndp-neighbor-advertisement interface mac data))))))

;;; ---- Neighbor Discovery (RFC 4861)

(defun ndp-map-options (function data start)
  "Calls FUNCTION with the type, the index in DATA and the size in bytes of each Neighbor Discovery option
from START; stops at a malformed one."
  (do ((i start (+ i (* 8 (aref data (+ i 1)))))) ((> (+ i 2) (length data)))
    (let ((units (aref data (+ i 1))))
      (when (or (zerop units) (> (+ i (* 8 units)) (length data))) (return))
      (funcall function (aref data i) i (* 8 units)))))

(defun ndp-link-address (data start type)
  "The MAC address in the first source (1) or target (2) link-layer address option of DATA from START, or NIL."
  (let ((found nil))
    (ndp-map-options (lambda (kind i size)
                       (when (and (null found) (= kind type) (= size 8)) (setq found (be48 data (+ i 2)))))
                     data start)
    found))

(defun %ndp-send (interface destination source message)
  "Seal the ICMPv6 MESSAGE (checksum) and send it from SOURCE to DESTINATION with hop limit 255."
  (put-be16 message 2 0)
  (put-be16 message 2 (pseudo-checksum source destination +ip6-icmp+ message))
  (%ip6-send interface destination +ip6-icmp+ message 255 source))

(defun %ndp-solicit (interface target source)
  "Asks, with a neighbor solicitation from SOURCE, for the MAC address of TARGET.  From the unspecified
address (duplicate address detection) it carries no link-layer address."
  (let* ((unspecified (zerop (ipv6-bits source)))
         (message (zero-octets (if unspecified 24 32))))
    (setf (aref message 0) 135)
    (put-be128 message 8 target)
    (unless unspecified
      (setf (aref message 24) 1 (aref message 25) 1)
      (put-be48 message 26 (network-interface/mac interface)))
    (%ndp-send interface (ipv6-solicited-node target) source message)))

(defun %ndp-advertise (interface target destination solicited)
  "Sends a neighbor advertisement for our address TARGET to DESTINATION, flagged as an answer when SOLICITED.
It overrides what the neighbors know, unless duplicate address detection still runs (RFC 4429, 3.3)."
  (let ((message (zero-octets 32)))
    (setf (aref message 0) 136
          (aref message 4) (logior (if solicited #x40 0) (if (network-interface/ip6-optimistic interface) 0 #x20))
          (aref message 24) 2 (aref message 25) 1)
    (put-be128 message 8 target)
    (put-be48 message 26 (network-interface/mac interface))
    (%ndp-send interface destination target message)))

(defun %ndp-router-solicit (interface)
  "Asks the routers on the link to advertise themselves now, without our link-layer address while another node may turn
out to have the same IPv6 address (RFC 4429, 3.2)."
  (let ((message (zero-octets (if (network-interface/ip6-optimistic interface) 8 16))))
    (setf (aref message 0) 133)
    (unless (network-interface/ip6-optimistic interface)
      (setf (aref message 8) 1 (aref message 9) 1)
      (put-be48 message 10 (network-interface/mac interface)))
    (%ndp-send interface (ipv6-all-routers) (network-interface/ip6-link-local interface) message)))

(defun %ndp-neighbor-solicitation (interface source mac data)
  "Answers a neighbor solicitation for one of our addresses; remembers the sender's MAC address (the
frame's MAC, unless the message names one).  A solicitation from the unspecified address is another
node's duplicate address detection of an address we hold: the answer goes to all nodes."
  (when (>= (length data) 24)
    (let ((target (make-ipv6-address (be128 data 8))))
      (when (ip6-ours? interface target)
        (if (zerop (ipv6-bits source))
            (%ndp-advertise interface target (ipv6-all-nodes) nil)
            (progn (setf (gethash source (network-interface/ip6-neighbors interface))
                         (or (ndp-link-address data 24 1) mac))
                   (%ndp-advertise interface target source t)))))))

(defun %ndp-neighbor-advertisement (interface mac data)
  "Records the MAC address a neighbor advertisement gives for its target; an advertisement for an
address of ours means another node holds it (duplicate address detection failed)."
  (when (>= (length data) 24)
    (let ((target (make-ipv6-address (be128 data 8))))
      (if (ip6-ours? interface target)
          (setf (network-interface/ip6-dad-failed interface) t)
          (setf (gethash target (network-interface/ip6-neighbors interface))
                (or (ndp-link-address data 24 2) mac))))))

(defun %ndp-router-advertisement (interface source mac data)
  "Takes the router that sent the advertisement DATA (from a link-local SOURCE, MAC its Ethernet
address) as the default router unless its lifetime is 0, makes a global address from a /64 prefix
marked for autoconfiguration (RFC 4862: prefix and EUI-64 identifier) and records the first
recursive DNS server option (RFC 8106)."
  (when (and (>= (length data) 16) (= (ash (ipv6-bits source) -118) #x3FA))
    (let ((router-mac (or (ndp-link-address data 16 1) mac)))
      (cond ((plusp (be16 data 6))
             (setf (network-interface/ip6-router interface) source
                   (gethash source (network-interface/ip6-neighbors interface)) router-mac))
            ((= source (network-interface/ip6-router interface))
             (setf (network-interface/ip6-router interface) 0)))
      (ndp-map-options
       (lambda (kind i size)
         (cond ((and (= kind 3) (= size 32) (= (aref data (+ i 2)) 64) (logtest (aref data (+ i 3)) #x40)
                     (plusp (be32 data (+ i 4))))
                (let ((prefix (ash (ldb (byte 64 64) (be128 data (+ i 16))) 64)))
                  (unless (= (ash prefix -118) #x3FA)
                    (setf (network-interface/ip6-prefix interface) (make-ipv6-address prefix)
                          (network-interface/ip6-global interface)
                          (make-ipv6-address (logior prefix (eui64-identifier (network-interface/mac interface))))))))
               ((and (= kind 25) (>= size 24) (plusp (be32 data (+ i 4))))
                (setf (network-interface/ip6-dns interface) (make-ipv6-address (be128 data (+ i 8)))))))
       data 16))))

;;; ---- starting IPv6 on an interface

(defun ipv6-start (interface)
  "Gives INTERFACE its link-local address (fe80::/64 with the EUI-64 identifier of the MAC), asks whether another node
has it (RFC 4862) and asks the routers for a prefix.  The addresses are used at once, by the rules of RFC 4429, while
IPV6-SETTLE waits for the answers in a thread of its own."
  (call-with-net interface (lambda ()
    (let ((link-local (make-ipv6-address (logior (ash #xFE80 112) (eui64-identifier (network-interface/mac interface))))))
      (setf (network-interface/ip6-dad-failed interface) nil
            (network-interface/ip6-optimistic interface) t
            (network-interface/ip6-settling interface) t
            (network-interface/ip6-link-local interface) link-local)
      (%ndp-solicit interface link-local (make-ipv6-address 0))
      (%ndp-router-solicit interface))))
  (if (thread-create-possible?)
      (make-thread #'ipv6-settle :name "IPv6" :arguments (list interface))
      (ipv6-settle interface)))

(defun ipv6-settle (interface)
  "Ends INTERFACE's duplicate address detection after a second, turning IPv6 off if another node has its address; then,
if no router has answered, asks once more and gives them another second."
  (net-wait (lambda () (network-interface/ip6-dad-failed interface)) 1000 interface)
  (cond ((network-interface/ip6-dad-failed interface)
         (let ((address (network-interface/ip6-link-local interface)))
           (setf (network-interface/ip6-link-local interface) 0
                 (network-interface/ip6-global interface) 0)
           (format t "~&DJOS: network: IPv6: ~A is in use by another node, IPv6 is off~%" (ip-address-string address))))
        (t (setf (network-interface/ip6-optimistic interface) nil)
           (unless (plusp (network-interface/ip6-router interface))
             (%ndp-router-solicit interface)
             (net-wait (lambda () (plusp (network-interface/ip6-router interface))) 1000 interface))))
  (setf (network-interface/ip6-optimistic interface) nil
        (network-interface/ip6-settling interface) nil))

(defun ipv6-await-router (interface)
  "Waits until a router has advertised itself to INTERFACE or IPV6-SETTLE has given up."
  (net-wait (lambda () (or (plusp (network-interface/ip6-router interface))
                           (not (network-interface/ip6-settling interface))))
            3000 interface))

(defun ipv6-report (interface)
  "Prints INTERFACE's IPv6 configuration, if it has one."
  (when (ipv6-configured? interface)
    (let ((link-local (ip-address-string (network-interface/ip6-link-local interface))))
      (if (plusp (network-interface/ip6-router interface))
          (format t "~&DJOS: network: IPv6 link-local ~A, address ~A, router ~A, DNS ~A~%"
                  link-local (ipv6-slot-string (network-interface/ip6-global interface))
                  (ip-address-string (network-interface/ip6-router interface))
                  (ipv6-slot-string (network-interface/ip6-dns interface)))
          (format t "~&DJOS: network: IPv6 link-local ~A, no router~:[~; yet~]~%" link-local
                  (network-interface/ip6-settling interface))))))
