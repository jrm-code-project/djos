;;; -*- mode: lisp; -*-
;;; UDP over net.lisp's IP, and the two protocols above it that the network needs: DHCP and DNS (D44; split from
;;; net.lisp).

(in-package "DJOS-SYSTEM")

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
  (let ((labels (remove "" (split-string name #\.) :test #'string=)))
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
