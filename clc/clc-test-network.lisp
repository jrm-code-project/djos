;;; -*- mode: lisp; -*-
;;; The network on the target (D44): virtio-net, UDP, DHCP, DNS, and TCP's client side and timers.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- the network (D44): virtio-net on QEMU's user network

(defparameter *qemu-network-arguments*
  '("-netdev" "user,id=net0" "-device" "virtio-net-pci,netdev=net0,disable-legacy=on")
  "A virtio-net device (modern only) on QEMU's user network: QEMU's DHCP server gives the guest
10.0.2.15; the gateway 10.0.2.2 answers ARP and ICMP echo and forwards UDP to the host's 127.0.0.1;
10.0.2.3 forwards DNS queries to the host's resolver.")

(test virtio-net-ping
  "The target finds the virtio-net device, takes a static address, resolves the gateway's MAC
address with ARP and gets replies to ICMP echo requests from it; received frames arrive by MSI-X."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (format t "~&CHECKSUM ~X~%"   ; RFC 1071's example sums to DDF2
                                      (djos-system::internet-checksum
                                       (coerce '(0 1 #xF2 3 #xF4 #xF5 #xF6 #xF7) '(vector (unsigned-byte 8)))))
                              (djos-system::network-start :address "10.0.2.15" :gateway "10.0.2.2" :dns "10.0.2.3")
                              (format t "~&GATEWAY ~A~%" (djos-system::mac-address-string (djos-system::arp-resolve "10.0.2.2")))
                              (format t "~&REPLIES ~D~%" (djos-system::ping "10.0.2.2" :count 3))
                              (format t "~&STATUS ~S~%" (djos-system::network-status))
                              (let ((vector (djos-system::nic/vector
                                             (djos-system::network-interface/nic (djos-system::current-interface)))))
                                (format t "~&NIC-VECTOR ~D~%NIC-INTERRUPTS ~A~%" vector
                                        (if (plusp (djos-system::interrupt-count vector)) "SOME" "NONE"))))
                            :timeout 300 :qemu-arguments *qemu-network-arguments*)))
    (has output "CHECKSUM 220D" "DJOS: network: virtio-net at " "MAC 52:54:00:12:34:56"
                "address 10.0.2.15, netmask 255.255.255.0, gateway 10.0.2.2, DNS 10.0.2.3"
                "GATEWAY 52:55:0a:00:02:02" "icmp_seq=3" "REPLIES 3" "NIC-VECTOR 49")                ; received frames interrupt through MSI-X (D47)
    (has output "NIC-INTERRUPTS SOME" "DJOS: compiled code returned")))

;;; UDP servers on the host's 127.0.0.1, which the guest reaches as 10.0.2.2: an echo, and a DNS
;;; server that knows one name

(defun udp-server-socket (&key ipv6?)
  "A non-blocking UDP socket bound to an ephemeral port of 127.0.0.1, or of ::1 if IPV6?; the socket and its port."
  (let ((socket (make-instance (sock (if ipv6? "INET6-SOCKET" "INET-SOCKET")) :type :datagram :protocol :udp)))
    (funcall (sock "SOCKET-BIND") socket (if ipv6? #(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1) #(127 0 0 1)) 0)
    (funcall (fdefinition (list 'setf (sock "NON-BLOCKING-MODE"))) t socket)
    (values socket (nth-value 1 (funcall (sock "SOCKET-NAME") socket)))))

(defun udp-serve (socket reply)
  "Answers every datagram waiting on SOCKET with (funcall REPLY bytes), unless that is NIL."
  (let ((buffer (make-array 2048 :element-type '(unsigned-byte 8))))
    (let next ()
      (multiple-value-bind (data length host port)
          (handler-case (funcall (sock "SOCKET-RECEIVE") socket buffer 2048)
            (error () nil))
        ;; with nothing waiting, Windows reports the length as 4294967295 (-1)
        (when (and data length (< 0 length 2049))
          (let ((answer (funcall reply (subseq buffer 0 length))))
            (when answer
              (funcall (sock "SOCKET-SEND") socket answer (length answer)
                       :address (list host port))))
          (next))))))

(defun dns-name-at (bytes i)
  "The dotted name at I in BYTES (no compression: a question as the client sent it)."
  (with-output-to-string (out)
    (let next ((i i))
      (let ((n (aref bytes i)))
        (unless (zerop n)
          (unless (= i 12) (write-char #\. out))
          (dotimes (k n) (write-char (code-char (aref bytes (+ i 1 k))) out))
          (next (+ i 1 n)))))))

(defun fake-dns-reply (query)
  "The reply to QUERY: test.djos.example is a CNAME of www.djos.example, which is 192.0.2.7 (both
records name their owner by compression pointers); any other name does not exist."
  (let* ((question-end (+ 12 (1+ (let next ((i 12))
                                   (let ((n (aref query i)))
                                     (if (zerop n) (- i 12) (next (+ i 1 n))))))
                          4))
         (name (dns-name-at query 12))
         (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (flet ((u8 (b)
             "Append one DNS record byte B to the response buffer."
             (vector-push-extend b out))
           (u16 (v)
             "Append a 16-bit DNS field V in network byte order."
             (vector-push-extend (ldb (byte 8 8) v) out) (vector-push-extend (ldb (byte 8 0) v) out)))
      (u16 (+ (* 256 (aref query 0)) (aref query 1)))
      (let ((found (string-equal name "test.djos.example")))
        (u16 (if found #x8180 #x8183))
        (u16 1) (u16 (if found 2 0)) (u16 0) (u16 0)
        (map nil #'u8 (subseq query 12 question-end))
        (when found
          ;; the CNAME: owner -> the question's name (offset 12); its target "www" + pointer to "djos.example"
          (u16 #xC00C) (u16 5) (u16 1) (u16 0) (u16 60) (u16 6)
          (let ((target (length out)))
            (u8 3) (map nil (lambda (c) (u8 (char-code c))) "www") (u16 (+ #xC000 12 5))
            ;; the A record, owner -> the CNAME's target
            (u16 (+ #xC000 target)) (u16 1) (u16 1) (u16 0) (u16 30) (u16 4)
            (u8 192) (u8 0) (u8 2) (u8 7)))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun host-resolves? (name)
  "Return true if the host resolver can look up NAME.  Treat lookup errors as unavailable
DNS so the guest test can distinguish external connectivity from its local DNS checks."
  (handler-case (progn (funcall (sock "GET-HOST-BY-NAME") name) t)
    (error () nil)))

(test udp-dhcp-dns
  "DHCP from QEMU's server configures the interface; a UDP datagram goes to an echo server on the
host and comes back; the resolver follows a CNAME (with compressed names) to an A record from a DNS
server on the host, and reports a name that does not exist; and, when the host itself can resolve
it, beta.quicklisp.org resolves through QEMU's DNS forwarder."
  (require :sb-bsd-sockets)
  (multiple-value-bind (echo echo-port) (udp-server-socket)
    (multiple-value-bind (dns dns-port) (udp-server-socket)
      (unwind-protect
           (let* ((real (host-resolves? "beta.quicklisp.org"))
                  (output
                    (boot-split
                     `((in-package "DJOS-CL-USER")
                       (djos-system::network-start)
                       (format t "~&STATUS ~S~%" (djos-system::network-status))
                       (let ((port (djos-system::udp-open)))
                         (djos-system::udp-send "10.0.2.2" ,echo-port
                                                (map '(vector (unsigned-byte 8)) #'char-code "hello, djos")
                                                :source-port port)
                         (multiple-value-bind (data source source-port) (djos-system::udp-receive port :timeout 5)
                           (format t "~&ECHO ~S ~A ~D~%" (and data (map 'string #'code-char data))
                                   (and source (djos-system::ip-address-string source)) source-port))
                         (djos-system::udp-close port))
                       (multiple-value-bind (address all)
                           (djos-system::resolve-host "test.djos.example" :server "10.0.2.2" :port ,dns-port)
                         (format t "~&DNS ~A ~D~%" (and address (djos-system::ip-address-string address)) (length all)))
                       (format t "~&NX ~S~%" (multiple-value-list
                                              (djos-system::resolve-host "missing.djos.example" :server "10.0.2.2"
                                                                                                :port ,dns-port)))
                       (format t "~&LITERAL ~A~%" (djos-system::ip-address-string (djos-system::resolve-host "10.0.2.3")))
                       ,@(when real
                           '((let ((address (djos-system::resolve-host "beta.quicklisp.org")))
                               (format t "~&REAL ~A~%" (if address (djos-system::ip-address-string address) "NONE"))))))
                     :timeout 300 :qemu-arguments *qemu-network-arguments*
                     :poll (lambda ()
                             (udp-serve echo (lambda (data) (concatenate '(vector (unsigned-byte 8)) (map 'vector #'char-code "echo: ") data)))
                             (udp-serve dns #'fake-dns-reply)))))
             (has output "address 10.0.2.15 (DHCP), netmask 255.255.255.0, gateway 10.0.2.2, DNS 10.0.2.3"
                         ":LEASE 86400")
             (has output (format nil "ECHO \"echo: hello, djos\" 10.0.2.2 ~D" echo-port))
             (has output "DNS 192.0.2.7 1" "NX (NIL :NOT-FOUND)" "LITERAL 10.0.2.3")
             (if real
                 (progn (is (search "REAL " output))
                        (is (not (search "REAL NONE" output)) "beta.quicklisp.org did not resolve on the target"))
                 (skip "the host cannot resolve beta.quicklisp.org"))
             (has output "DJOS: compiled code returned"))
        (funcall (sock "SOCKET-CLOSE") echo)
        (funcall (sock "SOCKET-CLOSE") dns)))))

;;; A TCP server on the host's 127.0.0.1 (the guest's 10.0.2.2), polled: each connection sends one
;;; line, a command, and the server answers and closes:
;;;   ECHO text      -> text and a newline
;;;   SEND n         -> n bytes, byte i being (7i + 3) mod 256
;;;   RECV n         -> reads n more bytes, then answers "GOT n s" (s: bytes not (13i + 5) mod 256)

(defstruct (tcp-peer (:conc-name tcp-peer/) (:predicate tcp-peer?))
  "One nonblocking connection to the host test server.  INPUT collects the command line;
MODE selects command parsing, payload verification or completion.  REMAINING, INDEX and BAD
track an upload, while OUTPUT and OFFSET retain a partial reply between QEMU polls."
  (socket nil :read-only t)
  (input (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0) :read-only t)
  (output nil) (offset 0) (mode :command) (remaining 0) (index 0) (bad 0))

(defun tcp-server-socket ()
  "A non-blocking listening socket on an ephemeral port of 127.0.0.1; the socket and its port."
  (let ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp)))
    (funcall (fdefinition (list 'setf (sock "SOCKOPT-REUSE-ADDRESS"))) t socket)
    (funcall (sock "SOCKET-BIND") socket #(127 0 0 1) 0)
    (funcall (sock "SOCKET-LISTEN") socket 8)
    (funcall (fdefinition (list 'setf (sock "NON-BLOCKING-MODE"))) t socket)
    (values socket (nth-value 1 (funcall (sock "SOCKET-NAME") socket)))))

(defun unused-tcp-port ()
  "Return the loopback port assigned to a temporary listening socket after closing it.
The port is a candidate for the closed-port probe, not a reservation."
  (multiple-value-bind (socket port) (tcp-server-socket)
    (funcall (sock "SOCKET-CLOSE") socket)
    port))

(defun tcp-peer-command (peer line)
  "Process PEER's command LINE without its newline.  Queue an echo or a patterned SEND
reply, switch to receive mode for the requested RECV byte count, or queue BAD for an
unknown command.  TCP-SERVE performs the actual writes."
  (let* ((space (position #\Space line))
         (verb (subseq line 0 space))
         (argument (if space (subseq line (1+ space)) "")))
    (cond ((string= verb "ECHO")
           (setf (tcp-peer/output peer) (map '(vector (unsigned-byte 8)) #'char-code (format nil "~A~%" argument))))
          ((string= verb "SEND")
           (let* ((n (parse-integer argument)) (v (make-array n :element-type '(unsigned-byte 8))))
             (dotimes (i n) (setf (aref v i) (mod (+ (* 7 i) 3) 256)))
             (setf (tcp-peer/output peer) v)))
          ((string= verb "RECV")
           (setf (tcp-peer/mode peer) :receive (tcp-peer/remaining peer) (parse-integer argument)))
          (t (setf (tcp-peer/output peer) (map '(vector (unsigned-byte 8)) #'char-code (format nil "BAD~%")))))))

(defun tcp-peer-take (peer bytes)
  "Consume BYTES in PEER's current state, even when a command and payload share a read.
Check each RECV byte against the expected pattern and queue the total and mismatch counts
when the advertised length has arrived."
  (map nil (lambda (b)
             (ecase (tcp-peer/mode peer)
               (:command
                (if (= b 10)
                    (progn (setf (tcp-peer/mode peer) :done)
                           (tcp-peer-command peer (map 'string #'code-char (tcp-peer/input peer))))
                    (vector-push-extend b (tcp-peer/input peer))))
               (:receive
                (unless (= b (mod (+ (* 13 (tcp-peer/index peer)) 5) 256)) (incf (tcp-peer/bad peer)))
                (incf (tcp-peer/index peer))
                (when (zerop (decf (tcp-peer/remaining peer)))
                  (setf (tcp-peer/mode peer) :done
                        (tcp-peer/output peer) (map '(vector (unsigned-byte 8)) #'char-code
                                                    (format nil "GOT ~D ~D~%" (tcp-peer/index peer) (tcp-peer/bad peer))))))
               (:done)))
       bytes))

(defun tcp-serve (listener peers)
  "Service LISTENER and PEERS for one nonblocking poll.  Accept pending connections,
drain available input and advance partial writes.  Close peers on EOF or after sending
their reply and return the list to pass to the next poll."
  (let next ()
    (let ((socket (handler-case (funcall (sock "SOCKET-ACCEPT") listener) (error () nil))))
      (when socket
        (funcall (fdefinition (list 'setf (sock "NON-BLOCKING-MODE"))) t socket)
        (push (make-tcp-peer :socket socket) peers)
        (next))))
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (remove-if
     (lambda (peer)
       (let ((socket (tcp-peer/socket peer)) (closed nil))
         ;; input
         (let next ()
           (multiple-value-bind (data length)
               (handler-case (funcall (sock "SOCKET-RECEIVE") socket buffer 65536) (error () nil))
             (cond ((and data length (< 0 length 65537)) (tcp-peer-take peer (subseq buffer 0 length)) (next))
                   ((and data (eql length 0)) (setq closed t)))))
         ;; output: as much as the socket takes; close once it is all sent
         (let ((output (tcp-peer/output peer)))
           (when output
             (let next ()
               (when (< (tcp-peer/offset peer) (length output))
                 (let* ((end (min (length output) (+ (tcp-peer/offset peer) 16384)))
                        (sent (handler-case (funcall (sock "SOCKET-SEND") socket
                                                     (subseq output (tcp-peer/offset peer) end) nil)
                                (error () nil))))
                   (when (and sent (< 0 sent 65537))
                     (setf (tcp-peer/offset peer) (+ (tcp-peer/offset peer) sent))
                     (next)))))
             (when (= (tcp-peer/offset peer) (length output)) (setq closed t))))
         (when closed (ignore-errors (funcall (sock "SOCKET-CLOSE") socket)))
         closed))
     peers)))

(test tcp-connections
  "TCP to a server on the host: a line echoed; 300000 bytes from the host (many windows, the peer's
FIN); 200000 bytes to the host, checked there; 5000 bytes through a binary TCP stream
(OPEN-TCP-STREAM); a connection to a closed port fails (QEMU's user
network on Windows drops that SYN instead of answering RST, so it times out); and, when the host
itself can resolve it, an HTTP/1.0 GET of beta.quicklisp.org/dist/quicklisp.txt."
  (require :sb-bsd-sockets)
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let ((peers '()) (closed-port (unused-tcp-port)) (real (host-resolves? "beta.quicklisp.org")))
      (unwind-protect
           (let ((output
                   (boot-split
                    `((in-package "DJOS-CL-USER")
                      (defun bytes-of (string) (map '(vector (unsigned-byte 8)) #'char-code string))
                      (defun read-all (connection)
                        "Everything up to the end of the stream, as a byte vector."
                        (let ((all (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
                              (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
                          (do ((n (djos-system::tcp-read connection buffer) (djos-system::tcp-read connection buffer)))
                              ((zerop n) all)
                            (dotimes (i n) (vector-push-extend (aref buffer i) all)))))
                      (djos-system::network-start)
                      (let ((c (djos-system::tcp-connect "10.0.2.2" ,port)))
                        (djos-system::tcp-write c (bytes-of (format nil "ECHO hello over tcp~%")))
                        (format t "~&TECHO ~S~%" (map 'string #'code-char (read-all c)))
                        (djos-system::tcp-close c)
                        (format t "~&TSTATE ~S~%" (multiple-value-list (djos-system::tcp-connection-state c))))
                      (let* ((c (djos-system::tcp-connect "10.0.2.2" ,port))
                             (start (get-internal-real-time)))
                        (djos-system::tcp-write c (bytes-of (format nil "SEND 300000~%")))
                        (let ((data (read-all c)))
                          (format t "~&TSEND ~D ~D ~D ms~%" (length data)
                                  (let ((bad 0))
                                    (dotimes (i (length data) bad)
                                      (when (/= (aref data i) (mod (+ (* 7 i) 3) 256)) (incf bad))))
                                  (- (get-internal-real-time) start)))
                        (djos-system::tcp-close c))
                      (let ((c (djos-system::tcp-connect "10.0.2.2" ,port))
                            (data (make-array 200000 :element-type '(unsigned-byte 8))))
                        (dotimes (i 200000) (setf (aref data i) (mod (+ (* 13 i) 5) 256)))
                        (djos-system::tcp-write c (bytes-of (format nil "RECV 200000~%")))
                        (djos-system::tcp-write c data)
                        (format t "~&TRECV ~S~%" (map 'string #'code-char (read-all c)))
                        (djos-system::tcp-close c))
                      (let ((s (djos-system::open-tcp-stream "10.0.2.2" ,port))
                            (buffer (make-array 5000 :element-type '(unsigned-byte 8))))
                        (write-sequence (bytes-of (format nil "SEND 5000~%")) s)
                        (finish-output s)
                        (format t "~&TSTREAM ~S ~D ~D ~S~%" (stream-element-type s) (read-sequence buffer s)
                                (let ((bad 0))
                                  (dotimes (i 5000 bad)
                                    (when (/= (aref buffer i) (mod (+ (* 7 i) 3) 256)) (incf bad))))
                                (read-byte s nil :eof))
                        (close s))
                      (format t "~&TREFUSED ~A~%"
                              (handler-case (progn (djos-system::tcp-connect "10.0.2.2" ,closed-port :timeout 5) "CONNECTED")
                                (error (e) (princ-to-string e))))
                      ,@(when real
                          '((let ((c (djos-system::tcp-connect "beta.quicklisp.org" 80)))
                              (djos-system::tcp-write c (bytes-of (format nil "GET /dist/quicklisp.txt HTTP/1.0~C~CHost: beta.quicklisp.org~C~C~C~C"
                                                                          #\Return #\Newline #\Return #\Newline #\Return #\Newline)))
                              (let ((text (map 'string #'code-char (read-all c))))
                                (format t "~&THTTP ~A~%" (subseq text 0 (or (position #\Return text) 0)))
                                (format t "~&TBODY ~A~%" (if (search "name: quicklisp" text) "QUICKLISP" "OTHER")))
                              (djos-system::tcp-close c)))))
                    :timeout 600 :qemu-arguments *qemu-network-arguments*
                    :poll (lambda () (setq peers (tcp-serve listener peers))))))
             (has output (format nil "TECHO \"hello over tcp~%\""))
             (has output "TSTATE (:CLOSED NIL)" "TSEND 300000 0 ")
             (has output (format nil "TRECV \"GOT 200000 0~%\""))
             (has output "TSTREAM (UNSIGNED-BYTE 8) 5000 0 :EOF" "TREFUSED TCP connection to 10.0.2.2:")
             (if real
                 (progn (has output "THTTP HTTP/1.1 200 OK") (has output "TBODY QUICKLISP"))
                 (skip "the host cannot resolve beta.quicklisp.org"))
             (has output "DJOS: compiled code returned")
             (let ((p (search "TSEND " output)))
               (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p))))))
        (dolist (peer peers) (ignore-errors (funcall (sock "SOCKET-CLOSE") (tcp-peer/socket peer))))
        (funcall (sock "SOCKET-CLOSE") listener)))))

(defparameter *connection-reset-forms*
  '((defun reset-connection (tcb)
      "Have TCB's peer reset it: a RST segment with the next sequence number arrives."
      (let ((segment (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0))
            (remote (djos-system::tcb/remote tcb)) (local (djos-system::tcb/local tcb)))
        (djos-system::put-be16 segment 0 (djos-system::tcb/remote-port tcb))
        (djos-system::put-be16 segment 2 (djos-system::tcb/local-port tcb))
        (djos-system::put-be32 segment 4 (djos-system::tcb/rcv-nxt tcb))
        (djos-system::put-be16 segment 12 (logior (ash 5 12) djos-system::+tcp-rst+))
        (djos-system::put-be16 segment 16 (djos-system::pseudo-checksum remote local djos-system::+ip-tcp+ segment))
        (djos-system::call-with-net djos-system::*interface*
          (lambda () (djos-system::%tcp-receive djos-system::*interface* remote local segment)))))
    (defun locks-held (tcb)
      "Whether the running thread holds TCB's lock, and the interface's."
      (list (djos-system::holding-mutex? (djos-system::tcb/lock tcb))
            (djos-system::holding-mutex? (djos-system::network-interface/lock djos-system::*interface*))))
    (defun text-octets (text)
      "TEXT, ASCII, and a newline as bytes."
      (concatenate '(vector (unsigned-byte 8)) (map 'vector #'char-code text) '(10)))
    (defun ask (stream text)
      "Send the line TEXT on STREAM and return the line that comes back."
      (write-sequence (text-octets text) stream)
      (finish-output stream)
      (let next ((characters '()))
        (let ((byte (read-byte stream nil)))
          (if (or (null byte) (= byte 10))
              (coerce (nreverse characters) 'string)
              (next (cons (code-char byte) characters))))))
    (defun ask-again (stream tcb text connect)
      "ASK as an HTTP client with a pool of connections does: on an error of the kept STREAM, over TCB, close it in
the error's handler, open another with CONNECT and ask that.  Return the answer and the stream it came from."
      (let ((reusing t))
        (block nil
          (tagbody
           retry
             (handler-bind ((error (lambda (e)
                                     (when reusing
                                       (format t "~&BROKEN ~A LOCKS ~S~%" e (locks-held tcb))
                                       (format t "~&WRITE ~A~%"
                                               (handler-case (djos-system::tcp-write tcb #(65)) (error (e) (princ-to-string e))))
                                       (format t "~&ABORT ~S~%"
                                               (handler-case (list (close stream :abort t) (open-stream-p stream))
                                                 (error (e) (princ-to-string e))))
                                       (setq reusing nil stream (funcall connect))
                                       (go retry)))))
               (return (values (ask stream text) stream))))))))
  "Guest functions for the tests of connections the peer has reset: the reset itself, and a client that recovers in
the error's handler, as Dexador does.")

(test tcp-reset-while-kept
  "D210: a connection kept for reuse has been reset by its peer.  The error reaches a handler with neither the
connection's lock nor the interface's held, whether a write, a read, a write that waits for the peer's window or a
connect signals it; so the handler can use the connection, close it and open another, which answers.  CLOSE with
:ABORT sends only its FIN, not what is buffered, which CLOSE without it does."
  (require :sb-bsd-sockets)
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let ((peers '()) (closed-port (unused-tcp-port)))
      (unwind-protect
           (let ((output
                   (boot-split
                    `((in-package "DJOS-CL-USER")
                      ,@*connection-reset-forms*
                      (djos-system::network-start)
                      (flet ((connect () (djos-system::open-tcp-stream "10.0.2.2" ,port))
                             (tcb (stream) (djos-system::tcp-stream/connection stream)))
                        (let ((stream (connect)))
                          (reset-connection (tcb stream))
                          (multiple-value-bind (answer stream) (ask-again stream (tcb stream) "ECHO answered" #'connect)
                            (format t "~&ANSWER ~S~%" answer)
                            (close stream)))
                        (let ((c (tcb (connect))))
                          (reset-connection c)
                          (format t "~&READ ~S~%"
                                  (block nil
                                    (handler-bind ((error (lambda (e) (return (list (princ-to-string e) (locks-held c))))))
                                      (djos-system::tcp-read c (make-array 1 :element-type '(unsigned-byte 8)))))))
                        (let ((c (tcb (connect))))
                          (setf (djos-system::tcb/snd-wnd c) 0)
                          (djos-system::make-thread (lambda () (sleep 1/5) (reset-connection c)))
                          (format t "~&WINDOW ~S~%"
                                  (block nil
                                    (handler-bind ((error (lambda (e) (return (list (princ-to-string e) (locks-held c))))))
                                      (djos-system::tcp-write c #(1 2 3) :timeout 10)))))
                        (format t "~&CONNECT ~S~%"
                                (block nil
                                  (handler-bind ((error (lambda (e)
                                                          (return (list (not (null (search "TCP connection to 10.0.2.2" (princ-to-string e))))
                                                                        (djos-system::holding-mutex?
                                                                         (djos-system::network-interface/lock djos-system::*interface*)))))))
                                    (djos-system::tcp-connect "10.0.2.2" ,closed-port :timeout 1))))
                        (dolist (abort '(nil t))
                          (let* ((stream (connect)) (c (tcb stream)) (before (djos-system::tcb/snd-nxt c)))
                            (write-sequence (text-octets "ECHO kept back") stream)
                            (close stream :abort abort)
                            (format t "~&CLOSE ~S SENT ~D~%" abort (logand (- (djos-system::tcb/snd-nxt c) before) #xFFFFFFFF))))))
                    :timeout 60 :qemu-arguments (append '("-smp" "2") *qemu-network-arguments*)
                    :poll (lambda () (setq peers (tcp-serve listener peers))))))
             (check-guest-lines output
                                (format nil "BROKEN TCP connection to 10.0.2.2:~D reset by the peer. LOCKS (NIL NIL)" port)
                                (format nil "WRITE TCP connection to 10.0.2.2:~D reset by the peer." port)
                                "ABORT (T NIL)" "ANSWER \"answered\""
                                (format nil "READ (\"TCP connection to 10.0.2.2:~D reset by the peer.\" (NIL NIL))" port)
                                (format nil "WINDOW (\"TCP connection to 10.0.2.2:~D reset by the peer.\" (NIL NIL))" port)
                                "CONNECT (T NIL)"
                                ;; the line and the FIN; the FIN alone
                                "CLOSE NIL SENT 16" "CLOSE T SENT 1"))
        (dolist (peer peers) (ignore-errors (funcall (sock "SOCKET-CLOSE") (tcp-peer/socket peer))))
        (funcall (sock "SOCKET-CLOSE") listener)))))

(test tcp-timeouts
  "USOCKET:TIMEOUT-ERROR, by which Dexador tells a slow server from a connection to open again, is what a read, a write
and a connect signal when the peer keeps them waiting, and not what a reset connection signals."
  (require :sb-bsd-sockets)
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let ((peers '()) (closed-port (unused-tcp-port)))
      (unwind-protect
           (let ((output
                   (boot-split
                    `((in-package "DJOS-CL-USER")
                      ,@*connection-reset-forms*
                      (load (make-string-input-stream ,(uiop:read-file-string (djos-build-file "ql-overrides/usocket/usocket.lisp"))))
                      (djos-system::network-start)
                      (flet ((connect (port)
                               (funcall (find-symbol "SOCKET-CONNECT" "USOCKET") "10.0.2.2" port :timeout 1))
                             (report (name function)
                               (format t "~&~A ~S~%" name
                                       (handler-case (progn (funcall function) :nothing)
                                         (error (e) (list (typep e (find-symbol "TIMEOUT-ERROR" "USOCKET")) (princ-to-string e)))))))
                        (let ((stream (connect ,port)))
                          (funcall (fdefinition (list 'setf (find-symbol "SOCKET-OPTION" "USOCKET"))) 1 stream :receive-timeout)
                          (report "SLOW-READ" (lambda () (read-byte stream)))
                          (reset-connection (djos-system::tcp-stream/connection stream))
                          (report "RESET-READ" (lambda () (read-byte stream))))
                        (let ((c (djos-system::tcp-stream/connection (connect ,port))))
                          (setf (djos-system::tcb/snd-wnd c) 0)
                          (report "SLOW-WRITE" (lambda () (djos-system::tcp-write c #(1 2 3) :timeout 0))))
                        ;; QEMU's user network on Windows drops this SYN; elsewhere the connection is refused
                        (report "CONNECT" (lambda () (connect ,closed-port)))))
                    :timeout 60 :qemu-arguments *qemu-network-arguments*
                    :poll (lambda () (setq peers (tcp-serve listener peers))))))
             (check-guest-lines output
                                (format nil "SLOW-READ (T \"TCP connection to 10.0.2.2:~D: nothing received in 1 seconds.\")" port)
                                (format nil "RESET-READ (NIL \"TCP connection to 10.0.2.2:~D reset by the peer.\")" port)
                                (format nil "SLOW-WRITE (T \"TCP connection to 10.0.2.2:~D: the peer's window stayed closed.\")" port))
             (is (or (search (format nil "CONNECT (T \"TCP connection to 10.0.2.2:~D timed out.\")" closed-port) output)
                     (search (format nil "CONNECT (NIL \"TCP connection to 10.0.2.2:~D refused.\")" closed-port) output))
                 "~A" (text-tail output)))
        (dolist (peer peers) (ignore-errors (funcall (sock "SOCKET-CLOSE") (tcp-peer/socket peer))))
        (funcall (sock "SOCKET-CLOSE") listener)))))

(test tcp-background-timers
  "A silent fake NIC never ACKs. No NET-WAIT runs and another connection stays locked."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (let* ((nic (djos-system::make-nic "silent" 1 nil nil 0))
                    (net (djos-system::make-interface nic 1 1 #xffffffff 0 0))
                    (c (djos-system::make-tcb net 1234 2 80))
                    (busy (djos-system::make-tcb net 1235 2 80))
                    (sent 0))
               (setq djos-system::*interface* net)
               (setf (djos-system::nic/receive-fn nic) (lambda (n) (declare (ignore n)) nil)
                     (djos-system::nic/send-fn nic) (lambda (n frame) (declare (ignore n frame)) (incf sent))
                     (gethash 2 (djos-system::network-interface/arp net)) 2
                     (djos-system::tcb/local c) 1 (djos-system::tcb/state c) :established
                     (djos-system::tcb/snd-wnd c) 4096 (djos-system::tcb/rto c) 50)
               (djos-system::call-with-net net
                 (lambda () (djos-system::%tcp-register c) (djos-system::%tcp-register busy)))
               (djos-system::tcp-write c #(42))
               (djos-system::call-with-mutex (djos-system::tcb/lock busy) (lambda () (sleep 1/2)))
               (djos-system::call-with-net net
                 (lambda ()
                   (format t "~&TIMER-RETRY ~S~%" (> sent 1))
                   (djos-system::call-with-tcp busy (lambda () (djos-system::%tcp-end busy nil)))))
               (djos-system::tcp-abort c)
               (sleep 1/5)
               (format t "~&TIMER-IDLE ~S~%" (null (djos-system::network-interface/timer net)))))
           :qemu-arguments '("-smp" "2"))))
    (has output "TIMER-RETRY T" "TIMER-IDLE T")))

(defparameter *lossy-link-forms*
  '((defvar *link* '() "What is on its way: (due segment source destination) each.")
    (defvar *link-lock* (djos-system::make-mutex :name "link"))
    (defvar *delay* 0 "Milliseconds each way.")
    (defvar *loss* 0 "Of a hundred segments, how many are lost.")
    (defvar *late* 0 "Of a hundred segments, how many take 15 ms more, and are overtaken.")
    (defvar *drop-opening* nil "Whether to lose the next acknowledgment that opens a closed window.")
    (defvar *closed* nil "Whether a closed window was announced.")
    (defvar *lost* 0)
    (defvar *seed* 12345)
    (defvar *net* (djos-system::make-interface (djos-system::make-nic "link" 1 nil nil 0) 1 #x0A090909 #xffffff00 0 0))
    (defun percent? (n)
      (setq *seed* (mod (+ (* *seed* 1103515245) 12345) 2147483648))
      (< (mod (ash *seed* -12) 100) n))
    (defun lost? (segment)
      (let ((window (djos-system::be16 segment 14)))
        (cond ((and *drop-opening* *closed* (plusp window) (= (length segment) 20)) (setq *drop-opening* nil) t)
              (t (when (and *drop-opening* (zerop window)) (setq *closed* t))
                 (percent? *loss*)))))
    (defun link-send (interface destination protocol segment)
      "In place of %IP-SEND: the segment comes back to this machine later, or never."
      (declare (ignore protocol))
      (djos-system::call-with-mutex *link-lock*
        (lambda ()
          (if (lost? segment)
              (incf *lost*)
              (push (list (+ (get-internal-real-time) *delay* (if (percent? *late*) 15 0)) segment
                          (djos-system::network-interface/address interface) destination)
                    *link*))))
      t)
    (defun link-deliver ()
      "Deliver what is due, oldest first, for ever."
      (let ((due (djos-system::call-with-mutex *link-lock*
                   (lambda ()
                     (let* ((now (get-internal-real-time)) (due (remove-if (lambda (e) (> (first e) now)) *link*)))
                       (setq *link* (remove-if (lambda (e) (<= (first e) now)) *link*))
                       (stable-sort (reverse due) #'< :key #'first))))))
        (dolist (entry due)
          (destructuring-bind (time segment source destination) entry
            (declare (ignore time))
            (djos-system::call-with-net *net*
              (lambda () (djos-system::%tcp-receive *net* source destination segment)))))
        (if due (djos-system::thread-yield) (sleep 1/1000))
        (link-deliver)))
    (defun transfer (bytes &optional (pause 0))
      "Connect to ourselves and send BYTES, which the other end begins to read after PAUSE seconds: the errors in what
arrived, the milliseconds, and the largest window the sender saw."
      (let* ((listener (djos-system::tcp-listen 7)) (data (make-array bytes :element-type '(unsigned-byte 8)))
             (start (get-internal-real-time))
             (reader (djos-system::make-thread
                      (lambda ()
                        (let ((c (djos-system::tcp-accept listener :timeout 60)) (buffer (make-array 8192 :element-type '(unsigned-byte 8))))
                          (sleep pause)
                          (let next ((at 0) (bad 0))
                            (let ((n (djos-system::tcp-read c buffer :timeout 60)))
                              (cond ((plusp n)
                                     (dotimes (i n) (unless (= (aref buffer i) (mod (floor (+ at i) 7) 251)) (incf bad)))
                                     (next (+ at n) bad))
                                    (t (djos-system::tcp-close c :timeout 20)
                                       (+ bad (abs (- bytes at)))))))))))
             (window 0))
        (dotimes (i bytes) (setf (aref data i) (mod (floor i 7) 251)))
        (let ((c (djos-system::tcp-connect "10.9.9.9" 7 :timeout 60)))
          (do ((at 0 (+ at 20000))) ((>= at bytes))
            (djos-system::tcp-write c data :start at :end (min bytes (+ at 20000)) :timeout 60)
            (setq window (max window (djos-system::tcb/snd-wnd c))))
          (djos-system::tcp-finish c)
          (let ((bad (djos-system::join-thread reader)))
            (djos-system::tcp-close c :timeout 20)
            (djos-system::tcp-unlisten listener)
            (list bad (- (get-internal-real-time) start) window)))))
    (defun link-report (tag bytes &rest options)
      (setq *lost* 0)
      (format t "~&LINK ~A ~S LOST ~D~%" tag
              (handler-case (apply #'transfer bytes options) (error (e) (princ-to-string e))) *lost*))
    (setf (djos-system::nic/receive-fn (djos-system::network-interface/nic *net*)) (lambda (n) (declare (ignore n)) nil))
    (setf (fdefinition 'djos-system::%ip-send) #'link-send)
    (setq djos-system::*interface* *net*)
    (djos-system::make-thread #'link-deliver :name "link"))
  "Guest forms that replace the network by a link of a delay and a loss of our choosing, back to the machine itself,
whose both ends are DJOS's TCP.")

(test tcp-over-a-lossy-link
  "D219: DJOS's TCP with itself over a simulated link of 20 ms each way.  All arrives whole when a segment in fifty is
lost, when a tenth are overtaken, when one in ten is lost from many short connections, and when the acknowledgment
that opens a closed window is lost; and losses cost round trips, not seconds."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   ,@*lossy-link-forms*
                   (setq *delay* 20)
                   (link-report "CLEAN" 600000)
                   (setq *loss* 2)
                   (link-report "LOSS" 600000)
                   (setq *loss* 0 *late* 10)
                   (link-report "LATE" 600000)
                   (setq *late* 0 *delay* 2 *drop-opening* t)
                   (link-report "OPENING" 600000 1)
                   (setq *loss* 10)
                   (dotimes (i 6) (link-report "SHORT" 3000)))
                 :memory 1024 :timeout 240 :qemu-arguments '("-smp" "2")))
        (at 0))
    (flet ((next-report (tag)
             "The next report's list (errors milliseconds window), which must be for TAG, and the segments lost."
             (let* ((marker (format nil "LINK ~A " tag)) (p (search marker output :start2 at)))
               (is (not (null p)) "no ~A in ~A" tag (text-tail output 2000))
               (if (null p)
                   (values '(nil 0 0) 0)
                   (let ((line (subseq output p (position #\Newline output :start p))))
                     (setq at (+ p 5))
                     (format t "~&; ~A~%" line)
                     (multiple-value-bind (report end) (read-from-string line t nil :start (length marker))
                       (values (if (consp report) report (list report 0 0))
                               (parse-integer line :start (+ (search "LOST" line :start2 (1- end)) 5) :junk-allowed t))))))))
      (destructuring-bind (bad clean window) (next-report "CLEAN")
        (is (eql 0 bad))
        (is (> window 65535) "the window was not scaled: ~D" window)
        (multiple-value-bind (report lost) (next-report "LOSS")
          (is (eql 0 (first report)) "~S" report)
          (is (plusp lost))
          ;; far less than the second a segment cost when only a timeout repaired a loss
          (is (< (second report) (+ clean (* 250 lost))) "~D ms, ~D ms without loss, ~D lost" (second report) clean lost)))
      (is (eql 0 (first (next-report "LATE"))))
      (multiple-value-bind (report lost) (next-report "OPENING")
        (is (eql 0 (first report)) "~S" report)
        (is (eql 1 lost)))
      (dotimes (i 6) (is (eql 0 (first (next-report "SHORT"))))))))

(test network-threads
  "D104: four guest threads (on two CPUs) accept from one listener and serve twelve host connections
made at once, each uploading 50000 bytes to its FIN and getting the count back, while a fifth
thread pings the gateway: the interface's lock keeps the stack whole."
  (require :sb-bsd-sockets)
  (let* ((port (unused-tcp-port))
         (clients
           (mapcar (lambda (k)
                     (sb-thread:make-thread
                      (lambda ()
                        (let ((deadline (+ (get-internal-real-time) (* 300 internal-time-units-per-second))))
                          (let next ()
                            (let ((a (host-tcp-exchange port (pattern-octets 50000 13 5) :half-close t)))
                              (cond ((and (vectorp a) (plusp (length a))) (octets-string a))
                                    (t (sleep (+ 0.5 (* 0.05 k)))
                                       (if (> (get-internal-real-time) deadline) nil (next))))))))
                      :name (format nil "network-threads client ~D" k)))
                   (integer-range 0 12)))
         (output
           (boot-split
            '((in-package "DJOS-CL-USER")
              (defvar *active* 0)
              (defvar *most* 0)
              (defvar *count-lock* (djos-system::make-mutex))
              (defun count-active (delta)
                (djos-system::call-with-mutex *count-lock*
                  (lambda () (setq *active* (+ *active* delta) *most* (max *most* *active*)))))
              (defun serve-uploads (l n)
                (let ((buffer (make-array 8192 :element-type '(unsigned-byte 8))) (served 0))
                  (dotimes (k n served)
                    (let ((c (djos-system::tcp-accept l :timeout 300)) (total 0) (bad 0))
                      (when c
                        (count-active 1)
                        (do ((m (djos-system::tcp-read c buffer) (djos-system::tcp-read c buffer))) ((zerop m))
                          (dotimes (i m) (unless (= (aref buffer i) (mod (+ (* 13 (+ total i)) 5) 256)) (incf bad)))
                          (incf total m))
                        (djos-system::tcp-write c (map '(vector (unsigned-byte 8)) #'char-code
                                                       (format nil "GOT ~D ~D~%" total bad)))
                        (djos-system::tcp-close c)
                        (count-active -1)
                        (incf served))))))
              (djos-system::network-start)
              (let* ((l (djos-system::tcp-listen 7000 :backlog 16))
                     (pinger (djos-system::make-thread
                              (lambda () (let ((*standard-output* (make-broadcast-stream)))
                                           (djos-system::ping "10.0.2.2" :count 8 :timeout 2)))))
                     (workers (list (djos-system::make-thread (lambda () (serve-uploads l 3)))
                                    (djos-system::make-thread (lambda () (serve-uploads l 3)))
                                    (djos-system::make-thread (lambda () (serve-uploads l 3)))
                                    (djos-system::make-thread (lambda () (serve-uploads l 3))))))
                (format t "~&NWORKERS ~S~%" (mapcar (lambda (w) (djos-system::join-thread w :default :failed)) workers))
                (format t "~&NPINGS ~S~%" (djos-system::join-thread pinger :default :failed))
                (format t "~&NMOST ~D~%" *most*)
                (djos-system::tcp-unlisten l)))
            :timeout 600
            :qemu-arguments (list "-smp" "2"
                                  "-netdev" (format nil "user,id=net0,hostfwd=tcp:127.0.0.1:~D-:7000" port)
                                  "-device" "virtio-net-pci,netdev=net0,disable-legacy=on")))
         (answers (mapcar (lambda (c) (sb-thread:join-thread c :default :timeout)) clients)))
    (has output "NWORKERS (3 3 3 3)")
    (let ((pings (output-number "NPINGS" output)) (most (output-number "NMOST" output)))
      (is (and pings (>= pings 6)) "~A of 8 pings answered" pings)
      (is (and most (>= most 2)) "at most ~A connections were served at once" most)
      (format t "~&; network-threads: ~A pings, ~A connections at once~%" pings most))
    (is (every (lambda (a) (equal a (format nil "GOT 50000 0~%"))) answers) "answers: ~S" answers)))
