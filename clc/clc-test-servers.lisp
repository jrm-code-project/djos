;;; -*- mode: lisp; -*-
;;; Servers on the target (split from clc-test.lisp): TCP's server side, HTTP, and the same over an e1000.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- server-side TCP (M9): the guest listens, a host thread connects through QEMU's port forwarding

(defun host-tcp-exchange (port send &key half-close (timeout 60))
  "Connects to PORT on 127.0.0.1, sends the bytes SEND (then shuts its side down when HALF-CLOSE),
and reads until the peer closes or TIMEOUT seconds pass; the bytes received, or :ERROR."
  (handler-case
      (let ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp))
            (all (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
            (buffer (make-array 65536 :element-type '(unsigned-byte 8)))
            (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
        (unwind-protect
             (progn
               (funcall (sock "SOCKET-CONNECT") socket #(127 0 0 1) port)
               (let next ((offset 0))
                 (when (< offset (length send))
                   (next (+ offset (funcall (sock "SOCKET-SEND") socket
                                            (subseq send offset (min (length send) (+ offset 16384))) nil)))))
               (when half-close (funcall (sock "SOCKET-SHUTDOWN") socket :direction :output))
               (funcall (fdefinition (list 'setf (sock "NON-BLOCKING-MODE"))) t socket)
               (do () ((> (get-internal-real-time) deadline) all)
                 (multiple-value-bind (data length) (funcall (sock "SOCKET-RECEIVE") socket buffer 65536)
                   (cond ((and data length (< 0 length 65537))
                          (dotimes (i length) (vector-push-extend (aref buffer i) all)))
                         ((and data (eql length 0)) (return all))
                         (t (sleep 0.02))))))
          (ignore-errors (funcall (sock "SOCKET-CLOSE") socket))))
    (error () :error)))

(defun octets-string (octets)
  "Map each byte of a TCP reply to the character with that code.  For a non-vector
diagnostic returned instead of bytes, use its PRINC representation."
  (if (vectorp octets) (map 'string #'code-char octets) (princ-to-string octets)))

(defun pattern-octets (n multiplier addend)
  "Return N bytes with byte I equal to MULTIPLIER times I plus ADDEND modulo 256.
The host and guest generate this pattern independently to check large transfers."
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (mod (+ (* multiplier i) addend) 256)))))

(defun tcp-server-client (port)
  "Drive TCP-SERVER through the forwarded host PORT, retrying the initial echo until the
guest listens or the deadline expires.  Return a plist of replies for checking transfers,
half-close handling and concurrent connections."
  (let ((results '()))
    ;; 1: a line echoed; tried again while the guest does not listen yet (its RST closes the connection)
    (let ((deadline (+ (get-internal-real-time) (* 300 internal-time-units-per-second))))
      (do ((answer (host-tcp-exchange port (text-octets (format nil "hello~%")))
                   (host-tcp-exchange port (text-octets (format nil "hello~%")))))
          ((or (and (vectorp answer) (plusp (length answer))) (> (get-internal-real-time) deadline))
           (push (octets-string answer) results) (push :echo results))
        (sleep 0.5)))
    ;; 2: 300000 bytes to the guest, then the host's FIN
    (push (octets-string (host-tcp-exchange port (pattern-octets 300000 13 5) :half-close t)) results)
    (push :upload results)
    ;; 3: 300000 bytes from the guest
    (let ((data (host-tcp-exchange port #())))
      (push (if (vectorp data) (list (length data) (count nil (map 'list #'= data (pattern-octets (length data) 7 3)))) data)
            results)
      (push :download results))
    ;; 4: three connections waiting in the listener's queue at once
    (let ((threads (mapcar (lambda (name)
                             (sb-thread:make-thread
                              (lambda () (octets-string (host-tcp-exchange port (text-octets (format nil "~A~%" name)))))))
                           '("one" "two" "three"))))
      (push (mapcar #'sb-thread:join-thread threads) results)
      (push :queued results))
    ;; 5: after TCP-UNLISTEN the port refuses
    (push (let ((answer (host-tcp-exchange port (text-octets (format nil "late~%")) :timeout 20)))
            (if (or (eq answer :error) (zerop (length answer))) :refused (octets-string answer)))
          results)
    (push :refused results)
    results))                           ; pushed value then key: a plist

(test tcp-server
  "The guest listens on port 7000, which QEMU forwards from a host port, and a host thread connects:
a line echoed (the peer's address and port, a second listen on the port refused); 300000 bytes to
the guest ending with the host's FIN; 300000 bytes from it; three connections queued before the
guest accepts any; after TCP-UNLISTEN, a connection refused."
  (require :sb-bsd-sockets)
  (let* ((port (unused-tcp-port))
         (client (sb-thread:make-thread (lambda () (tcp-server-client port)) :name "tcp-server client"))
         (output
           (boot-split
            '((in-package "DJOS-CL-USER")
              (defun bytes-of (string) (map '(vector (unsigned-byte 8)) #'char-code string))
              (defun read-line-bytes (s)
                (let ((chars '()))
                  (do ((b (read-byte s nil nil) (read-byte s nil nil)))
                      ((or (null b) (= b 10)) (coerce (nreverse chars) 'string))
                    (push (code-char b) chars))))
              (djos-system::network-start)
              (let ((l (djos-system::tcp-listen 7000)))
                (format t "~&SLISTEN ~D~%" (djos-system::tcp-listener-port l))
                (format t "~&SAGAIN ~A~%" (handler-case (progn (djos-system::tcp-listen 7000) "LISTENING")
                                            (error () "REFUSED")))
                ;; 1: echo
                (let* ((c (djos-system::tcp-accept l :timeout 300))
                       (s (djos-system::tcp-connection-stream c)))
                  (format t "~&SPEER ~A~%" (djos-system::tcp-connection-peer c))
                  (let ((line (read-line-bytes s)))
                    (write-sequence (bytes-of (format nil "hello from djos: ~A~%" line)) s)
                    (close s))
                  (format t "~&SSTATE ~S~%" (multiple-value-list (djos-system::tcp-connection-state c))))
                ;; 2: upload, to the host's FIN
                (let ((c (djos-system::tcp-accept l :timeout 120))
                      (buffer (make-array 65536 :element-type '(unsigned-byte 8))) (n 0) (bad 0))
                  (do ((k (djos-system::tcp-read c buffer) (djos-system::tcp-read c buffer))) ((zerop k))
                    (dotimes (i k) (unless (= (aref buffer i) (mod (+ (* 13 (+ n i)) 5) 256)) (incf bad)))
                    (incf n k))
                  (format t "~&SUPLOAD ~D ~D~%" n bad)
                  (djos-system::tcp-write c (bytes-of (format nil "GOT ~D ~D~%" n bad)))
                  (djos-system::tcp-close c))
                ;; 3: download
                (let ((c (djos-system::tcp-accept l :timeout 120))
                      (data (make-array 300000 :element-type '(unsigned-byte 8))))
                  (dotimes (i 300000) (setf (aref data i) (mod (+ (* 7 i) 3) 256)))
                  (djos-system::tcp-write c data)
                  (djos-system::tcp-close c :timeout 30)
                  (format t "~&SDOWNLOAD ~S~%" (multiple-value-list (djos-system::tcp-connection-state c))))
                ;; 4: three queued before any is accepted
                (djos-system::net-wait (lambda () (>= (length (djos-system::tcp-listener-state/queue l)) 3)) 120000)
                (format t "~&SQUEUED ~D~%" (length (djos-system::tcp-listener-state/queue l)))
                (let ((cs (list (djos-system::tcp-accept l :timeout 10) (djos-system::tcp-accept l :timeout 10)
                                (djos-system::tcp-accept l :timeout 10))))
                  (djos-system::tcp-unlisten l)
                  (format t "~&SACCEPT-CLOSED ~A~%" (handler-case (progn (djos-system::tcp-accept l :timeout 1) "ACCEPTED")
                                                      (error () "REFUSED")))
                  (dolist (c cs)
                    (let* ((s (djos-system::tcp-connection-stream c)) (line (read-line-bytes s)))
                      (write-sequence (bytes-of (format nil "ACK ~A~%" line)) s)
                      (close s))))
                ;; 5: the host's late connection is refused while the network runs
                (djos-system::net-wait (lambda () nil) 15000)
                (format t "~&SDONE~%")))
            :timeout 600
            :qemu-arguments (list "-netdev" (format nil "user,id=net0,hostfwd=tcp:127.0.0.1:~D-:7000" port)
                                  "-device" "virtio-net-pci,netdev=net0,disable-legacy=on")))
         (host (sb-thread:join-thread client :default :timeout)))
    (flet ((has (s)
             "Check for S in the guest TCP server's log, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "SLISTEN 7000")
      (has "SAGAIN REFUSED")
      (has "SPEER 10.0.2.2")
      (has "SSTATE (:CLOSED NIL)")
      (has "SUPLOAD 300000 0")
      (has "SDOWNLOAD (:CLOSED NIL)")
      (has "SQUEUED 3")
      (has "SACCEPT-CLOSED REFUSED")
      (has "SDONE"))
    (is (listp host) "the host's client: ~S" host)
    (when (listp host)
      (is (equal (getf host :echo) (format nil "hello from djos: hello~%")) "echo: ~S" (getf host :echo))
      (is (equal (getf host :upload) (format nil "GOT 300000 0~%")) "upload: ~S" (getf host :upload))
      (is (equal (getf host :download) '(300000 0)) "download: ~S" (getf host :download))
      (is (equal (getf host :queued) (mapcar (lambda (n) (format nil "ACK ~A~%" n)) '("one" "two" "three")))
          "queued: ~S" (getf host :queued))
      (is (eq (getf host :refused) :refused) "after unlisten: ~S" (getf host :refused)))))

(defun parse-http-response (octets)
  "The status, the headers (an alist of lower-case names) and the body of the response OCTETS, or
NIL when they hold no complete head."
  (when (vectorp octets)
    (let ((end (search #(13 10 13 10) octets)))
      (when end
        (let* ((lines (uiop:split-string (map 'string #'code-char (subseq octets 0 end)) :separator '(#\Newline)))
               (lines (mapcar (lambda (l) (string-right-trim '(#\Return) l)) lines))
               (status (parse-integer (second (uiop:split-string (first lines) :separator " ")) :junk-allowed t)))
          (list status
                (mapcar (lambda (l) (let ((c (position #\: l)))
                                      (cons (string-downcase (subseq l 0 c)) (string-trim " " (subseq l (1+ c))))))
                        (rest lines))
                (subseq octets (+ end 4))))))))

(defun trickling-request (port)
  "Send a request to PORT one byte every half second, never finishing its head: the bytes the server answers, and
the seconds until it did, or NIL after 40 seconds."
  (let ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp))
        (buffer (make-array 4096 :element-type '(unsigned-byte 8)))
        (start (get-internal-real-time)))
    (flet ((seconds () (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
      (unwind-protect
           (progn
             (funcall (sock "SOCKET-CONNECT") socket #(127 0 0 1) port)
             (funcall (sock "SOCKET-SEND") socket (map '(vector (unsigned-byte 8)) #'char-code "GET /slow HTTP/1.1") nil)
             (funcall (fdefinition (list 'setf (sock "NON-BLOCKING-MODE"))) t socket)
             (let next ()
               (multiple-value-bind (data length) (funcall (sock "SOCKET-RECEIVE") socket buffer 4096)
                 (cond ((and data length (< 0 length 4097)) (values (subseq buffer 0 length) (seconds)))
                       ((or (and data (eql length 0)) (> (seconds) 40)) nil)
                       (t (sleep 0.5)
                          (ignore-errors (funcall (sock "SOCKET-SEND") socket (make-array 1 :element-type '(unsigned-byte 8) :initial-element 120) nil))
                          (next))))))
        (ignore-errors (funcall (sock "SOCKET-CLOSE") socket))))))

(defun http-server-client (port)
  "The host's side of HTTP-SERVER: an alist from each request's name to its parsed response."
  (let ((results '()))
    (flet ((request (name text &optional (body #()))
             "Send TEXT and binary BODY over a fresh connection and save the parsed reply under NAME."
             (push (cons name (parse-http-response
                               (host-tcp-exchange port (concatenate '(vector (unsigned-byte 8)) (text-octets text) body))))
                   results)))
      ;; the first, again while the guest does not listen yet
      (let ((deadline (+ (get-internal-real-time) (* 300 internal-time-units-per-second))))
        (do ((answer nil)) ((or answer (> (get-internal-real-time) deadline)) (push (cons :root answer) results))
          ;; the guest listens as soon as its network is up: an attempt made sooner waits for it
          (setq answer (parse-http-response
                        (host-tcp-exchange port (text-octets (format nil "GET / HTTP/1.1~C~CHost: djos~C~C~C~C"
                                                                       #\Return #\Newline #\Return #\Newline #\Return #\Newline)))))
          (unless answer (sleep 0.5))))
      (let* ((crlf (format nil "~C~C" #\Return #\Newline))
             (slow (sb-thread:make-thread (lambda () (handler-case (multiple-value-list (trickling-request port)) (error () nil)))
                                          :name "slow HTTP client")))
        (sleep 1)
        ;; served while the slow client is still sending
        (request :meanwhile (format nil "GET /lambda HTTP/1.1~A~A" crlf crlf))
        (push (cons :overtaken (sb-thread:thread-alive-p slow)) results)
        (mapc (lambda (entry)
                (destructuring-bind (name . lengths) entry
                  (request name (format nil "POST /echo HTTP/1.1~A~{Content-Length: ~A~A~}~A" crlf
                                        (mapcan (lambda (length) (list length crlf)) lengths) crlf))))
              '((:trailing "10abc") (:signed "+5") (:twice "3" "5") (:too-long "200001") (:short "7")))
        (push (cons :slow (sb-thread:join-thread slow :default nil)) results)
        (request :echo (format nil "POST /echo?x=1 HTTP/1.1~AHost: djos~AContent-Length: 100000~A~A" crlf crlf crlf crlf)
                 (pattern-octets 100000 13 5))
        (request :big (format nil "GET /big HTTP/1.0~A~A" crlf crlf))
        (request :boom (format nil "GET /boom HTTP/1.1~A~A" crlf crlf))
        (request :missing (format nil "GET /nothing HTTP/1.1~A~A" crlf crlf))
        (request :head (format nil "HEAD / HTTP/1.1~A~A" crlf crlf))
        (request :garbage (format nil "garbage~A~A" crlf crlf))
        (request :lambda (format nil "GET /lambda HTTP/1.1~A~A" crlf crlf))))
    results))

(defun check-http-server (device name)
  "HTTP-SERVE on the guest's port 8080, on QEMU's NIC model DEVICE (its driver's name starts with
NAME), which QEMU forwards from a host port, answers a host thread's requests, one per
connection: the default page; a POST of 100000 bytes echoed with a status and a header of the
handler's; a 200000-byte body; an error in the handler (500); a path the handler does not know (404);
HEAD (the length, no body); a malformed request (400); a string body as UTF-8.  A client that sends a byte now and
then is refused (408) once its time is up, and others are served meanwhile; so are malformed (400) and excessive
(413) lengths, and one whose bytes do not come (408).  The guest then pings
the gateway (not before: the host's first connection may reach it before it listens, and a reset
does not always close QEMU's end, so the host would wait out its timeout)."
  (require :sb-bsd-sockets)
  (let* ((port (unused-tcp-port))
         (client (sb-thread:make-thread (lambda () (http-server-client port)) :name "http-server client"))
         (output
           (boot-split
            '((in-package "DJOS-CL-USER")
              (defun handle (r)
                (let ((path (djos-system::http-request-path r)))
                  (cond ((string= path "/") (djos-system::http-default-handler r))
                        ((string= path "/echo")
                         (values (djos-system::http-request/body r) 201
                                 (list (cons "Content-Type" "application/octet-stream")
                                       (cons "X-Query" (djos-system::http-request-query r))
                                       (cons "X-Length" (djos-system::http-header r "content-LENGTH")))))
                        ((string= path "/big") (make-string 200000 :initial-element #\z))
                        ((string= path "/boom") (error "boom in the handler"))
                        ((string= path "/lambda") (concatenate 'string (string (code-char 955)) "x"))
                        (t nil))))
              (djos-system::network-start)
              (format t "~&HSERVED ~D~%"
                      (djos-system::http-serve :handler #'handle :port 8080 :count 15 :log *standard-output*
                                                :timeout 6 :body-limit 200000))
              (format t "~&HPING ~D~%" (let ((*standard-output* (make-broadcast-stream)))
                                         (djos-system::ping "10.0.2.2" :count 2))))
            :timeout 600
            :qemu-arguments (list "-netdev" (format nil "user,id=net0,hostfwd=tcp:127.0.0.1:~D-:8080" port)
                                  "-device" (format nil "~A,netdev=net0" device))))
         (host (sb-thread:join-thread client :default :timeout)))
    (flet ((has (s)
             "Require S in the HTTP server log, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
           (response (name)
             "Look up the parsed HTTP response for NAME, or NIL if the host client failed."
             (cdr (assoc name (if (listp host) host '()))))
           (text (octets)
             "Interpret ASCII response bytes as characters for the default-page checks."
             (map 'string #'code-char octets)))
      (has (format nil "DJOS: network: ~A" name))
      (let ((p (search "DJOS: network: " output)))
        (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p)))))
      (has "HPING 2")
      (has "HSERVED 15")
      (has "10.0.2.2 GET /boom 500")
      (has "10.0.2.2 - - 400")
      (is (listp host) "the host's client: ~S" host)
      (is (response :overtaken) "the slow client held up another")
      (is (eql (first (response :meanwhile)) 200) "meanwhile: ~S" (response :meanwhile))
      (destructuring-bind (&optional octets seconds) (response :slow)
        (is (eql 408 (first (parse-http-response octets))) "slow: ~S" octets)
        (is (and seconds (< 4 seconds 20)) "slow: answered after ~S s" seconds))
      (mapc (lambda (name status)
              (is (eql status (first (response name))) "~A: ~S" name (response name)))
            '(:trailing :signed :twice :too-long :short) '(400 400 400 413 408))
      (destructuring-bind (&optional status headers body) (response :root)
        (is (eql status 200) "/: ~S" (response :root))
        (is (search "Hello from DJOS." (text body)) "/: ~S" (text body))
        (is (search "You asked for /" (text body)))
        (is (equal (cdr (assoc "connection" headers :test #'string=)) "close")))
      (destructuring-bind (&optional status headers body) (response :echo)
        (is (eql status 201) "echo: ~S" status)
        (is (equalp body (pattern-octets 100000 13 5)) "echo: ~D bytes" (length body))
        (is (equal (cdr (assoc "x-query" headers :test #'string=)) "x=1"))
        (is (equal (cdr (assoc "x-length" headers :test #'string=)) "100000"))
        (is (equal (cdr (assoc "content-type" headers :test #'string=)) "application/octet-stream")))
      (destructuring-bind (&optional status headers body) (response :big)
        (is (eql status 200) "big: ~S" status)
        (is (and (= (length body) 200000) (every (lambda (b) (= b (char-code #\z))) body)) "big: ~D bytes" (length body))
        (is (equal (cdr (assoc "content-length" headers :test #'string=)) "200000")))
      (destructuring-bind (&optional status headers body) (response :boom)
        (declare (ignore headers))
        (is (eql status 500) "boom: ~S" status)
        (is (search "boom in the handler" (text body)) "boom: ~S" (text body)))
      (is (eql (first (response :missing)) 404) "missing: ~S" (response :missing))
      (destructuring-bind (&optional status headers body) (response :head)
        (is (eql status 200) "head: ~S" status)
        (is (zerop (length body)) "head: a body of ~D bytes" (length body))
        (is (plusp (parse-integer (or (cdr (assoc "content-length" headers :test #'string=)) "0")))))
      (is (eql (first (response :garbage)) 400) "garbage: ~S" (response :garbage))
      (is (equalp (third (response :lambda)) #(206 187 120)) "lambda: ~S" (third (response :lambda))))))

(test http-server
  "Exercise the guest HTTP server over virtio-net.  Check the host's responses,
including binary bodies and error statuses, and verify the guest can ping the gateway."
  (check-http-server "virtio-net-pci,disable-legacy=on" "virtio-net"))

(test e1000-network
  "D105: CHECK-HTTP-SERVER on QEMU's e1000 (an 82540EM: INTx, level-triggered) and e1000e (an
82574L: MSI): DHCP, ping, and bulk TCP both ways through the e1000 driver."
  (check-http-server "e1000" "e1000 100e")
  (check-http-server "e1000e" "e1000 10d3"))
