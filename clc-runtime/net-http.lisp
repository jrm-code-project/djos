;;; -*- mode: lisp; -*-
;;; HTTP over TCP (split from net.lisp), and the import of the network's names into COMMON-LISP-USER.

(in-package "DJOS-SYSTEM")

;;; ---- HTTP (RFC 9110, 9112): a small server over TCP-LISTEN, one request per connection
;;;
;;; HTTP-SERVE reads one request from each connection (its head up to +HTTP-HEAD-LIMIT+ bytes, then a body of
;;; its Content-Length), calls the handler and answers with Content-Length and "Connection: close".  The handler
;;; gets an HTTP-REQUEST and returns the body (a string, sent as UTF-8, or octets), and optionally the status and
;;; an alist of headers; a body of NIL is 404 Not Found, and an error in the handler 500.  No chunked bodies, no
;;; keep-alive.
;;;
;;; Each connection has a thread that reads its request and writes its answer, so a slow client delays nobody
;;; else (D218).  The handler and the log are the caller's: they run in the thread that called HTTP-SERVE, one
;;; request after another, with its special bindings, and need no locks.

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

(defun http-head-end (data &optional (start 0))
  "The index after the blank line ending the head in DATA, or NIL.  Bytes before START were searched already."
  (let ((n (length data)))
    (do ((i (max 3 start) (+ i 1))) ((>= i n) nil)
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

(defun http-body-length (headers)
  "The length of the body HEADERS announce: 0 without a Content-Length, NIL when it is not one decimal number."
  (let ((values (mapcar #'cdr (remove "content-length" headers :key #'car :test-not #'string=))))
    (cond ((endp values) 0)
          ((and (endp (rest values)) (plusp (length (first values))) (every #'digit-char-p (first values)))
           (parse-integer (first values)))
          (t nil))))

(defun http-read-body (read body have length)
  "The LENGTH bytes of a request's body, of which BODY holds the first HAVE, or the status to refuse it with.  READ
is called with a buffer and an index.  The buffer grows as bytes arrive: a length only announced costs nothing."
  (let next ((body body) (have have))
    (cond ((>= have length) (if (= (length body) length) body (subseq body 0 length)))
          ((= have (length body))
           (let ((larger (make-array (min length (max 65536 (* 2 have))) :element-type '(unsigned-byte 8))))
             (next (replace larger body) have)))
          (t (let ((n (funcall read body have)))
               (cond ((eq n :late) 408)
                     ((zerop n) 400)
                     (t (next body (+ have n)))))))))

(defun http-read-request (tcb timeout body-limit)
  "The request on TCB, an HTTP-REQUEST, or the status of an answer to give instead (an integer), or
NIL when the client sent nothing.  All of it must arrive within TIMEOUT seconds; a body longer than BODY-LIMIT
bytes is refused before it is read."
  (let ((data (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (buffer (make-array 4096 :element-type '(unsigned-byte 8)))
        (deadline (+ (get-internal-real-time) (* internal-time-units-per-second timeout)))
        (end nil))
    (flet ((receive (buffer start)
             "Read into BUFFER from START: the number of bytes, 0 when no more will come, or :LATE."
             (let ((left (- deadline (get-internal-real-time))))
               (if (<= left 0)
                   :late
                   (handler-case (tcp-read tcb buffer :start start :timeout (/ left internal-time-units-per-second))
                     (error () (if (>= (get-internal-real-time) deadline) :late 0)))))))
      (do () (end)
        (let ((n (receive buffer 0)) (searched (length data)))
          (when (member n '(:late 0))
            (return-from http-read-request (cond ((zerop (length data)) nil) ((eq n :late) 408) (t 400))))
          (dotimes (i n) (vector-push-extend (aref buffer i) data))
          (setq end (http-head-end data searched))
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
        (let ((length (http-body-length headers)))
          (cond ((null length) 400)
                ((> length body-limit) 413)
                (t (let* ((have (min length (- (length data) end)))
                          (start (make-array have :element-type '(unsigned-byte 8)))
                          (body (http-read-body #'receive (replace start data :start2 end :end2 (+ end have)) have length)))
                     (if (integerp body)
                         body
                         (make-http-request (subseq request-line 0 s1) (subseq request-line (+ s1 1) s2)
                                            (subseq request-line (+ s2 1)) headers body
                                            (values (tcp-connection-peer tcb))))))))))))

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

(defun http-answer (handler request)
  "HANDLER's answer to REQUEST, a list of the body and perhaps the status and headers; 500 with the text of its error."
  (handler-case (multiple-value-list (funcall handler request))
    (error (e) (list (format nil "500 Internal Server Error~%~A~%" e) 500))))

(defun http-handle (tcb answer timeout body-limit)
  "Serves the one request on TCB, whose answer (HTTP-ANSWER's list) the function ANSWER gives, then closes it.
Returns the line for the log, or NIL when the client sent nothing.  An error on the connection ends only that."
  (handler-case
      (let ((request (http-read-request tcb timeout body-limit)) (status nil))
        (cond ((null request))
              ((integerp request)
               (setq status request)
               (http-respond tcb status '() (format nil "~D ~A~%" status (http-reason status)) nil))
              (t
               (destructuring-bind (&optional body code headers) (funcall answer request)
                 (setq status (or code (if body 200 404)))
                 (http-respond tcb status headers (or body (format nil "~D ~A~%" status (http-reason status)))
                               (string= (http-request/method request) "HEAD")))))
        (let ((line (and status
                         (format nil "~A ~A ~A ~D" (values (tcp-connection-peer tcb))
                                 (if (http-request? request) (http-request/method request) "-")
                                 (if (http-request? request) (http-request/target request) "-") status))))
          (tcp-close tcb)
          line))
    (error (e)
      (tcp-abort tcb)
      (format nil "HTTP connection from ~A: ~A" (values (tcp-connection-peer tcb)) e))))

(defun http-log (log line)
  "Write LINE, unless it is NIL, to the stream LOG, unless that is."
  (when (and log line)
    (format log "~&~A~%" line)
    (force-output log)))

;;; ---- several connections at once (D218)

(defstruct (http-server (:conc-name http-server/) (:predicate http-server?) (:copier nil)
                        (:constructor make-http-server (listener timeout body-limit connections)))
  "What the threads of one HTTP-SERVE share.  LOCK guards the slots that change, and CHANGED is notified when one
does.  EVENTS, oldest first, are for the serving thread: an HTTP-EXCHANGE to answer, (:ENDED . log line) for a
connection that is over, or (:FAILED . condition) when no more can be accepted."
  (listener nil :read-only t) (timeout nil :read-only t) (body-limit nil :read-only t) (connections nil :read-only t)
  (lock (make-mutex :name "HTTP server") :read-only t)
  (changed (make-waitqueue :name "HTTP server") :read-only t)
  (events '())
  (active '())                             ; the connections being served
  (open t))

(defstruct (http-exchange (:conc-name http-exchange/) (:predicate http-exchange?) (:copier nil)
                          (:constructor make-http-exchange (request)))
  "A REQUEST a connection's thread hands to the serving thread, which sets its ANSWER."
  (request nil :read-only t)
  (answer nil))

(defun call-with-http-server (server function)
  "Call FUNCTION holding SERVER's lock, and tell the other threads that it changed something."
  (call-with-mutex (http-server/lock server)
    (lambda () (multiple-value-prog1 (funcall function) (condition-broadcast (http-server/changed server))))))

(defun http-await (server ready)
  "The value of READY, called with SERVER's lock held, once it is true."
  (call-with-mutex (http-server/lock server)
    (lambda ()
      (let next ()
        (or (funcall ready)
            (progn (condition-wait (http-server/changed server) (http-server/lock server))
                   (next)))))))

(defun http-post (server event)
  "Give the serving thread of SERVER the EVENT."
  (call-with-http-server server
    (lambda () (setf (http-server/events server) (append (http-server/events server) (list event))))))

(defun http-ask (server request)
  "In a connection's thread: the answer SERVER's handler gives REQUEST in the serving thread."
  (let ((exchange (make-http-exchange request)))
    (http-post server exchange)
    (http-await server (lambda () (or (http-exchange/answer exchange) (not (http-server/open server)))))
    (or (http-exchange/answer exchange) (error "the server stopped"))))

(defun http-run-connection (server tcb)
  "The body of the thread of the connection TCB of SERVER."
  (let ((line nil))
    (unwind-protect
         (setq line (http-handle tcb (lambda (request) (http-ask server request))
                                 (http-server/timeout server) (http-server/body-limit server)))
      (call-with-http-server server
        (lambda () (setf (http-server/active server) (remove tcb (http-server/active server)))))
      (http-post server (cons :ended line)))))

(defun http-accept-connections (server count)
  "The body of the thread that accepts SERVER's connections, COUNT of them (NIL: until it stops), and starts a
thread for each, having no more at once than SERVER allows."
  (handler-case
      (let next ((accepted 0))
        (unless (and count (>= accepted count))
          (http-await server (lambda () (or (not (http-server/open server))
                                            (< (length (http-server/active server)) (http-server/connections server)))))
          (let ((tcb (tcp-accept (http-server/listener server))))
            (if (call-with-http-server server
                  (lambda () (when (http-server/open server) (push tcb (http-server/active server)))))
                (progn
                  (handler-case (make-thread (lambda () (http-run-connection server tcb)) :name "HTTP connection")
                    (error (e)                                     ; no room for a stack: this client goes without
                      (tcp-abort tcb)
                      (call-with-http-server server
                        (lambda () (setf (http-server/active server) (remove tcb (http-server/active server)))))
                      (http-post server (cons :ended (princ-to-string e)))))
                  (next (1+ accepted)))
                (tcp-abort tcb)))))
    (error (e) (http-post server (cons :failed e)))))

(defun http-stop (server)
  "Stop listening and reset the connections still open, whose threads then end."
  (let ((active (call-with-http-server server
                  (lambda () (setf (http-server/open server) nil) (http-server/active server)))))
    (tcp-unlisten (http-server/listener server))
    (mapc #'tcp-abort active)))

(defun http-serve-events (server handler count log)
  "In the thread that called HTTP-SERVE: answer SERVER's requests with HANDLER, and write its log, until COUNT
connections are over.  Returns their number."
  (let next ((served 0))
    (if (and count (>= served count))
        served
        (let ((event (http-await server (lambda () (pop (http-server/events server))))))
          (if (http-exchange? event)
              (let ((answer (http-answer handler (http-exchange/request event))))
                (call-with-http-server server (lambda () (setf (http-exchange/answer event) answer)))
                (next served))
              (destructuring-bind (kind . what) event
                (when (eq kind :failed) (error what))
                (http-log log what)
                (next (1+ served))))))))

(defun http-default-handler (request)
  "A page that says what answers: DJOS, the Lisp, the address and the request's path."
  (let ((status (network-status)))
    (format nil "Hello from DJOS.~%~A ~A, at ~A~%You asked for ~A~%"
            (lisp-implementation-type) (lisp-implementation-version) (getf status :address)
            (http-request/target request))))

(defun http-serve (&key (handler #'http-default-handler) (port 80) count (timeout 10) (backlog 16) log
                        (connections 16) (body-limit 16777216))
  "Serves HTTP on PORT: each connection gets one request, which HANDLER answers (see
HTTP-DEFAULT-HANDLER).  Stops after COUNT connections (NIL: never); TIMEOUT is the seconds a client
may take to send its whole request, and BODY-LIMIT the bytes its body may have; LOG, a stream, gets a line per
request.  Up to CONNECTIONS clients are read from and written to at once, but HANDLER is called in this thread,
for one request at a time.  Returns the number of connections served."
  (let ((listener (tcp-listen port :backlog backlog)))
    (if (and (> connections 1) (thread-create-possible?))
        (let ((server (make-http-server listener timeout body-limit connections)))
          (unwind-protect
               (progn
                 (make-thread (lambda () (http-accept-connections server count)) :name "HTTP listener")
                 (http-serve-events server handler count log))
            (http-stop server)))
        (unwind-protect
             (let next ((served 0))
               (if (and count (>= served count))
                   served
                   (progn
                     (http-log log (http-handle (tcp-accept listener) (lambda (request) (http-answer handler request))
                                                timeout body-limit))
                     (next (1+ served)))))
          (tcp-unlisten listener)))))

(import '(network-start network-status ping arp-resolve resolve-host udp-open udp-close udp-send udp-receive
          tcp-connect tcp-write tcp-read tcp-close tcp-abort tcp-connection-state open-tcp-stream
          tcp-listen tcp-accept tcp-unlisten tcp-listener-port tcp-connection-peer tcp-connection-stream
          http-serve http-default-handler http-request http-request? http-request/method http-request/target
          http-request/version http-request/headers http-request/body http-request/peer http-request-path
          http-request-query http-header
          ip-address-string parse-ip-address parse-ipv6-address ipv6-address-string ipv6-address?)
        "COMMON-LISP-USER")
