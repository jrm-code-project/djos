;;; -*- mode: lisp; -*-
;;; HTTP over TCP (split from net.lisp), and the import of the network's names into COMMON-LISP-USER.

(in-package "DJOS-SYSTEM")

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

(import '(network-start network-status ping arp-resolve resolve-host udp-open udp-close udp-send udp-receive
          tcp-connect tcp-write tcp-read tcp-close tcp-abort tcp-connection-state open-tcp-stream
          tcp-listen tcp-accept tcp-unlisten tcp-listener-port tcp-connection-peer tcp-connection-stream
          http-serve http-default-handler http-request http-request? http-request/method http-request/target
          http-request/version http-request/headers http-request/body http-request/peer http-request-path
          http-request-query http-header
          ip-address-string parse-ip-address parse-ipv6-address ipv6-address-string ipv6-address?)
        "COMMON-LISP-USER")
