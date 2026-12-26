;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;; usbip.lisp: USB devices of another machine, over the network: a USB/IP client (DECISIONS.md D211;
;;; DRIVERS.md 8; the protocol is Linux's Documentation/usb/usbip_protocol.rst).
;;;
;;; A host shares a device (on Windows usbipd-win, `usbipd bind`), and USBIP-ATTACH imports it: one TCP
;;; connection per device, port 3240, which carries its transfers until USBIP-DETACH or the end of the
;;; connection gives it back.  A virtual machine reaches its own host this way: the default host is the
;;; gateway, which on QEMU's user network and on Hyper-V's Default Switch is the machine it runs on.
;;;
;;; A transfer (control, bulk, interrupt or isochronous) is started by USBIP-SUBMIT, which returns its
;;; number, and ended by USBIP-WAIT or USBIP-CANCEL; USBIP-CONTROL does both for a control transfer.
;;; Several can be under way at once, from several threads, and the host answers in any order.  A
;;; transfer's number is odd when data comes back with its answer (IN), so whoever reads an answer
;;; knows its size without knowing who asked.  A message left half read or half written (an error, or
;;; Ctrl-C) ends the connection, since nothing after it could be understood.
;;;
;;; There is no class driver here: camera.lisp takes pictures through these devices, and nothing types on the
;;; console yet.

(defconstant +usbip-port+ 3240 "The TCP port of a USB/IP host.")
(defconstant +usbip-version+ #x0111 "The version of the USB/IP protocol, in the header of each request before the import.")
(defconstant +usbip-limit+ (ash 1 24) "The most bytes a transfer's answer may claim to carry.")

(defvar *usbip-devices* '() "The attached USB/IP devices (USBIP-DEVICE), the newest first.")
(defvar *usbip-lock* (make-mutex :name "USB/IP devices") "Guards changes of *USBIP-DEVICES*.")

(defstruct (usbip-device (:conc-name usbip-device/) (:predicate usbip-device?)
                         (:constructor make-usbip-device (connection host bus-id id speed vendor product class)))
  "A device imported from a USB/IP host: its connection, what the host said of it, and the answers to
transfers that nobody has claimed yet."
  (connection nil :read-only t)            ; the TCB its transfers go over
  (host nil :read-only t)                  ; the host's address, a string
  (bus-id nil :read-only t)                ; its name on the host, "1-6"
  (id nil :read-only t)                    ; the host's number for it, in every request
  (speed nil :read-only t)                 ; :low :full :high :super
  (vendor nil :read-only t) (product nil :read-only t) (class nil :read-only t)
  (name nil)                               ; its product string, or NIL
  (configuration nil)                      ; its first configuration's descriptors, octets
  (sequence 0)                             ; the last transfer's number, without the direction bit
  (replies '())                            ; answers not yet claimed: (number status data packets)
  (send-lock (make-mutex :name "USB/IP send") :read-only t)          ; one message is written at a time
  (receive-lock (make-mutex :name "USB/IP receive") :read-only t))   ; one is read at a time; guards REPLIES

;;; ---- the connection

(defun usbip-read (connection n)
  "The next N bytes from CONNECTION, octets; an error if it ends or pauses for 10 seconds before that."
  (let ((bytes (make-array n :element-type '(unsigned-byte 8))))
    (let next ((i 0))
      (if (= i n)
          bytes
          (let ((count (tcp-read connection bytes :start i :timeout 10)))
            (when (zerop count) (error "USB/IP: the host ended the connection."))
            (next (+ i count)))))))

(defun usbip-text (bytes start length)
  "The text in the LENGTH bytes of BYTES from START, up to its first zero."
  (let ((end (or (position 0 bytes :start start :end (+ start length)) (+ start length))))
    (map 'string #'code-char (subseq bytes start end))))

(defun usbip-request (connection code &optional (body #()))
  "Sends the request CODE with BODY, octets, before a device is imported; the status of the host's reply."
  (let ((request (make-array (+ 8 (length body)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-be16 request 0 +usbip-version+)
    (put-be16 request 2 code)
    (replace request body :start1 8)
    (tcp-write connection request)
    (let ((reply (usbip-read connection 8)))
      (unless (= (be16 reply 2) (logand code #x7FFF))
        (error "USB/IP: the host answered request ~4,'0X with ~4,'0X." code (be16 reply 2)))
      (be32 reply 4))))

(defun usbip-hardware-id (vendor product)
  "VENDOR and PRODUCT as USB tools write them: \"0fd9:0094\"."
  (string-downcase (format nil "~4,'0X:~4,'0X" vendor product)))

(defun usbip-describe-shared (record)
  "The plist for a device from RECORD, the 312 bytes a host describes it with."
  (list :bus-id (usbip-text record 256 32)
        :id (logior (ash (be32 record 288) 16) (be32 record 292))
        :speed (case (be32 record 296) (1 :low) (2 :full) (3 :high) (t :super))
        :vendor (be16 record 300) :product (be16 record 302) :class (aref record 306)))

(defun usbip-default-host ()
  "The gateway's address: a virtual machine's own host, on QEMU's user network and Hyper-V's Default Switch."
  (let ((gateway (network-interface/gateway (current-interface))))
    (when (zerop gateway) (error "USB/IP: there is no gateway to ask; name the machine with :HOST."))
    gateway))

(defun usbip-list (&key (host (usbip-default-host)) (port +usbip-port+))
  "The USB devices HOST shares, a plist each: :BUS-ID (its name there), :VENDOR, :PRODUCT, :SPEED, :CLASS and
:ID (the host's number for it)."
  (let ((connection (tcp-connect host port)))
    (unwind-protect
         (let ((status (usbip-request connection #x8005)))
           (unless (zerop status) (error "USB/IP: the host would not list its devices (~D)." status))
           (let next ((left (be32 (usbip-read connection 4) 0)) (devices '()))
             (if (zerop left)
                 (nreverse devices)
                 (let ((record (usbip-read connection 312)))
                   (usbip-read connection (* 4 (aref record 311)))       ; its interfaces' classes
                   (next (- left 1) (cons (usbip-describe-shared record) devices))))))
      (tcp-close connection))))

(defun usbip-drop (device)
  "Forgets DEVICE and resets its connection."
  (call-with-mutex *usbip-lock* (lambda () (setq *usbip-devices* (remove device *usbip-devices*))))
  (tcp-abort (usbip-device/connection device)))

(defun call-with-usbip-message (device lock thunk)
  "Calls THUNK, which reads or writes one whole message of DEVICE's, holding LOCK; its value.  If it does not
return, the connection is out of step and DEVICE is dropped.  Its error is signalled again outside the lock."
  (call-and-resignal
   (lambda ()
     (call-with-mutex lock
       (lambda ()
         (let ((complete nil))
           (unwind-protect (multiple-value-prog1 (funcall thunk) (setq complete t))
             (unless complete (usbip-drop device)))))))))

;;; ---- transfers

(defun usbip-send (device messages in?)
  "Numbers MESSAGES, requests whose other fields are filled in, and sends them on DEVICE's connection; their numbers,
which are odd when IN?.  They are written in one piece, so that hundreds make a few TCP segments."
  (call-with-usbip-message device (usbip-device/send-lock device)
    (lambda ()
      (let ((numbers (mapcar (lambda (message)
                               (let* ((sequence (logand (+ (usbip-device/sequence device) 1) #x7FFFFFFF))
                                      (number (logior (ash sequence 1) (if in? 1 0))))
                                 (setf (usbip-device/sequence device) sequence)
                                 (put-be32 message 4 number)
                                 (put-be32 message 8 (usbip-device/id device))
                                 number))
                             messages)))
        (tcp-write (usbip-device/connection device) (apply #'concatenate '(vector (unsigned-byte 8)) messages))
        numbers))))

(defun usbip-submission (endpoint length &key data setup packets (interval 1))
  "The request, for USBIP-SEND, that starts a transfer of LENGTH bytes on the endpoint at the address ENDPOINT (bit 7 set:
IN, to here).  DATA, octets, is sent for an OUT transfer; SETUP is a control transfer's 8 bytes; PACKETS, an
isochronous transfer's packet lengths, which add up to LENGTH; INTERVAL the endpoint's, in its host's units."
  (let* ((in? (logbitp 7 endpoint))
         (sent (if in? 0 length))
         (message (make-array (+ 48 sent (* 16 (length packets))) :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-be32 message 0 1)                                               ; USBIP_CMD_SUBMIT
    (put-be32 message 12 (if in? 1 0))
    (put-be32 message 16 (logand endpoint 15))
    (put-be32 message 20 (logior (if in? #x200 0) (if packets 2 0)))     ; URB_DIR_IN, URB_ISO_ASAP
    (put-be32 message 24 length)
    (put-be32 message 32 (if packets (length packets) #xFFFFFFFF))
    (put-be32 message 36 interval)
    (when setup (replace message setup :start1 40))
    (unless in? (replace message data :start1 48 :end2 length))
    (fold-left (lambda (state packet)
                 (destructuring-bind (at . offset) state
                   (put-be32 message at offset)
                   (put-be32 message (+ at 4) packet)
                   (cons (+ at 16) (+ offset packet))))
               (cons (+ 48 sent) 0) packets)
    message))

(defun usbip-submit (device endpoint length &rest options)
  "Starts a transfer of LENGTH bytes on DEVICE's ENDPOINT, with OPTIONS as for USBIP-SUBMISSION, and returns its number."
  (first (usbip-send device (list (apply #'usbip-submission endpoint length options)) (logbitp 7 endpoint))))

(defun usbip-submit-many (device endpoint length count)
  "Starts COUNT transfers of LENGTH bytes each on DEVICE's bulk or interrupt ENDPOINT, which sends to here; a list of their
numbers."
  (usbip-send device (map-into (make-list count) (lambda () (usbip-submission endpoint length))) t))

(defun usbip-read-packets (connection count)
  "The descriptors of an isochronous answer's COUNT packets from CONNECTION: (length status) for each."
  (let ((records (usbip-read connection (* 16 count))))
    (let next ((k (- count 1)) (packets '()))
      (if (minusp k)
          packets
          (next (- k 1) (cons (list (be32 records (+ (* 16 k) 8)) (usbip-status records (+ (* 16 k) 12))) packets))))))

(defun usbip-status (bytes start)
  "The status at START of BYTES: 0, or a negative Linux error number."
  (let ((n (be32 bytes start)))
    (if (logbitp 31 n) (- n (ash 1 32)) n)))

(defun usbip-read-reply (device)
  "Reads one answer from DEVICE's connection: (number status data packets)."
  (let* ((connection (usbip-device/connection device))
         (header (usbip-read connection 48))
         (command (be32 header 0)) (number (be32 header 4)) (status (usbip-status header 20)))
    (case command
      (3 (let ((length (be32 header 24)) (count (be32 header 32)))      ; USBIP_RET_SUBMIT
           (when (> length +usbip-limit+) (error "USB/IP: an answer of ~D bytes is too long." length))
           (when (> count 65536) (setq count 0))                         ; #xFFFFFFFF: not isochronous
           (let ((data (if (logbitp 0 number) (usbip-read connection length) length)))
             (list number status data (usbip-read-packets connection count)))))
      (4 (list number status 0 '()))                                     ; USBIP_RET_UNLINK
      (t (error "USB/IP: the host sent an unknown message (~D)." command)))))

(defun usbip-claim (device number)
  "The answer to DEVICE's transfer NUMBER if it has come, which it then forgets, else NIL."
  (call-with-mutex (usbip-device/receive-lock device)
    (lambda ()
      (let ((reply (assoc number (usbip-device/replies device))))
        (when reply
          (setf (usbip-device/replies device) (remove reply (usbip-device/replies device)))
          reply)))))

(defun usbip-receive (device)
  "Keeps the next answer on DEVICE's connection for its waiter, unless another thread has read it meanwhile."
  (let ((connection (usbip-device/connection device)))
    (call-with-usbip-message device (usbip-device/receive-lock device)
      (lambda ()
        (when (call-with-tcb-lock connection (lambda () (%tcp-readable? connection)))
          (setf (usbip-device/replies device)
                (cons (usbip-read-reply device) (usbip-device/replies device))))))))

(defun usbip-wait (device number &key (timeout 5))
  "Waits up to TIMEOUT seconds for the answer to DEVICE's transfer NUMBER, and returns its data (octets; for an OUT
transfer the count of bytes taken), its status (0, or a negative Linux error number; -32 is a stall) and an
isochronous transfer's packets, (length status) for each, whose data follow one another without gaps.  NIL
when the time passes: the transfer is still under way (USBIP-CANCEL).  An error if the connection ends."
  (let* ((connection (usbip-device/connection device))
         (deadline (+ (get-internal-real-time) (* 1000 timeout))))
    (let next ()
      (let ((reply (usbip-claim device number)))
        (if reply
            (destructuring-bind (number status data packets) reply
              (declare (ignore number))
              (values data status packets))
            (when (net-wait (lambda ()
                              (or (assoc number (usbip-device/replies device))
                                  (call-with-tcb-lock connection (lambda () (%tcp-readable? connection)))))
                            (- deadline (get-internal-real-time)) (tcb/interface connection))
              (unless (assoc number (usbip-device/replies device)) (usbip-receive device))
              (next)))))))

(defun usbip-cancel (device &rest numbers)
  "Takes back DEVICE's transfers NUMBERS: once this returns, their answers will not come any more.  The host is told of
all at once, since a round trip for each adds up.  T."
  (mapc (lambda (request)
          (unless (usbip-wait device request)
            (usbip-drop device)
            (error "USB/IP: the host does not answer; ~A is detached." (usbip-device/bus-id device))))
        (usbip-send device
                    (mapcar (lambda (number)
                              (let ((message (make-array 48 :element-type '(unsigned-byte 8) :initial-element 0)))
                                (put-be32 message 0 2)                   ; USBIP_CMD_UNLINK
                                (put-be32 message 20 number)
                                message))
                            numbers)
                    nil))
  (mapc (lambda (number) (usbip-claim device number)) numbers)           ; it may have ended before the host was told
  t)

(defun usbip-control (device request-type request value index length &key data (timeout 5))
  "A control transfer on DEVICE, as USB-CONTROL's (xhci.lisp): the bytes received for an IN request, octets, else the
count of the bytes of DATA taken.  An error if it fails, or is not answered in TIMEOUT seconds."
  (let ((setup (make-array 8 :element-type '(unsigned-byte 8)))
        (name (or (usbip-device/name device) (usbip-device/bus-id device))))
    (setf (aref setup 0) request-type (aref setup 1) request)
    (put-u32 setup 2 (logior value (ash index 16)))
    (setf (aref setup 6) (ldb (byte 8 0) length) (aref setup 7) (ldb (byte 8 8) length))
    (let ((number (usbip-submit device (logand request-type #x80) length :setup setup :data data)))
      (multiple-value-bind (answer status) (usbip-wait device number :timeout timeout)
        (cond ((null answer)
               (usbip-cancel device number)
               (error "USB device ~A: control request ~D was not answered." name request))
              ((zerop status) answer)
              (t (error "USB device ~A: control request ~D failed (~D)." name request status)))))))

;;; ---- devices

(defun usb-descriptors (configuration)
  "The descriptors in CONFIGURATION, a configuration's octets, in order, each the octets of one; one that
CONFIGURATION cuts short is left out."
  (let next ((i 0) (descriptors '()))
    (let ((end (and (< (+ i 1) (length configuration)) (+ i (max 2 (aref configuration i))))))
      (if (and end (<= end (length configuration)))
          (next end (cons (subseq configuration i end) descriptors))
          (nreverse descriptors)))))

(defun usbip-interfaces (configuration)
  "The interfaces in CONFIGURATION, a configuration's descriptors: (class subclass protocol number) for each,
without its alternate settings."
  (mapcar (lambda (d) (list (aref d 5) (aref d 6) (aref d 7) (aref d 2)))
          (remove-if-not (lambda (d) (and (= (aref d 1) 4) (zerop (aref d 3)))) (usb-descriptors configuration))))

(defun usbip-device-plist (device)
  "DEVICE as USB-DEVICES describes it."
  (list :host (usbip-device/host device) :bus-id (usbip-device/bus-id device) :speed (usbip-device/speed device)
        :vendor (usbip-device/vendor device) :product (usbip-device/product device) :name (usbip-device/name device)
        :interfaces (usbip-interfaces (usbip-device/configuration device))
        :kind (if (= (usbip-device/class device) 9) :hub :other)))

(defun usbip-devices ()
  "A plist for each attached USB/IP device, the oldest first: :HOST and :BUS-ID (where it is), :NAME, and :SPEED,
:VENDOR, :PRODUCT, :INTERFACES and :KIND as for the machine's own (USB-DEVICES)."
  (mapcar #'usbip-device-plist (reverse *usbip-devices*)))

(defun usbip-product-name (device)
  "DEVICE's product string, in the first language it has, or NIL."
  (handler-case
      (let ((index (aref (usbip-control device #x80 6 #x100 0 18) 15)))
        (unless (zerop index)
          (let* ((languages (usbip-control device #x80 6 #x300 0 255))
                 (text (usbip-control device #x80 6 (logior #x300 index) (logior (aref languages 2) (ash (aref languages 3) 8)) 255)))
            (let next ((i 2) (characters '()))
              (if (>= (+ i 1) (length text))
                  (coerce (nreverse characters) 'string)
                  (next (+ i 2) (cons (code-char (logior (aref text i) (ash (aref text (+ i 1)) 8))) characters)))))))
    (error () nil)))

(defun usbip-configure (device)
  "Reads DEVICE's first configuration and its name, and sets that configuration; DEVICE."
  (let* ((head (usbip-control device #x80 6 #x200 0 9))
         (total (logior (aref head 2) (ash (aref head 3) 8))))
    (setf (usbip-device/configuration device) (usbip-control device #x80 6 #x200 0 total)
          (usbip-device/name device) (usbip-product-name device))
    (usbip-control device 0 9 (aref head 5) 0 0)                         ; SET_CONFIGURATION
    device))

(defun usbip-import (shared host port)
  "Imports SHARED, a plist from USBIP-LIST, from HOST; the USBIP-DEVICE, configured."
  (let ((connection (tcp-connect host port)) (device nil))
    (unwind-protect
         (let ((name (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))
           (replace name (map 'vector #'char-code (getf shared :bus-id)))
           (let ((status (usbip-request connection #x8003 name)))
             (unless (zerop status)
               (error "USB/IP: the host did not hand over ~A: ~A." (getf shared :bus-id)
                      (case status (1 "it is not available") (2 "it is in use") (3 "it has failed")
                        (4 "it is not there") (t (format nil "error ~D" status))))))
           (let ((record (usbip-describe-shared (usbip-read connection 312))))
             (setq device (usbip-configure
                           (make-usbip-device connection (ip-address-string (tcb/remote connection))
                                              (getf record :bus-id) (getf record :id) (getf record :speed)
                                              (getf record :vendor) (getf record :product) (getf record :class))))))
      (unless device (tcp-abort connection)))
    (call-with-mutex *usbip-lock* (lambda () (setq *usbip-devices* (cons device *usbip-devices*))))
    device))

(defun usbip-names? (name device)
  "Whether NAME (a bus ID, a vendor and product as \"0fd9:0094\", or NIL for any) is DEVICE's, a plist."
  (or (null name)
      (string-equal name (if (find #\: name)
                             (usbip-hardware-id (getf device :vendor) (getf device :product))
                             (getf device :bus-id)))))

(defun usbip-connect (name host port)
  "Attaches the one USB device that HOST shares and NAME fits, as for USBIP-ATTACH, silently; the USBIP-DEVICE."
  (let ((found (remove name (usbip-list :host host :port port) :test-not #'usbip-names?)))
    (cond ((null found) (error "USB/IP: the host shares no USB device~@[ ~A~]." name))
          ((rest found) (error "USB/IP: the host shares several USB devices; name one of ~{~A~^, ~}."
                               (mapcar (lambda (d) (getf d :bus-id)) found))))
    (usbip-import (first found) host port)))

(defun usbip-disconnect (device)
  "Gives DEVICE back to its host."
  (call-with-mutex *usbip-lock* (lambda () (setq *usbip-devices* (remove device *usbip-devices*))))
  (tcp-close (usbip-device/connection device)))

(defun usbip-attach (&optional name &key (host (usbip-default-host)) (port +usbip-port+))
  "Attaches the USB device NAME that HOST shares: its bus ID there (\"1-6\"), its vendor and product
(\"0fd9:0094\"), or NIL for the only one shared.  The device's plist, as USB-DEVICES then lists it.  Until
USBIP-DETACH, or the end of the connection, the host itself cannot use it."
  (let ((device (usbip-connect name host port)))
    (format t "~&DJOS: USB: attached ~@[~A ~](~A) from ~A~%" (usbip-device/name device)
            (usbip-hardware-id (usbip-device/vendor device) (usbip-device/product device)) (usbip-device/host device))
    (usbip-device-plist device)))

(defun usbip-detach (&optional name)
  "Gives the attached USB devices called NAME (as for USBIP-ATTACH; NIL: all of them) back to their hosts; how
many there were."
  (let ((devices (remove name *usbip-devices*
                         :test-not (lambda (name device) (usbip-names? name (usbip-device-plist device))))))
    (mapc #'usbip-disconnect devices)
    (length devices)))

;;; ---- the devices a launcher asks for (run-qemu.ps1 -Facecam, -CaptureCard)

(defun qemu-setting (name)
  "The text that QEMU's option -fw_cfg name=NAME,string=TEXT gave this machine, or NIL.  Its ports are touched only
where the host bridge is QEMU's own: elsewhere they may be another device's."
  (flet ((select (key) (%io-out16 #x510 key))
         (octets (n)
           (let ((v (make-array n :element-type '(unsigned-byte 8))))
             (dotimes (i n v) (setf (aref v i) (%io-in8 #x511))))))
    (when (= (pci-read32 0 0 0 #x2C) #x11001AF4)
      (select #x19)                                                       ; the directory of files
      (let next ((left (be32 (octets 4) 0)))
        (when (plusp left)
          (let ((entry (octets 64)))
            (cond ((string= name (usbip-text entry 8 56))
                   (select (be16 entry 4))
                   (map 'string #'code-char (octets (be32 entry 0))))
                  (t (next (- left 1))))))))))

(defun usbip-attach-all (names &key (host (usbip-default-host)) (port +usbip-port+))
  "Attaches the USB devices NAMES, a string like \"0fd9:0094 0fd9:009b\", as USBIP-ATTACH does.  One that cannot be
attached is reported, and the others are attached all the same.  How many were attached."
  (let next ((names names) (attached 0))
    (let* ((end (position #\Space names))
           (name (subseq names 0 end))
           (attached (if (string= name "")
                         attached
                         (handler-case (progn (usbip-attach name :host host :port port) (+ attached 1))
                           (error (e) (format t "~&DJOS: USB: ~A~%" e) attached)))))
      (if end (next (subseq names (+ end 1)) attached) attached))))

(defun usbip-boot-attach (&key (port +usbip-port+))
  "Attaches the USB devices that the launcher named in QEMU's setting opt/djos/usb, if there are any (the listener calls
this once the network is up)."
  (let ((names (qemu-setting "opt/djos/usb")))
    (when names (usbip-attach-all names :port port))))

(import '(usbip-list usbip-attach usbip-attach-all usbip-detach) "COMMON-LISP-USER")
