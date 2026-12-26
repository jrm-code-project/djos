;;; -*- mode: lisp; -*-
;;; USB/IP on the target (D211-D213; split from clc-test.lisp), against a host this file plays: cameras, a capture card
;;; and the client.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(defun usbip-test-descriptors (name version streaming)
  "The descriptors of a camera called NAME for USBIP-TEST-SERVE: (value . octets), VALUE being GET_DESCRIPTOR's.  VERSION is
its video class version, 2 octets, and STREAMING the descriptors of its video streaming interface (number 1)."
  (let ((configuration (append '(9 2 0 0 2 7 0 #x80 50)
                               '(9 4 0 0 1 14 1 0 0) (list* 13 #x24 1 (append version '(13 0 0 0 0 0 1 1))) '(7 5 #x84 3 64 0 8)
                               '(9 4 1 0 0 14 2 0 0) streaming)))
    (setf (nth 2 configuration) (length configuration))
    (flet ((text (string) (list* (+ 2 (* 2 (length string))) 3 (mapcan (lambda (c) (list (char-code c) 0)) (coerce string 'list)))))
      (list (cons #x100 '(18 1 0 3 239 2 1 9 9 18 1 0 0 1 1 2 3 1))
            (cons #x200 configuration)
            (cons #x300 '(4 3 9 4))
            (cons #x302 (text name))))))

(defparameter *usbip-test-descriptors*
  (usbip-test-descriptors "Test Camera" '(0 1)
                          (append '(11 #x24 6 2 1 0 1 0 0 0 0)            ; motion JPEG, one size: 1280 by 720
                                  '(30 #x24 7 4 0 0 5 #xD0 2 0 0 0 0 0 0 0 0 0 0 0 0 #x0A #x8B 2 0 1 #x15 #x16 5 0)
                                  '(9 4 1 1 1 14 2 0 0) '(7 5 #x81 1 0 4 1) '(6 #x30 0 0 0 4)
                                  ;; 16384 bytes in a packet: more than a host's driver passes on
                                  '(9 4 1 2 1 14 2 0 0) '(7 5 #x81 1 0 4 1) '(6 #x30 3 3 0 64)))
  "A camera whose video streaming interface has alternate settings with an isochronous endpoint.")

(defparameter *usbip-test-card-descriptors*
  (usbip-test-descriptors "Test Card" '(#x50 1)
                          (append '(27 #x24 4 1 1 #x59 #x55 #x59 #x32 0 0 #x10 0 #x80 0 0 #xAA 0 #x38 #x9B #x71 16 1 0 0 0 0)
                                  '(30 #x24 5 1 0 #x80 7 #x38 4 0 0 0 0 0 0 0 0 0 0 0 0 #x63 #x17 5 0 1 #x63 #x17 5 0)
                                  '(11 #x24 6 2 1 0 2 0 0 0 0)            ; motion JPEG, one size: 1920 by 1080
                                  '(30 #x24 7 2 0 #x80 7 #x38 4 0 0 0 0 0 0 0 0 0 0 0 0 #x63 #x17 5 0 1 #x63 #x17 5 0)
                                  '(7 5 #x83 2 0 4 1) '(6 #x30 7 0 0 0)))
  "A capture card, as the Elgato 4K X describes itself: video class 1.5, uncompressed pictures too, and no alternate
settings, but a bulk endpoint.")

(defparameter *usbip-test-stream*
  '(((2 0 9 9) (2 2 #xFF #xD9)                                    ; the end of a picture: it began before
     (2 1 #xFF #xD8 1) (2 #x41 2) (2 3 #xFF #xD9)                 ; a picture with an error in it
     (2 0 #xFF #xD8 #xFF) () (2 0) (2 0 5 6))                     ; a whole one, with an empty packet,
    ((2 0 7) (2 2 #xFF #xD9 0 0)))                                ; over two transfers, and padded
  "The payloads that USBIP-TEST-SERVE's camera sends in its transfers, by turns: a header of 2 bytes (its length and
flags: 1 alternates by picture, 2 ends one, #x40 is an error), then a piece of a JPEG.")

(defparameter *usbip-test-card-stream*
  '(((2 2 #xFF #xD8 0 #xFF #xD9) (2 3 #xFF #xD8 0 #xFF #xD9))     ; a second of whole but black pictures
    ((2 0 #xFF #xD8 1) (2 #x42 #xFF #xD9)                         ; then one with an error in it,
     (2 1 #xFF #xD8 7) (2 1 8) (2 3 #xFF #xD9)))                  ; and one of three payloads
  "The payloads that USBIP-TEST-SERVE's capture card sends, one in a transfer, for a second and from then on.")

(defvar *usbip-test-commits* '() "How many bytes each commit of a video format had, the last first.")
(defvar *usbip-test-settings* '() "The alternate settings of its video interface the test device was told, the last first.")
(defvar *usbip-test-unanswered* '() "The camera transfers the test device left without an answer, by number.")
(defvar *usbip-test-cancelled* '() "The transfers that the guest took back, by number.")

(defun usbip-test-answer (stream number status data &key (length (length data)) (packets '()) (command 3))
  "Write a USB/IP answer to the transfer NUMBER on STREAM: its header, DATA and isochronous PACKETS' lengths."
  (flet ((words (&rest words)
           (dolist (word words) (dotimes (k 4) (write-byte (ldb (byte 8 (- 24 (* 8 k))) word) stream)))))
    (words command number 0 0 0 (ldb (byte 32 0) status) length 0 (if packets (length packets) #xFFFFFFFF) 0 0 0)
    (write-sequence data stream)
    (let ((offset 0))
      (dolist (packet packets)
        (words offset 1024 packet 0)
        (incf offset 1024)))
    (finish-output stream)))

(defun usbip-test-transfers (stream descriptors)
  "Answer the transfers that arrive on STREAM for the test device with DESCRIPTORS, until its end.  Endpoint 1 IN is
isochronous (packet K holds K+1 bytes K); 2 IN answers its second transfer before its first; 2 OUT answers with
the sum of the bytes as the count taken; 3 IN is a capture card's, *USBIP-TEST-CARD-STREAM*, from its start
again after its halt feature is cleared, and stops unless 450 more transfers are always asked for; 4 IN never answers, but lets a transfer be taken back; 5 IN breaks off in
the middle of an answer.  The control request #x99 stalls.  A camera's probe is answered with the wish for
packets of 16384 bytes, and transfers of 96 packets with *USBIP-TEST-STREAM*, but only the first 13 on a
connection: then the camera has stopped, and answers none."
  (let ((held nil) (pictures 0) (payloads 0) (streaming-since nil) (asked '()))
    (let next ()
      (let ((header (make-array 48 :element-type '(unsigned-byte 8))))
        (when (= (read-sequence header stream) 48)
          (flet ((word (i) (fold-left (lambda (n k) (+ (* 256 n) (aref header (+ i k)))) 0 '(0 1 2 3)))
                 (take (n) (let ((v (make-array n :element-type '(unsigned-byte 8)))) (read-sequence v stream) v)))
            (let* ((number (word 4)) (in? (= (word 12) 1)) (endpoint (word 16)) (length (word 24)) (count (word 32))
                   (data (if (or in? (= (word 0) 2)) #() (take length))))
              (unless (or (= (word 0) 2) (= count #xFFFFFFFF)) (take (* 16 count)))
              (cond ((= (word 0) 2)
                     (push (word 20) *usbip-test-cancelled*)
                     (setq asked (remove (word 20) asked))
                     (usbip-test-answer stream number -104 #() :command 4))
                    ((and (= endpoint 0) (= (aref header 41) #x99)) (usbip-test-answer stream number -32 #()))
                    ((and (= endpoint 0) (= (aref header 40) #xA1))
                     (usbip-test-answer stream number 0 (append (make-list 22 :initial-element 0) '(0 64 0 0))))
                    ((= endpoint 0)
                     (when (and (= (aref header 40) 2) (= (aref header 41) 1) (= (aref header 44) #x83)) (setq streaming-since nil))
                     (when (and (= (aref header 40) #x21) (= (aref header 43) 2)) (push length *usbip-test-commits*))
                     (when (and (= (aref header 40) 1) (= (aref header 41) 11)) (push (aref header 42) *usbip-test-settings*))
                     (let ((descriptor (cdr (assoc (+ (aref header 42) (* 256 (aref header 43))) descriptors))))
                       (usbip-test-answer stream number 0 (if in? (subseq descriptor 0 (min length (length descriptor))) #()))))
                    ((and (= endpoint 1) (= count 96) (= pictures 13)) (push number *usbip-test-unanswered*))
                    ((and (= endpoint 1) (= count 96))
                     (let ((payloads (nth (mod pictures 2) *usbip-test-stream*)))
                       (incf pictures)
                       (usbip-test-answer stream number 0 (apply #'append payloads)
                                          :packets (replace (make-list count :initial-element 0) (mapcar #'length payloads)))))
                    ((= endpoint 1)
                     (usbip-test-answer stream number 0
                                        (apply #'append (mapcar (lambda (k) (make-list (+ k 1) :initial-element k)) (alexandria:iota count)))
                                        :packets (alexandria:iota count :start 1)))
                    ((and in? (= endpoint 3))
                     (unless streaming-since (setq streaming-since (get-internal-real-time)))
                     (destructuring-bind (black pictures) *usbip-test-card-stream*
                       (let ((sent (if (< (- (get-internal-real-time) streaming-since) internal-time-units-per-second) black pictures)))
                         (setq asked (append asked (list number)))
                         (when (> (length asked) 450)
                           (usbip-test-answer stream (pop asked) 0 (nth (mod payloads (length sent)) sent))
                           (incf payloads)))))
                    ((and in? (= endpoint 2) held)
                     (usbip-test-answer stream number 0 '(2 2))
                     (usbip-test-answer stream (shiftf held nil) 0 '(1)))
                    ((and in? (= endpoint 2)) (setq held number))
                    ((= endpoint 2) (usbip-test-answer stream number 0 #() :length (fold-left #'+ 0 (coerce data 'list))))
                    ((= endpoint 5) (write-sequence '(0 0 0 3 0 0) stream) (finish-output stream)))
              (unless (= endpoint 5) (next)))))))))

(defun usbip-test-serve (listener finished? &optional (descriptors *usbip-test-descriptors*))
  "A USB/IP host on LISTENER, one connection after another until FINISHED? returns true: it shares 1-6
(0fd9:0094), which has DESCRIPTORS, and 2-1 (1209:0001), which is in use.  How many times 1-6 was handed over."
  (let ((imports 0))
    (flet ((record (bus-id vendor product interfaces)
             (let ((v (make-array (+ 312 (if interfaces 8 0)) :element-type '(unsigned-byte 8) :initial-element 0)))
               (replace v (map 'vector #'char-code bus-id) :start1 256)
               (replace v (list 0 0 0 1 0 0 0 6 0 0 0 5 (ash vendor -8) (logand vendor 255) (ash product -8) (logand product 255)
                                1 0 239 2 1 1 1 2)
                        :start1 288)
               v)))
      (let next ()
        (unless (funcall finished?)
          (let ((socket (handler-case (funcall (sock "SOCKET-ACCEPT") listener) (error () nil))))
            (if (null socket)
                (sleep 0.02)
                (unwind-protect
                     (let ((stream (funcall (sock "SOCKET-MAKE-STREAM") socket :input t :output t :buffering :full
                                                                               :element-type '(unsigned-byte 8) :timeout 60))
                           (request (make-array 8 :element-type '(unsigned-byte 8)))
                           (name (make-array 32 :element-type '(unsigned-byte 8))))
                       (ignore-errors
                        (read-sequence request stream)
                        (cond ((= (aref request 3) 5)
                               (write-sequence '(1 #x11 0 5 0 0 0 0 0 0 0 2) stream)
                               (write-sequence (record "1-6" #x0fd9 #x0094 t) stream)
                               (write-sequence (record "2-1" #x1209 #x0001 t) stream)
                               (finish-output stream))
                              (t
                               (read-sequence name stream)
                               (let ((free? (= (aref name 0) (char-code #\1))))
                                 (write-sequence (list 1 #x11 0 3 0 0 0 (if free? 0 2)) stream)
                                 (when free?
                                   (incf imports)
                                   (write-sequence (record "1-6" #x0fd9 #x0094 nil) stream))
                                 (finish-output stream)
                                 (when free? (usbip-test-transfers stream descriptors)))))))
                  (ignore-errors (funcall (sock "SOCKET-CLOSE") socket)))))
          (next))))
    imports))

(test usbip-camera
  "D212: CAMERA-SNAPSHOT from a host thread that plays a camera (USBIP-TEST-SERVE).  It takes the first picture that
is whole, not the one the stream was joined in nor one with an error, over a transfer's end and without its
padding, at the setting whose packets a host can pass on; it stops the stream.  A camera that is attached
stays so, one that is not is given back; a size the camera lacks is an error that names those it has, and one
that no camera can have a TYPE-ERROR.  A camera that stops in the middle of a stream is an error of its own,
for which the seven transfers it left unanswered are taken back, and no other; it stays attached."
  (require :sb-bsd-sockets)
  (setq *usbip-test-settings* '() *usbip-test-unanswered* '() *usbip-test-cancelled* '())
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let* ((finished nil)
           (host (sb-thread:make-thread (lambda () (usbip-test-serve listener (lambda () finished))) :name "USB/IP host"))
           (output
             (unwind-protect
                  (boot-split
                   `((in-package "DJOS-CL-USER")
                     (djos-system::network-start)
                     (format t "~&BORROWED ~S ~S~%" (djos-system::camera-snapshot :name "0fd9:0094" :port ,port) (djos-system::usb-devices))
                     (djos-system::usbip-attach "0fd9:0094" :port ,port)
                     (format t "~&ATTACHED ~S ~D~%" (djos-system::camera-snapshot) (length (djos-system::usb-devices)))
                     (format t "~&SIZE ~A~%" (handler-case (djos-system::camera-snapshot :width 640 :height 480)
                                               (djos-system::camera-size-unsupported (e) (princ-to-string e))))
                     (format t "~&TYPE ~S~%" (handler-case (djos-system::camera-snapshot :width 0) (type-error (e) (type-error-datum e))))
                     (format t "~&STOPPED ~A ~D~%" (handler-case (djos-system::camera-snapshot)
                                                     (djos-system::camera-stopped (e) (princ-to-string e)))
                             (length (djos-system::usb-devices)))
                     (format t "~&TOO LARGE ~S~%" (djos-system::camera-choose-alternate '((1 129 16384)) 100))
                     (format t "~&REPORTS ~{~A~^ ~}~%"
                             (mapcar (lambda (type) (princ-to-string (make-condition type :camera "X")))
                                     '(djos-system::camera-setting-unsupported djos-system::camera-picture-incomplete)))
                     (format t "~&FREE ~S~%" (djos-system::holding-mutex? djos-system::*camera-lock*)))
                   :timeout 60 :qemu-arguments *qemu-network-arguments*)
               (setq finished t))))
      (is (eql 2 (sb-thread:join-thread host :default :timeout :timeout 70)))
      (funcall (sock "SOCKET-CLOSE") listener)
      (is (equal '(0 1 0 1 0 1) *usbip-test-settings*))
      (is (= 7 (length *usbip-test-unanswered*)))
      (is (equal (sort (copy-list *usbip-test-unanswered*) #'<) (sort (copy-list *usbip-test-cancelled*) #'<)))
      (check-guest-lines output
                         "BORROWED #(255 216 255 5 6 7 255 217) NIL"
                         "ATTACHED #(255 216 255 5 6 7 255 217) 1"
                         "SIZE USB device Test Camera sends no motion JPEG of 640x480; it has 1280x720."
                         "TYPE 0"
                         "STOPPED Camera Test Camera has stopped sending. 1"
                         "TOO LARGE NIL"
                         "REPORTS Camera X has no setting that a USB/IP host can pass on. Camera X sent no whole picture."
                         "FREE NIL"))))

(test usbip-capture-card
  "D213: CAMERA-SNAPSHOT from a host thread that plays a capture card with a bulk endpoint, *USBIP-TEST-CARD-STREAM*.  The
black pictures that come first are read and thrown away, and so is one with an error; 512 transfers are always
under way, or the card would stop, and are all taken back; the commit is as long as the card's offer, not as
its version says.  An attached card gives a second picture, from a new stream."
  (require :sb-bsd-sockets)
  (setq *usbip-test-commits* '() *usbip-test-settings* '() *usbip-test-cancelled* '())
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let* ((finished nil)
           (host (sb-thread:make-thread (lambda () (usbip-test-serve listener (lambda () finished) *usbip-test-card-descriptors*))
                                        :name "USB/IP host"))
           (output
             (unwind-protect
                  (boot-split
                   `((in-package "DJOS-CL-USER")
                     (djos-system::network-start)
                     (flet ((peek (&rest options)
                              (apply #'djos-system::camera-snapshot :name "0fd9:0094" :width 1920 :height 1080 options)))
                       (format t "~&BORROWED ~S ~S~%" (peek :port ,port) (djos-system::usb-devices))
                       (djos-system::usbip-attach "0fd9:0094" :port ,port)
                       (format t "~&ATTACHED ~S ~S ~D~%" (peek) (peek) (length (djos-system::usb-devices))))
                     (format t "~&SIZE ~A~%" (handler-case (djos-system::camera-snapshot)
                                               (djos-system::camera-size-unsupported (e) (princ-to-string e)))))
                   :timeout 60 :qemu-arguments *qemu-network-arguments*)
               (setq finished t))))
      (is (eql 2 (sb-thread:join-thread host :default :timeout :timeout 70)))
      (funcall (sock "SOCKET-CLOSE") listener)
      (is (equal '(26 26 26) *usbip-test-commits*))
      (is (eq '() *usbip-test-settings*))
      (is (= (* 3 512) (length *usbip-test-cancelled*)))
      (check-guest-lines output
                         "BORROWED #(255 216 7 8 255 217) NIL"
                         "ATTACHED #(255 216 7 8 255 217) #(255 216 7 8 255 217) 1"
                         "SIZE USB device Test Card sends no motion JPEG of 1280x720; it has 1920x1080."))))

(test usbip-client
  "D211: USB devices of the host over USB/IP, from a host thread that plays one (USBIP-TEST-SERVE).  The guest
lists what is shared, attaches the devices that QEMU's setting opt/djos/usb names, as the listener does, one of
which is not shared, and USB-DEVICES describes the other; transfers of each kind, answers out of order, a transfer taken back, a stall;
detaching and attaching again; an answer that breaks off is an error, after which the device is gone."
  (require :sb-bsd-sockets)
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let* ((finished nil)
           (host (sb-thread:make-thread (lambda () (usbip-test-serve listener (lambda () finished))) :name "USB/IP host"))
           (output
             (unwind-protect
                  (boot-split
                   `((in-package "DJOS-CL-USER")
                     (defmacro reason (&body body)
                       "The text of the error that BODY signals."
                       `(handler-case (progn ,@body) (error (e) (princ-to-string e))))
                     (djos-system::network-start)
                     (format t "~&SHARED ~S~%" (mapcar (lambda (d) (list (getf d :bus-id) (getf d :vendor) (getf d :product) (getf d :speed)))
                                                       (djos-system::usbip-list :port ,port)))
                     (format t "~&SETTINGS ~S ~S~%" (djos-system::qemu-setting "opt/djos/usb") (djos-system::qemu-setting "opt/djos/none"))
                     (format t "~&SEVERAL ~A~%" (reason (djos-system::usbip-attach nil :port ,port)))
                     (format t "~&ABSENT ~A~%" (reason (djos-system::usbip-attach "1234:5678" :port ,port)))
                     (format t "~&BUSY ~A~%" (reason (djos-system::usbip-attach "2-1" :port ,port)))
                     (djos-system::usbip-boot-attach :port ,port)
                     (format t "~&DEVICES ~S~%" (djos-system::usb-devices))
                     (let ((d (first djos-system::*usbip-devices*)))
                       (format t "~&STALL ~A~%" (reason (djos-system::usbip-control d #x80 #x99 0 0 8)))
                       (format t "~&ISOCHRONOUS ~S~%"
                               (multiple-value-list
                                (djos-system::usbip-wait d (djos-system::usbip-submit d #x81 3072 :packets '(1024 1024 1024)))))
                       (let* ((one (djos-system::usbip-submit d #x82 8)) (two (djos-system::usbip-submit d #x82 8)))
                         (format t "~&ORDER ~S ~S~%" (djos-system::usbip-wait d one) (djos-system::usbip-wait d two)))
                       (format t "~&OUT ~S~%"
                               (djos-system::usbip-wait d (djos-system::usbip-submit d 2 100000 :data (make-array 100000 :element-type '(unsigned-byte 8)
                                                                                                                 :initial-element 3))))
                       (let ((silent (djos-system::usbip-submit d #x84 8)))
                         (format t "~&SILENT ~S ~S ~S~%" (djos-system::usbip-wait d silent :timeout 1/2)
                                 (djos-system::usbip-cancel d silent) (djos-system::usbip-device/replies d))))
                     (format t "~&DETACHED ~S ~S~%" (djos-system::usbip-detach) (djos-system::usb-devices))
                     (djos-system::usbip-attach "1-6" :port ,port)
                     (let* ((d (first djos-system::*usbip-devices*)) (n (djos-system::usbip-submit d #x85 8)))
                       (format t "~&BROKEN ~A~%" (reason (djos-system::usbip-wait d n)))
                       (format t "~&GONE ~S ~A~%" (djos-system::usb-devices) (reason (djos-system::usbip-submit d #x85 8)))
                       (format t "~&HELD ~S~%" (mapcar #'djos-system::holding-mutex?
                                                       (list (djos-system::usbip-device/send-lock d) (djos-system::usbip-device/receive-lock d))))))
                   :timeout 60
                   :qemu-arguments (list* "-fw_cfg" "name=opt/djos/usb,string=1234:5678 0fd9:0094" *qemu-network-arguments*))
               (setq finished t))))
      (is (eql 2 (sb-thread:join-thread host :default :timeout :timeout 70)))
      (funcall (sock "SOCKET-CLOSE") listener)
      (check-guest-lines output
                         "SHARED ((\"1-6\" 4057 148 :SUPER) (\"2-1\" 4617 1 :SUPER))"
                         "SETTINGS \"1234:5678 0fd9:0094\" NIL"
                         "SEVERAL USB/IP: the host shares several USB devices; name one of 1-6, 2-1."
                         "ABSENT USB/IP: the host shares no USB device 1234:5678."
                         "BUSY USB/IP: the host did not hand over 2-1: it is in use."
                         "DJOS: USB: USB/IP: the host shares no USB device 1234:5678."
                         "DJOS: USB: attached Test Camera (0fd9:0094) from 10.0.2.2"
                         "DEVICES ((:HOST \"10.0.2.2\" :BUS-ID \"1-6\" :SPEED :SUPER :VENDOR 4057 :PRODUCT 148 :NAME \"Test Camera\" :INTERFACES ((14 1 0 0) (14 2 0 1)) :KIND :OTHER))"
                         "STALL USB device Test Camera: control request 153 failed (-32)."
                         "ISOCHRONOUS (#(0 1 1 2 2 2) 0 ((1 0) (2 0) (3 0)))"
                         "ORDER #(1) #(2 2)" "OUT 300000" "SILENT NIL T NIL" "DETACHED 1 NIL"
                         "BROKEN USB/IP: the host ended the connection." "GONE NIL TCP connection" "HELD (NIL NIL)"))))
