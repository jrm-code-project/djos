;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;; camera.lisp: a picture from a USB camera or capture card (USB video class), through a device usbip.lisp
;;; attached (DECISIONS.md D212, D213; DRIVERS.md 8).
;;;
;;; CAMERA-SNAPSHOT asks the camera for motion JPEG, whose every picture is a JPEG file, so nothing is
;;; decoded or encoded here.  It agrees on a size and rate with the video streaming interface (probe and
;;; commit), lets the camera warm up, and takes the first picture after that which arrived whole.
;;;
;;; How the stream comes depends on the camera.  From an isochronous endpoint (the Facecam) it goes on
;;; whether or not anyone listens: the driver selects the alternate setting that sends, sleeps, and then
;;; asks for 120 ms at once, queued on the host, so that how fast DJOS reads it does not matter.  From a
;;; bulk endpoint (the Elgato 4K X) it wants to be read all the time, so the driver keeps megabytes of it
;;; asked for, and throws away what comes while the camera warms up.
;;;
;;; The stream is a sequence of payloads, one in an isochronous packet or a bulk transfer: a header (its
;;; length, then flags) and a piece of a picture.  A flag that changes with every picture, and one on a
;;; picture's last payload, tell where pictures begin.

(defconstant +camera-warm-up+ 3/2
  "Seconds from the stream's start until its pictures are good.  Measured: 1.5 until the Facecam's exposure has settled,
0.6 until the 4K X has locked on to its signal.")
(defconstant +camera-transfers+ 10 "Isochronous transfers asked for at once.")
(defconstant +camera-packets+ 96 "Packets of 125 us in each, a multiple of eight, as the hosts' drivers want.")
(defconstant +camera-packet-limit+ 8191
  "The largest packet asked for, so that eight fit in 64 KiB.  usbipd-win passes packets on by eights, but fewer
when the next one's offset would not fit in 16 bits, and then they come back as full and hold only zeros
(measured: 9216 bytes work, 12288 and more do not).")
(defconstant +camera-attempts+ 5 "How often to look for a whole picture in an isochronous stream before giving up.")
(defconstant +camera-bulk-bytes+ (ash 8 20)
  "How much of a bulk stream is always asked for ahead of what has been read, and so waits on the host if DJOS is slower
than the camera, which stops for good when nobody asks (measured: the 4K X sends 8.5 MB a second, and
Hyper-V's network brings 7.6).")
(defconstant +camera-round+ 32
  "How many transfers of a bulk stream are read, at most, before the next look for a picture, and then asked for at once.")
(defconstant +camera-patience+ 5 "Seconds to look for a whole picture in a bulk stream, once warm, before giving up.")

(defvar *camera-lock* (make-mutex :name "camera") "Held while a picture is taken.")

(defstruct (camera-mode (:conc-name camera-mode/) (:predicate camera-mode?)
                        (:constructor make-camera-mode
                                      (interface format frame interval version alternates bulk-endpoint)))
  "How a camera sends motion JPEG of one size."
  (interface nil :read-only t)             ; the video streaming interface's number
  (format nil :read-only t) (frame nil :read-only t)   ; the format's and the size's indices
  (interval nil :read-only t)              ; the time between pictures, in 100 ns
  (version nil :read-only t)               ; bcdUVC
  (alternates nil :read-only t)            ; (setting endpoint bytes-per-packet) of each that sends isochronously
  (bulk-endpoint nil :read-only t))        ; the address of the endpoint that sends in bulk, or NIL

;;; ---- what can go wrong

(define-condition camera-error (error)
  ((camera :initarg :camera :reader get-camera))
  (:documentation "A camera did not give the picture it was asked for; GET-CAMERA is its name, or its bus ID.  Each reason
has a type of its own below this one.  Errors of the network and of the USB/IP host are not among them."))

(define-condition camera-size-unsupported (camera-error)
  ((width :initarg :width :reader get-width)
   (height :initarg :height :reader get-height)
   (sizes :initarg :sizes :reader get-sizes))
  (:report (lambda (c s)
             (format s "USB device ~A sends no motion JPEG of ~Dx~D~@[; it has ~{~{~Dx~D~}~^, ~}~]."
                     (get-camera c) (get-width c) (get-height c) (get-sizes c))))
  (:documentation "The camera has no motion JPEG of GET-WIDTH by GET-HEIGHT; GET-SIZES are those it has, (width height) of
each, or NIL if it is not a camera that sends motion JPEG."))

(define-condition camera-setting-unsupported (camera-error) ()
  (:report (lambda (c s) (format s "Camera ~A has no setting that a USB/IP host can pass on." (get-camera c))))
  (:documentation "Each alternate setting of the camera that sends has packets larger than +CAMERA-PACKET-LIMIT+."))

(define-condition camera-stopped (camera-error) ()
  (:report (lambda (c s) (format s "Camera ~A has stopped sending." (get-camera c))))
  (:documentation "The camera, or its host, left a transfer of the stream unanswered for USBIP-WAIT's five seconds."))

(define-condition camera-picture-incomplete (camera-error) ()
  (:report (lambda (c s) (format s "Camera ~A sent no whole picture." (get-camera c))))
  (:documentation "The camera sends, but no picture arrived whole in +CAMERA-ATTEMPTS+ looks at the stream."))

(defun camera-name (device)
  "What errors call DEVICE: its product name, or its bus ID if it gives none."
  (or (usbip-device/name device) (usbip-device/bus-id device)))

;;; ---- what the camera offers

(defun camera-frame-interval (d)
  "The longest interval between pictures, in 100 ns, in D, a frame descriptor: the most light, the least data.  The
default, if D gives a range."
  (let ((count (aref d 25)))
    (if (zerop count)
        (little-endian-u32 d 21)
        (let next ((k 0) (longest 0))
          (if (= k count) longest (next (+ k 1) (max longest (little-endian-u32 d (+ 26 (* 4 k))))))))))

(defun camera-modes (configuration)
  "The sizes of motion JPEG in CONFIGURATION, a camera's descriptors, in order: ((width height) . camera-mode) for
each."
  (let next ((descriptors (usb-descriptors configuration))
             (kind nil) (interface 0) (setting 0)    ; the interface being described: :control, :streaming or NIL
             (version #x100) (jpeg nil)              ; and the index of the format, if it is motion JPEG
             (sizes '()) (alternates '()) (bulk nil))
    (if (endp descriptors)
        (let ((alternates (reverse alternates)))
          (mapcar (lambda (size)
                    (destructuring-bind (width height interface format frame interval) size
                      (cons (list width height)
                            (make-camera-mode interface format frame interval version alternates bulk))))
                  (reverse sizes)))
        (let* ((d (first descriptors)) (type (aref d 1)) (subtype (if (> (length d) 2) (aref d 2) 0)))
          (flet ((on (&key (version version) (jpeg jpeg) (sizes sizes) (alternates alternates) (bulk bulk))
                   (next (rest descriptors) kind interface setting version jpeg sizes alternates bulk)))
            (cond ((= type 4)
                   (next (rest descriptors)
                         (and (= (aref d 5) 14) (case (aref d 6) (1 :control) (2 :streaming)))
                         (aref d 2) (aref d 3) version nil sizes alternates bulk))
                  ((and (eq kind :control) (= type #x24) (= subtype 1)) (on :version (u16 d 3)))
                  ((not (eq kind :streaming)) (on))
                  ((and (= type #x24) (= subtype 6)) (on :jpeg (aref d 3)))
                  ((and (= type #x24) (member subtype '(4 16))) (on :jpeg nil))
                  ((and (= type #x24) (= subtype 7) jpeg)
                   (on :sizes (cons (list (u16 d 5) (u16 d 7) interface jpeg (aref d 3) (camera-frame-interval d)) sizes)))
                  ((and (= type 5) (= (logand (aref d 3) 3) 2) (logbitp 7 (aref d 2))) (on :bulk (aref d 2)))
                  ((and (= type 5) (plusp setting) (= (logand (aref d 3) 3) 1))
                   ;; at high speed bits 11-12 are the further packets in each 125 us
                   (let ((size (u16 d 4)))
                     (on :alternates (cons (list setting (aref d 2) (* (ldb (byte 11 0) size) (+ 1 (ldb (byte 2 11) size))))
                                           alternates))))
                  ((and (= type #x30) alternates (= setting (first (first alternates))))
                   ;; a SuperSpeed endpoint's companion gives the bytes in each 125 us
                   (destructuring-bind ((setting endpoint bytes) . others) alternates
                     (declare (ignore bytes))
                     (on :alternates (cons (list setting endpoint (u16 d 4)) others))))
                  (t (on))))))))

(defun camera-find-mode (device width height)
  "DEVICE's CAMERA-MODE for motion JPEG of WIDTH by HEIGHT; a CAMERA-SIZE-UNSUPPORTED error if it has none."
  (let ((modes (camera-modes (usbip-device/configuration device))))
    (or (cdr (assoc (list width height) modes :test #'equal))
        (error 'camera-size-unsupported :camera (camera-name device) :width width :height height
                                        :sizes (mapcar #'car modes)))))

(defun camera-choose-alternate (alternates payload)
  "Of ALTERNATES, (setting endpoint bytes), the smallest that holds the PAYLOAD bytes a camera wants to send in a
packet, or else the largest, but none above +CAMERA-PACKET-LIMIT+; NIL if all are."
  (flet ((size (alternate)
           (destructuring-bind (setting endpoint bytes) alternate
             (declare (ignore setting endpoint))
             bytes)))
    (let ((usable (sort (remove-if (lambda (a) (> (size a) +camera-packet-limit+)) (copy-list alternates))
                        #'< :key #'size)))
      (or (find-if (lambda (a) (>= (size a) payload)) usable)
          (first (last usable))))))

;;; ---- the stream

(defun camera-negotiate (device mode)
  "Agrees with DEVICE on MODE (probe and commit); the most bytes it will then send in a payload."
  (let* ((version (camera-mode/version mode)) (interface (camera-mode/interface mode))
         (size (cond ((< version #x110) 26) ((< version #x150) 34) (t 48)))
         (wish (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref wish 0) 1                                                ; bmHint: keep the interval
          (aref wish 2) (camera-mode/format mode) (aref wish 3) (camera-mode/frame mode))
    (put-u32 wish 4 (camera-mode/interval mode))
    (usbip-control device #x21 1 #x100 interface size :data wish)         ; SET_CUR, the probe
    (let ((offer (usbip-control device #xA1 #x81 #x100 interface size)))  ; GET_CUR
      ;; SET_CUR, the commit.  The Elgato 4K X offers 26 bytes where its version has 48
      (usbip-control device #x21 1 #x200 interface (length offer) :data offer)
      (little-endian-u32 offer 22))))

(defun camera-answer (device number)
  "Waits for the answer to DEVICE's transfer NUMBER: (data status packets), as USBIP-WAIT returns them, or a
CAMERA-STOPPED error."
  (multiple-value-bind (data status packets) (usbip-wait device number)
    (unless data (error 'camera-stopped :camera (camera-name device)))
    (list data status packets)))

(defun camera-take-back (device numbers)
  "Takes back DEVICE's transfers NUMBERS, if DEVICE is still there, so that no answer comes for which nobody waits."
  (handler-case (apply #'usbip-cancel device numbers) (error () nil)))

(defun call-with-camera-transfer (device endpoint bytes receiver)
  "Asks DEVICE's isochronous ENDPOINT for one transfer of the stream, in packets of up to BYTES, and calls RECEIVER with
a thunk that waits for it, CAMERA-ANSWER.  RECEIVER may start others before it calls the thunk, so that several
are under way.  If RECEIVER is left, in whatever way, before the transfer was answered, it is taken back.
RECEIVER's value."
  (let ((number (usbip-submit device endpoint (* bytes +camera-packets+)
                              :packets (make-list +camera-packets+ :initial-element bytes)))
        (answered? nil))
    (unwind-protect
         (funcall receiver (lambda () (prog1 (camera-answer device number) (setq answered? t))))
      (unless answered? (camera-take-back device (list number))))))

(defun camera-receive (device endpoint bytes)
  "120 ms of the stream from DEVICE's isochronous ENDPOINT, in packets of up to BYTES: CAMERA-ANSWER's value for each
transfer, in order.  All are asked for before the first is awaited."
  (let next ((left +camera-transfers+) (answers '()))
    (if (zerop left)
        (mapcar #'funcall (reverse answers))
        (call-with-camera-transfer device endpoint bytes
          (lambda (answer) (next (- left 1) (cons answer answers)))))))

(defun call-with-camera-stream (device endpoint length receiver)
  "Keeps +CAMERA-BULK-BYTES+ of transfers of up to LENGTH bytes from DEVICE's bulk ENDPOINT under way, and calls RECEIVER
with a thunk that waits for the oldest, a round of them, CAMERA-ANSWER's value for each, and asks for as many
again.  When RECEIVER is left, in whatever way, those still under way are taken back.  RECEIVER's value."
  (let* ((count (max 4 (ceiling +camera-bulk-bytes+ length)))
         (round (min +camera-round+ (floor count 4)))
         (under-way '()))                                     ; their numbers, the oldest first
    (flet ((ask (count) (setq under-way (append under-way (usbip-submit-many device endpoint length count)))))
      (unwind-protect
           (progn
             (ask count)
             (funcall receiver
                      (lambda ()
                        (let ((answers (mapcar (lambda (number) (camera-answer device number))
                                               (subseq under-way 0 round))))
                          (setq under-way (nthcdr round under-way))
                          (ask round)
                          answers))))
        (camera-take-back device under-way)))))

(defun camera-payloads (received)
  "The payloads in RECEIVED, CAMERA-ANSWER's value for each of some transfers, in order: (data start end good?) for each
that is not empty.  An isochronous transfer has one in each packet, and a bulk transfer is one."
  (mapcan (lambda (transfer)
            (destructuring-bind (data status packets) transfer
              (let next ((packets (or packets (list (list (length data) status)))) (start 0) (payloads '()))
                (if (endp packets)
                    (nreverse payloads)
                    (destructuring-bind (length status) (first packets)
                      (next (rest packets) (+ start length)
                            (if (< length 2)
                                payloads
                                (cons (list data start (+ start length) (zerop status)) payloads))))))))
          received))

(defun camera-join (pieces)
  "The JPEG that PIECES make up, (data start end) of each, the last first, without what pads it; NIL if they are not
a whole one."
  (let* ((size (fold-left (lambda (sum piece)
                            (destructuring-bind (data from to) piece
                              (declare (ignore data))
                              (+ sum (- to from))))
                          0 pieces))
         (picture (make-array size :element-type '(unsigned-byte 8))))
    (fold-left (lambda (end piece)
                 (destructuring-bind (data from to) piece
                   (let ((start (- end (- to from))))
                     (replace picture data :start1 start :start2 from :end2 to)
                     start)))
               size pieces)
    (let ((end (+ 1 (or (position 0 picture :test-not #'eql :from-end t) -1))))
      (and (> end 4)
           (= (aref picture 0) #xFF) (= (aref picture 1) #xD8)                    ; start of image
           (= (aref picture (- end 2)) #xFF) (= (aref picture (- end 1)) #xD9)    ; end of image
           (if (= end size) picture (subseq picture 0 end))))))

(defun camera-picture (payloads)
  "The first picture that is whole in PAYLOADS, from CAMERA-PAYLOADS, or NIL."
  ;; PIECES is :LOST until a picture is known to begin, since the stream is joined in the middle of one
  (let next ((payloads payloads) (id nil) (pieces :lost))
    (when payloads
      (destructuring-bind (data start end good?) (first payloads)
        (let* ((flags (aref data (+ start 1)))
               (new-id (logand flags 1))
               (piece (list data (min end (+ start (aref data start))) end))
               (pieces (cond ((or (not good?) (logbitp 6 flags)) :lost)            ; an error
                             ((and id (/= id new-id)) (list piece))                ; the next picture
                             ((eq pieces :lost) :lost)
                             (t (cons piece pieces)))))
          (if (logbitp 1 flags)                                                    ; the end of a picture
              (or (and (consp pieces) (camera-join pieces))
                  (next (rest payloads) new-id '()))
              (next (rest payloads) new-id pieces)))))))

(defun camera-take-isochronous (device mode payload)
  "A picture from DEVICE, which agreed to MODE and wants to send PAYLOAD bytes in a packet, a JPEG's octets.  What nobody
asks for in time is lost, so 120 ms are asked for at once, when the exposure has settled."
  (let ((interface (camera-mode/interface mode)))
    (destructuring-bind (setting endpoint bytes)
        (or (camera-choose-alternate (camera-mode/alternates mode) payload)
            (error 'camera-setting-unsupported :camera (camera-name device)))
      (unwind-protect
           (progn
             (usbip-control device 1 11 setting interface 0)                       ; SET_INTERFACE: send
             (sleep +camera-warm-up+)
             (let next ((left +camera-attempts+))
               (cond ((zerop left) (error 'camera-picture-incomplete :camera (camera-name device)))
                     ((camera-picture (camera-payloads (camera-receive device endpoint bytes))))
                     (t (next (- left 1))))))
        (handler-case (usbip-control device 1 11 0 interface 0) (error () nil))))))   ; stop

(defun camera-take-bulk (device mode payload)
  "A picture from DEVICE, which agreed to MODE and sends up to PAYLOAD bytes in a transfer, a JPEG's octets.  The first
pictures, black or broken while the device locks on to its signal, are read and thrown away: if they were left
until it has, they would still be the next to come, or it would have stopped."
  (let* ((endpoint (camera-mode/bulk-endpoint mode))
         (length (* 1024 (max 1 (ceiling payload 1024))))
         (warm (+ (get-internal-real-time) (* +camera-warm-up+ internal-time-units-per-second)))
         (deadline (+ warm (* +camera-patience+ internal-time-units-per-second))))
    (unwind-protect
         (call-with-camera-stream device endpoint length
           (lambda (receive)
             (let next ((payloads '()))
               (let* ((begun (get-internal-real-time))
                      (payloads (append payloads (camera-payloads (funcall receive)))))
                 (cond ((< begun warm) (next '()))
                       ((camera-picture payloads))
                       ((> begun deadline) (error 'camera-picture-incomplete :camera (camera-name device)))
                       (t (next payloads)))))))
      (handler-case (usbip-control device 2 1 0 endpoint 0) (error () nil)))))   ; CLEAR_FEATURE(ENDPOINT_HALT): stop

(defun camera-take (device width height)
  "A picture of WIDTH by HEIGHT from DEVICE, a JPEG's octets."
  (let* ((mode (camera-find-mode device width height))
         (payload (camera-negotiate device mode)))
    (if (camera-mode/bulk-endpoint mode)
        (camera-take-bulk device mode payload)
        (camera-take-isochronous device mode payload))))

(defun camera-snapshot (&key name (width 1280) (height 720) host (port +usbip-port+))
  "A picture taken now by the USB camera or capture card NAME (as for USBIP-ATTACH; NIL: the only one), WIDTH by HEIGHT:
the octets of a JPEG file.  It takes a few seconds, most of them the camera's, to set its exposure.  A camera that is not
attached is attached from HOST, by default the gateway, for the picture only, so that the host's programs can
use it otherwise.  A camera that fails to give the picture is a CAMERA-ERROR; one that cannot be attached is an
error of USBIP-ATTACH's."
  (check-type width (integer 1 65535))     ; as wide as a frame descriptor's fields
  (check-type height (integer 1 65535))
  (flet ((ready? (device)
           (and (usbip-names? name (usbip-device-plist device))
                (find '(14 2) (usbip-interfaces (usbip-device/configuration device))
                      :test (lambda (video interface) (equal video (subseq interface 0 2))))
                (eq (tcp-connection-state (usbip-device/connection device)) :established))))
    (call-and-resignal
     (lambda ()
       (call-with-mutex *camera-lock*
         (lambda ()
           (let ((attached (find-if #'ready? *usbip-devices*)))
             (if attached
                 (camera-take attached width height)
                 (let ((device (usbip-connect name (or host (usbip-default-host)) port)))
                   (unwind-protect (camera-take device width height)
                     (usbip-disconnect device)))))))))))

(import '(camera-snapshot camera-error camera-size-unsupported camera-setting-unsupported camera-stopped
          camera-picture-incomplete)
        "COMMON-LISP-USER")
