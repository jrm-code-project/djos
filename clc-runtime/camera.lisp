;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;; camera.lisp: a picture from a USB camera (USB video class), through a device usbip.lisp attached
;;; (DECISIONS.md D212; DRIVERS.md 8).
;;;
;;; CAMERA-SNAPSHOT asks the camera for motion JPEG, whose every picture is a JPEG file, so nothing is
;;; decoded or encoded here.  It agrees on a size and rate with the video streaming interface (probe and
;;; commit), selects the alternate setting whose isochronous endpoint sends, gives the camera time to set
;;; its exposure, and then asks for 120 ms of the stream at once, queued on the host, so that how fast
;;; DJOS reads it does not matter.  From that it takes the first picture that arrived whole.
;;;
;;; Each packet is a payload: a header (its length, then flags) and a piece of a picture.  A flag that
;;; changes with every picture, and one on a picture's last payload, tell where pictures begin.

(defconstant +camera-warm-up+ 3/2 "Seconds from the stream's start until a camera's exposure has settled (measured: 1.5).")
(defconstant +camera-transfers+ 10 "Isochronous transfers asked for at once.")
(defconstant +camera-packets+ 96 "Packets of 125 us in each, a multiple of eight, as the hosts' drivers want.")
(defconstant +camera-packet-limit+ 8191
  "The largest packet asked for, so that eight fit in 64 KiB.  usbipd-win passes packets on by eights, but fewer
when the next one's offset would not fit in 16 bits, and then they come back as full and hold only zeros
(measured: 9216 bytes work, 12288 and more do not).")
(defconstant +camera-attempts+ 5 "How often to look for a whole picture before giving up.")

(defvar *camera-lock* (make-mutex :name "camera") "Held while a picture is taken.")

(defstruct (camera-mode (:conc-name camera-mode/) (:predicate camera-mode?)
                        (:constructor make-camera-mode (interface format frame interval version alternates)))
  "How a camera sends motion JPEG of one size."
  (interface nil :read-only t)             ; the video streaming interface's number
  (format nil :read-only t) (frame nil :read-only t)   ; the format's and the size's indices
  (interval nil :read-only t)              ; the time between pictures, in 100 ns
  (version nil :read-only t)               ; bcdUVC
  (alternates nil :read-only t))           ; (setting endpoint bytes-per-packet) of each that sends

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
             (sizes '()) (alternates '()))
    (if (endp descriptors)
        (let ((alternates (reverse alternates)))
          (mapcar (lambda (size)
                    (destructuring-bind (width height interface format frame interval) size
                      (cons (list width height)
                            (make-camera-mode interface format frame interval version alternates))))
                  (reverse sizes)))
        (let* ((d (first descriptors)) (type (aref d 1)) (subtype (if (> (length d) 2) (aref d 2) 0)))
          (flet ((on (&key (version version) (jpeg jpeg) (sizes sizes) (alternates alternates))
                   (next (rest descriptors) kind interface setting version jpeg sizes alternates)))
            (cond ((= type 4)
                   (next (rest descriptors)
                         (and (= (aref d 5) 14) (case (aref d 6) (1 :control) (2 :streaming)))
                         (aref d 2) (aref d 3) version nil sizes alternates))
                  ((and (eq kind :control) (= type #x24) (= subtype 1)) (on :version (u16 d 3)))
                  ((not (eq kind :streaming)) (on))
                  ((and (= type #x24) (= subtype 6)) (on :jpeg (aref d 3)))
                  ((and (= type #x24) (member subtype '(4 16))) (on :jpeg nil))
                  ((and (= type #x24) (= subtype 7) jpeg)
                   (on :sizes (cons (list (u16 d 5) (u16 d 7) interface jpeg (aref d 3) (camera-frame-interval d)) sizes)))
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
  "Agrees with DEVICE on MODE (probe and commit); the most bytes it will then send in a packet."
  (let* ((version (camera-mode/version mode)) (interface (camera-mode/interface mode))
         (size (cond ((< version #x110) 26) ((< version #x150) 34) (t 48)))
         (wish (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref wish 0) 1                                                ; bmHint: keep the interval
          (aref wish 2) (camera-mode/format mode) (aref wish 3) (camera-mode/frame mode))
    (put-u32 wish 4 (camera-mode/interval mode))
    (usbip-control device #x21 1 #x100 interface size :data wish)         ; SET_CUR, the probe
    (let ((offer (usbip-control device #xA1 #x81 #x100 interface size)))  ; GET_CUR
      (usbip-control device #x21 1 #x200 interface size :data offer)      ; SET_CUR, the commit
      (little-endian-u32 offer 22))))

(defun call-with-camera-transfer (device endpoint bytes receiver)
  "Asks DEVICE's ENDPOINT for one transfer of the stream, in packets of up to BYTES, and calls RECEIVER with a thunk that
waits for it: (data packets), as USBIP-WAIT returns them, or a CAMERA-STOPPED error.  RECEIVER may start others
before it calls the thunk, so that several are under way.  If RECEIVER is left, in whatever way, before the
transfer was answered, it is taken back, so that no answer comes for which nobody waits.  RECEIVER's value."
  (let ((number (usbip-submit device endpoint (* bytes +camera-packets+)
                              :packets (make-list +camera-packets+ :initial-element bytes)))
        (answered? nil))
    (unwind-protect
         (funcall receiver
                  (lambda ()
                    (multiple-value-bind (data status packets) (usbip-wait device number)
                      (declare (ignore status))
                      (unless data (error 'camera-stopped :camera (camera-name device)))
                      (setq answered? t)
                      (list data packets))))
      (unless answered?
        (handler-case (usbip-cancel device number) (error () nil))))))

(defun camera-receive (device endpoint bytes)
  "120 ms of the stream from DEVICE's ENDPOINT, in packets of up to BYTES: (data packets) of each transfer, in order,
as USBIP-WAIT returns them.  All are asked for before the first is awaited."
  (let next ((left +camera-transfers+) (answers '()))
    (if (zerop left)
        (mapcar #'funcall (reverse answers))
        (call-with-camera-transfer device endpoint bytes
          (lambda (answer) (next (- left 1) (cons answer answers)))))))

(defun camera-payloads (received)
  "The payloads in RECEIVED, CAMERA-RECEIVE's value, in order: (data start end good?) for each packet that is not
empty."
  (mapcan (lambda (transfer)
            (destructuring-bind (data packets) transfer
              (let next ((packets packets) (start 0) (payloads '()))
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

(defun camera-take (device width height)
  "A picture of WIDTH by HEIGHT from DEVICE, a JPEG's octets."
  (let* ((mode (camera-find-mode device width height))
         (interface (camera-mode/interface mode)))
    (destructuring-bind (setting endpoint bytes)
        (or (camera-choose-alternate (camera-mode/alternates mode) (camera-negotiate device mode))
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

(defun camera-snapshot (&key name (width 1280) (height 720) host (port +usbip-port+))
  "A picture taken now by the USB camera NAME (as for USBIP-ATTACH; NIL: the only one), WIDTH by HEIGHT: the octets
of a JPEG file.  It takes a few seconds, most of them the camera's, to set its exposure.  A camera that is not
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
