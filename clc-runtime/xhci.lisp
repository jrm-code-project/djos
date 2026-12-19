;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;; xhci.lisp: USB through an xHCI controller, and boot-protocol HID keyboards on it (DECISIONS.md
;;; D106; DRIVERS.md 8; STRATEGY.md M9).
;;;
;;; USB-START takes the first xHCI controller (PCI class 0C0330) from the firmware (USB Legacy
;;; Support), resets it and gives it a device context array, scratchpad pages, a command ring and
;;; one event ring, all in the DMA pool.  The controller runs polled: no interrupter is enabled, and
;;; the event ring is read when a caller waits for a command or a transfer, or when the console polls
;;; its input (INPUT-POLL calls *USB-INPUT-POLL* every time it looks for a byte, at least every 10
;;; ticks while a reader waits).
;;;
;;; Every root port with a device connected is reset (a USB 2 port; a USB 3 port enables itself), and
;;; the device gets a slot: Enable Slot, Address Device, its device descriptor (EP0's packet size put
;;; right with Evaluate Context) and its first configuration, which is set.  An interface of class 3
;;; (HID), subclass 1 (boot) is put in the boot protocol with idle 0; for a keyboard (protocol 1), its
;;; interrupt-IN endpoint is configured and kept filled with 8-byte transfers.  A keyboard's report is
;;; turned into scan-code set 1 make and break codes for streams.lisp's SCANCODE-CHAR, so a USB
;;; keyboard types like the PS/2 one (same layouts, Shift, Ctrl, Caps Lock).  Not yet: hubs, mice,
;;; report protocol, hot plug, interrupts.

(defvar *xhci* nil "The started xHCI controller (XHCI), or NIL.")

;; TRB types (xHCI 6.4.6)
(defconstant +trb-normal+ 1 "xHCI TRB type for a normal transfer, used for keyboard interrupt-IN reports.")
(defconstant +trb-setup+ 2 "xHCI TRB type carrying the eight-byte setup packet of a control transfer.")
(defconstant +trb-data+ 3 "xHCI TRB type for the optional data stage of a control transfer.")
(defconstant +trb-status+ 4 "xHCI TRB type for the final status handshake of a control transfer.")
(defconstant +trb-link+ 6 "xHCI TRB type linking ring segments; the driver links back to the start and toggles cycle.")
(defconstant +trb-enable-slot+ 9 "xHCI command TRB type requesting a device slot from the controller.")
(defconstant +trb-address-device+ 11 "xHCI command TRB type assigning a USB address and setting up endpoint zero.")
(defconstant +trb-configure-endpoint+ 12 "xHCI command TRB type applying endpoint and hub configuration changes.")
(defconstant +trb-evaluate-context+ 13 "xHCI command TRB type used to update endpoint zero's maximum packet size.")
(defconstant +trb-transfer-event+ 32 "xHCI event TRB type reporting a transfer's status and residual byte count.")
(defconstant +trb-command-completion+ 33 "xHCI event TRB type reporting the result of a command ring entry.")

(defconstant +xhci-ring-trbs+ 64 "TRBs in a command or transfer ring, its Link TRB included.")
(defconstant +xhci-event-trbs+ 256 "TRBs in the event ring's one segment.")

(defstruct (xhci (:conc-name xhci/) (:predicate xhci?)
                 (:constructor make-xhci (name registers operational runtime doorbells context-bytes max-ports)))
  "A polled USB controller with mapped register banks, device contexts and command and event
rings. Unclaimed command and transfer results are kept separately for their callers."
  (name nil :read-only t) (registers nil :read-only t) (operational nil :read-only t)
  (runtime nil :read-only t) (doorbells nil :read-only t)
  (context-bytes nil :read-only t)         ; 32, or 64 when HCCPARAMS1.CSZ is set
  (max-ports nil :read-only t)
  (dcbaa 0)
  (command-ring nil)    ; the command ring (XRING)
  (events 0) (event-index 0) (event-cycle 1)
  (completions '())     ; command completion events not yet claimed: (trb-address code slot)
  (transfers '())       ; transfer events not yet claimed: (trb-address code remaining slot endpoint)
  (devices '()))        ; USB devices assigned an address

(defstruct (xring (:conc-name xring/) (:predicate xring?) (:constructor make-xring (base)))
  "Producer state for an xHCI command or transfer ring: DMA base, next TRB index and cycle bit
to publish, inverted on each wrap."
  (base nil :read-only t) (index 0) (cycle 1))

(defstruct (usb-device (:conc-name usb-device/)
                       (:predicate usb-device?) (:constructor make-usb-device (port slot speed)))
  "An xHCI device slot and its path from the root port through any hubs, with DMA contexts,
endpoint zero's transfer ring and the interfaces found during enumeration."
  (port nil :read-only t)                  ; the root hub port the device is reached through
  (slot nil :read-only t) (speed nil :read-only t)
  (route 0)             ; the route string: a hub port number per tier below the root port (xHCI 8.9)
  (depth 0)             ; hubs between the device and its root port
  (parent nil) (hub-port 0)   ; the hub it is on and its port there (NIL on a root port)
  (tt-slot 0) (tt-port 0)     ; for a low- or full-speed device behind a high-speed hub: that hub's slot and port
  (hub-ports 0)         ; a hub's downstream ports (0: not a hub)
  (ttt 0) (mtt nil)     ; a high-speed hub's TT think time and whether it has one TT per port
  (protocol 0)          ; bDeviceProtocol
  (input 0) (output 0)  ; the input and device contexts
  (ep0 nil)             ; EP0's transfer ring
  (buffer 0)            ; a DMA page for control transfers
  vendor product class
  (interfaces '())      ; (class subclass protocol number) of each interface
  (keyboard nil))       ; a USB-KEYBOARD, if it is one

(defstruct (usb-keyboard (:conc-name usb-keyboard/) (:predicate usb-keyboard?)
                         (:constructor make-usb-keyboard (device endpoint ring reports)))
  "A boot-protocol keyboard's interrupt-IN ring and eight-byte report buffers. The previous
report identifies key transitions, which go to the keyboards' decoder as scan codes (SCANCODE-FEED)."
  (device nil :read-only t)
  (endpoint nil :read-only t)              ; the interrupt-IN endpoint's DCI
  (ring nil :read-only t)                  ; its transfer ring
  (reports nil :read-only t)               ; a DMA page: 8 bytes per TRB of the ring
  (last (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
  (keys 0))             ; reports taken

(defun xhci-dma (bytes)
  "Allocate BYTES for controller DMA and return the address, signalling an error if the pool is
exhausted."
  (let ((address (%dma-allocate bytes)))
    (when (zerop address) (error "The DMA pool is exhausted."))
    address))

(defun %xhci-ref64 (address)
  "The 64-bit word at ADDRESS, read as two 32-bit halves (system.lisp's %MEM-SET64 writes them so, the
low half first, as xHCI's 64-bit registers take)."
  (+ (%mem-ref32 address) (ash (%mem-ref32 (+ address 4)) 32)))

;;; ---- rings

(defun xring-new ()
  "A producer ring: +XHCI-RING-TRBS+ - 1 TRBs and a Link TRB back to the start that toggles the cycle."
  (let* ((base (xhci-dma 4096))
         (link (+ base (* 16 (- +xhci-ring-trbs+ 1)))))
    (%mem-set64 link base)
    (%mem-set32 (+ link 12) (logior (ash +trb-link+ 10) 2))   ; Toggle Cycle; cycle 0: not yet the HC's
    (make-xring base)))

(defun %xring-push (ring parameter status control)
  "Writes a TRB (CONTROL without its cycle bit) at RING's enqueue point; its address."
  (let* ((index (xring/index ring))
         (trb (+ (xring/base ring) (* 16 index))))
    (%mem-set64 trb parameter)
    (%mem-set32 (+ trb 8) status)
    (mfence)
    (%mem-set32 (+ trb 12) (logior control (xring/cycle ring)))
    (let ((next (+ index 1)))
      (when (= next (- +xhci-ring-trbs+ 1))
        ;; the Link TRB goes to the HC with this cycle, and the cycle toggles
        (let ((link (+ (xring/base ring) (* 16 next))))
          (%mem-set32 (+ link 12) (logior (logand (%mem-ref32 (+ link 12)) (lognot 1)) (xring/cycle ring))))
        (setf (xring/cycle ring) (logxor (xring/cycle ring) 1))
        (setq next 0))
      (setf (xring/index ring) next))
    trb))

(defun %xhci-ring-doorbell (x slot target)
  "Fence pending writes before notifying TARGET through SLOT's doorbell on controller X."
  (mfence)
  (%mem-set32 (+ (xhci/doorbells x) (* 4 slot)) target))

;;; ---- events

(defun xhci-poll-events (x)
  "Takes every event the controller has written: command completions and transfer events are kept
for their waiters, a keyboard's reports are decoded at once, port changes are dropped."
  (let ((taken 0))
    (do () (nil)
      (let* ((trb (+ (xhci/events x) (* 16 (xhci/event-index x))))
             (control (%mem-ref32 (+ trb 12))))
        (unless (= (logand control 1) (xhci/event-cycle x)) (return))
        (let ((type (ldb (byte 6 10) control))
              (parameter (%xhci-ref64 trb))
              (status (%mem-ref32 (+ trb 8))))
          (cond ((= type +trb-command-completion+)
                 (setf (xhci/completions x)
                       (append (xhci/completions x) (list (list parameter (ldb (byte 8 24) status) (ldb (byte 8 24) control))))))
                ((= type +trb-transfer-event+)
                 (let* ((slot (ldb (byte 8 24) control)) (endpoint (ldb (byte 5 16) control))
                        (device (find slot (xhci/devices x) :key #'usb-device/slot))
                        (keyboard (and device (usb-device/keyboard device))))
                   (if (and keyboard (= endpoint (usb-keyboard/endpoint keyboard)))
                       (usb-keyboard-report x keyboard parameter (ldb (byte 8 24) status) (ldb (byte 24 0) status))
                       (setf (xhci/transfers x)
                             (append (xhci/transfers x)
                                     (list (list parameter (ldb (byte 8 24) status) (ldb (byte 24 0) status) slot endpoint)))))))))
        (incf taken)
        (let ((next (+ (xhci/event-index x) 1)))
          (when (= next +xhci-event-trbs+)
            (setq next 0)
            (setf (xhci/event-cycle x) (logxor (xhci/event-cycle x) 1)))
          (setf (xhci/event-index x) next))))
    (when (plusp taken)
      ;; the dequeue pointer, Event Handler Busy cleared
      (%mem-set64 (+ (xhci/runtime x) #x20 #x18)
                   (logior (+ (xhci/events x) (* 16 (xhci/event-index x))) 8)))
    taken))

(defun xhci-await (x what trb &key (timeout 2000))
  "Waits for the command completion (WHAT :COMMAND) or transfer event (:TRANSFER) of the TRB at
address TRB; its entry, or NIL after TIMEOUT milliseconds."
  (let ((deadline (+ (get-internal-real-time) timeout)))
    (do () (nil)
      (xhci-poll-events x)
      (let* ((place (if (eq what :command) (xhci/completions x) (xhci/transfers x)))
             (entry (find trb place :key #'first)))
        (when entry
          (if (eq what :command)
              (setf (xhci/completions x) (remove entry (xhci/completions x)))
              (setf (xhci/transfers x) (remove entry (xhci/transfers x))))
          (return entry)))
      (when (> (get-internal-real-time) deadline) (return nil))
      (thread-yield))))

(defun xhci-command (x parameter control)
  "Runs a command TRB; its completion code and slot ID (values), or an error when it does not complete."
  (let ((trb (%xring-push (xhci/command-ring x) parameter 0 control)))
    (%xhci-ring-doorbell x 0 0)
    (let ((entry (xhci-await x :command trb)))
      (unless entry (error "~A: command ~D did not complete." (xhci/name x) (ldb (byte 6 10) control)))
      (values (second entry) (third entry)))))

;;; ---- control transfers

(defun usb-control (x device request-type request value index length &optional data)
  "A control transfer on DEVICE's EP0: the setup packet, a data stage of LENGTH bytes (in DEVICE's
buffer; DATA, octets, sent for an OUT request), the status stage; the bytes received for an IN
request (an octet vector), else T.  An error if it fails."
  (let* ((ring (usb-device/ep0 device))
         (in (logbitp 7 request-type))
         (buffer (usb-device/buffer device))
         (setup (logior request-type (ash request 8) (ash value 16) (ash index 32) (ash length 48))))
    (when (and data (not in))
      (dotimes (i length) (%mem-set8 (+ buffer i) (aref data i))))
    ;; Setup: immediate data; TRT 3 IN, 2 OUT, 0 none
    (%xring-push ring setup 8 (logior (ash +trb-setup+ 10) (ash 1 6)
                                      (ash (cond ((zerop length) 0) (in 3) (t 2)) 16)))
    (when (plusp length)
      (%xring-push ring buffer length (logior (ash +trb-data+ 10) (if in (ash 1 16) 0))))
    ;; Status: the other direction (IN when there is no data stage), IOC
    (let ((trb (%xring-push ring 0 0 (logior (ash +trb-status+ 10) (ash 1 5)
                                              (if (and in (plusp length)) 0 (ash 1 16))))))
      (%xhci-ring-doorbell x (usb-device/slot device) 1)
      (let ((entry (xhci-await x :transfer trb)))
        (unless (and entry (member (second entry) '(1 13)))     ; Success, Short Packet
          (error "~A: control request ~D on port ~D failed (~A)." (xhci/name x) request
                 (usb-device/port device) (if entry (second entry) "no answer")))
        (if (and in (plusp length))
            (let ((bytes (make-array length :element-type '(unsigned-byte 8))))
              (dotimes (i length bytes) (setf (aref bytes i) (%mem-ref8 (+ buffer i)))))
            t)))))

;;; ---- contexts (xHCI 6.2)

(defun xhci-input-context (x device)
  "The address of the input control context of DEVICE's input context, cleared."
  (let ((input (usb-device/input device)))
    (dotimes (i (* 33 (floor (xhci/context-bytes x) 4))) (%mem-set32 (+ input (* 4 i)) 0))
    input))

(defun xhci-context (x base n)
  "The address of context N (0 the slot, DCI after it) of the input context at BASE (whose first
context is the input control context)."
  (+ base (* (xhci/context-bytes x) (+ n 1))))

(defun xhci-slot-context (x device input entries)
  "Fill INPUT's slot context with DEVICE's routing, speed, hub and transaction translator fields
and the context entry count ENTRIES."
  (let ((slot (xhci-context x input 0)))
    (%mem-set32 slot (logior (usb-device/route device) (ash (usb-device/speed device) 20)
                             (if (usb-device/mtt device) (ash 1 25) 0)
                             (if (plusp (usb-device/hub-ports device)) (ash 1 26) 0)
                             (ash entries 27)))
    (%mem-set32 (+ slot 4) (logior (ash (usb-device/port device) 16) (ash (usb-device/hub-ports device) 24)))
    (%mem-set32 (+ slot 8) (logior (usb-device/tt-slot device) (ash (usb-device/tt-port device) 8)
                                   (ash (usb-device/ttt device) 16)))))

(defun xhci-endpoint-context (x input dci type max-packet ring &key (interval 0) (average 8))
  "Initialize endpoint DCI in INPUT with the transfer type, packet limit, timing, transfer ring
and average TRB length."
  (let ((ep (xhci-context x input dci)))
    (%mem-set32 ep (ash interval 16))
    (%mem-set32 (+ ep 4) (logior (ash 3 1) (ash type 3) (ash max-packet 16)))  ; CErr 3
    (%mem-set64 (+ ep 8) (logior (xring/base ring) 1))                         ; DCS 1
    (%mem-set32 (+ ep 16) (logior average (ash (if (= type 7) max-packet 0) 16)))))

(defun usb-default-max-packet (speed)
  "Choose the initial endpoint zero packet limit in bytes for the xHCI speed code, before reading
the device descriptor."
  (case speed (2 8) (1 8) (3 64) (t 512)))       ; low, full, high, super

;;; ---- enumeration

(defun xhci-port-register (x port)
  "Return the PORTSC register address for the one-based root port PORT on X."
  (+ (xhci/operational x) #x400 (* 16 (- port 1))))

(defun xhci-port-reset (x port)
  "Resets PORT if it is not enabled yet; true once it is enabled."
  (let ((register (xhci-port-register x port)))
    (unless (logbitp 1 (%mem-ref32 register))
      ;; keep the RW bits, write 1 to PR, 0 to PED and the change bits
      (%mem-set32 register (logior (logand (%mem-ref32 register) #x0E00C3E0) (ash 1 4)))
      (let ((deadline (+ (get-internal-real-time) 500)))
        (do () ((or (logbitp 21 (%mem-ref32 register)) (> (get-internal-real-time) deadline))))))
    ;; clear the change bits
    (%mem-set32 register (logior (logand (%mem-ref32 register) #x0E00C3E0) #x00FE0000))
    (logbitp 1 (%mem-ref32 register))))

(defun usb-address (x port &key parent hub-port speed)
  "Gives the device on root port PORT, or on port HUB-PORT of the hub PARENT (at SPEED, from the hub's
port status), a slot and an address and reads its descriptors; the USB-DEVICE."
  (let ((speed (or speed (ldb (byte 4 10) (%mem-ref32 (xhci-port-register x port))))))
    (multiple-value-bind (code slot) (xhci-command x 0 (ash +trb-enable-slot+ 10))
      (unless (= code 1) (error "~A: Enable Slot failed (~D)." (xhci/name x) code))
      (let ((device (make-usb-device port slot speed)))
        (when parent
          (setf (usb-device/parent device) parent
                (usb-device/hub-port device) hub-port
                (usb-device/route device) (logior (usb-device/route parent)
                                                   (ash (min hub-port 15) (* 4 (usb-device/depth parent))))
                (usb-device/depth device) (+ (usb-device/depth parent) 1))
          ;; a low- or full-speed device is reached through the nearest high-speed hub's TT
          (when (member speed '(1 2))
            (if (= (usb-device/speed parent) 3)
                (setf (usb-device/tt-slot device) (usb-device/slot parent)
                      (usb-device/tt-port device) hub-port)
                (setf (usb-device/tt-slot device) (usb-device/tt-slot parent)
                      (usb-device/tt-port device) (usb-device/tt-port parent)))))
        (setf (usb-device/input device) (xhci-dma 4096)
              (usb-device/output device) (xhci-dma 4096)
              (usb-device/ep0 device) (xring-new)
              (usb-device/buffer device) (xhci-dma 4096))
        (%mem-set64 (+ (xhci/dcbaa x) (* 8 slot)) (usb-device/output device))
        (let ((input (xhci-input-context x device)))
          (%mem-set32 (+ input 4) 3)                     ; add the slot and EP0
          (xhci-slot-context x device input 1)
          (xhci-endpoint-context x input 1 4 (usb-default-max-packet speed) (usb-device/ep0 device))
          (let ((code (xhci-command x input (logior (ash +trb-address-device+ 10) (ash slot 24)))))
            (unless (= code 1) (error "~A: Address Device on port ~D failed (~D)." (xhci/name x) port code))))
        (setf (xhci/devices x) (cons device (xhci/devices x)))
        ;; EP0's packet size is the descriptor's; the first 8 bytes always fit
        (let* ((head (usb-control x device #x80 6 #x100 0 8))
               (size (if (>= speed 4) (ash 1 (aref head 7)) (aref head 7))))
          (unless (= size (usb-default-max-packet speed))
            (let ((input (xhci-input-context x device)))
              (%mem-set32 (+ input 4) 2)                 ; EP0
              (xhci-endpoint-context x input 1 4 size (usb-device/ep0 device))
              (xhci-command x input (logior (ash +trb-evaluate-context+ 10) (ash slot 24))))))
        (let ((d (usb-control x device #x80 6 #x100 0 18)))
          (setf (usb-device/class device) (aref d 4)
                (usb-device/protocol device) (aref d 6)
                (usb-device/vendor device) (logior (aref d 8) (ash (aref d 9) 8))
                (usb-device/product device) (logior (aref d 10) (ash (aref d 11) 8))))
        device))))

(defun usb-configure (x device)
  "Reads DEVICE's first configuration, sets it, and starts a boot keyboard among its interfaces."
  (let* ((head (usb-control x device #x80 6 #x200 0 9))
         (total (min 4096 (logior (aref head 2) (ash (aref head 3) 8))))
         (c (usb-control x device #x80 6 #x200 0 total))
         (interface nil) (keyboard-endpoint nil))
    (do ((i 0 (+ i (max 2 (aref c i))))) ((>= (+ i 1) total))
      (let ((type (aref c (+ i 1))))
        (cond ((and (= type 4) (<= (+ i 9) total))
               (setq interface (list (aref c (+ i 5)) (aref c (+ i 6)) (aref c (+ i 7)) (aref c (+ i 2))))
               (setf (usb-device/interfaces device) (append (usb-device/interfaces device) (list interface))))
              ((and (= type 5) (<= (+ i 7) total) interface
                    (equal (subseq interface 0 3) '(3 1 1)) (null keyboard-endpoint)
                    (logbitp 7 (aref c (+ i 2))) (= (logand (aref c (+ i 3)) 3) 3))
               (setq keyboard-endpoint (list (logand (aref c (+ i 2)) 15)
                                             (logand (logior (aref c (+ i 4)) (ash (aref c (+ i 5)) 8)) #x7FF)
                                             (aref c (+ i 6)) (fourth interface)))))))
    (usb-control x device 0 9 (aref c 5) 0 0)            ; SET_CONFIGURATION
    (when keyboard-endpoint
      (destructuring-bind (number max-packet binterval interface-number) keyboard-endpoint
        (usb-control x device #x21 #x0B 0 interface-number 0)   ; SET_PROTOCOL: boot
        (handler-case (usb-control x device #x21 #x0A 0 interface-number 0)   ; SET_IDLE 0 (may stall)
          (error () nil))
        (let* ((dci (+ (* 2 number) 1))
               (ring (xring-new))
               (interval (if (>= (usb-device/speed device) 3)
                             (max 0 (min 15 (- binterval 1)))
                             (max 3 (min 10 (- (integer-length (* 8 (max 1 binterval))) 1)))))
               (input (xhci-input-context x device)))
          (%mem-set32 (+ input 4) (logior 1 (ash 1 dci)))
          (xhci-slot-context x device input dci)
          (xhci-endpoint-context x input dci 7 max-packet ring :interval interval :average max-packet)
          (let ((code (xhci-command x input (logior (ash +trb-configure-endpoint+ 10) (ash (usb-device/slot device) 24)))))
            (unless (= code 1) (error "~A: Configure Endpoint failed (~D)." (xhci/name x) code)))
          (let ((keyboard (make-usb-keyboard device dci ring (xhci-dma 4096))))
            (setf (usb-device/keyboard device) keyboard)
            ;; the ring kept full of 8-byte transfers
            (dotimes (k (- +xhci-ring-trbs+ 2)) (usb-keyboard-queue keyboard))
            (%xhci-ring-doorbell x (usb-device/slot device) dci)))))
    device))

;;; ---- hubs (USB 2.0 11.24; xHCI 4.6.6)

(defun usb-wait (milliseconds)
  "Yield to other threads during a USB settling delay of MILLISECONDS."
  (let ((deadline (+ (get-internal-real-time) milliseconds)))
    (do () ((> (get-internal-real-time) deadline)) (thread-yield))))

(defun usb-hub-port-status (x hub port)
  "PORT's wPortStatus, with wPortChange in bits 16-31."
  (let ((b (usb-control x hub #xA3 0 0 port 4)))
    (logior (aref b 0) (ash (aref b 1) 8) (ash (aref b 2) 16) (ash (aref b 3) 24))))

(defun usb-hub-port-reset (x hub port)
  "Resets the hub's PORT; the xHCI speed of the device there once it is enabled, else NIL."
  (usb-control x hub #x23 3 4 port 0)                    ; SET_FEATURE PORT_RESET
  (let ((deadline (+ (get-internal-real-time) 500)) (status 0))
    (do () ((or (logbitp 20 (setq status (usb-hub-port-status x hub port)))   ; C_PORT_RESET
                (> (get-internal-real-time) deadline)))
      (usb-wait 10))
    (usb-control x hub #x23 1 20 port 0)                 ; CLEAR_FEATURE C_PORT_RESET
    (usb-control x hub #x23 1 16 port 0)                 ; CLEAR_FEATURE C_PORT_CONNECTION
    (usb-wait 20)                                         ; reset recovery
    (and (logbitp 1 status)                                ; enabled
         (cond ((logbitp 9 status) 2) ((logbitp 10 status) 3) (t 1)))))

(defun usb-hub-start (x hub)
  "Tells the controller HUB is a hub, powers its ports and enumerates the devices on them."
  (let* ((d (usb-control x hub #xA0 6 #x2900 0 9))      ; the hub descriptor
         (ports (aref d 2))
         (characteristics (logior (aref d 3) (ash (aref d 4) 8))))
    (setf (usb-device/hub-ports hub) ports
          (usb-device/ttt hub) (if (= (usb-device/speed hub) 3) (ldb (byte 2 5) characteristics) 0)
          (usb-device/mtt hub) (and (= (usb-device/speed hub) 3) (= (usb-device/protocol hub) 2)))
    (let ((input (xhci-input-context x hub)))
      (%mem-set32 (+ input 4) 1)                           ; the slot context only
      (xhci-slot-context x hub input 1)
      (let ((code (xhci-command x input (logior (ash +trb-configure-endpoint+ 10) (ash (usb-device/slot hub) 24)))))
        (unless (= code 1) (error "~A: Configure Endpoint for a hub failed (~D)." (xhci/name x) code))))
    (do ((p 1 (+ p 1))) ((> p ports))
      (usb-control x hub #x23 3 8 p 0))                   ; SET_FEATURE PORT_POWER
    (usb-wait (+ (* 2 (aref d 5)) 100))                   ; bPwrOn2PwrGood, then connection debounce
    (do ((p 1 (+ p 1))) ((> p ports))
      (handler-case
          (when (logbitp 0 (usb-hub-port-status x hub p))  ; PORT_CONNECTION
            (let ((speed (usb-hub-port-reset x hub p)))
              (when speed
                (usb-enumerate x (usb-device/port hub) :parent hub :hub-port p :speed speed))))
        (error (e) (format t "~&DJOS: USB hub at route ~X, port ~D: ~A~%" (usb-device/route hub) p e))))
    hub))

(defun usb-enumerate (x port &key parent hub-port speed)
  "Addresses and configures the device on PORT (or on a hub's port), and, if it is a hub of at most
four tiers, the devices on its ports; the USB-DEVICE."
  (let ((device (usb-configure x (usb-address x port :parent parent :hub-port hub-port :speed speed))))
    (when (and (= (usb-device/class device) 9) (< (usb-device/depth device) 4))
      (usb-hub-start x device))
    device))

;;; ---- the keyboard

(defun usb-keyboard-queue (keyboard)
  "Queues an 8-byte interrupt-IN transfer on KEYBOARD's ring, into the report slot of its TRB."
  (let* ((ring (usb-keyboard/ring keyboard))
         (buffer (+ (usb-keyboard/reports keyboard) (* 8 (xring/index ring)))))
    (%xring-push ring buffer 8 (logior (ash +trb-normal+ 10) (ash 1 5) (ash 1 2)))))   ; IOC, ISP

(defparameter *usb-scancodes*
  (let ((v (make-array 256 :initial-element 0)))
    ;; usages 4-29: a-z
    (let ((letters '(#x1E #x30 #x2E #x20 #x12 #x21 #x22 #x23 #x17 #x24 #x25 #x26 #x32 #x31 #x18 #x19
                     #x10 #x13 #x1F #x14 #x16 #x2F #x11 #x2D #x15 #x2C)))
      (dotimes (i 26) (setf (svref v (+ 4 i)) (nth i letters))))
    ;; 30-39: 1-9, 0
    (dotimes (i 10) (setf (svref v (+ 30 i)) (+ 2 i)))
    (let ((others '((#x28 . #x1C) (#x29 . #x01) (#x2A . #x0E) (#x2B . #x0F) (#x2C . #x39) (#x2D . #x0C)
                    (#x2E . #x0D) (#x2F . #x1A) (#x30 . #x1B) (#x31 . #x2B) (#x32 . #x2B) (#x33 . #x27)
                    (#x34 . #x28) (#x35 . #x29) (#x36 . #x33) (#x37 . #x34) (#x38 . #x35) (#x39 . #x3A)
                    (#x64 . #x56) (#x58 . #x11C))))       ; keypad Enter: E0 1C
      (dolist (o others) (setf (svref v (car o)) (cdr o))))
    v)
  "HID keyboard usages (page 7) to scan-code set 1 make codes (#x100: after an E0 prefix), 0 for none.")

(defparameter *usb-modifier-scancodes* '(#x1D #x2A #x38 0 #x11D #x36 #x138 0)
  "The make codes of the boot report's modifier bits: left Ctrl, Shift, Alt, GUI, then the right ones.")

(defun usb-keyboard-feed (keyboard make break)
  "Feeds a make code (BREAK false) or its break code to SCANCODE-FEED, which queues the key event."
  (declare (ignore keyboard))
  (unless (zerop make)
    (when (logtest make #x100) (scancode-feed #xE0))
    (scancode-feed (logior (logand make #xFF) (if break #x80 0)))))

(defun usb-keyboard-report (x keyboard trb code remaining)
  "Takes the report of the transfer at TRB (its 8 bytes are in the report slot of the TRB's index):
modifier changes and keys released, then keys pressed, as make and break codes; then queues the
transfer again."
  (declare (ignore remaining))
  (when (member code '(1 13))                           ; Success, Short Packet
    (let* ((offset (* 8 (floor (- trb (xring/base (usb-keyboard/ring keyboard))) 16)))
           (now (make-array 8 :element-type '(unsigned-byte 8)))
           (last (usb-keyboard/last keyboard)))
      (dotimes (i 8) (setf (aref now i) (%mem-ref8 (+ (usb-keyboard/reports keyboard) offset i))))
      (unless (= (aref now 2) 1)                        ; ErrorRollOver: too many keys, ignored
        (incf (usb-keyboard/keys keyboard))
        (dotimes (bit 8)
          (let ((was (logbitp bit (aref last 0))) (is (logbitp bit (aref now 0))))
            (unless (eq was is)
              (usb-keyboard-feed keyboard (nth bit *usb-modifier-scancodes*) was))))
        (do ((i 2 (+ i 1))) ((>= i 8))
          (let ((key (aref last i)))
            (unless (or (zerop key) (find key now :start 2))
              (usb-keyboard-feed keyboard (svref *usb-scancodes* key) t))))
        (do ((i 2 (+ i 1))) ((>= i 8))
          (let ((key (aref now i)))
            (unless (or (zerop key) (find key last :start 2))
              (usb-keyboard-feed keyboard (svref *usb-scancodes* key) nil))))
        (setf (usb-keyboard/last keyboard) now))))
  (usb-keyboard-queue keyboard)
  (%xhci-ring-doorbell x (usb-device/slot (usb-keyboard/device keyboard)) (usb-keyboard/endpoint keyboard)))

(defun usb-input-poll ()
  "Polls the controller's events, which have the USB keyboards' reports feed their keys to
SCANCODE-FEED (streams.lisp INPUT-PUMP); returns -1."
  (let ((x *xhci*))
    (when x (xhci-poll-events x))
    -1))

;;; ---- the controller

(defun xhci-functions ()
  "The xHCI functions: class 0C, subclass 03, programming interface 30."
  (remove-if-not (lambda (f) (destructuring-bind (bus device function id) f
                               (declare (ignore id))
                               (= (ash (pci-read32 bus device function 8) -8) #x0C0330)))
                 (pci-functions)))

(defun xhci-take-ownership (registers)
  "Takes the controller from the firmware (USB Legacy Support capability, xHCI 7.1): sets the OS
semaphore, waits up to a second for the BIOS one to clear, and turns its SMIs off."
  (let ((offset (* 4 (ldb (byte 16 16) (%mem-ref32 (+ registers #x10))))))
    (do () ((zerop offset))
      (let* ((cap (+ registers offset)) (header (%mem-ref32 cap)))
        (when (= (logand header #xFF) 1)
          (%mem-set32 cap (logior header (ash 1 24)))
          (let ((deadline (+ (get-internal-real-time) 1000)))
            (do () ((or (not (logbitp 16 (%mem-ref32 cap))) (> (get-internal-real-time) deadline)))))
          (%mem-set32 (+ cap 4) (logand (%mem-ref32 (+ cap 4)) #xE0000000))   ; SMI enables off, RW1C kept
          (return))
        (let ((next (ldb (byte 8 8) header)))
          (setq offset (if (zerop next) 0 (+ offset (* 4 next)))))))))

(defun xhci-attach (bus device function)
  "Starts the xHCI controller: the XHCI, or a string saying why not."
  ;; memory decoding and bus mastering, INTx off
  (pci-write32 bus device function 4 (logior (logand (pci-read32 bus device function 4) #xFFFF) 6 #x400))
  (let* ((registers (%map-mmio (pci-bar bus device function 0) #x10000))
         (caplength (%mem-ref8 registers))
         (params1 (%mem-ref32 (+ registers 4)))
         (params2 (%mem-ref32 (+ registers 8)))
         (hcc (%mem-ref32 (+ registers #x10)))
         (x (make-xhci (format nil "xHCI at ~D:~D.~D" bus device function)
                        registers (+ registers caplength)
                        (+ registers (logand (%mem-ref32 (+ registers #x18)) (lognot #x1F)))
                        (+ registers (logand (%mem-ref32 (+ registers #x14)) (lognot 3)))
                        (if (logbitp 2 hcc) 64 32)
                        (ldb (byte 8 24) params1)))
         (op (xhci/operational x))
         (slots (ldb (byte 8 0) params1)))
    (xhci-take-ownership registers)
    ;; stop, then reset
    (%mem-set32 op (logand (%mem-ref32 op) (lognot 1)))
    (let ((deadline (+ (get-internal-real-time) 1000)))
      (do () ((or (logbitp 0 (%mem-ref32 (+ op 4))) (> (get-internal-real-time) deadline)))))
    (%mem-set32 op (ash 1 1))
    (let ((deadline (+ (get-internal-real-time) 1000)))
      (do () ((or (and (not (logbitp 1 (%mem-ref32 op))) (not (logbitp 11 (%mem-ref32 (+ op 4)))))
                  (> (get-internal-real-time) deadline)))))
    (when (or (logbitp 1 (%mem-ref32 op)) (logbitp 11 (%mem-ref32 (+ op 4))))
      (return-from xhci-attach "the reset did not finish"))
    (%mem-set32 (+ op #x38) slots)                       ; CONFIG: MaxSlotsEn
    ;; the device context array, with the scratchpad array in entry 0
    (let ((dcbaa (xhci-dma 4096))
          (scratchpads (logior (ash (ldb (byte 5 21) params2) 5) (ldb (byte 5 27) params2))))
      (when (plusp scratchpads)
        (let ((array (xhci-dma 4096)))
          (dotimes (i scratchpads) (%mem-set64 (+ array (* 8 i)) (xhci-dma 4096)))
          (%mem-set64 dcbaa array)))
      (setf (xhci/dcbaa x) dcbaa)
      (%mem-set64 (+ op #x30) dcbaa))
    ;; the command ring
    (setf (xhci/command-ring x) (xring-new))
    (%mem-set64 (+ op #x18) (logior (xring/base (xhci/command-ring x)) 1))
    ;; the event ring: one segment; interrupter 0, interrupts off
    (let ((events (xhci-dma 4096)) (erst (xhci-dma 4096)) (ir (+ (xhci/runtime x) #x20)))
      (%mem-set64 erst events)
      (%mem-set32 (+ erst 8) +xhci-event-trbs+)
      (setf (xhci/events x) events)
      (%mem-set32 (+ ir 8) 1)                            ; ERSTSZ
      (%mem-set64 (+ ir #x18) events)                   ; ERDP
      (%mem-set64 (+ ir #x10) erst)                     ; ERSTBA
      (%mem-set32 ir 1))                                 ; IMAN: IP cleared, IE off
    ;; run
    (%mem-set32 op 1)
    (let ((deadline (+ (get-internal-real-time) 1000)))
      (do () ((or (not (logbitp 0 (%mem-ref32 (+ op 4)))) (> (get-internal-real-time) deadline)))))
    (when (logbitp 0 (%mem-ref32 (+ op 4))) (return-from xhci-attach "the controller did not start"))
    x))

(defun usb-start (&key (settle 200))
  "Starts the first xHCI controller and the devices on its root ports, waiting SETTLE milliseconds for
them to connect; USB keyboards then type on the console.  Returns the devices found (USB-DEVICES), or
NIL without a controller.  Once a controller is started, it only returns the devices."
  (when *xhci* (return-from usb-start (usb-devices)))
  (let ((f (first (xhci-functions))))
    (when f
      (destructuring-bind (bus device function id) f
        (declare (ignore id))
        (let ((x (xhci-attach bus device function)))
          (when (stringp x)
            (format t "~&DJOS: USB: ~A~%" x)
            (return-from usb-start nil))
          (setq *xhci* x)
          (let ((deadline (+ (get-internal-real-time) settle)))
            (do () ((> (get-internal-real-time) deadline)) (thread-yield)))
          (do ((port 1 (+ port 1))) ((> port (xhci/max-ports x)))
            (when (logbitp 0 (%mem-ref32 (xhci-port-register x port)))        ; CCS
              (handler-case
                  (when (xhci-port-reset x port)
                    (usb-enumerate x port))
                (error (e) (format t "~&DJOS: USB port ~D: ~A~%" port e)))))
          (setq *usb-input-poll* 'usb-input-poll)
          (let ((devices (usb-devices)))
            (format t "~&DJOS: USB: ~A, ~D port~:P, ~D device~:P~{; ~A~}~%" (xhci/name x) (xhci/max-ports x)
                    (length devices) (mapcar (lambda (d) (getf d :kind)) devices))
            devices))))))

(defun usb-devices ()
  "A plist for each USB device: :port (its root port), :route (the hub ports below it, xHCI 8.9: one
per four bits), :slot, :speed (:low :full :high :super), :vendor, :product, :interfaces ((class
subclass protocol number) ...), :kind (:hub, :keyboard, :mouse or :other) and, for a keyboard,
:reports (reports taken)."
  (let ((x *xhci*))
    (and x
         (mapcar (lambda (d)
                   (let ((k (usb-device/keyboard d)))
                     (list :port (usb-device/port d) :route (usb-device/route d) :slot (usb-device/slot d)
                           :speed (case (usb-device/speed d) (1 :full) (2 :low) (3 :high) (t :super))
                           :vendor (usb-device/vendor d) :product (usb-device/product d)
                           :interfaces (usb-device/interfaces d)
                           :kind (cond ((= (usb-device/class d) 9) :hub)
                                       (k :keyboard)
                                       ((find '(3 1 2) (usb-device/interfaces d) :test (lambda (a b) (equal a (subseq b 0 3))))
                                        :mouse)
                                       (t :other))
                           :reports (and k (usb-keyboard/keys k)))))
                 (reverse (xhci/devices x))))))

(import '(usb-start usb-devices) "COMMON-LISP-USER")
