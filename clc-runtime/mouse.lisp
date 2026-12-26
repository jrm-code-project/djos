;;; -*- mode: lisp; -*-
;;; mouse.lisp - one pointer from PS/2 relative packets (D124) or Hyper-V absolute reports (D127)
;;;
;;; One thread waits on the VMBus channel, or for the i8042's IRQ 12 (D174) and then drains the
;;; controller (I8042-DRAIN, streams.lisp, which the console's reader shares).

(in-package "DJOS-SYSTEM")

(defstruct (mouse (:conc-name mouse/) (:predicate mouse?) (:constructor make-mouse (width height)) (:copier nil))
  "Pointer state shared by the mouse reader and its hooks: bounded pixel coordinates, a button
mask and a packet count. The PS/2 decoder also keeps its partial three-byte packet here."
  (width nil :read-only t) (height nil :read-only t)
  (x 0) (y 0)
  (buttons 0)                           ; bit 0 left, 1 right, 2 middle
  (packet (make-array 3 :initial-element 0) :read-only t)
  (count 0)                             ; bytes of the packet so far
  (packets 0)                           ; packets taken
  (hooks '())                           ; functions of x, y and buttons, called at each packet
  (run (list t) :read-only t)                        ; its car goes NIL to stop the thread
  (thread nil))

(defvar *mouse* nil "The active mouse, once MOUSE-START found one.")

(defun mouse-update (m x y buttons)
  "Count a report, clamp the pointer to the screen and notify each hook of X, Y and the three low
button bits, reporting hook errors."
  (incf (mouse/packets m))
  (setf (mouse/x m) (max 0 (min (1- (mouse/width m)) x))
        (mouse/y m) (max 0 (min (1- (mouse/height m)) y))
        (mouse/buttons m) (logand buttons 7))
  (dolist (hook (mouse/hooks m))
    (reporting-errors "a mouse hook" (funcall hook (mouse/x m) (mouse/y m) (mouse/buttons m)))))

;;; Hyper-V SynthHID 2.0 over the VMBus pipe

(defparameter +vmouse-class+ '(#x9E #xB6 #xA8 #xCF #x4A #x5B #xC0 #x4C #xB9 #x8B #x8B #xA1 #xA1 #xF3 #xF9 #x5A)
  "VMBus class GUID in wire byte order for the Hyper-V synthetic mouse offer.")
(defvar *vmouse-channel* nil "The negotiated channel, kept across MOUSE-STOP until the next boot.")

(defun vmouse-send (ch type size value)
  "Send a version request (four bytes) or device-info acknowledgement (one byte)."
  (let ((p (+ (vmbus-channel/packet ch) 16)))
    (%mem-set32 p 1)                       ; PIPE_MESSAGE_DATA
    (%mem-set32 (+ p 4) (+ 8 size))
    (%mem-set32 (+ p 8) type)
    (%mem-set32 (+ p 12) size)
    (%mem-set32 (+ p 16) value)
    (%mem-set32 (+ p 20) 0)
    (vmbus-send ch 6 16 (+ 16 size))))

(defun vmouse-read (ch)
  "Return the next SynthHID type, body address and byte count, or NIL for an empty ring.
The body is valid until the next read. Skip completions and incomplete pipe messages."
  (let ((p (+ (vmbus-channel/packet ch) #.djos-constants:+hw-page-bytes+)))
    (let next ()
      (case (vmbus-read ch)
        (0 nil)
        (6 (let* ((offset (* 8 (%mem-ref16 (+ p 2))))
                  (available (- (* 8 (%mem-ref16 (+ p 4))) offset))
                  (pipe (+ p offset)))
             (if (and (>= offset 16) (>= available 16) (= (%mem-ref32 pipe) 1)
                      (<= (+ 8 (%mem-ref32 (+ pipe 12))) (%mem-ref32 (+ pipe 4)) (- available 8)))
                 (values (%mem-ref32 (+ pipe 8)) (+ pipe 16) (%mem-ref32 (+ pipe 12)))
                 (next))))
        (otherwise (next))))))

(defun vmouse-negotiate (ch)
  "Request SynthHID 2.0 and acknowledge device information after approval. Return CH on success
or NIL on failure or timeout."
  (let ((deadline (+ (get-internal-real-time) (* 2 internal-time-units-per-second)))
        (in (channel-in ch)))
    (and (vmouse-send ch 0 4 #x20000)
         (let poll ((approved nil))
           (when (< (get-internal-real-time) deadline)
             (let ((seen (%mem-ref32 in)))
               (multiple-value-bind (type body size) (vmouse-read ch)
                 (case type
                   (1 (and (>= size 5) (= (%mem-ref32 body) #x20000)
                           (plusp (%mem-ref8 (+ body 4))) (poll t)))
                   (2 (and approved (>= size 41) (vmouse-send ch 3 1 0) ch))
                   (otherwise (unless type (%wait-word in seen 10)) (poll approved))))))))))

(defun vmouse-open ()
  "Discard stale input on the cached channel, or open and negotiate a synthetic mouse offer.
Return the channel or NIL."
  (or (when *vmouse-channel*
        ;; A stopped mouse still gets reports. Don't replay old clicks on restart.
        (let ((in (channel-in *vmouse-channel*)))
          (%mem-set32 (+ in 4) (%mem-ref32 in))
          (mfence))
        *vmouse-channel*)
      (when (vmbus-start)
        (let* ((offer (find-if (lambda (o) (and (equal (first o) +vmouse-class+) (zerop (fourth o))))
                               *hv-offers*))
               (rings (and offer (hv-open (second offer)))))
          (when rings
            (setq *vmouse-channel*
                  (vmouse-negotiate (make-vmbus-channel (second offer) (third offer) rings))))))))

(defun vmouse-run (m ch)
  "Read SynthHID reports from CH until stopped, scaling absolute axes (0..32767) to screen
coordinates and updating buttons. Ignore the wheel delta."
  (let ((in (channel-in ch)))
    (let next ()
      (when (car (mouse/run m))
        (let ((seen (%mem-ref32 in)))
          (multiple-value-bind (type body size) (vmouse-read ch)
            (cond ((null type) (%wait-word in seen 10))
                  ((and (= type 4) (= size 7))
                   (mouse-update m (ash (* (%mem-ref16 (+ body 1)) (mouse/width m)) -15)
                                    (ash (* (%mem-ref16 (+ body 3)) (mouse/height m)) -15)
                                    (%mem-ref8 body))))))
        (next)))))

;;; PS/2

(defun i8042-write (port byte)
  "Writes BYTE to PORT (#x64 a command, #x60 data) once the input buffer is empty; true if it was."
  (when (i8042-wait 1 nil) (%io-out8 port byte) t))

(defun i8042-reply (aux)
  "The next byte from the aux port (AUX) or the controller, or NIL after a while; keyboard bytes
meanwhile are queued for the console."
  (dotimes (i 200000 nil)
    (let ((status (%io-in8 #x64)))
      (when (logtest status 1)
        (let ((byte (%io-in8 #x60)))
          (if (or (not aux) (logtest status #x20))
              (return byte)
              (when (< (length *ps2-keys*) 64) (setq *ps2-keys* (append *ps2-keys* (list byte))))))))))

(defun mouse-command (byte)
  "Sends BYTE to the mouse; true when it answers ACK (#xFA)."
  (and (i8042-write #x64 #xD4) (i8042-write #x60 byte) (eql (i8042-reply t) #xFA)))

(defvar *mouse-vector* 0
  "The interrupt vector IRQ 12 counts on, kept across MOUSE-STOP until the next boot; 0 if none.")

(defun mouse-interrupts-start ()
  "Route ISA IRQ 12 through the MADT to a vector of the mouse's own (D174). Return the vector, or 0
if there is no scheduler, vector or I/O APIC: the mouse is then polled."
  (when (zerop *mouse-vector*)
    (let ((vector (if (madt) (allocate-vector) 0)))
      (when (and (plusp vector) (route-isa-irq 12 vector)) (setq *mouse-vector* vector))))
  *mouse-vector*)

(defun i8042-hold-keyboard ()
  "Have the keyboard keep its bytes until the command byte is written again without bit 4, and queue those that already
came for the console: a key typed meanwhile must not pass for the controller's answer (D198)."
  (i8042-write #x64 #xAD)
  (dotimes (i 64)
    (let ((status (%io-in8 #x64)))
      (unless (logtest status 1) (return))
      (let ((byte (%io-in8 #x60)))
        (when (and (not (logtest status #x20)) (< (length *ps2-keys*) 64)) (setq *ps2-keys* (append *ps2-keys* (list byte)))))))
  t)

(defun mouse-enable (interrupts?)
  "Enable the i8042 auxiliary clock, with IRQ 12 if INTERRUPTS?, reset mouse defaults and enable
reporting. Return true on success."
  ;; the aux port on, its clock and the keyboard's (bits 5 and 4 clear) and its interrupt (bit 1) in the command byte, then the
  ;; mouse's defaults and its reports.  The caller holds the i8042.
  (and (/= (%io-in8 #x64) #xFF)
       (i8042-write #x64 #xA8)
       (i8042-hold-keyboard)
       (i8042-write #x64 #x20)
       (let ((config (i8042-reply nil)))
         (and config
              (i8042-write #x64 #x60)
              (i8042-write #x60 (logior (logand config (lognot #x32)) (if interrupts? 2 0)))))
       (mouse-command #xF6)
       (mouse-command #xF4)))

(defun mouse-byte (byte)
  "One byte from the aux port: a packet's, in order; a first byte without bit 3 is skipped (resync)."
  (let ((m *mouse*))
    (when (and m (or (> (mouse/count m) 0) (logbitp 3 byte)))
      (setf (aref (mouse/packet m) (mouse/count m)) byte)
      (when (= (incf (mouse/count m)) 3)
        (setf (mouse/count m) 0)
        (mouse-packet-done m)))))

(defun mouse-packet-done (m)
  "Apply the completed PS/2 packet's signed deltas and buttons to M, reversing Y and ignoring
motion on each overflowing axis."
  (let* ((p (mouse/packet m)) (flags (aref p 0))
         (dx (if (logbitp 6 flags) 0 (- (aref p 1) (if (logbitp 4 flags) 256 0))))
         (dy (if (logbitp 7 flags) 0 (- (aref p 2) (if (logbitp 5 flags) 256 0)))))
    (mouse-update m (+ (mouse/x m) dx) (- (mouse/y m) dy) flags)))   ; PS/2's y goes up

(defun ps2-mouse-start ()
  "Take exclusive access to a present i8042 while enabling the mouse, releasing it even on error."
  (when (/= (%io-in8 #x64) #xFF)
    ;; Hold the i8042 so the console's reader takes no reply.
    (let acquire ()
      (unless (eql (%swap-car-fixnum *i8042-busy* 1) 0) (thread-yield) (acquire)))
    (unwind-protect (mouse-enable (plusp (mouse-interrupts-start))) (%swap-car-fixnum *i8042-busy* 0))))

(defun ps2-mouse-run (m)
  "Drain the i8042 whenever IRQ 12 counts, until stopped. The raw handler only counts (D47), so the
bytes are read and the hooks run here. The wait ends after 100 ticks to see a stop, and in case an
edge was lost; without an interrupt the i8042 is polled a hundred times a second."
  (let* ((vector *mouse-vector*) (word (interrupt-counter-address vector)))
    (let next ()
      (when (car (mouse/run m))
        (let ((seen (%mem-ref32 word)))           ; before the drain, so a later byte ends the wait
          (cond ((not (i8042-drain)) (thread-yield))
                ((plusp vector) (%wait-word word seen 100))
                (t (sleep 1/100))))
        (next)))))

(defun mouse-start (&key (width (let ((fb (framebuffer))) (if fb (framebuffer/width fb) 640)))
                         (height (let ((fb (framebuffer))) (if fb (framebuffer/height fb) 480))))
  "Starts the Hyper-V or PS/2 mouse, its pointer at the middle of a WIDTH x HEIGHT screen (by default the
framebuffer's): true if there is one (or it was started already)."
  (or *mouse*
      (let ((ch (reporting-errors "opening the Hyper-V mouse" (vmouse-open))))
        (when (or ch (ps2-mouse-start))
          (let ((m (make-mouse width height)))
            (setf (mouse/x m) (floor width 2) (mouse/y m) (floor height 2))
            (setq *mouse* m)
            (unless ch (setq *ps2-aux-byte* #'mouse-byte))
            (setf (mouse/thread m)
                  (if ch
                      (make-thread (lambda () (vmouse-run m ch)) :name "Hyper-V mouse")
                      (make-thread (lambda () (ps2-mouse-run m)) :name "PS/2 mouse")))
            t)))))

(defun mouse-stop ()
  "Stops the mouse's thread; the aux port's bytes are dropped again."
  (let ((m *mouse*))
    (when m
      (setf (car (mouse/run m)) nil)
      (join-thread (mouse/thread m) :default nil)
      (setq *mouse* nil *ps2-aux-byte* nil)
      t)))

(defun mouse-position ()
  "The pointer's X and Y, the buttons down (bit 0 left, 1 right, 2 middle) and the packets taken; NIL
without a mouse."
  (let ((m *mouse*))
    (and m (values (mouse/x m) (mouse/y m) (mouse/buttons m) (mouse/packets m)))))

(defun add-mouse-hook (function)
  "Calls FUNCTION with the pointer's x, y and buttons at each of the mouse's packets."
  (let ((m *mouse*))
    (when m (setf (mouse/hooks m) (adjoin function (mouse/hooks m))) function)))

(defun remove-mouse-hook (function)
  "Remove FUNCTION from the active mouse's report hooks. Return T if a mouse is active, NIL
otherwise."
  (let ((m *mouse*))
    (when m (setf (mouse/hooks m) (remove function (mouse/hooks m))) t)))

(export '(mouse-start mouse-stop mouse-position add-mouse-hook remove-mouse-hook) "DJOS-SYSTEM")
(import '(mouse-start mouse-stop mouse-position add-mouse-hook remove-mouse-hook) "COMMON-LISP-USER")
