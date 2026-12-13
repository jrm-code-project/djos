;;; mouse.lisp - the PS/2 mouse (D124): the i8042's aux port, its 3-byte packets, a pointer
;;;
;;; MOUSE-START enables the aux port and the mouse's reports; a thread drains the i8042 a hundred
;;; times a second (%I8042-DRAIN, streams.lisp, which the console's reader shares), and each packet
;;; moves the pointer within the screen's bounds and calls the hooks with its position and buttons.

(in-package "DJOS-SYSTEM")

(defstruct (%mouse (:constructor %make-mouse (width height)) (:copier nil))
  width height
  (x 0) (y 0)
  (buttons 0)                           ; bit 0 left, 1 right, 2 middle
  (packet (make-array 3 :initial-element 0))
  (count 0)                             ; bytes of the packet so far
  (packets 0)                           ; packets taken
  (hooks '())                           ; functions of x, y and buttons, called at each packet
  (run (list t))                        ; its car goes NIL to stop the thread
  (thread nil))

(defvar %*mouse* nil "The PS/2 mouse, once MOUSE-START found one.")

(defun %i8042-write (port byte)
  "Writes BYTE to PORT (#x64 a command, #x60 data) once the input buffer is empty; true if it was."
  (when (%i8042-wait 1 nil) (%io-out8 port byte) t))

(defun %i8042-reply (aux)
  "The next byte from the aux port (AUX) or the controller, or NIL after a while; keyboard bytes
meanwhile are queued for the console."
  (dotimes (i 200000 nil)
    (let ((status (%io-in8 #x64)))
      (when (logtest status 1)
        (let ((byte (%io-in8 #x60)))
          (if (or (not aux) (logtest status #x20))
              (return byte)
              (when (< (length %*ps2-keys*) 64) (setq %*ps2-keys* (append %*ps2-keys* (list byte))))))))))

(defun %mouse-command (byte)
  "Sends BYTE to the mouse; true when it answers ACK (#xFA)."
  (and (%i8042-write #x64 #xD4) (%i8042-write #x60 byte) (eql (%i8042-reply t) #xFA)))

(defun %mouse-enable ()
  ;; the aux port on, its clock on and its interrupt off in the command byte, then the mouse's
  ;; defaults and its reports.  The caller holds the i8042.
  (and (/= (%io-in8 #x64) #xFF)
       (%i8042-write #x64 #xA8)
       (%i8042-write #x64 #x20)
       (let ((config (%i8042-reply nil)))
         (and config
              (%i8042-write #x64 #x60)
              (%i8042-write #x60 (logand config (lognot #x22)))))
       (%mouse-command #xF6)
       (%mouse-command #xF4)))

(defun %mouse-byte (byte)
  "One byte from the aux port: a packet's, in order; a first byte without bit 3 is skipped (resync)."
  (let ((m %*mouse*))
    (when (and m (or (> (%mouse-count m) 0) (logbitp 3 byte)))
      (setf (aref (%mouse-packet m) (%mouse-count m)) byte)
      (when (= (incf (%mouse-count m)) 3)
        (setf (%mouse-count m) 0)
        (%mouse-packet-done m)))))

(defun %mouse-packet-done (m)
  (let* ((p (%mouse-packet m)) (flags (aref p 0))
         (dx (if (logbitp 6 flags) 0 (- (aref p 1) (if (logbitp 4 flags) 256 0))))
         (dy (if (logbitp 7 flags) 0 (- (aref p 2) (if (logbitp 5 flags) 256 0)))))
    (incf (%mouse-packets m))
    (setf (%mouse-x m) (max 0 (min (1- (%mouse-width m)) (+ (%mouse-x m) dx)))
          (%mouse-y m) (max 0 (min (1- (%mouse-height m)) (- (%mouse-y m) dy)))   ; PS/2's y goes up
          (%mouse-buttons m) (logand flags 7))
    (dolist (hook (%mouse-hooks m))
      (ignore-errors (funcall hook (%mouse-x m) (%mouse-y m) (%mouse-buttons m))))))

(defun mouse-start (&key (width (let ((fb (framebuffer))) (if fb (framebuffer-width fb) 640)))
                         (height (let ((fb (framebuffer))) (if fb (framebuffer-height fb) 480))))
  "Starts the PS/2 mouse, its pointer at the middle of a WIDTH x HEIGHT screen (by default the
framebuffer's): true if there is one (or it was started already)."
  (or %*mouse*
      (when (/= (%io-in8 #x64) #xFF)
        ;; hold the i8042 while it is set up, so the console's reader takes no reply
        (do () ((eql (%swap-car-fixnum %*i8042-busy* 1) 0)) (thread-yield))
        (let ((ok (unwind-protect (%mouse-enable) (%swap-car-fixnum %*i8042-busy* 0))))
          (when ok
            (let ((m (%make-mouse width height)))
              (setf (%mouse-x m) (floor width 2) (%mouse-y m) (floor height 2))
              (setq %*mouse* m %*ps2-aux-byte* #'%mouse-byte)
              (let ((run (%mouse-run m)))
                (setf (%mouse-thread m)
                      (make-thread (lambda () (do () ((not (car run))) (%i8042-drain) (sleep 1/100)))
                                   :name "PS/2 mouse")))
              t))))))

(defun mouse-stop ()
  "Stops the mouse's thread; the aux port's bytes are dropped again."
  (let ((m %*mouse*))
    (when m
      (setf (car (%mouse-run m)) nil)
      (join-thread (%mouse-thread m) :default nil)
      (setq %*mouse* nil %*ps2-aux-byte* nil)
      t)))

(defun mouse-position ()
  "The pointer's X and Y, the buttons down (bit 0 left, 1 right, 2 middle) and the packets taken; NIL
without a mouse."
  (let ((m %*mouse*))
    (and m (values (%mouse-x m) (%mouse-y m) (%mouse-buttons m) (%mouse-packets m)))))

(defun add-mouse-hook (function)
  "Calls FUNCTION with the pointer's x, y and buttons at each of the mouse's packets."
  (let ((m %*mouse*))
    (when m (pushnew function (%mouse-hooks m)) function)))

(defun remove-mouse-hook (function)
  (let ((m %*mouse*))
    (when m (setf (%mouse-hooks m) (remove function (%mouse-hooks m))) t)))

(import '(mouse-start mouse-stop mouse-position add-mouse-hook remove-mouse-hook) "COMMON-LISP-USER")
