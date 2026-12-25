;;; -*- mode: lisp; -*-
;;; The Hyper-V synthetic keyboard's channel (D54, D125): the inbound ring the VMBus code attaches
;;; (VKBD-ATTACH) and the decoder of its keystroke messages, which feed set 1 bytes to the keyboards'
;;; decoder (ps2-keyboard.lisp) through SCANCODE-FEED (streams.lisp) and text the host types as key
;;; events.

(in-package "DJOS-SYSTEM")

(defvar *vkbd-ring* 0
  "The inbound ring header of the Hyper-V synthetic keyboard's channel (VKBD-ATTACH), or 0.")

(defvar *vkbd-mask* 0 "The data bytes of *VKBD-RING* - 1 (a power of two - 1).")

(defun vkbd-attach (ring mask)
  "Has the console poll the Hyper-V synthetic keyboard's inbound RING (its header page, then MASK + 1
data bytes) from now on; returns 0."
  (setq *vkbd-mask* mask *vkbd-ring* ring)
  0)

(defun vkbd-keystroke (make info)
  "Handles a keystroke message of the synthetic keyboard (synth-kbd message 3): the 16-bit make code
MAKE and INFO, whose bits are 1 Unicode, 2 break, 4 E0, 8 E1.  A Unicode event (text the host types,
such as Msvm_Keyboard.TypeText or a paste) carries the character itself as its make code and makes a
key-down event for it; a key's make code goes to the set 1 decoder with the E0 prefix and the break
bit; the E1 (Pause) sequence is ignored."
  (let ((break? (logtest info 2)))
    (cond ((logtest info 1)
           (unless (or break? (and (>= make #xD800) (<= make #xDFFF)))
             (let ((event (keyboard-event-left (current-keystate) :text 0 t (make-key-event (code-char make)))))
               (when event (key-event-enqueue event)))))
          ((logtest info 8))
          (t (when (logtest info 4) (scancode-feed #xE0))
             (scancode-feed (logior (logand make #x7F) (if break? #x80 0)))))))

(defun vkbd-pump ()
  "Consumes the packets waiting in the inbound ring and feeds their keystrokes to the keyboards'
decoder.  A packet: type (6 = in-band data) and payload offset / 8, then length / 8 and flags, a
transaction ID; 8 trailer bytes follow it.  Every field read is a 4-byte-aligned dword, so none
straddles the end of the ring.  A keystroke payload: type 3, make code (16 bits), reserved, info
(VKBD-KEYSTROKE)."
  (let ((ring *vkbd-ring*) (mask *vkbd-mask*))
    (unless (= ring 0)
      (let ((data (+ ring 4096)))
        (flet ((field (offset) (%mem-ref32 (+ data (logand offset mask)))))
          (do () (nil)
            (let ((read (%mem-ref32 (+ ring 4))))
              (when (= read (%mem-ref32 ring)) (return nil))
              (let* ((head (field read))
                     (bytes (* 8 (logand (field (+ read 4)) #xFFFF))))
                (when (= (logand head #xFFFF) 6)
                  (let ((payload (+ read (* 8 (ash head -16)))))
                    (when (= (field payload) 3)
                      (vkbd-keystroke (logand (field (+ payload 4)) #xFFFF) (field (+ payload 8))))))
                (%mem-set32 (+ ring 4) (logand (+ read bytes 8) mask))))))))))
