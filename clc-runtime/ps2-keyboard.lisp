;;; -*- mode: lisp; -*-
;;; The scan-code set 1 decoder (D125).  The PS/2 keyboard (the i8042 translates to set 1), the Hyper-V
;;; synthetic keyboard (its make codes and E0/E1 flags are set 1's) and the USB keyboard (its usages
;;; are mapped to set 1, xhci.lisp) all send set 1; SCANCODE-DECODE turns each byte into a key
;;; transition of the keystate and returns the key event it makes, if any.  The bytes: #xE0 prefixes an
;;; extended key, #xE1 the Pause sequence (E1 1D 45, then E1 9D C5 that carries no event), bit 7 marks a
;;; break code.
;;;
;;; Portable (see keyboard-events.lisp).

(in-package "DJOS-SYSTEM")

(defvar *scancode-prefix* 0
  "The decoder's place in a multi-byte sequence (boot state): 0 none, 1 after E0, 2 after E1,
3 after E1 1D, 4 after E1 9D.")

(defvar *keyboard-hook* nil
  "NIL, or a function of (keystate key-id index make? event) given each key's transition, a modifier's too, after the
KEYSTATE has it: INDEX is the key's in KEYSTATE/KEYS, EVENT the key event it makes or NIL.  True when it took the
transition, which the console then does not get (win32-input.lisp, D198; boot state).  Text without a key, which a
hypervisor types, comes with the KEY-ID :TEXT and the index 0.")

(defun keyboard-event-left (ks key-id index make? event)
  "EVENT, unless *KEYBOARD-HOOK* takes the transition: then NIL."
  (if (and *keyboard-hook* (funcall *keyboard-hook* ks key-id index make? event)) nil event))

(defun scancode-key-transition (ks code extended?)
  "Applies the set 1 byte CODE (a make code, or a break code with bit 7 set), after E0 when
EXTENDED?, to the keystate KS; returns the key event, or NIL."
  (let ((key-id (set1-key-id (logand code #x7F) extended?))
        (index (+ (logand code #x7F) (if extended? 128 0)))
        (make? (not (logtest code #x80))))
    (and key-id
         (progn
           (keystate-note-key ks index make?)
           (keyboard-event-left ks key-id index make? (process-key-transition ks key-id make?))))))

(defun scancode-decode (ks code)
  "Feeds the set 1 byte CODE to the decoder's state and the keystate KS; returns the key event that
completes, or NIL (a prefix, a modifier, a key the tables lack).  The Pause key has no break code,
so it is a press and release together: the press is returned and the release is lost."
  (let ((prefix *scancode-prefix*))
    (setq *scancode-prefix* 0)
    (cond ((= prefix 0)
           (cond ((= code #xE0) (setq *scancode-prefix* 1) nil)
                 ((= code #xE1) (setq *scancode-prefix* 2) nil)
                 (t (scancode-key-transition ks code nil))))
          ((= prefix 1)
           (scancode-key-transition ks code t))
          ((= prefix 2)
           (setq *scancode-prefix* (if (= code #x1D) 3 4))
           nil)
          ((= prefix 3)
           (if (= code #x45) (process-key-transition ks :pause t) nil))
          (t nil))))
