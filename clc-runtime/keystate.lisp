;;; -*- mode: lisp; -*-
;;; The keyboards' state (D125): which keys are down, the modifiers and the locks, and the
;;; translation of a key transition into a key event (keyboard-events.lisp).  A driver (the PS/2
;;; decoder of ps2-keyboard.lisp, the Hyper-V and USB paths through it) names the key by a logical
;;; id, which the tables below give for a scan-code set 1 make code, and calls PROCESS-KEY-TRANSITION.
;;; Characters come from the layout tables of constants.lisp (KEYMAP-OCTETS), by the key's position,
;;; so a layout other than QWERTY (console field :KEYMAP, D84) names the same keys.
;;;
;;; Portable (see keyboard-events.lisp).

(in-package "DJOS-SYSTEM")

(defparameter *keymaps* #.(coerce (djos-constants:keymap-octets) 'simple-vector)
  "Every keyboard layout's unshifted then shifted table, 128 entries each, in the order of
*CONSOLE-KEYBOARD-LAYOUTS* (constants.lisp KEYMAP-OCTETS): a scan-code set 1 make code to a character code,
0 for none.")

(defstruct (keystate (:conc-name keystate/)
                     (:constructor make-keystate ()) (:copier nil) (:predicate keystate?))
  "What the keyboards have done so far."
  (keys (make-array 256 :initial-element 0) :read-only t)   ; 1 = down; a set 1 make code, +128 after E0
  (lshift? nil) (rshift? nil) (lctrl? nil) (rctrl? nil)
  (lalt? nil)                                  ; Meta
  (ralt? nil)                                  ; Hyper
  (lgui? nil) (rgui? nil)                      ; Super
  (menu? nil)                                  ; Hyper
  (caps-lock? nil) (num-lock? nil)
  (remap-caps-as-ctrl? nil)
  (layout 0))                                  ; the index of the layout of *KEYMAPS*

(defun keystate-shift? (ks)
  "Whether a Shift key is down in the key state KS."
  (or (keystate/lshift? ks) (keystate/rshift? ks)))

(defun keystate-ctrl? (ks)
  "Whether Ctrl is down in the key state KS: either Ctrl key, or Caps Lock where it acts as one."
  (or (keystate/lctrl? ks) (keystate/rctrl? ks)
      (and (keystate/remap-caps-as-ctrl? ks) (keystate/caps-lock? ks))))

(defun keystate-meta? (ks)
  "Whether Meta, the left Alt key, is down in the key state KS."
  (keystate/lalt? ks))

(defun keystate-hyper? (ks)
  "Whether Hyper, the right Alt or the menu key, is down in the key state KS."
  (or (keystate/ralt? ks) (keystate/menu? ks)))

(defun keystate-super? (ks)
  "Whether Super, a Windows key, is down in the key state KS."
  (or (keystate/lgui? ks) (keystate/rgui? ks)))

(defvar *keystate* nil "The keyboards' KEYSTATE, made at first use (boot state).")

(defun current-keystate ()
  "The key state of the machine's keyboard, made at its first use."
  (or *keystate* (setq *keystate* (make-keystate))))

(defun keystate-key-down? (ks index)
  "True when the physical key at INDEX (a set 1 make code, plus 128 after an E0 prefix) is down."
  (eql (svref (keystate/keys ks) index) 1))

(defun keystate-note-key (ks index make?)
  "Records the physical key at INDEX (see KEYSTATE-KEY-DOWN?) as down or up."
  (setf (svref (keystate/keys ks) index) (if make? 1 0))
  make?)

;;; ---- scan-code set 1 to logical key ids

(defun key-id-table (pairs)
  "A 128-entry vector with the id of each (make-code . id) of PAIRS."
  (let ((v (make-array 128 :initial-element nil)))
    (dolist (pair pairs v) (setf (svref v (car pair)) (cdr pair)))))

(defparameter *set1-key-ids*
  (key-id-table
   '((#x01 . :escape)
     (#x02 . :key-1) (#x03 . :key-2) (#x04 . :key-3) (#x05 . :key-4) (#x06 . :key-5)
     (#x07 . :key-6) (#x08 . :key-7) (#x09 . :key-8) (#x0A . :key-9) (#x0B . :key-0)
     (#x0C . :key-minus) (#x0D . :key-equal) (#x0E . :backspace) (#x0F . :tab)
     (#x10 . :key-q) (#x11 . :key-w) (#x12 . :key-e) (#x13 . :key-r) (#x14 . :key-t)
     (#x15 . :key-y) (#x16 . :key-u) (#x17 . :key-i) (#x18 . :key-o) (#x19 . :key-p)
     (#x1A . :key-left-bracket) (#x1B . :key-right-bracket) (#x1C . :return) (#x1D . :lctrl)
     (#x1E . :key-a) (#x1F . :key-s) (#x20 . :key-d) (#x21 . :key-f) (#x22 . :key-g)
     (#x23 . :key-h) (#x24 . :key-j) (#x25 . :key-k) (#x26 . :key-l)
     (#x27 . :key-semicolon) (#x28 . :key-apostrophe) (#x29 . :key-grave) (#x2A . :lshift)
     (#x2B . :key-backslash)
     (#x2C . :key-z) (#x2D . :key-x) (#x2E . :key-c) (#x2F . :key-v) (#x30 . :key-b)
     (#x31 . :key-n) (#x32 . :key-m) (#x33 . :key-comma) (#x34 . :key-period) (#x35 . :key-slash)
     (#x36 . :rshift) (#x37 . :key-keypad-multiply) (#x38 . :lalt) (#x39 . :key-space)
     (#x3A . :caps-lock)
     (#x3B . :f1) (#x3C . :f2) (#x3D . :f3) (#x3E . :f4) (#x3F . :f5)
     (#x40 . :f6) (#x41 . :f7) (#x42 . :f8) (#x43 . :f9) (#x44 . :f10)
     (#x45 . :num-lock) (#x46 . :scroll-lock)
     (#x47 . :keypad-7) (#x48 . :keypad-8) (#x49 . :keypad-9) (#x4A . :keypad-minus)
     (#x4B . :keypad-4) (#x4C . :keypad-5) (#x4D . :keypad-6) (#x4E . :keypad-plus)
     (#x4F . :keypad-1) (#x50 . :keypad-2) (#x51 . :keypad-3) (#x52 . :keypad-0)
     (#x53 . :keypad-period) (#x56 . :intl-backslash) (#x57 . :f11) (#x58 . :f12)))
  "The logical key of each scan-code set 1 make code (0-127), NIL for none.  The keys with a
character are :KEY-<name>, which the layout tables name by position; the others are the code
their events carry (:KEYPAD-n are NUM-LOCK dependent).")

(defparameter *set1-e0-key-ids*
  (key-id-table
   '((#x1C . :keypad-enter) (#x1D . :rctrl) (#x35 . :keypad-divide) (#x37 . :print-screen)
     (#x38 . :ralt) (#x47 . :home) (#x48 . :up) (#x49 . :page-up) (#x4B . :left) (#x4D . :right)
     (#x4F . :end) (#x50 . :down) (#x51 . :page-down) (#x52 . :insert) (#x53 . :delete)
     (#x5B . :lgui) (#x5C . :rgui) (#x5D . :menu)))
  "The same for a make code after the E0 prefix.")

(defun set1-key-id (code extended?)
  "The logical key for the scan-code set 1 make code CODE (0-127), after an E0 prefix when
EXTENDED?; NIL for none."
  (svref (if extended? *set1-e0-key-ids* *set1-key-ids*) code))

(defun character-key-scancode (key-id)
  "The make code of the key KEY-ID when its character comes from the layout tables, else NIL."
  (and (symbolp key-id)
       (let ((name (symbol-name key-id)))
         (and (> (length name) 4) (string= name "KEY-" :end1 4)))
       (position key-id *set1-key-ids*)))

(defparameter *keypad-keys*
  '((:keypad-0 #\0 :insert) (:keypad-1 #\1 :end) (:keypad-2 #\2 :down) (:keypad-3 #\3 :page-down)
    (:keypad-4 #\4 :left) (:keypad-5 #\5 :begin) (:keypad-6 #\6 :right) (:keypad-7 #\7 :home)
    (:keypad-8 #\8 :up) (:keypad-9 #\9 :page-up) (:keypad-period #\. :delete)
    (:keypad-minus #\- #\-) (:keypad-plus #\+ #\+) (:keypad-divide #\/ #\/)
    (:keypad-enter :return :return))
  "The keypad's keys: the code with Num Lock on, then with it off.")

(defun keymap-character (layout shifted? scancode)
  "The character of the key at SCANCODE in LAYOUT (an index of *KEYMAPS*), or NIL for none."
  (let ((c (svref *keymaps* (+ (* 256 layout) (if shifted? 128 0) scancode))))
    (if (eql c 0) nil (code-char c))))

(defun resolve-key-code (key-id shift? caps? &optional (layout 0) num-lock?)
  "The code of the event for KEY-ID with Shift and Caps Lock as given: a letter is upper case when
exactly one of them is on, another character is shifted by Shift alone; the keypad follows NUM-LOCK?;
the other keys, :RETURN :ESCAPE :F1 ..., are their own keyword.  NIL when the layout has no
character for the key."
  (let ((scan (character-key-scancode key-id))
        (keypad (assoc key-id *keypad-keys*)))
    (cond (scan
           (let ((plain (keymap-character layout nil scan)))
             (cond ((null plain) nil)
                   ((alpha-char-p plain)
                    (keymap-character layout (if shift? (not caps?) caps?) scan))
                   (t (keymap-character layout shift? scan)))))
          (keypad (if num-lock? (second keypad) (third keypad)))
          (t key-id))))

(defun process-key-transition (ks key-id make?)
  "Applies the transition of KEY-ID (a logical key, MAKE? true for a press) to the keystate KS and
returns the key event it makes, or NIL when it only changed a modifier or a lock (or the key has
no code in the layout)."
  (case key-id
    (:lshift (setf (keystate/lshift? ks) make?) nil)
    (:rshift (setf (keystate/rshift? ks) make?) nil)
    (:lctrl (setf (keystate/lctrl? ks) make?) nil)
    (:rctrl (setf (keystate/rctrl? ks) make?) nil)
    (:lalt (setf (keystate/lalt? ks) make?) nil)
    (:ralt (setf (keystate/ralt? ks) make?) nil)
    (:lgui (setf (keystate/lgui? ks) make?) nil)
    (:rgui (setf (keystate/rgui? ks) make?) nil)
    (:menu (setf (keystate/menu? ks) make?) nil)
    (:caps-lock
     (when make? (setf (keystate/caps-lock? ks) (not (keystate/caps-lock? ks))))
     nil)
    (t
     (when (and make? (eq key-id :num-lock))
       (setf (keystate/num-lock? ks) (not (keystate/num-lock? ks))))
     (let* ((shift (keystate-shift? ks))
            (caps (and (keystate/caps-lock? ks) (not (keystate/remap-caps-as-ctrl? ks))))
            (code (resolve-key-code key-id shift caps (keystate/layout ks) (keystate/num-lock? ks))))
       (and code
            (make-key-event code
                            :ctrl (keystate-ctrl? ks)
                            :meta (keystate-meta? ks)
                            :super (keystate-super? ks)
                            :hyper (keystate-hyper? ks)
                            :shift shift
                            :state (if make? :down :up)))))))
