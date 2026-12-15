;;; -*- mode: lisp; -*-
;;; The keyboard subsystem on the host (DECISIONS.md D132).  clc-runtime/keyboard-events.lisp,
;;; keystate.lisp and ps2-keyboard.lisp are portable Common Lisp: their forms are evaluated here in
;;; DJOS-KEYBOARD and tested without a target.  The queue, the polling and INPUT-POLL (streams.lisp)
;;; need the machine; CLC-QEMU `keyboard-events` types at a listener.

(defpackage "DJOS-KEYBOARD" (:use "COMMON-LISP")
  (:documentation "Host namespace for the portable keyboard routines (clc-runtime/keyboard-events.lisp,
keystate.lisp, ps2-keyboard.lisp), kept apart from the target's API."))

(in-package "DJOS-CLC-TEST")

(defun load-keyboard-core ()
  "Evaluates the forms of the three keyboard files in DJOS-KEYBOARD (their IN-PACKAGE and IMPORT
forms skipped)."
  (let ((*package* (find-package "DJOS-KEYBOARD")))
    (dolist (file '("clc-runtime/keyboard-events.lisp" "clc-runtime/keystate.lisp"
                    "clc-runtime/ps2-keyboard.lisp"))
      (with-open-file (in (asdf:system-relative-pathname "djos-clc" file))
        (do ((form (read in nil in) (read in nil in)))
            ((eq form in))
          (unless (and (consp form) (member (symbol-name (car form)) '("IN-PACKAGE" "IMPORT") :test #'string=))
            (eval form)))))))

(load-keyboard-core)

(in-suite clc)

(defun kb (name)
  "The symbol NAME of DJOS-KEYBOARD."
  (find-symbol (string-upcase name) "DJOS-KEYBOARD"))

(defun kb-call (name &rest arguments)
  (apply (kb name) arguments))

(defun kb-state (ks accessor)
  (funcall (kb accessor) ks))

(defun kb-make-state (&key (layout 0) remap-caps)
  (let ((ks (kb-call "make-keystate")))
    (setf (djos-keyboard::keystate-layout ks) layout)
    (when remap-caps (setf (djos-keyboard::keystate-remap-caps-as-ctrl? ks) t))
    ks))

(defun kb-feed (ks &rest bytes)
  "The key events the set 1 BYTES complete, in order."
  (setf djos-keyboard::*scancode-prefix* 0)
  (loop for byte in bytes
        for event = (djos-keyboard::scancode-decode ks byte)
        when event collect event))

(defun kb-code (event) (getf (cdr event) :code))

(test basic-chorded-event-creation
  (let ((ev (djos-keyboard::make-key-event #\x :ctrl t :meta t)))
    (is (djos-keyboard::key-event? ev))
    (is (eq (getf (cdr ev) :code) #\x))
    (is (getf (cdr ev) :ctrl))
    (is (getf (cdr ev) :meta))
    (is (not (getf (cdr ev) :shift)))
    (is (eq (getf (cdr ev) :state) :down)))
  (is (not (djos-keyboard::key-event? '(:key :state :down))))
  (is (not (djos-keyboard::key-event? 5))))

(test keystate-modifier-chording
  (let ((ks (djos-keyboard::make-keystate)))
    (is (null (djos-keyboard::process-key-transition ks :lctrl t)))
    (is (djos-keyboard::keystate-ctrl? ks))
    (is (null (djos-keyboard::process-key-transition ks :lalt t)))
    (is (djos-keyboard::keystate-meta? ks))
    (let ((ev (djos-keyboard::process-key-transition ks :key-c t)))
      (is (djos-keyboard::key-event? ev))
      (is (char= (getf (cdr ev) :code) #\c))
      (is (getf (cdr ev) :ctrl))
      (is (getf (cdr ev) :meta)))
    (djos-keyboard::process-key-transition ks :lctrl nil)
    (is (not (djos-keyboard::keystate-ctrl? ks)))
    (is (djos-keyboard::keystate-meta? ks))
    (let ((ev (djos-keyboard::process-key-transition ks :key-c nil)))
      (is (eq (getf (cdr ev) :state) :up))
      (is (not (getf (cdr ev) :ctrl))))))

(test keystate-super-hyper-shift-and-locks
  (let ((ks (djos-keyboard::make-keystate)))
    (djos-keyboard::process-key-transition ks :rgui t)
    (djos-keyboard::process-key-transition ks :ralt t)
    (djos-keyboard::process-key-transition ks :rshift t)
    (let ((ev (djos-keyboard::process-key-transition ks :key-1 t)))
      (is (char= (kb-code ev) #\!))
      (is (getf (cdr ev) :super))
      (is (getf (cdr ev) :hyper))
      (is (getf (cdr ev) :shift))
      (is (not (getf (cdr ev) :meta))))
    (djos-keyboard::process-key-transition ks :ralt nil)
    (djos-keyboard::process-key-transition ks :menu t)
    (is (djos-keyboard::keystate-hyper? ks)))
  (let ((ks (djos-keyboard::make-keystate)))
    ;; caps lock toggles on press only and shows no event; shift with it makes a letter lower case
    (is (null (djos-keyboard::process-key-transition ks :caps-lock t)))
    (is (null (djos-keyboard::process-key-transition ks :caps-lock nil)))
    (is (djos-keyboard::keystate-caps-lock? ks))
    (is (char= (kb-code (djos-keyboard::process-key-transition ks :key-a t)) #\A))
    (is (char= (kb-code (djos-keyboard::process-key-transition ks :key-1 t)) #\1))
    (djos-keyboard::process-key-transition ks :lshift t)
    (is (char= (kb-code (djos-keyboard::process-key-transition ks :key-a t)) #\a))
    (is (char= (kb-code (djos-keyboard::process-key-transition ks :key-equal t)) #\+)))
  (let ((ks (kb-make-state :remap-caps t)))
    (djos-keyboard::process-key-transition ks :caps-lock t)
    (is (djos-keyboard::keystate-ctrl? ks))
    (let ((ev (djos-keyboard::process-key-transition ks :key-a t)))
      (is (char= (kb-code ev) #\a))
      (is (getf (cdr ev) :ctrl)))))

(test keypad-follows-num-lock
  (let ((ks (djos-keyboard::make-keystate)))
    (is (eq (kb-code (djos-keyboard::process-key-transition ks :keypad-8 t)) :up))
    (is (eq (kb-code (djos-keyboard::process-key-transition ks :keypad-enter t)) :return))
    (let ((ev (djos-keyboard::process-key-transition ks :num-lock t)))
      (is (eq (kb-code ev) :num-lock)))
    (is (char= (kb-code (djos-keyboard::process-key-transition ks :keypad-8 t)) #\8))
    (is (char= (kb-code (djos-keyboard::process-key-transition ks :keypad-plus t)) #\+))))

(test set1-decoder
  (let ((ks (kb-make-state)))
    ;; Left Ctrl, then A: a control chord; releasing both
    (let ((events (kb-feed ks #x1D #x1E #x9E #x9D)))
      (is (= (length events) 2))
      (is (char= (kb-code (first events)) #\a))
      (is (getf (cdr (first events)) :ctrl))
      (is (eq (getf (cdr (second events)) :state) :up))
      (is (not (djos-keyboard::keystate-ctrl? ks))))
    ;; extended keys: arrows, Delete, right Ctrl and right Alt, the Windows key
    (is (eq (kb-code (first (kb-feed ks #xE0 #x48))) :up))
    (is (eq (kb-code (first (kb-feed ks #xE0 #x53))) :delete))
    (is (eq (kb-code (first (kb-feed ks #xE0 #x1C))) :return))
    (kb-feed ks #xE0 #x1D)
    (is (djos-keyboard::keystate-ctrl? ks))
    (kb-feed ks #xE0 #x9D)
    (is (not (djos-keyboard::keystate-ctrl? ks)))
    (kb-feed ks #xE0 #x38 #xE0 #x5B)
    (is (djos-keyboard::keystate-hyper? ks))
    (is (djos-keyboard::keystate-super? ks))
    ;; the fake shifts around the extended keys change nothing
    (is (null (kb-feed ks #xE0 #x2A #xE0 #xAA)))
    (is (not (djos-keyboard::keystate-shift? ks)))
    ;; physical key tracking
    (kb-feed ks #x1E)
    (is (djos-keyboard::keystate-key-down? ks #x1E))
    (is (not (djos-keyboard::keystate-key-down? ks #x1F)))))

(test set1-decoder-pause
  (let ((ks (kb-make-state)))
    (let ((events (kb-feed ks #xE1 #x1D #x45 #xE1 #x9D #xC5)))
      (is (= (length events) 1))
      (is (eq (kb-code (first events)) :pause)))
    (is (eq (kb-code (first (kb-feed ks #x3B))) :f1))))

(test vt100-transcoder-ctrl-c
  (let* ((ev (djos-keyboard::make-key-event #\c :ctrl t :state :down)))
    (is (equal (djos-keyboard::key-event->vt100-bytes ev) '(3)))))

(test vt100-transcoder-meta-x
  (let* ((ev (djos-keyboard::make-key-event #\x :meta t :state :down)))
    (is (equal (djos-keyboard::key-event->vt100-bytes ev) '(#x1B #x78)))))

(test vt100-transcoder-keys
  (flet ((bytes (code &rest options)
           (djos-keyboard::key-event->vt100-bytes (apply #'djos-keyboard::make-key-event code options))))
    (is (equal (bytes :up) '(#x1B #x5B #x41)))
    (is (equal (bytes :left) '(#x1B #x5B #x44)))
    (is (equal (bytes :home) '(#x1B #x5B #x48)))
    (is (equal (bytes :end) '(#x1B #x5B #x46)))
    (is (equal (bytes :delete) '(#x1B #x5B #x33 #x7E)))
    (is (equal (bytes :page-down) '(#x1B #x5B #x36 #x7E)))
    (is (equal (bytes :f1) '(#x1B #x4F #x50)))
    (is (equal (bytes :f12) '(#x1B #x5B #x32 #x34 #x7E)))
    (is (equal (bytes :return) '(10)))
    (is (equal (bytes :backspace) '(127)))
    (is (equal (bytes :tab :shift t) '(#x1B #x5B #x5A)))
    ;; xterm's modifier parameter: Ctrl is 5, Shift 2
    (is (equal (bytes :right :ctrl t) '(#x1B #x5B #x31 #x3B #x35 #x43)))
    (is (equal (bytes :delete :shift t) '(#x1B #x5B #x33 #x3B #x32 #x7E)))
    ;; Meta is ESC before the rest; Ctrl-Meta letters and keys
    (is (equal (bytes #\f :meta t :ctrl t) '(#x1B 6)))
    (is (equal (bytes :backspace :meta t) '(#x1B 127)))
    ;; control characters
    (is (equal (bytes #\Space :ctrl t) '(0)))
    (is (equal (bytes #\[ :ctrl t) '(#x1B)))
    (is (equal (bytes #\? :ctrl t) '(#x7F)))
    (is (equal (bytes #\z :ctrl t :shift t) '(#x1A)))
    (is (equal (bytes #\1 :ctrl t) '(#x31)))
    ;; plain characters, Latin-1 and beyond
    (is (equal (bytes #\A :shift t) '(65)))
    (is (equal (bytes (code-char 233)) '(233)))
    (is (null (bytes (code-char 955))))
    ;; releases, modifiers' no-sequence keys and the unknown send nothing
    (is (null (bytes #\a :state :up)))
    (is (null (bytes :print-screen)))
    (is (null (bytes :left :meta t :state :up)))
    (is (null (bytes :scroll-lock :meta t)))))

(test layout-keys-agree-with-the-old-tables
  ;; for every layout, every character key, with Shift, Caps Lock and Ctrl: the byte the terminal
  ;; transcoder sends is the byte the pre-D125 SCANCODE-CHAR gave
  (let ((layouts (mapcar #'first djos-constants::*keyboard-layouts*)))
    (loop for layout in layouts
          for index from 0
          do (let ((plain (coerce (djos-constants:keymap-bytes nil layout) 'vector))
                   (shifted (coerce (djos-constants:keymap-bytes t layout) 'vector)))
               (loop for code from 2 below #x3A
                     for key-id = (djos-keyboard::set1-key-id code nil)
                     when (and key-id (not (zerop (aref plain code)))
                               (not (member code '(#x0E #x0F #x1C #x1D #x2A #x36 #x38))))
                       do (dolist (shift '(nil t))
                            (dolist (caps '(nil t))
                              (dolist (ctrl (if (<= 97 (logior (aref plain code) 32) 122) '(nil t) '(nil)))
                                (let* ((c (aref (if shift shifted plain) code))
                                       (letter (<= 97 (logior c 32) 122))
                                       (c (if (and caps letter) (logxor c 32) c))
                                       (expected (if (and ctrl letter) (logand c 31) c))
                                       (ks (kb-make-state :layout index)))
                                  (when shift (djos-keyboard::process-key-transition ks :lshift t))
                                  (when caps (djos-keyboard::process-key-transition ks :caps-lock t))
                                  (when ctrl (djos-keyboard::process-key-transition ks :rctrl t))
                                  (let ((event (djos-keyboard::process-key-transition ks key-id t)))
                                    (is (equal (list expected)
                                               (djos-keyboard::key-event->vt100-bytes event))
                                        "~S layout, key ~X shift ~S caps ~S ctrl ~S: ~S"
                                        layout code shift caps ctrl event)))))))))))
