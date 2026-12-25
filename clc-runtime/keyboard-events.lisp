;;; -*- mode: lisp; -*-
;;; Structured key events (D125).  A keyboard driver reduces its hardware messages to key
;;; transitions (keystate.lisp) and each transition that is not a modifier's becomes an event, a list
;;;
;;;   (:key :code CODE :ctrl B :meta B :super B :hyper B :shift B :state :down|:up)
;;;
;;; CODE is a character (#\a, #\1, #\Space ...) or a keyword for a key that has none (:f1 ... :f12,
;;; :escape :backspace :tab :return :insert :delete :home :end :page-up :page-down :up :down :left
;;; :right :num-lock :scroll-lock :print-screen :pause ...).  The modifiers are those held at the
;;; instant of the transition: :meta is Left Alt, :super a Windows key, :hyper Right Alt or Menu.
;;; Lisp programs read the events (streams.lisp READ-KEY-EVENT); KEY-EVENT->VT100-BYTES turns one
;;; into the bytes a terminal sends, for the console and the ring-3 programs' TTY.
;;;
;;; Portable: the host loads this file and keystate.lisp into DJOS-KEYBOARD to test them
;;; (clc-keyboard.lisp).

(in-package "DJOS-SYSTEM")

(defun make-key-event (code &key ctrl meta super hyper shift (state :down))
  "A key event for CODE with the given modifiers (booleans) and STATE, :DOWN or :UP."
  (list :key
        :code code
        :ctrl (and ctrl t)
        :meta (and meta t)
        :super (and super t)
        :hyper (and hyper t)
        :shift (and shift t)
        :state state))

(defun key-event? (object)
  "True when OBJECT is a key event: a list that starts with :KEY and has a :CODE."
  (and (consp object)
       (eq (car object) :key)
       (listp (cdr object))
       (getf (cdr object) :code)
       t))

(defun key-event-code (event)
  "The character or key of the key EVENT."
  (getf (cdr event) :code))

(defun key-event-ctrl? (event)
  "Whether Ctrl was down at the key EVENT."
  (getf (cdr event) :ctrl))

(defun key-event-meta? (event)
  "Whether Meta was down at the key EVENT."
  (getf (cdr event) :meta))

(defun key-event-super? (event)
  "Whether Super was down at the key EVENT."
  (getf (cdr event) :super))

(defun key-event-hyper? (event)
  "Whether Hyper was down at the key EVENT."
  (getf (cdr event) :hyper))

(defun key-event-shift? (event)
  "Whether Shift was down at the key EVENT."
  (getf (cdr event) :shift))

(defun key-event-state (event)
  "Whether the key EVENT is a key going :DOWN or :UP."
  (getf (cdr event) :state :down))

;;; ---- the terminal's bytes

(defun control-code (char)
  "The byte a terminal sends for Ctrl with CHAR, or NIL when Ctrl changes nothing: letters give
1-26, Space and @ 0, [ \\ ] ^ _ 27-31, ? 127, and the digits 2-8 xterm's 0 27-31 127."
  (let ((c (char-code char)))
    (cond ((and (>= c 97) (<= c 122)) (- c 96))
          ((and (>= c 64) (<= c 95)) (- c 64))
          ((= c 32) 0)
          ((= c 63) 127)
          ((= c 50) 0)
          ((and (>= c 51) (<= c 55)) (- c 24))
          ((= c 56) 127)
          (t nil))))

(defparameter *vt100-plain-keys*
  '((:return . 10) (:tab . 9) (:backspace . 127) (:escape . 27))
  "Keys that send one byte.")

(defparameter *vt100-csi-keys*
  '((:up . 65) (:down . 66) (:right . 67) (:left . 68) (:home . 72) (:end . 70))
  "Keys that send ESC [ and a final byte (ESC [ 1 ; M and the byte with the modifier parameter M).")

(defparameter *vt100-tilde-keys*
  '((:insert . 2) (:delete . 3) (:page-up . 5) (:page-down . 6)
    (:f5 . 15) (:f6 . 17) (:f7 . 18) (:f8 . 19) (:f9 . 20) (:f10 . 21) (:f11 . 23) (:f12 . 24))
  "Keys that send ESC [ N ~ (ESC [ N ; M ~ with a modifier parameter).")

(defparameter *vt100-ss3-keys*
  '((:f1 . 80) (:f2 . 81) (:f3 . 82) (:f4 . 83))
  "Keys that send ESC O and a final byte (ESC [ 1 ; M and the byte with a modifier parameter).")

(defun decimal-bytes (n)
  "The ASCII digits of the non-negative integer N."
  (if (< n 10)
      (list (+ 48 n))
      (append (decimal-bytes (floor n 10)) (list (+ 48 (mod n 10))))))

(defun named-key-bytes (code ctrl shift)
  "The bytes of the named key CODE (a keyword) with CTRL and SHIFT, or NIL for a key a terminal
has no sequence for.  Ctrl or Shift on a key that sends an escape sequence is xterm's modifier
parameter, 1 + 1 for Shift + 4 for Ctrl."
  (let* ((modifier (+ 1 (if shift 1 0) (if ctrl 4 0)))
         (plain (assoc code *vt100-plain-keys*))
         (csi (assoc code *vt100-csi-keys*))
         (tilde (assoc code *vt100-tilde-keys*))
         (ss3 (assoc code *vt100-ss3-keys*)))
    (cond ((and (eq code :tab) shift) (list 27 91 90))
          (plain (list (cdr plain)))
          (csi (if (= modifier 1)
                   (list 27 91 (cdr csi))
                   (append (list 27 91 49 59) (decimal-bytes modifier) (list (cdr csi)))))
          (tilde (append (list 27 91) (decimal-bytes (cdr tilde))
                         (if (= modifier 1) '() (cons 59 (decimal-bytes modifier)))
                         (list 126)))
          (ss3 (if (= modifier 1)
                   (list 27 79 (cdr ss3))
                   (append (list 27 91 49 59) (decimal-bytes modifier) (list (cdr ss3)))))
          (t nil))))

(defun key-event->vt100-bytes (event)
  "The bytes (a list of integers below 256) a terminal sends for the key event EVENT, for the
console and for a ring-3 program's standard input; NIL for a key-up event or a key with no
sequence.  Meta sends ESC before the key's bytes; Ctrl with a letter sends its control character;
characters from 256 up are not sent (the console is Latin-1); Super and Hyper change nothing."
  (let* ((plist (cdr event))
         (code (getf plist :code))
         (ctrl (getf plist :ctrl))
         (shift (getf plist :shift)))
    (cond ((not (eq (getf plist :state :down) :down)) nil)
          ((getf plist :meta)
           (let ((inner (key-event->vt100-bytes (make-key-event code :ctrl ctrl :shift shift))))
             (and inner (cons 27 inner))))
          ((characterp code)
           (let ((control (and ctrl (control-code code))))
             (cond (control (list control))
                   ((< (char-code code) 256) (list (char-code code)))
                   (t nil))))
          (t (named-key-bytes code ctrl shift)))))
