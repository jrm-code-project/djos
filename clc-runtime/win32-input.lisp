;;; -*- mode: lisp; -*-
;;;; Input to Win32 programs (split from win32-gui.lisp): mouse and key events for their queues (WIN32-MOUSE,
;;;; WIN32-CLICK, WIN32-KEY), the keyboards' hook (D198), and WIN32-WINDOWS, WIN32-CHILD-WINDOWS and WIN32-WAIT-IDLE.

(in-package "DJOS-SYSTEM")

;;; ---- input

(defun w-post-input (gui event)
  "Append EVENT to GUI's input queue under its lock and clear the idle flag."
  (call-with-mutex (w-gui/lock gui)
                   (lambda ()
                     (setf (w-gui/input gui) (append (w-gui/input gui) (list event))
                           (w-gui/idle gui) nil))))

(defun win32-mouse (x y &key button (down t))
  "Moves the mouse to X, Y on the screen and, with BUTTON (:left :right :middle), presses it (DOWN)
or lets it go: the window under the point, or the one with the capture, gets the message; the program in DoDragDrop
during a drag (*W-DRAGGING*, D164)."
  (let* ((window (w-window-at x y))
         (gui (cond (*w-dragging*) (window (w-window/gui window))
                  (t (let ((w (find-if (lambda (w) (/= (w-gui/capture (w-window/gui w)) 0)) *w-windows*)))
                       (and w (w-window/gui w))))))
         ;; the capture of an attached thread's window
         (captor (and gui (not *w-dragging*) (lookup-w-window (w-gui/capture gui))))
         (gui (if captor (w-window/gui captor) gui)))
    ;; a press takes the keyboard to the program there, or beside the windows to the console (D198)
    (when (and button down (not *w-dragging*) (not captor))
      (w-give-keyboard (and window (w-gui/main (w-window/gui window)))))
    (when gui
      (setf (w-gui/point (w-gui/main gui)) (cons x y))
      (let* ((bit (case button (:left 1) (:right 2) (:middle #x10) (t 0)))
             (buttons (if down (logior (w-gui/buttons gui) bit) (logand (w-gui/buttons gui) (lognot bit))))
             (message (case button
                        (:left (if down #x201 #x202)) (:right (if down #x204 #x205)) (:middle (if down #x207 #x208))
                        (t #x200))))
        (setf (w-gui/buttons gui) buttons)
        (w-post-input gui (list :mouse x y message buttons))))
    (and window (w-window/handle window))))

(defun win32-click (x y &key (button :left))
  "Presses BUTTON at X, Y on the screen and lets it go."
  (win32-mouse x y :button button :down t)
  (win32-mouse x y :button button :down nil))

(defun w-process-window (process)
  "PROCESS's topmost window, whichever of its threads made it, or NIL."
  (find process *w-windows* :key (lambda (w) (w-gui/process (w-window/gui w)))))

(defun win32-key (vk &key (process nil) (alt nil) (shift nil) (control nil))
  "Presses and lets go the virtual key VK in PROCESS's topmost window (by default the topmost window's); with
ALT, Alt is held meanwhile (WM_SYSKEYDOWN), which is how a dialog's mnemonics are typed; with SHIFT, Shift goes
down before and up after (D159), and with CONTROL, Ctrl (D163)."
  (let ((window (if process
                    (w-process-window process)
                    (find-if #'w-window/visible *w-windows*))))
    (when window
      (let ((gui (w-window/gui (or (w-key-window (w-window/gui window)) window))))   ; the focus may be an attached thread's
        (when control (w-post-input gui (list :key 17 t nil)))
        (when shift (w-post-input gui (list :key 16 t nil)))
        (w-post-input gui (list :key vk t alt))
        (w-post-input gui (list :key vk nil alt))
        (when shift (w-post-input gui (list :key 16 nil nil)))
        (when control (w-post-input gui (list :key 17 nil nil))))
      (w-window/handle window))))

;;; ---- the keyboards (D198)

(defparameter *w-named-keys*
  '((:backspace . 8) (:tab . 9) (:return . 13) (:keypad-enter . 13) (:lshift . 16) (:rshift . 16) (:lctrl . 17) (:rctrl . 17)
    (:lalt . 18) (:ralt . 18) (:caps-lock . 20) (:escape . 27) (:key-space . 32) (:page-up . 33) (:page-down . 34) (:end . 35)
    (:home . 36) (:left . 37) (:up . 38) (:right . 39) (:down . 40) (:print-screen . 44) (:insert . 45) (:delete . 46)
    (:begin . 12) (:lgui . 91) (:rgui . 92) (:menu . 93) (:key-keypad-multiply . 106) (:keypad-plus . 107)
    (:keypad-minus . 109) (:keypad-divide . 111) (:f1 . 112) (:f2 . 113) (:f3 . 114) (:f4 . 115) (:f5 . 116) (:f6 . 117)
    (:f7 . 118) (:f8 . 119) (:f9 . 120) (:f10 . 121) (:f11 . 122) (:f12 . 123) (:num-lock . 144) (:scroll-lock . 145)
    (:intl-backslash . 226))
  "The virtual keys of the keys that are the same in every layout, by logical key (keystate.lisp).")

(defparameter *w-punctuation-keys*
  '((#\; . 186) (#\: . 186) (#\= . 187) (#\+ . 187) (#\, . 188) (#\< . 188) (#\- . 189) (#\_ . 189) (#\. . 190) (#\> . 190)
    (#\/ . 191) (#\? . 191) (#\` . 192) (#\~ . 192) (#\[ . 219) (#\{ . 219) (#\\ . 220) (#\| . 220) (#\] . 221) (#\} . 221)
    (#\' . 222) (#\" . 222))
  "The VK_OEM_ keys by the characters on them in the US layouts.")

(defun w-character-virtual-key (plain shifted)
  "The virtual key of the key that types PLAIN, and SHIFTED with Shift (characters or NIL): its letter's or digit's, else
its punctuation's; or NIL."
  (let ((digit (find-if (lambda (c) (and c (char<= #\0 c #\9))) (list plain shifted))))
    (cond ((and plain (alpha-char-p plain) (< (char-code plain) 128)) (char-code (char-upcase plain)))
          (digit (char-code digit))
          (t (cdr (or (assoc plain *w-punctuation-keys*) (assoc shifted *w-punctuation-keys*)))))))

(defun w-virtual-key (ks key-id)
  "The virtual key of the logical key KEY-ID, by the layout, as on Windows: the key that types an A is VK_A wherever it
is; the keypad's follow Num Lock; NIL for none."
  (let ((keypad (assoc key-id *keypad-keys*)) (scan (character-key-scancode key-id)))
    (cond ((cdr (assoc key-id *w-named-keys*)))
          (keypad (let ((digit (second keypad)))
                    (cond ((not (keystate/num-lock? ks)) (cdr (assoc (third keypad) *w-named-keys*)))
                          ((eql digit #\.) 110)
                          (t (+ 96 (digit-char-p digit))))))
          (scan (flet ((in (layout) (w-character-virtual-key (keymap-character layout nil scan) (keymap-character layout t scan))))
                  (or (in (keystate/layout ks)) (in 0)))))))

(defun w-typed-character (event)
  "The code of the character TranslateMessage makes of the key EVENT, or NIL: with Ctrl, a letter's control character."
  (let ((code (key-event-code event)) (ctrl? (key-event-ctrl? event)) (alt? (or (key-event-meta? event) (key-event-hyper? event))))
    (cond ((or (key-event-super? event) (and ctrl? alt?)) nil)
          ((characterp code)
           (cond ((or (not ctrl?) (eql code #\Space)) (char-code code))
                 ((or (alpha-char-p code) (find code "[\\]")) (control-code code))))
          (t (case code (:return (if ctrl? 10 13)) (:tab (if ctrl? nil 9)) (:backspace (if ctrl? 127 8)) (:escape 27))))))

(defun w-keyboard-gui ()
  "The W-GUI the keyboards' keys go to: in the program that has the keyboard the thread last in the foreground, or one
attached to it whose window has the focus; the program in DoDragDrop during a drag; NIL for the console, to which the
keyboard of a program without visible windows returns."
  (let ((front (w-front-gui *w-keyboard*)))
    (cond (*w-dragging*)
          (front (let ((window (w-key-window front))) (if window (w-window/gui window) front)))
          (t (when *w-keyboard* (w-give-keyboard nil)) nil))))

(defun w-switch-keyboard (back?)
  "Take the keyboard to the next of the visible top-level windows in the order they were made, which comes to the top, and
after the last to the console; BACK?, to the one before."
  (let* ((windows (sort (remove-if-not (lambda (w) (and (w-window/visible w) (w-window/enabled w) (null (w-window/parent w)))) *w-windows*)
                        #'< :key #'w-window/handle))
         (stops (cons nil windows))
         (gui (w-keyboard-gui))
         (now (if (and gui (member *w-chosen* windows)) *w-chosen* (and gui (w-active-window gui))))
         (next (nth (mod (+ (or (position now stops) 0) (if back? -1 1)) (length stops)) stops)))
    (w-give-keyboard (and next (w-gui/main (w-window/gui next))))
    (when next
      (setq *w-chosen* next)
      (w-foreground (w-window/gui next))
      (w-ask (w-window/gui next)
             (lambda () (when (and (member next *w-windows*) (w-may-activate? next)) (w-activate next)))
             :wait? nil))))

(defun w-post-text (gui code)
  "Post the character CODE, typed without a key, to GUI: Enter, Tab, Backspace and Escape as their keys."
  (let ((vk (case code ((10 13) 13) ((8 9 27) code))))
    (cond (vk (w-post-input gui (list :key vk t nil vk)) (w-post-input gui (list :key vk nil nil)))
          (t (w-post-input gui (list :char code))))))

(defun w-keyboard-hook (ks key-id index make? event)
  "*KEYBOARD-HOOK* (D198): a key goes to the program that has the keyboard, its release to where its press went.  While
there are windows, Alt+Tab, with Shift backwards, and Scroll Lock, for a DJOS whose host keeps Alt+Tab, move the keyboard
among them and the console."
  (let ((down (assoc index *w-keys-down*))
        (alt? (and (or (keystate-meta? ks) (keystate/ralt? ks)) (not (keystate-ctrl? ks))))
        (scan (logior (logand index 127) (if (logtest index 128) 256 0))))
    (cond ((eq key-id :text)
           (let ((gui (w-keyboard-gui))) (when gui (w-post-text gui (char-code (key-event-code event))) t)))
          ((not make?)
           (when down
             (setq *w-keys-down* (remove down *w-keys-down*))
             (when (cddr down) (w-post-input (cddr down) (list :key (cadr down) nil alt? nil scan)))
             t))
          ((and down (null (cddr down))) t)                                ; a switching key repeats
          ((and (or (eq key-id :scroll-lock) (and (eq key-id :tab) alt?))
                (some (lambda (w) (and (w-window/visible w) (null (w-window/parent w)))) *w-windows*))
           (push (list* index 0 nil) *w-keys-down*)
           (w-switch-keyboard (keystate-shift? ks))
           t)
          (t (let ((gui (w-keyboard-gui)) (vk (w-virtual-key ks key-id)))
               (when gui
                 (when vk
                   (setq *w-keys-down* (cons (list* index vk gui) (remove down *w-keys-down*)))
                   (w-post-input gui (list :key vk t alt? (and event (w-typed-character event)) scan)))
                 t))))))

(defun win32-windows ()
  "The visible top-level windows, topmost first: (handle title (x y width height) client-rectangle)."
  (mapcan (lambda (w)
            (if (and (w-window/visible w) (null (w-window/parent w)))
                (list (list (w-window/handle w) (w-window/title w)
                            (list (w-window/x w) (w-window/y w) (w-window/width w) (w-window/height w))
                            (w-client-rect w)))
                '()))
          *w-windows*))

(defun win32-child-windows (handle)
  "The visible child windows of the window HANDLE, topmost first: (handle id (x y width height) client-rectangle),
on the screen."
  (let ((window (lookup-w-window handle)))
    (and window
         (mapcan (lambda (w)
                   (if (w-window/visible w)
                       (list (list (w-window/handle w) (or (cdr (assoc -12 (w-window/longs w))) 0)
                                   (list (w-window/x w) (w-window/y w) (w-window/width w) (w-window/height w))
                                   (w-client-rect w)))
                       '()))
                 (w-children window)))))

(defun win32-wait-idle (process &key (timeout 30))
  "Waits until PROCESS waits for input with nothing to do, or has ended; true unless TIMEOUT seconds
passed first.  Of its threads those with windows count, or all when none has, but not one that never looked for input
while another did."
  (let ((end (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
    (let next ()
      (let* ((all (and (process/win32 process) (win32/guis (process/win32 process))))
             (guis (or (remove-if-not (lambda (gui) (find gui *w-windows* :key #'w-window/gui)) all) all)))
        (cond ((or (process/exit-code process) (process/signal process)
                   (and (some (lambda (gui) (eq (w-gui/idle gui) t)) guis)
                        (every (lambda (gui) (and (w-gui/idle gui) (null (w-gui/input gui)))) guis)))
               t)
              ((> (get-internal-real-time) end) nil)
              (t (sleep 1/50) (next)))))))

(import '(win32-mouse win32-click win32-key win32-windows win32-child-windows win32-wait-idle win32-registry-set win32-registry-value)
        "COMMON-LISP-USER")
