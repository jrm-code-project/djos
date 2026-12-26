;;; -*- mode: lisp; -*-
;;;; The mouse and the keyboard in dialogs (D155; split from win32-dialogs.lisp): presses on controls, the focused
;;;; control's keys and characters, and the dialog manager before it (Tab, Enter, Escape, radio arrows, mnemonics).

(in-package "DJOS-SYSTEM")

;;; ---- mouse and keyboard

(defun w-list-y (control)
  "The top of the combo box CONTROL's list in its window's client pixels: below its field, or where it came down."
  (let ((list (w-control/popup control)))
    (if list
        (- (canvas/y list) (second (w-client-rect (w-dialog/window (w-control/dialog control)))))
        (+ (w-control/y control) +w-combo-field+))))

(defun w-point-in-list? (control x y)
  "Whether the point X, Y of CONTROL's window's client area is in CONTROL's list, which is down."
  (destructuring-bind (cx cy x2 y2) (w-client-rect (w-dialog/window (w-control/dialog control)))
    (declare (ignore x2 y2))
    (and (w-control/popup control) (eq control (w-popup-at (+ cx x) (+ cy y))))))

(defun w-control-press (dialog control px py)
  "The left button goes down on CONTROL of DIALOG at the client point PX, PY."
  (multiple-value-bind (x y width height) (w-control-rect control)
    (case (w-control/kind control)
      ((:button :default-button :checkbox :radio)
       (setf (w-dialog/pressed dialog) control)
       (w-set-focus dialog control)
       (w-redraw-control control))
      (:edit (w-set-focus dialog control))
      (:list
       (w-set-focus dialog control)
       (let ((k (+ (w-control/top control) (floor (- py y 2) 16))))
         (when (< -1 k (length (w-control/items control))) (w-select-item dialog control k t))))
      (:combo
       (w-set-focus dialog control)
       (cond ((or (w-point-in-list? control px py) (and (w-simple-combo? control) (>= py (+ y +w-combo-field+))))
              (let ((k (+ (w-control/top control) (floor (- py (w-list-y control) 2) 16))))
                (when (< -1 k (length (w-control/items control))) (w-select-item dialog control k t))
                (w-combo-drop dialog control nil)))
             ((or (= (w-combo-type control) 3) (>= px (+ x width -18)))
              (w-combo-drop dialog control (not (w-control/dropped control))))))
      (:trackbar
       (w-set-focus dialog control)
       (multiple-value-bind (start length) (w-track-span control)
         (let ((low (w-control/low control)) (span (- (w-control/high control) (w-control/low control)))
               (along (if (w-style? control +w-tbs-vert+) (- py y start) (- px x start))))
           (w-track-set dialog control (+ low (round (* span (max 0 (min length along))) length)) 4))))
      (:updown
       (let ((first-half? (if (w-style? control +w-uds-horz+) (< px (+ x (floor width 2))) (< py (+ y (floor height 2))))))
         ;; up (vertical) or right (horizontal) is towards the high end
         (w-updown-step dialog control (if (w-style? control +w-uds-horz+) (if first-half? -1 1) (if first-half? 1 -1)))))
      ((:listview :treeview :tab :link)
       (w-set-focus dialog control)
       (w-common-press dialog control (- px x) (- py y))))))

(defun w-mnemonic-press (dialog char)
  "CHAR is a mnemonic of a control under DIALOG's window (its own, and WS_EX_CONTROLPARENT children's, D158): its
button is pressed, or the label's next control takes the focus; the control whose mnemonic it is, or NIL."
  (let* ((controls (w-tree-controls (w-dialog/window dialog)))
         (control (find-if (lambda (c) (and (w-control-usable? c) (w-control-shown? c) (let ((m (w-mnemonic c))) (and m (char-equal m char)))))
                           controls)))
    (when control
      (case (w-control/kind control)
        ((:static :group)
         (let ((next (find-if #'w-focusable? controls :start (1+ (position control controls)))))
           (when next (w-give-focus next))))
        (t (w-give-focus control)
           (w-control-click (w-control/dialog control) control))))
    control))

(defun w-arrow-key (dialog focus vk)
  "An arrow, Home, End, Page Up or Page Down key VK for DIALOG's focused control FOCUS."
  (case (w-control/kind focus)
    ((:list :combo)
     (let* ((n (length (w-control/items focus))) (s (w-control/selection focus)) (rows (w-item-rows focus))
            (new (case vk ((38 37) (1- s)) ((40 39) (1+ s)) (36 0) (35 (1- n)) (33 (- s rows)) (34 (+ s rows)) (t s))))
       (when (plusp n) (w-select-item dialog focus (if (< s 0) 0 (max 0 (min (1- n) new))) t))))
    (:trackbar
     (let ((p (w-control/position focus))
           (page (max 1 (floor (abs (- (w-control/high focus) (w-control/low focus))) 5))))
       (case vk
         ((37 38) (w-track-set dialog focus (1- p) 0))
         ((39 40) (w-track-set dialog focus (1+ p) 1))
         (33 (w-track-set dialog focus (- p page) 2))
         (34 (w-track-set dialog focus (+ p page) 3))
         (36 (w-track-set dialog focus (w-control/low focus) 6))
         (35 (w-track-set dialog focus (w-control/high focus) 7)))))
    (:edit
     (let ((spin (w-buddy-of dialog focus)))
       (when (and spin (w-style? spin +w-uds-arrowkeys+) (member vk '(38 40)))
         (w-updown-step dialog spin (if (= vk 38) 1 -1)))))
    (:radio
     (when (member vk '(37 38 39 40))
       (let* ((group (w-radio-group dialog focus)) (k (position focus group))
              (next (nth (mod (+ k (if (member vk '(37 38)) -1 1)) (length group)) group)))
         (w-set-focus dialog next)
         (w-control-click dialog next))))))

(defun w-control-key (dialog control vk)
  "The key VK goes down in CONTROL of DIALOG (its WM_KEYDOWN): Enter in an ES_WANTRETURN field, Escape and Enter
closing a combo box's list, Space on a button, Backspace in a field, Ctrl+C, Ctrl+X, Ctrl+V and Ctrl+A in one
(D163), and the arrows and their kin."
  (let ((kind (w-control/kind control))
        (dropped? (and (w-control/dropped control) (not (w-simple-combo? control)))))
    (when (and (w-edit-all? control) (member vk '(33 34 35 36 37 38 39 40)))   ; a key that moves the caret
      (setf (w-control/selection control) -1)
      (w-redraw-control control))
    (case vk
      (13 (cond ((and (w-multiline? control) (w-style? control +w-es-wantreturn+))
                 (w-edit-insert dialog control (coerce '(#\Return #\Newline) 'string)))
                (dropped? (w-combo-drop dialog control nil))))
      (27 (when dropped? (w-combo-drop dialog control nil)))
      (32 (when (member kind '(:button :default-button :checkbox :radio)) (w-control-click dialog control)))
      (8 (when (or (eq kind :edit) (and (eq kind :combo) (= (w-combo-type control) 2))) (w-edit-backspace dialog control)))
      ;; D163: Ctrl+C, Ctrl+X, Ctrl+V and Ctrl+A in a field
      ((65 67 86 88) (when (and (eq kind :edit) (member 17 (w-gui/keys (current-w-gui))))
                       (case vk
                         (65 (w-edit-message control #xB1 0 #xFFFFFFFF t))
                         (67 (w-edit-copy control))
                         (86 (w-edit-paste control))
                         (88 (when (w-edit-copy control) (w-edit-clear control))))))
      ((33 34 35 36 37 38 39 40) (w-arrow-key dialog control vk)))
    ;; a common control's keys (D159)
    (when (w-common? control) (w-common-key dialog control vk))))

(defun w-control-char (dialog control code)
  "The character CODE typed in CONTROL of DIALOG (its WM_CHAR): into a field, or choosing an item."
  (let ((kind (w-control/kind control)))
    (cond ((< code 32))                         ; Enter, Tab, Escape and Backspace come as keys
          ((or (eq kind :edit) (and (eq kind :combo) (= (w-combo-type control) 2))) (w-edit-type dialog control code))
          ((member kind '(:list :combo))
           (let ((k (w-find-item control (w-control/selection control) (string (code-char code)) nil)))
             (when (>= k 0) (w-select-item dialog control k t)))))))

(defun w-wants-chars? (control)
  "Whether CONTROL takes typed characters itself, so that they are not mnemonics."
  (member (w-control/kind control) '(:edit :list :combo)))

(defun w-target-handle (target)
  "The handle of TARGET, a W-CONTROL or a W-WINDOW."
  (if (w-control? target) (w-control/handle target) (w-window/handle target)))

(defun w-target-of (handle)
  "The W-CONTROL or W-WINDOW HANDLE designates, or NIL."
  (or (w-control-of handle) (lookup-w-window handle)))

(defun w-target-window (target)
  "The window TARGET is in: a control's host window, else TARGET."
  (if (w-control? target) (w-dialog/window (w-control/dialog target)) target))

(defun w-tab-walk (window)
  "The controls and child windows under WINDOW in tab order (D158): its controls and visible child windows in the
order they were made, a child window with WS_EX_CONTROLPARENT replaced by its own walk."
  (let ((host (w-dialog-of (w-window/handle window))))
    (mapcan (lambda (item)
              (cond ((w-control? item) (list item))
                    ((logtest (w-window/ex-style item) #x10000) (w-tab-walk item))  ; WS_EX_CONTROLPARENT
                    (t (list item))))
            (sort (append (and host (copy-list (w-dialog/controls host)))
                          (remove-if-not #'w-window/visible (w-children window)))
                  #'< :key #'w-target-handle))))

(defun w-focusable-target? (target)
  "Whether TARGET takes the focus: a focusable control, or a shown and usable window."
  (if (w-control? target) (w-focusable? target) (and (w-shown? target) (w-usable? target))))

(defun w-tab-stops-under (window)
  "The tab stops under WINDOW: targets with WS_TABSTOP that take the focus, else every control that does."
  (let ((focusable (remove-if-not #'w-focusable-target? (w-tab-walk window))))
    (or (remove-if-not (lambda (target) (logtest (if (w-control? target) (w-control/style target) (w-window/style target)) #x10000))
                       focusable)
        (remove-if-not #'w-control? focusable))))

(defun w-give-focus (target &key again? (how 1) force?)
  "Give TARGET, a control or a window, the program's focus (W-MOVE-FOCUS: WM_KILLFOCUS and WM_SETFOCUS), its top-level
window becoming active, by WM_ACTIVATE's HOW (W-SWITCH-ACTIVE, D201); a combo box list of the old focus's window that is
down closes.  What had the focus, or NIL when the active window refused to give way.  A program that moved the focus while
it heard WM_ACTIVATE keeps it where it put it.  From the program's Lisp thread only."
  (let* ((window (w-target-window target)) (top (w-top-level window)) (before (w-focus-handle (current-w-gui)))
         (old (w-target-of before)) (old-host (and old (w-dialog-of (w-window/handle (w-target-window old)))))
         (switched (if (w-shown? top) (w-switch-active top how force?) t)))
    (when (or (null switched) (eq switched :moved))
      (return-from w-give-focus (and switched before)))
    (when old-host (w-close-drops old-host target))
    (w-move-focus (w-target-handle target)
                  (lambda ()
                    (setf (w-gui/focus (w-window/gui window)) (w-window/handle window)
                          (w-gui/active (w-window/gui window)) (w-window/handle (w-top-level window)))
                    (let ((host (w-dialog-of (w-window/handle window))))
                      (cond ((w-control? target) (w-set-focus host target))
                            (host (w-set-focus host nil)))))
                  again?)))

(defun w-activation-target (window)
  "What gets the focus when the top-level WINDOW becomes active: in a dialog the control that had it, else WINDOW."
  (let ((dialog (w-dialog-of (w-window/handle window))))
    (or (and dialog (w-dialog/real? dialog) (w-dialog/focus dialog)) window)))

(defun w-active? (window)
  "Whether the top-level WINDOW is the active one and knows it."
  (let ((gui (current-w-gui)))
    (and (eq window (w-active-window gui)) (eql (w-window/handle window) (w-gui/heard gui)))))

(defun w-activate (window &optional (how 1))
  "Make the top-level WINDOW, of this thread or one attached to it, the active one, by WM_ACTIVATE's HOW, and bring it to the
top; the focus goes to it, in a dialog to the control that had it."
  (w-restack window :top)
  (unless (w-active? window) (w-give-focus (w-activation-target window) :how how)))

(defun w-shown-active (window)
  "The top-level WINDOW was shown and becomes active.  The focus it was given while it was hidden, as in WM_CREATE, stays."
  (when (w-may-activate? window)
    (let* ((gui (current-w-gui)) (focus (lookup-w-window (w-gui/focus gui))))
      (cond ((null *w-invokes*) (setf (w-gui/active gui) (w-window/handle window) (w-gui/heard gui) (w-window/handle window)))
            ((and focus (eql (w-gui/active gui) (w-window/handle window)) (eq (w-top-level focus) window))
             (w-switch-active window 1 t)
             (setf (w-gui/held gui) nil))
            (t (w-give-focus (w-activation-target window)))))))

(defun w-leave-active (window)
  "The active top-level WINDOW is about to be hidden: its owner becomes active, else the topmost other window that can; if
none can, WINDOW and the focus hear that nothing has them."
  (let* ((gui (current-w-gui)) (owner (w-window/owner window))
         (next (flet ((can? (w) (and (not (eq w window)) (w-may-activate? w))))
                 (if (and owner (can? owner)) owner (find-if #'can? *w-windows*)))))
    (cond ((null *w-invokes*) (setf (w-gui/active gui) (and next (w-window/handle next)) (w-gui/heard gui) (or (w-gui/active gui) 0)))
          (next (w-give-focus (w-activation-target next) :force? t))
          (t (w-switch-active nil 0 t)
             (w-move-focus 0 (lambda () (setf (w-gui/focus gui) 0)))
             ;; a window shown without being activated gets the keys
             (when (eq (w-gui/active gui) :none) (setf (w-gui/active gui) nil))))))

(defun w-may-activate? (window)
  "Whether W-ACTIVATE may take WINDOW: a top-level one that shows and takes input."
  (and (null (w-window/parent window)) (w-window/visible window) (w-window/enabled window)
       (eq (w-gui/shared (w-window/gui window)) (w-gui/shared (current-w-gui)))))

(defun w-click-activates (window message)
  "Before MESSAGE goes to WINDOW: a button that went down activates its top-level window."
  (when (and (member message '(#x201 #x204 #x207)) (w-may-activate? (w-top-level window))
             (not (w-active? (w-top-level window))))
    (w-activate (w-top-level window) 2)))                                 ; WA_CLICKACTIVE

(defun w-dialog-code-of (target)
  "WM_GETDLGCODE's answer for TARGET: a control's own, a window's procedure's."
  (if (w-control? target)
      (w-dialog-code target)
      (ldb (byte 32 0) (w-send target #x87 0 0))))

(defun w-tree-controls (window)
  "The controls under WINDOW as the dialog manager sees them: its own and those of WS_EX_CONTROLPARENT children."
  (remove-if-not #'w-control? (w-tab-walk window)))

(defun w-dialog-navigate (dialog message wparam)
  "The dialog manager's part of the key or character MESSAGE for DIALOG, the root of its tree (any window hosting
controls or child windows, as IsDialogMessage serves it): Tab through the tab stops under it, into
WS_EX_CONTROLPARENT children (D158); Enter, Escape, the arrows in a radio group and mnemonics.  A focused child
window keeps the keys its WM_GETDLGCODE wants.  True when it took the message, so that the focus does not get it."
  (let* ((root (w-dialog/window dialog))
         (target (w-target-of (w-focus-handle (current-w-gui))))
         (focus (and (w-control? target) target)) (kind (and focus (w-control/kind focus)))
         (code nil)
         (editing? (and focus (w-label-edit-owner focus)))
         (dropped? (and focus (w-control/dropped focus) (not (w-simple-combo? focus)))))
    (flet ((wants? (bits)
             ;; a focused child window that wants these keys gets them
             (and target (not focus) (not (eq target root))
                  (logtest (or code (setq code (w-dialog-code-of target))) bits))))
      (case (if editing? 0 message)                                       ; a label's edit takes every key (D160)
        (#x100 (case (ldb (byte 16 0) wparam)                             ; WM_KEYDOWN
                 (9 (unless (wants? 6)                                    ; DLGC_WANTTAB, DLGC_WANTALLKEYS
                      ;; Shift+Tab goes back (D159)
                      (let* ((stops (w-tab-stops-under root)) (k (position target stops))
                             (back? (member 16 (w-gui/keys (w-window/gui root)))))
                        (when stops
                          (w-give-focus (nth (mod (cond ((null k) (if back? -1 0)) (back? (1- k)) (t (1+ k))) (length stops)) stops))))
                      t))
                 (13 (cond ((wants? 4) nil)
                           ((and focus (w-multiline? focus) (w-style? focus +w-es-wantreturn+)) nil)
                           (dropped? nil)
                           ((member kind '(:button :default-button)) (w-control-click (w-control/dialog focus) focus) t)
                           (t (let ((button (find :default-button (w-tree-controls root) :key #'w-control/kind)))
                                (w-dialog-command dialog (if button (w-control/id button) 1) 0 nil))
                              t)))
                 (27 (cond ((wants? 4) nil)
                           (dropped? nil)
                           (t (w-dialog-command dialog 2 0 nil) t)))      ; IDCANCEL
                 ((37 38 39 40) (when (eq kind :radio) (w-arrow-key (w-control/dialog focus) focus (ldb (byte 16 0) wparam)) t))
                 (t nil)))
        (#x102 (let ((typed (ldb (byte 16 0) wparam)))                    ; WM_CHAR
                 (cond ((wants? #x84) nil)                                ; DLGC_WANTCHARS, DLGC_WANTALLKEYS
                       ((< typed 32) (not (and target (not focus) (not (eq target root)))))
                       ((and focus (w-wants-chars? focus)) nil)
                       (t (w-mnemonic-press dialog (code-char typed)) t))))
        (#x104 (let ((vk (ldb (byte 16 0) wparam)))                       ; WM_SYSKEYDOWN: Alt and a mnemonic
                 (and (or (<= 48 vk 57) (<= 65 vk 90)) (w-mnemonic-press dialog (code-char vk)) t)))
        (t nil)))))

(defun w-dialog-default (dialog message wparam lparam &optional (wide? (w-dialog/wide dialog)))
  "DefDlgProc's part of MESSAGE for DIALOG's own window: a click on no control closes combo boxes' lists, and
WM_CLOSE and the close box are IDCANCEL; its title, wide or narrow; its result."
  (case message
    ((#xC #xD #xE) (w-default-text (w-dialog/window dialog) message wparam lparam wide?)) ; WM_SETTEXT, WM_GETTEXT, its length
    (#x201 (w-close-drops dialog nil) 0)                                  ; WM_LBUTTONDOWN
    (#x10 (w-dialog-command dialog 2 0 nil) 0)                            ; WM_CLOSE: IDCANCEL
    (#x112 (when (= (logand wparam #xFFF0) #xF060) (w-dialog-command dialog 2 0 nil)) 0) ; SC_CLOSE
    (#x104 (w-default-system-key (w-dialog/window dialog) wparam))         ; WM_SYSKEYDOWN: Alt+F4 (D198)
    (#x86 1)                                                              ; WM_NCACTIVATE: it gives way (D201)
    (t 0)))

(defun w-dialog-code (control)
  "WM_GETDLGCODE's answer for CONTROL: the keys and characters it wants and what button it is."
  (case (w-control/kind control)
    (:edit (logior 1 2 #x80 (if (and (w-multiline? control) (w-style? control +w-es-wantreturn+)) 4 0))) ; arrows, tab, chars, all keys
    ((:list :combo :trackbar :listview :treeview :tab) (logior 1 #x80))
    (:default-button #x2010)
    (:button #x2000)
    (:radio #x40)
    (:static #x100)
    (t 0)))

(defun w-control-default (control message wparam lparam wide?)
  "CONTROL's class procedure (D156): mouse and keyboard as its kind takes them, painting, and the messages
W-CONTROL-MESSAGE serves; its result."
  (let ((dialog (w-control/dialog control)))
    (flet ((point () (values (+ (w-control/x control) (w-s16 lparam)) (+ (w-control/y control) (w-s16 (ash lparam -16))))))
      (when (w-label-edit-owner control)                                 ; a label being edited (D160)
        (let ((answer (w-label-edit-message control message wparam)))
          (when answer (return-from w-control-default answer))))
      (case message
        ((#x201 #x203) (multiple-value-bind (x y) (point)                 ; WM_LBUTTONDOWN, WM_LBUTTONDBLCLK
                 (w-close-drops dialog control)
                 (when (w-control/enabled control)
                   ;; the program's focus comes to the control's window too (D157)
                   (let ((window (w-dialog/window dialog)))
                     (if (w-focusable? control)
                         (w-move-focus (w-control/handle control)
                                       (lambda ()
                                         (setf (w-gui/focus (w-window/gui window)) (w-window/handle window))
                                         (w-control-press dialog control x y)))
                         (w-control-press dialog control x y))
                     ;; a common control's double click (D159)
                     (when (and (= message +w-wm-lbuttondblclk+) (w-common? control)) (w-common-double dialog control x y)))))
               0)
        (#x202 (multiple-value-bind (x y) (point)                         ; WM_LBUTTONUP
                 (let ((pressed (shiftf (w-dialog/pressed dialog) nil)))
                   (when pressed
                     (w-redraw-control pressed)
                     (when (and (eq pressed control) (eq control (w-control-at dialog x y)))
                       (w-control-click dialog control)))))
               0)
        (#x100 (w-control-key dialog control (ldb (byte 16 0) wparam)) 0) ; WM_KEYDOWN
        (#x102 (w-control-char dialog control (ldb (byte 16 0) wparam)) 0) ; WM_CHAR
        (#x104 (w-default-system-key (w-dialog/window dialog) wparam))    ; WM_SYSKEYDOWN: Alt+F4 (D198)
        (#x87 (w-dialog-code control))                                    ; WM_GETDLGCODE
        (#xF (let ((*w-painting* t)) (w-redraw-control control)) 0)      ; WM_PAINT
        (#x7 (w-set-focus dialog control) 0)                              ; WM_SETFOCUS
        ((#x1 #x2 #x8 #x20 #x30 #x31 #x82 #x84 #x101 #x105) 0)          ; nothing more to do
        (#x200 (case (w-control/kind control)                               ; WM_MOUSEMOVE
                 (:tooltip (w-control-message control message wparam lparam wide?))
                 ((:listview :treeview)                                     ; a drag may begin (D161)
                  (w-common-move dialog control wparam (w-s16 lparam) (w-s16 (ash lparam -16))) 0)
                 (t 0)))
        (t (w-control-message control message wparam lparam wide?))))))

(defun w-send-control (control message wparam lparam &optional (wide? t))
  "Send MESSAGE, its text wide or narrow, to CONTROL's procedure: a subclass's in ring 3 (from the program's Lisp
thread, as W-SEND), which gets the text it takes, else its class's; the result.  On the thread that made it, waiting
for it, when that is another of the program's."
  (let ((gui (w-window/gui (w-dialog/window (w-control/dialog control)))))
    (when (w-elsewhere? gui)
      (return-from w-send-control (w-ask gui (lambda () (w-send-control control message wparam lparam wide?))))))
  (let ((procedure (w-control/procedure control)))
    (if procedure
        (w-call-procedure procedure (w-control/procedure-wide control) (w-control/handle control) message wparam lparam wide?)
        (w-control-default control message wparam lparam wide?))))

(defun w-deliver (dialog target message wparam lparam)
  "Deliver MESSAGE to TARGET, a control or a window under DIALOG's window, as IsDialogMessage does: the dialog
manager takes the keys it navigates by, the target's procedure gets the rest, a key's character after it (D198)."
  (w-click-activates (w-target-window target) message)
  (unless (and (member message '(#x100 #x102 #x104)) (w-dialog-navigate dialog message wparam))
    (w-translate-key (current-w-gui) (w-target-handle target) message wparam)
    (if (w-control? target)
        (w-send-control target message wparam lparam)
        (w-send target message wparam lparam))))

(defun w-dialog-procedure (dialog)
  "The Lisp window procedure of DIALOG's window: the DLGPROC first, then the default."
  (lambda (window message wparam lparam)
    (declare (ignore window))
    (cond ((= message #xF)                                            ; WM_PAINT: the background, the DLGPROC, the controls
           (let* ((window (w-dialog/window dialog)) (invalid (w-window/invalid window))
                  (update (and invalid (w-update-rects window))))
             (w-ask-colors dialog)
             (let ((*w-painting* t) (*w-update* update)) (w-draw-dialog dialog))
             (setf (w-window/erase window) nil)
             (w-dialog-call dialog message wparam lparam)
             (when (w-window/visible window) (let ((*w-painting* t) (*w-update* update)) (w-draw-controls dialog)))
             (when (eq (w-window/invalid window) invalid) (w-painted window))
             0))
          ((<= #x132 message #x138)                                   ; WM_CTLCOLOR*: the DLGPROC's brush itself
           (let ((procedure (w-dialog/procedure dialog)))
             (if (and procedure (not (functionp procedure)))
                 (ldb (byte 64 0) (%w-call-back procedure (w-window/handle (w-dialog/window dialog)) message wparam lparam))
                 0)))
          ((w-dialog-call dialog message wparam lparam) 1)
          (t (w-dialog-default dialog message wparam lparam)))))
