;;; -*- mode: lisp; -*-
;;;; Controls as windows (D156; split from win32-dialogs.lisp): CreateWindowEx of a system class (+W-SYSTEM-CLASSES+)
;;;; with WS_CHILD makes a control of its parent's host (W-HOST); DispatchMessage, ShowWindow, MoveWindow,
;;;; SetWindowPos, the rectangles, GetFocus and InvalidateRect for controls too; subclassing through GWLP_WNDPROC
;;;; (DjosWindowProc, CallWindowProc, DefDlgProc) and Get/SetWindowLong(Ptr).

(in-package "DJOS-SYSTEM")

;;; ---- controls as windows (D156): CreateWindowEx of a system class, subclassing, the window functions

(defparameter +w-system-classes+
  '("BUTTON" "EDIT" "STATIC" "LISTBOX" "COMBOBOX" "MSCTLS_PROGRESS32" "MSCTLS_TRACKBAR32" "MSCTLS_UPDOWN32"
    "SYSLISTVIEW32" "SYSTREEVIEW32" "SYSTABCONTROL32" "TOOLTIPS_CLASS32" "SYSLINK")
  "The window classes whose windows are W-CONTROLs: USER32's controls and comctl32's that DJOS has.")

(defun w-host (window)
  "WINDOW's host of child controls: its dialog, or one made for an ordinary window the first time."
  (or (w-dialog-of (w-window/handle window))
      (let ((host (make-w-dialog nil nil)))
        (setf (w-dialog/window host) window (w-dialog/real? host) nil)
        (call-with-mutex *w-windows-lock* (lambda () (setf (gethash (w-window/handle window) *w-dialogs*) host)))
        host)))

(defun w-control-corners (control)
  "CONTROL's rectangle as it shows now in its window's client pixels: x1 y1 x2 y2."
  (multiple-value-bind (x y width height) (w-control-rect control) (list x y (+ x width) (+ y height))))

(defun w-control-showing (control)
  "W-CONTROL-CORNERS while CONTROL and its window show, else NIL."
  (and (w-control-shown? control) (w-shown? (w-dialog/window (w-control/dialog control))) (w-control-corners control)))

(defun w-control-left (dialog rect)
  "A control no longer shows in RECT of DIALOG's window (NIL: it did not): what is there is to be painted."
  (when rect (w-invalidate (w-dialog/window dialog) rect t t)))

(defun w-control-due (control)
  "Have CONTROL drawn when its window has WM_PAINT, for which the window itself has nothing more to paint."
  (let ((window (w-dialog/window (w-control/dialog control))) (rect (w-control-showing control)))
    (when rect
      (push rect (w-window/inside window))
      (w-add-region window '() nil))))

(defun w-control-appears (control)
  "CONTROL shows now: its window is to paint where it is, or only the control when the window clips its children, as
Windows has it; and the windows inside it."
  (let ((window (w-dialog/window (w-control/dialog control))) (rect (w-control-showing control)))
    (when rect
      (if (logtest (w-window/style window) +w-ws-clipchildren+)
          (let due ((c control)) (w-control-due c) (mapc #'due (w-control-children c)))
          (w-invalidate window rect t))
      (w-contents-appear control))))

(defun w-contents-appear (control)
  "Have the windows inside CONTROL and inside the controls in it painted."
  (dolist (window (w-contained-windows control)) (when (w-shown? window) (w-appear window)))
  (mapc #'w-contents-appear (w-control-children control)))

(defun w-create-control (klass title style x y width height parent id &optional (wide t))
  "CreateWindowEx of the system class KLASS (upper case): a child control of the window PARENT, or inside the
control PARENT (D159: X and Y from its corner, notifications to it), at X, Y in its client pixels; a tooltip
control, a popup, belongs to its owner PARENT's window.  Its handle."
  (let* ((parent-control (w-control-of parent))
         (window (if parent-control (w-dialog/window (w-control/dialog parent-control)) (lookup-w-window parent)))
         (tooltip? (string= klass "TOOLTIPS_CLASS32")))
    (if (or (null window) (not (or tooltip? (logtest style +w-ws-child+))))      ; WS_CHILD of a window
        (w-fail 1406 0)
        (let* ((host (w-host window))
               (control (w-setup-control
                         (make-w-control (w-new-handle :control) host (ldb (byte 32 0) id) (w-control-kind klass style)
                                         (if tooltip? (logior style #x10000000) style)
                                         (+ x (if parent-control (w-control/x parent-control) 0))
                                         (+ y (if parent-control (w-control/y parent-control) 0))
                                         (max 0 width) (max 0 height) (or title "")))))
          (setf (w-control/parent control) (and (not tooltip?) parent-control)
                (w-control/wide control) wide
                (w-control/procedure-wide control) wide)
          (w-common-setup control)
          (w-attach-buddy control (car (last (w-dialog/controls host))))
          (call-with-mutex *w-windows-lock*
            (lambda ()
              (setf (gethash (w-control/handle control) *w-controls*) control
                    (w-dialog/controls host) (append (w-dialog/controls host) (list control)))))
          (w-control-appears control)
          (w-control/handle control)))))

(define-win32-both w-create-window-any ("user32.dll" (:callback "CreateWindowExA") (:callback "CreateWindowExW"))
    ((ex-style :uint) klass (title :text) (style :uint) (x :int) (y :int) (width :int) (height :int) parent menu)
  "Create a window: a child control of a system class (BUTTON, EDIT, STATIC, LISTBOX, COMBOBOX and comctl32's
progress bar, trackbar and up-down control), else a window of a class the program registered."
  (declare (ignore ex-style))
  (let ((name (and (>= klass #x10000) (string-upcase (w-window-text klass wide?)))))
    (cond ((and name (member name +w-system-classes+ :test #'string=))
           (let* ((handle (w-create-control name title style x y width height parent menu wide?)) (control (w-control-of handle)))
             (when control (w-edit-made (w-control/dialog control) control))
             handle))
          (t (w-create-window wide?)))))                           ; inside a control too (D160)

;;; The A functions of a program's own windows; the W ones are in +W-GUI-FUNCTIONS+.  Windows a program makes of a class
;;; it registered narrow have procedures that take narrow text, whichever function made the window.
(define-win32 w-register-class-narrow ("user32.dll" "RegisterClassA") ()
  "Register the caller's WNDCLASSA; the class atom." (w-register-class nil))
(define-win32 w-register-class-ex-narrow ("user32.dll" "RegisterClassExA") ()
  "Register the caller's WNDCLASSEXA; the class atom." (w-register-class nil t))
(define-win32 w-get-message-narrow ("user32.dll" :callback "GetMessageA") ()
  "GetMessage, a WM_CHAR's character narrow." (w-get-message nil))
(define-win32 w-def-window-proc-narrow ("user32.dll" :callback "DefWindowProcA") ()
  "DefWindowProc, a title's text narrow." (w-def-window-proc nil))

(defun w-container-geometry (control)
  "*W-CONTAINER-GEOMETRY*: where a window inside CONTROL may show on the screen (CONTROL's rectangle within the
controls it is inside, NIL while it is hidden) and CONTROL's corner on the screen (D160)."
  (let* ((window (w-dialog/window (w-control/dialog control))) (origin (w-client-rect window)))
    (flet ((screen-rect (c) (multiple-value-bind (x y width height) (w-control-rect c)
                              (let ((x1 (+ (first origin) x)) (y1 (+ (second origin) y))) (list x1 y1 (+ x1 width) (+ y1 height))))))
      (values (and (w-control-shown? control)
                   (fold-left (lambda (clip c) (w-intersection clip (screen-rect c))) (screen-rect control) (w-control-ancestors control)))
              (+ (first origin) (w-control/x control)) (+ (second origin) (w-control/y control))))))

(setq *w-container-geometry* #'w-container-geometry *w-container-window* #'w-control-of)

(defun w-destroy-control (control)
  "Destroy the child control CONTROL, the controls inside it first (D159): WM_DESTROY to its procedure, then gone
from its host."
  (let ((dialog (w-control/dialog control)) (rect (w-control-showing control)))
    (mapc #'w-destroy-control (w-control-children control))
    (mapc #'w-destroy (w-contained-windows control))                   ; the windows inside it (D160)
    (w-common-gone control)
    (w-send-control control #x2 0 0)
    (call-with-mutex *w-windows-lock*
      (lambda ()
        (remhash (w-control/handle control) *w-controls*)
        (setf (w-dialog/controls dialog) (remove control (w-dialog/controls dialog)))
        (dolist (c (w-dialog/controls dialog)) (when (eq (w-control/buddy c) control) (setf (w-control/buddy c) nil)))))
    (when (eq (w-dialog/focus dialog) control) (setf (w-dialog/focus dialog) nil))
    (when (eq (w-dialog/pressed dialog) control) (setf (w-dialog/pressed dialog) nil))
    (w-control-left dialog rect)))

(defun w-window-gone (window tell?)
  "WINDOW is gone (*W-WINDOW-GONE*): its child controls go too, each told by WM_DESTROY when TELL?."
  (let ((dialog (w-dialog-of (w-window/handle window))))
    (when dialog
      (when tell? (dolist (c (w-dialog/controls dialog)) (w-send-control c #x2 0 0)))
      (w-forget-dialog dialog))))

(defun w-child-input (window message x y buttons)
  "*W-CHILD-INPUT*: the mouse MESSAGE at the client point X, Y of WINDOW for the child control there (a button
released for the one pressed), its coordinates the control's; NIL for WINDOW itself."
  (let ((dialog (w-dialog-of (w-window/handle window))))
    (w-tooltips-see window message x y)
    (when (and dialog (<= #x200 message #x20E)
               ;; a tip with links over the point has the mouse (D161)
               (not (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
                      (declare (ignore x2 y2))
                      (w-tip-covers? (+ x1 x) (+ y1 y)))))
      (let ((control (or (and (= message +w-wm-lbuttonup+) (w-dialog/pressed dialog)) (w-control-at dialog x y))))
        (when control
          (list (w-control/handle control) (if (= message +w-wm-lbuttondown+) (w-double-click? control x y) message) buttons
                (logior (ldb (byte 16 0) (- x (w-control/x control))) (ash (ldb (byte 16 0) (- y (w-control/y control))) 16))))))))

(defvar *w-last-press* nil "The control the left button last went down on, when and where: (handle time x y).")

(defun w-double-click? (control x y)
  "WM_LBUTTONDOWN at X, Y on CONTROL, or WM_LBUTTONDBLCLK when it is the second press on it within half a second and
four pixels (D159: the classes of controls have CS_DBLCLKS)."
  (let ((now (get-internal-real-time)) (last *w-last-press*))
    (if (and last (= (first last) (w-control/handle control))
             (< (- now (second last)) (floor internal-time-units-per-second 2))
             (<= (abs (- x (third last))) 4) (<= (abs (- y (fourth last))) 4))
        (progn (setq *w-last-press* nil) #x203)
        (progn (setq *w-last-press* (list (w-control/handle control) now x y)) #x201))))

(defun w-key-input (window message)
  "*W-KEY-INPUT*: the key or character MESSAGE for WINDOW addressed to its focused child control, or NIL."
  (let* ((dialog (w-dialog-of (w-window/handle window))) (focus (and dialog (w-dialog/focus dialog))))
    (and focus (w-control-shown? focus) (cons (w-control/handle focus) (rest message)))))

(defun w-after-paint (window)
  "*W-AFTER-PAINT*: an ordinary window painted; its child controls are drawn over it, where it was to be painted
(*W-UPDATE*)."
  (let ((dialog (w-dialog-of (w-window/handle window))))
    (when (and dialog (not (w-dialog/real? dialog)) (w-window/visible window))
      (w-ask-colors dialog)
      (let ((*w-painting* t)) (w-draw-controls dialog)))))

(setq *w-child-input* #'w-child-input *w-key-input* #'w-key-input
      *w-after-paint* #'w-after-paint *w-window-gone* #'w-window-gone)

(define-win32 w-dispatch-message-any ("user32.dll" :callback "DispatchMessageW" "DispatchMessageA") (msg)
  "Send the MSG at MSG to its window's procedure, a child control's too; the result.  A mouse message is preceded
by WM_SETCURSOR to the window under the mouse, a control's host for a control, unless a window has the capture
(D161: Windows sends it as the mouse moves, before GetMessage returns; here the procedure may be called)."
  (let* ((b (w-read msg 32)) (control (w-control-of (u64 b 0))) (message (little-endian-u32 b 8)))
    (when (and (<= #x200 message #x20E) (zerop (w-gui/capture (current-w-gui)))
               (not (and control (eq (w-control/kind control) :tooltip))))    ; what W-TOOLTIPS-SEE posts
      (w-mouse-set-cursor (u64 b 0) message))
    (let ((target (or control (lookup-w-window (u64 b 0)))))
      (when target (w-click-activates (w-target-window target) message)))
    (if control
        (w-send-control control (little-endian-u32 b 8) (u64 b 16) (u64 b 24))
        (w-dispatch-message))))

(defun w-control-set-visible (control show?)
  "Show or hide CONTROL and have painted what changes."
  (let ((rect (w-control-showing control)))
    (setf (w-control/visible control) show?)
    (cond ((not show?) (w-control-left (w-control/dialog control) rect))
          ((null rect) (w-control-appears control)))))

(define-win32 w-show-window-any ("user32.dll" :callback "ShowWindow") (hwnd (show :int))
  "Show or hide a window or a child control; whether it was visible."
  (let ((control (w-control-of hwnd)))
    (if control
        (prog1 (if (w-control/visible control) 1 0)
          (unless (eq (w-control/visible control) (/= show 0))
            (w-control-set-visible control (/= show 0))
            (when (and (not (w-control/visible control)) (eq control (w-dialog/focus (w-control/dialog control))))
              (setf (w-dialog/focus (w-control/dialog control)) nil))))
        (w-show-window))))

(defun w-shift-control (control dx dy)
  "Move CONTROL and the controls inside it by DX, DY."
  (incf (w-control/x control) dx)
  (incf (w-control/y control) dy)
  (dolist (c (w-control-children control)) (w-shift-control c dx dy))
  (dolist (window (w-contained-windows control)) (w-shift window dx dy)))

(defun w-place-control (control x y width height)
  "Move CONTROL to X, Y in its parent's client pixels (its parent control's, D159, else its host's), the controls
inside it along, and size it, WIDTH and HEIGHT; NIL leaves a pair as it is."
  (let ((before (w-control-corners control)) (dialog (w-control/dialog control)) (showing? (w-control-showing control)))
    (when x
      (multiple-value-bind (ox oy) (w-control-origin control)
        (w-shift-control control (- (+ ox x) (w-control/x control)) (- (+ oy y) (w-control/y control)))))
    (when width (setf (w-control/width control) (max 0 width) (w-control/height control) (max 0 height)))
    (let ((after (w-control-corners control)))
      (when (and showing? (not (equal before after)))
        (if (member (w-control/kind control) '(:group :other))
            ;; the window shows through these
            (progn (w-control-left dialog before) (w-control-appears control))
            (progn
              (dolist (rect (w-subtract before after)) (w-control-left dialog rect))
              (if (some (lambda (other)
                          (and (not (eq other control)) (w-control-shown? other)
                               (w-region-intersect (list (w-control-corners other)) (list after))))
                        (w-dialog/controls dialog))
                  (let due ((c control)) (w-control-due c) (mapc #'due (w-control-children c)))
                  (w-redraw-control control))
              (w-contents-appear control)))))))

(define-win32 w-move-window-any ("user32.dll" :callback "MoveWindow") (hwnd (x :int) (y :int) (width :int) (height :int) nil)
  "Move and size a window or a child control."
  (let ((control (w-control-of hwnd)))
    (if control (progn (w-place-control control x y width height) 1) (w-move-window))))

(define-win32 w-set-window-pos ("user32.dll" :callback "SetWindowPos")
    (hwnd after (x :int) (y :int) (width :int) (height :int) (flags :uint))
  "Move, size, show or hide a window or a child control as FLAGS say (SWP_NOSIZE, SWP_NOMOVE, SWP_SHOWWINDOW,
SWP_HIDEWINDOW), and put a top-level window on top, at the bottom or below the window AFTER (unless SWP_NOZORDER) and
activate it (unless SWP_NOACTIVATE), which raises it; children keep their order."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd))
        (move? (not (logtest flags 2))) (size? (not (logtest flags 1))))
    (cond (control
           (w-place-control control (and move? x) y (and size? width) height)
           (when (logtest flags #xC0)
             (w-control-set-visible control (logtest flags #x40)))
           1)
          (window
           (when (or move? size?) (w-place-window window (and move? x) y (and size? width) height))
           (cond ((logtest flags #x40) (w-show window t nil))
                 ((logtest flags #x80) (w-show window nil)))
           (cond ((w-window/parent window))
                 ((and (not (logtest flags #x10)) (/= after 1) (w-may-activate? window)
                       (not (eq window (w-active-window (current-w-gui)))))
                  (w-activate window))
                 ((not (logtest flags 4))
                  (case after
                    ((0 #xFFFFFFFFFFFFFFFF) (w-restack window :top))           ; HWND_TOP, HWND_TOPMOST
                    (1 (w-restack window :bottom))                              ; HWND_BOTTOM
                    (t (let ((above (lookup-w-window after)))
                         (when (and above (null (w-window/parent above))) (w-restack window above)))))))
           1)
          (t (w-fail 1400 0)))))

(define-win32 w-is-window ("user32.dll" "IsWindow") (hwnd)
  "Whether HWND is a window or a child control that exists."
  (if (or (w-control-of hwnd) (lookup-w-window hwnd)) 1 0))

(define-win32 w-is-window-visible ("user32.dll" "IsWindowVisible") (hwnd)
  "Whether a window, or a child control and its window, is visible."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (if (and (w-control-shown? control) (w-window/visible (w-dialog/window (w-control/dialog control)))) 1 0))
          (window (if (w-shown? window) 1 0))
          (t 0))))

(define-win32 w-get-focus ("user32.dll" "GetFocus") ()
  "The control or window with the focus: SetFocus's window (or its focused control) while it is in the program's
topmost window, else that window or its focused control; 0 for none, and once the program lost the keyboard (D200)."
  (if (w-lost?) 0 (w-focus-handle (current-w-gui))))

(define-win32 w-get-client-rect ("user32.dll" "GetClientRect") (hwnd rect)
  "The client area's size of a window or child control, as a RECT from 0, 0."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (multiple-value-bind (x y width height) (w-control-rect control)
                     (declare (ignore x y))
                     (w-put-rect rect (list 0 0 width height)) 1))
          (window (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
                    (w-put-rect rect (list 0 0 (- x2 x1) (- y2 y1))) 1))
          (t (w-fail 1400 0)))))

(define-win32 w-get-window-rect ("user32.dll" "GetWindowRect") (hwnd rect)
  "The rectangle on the screen of a window or child control."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (multiple-value-bind (x y width height) (w-control-rect control)
                     (destructuring-bind (x1 y1 x2 y2) (w-client-rect (w-dialog/window (w-control/dialog control)))
                       (declare (ignore x2 y2))
                       (w-put-rect rect (list (+ x1 x) (+ y1 y) (+ x1 x width) (+ y1 y height))) 1)))
          (window (w-put-rect rect (list (w-window/x window) (w-window/y window)
                                         (+ (w-window/x window) (w-window/width window)) (+ (w-window/y window) (w-window/height window))))
                  1)
          (t (w-fail 1400 0)))))

(define-win32 w-invalidate-rect ("user32.dll" "InvalidateRect") (hwnd rect (erase :int))
  "Ask for a window's client area (RECT, or all of it) to be painted, or draw a child control again."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (w-redraw-control control) 1)
          (window (w-invalidate window (if (= rect 0) nil (w-get-rect rect)) (/= erase 0)) 1)
          ((= hwnd 0) (w-refresh-all) 1)
          (t 0))))

(define-win32 w-validate-rect ("user32.dll" "ValidateRect") (hwnd rect)
  "Take RECT, or all of it, out of a window's region to paint."
  (let ((window (lookup-w-window hwnd)))
    (cond ((and window (= rect 0)) (w-painted window) 1)
          (window (when (w-window/invalid window)
                    (let ((left (w-region-subtract (w-window/region window) (list (w-get-rect rect)))))
                      (if left
                          (setf (w-window/region window) left (w-window/invalid window) (w-bounds left))
                          (w-painted window))))
                  1)
          ((w-control-of hwnd) 1)
          (t (w-fail 1400 0)))))

;;; class procedures in ring 3's terms

(defun w-class-procedure-address (&optional (wide? t))
  "The address DJOS gives every procedure of its own classes (a control's, a dialog's): DjosWindowProcW's, or
DjosWindowProcA's for narrow text, which
runs the right one for the window it is called for."
  (w-function-address (if wide? "DjosWindowProcW" "DjosWindowProcA")))

(defun w-class-procedure-address? (address)
  "Whether ADDRESS is W-CLASS-PROCEDURE-ADDRESS's, for wide or narrow text."
  (or (= address (w-class-procedure-address t)) (= address (w-class-procedure-address nil))))

(defun w-class-procedure (hwnd message wparam lparam wide?)
  "Run the procedure of HWND's class, a control's or a dialog's, the message's text wide or narrow; its result."
  (let ((control (w-control-of hwnd)) (dialog (w-dialog-of hwnd)))
    (cond (control (w-control-default control message wparam lparam wide?))
          ((and dialog (w-dialog/real? dialog))
           (w-call-procedure (lambda (message wparam lparam)
                               (funcall (w-dialog-procedure dialog) (w-dialog/window dialog) message wparam lparam))
                             (w-dialog/wide dialog) hwnd message wparam lparam wide?))
          (t 0))))

(define-win32-both w-djos-window-proc ("user32.dll" (:callback "DjosWindowProcA") (:callback "DjosWindowProcW")) (hwnd (message :uint) wparam lparam)
  "The procedure of DJOS's own classes, as ring 3 sees it: GetWindowLongPtr(GWLP_WNDPROC) of a control or dialog."
  (w-class-procedure hwnd message wparam lparam wide?))

(define-win32-both w-call-window-proc ("user32.dll" (:callback "CallWindowProcA") (:callback "CallWindowProcW"))
    (procedure hwnd (message :uint) wparam lparam)
  "Call the window procedure PROCEDURE, which a subclass kept: DJOS's own class procedure, or the program's, with
the message's text as that one takes it (W-PROCEDURE-OF, W-CALL-PROCEDURE)."
  (multiple-value-bind (address to-wide?) (w-procedure-of procedure wide?)
    (cond ((= address 0) 0)
          ((w-class-procedure-address? address) (w-class-procedure hwnd message wparam lparam wide?))
          (t (w-call-procedure address to-wide? hwnd message wparam lparam wide?)))))

(define-win32-both w-def-dlg-proc ("user32.dll" (:callback "DefDlgProcA") (:callback "DefDlgProcW")) (hwnd (message :uint) wparam lparam)
  "The dialog's default procedure."
  (let ((dialog (w-dialog-of hwnd))) (if dialog (w-dialog-default dialog message wparam lparam wide?) 0)))

(defconstant +w-procedure-handles+ #xFFFF0000 "The first of the values that stand for a window procedure (W-PROCEDURE-VALUE).")

(defun w-procedure-value (address procedure-wide? wide?)
  "The window procedure ADDRESS, which takes wide text if PROCEDURE-WIDE?, as GetWindowLongPtrW (WIDE?) or A gives it:
the address, or when the two differ a handle that only CallWindowProc and SetWindowLongPtr understand, as on Windows."
  (if (eq (not procedure-wide?) (not wide?))
      address
      (let* ((gui (main-w-gui)) (entry (cons address (and procedure-wide? t)))
             (k (position entry (w-gui/procedures gui) :test #'equal)))
        (unless k
          (setq k (length (w-gui/procedures gui)))
          (setf (w-gui/procedures gui) (append (w-gui/procedures gui) (list entry))))
        (+ +w-procedure-handles+ k))))

(defun w-procedure-of (value wide?)
  "The address of the window procedure VALUE, a handle of W-PROCEDURE-VALUE's or an address, and whether it takes wide
text: DJOS's own procedures as their addresses say, another address as WIDE? does, the function that was given it."
  (let ((entry (and (<= +w-procedure-handles+ value #xFFFFFFFF)
                    (nth (- value +w-procedure-handles+) (w-gui/procedures (main-w-gui))))))
    (cond (entry (values (car entry) (cdr entry)))
          ((w-class-procedure-address? value) (values value (= value (w-class-procedure-address t))))
          (t (values value wide?)))))

(define-win32 w-is-window-unicode ("user32.dll" "IsWindowUnicode") (hwnd)
  "Whether the procedure of the window or control HWND takes wide text."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (w-truth (cond (control (w-control/procedure-wide control)) (window (w-window/wide window))))))

(defun w-long (hwnd index &optional (wide? t))
  "GetWindowLongPtr's value of HWND at INDEX, a signed offset: GWLP_WNDPROC (for the A function without WIDE?),
GWLP_ID, GWL_STYLE, GWLP_HWNDPARENT, GWLP_HINSTANCE, else what SetWindowLongPtr put there (0)."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (flet ((stored (longs) (or (cdr (assoc index longs)) 0)))
      (cond (control
             (case index
               (-4 (let ((procedure-wide? (w-control/procedure-wide control)))
                     (w-procedure-value (or (w-control/procedure control) (w-class-procedure-address procedure-wide?))
                                        procedure-wide? wide?)))
               (-12 (w-control/id control))
               (-16 (w-control/style control))
               (-8 (w-window/handle (w-dialog/window (w-control/dialog control))))
               (t (stored (w-control/longs control)))))
            (window
             (case index
               (-4 (let ((p (w-window/procedure window)) (procedure-wide? (w-window/wide window)))
                     (w-procedure-value (if (functionp p) (w-class-procedure-address procedure-wide?) p) procedure-wide? wide?)))
               (-16 (w-window/style window))
               (-6 (or (w-class/instance (w-window/class window)) 0))
               (-8 (let ((parent (w-window/parent window))) (if parent (w-window/handle parent) 0)))
               (t (stored (w-window/longs window)))))
            (t (w-fail 1400 0))))))

(defun w-set-long (hwnd index value &optional (wide? t))
  "SetWindowLongPtr: put VALUE at INDEX of HWND, a new procedure at GWLP_WNDPROC (a subclass, or DJOS's own class
procedure back); the value before.  The new procedure takes wide text if WIDE?, narrow for the A function; one given
back, a handle or DJOS's own, takes what it did."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)) (old (w-long hwnd index wide?)))
    (flet ((store (longs) (cons (cons index value) (remove index longs :key #'car))))
      (cond (control
             (case index
               (-4 (multiple-value-bind (address procedure-wide?) (w-procedure-of value wide?)
                     (setf (w-control/procedure control) (if (w-class-procedure-address? address) nil address)
                           (w-control/procedure-wide control) procedure-wide?)))
               (-12 (setf (w-control/id control) value))
               ((-16 -8))
               (t (setf (w-control/longs control) (store (w-control/longs control))))))
            (window
             (case index
               (-4 (multiple-value-bind (address procedure-wide?) (w-procedure-of value wide?)
                     (setf (w-window/procedure window)
                           (let ((dialog (w-dialog-of hwnd)))
                             (if (and dialog (w-dialog/real? dialog) (w-class-procedure-address? address))
                                 (w-dialog-procedure dialog)
                                 address))
                           (w-window/wide window) (if (functionp (w-window/procedure window))
                                                      (w-dialog/wide (w-dialog-of hwnd))
                                                      procedure-wide?))))
               ((-16 -6 -8))
               (t (setf (w-window/longs window) (store (w-window/longs window))))))))
    old))

(define-win32-both w-get-window-long-ptr ("user32.dll" ("GetWindowLongPtrA") ("GetWindowLongPtrW")) (hwnd (index :int))
  "A window's or control's value at INDEX."
  (ldb (byte 64 0) (w-long hwnd index wide?)))
(define-win32 w-get-window-long ("user32.dll" "GetWindowLongW" "GetWindowLongA") (hwnd (index :int))
  "A window's or control's value at INDEX, 32 bits of it."
  (ldb (byte 32 0) (w-long hwnd index)))
(define-win32-both w-set-window-long-ptr ("user32.dll" ("SetWindowLongPtrA") ("SetWindowLongPtrW")) (hwnd (index :int) value)
  "Put VALUE at INDEX of a window or control; the value before."
  (ldb (byte 64 0) (w-set-long hwnd index value wide?)))
(define-win32 w-set-window-long ("user32.dll" "SetWindowLongW" "SetWindowLongA") (hwnd (index :int) (value :int))
  "Put the 32-bit VALUE at INDEX of a window or control; the value before, 32 bits of it."
  (ldb (byte 32 0) (w-set-long hwnd index value)))
