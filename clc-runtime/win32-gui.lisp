;;; -*- mode: lisp; -*-
;;; win32-gui.lisp - Win32 GUI programs (D123): USER32 and GDI32 on a canvas, resources, a registry
;;;
;;; A Win32 program's windows are drawn on one screen canvas (graphics.lisp), the desktop under them.
;;; Calls that send messages to a window procedure (CreateWindowExW, DispatchMessageW, ...) are
;;; :CALLBACK functions: they run on the program's Lisp thread (win32.lisp), which calls ring 3 back
;;; with %W-CALL-BACK.  GetMessageW waits on the program's own thread.  Input comes from the mouse
;;; (WIN32-MOUSE), routed to the window under the point (or the one holding the capture), and from the
;;; keyboards (W-KEYBOARD-HOOK, D198), routed to the program that has the keyboard; WIN32-MOUSE and
;;; WIN32-KEY make input from Lisp.

(in-package "DJOS-SYSTEM")

;;; ---- state

(defstruct (w-input (:conc-name w-input/) (:predicate w-input?) (:constructor make-w-input ()) (:copier nil))
  "What AttachThreadInput makes threads share (W-ATTACH): the focus, the capture, the keys and buttons down."
  (focus 0)                             ; the window SetFocus gave the focus (D157), or 0
  (active nil)                          ; the top-level window last shown or given the focus; :NONE after threads parted
  (heard 0)                             ; the top-level window that last heard from WM_ACTIVATE that it is active, or 0 (D201)
  (held nil)                            ; while windows hear that another becomes active: what still has the focus, or 0
  (front 0)                             ; when it last came to the foreground (W-FOREGROUND), 0 never
  (capture 0)
  (keys '())                            ; the virtual keys down, as the input events said (D159)
  (buttons 0))                          ; the MK_ bits of the buttons down

(defstruct (w-gui (:conc-name w-gui/) (:predicate w-gui?) (:constructor make-w-gui (handles thread process)) (:copier nil))
  "One thread's GUI state: its message queue, input state and timers; its windows name it.  HANDLES is one table for all
threads of a program, and what else they share, CLASSES, PROCEDURES and POINT, is in the program's first (MAIN)."
  (handles nil :read-only t)            ; handle -> object (DCs, bitmaps, menus, accelerators, keys)
  (thread nil)                          ; its W-THREAD
  (main nil)                            ; the program's first W-GUI, itself for that one
  (serving 0)                           ; how many messages sent by other threads it is in (InSendMessage)
  (classes '())                         ; W-CLASS
  (posted '())                          ; posted messages, oldest first: (hwnd message wparam lparam)
  (kept nil)                            ; the one of POSTED that PeekMessage looked at and left: the next message (D198)
  (told nil)                            ; in the first: T once the program heard that it has the keyboard, :LOST once that it lost
                                        ; it (W-TELL-KEYBOARD, D200)
  (typed '())                           ; what the keys that went down type, (vk . character code), for TranslateMessage
  (input '())                           ; input messages, oldest first
  (quit nil)                            ; PostQuitMessage's code, once called
  (seen '())                            ; what was queued when the program last looked (W-QUEUED's items)
  (timers '())                          ; (hwnd id milliseconds procedure due)
  (shared (make-w-input))               ; its W-INPUT, that of the threads attached to it too
  (point (cons 0 0))                    ; where the mouse is, on the screen
  (lock (make-mutex :name "win32 input") :read-only t)
  (idle :never)                         ; T while GetMessageW waits with nothing to do; :NEVER before it first looked
  (paints 0)                            ; BeginPaint calls
  (seed 1)                              ; rand's
  ;; D161: the cursor SetCursor or WM_SETCURSOR chose (0: none), ShowCursor's count, the system's cursors by IDC_
  (cursor 0)
  (cursor-count 0)
  (stock-cursors (make-hash-table) :read-only t)
  ;; D164: its program, and what other programs asked of it (W-REQUESTs, oldest first)
  (process nil :read-only t)
  (requests '())
  ;; the window procedures given out as handles, oldest first: (address . wide?) (W-PROCEDURE-VALUE)
  (procedures '()))

(defun w-gui/focus (gui) "GUI's input state's W-INPUT/FOCUS." (w-input/focus (w-gui/shared gui)))
(defun (setf w-gui/focus) (value gui)
  "Make VALUE the window with the focus for GUI's thread and those attached to it."
  (setf (w-input/focus (w-gui/shared gui)) value))
(defun w-gui/active (gui) "GUI's input state's W-INPUT/ACTIVE." (w-input/active (w-gui/shared gui)))
(defun (setf w-gui/active) (value gui)
  "Make VALUE the active window for GUI's thread and those attached to it."
  (setf (w-input/active (w-gui/shared gui)) value))
(defun w-gui/heard (gui) "GUI's input state's W-INPUT/HEARD." (w-input/heard (w-gui/shared gui)))
(defun (setf w-gui/heard) (value gui)
  "Set the HEARD of the input GUI's thread shares."
  (setf (w-input/heard (w-gui/shared gui)) value))
(defun w-gui/held (gui) "GUI's input state's W-INPUT/HELD." (w-input/held (w-gui/shared gui)))
(defun (setf w-gui/held) (value gui)
  "Set the HELD of the input GUI's thread shares."
  (setf (w-input/held (w-gui/shared gui)) value))
(defun w-gui/capture (gui) "GUI's input state's W-INPUT/CAPTURE." (w-input/capture (w-gui/shared gui)))
(defun (setf w-gui/capture) (value gui)
  "Make VALUE the window that has the mouse for GUI's thread and those attached to it."
  (setf (w-input/capture (w-gui/shared gui)) value))
(defun w-gui/keys (gui) "GUI's input state's W-INPUT/KEYS." (w-input/keys (w-gui/shared gui)))
(defun (setf w-gui/keys) (value gui)
  "Make VALUE the keys that are down for GUI's thread and those attached to it."
  (setf (w-input/keys (w-gui/shared gui)) value))
(defun w-gui/buttons (gui) "GUI's input state's W-INPUT/BUTTONS." (w-input/buttons (w-gui/shared gui)))
(defun (setf w-gui/buttons) (value gui)
  "Make VALUE the mouse buttons that are down for GUI's thread and those attached to it."
  (setf (w-input/buttons (w-gui/shared gui)) value))

(defstruct (w-request (:conc-name w-request/) (:constructor make-w-request (function)) (:copier nil))
  "Something one program asks of another's Lisp thread (D164): FUNCTION, called there with no arguments, as a
message sent to one of its windows or a call of one of its COM objects; once called, DONE and its RESULT."
  (function nil :read-only t) (done nil) (result 0))

(defstruct (w-class (:conc-name w-class/) (:predicate w-class?)
                    (:constructor make-w-class (name atom procedure brush menu instance &optional (cursor 0) (wide t) (style 0))) (:copier nil))
  "A window class registered by name and atom, supplying the procedure, background BRUSH and menu for new windows,
and its windows' CURSOR (D161: a handle, 0 none).  SetClassLongPtr (D162) changes the cursor and the brush.
WIDE is NIL for a class registered by RegisterClassA or RegisterClassExA: its procedure takes narrow text."
  (wide t :read-only t) (style 0 :read-only t)             ; CS_HREDRAW 2, CS_VREDRAW 1: a new size paints it all
  (name nil :read-only t) (atom nil :read-only t) (procedure nil :read-only t)
  (brush nil) (menu nil :read-only t) (instance nil :read-only t)
  (cursor 0))

(defstruct (w-window (:conc-name w-window/) (:predicate w-window?)
                     (:constructor make-w-window (handle gui class procedure style title x y width height menu
                                                  &optional parent))
                      (:copier nil))
  "A window's identity, owner, appearance and screen rectangle in pixels. INVALID bounds REGION, the part of
the client area awaiting repaint, in client coordinates.  A child window (D157) has its PARENT; its rectangle is
on the screen too, and moves with the parent's."
  (handle nil :read-only t) (gui nil :read-only t) (class nil :read-only t)
  procedure                             ; a ring-3 address, or a Lisp function of (window message wparam lparam): a dialog's (D155);
                                        ; SetWindowLongPtr may change it (D156)
  (wide t)                              ; whether PROCEDURE takes wide text: as its class was registered, then as
                                        ; SetWindowLongPtrA or W set it
  (style nil :read-only t) (title nil)
  x y width height                      ; the window's rectangle on the screen
  (menu nil :read-only t)                                  ; its menu's handle, or 0
  (parent nil)                                             ; a child window's parent window (D157; SetParent, D158), or NIL
  (ex-style 0)                                             ; CreateWindowEx's extended style (D158)
  (owner nil)                                              ; a top-level window's owner, which stays below it, or NIL
  (container nil)                                          ; D160: the control it is inside (its parent is that control's window)
  (visible nil)
  (enabled t)                           ; NIL: no input (EnableWindow, or a modal dialog's owner, D155)
  (longs '())                           ; SetWindowLongPtr's values by index, (index . value) each (D156)
  (surface nil)                         ; a top-level window's pixels, a canvas, and its descendants' (W-SURFACE)
  (invalid nil)                         ; the region to paint's bounds, (x1 y1 x2 y2), empty ones too, or NIL
  (region '())                          ; the region's rectangles
  (inside '())                          ; rectangles where only its controls are to be drawn, not the window
  (frame nil)                           ; whether its frame was painted over
  (erase nil))

(defstruct (w-bitmap (:conc-name w-bitmap/)
                     (:predicate w-bitmap?) (:constructor make-w-bitmap (width height pixels &optional (bits 32))) (:copier nil))
  "A GDI bitmap with dimensions in pixels and pixel bytes in the screen canvas's format; BITS 1 for a monochrome
one (D160: its pixels black or white)."
  (width nil :read-only t) (height nil :read-only t) (pixels nil :read-only t) (bits 32 :read-only t))                  ; pixels: an (UNSIGNED-BYTE 8) array in the screen's format

;; before W-DC's slot defaults, which read it: a constant used before its DEFCONSTANT is a special variable to the
;; host's compiler and a constant to the target's, which reads every file's definitions first
(defconstant +w-stock-base+ #x00800000 "GetStockObject's handles: this plus 4 times the object.")

(defstruct (w-dc (:conc-name w-dc/) (:predicate w-dc?) (:constructor make-w-dc (window bitmap)) (:copier nil))
  "A device context targeting a window's client area or, for a memory context, the selected bitmap; its text
color, background color and mode (D158), COLORREFs and 1 TRANSPARENT or 2 OPAQUE."
  (window nil :read-only t)                                ; a window's client area, or NIL: a memory DC
  bitmap                                ; the selected bitmap's handle
  (text-color 0) (background-color #xFFFFFF) (background-mode 2)
  ;; D159: the selected pen, brush and font (handles; stock objects at first), the current position, the clip
  ;; region (rectangles in the DC's coordinates, or NIL) and the DC_BRUSH and DC_PEN colors
  (pen (+ +w-stock-base+ (* 4 7))) (brush +w-stock-base+) (font (+ +w-stock-base+ (* 4 13)))
  (position (cons 0 0)) (clip nil) (dc-brush-color #xFFFFFF) (dc-pen-color 0)
  ;; D160: SetTextAlign's flags, SetArcDirection's direction (1 counterclockwise), and for a control's DC (owner
  ;; and custom drawing) the control's corner in its window's client area, (dx . dy), and the screen rectangles it
  ;; may draw on, or NIL
  (text-align 0) (arc-direction 1) (shift nil) (bounds nil))

(defstruct (w-brush (:conc-name w-brush/) (:predicate w-brush?) (:constructor make-w-brush (color)) (:copier nil))
  "A solid brush (D158): its COLORREF."
  (color 0 :read-only t))

(defstruct (w-menu-item (:conc-name w-menu-item/) (:predicate w-menu-item?)
                        (:constructor make-w-menu-item (text id flags items)) (:copier nil))
  "A menu entry with its label, command ID, flags, optional submenu entries and current check state."
  (text nil :read-only t) (id nil :read-only t) (flags nil :read-only t) (items nil :read-only t)
  (checked nil))

(defvar *w-desktop* nil
  "The console's text (a CONSOLE-PICTURE), which the desktop shows under the windows (D199), or NIL: a plain color.")
(defvar *w-screen* nil "The screen's canvas, composed of the windows' surfaces (W-COMPOSE), made when the first window is.")
(defvar *w-windows* '() "The windows of every program, topmost first.")
(defvar *w-dragging* nil
  "The GUI state of the program in DoDragDrop, which has the mouse and keyboard meanwhile, as Windows' mouse capture
gives them to it (D164), or NIL.")
(defvar *w-windows-lock* (make-mutex :name "win32 windows")
  "Mutex protecting changes to the shared window list and allocation of GUI handle numbers.")
(defvar *w-next-handle* #x10010
  "Next GUI handle to issue across all programs; successive handles are four apart.")
(defvar *w-child-input* nil
  "D156, set by win32-dialogs.lisp: a function of (window message x y buttons) addressing mouse input at the client
point X, Y of WINDOW to a child control there: the message, (hwnd message wparam lparam), or NIL.")
(defvar *w-key-input* nil
  "D156, set by win32-dialogs.lisp: a function of (window message) addressing a key or character message for
WINDOW to its focused child control: the message, or NIL.")
(defvar *w-after-paint* nil
  "D156, set by win32-dialogs.lisp: a function of (window) called after WINDOW's procedure had WM_PAINT, which draws
its child controls.")
(defvar *w-popups* '() "The combo boxes whose list is down, the last first: a W-CONTROL/POPUP each, over all windows.")
(defvar *w-overlays* nil
  "Set by win32-tooltips.lisp: a function giving the screen rectangles drawn over the windows, the tips'.")
(defvar *w-container-geometry* nil
  "D160, set by win32-dialogs.lisp: a function of (control) giving for a window inside the control CONTROL the
screen rectangle it may show in (NIL while the control is hidden) and the screen point its position is relative to,
the control's corner: three values.")
(defvar *w-window-gone* nil
  "D156, set by win32-dialogs.lisp: a function of (window tell?) called when WINDOW is gone, which forgets its child
controls, sending each WM_DESTROY when TELL?.")
(defvar *w-registry* (make-hash-table :test 'equal)
  "The registry: a key's path (upper case, from HKEY_...) -> its values (name, upper case -> (type . octets)).")

(defconstant +w-border+ 3 "Thickness in pixels of each edge of a bordered window.")
(defconstant +w-caption+ 18 "Height in pixels reserved above the client area for a window caption.")
(defconstant +w-menu-bar+ 18 "Height in pixels reserved above the client area for a menu bar.")
(defconstant +w-default-bitmap+ #x00800100 "A memory DC's first bitmap (1x1).")

(defun current-w-gui ()
  "Return the running thread's GUI state, creating it on first use; the program's first where no thread of its runs."
  (let ((thread *w-thread*) (main (win32/gui *w*)))
    (cond ((if thread (w-thread/gui thread) main))
          ((and main (null (w-gui/thread main)))                  ; made where no thread ran: this one's
           (setf (w-gui/thread main) thread (w-thread/gui thread) main))
          (t (let ((gui (make-w-gui (if main (w-gui/handles main) (make-hash-table)) thread *w-process*)))
               (setf (w-gui/main gui) (or main gui)
                     (win32/guis *w*) (append (win32/guis *w*) (list gui)))
               (unless main (setf (win32/gui *w*) gui))
               (when thread (setf (w-thread/gui thread) gui))
               gui)))))

(defun main-w-gui ()
  "The GUI state that holds what the threads of the current program share."
  (w-gui/main (current-w-gui)))

(defun w-own-gui? (gui)
  "Whether GUI is of a thread of the current program, in whose memory its messages' addresses are."
  (eq (w-gui/process gui) *w-process*))

(defun w-elsewhere? (gui)
  "Whether GUI is of another thread of the current program, which its windows' messages go to."
  (and (w-own-gui? gui) (not (eq gui (if *w-thread* (w-thread/gui *w-thread*) (win32/gui *w*))))))

(defun w-gui-ended? (gui)
  "Whether the program or the thread whose GUI state GUI is has ended (D164)."
  (let ((process (w-gui/process gui)) (thread (w-gui/thread gui)))
    (or (null process) (process/exit-code process) (process/signal process)
        (and thread (w-thread/exit-code thread) t))))

(defun w-serve-requests (gui)
  "Do what other threads asked of GUI, the running thread's (W-ASK), oldest first: only on its Lisp thread inside
one of its calls, where ring 3 may be called; whether there was anything (D164)."
  (when *w-invokes*
    (let next ((any? nil))
      (let ((request (call-with-mutex (w-gui/lock gui) (lambda () (pop (w-gui/requests gui))))))
        (if (null request)
            any?
            (progn (incf (w-gui/serving gui))
                   (setf (w-request/result request)
                         (unwind-protect (handler-case (funcall (w-request/function request)) (error () 0))
                           (decf (w-gui/serving gui)))
                         (w-request/done request) t)
                   (next t)))))))

(defun w-ask (gui function &key (wait? t))
  "Have the thread whose GUI state is GUI, of any program, call FUNCTION on its Lisp thread, where its message loop or any other
wait of its serves it (W-SERVE-REQUESTS), as Windows delivers a message sent to another thread's window (D164);
With WAIT?, its result (0 when that thread ends first), the running thread serving what others ask of it
meanwhile, so that two threads asking each other at once both go on, and for the running thread's own GUI the
call made now; without, NIL at once, the call queued even for the running thread (as SendNotifyMessage's)."
  (let ((mine (and *w* (if *w-thread* (w-thread/gui *w-thread*) (win32/gui *w*)))))
    (if (and wait? (eq gui mine))
        (funcall function)
        (let ((request (make-w-request function)))
          (call-with-mutex (w-gui/lock gui)
            (lambda () (setf (w-gui/requests gui) (append (w-gui/requests gui) (list request)) (w-gui/idle gui) nil)))
          (when wait?
            (let next ()
              (cond ((w-request/done request) (w-request/result request))
                    ((w-gui-ended? gui) 0)
                    ((and mine (w-serve-requests mine)) (next))
                    (t (w-unlocked (lambda () (sleep 1/100))) (next)))))))))

(defun w-send-across (window message wparam lparam &optional (wide? t))
  "W-SEND MESSAGE to WINDOW, of this program or another's (D164: on that program's Lisp thread, W-ASK); its result."
  (w-ask (w-window/gui window) (lambda () (w-send window message wparam lparam wide?))))

(defun w-new-handle (object)
  "Assign OBJECT a fresh handle in this program's GUI table and return the handle."
  (let ((h (call-with-mutex *w-windows-lock* (lambda () (prog1 *w-next-handle* (incf *w-next-handle* 4))))))
    (setf (gethash h (w-gui/handles (current-w-gui))) object)
    h))

(defun w-object (handle)
  "Look up HANDLE in the current program's GUI table, returning NIL if it is absent."
  (gethash handle (w-gui/handles (current-w-gui))))

(defun lookup-w-window (handle)
  "Find the window with HANDLE in the shared window list, or return NIL."
  (find handle *w-windows* :key #'w-window/handle))

(defun w-s32 (value)
  "Interpret the low 32 bits of VALUE as a signed Windows LONG."
  (let ((v (ldb (byte 32 0) value))) (if (logbitp 31 v) (- v #x100000000) v)))
(defun w-s16 (value)
  "Sign-extend the low 16 bits of VALUE to a Lisp integer."
  (let ((v (ldb (byte 16 0) value))) (if (logbitp 15 v) (- v #x10000) v)))

(defun w-get-rect (address)
  "Read the RECT at ADDRESS as a list of signed left, top, right and bottom coordinates."
  (let ((b (w-read address 16)))
    (list (w-s32 (little-endian-u32 b 0)) (w-s32 (little-endian-u32 b 4)) (w-s32 (little-endian-u32 b 8)) (w-s32 (little-endian-u32 b 12)))))

(defun w-put-rect (address rect)
  "Write RECT's four coordinates as consecutive 32-bit fields at ADDRESS in program memory."
  (let ((b (make-array 16 :element-type '(unsigned-byte 8))))
    (for-each-from 0 4 rect (lambda (i v) (put-u32 b i (ldb (byte 32 0) v))))
    (w-write address b)))

(defun w-tick ()
  "Return the low 32 bits of the millisecond clock for message and timer timestamps."
  (ldb (byte 32 0) (floor (* (get-internal-real-time) 1000) internal-time-units-per-second)))

;;; ---- the screen

(defun w-screen ()
  "Get or create the desktop canvas, starting display and mouse handling when available. Use a 640
by 480 canvas without a framebuffer.  From then on the console's text is the desktop, under the windows (D199)."
  (or *w-screen*
      (let* ((fb (framebuffer))
             (canvas (if fb (make-canvas) (make-canvas :framebuffer nil :width 640 :height 480))))
        (setq *w-screen* canvas)
        (when fb
          (let ((picture (make-console-picture (canvas/width canvas) (canvas/height canvas))))
            (when picture
              (redirect-console t)
              (update-console-picture picture)
              (setq *w-desktop* picture))))
        (w-compose (w-canvas-rect canvas))
        (when fb
          (start-canvas-flusher canvas :interval 1/30 :before #'w-update-desktop
                                                      :after (lambda () (redirect-console nil))))
        ;; The PS/2 or Hyper-V mouse moves the pointer and clicks (D124, D127).
        (when (and fb (mouse-start :width (canvas/width canvas) :height (canvas/height canvas)))
          (add-mouse-hook #'w-mouse-hook)
          (multiple-value-bind (x y) (mouse-position) (set-canvas-cursor canvas x y)))
        (when fb (setq *keyboard-hook* #'w-keyboard-hook))               ; D198
        canvas)))

(defun w-update-desktop ()
  "Show what the console wrote since the last time, where no window covers it.  The flusher's thread calls it."
  (let ((changed (and *w-desktop* (update-console-picture *w-desktop*))))
    (when changed (w-compose changed))))

(defvar *w-mouse-buttons* 0 "The mouse's buttons at its last packet.")

(defun w-mouse-hook (x y buttons)
  "The mouse's packet: the pointer moves; each button that changed is a press or a release at X, Y,
else the move is a WM_MOUSEMOVE."
  (let ((canvas *w-screen*))
    (when canvas (set-canvas-cursor canvas x y)))
  (let ((old *w-mouse-buttons*))
    (setq *w-mouse-buttons* buttons)
    (if (= old buttons)
        (win32-mouse x y)
        (dolist (b '((1 . :left) (2 . :right) (4 . :middle)))
          (unless (eq (logtest (car b) old) (logtest (car b) buttons))
            (win32-mouse x y :button (cdr b) :down (logtest (car b) buttons)))))))

(declaim (inline w-color))
(defun w-color (red green blue)
  "Pack RED, GREEN and BLUE into a canvas pixel for GUI drawing."
  (rgb red green blue))

(defun w-desktop-color ()
  "Return the teal pixel used to fill the desktop behind the windows where the console has no text grid."
  (w-color 0 128 128))

(defun w-has-caption? (style)
  "Test whether STYLE contains both bits of WS_CAPTION."
  (= (logand style #xC00000) #xC00000))
(defun w-has-border? (style)
  "Test whether STYLE calls for a border, dialog frame or sizing frame."
  (logtest style #xC40000))

(defun w-nonclient (style menu-p)
  "The frame's widths: left, top, right, bottom."
  (let ((b (if (w-has-border? style) +w-border+ 0)))
    (list b (+ b (if (w-has-caption? style) +w-caption+ 0) (if menu-p +w-menu-bar+ 0)) b b)))

(defun w-client-rect (window)
  "The client area on the screen: x1 y1 x2 y2."
  (destructuring-bind (l top r bottom)
      (w-nonclient (w-window/style window) (/= (w-window/menu window) 0))
    (let ((x (w-window/x window)) (y (w-window/y window)))
      (list (+ x l) (+ y top)
            (max (+ x l) (- (+ x (w-window/width window)) r))
            (max (+ y top) (- (+ y (w-window/height window)) bottom))))))

(defun w-ancestors (window)
  "WINDOW's parent, its parent's, and so on to the top-level window."
  (let ((parent (w-window/parent window))) (and parent (cons parent (w-ancestors parent)))))

(defun w-top-level (window)
  "The top-level window WINDOW is, or is a descendant of."
  (let ((parent (w-window/parent window))) (if parent (w-top-level parent) window)))

(defun w-container-clip (window)
  "Where WINDOW, inside a control (D160), may show on the screen, or NIL while the control is hidden; T for a
window inside none."
  (let ((container (w-window/container window)))
    (if (and container *w-container-geometry*) (values (funcall *w-container-geometry* container)) t)))

(defun w-shown? (window)
  "Whether WINDOW and every ancestor of it are visible, and the controls they are inside (D160) shown."
  (and (w-window/visible window) (every #'w-window/visible (w-ancestors window))
       (every #'w-container-clip (cons window (w-ancestors window)))))

(defun w-usable? (window)
  "Whether WINDOW and every ancestor of it are enabled, so that it takes input."
  (and (w-window/enabled window) (every #'w-window/enabled (w-ancestors window))))

(defun w-children (window)
  "WINDOW's child windows, topmost first."
  (remove window *w-windows* :key #'w-window/parent :test-not #'eq))

(defun w-descendant? (window ancestor)
  "Whether WINDOW is ANCESTOR or a descendant of it."
  (or (eq window ancestor) (and (member ancestor (w-ancestors window)) t)))

(defun w-intersection (left right)
  "The rectangle (x1 y1 x2 y2) where LEFT and RIGHT overlap, empty ones as they come."
  (destructuring-bind (a1 b1 a2 b2) left
    (destructuring-bind (c1 d1 c2 d2) right
      (list (max a1 c1) (max b1 d1) (min a2 c2) (min b2 d2)))))

(defun w-container-limit (rect window)
  "RECT within the rectangles of the controls WINDOW and its ancestors are inside (D160)."
  (fold-left (lambda (clip w)
               (let ((limit (w-container-clip w)))
                 (cond ((eq limit t) clip) (limit (w-intersection clip limit)) (t (list 0 0 0 0)))))
             rect (cons window (w-ancestors window))))

(defun w-clip-rect (window)
  "The part of the screen WINDOW's client area shows in: its client rectangle within every ancestor's, and within
the controls it or they are inside (D160)."
  (w-container-limit (fold-left (lambda (clip ancestor) (w-intersection clip (w-client-rect ancestor)))
                                (w-client-rect window) (w-ancestors window))
                     window))

(defun w-window-rect (window)
  "WINDOW's rectangle on the screen: x1 y1 x2 y2."
  (list (w-window/x window) (w-window/y window)
        (+ (w-window/x window) (w-window/width window)) (+ (w-window/y window) (w-window/height window))))

(defun w-subtract (rect cut)
  "The parts of RECT outside CUT, as up to four rectangles."
  (destructuring-bind (x1 y1 x2 y2) rect
    (destructuring-bind (c1 d1 c2 d2) cut
      (if (or (>= c1 x2) (>= x1 c2) (>= d1 y2) (>= y1 d2))
          (list rect)
          (remove-if-not (lambda (r) (and (< (first r) (third r)) (< (second r) (fourth r))))
                         (list (list x1 y1 x2 d1)                                  ; above
                               (list x1 d2 x2 y2)                                  ; below
                               (list x1 (max y1 d1) c1 (min y2 d2))                ; left
                               (list c2 (max y1 d1) x2 (min y2 d2))))))))          ; right

(defun w-siblings-above (window)
  "The visible windows above WINDOW with its parent (top-level ones, for a top-level window)."
  (let ((parent (w-window/parent window)))
    (remove-if-not (lambda (w) (and (eq (w-window/parent w) parent) (w-window/visible w)))
                   (ldiff *w-windows* (member window *w-windows* :test #'eq)))))

(defun w-clipping-siblings (window)
  "The rectangles WS_CLIPSIBLINGS takes from WINDOW: the siblings above it and above each ancestor, for those that
have the style."
  (mapcan (lambda (w)
            (if (and (w-window/parent w) (logtest (w-window/style w) #x4000000))
                (mapcar #'w-window-rect (w-siblings-above w))
                '()))
          (cons window (w-ancestors window))))

(defun w-exclusions (window)
  "The screen rectangles WINDOW's client area must not draw on (D158): its visible children under
WS_CLIPCHILDREN, the siblings above it or above an ancestor with WS_CLIPSIBLINGS.  Other top-level windows have
surfaces of their own."
  (append (and (logtest (w-window/style window) #x2000000)
               (mapcan (lambda (child)
                         (if (w-window/visible child)
                             (list (w-window-rect child))
                             '()))
                       (w-children window)))
          (w-clipping-siblings window)))

(defun w-pieces-without (rect cuts)
  "RECT without the rectangles CUTS, as a list of rectangles."
  (remove-if-not (lambda (r) (and (< (first r) (third r)) (< (second r) (fourth r))))
                 (fold-left (lambda (pieces cut) (mapcan (lambda (piece) (w-subtract piece cut)) pieces))
                            (list rect) cuts)))

(defun w-frame-pieces (window)
  "The rectangles of the screen WINDOW's frame may draw on (D159): its rectangle within its parent's client area,
without the siblings above it that it or an ancestor clips by WS_CLIPSIBLINGS."
  (let ((parent (w-window/parent window)))
    (if parent
        (w-pieces-without (w-container-limit (w-intersection (w-window-rect window) (w-clip-rect parent)) window)
                          (w-clipping-siblings window))
        (list (w-window-rect window)))))

(defun w-region-intersect (left right)
  "The rectangles where the rectangle lists LEFT and RIGHT overlap."
  (remove-if-not (lambda (r) (and (< (first r) (third r)) (< (second r) (fourth r))))
                 (mapcan (lambda (l) (mapcar (lambda (r) (w-intersection l r)) right)) left)))

(defun w-region-subtract (left right)
  "The rectangle list LEFT without the rectangles RIGHT."
  (mapcan (lambda (rect) (w-pieces-without rect right)) left))

(defun w-visible-pieces (window)
  "The rectangles of the screen WINDOW's client area may draw on: W-CLIP-RECT without W-EXCLUSIONS, none while it is
hidden."
  (and (w-shown? window) (w-pieces-without (w-clip-rect window) (w-exclusions window))))

(defun w-parent-origin (window)
  "The screen point WINDOW's position is relative to: the corner of the control it is inside (D160), else its
parent's client area's corner, or the screen's."
  (let ((parent (w-window/parent window)) (container (w-window/container window)))
    (cond ((and container *w-container-geometry*)
           (multiple-value-bind (clip x y) (funcall *w-container-geometry* container) (declare (ignore clip)) (values x y)))
          (parent (destructuring-bind (x1 y1 x2 y2) (w-client-rect parent) (declare (ignore x2 y2)) (values x1 y1)))
          (t (values 0 0)))))

(defun w-shift (window dx dy)
  "Move WINDOW and its descendants by DX, DY on the screen, and its surface."
  (incf (w-window/x window) dx)
  (incf (w-window/y window) dy)
  (let ((surface (w-window/surface window)))
    (when surface (setf (canvas/x surface) (w-window/x window) (canvas/y surface) (w-window/y window))))
  (dolist (child (w-children window)) (w-shift child dx dy)))

(defun w-place-window (window x y width height)
  "Put WINDOW at X, Y (in its parent's client coordinates, or the screen's) and make it WIDTH by HEIGHT, either
pair NIL to keep it; what shows of it keeps its pixels, what is new and what it uncovered is to be painted; then send
WM_MOVE and WM_SIZE."
  (let* ((shown? (w-shown? window)) (x0 (w-window/x window)) (y0 (w-window/y window))
         (width0 (w-window/width window)) (height0 (w-window/height window))
         (before (and shown? (w-frame-pieces window))) (client (w-client-size window)))
    (when x
      (multiple-value-bind (ox oy) (w-parent-origin window)
        (w-shift window (- (+ ox x) x0) (- (+ oy y) y0))))
    (when width
      (setf (w-window/width window) (max 0 width) (w-window/height window) (max 0 height)))
    (unless (w-window/parent window) (w-resize-surface window))
    (when shown?
      (w-placed window x0 y0 width0 height0 before client)))
  (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
    (multiple-value-bind (ox oy) (w-parent-origin window)
      (when x (w-send window #x3 0 (logior (ldb (byte 16 0) (- x1 ox)) (ash (ldb (byte 16 0) (- y1 oy)) 16))))) ; WM_MOVE
    (when width (w-send window #x5 0 (logior (ldb (byte 16 0) (- x2 x1)) (ash (ldb (byte 16 0) (- y2 y1)) 16)))))) ; WM_SIZE

(defun w-draw-frame (window &optional clear?)
  "Draw WINDOW's border, caption, close box and menu as applicable on its surface, its client area made gray when CLEAR?
and else left alone."
  (setf (w-window/frame window) nil)
  (let* ((canvas (w-surface window))
         (x (w-window/x window)) (y (w-window/y window))
         (w (w-window/width window)) (h (w-window/height window))
         (style (w-window/style window))
         (gray (w-color 192 192 192)) (white (w-color 255 255 255))
         (dark (w-color 64 64 64)) (shadow (w-color 128 128 128)) (black (w-color 0 0 0))
         (pieces (if clear?
                     (w-frame-pieces window)
                     (w-region-subtract (w-frame-pieces window) (list (w-client-rect window))))))
   (flet ((fill-rectangle (canvas x y w h color)
            ;; a child's frame shows only inside its parent's client area, and not under siblings above it that
            ;; it clips (D159)
            (dolist (piece pieces)
              (destructuring-bind (x1 y1 x2 y2) (w-intersection piece (list x y (+ x w) (+ y h)))
                (when (and (< x1 x2) (< y1 y2)) (fill-rectangle canvas x1 y1 (- x2 x1) (- y2 y1) color)))))
          (draw-string (canvas x y string &rest options)
            (when (some (lambda (piece)
                          (destructuring-bind (x1 y1 x2 y2) piece
                            (and (<= x1 x) (<= y1 y) (<= (+ x (* 8 (length string))) x2) (<= (+ y 16) y2))))
                        pieces)
              (apply #'draw-string canvas x y string options))))
    (fill-rectangle canvas x y w h gray)
    (when (w-has-border? style)
      (fill-rectangle canvas x y w 1 white)
      (fill-rectangle canvas x y 1 h white)
      (fill-rectangle canvas x (+ y h -1) w 1 dark)
      (fill-rectangle canvas (+ x w -1) y 1 h dark)
      (fill-rectangle canvas (+ x 1) (+ y h -2) (- w 2) 1 shadow)
      (fill-rectangle canvas (+ x w -2) (+ y 1) 1 (- h 2) shadow))
    (let ((top (+ y (if (w-has-border? style) +w-border+ 0)))
          (left (+ x (if (w-has-border? style) +w-border+ 0)))
          (inner (- w (if (w-has-border? style) (* 2 +w-border+) 0))))
      (when (w-has-caption? style)
        (let ((navy (if (and (w-window/enabled window) (w-keyed? window)) (w-color 0 0 128) (w-color 128 128 128)))
              (close-x (- (+ left inner) 18)))
          (fill-rectangle canvas left top inner +w-caption+ navy)
          ;; the title, on 8-pixel columns
          (let* ((tx (* 8 (ceiling (+ left 3) 8)))
                 (room (max 0 (floor (- close-x 2 tx) 8)))
                 (title (w-window/title window)))
            (draw-string canvas tx top (subseq title 0 (min (length title) room)) :foreground white :background navy))
          ;; the close box
          (fill-rectangle canvas close-x (+ top 2) 16 14 gray)
          (fill-rectangle canvas close-x (+ top 2) 16 1 white)
          (fill-rectangle canvas close-x (+ top 15) 16 1 dark)
          (dotimes (i 8)
            (fill-rectangle canvas (+ close-x 4 i) (+ top 5 i) 2 1 black)
            (fill-rectangle canvas (+ close-x 10 (- i)) (+ top 5 i) 2 1 black)))
        (setq top (+ top +w-caption+)))
      (let ((menu (and (/= (w-window/menu window) 0) (w-object (w-window/menu window)))))
        (when menu
          (let ((mx (+ left 6)))
            (dolist (item menu)
              (let ((text (remove #\& (w-menu-item/text item))))
                (draw-string canvas mx (+ top 1) text :foreground black :background gray)
                (incf mx (+ 16 (* 8 (length text)))))))))))))

;;; ---- surfaces: a top-level window and its descendants are drawn on a canvas of its own, whose pixels stay while others
;;; cover it, move or go; the screen is composed of these

(defun w-canvas-rect (canvas)
  "CANVAS's rectangle on the screen: x1 y1 x2 y2."
  (list (canvas/x canvas) (canvas/y canvas)
        (+ (canvas/x canvas) (canvas/width canvas)) (+ (canvas/y canvas) (canvas/height canvas))))

(defun w-make-surface (window)
  "A gray canvas of WINDOW's size at its place."
  (let ((canvas (make-canvas :framebuffer nil :width (max 1 (w-window/width window)) :height (max 1 (w-window/height window)))))
    (setf (canvas/x canvas) (w-window/x window) (canvas/y canvas) (w-window/y window))
    (clear-canvas canvas (w-color 192 192 192))
    (setf (canvas/dirty canvas) nil)
    canvas))

(defun w-surface (window)
  "The canvas WINDOW is drawn on, its top-level window's, made when first needed."
  (let ((top (w-top-level window)))
    (or (w-window/surface top)
        (let ((made (w-make-surface top)))
          (call-with-mutex *w-windows-lock*
            (lambda () (or (w-window/surface top) (setf (w-window/surface top) made))))))))

(defun w-copy-pixels (from to rect &optional (dx 0) (dy 0))
  "Copy the pixels of the screen rectangle RECT of the canvas FROM to the canvas TO, DX, DY further, as far as both have them."
  (destructuring-bind (x1 y1 x2 y2)
      (w-intersection (w-intersection rect (w-canvas-rect from))
                      (destructuring-bind (a b c d) (w-canvas-rect to) (list (- a dx) (- b dy) (- c dx) (- d dy))))
    (when (and (< x1 x2) (< y1 y2))
      (let ((source (canvas/pixels from)) (target (canvas/pixels to)) (bytes (* 4 (- x2 x1))))
        (do ((y y1 (1+ y))) ((>= y y2))
          (let ((s (* 4 (+ (* (- y (canvas/y from)) (canvas/width from)) (- x1 (canvas/x from)))))
                (d (* 4 (+ (* (- (+ y dy) (canvas/y to)) (canvas/width to)) (- (+ x1 dx) (canvas/x to))))))
            (replace target source :start1 d :end1 (+ d bytes) :start2 s :end2 (+ s bytes)))))
      (mark-dirty to (+ x1 dx) (+ y1 dy) (+ x2 dx) (+ y2 dy)))))

(defun w-resize-surface (window)
  "Give the top-level WINDOW, if it has a surface, one of its present size with the same pixels."
  (let ((old (w-window/surface window)))
    (when (and old (not (and (= (canvas/width old) (max 1 (w-window/width window)))
                             (= (canvas/height old) (max 1 (w-window/height window))))))
      (let ((new (w-make-surface window)))
        (w-copy-pixels old new (w-canvas-rect old))
        (setf (w-window/surface window) new)))))

(defun w-compose (rect)
  "Make the screen in RECT again out of the windows' surfaces, the topmost first, and the desktop, the console's text (D199), where there is none; not
under what is drawn over the windows (*W-OVERLAYS*).  Combo boxes' lists come before the windows (*W-POPUPS*)."
  (let ((screen *w-screen*))
    (when screen
      (with-canvas (screen)
        (let ((left (w-pieces-without (w-intersection rect (w-canvas-rect screen)) (and *w-overlays* (funcall *w-overlays*)))))
          (dolist (control *w-popups*)
            (let ((list (w-control/popup control)))
              (when (and left list (w-popup-shows? control))
                (dolist (piece (w-region-intersect left (list (w-canvas-rect list)))) (w-copy-pixels list screen piece))
                (setq left (w-region-subtract left (list (w-canvas-rect list)))))))
          (dolist (window *w-windows*)
            (when (and left (null (w-window/parent window)) (w-window/visible window))
              (let ((own (list (w-window-rect window))) (surface (w-window/surface window)))
                (when surface
                  (dolist (piece (w-region-intersect left own)) (w-copy-pixels surface screen piece)))
                (setq left (w-region-subtract left own)))))
          (dolist (piece left)
            (if *w-desktop*
                (w-copy-pixels (console-picture/canvas *w-desktop*) screen piece)
                (destructuring-bind (x1 y1 x2 y2) piece (fill-pixels screen x1 y1 x2 y2 (w-desktop-color))))))))))

(defun w-present (window)
  "Show what was drawn on WINDOW's surface."
  (let* ((surface (w-surface window))
         (dirty (with-canvas (surface) (prog1 (canvas/dirty surface) (setf (canvas/dirty surface) nil)))))
    (when (and dirty (w-window/visible (w-top-level window))) (w-compose dirty))))

(defun w-popup-shows? (control)
  "Whether the list of the combo box CONTROL shows, being down: while its window does, even when it is hidden itself, as
on Windows."
  (w-shown? (w-dialog/window (w-control/dialog control))))

(defun w-popup-at (x y)
  "The combo box whose list is at the screen point X, Y, or NIL."
  (find-if (lambda (control)
             (let ((list (w-control/popup control)))
               (and list (w-popup-shows? control)
                    (destructuring-bind (x1 y1 x2 y2) (w-canvas-rect list) (and (<= x1 x) (< x x2) (<= y1 y) (< y y2))))))
           *w-popups*))

(defun w-owner-group (window)
  "The top-level WINDOW's owner, the owner's owner and so on, and all they own, in the order to raise them: WINDOW with
what it owns above it, then the others as they are."
  (labels ((root (w) (if (w-window/owner w) (root (w-window/owner w)) w))
           (owned-by? (w owner) (and w (or (eq w owner) (owned-by? (w-window/owner w) owner)))))
    (let ((group (remove-if-not (lambda (w) (and (null (w-window/parent w)) (eq (root w) (root window)))) *w-windows*)))
      (append (remove-if-not (lambda (w) (and (not (eq w window)) (owned-by? w window))) group)
              (list window)
              (remove-if (lambda (w) (owned-by? w window)) group)))))

(defun w-restack (window place)
  "Put the top-level WINDOW with its owner's others (W-OWNER-GROUP) at PLACE: :TOP, :BOTTOM, or below another top-level window.
Nothing is painted: their pixels show where they now do."
  (let ((changed? nil) (group '()))
    (call-with-mutex *w-windows-lock*
      (lambda ()
        (setq group (w-owner-group window))
        (unless (member place group)
          (flet ((tree (top) (remove-if-not (lambda (w) (eq (w-top-level w) top)) *w-windows*)))   ; children before parents
            (let* ((moved (mapcan #'tree group))
                   (others (remove-if (lambda (w) (member (w-top-level w) group)) *w-windows*))
                   (k (case place
                        (:top 0)
                        (:bottom (length others))
                        (t (let ((at (position place others))) (if at (1+ at) 0)))))
                   (new (append (subseq others 0 k) moved (nthcdr k others))))
              (setq changed? (some (lambda (a b) (not (eq a b))) new *w-windows*)
                    *w-windows* new))))))
    (when changed? (dolist (w group) (when (w-window/visible w) (w-compose (w-window-rect w)))))))

(defun w-refresh-frame (window)
  "Draw WINDOW's frame again, its title or its being enabled having changed."
  (when (w-shown? window)
    (w-draw-frame window)
    (w-present window)))

;;; ---- what is to be painted

(defun w-client-size (window)
  "The width and height of WINDOW's client area, in a list."
  (destructuring-bind (x1 y1 x2 y2) (w-client-rect window) (list (- x2 x1) (- y2 y1))))

(defun w-moved-rect (rect dx dy)
  "RECT moved by DX, DY."
  (list (+ (first rect) dx) (+ (second rect) dy) (+ (third rect) dx) (+ (fourth rect) dy)))

(defun w-bounds (rects)
  "The smallest rectangle around RECTS, 0 0 0 0 for none."
  (if (null rects)
      (list 0 0 0 0)
      (fold-left (lambda (a b) (list (min (first a) (first b)) (min (second a) (second b))
                                     (max (third a) (third b)) (max (fourth a) (fourth b))))
                 (copy-list (first rects)) (rest rects))))

(defun w-painted (window)
  "Nothing of WINDOW is to be painted any more."
  (setf (w-window/invalid window) nil (w-window/region window) '() (w-window/inside window) '() (w-window/erase window) nil))

(defun w-invalidate (window rect erase &optional all?)
  "Add RECT (client coordinates; NIL: all of it) to WINDOW's region to paint, as far as it shows.  A parent's painting
covers its children, which paint after it (D157), unless it clips them (D158): those are painted too only when ALL?."
  (when (w-shown? window)
    (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
      (declare (ignore x2 y2))
      (let* ((clips? (logtest (w-window/style window) #x2000000))
             (showing (w-moved-rect (w-clip-rect window) (- x1) (- y1)))
             (r (if rect (w-intersection rect showing) showing))
             (children (remove-if-not #'w-window/visible (w-children window))))
        (when (and (< (first r) (third r)) (< (second r) (fourth r)))
          (w-add-region window
                        (if clips?
                            (w-pieces-without r (mapcar (lambda (child) (w-moved-rect (w-window-rect child) (- x1) (- y1))) children))
                            (list r))
                        erase)
          (when (or all? (not clips?))
            (dolist (child children)
              (w-invalidate-screen child (w-moved-rect r x1 y1) erase all?))))))))

(defun w-add-region (window rects erase)
  "Add RECTS (none: a WM_PAINT with nothing to paint) to WINDOW's region to paint; a long region becomes its bounds."
  (let ((region (append (w-region-subtract (w-window/region window) rects) rects)))
    (setf (w-window/region window) region (w-window/invalid window) (w-bounds region))
    (when erase (setf (w-window/erase window) t))
    (when (> (length region) 32)
      (setf (w-window/region window) (list (w-bounds region)))
      ;; its painting covers more of its children than it did
      (unless (logtest (w-window/style window) #x2000000)
        (let ((client (w-client-rect window)))
          (dolist (child (w-children window))
            (when (w-window/visible child)
              (w-invalidate-screen child (w-moved-rect (w-bounds region) (first client) (second client)) erase))))))))

(defun w-invalidate-screen (window rect erase &optional all?)
  "W-INVALIDATE for the screen rectangle RECT, which may reach WINDOW's frame, drawn again with it."
  (let ((client (w-client-rect window)))
    (when (w-region-subtract (w-region-intersect (list rect) (list (w-window-rect window))) (list client))
      (setf (w-window/frame window) t))
    (w-invalidate window (w-moved-rect rect (- (first client)) (- (second client))) erase all?)))

(defun w-paint-frame (window)
  "Draw WINDOW's frame again if its parent's painting or a move spoiled it."
  (when (w-window/frame window) (w-refresh-frame window)))

(defun w-paint (window)
  "Send WINDOW WM_PAINT.  What its procedure did not paint counts as painted; what was invalidated meanwhile does not."
  (let ((invalid (w-window/invalid window)))
    (prog1 (w-send window #xF 0 0)
      (when (eq (w-window/invalid window) invalid) (w-painted window)))))

(defun w-uncovered (window rects)
  "The screen rectangles RECTS no longer show the child WINDOW: its parent and what else is there is to be painted."
  (let ((parent (w-window/parent window)))
    (dolist (rect rects) (w-invalidate-screen parent rect t t))))

(defun w-covered (window rects)
  "The screen rectangles RECTS now show the child WINDOW.  Windows has the parent paint them too, or, where it clips its
children, sends it a WM_PAINT with nothing to paint."
  (let ((parent (w-window/parent window)))
    (if (logtest (w-window/style parent) #x2000000)
        (w-add-region parent '() nil)
        (dolist (rect rects) (w-invalidate-screen parent rect t)))))

(defun w-appear (window)
  "WINDOW shows now: its frame and those inside it are drawn and all of them is to be painted."
  (dolist (w (reverse *w-windows*))     ; bottom first: a parent before its children
    (when (and (w-descendant? w window) (w-shown? w))
      (w-draw-frame w t)))
  (if (w-window/parent window)
      (w-covered window (w-frame-pieces window))
      (w-compose (w-window-rect window)))
  (w-invalidate window nil t t)
  (w-present window))

(defun w-disappeared (window pieces)
  "WINDOW no longer shows where it did, on the screen rectangles PIECES."
  (if (w-window/parent window)
      (when (w-shown? (w-window/parent window)) (w-uncovered window pieces))
      (dolist (piece pieces) (w-compose piece))))

(defun w-placed (window x0 y0 width0 height0 before client)
  "WINDOW, which shows, was at X0, Y0, WIDTH0 by HEIGHT0, on the screen rectangles BEFORE, its client area's size CLIENT:
keep its pixels and have the rest painted."
  (let* ((dx (- (w-window/x window) x0)) (dy (- (w-window/y window) y0))
         (sized? (not (and (= width0 (w-window/width window)) (= height0 (w-window/height window)))))
         (size (w-client-size window)) (class (w-window/class window)) (style (if (w-class? class) (w-class/style class) 0))
         (all? (or (and (logtest style 2) (/= (first size) (first client)))            ; CS_HREDRAW
                   (and (logtest style 1) (/= (second size) (second client))))))       ; CS_VREDRAW
    (unless (and (not sized?) (= dx 0) (= dy 0))
      (if (null (w-window/parent window))
          (progn
            (when sized?
              (w-draw-frame window)
              (if all?
                  (w-invalidate window nil t)
                  (dolist (rect (w-subtract (list* 0 0 size) (list* 0 0 client))) (w-invalidate window rect t t))))
            (w-compose (list x0 y0 (+ x0 width0) (+ y0 height0)))
            (w-compose (w-window-rect window)))
          (let* ((after (w-frame-pieces window))
                 (kept (and (not all?)
                            (destructuring-bind (cx1 cy1 cx2 cy2) (w-client-rect window)
                              (declare (ignore cx2 cy2))
                              (w-region-intersect
                               (w-region-intersect (mapcar (lambda (r) (w-moved-rect r dx dy)) before) after)
                               ;; the frame of another size is drawn again, not kept
                               (list (if sized?
                                         (list cx1 cy1 (+ cx1 (min (first size) (first client)))
                                               (+ cy1 (min (second size) (second client))))
                                         (w-window-rect window)))))))
                 (surface (w-surface window)))
            (when (and kept (not (and (= dx 0) (= dy 0))))
              (let ((copy (w-make-surface window)))
                ;; by way of a copy: the old and new places may overlap
                (dolist (r kept) (w-copy-pixels surface copy (w-moved-rect r (- dx) (- dy)) dx dy))
                (with-canvas (surface) (dolist (r kept) (w-copy-pixels copy surface r)))))
            (when sized? (w-draw-frame window))
            (w-uncovered window (w-region-subtract before after))
            (let ((new (w-region-subtract after kept)))
              (when sized? (setq new (w-region-intersect new (list (w-client-rect window)))))
              (when new
                (unless (logtest (w-window/style (w-window/parent window)) #x2000000)
                  (dolist (rect new) (w-invalidate-screen (w-window/parent window) rect t)))
                (dolist (rect new) (w-invalidate-screen window rect t t))))
            (w-present window))))))

(defun w-refresh-all ()
  "Draw every window's frame again and have all of them painted."
  (dolist (window (reverse *w-windows*))
    (when (w-shown? window)
      (w-refresh-frame window)
      (w-invalidate window nil t t)))
  (w-compose (w-canvas-rect (w-screen))))

(defvar *w-attachments* '() "AttachThreadInput's attachments, (W-GUI . W-GUI) each, as often as it was called.")

(defun w-attached (gui)
  "GUI and those attached to it, directly or by others."
  (let next ((found (list gui)))
    (let ((pair (find-if (lambda (pair) (not (eq (null (member (car pair) found)) (null (member (cdr pair) found)))))
                         *w-attachments*)))
      (if pair
          (destructuring-bind (a . b) pair
            (next (cons (if (member a found) b a) found)))
          found))))

(defvar *w-fronts* 0 "How often a thread came to the foreground.")

(defun w-foreground (gui)
  "GUI's thread and those attached to it come to the foreground: the user clicked on a window of theirs, or it was shown or
given to SetForegroundWindow.  SetFocus raises a window without this, as on Windows."
  (setf (w-input/front (w-gui/shared gui)) (incf *w-fronts*)))

;;; ---- who has the keyboard (D198)

(defvar *w-keyboard* nil
  "The program whose windows get the keyboards' keys, its main W-GUI, or NIL: the console.  A program without visible
windows loses it at the next key.")
(defvar *w-chosen* nil "The window the last switching key (W-SWITCH-KEYBOARD) went to, or NIL since the keyboard moved otherwise.")
(defvar *w-keys-down* '()
  "The keys down whose press did not go to the console: (index vk . gui), the W-GUI that is to hear of the release, or
NIL for a switching key.")

(defun w-program-windows (main)
  "The visible top-level windows of the program whose main W-GUI is MAIN, topmost first."
  (remove-if-not (lambda (w) (and (w-window/visible w) (null (w-window/parent w)) (eq (w-gui/main (w-window/gui w)) main)))
                 *w-windows*))

(defun w-keyed? (window)
  "Whether WINDOW's program has the keyboard, as its caption's color says; true where no keyboard is routed."
  (or (null *keyboard-hook*) (eq *w-keyboard* (w-gui/main (w-window/gui window)))))

(defun w-front-gui (main)
  "The W-GUI of the program whose main one is MAIN that was last in the foreground, of those with visible top-level windows,
enabled ones if any is; or NIL."
  (let* ((windows (and main (w-program-windows main))) (enabled (or (remove-if-not #'w-window/enabled windows) windows)))
    (and enabled
         (destructuring-bind (gui . others) (mapcar #'w-window/gui enabled)
           (fold-left (lambda (a b) (if (> (w-input/front (w-gui/shared b)) (w-input/front (w-gui/shared a))) b a))
                      gui others)))))

(defun w-give-keyboard (main &optional gui)
  "The keyboard goes to the program whose main W-GUI is MAIN, or with NIL to the console.  The programs that lost and got it
are told (W-TELL-KEYBOARD, D200) and their frames drawn again, each by its windows' threads.  GUI is the thread that is
about to show MAIN's first window."
  (let ((old *w-keyboard*))
    (setq *w-chosen* nil)
    (when gui (setf (w-gui/told main) nil))
    (when (or gui (not (eq old main)))
      (setq *w-keyboard* main)
      (when *keyboard-hook*
        (dolist (program (if (eq old main) (list main) (remove nil (list old main))))
          (unless (eq old main)
            (dolist (window (w-program-windows program))
              (let ((window window))
                (w-ask (w-window/gui window) (lambda () (when (member window *w-windows*) (w-refresh-frame window))) :wait? nil))))
          (let ((program program) (teller (if (and gui (eq program main)) gui (w-front-gui program))))
            (if teller
                (w-ask teller (lambda () (w-tell-keyboard program teller)) :wait? nil)
                (setf (w-gui/told program) nil))))))))

(defun w-attach (gui to)
  "Have the threads of GUI and TO share their input state: that of the one last in the foreground, as Windows does.  The input state given up, or NIL when they shared one already."
  (call-with-mutex *w-windows-lock*
    (lambda ()
      (let* ((ours (w-gui/shared gui)) (theirs (w-gui/shared to))
             (kept (if (> (w-input/front ours) (w-input/front theirs)) ours theirs)))
        (push (cons gui to) *w-attachments*)
        (unless (eq ours theirs)
          (dolist (g (w-attached gui)) (setf (w-gui/shared g) kept))
          (if (eq kept ours) theirs ours))))))

(defun w-part (guis)
  "Give GUIS, attached to each other and no longer to others that share their input state, one of their own: the keys, and
the focus and the capture when a window of theirs has them."
  (let ((old (w-gui/shared (first guis))) (new (make-w-input)))
    (flet ((ours? (handle) (let ((gui (w-handle-gui handle))) (and gui (member gui guis)))))
      (setf (w-input/keys new) (w-input/keys old) (w-input/buttons new) (w-input/buttons old))
      (when (ours? (w-input/focus old)) (setf (w-input/focus new) (w-input/focus old)))
      (when (ours? (w-input/capture old)) (setf (w-input/capture new) (w-input/capture old)))
      (let ((active (w-active-window (first guis))))
        (setf (w-input/active new) (if (and active (member (w-window/gui active) guis)) (w-window/handle active) :none)))
      (when (ours? (w-input/heard old)) (setf (w-input/heard new) (w-input/heard old)))
      (unless (eq (w-input/active new) :none) (setf (w-input/front new) (w-input/front old))))
    new))

(defun w-separate (gui to)
  "After an attachment of GUI and TO went: when nothing else attaches them, each has an input state of its own again."
  (let ((ours (w-attached gui)))
    (unless (member to ours)
      (let* ((theirs (w-attached to)) (a (w-part ours)) (b (w-part theirs)))
        (dolist (g ours) (setf (w-gui/shared g) a))
        (dolist (g theirs) (setf (w-gui/shared g) b))))))

(defun w-detach (gui to)
  "Undo one W-ATTACH of GUI to TO; whether there was one."
  (let ((pair (find-if (lambda (pair) (and (eq (car pair) gui) (eq (cdr pair) to))) *w-attachments*)))
    (when pair
      (setq *w-attachments* (remove pair *w-attachments* :test #'eq))
      (w-separate gui to)
      t)))

(defun w-detach-all (gui)
  "Undo every attachment of GUI, whose thread ends."
  (let next ()
    (let ((pair (find-if (lambda (pair) (or (eq (car pair) gui) (eq (cdr pair) gui))) *w-attachments*)))
      (when pair
        (w-detach (car pair) (cdr pair))
        (next)))))

(defun w-gui-process-ended (w)
  "Called when a program has ended, by its Lisp threads and by whoever waits for it: its windows go."
  (let ((main (win32/gui w)))
    (when main (dolist (gui (win32/guis w)) (w-detach-all gui)))
    (when main (w-windows-ended (lambda (window) (eq (w-gui/main (w-window/gui window)) main))))))

(defun w-gui-thread-ended (thread)
  "THREAD of the current program ends: its windows go, without a word to their procedures, as on Windows."
  (let ((gui (w-thread/gui thread)))
    (when gui
      (setf (win32/guis *w*) (remove gui (win32/guis *w*)))
      (w-detach-all gui)
      (w-windows-ended (lambda (window) (eq (w-window/gui window) gui))))))

(defun w-windows-ended (test)
  "Forget the windows of which TEST is true, whose thread is no more, and those inside them."
  (let ((gone '()) (showed '()))
    (call-with-mutex *w-windows-lock*
      (lambda ()
        (setq gone (remove-if-not (lambda (window)
                                    (do ((w window (w-window/parent w))) ((null w) nil) (when (funcall test w) (return t))))
                                  *w-windows*)
              showed (mapcan (lambda (window)
                               (if (and (w-shown? window) (not (member (w-window/parent window) gone)))
                                   (list (cons window (w-frame-pieces window)))
                                   '()))
                             gone)
              *w-windows* (remove-if (lambda (window) (member window gone)) *w-windows*))
        (dolist (window *w-windows*) (when (member (w-window/owner window) gone) (setf (w-window/owner window) nil)))))
    (when gone
      (when *w-window-gone* (dolist (window gone) (funcall *w-window-gone* window nil)))
      (mapc (lambda (entry)
              (destructuring-bind (window . pieces) entry
                (w-disappeared window pieces)))
            showed))))

;;; ---- drawing surfaces

(defun w-colorref-pixel (colorref)
  "The canvas pixel of the COLORREF #x00BBGGRR."
  (w-color (ldb (byte 8 0) colorref) (ldb (byte 8 8) colorref) (ldb (byte 8 16) colorref)))

(defun w-system-colorref (index)
  "GetSysColor's COLORREF for the system color INDEX (COLOR_WINDOW, COLOR_BTNFACE, ...)."
  (case index
    (1 #x808000)                                   ; COLOR_DESKTOP
    ((5 14) #xFFFFFF)                              ; COLOR_WINDOW, COLOR_HIGHLIGHTTEXT
    ((7 8 9 18) #x000000)                          ; COLOR_WINDOWFRAME, COLOR_WINDOWTEXT, COLOR_CAPTIONTEXT, COLOR_BTNTEXT
    ((2 13) #x800000)                              ; COLOR_ACTIVECAPTION, COLOR_HIGHLIGHT: navy
    ((16 17) #x808080)                             ; COLOR_BTNSHADOW, COLOR_GRAYTEXT
    (20 #xFFFFFF)                                  ; COLOR_BTNHIGHLIGHT
    (t #xC0C0C0)))                                 ; COLOR_BTNFACE and the rest

(defun w-brush-color (brush)
  "Resolve a stock brush, a system color index plus one or a solid brush's handle to a canvas pixel."
  (cond ((w-brush? (w-object brush)) (w-colorref-pixel (w-brush/color (w-object brush))))
        ((and (>= brush +w-stock-base+) (< brush (+ +w-stock-base+ 64)))
         (case (floor (- brush +w-stock-base+) 4)
           (0 (w-color 255 255 255)) (1 (w-color 192 192 192)) (2 (w-color 128 128 128))
           (3 (w-color 64 64 64)) (4 (w-color 0 0 0)) (t (w-color 255 255 255))))
        ((< 0 brush 32)                 ; COLOR_x + 1
         (case (1- brush)
           (1 (w-desktop-color)) (5 (w-color 255 255 255)) (15 (w-color 192 192 192))
           (t (w-color 192 192 192))))
        (t (w-color 255 255 255))))

(defun w-dc-surface (dc)
  "DC's pixels: the array, its width and height, the origin's position in it and the clip (x1 y1 x2 y2) bounding
the pieces it may draw on, which are the seventh value (D158); all in the array's coordinates.  For a window, the
canvas is the eighth: whoever draws marks it (W-DC-MARK) and then calls W-PRESENT."
  (let ((window (w-dc/window dc)))
    (if window
        (let* ((canvas (w-surface window)) (left (canvas/x canvas)) (top (canvas/y canvas))
               (shift (w-dc/shift dc)) (bounds (w-dc/bounds dc)))
          (destructuring-bind (cx1 cy1 x2 y2) (w-client-rect window)
            (declare (ignore x2 y2))
            ;; a control's DC (D160): its origin the control's corner, only on the control's pieces
            (let* ((x1 (- (+ cx1 (if shift (car shift) 0)) left)) (y1 (- (+ cy1 (if shift (cdr shift) 0)) top))
                   (all (list 0 0 (canvas/width canvas) (canvas/height canvas)))
                   (pieces (w-region-intersect
                            (mapcar (lambda (piece) (w-moved-rect piece (- left) (- top)))
                                    (if bounds (w-region-intersect (w-visible-pieces window) bounds) (w-visible-pieces window)))
                            (list all))))
              (values (canvas/pixels canvas) (canvas/width canvas) (canvas/height canvas) x1 y1
                      (w-intersection (w-moved-rect (w-clip-rect window) (- left) (- top)) all)
                      (w-dc-clipped dc pieces x1 y1) canvas))))
        (let* ((bitmap (or (w-object (w-dc/bitmap dc)) (make-w-bitmap 1 1 (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))))
               (all (list 0 0 (w-bitmap/width bitmap) (w-bitmap/height bitmap))))
          (values (w-bitmap/pixels bitmap) (w-bitmap/width bitmap) (w-bitmap/height bitmap) 0 0 all
                  (w-dc-clipped dc (list all) 0 0))))))

(defun w-dc-mark (canvas x1 y1 x2 y2)
  "Mark the rectangle, in CANVAS's own coordinates, as drawn."
  (let ((x (canvas/x canvas)) (y (canvas/y canvas)))
    (mark-dirty canvas (+ x x1) (+ y y1) (+ x x2) (+ y y2))))

(defun w-dc-clipped (dc pieces ox oy)
  "PIECES within DC's clip region (SelectClipRgn, D159), whose rectangles are relative to the origin OX, OY."
  (let ((clip (w-dc/clip dc)))
    (if clip
        (w-region-intersect pieces (mapcar (lambda (r) (list (+ ox (first r)) (+ oy (second r)) (+ ox (third r)) (+ oy (fourth r))))
                                           clip))
        pieces)))

(defun w-call-with-painter (dc receiver)
  "Call RECEIVER with a function of (x1 y1 x2 y2 pixel) that fills that rectangle, in DC's coordinates, within the
pieces DC may draw on (D159), the surface and its pieces worked out once; a window DC holds the canvas meanwhile."
  (multiple-value-bind (pixels width height ox oy clip pieces canvas) (w-dc-surface dc)
    (declare (ignore height clip))
    (let ((data (%octet-data pixels)))
      (flet ((paint (x1 y1 x2 y2 pixel)
               (let ((target (list (+ ox x1) (+ oy y1) (+ ox x2) (+ oy y2))))
                 (dolist (piece pieces)
                   (destructuring-bind (a1 b1 a2 b2) (w-intersection piece target)
                     (when (and (< a1 a2) (< b1 b2))
                       (do ((y b1 (1+ y))) ((>= y b2)) (%octets-fill32 data (* 4 (+ (* y width) a1)) (- a2 a1) pixel))
                       (when canvas (w-dc-mark canvas a1 b1 a2 b2))))))))
        (if canvas
            (prog1 (with-canvas (canvas) (funcall receiver #'paint)) (w-present (w-dc/window dc)))
            (funcall receiver #'paint))))))

(defun w-octet-vector (array)
  "The octet vector holding the (UNSIGNED-BYTE 8) ARRAY's elements: ARRAY itself when it is one (D160)."
  (if (octets? array) array (%octet-data array)))

(defun w-octet-count (vector)
  "The number of bytes of VECTOR, an octet vector (whose length LENGTH does not know: it is the storage under an
(UNSIGNED-BYTE 8) array) or any sequence."
  (if (octets? vector) (%string-length vector) (length vector)))

(defun w-call-with-surface (dc receiver)
  "Call RECEIVER with DC's pixels' octet vector, its width in pixels, the screen or bitmap point of DC's origin,
the pieces DC may draw on (in the pixels' coordinates) and a function of (x1 y1 x2 y2) marking what was drawn
(D160); a window DC holds the canvas meanwhile."
  (multiple-value-bind (pixels width height ox oy clip pieces canvas) (w-dc-surface dc)
    (declare (ignore height clip))
    (let ((data (w-octet-vector pixels)))
      (if canvas
          (prog1 (with-canvas (canvas)
                   (funcall receiver data width ox oy pieces (lambda (x1 y1 x2 y2) (w-dc-mark canvas x1 y1 x2 y2))))
            (w-present (w-dc/window dc)))
          (funcall receiver data width ox oy pieces (lambda (x1 y1 x2 y2) (declare (ignore x1 y1 x2 y2)) nil))))))

(defun w-dc-blend (dc x y width height source alpha color &optional (channels 1))
  "Blend the WIDTH by HEIGHT image SOURCE (an octet vector, 4 bytes a pixel, or NIL: COLOR) with the opacities
ALPHA (an octet vector or NIL: opaque; CHANNELS opacities a pixel, BLEND-INTO) onto DC at X, Y, in DC's
coordinates, within what it may draw on (D160)."
  (w-call-with-surface dc (lambda (data stride ox oy pieces mark)
                            (dolist (piece pieces)
                              (destructuring-bind (x1 y1 x2 y2) piece
                                (when (blend-into data stride x1 y1 x2 y2 (+ ox x) (+ oy y) width height source alpha color channels)
                                  (funcall mark (max x1 (+ ox x)) (max y1 (+ oy y))
                                           (min x2 (+ ox x width)) (min y2 (+ oy y height)))))))))

(defun w-blit (destination dx dy width height source sx sy)
  "Copies WIDTH x HEIGHT pixels from SX, SY of the DC SOURCE to DX, DY of DESTINATION, within the pieces it may
draw on."
  (multiple-value-bind (dp dw dh dox doy dclip pieces canvas) (w-dc-surface destination)
    (declare (ignore dh dclip))
    (multiple-value-bind (sp sw sh sox soy sclip) (w-dc-surface source)
      (declare (ignore sw sh))
      (let ((x1 (+ dox dx)) (y1 (+ doy dy)) (u1 (+ sox sx)) (v1 (+ soy sy)) (sw (w-surface-width source)))
        (flet ((copy (piece)
                 ;; in surface coordinates, clipped on both sides
                 (let ((left (max 0 (- (first piece) x1) (- (first sclip) u1)))
                       (top (max 0 (- (second piece) y1) (- (second sclip) v1)))
                       (right (min width (- (third piece) x1) (- (third sclip) u1)))
                       (bottom (min height (- (fourth piece) y1) (- (fourth sclip) v1))))
                   (when (and (< left right) (< top bottom))
                     (do ((row top (1+ row))) ((>= row bottom))
                       (let ((d (* 4 (+ (* (+ y1 row) dw) x1 left)))
                             (s (* 4 (+ (* (+ v1 row) sw) u1 left))))
                         (replace dp sp :start1 d :end1 (+ d (* 4 (- right left))) :start2 s)))
                     (when canvas
                       (w-dc-mark canvas (+ x1 left) (+ y1 top) (+ x1 right) (+ y1 bottom)))))))
          (if canvas
              (progn (with-canvas (canvas) (dolist (piece pieces) (copy piece))) (w-present (w-dc/window destination)))
              (dolist (piece pieces) (copy piece))))))))

(defun w-surface-fill (dc rect pixel)
  "Fill RECT (x1 y1 x2 y2 in DC's coordinates) with PIXEL, within the pieces DC may draw on (D158)."
  (w-call-with-painter dc (lambda (paint) (funcall paint (first rect) (second rect) (third rect) (fourth rect) pixel))))

(defun w-surface-text (dc x y string foreground background &optional (scale 1))
  "Draw STRING at X, Y of DC in the 8 by 16 font, each font pixel SCALE pixels square (D159), FOREGROUND on
BACKGROUND (NIL: transparent), within the pieces DC may draw on (D158)."
  (let ((font (console-font-address)))
    (w-call-with-painter
     dc (lambda (paint)
          (when background
            (funcall paint x y (+ x (* 8 scale (length string))) (+ y (* 16 scale)) background))
          (dotimes (k (length string))
            (let ((code (char-code (char string k))))
              (dotimes (row 16)
                (let ((bits (%mem-ref8 (+ font (* 16 (- (if (<= 32 code 126) code 63) 32)) row))))
                  (unless (zerop bits)
                    ;; runs of set bits, each one rectangle
                    (let next ((column 0))
                      (when (< column 8)
                        (if (logbitp (- 7 column) bits)
                            (let ((end (or (position-if-not (lambda (c) (logbitp (- 7 c) bits)) '(0 1 2 3 4 5 6 7) :start column) 8)))
                              (funcall paint (+ x (* scale (+ (* 8 k) column))) (+ y (* scale row))
                                       (+ x (* scale (+ (* 8 k) end))) (+ y (* scale (1+ row))) foreground)
                              (next end))
                            (next (1+ column))))))))))))))

(defun w-surface-width (dc)
  "Return the width in pixels of the surface underlying DC."
  (multiple-value-bind (p w) (w-dc-surface dc) (declare (ignore p)) w))

(defun w-fill-client (window rect color)
  "Fill RECT with COLOR in client coordinates, within the pieces of WINDOW's client area that show."
  (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
    (declare (ignore x2 y2))
    (dolist (piece (w-visible-pieces window))
      (destructuring-bind (rx1 ry1 rx2 ry2)
          (w-intersection piece (list (+ x1 (first rect)) (+ y1 (second rect)) (+ x1 (third rect)) (+ y1 (fourth rect))))
        (when (and (< rx1 rx2) (< ry1 ry2))
          (fill-rectangle (w-surface window) rx1 ry1 (- rx2 rx1) (- ry2 ry1) color))))
    (w-present window)))

(defun w-erase-region (window)
  "Fill WINDOW's region to paint with its class's brush, if it is to be erased."
  (when (w-window/erase window)
    (let ((color (w-brush-color (w-class/brush (w-window/class window)))))
      (dolist (rect (w-window/region window)) (w-fill-client window rect color)))))

;;; ---- resources

(defun w-image-wstring (image at)
  "The UTF-16 string at AT in IMAGE, to its NUL: the string and the offset after the NUL."
  (let ((out (make-string-output-stream)))
    (do ((i at (+ i 2))) ((= (u16 image i) 0) (values (get-output-stream-string out) (+ i 2)))
      (write-char (code-char (u16 image i)) out))))

(defun w-resource-key (argument)
  "A resource's name as a program passes it: an integer (MAKEINTRESOURCE) or a string, upper case."
  (if (< argument #x10000) argument (string-upcase (w-wstring argument))))

(defun w-resource (module type name)
  "The RVA and size of MODULE's resource TYPE NAME (integers or upper-case strings), any language;
NIL when there is none."
  (let* ((image (w-module/image module))
         (pe (and image (w-pe-header image))))
    (when pe
      (let ((root (w-directory image pe 2)))
        (unless (= root 0)
          (labels ((find-entry (dir key)
                     (let ((count (+ (u16 image (+ dir 12)) (u16 image (+ dir 14)))))
                       (dotimes (i count nil)
                         (let* ((e (+ dir 16 (* 8 i)))
                                (n (little-endian-u32 image e)) (offset (little-endian-u32 image (+ e 4))))
                           (when (cond ((null key) t)
                                       ((integerp key) (and (not (logbitp 31 n)) (= n key)))
                                       (t (and (logbitp 31 n)
                                               (let* ((at (+ root (logand n #x7FFFFFFF)))
                                                      (len (u16 image at)))
                                                 (and (= len (length key))
                                                      (dotimes (j len t)
                                                        (unless (char-equal (code-char (u16 image (+ at 2 (* 2 j)))) (char key j))
                                                          (return nil))))))))
                             (return offset))))))
                   (sub (offset) (+ root (logand offset #x7FFFFFFF)))
                   (language-entry (dir)
                     ;; US English, then neutral, then any English, then the first
                     (let* ((count (+ (u16 image (+ dir 12)) (u16 image (+ dir 14))))
                            (ids (map-range 0 count
                                   (lambda (i) (little-endian-u32 image (+ dir 16 (* 8 i)))))))
                       (find-entry dir (or (find 1033 ids) (find 0 ids)
                                           (find-if (lambda (id) (= (logand id #x3FF) 9)) ids)
                                           (first ids))))))
            (let* ((types (find-entry root type))
                   (names (and types (find-entry (sub types) name)))
                   (language (and names (language-entry (sub names)))))
              (when language
                (let ((data (+ root language)))
                  (values (little-endian-u32 image data) (little-endian-u32 image (+ data 4))))))))))))

(defun w-instance-module (instance)
  "Resolve INSTANCE by module base, falling back to the program's executable."
  (or (w-module-at instance) (w-exe)))

(defun w-decode-dib (image at)
  "The W-BITMAP of the DIB (BITMAPINFOHEADER, colors, bits) at AT in IMAGE."
  (let* ((header (little-endian-u32 image at))
         (core (= header 12))
         (width (if core (u16 image (+ at 4)) (w-s32 (little-endian-u32 image (+ at 4)))))
         (raw-height (if core (u16 image (+ at 6)) (w-s32 (little-endian-u32 image (+ at 8)))))
         (height (abs raw-height))
         (bits (u16 image (+ at (if core 10 14))))
         (compression (if core 0 (little-endian-u32 image (+ at 16))))
         (used (if core 0 (little-endian-u32 image (+ at 32))))
         (colors (if (<= bits 8) (if (> used 0) used (ash 1 bits)) 0))
         (entry (if core 3 4))
         (palette (+ at header))
         (data (+ palette (* entry colors) (if (= compression 3) 12 0)))
         (stride (* 4 (ceiling (* width bits) 32)))
         (pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8) :initial-element 0))
         (table (make-array (max 1 colors))))
    (unless (member compression '(0 3))
      (error "A compressed bitmap (~D) is not supported." compression))
    (dotimes (i colors)
      (let ((p (+ palette (* entry i))))
        (setf (aref table i) (w-color (aref image (+ p 2)) (aref image (+ p 1)) (aref image p)))))
    (dotimes (row height)
      (let ((line (+ data (* stride (if (plusp raw-height) (- height 1 row) row)))))
        (dotimes (x width)
          (let ((value
                  (case bits
                    (1 (aref table (ldb (byte 1 (- 7 (mod x 8))) (aref image (+ line (floor x 8))))))
                    (4 (aref table (let ((b (aref image (+ line (floor x 2))))) (if (evenp x) (ash b -4) (logand b 15)))))
                    (8 (aref table (aref image (+ line x))))
                    (16 (let ((v (u16 image (+ line (* 2 x)))))
                          (w-color (* 8 (ldb (byte 5 10) v)) (* 8 (ldb (byte 5 5) v)) (* 8 (ldb (byte 5 0) v)))))
                    (24 (let ((p (+ line (* 3 x)))) (w-color (aref image (+ p 2)) (aref image (+ p 1)) (aref image p))))
                    (t (let ((p (+ line (* 4 x)))) (w-color (aref image (+ p 2)) (aref image (+ p 1)) (aref image p))))))
                (o (* 4 (+ (* row width) x))))
            (setf (aref pixels o) (ldb (byte 8 0) value)
                  (aref pixels (+ o 1)) (ldb (byte 8 8) value)
                  (aref pixels (+ o 2)) (ldb (byte 8 16) value))))))
    (make-w-bitmap width height pixels)))

(defun w-parse-menu (image at)
  "The items of the MENU template at AT: a list of W-MENU-ITEM."
  (let ((pos (+ at 4 (u16 image (+ at 2)))))
    (labels ((items ()
               (let next ((result '()))
                 (let ((flags (u16 image pos)) (id 0))
                   (incf pos 2)
                   (unless (logtest flags #x10) (setq id (u16 image pos)) (incf pos 2))
                   (multiple-value-bind (text end) (w-image-wstring image pos)
                     (setq pos end)
                     (let ((result (cons (make-w-menu-item text id flags (if (logtest flags #x10) (items) '())) result)))
                       (if (logtest flags #x80) (reverse result) (next result))))))))
      (items))))

(defun w-load-menu (module name)
  "Parse MODULE's menu resource NAME and return a new handle, or zero if absent."
  (multiple-value-bind (rva size) (w-resource module 4 name)
    (declare (ignore size))
    (if rva (w-new-handle (w-parse-menu (w-module/image module) rva)) 0)))

(defun w-menu-find (items id)
  "Search ITEMS and their submenus depth first for command ID, returning the item or NIL."
  (dolist (item items nil)
    (if (w-menu-item/items item)
        (let ((found (w-menu-find (w-menu-item/items item) id))) (when found (return found)))
        (when (= (w-menu-item/id item) id) (return item)))))

;;; ---- USER32: resources

(defun w-load-bitmap ()
  "Decode the requested bitmap resource and return a handle, or zero if not found."
  (let* ((module (w-instance-module (%w-arg 0))))
    (multiple-value-bind (rva size) (w-resource module 2 (w-resource-key (%w-arg 1)))
      (declare (ignore size))
      (if rva (w-new-handle (w-decode-dib (w-module/image module) rva)) 0))))

(defun w-load-string ()
  "Copy a string resource into a bounded wide buffer or store its address for a zero limit. Return
the character count."
  ;; LoadStringW (instance, id, buffer, max)
  (let* ((module (w-instance-module (%w-arg 0))) (id (w-uint 1)) (buffer (%w-arg 2)) (max (w-int 3)))
    (multiple-value-bind (rva size) (w-resource module 6 (1+ (ash id -4)))
      (declare (ignore size))
      (if (null rva)
          (progn (when (> max 0) (w-put-u16 buffer 0)) 0)
          (let ((image (w-module/image module)) (at rva))
            (dotimes (i (logand id 15)) (incf at (* 2 (1+ (u16 image at)))))
            (let ((len (u16 image at)))
              (if (= max 0)
                  (progn (w-put-u64 buffer (+ (w-module/base module) at 2)) len)
                  (let ((n (min len (1- max))))
                    (w-write buffer image (+ at 2) (+ at 2 (* 2 n)))
                    (w-put-u16 (+ buffer (* 2 n)) 0)
                    n))))))))

(defun w-load-accelerators ()
  "Load accelerator flags, keys and command IDs into a new table and return its handle, or zero if
absent."
  (let ((module (w-instance-module (%w-arg 0))))
    (multiple-value-bind (rva size) (w-resource module 9 (w-resource-key (%w-arg 1)))
      (declare (ignore size))
      (if (null rva)
          0
          (let ((image (w-module/image module)) (entries '()))
            (do ((at rva (+ at 8))) (nil)
              (let ((flags (u16 image at)))
                (push (list flags (u16 image (+ at 2)) (u16 image (+ at 4))) entries)
                (when (logtest flags #x80) (return))))
            (w-new-handle (cons :accelerators (nreverse entries))))))))

(defun w-load-icon ()
  "Return a placeholder handle recording the requested icon resource argument without decoding it."
  (w-new-handle (list :icon (%w-arg 1))))

(defun w-get-menu ()
  "Return the window's menu handle, or zero for no menu or an unknown window."
  (let ((window (lookup-w-window (%w-arg 0)))) (if window (w-window/menu window) 0)))

(defun w-check-menu-item ()
  "Set the check mark by command ID and return its previous flag (8 or 0), or #xFFFFFFFF if absent."
  ;; CheckMenuItem (menu, id, flags): the previous state, or -1 (MF_BYPOSITION is not supported)
  (let* ((items (w-object (%w-arg 0)))
         (item (and (listp items) (w-menu-find items (w-uint 1)))))
    (if (null item)
        #xFFFFFFFF
        (prog1 (if (w-menu-item/checked item) 8 0)
          (setf (w-menu-item/checked item) (logtest (w-uint 2) 8))))))

;;; ---- USER32: classes and windows

(defun w-register-class (&optional (wide? t) extended?)
  "Register the caller's WNDCLASSEXW, or WNDCLASSW (RegisterClassW: the same offsets for all this reads), in this
program and return the assigned class atom; EXTENDED? says which, for the style's place.  Without WIDE? the structure is the A
function's, its strings narrow."
  ;; RegisterClassExW (WNDCLASSEXW *), RegisterClassW (WNDCLASSW *)
  (let* ((b (w-read (%w-arg 0) 72))
         (name-arg (u64 b 64))
         (name (if (< name-arg #x10000) (format nil "#~D" name-arg) (string-upcase (w-window-text name-arg wide?))))
         (menu-arg (u64 b 56))
         (gui (main-w-gui))
         (atom (+ #xC000 (length (w-gui/classes gui))))
         (menu (cond ((= menu-arg 0) nil) ((< menu-arg #x10000) menu-arg)
                     (t (string-upcase (w-window-text menu-arg wide?)))))
         (class (make-w-class name atom (u64 b 8) (u64 b 48) menu (u64 b 24) (u64 b 40) wide?
                              (little-endian-u32 b (if extended? 4 0)))))
    (setf (w-gui/classes gui) (cons class (w-gui/classes gui)))
    atom))

(defun w-register-class-ex ()
  "RegisterClassExW." (w-register-class t t))

(defun w-find-class (argument &optional (wide? t))
  "Find a registered window class by atom or by the case-insensitive name, wide or narrow, at ARGUMENT."
  (let ((classes (w-gui/classes (main-w-gui))))
    (if (< argument #x10000)
        (find argument classes :key #'w-class/atom)
        (find (string-upcase (w-window-text argument wide?)) classes :key #'w-class/name :test #'string=))))

(defun w-narrow-char (code)
  "The character CODE of a WM_CHAR as a narrow procedure gets it: one byte even where the code page is UTF-8, as on
Windows, a question mark for others."
  (if (> (ldb (byte 16 0) code) 255) 63 code))

(defun w-send (window message wparam lparam &optional (wide? t))
  "Calls WINDOW's procedure (from the program's Lisp thread): the program's, or a dialog's Lisp one (D155), with the
message's text, wide or without WIDE? narrow, as that one takes it (W-CALL-PROCEDURE); on the thread that made
WINDOW, waiting for it, when that is another of the program's.  After WM_PAINT, its child controls are drawn (D156)."
  (when (w-elsewhere? (w-window/gui window))
    (return-from w-send (w-ask (w-window/gui window) (lambda () (w-send window message wparam lparam wide?)))))
  (let* ((procedure (w-window/procedure window))
         (update (and (= message #xF) (w-window/invalid window) (w-update-rects window)))
         (result (w-call-procedure (if (functionp procedure)
                                       (lambda (message wparam lparam) (funcall procedure window message wparam lparam))
                                       procedure)
                                   (w-window/wide window) (w-window/handle window) message wparam lparam wide?)))
    (when (= message #xF)
      (w-paint-frame window)
      (mapc #'w-paint-frame (w-children window))
      (when *w-after-paint* (let ((*w-update* update)) (funcall *w-after-paint* window))))
    result))

(defun w-update-rects (window)
  "*W-UPDATE* for WINDOW's WM_PAINT: the screen rectangles of its region to paint and of its controls'."
  (let ((client (w-client-rect window)))
    (or (mapcar (lambda (r) (w-moved-rect r (first client) (second client))) (append (w-window/region window) (w-window/inside window)))
        (list (list 0 0 0 0)))))

(defun w-text-length (text wide?)
  "The length of TEXT for a window function: its UTF-16 units when WIDE?, else its UTF-8 bytes."
  (if wide? (length text) (length (w-units-octets text))))

(defun w-control-text-out (text buffer size wide?)
  "Copy TEXT to BUFFER of SIZE characters (NIL: as many as it needs), NUL included, wide or narrow (UTF-8, cut between
characters); the characters copied."
  (cond ((or (= buffer 0) (and size (<= size 0))) 0)
        (wide? (let ((s (if size (subseq text 0 (min (length text) (1- size))) text)))
                 (w-put-wstring buffer s)
                 (length s)))
        (t (let* ((octets (w-units-octets text)) (n (length octets)) (end (if size (min n (1- size)) n)))
             (when (< end n)
               (let next ()
                 (when (and (plusp end) (= (logand (aref octets end) #xC0) #x80))
                   (decf end)
                   (next))))
             (w-put-cstring buffer (subseq octets 0 end))
             end))))

(defun w-new-window-text (text wide?)
  "A new block of the program's heap with TEXT, wide or narrow."
  (let ((block (w-allocate (* (if wide? 2 1) (1+ (w-text-length text wide?))))))
    (w-control-text-out text block nil wide?)
    block))

(defun w-recoded-text (address wide?)
  "A new block of the program's heap with the text at ADDRESS, narrow, as wide text, or with WIDE? the other way round."
  (w-new-window-text (w-window-text address wide?) (not wide?)))

(defparameter +w-text-messages+
  '((#xC . :in) (#xC2 . :in) (#xD . :get) (#xE #xD)                     ; WM_SETTEXT, EM_REPLACESEL, WM_GETTEXT, its length
    (#x180 . :in) (#x181 . :in) (#x18C . :in) (#x18F . :in) (#x1A2 . :in) ; LB_ADD-, INSERT-, SELECT-, FINDSTRING(EXACT)
    (#x143 . :in) (#x14A . :in) (#x14D . :in) (#x14C . :in) (#x158 . :in) ; CB_'s
    (#x189 . #x18A) (#x148 . #x149) (#x18A #x189) (#x149 #x148))          ; LB_GETTEXT, CB_GETLBTEXT and their lengths
  "The messages whose LPARAM is a window's text -> :IN (the procedure reads it), :GET (it writes WPARAM characters), the
number of the message that gives the length of the text it writes, or for that message a list of the one that writes it.")

(defun w-call-procedure (address to-wide? handle message wparam lparam from-wide?)
  "Call the ring-3 window procedure ADDRESS (or a Lisp function of message, wparam and lparam), which takes wide text if TO-WIDE?, with MESSAGE as a wide (FROM-WIDE?) or a
narrow sender gave it: the text of +W-TEXT-MESSAGES+ and WM_CHAR's character are converted on the way there and back.
Its result."
  (let ((kind (and (not (eq (not to-wide?) (not from-wide?))) (cdr (assoc message +w-text-messages+)))))
    (flet ((ask (message wparam lparam)
             (if (functionp address) (funcall address message wparam lparam) (values (%w-call-back address handle message wparam lparam))))
           (count-of (value) (let ((n (ldb (byte 32 0) value))) (if (logbitp 31 n) -1 n))))
      (flet ((fetch (get wparam size)
               ;; the text that the message GET writes into a buffer of SIZE characters
               (let ((block (w-allocate (* 2 (1+ size)) t)))
                 (unwind-protect (progn (ask get wparam block) (w-window-text block to-wide?))
                   (w-free block)))))
        (cond ((= message #x102) (ask message (if (and from-wide? (not to-wide?)) (w-narrow-char wparam) wparam) lparam))
              ((or (null kind) (and (not (consp kind)) (< lparam #x10000))) (ask message wparam lparam))
              ((eq kind :in)
               (let ((block (w-recoded-text lparam from-wide?)))
                 (unwind-protect (ask message wparam block) (w-free block))))
              ((eq kind :get)                                          ; a UTF-16 unit is at most three bytes
               (let* ((size (if (> wparam 4096) (min wparam (1+ (max 0 (count-of (ask #xE 0 0))))) wparam))
                      (n (if to-wide? size (* 3 size))))
                 (w-control-text-out (if (= n 0) "" (fetch #xD n n)) lparam size from-wide?)))
              ((consp kind)
               (let ((n (count-of (ask message wparam lparam))))
                 (if (<= n 0)
                     (ldb (byte 64 0) n)
                     (w-text-length (fetch (first kind) (if (= message #xE) (1+ n) wparam) (1+ n)) from-wide?))))
              (t (let ((n (count-of (ask kind wparam 0))))
                   (if (< n 0)
                       (ldb (byte 64 0) n)
                       (w-control-text-out (fetch message wparam (1+ n)) lparam nil from-wide?)))))))))

(defun w-create-window (&optional (wide? t))
  "Create a window of the requested class, send WM_NCCREATE and WM_CREATE, and return its handle or
zero on failure.  Without WIDE? the call is CreateWindowExA, its strings narrow."
  ;; CreateWindowExW (ex-style, class, name, style, x, y, width, height, parent, menu, instance, param)
  (let ((class (w-find-class (%w-arg 1) wide?)) (default #x80000000) (copies '()))
    (flet ((text-address (address)
             ;; the procedure finds the strings in its CREATESTRUCT as its class has them
             (if (or (< address #x10000) (eq (not wide?) (not (w-class/wide class))))
                 address
                 (car (push (w-recoded-text address wide?) copies)))))
      (if (null class)
          (w-fail 1407 0)                                           ; ERROR_CANNOT_FIND_WND_CLASS
          (prog1
              (w-make-window class (or (w-window-text (%w-arg 2) wide?) "") (w-uint 3)
                             (if (= (w-uint 4) default) nil (w-int 4)) (if (= (w-uint 4) default) nil (w-int 5))
                             (if (= (w-uint 6) default) 320 (w-int 6)) (if (= (w-uint 6) default) 240 (w-int 7))
                             (%w-arg 8) (%w-arg 9) (%w-arg 10) (%w-arg 11)
                             :ex-style (w-uint 0) :name-address (text-address (%w-arg 2))
                             :class-address (text-address (%w-arg 1)))
            (mapc #'w-free copies))))))

(defvar *w-container-window* nil
  "D160, set by win32-dialogs.lisp: a function of (handle) giving the control HANDLE is, when a window is made
inside it, or NIL.")

(defun w-container-host (control)
  "The window whose client area the control CONTROL is in (D160)."
  (w-dialog/window (w-control/dialog control)))

(defun w-make-window (class title style x y width height parent-handle menu-or-id instance param
                      &key (ex-style 0) (name-address 0) (class-address 0))
  "Make a window of the registered CLASS with TITLE, STYLE and EX-STYLE at X, Y (NIL: the default; a child's in its
parent's client coordinates), WIDTH by HEIGHT, send WM_NCCREATE and WM_CREATE with a CREATESTRUCTW (PARAM, and the
program's NAME-ADDRESS and CLASS-ADDRESS) and show it under WS_VISIBLE; its handle, or 0 when its procedure refused.
With WS_CHILD and a window PARENT-HANDLE it is that window's child and MENU-OR-ID is its ID (D157), else its menu."
  (let* ((container (and (logtest style #x40000000) *w-container-window* (funcall *w-container-window* parent-handle)))
         (parent (and (logtest style #x40000000)                             ; WS_CHILD: a child window (D157)
                      (if container (w-container-host container) (lookup-w-window parent-handle))))
         (x (or x (if parent 0 32)))
         (y (or y (if parent 0 32)))
         (menu (cond (parent 0)                                   ; a child's "menu" is its ID
                     ((/= menu-or-id 0) menu-or-id)
                     ((w-class/menu class) (w-load-menu (w-instance-module instance) (w-class/menu class)))
                     (t 0)))
         (handle (w-new-handle :window))
         (window (let ((made (make-w-window handle (current-w-gui) class (w-class/procedure class) style title x y
                                            width height menu parent)))
                   ;; inside a control (D160), its position from the control's corner
                   (setf (w-window/container made) container
                         (w-window/wide made) (or (not (w-class? class)) (w-class/wide class)))
                   (multiple-value-bind (ox oy) (w-parent-origin made)
                     (setf (w-window/x made) (+ ox x) (w-window/y made) (+ oy y)))
                   made))
         (create (w-allocate 80 t)))
    (w-screen)
    (setf (w-window/ex-style window) ex-style)
    (let ((owner (and (null parent) (lookup-w-window parent-handle))))
      (when owner (setf (w-window/owner window) (w-top-level owner))))
    (when parent (setf (w-window/longs window) (list (cons -12 (ldb (byte 32 0) menu-or-id))))) ; GWLP_ID
    ;; a child goes above its parent and the parent's other descendants
    (call-with-mutex *w-windows-lock*
      (lambda ()
        (let ((k (and parent (position-if (lambda (w) (w-descendant? w parent)) *w-windows*))))
          (setq *w-windows* (if k
                                (append (subseq *w-windows* 0 k) (list window) (nthcdr k *w-windows*))
                                (cons window *w-windows*))))))
    ;; CREATESTRUCTW
    (w-put-u64 create param)
    (w-put-u64 (+ create 8) instance)
    (w-put-u64 (+ create 16) (if parent menu-or-id menu))
    (w-put-u64 (+ create 24) parent-handle)
    (w-put-u32 (+ create 32) height)
    (w-put-u32 (+ create 36) width)
    (w-put-u32 (+ create 40) y)
    (w-put-u32 (+ create 44) x)
    (w-put-u32 (+ create 48) style)
    (w-put-u64 (+ create 56) name-address)
    (w-put-u64 (+ create 64) class-address)
    (w-put-u32 (+ create 72) ex-style)
    (if (or (= (w-send window #x81 0 create) 0)                        ; WM_NCCREATE
            (= (w-send window #x1 0 create) #xFFFFFFFFFFFFFFFF))       ; WM_CREATE
        (progn (w-destroy window) 0)
        (progn
          (when (logtest style #x10000000) (w-show window t))          ; WS_VISIBLE
          handle))))

(defun w-destroy (window)
  "Send WINDOW's destruction messages, remove it and its timers, release its capture and redraw if
visible.  The windows it owns go before it is told, the topmost first and each with its own; one of another
thread's stays and has no owner any more (D195).  Is WINDOW the clipboard's owner, it first renders what it left for
delayed rendering (WM_RENDERALLFORMATS, D164)."
  (when (lookup-w-window (w-window/handle window))
    (w-clipboard-owner-going window)
    (w-show window nil)                ; first, as on Windows: what goes inside it uncovers nothing
    (dolist (owned (remove-if-not (lambda (w) (eq (w-window/owner w) window)) *w-windows*))
      (if (eq (w-window/gui owned) (w-window/gui window)) (w-destroy owned) (setf (w-window/owner owned) nil)))
    (w-send window #x2 0 0)            ; WM_DESTROY
    (when *w-window-gone* (funcall *w-window-gone* window t)) ; its child controls, which hear WM_DESTROY after it
    (dolist (child (w-children window)) (w-destroy child)) ; and its child windows (D157)
    (w-send window #x82 0 0)           ; WM_NCDESTROY
    (call-with-mutex *w-windows-lock* (lambda () (setq *w-windows* (remove window *w-windows*))))
    (let ((gui (w-window/gui window)))
      (when (eql (w-gui/focus gui) (w-window/handle window)) (setf (w-gui/focus gui) 0))
      (setf (w-gui/timers gui) (remove (w-window/handle window) (w-gui/timers gui) :key #'first))
      (when (eql (w-gui/capture gui) (w-window/handle window)) (setf (w-gui/capture gui) 0))
      ;; the program's last window gone, the pointer is the arrow again (D161)
      (unless (or (null *w-screen*) (find (w-gui/main gui) *w-windows* :key (lambda (w) (w-gui/main (w-window/gui w)))))
        (set-canvas-cursor-image *w-screen* nil)
        (set-canvas-drag *w-screen* 0 0 nil)))))

(defun w-show (window show &optional (activate? t))
  "Set WINDOW's visibility from SHOW; when it changes, have painted what shows now.  A top-level window shown becomes the
active one, whose keys these are, if ACTIVATE?; when the active one is hidden, another becomes it (D201)."
  (unless (eq (not show) (not (w-window/visible window)))
    (let ((before (and (w-shown? window) (w-frame-pieces window))))
      ;; a program's first window takes the keyboard, a later one only the program's own (D198)
      (when (and show activate? (null (w-window/parent window)))
        (let ((main (w-gui/main (w-window/gui window))))
          (unless (w-program-windows main) (w-give-keyboard main (w-window/gui window)))))
      (when (and (not show) (eql (w-gui/heard (w-window/gui window)) (w-window/handle window)))
        (w-ask (w-window/gui window) (lambda () (w-leave-active window))))
      (setf (w-window/visible window) (and show t))
      (when (and show activate? (null (w-window/parent window)))
        (w-restack window :top)
        (w-foreground (w-window/gui window)))
      (cond ((not show) (when before (w-disappeared window before)))
            ((w-shown? window) (w-appear window)))
      (when (and show activate? (null (w-window/parent window)))
        (w-ask (w-window/gui window) (lambda () (w-shown-active window))))
      (dolist (control *w-popups*) (when (w-control/popup control) (w-compose (w-canvas-rect (w-control/popup control))))))))

(defun w-paint-now (window)
  "Send WM_PAINT for a visible invalid WINDOW and clear its pending paint and erase requests."
  (when (and (w-shown? window) (w-window/invalid window)) (w-paint window)))

(defun w-show-window ()
  "Show or hide the requested window, which hears WM_SHOWWINDOW when that is a change, and return one if it was
previously visible, zero otherwise.  A top-level window shown comes to the top, but by SW_SHOWNOACTIVATE."
  (let* ((window (lookup-w-window (%w-arg 0))) (how (w-int 1)) (show? (/= how 0)))
    (if window
        (prog1 (if (w-window/visible window) 1 0)
          (when (and (w-own-gui? (w-window/gui window)) (not (eq show? (and (w-window/visible window) t))))
            (w-send window #x18 (if show? 1 0) 0))
          (when (and show? (not (w-window/visible window)) (null (w-window/parent window)) (/= how 4))
            (w-restack window :top))
          (w-show window show? (not (member how '(4 7 8)))))                 ; SW_SHOWNOACTIVATE, SHOWMINNOACTIVE, SHOWNA
        0)))

(defun w-update-window ()
  "Deliver any pending paint for the requested window immediately and return one."
  (let ((window (lookup-w-window (%w-arg 0)))) (when window (w-paint-now window)) 1))

(defun w-move-window ()
  "Move and size the requested window (a child's position in its parent's client coordinates), send WM_MOVE and
WM_SIZE and redraw."
  ;; MoveWindow (window, x, y, width, height, repaint)
  (let ((window (lookup-w-window (%w-arg 0))))
    (if (null window)
        0
        (progn (w-place-window window (w-int 1) (w-int 2) (w-int 3) (w-int 4)) 1))))

(defun w-redraw-window ()
  "Invalidate or immediately paint the requested window according to the flags; a null handle
redraws the desktop."
  ;; RedrawWindow (window, rect, region, flags)
  (let ((window (lookup-w-window (%w-arg 0))) (flags (w-uint 3)))
    (cond ((null window) (when (= (%w-arg 0) 0) (w-refresh-all)))
          (t (when (logtest flags 1)    ; RDW_INVALIDATE
               (w-invalidate window (if (= (%w-arg 1) 0) nil (w-get-rect (%w-arg 1))) (logtest flags 4)
                             (logtest flags #x80))) ; RDW_ALLCHILDREN
             (when (logtest flags #x300) ; RDW_UPDATENOW, RDW_ERASENOW
               (w-paint-now window))))
    1))

(defun w-default-text (window message wparam lparam wide?)
  "DefWindowProc's part of WM_SETTEXT, WM_GETTEXT and WM_GETTEXTLENGTH: WINDOW's title itself; its result."
  (case message
    (#xC (setf (w-window/title window) (or (w-window-text lparam wide?) ""))
     (w-refresh-frame window)
     1)
    (#xD (w-control-text-out (w-window/title window) lparam wparam wide?))
    (t (w-text-length (w-window/title window) wide?))))

(defun w-def-window-proc (&optional (wide? t))
  "Provide default processing for window creation, its title, close requests and background painting.  Without WIDE?
the call is DefWindowProcA, its text narrow."
  ;; DefWindowProcW (window, message, wparam, lparam)
  (let ((window (lookup-w-window (%w-arg 0))) (message (w-uint 1)))
    (cond ((null window) 0)
          ((= message #x81) 1)                                      ; WM_NCCREATE
          ((<= #xC message #xE) (w-default-text window message (%w-arg 2) (%w-arg 3) wide?))
          ((= message #x10) (w-destroy window) 0)                  ; WM_CLOSE
          ((and (= message #x112) (= (logand (%w-arg 2) #xFFF0) #xF060)) ; WM_SYSCOMMAND SC_CLOSE
           (w-send window #x10 0 0) 0)
          ((= message #x20) (w-default-set-cursor window (%w-arg 2) (%w-arg 3))) ; WM_SETCURSOR (D161)
          ((= message #x104) (w-default-system-key window (%w-arg 2)))           ; WM_SYSKEYDOWN (D198)
          ((= message #x86) 1)                                      ; WM_NCACTIVATE (D200)
          ((= message #xF)                                          ; WM_PAINT
           (w-erase-region window)
           (w-painted window)
           0)
          (t 0))))

(defun w-default-system-key (window wparam)
  "The default for WM_SYSKEYDOWN of the key WPARAM in WINDOW: Alt+F4 closes its top-level window; 0."
  (when (= (ldb (byte 16 0) wparam) 115) (w-send (w-top-level window) #x112 #xF060 0))
  0)

(defun w-get-system-metrics ()
  "Return the requested screen dimension or fixed GUI metric in pixels, or zero for an unknown
index."
  (let ((canvas (w-screen)))
    (case (w-int 0)
      (0 (canvas/width canvas)) (1 (canvas/height canvas))
      (4 +w-caption+) (15 +w-menu-bar+) (7 +w-border+) (8 +w-border+)
      ((5 6) 1) ((11 12) 32) ((49 50) 16) ((13 14) 32)
      (t 0))))

(defun w-adjust-window-rect ()
  "Expand the client RECT in place to include the frame, caption and menu for the requested style."
  ;; AdjustWindowRect (rect, style, menu)
  (destructuring-bind (l top r bottom) (w-nonclient (w-uint 1) (/= (w-int 2) 0))
    (destructuring-bind (x1 y1 x2 y2) (w-get-rect (%w-arg 0))
      (w-put-rect (%w-arg 0) (list (- x1 l) (- y1 top) (+ x2 r) (+ y2 bottom)))
      1)))

(defun w-monitor-from-rect ()
  "Return the single monitor handle, one, regardless of the supplied rectangle."
  1)

(defun w-get-monitor-info ()
  "Report the entire canvas as both the primary monitor and its work area."
  (let ((canvas (w-screen)) (mi (%w-arg 1)))
    (w-put-rect (+ mi 4) (list 0 0 (canvas/width canvas) (canvas/height canvas)))
    (w-put-rect (+ mi 20) (list 0 0 (canvas/width canvas) (canvas/height canvas)))
    (w-put-u32 (+ mi 36) 1)
    1))

(defun w-intersect-rect ()
  "Store the intersection of two RECTs and return one, or store an empty RECT and return zero."
  (destructuring-bind (a1 b1 a2 b2) (w-get-rect (%w-arg 1))
    (destructuring-bind (c1 d1 c2 d2) (w-get-rect (%w-arg 2))
      (let ((x1 (max a1 c1)) (y1 (max b1 d1)) (x2 (min a2 c2)) (y2 (min b2 d2)))
        (if (and (< x1 x2) (< y1 y2))
            (progn (w-put-rect (%w-arg 0) (list x1 y1 x2 y2)) 1)
            (progn (w-put-rect (%w-arg 0) (list 0 0 0 0)) 0))))))

(defun w-set-capture ()
  "Give the requested window mouse capture and return the previous one, of this thread and those attached to it; 0 for
another thread's window, which gets none."
  (let ((gui (current-w-gui)))
    (if (eq (w-gui/shared (or (w-handle-gui (%w-arg 0)) gui)) (w-gui/shared gui))
        (prog1 (w-gui/capture gui) (setf (w-gui/capture gui) (%w-arg 0)))
        0)))
(defun w-release-capture ()
  "Clear mouse capture for the running thread and return one."
  (setf (w-gui/capture (current-w-gui)) 0) 1)

(defun w-set-timer ()
  "Install or replace a repeating timer with a minimum interval of 10 ms and return its ID."
  ;; SetTimer (window, id, milliseconds, procedure)
  (let* ((window (%w-arg 0)) (gui (or (w-handle-gui window) (current-w-gui))) (id (if (= (%w-arg 0) 0) (w-new-handle :timer) (%w-arg 1)))
         (ms (max 10 (w-uint 2))))
    (setf (w-gui/timers gui)
          (append (remove-if (lambda (timer) (and (eql (first timer) window) (eql (second timer) id))) (w-gui/timers gui))
                  (list (list window id ms (%w-arg 3) (+ (get-internal-real-time) (floor (* ms internal-time-units-per-second) 1000))))))
    id))

(defun w-post-quit (gui code)
  "Have GUI's message pump deliver WM_QUIT with CODE, a new message even if one before was looked at."
  (call-with-mutex (w-gui/lock gui)
    (lambda () (setf (w-gui/quit gui) code (w-gui/seen gui) (remove :quit (w-gui/seen gui))))))

(defun w-post-quit-message ()
  "Record the exit code for the program's message pump to deliver with WM_QUIT."
  (w-post-quit (current-w-gui) (w-int 0)) 0)

(defun w-wsprintf ()
  "Format variadic arguments with wide %s strings, write a terminated wide result and return its
length."
  ;; wsprintfW (buffer, format, ...): a wide format, %s wide
  (let* ((format (map '(vector (unsigned-byte 8)) (lambda (c) (min 255 (char-code c))) (w-wstring (%w-arg 1))))
         (b (w-format format (w-arguments-from 2) t)))
    (w-put-wstring (%w-arg 0) (map 'string #'code-char b))
    (length b)))

;;; ---- messages

(defun w-message-for-input (gui event)
  "EVENT (:mouse x y message buttons), (:key vk down-p alt-p character scan) or (:char code handle system-p) as a message:
(hwnd message wparam lparam), or NIL.  Keys go to the program's topmost enabled window; a disabled window's mouse input is
dropped.  CHARACTER is the code the key types, for TranslateMessage, whose :CHAR goes to the window HANDLE; SCAN is the
key's scan code, plus 256 for an extended one."
  (if (member (first event) '(:key :char))
      (let ((window (w-key-window gui)) (handle (and (eq (first event) :char) (third event))))
        (if handle
            (and (or (w-control-of handle) (lookup-w-window handle))
                 (list handle (if (fourth event) #x106 #x102) (second event) 1))          ; WM_SYSCHAR, WM_CHAR
        (and window
             (or (eq (w-window/gui window) gui) (w-own-gui? (w-window/gui window)))   ; an attached thread's may be
             (let ((m (if (eq (first event) :char)
                          (list (w-window/handle window) #x102 (second event) 1) ; WM_CHAR
                          (destructuring-bind (vk down? &optional alt? character (scan 0)) (rest event)
                            (let ((repeat? (and down? (member vk (w-gui/keys gui)))))
                              ;; the keys down, for GetKeyState and Shift+Tab (D159)
                              (setf (w-gui/keys gui) (if down? (adjoin vk (w-gui/keys gui)) (remove vk (w-gui/keys gui))))
                              (when down?
                                (setf (w-gui/typed gui)
                                      (append (and character (list (cons vk character))) (remove vk (w-gui/typed gui) :key #'car))))
                              ;; WM_KEYDOWN/UP, with Alt WM_SYSKEYDOWN/UP and the context bit
                              (list (w-window/handle window) (+ (if down? #x100 #x101) (if alt? 4 0)) vk
                                    (logior (if down? 1 #xC0000001) (ash scan 16) (if repeat? #x40000000 0)
                                            (if alt? #x20000000 0))))))))
               ;; to the focused child control, if any (D156)
               (or (and *w-key-input* (funcall *w-key-input* window m)) m)))))
      (destructuring-bind (x y message buttons) (rest event)
        (when (member message '(#x201 #x204 #x207))
          ;; a click raises; it activates when its message is dispatched (W-CLICK-ACTIVATES), on the frame at once
          (let* ((hit (w-window-at x y)) (top (and hit (w-top-level hit))))
            (when (and hit (eq (w-window/gui hit) gui) (w-window/enabled top) (not (w-popup-at x y)))
              (w-restack top :top)
              (w-foreground gui)
              (destructuring-bind (x1 y1 x2 y2) (w-client-rect top)
                (unless (and (<= x1 x) (< x x2) (<= y1 y) (< y y2))
                  ;; the program hears of it before its next message (D201); W-ASK would take GUI's lock again
                  (setf (w-gui/requests gui)
                        (append (w-gui/requests gui)
                                (list (make-w-request (lambda () (when (member top *w-windows*) (w-click-activates top message))))))))))))
        (let ((window (or (and (/= (w-gui/capture gui) 0) (lookup-w-window (w-gui/capture gui)))
                          (w-window-at x y))))
          (when (and window (eq (w-window/gui window) gui) (w-usable? window))
            (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
              (cond ((or (and (<= x1 x) (< x x2) (<= y1 y) (< y y2)) (/= (w-gui/capture gui) 0) (w-popup-at x y))
                     ;; to the child control at the point, if any (D156), unless a window has the capture (D161)
                     (or (and *w-child-input* (zerop (w-gui/capture gui))
                              (funcall *w-child-input* window message (- x x1) (- y y1) buttons))
                         (list (w-window/handle window) message buttons
                               (logior (ldb (byte 16 0) (- x x1)) (ash (ldb (byte 16 0) (- y y1)) 16)))))
                    ;; a left click on the close box
                    ((and (= message #x202) (w-has-caption? (w-window/style window)) (null (w-window/parent window))
                          (let ((cx (- x2 18)) (top (+ (w-window/y window) +w-border+)))
                            (and (<= cx x (+ cx 15)) (<= (+ top 2) y (+ top 15)))))
                     (list (w-window/handle window) #x112 #xF060 0))
                    (t nil))))))))

(defun w-active-window (gui)
  "The active window of GUI's thread and those attached to it: the top-level window last shown or given the focus while
it takes input, else the topmost that does; NIL after threads parted, until one is activated."
  (let ((active (w-gui/active gui)))
    (flet ((usable? (w) (and (w-window/visible w) (w-window/enabled w) (eq (w-gui/shared (w-window/gui w)) (w-gui/shared gui)))))
      (unless (eq active :none)
        (let ((window (and active (lookup-w-window active))))
          (if (and window (null (w-window/parent window)) (usable? window))
              window
              (find-if (lambda (w) (and (null (w-window/parent w)) (usable? w))) *w-windows*)))))))

(defun w-key-window (gui)
  "The window GUI's keys go to: the focus window SetFocus chose, while it shows in the active window; else that window."
  (let ((top (w-active-window gui)) (focus (lookup-w-window (w-gui/focus gui))))
    (if (and focus top (eq (w-top-level focus) top) (w-shown? focus) (w-usable? focus)) focus top)))

(defun w-window-at (x y)
  "Return the topmost visible window containing screen point X, Y, including its frame, or NIL; a child window
only where it shows inside its parent's client area.  A combo box's list is its window's."
  (let ((control (w-popup-at x y)))
    (when control (return-from w-window-at (w-dialog/window (w-control/dialog control)))))
  (find-if (lambda (w) (and (w-shown? w)
                            (<= (w-window/x w) x) (< x (+ (w-window/x w) (w-window/width w)))
                            (<= (w-window/y w) y) (< y (+ (w-window/y w) (w-window/height w)))
                            (or (null (w-window/parent w))
                                (destructuring-bind (x1 y1 x2 y2) (w-container-limit (w-clip-rect (w-window/parent w)) w)
                                  (and (<= x1 x) (< x x2) (<= y1 y) (< y y2))))))
           *w-windows*))

(defun w-queued (gui)
  "What waits for GUI's thread, as (QS_ bits . item) each: requests of other threads, input, posted messages,
WM_QUIT, windows to paint and timers due.  An item is EQL to itself as long as it is the same one: a window's is its
region, which W-INVALIDATE makes anew, and a timer's the time it was due.  Call it holding GUI's lock."
  (let ((now (get-internal-real-time)))
    (append (mapcar (lambda (request) (cons #x40 request)) (w-gui/requests gui))                 ; QS_SENDMESSAGE
            (mapcar (lambda (event)                                      ; QS_KEY, QS_MOUSEMOVE, QS_MOUSEBUTTON
                      (cons (cond ((not (eq (first event) :mouse)) 1) ((= (fourth event) #x200) 2) (t 4)) event))
                    (w-gui/input gui))
            ;; QS_POSTMESSAGE and QS_ALLPOSTMESSAGE; input PeekMessage left here is still input too
            (mapcar (lambda (m)
                      (let ((message (second m)))
                        (cons (logior #x108 (cond ((<= #x100 message #x109) 1) ((= message #x200) 2)
                                                  ((<= #x201 message #x20E) 4) ((= message #x113) #x10) (t 0)))
                              m)))
                    (w-gui/posted gui))
            (and (w-gui/quit gui) (list (cons #x108 :quit)))
            (mapcan (lambda (w)
                      (if (and (eq (w-window/gui w) gui) (w-window/invalid w) (w-shown? w))
                          (list (cons #x20 (w-window/invalid w)))
                          '()))
                    *w-windows*)
            (mapcan (lambda (timer)
                      (if (>= now (fifth timer))
                          (list (cons #x10 (fifth timer)))
                          '()))
                    (w-gui/timers gui)))))

(defun w-look (gui &optional (mask -1))
  "The thread looks at its queue: what waits there now, of the kinds in MASK, is no longer new to
MsgWaitForMultipleObjects and GetQueueStatus.  Another thread's request stays new until it is served.  Call it
holding GUI's lock, before taking a message, so that one that comes later is new."
  (setf (w-gui/seen gui)
        (mapcan (lambda (entry)
                  (destructuring-bind (bits . item) entry
                    (if (and (/= bits #x40) (or (logtest bits mask) (member item (w-gui/seen gui))))
                        (list item)
                        '())))
                (w-queued gui))))

(defun w-queue-bits (gui &optional look)
  "The QS_ bits of everything that waits for GUI's thread, and of what is new since it last looked.  With LOOK, a mask,
it looks at those kinds now (W-LOOK), in one step, so that no message in between is missed."
  (call-with-mutex (w-gui/lock gui)
    (lambda ()
      (let ((all 0) (new 0))
        (mapc (lambda (entry)
                (destructuring-bind (bits . item) entry
                  (setq all (logior all bits))
                  (unless (member item (w-gui/seen gui)) (setq new (logior new bits)))))
              (w-queued gui))
        (when look (w-look gui look))
        (values all new)))))

(defun w-next-message (gui)
  "Select the next input, posted, quit, paint or timer message in that order. Mark GUI idle if none
is ready.  An animated cursor (D162) shows its next frame meanwhile.  WM_QUIT comes once, as on Windows: a program
(or a DLL) that goes on pumping messages sees what is posted after it."
  (w-animate-cursor gui)
  (call-with-mutex
   (w-gui/lock gui)
   (lambda ()
     (w-look gui)
     (let ((m
     (or (let ((kept (shiftf (w-gui/kept gui) nil)))                      ; what PeekMessage left comes before newer input
           (when (and kept (member kept (w-gui/posted gui) :test #'eq))
             (setf (w-gui/posted gui) (remove kept (w-gui/posted gui) :count 1 :test #'eq))
             kept))
         (let next ()
           (let ((input (w-gui/input gui)))
             (when input
               (setf (w-gui/input gui) (rest input))
               (or (w-message-for-input gui (first input)) (next)))))
         (and (w-gui/posted gui) (let ((items (w-gui/posted gui)))
                                   (setf (w-gui/posted gui) (cdr items))
                                   (car items)))
         (let ((code (w-gui/quit gui)))
           (when code
             (setf (w-gui/quit gui) nil)
             (list 0 #x12 (ldb (byte 32 0) code) 0)))
         ;; the bottommost first, so that a parent paints before its children (D157)
         (let ((window (find-if (lambda (w) (and (eq (w-window/gui w) gui) (w-window/invalid w) (w-shown? w)))
                                (reverse *w-windows*))))
           (and window (list (w-window/handle window) #xF 0 0)))
         (let* ((now (get-internal-real-time))
                (timer (find-if (lambda (timer) (>= now (fifth timer))) (w-gui/timers gui))))
           (when timer
             (setf (fifth timer) (+ now (floor (* (third timer) internal-time-units-per-second) 1000)))
             (list (first timer) #x113 (second timer) (fourth timer)))))))
       (setf (w-gui/idle gui) (and (null m) (null (w-gui/requests gui))))
       m))))

(defun w-write-message (gui address m &optional (wide? t))
  "Write the message M, (hwnd message wparam lparam), at ADDRESS as a MSG, with the time and GUI's pointer; without
WIDE?, for GetMessageA and PeekMessageA, a WM_CHAR's character is narrow."
  (let ((b (make-array 48 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u64 b 0 (first m))
    (put-u32 b 8 (second m))
    (put-u64 b 16 (ldb (byte 64 0) (if (or wide? (not (member (second m) '(#x102 #x106)))) (third m) (w-narrow-char (third m)))))
    (put-u64 b 24 (ldb (byte 64 0) (fourth m)))
    (put-u32 b 32 (w-tick))
    (put-u32 b 36 (ldb (byte 32 0) (car (w-gui/point (w-gui/main gui)))))
    (put-u32 b 40 (ldb (byte 32 0) (cdr (w-gui/point (w-gui/main gui)))))
    (w-write address b)))

(defun w-get-message (&optional (wide? t))
  "Poll for a message and write a timestamped MSG; return zero for WM_QUIT or process termination,
one otherwise.  Without WIDE? the call is GetMessageA, a WM_CHAR's character narrow.  What other threads sent comes first,
as on Windows: a program hears that it has the keyboard before its first key (D200)."
  ;; GetMessageW (msg, window, first, last): waits for a message
  (let ((gui (current-w-gui)) (process *w-process*) (address (%w-arg 0)))
    (let next ()
      (w-serve-requests gui)                                              ; D164: other programs' sent messages
      (let ((m (w-next-message gui)))
        (cond (m
               (w-write-message gui address m wide?)
               (if (= (second m) #x12) 0 1))
              ((or (process/exit-code process) (process/signal process)
                   (and (/= *w-block* 0) (/= (%mem-ref32 (+ *w-block* #.(djos-constants:thread-offset :kill))) 0)))
               0)
              (t
               (unless (w-serve-requests gui)
                 (w-unlocked (lambda () (sleep 1/100))))
               (next)))))))

(defun w-translate-key (gui handle message vk)
  "TranslateMessage's work for the MESSAGE of the key VK to the window or control HANDLE of GUI's thread: when a key went
down that types a character, its WM_CHAR, or with Alt WM_SYSCHAR, is the next message to HANDLE (D198)."
  (let ((typed (and (member message '(#x100 #x104)) (assoc vk (w-gui/typed gui)))))
    (when typed
      (call-with-mutex (w-gui/lock gui)
        (lambda () (push (list :char (cdr typed) handle (= message #x104)) (w-gui/input gui)))))))

(defun w-translate-message ()
  "TranslateMessage (msg): the character of a key that went down (W-TRANSLATE-KEY); 1 for a key's message, else 0."
  (let* ((b (w-read (%w-arg 0) 32)) (message (little-endian-u32 b 8)))
    (cond ((member message '(#x100 #x101 #x104 #x105))
           (w-translate-key (current-w-gui) (u64 b 0) message (u64 b 16))
           1)
          (t 0))))

(defun w-dispatch-message ()
  "Route a MSG to its timer callback or window procedure, clearing pending paint state after
WM_PAINT."
  (let* ((b (w-read (%w-arg 0) 32))
         (hwnd (u64 b 0)) (message (little-endian-u32 b 8)) (wparam (u64 b 16)) (lparam (u64 b 24)))
    (if (and (= message #x113) (/= lparam 0))
        (%w-call-back lparam hwnd message wparam (w-tick))
        (let ((window (lookup-w-window hwnd)))
          (cond ((null window) 0)
                ((= message #xF)
                 (w-paint window))
                (t (w-send window message wparam lparam)))))))

(defun w-translate-accelerator ()
  "Send WM_COMMAND for a matching accelerator and return one, or zero for no match: a virtual key with just the Shift,
Ctrl and Alt it names (D198), or a character."
  ;; TranslateAcceleratorW (window, table, msg)
  (let* ((table (w-object (%w-arg 1)))
         (b (w-read (%w-arg 2) 32))
         (message (little-endian-u32 b 8)) (key (ldb (byte 16 0) (u64 b 16)))
         (window (lookup-w-window (%w-arg 0))) (down (w-gui/keys (current-w-gui)))
         (key? (member message '(#x100 #x104)))
         ;; FSHIFT, FCONTROL, FALT
         (modifiers (logior (if (and key? (member 16 down)) 4 0) (if (and key? (member 17 down)) 8 0)
                            (if (member message '(#x104 #x106)) 16 0))))
    (if (and window (consp table) (eq (car table) :accelerators) (or key? (member message '(#x102 #x106))))
        (let ((entry (find-if (lambda (e) (and (eq (logtest (first e) 1) (and key? t)) (= (second e) key)
                                               (= (logand (first e) (if key? 28 16)) modifiers)))
                              (cdr table))))
          (if entry
              (progn (w-send window #x111 (logior (third entry) #x10000) 0) 1)
              0))
        0)))

;;; ---- GDI32

(defun w-get-dc ()
  "Create a device context for the specified window and return its handle, or zero for an unknown
window; for no window (NULL), the screen's (D162: a DC whose bitmap is the screen canvas's pixels, so that
CreateCompatibleBitmap makes color bitmaps for it)."
  (let ((handle (%w-arg 0)))
    (cond ((lookup-w-window handle) (w-new-handle (make-w-dc (lookup-w-window handle) 0)))
          ((zerop handle)
           (let ((canvas (w-screen)))
             (w-new-handle (make-w-dc nil (w-new-handle (make-w-bitmap (canvas/width canvas) (canvas/height canvas)
                                                                       (canvas/pixels canvas)))))))
          (t 0))))
(defun w-release-dc ()
  "Remove the window DC handle supplied as the second argument and report success."
  (remhash (%w-arg 1) (w-gui/handles (current-w-gui))) 1)
(defun w-create-compatible-dc ()
  "Create a memory DC with the default bitmap selected and return its handle."
  (w-new-handle (make-w-dc nil +w-default-bitmap+)))
(defun w-delete-dc ()
  "Discard the specified device context handle and return one."
  (remhash (%w-arg 0) (w-gui/handles (current-w-gui))) 1)

(defun w-delete-object ()
  "Remove a bitmap or brush handle; leave other GUI objects intact and report success."
  (let ((object (w-object (%w-arg 0))))
    (when (or (w-bitmap? object) (w-brush? object)) (remhash (%w-arg 0) (w-gui/handles (current-w-gui)))))
  1)

(defun w-get-stock-object ()
  "Compute the reserved stock object handle for the caller's index."
  (+ +w-stock-base+ (* 4 (w-uint 0))))

(defun w-select-object ()
  "Select a bitmap into the DC and return its previous handle. Other selections report the white
stock brush."
  (let ((dc (w-object (%w-arg 0))) (object (%w-arg 1)))
    (cond ((not (w-dc? dc)) 0)
          ((or (w-bitmap? (w-object object)) (= object +w-default-bitmap+))
           (prog1 (w-dc/bitmap dc) (setf (w-dc/bitmap dc) object)))
          (t (+ +w-stock-base+ (* 4 0))))))

(defun w-begin-paint ()
  "Erase the update area if requested, validate it and write a PAINTSTRUCT with the new DC and paint
rectangle."
  ;; BeginPaint (window, PAINTSTRUCT *)
  (let ((window (lookup-w-window (%w-arg 0))))
    (if (null window)
        0
        (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
          (declare (ignore x2 y2))
          (let* ((rect (or (w-window/invalid window) (list 0 0 0 0)))
                 (b (make-array 72 :element-type '(unsigned-byte 8) :initial-element 0))
                 (context (make-w-dc window 0)) (dc (w-new-handle context)))
            (w-paint-frame window)
            (w-erase-region window)
            ;; the DC draws on what is to be painted only
            (setf (w-dc/bounds context) (or (mapcar (lambda (r) (w-moved-rect r x1 y1)) (w-window/region window)) (list (list 0 0 0 0))))
            (w-painted window)
            (incf (w-gui/paints (w-window/gui window)))
            (put-u64 b 0 dc)
            (for-each-from 12 4 rect (lambda (i v) (put-u32 b i (ldb (byte 32 0) v))))
            (w-write (%w-arg 1) b)
            dc)))))

(defun w-end-paint ()
  "Release the device context recorded in the caller's PAINTSTRUCT and report success."
  (remhash (w-u64 (%w-arg 1)) (w-gui/handles (current-w-gui)))
  1)

(defun w-bit-blt ()
  "Copy pixels between two device contexts regardless of raster operation; return zero for invalid
contexts."
  ;; BitBlt (dc, x, y, width, height, source dc, sx, sy, rop): copies, whatever the rop
  (let ((destination (w-object (%w-arg 0))) (source (w-object (%w-arg 5))))
    (if (and (w-dc? destination) (w-dc? source))
        (progn (w-blit destination (w-int 1) (w-int 2) (w-int 3) (w-int 4) source (w-int 6) (w-int 7)) 1)
        0)))

;;; ---- ADVAPI32: the registry

(defun w-root-key (handle)
  "Return the full registry root name for a predefined 32-bit key HANDLE, or NIL."
  (case handle
    (#x80000000 "HKEY_CLASSES_ROOT") (#x80000001 "HKEY_CURRENT_USER") (#x80000002 "HKEY_LOCAL_MACHINE")
    (#x80000003 "HKEY_USERS") (t nil)))

(defun w-key-path (handle)
  "Resolve a predefined or open registry key HANDLE to its path, or NIL for other handles."
  (or (w-root-key (ldb (byte 32 0) handle))
      (let ((object (w-object handle))) (and (consp object) (eq (car object) :key) (cdr object)))))

(defun w-registry-path (key)
  "KEY (\"HKCU\\\\Software\\\\...\" or the full root's name) as the registry's table has it."
  (let* ((key (string-upcase (string-right-trim "\\" key)))
         (slash (position #\\ key))
         (root (subseq key 0 (or slash (length key)))))
    (concatenate 'string
                 (cond ((string= root "HKCU") "HKEY_CURRENT_USER") ((string= root "HKLM") "HKEY_LOCAL_MACHINE") (t root))
                 (if slash (subseq key slash) ""))))

(defun w-reg-open (create)
  "Open a registry subkey and write its handle, making missing keys and reporting disposition in
CREATE mode."
  ;; RegOpenKeyExW (key, subkey, options, sam, &result) / RegCreateKeyExW (key, subkey, 0, class,
  ;; options, sam, security, &result, &disposition)
  (let ((base (w-key-path (%w-arg 0))))
    (if (null base)
        6                               ; ERROR_INVALID_HANDLE
        (let* ((sub (if (= (%w-arg 1) 0) "" (w-wstring (%w-arg 1))))
               (path (w-registry-path (if (string= sub "") base (concatenate 'string base "\\" sub))))
               (exists (gethash path *w-registry*)))
          (cond ((or exists create)
                 (unless exists (setf (gethash path *w-registry*) (make-hash-table :test 'equal)))
                 (w-put-u64 (%w-arg (if create 7 4)) (w-new-handle (cons :key path)))
                 (when (and create (/= (%w-arg 8) 0)) (w-put-u32 (%w-arg 8) (if exists 2 1)))
                 0)
                (t 2))))))                ; ERROR_FILE_NOT_FOUND

(defun w-reg-open-key ()
  "Open an existing registry subkey without creating it; return a Windows error code or zero."
  (w-reg-open nil))
(defun w-reg-create-key ()
  "Open or create the requested registry key and optionally report whether it already existed."
  (w-reg-open t))
(defun w-reg-close-key ()
  "Drop the open registry handle without deleting the key or its values."
  (remhash (%w-arg 0) (w-gui/handles (current-w-gui))) 0)

(defun w-reg-query-value ()
  "Report a registry value's type and byte count, copying data on request or returning
ERROR_MORE_DATA if too small."
  ;; RegQueryValueExW (key, name, reserved, &type, data, &size)
  (let* ((path (w-key-path (%w-arg 0)))
         (values (and path (gethash path *w-registry*)))
         (entry (and values (gethash (string-upcase (if (= (%w-arg 1) 0) "" (w-wstring (%w-arg 1)))) values))))
    (cond ((null path) 6)
          ((null entry) 2)
          (t (let* ((octets (cdr entry)) (size-at (%w-arg 5)) (room (if (= size-at 0) 0 (w-u32 size-at))))
               (unless (= (%w-arg 3) 0) (w-put-u32 (%w-arg 3) (car entry)))
               (cond ((= (%w-arg 4) 0) (unless (= size-at 0) (w-put-u32 size-at (length octets))) 0)
                     ((< room (length octets)) (w-put-u32 size-at (length octets)) 234) ; ERROR_MORE_DATA
                     (t (w-write (%w-arg 4) octets) (w-put-u32 size-at (length octets)) 0)))))))

(defun w-reg-set-value ()
  "Store the caller's type and raw bytes under the case-insensitive value name, using the empty name
for NULL."
  ;; RegSetValueExW (key, name, reserved, type, data, size)
  (let* ((path (w-key-path (%w-arg 0)))
         (values (and path (gethash path *w-registry*))))
    (if (null values)
        6
        (progn (setf (gethash (string-upcase (if (= (%w-arg 1) 0) "" (w-wstring (%w-arg 1)))) values)
                     (cons (w-uint 3) (if (= (w-uint 5) 0) (make-array 0 :element-type '(unsigned-byte 8))
                                           (w-read (%w-arg 4) (w-uint 5)))))
               0))))

(defun win32-registry-set (key name value)
  "Sets the registry value NAME of KEY (\"HKCU\\\\Software\\\\...\"; made when missing) to VALUE: an
integer (REG_DWORD), a string (REG_SZ) or octets (REG_BINARY)."
  (let* ((path (w-registry-path key))
         (values (or (gethash path *w-registry*) (setf (gethash path *w-registry*) (make-hash-table :test 'equal)))))
    (setf (gethash (string-upcase name) values)
          (etypecase value
            (integer (let ((b (make-array 4 :element-type '(unsigned-byte 8)))) (put-u32 b 0 (ldb (byte 32 0) value)) (cons 4 b)))
            (string (cons 1 (w-wide-octets value)))
            (vector (cons 3 (coerce value '(vector (unsigned-byte 8)))))))
    value))

(defun win32-registry-value (key name)
  "The registry value NAME of KEY: an integer for REG_DWORD, a string for REG_SZ, else octets; NIL
when there is none.  Its type is the second value."
  (let* ((values (gethash (w-registry-path key) *w-registry*))
         (entry (and values (gethash (string-upcase name) values))))
    (when entry
      (let ((octets (cdr entry)))
        (values (case (car entry)
                  (4 (little-endian-u32 octets 0))
                  ((1 2) (let ((s (make-string-output-stream)))
                           (do ((i 0 (+ i 2))) ((or (>= (1+ i) (length octets)) (= (u16 octets i) 0)))
                             (write-char (code-char (u16 octets i)) s))
                           (get-output-stream-string s)))
                  (t octets))
                (car entry))))))

;;; ---- KERNEL32 and the C runtime (ucrtbase)

(defun w-get-command-line-w ()
  "Return the program address of the wide command line prepared at startup."
  (w-u64 (+ +w-data+ +w-wcmdln+)))

(defun w-get-module-handle-w ()
  "Resolve a wide module name to its base, returning the executable base for NULL or zero if not
found."
  (if (= (%w-arg 0) 0)
      (w-module/base (w-exe))
      (let ((m (w-module-named (w-wstring (%w-arg 0))))) (if m (w-module/base m) 0))))

(defun w-reallocate (old n zero)
  "Ensure at least N bytes at OLD or a replacement, preserving contents and optionally zeroing new
storage. Return zero on failure."
  (let ((size (and (/= old 0) (gethash old (win32/blocks *w*)))))
    (cond ((eql old 0) (w-allocate n zero))
          ((null size) 0)
          ((<= n size) old)
          (t (let ((new (w-allocate n zero)))
               (unless (eql new 0)
                 (w-write new (w-read old size))
                 (w-free old))
               new)))))

(defun w-heap-alloc ()
  "Allocate from the program heap, honoring HEAP_ZERO_MEMORY, and return the block address or zero."
  (w-allocate (%w-arg 2) (logtest (w-uint 1) 8)))
(defun w-heap-realloc ()
  "Grow a process heap allocation, clearing new storage if HEAP_ZERO_MEMORY is set."
  (w-reallocate (%w-arg 2) (%w-arg 3) (logtest (w-uint 1) 8)))
(defun w-heap-free ()
  "Return a non-null block to the process heap and report success even for NULL."
  (unless (= (%w-arg 2) 0) (w-free (%w-arg 2))) 1)

(defun w-acrt-iob-func ()
  "Return the address of the indexed 48-byte standard FILE in the system data page."
  (+ +w-data+ +w-iob+ (* 48 (w-uint 0))))
(defun w-p-argc ()
  "Return the address of the CRT variable holding the program's argument count."
  (+ +w-data+ +w-argc+))
(defun w-p-wargv ()
  "Return the address of the CRT pointer to the wide argument vector."
  (+ +w-data+ +w-wargv+))
(defun w-wenviron ()
  "Return the program pointer to the wide environment vector."
  (w-u64 (+ +w-data+ +w-wenviron+)))

(defun w-srand ()
  "Set the program's 32-bit seed for subsequent calls to rand."
  (setf (w-gui/seed (current-w-gui)) (w-uint 0)) 0)
(defun w-rand ()
  "Advance the CRT linear congruential generator and return bits 16 through 30 of the new seed."
  (let ((gui (current-w-gui)))
    (setf (w-gui/seed gui) (ldb (byte 32 0) (+ (* (w-gui/seed gui) 214013) 2531011)))
    (ldb (byte 15 16) (w-gui/seed gui))))

(defun w-strcspn ()
  "Count leading bytes of the first C string not present in the second."
  (let ((s (w-cbytes (%w-arg 0))) (reject (w-cbytes (%w-arg 1))))
    (or (position-if (lambda (c) (find c reject)) s) (length s))))

(defun w-stdio-common-vsprintf ()
  "Format a va_list into a bounded C buffer. For truncation return the required length if option bit
1 is set, else -1."
  ;; __stdio_common_vsprintf (options, buffer, count, format, locale, va_list)
  (let* ((b (w-format (w-cbytes (%w-arg 3)) (w-va-list (%w-arg 5))))
         (buffer (%w-arg 1)) (count (%w-arg 2)) (n (length b)))
    (cond ((= buffer 0) n)
          ((< n count) (w-put-cstring buffer b) n)
          (t (when (> count 0)
               (w-write buffer b 0 (1- count))
               (w-put-u8 (+ buffer count -1) 0))
             (if (logtest (%w-arg 0) 2) n -1)))))

(defun w-unresolved ()
  "Warn on the program's error stream that a delay-loaded function was called and return zero."
  (format (process/error-output *w-process*) "~&DJOS: a delay-loaded function was called~%")
  0)

;;; ---- the table

(defparameter +w-gui-functions+
  '(("kernel32.dll" "GetCommandLineW" :int w-get-command-line-w)
    ("kernel32.dll" "GetModuleHandleW" :int w-get-module-handle-w)
    ("kernel32.dll" "GetStartupInfoW" :int w-get-startup-info)
    ("kernel32.dll" "GetProcessHeap" :int w-process-heap)
    ("kernel32.dll" "HeapAlloc" :int w-heap-alloc)
    ("kernel32.dll" "HeapReAlloc" :int w-heap-realloc)
    ("kernel32.dll" "HeapFree" :int w-heap-free)
    ("kernel32.dll" "DelayLoadFailureHook" :int w-unresolved)
    ("kernel32.dll" "ResolveDelayLoadedAPI" :int w-unresolved)
    ("ntdll.dll" "_vsnprintf" :int w-vsnprintf)
    ("comctl32.dll" "InitCommonControls" :int w-zero)
    ("advapi32.dll" "RegOpenKeyExW" :int w-reg-open-key)
    ("advapi32.dll" "RegCreateKeyExW" :int w-reg-create-key)
    ("advapi32.dll" "RegCloseKey" :int w-reg-close-key)
    ("advapi32.dll" "RegQueryValueExW" :int w-reg-query-value)
    ("advapi32.dll" "RegSetValueExW" :int w-reg-set-value)
    ("gdi32.dll" "BitBlt" :int w-bit-blt)
    ("gdi32.dll" "CreateCompatibleDC" :int w-create-compatible-dc)
    ("gdi32.dll" "DeleteDC" :int w-delete-dc)
    ("gdi32.dll" "DeleteObject" :int w-delete-object)
    ("gdi32.dll" "GetStockObject" :int w-get-stock-object)
    ("gdi32.dll" "SelectObject" :int w-select-object)
    ("user32.dll" "AdjustWindowRect" :int w-adjust-window-rect)
    ("user32.dll" "BeginPaint" :int w-begin-paint)
    ("user32.dll" "CheckMenuItem" :int w-check-menu-item)
    ("user32.dll" "CreateWindowExW" :callback w-create-window)
    ("user32.dll" "DefWindowProcW" :callback w-def-window-proc)
    ("user32.dll" "DispatchMessageW" :callback w-dispatch-message)
    ("user32.dll" "EndPaint" :int w-end-paint)
    ("user32.dll" "GetDC" :int w-get-dc)
    ("user32.dll" "GetMenu" :int w-get-menu)
    ("user32.dll" "GetMessageW" :callback w-get-message)
    ("user32.dll" "GetMonitorInfoW" :int w-get-monitor-info)
    ("user32.dll" "GetSystemMetrics" :int w-get-system-metrics)
    ("user32.dll" "IntersectRect" :int w-intersect-rect)
    ("user32.dll" "LoadAcceleratorsW" :int w-load-accelerators)
    ("user32.dll" "LoadBitmapW" :int w-load-bitmap)
    ("user32.dll" "LoadIconW" :int w-load-icon)
    ("user32.dll" "LoadImageW" :int w-load-icon)
    ("user32.dll" "LoadStringW" :int w-load-string)
    ("user32.dll" "MonitorFromRect" :int w-monitor-from-rect)
    ("user32.dll" "MoveWindow" :callback w-move-window)
    ("user32.dll" "PostQuitMessage" :int w-post-quit-message)
    ("user32.dll" "RedrawWindow" :callback w-redraw-window)
    ("user32.dll" "RegisterClassExW" :int w-register-class-ex)
    ("user32.dll" "RegisterClassW" :int w-register-class)
    ("user32.dll" "ReleaseCapture" :int w-release-capture)
    ("user32.dll" "ReleaseDC" :int w-release-dc)
    ("user32.dll" "SetCapture" :int w-set-capture)
    ("user32.dll" "SetTimer" :int w-set-timer)
    ("user32.dll" "ShowWindow" :callback w-show-window)
    ("user32.dll" "TranslateAcceleratorW" :callback w-translate-accelerator)
    ("user32.dll" "TranslateMessage" :int w-translate-message)
    ("user32.dll" "UpdateWindow" :callback w-update-window)
    ("user32.dll" "wsprintfW" :int w-wsprintf)
    ("ucrtbase.dll" "__acrt_iob_func" :int w-acrt-iob-func)
    ("ucrtbase.dll" "__p___argc" :int w-p-argc)
    ("ucrtbase.dll" "__p___wargv" :int w-p-wargv)
    ("ucrtbase.dll" "__stdio_common_vsprintf" :int w-stdio-common-vsprintf)
    ("ucrtbase.dll" "_configure_wide_argv" :int w-zero)
    ("ucrtbase.dll" "_configure_narrow_argv" :int w-zero)
    ("ucrtbase.dll" "_initialize_wide_environment" :int w-zero)
    ("ucrtbase.dll" "_get_initial_wide_environment" :int w-wenviron)
    ("ucrtbase.dll" "_set_app_type" :int w-zero)
    ("ucrtbase.dll" "_strdup" :int w-strdup)
    ("ucrtbase.dll" "_time64" :int w-time)
    ("ucrtbase.dll" "free" :int w-free-call)
    ("ucrtbase.dll" "malloc" :int w-malloc)
    ("ucrtbase.dll" "calloc" :int w-calloc)
    ("ucrtbase.dll" "realloc" :int w-realloc)
    ("ucrtbase.dll" "fwrite" :int w-fwrite)
    ("ucrtbase.dll" "getenv" :int w-getenv)
    ("ucrtbase.dll" "memcmp" :int w-memcmp)
    ("ucrtbase.dll" "memmove" :int w-memmove)
    ("ucrtbase.dll" "memcpy" :int w-memmove)
    ("ucrtbase.dll" "memset" :int w-memset)
    ("ucrtbase.dll" "rand" :int w-rand)
    ("ucrtbase.dll" "srand" :int w-srand)
    ("ucrtbase.dll" "strchr" :int w-strchr)
    ("ucrtbase.dll" "strcmp" :int w-strcmp)
    ("ucrtbase.dll" "strcpy" :int w-strcpy)
    ("ucrtbase.dll" "strcspn" :int w-strcspn)
    ("ucrtbase.dll" "strlen" :int w-strlen))
  "The GUI's functions and the C runtime's ucrtbase names, after win32.lisp's +W-FUNCTIONS+ (D123).
:CALLBACK functions may call the program's window procedures.")

(defun w-process-heap ()
  "Return the program heap base as the process heap handle."
  +w-heap-base+)

(setq *w-functions* (coerce (append +w-functions+ +w-gui-functions+) 'vector))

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
