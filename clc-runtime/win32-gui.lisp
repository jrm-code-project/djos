;;; -*- mode: lisp; -*-
;;;; Win32 GUI programs (D123): USER32 and GDI32 on a canvas, resources, a registry.  This file has the state
;;;; (threads' W-GUIs, classes, windows, DCs, bitmaps, menus), handles, and what one thread asks of another's
;;;; (W-ASK).  The rest follows, in this order:
;;;;   win32-screen         the screen's canvas, windows' geometry, frames, surfaces and stacking
;;;;   win32-painting       the regions to be painted, and what moved, shown or hidden windows uncover
;;;;   win32-focus          attached threads, the foreground, the program with the keyboard, windows of ended programs
;;;;   win32-dcs            drawing on device contexts, and GDI32's functions for them
;;;;   win32-resources      a module's strings, bitmaps, menus and accelerators
;;;;   win32-windows        window classes, window procedures, making, showing and moving windows
;;;;   win32-messages       message queues, input as messages, dispatching
;;;;   win32-registry       ADVAPI32's registry
;;;;   win32-gui-functions  KERNEL32's and the C runtime's functions a GUI program wants, and the function table
;;;;   win32-input          the mouse and keyboards, and the functions that drive programs from Lisp
;;;;
;;;; A Win32 program's windows are drawn on one screen canvas (graphics.lisp), the desktop under them.
;;;; Calls that send messages to a window procedure (CreateWindowExW, DispatchMessageW, ...) are
;;;; :CALLBACK functions: they run on the program's Lisp thread (win32.lisp), which calls ring 3 back
;;;; with %W-CALL-BACK.  GetMessageW waits on the program's own thread.  Input comes from the mouse
;;;; (WIN32-MOUSE), routed to the window under the point (or the one holding the capture), and from the
;;;; keyboards (W-KEYBOARD-HOOK, D198), routed to the program that has the keyboard; WIN32-MOUSE and
;;;; WIN32-KEY make input from Lisp.

(in-package "DJOS-SYSTEM")

;;; Window styles and messages
(defconstant +w-ws-clipchildren+ #x2000000 "WS_CLIPCHILDREN.")
(defconstant +w-ws-clipsiblings+ #x4000000 "WS_CLIPSIBLINGS.")
(defconstant +w-ws-child+ #x40000000 "WS_CHILD.")
(defconstant +w-ws-visible+ #x10000000 "WS_VISIBLE.")
(defconstant +w-ws-disabled+ #x8000000 "WS_DISABLED.")
(defconstant +w-ws-tabstop+ #x10000 "WS_TABSTOP.")
(defconstant +w-ws-group+ #x20000 "WS_GROUP.")
(defconstant +w-wm-initdialog+ #x110 "WM_INITDIALOG.")
(defconstant +w-wm-command+ #x111 "WM_COMMAND.")
(defconstant +w-wm-timer+ #x113 "WM_TIMER.")
(defconstant +w-wm-hscroll+ #x114 "WM_HSCROLL.")
(defconstant +w-wm-vscroll+ #x115 "WM_VSCROLL.")
(defconstant +w-wm-syskeydown+ #x104 "WM_SYSKEYDOWN.")
(defconstant +w-wm-mousemove+ #x200 "WM_MOUSEMOVE.")
(defconstant +w-wm-lbuttondown+ #x201 "WM_LBUTTONDOWN.")
(defconstant +w-wm-lbuttonup+ #x202 "WM_LBUTTONUP.")
(defconstant +w-wm-lbuttondblclk+ #x203 "WM_LBUTTONDBLCLK.")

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
                         (unwind-protect (handler-case (funcall (w-request/function request))
                             (error (condition) (report-failure "what a thread asked of another's window" condition) 0))
                           (decf (w-gui/serving gui)))
                         (w-request/done request) t)
                   (next t)))))))

(defun w-ask (gui function &key (wait? t))
  "Have the thread whose GUI state is GUI, of any program, call FUNCTION on its Lisp thread, where its message loop or any other
wait of its serves it (W-SERVE-REQUESTS), as Windows delivers a message sent to another thread's window (D164);
With WAIT?, its result (0 when that thread or the running program ends first), the running thread serving what
others ask of it meanwhile, so that two threads asking each other at once both go on, and for the running thread's own GUI the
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
                    ((or (w-gui-ended? gui) (and *w* (w-program-ended?))) 0)
                    ((and mine (w-serve-requests mine)) (next))
                    (t (w-unlocked (lambda () (sleep 1/100))) (next)))))))))

(defun w-program-ended? ()
  "Whether the running program has ended or its thread is to end (Ctrl-C): every message loop stops then."
  (or (process-ended? *w-process*)
      (and (/= *w-block* 0) (/= (%mem-ref32 (+ *w-block* #.(djos-constants:thread-offset :kill))) 0))))

(defun w-pump-idle (gui)
  "A message loop of GUI's thread has no message: serve what other programs ask (D164), or else rest a moment."
  (unless (w-serve-requests gui) (w-unlocked (lambda () (sleep 1/100)))))

(defun w-send-across (window message wparam lparam)
  "W-SEND MESSAGE to WINDOW, of this program or another's (D164: on that program's Lisp thread, W-ASK); its result."
  (w-ask (w-window/gui window) (lambda () (w-send window message wparam lparam t))))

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

(defun w-s16 (value)
  "Sign-extend the low 16 bits of VALUE to a Lisp integer."
  (let ((v (ldb (byte 16 0) value))) (if (logbitp 15 v) (- v #x10000) v)))

(defun w-get-rect (address)
  "Read the RECT at ADDRESS as a list of signed left, top, right and bottom coordinates."
  (let ((b (w-read address 16)))
    (list (int32 (little-endian-u32 b 0)) (int32 (little-endian-u32 b 4)) (int32 (little-endian-u32 b 8)) (int32 (little-endian-u32 b 12)))))

(defun w-put-rect (address rect)
  "Write RECT's four coordinates as consecutive 32-bit fields at ADDRESS in program memory."
  (let ((b (make-array 16 :element-type '(unsigned-byte 8))))
    (for-each-from 0 4 rect (lambda (i v) (put-u32 b i (ldb (byte 32 0) v))))
    (w-write address b)))
