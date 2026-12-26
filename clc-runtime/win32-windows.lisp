;;; -*- mode: lisp; -*-
;;;; USER32's window classes and windows (D123; split from win32-gui.lisp): registering classes, calling window
;;;; procedures with wide or narrow text, making, showing, moving and destroying windows, DefWindowProc, metrics,
;;;; monitors, the capture and timers.

(in-package "DJOS-SYSTEM")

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
