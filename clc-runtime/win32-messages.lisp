;;; -*- mode: lisp; -*-
;;;; USER32's message queues (D123; split from win32-gui.lisp): input events as messages, the next message, GetMessage,
;;;; TranslateMessage, DispatchMessage and TranslateAccelerator.

(in-package "DJOS-SYSTEM")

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
                    ((and (= message +w-wm-lbuttonup+) (w-has-caption? (w-window/style window)) (null (w-window/parent window))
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
                      (cons (cond ((not (eq (first event) :mouse)) 1) ((= (fourth event) +w-wm-mousemove+) 2) (t 4)) event))
                    (w-gui/input gui))
            ;; QS_POSTMESSAGE and QS_ALLPOSTMESSAGE; input PeekMessage left here is still input too
            (mapcar (lambda (m)
                      (let ((message (second m)))
                        (cons (logior #x108 (cond ((<= #x100 message #x109) 1) ((= message +w-wm-mousemove+) 2)
                                                  ((<= #x201 message #x20E) 4) ((= message +w-wm-timer+) #x10) (t 0)))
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
    (put-u32 b 32 (w-get-tick-count))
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
        (lambda () (push (list :char (cdr typed) handle (= message +w-wm-syskeydown+)) (w-gui/input gui)))))))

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
    (if (and (= message +w-wm-timer+) (/= lparam 0))
        (%w-call-back lparam hwnd message wparam (w-get-tick-count))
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
