;;; -*- mode: lisp; -*-
;;;; comctl32's tooltips (tooltips_class32) and SysLink controls for Win32 programs (D159, D161;
;;;; win32-common.lisp has their state, W-TIPS, W-TOOL and W-LINK).  A tooltip is a popup of its owner
;;;; window: tools are rectangles or controls and windows (TTF_IDISHWND), their text given or asked for
;;;; (TTN_GETDISPINFO); mouse moves in the owner and its child windows reach it as messages posted to it
;;;; (W-TOOLTIPS-SEE), and it draws its tip over the screen until the mouse leaves the tool or is pressed.  D160
;;;; added delays, lines, titles and balloons, D161 links (TTF_PARSELINKS) and SysLink controls (:LINK).

(in-package "DJOS-SYSTEM")

;;; ---- tooltips (tooltips_class32)

(declaim (inline w-tips-of))
(defun w-tips-of (control)
  "CONTROL's W-TIPS."
  (w-control/extra control))

(defun w-tool-screen-rect (tool)
  "TOOL's rectangle on the screen: its window's or control's with TTF_IDISHWND, else its rectangle in its window's
client area; NIL when that window is gone."
  (if (logtest (w-tool/flags tool) 1)
      (let ((control (w-control-of (w-tool/id tool))) (window (lookup-w-window (w-tool/id tool))))
        (cond (control (and (w-control-shown? control)
                            (multiple-value-bind (x y width height) (w-control-rect control)
                              (destructuring-bind (x1 y1 x2 y2) (w-client-rect (w-dialog/window (w-control/dialog control)))
                                (declare (ignore x2 y2))
                                (list (+ x1 x) (+ y1 y) (+ x1 x width) (+ y1 y height))))))
              ((and window (w-shown? window)) (w-window-rect window))
              (t nil)))
      (let ((origin (w-client-origin (w-tool/window tool))))
        (and origin (let ((r (w-tool/rect tool)))
                      (list (+ (first origin) (first r)) (+ (second origin) (second r))
                            (+ (first origin) (third r)) (+ (second origin) (fourth r))))))))

(defun w-tool-at (control x y)
  "CONTROL's tool under the screen point X, Y that tracks the mouse by itself (TTF_SUBCLASS), or NIL."
  (find-if (lambda (tool)
             (and (logtest (w-tool/flags tool) #x10) (not (logtest (w-tool/flags tool) #x20))
                  (let ((r (w-tool-screen-rect tool)))
                    (and r (<= (first r) x) (< x (third r)) (<= (second r) y) (< y (fourth r))))))
           (w-tips/tools (w-tips-of control))))

(defun w-tooltips-see (window message x y)
  "Mouse MESSAGE at X, Y of WINDOW's client area, under the GUI's lock (W-MESSAGE-FOR-INPUT): the tooltip controls of
WINDOW and of the windows it is inside get it as a message posted to them, the point on the screen."
  (when (or (= message +w-wm-mousemove+) (member message '(#x201 #x204 #x207)))
    (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
      (declare (ignore x2 y2))
      (let ((point (logior (ldb (byte 16 0) (+ x1 x)) (ash (ldb (byte 16 0) (+ y1 y)) 16)))
            (gui (w-window/gui window)))
        (dolist (w (cons window (w-ancestors window)))
          (let ((host (w-dialog-of (w-window/handle w))))
            (when host
              (dolist (c (w-dialog/controls host))
                (when (and (eq (w-control/kind c) :tooltip) (w-tips/active (w-tips-of c)))
                  ;; WM_MOUSEMOVE, the mouse message in WPARAM
                  (setf (w-gui/posted gui) (append (w-gui/posted gui) (list (list (w-control/handle c) #x200 message point)))))))))))))

(defun w-tip-text (control tool)
  "TOOL's text: its own, or asked of its window by TTN_GETDISPINFO."
  (if (eq (w-tool/text tool) :callback)
      (let* ((wide? (w-control/wide control)) (target (w-target-of (w-tool/window tool))) (text ""))
        (when target
          (w-control-notify control (if wide? -530 -520) 216
                    (lambda (block)
                      (w-put-u32 (+ block (if wide? 200 120)) (w-tool/flags tool))
                      (w-put-u64 (+ block (if wide? 208 128)) (w-tool/param tool)))
                    target (w-tool/id tool)
                    ;; lpszText, a string's address, else szText
                    (lambda (block)
                      (let ((pointer (w-u64 (+ block 24))))
                        (setq text (if (>= pointer #x10000) (w-text-at pointer wide?) (w-text-at (+ block 32) wide?)))))))
        text)
      (w-tool/text tool)))

(defun w-tip-show (control tool x y)
  "Show TOOL's tip of CONTROL at the screen point X, Y (below the mouse, or a tracking tip's place): its text, then
TTN_SHOW to its window, then the box drawn over the screen: its title and icon, its lines (wrapped to
TTM_SETMAXTIPWIDTH's width, D160), a balloon under TTS_BALLOON; it goes after the autopop delay unless it tracks."
  (let ((tips (w-tips-of control)))
    (w-tip-hide control nil)
    (let ((text (w-tip-text control tool)) (target (w-target-of (w-tool/window tool))))
      ;; TTF_PARSELINKS: the text without its <a> tags, the links kept (D161)
      (setf (w-tips/links tips) '())
      (when (logtest (w-tool/flags tool) #x1000)
        (multiple-value-bind (plain links) (w-parse-links text)
          (setq text plain)
          (setf (w-tips/links tips) links)))
      (unless (string= text "")
        (when target (w-control-notify control -521 24 nil target (w-tool/id tool)))     ; TTN_SHOW
        (let* ((canvas (w-screen)) (lines (w-tip-lines text (w-tips/max-width tips)))
               (title (w-tips/title tips)) (title? (plusp (length title))) (icon? (and title? (/= (w-tips/icon tips) 0)))
               (balloon? (w-style? control +w-tts-balloon+))
               (pad (if balloon? 8 4))
               (width (+ (* 2 pad) (max (* 8 (fold-left #'max 0 (mapcar #'length lines)))
                                        (if title? (+ (* 8 (length title)) 1 (if icon? 20 0)) 0))))
               (height (+ 4 (* 16 (length lines)) (if title? 20 0) (if balloon? 18 0)))
               (left (max 0 (min x (- (canvas/width canvas) width)))) (top (max 0 (min y (- (canvas/height canvas) height)))))
          (setf (w-tips/shown tips) tool (w-tips/text tips) text (w-tips/lines tips) lines
                (w-tips/rect tips) (list left top (+ left width) (+ top height)))
          ;; a tip with links stays while the mouse is over it (D161)
          (unless (logtest (w-tool/flags tool) #x1020) (w-control-set-timer control 2 (max 10 (w-tips/autopop tips))))
          (w-tip-paint control))))))

(defun w-tip-rects ()
  "The screen rectangles of the tips that show, *W-OVERLAYS*: the windows' surfaces do not show there."
  (let ((rects '()))
    (maphash (lambda (handle control)
               (declare (ignore handle))
               (when (eq (w-control/kind control) :tooltip)
                 (let ((rect (w-tips/rect (w-tips-of control))))
                   (when rect (push rect rects)))))
             *w-controls*)
    (reverse rects)))

(setq *w-overlays* #'w-tip-rects)

(defun w-tip-hide (control tell?)
  "Take CONTROL's tip away, if one shows: TTN_POP to its window when TELL?, and what was under it painted again."
  (let* ((tips (w-tips-of control)) (tool (w-tips/shown tips)) (rect (w-tips/rect tips)))
    (when tool
      (setf (w-tips/shown tips) nil (w-tips/text tips) "" (w-tips/rect tips) nil (w-tips/lines tips) '())
      (w-control-kill-timer control 2)
      (let ((target (w-target-of (w-tool/window tool))))
        (when (and tell? target) (w-control-notify control -522 24 nil target (w-tool/id tool))))   ; TTN_POP
      (when rect (w-compose rect)))))

(defun w-tips-mouse (control message x y)
  "The mouse MESSAGE at the screen point X, Y for the tooltip CONTROL: over a tool the mouse waits the initial delay
(the reshow delay from another tool's tip) before the tool's tip shows (D160); it goes when the mouse leaves the
tool or a button goes down.  A tracking tip stays."
  (let* ((tips (w-tips-of control)) (shown (w-tips/shown tips))
         (tool (and (= message +w-wm-mousemove+) (w-tool-at control x y))))
    (cond ((and shown (logtest (w-tool/flags shown) #x20)) nil)
          ;; over a tip with links (D161): a click on one is TTN_LINKCLICK to the tool's window
          ((and shown (logtest (w-tool/flags shown) #x1000) (w-inside? (w-tips/rect tips) x y))
           (when (and (= message +w-wm-lbuttondown+) (w-tip-link-at control x y))
             (let ((target (w-target-of (w-tool/window shown))))
               (when target (w-control-notify control -523 24 nil target (w-tool/id shown))))  ; TTN_LINKCLICK
             (w-tip-hide control t)))
          ((null tool) (w-tips-cancel control) (when shown (w-tip-hide control t)))
          ((eq tool shown) nil)
          ((eq tool (first (w-tips/pending tips))) (setf (w-tips/pending tips) (list tool x (+ y 20))))
          (t (when shown (w-tip-hide control t))
             (setf (w-tips/pending tips) (list tool x (+ y 20)))
             (w-control-set-timer control 1 (max 10 (if shown (w-tips/reshow tips) (w-tips/initial tips))))))))

(defun w-read-toolinfo (address wide?)
  "The tool the TOOLINFO at ADDRESS describes."
  (let* ((b (w-read address 64)) (text (u64 b 48)))
    (make-w-tool (u64 b 8) (u64 b 16) (little-endian-u32 b 4)
                 (list (int32 (little-endian-u32 b 24)) (int32 (little-endian-u32 b 28))
                       (int32 (little-endian-u32 b 32)) (int32 (little-endian-u32 b 36)))
                 (cond ((= text #xFFFFFFFFFFFFFFFF) :callback)
                       ((< text #x10000) "")
                       (t (w-text-at text wide?)))
                 (u64 b 56))))

(defun w-find-tool (control address)
  "CONTROL's tool the TOOLINFO at ADDRESS names (its window and ID), or NIL."
  (let ((b (w-read address 24)))
    (find-if (lambda (tool) (and (= (w-tool/window tool) (u64 b 8)) (= (w-tool/id tool) (u64 b 16))))
             (w-tips/tools (w-tips-of control)))))

(defun w-put-toolinfo (address tool wide?)
  "Write TOOL into the TOOLINFO at ADDRESS: flags, window, ID, rectangle, lParam and, into its buffer, the text."
  (w-put-u32 (+ address 4) (w-tool/flags tool))
  (w-put-u64 (+ address 8) (w-tool/window tool))
  (w-put-u64 (+ address 16) (w-tool/id tool))
  (w-put-rect (+ address 24) (w-tool/rect tool))
  (w-put-u64 (+ address 56) (w-tool/param tool))
  (let ((buffer (w-u64 (+ address 48))))
    (when (and (>= buffer #x10000) (/= buffer #xFFFFFFFFFFFFFFFF) (stringp (w-tool/text tool)))
      (w-control-text-out (w-tool/text tool) buffer 80 wide?))))

(defun w-tips-message (control message wparam lparam)
  "MESSAGE sent to the tooltip CONTROL (TTM_*, the mouse messages posted to it, its timers): its result, or NIL."
  (let* ((tips (w-tips-of control))
         (wide? (member message '(#x432 #x433 #x434 #x435 #x436 #x438 #x439 #x43A #x43B #x421))))
    (flet ((point () (values (w-s16 lparam) (w-s16 (ash lparam -16)))))
      (case message
        (#x200 (multiple-value-bind (x y) (point) (w-tips-mouse control (if (zerop wparam) #x200 wparam) x y)) 0) ; posted by W-TOOLTIPS-SEE
        (#x113 (w-tips-timer control wparam) 0)                                        ; WM_TIMER: the delays
        (#x401 (setf (w-tips/active tips) (/= wparam 0))                               ; ACTIVATE
               (unless (w-tips/active tips) (w-tips-cancel control) (w-tip-hide control t)) 0)
        (#x403 (let ((ms (w-s16 lparam)))                                              ; SETDELAYTIME
                 (case wparam
                   (0 (if (< ms 0)
                          (setf (w-tips/initial tips) 500 (w-tips/autopop tips) 5000 (w-tips/reshow tips) 100)
                          (setf (w-tips/initial tips) ms (w-tips/autopop tips) (* 10 ms) (w-tips/reshow tips) (floor ms 5))))
                   (1 (setf (w-tips/reshow tips) (if (< ms 0) 100 ms)))
                   (2 (setf (w-tips/autopop tips) (if (< ms 0) 5000 ms)))
                   (3 (setf (w-tips/initial tips) (if (< ms 0) 500 ms)))))
               0)
        (#x415 (case wparam (1 (w-tips/reshow tips)) (2 (w-tips/autopop tips)) (t (w-tips/initial tips)))) ; GETDELAYTIME
        (#x418 (prog1 (ldb (byte 32 0) (w-tips/max-width tips))                        ; SETMAXTIPWIDTH
                 (setf (w-tips/max-width tips) (int32 (ldb (byte 32 0) lparam)))))
        (#x419 (ldb (byte 32 0) (w-tips/max-width tips)))                              ; GETMAXTIPWIDTH
        ((#x420 #x421) (setf (w-tips/icon tips) wparam                                 ; SETTITLE
                             (w-tips/title tips) (w-text-at lparam wide?))
                       1)
        (#x423 (let ((b (w-read lparam 24)))                                           ; GETTITLE
                 (w-put-u32 (+ lparam 4) (ldb (byte 32 0) (w-tips/icon tips)))
                 (w-control-text-out (w-tips/title tips) (u64 b 16) (little-endian-u32 b 8) t)
                 0))
        ((#x413 #x414 #x41A) 0)                                                        ; colors, margins
        ((#x404 #x432)                                                                 ; ADDTOOL
         (let ((tool (w-read-toolinfo lparam wide?)))
           (setf (w-tips/tools tips)
                 (append (remove-if (lambda (old) (and (= (w-tool/window old) (w-tool/window tool)) (= (w-tool/id old) (w-tool/id tool))))
                                    (w-tips/tools tips))
                         (list tool)))
           1))
        ((#x405 #x433)                                                                 ; DELTOOL
         (let ((tool (w-find-tool control lparam)))
           (when tool
             (when (eq tool (w-tips/shown tips)) (w-tip-hide control t))
             (when (eq tool (first (w-tips/pending tips))) (w-tips-cancel control))
             (setf (w-tips/tools tips) (remove tool (w-tips/tools tips))))
           0))
        ((#x406 #x434) (let ((tool (w-find-tool control lparam)))                      ; NEWTOOLRECT
                         (when tool (setf (w-tool/rect tool) (w-get-rect (+ lparam 24)))) 0))
        (#x407 (let ((b (w-read lparam 32)))                                           ; RELAYEVENT
                 (let ((origin (w-client-origin (u64 b 0))) (m (little-endian-u32 b 8)) (l (u64 b 24)))
                   (when (and origin (member m '(#x200 #x201 #x204 #x207)))
                     (w-tips-mouse control m (+ (first origin) (w-s16 l)) (+ (second origin) (w-s16 (ash l -16))))))
                 0))
        ((#x408 #x435) (let ((tool (w-find-tool control lparam)))                      ; GETTOOLINFO
                         (if tool (progn (w-put-toolinfo lparam tool wide?) 1) 0)))
        ((#x409 #x436) (let ((tool (w-find-tool control lparam)) (new (w-read-toolinfo lparam wide?))) ; SETTOOLINFO
                         (when tool
                           (setf (w-tool/flags tool) (w-tool/flags new) (w-tool/rect tool) (w-tool/rect new)
                                 (w-tool/text tool) (w-tool/text new) (w-tool/param tool) (w-tool/param new)))
                         0))
        ((#x40B #x438) (let ((tool (w-find-tool control lparam)))                      ; GETTEXT
                         (when tool
                           (w-control-text-out (w-tip-text control tool) (w-u64 (+ lparam 48)) (if (plusp wparam) wparam 80) wide?))
                         0))
        ((#x40C #x439) (let ((tool (w-find-tool control lparam)))                      ; UPDATETIPTEXT
                         (when tool
                           (setf (w-tool/text tool) (w-tool/text (w-read-toolinfo lparam wide?)))
                           (when (eq tool (w-tips/shown tips))
                             (destructuring-bind (x1 y1 x2 y2) (w-tips/rect tips)
                               (declare (ignore x2 y2))
                               (w-tip-show control tool x1 y1))))
                         0))
        (#x40D (length (w-tips/tools tips)))                                           ; GETTOOLCOUNT
        ((#x40E #x43A) (let ((tool (nth wparam (w-tips/tools tips))))                  ; ENUMTOOLS
                         (if tool (progn (w-put-toolinfo lparam tool wide?) 1) 0)))
        ((#x40F #x43B) (let ((tool (w-tips/shown tips)))                               ; GETCURRENTTOOL
                         (cond ((null tool) 0)
                               ((= lparam 0) 1)
                               (t (w-put-toolinfo lparam tool wide?) 1))))
        (#x411 (let ((tool (w-find-tool control lparam)))                              ; TRACKACTIVATE
                 (cond ((and (/= wparam 0) tool)
                        (w-tip-show control tool (car (w-tips/track tips)) (cdr (w-tips/track tips))))
                       ((= wparam 0) (w-tip-hide control t)))
                 0))
        (#x412 (multiple-value-bind (x y) (point)                                      ; TRACKPOSITION
                 (setf (w-tips/track tips) (cons x y))
                 (let ((tool (w-tips/shown tips)))
                   (when (and tool (logtest (w-tool/flags tool) #x20)) (w-tip-show control tool x y))))
               0)
        (#x41C (w-tips-cancel control) (w-tip-hide control t) 0)                       ; POP
        (#x41D 0)                                                                      ; UPDATE
        (#x422 (let ((tool (or (first (w-tips/pending tips)) (first (w-tips/tools tips)))) ; POPUP: at once
                     (point (w-gui/point (main-w-gui))))
                 (w-tips-cancel control)
                 (when tool (w-tip-show control tool (car point) (+ (cdr point) 20)))
                 0))
        (t nil)))))

(defun w-paint-lvitem (control canvas x y k ink field focus? dc notify)
  "Draw item K of the list view CONTROL, whose corner is X, Y of CANVAS: the program draws it all under
LVS_OWNERDRAWFIXED (WM_DRAWITEM), may change its colors or draw it itself when NOTIFY, the answer to CDDS_PREPAINT,
asked for NM_CUSTOMDRAW's item stages; else its state image, image, text and subitems' texts, as its view shows
them."
  (let* ((view (w-listview-of control)) (item (w-listview-item control k)) (state (w-lvitem/state item))
         (rect (w-listview-item-rect control k)) (kind (w-listview-view control))
         (selected (w-selection-colors control focus?))
         (selected? (and selected (logtest state 2)))
         (item-state (logior (if (logtest state 2) 1 0) (if (and focus? (logtest state 1)) #x10 0)))
         (colors (cons (w-pixel-colorref ink) (w-pixel-colorref field))))
    (multiple-value-bind (answer text-color back-color)
        (if (and dc (logtest notify #x20))                                            ; CDRF_NOTIFYITEMDRAW
            (w-custom-draw control #x10001 dc rect k item-state (w-lvitem/param item) colors)
            (values 0 (car colors) (cdr colors)))
      (cond ((and dc (eq kind :report) (w-style? control +w-lvs-ownerdrawfixed+))
             (w-draw-item control 102 k item-state (list 0 (second rect) (w-control/width control) (fourth rect))
                          (w-lvitem/param item)))
            ((logtest answer 4) nil)
            (t
             (multiple-value-bind (text image) (w-lvitem-shown control k item 0)
               (let* ((ink (if (and (/= text-color (car colors)) (/= text-color #xFF000000)) (w-colorref-pixel text-color) ink))
                      (paper (if (and (/= back-color (cdr colors)) (/= back-color #xFF000000)) (w-colorref-pixel back-color) field))
                      (fore (if selected? (car selected) ink)) (back (if selected? (cdr selected) paper))
                      (full-row? (and (eq kind :report) (logtest (w-listview/extended view) #x20)))
                      (subitems (and (eq kind :report)
                                     (multiple-value-bind (lefts columns) (w-listview-columns-x control)
                                       (mapcar (lambda (left column subitem) (list left column (w-lvitem-shown control k item subitem)))
                                               (rest lefts) (rest columns) (map-range 1 (length lefts) #'identity))))))
                 (destructuring-bind (x1 y1 x2 y2) rect
                   (multiple-value-bind (state-x state-y image-x image-y text-x text-y text-limit) (w-listview-parts control k)
                     (let* ((shown (subseq text 0 (min (length text) (max 0 (floor (- text-limit text-x) 8)))))
                            (text-width (* 8 (length shown)))
                            (list-handle (aref (w-listview/images view) (if (eq kind :icon) 0 1))))
                       (w-each-piece
                        (lambda ()
                          (when (/= paper field) (fill-rectangle canvas (+ x x1) (+ y y1) (- x2 x1) (- y2 y1) paper))
                          (when selected?
                            (if full-row?
                                (fill-rectangle canvas (+ x x1) (+ y y1) (- x2 x1) (- y2 y1) (cdr selected))
                                (fill-rectangle canvas (+ x text-x -2) (+ y text-y) (+ text-width 4) +w-row+ (cdr selected))))
                          (when state-x (w-paint-state-image control canvas (+ x state-x) (+ y state-y) state))
                          (when (and image-x (>= image 0) (/= list-handle 0))
                            (w-image-list-paint canvas list-handle image (+ x image-x) (+ y image-y)
                                                :style (if (and selected? focus?) 5 1)))
                          (w-draw-label canvas (+ x text-x) (+ y text-y) (+ x text-limit) shown nil fore back)
                          (dolist (s subitems)
                            (destructuring-bind (left column subtext) s
                              (let ((on? (and selected? full-row?)))
                                (w-draw-label canvas (+ x left 2) (+ y y1) (min (+ x x2) (+ x left (second column) -2))
                                              subtext nil (if on? (car selected) ink) (if on? (cdr selected) paper)))))
                          (when (and focus? (logtest state 1))
                            (if full-row?
                                (w-draw-box canvas (+ x x1) (+ y y1) (- x2 x1) (- y2 y1) (w-color 128 128 128))
                                (w-draw-box canvas (+ x text-x -2) (+ y text-y) (+ text-width 4) +w-row+ (w-color 128 128 128)))))))))))))
      (when (and dc (logtest answer #x10))                                            ; CDRF_NOTIFYPOSTPAINT
        (w-custom-draw control #x10002 dc rect k item-state (w-lvitem/param item) colors)))))

(defun w-tvitem-label (item)
  "ITEM's text as last known: a callback's last answer, else \"\"."
  (let ((text (w-tvitem/text item))) (if (stringp text) text (or (w-tvitem/shown item) ""))))

(defun w-paint-tvitem (control canvas x y item row ink field focus? dc notify)
  "Draw ITEM of the tree view CONTROL in ROW from the top in sight, the control's corner X, Y of CANVAS: its lines,
button, state image, image and text; NM_CUSTOMDRAW's item stages when NOTIFY asks for them."
  (let* ((tree (w-tree-of control)) (ry (+ y 2 (* row +w-row+))) (level (w-tree-level control item))
         (selected (w-selection-colors control focus?))
         (drop (w-tree/drop tree))
         ;; the drop target is highlighted as the selection is, which meanwhile is not (D161)
         (on? (if drop (eq item drop) (and selected (eq item (w-tree/selection tree)))))
         (selected (if drop (cons (w-color 255 255 255) (w-color 0 0 128)) selected))
         (gray (w-color 128 128 128)) (black (w-color 0 0 0)) (white (w-color 255 255 255))
         (item-state (logior (if (eq item (w-tree/selection tree)) 1 0) (if (and focus? (eq item (w-tree/selection tree))) #x10 0)))
         (rect (list 0 (- ry y) (w-control/width control) (+ (- ry y) +w-row+)))
         (colors (cons (w-pixel-colorref ink) (w-pixel-colorref field))))
    (multiple-value-bind (answer text-color back-color)
        (if (and dc (logtest notify #x20))
            (w-custom-draw control #x10001 dc rect (w-tvitem/handle item) item-state (w-tvitem/param item) colors
                           (w-tvitem-depth item))
            (values 0 (car colors) (cdr colors)))
      (unless (logtest answer 4)
        (multiple-value-bind (text image) (w-tvitem-shown control item (eq item (w-tree/selection tree)))
          (multiple-value-bind (state-x image-x text-x) (w-tree-parts control item)
            (let* ((ink (if (and (/= text-color (car colors)) (/= text-color #xFF000000)) (w-colorref-pixel text-color) ink))
                   (paper (if (and (/= back-color (cdr colors)) (/= back-color #xFF000000)) (w-colorref-pixel back-color) field))
                   (list-handle (aref (w-tree/images tree) 0)))
              (w-each-piece
               (lambda ()
                 (when (and (w-style? control +w-tvs-haslines+) (plusp level))
                   (w-tree-lines canvas x ry control item level gray))
                 (when (and (w-style? control +w-tvs-hasbuttons+) (w-tvitem-button? item) (plusp level))
                   (let ((bx (+ x 2 (* 16 (1- level)) 3)) (by (+ ry 3)))
                     (fill-rectangle canvas bx by 9 9 white)
                     (w-draw-box canvas bx by 9 9 gray)
                     (fill-rectangle canvas (+ bx 2) (+ by 4) 5 1 black)
                     (unless (w-tvitem-expanded? item) (fill-rectangle canvas (+ bx 4) (+ by 2) 1 5 black))))
                 (when state-x (w-paint-state-image control canvas (+ x state-x) ry (w-tvitem/state item)))
                 (when (and image-x (>= image 0) (/= list-handle 0))
                   (w-image-list-paint canvas list-handle image (+ x image-x) ry :style (if (and on? focus?) 5 1)))
                 (let ((fore (if on? (car selected) ink)) (back (if on? (cdr selected) paper)))
                   (when (or on? (/= paper field))
                     (fill-rectangle canvas (+ x text-x -2) ry (+ 4 (* 8 (length text))) +w-row+ back))
                   (w-draw-label canvas (+ x text-x) ry (+ x (w-control/width control) -2) text nil fore back))))))))
      (when (and dc (logtest answer #x10))
        (w-custom-draw control #x10002 dc rect (w-tvitem/handle item) item-state (w-tvitem/param item) colors
                       (w-tvitem-depth item))))))

;;; ---- D160: tooltips' delays, lines, titles and balloons
(defun w-tips-cancel (control)
  "Forget the tool waiting for its tip."
  (setf (w-tips/pending (w-tips-of control)) nil)
  (w-control-kill-timer control 1))

(defun w-tips-timer (control id)
  "CONTROL's timer ID fired: 1, the initial (or reshow) delay is over and the waiting tool's tip shows; 2, the tip
showing has been up its autopop delay and goes."
  (let ((tips (w-tips-of control)))
    (case id
      (1 (let ((pending (w-tips/pending tips)))
           (w-tips-cancel control)
           (when (and pending (w-tips/active tips) (member (first pending) (w-tips/tools tips)))
             (apply #'w-tip-show control pending))))
      (2 (w-control-kill-timer control 2)
         (let ((shown (w-tips/shown tips)))
           (when (and shown (not (logtest (w-tool/flags shown) #x20))) (w-tip-hide control t)))))))

(defun w-tip-lines (text max-width)
  "TEXT's lines in a tip: one line, line breaks left out, when MAX-WIDTH is negative; else broken at its line
breaks and between words to MAX-WIDTH pixels (8 a character)."
  (let ((text (remove #\Return text)))
    (if (< max-width 0)
        (list (substitute #\Space #\Newline text))
        (let ((columns (max 1 (floor (- max-width 8) 8))))
          (mapcan (lambda (paragraph)
                    (let ((lines '()) (line ""))
                      (dolist (word (split-sequence-of #\Space paragraph))
                        (let ((candidate (if (string= line "") word (concatenate 'string line " " word))))
                          (if (and (> (length candidate) columns) (string/= line ""))
                              (progn (push line lines) (setq line word))
                              (setq line candidate))))
                      (reverse (cons line lines))))
                  (split-sequence-of #\Newline text))))))

(defun w-tip-icon (icon)
  "The 16 by 16 W-ICON of a tip's title icon ICON: TTI_INFO 1, TTI_WARNING 2, TTI_ERROR 3, or an icon's handle;
NIL for none."
  (case icon
    (0 nil)
    (1 (w-stock-icon 32516 16)) (2 (w-stock-icon 32515 16)) (3 (w-stock-icon 32513 16))
    (t (let ((object (w-object icon))) (and (w-icon? object) (w-icon-sized object 16 16))))))

(defun w-tip-paint (control)
  "Draw the tip of the tooltip CONTROL that shows: a box, a balloon under TTS_BALLOON (rounded, its stem up to the
point it is for), its title in bold with its icon, its lines."
  (let* ((tips (w-tips-of control)) (canvas (w-screen))
         (paper (w-color 255 255 225)) (black (w-color 0 0 0))
         (balloon? (w-style? control +w-tts-balloon+)) (title (w-tips/title tips)) (pad (if balloon? 8 4)))
    (destructuring-bind (left top right bottom) (w-tips/rect tips)
      (let ((body-top (if balloon? (+ top 10) top)) (width (- right left)))
        (if balloon?
            (progn
              ;; the stem, from the top edge up to the point
              (dotimes (k 10)
                (fill-rectangle canvas (+ left 16) (- body-top k 1) (max 1 (- 10 k)) 1 paper)
                (fill-rectangle canvas (+ left 16) (- body-top k 1) 1 1 black)
                (fill-rectangle canvas (+ left 16 (max 1 (- 10 k)) -1) (- body-top k 1) 1 1 black))
              ;; the body, its corners cut
              (fill-rectangle canvas (+ left 3) body-top (- width 6) 1 black)
              (fill-rectangle canvas (+ left 3) (1- bottom) (- width 6) 1 black)
              (fill-rectangle canvas left (+ body-top 3) 1 (- bottom body-top 6) black)
              (fill-rectangle canvas (1- right) (+ body-top 3) 1 (- bottom body-top 6) black)
              (fill-rectangle canvas (+ left 1) (+ body-top 1) (- width 2) (- bottom body-top 2) paper)
              (dolist (corner (list (list (+ left 1) (+ body-top 1)) (list (- right 3) (+ body-top 1))
                                    (list (+ left 1) (- bottom 3)) (list (- right 3) (- bottom 3))))
                (destructuring-bind (cx cy) corner
                  (fill-rectangle canvas cx cy 2 2 black)))
              (fill-rectangle canvas (+ left 17) body-top 8 1 paper))
            (progn
              (fill-rectangle canvas left top width (- bottom top) paper)
              (w-draw-box canvas left top width (- bottom top) black)))
        (let ((y (+ body-top 2)))
          (when (plusp (length title))
            (let ((icon (w-tip-icon (w-tips/icon tips))) (x (+ left pad)))
              (when icon
                (blend-image canvas x (+ y 1) 16 16 (w-octet-vector (w-icon/pixels icon)) (w-octet-vector (w-icon/alpha icon)))
                (incf x 20))
              (draw-window-string canvas x (+ y 1) title :foreground black :background paper)
              (draw-window-string canvas (1+ x) (+ y 1) title :foreground black :background paper)
              (incf y 20)))
          (dolist (line (w-tips/lines tips))
            (draw-window-string canvas (+ left pad) y line :foreground black :background paper)
            (incf y 16))
          ;; links blue and underlined (D161)
          (dolist (place (w-tip-link-places control))
            (destructuring-bind (lx ly text) place
              (draw-window-string canvas lx ly text :foreground (w-color 0 102 204) :background paper)
              (fill-rectangle canvas lx (+ ly 14) (* 8 (length text)) 1 (w-color 0 102 204)))))))))

(defun w-inside? (rect x y)
  "Whether X, Y is inside RECT, (x1 y1 x2 y2) or NIL."
  (and rect (<= (first rect) x) (< x (third rect)) (<= (second rect) y) (< y (fourth rect))))

(defun w-tip-link-places (control)
  "Where the links of the tip of CONTROL that shows are on the screen: (x y text) each, a link found on the first
line holding its text (D161)."
  (let* ((tips (w-tips-of control)) (rect (w-tips/rect tips)) (text (w-tips/text tips))
         (pad (if (w-style? control +w-tts-balloon+) 8 4))
         (top (+ (second rect) (if (w-style? control +w-tts-balloon+) 10 0) 2 (if (plusp (length (w-tips/title tips))) 20 0))))
    (when rect
      (remove nil
              (mapcar (lambda (link)
                        (let ((label (subseq text (first link) (second link))))
                          (let next ((lines (w-tips/lines tips)) (row 0))
                            (if (endp lines)
                                nil
                                (let ((at (search label (first lines))))
                                  (if at
                                      (list (+ (first rect) pad (* 8 at)) (+ top (* 16 row)) label)
                                      (next (rest lines) (1+ row))))))))
                      (w-tips/links tips))))))

(defun w-tip-link-at (control x y)
  "Whether the screen point X, Y is on a link of CONTROL's tip."
  (some (lambda (place)
          (destructuring-bind (lx ly text) place
            (and (<= lx x) (< x (+ lx (* 8 (length text)))) (<= ly y) (< y (+ ly 16)))))
        (w-tip-link-places control)))

(defun w-tip-covers? (x y)
  "Whether a tip with links that shows covers the screen point X, Y: the mouse there is the tip's (D161)."
  (let ((covered nil))
    (maphash (lambda (handle control)
               (declare (ignore handle))
               (when (eq (w-control/kind control) :tooltip)
                 (let* ((tips (w-tips-of control)) (shown (w-tips/shown tips)))
                   (when (and shown (logtest (w-tool/flags shown) #x1000) (w-inside? (w-tips/rect tips) x y))
                     (setq covered t)))))
             *w-controls*)
    covered))

;;; ---- SysLink controls (D161)

(defun w-link-of (control)
  "CONTROL's W-LINK."
  (w-control/extra control))

(defun w-link-index-at (control px)
  "The index of the link of CONTROL at PX in its pixels (one line of 8-pixel characters from 2), or NIL."
  (let ((column (floor (- px 2) 8)))
    (position-if (lambda (link) (and (<= (first link) column) (< column (second link)))) (w-link/links (w-link-of control)))))

(defun w-paint-link (control canvas x y width height ink face)
  "Draw the SysLink CONTROL at X, Y of CANVAS: its text in INK on FACE, its links blue and underlined, the focused
one boxed while it has the focus."
  (let* ((link (w-link-of control)) (text (w-link/text link)) (blue (w-color 0 102 204)) (right (+ x width -1)))
    (fill-rectangle canvas x y width height face)
    (w-draw-label canvas (+ x 2) (+ y 2) right text nil ink face)
    (dolist (l (w-link/links link))
      (destructuring-bind (start end id url) l
        (declare (ignore id url))
        (let ((lx (+ x 2 (* 8 start))))
          (when (< lx right)
            (w-draw-label canvas lx (+ y 2) right (subseq text start end) nil blue face)
            (fill-rectangle canvas lx (+ y 16) (min (* 8 (- end start)) (- right lx)) 1 blue)))))))

(defun w-link-notify (control k code)
  "Tell CONTROL's parent that its link K was clicked (NM_CLICK) or entered (NM_RETURN): an NMLINK."
  (let ((l (nth k (w-link/links (w-link-of control)))))
    (when l
      (destructuring-bind (start end id url) l
        (declare (ignore start end))
        (w-control-notify control code 4304
                          (lambda (block)
                            (w-put-u32 (+ block 24) 3)                              ; LIF_ITEMINDEX | LIF_STATE
                            (w-put-u32 (+ block 28) k)
                            (w-control-text-out id (+ block 40) 48 t)
                            (w-control-text-out url (+ block 136) 2084 t)))))))

(defun w-link-press (control px py)
  "The left button goes down at PX, PY of the SysLink CONTROL: on a link, it takes the focus and NM_CLICK."
  (declare (ignore py))
  (let ((k (w-link-index-at control px)))
    (when k
      (setf (w-link/focus (w-link-of control)) k)
      (w-redraw-control control)
      (w-link-notify control k -2))))

(defun w-put-litem (control address)
  "Fill in the LITEM at ADDRESS for its link (iLink) as its mask asks: state, ID and URL; whether it is one."
  (let* ((b (w-read address 16)) (mask (little-endian-u32 b 0)) (k (int32 (little-endian-u32 b 4)))
         (l (and (>= k 0) (nth k (w-link/links (w-link-of control))))))
    (when l
      (destructuring-bind (start end id url) l
        (declare (ignore start end))
        (when (logtest mask 2) (w-put-u32 (+ address 8) (if (= k (w-link/focus (w-link-of control))) 1 0)))
        (when (logtest mask 4) (w-control-text-out id (+ address 16) 48 t))
        (when (logtest mask 8) (w-control-text-out url (+ address 112) 2084 t))
        t))))

(defun w-link-message (control message wparam lparam)
  "MESSAGE sent to the SysLink CONTROL (LM_*): its result, or NIL."
  (declare (ignore wparam))
  (case message
    (#x700 (let ((k (w-link-index-at control (int32 (w-u32 lparam)))))            ; LM_HITTEST
             (if k
                 (progn (w-put-u32 (+ lparam 8) 1) (w-put-u32 (+ lparam 12) k) (w-put-litem control (+ lparam 8)) 1)
                 0)))
    (#x701 (let ((height 20))                                                       ; LM_GETIDEALHEIGHT/SIZE
             (when (/= lparam 0)
               (w-put-u32 lparam (+ 4 (* 8 (length (w-link/text (w-link-of control))))))
               (w-put-u32 (+ lparam 4) height))
             height))
    (#x702 1)                                                                       ; LM_SETITEM
    (#x703 (if (w-put-litem control lparam) 1 0))                                   ; LM_GETITEM
    (t nil)))

(defun win32-tooltip-shape (handle)
  "The tip the tooltip HANDLE shows, for tests: (lines title balloon? width height), or NIL."
  (let* ((control (w-control-of handle)) (tips (and control (w-tips-of control))))
    (when (and tips (w-tips/rect tips))
      (destructuring-bind (left top right bottom) (w-tips/rect tips)
        (list (w-tips/lines tips) (w-tips/title tips) (and (w-style? control +w-tts-balloon+) t) (- right left) (- bottom top))))))

(import '(win32-tooltip-shape) "COMMON-LISP-USER")
