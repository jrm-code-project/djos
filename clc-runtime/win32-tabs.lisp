;;; -*- mode: lisp; -*-
;;;; comctl32's tab controls (SysTabControl32) for Win32 programs (D159; split from win32-common.lisp, which has
;;;; their state, W-TABS): a row of tabs over its page, often the parent of the page's controls (controls inside
;;;; controls, D159), drawn by their owners when they ask (D160).

(in-package "DJOS-SYSTEM")

;;; ---- tab controls (SysTabControl32)

(defconstant +w-tab-height+ 22 "The height in pixels of a tab control's row of tabs.")

(defun w-tabs-of (control)
  "CONTROL's W-TABS."
  (w-control/extra control))

(defun w-tab-rects (control)
  "The rectangles of CONTROL's tabs in its own pixels, (x1 y1 x2 y2) each, in order; a tab with an image is wider
by it (D160)."
  (let ((tabs (w-tabs-of control)))
    (let next ((k 0) (x 2) (out '()))
      (if (>= k (length (w-tabs/items tabs)))
          (reverse out)
          (let* ((item (aref (w-tabs/items tabs) k))
                 (image? (and (>= (gethash item (w-tabs/images tabs) -1) 0) (plusp (w-tabs/image-width tabs))))
                 (width (or (w-tabs/width tabs) (+ 16 (* 8 (length (car item))) (if image? (+ (w-tabs/image-width tabs) 4) 0)))))
            (next (1+ k) (+ x width) (cons (list x 2 (+ x width) +w-tab-height+) out)))))))

(defun w-paint-tabs (control canvas x y width height ink face focus?)
  "Draw the tab control CONTROL: the page below, then the tabs, the selected one raised over the page's edge, with
their images; under TCS_OWNERDRAWFIXED the program draws each tab's inside (WM_DRAWITEM, D160)."
  (let* ((tabs (w-tabs-of control)) (selection (w-tabs/selection tabs)) (rects (w-tab-rects control))
         (owner? (and *w-painting* (w-style? control #x2000))))
    (w-each-piece
     (lambda ()
       (fill-rectangle canvas x y width height face)
       (fill-rectangle canvas x (+ y +w-tab-height+ -1) width (- height +w-tab-height+ -1) face)
       (w-draw-bevel canvas x (+ y +w-tab-height+ -1) width (- height +w-tab-height+ -1) t)
       (loop for rect in rects for k from 0
             do (destructuring-bind (x1 y1 x2 y2) rect
                  (let* ((on? (= k selection)) (item (aref (w-tabs/items tabs) k))
                         (image (gethash item (w-tabs/images tabs) -1))
                         (left (+ x x1 (if on? -2 0))) (top (+ y y1 (if on? -2 0)))
                         (right (+ x x2 (if on? 2 0))) (bottom (+ y y2 (if on? 1 0)))
                         (text-x (+ left 8)))
                    (fill-rectangle canvas left top (- right left) (- bottom top) face)
                    (fill-rectangle canvas left top (- right left) 1 (w-color 255 255 255))
                    (fill-rectangle canvas left top 1 (- bottom top) (w-color 255 255 255))
                    (fill-rectangle canvas (1- right) top 1 (- bottom top) (w-color 64 64 64))
                    (unless owner?
                      (when (and (>= image 0) (/= (w-tabs/image-list tabs) 0))
                        (w-image-list-paint canvas (w-tabs/image-list tabs) image (+ left 6) (+ top 3))
                        (setq text-x (+ left 6 (w-tabs/image-width tabs) 4)))
                      (w-draw-label canvas text-x (+ top 3) (- right 2) (car item) nil ink face))
                    (when (and on? focus?)
                      (w-draw-box canvas (+ left 4) (+ top 3) (- right left 8) 16 (w-color 128 128 128))))))))
    (when owner?
      (loop for rect in rects for k from 0
            do (destructuring-bind (x1 y1 x2 y2) rect
                 (let ((on? (= k selection)))
                   (w-draw-item control 101 k (if on? 1 0)
                                (list (+ x1 (if on? -2 0) 3) (+ y1 (if on? -2 0) 2) (- (+ x2 (if on? 2 0)) 3) (+ y2 (if on? 1 0)))
                                (cdr (aref (w-tabs/items tabs) k)))))))))

(defun w-tabs-choose (control k)
  "Select tab K of CONTROL as the user does: TCN_SELCHANGING (a true answer keeps the old one), then TCN_SELCHANGE."
  (let ((tabs (w-tabs-of control)))
    (when (and (< -1 k (length (w-tabs/items tabs))) (/= k (w-tabs/selection tabs)))
      (when (zerop (w-control-notify control -552 24))                           ; TCN_SELCHANGING
        (setf (w-tabs/selection tabs) k)
        (w-redraw-control control)
        (dolist (c (w-control-children control)) (w-redraw-control c))
        (w-control-notify control -551 24)))))                                   ; TCN_SELCHANGE

(defun w-tabs-press (control px py)
  "The left button goes down at PX, PY of the tab control CONTROL: the tab there is chosen."
  (let ((k (position-if (lambda (r) (and (<= (first r) px) (< px (third r)) (<= 0 py) (< py (fourth r)))) (w-tab-rects control))))
    (when k (w-tabs-choose control k))))

(defun w-tabs-key (control vk)
  "The key VK in the tab control CONTROL: Left and Right choose the tab beside the selected one."
  (let ((selection (w-tabs/selection (w-tabs-of control))))
    (case vk (37 (w-tabs-choose control (1- selection))) (39 (w-tabs-choose control (1+ selection))))))

(defun w-tabs-message (control message wparam lparam)
  "MESSAGE sent to the tab control CONTROL (TCM_*): its result, or NIL."
  (let* ((tabs (w-tabs-of control)) (items (w-tabs/items tabs)) (k (w-s32 (ldb (byte 32 0) wparam)))
         (wide? (member message '(#x133C #x133D #x133E))))
    (case message
      (#x1304 (length items))                                                       ; GETITEMCOUNT
      ((#x1307 #x133E)                                                              ; INSERTITEM
       (let* ((b (w-read lparam 40)) (mask (little-endian-u32 b 0)) (at (max 0 (min k (length items))))
              (item (cons (if (logtest mask 1) (w-text-at (u64 b 16) wide?) "") (if (logtest mask 8) (u64 b 32) 0))))
         (w-vector-insert items at item)
         (when (logtest mask 2) (setf (gethash item (w-tabs/images tabs)) (w-s32 (little-endian-u32 b 28))))
         (cond ((< (w-tabs/selection tabs) 0) (setf (w-tabs/selection tabs) 0))
               ((<= at (w-tabs/selection tabs)) (incf (w-tabs/selection tabs))))
         (w-redraw-control control)
         at))
      ((#x1305 #x133C)                                                              ; GETITEM
       (if (< -1 k (length items))
           (let* ((b (w-read lparam 40)) (mask (little-endian-u32 b 0)))
             (when (logtest mask 1) (w-control-text-out (car (aref items k)) (u64 b 16) (w-s32 (little-endian-u32 b 24)) wide?))
             (when (logtest mask 2) (w-put-u32 (+ lparam 28) (ldb (byte 32 0) (gethash (aref items k) (w-tabs/images tabs) -1))))
             (when (logtest mask 8) (w-put-u64 (+ lparam 32) (cdr (aref items k))))
             1)
           0))
      ((#x1306 #x133D)                                                              ; SETITEM
       (if (< -1 k (length items))
           (let* ((b (w-read lparam 40)) (mask (little-endian-u32 b 0)))
             (when (logtest mask 1) (setf (car (aref items k)) (w-text-at (u64 b 16) wide?)))
             (when (logtest mask 2) (setf (gethash (aref items k) (w-tabs/images tabs)) (w-s32 (little-endian-u32 b 28))))
             (when (logtest mask 8) (setf (cdr (aref items k)) (u64 b 32)))
             (w-redraw-control control)
             1)
           0))
      (#x1308 (if (< -1 k (length items))                                           ; DELETEITEM
                  (progn (w-vector-delete items k)
                         (when (>= (w-tabs/selection tabs) (length items)) (setf (w-tabs/selection tabs) (1- (length items))))
                         (w-redraw-control control) 1)
                  0))
      (#x1309 (setf (fill-pointer items) 0 (w-tabs/selection tabs) -1) (w-redraw-control control) 1) ; DELETEALLITEMS
      (#x130A (let ((rect (nth k (w-tab-rects control)))) (if rect (progn (w-put-rect lparam rect) 1) 0))) ; GETITEMRECT
      (#x130B (w-tabs/selection tabs))                                              ; GETCURSEL
      (#x130C (prog1 (w-tabs/selection tabs)                                        ; SETCURSEL, untold
                (when (< -1 k (length items))
                  (setf (w-tabs/selection tabs) k)
                  (w-redraw-control control)
                  (dolist (c (w-control-children control)) (w-redraw-control c)))))
      (#x130D (let* ((b (w-read lparam 12)) (px (w-s32 (little-endian-u32 b 0))) (py (w-s32 (little-endian-u32 b 4))) ; HITTEST
                     (hit (or (position-if (lambda (r) (and (<= (first r) px) (< px (third r)) (<= (second r) py) (< py (fourth r))))
                                           (w-tab-rects control))
                              -1)))
                (w-put-u32 (+ lparam 8) (if (>= hit 0) 6 1))
                hit))
      (#x1328 (destructuring-bind (x1 y1 x2 y2) (w-get-rect lparam)                 ; ADJUSTRECT
                (w-put-rect lparam (if (/= wparam 0)
                                       (list (- x1 4) (- y1 (+ +w-tab-height+ 4)) (+ x2 4) (+ y2 4))
                                       (list (+ x1 4) (+ y1 +w-tab-height+ 4) (- x2 4) (- y2 4))))
                0))
      (#x1329 (prog1 (logior (or (w-tabs/width tabs) 0) (ash +w-tab-height+ 16))    ; SETITEMSIZE
                (setf (w-tabs/width tabs) (max 1 (ldb (byte 16 0) lparam)))
                (w-redraw-control control)))
      (#x132C 1)                                                                    ; GETROWCOUNT
      ((#x132F) (w-tabs/selection tabs))                                            ; GETCURFOCUS
      (#x1330 (w-tabs-message control #x130C wparam 0) 0)                           ; SETCURFOCUS
      (#x1302 (w-tabs/image-list tabs))                                             ; GETIMAGELIST
      (#x1303 (prog1 (w-tabs/image-list tabs)                                       ; SETIMAGELIST
                (let ((list (w-image-list-of lparam)))
                  (setf (w-tabs/image-list tabs) lparam (w-tabs/image-width tabs) (if list (w-image-list/width list) 0)))
                (w-redraw-control control)))
      (#x130E 0)                                                                    ; SETITEMEXTRA
      (t nil))))
