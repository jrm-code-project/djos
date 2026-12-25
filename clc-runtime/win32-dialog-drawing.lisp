;;; -*- mode: lisp; -*-
;;;; Drawing a dialog's controls (D155; split from win32-dialogs.lisp, which has their state): buttons, check boxes,
;;;; radio buttons, group boxes, static text, edit fields, list and combo boxes (a dropped list over the dialog),
;;;; progress bars, trackbars and up-down controls, each on the rectangles of the screen it may draw on (D158,
;;;; *W-PIECES*, D160), with the colors WM_CTLCOLOR* answers on the paint path.

(in-package "DJOS-SYSTEM")

;;; ---- drawing

(defun w-draw-bevel (canvas x y width height raised?)
  "A 3D edge around the rectangle: light above and left when RAISED?, else below and right."
  (let ((light (w-color 255 255 255)) (dark (w-color 64 64 64)))
    (fill-rectangle canvas x y width 1 (if raised? light dark))
    (fill-rectangle canvas x y 1 height (if raised? light dark))
    (fill-rectangle canvas x (+ y height -1) width 1 (if raised? dark light))
    (fill-rectangle canvas (+ x width -1) y 1 height (if raised? dark light))))

(defun w-draw-box (canvas x y width height color)
  "A one-pixel outline of the rectangle in COLOR."
  (fill-rectangle canvas x y width 1 color)
  (fill-rectangle canvas x (+ y height -1) width 1 color)
  (fill-rectangle canvas x y 1 height color)
  (fill-rectangle canvas (+ x width -1) y 1 height color))

(defun w-draw-arrow (canvas cx cy direction color)
  "A small solid triangle centered at CX, CY, pointing DIRECTION (:UP :DOWN :LEFT :RIGHT)."
  (dotimes (i 4)
    (let ((half (- 3 i)))
      (case direction
        (:down (fill-rectangle canvas (- cx half) (+ cy -2 i) (1+ (* 2 half)) 1 color))
        (:up (fill-rectangle canvas (- cx half) (- (+ cy 1) i) (1+ (* 2 half)) 1 color))
        (:right (fill-rectangle canvas (+ cx -2 i) (- cy half) 1 (1+ (* 2 half)) color))
        (:left (fill-rectangle canvas (- (+ cx 1) i) (- cy half) 1 (1+ (* 2 half)) color))))))

(defun w-ink (control)
  "The color of CONTROL's text: black, gray when it is disabled."
  (if (w-control/enabled control) (w-color 0 0 0) (w-color 128 128 128)))

(defun w-draw-label (canvas x y limit string mnemonic foreground background)
  "Draw STRING at X, Y, cut at the screen column LIMIT, underlining its MNEMONIC'th character (NIL: none)."
  (let ((s (subseq string 0 (min (length string) (max 0 (floor (- limit x) 8))))))
    (when (plusp (length s))
      (draw-string canvas x y s :foreground foreground :background background)
      (when (and mnemonic (< mnemonic (length s)))
        (fill-rectangle canvas (+ x (* 8 mnemonic)) (+ y 14) 7 1 foreground)))))

(defun w-draw-items (canvas control x y width rows top &optional (ink (w-ink control)) (paper (w-color 255 255 255)))
  "Draw ROWS rows of CONTROL's items from TOP at X, Y, WIDTH wide, in INK on PAPER, the selected one highlighted."
  (let ((items (w-control/items control)) (white (w-color 255 255 255)) (navy (w-color 0 0 128)))
    (dotimes (row rows)
      (let ((k (+ top row)) (ry (+ y (* 16 row))))
        (when (< k (length items))
          (let ((selected? (= k (w-control/selection control))))
            (fill-rectangle canvas x ry width 16 (if selected? navy paper))
            (w-draw-label canvas (+ x 2) ry (+ x width) (w-plain-text (car (aref items k))) nil
                          (if selected? white ink) (if selected? navy paper))))))))

(defun w-control-pieces (control)
  "The rectangles of the screen CONTROL may draw on (D159): its window's visible pieces (W-VISIBLE-PIECES) within
the controls it is inside and, during WM_PAINT, within *W-UPDATE*, but not where the windows inside it (D160) show."
  (let* ((window (w-dialog/window (w-control/dialog control))) (origin (w-client-rect window))
         (pieces (fold-left (lambda (pieces parent)
                              (multiple-value-bind (x y width height) (w-control-rect parent)
                                (let ((x1 (+ (first origin) x)) (y1 (+ (second origin) y)))
                                  (w-region-intersect pieces (list (list x1 y1 (+ x1 width) (+ y1 height)))))))
                            (w-visible-pieces window)
                            (w-control-ancestors control)))
         (inside (loop for w in (w-contained-windows control) when (w-shown? w) append (w-frame-pieces w))))
    (when *w-update* (setq pieces (w-region-intersect pieces *w-update*)))
    (if inside (w-region-subtract pieces inside) pieces)))

(defvar *w-pieces* nil
  "While a control is drawn, all the rectangles of the screen it may draw on (D160), *CANVAS-CLIP* being one of
them: a program that draws an item (owner or custom drawing) is called once with a DC bounded by all.")

(defun w-draw-control (dialog control)
  "Draw CONTROL of DIALOG on the screen, in its window's client area, unless it is hidden: one piece of what it may
draw on at a time (*CANVAS-CLIP*).  A control whose drawing calls the program (D160: W-COMMON-CALLS-PROGRAM?) is
drawn on the paint path only; elsewhere it is to be drawn at its window's next WM_PAINT."
  (when (w-control/popup control) (w-draw-list control))
  (when (w-control-shown? control)
    (if (and (not *w-painting*) (w-common-calls-program? control))
        (w-control-due control)
        (let ((pieces (w-control-pieces control)))
          (cond ((null pieces))
                ((member (w-control/kind control) '(:listview :treeview :tab))
                 ;; once, each part drawn on every piece (W-EACH-PIECE), the program called once for what it draws
                 (let ((*canvas-clip* nil) (*w-pieces* pieces)) (w-paint-control dialog control)))
                (t (dolist (piece pieces)
                     (let ((*canvas-clip* piece) (*w-pieces* pieces)) (w-paint-control dialog control)))))
          (when pieces (w-present (w-dialog/window dialog)))))))

(defun w-contained-windows (control)
  "The windows inside CONTROL (D160), whose container it is."
  (remove control *w-windows* :key #'w-window/container :test-not #'eq))

(defun w-paint-control (dialog control)
  "Draw CONTROL of DIALOG on the screen, in its window's client area."
  (destructuring-bind (cx cy cx2 cy2) (w-client-rect (w-dialog/window dialog))
    (multiple-value-bind (rx ry rw rh) (w-control-rect control)
      (let* ((canvas (w-surface (w-dialog/window dialog)))
             (x (+ cx rx)) (y (+ cy ry))
             (width (max 0 (min rw (- cx2 x)))) (height (max 0 (min rh (- cy2 y))))
             (gray (w-color 192 192 192)) (white (w-color 255 255 255)) (black (w-color 0 0 0))
             (navy (w-color 0 0 128))
             (colors (w-control/colors control))
             (ink (if (and colors (w-control/enabled control)) (car colors) (w-ink control)))
             (face (if colors (cdr colors) (or (w-dialog/paper dialog) gray)))   ; behind labels, and buttons' faces
             (field (if colors (cdr colors) white))                              ; inside fields and lists
             ;; shown only while the program has the keyboard (D200)
             (focus? (and (eq control (w-dialog/focus dialog)) (w-keyed? (w-dialog/window dialog)))))
        (when (and (plusp width) (plusp height))
          (case (w-control/kind control)
            ((:button :default-button)
             (multiple-value-bind (text mnemonic) (w-label-text (w-control/text control))
               (fill-rectangle canvas x y width height (if colors face gray))
               (when (or (eq (w-control/kind control) :default-button) focus?) (w-draw-box canvas x y width height black))
               (w-draw-bevel canvas (1+ x) (1+ y) (- width 2) (- height 2) (not (eq control (w-dialog/pressed dialog))))
               (w-draw-label canvas (+ x (max 2 (floor (- width (* 8 (length text))) 2))) (+ y (max 0 (floor (- height 16) 2)))
                             (+ x width) text mnemonic ink (if colors face gray))))
            ((:checkbox :radio)
             (multiple-value-bind (text mnemonic) (w-label-text (w-control/text control))
               (let ((by (+ y (max 0 (floor (- height 12) 2)))))
                 (fill-rectangle canvas x y width height face)
                 (fill-rectangle canvas x by 12 12 white)
                 (w-draw-bevel canvas x by 12 12 nil)
                 (unless (zerop (w-control/check control)) (fill-rectangle canvas (+ x 3) (+ by 3) 6 6 ink))
                 (w-draw-label canvas (+ x 16) (+ y (max 0 (floor (- height 16) 2))) (+ x width) text mnemonic ink face)
                 (when focus? (fill-rectangle canvas (+ x 16) (+ y height -1) (min (- width 16) (* 8 (length text))) 1 black)))))
            (:group
             (multiple-value-bind (text mnemonic) (w-label-text (w-control/text control))
               (let ((line (w-color 128 128 128)))
                 (w-draw-box canvas x (+ y 8) width (- height 8) line)
                 (w-draw-label canvas (+ x 8) y (+ x width) text mnemonic ink face))))
            (:static
             (multiple-value-bind (text mnemonic)
                 (if (w-style? control #x80) (w-plain-text (w-control/text control)) (w-label-text (w-control/text control)))
               (fill-rectangle canvas x y width height face)
               (let ((lines (w-wrap-lines text (max 1 (floor width 8)))) (align (logand (w-control/style control) 3)))
                 (loop for line in lines for ty from y by 16 for first = t then nil
                       while (<= (+ ty 16) (+ y (max height 16)))
                       do (w-draw-label canvas (case align
                                                 (1 (+ x (max 0 (floor (- width (* 8 (length line))) 2))))
                                                 (2 (+ x (max 0 (- width (* 8 (length line))))))
                                                 (t x))
                                        ty (+ x width) line (and first mnemonic) ink face)))))
            (:edit
             (fill-rectangle canvas x y width height (cond (colors field) ((w-control/read-only control) gray) (t white)))
             (w-draw-bevel canvas x y width height nil)
             (let* ((background (cond (colors field) ((w-control/read-only control) gray) (t white)))
                    (text (w-control/text control))
                    (shown (if (w-style? control #x20) (make-string (length text) :initial-element #\*) (w-plain-text text)))
                    (columns (w-edit-columns control)))
               (if (w-multiline? control)
                   (let* ((rows (max 1 (floor (- height 4) 16)))
                          (lines (w-wrap-lines shown columns))
                          (visible (last lines rows)))
                     (loop for line in visible for ty from (+ y 2) by 16
                           do (w-draw-label canvas (+ x 3) ty (+ x width) line nil ink background))
                     (when focus?
                       (fill-rectangle canvas (+ x 3 (* 8 (length (car (last visible))))) (+ y 2 (* 16 (1- (length visible)))) 1 16 black)))
                   (let* ((room (max 0 (- columns 1)))
                          (visible (if (> (length shown) room) (subseq shown (- (length shown) room)) shown))
                          (ty (+ y (max 0 (floor (- height 16) 2)))))
                     (if (and focus? (w-edit-all? control))
                         (w-draw-label canvas (+ x 3) ty (+ x width) visible nil white navy)
                         (w-draw-label canvas (+ x 3) ty (+ x width) visible nil ink background))
                     (when focus? (fill-rectangle canvas (+ x 3 (* 8 (length visible))) ty 1 16 black))))))
            (:list
             (fill-rectangle canvas x y width height field)
             (w-draw-bevel canvas x y width height nil)
             (w-draw-items canvas control (+ x 2) (+ y 2) (- width 4) (min (w-list-rows control) (floor (- height 4) 16))
                           (w-control/top control) ink field)
             (when focus? (w-draw-box canvas (1+ x) (1+ y) (- width 2) (- height 2) (w-color 128 128 128))))
            (:combo
             (let* ((field-color field) (field (min height +w-combo-field+)) (bx (+ x width -18))
                    (highlight? (and focus? (= (w-combo-type control) 3))))
               (fill-rectangle canvas x y width field field-color)
               (w-draw-bevel canvas x y width field nil)
               (fill-rectangle canvas bx (+ y 2) 16 (- field 4) gray)
               (w-draw-bevel canvas bx (+ y 2) 16 (- field 4) t)
               (w-draw-arrow canvas (+ bx 8) (+ y (floor field 2)) :down black)
               (let ((ty (+ y (max 0 (floor (- field 16) 2)))) (text (w-plain-text (w-control/text control))))
                 (when highlight? (fill-rectangle canvas (+ x 2) ty (- width 22) 16 navy))
                 (w-draw-label canvas (+ x 3) ty bx text nil (if highlight? white ink) (if highlight? navy field-color))
                 (when (and focus? (= (w-combo-type control) 2))
                   (fill-rectangle canvas (+ x 3 (* 8 (min (length text) (floor (- width 24) 8)))) ty 1 16 black)))
               (when (and (w-control/dropped control) (> height field))
                 (fill-rectangle canvas x (+ y field) width (- height field) field-color)
                 (w-draw-box canvas x (+ y field) width (- height field) black)
                 (w-draw-items canvas control (+ x 2) (+ y field 2) (- width 4) (w-combo-rows control) (w-control/top control)
                               ink field-color))))
            (:progress
             (fill-rectangle canvas x y width height face)
             (w-draw-bevel canvas x y width height nil)
             (let* ((low (min (w-control/low control) (w-control/high control)))
                    (span (abs (- (w-control/high control) (w-control/low control))))
                    (done (if (plusp span) (floor (* (- width 4) (- (w-clamp control (w-control/position control)) low)) span) 0)))
               (when (plusp done) (fill-rectangle canvas (+ x 2) (+ y 2) done (- height 4) navy))))
            (:trackbar
             (fill-rectangle canvas x y width height face)
             (multiple-value-bind (start length) (w-track-span control)
               (let* ((low (w-control/low control)) (span (- (w-control/high control) low))
                      (at (+ start (if (zerop span) 0 (round (* length (- (w-control/position control) low)) span)))))
                 (if (w-style? control 2)
                     (progn (w-draw-bevel canvas (+ x (floor width 2) -2) (+ y start) 4 length nil)
                            (fill-rectangle canvas (+ x 2) (+ y at -5) (- width 4) 10 gray)
                            (w-draw-bevel canvas (+ x 2) (+ y at -5) (- width 4) 10 t))
                     (progn (w-draw-bevel canvas (+ x start) (+ y (floor height 2) -2) length 4 nil)
                            (fill-rectangle canvas (+ x at -5) (+ y 2) 10 (- height 4) gray)
                            (w-draw-bevel canvas (+ x at -5) (+ y 2) 10 (- height 4) t)))))
             (when focus? (fill-rectangle canvas x (+ y height -1) width 1 black)))
            (:updown
             (if (w-style? control #x40)       ; UDS_HORZ
                 (let ((half (floor width 2)))
                   (fill-rectangle canvas x y width height gray)
                   (w-draw-bevel canvas x y half height t)
                   (w-draw-bevel canvas (+ x half) y (- width half) height t)
                   (w-draw-arrow canvas (+ x (floor half 2)) (+ y (floor height 2)) :left ink)
                   (w-draw-arrow canvas (+ x half (floor (- width half) 2)) (+ y (floor height 2)) :right ink))
                 (let ((half (floor height 2)))
                   (fill-rectangle canvas x y width height gray)
                   (w-draw-bevel canvas x y width half t)
                   (w-draw-bevel canvas x (+ y half) width (- height half) t)
                   (w-draw-arrow canvas (+ x (floor width 2)) (+ y (floor half 2)) :up ink)
                   (w-draw-arrow canvas (+ x (floor width 2)) (+ y half (floor (- height half) 2)) :down ink))))
            (t (w-paint-common dialog control canvas x y width height ink face field focus?))))))))

(defun w-control-order (dialog)
  "DIALOG's controls in drawing order (D159): those of its window in the order they were made, each followed by
the controls inside it."
  (let ((controls (w-dialog/controls dialog)))
    (let walk ((parent nil))
      (mapcan (lambda (c) (cons c (walk c)))
              (remove-if-not (lambda (c) (eq (w-control/parent c) parent)) controls)))))

(defun w-draw-list (control)
  "Draw the combo box CONTROL's list, which is down, on its own canvas, of another size when its items changed."
  (let* ((canvas (w-control/popup control)) (x (canvas/x canvas)) (y (canvas/y canvas)) (width (canvas/width canvas))
         (rows (w-combo-rows control)) (height (+ 4 (* 16 rows))) (colors (w-control/colors control)) (*canvas-clip* nil)
         (ink (if (and colors (w-control/enabled control)) (car colors) (w-ink control)))
         (paper (if colors (cdr colors) (w-color 255 255 255))))
    (if (/= height (canvas/height canvas))
        (progn (w-close-list control) (w-open-list control))
        (progn (fill-rectangle canvas x y width height paper)
               (w-draw-box canvas x y width height (w-color 0 0 0))
               (w-draw-items canvas control (+ x 2) (+ y 2) (- width 4) rows (w-control/top control) ink paper)
               (w-compose (w-canvas-rect canvas))))))

(defun w-draw-controls (dialog)
  "Draw every control of DIALOG, those inside one after it, a combo box's list that is down last."
  (let ((order (w-control-order dialog)))
    (dolist (control order)
      (unless (w-control/dropped control) (w-draw-control dialog control)))
    (dolist (control order)
      (when (w-control/dropped control) (w-draw-control dialog control)))))

(defun w-draw-dialog (dialog)
  "Draw DIALOG's client background and every control."
  (let ((window (w-dialog/window dialog)))
    (when (w-window/visible window)
      (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
        ;; not over its child windows (D158's template items) or what covers it
        (dolist (piece (if *w-update* (w-region-intersect (w-visible-pieces window) *w-update*) (w-visible-pieces window)))
          (let ((*canvas-clip* piece))
            (fill-rectangle (w-surface window) x1 y1 (- x2 x1) (- y2 y1) (or (w-dialog/paper dialog) (w-color 192 192 192))))))
      (w-present window)
      (w-draw-controls dialog))))

(defun w-ctlcolor-message (control)
  "The WM_CTLCOLOR* message CONTROL's window is asked for its colors by, or NIL."
  (case (w-control/kind control)
    (:edit (if (or (w-control/read-only control) (not (w-control/enabled control))) #x138 #x133)) ; STATIC, EDIT
    ((:list :combo) #x134)                                                                   ; LISTBOX
    ((:button :default-button) #x135)                                                        ; BTN
    ((:static :group :checkbox :radio :progress :trackbar :tab) #x138)                       ; STATIC
    (t nil)))

(defun w-ask-colors (dialog)
  "Ask DIALOG's window for its controls' colors and, for a dialog, its own (D158): WM_CTLCOLOR* with a DC on the
window and the control's handle; a brush answered gives the paper and the DC's text color the ink, 0 the defaults.
Only on the paint path, from the program's Lisp thread, since the window's procedure runs."
  (let* ((window (w-dialog/window dialog)) (gui (current-w-gui)))
    (flet ((ask (message handle)
             (let* ((dc (make-w-dc window 0)) (dc-handle (w-new-handle dc))
                    (brush (ldb (byte 64 0) (w-send window message dc-handle handle))))
               (remhash dc-handle (w-gui/handles gui))
               (and (/= brush 0) (cons (w-colorref-pixel (w-dc/text-color dc)) (w-brush-color brush))))))
      (when (w-dialog/real? dialog)
        (setf (w-dialog/paper dialog) (cdr (ask #x136 (w-window/handle window)))))          ; WM_CTLCOLORDLG
      (dolist (control (w-dialog/controls dialog))
        (let ((message (w-ctlcolor-message control)))
          ;; a control inside another asks that one, whose class procedure has no colors (D159)
          (when (and message (w-control-shown? control))
            (setf (w-control/colors control)
                  (if (w-control/parent control)
                      (let ((brush (and (w-control/procedure (w-control/parent control))
                                        (let* ((dc (make-w-dc window 0)) (dc-handle (w-new-handle dc))
                                               (b (ldb (byte 64 0) (w-send-control (w-control/parent control) message dc-handle
                                                                                   (w-control/handle control)))))
                                          (remhash dc-handle (w-gui/handles gui))
                                          (and (/= b 0) (cons (w-colorref-pixel (w-dc/text-color dc)) (w-brush-color b)))))))
                        brush)
                      (ask message (w-control/handle control))))))))))

(defun w-redraw-control (control)
  "Draw CONTROL again, its dialog being visible, then the controls inside it (D160), and any combo box's list that
is down over it."
  (let ((dialog (w-control/dialog control)))
    (when (w-window/visible (w-dialog/window dialog))
      (let draw ((c control))
        (w-draw-control dialog c)
        (mapc #'draw (w-control-children c)))
      (dolist (c (w-dialog/controls dialog))
        (when (and (w-control/dropped c) (not (eq c control))) (w-draw-control dialog c))))))
