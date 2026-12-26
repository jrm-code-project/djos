;;; -*- mode: lisp; -*-
;;;; The screen of Win32 programs (D123; split from win32-gui.lisp, which has the state): the canvas and its
;;;; desktop, the mouse's hook, windows' rectangles and the pieces of them that show, frames, top-level windows'
;;;; surfaces, composing the screen of these, and the windows' order.

(in-package "DJOS-SYSTEM")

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
            (if (and (w-window/parent w) (logtest (w-window/style w) +w-ws-clipsiblings+))
                (mapcar #'w-window-rect (w-siblings-above w))
                '()))
          (cons window (w-ancestors window))))

(defun w-exclusions (window)
  "The screen rectangles WINDOW's client area must not draw on (D158): its visible children under
WS_CLIPCHILDREN, the siblings above it or above an ancestor with WS_CLIPSIBLINGS.  Other top-level windows have
surfaces of their own."
  (append (and (logtest (w-window/style window) +w-ws-clipchildren+)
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
