;;; -*- mode: lisp; -*-
;;;; What is to be painted of Win32 windows (split from win32-gui.lisp): each window's region awaiting WM_PAINT,
;;;; and what showing, hiding, moving and sizing windows adds to it.

(in-package "DJOS-SYSTEM")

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
      (let* ((clips? (logtest (w-window/style window) +w-ws-clipchildren+))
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
      (unless (logtest (w-window/style window) +w-ws-clipchildren+)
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
    (if (logtest (w-window/style parent) +w-ws-clipchildren+)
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
