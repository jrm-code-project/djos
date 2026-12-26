;;; -*- mode: lisp; -*-
;;;; Device contexts of Win32 programs (D123; split from win32-gui.lisp): drawing on a window's client area or a
;;;; memory DC's bitmap, and GDI32's first functions.  win32-gdi.lisp has the rest of GDI32.

(in-package "DJOS-SYSTEM")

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
