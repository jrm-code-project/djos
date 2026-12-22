;;; -*- mode: lisp; -*-
;;;; GDI drawing for Win32 programs (D158): solid brushes and system colors, a device context's text color,
;;;; background color and mode, FillRect, TextOut, DrawText and GetTextExtentPoint32.  A window DC draws on the
;;;; screen within the pieces its client area may draw on (win32-gui.lisp W-VISIBLE-PIECES: clipped to its
;;;; ancestors, and by WS_CLIPCHILDREN, WS_CLIPSIBLINGS and the top-level windows above it); a memory DC on its
;;;; bitmap.  Text is the kernel's 8 by 16 font, as everywhere in the GUI, at a font's whole multiple of it.  D159:
;;;; pens, lines, rectangles, ellipses, polygons and pixels; fonts (a size), stock objects of every kind and
;;;; SelectObject over them; regions, as lists of rectangles, and a DC's clip region.

(in-package "DJOS-SYSTEM")

(defun w-counted-text (address count wide?)
  "The text at ADDRESS: COUNT characters, or up to the NUL when COUNT is -1; UTF-16 when WIDE?, else bytes."
  (cond ((= address 0) "")
        ((= count -1) (or (if wide? (w-wstring address) (w-string address)) ""))
        (wide? (let ((b (w-read address (* 2 count))) (s (make-string count)))
                 (dotimes (k count s)
                   (setf (char s k) (code-char (logior (aref b (* 2 k)) (ash (aref b (1+ (* 2 k))) 8)))))))
        (t (let ((b (w-read address count)) (s (make-string count)))
             (dotimes (k count s) (setf (char s k) (code-char (aref b k))))))))

(defun w-dc-of (handle)
  "The W-DC of HANDLE, or NIL."
  (let ((dc (w-object handle))) (and (w-dc? dc) dc)))

(define-win32 w-create-solid-brush ("gdi32.dll" "CreateSolidBrush") ((color :uint))
  "A solid brush of the COLORREF COLOR."
  (w-new-handle (make-w-brush (ldb (byte 24 0) color))))

(define-win32 w-get-sys-color ("user32.dll" "GetSysColor") ((index :int))
  "The COLORREF of the system color INDEX."
  (w-system-colorref index))

(define-win32 w-get-sys-color-brush ("user32.dll" "GetSysColorBrush") ((index :int))
  "A brush of the system color INDEX: the value COLOR_x + 1, which every brush argument takes."
  (1+ index))

(define-win32 w-set-text-color ("gdi32.dll" "SetTextColor") (dc (value :uint))
  "Set the DC's text color, a COLORREF; the one before."
  (let ((object (w-dc-of dc)))
    (if object (prog1 (w-dc/text-color object) (setf (w-dc/text-color object) value)) (w-fail 6 #xFFFFFFFF))))

(define-win32 w-set-bk-color ("gdi32.dll" "SetBkColor") (dc (value :uint))
  "Set the DC's background color, a COLORREF, behind text when the mode is OPAQUE; the one before."
  (let ((object (w-dc-of dc)))
    (if object (prog1 (w-dc/background-color object) (setf (w-dc/background-color object) value)) (w-fail 6 #xFFFFFFFF))))

(define-win32 w-set-bk-mode ("gdi32.dll" "SetBkMode") (dc (value :uint))
  "Set the DC's background mode, 1 TRANSPARENT or 2 OPAQUE; the one before."
  (let ((object (w-dc-of dc)))
    (if object (prog1 (w-dc/background-mode object) (setf (w-dc/background-mode object) value)) (w-fail 6 #xFFFFFFFF))))

(define-win32 w-get-text-color ("gdi32.dll" "GetTextColor") (dc)
  "The DC's text color."
  (let ((object (w-dc-of dc))) (if object (w-dc/text-color object) #xFFFFFFFF)))

(define-win32 w-fill-rect ("user32.dll" "FillRect") (dc rect brush)
  "Fill the RECT at RECT of DC with BRUSH (a brush's handle, or a system color + 1)."
  (let ((object (w-dc-of dc)))
    (if object (progn (w-surface-fill object (w-get-rect rect) (w-brush-color brush)) 1) 0)))

(defun w-dc-text (dc x y string)
  "Draw STRING at X, Y of the W-DC DC in its font, its text color, on its background color when its mode is OPAQUE."
  (w-surface-text dc x y string (w-colorref-pixel (w-dc/text-color dc))
                  (and (= (w-dc/background-mode dc) 2) (w-colorref-pixel (w-dc/background-color dc)))
                  (w-dc-scale dc)))

(define-win32-both w-text-out ("gdi32.dll" ("TextOutA") ("TextOutW")) (dc (x :int) (y :int) text (count :int))
  "Draw COUNT characters of TEXT at X, Y of DC."
  (let ((object (w-dc-of dc)))
    (if object (progn (w-dc-text object x y (w-counted-text text count wide?)) 1) 0)))

(define-win32-both w-get-text-extent ("gdi32.dll" ("GetTextExtentPoint32A") ("GetTextExtentPoint32W"))
    (dc text (count :int) size)
  "The SIZE of COUNT characters of TEXT in DC's font: 8 by 16 pixels a character, times the font's scale."
  (declare (ignore text))
  (let ((scale (let ((object (w-dc-of dc))) (if object (w-dc-scale object) 1))))
    (w-put-u32 size (* 8 scale (max 0 count)))
    (w-put-u32 (+ size 4) (* 16 scale))
    1))

(define-win32-both w-draw-text ("user32.dll" ("DrawTextA") ("DrawTextW")) (dc text (count :int) rect (format :uint))
  "Draw TEXT (COUNT characters, -1 to its NUL) in the RECT at RECT of DC, line by line at its newlines, left,
centered (DT_CENTER) or right (DT_RIGHT); with DT_SINGLELINE one line, centered up and down by DT_VCENTER or at the
bottom by DT_BOTTOM.  DT_CALCRECT only sets RECT's right and bottom to the text's extent.  The text's height."
  (let* ((object (w-dc-of dc))
         (string (w-counted-text text count wide?))
         (lines (if (logtest format #x20) (list (remove #\Newline (remove #\Return string)))
                    (mapcar (lambda (line) (remove #\Return line)) (split-sequence-of #\Newline string))))
         (scale (if object (w-dc-scale object) 1))
         (cw (* 8 scale)) (ch (* 16 scale))
         (height (* ch (length lines))))
    (cond ((null object) 0)
          ((logtest format #x400)                                    ; DT_CALCRECT
           (destructuring-bind (x1 y1 x2 y2) (w-get-rect rect)
             (declare (ignore x2 y2))
             (w-put-rect rect (list x1 y1 (+ x1 (* cw (reduce #'max lines :key #'length :initial-value 0))) (+ y1 height)))
             height))
          (t (destructuring-bind (x1 y1 x2 y2) (w-get-rect rect)
               (let ((top (cond ((and (logtest format #x20) (logtest format 4)) (+ y1 (floor (- y2 y1 ch) 2))) ; DT_VCENTER
                                ((and (logtest format #x20) (logtest format 8)) (- y2 ch))                    ; DT_BOTTOM
                                (t y1))))
                 (loop for line in lines for y from top by ch
                       do (w-dc-text object
                                     (cond ((logtest format 1) (+ x1 (floor (- x2 x1 (* cw (length line))) 2))) ; DT_CENTER
                                           ((logtest format 2) (- x2 (* cw (length line))))                    ; DT_RIGHT
                                           (t x1))
                                     y line))))
             height))))

;;; ---- D159: stock objects, pens, fonts, regions and SelectObject

(defstruct (w-pen (:conc-name w-pen/) (:predicate w-pen?) (:constructor make-w-pen (style width color)) (:copier nil))
  "A pen: its STYLE (PS_SOLID 0 ... PS_NULL 5; dashes are drawn solid), WIDTH in pixels and COLORREF."
  (style 0 :read-only t) (width 1 :read-only t) (color 0 :read-only t))

(defstruct (w-font (:conc-name w-font/) (:predicate w-font?) (:constructor make-w-font (scale height weight)) (:copier nil))
  "A font: the kernel's 8 by 16 font drawn SCALE times as large (the nearest whole multiple to the asked HEIGHT),
and the WEIGHT asked, which only GetTextMetrics reports."
  (scale 1 :read-only t) (height 16 :read-only t) (weight 400 :read-only t))

(defstruct (w-region (:conc-name w-region/) (:predicate w-region?) (:constructor make-w-region (rects)) (:copier nil))
  "A region: RECTS, (x1 y1 x2 y2) each, exclusive at the right and bottom; they may overlap."
  (rects '()))

(defun w-stock-index (handle)
  "The GetStockObject index HANDLE stands for, or NIL."
  (and (integerp handle) (<= +w-stock-base+ handle) (< handle (+ +w-stock-base+ (* 4 32)))
       (zerop (mod (- handle +w-stock-base+) 4))
       (floor (- handle +w-stock-base+) 4)))

(defun w-gdi-kind (handle)
  "The kind of GDI object HANDLE is: :BRUSH :PEN :FONT :BITMAP :REGION, or NIL."
  (let ((index (w-stock-index handle)) (object (w-object handle)))
    (cond (index (cond ((member index '(0 1 2 3 4 5 18)) :brush)
                       ((member index '(6 7 8 19)) :pen)
                       ((and (<= 10 index 17) (/= index 15)) :font)))
          ((= handle +w-default-bitmap+) :bitmap)
          ((< 0 handle 32) :brush)                                  ; a system color + 1
          ((w-brush? object) :brush) ((w-pen? object) :pen) ((w-font? object) :font)
          ((w-bitmap? object) :bitmap) ((w-region? object) :region))))

(defun w-dc-brush-pixel (dc)
  "The pixel DC's selected brush fills with, or NIL for the null brush."
  (let* ((brush (w-dc/brush dc)) (index (w-stock-index brush)))
    (case index
      (5 nil)                                                     ; NULL_BRUSH
      (18 (w-colorref-pixel (w-dc/dc-brush-color dc)))            ; DC_BRUSH
      (t (w-brush-color brush)))))

(defun w-dc-pen (dc)
  "DC's selected pen as (pixel . width), or NIL for the null pen."
  (let* ((pen (w-dc/pen dc)) (index (w-stock-index pen)) (object (w-object pen)))
    (case index
      (6 (cons (w-color 255 255 255) 1))
      (8 nil)
      (19 (cons (w-colorref-pixel (w-dc/dc-pen-color dc)) 1))
      (t (cond ((and (w-pen? object) (= (w-pen/style object) 5)) nil)
               ((w-pen? object) (cons (w-colorref-pixel (w-pen/color object)) (max 1 (w-pen/width object))))
               (t (cons (w-color 0 0 0) 1)))))))

(defun w-dc-scale (dc)
  "The scale of DC's selected font: 1 for the stock fonts."
  (let ((font (w-object (w-dc/font dc)))) (if (w-font? font) (w-font/scale font) 1)))

(defun w-pixel-colorref (pixel)
  "The COLORREF #x00BBGGRR of the canvas PIXEL."
  (if (= (w-color 255 0 0) #xFF)
      (ldb (byte 24 0) pixel)
      (logior (ash (ldb (byte 8 0) pixel) 16) (ash (ldb (byte 8 8) pixel) 8) (ldb (byte 8 16) pixel))))

(define-win32 w-get-stock-object-call ("gdi32.dll" "GetStockObject") ((index :int))
  "The stock object INDEX: brushes 0-5 and DC_BRUSH 18, pens 6-8 and DC_PEN 19, fonts 10-17."
  (if (<= 0 index 31) (+ +w-stock-base+ (* 4 index)) 0))

(define-win32 w-select-object-call ("gdi32.dll" "SelectObject") (dc object)
  "Select a bitmap, brush, pen or font into DC and return the one it replaces; a region becomes DC's clip region
(a copy) and the result is its type."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (case (w-gdi-kind object)
          (:bitmap (prog1 (w-dc/bitmap target) (setf (w-dc/bitmap target) object)))
          (:brush (prog1 (w-dc/brush target) (setf (w-dc/brush target) object)))
          (:pen (prog1 (w-dc/pen target) (setf (w-dc/pen target) object)))
          (:font (prog1 (w-dc/font target) (setf (w-dc/font target) object)))
          (:region (w-set-clip target (copy-list (w-region/rects (w-object object)))))
          (t 0)))))

(define-win32 w-get-current-object ("gdi32.dll" "GetCurrentObject") (dc (type :uint))
  "The object of TYPE selected into DC: OBJ_PEN 1, OBJ_BRUSH 2, OBJ_FONT 6, OBJ_BITMAP 7."
  (let ((target (w-dc-of dc)))
    (if target
        (case type (1 (w-dc/pen target)) (2 (w-dc/brush target)) (6 (w-dc/font target)) (7 (w-dc/bitmap target)) (t 0))
        0)))

(define-win32 w-delete-object-call ("gdi32.dll" "DeleteObject") (object)
  "Free a bitmap, brush, pen, font or region; stock objects stay.  Whether OBJECT was a GDI object."
  (let ((kind (w-gdi-kind object)))
    (when (and kind (not (w-stock-index object)) (w-object object))
      (remhash object (w-gui/handles (current-w-gui))))
    (if kind 1 0)))

(define-win32 w-create-pen ("gdi32.dll" "CreatePen") ((style :int) (width :int) (color :uint))
  "A pen of STYLE, WIDTH (0: 1 pixel) and COLOR."
  (w-new-handle (make-w-pen style (max 1 width) (ldb (byte 24 0) color))))

(define-win32 w-create-pen-indirect ("gdi32.dll" "CreatePenIndirect") (logpen)
  "A pen from a LOGPEN: style, width (a POINT's x), COLORREF."
  (let ((b (w-read logpen 16)))
    (w-new-handle (make-w-pen (little-endian-u32 b 0) (max 1 (little-endian-u32 b 4)) (ldb (byte 24 0) (little-endian-u32 b 12))))))

(define-win32 w-create-hatch-brush ("gdi32.dll" "CreateHatchBrush") (nil (color :uint))
  "A brush of COLOR; its hatching is drawn solid."
  (w-new-handle (make-w-brush (ldb (byte 24 0) color))))

(define-win32 w-create-brush-indirect ("gdi32.dll" "CreateBrushIndirect") (logbrush)
  "A brush from a LOGBRUSH: BS_NULL (1) is the null brush, any other style a solid one of its color."
  (let ((b (w-read logbrush 8)))
    (if (= (little-endian-u32 b 0) 1)
        (+ +w-stock-base+ (* 4 5))
        (w-new-handle (make-w-brush (ldb (byte 24 0) (little-endian-u32 b 4)))))))

(define-win32 w-set-dc-brush-color ("gdi32.dll" "SetDCBrushColor") (dc (color :uint))
  "Set the color the stock DC_BRUSH paints with in DC; the one before."
  (let ((target (w-dc-of dc)))
    (if target (prog1 (w-dc/dc-brush-color target) (setf (w-dc/dc-brush-color target) (ldb (byte 24 0) color))) #xFFFFFFFF)))

(define-win32 w-set-dc-pen-color ("gdi32.dll" "SetDCPenColor") (dc (color :uint))
  "Set the color the stock DC_PEN draws with in DC; the one before."
  (let ((target (w-dc-of dc)))
    (if target (prog1 (w-dc/dc-pen-color target) (setf (w-dc/dc-pen-color target) (ldb (byte 24 0) color))) #xFFFFFFFF)))

;;; drawing

(defun w-span-painter (dc receiver)
  "Call RECEIVER with a function of (x1 y1 x2 y2 pixel) painting in DC (W-CALL-WITH-PAINTER), ignoring empty
rectangles."
  (w-call-with-painter dc (lambda (paint)
                            (funcall receiver (lambda (x1 y1 x2 y2 pixel)
                                                (when (and (< x1 x2) (< y1 y2)) (funcall paint x1 y1 x2 y2 pixel)))))))

(defun w-line-points (x0 y0 x1 y1 receiver)
  "Call RECEIVER with each point of the line from X0, Y0 to X1, Y1 but the last, as LineTo draws it (Bresenham)."
  (let ((dx (abs (- x1 x0))) (dy (- (abs (- y1 y0)))) (sx (if (< x0 x1) 1 -1)) (sy (if (< y0 y1) 1 -1)))
    (let next ((x x0) (y y0) (err (+ dx dy)))
      (unless (and (= x x1) (= y y1))
        (funcall receiver x y)
        (let ((e2 (* 2 err)))
          (next (if (>= e2 dy) (+ x sx) x) (if (<= e2 dx) (+ y sy) y)
                (+ err (if (>= e2 dy) dy 0) (if (<= e2 dx) dx 0))))))))

(defun w-draw-line (paint pen x0 y0 x1 y1)
  "Draw the line from X0, Y0 to X1, Y1 (its last point left out) with PAINT and PEN, (pixel . width)."
  (when pen
    (destructuring-bind (pixel . width) pen
      (let ((low (floor (1- width) 2)))
        (w-line-points x0 y0 x1 y1 (lambda (x y) (funcall paint (- x low) (- y low) (+ (- x low) width) (+ (- y low) width) pixel)))))))

(define-win32 w-move-to-ex ("gdi32.dll" "MoveToEx") (dc (x :int) (y :int) point)
  "Make X, Y DC's current position; the old one into the POINT at POINT unless it is 0."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (progn (unless (= point 0)
                 (w-put-u32 point (ldb (byte 32 0) (car (w-dc/position target))))
                 (w-put-u32 (+ point 4) (ldb (byte 32 0) (cdr (w-dc/position target)))))
               (setf (w-dc/position target) (cons x y))
               1))))

(define-win32 w-line-to ("gdi32.dll" "LineTo") (dc (x :int) (y :int))
  "Draw a line with DC's pen from its current position to X, Y, which becomes the current position."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (destructuring-bind (x0 . y0) (w-dc/position target)
          (w-span-painter target (lambda (paint) (w-draw-line paint (w-dc-pen target) x0 y0 x y)))
          (setf (w-dc/position target) (cons x y))
          1))))

(defun w-points (address count)
  "The COUNT POINTs at ADDRESS, as (x . y) conses."
  (let ((b (w-read address (* 8 count))))
    (let next ((k (1- count)) (points '()))
      (if (< k 0)
          points
          (next (1- k) (cons (cons (w-s32 (little-endian-u32 b (* 8 k))) (w-s32 (little-endian-u32 b (+ 4 (* 8 k))))) points))))))

(defun w-polyline (paint pen points closed?)
  "Draw lines through POINTS with PAINT and PEN, back to the first when CLOSED?; the last point too."
  (when (and pen points)
    (let ((path (if closed? (append points (list (first points))) points)))
      (mapc (lambda (from to) (w-draw-line paint pen (car from) (cdr from) (car to) (cdr to))) path (rest path))
      (let ((end (car (last path))))
        (w-draw-line paint pen (car end) (cdr end) (1+ (car end)) (cdr end))))))

(defun w-crossings (edges cy)
  "The x coordinates where EDGES, ((x1 . y1) . (x2 . y2)) each, cross the row CY, in order."
  (sort (mapcan (lambda (edge)
                  (destructuring-bind ((x1 . y1) . (x2 . y2)) edge
                    (and (or (and (<= y1 cy) (< cy y2)) (and (<= y2 cy) (< cy y1)))
                         (list (+ x1 (/ (* (- cy y1) (- x2 x1)) (- y2 y1)))))))
                edges)
        #'<))

(defun w-fill-polygon (paint pixel points)
  "Fill the polygon through POINTS with PAINT in PIXEL, by the alternate rule, at pixel centers."
  (when (and pixel (cddr points))
    (let* ((ys (mapcar #'cdr points)) (top (reduce #'min ys)) (bottom (reduce #'max ys))
           (edges (mapcar #'cons points (append (rest points) (list (first points))))))
      (do ((y top (1+ y))) ((>= y bottom))
        (let next ((xs (w-crossings edges (+ y 1/2))))
          (when (cdr xs)
            (funcall paint (ceiling (- (first xs) 1/2)) y (ceiling (- (second xs) 1/2)) (1+ y) pixel)
            (next (cddr xs))))))))

(define-win32 w-polyline-call ("gdi32.dll" "Polyline") (dc points (count :int))
  "Draw lines with DC's pen through the COUNT POINTs at POINTS."
  (let ((target (w-dc-of dc)))
    (if (and target (>= count 2))
        (let ((points (w-points points count)))
          (w-span-painter target (lambda (paint) (w-polyline paint (w-dc-pen target) points nil)))
          1)
        0)))

(define-win32 w-polygon ("gdi32.dll" "Polygon") (dc points (count :int))
  "Fill the polygon through the COUNT POINTs at POINTS with DC's brush and outline it with its pen."
  (let ((target (w-dc-of dc)))
    (if (and target (>= count 2))
        (let ((points (w-points points count)))
          (w-span-painter target (lambda (paint)
                                   (w-fill-polygon paint (w-dc-brush-pixel target) points)
                                   (w-polyline paint (w-dc-pen target) points t)))
          1)
        0)))

(define-win32 w-rectangle ("gdi32.dll" "Rectangle") (dc (left :int) (top :int) (right :int) (bottom :int))
  "Fill the rectangle with DC's brush and outline it with its pen, the right and bottom edges inside it."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (let ((pen (w-dc-pen target)) (brush (w-dc-brush-pixel target)))
          (w-span-painter
           target (lambda (paint)
                    (let ((w (if pen (cdr pen) 0)))
                      (when brush (funcall paint (+ left w) (+ top w) (- right w) (- bottom w) brush))
                      (when pen
                        (let ((pixel (car pen)))
                          (funcall paint left top right (+ top w) pixel)
                          (funcall paint left (- bottom w) right bottom pixel)
                          (funcall paint left top (+ left w) bottom pixel)
                          (funcall paint (- right w) top right bottom pixel))))))
          1))))

(defun w-ellipse-spans (left top right bottom)
  "The rows of the ellipse in LEFT TOP RIGHT BOTTOM, (y x1 . x2) each, from the top down."
  (let ((cx (/ (+ left right) 2)) (cy (/ (+ top bottom) 2)) (a (/ (- right left) 2)) (b (/ (- bottom top) 2)))
    (when (and (plusp a) (plusp b))
      (let next ((y (1- bottom)) (rows '()))
        (if (< y top)
            rows
            (let* ((dy (/ (- (+ y 1/2) cy) b)) (half (* a (sqrt (max 0 (- 1 (* dy dy)))))))
              (next (1- y) (cons (list* y (round (- cx half)) (round (+ cx half))) rows))))))))

(define-win32 w-ellipse ("gdi32.dll" "Ellipse") (dc (left :int) (top :int) (right :int) (bottom :int))
  "Fill the ellipse in the rectangle with DC's brush and outline it with its pen."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (let* ((pen (w-dc-pen target)) (brush (w-dc-brush-pixel target))
               (rows (coerce (w-ellipse-spans left top right bottom) 'vector)))
          (w-span-painter
           target (lambda (paint)
                    (dotimes (k (length rows))
                      (destructuring-bind (y x1 . x2) (aref rows k)
                        (when brush (funcall paint x1 y x2 (1+ y) brush))
                        (when pen
                          ;; the edge: from the row's end to the nearer of its neighbours' ends, each side
                          (let* ((up (and (> k 0) (aref rows (1- k))))
                                 (down (and (< (1+ k) (length rows)) (aref rows (1+ k))))
                                 (inner-left (if (and up down) (min (second up) (second down)) x2))
                                 (inner-right (if (and up down) (max (cddr up) (cddr down)) x1))
                                 (w (cdr pen)))
                            (funcall paint x1 y (max (+ x1 w) inner-left) (1+ y) (car pen))
                            (funcall paint (min (- x2 w) inner-right) y x2 (1+ y) (car pen))))))))
          1))))

(define-win32 w-set-pixel ("gdi32.dll" "SetPixel") (dc (x :int) (y :int) (color :uint))
  "Paint the pixel X, Y of DC in COLOR; the color painted."
  (let ((target (w-dc-of dc)))
    (if target
        (progn (w-span-painter target (lambda (paint) (funcall paint x y (1+ x) (1+ y) (w-colorref-pixel color))))
               (ldb (byte 24 0) color))
        #xFFFFFFFF)))

(define-win32 w-get-pixel ("gdi32.dll" "GetPixel") (dc (x :int) (y :int))
  "The COLORREF of the pixel X, Y of DC, or CLR_INVALID outside what it may draw on."
  (let ((target (w-dc-of dc)))
    (if (null target)
        #xFFFFFFFF
        (multiple-value-bind (pixels width height ox oy clip pieces) (w-dc-surface target)
          (declare (ignore height clip))
          (let ((sx (+ ox x)) (sy (+ oy y)))
            (if (some (lambda (r) (and (<= (first r) sx) (< sx (third r)) (<= (second r) sy) (< sy (fourth r)))) pieces)
                (let ((i (* 4 (+ (* sy width) sx))))
                  (w-pixel-colorref (logior (aref pixels i) (ash (aref pixels (+ i 1)) 8) (ash (aref pixels (+ i 2)) 16))))
                #xFFFFFFFF))))))

(define-win32 w-frame-rect ("user32.dll" "FrameRect") (dc rect brush)
  "Draw a one-pixel border inside the RECT at RECT of DC with BRUSH."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (destructuring-bind (x1 y1 x2 y2) (w-get-rect rect)
          (let ((pixel (w-brush-color brush)))
            (w-span-painter target (lambda (paint)
                                     (funcall paint x1 y1 x2 (1+ y1) pixel) (funcall paint x1 (1- y2) x2 y2 pixel)
                                     (funcall paint x1 y1 (1+ x1) y2 pixel) (funcall paint (1- x2) y1 x2 y2 pixel))))
          1))))

;;; fonts

(defun w-make-font (height weight)
  "A font's handle for the asked HEIGHT (negative: the character height; 0: the default) and WEIGHT."
  (let ((pixels (if (zerop height) 16 (abs height))))
    (w-new-handle (make-w-font (max 1 (round pixels 16)) pixels weight))))

(define-win32-both w-create-font ("gdi32.dll" ("CreateFontA") ("CreateFontW")) ((height :int) nil nil nil (weight :int))
  "A font as near the asked height as a whole multiple of the 8 by 16 font gets; the other arguments are taken."
  (w-make-font height weight))

(define-win32-both w-create-font-indirect ("gdi32.dll" ("CreateFontIndirectA") ("CreateFontIndirectW")) (logfont)
  "A font from a LOGFONT: its height and weight count."
  (let ((b (w-read logfont 20)))
    (w-make-font (w-s32 (little-endian-u32 b 0)) (little-endian-u32 b 16))))

(define-win32-both w-get-text-metrics ("gdi32.dll" ("GetTextMetricsA") ("GetTextMetricsW")) (dc metrics)
  "The TEXTMETRIC of DC's font: 16 by 8 pixels a character, times its scale, all of it ascent but a quarter."
  (let* ((target (w-dc-of dc)) (scale (if target (w-dc-scale target) 1))
         (font (and target (w-object (w-dc/font target)))))
    (w-write metrics (make-array (if wide? 60 56) :element-type '(unsigned-byte 8) :initial-element 0))
    (w-put-u32 metrics (* 16 scale))                                ; tmHeight
    (w-put-u32 (+ metrics 4) (* 12 scale))                          ; tmAscent
    (w-put-u32 (+ metrics 8) (* 4 scale))                           ; tmDescent
    (w-put-u32 (+ metrics 20) (* 8 scale))                          ; tmAveCharWidth
    (w-put-u32 (+ metrics 24) (* 8 scale))                          ; tmMaxCharWidth
    (w-put-u32 (+ metrics 28) (if (w-font? font) (w-font/weight font) 400)) ; tmWeight
    1))

;;; regions

(defun w-clean-rects (rects)
  "RECTS without the empty ones."
  (remove-if-not (lambda (r) (and (< (first r) (third r)) (< (second r) (fourth r)))) rects))

(defun w-region-type (rects)
  "The type of a region of RECTS: 1 NULLREGION, 2 SIMPLEREGION, 3 COMPLEXREGION."
  (let ((rects (w-clean-rects rects)))
    (cond ((null rects) 1) ((null (rest rects)) 2) (t 3))))

(defun w-combine-rects (left right mode)
  "The rectangles of LEFT and RIGHT combined by MODE: RGN_AND 1, RGN_OR 2, RGN_XOR 3, RGN_DIFF 4, RGN_COPY 5
(LEFT)."
  (w-clean-rects
   (case mode
     (1 (w-region-intersect left right))
     (2 (append left (w-region-subtract right left)))
     (3 (append (w-region-subtract left right) (w-region-subtract right left)))
     (4 (w-region-subtract left right))
     (t (copy-list left)))))

(defun w-region-of (handle)
  "The W-REGION of HANDLE, or NIL."
  (let ((object (w-object handle))) (and (w-region? object) object)))

(defun w-region-box (rects)
  "The bounding box of RECTS, or (0 0 0 0)."
  (let ((rects (w-clean-rects rects)))
    (if rects
        (list (reduce #'min rects :key #'first) (reduce #'min rects :key #'second)
              (reduce #'max rects :key #'third) (reduce #'max rects :key #'fourth))
        (list 0 0 0 0))))

(define-win32 w-create-rect-rgn ("gdi32.dll" "CreateRectRgn") ((left :int) (top :int) (right :int) (bottom :int))
  "A rectangular region."
  (w-new-handle (make-w-region (w-clean-rects (list (list left top right bottom))))))

(define-win32 w-create-rect-rgn-indirect ("gdi32.dll" "CreateRectRgnIndirect") (rect)
  "A rectangular region from the RECT at RECT."
  (w-new-handle (make-w-region (w-clean-rects (list (w-get-rect rect))))))

(define-win32 w-create-elliptic-rgn ("gdi32.dll" "CreateEllipticRgn") ((left :int) (top :int) (right :int) (bottom :int))
  "An elliptic region, one rectangle a row."
  (w-new-handle (make-w-region (mapcar (lambda (row) (destructuring-bind (y x1 . x2) row (list x1 y x2 (1+ y))))
                                       (w-ellipse-spans left top right bottom)))))

(define-win32 w-set-rect-rgn ("gdi32.dll" "SetRectRgn") (region (left :int) (top :int) (right :int) (bottom :int))
  "Make REGION the rectangle."
  (let ((object (w-region-of region)))
    (if object (progn (setf (w-region/rects object) (w-clean-rects (list (list left top right bottom)))) 1) 0)))

(define-win32 w-combine-rgn ("gdi32.dll" "CombineRgn") (destination left right (mode :int))
  "Set the region DESTINATION to LEFT and RIGHT combined by MODE; its type, 0 for an error."
  (let ((to (w-region-of destination)) (a (w-region-of left))
        (b (or (w-region-of right) (and (= mode 5) (make-w-region '())))))
    (if (and to a b (<= 1 mode 5))
        (w-region-type (setf (w-region/rects to) (w-combine-rects (w-region/rects a) (w-region/rects b) mode)))
        0)))

(define-win32 w-offset-rgn ("gdi32.dll" "OffsetRgn") (region (dx :int) (dy :int))
  "Move REGION by DX, DY; its type."
  (let ((object (w-region-of region)))
    (if object
        (w-region-type (setf (w-region/rects object)
                             (mapcar (lambda (r) (list (+ (first r) dx) (+ (second r) dy) (+ (third r) dx) (+ (fourth r) dy)))
                                     (w-region/rects object))))
        0)))

(define-win32 w-pt-in-region ("gdi32.dll" "PtInRegion") (region (x :int) (y :int))
  "Whether X, Y is in REGION."
  (let ((object (w-region-of region)))
    (if (and object (some (lambda (r) (and (<= (first r) x) (< x (third r)) (<= (second r) y) (< y (fourth r))))
                          (w-region/rects object)))
        1 0)))

(define-win32 w-rect-in-region ("gdi32.dll" "RectInRegion") (region rect)
  "Whether any of the RECT at RECT is in REGION."
  (let ((object (w-region-of region)))
    (if (and object (w-region-intersect (w-region/rects object) (w-clean-rects (list (w-get-rect rect))))) 1 0)))

(define-win32 w-equal-rgn ("gdi32.dll" "EqualRgn") (left right)
  "Whether the regions LEFT and RIGHT cover the same pixels."
  (let ((a (w-region-of left)) (b (w-region-of right)))
    (if (and a b (null (w-combine-rects (w-region/rects a) (w-region/rects b) 3))) 1 0)))

(define-win32 w-get-rgn-box ("gdi32.dll" "GetRgnBox") (region rect)
  "REGION's bounding box into the RECT at RECT; its type."
  (let ((object (w-region-of region)))
    (if object
        (progn (w-put-rect rect (w-region-box (w-region/rects object))) (w-region-type (w-region/rects object)))
        0)))

(defun w-fill-rects (dc rects pixel)
  "Fill RECTS of the W-DC DC with PIXEL."
  (w-span-painter dc (lambda (paint) (dolist (r rects) (funcall paint (first r) (second r) (third r) (fourth r) pixel)))))

(define-win32 w-fill-rgn ("gdi32.dll" "FillRgn") (dc region brush)
  "Fill REGION of DC with BRUSH."
  (let ((target (w-dc-of dc)) (object (w-region-of region)))
    (if (and target object) (progn (w-fill-rects target (w-region/rects object) (w-brush-color brush)) 1) 0)))

(define-win32 w-paint-rgn ("gdi32.dll" "PaintRgn") (dc region)
  "Fill REGION of DC with its selected brush."
  (let ((target (w-dc-of dc)) (object (w-region-of region)))
    (if (and target object)
        (let ((pixel (w-dc-brush-pixel target)))
          (when pixel (w-fill-rects target (w-region/rects object) pixel))
          1)
        0)))

(defun w-set-clip (dc rects)
  "Make RECTS DC's clip region, NIL meaning none (all of it); its type, 1 NULLREGION when RECTS are all empty."
  (setf (w-dc/clip dc) (and rects (or (w-clean-rects rects) (list (list 0 0 0 0)))))
  (if rects (w-region-type rects) 2))

(defun w-current-clip (dc)
  "DC's clip region's rectangles, all of the plane when it has none."
  (or (w-dc/clip dc) (list (list -100000 -100000 100000 100000))))

(define-win32 w-select-clip-rgn ("gdi32.dll" "SelectClipRgn") (dc region)
  "Make a copy of REGION DC's clip region, or none for 0; the region's type."
  (let ((target (w-dc-of dc)) (object (w-region-of region)))
    (cond ((null target) 0)
          ((= region 0) (w-set-clip target nil))
          (object (w-set-clip target (copy-list (w-region/rects object))))
          (t 0))))

(define-win32 w-ext-select-clip-rgn ("gdi32.dll" "ExtSelectClipRgn") (dc region (mode :int))
  "Combine DC's clip region with REGION by MODE (RGN_COPY with 0: none); its type."
  (let ((target (w-dc-of dc)) (object (w-region-of region)))
    (cond ((null target) 0)
          ((and (= mode 5) (= region 0)) (w-set-clip target nil))
          ((and object (<= 1 mode 5))
           (w-set-clip target (if (= mode 5)
                                  (copy-list (w-region/rects object))
                                  (w-combine-rects (w-current-clip target) (w-region/rects object) mode))))
          (t 0))))

(define-win32 w-intersect-clip-rect ("gdi32.dll" "IntersectClipRect") (dc (left :int) (top :int) (right :int) (bottom :int))
  "Narrow DC's clip region to the rectangle; its type."
  (let ((target (w-dc-of dc)))
    (if target (w-set-clip target (w-combine-rects (w-current-clip target) (list (list left top right bottom)) 1)) 0)))

(define-win32 w-exclude-clip-rect ("gdi32.dll" "ExcludeClipRect") (dc (left :int) (top :int) (right :int) (bottom :int))
  "Take the rectangle out of DC's clip region; its type."
  (let ((target (w-dc-of dc)))
    (if target (w-set-clip target (w-combine-rects (w-current-clip target) (list (list left top right bottom)) 4)) 0)))

(define-win32 w-get-clip-box ("gdi32.dll" "GetClipBox") (dc rect)
  "The bounding box of what DC may draw on, in its coordinates; the type of that area."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (multiple-value-bind (pixels width height ox oy clip pieces) (w-dc-surface target)
          (declare (ignore pixels width height clip))
          (let ((rects (mapcar (lambda (r) (list (- (first r) ox) (- (second r) oy) (- (third r) ox) (- (fourth r) oy))) pieces)))
            (w-put-rect rect (w-region-box rects))
            (w-region-type rects))))))
