;;; -*- mode: lisp; -*-
;;;; GDI drawing for Win32 programs (D158): solid brushes and system colors, a device context's text color,
;;;; background color and mode, FillRect, TextOut, DrawText and GetTextExtentPoint32.  A window DC draws on the
;;;; screen within the pieces its client area may draw on (win32-screen.lisp W-VISIBLE-PIECES: clipped to its
;;;; ancestors, and by WS_CLIPCHILDREN, WS_CLIPSIBLINGS and the top-level windows above it); a memory DC on its
;;;; bitmap.  Text is the kernel's 8 by 16 font, as everywhere in the GUI, at a font's whole multiple of it.  D159:
;;;; pens, lines, rectangles, ellipses, polygons and pixels; fonts (a size), stock objects of every kind and
;;;; SelectObject over them; regions, as lists of rectangles, and a DC's clip region.

(in-package "DJOS-SYSTEM")

;;; Pen styles
(defconstant +w-ps-geometric+ #x10000 "PS_GEOMETRIC.")

(defun w-counted-text (address count wide?)
  "The text at ADDRESS: COUNT characters, or up to the NUL when COUNT is -1; UTF-16 when WIDE?, else narrow, COUNT its bytes (W-NARROW-TEXT)."
  (cond ((= address 0) "")
        ((= count -1) (or (w-window-text address wide?) ""))
        (wide? (let ((b (w-read address (* 2 count))) (s (make-string count)))
                 (dotimes (k count s)
                   (setf (char s k) (code-char (logior (aref b (* 2 k)) (ash (aref b (1+ (* 2 k))) 8)))))))
        ((= count 0) "")
        (t (w-narrow-text (w-read address count)))))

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

;;; ---- D159: stock objects, pens, fonts, regions and SelectObject

(defstruct (w-pen (:conc-name w-pen/) (:predicate w-pen?) (:constructor make-w-pen (style width color &optional dashes))
                  (:copier nil))
  "A pen: its STYLE (PS_SOLID 0 ... PS_NULL 5, PS_INSIDEFRAME 6, PS_USERSTYLE 7, PS_ALTERNATE 8; D160: the end cap
bits #xF00, the join bits #xF000 and PS_GEOMETRIC #x10000 too), WIDTH in pixels, COLORREF and PS_USERSTYLE's
DASHES, lengths on and off."
  (style 0 :read-only t) (width 1 :read-only t) (color 0 :read-only t) (dashes nil :read-only t))

(defstruct (w-stroke (:conc-name w-stroke/) (:constructor make-w-stroke (pixel width dashes cap join geometric? inside?))
                     (:copier nil))
  "How a pen draws (D160): its PIXEL, WIDTH, DASHES (lengths on and off in pixels, NIL: solid), CAP (:round
:square :flat) and JOIN (:round :bevel :miter) of a GEOMETRIC? pen (a cosmetic one is a pixel wide), and INSIDE? for
PS_INSIDEFRAME."
  (pixel 0 :read-only t) (width 1 :read-only t) (dashes nil :read-only t) (cap :round :read-only t)
  (join :round :read-only t) (geometric? nil :read-only t) (inside? nil :read-only t))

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

(defun w-pen-stroke (pen)
  "How the W-PEN PEN draws, a W-STROKE, or NIL for PS_NULL."
  (let* ((style (w-pen/style pen)) (kind (logand style 15)) (width (max 1 (w-pen/width pen)))
         (geometric? (or (logtest style +w-ps-geometric+) (> width 1)))
         (scale (if (logtest style +w-ps-geometric+) width 1)))
    (unless (= kind 5)
      (make-w-stroke (w-colorref-pixel (w-pen/color pen)) (if geometric? width 1)
                     ;; CreatePen's wide pens are solid; ExtCreatePen's geometric ones dash, the dashes as long as wide
                     (and (or (= width 1) (logtest style +w-ps-geometric+))
                          (case kind
                            (1 (if (logtest style +w-ps-geometric+) (list (* 3 scale) scale) '(18 6)))
                            (2 (if (logtest style +w-ps-geometric+) (list scale scale) '(3 3)))
                            (3 (if (logtest style +w-ps-geometric+) (list (* 3 scale) scale scale scale) '(9 6 3 6)))
                            (4 (if (logtest style +w-ps-geometric+) (list (* 3 scale) scale scale scale scale scale) '(9 3 3 3 3 3)))
                            (7 (w-pen/dashes pen))
                            (8 '(1 1))
                            (t nil)))
                     (case (logand style #xF00) (#x100 :square) (#x200 :flat) (t :round))
                     (case (logand style #xF000) (#x1000 :bevel) (#x2000 :miter) (t :round))
                     geometric? (= kind 6)))))

(defun w-dc-pen (dc)
  "DC's selected pen as a W-STROKE, or NIL for the null pen."
  (let* ((pen (w-dc/pen dc)) (index (w-stock-index pen)) (object (w-object pen)))
    (flet ((plain (pixel) (make-w-stroke pixel 1 nil :round :round nil nil)))
      (case index
        (6 (plain (w-color 255 255 255)))
        (8 nil)
        (19 (plain (w-colorref-pixel (w-dc/dc-pen-color dc))))
        (t (if (w-pen? object) (w-pen-stroke object) (plain (w-color 0 0 0))))))))

(defun w-dc-gap-pixel (dc)
  "The pixel a cosmetic pen's dashes leave between them on DC: the background color when its mode is OPAQUE, else
NIL (untouched)."
  (and (= (w-dc/background-mode dc) 2) (w-colorref-pixel (w-dc/background-color dc))))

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

(define-win32 w-ext-create-pen ("gdi32.dll" "ExtCreatePen") ((style :uint) (width :uint) logbrush (count :uint) dashes)
  "A pen of STYLE (PS_GEOMETRIC with its end cap and join, or PS_COSMETIC, a pixel wide), WIDTH and the LOGBRUSH's
color (BS_NULL: the null pen); PS_USERSTYLE's COUNT lengths on and off at DASHES."
  (let ((b (w-read logbrush 8)))
    (if (= (little-endian-u32 b 0) 1)
        (+ +w-stock-base+ (* 4 8))
        (w-new-handle (make-w-pen style (if (logtest style +w-ps-geometric+) (max 1 width) 1) (ldb (byte 24 0) (little-endian-u32 b 4))
                                  (and (= (logand style 15) 7) (plusp count)
                                       (let ((d (w-read dashes (* 4 count))))
                                         (map-range 0 count
                                           (lambda (k) (max 1 (little-endian-u32 d (* 4 k))))))))))))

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

(defun w-disc (paint pixel cx cy radius)
  "Fill the disc of RADIUS around CX, CY with PAINT in PIXEL, at pixel centers."
  (do ((y (floor (- cy radius)) (1+ y))) ((>= y (ceiling (+ cy radius))))
    (let ((dy (- (+ y 1/2) cy)))
      (when (< (abs dy) radius)
        (let ((half (sqrt (- (* radius radius) (* dy dy)))))
          (funcall paint (ceiling (- cx half 1/2)) y (ceiling (- (+ cx half) 1/2)) (1+ y) pixel))))))

(defun w-path-length (a b)
  "The distance between the points A and B, (x . y) each."
  (sqrt (+ (expt (- (car b) (car a)) 2) (expt (- (cdr b) (cdr a)) 2))))

(defun w-dash-pieces (points dashes)
  "The parts of the path through POINTS that the DASHES (lengths on and off, repeated) draw: a list of paths."
  (let ((pieces '()) (current '()) (k 0) (left (first dashes)) (on? t))
    (flet ((at (a b u) (cons (+ (car a) (* u (- (car b) (car a)))) (+ (cdr a) (* u (- (cdr b) (cdr a)))))))
      (when on? (push (first points) current))
      (mapc (lambda (a b)
              (let ((length (w-path-length a b)) (done 0))
                (let next ()
                  (when (> (- length done) left)
                    (let ((point (at a b (if (zerop length) 0 (/ (+ done left) length)))))
                      (incf done left)
                      (if on?
                          (progn (push point current) (push (reverse current) pieces) (setq current '()))
                          (setq current (list point)))
                      (setq on? (not on?) k (mod (1+ k) (length dashes)) left (nth k dashes)))
                    (next)))
                (decf left (- length done))
                (when on? (push b current))))
            points (rest points))
      (when (and on? (cdr current)) (push (reverse current) pieces)))
    (reverse pieces)))

(defun w-thick-path (paint stroke points closed?)
  "Draw the geometric STROKE along POINTS ((x . y), CLOSED? back to the first) with PAINT: each segment a band as
wide as the pen, its joins and, at an open path's ends, its caps."
  (let* ((pixel (w-stroke/pixel stroke)) (half (/ (w-stroke/width stroke) 2))
         (path (remove-duplicates points :test #'equal :from-end t))
         (path (if (and closed? (cddr path)) (append path (list (first path))) path)))
    (flet ((normal (a b)
             (let ((length (w-path-length a b)))
               (if (zerop length) (cons 0 0) (cons (* half (/ (- (cdr a) (cdr b)) length)) (* half (/ (- (car b) (car a)) length))))))
           (plus (p v &optional (k 1)) (cons (+ (car p) (* k (car v))) (+ (cdr p) (* k (cdr v))))))
      (cond ((null (rest path))
             (when (eq (w-stroke/cap stroke) :round) (w-disc paint pixel (car (first path)) (cdr (first path)) half)))
            (t
             (let* ((count (length path))
                    (ends (lambda (k a b)
                            ;; a square cap lengthens an open path's first and last segment
                            (if (and (not closed?) (eq (w-stroke/cap stroke) :square))
                                (let* ((length (max 1e-9 (w-path-length a b)))
                                       (d (cons (* half (/ (- (car b) (car a)) length)) (* half (/ (- (cdr b) (cdr a)) length)))))
                                  (values (if (= k 0) (plus a d -1) a) (if (= k (- count 2)) (plus b d) b)))
                                (values a b)))))
               (mapc (lambda (k a b)
                       (multiple-value-bind (from to) (funcall ends k a b)
                         (let ((n (normal a b)))
                           (w-fill-polygon paint pixel (list (plus from n) (plus to n) (plus to n -1) (plus from n -1))))))
                     (map-range 0 (1- count) #'identity)
                     path
                     (rest path))
               ;; joins at the inner points, and where a closed path meets itself
               (let ((joins (if closed? (cons (cons (car (last path 2)) (cons (first path) (second path))) '()) '())))
                 (mapc (lambda (a v b) (push (cons a (cons v b)) joins)) path (rest path) (rest (rest path)))
                 (dolist (join joins)
                   (destructuring-bind (a v . b) join
                     (let ((n1 (normal a v)) (n2 (normal v b)))
                       (case (w-stroke/join stroke)
                         (:round (w-disc paint pixel (car v) (cdr v) half))
                         (t (let* ((sum (plus n1 n2)) (cosine (/ (+ (* (car n1) (car n2)) (* (cdr n1) (cdr n2))) (* half half)))
                                   (miter (and (eq (w-stroke/join stroke) :miter) (> (+ 1 cosine) 1e-6)
                                               (let ((m (cons (/ (car sum) (+ 1 cosine)) (/ (cdr sum) (+ 1 cosine)))))
                                                 (and (<= (sqrt (+ (expt (car m) 2) (expt (cdr m) 2))) (* 10 half)) m)))))
                              (dolist (side '(1 -1))
                                (w-fill-polygon paint pixel (if miter
                                                                (list v (plus v n1 side) (plus v miter side) (plus v n2 side))
                                                                (list v (plus v n1 side) (plus v n2 side))))))))))))
               (unless closed?
                 (when (eq (w-stroke/cap stroke) :round)
                   (w-disc paint pixel (car (first path)) (cdr (first path)) half)
                   (w-disc paint pixel (car (car (last path))) (cdr (car (last path))) half)))))))))

(defun w-thin-path (paint stroke points closed? gap)
  "Draw the cosmetic STROKE along POINTS (rounded to pixels, CLOSED? back to the first) with PAINT, pixel by pixel as
LineTo does, the last point left out; its dashes continue from segment to segment, and between them GAP's pixel
when it is not NIL."
  (let* ((pixel (w-stroke/pixel stroke)) (dashes (w-stroke/dashes stroke))
         (path (mapcar (lambda (p) (cons (round (car p)) (round (cdr p)))) points))
         (path (if closed? (append path (list (first path))) path))
         (k 0) (left (if dashes (first dashes) 0)) (on? t))
    (mapc (lambda (a b)
            (w-line-points (car a) (cdr a) (car b) (cdr b)
                           (lambda (x y)
                             (cond (on? (funcall paint x y (1+ x) (1+ y) pixel))
                                   (gap (funcall paint x y (1+ x) (1+ y) gap)))
                             (when dashes
                               (when (<= (decf left) 0)
                                 (setq on? (not on?) k (mod (1+ k) (length dashes)) left (nth k dashes)))))))
          path (rest path))))

(defun w-stroke-path (paint stroke points closed? &optional gap)
  "Draw the path through POINTS ((x . y) each, CLOSED? or not) with the W-STROKE STROKE (NIL: nothing) and PAINT; a
cosmetic pen's dash gaps in GAP's pixel (NIL: untouched)."
  (when (and stroke points)
    (cond ((not (w-stroke/geometric? stroke)) (w-thin-path paint stroke points closed? gap))
          ((w-stroke/dashes stroke)
           (dolist (piece (w-dash-pieces (if closed? (append points (list (first points))) points) (w-stroke/dashes stroke)))
             (w-thick-path paint stroke piece nil)))
          (t (w-thick-path paint stroke points closed?)))))

(defun w-draw-line (paint pen x0 y0 x1 y1 &optional gap)
  "Draw the line from X0, Y0 to X1, Y1 (a cosmetic pen leaving its last point out) with PAINT and the W-STROKE PEN."
  (w-stroke-path paint pen (list (cons x0 y0) (cons x1 y1)) nil gap))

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
          (w-span-painter target (lambda (paint) (w-draw-line paint (w-dc-pen target) x0 y0 x y (w-dc-gap-pixel target))))
          (setf (w-dc/position target) (cons x y))
          1))))

(defun w-points (address count)
  "The COUNT POINTs at ADDRESS, as (x . y) conses."
  (let ((b (w-read address (* 8 count))))
    (let next ((k (1- count)) (points '()))
      (if (< k 0)
          points
          (next (1- k) (cons (cons (w-s32 (little-endian-u32 b (* 8 k))) (w-s32 (little-endian-u32 b (+ 4 (* 8 k))))) points))))))

(defun w-polyline (paint pen points closed? &optional gap)
  "Draw lines through POINTS with PAINT and the W-STROKE PEN, back to the first when CLOSED?."
  (w-stroke-path paint pen points closed? gap))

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
    (let* ((ys (mapcar #'cdr points)) (top (floor (fold-left #'min (first ys) (rest ys))))
           (bottom (ceiling (fold-left #'max (first ys) (rest ys))))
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
          (w-span-painter target (lambda (paint) (w-polyline paint (w-dc-pen target) points nil (w-dc-gap-pixel target))))
          1)
        0)))

(define-win32 w-polygon ("gdi32.dll" "Polygon") (dc points (count :int))
  "Fill the polygon through the COUNT POINTs at POINTS with DC's brush and outline it with its pen."
  (let ((target (w-dc-of dc)))
    (if (and target (>= count 2))
        (let ((points (w-points points count)))
          (w-span-painter target (lambda (paint)
                                   (w-fill-polygon paint (w-dc-brush-pixel target) points)
                                   (w-polyline paint (w-dc-pen target) points t (w-dc-gap-pixel target))))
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
                    (cond ((null pen)                                      ; a pixel less each way without a pen
                           (when brush (funcall paint left top (1- right) (1- bottom) brush)))
                          ((or (w-stroke/inside? pen) (and (null (w-stroke/dashes pen)) (not (w-stroke/geometric? pen))))
                           ;; a solid thin pen, or PS_INSIDEFRAME: the outline inside the rectangle
                           (let ((w (w-stroke/width pen)) (pixel (w-stroke/pixel pen)))
                             (when brush (funcall paint (+ left w) (+ top w) (- right w) (- bottom w) brush))
                             (funcall paint left top right (+ top w) pixel)
                             (funcall paint left (- bottom w) right bottom pixel)
                             (funcall paint left top (+ left w) bottom pixel)
                             (funcall paint (- right w) top right bottom pixel)))
                          (t
                           ;; dashes, or a wide pen centred on the edges (D160)
                           (when brush (funcall paint (1+ left) (1+ top) (1- right) (1- bottom) brush))
                           (w-stroke-path paint pen (list (cons left top) (cons (1- right) top) (cons (1- right) (1- bottom)) (cons left (1- bottom)))
                                          t (w-dc-gap-pixel target))))))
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
                        (when (and pen (not (w-stroke/dashes pen)))
                          ;; the edge: from the row's end to the nearer of its neighbours' ends, each side
                          (let* ((up (and (> k 0) (aref rows (1- k))))
                                 (down (and (< (1+ k) (length rows)) (aref rows (1+ k))))
                                 (inner-left (if (and up down) (min (second up) (second down)) x2))
                                 (inner-right (if (and up down) (max (cddr up) (cddr down)) x1))
                                 (w (w-stroke/width pen)))
                            (funcall paint x1 y (max (+ x1 w) inner-left) (1+ y) (w-stroke/pixel pen))
                            (funcall paint (min (- x2 w) inner-right) y x2 (1+ y) (w-stroke/pixel pen))))))
                    ;; a dashed outline follows the ellipse (D160)
                    (when (and pen (w-stroke/dashes pen))
                      (w-stroke-path paint pen (w-arc-points left top right bottom 0 0 0 0 nil) t (w-dc-gap-pixel target)))))
          1))))

;;; arcs (D160)

(defun w-arc-points (left top right bottom xs ys xe ye clockwise?)
  "The points of the ellipse in LEFT TOP RIGHT BOTTOM from where the ray from its center through XS, YS meets it to
where the one through XE, YE does, counterclockwise on the screen (CLOCKWISE? the other way); all of it when the
two rays are one.  A list of (x . y), about two pixels apart."
  (let* ((cx (/ (+ left right -1) 2.0)) (cy (/ (+ top bottom -1) 2.0))
         (a (max 0.5 (/ (- right left 1) 2.0))) (b (max 0.5 (/ (- bottom top 1) 2.0)))
         (start (atan (- cy ys) (- xs cx))) (end (atan (- cy ye) (- xe cx)))
         (two-pi (* 2 pi))
         (sweep (let ((d (mod (if clockwise? (- start end) (- end start)) two-pi))) (if (< d 1e-9) two-pi d)))
         (steps (max 4 (ceiling (* sweep (max a b)) 2))))
    (map-range 0 (1+ steps)
      (lambda (k)
        (let* ((phi (+ start (* (if clockwise? -1 1) sweep (/ k steps))))
               (c (cos phi)) (s (sin phi))
               (r (/ (* a b) (sqrt (+ (expt (* b c) 2) (expt (* a s) 2))))))
          (cons (+ cx (* r c)) (- cy (* r s))))))))

(defun w-arc-call (dc left top right bottom xs ys xe ye kind)
  "Draw the arc of DC's ellipse in LEFT TOP RIGHT BOTTOM from the ray through XS, YS to the one through XE, YE in
DC's arc direction: KIND :ARC its pen only, :ARCTO a line from the current position to it first and the current
position at its end, :PIE and :CHORD filled with DC's brush (the pie to the center) and outlined."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (let* ((pen (w-dc-pen target)) (brush (w-dc-brush-pixel target)) (gap (w-dc-gap-pixel target))
               (points (w-arc-points left top right bottom xs ys xe ye (= (w-dc/arc-direction target) 2)))
               (center (cons (/ (+ left right -1) 2.0) (/ (+ top bottom -1) 2.0))))
          (w-span-painter
           target (lambda (paint)
                    (case kind
                      (:arc (w-stroke-path paint pen points nil gap))
                      (:arcto (w-stroke-path paint pen (cons (w-dc/position target) points) nil gap))
                      (:pie (w-fill-polygon paint brush (cons center points))
                       (w-stroke-path paint pen (cons center points) t gap))
                      (:chord (w-fill-polygon paint brush points)
                       (w-stroke-path paint pen points t gap)))))
          (when (eq kind :arcto)
            (let ((end (car (last points)))) (setf (w-dc/position target) (cons (round (car end)) (round (cdr end))))))
          1))))

(define-win32 w-arc ("gdi32.dll" "Arc") (dc (left :int) (top :int) (right :int) (bottom :int) (xs :int) (ys :int) (xe :int) (ye :int))
  "Draw an elliptic arc with DC's pen."
  (w-arc-call dc left top right bottom xs ys xe ye :arc))

(define-win32 w-arc-to ("gdi32.dll" "ArcTo") (dc (left :int) (top :int) (right :int) (bottom :int) (xs :int) (ys :int) (xe :int) (ye :int))
  "Draw a line from the current position to an elliptic arc's start, then the arc; the current position goes to its
end."
  (w-arc-call dc left top right bottom xs ys xe ye :arcto))

(define-win32 w-pie ("gdi32.dll" "Pie") (dc (left :int) (top :int) (right :int) (bottom :int) (xs :int) (ys :int) (xe :int) (ye :int))
  "Draw a pie wedge: filled with DC's brush, outlined with its pen."
  (w-arc-call dc left top right bottom xs ys xe ye :pie))

(define-win32 w-chord ("gdi32.dll" "Chord") (dc (left :int) (top :int) (right :int) (bottom :int) (xs :int) (ys :int) (xe :int) (ye :int))
  "Draw a chord, an arc closed by a line: filled with DC's brush, outlined with its pen."
  (w-arc-call dc left top right bottom xs ys xe ye :chord))

(define-win32 w-set-arc-direction ("gdi32.dll" "SetArcDirection") (dc (direction :int))
  "Set the direction DC's arcs go in, AD_COUNTERCLOCKWISE 1 or AD_CLOCKWISE 2; the one before."
  (let ((target (w-dc-of dc)))
    (if (and target (member direction '(1 2))) (prog1 (w-dc/arc-direction target) (setf (w-dc/arc-direction target) direction)) 0)))

(define-win32 w-get-arc-direction ("gdi32.dll" "GetArcDirection") (dc)
  "The direction DC's arcs go in."
  (let ((target (w-dc-of dc))) (if target (w-dc/arc-direction target) 0)))

(define-win32 w-round-rect ("gdi32.dll" "RoundRect") (dc (left :int) (top :int) (right :int) (bottom :int) (width :int) (height :int))
  "Draw a rectangle with rounded corners, the corners quarters of a WIDTH by HEIGHT ellipse: filled with DC's brush,
outlined with its pen."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (let* ((pen (w-dc-pen target)) (brush (w-dc-brush-pixel target))
               (w (min (- right left) (max 2 width))) (h (min (- bottom top) (max 2 height)))
               (points (flet ((quarter (x1 y1 from-x from-y to-x to-y)
                                (butlast (w-arc-points x1 y1 (+ x1 w) (+ y1 h) from-x from-y to-x to-y nil))))
                         (append (quarter (- right w) top right 0 (- right w) -100)            ; top right: 0 to 90 degrees
                                 (quarter left top (+ left 1000) 0 left 1000)                   ; top left: 90 to 180
                                 (quarter left (- bottom h) -1000 bottom left 10000)            ; bottom left: 180 to 270
                                 (quarter (- right w) (- bottom h) right 10000 10000 (- bottom 1))))))
          (w-span-painter target (lambda (paint)
                                   (w-fill-polygon paint brush points)
                                   (w-stroke-path paint pen points t (w-dc-gap-pixel target))))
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
        (fold-left (lambda (box rect)
                     (destructuring-bind (x1 y1 x2 y2) box
                       (list (min x1 (first rect)) (min y1 (second rect)) (max x2 (third rect)) (max y2 (fourth rect)))))
                   (first rects) (rest rects))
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
