;;; -*- mode: lisp; -*-
;;;; Hinting and rasterizing outlines for Win32 programs' fonts (D161, D162; split from win32-fonts.lisp): the
;;;; autohinter for outlines without instructions (TT-HINT: horizontal edges and stems on whole pixels), coverage
;;;; with antialiasing (TT-RASTERIZE), and pixels by their centers with dropout control and stubs for text without
;;;; antialiasing (TT-RASTERIZE-CENTERS).

(in-package "DJOS-SYSTEM")

;;; ---- hinting (D161)

(defun tt-hint (face contours scale)
  "A function of a font-unit height giving its height in pixels above the baseline (SCALE pixels a unit) with
CONTOURS' horizontal edges on whole pixels: each stem (an edge with ink above it and the nearest edge with ink
below it over it, closer than a quarter of the em) keeps its thickness rounded (at least a pixel) and sits on its
bottom edge rounded, or hangs from its top edge rounded when only that one is at the x-height or cap height; every
other edge is rounded; between edges heights are interpolated, outside them moved with the nearest.  As GDI hints
grayscale text: up and down only."
  (let* ((units (tt-face/units face))
         (top-sign (if (eq (tt-face/kind face) :cff) -1 1))
         (edges '()))
    ;; edges: (height ink-below? left right) of every horizontal piece of the outline
    (dolist (contour contours)
      (let* ((points (coerce contour 'vector)) (n (length points)))
        (dotimes (k n)
          (let ((p (aref points k)) (q (aref points (mod (1+ k) n))))
            (when (and (= (second p) (second q)) (/= (first p) (first q)))
              (push (list (second p) (plusp (* top-sign (- (first q) (first p)))) (min (first p) (first q)) (max (first p) (first q)))
                    edges))))))
    (let ((controls '())
          (blues (remove-if-not (lambda (b) (and b (plusp b))) (list (tt-face/x-height face) (tt-face/cap-height face)))))
      (flet ((blue? (y) (some (lambda (b) (<= (abs (- y b)) (* units 0.025))) blues))
             (control (y pixels) (push (cons y pixels) controls)))
        ;; stems
        (dolist (bottom (remove-if #'second edges))
          (let ((top (first (sort (remove-if-not (lambda (e) (and (second e) (> (first e) (first bottom))
                                                                  (<= (- (first e) (first bottom)) (* units 0.25))
                                                                  (< (third e) (fourth bottom)) (< (third bottom) (fourth e))))
                                                 edges)
                                  #'< :key #'first))))
            (when top
              (let ((thickness (max 1 (round (* scale (- (first top) (first bottom)))))))
                (if (and (blue? (first top)) (not (blue? (first bottom))))
                    (let ((at (round (* scale (first top))))) (control (first top) at) (control (first bottom) (- at thickness)))
                    (let ((at (round (* scale (first bottom))))) (control (first bottom) at) (control (first top) (+ at thickness))))))))
        (dolist (e edges)
          (unless (assoc (first e) controls :test #'=) (control (first e) (round (* scale (first e)))))))
      ;; in order, each height once, the pixels never going down
      (let ((kept '()))
        (dolist (c (sort controls #'< :key #'car))
          (when (or (null kept) (and (> (car c) (car (first kept))) (>= (cdr c) (cdr (first kept)))))
            (push c kept)))
        (let ((points (coerce (reverse kept) 'vector)))
          (if (zerop (length points))
              (lambda (y) (* scale y))
              (let ((n (length points)))
                (lambda (y)
                  (let ((first (aref points 0)) (last (aref points (1- n))))
                    (cond ((<= y (car first)) (+ (cdr first) (* scale (- y (car first)))))
                          ((>= y (car last)) (+ (cdr last) (* scale (- y (car last)))))
                          (t (do ((k 1 (1+ k))) ((>= (car (aref points k)) y)
                                                 (let ((a (aref points (1- k))) (b (aref points k)))
                                                   (+ (cdr a) (* (- y (car a)) (/ (- (cdr b) (cdr a)) (- (car b) (car a)))))))))))))))))))

(defun tt-spans (edges at vertical?)
  "The spans inside EDGES by the nonzero rule along the row whose center is at y = AT, or with VERTICAL? the column
at x = AT: a list of (from to edge edge), in order, each with the edges it starts and ends at.  An edge is
(x0 y0 x1 y1 polygon index), POLYGON a vector of (x . y) points and INDEX its first point's."
  (let ((crossings (sort (mapcan (lambda (edge)
                                   (destructuring-bind (x0 y0 x1 y1 &rest more) edge
                                     (declare (ignore more))
                                     (when vertical? (rotatef x0 y0) (rotatef x1 y1))
                                     (cond ((and (<= y0 at) (< at y1)) (list (list (+ x0 (* (- at y0) (/ (- x1 x0) (- y1 y0)))) 1 edge)))
                                           ((and (<= y1 at) (< at y0)) (list (list (+ x0 (* (- at y0) (/ (- x1 x0) (- y1 y0)))) -1 edge)))
                                           (t '()))))
                                 edges)
                         #'< :key #'first)))
    (let next ((crossings crossings) (winding 0) (from nil) (spans '()))
      (if (null crossings)
          (nreverse spans)
          (destructuring-bind (x direction edge) (first crossings)
            (let ((w (+ winding direction)))
              (next (rest crossings) w (if (and (= winding 0) (/= w 0)) (list x edge) from)
                    (if (and (/= winding 0) (= w 0)) (cons (list (first from) x (second from) edge) spans) spans))))))))

(defun tt-stub? (span at vertical?)
  "Whether SPAN (TT-SPANS's, along the scan line at AT) is a stub: the outline joining its two edges turns back
within a pixel of the scan line, on one side of it, so the span is the tip of a stroke and not a stroke the line
crosses, and stays within half a pixel of the span along the line (a stroke's end, not a stroke running on beside
it, D164), or within the span itself when it turns back less than half a pixel past the line (D165: GDI lights a
pixel for a short tip that leans past the span); unless the tip goes more than half a pixel past the line and the span is half a pixel wide (FreeType's
reading of dropout control's stub rule)."
  (destructuring-bind (from to a b) span
    (and (eq (fifth a) (fifth b))
         (let* ((polygon (fifth a)) (n (length polygon)))
           (flet ((turns-back? (start end)
                    ;; the points from START to END (indexes, going forward) all on one side of the line, within a pixel
                    (let ((reach 0) (side 0) (low from) (high to))
                      (do ((k start (mod (1+ k) n)) (steps 0 (1+ steps)))
                          ((or (= steps n) (= k (mod (1+ end) n)))
                           (and (< steps n) (plusp reach) (< reach 1)
                                (not (and (> reach 0.5) (>= (- to from) 0.5)))
                                (let ((slack (if (< reach 0.5) 0.01 0.5)))
                                  (and (>= low (- from slack)) (<= high (+ to slack))))))
                        (let* ((p (aref polygon k)) (d (- (if vertical? (car p) (cdr p)) at)) (along (if vertical? (cdr p) (car p))))
                          (setq low (min low along) high (max high along))
                          (cond ((zerop d))
                                ((and (/= side 0) (/= side (signum d))) (return nil))
                                (t (setq side (signum d) reach (max reach (abs d))))))))))
             (or (turns-back? (mod (1+ (sixth a)) n) (sixth b))
                 (turns-back? (mod (1+ (sixth b)) n) (sixth a))))))))

(defun tt-rasterize-centers (polygons width height &optional dropout)
  "POLYGONS (as TT-RASTERIZE takes them) as a WIDTH by HEIGHT bitmap of opacities 0 or 255: a pixel is on when its
center is inside, by the nonzero rule, as TrueType's scan converter decides (D162).  With DROPOUT, a SCANTYPE rule
(D163), a span inside along a row or a column that holds no pixel center (a dropout) lights a pixel, so thin
strokes do not vanish: the simple rules (0, 1) the one before it.  The smart ones (4, 5) light nothing when either
pixel is on already; else the one that joins the ink of the lines beside it, in its own column (or row) first,
then diagonally, and when both or neither do, the one whose center is nearest the span's middle, as GDI does (D164:
a thin stroke follows the stroke it meets).  The rows are done top down after every row's own pixels, then the
columns from the left.  Rules 1 and 5 leave stubs (TT-STUB?) alone."
  (let* ((polygons (mapcar (lambda (polygon) (coerce polygon 'vector)) polygons))
         (edges (mapcan (lambda (polygon)
                          (let ((n (length polygon)))
                            (map-range 0 n
                              (lambda (k)
                                (let ((p (aref polygon k)) (q (aref polygon (mod (1+ k) n))))
                                  (list (car p) (cdr p) (car q) (cdr q) polygon k))))))
                        polygons))
         (alpha (make-array (* width height) :element-type '(unsigned-byte 8) :initial-element 0))
         (row-spans (make-array height)))
    (labels ((on? (x y) (and (< -1 x width) (< -1 y height) (= (aref alpha (+ x (* y width))) 255)))
             (at? (along line vertical?) (if vertical? (on? line along) (on? along line)))
             (light (x y) (when (and (< -1 x width) (< -1 y height)) (setf (aref alpha (+ x (* y width))) 255)))
             (empty? (span) (>= (+ (ceiling (- (first span) 0.5)) 0.5) (second span)))
             (joins? (along line vertical? diagonal?)
               ;; ink on the lines beside LINE at ALONG (or, DIAGONAL?, next to it)
               (some (lambda (side)
                       (if diagonal?
                           (or (at? (1- along) side vertical?) (at? along side vertical?) (at? (1+ along) side vertical?))
                           (at? along side vertical?)))
                     (list (1- line) (1+ line))))
             (drop (span at line vertical?)
               ;; the dropout SPAN on the scan line AT (row or column LINE)
               (unless (and (member dropout '(1 5)) (tt-stub? span at vertical?))
                 (let* ((before (floor (- (second span) 0.5))) (after (1+ before)))
                   (if (not (member dropout '(4 5)))
                       (if vertical? (light line before) (light before line))
                       (unless (or (at? before line vertical?) (at? after line vertical?))
                         (let ((pixel (flet ((pick (diagonal?)
                                               (let ((b (joins? before line vertical? diagonal?)) (a (joins? after line vertical? diagonal?)))
                                                 (cond ((and b (not a)) before) ((and a (not b)) after)))))
                                        (or (pick nil) (pick t)
                                            (if (< (- (/ (+ (first span) (second span)) 2) (+ before 0.5))
                                                   (- (+ after 0.5) (/ (+ (first span) (second span)) 2)))
                                                before after)))))
                           (if vertical? (light line pixel) (light pixel line)))))))))
      (dotimes (row height)
        (let ((spans (tt-spans edges (+ row 0.5) nil)))
          (setf (aref row-spans row) spans)
          (dolist (span spans)
            (unless (empty? span)
              ;; pixels whose centers are from the span's start to its end
              (do ((px (max 0 (ceiling (- (first span) 0.5))) (1+ px))) ((or (>= px width) (>= (+ px 0.5) (second span))))
                (light px row))))))
      (when dropout
        (dotimes (row height)
          (dolist (span (aref row-spans row)) (when (empty? span) (drop span (+ row 0.5) row nil))))
        (dotimes (column width)
          (dolist (span (tt-spans edges (+ column 0.5) t))
            (when (empty? span) (drop span (+ column 0.5) column t)))))
      alpha)))

(defun tt-rasterize (polygons width height)
  "The coverage of POLYGONS (lists of (x . y), in pixels of a WIDTH by HEIGHT box) by the nonzero rule: an octet
vector of opacities, four subrows a pixel, exact along each."
  (let ((cover (make-array (* width height) :initial-element 0.0))
        (edges (mapcan (lambda (polygon)
                         (mapcar #'cons polygon (append (rest polygon) (list (first polygon)))))
                       polygons))
        (alpha (make-array (* width height) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (row height)
      (dotimes (sub 4)
        (let* ((sy (+ row (/ (+ sub 0.5) 4)))
               (crossings (sort (mapcan (lambda (edge)
                                          (destructuring-bind ((x0 . y0) . (x1 . y1)) edge
                                            (cond ((and (<= y0 sy) (< sy y1)) (list (cons (+ x0 (* (- sy y0) (/ (- x1 x0) (- y1 y0)))) 1)))
                                                  ((and (<= y1 sy) (< sy y0)) (list (cons (+ x0 (* (- sy y0) (/ (- x1 x0) (- y1 y0)))) -1)))
                                                  (t '()))))
                                        edges)
                                #'< :key #'car)))
          (let next ((crossings crossings) (winding 0) (from 0))
            (when crossings
              (let* ((x (car (first crossings))) (w (+ winding (cdr (first crossings)))))
                (when (and (/= winding 0) (= w 0))
                  ;; the span FROM to X is inside
                  (let ((a (max 0 from)) (b (min width x)))
                    (when (< a b)
                      (do ((px (floor a) (1+ px))) ((or (>= px width) (>= px b)))
                        (let ((overlap (- (min b (1+ px)) (max a px))))
                          (when (plusp overlap)
                            (incf (aref cover (+ (* row width) px)) (/ overlap 4))))))))
                (next (rest crossings) w (if (and (= winding 0) (/= w 0)) x from))))))))
    (dotimes (k (length cover) alpha)
      (setf (aref alpha k) (min 255 (round (* 255 (aref cover k))))))))
