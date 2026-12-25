;;; -*- mode: lisp; -*-
;;;; Font variations for Win32 programs' fonts (D163, D164, D165; split from win32-fonts.lisp): fvar's named
;;;; instances and STAT's names, avar, gvar (GDI's order and rounding, D165), cvar, HVAR, MVAR and CFF2's item
;;;; variation store, and the faces of every named instance (TT-READ-FACES).

(in-package "DJOS-SYSTEM")

;;; ---- font variations (D163): fvar's named instances, avar, gvar, cvar, HVAR and CFF2's item variation store

(defun tt-table (face name)
  "Where FACE's table NAME starts in its data, or NIL."
  (cdr (assoc name (tt-face/tables face) :test #'string=)))

(defun tt-signed (data at size)
  "The big-endian signed number of SIZE bytes at AT of DATA."
  (let ((v 0))
    (dotimes (k size)
      (setq v (+ (ash v 8) (aref data (+ at k)))))
    (if (logbitp (1- (* 8 size)) v) (- v (ash 1 (* 8 size))) v)))

(defun tt-fixed (data at)
  "The 16.16 number at AT of DATA."
  (/ (tt-signed data at 4) 65536.0))

(defun tt-tuple-at (data at count &optional (stride 2))
  "COUNT F2DOT14 numbers from AT of DATA, STRIDE bytes apart: a vector."
  (let ((tuple (make-array count)))
    (dotimes (k count tuple)
      (setf (aref tuple k) (/ (tt-s16 data (+ at (* stride k))) 16384.0)))))

(defun tt-axes (data fvar)
  "The axes of the fvar table at FVAR of DATA: a list of (tag minimum default maximum), user coordinates."
  (let ((axes (+ fvar (tt-u16 data (+ fvar 4)))) (size (tt-u16 data (+ fvar 10))))
    (map-range 0 (tt-u16 data (+ fvar 8))
      (lambda (k)
        (let ((at (+ axes (* size k))))
          (list (map 'string #'code-char (subseq data at (+ at 4)))
                (tt-fixed data (+ at 4)) (tt-fixed data (+ at 8)) (tt-fixed data (+ at 12))))))))

(defun tt-instances (data fvar)
  "The named instances of the fvar table at FVAR of DATA: a list of (subfamily-name-id coordinates), the
coordinates a list by axis, user coordinates."
  (let* ((axis-count (tt-u16 data (+ fvar 8)))
         (at (+ fvar (tt-u16 data (+ fvar 4)) (* axis-count (tt-u16 data (+ fvar 10)))))
         (size (tt-u16 data (+ fvar 14))))
    (map-range 0 (tt-u16 data (+ fvar 12))
      (lambda (k)
        (let ((instance (+ at (* size k))))
          (list (tt-u16 data instance)
                (map-range 0 axis-count (lambda (a) (tt-fixed data (+ instance 4 (* 4 a)))))))))))

(defun tt-avar-map (data at count v)
  "V mapped by the COUNT (from to) F2DOT14 pairs of an avar segment map at AT of DATA, piecewise linearly."
  (flet ((from (k) (/ (tt-s16 data (+ at (* 4 k))) 16384.0))
         (to (k) (/ (tt-s16 data (+ at (* 4 k) 2)) 16384.0)))
    (let next ((k 0))
      (cond ((>= k count) v)
            ((= v (from k)) (to k))
            ((< v (from k))
             (if (zerop k)
                 v
                 (+ (to (1- k)) (* (- (to k) (to (1- k))) (/ (- v (from (1- k))) (- (from k) (from (1- k))))))))
            (t (next (1+ k)))))))

(defun tt-normalize (data avar axes coordinates)
  "COORDINATES (user coordinates, a list by axis of AXES, TT-AXES's) normalized: -1 at an axis's minimum, 0 at its
default, 1 at its maximum, then mapped by the avar table at AVAR (NIL: none) and rounded to F2DOT14, a vector."
  (let ((normal (map 'vector (lambda (axis v)
                               (destructuring-bind (tag low default high) axis
                                 (declare (ignore tag))
                                 (let ((v (max low (min high v))))
                                   (cond ((and (< v default) (/= default low)) (/ (- v default) (- default low)))
                                         ((and (> v default) (/= default high)) (/ (- v default) (- high default)))
                                         (t 0.0)))))
                     axes coordinates)))
    (when avar
      (let ((p (+ avar 8)))
        (dotimes (k (min (length normal) (tt-u16 data (+ avar 6))))
          (let ((count (tt-u16 data p)))
            (setf (aref normal k) (tt-avar-map data (+ p 2) count (aref normal k)))
            (setq p (+ p 2 (* 4 count)))))))
    (map 'vector (lambda (v) (/ (round (* v 16384)) 16384.0)) normal)))

(defun tt-tuple-scalar (coordinates peaks starts ends)
  "How much of a variation applies at the normalized COORDINATES (a vector by axis; NIL: the default): its PEAKS,
STARTS and ENDS are vectors by axis (STARTS and ENDS NIL for the region from 0 to the peak).  An axis whose peak is
0, or whose region is not one (start above peak, peak above end, or zero inside it), does not count."
  (let ((scalar 1.0))
    (dotimes (k (length peaks) scalar)
      (let* ((peak (aref peaks k)) (v (if (< k (length coordinates)) (aref coordinates k) 0.0))
             (start (if starts (aref starts k) (min peak 0.0))) (end (if ends (aref ends k) (max peak 0.0))))
        (cond ((zerop peak))
              ((or (> start peak) (> peak end) (and (< start 0) (> end 0))))
              ((= v peak))
              ((or (<= v start) (>= v end)) (return 0.0))
              ((< v peak) (setq scalar (* scalar (/ (- v start) (- peak start)))))
              (t (setq scalar (* scalar (/ (- end v) (- end peak))))))))))

(defun tt-packed-points (data p)
  "The packed point numbers at P of DATA: a list of them, or :ALL; and where they end."
  (let ((b (aref data p)))
    (if (zerop b)
        (values :all (1+ p))
        (multiple-value-bind (count p) (if (logtest b #x80)
                                           (values (logior (ash (logand b #x7F) 8) (aref data (1+ p))) (+ p 2))
                                           (values b (1+ p)))
          (let ((points '()) (n 0) (last 0))
            (do () ((>= n count) (values (nreverse points) p))
              (let* ((c (aref data p)) (words? (logtest c #x80)))
                (incf p)
                (dotimes (k (1+ (logand c #x7F)))
                  (incf last (if words? (prog1 (tt-u16 data p) (incf p 2)) (prog1 (aref data p) (incf p))))
                  (when (< n count) (push last points))
                  (incf n)))))))))

(defun tt-packed-deltas (data p count)
  "COUNT packed deltas at P of DATA: a vector, and where they end."
  (let ((deltas (make-array count :initial-element 0)) (n 0))
    (do () ((>= n count) (values deltas p))
      (let ((c (aref data p)))
        (incf p)
        (dotimes (k (1+ (logand c #x3F)))
          (let ((d (case (logand c #xC0)
                     (#x80 0)                                             ; DELTAS_ARE_ZERO
                     (#x40 (prog1 (tt-s16 data p) (incf p 2)))            ; DELTAS_ARE_WORDS
                     (#xC0 (prog1 (tt-signed data p 4) (incf p 4)))       ; DELTAS_ARE_LONGS
                     (t (prog1 (tt-signed data p 1) (incf p))))))
            (when (< n count) (setf (aref deltas n) d))
            (incf n)))))))

(defun tt-tuples (data headers count-word serialized axis-count shared-tuples coordinates point-count dimensions)
  "The variations of a tuple variation store (gvar's for one glyph, or cvar's) that apply at COORDINATES: a list of
(scalar points deltas...), POINTS a list of point numbers or :ALL (POINT-COUNT of them), then DIMENSIONS vectors
of deltas (x and y for gvar, one for cvar) as long as POINTS.  HEADERS: where the tuple variation headers start;
COUNT-WORD: tupleVariationCount; SERIALIZED: where the serialized data starts; SHARED-TUPLES: where gvar's shared
tuples are."
  (multiple-value-bind (shared p) (if (logtest count-word #x8000)
                                      (tt-packed-points data serialized)
                                      (values :all serialized))
    (let ((h headers) (tuples '()))
      (dotimes (k (logand count-word #x0FFF) (nreverse tuples))
        (let* ((size (tt-u16 data h)) (index (tt-u16 data (+ h 2))) (q (+ h 4))
               (peaks (if (logtest index #x8000)                         ; EMBEDDED_PEAK_TUPLE
                          (prog1 (tt-tuple-at data q axis-count) (incf q (* 2 axis-count)))
                          (tt-tuple-at data (+ shared-tuples (* 2 axis-count (logand index #x0FFF))) axis-count)))
               (starts nil) (ends nil))
          (when (logtest index #x4000)                                   ; INTERMEDIATE_REGION
            (setq starts (tt-tuple-at data q axis-count) ends (tt-tuple-at data (+ q (* 2 axis-count)) axis-count))
            (incf q (* 4 axis-count)))
          (let ((scalar (tt-tuple-scalar coordinates peaks starts ends)))
            (unless (zerop scalar)
              (multiple-value-bind (points r) (if (logtest index #x2000)   ; PRIVATE_POINT_NUMBERS
                                                  (tt-packed-points data p)
                                                  (values shared p))
                (let ((n (if (eq points :all) point-count (length points))) (sets '()))
                  (dotimes (d dimensions)
                    (multiple-value-bind (deltas after) (tt-packed-deltas data r n)
                      (push deltas sets)
                      (setq r after)))
                  (push (list* scalar points (nreverse sets)) tuples)))))
          (setq h q p (+ p size)))))))

(defun tt-infer-contour (deltas coordinates given start end)
  "Fill in the elements of DELTAS from START to END (one contour) that GIVEN does not mark from the marked ones
around them, by the points' original COORDINATES (gvar's inferred deltas): between two such points' coordinates
by interpolation, outside them the nearer one's delta; one marked point moves the whole contour.  An inferred
delta is truncated toward zero, as GDI does (D165: its unhinted outlines at 2048 ppem show it)."
  (let ((marked (remove-if-not (lambda (k) (aref given k)) (map-range start (1+ end) #'identity)))
        (n (1+ (- end start))))
    (cond ((null marked))
          ((null (rest marked))
           (let ((d (aref deltas (first marked))))
             (for-each-in-range start (1+ end)
               (lambda (k)
                 (unless (aref given k)
                   (setf (aref deltas k) (truncate d)))))))
          (t
           (mapc (lambda (a b)
                   (let ((x1 (aref coordinates a)) (x2 (aref coordinates b)) (d1 (aref deltas a)) (d2 (aref deltas b)))
                     (when (> x1 x2) (rotatef x1 x2) (rotatef d1 d2))
                     (do ((k (+ start (mod (- (1+ a) start) n)) (+ start (mod (- (1+ k) start) n)))) ((= k b))
                       (let ((x (aref coordinates k)))
                         (setf (aref deltas k)
                               (truncate (cond ((<= x x1) d1)
                                               ((>= x x2) d2)
                                               (t (+ d1 (/ (* (- d2 d1) (- x x1)) (- x2 x1)))))))))))
                 marked
                 (append (rest marked) (list (first marked))))))))

(defun tt-glyph-variation (face glyph point-count &optional xs ys ends)
  "GLYPH's deltas in FACE at the face's coordinates (gvar): two vectors of POINT-COUNT + 4 numbers (the outline's
points, or a composite's components, then the four phantom points), or NIL when nothing moves.  XS, YS and ENDS
are a simple glyph's points and contour ends, for the deltas of points a variation leaves out; without them those
are 0.  Each variation's own deltas are scaled first and the ones left out inferred from the scaled ones (D165:
GDI's order, which with TT-INFER-CONTOUR's truncation gives its unhinted outlines exactly)."
  (let ((gvar (tt-table face "gvar")) (coordinates (tt-face/coordinates face)) (data (tt-face/data face)))
    (when (and gvar coordinates (some (lambda (c) (/= c 0)) coordinates))
      (let ((axis-count (tt-u16 data (+ gvar 4))) (long? (logtest (tt-u16 data (+ gvar 14)) 1)))
        (when (< glyph (tt-u16 data (+ gvar 12)))
          (flet ((offset (k) (if long? (tt-u32 data (+ gvar 20 (* 4 k))) (* 2 (tt-u16 data (+ gvar 20 (* 2 k)))))))
            (let ((start (offset glyph)) (end (offset (1+ glyph))))
              (when (> end start)
                (let* ((at (+ gvar (tt-u32 data (+ gvar 16)) start)) (total (+ point-count 4))
                       (dx (make-array total :initial-element 0)) (dy (make-array total :initial-element 0)))
                  (dolist (tuple (tt-tuples data (+ at 4) (tt-u16 data at) (+ at (tt-u16 data (+ at 2))) axis-count
                                            (+ gvar (tt-u32 data (+ gvar 8))) coordinates total 2))
                    (destructuring-bind (scalar points tx ty) tuple
                      (if (eq points :all)
                          (dotimes (k total)
                            (incf (aref dx k) (* scalar (aref tx k))) (incf (aref dy k) (* scalar (aref ty k))))
                          (let ((fx (make-array total :initial-element 0)) (fy (make-array total :initial-element 0))
                                (given (make-array total :initial-element nil)) (j 0))
                            (dolist (point points)
                              (when (< point total)
                                (setf (aref fx point) (* scalar (aref tx j)) (aref fy point) (* scalar (aref ty j)) (aref given point) t))
                              (incf j))
                            (when (and xs ends)
                              (let ((first 0))
                                (dotimes (c (length ends))
                                  (tt-infer-contour fx xs given first (aref ends c))
                                  (tt-infer-contour fy ys given first (aref ends c))
                                  (setq first (1+ (aref ends c))))))
                            (dotimes (k total)
                              (incf (aref dx k) (aref fx k)) (incf (aref dy k) (aref fy k)))))))
                  (values dx dy))))))))))

(defun tt-vary-points (face glyph xs ys ends)
  "The points XS and YS (vectors, font units) of the simple GLYPH of FACE, contours ending at ENDS, at the face's
instance: moved by gvar and rounded (halves up, D165, as GDI does), x measured from the left phantom point as it
was (so the outline's origin stays where hmtx's side bearing puts it).  New vectors, or XS and YS when nothing
moves."
  (multiple-value-bind (dx dy) (tt-glyph-variation face glyph (length xs) xs ys ends)
    (if (null dx)
        (values xs ys)
        (let ((shift (aref dx (length xs))) (vx (make-array (length xs))) (vy (make-array (length ys))))
          (dotimes (k (length xs) (values vx vy))
            (setf (aref vx k) (floor (+ 1/2 (- (+ (aref xs k) (aref dx k)) shift)))
                  (aref vy k) (floor (+ 1/2 (+ (aref ys k) (aref dy k))))))))))

(defun tt-vary-contours (face glyph contours)
  "CONTOURS (TT-SIMPLE-CONTOURS's) of the simple GLYPH of FACE at the face's instance (TT-VARY-POINTS)."
  (let* ((points (apply #'append contours))
         (ends (let ((n -1)) (map 'vector (lambda (c) (incf n (length c))) contours))))
    (multiple-value-bind (vx vy) (tt-vary-points face glyph (map 'vector #'first points) (map 'vector #'second points) ends)
      (let ((k -1))
        (mapcar (lambda (contour)
                  (mapcar (lambda (p) (incf k) (list (aref vx k) (aref vy k) (third p))) contour))
                contours)))))

(defun tt-component-count (data p)
  "How many components the composite glyph whose components start at P of DATA has."
  (let next ((p p) (n 1))
    (let ((flags (tt-u16 data p)))
      (if (logtest flags #x20)
          (next (+ p 4 (if (logtest flags 1) 4 2)
                   (cond ((logtest flags 8) 2) ((logtest flags #x40) 4) ((logtest flags #x80) 8) (t 0)))
                (1+ n))
          n))))

(defun tt-component-shifts (face glyph p)
  "How the components (starting at P of FACE's data) of the composite GLYPH move at the face's instance: two vectors
by component (rounded, font units, less the left phantom point's move), or NIL."
  (when (tt-face/coordinates face)
    (let ((count (tt-component-count (tt-face/data face) p)))
      (multiple-value-bind (dx dy) (tt-glyph-variation face glyph count)
        (when dx
          (let ((shift (aref dx count)))
            (values (map 'vector (lambda (d) (round (- d shift))) (subseq dx 0 count))
                    (map 'vector #'round (subseq dy 0 count)))))))))

(defun tt-glyph-point-count (face glyph)
  "How many points the TrueType GLYPH of FACE has, its components for a composite glyph; 0 for an empty glyph."
  (multiple-value-bind (at length) (tt-glyph-span face glyph)
    (if (zerop length)
        0
        (let* ((data (tt-face/data face)) (count (tt-s16 data at)))
          (cond ((minusp count) (tt-component-count data (+ at 10)))
                ((zerop count) 0)
                (t (1+ (tt-u16 data (+ at 10 (* 2 (1- count)))))))))))

(defun tt-advance-delta (face glyph)
  "How GLYPH's advance in FACE changes at the face's instance, in font units: HVAR's, else gvar's phantom points'
(the right one's move less the left one's).  Kept in the face."
  (let ((advances (tt-face/advances face)))
    (or (gethash glyph advances)
        (setf (gethash glyph advances)
              (let ((hvar (tt-table face "HVAR")))
                (cond (hvar (round (tt-hvar-delta face hvar glyph)))
                      ((eq (tt-face/kind face) :truetype)
                       (let ((n (tt-glyph-point-count face glyph)))
                         (let ((dx (tt-glyph-variation face glyph n)))
                           (if dx (round (- (aref dx (1+ n)) (aref dx n))) 0))))
                      (t 0)))))))

(defun tt-hvar-delta (face hvar glyph)
  "GLYPH's advance delta in FACE by the HVAR table at HVAR: its item variation store's delta set for the glyph,
through the advance mapping when there is one, else the glyph's own (outer 0)."
  (let* ((data (tt-face/data face)) (store (+ hvar (tt-u32 data (+ hvar 4)))) (mapping (tt-u32 data (+ hvar 8))))
    (multiple-value-bind (outer inner) (if (zerop mapping)
                                           (values 0 glyph)
                                           (tt-delta-set-index data (+ hvar mapping) glyph))
      (tt-item-delta data store (tt-face/coordinates face) outer inner))))

(defun tt-delta-set-index (data at k)
  "Entry K of the DeltaSetIndexMap at AT of DATA (past its end, its last): the outer and inner indexes."
  (let* ((format (aref data at)) (entry (aref data (1+ at)))
         (count (if (zerop format) (tt-u16 data (+ at 2)) (tt-u32 data (+ at 2))))
         (start (+ at (if (zerop format) 4 6)))
         (size (1+ (logand (ash entry -4) 3))) (inner-bits (1+ (logand entry 15)))
         (k (max 0 (min k (1- count))))
         (value (let ((v 0)) (dotimes (b size v) (setq v (+ (ash v 8) (aref data (+ start (* k size) b))))))))
    (values (ash value (- inner-bits)) (logand value (1- (ash 1 inner-bits))))))

(defun tt-region-scalars (data store coordinates outer)
  "How much each region of the item variation data OUTER of the item variation store at STORE of DATA applies at
COORDINATES: a vector in the order of the data's region indexes."
  (if (>= outer (tt-u16 data (+ store 6)))
      (vector)
      (let* ((regions (+ store (tt-u32 data (+ store 2)))) (axis-count (tt-u16 data regions))
             (item (+ store (tt-u32 data (+ store 8 (* 4 outer)))))
             (scalars (make-array (tt-u16 data (+ item 4)))))
        (dotimes (r (length scalars) scalars)
          (let ((region (+ regions 4 (* 6 axis-count (tt-u16 data (+ item 6 (* 2 r)))))))
            (setf (aref scalars r)
                  (tt-tuple-scalar coordinates (tt-tuple-at data (+ region 2) axis-count 6)
                                   (tt-tuple-at data region axis-count 6) (tt-tuple-at data (+ region 4) axis-count 6))))))))

(defun tt-item-delta (data store coordinates outer inner)
  "The delta of item INNER of the item variation data OUTER of the item variation store at STORE of DATA at
COORDINATES: its deltas by region, each times its region's scalar, summed."
  (if (>= outer (tt-u16 data (+ store 6)))
      0
      (let* ((item (+ store (tt-u32 data (+ store 8 (* 4 outer)))))
             (word-count (tt-u16 data (+ item 2))) (long? (logtest word-count #x8000))
             (words (logand word-count #x7FFF)) (count (tt-u16 data (+ item 4)))
             (big (if long? 4 2)) (small (if long? 2 1)))
        (if (>= inner (tt-u16 data item))
            0
            (let ((scalars (tt-region-scalars data store coordinates outer))
                  (p (+ item 6 (* 2 count) (* inner (+ (* words big) (* (- count words) small)))))
                  (sum 0))
              (dotimes (r count sum)
                (let ((size (if (< r words) big small)))
                  (incf sum (* (aref scalars r) (tt-signed data p size)))
                  (incf p size))))))))

(defun tt-cvt-deltas (face count)
  "How FACE's COUNT control values change at its instance (cvar): a vector in font units, or NIL."
  (let ((cvar (tt-table face "cvar")) (fvar (tt-table face "fvar")) (coordinates (tt-face/coordinates face))
        (data (tt-face/data face)))
    (when (and cvar fvar coordinates)
      (let ((deltas (make-array count :initial-element 0)))
        (dolist (tuple (tt-tuples data (+ cvar 8) (tt-u16 data (+ cvar 4)) (+ cvar (tt-u16 data (+ cvar 6)))
                                  (tt-u16 data (+ fvar 8)) 0 coordinates count 1)
                       deltas)
          (destructuring-bind (scalar points values) tuple
            (if (eq points :all)
                (dotimes (k count) (incf (aref deltas k) (* scalar (aref values k))))
                (let ((j 0))
                  (dolist (point points)
                    (when (< point count) (incf (aref deltas point) (* scalar (aref values j))))
                    (incf j))))))))))

(defun tt-apply-metric-variations (face)
  "Move FACE's metrics to its instance by its MVAR table (D164), when it has one: the cell's ascent and descent
by 'hcla' and 'hcld' (usWinAscent and usWinDescent, which GDI's cell is) or, for a font without an OS/2 table,
'hasc' and 'hdsc' (hhea's), and the x-height and cap height by 'xhgt' and 'cpht'.  The underline's and the
strikeout's tags ('undo' 'unds' 'strs' 'stro') move nothing: DJOS draws those lines from the cell."
  (let ((mvar (tt-table face "MVAR")) (coordinates (tt-face/coordinates face)) (data (tt-face/data face)))
    (when (and mvar coordinates (>= (tt-u16 data (+ mvar 6)) 8) (plusp (tt-u16 data (+ mvar 10))))
      (let ((size (tt-u16 data (+ mvar 6))) (store (+ mvar (tt-u16 data (+ mvar 10))))
            (os2? (tt-table face "OS/2")))
        (dotimes (k (tt-u16 data (+ mvar 8)))
          (let* ((at (+ mvar 12 (* size k)))
                 (tag (map 'string #'code-char (subseq data at (+ at 4))))
                 (delta (round (tt-item-delta data store coordinates (tt-u16 data (+ at 4)) (tt-u16 data (+ at 6))))))
            (cond ((string= tag (if os2? "hcla" "hasc")) (incf (tt-face/ascent face) delta))
                  ((string= tag "hcld") (when os2? (incf (tt-face/descent face) delta)))
                  ((string= tag "hdsc") (unless os2? (decf (tt-face/descent face) delta)))   ; hhea's descender is negative
                  ((string= tag "xhgt") (when (tt-face/x-height face) (incf (tt-face/x-height face) delta)))
                  ((string= tag "cpht") (when (tt-face/cap-height face) (incf (tt-face/cap-height face) delta))))))))
    face))

(defun tt-words (string)
  "The words of STRING, split at spaces."
  (let next ((start 0) (words '()))
    (let ((space (position #\Space string :start start)))
      (let ((words (if (> (or space (length string)) start) (cons (subseq string start space) words) words)))
        (if space (next (1+ space) words) (nreverse words))))))

(defun tt-stat-words (data stat axes coordinates)
  "The words naming the instance at COORDINATES (user coordinates by fvar's AXES) by the STAT table at STAT of
DATA, as GDI names it (D164): for each design axis, in STAT's axis ordering, the name of the axis value the
instance's coordinate is (format 1 or 3) or lies in (format 2), unless it is elidable; NIL when the table names
none of them."
  (let* ((name (cdr (assoc "name" (tt-tables data) :test #'string=)))
         (axis-size (tt-u16 data (+ stat 4))) (axis-count (tt-u16 data (+ stat 6)))
         (design (+ stat (tt-u32 data (+ stat 8))))
         (value-count (tt-u16 data (+ stat 12))) (value-offsets (+ stat (tt-u32 data (+ stat 14))))
         (axis-values (remove nil
                              (map-range 0 value-count
                                (lambda (k)
                                  (let* ((at (+ value-offsets (tt-u16 data (+ value-offsets (* 2 k)))))
                                         (format (tt-u16 data at)))
                                    (if (member format '(1 2 3))
                                        (list (tt-u16 data (+ at 2)) (tt-u16 data (+ at 4)) (tt-u16 data (+ at 6))
                                              (tt-fixed data (+ at 8))
                                              (if (= format 2) (tt-fixed data (+ at 12)) (tt-fixed data (+ at 8)))
                                              (if (= format 2) (tt-fixed data (+ at 16)) (tt-fixed data (+ at 8))))
                                        nil))))))
         (order (sort (map-range 0 axis-count #'identity) #'<
                      :key (lambda (a) (tt-u16 data (+ design (* axis-size a) 6))))))
    (when name
      (mapcan (lambda (a)
                (let* ((at (+ design (* axis-size a)))
                       (tag (map 'string #'code-char (subseq data at (+ at 4))))
                       (fvar-axis (position tag axes :key #'first :test #'string=))
                       (c (and fvar-axis (nth fvar-axis coordinates)))
                       (value (and c (find-if (lambda (v) (and (= (first v) a) (<= (fifth v) c (sixth v)))) axis-values))))
                  (when (and value (not (logtest (second value) 2)))                ; ELIDABLE_AXIS_VALUE_NAME
                    (tt-words (tt-name data name (third value))))))
              order))))

(defun tt-read-faces (key data)
  "The faces of the font file KEY whose bytes are DATA (a list; NIL when DJOS reads none): a variable font's named
instances (fvar), each a face at its coordinates, named as GDI shows them: the family is the typographic family
name (else the first) and the instance's name without Regular, Bold, Italic and Oblique, which are its style, cut
to 31 characters (LF_FACESIZE); the instance's name is STAT's (TT-STAT-WORDS) when the font has that table, else
fvar's; its weight is the wght axis's.  Any other font file has one face."
  (let ((face (tt-read-face key data)))
    (when face
      (let ((fvar (tt-table face "fvar")))
        (if (null fvar)
            (list face)
            (let* ((axes (tt-axes data fvar)) (avar (tt-table face "avar")) (name (tt-table face "name"))
                   (stat (tt-table face "STAT"))
                   (typographic (if name (tt-name data name 16) ""))
                   (base (if (plusp (length typographic)) typographic (tt-face/family face)))
                   (wght (position "wght" axes :key #'first :test #'string=))
                   (instances (tt-instances data fvar)))
              (if (null instances)
                  (progn (setf (tt-face/coordinates face) (make-array (length axes) :initial-element 0.0))
                         (list face))
                  (mapcar (lambda (instance)
                            (destructuring-bind (name-id coordinates) instance
                              (let* ((face (tt-read-face key data))
                                     (words (or (and stat (tt-stat-words data stat axes coordinates))
                                                (tt-words (if name (tt-name data name name-id) ""))))
                                     (styles '("Regular" "Bold" "Italic" "Oblique"))
                                     (style (remove-if-not (lambda (w) (member w styles :test #'string-equal)) words))
                                     (rest (remove-if (lambda (w) (member w styles :test #'string-equal)) words)))
                                (setf (tt-face/coordinates face) (tt-normalize data avar axes coordinates)
                                      (tt-face/family face)
                                      (let ((family (apply #'concatenate 'string base
                                                           (mapcar (lambda (w) (concatenate 'string " " w)) rest))))
                                        (subseq family 0 (min 31 (length family))))
                                      (tt-face/subfamily face)
                                      (if style
                                          (fold-left (lambda (s w) (concatenate 'string s " " w)) (first style) (rest style))
                                          "Regular")
                                      (tt-face/italic face)
                                      (or (tt-face/italic face) (some (lambda (w) (member w '("Italic" "Oblique") :test #'string-equal)) words)))
                                (when wght (setf (tt-face/weight face) (round (nth wght coordinates))))
                                (tt-apply-metric-variations face))))
                          instances))))))))
