;;; -*- mode: lisp; -*-
;;;; Fonts and text for Win32 programs (D160).  A font is the kernel's 8 by 16 font scaled to any size, with
;;;; synthetic bold (each column struck twice), italic (rows slanted) and underline and strikeout lines; or, when
;;;; the face asked for (or its substitute, Raph Levien's Inconsolata, as Windows' FontSubstitutes key gives one) is
;;;; a TrueType file in the program's C:\Windows\Fonts or one AddFontResourceEx added, that font: its outlines (quadratic contours, simple
;;;; and composite glyphs) rasterized with antialiasing (four subrows a pixel, exact coverage along each), bold and
;;;; italic from the family's own faces or made the same synthetic way.  Glyphs are kept once made.  TextOut,
;;;; ExtTextOut, DrawText, GetTextExtentPoint32, GetTextMetrics, GetCharWidth32 and GetTextFace measure and draw
;;;; with the DC's font, its text alignment, text and background colors and background mode.

(in-package "DJOS-SYSTEM")

;;; ---- TrueType files

(defun tt-u16 (data at)
  "The big-endian 16-bit word at AT of DATA."
  (logior (ash (aref data at) 8) (aref data (1+ at))))

(defun tt-s16 (data at)
  "The big-endian signed 16-bit word at AT of DATA."
  (let ((v (tt-u16 data at))) (if (logbitp 15 v) (- v #x10000) v)))

(defun tt-u32 (data at)
  "The big-endian 32-bit word at AT of DATA."
  (logior (ash (tt-u16 data at) 16) (tt-u16 data (+ at 2))))

(defstruct (tt-face (:conc-name tt-face/) (:constructor make-tt-face (key data)) (:copier nil))
  "A TrueType font file KEY's face: its DATA, names, style, metrics in font units, where its tables are, and the
glyphs made from it, a raster by key (W-GLYPH-KEY)."
  (key nil :read-only t) (data nil :read-only t)
  (family "") (subfamily "") (weight 400) (italic nil)
  (units 2048) (ascent 0) (descent 0) (average 0) (widest 0)
  (glyph-count 0) (metric-count 0) (hmtx 0) (loca 0) (long-loca nil) (glyf 0)
  (cmap-format nil) (cmap 0)
  (glyphs (make-hash-table) :read-only t))

(defun tt-tables (data)
  "The tables of the TrueType file DATA: an alist of (tag . offset)."
  (let ((count (tt-u16 data 4)))
    (let next ((k 0) (tables '()))
      (if (>= k count)
          tables
          (let ((at (+ 12 (* 16 k))))
            (next (1+ k) (cons (cons (map 'string #'code-char (subseq data at (+ at 4))) (tt-u32 data (+ at 8))) tables)))))))

(defun tt-name (data name-table id)
  "The name record ID (1 family, 2 subfamily) of the name table at NAME-TABLE in DATA, Windows' UTF-16 first."
  (let* ((count (tt-u16 data (+ name-table 2))) (strings (+ name-table (tt-u16 data (+ name-table 4))))
         (records (loop for k below count
                        collect (let ((at (+ name-table 6 (* 12 k))))
                                  (list (tt-u16 data at) (tt-u16 data (+ at 6)) (tt-u16 data (+ at 8)) (tt-u16 data (+ at 10))))))
         (record (or (find-if (lambda (r) (and (= (first r) 3) (= (second r) id))) records)
                     (find-if (lambda (r) (and (= (first r) 1) (= (second r) id))) records))))
    (if (null record)
        ""
        (destructuring-bind (platform record-id length offset) record
          (declare (ignore record-id))
          (let ((at (+ strings offset)))
            (if (= platform 3)
                (let ((s (make-string (floor length 2))))
                  (dotimes (k (length s) s) (setf (char s k) (code-char (tt-u16 data (+ at (* 2 k)))))))
                (map 'string #'code-char (subseq data at (+ at length)))))))))

(defun tt-read-face (key data)
  "The TT-FACE of the TrueType file KEY whose bytes are DATA, or NIL when it is not one DJOS reads."
  (ignore-errors
   (let ((tag (tt-u32 data 0)))
     (when (member tag '(#x00010000 #x74727565))                         ; 1.0, 'true'
       (let* ((tables (tt-tables data)) (face (make-tt-face key data)))
         (flet ((table (name) (cdr (assoc name tables :test #'string=))))
           (let ((head (table "head")) (hhea (table "hhea")) (maxp (table "maxp")) (os2 (table "OS/2"))
                 (cmap (table "cmap")) (name (table "name")))
             (when (and head hhea maxp cmap (table "loca") (table "glyf") (table "hmtx"))
               (setf (tt-face/units face) (tt-u16 data (+ head 18))
                     (tt-face/long-loca face) (= (tt-s16 data (+ head 50)) 1)
                     (tt-face/ascent face) (tt-s16 data (+ hhea 4))
                     (tt-face/descent face) (- (tt-s16 data (+ hhea 6)))
                     (tt-face/widest face) (tt-u16 data (+ hhea 10))
                     (tt-face/metric-count face) (tt-u16 data (+ hhea 34))
                     (tt-face/glyph-count face) (tt-u16 data (+ maxp 4))
                     (tt-face/hmtx face) (table "hmtx") (tt-face/loca face) (table "loca") (tt-face/glyf face) (table "glyf")
                     (tt-face/italic face) (logtest (tt-u16 data (+ head 44)) 2)
                     (tt-face/weight face) (if (logtest (tt-u16 data (+ head 44)) 1) 700 400))
               ;; GDI's cell: usWinAscent and usWinDescent
               (when os2
                 (setf (tt-face/weight face) (tt-u16 data (+ os2 4))
                       (tt-face/average face) (tt-s16 data (+ os2 2))
                       (tt-face/italic face) (or (tt-face/italic face) (logtest (tt-u16 data (+ os2 62)) 1))
                       (tt-face/ascent face) (tt-u16 data (+ os2 74))
                       (tt-face/descent face) (tt-u16 data (+ os2 76))))
               (when (zerop (tt-face/average face)) (setf (tt-face/average face) (floor (tt-face/widest face) 2)))
               (when name
                 (setf (tt-face/family face) (tt-name data name 1) (tt-face/subfamily face) (tt-name data name 2)))
               ;; the character map: Windows' full Unicode one, else its BMP one, else Unicode's, else symbols
               (let* ((count (tt-u16 data (+ cmap 2)))
                      (maps (loop for k below count
                                  collect (let ((at (+ cmap 4 (* 8 k))))
                                            (list (tt-u16 data at) (tt-u16 data (+ at 2)) (+ cmap (tt-u32 data (+ at 4)))))))
                      (chosen (or (find-if (lambda (m) (and (= (first m) 3) (= (second m) 10))) maps)
                                  (find-if (lambda (m) (and (= (first m) 3) (= (second m) 1))) maps)
                                  (find-if (lambda (m) (= (first m) 0)) maps)
                                  (find-if (lambda (m) (and (= (first m) 3) (= (second m) 0))) maps))))
                 (when chosen
                   (let ((format (tt-u16 data (third chosen))))
                     (when (member format '(4 12))
                       (setf (tt-face/cmap-format face) format (tt-face/cmap face) (third chosen))))))
               (and (tt-face/cmap-format face) face)))))))))

(defun tt-glyph-index (face code)
  "The glyph of the character CODE in FACE, 0 (the missing glyph) when it has none."
  (let ((data (tt-face/data face)) (at (tt-face/cmap face)))
    (case (tt-face/cmap-format face)
      (4 (let* ((pairs (tt-u16 data (+ at 6))) (ends (+ at 14)) (starts (+ ends pairs 2))
                (deltas (+ starts pairs)) (offsets (+ deltas pairs)))
           (or (loop for k below (floor pairs 2)
                     do (let ((end (tt-u16 data (+ ends (* 2 k)))))
                          (when (>= end code)
                            (let ((start (tt-u16 data (+ starts (* 2 k)))))
                              (return
                                (if (< code start)
                                    0
                                    (let ((delta (tt-u16 data (+ deltas (* 2 k))))
                                          (range (tt-u16 data (+ offsets (* 2 k)))))
                                      (if (zerop range)
                                          (ldb (byte 16 0) (+ code delta))
                                          (let ((glyph (tt-u16 data (+ offsets (* 2 k) range (* 2 (- code start))))))
                                            (if (zerop glyph) 0 (ldb (byte 16 0) (+ glyph delta))))))))))))
               0)))
      (12 (let ((groups (tt-u32 data (+ at 12))))
            (or (loop for k below groups
                      do (let ((g (+ at 16 (* 12 k))))
                           (when (<= (tt-u32 data g) code (tt-u32 data (+ g 4)))
                             (return (+ (tt-u32 data (+ g 8)) (- code (tt-u32 data g)))))))
                0)))
      (t 0))))

(defun tt-advance (face glyph)
  "The advance width of GLYPH in FACE, in font units."
  (let ((data (tt-face/data face)) (n (tt-face/metric-count face)))
    (tt-u16 data (+ (tt-face/hmtx face) (* 4 (min glyph (1- n)))))))

(defun tt-glyph-span (face glyph)
  "Where GLYPH's outline is in FACE's data, and its length (0: an empty glyph)."
  (let ((data (tt-face/data face)) (loca (tt-face/loca face)))
    (if (>= glyph (tt-face/glyph-count face))
        (values 0 0)
        (flet ((offset (k) (if (tt-face/long-loca face) (tt-u32 data (+ loca (* 4 k))) (* 2 (tt-u16 data (+ loca (* 2 k)))))))
          (let ((start (offset glyph)))
            (values (+ (tt-face/glyf face) start) (- (offset (1+ glyph)) start)))))))

(defun tt-contours (face glyph &optional (depth 0))
  "GLYPH's contours in FACE, in font units: a list of contours, each a list of (x y on-curve?)."
  (multiple-value-bind (at length) (tt-glyph-span face glyph)
    (if (or (zerop length) (> depth 8))
        '()
        (let* ((data (tt-face/data face)) (count (tt-s16 data at)))
          (if (>= count 0)
              (tt-simple-contours data at count)
              (tt-composite-contours face data (+ at 10) depth))))))

(defun tt-simple-contours (data at count)
  "The contours of the simple glyph at AT of DATA with COUNT contours."
  (let* ((ends (loop for k below count collect (tt-u16 data (+ at 10 (* 2 k)))))
         (points (if ends (1+ (car (last ends))) 0))
         (instructions (tt-u16 data (+ at 10 (* 2 count))))
         (p (+ at 12 (* 2 count) instructions))
         (flags (make-array points)) (xs (make-array points)) (ys (make-array points)))
    ;; flags, with repeats
    (let ((k 0))
      (do () ((>= k points))
        (let ((flag (aref data p)))
          (incf p)
          (setf (aref flags k) flag) (incf k)
          (when (logtest flag 8)
            (let ((repeat (aref data p)))
              (incf p)
              (dotimes (r repeat) (when (< k points) (setf (aref flags k) flag) (incf k))))))))
    ;; coordinates, deltas from the previous point
    (flet ((read-axis (vector short-bit same-bit)
             (let ((v 0))
               (dotimes (k points)
                 (let ((flag (aref flags k)))
                   (cond ((logtest flag short-bit)
                          (let ((d (aref data p))) (incf p) (incf v (if (logtest flag same-bit) d (- d)))))
                         ((not (logtest flag same-bit)) (incf v (tt-s16 data p)) (incf p 2))))
                 (setf (aref vector k) v)))))
      (read-axis xs 2 16)
      (read-axis ys 4 32))
    (let next ((start 0) (ends ends) (contours '()))
      (if (null ends)
          (reverse contours)
          (next (1+ (first ends)) (rest ends)
                (cons (loop for k from start to (first ends)
                            collect (list (aref xs k) (aref ys k) (logtest (aref flags k) 1)))
                      contours))))))

(defun tt-composite-contours (face data p depth)
  "The contours of the composite glyph whose components start at P of DATA: each component's, moved and scaled."
  (let ((contours '()))
    (loop
      (let* ((flags (tt-u16 data p)) (glyph (tt-u16 data (+ p 2))) (q (+ p 4))
             (dx 0) (dy 0) (a 1) (b 0) (c 0) (d 1))
        (if (logtest flags 1)                                            ; ARG_1_AND_2_ARE_WORDS
            (progn (setq dx (tt-s16 data q) dy (tt-s16 data (+ q 2))) (incf q 4))
            (progn (setq dx (let ((v (aref data q))) (if (> v 127) (- v 256) v))
                         dy (let ((v (aref data (1+ q)))) (if (> v 127) (- v 256) v)))
                   (incf q 2)))
        (unless (logtest flags 2) (setq dx 0 dy 0))                     ; point matching: not here
        (flet ((f2dot14 (at) (/ (tt-s16 data at) 16384.0)))
          (cond ((logtest flags 8) (setq a (f2dot14 q) d a) (incf q 2))                     ; WE_HAVE_A_SCALE
                ((logtest flags #x40) (setq a (f2dot14 q) d (f2dot14 (+ q 2))) (incf q 4))  ; X_AND_Y_SCALE
                ((logtest flags #x80) (setq a (f2dot14 q) b (f2dot14 (+ q 2)) c (f2dot14 (+ q 4)) d (f2dot14 (+ q 6)))
                 (incf q 8))))
        (dolist (contour (tt-contours face glyph (1+ depth)))
          (push (mapcar (lambda (point)
                          (destructuring-bind (x y on?) point
                            (list (+ (* a x) (* c y) dx) (+ (* b x) (* d y) dy) on?)))
                        contour)
                contours))
        (setq p q)
        (unless (logtest flags #x20) (return))))                         ; MORE_COMPONENTS
    (reverse contours)))

(defun tt-flatten (contour transform)
  "CONTOUR, (x y on-curve?) points in font units, as a closed polygon of pixel points (x . y), TRANSFORM a function
of (x y) giving them: quadratic arcs become short lines, an implicit point between two off-curve ones."
  (let* ((points (coerce (mapcar (lambda (p) (multiple-value-bind (x y) (funcall transform (first p) (second p)) (list x y (third p))))
                                 contour)
                         'vector))
         (n (length points)) (out '()))
    (when (>= n 2)
      (flet ((point (k) (aref points (mod k n)))
             (mid (p q) (list (/ (+ (first p) (first q)) 2) (/ (+ (second p) (second q)) 2) t)))
        (let* ((first-on (position-if #'third points))
               (start (if first-on (point first-on) (mid (point 0) (point 1))))
               (base (or first-on 0)))
          (push (cons (first start) (second start)) out)
          (let ((current start))
            (do ((k 1 (1+ k))) ((> k n))
              (let ((p (point (+ base k))))
                (cond ((third p) (push (cons (first p) (second p)) out) (setq current p))
                      (t (let* ((following (point (+ base k 1)))
                                (end (if (third following) following (mid p following)))
                                (steps (max 2 (min 16 (ceiling (+ (abs (- (first end) (first current))) (abs (- (second end) (second current)))) 3)))))
                           (do ((i 1 (1+ i))) ((> i steps))
                             (let* ((u (/ i steps)) (v (- 1 u)))
                               (push (cons (+ (* v v (first current)) (* 2 u v (first p)) (* u u (first end)))
                                           (+ (* v v (second current)) (* 2 u v (second p)) (* u u (second end))))
                                     out)))
                           (setq current end)
                           (when (third following) (incf k)))))))))))
    (reverse out)))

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

;;; ---- glyphs

(defstruct (w-glyph (:conc-name w-glyph/) (:constructor make-w-glyph (left top width height advance alpha)) (:copier nil))
  "A glyph as drawn: its box's corner from the pen's point on the baseline (LEFT, TOP: up is negative), its size,
the pen's advance and the box's opacities (an octet vector, NIL when empty)."
  (left 0 :read-only t) (top 0 :read-only t) (width 0 :read-only t) (height 0 :read-only t)
  (advance 0 :read-only t) (alpha nil :read-only t))

(defun w-embolden (alpha width height)
  "ALPHA, WIDTH by HEIGHT, struck again one pixel to the right: an octet vector WIDTH + 1 wide."
  (let ((out (make-array (* (1+ width) height) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (y height out)
      (dotimes (x (1+ width))
        (setf (aref out (+ (* y (1+ width)) x))
              (max (if (< x width) (aref alpha (+ (* y width) x)) 0) (if (> x 0) (aref alpha (+ (* y width) x -1)) 0)))))))

(defun tt-make-glyph (face code em bold? italic?)
  "The glyph of CODE in FACE at EM pixels to the em, made BOLD? and ITALIC? the synthetic way."
  (let* ((glyph (tt-glyph-index face code)) (scale (/ em (float (tt-face/units face)))) (slant (if italic? 0.21 0)))
    (flet ((transform (x y) (values (* scale (+ x (* slant y))) (- (* scale y)))))
      (let* ((polygons (remove nil (mapcar (lambda (c) (tt-flatten c #'transform)) (tt-contours face glyph))))
             (advance (+ (round (* scale (tt-advance face glyph))) (if bold? 1 0))))
        (if (null polygons)
            (make-w-glyph 0 0 0 0 advance nil)
            (let* ((all (apply #'append polygons))
                   (left (floor (reduce #'min all :key #'car))) (top (floor (reduce #'min all :key #'cdr)))
                   (width (max 1 (- (ceiling (reduce #'max all :key #'car)) left)))
                   (height (max 1 (- (ceiling (reduce #'max all :key #'cdr)) top)))
                   (alpha (tt-rasterize (mapcar (lambda (polygon) (mapcar (lambda (p) (cons (- (car p) left) (- (cdr p) top))) polygon))
                                                polygons)
                                        width height)))
              (if bold?
                  (make-w-glyph left top (1+ width) height advance (w-embolden alpha width height))
                  (make-w-glyph left top width height advance alpha))))))))

(defun w-bitmap-glyph (code cell-width cell-height ascent bold? italic?)
  "The kernel font's glyph of CODE drawn CELL-WIDTH by CELL-HEIGHT (nearest pixels), BOLD? (each column struck
again to its right) and ITALIC? (rows above the baseline moved right, a pixel every four rows)."
  (let* ((font (console-font-address)) (code (if (<= 32 code 126) code 63))
         (slant (if italic? (ceiling ascent 4) 0))
         (width (+ cell-width slant (if bold? 1 0)))
         (alpha (make-array (* width cell-height) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (ty cell-height)
      (let ((bits (%mem-ref8 (+ font (* 16 (- code 32)) (min 15 (floor (* ty 16) cell-height)))))
            (shift (if italic? (max 0 (floor (- ascent ty) 4)) 0)))
        (unless (zerop bits)
          (dotimes (tx cell-width)
            (when (logbitp (- 7 (min 7 (floor (* tx 8) cell-width))) bits)
              (let ((at (+ (* ty width) tx shift)))
                (setf (aref alpha at) 255)
                (when bold? (setf (aref alpha (1+ at)) 255))))))))
    (make-w-glyph 0 (- ascent) width cell-height cell-width alpha)))

;;; ---- the faces a program has

(defvar *w-font-faces* (make-hash-table :test 'equal)
  "The TrueType faces read, by file key (NIL: not a face DJOS reads), shared by every program (D160).")
(defvar *w-font-files* '()
  "Font files AddFontResourceEx added, DJOS paths, for every program.")
(defvar *w-font-lock* (make-mutex :name "win32 fonts") "Guards *W-FONT-FACES* and the faces' glyphs.")

(defparameter *w-font-substitutes*
  '("ARIAL" "SEGOE UI" "TAHOMA" "VERDANA" "MS SHELL DLG" "MS SHELL DLG 2" "MICROSOFT SANS SERIF" "MS SANS SERIF"
    "CALIBRI" "HELVETICA" "TIMES NEW ROMAN" "TIMES" "GEORGIA" "CAMBRIA" "COURIER NEW" "COURIER" "CONSOLAS"
    "LUCIDA CONSOLE" "SYSTEM" "FIXEDSYS" "TERMINAL")
  "Faces a program may ask for that *W-SUBSTITUTE-FAMILY* stands in for, as Windows' FontSubstitutes key does: tried
when no face of the name itself is there.")

(defvar *w-substitute-family* "Inconsolata"
  "The family standing in for the faces of *W-FONT-SUBSTITUTES*: Raph Levien's Inconsolata, when its TrueType files
are there.")

(defun w-font-face-at (key)
  "The face of the font file KEY, read once."
  (call-with-mutex *w-font-lock*
    (lambda ()
      (multiple-value-bind (face known?) (gethash key *w-font-faces*)
        (if known?
            face
            (setf (gethash key *w-font-faces*)
                  (let ((data (w-file-octets key))) (and data (tt-read-face key data)))))))))

(defun w-font-faces ()
  "The faces the current program has: the TrueType files of its C:\\Windows\\Fonts and those AddFontResourceEx
added."
  (let ((directory (multiple-value-bind (key directory?) (w-find-path "C:\\Windows\\Fonts") (and directory? key))))
    (remove nil (mapcar #'w-font-face-at
                        (append (and directory
                                     (mapcar (lambda (name) (concatenate 'string directory "/" name))
                                             (remove-if-not (lambda (name) (let ((n (length name)))
                                                                             (and (> n 4) (string-equal ".ttf" name :start2 (- n 4)))))
                                                            (w-directory-names directory))))
                                *w-font-files*)))))

(defun w-find-face (name weight italic?)
  "The face of the family NAME (or its substitute) nearest WEIGHT and ITALIC?, and whether bold and italic must be
made the synthetic way; NIL when there is none."
  (let* ((faces (w-font-faces))
         (family (cond ((find name faces :key #'tt-face/family :test #'string-equal) name)
                       ((member (string-upcase name) *w-font-substitutes* :test #'string=) *w-substitute-family*)
                       (t nil)))
         (candidates (and family (remove family faces :key #'tt-face/family :test-not #'string-equal))))
    (when candidates
      (let ((best (first (sort (copy-list candidates) #'<
                               :key (lambda (face) (+ (abs (- (tt-face/weight face) weight))
                                                      (if (eq (not (tt-face/italic face)) (not italic?)) 0 1000)))))))
        (values best
                (and (>= weight 600) (< (tt-face/weight best) 600))
                (and italic? (not (tt-face/italic best))))))))

;;; ---- fonts

(defstruct (w-font (:conc-name w-font/) (:predicate w-font?)
                   (:constructor make-w-font (name height width weight italic underline strikeout)) (:copier nil))
  "A font as a program asked for it: a LOGFONT's face NAME, HEIGHT (negative: the em's; 0: the default), WIDTH (0:
the face's), WEIGHT, ITALIC, UNDERLINE and STRIKEOUT; and, once found for its program, what draws it (W-FONT-FORM)."
  (name "" :read-only t) (height 0 :read-only t) (width 0 :read-only t) (weight 400 :read-only t)
  (italic nil :read-only t) (underline nil :read-only t) (strikeout nil :read-only t)
  (form nil))

(defstruct (w-font-form (:conc-name w-font-form/) (:constructor make-w-font-form (face em ascent descent average widest
                                                                                bold? italic? cell-width))
                        (:copier nil))
  "How a font is drawn: a TrueType FACE at EM pixels, or the kernel font (FACE NIL) in cells CELL-WIDTH wide; its
ASCENT and DESCENT in pixels, AVERAGE and WIDEST character widths, synthetic BOLD? and ITALIC?, and its glyphs by
character code."
  (face nil :read-only t) (em 16 :read-only t) (ascent 12 :read-only t) (descent 4 :read-only t)
  (average 8 :read-only t) (widest 8 :read-only t) (bold? nil :read-only t) (italic? nil :read-only t)
  (cell-width 8 :read-only t)
  (glyphs (make-hash-table) :read-only t))

(defvar *w-system-font* (make-w-font "System" 16 8 400 nil nil nil)
  "The stock fonts', the kernel's 8 by 16 font.")

(defun w-font-of (dc)
  "The W-FONT selected into DC."
  (let ((font (w-object (w-dc/font dc)))) (if (w-font? font) font *w-system-font*)))

(defun w-font-form-of (font)
  "How FONT is drawn, worked out once."
  (or (w-font/form font)
      (setf (w-font/form font)
            (let ((height (w-font/height font)) (weight (w-font/weight font)) (italic? (w-font/italic font)))
              (multiple-value-bind (face bold? slant?) (w-find-face (w-font/name font) weight italic?)
                (if face
                    (let* ((units (tt-face/units face))
                           (em (max 1 (cond ((< height 0) (- height))
                                            (t (round (* (if (zerop height) 16 height) units)
                                                      (+ (tt-face/ascent face) (tt-face/descent face)))))))
                           (scale (/ em units)))
                      (make-w-font-form face em (round (* scale (tt-face/ascent face))) (round (* scale (tt-face/descent face)))
                                        (max 1 (round (* scale (tt-face/average face)))) (max 1 (round (* scale (tt-face/widest face))))
                                        bold? slant? 0))
                    (let* ((cell (max 1 (if (zerop height) 16 (abs height))))
                           (cell-width (if (plusp (w-font/width font)) (w-font/width font) (max 1 (round (* 8 cell) 16))))
                           (ascent (round (* 12 cell) 16)))
                      (make-w-font-form nil cell ascent (- cell ascent) cell-width cell-width (>= weight 600) italic? cell-width))))))))

(defun w-glyph-of (form code)
  "The glyph of the character CODE in the font drawn as FORM."
  (or (gethash code (w-font-form/glyphs form))
      (setf (gethash code (w-font-form/glyphs form))
            (let ((face (w-font-form/face form)))
              (if face
                  (call-with-mutex *w-font-lock*
                    (lambda () (tt-make-glyph face code (w-font-form/em form) (w-font-form/bold? form) (w-font-form/italic? form))))
                  (w-bitmap-glyph code (w-font-form/cell-width form) (+ (w-font-form/ascent form) (w-font-form/descent form))
                                  (w-font-form/ascent form) (w-font-form/bold? form) (w-font-form/italic? form)))))))

(defun w-text-width (form string)
  "STRING's width in pixels in the font drawn as FORM: its glyphs' advances."
  (let ((width 0))
    (dotimes (k (length string) width)
      (incf width (w-glyph/advance (w-glyph-of form (char-code (char string k))))))))

(defun w-font-height (form)
  "The height of a line of the font drawn as FORM."
  (+ (w-font-form/ascent form) (w-font-form/descent form)))

(defun w-draw-glyphs (dc form x baseline string color &optional advances)
  "Draw STRING's glyphs of FORM on DC in COLOR, the pen from X on BASELINE moving by each advance (or ADVANCES', a
list); the pen's end."
  (let ((pen x))
    (dotimes (k (length string) pen)
      (let ((glyph (w-glyph-of form (char-code (char string k)))))
        (when (w-glyph/alpha glyph)
          (w-dc-blend dc (+ pen (w-glyph/left glyph)) (+ baseline (w-glyph/top glyph)) (w-glyph/width glyph) (w-glyph/height glyph)
                      nil (w-octet-vector (w-glyph/alpha glyph)) color))
        (incf pen (if advances (or (nth k advances) 0) (w-glyph/advance glyph)))))))

(defun w-dc-draw-text (dc x y string &key advances opaque-rect clip-rect)
  "Draw STRING on DC as TextOut and ExtTextOut do: at X, Y as its text alignment says (TA_UPDATECP from the current
position, which moves), in its font and text color, on its background color when its mode is OPAQUE (or over
OPAQUE-RECT); only inside CLIP-RECT when there is one; underline and strikeout lines as the font asks."
  (let* ((font (w-font-of dc)) (form (w-font-form-of font)) (align (w-dc/text-align dc))
         (width (if advances (reduce #'+ advances :initial-value 0) (w-text-width form string)))
         (ascent (w-font-form/ascent form)) (height (w-font-height form))
         (update? (logtest align 1))
         (x (if update? (car (w-dc/position dc)) x)) (y (if update? (cdr (w-dc/position dc)) y))
         (left (case (logand align 6) (2 (- x width)) (6 (- x (floor width 2))) (t x)))
         (top (case (logand align 24) (8 (- y height)) (24 (- y ascent)) (t y)))
         (baseline (+ top ascent))
         (ink (w-colorref-pixel (w-dc/text-color dc)))
         (saved (w-dc/clip dc)))
    (when clip-rect
      (setf (w-dc/clip dc) (w-combine-rects (w-current-clip dc) (list clip-rect) 1)))
    (unwind-protect
         (progn
           (cond (opaque-rect (w-surface-fill dc opaque-rect (w-colorref-pixel (w-dc/background-color dc))))
                 ((= (w-dc/background-mode dc) 2)
                  (w-surface-fill dc (list left top (+ left width) (+ top height)) (w-colorref-pixel (w-dc/background-color dc)))))
           (w-draw-glyphs dc form left baseline string ink advances)
           (let ((thick (max 1 (round (w-font-form/em form) 16))))
             (when (w-font/underline font)
               (w-surface-fill dc (list left (+ baseline (max 1 (floor (w-font-form/descent form) 2)))
                                        (+ left width) (+ baseline (max 1 (floor (w-font-form/descent form) 2)) thick))
                               ink))
             (when (w-font/strikeout font)
               (let ((at (- baseline (round (* 3 (w-font-form/em form)) 10))))
                 (w-surface-fill dc (list left at (+ left width) (+ at thick)) ink)))))
      (setf (w-dc/clip dc) saved))
    (when update?
      (setf (w-dc/position dc) (cons (case (logand align 6) (2 (- x width)) (6 x) (t (+ x width))) y)))
    width))

(defun w-make-font (name height width weight italic underline strikeout)
  "A new font's handle."
  (w-new-handle (make-w-font name height width weight italic underline strikeout)))

(defun w-logfont (address wide?)
  "The font a LOGFONT at ADDRESS asks for: (name height width weight italic underline strikeout)."
  (let ((b (w-read address 28)))
    (list (w-text-at (+ address 28) wide?) (w-s32 (little-endian-u32 b 0)) (w-s32 (little-endian-u32 b 4))
          (little-endian-u32 b 16) (/= (aref b 20) 0) (/= (aref b 21) 0) (/= (aref b 22) 0))))

(defun w-put-logfont (address font wide?)
  "Write FONT as a LOGFONT at ADDRESS."
  (w-write address (make-array (if wide? 92 60) :element-type '(unsigned-byte 8) :initial-element 0))
  (w-put-u32 address (ldb (byte 32 0) (w-font/height font)))
  (w-put-u32 (+ address 4) (ldb (byte 32 0) (w-font/width font)))
  (w-put-u32 (+ address 16) (w-font/weight font))
  (w-put-u8 (+ address 20) (if (w-font/italic font) 1 0))
  (w-put-u8 (+ address 21) (if (w-font/underline font) 1 0))
  (w-put-u8 (+ address 22) (if (w-font/strikeout font) 1 0))
  (w-control-text-out (w-font/name font) (+ address 28) 32 wide?))

(define-win32-both w-create-font ("gdi32.dll" ("CreateFontA") ("CreateFontW"))
    ((height :int) (width :int) nil nil (weight :int) (italic :uint) (underline :uint) (strikeout :uint) nil nil nil nil nil face)
  "A font of the face FACE (a name; 0: the system's), HEIGHT (negative: the em's), WIDTH, WEIGHT, and ITALIC,
UNDERLINE and STRIKEOUT when not 0."
  (w-make-font (if (= face 0) "" (w-text-at face wide?)) height width (if (zerop weight) 400 weight)
               (/= italic 0) (/= underline 0) (/= strikeout 0)))

(define-win32-both w-create-font-indirect ("gdi32.dll" ("CreateFontIndirectA") ("CreateFontIndirectW")) (logfont)
  "A font from a LOGFONT."
  (destructuring-bind (name height width weight italic underline strikeout) (w-logfont logfont wide?)
    (w-make-font name height width (if (zerop weight) 400 weight) italic underline strikeout)))

(define-win32-both w-get-text-metrics ("gdi32.dll" ("GetTextMetricsA") ("GetTextMetricsW")) (dc metrics)
  "The TEXTMETRIC of DC's font."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (let* ((font (w-font-of target)) (form (w-font-form-of font)) (height (w-font-height form)))
          (w-write metrics (make-array (if wide? 60 56) :element-type '(unsigned-byte 8) :initial-element 0))
          (w-put-u32 metrics height)                                        ; tmHeight
          (w-put-u32 (+ metrics 4) (w-font-form/ascent form))               ; tmAscent
          (w-put-u32 (+ metrics 8) (w-font-form/descent form))              ; tmDescent
          (w-put-u32 (+ metrics 12) (max 0 (- height (w-font-form/em form)))) ; tmInternalLeading
          (w-put-u32 (+ metrics 20) (w-font-form/average form))             ; tmAveCharWidth
          (w-put-u32 (+ metrics 24) (w-font-form/widest form))              ; tmMaxCharWidth
          (w-put-u32 (+ metrics 28) (w-font/weight font))                   ; tmWeight
          (w-put-u32 (+ metrics 36) 96) (w-put-u32 (+ metrics 40) 96)       ; tmDigitizedAspectX, Y
          ;; first, last, default and break characters, then italic, underline, struck out, pitch and family, charset
          (let ((at (+ metrics 44)) (step (if wide? 2 1)))
            (flet ((put (k v) (if wide? (w-put-u16 (+ at (* step k)) v) (w-put-u8 (+ at k) v))))
              (put 0 32) (put 1 (if wide? #xFFFD 255)) (put 2 63) (put 3 32))
            (let ((flags (+ at (* 4 step))))
              (w-put-u8 flags (if (w-font/italic font) 1 0))
              (w-put-u8 (+ flags 1) (if (w-font/underline font) 1 0))
              (w-put-u8 (+ flags 2) (if (w-font/strikeout font) 1 0))
              ;; TMPF_FIXED_PITCH set means variable; TMPF_VECTOR and TMPF_TRUETYPE for outlines
              (w-put-u8 (+ flags 3) (if (w-font-form/face form) (logior 1 2 4) 0))))
          1))))

(define-win32-both w-get-text-face ("gdi32.dll" ("GetTextFaceA") ("GetTextFaceW")) (dc (size :int) buffer)
  "The face name of DC's font into BUFFER of SIZE characters (its length with the NUL when BUFFER is 0)."
  (let* ((target (w-dc-of dc))
         (form (and target (w-font-form-of (w-font-of target))))
         (name (cond ((null form) "")
                     ((w-font-form/face form) (tt-face/family (w-font-form/face form)))
                     (t "System"))))
    (cond ((null target) 0)
          ((= buffer 0) (1+ (length name)))
          (t (w-control-text-out name buffer size wide?)))))

(define-win32-both w-get-text-extent ("gdi32.dll" ("GetTextExtentPoint32A") ("GetTextExtentPoint32W"))
    (dc text (count :int) size)
  "The SIZE of COUNT characters of TEXT in DC's font."
  (let ((target (w-dc-of dc)))
    (if (null target)
        0
        (let ((form (w-font-form-of (w-font-of target))))
          (w-put-u32 size (w-text-width form (w-counted-text text (max 0 count) wide?)))
          (w-put-u32 (+ size 4) (w-font-height form))
          1))))

(define-win32-both w-get-char-width ("gdi32.dll" ("GetCharWidth32A" "GetCharWidthA") ("GetCharWidth32W" "GetCharWidthW"))
    (dc (first :uint) (last :uint) buffer)
  "The advance widths of the characters FIRST to LAST in DC's font into the integers at BUFFER."
  (let ((target (w-dc-of dc)))
    (if (or (null target) (< last first))
        0
        (let ((form (w-font-form-of (w-font-of target))))
          (loop for code from first to last for at from buffer by 4
                do (w-put-u32 at (w-glyph/advance (w-glyph-of form code))))
          1))))

(define-win32 w-set-text-align ("gdi32.dll" "SetTextAlign") (dc (flags :uint))
  "Set DC's text alignment (TA_UPDATECP 1, TA_RIGHT 2, TA_CENTER 6, TA_BOTTOM 8, TA_BASELINE 24); the one before."
  (let ((target (w-dc-of dc)))
    (if target (prog1 (w-dc/text-align target) (setf (w-dc/text-align target) flags)) #xFFFFFFFF)))

(define-win32 w-get-text-align ("gdi32.dll" "GetTextAlign") (dc)
  "DC's text alignment."
  (let ((target (w-dc-of dc))) (if target (w-dc/text-align target) #xFFFFFFFF)))

(define-win32-both w-add-font-resource ("gdi32.dll" ("AddFontResourceA" "AddFontResourceExA") ("AddFontResourceW" "AddFontResourceExW"))
    (path)
  "Add the font file at the Windows path PATH for every program; the number of fonts added (0: none read)."
  (let* ((key (w-find-file (w-text-at path wide?))) (face (and key (w-font-face-at key))))
    (cond ((null face) 0)
          (t (call-with-mutex *w-font-lock* (lambda () (pushnew key *w-font-files* :test #'string=))) 1))))

;;; ---- text

(defun w-dc-text (dc x y string)
  "Draw STRING at X, Y of the W-DC DC in its font and colors (W-DC-DRAW-TEXT)."
  (w-dc-draw-text dc x y string))

(define-win32-both w-text-out ("gdi32.dll" ("TextOutA") ("TextOutW")) (dc (x :int) (y :int) text (count :int))
  "Draw COUNT characters of TEXT at X, Y of DC."
  (let ((object (w-dc-of dc)))
    (if object (progn (w-dc-text object x y (w-counted-text text count wide?)) 1) 0)))

(define-win32-both w-ext-text-out ("gdi32.dll" ("ExtTextOutA") ("ExtTextOutW"))
    (dc (x :int) (y :int) (options :uint) rect text (count :uint) advances)
  "Draw COUNT characters of TEXT at X, Y of DC: ETO_OPAQUE (2) fills the RECT at RECT with the background color
first, ETO_CLIPPED (4) keeps the text inside it, and the integers at ADVANCES, when given, are the characters'
advances."
  (let ((object (w-dc-of dc)))
    (if (null object)
        0
        (let ((box (and (/= rect 0) (w-get-rect rect)))
              (string (if (= text 0) "" (w-counted-text text count wide?))))
          (w-dc-draw-text object x y string
                          :advances (and (/= advances 0) (plusp count)
                                         (let ((b (w-read advances (* 4 count))))
                                           (loop for k below count collect (w-s32 (little-endian-u32 b (* 4 k))))))
                          :opaque-rect (and box (logtest options 2) box)
                          :clip-rect (and box (logtest options 4) box))
          1))))

(defun w-prefix-text (string)
  "STRING as DrawText shows it unless DT_NOPREFIX: an ampersand marks the next character, which is underlined, and
two make one; the text and the marked character's index (NIL: none)."
  (let ((out (make-string-output-stream)) (mark nil) (shown 0) (k 0) (n (length string)))
    (loop while (< k n)
          do (let ((c (char string k)))
               (cond ((and (char= c #\&) (< (1+ k) n) (char= (char string (1+ k)) #\&))
                      (write-char #\& out) (incf shown) (incf k 2))
                     ((and (char= c #\&) (< (1+ k) n)) (unless mark (setq mark shown)) (incf k))
                     (t (write-char c out) (incf shown) (incf k)))))
    (values (get-output-stream-string out) mark)))

(defun w-break-lines (form line limit)
  "LINE broken at spaces into lines no wider than LIMIT pixels in the font drawn as FORM (a word wider stays
whole)."
  (let ((words (split-sequence-of #\Space line)) (lines '()) (current nil))
    (dolist (word words)
      (let ((candidate (if current (concatenate 'string current " " word) word)))
        (if (and current (> (w-text-width form candidate) limit))
            (progn (push current lines) (setq current word))
            (setq current candidate))))
    (reverse (cons (or current "") lines))))

(define-win32-both w-draw-text ("user32.dll" ("DrawTextA") ("DrawTextW")) (dc text (count :int) rect (format :uint))
  "Draw TEXT (COUNT characters, -1 to its NUL) in the RECT at RECT of DC in its font: line by line at its newlines
and, with DT_WORDBREAK, at spaces to the rectangle's width; left, centered (DT_CENTER) or right (DT_RIGHT); with
DT_SINGLELINE one line, centered up and down by DT_VCENTER or at the bottom by DT_BOTTOM; an ampersand underlining
the next character unless DT_NOPREFIX.  DT_CALCRECT only sets RECT's right and bottom to the text's extent.  The
text's height."
  (let ((object (w-dc-of dc)))
    (if (null object)
        0
        (let* ((form (w-font-form-of (w-font-of object)))
               (string (w-counted-text text count wide?))
               (line-height (w-font-height form)))
          (destructuring-bind (x1 y1 x2 y2) (w-get-rect rect)
            (let* ((raw (if (logtest format #x20) (list (remove #\Newline (remove #\Return string)))
                            (mapcar (lambda (line) (remove #\Return line)) (split-sequence-of #\Newline string))))
                   (prefixed (mapcar (lambda (line)
                                       (if (logtest format #x800) (cons line nil)
                                           (multiple-value-bind (shown mark) (w-prefix-text line) (cons shown mark))))
                                     raw))
                   (lines (if (and (logtest format #x10) (not (logtest format #x20)))   ; DT_WORDBREAK
                              (mapcan (lambda (entry)
                                        (let ((broken (w-break-lines form (car entry) (- x2 x1))))
                                          (cons (cons (first broken) (cdr entry)) (mapcar (lambda (l) (cons l nil)) (rest broken)))))
                                      prefixed)
                              prefixed))
                   (height (* line-height (length lines))))
              (if (logtest format #x400)                                    ; DT_CALCRECT
                  (progn (w-put-rect rect (list x1 y1 (+ x1 (reduce #'max lines :key (lambda (l) (w-text-width form (car l))) :initial-value 0))
                                                (+ y1 height)))
                         height)
                  (let ((top (cond ((and (logtest format #x20) (logtest format 4)) (+ y1 (floor (- y2 y1 line-height) 2))) ; DT_VCENTER
                                   ((and (logtest format #x20) (logtest format 8)) (- y2 line-height))                    ; DT_BOTTOM
                                   (t y1)))
                        (saved (w-dc/text-align object)))
                    (setf (w-dc/text-align object) 0)
                    (unwind-protect
                         (loop for (line . mark) in lines for y from top by line-height
                               do (let* ((width (w-text-width form line))
                                         (x (cond ((logtest format 1) (+ x1 (floor (- x2 x1 width) 2)))  ; DT_CENTER
                                                  ((logtest format 2) (- x2 width))                      ; DT_RIGHT
                                                  (t x1))))
                                    (w-dc-draw-text object x y line :clip-rect (and (not (logtest format #x100)) (list x1 y1 x2 y2)))
                                    (when mark
                                      (let ((from (+ x (w-text-width form (subseq line 0 mark))))
                                            (to (+ x (w-text-width form (subseq line 0 (1+ mark))))))
                                        (w-surface-fill object (list from (+ y (w-font-form/ascent form) 1) to (+ y (w-font-form/ascent form) 2))
                                                        (w-colorref-pixel (w-dc/text-color object)))))))
                      (setf (w-dc/text-align object) saved))
                    height))))))))
