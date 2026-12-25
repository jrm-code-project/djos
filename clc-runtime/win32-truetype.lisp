;;; -*- mode: lisp; -*-
;;;; TrueType files for Win32 programs' fonts (D160; split from win32-fonts.lisp): the table directory, names, the
;;;; face (TT-FACE), cmap, hmtx, kern pairs (D161), glyph outlines simple and composite, and flattening them into
;;;; polygons.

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
  (glyphs (make-hash-table) :read-only t)
  ;; D161: the outlines' KIND (:TRUETYPE, :CFF or :BITMAP), what drawing CFF outlines takes (CFF-READ), a bitmap
  ;; font's sizes (W-STRIKEs), the x-height and cap height (font units, NIL when the OS/2 table has none), the kern
  ;; table's pairs (where they start and how many) and, once asked for, the pairs by character (TT-KERNING-PAIRS)
  (kind :truetype) (cff nil) (strikes '()) (x-height nil) (cap-height nil) (kern nil) (kern-count 0) (kerning nil)
  ;; D162: its programs run at each size (TT-SIZE-EXEC), by pixels to the em
  (programs (make-hash-table) :read-only t)
  ;; D163: its tables, an alist of (tag . offset); a variable font's instance's normalized coordinates (a vector by
  ;; fvar's axes, NIL for a font that does not vary), and its glyphs' advance deltas, by glyph, once worked out
  (tables '()) (coordinates nil) (advances (make-hash-table) :read-only t))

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
         (records (map-range 0 count
                    (lambda (k)
                      (let ((at (+ name-table 6 (* 12 k))))
                        (list (tt-u16 data at) (tt-u16 data (+ at 6)) (tt-u16 data (+ at 8)) (tt-u16 data (+ at 10)))))))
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
  "The TT-FACE of the TrueType or OpenType file KEY whose bytes are DATA (TrueType outlines, or PostScript ones in a
CFF table), or NIL when it is not one DJOS reads."
  (ignore-errors
   (let ((tag (tt-u32 data 0)))
     (when (member tag '(#x00010000 #x74727565 #x4F54544F))              ; 1.0, 'true', 'OTTO'
       (let* ((tables (tt-tables data)) (face (make-tt-face key data)))
         (flet ((table (name) (cdr (assoc name tables :test #'string=))))
           (let ((head (table "head")) (hhea (table "hhea")) (maxp (table "maxp")) (os2 (table "OS/2"))
                 (cmap (table "cmap")) (name (table "name")) (cff (table "CFF ")) (cff2 (table "CFF2")) (kern (table "kern")))
             (when (and head hhea maxp cmap (table "hmtx") (or cff cff2 (and (table "loca") (table "glyf"))))
               (setf (tt-face/tables face) tables
                     (tt-face/units face) (tt-u16 data (+ head 18))
                     (tt-face/long-loca face) (= (tt-s16 data (+ head 50)) 1)
                     (tt-face/ascent face) (tt-s16 data (+ hhea 4))
                     (tt-face/descent face) (- (tt-s16 data (+ hhea 6)))
                     (tt-face/widest face) (tt-u16 data (+ hhea 10))
                     (tt-face/metric-count face) (tt-u16 data (+ hhea 34))
                     (tt-face/glyph-count face) (tt-u16 data (+ maxp 4))
                     (tt-face/hmtx face) (table "hmtx") (tt-face/loca face) (or (table "loca") 0) (tt-face/glyf face) (or (table "glyf") 0)
                     (tt-face/italic face) (logtest (tt-u16 data (+ head 44)) 2)
                     (tt-face/weight face) (if (logtest (tt-u16 data (+ head 44)) 1) 700 400))
               (when cff
                 (setf (tt-face/kind face) :cff (tt-face/cff face) (cff-read data cff)))
               (when cff2
                 (setf (tt-face/kind face) :cff (tt-face/cff face) (cff2-read data cff2)))
               ;; GDI's cell: usWinAscent and usWinDescent; version 2's x-height and cap height
               (when os2
                 (setf (tt-face/weight face) (tt-u16 data (+ os2 4))
                       (tt-face/average face) (tt-s16 data (+ os2 2))
                       (tt-face/italic face) (or (tt-face/italic face) (logtest (tt-u16 data (+ os2 62)) 1))
                       (tt-face/ascent face) (tt-u16 data (+ os2 74))
                       (tt-face/descent face) (tt-u16 data (+ os2 76)))
                 (when (>= (tt-u16 data os2) 2)
                   (setf (tt-face/x-height face) (tt-s16 data (+ os2 86)) (tt-face/cap-height face) (tt-s16 data (+ os2 88)))))
               (when (zerop (tt-face/average face)) (setf (tt-face/average face) (floor (tt-face/widest face) 2)))
               (when name
                 (setf (tt-face/family face) (tt-name data name 1) (tt-face/subfamily face) (tt-name data name 2)))
               ;; the kern table's first horizontal format 0 subtable (version 0, as GDI reads it)
               (when (and kern (= (tt-u16 data kern) 0) (plusp (tt-u16 data (+ kern 2))))
                 (let ((sub (+ kern 4)))
                   (when (= (logand (tt-u16 data (+ sub 4)) #xFF03) 1)
                     (setf (tt-face/kern face) (+ sub 14) (tt-face/kern-count face) (tt-u16 data (+ sub 6))))))
               ;; the character map: Windows' full Unicode one, else its BMP one, else Unicode's, else symbols
               (let* ((count (tt-u16 data (+ cmap 2)))
                      (maps (map-range 0 count
                              (lambda (k)
                                (let ((at (+ cmap 4 (* 8 k))))
                                  (list (tt-u16 data at) (tt-u16 data (+ at 2)) (+ cmap (tt-u32 data (+ at 4))))))))
                      (chosen (or (find-if (lambda (m) (and (= (first m) 3) (= (second m) 10))) maps)
                                  (find-if (lambda (m) (and (= (first m) 3) (= (second m) 1))) maps)
                                  (find-if (lambda (m) (= (first m) 0)) maps)
                                  (find-if (lambda (m) (and (= (first m) 3) (= (second m) 0))) maps))))
                 (when chosen
                   (let ((format (tt-u16 data (third chosen))))
                     (when (member format '(4 12))
                       (setf (tt-face/cmap-format face) format (tt-face/cmap face) (third chosen))))))
               (and (tt-face/cmap-format face) face)))))))))

(defun tt-map-codes (face function)
  "Call FUNCTION with each character code FACE's character map maps and its glyph (format 4 or 12)."
  (let ((data (tt-face/data face)) (at (tt-face/cmap face)))
    (case (tt-face/cmap-format face)
      (4 (let* ((pairs (floor (tt-u16 data (+ at 6)) 2)) (ends (+ at 14)) (starts (+ ends (* 2 pairs) 2))
                (deltas (+ starts (* 2 pairs))) (offsets (+ deltas (* 2 pairs))))
           (dotimes (k pairs)
             (let ((start (tt-u16 data (+ starts (* 2 k)))) (end (tt-u16 data (+ ends (* 2 k))))
                   (delta (tt-u16 data (+ deltas (* 2 k)))) (range (tt-u16 data (+ offsets (* 2 k)))))
               (unless (= start #xFFFF)
                 (do ((code start (1+ code))) ((> code end))
                   (let ((glyph (if (zerop range)
                                    (ldb (byte 16 0) (+ code delta))
                                    (let ((g (tt-u16 data (+ offsets (* 2 k) range (* 2 (- code start))))))
                                      (if (zerop g) 0 (ldb (byte 16 0) (+ g delta)))))))
                     (unless (zerop glyph) (funcall function code glyph)))))))))
      (12 (dotimes (k (tt-u32 data (+ at 12)))
            (let* ((g (+ at 16 (* 12 k))) (start (tt-u32 data g)))
              (do ((code start (1+ code))) ((> code (tt-u32 data (+ g 4))))
                (funcall function code (+ (tt-u32 data (+ g 8)) (- code start))))))))))

(defun tt-kerning-pairs (face)
  "FACE's kerning pairs, (first-code second-code amount) with the amount in font units, in its kern table's order,
worked out once: a pair whose glyphs no character maps to is left out."
  (or (tt-face/kerning face)
      (setf (tt-face/kerning face)
            (let ((data (tt-face/data face)) (at (tt-face/kern face)) (wanted (make-hash-table)) (codes (make-hash-table)))
              (if (null at)
                  :none
                  (progn
                    (dotimes (k (tt-face/kern-count face))
                      (setf (gethash (tt-u16 data (+ at (* 6 k))) wanted) t (gethash (tt-u16 data (+ at (* 6 k) 2)) wanted) t))
                    (tt-map-codes face (lambda (code glyph)
                                         (when (and (gethash glyph wanted) (not (gethash glyph codes)))
                                           (setf (gethash glyph codes) code))))
                    (or (remove nil
                                (map-range 0 (tt-face/kern-count face)
                                  (lambda (k)
                                    (let* ((first (gethash (tt-u16 data (+ at (* 6 k))) codes))
                                           (second (gethash (tt-u16 data (+ at (* 6 k) 2)) codes)))
                                      (and first second (list first second (tt-s16 data (+ at (* 6 k) 4))))))))
                        :none)))))))

(defun tt-glyph-index (face code)
  "The glyph of the character CODE in FACE, 0 (the missing glyph) when it has none."
  (let ((data (tt-face/data face)) (at (tt-face/cmap face)))
    (case (tt-face/cmap-format face)
      (4 (let* ((pairs (tt-u16 data (+ at 6))) (ends (+ at 14)) (starts (+ ends pairs 2))
                (deltas (+ starts pairs)) (offsets (+ deltas pairs)))
           (let next ((k 0))
             (cond ((>= k (floor pairs 2)) 0)
                   ((< (tt-u16 data (+ ends (* 2 k))) code) (next (1+ k)))
                   (t (let ((start (tt-u16 data (+ starts (* 2 k)))))
                        (if (< code start)
                            0
                            (let ((delta (tt-u16 data (+ deltas (* 2 k))))
                                  (range (tt-u16 data (+ offsets (* 2 k)))))
                              (if (zerop range)
                                  (ldb (byte 16 0) (+ code delta))
                                  (let ((glyph (tt-u16 data (+ offsets (* 2 k) range (* 2 (- code start))))))
                                    (if (zerop glyph) 0 (ldb (byte 16 0) (+ glyph delta)))))))))))))
      (12 (let ((groups (tt-u32 data (+ at 12))))
            (or (let next ((k 0))
                  (and (< k groups)
                       (let ((g (+ at 16 (* 12 k))))
                         (if (<= (tt-u32 data g) code (tt-u32 data (+ g 4)))
                             (+ (tt-u32 data (+ g 8)) (- code (tt-u32 data g)))
                             (next (1+ k))))))
                0)))
      (t 0))))

(defun tt-advance (face glyph)
  "The advance width of GLYPH in FACE, in font units, at a variable font's instance its own (D163)."
  (let* ((data (tt-face/data face)) (n (tt-face/metric-count face))
         (width (tt-u16 data (+ (tt-face/hmtx face) (* 4 (min glyph (1- n)))))))
    (if (tt-face/coordinates face) (+ width (tt-advance-delta face glyph)) width)))

(defun tt-glyph-span (face glyph)
  "Where GLYPH's outline is in FACE's data, and its length (0: an empty glyph)."
  (let ((data (tt-face/data face)) (loca (tt-face/loca face)))
    (if (>= glyph (tt-face/glyph-count face))
        (values 0 0)
        (flet ((offset (k) (if (tt-face/long-loca face) (tt-u32 data (+ loca (* 4 k))) (* 2 (tt-u16 data (+ loca (* 2 k)))))))
          (let ((start (offset glyph)))
            (values (+ (tt-face/glyf face) start) (- (offset (1+ glyph)) start)))))))

(defun tt-contours (face glyph &optional (depth 0))
  "GLYPH's contours in FACE, in font units: a list of contours, each a list of (x y kind), KIND T for a point on the
outline, NIL for a quadratic control point (TrueType) and :CUBIC for each of the two before a cubic curve's end (CFF)."
  (if (eq (tt-face/kind face) :cff)
      (cff-contours face glyph)
      (multiple-value-bind (at length) (tt-glyph-span face glyph)
        (if (or (zerop length) (> depth 8))
            '()
            (let* ((data (tt-face/data face)) (count (tt-s16 data at)))
              (cond ((minusp count) (tt-composite-contours face data (+ at 10) depth glyph))
                    ((tt-face/coordinates face) (tt-vary-contours face glyph (tt-simple-contours data at count)))
                    (t (tt-simple-contours data at count))))))))

(defun tt-simple-contours (data at count)
  "The contours of the simple glyph at AT of DATA with COUNT contours."
  (let* ((ends (map-range 0 count (lambda (k) (tt-u16 data (+ at 10 (* 2 k))))))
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
                (cons (map-range start (1+ (first ends))
                        (lambda (k) (list (aref xs k) (aref ys k) (logtest (aref flags k) 1))))
                      contours))))))

(defun tt-composite-contours (face data p depth glyph)
  "The contours of the composite GLYPH whose components start at P of DATA: each component's, moved and scaled
(a variable font's instance moving the components as its variation says, D163)."
  (let ((contours '()) (component 0))
    (multiple-value-bind (shift-x shift-y) (tt-component-shifts face glyph p)
    (let next ()
      (let* ((flags (tt-u16 data p)) (glyph (tt-u16 data (+ p 2))) (q (+ p 4))
             (dx 0) (dy 0) (a 1) (b 0) (c 0) (d 1))
        (if (logtest flags 1)                                            ; ARG_1_AND_2_ARE_WORDS
            (progn (setq dx (tt-s16 data q) dy (tt-s16 data (+ q 2))) (incf q 4))
            (progn (setq dx (let ((v (aref data q))) (if (> v 127) (- v 256) v))
                         dy (let ((v (aref data (1+ q)))) (if (> v 127) (- v 256) v)))
                   (incf q 2)))
        (unless (logtest flags 2) (setq dx 0 dy 0))                     ; point matching: not here
        (when (and shift-x (logtest flags 2))
          (incf dx (aref shift-x component)) (incf dy (aref shift-y component)))
        (incf component)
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
        (when (logtest flags #x20) (next)))))                        ; MORE_COMPONENTS
    (reverse contours)))

(defun tt-flatten (contour transform &optional fine?)
  "CONTOUR, (x y kind) points in font units (TT-CONTOURS), as a closed polygon of pixel points (x . y), TRANSFORM a
function of (x y) giving them: quadratic arcs (an implicit point on the outline between two control points) and
cubic ones become short lines, of about a third of a pixel, or with FINE? a sixteenth (D164: a bitmap without
antialiasing lights a pixel by its center, and a coarse chord leaves out centers just inside a convex arc)."
  (let* ((points (coerce (mapcar (lambda (p) (multiple-value-bind (x y) (funcall transform (first p) (second p)) (list x y (third p))))
                                 contour)
                         'vector))
         (n (length points)) (out '()))
    (when (>= n 2)
      (flet ((point (k) (aref points (mod k n)))
             (on? (p) (eq (third p) t))
             (mid (p q) (list (/ (+ (first p) (first q)) 2) (/ (+ (second p) (second q)) 2) t))
             (step-count (from to)
               (let ((length (+ (abs (- (first to) (first from))) (abs (- (second to) (second from))))))
                 (if fine?
                     (max 2 (min 512 (ceiling (* 16 length))))
                     (max 2 (min 16 (ceiling length 3)))))))
        (let* ((first-on (position-if #'on? points))
               (start (if first-on (point first-on) (mid (point 0) (point 1))))
               (base (or first-on 0)))
          (push (cons (first start) (second start)) out)
          (let ((current start))
            (do ((k 1 (1+ k))) ((> k n))
              (let ((p (point (+ base k))))
                (cond ((on? p) (push (cons (first p) (second p)) out) (setq current p))
                      ((eq (third p) :cubic)
                       (let* ((q (point (+ base k 1))) (end (point (+ base k 2))) (steps (step-count current end)))
                         (do ((i 1 (1+ i))) ((> i steps))
                           (let* ((u (/ i steps)) (v (- 1 u)))
                             (flet ((at (key) (+ (* v v v (funcall key current)) (* 3 v v u (funcall key p))
                                                 (* 3 v u u (funcall key q)) (* u u u (funcall key end)))))
                               (push (cons (at #'first) (at #'second)) out))))
                         (setq current end)
                         (incf k 2)))
                      (t (let* ((following (point (+ base k 1)))
                                (end (if (on? following) following (mid p following)))
                                (steps (step-count current end)))
                           (do ((i 1 (1+ i))) ((> i steps))
                             (let* ((u (/ i steps)) (v (- 1 u)))
                               (push (cons (+ (* v v (first current)) (* 2 u v (first p)) (* u u (first end)))
                                           (+ (* v v (second current)) (* 2 u v (second p)) (* u u (second end))))
                                     out)))
                           (setq current end)
                           (when (on? following) (incf k)))))))))))
    (reverse out)))
