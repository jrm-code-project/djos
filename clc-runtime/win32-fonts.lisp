;;; -*- mode: lisp; -*-
;;;; Fonts and text for Win32 programs (D160).  A font is the kernel's 8 by 16 font scaled to any size, with
;;;; synthetic bold (each column struck twice), italic (rows slanted) and underline and strikeout lines; or, when
;;;; the face asked for (or its substitute, Raph Levien's Inconsolata, as Windows' FontSubstitutes key gives one) is
;;;; a TrueType file in the program's C:\Windows\Fonts or one AddFontResourceEx added, that font: its outlines (quadratic contours, simple
;;;; and composite glyphs) rasterized with antialiasing (four subrows a pixel, exact coverage along each), bold and
;;;; italic from the family's own faces or made the same synthetic way.  Glyphs are kept once made.  TextOut,
;;;; ExtTextOut, DrawText, GetTextExtentPoint32, GetTextMetrics, GetCharWidth32 and GetTextFace measure and draw
;;;; with the DC's font, its text alignment, text and background colors and background mode.  D161: OpenType fonts
;;;; of PostScript outlines (a CFF table, its Type 2 charstrings: cubic contours), bitmap fonts (.fon: FONT resources
;;;; of an NE module, each size a W-STRIKE, scaled by whole numbers), outlines hinted up and down (TT-HINT: horizontal
;;;; edges and stems on whole pixels), the LOGFONT's quality (antialiased, not antialiased, ClearType: three
;;;; filtered coverages a pixel) and the kern table's pairs (GetKerningPairs).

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
                    (or (loop for k below (tt-face/kern-count face)
                              for first = (gethash (tt-u16 data (+ at (* 6 k))) codes)
                              for second = (gethash (tt-u16 data (+ at (* 6 k) 2)) codes)
                              when (and first second)
                                collect (list first second (tt-s16 data (+ at (* 6 k) 4))))
                        :none)))))))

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

(defun tt-composite-contours (face data p depth glyph)
  "The contours of the composite GLYPH whose components start at P of DATA: each component's, moved and scaled
(a variable font's instance moving the components as its variation says, D163)."
  (let ((contours '()) (component 0))
    (multiple-value-bind (shift-x shift-y) (tt-component-shifts face glyph p)
    (loop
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
        (unless (logtest flags #x20) (return)))))                        ; MORE_COMPONENTS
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

;;; ---- PostScript outlines (D161): the CFF table and Type 2 charstrings

(defun cff-index (data at &optional wide?)
  "The CFF INDEX at AT of DATA: a vector of (start . end) of its objects, and where the INDEX ends.  WIDE?: CFF2's,
whose count is 32 bits (D163)."
  (let* ((head (if wide? 4 2)) (count (if wide? (tt-u32 data at) (tt-u16 data at))))
    (if (zerop count)
        (values (vector) (+ at head))
        (let* ((size (aref data (+ at head))) (offsets (+ at head 1)) (base (+ offsets (* size (1+ count)) -1))
               (objects (make-array count)))
          (flet ((offset (k) (let ((n 0)) (dotimes (b size n) (setq n (+ (ash n 8) (aref data (+ offsets (* k size) b))))))))
            (dotimes (k count) (setf (aref objects k) (cons (+ base (offset k)) (+ base (offset (1+ k))))))
            (values objects (+ base (offset count))))))))

(defun cff-dict (data start end)
  "The CFF DICT from START to END of DATA: an alist of (operator . operands), an escaped operator 12 N as 1200 + N
(real operands read as 0: DJOS uses none); CFF2's vsindex, blend and vstore are 22, 23 and 24."
  (let ((operands '()) (entries '()) (p start))
    (do () ((>= p end) entries)
      (let ((b (aref data p)))
        (cond ((<= b 24)
               (let ((operator (if (= b 12) (progn (incf p) (+ 1200 (aref data p))) b)))
                 (push (cons operator (reverse operands)) entries)
                 (setq operands '())
                 (incf p)))
              ((= b 28) (push (tt-s16 data (1+ p)) operands) (incf p 3))
              ((= b 29) (push (let ((v (tt-u32 data (1+ p)))) (if (logbitp 31 v) (- v (ash 1 32)) v)) operands) (incf p 5))
              ((= b 30)
               (incf p)
               (do ((done nil)) (done)
                 (let ((nibbles (aref data p)))
                   (incf p)
                   (setq done (or (= (logand nibbles 15) 15) (= (ash nibbles -4) 15)))))
               (push 0 operands))
              ((<= 32 b 246) (push (- b 139) operands) (incf p))
              ((<= 247 b 250) (push (+ (* (- b 247) 256) (aref data (1+ p)) 108) operands) (incf p 2))
              ((<= 251 b 254) (push (- (- (* (- b 251) 256)) (aref data (1+ p)) 108) operands) (incf p 2))
              (t (incf p)))))))

(defun cff-fd-select (data at count)
  "The font dict of each of COUNT glyphs by the CFF FDSelect at AT of DATA (format 0 or 3, or CFF2's 4): a vector."
  (let ((select (make-array count :initial-element 0)))
    (case (aref data at)
      (0 (dotimes (k count) (setf (aref select k) (aref data (+ at 1 k)))))
      (3 (let ((ranges (tt-u16 data (+ at 1))))
           (dotimes (k ranges)
             (let ((first (tt-u16 data (+ at 3 (* 3 k)))) (fd (aref data (+ at 5 (* 3 k))))
                   (end (tt-u16 data (+ at 3 (* 3 (1+ k))))))
               (do ((g first (1+ g))) ((or (>= g end) (>= g count))) (setf (aref select g) fd))))))
      (4 (let ((ranges (tt-u32 data (+ at 1))))
           (dotimes (k ranges)
             (let ((first (tt-u32 data (+ at 5 (* 6 k)))) (fd (tt-u16 data (+ at 9 (* 6 k))))
                   (end (tt-u32 data (+ at 5 (* 6 (1+ k))))))
               (do ((g first (1+ g))) ((or (>= g end) (>= g count))) (setf (aref select g) fd)))))))
    select))

(defun cff-read (data at)
  "What drawing the CFF table at AT of DATA takes: (charstrings global-subroutines local-subroutines select cff2?
store vsindexes), the INDEXes as CFF-INDEX gives them, the local subroutines a vector by font dict, SELECT a vector
of each glyph's font dict (a CID-keyed font's FDSelect) or NIL (one font dict); the last three are CFF2's
(CFF2-READ), NIL here."
  (multiple-value-bind (names after) (cff-index data (+ at (aref data (+ at 2))))
    (declare (ignore names))
    (multiple-value-bind (tops after) (cff-index data after)
      (multiple-value-bind (strings after) (cff-index data after)
        (declare (ignore strings))
        (let* ((globals (cff-index data after))
               (top (cff-dict data (car (aref tops 0)) (cdr (aref tops 0))))
               (charstrings (cff-index data (+ at (first (cdr (assoc 17 top))))))
               (fd-array (cdr (assoc 1236 top))) (fd-select (cdr (assoc 1237 top))))
          (flet ((locals (private)
                   ;; PRIVATE is (size offset); its Subrs are at its own start plus their offset
                   (if (null private)
                       (vector)
                       (let* ((start (+ at (second private))) (dict (cff-dict data start (+ start (first private))))
                              (subrs (cdr (assoc 19 dict))))
                         (if subrs (values (cff-index data (+ start (first subrs)))) (vector))))))
            (if (and fd-array fd-select)
                (let ((fds (cff-index data (+ at (first fd-array)))))
                  (list charstrings globals
                        (map 'vector (lambda (span) (locals (cdr (assoc 18 (cff-dict data (car span) (cdr span)))))) fds)
                        (cff-fd-select data (+ at (first fd-select)) (length charstrings))
                        nil nil nil))
                (list charstrings globals (vector (locals (cdr (assoc 18 top)))) nil nil nil nil))))))))

(defun cff2-read (data at)
  "What drawing the CFF2 table at AT of DATA takes (D163), as CFF-READ says: CFF2? true, STORE where its item
variation store is (NIL: the font does not vary) and VSINDEXES each font dict's vsindex (its Private DICT's, else
0).  CFF2 has no Name or String INDEX, 32-bit INDEX counts and a Top DICT of a length the header gives."
  (let* ((top-start (+ at (aref data (+ at 2)))) (top-end (+ top-start (tt-u16 data (+ at 3))))
         (top (cff-dict data top-start top-end))
         (globals (cff-index data top-end t))
         (charstrings (cff-index data (+ at (first (cdr (assoc 17 top)))) t))
         (fd-array (cdr (assoc 1236 top))) (fd-select (cdr (assoc 1237 top))) (vstore (cdr (assoc 24 top)))
         (fds (if fd-array (cff-index data (+ at (first fd-array)) t) (vector)))
         ;; each font dict's Private DICT and where it starts: its Subrs are at its start plus their offset
         (privates (map 'vector (lambda (span)
                                  (let ((private (cdr (assoc 18 (cff-dict data (car span) (cdr span))))))
                                    (if private
                                        (let ((start (+ at (second private))))
                                          (cons (cff-dict data start (+ start (first private))) start))
                                        (cons '() 0))))
                        fds)))
    (list charstrings globals
          (if (zerop (length privates))
              (vector (vector))
              (map 'vector (lambda (private)
                             (let ((subrs (cdr (assoc 19 (car private)))))
                               (if subrs (values (cff-index data (+ (cdr private) (first subrs)) t)) (vector))))
                   privates))
          (and fd-select (> (length fds) 1) (cff-fd-select data (+ at (first fd-select)) (length charstrings)))
          t
          (and vstore (+ at (first vstore) 2))                          ; past the VariationStore's length
          (map 'vector (lambda (private) (let ((v (cdr (assoc 22 (car private))))) (if v (first v) 0))) privates))))

(defun cff-contours (face glyph)
  "GLYPH's contours in FACE's CFF outlines by running its Type 2 charstring, in font units, as TT-CONTOURS gives
them: points on the outline and :CUBIC control points.  Hints are skipped (TT-HINT finds edges itself), and so is
the width a charstring may begin with (hmtx has the advance).  CFF2's charstrings (D163) have no width and no
endchar, and blend their operands by the item variation store's regions at the face's coordinates."
  (destructuring-bind (charstrings globals locals select cff2? store vsindexes) (tt-face/cff face)
    (if (>= glyph (length charstrings))
        '()
        (let* ((data (tt-face/data face))
               (fd (min (if select (aref select glyph) 0) (1- (length locals))))
               (local (aref locals fd))
               (vsindex (if (and vsindexes (< fd (length vsindexes))) (aref vsindexes fd) 0)) (scalars nil)
               (stack '()) (x 0) (y 0) (stems 0) (width? cff2?) (ended nil) (depth 0)
               (contour '()) (contours '()))
          (labels ((bias (index) (let ((n (length index))) (cond ((< n 1240) 107) ((< n 33900) 1131) (t 32768))))
                   (close-contour () (when contour (push (reverse contour) contours) (setq contour '())))
                   (point (kind) (push (list x y kind) contour))
                   (move (dx dy) (close-contour) (incf x dx) (incf y dy) (point t))
                   (line (dx dy) (incf x dx) (incf y dy) (point t))
                   (curve (a b c d e f)
                     (incf x a) (incf y b) (point :cubic) (incf x c) (incf y d) (point :cubic) (incf x e) (incf y f) (point t))
                   (take () (prog1 (reverse stack) (setq stack '())))
                   (blend ()
                     ;; N values, then N times K deltas, K the regions of the vsindex's item variation data
                     (let* ((n (pop stack))
                            (scalars (or scalars
                                         (setq scalars (if store
                                                           (tt-region-scalars data store (tt-face/coordinates face) vsindex)
                                                           (vector)))))
                            (k (length scalars)) (all (reverse stack))
                            (base (max 0 (- (length all) (* n (1+ k)))))
                            (deltas (coerce (nthcdr (+ base n) all) 'vector))
                            (i -1)
                            (blended (mapcar (lambda (value)
                                               (incf i)
                                               (let ((sum value))
                                                 (dotimes (j k sum)
                                                   (let ((d (+ (* i k) j)))
                                                     (when (< d (length deltas))
                                                       (incf sum (* (aref scalars j) (aref deltas d))))))))
                                             (subseq all base (min (length all) (+ base n))))))
                       (setq stack (reverse (append (subseq all 0 base) blended)))))
                   (arguments (width-there?)
                     ;; the first stack-clearing operator may begin with the glyph's width
                     (let ((arguments (take)))
                       (if (and width-there? (not width?)) (progn (setq width? t) (rest arguments)) (progn (setq width? t) arguments))))
                   (lines (arguments horizontal)
                     (dolist (d arguments) (if horizontal (line d 0) (line 0 d)) (setq horizontal (not horizontal))))
                   (alternating (arguments vertical)
                     (do ((a arguments)) ((< (length a) 4))
                       (let ((last? (= (length a) 5)))
                         ;; a curve that starts upright ends level, and the other way round
                         (if vertical
                             (curve 0 (first a) (second a) (third a) (fourth a) (if last? (fifth a) 0))
                             (curve (first a) 0 (second a) (third a) (if last? (fifth a) 0) (fourth a)))
                         (setq a (nthcdr (if last? 5 4) a) vertical (not vertical)))))
                   (flex (operator a)
                     (case operator
                       (35 (when (>= (length a) 12) (apply #'curve (subseq a 0 6)) (apply #'curve (subseq a 6 12))))
                       (34 (when (>= (length a) 7)
                             (destructuring-bind (dx1 dx2 dy2 dx3 dx4 dx5 dx6 &rest more) a
                               (declare (ignore more))
                               (curve dx1 0 dx2 dy2 dx3 0) (curve dx4 0 dx5 (- dy2) dx6 0))))
                       (36 (when (>= (length a) 9)
                             (destructuring-bind (dx1 dy1 dx2 dy2 dx3 dx4 dx5 dy5 dx6 &rest more) a
                               (declare (ignore more))
                               (curve dx1 dy1 dx2 dy2 dx3 0) (curve dx4 0 dx5 dy5 dx6 (- (+ dy1 dy2 dy5))))))
                       (37 (when (>= (length a) 11)
                             (let ((dx (+ (nth 0 a) (nth 2 a) (nth 4 a) (nth 6 a) (nth 8 a)))
                                   (dy (+ (nth 1 a) (nth 3 a) (nth 5 a) (nth 7 a) (nth 9 a))))
                               (apply #'curve (subseq a 0 6))
                               (if (> (abs dx) (abs dy))
                                   (curve (nth 6 a) (nth 7 a) (nth 8 a) (nth 9 a) (nth 10 a) (- dy))
                                   (curve (nth 6 a) (nth 7 a) (nth 8 a) (nth 9 a) (- dx) (nth 10 a))))))))
                   (call (index k)
                     (let ((k (+ k (bias index))))
                       (when (and (< -1 k (length index)) (< depth 10))
                         (incf depth)
                         (run (car (aref index k)) (cdr (aref index k)))
                         (decf depth))))
                   (run (start end)
                     (let ((p start))
                       (loop
                         (when (or ended (>= p end)) (return))
                         (let ((b (aref data p)))
                           (cond ((= b 28) (push (tt-s16 data (1+ p)) stack) (incf p 3))
                                 ((= b 255) (push (/ (let ((v (tt-u32 data (1+ p)))) (if (logbitp 31 v) (- v (ash 1 32)) v)) 65536.0) stack)
                                  (incf p 5))
                                 ((<= 32 b 246) (push (- b 139) stack) (incf p))
                                 ((<= 247 b 250) (push (+ (* (- b 247) 256) (aref data (1+ p)) 108) stack) (incf p 2))
                                 ((<= 251 b 254) (push (- (- (* (- b 251) 256)) (aref data (1+ p)) 108) stack) (incf p 2))
                                 (t
                                  (incf p)
                                  (case b
                                    ((1 3 18 23) (incf stems (floor (length (arguments (oddp (length stack)))) 2)))
                                    ((19 20) (incf stems (floor (length (arguments (oddp (length stack)))) 2))
                                     (incf p (ceiling stems 8)))
                                    (21 (let ((a (arguments (> (length stack) 2)))) (move (first a) (second a))))
                                    (22 (let ((a (arguments (> (length stack) 1)))) (move (first a) 0)))
                                    (4 (let ((a (arguments (> (length stack) 1)))) (move 0 (first a))))
                                    (5 (do ((a (take) (cddr a))) ((null (cdr a))) (line (first a) (second a))))
                                    (6 (lines (take) t))
                                    (7 (lines (take) nil))
                                    (8 (do ((a (take) (nthcdr 6 a))) ((< (length a) 6)) (apply #'curve (subseq a 0 6))))
                                    (24 (let ((a (take)))
                                          (do () ((< (length a) 8)) (apply #'curve (subseq a 0 6)) (setq a (nthcdr 6 a)))
                                          (when (cdr a) (line (first a) (second a)))))
                                    (25 (let ((a (take)))
                                          (do () ((< (length a) 8)) (line (first a) (second a)) (setq a (cddr a)))
                                          (when (>= (length a) 6) (apply #'curve (subseq a 0 6)))))
                                    (26 (let* ((a (take)) (dx (if (oddp (length a)) (pop a) 0)))
                                          (do () ((< (length a) 4))
                                            (curve dx (first a) (second a) (third a) 0 (fourth a))
                                            (setq dx 0 a (nthcdr 4 a)))))
                                    (27 (let* ((a (take)) (dy (if (oddp (length a)) (pop a) 0)))
                                          (do () ((< (length a) 4))
                                            (curve (first a) dy (second a) (third a) (fourth a) 0)
                                            (setq dy 0 a (nthcdr 4 a)))))
                                    (30 (alternating (take) t))
                                    (31 (alternating (take) nil))
                                    (10 (call local (pop stack)))
                                    (29 (call globals (pop stack)))
                                    (11 (return))
                                    (14 (arguments (oddp (length stack))) (close-contour) (setq ended t) (return))
                                    (12 (let ((operator (aref data p))) (incf p) (flex operator (take))))
                                    (16 (if cff2? (blend) (setq stack '())))
                                    (15 (if cff2? (setq vsindex (pop stack) scalars nil) (setq stack '())))
                                    (t (setq stack '()))))))))))
            (let ((span (aref charstrings glyph))) (run (car span) (cdr span)))
            (close-contour)
            (reverse contours))))))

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
    (loop for k below (tt-u16 data (+ fvar 8))
          collect (let ((at (+ axes (* size k))))
                    (list (map 'string #'code-char (subseq data at (+ at 4)))
                          (tt-fixed data (+ at 4)) (tt-fixed data (+ at 8)) (tt-fixed data (+ at 12)))))))

(defun tt-instances (data fvar)
  "The named instances of the fvar table at FVAR of DATA: a list of (subfamily-name-id coordinates), the
coordinates a list by axis, user coordinates."
  (let* ((axis-count (tt-u16 data (+ fvar 8)))
         (at (+ fvar (tt-u16 data (+ fvar 4)) (* axis-count (tt-u16 data (+ fvar 10)))))
         (size (tt-u16 data (+ fvar 14))))
    (loop for k below (tt-u16 data (+ fvar 12))
          collect (let ((instance (+ at (* size k))))
                    (list (tt-u16 data instance)
                          (loop for a below axis-count collect (tt-fixed data (+ instance 4 (* 4 a)))))))))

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
  (let ((marked (loop for k from start to end when (aref given k) collect k)) (n (1+ (- end start))))
    (cond ((null marked))
          ((null (rest marked))
           (let ((d (aref deltas (first marked))))
             (loop for k from start to end unless (aref given k) do (setf (aref deltas k) (truncate d)))))
          (t
           (loop for (a b) on (append marked (list (first marked))) while b
                 do (let ((x1 (aref coordinates a)) (x2 (aref coordinates b)) (d1 (aref deltas a)) (d2 (aref deltas b)))
                      (when (> x1 x2) (rotatef x1 x2) (rotatef d1 d2))
                      (do ((k (+ start (mod (- (1+ a) start) n)) (+ start (mod (- (1+ k) start) n)))) ((= k b))
                        (let ((x (aref coordinates k)))
                          (setf (aref deltas k)
                                (truncate (cond ((<= x x1) d1)
                                                ((>= x x2) d2)
                                                (t (+ d1 (/ (* (- d2 d1) (- x x1)) (- x2 x1)))))))))))))))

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
         (axis-values (loop for k below value-count
                       for at = (+ value-offsets (tt-u16 data (+ value-offsets (* 2 k))))
                       for format = (tt-u16 data at)
                       when (member format '(1 2 3))
                         collect (list (tt-u16 data (+ at 2)) (tt-u16 data (+ at 4)) (tt-u16 data (+ at 6))
                                       (tt-fixed data (+ at 8))
                                       (if (= format 2) (tt-fixed data (+ at 12)) (tt-fixed data (+ at 8)))
                                       (if (= format 2) (tt-fixed data (+ at 16)) (tt-fixed data (+ at 8))))))
         (order (sort (loop for a below axis-count collect a) #'<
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
                            (loop for k below n
                                  collect (let ((p (aref polygon k)) (q (aref polygon (mod (1+ k) n))))
                                            (list (car p) (cdr p) (car q) (cdr q) polygon k)))))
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

;;; ---- TrueType instructions (D162): the fpgm, prep and glyph programs that hint a font's outlines

(define-condition tt-program-error (error)
  ((reason :initarg :reason :reader tt-program-error-reason))
  (:report (lambda (condition stream) (format stream "TrueType program: ~A" (tt-program-error-reason condition))))
  (:documentation "A font's program did what DJOS cannot run: the glyph is hinted the autohinter's way instead."))

(defvar *tt-program-trace* nil
  "True: say why a font's program was given up (D162), on *ERROR-OUTPUT*.")

(defun tt-given-up (where condition)
  "A font's program failed WHERE (:size or :glyph) with CONDITION: said when *TT-PROGRAM-TRACE*; NIL."
  (when *tt-program-trace* (format *error-output* "~&;; TrueType ~(~A~): ~A~%" where condition))
  nil)

(defun tt-fail (reason)
  "Give up on the program running: REASON."
  (error 'tt-program-error :reason reason))

(defstruct (tt-zone (:conc-name tt-zone/) (:constructor make-tt-zone (org-x org-y cur-x cur-y units-x units-y touch on ends))
                    (:copier nil))
  "A zone's points, in 26.6 pixels: original (the outline scaled), current (as hinted so far), and the outline's own
font units; whether each is touched (bit 0 in x, bit 1 in y) and on the outline; the last point of each contour."
  (org-x nil :read-only t) (org-y nil :read-only t) (cur-x nil :read-only t) (cur-y nil :read-only t)
  (units-x nil :read-only t) (units-y nil :read-only t) (touch nil :read-only t) (on nil :read-only t)
  (ends nil :read-only t))

(defun tt-new-zone (count &optional (ends #()))
  "A zone of COUNT points at the origin, its contours ending at ENDS."
  (flet ((v () (make-array count :initial-element 0)))
    (make-tt-zone (v) (v) (v) (v) (v) (v) (v) (make-array count :initial-element t) ends)))

(defstruct (tt-exec (:conc-name tt-exec/) (:constructor make-tt-exec ()) (:copier nil))
  "The state of a font's programs at one size: the stack, the control values (26.6), storage, functions and
instruction definitions, the zones (twilight 0, glyph 1), and the graphics state."
  (ppem 0) (scale 1.0)
  (coordinates nil)                                   ; D163: a variable font's instance's (GETVARIATION)
  (stack (make-array 64 :initial-element 0)) (sp 0)
  (cvt #()) (storage #())
  (functions (make-hash-table)) (idefs (make-hash-table))
  (zones (vector nil nil))
  (steps 0) (depth 0)
  ;; the graphics state
  (fv-x 0.0) (fv-y 1.0) (pv-x 0.0) (pv-y 1.0) (dv-x 0.0) (dv-y 1.0)
  (rp0 0) (rp1 0) (rp2 0) (zp0 1) (zp1 1) (zp2 1)
  (loop-count 1) (min-distance 64)
  (period 64) (phase 0) (threshold 32) (rounding t)
  (cut-in 68) (sw-cut-in 0) (sw-value 0) (auto-flip t) (delta-base 9) (delta-shift 3) (instruct-control 0)
  ;; D163: dropout control (SCANCTRL, for this size) and the scan converter's rule (SCANTYPE)
  (scan-control nil) (scan-type 0))

(defparameter +tt-state-slots+
  '(tt-exec/fv-x tt-exec/fv-y tt-exec/pv-x tt-exec/pv-y tt-exec/dv-x tt-exec/dv-y tt-exec/rp0 tt-exec/rp1 tt-exec/rp2
    tt-exec/zp0 tt-exec/zp1 tt-exec/zp2 tt-exec/loop-count tt-exec/min-distance tt-exec/period tt-exec/phase
    tt-exec/threshold tt-exec/rounding tt-exec/cut-in tt-exec/sw-cut-in tt-exec/sw-value tt-exec/auto-flip
    tt-exec/delta-base tt-exec/delta-shift tt-exec/instruct-control tt-exec/scan-control tt-exec/scan-type)
  "The readers of the graphics state's fields, which the prep program leaves as every glyph program's start.")

(defun tt-state (e)
  "E's graphics state, a list of its fields."
  (mapcar (lambda (reader) (funcall reader e)) +tt-state-slots+))

(defun tt-restore-state! (e state)
  "Set E's graphics state to STATE, from TT-STATE; the reference points and zones as a glyph program starts."
  (destructuring-bind (fx fy px py dx dy r0 r1 r2 z0 z1 z2 lc md per ph th ro ci sci swv af db ds ic sc st) state
    (declare (ignore r0 r1 r2 z0 z1 z2 lc))
    (setf (tt-exec/fv-x e) fx (tt-exec/fv-y e) fy (tt-exec/pv-x e) px (tt-exec/pv-y e) py (tt-exec/dv-x e) dx
          (tt-exec/dv-y e) dy (tt-exec/rp0 e) 0 (tt-exec/rp1 e) 0 (tt-exec/rp2 e) 0 (tt-exec/zp0 e) 1 (tt-exec/zp1 e) 1
          (tt-exec/zp2 e) 1 (tt-exec/loop-count e) 1 (tt-exec/min-distance e) md (tt-exec/period e) per
          (tt-exec/phase e) ph (tt-exec/threshold e) th (tt-exec/rounding e) ro (tt-exec/cut-in e) ci
          (tt-exec/sw-cut-in e) sci (tt-exec/sw-value e) swv (tt-exec/auto-flip e) af (tt-exec/delta-base e) db
          (tt-exec/delta-shift e) ds (tt-exec/instruct-control e) ic (tt-exec/scan-control e) sc (tt-exec/scan-type e) st)))

;;; the stack

(defun tt-push (e value)
  "Push VALUE on E's stack."
  (let ((stack (tt-exec/stack e)) (sp (tt-exec/sp e)))
    (when (>= sp (length stack))
      (when (> sp 4096) (tt-fail "stack overflow"))
      (let ((bigger (make-array (* 2 (length stack)) :initial-element 0)))
        (replace bigger stack)
        (setf (tt-exec/stack e) bigger stack bigger)))
    (setf (aref stack sp) value (tt-exec/sp e) (1+ sp))))

(defun tt-pop (e)
  "Pop E's stack."
  (let ((sp (tt-exec/sp e)))
    (when (zerop sp) (tt-fail "stack underflow"))
    (setf (tt-exec/sp e) (1- sp))
    (aref (tt-exec/stack e) (1- sp))))

;;; points, vectors and rounding

(defun tt-zone-of (e which)
  "E's zone WHICH (0 twilight, 1 the glyph)."
  (or (and (<= 0 which 1) (aref (tt-exec/zones e) which)) (tt-fail "no such zone")))

(defun tt-check (zone p)
  "P, checked to be a point of ZONE."
  (unless (and (integerp p) (< -1 p (length (tt-zone/cur-x zone)))) (tt-fail "no such point"))
  p)

(defun tt-project (e dx dy)
  "The vector DX, DY measured along E's projection vector."
  (+ (* dx (tt-exec/pv-x e)) (* dy (tt-exec/pv-y e))))

(defun tt-dual-project (e dx dy)
  "The vector DX, DY measured along E's dual projection vector (original outlines)."
  (+ (* dx (tt-exec/dv-x e)) (* dy (tt-exec/dv-y e))))

(defun tt-cur-distance (e zone-a a zone-b b)
  "The current distance from point B of ZONE-B to point A of ZONE-A along the projection vector."
  (tt-project e (- (aref (tt-zone/cur-x zone-a) a) (aref (tt-zone/cur-x zone-b) b))
              (- (aref (tt-zone/cur-y zone-a) a) (aref (tt-zone/cur-y zone-b) b))))

(defun tt-org-distance (e zone-a a zone-b b)
  "The original distance from point B of ZONE-B to point A of ZONE-A along the dual projection vector: for two
points of the glyph's own zone, from their font units scaled exactly, not from their rounded original positions,
as GDI measures it (D165: an IP's or MIRP's distance a 64th off otherwise)."
  (let ((glyph (aref (tt-exec/zones e) 1)))
    (if (and (eq zone-a glyph) (eq zone-b glyph))
        (let ((scale (tt-exec/scale e)))
          (tt-dual-project e (* scale (- (aref (tt-zone/units-x zone-a) a) (aref (tt-zone/units-x zone-b) b)))
                           (* scale (- (aref (tt-zone/units-y zone-a) a) (aref (tt-zone/units-y zone-b) b)))))
        (tt-dual-project e (- (aref (tt-zone/org-x zone-a) a) (aref (tt-zone/org-x zone-b) b))
                         (- (aref (tt-zone/org-y zone-a) a) (aref (tt-zone/org-y zone-b) b))))))

(defun tt-move! (e zone p distance &optional (touch t))
  "Move point P of ZONE along the freedom vector so that it goes DISTANCE further along the projection vector,
touching it in the axes it moves along unless TOUCH is false."
  (let* ((fx (tt-exec/fv-x e)) (fy (tt-exec/fv-y e))
         (dot (+ (* fx (tt-exec/pv-x e)) (* fy (tt-exec/pv-y e)))))
    (when (< (abs dot) 0.0001) (setq dot 1.0))
    (unless (zerop fx)
      (setf (aref (tt-zone/cur-x zone) p) (round (+ (aref (tt-zone/cur-x zone) p) (/ (* distance fx) dot))))
      (when touch (setf (aref (tt-zone/touch zone) p) (logior (aref (tt-zone/touch zone) p) 1))))
    (unless (zerop fy)
      (setf (aref (tt-zone/cur-y zone) p) (round (+ (aref (tt-zone/cur-y zone) p) (/ (* distance fy) dot))))
      (when touch (setf (aref (tt-zone/touch zone) p) (logior (aref (tt-zone/touch zone) p) 2))))))

(defun tt-shift! (zone p dx dy touch)
  "Move point P of ZONE by DX, DY; with TOUCH (an exec, else NIL) touch it in the axes of TOUCH's freedom vector,
however far it moves, even not at all (D164: a SHP by a reference point that stayed put still touches, as
FreeType's Move_Zp2_Point does)."
  (setf (aref (tt-zone/cur-x zone) p) (round (+ (aref (tt-zone/cur-x zone) p) dx))
        (aref (tt-zone/cur-y zone) p) (round (+ (aref (tt-zone/cur-y zone) p) dy)))
  (when touch
    (setf (aref (tt-zone/touch zone) p)
          (logior (aref (tt-zone/touch zone) p)
                  (if (zerop (tt-exec/fv-x touch)) 0 1) (if (zerop (tt-exec/fv-y touch)) 0 2)))))

(defun tt-round (e distance)
  "DISTANCE (26.6) rounded by E's round state, keeping its sign."
  (if (not (tt-exec/rounding e))
      distance
      (let* ((period (tt-exec/period e)) (phase (tt-exec/phase e)) (threshold (tt-exec/threshold e))
             (magnitude (abs distance))
             (rounded (+ (* period (floor (+ (- magnitude phase) threshold) period)) phase)))
        (when (< rounded 0) (setq rounded (+ phase (if (< phase 0) period 0))))
        (round (if (minusp distance) (- rounded) rounded)))))

(defun tt-set-round! (e period phase threshold)
  "Round to the grid of PERIOD from PHASE, values from THRESHOLD past a point going up."
  (setf (tt-exec/rounding e) t (tt-exec/period e) period (tt-exec/phase e) phase (tt-exec/threshold e) threshold))

(defun tt-super-round! (e n grid)
  "SROUND's (GRID 64) or S45ROUND's (GRID 64/sqrt 2) state from N."
  (let* ((period (* grid (case (ldb (byte 2 6) n) (0 1/2) (1 1) (2 2) (t 1))))
         (phase (* period (/ (ldb (byte 2 4) n) 4)))
         (selector (ldb (byte 4 0) n))
         (threshold (if (zerop selector) (1- period) (* (- selector 4) (/ period 8)))))
    (tt-set-round! e period phase threshold)))

(defun tt-unit-vector (x y)
  "X, Y made a unit vector; the y axis for a vector of no length."
  (let ((length (sqrt (+ (* x x) (* y y)))))
    (if (< length 0.0001) (values 0.0 1.0) (values (/ x length) (/ y length)))))

(defun tt-line-vector (e opcode which)
  "SPVTL, SFVTL and SDPVTL's vector: from the point on the stack's top (zp2) to the one under it (zp1), turned a right
angle counterclockwise when OPCODE is odd; from the original points when WHICH is :ORIGINAL."
  (let* ((p2 (tt-pop e)) (p1 (tt-pop e))
         (z2 (tt-zone-of e (tt-exec/zp2 e))) (z1 (tt-zone-of e (tt-exec/zp1 e))))
    (tt-check z2 p2) (tt-check z1 p1)
    (multiple-value-bind (xs ys xs1 ys1)
        (if (eq which :original)
            (values (tt-zone/org-x z1) (tt-zone/org-y z1) (tt-zone/org-x z2) (tt-zone/org-y z2))
            (values (tt-zone/cur-x z1) (tt-zone/cur-y z1) (tt-zone/cur-x z2) (tt-zone/cur-y z2)))
      (let ((dx (- (aref xs p1) (aref xs1 p2))) (dy (- (aref ys p1) (aref ys1 p2))))
        (when (oddp opcode) (psetq dx (- dy) dy dx))
        (tt-unit-vector dx dy)))))

;;; skipping code

(defun tt-instruction-length (code at)
  "The length in bytes of the instruction at AT of CODE, with the data it pushes."
  (let ((op (aref code at)))
    (cond ((= op #x40) (+ 2 (aref code (1+ at))))
          ((= op #x41) (+ 2 (* 2 (aref code (1+ at)))))
          ((<= #xB0 op #xB7) (+ 1 (- op #xAF)))
          ((<= #xB8 op #xBF) (+ 1 (* 2 (- op #xB7))))
          (t 1))))

(defun tt-skip (code at end stops)
  "From AT of CODE, the position of the next instruction of STOPS at this level of IF nesting (FDEF and IDEF skip to
their ENDF), or END."
  (let next ((at at) (level 0))
    (if (>= at end)
        end
        (let ((op (aref code at)))
          (cond ((and (zerop level) (member op stops)) at)
                ((= op #x58) (next (+ at 1) (1+ level)))
                ((and (= op #x59) (plusp level)) (next (+ at 1) (1- level)))
                (t (next (+ at (tt-instruction-length code at)) level)))))))

;;; the interpreter

(defun tt-run (e code start end)
  "Run the instructions of CODE from START to END in E."
  (when (> (incf (tt-exec/depth e)) 64) (tt-fail "calls too deep"))
  (unwind-protect
       (let ((ip start))
         (do () ((>= ip end))
           (when (> (incf (tt-exec/steps e)) 1000000) (tt-fail "too many steps"))
           (let ((op (aref code ip)))
             (setq ip (tt-step e code ip end op)))))
    (decf (tt-exec/depth e))))

(defun tt-s16* (code at)
  "The signed 16-bit word at AT of CODE."
  (let ((v (+ (* 256 (aref code at)) (aref code (1+ at))))) (if (> v 32767) (- v 65536) v)))

(defun tt-step (e code ip end op)
  "Run the instruction OP at IP of CODE in E; where the next one is."
  (let ((next (+ ip 1)))
    (macrolet ((pop! () '(tt-pop e))
               (push! (v) `(tt-push e ,v))
               (zone (which) `(tt-zone-of e (,which e)))
               (binary (form) `(let* ((b (pop!)) (a (pop!))) (push! ,form)))
               (compare (form) `(let* ((b (pop!)) (a (pop!))) (push! (if ,form 1 0)))))
      (cond
        ;; pushes
        ((= op #x40) (let ((n (aref code (1+ ip)))) (dotimes (k n) (push! (aref code (+ ip 2 k)))) (setq next (+ ip 2 n))))
        ((= op #x41) (let ((n (aref code (1+ ip)))) (dotimes (k n) (push! (tt-s16* code (+ ip 2 (* 2 k))))) (setq next (+ ip 2 (* 2 n)))))
        ((<= #xB0 op #xB7) (let ((n (- op #xAF))) (dotimes (k n) (push! (aref code (+ ip 1 k)))) (setq next (+ ip 1 n))))
        ((<= #xB8 op #xBF) (let ((n (- op #xB7))) (dotimes (k n) (push! (tt-s16* code (+ ip 1 (* 2 k))))) (setq next (+ ip 1 (* 2 n)))))
        ;; MDRP and MIRP
        ((>= op #xC0) (tt-move-relative e op (>= op #xE0)))
        (t
         (case op
           ;; vectors
           ((#x00 #x01) (multiple-value-bind (x y) (if (= op 1) (values 1.0 0.0) (values 0.0 1.0))
                          (setf (tt-exec/fv-x e) x (tt-exec/fv-y e) y (tt-exec/pv-x e) x (tt-exec/pv-y e) y
                                (tt-exec/dv-x e) x (tt-exec/dv-y e) y)))
           ((#x02 #x03) (multiple-value-bind (x y) (if (= op 3) (values 1.0 0.0) (values 0.0 1.0))
                          (setf (tt-exec/pv-x e) x (tt-exec/pv-y e) y (tt-exec/dv-x e) x (tt-exec/dv-y e) y)))
           ((#x04 #x05) (multiple-value-bind (x y) (if (= op 5) (values 1.0 0.0) (values 0.0 1.0))
                          (setf (tt-exec/fv-x e) x (tt-exec/fv-y e) y)))
           ((#x06 #x07) (multiple-value-bind (x y) (tt-line-vector e op :current)
                          (setf (tt-exec/pv-x e) x (tt-exec/pv-y e) y (tt-exec/dv-x e) x (tt-exec/dv-y e) y)))
           ((#x08 #x09) (multiple-value-bind (x y) (tt-line-vector e op :current)
                          (setf (tt-exec/fv-x e) x (tt-exec/fv-y e) y)))
           ((#x86 #x87) (let ((sp (tt-exec/sp e)))                                      ; SDPVTL
                          (multiple-value-bind (x y) (tt-line-vector e op :original)
                            (setf (tt-exec/dv-x e) x (tt-exec/dv-y e) y))
                          ;; the projection vector from the same two points, as they are now
                          (setf (tt-exec/sp e) sp)
                          (multiple-value-bind (x y) (tt-line-vector e op :current)
                            (setf (tt-exec/pv-x e) x (tt-exec/pv-y e) y))))
           (#x0A (let* ((y (pop!)) (x (pop!))) (multiple-value-bind (ux uy) (tt-unit-vector x y)   ; SPVFS
                                               (setf (tt-exec/pv-x e) ux (tt-exec/pv-y e) uy (tt-exec/dv-x e) ux (tt-exec/dv-y e) uy))))
           (#x0B (let* ((y (pop!)) (x (pop!))) (multiple-value-bind (ux uy) (tt-unit-vector x y)   ; SFVFS
                                               (setf (tt-exec/fv-x e) ux (tt-exec/fv-y e) uy))))
           (#x0C (push! (round (* 16384 (tt-exec/pv-x e)))) (push! (round (* 16384 (tt-exec/pv-y e)))))      ; GPV
           (#x0D (push! (round (* 16384 (tt-exec/fv-x e)))) (push! (round (* 16384 (tt-exec/fv-y e)))))      ; GFV
           (#x0E (setf (tt-exec/fv-x e) (tt-exec/pv-x e) (tt-exec/fv-y e) (tt-exec/pv-y e)))              ; SFVTPV
           (#x0F (tt-intersect e))                                                                         ; ISECT
           ;; the graphics state
           (#x10 (setf (tt-exec/rp0 e) (pop!))) (#x11 (setf (tt-exec/rp1 e) (pop!))) (#x12 (setf (tt-exec/rp2 e) (pop!)))
           (#x13 (setf (tt-exec/zp0 e) (pop!))) (#x14 (setf (tt-exec/zp1 e) (pop!))) (#x15 (setf (tt-exec/zp2 e) (pop!)))
           (#x16 (let ((z (pop!))) (setf (tt-exec/zp0 e) z (tt-exec/zp1 e) z (tt-exec/zp2 e) z)))
           (#x17 (setf (tt-exec/loop-count e) (max 1 (pop!))))
           (#x18 (tt-set-round! e 64 0 32)) (#x19 (tt-set-round! e 64 32 32)) (#x3D (tt-set-round! e 32 0 16))
           (#x7C (tt-set-round! e 64 0 63)) (#x7D (tt-set-round! e 64 0 0)) (#x7A (setf (tt-exec/rounding e) nil))
           (#x76 (tt-super-round! e (pop!) 64)) (#x77 (tt-super-round! e (pop!) (/ 64 (sqrt 2.0))))
           (#x1A (setf (tt-exec/min-distance e) (pop!)))
           (#x1D (setf (tt-exec/cut-in e) (pop!)))
           (#x1E (setf (tt-exec/sw-cut-in e) (pop!)))
           (#x1F (setf (tt-exec/sw-value e) (round (* (pop!) (tt-exec/scale e)))))
           (#x4D (setf (tt-exec/auto-flip e) t)) (#x4E (setf (tt-exec/auto-flip e) nil))
           (#x5E (setf (tt-exec/delta-base e) (pop!))) (#x5F (setf (tt-exec/delta-shift e) (pop!)))
           (#x8E (let* ((selector (pop!)) (value (pop!)))                                                     ; INSTCTRL
                   (when (<= 1 selector 2)
                     (setf (tt-exec/instruct-control e)
                           (if (zerop value) (logandc2 (tt-exec/instruct-control e) selector) (logior (tt-exec/instruct-control e) selector))))))
           ((#x7E #x7F #x4F) (pop!))                                                    ; SANGW AA DEBUG
           (#x85 (setf (tt-exec/scan-control e) (tt-scan-control e (pop!))))            ; SCANCTRL
           (#x8D (setf (tt-exec/scan-type e) (logand (pop!) #xFFFF)))                   ; SCANTYPE
           ;; the stack
           (#x20 (let ((v (pop!))) (push! v) (push! v)))
           (#x21 (pop!))
           (#x22 (setf (tt-exec/sp e) 0))
           (#x23 (let* ((b (pop!)) (a (pop!))) (push! b) (push! a)))
           (#x24 (push! (tt-exec/sp e)))
           (#x25 (let ((k (pop!)))                                                      ; CINDEX
                   (unless (<= 1 k (tt-exec/sp e)) (tt-fail "CINDEX"))
                   (push! (aref (tt-exec/stack e) (- (tt-exec/sp e) k)))))
           (#x26 (let ((k (pop!)))                                                      ; MINDEX
                   (unless (<= 1 k (tt-exec/sp e)) (tt-fail "MINDEX"))
                   (let* ((stack (tt-exec/stack e)) (sp (tt-exec/sp e)) (at (- sp k)) (v (aref stack at)))
                     (replace stack stack :start1 at :start2 (1+ at) :end2 sp)
                     (setf (aref stack (1- sp)) v))))
           (#x8A (let* ((a (pop!)) (b (pop!)) (c (pop!))) (push! b) (push! a) (push! c)))    ; ROLL
           ;; storage and control values
           (#x42 (let* ((v (pop!)) (k (pop!))) (tt-store! e (tt-exec/storage e) k v)))
           (#x43 (push! (tt-fetch (tt-exec/storage e) (pop!))))
           (#x44 (let* ((v (pop!)) (k (pop!))) (tt-store! e (tt-exec/cvt e) k v)))
           (#x70 (let* ((v (pop!)) (k (pop!))) (tt-store! e (tt-exec/cvt e) k (tt-round-half (* v (tt-exec/scale e))))))
           (#x45 (push! (tt-fetch (tt-exec/cvt e) (pop!))))
           ;; arithmetic and logic
           (#x50 (compare (< a b))) (#x51 (compare (<= a b))) (#x52 (compare (> a b))) (#x53 (compare (>= a b)))
           (#x54 (compare (= a b))) (#x55 (compare (/= a b)))
           (#x56 (push! (if (= (logand (tt-round e (pop!)) 127) 64) 1 0)))
           (#x57 (push! (if (zerop (logand (tt-round e (pop!)) 127)) 1 0)))
           (#x5A (compare (and (/= a 0) (/= b 0)))) (#x5B (compare (or (/= a 0) (/= b 0))))
           (#x5C (push! (if (zerop (pop!)) 1 0)))
           (#x60 (binary (+ a b))) (#x61 (binary (- a b)))
           (#x62 (binary (if (zerop b) (tt-fail "DIV by zero") (truncate (* a 64) b))))
           (#x63 (binary (let ((v (* a b))) (if (minusp v) (- (floor (+ (- v) 32) 64)) (floor (+ v 32) 64)))))
           (#x64 (push! (abs (pop!)))) (#x65 (push! (- (pop!))))
           (#x66 (push! (* 64 (floor (pop!) 64)))) (#x67 (push! (* 64 (ceiling (pop!) 64))))
           ((#x68 #x69 #x6A #x6B) (push! (tt-round e (pop!))))
           ((#x6C #x6D #x6E #x6F) nil)
           (#x8B (binary (max a b))) (#x8C (binary (min a b)))
           ;; control
           (#x58 (when (zerop (pop!))                                                   ; IF
                   (let ((at (tt-skip code (+ ip 1) end '(#x1B #x59))))
                     (setq next (1+ at)))))
           (#x1B (setq next (1+ (tt-skip code (+ ip 1) end '(#x59)))))                 ; ELSE
           (#x59 nil)                                                                  ; EIF
           (#x1C (setq next (+ ip (pop!))))                                             ; JMPR
           (#x78 (let* ((c (pop!)) (offset (pop!))) (unless (zerop c) (setq next (+ ip offset)))))    ; JROT
           (#x79 (let* ((c (pop!)) (offset (pop!))) (when (zerop c) (setq next (+ ip offset)))))      ; JROF
           (#x2C (let* ((f (pop!)) (body (+ ip 1)) (stop (tt-skip code body end '(#x2D))))         ; FDEF
                   (setf (gethash f (tt-exec/functions e)) (list code body stop))
                   (setq next (1+ stop))))
           (#x89 (let* ((n (pop!)) (body (+ ip 1)) (stop (tt-skip code body end '(#x2D))))         ; IDEF
                   (setf (gethash n (tt-exec/idefs e)) (list code body stop))
                   (setq next (1+ stop))))
           (#x2D (setq next end))                                                      ; ENDF: return
           (#x2B (tt-call e (pop!)))                                                    ; CALL
           (#x2A (let* ((f (pop!)) (count (pop!))) (dotimes (k count) (tt-call e f))))   ; LOOPCALL
           ;; measuring
           (#x4B (push! (tt-exec/ppem e))) (#x4C (push! (tt-exec/ppem e)))
           (#x88 (let ((selector (pop!)))                                               ; GETINFO
                   (push! (logior (if (logtest selector 1) 35 0)
                                  (if (and (logtest selector 8) (tt-exec/coordinates e)) #x400 0))))) ; varies
           (#x91 (let ((coordinates (tt-exec/coordinates e)))                            ; GETVARIATION
                   (unless coordinates (tt-fail "GETVARIATION in a font that does not vary"))
                   (map nil (lambda (c) (push! (round (* c 16384)))) coordinates)))
           ((#x46 #x47) (let* ((z (zone tt-exec/zp2)) (p (tt-check z (pop!))))         ; GC
                          (push! (round (if (= op #x46)
                                           (tt-project e (aref (tt-zone/cur-x z) p) (aref (tt-zone/cur-y z) p))
                                           (tt-dual-project e (aref (tt-zone/org-x z) p) (aref (tt-zone/org-y z) p)))))))
           ((#x49 #x4A) (let* ((z0 (zone tt-exec/zp0)) (z1 (zone tt-exec/zp1))       ; MD
                               (k (tt-check z1 (pop!))) (l (tt-check z0 (pop!))))
                          (push! (round (if (= op #x49) (tt-cur-distance e z0 l z1 k) (tt-org-distance e z0 l z1 k))))))
           (#x48 (let* ((value (pop!)) (z (zone tt-exec/zp2)) (p (tt-check z (pop!))))  ; SCFS
                   (tt-move! e z p (- value (tt-project e (aref (tt-zone/cur-x z) p) (aref (tt-zone/cur-y z) p))))
                   (when (zerop (tt-exec/zp2 e))
                     (setf (aref (tt-zone/org-x z) p) (aref (tt-zone/cur-x z) p) (aref (tt-zone/org-y z) p) (aref (tt-zone/cur-y z) p)))))
           ;; moving points
           ((#x2E #x2F) (let* ((z (zone tt-exec/zp0)) (p (tt-check z (pop!)))          ; MDAP
                               (d (tt-project e (aref (tt-zone/cur-x z) p) (aref (tt-zone/cur-y z) p))))
                          (tt-move! e z p (if (= op #x2F) (- (tt-round e d) d) 0))
                          (setf (tt-exec/rp0 e) p (tt-exec/rp1 e) p)))
           ((#x3E #x3F) (tt-miap e op))
           ((#x3A #x3B) (let* ((d (pop!)) (z0 (zone tt-exec/zp0)) (z1 (zone tt-exec/zp1)) ; MSIRP
                               (p (tt-check z1 (pop!))) (r (tt-check z0 (tt-exec/rp0 e))))
                          (when (zerop (tt-exec/zp1 e))
                            (setf (aref (tt-zone/org-x z1) p) (aref (tt-zone/org-x z0) r) (aref (tt-zone/org-y z1) p) (aref (tt-zone/org-y z0) r)
                                  (aref (tt-zone/cur-x z1) p) (aref (tt-zone/org-x z1) p) (aref (tt-zone/cur-y z1) p) (aref (tt-zone/org-y z1) p)))
                          (tt-move! e z1 p (- d (tt-cur-distance e z1 p z0 r)))
                          (setf (tt-exec/rp1 e) (tt-exec/rp0 e) (tt-exec/rp2 e) p)
                          (when (= op #x3B) (setf (tt-exec/rp0 e) p))))
           (#x3C (let ((z0 (zone tt-exec/zp0)) (z1 (zone tt-exec/zp1)))               ; ALIGNRP
                   (tt-loop e (lambda (p) (tt-check z1 p)
                                (tt-move! e z1 p (- (tt-cur-distance e z1 p z0 (tt-check z0 (tt-exec/rp0 e)))))))))
           (#x27 (let* ((z0 (zone tt-exec/zp0)) (z1 (zone tt-exec/zp1))               ; ALIGNPTS
                        (p2 (tt-check z0 (pop!))) (p1 (tt-check z1 (pop!)))
                        (d (/ (tt-cur-distance e z0 p2 z1 p1) 2)))
                   (tt-move! e z1 p1 d) (tt-move! e z0 p2 (- d))))
           (#x29 (let* ((z (zone tt-exec/zp0)) (p (tt-check z (pop!))))                ; UTP
                   (setf (aref (tt-zone/touch z) p)
                         (logandc2 (aref (tt-zone/touch z) p)
                                   (logior (if (zerop (tt-exec/fv-x e)) 0 1) (if (zerop (tt-exec/fv-y e)) 0 2))))))
           ((#x30 #x31) (tt-interpolate-untouched e (if (= op #x31) :x :y)))          ; IUP
           ((#x32 #x33) (multiple-value-bind (dx dy) (tt-reference-shift e op)       ; SHP
                          (let ((z (zone tt-exec/zp2)))
                            (tt-loop e (lambda (p) (tt-shift! z (tt-check z p) dx dy e))))))
           ((#x34 #x35) (multiple-value-bind (dx dy ref-zone ref) (tt-reference-shift e op) ; SHC
                          (let* ((z (zone tt-exec/zp2)) (c (pop!)) (ends (tt-zone/ends z)))
                            (unless (< -1 c (length ends)) (tt-fail "no such contour"))
                            (loop for p from (if (zerop c) 0 (1+ (aref ends (1- c)))) to (aref ends c)
                                  unless (and (eq z ref-zone) (= p ref)) do (tt-shift! z p dx dy e)))))
           ((#x36 #x37) (multiple-value-bind (dx dy ref-zone ref) (tt-reference-shift e op) ; SHZ
                          (let* ((z (tt-zone-of e (pop!))) (ends (tt-zone/ends z)))
                            (dotimes (p (if (plusp (length ends)) (1+ (aref ends (1- (length ends)))) (length (tt-zone/cur-x z))))
                              (unless (and (eq z ref-zone) (= p ref)) (tt-shift! z p dx dy nil))))))
           (#x38 (let* ((d (pop!)) (z (zone tt-exec/zp2)))                              ; SHPIX
                   (tt-loop e (lambda (p) (tt-shift! z (tt-check z p) (* d (tt-exec/fv-x e)) (* d (tt-exec/fv-y e)) e)))))
           (#x39 (tt-interpolate e))                                                   ; IP
           (#x80 (let ((z (zone tt-exec/zp0)))                                         ; FLIPPT
                   (tt-loop e (lambda (p) (tt-check z p) (setf (aref (tt-zone/on z) p) (not (aref (tt-zone/on z) p)))))))
           ((#x81 #x82) (let* ((z (zone tt-exec/zp0)) (high (pop!)) (low (pop!)))       ; FLIPRGON, FLIPRGOFF
                          (loop for p from low to high do (setf (aref (tt-zone/on z) (tt-check z p)) (= op #x81)))))
           ((#x5D #x71 #x72) (tt-delta-points e (case op (#x5D 0) (#x71 16) (t 32))))  ; DELTAP1-3
           ((#x73 #x74 #x75) (tt-delta-cvt e (case op (#x73 0) (#x74 16) (t 32))))     ; DELTAC1-3
           (t (let ((idef (gethash op (tt-exec/idefs e))))
                (if idef
                    (destructuring-bind (c s f) idef (tt-run e c s f))
                    (tt-fail (format nil "instruction ~X" op)))))))))
    next))

(defun tt-scan-control (e flags)
  "Whether SCANCTRL's FLAGS turn dropout control on at E's size (D163): a threshold of 255 always, 0 never, else
on at sizes up to it (bit 8) and off above it (bit 11); the glyphs are neither rotated nor stretched."
  (let ((threshold (logand flags #xFF)) (ppem (tt-exec/ppem e)) (on (tt-exec/scan-control e)))
    (cond ((= threshold #xFF) t)
          ((zerop threshold) nil)
          (t (when (and (logtest flags #x100) (<= ppem threshold)) (setq on t))
             (when (and (logtest flags #x800) (> ppem threshold)) (setq on nil))
             on))))

(defun tt-store! (e vector k value)
  "Set element K of VECTOR (storage or control values) to VALUE."
  (declare (ignore e))
  (unless (and (integerp k) (< -1 k (length vector))) (tt-fail "no such storage or control value"))
  (setf (aref vector k) value))

(defun tt-fetch (vector k)
  "Element K of VECTOR (storage or control values)."
  (unless (and (integerp k) (< -1 k (length vector))) (tt-fail "no such storage or control value"))
  (aref vector k))

(defun tt-call (e f)
  "Call E's function F."
  (let ((function (gethash f (tt-exec/functions e))))
    (unless function (tt-fail "no such function"))
    (destructuring-bind (code start end) function (tt-run e code start end))))

(defun tt-loop (e function)
  "Call FUNCTION with each of the loop count's points popped, then set the count back to 1."
  (dotimes (k (tt-exec/loop-count e)) (funcall function (tt-pop e)))
  (setf (tt-exec/loop-count e) 1))

(defun tt-reference-shift (e op)
  "How far SHP, SHC and SHZ (OP) move points: the displacement of rp2 (zp1) or, for an odd OP, rp1 (zp0) along the
freedom vector; then that point's zone and number."
  (let* ((odd? (oddp op)) (z (tt-zone-of e (if odd? (tt-exec/zp0 e) (tt-exec/zp1 e))))
         (p (tt-check z (if odd? (tt-exec/rp1 e) (tt-exec/rp2 e))))
         (d (tt-project e (- (aref (tt-zone/cur-x z) p) (aref (tt-zone/org-x z) p))
                        (- (aref (tt-zone/cur-y z) p) (aref (tt-zone/org-y z) p))))
         (fx (tt-exec/fv-x e)) (fy (tt-exec/fv-y e))
         (dot (let ((v (+ (* fx (tt-exec/pv-x e)) (* fy (tt-exec/pv-y e))))) (if (< (abs v) 0.0001) 1.0 v))))
    (values (/ (* d fx) dot) (/ (* d fy) dot) z p)))

(defun tt-miap (e op)
  "MIAP: move a point to a control value's distance along the projection vector, rounded for #x3F unless the control
value is further than the cut-in from where the point is."
  (let* ((n (tt-pop e)) (z (tt-zone-of e (tt-exec/zp0 e))) (p (tt-check z (tt-pop e)))
         (distance (tt-fetch (tt-exec/cvt e) n)))
    (when (zerop (tt-exec/zp0 e))
      (setf (aref (tt-zone/org-x z) p) (round (* distance (tt-exec/fv-x e)))
            (aref (tt-zone/org-y z) p) (round (* distance (tt-exec/fv-y e)))
            (aref (tt-zone/cur-x z) p) (aref (tt-zone/org-x z) p)
            (aref (tt-zone/cur-y z) p) (aref (tt-zone/org-y z) p)))
    (let ((now (tt-project e (aref (tt-zone/cur-x z) p) (aref (tt-zone/cur-y z) p))))
      (when (= op #x3F)
        (when (> (abs (- distance now)) (tt-exec/cut-in e)) (setq distance now))
        (setq distance (tt-round e distance)))
      (tt-move! e z p (- distance now)))
    (setf (tt-exec/rp0 e) p (tt-exec/rp1 e) p)))

(defun tt-move-relative (e op mirp?)
  "MDRP (or MIRP when MIRP?): place a point from rp0 at its original distance (MIRP: a control value's), rounded,
kept to the minimum distance and making it rp0 as OP's bits say."
  (let* ((cvt-distance (and mirp? (let ((n (tt-pop e))) (if (= n -1) 0 (tt-fetch (tt-exec/cvt e) n)))))
         (z0 (tt-zone-of e (tt-exec/zp0 e))) (z1 (tt-zone-of e (tt-exec/zp1 e)))
         (p (tt-check z1 (tt-pop e))) (r (tt-check z0 (tt-exec/rp0 e)))
         (sw-value (tt-exec/sw-value e)) (sw-cut-in (tt-exec/sw-cut-in e)))
    (when (and mirp? (zerop (tt-exec/zp1 e)))
      (setf (aref (tt-zone/org-x z1) p) (round (+ (aref (tt-zone/org-x z0) r) (* cvt-distance (tt-exec/fv-x e))))
            (aref (tt-zone/org-y z1) p) (round (+ (aref (tt-zone/org-y z0) r) (* cvt-distance (tt-exec/fv-y e))))
            (aref (tt-zone/cur-x z1) p) (aref (tt-zone/org-x z1) p)
            (aref (tt-zone/cur-y z1) p) (aref (tt-zone/org-y z1) p)))
    (let* ((org (tt-org-distance e z1 p z0 r))
           (current (tt-cur-distance e z1 p z0 r))
           (wanted (if mirp? cvt-distance org)))
      ;; the single width
      (when (< (abs (- (abs wanted) sw-value)) sw-cut-in)
        (setq wanted (if (minusp wanted) (- sw-value) sw-value)))
      (when (and mirp? (tt-exec/auto-flip e) (minusp (* org wanted)))
        (setq wanted (- wanted)))
      (let ((distance (cond ((not (logtest op 4)) wanted)
                            (mirp? (when (and (= (tt-exec/zp0 e) (tt-exec/zp1 e)) (> (abs (- wanted org)) (tt-exec/cut-in e)))
                                     (setq wanted org))
                                   (tt-round e wanted))
                            (t (tt-round e wanted)))))
        (when (logtest op 8)                                                    ; the minimum distance
          (let ((minimum (tt-exec/min-distance e)))
            (if (>= org 0)
                (setq distance (max distance minimum))
                (setq distance (min distance (- minimum))))))
        (tt-move! e z1 p (- distance current))))
    (setf (tt-exec/rp1 e) (tt-exec/rp0 e) (tt-exec/rp2 e) p)
    (when (logtest op #x10) (setf (tt-exec/rp0 e) p))))

(defun tt-interpolate (e)
  "IP: each point keeps its place between rp1 (zp0) and rp2 (zp1) in proportion, original to current."
  (let* ((z0 (tt-zone-of e (tt-exec/zp0 e))) (z1 (tt-zone-of e (tt-exec/zp1 e))) (z2 (tt-zone-of e (tt-exec/zp2 e)))
         (r1 (tt-check z0 (tt-exec/rp1 e))) (r2 (tt-check z1 (tt-exec/rp2 e)))
         (old-range (tt-org-distance e z1 r2 z0 r1)) (new-range (tt-cur-distance e z1 r2 z0 r1)))
    (tt-loop e (lambda (p)
                 (tt-check z2 p)
                 (let* ((org (tt-org-distance e z2 p z0 r1)) (current (tt-cur-distance e z2 p z0 r1))
                        (wanted (if (zerop old-range) org (/ (* org new-range) old-range))))
                   (tt-move! e z2 p (- wanted current)))))))

(defun tt-intersect (e)
  "ISECT: put a point (zp2) where the lines a0 a1 (zp1) and b0 b1 (zp0) cross, or between their middles when they
are parallel."
  (let* ((z0 (tt-zone-of e (tt-exec/zp0 e))) (z1 (tt-zone-of e (tt-exec/zp1 e))) (z2 (tt-zone-of e (tt-exec/zp2 e)))
         (b1 (tt-check z0 (tt-pop e))) (b0 (tt-check z0 (tt-pop e)))
         (a1 (tt-check z1 (tt-pop e))) (a0 (tt-check z1 (tt-pop e))) (p (tt-check z2 (tt-pop e))))
    (flet ((x (z k) (aref (tt-zone/cur-x z) k)) (y (z k) (aref (tt-zone/cur-y z) k)))
      (let* ((dax (- (x z1 a1) (x z1 a0))) (day (- (y z1 a1) (y z1 a0)))
             (dbx (- (x z0 b1) (x z0 b0))) (dby (- (y z0 b1) (y z0 b0)))
             (dx (- (x z0 b0) (x z1 a0))) (dy (- (y z0 b0) (y z1 a0)))
             (denominator (- (* dax dby) (* day dbx))))
        (if (zerop denominator)
            (setf (aref (tt-zone/cur-x z2) p) (round (+ (x z1 a0) (x z1 a1) (x z0 b0) (x z0 b1)) 4)
                  (aref (tt-zone/cur-y z2) p) (round (+ (y z1 a0) (y z1 a1) (y z0 b0) (y z0 b1)) 4))
            (let ((u (/ (- (* dx dby) (* dy dbx)) denominator)))
              (setf (aref (tt-zone/cur-x z2) p) (round (+ (x z1 a0) (* u dax)))
                    (aref (tt-zone/cur-y z2) p) (round (+ (y z1 a0) (* u day))))))
        (setf (aref (tt-zone/touch z2) p) (logior (aref (tt-zone/touch z2) p) 3))))))

(defun tt-interpolate-untouched (e axis)
  "IUP: in each contour of the glyph, the points not touched in AXIS (:X or :Y) follow the touched ones around them,
by their font-unit places between them, or shift with the nearer one outside them."
  (let* ((z (tt-zone-of e 1)) (bit (if (eq axis :x) 1 2))
         (org (if (eq axis :x) (tt-zone/org-x z) (tt-zone/org-y z)))
         (cur (if (eq axis :x) (tt-zone/cur-x z) (tt-zone/cur-y z)))
         (units (if (eq axis :x) (tt-zone/units-x z) (tt-zone/units-y z)))
         (touch (tt-zone/touch z)) (ends (tt-zone/ends z)) (start 0))
    (dotimes (c (length ends))
      (let* ((end (aref ends c))
             (touched (loop for p from start to end when (logtest (aref touch p) bit) collect p)))
        (when touched
          (flet ((between (a b)
                   ;; the points after A up to before B, around the contour
                   (let ((p (if (= a end) start (1+ a))))
                     (do () ((= p b))
                       (let* ((u1 (aref units a)) (u2 (aref units b)) (lo a) (hi b))
                         (when (> u1 u2) (rotatef u1 u2) (rotatef lo hi))
                         (let ((u (aref units p)))
                           (setf (aref cur p)
                                 (cond ((<= u u1) (+ (aref org p) (- (aref cur lo) (aref org lo))))
                                       ((>= u u2) (+ (aref org p) (- (aref cur hi) (aref org hi))))
                                       (t (tt-round-half (+ (aref cur lo) (/ (* (- u u1) (- (aref cur hi) (aref cur lo))) (- u2 u1)))))))))
                       (setq p (if (= p end) start (1+ p)))))))
            (if (null (rest touched))
                (let* ((a (first touched)) (shift (- (aref cur a) (aref org a))))
                  (loop for p from start to end unless (= p a) do (setf (aref cur p) (+ (aref org p) shift))))
                (loop for (a b) on (append touched (list (first touched)))
                      while b do (between a b)))))
        (setq start (1+ end))))))

(defun tt-delta-step (e arg base)
  "The 26.6 step of the DELTA argument ARG at this size, or NIL when it is for another; BASE 0, 16 or 32."
  (let ((size (+ (tt-exec/delta-base e) base (ldb (byte 4 4) arg))))
    (when (= size (tt-exec/ppem e))
      (let ((step (ldb (byte 4 0) arg)))
        (truncate (* 64 (if (>= step 8) (- step 7) (- step 8))) (ash 1 (tt-exec/delta-shift e)))))))

(defun tt-delta-points (e base)
  "DELTAP: move points by small steps at one size."
  (let ((n (tt-pop e)) (z (tt-zone-of e (tt-exec/zp0 e))))
    (dotimes (k n)
      (let* ((p (tt-pop e)) (arg (tt-pop e)) (step (tt-delta-step e arg base)))
        (when step (tt-move! e z (tt-check z p) step))))))

(defun tt-delta-cvt (e base)
  "DELTAC: change control values by small steps at one size."
  (let ((n (tt-pop e)))
    (dotimes (k n)
      (let* ((c (tt-pop e)) (arg (tt-pop e)) (step (tt-delta-step e arg base)))
        (when step (tt-store! e (tt-exec/cvt e) c (+ (tt-fetch (tt-exec/cvt e) c) step)))))))

;;; a face's programs at a size, and a glyph's

(defun tt-face-programs (face)
  "Where FACE's fpgm, prep and cvt tables are and their lengths, and maxp's twilight points, storage and stack:
(fpgm fpgm-length prep prep-length cvt cvt-length twilight storage), or NIL when it has no prep and no fpgm."
  (let* ((data (tt-face/data face)) (count (tt-u16 data 4)))
    (flet ((table (name)
             (dotimes (k count nil)
               (let ((at (+ 12 (* 16 k))))
                 (when (string= name (map 'string #'code-char (subseq data at (+ at 4))))
                   (return (cons (tt-u32 data (+ at 8)) (tt-u32 data (+ at 12)))))))))
      (let ((fpgm (table "fpgm")) (prep (table "prep")) (cvt (table "cvt ")) (maxp (table "maxp")))
        (when (and (or fpgm prep) maxp (>= (cdr maxp) 32))
          (list (car fpgm) (or (cdr fpgm) 0) (car prep) (or (cdr prep) 0) (car cvt) (or (cdr cvt) 0)
                (tt-u16 data (+ (car maxp) 16)) (tt-u16 data (+ (car maxp) 18))))))))

(defun tt-size-exec (face ppem)
  "FACE's programs run at PPEM pixels to the em: the fpgm, then the scaled control values and the prep.  A list of the
exec and what every glyph program starts from: the graphics state, control values, storage and twilight zone the
prep left; NIL when FACE has no programs or they fail.  Kept by size in the face."
  (let ((cache (tt-face/programs face)))
    (multiple-value-bind (known found?) (gethash ppem cache)
      (if found?
          known
          (setf (gethash ppem cache)
                (let ((programs (tt-face-programs face)))
                  (when programs
                    (destructuring-bind (fpgm fpgm-length prep prep-length cvt cvt-length twilight storage) programs
                      (handler-case
                          (let* ((data (tt-face/data face)) (e (make-tt-exec))
                                 (scale (/ (* 64.0 ppem) (tt-face/units face))))
                            (setf (tt-exec/ppem e) ppem (tt-exec/scale e) scale
                                  (tt-exec/coordinates e) (tt-face/coordinates face)
                                  (tt-exec/storage e) (make-array (max 1 storage) :initial-element 0)
                                  (tt-exec/cvt e) (let* ((v (make-array (floor cvt-length 2) :initial-element 0))
                                                         (deltas (tt-cvt-deltas face (length v))))
                                                    (dotimes (k (length v) v)
                                                      (setf (aref v k) (tt-round-half (* scale (+ (tt-s16 data (+ cvt (* 2 k)))
                                                                                          (if deltas (aref deltas k) 0)))))))
                                  (aref (tt-exec/zones e) 0) (tt-new-zone (max 1 twilight)))
                            (when fpgm (tt-run e data fpgm (+ fpgm fpgm-length)))
                            (setf (tt-exec/sp e) 0)
                            (when prep (tt-run e data prep (+ prep prep-length)))
                            (setf (tt-exec/sp e) 0)
                            (list e (tt-state e) (copy-seq (tt-exec/cvt e)) (copy-seq (tt-exec/storage e))
                                  (tt-copy-zone (aref (tt-exec/zones e) 0))))
                        (error (c) (tt-given-up :size c)))))))))))

(defun tt-glyph-outline (face glyph)
  "GLYPH's simple outline in FACE: its points' x and y (font units; at a variable font's instance, varied by
TT-VARY-POINTS), on-curve flags and contour ends (vectors), where its instructions are in the face's data and how
long, and its xMin; NIL for a composite or empty glyph."
  (multiple-value-bind (at length) (tt-glyph-span face glyph)
    (unless (zerop length)
      (let* ((data (tt-face/data face)) (count (tt-s16 data at)))
        (when (plusp count)
          (let* ((contours (tt-simple-contours data at count))
                 (points (apply #'append contours))
                 (ends (let ((n -1)) (map 'vector (lambda (c) (incf n (length c))) contours)))
                 (instructions (tt-u16 data (+ at 10 (* 2 count)))))
            (multiple-value-bind (xs ys) (if (tt-face/coordinates face)
                                             (tt-vary-points face glyph (map 'vector #'first points) (map 'vector #'second points) ends)
                                             (values (map 'vector #'first points) (map 'vector #'second points)))
              (values xs ys (map 'vector #'third points) ends (+ at 12 (* 2 count)) instructions (tt-s16 data (+ at 2))))))))))

(defun tt-lsb (face glyph)
  "GLYPH's left side bearing in FACE, in font units."
  (let* ((data (tt-face/data face)) (n (tt-face/metric-count face)) (hmtx (tt-face/hmtx face)))
    (if (< glyph n)
        (tt-s16 data (+ hmtx (* 4 glyph) 2))
        (tt-s16 data (+ hmtx (* 4 n) (* 2 (- glyph n)))))))

(defun tt-hinted-contours (face glyph ppem &optional (depth 0))
  "GLYPH's contours in FACE hinted by the font's own programs at PPEM pixels to the em: (x y kind) points in pixels,
y up, each with its unhinted x as a fourth element; a composite glyph's components each hinted and placed (their
offsets on whole pixels when the glyph asks).  NIL when the glyph is empty, scales a component, the font has no
programs or they fail (the caller hints another way).  A second value: the scan converter's dropout rule (SCANTYPE)
when the programs turned dropout control on (SCANCTRL), else NIL (D163)."
  (multiple-value-bind (at length) (tt-glyph-span face glyph)
    (cond ((or (zerop length) (> depth 8)) nil)
          ((minusp (tt-s16 (tt-face/data face) at)) (tt-hinted-composite face (+ at 10) ppem depth glyph))
          (t (tt-hinted-simple face glyph ppem)))))

(defun tt-hinted-composite (face p ppem depth glyph)
  "The hinted contours of the composite GLYPH whose components start at P of FACE's data, or NIL."
  (let ((data (tt-face/data face)) (scale (/ ppem (float (tt-face/units face)))) (contours '()) (component 0) (dropout nil))
    (multiple-value-bind (shift-x shift-y) (tt-component-shifts face glyph p)
    (loop
      (let* ((flags (tt-u16 data p)) (glyph (tt-u16 data (+ p 2))) (q (+ p 4)) (dx 0) (dy 0))
        (if (logtest flags 1)
            (progn (setq dx (tt-s16 data q) dy (tt-s16 data (+ q 2))) (incf q 4))
            (progn (setq dx (let ((v (aref data q))) (if (> v 127) (- v 256) v))
                         dy (let ((v (aref data (1+ q)))) (if (> v 127) (- v 256) v)))
                   (incf q 2)))
        (when (or (not (logtest flags 2)) (logtest flags #xC8)) (return-from tt-hinted-composite nil))
        (when shift-x (incf dx (aref shift-x component)) (incf dy (aref shift-y component)))
        (incf component)
        (let* ((x (* dx scale)) (y (* dy scale))
               (x (if (logtest flags 4) (round x) x)) (y (if (logtest flags 4) (round y) y))
               (component (multiple-value-bind (contours rule) (tt-hinted-contours face glyph ppem (1+ depth))
                            (setq dropout (or dropout rule))
                            contours)))
          (unless component (return-from tt-hinted-composite nil))
          (dolist (contour component)
            (push (mapcar (lambda (point)
                            (destructuring-bind (px py kind ox) point (list (+ px x) (+ py y) kind (+ ox x))))
                          contour)
                  contours)))
        (setq p q)
        (unless (logtest flags #x20) (return)))))
    (values (reverse contours) dropout)))

(defun tt-copy-zone (zone)
  "A copy of ZONE."
  (make-tt-zone (copy-seq (tt-zone/org-x zone)) (copy-seq (tt-zone/org-y zone)) (copy-seq (tt-zone/cur-x zone))
                (copy-seq (tt-zone/cur-y zone)) (copy-seq (tt-zone/units-x zone)) (copy-seq (tt-zone/units-y zone))
                (copy-seq (tt-zone/touch zone)) (copy-seq (tt-zone/on zone)) (tt-zone/ends zone)))

(defun tt-gasp-hint? (face ppem mode)
  "Whether FACE's gasp table lets its programs hint at PPEM in MODE (:GRAY :MONO :SUBPIXEL): GASP_GRIDFIT, or for
ClearType GASP_SYMMETRIC_GRIDFIT too; with no gasp table, yes."
  (let* ((data (tt-face/data face)) (count (tt-u16 data 4))
         (gasp (dotimes (k count nil)
                 (let ((at (+ 12 (* 16 k))))
                   (when (string= "gasp" (map 'string #'code-char (subseq data at (+ at 4)))) (return (tt-u32 data (+ at 8))))))))
    (if (null gasp)
        t
        (let ((ranges (tt-u16 data (+ gasp 2))))
          (dotimes (k ranges t)
            (let ((at (+ gasp 4 (* 4 k))))
              (when (<= ppem (tt-u16 data at))
                (let ((behavior (tt-u16 data (+ at 2))))
                  (return (logtest behavior (if (eq mode :subpixel) 5 1)))))))))))

(defun tt-round-half (x)
  "X rounded to an integer, halves away from zero, as the scaler rounds a size's original points, its control
values and WCVTF (D165: CL's ROUND, halves to even, left GDI's hinted outlines a 64th off)."
  (if (minusp x) (- (floor (+ (- x) 1/2))) (floor (+ x 1/2))))

(defun tt-hinted-simple (face glyph ppem)
  "The hinted contours of the simple GLYPH of FACE (TT-HINTED-CONTOURS), or NIL."
  (let ((size (tt-size-exec face ppem)))
    (when size
      (destructuring-bind (e state cvt storage twilight) size
        (multiple-value-bind (xs ys on ends code-at code-length x-min) (tt-glyph-outline face glyph)
          (when xs
            (handler-case
                (let* ((n (length xs)) (count (+ n 4)) (scale (tt-exec/scale e)) (zone (tt-new-zone count ends))
                       (pp1 (- x-min (tt-lsb face glyph))))
                  (dotimes (k count)
                    (let ((ux (cond ((< k n) (aref xs k)) ((= k n) pp1) ((= k (1+ n)) (+ pp1 (tt-advance face glyph))) (t 0)))
                          (uy (if (< k n) (aref ys k) 0)))
                      (setf (aref (tt-zone/units-x zone) k) ux (aref (tt-zone/units-y zone) k) uy
                            (aref (tt-zone/org-x zone) k) (tt-round-half (* ux scale)) (aref (tt-zone/org-y zone) k) (tt-round-half (* uy scale))
                            (aref (tt-zone/on zone) k) (if (< k n) (aref on k) t))))
                  (replace (tt-zone/cur-x zone) (tt-zone/org-x zone))
                  (replace (tt-zone/cur-y zone) (tt-zone/org-y zone))
                  ;; the phantom points on the grid
                  (setf (aref (tt-zone/cur-x zone) n) (* 64 (round (aref (tt-zone/cur-x zone) n) 64))
                        (aref (tt-zone/cur-x zone) (1+ n)) (* 64 (round (aref (tt-zone/cur-x zone) (1+ n)) 64)))
                  (setf (aref (tt-exec/zones e) 1) zone (tt-exec/sp e) 0 (tt-exec/steps e) 0 (tt-exec/depth e) 0
                        (tt-exec/cvt e) (copy-seq cvt) (tt-exec/storage e) (copy-seq storage))
                  (tt-restore-state! e state)
                  (setf (aref (tt-exec/zones e) 0) (tt-copy-zone twilight))
                  (when (and (plusp code-length) (not (logtest (tt-exec/instruct-control e) 1)))
                    (tt-run e (tt-face/data face) code-at (+ code-at code-length)))
                  (let next ((c 0) (start 0) (contours '()))
                    (if (>= c (length ends))
                        (values (reverse contours)
                                (and (tt-exec/scan-control e) (not (member (tt-exec/scan-type e) '(2 6)))
                                     (tt-exec/scan-type e)))
                        (next (1+ c) (1+ (aref ends c))
                              (cons (loop for k from start to (aref ends c)
                                          collect (list (/ (aref (tt-zone/cur-x zone) k) 64.0) (/ (aref (tt-zone/cur-y zone) k) 64.0)
                                                        (aref (tt-zone/on zone) k) (/ (aref (tt-zone/org-x zone) k) 64.0)))
                                    contours)))))
              (error (c) (tt-given-up :glyph c)))))))))

;;; ---- glyphs

(defstruct (w-glyph (:conc-name w-glyph/) (:constructor make-w-glyph (left top width height advance alpha &optional (channels 1)))
                    (:copier nil))
  "A glyph as drawn: its box's corner from the pen's point on the baseline (LEFT, TOP: up is negative), its size,
the pen's advance and the box's opacities (an octet vector, NIL when empty), CHANNELS a pixel: 1, or 3 for
ClearType's red, green and blue (D161)."
  (left 0 :read-only t) (top 0 :read-only t) (width 0 :read-only t) (height 0 :read-only t)
  (advance 0 :read-only t) (alpha nil :read-only t) (channels 1 :read-only t))

(defun w-embolden (alpha width height &optional (shift 1))
  "ALPHA, WIDTH by HEIGHT, struck again SHIFT columns to the right: an octet vector WIDTH + SHIFT wide."
  (let* ((wide (+ width shift)) (out (make-array (* wide height) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (y height out)
      (dotimes (x wide)
        (setf (aref out (+ (* y wide) x))
              (max (if (< x width) (aref alpha (+ (* y width) x)) 0) (if (>= x shift) (aref alpha (+ (* y width) (- x shift))) 0)))))))

(defun w-subpixel-filter (cover width height)
  "ClearType's coverages from COVER, WIDTH * 3 by HEIGHT coverages of the pixels' thirds: each third filtered with
its neighbours (1 2 3 2 1, over 9), so a pixel has three, its red, green and blue stripes left to right."
  (let* ((wide (* 3 width)) (out (make-array (* wide height) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (y height out)
      (dotimes (i wide)
        (let ((sum 0))
          (loop for d from -2 to 2 for weight in '(1 2 3 2 1)
                do (let ((j (+ i d))) (when (< -1 j wide) (incf sum (* weight (aref cover (+ (* y wide) j)))))))
          (setf (aref out (+ (* y wide) i)) (min 255 (round sum 9))))))))

(defun w-threshold (cover)
  "COVER with each coverage full or none: text that is not antialiased."
  (let ((out (make-array (length cover) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (k (length cover) out) (when (>= (aref cover k) 128) (setf (aref out k) 255)))))

(defun tt-make-glyph (face code em bold? italic? &optional (mode :gray))
  "The glyph of CODE in FACE at EM pixels to the em, hinted, made BOLD? and ITALIC? the synthetic way, its coverage
as MODE says: :GRAY (antialiased), :MONO (each pixel on or off, by its center) or :SUBPIXEL (ClearType).  Hinting
is the font's own programs' (D162) where it has them and its gasp table allows, in x and y for :MONO and in y only
otherwise, as GDI does; else TT-HINT's, in y."
  (let* ((glyph (tt-glyph-index face code)) (scale (/ em (float (tt-face/units face)))) (slant (if italic? 0.21 0))
         (factor (if (eq mode :subpixel) 3 1))
         (ppem (round em))
         (hinting (and (eq (tt-face/kind face) :truetype) (= em ppem) (tt-gasp-hint? face ppem mode)
                       (multiple-value-list (tt-hinted-contours face glyph ppem))))
         (hinted (first hinting)) (dropout (second hinting))
         (contours (or (and hinted (mapcar (lambda (contour)
                                             (mapcar (lambda (p) (list (if (eq mode :mono) (first p) (fourth p)) (second p) (third p)))
                                                     contour))
                                           hinted))
                       (tt-contours face glyph)))
         (hint (if hinted (lambda (y) y) (tt-hint face contours scale)))
         (x-scale (if hinted 1 scale)))
    (flet ((transform (x y) (let ((up (funcall hint y))) (values (* factor (+ (* x-scale x) (* slant up))) (- up)))))
      (let* ((polygons (remove nil (mapcar (lambda (c) (tt-flatten c #'transform (eq mode :mono))) contours)))
             (advance (+ (round (* scale (tt-advance face glyph))) (if bold? 1 0))))
        (if (null polygons)
            (make-w-glyph 0 0 0 0 advance nil)
            (let* ((all (apply #'append polygons))
                   (spread (if (= factor 3) 1 0))
                   (left (- (floor (reduce #'min all :key #'car) factor) spread))
                   (top (floor (reduce #'min all :key #'cdr)))
                   (width (+ (max 1 (- (ceiling (reduce #'max all :key #'car) factor) left)) spread))
                   (height (max 1 (- (ceiling (reduce #'max all :key #'cdr)) top)))
                   (shifted (mapcar (lambda (polygon)
                                      (mapcar (lambda (p) (cons (- (car p) (* factor left)) (- (cdr p) top))) polygon))
                                    polygons))
                   (cover (if (eq mode :mono)
                              (tt-rasterize-centers shifted (* factor width) height dropout)
                              (tt-rasterize shifted (* factor width) height)))
                   (cover (if bold? (w-embolden cover (* factor width) height factor) cover))
                   (width (if bold? (1+ width) width)))
              (case mode
                (:subpixel (make-w-glyph left top width height advance (w-subpixel-filter cover width height) 3))
                (:mono (make-w-glyph left top width height advance (w-threshold cover)))
                (t (make-w-glyph left top width height advance cover)))))))))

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

;;; ---- bitmap fonts (D161): .fon files

(defstruct (w-strike (:conc-name w-strike/)
                     (:constructor make-w-strike (height ascent leading average widest first last default widths offsets fixed?))
                     (:copier nil))
  "One size of a bitmap font: its cell HEIGHT, ASCENT and internal LEADING, AVERAGE and WIDEST character widths, the
FIRST and LAST characters and the DEFAULT one (an index from FIRST), each character's width and where its bitmap is
in the file (vectors by index from FIRST; a bitmap is byte columns of HEIGHT rows, bit 7 leftmost), and whether
every character is as wide (FIXED?)."
  (height 16 :read-only t) (ascent 12 :read-only t) (leading 0 :read-only t) (average 8 :read-only t)
  (widest 8 :read-only t) (first 32 :read-only t) (last 126 :read-only t) (default 0 :read-only t)
  (widths #() :read-only t) (offsets #() :read-only t) (fixed? t :read-only t))

(defun fon-read-face (key data)
  "The TT-FACE (of kind :BITMAP) of the bitmap font file KEY whose bytes are DATA: the raster FONT resources
(versions 2 and 3) of its NE module of the first one's face and style, each size a W-STRIKE; NIL when it is not one
DJOS reads."
  (ignore-errors
   (when (and (> (length data) #x40) (= (aref data 0) #x4D) (= (aref data 1) #x5A))
     (let ((ne (little-endian-u32 data #x3C)))
       (when (and (= (aref data ne) #x4E) (= (aref data (1+ ne)) #x45))
         (let* ((table (+ ne (u16 data (+ ne #x24)))) (shift (u16 data table)) (fonts '()))
           (do ((at (+ table 2))) ((zerop (u16 data at)))
             (let ((type (u16 data at)) (count (u16 data (+ at 2))))
               (when (= type #x8008)
                 (dotimes (k count) (push (ash (u16 data (+ at 8 (* 12 k))) shift) fonts)))
               (incf at (+ 8 (* 12 count)))))
           (let ((face (make-tt-face key data)) (strikes '()))
             (dolist (f (reverse fonts))
               (let ((version (u16 data f)))
                 (when (and (member version '(#x200 #x300)) (not (logtest (u16 data (+ f 66)) 1)))
                   (let* ((name (let ((at (+ f (little-endian-u32 data (+ f 105)))))
                                  (coerce (loop for k from at while (/= (aref data k) 0) collect (code-char (aref data k))) 'string)))
                          (weight (u16 data (+ f 83))) (italic (/= (aref data (+ f 80)) 0))
                          (first (aref data (+ f 95))) (last (aref data (+ f 96)))
                          (count (1+ (- last first)))
                          (entry (if (= version #x200) 4 6)) (table (+ f (if (= version #x200) 118 148)))
                          (widths (make-array count)) (offsets (make-array count)))
                     (when (null strikes)
                       (setf (tt-face/kind face) :bitmap (tt-face/family face) name (tt-face/weight face) weight
                             (tt-face/italic face) italic))
                     (when (and (string= name (tt-face/family face)) (= weight (tt-face/weight face)))
                       (dotimes (k count)
                         (let ((e (+ table (* entry k))))
                           (setf (aref widths k) (u16 data e)
                                 (aref offsets k) (+ f (if (= version #x200) (u16 data (+ e 2)) (little-endian-u32 data (+ e 2)))))))
                       (push (make-w-strike (u16 data (+ f 88)) (u16 data (+ f 74)) (u16 data (+ f 76)) (u16 data (+ f 91))
                                            (u16 data (+ f 93)) first last (min (aref data (+ f 97)) (1- count)) widths offsets
                                            (/= (u16 data (+ f 86)) 0))
                             strikes))))))
             (when strikes
               (setf (tt-face/strikes face) (sort strikes #'< :key #'w-strike/height))
               face))))))))

(defun w-strike-glyph (data strike code scale bold? italic?)
  "The glyph of CODE (the default character when the font has none) of the bitmap font STRIKE, whose file's bytes
are DATA, each pixel SCALE by SCALE, BOLD? (struck again a pixel to the right) and ITALIC? (rows above the baseline
moved right, a pixel every four rows)."
  (let* ((k (if (<= (w-strike/first strike) code (w-strike/last strike)) (- code (w-strike/first strike)) (w-strike/default strike)))
         (w (aref (w-strike/widths strike) k)) (h (w-strike/height strike)) (at (aref (w-strike/offsets strike) k))
         (ascent (* scale (w-strike/ascent strike)))
         (slant (if italic? (ceiling ascent 4) 0))
         (width (+ (* w scale) slant (if bold? 1 0))) (height (* h scale))
         (alpha (make-array (* width height) :element-type '(unsigned-byte 8) :initial-element 0)))
    (dotimes (row h)
      (dotimes (column w)
        (when (logbitp (- 7 (mod column 8)) (aref data (+ at (* (floor column 8) h) row)))
          (dotimes (dy scale)
            (let* ((y (+ (* row scale) dy)) (shift (if italic? (max 0 (floor (- ascent y) 4)) 0)))
              (dotimes (dx scale)
                (let ((i (+ (* y width) (* column scale) dx shift)))
                  (setf (aref alpha i) 255)
                  (when bold? (setf (aref alpha (1+ i)) 255)))))))))
    (make-w-glyph 0 (- ascent) width height (+ (* w scale) (if bold? 1 0)) alpha)))

(defun w-read-font-file (key data)
  "The TT-FACEs of the font file KEY whose bytes are DATA (TrueType, OpenType or a bitmap font; a variable font's
named instances, D163), a list."
  (or (tt-read-faces key data) (let ((face (fon-read-face key data))) (and face (list face)))))

;;; ---- the faces a program has

(defvar *w-font-faces* (make-hash-table :test 'equal)
  "The faces read, a list by file key (NIL: no face DJOS reads), shared by every program (D160).")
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
  "The faces of the font file KEY, a list, read once."
  (call-with-mutex *w-font-lock*
    (lambda ()
      (multiple-value-bind (face known?) (gethash key *w-font-faces*)
        (if known?
            face
            (setf (gethash key *w-font-faces*)
                  (let ((data (w-file-octets key))) (and data (w-read-font-file key data)))))))))

(defun w-font-faces ()
  "The faces the current program has: the font files (.ttf, .otf, .fon) of its C:\\Windows\\Fonts and those
AddFontResourceEx added."
  (let ((directory (multiple-value-bind (key directory?) (w-find-path "C:\\Windows\\Fonts") (and directory? key))))
    (mapcan (lambda (key) (copy-list (w-font-face-at key)))
                        (append (and directory
                                     (mapcar (lambda (name) (concatenate 'string directory "/" name))
                                             (remove-if-not (lambda (name) (let ((n (length name)))
                                                                             (and (> n 4) (member (subseq name (- n 4)) '(".ttf" ".otf" ".fon") :test #'string-equal))))
                                                            (w-directory-names directory))))
                                *w-font-files*))))

(defun w-find-face (name weight italic?)
  "The face of the family NAME (or its substitute) nearest WEIGHT and ITALIC?, and whether bold and italic must be
made the synthetic way; NIL when there is none.  NAME is cut to 31 characters, as a LOGFONT holds it."
  (let* ((faces (w-font-faces))
         (name (subseq name 0 (min 31 (length name))))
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
                   (:constructor make-w-font (name height width weight italic underline strikeout &optional (quality 0)))
                   (:copier nil))
  "A font as a program asked for it: a LOGFONT's face NAME, HEIGHT (negative: the em's; 0: the default), WIDTH (0:
the face's), WEIGHT, ITALIC, UNDERLINE, STRIKEOUT and QUALITY; and, once found for its program, what draws it
(W-FONT-FORM)."
  (name "" :read-only t) (height 0 :read-only t) (width 0 :read-only t) (weight 400 :read-only t)
  (italic nil :read-only t) (underline nil :read-only t) (strikeout nil :read-only t)
  (form nil)
  (quality 0 :read-only t))                                             ; the LOGFONT's lfQuality (D161)

(defstruct (w-font-form (:conc-name w-font-form/) (:constructor make-w-font-form (face em ascent descent average widest
                                                                                bold? italic? cell-width
                                                                                &optional (mode :gray) strike (scale 1)))
                        (:copier nil))
  "How a font is drawn: a TrueType FACE at EM pixels, or the kernel font (FACE NIL) in cells CELL-WIDTH wide; its
ASCENT and DESCENT in pixels, AVERAGE and WIDEST character widths, synthetic BOLD? and ITALIC?, and its glyphs by
character code."
  (face nil :read-only t) (em 16 :read-only t) (ascent 12 :read-only t) (descent 4 :read-only t)
  (average 8 :read-only t) (widest 8 :read-only t) (bold? nil :read-only t) (italic? nil :read-only t)
  (cell-width 8 :read-only t)
  (glyphs (make-hash-table) :read-only t)
  ;; D161: how outlines are covered (TT-MAKE-GLYPH's mode), and a bitmap font's W-STRIKE and how much it is scaled
  (mode :gray :read-only t) (strike nil :read-only t) (scale 1 :read-only t))

(defvar *w-system-font* (make-w-font "System" 16 8 400 nil nil nil)
  "The stock fonts', the kernel's 8 by 16 font.")

(defun w-font-of (dc)
  "The W-FONT selected into DC."
  (let ((font (w-object (w-dc/font dc)))) (if (w-font? font) font *w-system-font*)))

(defun w-font-mode (font)
  "How FONT's outlines are covered, by its quality: NONANTIALIASED_QUALITY (3) :MONO, CLEARTYPE_QUALITY (5) and
CLEARTYPE_NATURAL_QUALITY (6) :SUBPIXEL, any other :GRAY."
  (case (w-font/quality font) (3 :mono) ((5 6) :subpixel) (t :gray)))

(defun w-strike-form (face height bold? italic?)
  "How the bitmap font FACE is drawn for a font of HEIGHT (positive: the cell's; negative: the em's; 0: 16): the
largest size not taller, else the smallest, scaled by the whole number that fits."
  (let* ((want (if (zerop height) 16 (abs height)))
         (measure (lambda (s) (if (minusp height) (- (w-strike/height s) (w-strike/leading s)) (w-strike/height s))))
         (strikes (tt-face/strikes face))
         (fitting (remove-if (lambda (s) (> (funcall measure s) want)) strikes))
         (strike (if fitting (car (last fitting)) (first strikes)))
         (scale (max 1 (floor want (max 1 (funcall measure strike))))))
    (make-w-font-form face (* scale (- (w-strike/height strike) (w-strike/leading strike))) (* scale (w-strike/ascent strike))
                      (* scale (- (w-strike/height strike) (w-strike/ascent strike))) (* scale (w-strike/average strike))
                      (* scale (w-strike/widest strike)) bold? italic? (* scale (w-strike/average strike)) :mono strike scale)))

(defun w-font-form-of (font)
  "How FONT is drawn, worked out once."
  (or (w-font/form font)
      (setf (w-font/form font)
            (let ((height (w-font/height font)) (weight (w-font/weight font)) (italic? (w-font/italic font)))
              (multiple-value-bind (face bold? slant?) (w-find-face (w-font/name font) weight italic?)
                (cond ((and face (eq (tt-face/kind face) :bitmap)) (w-strike-form face height bold? slant?))
                      (face
                       (let* ((units (tt-face/units face))
                              (em (max 1 (cond ((< height 0) (- height))
                                               (t (round (* (if (zerop height) 16 height) units)
                                                         (+ (tt-face/ascent face) (tt-face/descent face)))))))
                              (scale (/ em units)))
                         (make-w-font-form face em (round (* scale (tt-face/ascent face))) (round (* scale (tt-face/descent face)))
                                           (max 1 (round (* scale (tt-face/average face)))) (max 1 (round (* scale (tt-face/widest face))))
                                           bold? slant? 0 (w-font-mode font))))
                      (t
                       (let* ((cell (max 1 (if (zerop height) 16 (abs height))))
                              (cell-width (if (plusp (w-font/width font)) (w-font/width font) (max 1 (round (* 8 cell) 16))))
                              (ascent (round (* 12 cell) 16)))
                         (make-w-font-form nil cell ascent (- cell ascent) cell-width cell-width (>= weight 600) italic? cell-width)))))))))

(defun w-glyph-of (form code)
  "The glyph of the character CODE in the font drawn as FORM."
  (or (gethash code (w-font-form/glyphs form))
      (setf (gethash code (w-font-form/glyphs form))
            (let ((face (w-font-form/face form)))
              (cond ((null face)
                     (w-bitmap-glyph code (w-font-form/cell-width form) (+ (w-font-form/ascent form) (w-font-form/descent form))
                                     (w-font-form/ascent form) (w-font-form/bold? form) (w-font-form/italic? form)))
                    ((w-font-form/strike form)
                     (w-strike-glyph (tt-face/data face) (w-font-form/strike form) code (w-font-form/scale form)
                                     (w-font-form/bold? form) (w-font-form/italic? form)))
                    (t (call-with-mutex *w-font-lock*
                         (lambda () (tt-make-glyph face code (w-font-form/em form) (w-font-form/bold? form) (w-font-form/italic? form)
                                                   (w-font-form/mode form))))))))))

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
                      nil (w-octet-vector (w-glyph/alpha glyph)) color (w-glyph/channels glyph)))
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

(defun w-make-font (name height width weight italic underline strikeout &optional (quality 0))
  "A new font's handle."
  (w-new-handle (make-w-font name height width weight italic underline strikeout quality)))

(defun w-logfont (address wide?)
  "The font a LOGFONT at ADDRESS asks for: (name height width weight italic underline strikeout quality)."
  (let ((b (w-read address 28)))
    (list (w-text-at (+ address 28) wide?) (w-s32 (little-endian-u32 b 0)) (w-s32 (little-endian-u32 b 4))
          (little-endian-u32 b 16) (/= (aref b 20) 0) (/= (aref b 21) 0) (/= (aref b 22) 0) (aref b 26))))

(defun w-put-logfont (address font wide?)
  "Write FONT as a LOGFONT at ADDRESS."
  (w-write address (make-array (if wide? 92 60) :element-type '(unsigned-byte 8) :initial-element 0))
  (w-put-u32 address (ldb (byte 32 0) (w-font/height font)))
  (w-put-u32 (+ address 4) (ldb (byte 32 0) (w-font/width font)))
  (w-put-u32 (+ address 16) (w-font/weight font))
  (w-put-u8 (+ address 20) (if (w-font/italic font) 1 0))
  (w-put-u8 (+ address 21) (if (w-font/underline font) 1 0))
  (w-put-u8 (+ address 22) (if (w-font/strikeout font) 1 0))
  (w-put-u8 (+ address 26) (w-font/quality font))
  (w-control-text-out (w-font/name font) (+ address 28) 32 wide?))

(define-win32-both w-create-font ("gdi32.dll" ("CreateFontA") ("CreateFontW"))
    ((height :int) (width :int) nil nil (weight :int) (italic :uint) (underline :uint) (strikeout :uint) nil nil nil
     (quality :uint) nil face)
  "A font of the face FACE (a name; 0: the system's), HEIGHT (negative: the em's), WIDTH, WEIGHT, QUALITY, and
ITALIC, UNDERLINE and STRIKEOUT when not 0."
  (w-make-font (if (= face 0) "" (w-text-at face wide?)) height width (if (zerop weight) 400 weight)
               (/= italic 0) (/= underline 0) (/= strikeout 0) (logand quality 255)))

(define-win32-both w-create-font-indirect ("gdi32.dll" ("CreateFontIndirectA") ("CreateFontIndirectW")) (logfont)
  "A font from a LOGFONT."
  (destructuring-bind (name height width weight italic underline strikeout quality) (w-logfont logfont wide?)
    (w-make-font name height width (if (zerop weight) 400 weight) italic underline strikeout quality)))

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
          (w-put-u32 (+ metrics 28) (let ((face (w-font-form/face form)))    ; tmWeight: the face's (D163)
                                      (cond ((or (null face) (w-font-form/strike form)) (w-font/weight font))
                                            ((w-font-form/bold? form) 700)
                                            (t (tt-face/weight face)))))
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
              (w-put-u8 (+ flags 3) (cond ((w-font-form/strike form) (if (w-strike/fixed? (w-font-form/strike form)) 0 1))
                                          ((w-font-form/face form) (logior 1 2 4))
                                          (t 0)))))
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
  "Add the font file at the Windows path PATH for every program; the number of fonts added (0: none read; a variable
font's named instances, D163)."
  (let* ((key (w-find-file (w-text-at path wide?))) (faces (and key (w-font-face-at key))))
    (cond ((null faces) 0)
          (t (call-with-mutex *w-font-lock* (lambda () (pushnew key *w-font-files* :test #'string=))) (length faces)))))

(define-win32-both w-remove-font-resource ("gdi32.dll" ("RemoveFontResourceA" "RemoveFontResourceExA")
                                                      ("RemoveFontResourceW" "RemoveFontResourceExW"))
    (path)
  "Take back the font file at the Windows path PATH that AddFontResource added; 1, or 0 when it had not (D161).
Fonts already made with it keep drawing."
  (let ((key (w-find-file (w-text-at path wide?))))
    (call-with-mutex *w-font-lock*
      (lambda ()
        (if (and key (member key *w-font-files* :test #'string=))
            (progn (setf *w-font-files* (remove key *w-font-files* :test #'string=)) 1)
            0)))))

(define-win32-both w-get-kerning-pairs ("gdi32.dll" ("GetKerningPairsA") ("GetKerningPairsW")) (dc (count :uint) pairs)
  "The kerning pairs of DC's font (its kern table's, GDI reads no other) as COUNT KERNINGPAIRs at PAIRS (first and
second characters, the amount in pixels at the font's size): how many were written, or, when PAIRS is 0, how many
there are (D161)."
  (let* ((target (w-dc-of dc)) (form (and target (w-font-form-of (w-font-of target))))
         (face (and form (null (w-font-form/strike form)) (w-font-form/face form)))
         (all (and face (call-with-mutex *w-font-lock* (lambda () (tt-kerning-pairs face)))))
         (all (if (listp all) all '())))
    (if (= pairs 0)
        (length all)
        (let ((n 0))
          (dolist (pair all n)
            (when (>= n count) (return n))
            (destructuring-bind (first second amount) pair
              (let ((at (+ pairs (* 8 n))))
                (w-put-u16 at first) (w-put-u16 (+ at 2) second)
                (w-put-u32 (+ at 4) (ldb (byte 32 0) (round (* amount (w-font-form/em form)) (tt-face/units face))))))
            (incf n))))))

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
