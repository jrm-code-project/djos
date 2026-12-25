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

;;;; The font files are read in the files loaded before this one: TrueType's tables, outlines and kerning
;;;; (win32-truetype.lisp), CFF outlines (win32-cff.lisp), variations (win32-font-variations.lisp), the autohinter
;;;; and the rasterizers (win32-font-raster.lisp) and TrueType's instructions (win32-tt-instructions.lisp).  This file
;;;; has glyphs, bitmap fonts, the faces a program has, fonts and the text functions.

(in-package "DJOS-SYSTEM")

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
        (let next ((d -2) (weights '(1 2 3 2 1)) (sum 0))
          (if (endp weights)
              (setf (aref out (+ (* y wide) i)) (min 255 (round sum 9)))
              (let ((j (+ i d)))
                (next (1+ d) (rest weights)
                      (if (< -1 j wide) (+ sum (* (first weights) (aref cover (+ (* y wide) j)))) sum)))))))))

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
         (hint (if hinted #'identity (tt-hint face contours scale)))
         (x-scale (if hinted 1 scale)))
    (flet ((transform (x y) (let ((up (funcall hint y))) (values (* factor (+ (* x-scale x) (* slant up))) (- up)))))
      (let* ((polygons (remove nil (mapcar (lambda (c) (tt-flatten c #'transform (eq mode :mono))) contours)))
             (advance (+ (round (* scale (tt-advance face glyph))) (if bold? 1 0))))
        (if (null polygons)
            (make-w-glyph 0 0 0 0 advance nil)
            (let* ((all (apply #'append polygons))
                   (xs (mapcar #'car all)) (ys (mapcar #'cdr all))
                   (spread (if (= factor 3) 1 0))
                   (left (- (floor (fold-left #'min (first xs) (rest xs)) factor) spread))
                   (top (floor (fold-left #'min (first ys) (rest ys))))
                   (width (+ (max 1 (- (ceiling (fold-left #'max (first xs) (rest xs)) factor) left)) spread))
                   (height (max 1 (- (ceiling (fold-left #'max (first ys) (rest ys))) top)))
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
                                  (map 'string #'code-char (subseq data at (position 0 data :start at)))))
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
         (width (if advances (fold-left #'+ 0 advances) (w-text-width form string)))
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
          (for-each-in-range first (1+ last)
            (lambda (code)
              (w-put-u32 (+ buffer (* 4 (- code first))) (w-glyph/advance (w-glyph-of form code)))))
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

(defun w-unit-advances (advances string)
  "ADVANCES, one for each byte of a narrow text, as one for each unit of STRING, which the text is: the sum of the
character's bytes', 0 for a second surrogate.  Unchanged when there is one for each unit already."
  (if (<= (length advances) (length string))
      advances
      (let ((left advances))
        (map 'list
             (lambda (c)
               (let* ((code (char-code c))
                      (bytes (cond ((< code #x80) 1) ((< code #x800) 2) ((<= #xD800 code #xDBFF) 4) ((<= #xDC00 code #xDFFF) 0) (t 3)))
                      (sum 0))
                 (dotimes (k bytes sum) (incf sum (or (pop left) 0)))))
             string))))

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
                                           (w-unit-advances (map-range 0 count (lambda (k) (w-s32 (little-endian-u32 b (* 4 k)))))
                                                            string)))
                          :opaque-rect (and box (logtest options 2) box)
                          :clip-rect (and box (logtest options 4) box))
          1))))

(defun w-prefix-text (string)
  "STRING as DrawText shows it unless DT_NOPREFIX: an ampersand marks the next character, which is underlined, and
two make one; the text and the marked character's index (NIL: none)."
  (let ((out (make-string-output-stream)) (mark nil) (shown 0) (k 0) (n (length string)))
    (let next ()
      (when (< k n)
        (let ((c (char string k)))
          (cond ((and (char= c #\&) (< (1+ k) n) (char= (char string (1+ k)) #\&))
                 (write-char #\& out) (incf shown) (incf k 2))
                ((and (char= c #\&) (< (1+ k) n)) (unless mark (setq mark shown)) (incf k))
                (t (write-char c out) (incf shown) (incf k))))
        (next)))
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
                  (progn (w-put-rect rect (list x1 y1 (+ x1 (fold-left (lambda (width l) (max width (w-text-width form (car l)))) 0 lines))
                                                (+ y1 height)))
                         height)
                  (let ((top (cond ((and (logtest format #x20) (logtest format 4)) (+ y1 (floor (- y2 y1 line-height) 2))) ; DT_VCENTER
                                   ((and (logtest format #x20) (logtest format 8)) (- y2 line-height))                    ; DT_BOTTOM
                                   (t y1)))
                        (saved (w-dc/text-align object)))
                    (setf (w-dc/text-align object) 0)
                    (unwind-protect
                         (for-each-from top line-height lines
                           (lambda (y entry)
                             (destructuring-bind (line . mark) entry
                               (let* ((width (w-text-width form line))
                                      (x (cond ((logtest format 1) (+ x1 (floor (- x2 x1 width) 2)))  ; DT_CENTER
                                               ((logtest format 2) (- x2 width))                      ; DT_RIGHT
                                               (t x1))))
                                 (w-dc-draw-text object x y line :clip-rect (and (not (logtest format #x100)) (list x1 y1 x2 y2)))
                                 (when mark
                                   (let ((from (+ x (w-text-width form (subseq line 0 mark))))
                                         (to (+ x (w-text-width form (subseq line 0 (1+ mark))))))
                                     (w-surface-fill object (list from (+ y (w-font-form/ascent form) 1) to (+ y (w-font-form/ascent form) 2))
                                                     (w-colorref-pixel (w-dc/text-color object)))))))))
                      (setf (w-dc/text-align object) saved))
                    height))))))))
