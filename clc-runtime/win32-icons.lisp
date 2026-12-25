;;; -*- mode: lisp; -*-
;;;; Icons and cursors for Win32 programs (D160, D161; split from win32-images.lisp).  An icon is a W-ICON, colors and
;;;; opacities: from a program's RT_GROUP_ICON and RT_ICON resources or an .ico file (BMP images with their AND masks
;;;; or 32-bit alpha; PNG images are passed over), the system's own IDI_ icons (drawn here), or CreateIconIndirect.
;;;; Cursors are icons with a hotspot, from resources, .cur and .ani files (W-ANI-CURSOR, D162) or the stock shapes;
;;;; SetCursor and WM_SETCURSOR.  Also a class's values (GetClassLongPtr, SetClassLongPtr, D162) and ImageList
;;;; dragging (ImageList_BeginDrag and the rest, *W-IMAGE-DRAG*, D161).

(in-package "DJOS-SYSTEM")

;;; ---- icons

(defstruct (w-icon (:conc-name w-icon/) (:predicate w-icon?) (:constructor make-w-icon (width height pixels alpha &optional hotspot))
                   (:copier nil))
  "An icon: WIDTH by HEIGHT PIXELS in the screen's format (an octet vector, four bytes each) and their ALPHA
opacities (an octet vector, one byte each); a cursor's HOTSPOT, (x . y), NIL for an icon (D161)."
  (width 0 :read-only t) (height 0 :read-only t) (pixels nil :read-only t) (alpha nil :read-only t)
  (hotspot nil :read-only t))

(defstruct (w-ani-cursor (:conc-name w-ani-cursor/) (:predicate w-ani-cursor?)
                         (:constructor make-w-ani-cursor (frames steps)) (:copier nil))
  "An animated cursor (D162, a .ani file's): its FRAMES (cursors, W-ICONs) and STEPS, a vector of (frame . jiffies),
a jiffy a sixtieth of a second; SHOWN is the frame the pointer shows of it."
  (frames #() :read-only t) (steps #() :read-only t) (shown nil))

(defun w-ani-cursor-step (cursor)
  "The step of the animated CURSOR showing now, by the clock."
  (let* ((steps (w-ani-cursor/steps cursor))
         (total (fold-left #'+ 0 (map 'list #'cdr steps)))
         (jiffy (mod (floor (* (get-internal-real-time) 60) internal-time-units-per-second) (max 1 total))))
    (or (position-if (lambda (step) (minusp (decf jiffy (cdr step)))) steps) 0)))

(defun w-icon-frame (object &optional step)
  "The icon OBJECT shows: itself, an animated cursor's frame of STEP (by default the step showing now); else NIL."
  (cond ((w-icon? object) object)
        ((w-ani-cursor? object)
         (let ((steps (w-ani-cursor/steps object)))
           (aref (w-ani-cursor/frames object)
                 (car (aref steps (if step (mod step (length steps)) (w-ani-cursor-step object)))))))
        (t nil)))

(defun w-new-octets (count &optional (value 0))
  "A new octet vector of COUNT bytes, VALUE each."
  (let ((v (%make-octets count))) (dotimes (k count v) (%octet-set v k value))))

(defun w-copy-octets (octets)
  "A new octet vector with the bytes of the octet vector OCTETS."
  (let ((v (%make-octets (w-octet-count octets)))) (dotimes (k (w-octet-count octets) v) (%octet-set v k (%octet-ref octets k)))))

(defun w-pixel-array (octets)
  "A new (UNSIGNED-BYTE 8) array, as bitmaps hold their pixels, with the bytes of the octet vector OCTETS."
  (let* ((array (make-array (w-octet-count octets) :element-type '(unsigned-byte 8))) (data (w-octet-vector array)))
    (dotimes (k (w-octet-count octets) array) (%octet-set data k (%octet-ref octets k)))))

(defun w-scale-image (pixels alpha width height new-width new-height)
  "PIXELS and ALPHA, WIDTH by HEIGHT, made NEW-WIDTH by NEW-HEIGHT by the nearest pixel: two octet vectors."
  (let ((out (w-new-octets (* 4 new-width new-height))) (out-alpha (w-new-octets (* new-width new-height))))
    (dotimes (y new-height)
      (let ((sy (floor (* y height) new-height)))
        (dotimes (x new-width)
          (let ((s (+ (* sy width) (floor (* x width) new-width))) (d (+ (* y new-width) x)))
            (dotimes (b 4) (%octet-set out (+ (* 4 d) b) (%octet-ref pixels (+ (* 4 s) b))))
            (%octet-set out-alpha d (if alpha (%octet-ref alpha s) 255))))))
    (values out out-alpha)))

(defun w-icon-sized (icon width height)
  "ICON as WIDTH by HEIGHT (itself when it is that size already, or either is 0)."
  (if (or (zerop width) (zerop height) (and (= width (w-icon/width icon)) (= height (w-icon/height icon))))
      icon
      (multiple-value-bind (pixels alpha)
          (w-scale-image (w-icon/pixels icon) (w-icon/alpha icon) (w-icon/width icon) (w-icon/height icon) width height)
        (make-w-icon width height pixels alpha))))

(defun w-decode-icon (image at size)
  "The W-ICON of the icon image (a BITMAPINFOHEADER of twice the height, colors, the XOR bits, the AND mask) of
SIZE bytes at AT of IMAGE; NIL for a PNG image or one DJOS cannot read."
  (unless (or (< (- (length image) at) 40)
              (and (= (aref image at) #x89) (= (aref image (+ at 1)) #x50) (= (aref image (+ at 2)) #x4E)))
    (ignore-errors
     (let* ((width (w-s32 (little-endian-u32 image (+ at 4))))
            (height (floor (abs (w-s32 (little-endian-u32 image (+ at 8)))) 2))
            (bits (u16 image (+ at 14)))
            (used (little-endian-u32 image (+ at 32)))
            (header (little-endian-u32 image at))
            (colors (if (<= bits 8) (if (> used 0) used (ash 1 bits)) 0))
            (data (+ header (* 4 colors)))
            (xor-stride (* 4 (ceiling (* width bits) 32)))
            (and-stride (* 4 (ceiling width 32)))
            (mask (+ data (* xor-stride height)))
            (copy (make-array (min size (- (length image) at)) :element-type '(unsigned-byte 8))))
       (replace copy image :start2 at)
       ;; the colors alone: half the height, bottom up
       (dotimes (b 4) (setf (aref copy (+ 8 b)) (ldb (byte 8 (* 8 b)) height)))
       (let* ((bitmap (w-decode-dib copy 0))
              (pixels (w-new-octets (* 4 width height)))
              (alpha (w-new-octets (* width height)))
              (alpha-bytes? (and (= bits 32)
                                 (dotimes (k (* width height) nil)
                                   (unless (zerop (aref copy (+ data (* 4 k) 3))) (return t))))))
         (let ((from (w-octet-vector (w-bitmap/pixels bitmap))))
           (dotimes (k (min (w-octet-count pixels) (w-octet-count from))) (%octet-set pixels k (%octet-ref from k))))
         (dotimes (y height)
           (let ((row (- height 1 y)))
             (dotimes (x width)
               (%octet-set alpha (+ (* y width) x)
                           (cond (alpha-bytes? (aref copy (+ data (* row xor-stride) (* 4 x) 3)))
                                 ((>= (+ mask (* row and-stride) (floor x 8)) (length copy)) 255)
                                 ((logbitp (- 7 (mod x 8)) (aref copy (+ mask (* row and-stride) (floor x 8)))) 0)
                                 (t 255))))))
         (make-w-icon width height pixels alpha))))))

(defun w-icon-entries (image at entry-size)
  "The entries of the GRPICONDIR or ICONDIR at AT of IMAGE, whose entries are ENTRY-SIZE bytes (14 or 16): (width
height bits id-or-offset size) each."
  (map-range 0 (u16 image (+ at 4))
    (lambda (k)
      (let ((e (+ at 6 (* entry-size k))))
        (list (if (zerop (aref image e)) 256 (aref image e)) (if (zerop (aref image (+ e 1))) 256 (aref image (+ e 1)))
              (u16 image (+ e 6))
              (if (= entry-size 14) (u16 image (+ e 12)) (little-endian-u32 image (+ e 12)))
              (little-endian-u32 image (+ e 8)))))))

(defun w-icon-choices (entries width height)
  "ENTRIES in the order to try them for a WIDTH by HEIGHT icon: the nearest size first, the most colors first
among equals."
  (sort (copy-list entries) #'<
        :key (lambda (e) (- (* 64 (+ (abs (- (first e) width)) (abs (- (second e) height)))) (min 32 (third e))))))

(defun w-resource-icon (module name width height)
  "The W-ICON of MODULE's icon resource NAME nearest WIDTH by HEIGHT, or NIL."
  (multiple-value-bind (rva size) (w-resource module 14 name)
    (declare (ignore size))
    (when rva
      (let ((image (w-module/image module)))
        (dolist (entry (w-icon-choices (w-icon-entries image rva 14) width height) nil)
          (multiple-value-bind (at length) (w-resource module 3 (fourth entry))
            (let ((icon (and at (w-decode-icon image at length))))
              (when icon (return icon)))))))))

(defun w-file-icon (octets width height)
  "The W-ICON of the .ico file OCTETS nearest WIDTH by HEIGHT, or NIL."
  (when (and (> (length octets) 6) (= (u16 octets 2) 1))
    (dolist (entry (w-icon-choices (w-icon-entries octets 0 16) width height) nil)
      (let ((icon (w-decode-icon octets (fourth entry) (fifth entry))))
        (when icon (return icon))))))

(defun w-stock-icon (id size)
  "The system's icon ID (IDI_APPLICATION 32512 ... IDI_SHIELD 32518) drawn SIZE pixels square, or NIL."
  (when (<= 32512 id 32518)
    (let* ((pixels (w-new-octets (* 4 size size))) (alpha (w-new-octets (* size size)))
           (c (/ (1- size) 2.0)) (r (/ size 2.0)))
      (flet ((put (x y color)
               (when (and (< -1 x size) (< -1 y size))
                 (%octets-fill32 pixels (* 4 (+ (* y size) x)) 1 color)
                 (%octet-set alpha (+ (* y size) x) 255)))
             (inside-disc? (x y) (< (+ (expt (- x c) 2) (expt (- y c) 2)) (* r r)))
             (inside-triangle? (x y) (let ((half (* (/ (+ y 1) size) r))) (<= (abs (- x c)) half))))
        (let ((background (case id
                            (32513 (w-color 220 32 32)) (32514 (w-color 32 96 208)) (32515 (w-color 248 208 32))
                            (32516 (w-color 32 96 208)) (32518 (w-color 240 184 0)) (t (w-color 255 255 255))))
              (ink (if (= id 32515) (w-color 0 0 0) (w-color 255 255 255))))
          (dotimes (y size)
            (dotimes (x size)
              (cond ((member id '(32512 32517))
                     (when (and (< 1 x (- size 2)) (< 3 y (- size 3)))
                       (put x y (cond ((or (= x 2) (= x (- size 3)) (= y 4) (= y (- size 4))) (w-color 0 0 0))
                                      ((< y (+ 4 (floor size 6))) (w-color 0 0 128))
                                      (t background)))))
                    ((= id 32515) (when (inside-triangle? x y) (put x y background)))
                    ((inside-disc? x y) (put x y background)))))
          ;; the symbol: a letter of the kernel font, scaled
          (let ((code (case id (32513 #.(char-code #\X)) (32514 #.(char-code #\?)) (32515 #.(char-code #\!)) (32516 #.(char-code #\i)) (t nil))))
            (when code
              (let* ((cell-height (floor (* size 3) 4)) (cell-width (floor cell-height 2))
                     (glyph (w-bitmap-glyph code cell-width cell-height (floor (* 3 cell-height) 4) t nil))
                     (left (floor (- size (w-glyph/width glyph)) 2)) (top (floor (- size cell-height) 2)))
                (when (= id 32515) (incf top (floor size 8)))
                (dotimes (y (w-glyph/height glyph))
                  (dotimes (x (w-glyph/width glyph))
                    (when (> (aref (w-glyph/alpha glyph) (+ (* y (w-glyph/width glyph)) x)) 0)
                      (put (+ left x) (+ top y) ink)))))))))
      (make-w-icon size size pixels alpha))))

(defun w-find-icon (instance name width height)
  "The W-ICON LoadIcon or LoadImage means: a stock icon for instance 0 and an IDI_ ID, else INSTANCE's icon
resource NAME (an integer or an upper-case name) nearest WIDTH by HEIGHT."
  (if (and (zerop instance) (integerp name))
      (w-stock-icon name (max width 16))
      (w-resource-icon (w-instance-module instance) name width height)))

(define-win32-both w-load-icon-call ("user32.dll" ("LoadIconA") ("LoadIconW")) (instance name)
  "The icon NAME of the module INSTANCE (0: the system's IDI_ icons), 32 pixels square; 0 when there is none."
  (let ((icon (w-find-icon instance (w-icon-name name wide?) 32 32)))
    (if icon (w-new-handle icon) (w-fail 1813 0))))                      ; ERROR_RESOURCE_TYPE_NOT_FOUND

(defun w-icon-name (name wide?)
  "A resource name as a program passes it, narrow or WIDE?: an integer, or a string in upper case."
  (if (< name #x10000) name (string-upcase (w-window-text name wide?))))

(define-win32-both w-load-image ("user32.dll" ("LoadImageA") ("LoadImageW"))
    (instance name (type :uint) (width :int) (height :int) (flags :uint))
  "IMAGE_BITMAP (0), IMAGE_ICON (1) or IMAGE_CURSOR (2) NAME from the module INSTANCE (0 with an OBM_ or IDI_ ID:
the system's), or from the file NAME with LR_LOADFROMFILE (#x10); WIDTH and HEIGHT 0 mean the image's size, or the
system's with LR_DEFAULTSIZE (#x40)."
  (let* ((file? (logtest flags #x10))
         (key (if file? (w-text-at name wide?) (w-icon-name name wide?)))
         (default (if (logtest flags #x40) 32 0))
         (width (if (zerop width) default width)) (height (if (zerop height) default height)))
    (case type
      (0 (let ((bitmap (if file?
                           (let* ((path (w-find-file key)) (octets (and path (w-file-octets path))))
                             (and octets (> (length octets) 54) (= (aref octets 0) 66) (= (aref octets 1) 77)
                                  (ignore-errors (w-decode-dib octets 14))))
                           (let ((module (w-instance-module instance)))
                             (multiple-value-bind (rva size) (w-resource module 2 key)
                               (declare (ignore size))
                               (and rva (w-decode-dib (w-module/image module) rva)))))))
           (cond ((null bitmap) (w-fail 1814 0))                            ; ERROR_RESOURCE_NAME_NOT_FOUND
                 ((and (plusp width) (plusp height)
                       (or (/= width (w-bitmap/width bitmap)) (/= height (w-bitmap/height bitmap))))
                  (w-new-handle (make-w-bitmap width height
                                               (w-pixel-array (w-scale-image (w-octet-vector (w-bitmap/pixels bitmap)) nil
                                                                             (w-bitmap/width bitmap) (w-bitmap/height bitmap)
                                                                             width height)))))
                 (t (w-new-handle bitmap)))))
      (1 (let ((icon (if file?
                         (let* ((path (w-find-file key)) (octets (and path (w-file-octets path))))
                           (and octets (w-file-icon octets (max width 32) (max height 32))))
                         (w-find-icon instance key (max width 32) (max height 32)))))
           (if icon (w-new-handle (w-icon-sized icon width height)) (w-fail 1814 0))))
      (2 (let ((cursor (cond (file? (let* ((path (w-find-file key)) (octets (and path (w-file-octets path))))
                                       (and octets (w-file-cursor octets (max width 32)))))
                             ((and (zerop instance) (integerp key)) :stock)
                             (t (w-resource-cursor (w-instance-module instance) key (max width 32))))))
           (cond ((eq cursor :stock) (w-stock-cursor-handle key))
                 (cursor (w-new-handle cursor))
                 (t (w-fail 1814 0)))))
      (t (w-fail 87 0)))))

(define-win32 w-create-icon-indirect ("user32.dll" "CreateIconIndirect") (info)
  "An icon from an ICONINFO: the color bitmap (hbmColor at +24) where the mask bitmap (hbmMask at +16) is black;
a monochrome icon's mask alone, its upper half the AND mask and its lower the XOR one."
  (let* ((mask (w-object (w-u64 (+ info 16)))) (color (w-object (w-u64 (+ info 24)))))
    (if (not (w-bitmap? mask))
        (w-fail 87 0)
        (let* ((width (w-bitmap/width mask))
               (height (if (w-bitmap? color) (w-bitmap/height color) (floor (w-bitmap/height mask) 2)))
               (pixels (w-new-octets (* 4 width height))) (alpha (w-new-octets (* width height)))
               (mask-data (w-octet-vector (w-bitmap/pixels mask))))
          (dotimes (k (* width height))
            (let ((transparent? (/= (%octet-ref mask-data (* 4 k)) 0)))
              (%octet-set alpha k (if transparent? 0 255))
              (if (w-bitmap? color)
                  (when (< k (* (w-bitmap/width color) (w-bitmap/height color)))
                    (dotimes (b 4) (%octet-set pixels (+ (* 4 k) b) (%octet-ref (w-octet-vector (w-bitmap/pixels color)) (+ (* 4 k) b)))))
                  (dotimes (b 3) (%octet-set pixels (+ (* 4 k) b) (%octet-ref mask-data (+ (* 4 (+ k (* width height))) b)))))))
          (w-new-handle (make-w-icon width height pixels alpha))))))

(defun w-draw-icon-on (dc icon x y)
  "Draw ICON on DC at X, Y."
  (w-dc-blend dc x y (w-icon/width icon) (w-icon/height icon) (w-octet-vector (w-icon/pixels icon)) (w-octet-vector (w-icon/alpha icon)) 0))

(define-win32 w-draw-icon ("user32.dll" "DrawIcon") (dc (x :int) (y :int) icon)
  "Draw ICON on DC at X, Y."
  (let ((target (w-dc-of dc)) (object (w-icon-frame (w-object icon))))
    (if (and target object) (progn (w-draw-icon-on target object x y) 1) 0)))

(define-win32 w-draw-icon-ex ("user32.dll" "DrawIconEx")
    (dc (x :int) (y :int) icon (width :int) (height :int) (step :uint) brush (flags :uint))
  "Draw ICON on DC at X, Y, WIDTH by HEIGHT (0: its own size, or the system's with DI_DEFAULTSIZE 8), over a
rectangle filled with BRUSH when it is not 0; DI_MASK (1) alone draws the mask, black where the icon is.  An
animated cursor's frame is that of STEP (D162)."
  (let ((target (w-dc-of dc)) (object (w-icon-frame (w-object icon) step)))
    (if (and target object)
        (let* ((default (logtest flags 8))
               (shown (w-icon-sized object (if (zerop width) (if default 32 0) width) (if (zerop height) (if default 32 0) height))))
          (unless (zerop brush)
            (w-surface-fill target (list x y (+ x (w-icon/width shown)) (+ y (w-icon/height shown))) (w-brush-color brush)))
          (if (= (logand flags 3) 1)
              (w-dc-blend target x y (w-icon/width shown) (w-icon/height shown) nil (w-octet-vector (w-icon/alpha shown)) (w-color 0 0 0))
              (w-draw-icon-on target shown x y))
          1)
        0)))

(define-win32 w-destroy-icon ("user32.dll" "DestroyIcon" "DestroyCursor") (icon)
  "Free ICON (a system cursor stays)."
  (let ((gui (current-w-gui)))
    (when (and (w-icon-frame (w-object icon))
               (not (let ((stock? nil))
                      (maphash (lambda (id handle) (declare (ignore id)) (when (= handle icon) (setq stock? t)))
                               (w-gui/stock-cursors gui))
                      stock?)))
      (remhash icon (w-gui/handles gui)))
    1))

;;; ---- cursors (D161)

(defparameter +w-cursor-shapes+
  '((32513 3 8 ("XXX XXX" "  X.X  " "  X.X  " "  X.X  " "  X.X  " "  X.X  " "  X.X  " "  X.X  "
                "  X.X  " "  X.X  " "  X.X  " "  X.X  " "  X.X  " "  X.X  " "  X.X  " "XXX XXX"))
    (32515 7 7 ("      X      " "      X      " "      X      " "      X      " "      X      " "      X      "
                "XXXXXX XXXXXX" "      X      " "      X      " "      X      " "      X      " "      X      "
                "      X      "))
    (32648 7 7 ("     .....     " "   ..XXXXX..   " "  ..XXXXXXX..  " " ..XXX   XXX.. " " .XXXX.    XX. "
                ".XXXXXX.   XXX." ".XX .XXX.   XX." ".XX  .XXX.  XX." ".XX   .XXX. XX." ".XXX   .XXXXXX."
                " .XX    .XXXX. " " ..XXX   XXX.. " "  ..XXXXXXX..  " "   ..XXXXX..   " "     .....     ")))
  "The system cursors that are not the arrow, (IDC_ hotspot-x hotspot-y rows) each: IDC_IBEAM, IDC_CROSS and IDC_NO
(D162: OLE dragging where nothing takes the drop); X black, . white.")

(defun w-pattern-cursor (rows hx hy)
  "A cursor from ROWS of characters (X black, . white, else clear) whose hotspot is HX, HY."
  (let* ((width (fold-left #'max 0 (mapcar #'length rows))) (height (length rows))
         (pixels (w-new-octets (* 4 width height))) (alpha (w-new-octets (* width height))))
    (for-each-from 0 1 rows
      (lambda (y row)
        (dotimes (x (length row))
          (let ((c (char row x)) (k (+ (* y width) x)))
            (when (member c '(#\X #\.))
              (%octets-fill32 pixels (* 4 k) 1 (if (char= c #\X) (w-color 0 0 0) (w-color 255 255 255)))
              (%octet-set alpha k 255))))))
    (make-w-icon width height pixels alpha (cons hx hy))))

(defun w-stock-cursor-handle (id)
  "The current program's handle of the system cursor ID (IDC_ARROW 32512 ... IDC_HELP 32651), the same each time
as Windows' are shared: the arrow for those without a shape of their own (+W-CURSOR-SHAPES+)."
  (let ((gui (current-w-gui)))
    (or (gethash id (w-gui/stock-cursors gui))
        (setf (gethash id (w-gui/stock-cursors gui))
              (w-new-handle (let ((shape (assoc id +w-cursor-shapes+)))
                              (if shape
                                  (w-pattern-cursor (fourth shape) (second shape) (third shape))
                                  (w-pattern-cursor +cursor-arrow+ 0 0))))))))

(defun w-cursor-of (icon hx hy)
  "ICON as a cursor whose hotspot is HX, HY."
  (make-w-icon (w-icon/width icon) (w-icon/height icon) (w-icon/pixels icon) (w-icon/alpha icon) (cons hx hy)))

(defun w-resource-cursor (module name width)
  "The cursor of MODULE's cursor resource NAME nearest WIDTH pixels wide, or NIL: an animated one (D162,
RT_ANICURSOR, a .ani file), else RT_GROUP_CURSOR's, its images RT_CURSOR (a hotspot, then an icon image)."
  (multiple-value-bind (rva size) (w-resource module 21 name)
    (if rva
        (w-ani-cursor (subseq (w-module/image module) rva (+ rva size)) width)
        (w-group-cursor module name width))))

(defun w-group-cursor (module name width)
  "The cursor of MODULE's RT_GROUP_CURSOR resource NAME nearest WIDTH pixels wide, or NIL."
  (multiple-value-bind (rva size) (w-resource module 12 name)
    (declare (ignore size))
    (when rva
      (let* ((image (w-module/image module))
             (entries (map-range 0 (u16 image (+ rva 4))
                        (lambda (k)
                          (let ((e (+ rva 6 (* 14 k)))) (list (u16 image e) (u16 image (+ e 6)) (u16 image (+ e 12))))))))
        (dolist (entry (sort entries #'< :key (lambda (e) (- (* 64 (abs (- (first e) width))) (min 32 (second e))))) nil)
          (multiple-value-bind (at length) (w-resource module 1 (third entry))
            (let ((icon (and at (> length 4) (w-decode-icon image (+ at 4) (- length 4)))))
              (when icon (return (w-cursor-of icon (u16 image at) (u16 image (+ at 2))))))))))))

(defun w-fourcc (octets at)
  "The four characters at AT of OCTETS, a RIFF chunk's ID."
  (map 'string #'code-char (subseq octets at (+ at 4))))

(defun w-ani-cursor (octets width)
  "The animated cursor of the .ani file OCTETS (D162: RIFF ACON; its anih header, rate and seq chunks and LIST fram
of icon chunks, each a .cur or .ico file), frames nearest WIDTH pixels wide; NIL when it is none."
  (let ((length (w-octet-count octets)) (frames '()) (rates nil) (sequence nil) (header nil))
    (when (and (>= length 12) (string= (w-fourcc octets 0) "RIFF") (string= (w-fourcc octets 8) "ACON"))
      (flet ((chunks (from to receiver)
               (do ((at from (+ at 8 (* 2 (ceiling (little-endian-u32 octets (+ at 4)) 2)))))
                   ((> (+ at 8) to))
                 (let ((size (little-endian-u32 octets (+ at 4))))
                   (when (<= (+ at 8 size) to) (funcall receiver (w-fourcc octets at) (+ at 8) size)))))
             (u32s (at size) (coerce (map-range 0 (floor size 4)
                                       (lambda (k) (little-endian-u32 octets (+ at (* 4 k))))) 'vector)))
        (chunks 12 (min length (+ 8 (little-endian-u32 octets 4)))
                (lambda (id at size)
                  (cond ((and (string= id "anih") (>= size 36))
                         (setq header (list (little-endian-u32 octets (+ at 4)) (little-endian-u32 octets (+ at 8))
                                            (little-endian-u32 octets (+ at 28)))))
                        ((string= id "rate") (setq rates (u32s at size)))
                        ((string= id "seq ") (setq sequence (u32s at size)))
                        ((and (string= id "LIST") (>= size 4) (string= (w-fourcc octets at) "fram"))
                         (chunks (+ at 4) (+ at size)
                                 (lambda (id at size)
                                   (when (string= id "icon")
                                     (let ((file (subseq octets at (+ at size))))
                                       (push (or (w-file-cursor file width)
                                                 (let ((icon (w-file-icon file width width))) (and icon (w-cursor-of icon 0 0))))
                                             frames)))))))))
        (let ((frames (coerce (reverse frames) 'vector)))
          (when (and header (plusp (length frames)) (every #'identity frames))
            (destructuring-bind (count steps rate) header
              (declare (ignore count))
              (let ((steps (max 1 (if sequence (length sequence) (if (plusp steps) steps (length frames))))))
                (make-w-ani-cursor
                 frames
                 (coerce (map-range 0 steps
                           (lambda (k)
                             (cons (min (1- (length frames)) (if (and sequence (< k (length sequence))) (aref sequence k) (mod k (length frames))))
                                   (max 1 (if (and rates (< k (length rates))) (aref rates k) (if (plusp rate) rate 10))))))
                         'vector))))))))))

(defun w-file-cursor (octets width)
  "The cursor of the .cur file OCTETS nearest WIDTH pixels wide, or NIL; a .ani file's animated cursor (D162)."
  (if (and (>= (w-octet-count octets) 12) (string= (w-fourcc octets 0) "RIFF"))
      (w-ani-cursor octets width)
      (w-still-cursor octets width)))

(defun w-still-cursor (octets width)
  "The cursor of the .cur file OCTETS nearest WIDTH pixels wide, or NIL."
  (when (and (> (w-octet-count octets) 6) (= (u16 octets 2) 2))
    (let ((entries (map-range 0 (u16 octets 4)
                     (lambda (k)
                       (let ((e (+ 6 (* 16 k))))
                         (list (if (zerop (aref octets e)) 256 (aref octets e)) (u16 octets (+ e 4)) (u16 octets (+ e 6))
                               (little-endian-u32 octets (+ e 12)) (little-endian-u32 octets (+ e 8))))))))
      (dolist (entry (sort entries #'< :key (lambda (e) (abs (- (first e) width)))) nil)
        (destructuring-bind (w hx hy at length) entry
          (declare (ignore w))
          (let ((icon (w-decode-icon octets at length)))
            (when icon (return (w-cursor-of icon hx hy)))))))))

(define-win32-both w-load-cursor ("user32.dll" ("LoadCursorA") ("LoadCursorW")) (instance name)
  "The cursor NAME of the module INSTANCE, or with instance 0 the system's IDC_ cursor; 0 when there is none."
  (let ((name (w-icon-name name wide?)))
    (if (and (zerop instance) (integerp name))
        (w-stock-cursor-handle name)
        (let ((cursor (w-resource-cursor (w-instance-module instance) name 32)))
          (if cursor (w-new-handle cursor) (w-fail 1813 0))))))         ; ERROR_RESOURCE_TYPE_NOT_FOUND

(define-win32-both w-load-cursor-from-file ("user32.dll" ("LoadCursorFromFileA") ("LoadCursorFromFileW")) (path)
  "The cursor of the .cur or .ani file at the Windows path PATH, or 0."
  (let* ((key (w-find-file (w-text-at path wide?))) (octets (and key (w-file-octets key)))
         (cursor (and octets (w-file-cursor octets 32))))
    (if cursor (w-new-handle cursor) (w-fail 2 0))))

(define-win32 w-create-cursor ("user32.dll" "CreateCursor")
    (instance (hx :int) (hy :int) (width :int) (height :int) and-plane xor-plane)
  "A monochrome cursor WIDTH by HEIGHT from its AND and XOR planes (rows of bits, each a whole number of words): AND
1 XOR 0 clear, AND 0 black or, with XOR 1, white; hotspot HX, HY."
  (declare (ignore instance))
  (let* ((stride (* 2 (ceiling width 16))) (ands (w-read and-plane (* stride height))) (xors (w-read xor-plane (* stride height)))
         (pixels (w-new-octets (* 4 width height))) (alpha (w-new-octets (* width height))))
    (dotimes (y height)
      (dotimes (x width)
        (let* ((at (+ (* y stride) (floor x 8))) (bit (- 7 (mod x 8))) (k (+ (* y width) x)))
          (unless (and (logbitp bit (aref ands at)) (not (logbitp bit (aref xors at))))
            (%octet-set alpha k 255)
            (%octets-fill32 pixels (* 4 k) 1 (if (and (not (logbitp bit (aref ands at))) (logbitp bit (aref xors at)))
                                                 (w-color 255 255 255) (w-color 0 0 0)))))))
    (w-new-handle (make-w-icon width height pixels alpha (cons hx hy)))))

(defun w-cursor-image (gui)
  "What the pointer looks like for GUI's cursor, as graphics.lisp's CURSOR-IMAGE: :NONE when hidden or none."
  (let* ((object (w-object (w-gui/cursor gui))) (cursor (w-icon-frame object)))
    (when (w-ani-cursor? object) (setf (w-ani-cursor/shown object) cursor))
    (cond ((or (minusp (w-gui/cursor-count gui)) (zerop (w-gui/cursor gui))) :none)
          ((w-icon? cursor)
           (let ((hotspot (or (w-icon/hotspot cursor) (cons (floor (w-icon/width cursor) 2) (floor (w-icon/height cursor) 2)))))
             (list (w-icon/width cursor) (w-icon/height cursor) (w-octet-vector (w-icon/pixels cursor))
                   (w-octet-vector (w-icon/alpha cursor)) (car hotspot) (cdr hotspot))))
          (t nil))))

(defun w-show-gui-cursor (gui cursor)
  "Make CURSOR (a handle, 0 none) GUI's and the pointer's."
  (setf (w-gui/cursor gui) cursor)
  (set-canvas-cursor-image (w-screen) (w-cursor-image gui)))

(defun w-animate-cursor (gui)
  "Show the next frame of GUI's cursor when it is an animated one whose frame has changed (D162: from the message
polls)."
  (let ((object (w-object (w-gui/cursor gui))))
    (when (and (w-ani-cursor? object) (not (eq (w-icon-frame object) (w-ani-cursor/shown object))))
      (w-show-gui-cursor gui (w-gui/cursor gui)))))

(define-win32 w-set-cursor ("user32.dll" "SetCursor") (cursor)
  "Make CURSOR (0: none) the pointer's; the one before."
  (let ((gui (current-w-gui))) (prog1 (w-gui/cursor gui) (w-show-gui-cursor gui cursor))))

(define-win32 w-get-cursor ("user32.dll" "GetCursor") ()
  "The pointer's cursor, as SetCursor or WM_SETCURSOR chose it."
  (w-gui/cursor (current-w-gui)))

(define-win32 w-show-cursor ("user32.dll" "ShowCursor") ((show :int))
  "Count the pointer shown (SHOW true) or hidden; it shows while the count is not negative.  The count."
  (let ((gui (current-w-gui)))
    (setf (w-gui/cursor-count gui) (+ (w-gui/cursor-count gui) (if (zerop show) -1 1)))
    (w-show-gui-cursor gui (w-gui/cursor gui))
    (ldb (byte 32 0) (w-gui/cursor-count gui))))

(define-win32 w-get-cursor-pos ("user32.dll" "GetCursorPos" "GetPhysicalCursorPos") (point)
  "Where the mouse is on the screen, as a POINT at POINT."
  (let ((at (w-gui/point (main-w-gui))))
    (w-put-u32 point (ldb (byte 32 0) (car at))) (w-put-u32 (+ point 4) (ldb (byte 32 0) (cdr at)))
    1))

(define-win32 w-set-cursor-pos ("user32.dll" "SetCursorPos" "SetPhysicalCursorPos") ((x :int) (y :int))
  "Move the mouse to X, Y on the screen: its windows hear WM_MOUSEMOVE."
  (win32-mouse x y)
  (when *w-screen* (set-canvas-cursor *w-screen* x y))
  1)

(define-win32 w-clip-cursor ("user32.dll" "ClipCursor") (rect)
  "Keep the mouse in RECT: DJOS does not; TRUE."
  (declare (ignore rect))
  1)

(define-win32 w-get-cursor-info ("user32.dll" "GetCursorInfo") (info)
  "The CURSORINFO at INFO: whether the pointer shows, its cursor and where it is."
  (let ((gui (current-w-gui)))
    (w-put-u32 (+ info 4) (if (minusp (w-gui/cursor-count gui)) 0 1))
    (w-put-u64 (+ info 8) (w-gui/cursor gui))
    (w-put-u32 (+ info 16) (ldb (byte 32 0) (car (w-gui/point (w-gui/main gui)))))
    (w-put-u32 (+ info 20) (ldb (byte 32 0) (cdr (w-gui/point (w-gui/main gui)))))
    1))

(define-win32 w-copy-icon ("user32.dll" "CopyIcon" "CopyCursor") (icon)
  "A new handle of the icon or cursor ICON, or 0."
  (let ((object (w-object icon))) (if (w-icon-frame object) (w-new-handle object) (w-fail 6 0))))

(define-win32 w-get-icon-info ("user32.dll" "GetIconInfo") (icon info)
  "The ICONINFO of the icon or cursor ICON at INFO: whether it is an icon, its hotspot (an icon's middle), and new
mask (white where clear) and color bitmaps; an animated cursor's frame showing now (D162)."
  (let ((object (w-icon-frame (w-object icon))))
    (if (not object)
        (w-fail 1402 0)                                                     ; ERROR_INVALID_CURSOR_HANDLE
        (let* ((width (w-icon/width object)) (height (w-icon/height object))
               (hotspot (or (w-icon/hotspot object) (cons (floor width 2) (floor height 2))))
               (alpha (w-octet-vector (w-icon/alpha object)))
               (mask (w-new-octets (* 4 width height))))
          (dotimes (k (* width height))
            (when (< (%octet-ref alpha k) 128) (%octets-fill32 mask (* 4 k) 1 (w-color 255 255 255))))
          (w-put-u32 info (if (w-icon/hotspot object) 0 1))
          (w-put-u32 (+ info 4) (car hotspot)) (w-put-u32 (+ info 8) (cdr hotspot))
          (w-put-u64 (+ info 16) (w-new-handle (make-w-bitmap width height (w-pixel-array mask))))
          (w-put-u64 (+ info 24) (w-new-handle (make-w-bitmap width height (w-pixel-array (w-octet-vector (w-icon/pixels object))))))
          1))))

(defun w-default-set-cursor (window wparam lparam)
  "DefWindowProc's WM_SETCURSOR for WINDOW, the mouse over the window WPARAM: a child window lets its parent answer
first; then, over a client area (HTCLIENT), WPARAM's cursor (its class's, a control's system one: an EDIT's the
I-beam) becomes the program's, over a frame the arrow.  TRUE."
  (let ((parent (w-window/parent window)))
    (if (and parent (/= 0 (ldb (byte 32 0) (w-send parent #x20 wparam lparam))))
        1
        (let* ((gui (w-window/gui window))
               (cursor (if (= (ldb (byte 16 0) lparam) 1)
                           (let ((target (lookup-w-window wparam)) (control (w-control-of wparam)))
                             (cond (target (w-class/cursor (w-window/class target)))
                                   (control (w-stock-cursor-handle (if (eq (w-control/kind control) :edit) 32513 32512)))
                                   (t 0)))
                           (w-stock-cursor-handle 32512))))
          (unless (zerop cursor) (w-show-gui-cursor gui cursor))
          1))))

;;; ---- a class's values (D162: GetClassLongPtr, SetClassLongPtr)

(defun w-class-value (hwnd index &optional (wide? t))
  "The value at INDEX of the class of the window or control HWND: GCLP_HCURSOR (-12), GCLP_HBRBACKGROUND (-10),
GCLP_WNDPROC (-24), GCLP_HMODULE (-16), GCW_ATOM (-32), GCLP_MENUNAME (-8; a resource number only); a control's
class gives the arrow (an EDIT the I-beam) and the built-in procedure; else 0.  A procedure is as GetClassLongPtrW
(WIDE?) or A gives it (W-PROCEDURE-VALUE)."
  (let ((window (lookup-w-window hwnd)) (control (w-control-of hwnd)))
    (cond ((and window (w-class? (w-window/class window)))
           (let ((class (w-window/class window)))
             (case index
               (-12 (w-class/cursor class))
               (-10 (or (w-class/brush class) 0))
               (-24 (let ((procedure (w-class/procedure class))) (if (integerp procedure)
                                                                   (w-procedure-value procedure (w-class/wide class) wide?)
                                                                   (w-class-procedure-address wide?))))
               (-16 (or (w-class/instance class) 0))
               (-32 (w-class/atom class))
               (-8 (let ((menu (w-class/menu class))) (if (integerp menu) menu 0)))
               (t 0))))
          (control
           (case index
             (-12 (w-stock-cursor-handle (if (eq (w-control/kind control) :edit) 32513 32512)))
             (-24 (w-class-procedure-address wide?))
             (t 0)))
          (t (w-fail 1400) 0))))

(defun w-set-class-value (hwnd index value)
  "Put VALUE at INDEX of the class of the window HWND: its cursor (GCLP_HCURSOR) or background brush
(GCLP_HBRBACKGROUND); other values stay as they are.  The value before."
  (let* ((old (w-class-value hwnd index)) (window (lookup-w-window hwnd))
         (class (and window (w-window/class window))))
    (when (w-class? class)
      (case index
        (-12 (setf (w-class/cursor class) value))
        (-10 (setf (w-class/brush class) value))))
    old))

(define-win32-both w-get-class-long-ptr ("user32.dll" ("GetClassLongPtrA") ("GetClassLongPtrW")) (hwnd (index :int))
  "A value of a window's class (W-CLASS-VALUE)."
  (ldb (byte 64 0) (w-class-value hwnd index wide?)))
(define-win32 w-get-class-long ("user32.dll" "GetClassLongW" "GetClassLongA") (hwnd (index :int))
  "A value of a window's class, 32 bits of it."
  (ldb (byte 32 0) (w-class-value hwnd index)))
(define-win32 w-set-class-long-ptr ("user32.dll" "SetClassLongPtrW" "SetClassLongPtrA") (hwnd (index :int) value)
  "Change a value of a window's class (W-SET-CLASS-VALUE); the value before."
  (ldb (byte 64 0) (w-set-class-value hwnd index value)))
(define-win32 w-set-class-long ("user32.dll" "SetClassLongW" "SetClassLongA") (hwnd (index :int) (value :uint))
  "Change a value of a window's class, 32 bits of it; the value before, 32 bits of it."
  (ldb (byte 32 0) (w-set-class-value hwnd index value)))

;;; ---- dragging an image (D161: ImageList_BeginDrag and the rest)

(defparameter +w-drag-opacity+ 176
  "How opaque a dragged image is drawn (D162: translucent, as the Shell draws its drag images, so what is under it
shows through), of 255.")

(defvar *w-image-drag* nil
  "The image being dragged: (image hotspot-x hotspot-y window-handle x y shown?), the image as graphics.lisp's
DRAW-OVERLAY takes it, X and Y from the window's corner; NIL when none.")

(defun w-image-drag-show ()
  "Show the dragged image where it is now, or take it away when it is hidden or there is none."
  (let ((drag *w-image-drag*))
    (destructuring-bind (&optional image hx hy handle x y shown?) drag
      (declare (ignore hx hy))
      (let ((window (and handle (lookup-w-window handle))))
        (if (and drag shown? window image)
            (set-canvas-drag (w-screen) (+ (w-window/x window) x) (+ (w-window/y window) y) image +w-drag-opacity+)
            (when *w-screen* (set-canvas-drag *w-screen* 0 0 nil)))))))

(define-win32 w-image-list-begin-drag ("comctl32.dll" "ImageList_BeginDrag") (handle (k :int) (hx :int) (hy :int))
  "Begin dragging image K of the image list HANDLE, its hotspot HX, HY; whether it began."
  (let ((list (w-image-list-of handle)))
    (if (and list (< -1 k (length (w-image-list/images list))))
        (let ((icon (aref (w-image-list/images list) k)))
          (setq *w-image-drag*
                (list (list (w-icon/width icon) (w-icon/height icon) (w-octet-vector (w-icon/pixels icon))
                            (w-octet-vector (w-icon/alpha icon)) hx hy)
                      hx hy nil 0 0 nil))
          1)
        0)))

(define-win32 w-image-list-drag-enter ("comctl32.dll" "ImageList_DragEnter") (window (x :int) (y :int))
  "Show the dragged image over WINDOW (0: the screen) at X, Y from its corner."
  (if *w-image-drag*
      (progn (setf (fourth *w-image-drag*) (if (zerop window) nil window)
                   (fifth *w-image-drag*) x (sixth *w-image-drag*) y (seventh *w-image-drag*) t)
             (w-image-drag-show)
             1)
      0))

(define-win32 w-image-list-drag-move ("comctl32.dll" "ImageList_DragMove") ((x :int) (y :int))
  "Move the dragged image to X, Y from its window's corner."
  (if *w-image-drag*
      (progn (setf (fifth *w-image-drag*) x (sixth *w-image-drag*) y) (w-image-drag-show) 1)
      0))

(define-win32 w-image-list-drag-show ("comctl32.dll" "ImageList_DragShowNolock") ((show :int))
  "Show (SHOW true) or hide the dragged image."
  (if *w-image-drag*
      (progn (setf (seventh *w-image-drag*) (/= show 0)) (w-image-drag-show) 1)
      0))

(define-win32 w-image-list-drag-leave ("comctl32.dll" "ImageList_DragLeave") (window)
  "Take the dragged image away from WINDOW."
  (declare (ignore window))
  (when *w-image-drag* (setf (seventh *w-image-drag*) nil))
  (w-image-drag-show)
  1)

(define-win32 w-image-list-end-drag ("comctl32.dll" "ImageList_EndDrag") ()
  "End the drag: the image goes."
  (setq *w-image-drag* nil)
  (w-image-drag-show)
  0)

(define-win32 w-image-list-get-drag-image ("comctl32.dll" "ImageList_GetDragImage") (point hotspot)
  "Where the dragged image is (POINT) and its hotspot (HOTSPOT); 0, there being no image list of it to give."
  (let ((drag *w-image-drag*))
    (when drag
      (unless (zerop point) (w-put-u32 point (ldb (byte 32 0) (fifth drag))) (w-put-u32 (+ point 4) (ldb (byte 32 0) (sixth drag))))
      (unless (zerop hotspot) (w-put-u32 hotspot (second drag)) (w-put-u32 (+ hotspot 4) (third drag))))
    0))

(defun w-mouse-set-cursor (hwnd message)
  "Before the mouse MESSAGE goes to HWND (a window or a control), WM_SETCURSOR to it, a control's to its host: a
dialog's Lisp procedure is answered by DefWindowProc's way."
  (let* ((control (w-control-of hwnd))
         (window (if control (w-dialog/window (w-control/dialog control)) (lookup-w-window hwnd)))
         (lparam (logior 1 (ash message 16))))
    (when window
      (if (functionp (w-window/procedure window))
          (w-default-set-cursor window hwnd lparam)
          (w-send window #x20 hwnd lparam)))))
