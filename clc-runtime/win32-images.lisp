;;; -*- mode: lisp; -*-
;;;; Bitmaps, raster operations, icons and image lists for Win32 programs (D160).  Bitmaps are W-BITMAPs
;;;; (win32-gui.lisp), color or monochrome; BitBlt, PatBlt, StretchBlt and TransparentBlt work any ROP3 out bit by
;;;; bit over the pattern (the destination DC's brush), the source and the destination, stretching by the nearest
;;;; pixel and turning monochrome into color (white the background color, black the text color) and back (the
;;;; source's background color white) as GDI does.  An icon is a W-ICON, colors and opacities: from a program's
;;;; RT_GROUP_ICON and RT_ICON resources or an .ico file (BMP images with their AND masks or 32-bit alpha; PNG
;;;; images are passed over), the system's own IDI_ icons (drawn here), or CreateIconIndirect.  comctl32's image
;;;; lists hold W-ICONs of one size, drawn by ImageList_Draw and by the list, tree and tab views
;;;; (W-IMAGE-LIST-PAINT), selected or blended, with overlay images.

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
         (total (reduce #'+ steps :key #'cdr))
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
  (loop for k below (u16 image (+ at 4))
        collect (let ((e (+ at 6 (* entry-size k))))
                  (list (if (zerop (aref image e)) 256 (aref image e)) (if (zerop (aref image (+ e 1))) 256 (aref image (+ e 1)))
                        (u16 image (+ e 6))
                        (if (= entry-size 14) (u16 image (+ e 12)) (little-endian-u32 image (+ e 12)))
                        (little-endian-u32 image (+ e 8))))))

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
  (if (< name #x10000) name (string-upcase (if wide? (w-wstring name) (w-string name)))))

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
  (let* ((width (reduce #'max rows :key #'length)) (height (length rows))
         (pixels (w-new-octets (* 4 width height))) (alpha (w-new-octets (* width height))))
    (loop for row in rows for y from 0
          do (dotimes (x (length row))
               (let ((c (char row x)) (k (+ (* y width) x)))
                 (when (member c '(#\X #\.))
                   (%octets-fill32 pixels (* 4 k) 1 (if (char= c #\X) (w-color 0 0 0) (w-color 255 255 255)))
                   (%octet-set alpha k 255)))))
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
             (entries (loop for k below (u16 image (+ rva 4))
                            collect (let ((e (+ rva 6 (* 14 k)))) (list (u16 image e) (u16 image (+ e 6)) (u16 image (+ e 12)))))))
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
             (u32s (at size) (coerce (loop for k below (floor size 4) collect (little-endian-u32 octets (+ at (* 4 k)))) 'vector)))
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
                 (coerce (loop for k below steps
                               collect (cons (min (1- (length frames)) (if (and sequence (< k (length sequence))) (aref sequence k) (mod k (length frames))))
                                             (max 1 (if (and rates (< k (length rates))) (aref rates k) (if (plusp rate) rate 10)))))
                         'vector))))))))))

(defun w-file-cursor (octets width)
  "The cursor of the .cur file OCTETS nearest WIDTH pixels wide, or NIL; a .ani file's animated cursor (D162)."
  (if (and (>= (w-octet-count octets) 12) (string= (w-fourcc octets 0) "RIFF"))
      (w-ani-cursor octets width)
      (w-still-cursor octets width)))

(defun w-still-cursor (octets width)
  "The cursor of the .cur file OCTETS nearest WIDTH pixels wide, or NIL."
  (when (and (> (w-octet-count octets) 6) (= (u16 octets 2) 2))
    (let ((entries (loop for k below (u16 octets 4)
                         collect (let ((e (+ 6 (* 16 k))))
                                   (list (if (zerop (aref octets e)) 256 (aref octets e)) (u16 octets (+ e 4)) (u16 octets (+ e 6))
                                         (little-endian-u32 octets (+ e 12)) (little-endian-u32 octets (+ e 8)))))))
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
  (let ((at (w-gui/point (current-w-gui))))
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
    (w-put-u32 (+ info 16) (ldb (byte 32 0) (car (w-gui/point gui))))
    (w-put-u32 (+ info 20) (ldb (byte 32 0) (cdr (w-gui/point gui))))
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

(defun w-class-value (hwnd index)
  "The value at INDEX of the class of the window or control HWND: GCLP_HCURSOR (-12), GCLP_HBRBACKGROUND (-10),
GCLP_WNDPROC (-24), GCLP_HMODULE (-16), GCW_ATOM (-32), GCLP_MENUNAME (-8; a resource number only); a control's
class gives the arrow (an EDIT the I-beam) and the built-in procedure; else 0."
  (let ((window (lookup-w-window hwnd)) (control (w-control-of hwnd)))
    (cond ((and window (w-class? (w-window/class window)))
           (let ((class (w-window/class window)))
             (case index
               (-12 (w-class/cursor class))
               (-10 (or (w-class/brush class) 0))
               (-24 (let ((procedure (w-class/procedure class))) (if (integerp procedure) procedure (w-class-procedure-address))))
               (-16 (or (w-class/instance class) 0))
               (-32 (w-class/atom class))
               (-8 (let ((menu (w-class/menu class))) (if (integerp menu) menu 0)))
               (t 0))))
          (control
           (case index
             (-12 (w-stock-cursor-handle (if (eq (w-control/kind control) :edit) 32513 32512)))
             (-24 (w-class-procedure-address))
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

(define-win32 w-get-class-long-ptr ("user32.dll" "GetClassLongPtrW" "GetClassLongPtrA") (hwnd (index :int))
  "A value of a window's class (W-CLASS-VALUE)."
  (ldb (byte 64 0) (w-class-value hwnd index)))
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

;;; ---- bitmaps

(defun w-black-bitmap (width height &optional (bits 32))
  "A new WIDTH by HEIGHT bitmap, black."
  (make-w-bitmap width height (make-array (* 4 width height) :element-type '(unsigned-byte 8) :initial-element 0) bits))

(define-win32 w-create-compatible-bitmap ("gdi32.dll" "CreateCompatibleBitmap") (dc (width :int) (height :int))
  "A WIDTH by HEIGHT color bitmap, black (monochrome for a memory DC holding the default bitmap, as GDI does)."
  (let ((target (w-dc-of dc)))
    (if (or (null target) (< width 0) (< height 0))
        0
        (w-new-handle (w-black-bitmap (max 1 width) (max 1 height)
                                      (if (and (null (w-dc/window target)) (eql (w-dc/bitmap target) +w-default-bitmap+)) 1 32))))))

(define-win32 w-create-bitmap ("gdi32.dll" "CreateBitmap") ((width :int) (height :int) nil (bits :uint) data)
  "A WIDTH by HEIGHT bitmap of BITS a pixel (1: monochrome, rows of whole 16-bit words, a set bit white; 32: BGRX;
others black), from DATA when it is not 0."
  (let* ((width (max 1 width)) (height (max 1 height)) (bitmap (w-black-bitmap width height (if (= bits 1) 1 32)))
         (pixels (w-octet-vector (w-bitmap/pixels bitmap))))
    (unless (zerop data)
      (case bits
        (1 (let* ((stride (* 2 (ceiling width 16))) (b (w-read data (* stride height))))
             (dotimes (y height)
               (dotimes (x width)
                 (when (logbitp (- 7 (mod x 8)) (aref b (+ (* y stride) (floor x 8))))
                   (%octets-fill32 pixels (* 4 (+ (* y width) x)) 1 (w-color 255 255 255)))))))
        (32 (let ((b (w-read data (* 4 width height))))
              (dotimes (k (* width height))
                (%octets-fill32 pixels (* 4 k) 1 (w-color (aref b (+ (* 4 k) 2)) (aref b (+ (* 4 k) 1)) (aref b (* 4 k)))))))))
    (w-new-handle bitmap)))

(define-win32-both w-get-object ("gdi32.dll" ("GetObjectA") ("GetObjectW")) (object (size :int) buffer)
  "Describe the GDI OBJECT into BUFFER of SIZE bytes: a bitmap's BITMAP, a pen's LOGPEN, a brush's LOGBRUSH, a
font's LOGFONT; the bytes written, or the bytes needed when BUFFER is 0."
  (let* ((thing (w-object object)) (kind (w-gdi-kind object))
         (needed (case kind (:bitmap 32) (:pen 16) (:brush 12) (:font (if wide? 92 60)) (t 0))))
    (cond ((zerop needed) 0)
          ((zerop buffer) needed)
          ((< size needed) 0)
          (t
           (w-write buffer (make-array needed :element-type '(unsigned-byte 8) :initial-element 0))
           (case kind
             (:bitmap (let* ((bitmap (if (w-bitmap? thing) thing (w-black-bitmap 1 1 1))) (bits (w-bitmap/bits bitmap)))
                        (w-put-u32 (+ buffer 4) (w-bitmap/width bitmap))
                        (w-put-u32 (+ buffer 8) (w-bitmap/height bitmap))
                        (w-put-u32 (+ buffer 12) (* 2 (ceiling (* bits (w-bitmap/width bitmap)) 16)))
                        (w-put-u16 (+ buffer 16) 1)
                        (w-put-u16 (+ buffer 18) bits)))
             (:pen (let ((stroke (if (w-pen? thing) thing (make-w-pen (if (eql (w-stock-index object) 8) 5 0) 1
                                                                      (if (eql (w-stock-index object) 6) #xFFFFFF 0)))))
                     (w-put-u32 buffer (ldb (byte 32 0) (w-pen/style stroke)))
                     (w-put-u32 (+ buffer 4) (w-pen/width stroke))
                     (w-put-u32 (+ buffer 12) (w-pen/color stroke))))
             (:brush (if (eql (w-stock-index object) 5)
                         (w-put-u32 buffer 1)                               ; BS_NULL
                         (w-put-u32 (+ buffer 4) (w-pixel-colorref (w-brush-color object)))))
             (:font (w-put-logfont buffer (if (w-font? thing) thing *w-system-font*) wide?)))
           needed))))

;;; ---- raster operations

(defun w-rop-value (rop3 p s d)
  "The ROP3 code ROP3 worked out bit by bit over the 24-bit pattern P, source S and destination D."
  (let ((result 0))
    (dotimes (i 8 (ldb (byte 24 0) result))
      (when (logbitp i rop3)
        (setq result (logior result (logand (if (logbitp 2 i) p (lognot p)) (if (logbitp 1 i) s (lognot s))
                                            (if (logbitp 0 i) d (lognot d)))))))))

(defun w-rop-uses-source? (rop3)
  "Whether the ROP3 code ROP3 depends on the source."
  (/= (logand rop3 #x33) (ash (logand rop3 #xCC) -2)))

(defun w-dc-mono? (dc)
  "Whether DC draws on a monochrome bitmap."
  (and (null (w-dc/window dc))
       (let ((bitmap (w-object (w-dc/bitmap dc)))) (or (null bitmap) (and (w-bitmap? bitmap) (= (w-bitmap/bits bitmap) 1))))))

(defun w-pixel-at (data k)
  "The 24-bit pixel at pixel index K of DATA."
  (logior (%octet-ref data (* 4 k)) (ash (%octet-ref data (+ (* 4 k) 1)) 8) (ash (%octet-ref data (+ (* 4 k) 2)) 16)))

(defun w-raster (destination dx dy dw dh source sx sy sw sh rop &optional transparent)
  "Do the raster operation ROP (its ROP3 in bits 16-23) from the SW by SH rectangle at SX, SY of the DC SOURCE (NIL
when ROP does not use it) onto the DW by DH rectangle at DX, DY of DESTINATION, stretched by the nearest pixel;
source pixels of the pixel TRANSPARENT are left out."
  (let* ((rop3 (ldb (byte 8 16) rop)) (source (and (w-rop-uses-source? rop3) source))
         (pattern (or (w-dc-brush-pixel destination) 0))
         (white (w-color 255 255 255)))
    (if (and source (= rop3 #xCC) (= dw sw) (= dh sh) (null transparent) (eq (w-dc-mono? source) (w-dc-mono? destination)))
        (w-blit destination dx dy dw dh source sx sy)
        (multiple-value-bind (sp swidth sheight sox soy sclip) (if source (w-dc-surface source) (values nil 0 0 0 0 nil))
          (declare (ignore sheight))
          (let* ((sdata (and sp (w-octet-vector sp)))
                 (from-mono? (and source (w-dc-mono? source) (not (w-dc-mono? destination))))
                 (to-mono? (and source (w-dc-mono? destination) (not (w-dc-mono? source))))
                 (source-paper (and source (w-colorref-pixel (w-dc/background-color source))))
                 (ink (w-colorref-pixel (w-dc/text-color destination)))
                 (paper (w-colorref-pixel (w-dc/background-color destination)))
                 (aw (abs dw)) (ah (abs dh)))
            (w-call-with-surface
             destination
             (lambda (data stride ox oy pieces mark)
               (dolist (piece pieces)
                 (destructuring-bind (x1 y1 x2 y2) piece
                   (let ((left (max x1 (+ ox dx))) (top (max y1 (+ oy dy)))
                         (right (min x2 (+ ox dx aw))) (bottom (min y2 (+ oy dy ah))))
                     (when (and (< left right) (< top bottom))
                       (do ((py top (1+ py))) ((>= py bottom))
                         (do ((px left (1+ px))) ((>= px right))
                           (let* ((k (+ (* py stride) px))
                                  (s (when source
                                       (let ((u (+ sox sx (floor (* (- px ox dx) (abs sw)) aw)))
                                             (v (+ soy sy (floor (* (- py oy dy) (abs sh)) ah))))
                                         (and (<= (first sclip) u) (< u (third sclip)) (<= (second sclip) v) (< v (fourth sclip))
                                              (w-pixel-at sdata (+ (* v swidth) u)))))))
                             (when (and (or s (null source)) (not (and transparent s (= s transparent))))
                               (let ((s (cond ((null s) 0)
                                              (from-mono? (if (= s (logand white #xFFFFFF)) paper ink))
                                              (to-mono? (if (= s (logand source-paper #xFFFFFF)) white 0))
                                              (t s))))
                                 (%octets-fill32 data (* 4 k) 1
                                                 (logior (logand (%octet-ref data (+ (* 4 k) 3)) 0)
                                                         (w-rop-value rop3 pattern s (w-pixel-at data k)))))))))
                       (funcall mark left top right bottom))))))))))
    1))

(define-win32 w-bit-blt-call ("gdi32.dll" "BitBlt")
    (dc (x :int) (y :int) (width :int) (height :int) source (sx :int) (sy :int) (rop :uint))
  "Do the raster operation ROP from SOURCE's pixels at SX, SY to DC's WIDTH by HEIGHT at X, Y."
  (let ((destination (w-dc-of dc)) (from (w-dc-of source)))
    (cond ((null destination) 0)
          ((and (null from) (w-rop-uses-source? (ldb (byte 8 16) rop))) 0)
          (t (w-raster destination x y width height from sx sy width height rop)))))

(define-win32 w-pat-blt ("gdi32.dll" "PatBlt") (dc (x :int) (y :int) (width :int) (height :int) (rop :uint))
  "Do the raster operation ROP (no source: PATCOPY, PATINVERT, DSTINVERT, BLACKNESS, WHITENESS) on DC's WIDTH by
HEIGHT at X, Y."
  (let ((destination (w-dc-of dc)))
    (if destination (w-raster destination x y width height nil 0 0 0 0 rop) 0)))

(define-win32 w-stretch-blt ("gdi32.dll" "StretchBlt")
    (dc (x :int) (y :int) (width :int) (height :int) source (sx :int) (sy :int) (swidth :int) (sheight :int) (rop :uint))
  "Do the raster operation ROP from SOURCE's SWIDTH by SHEIGHT at SX, SY to DC's WIDTH by HEIGHT at X, Y, by the
nearest pixel."
  (let ((destination (w-dc-of dc)) (from (w-dc-of source)))
    (if (and destination (or from (not (w-rop-uses-source? (ldb (byte 8 16) rop)))))
        (w-raster destination x y width height from sx sy swidth sheight rop)
        0)))

(define-win32 w-transparent-blt ("msimg32.dll" "TransparentBlt" "GdiTransparentBlt")
    (dc (x :int) (y :int) (width :int) (height :int) source (sx :int) (sy :int) (swidth :int) (sheight :int) (color :uint))
  "Copy SOURCE's SWIDTH by SHEIGHT at SX, SY to DC's WIDTH by HEIGHT at X, Y, stretched, leaving out the pixels of
the COLORREF COLOR."
  (let ((destination (w-dc-of dc)) (from (w-dc-of source)))
    (if (and destination from)
        (w-raster destination x y width height from sx sy swidth sheight #xCC0020 (logand (w-colorref-pixel color) #xFFFFFF))
        0)))

;;; ---- image lists

(defstruct (w-image-list (:conc-name w-image-list/) (:predicate w-image-list?)
                         (:constructor make-w-image-list (width height flags)) (:copier nil))
  "comctl32's image list: images WIDTH by HEIGHT (W-ICONs), its ILC_ FLAGS, the background color (#xFFFFFFFF:
CLR_NONE) and the images of the overlays 1 to 15."
  width height (flags 0 :read-only t)
  (images (make-array 0 :adjustable t :fill-pointer t) :read-only t)
  (background #xFFFFFFFF)
  (overlays (make-array 16 :initial-element nil) :read-only t))

(defun w-image-list-of (handle)
  "The W-IMAGE-LIST of HANDLE, or NIL."
  (let ((list (and (/= handle 0) (w-object handle)))) (and (w-image-list? list) list)))

(defun w-bitmap-images (list bitmap mask-of)
  "The images of LIST in BITMAP, side by side, each pixel's opacity MASK-OF's (a function of the pixel index in
BITMAP and the pixel)."
  (let* ((width (w-image-list/width list)) (height (w-image-list/height list))
         (count (floor (w-bitmap/width bitmap) (max 1 width)))
         (data (w-octet-vector (w-bitmap/pixels bitmap))) (stride (w-bitmap/width bitmap)))
    (loop for n below count
          collect (let ((pixels (w-new-octets (* 4 width height))) (alpha (w-new-octets (* width height))))
                    (dotimes (y (min height (w-bitmap/height bitmap)))
                      (dotimes (x width)
                        (let ((s (+ (* y stride) (* n width) x)) (d (+ (* y width) x)))
                          (dotimes (b 4) (%octet-set pixels (+ (* 4 d) b) (%octet-ref data (+ (* 4 s) b))))
                          (%octet-set alpha d (funcall mask-of s (w-pixel-at data s))))))
                    (make-w-icon width height pixels alpha)))))

(defun w-mask-of (mask)
  "A function giving a pixel's opacity from the mask bitmap MASK (black opaque), or always opaque when it is NIL."
  (if (w-bitmap? mask)
      (let ((data (w-octet-vector (w-bitmap/pixels mask))) (stride (w-bitmap/width mask)))
        (lambda (s pixel)
          (declare (ignore pixel))
          (let ((k (+ (* (floor s stride) stride) (mod s stride))))
            (if (and (< (* 4 k) (w-octet-count data)) (/= (%octet-ref data (* 4 k)) 0)) 0 255))))
      (lambda (s pixel) (declare (ignore s pixel)) 255)))

(defun w-image-list-add (list images)
  "Add IMAGES to LIST; the index of the first, or -1 when there are none."
  (let ((first (length (w-image-list/images list))))
    (dolist (image images) (vector-push-extend image (w-image-list/images list)))
    (if images first -1)))

(define-win32 w-image-list-create ("comctl32.dll" "ImageList_Create") ((width :int) (height :int) (flags :uint) nil nil)
  "A new, empty image list of WIDTH by HEIGHT images."
  (if (or (<= width 0) (<= height 0)) 0 (w-new-handle (make-w-image-list width height flags))))

(define-win32 w-image-list-destroy ("comctl32.dll" "ImageList_Destroy") (handle)
  "Free the image list HANDLE."
  (if (w-image-list-of handle) (progn (remhash handle (w-gui/handles (current-w-gui))) 1) 0))

(define-win32 w-image-list-add-call ("comctl32.dll" "ImageList_Add") (handle image mask)
  "Add the images of the bitmap IMAGE, opaque where the bitmap MASK (when not 0) is black; the first's index."
  (let ((list (w-image-list-of handle)) (bitmap (w-object image)))
    (if (and list (w-bitmap? bitmap)) (w-image-list-add list (w-bitmap-images list bitmap (w-mask-of (w-object mask)))) -1)))

(define-win32 w-image-list-add-masked ("comctl32.dll" "ImageList_AddMasked") (handle image (color :uint))
  "Add the images of the bitmap IMAGE, its pixels of the COLORREF COLOR transparent; the first's index."
  (let ((list (w-image-list-of handle)) (bitmap (w-object image)) (key (logand (w-colorref-pixel color) #xFFFFFF)))
    (if (and list (w-bitmap? bitmap))
        (w-image-list-add list (w-bitmap-images list bitmap (lambda (s pixel) (declare (ignore s)) (if (= pixel key) 0 255))))
        -1)))

(define-win32 w-image-list-replace-icon ("comctl32.dll" "ImageList_ReplaceIcon") (handle (k :int) icon)
  "Put the icon ICON, sized to the list's images, at K (-1: add it); its index."
  (let ((list (w-image-list-of handle)) (object (w-object icon)))
    (if (and list (w-icon? object) (< k (length (w-image-list/images list))))
        (let ((image (w-icon-sized object (w-image-list/width list) (w-image-list/height list))))
          (if (< k 0) (w-image-list-add list (list image)) (progn (setf (aref (w-image-list/images list) k) image) k)))
        -1)))

(define-win32 w-image-list-replace ("comctl32.dll" "ImageList_Replace") (handle (k :int) image mask)
  "Replace the image K by the bitmap IMAGE's first, opaque where MASK is black."
  (let ((list (w-image-list-of handle)) (bitmap (w-object image)))
    (if (and list (w-bitmap? bitmap) (< -1 k (length (w-image-list/images list))))
        (let ((images (w-bitmap-images list bitmap (w-mask-of (w-object mask)))))
          (when images (setf (aref (w-image-list/images list) k) (first images)))
          1)
        0)))

(define-win32 w-image-list-remove ("comctl32.dll" "ImageList_Remove") (handle (k :int))
  "Take the image K out of the list (-1: every image)."
  (let ((list (w-image-list-of handle)))
    (cond ((null list) 0)
          ((< k 0) (setf (fill-pointer (w-image-list/images list)) 0) 1)
          ((< k (length (w-image-list/images list))) (w-vector-delete (w-image-list/images list) k) 1)
          (t 0))))

(define-win32 w-image-list-count ("comctl32.dll" "ImageList_GetImageCount") (handle)
  "The number of images in the list."
  (let ((list (w-image-list-of handle))) (if list (length (w-image-list/images list)) 0)))

(define-win32 w-image-list-set-count ("comctl32.dll" "ImageList_SetImageCount") (handle (count :uint))
  "Make the list COUNT images long, new ones empty."
  (let ((list (w-image-list-of handle)))
    (if (null list)
        0
        (let ((images (w-image-list/images list)))
          (loop while (> (length images) count) do (decf (fill-pointer images)))
          (loop while (< (length images) count)
                do (vector-push-extend (make-w-icon (w-image-list/width list) (w-image-list/height list)
                                                    (w-new-octets (* 4 (w-image-list/width list) (w-image-list/height list)))
                                                    (w-new-octets (* (w-image-list/width list) (w-image-list/height list))))
                                       images))
          1))))

(define-win32 w-image-list-get-icon-size ("comctl32.dll" "ImageList_GetIconSize") (handle width height)
  "Write the list's image size into the integers at WIDTH and HEIGHT."
  (let ((list (w-image-list-of handle)))
    (if list
        (progn (w-put-u32 width (w-image-list/width list)) (w-put-u32 height (w-image-list/height list)) 1)
        0)))

(define-win32 w-image-list-set-icon-size ("comctl32.dll" "ImageList_SetIconSize") (handle (width :int) (height :int))
  "Make the list's images WIDTH by HEIGHT, which empties it."
  (let ((list (w-image-list-of handle)))
    (if (and list (plusp width) (plusp height))
        (progn (setf (w-image-list/width list) width (w-image-list/height list) height
                     (fill-pointer (w-image-list/images list)) 0)
               1)
        0)))

(define-win32 w-image-list-set-bk-color ("comctl32.dll" "ImageList_SetBkColor") (handle (color :uint))
  "Set the color drawn under the list's images (CLR_NONE #xFFFFFFFF: none); the one before."
  (let ((list (w-image-list-of handle)))
    (if list (prog1 (w-image-list/background list) (setf (w-image-list/background list) color)) #xFFFFFFFF)))

(define-win32 w-image-list-get-bk-color ("comctl32.dll" "ImageList_GetBkColor") (handle)
  "The color drawn under the list's images."
  (let ((list (w-image-list-of handle))) (if list (w-image-list/background list) #xFFFFFFFF)))

(define-win32 w-image-list-set-overlay ("comctl32.dll" "ImageList_SetOverlayImage") (handle (k :int) (overlay :int))
  "Make the image K the overlay OVERLAY (1 to 15)."
  (let ((list (w-image-list-of handle)))
    (if (and list (<= 1 overlay 15) (< -1 k (length (w-image-list/images list))))
        (progn (setf (aref (w-image-list/overlays list) overlay) k) 1)
        0)))

(define-win32 w-image-list-get-icon ("comctl32.dll" "ImageList_GetIcon") (handle (k :int) nil)
  "A new icon of the image K."
  (let ((list (w-image-list-of handle)))
    (if (and list (< -1 k (length (w-image-list/images list))))
        (let ((image (aref (w-image-list/images list) k)))
          (w-new-handle (make-w-icon (w-icon/width image) (w-icon/height image) (w-copy-octets (w-icon/pixels image))
                                     (w-copy-octets (w-icon/alpha image)))))
        0)))

(define-win32-both w-image-list-load-image ("comctl32.dll" ("ImageList_LoadImageA") ("ImageList_LoadImageW"))
    (instance name (width :int) nil (mask :uint) (type :uint) nil)
  "A new image list of the bitmap resource NAME of INSTANCE cut into images WIDTH wide, the pixels of the COLORREF
MASK transparent (CLR_NONE: none); only bitmaps (TYPE 0)."
  (let* ((module (w-instance-module instance))
         (bitmap (and (= type 0)
                      (multiple-value-bind (rva size) (w-resource module 2 (w-icon-name name wide?))
                        (declare (ignore size))
                        (and rva (w-decode-dib (w-module/image module) rva))))))
    (if (null bitmap)
        0
        (let ((list (make-w-image-list width (w-bitmap/height bitmap) 1)) (key (logand (w-colorref-pixel mask) #xFFFFFF)))
          (w-image-list-add list (w-bitmap-images list bitmap (lambda (s pixel) (declare (ignore s))
                                                                 (if (and (/= mask #xFFFFFFFF) (= pixel key)) 0 255))))
          (w-new-handle list)))))

(defun w-image-blended (image color part)
  "IMAGE's pixels mixed with the pixel COLOR, PART of it (0 to 1): an octet vector."
  (let* ((pixels (w-octet-vector (w-icon/pixels image))) (out (w-new-octets (w-octet-count pixels))))
    (dotimes (k (w-octet-count pixels) out)
      (%octet-set out k (if (= (mod k 4) 3)
                            (%octet-ref pixels k)
                            (round (+ (* (- 1 part) (%octet-ref pixels k)) (* part (ldb (byte 8 (* 8 (mod k 4))) color)))))))))

(defun w-image-layers (list k style)
  "What drawing the image K of LIST in STYLE puts down, in order: (pixels alpha color) each, the pixels or (NIL)
the solid color through the opacities."
  (let ((images (w-image-list/images list)))
    (when (< -1 k (length images))
      (let* ((image (aref images k)) (alpha (w-octet-vector (w-icon/alpha image)))
             (overlay (ldb (byte 4 8) style))
             (overlay-image (and (plusp overlay) (aref (w-image-list/overlays list) overlay)))
             (highlight (w-colorref-pixel (w-system-colorref 13))))
        (append
         (cond ((logtest style #x10) (list (list nil alpha (w-color 0 0 0))))                       ; ILD_MASK
               ((logtest style 4) (list (list (w-image-blended image highlight 1/2) alpha 0)))       ; ILD_SELECTED, BLEND50
               ((logtest style 2) (list (list (w-image-blended image highlight 1/4) alpha 0)))       ; ILD_BLEND25
               (t (list (list (w-octet-vector (w-icon/pixels image)) alpha 0))))
         (and overlay-image (< overlay-image (length images))
              (let ((top (aref images overlay-image)))
                (list (list (w-octet-vector (w-icon/pixels top)) (w-octet-vector (w-icon/alpha top)) 0)))))))))

(defun w-image-list-paint (canvas handle k x y &key (style 1) (width nil) (height nil))
  "Draw the image K of the image list HANDLE on CANVAS (within *CANVAS-CLIP*) at X, Y in STYLE (ILD_ flags); a
list's background color under it unless ILD_TRANSPARENT (1)."
  (let ((list (w-image-list-of handle)))
    (when list
      (let ((w (or width (w-image-list/width list))) (h (or height (w-image-list/height list))))
        (unless (or (logtest style 1) (= (w-image-list/background list) #xFFFFFFFF))
          (fill-rectangle canvas x y w h (w-colorref-pixel (w-image-list/background list))))
        (dolist (layer (w-image-layers list k style))
          (destructuring-bind (pixels alpha color) layer
            (blend-image canvas x y (w-image-list/width list) (w-image-list/height list) pixels alpha color)))))))

(defun w-image-list-draw-on (dc handle k x y style)
  "Draw the image K of the image list HANDLE on the W-DC DC at X, Y in STYLE; whether it was drawn."
  (let ((list (w-image-list-of handle)))
    (when (and list (< -1 k (length (w-image-list/images list))))
      (let ((w (w-image-list/width list)) (h (w-image-list/height list)))
        (unless (or (logtest style 1) (= (w-image-list/background list) #xFFFFFFFF))
          (w-surface-fill dc (list x y (+ x w) (+ y h)) (w-colorref-pixel (w-image-list/background list))))
        (dolist (layer (w-image-layers list k style) t)
          (destructuring-bind (pixels alpha color) layer
            (w-dc-blend dc x y w h pixels alpha color)))))))

(define-win32 w-image-list-draw ("comctl32.dll" "ImageList_Draw") (handle (k :int) dc (x :int) (y :int) (style :uint))
  "Draw the image K of the list on DC at X, Y in STYLE (ILD_TRANSPARENT 1, ILD_BLEND25 2, ILD_SELECTED 4, ILD_MASK
#x10, an overlay in bits 8-11)."
  (let ((target (w-dc-of dc)))
    (if (and target (w-image-list-draw-on target handle k x y style)) 1 0)))

(define-win32 w-image-list-draw-ex ("comctl32.dll" "ImageList_DrawEx")
    (handle (k :int) dc (x :int) (y :int) nil nil (background :uint) nil (style :uint))
  "Draw the image K of the list on DC at X, Y in STYLE over BACKGROUND (CLR_NONE: nothing, CLR_DEFAULT: the
list's)."
  (let ((target (w-dc-of dc)) (list (w-image-list-of handle)))
    (if (and target list)
        (let ((saved (w-image-list/background list)))
          (unless (= background #xFF000000) (setf (w-image-list/background list) background))
          (unwind-protect (if (w-image-list-draw-on target handle k x y style) 1 0)
            (setf (w-image-list/background list) saved)))
        0)))

;;; ---- OLE drag and drop (D162: ole32's DoDragDrop, RegisterDragDrop)

(define-win32 w-ole-initialize ("ole32.dll" "OleInitialize" "CoInitialize") (nil)
  "Ready COM and OLE on this thread: S_OK, there being nothing to ready." 0)
(define-win32 w-co-initialize-ex ("ole32.dll" "CoInitializeEx") (nil nil)
  "Ready COM on this thread: S_OK." 0)
(define-win32 w-ole-uninitialize ("ole32.dll" "OleUninitialize" "CoUninitialize") ()
  "The end of OLE or COM on this thread: nothing to do." 0)

(defun w-call-words (address words)
  "From the program's Lisp thread: call the program's function at ADDRESS with the argument WORDS, any after the
fourth on the stack (Microsoft's convention); its result."
  (destructuring-bind (&optional (a 0) (b 0) (c 0) (d 0) &rest more) words
    (if (endp more)
        (%w-call-back address a b c d)
        ;; CALLBACK-ENTRY takes #x28 for the shadow space: the fifth argument is at its end (as win32-library.lisp)
        (let ((rsp (- (first (first *w-invokes*)) (* 16 (1+ (ceiling (length more) 2))))))
          (let next ((rest more) (at (- rsp 8)))
            (unless (endp rest)
              (w-put-u64 at (ldb (byte 64 0) (first rest)))
              (next (rest rest) (+ at 8))))
          (%w-call-back address a b c d nil rsp)))))

(defun w-com-call (object slot &rest arguments)
  "Call method SLOT of the program's COM OBJECT (its vtable's SLOTth entry) with ARGUMENTS; the HRESULT, 32 bits."
  (ldb (byte 32 0) (w-call-words (w-u64 (+ (w-u64 object) (* 8 slot))) (cons object arguments))))

(defvar *w-drop-targets* '()
  "The windows RegisterDragDrop registered, (handle . IDropTarget) each, for every program (window handles being
the system's).")

(defun w-drop-target-at (x y)
  "The window under the screen point X, Y that takes drops, or one of its ancestors that does: (handle . target),
or NIL."
  (let next ((window (w-window-at x y)))
    (cond ((null window) nil)
          ((assoc (w-window/handle window) *w-drop-targets*))
          (t (next (w-window/parent window))))))

(define-win32 w-register-drag-drop ("ole32.dll" :callback "RegisterDragDrop") (hwnd target)
  "Make the IDropTarget TARGET the window HWND's (AddRef'd): S_OK, DRAGDROP_E_ALREADYREGISTERED, or
DRAGDROP_E_INVALIDHWND."
  (cond ((null (lookup-w-window hwnd)) #x80040102)
        ((assoc hwnd *w-drop-targets*) #x80040101)
        ((zerop target) #x80070057)                                             ; E_INVALIDARG
        (t (w-com-call target 1)                                                ; AddRef
           ;; those of windows gone are forgotten
           (setf *w-drop-targets* (cons (cons hwnd target)
                                        (remove-if-not (lambda (entry) (lookup-w-window (car entry))) *w-drop-targets*)))
           0)))

(define-win32 w-revoke-drag-drop ("ole32.dll" :callback "RevokeDragDrop") (hwnd)
  "Take back the window HWND's drop target (Release'd): S_OK, or DRAGDROP_E_NOTREGISTERED."
  (let ((entry (assoc hwnd *w-drop-targets*)))
    (if (null entry)
        #x80040100
        (progn (setf *w-drop-targets* (remove entry *w-drop-targets*))
               (w-com-call (cdr entry) 2)                                       ; Release
               0))))

(defun w-drag-key-state (gui buttons)
  "The MK_ bits of a drag's key state: the mouse BUTTONS, Shift (MK_SHIFT 4) and Ctrl (MK_CONTROL 8) from GUI's keys."
  (logior (logand buttons #x13) (if (member 16 (w-gui/keys gui)) 4 0) (if (member 17 (w-gui/keys gui)) 8 0)))

(defun w-drag-paint (gui)
  "Paint GUI's windows that wait for it, as a modal loop does."
  (dolist (window (reverse *w-windows*))
    (when (and (eq (w-window/gui window) gui) (w-window/invalid window) (w-shown? window))
      (w-send window #xF 0 0)
      (setf (w-window/invalid window) nil (w-window/erase window) nil))))

(defun w-drop-target-here (target slot data keys pointl effect)
  "Call method SLOT of the current program's IDropTarget TARGET: DragEnter (3) or Drop (6) with the IDataObject
DATA, DragOver (4), DragLeave (5); KEYS, the POINTL and the EFFECT offered.  (hresult . effect)."
  (let ((cell (w-allocate 8 t)))
    (unwind-protect
         (progn (w-put-u32 cell effect)
                (let ((result (case slot
                                ((3 6) (w-com-call target slot data keys pointl cell))
                                (4 (w-com-call target 4 keys pointl cell))
                                (t (w-com-call target 5)))))
                  (cons result (w-u32 cell))))
      (w-free cell))))

(defun w-drop-target-call (target slot data keys pointl effect)
  "Call method SLOT of the drop target TARGET, (window . IDropTarget), for the drag of the current program's
IDataObject DATA (W-DROP-TARGET-HERE): in the program its window is, on that program's Lisp thread (D164), DATA
there a proxy (W-PROXY-FOR), let go after DragLeave and Drop.  (hresult . effect); E_FAIL when that program ended."
  (let* ((window (lookup-w-window (car target))) (gui (and window (w-window/gui window))) (source (current-w-gui)))
    (if (or (null gui) (eq gui source))
        (w-drop-target-here (cdr target) slot data keys pointl effect)
        (let ((answer (w-ask gui (lambda ()
                                   (let ((proxy (w-proxy-for source data)))
                                     (prog1 (w-drop-target-here (cdr target) slot (w-com/address proxy) keys pointl effect)
                                       (when (member slot '(5 6)) (w-proxy-let-go source data))))))))
          (if (consp answer) answer (cons #x80004005 0))))))

(define-win32 w-do-drag-drop ("ole32.dll" :callback "DoDragDrop") (data source (allowed :uint) effect-address)
  "OLE's drag and drop: until the IDropSource SOURCE says to drop or to cancel (QueryContinueDrag, asked at each
mouse move, button and key), the IDropTarget of the window under the mouse hears of the IDataObject DATA (DragEnter,
DragOver, DragLeave and, at the drop, Drop), its effect limited to ALLOWED; SOURCE gives the feedback
(GiveFeedback; DRAGDROP_S_USEDEFAULTCURSORS: the arrow, or IDC_NO where nothing takes it).  The effect at
EFFECT-ADDRESS; DRAGDROP_S_DROP or DRAGDROP_S_CANCEL.  The target may be another program's (D164,
W-DROP-TARGET-CALL), which may ask for DATA's formats meanwhile."
  (let* ((gui (current-w-gui)) (process *w-process*)
         (point (w-gui/point gui)) (buttons (w-gui/buttons gui)) (escape? nil)
         (target nil) (effect 0) (old-cursor (w-gui/cursor gui)))
    (flet ((pointl () (logior (ldb (byte 32 0) (car point)) (ash (ldb (byte 32 0) (cdr point)) 32)))
           (keys () (w-drag-key-state gui buttons))
           (ended? () (or (process/exit-code process) (process/signal process)
                          (and (/= *w-block* 0) (/= (%mem-ref32 (+ *w-block* #.(djos-constants:thread-offset :kill))) 0)))))
      (flet ((ask-target (slot)
               ;; DragEnter or DragOver of the target under the point, the effect from the allowed ones
               (destructuring-bind (result . answer) (w-drop-target-call target slot data (keys) (pointl) allowed)
                 (setq effect (if (logbitp 31 result) 0 (logand answer allowed)))))
             (leave ()
               (when target (w-drop-target-call target 5 data 0 0 0) (setq target nil))))
        (setq *w-dragging* gui)                                                    ; D164: the input is this program's
        (unwind-protect
             (let next ()
               (let ((answer (w-com-call source 3 (if escape? 1 0) (keys))))      ; QueryContinueDrag
                 (cond
                   ((or (ended?) (= answer #x40101) (logbitp 31 answer))           ; DRAGDROP_S_CANCEL, or a failure
                    (leave)
                    (w-put-u32 effect-address 0)
                    (if (logbitp 31 answer) answer #x40101))
                   ((= answer #x40100)                                             ; DRAGDROP_S_DROP
                    (cond ((and target (/= effect 0))
                           (destructuring-bind (result . answer) (w-drop-target-call target 6 data (keys) (pointl) effect) ; Drop
                             (setq target nil)
                             (w-put-u32 effect-address (if (logbitp 31 result) 0 (logand answer allowed)))
                             (if (logbitp 31 result) result #x40100)))
                          (t (leave)
                             (w-put-u32 effect-address 0)
                             #x40100)))
                   (t
                    ;; the window under the point hears of the drag
                    (let ((under (w-drop-target-at (car point) (cdr point))))
                      (cond ((and under target (= (car under) (car target))) (ask-target 4))
                            (t (leave)
                               (setq effect 0)
                               (when under (setq target under) (ask-target 3)))))
                    (when (= (w-com-call source 4 effect) #x40102)                 ; GiveFeedback: DRAGDROP_S_USEDEFAULTCURSORS
                      (w-show-gui-cursor gui (w-stock-cursor-handle (if (zerop effect) 32648 32512))))
                    ;; the next mouse move, button or key
                    (let wait ()
                      (w-drag-paint gui)
                      (let ((event (call-with-mutex (w-gui/lock gui)
                                                    (lambda ()
                                                      ;; idle while it waits, as GetMessage is (WIN32-WAIT-IDLE)
                                                      (let ((input (w-gui/input gui)))
                                                        (setf (w-gui/idle gui) (null input))
                                                        (when input (setf (w-gui/input gui) (rest input)) (first input)))))))
                        (cond ((ended?))
                              ((null event)
                               (unless (w-serve-requests gui)                 ; D164: other programs' requests
                                 (w-unlocked (lambda () (sleep 1/100))))
                               (wait))
                              ((eq (first event) :mouse)
                               (destructuring-bind (x y message mouse-buttons) (rest event)
                                 (declare (ignore message))
                                 (setq point (cons x y) buttons mouse-buttons)))
                              ((eq (first event) :key)
                               (destructuring-bind (vk down? &optional alt?) (rest event)
                                 (declare (ignore alt?))
                                 (setf (w-gui/keys gui) (if down? (adjoin vk (w-gui/keys gui)) (remove vk (w-gui/keys gui))))
                                 (when (and down? (= vk 27)) (setq escape? t))))
                              (t (wait)))))
                    (next)))))
          (when (eq *w-dragging* gui) (setq *w-dragging* nil))
          (w-show-gui-cursor gui old-cursor))))))

(defun w-release-medium (medium)
  "Free the STGMEDIUM at MEDIUM as ReleaseStgMedium does: a stream's or storage's Release in any case (TYMED_ISTREAM,
D164; TYMED_ISTORAGE, D165), and then its pUnkForRelease's Release when it has one, else its HGLOBAL (TYMED_HGLOBAL),
its bitmap (TYMED_GDI) or its file, deleted, and its name (TYMED_FILE)."
  (let ((tymed (w-u32 medium)) (handle (w-u64 (+ medium 8))) (owner (w-u64 (+ medium 16))))
    (when (and (member tymed '(4 8)) (/= handle 0)) (w-com-call handle 2))
    (cond ((/= owner 0) (w-com-call owner 2))
          ((zerop handle))
          ((= tymed 1) (remhash handle (win32/global-sizes *w*)) (w-free handle))
          ((= tymed 16) (when (w-bitmap? (w-object handle)) (remhash handle (w-gui/handles (current-w-gui)))))
          ((= tymed 2) (let ((name (w-wstring handle)))
                         (when (w-find-file name) (w-delete name))
                         (w-free handle))))))

(define-win32 w-release-stg-medium ("ole32.dll" :callback "ReleaseStgMedium") (medium)
  "Free the STGMEDIUM at MEDIUM (W-RELEASE-MEDIUM)."
  (w-release-medium medium)
  0)

;;; ---- the clipboard (D163): user32's, shared by every program, and OLE's over it

(defstruct (w-clipboard (:conc-name w-clipboard/) (:constructor make-w-clipboard ()) (:copier nil))
  "The clipboard every Win32 program shares (D163): its FORMATS, (format . data) in the order they were set, DATA
the bytes (kept here, each program having its own address space) or, for CF_BITMAP, the W-BITMAP; the OWNER window
EmptyClipboard named; the PROCESS that has it open and the WINDOW it opened it for, and the HGLOBALs SetClipboardData
was given meanwhile (GIVEN, freed at CloseClipboard); its SEQUENCE number, moved by each change, and whether it
CHANGED since it was opened; the IDataObject OleSetClipboard put on it, (process . address); the windows
AddClipboardFormatListener named; and the copies GetClipboardData made, (process format sequence address) each.
D164: a format set for delayed rendering has the DATA :DELAYED until its owner renders it; the first window of the
clipboard viewer chain (VIEWER, 0 for none); while the owner renders a format for another program (WM_RENDERFORMAT),
RENDERING, (gui . format), which lets the owner put it without having the clipboard open; and the formats OLE got
in a stream (STREAMS), which its IDataObject offers as TYMED_ISTREAM too.  D165: the formats OLE's object offers in
media it is asked for anew each time (LIVE, (format . tymeds), TYMED_FILE's), while it is on the clipboard."
  (formats '()) (owner 0) (process nil) (window 0) (given '()) (sequence 1) (changed nil)
  (data-object nil) (listeners '()) (copies '())
  (viewer 0) (rendering nil) (streams '()) (live '()))

(defvar *w-clipboard* (make-w-clipboard) "The clipboard of every Win32 program (D163).")
(defvar *w-clipboard-lock* (make-mutex :name "win32 clipboard") "Guards *W-CLIPBOARD* and *W-ATOMS*.")
(defvar *w-atoms* '()
  "The names RegisterClipboardFormat and RegisterWindowMessage registered, (id . name) each from #xC000: one table
for both, as Windows' global atoms are (D163).")

(defun call-with-w-clipboard (function)
  "Call FUNCTION holding the clipboard's lock."
  (call-with-mutex *w-clipboard-lock* function))

(defun w-atom (name)
  "The number of the registered NAME (case ignored), registered now when it is new."
  (call-with-w-clipboard
    (lambda ()
      (or (car (find name *w-atoms* :key #'cdr :test #'string-equal))
          (let ((id (+ #xC000 (length *w-atoms*))))
            (push (cons id name) *w-atoms*)
            id)))))

(defun w-clipboard-ended? (process)
  "Whether PROCESS has ended."
  (or (process/exit-code process) (process/signal process)))

(defun w-clipboard-mine? ()
  "Whether the current program has the clipboard open."
  (eq (w-clipboard/process *w-clipboard*) *w-process*))

(defun w-clipboard-free? ()
  "Whether the current program may open the clipboard: no other program that is still running has it open."
  (let ((holder (w-clipboard/process *w-clipboard*)))
    (or (null holder) (eq holder *w-process*) (w-clipboard-ended? holder))))

(defparameter +w-text-formats+ '(13 1 7)
  "CF_UNICODETEXT, CF_TEXT and CF_OEMTEXT: each is made from another when only that one is on the clipboard.")

(defun w-clipboard-text (octets format)
  "The text of the clipboard bytes OCTETS of the text FORMAT, up to its NUL."
  (if (= format 13)
      (let ((out (make-string-output-stream)))
        (do ((k 0 (+ k 2))) ((>= (1+ k) (length octets)))
          (let ((unit (logior (aref octets k) (ash (aref octets (1+ k)) 8))))
            (when (zerop unit) (return))
            (write-char (code-char unit) out)))
        (get-output-stream-string out))
      (map 'string #'code-char (subseq octets 0 (or (position 0 octets) (length octets))))))

(defun w-text-clipboard-octets (text format)
  "TEXT as clipboard bytes of the text FORMAT, with its NUL: UTF-16 for CF_UNICODETEXT, else a byte a character
(? for those past 255)."
  (if (= format 13)
      (w-wide-octets text)
      (let ((octets (make-array (1+ (length text)) :element-type '(unsigned-byte 8) :initial-element 0)))
        (dotimes (k (length text) octets)
          (let ((code (char-code (char text k)))) (setf (aref octets k) (if (< code 256) code 63)))))))

(defun w-clipboard-entries ()
  "The clipboard's formats, (format . data) each, without those set for delayed rendering whose owner window is
gone (D164)."
  (let ((formats (w-clipboard/formats *w-clipboard*)))
    (if (and (rassoc :delayed formats) (not (lookup-w-window (w-clipboard/owner *w-clipboard*))))
        (remove :delayed formats :key #'cdr)
        formats)))

(defun w-clipboard-data (format)
  "What the clipboard has of FORMAT: its bytes (or a CF_BITMAP's W-BITMAP); a text format not there itself made
from another, and CF_LOCALE (US English) beside any text; :DELAYED for one its owner has yet to render (D164); NIL
when there is none."
  (let ((formats (w-clipboard-entries)))
    (or (cdr (assoc format formats))
        (let ((text (find-if (lambda (f) (assoc f formats)) +w-text-formats+)))
          (and text
               (cond ((and (member format +w-text-formats+) (eq (cdr (assoc text formats)) :delayed)) :delayed)
                     ((member format +w-text-formats+)
                      (w-text-clipboard-octets (w-clipboard-text (cdr (assoc text formats)) text) format))
                     ((= format 16) (let ((v (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
                                      (setf (aref v 0) #x09 (aref v 1) #x04)
                                      v))))))))

(defun w-clipboard-formats ()
  "The formats on the clipboard as EnumClipboardFormats gives them: those set, in their order, then those made from
them (CF_LOCALE and the other text formats)."
  (let* ((set (mapcar #'car (w-clipboard-entries)))
         (text? (some (lambda (f) (member f set)) +w-text-formats+)))
    (append set
            (and text? (remove-if (lambda (f) (member f set)) '(16 13 1 7))))))

(defun w-clipboard-changed! ()
  "Count a change of the clipboard: its sequence number moves, and its listeners hear of it when it is closed."
  (incf (w-clipboard/sequence *w-clipboard*))
  (setf (w-clipboard/changed *w-clipboard*) t))

(defun w-clipboard-notify ()
  "Post WM_CLIPBOARDUPDATE to every listening window that is still there, and send WM_DRAWCLIPBOARD to the first
window of the viewer chain, which passes it on (D164; queued for its program, as SendNotifyMessage does)."
  (let ((viewer (lookup-w-window (w-clipboard/viewer *w-clipboard*))))
    (when viewer
      (w-ask (w-window/gui viewer) (lambda () (w-send viewer #x308 0 0)) :wait? nil)))
  (setf (w-clipboard/listeners *w-clipboard*) (remove-if-not #'lookup-w-window (w-clipboard/listeners *w-clipboard*)))
  (dolist (handle (w-clipboard/listeners *w-clipboard*))
    (let* ((window (lookup-w-window handle)) (gui (and window (w-window/gui window))))
      (when gui
        (call-with-mutex (w-gui/lock gui)
          (lambda () (setf (w-gui/posted gui) (append (w-gui/posted gui) (list (list handle #x31D 0 0))))))))))

(defun w-clipboard-copy (format)
  "A copy of the clipboard's FORMAT for the current program: an HGLOBAL in its heap (made again only when the
clipboard changed), or a new handle of a CF_BITMAP's bitmap; 0 when it has none."
  (let ((data (w-clipboard-data format)))
    (cond ((or (null data) (eq data :delayed)) 0)
          ((w-bitmap? data) (w-new-handle data))
          ((not (vectorp data)) 0)                                                  ; D165: a storage OLE took
          (t (let* ((clipboard *w-clipboard*) (sequence (w-clipboard/sequence clipboard))
                    (old (find-if (lambda (c) (and (eq (first c) *w-process*) (= (second c) format))) (w-clipboard/copies clipboard))))
               (if (and old (= (third old) sequence))
                   (fourth old)
                   (let ((address (w-allocate (length data))))
                     (when old
                       (setf (w-clipboard/copies clipboard) (remove old (w-clipboard/copies clipboard)))
                       (remhash (fourth old) (win32/global-sizes *w*))
                       (w-free (fourth old)))
                     (unless (zerop address)
                       (w-write address data)
                       (setf (gethash address (win32/global-sizes *w*)) (length data))
                       (setf (w-clipboard/copies clipboard)
                             (cons (list *w-process* format sequence address)
                                   (remove-if (lambda (c) (w-clipboard-ended? (first c))) (w-clipboard/copies clipboard)))))
                     address)))))))

(defun w-global-octets (handle)
  "The bytes of the HGLOBAL HANDLE of the current program: as many as GlobalAlloc was asked for (else its block's)."
  (let ((size (or (gethash handle (win32/global-sizes *w*)) (gethash handle (win32/blocks *w*)) 0)))
    (w-read handle size)))

(defun w-clipboard-put! (format data)
  "Put DATA (bytes, a W-BITMAP, or :DELAYED) on the clipboard as FORMAT, in place of what it had of it; rendering a
delayed format (D164) is no change of the clipboard."
  (let* ((clipboard *w-clipboard*) (entry (assoc format (w-clipboard/formats clipboard))))
    (setf (w-clipboard/streams clipboard) (remove format (w-clipboard/streams clipboard)))
    (if (and entry (eq (cdr entry) :delayed))
        (setf (cdr entry) data)
        (progn (setf (w-clipboard/formats clipboard)
                     (append (remove format (w-clipboard/formats clipboard) :key #'car) (list (cons format data))))
               (w-clipboard-changed!)))))

;;; delayed rendering (D164)

(defun w-clipboard-delayed-source (format)
  "The format set for delayed rendering that FORMAT comes from (itself, or the text format a text format is made
from), or NIL."
  (let ((formats (w-clipboard-entries)))
    (cond ((eq (cdr (assoc format formats)) :delayed) format)
          ((and (member format +w-text-formats+) (not (assoc format formats)))
           (let ((text (find-if (lambda (f) (assoc f formats)) +w-text-formats+)))
             (and text (eq (cdr (assoc text formats)) :delayed) text))))))

(defun w-clipboard-render (format)
  "When FORMAT, or the text format it is made from, was set for delayed rendering: have the clipboard's owner render
it, WM_RENDERFORMAT sent to its window, in whichever program (it puts the data with SetClipboardData meanwhile, the
clipboard open or not).  Not holding the clipboard's lock; from a Win32 function that calls the program."
  (let* ((source (call-with-w-clipboard (lambda () (w-clipboard-delayed-source format))))
         (window (and source (lookup-w-window (w-clipboard/owner *w-clipboard*)))))
    (when window
      (call-with-w-clipboard (lambda () (setf (w-clipboard/rendering *w-clipboard*) (cons (w-window/gui window) source))))
      (unwind-protect (w-send-across window #x305 source 0)                                 ; WM_RENDERFORMAT
        (call-with-w-clipboard (lambda () (setf (w-clipboard/rendering *w-clipboard*) nil)))))))

(defun w-clipboard-rendering? (format)
  "Whether the current program is rendering FORMAT for another (WM_RENDERFORMAT): it may put it without having the
clipboard open."
  (let ((rendering (w-clipboard/rendering *w-clipboard*)))
    (and rendering (eq (car rendering) (win32/gui *w*)) (= (cdr rendering) format))))

(defun w-clipboard-destroy-notice ()
  "Tell the clipboard's owner window, when it is still there, that its data goes: WM_DESTROYCLIPBOARD, sent to it in
whichever program (D164).  Before emptying the clipboard, not holding its lock."
  (let ((window (lookup-w-window (w-clipboard/owner *w-clipboard*))))
    (when window (w-send-across window #x307 0 0))))

(defun w-clipboard-owner-going (window)
  "Before WINDOW is destroyed: when it owns the clipboard and formats wait for rendering, it renders them all
(WM_RENDERALLFORMATS: it opens the clipboard and puts each); those it leaves go (D164)."
  (when (and (= (w-window/handle window) (w-clipboard/owner *w-clipboard*))
             (call-with-w-clipboard (lambda () (rassoc :delayed (w-clipboard/formats *w-clipboard*)))))
    (w-send window #x306 0 0)
    (call-with-w-clipboard
      (lambda ()
        (setf (w-clipboard/formats *w-clipboard*) (remove :delayed (w-clipboard/formats *w-clipboard*) :key #'cdr))))))

(defun w-process-gui (process)
  "The GUI state of the Win32 PROCESS, or NIL (D165)."
  (let ((w (and process (process/win32 process)))) (and w (win32/gui w))))

(defun w-clipboard-release-object ()
  "Let go of the IDataObject OleSetClipboard put on the clipboard (Release: now when it is the current program's,
else queued in its own, D165) and of the formats only it gives (LIVE)."
  (let ((object (w-clipboard/data-object *w-clipboard*)))
    (setf (w-clipboard/data-object *w-clipboard*) nil (w-clipboard/live *w-clipboard*) '())
    (when object
      (destructuring-bind (process . data) object
        (if (eq process *w-process*)
            (w-com-call data 2)
            (let ((gui (w-process-gui process)))
              (when (and gui (not (w-gui-ended? gui)))
                (w-ask gui (lambda () (w-com-call data 2)) :wait? nil))))))))

(define-win32 w-open-clipboard ("user32.dll" "OpenClipboard") (hwnd)
  "Open the clipboard for the program (its window HWND, which EmptyClipboard makes the owner): 1, or 0 with
ERROR_ACCESS_DENIED when another program has it open."
  (call-with-w-clipboard
    (lambda ()
      (if (w-clipboard-free?)
          (let ((clipboard *w-clipboard*))
            (setf (w-clipboard/process clipboard) *w-process* (w-clipboard/window clipboard) hwnd
                  (w-clipboard/given clipboard) '() (w-clipboard/changed clipboard) nil)
            1)
          (w-fail 5 0)))))

(define-win32 w-close-clipboard ("user32.dll" "CloseClipboard") ()
  "Close the clipboard the program opened, freeing the HGLOBALs it gave SetClipboardData; its listeners hear of a
change (WM_CLIPBOARDUPDATE) and its viewers (WM_DRAWCLIPBOARD, D164).  0 with ERROR_CLIPBOARD_NOT_OPEN when it had
not."
  (call-with-w-clipboard
    (lambda ()
      (if (w-clipboard-mine?)
          (let ((clipboard *w-clipboard*))
            (dolist (handle (w-clipboard/given clipboard))
              (remhash handle (win32/global-sizes *w*))
              (w-free handle))
            (setf (w-clipboard/process clipboard) nil (w-clipboard/given clipboard) '())
            (when (w-clipboard/changed clipboard)
              (setf (w-clipboard/changed clipboard) nil)
              (w-clipboard-notify))
            1)
          (w-fail 1418 0)))))

(define-win32 w-empty-clipboard ("user32.dll" :callback "EmptyClipboard") ()
  "Empty the clipboard the program has open and make the window it opened it for its owner, the owner before told
(WM_DESTROYCLIPBOARD, D164): 1, or 0 with ERROR_CLIPBOARD_NOT_OPEN."
  (when (call-with-w-clipboard #'w-clipboard-mine?) (w-clipboard-destroy-notice))
  (call-with-w-clipboard
    (lambda ()
      (if (w-clipboard-mine?)
          (let ((clipboard *w-clipboard*))
            (w-clipboard-release-object)
            (setf (w-clipboard/formats clipboard) '() (w-clipboard/owner clipboard) (w-clipboard/window clipboard))
            (w-clipboard-changed!)
            1)
          (w-fail 1418 0)))))

(define-win32 w-set-clipboard-data ("user32.dll" "SetClipboardData") ((format :uint) handle)
  "Put the HGLOBAL HANDLE (an HBITMAP for CF_BITMAP) on the clipboard the program has open as FORMAT: its bytes
are copied, and the handle is the system's until CloseClipboard frees it (a bitmap's stays the program's).
HANDLE; 0 with ERROR_CLIPBOARD_NOT_OPEN.  A NULL HANDLE sets FORMAT for delayed rendering (D164): the owner renders
it when a program asks for it (WM_RENDERFORMAT), and puts it then without having the clipboard open (its handle
freed at once, the clipboard being another program's)."
  (call-with-w-clipboard
    (lambda ()
      (let ((rendering? (and (/= handle 0) (w-clipboard-rendering? format))))
        (cond ((not (or (w-clipboard-mine?) rendering?)) (w-fail 1418 0))
              ((zerop handle) (w-clipboard-put! format :delayed) 0)
              ((= format 2)
               (let ((bitmap (w-object handle)))
                 (if (w-bitmap? bitmap) (progn (w-clipboard-put! 2 bitmap) handle) (w-fail 6 0))))
              (t (w-clipboard-put! format (w-global-octets handle))
                 (if (and rendering? (not (w-clipboard-mine?)))
                     (progn (remhash handle (win32/global-sizes *w*)) (w-free handle))
                     (pushnew handle (w-clipboard/given *w-clipboard*)))
                 handle))))))

(define-win32 w-get-clipboard-data ("user32.dll" :callback "GetClipboardData") ((format :uint))
  "What the clipboard the program has open holds of FORMAT (CF_TEXT, CF_OEMTEXT and CF_UNICODETEXT made from each
other; one set for delayed rendering rendered by its owner first, D164): an HGLOBAL in the program's heap, the
system's (valid until the clipboard changes), or an HBITMAP; 0 when it has none or the program has not opened the
clipboard (the last error left as it was, as Windows does)."
  (if (call-with-w-clipboard #'w-clipboard-mine?)
      (progn (w-clipboard-render format)
             (call-with-w-clipboard (lambda () (if (w-clipboard-mine?) (w-clipboard-copy format) 0))))
      0))

(define-win32 w-is-clipboard-format-available ("user32.dll" "IsClipboardFormatAvailable") ((format :uint))
  "Whether the clipboard has FORMAT, made or not."
  (call-with-w-clipboard (lambda () (w-truth (w-clipboard-data format)))))

(define-win32 w-count-clipboard-formats ("user32.dll" "CountClipboardFormats") ()
  "How many formats the clipboard has, those made from others included."
  (call-with-w-clipboard (lambda () (length (w-clipboard-formats)))))

(define-win32 w-enum-clipboard-formats ("user32.dll" "EnumClipboardFormats") ((format :uint))
  "The clipboard's format after FORMAT (0: its first), of the clipboard the program has open; 0 at the end (with
ERROR_SUCCESS), or with ERROR_CLIPBOARD_NOT_OPEN."
  (call-with-w-clipboard
    (lambda ()
      (if (w-clipboard-mine?)
          (let ((formats (w-clipboard-formats)))
            (or (if (zerop format) (first formats) (second (member format formats)))
                (w-fail 0 0)))
          (w-fail 1418 0)))))

(define-win32-both w-register-clipboard-format ("user32.dll" ("RegisterClipboardFormatA" "RegisterWindowMessageA")
                                                             ("RegisterClipboardFormatW" "RegisterWindowMessageW"))
    ((name :text))
  "The number of the clipboard format or window message NAME, from #xC000, the same for every program and for the
same name (case ignored); 0 for no name."
  (if (or (null name) (zerop (length name))) (w-fail 87 0) (w-atom name)))

(define-win32-both w-get-clipboard-format-name ("user32.dll" ("GetClipboardFormatNameA") ("GetClipboardFormatNameW"))
    ((format :uint) buffer (size :int))
  "The name of the registered clipboard FORMAT into BUFFER of SIZE characters: its length, or 0."
  (let ((name (call-with-w-clipboard (lambda () (cdr (assoc format *w-atoms*))))))
    (if (and name (plusp size))
        (w-control-text-out name buffer size wide?)
        (w-fail 87 0))))

(define-win32 w-get-clipboard-owner ("user32.dll" "GetClipboardOwner") ()
  "The window that owns the clipboard (EmptyClipboard's), or 0."
  (let ((owner (w-clipboard/owner *w-clipboard*))) (if (lookup-w-window owner) owner 0)))
(define-win32 w-get-open-clipboard-window ("user32.dll" "GetOpenClipboardWindow") ()
  "The window the clipboard is open for, or 0."
  (if (w-clipboard/process *w-clipboard*) (w-clipboard/window *w-clipboard*) 0))
(define-win32 w-get-clipboard-sequence-number ("user32.dll" "GetClipboardSequenceNumber") ()
  "The clipboard's sequence number, which each change moves."
  (w-clipboard/sequence *w-clipboard*))

(define-win32 w-add-clipboard-format-listener ("user32.dll" "AddClipboardFormatListener") (hwnd)
  "Have the window HWND hear of each change of the clipboard (WM_CLIPBOARDUPDATE, posted when it is closed)."
  (if (lookup-w-window hwnd)
      (call-with-w-clipboard (lambda () (pushnew hwnd (w-clipboard/listeners *w-clipboard*)) 1))
      (w-fail 1400 0)))
(define-win32 w-set-clipboard-viewer ("user32.dll" :callback "SetClipboardViewer") (hwnd)
  "Put the window HWND first in the clipboard viewer chain (D164): it hears of each change (WM_DRAWCLIPBOARD, at
once too) and passes it on to the window that was first, which this returns (0 for none)."
  (let ((window (lookup-w-window hwnd)))
    (if (null window)
        (w-fail 1400 0)
        (let ((next (call-with-w-clipboard
                      (lambda ()
                        (let ((next (if (lookup-w-window (w-clipboard/viewer *w-clipboard*)) (w-clipboard/viewer *w-clipboard*) 0)))
                          (setf (w-clipboard/viewer *w-clipboard*) hwnd)
                          next)))))
          (w-send window #x308 0 0)                                                    ; WM_DRAWCLIPBOARD
          next))))

(define-win32 w-get-clipboard-viewer ("user32.dll" "GetClipboardViewer") ()
  "The first window of the clipboard viewer chain, or 0 (D164)."
  (let ((viewer (w-clipboard/viewer *w-clipboard*))) (if (lookup-w-window viewer) viewer 0)))

(define-win32 w-change-clipboard-chain ("user32.dll" :callback "ChangeClipboardChain") (remove next)
  "Take the window REMOVE out of the clipboard viewer chain, NEXT the window after it (D164): when it is first, NEXT
is first now; else the first window hears of it (WM_CHANGECBCHAIN, sent in whichever program; each passes it on
until the window before REMOVE takes NEXT for its next).  1 when REMOVE was first (as Wine does), else the message's
result, as Windows 11 gives it (usually 0)."
  (let ((first (call-with-w-clipboard
                 (lambda ()
                   (if (= (w-clipboard/viewer *w-clipboard*) remove)
                       (progn (setf (w-clipboard/viewer *w-clipboard*) next) nil)
                       (lookup-w-window (w-clipboard/viewer *w-clipboard*)))))))
    (cond ((null first) 1)
          (t (ldb (byte 32 0) (w-send-across first #x30D remove next))))))                      ; WM_CHANGECBCHAIN

(define-win32 w-remove-clipboard-format-listener ("user32.dll" "RemoveClipboardFormatListener") (hwnd)
  "Stop the window HWND hearing of the clipboard's changes."
  (call-with-w-clipboard
    (lambda ()
      (if (member hwnd (w-clipboard/listeners *w-clipboard*))
          (progn (setf (w-clipboard/listeners *w-clipboard*) (remove hwnd (w-clipboard/listeners *w-clipboard*))) 1)
          (w-fail 87 0)))))

;;; text to and from the clipboard, for DJOS's own controls (an edit field's copy and paste)

(defun w-clipboard-set-text (text)
  "Put TEXT on the clipboard as CF_UNICODETEXT, in place of what it had, as a program's copy does (its owner told
first, from a function that may call the program, D164); whether it could (no other program had it open)."
  (when (and *w-invokes* (call-with-w-clipboard #'w-clipboard-free?)) (w-clipboard-destroy-notice))
  (call-with-w-clipboard
    (lambda ()
      (when (w-clipboard-free?)
        (let ((clipboard *w-clipboard*))
          (when (w-clipboard/data-object clipboard)
            (if *w-invokes* (w-clipboard-release-object) (setf (w-clipboard/data-object clipboard) nil (w-clipboard/live clipboard) '())))
          (setf (w-clipboard/formats clipboard) (list (cons 13 (w-text-clipboard-octets text 13)))
                (w-clipboard/owner clipboard) 0 (w-clipboard/streams clipboard) '())
          (w-clipboard-changed!)
          (setf (w-clipboard/changed clipboard) nil)
          (w-clipboard-notify)
          t)))))

(defun w-clipboard-get-text ()
  "The clipboard's text (CF_UNICODETEXT, made from another text format if need be; from a function that may call the
program, rendered by its owner first when it was delayed, D164), or NIL."
  (when *w-invokes* (w-clipboard-render 13))
  (call-with-w-clipboard
    (lambda () (let ((data (w-clipboard-data 13))) (and (vectorp data) (w-clipboard-text data 13))))))

;;; ---- DJOS's own COM objects (D163): OleGetClipboard's IDataObject, CoCreateInstance's drag and drop helper

(defstruct (w-com (:conc-name w-com/) (:constructor make-w-com (kind address)) (:copier nil))
  "An object of DJOS's own that a program holds through COM (D163): its KIND (:data-object, :format-enumerator or
:drag-helper; D164: :stream, :proxy-data-object) and ADDRESS in the program's heap, where its vtable pointers are
(a :drag-helper has two: its IDragSourceHelper, then its IDropTargetHelper); its reference count, and what its kind
keeps (an enumerator: the formats left; a stream: a W-STREAM; a proxy: (gui . IDataObject) of the program whose
object it stands for)."
  (kind nil :read-only t) (address 0 :read-only t) (refs 1) (state nil))

(defparameter +w-com-methods+
  '((:data-object "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosDataObjectGetData"
     "DjosComNotImplemented" "DjosDataObjectQueryGetData" "DjosComNotImplemented" "DjosComNotImplemented"
     "DjosDataObjectEnumFormatEtc" "DjosDataObjectNoAdvise" "DjosDataObjectNoAdvise" "DjosDataObjectNoAdvise")
    (:format-enumerator "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosEnumFormatNext"
     "DjosEnumFormatSkip" "DjosEnumFormatReset" "DjosEnumFormatClone")
    (:drag-source-helper "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosDragSourceFromBitmap"
     "DjosDragSourceFromWindow")
    (:drop-target-helper "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosDropTargetDragEnter"
     "DjosDropTargetDragLeave" "DjosDropTargetDragOver" "DjosDropTargetDrop" "DjosDropTargetShow")
    ;; D164
    (:stream "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosStreamRead" "DjosStreamWrite"
     "DjosStreamSeek" "DjosStreamSetSize" "DjosStreamCopyTo" "DjosStreamCommit" "DjosStreamCommit"
     "DjosStreamNoLocks" "DjosStreamNoLocks" "DjosStreamStat" "DjosStreamClone")
    (:proxy-data-object "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosProxyGetData"
     "DjosComNotImplemented" "DjosProxyQueryGetData" "DjosComNotImplemented" "DjosComNotImplemented"
     "DjosProxyEnumFormatEtc" "DjosDataObjectNoAdvise" "DjosDataObjectNoAdvise" "DjosDataObjectNoAdvise")
    ;; D165
    (:storage "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosStorageCreateStream"
     "DjosStorageOpenStream" "DjosStorageCreateStorage" "DjosStorageOpenStorage" "DjosStorageCopyTo"
     "DjosStorageMoveElementTo" "DjosStreamCommit" "DjosStreamCommit" "DjosStorageEnumElements"
     "DjosStorageDestroyElement" "DjosStorageRenameElement" "DjosStreamCommit" "DjosStorageSetClass"
     "DjosStorageSetStateBits" "DjosStorageStat")
    (:stat-enumerator "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosEnumStatNext"
     "DjosEnumStatSkip" "DjosEnumStatReset" "DjosEnumStatClone")
    (:lock-bytes "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosLockBytesReadAt"
     "DjosLockBytesWriteAt" "DjosStreamCommit" "DjosLockBytesSetSize" "DjosStreamNoLocks" "DjosStreamNoLocks"
     "DjosLockBytesStat"))
  "The methods of each vtable of DJOS's COM objects, by name of the system function each is, in vtable order.")

(defparameter +w-com-interfaces+
  '((:data-object ("00000000-0000-0000-C000-000000000046" . 0) ("0000010E-0000-0000-C000-000000000046" . 0))
    (:format-enumerator ("00000000-0000-0000-C000-000000000046" . 0) ("00000103-0000-0000-C000-000000000046" . 0))
    (:drag-helper ("00000000-0000-0000-C000-000000000046" . 0) ("DE5BF786-477A-11D2-839D-00C04FD918D0" . 0)
     ("4657278B-411B-11D2-839A-00C04FD918D0" . 8))
    ;; D164: IStream and ISequentialStream; another program's IDataObject
    (:stream ("00000000-0000-0000-C000-000000000046" . 0) ("0000000C-0000-0000-C000-000000000046" . 0)
     ("0C733A30-2A1C-11CE-ADE5-00AA0044773D" . 0))
    (:proxy-data-object ("00000000-0000-0000-C000-000000000046" . 0) ("0000010E-0000-0000-C000-000000000046" . 0))
    ;; D165: IStorage, IEnumSTATSTG, ILockBytes
    (:storage ("00000000-0000-0000-C000-000000000046" . 0) ("0000000B-0000-0000-C000-000000000046" . 0))
    (:stat-enumerator ("00000000-0000-0000-C000-000000000046" . 0) ("0000000D-0000-0000-C000-000000000046" . 0))
    (:lock-bytes ("00000000-0000-0000-C000-000000000046" . 0) ("0000000A-0000-0000-C000-000000000046" . 0)))
  "The interfaces each kind of DJOS COM object answers QueryInterface for: (IID . offset of its vtable pointer).")

(defun w-guid (address)
  "The GUID at ADDRESS as a string, 8-4-4-4-12 upper-case hexadecimal digits."
  (let ((b (w-read address 16)))
    (format nil "~8,'0X-~4,'0X-~4,'0X-~2,'0X~2,'0X-~{~2,'0X~}" (little-endian-u32 b 0) (u16 b 4) (u16 b 6)
            (aref b 8) (aref b 9) (coerce (subseq b 10 16) 'list))))

(defun w-com-vtable (kind)
  "The current program's vtable for KIND (of +W-COM-METHODS+), made once in its heap."
  (let ((objects (win32/com-objects *w*)))
    (or (gethash kind objects)
        (setf (gethash kind objects)
              (let* ((methods (rest (assoc kind +w-com-methods+))) (vtable (w-allocate (* 8 (length methods)))))
                (let ((at vtable))
                  (dolist (name methods vtable)
                    (w-put-u64 at (w-function-address name))
                    (incf at 8))))))))

(defun w-com-new (kind &optional state)
  "A new DJOS COM object of KIND holding STATE, one reference: its W-COM."
  (let* ((vtables (if (eq kind :drag-helper) '(:drag-source-helper :drop-target-helper) (list kind)))
         (address (w-allocate (* 8 (length vtables)) t))
         (com (make-w-com kind address)))
    (setf (w-com/state com) state)
    (let ((at address))
      (dolist (vtable vtables)
        (w-put-u64 at (w-com-vtable vtable))
        (setf (gethash at (win32/com-objects *w*)) com)
        (incf at 8)))
    com))

(defun w-com-of (this)
  "The DJOS COM object THIS (an interface pointer of one) is, or NIL."
  (let ((com (gethash this (win32/com-objects *w*)))) (and (w-com-p com) com)))

(defun w-com-query (com iid out)
  "QueryInterface of COM for the interface IID (a string) into OUT: S_OK, with a reference more, or E_NOINTERFACE."
  (let ((offset (cdr (assoc iid (rest (assoc (w-com/kind com) +w-com-interfaces+)) :test #'string=))))
    (cond ((zerop out) #x80004003)                                                ; E_POINTER
          (offset (w-put-u64 out (+ (w-com/address com) offset)) (incf (w-com/refs com)) 0)
          (t (w-put-u64 out 0) #x80004002))))

(define-win32 w-com-query-interface ("ole32.dll" "DjosComQueryInterface") (this riid out)
  "IUnknown::QueryInterface of DJOS's COM objects."
  (let ((com (w-com-of this))) (if com (w-com-query com (w-guid riid) out) #x80004002)))

(define-win32 w-com-add-ref ("ole32.dll" "DjosComAddRef") (this)
  "IUnknown::AddRef of DJOS's COM objects: the count after."
  (let ((com (w-com-of this))) (if com (incf (w-com/refs com)) 0)))

(defun w-com-unref (com)
  "One reference to the DJOS COM object COM less: the count after; at 0 the object is gone, and what it held with
it (a stream's HGLOBAL when it was to be freed with it; a proxy's object in its own program, D164)."
  (if (plusp (decf (w-com/refs com)))
      (w-com/refs com)
      (let ((address (w-com/address com)) (state (w-com/state com)))
        (remhash address (win32/com-objects *w*))
        (remhash (+ address 8) (win32/com-objects *w*))
        (w-free address)
        (case (w-com/kind com)
          (:stream (let ((store (w-stream/store state)))
                     (when (and (zerop (decf (w-stream-store/open store))) (w-stream-store/delete? store)
                                (/= (w-stream-store/hglobal store) 0))
                       (remhash (w-stream-store/hglobal store) (win32/global-sizes *w*))
                       (w-free (w-stream-store/hglobal store)))))
          (:lock-bytes (when (and (w-stream-store/delete? state) (/= (w-stream-store/hglobal state) 0))  ; D165
                         (remhash (w-stream-store/hglobal state) (win32/global-sizes *w*))
                         (w-free (w-stream-store/hglobal state))))
          (:proxy-data-object (destructuring-bind (gui . data) state
                                (w-ask gui (lambda () (w-com-call data 2)) :wait? nil))))  ; Release, there
        0)))

(define-win32 w-com-release ("ole32.dll" "DjosComRelease") (this)
  "IUnknown::Release of DJOS's COM objects (W-COM-UNREF): the count after."
  (let ((com (w-com-of this))) (if com (w-com-unref com) 0)))

(define-win32 w-com-not-implemented ("ole32.dll" "DjosComNotImplemented") ()
  "E_NOTIMPL, for the methods DJOS's COM objects lack." #x80004001)

;;; the clipboard's IDataObject

(defun w-put-formatetc (address format &optional tymed)
  "Write a FORMATETC of FORMAT at ADDRESS: the content, every index, in TYMED's media (by default an HGLOBAL, an
HBITMAP for CF_BITMAP)."
  (w-write address (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
  (w-put-u16 address format)
  (w-put-u32 (+ address 16) 1)                                                    ; DVASPECT_CONTENT
  (w-put-u32 (+ address 20) #xFFFFFFFF)                                           ; lindex -1
  (w-put-u32 (+ address 24) (or tymed (if (= format 2) 16 1))))                   ; TYMED_GDI, TYMED_HGLOBAL

(defun w-fill-medium (medium data tymeds)
  "Fill the STGMEDIUM at MEDIUM with DATA (bytes, a W-BITMAP, or D165's W-FILE-MEDIUM or W-STORAGE-NODE), in one of
the media TYMEDS allows: a new HGLOBAL (TYMED_HGLOBAL), a new stream of the bytes (TYMED_ISTREAM, D164), an HBITMAP
(TYMED_GDI), the file's name (TYMED_FILE) or a new storage of a copy of the node (TYMED_ISTORAGE), the program's to
release; S_OK, or DV_E_TYMED when it allows none of those DATA can be."
  (multiple-value-bind (tymed handle)
      (cond ((w-bitmap? data) (if (logtest tymeds 16) (values 16 (w-new-handle data)) (values nil 0)))
            ((w-file-medium-p data)
             (if (logtest tymeds 2)
                 (let* ((octets (w-wide-octets (w-file-medium/name data))) (address (w-allocate (length octets))))
                   (w-write address octets)
                   (values 2 address))
                 (values nil 0)))
            ((w-storage-node-p data)
             (if (logtest tymeds 8) (values 8 (w-com/address (w-storage-new (w-storage-copy data)))) (values nil 0)))
            ((logtest tymeds 1) (let ((address (w-allocate (length data))))
                                  (w-write address data)
                                  (setf (gethash address (win32/global-sizes *w*)) (length data))
                                  (values 1 address)))
            ((logtest tymeds 4) (values 4 (w-com/address (w-stream-new data))))
            (t (values nil 0)))
    (if (null tymed)
        #x80040069
        (progn (w-put-u32 medium tymed)
               (w-put-u32 (+ medium 4) 0)
               (w-put-u64 (+ medium 8) handle)
               (w-put-u64 (+ medium 16) 0)
               0))))

(define-win32 w-data-object-get-data ("ole32.dll" :callback "DjosDataObjectGetData") (this formatetc medium)
  "IDataObject::GetData of the clipboard's data object (OleGetClipboard): what the clipboard has of the FORMATETC's
format (rendered by its owner first when it was delayed, D164), as a new HGLOBAL, stream (D164) or HBITMAP in a
STGMEDIUM at MEDIUM that the program releases; DV_E_FORMATETC when it has none, DV_E_TYMED when the medium asked
for is not one DJOS gives.  D165: a storage or a bitmap OLE took too, and a format it could not take (a file's)
asked of the object OleSetClipboard was given, in its own program, while it is on the clipboard."
  (declare (ignore this))
  (let ((format (logand (w-u32 formatetc) #xFFFF)) (tymed (w-u32 (+ formatetc 24))))
    (w-clipboard-render format)
    (let ((data (call-with-w-clipboard (lambda () (w-clipboard-data format))))
          (source (call-with-w-clipboard
                    (lambda () (and (assoc format (w-clipboard/live *w-clipboard*)) (w-clipboard/data-object *w-clipboard*))))))
      (cond ((and data (not (eq data :delayed))) (w-fill-medium medium data tymed))
            (source (w-clipboard-live-fetch source formatetc medium))
            (t #x80040064)))))

(defun w-clipboard-live-fetch (source formatetc medium)
  "GetData of the FORMATETC at FORMATETC from SOURCE, (process . IDataObject), in that process (W-ASK), into the
STGMEDIUM at MEDIUM here (D165); E_FAIL when that program is gone."
  (destructuring-bind (process . data) source
    (let ((gui (w-process-gui process)) (octets (w-read formatetc 32)) (tymeds (w-u32 (+ formatetc 24))))
      (let ((answer (and gui (w-ask gui (lambda () (w-data-object-fetch data octets))))))
        (if (not (consp answer))
            #x80004005
            (destructuring-bind (result tymed value) answer
              (declare (ignore tymed))
              (if (logbitp 31 result) result (w-fill-medium medium value tymeds))))))))

(define-win32 w-data-object-query-get-data ("ole32.dll" "DjosDataObjectQueryGetData") (this formatetc)
  "IDataObject::QueryGetData of the clipboard's data object: S_OK when the clipboard has the format, else
DV_E_FORMATETC."
  (declare (ignore this))
  (let ((format (logand (w-u32 formatetc) #xFFFF)))
    (if (call-with-w-clipboard (lambda () (or (w-clipboard-data format) (assoc format (w-clipboard/live *w-clipboard*)))))
        0
        #x80040064)))

(define-win32 w-data-object-enum-format-etc ("ole32.dll" "DjosDataObjectEnumFormatEtc") (this (direction :uint) out)
  "IDataObject::EnumFormatEtc of the clipboard's data object: an IEnumFORMATETC of the formats it has now (DATADIR_GET
only)."
  (declare (ignore this))
  (if (/= direction 1)
      #x80004001
      (let ((formats (call-with-w-clipboard
                       (lambda ()
                         ;; those OLE got in a stream offered in one too (D164); a storage or a bitmap as it is,
                         ;; then the formats its object gives anew (D165)
                         (append (mapcar (lambda (f)
                                           (let ((data (w-clipboard-data f)))
                                             (cond ((member f (w-clipboard/streams *w-clipboard*)) (cons f 5))
                                                   ((w-storage-node-p data) (cons f 8))
                                                   ((and (w-bitmap? data) (/= f 2)) (cons f 16))
                                                   (t f))))
                                         (w-clipboard-formats))
                                 (copy-list (w-clipboard/live *w-clipboard*)))))))
        (w-put-u64 out (w-com/address (w-com-new :format-enumerator (cons formats formats))))
        0)))

(define-win32 w-data-object-no-advise ("ole32.dll" "DjosDataObjectNoAdvise") ()
  "DAdvise and its kin: OLE_E_ADVISENOTSUPPORTED." #x80040003)

(define-win32 w-enum-format-next ("ole32.dll" "DjosEnumFormatNext") (this (count :uint) array fetched)
  "IEnumFORMATETC::Next: up to COUNT FORMATETCs into ARRAY, how many at FETCHED; S_OK when all, else S_FALSE.  An
entry is a format, or (format . tymed) (D164)."
  (let* ((com (w-com-of this)) (state (and com (w-com/state com))) (n 0))
    (when state
      (do () ((or (>= n count) (null (cdr state))))
        (let ((entry (pop (cdr state))))
          (if (consp entry)
              (w-put-formatetc (+ array (* 32 n)) (car entry) (cdr entry))
              (w-put-formatetc (+ array (* 32 n)) entry)))
        (incf n)))
    (unless (zerop fetched) (w-put-u32 fetched n))
    (if (= n count) 0 1)))

(define-win32 w-enum-format-skip ("ole32.dll" "DjosEnumFormatSkip") (this (count :uint))
  "IEnumFORMATETC::Skip: S_OK, or S_FALSE when fewer than COUNT were left."
  (let ((state (w-com/state (w-com-of this))))
    (if (> count (length (cdr state)))
        (progn (setf (cdr state) '()) 1)
        (progn (setf (cdr state) (nthcdr count (cdr state))) 0))))

(define-win32 w-enum-format-reset ("ole32.dll" "DjosEnumFormatReset") (this)
  "IEnumFORMATETC::Reset: back to the first format."
  (let ((state (w-com/state (w-com-of this)))) (setf (cdr state) (car state)) 0))

(define-win32 w-enum-format-clone ("ole32.dll" "DjosEnumFormatClone") (this out)
  "IEnumFORMATETC::Clone: a new enumerator where this one is."
  (let ((state (w-com/state (w-com-of this))))
    (w-put-u64 out (w-com/address (w-com-new :format-enumerator (cons (car state) (cdr state)))))
    0))

;;; OLE's clipboard functions

(define-win32 w-ole-set-clipboard ("ole32.dll" :callback "OleSetClipboard") (data)
  "Put the IDataObject DATA on the clipboard (NULL: empty it): each format its EnumFormatEtc gives in an HGLOBAL,
or in a stream (D164), is taken from GetData now, so every program sees it at once, and DATA is kept (AddRef) for
OleIsCurrentClipboard until OleFlushClipboard or the clipboard changes; the clipboard's owner told first
(WM_DESTROYCLIPBOARD).  S_OK, CLIPBRD_E_CANT_OPEN, or the object's failure."
  (if (not (call-with-w-clipboard #'w-clipboard-free?))
      #x800401D0
      (let ((formats '()) (streams '()) (live '()) (cells (w-allocate 64 t)))
        ;; the formats and their bytes, asked of DATA before the clipboard is taken
        (unless (zerop data)
          (let ((result (w-com-call data 8 1 cells)))                              ; EnumFormatEtc(DATADIR_GET)
            (when (logbitp 31 result) (w-free cells) (return-from w-ole-set-clipboard result))
            (let ((enumerator (w-u64 cells)) (formatetc (+ cells 8)) (medium (+ cells 40)))
              (let next ()
                (w-put-u32 cells 0)
                (when (and (= (w-com-call enumerator 3 1 formatetc cells) 0) (= (w-u32 cells) 1)) ; Next
                  (let ((format (logand (w-u32 formatetc) #xFFFF)) (tymeds (w-u32 (+ formatetc 24))))
                    ;; an HGLOBAL's, else a stream's (D164), a storage's or a bitmap's (D165), taken now
                    (unless (or (assoc format formats) (assoc format live))
                      (if (logtest tymeds 29)
                          (progn
                            (w-put-u32 (+ formatetc 24) (find-if (lambda (m) (logtest tymeds m)) '(1 4 8 16)))
                            (when (= (w-com-call data 3 formatetc medium) 0)          ; GetData
                              (multiple-value-bind (tymed value) (w-medium-take medium)
                                (when value
                                  (push (cons format value) formats)
                                  (when (= tymed 4) (push format streams))))))
                          ;; D165: a file is made for each reader, by DATA while it is on the clipboard
                          (push (cons format tymeds) live))))
                  (next)))
              (w-com-call enumerator 2))))                                         ; Release
        (w-free cells)
        (w-clipboard-destroy-notice)
        (call-with-w-clipboard
          (lambda ()
            (let ((clipboard *w-clipboard*))
              (w-clipboard-release-object)
              (unless (zerop data)
                (w-com-call data 1)                                                ; AddRef
                (setf (w-clipboard/data-object clipboard) (cons *w-process* data)))
              (setf (w-clipboard/formats clipboard) (reverse formats) (w-clipboard/owner clipboard) 0
                    (w-clipboard/streams clipboard) streams (w-clipboard/live clipboard) (reverse live))
              (w-clipboard-changed!)
              (setf (w-clipboard/changed clipboard) nil)
              (w-clipboard-notify))))
        0)))

(define-win32 w-ole-get-clipboard ("ole32.dll" "OleGetClipboard") (out)
  "An IDataObject of the clipboard at OUT (DJOS's: it gives what the clipboard has when it is asked): S_OK."
  (w-put-u64 out (w-com/address (w-com-new :data-object)))
  0)

(define-win32 w-ole-is-current-clipboard ("ole32.dll" "OleIsCurrentClipboard") (data)
  "S_OK when the IDataObject DATA is the one this program put on the clipboard and it is still there, else S_FALSE."
  (if (equal (w-clipboard/data-object *w-clipboard*) (cons *w-process* data)) 0 1))

(define-win32 w-ole-flush-clipboard ("ole32.dll" :callback "OleFlushClipboard") ()
  "Let go of the IDataObject this program put on the clipboard (Release), leaving its formats there: S_OK."
  (call-with-w-clipboard
    (lambda ()
      (let ((object (w-clipboard/data-object *w-clipboard*)))
        (when (and object (eq (car object) *w-process*)) (w-clipboard-release-object))
        0))))

;;; ---- streams on HGLOBALs (D164): CreateStreamOnHGlobal's IStream, and TYMED_ISTREAM

(defun w-byte-array (count)
  "A new (UNSIGNED-BYTE 8) array of COUNT zeros, as W-READ gives and W-WRITE takes."
  (make-array count :element-type '(unsigned-byte 8) :initial-element 0))

(defstruct (w-stream-store (:conc-name w-stream-store/) (:constructor make-w-stream-store (bytes size hglobal delete?))
                           (:copier nil))
  "What a stream on an HGLOBAL and its clones share (D164): its BYTES (an octet vector, kept in Lisp), the first SIZE
of them the stream's; the HGLOBAL it was made on (0: one is made when GetHGlobalFromStream asks), freed with the
last of them when DELETE?; how many of them are OPEN."
  (bytes nil) (size 0) (hglobal 0) (delete? nil) (open 1))

(defstruct (w-stream (:conc-name w-stream/) (:constructor make-w-stream (store)) (:copier nil))
  "A DJOS IStream (D164): its STORE (W-STREAM-STORE) and its seek POSITION; D165: its NAME in its storage (NIL for
one on an HGLOBAL) and the MODE it was opened with."
  (store nil :read-only t) (position 0) (name nil) (mode 2))

(defun w-stream-new (octets &optional (hglobal 0) delete? (store (make-w-stream-store octets (length octets) hglobal delete?)))
  "A new DJOS stream (a W-COM of kind :stream, one reference) of OCTETS, or on STORE (a clone's)."
  (w-com-new :stream (make-w-stream store)))

(defun w-stream-of (this)
  "The W-STREAM of the DJOS stream THIS, or NIL."
  (let ((com (w-com-of this))) (and com (eq (w-com/kind com) :stream) (w-com/state com))))

(defun w-stream-ensure (store size)
  "Make STORE's bytes hold at least SIZE."
  (let ((bytes (w-stream-store/bytes store)))
    (when (< (length bytes) size)
      (let ((more (w-byte-array (max size (* 2 (length bytes)) 64))))
        (replace more bytes :end2 (w-stream-store/size store))
        (setf (w-stream-store/bytes store) more)))))

(defun w-stream-octets (stream)
  "The bytes of the IStream STREAM, from its start: a DJOS stream's own, else read through its methods (Stat for
the size, Seek to the start, Read)."
  (let ((mine (w-stream-of stream)))
    (if mine
        (let ((store (w-stream/store mine))) (subseq (w-stream-store/bytes store) 0 (w-stream-store/size store)))
        (let ((cells (w-allocate 96 t)))
          (unwind-protect
               (if (logbitp 31 (w-com-call stream 12 cells 1))                       ; Stat(STATFLAG_NONAME)
                   (w-byte-array 0)
                   (let* ((size (w-u64 (+ cells 16))) (buffer (w-allocate (max size 1))))
                     (w-com-call stream 5 0 0 0)                                       ; Seek(0, STREAM_SEEK_SET)
                     (w-put-u32 cells 0)
                     (w-com-call stream 3 buffer size cells)                           ; Read
                     (prog1 (w-read buffer (min size (w-u32 cells))) (w-free buffer))))
            (w-free cells))))))

(define-win32 w-create-stream-on-hglobal ("ole32.dll" "CreateStreamOnHGlobal") (hglobal (delete :int) out)
  "An IStream at OUT of the HGLOBAL's bytes (NULL: none yet), its seek position at the start; with DELETE, the
HGLOBAL is freed with the stream's last release.  S_OK, E_INVALIDARG."
  (if (zerop out)
      #x80070057
      (progn (w-put-u64 out (w-com/address (w-stream-new (if (zerop hglobal) (w-byte-array 0) (w-global-octets hglobal))
                                                         hglobal (/= delete 0))))
             0)))

(define-win32 w-get-hglobal-from-stream ("ole32.dll" "GetHGlobalFromStream") (stream out)
  "The HGLOBAL of the stream CreateStreamOnHGlobal made, holding its bytes now, at OUT: the one it was made on while
it holds them, else a new one it keeps (DJOS keeps a stream's bytes in Lisp).  S_OK, E_INVALIDARG."
  (let ((mine (w-stream-of stream)))
    (if (or (null mine) (zerop out))
        #x80070057
        (let* ((store (w-stream/store mine)) (size (w-stream-store/size store)) (hglobal (w-stream-store/hglobal store)))
          (when (or (zerop hglobal) (< (or (gethash hglobal (win32/blocks *w*)) 0) size))
            (setq hglobal (w-allocate (max size 1)))
            (setf (w-stream-store/hglobal store) hglobal))
          (w-write hglobal (subseq (w-stream-store/bytes store) 0 size))
          (setf (gethash hglobal (win32/global-sizes *w*)) size)
          (w-put-u64 out hglobal)
          0))))

(define-win32 w-stream-read ("ole32.dll" "DjosStreamRead") (this buffer (count :uint) done)
  "ISequentialStream::Read: up to COUNT bytes from the position into BUFFER, how many at DONE: S_OK."
  (let* ((stream (w-stream-of this)) (store (w-stream/store stream))
         (start (min (w-stream/position stream) (w-stream-store/size store)))
         (n (min count (- (w-stream-store/size store) start))))
    (when (plusp n) (w-write buffer (subseq (w-stream-store/bytes store) start (+ start n))))
    (setf (w-stream/position stream) (+ start n))
    (unless (zerop done) (w-put-u32 done n))
    0))

(defun w-stream-put (stream octets)
  "Write OCTETS into the W-STREAM STREAM at its position, which moves past them; the size grows to hold them."
  (let* ((store (w-stream/store stream)) (start (w-stream/position stream)) (end (+ start (length octets))))
    (w-stream-ensure store end)
    (let ((bytes (w-stream-store/bytes store)))
      (fill bytes 0 :start (min (w-stream-store/size store) start) :end start)
      (replace bytes octets :start1 start))
    (setf (w-stream-store/size store) (max (w-stream-store/size store) end) (w-stream/position stream) end)))

(define-win32 w-stream-write ("ole32.dll" "DjosStreamWrite") (this buffer (count :uint) done)
  "ISequentialStream::Write: COUNT bytes from BUFFER at the position, how many at DONE: S_OK."
  (w-stream-put (w-stream-of this) (w-read buffer count))
  (unless (zerop done) (w-put-u32 done count))
  0)

(define-win32 w-stream-seek ("ole32.dll" "DjosStreamSeek") (this move (origin :uint) out)
  "IStream::Seek: the position MOVE (signed) from the start, the position or the end (ORIGIN 0, 1, 2), the new one
at OUT; STG_E_INVALIDFUNCTION before the start or for another origin."
  (let* ((stream (w-stream-of this)) (move (if (logbitp 63 move) (- move (ash 1 64)) move))
         (base (case origin (0 0) (1 (w-stream/position stream)) (2 (w-stream-store/size (w-stream/store stream))))))
    (if (or (null base) (minusp (+ base move)))
        #x80030001
        (progn (setf (w-stream/position stream) (+ base move))
               (unless (zerop out) (w-put-u64 out (w-stream/position stream)))
               0))))

(define-win32 w-stream-set-size ("ole32.dll" "DjosStreamSetSize") (this size)
  "IStream::SetSize: the stream SIZE bytes long (zeros added): S_OK."
  (let ((store (w-stream/store (w-stream-of this))))
    (w-stream-ensure store size)
    (when (> size (w-stream-store/size store)) (fill (w-stream-store/bytes store) 0 :start (w-stream-store/size store) :end size))
    (setf (w-stream-store/size store) size)
    0))

(define-win32 w-stream-copy-to ("ole32.dll" :callback "DjosStreamCopyTo") (this target count read written)
  "IStream::CopyTo: up to COUNT bytes from the position into the IStream TARGET (Write), how many read and written
at READ and WRITTEN: S_OK, or TARGET's failure."
  (let* ((stream (w-stream-of this)) (store (w-stream/store stream))
         (start (min (w-stream/position stream) (w-stream-store/size store)))
         (n (min count (- (w-stream-store/size store) start)))
         (octets (subseq (w-stream-store/bytes store) start (+ start n)))
         (other (w-stream-of target)))
    (setf (w-stream/position stream) (+ start n))
    (unless (zerop read) (w-put-u64 read n))
    (if other
        (progn (w-stream-put other octets) (unless (zerop written) (w-put-u64 written n)) 0)
        (let ((buffer (w-allocate (max n 1))) (cell (w-allocate 8 t)))
          (w-write buffer octets)
          (prog1 (w-com-call target 4 buffer n cell)
            (unless (zerop written) (w-put-u64 written (w-u32 cell)))
            (w-free buffer) (w-free cell))))))

(define-win32 w-stream-commit ("ole32.dll" "DjosStreamCommit") ()
  "IStream::Commit and Revert: S_OK, a stream on an HGLOBAL having nothing to do; D165: IStorage's Commit, Revert and
SetElementTimes, and ILockBytes::Flush too (DJOS's storages are in memory, in direct mode)." 0)
(define-win32 w-stream-no-locks ("ole32.dll" "DjosStreamNoLocks") ()
  "IStream::LockRegion and UnlockRegion: STG_E_INVALIDFUNCTION, as a stream on an HGLOBAL answers." #x80030001)

(define-win32 w-stream-stat ("ole32.dll" "DjosStreamStat") (this statstg (flag :uint))
  "IStream::Stat: a STATSTG at STATSTG: STGTY_STREAM, its size, the mode it was opened with (STGM_READWRITE for one
on an HGLOBAL), and its name in its storage unless FLAG is STATFLAG_NONAME (D165; a stream on an HGLOBAL has none):
S_OK."
  (let ((stream (w-stream-of this)))
    (w-put-statstg statstg (and (/= flag 1) (w-stream/name stream)) 2
                   (w-stream-store/size (w-stream/store stream)) (w-stream/mode stream))
    0))

(define-win32 w-stream-clone ("ole32.dll" "DjosStreamClone") (this out)
  "IStream::Clone: a new stream on the same bytes at the same position, at OUT: S_OK."
  (let* ((stream (w-stream-of this)) (store (w-stream/store stream))
         (com (w-stream-new nil 0 nil store)))
    (incf (w-stream-store/open store))
    (setf (w-stream/position (w-com/state com)) (w-stream/position stream))
    (w-put-u64 out (w-com/address com))
    0))

;;; ---- structured storage in memory (D165): IStorage, IEnumSTATSTG and ILockBytes

(defstruct (w-storage-node (:conc-name w-storage-node/) (:constructor make-w-storage-node ()) (:copier nil))
  "A storage's contents, kept in Lisp (D165): its ELEMENTS, (name . W-STREAM-STORE or W-STORAGE-NODE) each; its
CLSID (16 bytes) and STATE-BITS."
  (elements '()) (clsid (w-byte-array 16)) (state-bits 0))

(defstruct (w-storage (:conc-name w-storage/) (:constructor make-w-storage (node name mode)) (:copier nil))
  "A DJOS IStorage (D165): the W-STORAGE-NODE it opens, its NAME (NIL for a root) and the MODE it was opened with."
  (node nil :read-only t) (name nil :read-only t) (mode 0 :read-only t))

(defun w-storage-of (this)
  "The W-STORAGE of the DJOS storage THIS, or NIL."
  (let ((com (w-com-of this))) (and com (eq (w-com/kind com) :storage) (w-com/state com))))

(defun w-storage-new (node &optional name (mode #x12))
  "A new DJOS IStorage (a W-COM, one reference) opening NODE."
  (w-com-new :storage (make-w-storage node name mode)))

(defun w-storage-element (node name)
  "NODE's element NAME (case ignored, as a compound file compares names): (name . contents), or NIL."
  (assoc name (w-storage-node/elements node) :test #'string-equal))

(defun w-storage-copy (node)
  "A copy of the storage NODE and everything in it, sharing nothing."
  (let ((copy (make-w-storage-node)))
    (setf (w-storage-node/clsid copy) (copy-seq (w-storage-node/clsid node))
          (w-storage-node/state-bits copy) (w-storage-node/state-bits node)
          (w-storage-node/elements copy)
          (mapcar (lambda (element)
                    (destructuring-bind (name . contents) element
                      (cons name (if (w-storage-node-p contents)
                                     (w-storage-copy contents)
                                     (let ((bytes (subseq (w-stream-store/bytes contents) 0 (w-stream-store/size contents))))
                                       (make-w-stream-store bytes (length bytes) 0 nil))))))
                  (w-storage-node/elements node)))
    copy))

(defun w-storage-order (elements)
  "ELEMENTS in a compound file's order, as EnumElements gives them: shorter names first, then by their upper case."
  (sort (copy-list elements)
        (lambda (left right)
          (let ((a (car left)) (b (car right)))
            (if (/= (length a) (length b)) (< (length a) (length b)) (string< (string-upcase a) (string-upcase b)))))))

(defun w-put-statstg (address name type size mode &optional (clsid nil) (state-bits 0))
  "Write a STATSTG at ADDRESS: NAME (a new CoTaskMemAlloc string, or none), TYPE (1 storage, 2 stream), SIZE, MODE,
CLSID (16 bytes) and STATE-BITS; no times."
  (w-write address (w-byte-array 80))
  (when name
    (let ((octets (w-wide-octets name)))
      (let ((copy (w-allocate (length octets))))
        (w-write copy octets)
        (w-put-u64 address copy))))
  (w-put-u32 (+ address 8) type)
  (w-put-u64 (+ address 16) size)
  (w-put-u32 (+ address 48) mode)
  (when clsid (w-write (+ address 56) clsid))
  (w-put-u32 (+ address 72) state-bits))

(defun w-storage-stat-of (name contents)
  "What EnumElements says of the element NAME, CONTENTS: (name type size clsid state-bits)."
  (if (w-storage-node-p contents)
      (list name 1 0 (w-storage-node/clsid contents) (w-storage-node/state-bits contents))
      (list name 2 (w-stream-store/size contents) nil 0)))

(defun w-storage-name-ok? (name)
  "Whether NAME can name a storage's element: 1 to 31 characters, none of ! : / \\."
  (and (< 0 (length name) 32) (notany (lambda (c) (find c "!:/\\")) name)))

(defun w-storage-make (this name mode out kind)
  "CreateStream or CreateStorage (KIND :stream or :storage) of the storage THIS: the element NAME made, or emptied
and remade with STGM_CREATE (MODE bit #x1000), and opened at OUT."
  (let* ((storage (w-storage-of this)) (node (w-storage/node storage)))
    (cond ((zerop out) #x80030009)                                                  ; STG_E_INVALIDPOINTER
          ((not (w-storage-name-ok? name)) (w-put-u64 out 0) #x800300FC)          ; STG_E_INVALIDNAME
          ((and (w-storage-element node name) (not (logtest mode #x1000)))
           (w-put-u64 out 0) #x80030050)                                            ; STG_E_FILEALREADYEXISTS
          (t (let ((old (w-storage-element node name))
                   (contents (if (eq kind :stream) (make-w-stream-store (w-byte-array 0) 0 0 nil) (make-w-storage-node))))
               (if old
                   (setf (car old) name (cdr old) contents)
                   (setf (w-storage-node/elements node) (append (w-storage-node/elements node) (list (cons name contents)))))
               (w-put-u64 out (w-com/address (w-storage-open-element name contents mode)))
               0)))))

(defun w-storage-open-element (name contents mode)
  "A new DJOS COM object opening the element NAME, CONTENTS (a stream or a storage), with MODE."
  (if (w-storage-node-p contents)
      (w-storage-new contents name mode)
      (let ((com (w-stream-new nil 0 nil contents)))
        (incf (w-stream-store/open contents))
        (setf (w-stream/name (w-com/state com)) name (w-stream/mode (w-com/state com)) mode)
        com)))

(define-win32 w-storage-create-stream ("ole32.dll" "DjosStorageCreateStream") (this (name :wide) (mode :uint) nil nil out)
  "IStorage::CreateStream: a new stream NAME (W-STORAGE-MAKE)."
  (w-storage-make this name mode out :stream))

(define-win32 w-storage-create-storage ("ole32.dll" "DjosStorageCreateStorage") (this (name :wide) (mode :uint) nil nil out)
  "IStorage::CreateStorage: a new storage NAME (W-STORAGE-MAKE)."
  (w-storage-make this name mode out :storage))

(defun w-storage-open (this name mode out kind)
  "OpenStream or OpenStorage (KIND :stream or :storage) of the storage THIS: its element NAME, opened at OUT with
MODE; STG_E_FILENOTFOUND when it has no such element of that kind."
  (let ((element (w-storage-element (w-storage/node (w-storage-of this)) name)))
    (cond ((zerop out) #x80030009)
          ((or (null element) (not (eq (w-storage-node-p (cdr element)) (eq kind :storage))))
           (w-put-u64 out 0) #x80030002)
          (t (w-put-u64 out (w-com/address (w-storage-open-element (car element) (cdr element) mode))) 0))))

(define-win32 w-storage-open-stream ("ole32.dll" "DjosStorageOpenStream") (this (name :wide) nil (mode :uint) nil out)
  "IStorage::OpenStream: the stream NAME (W-STORAGE-OPEN)."
  (w-storage-open this name mode out :stream))

(define-win32 w-storage-open-storage ("ole32.dll" "DjosStorageOpenStorage") (this (name :wide) nil (mode :uint) nil nil out)
  "IStorage::OpenStorage: the storage NAME (W-STORAGE-OPEN)."
  (w-storage-open this name mode out :storage))

(defun w-storage-write-into (node target)
  "Copy the storage NODE's elements, class and state bits into the IStorage TARGET: a DJOS storage directly, any
other through its methods (CreateStream and Write, CreateStorage, SetClass, SetStateBits).  S_OK or the first
failure."
  (let ((mine (w-storage-of target)))
    (if mine
        (let ((into (w-storage/node mine)) (copy (w-storage-copy node)))
          (dolist (element (w-storage-node/elements copy))
            (let ((old (w-storage-element into (car element))))
              (if old
                  (setf (cdr old) (cdr element))
                  (setf (w-storage-node/elements into) (append (w-storage-node/elements into) (list element))))))
          (setf (w-storage-node/clsid into) (w-storage-node/clsid copy) (w-storage-node/state-bits into) (w-storage-node/state-bits copy))
          0)
        (let ((cells (w-allocate 64 t)))
          (unwind-protect
               (progn
                 (w-write cells (w-storage-node/clsid node))
                 (w-com-call target 15 cells)                                       ; SetClass
                 (w-com-call target 16 (w-storage-node/state-bits node) #xFFFFFFFF) ; SetStateBits
                 (dolist (element (w-storage-node/elements node) 0)
                   (destructuring-bind (name . contents) element
                     (let* ((text (w-allocate (* 2 (1+ (length name)))))
                            (result (progn (w-put-wstring text name)
                                           (w-com-call target (if (w-storage-node-p contents) 5 3) text #x1012 0 0 cells))))
                       (w-free text)
                       (when (logbitp 31 result) (return result))
                       (let ((opened (w-u64 cells)))
                         (setq result
                               (if (w-storage-node-p contents)
                                   (w-storage-write-into contents opened)
                                   (let* ((size (w-stream-store/size contents)) (buffer (w-allocate (max size 1))))
                                     (w-write buffer (w-stream-store/bytes contents) 0 size)
                                     (prog1 (w-com-call opened 4 buffer size 0) (w-free buffer)))))
                         (w-com-call opened 2)
                         (when (logbitp 31 result) (return result)))))))
            (w-free cells))))))

(define-win32 w-storage-copy-to ("ole32.dll" :callback "DjosStorageCopyTo") (this (count :uint) nil nil target)
  "IStorage::CopyTo: everything in this storage into the IStorage TARGET (W-STORAGE-WRITE-INTO); exclusions are
not read (COUNT must be 0, else STG_E_INVALIDPARAMETER)."
  (if (/= count 0) #x80030057 (w-storage-write-into (w-storage/node (w-storage-of this)) target)))

(define-win32 w-storage-move-element-to ("ole32.dll" :callback "DjosStorageMoveElementTo")
    (this (name :wide) target (new-name :wide) (flags :uint))
  "IStorage::MoveElementTo: the element NAME copied into the IStorage TARGET as NEW-NAME, then, unless FLAGS is
STGMOVE_COPY (1), removed here."
  (let* ((node (w-storage/node (w-storage-of this))) (element (w-storage-element node name)))
    (if (null element)
        #x80030002
        (let ((holder (make-w-storage-node)))
          (setf (w-storage-node/elements holder) (list (cons new-name (cdr element))))
          (let ((result (w-storage-write-into holder target)))
            (when (and (not (logbitp 31 result)) (/= flags 1))
              (setf (w-storage-node/elements node) (remove element (w-storage-node/elements node))))
            result)))))

(define-win32 w-storage-enum-elements ("ole32.dll" "DjosStorageEnumElements") (this nil nil nil out)
  "IStorage::EnumElements: an IEnumSTATSTG of the elements now, in a compound file's order (W-STORAGE-ORDER)."
  (let ((stats (mapcar (lambda (e) (w-storage-stat-of (car e) (cdr e)))
                       (w-storage-order (w-storage-node/elements (w-storage/node (w-storage-of this)))))))
    (w-put-u64 out (w-com/address (w-com-new :stat-enumerator (cons stats stats))))
    0))

(define-win32 w-storage-destroy-element ("ole32.dll" "DjosStorageDestroyElement") (this (name :wide))
  "IStorage::DestroyElement: the element NAME removed; STG_E_FILENOTFOUND."
  (let* ((node (w-storage/node (w-storage-of this))) (element (w-storage-element node name)))
    (if element (progn (setf (w-storage-node/elements node) (remove element (w-storage-node/elements node))) 0) #x80030002)))

(define-win32 w-storage-rename-element ("ole32.dll" "DjosStorageRenameElement") (this (old :wide) (new :wide))
  "IStorage::RenameElement: OLD named NEW; STG_E_FILENOTFOUND, STG_E_FILEALREADYEXISTS, STG_E_INVALIDNAME."
  (let ((node (w-storage/node (w-storage-of this))))
    (let ((element (w-storage-element node old)))
      (cond ((null element) #x80030002)
            ((not (w-storage-name-ok? new)) #x800300FC)
            ((w-storage-element node new) #x80030050)
            (t (setf (car element) new) 0)))))

(define-win32 w-storage-set-class ("ole32.dll" "DjosStorageSetClass") (this clsid)
  "IStorage::SetClass: the storage's CLSID: S_OK."
  (setf (w-storage-node/clsid (w-storage/node (w-storage-of this))) (w-read clsid 16))
  0)

(define-win32 w-storage-set-state-bits ("ole32.dll" "DjosStorageSetStateBits") (this (bits :uint) (mask :uint))
  "IStorage::SetStateBits: the bits of MASK set from BITS: S_OK."
  (let ((node (w-storage/node (w-storage-of this))))
    (setf (w-storage-node/state-bits node) (logior (logand (w-storage-node/state-bits node) (lognot mask)) (logand bits mask)))
    0))

(define-win32 w-storage-stat ("ole32.dll" "DjosStorageStat") (this statstg (flag :uint))
  "IStorage::Stat: a STATSTG at STATSTG: STGTY_STORAGE, the mode it was opened with, its class and state bits, and
its name unless FLAG is STATFLAG_NONAME (a root made in memory has none): S_OK."
  (let* ((storage (w-storage-of this)) (node (w-storage/node storage)))
    (w-put-statstg statstg (and (/= flag 1) (w-storage/name storage)) 1 0 (w-storage/mode storage)
                   (w-storage-node/clsid node) (w-storage-node/state-bits node))
    0))

(define-win32 w-stat-enumerator-next ("ole32.dll" "DjosEnumStatNext") (this (count :uint) array fetched)
  "IEnumSTATSTG::Next: up to COUNT STATSTGs into ARRAY (names CoTaskMemAlloc'd), how many at FETCHED; S_OK when
all, else S_FALSE."
  (let ((state (w-com/state (w-com-of this))) (n 0))
    (do () ((or (>= n count) (null (cdr state))))
      (destructuring-bind (name type size clsid state-bits) (pop (cdr state))
        (w-put-statstg (+ array (* 80 n)) name type size 0 clsid state-bits))
      (incf n))
    (unless (zerop fetched) (w-put-u32 fetched n))
    (if (= n count) 0 1)))

(define-win32 w-stat-enumerator-skip ("ole32.dll" "DjosEnumStatSkip") (this (count :uint))
  "IEnumSTATSTG::Skip: S_OK, or S_FALSE when fewer than COUNT were left."
  (let ((state (w-com/state (w-com-of this))))
    (dotimes (k count 0) (unless (cdr state) (return 1)) (pop (cdr state)))))

(define-win32 w-stat-enumerator-reset ("ole32.dll" "DjosEnumStatReset") (this)
  "IEnumSTATSTG::Reset: S_OK."
  (let ((state (w-com/state (w-com-of this)))) (setf (cdr state) (car state)) 0))

(define-win32 w-stat-enumerator-clone ("ole32.dll" "DjosEnumStatClone") (this out)
  "IEnumSTATSTG::Clone: S_OK."
  (let ((state (w-com/state (w-com-of this))))
    (w-put-u64 out (w-com/address (w-com-new :stat-enumerator (cons (car state) (cdr state)))))
    0))

(define-win32 w-stg-create-docfile ("ole32.dll" "StgCreateDocfile") ((name :wide) (mode :uint) nil out)
  "A new root storage at OUT: in memory for a NULL NAME (a temporary docfile); STG_E_INVALIDFUNCTION for a named one,
DJOS not writing compound files."
  (cond ((zerop out) #x80030009)
        (name (w-put-u64 out 0) #x80030001)
        (t (w-put-u64 out (w-com/address (w-storage-new (make-w-storage-node) nil mode))) 0)))

(define-win32 w-stg-create-docfile-on-ilockbytes ("ole32.dll" "StgCreateDocfileOnILockBytes") (bytes (mode :uint) nil out)
  "A new root storage at OUT on the ILockBytes BYTES: kept in memory, the bytes left as they are (DJOS writes no
compound file).  S_OK."
  (declare (ignore bytes))
  (if (zerop out) #x80030009 (progn (w-put-u64 out (w-com/address (w-storage-new (make-w-storage-node) nil mode))) 0)))

(define-win32 w-stg-open-storage ("ole32.dll" "StgOpenStorage" "StgOpenStorageOnILockBytes") (nil nil nil nil nil out)
  "A compound file opened: STG_E_FILENOTFOUND, DJOS reading none."
  (unless (zerop out) (w-put-u64 out 0))
  #x80030002)

(define-win32 w-write-class-stg ("ole32.dll" :callback "WriteClassStg") (storage clsid)
  "The IStorage STORAGE's class set to CLSID (its SetClass)."
  (w-com-call storage 15 clsid))

(define-win32 w-read-class-stg ("ole32.dll" :callback "ReadClassStg") (storage out)
  "The IStorage STORAGE's class at OUT (its Stat)."
  (let ((cells (w-allocate 80 t)))
    (prog1 (let ((result (w-com-call storage 17 cells 1)))
             (unless (logbitp 31 result) (w-write out (w-read (+ cells 56) 16)))
             result)
      (w-free cells))))

(define-win32 w-create-ilockbytes-on-hglobal ("ole32.dll" "CreateILockBytesOnHGlobal") (hglobal (delete :int) out)
  "An ILockBytes at OUT of the HGLOBAL's bytes (NULL: none yet), freed with it when DELETE.  S_OK."
  (if (zerop out)
      #x80070057
      (progn (w-put-u64 out (w-com/address
                             (w-com-new :lock-bytes (make-w-stream-store (if (zerop hglobal) (w-byte-array 0) (w-global-octets hglobal))
                                                                          0 hglobal (/= delete 0)))))
             0)))

(defun w-lock-bytes-of (this)
  "The W-STREAM-STORE of the DJOS ILockBytes THIS."
  (w-com/state (w-com-of this)))

(define-win32 w-lock-bytes-read-at ("ole32.dll" "DjosLockBytesReadAt") (this offset buffer (count :uint) done)
  "ILockBytes::ReadAt: up to COUNT bytes from OFFSET into BUFFER, how many at DONE: S_OK."
  (let* ((store (w-lock-bytes-of this)) (start (min offset (w-stream-store/size store)))
         (n (min count (- (w-stream-store/size store) start))))
    (when (plusp n) (w-write buffer (w-stream-store/bytes store) start (+ start n)))
    (unless (zerop done) (w-put-u32 done n))
    0))

(define-win32 w-lock-bytes-write-at ("ole32.dll" "DjosLockBytesWriteAt") (this offset buffer (count :uint) done)
  "ILockBytes::WriteAt: COUNT bytes from BUFFER at OFFSET, how many at DONE: S_OK."
  (let ((stream (make-w-stream (w-lock-bytes-of this))))
    (setf (w-stream/position stream) offset)
    (w-stream-put stream (w-read buffer count))
    (unless (zerop done) (w-put-u32 done count))
    0))

(define-win32 w-lock-bytes-set-size ("ole32.dll" "DjosLockBytesSetSize") (this size)
  "ILockBytes::SetSize: S_OK."
  (let ((store (w-lock-bytes-of this)))
    (w-stream-ensure store size)
    (when (> size (w-stream-store/size store)) (fill (w-stream-store/bytes store) 0 :start (w-stream-store/size store) :end size))
    (setf (w-stream-store/size store) size)
    0))

(define-win32 w-lock-bytes-stat ("ole32.dll" "DjosLockBytesStat") (this statstg nil)
  "ILockBytes::Stat: STGTY_LOCKBYTES (3) and its size: S_OK."
  (w-put-statstg statstg nil 3 (w-stream-store/size (w-lock-bytes-of this)) 2)
  0)

(define-win32 w-get-hglobal-from-ilockbytes ("ole32.dll" "GetHGlobalFromILockBytes") (bytes out)
  "The HGLOBAL of the ILockBytes CreateILockBytesOnHGlobal made, holding its bytes now, at OUT (as
GetHGlobalFromStream).  S_OK, E_INVALIDARG."
  (let ((com (w-com-of bytes)))
    (if (or (null com) (not (eq (w-com/kind com) :lock-bytes)) (zerop out))
        #x80070057
        (let* ((store (w-com/state com)) (size (w-stream-store/size store)) (hglobal (w-stream-store/hglobal store)))
          (when (or (zerop hglobal) (< (or (gethash hglobal (win32/blocks *w*)) 0) size))
            (setq hglobal (w-allocate (max size 1)))
            (setf (w-stream-store/hglobal store) hglobal))
          (w-write hglobal (w-stream-store/bytes store) 0 size)
          (setf (gethash hglobal (win32/global-sizes *w*)) size)
          (w-put-u64 out hglobal)
          0))))

;;; ---- media as values (D165): what a STGMEDIUM holds, independent of the program, to move it between programs

(defstruct (w-file-medium (:conc-name w-file-medium/) (:constructor make-w-file-medium (name)) (:copier nil))
  "A TYMED_FILE medium's file, by its Windows NAME (D165); the file is the receiver's to delete."
  (name nil :read-only t))

(defun w-storage-snapshot (storage)
  "The contents of the IStorage STORAGE of the current program as a new W-STORAGE-NODE: a DJOS storage's copied, any
other's read through its methods (Stat, EnumElements, OpenStream, OpenStorage)."
  (let ((mine (w-storage-of storage)))
    (if mine
        (w-storage-copy (w-storage/node mine))
        (let ((node (make-w-storage-node)) (cells (w-allocate 128 t)))
          (unwind-protect
               (progn
                 (unless (logbitp 31 (w-com-call storage 17 cells 1))               ; Stat
                   (setf (w-storage-node/clsid node) (w-read (+ cells 56) 16)
                         (w-storage-node/state-bits node) (w-u32 (+ cells 72))))
                 (unless (logbitp 31 (w-com-call storage 11 0 0 0 (+ cells 96))) ; EnumElements
                   (let ((enumerator (w-u64 (+ cells 96))))
                     (let next ()
                       (w-put-u32 (+ cells 104) 0)
                       (when (and (= (w-com-call enumerator 3 1 cells (+ cells 104)) 0) (= (w-u32 (+ cells 104)) 1))
                         (let* ((name-address (w-u64 cells)) (name (w-wstring name-address)) (type (w-u32 (+ cells 8))))
                           (w-free name-address)
                           (when (member type '(1 2))
                            (let ((text (w-allocate (* 2 (1+ (length name))))))
                             (w-put-wstring text name)
                             (w-put-u64 (+ cells 112) 0)
                             (if (= type 1)
                                 (w-com-call storage 6 text 0 #x10 0 0 (+ cells 112))      ; OpenStorage
                                 (w-com-call storage 4 text 0 #x10 0 (+ cells 112)))       ; OpenStream
                             (w-free text)
                             (let ((opened (w-u64 (+ cells 112))))
                               (when (/= opened 0)
                                 (let ((contents (if (= type 1)
                                                     (w-storage-snapshot opened)
                                                     (let ((bytes (w-stream-octets opened)))
                                                       (make-w-stream-store bytes (length bytes) 0 nil)))))
                                   (setf (w-storage-node/elements node) (append (w-storage-node/elements node) (list (cons name contents)))))
                                 (w-com-call opened 2))))))
                         (next)))
                     (w-com-call enumerator 2))))
            (w-free cells))
          node))))

(defun w-medium-take (medium)
  "Take what the STGMEDIUM at MEDIUM of the current program holds, as a value of no program's: (values tymed value),
VALUE the bytes (TYMED_HGLOBAL, TYMED_ISTREAM), a copy of the W-BITMAP (TYMED_GDI), a W-FILE-MEDIUM (TYMED_FILE: the
file not deleted, its name freed, the receiver now owning it) or a W-STORAGE-NODE (TYMED_ISTORAGE); the medium
released.  NIL for an empty medium or another TYMED."
  (let* ((tymed (w-u32 medium)) (handle (w-u64 (+ medium 8))) (owner (w-u64 (+ medium 16)))
         (value (and (/= handle 0)
                     (case tymed
                       (1 (w-global-octets handle))
                       (4 (w-stream-octets handle))
                       (16 (let ((bitmap (w-object handle)))
                             (and (w-bitmap? bitmap)
                                  (make-w-bitmap (w-bitmap/width bitmap) (w-bitmap/height bitmap)
                                                 (copy-seq (w-bitmap/pixels bitmap)) (w-bitmap/bits bitmap)))))
                       (2 (make-w-file-medium (w-wstring handle)))
                       (8 (w-storage-snapshot handle))))))
    (if (= tymed 2)
        (progn (when (/= handle 0) (w-free handle)) (when (/= owner 0) (w-com-call owner 2)))
        (w-release-medium medium))
    (values (and value tymed) value)))

;;; ---- another program's IDataObject (D164): a proxy whose calls that program's Lisp thread makes

(defun w-data-object-fetch (data formatetc)
  "In the program whose IDataObject DATA is: GetData of the FORMATETC's bytes FORMATETC (no target device), the
medium taken as a value (W-MEDIUM-TAKE, D165); (hresult tymed value)."
  (let ((cells (w-allocate 64 t)))
    (unwind-protect
         (progn (w-write cells formatetc)
                (w-put-u64 (+ cells 8) 0)
                (let ((result (w-com-call data 3 cells (+ cells 32))))
                  (if (logbitp 31 result)
                      (list result 0 nil)
                      (multiple-value-bind (tymed value) (w-medium-take (+ cells 32))
                        (if value (list result tymed value) (list #x80040069 0 nil))))))
      (w-free cells))))

(defun w-data-object-query (data formatetc)
  "In the program whose IDataObject DATA is: QueryGetData of the FORMATETC's bytes FORMATETC."
  (let ((cell (w-allocate 32 t)))
    (unwind-protect (progn (w-write cell formatetc) (w-put-u64 (+ cell 8) 0) (w-com-call data 5 cell))
      (w-free cell))))

(defun w-data-object-formats (data)
  "In the program whose IDataObject DATA is: the formats its EnumFormatEtc gives, (format . tymed) each, or NIL."
  (let ((cells (w-allocate 48 t)) (formats '()))
    (unwind-protect
         (unless (logbitp 31 (w-com-call data 8 1 cells))                          ; EnumFormatEtc(DATADIR_GET)
           (let ((enumerator (w-u64 cells)))
             (let next ()
               (w-put-u32 cells 0)
               (when (and (= (w-com-call enumerator 3 1 (+ cells 8) cells) 0) (= (w-u32 cells) 1))
                 (push (cons (logand (w-u32 (+ cells 8)) #xFFFF) (w-u32 (+ cells 32))) formats)
                 (next)))
             (w-com-call enumerator 2)))
      (w-free cells))
    (nreverse formats)))

(defun w-proxies ()
  "The current program's proxies of other programs' IDataObjects: the W-COM by (gui . address)."
  (let ((objects (win32/com-objects *w*)))
    (or (gethash :proxies objects) (setf (gethash :proxies objects) (make-hash-table :test 'equal)))))

(defun w-proxy-for (gui data)
  "In the current program, the proxy of the IDataObject DATA of the program whose GUI state is GUI: made (holding a
reference of DATA's, AddRef'd there) on first use, and held until W-PROXY-LET-GO."
  (let ((key (cons gui data)))
    (or (gethash key (w-proxies))
        (progn (w-ask gui (lambda () (w-com-call data 1)) :wait? nil)              ; AddRef, there
               (setf (gethash key (w-proxies)) (w-com-new :proxy-data-object key))))))

(defun w-proxy-let-go (gui data)
  "Let go of the current program's hold on its proxy of GUI's program's IDataObject DATA (the drag is over)."
  (let ((com (gethash (cons gui data) (w-proxies))))
    (when com
      (remhash (cons gui data) (w-proxies))
      (w-com-unref com))))

(defun w-proxy-ask (this function)
  "Call FUNCTION with the proxy THIS stands for, (gui . IDataObject), and give its answer: what FUNCTION gives that
program's Lisp thread to do (W-ASK) gives; NIL when that program ended."
  (let ((com (w-com-of this)))
    (and com (eq (w-com/kind com) :proxy-data-object)
         (destructuring-bind (gui . data) (w-com/state com)
           (let ((answer (w-ask gui (funcall function data)))) (and (not (eql answer 0)) answer))))))

(define-win32 w-proxy-get-data ("ole32.dll" :callback "DjosProxyGetData") (this formatetc medium)
  "IDataObject::GetData of another program's data object: its GetData there, the bytes brought here into a new
HGLOBAL or stream (as the FORMATETC allows) in the STGMEDIUM at MEDIUM; E_FAIL when that program ended."
  (let* ((octets (w-read formatetc 32)) (tymeds (w-u32 (+ formatetc 24)))
         (answer (w-proxy-ask this (lambda (data) (lambda () (w-data-object-fetch data octets))))))
    (if (null answer)
        #x80004005
        (destructuring-bind (result tymed bytes) answer
          (declare (ignore tymed))
          (if (logbitp 31 result) result (w-fill-medium medium bytes tymeds))))))

(define-win32 w-proxy-query-get-data ("ole32.dll" :callback "DjosProxyQueryGetData") (this formatetc)
  "IDataObject::QueryGetData of another program's data object, asked there."
  (let ((octets (w-read formatetc 32)))
    (first (or (w-proxy-ask this (lambda (data) (lambda () (list (w-data-object-query data octets))))) '(#x80004005)))))

(define-win32 w-proxy-enum-format-etc ("ole32.dll" :callback "DjosProxyEnumFormatEtc") (this (direction :uint) out)
  "IDataObject::EnumFormatEtc of another program's data object: an IEnumFORMATETC here of the formats its own gives
there (DATADIR_GET only)."
  (if (/= direction 1)
      #x80004001
      (let ((formats (w-proxy-ask this (lambda (data) (lambda () (list (w-data-object-formats data)))))))
        (if (null formats)
            #x80004005
            (let ((formats (first formats)))
              (w-put-u64 out (w-com/address (w-com-new :format-enumerator (cons formats formats))))
              0)))))

;;; ---- COM's classes: the Shell's drag and drop helper (D163)

(define-win32 w-co-create-instance ("ole32.dll" "CoCreateInstance") (clsid nil nil iid out)
  "A new object of the class CLSID, through its interface IID, at OUT: DJOS has the Shell's drag and drop helper
(CLSID_DragDropHelper: IDragSourceHelper and IDropTargetHelper); REGDB_E_CLASSNOTREG for any other."
  (cond ((zerop out) #x80004003)
        ((string= (w-guid clsid) "4657278A-411B-11D2-839A-00C04FD918D0")
         (let* ((com (w-com-new :drag-helper)) (result (w-com-query com (w-guid iid) out)))
           (decf (w-com/refs com))
           (when (logbitp 31 result) (w-free (w-com/address com)))
           result))
        (t (w-put-u64 out 0) #x80040154)))

(define-win32 w-co-task-mem-alloc ("ole32.dll" "CoTaskMemAlloc") (size)
  "COM's task memory: a block of the program's heap." (w-allocate size))
(define-win32 w-co-task-mem-free ("ole32.dll" "CoTaskMemFree") (address)
  "Free CoTaskMemAlloc's block." (w-free address) 0)

(defvar *w-drag-images* (make-hash-table :test 'equal)
  "The drag images IDragSourceHelper made, of every program (D164: a drag goes from one to another): the image (as
DRAW-OVERLAY takes it, hotspot last) by (process . IDataObject address).")
(defvar *w-drag-images-lock* (make-mutex :name "win32 drag images") "Guards *W-DRAG-IMAGES*.")

(defun w-drag-image (data)
  "The drag image of the current program's IDataObject DATA, or, for a proxy of another program's object (D164),
that object's; NIL when there is none."
  (let* ((com (w-com-of data))
         (key (if (and com (eq (w-com/kind com) :proxy-data-object))
                  (destructuring-bind (gui . object) (w-com/state com) (cons (w-gui/process gui) object))
                  (cons *w-process* data))))
    (call-with-mutex *w-drag-images-lock* (lambda () (gethash key *w-drag-images*)))))

(defun w-set-drag-image (data image)
  "Make IMAGE the drag image of the current program's IDataObject DATA, forgetting those of programs that ended."
  (call-with-mutex *w-drag-images-lock*
    (lambda ()
      (let ((ended '()))
        (maphash (lambda (key value) (declare (ignore value)) (when (w-clipboard-ended? (car key)) (push key ended)))
                 *w-drag-images*)
        (dolist (key ended) (remhash key *w-drag-images*)))
      (setf (gethash (cons *w-process* data) *w-drag-images*) image))))

(defun w-bitmap-drag-image (bitmap x y key)
  "The drag image (as DRAW-OVERLAY takes it) of BITMAP, its hotspot at X, Y: a COLORREF KEY's pixels clear (CLR_NONE
#xFFFFFFFF: the bitmap's own alpha, all opaque when it has none)."
  (let* ((width (w-bitmap/width bitmap)) (height (w-bitmap/height bitmap)) (n (* width height))
         (source (w-octet-vector (w-bitmap/pixels bitmap)))
         (pixels (w-new-octets (* 4 n))) (alpha (w-new-octets n)) (key (ldb (byte 32 0) key))
         (any-alpha? (and (= key #xFFFFFFFF) (dotimes (k n nil) (when (plusp (%octet-ref source (+ (* 4 k) 3))) (return t))))))
    (dotimes (k (* 4 n)) (%octet-set pixels k (%octet-ref source k)))
    (dotimes (k n)
      (let ((pixel (logior (%octet-ref source (* 4 k)) (ash (%octet-ref source (+ (* 4 k) 1)) 8)
                           (ash (%octet-ref source (+ (* 4 k) 2)) 16))))
        (%octet-set alpha k (cond ((/= key #xFFFFFFFF) (if (= (w-pixel-colorref pixel) (ldb (byte 24 0) key)) 0 255))
                                  (any-alpha? (%octet-ref source (+ (* 4 k) 3)))
                                  (t 255)))))
    (list width height pixels alpha x y)))

(defun w-drag-source-from-bitmap (shdragimage data)
  "IDragSourceHelper::InitializeFromBitmap: the SHDRAGIMAGE at SHDRAGIMAGE (its bitmap now the system's) becomes the
drag image of the IDataObject DATA."
  (let ((bitmap (w-object (w-u64 (+ shdragimage 16)))))
    (if (not (w-bitmap? bitmap))
        #x80070057
        (progn (w-set-drag-image data (w-bitmap-drag-image bitmap (w-s32 (w-u32 (+ shdragimage 8)))
                                                           (w-s32 (w-u32 (+ shdragimage 12))) (w-u32 (+ shdragimage 24))))
               (remhash (w-u64 (+ shdragimage 16)) (w-gui/handles (current-w-gui)))
               0))))

(define-win32 w-drag-source-initialize-from-bitmap ("ole32.dll" "DjosDragSourceFromBitmap") (this shdragimage data)
  "IDragSourceHelper::InitializeFromBitmap (W-DRAG-SOURCE-FROM-BITMAP)."
  (declare (ignore this))
  (w-drag-source-from-bitmap shdragimage data))

(define-win32 w-drag-source-initialize-from-window ("ole32.dll" :callback "DjosDragSourceFromWindow") (this hwnd point data)
  "IDragSourceHelper::InitializeFromWindow: a list view's drag image is its first selected item; any other window
is asked for one (the registered message ShellGetDragImage with a SHDRAGIMAGE).  The hotspot at POINT within the
image (NULL: its middle).  E_FAIL when there is none."
  (declare (ignore this))
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (flet ((hotspot (image)
             (destructuring-bind (width height pixels alpha &rest more) image
               (declare (ignore more))
               (if (zerop point)
                   (list width height pixels alpha (floor width 2) (floor height 2))
                   (list width height pixels alpha (w-s32 (w-u32 point)) (w-s32 (w-u32 (+ point 4))))))))
      (cond ((and control (eq (w-control/kind control) :listview) (w-listview-selected control))
             (let* ((handle (w-listview-drag-image control (first (w-listview-selected control)) 0))
                    (list (w-image-list-of handle)) (icon (aref (w-image-list/images list) 0)))
               (remhash handle (w-gui/handles (current-w-gui)))
               (w-set-drag-image data (hotspot (list (w-icon/width icon) (w-icon/height icon) (w-octet-vector (w-icon/pixels icon))
                                                     (w-octet-vector (w-icon/alpha icon)) 0 0)))
               0))
            (window
             (let ((shdragimage (w-allocate 32 t)))
               (unwind-protect
                    (if (and (/= (w-send window (w-atom "ShellGetDragImage") 0 shdragimage) 0)
                             (= (w-drag-source-from-bitmap shdragimage data) 0))
                        (progn (unless (zerop point)
                                 (w-set-drag-image data (hotspot (w-drag-image data))))
                               0)
                        #x80004005)
                 (w-free shdragimage))))
            (t #x80004005)))))

(defun w-drop-helper-show (image x y)
  "Show the drag image IMAGE with its hotspot at the screen point X, Y, translucent; NIL IMAGE: take it away."
  (if image
      (set-canvas-drag (w-screen) x y image +w-drag-opacity+)
      (when *w-screen* (set-canvas-drag *w-screen* 0 0 nil))))

(defun w-drop-helper-state ()
  "The current program's drop target helper state: a list (image x y shown?), the image the drag's data object
has."
  (let ((objects (win32/com-objects *w*)))
    (or (gethash :drop-helper objects) (setf (gethash :drop-helper objects) (list nil 0 0 t)))))

(defun w-drop-helper-move (point)
  "Move the drop target helper's image to the screen POINT (a POINT's address) and show it unless hidden."
  (let ((state (w-drop-helper-state)))
    (setf (second state) (w-s32 (w-u32 point)) (third state) (w-s32 (w-u32 (+ point 4))))
    (w-drop-helper-show (and (fourth state) (first state)) (second state) (third state))
    0))

(define-win32 w-drop-target-helper-drag-enter ("ole32.dll" "DjosDropTargetDragEnter") (this nil data point nil)
  "IDropTargetHelper::DragEnter: the drag image of the IDataObject DATA (IDragSourceHelper's; D164: of another
program's, through its proxy) shows at POINT."
  (declare (ignore this))
  (setf (first (w-drop-helper-state)) (w-drag-image data))
  (w-drop-helper-move point))

(define-win32 w-drop-target-helper-drag-over ("ole32.dll" "DjosDropTargetDragOver") (this point nil)
  "IDropTargetHelper::DragOver: the drag image moves to POINT."
  (declare (ignore this))
  (w-drop-helper-move point))

(define-win32 w-drop-target-helper-drag-leave ("ole32.dll" "DjosDropTargetDragLeave") (this)
  "IDropTargetHelper::DragLeave: the drag image goes."
  (declare (ignore this))
  (setf (first (w-drop-helper-state)) nil)
  (w-drop-helper-show nil 0 0)
  0)

(define-win32 w-drop-target-helper-drop ("ole32.dll" "DjosDropTargetDrop") (this nil nil nil)
  "IDropTargetHelper::Drop: the drag image goes."
  (declare (ignore this))
  (setf (first (w-drop-helper-state)) nil)
  (w-drop-helper-show nil 0 0)
  0)

(define-win32 w-drop-target-helper-show ("ole32.dll" "DjosDropTargetShow") (this (show :int))
  "IDropTargetHelper::Show: hide the drag image (SHOW false), as while the target paints, or show it again."
  (declare (ignore this))
  (let ((state (w-drop-helper-state)))
    (setf (fourth state) (/= show 0))
    (w-drop-helper-show (and (fourth state) (first state)) (second state) (third state))
    0))
