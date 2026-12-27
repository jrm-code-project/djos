;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;;; Graphics (D82): the linear framebuffer, Bochs DISPI mode setting, a back buffer with dirty
;;;; rectangle flushing, and a text terminal drawn with the console's 10x20 font.
;;;;
;;;; - The framebuffer.  FRAMEBUFFER finds the display.
;;;;   - Under QEMU, the Bochs VGA device (PCI 1234:1111, `-vga std`, which OVMF's GOP drives): its
;;;;     BAR 0 is the framebuffer, and its DISPI registers (ports #x1CE/#x1CF) hold the mode and
;;;;     change it (SET-FRAMEBUFFER-MODE).
;;;;   - Elsewhere, Hyper-V generation 2 included, the GOP mode the UEFI stage of a console kernel
;;;;     recorded in the console block (base, size, stride, pixel format).  That mode cannot change
;;;;     after boot: Hyper-V's synthetic video changes modes through its VMBus protocol, which DJOS
;;;;     does not speak.  Its PCI device 1414:5353 exists only in generation 1 VMs, which DJOS, a
;;;;     UEFI application, does not boot in.
;;;;   Pixels are 32 bits, BGRX (#x00RRGGBB in a little-endian word) or RGBX.  RGB makes a pixel in
;;;;   the framebuffer's format.
;;;; - The back buffer.  A CANVAS is an (UNSIGNED-BYTE 8) array in the heap, WIDTH x HEIGHT x 4 bytes.  Drawing
;;;;   (FILL-RECTANGLE, DRAW-PIXEL, DRAW-CHARACTER, DRAW-STRING) writes it and widens its dirty
;;;;   rectangle; FLUSH-CANVAS copies only that rectangle to the framebuffer, a row at a time
;;;;   (%OCTETS-TO-MEMORY), and clears it.  START-CANVAS-FLUSHER flushes every 1/60 s from a thread.
;;;;   A canvas's mutex serializes its drawing and flushing.
;;;; - The terminal.  A TERMINAL is a grid of characters on a canvas: TERMINAL-WRITE-STRING writes,
;;;;   wraps, and scrolls by moving the canvas's rows up.
;;;;
;;;; Mapping.  The framebuffer stays mapped as the boot page tables have it: identity-mapped below
;;;; 4 GiB, write-back.  On QEMU and Hyper-V the framebuffer is guest memory that the host reads, so
;;;; write-back is coherent and the fastest; write-combining (a PAT entry) matters for a real GPU's
;;;; aperture across PCIe, which DJOS does not drive.  A framebuffer above 4 GiB is mapped uncached
;;;; with %MAP-MMIO.

(defvar *framebuffer* nil "The framebuffer FRAMEBUFFER found, once it looked.")

(defstruct (framebuffer (:conc-name framebuffer/) (:predicate framebuffer?)
                        (:constructor make-framebuffer (source address width height pitch format)) (:copier nil))
  "A Bochs or GOP display mode and its pixel memory. Width and height count visible pixels;
pitch is the byte distance between successive scan lines, including any padding."
  (source nil :read-only t)                                ; :BOCHS or :GOP
  (address nil :read-only t)                               ; its physical (and virtual) address
  width height                          ; pixels
  pitch                                 ; bytes from one row to the next
  (format nil :read-only t)                                ; :BGRX or :RGBX
  (pci nil))                            ; (bus device function) of the Bochs device

(defmethod print-object ((fb framebuffer) stream)
  "Print the display source, pixel dimensions, pixel format and hexadecimal framebuffer address."
  (print-unreadable-object (fb stream :type t)
    (format stream "~S ~Dx~D ~S at #x~X" (framebuffer/source fb) (framebuffer/width fb) (framebuffer/height fb)
            (framebuffer/format fb) (framebuffer/address fb))))

(defun gop-framebuffer ()
  "The GOP mode the UEFI stage recorded (a console kernel), as a framebuffer, or NIL."
  (let ((c (console-block)))
    (when (logtest (%word c) 2)
      (make-framebuffer :gop (%word (+ c 8)) (%word (+ c 64)) (%word (+ c 72)) (%word (+ c 16))
                         (if (= (%word (+ c 208)) 1) :bgrx :rgbx)))))

;;; Bochs DISPI

(defun dispi-read (index)
  "Select Bochs DISPI register INDEX and read its 16-bit data port."
  (%io-out16 #x1CE index) (%io-in16 #x1CF))
(defun dispi-write (index value)
  "Select Bochs DISPI register INDEX and write VALUE through its 16-bit data port."
  (%io-out16 #x1CE index) (%io-out16 #x1CF value))

(defun bochs-device ()
  "Find the PCI function for Bochs VGA (1234:1111), or return NIL."
  (find-if (lambda (f) (= (fourth f) #x11111234)) (pci-functions)))

(defun bochs-framebuffer ()
  "QEMU's Bochs VGA device as a framebuffer in its current mode, or NIL without one."
  (let ((device (bochs-device)))
    (when (and device (<= #xB0C0 (dispi-read 0) #xB0CF))
      (destructuring-bind (bus dev function id) device
        (declare (ignore id))
        (let ((fb (make-framebuffer :bochs (pci-bar bus dev function 0) (dispi-read 1) (dispi-read 2)
                                     (* (dispi-read 6) (floor (max 8 (dispi-read 3)) 8)) :bgrx)))
          (setf (framebuffer/pci fb) (list bus dev function))
          fb)))))

(defun framebuffer (&key refresh)
  "The display's framebuffer: the Bochs device's under QEMU, else the GOP mode a console kernel
recorded; NIL when there is neither.  Found once (REFRESH looks again)."
  (when (or refresh (null *framebuffer*))
    (setq *framebuffer* (or (bochs-framebuffer) (gop-framebuffer))))
  *framebuffer*)

(defun bochs-video-memory (fb)
  "Return video memory size in bytes from DISPI's 64 KiB unit count, assuming 16 MiB on older
versions."
  ;; bytes of video memory: DISPI's VIDEO_MEMORY_64K (#xA) from version #xB0C5, else 16 MiB
  (declare (ignore fb))
  (if (>= (dispi-read 0) #xB0C5) (* 65536 (dispi-read #xA)) (* 16 1024 1024)))

(defun set-framebuffer-mode (width height &optional (fb (framebuffer)))
  "Changes the Bochs framebuffer FB to WIDTH x HEIGHT at 32 bits a pixel.  The kernel's text
console stops drawing on it.  Returns FB, updated."
  (unless (and fb (eq (framebuffer/source fb) :bochs))
    (error "Only QEMU's Bochs VGA can change modes; this framebuffer is ~S." fb))
  (unless (and (integerp width) (integerp height) (<= 64 width 4096) (<= 64 height 4096)
               (zerop (mod width 8)))
    (error "Unsupported mode ~Sx~S: 64-4096 each way, the width a multiple of 8." width height))
  (when (> (* width height 4) (bochs-video-memory fb))
    (error "~Dx~D needs ~D bytes; the device has ~D." width height (* width height 4) (bochs-video-memory fb)))
  ;; the kernel's console grid was laid out for the old mode: it stops drawing
  (let ((c (console-block)))
    (%mem-set32 c (logand (%mem-ref32 c) (lognot 2))))
  (dispi-write 4 0)                    ; disabled
  (dispi-write 1 width)
  (dispi-write 2 height)
  (dispi-write 3 32)
  (dispi-write 6 width)                ; virtual width
  (dispi-write 7 height)
  (dispi-write 8 0)
  (dispi-write 9 0)
  (dispi-write 4 #x41)                 ; enabled, linear framebuffer
  (setf (framebuffer/width fb) (dispi-read 1)
        (framebuffer/height fb) (dispi-read 2)
        (framebuffer/pitch fb) (* 4 (dispi-read 6)))
  (when (runlight-on?) (runlight-on fb))
  fb)

(defun framebuffer-memory (fb)
  "Return a writable address for FB's pixels, mapping the framebuffer as MMIO if it extends
beyond the low 4 GiB."
  ;; the address code writes through: identity-mapped below 4 GiB, else mapped uncached
  (let ((address (framebuffer/address fb)) (bytes (* (framebuffer/pitch fb) (framebuffer/height fb))))
    (if (<= (+ address bytes) #x100000000) address (%map-mmio address bytes))))

(defun rgb (red green blue &optional (fb (framebuffer)))
  "A pixel of RED, GREEN and BLUE (0-255) in FB's format."
  (if (and fb (eq (framebuffer/format fb) :rgbx))
      (logior red (ash green 8) (ash blue 16))
      (logior blue (ash green 8) (ash red 16))))

;;; The runlight (D83): the kernel paints it (runlight-routines); this places it

(defun %console-set64 (offset value)
  "Store VALUE as two little-endian doublewords at byte OFFSET in the kernel console block."
  (let ((c (console-block)))
    (%mem-set32 (+ c offset) (ldb (byte 32 0) value))
    (%mem-set32 (+ c offset 4) (ldb (byte 32 32) value))))

(defun runlight-on? ()
  "True when the runlight is shown."
  (/= 0 (%word (+ (console-block) 2048))))

(defun runlight-on (&optional (fb (framebuffer)))
  "Shows the runlight in FB's bottom right corner: a pill the size of a text cell whose letter says what the machine
is doing (a lambda for Lisp, S an interrupt or the scheduler, I a driver's request, G a collection, a dim
lambda idle).  A console kernel shows it from boot on the GOP framebuffer.  Returns FB."
  (unless (and fb (>= (framebuffer/width fb) #.djos-constants:+cell-width+) (>= (framebuffer/height fb) #.djos-constants:+cell-height+))
    (error "No framebuffer to show the runlight on: ~S" fb))
  (%console-set64 2048 0)
  (%console-set64 2056 (+ (framebuffer-memory fb) (* (- (framebuffer/height fb) #.djos-constants:+cell-height+) (framebuffer/pitch fb))
                          (* 4 (- (framebuffer/width fb) #.djos-constants:+cell-width+))))
  (%console-set64 2064 (framebuffer/pitch fb))
  (%console-set64 2072 (if (eq (framebuffer/format fb) :bgrx) 1 0))
  (%console-set64 2080 #xFF)
  (%console-set64 2048 1)
  (%runlight (%runlight 0))             ; paints the running thread's state
  fb)

(defun runlight-off ()
  "Stops painting the runlight (what it last painted stays on the screen)."
  (%console-set64 2048 0)
  nil)

(defun runlight-counts ()
  "How many times the runlight has painted each state since it was turned on: a plist."
  (let ((base (+ (console-block) 2088)))
    (mapcan (lambda (state i) (list state (%word (+ base (* 8 i)))))
            '(:user :system :io :gc :idle) '(0 1 2 3 4))))

;;; Canvases

(defstruct (canvas (:conc-name canvas/) (:predicate canvas?)
                   (:constructor build-canvas (width height pixels data framebuffer)) (:copier nil))
  "A row-major drawing surface with four bytes per pixel. A dirty rectangle bounds the changes
to copy to the optional framebuffer on the next flush.  Drawing's coordinates and the dirty rectangle are the screen's:
X and Y are the point of the canvas's corner, 0 but for a Win32 window's own surface."
  (x 0) (y 0)
  (width nil :read-only t) (height nil :read-only t)
  (pixels nil :read-only t)                                ; an (UNSIGNED-BYTE 8) array, 4 a pixel, row after row
  (data nil :read-only t)                                  ; its octet vector, which the pixel primitives take
  (framebuffer nil :read-only t)                           ; where FLUSH-CANVAS copies to, or NIL
  (dirty nil)                           ; NIL, or (x1 y1 x2 y2), exclusive of x2 and y2
  (mutex (make-mutex :name "canvas") :read-only t)
  (flusher nil)                         ; the flushing thread, while there is one
  (cursor nil)                          ; (x . y) of the mouse pointer drawn over it (D124), or NIL
  (cursor-image nil)                    ; what the pointer looks like (D161): NIL the arrow, :NONE nothing, else
                                        ; (width height pixels alpha hotspot-x hotspot-y), octet vectors
  (drag nil))                           ; an image dragged over it (D161; ImageList_DragEnter), (x y image), or NIL

(defun make-canvas (&key (framebuffer (framebuffer))
                         (width (and framebuffer (framebuffer/width framebuffer)))
                         (height (and framebuffer (framebuffer/height framebuffer))))
  "A back buffer of WIDTH x HEIGHT pixels for FRAMEBUFFER (by default the display's, and its size),
cleared to black."
  (unless (and (integerp width) (integerp height) (plusp width) (plusp height))
    (error "A canvas needs a size: ~S x ~S" width height))
  (let ((pixels (zero-octets (* width height 4))))
    (build-canvas width height pixels (array-header/data pixels) framebuffer)))

(defun mark-dirty (canvas x1 y1 x2 y2)
  "Expand CANVAS's dirty bounds to include the rectangle from X1,Y1 to X2,Y2 exclusive."
  (let ((d (canvas/dirty canvas)))
    (setf (canvas/dirty canvas)
          (if d
              (list (min x1 (first d)) (min y1 (second d)) (max x2 (third d)) (max y2 (fourth d)))
              (list x1 y1 x2 y2)))))

(defvar *canvas-clip* nil
  "NIL, or a rectangle (x1 y1 x2 y2), exclusive at the right and bottom, outside which FILL-RECTANGLE and the glyph
functions draw nothing (D159: a Win32 control drawn piece by piece).")

(defun clip (canvas x y width height)
  "Intersect the requested rectangle with CANVAS and *CANVAS-CLIP*. Return (left top right bottom) with exclusive
upper bounds, or NIL for an empty intersection."
  (let* ((left (canvas/x canvas)) (top (canvas/y canvas))
         (x1 (max left x)) (y1 (max top y))
         (x2 (min (+ left (canvas/width canvas)) (+ x width))) (y2 (min (+ top (canvas/height canvas)) (+ y height)))
         (limit *canvas-clip*))
    (when limit
      (setq x1 (max x1 (first limit)) y1 (max y1 (second limit)) x2 (min x2 (third limit)) y2 (min y2 (fourth limit))))
    (and (< x1 x2) (< y1 y2) (list x1 y1 x2 y2))))

(defmacro with-canvas ((canvas) &body body)
  "Run BODY with CANVAS's mutex held to serialize back-buffer and dirty-region changes."
  `(call-with-mutex (canvas/mutex ,canvas) (lambda () ,@body)))

(defun fill-pixels (canvas x1 y1 x2 y2 color)
  "Paint the already clipped rectangle [X1,X2) by [Y1,Y2) in COLOR and mark it dirty."
  (let ((pixels (canvas/data canvas)) (w (canvas/width canvas)) (left (canvas/x canvas)) (top (canvas/y canvas)))
    (do ((y y1 (+ y 1))) ((>= y y2))
      (%octets-fill32 pixels (* 4 (+ (* (- y top) w) (- x1 left))) (- x2 x1) color))
    (mark-dirty canvas x1 y1 x2 y2)))

(defun fill-rectangle (canvas x y width height color)
  "Fills the rectangle at X, Y (clipped to CANVAS) with the pixel COLOR."
  (let ((clip (clip canvas x y width height)))
    (when clip
      (with-canvas (canvas) (apply #'fill-pixels canvas (append clip (list color))))))
  canvas)

(defun clear-canvas (canvas &optional (color 0))
  "Fill all of CANVAS with COLOR (black by default) and return CANVAS."
  (fill-rectangle canvas (canvas/x canvas) (canvas/y canvas) (canvas/width canvas) (canvas/height canvas) color))

(defun draw-pixel (canvas x y color)
  "Paint COLOR at X,Y if inside the back buffer and return CANVAS."
  (when (and (< -1 (- x (canvas/x canvas)) (canvas/width canvas)) (< -1 (- y (canvas/y canvas)) (canvas/height canvas)))
    (with-canvas (canvas) (fill-pixels canvas x y (1+ x) (1+ y) color)))
  canvas)

(defun canvas-pixel (canvas x y)
  "The pixel at X, Y of CANVAS's back buffer."
  (let ((pixels (canvas/pixels canvas)) (i (* 4 (+ (* (- y (canvas/y canvas)) (canvas/width canvas)) (- x (canvas/x canvas))))))
    (logior (aref pixels i) (ash (aref pixels (+ i 1)) 8) (ash (aref pixels (+ i 2)) 16) (ash (aref pixels (+ i 3)) 24))))

(defun draw-glyph (canvas x y code foreground background window?)
  "Rasterize the glyph of CODE, one or two cells wide, in the two supplied colors, clipping to CANVAS and marking the
visible part dirty.  Its font is the console's, or with WINDOW? the 8x16 one of Win32 windows.  Return its width in pixels."
  (let* ((pixels (canvas/data canvas)) (limit *canvas-clip*)
         (width (if window? 8 #.djos-constants:+cell-width+)) (height (if window? 16 #.djos-constants:+cell-height+))
         (columns (font-columns (if window? *window-font* *console-font*) code))
         (ox (canvas/x canvas)) (oy (canvas/y canvas)) (w (canvas/width canvas))
         (left (if limit (max ox (first limit)) ox)) (top (if limit (max oy (second limit)) oy))
         (right (if limit (min (+ ox w) (third limit)) (+ ox w)))
         (bottom (let ((end (+ oy (canvas/height canvas)))) (if limit (min end (fourth limit)) end))))
    (dotimes (half columns)
      (multiple-value-bind (font glyph shift) (if window?
                                                  (font-cell *window-font* (window-font-address) 16 code (= half 1))
                                                  (console-glyph code (= half 1)))
        (dotimes (row height)
          (let ((py (+ y row)))
            (when (and (<= top py) (< py bottom))
              (let ((bits (cond ((not window?) (console-glyph-row font glyph shift row)) ; 16 bits, the highest leftmost
                                (font (ash (%octet-ref font (+ glyph row)) 8))
                                (t (ash (%mem-ref8 (+ glyph row)) 8)))))
                (dotimes (column width)
                  (let ((px (+ x (* width half) column)))
                    (when (and (<= left px) (< px right))
                      (%octets-fill32 pixels (* 4 (+ (* (- py oy) w) (- px ox))) 1
                                      (if (logbitp (- 15 column) bits) foreground background)))))))))))
    (let ((clip (clip canvas x y (* width columns) height)))
      (when clip (apply #'mark-dirty canvas clip)))
    (* width columns)))

;;; D160: blending, for images with transparency and antialiased text

(defun blend-into (data stride x1 y1 x2 y2 x y width height source alpha color &optional (channels 1))
  "Blend into DATA, the octet vector of a 4-byte-a-pixel surface STRIDE pixels wide, the WIDTH by HEIGHT image at X,
Y, only within X1 Y1 X2 Y2 (exclusive at the right and bottom, inside the surface): a pixel's color is SOURCE's (an
octet vector, 4 bytes a pixel, row after row) or, when SOURCE is NIL, COLOR; its opacity ALPHA's (an octet vector,
a byte a pixel, 0 transparent to 255 opaque) or, when ALPHA is NIL, full.  Each of a pixel's three color bytes is
blended alike, so the surface's byte order does not matter; but with CHANNELS 3 (ClearType's text, D161) ALPHA
has three opacities a pixel, its red, green and blue stripes left to right, for the bytes red, green and blue of a
surface whose bytes are blue, green, red.  Whether anything was drawn."
  (let ((left (max x1 x)) (top (max y1 y)) (right (min x2 (+ x width))) (bottom (min y2 (+ y height))))
    (when (and (< left right) (< top bottom))
      (do ((py top (1+ py))) ((>= py bottom))
        (do ((px left (1+ px))) ((>= px right))
          (let* ((k (+ (* (- py y) width) (- px x)))
                 (a (cond ((null alpha) 255)
                          ((= channels 3) (let ((r (%octet-ref alpha (* 3 k))) (g (%octet-ref alpha (+ (* 3 k) 1)))
                                                (b (%octet-ref alpha (+ (* 3 k) 2))))
                                            (if (= r g b) r -1)))
                          (t (%octet-ref alpha k))))
                 (d (* 4 (+ (* py stride) px))))
            (cond ((= a -1)
                   ;; three opacities: byte B of the surface is the stripe 2 - B
                   (dotimes (b 3)
                     (let ((s (ldb (byte 8 (* 8 b)) color)) (o (%octet-ref alpha (+ (* 3 k) (- 2 b)))))
                       (%octet-set data (+ d b) (floor (+ (* s o) (* (%octet-ref data (+ d b)) (- 255 o)) 127) 255)))))
                  ((= a 0))
                  ((and (= a 255) (null source)) (%octets-fill32 data d 1 color))
                  (t (dotimes (b 3)
                       (let ((s (if source (%octet-ref source (+ (* 4 k) b)) (ldb (byte 8 (* 8 b)) color))))
                         (%octet-set data (+ d b)
                                     (if (= a 255) s (floor (+ (* s a) (* (%octet-ref data (+ d b)) (- 255 a)) 127) 255))))))))))
      t)))

(defun blend-image (canvas x y width height source alpha &optional (color 0))
  "Blend the WIDTH by HEIGHT image SOURCE (or COLOR) with opacities ALPHA (BLEND-INTO) onto CANVAS at X, Y, clipped
to CANVAS and *CANVAS-CLIP*, marking what changed dirty."
  (let ((clip (clip canvas x y width height)))
    (when clip
      (with-canvas (canvas)
        (destructuring-bind (x1 y1 x2 y2) clip
          (let ((ox (canvas/x canvas)) (oy (canvas/y canvas)))
            (blend-into (canvas/data canvas) (canvas/width canvas) (- x1 ox) (- y1 oy) (- x2 ox) (- y2 oy) (- x ox) (- y oy)
                        width height source alpha color))
          (mark-dirty canvas x1 y1 x2 y2))))
    canvas))

(defun draw-character (canvas x y character &key (foreground #xE0E0E0) (background 0))
  "Draws CHARACTER in the console's font with its top left corner at X, Y."
  (with-canvas (canvas) (draw-glyph canvas x y (char-code character) foreground background nil))
  canvas)

(defun draw-glyphs (canvas x y string foreground background window?)
  "Draw STRING's glyphs (DRAW-GLYPH) on one line from X, Y and return CANVAS."
  (with-canvas (canvas)
    (let ((px x))
      (dotimes (i (length string))
        (incf px (draw-glyph canvas px y (char-code (aref string i)) foreground background window?)))))
  canvas)

(defun draw-string (canvas x y string &key (foreground #xE0E0E0) (background 0))
  "Draws STRING in the console's font on one line from X, Y, 10 pixels a character, 20 for a wide one."
  (draw-glyphs canvas x y string foreground background nil))

(defun draw-window-string (canvas x y string &key foreground background)
  "Draw STRING on one line from X, Y in the font of Win32 windows: 8x16, the size of Windows' System font, which their
layout counts on."
  (draw-glyphs canvas x y string foreground background t))

(defun flush-canvas (canvas)
  "Copy the dirty rectangle to the framebuffer, redraw any overlapping pointer and clear the
dirty bounds. Return the rectangle, or NIL if CANVAS is clean or has no framebuffer."
  (with-canvas (canvas)
    (let ((dirty (canvas/dirty canvas)) (fb (canvas/framebuffer canvas)))
      (when (and dirty fb)
        (destructuring-bind (x1 y1 x2 y2) dirty
          (let ((x2 (min x2 (framebuffer/width fb))) (y2 (min y2 (framebuffer/height fb)))
                (memory (framebuffer-memory fb)) (pitch (framebuffer/pitch fb)) (w (canvas/width canvas)))
            (when (< x1 x2)
              (do ((y y1 (+ y 1))) ((>= y y2))
                (%octets-to-memory (canvas/data canvas) (* 4 (+ (* y w) x1))
                                   (+ memory (* y pitch) (* 4 x1)) (- x2 x1))))
            ;; a dragged image and the pointer, when the copy went over them
            (let ((drag (canvas/drag canvas)))
              (when drag
                (multiple-value-bind (dx dy dw dh) (overlay-box (third drag) (first drag) (second drag))
                  (when (and (< x1 (+ dx dw)) (< dx x2) (< y1 (+ dy dh)) (< dy y2))
                    (draw-overlay canvas fb (third drag) (first drag) (second drag) (or (fourth drag) 255))))))
            (let ((c (canvas/cursor canvas)))
              (when c
                (multiple-value-bind (cx cy cw ch) (cursor-box canvas (car c) (cdr c))
                  (when (and (< x1 (+ cx cw)) (< cx x2) (< y1 (+ cy ch)) (< cy y2))
                    (draw-cursor canvas fb (car c) (cdr c))))))))
        (setf (canvas/dirty canvas) nil)
        dirty))))

;;; The mouse pointer (D124): an arrow drawn on the framebuffer over the canvas, which it does not
;;; change; moving it copies the canvas back where it was.

(defparameter +cursor-arrow+
  '("X"            "XX"           "X.X"          "X..X"         "X...X"        "X....X"
    "X.....X"      "X......X"     "X.......X"    "X........X"   "X.....XXXXX"  "X..X..X"
    "X.X X..X"     "XX  X..X"     "X    X..X"    "     X..X"    "      X..X"   "       XX")
  "The pointer, 12 x 19 at most: X black, . white, the rest the canvas.")

(defun cursor-box (canvas x y)
  "The rectangle the pointer at X, Y covers on CANVAS: left, top, width and height (D161: its image's, placed by
its hotspot)."
  (let ((image (canvas/cursor-image canvas)))
    (cond ((null image) (values x y 12 19))
          ((eq image :none) (values x y 0 0))
          (t (destructuring-bind (width height pixels alpha hx hy) image
               (declare (ignore pixels alpha))
               (values (- x hx) (- y hy) width height))))))

(defun draw-cursor (canvas fb x y)
  "Overlay the pointer at X,Y directly on FB within the shared bounds of FB and CANVAS, leaving the
back buffer untouched: the arrow, or the cursor image the canvas has (D161; its pixels at least half opaque)."
  (let ((memory (framebuffer-memory fb)) (pitch (framebuffer/pitch fb))
        (black (rgb 0 0 0 fb)) (white (rgb 255 255 255 fb))
        (w (min (canvas/width canvas) (framebuffer/width fb))) (h (min (canvas/height canvas) (framebuffer/height fb)))
        (image (canvas/cursor-image canvas)))
    (cond ((null image)
           (for-each-from y 1 +cursor-arrow+
             (lambda (py line)
               (when (< -1 py h)
                 (dotimes (i (length line))
                   (let ((px (+ x i)) (c (char line i)))
                     (when (and (< -1 px w) (char/= c #\Space))
                       (%mem-set32 (+ memory (* py pitch) (* 4 px)) (if (char= c #\X) black white)))))))))
          ((eq image :none))
          (t (draw-overlay canvas fb image x y)))))

(defun overlay-box (image x y)
  "The rectangle IMAGE, (width height pixels alpha hotspot-x hotspot-y), covers when its hotspot is at X, Y: left,
top, width and height."
  (destructuring-bind (width height pixels alpha hx hy) image
    (declare (ignore pixels alpha))
    (values (- x hx) (- y hy) width height)))

(defun draw-overlay (canvas fb image x y &optional (opacity 255))
  "Draw IMAGE, (width height pixels alpha hotspot-x hotspot-y) with pixels in the framebuffer's format (a canvas's), straight on
FB with its hotspot at X, Y, within FB and CANVAS (D161): its pixels at least half opaque, or, with an OPACITY below
255 (D162: a translucent drag image), each pixel blended over CANVAS's pixel under it by its alpha times OPACITY."
  (let ((memory (framebuffer-memory fb)) (pitch (framebuffer/pitch fb)) (data (canvas/data canvas)) (cw (canvas/width canvas))
        (w (min (canvas/width canvas) (framebuffer/width fb))) (h (min (canvas/height canvas) (framebuffer/height fb))))
    (destructuring-bind (width height pixels alpha hx hy) image
      (dotimes (row height)
        (let ((py (+ y (- hy) row)))
          (when (< -1 py h)
            (dotimes (column width)
              (let ((px (+ x (- hx) column)) (k (+ (* row width) column)))
                (when (< -1 px w)
                  (if (= opacity 255)
                      (when (>= (%octet-ref alpha k) 128)
                        (%mem-set32 (+ memory (* py pitch) (* 4 px))
                                    (logior (%octet-ref pixels (* 4 k)) (ash (%octet-ref pixels (+ (* 4 k) 1)) 8)
                                            (ash (%octet-ref pixels (+ (* 4 k) 2)) 16))))
                      (let ((a (floor (* (%octet-ref alpha k) opacity) 255)) (under (* 4 (+ (* py cw) px))))
                        (when (plusp a)
                          (flet ((mix (c) (floor (+ (* a (%octet-ref pixels (+ (* 4 k) c)))
                                                    (* (- 255 a) (%octet-ref data (+ under c))))
                                                 255)))
                            (%mem-set32 (+ memory (* py pitch) (* 4 px))
                                        (logior (mix 0) (ash (mix 1) 8) (ash (mix 2) 16))))))))))))))))

(defun restore-box (canvas fb x y width height)
  "Copy the rectangle X, Y, WIDTH, HEIGHT of CANVAS's back buffer to FB, clipped to both."
  (let ((memory (framebuffer-memory fb)) (pitch (framebuffer/pitch fb)) (w (canvas/width canvas))
        (x1 (max 0 x)) (x2 (min (+ x width) (canvas/width canvas) (framebuffer/width fb))))
    (when (< x1 x2)
      (do ((py (max 0 y) (1+ py))) ((>= py (min (+ y height) (canvas/height canvas) (framebuffer/height fb))))
        (%octets-to-memory (canvas/data canvas) (* 4 (+ (* py w) x1)) (+ memory (* py pitch) (* 4 x1)) (- x2 x1))))))

(defun redraw-drag (canvas fb)
  "Draw CANVAS's dragged image again, if there is one."
  (let ((drag (canvas/drag canvas)))
    (when drag (draw-overlay canvas fb (third drag) (first drag) (second drag) (or (fourth drag) 255)))))

(defun set-canvas-drag (canvas x y image &optional (opacity 255))
  "Show IMAGE (as DRAW-OVERLAY takes it) with its hotspot at X, Y over CANVAS on its framebuffer, where it was taken
away; NIL IMAGE: none (D161).  An OPACITY below 255 shows it translucent (D162)."
  (let ((fb (canvas/framebuffer canvas)))
    (with-canvas (canvas)
      (let ((old (canvas/drag canvas)))
        (when (and fb old)
          (multiple-value-bind (ox oy ow oh) (overlay-box (third old) (first old) (second old))
            (restore-box canvas fb ox oy ow oh)))
        (setf (canvas/drag canvas) (and image (list x y image opacity)))
        (when fb
          (redraw-drag canvas fb)
          (let ((at (canvas/cursor canvas))) (when at (draw-cursor canvas fb (car at) (cdr at))))))))
  canvas)

(defun restore-under-cursor (canvas fb x y)
  "Erase the pointer at X,Y by copying its clipped bounding box from CANVAS's back buffer to FB, and a dragged image
there again."
  (multiple-value-bind (cx cy cw ch) (cursor-box canvas x y)
    (restore-box canvas fb cx cy cw ch)
    (redraw-drag canvas fb)))

(defun set-canvas-cursor-image (canvas image)
  "Make the pointer over CANVAS look like IMAGE (CANVAS's CURSOR-IMAGE: NIL the arrow, :NONE hidden, else a cursor
image), redrawing it where it is (D161)."
  (let ((fb (canvas/framebuffer canvas)))
    (with-canvas (canvas)
      (unless (equal image (canvas/cursor-image canvas))
        (let ((at (canvas/cursor canvas)))
          (when (and fb at) (restore-under-cursor canvas fb (car at) (cdr at)))
          (setf (canvas/cursor-image canvas) image)
          (when (and fb at) (draw-cursor canvas fb (car at) (cdr at)))))))
  canvas)

(defun canvas-pointer-pixel (canvas dx dy)
  "The framebuffer's pixel DX, DY from the pointer's point over CANVAS, as (red green blue), or NIL (D161)."
  (let ((fb (canvas/framebuffer canvas)) (at (canvas/cursor canvas)))
    (when (and fb at)
      (let ((x (+ (car at) dx)) (y (+ (cdr at) dy)))
        (when (and (< -1 x (framebuffer/width fb)) (< -1 y (framebuffer/height fb)))
          (let ((v (%mem-ref32 (+ (framebuffer-memory fb) (* y (framebuffer/pitch fb)) (* 4 x)))))
            (if (eq (framebuffer/format fb) :rgbx)
                (list (ldb (byte 8 0) v) (ldb (byte 8 8) v) (ldb (byte 8 16) v))
                (list (ldb (byte 8 16) v) (ldb (byte 8 8) v) (ldb (byte 8 0) v)))))))))

(defun set-canvas-cursor (canvas x y)
  "Shows the mouse pointer at X, Y over CANVAS on its framebuffer (NIL X: hides it)."
  (let ((fb (canvas/framebuffer canvas)))
    (with-canvas (canvas)
      (let ((old (canvas/cursor canvas)))
        (when (and fb old) (restore-under-cursor canvas fb (car old) (cdr old)))
        (setf (canvas/cursor canvas) (and x (cons x y)))
        (when (and fb x) (draw-cursor canvas fb x y)))))
  canvas)

(defun start-canvas-flusher (canvas &key (interval 1/60) before after)
  "Start a thread to flush CANVAS every INTERVAL seconds until STOP-CANVAS-FLUSHER, unless
one is already running. BEFORE is called before each flush, AFTER once when the thread ends, however it
does.  Return CANVAS."
  (unless (canvas/flusher canvas)
    (let ((run (list t)))
      (setf (canvas/flusher canvas)
            (cons run (make-thread (lambda ()
                                     (unwind-protect
                                          (do () ((not (car run)))
                                            (when before (funcall before))
                                            (flush-canvas canvas)
                                            (sleep interval))
                                       (when after (funcall after))))
                                   :name "canvas flusher")))))
  canvas)

(defun stop-canvas-flusher (canvas)
  "Stop and join the active flusher, if any, and flush its remaining changes. Return CANVAS."
  (let ((flusher (canvas/flusher canvas)))
    (when flusher
      (setf (car (car flusher)) nil)
      (join-thread (cdr flusher) :default nil)
      (setf (canvas/flusher canvas) nil)
      (flush-canvas canvas)))
  canvas)

;;; The terminal

;;; The console's text on a canvas (D199).  While something else has the screen, the console keeps its
;;; shadow grid but draws nothing; whoever has the screen draws the cells that changed on a canvas.

(defstruct (console-picture (:conc-name console-picture/) (:predicate console-picture?)
                            (:constructor build-console-picture (canvas columns rows cells line)) (:copier nil))
  "The console's text drawn on CANVAS.  CELLS are the ones last drawn, row after row, a cursor's with
+PICTURE-CURSOR+ added; LINE is room for the row being looked at."
  (canvas nil :read-only t) (columns nil :read-only t) (rows nil :read-only t)
  (cells nil :read-only t) (line nil :read-only t))

(defconstant +picture-cursor+ #x800000 "Added to the cell of a CONSOLE-PICTURE that shows the cursor.")

(defun make-console-picture (width height)
  "A CONSOLE-PICTURE of WIDTH x HEIGHT pixels, nothing drawn yet, or NIL for a console without a text grid."
  (when (logtest (console-flags) 2)
    (let ((columns (min (floor width #.djos-constants:+cell-width+) (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :cols)))))
          (rows (min (floor height #.djos-constants:+cell-height+) (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :rows)))))
          (canvas (make-canvas :framebuffer nil :width width :height height)))
      (clear-canvas canvas (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :background))))
      (build-console-picture canvas columns rows (make-array (* columns rows) :initial-element -1) (make-array columns)))))

(defun redirect-console (redirect?)
  "With REDIRECT? the console draws nothing itself from now on, and UPDATE-CONSOLE-PICTURE finds what it would have
drawn; without, it draws on the framebuffer again."
  (%with-kernel-lock (setq *console-redirected* (and redirect? t) *console-changed* t))
  nil)

(defun draw-console-cell (canvas column row cell ink paper)
  "Draw CELL, one of the console's (text-console.lisp), at COLUMN and ROW of CANVAS.  Marks nothing dirty."
  (let* ((data (canvas/data canvas)) (pitch (* 4 (canvas/width canvas)))
         (at (+ (* row #.djos-constants:+cell-height+ pitch) (* column #.(* 4 djos-constants:+cell-width+)))) (code (logand cell +cell-code+)))
    (dotimes (y #.djos-constants:+cell-height+) (%octets-fill32 data (+ at (* y pitch)) #.djos-constants:+cell-width+ paper))
    (unless (= code 32)
      (multiple-value-bind (font glyph shift) (console-glyph code (logtest cell +cell-right+))
        (dotimes (y #.djos-constants:+cell-height+)
          (let ((bits (console-glyph-row font glyph shift y)))
            (unless (zerop bits)
              (dotimes (x #.djos-constants:+cell-width+)
                (when (logbitp (- 15 x) bits) (%octets-fill32 data (+ at (* y pitch) (* 4 x)) 1 ink))))))))))

(defun console-picture-row (picture row)
  "Take the cells that ROW of the screen shows, the scrollback's while it is shown, into PICTURE's line."
  (let ((line (console-picture/line picture)) (block (console-block)))
    (%with-kernel-lock                  ; a row at a time: others wait for the lock (D189)
      (let ((view *console-view*)
            (shadow (%word (+ block #.(djos-constants:console-offset :shadow))))
            (columns (%mem-ref32 (+ block #.(djos-constants:console-offset :cols))))
            (cursor (%mem-ref32 (+ block #.(djos-constants:console-offset :col)))))
        (dotimes (x (console-picture/columns picture))
          (setf (svref line x) (%console-view-cell view x row shadow columns)))
        (when (and (zerop view) (= row (%mem-ref32 (+ block #.(djos-constants:console-offset :row))))
                   (< cursor (console-picture/columns picture)))
          (setf (svref line cursor) (logior (svref line cursor) +picture-cursor+)))))
    line))

(defun update-console-picture (picture)
  "Draw what changed on the redirected console on PICTURE; the rectangle (x1 y1 x2 y2) it is in, or NIL for nothing.  From
one thread only."
  (when (and *console-changed* (logtest (console-flags) 2))
    (setq *console-changed* nil)        ; first: a change from here on is for the next time
    (let* ((canvas (console-picture/canvas picture)) (columns (console-picture/columns picture))
           (cells (console-picture/cells picture))
           (ink (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :foreground))))
           (paper (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :background))))
           (left columns) (right 0) (top nil) (bottom 0))
      (dotimes (row (console-picture/rows picture))
        (let ((line (console-picture-row picture row)) (base (* row columns)))
          (dotimes (x columns)
            (let ((cell (svref line x)))
              (unless (eql cell (svref cells (+ base x)))
                (setf (svref cells (+ base x)) cell)
                (let ((ink (console-cell-ink cell ink)))
                  (if (logtest cell +picture-cursor+)
                      (draw-console-cell canvas x row cell paper ink)
                      (draw-console-cell canvas x row cell ink paper)))
                (setq left (min left x) right (max right (1+ x)) top (or top row) bottom (1+ row)))))))
      (and top (list (* #.djos-constants:+cell-width+ left) (* #.djos-constants:+cell-height+ top) (* #.djos-constants:+cell-width+ right) (* #.djos-constants:+cell-height+ bottom))))))

(defstruct (terminal (:conc-name terminal/) (:predicate terminal?)
                     (:constructor build-terminal (canvas columns rows cells)) (:copier nil))
  "A text grid rendered on a canvas, retaining the characters in row order, the cursor's cell
and the foreground and background colors for drawing."
  (canvas nil :read-only t) (columns nil :read-only t) (rows nil :read-only t)
  (cells nil :read-only t)               ; a string, ROWS x COLUMNS characters, #\Null right of a wide one
  (column 0) (row 0)
  (foreground #xE0E0E0 :read-only t) (background 0 :read-only t))

(defun make-terminal (&optional (canvas (make-canvas)))
  "A text terminal filling CANVAS with cells of the console's size."
  (let ((columns (floor (canvas/width canvas) #.djos-constants:+cell-width+))
        (rows (floor (canvas/height canvas) #.djos-constants:+cell-height+)))
    (build-terminal canvas columns rows (make-string (* columns rows) :initial-element #\Space))))

(defun terminal-line (terminal row)
  "The characters of ROW of TERMINAL's grid, trailing spaces removed."
  (string-right-trim " " (remove #\Null (subseq (terminal/cells terminal) (* row (terminal/columns terminal))
                                                (* (1+ row) (terminal/columns terminal))))))

(defun terminal-scroll (terminal)
  "Shift both the cell grid and its pixels up one row, blank the last row and mark the terminal
area dirty."
  (let* ((canvas (terminal/canvas terminal)) (columns (terminal/columns terminal)) (rows (terminal/rows terminal))
         (cells (terminal/cells terminal)) (pixels (canvas/pixels canvas))
         (row-bytes (* #.djos-constants:+cell-height+ 4 (canvas/width canvas)))
         (right (* #.djos-constants:+cell-width+ columns)) (bottom (* #.djos-constants:+cell-height+ rows)))
    (replace cells cells :start2 columns)
    (fill cells #\Space :start (* columns (1- rows)))
    (with-canvas (canvas)
      (replace pixels pixels :start2 row-bytes :end2 (* rows row-bytes))
      (fill-pixels canvas 0 (- bottom #.djos-constants:+cell-height+) right bottom (terminal/background terminal))
      (mark-dirty canvas 0 0 right bottom))))

(defun terminal-write-char (terminal char)
  "Write CHAR to the grid and canvas, interpreting newline and return and wrapping or scrolling
as needed. Return CHAR."
  (let ((columns (terminal/columns terminal)))
    (flet ((newline ()
             (setf (terminal/column terminal) 0)
             (if (< (1+ (terminal/row terminal)) (terminal/rows terminal))
                 (incf (terminal/row terminal))
                 (terminal-scroll terminal))))
      (cond ((char= char #\Newline) (newline))
            ((char= char #\Return) (setf (terminal/column terminal) 0))
            (t (let ((width (min columns (console-columns (char-code char)))))
                 (when (> (+ (terminal/column terminal) width) columns) (newline))
                 (let* ((col (terminal/column terminal)) (row (terminal/row terminal)) (end (+ col width))
                        (cells (terminal/cells terminal)) (start (* row columns)))
                   (flet ((draw (col char)
                            (draw-character (terminal/canvas terminal) (* #.djos-constants:+cell-width+ col) (* #.djos-constants:+cell-height+ row) char
                                            :foreground (terminal/foreground terminal)
                                            :background (terminal/background terminal))))
                     ;; blank the halves of wide characters that this one cuts in two
                     (when (and (plusp col) (char= (char cells (+ start col)) #\Null))
                       (setf (char cells (+ start col -1)) #\Space)
                       (draw (1- col) #\Space))
                     (when (and (< end columns) (char= (char cells (+ start end)) #\Null))
                       (setf (char cells (+ start end)) #\Space)
                       (draw end #\Space))
                     (setf (char cells (+ start col)) char)
                     (when (= width 2) (setf (char cells (+ start col 1)) #\Null))
                     (draw col char))
                   (setf (terminal/column terminal) end)))))))
  char)

(defun terminal-write-string (terminal string)
  "Write STRING through TERMINAL-WRITE-CHAR in order and return STRING."
  (map nil (lambda (c) (terminal-write-char terminal c)) string)
  string)

(import '(runlight-on runlight-off runlight-on? runlight-counts call-with-runlight
          framebuffer framebuffer/source framebuffer/address framebuffer/width framebuffer/height
          framebuffer/pitch framebuffer/format gop-framebuffer bochs-framebuffer set-framebuffer-mode rgb
          canvas make-canvas canvas/width canvas/height canvas/dirty canvas-pixel fill-rectangle clear-canvas set-canvas-cursor
          draw-pixel draw-character draw-string flush-canvas start-canvas-flusher stop-canvas-flusher
          terminal make-terminal terminal/canvas terminal-write-char terminal-write-string terminal-line)
        "COMMON-LISP-USER")
