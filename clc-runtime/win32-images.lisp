;;; -*- mode: lisp; -*-
;;;; Bitmaps, raster operations and image lists for Win32 programs (D160).  Bitmaps are W-BITMAPs (win32-gui.lisp),
;;;; color or monochrome; BitBlt, PatBlt, StretchBlt and TransparentBlt work any ROP3 out bit by bit over the pattern
;;;; (the destination DC's brush), the source and the destination, stretching by the nearest pixel and turning
;;;; monochrome into color (white the background color, black the text color) and back (the source's background
;;;; color white) as GDI does.  comctl32's image lists hold W-ICONs (win32-icons.lisp) of one size, drawn by
;;;; ImageList_Draw and by the list, tree and tab views (W-IMAGE-LIST-PAINT), selected or blended, with overlay
;;;; images.  The files after this one have OLE's drag and drop, the clipboard, DJOS's COM objects and storage.

(in-package "DJOS-SYSTEM")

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
