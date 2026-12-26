;;; -*- mode: lisp; -*-
;;; Graphics (D82): clc-runtime/graphics.lisp on the target, under QEMU's Bochs VGA.  The guest
;;; changes the mode, draws into a canvas and flushes it, and checks what reached the framebuffer;
;;; the host takes screendumps through QEMU's monitor and reads the screen back.

(in-package "DJOS-CLC-TEST")

(defparameter *graphics-forms*
  '((in-package "DJOS-CL-USER")
    (let ((fb (djos-system::framebuffer)))
      (format t "~&FB ~S ~S~%" (and fb (djos-system::framebuffer/source fb)) (and fb (djos-system::framebuffer/format fb)))
      (djos-system::set-framebuffer-mode 640 480 fb)
      (format t "~&MODE ~S ~S ~S~%" (djos-system::framebuffer/width fb) (djos-system::framebuffer/height fb) (djos-system::framebuffer/pitch fb))
      (let* ((canvas (djos-system::make-canvas))
             (terminal (djos-system::make-terminal canvas))
             (red (djos-system::rgb 255 0 0)))
        (dotimes (i 35) (djos-system::terminal-write-string terminal (format nil "LINE ~D~%" i)))
        (djos-system::fill-rectangle canvas 400 300 200 100 red)
        (djos-system::draw-string canvas 400 416 "Graphics!" :foreground (djos-system::rgb 0 255 0))
        (format t "~&DIRTY ~S~%" (djos-system::canvas/dirty canvas))
        (format t "~&FLUSH ~S ~S~%" (djos-system::flush-canvas canvas) (djos-system::flush-canvas canvas))
        ;; every pixel the flush copied is in the framebuffer
        (let ((address (djos-system::framebuffer/address fb)) (pitch (djos-system::framebuffer/pitch fb)) (bad 0))
          (dotimes (y 480)
            (dotimes (x 640)
              (unless (= (djos-system::%mem-ref32 (+ address (* y pitch) (* 4 x))) (djos-system::canvas-pixel canvas x y))
                (incf bad))))
          (format t "~&MISMATCHED ~D~%" bad))
        ;; one pixel dirties one pixel; only it is copied
        (djos-system::draw-pixel canvas 5 470 (djos-system::rgb 0 0 255))
        (format t "~&ONE ~S~%" (djos-system::flush-canvas canvas))
        (format t "~&TERMINAL ~S ~S ~S~%" (djos-system::terminal-line terminal 0) (djos-system::terminal-line terminal 28) (djos-system::terminal-line terminal 29))
        ;; a thread flushes at 60 Hz
        (djos-system::start-canvas-flusher canvas)
        (djos-system::draw-string canvas 400 432 "flushed" :foreground (djos-system::rgb 255 255 255))
        (wait-until (lambda () (null (djos-system::canvas/dirty canvas))))
        (format t "~&BACKGROUND ~S~%" (djos-system::canvas/dirty canvas))
        (djos-system::stop-canvas-flusher canvas)
        ;; the runlight (D83): U while this thread runs, I inside a request, and counts of
        ;; collections, interrupts and idle time
        (flet ((pill ()
                 (let ((colors '()) (address (djos-system::framebuffer/address fb)) (pitch (djos-system::framebuffer/pitch fb)))
                   (dotimes (y 20)
                     (dotimes (x 12)
                       (pushnew (logand #xFFFFFF (djos-system::%mem-ref32 (+ address (* (+ y 460) pitch) (* 4 (+ x 628)))))
                                colors)))
                   (format nil "~{~X~^ ~}" (sort colors #'<))))
               (counts () (djos-system::runlight-counts))
               (glyph ()                ; the 8x16 cell 2 pixels in: lit pixels as row bytes
                 (let ((address (djos-system::framebuffer/address fb)) (pitch (djos-system::framebuffer/pitch fb)))
                   (let ((rows '()))
                     (dotimes (row 16 (nreverse rows))
                       (let ((y (+ 462 row)) (bits 0))
                         (dotimes (column 8)
                           (when (= (logand #xFFFFFF
                                            (djos-system::%mem-ref32 (+ address (* y pitch) (* 4 (+ 630 column)))))
                                    #x20C20E)
                             (incf bits (ash 1 (- 7 column)))))
                         (push bits rows)))))))
          (djos-system::runlight-on fb)
          (format t "~&PILL ~A ~A~%" (pill) (djos-system::call-with-runlight 2 #'pill))
          (format t "~&LAMBDA ~S~%" (glyph))
          (let ((before (counts)) (collections (djos-system::gc-count)))
            (dotimes (i 300000) (make-list 8))
            (sleep 1/5)
            (let ((after (counts)))
              (format t "~&RUNLIGHT ~S~%"
                      (list (> (djos-system::gc-count) collections)
                            (mapcar (lambda (state) (> (getf after state) (getf before state)))
                                    '(:system :io :gc :idle)))))))
        (format t "~&DRAWN~%")
        (sleep 4))))
  "Guest program for GRAPHICS-BOCHS.  Exercise canvas updates, terminal
scrolling and the runlight, then print DRAWN and hold the display steady
while the host requests a QEMU screendump.")

(defun wait-for-screendump (pathname)
  "Wait until QEMU has written all of the screendump PATHNAME; true if it has."
  (wait-until (lambda () (ignore-errors (multiple-value-bind (width height rgb) (ppm-pixels pathname)
                                          (= (length rgb) (* 3 width height)))))))

(defun ppm-pixels (pathname)
  "Return width, height and packed RGB octets as three values from PATHNAME.
Assume QEMU's binary PPM layout: four comment-free header fields, maxval 255
and one whitespace byte separating the header from the raster."
  (let* ((bytes (read-octets-file pathname))
         (position 0) (fields '()))
    (do () ((>= (length fields) 4))
      (do () ((not (member (aref bytes position) '(9 10 13 32)))) (incf position))
      (let ((end (position-if (lambda (b) (member b '(9 10 13 32))) bytes :start position)))
        (push (map 'string #'code-char (subseq bytes position end)) fields)
        (setf position end)))
    (destructuring-bind (maxval height width magic) fields
      (declare (ignore maxval magic))
      (values (parse-integer width) (parse-integer height) (subseq bytes (1+ position))))))

(defun ppm-text-lines (width height rgb &key (columns (floor width 8)))
  "Decode COLUMNS of 8x16 cells per complete row of a WIDTH by HEIGHT RGB
raster.  A channel above 128 lights a pixel.  Map unknown glyphs to spaces
and return the lines in screen order with trailing spaces stripped."
  (let ((glyphs (make-hash-table :test #'equalp)))
    (do ((code djos-font:+first-glyph+ (1+ code))) ((> code djos-font:+last-glyph+))
      (let ((start (* 16 (- code djos-font:+first-glyph+))))
        (setf (gethash (subseq djos-font:*glyphs* start (+ start 16)) glyphs) (code-char code))))
    (let ((lines '()))
      (dotimes (row (floor height 16) (nreverse lines))
        (let ((line (make-string columns)))
          (dotimes (col columns)
            (setf (char line col)
                  (let ((cell (make-array 16 :element-type '(unsigned-byte 8))))
                    (dotimes (y 16)
                      (dotimes (x 8)
                        (when (let ((at (* 3 (+ (* (+ (* row 16) y) width) (* col 8) x))))
                                (find-if (lambda (level) (> level 128)) rgb :start at :end (+ at 3)))
                          (setf (aref cell y) (logior (aref cell y) (ash #x80 (- x)))))))
                    (gethash cell glyphs #\Space))))
          (push (string-right-trim " " line) lines))))))

(in-suite clc-qemu)

(test graphics-bochs
  "Graphics on QEMU's Bochs VGA (D82): the DISPI mode change to 640x480, a canvas flushed through its
dirty rectangle (every pixel in the framebuffer, then a one-pixel flush), the terminal scrolled, a
background flusher; the screendump shows the mode, the red rectangle and the text.  The runlight
(D83) shows a lambda, then I inside a request, and counts collections, interrupts and idle time."
  (require :sb-bsd-sockets)
  (let* ((port (djos-kernel::qemu-port 45951))
         (ppm (merge-pathnames (format nil "djos-graphics-~D.ppm" port) (uiop:temporary-directory)))
         (monitor nil) (calls 0))
    (ignore-errors (delete-file ppm))
    (let ((output (unwind-protect
                       (boot-split *graphics-forms* :timeout 300
                                   :qemu-arguments (list "-monitor" (format nil "tcp:127.0.0.1:~D,server=on,wait=off" port))
                                   ;; a screendump every second: the last one, taken while the guest
                                   ;; sleeps after drawing, shows the final screen
                                   :poll (lambda ()
                                           (when (zerop (mod (incf calls) 20))
                                             (ignore-errors
                                              (let ((m (or monitor (setq monitor (monitor-stream port)))))
                                                (format m "screendump ~A~%" (substitute #\/ #\\ (namestring ppm)))
                                                (finish-output m))))))
                    (when monitor (ignore-errors (close monitor))))))
      (flet ((has (s)
               "Require S in the guest's serial report before inspecting the screendump."
               (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
        (has "FB :BOCHS :BGRX")
        (has "MODE 640 480 2560")
        (has "DIRTY (0 0 640 480)")
        (has "FLUSH (0 0 640 480) NIL")
        (has "MISMATCHED 0")
        (has "ONE (5 470 6 471)")
        (has "TERMINAL \"LINE 6\" \"LINE 34\" \"\"")
        (has "BACKGROUND NIL")
        (has "PILL 1800 20C20E 201000 FFB000")
        (has (format nil "LAMBDA ~S" djos-kernel::*runlight-lambda*))
        (has "RUNLIGHT (T (T NIL T T))")
        (has "DRAWN")
        (has "DJOS: compiled code returned"))
      (is (wait-for-screendump ppm) "no screendump")
      (when (probe-file ppm)
        (multiple-value-bind (width height rgb) (ppm-pixels ppm)
          (is (= 640 width))
          (is (= 480 height))
          (when (and (= width 640) (= height 480))
            (flet ((pixel (x y)
                     "Read an RGB triple as a list at zero-based screen coordinates X and Y."
                     (coerce (subseq rgb (* 3 (+ (* y width) x)) (+ 3 (* 3 (+ (* y width) x)))) 'list)))
              (is (equal '(255 0 0) (pixel 500 350)))
              (is (equal '(0 0 0) (pixel 300 350)))
              (is (equal '(0 0 255) (pixel 5 470)))
              ;; the runlight's pill: its corner is margin in every state, so one of the states'
              ;; backgrounds (mostly idle's, since the guest sleeps; a dump can catch an interrupt's S)
              (is (intersection '((#x5A #x7A #x5A) (0 #xD0 #xFF))   ; the idle lambda, or an interrupt's S
                                (let ((pixels '()))
                                  (do ((y 460 (1+ y))) ((>= y 480) (nreverse pixels))
                                    (do ((x 628 (1+ x))) ((>= x 640))
                                      (push (pixel x y) pixels))))
                                :test #'equal)
                  "no glyph in the idle runlight")
              (is (member (pixel 628 460)
                          (mapcar (lambda (state)
                                    (let ((bg (third state)))
                                      (list (ldb (byte 8 16) bg) (ldb (byte 8 8) bg) (ldb (byte 8 0) bg))))
                                  djos-kernel::*runlight-states*)
                          :test #'equal)
                  "the runlight's corner: ~S" (pixel 628 460)))
            (let ((lines (ppm-text-lines width height rgb)))
              (is (equal "LINE 6" (first lines)) "screen row 0: ~S" (first lines))
              (is (equal "LINE 34" (nth 28 lines)) "screen row 28: ~S" (nth 28 lines))
              (is (search "Graphics!" (nth 26 lines)) "screen row 26: ~S" (nth 26 lines))
              (is (search "flushed" (nth 27 lines)) "screen row 27: ~S" (nth 27 lines)))))
        (ignore-errors (delete-file ppm))))))
