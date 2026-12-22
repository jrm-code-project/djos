;;; -*- mode: lisp; -*-
;;;; GDI drawing for Win32 programs (D158): solid brushes and system colors, a device context's text color,
;;;; background color and mode, FillRect, TextOut, DrawText and GetTextExtentPoint32.  A window DC draws on the
;;;; screen within the pieces its client area may draw on (win32-gui.lisp W-VISIBLE-PIECES: clipped to its
;;;; ancestors, and by WS_CLIPCHILDREN, WS_CLIPSIBLINGS and the top-level windows above it); a memory DC on its
;;;; bitmap.  Text is the kernel's 8 by 16 font, as everywhere in the GUI.

(defun w-counted-text (address count wide?)
  "The text at ADDRESS: COUNT characters, or up to the NUL when COUNT is -1; UTF-16 when WIDE?, else bytes."
  (cond ((= address 0) "")
        ((= count -1) (or (if wide? (w-wstring address) (w-string address)) ""))
        (wide? (let ((b (w-read address (* 2 count))) (s (make-string count)))
                 (dotimes (k count s)
                   (setf (char s k) (code-char (logior (aref b (* 2 k)) (ash (aref b (1+ (* 2 k))) 8)))))))
        (t (let ((b (w-read address count)) (s (make-string count)))
             (dotimes (k count s) (setf (char s k) (code-char (aref b k))))))))

(defun w-dc-of (handle)
  "The W-DC of HANDLE, or NIL."
  (let ((dc (w-object handle))) (and (w-dc? dc) dc)))

(define-win32 w-create-solid-brush ("gdi32.dll" "CreateSolidBrush") ((color :uint))
  "A solid brush of the COLORREF COLOR."
  (w-new-handle (make-w-brush (ldb (byte 24 0) color))))

(define-win32 w-get-sys-color ("user32.dll" "GetSysColor") ((index :int))
  "The COLORREF of the system color INDEX."
  (w-system-colorref index))

(define-win32 w-get-sys-color-brush ("user32.dll" "GetSysColorBrush") ((index :int))
  "A brush of the system color INDEX: the value COLOR_x + 1, which every brush argument takes."
  (1+ index))

(define-win32 w-set-text-color ("gdi32.dll" "SetTextColor") (dc (value :uint))
  "Set the DC's text color, a COLORREF; the one before."
  (let ((object (w-dc-of dc)))
    (if object (prog1 (w-dc/text-color object) (setf (w-dc/text-color object) value)) (w-fail 6 #xFFFFFFFF))))

(define-win32 w-set-bk-color ("gdi32.dll" "SetBkColor") (dc (value :uint))
  "Set the DC's background color, a COLORREF, behind text when the mode is OPAQUE; the one before."
  (let ((object (w-dc-of dc)))
    (if object (prog1 (w-dc/background-color object) (setf (w-dc/background-color object) value)) (w-fail 6 #xFFFFFFFF))))

(define-win32 w-set-bk-mode ("gdi32.dll" "SetBkMode") (dc (value :uint))
  "Set the DC's background mode, 1 TRANSPARENT or 2 OPAQUE; the one before."
  (let ((object (w-dc-of dc)))
    (if object (prog1 (w-dc/background-mode object) (setf (w-dc/background-mode object) value)) (w-fail 6 #xFFFFFFFF))))

(define-win32 w-get-text-color ("gdi32.dll" "GetTextColor") (dc)
  "The DC's text color."
  (let ((object (w-dc-of dc))) (if object (w-dc/text-color object) #xFFFFFFFF)))

(define-win32 w-fill-rect ("user32.dll" "FillRect") (dc rect brush)
  "Fill the RECT at RECT of DC with BRUSH (a brush's handle, or a system color + 1)."
  (let ((object (w-dc-of dc)))
    (if object (progn (w-surface-fill object (w-get-rect rect) (w-brush-color brush)) 1) 0)))

(defun w-dc-text (dc x y string)
  "Draw STRING at X, Y of the W-DC DC in its text color, on its background color when its mode is OPAQUE."
  (w-surface-text dc x y string (w-colorref-pixel (w-dc/text-color dc))
                  (and (= (w-dc/background-mode dc) 2) (w-colorref-pixel (w-dc/background-color dc)))))

(define-win32-both w-text-out ("gdi32.dll" ("TextOutA") ("TextOutW")) (dc (x :int) (y :int) text (count :int))
  "Draw COUNT characters of TEXT at X, Y of DC."
  (let ((object (w-dc-of dc)))
    (if object (progn (w-dc-text object x y (w-counted-text text count wide?)) 1) 0)))

(define-win32-both w-get-text-extent ("gdi32.dll" ("GetTextExtentPoint32A") ("GetTextExtentPoint32W"))
    (dc text (count :int) size)
  "The SIZE of COUNT characters of TEXT: 8 pixels a character, 16 high."
  (declare (ignore dc text))
  (w-put-u32 size (* 8 (max 0 count)))
  (w-put-u32 (+ size 4) 16)
  1)

(define-win32-both w-draw-text ("user32.dll" ("DrawTextA") ("DrawTextW")) (dc text (count :int) rect (format :uint))
  "Draw TEXT (COUNT characters, -1 to its NUL) in the RECT at RECT of DC, line by line at its newlines, left,
centered (DT_CENTER) or right (DT_RIGHT); with DT_SINGLELINE one line, centered up and down by DT_VCENTER or at the
bottom by DT_BOTTOM.  DT_CALCRECT only sets RECT's right and bottom to the text's extent.  The text's height."
  (let* ((object (w-dc-of dc))
         (string (w-counted-text text count wide?))
         (lines (if (logtest format #x20) (list (remove #\Newline (remove #\Return string)))
                    (mapcar (lambda (line) (remove #\Return line)) (split-sequence-of #\Newline string))))
         (height (* 16 (length lines))))
    (cond ((null object) 0)
          ((logtest format #x400)                                    ; DT_CALCRECT
           (destructuring-bind (x1 y1 x2 y2) (w-get-rect rect)
             (declare (ignore x2 y2))
             (w-put-rect rect (list x1 y1 (+ x1 (* 8 (reduce #'max lines :key #'length :initial-value 0))) (+ y1 height)))
             height))
          (t (destructuring-bind (x1 y1 x2 y2) (w-get-rect rect)
               (let ((top (cond ((and (logtest format #x20) (logtest format 4)) (+ y1 (floor (- y2 y1 16) 2))) ; DT_VCENTER
                                ((and (logtest format #x20) (logtest format 8)) (- y2 16))                    ; DT_BOTTOM
                                (t y1))))
                 (loop for line in lines for y from top by 16
                       do (w-dc-text object
                                     (cond ((logtest format 1) (+ x1 (floor (- x2 x1 (* 8 (length line))) 2))) ; DT_CENTER
                                           ((logtest format 2) (- x2 (* 8 (length line))))                    ; DT_RIGHT
                                           (t x1))
                                     y line))))
             height))))
