;;; -*- mode: lisp; -*-
;;; Text console. Only the shadow is read during scrolling, never video memory.  The rows that leave the
;;; shadow go to a ring in the heap, which Page Up shows (D187); its variables are in streams.lisp, and
;;; only code that holds the kernel lock changes them.
;;;
;;; A cell (D188) is a 32-bit word: a character's code, with +CELL-RIGHT+ in the right half of a character
;;; two cells wide, or a space with +CELL-PAD+ in a row's last cell that such a character did not fit.  Above
;;; those bits is its color (D216), from *CONSOLE-PEN*: an ANSI color plus 1, and 16 if it is bright; 0, a blank cell's too, is the usual one.

(in-package "DJOS-SYSTEM")

(defconstant +cell-code+ #x1FFFFF "The bits of a cell that are its character's code.")
(defconstant +cell-right+ #x200000 "Set in the right half of a character two cells wide.")
(defconstant +cell-pad+ #x400000 "Set in a blank last cell that a wide character skipped.")
(defconstant +cell-color-shift+ 24 "Where a cell's color is, five bits.")

(defun console-cell-ink (cell foreground)
  "The pixel value of CELL's color, FOREGROUND if it has none of its own.  Allocates nothing."
  (let* ((pen (logand (ash cell (- +cell-color-shift+)) 31)) (color (logand pen 15)))
    (if (zerop pen)
        foreground
        (let ((rgb (svref '#(0        #x0C0C0C #xC50F1F #x13A10E #xC19C00 #x0037DA #x881798 #x3A96DD #xCCCCCC
                             #xFFFFFF #x8A8A8A #xE74856 #x16C60C #xF9F1A5 #x3B78FF #xB4009E #x61D6D6 #xF2F2F2)
                          (if (logtest pen 16) (+ color 9) color))))
          (if (zerop (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :pixel-format))))
              (logior (ash rgb -16) (logand rgb #xFF00) (ash (logand rgb 255) 16)) ; red is the low byte
              rgb)))))

(defconstant +glyph-small+ #x80000000 "Set in a font's entry (FONT-ENTRY) for a glyph of 16 bytes a cell in a font of larger ones.")

(defun font-entry (font code)
  "What FONT, a font file's octets (tools/mkfont.py) or NIL, says of CODE: twice the offset of its glyph, plus 1 if
that is two cells wide and +GLYPH-SMALL+ if it is 8x16 in a font of larger cells; or 0 without a glyph or without the font."
  (if (or (null font) (> code #xFFFF))
      0
      (let* ((at (+ 16 (* 2 (ash code -8))))
             (page (logior (%octet-ref font at) (ash (%octet-ref font (1+ at)) 8))))
        (if (zerop page)
            0
            (let ((at (+ 528 (* 1024 (1- page)) (* 4 (logand code 255)))))
              (logior (%octet-ref font at) (ash (%octet-ref font (+ at 1)) 8)
                      (ash (%octet-ref font (+ at 2)) 16) (ash (%octet-ref font (+ at 3)) 24)))))))

(defun font-columns (font code)
  "How many cells the character CODE takes in FONT: 2 if its glyph is wide, else 1."
  (if (<= 32 code 126) 1 (1+ (logand (font-entry font code) 1))))

(defun console-columns (code)
  "How many cells the character CODE takes on the console."
  (font-columns *console-font* code))

(defun font-cell (font kernel-font bytes code right?)
  "Where the BYTES bytes of CODE's cell are, its right one if RIGHT?: FONT, a font file's octets, and an index, or NIL
and an address in KERNEL-FONT, the address of the kernel's font of that size.  A character without a glyph is
U+FFFD, and a question mark without FONT.  The third value is NIL, or for a glyph of 16 bytes a cell in a font of larger
ones the shift that puts a row of it in the middle of CODE's cells (CONSOLE-GLYPH-ROW).  Allocates nothing."
  (let ((entry (if (<= 32 code 126) 0 (font-entry font code))))
    (when (and (zerop entry) (not (<= 32 code 126)))
      (setq entry (font-entry font #xFFFD)))
    (if (zerop entry)
        (values nil (+ kernel-font (* bytes (- (if (<= 32 code 126) code 63) 32))) nil)
        (let ((small? (logtest entry +glyph-small+)) (at (ash (logand entry (1- +glyph-small+)) -1)))
          (values font
                  (+ at (cond ((not right?) 0) (small? 16) (t bytes)))
                  (and small? (cond ((not (logtest entry 1)) 7) (right? 8) (t 6))))))))

(defun console-glyph (code right?)
  "Where CODE's cell in the console's font is, as FONT-CELL says."
  (font-cell *console-font* (console-font-address) #.djos-constants:+cell-bytes+ code right?))

(defun console-glyph-row (font glyph shift row)
  "The pixels of ROW of the cell for which CONSOLE-GLYPH gave FONT, GLYPH and SHIFT: 16 bits, the highest leftmost, the last
six 0."
  (let ((at (+ glyph row row)))
    (cond (shift (if (< 1 row 18) (ash (%octet-ref font (+ glyph row -2)) shift) 0)) ; on the others' baseline
          (font (logior (ash (%octet-ref font at) 8) (%octet-ref font (1+ at))))
          (t (logior (ash (%mem-ref8 at) 8) (%mem-ref8 (1+ at)))))))

(defvar *console-paper* (%octet-data (make-array #.(* 4 djos-constants:+cell-width+) :element-type '(unsigned-byte 8)))
  "A row of background pixels, which %CONSOLE-CELL fills for each cell.")

(defun %console-cell (column row cell inverse)
  "Draw CELL's pixels at COLUMN and ROW, swapping ink and background if INVERSE.  While windows have the screen
(D199) only note that something changed.  Under the kernel lock."
  (when *console-redirected*
    (setq *console-changed* t)
    (return-from %console-cell nil))
  (let* ((block (console-block))
         (pitch (%mem-ref32 (+ block #.(djos-constants:console-offset :stride))))
         (base (+ (%word (+ block #.(djos-constants:console-offset :fb-base)))
                  (* row #.djos-constants:+cell-height+ pitch) (* column #.(* 4 djos-constants:+cell-width+))))
         (fg (console-cell-ink cell (%mem-ref32 (+ block #.(djos-constants:console-offset :foreground)))))
         (bg (%mem-ref32 (+ block #.(djos-constants:console-offset :background))))
         (ink (if inverse bg fg)) (paper (if inverse fg bg)))
    (%octets-fill32 *console-paper* 0 #.djos-constants:+cell-width+ paper)
    (multiple-value-bind (font glyph shift) (console-glyph (logand cell +cell-code+) (logtest cell +cell-right+))
      (let scan ((y 0) (line base))
        (when (< y #.djos-constants:+cell-height+)
          ;; the background at once, then the few pixels of ink
          (%octets-to-memory *console-paper* 0 line #.djos-constants:+cell-width+)
          (let pixels ((at line) (bits (console-glyph-row font glyph shift y)))
            (unless (= bits 0)
              (when (logtest bits #x8000) (%mem-set32 at ink))
              (pixels (+ at 4) (logand (+ bits bits) #xFFFF))))
          (scan (+ y 1) (+ line pitch)))))))

(defun %scrollback-save (shadow cols)
  "Copy the shadow's top row, about to be lost, over the ring's oldest.  Under the kernel lock."
  (let ((ring *scrollback*))
    (when ring
      (let ((base (* 4 cols *scrollback-next*)))
        (dotimes (x cols)
          (let ((cell (%mem-ref32 (+ shadow (* 4 x)))) (at (+ base (* 4 x))))
            (%octet-set ring at (logand cell 255))
            (%octet-set ring (+ at 1) (logand (ash cell -8) 255))
            (%octet-set ring (+ at 2) (logand (ash cell -16) 255))
            (%octet-set ring (+ at 3) (logand (ash cell -24) 255)))))
      (setq *scrollback-next* (mod (1+ *scrollback-next*) +scrollback-rows+)
            *scrollback-count* (min (1+ *scrollback-count*) +scrollback-rows+)))))

(defun %console-view-cell (view column row shadow cols)
  "The cell COLUMN and ROW of the screen show when it is VIEW rows back.  Under the kernel lock."
  (let ((live (- row view)))             ; the row of the live screen, or -1 for the newest saved one
    (if (minusp live)
        (let ((ring *scrollback*)
              (at (* 4 (+ (* cols (mod (+ *scrollback-next* live) +scrollback-rows+)) column))))
          (logior (%octet-ref ring at) (ash (%octet-ref ring (+ at 1)) 8) (ash (%octet-ref ring (+ at 2)) 16)
                  (ash (%octet-ref ring (+ at 3)) 24)))
        (%mem-ref32 (+ shadow (* 4 (+ (* live cols) column)))))))

(defun %console-show (view)
  "Show the screen VIEW rows back (0 the live one, with its cursor), repainting only changed cells.
Under the kernel lock, with a framebuffer."
  (let* ((block (console-block)) (old *console-view*)
         (shadow (%word (+ block #.(djos-constants:console-offset :shadow))))
         (cols (%mem-ref32 (+ block #.(djos-constants:console-offset :cols))))
         (rows (%mem-ref32 (+ block #.(djos-constants:console-offset :rows))))
         (x (%mem-ref32 (+ block #.(djos-constants:console-offset :col))))
         (y (%mem-ref32 (+ block #.(djos-constants:console-offset :row)))))
    (unless (= view old)
      ;; the cursor's cell first: it is in inverse video, which the comparison below cannot see
      (when (zerop old)
        (%console-cell x y (%console-view-cell 0 x y shadow cols) nil))
      (dotimes (row rows)
        (dotimes (column cols)
          (let ((cell (%console-view-cell view column row shadow cols)))
            (unless (= cell (%console-view-cell old column row shadow cols))
              (%console-cell column row cell nil)))))
      (when (zerop view)
        (%console-cell x y (%console-view-cell 0 x y shadow cols) t))
      (setq *console-view* view))))

(defun console-page (pages)
  "Move the screen PAGES pages back into the scrollback, or towards the live screen if negative.
Pages overlap by one row.  Without a framebuffer do nothing."
  (%with-kernel-lock
    (when (logtest (console-flags) 2)
      (let ((rows (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :rows)))))
        (%console-show (max 0 (min *scrollback-count* (+ *console-view* (* pages (max 1 (1- rows)))))))))))

(defun scrollback-start ()
  "Begin keeping the rows that scroll off the framebuffer console, unless they are kept already."
  (when (and (null *scrollback*) (logtest (console-flags) 2))
    (let ((ring (%octet-data             ; four bytes a cell
                 (make-array (* 4 +scrollback-rows+
                                (%mem-ref32 (+ (console-block) #.(djos-constants:console-offset :cols))))
                             :element-type '(unsigned-byte 8)))))
      (%with-kernel-lock
        (setq *scrollback-next* 0 *scrollback-count* 0 *console-view* 0 *scrollback* ring)))))

(defun %console-scroll (shadow cols rows clear)
  "Scroll the shadow grid up one row, saving the top one, or blank it if CLEAR, repainting only changed
cells."
  (unless clear (%scrollback-save shadow cols))
  (let next ((x 0) (y 0) (address shadow))
    (when (< y rows)
      (let ((cell (if (or clear (= (+ y 1) rows)) 32 (%mem-ref32 (+ address (* 4 cols))))))
        (unless (= cell (%mem-ref32 address))
          (%mem-set32 address cell)
          (%console-cell x y cell nil)))
      (if (= (+ x 1) cols)
          (next 0 (+ y 1) (+ address 4))
          (next (+ x 1) y (+ address 4))))))

(defun %console-put (shadow cols x y cell)
  "Store CELL at X, Y of the shadow and draw it.  If that cuts a wide character in two, blank the half that
is left."
  (flet ((store (x cell)
           (%mem-set32 (+ shadow (* 4 (+ (* y cols) x))) cell)
           (%console-cell x y cell nil))
         (right? (x)
           (logtest (%mem-ref32 (+ shadow (* 4 (+ (* y cols) x)))) +cell-right+)))
    (when (and (plusp x) (right? x) (not (logtest cell +cell-right+)))
      (store (1- x) 32))
    (when (and (< (1+ x) cols) (right? (1+ x)))
      (store (1+ x) 32))
    (store x cell)))

(defvar *console-cursor-waits* nil
  "True while CONSOLE-STRING gives the grid characters, between which no cursor is drawn.  Under the kernel lock.")

(defun %console-grid-character (code &optional wrap-back)
  "Process the character CODE on the text grid, updating the shadow, scrolling and drawing the cursor.  A
wide character takes two cells, and goes to the next row if only one is left."
  (let* ((block (console-block))
         (shadow (%word (+ block #.(djos-constants:console-offset :shadow))))
         (cols (%mem-ref32 (+ block #.(djos-constants:console-offset :cols))))
         (rows (%mem-ref32 (+ block #.(djos-constants:console-offset :rows))))
         (col (+ block #.(djos-constants:console-offset :col)))
         (row (+ block #.(djos-constants:console-offset :row)))
         (x (%mem-ref32 col)) (y (%mem-ref32 row)))
    (flet ((cell (x y) (%mem-ref32 (+ shadow (* 4 (+ (* y cols) x)))))
           (next-row ()
             (setq x 0)
             (if (= (+ y 1) rows)
                 (%console-scroll shadow cols rows nil)
                 (incf y))))
      (cond ((>= code 32)
             (let* ((wide? (and (= (console-columns code) 2) (> cols 1)))
                    (pen *console-pen*)
                    ;; bold shows as bright
                    (color (if (= code 32) 0 (ash (if (logtest pen 32) (logior (logand pen 15) 16) pen) +cell-color-shift+))))
               (when (and wide? (= (1+ x) cols))
                 (%console-put shadow cols x y (logior 32 +cell-pad+))
                 (next-row))
               (%console-put shadow cols x y (logior code color))
               (incf x)
               (when wide?
                 (%console-put shadow cols x y (logior code +cell-right+ color))
                 (incf x))))
            (t
             (%console-cell x y (cell x y) nil)
             (case code
               (8 (cond ((plusp x) (decf x))
                        ((and wrap-back (plusp y))
                         (decf y)
                         (setq x (1- cols))
                         ;; line editing counts characters' cells, not the one a wide character skipped
                         (when (and (plusp x) (logtest (cell x y) +cell-pad+)) (decf x)))))
               (9 (setq x (logand (+ x 8) -8)))
               (10 (setq x cols))
               (12 (%console-scroll shadow cols rows t) (setq x 0 y 0))
               (13 (setq x 0)))))
      (when (>= x cols) (next-row))
      (%word-set col x)
      (%word-set row y)
      (unless *console-cursor-waits* (%console-cell x y (cell x y) t)))))

(defun utf-8-second-byte? (lead-bits left byte)
  "Whether BYTE may follow a lead byte with the payload LEAD-BITS that announced LEFT more: false for
overlong forms, surrogates and codes above #x10FFFF."
  (cond ((= left 2) (case lead-bits (0 (>= byte #xA0)) (#xD (< byte #xA0)) (t t)))
        ((= left 3) (case lead-bits (0 (>= byte #x90)) (4 (< byte #x90)) (t t)))
        (t t)))

(defun pen-with-parameter (pen parameter)
  "PEN after the parameter PARAMETER of ESC [ ... m: 0 resets it, 1 and 22 turn bold on and off, 30-37 and 90-97 choose a
color, 39 the usual one.  Others change nothing, but 38 and 48, whose arguments would look like parameters, give NIL."
  (cond ((null pen) nil)
        ((= parameter 0) 0)
        ((= parameter 1) (logior pen 32))
        ((= parameter 22) (logand pen 31))
        ((<= 30 parameter 37) (logior (logand pen 32) (- parameter 29)))
        ((= parameter 39) (logand pen 32))
        ((<= 90 parameter 97) (logior (logand pen 32) 16 (- parameter 89)))
        ((or (= parameter 38) (= parameter 48)) nil)
        (t pen)))

(defun %console-escape (byte)
  "Take BYTE if it belongs to an escape sequence, and return whether it does (D216).  Colors, ESC [ ... m, set the pen; the
grid has no use for the others and drops them.  A byte that cannot go on a sequence ends it and is not taken.  Under the
kernel lock."
  (cond ((= byte 27) (setq *console-escape* :start) t)
        ((null *console-escape*) nil)
        ((not (<= 32 byte 126)) (setq *console-escape* nil) nil)
        ((eq *console-escape* :start)
         (cond ((= byte 91) (setq *console-escape* :parameters *console-parameter* 0 *console-next-pen* *console-pen*))
               ((>= byte 48) (setq *console-escape* nil))) ; else more of it is to come
         t)
        ((<= 48 byte 57)
         (setq *console-parameter* (min 9999 (+ (* 10 *console-parameter*) (- byte 48))))
         t)
        ((= byte 59)
         (setq *console-next-pen* (pen-with-parameter *console-next-pen* *console-parameter*) *console-parameter* 0)
         t)
        ((< byte 64) (setq *console-next-pen* nil) t) ; a private sequence
        (t (when (= byte 109)
             (setq *console-pen* (or (pen-with-parameter *console-next-pen* *console-parameter*) *console-pen*)))
           (setq *console-escape* nil)
           t)))

(defun %console-grid-utf-8 (byte wrap-back)
  "Give the text grid the character BYTE completes, if any (D187).  A malformed or interrupted sequence is
one replacement character, and the byte that interrupted it counts afresh.  Under the kernel lock."
  (cond ((and (plusp *console-utf-8-left*) (= (logand byte #xC0) #x80)
              (utf-8-second-byte? *console-utf-8-code* *console-utf-8-left* byte))
         (setq *console-utf-8-code* (logior (ash *console-utf-8-code* 6) (logand byte #x3F))
               *console-utf-8-left* (1- *console-utf-8-left*))
         (when (zerop *console-utf-8-left*) (%console-grid-character *console-utf-8-code* wrap-back)))
        (t
         (when (plusp *console-utf-8-left*)
           (setq *console-utf-8-left* 0)
           (%console-grid-character #xFFFD))
         (let ((left (utf-8-bytes-after byte)))
           (cond ((%console-escape byte))
                 ((< byte #x80) (%console-grid-character byte wrap-back))
                 ((zerop left) (%console-grid-character #xFFFD))
                 (t (setq *console-utf-8-code* (logand byte (ash #x3F (- left)))
                          *console-utf-8-left* left)))))))

(defun console-byte (byte &optional wrap-back)
  "Keep the cursor, shadow and UART newline state consistent. Only line editing backs over wraps.
COM1 gets BYTE as it is; the grid gets characters, and returns to the live screen first."
  (%with-kernel-lock
    (let ((flags (console-flags)))
      (console-serial byte flags)
      (when (logtest flags 2)
        (unless (zerop *console-view*) (%console-show 0))
        (%console-grid-utf-8 byte wrap-back)))))

(defconstant +console-string-piece+ 32 "How many characters CONSOLE-STRING writes without letting go of the kernel lock.")

(defun console-string (string start end)
  "Write the characters of STRING from START below END as CONSOLE-BYTE would their UTF-8 bytes, but COM1 gets many at once,
and the cursor is drawn once a piece (D238)."
  (do ((from start (+ from +console-string-piece+))) ((>= from end))
    (let ((to (min end (+ from +console-string-piece+))))
      (%with-kernel-lock
        (let ((flags (console-flags)) (held 0))
          (when (logtest flags 1)
            (do ((i from (+ i 1))) ((= i to))
              (call-with-utf-8 (lambda (byte) (setq held (serial-hold byte held))) (char string i)))
            (serial-flush held))
          (when (logtest flags 2)
            (unless (zerop *console-view*) (%console-show 0))
            (setq *console-cursor-waits* t)
            (do ((i from (+ i 1))) ((= i to))
              (when (= i (1- to)) (setq *console-cursor-waits* nil))
              (call-with-utf-8 (lambda (byte) (%console-grid-utf-8 byte nil)) (char string i)))))))))
