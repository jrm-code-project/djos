;;; -*- mode: lisp; -*-
;;;; Modal and modeless dialogs of Win32 programs (D155): DialogBoxParam and its kin, MessageBox, and the dialog
;;;; item functions.  A dialog is a top-level W-WINDOW (win32-gui.lisp) whose procedure is Lisp: it calls the
;;;; program's DLGPROC and, for what that leaves, does DefDlgProc's work.  Its controls are W-CONTROLs: push
;;;; buttons, check boxes, radio buttons, group boxes, static text, single- and multi-line edit fields, list
;;;; boxes, combo boxes, and comctl32's progress bars, trackbars and up-down controls.  They have handles, which
;;;; the dialog item functions and SendMessage take, but are drawn and hit by the dialog itself.  Mnemonics
;;;; (&Letter) work with Alt, and without it when the focus is not in a field that takes text.  A modal dialog
;;;; runs its own message loop on the program's Lisp thread until EndDialog, its owner window disabled meanwhile:
;;;; the program's other windows still paint and get timers, but their input is dropped.  Templates are
;;;; DLGTEMPLATE or DLGTEMPLATEEX, from the image's RT_DIALOG resources or from memory; dialog units are two
;;;; pixels each way, the kernel font being 8 by 16.  For tests and the listener, WIN32-CLICK-CONTROL presses a
;;;; dialog's control by its text, WIN32-CHOOSE picks an item of a list or combo box, and WIN32-TYPE types into
;;;; the focused field.

(in-package "DJOS-SYSTEM")

;;; ---- state

(defstruct (w-control (:conc-name w-control/) (:predicate w-control?)
                      (:constructor make-w-control (handle dialog id kind style x y width height text))
                      (:copier nil))
  "A control of a dialog: its handle and ID, KIND (:BUTTON :DEFAULT-BUTTON :CHECKBOX :RADIO :GROUP :STATIC
:EDIT :LIST :COMBO :PROGRESS :TRACKBAR :UPDOWN :OTHER), window style, rectangle in the dialog's client pixels
(an up-down control moves beside its buddy), text, check state and limit; a list or combo box's ITEMS, (text .
data) each, SELECTION (-1: none), first row in sight TOP and, for a combo box, whether it is DROPPED down; the
range LOW to HIGH, POSITION and STEP of a progress bar, trackbar or up-down control; an up-down's BUDDY.  A control
is a window (D156): VISIBLE or not, and its PROCEDURE is its class's (NIL) or a subclass's in ring 3."
  (handle nil :read-only t) dialog (id nil :read-only t) (kind nil :read-only t) ; DIALOG: SetParent may move it (D158)
  (style nil :read-only t) x y width height
  (text "")
  (check 0)
  (enabled t)
  (read-only nil)
  (limit 30000)
  (items (make-array 0 :adjustable t :fill-pointer t))
  (selection -1)
  (top 0)
  (dropped nil)
  (low 0) (high 100) (position 0) (step 10)
  (buddy nil)
  (visible t)
  (procedure nil)                       ; a subclass's ring-3 address (SetWindowLongPtr), NIL: the class's own (D156)
  (longs '())                           ; SetWindowLongPtr's other values, (index . value) each
  (colors nil)                          ; its window's WM_CTLCOLOR* answer (D158): (ink . paper) pixels, or NIL
  (parent nil)                          ; the control it is a child of (D159), or NIL: its window
  (wide t)                              ; made by CreateWindowExW (or a template): its notifications' text is UTF-16
  (extra nil))                          ; a common control's own state (win32-common.lisp, D159)

(defstruct (w-dialog (:conc-name w-dialog/) (:predicate w-dialog?) (:constructor make-w-dialog (procedure modal?))
                     (:copier nil))
  "A dialog: its window, the program's DLGPROC (an address, or a Lisp function for MessageBox), its controls in
template order, the focused one, the owner window a modal dialog disabled and, once EndDialog is called, the
result.  An ordinary window with child controls has one too, not REAL? (D156): it hosts the controls."
  (window nil)
  (procedure nil :read-only t)
  (modal? nil :read-only t)
  (controls '())
  (focus nil)
  (pressed nil)                         ; the control the left button went down on
  (owner nil)
  (real? t)                             ; NIL: the host of the child controls of an ordinary window (D156)
  (paper nil)                           ; WM_CTLCOLORDLG's background pixel (D158), or NIL
  (ended nil)
  (result 0))

(defvar *w-dialogs* (make-hash-table) "A dialog's window handle -> its W-DIALOG, for every program (D155).")
(defvar *w-controls* (make-hash-table) "A control's handle -> its W-CONTROL, for every program (D155).")

(defun w-dialog-of (handle)
  "The dialog whose window is HANDLE, or NIL."
  (gethash handle *w-dialogs*))
(defun w-control-of (handle)
  "The control whose handle is HANDLE, or NIL."
  (gethash handle *w-controls*))

(defun w-dialog-control (dialog id)
  "DIALOG's control with ID (compared in 16 bits, as Windows does for IDs like IDC_STATIC), or NIL."
  (find (ldb (byte 16 0) id) (w-dialog/controls dialog) :key (lambda (c) (ldb (byte 16 0) (w-control/id c)))))

(defun w-dialog-item (hwnd id)
  "The control ID of the dialog HWND, or NIL."
  (let ((dialog (w-dialog-of hwnd))) (and dialog (w-dialog-control dialog id))))

(defun w-style? (control bits)
  "Whether CONTROL's style has any of BITS."
  (logtest (w-control/style control) bits))

(defun w-multiline? (control)
  "Whether CONTROL is a multi-line edit field (ES_MULTILINE)."
  (and (eq (w-control/kind control) :edit) (w-style? control 4)))

(defun w-combo-type (control)
  "A combo box's type: 1 simple (its list always shown), 2 drop-down (an edit field), 3 drop-down list."
  (logand (w-control/style control) 3))

(defun w-simple-combo? (control)
  "Whether CONTROL is a combo box whose list is always shown."
  (and (eq (w-control/kind control) :combo) (= (w-combo-type control) 1)))

;;; ---- templates

(defun w-template-reader (fetch)
  "Functions reading a template through FETCH, (offset) -> octet: u16, u32 and sz_Or_Ord at an offset, each
returning the value and the offset after it."
  (labels ((u16 (at) (values (+ (funcall fetch at) (ash (funcall fetch (1+ at)) 8)) (+ at 2)))
           (u32 (at) (values (+ (u16 at) (ash (u16 (+ at 2)) 16)) (+ at 4)))
           (text (at)
             (let ((out (make-string-output-stream)))
               (let next ((at at))
                 (let ((unit (u16 at)))
                   (if (zerop unit)
                       (values (get-output-stream-string out) (+ at 2))
                       (progn (write-char (code-char unit) out) (next (+ at 2))))))))
           (name (at)
             (let ((first (u16 at)))
               (cond ((zerop first) (values nil (+ at 2)))
                     ((= first #xFFFF) (values (u16 (+ at 2)) (+ at 4)))
                     (t (text at))))))
    (list #'u16 #'u32 #'text #'name)))

(defun w-parse-template (fetch)
  "Parse the DLGTEMPLATE or DLGTEMPLATEEX that FETCH, (offset) -> octet, reads: (style x y cx cy title items),
each item (style x y cx cy id class title), CLASS an ordinal or an upper-case name, TITLE a string or NIL."
  (destructuring-bind (u16 u32 text name) (w-template-reader fetch)
    (declare (ignore text))
    (labels ((s16 (at) (let ((v (funcall u16 at))) (if (logbitp 15 v) (- v #x10000) v)))
             (align (at) (* 4 (ceiling at 4)))
             (name-at (at) (multiple-value-bind (v next) (funcall name at) (values v next))))
      (let* ((ex? (and (= (funcall u16 0) 1) (= (funcall u16 2) #xFFFF)))
             (style (if ex? (funcall u32 12) (funcall u32 0)))
             (count (funcall u16 (if ex? 16 8)))
             (box (if ex? 18 10))
             (at (+ box 8)))
        (multiple-value-bind (menu at) (name-at at)
          (declare (ignore menu))
          (multiple-value-bind (class at) (name-at at)
            (declare (ignore class))
            (multiple-value-bind (title at) (name-at at)
              ;; the font: a size, for DLGTEMPLATEEX a weight, italic and character set, then the face's name
              (when (logtest style #x40)
                (setq at (nth-value 1 (name-at (+ at (if ex? 6 2))))))
              (let next ((k 0) (at (align at)) (items '()))
                (if (= k count)
                    (list style (s16 box) (s16 (+ box 2)) (s16 (+ box 4)) (s16 (+ box 6))
                          (if (stringp title) title "") (reverse items))
                    (let* ((item-style (funcall u32 (if ex? (+ at 8) at)))
                           (rect (if ex? (+ at 12) (+ at 8)))
                           (id (if ex? (funcall u32 (+ at 20)) (funcall u16 (+ at 16))))
                           (after (if ex? (+ at 24) (+ at 18))))
                      (multiple-value-bind (class after) (name-at after)
                        (multiple-value-bind (item-title after) (name-at after)
                          (let* ((extra (funcall u16 after))
                                 ;; DLGITEMTEMPLATE counts its size word; DLGITEMTEMPLATEEX counts what follows
                                 (end (+ after 2 (cond ((zerop extra) 0) (ex? extra) (t (max 0 (- extra 2)))))))
                            (next (1+ k) (align end)
                                  (cons (list item-style (s16 rect) (s16 (+ rect 2)) (s16 (+ rect 4)) (s16 (+ rect 6)) id
                                              (if (stringp class) (string-upcase class) class)
                                              (and (stringp item-title) item-title))
                                        items)))))))))))))))

(defun w-image-fetch (image start)
  "A FETCH for W-PARSE-TEMPLATE over the octets IMAGE from START."
  (lambda (offset) (aref image (+ start offset))))

(defun w-memory-fetch (address)
  "A FETCH for W-PARSE-TEMPLATE over program memory from ADDRESS, read a page at a time."
  (let ((pages (make-hash-table)))
    (lambda (offset)
      (let* ((at (+ address offset)) (page (logandc2 at 4095)))
        (aref (or (gethash page pages) (setf (gethash page pages) (w-read page 4096))) (- at page))))))

(defun w-control-kind (class style)
  "The kind of a control of CLASS (an ordinal or upper-case name) and STYLE."
  (let ((class (if (stringp class)
                   (cdr (assoc class '(("BUTTON" . #x80) ("EDIT" . #x81) ("STATIC" . #x82) ("LISTBOX" . #x83)
                                       ("SCROLLBAR" . #x84) ("COMBOBOX" . #x85) ("MSCTLS_PROGRESS32" . :progress)
                                       ("MSCTLS_TRACKBAR32" . :trackbar) ("MSCTLS_UPDOWN32" . :updown)
                                       ("SYSLISTVIEW32" . :listview) ("SYSTREEVIEW32" . :treeview)
                                       ("SYSTABCONTROL32" . :tab) ("TOOLTIPS_CLASS32" . :tooltip) ("SYSLINK" . :link))
                               :test #'string=))
                   class)))
    (case class
      (#x80 (case (logand style 15)
              (0 :button) (1 :default-button) ((2 3 5 6) :checkbox) ((4 9) :radio) (7 :group) (t :button)))
      (#x81 :edit)
      (#x82 (if (member (logand style #x1F) '(3 14)) :other :static)) ; SS_ICON, SS_BITMAP
      (#x83 :list)
      (#x85 :combo)
      ((:progress :trackbar :updown :listview :treeview :tab :tooltip :link) class)
      (t :other))))

(defun w-control-ancestors (control)
  "The controls CONTROL is inside (D159), its parent first."
  (let ((parent (w-control/parent control)))
    (and parent (cons parent (w-control-ancestors parent)))))

(defun w-control-shown? (control)
  "Whether CONTROL is visible and so are the controls it is inside."
  (and (w-control/visible control) (every #'w-control/visible (w-control-ancestors control))))

(defun w-control-usable? (control)
  "Whether CONTROL is enabled and so are the controls it is inside."
  (and (w-control/enabled control) (every #'w-control/enabled (w-control-ancestors control))))

(defun w-control-children (control)
  "The controls whose parent is CONTROL, in the order they were made."
  (remove-if-not (lambda (c) (eq (w-control/parent c) control)) (w-dialog/controls (w-control/dialog control))))

(defun w-control-origin (control)
  "The point of CONTROL's host client area its position is relative to in its parent's terms: its parent control's
corner, else 0, 0."
  (let ((parent (w-control/parent control)))
    (if parent (values (w-control/x parent) (w-control/y parent)) (values 0 0))))

;;; ---- geometry

(defconstant +w-combo-field+ 24 "The height in pixels of a combo box's field, its list hanging below it.")

(defun w-list-rows (control)
  "The rows a list box shows."
  (max 1 (floor (- (w-control/height control) 4) 16)))

(defun w-combo-rows (control)
  "The rows a combo box's list shows when it is down: what its template's height leaves below the field, at most
the items there are."
  (max 1 (min (max 1 (length (w-control/items control)))
              (floor (- (w-control/height control) +w-combo-field+ 4) 16))))

(defun w-item-rows (control)
  "The rows of items CONTROL, a list or combo box, shows."
  (if (eq (w-control/kind control) :combo) (w-combo-rows control) (w-list-rows control)))

(defun w-control-rect (control)
  "CONTROL's rectangle in its dialog's client pixels as it shows now: x, y, width, height.  A combo box is its
field, and its list too when that is down."
  (values (w-control/x control) (w-control/y control) (w-control/width control)
          (if (eq (w-control/kind control) :combo)
              (if (w-control/dropped control)
                  (+ +w-combo-field+ 4 (* 16 (w-combo-rows control)))
                  (min (w-control/height control) +w-combo-field+))
              (w-control/height control))))

(defun w-track-span (control)
  "Where a trackbar's thumb travels, along its axis from the control's edge: the start and the length."
  (values 8 (max 1 (- (if (w-style? control 2) (w-control/height control) (w-control/width control)) 16))))

(defun w-clamp (control value)
  "VALUE within CONTROL's range, LOW and HIGH in either order."
  (let ((low (w-control/low control)) (high (w-control/high control)))
    (max (min low high) (min (max low high) value))))

;;; ---- text

(defun w-glyph (c)
  "The character the kernel font draws for C: itself when printable ASCII, else ?."
  (if (<= 32 (char-code c) 126) c #\?))

(defun w-plain-text (text)
  "TEXT as the kernel font draws it, with nothing special about ampersands."
  (map 'string #'w-glyph text))

(defun w-label-text (text)
  "TEXT drawn as a label: its ampersands gone (&& is one), characters outside ASCII as ?; the second value is the
index of the mnemonic character in the result, or NIL."
  (let ((out (make-string-output-stream)) (mnemonic nil))
    (let next ((i 0) (n 0))
      (when (< i (length text))
        (let ((c (char text i)))
          (cond ((and (char= c #\&) (< (1+ i) (length text)) (char= (char text (1+ i)) #\&))
                 (write-char #\& out) (next (+ i 2) (1+ n)))
                ((char= c #\&) (unless mnemonic (setq mnemonic n)) (next (1+ i) n))
                (t (write-char (w-glyph c) out) (next (1+ i) (1+ n)))))))
    (let ((string (get-output-stream-string out)))
      (values string (and mnemonic (< mnemonic (length string)) mnemonic)))))

(defun w-dialog-text (text)
  "TEXT as a label shows it, without its mnemonic ampersands."
  (values (w-label-text text)))

(defun w-mnemonic (control)
  "The mnemonic character of CONTROL's label, or NIL: buttons, check boxes, radio buttons, group boxes and static
text without SS_NOPREFIX have one."
  (when (or (member (w-control/kind control) '(:button :default-button :checkbox :radio :group))
            (and (eq (w-control/kind control) :static) (not (w-style? control #x80))))
    (multiple-value-bind (string index) (w-label-text (w-control/text control))
      (and index (char string index)))))

(defun split-sequence-of (separator string)
  "STRING's parts between the characters SEPARATOR."
  (let next ((start 0) (out '()))
    (let ((end (position separator string :start start)))
      (if end
          (next (1+ end) (cons (subseq string start end) out))
          (reverse (cons (subseq string start) out))))))

(defun w-wrap-lines (text columns)
  "TEXT's lines broken at spaces to at most COLUMNS characters each."
  (let ((lines '()))
    (dolist (paragraph (split-sequence-of #\Newline (remove #\Return text)))
      (let next ((rest paragraph))
        (if (<= (length rest) columns)
            (push rest lines)
            (let ((cut (or (position #\Space rest :end (1+ columns) :from-end t) columns)))
              (push (subseq rest 0 (max 1 cut)) lines)
              (next (string-left-trim " " (subseq rest (max 1 cut))))))))
    (reverse lines)))

(defun w-edit-columns (control)
  "The characters a line of the edit field CONTROL holds."
  (max 1 (floor (- (w-control/width control) 6) 8)))

;;; ---- drawing

(defun w-draw-bevel (canvas x y width height raised?)
  "A 3D edge around the rectangle: light above and left when RAISED?, else below and right."
  (let ((light (w-color 255 255 255)) (dark (w-color 64 64 64)))
    (fill-rectangle canvas x y width 1 (if raised? light dark))
    (fill-rectangle canvas x y 1 height (if raised? light dark))
    (fill-rectangle canvas x (+ y height -1) width 1 (if raised? dark light))
    (fill-rectangle canvas (+ x width -1) y 1 height (if raised? dark light))))

(defun w-draw-box (canvas x y width height color)
  "A one-pixel outline of the rectangle in COLOR."
  (fill-rectangle canvas x y width 1 color)
  (fill-rectangle canvas x (+ y height -1) width 1 color)
  (fill-rectangle canvas x y 1 height color)
  (fill-rectangle canvas (+ x width -1) y 1 height color))

(defun w-draw-arrow (canvas cx cy direction color)
  "A small solid triangle centered at CX, CY, pointing DIRECTION (:UP :DOWN :LEFT :RIGHT)."
  (dotimes (i 4)
    (let ((half (- 3 i)))
      (case direction
        (:down (fill-rectangle canvas (- cx half) (+ cy -2 i) (1+ (* 2 half)) 1 color))
        (:up (fill-rectangle canvas (- cx half) (- (+ cy 1) i) (1+ (* 2 half)) 1 color))
        (:right (fill-rectangle canvas (+ cx -2 i) (- cy half) 1 (1+ (* 2 half)) color))
        (:left (fill-rectangle canvas (- (+ cx 1) i) (- cy half) 1 (1+ (* 2 half)) color))))))

(defun w-ink (control)
  "The color of CONTROL's text: black, gray when it is disabled."
  (if (w-control/enabled control) (w-color 0 0 0) (w-color 128 128 128)))

(defun w-draw-label (canvas x y limit string mnemonic foreground background)
  "Draw STRING at X, Y, cut at the screen column LIMIT, underlining its MNEMONIC'th character (NIL: none)."
  (let ((s (subseq string 0 (min (length string) (max 0 (floor (- limit x) 8))))))
    (when (plusp (length s))
      (draw-string canvas x y s :foreground foreground :background background)
      (when (and mnemonic (< mnemonic (length s)))
        (fill-rectangle canvas (+ x (* 8 mnemonic)) (+ y 14) 7 1 foreground)))))

(defun w-draw-items (canvas control x y width rows top &optional (ink (w-ink control)) (paper (w-color 255 255 255)))
  "Draw ROWS rows of CONTROL's items from TOP at X, Y, WIDTH wide, in INK on PAPER, the selected one highlighted."
  (let ((items (w-control/items control)) (white (w-color 255 255 255)) (navy (w-color 0 0 128)))
    (dotimes (row rows)
      (let ((k (+ top row)) (ry (+ y (* 16 row))))
        (when (< k (length items))
          (let ((selected? (= k (w-control/selection control))))
            (fill-rectangle canvas x ry width 16 (if selected? navy paper))
            (w-draw-label canvas (+ x 2) ry (+ x width) (w-plain-text (car (aref items k))) nil
                          (if selected? white ink) (if selected? navy paper))))))))

(defun w-control-pieces (control)
  "The rectangles of the screen CONTROL may draw on (D159): its window's visible pieces (W-VISIBLE-PIECES) within
the controls it is inside."
  (let* ((window (w-dialog/window (w-control/dialog control))) (origin (w-client-rect window)))
    (fold-left (lambda (pieces parent)
                 (multiple-value-bind (x y width height) (w-control-rect parent)
                   (let ((x1 (+ (first origin) x)) (y1 (+ (second origin) y)))
                     (w-region-intersect pieces (list (list x1 y1 (+ x1 width) (+ y1 height)))))))
               (w-visible-pieces window)
               (w-control-ancestors control))))

(defvar *w-pieces* nil
  "While a control is drawn, all the rectangles of the screen it may draw on (D160), *CANVAS-CLIP* being one of
them: a program that draws an item (owner or custom drawing) is called once with a DC bounded by all.")

(defun w-draw-control (dialog control)
  "Draw CONTROL of DIALOG on the screen, in its window's client area, unless it is hidden: one piece of what it may
draw on at a time (*CANVAS-CLIP*).  A control whose drawing calls the program (D160: W-COMMON-CALLS-PROGRAM?) is
drawn on the paint path only; elsewhere its rectangle becomes part of its window's region to paint.  The windows
inside it (D160) are painted again after it."
  (when (w-control-shown? control)
    (if (and (not *w-painting*) (w-common-calls-program? control))
        (multiple-value-bind (x y width height) (w-control-rect control)
          (w-invalidate (w-dialog/window dialog) (list x y (+ x width) (+ y height)) nil))
        (let ((pieces (w-control-pieces control)))
          (cond ((null pieces))
                ((member (w-control/kind control) '(:listview :treeview :tab))
                 ;; once, each part drawn on every piece (W-EACH-PIECE), the program called once for what it draws
                 (let ((*canvas-clip* nil) (*w-pieces* pieces)) (w-paint-control dialog control)))
                (t (dolist (piece pieces)
                     (let ((*canvas-clip* piece) (*w-pieces* pieces)) (w-paint-control dialog control)))))
          (dolist (window (w-contained-windows control)) (w-invalidate window nil t))))))

(defun w-contained-windows (control)
  "The windows inside CONTROL (D160), whose container it is."
  (remove control *w-windows* :key #'w-window/container :test-not #'eq))

(defun w-paint-control (dialog control)
  "Draw CONTROL of DIALOG on the screen, in its window's client area."
  (destructuring-bind (cx cy cx2 cy2) (w-client-rect (w-dialog/window dialog))
    (multiple-value-bind (rx ry rw rh) (w-control-rect control)
      (let* ((canvas (w-screen))
             (x (+ cx rx)) (y (+ cy ry))
             (width (max 0 (min rw (- cx2 x)))) (height (max 0 (min rh (- cy2 y))))
             (gray (w-color 192 192 192)) (white (w-color 255 255 255)) (black (w-color 0 0 0))
             (navy (w-color 0 0 128))
             (colors (w-control/colors control))
             (ink (if (and colors (w-control/enabled control)) (car colors) (w-ink control)))
             (face (if colors (cdr colors) (or (w-dialog/paper dialog) gray)))   ; behind labels, and buttons' faces
             (field (if colors (cdr colors) white))                              ; inside fields and lists
             (focus? (eq control (w-dialog/focus dialog))))
        (when (and (plusp width) (plusp height))
          (case (w-control/kind control)
            ((:button :default-button)
             (multiple-value-bind (text mnemonic) (w-label-text (w-control/text control))
               (fill-rectangle canvas x y width height (if colors face gray))
               (when (or (eq (w-control/kind control) :default-button) focus?) (w-draw-box canvas x y width height black))
               (w-draw-bevel canvas (1+ x) (1+ y) (- width 2) (- height 2) (not (eq control (w-dialog/pressed dialog))))
               (w-draw-label canvas (+ x (max 2 (floor (- width (* 8 (length text))) 2))) (+ y (max 0 (floor (- height 16) 2)))
                             (+ x width) text mnemonic ink (if colors face gray))))
            ((:checkbox :radio)
             (multiple-value-bind (text mnemonic) (w-label-text (w-control/text control))
               (let ((by (+ y (max 0 (floor (- height 12) 2)))))
                 (fill-rectangle canvas x y width height face)
                 (fill-rectangle canvas x by 12 12 white)
                 (w-draw-bevel canvas x by 12 12 nil)
                 (unless (zerop (w-control/check control)) (fill-rectangle canvas (+ x 3) (+ by 3) 6 6 ink))
                 (w-draw-label canvas (+ x 16) (+ y (max 0 (floor (- height 16) 2))) (+ x width) text mnemonic ink face)
                 (when focus? (fill-rectangle canvas (+ x 16) (+ y height -1) (min (- width 16) (* 8 (length text))) 1 black)))))
            (:group
             (multiple-value-bind (text mnemonic) (w-label-text (w-control/text control))
               (let ((line (w-color 128 128 128)))
                 (w-draw-box canvas x (+ y 8) width (- height 8) line)
                 (w-draw-label canvas (+ x 8) y (+ x width) text mnemonic ink face))))
            (:static
             (multiple-value-bind (text mnemonic)
                 (if (w-style? control #x80) (w-plain-text (w-control/text control)) (w-label-text (w-control/text control)))
               (fill-rectangle canvas x y width height face)
               (let ((lines (w-wrap-lines text (max 1 (floor width 8)))) (align (logand (w-control/style control) 3)))
                 (loop for line in lines for ty from y by 16 for first = t then nil
                       while (<= (+ ty 16) (+ y (max height 16)))
                       do (w-draw-label canvas (case align
                                                 (1 (+ x (max 0 (floor (- width (* 8 (length line))) 2))))
                                                 (2 (+ x (max 0 (- width (* 8 (length line))))))
                                                 (t x))
                                        ty (+ x width) line (and first mnemonic) ink face)))))
            (:edit
             (fill-rectangle canvas x y width height (cond (colors field) ((w-control/read-only control) gray) (t white)))
             (w-draw-bevel canvas x y width height nil)
             (let* ((background (cond (colors field) ((w-control/read-only control) gray) (t white)))
                    (text (w-control/text control))
                    (shown (if (w-style? control #x20) (make-string (length text) :initial-element #\*) (w-plain-text text)))
                    (columns (w-edit-columns control)))
               (if (w-multiline? control)
                   (let* ((rows (max 1 (floor (- height 4) 16)))
                          (lines (w-wrap-lines shown columns))
                          (visible (last lines rows)))
                     (loop for line in visible for ty from (+ y 2) by 16
                           do (w-draw-label canvas (+ x 3) ty (+ x width) line nil ink background))
                     (when focus?
                       (fill-rectangle canvas (+ x 3 (* 8 (length (car (last visible))))) (+ y 2 (* 16 (1- (length visible)))) 1 16 black)))
                   (let* ((room (max 0 (- columns 1)))
                          (visible (if (> (length shown) room) (subseq shown (- (length shown) room)) shown))
                          (ty (+ y (max 0 (floor (- height 16) 2)))))
                     (if (and focus? (w-edit-all? control))
                         (w-draw-label canvas (+ x 3) ty (+ x width) visible nil white navy)
                         (w-draw-label canvas (+ x 3) ty (+ x width) visible nil ink background))
                     (when focus? (fill-rectangle canvas (+ x 3 (* 8 (length visible))) ty 1 16 black))))))
            (:list
             (fill-rectangle canvas x y width height field)
             (w-draw-bevel canvas x y width height nil)
             (w-draw-items canvas control (+ x 2) (+ y 2) (- width 4) (min (w-list-rows control) (floor (- height 4) 16))
                           (w-control/top control) ink field)
             (when focus? (w-draw-box canvas (1+ x) (1+ y) (- width 2) (- height 2) (w-color 128 128 128))))
            (:combo
             (let* ((field-color field) (field (min height +w-combo-field+)) (bx (+ x width -18))
                    (highlight? (and focus? (= (w-combo-type control) 3))))
               (fill-rectangle canvas x y width field field-color)
               (w-draw-bevel canvas x y width field nil)
               (fill-rectangle canvas bx (+ y 2) 16 (- field 4) gray)
               (w-draw-bevel canvas bx (+ y 2) 16 (- field 4) t)
               (w-draw-arrow canvas (+ bx 8) (+ y (floor field 2)) :down black)
               (let ((ty (+ y (max 0 (floor (- field 16) 2)))) (text (w-plain-text (w-control/text control))))
                 (when highlight? (fill-rectangle canvas (+ x 2) ty (- width 22) 16 navy))
                 (w-draw-label canvas (+ x 3) ty bx text nil (if highlight? white ink) (if highlight? navy field-color))
                 (when (and focus? (= (w-combo-type control) 2))
                   (fill-rectangle canvas (+ x 3 (* 8 (min (length text) (floor (- width 24) 8)))) ty 1 16 black)))
               (when (and (w-control/dropped control) (> height field))
                 (fill-rectangle canvas x (+ y field) width (- height field) field-color)
                 (w-draw-box canvas x (+ y field) width (- height field) black)
                 (w-draw-items canvas control (+ x 2) (+ y field 2) (- width 4) (w-combo-rows control) (w-control/top control)
                               ink field-color))))
            (:progress
             (fill-rectangle canvas x y width height face)
             (w-draw-bevel canvas x y width height nil)
             (let* ((low (min (w-control/low control) (w-control/high control)))
                    (span (abs (- (w-control/high control) (w-control/low control))))
                    (done (if (plusp span) (floor (* (- width 4) (- (w-clamp control (w-control/position control)) low)) span) 0)))
               (when (plusp done) (fill-rectangle canvas (+ x 2) (+ y 2) done (- height 4) navy))))
            (:trackbar
             (fill-rectangle canvas x y width height face)
             (multiple-value-bind (start length) (w-track-span control)
               (let* ((low (w-control/low control)) (span (- (w-control/high control) low))
                      (at (+ start (if (zerop span) 0 (round (* length (- (w-control/position control) low)) span)))))
                 (if (w-style? control 2)
                     (progn (w-draw-bevel canvas (+ x (floor width 2) -2) (+ y start) 4 length nil)
                            (fill-rectangle canvas (+ x 2) (+ y at -5) (- width 4) 10 gray)
                            (w-draw-bevel canvas (+ x 2) (+ y at -5) (- width 4) 10 t))
                     (progn (w-draw-bevel canvas (+ x start) (+ y (floor height 2) -2) length 4 nil)
                            (fill-rectangle canvas (+ x at -5) (+ y 2) 10 (- height 4) gray)
                            (w-draw-bevel canvas (+ x at -5) (+ y 2) 10 (- height 4) t)))))
             (when focus? (fill-rectangle canvas x (+ y height -1) width 1 black)))
            (:updown
             (if (w-style? control #x40)       ; UDS_HORZ
                 (let ((half (floor width 2)))
                   (fill-rectangle canvas x y width height gray)
                   (w-draw-bevel canvas x y half height t)
                   (w-draw-bevel canvas (+ x half) y (- width half) height t)
                   (w-draw-arrow canvas (+ x (floor half 2)) (+ y (floor height 2)) :left ink)
                   (w-draw-arrow canvas (+ x half (floor (- width half) 2)) (+ y (floor height 2)) :right ink))
                 (let ((half (floor height 2)))
                   (fill-rectangle canvas x y width height gray)
                   (w-draw-bevel canvas x y width half t)
                   (w-draw-bevel canvas x (+ y half) width (- height half) t)
                   (w-draw-arrow canvas (+ x (floor width 2)) (+ y (floor half 2)) :up ink)
                   (w-draw-arrow canvas (+ x (floor width 2)) (+ y half (floor (- height half) 2)) :down ink))))
            (t (w-paint-common dialog control canvas x y width height ink face field focus?))))))))

(defun w-control-order (dialog)
  "DIALOG's controls in drawing order (D159): those of its window in the order they were made, each followed by
the controls inside it."
  (let ((controls (w-dialog/controls dialog)))
    (let walk ((parent nil))
      (mapcan (lambda (c) (cons c (walk c)))
              (remove-if-not (lambda (c) (eq (w-control/parent c) parent)) controls)))))

(defun w-draw-controls (dialog)
  "Draw every control of DIALOG, those inside one after it, a combo box's list that is down last."
  (let ((order (w-control-order dialog)))
    (dolist (control order)
      (unless (w-control/dropped control) (w-draw-control dialog control)))
    (dolist (control order)
      (when (w-control/dropped control) (w-draw-control dialog control)))))

(defun w-draw-dialog (dialog)
  "Draw DIALOG's client background and every control."
  (let ((window (w-dialog/window dialog)))
    (when (w-window/visible window)
      (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
        ;; not over its child windows (D158's template items) or what covers it
        (dolist (piece (w-visible-pieces window))
          (let ((*canvas-clip* piece))
            (fill-rectangle (w-screen) x1 y1 (- x2 x1) (- y2 y1) (or (w-dialog/paper dialog) (w-color 192 192 192))))))
      (w-draw-controls dialog))))

(defun w-ctlcolor-message (control)
  "The WM_CTLCOLOR* message CONTROL's window is asked for its colors by, or NIL."
  (case (w-control/kind control)
    (:edit (if (or (w-control/read-only control) (not (w-control/enabled control))) #x138 #x133)) ; STATIC, EDIT
    ((:list :combo) #x134)                                                                   ; LISTBOX
    ((:button :default-button) #x135)                                                        ; BTN
    ((:static :group :checkbox :radio :progress :trackbar :tab) #x138)                       ; STATIC
    (t nil)))

(defun w-ask-colors (dialog)
  "Ask DIALOG's window for its controls' colors and, for a dialog, its own (D158): WM_CTLCOLOR* with a DC on the
window and the control's handle; a brush answered gives the paper and the DC's text color the ink, 0 the defaults.
Only on the paint path, from the program's Lisp thread, since the window's procedure runs."
  (let* ((window (w-dialog/window dialog)) (gui (current-w-gui)))
    (flet ((ask (message handle)
             (let* ((dc (make-w-dc window 0)) (dc-handle (w-new-handle dc))
                    (brush (ldb (byte 64 0) (w-send window message dc-handle handle))))
               (remhash dc-handle (w-gui/handles gui))
               (and (/= brush 0) (cons (w-colorref-pixel (w-dc/text-color dc)) (w-brush-color brush))))))
      (when (w-dialog/real? dialog)
        (setf (w-dialog/paper dialog) (cdr (ask #x136 (w-window/handle window)))))          ; WM_CTLCOLORDLG
      (dolist (control (w-dialog/controls dialog))
        (let ((message (w-ctlcolor-message control)))
          ;; a control inside another asks that one, whose class procedure has no colors (D159)
          (when (and message (w-control-shown? control))
            (setf (w-control/colors control)
                  (if (w-control/parent control)
                      (let ((brush (and (w-control/procedure (w-control/parent control))
                                        (let* ((dc (make-w-dc window 0)) (dc-handle (w-new-handle dc))
                                               (b (ldb (byte 64 0) (w-send-control (w-control/parent control) message dc-handle
                                                                                   (w-control/handle control)))))
                                          (remhash dc-handle (w-gui/handles gui))
                                          (and (/= b 0) (cons (w-colorref-pixel (w-dc/text-color dc)) (w-brush-color b)))))))
                        brush)
                      (ask message (w-control/handle control))))))))))

(defun w-redraw-control (control)
  "Draw CONTROL again, its dialog being visible, then the controls inside it (D160), and any combo box's list that
is down over it."
  (let ((dialog (w-control/dialog control)))
    (when (w-window/visible (w-dialog/window dialog))
      (let draw ((c control))
        (w-draw-control dialog c)
        (mapc #'draw (w-control-children c)))
      (dolist (c (w-dialog/controls dialog))
        (when (and (w-control/dropped c) (not (eq c control))) (w-draw-control dialog c))))))

;;; ---- the dialog's procedure

(defun w-dialog-call (dialog message wparam lparam)
  "Give the message to DIALOG's DLGPROC: true when it handled it."
  (let ((procedure (w-dialog/procedure dialog)) (hwnd (w-window/handle (w-dialog/window dialog))))
    (cond ((null procedure) nil)
          ((functionp procedure) (funcall procedure dialog message wparam lparam))
          (t (/= (ldb (byte 32 0) (%w-call-back procedure hwnd message wparam lparam)) 0)))))

(defun w-dialog-command (dialog id code control)
  "Send DIALOG a WM_COMMAND from the control CONTROL (NIL: none) with ID and the notification CODE; a control inside
another sends it to that one's procedure instead (D159), as Windows does."
  (let ((parent (and control (w-control/parent control)))
        (wparam (logior (ldb (byte 16 0) id) (ash code 16))) (lparam (if control (w-control/handle control) 0)))
    (if parent
        (w-send-control parent #x111 wparam lparam)
        (w-send (w-dialog/window dialog) #x111 wparam lparam))))

(defun w-notify-scroll (dialog control message code position)
  "Send DIALOG the scroll MESSAGE (WM_HSCROLL or WM_VSCROLL) from CONTROL: CODE with POSITION (for
SB_THUMBPOSITION), then SB_ENDSCROLL."
  (let ((window (w-dialog/window dialog)) (handle (w-control/handle control)) (parent (w-control/parent control)))
    (flet ((tell (wparam) (if parent (w-send-control parent message wparam handle) (w-send window message wparam handle))))
      (tell (logior code (if (= code 4) (ash (ldb (byte 16 0) position) 16) 0)))
      (tell 8))))

(defun w-set-focus (dialog control)
  "Move DIALOG's focus to CONTROL (or NIL), drawing both; the control that had it."
  (let ((old (w-dialog/focus dialog)))
    (unless (eq old control)
      (setf (w-dialog/focus dialog) control)
      (when old (w-redraw-control old))
      (when control (w-redraw-control control)))
    old))

(defun w-focusable? (control)
  "Whether CONTROL can take the focus: enabled and not a label, picture or progress bar."
  (and (w-control-usable? control) (w-control-shown? control)
       (not (member (w-control/kind control) '(:static :group :other :progress :updown :tooltip)))))

(defun w-tab-stops (dialog)
  "DIALOG's enabled controls that take the focus: WS_TABSTOP ones, else every one that can."
  (let ((focusable (remove-if-not #'w-focusable? (w-dialog/controls dialog))))
    (or (remove-if-not (lambda (c) (w-style? c #x10000)) focusable) focusable)))

(defun w-radio-group (dialog control)
  "The radio buttons of CONTROL's group in DIALOG: from the last control with WS_GROUP before it to the next."
  (let* ((controls (w-dialog/controls dialog))
         (k (position control controls))
         (start (or (position-if (lambda (c) (w-style? c #x20000)) controls :end (1+ k) :from-end t) 0))
         (end (or (position-if (lambda (c) (w-style? c #x20000)) controls :start (1+ k)) (length controls))))
    (remove-if-not (lambda (c) (eq (w-control/kind c) :radio)) (subseq controls start end))))

(defun w-control-click (dialog control)
  "CONTROL of DIALOG is clicked: an automatic check box toggles, an automatic radio button is checked and its
group's others not, then the dialog gets BN_CLICKED."
  (when (w-control/enabled control)
    (case (logand (w-control/style control) 15)
      ((3 6) (setf (w-control/check control) (if (zerop (w-control/check control)) 1 0)) (w-redraw-control control))
      (9 (dolist (c (w-radio-group dialog control))
           (setf (w-control/check c) (if (eq c control) 1 0))
           (w-redraw-control c))))
    (when (member (w-control/kind control) '(:button :default-button :checkbox :radio))
      (w-dialog-command dialog (w-control/id control) 0 control))))

(defun w-default-id (dialog)
  "The ID Enter commands: the default push button's, else IDOK."
  (let ((button (find :default-button (w-dialog/controls dialog) :key #'w-control/kind)))
    (if button (w-control/id button) 1)))

(defun w-control-at (dialog x y)
  "The enabled control of DIALOG at the client point X, Y that takes clicks, or NIL; a combo box's list that is
down comes first."
  (labels ((inside? (c)
             (and (w-control/visible c)
                  (multiple-value-bind (cx cy width height) (w-control-rect c)
                    (and (<= cx x) (< x (+ cx width)) (<= cy y) (< y (+ cy height))))))
           (hit? (c)
             (and (w-control/enabled c) (inside? c) (not (member (w-control/kind c) '(:static :group :other :progress :tooltip)))))
           (among (controls)
             ;; the first control there, a control inside it first (D159)
             (some (lambda (c) (and (inside? c) (w-control/enabled c)
                                    (or (among (w-control-children c)) (and (hit? c) c))))
                   controls)))
    (or (find-if (lambda (c) (and (w-control/dropped c) (hit? c) (w-control-shown? c))) (w-dialog/controls dialog))
        (among (remove-if (lambda (c) (w-control/parent c)) (w-dialog/controls dialog))))))

;;; ---- edit fields

(defun w-edit-change (dialog control text)
  "Set the edit field (or editable combo box) CONTROL's TEXT, draw it and tell DIALOG: EN_CHANGE, CBN_EDITCHANGE."
  (setf (w-control/text control) text)
  (w-redraw-control control)
  (w-dialog-command dialog (w-control/id control) (if (eq (w-control/kind control) :combo) 5 #x300) control))

(defun w-edit-all? (control)
  "Whether the whole text of the edit field CONTROL is selected (EM_SETSEL from 0 to the end, D160), so that typing
replaces it."
  (eq (w-control/selection control) :all))

(defun w-edit-insert (dialog control string)
  "Append STRING to the field CONTROL as typing does, replacing its text when all of it is selected: within its
limit, unless it is read-only."
  (when (and (w-edit-all? control) (not (w-control/read-only control)))
    (setf (w-control/selection control) -1 (w-control/text control) ""))
  (let ((text (w-control/text control)))
    (unless (or (w-control/read-only control) (> (+ (length text) (length string)) (w-control/limit control)))
      (w-edit-change dialog control (concatenate 'string text string)))))

(defun w-edit-type (dialog control code)
  "The character CODE typed into the field CONTROL: ES_NUMBER takes digits only; ES_UPPERCASE and ES_LOWERCASE
change its case."
  (let ((c (code-char code)) (edit? (eq (w-control/kind control) :edit)))
    (unless (and edit? (w-style? control #x2000) (not (digit-char-p c)))
      (w-edit-insert dialog control
                     (string (cond ((and edit? (w-style? control 8)) (char-upcase c))
                                   ((and edit? (w-style? control #x10)) (char-downcase c))
                                   (t c)))))))

(defun w-edit-backspace (dialog control)
  "Backspace in the field CONTROL: its last character goes, or its last line break; all of it when all is selected."
  (let* ((text (w-control/text control)) (n (length text)))
    (unless (or (zerop n) (w-control/read-only control))
      (w-edit-change dialog control
                     (cond ((w-edit-all? control) (setf (w-control/selection control) -1) "")
                           ((and (> n 1) (string= (subseq text (- n 2)) (coerce '(#\Return #\Newline) 'string)))
                            (subseq text 0 (- n 2)))
                           (t (subseq text 0 (1- n))))))))

(defun w-edit-copy (control)
  "WM_COPY in the edit field CONTROL: its selection (all of its text, or nothing) onto the clipboard as text, but
not a password's (D163); whether it copied."
  (and (w-edit-all? control) (not (w-style? control #x20)) (w-clipboard-set-text (w-control/text control))))

(defun w-edit-clear (control)
  "WM_CLEAR in the edit field CONTROL: its selection deleted, unless it is read-only."
  (when (and (w-edit-all? control) (not (w-control/read-only control)))
    (setf (w-control/selection control) -1)
    (w-edit-change (w-control/dialog control) control "")))

(defun w-edit-paste (control)
  "WM_PASTE in the edit field CONTROL: the clipboard's text typed in, a single-line field's up to its first line
break (D163)."
  (let ((text (w-clipboard-get-text)))
    (when text
      (w-edit-insert (w-control/dialog control) control
                     (if (w-multiline? control)
                         text
                         (subseq text 0 (or (position-if (lambda (c) (member c '(#\Return #\Newline))) text) (length text))))))))

(defun w-edit-line-count (control)
  "The lines the edit field CONTROL shows its text on."
  (if (w-multiline? control) (length (w-wrap-lines (w-control/text control) (w-edit-columns control))) 1))

;;; ---- list and combo boxes

(defun w-scroll-to (control)
  "Move CONTROL's first row in sight so that its selection is in sight."
  (let ((s (w-control/selection control)) (rows (w-item-rows control)))
    (when (>= s 0)
      (cond ((< s (w-control/top control)) (setf (w-control/top control) s))
            ((>= s (+ (w-control/top control) rows)) (setf (w-control/top control) (- s rows -1)))))))

(defun w-drop-top (control)
  "The first row a combo box's list shows when it comes down: the top, unless the selection is lower."
  (let ((s (w-control/selection control)) (rows (w-combo-rows control)))
    (if (< s rows) 0 (- s rows -1))))

(defun w-select-item (dialog control k notify?)
  "Select item K (-1: none) of the list or combo box CONTROL; a combo box shows its text.  With NOTIFY?, a
change is told to DIALOG: CBN_SELCHANGE, or LBN_SELCHANGE for a list box with LBS_NOTIFY.  The selection."
  (let ((k (if (< -1 k (length (w-control/items control))) k -1)))
    (unless (= k (w-control/selection control))
      (setf (w-control/selection control) k)
      (when (eq (w-control/kind control) :combo)
        (setf (w-control/text control) (if (>= k 0) (car (aref (w-control/items control) k)) "")))
      (w-scroll-to control)
      (w-redraw-control control)
      (when (and notify? (or (eq (w-control/kind control) :combo) (w-style? control 1)))
        (w-dialog-command dialog (w-control/id control) 1 control)))
    k))

(defun w-combo-drop (dialog control down?)
  "Drop the combo box CONTROL's list down (DOWN?) or close it, telling DIALOG (CBN_DROPDOWN, CBN_CLOSEUP)."
  (unless (or (w-simple-combo? control) (eq (not down?) (not (w-control/dropped control))))
    (if down?
        (progn (setf (w-control/top control) (w-drop-top control) (w-control/dropped control) t)
               (w-dialog-command dialog (w-control/id control) 7 control)
               (w-redraw-control control))
        (progn (setf (w-control/dropped control) nil)
               (w-draw-dialog dialog)
               (w-dialog-command dialog (w-control/id control) 8 control)))))

(defun w-close-drops (dialog except)
  "Close every combo box list of DIALOG that is down, but EXCEPT's."
  (dolist (c (w-dialog/controls dialog))
    (when (and (w-control/dropped c) (not (eq c except))) (w-combo-drop dialog c nil))))

(defun w-insert-item (control k text)
  "Put the item TEXT at index K of the list or combo box CONTROL; K."
  (let ((items (w-control/items control)))
    (vector-push-extend nil items)
    (do ((i (1- (length items)) (1- i))) ((<= i k)) (setf (aref items i) (aref items (1- i))))
    (setf (aref items k) (cons text 0))
    (when (>= (w-control/selection control) k) (incf (w-control/selection control)))
    (w-redraw-control control)
    k))

(defun w-delete-item (control k)
  "Take item K out of the list or combo box CONTROL; a deleted selection leaves none."
  (let ((items (w-control/items control)))
    (do ((i k (1+ i))) ((>= i (1- (length items)))) (setf (aref items i) (aref items (1+ i))))
    (decf (fill-pointer items))
    (let ((s (w-control/selection control)))
      (cond ((= s k) (setf (w-control/selection control) -1)
             (when (eq (w-control/kind control) :combo) (setf (w-control/text control) "")))
            ((> s k) (decf (w-control/selection control)))))
    (setf (w-control/top control) (max 0 (min (w-control/top control) (1- (length items)))))
    (w-redraw-control control)))

(defun w-find-item (control start string exact?)
  "The index of the first item of CONTROL after START (-1: from the first), going round, that begins with STRING,
or with EXACT? is it, case ignored; -1 when none does."
  (let* ((items (w-control/items control)) (n (length items)) (from (if (< -1 start n) (1+ start) 0)))
    (dotimes (i n -1)
      (let* ((k (mod (+ from i) n)) (text (car (aref items k))))
        (when (if exact?
                  (string-equal text string)
                  (and (<= (length string) (length text)) (string-equal string text :end2 (length string))))
          (return k))))))

(defun w-sorted-position (control text)
  "Where TEXT goes among the sorted items of CONTROL."
  (or (position-if (lambda (item) (string-lessp text (car item))) (w-control/items control))
      (length (w-control/items control))))

;;; ---- ranges

(defun w-track-set (dialog control value code)
  "Move the trackbar CONTROL to VALUE, clamped, and tell DIALOG: WM_HSCROLL (WM_VSCROLL when vertical) with the
TB_ CODE, then TB_ENDTRACK."
  (setf (w-control/position control) (w-clamp control value))
  (w-redraw-control control)
  (w-notify-scroll dialog control (if (w-style? control 2) #x115 #x114) code (w-control/position control)))

(defun w-updown-position (control)
  "The up-down control CONTROL's position: its buddy's number with UDS_SETBUDDYINT, else its own."
  (let ((buddy (w-control/buddy control)))
    (or (and buddy (w-style? control 2) (ignore-errors (parse-integer (remove #\, (w-control/text buddy)))))
        (w-control/position control))))

(defun w-updown-set (control value)
  "Set the up-down control CONTROL's position to VALUE, and its buddy's text with UDS_SETBUDDYINT."
  (setf (w-control/position control) value)
  (let ((buddy (w-control/buddy control)))
    (when (and buddy (w-style? control 2))
      (setf (w-control/text buddy) (princ-to-string value))
      (w-redraw-control buddy))))

(defun w-updown-step (dialog control delta)
  "Step the up-down control CONTROL by DELTA towards its range's high end, clamped, and tell DIALOG: WM_VSCROLL
(WM_HSCROLL with UDS_HORZ), SB_THUMBPOSITION and the position, then SB_ENDSCROLL."
  (let* ((direction (if (<= (w-control/low control) (w-control/high control)) 1 -1))
         (new (w-clamp control (+ (w-updown-position control) (* delta direction)))))
    (w-updown-set control new)
    (w-notify-scroll dialog control (if (w-style? control #x40) #x114 #x115) 4 new)))

(defun w-buddy-of (dialog control)
  "The up-down control of DIALOG whose buddy is CONTROL, or NIL."
  (find control (w-dialog/controls dialog) :key #'w-control/buddy))

;;; ---- mouse and keyboard

(defun w-control-press (dialog control px py)
  "The left button goes down on CONTROL of DIALOG at the client point PX, PY."
  (multiple-value-bind (x y width height) (w-control-rect control)
    (case (w-control/kind control)
      ((:button :default-button :checkbox :radio)
       (setf (w-dialog/pressed dialog) control)
       (w-set-focus dialog control)
       (w-redraw-control control))
      (:edit (w-set-focus dialog control))
      (:list
       (w-set-focus dialog control)
       (let ((k (+ (w-control/top control) (floor (- py y 2) 16))))
         (when (< -1 k (length (w-control/items control))) (w-select-item dialog control k t))))
      (:combo
       (w-set-focus dialog control)
       (cond ((and (w-control/dropped control) (>= py (+ y +w-combo-field+)))
              (let ((k (+ (w-control/top control) (floor (- py y +w-combo-field+ 2) 16))))
                (when (< -1 k (length (w-control/items control))) (w-select-item dialog control k t))
                (w-combo-drop dialog control nil)))
             ((or (= (w-combo-type control) 3) (>= px (+ x width -18)))
              (w-combo-drop dialog control (not (w-control/dropped control))))))
      (:trackbar
       (w-set-focus dialog control)
       (multiple-value-bind (start length) (w-track-span control)
         (let ((low (w-control/low control)) (span (- (w-control/high control) (w-control/low control)))
               (along (if (w-style? control 2) (- py y start) (- px x start))))
           (w-track-set dialog control (+ low (round (* span (max 0 (min length along))) length)) 4))))
      (:updown
       (let ((first-half? (if (w-style? control #x40) (< px (+ x (floor width 2))) (< py (+ y (floor height 2))))))
         ;; up (vertical) or right (horizontal) is towards the high end
         (w-updown-step dialog control (if (w-style? control #x40) (if first-half? -1 1) (if first-half? 1 -1)))))
      ((:listview :treeview :tab :link)
       (w-set-focus dialog control)
       (w-common-press dialog control (- px x) (- py y))))))

(defun w-mnemonic-press (dialog char)
  "CHAR is a mnemonic of a control under DIALOG's window (its own, and WS_EX_CONTROLPARENT children's, D158): its
button is pressed, or the label's next control takes the focus; the control whose mnemonic it is, or NIL."
  (let* ((controls (w-tree-controls (w-dialog/window dialog)))
         (control (find-if (lambda (c) (and (w-control-usable? c) (w-control-shown? c) (let ((m (w-mnemonic c))) (and m (char-equal m char)))))
                           controls)))
    (when control
      (case (w-control/kind control)
        ((:static :group)
         (let ((next (find-if #'w-focusable? controls :start (1+ (position control controls)))))
           (when next (w-give-focus next))))
        (t (w-give-focus control)
           (w-control-click (w-control/dialog control) control))))
    control))

(defun w-arrow-key (dialog focus vk)
  "An arrow, Home, End, Page Up or Page Down key VK for DIALOG's focused control FOCUS."
  (case (w-control/kind focus)
    ((:list :combo)
     (let* ((n (length (w-control/items focus))) (s (w-control/selection focus)) (rows (w-item-rows focus))
            (new (case vk ((38 37) (1- s)) ((40 39) (1+ s)) (36 0) (35 (1- n)) (33 (- s rows)) (34 (+ s rows)) (t s))))
       (when (plusp n) (w-select-item dialog focus (if (< s 0) 0 (max 0 (min (1- n) new))) t))))
    (:trackbar
     (let ((p (w-control/position focus))
           (page (max 1 (floor (abs (- (w-control/high focus) (w-control/low focus))) 5))))
       (case vk
         ((37 38) (w-track-set dialog focus (1- p) 0))
         ((39 40) (w-track-set dialog focus (1+ p) 1))
         (33 (w-track-set dialog focus (- p page) 2))
         (34 (w-track-set dialog focus (+ p page) 3))
         (36 (w-track-set dialog focus (w-control/low focus) 6))
         (35 (w-track-set dialog focus (w-control/high focus) 7)))))
    (:edit
     (let ((spin (w-buddy-of dialog focus)))
       (when (and spin (w-style? spin #x20) (member vk '(38 40)))     ; UDS_ARROWKEYS
         (w-updown-step dialog spin (if (= vk 38) 1 -1)))))
    (:radio
     (when (member vk '(37 38 39 40))
       (let* ((group (w-radio-group dialog focus)) (k (position focus group))
              (next (nth (mod (+ k (if (member vk '(37 38)) -1 1)) (length group)) group)))
         (w-set-focus dialog next)
         (w-control-click dialog next))))))

(defun w-control-key (dialog control vk)
  "The key VK goes down in CONTROL of DIALOG (its WM_KEYDOWN): Enter in an ES_WANTRETURN field, Escape and Enter
closing a combo box's list, Space on a button, Backspace in a field, Ctrl+C, Ctrl+X, Ctrl+V and Ctrl+A in one
(D163), and the arrows and their kin."
  (let ((kind (w-control/kind control))
        (dropped? (and (w-control/dropped control) (not (w-simple-combo? control)))))
    (when (and (w-edit-all? control) (member vk '(33 34 35 36 37 38 39 40)))   ; a key that moves the caret
      (setf (w-control/selection control) -1)
      (w-redraw-control control))
    (case vk
      (13 (cond ((and (w-multiline? control) (w-style? control #x1000))
                 (w-edit-insert dialog control (coerce '(#\Return #\Newline) 'string)))
                (dropped? (w-combo-drop dialog control nil))))
      (27 (when dropped? (w-combo-drop dialog control nil)))
      (32 (when (member kind '(:button :default-button :checkbox :radio)) (w-control-click dialog control)))
      (8 (when (or (eq kind :edit) (and (eq kind :combo) (= (w-combo-type control) 2))) (w-edit-backspace dialog control)))
      ;; D163: Ctrl+C, Ctrl+X, Ctrl+V and Ctrl+A in a field
      ((65 67 86 88) (when (and (eq kind :edit) (member 17 (w-gui/keys (current-w-gui))))
                       (case vk
                         (65 (w-edit-message control #xB1 0 #xFFFFFFFF t))
                         (67 (w-edit-copy control))
                         (86 (w-edit-paste control))
                         (88 (when (w-edit-copy control) (w-edit-clear control))))))
      ((33 34 35 36 37 38 39 40) (w-arrow-key dialog control vk)))
    ;; a common control's keys (D159)
    (when (w-common? control) (w-common-key dialog control vk))))

(defun w-control-char (dialog control code)
  "The character CODE typed in CONTROL of DIALOG (its WM_CHAR): into a field, or choosing an item."
  (let ((kind (w-control/kind control)))
    (cond ((< code 32))                         ; Enter, Tab, Escape and Backspace come as keys
          ((or (eq kind :edit) (and (eq kind :combo) (= (w-combo-type control) 2))) (w-edit-type dialog control code))
          ((member kind '(:list :combo))
           (let ((k (w-find-item control (w-control/selection control) (string (code-char code)) nil)))
             (when (>= k 0) (w-select-item dialog control k t)))))))

(defun w-wants-chars? (control)
  "Whether CONTROL takes typed characters itself, so that they are not mnemonics."
  (member (w-control/kind control) '(:edit :list :combo)))

(defun w-target-handle (target)
  "The handle of TARGET, a W-CONTROL or a W-WINDOW."
  (if (w-control? target) (w-control/handle target) (w-window/handle target)))

(defun w-target-of (handle)
  "The W-CONTROL or W-WINDOW HANDLE designates, or NIL."
  (or (w-control-of handle) (lookup-w-window handle)))

(defun w-target-window (target)
  "The window TARGET is in: a control's host window, else TARGET."
  (if (w-control? target) (w-dialog/window (w-control/dialog target)) target))

(defun w-tab-walk (window)
  "The controls and child windows under WINDOW in tab order (D158): its controls and visible child windows in the
order they were made, a child window with WS_EX_CONTROLPARENT replaced by its own walk."
  (let ((host (w-dialog-of (w-window/handle window))))
    (mapcan (lambda (item)
              (cond ((w-control? item) (list item))
                    ((logtest (w-window/ex-style item) #x10000) (w-tab-walk item))  ; WS_EX_CONTROLPARENT
                    (t (list item))))
            (sort (append (and host (copy-list (w-dialog/controls host)))
                          (remove-if-not #'w-window/visible (w-children window)))
                  #'< :key #'w-target-handle))))

(defun w-focusable-target? (target)
  "Whether TARGET takes the focus: a focusable control, or a shown and usable window."
  (if (w-control? target) (w-focusable? target) (and (w-shown? target) (w-usable? target))))

(defun w-tab-stops-under (window)
  "The tab stops under WINDOW: targets with WS_TABSTOP that take the focus, else every control that does."
  (let ((focusable (remove-if-not #'w-focusable-target? (w-tab-walk window))))
    (or (remove-if-not (lambda (target) (logtest (if (w-control? target) (w-control/style target) (w-window/style target)) #x10000))
                       focusable)
        (remove-if-not #'w-control? focusable))))

(defun w-give-focus (target)
  "Give TARGET, a control or a window, the program's focus (W-MOVE-FOCUS: WM_KILLFOCUS and WM_SETFOCUS); a combo
box list of the old focus's window that is down closes.  From the program's Lisp thread only."
  (let* ((window (w-target-window target)) (old (w-target-of (w-focus-handle (current-w-gui))))
         (old-host (and old (w-dialog-of (w-window/handle (w-target-window old))))))
    (when old-host (w-close-drops old-host nil))
    (w-move-focus (w-target-handle target)
                  (lambda ()
                    (setf (w-gui/focus (w-window/gui window)) (w-window/handle window))
                    (let ((host (w-dialog-of (w-window/handle window))))
                      (cond ((w-control? target) (w-set-focus host target))
                            (host (w-set-focus host nil))))))))

(defun w-dialog-code-of (target)
  "WM_GETDLGCODE's answer for TARGET: a control's own, a window's procedure's."
  (if (w-control? target)
      (w-dialog-code target)
      (ldb (byte 32 0) (w-send target #x87 0 0))))

(defun w-tree-controls (window)
  "The controls under WINDOW as the dialog manager sees them: its own and those of WS_EX_CONTROLPARENT children."
  (remove-if-not #'w-control? (w-tab-walk window)))

(defun w-dialog-navigate (dialog message wparam)
  "The dialog manager's part of the key or character MESSAGE for DIALOG, the root of its tree (any window hosting
controls or child windows, as IsDialogMessage serves it): Tab through the tab stops under it, into
WS_EX_CONTROLPARENT children (D158); Enter, Escape, the arrows in a radio group and mnemonics.  A focused child
window keeps the keys its WM_GETDLGCODE wants.  True when it took the message, so that the focus does not get it."
  (let* ((root (w-dialog/window dialog))
         (target (w-target-of (w-focus-handle (current-w-gui))))
         (focus (and (w-control? target) target)) (kind (and focus (w-control/kind focus)))
         (code nil)
         (editing? (and focus (w-label-edit-owner focus)))
         (dropped? (and focus (w-control/dropped focus) (not (w-simple-combo? focus)))))
    (flet ((wants? (bits)
             ;; a focused child window that wants these keys gets them
             (and target (not focus) (not (eq target root))
                  (logtest (or code (setq code (w-dialog-code-of target))) bits))))
      (case (if editing? 0 message)                                       ; a label's edit takes every key (D160)
        (#x100 (case (ldb (byte 16 0) wparam)                             ; WM_KEYDOWN
                 (9 (unless (wants? 6)                                    ; DLGC_WANTTAB, DLGC_WANTALLKEYS
                      ;; Shift+Tab goes back (D159)
                      (let* ((stops (w-tab-stops-under root)) (k (position target stops))
                             (back? (member 16 (w-gui/keys (w-window/gui root)))))
                        (when stops
                          (w-give-focus (nth (mod (cond ((null k) (if back? -1 0)) (back? (1- k)) (t (1+ k))) (length stops)) stops))))
                      t))
                 (13 (cond ((wants? 4) nil)
                           ((and focus (w-multiline? focus) (w-style? focus #x1000)) nil)
                           (dropped? nil)
                           ((member kind '(:button :default-button)) (w-control-click (w-control/dialog focus) focus) t)
                           (t (let ((button (find :default-button (w-tree-controls root) :key #'w-control/kind)))
                                (w-dialog-command dialog (if button (w-control/id button) 1) 0 nil))
                              t)))
                 (27 (cond ((wants? 4) nil)
                           (dropped? nil)
                           (t (w-dialog-command dialog 2 0 nil) t)))      ; IDCANCEL
                 ((37 38 39 40) (when (eq kind :radio) (w-arrow-key (w-control/dialog focus) focus (ldb (byte 16 0) wparam)) t))
                 (t nil)))
        (#x102 (let ((typed (ldb (byte 16 0) wparam)))                    ; WM_CHAR
                 (cond ((wants? #x84) nil)                                ; DLGC_WANTCHARS, DLGC_WANTALLKEYS
                       ((< typed 32) (not (and target (not focus) (not (eq target root)))))
                       ((and focus (w-wants-chars? focus)) nil)
                       (t (w-mnemonic-press dialog (code-char typed)) t))))
        (#x104 (let ((vk (ldb (byte 16 0) wparam)))                       ; WM_SYSKEYDOWN: Alt and a mnemonic
                 (and (or (<= 48 vk 57) (<= 65 vk 90)) (w-mnemonic-press dialog (code-char vk)) t)))
        (t nil)))))

(defun w-dialog-default (dialog message wparam lparam)
  "DefDlgProc's part of MESSAGE for DIALOG's own window: a click on no control closes combo boxes' lists, and
WM_CLOSE and the close box are IDCANCEL; its result."
  (declare (ignore lparam))
  (case message
    (#x201 (w-close-drops dialog nil) 0)                                  ; WM_LBUTTONDOWN
    (#x10 (w-dialog-command dialog 2 0 nil) 0)                            ; WM_CLOSE: IDCANCEL
    (#x112 (when (= (logand wparam #xFFF0) #xF060) (w-dialog-command dialog 2 0 nil)) 0) ; SC_CLOSE
    (t 0)))

(defun w-dialog-code (control)
  "WM_GETDLGCODE's answer for CONTROL: the keys and characters it wants and what button it is."
  (case (w-control/kind control)
    (:edit (logior 1 2 #x80 (if (and (w-multiline? control) (w-style? control #x1000)) 4 0))) ; arrows, tab, chars, all keys
    ((:list :combo :trackbar :listview :treeview :tab) (logior 1 #x80))
    (:default-button #x2010)
    (:button #x2000)
    (:radio #x40)
    (:static #x100)
    (t 0)))

(defun w-control-default (control message wparam lparam wide?)
  "CONTROL's class procedure (D156): mouse and keyboard as its kind takes them, painting, and the messages
W-CONTROL-MESSAGE serves; its result."
  (let ((dialog (w-control/dialog control)))
    (flet ((point () (values (+ (w-control/x control) (w-s16 lparam)) (+ (w-control/y control) (w-s16 (ash lparam -16))))))
      (when (w-label-edit-owner control)                                 ; a label being edited (D160)
        (let ((answer (w-label-edit-message control message wparam)))
          (when answer (return-from w-control-default answer))))
      (case message
        ((#x201 #x203) (multiple-value-bind (x y) (point)                 ; WM_LBUTTONDOWN, WM_LBUTTONDBLCLK
                 (w-close-drops dialog control)
                 (when (w-control/enabled control)
                   ;; the program's focus comes to the control's window too (D157)
                   (let ((window (w-dialog/window dialog)))
                     (if (w-focusable? control)
                         (w-move-focus (w-control/handle control)
                                       (lambda ()
                                         (setf (w-gui/focus (w-window/gui window)) (w-window/handle window))
                                         (w-control-press dialog control x y)))
                         (w-control-press dialog control x y))
                     ;; a common control's double click (D159)
                     (when (and (= message #x203) (w-common? control)) (w-common-double dialog control x y)))))
               0)
        (#x202 (multiple-value-bind (x y) (point)                         ; WM_LBUTTONUP
                 (let ((pressed (shiftf (w-dialog/pressed dialog) nil)))
                   (when pressed
                     (w-redraw-control pressed)
                     (when (and (eq pressed control) (eq control (w-control-at dialog x y)))
                       (w-control-click dialog control)))))
               0)
        (#x100 (w-control-key dialog control (ldb (byte 16 0) wparam)) 0) ; WM_KEYDOWN
        (#x102 (w-control-char dialog control (ldb (byte 16 0) wparam)) 0) ; WM_CHAR
        (#x87 (w-dialog-code control))                                    ; WM_GETDLGCODE
        (#xF (let ((*w-painting* t)) (w-redraw-control control)) 0)      ; WM_PAINT
        (#x7 (w-set-focus dialog control) 0)                              ; WM_SETFOCUS
        ((#x1 #x2 #x8 #x20 #x30 #x31 #x82 #x84 #x101 #x105) 0)          ; nothing more to do
        (#x200 (case (w-control/kind control)                               ; WM_MOUSEMOVE
                 (:tooltip (w-control-message control message wparam lparam wide?))
                 ((:listview :treeview)                                     ; a drag may begin (D161)
                  (w-common-move dialog control wparam (w-s16 lparam) (w-s16 (ash lparam -16))) 0)
                 (t 0)))
        (t (w-control-message control message wparam lparam wide?))))))

(defun w-send-control (control message wparam lparam &optional (wide? t))
  "Send MESSAGE to CONTROL's procedure: a subclass's in ring 3 (from the program's Lisp thread, as W-SEND), else its
class's; the result."
  (let ((procedure (w-control/procedure control)))
    (if procedure
        (values (%w-call-back procedure (w-control/handle control) message wparam lparam))
        (w-control-default control message wparam lparam wide?))))

(defun w-deliver (dialog target message wparam lparam)
  "Deliver MESSAGE to TARGET, a control or a window under DIALOG's window, as IsDialogMessage does: the dialog
manager takes the keys it navigates by, the target's procedure gets the rest."
  (unless (and (member message '(#x100 #x102 #x104)) (w-dialog-navigate dialog message wparam))
    (if (w-control? target)
        (w-send-control target message wparam lparam)
        (w-send target message wparam lparam))))

(defun w-dialog-procedure (dialog)
  "The Lisp window procedure of DIALOG's window: the DLGPROC first, then the default."
  (lambda (window message wparam lparam)
    (declare (ignore window))
    (cond ((= message #xF)                                            ; WM_PAINT: the background, the DLGPROC, the controls
           (let ((window (w-dialog/window dialog)))
             (w-ask-colors dialog)
             (let ((*w-painting* t)) (w-draw-dialog dialog))
             (setf (w-window/erase window) nil)
             (w-dialog-call dialog message wparam lparam)
             (when (w-window/visible window) (let ((*w-painting* t)) (w-draw-controls dialog)))
             (setf (w-window/invalid window) nil)
             0))
          ((<= #x132 message #x138)                                   ; WM_CTLCOLOR*: the DLGPROC's brush itself
           (let ((procedure (w-dialog/procedure dialog)))
             (if (and procedure (not (functionp procedure)))
                 (ldb (byte 64 0) (%w-call-back procedure (w-window/handle (w-dialog/window dialog)) message wparam lparam))
                 0)))
          ((w-dialog-call dialog message wparam lparam) 1)
          (t (w-dialog-default dialog message wparam lparam)))))

;;; ---- making and running a dialog

(defvar *w-dialog-class* nil "The window class of dialogs, #32770.")

(defun w-make-dialog (template procedure param owner modal?)
  "Make the dialog of TEMPLATE, W-PARSE-TEMPLATE's result, with the DLGPROC PROCEDURE, centered on the screen,
send it WM_INITDIALOG with PARAM and show it; return the W-DIALOG.  OWNER is the owner window's handle or 0: a
modal dialog disables it until it ends.  An item of a class the program registered is a child window of that
class (D158), made before WM_INITDIALOG as the controls are."
  (destructuring-bind (style x y cx cy title all-items) template
    (declare (ignore x y))
    (let* ((dialog (make-w-dialog procedure modal?))
           (windows (remove-if-not #'w-template-window-class all-items))
           (items (remove-if #'w-template-window-class all-items))
           (style (logior style #xC00000))                 ; a caption: DJOS draws every dialog with one
           (nonclient (w-nonclient style nil))
           (width (+ (* 2 cx) (first nonclient) (third nonclient)))
           (height (+ (* 2 cy) (second nonclient) (fourth nonclient)))
           (canvas (w-screen))
           (handle (w-new-handle :window))
           (class (or *w-dialog-class* (setq *w-dialog-class* (make-w-class "#32770" 32770 0 16 nil 0))))
           (window (make-w-window handle (current-w-gui) class (w-dialog-procedure dialog) style title
                                  (max 0 (floor (- (canvas/width canvas) width) 2))
                                  (max 0 (floor (- (canvas/height canvas) height) 2))
                                  width height 0)))
      (setf (w-dialog/window dialog) window)
      (setf (w-dialog/controls dialog)
            (mapcar (lambda (item)
                      (destructuring-bind (item-style ix iy icx icy id class item-title) item
                        (w-setup-control (make-w-control (w-new-handle :control) dialog id (w-control-kind class item-style)
                                                         item-style (* 2 ix) (* 2 iy) (* 2 icx) (* 2 icy) (or item-title "")))))
                    items))
      (loop for (before control) on (cons nil (w-dialog/controls dialog))
            when (and control before) do (w-attach-buddy control before))
      (let ((owner-window (and modal? (/= owner 0) (lookup-w-window owner))))
        (when (and owner-window (w-window/enabled owner-window))
          (setf (w-window/enabled owner-window) nil (w-dialog/owner dialog) owner-window)))
      (call-with-mutex *w-windows-lock*
        (lambda ()
          (setf (gethash handle *w-dialogs*) dialog)
          (dolist (c (w-dialog/controls dialog)) (setf (gethash (w-control/handle c) *w-controls*) c))
          (push window *w-windows*)))
      (dolist (item windows)
        (destructuring-bind (item-style ix iy icx icy id class item-title) item
          (declare (ignore class))
          (w-make-window (w-template-window-class item) (or item-title "") item-style (* 2 ix) (* 2 iy) (* 2 icx) (* 2 icy)
                         handle id 0 0)))
      ;; WM_INITDIALOG; the focus then goes to the first control that takes it, unless SetFocus placed it
      (let ((first (first (w-tab-stops dialog))))
        (w-dialog-call dialog #x110 (if first (w-control/handle first) 0) param)
        (unless (w-dialog/focus dialog) (setf (w-dialog/focus dialog) first)))
      (when (or modal? (logtest style #x10000000)) (w-show window t))
      dialog)))

(defun w-template-window-class (item)
  "The registered window class of the dialog template ITEM when its class is one the program registered (not a
control DJOS draws), else NIL."
  (let ((class (seventh item)))
    (and (stringp class) (eq (w-control-kind class (first item)) :other)
         (find class (w-gui/classes (current-w-gui)) :key #'w-class/name :test #'string-equal))))

(defun w-setup-control (control)
  "Set up the new CONTROL from its style: WS_VISIBLE, WS_DISABLED, ES_READONLY, a simple combo box's list; CONTROL."
  (let ((style (w-control/style control)))
    (setf (w-control/visible control) (logtest style #x10000000)
          (w-control/enabled control) (not (logtest style #x8000000)))
    (when (and (eq (w-control/kind control) :edit) (logtest style #x800)) (setf (w-control/read-only control) t))
    (when (w-simple-combo? control) (setf (w-control/dropped control) t))
    control))

(defun w-attach-buddy (control before)
  "An up-down CONTROL with UDS_AUTOBUDDY takes BEFORE, the control before it, as its buddy, and UDS_ALIGNRIGHT or
UDS_ALIGNLEFT puts it inside the buddy's edge, the buddy narrower by its width."
  (when (and (eq (w-control/kind control) :updown) (w-style? control #x10))
    (setf (w-control/buddy control) before)
    (when (w-style? control #xC)
      (let ((width (w-control/width control)))
        (setf (w-control/width before) (max 0 (- (w-control/width before) width))
              (w-control/height control) (w-control/height before)
              (w-control/x control) (if (w-style? control 4)
                                        (+ (w-control/x before) (w-control/width before))
                                        (w-control/x before)))
        (when (w-style? control 8) (incf (w-control/x before) width))))))

(defun w-forget-dialog (dialog)
  "DIALOG's window is gone: forget it and its controls."
  (call-with-mutex *w-windows-lock*
    (lambda ()
      (remhash (w-window/handle (w-dialog/window dialog)) *w-dialogs*)
      (dolist (c (w-dialog/controls dialog)) (remhash (w-control/handle c) *w-controls*)))))

(defun w-input-message? (message)
  "Whether MESSAGE is a keyboard or mouse message."
  (or (<= #x100 message #x109) (<= #x200 message #x20E)))

(defun w-run-modal (dialog)
  "On the program's Lisp thread: DIALOG's message loop, until EndDialog or the program's end; its result.  The
program's other windows get their paints and timers, not their input."
  (let ((gui (current-w-gui)) (process *w-process*) (handle (w-window/handle (w-dialog/window dialog))))
    (let next ()
      (cond ((w-dialog/ended dialog) (w-dialog/result dialog))
            ((or (process/exit-code process) (process/signal process)
                 (and (/= *w-block* 0) (/= (%mem-ref32 (+ *w-block* #.(djos-constants:thread-offset :kill))) 0)))
             0)
            (t (let ((m (w-next-message gui)))
                 (cond ((null m) (unless (w-serve-requests gui) (w-unlocked (lambda () (sleep 1/100)))))
                       ((= (second m) #x12) (setf (w-dialog/ended dialog) t (w-dialog/result dialog) 0))
                       (t (destructuring-bind (hwnd message wparam lparam) m
                            (let* ((window (lookup-w-window hwnd)) (control (w-control-of hwnd))
                                   (target (or control window))
                                   (mine? (and target (w-descendant? (w-target-window target) (w-dialog/window dialog)))))
                              (cond ((and (= message #x113) (/= lparam 0)) (%w-call-back lparam hwnd message wparam (w-tick)))
                                    ;; the dialog, its controls, its child windows and theirs (D158)
                                    ((and mine? (or control (w-input-message? message)))
                                     (w-deliver dialog target message wparam lparam))
                                    ((and control (not (w-input-message? message)))
                                     (w-send-control control message wparam lparam))
                                    ((null window))
                                    ((w-input-message? message))     ; the owner is disabled
                                    ((= message #xF)
                                     (w-send window message wparam lparam)
                                     (setf (w-window/invalid window) nil (w-window/erase window) nil))
                                    (t (w-send window message wparam lparam))))))))
               (next))))))

(defun w-end-of-dialog (dialog)
  "Take DIALOG's window down: its owner enabled again, WM_DESTROY to it, then gone."
  (let ((window (w-dialog/window dialog)) (owner (w-dialog/owner dialog)))
    (when owner
      (setf (w-window/enabled owner) t)
      (unless (w-window/visible window) (w-recompose)))
    (w-destroy window)
    (w-forget-dialog dialog)))

(defun w-dialog-box (template procedure param owner)
  "Run the modal dialog of TEMPLATE; its EndDialog result."
  (let ((dialog (w-make-dialog template procedure param owner t)))
    (unwind-protect (w-run-modal dialog)
      (w-end-of-dialog dialog))))

(defun w-resource-template (instance name)
  "The parsed RT_DIALOG resource NAME (a program's argument) of the module INSTANCE, or NIL."
  (let* ((module (w-instance-module instance))
         (found (and module (w-resource module 5 (w-resource-key name)))))
    (and found (w-parse-template (w-image-fetch (w-module/image module) found)))))

(define-win32-both w-dialog-box-param ("user32.dll" (:callback "DialogBoxParamA") (:callback "DialogBoxParamW"))
    (instance name owner procedure param)
  "Run the dialog of the template NAME among INSTANCE's resources until EndDialog; its result, -1 without one."
  (let ((template (if (or wide? (< name #x10000))
                      (w-resource-template instance name)
                      (let ((module (w-instance-module instance)))
                        (and module (let ((found (w-resource module 5 (string-upcase (w-string name)))))
                                      (and found (w-parse-template (w-image-fetch (w-module/image module) found)))))))))
    (if template (w-dialog-box template procedure param owner) (w-fail 1813 -1))))

(define-win32-both w-dialog-box-indirect ("user32.dll" (:callback "DialogBoxIndirectParamA") (:callback "DialogBoxIndirectParamW"))
    (instance template owner procedure param)
  "Run the dialog of the template at TEMPLATE in memory until EndDialog; its result."
  (declare (ignore instance))
  (w-dialog-box (w-parse-template (w-memory-fetch template)) procedure param owner))

(define-win32-both w-create-dialog ("user32.dll" (:callback "CreateDialogParamA") (:callback "CreateDialogParamW"))
    (instance name owner procedure param)
  "Make the modeless dialog of the template NAME among INSTANCE's resources; its window, 0 without one."
  (let ((template (if (or wide? (< name #x10000))
                      (w-resource-template instance name)
                      (let ((module (w-instance-module instance)))
                        (and module (let ((found (w-resource module 5 (string-upcase (w-string name)))))
                                      (and found (w-parse-template (w-image-fetch (w-module/image module) found)))))))))
    (if template
        (w-window/handle (w-dialog/window (w-make-dialog template procedure param owner nil)))
        (w-fail 1813 0))))

(define-win32-both w-create-dialog-indirect ("user32.dll" (:callback "CreateDialogIndirectParamA") (:callback "CreateDialogIndirectParamW"))
    (instance template owner procedure param)
  "Make the modeless dialog of the template at TEMPLATE in memory; its window."
  (declare (ignore instance))
  (w-window/handle (w-dialog/window (w-make-dialog (w-parse-template (w-memory-fetch template)) procedure param owner nil))))

(define-win32 w-end-dialog ("user32.dll" "EndDialog") (hwnd result)
  "End the dialog HWND with RESULT: a modal one's loop returns it, a modeless one is hidden."
  (let ((dialog (w-dialog-of hwnd)))
    (cond ((null dialog) (w-fail 1400 0))
          (t (setf (w-dialog/ended dialog) t (w-dialog/result dialog) result)
             (unless (w-dialog/modal? dialog) (w-show (w-dialog/window dialog) nil))
             1))))

(define-win32 w-is-dialog-message ("user32.dll" :callback "IsDialogMessageW" "IsDialogMessageA" "IsDialogMessage") (hwnd msg)
  "When the MSG at MSG is for the window HWND (a dialog or any window) or a control or window under it, deliver it
as a dialog does, the dialog manager first (Tab, Enter, Escape, mnemonics), and say so."
  (let* ((b (w-read msg 32)) (message (little-endian-u32 b 8))
         (root (lookup-w-window hwnd)) (target (w-target-of (u64 b 0))))
    (cond ((or (null root) (null target)) 0)
          ;; under HWND: its controls and child windows and theirs (D158); a window's paints and timers are
          ;; DispatchMessage's
          ((and (w-descendant? (w-target-window target) root) (or (w-control? target) (w-input-message? message)))
           (w-deliver (w-host root) target message (u64 b 16) (u64 b 24))
           1)
          (t 0))))

(define-win32 w-destroy-window ("user32.dll" :callback "DestroyWindow") (hwnd)
  "Destroy the window HWND, or the child control HWND: WM_DESTROY, then gone; a window's controls go with it.  The
clipboard's owner renders what it left for delayed rendering first (WM_RENDERALLFORMATS, D164)."
  (let ((window (lookup-w-window hwnd)) (dialog (w-dialog-of hwnd)) (control (w-control-of hwnd)))
    (cond (control (w-destroy-control control) 1)
          ((null window) (w-fail 1400 0))
          (t (w-clipboard-owner-going window) (w-destroy window) (when dialog (w-forget-dialog dialog)) 1))))

;;; ---- MessageBox

(defparameter +w-message-box-buttons+
  '((0 1) (1 1 2) (2 3 4 5) (3 6 7 2) (4 6 7) (5 4 2) (6 2 10 11))
  "MessageBox's type -> the IDs of its buttons: OK, OK Cancel, Abort Retry Ignore, Yes No Cancel, Yes No, Retry
Cancel, Cancel Try-again Continue.")

(defparameter +w-button-names+
  '((1 . "OK") (2 . "Cancel") (3 . "&Abort") (4 . "&Retry") (5 . "&Ignore") (6 . "&Yes") (7 . "&No")
    (10 . "&Try Again") (11 . "&Continue"))
  "The text of MessageBox's buttons by ID.")

(defun w-message-box-template (text caption type)
  "A template, as W-PARSE-TEMPLATE gives one, for MessageBox's TEXT, CAPTION and TYPE: the text above a row of buttons."
  (let* ((ids (rest (or (assoc (logand type 15) +w-message-box-buttons+) (first +w-message-box-buttons+))))
         (default (nth (min (1- (length ids)) (ldb (byte 4 8) type)) ids))
         (lines (w-wrap-lines (w-plain-text text) 48))
         (columns (max 8 (reduce #'max lines :key #'length :initial-value 0)))
         (buttons (* (length ids) 40))
         (cx (max (+ 12 (* 4 columns)) (+ 12 buttons) (+ 24 (* 4 (length caption)))))
         (cy (+ 6 (* 8 (length lines)) 6 12 6))
         (row (+ 6 (* 8 (length lines)) 6)))
    (list #x10C80880 0 0 cx cy caption
          (cons (list #x50000080 6 6 (- cx 12) (* 8 (length lines)) #xFFFF #x82 text) ; SS_NOPREFIX
                (loop for id in ids for k from 0
                      collect (list (logior #x50010000 (if (= id default) 1 0) (if (zerop k) #x20000 0))
                                    (+ (- cx 6 buttons) (* 40 k) 2) row 36 12 id #x80 (cdr (assoc id +w-button-names+))))))))

(defun w-console-program? ()
  "Whether the program is a console program (PE subsystem 3) with no framebuffer to show a dialog on."
  (let* ((module (w-exe)) (image (and module (w-module/image module))))
    (and image (null (framebuffer))
         (let ((pe (little-endian-u32 image #x3C))) (= (u16 image (+ pe 24 68)) 3)))))

(defun w-show-message-box (owner text caption type)
  "Show MessageBox's dialog for TEXT and CAPTION of TYPE until a button ends it; the button's ID.  The program's
error output gets the caption and text too, for programs run without a screen to look at."
  (let* ((caption (or caption "Error")) (text (or text ""))
         (template (w-message-box-template text caption type))
         (ids (mapcar #'sixth (rest (seventh template))))
         (escape (cond ((member 2 ids) 2) ((equal ids '(1)) 1))))
    (ignore-errors (format (process/error-output *w-process*) "~&~A: ~A~%" caption text))
    (if (w-console-program?)
        ;; nobody could see it: the default button's answer, as the console fallback always gave
        (sixth (or (find-if (lambda (item) (logtest (first item) 1)) (rest (seventh template))) (second (seventh template))))
    (w-dialog-box template
                  (lambda (dialog message wparam lparam)
                    (declare (ignore lparam))
                    (when (= message #x110)                       ; WM_INITDIALOG: the focus on the default button
                      (w-set-focus dialog (find :default-button (w-dialog/controls dialog) :key #'w-control/kind)))
                    (when (= message #x111)                       ; WM_COMMAND: a button, or Escape's IDCANCEL
                      (let ((id (ldb (byte 16 0) wparam)))
                        (cond ((member id ids) (setf (w-dialog/ended dialog) t (w-dialog/result dialog) id))
                              ((and (= id 2) escape) (setf (w-dialog/ended dialog) t (w-dialog/result dialog) escape)))))
                    (= message #x111))
                  0 owner))))

(define-win32-both w-message-box-call ("user32.dll" (:callback "MessageBoxA") (:callback "MessageBoxW"))
    (owner (text :text) (caption :text) (type :uint))
  "Show a message box; the ID of the button that ended it."
  (w-show-message-box owner text caption type))

(define-win32-both w-message-box-ex ("user32.dll" (:callback "MessageBoxExA") (:callback "MessageBoxExW"))
    (owner (text :text) (caption :text) (type :uint) nil)
  "MessageBox, whatever the language."
  (w-show-message-box owner text caption type))

;;; ---- the dialog item functions

(defun w-control-text-out (text buffer size wide?)
  "Copy TEXT to BUFFER of SIZE characters, NUL included, wide or narrow; the characters copied."
  (if (or (<= size 0) (= buffer 0))
      0
      (let ((s (subseq text 0 (min (length text) (1- size)))))
        (if wide? (w-put-wstring buffer s) (w-put-cstring buffer (map '(vector (unsigned-byte 8)) (lambda (c) (min 255 (char-code c))) s)))
        (length s))))

(defparameter +w-combo-messages+
  '((#x143 . #x180) (#x144 . #x182) (#x146 . #x18B) (#x147 . #x188) (#x148 . #x189) (#x149 . #x18A)
    (#x14A . #x181) (#x14B . #x184) (#x14C . #x18F) (#x14D . #x18C) (#x14E . #x186) (#x150 . #x199)
    (#x151 . #x19A) (#x158 . #x1A2) (#x14F . :show-dropdown) (#x157 . :dropped-state) (#x141 . :limit-text))
  "A combo box's CB_ messages as the list box's LB_ messages that do the same, or keywords for its own.")

(defun w-list-message (dialog control message wparam lparam wide?)
  "MESSAGE (LB_, or a keyword of +W-COMBO-MESSAGES+) sent to the list or combo box CONTROL of DIALOG: its result,
or NIL when it is not one of these."
  (let ((items (w-control/items control)) (index (w-s32 wparam)))
    (flet ((valid? (k) (< -1 k (length items)))
           (string-in () (or (if wide? (w-wstring lparam) (w-string lparam)) "")))
      (case message
        (#x180 (let ((text (string-in)))                                           ; LB_ADDSTRING
                 (w-insert-item control (if (w-style? control (if (eq (w-control/kind control) :combo) #x100 2))
                                            (w-sorted-position control text)
                                            (length items))
                                text)))
        (#x181 (if (or (= index -1) (<= 0 index (length items)))                   ; LB_INSERTSTRING
                   (w-insert-item control (if (= index -1) (length items) index) (string-in))
                   -1))
        (#x182 (if (valid? index) (progn (w-delete-item control index) (length items)) -1)) ; LB_DELETESTRING
        (#x184 (setf (fill-pointer items) 0 (w-control/selection control) -1 (w-control/top control) 0) ; LB_RESETCONTENT
               (when (eq (w-control/kind control) :combo) (setf (w-control/text control) ""))
               (w-redraw-control control)
               0)
        (#x186 (if (or (= index -1) (valid? index))                                ; LB_SETCURSEL
                   (progn (w-select-item dialog control index nil) index)
                   -1))
        (#x188 (w-control/selection control))                                      ; LB_GETCURSEL
        (#x189 (if (valid? index)                                                  ; LB_GETTEXT
                   (let ((text (car (aref items index)))) (w-control-text-out text lparam (1+ (length text)) wide?))
                   -1))
        (#x18A (if (valid? index) (length (car (aref items index))) -1))           ; LB_GETTEXTLEN
        (#x18B (length items))                                                     ; LB_GETCOUNT
        (#x18C (let ((k (w-find-item control index (string-in) nil)))             ; LB_SELECTSTRING
                 (when (>= k 0) (w-select-item dialog control k nil))
                 k))
        (#x18E (w-control/top control))                                            ; LB_GETTOPINDEX
        (#x197 (if (valid? index)                                                  ; LB_SETTOPINDEX
                   (progn (setf (w-control/top control) index) (w-redraw-control control) 0)
                   -1))
        (#x18F (w-find-item control index (string-in) nil))                       ; LB_FINDSTRING
        (#x1A2 (w-find-item control index (string-in) t))                         ; LB_FINDSTRINGEXACT
        (#x199 (if (valid? index) (cdr (aref items index)) -1))                    ; LB_GETITEMDATA
        (#x19A (if (valid? index) (progn (setf (cdr (aref items index)) lparam) 0) -1)) ; LB_SETITEMDATA
        (#x1A1 16)                                                                 ; LB_GETITEMHEIGHT
        (:show-dropdown (w-combo-drop dialog control (/= wparam 0)) 1)
        (:dropped-state (if (w-control/dropped control) 1 0))
        (:limit-text (setf (w-control/limit control) (if (zerop wparam) 30000 wparam)) 1)
        (t nil)))))

(defun w-range-message (dialog control message wparam lparam)
  "MESSAGE sent to the progress bar, trackbar or up-down control CONTROL of DIALOG: its result, or NIL when it is
not one of theirs."
  (declare (ignore dialog))
  (let ((low (w-control/low control)) (high (w-control/high control)) (position (w-control/position control)))
    (flet ((redraw () (w-redraw-control control)))
      (case (w-control/kind control)
        (:progress
         (case message
           (#x401 (setf (w-control/low control) (ldb (byte 16 0) lparam) (w-control/high control) (ldb (byte 16 16) lparam)) ; PBM_SETRANGE
            (redraw)
            (logior (ldb (byte 16 0) low) (ash (ldb (byte 16 0) high) 16)))
           (#x402 (setf (w-control/position control) (w-clamp control (w-s32 wparam))) (redraw) position) ; PBM_SETPOS
           (#x403 (setf (w-control/position control) (w-clamp control (+ position (w-s32 wparam)))) (redraw) position) ; PBM_DELTAPOS
           (#x404 (prog1 (w-control/step control) (setf (w-control/step control) (w-s32 wparam))))    ; PBM_SETSTEP
           (#x405 (let ((new (+ position (w-control/step control))))                                  ; PBM_STEPIT: past the end, again
                    (setf (w-control/position control) (if (> new (max low high)) (min low high) (w-clamp control new)))
                    (redraw)
                    position))
           (#x406 (setf (w-control/low control) (w-s32 wparam) (w-control/high control) (w-s32 lparam)) ; PBM_SETRANGE32
            (redraw)
            (logior (ldb (byte 16 0) low) (ash (ldb (byte 16 0) high) 16)))
           (#x407 (unless (= lparam 0) (w-put-u32 lparam (ldb (byte 32 0) low)) (w-put-u32 (+ lparam 4) (ldb (byte 32 0) high))) ; PBM_GETRANGE
            (if (/= wparam 0) low high))
           (#x408 position)                                                                           ; PBM_GETPOS
           ((#x409 #x2001) 0)                                                                         ; PBM_SETBARCOLOR, PBM_SETBKCOLOR
           (t nil)))
        (:trackbar
         (case message
           (#x400 position) (#x401 low) (#x402 high)                              ; TBM_GETPOS, TBM_GETRANGEMIN, -MAX
           (#x405 (setf (w-control/position control) (w-clamp control (w-s32 lparam))) (redraw) 0) ; TBM_SETPOS
           (#x406 (setf (w-control/low control) (w-s16 lparam) (w-control/high control) (w-s16 (ash lparam -16))) ; TBM_SETRANGE
            (setf (w-control/position control) (w-clamp control position))
            (redraw)
            0)
           (#x407 (setf (w-control/low control) (w-s32 lparam)) (redraw) 0)      ; TBM_SETRANGEMIN
           (#x408 (setf (w-control/high control) (w-s32 lparam)) (redraw) 0)     ; TBM_SETRANGEMAX
           ((#x40F #x415 #x417 #x414) 0)                                          ; ticks, page and line size, TBM_CLEARTICS
           (t nil)))
        (:updown
         (case message
           (#x465 (setf (w-control/high control) (w-s16 lparam) (w-control/low control) (w-s16 (ash lparam -16))) 0) ; UDM_SETRANGE
           (#x466 (logior (ldb (byte 16 0) high) (ash (ldb (byte 16 0) low) 16)))  ; UDM_GETRANGE
           (#x467 (prog1 (w-updown-position control) (w-updown-set control (w-clamp control (w-s16 lparam))))) ; UDM_SETPOS
           (#x468 (ldb (byte 16 0) (w-updown-position control)))                   ; UDM_GETPOS
           (#x469 (prog1 (let ((b (w-control/buddy control))) (if b (w-control/handle b) 0)) ; UDM_SETBUDDY
                    (setf (w-control/buddy control) (w-control-of wparam))))
           (#x46A (let ((b (w-control/buddy control))) (if b (w-control/handle b) 0))) ; UDM_GETBUDDY
           (#x46F (setf (w-control/low control) (w-s32 wparam) (w-control/high control) (w-s32 lparam)) 0) ; UDM_SETRANGE32
           (#x470 (unless (= wparam 0) (w-put-u32 wparam (ldb (byte 32 0) low)))  ; UDM_GETRANGE32
            (unless (= lparam 0) (w-put-u32 lparam (ldb (byte 32 0) high)))
            0)
           (#x471 (prog1 (w-updown-position control) (w-updown-set control (w-clamp control (w-s32 lparam))))) ; UDM_SETPOS32
           (#x472 (unless (= lparam 0) (w-put-u32 lparam 0))                       ; UDM_GETPOS32
            (w-updown-position control))
           (t nil)))
        (t nil)))))

(defun w-edit-message (control message wparam lparam wide?)
  "MESSAGE sent to the edit field CONTROL: its result, or NIL when it is not one of an edit field's own."
  (case message
    (#xBA (w-edit-line-count control))                                           ; EM_GETLINECOUNT
    (#xC2 (setf (w-control/text control)                                         ; EM_REPLACESEL: at the end, the caret's place
                (concatenate 'string (w-control/text control) (or (if wide? (w-wstring lparam) (w-string lparam)) "")))
     (w-redraw-control control)
     0)
    (#xB0 (let ((n (length (w-control/text control))))                           ; EM_GETSEL
            (logior (if (w-edit-all? control) 0 n) (ash n 16))))
    (#xB1 (let ((start (w-s32 (ldb (byte 32 0) wparam))) (end (w-s32 (ldb (byte 32 0) lparam)))) ; EM_SETSEL: all of it, or none
            (setf (w-control/selection control)
                  (if (and (zerop start) (or (< end 0) (>= end (length (w-control/text control)))) (plusp (length (w-control/text control))))
                      :all -1))
            (w-redraw-control control)
            0))
    (#xCF (setf (w-control/read-only control) (/= wparam 0)) (w-redraw-control control) 1) ; EM_SETREADONLY
    (#x301 (w-edit-copy control) 0)                                               ; WM_COPY (D163)
    (#x300 (when (w-edit-copy control) (w-edit-clear control)) 0)                 ; WM_CUT
    (#x302 (w-edit-paste control) 0)                                              ; WM_PASTE
    (#x303 (w-edit-clear control) 0)                                              ; WM_CLEAR
    (#xB8 0)                                                                      ; EM_GETMODIFY
    (t nil)))

(defun w-control-message (control message wparam lparam wide?)
  "MESSAGE sent to CONTROL: its kind's own messages, then text, check state, a click, the edit limit and
enabling; its result."
  (let ((dialog (w-control/dialog control)) (kind (w-control/kind control)))
    (or (case kind
          (:list (w-list-message dialog control message wparam lparam wide?))
        ((:listview :treeview :tab :tooltip :link) (w-common-message control message wparam lparam wide?))
          (:combo (let ((as-list (cdr (assoc message +w-combo-messages+))))
                    (and as-list (w-list-message dialog control as-list wparam lparam wide?))))
          ((:progress :trackbar :updown) (w-range-message dialog control message wparam lparam))
          (:edit (w-edit-message control message wparam lparam wide?)))
        (case message
          (#xC (setf (w-control/text control) (or (if wide? (w-wstring lparam) (w-string lparam)) ""))   ; WM_SETTEXT
           (w-redraw-control control) 1)
          (#xD (w-control-text-out (w-control/text control) lparam wparam wide?))                          ; WM_GETTEXT
          (#xE (length (w-control/text control)))                                                           ; WM_GETTEXTLENGTH
          (#xF0 (w-control/check control))                                                                  ; BM_GETCHECK
          (#xF1 (setf (w-control/check control) (ldb (byte 2 0) wparam)) (w-redraw-control control) 0)    ; BM_SETCHECK
          (#xF5 (w-control-click dialog control) 0)                                                         ; BM_CLICK
          (#xC5 (setf (w-control/limit control) (if (zerop wparam) 30000 wparam)) 0)                        ; EM_LIMITTEXT
          (#xA (setf (w-control/enabled control) (/= wparam 0)) (w-redraw-control control) 0)              ; WM_ENABLE
          (t 0)))))

(defun w-window-id (window)
  "A child window's ID (its \"menu\" at creation, or SetWindowLongPtr's GWLP_ID), 32 bits."
  (or (cdr (assoc -12 (w-window/longs window))) 0))

(define-win32 w-get-dlg-item ("user32.dll" "GetDlgItem") (hwnd id)
  "The handle of the control or child window ID of the window HWND, or 0."
  (let* ((control (w-dialog-item hwnd id))
         (window (and (null control) (lookup-w-window hwnd)))
         (child (and window (find (ldb (byte 16 0) id) (w-children window) :key (lambda (w) (ldb (byte 16 0) (w-window-id w)))))))
    (cond (control (w-control/handle control))
          (child (w-window/handle child))
          (t (w-fail 1421 0)))))

(define-win32 w-get-dlg-ctrl-id ("user32.dll" "GetDlgCtrlID") (hwnd)
  "A control's or child window's ID."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (ldb (byte 32 0) (w-control/id control)))
          ((and window (w-window/parent window)) (w-window-id window))
          (t 0))))

(define-win32-both w-get-dlg-item-text ("user32.dll" ("GetDlgItemTextA") ("GetDlgItemTextW")) (hwnd id buffer (size :int))
  "Copy the text of the dialog's control ID; the characters copied."
  (let ((control (w-dialog-item hwnd id)))
    (if control (w-control-text-out (w-control/text control) buffer size wide?) (progn (w-control-text-out "" buffer size wide?) 0))))

(define-win32-both w-set-dlg-item-text ("user32.dll" ("SetDlgItemTextA") ("SetDlgItemTextW")) (hwnd id (text :text))
  "Set the text of the dialog's control ID."
  (let ((control (w-dialog-item hwnd id)))
    (if control (progn (setf (w-control/text control) (or text "")) (w-redraw-control control) 1) (w-fail 1421 0))))

(define-win32 w-get-dlg-item-int ("user32.dll" "GetDlgItemInt") (hwnd id translated (signed :int))
  "The number the dialog's control ID shows; *TRANSLATED says whether it is one."
  (let* ((control (w-dialog-item hwnd id))
         (text (string-trim " " (if control (w-control/text control) "")))
         (value (ignore-errors (parse-integer text)))
         (value (and value (if (zerop signed) (and (>= value 0) value) value))))
    (unless (= translated 0) (w-put-u32 translated (if value 1 0)))
    (if value (ldb (byte 32 0) value) 0)))

(define-win32 w-set-dlg-item-int ("user32.dll" "SetDlgItemInt") (hwnd id value (signed :int))
  "Show VALUE in the dialog's control ID, signed or not."
  (let ((control (w-dialog-item hwnd id)))
    (if control
        (progn (setf (w-control/text control) (princ-to-string (if (zerop signed) (ldb (byte 32 0) value) (w-s32 value))))
               (w-redraw-control control) 1)
        (w-fail 1421 0))))

(define-win32 w-check-dlg-button ("user32.dll" "CheckDlgButton") (hwnd id (check :uint))
  "Set the check state of the dialog's button ID."
  (let ((control (w-dialog-item hwnd id)))
    (if control (progn (setf (w-control/check control) (ldb (byte 2 0) check)) (w-redraw-control control) 1) (w-fail 1421 0))))

(define-win32 w-is-dlg-button-checked ("user32.dll" "IsDlgButtonChecked") (hwnd id)
  "The check state of the dialog's button ID."
  (let ((control (w-dialog-item hwnd id))) (if control (w-control/check control) 0)))

(define-win32 w-check-radio-button ("user32.dll" "CheckRadioButton") (hwnd (first :uint) (last :uint) (id :uint))
  "Check the radio button ID of the dialog and clear the others from FIRST to LAST."
  (let ((dialog (w-dialog-of hwnd)))
    (when dialog
      (dolist (c (w-dialog/controls dialog))
        (when (<= first (ldb (byte 16 0) (w-control/id c)) last)
          (setf (w-control/check c) (if (= (ldb (byte 16 0) (w-control/id c)) id) 1 0))
          (w-redraw-control c))))
    (if dialog 1 0)))

(define-win32-both w-send-dlg-item-message ("user32.dll" (:callback "SendDlgItemMessageA") (:callback "SendDlgItemMessageW"))
    (hwnd id (message :uint) wparam lparam)
  "Send MESSAGE to the dialog's control ID; its result."
  (let ((control (w-dialog-item hwnd id))) (if control (w-send-control control message wparam lparam wide?) 0)))

(define-win32-both w-send-message-any ("user32.dll" (:callback "SendMessageA") (:callback "SendMessageW"))
    (hwnd (message :uint) wparam lparam)
  "Send MESSAGE to a control, a dialog or another window; its result."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (w-send-control control message wparam lparam wide?))
          ((and window (member message '(#xC #xD #xE)))
           (case message
             (#xC (setf (w-window/title window) (or (if wide? (w-wstring lparam) (w-string lparam)) "")) (w-recompose) 1)
             (#xD (w-control-text-out (w-window/title window) lparam wparam wide?))
             (t (length (w-window/title window)))))
          (window (w-send-across window message wparam lparam))                ; D164: another program's too
          (t 0))))

(define-win32-both w-post-message ("user32.dll" ("PostMessageA") ("PostMessageW")) (hwnd (message :uint) wparam lparam)
  "Queue MESSAGE for the window or control HWND to come from GetMessage after the input before it (D160), in the
program the window is (D164: another program's too); 0 with error 1400 for no such window.  NULL posts it to the
thread, as PostThreadMessage does."
  (let* ((control (w-control-of hwnd)) (window (lookup-w-window hwnd))
         (gui (if window (w-window/gui window) (current-w-gui))))
    (if (or control window (= hwnd 0))
        (progn (call-with-mutex (w-gui/lock gui)
                 (lambda () (setf (w-gui/posted gui) (append (w-gui/posted gui) (list (list hwnd message wparam lparam))))))
               1)
        (w-fail 1400 0))))

(define-win32 w-set-foreground-window ("user32.dll" "SetForegroundWindow") (hwnd)
  "Whether HWND is a window: every window of DJOS's screen takes input as the topmost of its program does."
  (if (lookup-w-window hwnd) 1 0))

(define-win32-both w-set-window-text ("user32.dll" ("SetWindowTextA") ("SetWindowTextW")) (hwnd (text :text))
  "Set a window's title or a control's text."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (setf (w-control/text control) (or text "")) (w-redraw-control control) 1)
          (window (setf (w-window/title window) (or text "")) (when (w-window/visible window) (w-recompose)) 1)
          (t (w-fail 1400 0)))))

(define-win32-both w-get-window-text ("user32.dll" ("GetWindowTextA") ("GetWindowTextW")) (hwnd buffer (size :int))
  "Copy a window's title or a control's text; the characters copied."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (w-control-text-out (cond (control (w-control/text control)) (window (w-window/title window)) (t "")) buffer size wide?)))

(define-win32-both w-get-window-text-length ("user32.dll" ("GetWindowTextLengthA") ("GetWindowTextLengthW")) (hwnd)
  "The length of a window's title or a control's text."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (length (cond (control (w-control/text control)) (window (w-window/title window)) (t "")))))

(define-win32 w-enable-window ("user32.dll" "EnableWindow") (hwnd (enable :int))
  "Enable or disable a control or a window (a disabled window takes no input and its caption is gray); whether
it was disabled."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (prog1 (if (w-control/enabled control) 0 1)
                     (setf (w-control/enabled control) (/= enable 0))
                     (w-redraw-control control)))
          (window (prog1 (if (w-window/enabled window) 0 1)
                    (unless (eq (w-window/enabled window) (/= enable 0))
                      (setf (w-window/enabled window) (/= enable 0))
                      (when (w-window/visible window) (w-recompose)))))
          (t (w-fail 1400 0)))))

(define-win32 w-is-window-enabled ("user32.dll" "IsWindowEnabled") (hwnd)
  "Whether a control or window is enabled."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (if (w-control/enabled control) 1 0))
          (window (if (w-window/enabled window) 1 0))
          (t 0))))

(define-win32 w-init-common-controls-ex ("comctl32.dll" "InitCommonControlsEx") (nil)
  "Make comctl32's classes ready: DJOS's dialogs know its progress bars, trackbars and up-down controls."
  1)

(defun w-focus-handle (gui)
  "The handle of the window or control with GUI's focus, or 0: the focused control of the focus window's host, else
that window."
  (let* ((window (w-key-window gui))
         (dialog (and window (w-dialog-of (w-window/handle window))))
         (focus (and dialog (w-dialog/focus dialog))))
    (cond (focus (w-control/handle focus)) (window (w-window/handle window)) (t 0))))

(defun w-move-focus (handle thunk)
  "Move the program's focus to HANDLE, a window or a control, by calling THUNK, which sets it; WM_KILLFOCUS to what
had it (when that changes and it still exists), then WM_SETFOCUS to a window that took it.  From the program's Lisp
thread only.  The handle that had it."
  (let ((gui (current-w-gui)))
    (let ((old (w-focus-handle gui)))
      (funcall thunk)
      (unless (= old handle)
        (let ((control (w-control-of old)) (window (lookup-w-window old)))
          (cond (control (w-send-control control #x8 handle 0))              ; WM_KILLFOCUS
                (window (w-send window #x8 handle 0))))
        (let ((window (lookup-w-window handle)))
          (when window (w-send window #x7 old 0))))                          ; WM_SETFOCUS
      old)))

(define-win32 w-set-focus-call ("user32.dll" :callback "SetFocus") (hwnd)
  "Give a control or a window the focus (a window's own controls lose it); WM_KILLFOCUS to what had it, WM_SETFOCUS
to a window that takes it; the handle that had it."
  (let ((target (w-target-of hwnd)))
    (if target (w-give-focus target) (w-fail 1400 0))))

(define-win32 w-get-parent ("user32.dll" "GetParent") (hwnd)
  "A control's dialog or window, a child window's parent, else 0."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond ((and control (w-control/parent control)) (w-control/handle (w-control/parent control)))
          (control (w-window/handle (w-dialog/window (w-control/dialog control))))
          ((and window (w-window/container window)) (w-control/handle (w-window/container window)))   ; D160
          ((and window (w-window/parent window)) (w-window/handle (w-window/parent window)))
          (t 0))))

(define-win32 w-is-child ("user32.dll" "IsChild") (parent hwnd)
  "Whether HWND, a window or control, is a descendant of the window or control PARENT."
  (let* ((control (w-control-of hwnd))
         (window (if control (w-dialog/window (w-control/dialog control)) (lookup-w-window hwnd)))
         (ancestor (lookup-w-window parent)) (ancestor-control (w-control-of parent)))
    (cond (ancestor-control (if (or (and control (member ancestor-control (w-control-ancestors control)))
                                    ;; a window inside it, or inside a control inside it (D160)
                                    (and (null control) window
                                         (some (lambda (w) (let ((c (w-window/container w)))
                                                             (and c (or (eq c ancestor-control)
                                                                        (member ancestor-control (w-control-ancestors c))))))
                                               (cons window (w-ancestors window)))))
                                1 0))
          ((and window ancestor (or (and control (eq window ancestor)) (member ancestor (w-ancestors window)))) 1)
          (t 0))))

(define-win32 w-get-ancestor ("user32.dll" "GetAncestor") (hwnd (flags :uint))
  "GA_PARENT (1): the parent; GA_ROOT (2) and GA_ROOTOWNER (3): the top-level window."
  (let* ((control (w-control-of hwnd))
         (window (if control (w-dialog/window (w-control/dialog control)) (lookup-w-window hwnd))))
    (cond ((null window) 0)
          ((= flags 1) (cond ((and control (w-control/parent control)) (w-control/handle (w-control/parent control)))
                             (control (w-window/handle window))
                             ((w-window/container window) (w-control/handle (w-window/container window)))
                             ((w-window/parent window) (w-window/handle (w-window/parent window)))
                             (t 0)))
          (t (w-window/handle (w-top-level window))))))

(defconstant +w-desktop-window+ #x10000 "GetDesktopWindow's handle: the parent of top-level windows (D158).")

(define-win32 w-get-desktop-window ("user32.dll" "GetDesktopWindow") ()
  "The desktop window's handle, which SetParent takes and gives for top-level windows."
  +w-desktop-window+)

(defun w-reparent-control (control window &optional parent)
  "Move CONTROL into the host of WINDOW, inside the control PARENT of it or not (D159), at the same position relative
to its parent's corner; the window or control it was in."
  (let ((old (w-control/dialog control)) (new (w-host window)) (old-parent (w-control/parent control)))
    (multiple-value-bind (ox oy) (w-control-origin control)
      (setf (w-control/parent control) parent)
      (multiple-value-bind (nx ny) (w-control-origin control)
        (w-shift-control control (- nx ox) (- ny oy))))
    (unless (eq old new)
      (call-with-mutex *w-windows-lock*
        (lambda ()
          (setf (w-dialog/controls old) (remove control (w-dialog/controls old))
                (w-dialog/controls new) (append (w-dialog/controls new) (list control))
                (w-control/dialog control) new)
          (dolist (c (w-dialog/controls old)) (when (eq (w-control/buddy c) control) (setf (w-control/buddy c) nil)))))
      (when (eq (w-dialog/focus old) control) (setf (w-dialog/focus old) nil))
      (when (eq (w-dialog/pressed old) control) (setf (w-dialog/pressed old) nil))
      (w-refresh-host old))
    (w-refresh-host new)
    (or old-parent (w-dialog/window old))))

(defun w-reparent-window (window parent &optional container)
  "Make WINDOW (and its descendants) a child of PARENT, or top-level when PARENT is NIL, inside PARENT's control
CONTAINER or not (D160), at the same position in the new parent's client coordinates (the control's), above the new
parent's other descendants; its old parent or NIL, or the control it was inside."
  (let ((old (or (w-window/container window) (w-window/parent window))))
    (multiple-value-bind (ox oy) (w-parent-origin window)
      (let ((dx (- (w-window/x window) ox)) (dy (- (w-window/y window) oy))
            (subtree (remove-if-not (lambda (w) (w-descendant? w window)) *w-windows*)))
        (call-with-mutex *w-windows-lock*
          (lambda ()
            (let ((others (remove-if (lambda (w) (member w subtree)) *w-windows*)))
              (setf (w-window/parent window) parent (w-window/container window) container)
              (let ((k (if parent (position-if (lambda (w) (w-descendant? w parent)) others) 0)))
                (setq *w-windows* (append (subseq others 0 k) subtree (nthcdr k others)))))))
        (multiple-value-bind (nx ny) (w-parent-origin window)
          (w-shift window (- (+ nx dx) (w-window/x window)) (- (+ ny dy) (w-window/y window))))))
    (w-recompose)
    old))

(define-win32 w-set-parent ("user32.dll" :callback "SetParent") (hwnd new-parent)
  "Make the window or control HWND a child of the window or control NEW-PARENT (0 or the desktop: a top-level
window; a window goes inside a control, D160), at the same position in its client coordinates; the old parent (the
desktop for a top-level window), or 0."
  (let* ((control (w-control-of hwnd)) (window (lookup-w-window hwnd))
         (parent-control (w-control-of new-parent))
         (parent (and (/= new-parent 0) (/= new-parent +w-desktop-window+)
                      (if parent-control (w-dialog/window (w-control/dialog parent-control)) (lookup-w-window new-parent)))))
    (flet ((handle-of (old) (cond ((null old) +w-desktop-window+) ((w-control? old) (w-control/handle old)) (t (w-window/handle old)))))
      (cond ((and (/= new-parent 0) (/= new-parent +w-desktop-window+) (null parent)) (w-fail 1400 0))
            ((and control parent-control (or (eq control parent-control) (member control (w-control-ancestors parent-control))))
             (w-fail 87 0))
            (control (if parent (w-target-handle (w-reparent-control control parent parent-control)) (w-fail 1400 0)))
            ((null window) (w-fail 1400 0))
            ((and parent (w-descendant? parent window)) (w-fail 87 0))      ; into itself
            (t (handle-of (w-reparent-window window parent parent-control)))))))   ; into a control too (D160)

(defun w-client-origin (hwnd)
  "The screen point of the client area's corner of the window or control HWND, or NIL."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (multiple-value-bind (x y) (w-control-rect control)
                     (destructuring-bind (x1 y1 x2 y2) (w-client-rect (w-dialog/window (w-control/dialog control)))
                       (declare (ignore x2 y2))
                       (list (+ x1 x) (+ y1 y)))))
          (window (subseq (w-client-rect window) 0 2))
          ((= hwnd 0) (list 0 0))
          (t nil))))

(defun w-map-points (from to address count)
  "Move the COUNT points at ADDRESS from the client coordinates of FROM to those of TO (0: the screen); true when
both exist."
  (let ((from-origin (w-client-origin from)) (to-origin (w-client-origin to)))
    (when (and from-origin to-origin)
      (let ((b (w-read address (* 8 count))) (dx (- (first from-origin) (first to-origin))) (dy (- (second from-origin) (second to-origin))))
        (dotimes (k count)
          (put-u32 b (* 8 k) (ldb (byte 32 0) (+ (w-s32 (little-endian-u32 b (* 8 k))) dx)))
          (put-u32 b (+ (* 8 k) 4) (ldb (byte 32 0) (+ (w-s32 (little-endian-u32 b (+ (* 8 k) 4))) dy))))
        (w-write address b)
        (values t dx dy)))))

(define-win32 w-screen-to-client ("user32.dll" "ScreenToClient") (hwnd point)
  "Turn the POINT at POINT from the screen's coordinates into the client coordinates of HWND."
  (if (w-map-points 0 hwnd point 1) 1 0))

(define-win32 w-client-to-screen ("user32.dll" "ClientToScreen") (hwnd point)
  "Turn the POINT at POINT from the client coordinates of HWND into the screen's."
  (if (w-map-points hwnd 0 point 1) 1 0))

(define-win32 w-map-window-points ("user32.dll" "MapWindowPoints") (from to points (count :uint))
  "Move COUNT points at POINTS from FROM's client coordinates to TO's (0: the screen); the offset, x in the low
16 bits and y in the high."
  (multiple-value-bind (ok dx dy) (w-map-points from to points count)
    (if ok (logior (ldb (byte 16 0) dx) (ash (ldb (byte 16 0) dy) 16)) (w-fail 1400 0))))

(define-win32 w-enum-child-windows ("user32.dll" :callback "EnumChildWindows") (hwnd procedure lparam)
  "Call PROCEDURE with each descendant of the window HWND (child windows and controls, each child before its
own descendants) and LPARAM, until it answers 0."
  (let ((window (lookup-w-window hwnd)))
    (labels ((handles (window)
               (append (let ((dialog (w-dialog-of (w-window/handle window))))
                         (and dialog (mapcar #'w-control/handle (w-dialog/controls dialog))))
                       (mapcan (lambda (child) (cons (w-window/handle child) (handles child)))
                               (reverse (w-children window))))))
      (when window
        (dolist (handle (handles window))
          (when (= (ldb (byte 32 0) (%w-call-back procedure handle lparam 0 0)) 0) (return))))
      1)))

(define-win32 w-map-dialog-rect ("user32.dll" "MapDialogRect") (hwnd rect)
  "Turn the RECT at RECT from dialog units into pixels: two each way."
  (declare (ignore hwnd))
  (w-put-rect rect (mapcar (lambda (v) (* 2 v)) (w-get-rect rect)))
  1)

;;; ---- controls as windows (D156): CreateWindowEx of a system class, subclassing, the window functions

(defparameter +w-system-classes+
  '("BUTTON" "EDIT" "STATIC" "LISTBOX" "COMBOBOX" "MSCTLS_PROGRESS32" "MSCTLS_TRACKBAR32" "MSCTLS_UPDOWN32"
    "SYSLISTVIEW32" "SYSTREEVIEW32" "SYSTABCONTROL32" "TOOLTIPS_CLASS32" "SYSLINK")
  "The window classes whose windows are W-CONTROLs: USER32's controls and comctl32's that DJOS has.")

(defun w-host (window)
  "WINDOW's host of child controls: its dialog, or one made for an ordinary window the first time."
  (or (w-dialog-of (w-window/handle window))
      (let ((host (make-w-dialog nil nil)))
        (setf (w-dialog/window host) window (w-dialog/real? host) nil)
        (call-with-mutex *w-windows-lock* (lambda () (setf (gethash (w-window/handle window) *w-dialogs*) host)))
        host)))

(defun w-refresh-host (dialog)
  "Draw DIALOG's window again after a control moved or hid: a dialog at once, an ordinary window by WM_PAINT."
  (let ((window (w-dialog/window dialog)))
    (when (w-window/visible window)
      (if (w-dialog/real? dialog) (w-draw-dialog dialog) (w-invalidate window nil t)))))

(defun w-create-control (klass title style x y width height parent id &optional (wide t))
  "CreateWindowEx of the system class KLASS (upper case): a child control of the window PARENT, or inside the
control PARENT (D159: X and Y from its corner, notifications to it), at X, Y in its client pixels; a tooltip
control, a popup, belongs to its owner PARENT's window.  Its handle."
  (let* ((parent-control (w-control-of parent))
         (window (if parent-control (w-dialog/window (w-control/dialog parent-control)) (lookup-w-window parent)))
         (tooltip? (string= klass "TOOLTIPS_CLASS32")))
    (if (or (null window) (not (or tooltip? (logtest style #x40000000))))      ; WS_CHILD of a window
        (w-fail 1406 0)
        (let* ((host (w-host window))
               (control (w-setup-control
                         (make-w-control (w-new-handle :control) host (ldb (byte 32 0) id) (w-control-kind klass style)
                                         (if tooltip? (logior style #x10000000) style)
                                         (+ x (if parent-control (w-control/x parent-control) 0))
                                         (+ y (if parent-control (w-control/y parent-control) 0))
                                         (max 0 width) (max 0 height) (or title "")))))
          (setf (w-control/parent control) (and (not tooltip?) parent-control)
                (w-control/wide control) wide)
          (w-common-setup control)
          (w-attach-buddy control (car (last (w-dialog/controls host))))
          (call-with-mutex *w-windows-lock*
            (lambda ()
              (setf (gethash (w-control/handle control) *w-controls*) control
                    (w-dialog/controls host) (append (w-dialog/controls host) (list control)))))
          (w-redraw-control control)
          (w-control/handle control)))))

(define-win32-both w-create-window-any ("user32.dll" (:callback "CreateWindowExA") (:callback "CreateWindowExW"))
    ((ex-style :uint) klass (title :text) (style :uint) (x :int) (y :int) (width :int) (height :int) parent menu)
  "Create a window: a child control of a system class (BUTTON, EDIT, STATIC, LISTBOX, COMBOBOX and comctl32's
progress bar, trackbar and up-down control), else a window of a class the program registered."
  (declare (ignore ex-style))
  (let ((name (and (>= klass #x10000) (string-upcase (if wide? (w-wstring klass) (w-string klass))))))
    (cond ((and name (member name +w-system-classes+ :test #'string=))
           (w-create-control name title style x y width height parent menu wide?))
          (wide? (w-create-window))                                ; inside a control too (D160)
          (t (w-fail 1407 0)))))

(defun w-container-geometry (control)
  "*W-CONTAINER-GEOMETRY*: where a window inside CONTROL may show on the screen (CONTROL's rectangle within the
controls it is inside, NIL while it is hidden) and CONTROL's corner on the screen (D160)."
  (let* ((window (w-dialog/window (w-control/dialog control))) (origin (w-client-rect window)))
    (flet ((screen-rect (c) (multiple-value-bind (x y width height) (w-control-rect c)
                              (let ((x1 (+ (first origin) x)) (y1 (+ (second origin) y))) (list x1 y1 (+ x1 width) (+ y1 height))))))
      (values (and (w-control-shown? control)
                   (fold-left (lambda (clip c) (w-intersection clip (screen-rect c))) (screen-rect control) (w-control-ancestors control)))
              (+ (first origin) (w-control/x control)) (+ (second origin) (w-control/y control))))))

(setq *w-container-geometry* #'w-container-geometry *w-container-window* #'w-control-of)

(defun w-destroy-control (control)
  "Destroy the child control CONTROL, the controls inside it first (D159): WM_DESTROY to its procedure, then gone
from its host."
  (let ((dialog (w-control/dialog control)))
    (mapc #'w-destroy-control (w-control-children control))
    (mapc #'w-destroy (w-contained-windows control))                   ; the windows inside it (D160)
    (w-common-gone control)
    (w-send-control control #x2 0 0)
    (call-with-mutex *w-windows-lock*
      (lambda ()
        (remhash (w-control/handle control) *w-controls*)
        (setf (w-dialog/controls dialog) (remove control (w-dialog/controls dialog)))
        (dolist (c (w-dialog/controls dialog)) (when (eq (w-control/buddy c) control) (setf (w-control/buddy c) nil)))))
    (when (eq (w-dialog/focus dialog) control) (setf (w-dialog/focus dialog) nil))
    (when (eq (w-dialog/pressed dialog) control) (setf (w-dialog/pressed dialog) nil))
    (w-refresh-host dialog)))

(defun w-window-gone (window tell?)
  "WINDOW is gone (*W-WINDOW-GONE*): its child controls go too, each told by WM_DESTROY when TELL?."
  (let ((dialog (w-dialog-of (w-window/handle window))))
    (when dialog
      (when tell? (dolist (c (w-dialog/controls dialog)) (w-send-control c #x2 0 0)))
      (w-forget-dialog dialog))))

(defun w-child-input (window message x y buttons)
  "*W-CHILD-INPUT*: the mouse MESSAGE at the client point X, Y of WINDOW for the child control there (a button
released for the one pressed), its coordinates the control's; NIL for WINDOW itself."
  (let ((dialog (w-dialog-of (w-window/handle window))))
    (w-tooltips-see window message x y)
    (when (and dialog (<= #x200 message #x20E)
               ;; a tip with links over the point has the mouse (D161)
               (not (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
                      (declare (ignore x2 y2))
                      (w-tip-covers? (+ x1 x) (+ y1 y)))))
      (let ((control (or (and (= message #x202) (w-dialog/pressed dialog)) (w-control-at dialog x y))))
        (when control
          (list (w-control/handle control) (if (= message #x201) (w-double-click? control x y) message) buttons
                (logior (ldb (byte 16 0) (- x (w-control/x control))) (ash (ldb (byte 16 0) (- y (w-control/y control))) 16))))))))

(defvar *w-last-press* nil "The control the left button last went down on, when and where: (handle time x y).")

(defun w-double-click? (control x y)
  "WM_LBUTTONDOWN at X, Y on CONTROL, or WM_LBUTTONDBLCLK when it is the second press on it within half a second and
four pixels (D159: the classes of controls have CS_DBLCLKS)."
  (let ((now (get-internal-real-time)) (last *w-last-press*))
    (if (and last (= (first last) (w-control/handle control))
             (< (- now (second last)) (floor internal-time-units-per-second 2))
             (<= (abs (- x (third last))) 4) (<= (abs (- y (fourth last))) 4))
        (progn (setq *w-last-press* nil) #x203)
        (progn (setq *w-last-press* (list (w-control/handle control) now x y)) #x201))))

(defun w-key-input (window message)
  "*W-KEY-INPUT*: the key or character MESSAGE for WINDOW addressed to its focused child control, or NIL."
  (let* ((dialog (w-dialog-of (w-window/handle window))) (focus (and dialog (w-dialog/focus dialog))))
    (and focus (w-control-shown? focus) (cons (w-control/handle focus) (rest message)))))

(defun w-after-paint (window)
  "*W-AFTER-PAINT*: an ordinary window painted; its child controls are drawn over it, and a tooltip's tip showing
over it again (D159)."
  (let ((dialog (w-dialog-of (w-window/handle window))))
    (when (and dialog (not (w-dialog/real? dialog)) (w-window/visible window))
      (w-ask-colors dialog)
      (let ((*w-painting* t)) (w-draw-controls dialog)))
    (w-tips-redraw)))

(setq *w-child-input* #'w-child-input *w-key-input* #'w-key-input
      *w-after-paint* #'w-after-paint *w-window-gone* #'w-window-gone)

(define-win32 w-dispatch-message-any ("user32.dll" :callback "DispatchMessageW" "DispatchMessageA") (msg)
  "Send the MSG at MSG to its window's procedure, a child control's too; the result.  A mouse message is preceded
by WM_SETCURSOR to the window under the mouse, a control's host for a control, unless a window has the capture
(D161: Windows sends it as the mouse moves, before GetMessage returns; here the procedure may be called)."
  (let* ((b (w-read msg 32)) (control (w-control-of (u64 b 0))) (message (little-endian-u32 b 8)))
    (when (and (<= #x200 message #x20E) (zerop (w-gui/capture (current-w-gui)))
               (not (and control (eq (w-control/kind control) :tooltip))))    ; what W-TOOLTIPS-SEE posts
      (w-mouse-set-cursor (u64 b 0) message))
    (if control
        (w-send-control control (little-endian-u32 b 8) (u64 b 16) (u64 b 24))
        (w-dispatch-message))))

(define-win32 w-show-window-any ("user32.dll" :callback "ShowWindow") (hwnd (show :int))
  "Show or hide a window or a child control; whether it was visible."
  (let ((control (w-control-of hwnd)))
    (if control
        (prog1 (if (w-control/visible control) 1 0)
          (unless (eq (w-control/visible control) (/= show 0))
            (setf (w-control/visible control) (/= show 0))
            (when (and (not (w-control/visible control)) (eq control (w-dialog/focus (w-control/dialog control))))
              (setf (w-dialog/focus (w-control/dialog control)) nil))
            (w-refresh-host (w-control/dialog control))))
        (w-show-window))))

(defun w-shift-control (control dx dy)
  "Move CONTROL and the controls inside it by DX, DY."
  (incf (w-control/x control) dx)
  (incf (w-control/y control) dy)
  (dolist (c (w-control-children control)) (w-shift-control c dx dy))
  (dolist (window (w-contained-windows control)) (w-shift window dx dy)))

(defun w-place-control (control x y width height)
  "Move CONTROL to X, Y in its parent's client pixels (its parent control's, D159, else its host's), the controls
inside it along, and size it, WIDTH and HEIGHT; NIL leaves a pair as it is."
  (when x
    (multiple-value-bind (ox oy) (w-control-origin control)
      (w-shift-control control (- (+ ox x) (w-control/x control)) (- (+ oy y) (w-control/y control)))))
  (when width (setf (w-control/width control) (max 0 width) (w-control/height control) (max 0 height)))
  (w-refresh-host (w-control/dialog control)))

(define-win32 w-move-window-any ("user32.dll" :callback "MoveWindow") (hwnd (x :int) (y :int) (width :int) (height :int) nil)
  "Move and size a window or a child control."
  (let ((control (w-control-of hwnd)))
    (if control (progn (w-place-control control x y width height) 1) (w-move-window))))

(define-win32 w-set-window-pos ("user32.dll" :callback "SetWindowPos")
    (hwnd nil (x :int) (y :int) (width :int) (height :int) (flags :uint))
  "Move, size, show or hide a window or a child control as FLAGS say (SWP_NOSIZE, SWP_NOMOVE, SWP_SHOWWINDOW,
SWP_HIDEWINDOW); the stacking order stays."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd))
        (move? (not (logtest flags 2))) (size? (not (logtest flags 1))))
    (cond (control
           (w-place-control control (and move? x) y (and size? width) height)
           (when (logtest flags #xC0)
             (setf (w-control/visible control) (logtest flags #x40))
             (w-refresh-host (w-control/dialog control)))
           1)
          (window
           (when (or move? size?) (w-place-window window (and move? x) y (and size? width) height))
           (cond ((logtest flags #x40) (w-show window t))
                 ((logtest flags #x80) (w-show window nil)))
           1)
          (t (w-fail 1400 0)))))

(define-win32 w-is-window ("user32.dll" "IsWindow") (hwnd)
  "Whether HWND is a window or a child control that exists."
  (if (or (w-control-of hwnd) (lookup-w-window hwnd)) 1 0))

(define-win32 w-is-window-visible ("user32.dll" "IsWindowVisible") (hwnd)
  "Whether a window, or a child control and its window, is visible."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (if (and (w-control-shown? control) (w-window/visible (w-dialog/window (w-control/dialog control)))) 1 0))
          (window (if (w-shown? window) 1 0))
          (t 0))))

(define-win32 w-get-focus ("user32.dll" "GetFocus") ()
  "The control or window with the focus: SetFocus's window (or its focused control) while it is in the program's
topmost window, else that window or its focused control; 0 for none."
  (w-focus-handle (current-w-gui)))

(define-win32 w-get-client-rect ("user32.dll" "GetClientRect") (hwnd rect)
  "The client area's size of a window or child control, as a RECT from 0, 0."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (multiple-value-bind (x y width height) (w-control-rect control)
                     (declare (ignore x y))
                     (w-put-rect rect (list 0 0 width height)) 1))
          (window (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
                    (w-put-rect rect (list 0 0 (- x2 x1) (- y2 y1))) 1))
          (t (w-fail 1400 0)))))

(define-win32 w-get-window-rect ("user32.dll" "GetWindowRect") (hwnd rect)
  "The rectangle on the screen of a window or child control."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (multiple-value-bind (x y width height) (w-control-rect control)
                     (destructuring-bind (x1 y1 x2 y2) (w-client-rect (w-dialog/window (w-control/dialog control)))
                       (declare (ignore x2 y2))
                       (w-put-rect rect (list (+ x1 x) (+ y1 y) (+ x1 x width) (+ y1 y height))) 1)))
          (window (w-put-rect rect (list (w-window/x window) (w-window/y window)
                                         (+ (w-window/x window) (w-window/width window)) (+ (w-window/y window) (w-window/height window))))
                  1)
          (t (w-fail 1400 0)))))

(define-win32 w-invalidate-rect ("user32.dll" "InvalidateRect") (hwnd rect (erase :int))
  "Ask for a window's client area (RECT, or all of it) to be painted, or draw a child control again."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (w-redraw-control control) 1)
          (window (w-invalidate window (if (= rect 0) nil (w-get-rect rect)) (/= erase 0)) 1)
          ((= hwnd 0) (w-recompose) 1)
          (t 0))))

;;; class procedures in ring 3's terms

(defun w-class-procedure-address ()
  "The address DJOS gives every procedure of its own classes (a control's, a dialog's): DjosWindowProc's, which
runs the right one for the window it is called for."
  (w-function-address "DjosWindowProc"))

(defun w-class-procedure (hwnd message wparam lparam)
  "Run the procedure of HWND's class: a control's, or a dialog's; its result."
  (let ((control (w-control-of hwnd)) (dialog (w-dialog-of hwnd)))
    (cond (control (w-control-default control message wparam lparam t))
          ((and dialog (w-dialog/real? dialog))
           (funcall (w-dialog-procedure dialog) (w-dialog/window dialog) message wparam lparam))
          (t 0))))

(define-win32 w-djos-window-proc ("user32.dll" :callback "DjosWindowProc") (hwnd (message :uint) wparam lparam)
  "The procedure of DJOS's own classes, as ring 3 sees it: GetWindowLongPtr(GWLP_WNDPROC) of a control or dialog."
  (w-class-procedure hwnd message wparam lparam))

(define-win32-both w-call-window-proc ("user32.dll" (:callback "CallWindowProcA") (:callback "CallWindowProcW"))
    (procedure hwnd (message :uint) wparam lparam)
  "Call the window procedure PROCEDURE, which a subclass kept: DJOS's own class procedure, or the program's."
  (cond ((= procedure 0) 0)
        ((= procedure (w-class-procedure-address)) (w-class-procedure hwnd message wparam lparam))
        (t (values (%w-call-back procedure hwnd message wparam lparam)))))

(define-win32-both w-def-dlg-proc ("user32.dll" (:callback "DefDlgProcA") (:callback "DefDlgProcW")) (hwnd (message :uint) wparam lparam)
  "The dialog's default procedure."
  (let ((dialog (w-dialog-of hwnd))) (if dialog (w-dialog-default dialog message wparam lparam) 0)))

(defun w-long (hwnd index)
  "GetWindowLongPtr's value of HWND at INDEX, a signed offset: GWLP_WNDPROC, GWLP_ID, GWL_STYLE, GWLP_HWNDPARENT,
GWLP_HINSTANCE, else what SetWindowLongPtr put there (0)."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (flet ((stored (longs) (or (cdr (assoc index longs)) 0)))
      (cond (control
             (case index
               (-4 (or (w-control/procedure control) (w-class-procedure-address)))
               (-12 (w-control/id control))
               (-16 (w-control/style control))
               (-8 (w-window/handle (w-dialog/window (w-control/dialog control))))
               (t (stored (w-control/longs control)))))
            (window
             (case index
               (-4 (let ((p (w-window/procedure window))) (if (functionp p) (w-class-procedure-address) p)))
               (-16 (w-window/style window))
               (-6 (or (w-class/instance (w-window/class window)) 0))
               (-8 (let ((parent (w-window/parent window))) (if parent (w-window/handle parent) 0)))
               (t (stored (w-window/longs window)))))
            (t (w-fail 1400 0))))))

(defun w-set-long (hwnd index value)
  "SetWindowLongPtr: put VALUE at INDEX of HWND, a new procedure at GWLP_WNDPROC (a subclass, or DJOS's own class
procedure back); the value before."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)) (old (w-long hwnd index)))
    (flet ((store (longs) (cons (cons index value) (remove index longs :key #'car))))
      (cond (control
             (case index
               (-4 (setf (w-control/procedure control) (if (= value (w-class-procedure-address)) nil value)))
               ((-12 -16 -8))
               (t (setf (w-control/longs control) (store (w-control/longs control))))))
            (window
             (case index
               (-4 (setf (w-window/procedure window)
                         (let ((dialog (w-dialog-of hwnd)))
                           (if (and dialog (w-dialog/real? dialog) (= value (w-class-procedure-address)))
                               (w-dialog-procedure dialog)
                               value))))
               ((-16 -6 -8))
               (t (setf (w-window/longs window) (store (w-window/longs window))))))))
    old))

(define-win32 w-get-window-long-ptr ("user32.dll" "GetWindowLongPtrW" "GetWindowLongPtrA") (hwnd (index :int))
  "A window's or control's value at INDEX."
  (ldb (byte 64 0) (w-long hwnd index)))
(define-win32 w-get-window-long ("user32.dll" "GetWindowLongW" "GetWindowLongA") (hwnd (index :int))
  "A window's or control's value at INDEX, 32 bits of it."
  (ldb (byte 32 0) (w-long hwnd index)))
(define-win32 w-set-window-long-ptr ("user32.dll" "SetWindowLongPtrW" "SetWindowLongPtrA") (hwnd (index :int) value)
  "Put VALUE at INDEX of a window or control; the value before."
  (ldb (byte 64 0) (w-set-long hwnd index value)))
(define-win32 w-set-window-long ("user32.dll" "SetWindowLongW" "SetWindowLongA") (hwnd (index :int) (value :int))
  "Put the 32-bit VALUE at INDEX of a window or control; the value before, 32 bits of it."
  (ldb (byte 32 0) (w-set-long hwnd index value)))

;;; ---- driving dialogs from Lisp

(defun w-control-value (control)
  "What WIN32-CONTROLS shows of CONTROL's state: a list or combo box's selection, a progress bar's, trackbar's or
up-down control's position, else the check state."
  (case (w-control/kind control)
    ((:list :combo) (w-control/selection control))
    ((:progress :trackbar) (w-control/position control))
    (:updown (w-updown-position control))
    ((:listview :treeview :tab :tooltip) (w-common-value control))
    (t (w-control/check control))))

(defun win32-controls (&optional handle)
  "The visible controls of the dialog or window HANDLE (by default the topmost visible one that has controls):
(handle id kind text (x y width height) value enabled) each, the rectangle on the screen as the control shows now,
the value its check state, its selection (a list or combo box) or its position (a progress bar, trackbar or up-down control)."
  (let* ((window (if handle (lookup-w-window handle)
                     (find-if (lambda (w) (and (w-window/visible w) (w-dialog-of (w-window/handle w)))) *w-windows*)))
         (dialog (and window (w-dialog-of (w-window/handle window)))))
    (when dialog
      (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
        (declare (ignore x2 y2))
        (mapcar (lambda (c)
                  (multiple-value-bind (x y width height) (w-control-rect c)
                    (list (w-control/handle c) (w-s32 (w-control/id c)) (w-control/kind c) (w-control/text c)
                          (list (+ x1 x) (+ y1 y) width height) (w-control-value c) (w-control/enabled c))))
                (remove-if-not #'w-control-shown? (w-dialog/controls dialog)))))))

(defun w-named-control (name controls)
  "The entry of CONTROLS (WIN32-CONTROLS's) that NAME designates: the control with that ID, or whose text without
its ampersands is NAME; for a label (static text, group box), the control after it that takes the focus."
  (let ((k (position-if (lambda (c) (if (integerp name)
                                        (= (second c) name)
                                        (string-equal (remove #\& (fourth c)) name)))
                        controls)))
    (when k
      (let ((entry (nth k controls)))
        (if (member (third entry) '(:static :group))
            (find-if (lambda (c) (and (seventh c) (not (member (third c) '(:static :group :other :progress :updown)))))
                     controls :start (1+ k))
            entry)))))

(defun win32-click-control (name &optional handle)
  "Click the middle of the control of the dialog HANDLE (by default the topmost visible one) that NAME designates:
an ID, the control's text without its ampersands, or the text of the label before it.  Its handle, or NIL when
there is none."
  (let ((entry (w-named-control name (win32-controls handle))))
    (when entry
      (destructuring-bind (x y width height) (fifth entry)
        (win32-click (+ x (floor width 2)) (+ y (floor height 2)))
        (first entry)))))

(defun win32-choose (name item &optional handle)
  "Choose ITEM, an item's text, in the list or combo box NAME (as WIN32-CLICK-CONTROL takes it) of the dialog HANDLE
by clicking it, a combo box's list first dropped down.  The control's handle, or NIL when there is no such
control or the item is not in sight."
  (let* ((entry (w-named-control name (win32-controls handle)))
         (control (and entry (w-control-of (first entry))))
         (k (and control (position item (w-control/items control) :key #'car :test #'string-equal))))
    (when k
      (destructuring-bind (x y width height) (fifth entry)
        (declare (ignore height))
        (case (w-control/kind control)
          (:list (let ((row (- k (w-control/top control))))
                   (when (< -1 row (w-list-rows control))
                     (win32-click (+ x 8) (+ y 2 (* 16 row) 8))
                     (first entry))))
          (:combo (let* ((dropped? (w-control/dropped control))
                         (row (- k (if dropped? (w-control/top control) (w-drop-top control)))))
                    (when (< -1 row (w-combo-rows control))
                      (unless dropped? (win32-click (+ x width -9) (+ y (floor +w-combo-field+ 2))))
                      (win32-click (+ x 8) (+ y +w-combo-field+ 2 (* 16 row) 8))
                      (first entry)))))))))

(defun win32-window-enabled (handle)
  "Whether the window HANDLE takes input: NIL while a modal dialog it owns is up, or EnableWindow disabled it."
  (let ((window (lookup-w-window handle))) (and window (w-window/enabled window))))

(defun win32-type (text &key (process nil))
  "Type TEXT into the topmost window of PROCESS (by default the topmost window): a WM_CHAR for each character."
  (let ((window (if process
                    (find (win32/gui (process/win32 process)) *w-windows* :key #'w-window/gui)
                    (find-if #'w-window/visible *w-windows*))))
    (when window
      (loop for c across text do (w-post-input (w-window/gui window) (list :char (char-code c))))
      (w-window/handle window))))

(import '(win32-controls win32-click-control win32-choose win32-type win32-window-enabled) "COMMON-LISP-USER")
