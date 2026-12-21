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
range LOW to HIGH, POSITION and STEP of a progress bar, trackbar or up-down control; an up-down's BUDDY."
  (handle nil :read-only t) (dialog nil :read-only t) (id nil :read-only t) (kind nil :read-only t)
  (style nil :read-only t) x (y nil :read-only t) width height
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
  (buddy nil))

(defstruct (w-dialog (:conc-name w-dialog/) (:predicate w-dialog?) (:constructor make-w-dialog (procedure modal?))
                     (:copier nil))
  "A dialog: its window, the program's DLGPROC (an address, or a Lisp function for MessageBox), its controls in
template order, the focused one, the owner window a modal dialog disabled and, once EndDialog is called, the
result."
  (window nil)
  (procedure nil :read-only t)
  (modal? nil :read-only t)
  (controls '())
  (focus nil)
  (pressed nil)                         ; the control the left button went down on
  (owner nil)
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
                                       ("MSCTLS_TRACKBAR32" . :trackbar) ("MSCTLS_UPDOWN32" . :updown))
                               :test #'string=))
                   class)))
    (case class
      (#x80 (case (logand style 15)
              (0 :button) (1 :default-button) ((2 3 5 6) :checkbox) ((4 9) :radio) (7 :group) (t :button)))
      (#x81 :edit)
      (#x82 (if (member (logand style #x1F) '(3 14)) :other :static)) ; SS_ICON, SS_BITMAP
      (#x83 :list)
      (#x85 :combo)
      ((:progress :trackbar :updown) class)
      (t :other))))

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

(defun w-draw-items (canvas control x y width rows top)
  "Draw ROWS rows of CONTROL's items from TOP at X, Y, WIDTH wide, the selected one highlighted."
  (let ((items (w-control/items control)) (white (w-color 255 255 255)) (navy (w-color 0 0 128)))
    (dotimes (row rows)
      (let ((k (+ top row)) (ry (+ y (* 16 row))))
        (when (< k (length items))
          (let ((selected? (= k (w-control/selection control))))
            (fill-rectangle canvas x ry width 16 (if selected? navy white))
            (w-draw-label canvas (+ x 2) ry (+ x width) (w-plain-text (car (aref items k))) nil
                          (if selected? white (w-ink control)) (if selected? navy white))))))))

(defun w-draw-control (dialog control)
  "Draw CONTROL of DIALOG on the screen, in its window's client area."
  (destructuring-bind (cx cy cx2 cy2) (w-client-rect (w-dialog/window dialog))
    (multiple-value-bind (rx ry rw rh) (w-control-rect control)
      (let* ((canvas (w-screen))
             (x (+ cx rx)) (y (+ cy ry))
             (width (max 0 (min rw (- cx2 x)))) (height (max 0 (min rh (- cy2 y))))
             (gray (w-color 192 192 192)) (white (w-color 255 255 255)) (black (w-color 0 0 0))
             (navy (w-color 0 0 128)) (ink (w-ink control))
             (focus? (eq control (w-dialog/focus dialog))))
        (when (and (plusp width) (plusp height))
          (case (w-control/kind control)
            ((:button :default-button)
             (multiple-value-bind (text mnemonic) (w-label-text (w-control/text control))
               (fill-rectangle canvas x y width height gray)
               (when (or (eq (w-control/kind control) :default-button) focus?) (w-draw-box canvas x y width height black))
               (w-draw-bevel canvas (1+ x) (1+ y) (- width 2) (- height 2) (not (eq control (w-dialog/pressed dialog))))
               (w-draw-label canvas (+ x (max 2 (floor (- width (* 8 (length text))) 2))) (+ y (max 0 (floor (- height 16) 2)))
                             (+ x width) text mnemonic ink gray)))
            ((:checkbox :radio)
             (multiple-value-bind (text mnemonic) (w-label-text (w-control/text control))
               (let ((by (+ y (max 0 (floor (- height 12) 2)))))
                 (fill-rectangle canvas x y width height gray)
                 (fill-rectangle canvas x by 12 12 white)
                 (w-draw-bevel canvas x by 12 12 nil)
                 (unless (zerop (w-control/check control)) (fill-rectangle canvas (+ x 3) (+ by 3) 6 6 ink))
                 (w-draw-label canvas (+ x 16) (+ y (max 0 (floor (- height 16) 2))) (+ x width) text mnemonic ink gray)
                 (when focus? (fill-rectangle canvas (+ x 16) (+ y height -1) (min (- width 16) (* 8 (length text))) 1 black)))))
            (:group
             (multiple-value-bind (text mnemonic) (w-label-text (w-control/text control))
               (let ((line (w-color 128 128 128)))
                 (w-draw-box canvas x (+ y 8) width (- height 8) line)
                 (w-draw-label canvas (+ x 8) y (+ x width) text mnemonic ink gray))))
            (:static
             (multiple-value-bind (text mnemonic)
                 (if (w-style? control #x80) (w-plain-text (w-control/text control)) (w-label-text (w-control/text control)))
               (fill-rectangle canvas x y width height gray)
               (let ((lines (w-wrap-lines text (max 1 (floor width 8)))) (align (logand (w-control/style control) 3)))
                 (loop for line in lines for ty from y by 16 for first = t then nil
                       while (<= (+ ty 16) (+ y (max height 16)))
                       do (w-draw-label canvas (case align
                                                 (1 (+ x (max 0 (floor (- width (* 8 (length line))) 2))))
                                                 (2 (+ x (max 0 (- width (* 8 (length line))))))
                                                 (t x))
                                        ty (+ x width) line (and first mnemonic) ink gray)))))
            (:edit
             (fill-rectangle canvas x y width height (if (w-control/read-only control) gray white))
             (w-draw-bevel canvas x y width height nil)
             (let* ((background (if (w-control/read-only control) gray white))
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
                     (w-draw-label canvas (+ x 3) ty (+ x width) visible nil ink background)
                     (when focus? (fill-rectangle canvas (+ x 3 (* 8 (length visible))) ty 1 16 black))))))
            (:list
             (fill-rectangle canvas x y width height white)
             (w-draw-bevel canvas x y width height nil)
             (w-draw-items canvas control (+ x 2) (+ y 2) (- width 4) (min (w-list-rows control) (floor (- height 4) 16))
                           (w-control/top control))
             (when focus? (w-draw-box canvas (1+ x) (1+ y) (- width 2) (- height 2) (w-color 128 128 128))))
            (:combo
             (let* ((field (min height +w-combo-field+)) (bx (+ x width -18))
                    (highlight? (and focus? (= (w-combo-type control) 3))))
               (fill-rectangle canvas x y width field white)
               (w-draw-bevel canvas x y width field nil)
               (fill-rectangle canvas bx (+ y 2) 16 (- field 4) gray)
               (w-draw-bevel canvas bx (+ y 2) 16 (- field 4) t)
               (w-draw-arrow canvas (+ bx 8) (+ y (floor field 2)) :down black)
               (let ((ty (+ y (max 0 (floor (- field 16) 2)))) (text (w-plain-text (w-control/text control))))
                 (when highlight? (fill-rectangle canvas (+ x 2) ty (- width 22) 16 navy))
                 (w-draw-label canvas (+ x 3) ty bx text nil (if highlight? white ink) (if highlight? navy white))
                 (when (and focus? (= (w-combo-type control) 2))
                   (fill-rectangle canvas (+ x 3 (* 8 (min (length text) (floor (- width 24) 8)))) ty 1 16 black)))
               (when (and (w-control/dropped control) (> height field))
                 (fill-rectangle canvas x (+ y field) width (- height field) white)
                 (w-draw-box canvas x (+ y field) width (- height field) black)
                 (w-draw-items canvas control (+ x 2) (+ y field 2) (- width 4) (w-combo-rows control) (w-control/top control)))))
            (:progress
             (fill-rectangle canvas x y width height gray)
             (w-draw-bevel canvas x y width height nil)
             (let* ((low (min (w-control/low control) (w-control/high control)))
                    (span (abs (- (w-control/high control) (w-control/low control))))
                    (done (if (plusp span) (floor (* (- width 4) (- (w-clamp control (w-control/position control)) low)) span) 0)))
               (when (plusp done) (fill-rectangle canvas (+ x 2) (+ y 2) done (- height 4) navy))))
            (:trackbar
             (fill-rectangle canvas x y width height gray)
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
            (t nil)))))))

(defun w-draw-controls (dialog)
  "Draw every control of DIALOG, a combo box's list that is down last."
  (dolist (control (w-dialog/controls dialog))
    (unless (w-control/dropped control) (w-draw-control dialog control)))
  (dolist (control (w-dialog/controls dialog))
    (when (w-control/dropped control) (w-draw-control dialog control))))

(defun w-draw-dialog (dialog)
  "Draw DIALOG's client background and every control."
  (let ((window (w-dialog/window dialog)))
    (when (w-window/visible window)
      (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
        (fill-rectangle (w-screen) x1 y1 (- x2 x1) (- y2 y1) (w-color 192 192 192)))
      (w-draw-controls dialog))))

(defun w-redraw-control (control)
  "Draw CONTROL again, its dialog being visible, and any combo box's list that is down over it."
  (let ((dialog (w-control/dialog control)))
    (when (w-window/visible (w-dialog/window dialog))
      (w-draw-control dialog control)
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
  "Send DIALOG a WM_COMMAND from the control CONTROL (NIL: none) with ID and the notification CODE."
  (w-send (w-dialog/window dialog) #x111 (logior (ldb (byte 16 0) id) (ash code 16))
          (if control (w-control/handle control) 0)))

(defun w-notify-scroll (dialog control message code position)
  "Send DIALOG the scroll MESSAGE (WM_HSCROLL or WM_VSCROLL) from CONTROL: CODE with POSITION (for
SB_THUMBPOSITION), then SB_ENDSCROLL."
  (let ((window (w-dialog/window dialog)) (handle (w-control/handle control)))
    (w-send window message (logior code (if (= code 4) (ash (ldb (byte 16 0) position) 16) 0)) handle)
    (w-send window message 8 handle)))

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
  (and (w-control/enabled control) (not (member (w-control/kind control) '(:static :group :other :progress :updown)))))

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
  (flet ((hit? (c)
           (and (w-control/enabled c) (not (member (w-control/kind c) '(:static :group :other :progress)))
                (multiple-value-bind (cx cy width height) (w-control-rect c)
                  (and (<= cx x) (< x (+ cx width)) (<= cy y) (< y (+ cy height)))))))
    (or (find-if (lambda (c) (and (w-control/dropped c) (hit? c))) (w-dialog/controls dialog))
        (find-if #'hit? (w-dialog/controls dialog)))))

;;; ---- edit fields

(defun w-edit-change (dialog control text)
  "Set the edit field (or editable combo box) CONTROL's TEXT, draw it and tell DIALOG: EN_CHANGE, CBN_EDITCHANGE."
  (setf (w-control/text control) text)
  (w-redraw-control control)
  (w-dialog-command dialog (w-control/id control) (if (eq (w-control/kind control) :combo) 5 #x300) control))

(defun w-edit-insert (dialog control string)
  "Append STRING to the field CONTROL as typing does: within its limit, unless it is read-only."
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
  "Backspace in the field CONTROL: its last character goes, or its last line break."
  (let* ((text (w-control/text control)) (n (length text)))
    (unless (or (zerop n) (w-control/read-only control))
      (w-edit-change dialog control
                     (subseq text 0 (if (and (> n 1) (string= (subseq text (- n 2)) (coerce '(#\Return #\Newline) 'string)))
                                        (- n 2)
                                        (1- n)))))))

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
         (w-updown-step dialog control (if (w-style? control #x40) (if first-half? -1 1) (if first-half? 1 -1))))))))

(defun w-mnemonic-press (dialog char)
  "CHAR is a mnemonic of DIALOG: its button is pressed, or the label's next control takes the focus; the control
whose mnemonic it is, or NIL."
  (let* ((controls (w-dialog/controls dialog))
         (control (find-if (lambda (c) (and (w-control/enabled c) (let ((m (w-mnemonic c))) (and m (char-equal m char)))))
                           controls)))
    (when control
      (w-close-drops dialog nil)
      (case (w-control/kind control)
        ((:static :group)
         (let ((next (find-if #'w-focusable? controls :start (1+ (position control controls)))))
           (when next (w-set-focus dialog next))))
        (t (w-set-focus dialog control)
           (w-control-click dialog control))))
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

(defun w-dialog-key (dialog vk)
  "The key VK goes down in DIALOG (WM_KEYDOWN)."
  (let* ((focus (w-dialog/focus dialog)) (kind (and focus (w-control/kind focus))))
    (case vk
      (13 (cond ((and (w-multiline? focus) (w-style? focus #x1000))       ; ES_WANTRETURN
                 (w-edit-insert dialog focus (coerce '(#\Return #\Newline) 'string)))
                ((and (eq kind :combo) (w-control/dropped focus) (not (w-simple-combo? focus)))
                 (w-combo-drop dialog focus nil))
                ((member kind '(:button :default-button)) (w-control-click dialog focus))
                (t (w-dialog-command dialog (w-default-id dialog) 0 nil))))
      (27 (if (and (eq kind :combo) (w-control/dropped focus) (not (w-simple-combo? focus)))
              (w-combo-drop dialog focus nil)
              (w-dialog-command dialog 2 0 nil)))                         ; IDCANCEL
      (9 (w-close-drops dialog nil)
         (let* ((stops (w-tab-stops dialog)) (k (position focus stops)))
           (when stops (w-set-focus dialog (nth (mod (if k (1+ k) 0) (length stops)) stops)))))
      (32 (when (member kind '(:button :default-button :checkbox :radio)) (w-control-click dialog focus)))
      (8 (when (or (eq kind :edit) (and (eq kind :combo) (= (w-combo-type focus) 2))) (w-edit-backspace dialog focus)))
      ((33 34 35 36 37 38 39 40) (when focus (w-arrow-key dialog focus vk))))))

(defun w-dialog-char (dialog code)
  "The character CODE typed in DIALOG (WM_CHAR): into a field, choosing an item, or a mnemonic."
  (let* ((focus (w-dialog/focus dialog)) (kind (and focus (w-control/kind focus))))
    (cond ((< code 32))                         ; Enter, Tab, Escape and Backspace come as keys
          ((or (eq kind :edit) (and (eq kind :combo) (= (w-combo-type focus) 2))) (w-edit-type dialog focus code))
          ((member kind '(:list :combo))
           (let ((k (w-find-item focus (w-control/selection focus) (string (code-char code)) nil)))
             (when (>= k 0) (w-select-item dialog focus k t))))
          (t (w-mnemonic-press dialog (code-char code))))))

(defun w-dialog-default (dialog message wparam lparam)
  "DefDlgProc's part of MESSAGE for DIALOG: mouse, keyboard and closing; its result."
  (case message
    (#x201 (let* ((x (w-s16 lparam)) (y (w-s16 (ash lparam -16))) (control (w-control-at dialog x y))) ; WM_LBUTTONDOWN
             (w-close-drops dialog control)
             (when control (w-control-press dialog control x y)))
           0)
    (#x202 (let ((pressed (shiftf (w-dialog/pressed dialog) nil)))     ; WM_LBUTTONUP
             (when pressed
               (w-redraw-control pressed)
               (when (eq pressed (w-control-at dialog (w-s16 lparam) (w-s16 (ash lparam -16))))
                 (w-control-click dialog pressed))))
           0)
    (#x100 (w-dialog-key dialog (ldb (byte 16 0) wparam)) 0)              ; WM_KEYDOWN
    (#x102 (w-dialog-char dialog (ldb (byte 16 0) wparam)) 0)             ; WM_CHAR
    (#x104 (let ((vk (ldb (byte 16 0) wparam)))                           ; WM_SYSKEYDOWN: Alt and a mnemonic
             (when (or (<= 48 vk 57) (<= 65 vk 90)) (w-mnemonic-press dialog (code-char vk))))
           0)
    (#x10 (w-dialog-command dialog 2 0 nil) 0)                            ; WM_CLOSE: IDCANCEL
    (#x112 (when (= (logand wparam #xFFF0) #xF060) (w-dialog-command dialog 2 0 nil)) 0) ; SC_CLOSE
    (t 0)))

(defun w-dialog-procedure (dialog)
  "The Lisp window procedure of DIALOG's window: the DLGPROC first, then the default."
  (lambda (window message wparam lparam)
    (declare (ignore window))
    (cond ((= message #xF)                                            ; WM_PAINT: the background, the DLGPROC, the controls
           (let ((window (w-dialog/window dialog)))
             (w-draw-dialog dialog)
             (setf (w-window/erase window) nil)
             (w-dialog-call dialog message wparam lparam)
             (when (w-window/visible window) (w-draw-controls dialog))
             (setf (w-window/invalid window) nil)
             0))
          ((w-dialog-call dialog message wparam lparam) 1)
          (t (w-dialog-default dialog message wparam lparam)))))

;;; ---- making and running a dialog

(defvar *w-dialog-class* nil "The window class of dialogs, #32770.")

(defun w-make-dialog (template procedure param owner modal?)
  "Make the dialog of TEMPLATE, W-PARSE-TEMPLATE's result, with the DLGPROC PROCEDURE, centered on the screen,
send it WM_INITDIALOG with PARAM and show it; return the W-DIALOG.  OWNER is the owner window's handle or 0: a
modal dialog disables it until it ends."
  (destructuring-bind (style x y cx cy title items) template
    (declare (ignore x y))
    (let* ((dialog (make-w-dialog procedure modal?))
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
                        (let ((control (make-w-control (w-new-handle :control) dialog id (w-control-kind class item-style)
                                                       item-style (* 2 ix) (* 2 iy) (* 2 icx) (* 2 icy) (or item-title ""))))
                          (when (logtest item-style #x8000000) (setf (w-control/enabled control) nil)) ; WS_DISABLED
                          (when (and (eq (w-control/kind control) :edit) (logtest item-style #x800))  ; ES_READONLY
                            (setf (w-control/read-only control) t))
                          (when (w-simple-combo? control) (setf (w-control/dropped control) t))
                          control)))
                    items))
      ;; an up-down control with UDS_AUTOBUDDY takes the control before it, and UDS_ALIGNRIGHT or UDS_ALIGNLEFT
      ;; puts it inside the buddy's edge, the buddy narrower by its width
      (loop for (before control) on (cons nil (w-dialog/controls dialog))
            when (and control before (eq (w-control/kind control) :updown) (w-style? control #x10))
              do (setf (w-control/buddy control) before)
                 (when (w-style? control #xC)
                   (let ((width (w-control/width control)))
                     (setf (w-control/width before) (max 0 (- (w-control/width before) width))
                           (w-control/height control) (w-control/height before)
                           (w-control/x control) (if (w-style? control 4)
                                                     (+ (w-control/x before) (w-control/width before))
                                                     (w-control/x before)))
                     (when (w-style? control 8) (incf (w-control/x before) width)))))
      (let ((owner-window (and modal? (/= owner 0) (lookup-w-window owner))))
        (when (and owner-window (w-window/enabled owner-window))
          (setf (w-window/enabled owner-window) nil (w-dialog/owner dialog) owner-window)))
      (call-with-mutex *w-windows-lock*
        (lambda ()
          (setf (gethash handle *w-dialogs*) dialog)
          (dolist (c (w-dialog/controls dialog)) (setf (gethash (w-control/handle c) *w-controls*) c))
          (push window *w-windows*)))
      ;; WM_INITDIALOG; the focus then goes to the first control that takes it, unless SetFocus placed it
      (let ((first (first (w-tab-stops dialog))))
        (w-dialog-call dialog #x110 (if first (w-control/handle first) 0) param)
        (unless (w-dialog/focus dialog) (setf (w-dialog/focus dialog) first)))
      (when (or modal? (logtest style #x10000000)) (w-show window t))
      dialog)))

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
                 (cond ((null m) (w-unlocked (lambda () (sleep 1/100))))
                       ((= (second m) #x12) (setf (w-dialog/ended dialog) t (w-dialog/result dialog) 0))
                       (t (destructuring-bind (hwnd message wparam lparam) m
                            (let ((window (lookup-w-window hwnd)))
                              (cond ((and (= message #x113) (/= lparam 0)) (%w-call-back lparam hwnd message wparam (w-tick)))
                                    ((null window))
                                    ((= hwnd handle) (w-send window message wparam lparam))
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
  "When the MSG at MSG is for the dialog HWND, handle it as the dialog would and say so."
  (let* ((b (w-read msg 32)) (target (u64 b 0)) (dialog (w-dialog-of hwnd)))
    (if (and dialog (= target hwnd))
        (progn (w-send (w-dialog/window dialog) (little-endian-u32 b 8) (u64 b 16) (u64 b 24)) 1)
        0)))

(define-win32 w-destroy-window ("user32.dll" :callback "DestroyWindow") (hwnd)
  "Destroy the window HWND: WM_DESTROY, then gone."
  (let ((window (lookup-w-window hwnd)) (dialog (w-dialog-of hwnd)))
    (cond ((null window) (w-fail 1400 0))
          (t (w-destroy window) (when dialog (w-forget-dialog dialog)) 1))))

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
    (#xB0 (let ((n (length (w-control/text control)))) (logior n (ash n 16))))   ; EM_GETSEL
    (#xB1 0)                                                                      ; EM_SETSEL
    (#xCF (setf (w-control/read-only control) (/= wparam 0)) (w-redraw-control control) 1) ; EM_SETREADONLY
    (#xB8 0)                                                                      ; EM_GETMODIFY
    (t nil)))

(defun w-control-message (control message wparam lparam wide?)
  "MESSAGE sent to CONTROL: its kind's own messages, then text, check state, a click, the edit limit and
enabling; its result."
  (let ((dialog (w-control/dialog control)) (kind (w-control/kind control)))
    (or (case kind
          (:list (w-list-message dialog control message wparam lparam wide?))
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

(define-win32 w-get-dlg-item ("user32.dll" "GetDlgItem") (hwnd id)
  "The handle of the dialog's control ID, or 0."
  (let ((control (w-dialog-item hwnd id))) (if control (w-control/handle control) (w-fail 1421 0))))

(define-win32 w-get-dlg-ctrl-id ("user32.dll" "GetDlgCtrlID") (hwnd)
  "A control's ID."
  (let ((control (w-control-of hwnd))) (if control (ldb (byte 32 0) (w-control/id control)) 0)))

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
  (let ((control (w-dialog-item hwnd id))) (if control (w-control-message control message wparam lparam wide?) 0)))

(define-win32-both w-send-message-any ("user32.dll" (:callback "SendMessageA") (:callback "SendMessageW"))
    (hwnd (message :uint) wparam lparam)
  "Send MESSAGE to a control, a dialog or another window; its result."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (w-control-message control message wparam lparam wide?))
          ((and window (member message '(#xC #xD #xE)))
           (case message
             (#xC (setf (w-window/title window) (or (if wide? (w-wstring lparam) (w-string lparam)) "")) (w-recompose) 1)
             (#xD (w-control-text-out (w-window/title window) lparam wparam wide?))
             (t (length (w-window/title window)))))
          (window (w-send window message wparam lparam))
          (t 0))))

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

(define-win32 w-set-focus-call ("user32.dll" "SetFocus") (hwnd)
  "Give a dialog's control the focus; the control that had it."
  (let ((control (w-control-of hwnd)))
    (if control
        (let ((old (w-set-focus (w-control/dialog control) control))) (if old (w-control/handle old) 0))
        0)))

(define-win32 w-get-parent ("user32.dll" "GetParent") (hwnd)
  "A control's dialog, else 0."
  (let ((control (w-control-of hwnd)))
    (if control (w-window/handle (w-dialog/window (w-control/dialog control))) 0)))

(define-win32 w-map-dialog-rect ("user32.dll" "MapDialogRect") (hwnd rect)
  "Turn the RECT at RECT from dialog units into pixels: two each way."
  (declare (ignore hwnd))
  (w-put-rect rect (mapcar (lambda (v) (* 2 v)) (w-get-rect rect)))
  1)

;;; ---- driving dialogs from Lisp

(defun w-control-value (control)
  "What WIN32-CONTROLS shows of CONTROL's state: a list or combo box's selection, a progress bar's, trackbar's or
up-down control's position, else the check state."
  (case (w-control/kind control)
    ((:list :combo) (w-control/selection control))
    ((:progress :trackbar) (w-control/position control))
    (:updown (w-updown-position control))
    (t (w-control/check control))))

(defun win32-controls (&optional handle)
  "The controls of the dialog HANDLE (by default the topmost visible one): (handle id kind text (x y width height)
value enabled) each, the rectangle on the screen as the control shows now, the value its check state, its
selection (a list or combo box) or its position (a progress bar, trackbar or up-down control)."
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
                (w-dialog/controls dialog))))))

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
