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

;;;; The rest is in the files loaded after this one: drawing controls (win32-dialog-drawing.lisp), edit fields,
;;;; list and combo boxes and ranges (win32-dialog-controls.lisp), the mouse and the keyboard, the dialog manager
;;;; among them (win32-dialog-input.lisp), the dialog item functions (win32-dialog-items.lisp) and controls as
;;;; windows (win32-control-windows.lisp, D156).  This file has the state, templates, geometry, text, the dialog's
;;;; procedure, making and running a dialog, MessageBox, and the functions that drive dialogs from Lisp.

(in-package "DJOS-SYSTEM")

;;; Styles of the dialog controls
(defconstant +w-es-multiline+ 4 "ES_MULTILINE.")
(defconstant +w-es-uppercase+ 8 "ES_UPPERCASE.")
(defconstant +w-es-lowercase+ #x10 "ES_LOWERCASE.")
(defconstant +w-es-password+ #x20 "ES_PASSWORD.")
(defconstant +w-es-readonly+ #x800 "ES_READONLY.")
(defconstant +w-es-wantreturn+ #x1000 "ES_WANTRETURN.")
(defconstant +w-es-number+ #x2000 "ES_NUMBER.")
(defconstant +w-ss-noprefix+ #x80 "SS_NOPREFIX.")
(defconstant +w-lbs-notify+ 1 "LBS_NOTIFY.")
(defconstant +w-lbs-sort+ 2 "LBS_SORT.")
(defconstant +w-cbs-sort+ #x100 "CBS_SORT.")
(defconstant +w-tbs-vert+ 2 "TBS_VERT.")
(defconstant +w-uds-setbuddyint+ 2 "UDS_SETBUDDYINT.")
(defconstant +w-uds-alignright+ 4 "UDS_ALIGNRIGHT.")
(defconstant +w-uds-alignleft+ 8 "UDS_ALIGNLEFT.")
(defconstant +w-uds-autobuddy+ #x10 "UDS_AUTOBUDDY.")
(defconstant +w-uds-arrowkeys+ #x20 "UDS_ARROWKEYS.")
(defconstant +w-uds-horz+ #x40 "UDS_HORZ.")

;;; ---- state

(defstruct (w-control (:conc-name w-control/) (:predicate w-control?)
                      (:constructor make-w-control (handle dialog id kind style x y width height text &optional (name text)))
                      (:copier nil))
  "A control of a dialog: its handle and ID, KIND (:BUTTON :DEFAULT-BUTTON :CHECKBOX :RADIO :GROUP :STATIC
:EDIT :LIST :COMBO :PROGRESS :TRACKBAR :UPDOWN :OTHER), window style, rectangle in the dialog's client pixels
(an up-down control moves beside its buddy), text, check state and limit; a list or combo box's ITEMS, (text .
data) each, SELECTION (-1: none), first row in sight TOP and, for a combo box, whether it is DROPPED down; the
range LOW to HIGH, POSITION and STEP of a progress bar, trackbar or up-down control; an up-down's BUDDY.  A control
is a window (D156): VISIBLE or not, and its PROCEDURE is its class's (NIL) or a subclass's in ring 3.  An edit's NAME
is what other programs' GetWindowText and SetWindowText see, apart from its text, as on Windows."
  (handle nil :read-only t) dialog (id nil) (kind nil :read-only t) ; DIALOG: SetParent may move it (D158)
  (style nil :read-only t) x y width height
  (text "") (name "")
  (check 0)
  (enabled t)
  (read-only nil)
  (limit 30000)
  (items (make-array 0 :adjustable t :fill-pointer t) :read-only t)
  (selection -1)
  (top 0)
  (dropped nil)
  (popup nil)                           ; a combo box's list that is down: its canvas, at its place on the screen (D194)
  (low 0) (high 100) (position 0) (step 10)
  (buddy nil)
  (visible t)
  (procedure nil)                       ; a subclass's ring-3 address (SetWindowLongPtr), NIL: the class's own (D156)
  (longs '())                           ; SetWindowLongPtr's other values, (index . value) each
  (colors nil)                          ; its window's WM_CTLCOLOR* answer (D158): (ink . paper) pixels, or NIL
  (parent nil)                          ; the control it is a child of (D159), or NIL: its window
  (wide t)                              ; made by CreateWindowExW (or a template): its notifications' text is UTF-16
  (extra nil)                           ; a common control's own state (win32-common.lisp, D159)
  (procedure-wide t))                   ; whether its procedure, its class's or a subclass's, takes wide text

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
  (wide t)                              ; whether its DLGPROC takes wide text: made by a W function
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
(defun w-handle-gui (handle)
  "The GUI state of the thread that made the window or control HANDLE, or NIL for no such one."
  (let* ((control (w-control-of handle)) (window (if control (w-dialog/window (w-control/dialog control)) (lookup-w-window handle))))
    (and window (w-window/gui window))))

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
  (and (eq (w-control/kind control) :edit) (w-style? control +w-es-multiline+)))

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
field, and its list too when that is always shown."
  (values (w-control/x control) (w-control/y control) (w-control/width control)
          (if (eq (w-control/kind control) :combo)
              (if (w-simple-combo? control)
                  (+ +w-combo-field+ 4 (* 16 (w-combo-rows control)))
                  (min (w-control/height control) +w-combo-field+))
              (w-control/height control))))

(defun w-track-span (control)
  "Where a trackbar's thumb travels, along its axis from the control's edge: the start and the length."
  (values 8 (max 1 (- (if (w-style? control +w-tbs-vert+) (w-control/height control) (w-control/width control)) 16))))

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

(defun w-mnemonic (control)
  "The mnemonic character of CONTROL's label, or NIL: buttons, check boxes, radio buttons, group boxes and static
text without SS_NOPREFIX have one."
  (when (or (member (w-control/kind control) '(:button :default-button :checkbox :radio :group))
            (and (eq (w-control/kind control) :static) (not (w-style? control +w-ss-noprefix+))))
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
  (mapcan (lambda (paragraph)
            (let next ((rest paragraph) (lines '()))
              (if (<= (length rest) columns)
                  (nreverse (cons rest lines))
                  (let ((cut (max 1 (or (position #\Space rest :end (1+ columns) :from-end t) columns))))
                    (next (string-left-trim " " (subseq rest cut)) (cons (subseq rest 0 cut) lines))))))
          (split-sequence-of #\Newline (remove #\Return text))))

(defun w-edit-columns (control)
  "The characters a line of the edit field CONTROL holds."
  (max 1 (floor (- (w-control/width control) 6) 8)))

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
    (or (remove-if-not (lambda (c) (w-style? c +w-ws-tabstop+)) focusable) focusable)))

(defun w-radio-group (dialog control)
  "The radio buttons of CONTROL's group in DIALOG: from the last control with WS_GROUP before it to the next."
  (let* ((controls (w-dialog/controls dialog))
         (k (position control controls))
         (start (or (position-if (lambda (c) (w-style? c +w-ws-group+)) controls :end (1+ k) :from-end t) 0))
         (end (or (position-if (lambda (c) (w-style? c +w-ws-group+)) controls :start (1+ k)) (length controls))))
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
    (or (destructuring-bind (x1 y1 x2 y2) (w-client-rect (w-dialog/window dialog))
          (declare (ignore x2 y2))
          (let ((c (w-popup-at (+ x1 x) (+ y1 y))))
            (and c (eq (w-control/dialog c) dialog) (w-control/enabled c) c)))
        (among (remove-if (lambda (c) (w-control/parent c)) (w-dialog/controls dialog))))))

;;; ---- making and running a dialog

(defvar *w-dialog-class* nil "The window class of dialogs, #32770.")

(defun w-make-dialog (template procedure param owner modal? &optional (wide? t))
  "Make the dialog of TEMPLATE, W-PARSE-TEMPLATE's result, with the DLGPROC PROCEDURE, centered on the screen,
send it WM_INITDIALOG with PARAM and show it; return the W-DIALOG.  OWNER is the owner window's handle or 0: a
modal dialog disables it until it ends.  An item of a class the program registered is a child window of that
class (D158), made before WM_INITDIALOG as the controls are.  Without WIDE? an A function makes it: its DLGPROC and its
controls' procedures take and their notifications have narrow text."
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
      (let ((over (lookup-w-window owner))) (when over (setf (w-window/owner window) (w-top-level over))))
      (setf (w-dialog/window dialog) window
            (w-dialog/wide dialog) wide? (w-window/wide window) wide?)
      (setf (w-dialog/controls dialog)
            (mapcar (lambda (item)
                      (destructuring-bind (item-style ix iy icx icy id class item-title) item
                        (w-setup-control (make-w-control (w-new-handle :control) dialog id (w-control-kind class item-style)
                                                         item-style (* 2 ix) (* 2 iy) (* 2 icx) (* 2 icy) (or item-title "")))))
                    items))
      (let ((controls (w-dialog/controls dialog)))
        (mapc (lambda (before control) (when (and before control) (w-attach-buddy control before)))
              controls (rest controls)))
      (dolist (c (w-dialog/controls dialog)) (setf (w-control/wide c) wide? (w-control/procedure-wide c) wide?))
      (let ((owner-window (and modal? (/= owner 0) (lookup-w-window owner))))
        (when (and owner-window (w-window/enabled owner-window))
          (setf (w-window/enabled owner-window) nil (w-dialog/owner dialog) owner-window)
          (w-refresh-frame owner-window)))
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
      (dolist (c (w-dialog/controls dialog)) (w-edit-made dialog c))
      ;; WM_INITDIALOG; the focus then goes to the first control that takes it, unless SetFocus placed it
      (let ((first (first (w-tab-stops dialog))))
        (w-dialog-call dialog #x110 (if first (w-control/handle first) 0) param)
        (unless (w-dialog/focus dialog) (setf (w-dialog/focus dialog) first)))
      (when (or modal? (logtest style +w-ws-visible+)) (w-show window t))
      dialog)))

(defun w-template-window-class (item)
  "The registered window class of the dialog template ITEM when its class is one the program registered (not a
control DJOS draws), else NIL."
  (let ((class (seventh item)))
    (and (stringp class) (eq (w-control-kind class (first item)) :other)
         (find class (w-gui/classes (main-w-gui)) :key #'w-class/name :test #'string-equal))))

(defun w-setup-control (control)
  "Set up the new CONTROL from its style: WS_VISIBLE, WS_DISABLED, ES_READONLY, a simple combo box's list; CONTROL."
  (let ((style (w-control/style control)))
    (setf (w-control/visible control) (logtest style +w-ws-visible+)
          (w-control/enabled control) (not (logtest style +w-ws-disabled+)))
    (when (and (eq (w-control/kind control) :edit) (logtest style +w-es-readonly+)) (setf (w-control/read-only control) t))
    (when (w-simple-combo? control) (setf (w-control/dropped control) t))
    control))

(defun w-attach-buddy (control before)
  "An up-down CONTROL with UDS_AUTOBUDDY takes BEFORE, the control before it, as its buddy, and UDS_ALIGNRIGHT or
UDS_ALIGNLEFT puts it inside the buddy's edge, the buddy narrower by its width."
  (when (and (eq (w-control/kind control) :updown) (w-style? control +w-uds-autobuddy+))
    (setf (w-control/buddy control) before)
    (when (w-style? control (logior +w-uds-alignright+ +w-uds-alignleft+))
      (let ((width (w-control/width control)))
        (setf (w-control/width before) (max 0 (- (w-control/width before) width))
              (w-control/height control) (w-control/height before)
              (w-control/x control) (if (w-style? control +w-uds-alignright+)
                                        (+ (w-control/x before) (w-control/width before))
                                        (w-control/x before)))
        (when (w-style? control +w-uds-alignleft+) (incf (w-control/x before) width))))))

(defun w-forget-dialog (dialog)
  "DIALOG's window is gone: forget it and its controls."
  (mapc #'w-close-list (w-dialog/controls dialog))
  (call-with-mutex *w-windows-lock*
    (lambda ()
      (remhash (w-window/handle (w-dialog/window dialog)) *w-dialogs*)
      (dolist (c (w-dialog/controls dialog)) (remhash (w-control/handle c) *w-controls*)))))

(defun w-input-message? (message)
  "Whether MESSAGE is a keyboard or mouse message."
  (or (<= #x100 message #x109) (<= #x200 message #x20E)))

(defun w-run-modal (dialog)
  "On the program's Lisp thread: DIALOG's message loop, until EndDialog, its window's or the program's end; its result.  The
program's other windows get their paints and timers, not their input."
  (let ((gui (current-w-gui)) (process *w-process*) (handle (w-window/handle (w-dialog/window dialog))))
    (let next ()
      (cond ((w-dialog/ended dialog) (w-dialog/result dialog))
            ((or (process/exit-code process) (process/signal process)
                 (and (/= *w-block* 0) (/= (%mem-ref32 (+ *w-block* #.(djos-constants:thread-offset :kill))) 0)))
             0)
            ((null (lookup-w-window handle)) 0)                              ; destroyed, as with its owner (D195)
            (t (let ((m (progn (w-serve-requests gui) (w-next-message gui))))
                 (cond ((null m) (unless (w-serve-requests gui) (w-unlocked (lambda () (sleep 1/100)))))
                       ;; WM_QUIT ends the dialog and is posted again for the loop outside, as Windows' modal loops do
                       ((= (second m) #x12) (w-post-quit gui (third m))
                        (setf (w-dialog/ended dialog) t (w-dialog/result dialog) 0))
                       (t (destructuring-bind (hwnd message wparam lparam) m
                            (let* ((window (lookup-w-window hwnd)) (control (w-control-of hwnd))
                                   (target (or control window))
                                   (mine? (and target (w-descendant? (w-target-window target) (w-dialog/window dialog)))))
                              (cond ((and (= message +w-wm-timer+) (/= lparam 0)) (%w-call-back lparam hwnd message wparam (w-get-tick-count)))
                                    ;; the dialog, its controls, its child windows and theirs (D158)
                                    ((and mine? (or control (w-input-message? message)))
                                     (w-deliver dialog target message wparam lparam))
                                    ((and control (not (w-input-message? message)))
                                     (w-send-control control message wparam lparam))
                                    ((null window))
                                    ((w-input-message? message))     ; the owner is disabled
                                    ((= message #xF)
                                     (w-paint window))
                                    (t (w-send window message wparam lparam))))))))
               (next))))))

(defun w-end-of-dialog (dialog)
  "Take DIALOG's window down: its owner enabled again, WM_DESTROY to it, then gone."
  (let ((window (w-dialog/window dialog)) (owner (w-dialog/owner dialog)))
    (when owner
      (setf (w-window/enabled owner) t)
      (w-refresh-frame owner))
    (w-destroy window)
    (w-forget-dialog dialog)))

(defun w-dialog-box (template procedure param owner &optional (wide? t))
  "Run the modal dialog of TEMPLATE, made by a W function or without WIDE? an A one; its EndDialog result."
  (let ((dialog (w-make-dialog template procedure param owner t wide?)))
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
                        (and module (let ((found (w-resource module 5 (string-upcase (w-utf-8-string name)))))
                                      (and found (w-parse-template (w-image-fetch (w-module/image module) found)))))))))
    (if template (w-dialog-box template procedure param owner wide?) (w-fail 1813 -1))))

(define-win32-both w-dialog-box-indirect ("user32.dll" (:callback "DialogBoxIndirectParamA") (:callback "DialogBoxIndirectParamW"))
    (instance template owner procedure param)
  "Run the dialog of the template at TEMPLATE in memory until EndDialog; its result."
  (declare (ignore instance))
  (w-dialog-box (w-parse-template (w-memory-fetch template)) procedure param owner wide?))

(define-win32-both w-create-dialog ("user32.dll" (:callback "CreateDialogParamA") (:callback "CreateDialogParamW"))
    (instance name owner procedure param)
  "Make the modeless dialog of the template NAME among INSTANCE's resources; its window, 0 without one."
  (let ((template (if (or wide? (< name #x10000))
                      (w-resource-template instance name)
                      (let ((module (w-instance-module instance)))
                        (and module (let ((found (w-resource module 5 (string-upcase (w-utf-8-string name)))))
                                      (and found (w-parse-template (w-image-fetch (w-module/image module) found)))))))))
    (if template
        (w-window/handle (w-dialog/window (w-make-dialog template procedure param owner nil wide?)))
        (w-fail 1813 0))))

(define-win32-both w-create-dialog-indirect ("user32.dll" (:callback "CreateDialogIndirectParamA") (:callback "CreateDialogIndirectParamW"))
    (instance template owner procedure param)
  "Make the modeless dialog of the template at TEMPLATE in memory; its window."
  (declare (ignore instance))
  (w-window/handle (w-dialog/window (w-make-dialog (w-parse-template (w-memory-fetch template)) procedure param owner nil wide?))))

(define-win32 w-end-dialog ("user32.dll" :callback "EndDialog") (hwnd result)
  "End the dialog HWND with RESULT: a modal one's loop returns it, a modeless one is hidden.  The focus goes from its control
to it first, as on Windows."
  (let ((dialog (w-dialog-of hwnd)))
    (cond ((null dialog) (w-fail 1400 0))
          (t (setf (w-dialog/ended dialog) t (w-dialog/result dialog) result)
             (let ((control (w-control-of (w-focus-handle (current-w-gui)))))
               (when (and control (eq (w-control/dialog control) dialog) (w-shown? (w-dialog/window dialog)))
                 (w-give-focus (w-dialog/window dialog))))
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
clipboard's owner renders what it left for delayed rendering first (WM_RENDERALLFORMATS, D164).  Only the thread that
made it may: 0 with error 5 for another's."
  (let ((window (lookup-w-window hwnd)) (dialog (w-dialog-of hwnd)) (control (w-control-of hwnd)))
    (cond ((and (or window control) (not (eq (w-handle-gui hwnd) (current-w-gui)))) (w-fail 5 0))
          (control (w-destroy-control control) 1)
          ((null window) (w-fail 1400 0))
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
         (columns (max 8 (fold-left #'max 0 (mapcar #'length lines))))
         (buttons (* (length ids) 40))
         (cx (max (+ 12 (* 4 columns)) (+ 12 buttons) (+ 24 (* 4 (length caption)))))
         (cy (+ 6 (* 8 (length lines)) 6 12 6))
         (row (+ 6 (* 8 (length lines)) 6)))
    (list #x10C80880 0 0 cx cy caption
          (cons (list #x50000080 6 6 (- cx 12) (* 8 (length lines)) #xFFFF #x82 text) ; SS_NOPREFIX
                (map-from 0 1 ids
                  (lambda (k id)
                    (list (logior #x50010000 (if (= id default) 1 0) (if (zerop k) #x20000 0))
                          (+ (- cx 6 buttons) (* 40 k) 2) row 36 12 id #x80 (cdr (assoc id +w-button-names+)))))))))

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
                    (when (= message +w-wm-initdialog+)                       ; WM_INITDIALOG: the focus on the default button
                      (w-set-focus dialog (find :default-button (w-dialog/controls dialog) :key #'w-control/kind)))
                    (when (= message +w-wm-command+)                       ; WM_COMMAND: a button, or Escape's IDCANCEL
                      (let ((id (ldb (byte 16 0) wparam)))
                        (cond ((member id ids) (setf (w-dialog/ended dialog) t (w-dialog/result dialog) id))
                              ((and (= id 2) escape) (setf (w-dialog/ended dialog) t (w-dialog/result dialog) escape)))))
                    (= message +w-wm-command+))
                  0 owner))))

(define-win32-both w-message-box-call ("user32.dll" (:callback "MessageBoxA") (:callback "MessageBoxW"))
    (owner (text :text) (caption :text) (type :uint))
  "Show a message box; the ID of the button that ended it."
  (w-show-message-box owner text caption type))

(define-win32-both w-message-box-ex ("user32.dll" (:callback "MessageBoxExA") (:callback "MessageBoxExW"))
    (owner (text :text) (caption :text) (type :uint) nil)
  "MessageBox, whatever the language."
  (w-show-message-box owner text caption type))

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
                      ;; the list, once the program has it down, may be above the field
                      (let next ((tries 500))
                        (unless (or (zerop tries) (w-control/popup control))
                          (sleep 1/100)
                          (next (1- tries))))
                      (let ((list (w-control/popup control)))
                        (win32-click (+ x 8) (+ (if list (canvas/y list) (+ y +w-combo-field+)) 2 (* 16 row) 8)))
                      (first entry)))))))))

(defun win32-window-enabled (handle)
  "Whether the window HANDLE takes input: NIL while a modal dialog it owns is up, or EnableWindow disabled it."
  (let ((window (lookup-w-window handle))) (and window (w-window/enabled window))))

(defun win32-type (text &key (process nil))
  "Type TEXT into the topmost window of PROCESS (by default the topmost window): a WM_CHAR for each character."
  (let ((window (if process
                    (w-process-window process)
                    (find-if #'w-window/visible *w-windows*))))
    (when window
      (map nil (lambda (c) (w-post-input (w-window/gui window) (list :char (char-code c)))) text)
      (w-window/handle window))))

(import '(win32-controls win32-click-control win32-choose win32-type win32-window-enabled) "COMMON-LISP-USER")

(defun w-forget-dialogs ()
  "When an image starts: the windows of the boot that saved it are gone (*W-WINDOWS*), and their dialogs with them."
  (clrhash *w-dialogs*)
  (clrhash *w-controls*))

(push 'w-forget-dialogs *init-hooks*)
