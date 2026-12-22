;;; -*- mode: lisp; -*-
;;;; comctl32's list views, tree views, tab controls and tooltips for Win32 programs (D159).  They are W-CONTROLs
;;;; (win32-dialogs.lisp) of the kinds :LISTVIEW :TREEVIEW :TAB and :TOOLTIP, whose own state is the control's
;;;; EXTRA; win32-dialogs.lisp draws them (W-PAINT-COMMON), sends them mouse presses, double clicks and keys
;;;; (W-COMMON-PRESS, W-COMMON-DOUBLE, W-COMMON-KEY) and their messages (W-COMMON-MESSAGE).  They tell their parent
;;;; by WM_NOTIFY, an NMHDR and what follows it in a block of the program's heap (W-CONTROL-NOTIFY); a dialog's answer is
;;;; its DWLP_MSGRESULT.  A list view shows report view (columns, a header that tells of clicks, full-row
;;;; selection, grid lines) and, in its other views, one column of items; a tree view items under items, expanded
;;;; and collapsed by their buttons, double clicks and keys; a tab control a row of tabs over its page, often the
;;;; parent of the page's controls (controls inside controls, D159).  A tooltip is a popup of its owner window:
;;;; tools are rectangles or controls and windows (TTF_IDISHWND), their text given or asked for
;;;; (TTN_GETDISPINFO); mouse moves in the owner and its child windows reach it as messages posted to it
;;;; (W-TOOLTIPS-SEE), and it draws its tip over the screen until the mouse leaves the tool or is pressed.
;;;; Item images, label editing, virtual lists, owner drawing and custom drawing are not here.

(in-package "DJOS-SYSTEM")

;;; ---- common to all four

(defun w-common? (control)
  "Whether CONTROL is a list view, tree view, tab control or tooltip."
  (member (w-control/kind control) '(:listview :treeview :tab :tooltip)))

(defstruct (w-listview (:conc-name w-listview/) (:constructor make-w-listview ()) (:copier nil))
  "A list view's columns, (text width format) each, its items (W-LVITEMs), the first item in sight, the extended
style and the colors the program set (kept, not drawn)."
  (columns (make-array 0 :adjustable t :fill-pointer t) :read-only t)
  (items (make-array 0 :adjustable t :fill-pointer t) :read-only t)
  (top 0)
  (extended 0))

(defstruct (w-lvitem (:conc-name w-lvitem/) (:constructor make-w-lvitem (text param state)) (:copier nil))
  "A list view item: its texts, the item's first and its subitems' after it, its LVIS_ state bits and lParam."
  text
  (subitems '())                        ; (subitem . text) each
  param
  state)

(defstruct (w-tree (:conc-name w-tree/) (:constructor make-w-tree ()) (:copier nil))
  "A tree view's top items (W-TVITEMs), its items by handle, the selected item, the first row in sight and the
next handle."
  (roots '())
  (items (make-hash-table) :read-only t)
  (selection nil)
  (top 0)
  (next #x10010))

(defstruct (w-tvitem (:conc-name w-tvitem/) (:constructor make-w-tvitem (handle parent text param state children-flag))
                     (:copier nil))
  "A tree view item: its handle, parent item (or NIL), text, lParam, TVIS_ state bits (TVIS_EXPANDED #x20), the
cChildren it was given (1: a button even without children) and its children."
  (handle nil :read-only t)
  parent text param state children-flag
  (children '()))

(defstruct (w-tabs (:conc-name w-tabs/) (:constructor make-w-tabs ()) (:copier nil))
  "A tab control's tabs, (text . param) each, the selected one (-1: none) and a fixed tab width (NIL: by text)."
  (items (make-array 0 :adjustable t :fill-pointer t) :read-only t)
  (selection -1)
  (width nil))

(defstruct (w-tool (:conc-name w-tool/) (:constructor make-w-tool (window id flags rect text param)) (:copier nil))
  "A tooltip's tool: the window or control handle it belongs to, its ID (a handle with TTF_IDISHWND), its TTF_
flags, its rectangle in WINDOW's client coordinates, its text (:CALLBACK: asked for by TTN_GETDISPINFO) and
lParam."
  (window nil :read-only t) (id nil :read-only t) flags rect text param)

(defstruct (w-tips (:conc-name w-tips/) (:constructor make-w-tips ()) (:copier nil))
  "A tooltip control's tools, whether it is active, the tool whose tip shows (or NIL) with the tip's text and its
rectangle on the screen, and where a tracking tip goes."
  (tools '())
  (active t)
  (shown nil) (text "") (rect nil)
  (track (cons 0 0)))

(defun w-common-setup (control)
  "Give the new CONTROL its common control's state, if it is one."
  (setf (w-control/extra control)
        (case (w-control/kind control)
          (:listview (make-w-listview)) (:treeview (make-w-tree)) (:tab (make-w-tabs)) (:tooltip (make-w-tips))
          (t nil))))

(defun w-common-gone (control)
  "CONTROL is being destroyed: a tooltip's tip goes."
  (when (eq (w-control/kind control) :tooltip) (w-tip-hide control nil)))

(defun w-signed (value)
  "VALUE, 64 bits, as a signed integer."
  (let ((v (ldb (byte 64 0) value))) (if (logbitp 63 v) (- v (ash 1 64)) v)))

(defun w-text-at (address wide?)
  "The NUL-terminated text at ADDRESS, UTF-16 when WIDE?; \"\" for 0 or LPSTR_TEXTCALLBACK."
  (if (or (= address 0) (= (ldb (byte 64 0) address) #xFFFFFFFFFFFFFFFF))
      ""
      (or (if wide? (w-wstring address) (w-string address)) "")))

(defun w-notify-send (target id block)
  "Send WM_NOTIFY with ID and the NMHDR at BLOCK to TARGET, a control (its procedure) or a window; the answer, a
dialog's DWLP_MSGRESULT."
  (if (w-control? target)
      (w-send-control target #x4E id block)
      (let ((dialog (w-dialog-of (w-window/handle target))))
        (if (and dialog (w-dialog/real? dialog))
            (progn (w-set-long (w-window/handle target) 0 0)
                   (w-send target #x4E id block)
                   (w-long (w-window/handle target) 0))
            (w-send target #x4E id block)))))

(defun w-notify-target (control)
  "Where CONTROL's notifications go: the control it is inside, else its window."
  (or (w-control/parent control) (w-dialog/window (w-control/dialog control))))

(defun w-control-notify (control code size &optional writer (target (w-notify-target control)) (id (w-control/id control)) reader)
  "Send TARGET (CONTROL's parent) WM_NOTIFY with CODE from CONTROL: an NMHDR, then what WRITER, a function of the
block's address, writes after it in a zeroed block of SIZE bytes of the program's heap; READER, a function of the
address too, reads what the answer left there before the block goes.  The answer, signed."
  (let ((block (w-allocate (max size 32) t)))
    (if (= block 0)
        0
        (unwind-protect
             (progn
               (w-put-u64 block (w-control/handle control))
               (w-put-u64 (+ block 8) id)
               (w-put-u32 (+ block 16) (ldb (byte 32 0) code))
               (when writer (funcall writer block))
               (let ((answer (w-signed (w-notify-send target id block))))
                 (when reader (funcall reader block))
                 answer))
          (w-free block)))))

(defun w-vector-insert (vector k item)
  "Put ITEM into the adjustable VECTOR at K, those from K on moving up."
  (vector-push-extend item vector)
  (replace vector vector :start1 (1+ k) :start2 k :end2 (1- (length vector)))
  (setf (aref vector k) item))

(defun w-vector-delete (vector k)
  "Take the item at K out of the adjustable VECTOR."
  (replace vector vector :start1 k :start2 (1+ k))
  (decf (fill-pointer vector)))

(defun w-selection-colors (control focus?)
  "The ink and paper of CONTROL's selected items: white on navy while it has the focus, black on light gray with
LVS_SHOWSELALWAYS or TVS_SHOWSELALWAYS, else NIL (not shown)."
  (cond (focus? (cons (w-color 255 255 255) (w-color 0 0 128)))
        ((w-style? control (if (eq (w-control/kind control) :listview) 8 #x20))
         (cons (w-color 0 0 0) (w-color 192 192 192)))
        (t nil)))

(defun w-paint-common (dialog control canvas x y width height ink face field focus?)
  "Draw the list view, tree view or tab control CONTROL of DIALOG at X, Y of CANVAS, WIDTH by HEIGHT, in INK on
FIELD (FACE behind a tab control's tabs), FOCUS? when it has the focus."
  (declare (ignore dialog))
  (case (w-control/kind control)
    (:listview (w-paint-listview control canvas x y width height ink field focus?))
    (:treeview (w-paint-tree control canvas x y width height ink field focus?))
    (:tab (w-paint-tabs control canvas x y width height ink face focus?))
    (t nil)))

(defun w-common-message (control message wparam lparam wide?)
  "MESSAGE sent to the common control CONTROL: its result, or NIL for the messages every control serves."
  (declare (ignore wide?))
  (case (w-control/kind control)
    (:listview (w-listview-message control message wparam lparam))
    (:treeview (w-tree-message control message wparam lparam))
    (:tab (w-tabs-message control message wparam lparam))
    (:tooltip (w-tips-message control message wparam lparam))
    (t nil)))

(defun w-common-press (dialog control px py)
  "The left button goes down on the common control CONTROL of DIALOG at PX, PY in its own pixels."
  (declare (ignore dialog))
  (case (w-control/kind control)
    (:listview (w-listview-press control px py))
    (:treeview (w-tree-press control px py))
    (:tab (w-tabs-press control px py))))

(defun w-common-double (dialog control x y)
  "A double click on the common control CONTROL of DIALOG at X, Y in its host's client pixels."
  (declare (ignore dialog))
  (let ((px (- x (w-control/x control))) (py (- y (w-control/y control))))
    (case (w-control/kind control)
      (:listview (w-listview-double control px py))
      (:treeview (w-tree-double control px py)))))

(defun w-common-key (dialog control vk)
  "The key VK goes down in the common control CONTROL of DIALOG."
  (declare (ignore dialog))
  (case (w-control/kind control)
    (:listview (w-listview-key control vk))
    (:treeview (w-tree-key control vk))
    (:tab (w-tabs-key control vk))))

(defun w-common-value (control)
  "What WIN32-CONTROLS shows of the common control CONTROL: a list view's first selected item (-1: none), the text
of a tree view's selected item (NIL: none), a tab control's selected tab, a tooltip's tip (NIL: none showing)."
  (let ((extra (w-control/extra control)))
    (case (w-control/kind control)
      (:listview (w-listview-next control -1 2))
      (:treeview (let ((item (w-tree/selection extra))) (and item (w-tvitem/text item))))
      (:tab (w-tabs/selection extra))
      (:tooltip (and (w-tips/shown extra) (w-tips/text extra))))))

;;; ---- list views (SysListView32)

(defconstant +w-row+ 16 "The height in pixels of a row of a list view or tree view.")

(defun w-listview-of (control)
  "CONTROL's W-LISTVIEW."
  (w-control/extra control))

(defun w-listview-report? (control)
  "Whether CONTROL shows report view (LVS_REPORT)."
  (= (logand (w-control/style control) 3) 1))

(defun w-listview-header? (control)
  "Whether CONTROL shows a header: report view without LVS_NOCOLUMNHEADER."
  (and (w-listview-report? control) (not (w-style? control #x4000))))

(defun w-listview-rows-top (control)
  "Where CONTROL's first row starts, in its own pixels."
  (if (w-listview-header? control) 22 2))

(defun w-listview-rows (control)
  "The rows CONTROL shows."
  (max 1 (floor (- (w-control/height control) (w-listview-rows-top control) 2) +w-row+)))

(defun w-listview-count (control)
  "The number of CONTROL's items."
  (length (w-listview/items (w-listview-of control))))

(defun w-listview-item (control k)
  "CONTROL's item K, or NIL."
  (let ((items (w-listview/items (w-listview-of control))))
    (and (integerp k) (< -1 k (length items)) (aref items k))))

(defun w-lvitem-text (item subitem)
  "ITEM's text in the column SUBITEM."
  (if (zerop subitem) (w-lvitem/text item) (or (cdr (assoc subitem (w-lvitem/subitems item))) "")))

(defun w-lvitem-set-text (item subitem text)
  "Set ITEM's text in the column SUBITEM."
  (if (zerop subitem)
      (setf (w-lvitem/text item) text)
      (setf (w-lvitem/subitems item) (cons (cons subitem text) (remove subitem (w-lvitem/subitems item) :key #'car)))))

(defun w-listview-columns-x (control)
  "The left edges of CONTROL's columns in its own pixels, and its columns."
  (let ((columns (coerce (w-listview/columns (w-listview-of control)) 'list)))
    (values (let next ((x 2) (columns columns) (out '()))
              (if (null columns) (reverse out) (next (+ x (second (first columns))) (rest columns) (cons x out))))
            columns)))

(defun w-paint-listview (control canvas x y width height ink field focus?)
  "Draw the list view CONTROL."
  (let* ((view (w-listview-of control)) (items (w-listview/items view))
         (gray (w-color 192 192 192)) (top (w-listview/top view))
         (rows-top (w-listview-rows-top control)) (selected (w-selection-colors control focus?))
         (full-row? (or (not (w-listview-report? control)) (logtest (w-listview/extended view) #x20)))
         (grid? (and (w-listview-report? control) (logtest (w-listview/extended view) 1))))
    (fill-rectangle canvas x y width height field)
    (multiple-value-bind (lefts columns) (w-listview-columns-x control)
      (let ((report? (and (w-listview-report? control) columns))
            (right (+ x width -2)))
        (when (w-listview-header? control)
          (fill-rectangle canvas (+ x 2) (+ y 2) (- width 4) 20 gray)
          (mapc (lambda (left column)
                  (w-draw-bevel canvas (+ x left) (+ y 2) (second column) 20 t)
                  (w-draw-label canvas (+ x left 4) (+ y 4) (min right (+ x left (second column) -2)) (first column) nil ink gray))
                lefts columns))
        (dotimes (row (w-listview-rows control))
          (let* ((k (+ top row)) (item (and (< k (length items)) (aref items k))) (ry (+ y rows-top (* row +w-row+))))
            (when item
              (let* ((selected? (and selected (logtest (w-lvitem/state item) 2)))
                     (first-width (if report? (second (first columns)) (- width 4))))
                (when selected?
                  (fill-rectangle canvas (+ x 2) ry
                                  (if full-row? (- width 4) (min first-width (+ 4 (* 8 (length (w-lvitem/text item))))))
                                  +w-row+ (cdr selected)))
                (if report?
                    (mapc (lambda (left column)
                            (let* ((subitem (position column columns))
                                   (on? (and selected? (or full-row? (zerop subitem)))))
                              (w-draw-label canvas (+ x left 2) ry (min right (+ x left (second column) -2))
                                            (w-lvitem-text item subitem) nil (if on? (car selected) ink)
                                            (if on? (cdr selected) field))))
                          lefts columns)
                    (w-draw-label canvas (+ x 4) ry right (w-lvitem/text item) nil
                                  (if selected? (car selected) ink) (if selected? (cdr selected) field)))
                (when (and focus? (logtest (w-lvitem/state item) 1))
                  (w-draw-box canvas (+ x 2) ry (- width 4) +w-row+ (w-color 128 128 128)))))
            (when grid?
              (fill-rectangle canvas (+ x 2) (+ ry +w-row+ -1) (- width 4) 1 gray))))
        (when grid?
          (mapc (lambda (left column) (fill-rectangle canvas (+ x left (second column) -1) (+ y rows-top) 1 (- height rows-top 2) gray))
                lefts columns))))
    (w-draw-bevel canvas x y width height nil)))

(defun w-listview-changed (control k old new)
  "Tell CONTROL's parent that item K's state went from OLD to NEW (LVN_ITEMCHANGED); first ask it
(LVN_ITEMCHANGING), whose true answer keeps the old state.  Whether it changed."
  (let ((item (w-listview-item control k)))
    (flet ((tell (code)
             (w-control-notify control code 64
                       (lambda (block)
                         (w-put-u32 (+ block 24) (ldb (byte 32 0) k))
                         (w-put-u32 (+ block 32) new)
                         (w-put-u32 (+ block 36) old)
                         (w-put-u32 (+ block 40) 8)                     ; LVIF_STATE
                         (w-put-u64 (+ block 56) (w-lvitem/param item))))))
      (when (zerop (tell -100))                                         ; LVN_ITEMCHANGING
        (setf (w-lvitem/state item) new)
        (tell -101)                                                     ; LVN_ITEMCHANGED
        t))))

(defun w-listview-set-state (control k state mask)
  "Set the MASK bits of item K's state (-1: every item's) to STATE's, telling CONTROL's parent of each change;
selecting an item of an LVS_SINGLESEL list view, or focusing one, takes that from the others first."
  (if (= k -1)
      (dotimes (j (w-listview-count control)) (w-listview-set-state control j state mask))
      (let ((item (w-listview-item control k)))
        (when item
          (let ((taken (logand mask state (logior 1 (if (w-style? control 4) 2 0)))))
            (unless (zerop taken)
              (dotimes (j (w-listview-count control))
                (let ((other (w-listview-item control j)))
                  (when (and (/= j k) (logtest (w-lvitem/state other) taken))
                    (w-listview-changed control j (w-lvitem/state other) (logandc2 (w-lvitem/state other) taken)))))))
          (let* ((old (w-lvitem/state item)) (new (logior (logandc2 old mask) (logand state mask))))
            (unless (= old new) (w-listview-changed control k old new)))
          (w-redraw-control control)))))

(defun w-listview-next (control start flags)
  "The first item after START with the state FLAGS asks for (LVNI_FOCUSED 1, LVNI_SELECTED 2; 0: any), or -1."
  (let ((items (w-listview/items (w-listview-of control))) (wanted (logand flags 3)))
    (or (position-if (lambda (item) (= (logand (w-lvitem/state item) wanted) wanted)) items :start (max 0 (1+ start)))
        -1)))

(defun w-listview-ensure-visible (control k)
  "Scroll CONTROL so that item K shows."
  (let ((view (w-listview-of control)) (rows (w-listview-rows control)))
    (cond ((< k (w-listview/top view)) (setf (w-listview/top view) (max 0 k)))
          ((>= k (+ (w-listview/top view) rows)) (setf (w-listview/top view) (max 0 (- k rows -1)))))))

(defun w-listview-choose (control k)
  "Make item K the only selected item and the focused one, in sight."
  (dotimes (j (w-listview-count control))
    (unless (= j k) (w-listview-set-state control j 0 2)))
  (w-listview-set-state control k 3 3)
  (w-listview-ensure-visible control k)
  (w-redraw-control control))

(defun w-listview-column-at (control px)
  "The column of CONTROL at PX in its own pixels, or NIL."
  (multiple-value-bind (lefts columns) (w-listview-columns-x control)
    (let next ((k 0) (lefts lefts) (columns columns))
      (cond ((null lefts) nil)
            ((and (<= (first lefts) px) (< px (+ (first lefts) (second (first columns))))) k)
            (t (next (1+ k) (rest lefts) (rest columns)))))))

(defun w-listview-at (control px py)
  "The item at PX, PY in CONTROL's pixels and its column, or -1."
  (let ((row (floor (- py (w-listview-rows-top control)) +w-row+)))
    (if (and (>= py (w-listview-rows-top control)) (< row (w-listview-rows control)))
        (let ((k (+ (w-listview/top (w-listview-of control)) row)))
          (if (< k (w-listview-count control))
              (values k (or (w-listview-column-at control px) 0))
              -1))
        -1)))

(defun w-listview-activate (control code k px py)
  "Tell CONTROL's parent of a click or activation CODE on item K at PX, PY: an NMITEMACTIVATE."
  (let ((item (w-listview-item control k)))
    (w-control-notify control code 72
              (lambda (block)
                (w-put-u32 (+ block 24) (ldb (byte 32 0) k))
                (w-put-u32 (+ block 32) (if item (w-lvitem/state item) 0))
                (w-put-u32 (+ block 44) (ldb (byte 32 0) px))
                (w-put-u32 (+ block 48) (ldb (byte 32 0) py))
                (w-put-u64 (+ block 56) (if item (w-lvitem/param item) 0))))))

(defun w-listview-press (control px py)
  "The left button goes down at PX, PY of the list view CONTROL: a header click (LVN_COLUMNCLICK), else the item
there chosen (with Ctrl, an LVS_SINGLESEL-less one toggled) or, on no item, none selected; then NM_CLICK."
  (if (and (w-listview-header? control) (< py 22))
      (let ((column (w-listview-column-at control px)))
        (when column
          (w-control-notify control -108 64 (lambda (block)                      ; LVN_COLUMNCLICK
                                      (w-put-u32 (+ block 24) #xFFFFFFFF)
                                      (w-put-u32 (+ block 28) column)))))
      (let ((k (w-listview-at control px py))
            (ctrl? (and (not (w-style? control 4)) (member 17 (w-gui/keys (current-w-gui))))))
        (cond ((and (>= k 0) ctrl?)
               (w-listview-set-state control k (logxor (w-lvitem/state (w-listview-item control k)) 2) 2)
               (w-listview-set-state control k 1 1))
              ((>= k 0) (w-listview-choose control k))
              ((not ctrl?) (w-listview-set-state control -1 0 2)))
        (w-listview-activate control -2 k px py))))                     ; NM_CLICK

(defun w-listview-double (control px py)
  "A double click at PX, PY of the list view CONTROL: NM_DBLCLK, and LVN_ITEMACTIVATE on an item."
  (let ((k (w-listview-at control px py)))
    (w-listview-activate control -3 k px py)
    (when (>= k 0) (w-listview-activate control -114 k px py))))

(defun w-listview-key (control vk)
  "The key VK in the list view CONTROL: LVN_KEYDOWN, then the arrows, Home, End and the page keys move the
selection, and Enter activates the focused item."
  (w-control-notify control -155 32 (lambda (block) (w-put-u16 (+ block 24) vk)))    ; LVN_KEYDOWN
  (let* ((n (w-listview-count control)) (focus (w-listview-next control -1 1)) (rows (w-listview-rows control))
         (k (case vk
              ((38 37) (1- focus)) ((40 39) (1+ focus)) (36 0) (35 (1- n))
              (33 (- focus rows)) (34 (+ focus rows)) (t nil))))
    (cond ((and k (plusp n)) (w-listview-choose control (if (< focus 0) 0 (max 0 (min (1- n) k)))))
          ((and (= vk 13) (>= focus 0)) (w-listview-activate control -114 focus 0 0)))))

(defun w-read-lvitem (address)
  "The LVITEM at ADDRESS: mask, item, subitem, state, state mask, text address, text size and lParam."
  (let ((b (w-read address 48)))
    (values (little-endian-u32 b 0) (w-s32 (little-endian-u32 b 4)) (w-s32 (little-endian-u32 b 8))
            (little-endian-u32 b 12) (little-endian-u32 b 16) (u64 b 24) (w-s32 (little-endian-u32 b 32)) (u64 b 40))))

(defun w-listview-insert (control address wide?)
  "Insert the item the LVITEM at ADDRESS describes, sorted under LVS_SORTASCENDING or LVS_SORTDESCENDING; its
index."
  (multiple-value-bind (mask k subitem state state-mask text) (w-read-lvitem address)
    (declare (ignore subitem))
    (let* ((items (w-listview/items (w-listview-of control)))
           (string (if (logtest mask 1) (w-text-at text wide?) ""))
           (param (if (logtest mask 4) (u64 (w-read address 48) 40) 0))
           (item (make-w-lvitem string param (if (logtest mask 8) (logand state state-mask) 0)))
           (at (cond ((w-style? control #x10) (or (position-if (lambda (i) (string-lessp string (w-lvitem/text i))) items) (length items)))
                     ((w-style? control #x20) (or (position-if (lambda (i) (string-greaterp string (w-lvitem/text i))) items) (length items)))
                     (t (max 0 (min k (length items)))))))
      (w-vector-insert items at item)
      (w-redraw-control control)
      at)))

(defun w-listview-get (control address wide?)
  "Fill in the LVITEM at ADDRESS as its mask asks: the text of its subitem, the state, lParam."
  (multiple-value-bind (mask k subitem state state-mask text size) (w-read-lvitem address)
    (declare (ignore state))
    (let ((item (w-listview-item control k)))
      (when item
        (when (logtest mask 1) (w-control-text-out (w-lvitem-text item subitem) text size wide?))
        (when (logtest mask 8) (w-put-u32 (+ address 12) (logand (w-lvitem/state item) state-mask)))
        (when (logtest mask 4) (w-put-u64 (+ address 40) (w-lvitem/param item)))
        1))))

(defun w-listview-set (control address wide?)
  "Change the item the LVITEM at ADDRESS names as its mask says: a subitem's text, the state, lParam."
  (multiple-value-bind (mask k subitem state state-mask text) (w-read-lvitem address)
    (let ((item (w-listview-item control k)))
      (when item
        (when (logtest mask 1) (w-lvitem-set-text item subitem (w-text-at text wide?)))
        (when (logtest mask 4) (setf (w-lvitem/param item) (u64 (w-read address 48) 40)))
        (when (logtest mask 8) (w-listview-set-state control k state state-mask))
        (w-redraw-control control)
        1))))

(defun w-listview-delete (control k)
  "Delete item K, telling CONTROL's parent first (LVN_DELETEITEM)."
  (let ((item (w-listview-item control k)))
    (when item
      (w-control-notify control -103 64 (lambda (block)
                                  (w-put-u32 (+ block 24) k)
                                  (w-put-u64 (+ block 56) (w-lvitem/param item))))
      (w-vector-delete (w-listview/items (w-listview-of control)) k)
      (let ((view (w-listview-of control)))
        (setf (w-listview/top view) (max 0 (min (w-listview/top view) (1- (w-listview-count control))))))
      (w-redraw-control control)
      1)))

(defun w-listview-sort (control compare data)
  "Sort CONTROL's items by the program's function COMPARE of two items' lParams and DATA (LVM_SORTITEMS), an
insertion sort, stable."
  (let* ((items (w-listview/items (w-listview-of control))) (sorted (coerce items 'list)))
    (flet ((before? (a b)
             (minusp (w-s32 (ldb (byte 32 0) (%w-call-back compare (w-lvitem/param a) (w-lvitem/param b) data 0))))))
      (let ((result (fold-left (lambda (out item)
                                 (let ((k (or (position-if (lambda (o) (before? item o)) out) (length out))))
                                   (append (subseq out 0 k) (list item) (nthcdr k out))))
                               '() sorted)))
        (replace items result)))
    (w-redraw-control control)
    1))

(defun w-listview-column (control address wide? k insert?)
  "Insert column K (INSERT?) or change it from the LVCOLUMN at ADDRESS: its format, width and text; its index."
  (let* ((b (w-read address 32)) (mask (little-endian-u32 b 0))
         (columns (w-listview/columns (w-listview-of control)))
         (old (and (not insert?) (< -1 k (length columns)) (aref columns k)))
         (column (list (if (logtest mask 4) (w-text-at (u64 b 16) wide?) (if old (first old) ""))
                       (if (logtest mask 2) (max 0 (w-s32 (little-endian-u32 b 8))) (if old (second old) 60))
                       (if (logtest mask 1) (little-endian-u32 b 4) (if old (third old) 0)))))
    (cond (insert? (let ((at (max 0 (min k (length columns))))) (w-vector-insert columns at column) (w-redraw-control control) at))
          (old (setf (aref columns k) column) (w-redraw-control control) 1)
          (t -1))))

(defun w-listview-message (control message wparam lparam)
  "MESSAGE sent to the list view CONTROL (LVM_*): its result, or NIL."
  (let* ((view (w-listview-of control)) (columns (w-listview/columns view)) (k (w-s32 (ldb (byte 32 0) wparam)))
         (wide? (member message '(#x104B #x104C #x104D #x1053 #x1061 #x105F #x1060 #x1073 #x1074))))
    (case message
      (#x1004 (w-listview-count control))                                         ; GETITEMCOUNT
      ((#x1005 #x104B) (or (w-listview-get control lparam wide?) 0))              ; GETITEM
      ((#x1006 #x104C) (or (w-listview-set control lparam wide?) 0))              ; SETITEM
      ((#x1007 #x104D) (w-listview-insert control lparam wide?))                  ; INSERTITEM
      (#x1008 (or (w-listview-delete control k) 0))                               ; DELETEITEM
      (#x1009 (w-control-notify control -104 64)                                          ; DELETEALLITEMS
              (setf (fill-pointer (w-listview/items view)) 0 (w-listview/top view) 0)
              (w-redraw-control control) 1)
      (#x100C (w-listview-next control k lparam))                                 ; GETNEXTITEM
      ((#x100D #x1053)                                                            ; FINDITEM
       (let* ((b (w-read lparam 24)) (flags (little-endian-u32 b 0))
              (text (and (logtest flags 2) (w-text-at (u64 b 8) wide?))))
         (or (position-if (lambda (item)
                            (if (logtest flags 1)
                                (= (w-lvitem/param item) (u64 b 16))
                                (let ((name (w-lvitem/text item)))
                                  (if (logtest flags 8)
                                      (and (<= (length text) (length name)) (string-equal text name :end2 (length text)))
                                      (string-equal text name)))))
                          (w-listview/items view) :start (max 0 (1+ k)))
             -1)))
      (#x1013 (w-listview-ensure-visible control k) (w-redraw-control control) 1) ; ENSUREVISIBLE
      ((#x1014 #x1015 #x102F) 1)                                                  ; SCROLL, REDRAWITEMS, SETITEMCOUNT
      ((#x101B #x1061) (w-listview-column control lparam wide? k t))              ; INSERTCOLUMN
      ((#x101A #x1060) (w-listview-column control lparam wide? k nil))            ; SETCOLUMN
      ((#x1019 #x105F)                                                            ; GETCOLUMN
       (if (< -1 k (length columns))
           (let ((column (aref columns k)) (b (w-read lparam 32)))
             (when (logtest (little-endian-u32 b 0) 1) (w-put-u32 (+ lparam 4) (third column)))
             (when (logtest (little-endian-u32 b 0) 2) (w-put-u32 (+ lparam 8) (second column)))
             (when (logtest (little-endian-u32 b 0) 4)
               (w-control-text-out (first column) (u64 b 16) (w-s32 (little-endian-u32 b 24)) wide?))
             1)
           0))
      (#x101C (if (< -1 k (length columns)) (progn (w-vector-delete columns k) (w-redraw-control control) 1) 0)) ; DELETECOLUMN
      (#x101D (if (< -1 k (length columns)) (second (aref columns k)) 0))        ; GETCOLUMNWIDTH
      (#x101E (if (< -1 k (length columns))                                       ; SETCOLUMNWIDTH (-1, -2: to fit)
                  (let* ((column (aref columns k)) (asked (w-s32 (ldb (byte 32 0) lparam)))
                         (fit (+ 12 (* 8 (reduce #'max (w-listview/items view)
                                                 :key (lambda (item) (length (w-lvitem-text item k)))
                                                 :initial-value (if (= asked -2) (length (first column)) 0))))))
                    (setf (aref columns k) (list (first column) (if (< asked 0) fit asked) (third column)))
                    (w-redraw-control control)
                    1)
                  0))
      ((#x101F #x1002 #x1003) 0)                                                  ; GETHEADER, GET/SETIMAGELIST
      (#x1027 (w-listview/top view))                                              ; GETTOPINDEX
      (#x1028 (w-listview-rows control))                                          ; GETCOUNTPERPAGE
      (#x102B (let ((b (w-read lparam 20)))                                       ; SETITEMSTATE
                (w-listview-set-state control k (little-endian-u32 b 12) (little-endian-u32 b 16)) 1))
      (#x102C (let ((item (w-listview-item control k))) (if item (logand (w-lvitem/state item) lparam) 0))) ; GETITEMSTATE
      ((#x102D #x1073) (let ((item (w-listview-item control k)))                  ; GETITEMTEXT
                         (if item
                             (let ((b (w-read lparam 48)))
                               (w-control-text-out (w-lvitem-text item (w-s32 (little-endian-u32 b 8))) (u64 b 24)
                                                   (w-s32 (little-endian-u32 b 32)) wide?))
                             0)))
      ((#x102E #x1074) (let ((item (w-listview-item control k)))                  ; SETITEMTEXT
                         (if item
                             (let ((b (w-read lparam 48)))
                               (w-lvitem-set-text item (w-s32 (little-endian-u32 b 8)) (w-text-at (u64 b 24) wide?))
                               (w-redraw-control control) 1)
                             0)))
      (#x1030 (w-listview-sort control lparam wparam))                            ; SORTITEMS
      (#x1032 (count-if (lambda (item) (logtest (w-lvitem/state item) 2)) (w-listview/items view))) ; GETSELECTEDCOUNT
      (#x1036 (prog1 (w-listview/extended view)                                   ; SETEXTENDEDLISTVIEWSTYLE
                (let ((mask (if (zerop wparam) #xFFFFFFFF wparam)))
                  (setf (w-listview/extended view) (logior (logandc2 (w-listview/extended view) mask) (logand lparam mask))))
                (w-redraw-control control)))
      (#x1037 (w-listview/extended view))                                         ; GETEXTENDEDLISTVIEWSTYLE
      ((#x1001 #x1024 #x1026) 1)                                                  ; SETBKCOLOR, SETTEXTCOLOR, SETTEXTBKCOLOR
      ((#x1000 #x1025) #xFFFFFF) (#x1023 0)                                       ; GETBKCOLOR, GETTEXTBKCOLOR, GETTEXTCOLOR
      (#x100E (let ((row (- k (w-listview/top view))))                            ; GETITEMRECT
                (if (w-listview-item control k)
                    (let ((y (+ (w-listview-rows-top control) (* row +w-row+))))
                      (w-put-rect lparam (list 2 y (- (w-control/width control) 2) (+ y +w-row+))) 1)
                    0)))
      ((#x1012 #x1039)                                                            ; HITTEST, SUBITEMHITTEST
       (let ((b (w-read lparam 20)))
         (multiple-value-bind (hit column) (w-listview-at control (w-s32 (little-endian-u32 b 0)) (w-s32 (little-endian-u32 b 4)))
           (w-put-u32 (+ lparam 8) (if (>= hit 0) 6 1))                          ; LVHT_ONITEM, LVHT_NOWHERE
           (w-put-u32 (+ lparam 12) (ldb (byte 32 0) hit))
           (w-put-u32 (+ lparam 16) (if (>= hit 0) column 0))
           hit)))
      (t nil))))

;;; ---- tree views (SysTreeView32)

(defconstant +w-tvi-root+ (- #x10000) "TVI_ROOT.")
(defconstant +w-tvi-first+ (- #xFFFF) "TVI_FIRST.")
(defconstant +w-tvi-sort+ (- #xFFFD) "TVI_SORT.")

(defun w-tree-of (control)
  "CONTROL's W-TREE."
  (w-control/extra control))

(defun w-tree-item (control handle)
  "The item of the tree view CONTROL whose handle is HANDLE, or NIL."
  (gethash (ldb (byte 64 0) handle) (w-tree/items (w-tree-of control))))

(defun w-tvitem-expanded? (item)
  "Whether ITEM is expanded."
  (logtest (w-tvitem/state item) #x20))

(defun w-tvitem-button? (item)
  "Whether ITEM has children, or a cChildren of 1, and so an expanding button."
  (or (w-tvitem/children item) (eql (w-tvitem/children-flag item) 1)))

(defun w-tvitem-depth (item)
  "How many items ITEM is under."
  (if (w-tvitem/parent item) (1+ (w-tvitem-depth (w-tvitem/parent item))) 0))

(defun w-tvitem-siblings (control item)
  "ITEM and its siblings, in order."
  (if (w-tvitem/parent item) (w-tvitem/children (w-tvitem/parent item)) (w-tree/roots (w-tree-of control))))

(defun w-tree-visible (control)
  "The items of the tree view CONTROL that show, from the top, those under collapsed items left out."
  (let walk ((items (w-tree/roots (w-tree-of control))))
    (mapcan (lambda (item) (cons item (and (w-tvitem-expanded? item) (walk (w-tvitem/children item))))) items)))

(defun w-tree-rows (control)
  "The rows CONTROL shows."
  (max 1 (floor (- (w-control/height control) 4) +w-row+)))

(defun w-tree-level (control item)
  "The indentation of ITEM in CONTROL, in steps of 16 pixels: its depth, one more with TVS_LINESATROOT."
  (+ (w-tvitem-depth item) (if (w-style? control 4) 1 0)))

(defun w-paint-tree (control canvas x y width height ink field focus?)
  "Draw the tree view CONTROL."
  (let* ((tree (w-tree-of control)) (rows (w-tree-visible control)) (selected (w-selection-colors control focus?))
         (gray (w-color 128 128 128)) (black (w-color 0 0 0)) (white (w-color 255 255 255)))
    (fill-rectangle canvas x y width height field)
    (loop for item in (nthcdr (w-tree/top tree) rows)
          for row below (w-tree-rows control)
          do (let* ((ry (+ y 2 (* row +w-row+))) (level (w-tree-level control item))
                    (tx (+ x 2 (* 16 level) 2))
                    (on? (and selected (eq item (w-tree/selection tree)))))
               (when (and (w-style? control 1) (w-tvitem-button? item) (plusp level))      ; TVS_HASBUTTONS
                 (let ((bx (+ x 2 (* 16 (1- level)) 3)) (by (+ ry 3)))
                   (fill-rectangle canvas bx by 9 9 white)
                   (w-draw-box canvas bx by 9 9 gray)
                   (fill-rectangle canvas (+ bx 2) (+ by 4) 5 1 black)
                   (unless (w-tvitem-expanded? item) (fill-rectangle canvas (+ bx 4) (+ by 2) 1 5 black))))
               (when on? (fill-rectangle canvas (- tx 2) ry (+ 4 (* 8 (length (w-tvitem/text item)))) +w-row+ (cdr selected)))
               (w-draw-label canvas tx ry (+ x width -2) (w-tvitem/text item) nil
                             (if on? (car selected) ink) (if on? (cdr selected) field))))
    (w-draw-bevel canvas x y width height nil)))

(defun w-put-tvitem (address item)
  "Write the handle, state and lParam of ITEM (or zeros) into the TVITEM at ADDRESS, mask TVIF_HANDLE, TVIF_STATE
and TVIF_PARAM."
  (w-put-u32 address #x1C)
  (w-put-u64 (+ address 8) (if item (w-tvitem/handle item) 0))
  (w-put-u32 (+ address 16) (if item (w-tvitem/state item) 0))
  (w-put-u32 (+ address 20) #xFFFF)
  (w-put-u64 (+ address 48) (if item (w-tvitem/param item) 0)))

(defun w-tree-notify (control narrow wide action old new)
  "Send CONTROL's parent the NMTREEVIEW notification NARROW, or WIDE for a wide control, with ACTION and the items
OLD and NEW; the answer."
  (w-control-notify control (if (w-control/wide control) wide narrow) 152
            (lambda (block)
              (w-put-u32 (+ block 24) action)
              (w-put-tvitem (+ block 32) old)
              (w-put-tvitem (+ block 88) new))))

(defun w-tree-select (control item action)
  "Make ITEM (or NIL) CONTROL's selected item, its ancestors expanded: TVN_SELCHANGING (a true answer keeps the
old one), then TVN_SELCHANGED, ACTION telling why (TVC_UNKNOWN 0, TVC_BYMOUSE 1, TVC_BYKEYBOARD 2).  Whether it
changed."
  (let* ((tree (w-tree-of control)) (old (w-tree/selection tree)))
    (unless (eq old item)
      (when (zerop (w-tree-notify control -401 -450 action old item))
        (when old (setf (w-tvitem/state old) (logandc2 (w-tvitem/state old) 2)))
        (when item
          (setf (w-tvitem/state item) (logior (w-tvitem/state item) 2))
          (let up ((parent (w-tvitem/parent item)))
            (when parent
              (setf (w-tvitem/state parent) (logior (w-tvitem/state parent) #x20))
              (up (w-tvitem/parent parent)))))
        (setf (w-tree/selection tree) item)
        (when item (w-tree-ensure-visible control item))
        (w-redraw-control control)
        (w-tree-notify control -402 -451 action old item)
        t))))

(defun w-tree-ensure-visible (control item)
  "Scroll CONTROL so that ITEM, which shows, is in sight."
  (let* ((tree (w-tree-of control)) (row (position item (w-tree-visible control))) (rows (w-tree-rows control)))
    (when row
      (cond ((< row (w-tree/top tree)) (setf (w-tree/top tree) row))
            ((>= row (+ (w-tree/top tree) rows)) (setf (w-tree/top tree) (- row rows -1)))))))

(defun w-tree-expand (control item expand? notify?)
  "Expand ITEM (EXPAND?) or collapse it, when NOTIFY? asking first (TVN_ITEMEXPANDING, a true answer refusing) and
telling after (TVN_ITEMEXPANDED); a collapsed item's selected descendant gives the selection to it.  Whether it
changed."
  (when (and item (not (eq expand? (w-tvitem-expanded? item))))
    (when (or (not notify?) (zerop (w-tree-notify control -405 -454 (if expand? 2 1) nil item)))
      (setf (w-tvitem/state item) (if expand? (logior (w-tvitem/state item) #x20) (logandc2 (w-tvitem/state item) #x20)))
      (let ((selection (w-tree/selection (w-tree-of control))))
        (when (and (not expand?) selection
                   (let up ((p (w-tvitem/parent selection))) (and p (or (eq p item) (up (w-tvitem/parent p))))))
          (w-tree-select control item 0)))
      (let ((tree (w-tree-of control)))
        (setf (w-tree/top tree) (max 0 (min (w-tree/top tree) (1- (length (w-tree-visible control)))))))
      (w-redraw-control control)
      (when notify? (w-tree-notify control -406 -455 (if expand? 2 1) nil item))
      t)))

(defun w-tree-at (control px py)
  "The item at PX, PY of CONTROL and whether the point is on its button, or NIL."
  (let* ((row (floor (- py 2) +w-row+)) (k (+ (w-tree/top (w-tree-of control)) row))
         (item (and (>= py 2) (< row (w-tree-rows control)) (nth k (w-tree-visible control)))))
    (when item
      (let ((level (w-tree-level control item)))
        (values item (and (w-style? control 1) (w-tvitem-button? item) (plusp level)
                          (<= (+ 2 (* 16 (1- level))) px) (< px (+ 2 (* 16 level)))))))))

(defun w-tree-press (control px py)
  "The left button goes down at PX, PY of the tree view CONTROL: NM_CLICK (a true answer ends it), then a button
toggles its item, else the item there is selected."
  (multiple-value-bind (item button?) (w-tree-at control px py)
    (when (zerop (w-control-notify control -2 24))                              ; NM_CLICK
      (cond (button? (w-tree-expand control item (not (w-tvitem-expanded? item)) t))
            (item (w-tree-select control item 1))))))

(defun w-tree-double (control px py)
  "A double click at PX, PY of the tree view CONTROL: NM_DBLCLK, then unless it answered true the item there
expands or collapses."
  (let ((item (w-tree-at control px py)))
    (when (and (zerop (w-control-notify control -3 24)) item (w-tvitem-button? item))   ; NM_DBLCLK
      (w-tree-expand control item (not (w-tvitem-expanded? item)) t))))

(defun w-tree-key (control vk)
  "The key VK in the tree view CONTROL: TVN_KEYDOWN, then the arrows, Home and End move the selection or expand
and collapse (also + and - on the keypad), Enter is NM_RETURN."
  (w-control-notify control -412 32 (lambda (block) (w-put-u16 (+ block 24) vk)))    ; TVN_KEYDOWN
  (let* ((rows (w-tree-visible control)) (item (w-tree/selection (w-tree-of control)))
         (k (and item (position item rows))))
    (flet ((go-to (j) (when (and rows (< -1 j (length rows))) (w-tree-select control (nth j rows) 2))))
      (cond ((null item) (when (member vk '(35 36 38 40)) (go-to 0)))
            (t (case vk
                 (38 (go-to (1- k))) (40 (go-to (1+ k))) (36 (go-to 0)) (35 (go-to (1- (length rows))))
                 (39 (cond ((and (w-tvitem-button? item) (not (w-tvitem-expanded? item))) (w-tree-expand control item t t))
                           ((w-tvitem/children item) (w-tree-select control (first (w-tvitem/children item)) 2))))
                 (37 (cond ((w-tvitem-expanded? item) (w-tree-expand control item nil t))
                           ((w-tvitem/parent item) (w-tree-select control (w-tvitem/parent item) 2))))
                 (107 (w-tree-expand control item t t))
                 (109 (w-tree-expand control item nil t))
                 (13 (w-control-notify control -4 24))))))))                    ; NM_RETURN

(defun w-tree-insert (control address wide?)
  "Insert the item the TVINSERTSTRUCT at ADDRESS describes under its parent (TVI_ROOT: at the top), after
TVI_FIRST, TVI_LAST, TVI_SORT or an item; its handle, or 0."
  (let* ((b (w-read address 72)) (tree (w-tree-of control))
         (parent-handle (w-signed (u64 b 0))) (after (w-signed (u64 b 8)))
         (mask (little-endian-u32 b 16))
         (parent (and (/= parent-handle 0) (/= parent-handle +w-tvi-root+) (w-tree-item control parent-handle))))
    (if (and (/= parent-handle 0) (/= parent-handle +w-tvi-root+) (null parent))
        0
        (let* ((handle (shiftf (w-tree/next tree) (+ (w-tree/next tree) 16)))
               (item (make-w-tvitem handle parent (if (logtest mask 1) (w-text-at (u64 b 40) wide?) "")
                                    (if (logtest mask 4) (u64 b 64) 0)
                                    (if (logtest mask 8) (logand (little-endian-u32 b 32) (little-endian-u32 b 36) (lognot 2)) 0)
                                    (and (logtest mask #x40) (w-s32 (little-endian-u32 b 60)))))
               (siblings (if parent (w-tvitem/children parent) (w-tree/roots tree)))
               (k (cond ((= after +w-tvi-first+) 0)
                        ((= after +w-tvi-sort+)
                         (or (position-if (lambda (s) (string-lessp (w-tvitem/text item) (w-tvitem/text s))) siblings) (length siblings)))
                        ((w-tree-item control after) (let ((j (position (w-tree-item control after) siblings)))
                                                       (if j (1+ j) (length siblings))))
                        (t (length siblings))))
               (new (append (subseq siblings 0 k) (list item) (nthcdr k siblings))))
          (if parent (setf (w-tvitem/children parent) new) (setf (w-tree/roots tree) new))
          (setf (gethash handle (w-tree/items tree)) item)
          (w-redraw-control control)
          handle))))

(defun w-tree-delete (control item)
  "Delete ITEM and the items under it (NIL: every item), telling CONTROL's parent of each (TVN_DELETEITEM)."
  (let ((tree (w-tree-of control)))
    (labels ((gone (i)
               (mapc #'gone (w-tvitem/children i))
               (w-tree-notify control -409 -458 0 i nil)
               (remhash (w-tvitem/handle i) (w-tree/items tree))
               (when (eq (w-tree/selection tree) i) (setf (w-tree/selection tree) nil))))
      (if item
          (progn (gone item)
                 (if (w-tvitem/parent item)
                     (setf (w-tvitem/children (w-tvitem/parent item)) (remove item (w-tvitem/children (w-tvitem/parent item))))
                     (setf (w-tree/roots tree) (remove item (w-tree/roots tree)))))
          (progn (mapc #'gone (w-tree/roots tree)) (setf (w-tree/roots tree) '()))))
    (setf (w-tree/top tree) (max 0 (min (w-tree/top tree) (1- (length (w-tree-visible control))))))
    (w-redraw-control control)
    1))

(defun w-tree-next (control code item)
  "TVM_GETNEXTITEM's item for CODE from ITEM (TVGN_ROOT 0, NEXT 1, PREVIOUS 2, PARENT 3, CHILD 4, FIRSTVISIBLE 5,
NEXTVISIBLE 6, PREVIOUSVISIBLE 7, CARET 9, LASTVISIBLE 10), or NIL."
  (let* ((tree (w-tree-of control)) (rows (w-tree-visible control)) (k (and item (position item rows))))
    (case code
      (0 (first (w-tree/roots tree)))
      (1 (and item (second (member item (w-tvitem-siblings control item)))))
      (2 (and item (let ((siblings (w-tvitem-siblings control item)))
                     (let ((j (position item siblings))) (and (plusp j) (nth (1- j) siblings))))))
      (3 (and item (w-tvitem/parent item)))
      (4 (if item (first (w-tvitem/children item)) (first (w-tree/roots tree))))
      (5 (nth (w-tree/top tree) rows))
      (6 (and k (nth (1+ k) rows)))
      (7 (and k (plusp k) (nth (1- k) rows)))
      (9 (w-tree/selection tree))
      (10 (car (last rows)))
      (t nil))))

(defun w-tree-get (control address wide?)
  "Fill in the TVITEM at ADDRESS for its item as its mask asks: text, state, lParam, cChildren."
  (let* ((b (w-read address 56)) (mask (little-endian-u32 b 0)) (item (w-tree-item control (u64 b 8))))
    (when item
      (when (logtest mask 1) (w-control-text-out (w-tvitem/text item) (u64 b 24) (w-s32 (little-endian-u32 b 32)) wide?))
      (when (logtest mask 8) (w-put-u32 (+ address 16) (logand (w-tvitem/state item) (little-endian-u32 b 20))))
      (when (logtest mask 4) (w-put-u64 (+ address 48) (w-tvitem/param item)))
      (when (logtest mask #x40) (w-put-u32 (+ address 44) (if (w-tvitem-button? item) 1 0)))
      1)))

(defun w-tree-set (control address wide?)
  "Change the item of the TVITEM at ADDRESS as its mask says: text, state (TVIS_EXPANDED, not the selection),
lParam, cChildren."
  (let* ((b (w-read address 56)) (mask (little-endian-u32 b 0)) (item (w-tree-item control (u64 b 8))))
    (when item
      (when (logtest mask 1) (setf (w-tvitem/text item) (w-text-at (u64 b 24) wide?)))
      (when (logtest mask 8)
        (let ((state-mask (logandc2 (little-endian-u32 b 20) 2)))
          (setf (w-tvitem/state item) (logior (logandc2 (w-tvitem/state item) state-mask) (logand (little-endian-u32 b 16) state-mask)))))
      (when (logtest mask 4) (setf (w-tvitem/param item) (u64 b 48)))
      (when (logtest mask #x40) (setf (w-tvitem/children-flag item) (w-s32 (little-endian-u32 b 44))))
      (w-redraw-control control)
      1)))

(defun w-tree-message (control message wparam lparam)
  "MESSAGE sent to the tree view CONTROL (TVM_*): its result, or NIL."
  (let ((tree (w-tree-of control)) (wide? (member message '(#x1132 #x113E #x113F))))
    (flet ((handle-of (item) (if item (w-tvitem/handle item) 0)))
      (case message
        ((#x1100 #x1132) (w-tree-insert control lparam wide?))                        ; INSERTITEM
        (#x1101 (let ((which (w-signed lparam)))                                      ; DELETEITEM
                  (if (or (= which 0) (= which +w-tvi-root+))
                      (w-tree-delete control nil)
                      (let ((item (w-tree-item control lparam))) (if item (w-tree-delete control item) 0)))))
        (#x1102 (let ((item (w-tree-item control lparam)) (code (logand wparam 3)))   ; EXPAND
                  (if item
                      (progn (w-tree-expand control item (case code (1 nil) (2 t) (t (not (w-tvitem-expanded? item)))) nil) 1)
                      0)))
        (#x1104 (let* ((item (w-tree-item control (w-u64 lparam)))                    ; GETITEMRECT
                       (row (and item (position item (w-tree-visible control)))))
                  (if row
                      (let ((y (+ 2 (* +w-row+ (- row (w-tree/top tree))))) (level (w-tree-level control item)))
                        (w-put-rect lparam (if (/= wparam 0)
                                               (list (* 16 level) y (+ (* 16 level) 6 (* 8 (length (w-tvitem/text item)))) (+ y +w-row+))
                                               (list 0 y (w-control/width control) (+ y +w-row+))))
                        1)
                      0)))
        (#x1105 (hash-table-count (w-tree/items tree)))                               ; GETCOUNT
        (#x1106 16) (#x1107 1)                                                        ; GET/SETINDENT
        ((#x1108 #x1109) 0)                                                           ; GET/SETIMAGELIST
        (#x110A (handle-of (w-tree-next control wparam (w-tree-item control lparam)))) ; GETNEXTITEM
        (#x110B (case wparam                                                          ; SELECTITEM
                  (9 (w-tree-select control (w-tree-item control lparam) 0) 1)
                  (5 (let ((row (position (w-tree-item control lparam) (w-tree-visible control))))
                       (when row (setf (w-tree/top tree) row) (w-redraw-control control)) 1))
                  (t 1)))
        ((#x110C #x113E) (or (w-tree-get control lparam wide?) 0))                    ; GETITEM
        ((#x110D #x113F) (or (w-tree-set control lparam wide?) 0))                    ; SETITEM
        (#x1110 (w-tree-rows control))                                                ; GETVISIBLECOUNT
        (#x1111 (let ((b (w-read lparam 24)))                                         ; HITTEST
                  (multiple-value-bind (item button?) (w-tree-at control (w-s32 (little-endian-u32 b 0)) (w-s32 (little-endian-u32 b 4)))
                    (w-put-u32 (+ lparam 8) (cond (button? #x10) (item 4) (t 1)))
                    (w-put-u64 (+ lparam 16) (handle-of item))
                    (handle-of item))))
        (#x1113 (let ((item (w-tree-item control lparam)))                            ; SORTCHILDREN
                  (flet ((sorted (items) (stable-sort (copy-list items) #'string-lessp :key #'w-tvitem/text)))
                    (if item
                        (setf (w-tvitem/children item) (sorted (w-tvitem/children item)))
                        (setf (w-tree/roots tree) (sorted (w-tree/roots tree)))))
                  (w-redraw-control control) 1))
        (#x1114 (let ((item (w-tree-item control lparam)))                            ; ENSUREVISIBLE
                  (when item
                    (let up ((p (w-tvitem/parent item)))
                      (when p (setf (w-tvitem/state p) (logior (w-tvitem/state p) #x20)) (up (w-tvitem/parent p))))
                    (w-tree-ensure-visible control item)
                    (w-redraw-control control))
                  1))
        (#x1127 (let ((item (w-tree-item control wparam))) (if item (logand (w-tvitem/state item) lparam) 0))) ; GETITEMSTATE
        ((#x111D #x111E #x112C) 0)                                                    ; SET colors and the like
        (t nil)))))

;;; ---- tab controls (SysTabControl32)

(defconstant +w-tab-height+ 22 "The height in pixels of a tab control's row of tabs.")

(defun w-tabs-of (control)
  "CONTROL's W-TABS."
  (w-control/extra control))

(defun w-tab-rects (control)
  "The rectangles of CONTROL's tabs in its own pixels, (x1 y1 x2 y2) each, in order."
  (let ((tabs (w-tabs-of control)))
    (let next ((k 0) (x 2) (out '()))
      (if (>= k (length (w-tabs/items tabs)))
          (reverse out)
          (let ((width (or (w-tabs/width tabs) (+ 16 (* 8 (length (car (aref (w-tabs/items tabs) k))))))))
            (next (1+ k) (+ x width) (cons (list x 2 (+ x width) +w-tab-height+) out)))))))

(defun w-paint-tabs (control canvas x y width height ink face focus?)
  "Draw the tab control CONTROL: the page below, then the tabs, the selected one raised over the page's edge."
  (let* ((tabs (w-tabs-of control)) (selection (w-tabs/selection tabs)) (rects (w-tab-rects control)))
    (fill-rectangle canvas x y width height face)
    (fill-rectangle canvas x (+ y +w-tab-height+ -1) width (- height +w-tab-height+ -1) face)
    (w-draw-bevel canvas x (+ y +w-tab-height+ -1) width (- height +w-tab-height+ -1) t)
    (loop for rect in rects for k from 0
          do (destructuring-bind (x1 y1 x2 y2) rect
               (let* ((on? (= k selection))
                      (left (+ x x1 (if on? -2 0))) (top (+ y y1 (if on? -2 0)))
                      (right (+ x x2 (if on? 2 0))) (bottom (+ y y2 (if on? 1 0))))
                 (fill-rectangle canvas left top (- right left) (- bottom top) face)
                 (fill-rectangle canvas left top (- right left) 1 (w-color 255 255 255))
                 (fill-rectangle canvas left top 1 (- bottom top) (w-color 255 255 255))
                 (fill-rectangle canvas (1- right) top 1 (- bottom top) (w-color 64 64 64))
                 (w-draw-label canvas (+ left 8) (+ top 3) (- right 2) (car (aref (w-tabs/items tabs) k)) nil ink face)
                 (when (and on? focus?)
                   (w-draw-box canvas (+ left 4) (+ top 3) (- right left 8) 16 (w-color 128 128 128))))))))

(defun w-tabs-choose (control k)
  "Select tab K of CONTROL as the user does: TCN_SELCHANGING (a true answer keeps the old one), then TCN_SELCHANGE."
  (let ((tabs (w-tabs-of control)))
    (when (and (< -1 k (length (w-tabs/items tabs))) (/= k (w-tabs/selection tabs)))
      (when (zerop (w-control-notify control -552 24))                           ; TCN_SELCHANGING
        (setf (w-tabs/selection tabs) k)
        (w-redraw-control control)
        (dolist (c (w-control-children control)) (w-redraw-control c))
        (w-control-notify control -551 24)))))                                   ; TCN_SELCHANGE

(defun w-tabs-press (control px py)
  "The left button goes down at PX, PY of the tab control CONTROL: the tab there is chosen."
  (let ((k (position-if (lambda (r) (and (<= (first r) px) (< px (third r)) (<= 0 py) (< py (fourth r)))) (w-tab-rects control))))
    (when k (w-tabs-choose control k))))

(defun w-tabs-key (control vk)
  "The key VK in the tab control CONTROL: Left and Right choose the tab beside the selected one."
  (let ((selection (w-tabs/selection (w-tabs-of control))))
    (case vk (37 (w-tabs-choose control (1- selection))) (39 (w-tabs-choose control (1+ selection))))))

(defun w-tabs-message (control message wparam lparam)
  "MESSAGE sent to the tab control CONTROL (TCM_*): its result, or NIL."
  (let* ((tabs (w-tabs-of control)) (items (w-tabs/items tabs)) (k (w-s32 (ldb (byte 32 0) wparam)))
         (wide? (member message '(#x133C #x133D #x133E))))
    (case message
      (#x1304 (length items))                                                       ; GETITEMCOUNT
      ((#x1307 #x133E)                                                              ; INSERTITEM
       (let* ((b (w-read lparam 40)) (mask (little-endian-u32 b 0)) (at (max 0 (min k (length items)))))
         (w-vector-insert items at (cons (if (logtest mask 1) (w-text-at (u64 b 16) wide?) "") (if (logtest mask 8) (u64 b 32) 0)))
         (cond ((< (w-tabs/selection tabs) 0) (setf (w-tabs/selection tabs) 0))
               ((<= at (w-tabs/selection tabs)) (incf (w-tabs/selection tabs))))
         (w-redraw-control control)
         at))
      ((#x1305 #x133C)                                                              ; GETITEM
       (if (< -1 k (length items))
           (let* ((b (w-read lparam 40)) (mask (little-endian-u32 b 0)))
             (when (logtest mask 1) (w-control-text-out (car (aref items k)) (u64 b 16) (w-s32 (little-endian-u32 b 24)) wide?))
             (when (logtest mask 8) (w-put-u64 (+ lparam 32) (cdr (aref items k))))
             1)
           0))
      ((#x1306 #x133D)                                                              ; SETITEM
       (if (< -1 k (length items))
           (let* ((b (w-read lparam 40)) (mask (little-endian-u32 b 0)))
             (when (logtest mask 1) (setf (car (aref items k)) (w-text-at (u64 b 16) wide?)))
             (when (logtest mask 8) (setf (cdr (aref items k)) (u64 b 32)))
             (w-redraw-control control)
             1)
           0))
      (#x1308 (if (< -1 k (length items))                                           ; DELETEITEM
                  (progn (w-vector-delete items k)
                         (when (>= (w-tabs/selection tabs) (length items)) (setf (w-tabs/selection tabs) (1- (length items))))
                         (w-redraw-control control) 1)
                  0))
      (#x1309 (setf (fill-pointer items) 0 (w-tabs/selection tabs) -1) (w-redraw-control control) 1) ; DELETEALLITEMS
      (#x130A (let ((rect (nth k (w-tab-rects control)))) (if rect (progn (w-put-rect lparam rect) 1) 0))) ; GETITEMRECT
      (#x130B (w-tabs/selection tabs))                                              ; GETCURSEL
      (#x130C (prog1 (w-tabs/selection tabs)                                        ; SETCURSEL, untold
                (when (< -1 k (length items))
                  (setf (w-tabs/selection tabs) k)
                  (w-redraw-control control)
                  (dolist (c (w-control-children control)) (w-redraw-control c)))))
      (#x130D (let* ((b (w-read lparam 12)) (px (w-s32 (little-endian-u32 b 0))) (py (w-s32 (little-endian-u32 b 4))) ; HITTEST
                     (hit (or (position-if (lambda (r) (and (<= (first r) px) (< px (third r)) (<= (second r) py) (< py (fourth r))))
                                           (w-tab-rects control))
                              -1)))
                (w-put-u32 (+ lparam 8) (if (>= hit 0) 6 1))
                hit))
      (#x1328 (destructuring-bind (x1 y1 x2 y2) (w-get-rect lparam)                 ; ADJUSTRECT
                (w-put-rect lparam (if (/= wparam 0)
                                       (list (- x1 4) (- y1 (+ +w-tab-height+ 4)) (+ x2 4) (+ y2 4))
                                       (list (+ x1 4) (+ y1 +w-tab-height+ 4) (- x2 4) (- y2 4))))
                0))
      (#x1329 (prog1 (logior (or (w-tabs/width tabs) 0) (ash +w-tab-height+ 16))    ; SETITEMSIZE
                (setf (w-tabs/width tabs) (max 1 (ldb (byte 16 0) lparam)))
                (w-redraw-control control)))
      (#x132C 1)                                                                    ; GETROWCOUNT
      ((#x132F) (w-tabs/selection tabs))                                            ; GETCURFOCUS
      (#x1330 (w-tabs-message control #x130C wparam 0) 0)                           ; SETCURFOCUS
      ((#x1302 #x1303 #x130E) 0)                                                    ; GET/SETIMAGELIST, SETITEMEXTRA
      (t nil))))

;;; ---- tooltips (tooltips_class32)

(defun w-tips-of (control)
  "CONTROL's W-TIPS."
  (w-control/extra control))

(defun w-tool-screen-rect (tool)
  "TOOL's rectangle on the screen: its window's or control's with TTF_IDISHWND, else its rectangle in its window's
client area; NIL when that window is gone."
  (if (logtest (w-tool/flags tool) 1)
      (let ((control (w-control-of (w-tool/id tool))) (window (lookup-w-window (w-tool/id tool))))
        (cond (control (and (w-control-shown? control)
                            (multiple-value-bind (x y width height) (w-control-rect control)
                              (destructuring-bind (x1 y1 x2 y2) (w-client-rect (w-dialog/window (w-control/dialog control)))
                                (declare (ignore x2 y2))
                                (list (+ x1 x) (+ y1 y) (+ x1 x width) (+ y1 y height))))))
              ((and window (w-shown? window)) (w-window-rect window))
              (t nil)))
      (let ((origin (w-client-origin (w-tool/window tool))))
        (and origin (let ((r (w-tool/rect tool)))
                      (list (+ (first origin) (first r)) (+ (second origin) (second r))
                            (+ (first origin) (third r)) (+ (second origin) (fourth r))))))))

(defun w-tool-at (control x y)
  "CONTROL's tool under the screen point X, Y that tracks the mouse by itself (TTF_SUBCLASS), or NIL."
  (find-if (lambda (tool)
             (and (logtest (w-tool/flags tool) #x10) (not (logtest (w-tool/flags tool) #x20))
                  (let ((r (w-tool-screen-rect tool)))
                    (and r (<= (first r) x) (< x (third r)) (<= (second r) y) (< y (fourth r))))))
           (w-tips/tools (w-tips-of control))))

(defun w-tooltips-see (window message x y)
  "Mouse MESSAGE at X, Y of WINDOW's client area, under the GUI's lock (W-MESSAGE-FOR-INPUT): the tooltip controls of
WINDOW and of the windows it is inside get it as a message posted to them, the point on the screen."
  (when (or (= message #x200) (member message '(#x201 #x204 #x207)))
    (destructuring-bind (x1 y1 x2 y2) (w-client-rect window)
      (declare (ignore x2 y2))
      (let ((point (logior (ldb (byte 16 0) (+ x1 x)) (ash (ldb (byte 16 0) (+ y1 y)) 16)))
            (gui (w-window/gui window)))
        (dolist (w (cons window (w-ancestors window)))
          (let ((host (w-dialog-of (w-window/handle w))))
            (when host
              (dolist (c (w-dialog/controls host))
                (when (and (eq (w-control/kind c) :tooltip) (w-tips/active (w-tips-of c)))
                  ;; WM_MOUSEMOVE, the mouse message in WPARAM
                  (setf (w-gui/posted gui) (append (w-gui/posted gui) (list (list (w-control/handle c) #x200 message point)))))))))))))

(defun w-tip-text (control tool)
  "TOOL's text: its own, or asked of its window by TTN_GETDISPINFO."
  (if (eq (w-tool/text tool) :callback)
      (let* ((wide? (w-control/wide control)) (target (w-target-of (w-tool/window tool))) (text ""))
        (when target
          (w-control-notify control (if wide? -530 -520) 216
                    (lambda (block)
                      (w-put-u32 (+ block (if wide? 200 120)) (w-tool/flags tool))
                      (w-put-u64 (+ block (if wide? 208 128)) (w-tool/param tool)))
                    target (w-tool/id tool)
                    ;; lpszText, a string's address, else szText
                    (lambda (block)
                      (let ((pointer (w-u64 (+ block 24))))
                        (setq text (if (>= pointer #x10000) (w-text-at pointer wide?) (w-text-at (+ block 32) wide?)))))))
        text)
      (w-tool/text tool)))

(defun w-tip-show (control tool x y)
  "Show TOOL's tip of CONTROL at the screen point X, Y (below the mouse, or a tracking tip's place): its text, then
TTN_SHOW to its window, then the box drawn over the screen."
  (let ((tips (w-tips-of control)))
    (w-tip-hide control nil)
    (let ((text (w-tip-text control tool)) (target (w-target-of (w-tool/window tool))))
      (unless (string= text "")
        (when target (w-control-notify control -521 24 nil target (w-tool/id tool)))     ; TTN_SHOW
        (let* ((canvas (w-screen)) (width (+ 8 (* 8 (length text)))) (height 20)
               (left (max 0 (min x (- (canvas/width canvas) width)))) (top (max 0 (min y (- (canvas/height canvas) height)))))
          (setf (w-tips/shown tips) tool (w-tips/text tips) text (w-tips/rect tips) (list left top (+ left width) (+ top height)))
          (w-tips-redraw))))))

(defun w-tips-redraw ()
  "Draw every tip that shows again, after what was under it was painted."
  (maphash (lambda (handle control)
             (declare (ignore handle))
             (when (eq (w-control/kind control) :tooltip)
               (let* ((tips (w-tips-of control)) (rect (w-tips/rect tips)))
                 (when rect
                   (destructuring-bind (left top right bottom) rect
                     (let ((canvas (w-screen)))
                       (fill-rectangle canvas left top (- right left) (- bottom top) (w-color 255 255 225))
                       (w-draw-box canvas left top (- right left) (- bottom top) (w-color 0 0 0))
                       (draw-string canvas (+ left 4) (+ top 2) (w-tips/text tips)
                                    :foreground (w-color 0 0 0) :background (w-color 255 255 225))))))))
           *w-controls*))

(defun w-tip-hide (control tell?)
  "Take CONTROL's tip away, if one shows: TTN_POP to its window when TELL?, and what was under it painted again."
  (let* ((tips (w-tips-of control)) (tool (w-tips/shown tips)))
    (when tool
      (setf (w-tips/shown tips) nil (w-tips/text tips) "" (w-tips/rect tips) nil)
      (let ((target (w-target-of (w-tool/window tool))))
        (when (and tell? target) (w-control-notify control -522 24 nil target (w-tool/id tool))))   ; TTN_POP
      (w-recompose))))

(defun w-tips-mouse (control message x y)
  "The mouse MESSAGE at the screen point X, Y for the tooltip CONTROL: a tip shows for the tool under a moving
mouse and goes when it leaves or a button goes down."
  (let* ((tips (w-tips-of control)) (tool (and (= message #x200) (w-tool-at control x y))))
    (cond ((not (eq tool (w-tips/shown tips)))
           (unless (logtest (if (w-tips/shown tips) (w-tool/flags (w-tips/shown tips)) 0) #x20) ; a tracking tip stays
             (w-tip-hide control t))
           (when tool (w-tip-show control tool x (+ y 20))))
          ((and tool (/= message #x200)) (w-tip-hide control t)))))

(defun w-read-toolinfo (address wide?)
  "The tool the TOOLINFO at ADDRESS describes."
  (let* ((b (w-read address 64)) (text (u64 b 48)))
    (make-w-tool (u64 b 8) (u64 b 16) (little-endian-u32 b 4)
                 (list (w-s32 (little-endian-u32 b 24)) (w-s32 (little-endian-u32 b 28))
                       (w-s32 (little-endian-u32 b 32)) (w-s32 (little-endian-u32 b 36)))
                 (cond ((= text #xFFFFFFFFFFFFFFFF) :callback)
                       ((< text #x10000) "")
                       (t (w-text-at text wide?)))
                 (u64 b 56))))

(defun w-find-tool (control address)
  "CONTROL's tool the TOOLINFO at ADDRESS names (its window and ID), or NIL."
  (let ((b (w-read address 24)))
    (find-if (lambda (tool) (and (= (w-tool/window tool) (u64 b 8)) (= (w-tool/id tool) (u64 b 16))))
             (w-tips/tools (w-tips-of control)))))

(defun w-put-toolinfo (address tool wide?)
  "Write TOOL into the TOOLINFO at ADDRESS: flags, window, ID, rectangle, lParam and, into its buffer, the text."
  (w-put-u32 (+ address 4) (w-tool/flags tool))
  (w-put-u64 (+ address 8) (w-tool/window tool))
  (w-put-u64 (+ address 16) (w-tool/id tool))
  (w-put-rect (+ address 24) (w-tool/rect tool))
  (w-put-u64 (+ address 56) (w-tool/param tool))
  (let ((buffer (w-u64 (+ address 48))))
    (when (and (>= buffer #x10000) (/= buffer #xFFFFFFFFFFFFFFFF) (stringp (w-tool/text tool)))
      (w-control-text-out (w-tool/text tool) buffer 80 wide?))))

(defun w-tips-message (control message wparam lparam)
  "MESSAGE sent to the tooltip CONTROL (TTM_*, and the mouse messages posted to it): its result, or NIL."
  (let* ((tips (w-tips-of control))
         (wide? (member message '(#x432 #x433 #x434 #x435 #x436 #x438 #x439 #x43A #x43B))))
    (flet ((point () (values (w-s16 lparam) (w-s16 (ash lparam -16)))))
      (case message
        (#x200 (multiple-value-bind (x y) (point) (w-tips-mouse control (if (zerop wparam) #x200 wparam) x y)) 0) ; posted by W-TOOLTIPS-SEE
        (#x401 (setf (w-tips/active tips) (/= wparam 0))                               ; ACTIVATE
               (unless (w-tips/active tips) (w-tip-hide control t)) 0)
        ((#x403 #x413 #x414 #x41A #x420 #x421 #x423) 0)                                ; delays, colors, margins, titles
        ((#x404 #x432)                                                                 ; ADDTOOL
         (let ((tool (w-read-toolinfo lparam wide?)))
           (setf (w-tips/tools tips)
                 (append (remove-if (lambda (old) (and (= (w-tool/window old) (w-tool/window tool)) (= (w-tool/id old) (w-tool/id tool))))
                                    (w-tips/tools tips))
                         (list tool)))
           1))
        ((#x405 #x433)                                                                 ; DELTOOL
         (let ((tool (w-find-tool control lparam)))
           (when tool
             (when (eq tool (w-tips/shown tips)) (w-tip-hide control t))
             (setf (w-tips/tools tips) (remove tool (w-tips/tools tips))))
           0))
        ((#x406 #x434) (let ((tool (w-find-tool control lparam)))                      ; NEWTOOLRECT
                         (when tool (setf (w-tool/rect tool) (w-get-rect (+ lparam 24)))) 0))
        (#x407 (let ((b (w-read lparam 32)))                                           ; RELAYEVENT
                 (let ((origin (w-client-origin (u64 b 0))) (m (little-endian-u32 b 8)) (l (u64 b 24)))
                   (when (and origin (member m '(#x200 #x201 #x204 #x207)))
                     (w-tips-mouse control m (+ (first origin) (w-s16 l)) (+ (second origin) (w-s16 (ash l -16))))))
                 0))
        ((#x408 #x435) (let ((tool (w-find-tool control lparam)))                      ; GETTOOLINFO
                         (if tool (progn (w-put-toolinfo lparam tool wide?) 1) 0)))
        ((#x409 #x436) (let ((tool (w-find-tool control lparam)) (new (w-read-toolinfo lparam wide?))) ; SETTOOLINFO
                         (when tool
                           (setf (w-tool/flags tool) (w-tool/flags new) (w-tool/rect tool) (w-tool/rect new)
                                 (w-tool/text tool) (w-tool/text new) (w-tool/param tool) (w-tool/param new)))
                         0))
        ((#x40B #x438) (let ((tool (w-find-tool control lparam)))                      ; GETTEXT
                         (when tool
                           (w-control-text-out (w-tip-text control tool) (w-u64 (+ lparam 48)) (if (plusp wparam) wparam 80) wide?))
                         0))
        ((#x40C #x439) (let ((tool (w-find-tool control lparam)))                      ; UPDATETIPTEXT
                         (when tool
                           (setf (w-tool/text tool) (w-tool/text (w-read-toolinfo lparam wide?)))
                           (when (eq tool (w-tips/shown tips))
                             (destructuring-bind (x1 y1 x2 y2) (w-tips/rect tips)
                               (declare (ignore x2 y2))
                               (w-tip-show control tool x1 y1))))
                         0))
        (#x40D (length (w-tips/tools tips)))                                           ; GETTOOLCOUNT
        ((#x40E #x43A) (let ((tool (nth wparam (w-tips/tools tips))))                  ; ENUMTOOLS
                         (if tool (progn (w-put-toolinfo lparam tool wide?) 1) 0)))
        ((#x40F #x43B) (let ((tool (w-tips/shown tips)))                               ; GETCURRENTTOOL
                         (cond ((null tool) 0)
                               ((= lparam 0) 1)
                               (t (w-put-toolinfo lparam tool wide?) 1))))
        (#x411 (let ((tool (w-find-tool control lparam)))                              ; TRACKACTIVATE
                 (cond ((and (/= wparam 0) tool)
                        (w-tip-show control tool (car (w-tips/track tips)) (cdr (w-tips/track tips))))
                       ((= wparam 0) (w-tip-hide control t)))
                 0))
        (#x412 (multiple-value-bind (x y) (point)                                      ; TRACKPOSITION
                 (setf (w-tips/track tips) (cons x y))
                 (let ((tool (w-tips/shown tips)))
                   (when (and tool (logtest (w-tool/flags tool) #x20)) (w-tip-show control tool x y))))
               0)
        (#x418 -1)                                                                     ; SETMAXTIPWIDTH
        (#x41C (w-tip-hide control t) 0)                                               ; POP
        (#x41D 0)                                                                      ; UPDATE
        (#x422 (let ((tool (first (w-tips/tools tips))) (point (w-gui/point (current-w-gui)))) ; POPUP
                 (when tool (w-tip-show control tool (car point) (+ (cdr point) 20)))
                 0))
        (t nil)))))

;;; ---- for tests and the listener

(defun win32-tooltip ()
  "The tip showing on the screen, (text x y), or NIL."
  (some (lambda (control)
          (and (eq (w-control/kind control) :tooltip)
               (let ((tips (w-tips-of control)))
                 (and (w-tips/shown tips) (list (w-tips/text tips) (first (w-tips/rect tips)) (second (w-tips/rect tips)))))))
        (let ((controls '())) (maphash (lambda (handle control) (declare (ignore handle)) (push control controls)) *w-controls*) controls)))

(defun win32-common-state (handle)
  "The state of the common control HANDLE, for tests: a list view's items, (texts selected? focused?) each; a tree
view's rows in sight, (depth text expanded? selected?) each; a tab control's (selection texts)."
  (let ((control (w-control-of handle)))
    (when control
      (case (w-control/kind control)
        (:listview (map 'list (lambda (item)
                                (list (cons (w-lvitem/text item)
                                            (loop for k from 1 below (length (w-listview/columns (w-listview-of control)))
                                                  collect (w-lvitem-text item k)))
                                      (logtest (w-lvitem/state item) 2) (logtest (w-lvitem/state item) 1)))
                        (w-listview/items (w-listview-of control))))
        (:treeview (mapcar (lambda (item)
                             (list (w-tvitem-depth item) (w-tvitem/text item) (w-tvitem-expanded? item)
                                   (eq item (w-tree/selection (w-tree-of control)))))
                           (w-tree-visible control)))
        (:tab (list (w-tabs/selection (w-tabs-of control)) (map 'list #'car (w-tabs/items (w-tabs-of control)))))
        (t nil)))))

(defun win32-common-row (handle k)
  "The screen point in the middle of row K (from the top in sight) of the list view or tree view HANDLE, or of tab
K of the tab control HANDLE."
  (let ((control (w-control-of handle)))
    (multiple-value-bind (x y width) (w-control-rect control)
      (destructuring-bind (x1 y1 x2 y2) (w-client-rect (w-dialog/window (w-control/dialog control)))
        (declare (ignore x2 y2))
        (case (w-control/kind control)
          (:listview (list (+ x1 x 24) (+ y1 y (w-listview-rows-top control) (* k +w-row+) 8)))
          (:treeview (let ((item (nth (+ k (w-tree/top (w-tree-of control))) (w-tree-visible control))))
                       (list (+ x1 x 2 (* 16 (if item (w-tree-level control item) 0)) 8) (+ y1 y 2 (* k +w-row+) 8))))
          (:tab (destructuring-bind (a b c d) (nth k (w-tab-rects control))
                  (list (+ x1 x (floor (+ a c) 2)) (+ y1 y (floor (+ b d) 2)))))
          (t (list (+ x1 x (floor width 2)) (+ y1 y 8))))))))

(import '(win32-tooltip win32-common-state win32-common-row) "COMMON-LISP-USER")

;;; ---- the keyboard's state

(defun w-key-down? (vk)
  "Whether the virtual key VK is down, as the input events said; VK_LSHIFT and its kin are VK_SHIFT's."
  (member (case vk ((160 161) 16) ((162 163) 17) ((164 165) 18) (t vk)) (w-gui/keys (current-w-gui))))

(define-win32 w-get-key-state ("user32.dll" "GetKeyState" "GetAsyncKeyState") ((vk :int))
  "The state of the virtual key VK: bit 15 set while it is down (a negative SHORT)."
  (if (w-key-down? vk) #xFFFF8000 0))
