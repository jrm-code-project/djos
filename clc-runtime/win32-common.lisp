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
;;;; D160 added item images, label editing, virtual lists, owner drawing and custom drawing.  D161 adds a list view's
;;;; groups (report view), tiles and work areas, dragging items out of list and tree views (LVN_BEGINDRAG,
;;;; TVN_BEGINDRAG, LVM_CREATEDRAGIMAGE, TVGN_DROPHILITE), tooltips with links (TTF_PARSELINKS) and the SysLink
;;;; control (:LINK).

(in-package "DJOS-SYSTEM")

;;; ---- common to all four

(defun w-common? (control)
  "Whether CONTROL is a list view, tree view, tab control, tooltip or SysLink control (D161)."
  (member (w-control/kind control) '(:listview :treeview :tab :tooltip :link)))

(defstruct (w-listview (:conc-name w-listview/) (:constructor make-w-listview ()) (:copier nil))
  "A list view's columns, (text width format) each, its items (W-LVITEMs), the first item or row in sight, the
extended style; D160: the handles of its LVSIL_NORMAL, LVSIL_SMALL and LVSIL_STATE image lists, an LVS_OWNERDATA
list's count and the items made for its indices, LVS_LIST's column width, the view LVM_SETVIEW chose (NIL: its
style's), the EDIT control of a label being edited
and the item a click is to edit when its timer fires; D161: its groups, (id . header) each in order, whether group
view is on, the tile size (width . height) LVM_SETTILEVIEWINFO gave (NIL: the default), the work areas, (x1 y1 x2
y2) each, and where the left button went down on an item, (k x y), until a drag begins or the button comes up; D163:
its groups' LVGS_ states, (id . state) each, and the metrics LVM_SETGROUPMETRICS gave (a vector of LVGROUPMETRICS's
ten fields from Left to crFooter)."
  (columns (make-array 0 :adjustable t :fill-pointer t) :read-only t)
  (items (make-array 0 :adjustable t :fill-pointer t) :read-only t)
  (top 0)
  (extended 0)
  (images (make-array 3 :initial-element 0) :read-only t)
  (virtual-count 0)
  (virtual (make-hash-table) :read-only t)
  (list-width 112)
  (view nil)
  (edit nil)
  (pending nil)
  (groups '())
  (group-view nil)
  (tile-size nil)
  (work-areas '())
  (press nil)
  (group-states '())
  (group-metrics (make-array 10 :initial-element 0) :read-only t))

(defstruct (w-lvitem (:conc-name w-lvitem/) (:constructor make-w-lvitem (text param state)) (:copier nil))
  "A list view item: its texts, the item's first and its subitems' after it (:CALLBACK: asked for by
LVN_GETDISPINFO, D160), its LVIS_ state bits and lParam, its image (-1: asked for), the text the program gave
for it last and its group's ID (D161; I_GROUPIDNONE -2: none)."
  text
  (subitems '())                        ; (subitem . text) each
  param
  state
  (image 0)
  (shown nil)
  (group -2))

(defstruct (w-tree (:conc-name w-tree/) (:constructor make-w-tree ()) (:copier nil))
  "A tree view's top items (W-TVITEMs), its items by handle, the selected item, the first row in sight and the
next handle; D160: its TVSIL_NORMAL and TVSIL_STATE image lists' handles, the EDIT control of a label being edited
and the item a click is to edit when its timer fires; D161: the drop target (TVGN_DROPHILITE) and where the left
button went down on an item, (item x y), until a drag begins or the button comes up."
  (roots '())
  (items (make-hash-table) :read-only t)
  (selection nil)
  (top 0)
  (next #x10010)
  (images (make-array 3 :initial-element 0) :read-only t)
  (edit nil)
  (pending nil)
  (drop nil)
  (press nil))

(defstruct (w-tvitem (:conc-name w-tvitem/) (:constructor make-w-tvitem (handle parent text param state children-flag))
                     (:copier nil))
  "A tree view item: its handle, parent item (or NIL), text (:CALLBACK: asked for by TVN_GETDISPINFO, D160),
lParam, TVIS_ state bits (TVIS_EXPANDED #x20, the state image in bits 12-15), the cChildren it was given (1: a
button even without children), its children, its images (-1: asked for) and the text the program gave last."
  (handle nil :read-only t)
  parent text param state children-flag
  (children '())
  (image 0) (selected-image 0) (shown nil))

(defstruct (w-tabs (:conc-name w-tabs/) (:constructor make-w-tabs ()) (:copier nil))
  "A tab control's tabs, (text . param) each, the selected one (-1: none), a fixed tab width (NIL: by text); D160:
its image list's handle and its images' width, and the tabs' images by tab."
  (items (make-array 0 :adjustable t :fill-pointer t) :read-only t)
  (selection -1)
  (width nil)
  (image-list 0) (image-width 0)
  (images (make-hash-table :test 'eq) :read-only t))

(defstruct (w-tool (:conc-name w-tool/) (:constructor make-w-tool (window id flags rect text param)) (:copier nil))
  "A tooltip's tool: the window or control handle it belongs to, its ID (a handle with TTF_IDISHWND), its TTF_
flags, its rectangle in WINDOW's client coordinates, its text (:CALLBACK: asked for by TTN_GETDISPINFO) and
lParam."
  (window nil :read-only t) (id nil :read-only t) flags rect text param)

(defstruct (w-tips (:conc-name w-tips/) (:constructor make-w-tips ()) (:copier nil))
  "A tooltip control's tools, whether it is active, the tool whose tip shows (or NIL) with the tip's text, its lines
and its rectangle on the screen, and where a tracking tip goes; D160: its delays in milliseconds (initial, until it
goes, between tools), its widest line in pixels (-1: one line), the title and its icon (TTI_ or an icon), and the
tool waiting for the initial delay, (tool x y)."
  (tools '())
  (active t)
  (shown nil) (text "") (rect nil) (lines '())
  (track (cons 0 0))
  (initial 500) (autopop 5000) (reshow 100)
  (max-width -1)
  (title "") (icon 0)
  (pending nil)
  (links '()))                          ; D161: a TTF_PARSELINKS tip's links, as W-PARSE-LINKS gives them

(defstruct (w-link (:conc-name w-link/) (:constructor make-w-link (text links)) (:copier nil))
  "A SysLink control (D161): its text without the markup and its links, as W-PARSE-LINKS gives them, and the link
that has the focus."
  (text "" :read-only t) (links '() :read-only t) (focus 0))

(defun w-parse-links (markup)
  "MARKUP's text without its <a> tags, and its links, (start end id url) each: the characters START to END of the
text are an <a href=\"URL\" id=\"ID\">'s (\"\" for one missing)."
  (let ((text (make-string-output-stream)) (links '()) (at 0) (n (length markup)) (count 0) (open nil))
    (flet ((attribute (tag name)
             (let ((k (search (concatenate 'string name "=\"") tag :test #'char-equal)))
               (if k
                   (let* ((start (+ k (length name) 2)) (end (or (position #\" tag :start start) (length tag))))
                     (subseq tag start end))
                   ""))))
      (do () ((>= at n))
        (let ((c (char markup at)))
          (cond ((and (char= c #\<) (< (1+ at) n) (char-equal (char markup (1+ at)) #\a)
                      (< (+ at 2) n) (member (char markup (+ at 2)) '(#\> #\Space)))
                 (let* ((close (or (position #\> markup :start at) (1- n))) (tag (subseq markup at close)))
                   (setq open (list count (attribute tag "id") (attribute tag "href")) at (1+ close))))
                ((and open (< (+ at 3) n) (string-equal "</a>" markup :start2 at :end2 (+ at 4)))
                 (push (list (first open) count (second open) (third open)) links)
                 (setq open nil at (+ at 4)))
                (t (write-char c text) (incf count) (incf at))))))
    (values (get-output-stream-string text) (reverse links))))

(defun w-common-setup (control)
  "Give the new CONTROL its common control's state, if it is one."
  (setf (w-control/extra control)
        (case (w-control/kind control)
          (:listview (make-w-listview)) (:treeview (make-w-tree)) (:tab (make-w-tabs)) (:tooltip (make-w-tips))
          (:link (multiple-value-call #'make-w-link (w-parse-links (w-control/text control))))
          (t nil))))

(defun w-common-gone (control)
  "CONTROL is being destroyed: a tooltip's tip goes, a label's edit ends, its timers stop."
  (case (w-control/kind control)
    (:tooltip (w-tip-hide control nil))
    (:listview (setf (w-listview/edit (w-listview-of control)) nil))
    (:treeview (setf (w-tree/edit (w-tree-of control)) nil)))
  (w-control-kill-timer control nil))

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
FIELD (FACE behind a tab control's tabs), FOCUS? when it has the focus: once, each part on every rectangle of
*W-PIECES* (D160), the program called once for what it draws."
  (declare (ignore dialog))
  (case (w-control/kind control)
    (:listview (w-paint-listview control canvas x y width height ink field focus?))
    (:treeview (w-paint-tree control canvas x y width height ink field focus?))
    (:tab (w-paint-tabs control canvas x y width height ink face focus?))
    (:link (w-paint-link control canvas x y width height ink face))
    (t nil)))

(defun w-common-message (control message wparam lparam wide?)
  "MESSAGE sent to the common control CONTROL: its result, or NIL for the messages every control serves."
  (declare (ignore wide?))
  (case (w-control/kind control)
    (:listview (w-listview-message control message wparam lparam))
    (:treeview (w-tree-message control message wparam lparam))
    (:tab (w-tabs-message control message wparam lparam))
    (:tooltip (w-tips-message control message wparam lparam))
    (:link (w-link-message control message wparam lparam))
    (t nil)))

(defun w-common-press (dialog control px py)
  "The left button goes down on the common control CONTROL of DIALOG at PX, PY in its own pixels."
  (declare (ignore dialog))
  (case (w-control/kind control)
    (:listview (w-listview-press control px py))
    (:treeview (w-tree-press control px py))
    (:tab (w-tabs-press control px py))
    (:link (w-link-press control px py))))

(defun w-common-move (dialog control buttons px py)
  "The mouse moves to PX, PY of the common control CONTROL of DIALOG, BUTTONS (MK_) down: a list or tree view's
item the left button went down on and moved more than four pixels from begins a drag (D161: LVN_BEGINDRAG,
TVN_BEGINDRAG), the press over."
  (flet ((far? (press) (and press (logtest buttons 1)
                            (> (max (abs (- px (second press))) (abs (- py (third press)))) 4))))
    (case (w-control/kind control)
      (:listview
       (let* ((view (w-listview-of control)) (press (w-listview/press view)))
         (cond ((not (logtest buttons 1)) (setf (w-listview/press view) nil))
               ((far? press)
                (setf (w-listview/press view) nil (w-dialog/pressed dialog) nil)
                (w-listview-cancel-pending control)
                (let ((item (w-listview-item control (first press))))
                  (w-control-notify control -109 64                                ; LVN_BEGINDRAG
                                    (lambda (block)
                                      (w-put-u32 (+ block 24) (first press))
                                      (w-put-u32 (+ block 44) (ldb (byte 32 0) (second press)))
                                      (w-put-u32 (+ block 48) (ldb (byte 32 0) (third press)))
                                      (w-put-u64 (+ block 56) (if item (w-lvitem/param item) 0)))))))))
      (:treeview
       (let* ((tree (w-tree-of control)) (press (w-tree/press tree)))
         (cond ((not (logtest buttons 1)) (setf (w-tree/press tree) nil))
               ((far? press)
                (setf (w-tree/press tree) nil (w-dialog/pressed dialog) nil)
                (w-tree-cancel-pending control)
                (w-tree-notify control -407 -456 0 nil (first press) (rest press))))))))) ; TVN_BEGINDRAG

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
      (:treeview (let ((item (w-tree/selection extra))) (and item (w-tvitem-label item))))
      (:tab (w-tabs/selection extra))
      (:tooltip (and (w-tips/shown extra) (w-tips/text extra))))))

;;; ---- list views (SysListView32)

(defconstant +w-row+ 16 "The height in pixels of a row of a list view or tree view.")

(defun w-listview-of (control)
  "CONTROL's W-LISTVIEW."
  (w-control/extra control))

(defun w-listview-report? (control)
  "Whether CONTROL shows report view (LVS_REPORT, or LVM_SETVIEW's LV_VIEW_DETAILS)."
  (eq (w-listview-view control) :report))

(defun w-listview-header? (control)
  "Whether CONTROL shows a header: report view without LVS_NOCOLUMNHEADER."
  (and (w-listview-report? control) (not (w-style? control #x4000))))

(defun w-listview-rows-top (control)
  "Where CONTROL's first row starts, in its own pixels."
  (if (w-listview-header? control) 22 2))

(defun w-listview-rows (control)
  "The rows of cells CONTROL shows."
  (nth-value 1 (w-listview-grid control)))

(defun w-listview-count (control)
  "The number of CONTROL's items: an LVS_OWNERDATA list's count (D160)."
  (if (w-style? control #x1000)
      (w-listview/virtual-count (w-listview-of control))
      (length (w-listview/items (w-listview-of control)))))

(defun w-listview-item (control k)
  "CONTROL's item K, or NIL; an LVS_OWNERDATA list makes one for K the first time, its text and image asked for."
  (let ((view (w-listview-of control)))
    (cond ((not (and (integerp k) (< -1 k (w-listview-count control)))) nil)
          ((w-style? control #x1000)
           (or (gethash k (w-listview/virtual view))
               (setf (gethash k (w-listview/virtual view))
                     (let ((item (make-w-lvitem :callback 0 (if (logtest (w-listview/extended view) 4) #x1000 0))))
                       (setf (w-lvitem/image item) -1)
                       item))))
          (t (aref (w-listview/items view) k)))))

(defun w-lvitem-text (item subitem)
  "ITEM's text in the column SUBITEM as last known: a callback's last answer, else \"\"."
  (let ((text (if (zerop subitem) (w-lvitem/text item) (cdr (assoc subitem (w-lvitem/subitems item))))))
    (cond ((stringp text) text)
          ((and (eq text :callback) (zerop subitem)) (or (w-lvitem/shown item) ""))
          (t ""))))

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

(defun w-paint-group-header (canvas x1 y x2 header field &optional (state 0))
  "Draw a list view group's HEADER on CANVAS from X1 to X2 at Y: its text in blue and a line after it; a
collapsible group's (STATE's LVGS_COLLAPSIBLE, D163) with a chevron at its end, down when it is collapsed."
  (let ((blue (w-color 0 51 153)) (chevron? (logtest state 8)))
    (w-each-piece
     (lambda ()
       (w-draw-label canvas (+ x1 4) y (- x2 2) header nil blue field)
       (let ((after (+ x1 12 (* 8 (length header)))) (end (if chevron? (- x2 20) (- x2 4))))
         (when (< after end)
           (fill-rectangle canvas after (+ y 8) (- end after) 1 blue)))
       (when chevron?
         (w-draw-label canvas (- x2 14) y (- x2 2) (if (logtest state 1) "v" "^") nil blue field))))))

(defun w-listview-group-state (control id)
  "The LVGS_ state of CONTROL's group ID (D163): LVGS_COLLAPSED 1, LVGS_HIDDEN 2, LVGS_COLLAPSIBLE 8 and the rest."
  (or (cdr (assoc id (w-listview/group-states (w-listview-of control)))) 0))

(defun w-listview-set-group-state (control id state mask)
  "Set the bits MASK of CONTROL's group ID's state to STATE's."
  (let* ((view (w-listview-of control)) (old (w-listview-group-state control id)))
    (setf (w-listview/group-states view)
          (acons id (logior (logand old (lognot mask)) (logand state mask))
                 (remove id (w-listview/group-states view) :key #'car)))))

(defun w-listview-group-at (control px py)
  "The ID of the group whose header is at PX, PY of the grouped list view CONTROL, or NIL (D163)."
  (cond ((w-listview-grouped? control)
         (let ((row (floor (- py (w-listview-rows-top control)) +w-row+)))
           (when (and (>= py (w-listview-rows-top control)) (< row (w-listview-rows control)))
             (let ((line (nth (+ (w-listview/top (w-listview-of control)) row) (w-listview-lines control))))
               (and (consp line) (second line))))))
        ((w-listview-icon-groups? control)
         (dolist (place (w-listview-group-layout control) nil)
           (let ((entry (first place)))
             (when (consp entry)
               (let ((rect (w-listview-group-place control entry)))
                 (when (and rect (<= (first rect) px) (< px (third rect)) (<= (second rect) py) (< py (fourth rect)))
                   (return (second entry))))))))
        (t nil)))

(defun w-paint-listview (control canvas x y width height ink field focus?)
  "Draw the list view CONTROL: NM_CUSTOMDRAW's stages to its parent around it (D160) and, for an LVS_OWNERDATA
list, LVN_ODCACHEHINT first; its items as its view shows them."
  (let* ((view (w-listview-of control))
         (count (w-listview-count control)) (first (w-listview-first control))
         (last (min count (+ first (w-listview-page control))))
         (rows-top (w-listview-rows-top control)) (gray (w-color 192 192 192))
         (report? (eq (w-listview-view control) :report))
         (grid? (and report? (logtest (w-listview/extended view) 1)))
         (dc (and *w-painting* (w-control-dc control)))
         (whole (list 0 0 (w-control/width control) (w-control/height control)))
         (colors (cons (w-pixel-colorref ink) (w-pixel-colorref field))))
    (unwind-protect
         (let ((answer (if dc (w-custom-draw control 1 dc whole 0 0 0 colors) 0)))
           (when (and dc (w-style? control #x1000) (< first last))
             (w-control-notify control -113 32 (lambda (block)                       ; LVN_ODCACHEHINT
                                                 (w-put-u32 (+ block 24) first) (w-put-u32 (+ block 28) (1- last)))))
           (multiple-value-bind (lefts columns) (w-listview-columns-x control)
             (w-each-piece
              (lambda ()
                (fill-rectangle canvas x y width height field)
                (when (w-listview-header? control)
                  (fill-rectangle canvas (+ x 2) (+ y 2) (- width 4) 20 gray)
                  (mapc (lambda (left column)
                          (w-draw-bevel canvas (+ x left) (+ y 2) (second column) 20 t)
                          (w-draw-label canvas (+ x left 4) (+ y 4) (min (+ x width -2) (+ x left (second column) -2))
                                        (first column) nil ink gray))
                        lefts columns))))
             (unless (logtest answer 4)                                               ; CDRF_SKIPDEFAULT
               (if (w-listview-grouped? control)
                   ;; D161: a header before each group's items
                   (loop for line in (nthcdr (w-listview/top view) (w-listview-lines control))
                         for row below (w-listview-page control)
                         do (if (integerp line)
                                (w-paint-lvitem control canvas x y line ink field focus? dc answer)
                                (w-paint-group-header canvas (+ x 2) (+ y rows-top (* row +w-row+)) (+ x width -2) (third line) field
                                                      (w-listview-group-state control (second line)))))
                   (if (w-listview-icon-groups? control)
                       ;; D162: the icon views in groups, a header across the view above each
                       (dolist (place (w-listview-group-layout control))
                         (let* ((entry (first place)) (rect (w-listview-group-place control entry)))
                           (when rect
                             (if (integerp entry)
                                 (w-paint-lvitem control canvas x y entry ink field focus? dc answer)
                                 (w-paint-group-header canvas (+ x (first rect)) (+ y (second rect) 2)
                                                       (+ x (third rect)) (third entry) field
                                                       (w-listview-group-state control (second entry)))))))
                       (do ((k first (1+ k))) ((>= k last))
                         (w-paint-lvitem control canvas x y k ink field focus? dc answer)))))
             (w-each-piece
              (lambda ()
                (when grid?
                  (dotimes (row (w-listview-rows control))
                    (fill-rectangle canvas (+ x 2) (+ y rows-top (* (1+ row) +w-row+) -1) (- width 4) 1 gray))
                  (mapc (lambda (left column)
                          (fill-rectangle canvas (+ x left (second column) -1) (+ y rows-top) 1 (- height rows-top 2) gray))
                        lefts columns))
                (w-draw-bevel canvas x y width height nil))))
           (when (and dc (logtest answer #x10))                                       ; CDRF_NOTIFYPOSTPAINT
             (w-custom-draw control 2 dc whole 0 0 0 colors)))
      (when dc (w-forget-dc dc)))))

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
      (dolist (j (w-listview-indices control)) (w-listview-set-state control j state mask))
      (let ((item (w-listview-item control k)))
        (when item
          (let ((taken (logand mask state (logior 1 (if (w-style? control 4) 2 0)))))
            (unless (zerop taken)
              (dolist (j (w-listview-indices control))
                (let ((other (w-listview-item control j)))
                  (when (and (/= j k) (logtest (w-lvitem/state other) taken))
                    (w-listview-changed control j (w-lvitem/state other) (logandc2 (w-lvitem/state other) taken)))))))
          (let* ((old (w-lvitem/state item)) (new (logior (logandc2 old mask) (logand state mask))))
            (unless (= old new) (w-listview-changed control k old new)))
          (w-redraw-control control)))))

(defun w-listview-next (control start flags)
  "The first item after START with the state FLAGS asks for (LVNI_FOCUSED 1, LVNI_SELECTED 2; 0: any), or -1."
  (let ((wanted (logand flags 3)) (count (w-listview-count control)))
    (if (zerop wanted)
        (if (< (1+ start) count) (max 0 (1+ start)) -1)
        (or (find-if (lambda (k) (and (> k start) (= (logand (w-lvitem/state (w-listview-item control k)) wanted) wanted)))
                     (w-listview-indices control))
            -1))))

(defun w-listview-ensure-visible (control k)
  "Scroll CONTROL so that item K shows."
  (let ((view (w-listview-of control)))
    (multiple-value-bind (across down) (w-listview-grid control)
      (case (w-listview-view control)
        (:report (let ((k (if (w-listview-grouped? control) (or (position k (w-listview-lines control)) 0) k)))
                   (cond ((< k (w-listview/top view)) (setf (w-listview/top view) (max 0 k)))
                         ((>= k (+ (w-listview/top view) down)) (setf (w-listview/top view) (max 0 (- k down -1)))))))
        (t (cond
             ((w-listview-icon-groups? control)
              ;; D162: the row of K's place among the rows' tops
              (multiple-value-bind (places tops) (w-listview-group-layout control)
                (let ((place (assoc k places)))
                  (when place
                    (let ((row (position (third place) tops)) (old (w-listview/top view)))
                      (setf (w-listview/top view) (min old row))
                      (do () ((or (w-listview-group-place control k) (>= (w-listview/top view) row)))
                        (incf (w-listview/top view))))))))
             ((w-listview-down-columns? control)
              (let ((column (floor k down)) (first (floor (w-listview/top view) down)))
                (cond ((< column first) (setf (w-listview/top view) (* column down)))
                      ((>= column (+ first across)) (setf (w-listview/top view) (* down (- column across -1)))))))
             (t (let ((row (floor k across)))
             (cond ((< row (w-listview/top view)) (setf (w-listview/top view) row))
                   ((>= row (+ (w-listview/top view) down)) (setf (w-listview/top view) (- row down -1))))))))))))

(defun w-listview-choose (control k)
  "Make item K the only selected item and the focused one, in sight."
  (dolist (j (w-listview-selected control))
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
  (if (eq (w-listview-view control) :report)
      (let ((row (floor (- py (w-listview-rows-top control)) +w-row+)))
        (if (and (>= py (w-listview-rows-top control)) (< row (w-listview-rows control)))
            (let ((k (w-listview-line-item control (+ (w-listview/top (w-listview-of control)) row))))
              (if (and k (< k (w-listview-count control)))
                  (values k (or (w-listview-column-at control px) 0))
                  -1))
            -1))
      (let* ((first (w-listview-first control))
             (ks (if (w-listview-icon-groups? control)
                     (w-listview-shown control)
                     (loop for k from first below (min (w-listview-count control) (+ first (w-listview-page control))) collect k))))
        (or (loop for k in ks
                  do (destructuring-bind (x1 y1 x2 y2) (w-listview-item-rect control k)
                       (when (and (<= x1 px) (< px x2) (<= y1 py) (< py y2)) (return (values k 0)))))
            -1))))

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
  "The left button goes down at PX, PY of the list view CONTROL: a header click (LVN_COLUMNCLICK), else on a
checkbox its item's check changes (D160), else the item there chosen (with Ctrl, an LVS_SINGLESEL-less one toggled)
or, on no item, none selected; then NM_CLICK.  A press on the focused, selected item of an LVS_EDITLABELS list view
edits its label half a second later, unless a double click comes first.  A press on a collapsible group's header
opens or closes the group (D163)."
  (if (and (w-listview-header? control) (< py 22))
      (let ((column (w-listview-column-at control px)))
        (when column
          (w-control-notify control -108 64 (lambda (block)                      ; LVN_COLUMNCLICK
                                      (w-put-u32 (+ block 24) #xFFFFFFFF)
                                      (w-put-u32 (+ block 28) column)))))
      (let* ((group (w-listview-group-at control px py))
             (k (w-listview-at control px py))
             (item (and (>= k 0) (w-listview-item control k)))
             (ctrl? (and (not (w-style? control 4)) (member 17 (w-gui/keys (current-w-gui)))))
             (again? (and item (= (logand (w-lvitem/state item) 3) 3))))
        (w-listview-cancel-pending control)
        (setf (w-listview/press (w-listview-of control)) (and item (list k px py)))   ; a drag may begin (D161)
        (cond ((and group (logtest (w-listview-group-state control group) 8))
               ;; D163: a collapsible group's header opens or closes it
               (w-listview-set-group-state control group (logxor (w-listview-group-state control group) 1) 1)
               (setf (w-listview/top (w-listview-of control)) 0)
               (w-redraw-control control))
              ((and item (eq (w-listview-part control k px py) :state) (w-listview-checkboxes? control))
               (w-listview-toggle-check control k))
              ((and item ctrl?)
               (w-listview-set-state control k (logxor (w-lvitem/state item) 2) 2)
               (w-listview-set-state control k 1 1))
              (item (w-listview-choose control k)
                    (when (and again? (w-style? control #x200) (eq (w-listview-part control k px py) :label))   ; LVS_EDITLABELS
                      (setf (w-listview/pending (w-listview-of control)) k)
                      (w-control-set-timer control 7 500)))
              ((not ctrl?) (w-listview-set-state control -1 0 2)))
        (w-listview-activate control -2 k px py))))                     ; NM_CLICK

(defun w-listview-double (control px py)
  "A double click at PX, PY of the list view CONTROL: NM_DBLCLK, and LVN_ITEMACTIVATE on an item."
  (w-listview-cancel-pending control)
  (let ((k (w-listview-at control px py)))
    (w-listview-activate control -3 k px py)
    (when (>= k 0) (w-listview-activate control -114 k px py))))

(defun w-listview-key (control vk)
  "The key VK in the list view CONTROL: LVN_KEYDOWN, then the arrows, Home, End and the page keys move the
selection as its view lays the items out, Space checks or unchecks a checkbox, F2 edits the focused item's label
(LVS_EDITLABELS), and Enter activates the focused item."
  (w-control-notify control -155 32 (lambda (block) (w-put-u16 (+ block 24) vk)))    ; LVN_KEYDOWN
  (multiple-value-bind (across down) (w-listview-grid control)
    (let* ((n (w-listview-count control)) (focus (w-listview-next control -1 1)) (page (w-listview-page control))
           (kind (if (and (w-listview-down-columns? control) (not (eq (w-listview-view control) :list)))
                     :list
                     (w-listview-view control)))
           (k (case vk
                (38 (case kind (:report (1- focus)) (:list (1- focus)) (t (- focus across))))
                (40 (case kind (:report (1+ focus)) (:list (1+ focus)) (t (+ focus across))))
                (37 (case kind (:report (1- focus)) (:list (- focus down)) (t (1- focus))))
                (39 (case kind (:report (1+ focus)) (:list (+ focus down)) (t (1+ focus))))
                (36 0) (35 (1- n))
                (33 (- focus page)) (34 (+ focus page)) (t nil))))
      (cond ((and k (plusp n)) (w-listview-choose control (if (< focus 0) 0 (max 0 (min (1- n) k)))))
            ((and (= vk 32) (>= focus 0) (w-listview-checkboxes? control)) (w-listview-toggle-check control focus))
            ((and (= vk 113) (>= focus 0) (w-style? control #x200)) (w-label-edit-begin control focus))
            ((and (= vk 13) (>= focus 0)) (w-listview-activate control -114 focus 0 0))))))

(defun w-read-lvitem (address)
  "The LVITEM at ADDRESS: mask, item, subitem, state, state mask, text address (:CALLBACK for LPSTR_TEXTCALLBACK),
text size, lParam and image."
  (let ((b (w-read address 48)))
    (values (little-endian-u32 b 0) (w-s32 (little-endian-u32 b 4)) (w-s32 (little-endian-u32 b 8))
            (little-endian-u32 b 12) (little-endian-u32 b 16)
            (if (= (u64 b 24) #xFFFFFFFFFFFFFFFF) :callback (u64 b 24))
            (w-s32 (little-endian-u32 b 32)) (u64 b 40) (w-s32 (little-endian-u32 b 36)))))

(defun w-listview-insert (control address wide?)
  "Insert the item the LVITEM at ADDRESS describes, sorted under LVS_SORTASCENDING or LVS_SORTDESCENDING; its
index (-1 for an LVS_OWNERDATA list, whose items are its count)."
  (multiple-value-bind (mask k subitem state state-mask text size param image) (w-read-lvitem address)
    (declare (ignore subitem size))
    (if (w-style? control #x1000)
        -1
        (let* ((items (w-listview/items (w-listview-of control)))
               (string (cond ((not (logtest mask 1)) "") ((eq text :callback) :callback) (t (w-text-at text wide?))))
               (key (if (stringp string) string ""))
               (item (make-w-lvitem string (if (logtest mask 4) param 0) (if (logtest mask 8) (logand state state-mask) 0)))
               (at (cond ((w-style? control #x10) (or (position-if (lambda (i) (string-lessp key (w-lvitem-text i 0))) items) (length items)))
                         ((w-style? control #x20) (or (position-if (lambda (i) (string-greaterp key (w-lvitem-text i 0))) items) (length items)))
                         (t (max 0 (min k (length items)))))))
          (when (logtest mask 2) (setf (w-lvitem/image item) image))
          (when (logtest mask #x100) (setf (w-lvitem/group item) (w-s32 (w-u32 (+ address 52)))))  ; LVIF_GROUPID
          (when (and (w-listview-checkboxes? control) (zerop (ldb (byte 4 12) (w-lvitem/state item))))
            (setf (w-lvitem/state item) (logior (w-lvitem/state item) #x1000)))
          (w-vector-insert items at item)
          (w-redraw-control control)
          at))))

(defun w-listview-get (control address wide?)
  "Fill in the LVITEM at ADDRESS as its mask asks: the text of its subitem, the state, lParam, the image."
  (multiple-value-bind (mask k subitem state state-mask text size) (w-read-lvitem address)
    (declare (ignore state))
    (let ((item (w-listview-item control k)))
      (when item
        (when (and (logtest mask 1) (integerp text)) (w-control-text-out (w-lvitem-text item subitem) text size wide?))
        (when (logtest mask 8) (w-put-u32 (+ address 12) (logand (w-lvitem/state item) state-mask)))
        (when (logtest mask 4) (w-put-u64 (+ address 40) (w-lvitem/param item)))
        (when (logtest mask 2) (w-put-u32 (+ address 36) (ldb (byte 32 0) (w-lvitem/image item))))
        (when (logtest mask #x100) (w-put-u32 (+ address 52) (ldb (byte 32 0) (w-lvitem/group item))))
        1))))

(defun w-listview-set (control address wide?)
  "Change the item the LVITEM at ADDRESS names as its mask says: a subitem's text, the state, lParam, the image."
  (multiple-value-bind (mask k subitem state state-mask text size param image) (w-read-lvitem address)
    (declare (ignore size))
    (let ((item (w-listview-item control k)))
      (when item
        (when (logtest mask 1) (w-lvitem-set-text item subitem (if (eq text :callback) :callback (w-text-at text wide?))))
        (when (logtest mask 4) (setf (w-lvitem/param item) param))
        (when (logtest mask 2) (setf (w-lvitem/image item) image))
        (when (logtest mask #x100) (setf (w-lvitem/group item) (w-s32 (w-u32 (+ address 52)))))
        (when (logtest mask 8) (w-listview-set-state control k state state-mask))
        (w-redraw-control control)
        1))))

(defun w-listview-delete (control k)
  "Delete item K, telling CONTROL's parent first (LVN_DELETEITEM)."
  (let ((item (and (not (w-style? control #x1000)) (w-listview-item control k))))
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
         (wide? (member message '(#x104B #x104C #x104D #x1053 #x1061 #x105F #x1060 #x1073 #x1074 #x1076 #x1057))))
    (case message
      (#x1004 (w-listview-count control))                                         ; GETITEMCOUNT
      ((#x1005 #x104B) (or (w-listview-get control lparam wide?) 0))              ; GETITEM
      ((#x1006 #x104C) (or (w-listview-set control lparam wide?) 0))              ; SETITEM
      ((#x1007 #x104D) (w-listview-insert control lparam wide?))                  ; INSERTITEM
      (#x1008 (or (w-listview-delete control k) 0))                               ; DELETEITEM
      (#x1009 (w-control-notify control -104 64)                                  ; DELETEALLITEMS
              (w-label-edit-end control nil nil)
              (setf (fill-pointer (w-listview/items view)) 0 (w-listview/top view) 0 (w-listview/virtual-count view) 0)
              (clrhash (w-listview/virtual view))
              (w-redraw-control control) 1)
      (#x100C (w-listview-next control k lparam))                                 ; GETNEXTITEM
      ((#x100D #x1053)                                                            ; FINDITEM
       (let* ((b (w-read lparam 24)) (flags (little-endian-u32 b 0))
              (text (and (logtest flags 2) (w-text-at (u64 b 8) wide?))))
         (or (find-if (lambda (j)
                        (let ((item (w-listview-item control j)))
                          (if (logtest flags 1)
                              (= (w-lvitem/param item) (u64 b 16))
                              (let ((name (w-lvitem-text item 0)))
                                (if (logtest flags 8)
                                    (and (<= (length text) (length name)) (string-equal text name :end2 (length text)))
                                    (string-equal text name))))))
                      (remove-if (lambda (j) (<= j k)) (w-listview-indices control)))
             -1)))
      (#x1013 (w-listview-ensure-visible control k) (w-redraw-control control) 1) ; ENSUREVISIBLE
      ((#x1014 #x1015 #x1016) (w-redraw-control control) 1)                       ; SCROLL, REDRAWITEMS, ARRANGE
      (#x102F (when (w-style? control #x1000)                                     ; SETITEMCOUNT
                (setf (w-listview/virtual-count view) (max 0 k))
                (maphash (lambda (j item) (declare (ignore item)) (when (>= j k) (remhash j (w-listview/virtual view))))
                         (w-listview/virtual view))
                (setf (w-listview/top view) (max 0 (min (w-listview/top view) (1- k))))
                (w-redraw-control control))
              1)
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
      (#x101D (cond ((eq (w-listview-view control) :list) (w-listview/list-width view)) ; GETCOLUMNWIDTH
                    ((< -1 k (length columns)) (second (aref columns k)))
                    (t 0)))
      (#x101E (cond ((eq (w-listview-view control) :list)                         ; SETCOLUMNWIDTH: LVS_LIST's columns
                     (setf (w-listview/list-width view) (max 8 (w-s32 (ldb (byte 32 0) lparam))))
                     (w-redraw-control control) 1)
                    ((< -1 k (length columns))                                    ; (-1, -2: to fit)
                     (let* ((column (aref columns k)) (asked (w-s32 (ldb (byte 32 0) lparam)))
                            (fit (+ 12 (* 8 (reduce #'max (w-listview-indices control)
                                                    :key (lambda (j) (length (w-lvitem-text (w-listview-item control j) k)))
                                                    :initial-value (if (= asked -2) (length (first column)) 0))))))
                       (setf (aref columns k) (list (first column) (if (< asked 0) fit asked) (third column)))
                       (w-redraw-control control)
                       1))
                    (t 0)))
      (#x101F 0)                                                                  ; GETHEADER
      (#x1002 (if (< -1 k 3) (aref (w-listview/images view) k) 0))               ; GETIMAGELIST
      (#x1003 (if (< -1 k 3)                                                      ; SETIMAGELIST
                  (prog1 (aref (w-listview/images view) k)
                    (setf (aref (w-listview/images view) k) lparam)
                    (w-redraw-control control))
                  0))
      (#x1027 (w-listview-first control))                                         ; GETTOPINDEX
      (#x1028 (w-listview-page control))                                          ; GETCOUNTPERPAGE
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
                               (w-lvitem-set-text item (w-s32 (little-endian-u32 b 8))
                                                  (if (= (u64 b 24) #xFFFFFFFFFFFFFFFF) :callback (w-text-at (u64 b 24) wide?)))
                               (w-redraw-control control) 1)
                             0)))
      (#x1030 (w-listview-sort control lparam wparam))                            ; SORTITEMS
      (#x1032 (length (w-listview-selected control)))                             ; GETSELECTEDCOUNT
      (#x1036 (prog1 (w-listview/extended view)                                   ; SETEXTENDEDLISTVIEWSTYLE
                (let ((mask (if (zerop wparam) #xFFFFFFFF wparam)) (checkboxes? (w-listview-checkboxes? control)))
                  (setf (w-listview/extended view) (logior (logandc2 (w-listview/extended view) mask) (logand lparam mask)))
                  ;; LVS_EX_CHECKBOXES: every item unchecked (state image 1)
                  (when (and (not checkboxes?) (w-listview-checkboxes? control))
                    (dolist (j (w-listview-indices control))
                      (let ((item (w-listview-item control j)))
                        (when (zerop (ldb (byte 4 12) (w-lvitem/state item)))
                          (setf (w-lvitem/state item) (logior (w-lvitem/state item) #x1000)))))))
                (w-redraw-control control)))
      (#x1037 (w-listview/extended view))                                         ; GETEXTENDEDLISTVIEWSTYLE
      ((#x1001 #x1024 #x1026) 1)                                                  ; SETBKCOLOR, SETTEXTCOLOR, SETTEXTBKCOLOR
      ((#x1000 #x1025) #xFFFFFF) (#x1023 0)                                       ; GETBKCOLOR, GETTEXTBKCOLOR, GETTEXTCOLOR
      (#x100E (let ((rect (and (w-listview-item control k) (w-listview-item-rect control k)))) ; GETITEMRECT
                (if rect (progn (w-put-rect lparam rect) 1) 0)))
      (#x1010 (let ((rect (and (w-listview-item control k) (w-listview-item-rect control k)))) ; GETITEMPOSITION
                (if rect (progn (w-put-u32 lparam (first rect)) (w-put-u32 (+ lparam 4) (second rect)) 1) 0)))
      ((#x1011 #x1057) (* 8 (length (w-text-at lparam wide?))))                   ; GETSTRINGWIDTH
      ((#x1012 #x1039)                                                            ; HITTEST, SUBITEMHITTEST
       (let* ((b (w-read lparam 20)) (px (w-s32 (little-endian-u32 b 0))) (py (w-s32 (little-endian-u32 b 4))))
         (multiple-value-bind (hit column) (w-listview-at control px py)
           (w-put-u32 (+ lparam 8) (if (>= hit 0)
                                       (case (w-listview-part control hit px py) (:state 8) (:image 2) (t 4)) ; LVHT_ONITEMSTATEICON, ICON, LABEL
                                       1))                                        ; LVHT_NOWHERE
           (w-put-u32 (+ lparam 12) (ldb (byte 32 0) hit))
           (w-put-u32 (+ lparam 16) (if (>= hit 0) column 0))
           hit)))
      ((#x1017 #x1076) (if (< k 0)                                                ; EDITLABEL
                           (progn (w-label-edit-end control nil t) 0)
                           (if (w-listview-item control k) (w-label-edit-begin control k) 0)))
      (#x1018 (let ((edit (w-listview/edit view))) (if edit (w-control/handle edit) 0))) ; GETEDITCONTROL
      (#x10B3 (w-label-edit-end control nil t) 0)                                 ; CANCELEDITLABEL
      (#x108E (if (<= 0 k 4)                                                      ; SETVIEW (D161: LV_VIEW_TILE)
                  (progn (setf (w-listview/view view) k (w-listview/top view) 0)
                         (w-redraw-control control) 1)
                  -1))
      (#x108F (or (w-listview/view view) (logand (w-control/style control) 3)))   ; GETVIEW
      (#x113 (when (= wparam 7) (w-listview-edit-timer control)) 0)               ; WM_TIMER: a click's label edit
      (t (w-listview-message-d161 control message wparam lparam)))))

(defun w-listview-message-d161 (control message wparam lparam)
  "MESSAGE sent to the list view CONTROL for its groups, tiles, work areas and drag image (D161): its result, or
NIL."
  (let* ((view (w-listview-of control)) (groups (w-listview/groups view)) (k (w-s32 (ldb (byte 32 0) wparam))))
    (flet ((changed (value) (w-redraw-control control) value))
      (case message
        (#x109D (let ((on (/= wparam 0)))                                           ; ENABLEGROUPVIEW
                  (if (eq on (w-listview/group-view view))
                      0
                      (progn (setf (w-listview/group-view view) on (w-listview/top view) 0) (changed 1)))))
        (#x10AF (if (w-listview/group-view view) 1 0))                              ; ISGROUPVIEWENABLED
        (#x1091 (let* ((b (w-read lparam 48)) (mask (little-endian-u32 b 4))        ; INSERTGROUP
                       (id (w-s32 (little-endian-u32 b 36))))
                  (if (or (not (logtest mask #x10)) (assoc id groups))
                      -1
                      (let ((at (if (< k 0) (length groups) (min k (length groups)))))
                        (setf (w-listview/groups view)
                              (append (subseq groups 0 at)
                                      (list (cons id (if (logtest mask 1) (w-text-at (u64 b 8) t) "")))
                                      (nthcdr at groups)))
                        (setf (w-listview/group-states view) (remove id (w-listview/group-states view) :key #'car))
                        (when (logtest mask 4)                                          ; LVGF_STATE (D163)
                          (w-listview-set-group-state control id (little-endian-u32 b 44) (little-endian-u32 b 40)))
                        (changed at)))))
        (#x1098 (length groups))                                                    ; GETGROUPCOUNT
        (#x10A1 (if (assoc k groups) 1 0))                                          ; HASGROUP
        (#x1095 (let ((group (assoc k groups)) (b (w-read lparam 48)))              ; GETGROUPINFO
                  (cond ((null group) -1)
                        (t (when (logtest (little-endian-u32 b 4) 1)
                             (w-control-text-out (cdr group) (u64 b 8) (w-s32 (little-endian-u32 b 16)) t))
                           (when (logtest (little-endian-u32 b 4) #x10) (w-put-u32 (+ lparam 36) (ldb (byte 32 0) k)))
                           (when (logtest (little-endian-u32 b 4) 4)                    ; LVGF_STATE (D163)
                             (w-put-u32 (+ lparam 44) (logand (w-listview-group-state control k) (little-endian-u32 b 40))))
                           k))))
        (#x1093 (let ((group (assoc k groups)) (b (w-read lparam 48)))              ; SETGROUPINFO
                  (cond ((null group) -1)
                        (t (when (logtest (little-endian-u32 b 4) 1) (setf (cdr group) (w-text-at (u64 b 8) t)))
                           (when (logtest (little-endian-u32 b 4) 4)                    ; LVGF_STATE (D163)
                             (w-listview-set-group-state control k (little-endian-u32 b 44) (little-endian-u32 b 40))
                             (setf (w-listview/top view) 0))
                           (changed k)))))
        (#x105C (logand (w-listview-group-state control k) (ldb (byte 32 0) lparam)))   ; GETGROUPSTATE (D163)
        (#x109B (let ((mask (w-u32 (+ lparam 4))) (metrics (w-listview/group-metrics view)))  ; SETGROUPMETRICS
                  (dotimes (j 10)
                    (when (logtest mask (cond ((< j 4) 1) ((< j 8) 2) (t 4)))           ; LVGMF_BORDERSIZE, BORDERCOLOR, TEXTCOLOR
                      (setf (aref metrics j) (w-u32 (+ lparam 8 (* 4 j))))))
                  (changed 0)))
        (#x109C (let ((mask (w-u32 (+ lparam 4))) (metrics (w-listview/group-metrics view)))  ; GETGROUPMETRICS
                  (dotimes (j 10 0)
                    (when (logtest mask (cond ((< j 4) 1) ((< j 8) 2) (t 4)))
                      (w-put-u32 (+ lparam 8 (* 4 j)) (aref metrics j))))))
        (#x1096 (let ((at (position k groups :key #'car)))                          ; REMOVEGROUP
                  (if at (progn (setf (w-listview/groups view) (remove k groups :key #'car)) (changed at)) -1)))
        (#x10A0 (setf (w-listview/groups view) '()) (changed 0))                    ; REMOVEALLGROUPS
        (#x109A (let ((item (w-listview-item control k)))                           ; MOVEITEMTOGROUP
                  (when item (setf (w-lvitem/group item) (w-s32 (ldb (byte 32 0) lparam))))
                  (changed 0)))
        (#x10A2 (let ((b (w-read lparam 24)))                                       ; SETTILEVIEWINFO
                  (when (logtest (little-endian-u32 b 4) 1)                         ; LVTVIM_TILESIZE
                    (setf (w-listview/tile-size view)
                          (cons (w-s32 (little-endian-u32 b 12)) (w-s32 (little-endian-u32 b 16)))))
                  (changed 1)))
        (#x10A3 (multiple-value-bind (width height) (w-listview-cell control)       ; GETTILEVIEWINFO
                  (when (logtest (w-u32 (+ lparam 4)) 1)
                    (w-put-u32 (+ lparam 12) width) (w-put-u32 (+ lparam 16) height))
                  1))
        (#x10A4 1)                                                                  ; SETTILEINFO
        (#x10A5 (w-put-u32 (+ lparam 8) 0) 1)                                       ; GETTILEINFO: no columns
        (#x1041 (setf (w-listview/work-areas view)                                  ; SETWORKAREAS
                      (loop for j below (max 0 (min k 64)) collect (w-get-rect (+ lparam (* 16 j)))))
                (changed 0))
        (#x1046 (loop for area in (w-listview/work-areas view) for j below (max 0 k)  ; GETWORKAREAS
                      do (w-put-rect (+ lparam (* 16 j)) area))
                0)
        (#x1049 (w-put-u32 lparam (length (w-listview/work-areas view))) 0)        ; GETNUMBEROFWORKAREAS
        (#x1021 (w-listview-drag-image control k lparam))                           ; CREATEDRAGIMAGE
        (t nil)))))

(defun w-listview-drag-image (control k point)
  "LVM_CREATEDRAGIMAGE: a new image list holding item K of CONTROL as it is drawn, its image and its label in black
on white, its cell's corner put at POINT; 0 when there is no item K (D161)."
  (let ((item (w-listview-item control k)) (rect (w-listview-item-rect control k)))
    (if (null item)
        0
        (let* ((icon? (eq (w-listview-view control) :icon))
               (lists (w-listview/images (w-listview-of control)))
               (handle (if icon? (aref lists 0) (aref lists 1)))
               (size (w-image-list-width handle (if icon? 32 16)))
               (text (w-lvitem-text item 0))
               (width (if icon? (max size (* 8 (length text))) (+ size 4 (* 8 (length text)))))
               (height (if icon? (+ size 16) (max 16 size)))
               (canvas (make-canvas :framebuffer nil :width width :height height))
               (list (make-w-image-list width height 32))
               (alpha (w-new-octets (* width height))))
          (fill-rectangle canvas 0 0 width height (w-color 255 255 255))
          (let ((*canvas-clip* nil))
            (when (and (/= handle 0) (>= (w-lvitem/image item) 0))
              (w-image-list-paint canvas handle (w-lvitem/image item) (if icon? (floor (- width size) 2) 0) 0))
            (draw-string canvas (if icon? (floor (- width (* 8 (length text))) 2) (+ size 4)) (if icon? size 0) text
                         :foreground (w-color 0 0 0) :background (w-color 255 255 255)))
          (dotimes (j (* width height)) (%octet-set alpha j 255))
          (let ((pixels (w-new-octets (* 4 width height))) (data (canvas/data canvas)))
            (dotimes (j (* 4 width height)) (%octet-set pixels j (%octet-ref data j)))
            (w-image-list-add list (list (make-w-icon width height pixels alpha))))
          (when (and rect (/= point 0))
            (w-put-u32 point (ldb (byte 32 0) (first rect))) (w-put-u32 (+ point 4) (ldb (byte 32 0) (second rect))))
          (w-new-handle list)))))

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
  "Draw the tree view CONTROL: NM_CUSTOMDRAW's stages to its parent around it (D160); its rows in sight with their
lines (TVS_HASLINES), buttons, state images and images."
  (let* ((tree (w-tree-of control)) (rows (w-tree-visible control))
         (dc (and *w-painting* (w-control-dc control)))
         (whole (list 0 0 (w-control/width control) (w-control/height control)))
         (colors (cons (w-pixel-colorref ink) (w-pixel-colorref field))))
    (unwind-protect
         (let ((answer (if dc (w-custom-draw control 1 dc whole 0 0 0 colors) 0)))
           (w-each-piece (lambda () (fill-rectangle canvas x y width height field)))
           (unless (logtest answer 4)
             (loop for item in (nthcdr (w-tree/top tree) rows)
                   for row below (w-tree-rows control)
                   do (w-paint-tvitem control canvas x y item row ink field focus? dc answer)))
           (w-each-piece (lambda () (w-draw-bevel canvas x y width height nil)))
           (when (and dc (logtest answer #x10)) (w-custom-draw control 2 dc whole 0 0 0 colors)))
      (when dc (w-forget-dc dc)))))

(defun w-put-tvitem (address item)
  "Write the handle, state and lParam of ITEM (or zeros) into the TVITEM at ADDRESS, mask TVIF_HANDLE, TVIF_STATE
and TVIF_PARAM."
  (w-put-u32 address #x1C)
  (w-put-u64 (+ address 8) (if item (w-tvitem/handle item) 0))
  (w-put-u32 (+ address 16) (if item (w-tvitem/state item) 0))
  (w-put-u32 (+ address 20) #xFFFF)
  (w-put-u64 (+ address 48) (if item (w-tvitem/param item) 0)))

(defun w-tree-notify (control narrow wide action old new &optional point)
  "Send CONTROL's parent the NMTREEVIEW notification NARROW, or WIDE for a wide control, with ACTION, the items
OLD and NEW and, for a drag, its POINT (x y); the answer."
  (w-control-notify control (if (w-control/wide control) wide narrow) 152
            (lambda (block)
              (w-put-u32 (+ block 24) action)
              (w-put-tvitem (+ block 32) old)
              (w-put-tvitem (+ block 88) new)
              (when point
                (w-put-u32 (+ block 144) (ldb (byte 32 0) (first point)))
                (w-put-u32 (+ block 148) (ldb (byte 32 0) (second point)))))))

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
  "The item at PX, PY of CONTROL, whether the point is on its button, and the part of it there (:STATE :IMAGE
:LABEL, or NIL to its left), or NIL."
  (let* ((row (floor (- py 2) +w-row+)) (k (+ (w-tree/top (w-tree-of control)) row))
         (item (and (>= py 2) (< row (w-tree-rows control)) (nth k (w-tree-visible control)))))
    (when item
      (let ((level (w-tree-level control item)))
        (multiple-value-bind (state-x image-x text-x) (w-tree-parts control item)
          (values item
                  (and (w-style? control 1) (w-tvitem-button? item) (plusp level)
                       (<= (+ 2 (* 16 (1- level))) px) (< px (+ 2 (* 16 level))))
                  (cond ((and state-x (<= state-x px) (< px (+ state-x 16))) :state)
                        ((and image-x (<= image-x px) (< px (- text-x 2))) :image)
                        ((<= (- text-x 2) px) :label)
                        (t nil))))))))

(defun w-tree-press (control px py)
  "The left button goes down at PX, PY of the tree view CONTROL: NM_CLICK (a true answer ends it), then a button
toggles its item, a checkbox its check (D160), else the item there is selected; a press on the selected item's label
of a TVS_EDITLABELS tree view edits it half a second later, unless a double click comes first."
  (w-tree-cancel-pending control)
  (multiple-value-bind (item button? part) (w-tree-at control px py)
    (setf (w-tree/press (w-tree-of control)) (and item (not button?) (list item px py)))   ; a drag may begin (D161)
    (when (zerop (w-control-notify control -2 24))                              ; NM_CLICK
      (cond (button? (w-tree-expand control item (not (w-tvitem-expanded? item)) t))
            ((and item (eq part :state) (w-style? control #x100)) (w-tree-toggle-check control item))
            (item (let ((again? (eq item (w-tree/selection (w-tree-of control)))))
                    (w-tree-select control item 1)
                    (when (and again? (eq part :label) (w-style? control 8))              ; TVS_EDITLABELS
                      (setf (w-tree/pending (w-tree-of control)) item)
                      (w-control-set-timer control 7 500))))))))

(defun w-tree-double (control px py)
  "A double click at PX, PY of the tree view CONTROL: NM_DBLCLK, then unless it answered true the item there
expands or collapses."
  (w-tree-cancel-pending control)
  (let ((item (w-tree-at control px py)))
    (when (and (zerop (w-control-notify control -3 24)) item (w-tvitem-button? item))   ; NM_DBLCLK
      (w-tree-expand control item (not (w-tvitem-expanded? item)) t))))

(defun w-tree-key (control vk)
  "The key VK in the tree view CONTROL: TVN_KEYDOWN, then the arrows, Home and End move the selection or expand
and collapse (also + and - on the keypad), Space checks a checkbox, F2 edits the label (TVS_EDITLABELS), Enter is
NM_RETURN."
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
                 (32 (when (w-style? control #x100) (w-tree-toggle-check control item)))
                 (113 (when (w-style? control 8) (w-label-edit-begin control item)))
                 (13 (w-control-notify control -4 24))))))))                    ; NM_RETURN

(defun w-tree-insert (control address wide?)
  "Insert the item the TVINSERTSTRUCT at ADDRESS describes under its parent (TVI_ROOT: at the top), after
TVI_FIRST, TVI_LAST, TVI_SORT or an item; its handle, or 0.  Its text may be asked for (LPSTR_TEXTCALLBACK), its
images given; a TVS_CHECKBOXES tree view's item starts unchecked (D160)."
  (let* ((b (w-read address 72)) (tree (w-tree-of control))
         (parent-handle (w-signed (u64 b 0))) (after (w-signed (u64 b 8)))
         (mask (little-endian-u32 b 16))
         (parent (and (/= parent-handle 0) (/= parent-handle +w-tvi-root+) (w-tree-item control parent-handle))))
    (if (and (/= parent-handle 0) (/= parent-handle +w-tvi-root+) (null parent))
        0
        (let* ((handle (shiftf (w-tree/next tree) (+ (w-tree/next tree) 16)))
               (item (make-w-tvitem handle parent
                                    (cond ((not (logtest mask 1)) "")
                                          ((= (u64 b 40) #xFFFFFFFFFFFFFFFF) :callback)
                                          (t (w-text-at (u64 b 40) wide?)))
                                    (if (logtest mask 4) (u64 b 64) 0)
                                    (if (logtest mask 8) (logand (little-endian-u32 b 32) (little-endian-u32 b 36) (lognot 2)) 0)
                                    (and (logtest mask #x40) (w-s32 (little-endian-u32 b 60)))))
               (siblings (if parent (w-tvitem/children parent) (w-tree/roots tree)))
               (k (cond ((= after +w-tvi-first+) 0)
                        ((= after +w-tvi-sort+)
                         (or (position-if (lambda (s) (string-lessp (w-tvitem-label item) (w-tvitem-label s))) siblings) (length siblings)))
                        ((w-tree-item control after) (let ((j (position (w-tree-item control after) siblings)))
                                                       (if j (1+ j) (length siblings))))
                        (t (length siblings))))
               (new (append (subseq siblings 0 k) (list item) (nthcdr k siblings))))
          (when (logtest mask 2) (setf (w-tvitem/image item) (w-s32 (little-endian-u32 b 52))))
          (when (logtest mask #x20) (setf (w-tvitem/selected-image item) (w-s32 (little-endian-u32 b 56))))
          (when (and (w-style? control #x100) (zerop (ldb (byte 4 12) (w-tvitem/state item))))
            (setf (w-tvitem/state item) (logior (w-tvitem/state item) #x1000)))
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
      (8 (w-tree/drop tree))                                                       ; TVGN_DROPHILITE (D161)
      (9 (w-tree/selection tree))
      (10 (car (last rows)))
      (t nil))))

(defun w-tree-get (control address wide?)
  "Fill in the TVITEM at ADDRESS for its item as its mask asks: text, state, lParam, cChildren, images."
  (let* ((b (w-read address 56)) (mask (little-endian-u32 b 0)) (item (w-tree-item control (u64 b 8))))
    (when item
      (when (logtest mask 1) (w-control-text-out (w-tvitem-label item) (u64 b 24) (w-s32 (little-endian-u32 b 32)) wide?))
      (when (logtest mask 8) (w-put-u32 (+ address 16) (logand (w-tvitem/state item) (little-endian-u32 b 20))))
      (when (logtest mask 4) (w-put-u64 (+ address 48) (w-tvitem/param item)))
      (when (logtest mask #x40) (w-put-u32 (+ address 44) (if (w-tvitem-button? item) 1 0)))
      (when (logtest mask 2) (w-put-u32 (+ address 36) (ldb (byte 32 0) (w-tvitem/image item))))
      (when (logtest mask #x20) (w-put-u32 (+ address 40) (ldb (byte 32 0) (w-tvitem/selected-image item))))
      1)))

(defun w-tree-set (control address wide?)
  "Change the item of the TVITEM at ADDRESS as its mask says: text, state (TVIS_EXPANDED, the state image, not the
selection), lParam, cChildren, images."
  (let* ((b (w-read address 56)) (mask (little-endian-u32 b 0)) (item (w-tree-item control (u64 b 8))))
    (when item
      (when (logtest mask 1)
        (setf (w-tvitem/text item) (if (= (u64 b 24) #xFFFFFFFFFFFFFFFF) :callback (w-text-at (u64 b 24) wide?))))
      (when (logtest mask 8)
        (let ((state-mask (logandc2 (little-endian-u32 b 20) 2)))
          (setf (w-tvitem/state item) (logior (logandc2 (w-tvitem/state item) state-mask) (logand (little-endian-u32 b 16) state-mask)))))
      (when (logtest mask 4) (setf (w-tvitem/param item) (u64 b 48)))
      (when (logtest mask #x40) (setf (w-tvitem/children-flag item) (w-s32 (little-endian-u32 b 44))))
      (when (logtest mask 2) (setf (w-tvitem/image item) (w-s32 (little-endian-u32 b 36))))
      (when (logtest mask #x20) (setf (w-tvitem/selected-image item) (w-s32 (little-endian-u32 b 40))))
      (w-redraw-control control)
      1)))

(defun w-tree-message (control message wparam lparam)
  "MESSAGE sent to the tree view CONTROL (TVM_*): its result, or NIL."
  (let ((tree (w-tree-of control)) (wide? (member message '(#x1132 #x113E #x113F #x1141))))
    (flet ((handle-of (item) (if item (w-tvitem/handle item) 0)))
      (case message
        ((#x1100 #x1132) (w-tree-insert control lparam wide?))                        ; INSERTITEM
        (#x1101 (let ((which (w-signed lparam)))                                      ; DELETEITEM
                  (w-label-edit-end control nil nil)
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
                      (let ((y (+ 2 (* +w-row+ (- row (w-tree/top tree))))))
                        (w-put-rect lparam (if (/= wparam 0)
                                               (let ((text-x (nth-value 2 (w-tree-parts control item))))
                                                 (list (- text-x 2) y (+ text-x 2 (* 8 (length (w-tvitem-label item)))) (+ y +w-row+)))
                                               (list 0 y (w-control/width control) (+ y +w-row+))))
                        1)
                      0)))
        (#x1105 (hash-table-count (w-tree/items tree)))                               ; GETCOUNT
        (#x1106 16) (#x1107 1)                                                        ; GET/SETINDENT
        (#x1108 (if (< -1 wparam 3) (aref (w-tree/images tree) wparam) 0))            ; GETIMAGELIST
        (#x1109 (if (< -1 wparam 3)                                                   ; SETIMAGELIST
                    (prog1 (aref (w-tree/images tree) wparam)
                      (setf (aref (w-tree/images tree) wparam) lparam)
                      (w-redraw-control control))
                    0))
        (#x110A (handle-of (w-tree-next control wparam (w-tree-item control lparam)))) ; GETNEXTITEM
        (#x110B (case wparam                                                          ; SELECTITEM
                  (9 (w-tree-select control (w-tree-item control lparam) 0) 1)
                  (5 (let ((row (position (w-tree-item control lparam) (w-tree-visible control))))
                       (when row (setf (w-tree/top tree) row) (w-redraw-control control)) 1))
                  (8 (let ((item (and (/= lparam 0) (w-tree-item control lparam))))  ; TVGN_DROPHILITE (D161)
                       (unless (eq item (w-tree/drop tree))
                         (setf (w-tree/drop tree) item)
                         (w-redraw-control control))
                       1))
                  (t 1)))
        ((#x110C #x113E) (or (w-tree-get control lparam wide?) 0))                    ; GETITEM
        ((#x110D #x113F) (or (w-tree-set control lparam wide?) 0))                    ; SETITEM
        ((#x110E #x1141) (let ((item (w-tree-item control lparam)))                   ; EDITLABEL
                           (if item (w-label-edit-begin control item) 0)))
        (#x110F (let ((edit (w-tree/edit tree))) (if edit (w-control/handle edit) 0))) ; GETEDITCONTROL
        (#x1116 (w-label-edit-end control (zerop wparam) t) 1)                        ; ENDEDITLABELNOW
        (#x1110 (w-tree-rows control))                                                ; GETVISIBLECOUNT
        (#x1111 (let ((b (w-read lparam 24)))                                         ; HITTEST
                  (multiple-value-bind (item button? part) (w-tree-at control (w-s32 (little-endian-u32 b 0)) (w-s32 (little-endian-u32 b 4)))
                    (w-put-u32 (+ lparam 8) (cond (button? #x10) ((eq part :state) #x40) ((eq part :image) 2) (item 4) (t 1)))
                    (w-put-u64 (+ lparam 16) (handle-of item))
                    (handle-of item))))
        (#x1113 (let ((item (w-tree-item control lparam)))                            ; SORTCHILDREN
                  (flet ((sorted (items) (stable-sort (copy-list items) #'string-lessp :key #'w-tvitem-label)))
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
        (#x113 (when (= wparam 7) (w-tree-edit-timer control)) 0)                     ; WM_TIMER: a click's label edit
        (t nil)))))

;;; ---- tab controls (SysTabControl32)

(defconstant +w-tab-height+ 22 "The height in pixels of a tab control's row of tabs.")

(defun w-tabs-of (control)
  "CONTROL's W-TABS."
  (w-control/extra control))

(defun w-tab-rects (control)
  "The rectangles of CONTROL's tabs in its own pixels, (x1 y1 x2 y2) each, in order; a tab with an image is wider
by it (D160)."
  (let ((tabs (w-tabs-of control)))
    (let next ((k 0) (x 2) (out '()))
      (if (>= k (length (w-tabs/items tabs)))
          (reverse out)
          (let* ((item (aref (w-tabs/items tabs) k))
                 (image? (and (>= (gethash item (w-tabs/images tabs) -1) 0) (plusp (w-tabs/image-width tabs))))
                 (width (or (w-tabs/width tabs) (+ 16 (* 8 (length (car item))) (if image? (+ (w-tabs/image-width tabs) 4) 0)))))
            (next (1+ k) (+ x width) (cons (list x 2 (+ x width) +w-tab-height+) out)))))))

(defun w-paint-tabs (control canvas x y width height ink face focus?)
  "Draw the tab control CONTROL: the page below, then the tabs, the selected one raised over the page's edge, with
their images; under TCS_OWNERDRAWFIXED the program draws each tab's inside (WM_DRAWITEM, D160)."
  (let* ((tabs (w-tabs-of control)) (selection (w-tabs/selection tabs)) (rects (w-tab-rects control))
         (owner? (and *w-painting* (w-style? control #x2000))))
    (w-each-piece
     (lambda ()
       (fill-rectangle canvas x y width height face)
       (fill-rectangle canvas x (+ y +w-tab-height+ -1) width (- height +w-tab-height+ -1) face)
       (w-draw-bevel canvas x (+ y +w-tab-height+ -1) width (- height +w-tab-height+ -1) t)
       (loop for rect in rects for k from 0
             do (destructuring-bind (x1 y1 x2 y2) rect
                  (let* ((on? (= k selection)) (item (aref (w-tabs/items tabs) k))
                         (image (gethash item (w-tabs/images tabs) -1))
                         (left (+ x x1 (if on? -2 0))) (top (+ y y1 (if on? -2 0)))
                         (right (+ x x2 (if on? 2 0))) (bottom (+ y y2 (if on? 1 0)))
                         (text-x (+ left 8)))
                    (fill-rectangle canvas left top (- right left) (- bottom top) face)
                    (fill-rectangle canvas left top (- right left) 1 (w-color 255 255 255))
                    (fill-rectangle canvas left top 1 (- bottom top) (w-color 255 255 255))
                    (fill-rectangle canvas (1- right) top 1 (- bottom top) (w-color 64 64 64))
                    (unless owner?
                      (when (and (>= image 0) (/= (w-tabs/image-list tabs) 0))
                        (w-image-list-paint canvas (w-tabs/image-list tabs) image (+ left 6) (+ top 3))
                        (setq text-x (+ left 6 (w-tabs/image-width tabs) 4)))
                      (w-draw-label canvas text-x (+ top 3) (- right 2) (car item) nil ink face))
                    (when (and on? focus?)
                      (w-draw-box canvas (+ left 4) (+ top 3) (- right left 8) 16 (w-color 128 128 128))))))))
    (when owner?
      (loop for rect in rects for k from 0
            do (destructuring-bind (x1 y1 x2 y2) rect
                 (let ((on? (= k selection)))
                   (w-draw-item control 101 k (if on? 1 0)
                                (list (+ x1 (if on? -2 0) 3) (+ y1 (if on? -2 0) 2) (- (+ x2 (if on? 2 0)) 3) (+ y2 (if on? 1 0)))
                                (cdr (aref (w-tabs/items tabs) k)))))))))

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
       (let* ((b (w-read lparam 40)) (mask (little-endian-u32 b 0)) (at (max 0 (min k (length items))))
              (item (cons (if (logtest mask 1) (w-text-at (u64 b 16) wide?) "") (if (logtest mask 8) (u64 b 32) 0))))
         (w-vector-insert items at item)
         (when (logtest mask 2) (setf (gethash item (w-tabs/images tabs)) (w-s32 (little-endian-u32 b 28))))
         (cond ((< (w-tabs/selection tabs) 0) (setf (w-tabs/selection tabs) 0))
               ((<= at (w-tabs/selection tabs)) (incf (w-tabs/selection tabs))))
         (w-redraw-control control)
         at))
      ((#x1305 #x133C)                                                              ; GETITEM
       (if (< -1 k (length items))
           (let* ((b (w-read lparam 40)) (mask (little-endian-u32 b 0)))
             (when (logtest mask 1) (w-control-text-out (car (aref items k)) (u64 b 16) (w-s32 (little-endian-u32 b 24)) wide?))
             (when (logtest mask 2) (w-put-u32 (+ lparam 28) (ldb (byte 32 0) (gethash (aref items k) (w-tabs/images tabs) -1))))
             (when (logtest mask 8) (w-put-u64 (+ lparam 32) (cdr (aref items k))))
             1)
           0))
      ((#x1306 #x133D)                                                              ; SETITEM
       (if (< -1 k (length items))
           (let* ((b (w-read lparam 40)) (mask (little-endian-u32 b 0)))
             (when (logtest mask 1) (setf (car (aref items k)) (w-text-at (u64 b 16) wide?)))
             (when (logtest mask 2) (setf (gethash (aref items k) (w-tabs/images tabs)) (w-s32 (little-endian-u32 b 28))))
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
      (#x1302 (w-tabs/image-list tabs))                                             ; GETIMAGELIST
      (#x1303 (prog1 (w-tabs/image-list tabs)                                       ; SETIMAGELIST
                (let ((list (w-image-list-of lparam)))
                  (setf (w-tabs/image-list tabs) lparam (w-tabs/image-width tabs) (if list (w-image-list/width list) 0)))
                (w-redraw-control control)))
      (#x130E 0)                                                                    ; SETITEMEXTRA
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
TTN_SHOW to its window, then the box drawn over the screen: its title and icon, its lines (wrapped to
TTM_SETMAXTIPWIDTH's width, D160), a balloon under TTS_BALLOON; it goes after the autopop delay unless it tracks."
  (let ((tips (w-tips-of control)))
    (w-tip-hide control nil)
    (let ((text (w-tip-text control tool)) (target (w-target-of (w-tool/window tool))))
      ;; TTF_PARSELINKS: the text without its <a> tags, the links kept (D161)
      (setf (w-tips/links tips) '())
      (when (logtest (w-tool/flags tool) #x1000)
        (multiple-value-bind (plain links) (w-parse-links text)
          (setq text plain)
          (setf (w-tips/links tips) links)))
      (unless (string= text "")
        (when target (w-control-notify control -521 24 nil target (w-tool/id tool)))     ; TTN_SHOW
        (let* ((canvas (w-screen)) (lines (w-tip-lines text (w-tips/max-width tips)))
               (title (w-tips/title tips)) (title? (plusp (length title))) (icon? (and title? (/= (w-tips/icon tips) 0)))
               (balloon? (w-style? control #x40))
               (pad (if balloon? 8 4))
               (width (+ (* 2 pad) (max (* 8 (reduce #'max lines :key #'length :initial-value 0))
                                        (if title? (+ (* 8 (length title)) 1 (if icon? 20 0)) 0))))
               (height (+ 4 (* 16 (length lines)) (if title? 20 0) (if balloon? 18 0)))
               (left (max 0 (min x (- (canvas/width canvas) width)))) (top (max 0 (min y (- (canvas/height canvas) height)))))
          (setf (w-tips/shown tips) tool (w-tips/text tips) text (w-tips/lines tips) lines
                (w-tips/rect tips) (list left top (+ left width) (+ top height)))
          ;; a tip with links stays while the mouse is over it (D161)
          (unless (logtest (w-tool/flags tool) #x1020) (w-control-set-timer control 2 (max 10 (w-tips/autopop tips))))
          (w-tips-redraw))))))

(defun w-tips-redraw ()
  "Draw every tip that shows again, after what was under it was painted."
  (maphash (lambda (handle control)
             (declare (ignore handle))
             (when (and (eq (w-control/kind control) :tooltip) (w-tips/rect (w-tips-of control)))
               (w-tip-paint control)))
           *w-controls*))

(defun w-tip-hide (control tell?)
  "Take CONTROL's tip away, if one shows: TTN_POP to its window when TELL?, and what was under it painted again."
  (let* ((tips (w-tips-of control)) (tool (w-tips/shown tips)))
    (when tool
      (setf (w-tips/shown tips) nil (w-tips/text tips) "" (w-tips/rect tips) nil (w-tips/lines tips) '())
      (w-control-kill-timer control 2)
      (let ((target (w-target-of (w-tool/window tool))))
        (when (and tell? target) (w-control-notify control -522 24 nil target (w-tool/id tool))))   ; TTN_POP
      (w-recompose))))

(defun w-tips-mouse (control message x y)
  "The mouse MESSAGE at the screen point X, Y for the tooltip CONTROL: over a tool the mouse waits the initial delay
(the reshow delay from another tool's tip) before the tool's tip shows (D160); it goes when the mouse leaves the
tool or a button goes down.  A tracking tip stays."
  (let* ((tips (w-tips-of control)) (shown (w-tips/shown tips))
         (tool (and (= message #x200) (w-tool-at control x y))))
    (cond ((and shown (logtest (w-tool/flags shown) #x20)) nil)
          ;; over a tip with links (D161): a click on one is TTN_LINKCLICK to the tool's window
          ((and shown (logtest (w-tool/flags shown) #x1000) (w-inside? (w-tips/rect tips) x y))
           (when (and (= message #x201) (w-tip-link-at control x y))
             (let ((target (w-target-of (w-tool/window shown))))
               (when target (w-control-notify control -523 24 nil target (w-tool/id shown))))  ; TTN_LINKCLICK
             (w-tip-hide control t)))
          ((null tool) (w-tips-cancel control) (when shown (w-tip-hide control t)))
          ((eq tool shown) nil)
          ((eq tool (first (w-tips/pending tips))) (setf (w-tips/pending tips) (list tool x (+ y 20))))
          (t (when shown (w-tip-hide control t))
             (setf (w-tips/pending tips) (list tool x (+ y 20)))
             (w-control-set-timer control 1 (max 10 (if shown (w-tips/reshow tips) (w-tips/initial tips))))))))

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
  "MESSAGE sent to the tooltip CONTROL (TTM_*, the mouse messages posted to it, its timers): its result, or NIL."
  (let* ((tips (w-tips-of control))
         (wide? (member message '(#x432 #x433 #x434 #x435 #x436 #x438 #x439 #x43A #x43B #x421))))
    (flet ((point () (values (w-s16 lparam) (w-s16 (ash lparam -16)))))
      (case message
        (#x200 (multiple-value-bind (x y) (point) (w-tips-mouse control (if (zerop wparam) #x200 wparam) x y)) 0) ; posted by W-TOOLTIPS-SEE
        (#x113 (w-tips-timer control wparam) 0)                                        ; WM_TIMER: the delays
        (#x401 (setf (w-tips/active tips) (/= wparam 0))                               ; ACTIVATE
               (unless (w-tips/active tips) (w-tips-cancel control) (w-tip-hide control t)) 0)
        (#x403 (let ((ms (w-s16 lparam)))                                              ; SETDELAYTIME
                 (case wparam
                   (0 (if (< ms 0)
                          (setf (w-tips/initial tips) 500 (w-tips/autopop tips) 5000 (w-tips/reshow tips) 100)
                          (setf (w-tips/initial tips) ms (w-tips/autopop tips) (* 10 ms) (w-tips/reshow tips) (floor ms 5))))
                   (1 (setf (w-tips/reshow tips) (if (< ms 0) 100 ms)))
                   (2 (setf (w-tips/autopop tips) (if (< ms 0) 5000 ms)))
                   (3 (setf (w-tips/initial tips) (if (< ms 0) 500 ms)))))
               0)
        (#x415 (case wparam (1 (w-tips/reshow tips)) (2 (w-tips/autopop tips)) (t (w-tips/initial tips)))) ; GETDELAYTIME
        (#x418 (prog1 (ldb (byte 32 0) (w-tips/max-width tips))                        ; SETMAXTIPWIDTH
                 (setf (w-tips/max-width tips) (w-s32 (ldb (byte 32 0) lparam)))))
        (#x419 (ldb (byte 32 0) (w-tips/max-width tips)))                              ; GETMAXTIPWIDTH
        ((#x420 #x421) (setf (w-tips/icon tips) wparam                                 ; SETTITLE
                             (w-tips/title tips) (w-text-at lparam wide?))
                       1)
        (#x423 (let ((b (w-read lparam 24)))                                           ; GETTITLE
                 (w-put-u32 (+ lparam 4) (ldb (byte 32 0) (w-tips/icon tips)))
                 (w-control-text-out (w-tips/title tips) (u64 b 16) (little-endian-u32 b 8) t)
                 0))
        ((#x413 #x414 #x41A) 0)                                                        ; colors, margins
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
             (when (eq tool (first (w-tips/pending tips))) (w-tips-cancel control))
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
        (#x41C (w-tips-cancel control) (w-tip-hide control t) 0)                       ; POP
        (#x41D 0)                                                                      ; UPDATE
        (#x422 (let ((tool (or (first (w-tips/pending tips)) (first (w-tips/tools tips)))) ; POPUP: at once
                     (point (w-gui/point (current-w-gui))))
                 (w-tips-cancel control)
                 (when tool (w-tip-show control tool (car point) (+ (cdr point) 20)))
                 0))
        (t nil)))))

(defun w-paint-lvitem (control canvas x y k ink field focus? dc notify)
  "Draw item K of the list view CONTROL, whose corner is X, Y of CANVAS: the program draws it all under
LVS_OWNERDRAWFIXED (WM_DRAWITEM), may change its colors or draw it itself when NOTIFY, the answer to CDDS_PREPAINT,
asked for NM_CUSTOMDRAW's item stages; else its state image, image, text and subitems' texts, as its view shows
them."
  (let* ((view (w-listview-of control)) (item (w-listview-item control k)) (state (w-lvitem/state item))
         (rect (w-listview-item-rect control k)) (kind (w-listview-view control))
         (selected (w-selection-colors control focus?))
         (selected? (and selected (logtest state 2)))
         (item-state (logior (if (logtest state 2) 1 0) (if (and focus? (logtest state 1)) #x10 0)))
         (colors (cons (w-pixel-colorref ink) (w-pixel-colorref field))))
    (multiple-value-bind (answer text-color back-color)
        (if (and dc (logtest notify #x20))                                            ; CDRF_NOTIFYITEMDRAW
            (w-custom-draw control #x10001 dc rect k item-state (w-lvitem/param item) colors)
            (values 0 (car colors) (cdr colors)))
      (cond ((and dc (eq kind :report) (w-style? control #x400))                      ; LVS_OWNERDRAWFIXED
             (w-draw-item control 102 k item-state (list 0 (second rect) (w-control/width control) (fourth rect))
                          (w-lvitem/param item)))
            ((logtest answer 4) nil)
            (t
             (multiple-value-bind (text image) (w-lvitem-shown control k item 0)
               (let* ((ink (if (and (/= text-color (car colors)) (/= text-color #xFF000000)) (w-colorref-pixel text-color) ink))
                      (paper (if (and (/= back-color (cdr colors)) (/= back-color #xFF000000)) (w-colorref-pixel back-color) field))
                      (fore (if selected? (car selected) ink)) (back (if selected? (cdr selected) paper))
                      (full-row? (and (eq kind :report) (logtest (w-listview/extended view) #x20)))
                      (subitems (and (eq kind :report)
                                     (multiple-value-bind (lefts columns) (w-listview-columns-x control)
                                       (loop for left in (rest lefts) for column in (rest columns) for subitem from 1
                                             collect (list left column (w-lvitem-shown control k item subitem)))))))
                 (destructuring-bind (x1 y1 x2 y2) rect
                   (multiple-value-bind (state-x state-y image-x image-y text-x text-y text-limit) (w-listview-parts control k)
                     (let* ((shown (subseq text 0 (min (length text) (max 0 (floor (- text-limit text-x) 8)))))
                            (text-width (* 8 (length shown)))
                            (list-handle (aref (w-listview/images view) (if (eq kind :icon) 0 1))))
                       (w-each-piece
                        (lambda ()
                          (when (/= paper field) (fill-rectangle canvas (+ x x1) (+ y y1) (- x2 x1) (- y2 y1) paper))
                          (when selected?
                            (if full-row?
                                (fill-rectangle canvas (+ x x1) (+ y y1) (- x2 x1) (- y2 y1) (cdr selected))
                                (fill-rectangle canvas (+ x text-x -2) (+ y text-y) (+ text-width 4) +w-row+ (cdr selected))))
                          (when state-x (w-paint-state-image control canvas (+ x state-x) (+ y state-y) state))
                          (when (and image-x (>= image 0) (/= list-handle 0))
                            (w-image-list-paint canvas list-handle image (+ x image-x) (+ y image-y)
                                                :style (if (and selected? focus?) 5 1)))
                          (w-draw-label canvas (+ x text-x) (+ y text-y) (+ x text-limit) shown nil fore back)
                          (dolist (s subitems)
                            (destructuring-bind (left column subtext) s
                              (let ((on? (and selected? full-row?)))
                                (w-draw-label canvas (+ x left 2) (+ y y1) (min (+ x x2) (+ x left (second column) -2))
                                              subtext nil (if on? (car selected) ink) (if on? (cdr selected) paper)))))
                          (when (and focus? (logtest state 1))
                            (if full-row?
                                (w-draw-box canvas (+ x x1) (+ y y1) (- x2 x1) (- y2 y1) (w-color 128 128 128))
                                (w-draw-box canvas (+ x text-x -2) (+ y text-y) (+ text-width 4) +w-row+ (w-color 128 128 128)))))))))))))
      (when (and dc (logtest answer #x10))                                            ; CDRF_NOTIFYPOSTPAINT
        (w-custom-draw control #x10002 dc rect k item-state (w-lvitem/param item) colors)))))

(defun w-tvitem-label (item)
  "ITEM's text as last known: a callback's last answer, else \"\"."
  (let ((text (w-tvitem/text item))) (if (stringp text) text (or (w-tvitem/shown item) ""))))

(defun w-paint-tvitem (control canvas x y item row ink field focus? dc notify)
  "Draw ITEM of the tree view CONTROL in ROW from the top in sight, the control's corner X, Y of CANVAS: its lines,
button, state image, image and text; NM_CUSTOMDRAW's item stages when NOTIFY asks for them."
  (let* ((tree (w-tree-of control)) (ry (+ y 2 (* row +w-row+))) (level (w-tree-level control item))
         (selected (w-selection-colors control focus?))
         (drop (w-tree/drop tree))
         ;; the drop target is highlighted as the selection is, which meanwhile is not (D161)
         (on? (if drop (eq item drop) (and selected (eq item (w-tree/selection tree)))))
         (selected (if drop (cons (w-color 255 255 255) (w-color 0 0 128)) selected))
         (gray (w-color 128 128 128)) (black (w-color 0 0 0)) (white (w-color 255 255 255))
         (item-state (logior (if (eq item (w-tree/selection tree)) 1 0) (if (and focus? (eq item (w-tree/selection tree))) #x10 0)))
         (rect (list 0 (- ry y) (w-control/width control) (+ (- ry y) +w-row+)))
         (colors (cons (w-pixel-colorref ink) (w-pixel-colorref field))))
    (multiple-value-bind (answer text-color back-color)
        (if (and dc (logtest notify #x20))
            (w-custom-draw control #x10001 dc rect (w-tvitem/handle item) item-state (w-tvitem/param item) colors
                           (w-tvitem-depth item))
            (values 0 (car colors) (cdr colors)))
      (unless (logtest answer 4)
        (multiple-value-bind (text image) (w-tvitem-shown control item (eq item (w-tree/selection tree)))
          (multiple-value-bind (state-x image-x text-x) (w-tree-parts control item)
            (let* ((ink (if (and (/= text-color (car colors)) (/= text-color #xFF000000)) (w-colorref-pixel text-color) ink))
                   (paper (if (and (/= back-color (cdr colors)) (/= back-color #xFF000000)) (w-colorref-pixel back-color) field))
                   (list-handle (aref (w-tree/images tree) 0)))
              (w-each-piece
               (lambda ()
                 (when (and (w-style? control 2) (plusp level))                    ; TVS_HASLINES
                   (w-tree-lines canvas x ry control item level gray))
                 (when (and (w-style? control 1) (w-tvitem-button? item) (plusp level))      ; TVS_HASBUTTONS
                   (let ((bx (+ x 2 (* 16 (1- level)) 3)) (by (+ ry 3)))
                     (fill-rectangle canvas bx by 9 9 white)
                     (w-draw-box canvas bx by 9 9 gray)
                     (fill-rectangle canvas (+ bx 2) (+ by 4) 5 1 black)
                     (unless (w-tvitem-expanded? item) (fill-rectangle canvas (+ bx 4) (+ by 2) 1 5 black))))
                 (when state-x (w-paint-state-image control canvas (+ x state-x) ry (w-tvitem/state item)))
                 (when (and image-x (>= image 0) (/= list-handle 0))
                   (w-image-list-paint canvas list-handle image (+ x image-x) ry :style (if (and on? focus?) 5 1)))
                 (let ((fore (if on? (car selected) ink)) (back (if on? (cdr selected) paper)))
                   (when (or on? (/= paper field))
                     (fill-rectangle canvas (+ x text-x -2) ry (+ 4 (* 8 (length text))) +w-row+ back))
                   (w-draw-label canvas (+ x text-x) ry (+ x (w-control/width control) -2) text nil fore back))))))))
      (when (and dc (logtest answer #x10))
        (w-custom-draw control #x10002 dc rect (w-tvitem/handle item) item-state (w-tvitem/param item) colors
                       (w-tvitem-depth item))))))

;;; ---- D160: the program draws, on the paint path
(defun w-common-calls-program? (control)
  "Whether drawing CONTROL calls the program (D160), and so happens on the paint path only: list and tree views
(NM_CUSTOMDRAW, texts and images asked for, owner drawing) and tab controls their owners draw."
  (case (w-control/kind control)
    ((:listview :treeview) t)
    (:tab (w-style? control #x2000))
    (t nil)))

(defun w-each-piece (thunk)
  "Call THUNK once for each rectangle of *W-PIECES*, *CANVAS-CLIP* bound to it; once as things are when there are
none."
  (if *w-pieces*
      (dolist (piece *w-pieces*) (let ((*canvas-clip* piece)) (funcall thunk)))
      (funcall thunk)))

(defun w-send-target (target message wparam lparam)
  "Send MESSAGE to TARGET, a control (its procedure) or a window; the answer."
  (if (w-control? target) (w-send-control target message wparam lparam) (w-send target message wparam lparam)))

(defun w-control-dc (control)
  "A new DC handle for the program to draw on CONTROL with (owner and custom drawing): its origin CONTROL's corner,
bounded by what CONTROL may draw on (*W-PIECES*).  W-FORGET-DC gives it up."
  (let ((dc (make-w-dc (w-dialog/window (w-control/dialog control)) 0)))
    (multiple-value-bind (x y) (w-control-rect control)
      (setf (w-dc/shift dc) (cons x y)
            (w-dc/bounds dc) (or *w-pieces* (w-control-pieces control))))
    (w-new-handle dc)))

(defun w-forget-dc (handle)
  "Give up the DC HANDLE that W-CONTROL-DC made."
  (remhash handle (w-gui/handles (current-w-gui))))

(defun w-draw-item (control type k state rect data)
  "Have CONTROL's parent draw item K of CONTROL (WM_DRAWITEM): a DRAWITEMSTRUCT of TYPE (ODT_LISTVIEW 102, ODT_TAB
101), ODA_DRAWENTIRE, the ODS_ STATE, RECT in CONTROL's pixels and DATA, with a DC on CONTROL."
  (let ((block (w-allocate 64 t)) (dc (w-control-dc control)))
    (unwind-protect
         (unless (zerop block)
           (w-put-u32 block type)
           (w-put-u32 (+ block 4) (w-control/id control))
           (w-put-u32 (+ block 8) (ldb (byte 32 0) k))
           (w-put-u32 (+ block 12) 1)
           (w-put-u32 (+ block 16) state)
           (w-put-u64 (+ block 24) (w-control/handle control))
           (w-put-u64 (+ block 32) dc)
           (w-put-rect (+ block 40) rect)
           (w-put-u64 (+ block 56) data)
           (w-send-target (w-notify-target control) #x2B (w-control/id control) block))
      (unless (zerop block) (w-free block))
      (w-forget-dc dc))))

(defun w-custom-draw (control stage dc rect spec state param colors &optional (extra 0))
  "Send CONTROL's parent NM_CUSTOMDRAW at STAGE (CDDS_PREPAINT 1, POSTPAINT 2, ITEMPREPAINT #x10001, ITEMPOSTPAINT
#x10002) with the DC handle DC, RECT in CONTROL's pixels, the item SPEC, its CDIS_ STATE and PARAM, the text and
background COLORREFs COLORS, (text . background), and EXTRA (a list view's subitem, a tree view's level); the
answer's CDRF_ bits and the text and background colors it left."
  (let ((text (car colors)) (back (cdr colors)))
    (values (ldb (byte 32 0)
                 (w-control-notify control -12 (if (eq (w-control/kind control) :treeview) 96 136)
                                   (lambda (block)
                                     (w-put-u32 (+ block 24) stage)
                                     (w-put-u64 (+ block 32) dc)
                                     (w-put-rect (+ block 40) rect)
                                     (w-put-u64 (+ block 56) spec)
                                     (w-put-u32 (+ block 64) state)
                                     (w-put-u64 (+ block 72) param)
                                     (w-put-u32 (+ block 80) text)
                                     (w-put-u32 (+ block 84) back)
                                     (w-put-u32 (+ block 88) extra))
                                   (w-notify-target control) (w-control/id control)
                                   (lambda (block) (setq text (w-u32 (+ block 80)) back (w-u32 (+ block 84))))))
            text back)))

;;; ---- D160: list views' views, images and checkboxes

(defun w-listview-view (control)
  "The view CONTROL shows: :ICON, :REPORT, :SMALL (LVS_SMALLICON), :LIST or :TILE (D161, LV_VIEW_TILE)."
  (case (or (w-listview/view (w-listview-of control)) (logand (w-control/style control) 3))
    (0 :icon) (1 :report) (2 :small) (4 :tile) (t :list)))

(defun w-listview-grouped? (control)
  "Whether CONTROL shows its items in groups (D161): report view, group view on, and a group."
  (let ((view (w-listview-of control)))
    (and (w-listview/group-view view) (w-listview/groups view) (eq (w-listview-view control) :report))))

(defun w-listview-icon-groups? (control)
  "Whether CONTROL shows its items in groups in the icon, small-icon or tile view (D162): headers across the view,
each group's items in rows under its own."
  (let ((view (w-listview-of control)))
    (and (w-listview/group-view view) (w-listview/groups view) (member (w-listview-view control) '(:icon :small :tile)))))

(defun w-listview-down-columns? (control)
  "Whether CONTROL lays its items out down columns: list view, and the icon and small-icon views under LVS_ALIGNLEFT
(D162) when they are not in groups."
  (case (w-listview-view control)
    (:list t)
    ((:icon :small) (and (w-style? control #x800) (not (w-listview-icon-groups? control))))
    (t nil)))

(defparameter +w-group-header-height+ 24
  "The height of a group's header in the icon views (D162).")

(defun w-listview-group-layout (control)
  "Where the grouped icon view CONTROL puts things (D162), from its area's corner unscrolled: a list of (entry x y),
an entry a group's header (:group id header) or an item's index; each group with items a header then its items in
rows (D163: but a collapsed group's header alone, and nothing of a hidden one), the items in no group last; and, as
a second value, the tops of its rows (headers and rows of items)."
  (multiple-value-bind (cell-width cell-height) (w-listview-cell control)
    (let* ((across (w-listview-grid control)) (groups (w-listview/groups (w-listview-of control)))
           (indices (w-listview-indices control)) (places '()) (tops '()) (y 0))
      (flet ((group-of (k) (w-lvitem/group (w-listview-item control k)))
             (lay-out (items)
               (let ((column 0))
                 (dolist (k items)
                   (when (zerop column) (push y tops))
                   (push (list k (* column cell-width) y) places)
                   (when (= (incf column) across) (setq column 0) (incf y cell-height)))
                 (unless (zerop column) (incf y cell-height)))))
        (dolist (group groups)
          (let ((items (remove (car group) indices :key #'group-of :test-not #'eql))
                (state (w-listview-group-state control (car group))))
            ;; D163: a hidden group shows nothing, a collapsed one its header only
            (when (and items (not (logtest state 2)))
              (push (list (list :group (car group) (cdr group)) 0 y) places)
              (push y tops)
              (incf y +w-group-header-height+)
              (unless (logtest state 1) (lay-out items)))))
        (lay-out (remove-if (lambda (k) (assoc (group-of k) groups)) indices))
        (values (reverse places) (reverse tops))))))

(defun w-listview-group-offset (control)
  "How far down the grouped icon view CONTROL is scrolled, in pixels: the top of its row at its top."
  (multiple-value-bind (places tops) (w-listview-group-layout control)
    (declare (ignore places))
    (or (nth (w-listview/top (w-listview-of control)) tops) 0)))

(defun w-listview-group-place (control entry)
  "Where ENTRY (an item's index or a header) of the grouped icon view CONTROL shows, (x1 y1 x2 y2) in its pixels,
or NIL when it is out of sight."
  (multiple-value-bind (cell-width cell-height) (w-listview-cell control)
    (let* ((area (w-listview-area control))
           (left (if area (first area) 2)) (top (if area (second area) (w-listview-rows-top control)))
           (bottom (if area (fourth area) (- (w-control/height control) 2)))
           (place (assoc entry (w-listview-group-layout control) :test #'equal))
           (header? (consp entry)) (tile? (eq (w-listview-view control) :tile)))
      (when place
        (destructuring-bind (x y) (rest place)
          (let* ((y1 (+ top (- y (w-listview-group-offset control))))
                 (height (if header? +w-group-header-height+ cell-height))
                 (x1 (+ left x)))
            (when (and (>= y1 top) (<= (+ y1 height) bottom))
              (if header?
                  (list x1 y1 (- (if area (third area) (- (w-control/width control) 2)) 2) (+ y1 height))
                  (list x1 y1 (+ x1 cell-width (if tile? -4 0)) (+ y1 cell-height (if tile? -2 0)))))))))))

(defun w-listview-shown (control)
  "The indices of the items the grouped icon view CONTROL shows now, in its order."
  (mapcan (lambda (place)
            (let ((k (first place))) (and (integerp k) (w-listview-group-place control k) (list k))))
          (w-listview-group-layout control)))

(defun w-listview-lines (control)
  "The rows of the grouped CONTROL in order: for each group a header, (:group id header), then its items' indices
(D163: a collapsed group's header alone, and nothing of a hidden one); the items in no group last."
  (let* ((groups (w-listview/groups (w-listview-of control))) (indices (w-listview-indices control)))
    (flet ((group-of (k) (w-lvitem/group (w-listview-item control k))))
      ;; D163: a hidden group shows nothing, a collapsed one its header only
      (append (fold-right (lambda (group rows)
                            (let ((state (w-listview-group-state control (car group))))
                              (cond ((logtest state 2) rows)
                                    ((logtest state 1) (cons (list :group (car group) (cdr group)) rows))
                                    (t (cons (list :group (car group) (cdr group))
                                             (append (remove (car group) indices :key #'group-of :test-not #'eql) rows))))))
                          groups '())
              (remove-if (lambda (k) (assoc (group-of k) groups)) indices)))))

(defun w-listview-line-of (control k)
  "Where item K is among the rows or cells CONTROL shows, counted from the first in sight, or NIL."
  (if (w-listview-grouped? control)
      (let ((line (position k (w-listview-lines control)))) (and line (- line (w-listview/top (w-listview-of control)))))
      (- k (w-listview-first control))))

(defun w-listview-line-item (control line)
  "The item in report view's row LINE (counted from the first), or NIL: a group's header has none."
  (if (w-listview-grouped? control)
      (let ((entry (nth line (w-listview-lines control)))) (and (integerp entry) entry))
      line))

(defun w-listview-area (control)
  "The work area CONTROL lays its items out in (D161): the first LVM_SETWORKAREAS gave, in the icon and tile views;
else NIL."
  (and (member (w-listview-view control) '(:icon :small :tile))
       (first (w-listview/work-areas (w-listview-of control)))))

(defun w-listview-cell (control)
  "The width and height of an item's cell in CONTROL's view."
  (case (w-listview-view control)
    (:icon (values 76 60))
    (:small (values 112 +w-row+))
    (:list (values (w-listview/list-width (w-listview-of control)) +w-row+))
    (:tile (let ((size (w-listview/tile-size (w-listview-of control))))
             (if size (values (max 8 (car size)) (max 8 (cdr size))) (values 216 56))))
    (t (values (max 1 (- (w-control/width control) 4)) +w-row+))))

(defun w-listview-grid (control)
  "The cells across and the rows of cells down that CONTROL shows."
  (multiple-value-bind (cell-width cell-height) (w-listview-cell control)
    (let ((area (w-listview-area control)))
      (values (max 1 (floor (if area (- (third area) (first area)) (- (w-control/width control) 4)) cell-width))
              (max 1 (floor (- (w-control/height control) (w-listview-rows-top control) 2) cell-height))))))

(defun w-listview-first (control)
  "The first item CONTROL shows: its top, an item, in report and list view (and down columns, D162); its top row's
first in the icon views; in groups (D162), the first in sight."
  (let ((top (w-listview/top (w-listview-of control))))
    (cond ((w-listview-icon-groups? control) (or (first (w-listview-shown control)) 0))
          ((w-listview-down-columns? control) top)
          ((member (w-listview-view control) '(:icon :small :tile)) (* top (w-listview-grid control)))
          (t top))))

(defun w-listview-page (control)
  "How many items CONTROL shows at once."
  (multiple-value-bind (across down) (w-listview-grid control)
    (cond ((eq (w-listview-view control) :report) down)
          ((w-listview-icon-groups? control) (length (w-listview-shown control)))
          (t (* across down)))))

(defun w-listview-item-rect (control k)
  "Item K's cell in CONTROL's pixels, (x1 y1 x2 y2), or NIL when it is not in sight: report view a row (D161: its
group's header before a group), list view down the columns, the icon and tile views across the rows (in the first
work area, if any; a tile four pixels narrower and two lower than its cell, as Windows has them); D162: the icon and
small-icon views down the columns under LVS_ALIGNLEFT, and the icon views in groups each under its header."
  (if (w-listview-icon-groups? control)
      (w-listview-group-place control k)
      (w-listview-cell-rect control k)))

(defun w-listview-cell-rect (control k)
  "Item K's cell in CONTROL's pixels when it is not in groups in an icon view (W-LISTVIEW-ITEM-RECT), or NIL."
  (multiple-value-bind (cell-width cell-height) (w-listview-cell control)
    (multiple-value-bind (across down) (w-listview-grid control)
      (let ((j (w-listview-line-of control k)) (area (w-listview-area control))
            (top (w-listview-rows-top control)) (tile? (eq (w-listview-view control) :tile)))
        (when (and j (< -1 j (w-listview-page control)))
          (multiple-value-bind (column row)
              (cond ((eq (w-listview-view control) :report) (values 0 j))
                    ((w-listview-down-columns? control) (floor j down))
                    (t (multiple-value-bind (r c) (floor j across) (values c r))))
            (let ((x1 (+ (if area (first area) 2) (* column cell-width))) (y1 (+ (if area (second area) top) (* row cell-height))))
              (list x1 y1 (+ x1 cell-width (if tile? -4 0)) (+ y1 cell-height (if tile? -2 0))))))))))

(defun w-listview-indices (control)
  "The indices of CONTROL's items, in order; an LVS_OWNERDATA list's those it has made."
  (if (w-style? control #x1000)
      (sort (let ((ks '())) (maphash (lambda (k item) (declare (ignore item)) (push k ks)) (w-listview/virtual (w-listview-of control))) ks)
            #'<)
      (loop for k below (w-listview-count control) collect k)))

(defun w-listview-selected (control)
  "The indices of CONTROL's selected items."
  (remove-if-not (lambda (k) (logtest (w-lvitem/state (w-listview-item control k)) 2)) (w-listview-indices control)))

(defun w-listview-checkboxes? (control)
  "Whether CONTROL's items have checkboxes (LVS_EX_CHECKBOXES)."
  (logtest (w-listview/extended (w-listview-of control)) 4))

(defun w-image-list-width (handle &optional (default 16))
  "The width of the images of the image list HANDLE, or DEFAULT."
  (let ((list (w-image-list-of handle))) (if list (w-image-list/width list) default)))

(defun w-listview-parts (control k)
  "Where the parts of item K go in CONTROL's pixels: the state image's x and y (NIL: none), the image's x and y
(NIL: none), the text's x and y, and the right end the text is cut at."
  (let* ((view (w-listview-of control)) (lists (w-listview/images view))
         (state? (or (/= (aref lists 2) 0) (w-listview-checkboxes? control))))
    (destructuring-bind (x1 y1 x2 y2) (or (w-listview-item-rect control k) (list 0 0 0 0))
      (declare (ignore y2))
      (if (eq (w-listview-view control) :icon)
          (let* ((size (w-image-list-width (aref lists 0) 32))
                 (image-x (+ x1 (floor (- (- x2 x1) size) 2)))
                 (text (w-lvitem-text (w-listview-item control k) 0))
                 (text-width (min (* 8 (length text)) (- x2 x1 4))))
            (values (and state? (- image-x 16)) (+ y1 2 size -16) image-x (+ y1 2)
                    (+ x1 (floor (- (- x2 x1) text-width) 2)) (+ y1 4 size) (- x2 2)))
          (let* ((x (+ x1 2))
                 (state-x (when state? (prog1 x (incf x 18))))
                 (image-x (when (/= (aref lists 1) 0) (prog1 x (incf x (+ 2 (w-image-list-width (aref lists 1))))))))
            (values state-x y1 image-x y1 (+ x 2) y1
                    (if (eq (w-listview-view control) :report)
                        (let ((columns (w-listview/columns view)))
                          (if (plusp (length columns)) (min (- x2 2) (+ 2 (second (aref columns 0)) -2)) (- x2 2)))
                        (- x2 2))))))))

(defun w-listview-part (control k px py)
  "The part of item K of CONTROL at PX, PY: :STATE, :IMAGE or :LABEL."
  (multiple-value-bind (state-x state-y image-x image-y text-x) (w-listview-parts control k)
    (declare (ignore image-y))
    (cond ((and state-x (<= state-x px) (< px (+ state-x 16)) (<= state-y py) (< py (+ state-y 16))) :state)
          ((and image-x (<= image-x px) (< px (- text-x 2))) :image)
          (t :label))))

(defun w-paint-state-image (control canvas x y state)
  "Draw the state image of the item STATE (its bits 12-15; 0: none) of CONTROL at X, Y: from its state image list,
else a checkbox's (1 unchecked, 2 checked)."
  (let* ((index (ldb (byte 4 12) state))
         (handle (if (eq (w-control/kind control) :treeview)
                     (aref (w-tree/images (w-tree-of control)) 2)
                     (aref (w-listview/images (w-listview-of control)) 2))))
    (cond ((zerop index))
          ((/= handle 0) (w-image-list-paint canvas handle (1- index) x y))
          ((<= index 2) (w-draw-checkbox canvas (+ x 1) (+ y 1) (= index 2))))))

(defun w-draw-checkbox (canvas x y checked?)
  "Draw a 13 by 13 checkbox at X, Y of CANVAS, CHECKED? or not."
  (let ((black (w-color 0 0 0)))
    (fill-rectangle canvas x y 13 13 (w-color 255 255 255))
    (w-draw-box canvas x y 13 13 (w-color 128 128 128))
    (when checked?
      (dolist (p '((3 5) (4 6) (5 7) (6 6) (7 5) (8 4) (9 3)))
        (fill-rectangle canvas (+ x (first p)) (+ y (second p)) 1 3 black)))))

(defun w-listview-toggle-check (control k)
  "Check or uncheck item K's checkbox, telling CONTROL's parent (LVN_ITEMCHANGING, LVN_ITEMCHANGED)."
  (let ((state (w-lvitem/state (w-listview-item control k))))
    (w-listview-set-state control k (if (= (ldb (byte 4 12) state) 2) #x1000 #x2000) #xF000)))

(defun w-listview-dispinfo (control k subitem want-text? want-image? param)
  "Ask CONTROL's parent for item K's text in the column SUBITEM (WANT-TEXT?) and image (WANT-IMAGE?) by
LVN_GETDISPINFO, on the paint path; the text and the image."
  (let* ((wide? (w-control/wide control)) (size 260)
         (buffer (if want-text? (w-allocate (* 2 size) t) 0)) (text "") (image -2))
    (unwind-protect
         (w-control-notify control (if wide? -177 -150) 112
                           (lambda (block)
                             (w-put-u32 (+ block 24) (logior (if want-text? 1 0) (if want-image? 2 0)))
                             (w-put-u32 (+ block 28) k)
                             (w-put-u32 (+ block 32) subitem)
                             (w-put-u64 (+ block 48) buffer)
                             (w-put-u32 (+ block 56) (if want-text? size 0))
                             (w-put-u64 (+ block 64) param))
                           (w-notify-target control) (w-control/id control)
                           (lambda (block)
                             (when want-text?
                               (let ((pointer (w-u64 (+ block 48))))
                                 (setq text (if (or (zerop pointer) (= pointer #xFFFFFFFFFFFFFFFF)) "" (w-text-at pointer wide?)))))
                             (when want-image? (setq image (w-s32 (w-u32 (+ block 60)))))))
      (unless (zerop buffer) (w-free buffer)))
    (values text image)))

(defun w-lvitem-shown (control k item subitem)
  "Item K's (ITEM's) text in the column SUBITEM and its image as they show: asked of the program on the paint path
when they are callbacks (or the list's items are, LVS_OWNERDATA), else the last answers."
  (let* ((virtual? (w-style? control #x1000))
         (text (cond (virtual? :callback)
                     ((zerop subitem) (w-lvitem/text item))
                     (t (or (cdr (assoc subitem (w-lvitem/subitems item))) ""))))
         (image (w-lvitem/image item))
         (want-text? (eq text :callback))
         (want-image? (and (zerop subitem) (eql image -1)
                           (or (/= (aref (w-listview/images (w-listview-of control)) 0) 0)
                               (/= (aref (w-listview/images (w-listview-of control)) 1) 0)))))
    (if (and *w-painting* (or want-text? want-image?))
        (multiple-value-bind (answer answer-image) (w-listview-dispinfo control k subitem want-text? want-image? (w-lvitem/param item))
          (when (and want-text? (zerop subitem)) (setf (w-lvitem/shown item) answer))
          (values (if want-text? answer text) (if want-image? answer-image image)))
        (values (if (stringp text) text (if (zerop subitem) (or (w-lvitem/shown item) "") "")) (if (eql image -1) -2 image)))))

(defun w-listview-cancel-pending (control)
  "Forget the item a click was to edit."
  (setf (w-listview/pending (w-listview-of control)) nil)
  (w-control-kill-timer control 7))

(defun w-listview-edit-timer (control)
  "Half a second after a click on the focused item: its label is edited, unless something else happened."
  (let ((k (w-listview/pending (w-listview-of control))))
    (w-listview-cancel-pending control)
    (when (and k (w-listview-item control k) (logtest (w-lvitem/state (w-listview-item control k)) 1))
      (w-label-edit-begin control k))))

;;; ---- D160: tree views' parts, lines, checkboxes and callbacks
(defun w-tree-parts (control item)
  "Where the parts of ITEM go across CONTROL's pixels: the state image's x (NIL: none), the image's x (NIL: none)
and the text's x."
  (let* ((lists (w-tree/images (w-tree-of control)))
         (x (+ 2 (* 16 (w-tree-level control item))))
         (state-x (when (or (/= (aref lists 2) 0) (w-style? control #x100)) (prog1 x (incf x 16))))
         (image-x (when (/= (aref lists 0) 0) (prog1 x (incf x (+ 2 (w-image-list-width (aref lists 0))))))))
    (values state-x image-x (+ x 2))))

(defun w-tree-lines (canvas x y control item level color)
  "Draw ITEM's dotted lines of the tree view CONTROL, whose corner is X, in its row at Y: to its parent and
siblings, and on through the row for each ancestor that has a sibling below."
  (flet ((center (column) (+ x 2 (* 16 column) 7))
         (dots-down (cx from to) (do ((py from (1+ py))) ((>= py to)) (when (evenp (+ cx py)) (fill-rectangle canvas cx py 1 1 color))))
         (next-sibling? (i) (rest (member i (w-tvitem-siblings control i)))))
    (let ((cx (center (1- level))) (middle (+ y 8)))
      (do ((px cx (1+ px))) ((>= px (+ cx 9))) (when (evenp (+ px middle)) (fill-rectangle canvas px middle 1 1 color)))
      (dots-down cx (if (or (w-tvitem/parent item) (not (eq item (first (w-tree/roots (w-tree-of control)))))) y middle) middle)
      (when (next-sibling? item) (dots-down cx middle (+ y +w-row+)))
      (let up ((ancestor (w-tvitem/parent item)) (column (- level 2)))
        (when (and ancestor (>= column 0))
          (when (next-sibling? ancestor) (dots-down (center column) y (+ y +w-row+)))
          (up (w-tvitem/parent ancestor) (1- column)))))))

(defun w-tree-toggle-check (control item)
  "Check or uncheck ITEM's checkbox (TVS_CHECKBOXES)."
  (let ((state (w-tvitem/state item)))
    (setf (w-tvitem/state item) (logior (logandc2 state #xF000) (if (= (ldb (byte 4 12) state) 2) #x1000 #x2000)))
    (w-redraw-control control)))

(defun w-tree-dispinfo (control item want-text? want-image?)
  "Ask CONTROL's parent for ITEM's text (WANT-TEXT?) and images (WANT-IMAGE?) by TVN_GETDISPINFO, on the paint path;
the text, the image and the selected image."
  (let* ((wide? (w-control/wide control)) (size 260)
         (buffer (if want-text? (w-allocate (* 2 size) t) 0)) (text "") (image -2) (selected -2))
    (unwind-protect
         (w-control-notify control (if wide? -452 -403) 80
                           (lambda (block)
                             (w-put-u32 (+ block 24) (logior (if want-text? 1 0) (if want-image? #x22 0)))
                             (w-put-u64 (+ block 32) (w-tvitem/handle item))
                             (w-put-u32 (+ block 40) (w-tvitem/state item))
                             (w-put-u64 (+ block 48) buffer)
                             (w-put-u32 (+ block 56) (if want-text? size 0))
                             (w-put-u64 (+ block 72) (w-tvitem/param item)))
                           (w-notify-target control) (w-control/id control)
                           (lambda (block)
                             (when want-text?
                               (let ((pointer (w-u64 (+ block 48))))
                                 (setq text (if (or (zerop pointer) (= pointer #xFFFFFFFFFFFFFFFF)) "" (w-text-at pointer wide?)))))
                             (when want-image?
                               (setq image (w-s32 (w-u32 (+ block 60))) selected (w-s32 (w-u32 (+ block 64)))))))
      (unless (zerop buffer) (w-free buffer)))
    (values text image selected)))

(defun w-tvitem-shown (control item selected?)
  "ITEM's text and its image (the selected one when SELECTED?) as they show: asked of the program on the paint path
when they are callbacks, else the last answers."
  (let* ((text (w-tvitem/text item))
         (image (if selected? (w-tvitem/selected-image item) (w-tvitem/image item)))
         (want-text? (eq text :callback))
         (want-image? (and (eql image -1) (/= (aref (w-tree/images (w-tree-of control)) 0) 0))))
    (if (and *w-painting* (or want-text? want-image?))
        (multiple-value-bind (answer plain chosen) (w-tree-dispinfo control item want-text? want-image?)
          (when want-text? (setf (w-tvitem/shown item) answer))
          (values (if want-text? answer text) (if want-image? (if selected? chosen plain) image)))
        (values (w-tvitem-label item) (if (eql image -1) -2 image)))))

(defun w-tree-cancel-pending (control)
  "Forget the item a click was to edit."
  (setf (w-tree/pending (w-tree-of control)) nil)
  (w-control-kill-timer control 7))

(defun w-tree-edit-timer (control)
  "Half a second after a click on the selected item: its label is edited, unless something else happened."
  (let ((item (w-tree/pending (w-tree-of control))))
    (w-tree-cancel-pending control)
    (when (and item (eq item (w-tree/selection (w-tree-of control))))
      (w-label-edit-begin control item))))

;;; ---- D160: label editing
(defun w-label-edit-owner (control)
  "The list or tree view whose label CONTROL, an EDIT control, edits, or NIL."
  (let ((extra (w-control/extra control))) (and (consp extra) (eq (first extra) :label-edit) (second extra))))

(defun w-label-edit-of (control)
  "The EDIT control editing a label of the list or tree view CONTROL, or NIL."
  (case (w-control/kind control)
    (:listview (w-listview/edit (w-listview-of control)))
    (:treeview (w-tree/edit (w-tree-of control)))
    (t nil)))

(defun w-label-notify (control item code text)
  "Send CONTROL's parent the label notification CODE for ITEM (a list view's index, a tree view's W-TVITEM): an
NMLVDISPINFO or NMTVDISPINFO with TEXT (NIL: pszText NULL); the answer."
  (let* ((wide? (w-control/wide control)) (tree? (eq (w-control/kind control) :treeview))
         (buffer (if text (w-allocate (* 2 (1+ (length text))) t) 0)))
    (unless (zerop buffer) (w-control-text-out text buffer (1+ (length text)) wide?))
    (unwind-protect
         (w-control-notify control code (if tree? 80 112)
                           (lambda (block)
                             (if tree?
                                 (progn (w-put-u32 (+ block 24) #x1D)                 ; TVIF_TEXT TVIF_PARAM TVIF_STATE TVIF_HANDLE
                                        (w-put-u64 (+ block 32) (w-tvitem/handle item))
                                        (w-put-u32 (+ block 40) (w-tvitem/state item))
                                        (w-put-u64 (+ block 48) buffer)
                                        (w-put-u32 (+ block 56) (if text (1+ (length text)) 0))
                                        (w-put-u64 (+ block 72) (w-tvitem/param item)))
                                 (progn (w-put-u32 (+ block 24) #xD)                  ; LVIF_TEXT LVIF_PARAM LVIF_STATE
                                        (w-put-u32 (+ block 28) item)
                                        (w-put-u32 (+ block 36) (w-lvitem/state (w-listview-item control item)))
                                        (w-put-u64 (+ block 48) buffer)
                                        (w-put-u32 (+ block 56) (if text (1+ (length text)) 0))
                                        (w-put-u64 (+ block 64) (w-lvitem/param (w-listview-item control item)))))))
      (unless (zerop buffer) (w-free buffer)))))

(defun w-label-edit-rect (control item)
  "Where the EDIT control for ITEM's label goes, x, y and width in CONTROL's pixels."
  (if (eq (w-control/kind control) :treeview)
      (let* ((row (- (position item (w-tree-visible control)) (w-tree/top (w-tree-of control))))
             (text-x (nth-value 2 (w-tree-parts control item))))
        (list (- text-x 3) (+ 2 (* row +w-row+) -2)
              (max 16 (min (- (w-control/width control) text-x 2) (max 64 (+ 24 (* 8 (length (w-tvitem-label item)))))))))
      (multiple-value-bind (state-x state-y image-x image-y text-x text-y limit) (w-listview-parts control item)
        (declare (ignore state-x state-y image-x image-y))
        (let ((width (max 48 (+ 24 (* 8 (length (w-lvitem-text (w-listview-item control item) 0)))))))
          (if (eq (w-listview-view control) :icon)
              (destructuring-bind (x1 y1 x2 y2) (w-listview-item-rect control item)
                (declare (ignore y1 y2))
                (list x1 (- text-y 2) (- x2 x1)))
              (list (- text-x 3) (- text-y 2) (max 16 (min width (- limit text-x -6) (- (w-control/width control) text-x 2)))))))))

(defun w-label-edit-begin (control item)
  "Edit the label of ITEM (a list view's index, a tree view's W-TVITEM) of CONTROL: LVN_BEGINLABELEDIT or
TVN_BEGINLABELEDIT first, a true answer refusing; then an EDIT control over the label inside CONTROL, holding its
text all selected, with the focus.  Its handle, or 0."
  (w-label-edit-end control nil t)
  (let* ((tree? (eq (w-control/kind control) :treeview)) (wide? (w-control/wide control))
         (text (if tree? (w-tvitem-label item) (w-lvitem-text (w-listview-item control item) 0))))
    (if (or (and tree? (null (position item (w-tree-visible control))))
            (/= (w-label-notify control item (if tree? (if wide? -459 -410) (if wide? -175 -105)) text) 0))
        0
        (progn
          (if tree? (w-tree-ensure-visible control item) (w-listview-ensure-visible control item))
          (w-redraw-control control)
          (destructuring-bind (x y width) (w-label-edit-rect control item)
            (let* ((handle (w-create-control "EDIT" text #x50800080 x y width (+ +w-row+ 4) (w-control/handle control) 0 wide?))
                   (edit (and (/= handle 0) (w-control-of handle))))
              (if (null edit)
                  0
                  (progn
                    (setf (w-control/extra edit) (list :label-edit control item))
                    (if tree? (setf (w-tree/edit (w-tree-of control)) edit) (setf (w-listview/edit (w-listview-of control)) edit))
                    (w-give-focus edit)
                    (w-send-control edit #xB1 0 #xFFFFFFFFFFFFFFFF)               ; EM_SETSEL: all of it
                    handle))))))))

(defun w-label-edit-end (control commit? refocus?)
  "End editing CONTROL's label, if one is being edited: LVN_ENDLABELEDIT or TVN_ENDLABELEDIT with the new text
(COMMIT?) or none, a true answer taking the text; the EDIT control goes, and the focus comes back to CONTROL when
REFOCUS? (Enter, Escape; not when the edit lost it).  Whether one was."
  (let ((edit (w-label-edit-of control)))
    (when edit
      (let* ((tree? (eq (w-control/kind control) :treeview)) (wide? (w-control/wide control))
             (item (third (w-control/extra edit)))
             (text (and commit? (w-control/text edit))))
        (if tree? (setf (w-tree/edit (w-tree-of control)) nil) (setf (w-listview/edit (w-listview-of control)) nil))
        (let ((answer (w-label-notify control item (if tree? (if wide? -460 -411) (if wide? -176 -106)) text)))
          (when (and text (/= answer 0))
            (if tree?
                (when (stringp (w-tvitem/text item)) (setf (w-tvitem/text item) text))
                (let ((it (w-listview-item control item)))
                  (when (and it (stringp (w-lvitem/text it))) (w-lvitem-set-text it 0 text))))))
        (when refocus? (w-give-focus control))
        (w-destroy-control edit)
        (w-redraw-control control)
        t))))

(defun w-label-edit-message (edit message wparam)
  "MESSAGE to EDIT, which edits a label: Enter takes the text, Escape drops it, losing the focus takes it, and the
characters Enter, Escape and Tab do nothing more; its answer, or NIL for the EDIT control's own way."
  (let ((owner (w-label-edit-owner edit)))
    (when (and owner (eq edit (w-label-edit-of owner)))
      (case message
        (#x100 (case (ldb (byte 16 0) wparam)                                     ; WM_KEYDOWN
                 (13 (w-label-edit-end owner t t) 0)
                 (27 (w-label-edit-end owner nil t) 0)
                 (t nil)))
        (#x102 (if (member (ldb (byte 16 0) wparam) '(9 10 13 27)) 0 nil))         ; WM_CHAR
        (#x87 #x8D)                                                                ; WM_GETDLGCODE: every key, characters
        (#x8 (w-label-edit-end owner t nil) 0)                                     ; WM_KILLFOCUS
        (t nil)))))

;;; ---- D160: control timers, KillTimer
(defun w-control-set-timer (control id milliseconds)
  "Start (or restart) CONTROL's timer ID: WM_TIMER to it every MILLISECONDS."
  (let ((gui (current-w-gui)) (handle (w-control/handle control)))
    (setf (w-gui/timers gui)
          (append (remove-if (lambda (timer) (and (eql (first timer) handle) (eql (second timer) id))) (w-gui/timers gui))
                  (list (list handle id milliseconds 0
                              (+ (get-internal-real-time) (floor (* milliseconds internal-time-units-per-second) 1000))))))))

(defun w-control-kill-timer (control id)
  "Stop CONTROL's timer ID (NIL: all of them)."
  (let ((gui (current-w-gui)) (handle (w-control/handle control)))
    (setf (w-gui/timers gui)
          (remove-if (lambda (timer) (and (eql (first timer) handle) (or (null id) (eql (second timer) id)))) (w-gui/timers gui)))))

(define-win32 w-kill-timer ("user32.dll" "KillTimer") (hwnd id)
  "Stop the timer ID of HWND (or the timer SetTimer gave ID for 0); whether there was one."
  (let* ((gui (current-w-gui)) (old (w-gui/timers gui)))
    (setf (w-gui/timers gui) (remove-if (lambda (timer) (and (eql (first timer) hwnd) (eql (second timer) id))) old))
    (if (= (length old) (length (w-gui/timers gui))) 0 1)))

;;; ---- D160: tooltips' delays, lines, titles and balloons
(defun w-tips-cancel (control)
  "Forget the tool waiting for its tip."
  (setf (w-tips/pending (w-tips-of control)) nil)
  (w-control-kill-timer control 1))

(defun w-tips-timer (control id)
  "CONTROL's timer ID fired: 1, the initial (or reshow) delay is over and the waiting tool's tip shows; 2, the tip
showing has been up its autopop delay and goes."
  (let ((tips (w-tips-of control)))
    (case id
      (1 (let ((pending (w-tips/pending tips)))
           (w-tips-cancel control)
           (when (and pending (w-tips/active tips) (member (first pending) (w-tips/tools tips)))
             (apply #'w-tip-show control pending))))
      (2 (w-control-kill-timer control 2)
         (let ((shown (w-tips/shown tips)))
           (when (and shown (not (logtest (w-tool/flags shown) #x20))) (w-tip-hide control t)))))))

(defun w-tip-lines (text max-width)
  "TEXT's lines in a tip: one line, line breaks left out, when MAX-WIDTH is negative; else broken at its line
breaks and between words to MAX-WIDTH pixels (8 a character)."
  (let ((text (remove #\Return text)))
    (if (< max-width 0)
        (list (substitute #\Space #\Newline text))
        (let ((columns (max 1 (floor (- max-width 8) 8))))
          (mapcan (lambda (paragraph)
                    (let ((lines '()) (line ""))
                      (dolist (word (split-sequence-of #\Space paragraph))
                        (let ((candidate (if (string= line "") word (concatenate 'string line " " word))))
                          (if (and (> (length candidate) columns) (string/= line ""))
                              (progn (push line lines) (setq line word))
                              (setq line candidate))))
                      (reverse (cons line lines))))
                  (split-sequence-of #\Newline text))))))

(defun w-tip-icon (icon)
  "The 16 by 16 W-ICON of a tip's title icon ICON: TTI_INFO 1, TTI_WARNING 2, TTI_ERROR 3, or an icon's handle;
NIL for none."
  (case icon
    (0 nil)
    (1 (w-stock-icon 32516 16)) (2 (w-stock-icon 32515 16)) (3 (w-stock-icon 32513 16))
    (t (let ((object (w-object icon))) (and (w-icon? object) (w-icon-sized object 16 16))))))

(defun w-tip-paint (control)
  "Draw the tip of the tooltip CONTROL that shows: a box, a balloon under TTS_BALLOON (rounded, its stem up to the
point it is for), its title in bold with its icon, its lines."
  (let* ((tips (w-tips-of control)) (canvas (w-screen))
         (paper (w-color 255 255 225)) (black (w-color 0 0 0))
         (balloon? (w-style? control #x40)) (title (w-tips/title tips)) (pad (if balloon? 8 4)))
    (destructuring-bind (left top right bottom) (w-tips/rect tips)
      (let ((body-top (if balloon? (+ top 10) top)) (width (- right left)))
        (if balloon?
            (progn
              ;; the stem, from the top edge up to the point
              (dotimes (k 10)
                (fill-rectangle canvas (+ left 16) (- body-top k 1) (max 1 (- 10 k)) 1 paper)
                (fill-rectangle canvas (+ left 16) (- body-top k 1) 1 1 black)
                (fill-rectangle canvas (+ left 16 (max 1 (- 10 k)) -1) (- body-top k 1) 1 1 black))
              ;; the body, its corners cut
              (fill-rectangle canvas (+ left 3) body-top (- width 6) 1 black)
              (fill-rectangle canvas (+ left 3) (1- bottom) (- width 6) 1 black)
              (fill-rectangle canvas left (+ body-top 3) 1 (- bottom body-top 6) black)
              (fill-rectangle canvas (1- right) (+ body-top 3) 1 (- bottom body-top 6) black)
              (fill-rectangle canvas (+ left 1) (+ body-top 1) (- width 2) (- bottom body-top 2) paper)
              (dolist (corner (list (list (+ left 1) (+ body-top 1)) (list (- right 3) (+ body-top 1))
                                    (list (+ left 1) (- bottom 3)) (list (- right 3) (- bottom 3))))
                (destructuring-bind (cx cy) corner
                  (fill-rectangle canvas cx cy 2 2 black)))
              (fill-rectangle canvas (+ left 17) body-top 8 1 paper))
            (progn
              (fill-rectangle canvas left top width (- bottom top) paper)
              (w-draw-box canvas left top width (- bottom top) black)))
        (let ((y (+ body-top 2)))
          (when (plusp (length title))
            (let ((icon (w-tip-icon (w-tips/icon tips))) (x (+ left pad)))
              (when icon
                (blend-image canvas x (+ y 1) 16 16 (w-octet-vector (w-icon/pixels icon)) (w-octet-vector (w-icon/alpha icon)))
                (incf x 20))
              (draw-string canvas x (+ y 1) title :foreground black :background paper)
              (draw-string canvas (1+ x) (+ y 1) title :foreground black :background paper)
              (incf y 20)))
          (dolist (line (w-tips/lines tips))
            (draw-string canvas (+ left pad) y line :foreground black :background paper)
            (incf y 16))
          ;; links blue and underlined (D161)
          (dolist (place (w-tip-link-places control))
            (destructuring-bind (lx ly text) place
              (draw-string canvas lx ly text :foreground (w-color 0 102 204) :background paper)
              (fill-rectangle canvas lx (+ ly 14) (* 8 (length text)) 1 (w-color 0 102 204)))))))))

(defun w-inside? (rect x y)
  "Whether X, Y is inside RECT, (x1 y1 x2 y2) or NIL."
  (and rect (<= (first rect) x) (< x (third rect)) (<= (second rect) y) (< y (fourth rect))))

(defun w-tip-link-places (control)
  "Where the links of the tip of CONTROL that shows are on the screen: (x y text) each, a link found on the first
line holding its text (D161)."
  (let* ((tips (w-tips-of control)) (rect (w-tips/rect tips)) (text (w-tips/text tips))
         (pad (if (w-style? control #x40) 8 4))
         (top (+ (second rect) (if (w-style? control #x40) 10 0) 2 (if (plusp (length (w-tips/title tips))) 20 0))))
    (when rect
      (remove nil
              (mapcar (lambda (link)
                        (let ((label (subseq text (first link) (second link))))
                          (loop for line in (w-tips/lines tips) for row from 0
                                for at = (search label line)
                                when at return (list (+ (first rect) pad (* 8 at)) (+ top (* 16 row)) label))))
                      (w-tips/links tips))))))

(defun w-tip-link-at (control x y)
  "Whether the screen point X, Y is on a link of CONTROL's tip."
  (some (lambda (place)
          (destructuring-bind (lx ly text) place
            (and (<= lx x) (< x (+ lx (* 8 (length text)))) (<= ly y) (< y (+ ly 16)))))
        (w-tip-link-places control)))

(defun w-tip-covers? (x y)
  "Whether a tip with links that shows covers the screen point X, Y: the mouse there is the tip's (D161)."
  (let ((covered nil))
    (maphash (lambda (handle control)
               (declare (ignore handle))
               (when (eq (w-control/kind control) :tooltip)
                 (let* ((tips (w-tips-of control)) (shown (w-tips/shown tips)))
                   (when (and shown (logtest (w-tool/flags shown) #x1000) (w-inside? (w-tips/rect tips) x y))
                     (setq covered t)))))
             *w-controls*)
    covered))

;;; ---- SysLink controls (D161)

(defun w-link-of (control)
  "CONTROL's W-LINK."
  (w-control/extra control))

(defun w-link-index-at (control px)
  "The index of the link of CONTROL at PX in its pixels (one line of 8-pixel characters from 2), or NIL."
  (let ((column (floor (- px 2) 8)))
    (position-if (lambda (link) (and (<= (first link) column) (< column (second link)))) (w-link/links (w-link-of control)))))

(defun w-paint-link (control canvas x y width height ink face)
  "Draw the SysLink CONTROL at X, Y of CANVAS: its text in INK on FACE, its links blue and underlined, the focused
one boxed while it has the focus."
  (let* ((link (w-link-of control)) (text (w-link/text link)) (blue (w-color 0 102 204)) (right (+ x width -1)))
    (fill-rectangle canvas x y width height face)
    (w-draw-label canvas (+ x 2) (+ y 2) right text nil ink face)
    (dolist (l (w-link/links link))
      (destructuring-bind (start end id url) l
        (declare (ignore id url))
        (let ((lx (+ x 2 (* 8 start))))
          (when (< lx right)
            (w-draw-label canvas lx (+ y 2) right (subseq text start end) nil blue face)
            (fill-rectangle canvas lx (+ y 16) (min (* 8 (- end start)) (- right lx)) 1 blue)))))))

(defun w-link-notify (control k code)
  "Tell CONTROL's parent that its link K was clicked (NM_CLICK) or entered (NM_RETURN): an NMLINK."
  (let ((l (nth k (w-link/links (w-link-of control)))))
    (when l
      (destructuring-bind (start end id url) l
        (declare (ignore start end))
        (w-control-notify control code 4304
                          (lambda (block)
                            (w-put-u32 (+ block 24) 3)                              ; LIF_ITEMINDEX | LIF_STATE
                            (w-put-u32 (+ block 28) k)
                            (w-control-text-out id (+ block 40) 48 t)
                            (w-control-text-out url (+ block 136) 2084 t)))))))

(defun w-link-press (control px py)
  "The left button goes down at PX, PY of the SysLink CONTROL: on a link, it takes the focus and NM_CLICK."
  (declare (ignore py))
  (let ((k (w-link-index-at control px)))
    (when k
      (setf (w-link/focus (w-link-of control)) k)
      (w-redraw-control control)
      (w-link-notify control k -2))))

(defun w-put-litem (control address)
  "Fill in the LITEM at ADDRESS for its link (iLink) as its mask asks: state, ID and URL; whether it is one."
  (let* ((b (w-read address 16)) (mask (little-endian-u32 b 0)) (k (w-s32 (little-endian-u32 b 4)))
         (l (and (>= k 0) (nth k (w-link/links (w-link-of control))))))
    (when l
      (destructuring-bind (start end id url) l
        (declare (ignore start end))
        (when (logtest mask 2) (w-put-u32 (+ address 8) (if (= k (w-link/focus (w-link-of control))) 1 0)))
        (when (logtest mask 4) (w-control-text-out id (+ address 16) 48 t))
        (when (logtest mask 8) (w-control-text-out url (+ address 112) 2084 t))
        t))))

(defun w-link-message (control message wparam lparam)
  "MESSAGE sent to the SysLink CONTROL (LM_*): its result, or NIL."
  (declare (ignore wparam))
  (case message
    (#x700 (let ((k (w-link-index-at control (w-s32 (w-u32 lparam)))))            ; LM_HITTEST
             (if k
                 (progn (w-put-u32 (+ lparam 8) 1) (w-put-u32 (+ lparam 12) k) (w-put-litem control (+ lparam 8)) 1)
                 0)))
    (#x701 (let ((height 20))                                                       ; LM_GETIDEALHEIGHT/SIZE
             (when (/= lparam 0)
               (w-put-u32 lparam (+ 4 (* 8 (length (w-link/text (w-link-of control))))))
               (w-put-u32 (+ lparam 4) height))
             height))
    (#x702 1)                                                                       ; LM_SETITEM
    (#x703 (if (w-put-litem control lparam) 1 0))                                   ; LM_GETITEM
    (t nil)))

(defun win32-tooltip-shape (handle)
  "The tip the tooltip HANDLE shows, for tests: (lines title balloon? width height), or NIL."
  (let* ((control (w-control-of handle)) (tips (and control (w-tips-of control))))
    (when (and tips (w-tips/rect tips))
      (destructuring-bind (left top right bottom) (w-tips/rect tips)
        (list (w-tips/lines tips) (w-tips/title tips) (and (w-style? control #x40) t) (- right left) (- bottom top))))))

(import '(win32-tooltip-shape) "COMMON-LISP-USER")

;;; ---- for tests and the listener

(defun win32-tooltip ()
  "The tip showing on the screen, (text x y), or NIL."
  (some (lambda (control)
          (and (eq (w-control/kind control) :tooltip)
               (let ((tips (w-tips-of control)))
                 (and (w-tips/shown tips) (list (w-tips/text tips) (first (w-tips/rect tips)) (second (w-tips/rect tips)))))))
        (let ((controls '())) (maphash (lambda (handle control) (declare (ignore handle)) (push control controls)) *w-controls*) controls)))

(defun win32-common-state (handle)
  "The state of the common control HANDLE, for tests: a list view's items, (texts selected? focused?) each, and
(D160) its check (NIL: no checkbox, else whether checked); a tree view's rows in sight, (depth text expanded?
selected?) each, and its check; a tab control's (selection texts)."
  (let ((control (w-control-of handle)))
    (when control
      (case (w-control/kind control)
        (:listview (mapcar (lambda (k)
                             (let ((item (w-listview-item control k)))
                               (append (list (cons (w-lvitem-text item 0)
                                                   (loop for j from 1 below (length (w-listview/columns (w-listview-of control)))
                                                         collect (w-lvitem-text item j)))
                                             (logtest (w-lvitem/state item) 2) (logtest (w-lvitem/state item) 1))
                                       (and (w-listview-checkboxes? control) (list (= (ldb (byte 4 12) (w-lvitem/state item)) 2))))))
                           (if (w-style? control #x1000)
                               (sort (copy-list (w-listview-indices control)) #'<)
                               (loop for k below (w-listview-count control) collect k))))
        (:treeview (mapcar (lambda (item)
                             (append (list (w-tvitem-depth item) (w-tvitem-label item) (w-tvitem-expanded? item)
                                           (eq item (w-tree/selection (w-tree-of control))))
                                     (and (w-style? control #x100) (list (= (ldb (byte 4 12) (w-tvitem/state item)) 2)))))
                           (w-tree-visible control)))
        (:tab (list (w-tabs/selection (w-tabs-of control)) (map 'list #'car (w-tabs/items (w-tabs-of control)))))
        (t nil)))))

(defun win32-common-row (handle k)
  "The screen point in the middle of row K (from the top in sight) of the list view or tree view HANDLE (item K's
cell, from the first in sight, in a list view's other views), or of tab K of the tab control HANDLE."
  (let ((control (w-control-of handle)))
    (multiple-value-bind (x y width) (w-control-rect control)
      (destructuring-bind (x1 y1 x2 y2) (w-client-rect (w-dialog/window (w-control/dialog control)))
        (declare (ignore x2 y2))
        (case (w-control/kind control)
          (:listview (if (eq (w-listview-view control) :report)
                         (list (+ x1 x 24) (+ y1 y (w-listview-rows-top control) (* k +w-row+) 8))
                         (let ((rect (w-listview-item-rect control (+ k (w-listview-first control)))))
                           (if rect
                               (list (+ x1 x (floor (+ (first rect) (third rect)) 2)) (+ y1 y (floor (+ (second rect) (fourth rect)) 2)))
                               (list (+ x1 x) (+ y1 y))))))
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
