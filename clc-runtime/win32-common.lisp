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
;;;; The kinds live in their own files, loaded after this one: list views (win32-listview.lisp), tree views
;;;; (win32-treeview.lisp), tab controls (win32-tabs.lisp), and tooltips and SysLink controls (win32-tooltips.lisp).
;;;; This file has their state's structures, what the four share (painting, presses, keys, messages, WM_NOTIFY), the
;;;; program's drawing on the paint path, label editing, control timers, the functions for tests and the listener,
;;;; and the keyboard's state.

(in-package "DJOS-SYSTEM")

;;; Styles of the common controls
(defconstant +w-lvs-singlesel+ 4 "LVS_SINGLESEL.")
(defconstant +w-lvs-showselalways+ 8 "LVS_SHOWSELALWAYS.")
(defconstant +w-lvs-sortascending+ #x10 "LVS_SORTASCENDING.")
(defconstant +w-lvs-sortdescending+ #x20 "LVS_SORTDESCENDING.")
(defconstant +w-lvs-editlabels+ #x200 "LVS_EDITLABELS.")
(defconstant +w-lvs-ownerdrawfixed+ #x400 "LVS_OWNERDRAWFIXED.")
(defconstant +w-lvs-alignleft+ #x800 "LVS_ALIGNLEFT.")
(defconstant +w-lvs-ownerdata+ #x1000 "LVS_OWNERDATA: a virtual list, whose texts its parent keeps.")
(defconstant +w-lvs-nocolumnheader+ #x4000 "LVS_NOCOLUMNHEADER.")
(defconstant +w-tvs-hasbuttons+ 1 "TVS_HASBUTTONS.")
(defconstant +w-tvs-haslines+ 2 "TVS_HASLINES.")
(defconstant +w-tvs-linesatroot+ 4 "TVS_LINESATROOT.")
(defconstant +w-tvs-editlabels+ 8 "TVS_EDITLABELS.")
(defconstant +w-tvs-showselalways+ #x20 "TVS_SHOWSELALWAYS.")
(defconstant +w-tvs-checkboxes+ #x100 "TVS_CHECKBOXES.")
(defconstant +w-tcs-ownerdrawfixed+ #x2000 "TCS_OWNERDRAWFIXED.")
(defconstant +w-tts-balloon+ #x40 "TTS_BALLOON.")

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
  (parent nil :read-only t) text param state children-flag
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
    (:combo (w-close-list control))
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
      (or (w-window-text address wide?) "")))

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
        ((w-style? control (if (eq (w-control/kind control) :listview) +w-lvs-showselalways+ +w-tvs-showselalways+))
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

(defconstant +w-row+ 16 "The height in pixels of a row of a list view or tree view.")

;;; ---- D160: the program draws, on the paint path
(defun w-common-calls-program? (control)
  "Whether drawing CONTROL calls the program (D160), and so happens on the paint path only: list and tree views
(NM_CUSTOMDRAW, texts and images asked for, owner drawing) and tab controls their owners draw."
  (case (w-control/kind control)
    ((:listview :treeview) t)
    (:tab (w-style? control +w-tcs-ownerdrawfixed+))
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
         (buffer (if text (w-new-window-text text wide?) 0)))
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
  (let* ((handle (w-control/handle control)) (gui (or (w-handle-gui handle) (current-w-gui))))
    (setf (w-gui/timers gui)
          (append (remove-if (lambda (timer) (and (eql (first timer) handle) (eql (second timer) id))) (w-gui/timers gui))
                  (list (list handle id milliseconds 0
                              (+ (get-internal-real-time) (floor (* milliseconds internal-time-units-per-second) 1000))))))))

(defun w-control-kill-timer (control id)
  "Stop CONTROL's timer ID (NIL: all of them)."
  (let* ((handle (w-control/handle control)) (gui (or (w-handle-gui handle) (current-w-gui))))
    (setf (w-gui/timers gui)
          (remove-if (lambda (timer) (and (eql (first timer) handle) (or (null id) (eql (second timer) id)))) (w-gui/timers gui)))))

(define-win32 w-kill-timer ("user32.dll" "KillTimer") (hwnd id)
  "Stop the timer ID of HWND (or the timer SetTimer gave ID for 0); whether there was one."
  (let* ((gui (or (w-handle-gui hwnd) (current-w-gui))) (old (w-gui/timers gui)))
    (setf (w-gui/timers gui) (remove-if (lambda (timer) (and (eql (first timer) hwnd) (eql (second timer) id))) old))
    (if (= (length old) (length (w-gui/timers gui))) 0 1)))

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
                                                   (map-range 1 (length (w-listview/columns (w-listview-of control)))
                                                     (lambda (j) (w-lvitem-text item j))))
                                             (logtest (w-lvitem/state item) 2) (logtest (w-lvitem/state item) 1))
                                       (and (w-listview-checkboxes? control) (list (= (ldb (byte 4 12) (w-lvitem/state item)) 2))))))
                           (if (w-style? control +w-lvs-ownerdata+)
                               (sort (copy-list (w-listview-indices control)) #'<)
                               (map-range 0 (w-listview-count control) #'identity))))
        (:treeview (mapcar (lambda (item)
                             (append (list (w-tvitem-depth item) (w-tvitem-label item) (w-tvitem-expanded? item)
                                           (eq item (w-tree/selection (w-tree-of control))))
                                     (and (w-style? control +w-tvs-checkboxes+) (list (= (ldb (byte 4 12) (w-tvitem/state item)) 2)))))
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

(define-win32 w-get-keyboard-state ("user32.dll" "GetKeyboardState") (keys)
  "Write the 256 virtual keys' states: bit 7 set while a key is down."
  (w-write keys (let ((b (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)))
                  (dotimes (vk 256) (when (w-key-down? vk) (setf (aref b vk) #x80)))
                  b))
  1)

(define-win32 w-set-keyboard-state ("user32.dll" "SetKeyboardState") (keys)
  "Take the 256 virtual keys' states, bit 7 of each, for this thread and those attached to it."
  (let ((b (w-read keys 256)))
    (setf (w-gui/keys (current-w-gui))
          (remove-if-not (lambda (vk) (logbitp 7 (aref b vk))) (map-range 0 256 #'identity))))
  1)

(define-win32 w-get-key-state ("user32.dll" "GetKeyState" "GetAsyncKeyState") ((vk :int))
  "The state of the virtual key VK: bit 15 set while it is down (a negative SHORT)."
  (if (w-key-down? vk) #xFFFF8000 0))

;;; ---- what the list and tree views share

(defun w-call-with-custom-drawing (control ink field receiver)
  "Paint CONTROL, whose text and background are the pixels INK and FIELD, by RECEIVER, between the first and the last stage of
NM_CUSTOMDRAW (D160).  RECEIVER takes CONTROL's DC, NIL off the paint path, and the parent's CDRF_ answer to the first."
  (let ((dc (and *w-painting* (w-control-dc control)))
        (whole (list 0 0 (w-control/width control) (w-control/height control)))
        (colors (cons (w-pixel-colorref ink) (w-pixel-colorref field))))
    (unwind-protect
         (let ((answer (if dc (w-custom-draw control 1 dc whole 0 0 0 colors) 0)))
           (funcall receiver dc answer)
           (when (and dc (logtest answer #x10))                                       ; CDRF_NOTIFYPOSTPAINT
             (w-custom-draw control 2 dc whole 0 0 0 colors)))
      (when dc (w-forget-dc dc)))))

(defun w-ask-display-info (control code size mask want-text? writer reader)
  "Ask CONTROL's parent by the notification CODE, LVN_ or TVN_GETDISPINFO, whose block has SIZE bytes, for what MASK says, on
the paint path: the text, \"\" unless WANT-TEXT?.  WRITER names the item in the block; READER takes the rest of the answer."
  (let* ((wide? (w-control/wide control)) (room 260) (text "")
         (buffer (if want-text? (w-allocate (* 2 room) t) 0)))
    (unwind-protect
         (w-control-notify control code size
                           (lambda (block)
                             (w-put-u32 (+ block 24) mask)
                             (funcall writer block)
                             (w-put-u64 (+ block 48) buffer)
                             (w-put-u32 (+ block 56) (if want-text? room 0)))
                           (w-notify-target control) (w-control/id control)
                           (lambda (block)
                             (when want-text?
                               (let ((pointer (w-u64 (+ block 48))))
                                 (setq text (if (or (zerop pointer) (= pointer #xFFFFFFFFFFFFFFFF)) "" (w-text-at pointer wide?)))))
                             (funcall reader block)))
      (unless (zerop buffer) (w-free buffer)))
    text))
