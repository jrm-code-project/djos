;;; -*- mode: lisp; -*-
;;;; comctl32's tree views (SysTreeView32) for Win32 programs (D159; split from win32-common.lisp, which has their
;;;; state, W-TREE and W-TVITEM): items under items, expanded and collapsed by their buttons, double clicks and keys;
;;;; their parts, lines, checkboxes and callbacks (D160) and the drop highlight (D161).

(in-package "DJOS-SYSTEM")

;;; ---- tree views (SysTreeView32)

(defconstant +w-tvi-root+ (- #x10000) "TVI_ROOT.")
(defconstant +w-tvi-first+ (- #xFFFF) "TVI_FIRST.")
(defconstant +w-tvi-sort+ (- #xFFFD) "TVI_SORT.")

(declaim (inline w-tree-of))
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
             (mapc (lambda (item row) (w-paint-tvitem control canvas x y item row ink field focus? dc answer))
                   (nthcdr (w-tree/top tree) rows)
                   (map-range 0 (w-tree-rows control) #'identity)))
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
