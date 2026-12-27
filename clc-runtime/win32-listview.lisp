;;; -*- mode: lisp; -*-
;;;; comctl32's list views (SysListView32) for Win32 programs (D159; win32-common.lisp has their
;;;; state, W-LISTVIEW, and what all the common controls share): report view's columns, header and grid lines; the
;;;; icon, small-icon, list and tile views, item images, state images and checkboxes (D160); virtual lists
;;;; (LVS_OWNERDATA); groups (D161, D162, D163), work areas and drag images.

(in-package "DJOS-SYSTEM")

;;; ---- list views (SysListView32)

(declaim (inline w-listview-of))
(defun w-listview-of (control)
  "CONTROL's W-LISTVIEW."
  (w-control/extra control))

(defun w-listview-report? (control)
  "Whether CONTROL shows report view (LVS_REPORT, or LVM_SETVIEW's LV_VIEW_DETAILS)."
  (eq (w-listview-view control) :report))

(defun w-listview-header? (control)
  "Whether CONTROL shows a header: report view without LVS_NOCOLUMNHEADER."
  (and (w-listview-report? control) (not (w-style? control +w-lvs-nocolumnheader+))))

(defun w-listview-rows-top (control)
  "Where CONTROL's first row starts, in its own pixels."
  (if (w-listview-header? control) 22 2))

(defun w-listview-rows (control)
  "The rows of cells CONTROL shows."
  (nth-value 1 (w-listview-grid control)))

(defun w-listview-count (control)
  "The number of CONTROL's items: an LVS_OWNERDATA list's count (D160)."
  (if (w-style? control +w-lvs-ownerdata+)
      (w-listview/virtual-count (w-listview-of control))
      (length (w-listview/items (w-listview-of control)))))

(defun w-listview-item (control k)
  "CONTROL's item K, or NIL; an LVS_OWNERDATA list makes one for K the first time, its text and image asked for."
  (let ((view (w-listview-of control)))
    (cond ((not (and (integerp k) (< -1 k (w-listview-count control)))) nil)
          ((w-style? control +w-lvs-ownerdata+)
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
  "Draw the list view CONTROL, its items as its view shows them, after LVN_ODCACHEHINT for an LVS_OWNERDATA list."
  (let* ((view (w-listview-of control))
         (count (w-listview-count control)) (first (w-listview-first control))
         (last (min count (+ first (w-listview-page control))))
         (rows-top (w-listview-rows-top control)) (gray (w-color 192 192 192))
         (report? (eq (w-listview-view control) :report))
         (grid? (and report? (logtest (w-listview/extended view) 1))))
    (w-call-with-custom-drawing
     control ink field
     (lambda (dc answer)
       (when (and dc (w-style? control +w-lvs-ownerdata+) (< first last))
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
               (mapc (lambda (line row)
                       (if (integerp line)
                           (w-paint-lvitem control canvas x y line ink field focus? dc answer)
                           (w-paint-group-header canvas (+ x 2) (+ y rows-top (* row +w-row+)) (+ x width -2) (third line) field
                                                 (w-listview-group-state control (second line)))))
                     (nthcdr (w-listview/top view) (w-listview-lines control))
                     (map-range 0 (w-listview-page control) #'identity))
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
            (w-draw-bevel canvas x y width height nil))))))))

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
          (let ((taken (logand mask state (logior 1 (if (w-style? control +w-lvs-singlesel+) 2 0)))))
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
                     (map-range first (min (w-listview-count control) (+ first (w-listview-page control))) #'identity))))
        (or (find-if (lambda (k)
                       (destructuring-bind (x1 y1 x2 y2) (w-listview-item-rect control k)
                         (and (<= x1 px) (< px x2) (<= y1 py) (< py y2))))
                     ks)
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
             (ctrl? (and (not (w-style? control +w-lvs-singlesel+)) (member 17 (w-gui/keys (current-w-gui)))))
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
                    (when (and again? (w-style? control +w-lvs-editlabels+) (eq (w-listview-part control k px py) :label))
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
            ((and (= vk 113) (>= focus 0) (w-style? control +w-lvs-editlabels+)) (w-label-edit-begin control focus))
            ((and (= vk 13) (>= focus 0)) (w-listview-activate control -114 focus 0 0))))))

(defun w-read-lvitem (address)
  "The LVITEM at ADDRESS: mask, item, subitem, state, state mask, text address (:CALLBACK for LPSTR_TEXTCALLBACK),
text size, lParam and image."
  (let ((b (w-read address 48)))
    (values (little-endian-u32 b 0) (int32 (little-endian-u32 b 4)) (int32 (little-endian-u32 b 8))
            (little-endian-u32 b 12) (little-endian-u32 b 16)
            (if (= (u64 b 24) #xFFFFFFFFFFFFFFFF) :callback (u64 b 24))
            (int32 (little-endian-u32 b 32)) (u64 b 40) (int32 (little-endian-u32 b 36)))))

(defun w-listview-insert (control address wide?)
  "Insert the item the LVITEM at ADDRESS describes, sorted under LVS_SORTASCENDING or LVS_SORTDESCENDING; its
index (-1 for an LVS_OWNERDATA list, whose items are its count)."
  (multiple-value-bind (mask k subitem state state-mask text size param image) (w-read-lvitem address)
    (declare (ignore subitem size))
    (if (w-style? control +w-lvs-ownerdata+)
        -1
        (let* ((items (w-listview/items (w-listview-of control)))
               (string (cond ((not (logtest mask 1)) "") ((eq text :callback) :callback) (t (w-text-at text wide?))))
               (key (if (stringp string) string ""))
               (item (make-w-lvitem string (if (logtest mask 4) param 0) (if (logtest mask 8) (logand state state-mask) 0)))
               (at (cond ((w-style? control +w-lvs-sortascending+) (or (position-if (lambda (i) (string-lessp key (w-lvitem-text i 0))) items) (length items)))
                         ((w-style? control +w-lvs-sortdescending+) (or (position-if (lambda (i) (string-greaterp key (w-lvitem-text i 0))) items) (length items)))
                         (t (max 0 (min k (length items)))))))
          (when (logtest mask 2) (setf (w-lvitem/image item) image))
          (when (logtest mask #x100) (setf (w-lvitem/group item) (int32 (w-u32 (+ address 52)))))  ; LVIF_GROUPID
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
        (when (logtest mask #x100) (setf (w-lvitem/group item) (int32 (w-u32 (+ address 52)))))
        (when (logtest mask 8) (w-listview-set-state control k state state-mask))
        (w-redraw-control control)
        1))))

(defun w-listview-delete (control k)
  "Delete item K, telling CONTROL's parent first (LVN_DELETEITEM)."
  (let ((item (and (not (w-style? control +w-lvs-ownerdata+)) (w-listview-item control k))))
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
             (minusp (int32 (ldb (byte 32 0) (%w-call-back compare (w-lvitem/param a) (w-lvitem/param b) data 0))))))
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
                       (if (logtest mask 2) (max 0 (int32 (little-endian-u32 b 8))) (if old (second old) 60))
                       (if (logtest mask 1) (little-endian-u32 b 4) (if old (third old) 0)))))
    (cond (insert? (let ((at (max 0 (min k (length columns))))) (w-vector-insert columns at column) (w-redraw-control control) at))
          (old (setf (aref columns k) column) (w-redraw-control control) 1)
          (t -1))))

(defun w-listview-wide? (message)
  "Whether MESSAGE (LVM_*) is the wide one of a pair, its texts UTF-16."
  (and (member message '(#x104B #x104C #x104D #x1053 #x1061 #x105F #x1060 #x1073 #x1074 #x1076 #x1057)) t))

(defun w-listview-find (control k address wide?)
  "LVM_FINDITEM: the first item of CONTROL after K that the LVFINDINFO at ADDRESS describes, by its parameter
(LVFI_PARAM) or its text, whole or its beginning (LVFI_PARTIAL); -1 when there is none."
  (let* ((b (w-read address 24)) (flags (little-endian-u32 b 0))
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

(defun w-listview-set-extended-style (control style mask)
  "Set the MASK bits (0: all) of CONTROL's LVS_EX_ style to STYLE's; the style it had."
  (let ((view (w-listview-of control)))
    (prog1 (w-listview/extended view)
      (let ((mask (if (zerop mask) #xFFFFFFFF mask)) (checkboxes? (w-listview-checkboxes? control)))
        (setf (w-listview/extended view) (logior (logandc2 (w-listview/extended view) mask) (logand style mask)))
        ;; LVS_EX_CHECKBOXES: every item unchecked (state image 1)
        (when (and (not checkboxes?) (w-listview-checkboxes? control))
          (dolist (j (w-listview-indices control))
            (let ((item (w-listview-item control j)))
              (when (zerop (ldb (byte 4 12) (w-lvitem/state item)))
                (setf (w-lvitem/state item) (logior (w-lvitem/state item) #x1000)))))))
      (w-redraw-control control))))

;;; The messages, by what they are about.  Each of these functions answers those it knows, and NIL to any other.

(defun w-listview-item-message (control message wparam lparam)
  "MESSAGE to the list view CONTROL about its items, their texts and their states: its result, or NIL."
  (let ((view (w-listview-of control)) (k (int32 (ldb (byte 32 0) wparam))) (wide? (w-listview-wide? message)))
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
      ((#x100D #x1053) (w-listview-find control k lparam wide?))                  ; FINDITEM
      (#x102F (when (w-style? control +w-lvs-ownerdata+)                                     ; SETITEMCOUNT
                (setf (w-listview/virtual-count view) (max 0 k))
                (maphash (lambda (j item) (declare (ignore item)) (when (>= j k) (remhash j (w-listview/virtual view))))
                         (w-listview/virtual view))
                (setf (w-listview/top view) (max 0 (min (w-listview/top view) (1- k))))
                (w-redraw-control control))
              1)
      (#x102B (let ((b (w-read lparam 20)))                                       ; SETITEMSTATE
                (w-listview-set-state control k (little-endian-u32 b 12) (little-endian-u32 b 16)) 1))
      (#x102C (let ((item (w-listview-item control k))) (if item (logand (w-lvitem/state item) lparam) 0))) ; GETITEMSTATE
      ((#x102D #x1073) (let ((item (w-listview-item control k)))                  ; GETITEMTEXT
                         (if item
                             (let ((b (w-read lparam 48)))
                               (w-control-text-out (w-lvitem-text item (int32 (little-endian-u32 b 8))) (u64 b 24)
                                                   (int32 (little-endian-u32 b 32)) wide?))
                             0)))
      ((#x102E #x1074) (let ((item (w-listview-item control k)))                  ; SETITEMTEXT
                         (if item
                             (let ((b (w-read lparam 48)))
                               (w-lvitem-set-text item (int32 (little-endian-u32 b 8))
                                                  (if (= (u64 b 24) #xFFFFFFFFFFFFFFFF) :callback (w-text-at (u64 b 24) wide?)))
                               (w-redraw-control control) 1)
                             0)))
      (#x1030 (w-listview-sort control lparam wparam))                            ; SORTITEMS
      (#x1032 (length (w-listview-selected control)))                             ; GETSELECTEDCOUNT
      (t nil))))

(defun w-listview-column-message (control message wparam lparam)
  "MESSAGE to the list view CONTROL about its columns: its result, or NIL."
  (let* ((view (w-listview-of control)) (columns (w-listview/columns view)) (k (int32 (ldb (byte 32 0) wparam)))
         (wide? (w-listview-wide? message)))
    (case message
      ((#x101B #x1061) (w-listview-column control lparam wide? k t))              ; INSERTCOLUMN
      ((#x101A #x1060) (w-listview-column control lparam wide? k nil))            ; SETCOLUMN
      ((#x1019 #x105F)                                                            ; GETCOLUMN
       (if (< -1 k (length columns))
           (let ((column (aref columns k)) (b (w-read lparam 32)))
             (when (logtest (little-endian-u32 b 0) 1) (w-put-u32 (+ lparam 4) (third column)))
             (when (logtest (little-endian-u32 b 0) 2) (w-put-u32 (+ lparam 8) (second column)))
             (when (logtest (little-endian-u32 b 0) 4)
               (w-control-text-out (first column) (u64 b 16) (int32 (little-endian-u32 b 24)) wide?))
             1)
           0))
      (#x101C (if (< -1 k (length columns)) (progn (w-vector-delete columns k) (w-redraw-control control) 1) 0)) ; DELETECOLUMN
      (#x101D (cond ((eq (w-listview-view control) :list) (w-listview/list-width view)) ; GETCOLUMNWIDTH
                    ((< -1 k (length columns)) (second (aref columns k)))
                    (t 0)))
      (#x101E (cond ((eq (w-listview-view control) :list)                         ; SETCOLUMNWIDTH: LVS_LIST's columns
                     (setf (w-listview/list-width view) (max 8 (int32 (ldb (byte 32 0) lparam))))
                     (w-redraw-control control) 1)
                    ((< -1 k (length columns))                                    ; (-1, -2: to fit)
                     (let* ((column (aref columns k)) (asked (int32 (ldb (byte 32 0) lparam)))
                            (fit (+ 12 (* 8 (fold-left (lambda (most j)
                                                         (max most (length (w-lvitem-text (w-listview-item control j) k))))
                                                       (if (= asked -2) (length (first column)) 0)
                                                       (w-listview-indices control))))))
                       (setf (aref columns k) (list (first column) (if (< asked 0) fit asked) (third column)))
                       (w-redraw-control control)
                       1))
                    (t 0)))
      (#x101F 0)                                                                  ; GETHEADER
      (t nil))))

(defun w-listview-look-message (control message wparam lparam)
  "MESSAGE to the list view CONTROL about its view, scrolling, styles, images and colors: its result, or NIL."
  (let ((view (w-listview-of control)) (k (int32 (ldb (byte 32 0) wparam))))
    (case message
      (#x108E (if (<= 0 k 4)                                                      ; SETVIEW (D161: LV_VIEW_TILE)
                  (progn (setf (w-listview/view view) k (w-listview/top view) 0)
                         (w-redraw-control control) 1)
                  -1))
      (#x108F (or (w-listview/view view) (logand (w-control/style control) 3)))   ; GETVIEW
      (#x1013 (w-listview-ensure-visible control k) (w-redraw-control control) 1) ; ENSUREVISIBLE
      ((#x1014 #x1015 #x1016) (w-redraw-control control) 1)                       ; SCROLL, REDRAWITEMS, ARRANGE
      (#x1027 (w-listview-first control))                                         ; GETTOPINDEX
      (#x1028 (w-listview-page control))                                          ; GETCOUNTPERPAGE
      (#x1002 (if (< -1 k 3) (aref (w-listview/images view) k) 0))               ; GETIMAGELIST
      (#x1003 (if (< -1 k 3)                                                      ; SETIMAGELIST
                  (prog1 (aref (w-listview/images view) k)
                    (setf (aref (w-listview/images view) k) lparam)
                    (w-redraw-control control))
                  0))
      (#x1036 (w-listview-set-extended-style control lparam wparam))              ; SETEXTENDEDLISTVIEWSTYLE
      (#x1037 (w-listview/extended view))                                         ; GETEXTENDEDLISTVIEWSTYLE
      ((#x1001 #x1024 #x1026) 1)                                                  ; SETBKCOLOR, SETTEXTCOLOR, SETTEXTBKCOLOR
      ((#x1000 #x1025) #xFFFFFF) (#x1023 0)                                       ; GETBKCOLOR, GETTEXTBKCOLOR, GETTEXTCOLOR
      (t nil))))

(defun w-listview-place-message (control message wparam lparam)
  "MESSAGE to the list view CONTROL about where its items are, what is at a point, and editing a label in its place:
its result, or NIL."
  (let ((view (w-listview-of control)) (k (int32 (ldb (byte 32 0) wparam))) (wide? (w-listview-wide? message)))
    (case message
      (#x100E (let ((rect (and (w-listview-item control k) (w-listview-item-rect control k)))) ; GETITEMRECT
                (if rect (progn (w-put-rect lparam rect) 1) 0)))
      (#x1010 (let ((rect (and (w-listview-item control k) (w-listview-item-rect control k)))) ; GETITEMPOSITION
                (if rect (progn (w-put-u32 lparam (first rect)) (w-put-u32 (+ lparam 4) (second rect)) 1) 0)))
      ((#x1011 #x1057) (* 8 (length (w-text-at lparam wide?))))                   ; GETSTRINGWIDTH
      ((#x1012 #x1039)                                                            ; HITTEST, SUBITEMHITTEST
       (let* ((b (w-read lparam 20)) (px (int32 (little-endian-u32 b 0))) (py (int32 (little-endian-u32 b 4))))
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
      (#x113 (when (= wparam 7) (w-listview-edit-timer control)) 0)               ; WM_TIMER: a click's label edit
      (t nil))))

(defun w-listview-group-message (control message wparam lparam)
  "MESSAGE to the list view CONTROL about its groups (D161): its result, or NIL."
  (let* ((view (w-listview-of control)) (groups (w-listview/groups view)) (k (int32 (ldb (byte 32 0) wparam))))
    (flet ((changed (value) (w-redraw-control control) value))
      (case message
        (#x109D (let ((on (/= wparam 0)))                                           ; ENABLEGROUPVIEW
                  (if (eq on (w-listview/group-view view))
                      0
                      (progn (setf (w-listview/group-view view) on (w-listview/top view) 0) (changed 1)))))
        (#x10AF (if (w-listview/group-view view) 1 0))                              ; ISGROUPVIEWENABLED
        (#x1091 (let* ((b (w-read lparam 48)) (mask (little-endian-u32 b 4))        ; INSERTGROUP
                       (id (int32 (little-endian-u32 b 36))))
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
                             (w-control-text-out (cdr group) (u64 b 8) (int32 (little-endian-u32 b 16)) t))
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
                  (when item (setf (w-lvitem/group item) (int32 (ldb (byte 32 0) lparam))))
                  (changed 0)))
        (t nil)))))

(defun w-listview-tile-message (control message wparam lparam)
  "MESSAGE to the list view CONTROL about its tiles, work areas and drag image (D161): its result, or NIL."
  (let ((view (w-listview-of control)) (k (int32 (ldb (byte 32 0) wparam))))
    (flet ((changed (value) (w-redraw-control control) value))
      (case message
        (#x10A2 (let ((b (w-read lparam 24)))                                       ; SETTILEVIEWINFO
                  (when (logtest (little-endian-u32 b 4) 1)                         ; LVTVIM_TILESIZE
                    (setf (w-listview/tile-size view)
                          (cons (int32 (little-endian-u32 b 12)) (int32 (little-endian-u32 b 16)))))
                  (changed 1)))
        (#x10A3 (multiple-value-bind (width height) (w-listview-cell control)       ; GETTILEVIEWINFO
                  (when (logtest (w-u32 (+ lparam 4)) 1)
                    (w-put-u32 (+ lparam 12) width) (w-put-u32 (+ lparam 16) height))
                  1))
        (#x10A4 1)                                                                  ; SETTILEINFO
        (#x10A5 (w-put-u32 (+ lparam 8) 0) 1)                                       ; GETTILEINFO: no columns
        (#x1041 (setf (w-listview/work-areas view)                                  ; SETWORKAREAS
                      (map-range 0 (max 0 (min k 64)) (lambda (j) (w-get-rect (+ lparam (* 16 j))))))
                (changed 0))
        (#x1046 (mapc (lambda (j area) (w-put-rect (+ lparam (* 16 j)) area))
                      (map-range 0 (max 0 k) #'identity)
                      (w-listview/work-areas view))
                0)
        (#x1049 (w-put-u32 lparam (length (w-listview/work-areas view))) 0)        ; GETNUMBEROFWORKAREAS
        (#x1021 (w-listview-drag-image control k lparam))                           ; CREATEDRAGIMAGE
        (t nil)))))

(defun w-listview-message (control message wparam lparam)
  "MESSAGE sent to the list view CONTROL (LVM_*): its result, or NIL."
  (some (lambda (answer) (funcall answer control message wparam lparam))
        '(w-listview-item-message w-listview-column-message w-listview-look-message w-listview-place-message
          w-listview-group-message w-listview-tile-message)))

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
            (draw-window-string canvas (if icon? (floor (- width (* 8 (length text))) 2) (+ size 4)) (if icon? size 0) text
                         :foreground (w-color 0 0 0) :background (w-color 255 255 255)))
          (dotimes (j (* width height)) (%octet-set alpha j 255))
          (let ((pixels (w-new-octets (* 4 width height))) (data (canvas/data canvas)))
            (dotimes (j (* 4 width height)) (%octet-set pixels j (%octet-ref data j)))
            (w-image-list-add list (list (make-w-icon width height pixels alpha))))
          (when (and rect (/= point 0))
            (w-put-u32 point (ldb (byte 32 0) (first rect))) (w-put-u32 (+ point 4) (ldb (byte 32 0) (second rect))))
          (w-new-handle list)))))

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
    ((:icon :small) (and (w-style? control +w-lvs-alignleft+) (not (w-listview-icon-groups? control))))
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
  (if (w-style? control +w-lvs-ownerdata+)
      (sort (let ((ks '())) (maphash (lambda (k item) (declare (ignore item)) (push k ks)) (w-listview/virtual (w-listview-of control))) ks)
            #'<)
      (map-range 0 (w-listview-count control) #'identity)))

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
  (let ((image -2))
    (values (w-ask-display-info control (if (w-control/wide control) -177 -150) 112
                                (logior (if want-text? 1 0) (if want-image? 2 0)) want-text?
                                (lambda (block)
                                  (w-put-u32 (+ block 28) k)
                                  (w-put-u32 (+ block 32) subitem)
                                  (w-put-u64 (+ block 64) param))
                                (lambda (block) (when want-image? (setq image (int32 (w-u32 (+ block 60)))))))
            image)))

(defun w-lvitem-shown (control k item subitem)
  "Item K's (ITEM's) text in the column SUBITEM and its image as they show: asked of the program on the paint path
when they are callbacks (or the list's items are, LVS_OWNERDATA), else the last answers."
  (let* ((virtual? (w-style? control +w-lvs-ownerdata+))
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
