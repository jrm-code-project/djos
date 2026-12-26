;;; -*- mode: lisp; -*-
;;;; What a dialog's edit fields, list and combo boxes and ranges do (D155; split from win32-dialogs.lisp): an edit
;;;; field's typing, selection, copying and pasting (D163); list items inserted, found, sorted and selected, a combo
;;;; box's list dropped and closed; trackbar positions and up-down controls with their buddies.  The messages that
;;;; ask for these are in win32-dialog-items.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- edit fields

(defun w-edit-tell (dialog control)
  "Tell DIALOG that the text of the edit field CONTROL changed, EN_UPDATE and EN_CHANGE, or a combo box's,
CBN_EDITCHANGE."
  (dolist (code (if (eq (w-control/kind control) :combo) '(5) '(#x400 #x300)))
    (w-dialog-command dialog (w-control/id control) code control)))

(defun w-edit-made (dialog control)
  "CONTROL of DIALOG was made: a single-line edit field with a text tells of it, as on Windows."
  (when (and (eq (w-control/kind control) :edit) (string/= (w-control/text control) "") (not (logtest (w-control/style control) 4)))
    (w-edit-tell dialog control)))

(defun w-edit-change (dialog control text)
  "Set the edit field (or editable combo box) CONTROL's TEXT, draw it and tell DIALOG (W-EDIT-TELL)."
  (setf (w-control/text control) text)
  (w-redraw-control control)
  (w-edit-tell dialog control))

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
    (unless (and edit? (w-style? control +w-es-number+) (not (digit-char-p c)))
      (w-edit-insert dialog control
                     (string (cond ((and edit? (w-style? control +w-es-uppercase+)) (char-upcase c))
                                   ((and edit? (w-style? control +w-es-lowercase+)) (char-downcase c))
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
  (and (w-edit-all? control) (not (w-style? control +w-es-password+)) (w-clipboard-set-text (w-control/text control))))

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
      (when (and notify? (or (eq (w-control/kind control) :combo) (w-style? control +w-lbs-notify+)))
        (w-dialog-command dialog (w-control/id control) 1 control)))
    k))

(defun w-list-place (control)
  "Where the combo box CONTROL's list goes on the screen: x1 y1 x2 y2, below the field, or above it where only that has room."
  (multiple-value-bind (x y width) (w-control-rect control)
    (destructuring-bind (cx cy x2 y2) (w-client-rect (w-dialog/window (w-control/dialog control)))
      (declare (ignore x2 y2))
      (let* ((left (+ cx x)) (field (+ cy y)) (below (+ field +w-combo-field+)) (height (+ 4 (* 16 (w-combo-rows control))))
             (top (if (and (> (+ below height) (canvas/height (w-screen))) (>= field height)) (- field height) below)))
        (list left top (+ left (max 1 width)) (+ top height))))))

(defun w-open-list (control)
  "Put the combo box CONTROL's list on the screen, over all windows (*W-POPUPS*): it has its own canvas, so that closing it has
nothing painted, and it stays there when its window moves, as on Windows."
  (destructuring-bind (x1 y1 x2 y2) (w-list-place control)
    (let ((canvas (make-canvas :framebuffer nil :width (- x2 x1) :height (- y2 y1))))
      (setf (canvas/x canvas) x1 (canvas/y canvas) y1 (w-control/popup control) canvas)
      (call-with-mutex *w-windows-lock* (lambda () (setq *w-popups* (cons control (remove control *w-popups*)))))
      (w-draw-list control))))

(defun w-close-list (control)
  "Take CONTROL's list, if it is down, off the screen."
  (let ((canvas (w-control/popup control)))
    (when canvas
      (call-with-mutex *w-windows-lock* (lambda () (setq *w-popups* (remove control *w-popups*))))
      (setf (w-control/popup control) nil)
      (w-compose (w-canvas-rect canvas)))))

(defun w-combo-drop (dialog control down?)
  "Drop the combo box CONTROL's list down (DOWN?) or close it, telling DIALOG (CBN_DROPDOWN, CBN_CLOSEUP)."
  (unless (or (w-simple-combo? control) (eq (not down?) (not (w-control/dropped control))))
    (if down?
        (progn (setf (w-control/top control) (w-drop-top control) (w-control/dropped control) t)
               (w-dialog-command dialog (w-control/id control) 7 control)
               (when (w-control/dropped control) (w-open-list control)))
        (progn (setf (w-control/dropped control) nil)
               (w-close-list control)
               (w-redraw-control control)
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
  (w-notify-scroll dialog control (if (w-style? control +w-tbs-vert+) +w-wm-vscroll+ +w-wm-hscroll+) code (w-control/position control)))

(defun w-updown-position (control)
  "The up-down control CONTROL's position: its buddy's number with UDS_SETBUDDYINT, else its own."
  (let ((buddy (w-control/buddy control)))
    (or (and buddy (w-style? control +w-uds-setbuddyint+) (ignore-errors (parse-integer (remove #\, (w-control/text buddy)))))
        (w-control/position control))))

(defun w-updown-set (control value)
  "Set the up-down control CONTROL's position to VALUE, and its buddy's text with UDS_SETBUDDYINT."
  (setf (w-control/position control) value)
  (let ((buddy (w-control/buddy control)))
    (when (and buddy (w-style? control +w-uds-setbuddyint+))
      (setf (w-control/text buddy) (princ-to-string value))
      (w-redraw-control buddy))))

(defun w-updown-step (dialog control delta)
  "Step the up-down control CONTROL by DELTA towards its range's high end, clamped, and tell DIALOG: WM_VSCROLL
(WM_HSCROLL with UDS_HORZ), SB_THUMBPOSITION and the position, then SB_ENDSCROLL."
  (let* ((direction (if (<= (w-control/low control) (w-control/high control)) 1 -1))
         (new (w-clamp control (+ (w-updown-position control) (* delta direction)))))
    (w-updown-set control new)
    (w-notify-scroll dialog control (if (w-style? control +w-uds-horz+) +w-wm-hscroll+ +w-wm-vscroll+) 4 new)))

(defun w-buddy-of (dialog control)
  "The up-down control of DIALOG whose buddy is CONTROL, or NIL."
  (find control (w-dialog/controls dialog) :key #'w-control/buddy))
