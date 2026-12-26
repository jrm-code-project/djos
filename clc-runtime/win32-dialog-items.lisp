;;; -*- mode: lisp; -*-
;;;; The dialog item functions of Win32 programs (D155; split from win32-dialogs.lisp): GetDlgItem and its kin,
;;;; item texts and numbers, check and radio buttons, and messages to controls (SendDlgItemMessage, SendMessage and
;;;; PostMessage: the BM_, EM_, LB_, CB_ and range messages); window texts, EnableWindow, the focus (SetFocus), parents
;;;; and ancestors (SetParent, D158), and mapping points between windows (ScreenToClient, MapWindowPoints,
;;;; MapDialogRect).

(in-package "DJOS-SYSTEM")

;;; ---- the dialog item functions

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
           (string-in () (or (w-window-text lparam wide?) "")))
      (case message
        (#x180 (let ((text (string-in)))                                           ; LB_ADDSTRING
                 (w-insert-item control (if (w-style? control (if (eq (w-control/kind control) :combo) +w-cbs-sort+ +w-lbs-sort+))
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
                   (w-control-text-out (car (aref items index)) lparam nil wide?)
                   -1))
        (#x18A (if (valid? index) (w-text-length (car (aref items index)) wide?) -1))           ; LB_GETTEXTLEN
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
    (#xC2 (let ((new (or (w-window-text lparam wide?) "")))                      ; EM_REPLACESEL: at the end, the caret's place
            (setf (w-control/text control) (concatenate 'string (w-control/text control) new))
            (w-redraw-control control)
            ;; a multi-line field (ES_MULTILINE) tells only of a change, any other always, as on Windows
            (unless (and (string= new "") (logtest (w-control/style control) 4))
              (w-edit-tell (w-control/dialog control) control)))
     0)
    (#xB0 (let* ((n (length (w-control/text control))) (start (if (w-edit-all? control) 0 n))) ; EM_GETSEL
            (unless (= wparam 0) (w-put-u32 wparam start))
            (unless (= lparam 0) (w-put-u32 lparam n))
            (logior (ldb (byte 16 0) start) (ash (ldb (byte 16 0) n) 16))))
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
          (#xC (setf (w-control/text control) (or (w-window-text lparam wide?) ""))   ; WM_SETTEXT
           (w-redraw-control control)
           (when (and (eq kind :edit) (not (logtest (w-control/style control) 4))) (w-edit-tell dialog control)) ; not of ES_MULTILINE
           1)
          (#xD (w-control-text-out (w-control/text control) lparam wparam wide?))                          ; WM_GETTEXT
          (#xE (w-text-length (w-control/text control) wide?))                                                           ; WM_GETTEXTLENGTH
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

(defun w-mine? (window)
  "Whether WINDOW is the current program's, whose messages may have addresses of its memory; W-SEND finds its thread."
  (w-own-gui? (w-window/gui window)))

(defun w-send-control-text (control message wparam lparam wide?)
  "Do for SetWindowText, GetWindowText and their like the text message MESSAGE (WM_SETTEXT, WM_GETTEXT or its length):
sent to CONTROL's procedure, a subclass's too, or for another program's control, as on Windows, straight to its text (an
edit's name) without its procedure; the result."
  (cond ((w-mine? (w-dialog/window (w-control/dialog control))) (w-send-control control message wparam lparam wide?))
        ((not (eq (w-control/kind control) :edit)) (w-control-message control message wparam lparam wide?))
        (t (case message
             (#xC (setf (w-control/name control) (or (w-window-text lparam wide?) "")) 1)
             (#xD (w-control-text-out (w-control/name control) lparam wparam wide?))
             (t (w-text-length (w-control/name control) wide?))))))

(defun w-put-control-text (control text)
  "Set CONTROL's text to the string TEXT by WM_SETTEXT."
  (let ((block (w-new-window-text text t)))
    (unwind-protect (w-send-control-text control #xC 0 block t) (w-free block))))

(defun w-asked-control-text (control size)
  "CONTROL's text as its procedure answers WM_GETTEXT, less than SIZE characters."
  (let ((block (w-allocate (* 2 size) t)))
    (unwind-protect (progn (w-send-control-text control #xD size block t) (w-window-text block t))
      (w-free block))))

(define-win32-both w-get-dlg-item-text ("user32.dll" (:callback "GetDlgItemTextA") (:callback "GetDlgItemTextW")) (hwnd id buffer (size :int))
  "Copy the text of the dialog's control ID, asked of it by WM_GETTEXT; the characters copied."
  (let ((control (w-dialog-item hwnd id)))
    (cond ((or (<= size 0) (= buffer 0)) 0)
          (control (ldb (byte 32 0) (w-send-control-text control #xD size buffer wide?)))
          (t (w-control-text-out "" buffer size wide?)))))

(define-win32-both w-set-dlg-item-text ("user32.dll" (:callback "SetDlgItemTextA") (:callback "SetDlgItemTextW")) (hwnd id text)
  "Set the text of the dialog's control ID by WM_SETTEXT."
  (let ((control (w-dialog-item hwnd id)))
    (if control (progn (w-send-control-text control #xC 0 text wide?) 1) (w-fail 1421 0))))

(define-win32 w-get-dlg-item-int ("user32.dll" :callback "GetDlgItemInt") (hwnd id translated (signed :int))
  "The number the dialog's control ID shows; *TRANSLATED says whether it is one."
  (let* ((control (w-dialog-item hwnd id))
         (text (string-trim " " (if control (w-asked-control-text control 64) "")))
         (value (ignore-errors (parse-integer text)))
         (value (and value (if (zerop signed) (and (>= value 0) value) value))))
    (unless (= translated 0) (w-put-u32 translated (if value 1 0)))
    (if value (ldb (byte 32 0) value) 0)))

(define-win32 w-set-dlg-item-int ("user32.dll" :callback "SetDlgItemInt") (hwnd id value (signed :int))
  "Show VALUE in the dialog's control ID, signed or not."
  (let ((control (w-dialog-item hwnd id)))
    (if control
        (progn (w-put-control-text control (princ-to-string (if (zerop signed) (ldb (byte 32 0) value) (w-s32 value)))) 1)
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
  (let ((control (w-dialog-item hwnd id))) (if control (w-send-any (w-control/handle control) message wparam lparam wide?) 0)))

(defun w-carried-memory (message wparam lparam wide?)
  "The memory other than a text (+W-TEXT-MESSAGES+) that MESSAGE's addresses name, carried with it to another program:
(parameter bytes back?) each, PARAMETER 0 for WPARAM or 1 for LPARAM, BACK? when the window writes there."
  (case message
    (#xB0 '((0 4 t) (1 4 t)))                                                      ; EM_GETSEL
    ((#xB2 #x152 #x198) '((1 16 t)))                                               ; EM_GETRECT, CB_GETDROPPEDCONTROLRECT, LB_GETITEMRECT
    ((#xB3 #xB4) '((1 16 nil)))                                                    ; EM_SETRECT(NP)
    (#xC4 (and (/= lparam 0) (list (list 1 (max 2 (* (if wide? 2 1) (logand (w-u32 lparam) #xFFFF))) t))))    ; EM_GETLINE: its room at the start
    ((#xCB #x192) (list (list 1 (* 4 (ldb (byte 16 0) wparam)) nil)))              ; EM_SETTABSTOPS, LB_SETTABSTOPS
    (#x191 (list (list 1 (* 4 (ldb (byte 32 0) wparam)) t)))))                     ; LB_GETSELITEMS

(defun w-send-with-memory (gui send message wparam lparam memory)
  "W-SEND-CARRIED for a message with the MEMORY of W-CARRIED-MEMORY."
  (let* ((parameters (list wparam lparam))
         (memory (remove-if (lambda (m) (or (= (nth (first m) parameters) 0) (= (second m) 0))) memory))
         (octets (mapcar (lambda (m) (w-read (nth (first m) parameters) (second m))) memory))
         (answer (w-ask gui (lambda ()
                              (let ((there (copy-list parameters)) (blocks '()))
                                (unwind-protect
                                     (progn
                                       (mapc (lambda (carried data)
                                               (let ((block (w-allocate (second carried))))
                                                 (push block blocks)
                                                 (w-write block data)
                                                 (setf (nth (first carried) there) block)))
                                             memory octets)
                                       (let ((result (funcall send message (first there) (second there))))
                                         (cons result (mapcar (lambda (carried) (w-read (nth (first carried) there) (second carried))) memory))))
                                  (mapc #'w-free blocks)))))))
    (cond ((atom answer) answer)
          (t (mapc (lambda (carried data)
                     (when (third carried) (w-write (nth (first carried) parameters) data)))
                   memory (cdr answer))
             (car answer)))))

(defun w-send-copydata (gui send wparam lparam)
  "W-SEND-CARRIED for WM_COPYDATA: the COPYDATASTRUCT at LPARAM and the bytes it names are copied to the other program."
  (let* ((kind (w-u64 lparam)) (bytes (w-u32 (+ lparam 8))) (from (w-u64 (+ lparam 16)))
         (data (and (/= from 0) (> bytes 0) (w-read from bytes))))
    (w-ask gui (lambda ()
                 (let ((there (w-allocate 24 t)) (copy (if data (w-allocate bytes) 0)))
                   (unwind-protect
                        (progn (when data (w-write copy data))
                               (w-put-u64 there kind) (w-put-u32 (+ there 8) bytes) (w-put-u64 (+ there 16) copy)
                               (funcall send #x4A wparam there))
                     (when data (w-free copy))
                     (w-free there)))))))

(defun w-send-carried (gui send message wparam lparam wide?)
  "Call SEND with MESSAGE, WPARAM and LPARAM on the Lisp thread of GUI's program, another one (W-ASK); its result.  A
text (+W-TEXT-MESSAGES+) or other memory (W-CARRIED-MEMORY) is carried between the two programs' memories: SEND gets
the address of a copy of its own."
  (let* ((kind (cdr (assoc message +w-text-messages+))) (memory (w-carried-memory message wparam lparam wide?))
         (kind (if (or (null kind) (consp kind) (< lparam #x10000)) nil kind)))
    (flet ((fetch (size)
             ;; there: the result and the text the message writes into a buffer of SIZE characters
             (let ((block (w-allocate (* 2 (1+ size)) t)))
               (unwind-protect (let ((n (funcall send message wparam block))) (cons n (w-window-text block wide?)))
                 (w-free block))))
           (count-of (value) (w-s32 (ldb (byte 32 0) value))))
      (case kind
        ((nil) (cond ((and (= message #x4A) (/= lparam 0)) (w-send-copydata gui send wparam lparam)) ; WM_COPYDATA
                     (memory (w-send-with-memory gui send message wparam lparam memory))
                     (t (w-ask gui (lambda () (funcall send message wparam lparam))))))
        (:in (let ((text (w-window-text lparam wide?)))
               (w-ask gui (lambda ()
                            (let ((block (w-new-window-text text wide?)))
                              (unwind-protect (funcall send message wparam block) (w-free block)))))))
        (t (let ((answer (w-ask gui (lambda ()
                                      (if (eq kind :get)
                                          (progn
                                            (when (> wparam 4096)
                                              (setq wparam (min wparam (1+ (max 0 (count-of (funcall send #xE 0 0)))))))
                                            (fetch wparam))
                                          (let ((n (count-of (funcall send kind wparam 0))))
                                            (if (< n 0) (ldb (byte 64 0) n) (fetch n))))))))
             (cond ((atom answer) answer)                               ; no text, or the program ended
                   (t (w-control-text-out (cdr answer) lparam (and (eq kind :get) wparam) wide?)
                      (car answer)))))))))

(defun w-send-any (hwnd message wparam lparam wide?)
  "Send MESSAGE, its text wide or narrow, to a control, a dialog or another window, this program's or another's (D164);
its result, 0 for no such window.  Another program's control answers a message of its class's own (from WM_USER) while
it has no subclass here, where any addresses in it are the caller's."
  (let* ((control (w-control-of hwnd)) (window (if control (w-dialog/window (w-control/dialog control)) (lookup-w-window hwnd))))
    (flet ((send (message wparam lparam)
             (if control
                 (w-send-control control message wparam lparam wide?)
                 (w-send window message wparam lparam wide?))))
      (cond ((null window) (w-fail 1400 0))
            ((w-mine? window) (send message wparam lparam))
            ((and control (>= message #x400) (null (w-control/procedure control)))
             (w-control-default control message wparam lparam wide?))
            (t (w-send-carried (w-window/gui window) #'send message wparam lparam wide?))))))

(defun w-send-text (hwnd message wparam lparam wide?)
  "Do a window text function's MESSAGE (WM_SETTEXT, WM_GETTEXT or its length) for HWND: sent to this program's window,
but another program's has its title read or set directly, without its procedure, as on Windows; 0 for no such window."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (w-send-control-text control message wparam lparam wide?))
          ((null window) 0)
          ((w-mine? window) (w-send window message wparam lparam wide?))
          (t (w-default-text window message wparam lparam wide?)))))

(define-win32-both w-send-message-any ("user32.dll" (:callback "SendMessageA") (:callback "SendMessageW"))
    (hwnd (message :uint) wparam lparam)
  "Send MESSAGE to a control, a dialog or another window; its result."
  (w-send-any hwnd message wparam lparam wide?))

(define-win32-both w-post-message ("user32.dll" ("PostMessageA") ("PostMessageW")) (hwnd (message :uint) wparam lparam)
  "Queue MESSAGE for the window or control HWND to come from GetMessage after the input before it (D160), in the
thread that made it (D164: another program's too); 0 with error 1400 for no such window.  NULL posts it to the
running thread, as PostThreadMessage does."
  (let* ((control (w-control-of hwnd)) (window (lookup-w-window hwnd))
         (gui (or (w-handle-gui hwnd) (current-w-gui))))
    (if (or control window (= hwnd 0))
        (progn (call-with-mutex (w-gui/lock gui)
                 (lambda () (setf (w-gui/posted gui) (append (w-gui/posted gui) (list (list hwnd message wparam lparam))))))
               1)
        (w-fail 1400 0))))

(define-win32 w-set-foreground-window ("user32.dll" :callback "SetForegroundWindow") (hwnd)
  "Bring the top-level window HWND to the top and, when it shows and is enabled, activate it, in its own thread; whether it
is a window."
  (let ((window (lookup-w-window hwnd)))
    (cond ((null window) (w-fail 1400 0))
          (t (let ((top (w-top-level window)))
               (w-foreground (w-window/gui top))
               (when (eq *w-keyboard* (main-w-gui)) (w-give-keyboard (w-gui/main (w-window/gui top))))   ; D198
               (if (w-may-activate? top)
                   (w-activate top)
                   (progn (w-restack top :top)
                          (unless (eq (w-window/gui top) (current-w-gui))
                            (w-ask (w-window/gui top) (lambda () (when (w-may-activate? top) (w-activate top))) :wait? nil)))))
             1))))

(define-win32 w-bring-window-to-top ("user32.dll" :callback "BringWindowToTop") (hwnd)
  "Bring a top-level window to the top and activate it, if this thread may; whether HWND is a window or control."
  (let ((window (lookup-w-window hwnd)))
    (cond ((and window (null (w-window/parent window)))
           (if (w-may-activate? window) (w-activate window) (w-restack window :top)) 1)
          ((or window (w-control-of hwnd)) 1)
          (t (w-fail 1400 0)))))

(define-win32 w-set-active-window ("user32.dll" :callback "SetActiveWindow") (hwnd)
  "Activate a top-level window of this thread or one attached to it; the window that was active, or 0."
  (let ((window (lookup-w-window hwnd)) (old (w-active-window (current-w-gui))))
    (cond ((null window) (w-fail 1400 0))
          ((w-may-activate? window) (w-activate window) (if old (w-window/handle old) 0))
          (t 0))))

(define-win32 w-get-active-window ("user32.dll" "GetActiveWindow") ()
  "The active window of this thread and those attached to it, or 0, also once the program lost the keyboard (D200)."
  (let* ((gui (current-w-gui))
         ;; while windows hear that another becomes active, the one that heard it last (D201)
         (window (cond ((w-lost?) nil) ((w-gui/held gui) (lookup-w-window (w-gui/heard gui))) (t (w-active-window gui)))))
    (if window (w-window/handle window) 0)))

(define-win32 w-get-foreground-window ("user32.dll" "GetForegroundWindow") ()
  "The active window of the program that has the keyboard, any program's (D200), or 0 while the console has it."
  (let* ((gui (w-front-gui *w-keyboard*)) (window (and gui (w-active-window gui)))) (if window (w-window/handle window) 0)))

(define-win32-both w-set-window-text ("user32.dll" (:callback "SetWindowTextA") (:callback "SetWindowTextW")) (hwnd text)
  "Set a window's title or a control's text by WM_SETTEXT.  1 whatever the procedure answered, and even for no such window
(error 1400), as Windows 11 has it."
  (if (or (w-control-of hwnd) (lookup-w-window hwnd))
      (progn (w-send-text hwnd #xC 0 text wide?) 1)
      (w-fail 1400 1)))

(define-win32-both w-get-window-text ("user32.dll" (:callback "GetWindowTextA") (:callback "GetWindowTextW")) (hwnd buffer (size :int))
  "Copy a window's title or a control's text, asked of it by WM_GETTEXT; the characters copied."
  (if (or (<= size 0) (= buffer 0)) 0 (w-send-text hwnd #xD size buffer wide?)))

(define-win32-both w-get-window-text-length ("user32.dll" (:callback "GetWindowTextLengthA") (:callback "GetWindowTextLengthW")) (hwnd)
  "The length of a window's title or a control's text, asked of it by WM_GETTEXTLENGTH."
  (w-send-text hwnd #xE 0 0 wide?))

(defun w-thread-gui (id)
  "The GUI state of the running thread ID of any program; NIL when there is none or it made no USER32 call that needs it."
  (let ((thread (some (lambda (entry)
                        (let ((thread (process-task/win32 (cdr entry))))
                          (and (w-thread? thread) (= (w-thread/id thread) id) (null (w-thread/exit-code thread)) thread)))
                      *processes*)))
    (and thread (if (eq thread *w-thread*) (current-w-gui) (w-thread/gui thread)))))

(define-win32 w-attach-thread-input ("user32.dll" :callback "AttachThreadInput") ((id :uint) (to :uint) (attach :int))
  "Have the threads ID and TO share the focus, the capture and the keys (W-ATTACH), or not any more; error 87 for one
thread, threads without a queue and threads not attached.  The focus given up hears WM_KILLFOCUS afterwards, as on Windows."
  (let ((gui (w-thread-gui id)) (other (w-thread-gui to)))
    (cond ((or (null gui) (null other) (eq gui other)) (w-fail 87 0))
          ((/= attach 0)
           (let* ((shared (w-gui/shared gui)) (ours (w-focus-handle gui)) (theirs (w-focus-handle other))
                  (lost (w-attach gui other)))
             (when lost (w-tell-focus (if (eq lost shared) ours theirs) #x8 0 t))
             1))
          ((w-detach gui other) 1)
          (t (w-fail 87 0)))))

(define-win32 w-post-thread-message ("user32.dll" "PostThreadMessageA" "PostThreadMessageW") ((id :uint) (message :uint) wparam lparam)
  "Queue MESSAGE, of no window, for the thread ID of any program; 0 with error 1444 when there is none or it has no
queue yet: it has one from its first USER32 call that needs it."
  (let ((gui (w-thread-gui id)))
    (cond ((null gui) (w-fail 1444 0))
          (t (call-with-mutex (w-gui/lock gui)
               (lambda () (setf (w-gui/posted gui) (append (w-gui/posted gui) (list (list 0 message wparam lparam))))))
             1))))

(define-win32 w-window-thread ("user32.dll" "GetWindowThreadProcessId") (hwnd process-address)
  "The id of the thread that made the window or control HWND, its program's id at PROCESS-ADDRESS unless that is zero."
  (let* ((gui (w-handle-gui hwnd)) (thread (and gui (w-gui/thread gui))))
    (cond ((null gui) (w-fail 1400 0))
          (t (unless (= process-address 0) (w-put-u32 process-address (process/pid (w-gui/process gui))))
             (if thread (w-thread/id thread) (process/pid (w-gui/process gui)))))))

(define-win32 w-get-capture ("user32.dll" "GetCapture") ()
  "The running thread's window that has the mouse capture, or 0."
  (w-gui/capture (current-w-gui)))

(define-win32 w-set-rect ("user32.dll" "SetRect") (rect (left :int) (top :int) (right :int) (bottom :int))
  "Fill the RECT."
  (for-each-from rect 4 (list left top right bottom) (lambda (at value) (w-put-u32 at value)))
  1)

(define-win32 w-in-send-message ("user32.dll" "InSendMessage") ()
  "Whether the running thread does a message another thread sent."
  (if (> (w-gui/serving (current-w-gui)) 0) 1 0))

(define-win32 w-enable-window ("user32.dll" :callback "EnableWindow") (hwnd (enable :int))
  "Enable or disable a control or a window (a disabled window takes no input and its caption is gray); whether
it was disabled."
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (cond (control (prog1 (if (w-control/enabled control) 0 1)
                     (setf (w-control/enabled control) (/= enable 0))
                     (w-redraw-control control)))
          (window (prog1 (if (w-window/enabled window) 0 1)
                    (unless (eq (w-window/enabled window) (/= enable 0))
                      (setf (w-window/enabled window) (/= enable 0))
                      (w-refresh-frame window)
                      (when (w-mine? window) (w-send window #xA (if (= enable 0) 0 1) 0)))))  ; WM_ENABLE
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
that window.  While windows hear that another becomes active, what had it still has it (D201)."
  (or (w-gui/held gui) (w-focus-at (w-key-window gui))))

(defun w-focus-at (window)
  "The handle of the focused control of WINDOW's host, else of WINDOW, or 0 for NIL."
  (let* ((dialog (and window (w-dialog-of (w-window/handle window)))) (focus (and dialog (w-dialog/focus dialog))))
    (cond (focus (w-control/handle focus)) (window (w-window/handle window)) (t 0))))

(defun w-move-focus (handle thunk &optional again?)
  "Move the program's focus to HANDLE, a window or a control, by calling THUNK, which sets it; WM_KILLFOCUS to what
had it (when that changes, or AGAIN?, and it still exists), then WM_SETFOCUS to what took it, a control too (D200), each
in its own thread; neither while the program knows it lost the keyboard, whose return tells the focus (D200).  From the
program's Lisp thread only.  The handle that had it."
  (let* ((gui (current-w-gui)) (old (w-focus-handle gui)))
    (setf (w-gui/held gui) nil)
    (funcall thunk)
    (when (and (or again? (/= old handle)) (not (w-lost?)))
      (w-tell-focus old #x8 handle)                                        ; WM_KILLFOCUS
      (when (w-target-of handle) (w-tell-focus handle #x7 old)))           ; WM_SETFOCUS
    old))

(defun w-tell-focus (handle message other &optional later?)
  "Send MESSAGE, WM_SETFOCUS or WM_KILLFOCUS, to HANDLE, a window or control or neither; OTHER lost or gets the focus.
LATER?: when its thread next looks for messages or waits."
  (let ((control (w-control-of handle)) (window (lookup-w-window handle)) (gui (w-handle-gui handle)))
    (when (or control window)
      (w-ask gui (lambda () (if control (w-send-control control message other 0) (w-send window message other 0))) :wait? (not later?)))))

;;; ---- D200: a program hears that it got or lost the keyboard

(defun w-lost? ()
  "Whether the running program was told that it lost the keyboard."
  (eq (w-gui/told (main-w-gui)) :lost))

(defun w-switch-active (window how &optional force?)
  "The top-level WINDOW, or NIL for none, becomes the active one of the running thread and those attached to it (D201).  The
one that was hears WM_NCACTIVATE and WM_ACTIVATE with 0, then WINDOW both with 1, WM_ACTIVATE with HOW (1, or 2 for a
click), each with the other's handle.  Meanwhile the focus stays (W-GUI/HELD), for W-MOVE-FOCUS to move next.  NIL when the
old one answered WM_NCACTIVATE with 0, which without FORCE? keeps it active; :MOVED when the program moved the focus
itself; else T.  A program that knows it lost the keyboard hears nothing.  From the program's Lisp thread only."
  (let* ((gui (current-w-gui)) (main (main-w-gui)) (handle (if window (w-window/handle window) 0))
         (old (lookup-w-window (w-gui/heard gui))) (old-handle (if old (w-window/handle old) 0)))
    (flet ((tell (w message wparam other) (if (and w (member w *w-windows*)) (w-send w message wparam other) 1))
           (become () (setf (w-gui/active gui) (if window handle :none) (w-gui/heard gui) handle)))
      (cond ((or (eq old window) (w-lost?)) (become) t)
            (t (let ((focus (or (w-gui/held gui)
                                (let ((at (lookup-w-window (w-gui/focus gui))))
                                  (w-focus-at (if (and at old (eq (w-top-level at) old) (w-shown? at)) at old))))))
                 (setf (w-gui/held gui) focus)
                 (cond ((and (= (ldb (byte 32 0) (tell old #x86 0 0)) 0) (not force?))     ; WM_NCACTIVATE
                        (setf (w-gui/held gui) nil)
                        nil)
                       (t (tell old #x6 0 handle)                                          ; WM_ACTIVATE
                          (become)
                          ;; the program's first window: all of it is active now (D200)
                          (when (and window *keyboard-hook* (eq *w-keyboard* main) (null (w-gui/told main)))
                            (setf (w-gui/told main) t)
                            (w-tell-activation main gui #x1C 1))                           ; WM_ACTIVATEAPP
                          (tell window #x86 1 0)
                          (tell window #x6 how old-handle)
                          (if (eql (w-gui/held gui) focus) t :moved)))))))))

(defun w-tell-activation (main gui message wparam)
  "Send MESSAGE with WPARAM to every top-level window of the program MAIN, those of GUI, the running thread's, now."
  (dolist (window (remove-if-not (lambda (w) (and (null (w-window/parent w)) (eq (w-gui/main (w-window/gui w)) main))) *w-windows*))
    (let ((window window))
      (when (member window *w-windows*)                                 ; the last one may have destroyed it
        (w-ask (w-window/gui window) (lambda () (when (member window *w-windows*) (w-send window message wparam 0)))
               :wait? (eq (w-window/gui window) gui))))))

(defun w-tell-keyboard (main gui)
  "Tell the program whose main W-GUI is MAIN whether it has the keyboard, unless it knows, on GUI's thread, the one in its
foreground.  Its active window hears WM_NCACTIVATE and WM_ACTIVATE, all its top-level ones WM_ACTIVATEAPP, and what has the
focus WM_SETFOCUS or WM_KILLFOCUS, in Windows' order.  While it hears WM_ACTIVATE for the loss, GetFocus still answers."
  (let* ((has? (eq *w-keyboard* main)) (told (w-gui/told main)) (window (w-active-window gui)) (focus (w-focus-handle gui)))
    (flet ((tell (message wparam)
             (when (and window (member window *w-windows*)) (w-send window message wparam 0)))
           (tell-focus (message)
             (w-tell-focus focus message 0 (not (eq (w-handle-gui focus) gui))))
           (redraw ()
             (let ((control (w-control-of focus))) (when control (w-redraw-control control)))))
      (cond ((and has? (not (eq told t)))
             (setf (w-gui/told main) t (w-gui/heard gui) (if window (w-window/handle window) 0))
             (w-tell-activation main gui #x1C 1)                          ; WM_ACTIVATEAPP
             (tell #x86 1) (tell #x6 1)                                   ; WM_NCACTIVATE, WM_ACTIVATE
             ;; its WM_ACTIVATE may have called SetFocus, which told the new focus itself
             (when (= focus (w-focus-handle gui)) (tell-focus #x7))       ; WM_SETFOCUS
             (redraw))
            ((and (not has?) (eq told t))
             (tell #x86 0) (tell #x6 0)
             (w-tell-activation main gui #x1C 0)
             (setf (w-gui/told main) :lost)
             (tell-focus #x8)                                             ; WM_KILLFOCUS
             (let* ((target (w-target-of focus)) (host (and target (w-dialog-of (w-window/handle (w-target-window target))))))
               (when host (w-close-drops host nil)))
             (redraw))
            ((not has?) (setf (w-gui/told main) :lost))))))

(define-win32 w-set-focus-call ("user32.dll" :callback "SetFocus") (hwnd)
  "Give a control or a window the focus (a window's own controls lose it); WM_KILLFOCUS to what had it, WM_SETFOCUS
to a window that takes it; the handle that had it.  A window of a thread not attached to this one does not get it
(error 5), a disabled one neither.  In another top-level window than the active one that window comes to the top and has the focus first, and then has had it, as
Windows does it."
  (let* ((target (w-target-of hwnd)) (window (and target (w-target-window target))) (gui (current-w-gui)))
    (cond ((null target) (w-fail 1400 0))
          ((not (and (w-usable? window) (or (not (w-control? target)) (w-control-usable? target)))) 0)
          ((not (eq (w-gui/shared (w-window/gui window)) (w-gui/shared gui))) (w-fail 5 0))
          (t (let* ((top (w-top-level window)) (dialog (w-dialog-of (w-window/handle top))))
               (cond ((or (eq top (w-active-window gui)) (not (w-shown? top))) (w-give-focus target))
                     (t (w-restack top :top)
                        (if (and dialog (w-dialog/real? dialog))
                            (w-give-focus target)
                            (if (w-give-focus top) (w-give-focus target :again? t) 0)))))))))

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
    (w-control-left old (w-control-showing control))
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
      (when (eq (w-dialog/pressed old) control) (setf (w-dialog/pressed old) nil)))
    (w-control-appears control)
    (or old-parent (w-dialog/window old))))

(defun w-reparent-window (window parent &optional container)
  "Make WINDOW (and its descendants) a child of PARENT, or top-level when PARENT is NIL, inside PARENT's control
CONTAINER or not (D160), at the same position in the new parent's client coordinates (the control's), above the new
parent's other descendants; its old parent or NIL, or the control it was inside."
  (let ((old (or (w-window/container window) (w-window/parent window))) (visible (w-window/visible window)))
    (w-show window nil)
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
    (when parent (setf (w-window/surface window) nil))                   ; it is drawn on its new top-level window's
    (when visible (w-show window t))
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

;;; ---- PeekMessage, EnumWindows, FindWindow, UnregisterClass (a GUI DLL's, CLC-QEMU win32-gui-library)

(defun w-message-matches? (m hwnd first last)
  "Whether the queued message M, (hwnd message wparam lparam), passes PeekMessage's filters: HWND 0 for any window's or
the thread's, -1 for only the thread's, else that window's or a descendant's; FIRST and LAST a range of messages, both
0 for all."
  (and (cond ((= hwnd 0) t)
             ((or (= hwnd -1) (= hwnd #xFFFFFFFFFFFFFFFF)) (= (first m) 0))
             (t (or (= (first m) hwnd)
                    (let ((window (lookup-w-window (first m))) (target (lookup-w-window hwnd)))
                      (and window target (w-descendant? window target))))))
       (or (and (= first 0) (= last 0)) (<= first (second m) last))))

(defun w-filtered-message (gui hwnd first last remove?)
  "PeekMessage's message for a window or a range: the first posted one that passes the filters (W-MESSAGE-MATCHES?),
taken off the queue when REMOVE?; else WM_QUIT, which passes any filter as on Windows; else WM_PAINT for an invalid
window the filters let through.  Input and timers come only to an unfiltered PeekMessage or GetMessage."
  (or (call-with-mutex
       (w-gui/lock gui)
       (lambda ()
         (w-look gui)
         (let ((m (find-if (lambda (m) (w-message-matches? m hwnd first last)) (w-gui/posted gui))))
           (cond (m (when remove? (setf (w-gui/posted gui) (remove m (w-gui/posted gui) :count 1 :test #'eq))) m)
                 ((w-gui/quit gui)
                  (prog1 (list 0 #x12 (ldb (byte 32 0) (w-gui/quit gui)) 0)
                    (when remove? (setf (w-gui/quit gui) nil))))))))
      (let ((window (find-if (lambda (w) (and (eq (w-window/gui w) gui) (w-window/invalid w) (w-shown? w)
                                              (w-message-matches? (list (w-window/handle w) #xF 0 0) hwnd first last)))
                             (reverse *w-windows*))))
        (and window (list (w-window/handle window) #xF 0 0)))))

(define-win32-both w-peek-message ("user32.dll" (:callback "PeekMessageA") (:callback "PeekMessageW")) (msg hwnd (first :uint) (last :uint) (flags :uint))
  "The next message at MSG without waiting: 1, or 0 when there is none.  Messages other programs send are served
first, as GetMessage serves them.  Without filters it is GetMessage's choice (W-NEXT-MESSAGE) and, without PM_REMOVE
(FLAGS bit 0), left first in the queue (WM_QUIT stays, WM_PAINT stays while the window is invalid); with HWND or a
range of messages, W-FILTERED-MESSAGE's."
  (let ((gui (current-w-gui)) (remove? (logtest flags 1)))
    (w-serve-requests gui)
    (let ((m (if (and (= hwnd 0) (= first 0) (= last 0))
                 (let ((m (w-next-message gui)))
                   (when (and m (not remove?))
                     (case (second m)
                       (#x12 (setf (w-gui/quit gui) (third m)))
                       (#xF)
                       (t (call-with-mutex (w-gui/lock gui)
                            (lambda ()
                              (push m (w-gui/posted gui)) (push m (w-gui/seen gui))
                              (setf (w-gui/kept gui) m))))))
                   m)
                 (w-filtered-message gui hwnd first last remove?))))
      (cond (m (w-write-message gui msg m wide?) 1)
            (t 0)))))

(defun w-window-class-name (window)
  "The name WINDOW's class was registered under, upper case, or NIL for a window of no registered class."
  (let ((class (w-window/class window))) (and (w-class? class) (w-class/name class))))

(define-win32 w-enum-windows ("user32.dll" :callback "EnumWindows") (procedure lparam)
  "Call PROCEDURE with each top-level window, every program's, topmost first, and LPARAM until it answers 0: then 0,
else 1."
  (dolist (window (remove-if #'w-window/parent *w-windows*) 1)
    (when (lookup-w-window (w-window/handle window))
      (when (= (ldb (byte 32 0) (%w-call-back procedure (w-window/handle window) lparam 0 0)) 0) (return 0)))))

(define-win32 w-find-window ("user32.dll" "FindWindowW") (class title)
  "The topmost top-level window, every program's, of the class CLASS (a name or one of this program's atoms; 0 for
any) whose title is TITLE (0 for any), both compared without case; 0 with error 1400 for none."
  (let ((name (and (>= class #x10000) (string-upcase (w-wstring class))))
        (atom (and (/= class 0) (< class #x10000) (w-find-class class)))
        (text (and (/= title 0) (w-wstring title))))
    (let ((window (find-if (lambda (w)
                             (and (null (w-window/parent w))
                                  (cond (name (equal (w-window-class-name w) name))
                                        (atom (eq (w-window/class w) atom))
                                        ((/= class 0) nil)
                                        (t t))
                                  (or (null text) (string-equal (or (w-window/title w) "") text))))
                           *w-windows*)))
      (if window (w-window/handle window) (w-fail 1400 0)))))

(define-win32-both w-unregister-class ("user32.dll" ("UnregisterClassA") ("UnregisterClassW")) (class instance)
  "Forget this program's window class CLASS (a name or an atom): 1; 0 with error 1411 when there is no such class,
1412 while a window of it remains."
  (declare (ignore instance))
  (let ((gui (main-w-gui)) (found (w-find-class class wide?)))
    (cond ((null found) (w-fail 1411 0))
          ((find found *w-windows* :key #'w-window/class) (w-fail 1412 0))
          (t (setf (w-gui/classes gui) (remove found (w-gui/classes gui))) 1))))

(define-win32 w-map-dialog-rect ("user32.dll" "MapDialogRect") (hwnd rect)
  "Turn the RECT at RECT from dialog units into pixels: two each way."
  (declare (ignore hwnd))
  (w-put-rect rect (mapcar (lambda (v) (* 2 v)) (w-get-rect rect)))
  1)
