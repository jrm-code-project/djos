;;; -*- mode: lisp; -*-
;;;; OLE's drag and drop for Win32 programs (D162, D164; split from win32-images.lisp): OleInitialize and
;;;; CoInitialize, calls into a program's COM objects (W-COM-CALL), RegisterDragDrop (*W-DROP-TARGETS*) and DoDragDrop,
;;;; a modal loop calling the program's IDropSource and the IDropTarget under the mouse, across programs through
;;;; W-DROP-TARGET-CALL.

(in-package "DJOS-SYSTEM")

;;; ---- OLE drag and drop (D162: ole32's DoDragDrop, RegisterDragDrop)

(define-win32 w-ole-initialize ("ole32.dll" "OleInitialize" "CoInitialize") (nil)
  "Ready COM and OLE on this thread: S_OK, there being nothing to ready." 0)
(define-win32 w-co-initialize-ex ("ole32.dll" "CoInitializeEx") (nil nil)
  "Ready COM on this thread: S_OK." 0)
(define-win32 w-ole-uninitialize ("ole32.dll" "OleUninitialize" "CoUninitialize") ()
  "The end of OLE or COM on this thread: nothing to do." 0)

(defun w-call-words (address words)
  "From the program's Lisp thread: call the program's function at ADDRESS with the argument WORDS, any after the
fourth on the stack (Microsoft's convention); its result."
  (destructuring-bind (&optional (a 0) (b 0) (c 0) (d 0) &rest more) words
    (if (endp more)
        (%w-call-back address a b c d)
        ;; CALLBACK-ENTRY takes #x28 for the shadow space: the fifth argument is at its end (as win32-library.lisp)
        (let ((rsp (- (first (first *w-invokes*)) (* 16 (1+ (ceiling (length more) 2))))))
          (let next ((rest more) (at (- rsp 8)))
            (unless (endp rest)
              (w-put-u64 at (ldb (byte 64 0) (first rest)))
              (next (rest rest) (+ at 8))))
          (%w-call-back address a b c d nil rsp)))))

(defun w-com-call (object slot &rest arguments)
  "Call method SLOT of the COM OBJECT (its vtable's SLOTth entry) with ARGUMENTS; the HRESULT, 32 bits.  The program's
own object is called in ring 3; a DJOS object (W-COM-OF, win32-com.lisp), which a program may hand back as its own
(a storage of the program's that wraps a DJOS one), through its method's Lisp function directly, its arguments in
*W-ARGS* as if from the program's Lisp thread."
  (let* ((address (w-u64 (+ (w-u64 object) (* 8 slot))))
         (index (and (w-com-of object) (>= address +w-stubs+) (floor (- address +w-stubs+) 32))))
    (ldb (byte 32 0)
         (if (and index (< index (length *w-functions*)))
             ;; the method's stub is the system function INDEX's (W-SYSTEM-ADDRESS), whichever vtable it is in
             (or (let ((*w-frame* nil) (*w-args* (cons object arguments))) (funcall (fourth (aref *w-functions* index)))) 0)
             (w-call-words address (cons object arguments))))))

(defvar *w-drop-targets* '()
  "The windows RegisterDragDrop registered, (handle . IDropTarget) each, for every program (window handles being
the system's).")

(defun w-drop-target-at (x y)
  "The window under the screen point X, Y that takes drops, or one of its ancestors that does: (handle . target),
or NIL."
  (let next ((window (w-window-at x y)))
    (cond ((null window) nil)
          ((assoc (w-window/handle window) *w-drop-targets*))
          (t (next (w-window/parent window))))))

(define-win32 w-register-drag-drop ("ole32.dll" :callback "RegisterDragDrop") (hwnd target)
  "Make the IDropTarget TARGET the window HWND's (AddRef'd): S_OK, DRAGDROP_E_ALREADYREGISTERED, or
DRAGDROP_E_INVALIDHWND."
  (cond ((null (lookup-w-window hwnd)) #x80040102)
        ((assoc hwnd *w-drop-targets*) #x80040101)
        ((zerop target) #x80070057)                                             ; E_INVALIDARG
        (t (w-com-call target 1)                                                ; AddRef
           ;; those of windows gone are forgotten
           (setf *w-drop-targets* (cons (cons hwnd target)
                                        (remove-if-not (lambda (entry) (lookup-w-window (car entry))) *w-drop-targets*)))
           0)))

(define-win32 w-revoke-drag-drop ("ole32.dll" :callback "RevokeDragDrop") (hwnd)
  "Take back the window HWND's drop target (Release'd): S_OK, or DRAGDROP_E_NOTREGISTERED."
  (let ((entry (assoc hwnd *w-drop-targets*)))
    (if (null entry)
        #x80040100
        (progn (setf *w-drop-targets* (remove entry *w-drop-targets*))
               (w-com-call (cdr entry) 2)                                       ; Release
               0))))

(defun w-drag-key-state (gui buttons)
  "The MK_ bits of a drag's key state: the mouse BUTTONS, Shift (MK_SHIFT 4) and Ctrl (MK_CONTROL 8) from GUI's keys."
  (logior (logand buttons #x13) (if (member 16 (w-gui/keys gui)) 4 0) (if (member 17 (w-gui/keys gui)) 8 0)))

(defun w-drag-paint (gui)
  "Paint GUI's windows that wait for it, as a modal loop does."
  (dolist (window (reverse *w-windows*))
    (when (and (eq (w-window/gui window) gui) (w-window/invalid window) (w-shown? window))
      (w-send window #xF 0 0)
      (setf (w-window/invalid window) nil (w-window/erase window) nil))))

(defun w-drop-target-here (target slot data keys pointl effect)
  "Call method SLOT of the current program's IDropTarget TARGET: DragEnter (3) or Drop (6) with the IDataObject
DATA, DragOver (4), DragLeave (5); KEYS, the POINTL and the EFFECT offered.  (hresult . effect)."
  (let ((cell (w-allocate 8 t)))
    (unwind-protect
         (progn (w-put-u32 cell effect)
                (let ((result (case slot
                                ((3 6) (w-com-call target slot data keys pointl cell))
                                (4 (w-com-call target 4 keys pointl cell))
                                (t (w-com-call target 5)))))
                  (cons result (w-u32 cell))))
      (w-free cell))))

(defun w-drop-target-call (target slot data keys pointl effect)
  "Call method SLOT of the drop target TARGET, (window . IDropTarget), for the drag of the current program's
IDataObject DATA (W-DROP-TARGET-HERE): in the program its window is, on that program's Lisp thread (D164), DATA
there a proxy (W-PROXY-FOR), let go after DragLeave and Drop.  (hresult . effect); E_FAIL when that program ended."
  (let* ((window (lookup-w-window (car target))) (gui (and window (w-window/gui window))) (source (current-w-gui)))
    (if (or (null gui) (eq gui source))
        (w-drop-target-here (cdr target) slot data keys pointl effect)
        (let ((answer (w-ask gui (lambda ()
                                   (if (eq (w-gui/main gui) (w-gui/main source))      ; another thread of the same program
                                       (w-drop-target-here (cdr target) slot data keys pointl effect)
                                       (let ((proxy (w-proxy-for source data)))
                                         (prog1 (w-drop-target-here (cdr target) slot (w-com/address proxy) keys pointl effect)
                                           (when (member slot '(5 6)) (w-proxy-let-go source data)))))))))
          (if (consp answer) answer (cons #x80004005 0))))))

(define-win32 w-do-drag-drop ("ole32.dll" :callback "DoDragDrop") (data source (allowed :uint) effect-address)
  "OLE's drag and drop: until the IDropSource SOURCE says to drop or to cancel (QueryContinueDrag, asked at each
mouse move, button and key), the IDropTarget of the window under the mouse hears of the IDataObject DATA (DragEnter,
DragOver, DragLeave and, at the drop, Drop), its effect limited to ALLOWED; SOURCE gives the feedback
(GiveFeedback; DRAGDROP_S_USEDEFAULTCURSORS: the arrow, or IDC_NO where nothing takes it).  The effect at
EFFECT-ADDRESS; DRAGDROP_S_DROP or DRAGDROP_S_CANCEL.  The target may be another program's (D164,
W-DROP-TARGET-CALL), which may ask for DATA's formats meanwhile."
  (let* ((gui (current-w-gui)) (process *w-process*)
         (point (w-gui/point (w-gui/main gui))) (buttons (w-gui/buttons gui)) (escape? nil)
         (target nil) (effect 0) (old-cursor (w-gui/cursor gui)))
    (flet ((pointl () (logior (ldb (byte 32 0) (car point)) (ash (ldb (byte 32 0) (cdr point)) 32)))
           (keys () (w-drag-key-state gui buttons))
           (ended? () (or (process/exit-code process) (process/signal process)
                          (and (/= *w-block* 0) (/= (%mem-ref32 (+ *w-block* #.(djos-constants:thread-offset :kill))) 0)))))
      (flet ((ask-target (slot)
               ;; DragEnter or DragOver of the target under the point, the effect from the allowed ones
               (destructuring-bind (result . answer) (w-drop-target-call target slot data (keys) (pointl) allowed)
                 (setq effect (if (logbitp 31 result) 0 (logand answer allowed)))))
             (leave ()
               (when target (w-drop-target-call target 5 data 0 0 0) (setq target nil))))
        (setq *w-dragging* gui)                                                    ; D164: the input is this program's
        (unwind-protect
             (let next ()
               (let ((answer (w-com-call source 3 (if escape? 1 0) (keys))))      ; QueryContinueDrag
                 (cond
                   ((or (ended?) (= answer #x40101) (logbitp 31 answer))           ; DRAGDROP_S_CANCEL, or a failure
                    (leave)
                    (w-put-u32 effect-address 0)
                    (if (logbitp 31 answer) answer #x40101))
                   ((= answer #x40100)                                             ; DRAGDROP_S_DROP
                    (cond ((and target (/= effect 0))
                           (destructuring-bind (result . answer) (w-drop-target-call target 6 data (keys) (pointl) effect) ; Drop
                             (setq target nil)
                             (w-put-u32 effect-address (if (logbitp 31 result) 0 (logand answer allowed)))
                             (if (logbitp 31 result) result #x40100)))
                          (t (leave)
                             (w-put-u32 effect-address 0)
                             #x40100)))
                   (t
                    ;; the window under the point hears of the drag
                    (let ((under (w-drop-target-at (car point) (cdr point))))
                      (cond ((and under target (= (car under) (car target))) (ask-target 4))
                            (t (leave)
                               (setq effect 0)
                               (when under (setq target under) (ask-target 3)))))
                    (when (= (w-com-call source 4 effect) #x40102)                 ; GiveFeedback: DRAGDROP_S_USEDEFAULTCURSORS
                      (w-show-gui-cursor gui (w-stock-cursor-handle (if (zerop effect) 32648 32512))))
                    ;; the next mouse move, button or key
                    (let wait ()
                      (w-drag-paint gui)
                      (let ((event (call-with-mutex (w-gui/lock gui)
                                                    (lambda ()
                                                      ;; idle while it waits, as GetMessage is (WIN32-WAIT-IDLE)
                                                      (let ((input (w-gui/input gui)))
                                                        (setf (w-gui/idle gui) (null input))
                                                        (when input (setf (w-gui/input gui) (rest input)) (first input)))))))
                        (cond ((ended?))
                              ((null event)
                               (unless (w-serve-requests gui)                 ; D164: other programs' requests
                                 (w-unlocked (lambda () (sleep 1/100))))
                               (wait))
                              ((eq (first event) :mouse)
                               (destructuring-bind (x y message mouse-buttons) (rest event)
                                 (declare (ignore message))
                                 (setq point (cons x y) buttons mouse-buttons)))
                              ((eq (first event) :key)
                               (destructuring-bind (vk down? &optional alt?) (rest event)
                                 (declare (ignore alt?))
                                 (setf (w-gui/keys gui) (if down? (adjoin vk (w-gui/keys gui)) (remove vk (w-gui/keys gui))))
                                 (when (and down? (= vk 27)) (setq escape? t))))
                              (t (wait)))))
                    (next)))))
          (when (eq *w-dragging* gui) (setq *w-dragging* nil))
          (w-show-gui-cursor gui old-cursor))))))

(defun w-release-medium (medium)
  "Free the STGMEDIUM at MEDIUM as ReleaseStgMedium does: a stream's or storage's Release in any case (TYMED_ISTREAM,
D164; TYMED_ISTORAGE, D165), and then its pUnkForRelease's Release when it has one, else its HGLOBAL (TYMED_HGLOBAL),
its bitmap (TYMED_GDI) or its file, deleted, and its name (TYMED_FILE)."
  (let ((tymed (w-u32 medium)) (handle (w-u64 (+ medium 8))) (owner (w-u64 (+ medium 16))))
    (when (and (member tymed '(4 8)) (/= handle 0)) (w-com-call handle 2))
    (cond ((/= owner 0) (w-com-call owner 2))
          ((zerop handle))
          ((= tymed 1) (remhash handle (win32/global-sizes *w*)) (w-free handle))
          ((= tymed 16) (when (w-bitmap? (w-object handle)) (remhash handle (w-gui/handles (current-w-gui)))))
          ((= tymed 2) (let ((name (w-wstring handle)))
                         (when (w-find-file name) (w-delete name))
                         (w-free handle))))))

(define-win32 w-release-stg-medium ("ole32.dll" :callback "ReleaseStgMedium") (medium)
  "Free the STGMEDIUM at MEDIUM (W-RELEASE-MEDIUM)."
  (w-release-medium medium)
  0)
