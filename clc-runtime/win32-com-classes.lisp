;;; -*- mode: lisp; -*-
;;;; Another program's IDataObject and COM's classes for Win32 programs (D163, D164; split from win32-images.lisp):
;;;; a proxy whose calls the source program's Lisp thread makes (W-PROXY-FOR), CoCreateInstance, and the Shell's
;;;; drag and drop helper (IDragSourceHelper, IDropTargetHelper; *W-DRAG-IMAGES*).

(in-package "DJOS-SYSTEM")

;;; ---- another program's IDataObject (D164): a proxy whose calls that program's Lisp thread makes

(defun w-data-object-fetch (data formatetc)
  "In the program whose IDataObject DATA is: GetData of the FORMATETC's bytes FORMATETC (no target device), the
medium taken as a value (W-MEDIUM-TAKE, D165); (hresult tymed value)."
  (let ((cells (w-allocate 64 t)))
    (unwind-protect
         (progn (w-write cells formatetc)
                (w-put-u64 (+ cells 8) 0)
                (let ((result (w-com-call data 3 cells (+ cells 32))))
                  (if (logbitp 31 result)
                      (list result 0 nil)
                      (multiple-value-bind (tymed value) (w-medium-take (+ cells 32))
                        (if value (list result tymed value) (list #x80040069 0 nil))))))
      (w-free cells))))

(defun w-data-object-query (data formatetc)
  "In the program whose IDataObject DATA is: QueryGetData of the FORMATETC's bytes FORMATETC."
  (let ((cell (w-allocate 32 t)))
    (unwind-protect (progn (w-write cell formatetc) (w-put-u64 (+ cell 8) 0) (w-com-call data 5 cell))
      (w-free cell))))

(defun w-data-object-formats (data)
  "In the program whose IDataObject DATA is: the formats its EnumFormatEtc gives, (format . tymed) each, or NIL."
  (let ((cells (w-allocate 48 t)) (formats '()))
    (unwind-protect
         (unless (logbitp 31 (w-com-call data 8 1 cells))                          ; EnumFormatEtc(DATADIR_GET)
           (let ((enumerator (w-u64 cells)))
             (let next ()
               (w-put-u32 cells 0)
               (when (and (= (w-com-call enumerator 3 1 (+ cells 8) cells) 0) (= (w-u32 cells) 1))
                 (push (cons (logand (w-u32 (+ cells 8)) #xFFFF) (w-u32 (+ cells 32))) formats)
                 (next)))
             (w-com-call enumerator 2)))
      (w-free cells))
    (nreverse formats)))

(defun w-proxies ()
  "The current program's proxies of other programs' IDataObjects: the W-COM by (gui . address)."
  (let ((objects (win32/com-objects *w*)))
    (or (gethash :proxies objects) (setf (gethash :proxies objects) (make-hash-table :test 'equal)))))

(defun w-proxy-for (gui data)
  "In the current program, the proxy of the IDataObject DATA of the program whose GUI state is GUI: made (holding a
reference of DATA's, AddRef'd there) on first use, and held until W-PROXY-LET-GO."
  (let ((key (cons gui data)))
    (or (gethash key (w-proxies))
        (progn (w-ask gui (lambda () (w-com-call data 1)) :wait? nil)              ; AddRef, there
               (setf (gethash key (w-proxies)) (w-com-new :proxy-data-object key))))))

(defun w-proxy-let-go (gui data)
  "Let go of the current program's hold on its proxy of GUI's program's IDataObject DATA (the drag is over)."
  (let ((com (gethash (cons gui data) (w-proxies))))
    (when com
      (remhash (cons gui data) (w-proxies))
      (w-com-unref com))))

(defun w-proxy-ask (this function)
  "Call FUNCTION with the proxy THIS stands for, (gui . IDataObject), and give its answer: what FUNCTION gives that
program's Lisp thread to do (W-ASK) gives; NIL when that program ended."
  (let ((com (w-com-of this)))
    (and com (eq (w-com/kind com) :proxy-data-object)
         (destructuring-bind (gui . data) (w-com/state com)
           (let ((answer (w-ask gui (funcall function data)))) (and (not (eql answer 0)) answer))))))

(define-win32 w-proxy-get-data ("ole32.dll" :callback "DjosProxyGetData") (this formatetc medium)
  "IDataObject::GetData of another program's data object: its GetData there, the bytes brought here into a new
HGLOBAL or stream (as the FORMATETC allows) in the STGMEDIUM at MEDIUM; E_FAIL when that program ended."
  (let* ((octets (w-read formatetc 32)) (tymeds (w-u32 (+ formatetc 24)))
         (answer (w-proxy-ask this (lambda (data) (lambda () (w-data-object-fetch data octets))))))
    (if (null answer)
        +w-e-fail+
        (destructuring-bind (result tymed bytes) answer
          (declare (ignore tymed))
          (if (logbitp 31 result) result (w-fill-medium medium bytes tymeds))))))

(define-win32 w-proxy-query-get-data ("ole32.dll" :callback "DjosProxyQueryGetData") (this formatetc)
  "IDataObject::QueryGetData of another program's data object, asked there."
  (let ((octets (w-read formatetc 32)))
    (first (or (w-proxy-ask this (lambda (data) (lambda () (list (w-data-object-query data octets))))) (list +w-e-fail+)))))

(define-win32 w-proxy-enum-format-etc ("ole32.dll" :callback "DjosProxyEnumFormatEtc") (this (direction :uint) out)
  "IDataObject::EnumFormatEtc of another program's data object: an IEnumFORMATETC here of the formats its own gives
there (DATADIR_GET only)."
  (if (/= direction 1)
      +w-e-not-implemented+
      (let ((formats (w-proxy-ask this (lambda (data) (lambda () (list (w-data-object-formats data)))))))
        (if (null formats)
            +w-e-fail+
            (let ((formats (first formats)))
              (w-put-u64 out (w-com/address (w-com-new :format-enumerator (cons formats formats))))
              0)))))

;;; ---- COM's classes: the Shell's drag and drop helper (D163)

(define-win32 w-co-create-instance ("ole32.dll" "CoCreateInstance") (clsid nil nil iid out)
  "A new object of the class CLSID, through its interface IID, at OUT: DJOS has the Shell's drag and drop helper
(CLSID_DragDropHelper: IDragSourceHelper and IDropTargetHelper); REGDB_E_CLASSNOTREG for any other."
  (cond ((zerop out) +w-e-pointer+)
        ((string= (w-guid clsid) "4657278A-411B-11D2-839A-00C04FD918D0")
         (let* ((com (w-com-new :drag-helper)) (result (w-com-query com (w-guid iid) out)))
           (decf (w-com/refs com))
           (when (logbitp 31 result) (w-free (w-com/address com)))
           result))
        (t (w-put-u64 out 0) #x80040154)))

(define-win32 w-co-task-mem-alloc ("ole32.dll" "CoTaskMemAlloc") (size)
  "COM's task memory: a block of the program's heap." (w-allocate size))
(define-win32 w-co-task-mem-free ("ole32.dll" "CoTaskMemFree") (address)
  "Free CoTaskMemAlloc's block." (w-free address) 0)

(define-win32 w-string-from-guid2 ("ole32.dll" "StringFromGUID2") (guid text (size :uint))
  "The GUID at GUID as {8-4-4-4-12} upper-case hexadecimal digits at TEXT, which has room for SIZE characters: the
characters written with the terminator (39), or 0 when they do not fit."
  (let ((string (format nil "{~A}" (w-guid guid))))
    (if (< size (1+ (length string))) 0 (progn (w-put-wstring text string) (1+ (length string))))))

(define-win32 w-string-from-clsid ("ole32.dll" "StringFromCLSID" "StringFromIID") (guid out)
  "The GUID at GUID as {8-4-4-4-12} upper-case hexadecimal digits in a block of CoTaskMemAlloc's, at OUT: S_OK."
  (let* ((string (format nil "{~A}" (w-guid guid))) (text (w-allocate (* 2 (1+ (length string))))))
    (w-put-wstring text string)
    (w-put-u64 out text)
    0))

(defvar *w-drag-images* (make-hash-table :test 'equal)
  "The drag images IDragSourceHelper made, of every program (D164: a drag goes from one to another): the image (as
DRAW-OVERLAY takes it, hotspot last) by (process . IDataObject address).")
(defvar *w-drag-images-lock* (make-mutex :name "win32 drag images") "Guards *W-DRAG-IMAGES*.")

(defun w-drag-image (data)
  "The drag image of the current program's IDataObject DATA, or, for a proxy of another program's object (D164),
that object's; NIL when there is none."
  (let* ((com (w-com-of data))
         (key (if (and com (eq (w-com/kind com) :proxy-data-object))
                  (destructuring-bind (gui . object) (w-com/state com) (cons (w-gui/process gui) object))
                  (cons *w-process* data))))
    (call-with-mutex *w-drag-images-lock* (lambda () (gethash key *w-drag-images*)))))

(defun w-set-drag-image (data image)
  "Make IMAGE the drag image of the current program's IDataObject DATA, forgetting those of programs that ended."
  (call-with-mutex *w-drag-images-lock*
    (lambda ()
      (let ((ended '()))
        (maphash (lambda (key value) (declare (ignore value)) (when (process-ended? (car key)) (push key ended)))
                 *w-drag-images*)
        (dolist (key ended) (remhash key *w-drag-images*)))
      (setf (gethash (cons *w-process* data) *w-drag-images*) image))))

(defun w-bitmap-drag-image (bitmap x y key)
  "The drag image (as DRAW-OVERLAY takes it) of BITMAP, its hotspot at X, Y: a COLORREF KEY's pixels clear (CLR_NONE
#xFFFFFFFF: the bitmap's own alpha, all opaque when it has none)."
  (let* ((width (w-bitmap/width bitmap)) (height (w-bitmap/height bitmap)) (n (* width height))
         (source (w-octet-vector (w-bitmap/pixels bitmap)))
         (pixels (w-new-octets (* 4 n))) (alpha (w-new-octets n)) (key (ldb (byte 32 0) key))
         (any-alpha? (and (= key #xFFFFFFFF) (dotimes (k n nil) (when (plusp (%octet-ref source (+ (* 4 k) 3))) (return t))))))
    (dotimes (k (* 4 n)) (%octet-set pixels k (%octet-ref source k)))
    (dotimes (k n)
      (let ((pixel (logior (%octet-ref source (* 4 k)) (ash (%octet-ref source (+ (* 4 k) 1)) 8)
                           (ash (%octet-ref source (+ (* 4 k) 2)) 16))))
        (%octet-set alpha k (cond ((/= key #xFFFFFFFF) (if (= (w-pixel-colorref pixel) (ldb (byte 24 0) key)) 0 255))
                                  (any-alpha? (%octet-ref source (+ (* 4 k) 3)))
                                  (t 255)))))
    (list width height pixels alpha x y)))

(defun w-drag-source-from-bitmap (shdragimage data)
  "IDragSourceHelper::InitializeFromBitmap: the SHDRAGIMAGE at SHDRAGIMAGE (its bitmap now the system's) becomes the
drag image of the IDataObject DATA."
  (let ((bitmap (w-object (w-u64 (+ shdragimage 16)))))
    (if (not (w-bitmap? bitmap))
        +w-e-invalid-argument+
        (progn (w-set-drag-image data (w-bitmap-drag-image bitmap (w-s32 (w-u32 (+ shdragimage 8)))
                                                           (w-s32 (w-u32 (+ shdragimage 12))) (w-u32 (+ shdragimage 24))))
               (remhash (w-u64 (+ shdragimage 16)) (w-gui/handles (current-w-gui)))
               0))))

(define-win32 w-drag-source-initialize-from-bitmap ("ole32.dll" "DjosDragSourceFromBitmap") (this shdragimage data)
  "IDragSourceHelper::InitializeFromBitmap (W-DRAG-SOURCE-FROM-BITMAP)."
  (declare (ignore this))
  (w-drag-source-from-bitmap shdragimage data))

(define-win32 w-drag-source-initialize-from-window ("ole32.dll" :callback "DjosDragSourceFromWindow") (this hwnd point data)
  "IDragSourceHelper::InitializeFromWindow: a list view's drag image is its first selected item; any other window
is asked for one (the registered message ShellGetDragImage with a SHDRAGIMAGE).  The hotspot at POINT within the
image (NULL: its middle).  E_FAIL when there is none."
  (declare (ignore this))
  (let ((control (w-control-of hwnd)) (window (lookup-w-window hwnd)))
    (flet ((hotspot (image)
             (destructuring-bind (width height pixels alpha &rest more) image
               (declare (ignore more))
               (if (zerop point)
                   (list width height pixels alpha (floor width 2) (floor height 2))
                   (list width height pixels alpha (w-s32 (w-u32 point)) (w-s32 (w-u32 (+ point 4))))))))
      (cond ((and control (eq (w-control/kind control) :listview) (w-listview-selected control))
             (let* ((handle (w-listview-drag-image control (first (w-listview-selected control)) 0))
                    (list (w-image-list-of handle)) (icon (aref (w-image-list/images list) 0)))
               (remhash handle (w-gui/handles (current-w-gui)))
               (w-set-drag-image data (hotspot (list (w-icon/width icon) (w-icon/height icon) (w-octet-vector (w-icon/pixels icon))
                                                     (w-octet-vector (w-icon/alpha icon)) 0 0)))
               0))
            (window
             (let ((shdragimage (w-allocate 32 t)))
               (unwind-protect
                    (if (and (/= (w-send window (w-atom "ShellGetDragImage") 0 shdragimage) 0)
                             (= (w-drag-source-from-bitmap shdragimage data) 0))
                        (progn (unless (zerop point)
                                 (w-set-drag-image data (hotspot (w-drag-image data))))
                               0)
                        +w-e-fail+)
                 (w-free shdragimage))))
            (t +w-e-fail+)))))

(defun w-drop-helper-show (image x y)
  "Show the drag image IMAGE with its hotspot at the screen point X, Y, translucent; NIL IMAGE: take it away."
  (if image
      (set-canvas-drag (w-screen) x y image +w-drag-opacity+)
      (when *w-screen* (set-canvas-drag *w-screen* 0 0 nil))))

(defun w-drop-helper-state ()
  "The current program's drop target helper state: a list (image x y shown?), the image the drag's data object
has."
  (let ((objects (win32/com-objects *w*)))
    (or (gethash :drop-helper objects) (setf (gethash :drop-helper objects) (list nil 0 0 t)))))

(defun w-drop-helper-move (point)
  "Move the drop target helper's image to the screen POINT (a POINT's address) and show it unless hidden."
  (let ((state (w-drop-helper-state)))
    (setf (second state) (w-s32 (w-u32 point)) (third state) (w-s32 (w-u32 (+ point 4))))
    (w-drop-helper-show (and (fourth state) (first state)) (second state) (third state))
    0))

(define-win32 w-drop-target-helper-drag-enter ("ole32.dll" "DjosDropTargetDragEnter") (this nil data point nil)
  "IDropTargetHelper::DragEnter: the drag image of the IDataObject DATA (IDragSourceHelper's; D164: of another
program's, through its proxy) shows at POINT."
  (declare (ignore this))
  (setf (first (w-drop-helper-state)) (w-drag-image data))
  (w-drop-helper-move point))

(define-win32 w-drop-target-helper-drag-over ("ole32.dll" "DjosDropTargetDragOver") (this point nil)
  "IDropTargetHelper::DragOver: the drag image moves to POINT."
  (declare (ignore this))
  (w-drop-helper-move point))

(define-win32 w-drop-target-helper-drag-leave ("ole32.dll" "DjosDropTargetDragLeave") (this)
  "IDropTargetHelper::DragLeave: the drag image goes."
  (declare (ignore this))
  (setf (first (w-drop-helper-state)) nil)
  (w-drop-helper-show nil 0 0)
  0)

(define-win32 w-drop-target-helper-drop ("ole32.dll" "DjosDropTargetDrop") (this nil nil nil)
  "IDropTargetHelper::Drop: the drag image goes."
  (declare (ignore this))
  (setf (first (w-drop-helper-state)) nil)
  (w-drop-helper-show nil 0 0)
  0)

(define-win32 w-drop-target-helper-show ("ole32.dll" "DjosDropTargetShow") (this (show :int))
  "IDropTargetHelper::Show: hide the drag image (SHOW false), as while the target paints, or show it again."
  (declare (ignore this))
  (let ((state (w-drop-helper-state)))
    (setf (fourth state) (/= show 0))
    (w-drop-helper-show (and (fourth state) (first state)) (second state) (third state))
    0))

(defun w-forget-drag-images ()
  "When an image starts: the programs whose drag images these were are over."
  (clrhash *w-drag-images*))

(push 'w-forget-drag-images *init-hooks*)
