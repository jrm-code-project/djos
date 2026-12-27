;;; -*- mode: lisp; -*-
;;;; DJOS's own COM objects for Win32 programs (D163, D164): W-COM, vtables of
;;;; Djos... system functions (+W-COM-METHODS+, +W-COM-INTERFACES+), OleGetClipboard's IDataObject and
;;;; IEnumFORMATETC, and CreateStreamOnHGlobal's IStream (W-STREAM, TYMED_ISTREAM).

(in-package "DJOS-SYSTEM")

;;; Results and modes of structured storage
(defconstant +w-stg-e-invalid-function+ #x80030001 "STG_E_INVALIDFUNCTION.")
(defconstant +w-stg-e-file-not-found+ #x80030002 "STG_E_FILENOTFOUND.")
(defconstant +w-stg-e-path-not-found+ #x80030003 "STG_E_PATHNOTFOUND.")
(defconstant +w-stg-e-access-denied+ #x80030005 "STG_E_ACCESSDENIED.")
(defconstant +w-stg-e-invalid-pointer+ #x80030009 "STG_E_INVALIDPOINTER.")
(defconstant +w-stg-e-file-already-exists+ #x80030050 "STG_E_FILEALREADYEXISTS.")
(defconstant +w-stg-e-invalid-parameter+ #x80030057 "STG_E_INVALIDPARAMETER.")
(defconstant +w-stg-e-propset-mismatched+ #x800300F0 "STG_E_PROPSETMISMATCHED.")
(defconstant +w-stg-e-invalid-name+ #x800300FC "STG_E_INVALIDNAME.")
(defconstant +w-stg-e-invalid-flag+ #x800300FF "STG_E_INVALIDFLAG.")
(defconstant +w-stgm-create+ #x1000 "STGM_CREATE: replace what has the name.")
(defconstant +w-stgm-transacted+ #x10000 "STGM_TRANSACTED.")
(defconstant +w-stgm-priority+ #x40000 "STGM_PRIORITY.")

;;; ---- DJOS's own COM objects (D163): OleGetClipboard's IDataObject, CoCreateInstance's drag and drop helper

(defstruct (w-com (:conc-name w-com/) (:constructor make-w-com (kind address)) (:copier nil))
  "An object of DJOS's own that a program holds through COM (D163): its KIND (:data-object, :format-enumerator or
:drag-helper; D164: :stream, :proxy-data-object) and ADDRESS in the program's heap, where its vtable pointers are
(a :drag-helper has two: its IDragSourceHelper, then its IDropTargetHelper; D167: a :storage its IStorage, then
its IPropertySetStorage); its reference count, and what its kind
keeps (an enumerator: the formats left; a stream: a W-STREAM; a proxy: (gui . IDataObject) of the program whose
object it stands for)."
  (kind nil :read-only t) (address 0 :read-only t) (refs 1) (state nil))

(defparameter +w-com-methods+
  '((:data-object "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosDataObjectGetData"
     "DjosComNotImplemented" "DjosDataObjectQueryGetData" "DjosComNotImplemented" "DjosComNotImplemented"
     "DjosDataObjectEnumFormatEtc" "DjosDataObjectNoAdvise" "DjosDataObjectNoAdvise" "DjosDataObjectNoAdvise")
    (:format-enumerator "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosEnumFormatNext"
     "DjosEnumFormatSkip" "DjosEnumFormatReset" "DjosEnumFormatClone")
    (:drag-source-helper "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosDragSourceFromBitmap"
     "DjosDragSourceFromWindow")
    (:drop-target-helper "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosDropTargetDragEnter"
     "DjosDropTargetDragLeave" "DjosDropTargetDragOver" "DjosDropTargetDrop" "DjosDropTargetShow")
    ;; D164
    (:stream "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosStreamRead" "DjosStreamWrite"
     "DjosStreamSeek" "DjosStreamSetSize" "DjosStreamCopyTo" "DjosStreamCommit" "DjosStreamCommit"
     "DjosStreamNoLocks" "DjosStreamNoLocks" "DjosStreamStat" "DjosStreamClone")
    (:proxy-data-object "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosProxyGetData"
     "DjosComNotImplemented" "DjosProxyQueryGetData" "DjosComNotImplemented" "DjosComNotImplemented"
     "DjosProxyEnumFormatEtc" "DjosDataObjectNoAdvise" "DjosDataObjectNoAdvise" "DjosDataObjectNoAdvise")
    ;; D165
    (:storage "DjosComQueryInterface" "DjosComAddRef" "DjosStorageRelease" "DjosStorageCreateStream"
     "DjosStorageOpenStream" "DjosStorageCreateStorage" "DjosStorageOpenStorage" "DjosStorageCopyTo"
     "DjosStorageMoveElementTo" "DjosStorageCommit" "DjosStorageRevert" "DjosStorageEnumElements"
     "DjosStorageDestroyElement" "DjosStorageRenameElement" "DjosStorageSetElementTimes" "DjosStorageSetClass"
     "DjosStorageSetStateBits" "DjosStorageStat")
    (:stat-enumerator "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosEnumStatNext"
     "DjosEnumStatSkip" "DjosEnumStatReset" "DjosEnumStatClone")
    (:lock-bytes "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosLockBytesReadAt"
     "DjosLockBytesWriteAt" "DjosStreamCommit" "DjosLockBytesSetSize" "DjosStreamNoLocks" "DjosStreamNoLocks"
     "DjosLockBytesStat")
    (:keeper "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease")
    ;; D167: a storage's IPropertySetStorage, IPropertyStorage and the enumerators
    (:property-set-storage "DjosComQueryInterface" "DjosComAddRef" "DjosStorageRelease" "DjosPropertySetCreate"
     "DjosPropertySetOpen" "DjosPropertySetDelete" "DjosPropertySetEnum")
    (:property-storage "DjosComQueryInterface" "DjosComAddRef" "DjosPropertyRelease" "DjosPropertyReadMultiple"
     "DjosPropertyWriteMultiple" "DjosPropertyDeleteMultiple" "DjosPropertyReadPropertyNames"
     "DjosPropertyWritePropertyNames" "DjosPropertyDeletePropertyNames" "DjosPropertyCommit" "DjosPropertyRevert"
     "DjosPropertyEnum" "DjosPropertySetTimes" "DjosPropertySetClass" "DjosPropertyStat")
    (:property-enumerator "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosEnumPropertyNext"
     "DjosEnumStatSkip" "DjosEnumStatReset" "DjosEnumPropertyClone")
    (:property-set-enumerator "DjosComQueryInterface" "DjosComAddRef" "DjosComRelease" "DjosEnumPropertySetNext"
     "DjosEnumStatSkip" "DjosEnumStatReset" "DjosEnumPropertyClone"))
  "The methods of each vtable of DJOS's COM objects, by name of the system function each is, in vtable order.")

(defparameter +w-com-interfaces+
  '((:data-object ("00000000-0000-0000-C000-000000000046" . 0) ("0000010E-0000-0000-C000-000000000046" . 0))
    (:format-enumerator ("00000000-0000-0000-C000-000000000046" . 0) ("00000103-0000-0000-C000-000000000046" . 0))
    (:drag-helper ("00000000-0000-0000-C000-000000000046" . 0) ("DE5BF786-477A-11D2-839D-00C04FD918D0" . 0)
     ("4657278B-411B-11D2-839A-00C04FD918D0" . 8))
    ;; D164: IStream and ISequentialStream; another program's IDataObject
    (:stream ("00000000-0000-0000-C000-000000000046" . 0) ("0000000C-0000-0000-C000-000000000046" . 0)
     ("0C733A30-2A1C-11CE-ADE5-00AA0044773D" . 0))
    (:proxy-data-object ("00000000-0000-0000-C000-000000000046" . 0) ("0000010E-0000-0000-C000-000000000046" . 0))
    ;; D165: IStorage, IEnumSTATSTG, ILockBytes
    (:storage ("00000000-0000-0000-C000-000000000046" . 0) ("0000000B-0000-0000-C000-000000000046" . 0)
     ("0000013A-0000-0000-C000-000000000046" . 8))                                     ; D167: IPropertySetStorage
    (:stat-enumerator ("00000000-0000-0000-C000-000000000046" . 0) ("0000000D-0000-0000-C000-000000000046" . 0))
    (:lock-bytes ("00000000-0000-0000-C000-000000000046" . 0) ("0000000A-0000-0000-C000-000000000046" . 0))
    (:keeper ("00000000-0000-0000-C000-000000000046" . 0))
    ;; D167: IPropertyStorage, IEnumSTATPROPSTG, IEnumSTATPROPSETSTG
    (:property-storage ("00000000-0000-0000-C000-000000000046" . 0) ("00000138-0000-0000-C000-000000000046" . 0))
    (:property-enumerator ("00000000-0000-0000-C000-000000000046" . 0) ("00000139-0000-0000-C000-000000000046" . 0))
    (:property-set-enumerator ("00000000-0000-0000-C000-000000000046" . 0) ("0000013B-0000-0000-C000-000000000046" . 0)))
  "The interfaces each kind of DJOS COM object answers QueryInterface for: (IID . offset of its vtable pointer).")

(defun w-guid (address)
  "The GUID at ADDRESS as a string, 8-4-4-4-12 upper-case hexadecimal digits."
  (let ((b (w-read address 16)))
    (format nil "~8,'0X-~4,'0X-~4,'0X-~2,'0X~2,'0X-~{~2,'0X~}" (little-endian-u32 b 0) (u16 b 4) (u16 b 6)
            (aref b 8) (aref b 9) (coerce (subseq b 10 16) 'list))))

(defun w-com-vtable (kind)
  "The current program's vtable for KIND (of +W-COM-METHODS+), made once in its heap."
  (let ((objects (win32/com-objects *w*)))
    (or (gethash kind objects)
        (setf (gethash kind objects)
              (let* ((methods (rest (assoc kind +w-com-methods+))) (vtable (w-allocate (* 8 (length methods)))))
                (let ((at vtable))
                  (dolist (name methods vtable)
                    (w-put-u64 at (w-function-address name))
                    (incf at 8))))))))

(defun w-com-new (kind &optional state)
  "A new DJOS COM object of KIND holding STATE, one reference: its W-COM."
  (let* ((vtables (case kind
                     (:drag-helper '(:drag-source-helper :drop-target-helper))
                     (:storage '(:storage :property-set-storage))                     ; D167
                     (t (list kind))))
         (address (w-allocate (* 8 (length vtables)) t))
         (com (make-w-com kind address)))
    (setf (w-com/state com) state)
    (let ((at address))
      (dolist (vtable vtables)
        (w-put-u64 at (w-com-vtable vtable))
        (setf (gethash at (win32/com-objects *w*)) com)
        (incf at 8)))
    com))

(defun w-com-of (this)
  "The DJOS COM object THIS (an interface pointer of one) is, or NIL."
  (let ((com (gethash this (win32/com-objects *w*)))) (and (w-com-p com) com)))

(defun w-com-query (com iid out)
  "QueryInterface of COM for the interface IID (a string) into OUT: S_OK, with a reference more, or E_NOINTERFACE."
  (let ((offset (cdr (assoc iid (rest (assoc (w-com/kind com) +w-com-interfaces+)) :test #'string=))))
    (cond ((zerop out) +w-e-pointer+)
          (offset (w-put-u64 out (+ (w-com/address com) offset)) (incf (w-com/refs com)) 0)
          (t (w-put-u64 out 0) +w-e-no-interface+))))

(define-win32 w-com-query-interface ("ole32.dll" "DjosComQueryInterface") (this riid out)
  "IUnknown::QueryInterface of DJOS's COM objects."
  (let ((com (w-com-of this))) (if com (w-com-query com (w-guid riid) out) +w-e-no-interface+)))

(define-win32 w-com-add-ref ("ole32.dll" "DjosComAddRef") (this)
  "IUnknown::AddRef of DJOS's COM objects: the count after."
  (let ((com (w-com-of this))) (if com (incf (w-com/refs com)) 0)))

(defun w-com-unref (com)
  "One reference to the DJOS COM object COM less: the count after; at 0 the object is gone, and what it held with
it (a stream's HGLOBAL when it was to be freed with it; a proxy's object in its own program, D164; a keeper's
object, which another program gave as a file's pUnkForRelease, released there, D165; a storage's root written
to its file or ILockBytes, D166)."
  (if (plusp (decf (w-com/refs com)))
      (w-com/refs com)
      (let ((address (w-com/address com)) (state (w-com/state com)))
        (remhash address (win32/com-objects *w*))
        (remhash (+ address 8) (win32/com-objects *w*))
        (w-free address)
        (case (w-com/kind com)
          (:stream (let ((store (w-stream/store state)))
                     (when (and (zerop (decf (w-stream-store/open store))) (w-stream-store/delete? store)
                                (/= (w-stream-store/hglobal store) 0))
                       (remhash (w-stream-store/hglobal store) (win32/global-sizes *w*))
                       (w-free (w-stream-store/hglobal store)))
                     (when (w-stream/root state) (w-storage-touched (w-stream/root state)))))   ; D166
          (:storage (w-storage-gone state))                                                    ; D166
          (:property-storage (w-property-storage-gone state))                                  ; D167
          (:lock-bytes (when (and (w-stream-store/delete? state) (/= (w-stream-store/hglobal state) 0))  ; D165
                         (remhash (w-stream-store/hglobal state) (win32/global-sizes *w*))
                         (w-free (w-stream-store/hglobal state))))
          (:proxy-data-object (destructuring-bind (gui . data) state
                                (w-ask gui (lambda () (w-com-call data 2)) :wait? nil)))  ; Release, there
          (:keeper (w-keeper-let-go state)))
        0)))

(define-win32 w-com-release ("ole32.dll" "DjosComRelease") (this)
  "IUnknown::Release of DJOS's COM objects (W-COM-UNREF): the count after."
  (let ((com (w-com-of this))) (if com (w-com-unref com) 0)))

(define-win32 w-com-not-implemented ("ole32.dll" "DjosComNotImplemented") ()
  "E_NOTIMPL, for the methods DJOS's COM objects lack." +w-e-not-implemented+)

;;; the clipboard's IDataObject

(defun w-put-formatetc (address format &optional tymed)
  "Write a FORMATETC of FORMAT at ADDRESS: the content, every index, in TYMED's media (by default an HGLOBAL, an
HBITMAP for CF_BITMAP)."
  (w-write address (zero-octets 32))
  (w-put-u16 address format)
  (w-put-u32 (+ address 16) 1)                                                    ; DVASPECT_CONTENT
  (w-put-u32 (+ address 20) #xFFFFFFFF)                                           ; lindex -1
  (w-put-u32 (+ address 24) (or tymed (if (= format 2) 16 1))))                   ; TYMED_GDI, TYMED_HGLOBAL

(defun w-fill-medium (medium data tymeds)
  "Fill the STGMEDIUM at MEDIUM with DATA (bytes, a W-BITMAP, or D165's W-FILE-MEDIUM or W-STORAGE-NODE), in one of
the media TYMEDS allows: a new HGLOBAL (TYMED_HGLOBAL), a new stream of the bytes (TYMED_ISTREAM, D164), an HBITMAP
(TYMED_GDI), the file's name (TYMED_FILE; with a keeper as pUnkForRelease when the source gave one, D165) or a new
storage of a copy of the node (TYMED_ISTORAGE), the program's to release; S_OK, or DV_E_TYMED when it allows none of
those DATA can be (a file's keeper then let go)."
  (multiple-value-bind (tymed handle owner)
      (cond ((w-bitmap? data) (if (logtest tymeds 16) (values 16 (w-new-handle data)) (values nil 0)))
            ((w-file-medium-p data)
             (if (logtest tymeds 2)
                 (let* ((octets (w-wide-octets (w-file-medium/name data))) (address (w-allocate (length octets)))
                        (keeper (w-file-medium/keeper data)))
                   (w-write address octets)
                   (values 2 address (if keeper (w-com/address (w-com-new :keeper keeper)) 0)))
                 (progn (when (w-file-medium/keeper data) (w-keeper-let-go (w-file-medium/keeper data)))
                        (values nil 0))))
            ((w-storage-node-p data)
             (if (logtest tymeds 8) (values 8 (w-com/address (w-storage-new (w-storage-copy data)))) (values nil 0)))
            ((logtest tymeds 1) (let ((address (w-allocate (length data))))
                                  (w-write address data)
                                  (setf (gethash address (win32/global-sizes *w*)) (length data))
                                  (values 1 address)))
            ((logtest tymeds 4) (values 4 (w-com/address (w-stream-new data))))
            (t (values nil 0)))
    (if (null tymed)
        #x80040069
        (progn (w-put-u32 medium tymed)
               (w-put-u32 (+ medium 4) 0)
               (w-put-u64 (+ medium 8) handle)
               (w-put-u64 (+ medium 16) (or owner 0))
               0))))

(define-win32 w-data-object-get-data ("ole32.dll" :callback "DjosDataObjectGetData") (this formatetc medium)
  "IDataObject::GetData of the clipboard's data object (OleGetClipboard): what the clipboard has of the FORMATETC's
format (rendered by its owner first when it was delayed, D164), as a new HGLOBAL, stream (D164) or HBITMAP in a
STGMEDIUM at MEDIUM that the program releases; DV_E_FORMATETC when it has none, DV_E_TYMED when the medium asked
for is not one DJOS gives.  D165: a storage or a bitmap OLE took too, and a format it could not take (a file's)
asked of the object OleSetClipboard was given, in its own program, while it is on the clipboard."
  (declare (ignore this))
  (let ((format (logand (w-u32 formatetc) #xFFFF)) (tymed (w-u32 (+ formatetc 24))))
    (w-clipboard-render format)
    (let ((data (call-with-w-clipboard (lambda () (w-clipboard-data format))))
          (source (call-with-w-clipboard
                    (lambda () (and (assoc format (w-clipboard/live *w-clipboard*)) (w-clipboard/data-object *w-clipboard*))))))
      (cond ((and data (not (eq data :delayed))) (w-fill-medium medium data tymed))
            (source (w-clipboard-live-fetch source formatetc medium))
            (t #x80040064)))))

(defun w-clipboard-live-fetch (source formatetc medium)
  "GetData of the FORMATETC at FORMATETC from SOURCE, (process . IDataObject), in that process (W-ASK), into the
STGMEDIUM at MEDIUM here (D165); E_FAIL when that program is gone."
  (destructuring-bind (process . data) source
    (let ((gui (w-process-gui process)) (octets (w-read formatetc 32)) (tymeds (w-u32 (+ formatetc 24))))
      (let ((answer (and gui (w-ask gui (lambda () (w-data-object-fetch data octets))))))
        (if (not (consp answer))
            +w-e-fail+
            (destructuring-bind (result tymed value) answer
              (declare (ignore tymed))
              (if (logbitp 31 result) result (w-fill-medium medium value tymeds))))))))

(define-win32 w-data-object-query-get-data ("ole32.dll" "DjosDataObjectQueryGetData") (this formatetc)
  "IDataObject::QueryGetData of the clipboard's data object: S_OK when the clipboard has the format, else
DV_E_FORMATETC."
  (declare (ignore this))
  (let ((format (logand (w-u32 formatetc) #xFFFF)))
    (if (call-with-w-clipboard (lambda () (or (w-clipboard-data format) (assoc format (w-clipboard/live *w-clipboard*)))))
        0
        #x80040064)))

(define-win32 w-data-object-enum-format-etc ("ole32.dll" "DjosDataObjectEnumFormatEtc") (this (direction :uint) out)
  "IDataObject::EnumFormatEtc of the clipboard's data object: an IEnumFORMATETC of the formats it has now (DATADIR_GET
only)."
  (declare (ignore this))
  (if (/= direction 1)
      +w-e-not-implemented+
      (let ((formats (call-with-w-clipboard
                       (lambda ()
                         ;; those OLE got in a stream offered in one too (D164); a storage or a bitmap as it is,
                         ;; then the formats its object gives anew (D165)
                         (append (mapcar (lambda (f)
                                           (let ((data (w-clipboard-data f)))
                                             (cond ((member f (w-clipboard/streams *w-clipboard*)) (cons f 5))
                                                   ((w-storage-node-p data) (cons f 8))
                                                   ((and (w-bitmap? data) (/= f 2)) (cons f 16))
                                                   (t f))))
                                         (w-clipboard-formats))
                                 (copy-list (w-clipboard/live *w-clipboard*)))))))
        (w-put-u64 out (w-com/address (w-com-new :format-enumerator (cons formats formats))))
        0)))

(define-win32 w-data-object-no-advise ("ole32.dll" "DjosDataObjectNoAdvise") ()
  "DAdvise and its kin: OLE_E_ADVISENOTSUPPORTED." #x80040003)

(define-win32 w-enum-format-next ("ole32.dll" "DjosEnumFormatNext") (this (count :uint) array fetched)
  "IEnumFORMATETC::Next: up to COUNT FORMATETCs into ARRAY, how many at FETCHED; S_OK when all, else S_FALSE.  An
entry is a format, or (format . tymed) (D164)."
  (let* ((com (w-com-of this)) (state (and com (w-com/state com))) (n 0))
    (when state
      (do () ((or (>= n count) (null (cdr state))))
        (let ((entry (pop (cdr state))))
          (if (consp entry)
              (w-put-formatetc (+ array (* 32 n)) (car entry) (cdr entry))
              (w-put-formatetc (+ array (* 32 n)) entry)))
        (incf n)))
    (unless (zerop fetched) (w-put-u32 fetched n))
    (if (= n count) 0 1)))

(define-win32 w-enum-format-skip ("ole32.dll" "DjosEnumFormatSkip") (this (count :uint))
  "IEnumFORMATETC::Skip: S_OK, or S_FALSE when fewer than COUNT were left."
  (let ((state (w-com/state (w-com-of this))))
    (if (> count (length (cdr state)))
        (progn (setf (cdr state) '()) 1)
        (progn (setf (cdr state) (nthcdr count (cdr state))) 0))))

(define-win32 w-enum-format-reset ("ole32.dll" "DjosEnumFormatReset") (this)
  "IEnumFORMATETC::Reset: back to the first format."
  (let ((state (w-com/state (w-com-of this)))) (setf (cdr state) (car state)) 0))

(define-win32 w-enum-format-clone ("ole32.dll" "DjosEnumFormatClone") (this out)
  "IEnumFORMATETC::Clone: a new enumerator where this one is."
  (let ((state (w-com/state (w-com-of this))))
    (w-put-u64 out (w-com/address (w-com-new :format-enumerator (cons (car state) (cdr state)))))
    0))

;;; OLE's clipboard functions

(define-win32 w-ole-set-clipboard ("ole32.dll" :callback "OleSetClipboard") (data)
  "Put the IDataObject DATA on the clipboard (NULL: empty it): each format its EnumFormatEtc gives in an HGLOBAL,
or in a stream (D164), is taken from GetData now, so every program sees it at once, and DATA is kept (AddRef) for
OleIsCurrentClipboard until OleFlushClipboard or the clipboard changes; the clipboard's owner told first
(WM_DESTROYCLIPBOARD).  S_OK, CLIPBRD_E_CANT_OPEN, or the object's failure."
  (if (not (call-with-w-clipboard #'w-clipboard-free?))
      #x800401D0
      (let ((formats '()) (streams '()) (live '()) (cells (w-allocate 64 t)))
        ;; the formats and their bytes, asked of DATA before the clipboard is taken
        (unless (zerop data)
          (let ((result (w-com-call data 8 1 cells)))                              ; EnumFormatEtc(DATADIR_GET)
            (when (logbitp 31 result) (w-free cells) (return-from w-ole-set-clipboard result))
            (let ((enumerator (w-u64 cells)) (formatetc (+ cells 8)) (medium (+ cells 40)))
              (let next ()
                (w-put-u32 cells 0)
                (when (and (= (w-com-call enumerator 3 1 formatetc cells) 0) (= (w-u32 cells) 1)) ; Next
                  (let ((format (logand (w-u32 formatetc) #xFFFF)) (tymeds (w-u32 (+ formatetc 24))))
                    ;; an HGLOBAL's, else a stream's (D164), a storage's or a bitmap's (D165), taken now
                    (unless (or (assoc format formats) (assoc format live))
                      (if (logtest tymeds 29)
                          (progn
                            (w-put-u32 (+ formatetc 24) (find-if (lambda (m) (logtest tymeds m)) '(1 4 8 16)))
                            (when (= (w-com-call data 3 formatetc medium) 0)          ; GetData
                              (multiple-value-bind (tymed value) (w-medium-take medium)
                                (when value
                                  (push (cons format value) formats)
                                  (when (= tymed 4) (push format streams))))))
                          ;; D165: a file is made for each reader, by DATA while it is on the clipboard
                          (push (cons format tymeds) live))))
                  (next)))
              (w-com-call enumerator 2))))                                         ; Release
        (w-free cells)
        (w-clipboard-destroy-notice)
        (call-with-w-clipboard
          (lambda ()
            (let ((clipboard *w-clipboard*))
              (w-clipboard-release-object)
              (unless (zerop data)
                (w-com-call data 1)                                                ; AddRef
                (setf (w-clipboard/data-object clipboard) (cons *w-process* data)))
              (setf (w-clipboard/formats clipboard) (reverse formats) (w-clipboard/owner clipboard) 0
                    (w-clipboard/streams clipboard) streams (w-clipboard/live clipboard) (reverse live))
              (w-clipboard-changed!)
              (setf (w-clipboard/changed clipboard) nil)
              (w-clipboard-notify))))
        0)))

(define-win32 w-ole-get-clipboard ("ole32.dll" "OleGetClipboard") (out)
  "An IDataObject of the clipboard at OUT (DJOS's: it gives what the clipboard has when it is asked): S_OK."
  (w-put-u64 out (w-com/address (w-com-new :data-object)))
  0)

(define-win32 w-ole-is-current-clipboard ("ole32.dll" "OleIsCurrentClipboard") (data)
  "S_OK when the IDataObject DATA is the one this program put on the clipboard and it is still there, else S_FALSE."
  (if (equal (w-clipboard/data-object *w-clipboard*) (cons *w-process* data)) 0 1))

(define-win32 w-ole-flush-clipboard ("ole32.dll" :callback "OleFlushClipboard") ()
  "Let go of the IDataObject this program put on the clipboard (Release), leaving its formats there: S_OK."
  (call-with-w-clipboard
    (lambda ()
      (let ((object (w-clipboard/data-object *w-clipboard*)))
        (when (and object (eq (car object) *w-process*)) (w-clipboard-release-object))
        0))))

;;; ---- streams on HGLOBALs (D164): CreateStreamOnHGlobal's IStream, and TYMED_ISTREAM

(defstruct (w-stream-store (:conc-name w-stream-store/) (:constructor make-w-stream-store (bytes size hglobal delete?))
                           (:copier nil))
  "What a stream on an HGLOBAL and its clones share (D164): its BYTES (an octet vector, kept in Lisp), the first SIZE
of them the stream's; the HGLOBAL it was made on (0: one is made when GetHGlobalFromStream asks), freed with the
last of them when DELETE?; how many of them are OPEN."
  (bytes nil) (size 0) (hglobal 0) (delete? nil :read-only t) (open 1))

(defstruct (w-stream (:conc-name w-stream/) (:constructor make-w-stream (store)) (:copier nil))
  "A DJOS IStream (D164): its STORE (W-STREAM-STORE) and its seek POSITION; D165: its NAME in its storage (NIL for
one on an HGLOBAL) and the MODE it was opened with; D166: the ROOT W-STORAGE it was opened under, if any."
  (store nil :read-only t) (position 0) (name nil) (mode 2) (root nil))

(defun w-stream-new (octets &optional (hglobal 0) delete? (store (make-w-stream-store octets (length octets) hglobal delete?)))
  "A new DJOS stream (a W-COM of kind :stream, one reference) of OCTETS, or on STORE (a clone's)."
  (w-com-new :stream (make-w-stream store)))

(defun w-stream-of (this)
  "The W-STREAM of the DJOS stream THIS, or NIL."
  (let ((com (w-com-of this))) (and com (eq (w-com/kind com) :stream) (w-com/state com))))

(defun w-stream-ensure (store size)
  "Make STORE's bytes hold at least SIZE."
  (let ((bytes (w-stream-store/bytes store)))
    (when (< (length bytes) size)
      (let ((more (zero-octets (max size (* 2 (length bytes)) 64))))
        (replace more bytes :end2 (w-stream-store/size store))
        (setf (w-stream-store/bytes store) more)))))

(defun w-store-octets (store)
  "The bytes of the W-STREAM-STORE STORE."
  (subseq (w-stream-store/bytes store) 0 (w-stream-store/size store)))

(defun w-store-replace (store octets)
  "Make OCTETS the bytes of the W-STREAM-STORE STORE."
  (setf (w-stream-store/bytes store) (copy-seq octets) (w-stream-store/size store) (length octets)))

(defun w-store-set-size (store size)
  "Make the W-STREAM-STORE STORE SIZE bytes long, zeros added."
  (w-stream-ensure store size)
  (when (> size (w-stream-store/size store)) (fill (w-stream-store/bytes store) 0 :start (w-stream-store/size store) :end size))
  (setf (w-stream-store/size store) size))

(defun w-store-hglobal (store)
  "An HGLOBAL with the bytes of the W-STREAM-STORE STORE now: the one it was made on while it holds them, else a new one
it keeps."
  (let ((size (w-stream-store/size store)) (hglobal (w-stream-store/hglobal store)))
    (when (or (zerop hglobal) (< (or (gethash hglobal (win32/blocks *w*)) 0) size))
      (setq hglobal (w-allocate (max size 1)))
      (setf (w-stream-store/hglobal store) hglobal))
    (w-write hglobal (w-stream-store/bytes store) 0 size)
    (setf (gethash hglobal (win32/global-sizes *w*)) size)
    hglobal))

(defun w-stream-octets (stream)
  "The bytes of the IStream STREAM, from its start: a DJOS stream's own, else read through its methods (Stat for
the size, Seek to the start, Read)."
  (let ((mine (w-stream-of stream)))
    (if mine
        (w-store-octets (w-stream/store mine))
        (let ((cells (w-allocate 96 t)))
          (unwind-protect
               (if (logbitp 31 (w-com-call stream 12 cells 1))                       ; Stat(STATFLAG_NONAME)
                   (zero-octets 0)
                   (let* ((size (w-u64 (+ cells 16))) (buffer (w-allocate (max size 1))))
                     (w-com-call stream 5 0 0 0)                                       ; Seek(0, STREAM_SEEK_SET)
                     (w-put-u32 cells 0)
                     (w-com-call stream 3 buffer size cells)                           ; Read
                     (prog1 (w-read buffer (min size (w-u32 cells))) (w-free buffer))))
            (w-free cells))))))

(define-win32 w-create-stream-on-hglobal ("ole32.dll" "CreateStreamOnHGlobal") (hglobal (delete :int) out)
  "An IStream at OUT of the HGLOBAL's bytes (NULL: none yet), its seek position at the start; with DELETE, the
HGLOBAL is freed with the stream's last release.  S_OK, E_INVALIDARG."
  (if (zerop out)
      +w-e-invalid-argument+
      (progn (w-put-u64 out (w-com/address (w-stream-new (if (zerop hglobal) (zero-octets 0) (w-global-octets hglobal))
                                                         hglobal (/= delete 0))))
             0)))

(define-win32 w-get-hglobal-from-stream ("ole32.dll" "GetHGlobalFromStream") (stream out)
  "The HGLOBAL of the stream CreateStreamOnHGlobal made, holding its bytes now, at OUT: the one it was made on while
it holds them, else a new one it keeps (DJOS keeps a stream's bytes in Lisp).  S_OK, E_INVALIDARG."
  (let ((mine (w-stream-of stream)))
    (if (or (null mine) (zerop out))
        +w-e-invalid-argument+
        (progn (w-put-u64 out (w-store-hglobal (w-stream/store mine))) 0))))

(define-win32 w-stream-read ("ole32.dll" "DjosStreamRead") (this buffer (count :uint) done)
  "ISequentialStream::Read: up to COUNT bytes from the position into BUFFER, how many at DONE: S_OK."
  (let* ((stream (w-stream-of this)) (store (w-stream/store stream))
         (start (min (w-stream/position stream) (w-stream-store/size store)))
         (n (min count (- (w-stream-store/size store) start))))
    (when (plusp n) (w-write buffer (subseq (w-stream-store/bytes store) start (+ start n))))
    (setf (w-stream/position stream) (+ start n))
    (unless (zerop done) (w-put-u32 done n))
    0))

(defun w-stream-put (stream octets)
  "Write OCTETS into the W-STREAM STREAM at its position, which moves past them; the size grows to hold them."
  (let* ((store (w-stream/store stream)) (start (w-stream/position stream)) (end (+ start (length octets))))
    (w-stream-ensure store end)
    (let ((bytes (w-stream-store/bytes store)))
      (fill bytes 0 :start (min (w-stream-store/size store) start) :end start)
      (replace bytes octets :start1 start))
    (setf (w-stream-store/size store) (max (w-stream-store/size store) end) (w-stream/position stream) end)))

(defun w-stream-read-only? (stream)
  "Whether the W-STREAM STREAM is a storage's element opened only to read (STGM_READ, D166)."
  (and (w-stream/name stream) (zerop (logand (w-stream/mode stream) 3))))

(define-win32 w-stream-write ("ole32.dll" "DjosStreamWrite") (this buffer (count :uint) done)
  "ISequentialStream::Write: COUNT bytes from BUFFER at the position, how many at DONE: S_OK; STG_E_ACCESSDENIED for
a storage's stream opened to read (D166)."
  (let ((stream (w-stream-of this)))
    (unless (zerop done) (w-put-u32 done 0))
    (if (w-stream-read-only? stream)
        +w-stg-e-access-denied+
        (progn (w-stream-put stream (w-read buffer count))
               (unless (zerop done) (w-put-u32 done count))
               0))))

(define-win32 w-stream-seek ("ole32.dll" "DjosStreamSeek") (this move (origin :uint) out)
  "IStream::Seek: the position MOVE (signed) from the start, the position or the end (ORIGIN 0, 1, 2), the new one
at OUT; STG_E_INVALIDFUNCTION before the start or for another origin."
  (let* ((stream (w-stream-of this)) (move (if (logbitp 63 move) (- move (ash 1 64)) move))
         (base (case origin (0 0) (1 (w-stream/position stream)) (2 (w-stream-store/size (w-stream/store stream))))))
    (if (or (null base) (minusp (+ base move)))
        +w-stg-e-invalid-function+
        (progn (setf (w-stream/position stream) (+ base move))
               (unless (zerop out) (w-put-u64 out (w-stream/position stream)))
               0))))

(define-win32 w-stream-set-size ("ole32.dll" "DjosStreamSetSize") (this size)
  "IStream::SetSize: the stream SIZE bytes long (zeros added): S_OK; STG_E_ACCESSDENIED for a storage's stream
opened to read (D166)."
  (let ((store (w-stream/store (w-stream-of this))))
    (when (w-stream-read-only? (w-stream-of this)) (return-from w-stream-set-size +w-stg-e-access-denied+))
    (w-store-set-size store size)
    0))

(define-win32 w-stream-copy-to ("ole32.dll" :callback "DjosStreamCopyTo") (this target count read written)
  "IStream::CopyTo: up to COUNT bytes from the position into the IStream TARGET (Write), how many read and written
at READ and WRITTEN: S_OK, or TARGET's failure."
  (let* ((stream (w-stream-of this)) (store (w-stream/store stream))
         (start (min (w-stream/position stream) (w-stream-store/size store)))
         (n (min count (- (w-stream-store/size store) start)))
         (octets (subseq (w-stream-store/bytes store) start (+ start n)))
         (other (w-stream-of target)))
    (setf (w-stream/position stream) (+ start n))
    (unless (zerop read) (w-put-u64 read n))
    (if other
        (progn (w-stream-put other octets) (unless (zerop written) (w-put-u64 written n)) 0)
        (let ((buffer (w-allocate (max n 1))) (cell (w-allocate 8 t)))
          (w-write buffer octets)
          (prog1 (w-com-call target 4 buffer n cell)
            (unless (zerop written) (w-put-u64 written (w-u32 cell)))
            (w-free buffer) (w-free cell))))))

(define-win32 w-stream-commit ("ole32.dll" "DjosStreamCommit") ()
  "IStream::Commit and Revert: S_OK, a stream on an HGLOBAL having nothing to do; ILockBytes::Flush too (D165)." 0)
(define-win32 w-stream-no-locks ("ole32.dll" "DjosStreamNoLocks") ()
  "IStream::LockRegion and UnlockRegion: STG_E_INVALIDFUNCTION, as a stream on an HGLOBAL answers." +w-stg-e-invalid-function+)

(define-win32 w-stream-stat ("ole32.dll" "DjosStreamStat") (this statstg (flag :uint))
  "IStream::Stat: a STATSTG at STATSTG: STGTY_STREAM, its size, the mode it was opened with (STGM_READWRITE for one
on an HGLOBAL), and its name in its storage unless FLAG is STATFLAG_NONAME (D165; a stream on an HGLOBAL has none):
S_OK."
  (let ((stream (w-stream-of this)))
    (w-put-statstg statstg (and (/= flag 1) (w-stream/name stream)) 2
                   (w-stream-store/size (w-stream/store stream)) (w-stream/mode stream))
    0))

(define-win32 w-stream-clone ("ole32.dll" "DjosStreamClone") (this out)
  "IStream::Clone: a new stream on the same bytes at the same position, at OUT: S_OK."
  (let* ((stream (w-stream-of this)) (store (w-stream/store stream))
         (com (w-stream-new nil 0 nil store)))
    (incf (w-stream-store/open store))
    (setf (w-stream/position (w-com/state com)) (w-stream/position stream))
    (w-put-u64 out (w-com/address com))
    0))
