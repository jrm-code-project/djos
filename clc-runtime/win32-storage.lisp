;;; -*- mode: lisp; -*-
;;;; Structured storage and media for Win32 programs (D165; split from win32-images.lisp): IStorage, IEnumSTATSTG and
;;;; ILockBytes in memory (W-STORAGE over W-STORAGE-NODEs), and media as values: what a STGMEDIUM holds, taken from
;;;; one program (W-MEDIUM-TAKE) and made again in another (W-FILL-MEDIUM), and ReleaseStgMedium.

(in-package "DJOS-SYSTEM")

;;; ---- structured storage in memory (D165): IStorage, IEnumSTATSTG and ILockBytes

(defstruct (w-storage-node (:conc-name w-storage-node/) (:constructor make-w-storage-node ()) (:copier nil))
  "A storage's contents, kept in Lisp (D165): its ELEMENTS, (name . W-STREAM-STORE or W-STORAGE-NODE) each; its
CLSID (16 bytes) and STATE-BITS; D166: its CTIME and MTIME, FILETIMEs (a stream has none)."
  (elements '()) (clsid (zero-octets 16)) (state-bits 0) (ctime 0) (mtime 0))

(defun w-storage-node-new ()
  "A new empty storage node made now: its creation and modification times the present (D166)."
  (let ((node (make-w-storage-node)) (now (w-filetime)))
    (setf (w-storage-node/ctime node) now (w-storage-node/mtime node) now)
    node))

(defstruct (w-storage (:conc-name w-storage/) (:constructor make-w-storage (node name mode root)) (:copier nil))
  "A DJOS IStorage (D165): the W-STORAGE-NODE it opens, its NAME (NIL for a root in memory) and the MODE it was
opened with; D166: the ROOT W-STORAGE it was opened under, and a root's BACKING ((:file . path) or (:lock-bytes .
ILockBytes)), the SNAPSHOT a transacted root last committed, and whether it is CLOSED?; a file root's bytes as
last WRITTEN or read, so that a write-back that changes nothing leaves the file and its date alone, and whether
changes were written since its last Commit or Release (UNFLUSHED?: Windows' direct mode writes them only then,
dating the file)."
  (node nil :read-only t) (name nil :read-only t) (mode 0 :read-only t) (root nil :read-only t)
  (backing nil) (snapshot nil) (closed? nil) (written nil) (unflushed? nil))

(defun w-storage-of (this)
  "The W-STORAGE of the DJOS storage THIS, or NIL."
  (let ((com (w-com-of this))) (and com (eq (w-com/kind com) :storage) (w-com/state com))))

(defun w-storage-new (node &optional name (mode #x12) root)
  "A new DJOS IStorage (a W-COM, one reference) opening NODE, under the root W-STORAGE ROOT (D166)."
  (w-com-new :storage (make-w-storage node name mode root)))

(defun w-storage-root (storage)
  "The root W-STORAGE what is opened in the W-STORAGE STORAGE is under: STORAGE's own root, else STORAGE when it
is backed by a file or an ILockBytes (D166), else NIL."
  (or (w-storage/root storage) (and (w-storage/backing storage) storage)))

(defun w-storage-element (node name)
  "NODE's element NAME (case ignored, as a compound file compares names): (name . contents), or NIL."
  (assoc name (w-storage-node/elements node) :test #'string-equal))

(defun w-storage-copy (node)
  "A copy of the storage NODE and everything in it, sharing nothing."
  (let ((copy (make-w-storage-node)))
    (setf (w-storage-node/clsid copy) (copy-seq (w-storage-node/clsid node))
          (w-storage-node/state-bits copy) (w-storage-node/state-bits node)
          (w-storage-node/ctime copy) (w-storage-node/ctime node)
          (w-storage-node/mtime copy) (w-storage-node/mtime node)
          (w-storage-node/elements copy)
          (mapcar (lambda (element)
                    (destructuring-bind (name . contents) element
                      (cons name (if (w-storage-node-p contents)
                                     (w-storage-copy contents)
                                     (let ((bytes (subseq (w-stream-store/bytes contents) 0 (w-stream-store/size contents))))
                                       (make-w-stream-store bytes (length bytes) 0 nil))))))
                  (w-storage-node/elements node)))
    copy))

(defun w-storage-order (elements)
  "ELEMENTS in a compound file's order, as EnumElements gives them: shorter names first, then by their upper case."
  (sort (copy-list elements)
        (lambda (left right)
          (let ((a (car left)) (b (car right)))
            (if (/= (length a) (length b)) (< (length a) (length b)) (string< (string-upcase a) (string-upcase b)))))))

(defun w-put-statstg (address name type size mode &optional (clsid nil) (state-bits 0) (mtime 0) (ctime 0))
  "Write a STATSTG at ADDRESS: NAME (a new CoTaskMemAlloc string, or none), TYPE (1 storage, 2 stream), SIZE, MODE,
CLSID (16 bytes), STATE-BITS, and D166's MTIME and CTIME (the access time is the modification time, as a compound
file keeps no other)."
  (w-write address (zero-octets 80))
  (when name
    (let ((octets (w-wide-octets name)))
      (let ((copy (w-allocate (length octets))))
        (w-write copy octets)
        (w-put-u64 address copy))))
  (w-put-u32 (+ address 8) type)
  (w-put-u64 (+ address 16) size)
  (w-put-u64 (+ address 24) mtime)
  (w-put-u64 (+ address 32) ctime)
  (w-put-u64 (+ address 40) mtime)
  (w-put-u32 (+ address 48) mode)
  (when clsid (w-write (+ address 56) clsid))
  (w-put-u32 (+ address 72) state-bits))

(defun w-storage-stat-of (name contents)
  "What EnumElements says of the element NAME, CONTENTS: (name type size clsid state-bits mtime ctime)."
  (if (w-storage-node-p contents)
      (list name 1 0 (w-storage-node/clsid contents) (w-storage-node/state-bits contents)
            (w-storage-node/mtime contents) (w-storage-node/ctime contents))
      (list name 2 (w-stream-store/size contents) nil 0 0 0)))

(defun w-storage-name-ok? (name)
  "Whether NAME can name a storage's element: 1 to 31 characters, none of ! : / \\."
  (and (< 0 (length name) 32) (notany (lambda (c) (find c "!:/\\")) name)))

(defun w-storage-read-only? (this)
  "Whether the DJOS storage THIS was opened only to read (STGM_READ), so that it refuses changes (D166)."
  (zerop (logand (w-storage/mode (w-storage-of this)) 3)))

(defun w-storage-make (this name mode out kind)
  "CreateStream or CreateStorage (KIND :stream or :storage) of the storage THIS: the element NAME made, or emptied
and remade with STGM_CREATE (MODE bit #x1000), and opened at OUT; STG_E_ACCESSDENIED in one opened to read."
  (let* ((storage (w-storage-of this)) (node (w-storage/node storage)))
    (cond ((zerop out) +w-stg-e-invalid-pointer+)
          ((w-storage-read-only? this) (w-put-u64 out 0) +w-stg-e-access-denied+)
          ((not (w-storage-name-ok? name)) (w-put-u64 out 0) +w-stg-e-invalid-name+)
          ((and (w-storage-element node name) (not (logtest mode +w-stgm-create+)))
           (w-put-u64 out 0) +w-stg-e-file-already-exists+)
          (t (let ((old (w-storage-element node name))
                   (contents (if (eq kind :stream) (make-w-stream-store (zero-octets 0) 0 0 nil) (w-storage-node-new))))
               (if old
                   (setf (car old) name (cdr old) contents)
                   (setf (w-storage-node/elements node) (append (w-storage-node/elements node) (list (cons name contents)))))
               (w-put-u64 out (w-com/address (w-storage-open-element name contents mode (w-storage-root storage))))
               0)))))

(defun w-storage-open-element (name contents mode root)
  "A new DJOS COM object opening the element NAME, CONTENTS (a stream or a storage), with MODE, under the root
W-STORAGE ROOT (or NIL)."
  (if (w-storage-node-p contents)
      (w-storage-new contents name mode root)
      (let ((com (w-stream-new nil 0 nil contents)))
        (incf (w-stream-store/open contents))
        (setf (w-stream/name (w-com/state com)) name (w-stream/mode (w-com/state com)) mode
              (w-stream/root (w-com/state com)) root)
        com)))

(define-win32 w-storage-create-stream ("ole32.dll" "DjosStorageCreateStream") (this (name :wide) (mode :uint) nil nil out)
  "IStorage::CreateStream: a new stream NAME (W-STORAGE-MAKE)."
  (w-storage-make this name mode out :stream))

(define-win32 w-storage-create-storage ("ole32.dll" "DjosStorageCreateStorage") (this (name :wide) (mode :uint) nil nil out)
  "IStorage::CreateStorage: a new storage NAME (W-STORAGE-MAKE)."
  (w-storage-make this name mode out :storage))

(defun w-storage-open (this name mode out kind)
  "OpenStream or OpenStorage (KIND :stream or :storage) of the storage THIS: its element NAME, opened at OUT with
MODE; STG_E_FILENOTFOUND when it has no such element of that kind."
  (let* ((storage (w-storage-of this)) (element (w-storage-element (w-storage/node storage) name)))
    (cond ((zerop out) +w-stg-e-invalid-pointer+)
          ((or (null element) (not (eq (w-storage-node-p (cdr element)) (eq kind :storage))))
           (w-put-u64 out 0) +w-stg-e-file-not-found+)
          (t (w-put-u64 out (w-com/address (w-storage-open-element (car element) (cdr element) mode (w-storage-root storage))))
             0))))

(define-win32 w-storage-open-stream ("ole32.dll" "DjosStorageOpenStream") (this (name :wide) nil (mode :uint) nil out)
  "IStorage::OpenStream: the stream NAME (W-STORAGE-OPEN)."
  (w-storage-open this name mode out :stream))

(define-win32 w-storage-open-storage ("ole32.dll" "DjosStorageOpenStorage") (this (name :wide) nil (mode :uint) nil nil out)
  "IStorage::OpenStorage: the storage NAME (W-STORAGE-OPEN)."
  (w-storage-open this name mode out :storage))

(defun w-storage-copy-wanted (node streams? storages? excluded)
  "NODE's elements a copy takes: streams unless not STREAMS?, storages unless not STORAGES?, none named in
EXCLUDED (names)."
  (remove-if (lambda (element)
               (or (if (w-storage-node-p (cdr element)) (not storages?) (not streams?))
                   (member (car element) excluded :test #'string-equal)))
             (w-storage-node/elements node)))

(defun w-storage-merge-into (into node streams?)
  "Copy NODE's elements, class and state bits into the storage node INTO, as CopyTo does (D166): a stream replaces
one of its name, a storage is merged into one of its name; streams only when STREAMS?, at every depth."
  (dolist (element (w-storage-copy-wanted node streams? t '()))
    (destructuring-bind (name . contents) element
      (let ((old (w-storage-element into name)))
        (cond ((and old (w-storage-node-p contents) (w-storage-node-p (cdr old)))
               (w-storage-merge-into (cdr old) contents streams?))
              (t (let ((copy (if (w-storage-node-p contents)
                                 (let ((fresh (w-storage-node-new))) (w-storage-merge-into fresh contents streams?) fresh)
                                 (let ((bytes (subseq (w-stream-store/bytes contents) 0 (w-stream-store/size contents))))
                                   (make-w-stream-store bytes (length bytes) 0 nil)))))
                   (if old
                       (setf (cdr old) copy)
                       (setf (w-storage-node/elements into) (append (w-storage-node/elements into) (list (cons name copy)))))))))))
  (setf (w-storage-node/clsid into) (copy-seq (w-storage-node/clsid node))
        (w-storage-node/state-bits into) (w-storage-node/state-bits node)))

(defun w-storage-write-into (node target &key (streams? t) (storages? t) excluded)
  "Copy the storage NODE's elements, class and state bits into the IStorage TARGET as CopyTo does (D166: a storage
merged into one of its name), streams only when STREAMS? (at every depth), storages only when STORAGES?, none of the
names EXCLUDED at the top: a DJOS storage directly, any other through its methods (OpenStorage else CreateStorage,
CreateStream and Write, SetClass, SetStateBits).  S_OK or the first failure."
  (let ((mine (w-storage-of target)) (wanted (w-storage-copy-wanted node streams? storages? excluded)))
    (if mine
        (let ((selected (make-w-storage-node)))
          (setf (w-storage-node/elements selected) wanted
                (w-storage-node/clsid selected) (w-storage-node/clsid node)
                (w-storage-node/state-bits selected) (w-storage-node/state-bits node))
          (w-storage-merge-into (w-storage/node mine) selected streams?)
          0)
        (let ((cells (w-allocate 64 t)))
          (unwind-protect
               (progn
                 (w-write cells (w-storage-node/clsid node))
                 (w-com-call target 15 cells)                                       ; SetClass
                 (w-com-call target 16 (w-storage-node/state-bits node) #xFFFFFFFF) ; SetStateBits
                 (dolist (element wanted 0)
                   (destructuring-bind (name . contents) element
                     (let* ((text (w-allocate (* 2 (1+ (length name)))))
                            (result (progn (w-put-wstring text name)
                                           (if (w-storage-node-p contents)
                                               (let ((opened (w-com-call target 6 text 0 #x12 0 0 cells))) ; OpenStorage
                                                 (if (logbitp 31 opened) (w-com-call target 5 text #x1012 0 0 cells) opened))
                                               (w-com-call target 3 text #x1012 0 0 cells)))))
                       (w-free text)
                       (when (logbitp 31 result) (return result))
                       (let ((opened (w-u64 cells)))
                         (setq result
                               (if (w-storage-node-p contents)
                                   (w-storage-write-into contents opened :streams? streams?)
                                   (let* ((size (w-stream-store/size contents)) (buffer (w-allocate (max size 1))))
                                     (w-write buffer (w-stream-store/bytes contents) 0 size)
                                     (prog1 (w-com-call opened 4 buffer size 0) (w-free buffer)))))
                         (w-com-call opened 2)
                         (when (logbitp 31 result) (return result)))))))
            (w-free cells))))))

(defun w-snb-names (snb)
  "The names of the SNB at SNB (a NULL-ended array of wide strings; 0 for none)."
  (if (zerop snb)
      '()
      (let collect ((at snb) (names '()))
        (let ((name (w-u64 at)))
          (if (zerop name) (nreverse names) (collect (+ at 8) (cons (w-wstring name) names)))))))

(define-win32 w-storage-copy-to ("ole32.dll" :callback "DjosStorageCopyTo") (this (count :uint) iids snb target)
  "IStorage::CopyTo: everything in this storage into the IStorage TARGET (W-STORAGE-WRITE-INTO) but what the COUNT
IIDs at IIDS exclude (IID_IStream: every stream; IID_IStorage: the storages; others mean nothing) and the names of
the SNB at SNB (at the top only) (D166)."
  (let ((excluded (let collect ((k 0) (iids-seen '()))
                    (if (= k count) iids-seen (collect (+ k 1) (cons (w-guid (+ iids (* 16 k))) iids-seen))))))
    (w-storage-write-into (w-storage/node (w-storage-of this)) target
                          :streams? (not (member "0000000C-0000-0000-C000-000000000046" excluded :test #'string=))
                          :storages? (not (member "0000000B-0000-0000-C000-000000000046" excluded :test #'string=))
                          :excluded (w-snb-names snb))))

(define-win32 w-storage-move-element-to ("ole32.dll" :callback "DjosStorageMoveElementTo")
    (this (name :wide) target (new-name :wide) (flags :uint))
  "IStorage::MoveElementTo: the element NAME copied into the IStorage TARGET as NEW-NAME, then, unless FLAGS is
STGMOVE_COPY (1), removed here (STG_E_ACCESSDENIED when this storage was opened to read)."
  (let* ((node (w-storage/node (w-storage-of this))) (element (w-storage-element node name)))
    (cond
      ((null element) +w-stg-e-file-not-found+)
      ((and (/= flags 1) (w-storage-read-only? this)) +w-stg-e-access-denied+)
      (t
        (let ((holder (make-w-storage-node)))
          (setf (w-storage-node/elements holder) (list (cons new-name (cdr element))))
          (let ((result (w-storage-write-into holder target)))
            (when (and (not (logbitp 31 result)) (/= flags 1))
              (setf (w-storage-node/elements node) (remove element (w-storage-node/elements node))))
            result))))))

(define-win32 w-storage-enum-elements ("ole32.dll" "DjosStorageEnumElements") (this nil nil nil out)
  "IStorage::EnumElements: an IEnumSTATSTG of the elements now, in a compound file's order (W-STORAGE-ORDER)."
  (let ((stats (mapcar (lambda (e) (w-storage-stat-of (car e) (cdr e)))
                       (w-storage-order (w-storage-node/elements (w-storage/node (w-storage-of this)))))))
    (w-put-u64 out (w-com/address (w-com-new :stat-enumerator (cons stats stats))))
    0))

(define-win32 w-storage-destroy-element ("ole32.dll" "DjosStorageDestroyElement") (this (name :wide))
  "IStorage::DestroyElement: the element NAME removed; STG_E_FILENOTFOUND, STG_E_ACCESSDENIED."
  (let* ((node (w-storage/node (w-storage-of this))) (element (w-storage-element node name)))
    (cond ((w-storage-read-only? this) +w-stg-e-access-denied+)
          (element (setf (w-storage-node/elements node) (remove element (w-storage-node/elements node))) 0)
          (t +w-stg-e-file-not-found+))))

(define-win32 w-storage-rename-element ("ole32.dll" "DjosStorageRenameElement") (this (old :wide) (new :wide))
  "IStorage::RenameElement: OLD named NEW; STG_E_FILENOTFOUND, STG_E_FILEALREADYEXISTS, STG_E_INVALIDNAME,
STG_E_ACCESSDENIED."
  (let ((node (w-storage/node (w-storage-of this))))
    (let ((element (w-storage-element node old)))
      (cond ((w-storage-read-only? this) +w-stg-e-access-denied+)
            ((null element) +w-stg-e-file-not-found+)
            ((not (w-storage-name-ok? new)) +w-stg-e-invalid-name+)
            ((w-storage-element node new) +w-stg-e-file-already-exists+)
            (t (setf (car element) new) 0)))))

(define-win32 w-storage-set-class ("ole32.dll" "DjosStorageSetClass") (this clsid)
  "IStorage::SetClass: the storage's CLSID: S_OK, STG_E_ACCESSDENIED."
  (if (w-storage-read-only? this)
      +w-stg-e-access-denied+
      (progn (setf (w-storage-node/clsid (w-storage/node (w-storage-of this))) (w-read clsid 16))
             0)))

(define-win32 w-storage-set-state-bits ("ole32.dll" "DjosStorageSetStateBits") (this (bits :uint) (mask :uint))
  "IStorage::SetStateBits: the bits of MASK set from BITS: S_OK, STG_E_ACCESSDENIED."
  (let ((node (w-storage/node (w-storage-of this))))
    (when (w-storage-read-only? this) (return-from w-storage-set-state-bits +w-stg-e-access-denied+))
    (setf (w-storage-node/state-bits node) (logior (logand (w-storage-node/state-bits node) (lognot mask)) (logand bits mask)))
    0))

(define-win32 w-storage-set-element-times ("ole32.dll" "DjosStorageSetElementTimes") (this (name :wide) ctime nil mtime)
  "IStorage::SetElementTimes (D166): the creation and modification times of the storage NAME in this one (NULL: this
storage's own) from the FILETIMEs at CTIME and MTIME, either NULL to leave it; the access time is not kept.  S_OK;
STG_E_FILENOTFOUND for a stream, which has no times, or no such element; STG_E_ACCESSDENIED in one opened to read."
  (let* ((storage (w-storage-of this))
         (node (if name
                   (let ((element (w-storage-element (w-storage/node storage) name)))
                     (and element (w-storage-node-p (cdr element)) (cdr element)))
                   (w-storage/node storage)))
         (backing (w-storage/backing storage)))
    (cond ((null node) +w-stg-e-file-not-found+)
          ((w-storage-read-only? this) +w-stg-e-access-denied+)
          ((and (null name) backing (eq (car backing) :file))
           ;; a file's root: the file's own write time, at once, as Windows does (the others DJOS's volumes lack)
           (unless (zerop mtime) (file-set-date (cdr backing) (w-filetime-date (w-u64 mtime))))
           0)
          (t (unless (zerop ctime) (setf (w-storage-node/ctime node) (w-u64 ctime)))
             (unless (zerop mtime) (setf (w-storage-node/mtime node) (w-u64 mtime)))
             0))))

(define-win32 w-storage-stat ("ole32.dll" "DjosStorageStat") (this statstg (flag :uint))
  "IStorage::Stat: a STATSTG at STATSTG: STGTY_STORAGE, the mode it was opened with, its class and state bits, and
its name unless FLAG is STATFLAG_NONAME (a root made in memory has none): S_OK.  D166: its times, a file's root
the file's own (one time on DJOS's volumes, as GetFileTime gives it)."
  (let* ((storage (w-storage-of this)) (node (w-storage/node storage)) (backing (w-storage/backing storage))
         (file-time (and backing (eq (car backing) :file) (w-date-filetime (path-date (cdr backing))))))
    (w-put-statstg statstg (and (/= flag 1) (w-storage/name storage)) 1 0 (logandc2 (w-storage/mode storage) #x1000)
                   (w-storage-node/clsid node) (w-storage-node/state-bits node)
                   (or file-time (w-storage-node/mtime node)) (or file-time (w-storage-node/ctime node)))
    0))

(define-win32 w-stat-enumerator-next ("ole32.dll" "DjosEnumStatNext") (this (count :uint) array fetched)
  "IEnumSTATSTG::Next: up to COUNT STATSTGs into ARRAY (names CoTaskMemAlloc'd), how many at FETCHED; S_OK when
all, else S_FALSE."
  (let ((state (w-com/state (w-com-of this))) (n 0))
    (do () ((or (>= n count) (null (cdr state))))
      (destructuring-bind (name type size clsid state-bits mtime ctime) (pop (cdr state))
        (w-put-statstg (+ array (* 80 n)) name type size 0 clsid state-bits mtime ctime))
      (incf n))
    (unless (zerop fetched) (w-put-u32 fetched n))
    (if (= n count) 0 1)))

(define-win32 w-stat-enumerator-skip ("ole32.dll" "DjosEnumStatSkip") (this (count :uint))
  "IEnumSTATSTG::Skip: S_OK, or S_FALSE when fewer than COUNT were left."
  (let ((state (w-com/state (w-com-of this))))
    (dotimes (k count 0) (unless (cdr state) (return 1)) (pop (cdr state)))))

(define-win32 w-stat-enumerator-reset ("ole32.dll" "DjosEnumStatReset") (this)
  "IEnumSTATSTG::Reset: S_OK."
  (let ((state (w-com/state (w-com-of this)))) (setf (cdr state) (car state)) 0))

(define-win32 w-stat-enumerator-clone ("ole32.dll" "DjosEnumStatClone") (this out)
  "IEnumSTATSTG::Clone: S_OK."
  (let ((state (w-com/state (w-com-of this))))
    (w-put-u64 out (w-com/address (w-com-new :stat-enumerator (cons (car state) (cdr state)))))
    0))

(define-win32 w-write-class-stg ("ole32.dll" :callback "WriteClassStg") (storage clsid)
  "The IStorage STORAGE's class set to CLSID (its SetClass)."
  (w-com-call storage 15 clsid))

(define-win32 w-read-class-stg ("ole32.dll" :callback "ReadClassStg") (storage out)
  "The IStorage STORAGE's class at OUT (its Stat)."
  (let ((cells (w-allocate 80 t)))
    (prog1 (let ((result (w-com-call storage 17 cells 1)))
             (unless (logbitp 31 result) (w-write out (w-read (+ cells 56) 16)))
             result)
      (w-free cells))))

(define-win32 w-create-ilockbytes-on-hglobal ("ole32.dll" "CreateILockBytesOnHGlobal") (hglobal (delete :int) out)
  "An ILockBytes at OUT of the HGLOBAL's bytes (NULL: none yet), its size the HGLOBAL's (D166), freed with it when
DELETE.  S_OK."
  (if (zerop out)
      +w-e-invalid-argument+
      (let ((octets (if (zerop hglobal) (zero-octets 0) (w-global-octets hglobal))))
        (w-put-u64 out (w-com/address (w-com-new :lock-bytes (make-w-stream-store octets (length octets) hglobal (/= delete 0)))))
        0)))

(defun w-lock-bytes-of (this)
  "The W-STREAM-STORE of the DJOS ILockBytes THIS."
  (w-com/state (w-com-of this)))

(define-win32 w-lock-bytes-read-at ("ole32.dll" "DjosLockBytesReadAt") (this offset buffer (count :uint) done)
  "ILockBytes::ReadAt: up to COUNT bytes from OFFSET into BUFFER, how many at DONE: S_OK."
  (let* ((store (w-lock-bytes-of this)) (start (min offset (w-stream-store/size store)))
         (n (min count (- (w-stream-store/size store) start))))
    (when (plusp n) (w-write buffer (w-stream-store/bytes store) start (+ start n)))
    (unless (zerop done) (w-put-u32 done n))
    0))

(define-win32 w-lock-bytes-write-at ("ole32.dll" "DjosLockBytesWriteAt") (this offset buffer (count :uint) done)
  "ILockBytes::WriteAt: COUNT bytes from BUFFER at OFFSET, how many at DONE: S_OK."
  (let ((stream (make-w-stream (w-lock-bytes-of this))))
    (setf (w-stream/position stream) offset)
    (w-stream-put stream (w-read buffer count))
    (unless (zerop done) (w-put-u32 done count))
    0))

(define-win32 w-lock-bytes-set-size ("ole32.dll" "DjosLockBytesSetSize") (this size)
  "ILockBytes::SetSize: S_OK."
  (let ((store (w-lock-bytes-of this)))
    (w-stream-ensure store size)
    (when (> size (w-stream-store/size store)) (fill (w-stream-store/bytes store) 0 :start (w-stream-store/size store) :end size))
    (setf (w-stream-store/size store) size)
    0))

(define-win32 w-lock-bytes-stat ("ole32.dll" "DjosLockBytesStat") (this statstg nil)
  "ILockBytes::Stat: STGTY_LOCKBYTES (3) and its size: S_OK."
  (w-put-statstg statstg nil 3 (w-stream-store/size (w-lock-bytes-of this)) 2)
  0)

(define-win32 w-get-hglobal-from-ilockbytes ("ole32.dll" "GetHGlobalFromILockBytes") (bytes out)
  "The HGLOBAL of the ILockBytes CreateILockBytesOnHGlobal made, holding its bytes now, at OUT (as
GetHGlobalFromStream).  S_OK, E_INVALIDARG."
  (let ((com (w-com-of bytes)))
    (if (or (null com) (not (eq (w-com/kind com) :lock-bytes)) (zerop out))
        +w-e-invalid-argument+
        (let* ((store (w-com/state com)) (size (w-stream-store/size store)) (hglobal (w-stream-store/hglobal store)))
          (when (or (zerop hglobal) (< (or (gethash hglobal (win32/blocks *w*)) 0) size))
            (setq hglobal (w-allocate (max size 1)))
            (setf (w-stream-store/hglobal store) hglobal))
          (w-write hglobal (w-stream-store/bytes store) 0 size)
          (setf (gethash hglobal (win32/global-sizes *w*)) size)
          (w-put-u64 out hglobal)
          0))))

;;; ---- media as values (D165): what a STGMEDIUM holds, independent of the program, to move it between programs

(defstruct (w-file-medium (:conc-name w-file-medium/) (:constructor make-w-file-medium (name keeper)) (:copier nil))
  "A TYMED_FILE medium's file, by its Windows NAME (D165).  KEEPER, (gui . IUnknown), is the source program's
pUnkForRelease, still held, whose Release frees the file there; without one the file is the receiver's to delete."
  (name nil :read-only t)
  (keeper nil :read-only t))

(defun w-keeper-let-go (keeper)
  "Release KEEPER's object, (gui . IUnknown), in its own program, and wait for it (D165: that program deletes its
file then, so the file is gone when ReleaseStgMedium returns, as with Windows' marshalled Release)."
  (destructuring-bind (gui . unknown) keeper
    (if (w-own-gui? gui)                  ; perhaps of a thread that no longer looks for messages
        (w-com-call unknown 2)
        (w-ask gui (lambda () (w-com-call unknown 2))))))

(defun w-storage-snapshot (storage)
  "The contents of the IStorage STORAGE of the current program as a new W-STORAGE-NODE: a DJOS storage's copied, any
other's read through its methods (Stat, EnumElements, OpenStream, OpenStorage)."
  (let ((mine (w-storage-of storage)))
    (if mine
        (w-storage-copy (w-storage/node mine))
        (let ((node (make-w-storage-node)) (cells (w-allocate 128 t)))
          (unwind-protect
               (progn
                 (unless (logbitp 31 (w-com-call storage 17 cells 1))               ; Stat
                   (setf (w-storage-node/clsid node) (w-read (+ cells 56) 16)
                         (w-storage-node/state-bits node) (w-u32 (+ cells 72))
                         (w-storage-node/mtime node) (w-u64 (+ cells 24))
                         (w-storage-node/ctime node) (w-u64 (+ cells 32))))
                 (unless (logbitp 31 (w-com-call storage 11 0 0 0 (+ cells 96))) ; EnumElements
                   (let ((enumerator (w-u64 (+ cells 96))))
                     (let next ()
                       (w-put-u32 (+ cells 104) 0)
                       (when (and (= (w-com-call enumerator 3 1 cells (+ cells 104)) 0) (= (w-u32 (+ cells 104)) 1))
                         (let* ((name-address (w-u64 cells)) (name (w-wstring name-address)) (type (w-u32 (+ cells 8))))
                           (w-free name-address)
                           (when (member type '(1 2))
                            (let ((text (w-allocate (* 2 (1+ (length name))))))
                             (w-put-wstring text name)
                             (w-put-u64 (+ cells 112) 0)
                             (if (= type 1)
                                 (w-com-call storage 6 text 0 #x10 0 0 (+ cells 112))      ; OpenStorage
                                 (w-com-call storage 4 text 0 #x10 0 (+ cells 112)))       ; OpenStream
                             (w-free text)
                             (let ((opened (w-u64 (+ cells 112))))
                               (when (/= opened 0)
                                 (let ((contents (if (= type 1)
                                                     (w-storage-snapshot opened)
                                                     (let ((bytes (w-stream-octets opened)))
                                                       (make-w-stream-store bytes (length bytes) 0 nil)))))
                                   (setf (w-storage-node/elements node) (append (w-storage-node/elements node) (list (cons name contents)))))
                                 (w-com-call opened 2))))))
                         (next)))
                     (w-com-call enumerator 2))))
            (w-free cells))
          node))))

(defun w-medium-take (medium)
  "Take what the STGMEDIUM at MEDIUM of the current program holds, as a value of no program's: (values tymed value),
VALUE the bytes (TYMED_HGLOBAL, TYMED_ISTREAM), a copy of the W-BITMAP (TYMED_GDI), a W-FILE-MEDIUM (TYMED_FILE: the
file not deleted, its name freed, and its pUnkForRelease kept with it, else the receiver now owning the file) or a
W-STORAGE-NODE (TYMED_ISTORAGE); the medium released.  NIL for an empty medium or another TYMED."
  (let* ((tymed (w-u32 medium)) (handle (w-u64 (+ medium 8))) (owner (w-u64 (+ medium 16)))
         (value (and (/= handle 0)
                     (case tymed
                       (1 (w-global-octets handle))
                       (4 (w-stream-octets handle))
                       (16 (let ((bitmap (w-object handle)))
                             (and (w-bitmap? bitmap)
                                  (make-w-bitmap (w-bitmap/width bitmap) (w-bitmap/height bitmap)
                                                 (copy-seq (w-bitmap/pixels bitmap)) (w-bitmap/bits bitmap)))))
                       (2 (make-w-file-medium (w-wstring handle) (and (/= owner 0) (cons (current-w-gui) owner))))
                       (8 (w-storage-snapshot handle))))))
    (if (= tymed 2)
        (cond ((/= handle 0) (w-free handle))
              ((/= owner 0) (w-com-call owner 2)))
        (w-release-medium medium))
    (values (and value tymed) value)))
