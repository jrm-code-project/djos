;;; -*- mode: lisp; -*-
;;; Memory-mapped files (DECISIONS.md D72, D73): a file's bytes in a memory region (regions.lisp,
;;; D70), read and written as memory: read-only for :INPUT, read-write for :IO and :PRIVATE.  A
;;; shared (:IO) mapping writes its changed pages back to the file at SYNC-MAPPED-FILE and
;;; UNMAP-FILE; a private one never does.
;;;
;;; Demand paged (D73): the region is populated on demand, each page filled when first touched from
;;; the file's bytes, which are read (whole, as volumes read files) when the file is mapped.  A
;;; shared mapping's pages are mapped read-only; the first write to one faults, and the fault
;;; handler marks the page dirty and makes it writable.  A sync writes back the dirty pages only
;;; (the file is stored whole through its volume's handler, pathnames.lisp *MOUNTS*), then makes
;;; them read-only again.  A mapping is not coherent with streams: OPEN reads the file as last synced.

(in-package "DJOS-SYSTEM")

(defstruct (mapped-file (:conc-name mapped-file/)
                        (:predicate mapped-file?) (:constructor make-mapped-file) (:copier nil))
  "A byte range of a file backed by a demand-paged region. Pages fill from the file snapshot;
only :IO mappings track dirty pages for write-back. REGION is NIL after unmapping."
  region                                ; the memory region holding the bytes
  (pathname nil :read-only t)                              ; as mapped
  (key nil :read-only t)                                   ; the file's namestring (pathnames.lisp FILE-KEY)
  (mount nil :read-only t)                                 ; the mount it lies on, or NIL for the volume in memory
  (offset nil :read-only t)                                ; the file's byte the mapping starts at
  (length nil :read-only t)                                ; bytes mapped
  (direction nil :read-only t)                             ; :INPUT, :IO or :PRIVATE
  data                                  ; the file's bytes as mapped or last synced: pages fill from them
  (dirty nil :read-only t)                                 ; :IO: a vector, T for each page written since the last sync
  (mutex (make-mutex :name "mapped file") :read-only t))

(defmethod print-object ((m mapped-file) stream)
  "Print the file key, mapping direction and byte range (end exclusive), noting an unmapped region."
  (print-unreadable-object (m stream :type t :identity nil)
    (format stream "~A ~(~A~), bytes ~D to ~D~:[, unmapped~;~]" (mapped-file/key m) (mapped-file/direction m)
            (mapped-file/offset m) (+ (mapped-file/offset m) (mapped-file/length m)) (mapped-file/region m))))

(defvar *mapped-files* '() "The live mappings.")
(defvar *mapped-files-mutex* (make-mutex :name "mapped files")
  "Mutex serializing additions to and removals from the list of live file mappings.")

(defun file-octets (key mount)
  "The bytes of the file KEY on MOUNT (or the volume in memory), an octet vector, or NIL when there
is no such file."
  (let ((entry (if mount (mount-call mount :entry key) (gethash key *files*))))
    (and entry (contents-octets (car entry)))))

(defun map-file (filespec &key (direction :input) (offset 0) length (if-does-not-exist :error))
  "Maps LENGTH bytes of the file FILESPEC from byte OFFSET (by default all of it from OFFSET) into a
new memory region and returns a MAPPED-FILE.  DIRECTION :INPUT maps them read-only; :IO maps them
read-write and writes dirty pages back at SYNC-MAPPED-FILE and by default at UNMAP-FILE.
Only :IO may map beyond the file's end; writing back such pages extends the file with zeros in
any gap.  :PRIVATE maps bytes read-write and never writes them back.  IF-DOES-NOT-EXIST is
:ERROR, NIL (return NIL) or, for :IO, :CREATE (create an empty file; supply a positive LENGTH).
A mapping of no bytes is an error, as with mmap."
  (unless (member direction '(:input :io :private))
    (error "~S is not a direction: :INPUT, :IO or :PRIVATE" direction))
  (unless (and (integerp offset) (>= offset 0)) (error "~S is not a file offset" offset))
  (let* ((pathname (merge-pathnames filespec))
         (key (file-key pathname))
         (mount (mount-of key))
         (octets (file-octets key mount)))
    (when (null octets)
      (case if-does-not-exist
        ((:error) (error 'file-error :pathname pathname))
        ((nil) (return-from map-file nil))
        ((:create) (unless (eq direction :io)
                     (error "Only an :IO mapping creates its file"))
         (store-file key (make-array 0 :element-type '(unsigned-byte 8)))
         (setq octets (make-array 0 :element-type '(unsigned-byte 8))))
        (t (error "~S is not a value for :IF-DOES-NOT-EXIST" if-does-not-exist))))
    (let ((length (or length (- (length octets) offset))))
      (unless (and (integerp length) (plusp length))
        (error "Cannot map ~S bytes of ~A from byte ~D (it has ~D)" length key offset (length octets)))
      (when (and (not (eq direction :io)) (> (+ offset length) (length octets)))
        (error "Bytes ~D to ~D are not in ~A, which has ~D" offset (+ offset length) key (length octets)))
      (let* ((m (make-mapped-file :pathname pathname :key key :mount mount :offset offset :length length
                                   :direction direction :data octets
                                   :dirty (and (eq direction :io)
                                               (make-array (ceiling length 4096) :initial-element nil))))
             (region (make-memory-region
                      length :protection (if (eq direction :private) :read-write :read)
                             :fill (lambda (region page-offset address)
                                     (declare (ignore region))
                                     (mapped-fill m page-offset address))
                             :fault-handler (and (eq direction :io)
                                                 (lambda (region byte access)
                                                   (declare (ignore region))
                                                   (mapped-write-fault m byte access))))))
        (setf (mapped-file/region m) region)
        (call-with-mutex *mapped-files-mutex* (lambda () (push m *mapped-files*)))
        m))))

(defun mapped-fill (m page-offset address)
  "Fills the page of M at PAGE-OFFSET, through ADDRESS, from the file's bytes (zeros past its end)."
  (let* ((data (mapped-file/data m))
         (from (+ (mapped-file/offset m) page-offset))
         (to (min (+ from 4096) (length data))))
    (do ((i from (1+ i))
         (a address (1+ a)))
        ((>= i to))
      (%mem-set8 a (aref data i)))))

(defun mapped-write-fault (m byte access)
  "The fault handler of a shared mapping: a write to a read-only page makes it dirty and writable."
  (when (eq access :write)
    (let ((page (floor byte 4096)))
      (call-with-mutex (mapped-file/mutex m)
        (lambda ()
          (setf (svref (mapped-file/dirty m) page) t)
          (protect-memory-region (mapped-file/region m) :read-write
                                 :start (* page 4096) :end (min (* (1+ page) 4096) (mapped-file/length m)))))
      t)))

(defun check-mapped (m)
  "Return M's region, signaling an error if M is not a mapped file or has been unmapped."
  (unless (mapped-file? m) (error 'type-error :datum m :expected-type 'mapped-file))
  (unless (mapped-file/region m) (error "~S has been unmapped" m))
  (mapped-file/region m))

(defun dirty-page-range (dirty start end)
  "Return dirty page indices in ascending order and the byte limit of the last dirty page."
  (let ((limit (ceiling end 4096)))
    (let next ((page (floor start 4096)) (pages nil) (top 0))
      (cond ((>= page limit) (values (nreverse pages) top))
            ((svref dirty page) (next (1+ page) (cons page pages) (* 4096 (1+ page))))
            (t (next (1+ page) pages top))))))

(defun sync-mapped (m start end)
  "Writes the dirty pages of the shared mapping M that meet its bytes START below END back to its
file, making them read-only again (a write meanwhile dirties a page anew); returns true when it
wrote.  Under M's mutex."
  (multiple-value-bind (pages page-limit) (dirty-page-range (mapped-file/dirty m) start end)
    (when pages
      (let ((mount (mapped-file/mount m)) (key (mapped-file/key m)) (length (mapped-file/length m)))
        (when (and mount (not (member mount *mounts*)))
          (error "~A is no longer mounted: ~S cannot be written back" (car mount) m))
        (let* ((octets (or (file-octets key mount)
                           (error "~A is gone: ~S cannot be written back" key m)))
               (top (+ (mapped-file/offset m) (min length page-limit)))
               (new (make-array (max top (length octets)) :element-type '(unsigned-byte 8) :initial-element 0)))
          (replace new octets)
          (dolist (page pages)
            (let ((from (* page 4096)) (to (min length (* (1+ page) 4096))))
              ;; read-only first: a write from now on faults and dirties the page again
              (setf (svref (mapped-file/dirty m) page) nil)
              (protect-memory-region (mapped-file/region m) :read :start from :end to)
              (replace new (memory-region-octets (mapped-file/region m) :start from :end to)
                       :start1 (+ (mapped-file/offset m) from))))
          (store-file key new)
          (setf (mapped-file/data m) new)
          t)))))

(defun sync-mapped-file (m &key (start 0) (end (mapped-file/length m)))
  "Writes the pages of the :IO mapping M written since the last sync that meet its bytes START below
END back to its file (none for :INPUT and :PRIVATE mappings).  Returns true when it wrote."
  (check-mapped m)
  (unless (and (integerp start) (integerp end) (<= 0 start end (mapped-file/length m)))
    (error "Bytes ~S to ~S are not in ~S" start end m))
  (and (eq (mapped-file/direction m) :io)
       (< start end)
       (call-with-mutex (mapped-file/mutex m) (lambda () (sync-mapped m start end)))))

(defun unmap-file (m &key (sync t))
  "Writes an :IO mapping back to its file (unless SYNC is false), then destroys its region: any later
access to its memory is a MEMORY-FAULT-ERROR.  Returns T, or NIL when M was unmapped already."
  (unless (mapped-file? m) (error 'type-error :datum m :expected-type 'mapped-file))
  (call-with-mutex (mapped-file/mutex m)
    (lambda ()
      (let ((region (mapped-file/region m)))
        (when region
          (unwind-protect
               (when (and sync (eq (mapped-file/direction m) :io))
                 (sync-mapped m 0 (mapped-file/length m)))
            ;; gone even when writing back failed: the error says what was lost
            (setf (mapped-file/region m) nil)
            (destroy-memory-region region)
            (call-with-mutex *mapped-files-mutex*
              (lambda () (setq *mapped-files* (remove m *mapped-files*)))))
          t)))))

(defmacro with-mapped-file ((var filespec &rest options) &body body)
  "Binds VAR to (MAP-FILE FILESPEC . OPTIONS) around BODY, and unmaps it afterwards (writing an :IO
mapping back), however BODY is left."
  `(let ((,var (map-file ,filespec ,@options)))
     (unwind-protect (progn ,@body)
       (when ,var (unmap-file ,var)))))

(defun mapped-files () "Return a shallow copy of the list of live file mappings." (copy-list *mapped-files*))

(defun mapped-file-dirty-pages (m)
  "Return the byte offsets in M of dirty :IO pages in ascending order, or NIL for mappings
that do not track writes."
  (check-mapped m)
  (let ((dirty (mapped-file/dirty m)))
    (and dirty (let ((offsets '()))
                 (dotimes (page (length dirty) (nreverse offsets))
                   (when (svref dirty page) (push (* page 4096) offsets)))))))

(defun mapped-file-address (m)
  "The address of M's first byte, for raw memory access (%MEM-REF8 and the like): valid until M is
unmapped."
  (memory-region/address (check-mapped m)))

;;; ---- access, through the region: bounds checked, protection by the page tables

(defun mapped-file-ref8 (m offset)
  "Read an unsigned 8-bit value at byte OFFSET in the live mapping M."
  (memory-region-ref8 (check-mapped m) offset))
(defun mapped-file-ref16 (m offset)
  "Read an unsigned 16-bit value at byte OFFSET in the live mapping M."
  (memory-region-ref16 (check-mapped m) offset))
(defun mapped-file-ref32 (m offset)
  "Read an unsigned 32-bit value at byte OFFSET in the live mapping M."
  (memory-region-ref32 (check-mapped m) offset))
(defun (setf mapped-file-ref8) (value m offset)
  "Store VALUE as 8 bits at byte OFFSET in mapping M; writing an input-only mapping faults."
  (setf (memory-region-ref8 (check-mapped m) offset) value))
(defun (setf mapped-file-ref16) (value m offset)
  "Store VALUE as 16 bits at byte OFFSET in mapping M; writing an input-only mapping faults."
  (setf (memory-region-ref16 (check-mapped m) offset) value))
(defun (setf mapped-file-ref32) (value m offset)
  "Store VALUE as 32 bits at byte OFFSET in mapping M; writing an input-only mapping faults."
  (setf (memory-region-ref32 (check-mapped m) offset) value))

(defun mapped-file-octets (m &key (start 0) (end (mapped-file/length m)))
  "A new octet vector of M's bytes START below END."
  (memory-region-octets (check-mapped m) :start start :end end))

(defun replace-mapped-file (m octets &key (start 0))
  "Copies OCTETS (a vector of bytes) into M from byte START (a fault if M is :INPUT); returns M."
  (replace-memory-region (check-mapped m) octets :start start)
  m)

(import '(mapped-file mapped-file? map-file unmap-file sync-mapped-file with-mapped-file mapped-files
          mapped-file/pathname mapped-file/offset mapped-file/length mapped-file/direction mapped-file/region
          mapped-file-address mapped-file-dirty-pages mapped-file-ref8 mapped-file-ref16 mapped-file-ref32 mapped-file-octets
          replace-mapped-file)
        "COMMON-LISP-USER")
