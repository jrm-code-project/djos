;;; -*- mode: lisp; -*-
;;; Memory-mapped files (DECISIONS.md D72): a file's bytes in a memory region (regions.lisp, D70),
;;; read and written as memory, with the region's protection: read-only for :INPUT, read-write for
;;; :IO and :PRIVATE.  A shared (:IO) mapping writes its bytes back to the file at
;;; SYNC-MAPPED-FILE and UNMAP-FILE; a private one never does.
;;;
;;; The pages are filled when the file is mapped, not on first touch: a fault in the region window is
;;; not resumed (D70), so there is no demand paging.  Files are read and written whole through the
;;; volume's handler (pathnames.lisp %*MOUNTS*, or the volume in memory), so a mapping must fit in
;;; memory, and a sync rewrites the file (skipped when the mapped bytes did not change).  A mapping
;;; is not coherent with streams: what OPEN reads is the file as last synced.

(in-package "DJOS-SYSTEM")

(defstruct (mapped-file (:constructor %make-mapped-file) (:copier nil))
  region                                ; the memory region holding the bytes
  pathname                              ; as mapped
  key                                   ; the file's namestring (pathnames.lisp %FILE-KEY)
  mount                                 ; the mount it lies on, or NIL for the volume in memory
  offset                                ; the file's byte the mapping starts at
  length                                ; bytes mapped
  direction                             ; :INPUT, :IO or :PRIVATE
  (mutex (make-mutex :name "mapped file")))

(defmethod print-object ((m mapped-file) stream)
  (print-unreadable-object (m stream :type t :identity nil)
    (format stream "~A ~(~A~), bytes ~D to ~D~:[, unmapped~;~]" (mapped-file-key m) (mapped-file-direction m)
            (mapped-file-offset m) (+ (mapped-file-offset m) (mapped-file-length m)) (mapped-file-region m))))

(defvar %*mapped-files* '() "The live mappings.")
(defvar %*mapped-files-mutex* (make-mutex :name "mapped files"))

(defun %file-octets (key mount)
  "The bytes of the file KEY on MOUNT (or the volume in memory), an octet vector, or NIL when there
is no such file."
  (let ((entry (if mount (%mount-call mount :entry key) (gethash key %*files*))))
    (and entry (%contents-octets (car entry)))))

(defun map-file (filespec &key (direction :input) (offset 0) length (if-does-not-exist :error))
  "Maps LENGTH bytes of the file FILESPEC from byte OFFSET (by default all of it from OFFSET) into a
new memory region and returns a MAPPED-FILE.  DIRECTION :INPUT maps them read-only; :IO maps them
read-write and writes them back to the file at SYNC-MAPPED-FILE and UNMAP-FILE, making the file
longer (zeros between) when the mapping reaches past its end; :PRIVATE maps them read-write and never
writes them back.  IF-DOES-NOT-EXIST is :ERROR, NIL (return NIL) or, for :IO, :CREATE (an empty
file, which LENGTH then must give).  A mapping of no bytes is an error, as with mmap."
  (unless (member direction '(:input :io :private))
    (error "~S is not a direction: :INPUT, :IO or :PRIVATE" direction))
  (unless (and (integerp offset) (>= offset 0)) (error "~S is not a file offset" offset))
  (let* ((pathname (merge-pathnames filespec))
         (key (%file-key pathname))
         (mount (%mount-of key))
         (octets (%file-octets key mount)))
    (when (null octets)
      (case if-does-not-exist
        ((:error) (error 'file-error :pathname pathname))
        ((nil) (return-from map-file nil))
        ((:create) (unless (eq direction :io)
                     (error "Only an :IO mapping creates its file"))
         (%store-file key (make-array 0 :element-type '(unsigned-byte 8)))
         (setq octets (make-array 0 :element-type '(unsigned-byte 8))))
        (t (error "~S is not a value for :IF-DOES-NOT-EXIST" if-does-not-exist))))
    (let ((length (or length (- (length octets) offset))))
      (unless (and (integerp length) (plusp length))
        (error "Cannot map ~S bytes of ~A from byte ~D (it has ~D)" length key offset (length octets)))
      (when (and (not (eq direction :io)) (> (+ offset length) (length octets)))
        (error "Bytes ~D to ~D are not in ~A, which has ~D" offset (+ offset length) key (length octets)))
      (let ((region (make-memory-region length :protection :read-write)))
        (replace-memory-region region (subseq octets (min offset (length octets))
                                              (min (+ offset length) (length octets))))
        (when (eq direction :input) (protect-memory-region region :read))
        (let ((m (%make-mapped-file :region region :pathname pathname :key key :mount mount
                                    :offset offset :length length :direction direction)))
          (call-with-mutex %*mapped-files-mutex* (lambda () (push m %*mapped-files*)))
          m)))))

(defun %check-mapped (m)
  (unless (mapped-file-p m) (error 'type-error :datum m :expected-type 'mapped-file))
  (unless (mapped-file-region m) (error "~S has been unmapped" m))
  (mapped-file-region m))

(defun %sync-mapped (m start end)
  "Writes bytes START below END of the shared mapping M back to its file, unless they are what the
file holds; returns true when it wrote."
  (let ((mount (mapped-file-mount m)) (key (mapped-file-key m)))
    (when (and mount (not (member mount %*mounts*)))
      (error "~A is no longer mounted: ~S cannot be written back" (car mount) m))
    (let* ((octets (or (%file-octets key mount)
                       (error "~A is gone: ~S cannot be written back" key m)))
           (from (+ (mapped-file-offset m) start))
           (to (+ (mapped-file-offset m) end))
           (bytes (memory-region-octets (mapped-file-region m) :start start :end end)))
      (unless (and (<= to (length octets)) (not (mismatch bytes octets :start2 from :end2 to)))
        (let ((new (make-array (max to (length octets)) :element-type '(unsigned-byte 8) :initial-element 0)))
          (replace new octets)
          (replace new bytes :start1 from)
          (%store-file key new)
          t)))))

(defun sync-mapped-file (m &key (start 0) (end (mapped-file-length m)))
  "Writes the bytes START below END of the :IO mapping M back to its file (none for :INPUT and
:PRIVATE mappings).  Returns true when the file was changed: not when it held those bytes already."
  (%check-mapped m)
  (unless (and (integerp start) (integerp end) (<= 0 start end (mapped-file-length m)))
    (error "Bytes ~S to ~S are not in ~S" start end m))
  (and (eq (mapped-file-direction m) :io)
       (< start end)
       (call-with-mutex (mapped-file-mutex m) (lambda () (%sync-mapped m start end)))))

(defun unmap-file (m &key (sync t))
  "Writes an :IO mapping back to its file (unless SYNC is false), then destroys its region: any later
access to its memory is a MEMORY-FAULT-ERROR.  Returns T, or NIL when M was unmapped already."
  (unless (mapped-file-p m) (error 'type-error :datum m :expected-type 'mapped-file))
  (call-with-mutex (mapped-file-mutex m)
    (lambda ()
      (let ((region (mapped-file-region m)))
        (when region
          (unwind-protect
               (when (and sync (eq (mapped-file-direction m) :io))
                 (%sync-mapped m 0 (mapped-file-length m)))
            ;; gone even when writing back failed: the error says what was lost
            (setf (mapped-file-region m) nil)
            (destroy-memory-region region)
            (call-with-mutex %*mapped-files-mutex*
              (lambda () (setq %*mapped-files* (remove m %*mapped-files*)))))
          t)))))

(defmacro with-mapped-file ((var filespec &rest options) &body body)
  "Binds VAR to (MAP-FILE FILESPEC . OPTIONS) around BODY, and unmaps it afterwards (writing an :IO
mapping back), however BODY is left."
  `(let ((,var (map-file ,filespec ,@options)))
     (unwind-protect (progn ,@body)
       (when ,var (unmap-file ,var)))))

(defun mapped-files () "The live mappings." (copy-list %*mapped-files*))

(defun mapped-file-address (m)
  "The address of M's first byte, for raw memory access (%MEM-REF8 and the like): valid until M is
unmapped."
  (memory-region-address (%check-mapped m)))

;;; ---- access, through the region: bounds checked, protection by the page tables

(defun mapped-file-ref8 (m offset) (memory-region-ref8 (%check-mapped m) offset))
(defun mapped-file-ref16 (m offset) (memory-region-ref16 (%check-mapped m) offset))
(defun mapped-file-ref32 (m offset) (memory-region-ref32 (%check-mapped m) offset))
(defun (setf mapped-file-ref8) (value m offset) (setf (memory-region-ref8 (%check-mapped m) offset) value))
(defun (setf mapped-file-ref16) (value m offset) (setf (memory-region-ref16 (%check-mapped m) offset) value))
(defun (setf mapped-file-ref32) (value m offset) (setf (memory-region-ref32 (%check-mapped m) offset) value))

(defun mapped-file-octets (m &key (start 0) (end (mapped-file-length m)))
  "A new octet vector of M's bytes START below END."
  (memory-region-octets (%check-mapped m) :start start :end end))

(defun replace-mapped-file (m octets &key (start 0))
  "Copies OCTETS (a vector of bytes) into M from byte START (a fault if M is :INPUT); returns M."
  (replace-memory-region (%check-mapped m) octets :start start)
  m)

(import '(mapped-file mapped-file-p map-file unmap-file sync-mapped-file with-mapped-file mapped-files
          mapped-file-pathname mapped-file-offset mapped-file-length mapped-file-direction mapped-file-region
          mapped-file-address mapped-file-ref8 mapped-file-ref16 mapped-file-ref32 mapped-file-octets
          replace-mapped-file)
        "COMMON-LISP-USER")
