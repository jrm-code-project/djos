;;; -*- mode: lisp; -*-
;;; Writing NTFS (DECISIONS.md D71), in portable Common Lisp like the reader (ntfs.lisp), through the
;;; volume's (WRITE sector octets) and (FLUSH): the host loads these forms too, changes the test
;;; volume Windows made, and has Windows' chkdsk check the result.
;;;
;;; What it changes: files' unnamed data streams (stored whole, resident or in clusters of their
;;; own), files and directories made, deleted and renamed.  Each change goes to the disk in place;
;;; nothing is logged.  So the first change of a session requires a volume Windows left clean (no
;;; dirty flag, the $LogFile's restart area marked clean: nothing to replay) and sets the dirty flag,
;;; which NTFS-CLOSE clears once all is written: should DJOS stop in between, Windows runs chkdsk on
;;; the volume.  The $LogFile is left as it is: still clean, so Windows replays nothing over what
;;; DJOS wrote, and mounts the volume read-only too (an emptied log, as ntfs-3g leaves, it must
;;; rebuild first).
;;;
;;; How: MFT records are rewritten whole (update sequence applied; records 0-3 to $MFTMirr too),
;;; their attributes re-laid; clusters come from $Bitmap, records from the $MFT's $BITMAP (the MFT
;;; grows by 64 records when it is full); a directory's $I30 index is rebuilt whole, as a balanced
;;; B-tree, from its sorted entries at each change.  Names are written in the POSIX namespace.  Not
;;; changed: files whose attributes spread over
;;; extension records (an $ATTRIBUTE_LIST; they can be deleted), encrypted files, alternate data
;;; streams (kept as they are), reparse points, the $UsnJrnl (Windows notices the gap), $Secure (a
;;; new file shares its directory's security descriptor).

(in-package "DJOS-SYSTEM")

;;; ---- octets

(defun %ntfs-set-u32 (v i n)
  (%ntfs-set-u16 v i (logand n #xFFFF)) (%ntfs-set-u16 v (+ i 2) (logand (ash n -16) #xFFFF)))
(defun %ntfs-set-u64 (v i n)
  (%ntfs-set-u32 v i (logand n #xFFFFFFFF)) (%ntfs-set-u32 v (+ i 4) (logand (ash n -32) #xFFFFFFFF)))
(defun %ntfs-align8 (n) (* 8 (ceiling n 8)))

(defun %ntfs-filetime (universal-time) (* (+ universal-time 9435484800) 10000000))
(defun %ntfs-now () (%ntfs-filetime (get-universal-time)))

(defun %ntfs-reference (record sequence) (+ record (ash sequence 48)))

(defun %ntfs-utf16-octets (string)
  (let* ((units (%ntfs-units string)) (v (%ntfs-octets (* 2 (length units)))))
    (loop for u in units for i from 0 by 2 do (%ntfs-set-u16 v i u))
    v))

;;; ---- the device

(defun %ntfs-write-bytes (fs sector octets)
  (unless (%nv-write fs) (%ntfs-error "the volume is read-only"))
  (funcall (%nv-write fs) sector octets))

(defun %ntfs-attr-write (fs a offset octets)
  "Writes OCTETS (whole sectors) into the non-resident attribute A from byte OFFSET (512-aligned),
through its runs; every cluster written must be allocated."
  (let ((cb (%nv-cluster-bytes fs)) (done 0) (n (length octets)))
    (loop while (< done n)
          do (let* ((at (+ offset done)) (within (mod at cb)))
               (multiple-value-bind (lcn run) (%ntfs-lcn-at a (floor at cb))
                 (unless lcn (%ntfs-error "a write reached an unallocated cluster"))
                 (let ((k (min (- n done) (- (* (min run 64) cb) within))))
                   (%ntfs-write-bytes fs (+ (* lcn (floor cb 512)) (floor within 512))
                                      (if (and (zerop done) (= k n)) octets (subseq octets done (+ done k))))
                   (setq done (+ done k))))))))

(defun %ntfs-unfix (v size)
  "A copy of the multi-sector record V (SIZE bytes, fixups applied) for the disk, with its update
sequence number incremented (in V too) and the last two bytes of each 512-byte stride stood in for."
  (let* ((usa (%ntfs-u16 v 4)) (count (%ntfs-u16 v 6))
         (usn (let ((u (+ (%ntfs-u16 v usa) 1))) (if (or (= u #x10000) (= u #xFFFF)) 1 u)))
         (disk (subseq v 0 size)))
    (%ntfs-set-u16 v usa usn)
    (%ntfs-set-u16 disk usa usn)
    (loop for k from 1 below count
          for end = (- (* 512 k) 2)
          do (setf (aref disk (+ usa (* 2 k))) (aref v end) (aref disk (+ usa (* 2 k) 1)) (aref v (+ end 1)))
             (%ntfs-set-u16 disk end usn))
    disk))

;;; ---- MFT records

(defun %ntfs-mirror-attr (fs) (%ntfs-find (%ntfs-attributes fs 1) #x80))

(defun %ntfs-write-record (fs n v)
  "Writes V as MFT record N (and into $MFTMirr when the mirror holds N)."
  (let* ((size (%nv-record-bytes fs)) (disk (%ntfs-unfix v size)))
    (%ntfs-attr-write fs (%nv-mft fs) (* n size) disk)
    (when (< n 4)
      (let ((mirror (%ntfs-mirror-attr fs)))
        (when (and mirror (< (* n size) (%ntfs-attr-data-size mirror)))
          (%ntfs-attr-write fs mirror (* n size) disk))))
    (setf (gethash n (%nv-records fs)) v)))

(defun %ntfs-raw-record (fs n)
  "MFT record N as it is, fixups applied when it has them, in use or not; NIL when it is no record."
  (let* ((size (%nv-record-bytes fs))
         (v (%ntfs-read-range fs (%nv-mft fs) (* n size) size)))
    (and (%ntfs-magic-p v 0 "FILE")
         (handler-case (%ntfs-fixup v 0 size "FILE") (ntfs-error () nil)))))

(defun %ntfs-sequence (v) (%ntfs-u16 v #x10))

(defun %ntfs-reference-of (fs n) (%ntfs-reference n (%ntfs-sequence (%ntfs-record fs n))))

;;; attributes as octet vectors ("blobs"), each a whole attribute record

(defun %ntfs-blobs (v)
  "The attributes of record V as fresh octet vectors, in order."
  (let ((i (%ntfs-u16 v #x14)) (blobs '()))
    (loop (when (or (> (+ i 8) (length v)) (= (%ntfs-u32 v i) #xFFFFFFFF)) (return (nreverse blobs)))
          (let ((length (%ntfs-u32 v (+ i 4))))
            (when (or (< length 24) (> (+ i length) (length v))) (%ntfs-error "bad attribute length ~D" length))
            (push (subseq v i (+ i length)) blobs)
            (setq i (+ i length))))))

(defun %ntfs-blob-type (b) (%ntfs-u32 b 0))
(defun %ntfs-blob-name (b)
  (let ((n (aref b 9))) (if (zerop n) "" (%ntfs-utf16 b (%ntfs-u16 b 10) n))))
(defun %ntfs-blob-resident-p (b) (zerop (aref b 8)))
(defun %ntfs-blob-value (b)
  (let ((o (%ntfs-u16 b 20))) (subseq b o (+ o (%ntfs-u32 b 16)))))
(defun %ntfs-blob-is (b type &optional (name "")) (and (= (%ntfs-blob-type b) type) (string= (%ntfs-blob-name b) name)))
(defun %ntfs-blob-attr (b)
  "The reader's attribute for blob B."
  (%ntfs-merge (%ntfs-record-attributes (let ((v (%ntfs-octets (+ (length b) 8))))
                                     (replace v b)
                                     (%ntfs-set-u32 v (length b) #xFFFFFFFF)
                                     ;; a record whose first attribute is at 0: put B at the header's offset
                                     (let ((r (%ntfs-octets (+ (length v) #x38))))
                                       (%ntfs-set-u16 r #x14 #x38)
                                       (replace r v :start1 #x38)
                                       r)))))

(defun %ntfs-name-blob-part (name)
  (if (string= name "") (%ntfs-octets 0) (%ntfs-utf16-octets name)))

(defun %ntfs-resident-blob (type name value &key (flags 0) indexed)
  (let* ((nm (%ntfs-name-blob-part name))
         (value-offset (%ntfs-align8 (+ #x18 (length nm))))
         (b (%ntfs-octets (%ntfs-align8 (+ value-offset (length value))))))
    (%ntfs-set-u32 b 0 type) (%ntfs-set-u32 b 4 (length b))
    (setf (aref b 9) (floor (length nm) 2)) (%ntfs-set-u16 b 10 #x18) (%ntfs-set-u16 b 12 flags)
    (%ntfs-set-u32 b 16 (length value)) (%ntfs-set-u16 b 20 value-offset) (setf (aref b 22) (if indexed 1 0))
    (replace b nm :start1 #x18) (replace b value :start1 value-offset)
    b))

(defun %ntfs-signed-size (x)
  "The fewest bytes that hold X as a two's complement integer."
  (loop for n from 1 when (< (- (ash 1 (- (* 8 n) 1))) (+ x 1) (+ (ash 1 (- (* 8 n) 1)) 1)) return n))

(defun %ntfs-encode-runs (runs)
  "The runlist of RUNS, a list of (vcn count lcn) with LCN NIL for a sparse run."
  (let ((out '()) (previous 0))
    (dolist (r runs)
      (destructuring-bind (vcn count lcn) r
        (declare (ignore vcn))
        (let* ((ls (%ntfs-signed-size count))
               (delta (and lcn (- lcn previous)))
               (os (if lcn (%ntfs-signed-size delta) 0)))
          (push (+ ls (ash os 4)) out)
          (dotimes (k ls) (push (ldb (byte 8 (* 8 k)) count) out))
          (dotimes (k os) (push (ldb (byte 8 (* 8 k)) delta) out))
          (when lcn (setq previous lcn)))))
    (push 0 out)
    (coerce (nreverse out) '(vector (unsigned-byte 8)))))

(defun %ntfs-nonresident-blob (type name runs data-size &key (flags 0) (initialized data-size) cluster-bytes)
  "A non-resident attribute over RUNS (from VCN 0) holding DATA-SIZE bytes."
  (let* ((nm (%ntfs-name-blob-part name))
         (encoded (%ntfs-encode-runs runs))
         (runs-offset (%ntfs-align8 (+ #x40 (length nm))))
         (clusters (loop for r in runs sum (second r)))
         (b (%ntfs-octets (%ntfs-align8 (+ runs-offset (length encoded))))))
    (%ntfs-set-u32 b 0 type) (%ntfs-set-u32 b 4 (length b)) (setf (aref b 8) 1)
    (setf (aref b 9) (floor (length nm) 2)) (%ntfs-set-u16 b 10 #x40) (%ntfs-set-u16 b 12 flags)
    (%ntfs-set-u64 b #x10 0) (%ntfs-set-u64 b #x18 (- clusters 1)) (%ntfs-set-u16 b #x20 runs-offset)
    (%ntfs-set-u64 b #x28 (* clusters cluster-bytes)) (%ntfs-set-u64 b #x30 data-size) (%ntfs-set-u64 b #x38 initialized)
    (replace b nm :start1 #x40) (replace b encoded :start1 runs-offset)
    b))

(defun %ntfs-blob-runs (b)
  "The runs of the non-resident blob B, a list of (vcn count lcn)."
  (%ntfs-decode-runs b (%ntfs-u16 b #x20) (%ntfs-u64 b #x10)))

(defun %ntfs-blob-before-p (fs a b)
  "True if attribute A goes before B in a record: by type, then by name (the unnamed first), upcased."
  (let ((ta (%ntfs-blob-type a)) (tb (%ntfs-blob-type b)))
    (if (/= ta tb)
        (< ta tb)
        (let ((na (mapcar (lambda (u) (%ntfs-upcase-unit fs u)) (%ntfs-units (%ntfs-blob-name a))))
              (nb (mapcar (lambda (u) (%ntfs-upcase-unit fs u)) (%ntfs-units (%ntfs-blob-name b)))))
          (loop (cond ((null nb) (return nil))
                      ((null na) (return t))
                      ((< (first na) (first nb)) (return t))
                      ((> (first na) (first nb)) (return nil)))
                (pop na) (pop nb))))))

(defun %ntfs-build-record (fs v blobs)
  "Record V with its attributes replaced by BLOBS (sorted by type and name, kept in order otherwise; a blob
whose id is #xFFFF gets the next free one): fresh octets, or NIL when they do not fit."
  (let* ((size (%nv-record-bytes fs)) (start (%ntfs-u16 v #x14))
         (out (%ntfs-octets size))
         (next-id (%ntfs-u16 v #x28))
         (blobs (stable-sort (copy-list blobs) (lambda (a b) (%ntfs-blob-before-p fs a b))))
         (end (+ start (loop for b in blobs sum (length b)))))
    (when (> (+ end 8) size) (return-from %ntfs-build-record nil))
    (replace out v :end2 start)
    (let ((i start))
      (dolist (b blobs)
        (replace out b :start1 i)
        (when (= (%ntfs-u16 b 14) #xFFFF)
          (%ntfs-set-u16 out (+ i 14) next-id)
          (setq next-id (+ next-id 1)))
        (setq i (+ i (length b)))))
    (%ntfs-set-u32 out end #xFFFFFFFF)
    (%ntfs-set-u32 out #x18 (+ end 8))
    (%ntfs-set-u16 out #x28 next-id)
    out))

(defun %ntfs-new-blob (b) "B, to be given a fresh attribute id." (%ntfs-set-u16 b 14 #xFFFF) b)

(defun %ntfs-rewrite-record (fs n v blobs)
  "Writes record N as V with the attributes BLOBS; an error when they do not fit."
  (let ((out (or (%ntfs-build-record fs v blobs)
                 (%ntfs-error "no room in MFT record ~D (DJOS makes no extension records)" n))))
    (%ntfs-write-record fs n out)
    out))

;;; ---- clusters ($Bitmap)

(defun %ntfs-total-clusters (fs) (floor (* 512 (%nv-sectors fs)) (%nv-cluster-bytes fs)))

(defun %ntfs-bitmap-attr (fs)
  (or (%nv-bitmap fs)
      (setf (%nv-bitmap fs) (or (%ntfs-find (%ntfs-attributes fs 6) #x80) (%ntfs-error "no $Bitmap")))))

(defun %ntfs-bitmap-block (fs k)
  (let ((cb (%nv-cluster-bytes fs)))
    (or (gethash k (%nv-bitmap-blocks fs))
        (setf (gethash k (%nv-bitmap-blocks fs)) (%ntfs-read-range fs (%ntfs-bitmap-attr fs) (* k cb) cb)))))

(defun %ntfs-cluster-used-p (fs lcn)
  (let ((bits (* 8 (%nv-cluster-bytes fs))))
    (logbitp (mod lcn 8) (aref (%ntfs-bitmap-block fs (floor lcn bits)) (floor (mod lcn bits) 8)))))

(defun %ntfs-mark-clusters (fs lcn count used)
  (let ((bits (* 8 (%nv-cluster-bytes fs))))
    (loop for c from lcn below (+ lcn count)
          do (let* ((k (floor c bits)) (block (%ntfs-bitmap-block fs k)) (i (floor (mod c bits) 8)))
               (setf (aref block i) (if used (logior (aref block i) (ash 1 (mod c 8)))
                                        (logand (aref block i) (lognot (ash 1 (mod c 8))))))
               (pushnew k (%nv-dirty-bitmap fs))))))

(defun %ntfs-allocate (fs count &optional hint)
  "COUNT free clusters, marked used: a list of (lcn count) runs, the first from HINT when it is free."
  (let ((total (%ntfs-total-clusters fs)) (runs '()) (need count)
        (lcn (if (and hint (< hint (%ntfs-total-clusters fs))) hint (%nv-next-lcn fs))) (scanned 0))
    (loop while (and (plusp need) (< scanned total))
          do (when (>= lcn total) (setq lcn 0))
             (cond ((and (zerop (mod lcn 8)) (<= (+ lcn 8) total)
                         (= (aref (%ntfs-bitmap-block fs (floor lcn (* 8 (%nv-cluster-bytes fs))))
                                  (floor (mod lcn (* 8 (%nv-cluster-bytes fs))) 8))
                            255))
                    (setq lcn (+ lcn 8) scanned (+ scanned 8)))
                   ((%ntfs-cluster-used-p fs lcn) (setq lcn (+ lcn 1) scanned (+ scanned 1)))
                   (t (let ((start lcn))
                        (loop while (and (plusp need) (< lcn total) (not (%ntfs-cluster-used-p fs lcn)))
                              do (setq lcn (+ lcn 1) need (- need 1) scanned (+ scanned 1)))
                        (%ntfs-mark-clusters fs start (- lcn start) t)
                        (push (list start (- lcn start)) runs)))))
    (when (plusp need)
      (dolist (r runs) (%ntfs-mark-clusters fs (first r) (second r) nil))
      (%ntfs-error "the volume is full"))
    (setf (%nv-next-lcn fs) lcn)
    (nreverse runs)))

(defun %ntfs-free-runs (fs runs)
  "Frees the clusters of RUNS, (vcn count lcn) lists."
  (dolist (r runs)
    (when (third r) (%ntfs-mark-clusters fs (third r) (second r) nil))))

(defun %ntfs-vcn-runs (lcn-runs &optional (vcn 0))
  "(lcn count) runs as (vcn count lcn) ones from VCN."
  (mapcar (lambda (r) (prog1 (list vcn (second r) (first r)) (setq vcn (+ vcn (second r))))) lcn-runs))

(defun %ntfs-write-clusters (fs runs octets)
  "Writes OCTETS into the clusters of RUNS, (vcn count lcn) lists, the last cluster padded with zeros."
  (let* ((cb (%nv-cluster-bytes fs))
         (a (make-%ntfs-attr :runs (coerce runs 'vector))))
    (loop for r in runs
          do (let* ((start (* (first r) cb)) (end (min (length octets) (+ start (* (second r) cb)))))
               (when (< start end)
                 (let ((chunk (%ntfs-octets (* cb (ceiling (- end start) cb)))))
                   (replace chunk octets :start2 start :end2 end)
                   (%ntfs-attr-write fs a start chunk)))))))

;;; ---- records ($MFT's $BITMAP)

(defun %ntfs-mft-bitmap-blob (fs)
  (or (find-if (lambda (b) (%ntfs-blob-is b #xB0)) (%ntfs-blobs (%ntfs-record fs 0)))
      (%ntfs-error "the $MFT has no $BITMAP in its first record")))

(defun %ntfs-mft-bitmap (fs)
  (or (%nv-mft-bitmap fs)
      (setf (%nv-mft-bitmap fs) (%ntfs-attr-octets fs (%ntfs-blob-attr (%ntfs-mft-bitmap-blob fs))))))

(defun %ntfs-mark-record (fs n used)
  (let ((bits (%ntfs-mft-bitmap fs)))
    (when (>= (floor n 8) (length bits)) (%ntfs-error "record ~D is beyond the $MFT's $BITMAP" n))
    (setf (aref bits (floor n 8)) (if used (logior (aref bits (floor n 8)) (ash 1 (mod n 8)))
                                      (logand (aref bits (floor n 8)) (lognot (ash 1 (mod n 8))))))
    (setf (%nv-mft-bitmap-dirty fs) t)))

(defun %ntfs-record-free-p (fs n)
  (let ((bits (%ntfs-mft-bitmap fs)))
    (and (< (floor n 8) (length bits)) (not (logbitp (mod n 8) (aref bits (floor n 8)))))))

(defun %ntfs-empty-record (fs n sequence)
  "A record N not in use, of SEQUENCE."
  (let ((v (%ntfs-octets (%nv-record-bytes fs))))
    (replace v (map 'vector #'char-code "FILE"))
    (%ntfs-set-u16 v 4 #x30) (%ntfs-set-u16 v 6 (+ 1 (floor (length v) 512)))
    (%ntfs-set-u16 v #x10 sequence) (%ntfs-set-u16 v #x14 #x38)
    (%ntfs-set-u32 v #x18 #x40) (%ntfs-set-u32 v #x1C (length v)) (%ntfs-set-u32 v #x2C n)
    (%ntfs-set-u32 v #x38 #xFFFFFFFF)
    v))

(defun %ntfs-grow-mft (fs)
  "Adds 64 records to the $MFT, from clusters after its last run when they are free."
  (let* ((v (%ntfs-record fs 0)) (blobs (%ntfs-blobs v))
         (data (or (find-if (lambda (b) (%ntfs-blob-is b #x80)) blobs) (%ntfs-error "the $MFT has no $DATA")))
         (cb (%nv-cluster-bytes fs)) (size (%nv-record-bytes fs)))
    (when (find-if (lambda (b) (= (%ntfs-blob-type b) #x20)) blobs)
      (%ntfs-error "the $MFT has an attribute list: DJOS does not grow it"))
    (let* ((runs (%ntfs-blob-runs data))
           (records (floor (%ntfs-u64 data #x30) size))
           (count (ceiling (* 64 size) cb))
           (last (car (last runs)))
           (new (%ntfs-allocate fs count (and (third last) (+ (third last) (second last)))))
           (clusters (loop for r in runs sum (second r)))
           (more (%ntfs-vcn-runs new clusters))
           (all (append runs more))
           (added (floor (* count cb) size)))
      (when (> (ceiling (+ records added) 8) (length (%ntfs-mft-bitmap fs)))
        (%ntfs-error "the $MFT's $BITMAP has no room for more records"))
      ;; the new records, formatted, before the $MFT says it has them
      (let ((octets (%ntfs-octets (* count cb))))
        (dotimes (k added)
          (replace octets (%ntfs-unfix (%ntfs-empty-record fs (+ records k) 1) size) :start1 (* k size)))
        (%ntfs-write-clusters fs (%ntfs-vcn-runs new 0) octets))
      ;; merge a new run that continues the last one
      (let ((joined (if (and (third last) (= (third (first more)) (+ (third last) (second last))))
                        (append (butlast runs) (list (list (first last) (+ (second last) (second (first more))) (third last)))
                                (rest more))
                        all))
            (bytes (* (+ clusters count) cb)))
        (let ((blob (%ntfs-nonresident-blob #x80 "" joined bytes :cluster-bytes cb)))
          (%ntfs-set-u16 blob 14 (%ntfs-u16 data 14))
          (%ntfs-rewrite-record fs 0 v (substitute blob data blobs))
          (setf (%nv-mft fs) (%ntfs-blob-attr blob)))))))

(defun %ntfs-allocate-record (fs)
  "A free MFT record from 24 on, marked used: its number and the sequence number it gets."
  (loop
    (let ((records (floor (%ntfs-attr-data-size (%nv-mft fs)) (%nv-record-bytes fs))))
      (loop for n from 24 below records
            when (%ntfs-record-free-p fs n)
              do (let ((old (%ntfs-raw-record fs n)))
                   (unless (and old (logtest (%ntfs-u16 old #x16) 1))   ; in use after all: leave it
                     (%ntfs-mark-record fs n t)
                     (return-from %ntfs-allocate-record
                       (values n (let ((s (if old (%ntfs-sequence old) 0))) (if (zerop s) 1 s)))))))
      (%ntfs-grow-mft fs))))

(defun %ntfs-free-record (fs n)
  "Marks record N not in use (its sequence number incremented) and free."
  (let ((v (copy-seq (%ntfs-raw-record fs n))))
    (%ntfs-set-u16 v #x16 0)
    (%ntfs-set-u16 v #x10 (let ((s (+ (%ntfs-sequence v) 1))) (if (> s #xFFFF) 1 s)))
    (%ntfs-write-record fs n v)
    (remhash n (%nv-records fs))
    (%ntfs-mark-record fs n nil)))

;;; ---- writing the bitmaps back

(defun %ntfs-commit (fs)
  "Writes the changed parts of $Bitmap and of the $MFT's $BITMAP, then flushes."
  (let ((cb (%nv-cluster-bytes fs)))
    (dolist (k (sort (copy-list (%nv-dirty-bitmap fs)) #'<))
      (%ntfs-attr-write fs (%ntfs-bitmap-attr fs) (* k cb) (gethash k (%nv-bitmap-blocks fs))))
    (setf (%nv-dirty-bitmap fs) '()))
  (when (%nv-mft-bitmap-dirty fs)
    (let* ((v (%ntfs-record fs 0)) (blobs (%ntfs-blobs v)) (blob (%ntfs-mft-bitmap-blob fs))
           (bits (%nv-mft-bitmap fs)))
      (if (%ntfs-blob-resident-p blob)
          (let ((new (copy-seq blob)))
            (replace new bits :start1 (%ntfs-u16 blob 20) :end2 (%ntfs-u32 blob 16))
            (%ntfs-rewrite-record fs 0 v (substitute new blob blobs :test #'equalp)))
          (let ((a (%ntfs-blob-attr blob)))
            (%ntfs-attr-write fs a 0 (let ((out (%ntfs-octets (* 512 (ceiling (length bits) 512)))))
                                       (replace out bits)
                                       out)))))
    (setf (%nv-mft-bitmap-dirty fs) nil))
  (when (%nv-flush fs) (funcall (%nv-flush fs))))

(defun %ntfs-forget (fs)
  "Drops what the volume caches, after a change failed part of the way."
  (clrhash (%nv-records fs)) (clrhash (%nv-bitmap-blocks fs))
  (setf (%nv-dirty-bitmap fs) '() (%nv-mft-bitmap fs) nil (%nv-mft-bitmap-dirty fs) nil (%nv-bitmap fs) nil))

;;; ---- the session: $LogFile and the dirty flag

(defun %ntfs-log-clean-p (fs)
  "True if the newer restart area of the $LogFile says Windows left the volume clean."
  (let* ((log (%ntfs-find (%ntfs-attributes fs 2) #x80))
         (pages (loop for o in '(0 4096)
                      for v = (%ntfs-read-range fs log o 4096)
                      when (%ntfs-magic-p v 0 "RSTR")
                        collect (let ((area (%ntfs-u16 v 24)))
                                  (cons (%ntfs-u64 v area) (logtest (%ntfs-u16 v (+ area 14)) 2))))))
    (or (null pages)                    ; emptied (all #xFF), as ntfs-3g leaves it
        (cdr (first (sort pages #'> :key #'car))))))

(defun %ntfs-log-empty-p (fs)
  (let ((v (%ntfs-read-range fs (%ntfs-find (%ntfs-attributes fs 2) #x80) 0 512)))
    (every (lambda (x) (= x 255)) v)))

(defun ntfs-write-problem (fs)
  "Why the volume cannot be changed, a string, or NIL when it can."
  (cond ((null (%nv-write fs)) "opened read-only")
        ((%nv-changing fs) nil)
        ((not (member (%nv-version fs) '("3.0" "3.1") :test #'equal)) (format nil "NTFS ~A" (%nv-version fs)))
        ((%nv-dirty fs) "the volume is dirty: run chkdsk on it")
        ((not (or (%ntfs-log-empty-p fs) (%ntfs-log-clean-p fs)))
         "Windows did not shut it down cleanly (or hibernates it: Fast Startup)")))

(defun %ntfs-set-volume-dirty (fs dirty)
  (let* ((v (copy-seq (%ntfs-record fs 3))) (blobs (%ntfs-blobs v))
         (info (or (find-if (lambda (b) (%ntfs-blob-is b #x70)) blobs) (%ntfs-error "no $VOLUME_INFORMATION")))
         (new (copy-seq info))
         (o (+ (%ntfs-u16 info 20) 10)))
    (%ntfs-set-u16 new o (if dirty (logior (%ntfs-u16 info o) 1) (logand (%ntfs-u16 info o) (lognot 1))))
    (%ntfs-rewrite-record fs 3 v (substitute new info blobs))))

(defun %ntfs-begin-changes (fs)
  (unless (%nv-changing fs)
    (let ((problem (ntfs-write-problem fs)))
      (when problem (%ntfs-error "the volume cannot be changed: ~A" problem)))
    (%ntfs-set-volume-dirty fs t)
    (when (%nv-flush fs) (funcall (%nv-flush fs)))
    (setf (%nv-changing fs) t)))

(defun ntfs-close (fs)
  "Ends the session of changes, if one began: everything written, the dirty flag cleared."
  (when (%nv-changing fs)
    (%ntfs-commit fs)
    (%ntfs-set-volume-dirty fs nil)
    (when (%nv-flush fs) (funcall (%nv-flush fs)))
    (setf (%nv-changing fs) nil))
  t)

(defun %ntfs-change (fs function)
  "Calls FUNCTION as one change of the volume, then writes the bitmaps back; when it fails, the
caches are dropped (what reached the disk stays: the volume is marked dirty)."
  (%ntfs-begin-changes fs)
  (let ((done nil))
    (unwind-protect
         (multiple-value-prog1 (funcall function)
           (%ntfs-commit fs)
           (setq done t))
      (unless done (%ntfs-forget fs)))))

;;; ---- $STANDARD_INFORMATION and $FILE_NAME

(defun %ntfs-si-value (time attributes security-id)
  (let ((v (%ntfs-octets 72)))
    (dolist (o '(0 8 16 24)) (%ntfs-set-u64 v o time))
    (%ntfs-set-u32 v 32 attributes)
    (%ntfs-set-u32 v 52 security-id)
    v))

(defun %ntfs-fn-value (parent-reference name namespace time allocated size attributes)
  (let* ((nm (%ntfs-utf16-octets name)) (v (%ntfs-octets (+ #x42 (length nm)))))
    (when (> (length nm) 510) (%ntfs-error "the name ~A is too long" name))
    (%ntfs-set-u64 v 0 parent-reference)
    (dolist (o '(8 16 24 32)) (%ntfs-set-u64 v o time))
    (%ntfs-set-u64 v #x28 allocated) (%ntfs-set-u64 v #x30 size) (%ntfs-set-u32 v #x38 attributes)
    (setf (aref v #x40) (floor (length nm) 2) (aref v #x41) namespace)
    (replace v nm :start1 #x42)
    v))

(defconstant %+ntfs-posix-namespace+ 0
  "The namespace of every name DJOS writes, as ntfs-3g's are: POSIX, which needs no DOS name beside
it (a Win32 name without one is an error to chkdsk on a volume that makes 8.3 names).")

(defun %ntfs-check-name (name)
  (when (or (zerop (length name)) (string= name ".") (string= name "..") (find #\/ name) (find (code-char 0) name))
    (%ntfs-error "~S is not a name" name)))

(defun %ntfs-update-si (blobs time &optional (clear-attributes 0))
  "BLOBS with $STANDARD_INFORMATION's write, change and access times set to TIME and the file
attributes CLEAR-ATTRIBUTES cleared."
  (mapcar (lambda (b)
            (if (%ntfs-blob-is b #x10)
                (let ((new (copy-seq b)) (o (%ntfs-u16 b 20)))
                  (dolist (k '(8 16 24)) (%ntfs-set-u64 new (+ o k) time))
                  (%ntfs-set-u32 new (+ o 32) (logand (%ntfs-u32 b (+ o 32)) (lognot clear-attributes)))
                  new)
                b))
          blobs))

(defun %ntfs-security-id (fs n)
  (let ((si (find-if (lambda (b) (%ntfs-blob-is b #x10)) (%ntfs-blobs (%ntfs-record fs n)))))
    (if (and si (>= (%ntfs-u32 si 16) 56)) (%ntfs-u32 si (+ (%ntfs-u16 si 20) 52)) 0)))

(defun %ntfs-fn-blobs (fs n)
  "The $FILE_NAME blobs of the base record of file N."
  (remove-if-not (lambda (b) (= (%ntfs-blob-type b) #x30)) (%ntfs-blobs (%ntfs-record fs n))))

;;; ---- directories: the whole $I30 index rebuilt

(defun %ntfs-index-items (fs n)
  "The entries of directory N in index order: a list of (reference key-octets)."
  (let ((items '()))
    (%ntfs-map-directory fs n (lambda (v key)
                                (push (list (%ntfs-u64 v (- key 16)) (subseq v key (+ key (%ntfs-u16 v (- key 6)))))
                                      items)))
    (nreverse items)))

(defun %ntfs-collate (fs a b)
  "True if the $FILE_NAME key A collates before key B: by name, upcased, then as it is."
  (let ((la (aref a #x40)) (lb (aref b #x40)))
    (flet ((unit (v k) (%ntfs-u16 v (+ #x42 (* 2 k)))))
      (loop for k below (min la lb)
            do (let ((x (%ntfs-upcase-unit fs (unit a k))) (y (%ntfs-upcase-unit fs (unit b k))))
                 (cond ((< x y) (return-from %ntfs-collate t)) ((> x y) (return-from %ntfs-collate nil)))))
      (when (/= la lb) (return-from %ntfs-collate (< la lb)))
      (loop for k below la
            do (let ((x (unit a k)) (y (unit b k)))
                 (cond ((< x y) (return-from %ntfs-collate t)) ((> x y) (return-from %ntfs-collate nil)))))
      nil)))

(defun %ntfs-entry-bytes (key child)
  (+ (%ntfs-align8 (+ 16 (length key))) (if child 8 0)))

(defun %ntfs-node-octets (items end-child vcn-of)
  "The entries of a node: ITEMS ((reference key child) lists, CHILD a node number or NIL), then the
last entry, pointing to END-CHILD."
  (let* ((size (+ (loop for (nil key child) in items sum (%ntfs-entry-bytes key child)) (if end-child 24 16)))
         (out (%ntfs-octets size)) (i 0))
    (dolist (item items)
      (destructuring-bind (reference key child) item
        (let ((length (%ntfs-entry-bytes key child)))
          (%ntfs-set-u64 out i reference) (%ntfs-set-u16 out (+ i 8) length) (%ntfs-set-u16 out (+ i 10) (length key))
          (%ntfs-set-u32 out (+ i 12) (if child 1 0))
          (replace out key :start1 (+ i 16))
          (when child (%ntfs-set-u64 out (+ i length -8) (funcall vcn-of child)))
          (setq i (+ i length)))))
    (%ntfs-set-u16 out (+ i 8) (if end-child 24 16)) (%ntfs-set-u32 out (+ i 12) (if end-child 3 2))
    (when end-child (%ntfs-set-u64 out (+ i 16) (funcall vcn-of end-child)))
    out))

(defun %ntfs-pack-level (items end-child capacity first-node)
  "Packs the entries ITEMS of one level into nodes of at most CAPACITY bytes of entries, numbered
from FIRST-NODE, an entry lifted to the level above between each two: the nodes, a list of (items
end-child), and the lifted entries, each pointing to the node before it."
  (let ((nodes '()) (lifted '()) (current '()) (used 0) (node first-node))
    (dolist (item items)
      (let ((size (%ntfs-entry-bytes (second item) (third item)))
            (end (if (third item) 24 16)))
        (if (and current (> (+ used size end) capacity))
            (progn (push (list (nreverse current) (third item)) nodes)
                   (push (list (first item) (second item) node) lifted)
                   (setq node (+ node 1) current '() used 0))
            (progn (push item current) (setq used (+ used size))))))
    (if (and (null current) lifted)
        ;; the last entry was lifted: the last node gives up its own last entry instead
        (let* ((s (pop lifted)) (before (pop nodes)) (its (first before)) (k (car (last its))))
          (push (list (butlast its) (third k)) nodes)
          (push (list (first k) (second k) (third s)) lifted)
          (push (list (list (list (first s) (second s) (second before))) end-child) nodes))
        (push (list (nreverse current) end-child) nodes))
    (values (nreverse nodes) (nreverse lifted))))

(defun %ntfs-indx-block (fs node vcn vcn-of)
  "The INDX record of NODE, (items end-child), at VCN, fixups to be applied."
  (let* ((size (%nv-index-bytes fs)) (v (%ntfs-octets size))
         (count (+ 1 (floor size 512)))
         (header #x18) (entries-at (%ntfs-align8 (+ #x28 (* 2 count))))
         (entries (%ntfs-node-octets (first node) (second node) vcn-of)))
    (when (> (+ entries-at (length entries)) size) (%ntfs-error "an index entry does not fit"))
    (replace v (map 'vector #'char-code "INDX"))
    (%ntfs-set-u16 v 4 #x28) (%ntfs-set-u16 v 6 count) (%ntfs-set-u64 v #x10 vcn)
    (%ntfs-set-u32 v header (- entries-at header))
    (%ntfs-set-u32 v (+ header 4) (+ (- entries-at header) (length entries)))
    (%ntfs-set-u32 v (+ header 8) (- size header))
    (%ntfs-set-u32 v (+ header 12) (if (or (second node) (some #'third (first node))) 1 0))
    (replace v entries :start1 entries-at)
    v))

(defun %ntfs-root-value (root-head items end-child vcn-of)
  (let* ((entries (%ntfs-node-octets items end-child vcn-of))
         (v (%ntfs-octets (+ 32 (length entries)))))
    (replace v root-head :end2 16)
    (%ntfs-set-u32 v 16 16) (%ntfs-set-u32 v 20 (+ 16 (length entries))) (%ntfs-set-u32 v 24 (+ 16 (length entries)))
    (%ntfs-set-u32 v 28 (if end-child 1 0))
    (replace v entries :start1 32)
    v))

(defun %ntfs-write-index (fs n items &optional time)
  "Rebuilds the $I30 index of directory N from ITEMS, (reference key) lists in any order, and sets
the directory's times to TIME."
  (let* ((v (%ntfs-record fs n))
         (blobs (if time (%ntfs-update-si (%ntfs-blobs v) time) (%ntfs-blobs v)))
         (root (or (find-if (lambda (b) (%ntfs-blob-is b #x90 "$I30")) blobs) (%ntfs-error "file ~D is not a directory" n)))
         (root-head (subseq (%ntfs-blob-value root) 0 16))
         (allocation (find-if (lambda (b) (%ntfs-blob-is b #xA0 "$I30")) blobs))
         (bitmap (find-if (lambda (b) (%ntfs-blob-is b #xB0 "$I30")) blobs))
         (others (remove-if (lambda (b) (member b (list root allocation bitmap))) blobs))
         (items (mapcar (lambda (i) (list (first i) (second i) nil))
                        (sort (copy-list items) (lambda (a b) (%ntfs-collate fs (second a) (second b))))))
         (size (%nv-index-bytes fs)) (cb (%nv-cluster-bytes fs))
         (unit (if (< size cb) 512 cb)))
    (flet ((root-blob (items end-child vcn-of)
             (let ((b (%ntfs-resident-blob #x90 "$I30" (%ntfs-root-value root-head items end-child vcn-of))))
               (%ntfs-set-u16 b 14 (%ntfs-u16 root 14))
               b))
           (keep-id (new old) (if old (progn (%ntfs-set-u16 new 14 (%ntfs-u16 old 14)) new) (%ntfs-new-blob new))))
      ;; a small index: the root holds every entry
      (let ((small (%ntfs-build-record fs v (cons (root-blob items nil #'identity) others))))
        (when small
          (%ntfs-write-record fs n small)
          (when allocation (%ntfs-free-runs fs (%ntfs-blob-runs allocation)))
          (return-from %ntfs-write-index n)))
      ;; a large one: levels of INDX records under a root that fits the record
      (let* ((room (- (%nv-record-bytes fs) 8 (%ntfs-u16 v #x14)
                      (loop for b in others sum (length b))
                      32 32                ; the root attribute's header and its index header
                      (+ #x48 64)          ; $INDEX_ALLOCATION with room for its runs
                      #x30))               ; $BITMAP
             (capacity (- size (%ntfs-align8 (+ #x28 (* 2 (+ 1 (floor size 512)))))))
             (nodes '()) (level items) (end-child nil))
        (loop (multiple-value-bind (packed lifted) (%ntfs-pack-level level end-child capacity (length nodes))
                (setq nodes (append nodes packed)
                      level lifted
                      end-child (- (length nodes) 1)))
              (when (<= (+ (loop for (nil key child) in level sum (%ntfs-entry-bytes key child)) 24) room)
                (return)))
        (let* ((count (length nodes))
               (clusters-each (max 1 (floor size cb)))
               (blocks-each (if (< size cb) (floor cb size) 1))
               (old-runs (and allocation (%ntfs-blob-runs allocation)))
               (old-clusters (loop for r in old-runs sum (second r)))
               (need (* clusters-each (ceiling count blocks-each)))
               (runs (if (> need old-clusters)
                         (append old-runs (%ntfs-vcn-runs (%ntfs-allocate fs (- need old-clusters)
                                                                          (let ((l (car (last old-runs))))
                                                                            (and l (third l) (+ (third l) (second l)))))
                                                          old-clusters))
                         old-runs))
               (clusters (max need old-clusters))
               (blocks (floor (* clusters cb) size))
               (vcn-of (lambda (k) (floor (* k size) unit)))
               (a (make-%ntfs-attr :runs (coerce runs 'vector)))
               (bits (%ntfs-octets (%ntfs-align8 (ceiling blocks 8)))))
          (loop for node in nodes for k from 0
                do (%ntfs-attr-write fs a (* k size) (%ntfs-unfix (%ntfs-indx-block fs node (funcall vcn-of k) vcn-of) size))
                   (setf (aref bits (floor k 8)) (logior (aref bits (floor k 8)) (ash 1 (mod k 8)))))
          (let ((new-allocation (keep-id (%ntfs-nonresident-blob #xA0 "$I30" runs (* blocks size) :cluster-bytes cb) allocation))
                (new-bitmap (keep-id (%ntfs-resident-blob #xB0 "$I30" bits) bitmap)))
            (%ntfs-rewrite-record fs n v (append others (list (root-blob level end-child vcn-of) new-allocation new-bitmap)))))))
    n))

(defun %ntfs-change-index (fs n remove &optional add (time (%ntfs-now)))
  "Rebuilds directory N's index without the entries whose record number is in REMOVE (a list) and
with ADD, (reference key) lists."
  (%ntfs-write-index fs n (append (remove-if (lambda (i) (member (ldb (byte 48 0) (first i)) remove)) (%ntfs-index-items fs n))
                                  add)
                     time))

;;; ---- paths

(defun %ntfs-parent-and-name (fs rest)
  "The record of the directory that holds REST, and REST's last name; an error when there is none."
  (let* ((parts (%ntfs-split rest))
         (parent (%ntfs-resolve fs (format nil "~{~A/~}" (butlast parts)))))
    (unless (and parts parent (%ntfs-directory-record-p fs parent)) (%ntfs-error "no directory for ~A" rest))
    (values parent (car (last parts)))))

;;; ---- file data

(defun %ntfs-data-blobs (fs octets)
  "The unnamed $DATA attribute for OCTETS, resident first: a list of candidates, each (blob . runs)."
  (let ((cb (%nv-cluster-bytes fs)))
    (append (when (<= (length octets) 700) (list (cons (%ntfs-resident-blob #x80 "" octets) nil)))
            (list (lambda ()
                    (if (zerop (length octets))
                        (cons (%ntfs-resident-blob #x80 "" octets) nil)
                        (let ((runs (%ntfs-vcn-runs (%ntfs-allocate fs (ceiling (length octets) cb)))))
                          (%ntfs-write-clusters fs runs octets)
                          (cons (%ntfs-nonresident-blob #x80 "" runs (length octets) :cluster-bytes cb) runs))))))))

(defun %ntfs-place-data (fs n v blobs-without-data octets)
  "Writes record N as V with BLOBS-WITHOUT-DATA and OCTETS' $DATA, resident when it fits: the record."
  (dolist (candidate (%ntfs-data-blobs fs octets))
    (let* ((c (if (functionp candidate) (funcall candidate) candidate))
           (out (%ntfs-build-record fs v (append blobs-without-data (list (%ntfs-new-blob (copy-seq (car c))))))))
      (when out
        (%ntfs-write-record fs n out)
        (return-from %ntfs-place-data out))
      (when (cdr c) (%ntfs-free-runs fs (cdr c)))))
  (%ntfs-error "no room in MFT record ~D for the file's data" n))

(defun %ntfs-data-sizes (fs n)
  "The allocated and data sizes of file N's unnamed $DATA, as an index key gives them."
  (let ((data (%ntfs-find (%ntfs-attributes fs n) #x80)))
    (cond ((null data) (values 0 0))
          ((%ntfs-attr-resident-p data) (values (%ntfs-align8 (length (%ntfs-attr-value data))) (length (%ntfs-attr-value data))))
          (t (values (* (%nv-cluster-bytes fs) (loop for r across (%ntfs-attr-runs data) sum (second r)))
                     (%ntfs-attr-data-size data))))))

(defun %ntfs-key-for (fs n fn-blob time)
  "The index key of file N under its name FN-BLOB, with N's sizes and TIME."
  (let ((key (copy-seq (%ntfs-blob-value fn-blob)))
        (si (find-if (lambda (b) (%ntfs-blob-is b #x10)) (%ntfs-blobs (%ntfs-record fs n)))))
    (multiple-value-bind (allocated size) (%ntfs-data-sizes fs n)
      (unless (%ntfs-directory-record-p fs n)
        (%ntfs-set-u64 key #x28 allocated) (%ntfs-set-u64 key #x30 size)))
    ;; the duplicated file attributes are $STANDARD_INFORMATION's, a directory's flagged as such
    (when si
      (%ntfs-set-u32 key #x38 (logior (%ntfs-u32 (%ntfs-blob-value si) 32)
                                      (if (%ntfs-directory-record-p fs n) #x10000000 0))))
    (dolist (o '(16 24 32)) (%ntfs-set-u64 key o time))
    key))

;;; ---- the operations

(defun ntfs-store (fs rest octets)
  "Makes the file REST hold OCTETS, creating it in its existing directory or replacing what it held.
A replaced file keeps its names, its other streams and its security; it is no longer compressed
or sparse."
  (%ntfs-change
   fs
   (lambda ()
     (multiple-value-bind (parent name) (%ntfs-parent-and-name fs rest)
       (%ntfs-check-name name)
       (let ((time (%ntfs-now)) (existing (%ntfs-lookup fs parent name)))
         (if existing
             (let* ((n (ldb (byte 48 0) existing))
                    (v (%ntfs-record fs n)) (blobs (%ntfs-blobs v)))
               (when (%ntfs-directory-record-p fs n) (%ntfs-error "~A is a directory" rest))
               (when (find-if (lambda (b) (= (%ntfs-blob-type b) #x20)) blobs)
                 (%ntfs-error "~A has an attribute list: DJOS does not change such files" rest))
               (let ((data (find-if (lambda (b) (%ntfs-blob-is b #x80)) blobs)))
                 (when (and data (logtest (%ntfs-u16 data 12) #x4000)) (%ntfs-error "~A is encrypted" rest))
                 (when (and data (not (%ntfs-blob-resident-p data))) (%ntfs-free-runs fs (%ntfs-blob-runs data)))
                 (%ntfs-place-data fs n v (%ntfs-update-si (remove data blobs) time #xA00) octets))
               (let ((names (remove-if-not (lambda (b) (= (ldb (byte 48 0) (%ntfs-u64 (%ntfs-blob-value b) 0)) parent))
                                           (%ntfs-fn-blobs fs n))))
                 (%ntfs-change-index fs parent (list n)
                                     (mapcar (lambda (b) (list (%ntfs-reference-of fs n) (%ntfs-key-for fs n b time))) names)
                                     time)))
             (multiple-value-bind (n sequence) (%ntfs-allocate-record fs)
               (let* ((v (%ntfs-empty-record fs n sequence))
                      (fn (%ntfs-resident-blob #x30 "" (%ntfs-fn-value (%ntfs-reference-of fs parent) name
                                                                       %+ntfs-posix-namespace+ time 0 0 #x20)
                                               :indexed t))
                      (si (%ntfs-resident-blob #x10 "" (%ntfs-si-value time #x20 (%ntfs-security-id fs parent)))))
                 (%ntfs-set-u16 v #x12 1)
                 (%ntfs-set-u16 v #x16 1)
                 (%ntfs-place-data fs n v (list (%ntfs-new-blob si) (%ntfs-new-blob fn)) octets)
                 (%ntfs-change-index fs parent '() (list (list (%ntfs-reference n sequence) (%ntfs-key-for fs n fn time)))
                                     time))))
         t)))))

(defun ntfs-make-directory (fs rest)
  "Makes the directory REST in its existing parent, unless there is one; T."
  (%ntfs-change
   fs
   (lambda ()
     (block make
     (multiple-value-bind (parent name) (%ntfs-parent-and-name fs (string-right-trim "/" rest))
       (%ntfs-check-name name)
       (let ((existing (%ntfs-lookup fs parent name)))
         (when existing
           (unless (%ntfs-directory-record-p fs (ldb (byte 48 0) existing)) (%ntfs-error "~A is a file" rest))
           (return-from make t)))
       (multiple-value-bind (n sequence) (%ntfs-allocate-record fs)
         (let* ((time (%ntfs-now)) (size (%nv-index-bytes fs)) (cb (%nv-cluster-bytes fs))
                (head (%ntfs-octets 16))
                (v (%ntfs-empty-record fs n sequence))
                (fn (%ntfs-resident-blob #x30 "" (%ntfs-fn-value (%ntfs-reference-of fs parent) name
                                                                 %+ntfs-posix-namespace+ time 0 0 #x10000000)
                                         :indexed t)))
           (%ntfs-set-u32 head 0 #x30) (%ntfs-set-u32 head 4 1) (%ntfs-set-u32 head 8 size)
           (setf (aref head 12) (if (>= size cb) (floor size cb) (floor size 512)))
           (%ntfs-set-u16 v #x12 1)
           (%ntfs-set-u16 v #x16 3)
           (%ntfs-rewrite-record fs n v (list (%ntfs-new-blob (%ntfs-resident-blob #x10 "" (%ntfs-si-value time 0 (%ntfs-security-id fs parent))))
                                              (%ntfs-new-blob fn)
                                              (%ntfs-new-blob (%ntfs-resident-blob #x90 "$I30" (%ntfs-root-value head '() nil #'identity)))))
           (%ntfs-change-index fs parent '() (list (list (%ntfs-reference n sequence) (%ntfs-key-for fs n fn time))) time)
           t)))))))

(defun %ntfs-free-file (fs n)
  "Frees file N: the clusters of all its attributes, its extension records, then its base record."
  (let* ((v (%ntfs-record fs n))
         (list (find-if (lambda (b) (= (%ntfs-blob-type b) #x20)) (%ntfs-blobs v)))
         (extensions '()))
    (dolist (a (%ntfs-attributes fs n))
      (unless (%ntfs-attr-resident-p a)
        (%ntfs-free-runs fs (coerce (%ntfs-attr-runs a) 'list))))
    (when list
      (let ((entries (%ntfs-attr-octets fs (%ntfs-blob-attr list))) (i 0))
        (unless (%ntfs-blob-resident-p list) (%ntfs-free-runs fs (%ntfs-blob-runs list)))
        (loop while (< (+ i 26) (length entries))
              do (let ((length (%ntfs-u16 entries (+ i 4))) (r (%ntfs-u48 entries (+ i 16))))
                   (when (zerop length) (return))
                   (unless (or (= r n) (member r extensions)) (push r extensions))
                   (setq i (+ i length))))))
    (dolist (r extensions) (%ntfs-free-record fs r))
    (%ntfs-free-record fs n)))

(defun %ntfs-delete (fs rest directory-wanted)
  (%ntfs-change
   fs
   (lambda ()
     (block deleting
     (multiple-value-bind (parent name) (%ntfs-parent-and-name fs (string-right-trim "/" rest))
       (let ((reference (%ntfs-lookup fs parent name)))
         (unless reference (return-from deleting nil))
         (let ((n (ldb (byte 48 0) reference)))
           (unless (eq (and (%ntfs-directory-record-p fs n) t) (and directory-wanted t)) (return-from deleting nil))
           (when (< n 24) (%ntfs-error "~A is a file of the file system" rest))
           (when (and directory-wanted (%ntfs-index-items fs n)) (%ntfs-error "the directory ~A is not empty" rest))
           (let ((parents (remove-duplicates (mapcar (lambda (b) (ldb (byte 48 0) (%ntfs-u64 (%ntfs-blob-value b) 0)))
                                                     (%ntfs-fn-blobs fs n)))))
             (%ntfs-free-file fs n)
             (dolist (p (adjoin parent parents)) (%ntfs-change-index fs p (list n)))
             t))))))))

(defun ntfs-delete (fs rest) "Deletes the file REST: T, or NIL when there is none." (%ntfs-delete fs rest nil))
(defun ntfs-delete-directory (fs rest)
  "Deletes the empty directory REST: T, or NIL when there is none."
  (%ntfs-delete fs rest t))

(defun %ntfs-inside-p (fs n directory)
  "True if directory N is DIRECTORY or holds it, at any depth."
  (loop for d = directory then (let ((fn (first (%ntfs-fn-blobs fs d))))
                                 (and fn (ldb (byte 48 0) (%ntfs-u64 (%ntfs-blob-value fn) 0))))
        repeat 64
        while d
        do (when (= d n) (return t))
           (when (= d 5) (return nil))))

(defun ntfs-rename (fs rest new-rest)
  "Moves the file or directory REST to NEW-REST, replacing a file there; T."
  (%ntfs-change
   fs
   (lambda ()
     (multiple-value-bind (from name) (%ntfs-parent-and-name fs (string-right-trim "/" rest))
       (multiple-value-bind (to new-name) (%ntfs-parent-and-name fs (string-right-trim "/" new-rest))
         (%ntfs-check-name new-name)
         (let ((reference (or (%ntfs-lookup fs from name)
                              (%ntfs-error "no file ~A" rest))))
           (let* ((n (ldb (byte 48 0) reference))
                  (directory-p (%ntfs-directory-record-p fs n))
                  (target (%ntfs-lookup fs to new-name)))
             (when (< n 24) (%ntfs-error "~A is a file of the file system" rest))
             (when (and directory-p (%ntfs-inside-p fs n to)) (%ntfs-error "~A would be inside itself" new-rest))
             (when (and target (/= (ldb (byte 48 0) target) n))
               (when (%ntfs-directory-record-p fs (ldb (byte 48 0) target)) (%ntfs-error "~A is a directory" new-rest))
               (%ntfs-free-file fs (ldb (byte 48 0) target))
               (%ntfs-change-index fs to (list (ldb (byte 48 0) target))))
             (let* ((v (%ntfs-record fs n)) (blobs (%ntfs-blobs v)) (time (%ntfs-now)))
               (when (find-if (lambda (b) (= (%ntfs-blob-type b) #x20)) blobs)
                 (%ntfs-error "~A has an attribute list: DJOS does not change such files" rest))
               (let* ((old (remove-if-not (lambda (b) (and (= (%ntfs-blob-type b) #x30)
                                                           (= (ldb (byte 48 0) (%ntfs-u64 (%ntfs-blob-value b) 0)) from)))
                                          blobs))
                      (kept (remove-if (lambda (b) (member b old)) blobs))
                      (attributes (if old (%ntfs-u32 (%ntfs-blob-value (first old)) #x38) (if directory-p #x10000000 #x20)))
                      (fn (%ntfs-resident-blob #x30 "" (%ntfs-fn-value (%ntfs-reference-of fs to) new-name
                                                                       %+ntfs-posix-namespace+ time 0 0 attributes)
                                               :indexed t))
                      (links (+ 1 (count-if (lambda (b) (and (= (%ntfs-blob-type b) #x30)
                                                             (/= (aref (%ntfs-blob-value b) #x41) 2)))
                                            kept)))
                      (out (copy-seq v)))
                 (%ntfs-set-u16 out #x12 links)
                 (%ntfs-rewrite-record fs n out (append (%ntfs-update-si kept time) (list (%ntfs-new-blob fn))))
                 (let ((add (list (list (%ntfs-reference-of fs n) (%ntfs-key-for fs n fn time)))))
                   (if (= from to)
                       (%ntfs-change-index fs to (list n) add time)
                       (progn (%ntfs-change-index fs from (list n) '() time)
                              (%ntfs-change-index fs to '() add time))))))))))
     t)))
