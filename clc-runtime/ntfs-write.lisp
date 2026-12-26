;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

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

;;; ---- octets

(defun ntfs-align8 (n)
  "Round N up to the next multiple of eight, leaving aligned values unchanged."
  (* 8 (ceiling n 8)))

(defun ntfs-filetime (universal-time)
  "Convert UNIVERSAL-TIME in seconds since 1900 to 100-nanosecond intervals since 1601."
  (* (+ universal-time 9435484800) 10000000))
(defun ntfs-now ()
  "Return the current universal time in NTFS FILETIME units, with one-second resolution."
  (ntfs-filetime (get-universal-time)))

(defun ntfs-reference (record sequence)
  "Combine a 48-bit MFT record number and its sequence number into a file reference."
  (+ record (ash sequence 48)))

(defun ntfs-utf16-octets (string)
  "Encode STRING as UTF-16LE octets without appending a terminator."
  (let* ((units (ntfs-units string)) (v (zero-octets (* 2 (length units)))))
    (let ((i 0))
      (dolist (u units) (put-u16 v i u) (setq i (+ i 2))))
    v))

;;; ---- the device

(defun ntfs-write-bytes (fs sector octets)
  "Write OCTETS starting at SECTOR through FS's callback, signaling NTFS-ERROR if none is
installed."
  (unless (ntfs-volume/write fs) (signal-ntfs-error "the volume is read-only"))
  (funcall (ntfs-volume/write fs) sector octets))

(defun ntfs-attr-write (fs a offset octets)
  "Writes OCTETS (whole sectors) into the non-resident attribute A from byte OFFSET (512-aligned),
through its runs; every cluster written must be allocated."
  (let ((cb (ntfs-volume/cluster-bytes fs)) (done 0) (n (length octets)))
    (do () ((>= done n))
      (let* ((at (+ offset done)) (within (mod at cb)))
        (multiple-value-bind (lcn run) (ntfs-lcn-at a (floor at cb))
          (unless lcn (signal-ntfs-error "a write reached an unallocated cluster"))
          (let ((k (min (- n done) (- (* (min run 64) cb) within))))
            (ntfs-write-bytes fs (+ (* lcn (floor cb 512)) (floor within 512))
                               (if (and (zerop done) (= k n)) octets (subseq octets done (+ done k))))
            (setq done (+ done k))))))))

(defun ntfs-unfix (v size)
  "A copy of the multi-sector record V (SIZE bytes, fixups applied) for the disk, with its update
sequence number incremented (in V too) and the last two bytes of each 512-byte stride stood in for."
  (let* ((usa (u16 v 4)) (count (u16 v 6))
         (usn (let ((u (+ (u16 v usa) 1))) (if (or (= u #x10000) (= u #xFFFF)) 1 u)))
         (disk (subseq v 0 size)))
    (put-u16 v usa usn)
    (put-u16 disk usa usn)
    (do ((k 1 (+ k 1))) ((>= k count))
      (let ((end (- (* 512 k) 2)))
        (setf (aref disk (+ usa (* 2 k))) (aref v end) (aref disk (+ usa (* 2 k) 1)) (aref v (+ end 1)))
        (put-u16 disk end usn)))
    disk))

;;; ---- MFT records

(defun ntfs-mirror-attr (fs)
  "Find the unnamed $DATA attribute of $MFTMirr on FS."
  (ntfs-find (ntfs-attributes fs 1) #x80))

(defun ntfs-write-record (fs n v)
  "Writes V as MFT record N (and into $MFTMirr when the mirror holds N)."
  (let* ((size (ntfs-volume/record-bytes fs)) (disk (ntfs-unfix v size)))
    (ntfs-attr-write fs (ntfs-volume/mft fs) (* n size) disk)
    (when (< n 4)
      (let ((mirror (ntfs-mirror-attr fs)))
        (when (and mirror (< (* n size) (ntfs-attr/data-size mirror)))
          (ntfs-attr-write fs mirror (* n size) disk))))
    (setf (gethash n (ntfs-volume/records fs)) v)))

(defun ntfs-raw-record (fs n)
  "MFT record N as it is, fixups applied when it has them, in use or not; NIL when it is no record."
  (let* ((size (ntfs-volume/record-bytes fs))
         (v (ntfs-read-range fs (ntfs-volume/mft fs) (* n size) size)))
    (and (ntfs-magic? v 0 "FILE")
         (handler-case (ntfs-fixup v 0 size "FILE") (ntfs-error () nil)))))

(defun ntfs-sequence (v)
  "Read the file reference sequence number from MFT record bytes V."
  (u16 v #x10))

(defun ntfs-reference-of (fs n)
  "Return a file reference pairing N with its current MFT sequence number on FS."
  (ntfs-reference n (ntfs-sequence (ntfs-record fs n))))

;;; attributes as octet vectors ("blobs"), each a whole attribute record

(defun ntfs-blobs (v)
  "The attributes of record V as fresh octet vectors, in order."
  (let ((i (u16 v #x14)) (blobs '()))
    (do () ((or (> (+ i 8) (length v)) (= (little-endian-u32 v i) #xFFFFFFFF)) (nreverse blobs))
      (let ((length (little-endian-u32 v (+ i 4))))
        (when (or (< length 24) (> (+ i length) (length v))) (signal-ntfs-error "bad attribute length ~D" length))
        (push (subseq v i (+ i length)) blobs)
        (setq i (+ i length))))))

(defun ntfs-blob-type (b)
  "Read the 32-bit NTFS attribute type from blob B."
  (little-endian-u32 b 0))
(defun ntfs-blob-name (b)
  "Decode blob B's attribute name, returning the empty string for an unnamed attribute."
  (let ((n (aref b 9))) (if (zerop n) "" (ntfs-utf16 b (u16 b 10) n))))
(defun ntfs-blob-resident? (b)
  "Test whether blob B's attribute header marks its value as resident."
  (zerop (aref b 8)))
(defun ntfs-blob-value (b)
  "Copy the inline value bytes out of resident attribute blob B."
  (let ((o (u16 b 20))) (subseq b o (+ o (little-endian-u32 b 16)))))
(defun ntfs-blob-is (b type &optional (name ""))
  "Test blob B for attribute TYPE and exact NAME, defaulting to an unnamed attribute."
  (and (= (ntfs-blob-type b) type) (string= (ntfs-blob-name b) name)))
(defun ntfs-blob-attr (b)
  "The reader's attribute for blob B."
  (ntfs-merge (ntfs-record-attributes (let ((v (zero-octets (+ (length b) 8))))
                                     (replace v b)
                                     (put-u32 v (length b) #xFFFFFFFF)
                                     ;; a record whose first attribute is at 0: put B at the header's offset
                                     (let ((r (zero-octets (+ (length v) #x38))))
                                       (put-u16 r #x14 #x38)
                                       (replace r v :start1 #x38)
                                       r)))))

(defun ntfs-name-blob-part (name)
  "Return the UTF-16LE name field for an attribute, empty for an unnamed stream."
  (if (string= name "") (zero-octets 0) (ntfs-utf16-octets name)))

(defun ntfs-resident-blob (type name value &key (flags 0) indexed)
  "Build an eight-byte-aligned resident attribute with the given TYPE, NAME, VALUE, FLAGS and
indexed flag."
  (let* ((nm (ntfs-name-blob-part name))
         (value-offset (ntfs-align8 (+ #x18 (length nm))))
         (b (zero-octets (ntfs-align8 (+ value-offset (length value))))))
    (put-u32 b 0 type) (put-u32 b 4 (length b))
    (setf (aref b 9) (floor (length nm) 2)) (put-u16 b 10 #x18) (put-u16 b 12 flags)
    (put-u32 b 16 (length value)) (put-u16 b 20 value-offset) (setf (aref b 22) (if indexed 1 0))
    (replace b nm :start1 #x18) (replace b value :start1 value-offset)
    b))

(defun ntfs-signed-size (x)
  "The fewest bytes that hold X as a two's complement integer."
  (do ((n 1 (+ n 1))) ((< (- (ash 1 (- (* 8 n) 1))) (+ x 1) (+ (ash 1 (- (* 8 n) 1)) 1)) n)))

(defun ntfs-encode-runs (runs)
  "The runlist of RUNS, a list of (vcn count lcn) with LCN NIL for a sparse run."
  (let ((out '()) (previous 0))
    (dolist (r runs)
      (destructuring-bind (vcn count lcn) r
        (declare (ignore vcn))
        (let* ((ls (ntfs-signed-size count))
               (delta (and lcn (- lcn previous)))
               (os (if lcn (ntfs-signed-size delta) 0)))
          (push (+ ls (ash os 4)) out)
          (dotimes (k ls) (push (ldb (byte 8 (* 8 k)) count) out))
          (dotimes (k os) (push (ldb (byte 8 (* 8 k)) delta) out))
          (when lcn (setq previous lcn)))))
    (push 0 out)
    (coerce (nreverse out) '(vector (unsigned-byte 8)))))

(defun ntfs-nonresident-blob (type name runs data-size &key (flags 0) (initialized data-size) cluster-bytes)
  "A non-resident attribute over RUNS (from VCN 0) holding DATA-SIZE bytes."
  (let* ((nm (ntfs-name-blob-part name))
         (encoded (ntfs-encode-runs runs))
         (runs-offset (ntfs-align8 (+ #x40 (length nm))))
         (clusters (fold-left (lambda (sum r) (+ sum (second r))) 0 runs))
         (b (zero-octets (ntfs-align8 (+ runs-offset (length encoded))))))
    (put-u32 b 0 type) (put-u32 b 4 (length b)) (setf (aref b 8) 1)
    (setf (aref b 9) (floor (length nm) 2)) (put-u16 b 10 #x40) (put-u16 b 12 flags)
    (put-u64 b #x10 0) (put-u64 b #x18 (- clusters 1)) (put-u16 b #x20 runs-offset)
    (put-u64 b #x28 (* clusters cluster-bytes)) (put-u64 b #x30 data-size) (put-u64 b #x38 initialized)
    (replace b nm :start1 #x40) (replace b encoded :start1 runs-offset)
    b))

(defun ntfs-blob-runs (b)
  "The runs of the non-resident blob B, a list of (vcn count lcn)."
  (ntfs-decode-runs b (u16 b #x20) (u64 b #x10)))

(defun ntfs-blob-before? (fs a b)
  "True if attribute A goes before B in a record: by type, then by name (the unnamed first), upcased."
  (let ((ta (ntfs-blob-type a)) (tb (ntfs-blob-type b)))
    (if (/= ta tb)
        (< ta tb)
        (let next ((na (mapcar (lambda (u) (ntfs-upcase-unit fs u)) (ntfs-units (ntfs-blob-name a))))
                   (nb (mapcar (lambda (u) (ntfs-upcase-unit fs u)) (ntfs-units (ntfs-blob-name b)))))
          (cond ((null nb) nil)
                ((null na) t)
                ((< (first na) (first nb)) t)
                ((> (first na) (first nb)) nil)
                (t (next (rest na) (rest nb))))))))

(defun ntfs-build-record (fs v blobs)
  "Record V with its attributes replaced by BLOBS (sorted by type and name, kept in order otherwise; a blob
whose id is #xFFFF gets the next free one): fresh octets, or NIL when they do not fit."
  (let* ((size (ntfs-volume/record-bytes fs)) (start (u16 v #x14))
         (out (zero-octets size))
         (next-id (u16 v #x28))
         (blobs (stable-sort (copy-list blobs) (lambda (a b) (ntfs-blob-before? fs a b))))
         (end (+ start (fold-left (lambda (sum b) (+ sum (length b))) 0 blobs))))
    (when (> (+ end 8) size) (return-from ntfs-build-record nil))
    (replace out v :end2 start)
    (let ((i start))
      (dolist (b blobs)
        (replace out b :start1 i)
        (when (= (u16 b 14) #xFFFF)
          (put-u16 out (+ i 14) next-id)
          (setq next-id (+ next-id 1)))
        (setq i (+ i (length b)))))
    (put-u32 out end #xFFFFFFFF)
    (put-u32 out #x18 (+ end 8))
    (put-u16 out #x28 next-id)
    out))

(defun ntfs-new-blob (b) "B, to be given a fresh attribute id." (put-u16 b 14 #xFFFF) b)

(defun ntfs-rewrite-record (fs n v blobs)
  "Writes record N as V with the attributes BLOBS; an error when they do not fit."
  (let ((out (or (ntfs-build-record fs v blobs)
                 (signal-ntfs-error "no room in MFT record ~D (DJOS makes no extension records)" n))))
    (ntfs-write-record fs n out)
    out))

;;; ---- clusters ($Bitmap)

(defun ntfs-total-clusters (fs)
  "Return the number of complete clusters covered by FS's sector count."
  (floor (* 512 (ntfs-volume/sectors fs)) (ntfs-volume/cluster-bytes fs)))

(defun ntfs-bitmap-attr (fs)
  "Find and cache the unnamed $DATA attribute of $Bitmap, or signal NTFS-ERROR if absent."
  (or (ntfs-volume/bitmap fs)
      (setf (ntfs-volume/bitmap fs) (or (ntfs-find (ntfs-attributes fs 6) #x80) (signal-ntfs-error "no $Bitmap")))))

(defun ntfs-bitmap-block (fs k)
  "Return cached cluster-sized block K of $Bitmap, reading it on first use."
  (let ((cb (ntfs-volume/cluster-bytes fs)))
    (or (gethash k (ntfs-volume/bitmap-blocks fs))
        (setf (gethash k (ntfs-volume/bitmap-blocks fs)) (ntfs-read-range fs (ntfs-bitmap-attr fs) (* k cb) cb)))))

(defun ntfs-cluster-used? (fs lcn)
  "Test logical cluster LCN's allocation bit in FS's cached $Bitmap."
  (let ((bits (* 8 (ntfs-volume/cluster-bytes fs))))
    (logbitp (mod lcn 8) (aref (ntfs-bitmap-block fs (floor lcn bits)) (floor (mod lcn bits) 8)))))

(defun ntfs-mark-clusters (fs lcn count used)
  "Set or clear COUNT allocation bits from LCN according to USED and queue affected bitmap blocks
for writeback."
  (let ((bits (* 8 (ntfs-volume/cluster-bytes fs))))
    (do ((c lcn (+ c 1))) ((>= c (+ lcn count)))
      (let* ((k (floor c bits)) (block (ntfs-bitmap-block fs k)) (i (floor (mod c bits) 8)))
        (setf (aref block i) (if used (logior (aref block i) (ash 1 (mod c 8)))
                                 (logand (aref block i) (lognot (ash 1 (mod c 8))))))
        (setf (ntfs-volume/dirty-bitmap fs) (adjoin k (ntfs-volume/dirty-bitmap fs)))))))

(defun ntfs-allocate (fs count &optional hint)
  "COUNT free clusters, marked used: a list of (lcn count) runs, the first from HINT when it is free."
  (let ((total (ntfs-total-clusters fs)) (runs '()) (need count)
        (lcn (if (and hint (< hint (ntfs-total-clusters fs))) hint (ntfs-volume/next-lcn fs))) (scanned 0))
    (do () ((not (and (plusp need) (< scanned total))))
      (when (>= lcn total) (setq lcn 0))
      (cond ((and (zerop (mod lcn 8)) (<= (+ lcn 8) total)
                  (= (aref (ntfs-bitmap-block fs (floor lcn (* 8 (ntfs-volume/cluster-bytes fs))))
                           (floor (mod lcn (* 8 (ntfs-volume/cluster-bytes fs))) 8))
                     255))
             (setq lcn (+ lcn 8) scanned (+ scanned 8)))
            ((ntfs-cluster-used? fs lcn) (setq lcn (+ lcn 1) scanned (+ scanned 1)))
            (t (let ((start lcn))
                 (do () ((not (and (plusp need) (< lcn total) (not (ntfs-cluster-used? fs lcn)))))
                   (setq lcn (+ lcn 1) need (- need 1) scanned (+ scanned 1)))
                 (ntfs-mark-clusters fs start (- lcn start) t)
                 (push (list start (- lcn start)) runs)))))
    (when (plusp need)
      (dolist (r runs) (ntfs-mark-clusters fs (first r) (second r) nil))
      (signal-ntfs-error "the volume is full"))
    (setf (ntfs-volume/next-lcn fs) lcn)
    (nreverse runs)))

(defun ntfs-free-runs (fs runs)
  "Frees the clusters of RUNS, (vcn count lcn) lists."
  (dolist (r runs)
    (when (third r) (ntfs-mark-clusters fs (third r) (second r) nil))))

(defun ntfs-vcn-runs (lcn-runs &optional (vcn 0))
  "(lcn count) runs as (vcn count lcn) ones from VCN."
  (mapcar (lambda (r) (prog1 (list vcn (second r) (first r)) (setq vcn (+ vcn (second r))))) lcn-runs))

(defun ntfs-write-clusters (fs runs octets)
  "Writes OCTETS into the clusters of RUNS, (vcn count lcn) lists, the last cluster padded with zeros."
  (let* ((cb (ntfs-volume/cluster-bytes fs))
         (a (make-ntfs-attr :runs (coerce runs 'vector))))
    (dolist (r runs)
      (let* ((start (* (first r) cb)) (end (min (length octets) (+ start (* (second r) cb)))))
        (when (< start end)
          (let ((chunk (zero-octets (* cb (ceiling (- end start) cb)))))
            (replace chunk octets :start2 start :end2 end)
            (ntfs-attr-write fs a start chunk)))))))

;;; ---- records ($MFT's $BITMAP)

(defun ntfs-mft-bitmap-blob (fs)
  "Return the unnamed $BITMAP blob from the first $MFT record, signaling NTFS-ERROR if missing."
  (or (find-if (lambda (b) (ntfs-blob-is b #xB0)) (ntfs-blobs (ntfs-record fs 0)))
      (signal-ntfs-error "the $MFT has no $BITMAP in its first record")))

(defun ntfs-mft-bitmap (fs)
  "Return the cached MFT record allocation bitmap, reading its contents on first use."
  (or (ntfs-volume/mft-bitmap fs)
      (setf (ntfs-volume/mft-bitmap fs) (ntfs-attr-octets fs (ntfs-blob-attr (ntfs-mft-bitmap-blob fs))))))

(defun ntfs-mark-record (fs n used)
  "Mark MFT record N used or free in the cached bitmap and flag it for writeback, rejecting
out-of-range records."
  (let ((bits (ntfs-mft-bitmap fs)))
    (when (>= (floor n 8) (length bits)) (signal-ntfs-error "record ~D is beyond the $MFT's $BITMAP" n))
    (setf (aref bits (floor n 8)) (if used (logior (aref bits (floor n 8)) (ash 1 (mod n 8)))
                                      (logand (aref bits (floor n 8)) (lognot (ash 1 (mod n 8))))))
    (setf (ntfs-volume/mft-bitmap-dirty fs) t)))

(defun ntfs-record-free? (fs n)
  "Return true if record N is covered by the MFT bitmap and its allocation bit is clear."
  (let ((bits (ntfs-mft-bitmap fs)))
    (and (< (floor n 8) (length bits)) (not (logbitp (mod n 8) (aref bits (floor n 8)))))))

(defun ntfs-empty-record (fs n sequence)
  "A record N not in use, of SEQUENCE."
  (let ((v (zero-octets (ntfs-volume/record-bytes fs))))
    (replace v (map 'vector #'char-code "FILE"))
    (put-u16 v 4 #x30) (put-u16 v 6 (+ 1 (floor (length v) 512)))
    (put-u16 v #x10 sequence) (put-u16 v #x14 #x38)
    (put-u32 v #x18 #x40) (put-u32 v #x1C (length v)) (put-u32 v #x2C n)
    (put-u32 v #x38 #xFFFFFFFF)
    v))

(defun ntfs-grow-mft (fs)
  "Adds 64 records to the $MFT, from clusters after its last run when they are free."
  (let* ((v (ntfs-record fs 0)) (blobs (ntfs-blobs v))
         (data (or (find-if (lambda (b) (ntfs-blob-is b #x80)) blobs) (signal-ntfs-error "the $MFT has no $DATA")))
         (cb (ntfs-volume/cluster-bytes fs)) (size (ntfs-volume/record-bytes fs)))
    (when (find-if (lambda (b) (= (ntfs-blob-type b) #x20)) blobs)
      (signal-ntfs-error "the $MFT has an attribute list: DJOS does not grow it"))
    (let* ((runs (ntfs-blob-runs data))
           (records (floor (u64 data #x30) size))
           (count (ceiling (* 64 size) cb))
           (last (car (last runs)))
           (new (ntfs-allocate fs count (and (third last) (+ (third last) (second last)))))
           (clusters (fold-left (lambda (sum r) (+ sum (second r))) 0 runs))
           (more (ntfs-vcn-runs new clusters))
           (all (append runs more))
           (added (floor (* count cb) size)))
      (when (> (ceiling (+ records added) 8) (length (ntfs-mft-bitmap fs)))
        (signal-ntfs-error "the $MFT's $BITMAP has no room for more records"))
      ;; the new records, formatted, before the $MFT says it has them
      (let ((octets (zero-octets (* count cb))))
        (dotimes (k added)
          (replace octets (ntfs-unfix (ntfs-empty-record fs (+ records k) 1) size) :start1 (* k size)))
        (ntfs-write-clusters fs (ntfs-vcn-runs new 0) octets))
      ;; merge a new run that continues the last one
      (let ((joined (if (and (third last) (= (third (first more)) (+ (third last) (second last))))
                        (append (butlast runs) (list (list (first last) (+ (second last) (second (first more))) (third last)))
                                (rest more))
                        all))
            (bytes (* (+ clusters count) cb)))
        (let ((blob (ntfs-nonresident-blob #x80 "" joined bytes :cluster-bytes cb)))
          (put-u16 blob 14 (u16 data 14))
          (ntfs-rewrite-record fs 0 v (substitute blob data blobs))
          (setf (ntfs-volume/mft fs) (ntfs-blob-attr blob)))))))

(defun ntfs-allocate-record (fs)
  "A free MFT record from 24 on, marked used: its number and the sequence number it gets."
  (do () (nil)
    (let ((records (floor (ntfs-attr/data-size (ntfs-volume/mft fs)) (ntfs-volume/record-bytes fs))))
      (do ((n 24 (+ n 1))) ((>= n records))
        (when (ntfs-record-free? fs n)
          (let ((old (ntfs-raw-record fs n)))
            (unless (and old (logtest (u16 old #x16) 1))   ; in use after all: leave it
              (ntfs-mark-record fs n t)
              (return-from ntfs-allocate-record
                (values n (let ((s (if old (ntfs-sequence old) 0))) (if (zerop s) 1 s))))))))
      (ntfs-grow-mft fs))))

(defun ntfs-free-record (fs n)
  "Marks record N not in use (its sequence number incremented) and free."
  (let ((v (copy-seq (ntfs-raw-record fs n))))
    (put-u16 v #x16 0)
    (put-u16 v #x10 (let ((s (+ (ntfs-sequence v) 1))) (if (> s #xFFFF) 1 s)))
    (ntfs-write-record fs n v)
    (remhash n (ntfs-volume/records fs))
    (ntfs-mark-record fs n nil)))

;;; ---- writing the bitmaps back

(defun ntfs-commit (fs)
  "Writes the changed parts of $Bitmap and of the $MFT's $BITMAP, then flushes."
  (let ((cb (ntfs-volume/cluster-bytes fs)))
    (dolist (k (sort (copy-list (ntfs-volume/dirty-bitmap fs)) #'<))
      (ntfs-attr-write fs (ntfs-bitmap-attr fs) (* k cb) (gethash k (ntfs-volume/bitmap-blocks fs))))
    (setf (ntfs-volume/dirty-bitmap fs) '()))
  (when (ntfs-volume/mft-bitmap-dirty fs)
    (let* ((v (ntfs-record fs 0)) (blobs (ntfs-blobs v)) (blob (ntfs-mft-bitmap-blob fs))
           (bits (ntfs-volume/mft-bitmap fs)))
      (if (ntfs-blob-resident? blob)
          (let ((new (copy-seq blob)))
            (replace new bits :start1 (u16 blob 20) :end2 (little-endian-u32 blob 16))
            (ntfs-rewrite-record fs 0 v (substitute new blob blobs :test #'equalp)))
          (let ((a (ntfs-blob-attr blob)))
            (ntfs-attr-write fs a 0 (let ((out (zero-octets (* 512 (ceiling (length bits) 512)))))
                                       (replace out bits)
                                       out)))))
    (setf (ntfs-volume/mft-bitmap-dirty fs) nil))
  (when (ntfs-volume/flush fs) (funcall (ntfs-volume/flush fs))))

(defun ntfs-forget (fs)
  "Drops what the volume caches, after a change failed part of the way."
  (clrhash (ntfs-volume/records fs)) (clrhash (ntfs-volume/bitmap-blocks fs))
  (setf (ntfs-volume/dirty-bitmap fs) '() (ntfs-volume/mft-bitmap fs) nil (ntfs-volume/mft-bitmap-dirty fs) nil (ntfs-volume/bitmap fs) nil))

;;; ---- the session: $LogFile and the dirty flag

(defun ntfs-log-clean? (fs)
  "True if the newer restart area of the $LogFile says Windows left the volume clean."
  (let* ((log (ntfs-find (ntfs-attributes fs 2) #x80))
         (pages (mapcan (lambda (o)
                          (let ((v (ntfs-read-range fs log o 4096)))
                            (when (ntfs-magic? v 0 "RSTR")
                              (let ((area (u16 v 24)))
                                (list (cons (u64 v area) (logtest (u16 v (+ area 14)) 2)))))))
                        '(0 4096))))
    (or (null pages)                    ; emptied (all #xFF), as ntfs-3g leaves it
        (cdr (first (sort pages #'> :key #'car))))))

(defun ntfs-log-empty? (fs)
  "Test whether the first sector of $LogFile consists entirely of #xFF bytes."
  (let ((v (ntfs-read-range fs (ntfs-find (ntfs-attributes fs 2) #x80) 0 512)))
    (every (lambda (x) (= x 255)) v)))

(defun ntfs-write-problem (fs)
  "Why the volume cannot be changed, a string, or NIL when it can."
  (cond ((null (ntfs-volume/write fs)) "opened read-only")
        ((ntfs-volume/changing fs) nil)
        ((not (member (ntfs-volume/version fs) '("3.0" "3.1") :test #'equal)) (format nil "NTFS ~A" (ntfs-volume/version fs)))
        ((ntfs-volume/dirty fs) "the volume is dirty: run chkdsk on it")
        ((not (or (ntfs-log-empty? fs) (ntfs-log-clean? fs)))
         "Windows did not shut it down cleanly (or hibernates it: Fast Startup)")))

(defun ntfs-set-volume-dirty (fs dirty)
  "Rewrite the $Volume record with the dirty bit set or cleared according to DIRTY."
  (let* ((v (copy-seq (ntfs-record fs 3))) (blobs (ntfs-blobs v))
         (info (or (find-if (lambda (b) (ntfs-blob-is b #x70)) blobs) (signal-ntfs-error "no $VOLUME_INFORMATION")))
         (new (copy-seq info))
         (o (+ (u16 info 20) 10)))
    (put-u16 new o (if dirty (logior (u16 info o) 1) (logand (u16 info o) (lognot 1))))
    (ntfs-rewrite-record fs 3 v (substitute new info blobs))))

(defun ntfs-begin-changes (fs)
  "On the first change, check write eligibility, mark FS dirty and flush if supported before
starting the session."
  (unless (ntfs-volume/changing fs)
    (let ((problem (ntfs-write-problem fs)))
      (when problem (signal-ntfs-error "the volume cannot be changed: ~A" problem)))
    (ntfs-set-volume-dirty fs t)
    (when (ntfs-volume/flush fs) (funcall (ntfs-volume/flush fs)))
    (setf (ntfs-volume/changing fs) t)))

(defun ntfs-close (fs)
  "Ends the session of changes, if one began: everything written, the dirty flag cleared."
  (when (ntfs-volume/changing fs)
    (ntfs-commit fs)
    (ntfs-set-volume-dirty fs nil)
    (when (ntfs-volume/flush fs) (funcall (ntfs-volume/flush fs)))
    (setf (ntfs-volume/changing fs) nil))
  t)

(defun ntfs-change (fs function)
  "Calls FUNCTION as one change of the volume, then writes the bitmaps back; when it fails, the
caches are dropped (what reached the disk stays: the volume is marked dirty)."
  (ntfs-begin-changes fs)
  (let ((done nil))
    (unwind-protect
         (multiple-value-prog1 (funcall function)
           (ntfs-commit fs)
           (setq done t))
      (unless done (ntfs-forget fs)))))

;;; ---- $STANDARD_INFORMATION and $FILE_NAME

(defun ntfs-si-value (time attributes security-id)
  "Build a $STANDARD_INFORMATION value with all four timestamps set to TIME and the given
attributes and security ID."
  (let ((v (zero-octets 72)))
    (dolist (o '(0 8 16 24)) (put-u64 v o time))
    (put-u32 v 32 attributes)
    (put-u32 v 52 security-id)
    v))

(defun ntfs-fn-value (parent-reference name namespace time allocated size attributes)
  "Build a $FILE_NAME value with parent reference, metadata and namespace, rejecting names longer
than 255 UTF-16 units."
  (let* ((nm (ntfs-utf16-octets name)) (v (zero-octets (+ #x42 (length nm)))))
    (when (> (length nm) 510) (signal-ntfs-error "the name ~A is too long" name))
    (put-u64 v 0 parent-reference)
    (dolist (o '(8 16 24 32)) (put-u64 v o time))
    (put-u64 v #x28 allocated) (put-u64 v #x30 size) (put-u32 v #x38 attributes)
    (setf (aref v #x40) (floor (length nm) 2) (aref v #x41) namespace)
    (replace v nm :start1 #x42)
    v))

(defconstant +ntfs-posix-namespace+ 0
  "The namespace of every name DJOS writes, as ntfs-3g's are: POSIX, which needs no DOS name beside
it (a Win32 name without one is an error to chkdsk on a volume that makes 8.3 names).")

(defun ntfs-check-name (name)
  "Reject empty names, dot entries and names containing a slash or null character."
  (when (or (zerop (length name)) (string= name ".") (string= name "..") (find #\/ name) (find (code-char 0) name))
    (signal-ntfs-error "~S is not a name" name)))

(defun ntfs-update-si (blobs time &optional (clear-attributes 0))
  "BLOBS with $STANDARD_INFORMATION's write, change and access times set to TIME and the file
attributes CLEAR-ATTRIBUTES cleared."
  (mapcar (lambda (b)
            (if (ntfs-blob-is b #x10)
                (let ((new (copy-seq b)) (o (u16 b 20)))
                  (dolist (k '(8 16 24)) (put-u64 new (+ o k) time))
                  (put-u32 new (+ o 32) (logand (little-endian-u32 b (+ o 32)) (lognot clear-attributes)))
                  new)
                b))
          blobs))

(defun ntfs-set-date (fs rest date)
  "Give the file REST the write time DATE (a universal time) in its $STANDARD_INFORMATION, its change time now,
as SetFileTime does on Windows, and the same times in its directory's index entries (which directory listings
read: Windows keeps them up to date), the directory's own times left: T."
  (ntfs-change
   fs
   (lambda ()
     (let ((n (or (ntfs-file-record fs rest) (signal-ntfs-error "no file ~A" rest))))
       (let* ((v (copy-seq (ntfs-record fs n))) (blobs (ntfs-blobs v))
              (si (or (find-if (lambda (b) (ntfs-blob-is b #x10)) blobs) (signal-ntfs-error "~A has no $STANDARD_INFORMATION" rest)))
              (new (copy-seq si))
              (o (u16 si 20)))
         (put-u64 new (+ o 8) (ntfs-filetime date))
         (put-u64 new (+ o 16) (ntfs-now))
         (ntfs-rewrite-record fs n v (substitute new si blobs))
         ;; the index entries under each name: $STANDARD_INFORMATION's four times, in the key from offset 8
         (multiple-value-bind (parent name) (ntfs-parent-and-name fs rest)
           (declare (ignore name))
           (let ((names (remove-if-not (lambda (b) (= (ldb (byte 48 0) (u64 (ntfs-blob-value b) 0)) parent))
                                       (ntfs-fn-blobs fs n))))
             (ntfs-change-index fs parent (list n)
                                (mapcar (lambda (b)
                                          (let ((key (ntfs-key-for fs n b 0)))
                                            (dolist (k '(0 8 16 24) key) (put-u64 key (+ 8 k) (u64 new (+ o k))))
                                            (list (ntfs-reference-of fs n) key)))
                                        names)
                                nil)))
         t)))))

(defun ntfs-security-id (fs n)
  "Read record N's security ID from $STANDARD_INFORMATION, or return zero when unavailable."
  (let ((si (find-if (lambda (b) (ntfs-blob-is b #x10)) (ntfs-blobs (ntfs-record fs n)))))
    (if (and si (>= (little-endian-u32 si 16) 56)) (little-endian-u32 si (+ (u16 si 20) 52)) 0)))

(defun ntfs-fn-blobs (fs n)
  "The $FILE_NAME blobs of the base record of file N."
  (remove-if-not (lambda (b) (= (ntfs-blob-type b) #x30)) (ntfs-blobs (ntfs-record fs n))))

;;; ---- directories: the whole $I30 index rebuilt

(defun ntfs-index-items (fs n)
  "The entries of directory N in index order: a list of (reference key-octets)."
  (let ((items '()))
    (ntfs-map-directory fs n (lambda (v key)
                                (push (list (u64 v (- key 16)) (subseq v key (+ key (u16 v (- key 6)))))
                                      items)))
    (nreverse items)))

(defun ntfs-collate (fs a b)
  "True if the $FILE_NAME key A collates before key B: by name, upcased, then as it is."
  (let ((la (aref a #x40)) (lb (aref b #x40)))
    (flet ((unit (v k) (u16 v (+ #x42 (* 2 k)))))
      (dotimes (k (min la lb))
        (let ((x (ntfs-upcase-unit fs (unit a k))) (y (ntfs-upcase-unit fs (unit b k))))
          (cond ((< x y) (return-from ntfs-collate t)) ((> x y) (return-from ntfs-collate nil)))))
      (when (/= la lb) (return-from ntfs-collate (< la lb)))
      (dotimes (k la)
        (let ((x (unit a k)) (y (unit b k)))
          (cond ((< x y) (return-from ntfs-collate t)) ((> x y) (return-from ntfs-collate nil)))))
      nil)))

(defun ntfs-entry-bytes (key child)
  "Return the aligned index entry size for KEY, including the child VCN when CHILD is present."
  (+ (ntfs-align8 (+ 16 (length key))) (if child 8 0)))

(defun ntfs-entries-bytes (items)
  "The bytes of the entries ITEMS, (reference key child) lists, without the last entry."
  (fold-left (lambda (sum item) (+ sum (ntfs-entry-bytes (second item) (third item)))) 0 items))

(defun ntfs-node-octets (items end-child vcn-of)
  "The entries of a node: ITEMS ((reference key child) lists, CHILD a node number or NIL), then the
last entry, pointing to END-CHILD."
  (let* ((size (+ (ntfs-entries-bytes items) (if end-child 24 16)))
         (out (zero-octets size)) (i 0))
    (dolist (item items)
      (destructuring-bind (reference key child) item
        (let ((length (ntfs-entry-bytes key child)))
          (put-u64 out i reference) (put-u16 out (+ i 8) length) (put-u16 out (+ i 10) (length key))
          (put-u32 out (+ i 12) (if child 1 0))
          (replace out key :start1 (+ i 16))
          (when child (put-u64 out (+ i length -8) (funcall vcn-of child)))
          (setq i (+ i length)))))
    (put-u16 out (+ i 8) (if end-child 24 16)) (put-u32 out (+ i 12) (if end-child 3 2))
    (when end-child (put-u64 out (+ i 16) (funcall vcn-of end-child)))
    out))

(defun ntfs-pack-level (items end-child capacity first-node)
  "Packs the entries ITEMS of one level into nodes of at most CAPACITY bytes of entries, numbered
from FIRST-NODE, an entry lifted to the level above between each two: the nodes, a list of (items
end-child), and the lifted entries, each pointing to the node before it."
  (let ((nodes '()) (lifted '()) (current '()) (used 0) (node first-node))
    (dolist (item items)
      (let ((size (ntfs-entry-bytes (second item) (third item)))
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

(defun ntfs-indx-block (fs node vcn vcn-of)
  "The INDX record of NODE, (items end-child), at VCN, fixups to be applied."
  (let* ((size (ntfs-volume/index-bytes fs)) (v (zero-octets size))
         (count (+ 1 (floor size 512)))
         (header #x18) (entries-at (ntfs-align8 (+ #x28 (* 2 count))))
         (entries (ntfs-node-octets (first node) (second node) vcn-of)))
    (when (> (+ entries-at (length entries)) size) (signal-ntfs-error "an index entry does not fit"))
    (replace v (map 'vector #'char-code "INDX"))
    (put-u16 v 4 #x28) (put-u16 v 6 count) (put-u64 v #x10 vcn)
    (put-u32 v header (- entries-at header))
    (put-u32 v (+ header 4) (+ (- entries-at header) (length entries)))
    (put-u32 v (+ header 8) (- size header))
    (put-u32 v (+ header 12) (if (or (second node) (some #'third (first node))) 1 0))
    (replace v entries :start1 entries-at)
    v))

(defun ntfs-root-value (root-head items end-child vcn-of)
  "Encode an $INDEX_ROOT value using ROOT-HEAD's first 16 bytes and the node entries with child
pointers mapped by VCN-OF."
  (let* ((entries (ntfs-node-octets items end-child vcn-of))
         (v (zero-octets (+ 32 (length entries)))))
    (replace v root-head :end2 16)
    (put-u32 v 16 16) (put-u32 v 20 (+ 16 (length entries))) (put-u32 v 24 (+ 16 (length entries)))
    (put-u32 v 28 (if end-child 1 0))
    (replace v entries :start1 32)
    v))

(defun ntfs-write-index (fs n items &optional time)
  "Rebuilds the $I30 index of directory N from ITEMS, (reference key) lists in any order, and sets
the directory's times to TIME."
  (let* ((v (ntfs-record fs n))
         (blobs (if time (ntfs-update-si (ntfs-blobs v) time) (ntfs-blobs v)))
         (root (or (find-if (lambda (b) (ntfs-blob-is b #x90 "$I30")) blobs) (signal-ntfs-error "file ~D is not a directory" n)))
         (root-head (subseq (ntfs-blob-value root) 0 16))
         (allocation (find-if (lambda (b) (ntfs-blob-is b #xA0 "$I30")) blobs))
         (bitmap (find-if (lambda (b) (ntfs-blob-is b #xB0 "$I30")) blobs))
         (others (remove-if (lambda (b) (member b (list root allocation bitmap))) blobs))
         (items (mapcar (lambda (i) (list (first i) (second i) nil))
                        (sort (copy-list items) (lambda (a b) (ntfs-collate fs (second a) (second b))))))
         (size (ntfs-volume/index-bytes fs)) (cb (ntfs-volume/cluster-bytes fs))
         (unit (if (< size cb) 512 cb)))
    (flet ((root-blob (items end-child vcn-of)
             (let ((b (ntfs-resident-blob #x90 "$I30" (ntfs-root-value root-head items end-child vcn-of))))
               (put-u16 b 14 (u16 root 14))
               b))
           (keep-id (new old) (if old (progn (put-u16 new 14 (u16 old 14)) new) (ntfs-new-blob new))))
      ;; a small index: the root holds every entry
      (let ((small (ntfs-build-record fs v (cons (root-blob items nil #'identity) others))))
        (when small
          (ntfs-write-record fs n small)
          (when allocation (ntfs-free-runs fs (ntfs-blob-runs allocation)))
          (return-from ntfs-write-index n)))
      ;; a large one: levels of INDX records under a root that fits the record
      (let* ((room (- (ntfs-volume/record-bytes fs) 8 (u16 v #x14)
                      (fold-left (lambda (sum b) (+ sum (length b))) 0 others)
                      32 32               ; the root attribute's header and its index header
                      (+ #x48 64)          ; $INDEX_ALLOCATION with room for its runs
                      #x30))               ; $BITMAP
             (capacity (- size (ntfs-align8 (+ #x28 (* 2 (+ 1 (floor size 512)))))))
             (nodes '()) (level items) (end-child nil))
        (do () (nil)
          (multiple-value-bind (packed lifted) (ntfs-pack-level level end-child capacity (length nodes))
            (setq nodes (append nodes packed)
                  level lifted
                  end-child (- (length nodes) 1)))
          (when (<= (+ (ntfs-entries-bytes level) 24) room)
            (return)))
        (let* ((count (length nodes))
               (clusters-each (max 1 (floor size cb)))
               (blocks-each (if (< size cb) (floor cb size) 1))
               (old-runs (and allocation (ntfs-blob-runs allocation)))
               (old-clusters (fold-left (lambda (sum r) (+ sum (second r))) 0 old-runs))
               (need (* clusters-each (ceiling count blocks-each)))
               (runs (if (> need old-clusters)
                         (append old-runs (ntfs-vcn-runs (ntfs-allocate fs (- need old-clusters)
                                                                          (let ((l (car (last old-runs))))
                                                                            (and l (third l) (+ (third l) (second l)))))
                                                          old-clusters))
                         old-runs))
               (clusters (max need old-clusters))
               (blocks (floor (* clusters cb) size))
               (vcn-of (lambda (k) (floor (* k size) unit)))
               (a (make-ntfs-attr :runs (coerce runs 'vector)))
               (bits (zero-octets (ntfs-align8 (ceiling blocks 8)))))
          (let ((k 0))
            (dolist (node nodes)
              (ntfs-attr-write fs a (* k size) (ntfs-unfix (ntfs-indx-block fs node (funcall vcn-of k) vcn-of) size))
              (setf (aref bits (floor k 8)) (logior (aref bits (floor k 8)) (ash 1 (mod k 8))))
              (setq k (+ k 1))))
          (let ((new-allocation (keep-id (ntfs-nonresident-blob #xA0 "$I30" runs (* blocks size) :cluster-bytes cb) allocation))
                (new-bitmap (keep-id (ntfs-resident-blob #xB0 "$I30" bits) bitmap)))
            (ntfs-rewrite-record fs n v (append others (list (root-blob level end-child vcn-of) new-allocation new-bitmap)))))))
    n))

(defun ntfs-change-index (fs n remove &optional add (time (ntfs-now)))
  "Rebuilds directory N's index without the entries whose record number is in REMOVE (a list) and
with ADD, (reference key) lists."
  (ntfs-write-index fs n (append (remove-if (lambda (i) (member (ldb (byte 48 0) (first i)) remove)) (ntfs-index-items fs n))
                                  add)
                     time))

;;; ---- paths

(defun ntfs-parent-and-name (fs rest)
  "The record of the directory that holds REST, and REST's last name; an error when there is none."
  (let* ((parts (ntfs-split rest))
         (parent (ntfs-resolve fs (format nil "~{~A/~}" (butlast parts)))))
    (unless (and parts parent (ntfs-directory-record? fs parent)) (signal-ntfs-error "no directory for ~A" rest))
    (values parent (car (last parts)))))

;;; ---- file data

(defun ntfs-data-blobs (fs octets)
  "The unnamed $DATA attribute for OCTETS, resident first: a list of candidates, each (blob . runs)."
  (let ((cb (ntfs-volume/cluster-bytes fs)))
    (append (when (<= (length octets) 700) (list (cons (ntfs-resident-blob #x80 "" octets) nil)))
            (list (lambda ()
                    (if (zerop (length octets))
                        (cons (ntfs-resident-blob #x80 "" octets) nil)
                        (let ((runs (ntfs-vcn-runs (ntfs-allocate fs (ceiling (length octets) cb)))))
                          (ntfs-write-clusters fs runs octets)
                          (cons (ntfs-nonresident-blob #x80 "" runs (length octets) :cluster-bytes cb) runs))))))))

(defun ntfs-place-data (fs n v blobs-without-data octets)
  "Writes record N as V with BLOBS-WITHOUT-DATA and OCTETS' $DATA, resident when it fits: the record."
  (dolist (candidate (ntfs-data-blobs fs octets))
    (let* ((c (if (functionp candidate) (funcall candidate) candidate))
           (out (ntfs-build-record fs v (append blobs-without-data (list (ntfs-new-blob (copy-seq (car c))))))))
      (when out
        (ntfs-write-record fs n out)
        (return-from ntfs-place-data out))
      (when (cdr c) (ntfs-free-runs fs (cdr c)))))
  (signal-ntfs-error "no room in MFT record ~D for the file's data" n))

(defun ntfs-cut-runs (runs start end)
  "The clusters from number START to before END of the attribute with RUNS, (vcn count lcn) lists: (lcn count) lists."
  (mapcan (lambda (run)
            (destructuring-bind (vcn count lcn) run
              (let ((a (max vcn start)) (b (min (+ vcn count) end)))
                (when (< a b) (list (list (+ lcn (- a vcn)) (- b a)))))))
          runs))

(defun ntfs-plain-data? (data)
  "Whether the $DATA attribute DATA (NIL when there is none) is non-resident and neither compressed, sparse nor encrypted,
with every byte of it written."
  (and data
       (not (ntfs-blob-resident? data))
       (zerop (u16 data 12))
       (= (u64 data #x30) (u64 data #x38))
       (every #'third (ntfs-blob-runs data))))

(defun ntfs-replace-clusters (fs n v blobs-without-data data octets prefix suffix)
  "Write record N as V with BLOBS-WITHOUT-DATA and OCTETS' $DATA, whose first PREFIX and last SUFFIX bytes are those of
the attribute DATA (NTFS-PLAIN-DATA?): new clusters for the part between, DATA's own for the others (D221).  The record,
or NIL, with nothing changed, when it has no room for that many runs."
  (let ((cb (ntfs-volume/cluster-bytes fs)) (old (ntfs-blob-runs data)) (old-size (u64 data #x30)))
    (multiple-value-bind (first old-end new-end) (changed-blocks old-size (length octets) prefix suffix cb)
      (let* ((start (* first cb)) (end (min (length octets) (* new-end cb))) (old-clusters (ceiling old-size cb))
             (new (ntfs-vcn-runs (ntfs-allocate fs (- new-end first))))
             (runs (ntfs-vcn-runs (append (ntfs-cut-runs old 0 first)
                                          (ntfs-cut-runs new 0 (- new-end first))
                                          (ntfs-cut-runs old old-end old-clusters))))
             (out (ntfs-build-record fs v (append blobs-without-data
                                                  (list (ntfs-new-blob (ntfs-nonresident-blob #x80 "" runs (length octets)
                                                                                              :cluster-bytes cb)))))))
        (cond (out
               (ntfs-write-clusters fs new (replace (zero-octets (- end start)) octets :start2 start :end2 end))
               (ntfs-write-record fs n out)
               ;; and the clusters past the old end, which Windows may have reserved
               (ntfs-free-runs fs (ntfs-vcn-runs (append (ntfs-cut-runs old first old-end)
                                                         (ntfs-cut-runs old old-clusters (ntfs-total-clusters fs)))))
               out)
              (t (ntfs-free-runs fs new) nil))))))

(defun ntfs-data-sizes (fs n)
  "The allocated and data sizes of file N's unnamed $DATA, as an index key gives them."
  (let ((data (ntfs-find (ntfs-attributes fs n) #x80)))
    (cond ((null data) (values 0 0))
          ((ntfs-attr-resident? data) (values (ntfs-align8 (length (ntfs-attr/value data))) (length (ntfs-attr/value data))))
          (t (let ((runs (ntfs-attr/runs data)))
               (let count-runs ((i 0) (clusters 0))
                 (if (= i (length runs))
                     (values (* (ntfs-volume/cluster-bytes fs) clusters) (ntfs-attr/data-size data))
                     (count-runs (1+ i) (+ clusters (second (aref runs i)))))))))))

(defun ntfs-key-for (fs n fn-blob time)
  "The index key of file N under its name FN-BLOB, with N's sizes and TIME."
  (let ((key (copy-seq (ntfs-blob-value fn-blob)))
        (si (find-if (lambda (b) (ntfs-blob-is b #x10)) (ntfs-blobs (ntfs-record fs n)))))
    (multiple-value-bind (allocated size) (ntfs-data-sizes fs n)
      (unless (ntfs-directory-record? fs n)
        (put-u64 key #x28 allocated) (put-u64 key #x30 size)))
    ;; the duplicated file attributes are $STANDARD_INFORMATION's, a directory's flagged as such
    (when si
      (put-u32 key #x38 (logior (little-endian-u32 (ntfs-blob-value si) 32)
                                      (if (ntfs-directory-record? fs n) #x10000000 0))))
    (dolist (o '(16 24 32)) (put-u64 key o time))
    key))

;;; ---- the operations

(defun ntfs-store (fs rest octets &optional (prefix 0) (suffix 0))
  "Makes the file REST hold OCTETS, creating it in its existing directory or replacing what it held.
A replaced file keeps its names, its other streams and its security; it is no longer compressed
or sparse.  The caller knows that the first PREFIX and the last SUFFIX bytes, which do not overlap, are the
old file's: whole clusters of them are kept and not written again."
  (ntfs-change
   fs
   (lambda ()
     (multiple-value-bind (parent name) (ntfs-parent-and-name fs rest)
       (ntfs-check-name name)
       (let ((time (ntfs-now)) (existing (ntfs-lookup fs parent name)))
         (if existing
             (let* ((n (ldb (byte 48 0) existing))
                    (v (ntfs-record fs n)) (blobs (ntfs-blobs v)))
               (when (ntfs-directory-record? fs n) (signal-ntfs-error "~A is a directory" rest))
               (when (find-if (lambda (b) (= (ntfs-blob-type b) #x20)) blobs)
                 (signal-ntfs-error "~A has an attribute list: DJOS does not change such files" rest))
               (let ((data (find-if (lambda (b) (ntfs-blob-is b #x80)) blobs)))
                 (when (and data (logtest (u16 data 12) #x4000)) (signal-ntfs-error "~A is encrypted" rest))
                 (let ((others (ntfs-update-si (remove data blobs) time #xA00)))
                   (unless (and (plusp (+ prefix suffix)) (plusp (length octets)) (ntfs-plain-data? data)
                                (ntfs-replace-clusters fs n v others data octets prefix suffix))
                     (when (and data (not (ntfs-blob-resident? data))) (ntfs-free-runs fs (ntfs-blob-runs data)))
                     (ntfs-place-data fs n v others octets))))
               (let ((names (remove-if-not (lambda (b) (= (ldb (byte 48 0) (u64 (ntfs-blob-value b) 0)) parent))
                                           (ntfs-fn-blobs fs n))))
                 (ntfs-change-index fs parent (list n)
                                     (mapcar (lambda (b) (list (ntfs-reference-of fs n) (ntfs-key-for fs n b time))) names)
                                     time)))
             (multiple-value-bind (n sequence) (ntfs-allocate-record fs)
               (let* ((v (ntfs-empty-record fs n sequence))
                      (fn (ntfs-resident-blob #x30 "" (ntfs-fn-value (ntfs-reference-of fs parent) name
                                                                       +ntfs-posix-namespace+ time 0 0 #x20)
                                               :indexed t))
                      (si (ntfs-resident-blob #x10 "" (ntfs-si-value time #x20 (ntfs-security-id fs parent)))))
                 (put-u16 v #x12 1)
                 (put-u16 v #x16 1)
                 (ntfs-place-data fs n v (list (ntfs-new-blob si) (ntfs-new-blob fn)) octets)
                 (ntfs-change-index fs parent '() (list (list (ntfs-reference n sequence) (ntfs-key-for fs n fn time)))
                                     time))))
         t)))))

(defun ntfs-make-directory (fs rest)
  "Makes the directory REST in its existing parent, unless there is one; T."
  (ntfs-change
   fs
   (lambda ()
     (block make
     (multiple-value-bind (parent name) (ntfs-parent-and-name fs (string-right-trim "/" rest))
       (ntfs-check-name name)
       (let ((existing (ntfs-lookup fs parent name)))
         (when existing
           (unless (ntfs-directory-record? fs (ldb (byte 48 0) existing)) (signal-ntfs-error "~A is a file" rest))
           (return-from make t)))
       (multiple-value-bind (n sequence) (ntfs-allocate-record fs)
         (let* ((time (ntfs-now)) (size (ntfs-volume/index-bytes fs)) (cb (ntfs-volume/cluster-bytes fs))
                (head (zero-octets 16))
                (v (ntfs-empty-record fs n sequence))
                (fn (ntfs-resident-blob #x30 "" (ntfs-fn-value (ntfs-reference-of fs parent) name
                                                                 +ntfs-posix-namespace+ time 0 0 #x10000000)
                                         :indexed t)))
           (put-u32 head 0 #x30) (put-u32 head 4 1) (put-u32 head 8 size)
           (setf (aref head 12) (if (>= size cb) (floor size cb) (floor size 512)))
           (put-u16 v #x12 1)
           (put-u16 v #x16 3)
           (ntfs-rewrite-record fs n v (list (ntfs-new-blob (ntfs-resident-blob #x10 "" (ntfs-si-value time 0 (ntfs-security-id fs parent))))
                                              (ntfs-new-blob fn)
                                              (ntfs-new-blob (ntfs-resident-blob #x90 "$I30" (ntfs-root-value head '() nil #'identity)))))
           (ntfs-change-index fs parent '() (list (list (ntfs-reference n sequence) (ntfs-key-for fs n fn time))) time)
           t)))))))

(defun ntfs-free-file (fs n)
  "Frees file N: the clusters of all its attributes, its extension records, then its base record."
  (let* ((v (ntfs-record fs n))
         (list (find-if (lambda (b) (= (ntfs-blob-type b) #x20)) (ntfs-blobs v)))
         (extensions '()))
    (dolist (a (ntfs-attributes fs n))
      (unless (ntfs-attr-resident? a)
        (ntfs-free-runs fs (coerce (ntfs-attr/runs a) 'list))))
    (when list
      (let ((entries (ntfs-attr-octets fs (ntfs-blob-attr list))) (i 0))
        (unless (ntfs-blob-resident? list) (ntfs-free-runs fs (ntfs-blob-runs list)))
        (do () ((>= (+ i 26) (length entries)))
          (let ((length (u16 entries (+ i 4))) (r (u48 entries (+ i 16))))
            (when (zerop length) (return))
            (unless (or (= r n) (member r extensions)) (push r extensions))
            (setq i (+ i length))))))
    (dolist (r extensions) (ntfs-free-record fs r))
    (ntfs-free-record fs n)))

(defun ntfs-delete-entry (fs rest directory-wanted)
  "Free the file or empty directory at REST and remove its index entries. Return NIL for a missing
entry or a mismatch with DIRECTORY-WANTED."
  (ntfs-change
   fs
   (lambda ()
     (block deleting
     (multiple-value-bind (parent name) (ntfs-parent-and-name fs (string-right-trim "/" rest))
       (let ((reference (ntfs-lookup fs parent name)))
         (unless reference (return-from deleting nil))
         (let ((n (ldb (byte 48 0) reference)))
           (unless (eq (and (ntfs-directory-record? fs n) t) (and directory-wanted t)) (return-from deleting nil))
           (when (< n 24) (signal-ntfs-error "~A is a file of the file system" rest))
           (when (and directory-wanted (ntfs-index-items fs n)) (signal-ntfs-error "the directory ~A is not empty" rest))
           (let ((parents (remove-duplicates (mapcar (lambda (b) (ldb (byte 48 0) (u64 (ntfs-blob-value b) 0)))
                                                     (ntfs-fn-blobs fs n)))))
             (ntfs-free-file fs n)
             (dolist (p (adjoin parent parents)) (ntfs-change-index fs p (list n)))
             t))))))))

(defun ntfs-delete (fs rest) "Deletes the file REST: T, or NIL when there is none." (ntfs-delete-entry fs rest nil))
(defun ntfs-delete-directory (fs rest)
  "Deletes the empty directory REST: T, or NIL when there is none."
  (ntfs-delete-entry fs rest t))

(defun ntfs-inside? (fs n directory)
  "True if directory N is DIRECTORY or holds it, at any depth."
  ;; at most 64 levels up
  (do ((d directory (let ((fn (first (ntfs-fn-blobs fs d))))
                      (and fn (ldb (byte 48 0) (u64 (ntfs-blob-value fn) 0)))))
       (k 0 (+ k 1)))
      ((or (>= k 64) (null d)) nil)
    (when (= d n) (return t))
    (when (= d 5) (return nil))))

(defun ntfs-rename (fs rest new-rest)
  "Moves the file or directory REST to NEW-REST, replacing a file there; T."
  (ntfs-change
   fs
   (lambda ()
     (multiple-value-bind (from name) (ntfs-parent-and-name fs (string-right-trim "/" rest))
       (multiple-value-bind (to new-name) (ntfs-parent-and-name fs (string-right-trim "/" new-rest))
         (ntfs-check-name new-name)
         (let ((reference (or (ntfs-lookup fs from name)
                              (signal-ntfs-error "no file ~A" rest))))
           (let* ((n (ldb (byte 48 0) reference))
                  (directory-p (ntfs-directory-record? fs n))
                  (target (ntfs-lookup fs to new-name)))
             (when (< n 24) (signal-ntfs-error "~A is a file of the file system" rest))
             (when (and directory-p (ntfs-inside? fs n to)) (signal-ntfs-error "~A would be inside itself" new-rest))
             (when (and target (/= (ldb (byte 48 0) target) n))
               (when (ntfs-directory-record? fs (ldb (byte 48 0) target)) (signal-ntfs-error "~A is a directory" new-rest))
               (ntfs-free-file fs (ldb (byte 48 0) target))
               (ntfs-change-index fs to (list (ldb (byte 48 0) target))))
             (let* ((v (ntfs-record fs n)) (blobs (ntfs-blobs v)) (time (ntfs-now)))
               (when (find-if (lambda (b) (= (ntfs-blob-type b) #x20)) blobs)
                 (signal-ntfs-error "~A has an attribute list: DJOS does not change such files" rest))
               (let* ((old (remove-if-not (lambda (b) (and (= (ntfs-blob-type b) #x30)
                                                           (= (ldb (byte 48 0) (u64 (ntfs-blob-value b) 0)) from)))
                                          blobs))
                      (kept (remove-if (lambda (b) (member b old)) blobs))
                      (attributes (if old (little-endian-u32 (ntfs-blob-value (first old)) #x38) (if directory-p #x10000000 #x20)))
                      (fn (ntfs-resident-blob #x30 "" (ntfs-fn-value (ntfs-reference-of fs to) new-name
                                                                       +ntfs-posix-namespace+ time 0 0 attributes)
                                               :indexed t))
                      (links (+ 1 (count-if (lambda (b) (and (= (ntfs-blob-type b) #x30)
                                                             (/= (aref (ntfs-blob-value b) #x41) 2)))
                                            kept)))
                      (out (copy-seq v)))
                 (put-u16 out #x12 links)
                 (ntfs-rewrite-record fs n out (append (ntfs-update-si kept time) (list (ntfs-new-blob fn))))
                 (let ((add (list (list (ntfs-reference-of fs n) (ntfs-key-for fs n fn time)))))
                   (if (= from to)
                       (ntfs-change-index fs to (list n) add time)
                       (progn (ntfs-change-index fs from (list n) '() time)
                              (ntfs-change-index fs to '() add time))))))))))
     t)))
