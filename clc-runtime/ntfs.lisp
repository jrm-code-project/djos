;;; -*- mode: lisp; -*-
;;; NTFS (DECISIONS.md D69, D71).  This file is the reader, in portable Common Lisp: a volume
;;; reaches its device only through one function, (READ sector count) -> octets, in 512-byte sectors
;;; from the start of the volume, so the host loads these forms too (into package DJOS-NTFS) and
;;; reads the test volume Windows made.  ntfs-write.lisp changes volumes opened with a WRITE
;;; function too; ntfs-mount.lisp mounts volumes on block devices into CL's file functions.
;;;
;;; What it reads: the boot sector; MFT records (update sequence fixups checked) and their attributes,
;;; resident and non-resident (runlists, sparse runs, bytes past the initialized size read as zeros),
;;; spread over extension records by an $ATTRIBUTE_LIST; the $MFT's own runlist; directories as $I30
;;; B-trees ($INDEX_ROOT, then INDX records of $INDEX_ALLOCATION), looked up by descent with the
;;; volume's $UpCase table and listed in order without the DOS-only names; the unnamed $DATA stream
;;; of a file, LZNT1-compressed or not; $STANDARD_INFORMATION's write time; and $Volume's label,
;;; version and dirty flag.  Encrypted files, alternate data streams and reparse points' targets are
;;; not read.

(in-package "DJOS-SYSTEM")

(define-condition ntfs-error (simple-error) ()
  (:documentation "An NTFS volume could not be read: damaged, or using what this reader lacks."))

(defun %ntfs-error (format &rest arguments)
  (error 'ntfs-error :format-control format :format-arguments arguments))

;;; ---- octets and little-endian fields

(defun %ntfs-octets (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun %ntfs-u16 (v i) (+ (aref v i) (ash (aref v (+ i 1)) 8)))
(defun %ntfs-u32 (v i) (+ (%ntfs-u16 v i) (ash (%ntfs-u16 v (+ i 2)) 16)))
(defun %ntfs-u48 (v i) (+ (%ntfs-u32 v i) (ash (%ntfs-u16 v (+ i 4)) 32)))
(defun %ntfs-u64 (v i) (+ (%ntfs-u32 v i) (ash (%ntfs-u32 v (+ i 4)) 32)))
(defun %ntfs-set-u16 (v i n) (setf (aref v i) (logand n 255) (aref v (+ i 1)) (logand (ash n -8) 255)))

(defun %ntfs-signed (v i n)
  "The N-byte two's complement integer at I of V."
  (let ((x 0))
    (loop for k from (- n 1) downto 0 do (setq x (+ (ash x 8) (aref v (+ i k)))))
    (if (and (plusp n) (logbitp 7 (aref v (+ i n -1)))) (- x (ash 1 (* 8 n))) x)))

(defun %ntfs-magic-p (v i magic)
  (loop for k below 4 always (= (aref v (+ i k)) (char-code (char magic k)))))

(defun %ntfs-utf16 (v start count)
  "The COUNT UTF-16LE code units at START of V as a string (surrogate pairs joined)."
  (let ((chars '()) (k 0))
    (loop while (< k count)
          do (let ((u (%ntfs-u16 v (+ start (* 2 k)))))
               (incf k)
               (if (and (<= #xD800 u #xDBFF) (< k count))
                   (let ((low (%ntfs-u16 v (+ start (* 2 k)))))
                     (if (<= #xDC00 low #xDFFF)
                         (progn (incf k) (push (code-char (+ #x10000 (ash (- u #xD800) 10) (- low #xDC00))) chars))
                         (push (code-char u) chars)))
                   (push (code-char u) chars))))
    (coerce (nreverse chars) 'string)))

(defun %ntfs-units (string)
  "STRING as a list of UTF-16 code units."
  (let ((units '()))
    (loop for ch across string
          for c = (char-code ch)
          do (if (< c #x10000)
                 (push c units)
                 (let ((c (- c #x10000)))
                   (push (+ #xD800 (ash c -10)) units)
                   (push (+ #xDC00 (logand c #x3FF)) units))))
    (nreverse units)))

(defun %ntfs-universal-time (filetime)
  "A FILETIME (100 ns units since 1601) as a universal time (seconds since 1900)."
  (- (floor filetime 10000000) 9435484800))

;;; ---- the volume

(defstruct (ntfs-volume (:conc-name %nv-) (:constructor %make-ntfs-volume) (:copier nil))
  read                                  ; (READ sector count) -> octets, 512-byte sectors
  sectors                               ; the volume's size in 512-byte sectors
  cluster-bytes record-bytes index-bytes
  mft                                   ; the $MFT's $DATA attribute
  upcase                                ; $UpCase's 65536 code units, an octet vector, or NIL
  label version dirty serial
  (records (make-hash-table))           ; record number -> its octets, fixups applied
  ;; writing (ntfs-write.lisp)
  (write nil)                           ; (WRITE sector octets), or NIL: read-only
  (flush nil)                           ; (FLUSH): makes the writes durable
  (changing nil)                        ; true once the first change began (dirty flag set)
  (bitmap nil)                          ; $Bitmap's $DATA attribute
  (bitmap-blocks (make-hash-table))     ; its clusters read so far: index -> octets
  (dirty-bitmap '())                    ; the indexes of those changed
  (mft-bitmap nil)                      ; the $MFT's $BITMAP, octets
  (mft-bitmap-dirty nil)
  (next-lcn 0))                         ; where the next cluster search starts

(defun %ntfs-read-bytes (fs sector count)
  (let ((bytes (funcall (%nv-read fs) sector count)))
    (unless (= (length bytes) (* 512 count)) (%ntfs-error "short read at sector ~D" sector))
    bytes))

(defun %ntfs-fixup (v start size magic)
  "Checks the magic and the update sequence of the multi-sector record of SIZE bytes at START of V,
then puts back the bytes the sequence number stands in for, at the end of each 512-byte stride."
  (unless (%ntfs-magic-p v start magic) (%ntfs-error "no ~A record" magic))
  (let* ((usa (+ start (%ntfs-u16 v (+ start 4)))) (count (%ntfs-u16 v (+ start 6)))
         (usn (%ntfs-u16 v usa)))
    (unless (= (- count 1) (floor size 512)) (%ntfs-error "~A record with ~D update sequence entries" magic count))
    (loop for k from 1 below count
          for end = (+ start (* 512 k) -2)
          do (unless (= (%ntfs-u16 v end) usn) (%ntfs-error "~A record torn at its sector ~D" magic (- k 1)))
             (setf (aref v end) (aref v (+ usa (* 2 k))) (aref v (+ end 1)) (aref v (+ usa (* 2 k) 1))))
    v))

;;; ---- attributes

(defstruct (%ntfs-attr (:copier nil))
  type name flags id
  value                                 ; a resident attribute's octets
  runs                                  ; a non-resident one's: a vector of (vcn count lcn), LCN NIL when sparse
  (start-vcn 0) data-size initialized-size (compression-unit 0))

(defun %ntfs-attr-resident-p (a) (null (%ntfs-attr-runs a)))

(defun %ntfs-decode-runs (v i start-vcn)
  "The runs of the runlist at I of V, starting at START-VCN: a list of (vcn count lcn)."
  (let ((vcn start-vcn) (lcn 0) (runs '()))
    (loop (let ((h (aref v i)))
            (when (zerop h) (return (nreverse runs)))
            (let* ((ls (logand h 15)) (os (ash h -4))
                   (count (%ntfs-signed v (+ i 1) ls)))
              (when (or (zerop ls) (<= count 0)) (%ntfs-error "bad runlist"))
              (if (zerop os)
                  (push (list vcn count nil) runs)
                  (progn (setq lcn (+ lcn (%ntfs-signed v (+ i 1 ls) os)))
                         (push (list vcn count lcn) runs)))
              (setq vcn (+ vcn count) i (+ i 1 ls os)))))))

(defun %ntfs-record-attributes (v)
  "The attributes of the MFT record V, in order; a non-resident one carries its runs as a list."
  (let ((i (%ntfs-u16 v #x14)) (attributes '()))
    (loop (let ((type (%ntfs-u32 v i)))
            (when (or (= type #xFFFFFFFF) (>= i (- (length v) 8))) (return (nreverse attributes)))
            (let* ((length (%ntfs-u32 v (+ i 4)))
                   (name-length (aref v (+ i 9)))
                   (name (if (zerop name-length) "" (%ntfs-utf16 v (+ i (%ntfs-u16 v (+ i 10))) name-length)))
                   (a (make-%ntfs-attr :type type :name name :flags (%ntfs-u16 v (+ i 12)) :id (%ntfs-u16 v (+ i 14)))))
              (when (or (< length 24) (> (+ i length) (length v))) (%ntfs-error "bad attribute length ~D" length))
              (if (zerop (aref v (+ i 8)))
                  (let ((o (+ i (%ntfs-u16 v (+ i 20)))))
                    (setf (%ntfs-attr-value a) (subseq v o (+ o (%ntfs-u32 v (+ i 16))))))
                  (let ((start (%ntfs-u64 v (+ i 16))))
                    (setf (%ntfs-attr-start-vcn a) start
                          (%ntfs-attr-runs a) (%ntfs-decode-runs v (+ i (%ntfs-u16 v (+ i 32))) start)
                          (%ntfs-attr-compression-unit a) (%ntfs-u16 v (+ i 34))
                          (%ntfs-attr-data-size a) (%ntfs-u64 v (+ i 48))
                          (%ntfs-attr-initialized-size a) (%ntfs-u64 v (+ i 56)))))
              (push a attributes)
              (setq i (+ i length)))))))

(defun %ntfs-merge (pieces)
  "One attribute from the PIECES (same type and name) an attribute list spread over records: the
runs of all in VCN order, the sizes of the first."
  (let* ((pieces (sort (copy-list pieces) #'< :key #'%ntfs-attr-start-vcn))
         (first (first pieces)))
    (if (%ntfs-attr-resident-p first)
        first
        (make-%ntfs-attr :type (%ntfs-attr-type first) :name (%ntfs-attr-name first) :flags (%ntfs-attr-flags first)
                         :id (%ntfs-attr-id first)
                         :runs (coerce (loop for p in pieces append (%ntfs-attr-runs p)) 'vector)
                         :data-size (%ntfs-attr-data-size first) :initialized-size (%ntfs-attr-initialized-size first)
                         :compression-unit (%ntfs-attr-compression-unit first)))))

(defun %ntfs-group (attributes)
  "ATTRIBUTES with the pieces of each (type . name) merged."
  (let ((groups '()))
    (dolist (a attributes)
      (let ((g (find-if (lambda (g) (and (= (%ntfs-attr-type (first g)) (%ntfs-attr-type a))
                                         (string= (%ntfs-attr-name (first g)) (%ntfs-attr-name a))))
                        groups)))
        (if g (nconc g (list a)) (push (list a) groups))))
    (mapcar #'%ntfs-merge (nreverse groups))))

;;; ---- reading streams

(defun %ntfs-lcn-at (a vcn)
  "The LCN of cluster VCN of the non-resident A (NIL when sparse), and how many clusters from there
the run goes on."
  (let* ((runs (%ntfs-attr-runs a)) (low 0) (high (- (length runs) 1)))
    (loop while (<= low high)
          do (let* ((mid (floor (+ low high) 2)) (r (aref runs mid)))
               (cond ((< vcn (first r)) (setq high (- mid 1)))
                     ((>= vcn (+ (first r) (second r))) (setq low (+ mid 1)))
                     (t (let ((k (- vcn (first r))))
                          (return-from %ntfs-lcn-at (values (and (third r) (+ (third r) k)) (- (second r) k))))))))
    (values nil 1)))                    ; beyond the runs: unallocated

(defun %ntfs-read-clusters (fs a vcn count out start)
  "Reads COUNT clusters of A from VCN into OUT at START, as much of them as OUT holds (sparse ones are
left as they are: zeros), at most 256 clusters a device read."
  (let ((cb (%nv-cluster-bytes fs)))
    (loop while (and (plusp count) (< start (length out)))
          do (multiple-value-bind (lcn run) (%ntfs-lcn-at a vcn)
               (let ((n (min run count 256)))
                 (when lcn
                   (replace out (%ntfs-read-bytes fs (* lcn (floor cb 512)) (* n (floor cb 512))) :start1 start))
                 (setq vcn (+ vcn n) count (- count n) start (+ start (* n cb))))))))

(defun %ntfs-read-range (fs a start count)
  "COUNT bytes of the uncompressed attribute A from byte START, zeros past its initialized size."
  (let ((out (%ntfs-octets count)))
    (if (%ntfs-attr-resident-p a)
        (let ((v (%ntfs-attr-value a)))
          (replace out v :start2 (min start (length v))))
        (let* ((cb (%nv-cluster-bytes fs))
               (offset (mod start cb))
               (clusters (ceiling (+ offset count) cb)))
          (when (plusp count)
            (if (zerop offset)
                (%ntfs-read-clusters fs a (floor start cb) clusters out 0)   ; straight into OUT
                (let ((buffer (%ntfs-octets (* clusters cb))))
                  (%ntfs-read-clusters fs a (floor start cb) clusters buffer 0)
                  (replace out buffer :start2 offset))))
          (let ((valid (- (%ntfs-attr-initialized-size a) start)))
            (when (< valid count) (fill out 0 :start (max 0 valid))))
          out))))

(defun %ntfs-lznt1 (in in-end out start end)
  "Decompresses the LZNT1 chunks of IN (below IN-END) into OUT from START below END; each chunk is
4096 bytes of output, the part a short chunk does not write left as zeros."
  (let ((ip 0) (op start))
    (loop while (and (<= (+ ip 2) in-end) (< op end))
          do (let ((h (%ntfs-u16 in ip)))
               (when (zerop h) (return))
               (let* ((chunk-end (min in-end (+ ip 3 (logand h #xFFF))))
                      (chunk-start op) (chunk-limit (min end (+ op 4096))))
                 (setq ip (+ ip 2))
                 (if (logbitp 15 h)
                     (loop while (and (< ip chunk-end) (< op chunk-limit))
                           do (let ((flags (aref in ip)))
                                (setq ip (+ ip 1))
                                (dotimes (bit 8)
                                  (when (or (>= ip chunk-end) (>= op chunk-limit)) (return))
                                  (if (logbitp bit flags)
                                      (let ((token (%ntfs-u16 in ip)) (shift 12) (mask #xFFF))
                                        (setq ip (+ ip 2))
                                        (loop for i = (- op chunk-start 1) then (ash i -1)
                                              while (>= i #x10)
                                              do (setq shift (- shift 1) mask (ash mask -1)))
                                        (let ((back (+ (ash token (- shift)) 1)))
                                          (when (> back (- op chunk-start)) (%ntfs-error "bad LZNT1 back reference"))
                                          (dotimes (k (+ (logand token mask) 3))
                                            (when (>= op chunk-limit) (return))
                                            (setf (aref out op) (aref out (- op back)))
                                            (setq op (+ op 1)))))
                                      (progn (setf (aref out op) (aref in ip))
                                             (setq ip (+ ip 1) op (+ op 1)))))))
                     (let ((n (min (- chunk-end ip) (- chunk-limit op))))
                       (replace out in :start1 op :start2 ip :end2 (+ ip n))))
                 (setq ip chunk-end op chunk-limit))))))

(defun %ntfs-attr-octets (fs a)
  "The whole value of the attribute A, decompressed."
  (cond ((%ntfs-attr-resident-p a) (copy-seq (%ntfs-attr-value a)))
        ((logtest (%ntfs-attr-flags a) #x4000) (%ntfs-error "the file is encrypted"))
        ((and (logtest (%ntfs-attr-flags a) #x0001) (plusp (%ntfs-attr-compression-unit a)))
         (let* ((cb (%nv-cluster-bytes fs)) (size (%ntfs-attr-data-size a))
                (unit (ash 1 (%ntfs-attr-compression-unit a))) (unit-bytes (* unit cb))
                (out (%ntfs-octets (* unit-bytes (ceiling size unit-bytes)))))
           (loop for vcn from 0 below (floor (length out) cb) by unit
                 for start = (* vcn cb)
                 do (let ((allocated (loop for k below unit count (%ntfs-lcn-at a (+ vcn k)))))
                      (cond ((= allocated unit) (%ntfs-read-clusters fs a vcn unit out start))
                            ((plusp allocated)
                             (let ((in (%ntfs-octets (* allocated cb))))
                               (%ntfs-read-clusters fs a vcn allocated in 0)
                               (%ntfs-lznt1 in (length in) out start (+ start unit-bytes)))))))
           (let ((valid (%ntfs-attr-initialized-size a)))
             (when (< valid size) (fill out 0 :start valid)))
           (subseq out 0 size)))
        (t (%ntfs-read-range fs a 0 (%ntfs-attr-data-size a)))))

;;; ---- MFT records

(defun %ntfs-record (fs n)
  "MFT record N's octets, fixups applied; an error unless it is in use."
  (let ((cache (%nv-records fs)))
    (or (gethash n cache)
        (let* ((size (%nv-record-bytes fs))
               (v (%ntfs-fixup (%ntfs-read-range fs (%nv-mft fs) (* n size) size) 0 size "FILE")))
          (unless (logtest (%ntfs-u16 v #x16) 1) (%ntfs-error "MFT record ~D is not in use" n))
          (when (>= (hash-table-count cache) 4096) (clrhash cache))
          (setf (gethash n cache) v)))))

(defun %ntfs-attributes (fs n)
  "The attributes of file N, from its base record and the records its attribute list names."
  (let* ((v (%ntfs-record fs n))
         (own (%ntfs-record-attributes v))
         (list (find #x20 own :key #'%ntfs-attr-type)))
    (if (null list)
        (%ntfs-group own)
        (let* ((entries (%ntfs-attr-octets fs list))
               (records (let ((rs '()) (i 0))
                          (loop while (< (+ i 26) (length entries))
                                do (let ((length (%ntfs-u16 entries (+ i 4))) (r (%ntfs-u48 entries (+ i 16))))
                                     (when (zerop length) (return))
                                     (unless (or (= r n) (member r rs)) (push r rs))
                                     (setq i (+ i length))))
                          (nreverse rs))))
          (%ntfs-group (append (remove list own)
                               (loop for r in records
                                     append (remove #x20 (%ntfs-record-attributes (%ntfs-record fs r))
                                                    :key #'%ntfs-attr-type))))))))

(defun %ntfs-find (attributes type &optional (name ""))
  (find-if (lambda (a) (and (= (%ntfs-attr-type a) type) (string= (%ntfs-attr-name a) name))) attributes))

(defun %ntfs-directory-record-p (fs n)
  (logtest (%ntfs-u16 (%ntfs-record fs n) #x16) 2))

;;; ---- directories ($I30 indexes)

(defun %ntfs-node-entries (v header)
  "The entries of the index node whose header is at HEADER of V: a list of (key-offset key-length
flags subnode-vcn file-reference); the last entry has no key."
  (let ((i (+ header (%ntfs-u32 v header))) (end (+ header (%ntfs-u32 v (+ header 4)))) (entries '()))
    (loop (when (> (+ i 16) end) (%ntfs-error "index node without its last entry"))
          (let* ((length (%ntfs-u16 v (+ i 8))) (flags (%ntfs-u16 v (+ i 12))))
            (when (< length 16) (%ntfs-error "bad index entry length ~D" length))
            (push (list (+ i 16) (%ntfs-u16 v (+ i 10)) flags
                        (and (logtest flags 1) (%ntfs-u64 v (+ i length -8)))
                        (%ntfs-u48 v i))
                  entries)
            (when (logtest flags 2) (return (nreverse entries)))
            (setq i (+ i length))))))

(defun %ntfs-index (fs n)
  "The index of directory N: its root node (octets and header offset), the $INDEX_ALLOCATION
attribute or NIL, and the index record size."
  (let* ((attributes (%ntfs-attributes fs n))
         (root (or (%ntfs-find attributes #x90 "$I30") (%ntfs-error "file ~D is not a directory" n))))
    (values (%ntfs-attr-value root) 16 (%ntfs-find attributes #xA0 "$I30") (%ntfs-u32 (%ntfs-attr-value root) 8))))

(defun %ntfs-index-node (fs allocation size vcn)
  "The INDX record at VCN of ALLOCATION: its octets, fixups applied, and its node header's offset."
  (unless allocation (%ntfs-error "index entry points below a node without allocation"))
  (let* ((unit (if (< size (%nv-cluster-bytes fs)) 512 (%nv-cluster-bytes fs)))
         (v (%ntfs-fixup (%ntfs-read-range fs allocation (* vcn unit) size) 0 size "INDX")))
    (values v 24)))

(defun %ntfs-map-directory (fs n function)
  "Calls FUNCTION with the key octets and key offset of each entry of directory N, in index order."
  (multiple-value-bind (root header allocation size) (%ntfs-index fs n)
    (labels ((walk (v header depth)
               (when (> depth 32) (%ntfs-error "index of file ~D is too deep" n))
               (dolist (e (%ntfs-node-entries v header))
                 (destructuring-bind (key key-length flags subnode reference) e
                   (declare (ignore reference))
                   (when subnode
                     (multiple-value-bind (cv ch) (%ntfs-index-node fs allocation size subnode)
                       (walk cv ch (+ depth 1))))
                   (unless (or (logtest flags 2) (zerop key-length)) (funcall function v key))))))
      (walk root header 0))))

(defun %ntfs-key-record (v key) (%ntfs-u48 v (- key 16)))
(defun %ntfs-key-namespace (v key) (aref v (+ key #x41)))
(defun %ntfs-key-name (v key) (%ntfs-utf16 v (+ key #x42) (aref v (+ key #x40))))
(defun %ntfs-key-directory-p (v key) (logtest (%ntfs-u32 v (+ key #x38)) #x10000000))

(defun %ntfs-upcase-unit (fs u)
  (let ((table (%nv-upcase fs)))
    (cond (table (%ntfs-u16 table (* 2 u)))
          ((<= 97 u 122) (- u 32))
          (t u))))

(defun %ntfs-compare-key (fs units v key)
  "-1, 0 or 1 as the upcased code units UNITS collate before, with or after the name in KEY."
  (let ((length (aref v (+ key #x40))) (start (+ key #x42)))
    (loop for k from 0
          for u in units
          do (when (>= k length) (return-from %ntfs-compare-key 1))
             (let ((w (%ntfs-upcase-unit fs (%ntfs-u16 v (+ start (* 2 k))))))
               (cond ((< u w) (return-from %ntfs-compare-key -1))
                     ((> u w) (return-from %ntfs-compare-key 1)))))
    (if (< (length units) length) -1 0)))

(defun %ntfs-lookup (fs n name)
  "The record number of the file NAME (case ignored, by the volume's $UpCase) in directory N, its
key's directory flag, or NIL."
  (let ((units (mapcar (lambda (u) (%ntfs-upcase-unit fs u)) (%ntfs-units name))))
    (multiple-value-bind (v header allocation size) (%ntfs-index fs n)
      (loop for depth from 0
            do (when (> depth 32) (%ntfs-error "index of file ~D is too deep" n))
               (let ((next nil))
                 (dolist (e (%ntfs-node-entries v header))
                   (destructuring-bind (key key-length flags subnode reference) e
                     (let ((order (if (or (logtest flags 2) (zerop key-length)) -1 (%ntfs-compare-key fs units v key))))
                       (when (zerop order) (return-from %ntfs-lookup (values reference (%ntfs-key-directory-p v key))))
                       (when (minusp order)
                         (unless subnode (return-from %ntfs-lookup nil))
                         (setq next subnode)
                         (return)))))
                 (unless next (return-from %ntfs-lookup nil))
                 (multiple-value-setq (v header) (%ntfs-index-node fs allocation size next)))))))

(defun %ntfs-split (rest)
  (let ((parts '()) (start 0))
    (loop (let* ((slash (position #\/ rest :start start))
                 (part (subseq rest start (or slash (length rest)))))
            (when (plusp (length part)) (push part parts))
            (if slash (setq start (+ slash 1)) (return (nreverse parts)))))))

(defun %ntfs-resolve (fs rest)
  "The record number of the file or directory REST (\"a/b.txt\", \"a/\", \"\" for the root), or NIL."
  (let ((n 5))
    (dolist (part (%ntfs-split rest) n)
      (unless (%ntfs-directory-record-p fs n) (return nil))
      (setq n (%ntfs-lookup fs n part))
      (unless n (return nil)))))

;;; ---- opening a volume

(defun %ntfs-record-size (byte cluster-bytes)
  "A size field of the boot sector: clusters when positive, else 2^-BYTE bytes."
  (if (< byte 128) (* byte cluster-bytes) (ash 1 (- 256 byte))))

(defun ntfs-boot-sector-p (sector)
  "True if SECTOR (octets) is an NTFS boot sector."
  (and (>= (length sector) 512) (= (aref sector 510) #x55) (= (aref sector 511) #xAA)
       (equal (map 'string #'code-char (subseq sector 3 11)) "NTFS    ")))

(defun ntfs-open (read sectors &key write flush)
  "Opens the NTFS volume of SECTORS 512-byte sectors that READ reads: (READ sector count) -> octets.
With WRITE, (WRITE sector octets), and FLUSH, ntfs-write.lisp may change it."
  (let ((boot (funcall read 0 1)))
    (unless (ntfs-boot-sector-p boot) (%ntfs-error "no NTFS boot sector"))
    (let* ((bps (%ntfs-u16 boot 11))
           (spc (let ((s (aref boot 13))) (if (> s 128) (ash 1 (- 256 s)) s)))
           (cb (* bps spc)))
      (unless (and (member bps '(512 1024 2048 4096)) (plusp spc) (<= cb (* 2 1024 1024)))
        (%ntfs-error "unsupported geometry: ~D-byte sectors, ~D per cluster" bps spc))
      (let* ((record-bytes (%ntfs-record-size (aref boot #x40) cb))
             (fs (%make-ntfs-volume :read read :sectors (min sectors (* (%ntfs-u64 boot #x28) (floor bps 512)))
                                    :cluster-bytes cb :record-bytes record-bytes
                                    :index-bytes (%ntfs-record-size (aref boot #x44) cb)
                                    :serial (%ntfs-u64 boot #x48) :write write :flush flush))
             (mft-lcn (%ntfs-u64 boot #x30)))
        (unless (member record-bytes '(1024 2048 4096)) (%ntfs-error "~D-byte MFT records" record-bytes))
        ;; record 0 from where the boot sector says the MFT starts; its $DATA locates the rest
        (let* ((first (%ntfs-fixup (%ntfs-read-bytes fs (* mft-lcn (floor cb 512)) (ceiling record-bytes 512))
                                   0 record-bytes "FILE"))
               (own (%ntfs-record-attributes (subseq first 0 record-bytes)))
               (data (or (%ntfs-merge (or (remove-if-not (lambda (a) (and (= (%ntfs-attr-type a) #x80)
                                                                          (string= (%ntfs-attr-name a) "")))
                                                         own)
                                          (%ntfs-error "the $MFT has no $DATA")))
                         nil)))
          (setf (%nv-mft fs) data)
          ;; an attribute list may spread the $MFT's runs over extension records: read them with
          ;; the runs known so far
          (when (find #x20 own :key #'%ntfs-attr-type)
            (setf (%nv-mft fs) (or (%ntfs-find (%ntfs-attributes fs 0) #x80) (%ntfs-error "the $MFT has no $DATA")))
            (clrhash (%nv-records fs))))
        (let ((upcase (%ntfs-find (%ntfs-attributes fs 10) #x80)))
          (when (and upcase (= (%ntfs-attr-data-size upcase) 131072))
            (setf (%nv-upcase fs) (%ntfs-attr-octets fs upcase))))
        (let ((volume (%ntfs-attributes fs 3)))
          (let ((name (%ntfs-find volume #x60)))
            (setf (%nv-label fs) (if name (%ntfs-utf16 (%ntfs-attr-value name) 0 (floor (length (%ntfs-attr-value name)) 2)) "")))
          (let ((info (%ntfs-find volume #x70)))
            (when info
              (let ((v (%ntfs-attr-value info)))
                (setf (%nv-version fs) (format nil "~D.~D" (aref v 8) (aref v 9))
                      (%nv-dirty fs) (logtest (%ntfs-u16 v 10) 1))))))
        (unless (%ntfs-directory-record-p fs 5) (%ntfs-error "the root directory is not a directory"))
        fs))))

;;; ---- the operations of a mount handler

(defun ntfs-volume-label (fs) (%nv-label fs))
(defun ntfs-volume-dirty-p (fs) (%nv-dirty fs))
(defun ntfs-volume-version (fs) (%nv-version fs))
(defun ntfs-volume-bytes (fs) (* 512 (%nv-sectors fs)))

(defun %ntfs-file-record (fs rest)
  (let ((n (%ntfs-resolve fs rest)))
    (and n (not (%ntfs-directory-record-p fs n)) n)))

(defun %ntfs-write-time (fs n)
  (let ((si (%ntfs-find (%ntfs-attributes fs n) #x10)))
    (and si (%ntfs-universal-time (%ntfs-u64 (%ntfs-attr-value si) 8)))))

(defun ntfs-file-date (fs rest)
  "The write date (universal time) of the file REST, or NIL when there is none."
  (let ((n (%ntfs-file-record fs rest)))
    (and n (%ntfs-write-time fs n))))

(defun ntfs-file (fs rest)
  "(octets . write-date) of the file REST (its unnamed data stream), or NIL when there is none."
  (let ((n (%ntfs-file-record fs rest)))
    (when n
      (let* ((attributes (%ntfs-attributes fs n))
             (data (or (%ntfs-find attributes #x80)
                       (%ntfs-error "~A has no data stream (a reparse point?)" rest))))
        (cons (%ntfs-attr-octets fs data) (%ntfs-write-time fs n))))))

(defun ntfs-directory-p (fs rest)
  (let ((n (%ntfs-resolve fs rest)))
    (and n (%ntfs-directory-record-p fs n))))

(defun ntfs-directory (fs rest)
  "The entries of the directory REST: (name directory-p record) in index order, without the DOS
names of files that have long ones, nor the metadata files ($MFT ... $Extend) of the root."
  (let ((n (%ntfs-resolve fs rest)) (entries '()))
    (unless (and n (%ntfs-directory-record-p fs n)) (%ntfs-error "no directory ~A" rest))
    (%ntfs-map-directory fs n
                         (lambda (v key)
                           (let ((record (%ntfs-key-record v key)))
                             (unless (or (= (%ntfs-key-namespace v key) 2) (and (= n 5) (< record 16)))
                               (push (list (%ntfs-key-name v key) (%ntfs-key-directory-p v key) record) entries)))))
    (nreverse entries)))

(defun ntfs-files (fs rest recursive)
  "The rests of the files in the directory REST, and in its subdirectories when RECURSIVE."
  (let ((prefix (if (or (string= rest "") (char= (char rest (- (length rest) 1)) #\/)) rest (concatenate 'string rest "/"))))
    (when (ntfs-directory-p fs prefix)
      (loop for (name directory-p) in (ntfs-directory fs prefix)
            if directory-p
              when recursive append (ntfs-files fs (concatenate 'string prefix name "/") t) end
            else collect (concatenate 'string prefix name)))))
