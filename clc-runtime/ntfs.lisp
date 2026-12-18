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

(defun signal-ntfs-error (format &rest arguments)
  "Signal an NTFS-ERROR using FORMAT and ARGUMENTS to describe the problem."
  (error 'ntfs-error :format-control format :format-arguments arguments))

;;; ---- octets (little-endian fields: bytes.lisp)

(defun ntfs-octets (n)
  "Allocate a fresh vector of N zero octets for NTFS data."
  (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

(defun ntfs-signed (v i n)
  "The N-byte two's complement integer at I of V."
  (let ((x 0))
    (do ((k (- n 1) (- k 1))) ((< k 0)) (setq x (+ (ash x 8) (aref v (+ i k)))))
    (if (and (plusp n) (logbitp 7 (aref v (+ i n -1)))) (- x (ash 1 (* 8 n))) x)))

(defun ntfs-magic? (v i magic)
  "Test whether the four bytes of V at I match the first four characters of MAGIC."
  (dotimes (k 4 t)
    (unless (= (aref v (+ i k)) (char-code (char magic k))) (return nil))))

(defun ntfs-utf16 (v start count)
  "The COUNT UTF-16LE code units at START of V as a string (surrogate pairs joined)."
  (let ((chars '()) (k 0))
    (do () ((>= k count))
      (let ((u (u16 v (+ start (* 2 k)))))
        (incf k)
        (if (and (<= #xD800 u #xDBFF) (< k count))
            (let ((low (u16 v (+ start (* 2 k)))))
              (if (<= #xDC00 low #xDFFF)
                  (progn (incf k) (push (code-char (+ #x10000 (ash (- u #xD800) 10) (- low #xDC00))) chars))
                  (push (code-char u) chars)))
            (push (code-char u) chars))))
    (coerce (nreverse chars) 'string)))

(defun ntfs-units (string)
  "STRING as a list of UTF-16 code units."
  (let ((units '()))
    (map nil (lambda (ch)
               (let ((c (char-code ch)))
                 (if (< c #x10000)
                     (push c units)
                     (let ((c (- c #x10000)))
                       (push (+ #xD800 (ash c -10)) units)
                       (push (+ #xDC00 (logand c #x3FF)) units)))))
         string)
    (nreverse units)))

(defun ntfs-universal-time (filetime)
  "A FILETIME (100 ns units since 1601) as a universal time (seconds since 1900)."
  (- (floor filetime 10000000) 9435484800))

;;; ---- the volume

(defstruct (ntfs-volume (:conc-name ntfs-volume/)
                        (:predicate ntfs-volume?) (:constructor make-ntfs-volume) (:copier nil))
  "An NTFS volume over 512-byte sector I/O, with its geometry, $MFT mapping and cache of fixed-up
records. A writable session also tracks allocation bitmaps and whether changes have begun."
  (read nil :read-only t)                                  ; (READ sector count) -> octets, 512-byte sectors
  (sectors nil :read-only t)                               ; the volume's size in 512-byte sectors
  (cluster-bytes nil :read-only t) (record-bytes nil :read-only t) (index-bytes nil :read-only t)
  mft                                   ; the $MFT's $DATA attribute
  upcase                                ; $UpCase's 65536 code units, an octet vector, or NIL
  label version dirty (serial nil :read-only t)
  (records (make-hash-table) :read-only t)           ; record number -> its octets, fixups applied
  ;; writing (ntfs-write.lisp)
  (write nil)                           ; (WRITE sector octets), or NIL: read-only
  (flush nil :read-only t)                           ; (FLUSH): makes the writes durable
  (changing nil)                        ; true once the first change began (dirty flag set)
  (bitmap nil)                          ; $Bitmap's $DATA attribute
  (bitmap-blocks (make-hash-table) :read-only t)     ; its clusters read so far: index -> octets
  (dirty-bitmap '())                    ; the indexes of those changed
  (mft-bitmap nil)                      ; the $MFT's $BITMAP, octets
  (mft-bitmap-dirty nil)
  (next-lcn 0))                         ; where the next cluster search starts

(defun ntfs-read-bytes (fs sector count)
  "Read COUNT sectors from SECTOR on FS, requiring exactly 512 bytes per sector."
  (let ((bytes (funcall (ntfs-volume/read fs) sector count)))
    (unless (= (length bytes) (* 512 count)) (signal-ntfs-error "short read at sector ~D" sector))
    bytes))

(defun ntfs-fixup (v start size magic)
  "Checks the magic and the update sequence of the multi-sector record of SIZE bytes at START of V,
then puts back the bytes the sequence number stands in for, at the end of each 512-byte stride."
  (unless (ntfs-magic? v start magic) (signal-ntfs-error "no ~A record" magic))
  (let* ((usa (+ start (u16 v (+ start 4)))) (count (u16 v (+ start 6)))
         (usn (u16 v usa)))
    (unless (= (- count 1) (floor size 512)) (signal-ntfs-error "~A record with ~D update sequence entries" magic count))
    (do ((k 1 (+ k 1))) ((>= k count))
      (let ((end (+ start (* 512 k) -2)))
        (unless (= (u16 v end) usn) (signal-ntfs-error "~A record torn at its sector ~D" magic (- k 1)))
        (setf (aref v end) (aref v (+ usa (* 2 k))) (aref v (+ end 1)) (aref v (+ usa (* 2 k) 1)))))
    v))

;;; ---- attributes

(defstruct (ntfs-attr (:conc-name ntfs-attr/) (:predicate ntfs-attr?) (:copier nil))
  "An NTFS attribute with resident value octets or nonresident runs. Each run gives a virtual
cluster number, cluster count and logical cluster number (NIL for a sparse run). Sizes are bytes."
  (type nil :read-only t) (name nil :read-only t) (flags nil :read-only t) (id nil :read-only t)
  value                                 ; a resident attribute's octets
  runs                                  ; a non-resident one's: a vector of (vcn count lcn), LCN NIL when sparse
  (start-vcn 0) data-size initialized-size (compression-unit 0))

(defun ntfs-attr-resident? (a)
  "Test whether attribute A is represented without an external run list."
  (null (ntfs-attr/runs a)))

(defun ntfs-decode-runs (v i start-vcn)
  "The runs of the runlist at I of V, starting at START-VCN: a list of (vcn count lcn)."
  (let next ((i i) (vcn start-vcn) (lcn 0) (runs '()))
    (let ((h (aref v i)))
      (if (zerop h)
          (nreverse runs)
          (let* ((ls (logand h 15)) (os (ash h -4))
                 (count (ntfs-signed v (+ i 1) ls)))
            (when (or (zerop ls) (<= count 0)) (signal-ntfs-error "bad runlist"))
            (if (zerop os)
                (next (+ i 1 ls os) (+ vcn count) lcn (cons (list vcn count nil) runs))
                (let ((lcn (+ lcn (ntfs-signed v (+ i 1 ls) os))))
                  (next (+ i 1 ls os) (+ vcn count) lcn (cons (list vcn count lcn) runs)))))))))

(defun ntfs-record-attributes (v)
  "The attributes of the MFT record V, in order; a non-resident one carries its runs as a list."
  (let ((i (u16 v #x14)) (attributes '()))
    (do () (nil)
      (let ((type (little-endian-u32 v i)))
        (when (or (= type #xFFFFFFFF) (>= i (- (length v) 8))) (return (nreverse attributes)))
        (let* ((length (little-endian-u32 v (+ i 4)))
               (name-length (aref v (+ i 9)))
               (name (if (zerop name-length) "" (ntfs-utf16 v (+ i (u16 v (+ i 10))) name-length)))
               (a (make-ntfs-attr :type type :name name :flags (u16 v (+ i 12)) :id (u16 v (+ i 14)))))
          (when (or (< length 24) (> (+ i length) (length v))) (signal-ntfs-error "bad attribute length ~D" length))
          (if (zerop (aref v (+ i 8)))
              (let ((o (+ i (u16 v (+ i 20)))))
                (setf (ntfs-attr/value a) (subseq v o (+ o (little-endian-u32 v (+ i 16))))))
              (let ((start (u64 v (+ i 16))))
                (setf (ntfs-attr/start-vcn a) start
                      (ntfs-attr/runs a) (ntfs-decode-runs v (+ i (u16 v (+ i 32))) start)
                      (ntfs-attr/compression-unit a) (u16 v (+ i 34))
                      (ntfs-attr/data-size a) (u64 v (+ i 48))
                      (ntfs-attr/initialized-size a) (u64 v (+ i 56)))))
          (push a attributes)
          (setq i (+ i length)))))))

(defun ntfs-merge (pieces)
  "One attribute from the PIECES (same type and name) an attribute list spread over records: the
runs of all in VCN order, the sizes of the first."
  (let* ((pieces (sort (copy-list pieces) #'< :key #'ntfs-attr/start-vcn))
         (first (first pieces)))
    (if (ntfs-attr-resident? first)
        first
        (make-ntfs-attr :type (ntfs-attr/type first) :name (ntfs-attr/name first) :flags (ntfs-attr/flags first)
                         :id (ntfs-attr/id first)
                         :runs (coerce (fold-right (lambda (p runs) (append (ntfs-attr/runs p) runs)) pieces '())
                                       'vector)
                         :data-size (ntfs-attr/data-size first) :initialized-size (ntfs-attr/initialized-size first)
                         :compression-unit (ntfs-attr/compression-unit first)))))

(defun ntfs-group (attributes)
  "ATTRIBUTES with the pieces of each (type . name) merged."
  (let ((groups '()))
    (dolist (a attributes)
      (let ((g (find-if (lambda (g) (and (= (ntfs-attr/type (first g)) (ntfs-attr/type a))
                                         (string= (ntfs-attr/name (first g)) (ntfs-attr/name a))))
                        groups)))
        (if g (nconc g (list a)) (push (list a) groups))))
    (mapcar #'ntfs-merge (nreverse groups))))

;;; ---- reading streams

(defun ntfs-lcn-at (a vcn)
  "The LCN of cluster VCN of the non-resident A (NIL when sparse), and how many clusters from there
the run goes on."
  (let* ((runs (ntfs-attr/runs a)) (low 0) (high (- (length runs) 1)))
    (do () ((> low high))
      (let* ((mid (floor (+ low high) 2)) (r (aref runs mid)))
        (cond ((< vcn (first r)) (setq high (- mid 1)))
              ((>= vcn (+ (first r) (second r))) (setq low (+ mid 1)))
              (t (let ((k (- vcn (first r))))
                   (return-from ntfs-lcn-at (values (and (third r) (+ (third r) k)) (- (second r) k))))))))
    (values nil 1)))                    ; beyond the runs: unallocated

(defun ntfs-read-clusters (fs a vcn count out start)
  "Reads COUNT clusters of A from VCN into OUT at START, as much of them as OUT holds (sparse ones are
left as they are: zeros), at most 256 clusters a device read."
  (let ((cb (ntfs-volume/cluster-bytes fs)))
    (do () ((not (and (plusp count) (< start (length out)))))
      (multiple-value-bind (lcn run) (ntfs-lcn-at a vcn)
        (let ((n (min run count 256)))
          (when lcn
            (replace out (ntfs-read-bytes fs (* lcn (floor cb 512)) (* n (floor cb 512))) :start1 start))
          (setq vcn (+ vcn n) count (- count n) start (+ start (* n cb))))))))

(defun ntfs-read-range (fs a start count)
  "COUNT bytes of the uncompressed attribute A from byte START, zeros past its initialized size."
  (let ((out (ntfs-octets count)))
    (if (ntfs-attr-resident? a)
        (let ((v (ntfs-attr/value a)))
          (replace out v :start2 (min start (length v))))
        (let* ((cb (ntfs-volume/cluster-bytes fs))
               (offset (mod start cb))
               (clusters (ceiling (+ offset count) cb)))
          (when (plusp count)
            (if (zerop offset)
                (ntfs-read-clusters fs a (floor start cb) clusters out 0)   ; straight into OUT
                (let ((buffer (ntfs-octets (* clusters cb))))
                  (ntfs-read-clusters fs a (floor start cb) clusters buffer 0)
                  (replace out buffer :start2 offset))))
          (let ((valid (- (ntfs-attr/initialized-size a) start)))
            (when (< valid count) (fill out 0 :start (max 0 valid))))
          out))))

(defun ntfs-lznt1 (in in-end out start end)
  "Decompresses the LZNT1 chunks of IN (below IN-END) into OUT from START below END; each chunk is
4096 bytes of output, the part a short chunk does not write left as zeros."
  (let ((ip 0) (op start))
    (do () ((not (and (<= (+ ip 2) in-end) (< op end))))
      (let ((h (u16 in ip)))
        (when (zerop h) (return))
        (let* ((chunk-end (min in-end (+ ip 3 (logand h #xFFF))))
               (chunk-start op) (chunk-limit (min end (+ op 4096))))
          (setq ip (+ ip 2))
          (if (logbitp 15 h)
              (do () ((not (and (< ip chunk-end) (< op chunk-limit))))
                (let ((flags (aref in ip)))
                  (setq ip (+ ip 1))
                  (dotimes (bit 8)
                    (when (or (>= ip chunk-end) (>= op chunk-limit)) (return))
                    (if (logbitp bit flags)
                        (let ((token (u16 in ip)) (shift 12) (mask #xFFF))
                          (setq ip (+ ip 2))
                          (do ((i (- op chunk-start 1) (ash i -1))) ((< i #x10))
                            (setq shift (- shift 1) mask (ash mask -1)))
                          (let ((back (+ (ash token (- shift)) 1)))
                            (when (> back (- op chunk-start)) (signal-ntfs-error "bad LZNT1 back reference"))
                            (dotimes (k (+ (logand token mask) 3))
                              (when (>= op chunk-limit) (return))
                              (setf (aref out op) (aref out (- op back)))
                              (setq op (+ op 1)))))
                        (progn (setf (aref out op) (aref in ip))
                               (setq ip (+ ip 1) op (+ op 1)))))))
              (let ((n (min (- chunk-end ip) (- chunk-limit op))))
                (replace out in :start1 op :start2 ip :end2 (+ ip n))))
          (setq ip chunk-end op chunk-limit))))))

(defun ntfs-attr-octets (fs a)
  "The whole value of the attribute A, decompressed."
  (cond ((ntfs-attr-resident? a) (copy-seq (ntfs-attr/value a)))
        ((logtest (ntfs-attr/flags a) #x4000) (signal-ntfs-error "the file is encrypted"))
        ((and (logtest (ntfs-attr/flags a) #x0001) (plusp (ntfs-attr/compression-unit a)))
         (let* ((cb (ntfs-volume/cluster-bytes fs)) (size (ntfs-attr/data-size a))
                (unit (ash 1 (ntfs-attr/compression-unit a))) (unit-bytes (* unit cb))
                (out (ntfs-octets (* unit-bytes (ceiling size unit-bytes)))))
           (let ((clusters (floor (length out) cb)))
             (do ((vcn 0 (+ vcn unit))) ((>= vcn clusters))
               (let ((start (* vcn cb))
                     (allocated 0))
                 (dotimes (k unit) (when (ntfs-lcn-at a (+ vcn k)) (incf allocated)))
                 (cond ((= allocated unit) (ntfs-read-clusters fs a vcn unit out start))
                       ((plusp allocated)
                        (let ((in (ntfs-octets (* allocated cb))))
                          (ntfs-read-clusters fs a vcn allocated in 0)
                          (ntfs-lznt1 in (length in) out start (+ start unit-bytes))))))))
           (let ((valid (ntfs-attr/initialized-size a)))
             (when (< valid size) (fill out 0 :start valid)))
           (subseq out 0 size)))
        (t (ntfs-read-range fs a 0 (ntfs-attr/data-size a)))))

;;; ---- MFT records

(defun ntfs-record (fs n)
  "MFT record N's octets, fixups applied; an error unless it is in use."
  (let ((cache (ntfs-volume/records fs)))
    (or (gethash n cache)
        (let* ((size (ntfs-volume/record-bytes fs))
               (v (ntfs-fixup (ntfs-read-range fs (ntfs-volume/mft fs) (* n size) size) 0 size "FILE")))
          (unless (logtest (u16 v #x16) 1) (signal-ntfs-error "MFT record ~D is not in use" n))
          (when (>= (hash-table-count cache) 4096) (clrhash cache))
          (setf (gethash n cache) v)))))

(defun ntfs-attributes (fs n)
  "The attributes of file N, from its base record and the records its attribute list names."
  (let* ((v (ntfs-record fs n))
         (own (ntfs-record-attributes v))
         (list (find #x20 own :key #'ntfs-attr/type)))
    (if (null list)
        (ntfs-group own)
        (let* ((entries (ntfs-attr-octets fs list))
               (records (let ((rs '()) (i 0))
                          (do () ((>= (+ i 26) (length entries)))
                            (let ((length (u16 entries (+ i 4))) (r (u48 entries (+ i 16))))
                              (when (zerop length) (return))
                              (unless (or (= r n) (member r rs)) (push r rs))
                              (setq i (+ i length))))
                          (nreverse rs))))
          ;; the record attributes' lists are fresh: MAPCAN may splice them
          (ntfs-group (append (remove list own)
                               (mapcan (lambda (r)
                                         (remove #x20 (ntfs-record-attributes (ntfs-record fs r))
                                                 :key #'ntfs-attr/type))
                                       records)))))))

(defun ntfs-find (attributes type &optional (name ""))
  "Return the first attribute matching TYPE and NAME, defaulting to the unnamed stream, or NIL."
  (find-if (lambda (a) (and (= (ntfs-attr/type a) type) (string= (ntfs-attr/name a) name))) attributes))

(defun ntfs-directory-record? (fs n)
  "Test the directory flag in the header of MFT record N on FS."
  (logtest (u16 (ntfs-record fs n) #x16) 2))

;;; ---- directories ($I30 indexes)

(defun ntfs-node-entries (v header)
  "The entries of the index node whose header is at HEADER of V: a list of (key-offset key-length
flags subnode-vcn record-number); the record number excludes the file reference's sequence
bits, and the last entry has no key."
  (let ((i (+ header (little-endian-u32 v header))) (end (+ header (little-endian-u32 v (+ header 4)))) (entries '()))
    (do () (nil)
      (when (> (+ i 16) end) (signal-ntfs-error "index node without its last entry"))
      (let* ((length (u16 v (+ i 8))) (flags (u16 v (+ i 12))))
        (when (< length 16) (signal-ntfs-error "bad index entry length ~D" length))
        (push (list (+ i 16) (u16 v (+ i 10)) flags
                    (and (logtest flags 1) (u64 v (+ i length -8)))
                    (u48 v i))
              entries)
        (when (logtest flags 2) (return (nreverse entries)))
        (setq i (+ i length))))))

(defun ntfs-index (fs n)
  "The index of directory N: its root node (octets and header offset), the $INDEX_ALLOCATION
attribute or NIL, and the index record size."
  (let* ((attributes (ntfs-attributes fs n))
         (root (or (ntfs-find attributes #x90 "$I30") (signal-ntfs-error "file ~D is not a directory" n))))
    (values (ntfs-attr/value root) 16 (ntfs-find attributes #xA0 "$I30") (little-endian-u32 (ntfs-attr/value root) 8))))

(defun ntfs-index-node (fs allocation size vcn)
  "The INDX record at VCN of ALLOCATION: its octets, fixups applied, and its node header's offset."
  (unless allocation (signal-ntfs-error "index entry points below a node without allocation"))
  (let* ((unit (if (< size (ntfs-volume/cluster-bytes fs)) 512 (ntfs-volume/cluster-bytes fs)))
         (v (ntfs-fixup (ntfs-read-range fs allocation (* vcn unit) size) 0 size "INDX")))
    (values v 24)))

(defun ntfs-map-directory (fs n function)
  "Calls FUNCTION with the key octets and key offset of each entry of directory N, in index order."
  (multiple-value-bind (root header allocation size) (ntfs-index fs n)
    (labels ((walk (v header depth)
               (when (> depth 32) (signal-ntfs-error "index of file ~D is too deep" n))
               (dolist (e (ntfs-node-entries v header))
                 (destructuring-bind (key key-length flags subnode reference) e
                   (declare (ignore reference))
                   (when subnode
                     (multiple-value-bind (cv ch) (ntfs-index-node fs allocation size subnode)
                       (walk cv ch (+ depth 1))))
                   (unless (or (logtest flags 2) (zerop key-length)) (funcall function v key))))))
      (walk root header 0))))

(defun ntfs-key-record (v key)
  "Return the 48-bit MFT record number from the index entry preceding KEY in V."
  (u48 v (- key 16)))
(defun ntfs-key-namespace (v key)
  "Return the file-name namespace byte of the directory key at KEY in V."
  (aref v (+ key #x41)))
(defun ntfs-key-name (v key)
  "Decode the UTF-16LE file name in the directory key at KEY in V."
  (ntfs-utf16 v (+ key #x42) (aref v (+ key #x40))))
(defun ntfs-key-directory? (v key)
  "Test the directory bit in the file attributes of the index key at KEY in V."
  (logtest (little-endian-u32 v (+ key #x38)) #x10000000))

(defun ntfs-upcase-unit (fs u)
  "Map UTF-16 unit U through FS's $UpCase table, falling back to ASCII uppercasing without it."
  (let ((table (ntfs-volume/upcase fs)))
    (cond (table (u16 table (* 2 u)))
          ((<= 97 u 122) (- u 32))
          (t u))))

(defun ntfs-compare-key (fs units v key)
  "-1, 0 or 1 as the upcased code units UNITS collate before, with or after the name in KEY."
  (let ((length (aref v (+ key #x40))) (start (+ key #x42)))
    (do ((k 0 (+ k 1)) (rest units (cdr rest))) ((endp rest))
      (when (>= k length) (return-from ntfs-compare-key 1))
      (let ((u (car rest))
            (w (ntfs-upcase-unit fs (u16 v (+ start (* 2 k))))))
        (cond ((< u w) (return-from ntfs-compare-key -1))
              ((> u w) (return-from ntfs-compare-key 1)))))
    (if (< (length units) length) -1 0)))

(defun ntfs-lookup (fs n name)
  "The record number of the file NAME (case ignored, by the volume's $UpCase) in directory N, its
key's directory flag, or NIL."
  (let ((units (mapcar (lambda (u) (ntfs-upcase-unit fs u)) (ntfs-units name))))
    (multiple-value-bind (v header allocation size) (ntfs-index fs n)
      (do ((depth 0 (+ depth 1))) (nil)
        (when (> depth 32) (signal-ntfs-error "index of file ~D is too deep" n))
        (let ((next nil))
          (dolist (e (ntfs-node-entries v header))
            (destructuring-bind (key key-length flags subnode reference) e
              (let ((order (if (or (logtest flags 2) (zerop key-length)) -1 (ntfs-compare-key fs units v key))))
                (when (zerop order) (return-from ntfs-lookup (values reference (ntfs-key-directory? v key))))
                (when (minusp order)
                  (unless subnode (return-from ntfs-lookup nil))
                  (setq next subnode)
                  (return)))))
          (unless next (return-from ntfs-lookup nil))
          (multiple-value-setq (v header) (ntfs-index-node fs allocation size next)))))))

(defun ntfs-split (rest)
  "Return the nonempty slash-separated components of REST in path order."
  (let next ((start 0) (parts '()))
    (let* ((slash (position #\/ rest :start start))
           (part (subseq rest start (or slash (length rest))))
           (parts (if (plusp (length part)) (cons part parts) parts)))
      (if slash (next (+ slash 1) parts) (nreverse parts)))))

(defun ntfs-resolve (fs rest)
  "The record number of the file or directory REST (\"a/b.txt\", \"a/\", \"\" for the root), or NIL."
  (let ((n 5))
    (dolist (part (ntfs-split rest) n)
      (unless (ntfs-directory-record? fs n) (return nil))
      (setq n (ntfs-lookup fs n part))
      (unless n (return nil)))))

;;; ---- opening a volume

(defun ntfs-record-size (byte cluster-bytes)
  "A size field of the boot sector: clusters when positive, else 2^-BYTE bytes."
  (if (< byte 128) (* byte cluster-bytes) (ash 1 (- 256 byte))))

(defun ntfs-boot-sector? (sector)
  "True if SECTOR (octets) is an NTFS boot sector."
  (and (>= (length sector) 512) (= (aref sector 510) #x55) (= (aref sector 511) #xAA)
       (equal (map 'string #'code-char (subseq sector 3 11)) "NTFS    ")))

(defun ntfs-open (read sectors &key write flush)
  "Opens the NTFS volume of SECTORS 512-byte sectors that READ reads: (READ sector count) -> octets.
With WRITE, (WRITE sector octets), and FLUSH, ntfs-write.lisp may change it."
  (let ((boot (funcall read 0 1)))
    (unless (ntfs-boot-sector? boot) (signal-ntfs-error "no NTFS boot sector"))
    (let* ((bps (u16 boot 11))
           (spc (let ((s (aref boot 13))) (if (> s 128) (ash 1 (- 256 s)) s)))
           (cb (* bps spc)))
      (unless (and (member bps '(512 1024 2048 4096)) (plusp spc) (<= cb (* 2 1024 1024)))
        (signal-ntfs-error "unsupported geometry: ~D-byte sectors, ~D per cluster" bps spc))
      (let* ((record-bytes (ntfs-record-size (aref boot #x40) cb))
             (fs (make-ntfs-volume :read read :sectors (min sectors (* (u64 boot #x28) (floor bps 512)))
                                    :cluster-bytes cb :record-bytes record-bytes
                                    :index-bytes (ntfs-record-size (aref boot #x44) cb)
                                    :serial (u64 boot #x48) :write write :flush flush))
             (mft-lcn (u64 boot #x30)))
        (unless (member record-bytes '(1024 2048 4096)) (signal-ntfs-error "~D-byte MFT records" record-bytes))
        ;; record 0 from where the boot sector says the MFT starts; its $DATA locates the rest
        (let* ((first (ntfs-fixup (ntfs-read-bytes fs (* mft-lcn (floor cb 512)) (ceiling record-bytes 512))
                                   0 record-bytes "FILE"))
               (own (ntfs-record-attributes (subseq first 0 record-bytes)))
               (data (or (ntfs-merge (or (remove-if-not (lambda (a) (and (= (ntfs-attr/type a) #x80)
                                                                          (string= (ntfs-attr/name a) "")))
                                                         own)
                                          (signal-ntfs-error "the $MFT has no $DATA")))
                         nil)))
          (setf (ntfs-volume/mft fs) data)
          ;; an attribute list may spread the $MFT's runs over extension records: read them with
          ;; the runs known so far
          (when (find #x20 own :key #'ntfs-attr/type)
            (setf (ntfs-volume/mft fs) (or (ntfs-find (ntfs-attributes fs 0) #x80) (signal-ntfs-error "the $MFT has no $DATA")))
            (clrhash (ntfs-volume/records fs))))
        (let ((upcase (ntfs-find (ntfs-attributes fs 10) #x80)))
          (when (and upcase (= (ntfs-attr/data-size upcase) 131072))
            (setf (ntfs-volume/upcase fs) (ntfs-attr-octets fs upcase))))
        (let ((volume (ntfs-attributes fs 3)))
          (let ((name (ntfs-find volume #x60)))
            (setf (ntfs-volume/label fs) (if name (ntfs-utf16 (ntfs-attr/value name) 0 (floor (length (ntfs-attr/value name)) 2)) "")))
          (let ((info (ntfs-find volume #x70)))
            (when info
              (let ((v (ntfs-attr/value info)))
                (setf (ntfs-volume/version fs) (format nil "~D.~D" (aref v 8) (aref v 9))
                      (ntfs-volume/dirty fs) (logtest (u16 v 10) 1))))))
        (unless (ntfs-directory-record? fs 5) (signal-ntfs-error "the root directory is not a directory"))
        fs))))

;;; ---- the operations of a mount handler

(defun ntfs-volume-label (fs)
  "Return the volume label read when FS was opened."
  (ntfs-volume/label fs))
(defun ntfs-volume-dirty? (fs)
  "Report the dirty flag read at open time, not the state of the current write session."
  (ntfs-volume/dirty fs))
(defun ntfs-volume-version (fs)
  "Return the NTFS major.minor version string read from FS's volume information."
  (ntfs-volume/version fs))
(defun ntfs-volume-bytes (fs)
  "Return FS's sector count expressed in bytes."
  (* 512 (ntfs-volume/sectors fs)))

(defun ntfs-file-record (fs rest)
  "Resolve REST to a non-directory MFT record number on FS, or return NIL."
  (let ((n (ntfs-resolve fs rest)))
    (and n (not (ntfs-directory-record? fs n)) n)))

(defun ntfs-write-time (fs n)
  "Read record N's last write time from $STANDARD_INFORMATION as universal time, or NIL if that
attribute is absent."
  (let ((si (ntfs-find (ntfs-attributes fs n) #x10)))
    (and si (ntfs-universal-time (u64 (ntfs-attr/value si) 8)))))

(defun ntfs-file-date (fs rest)
  "The write date (universal time) of the file REST, or NIL when there is none."
  (let ((n (ntfs-file-record fs rest)))
    (and n (ntfs-write-time fs n))))

(defun ntfs-file (fs rest)
  "(octets . write-date) of the file REST (its unnamed data stream), or NIL when there is none."
  (let ((n (ntfs-file-record fs rest)))
    (when n
      (let* ((attributes (ntfs-attributes fs n))
             (data (or (ntfs-find attributes #x80)
                       (signal-ntfs-error "~A has no data stream (a reparse point?)" rest))))
        (cons (ntfs-attr-octets fs data) (ntfs-write-time fs n))))))

(defun ntfs-directory? (fs rest)
  "Test whether REST resolves to a directory record on FS."
  (let ((n (ntfs-resolve fs rest)))
    (and n (ntfs-directory-record? fs n))))

(defun ntfs-directory (fs rest)
  "The entries of the directory REST: (name directory-p record) in index order, without the DOS
names of files that have long ones, nor the metadata files ($MFT ... $Extend) of the root."
  (let ((n (ntfs-resolve fs rest)) (entries '()))
    (unless (and n (ntfs-directory-record? fs n)) (signal-ntfs-error "no directory ~A" rest))
    (ntfs-map-directory fs n
                         (lambda (v key)
                           (let ((record (ntfs-key-record v key)))
                             (unless (or (= (ntfs-key-namespace v key) 2) (and (= n 5) (< record 16)))
                               (push (list (ntfs-key-name v key) (ntfs-key-directory? v key) record) entries)))))
    (nreverse entries)))

(defun ntfs-files (fs rest recursive)
  "The rests of the files in the directory REST, and in its subdirectories when RECURSIVE."
  (let ((prefix (if (or (string= rest "") (char= (char rest (- (length rest) 1)) #\/)) rest (concatenate 'string rest "/"))))
    (when (ntfs-directory? fs prefix)
      ;; the lists spliced are fresh: a subdirectory's files, or a new one-element list
      (mapcan (lambda (entry)
                (let ((name (first entry)) (directory-p (second entry)))
                  (cond ((not directory-p) (list (concatenate 'string prefix name)))
                        (recursive (ntfs-files fs (concatenate 'string prefix name "/") t))
                        (t '()))))
              (ntfs-directory fs prefix)))))
