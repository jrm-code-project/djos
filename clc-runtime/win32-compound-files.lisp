;;; -*- mode: lisp; -*-
;;;; Compound files for Win32 programs (D166): the Compound File Binary format (MS-CFB) written from a storage's
;;;; W-STORAGE-NODE tree (CFB-OCTETS) and read back into one (CFB-NODE); root storages backed by a file
;;;; (StgCreateDocfile, StgOpenStorage) or an ILockBytes (StgCreateDocfileOnILockBytes, StgOpenStorageOnILockBytes),
;;;; written through in direct mode and at Commit in transacted mode.

(in-package "DJOS-SYSTEM")

;;; ---- the format (MS-CFB): version 3, 512-byte sectors, a mini stream of 64-byte sectors below 4096 bytes

(defconstant +cfb-end-of-chain+ #xFFFFFFFE "A sector chain's end (ENDOFCHAIN).")
(defconstant +cfb-free-sector+ #xFFFFFFFF "A free sector, and an entry with no sibling or child (NOSTREAM).")
(defconstant +cfb-fat-sector+ #xFFFFFFFD "A sector of the FAT itself (FATSECT).")
(defconstant +cfb-difat-sector+ #xFFFFFFFC "A sector of the DIFAT (DIFSECT).")
(defconstant +cfb-mini-cutoff+ 4096 "Streams shorter than this live in the mini stream.")

(defparameter +cfb-signature+ '(#xD0 #xCF #x11 #xE0 #xA1 #xB1 #x1A #xE1) "A compound file's first eight bytes.")

(defun cfb-u16 (octets at)
  "The little-endian 16-bit number at AT of OCTETS."
  (logior (aref octets at) (ash (aref octets (1+ at)) 8)))

(defun cfb-u32 (octets at)
  "The little-endian 32-bit number at AT of OCTETS."
  (logior (cfb-u16 octets at) (ash (cfb-u16 octets (+ at 2)) 16)))

(defun cfb-put-u16 (octets at value)
  "Store VALUE's low 16 bits little-endian at AT of OCTETS."
  (setf (aref octets at) (ldb (byte 8 0) value) (aref octets (1+ at)) (ldb (byte 8 8) value)))

(defun cfb-put-u32 (octets at value)
  "Store VALUE's low 32 bits little-endian at AT of OCTETS."
  (cfb-put-u16 octets at (ldb (byte 16 0) value))
  (cfb-put-u16 octets (+ at 2) (ldb (byte 16 16) value)))

(defun cfb-put-u64 (octets at value)
  "Store VALUE's low 64 bits little-endian at AT of OCTETS."
  (cfb-put-u32 octets at (ldb (byte 32 0) value))
  (cfb-put-u32 octets (+ at 4) (ldb (byte 32 32) value)))

(defun cfb-octets? (octets)
  "Whether OCTETS begin as a compound file does."
  (and (>= (length octets) 512)
       (every (lambda (byte k) (= byte (aref octets k))) +cfb-signature+ '(0 1 2 3 4 5 6 7))))

(defstruct (cfb-entry (:conc-name cfb-entry/) (:constructor make-cfb-entry (name type contents)) (:copier nil))
  "A directory entry being written: NAME, TYPE (5 root, 1 storage, 2 stream), CONTENTS (a W-STORAGE-NODE or a
W-STREAM-STORE), its tree links LEFT, RIGHT and CHILD (indices, or NOSTREAM), COLOR (0 red, 1 black), and where its
bytes went: START and SIZE."
  (name "" :read-only t) (type 0 :read-only t) (contents nil :read-only t)
  (left +cfb-free-sector+) (right +cfb-free-sector+) (child +cfb-free-sector+) (color 1)
  (start +cfb-end-of-chain+) (size 0))

(defun cfb-stream-size (store)
  "The size of the stream STORE."
  (w-stream-store/size store))

(defun cfb-tree (indices entries depth deepest)
  "Make the entries at INDICES (sorted in a compound file's order) a balanced binary tree, the middle one its root;
red at DEEPEST (below the root), black above, so that every path has the same black nodes.  The root's index, or
NOSTREAM for none."
  (if (null indices)
      +cfb-free-sector+
      (let* ((middle (floor (length indices) 2)) (index (nth middle indices)) (entry (aref entries index)))
        (setf (cfb-entry/left entry) (cfb-tree (subseq indices 0 middle) entries (1+ depth) deepest)
              (cfb-entry/right entry) (cfb-tree (nthcdr (1+ middle) indices) entries (1+ depth) deepest)
              (cfb-entry/color entry) (if (and (= depth deepest) (plusp depth)) 0 1))
        index)))

(defun cfb-tree-depth (count)
  "The depth of the deepest entry of a balanced tree of COUNT entries (its root at 0)."
  (let next ((depth -1) (room 0))
    (if (>= room count) depth (next (1+ depth) (+ (* 2 room) 1)))))

(defun cfb-collect (node)
  "The directory entries of the storage NODE as the root, in a vector, with their trees linked."
  (let ((entries (make-array 1 :adjustable t :fill-pointer 1)))
    (setf (aref entries 0) (make-cfb-entry "Root Entry" 5 node))
    (let walk ((parent 0))
      (let* ((node (cfb-entry/contents (aref entries parent)))
             (indices (mapcar (lambda (element)
                                (destructuring-bind (name . contents) element
                                  (vector-push-extend (make-cfb-entry name (if (w-storage-node-p contents) 1 2) contents)
                                                      entries)
                                  (1- (length entries))))
                              (w-storage-order (w-storage-node/elements node)))))
        (setf (cfb-entry/child (aref entries parent)) (cfb-tree indices entries 0 (cfb-tree-depth (length indices))))
        (dolist (index indices)
          (when (= (cfb-entry/type (aref entries index)) 1) (walk index)))))
    entries))

(defun cfb-octets (node)
  "The storage NODE as a compound file (version 3): large streams first, each in consecutive sectors, then the mini
stream, the mini FAT, the directory, the FAT and any DIFAT sectors."
  (let* ((entries (cfb-collect node)) (next 0) (mini 0) (chains '()))
    (flet ((chain (count) (prog1 next (when (plusp count) (push (cons next count) chains)) (incf next count))))
      ;; large streams, then the small ones' places in the mini stream
      (map nil (lambda (entry)
                 (when (= (cfb-entry/type entry) 2)
                   (let ((size (cfb-stream-size (cfb-entry/contents entry))))
                     (setf (cfb-entry/size entry) size)
                     (cond ((zerop size))
                           ((>= size +cfb-mini-cutoff+) (setf (cfb-entry/start entry) (chain (ceiling size 512))))
                           (t (setf (cfb-entry/start entry) mini) (incf mini (ceiling size 64)))))))
           entries)
      (let* ((root (aref entries 0))
             (mini-start (when (plusp mini) (chain (ceiling (* mini 64) 512))))
             (mini-fat-count (ceiling mini 128))
             (mini-fat-start (when (plusp mini) (chain mini-fat-count)))
             (directory-count (ceiling (length entries) 4))
             (directory-start (chain directory-count))
             (data next)
             (fat-count (let next ((f 1))
                          (let ((difat (if (> f 109) (ceiling (- f 109) 127) 0)))
                            (if (>= (* f 128) (+ data f difat)) f (next (1+ f))))))
             (difat-count (if (> fat-count 109) (ceiling (- fat-count 109) 127) 0))
             (fat-start next)
             (difat-start (+ fat-start fat-count))
             (total (+ difat-start difat-count))
             (out (make-array (* 512 (1+ total)) :element-type '(unsigned-byte 8) :initial-element 0))
             (fat (make-array (* 128 fat-count) :initial-element +cfb-free-sector+)))
        (when mini-start (setf (cfb-entry/start root) mini-start (cfb-entry/size root) (* mini 64)))
        (dolist (run chains)
          (destructuring-bind (start . count) run
            (dotimes (k count) (setf (aref fat (+ start k)) (if (= k (1- count)) +cfb-end-of-chain+ (+ start k 1))))))
        (dotimes (k fat-count) (setf (aref fat (+ fat-start k)) +cfb-fat-sector+))
        (dotimes (k difat-count) (setf (aref fat (+ difat-start k)) +cfb-difat-sector+))
        (flet ((sector (k) (* 512 (1+ k))))
          ;; header
          (replace out +cfb-signature+)
          (cfb-put-u16 out 24 #x3E) (cfb-put-u16 out 26 3) (cfb-put-u16 out 28 #xFFFE)
          (cfb-put-u16 out 30 9) (cfb-put-u16 out 32 6)
          (cfb-put-u32 out 44 fat-count) (cfb-put-u32 out 48 directory-start)
          (cfb-put-u32 out 56 +cfb-mini-cutoff+)
          (cfb-put-u32 out 60 (or mini-fat-start +cfb-end-of-chain+)) (cfb-put-u32 out 64 (if mini-start mini-fat-count 0))
          (cfb-put-u32 out 68 (if (plusp difat-count) difat-start +cfb-end-of-chain+)) (cfb-put-u32 out 72 difat-count)
          (dotimes (k 109) (cfb-put-u32 out (+ 76 (* 4 k)) (if (< k fat-count) (+ fat-start k) +cfb-free-sector+)))
          ;; streams' bytes, and the mini FAT
          (let ((mini-fat (make-array (* 128 mini-fat-count) :initial-element +cfb-free-sector+)))
            (map nil (lambda (entry)
                       (when (and (= (cfb-entry/type entry) 2) (plusp (cfb-entry/size entry)))
                         (let ((bytes (w-stream-store/bytes (cfb-entry/contents entry))) (size (cfb-entry/size entry))
                             (start (cfb-entry/start entry)))
                         (if (>= size +cfb-mini-cutoff+)
                             (replace out bytes :start1 (sector start) :end2 size)
                             (let ((count (ceiling size 64)))
                               (replace out bytes :start1 (+ (sector mini-start) (* 64 start)) :end2 size)
                               (dotimes (k count)
                                 (setf (aref mini-fat (+ start k)) (if (= k (1- count)) +cfb-end-of-chain+ (+ start k 1)))))))))
                 entries)
            (dotimes (k (length mini-fat)) (cfb-put-u32 out (+ (sector mini-fat-start) (* 4 k)) (aref mini-fat k))))
          ;; the directory, unused entries' links NOSTREAM
          (dotimes (k (* 4 directory-count))
            (let ((at (+ (sector directory-start) (* 128 k))))
              (if (>= k (length entries))
                  (progn (cfb-put-u32 out (+ at 68) +cfb-free-sector+) (cfb-put-u32 out (+ at 72) +cfb-free-sector+)
                         (cfb-put-u32 out (+ at 76) +cfb-free-sector+))
                  (let* ((entry (aref entries k)) (name (cfb-entry/name entry)) (contents (cfb-entry/contents entry)))
                    (dotimes (c (length name)) (cfb-put-u16 out (+ at (* 2 c)) (char-code (char name c))))
                    (cfb-put-u16 out (+ at 64) (* 2 (1+ (length name))))
                    (setf (aref out (+ at 66)) (cfb-entry/type entry) (aref out (+ at 67)) (cfb-entry/color entry))
                    (cfb-put-u32 out (+ at 68) (cfb-entry/left entry)) (cfb-put-u32 out (+ at 72) (cfb-entry/right entry))
                    (cfb-put-u32 out (+ at 76) (cfb-entry/child entry))
                    (when (w-storage-node-p contents)
                      (replace out (w-storage-node/clsid contents) :start1 (+ at 80))
                      (cfb-put-u32 out (+ at 96) (w-storage-node/state-bits contents))
                      (cfb-put-u64 out (+ at 100) (w-storage-node/ctime contents))
                      (cfb-put-u64 out (+ at 108) (w-storage-node/mtime contents)))
                    (cfb-put-u32 out (+ at 116) (if (= (cfb-entry/type entry) 1) 0 (cfb-entry/start entry)))
                    (cfb-put-u32 out (+ at 120) (cfb-entry/size entry))))))
          ;; the FAT, and the DIFAT beyond the header's 109
          (dotimes (k (length fat)) (cfb-put-u32 out (+ (sector fat-start) (* 4 k)) (aref fat k)))
          (dotimes (d difat-count)
            (let ((at (sector (+ difat-start d))))
              (dotimes (k 127)
                (let ((index (+ 109 (* 127 d) k)))
                  (cfb-put-u32 out (+ at (* 4 k)) (if (< index fat-count) (+ fat-start index) +cfb-free-sector+))))
              (cfb-put-u32 out (+ at 508) (if (< (1+ d) difat-count) (+ difat-start d 1) +cfb-end-of-chain+)))))
        out))))

(defstruct (cfb-file (:conc-name cfb-file/) (:constructor make-cfb-file (octets size major cutoff)) (:copier nil))
  "A compound file being read: its OCTETS, sector SIZE, MAJOR version and mini stream CUTOFF; then its FAT, the
DIRECTORY's bytes, the MINI-FAT and the MINI-STREAM's bytes, and which entries were SEEN in the trees."
  (octets nil :read-only t) (size 512 :read-only t) (major 3 :read-only t) (cutoff 4096 :read-only t)
  (fat #()) (directory nil) (mini-fat #()) (mini-stream nil) (seen nil))

(defun cfb-node (octets)
  "The storage a compound file's OCTETS hold, as a W-STORAGE-NODE tree (version 3 or 4), or NIL when they are not
one or are damaged (chains past the file or in a loop, a directory tree that is not one)."
  (and (cfb-octets? octets)
       (member (cfb-u16 octets 30) '(9 12))
       (handler-case (cfb-read (make-cfb-file octets (ash 1 (cfb-u16 octets 30)) (cfb-u16 octets 26) (cfb-u32 octets 56)))
         (error () nil))))

(defun cfb-sector (file k)
  "Where sector K of FILE starts; an error past its end."
  (let ((size (cfb-file/size file)))
    (unless (< k (1- (floor (length (cfb-file/octets file)) size))) (error "sector ~D past the end" k))
    (* size (1+ k))))

(defun cfb-sector-words (file k receiver)
  "Call RECEIVER with each 32-bit number of FILE's sector K, in order."
  (let ((octets (cfb-file/octets file)) (at (cfb-sector file k)))
    (dotimes (j (floor (cfb-file/size file) 4)) (funcall receiver (cfb-u32 octets (+ at (* 4 j)))))))

(defun cfb-fat-sectors (file)
  "The sectors of FILE's FAT: the header's 109, then the DIFAT chain's (each sector's last number the next one)."
  (let* ((octets (cfb-file/octets file)) (per (floor (cfb-file/size file) 4))
         (sectors (remove +cfb-free-sector+ (map-range 0 109 (lambda (k) (cfb-u32 octets (+ 76 (* 4 k))))))))
    (let next ((difat (cfb-u32 octets 68)) (count (cfb-u32 octets 72)) (sectors sectors))
      (if (or (zerop count) (>= difat +cfb-difat-sector+))
          sectors
          (let ((words '()))
            (cfb-sector-words file difat (lambda (word) (push word words)))
            (let ((words (nreverse words)))
              (next (nth (1- per) words) (1- count) (append sectors (remove +cfb-free-sector+ (subseq words 0 (1- per)))))))))))

(defun cfb-table (file sectors)
  "The numbers of FILE's SECTORS, in order, as a vector."
  (let ((table (make-array (* (floor (cfb-file/size file) 4) (length sectors)))) (k 0))
    (dolist (s sectors table)
      (cfb-sector-words file s (lambda (word) (setf (aref table k) word) (incf k))))))

(defun cfb-chain (table start)
  "The sectors of the chain at START in TABLE (a FAT or mini FAT); an error for one that leaves the table or loops."
  (let next ((at start) (seen 0) (list '()))
    (cond ((>= at +cfb-difat-sector+) (nreverse list))
          ((or (>= at (length table)) (> seen (length table))) (error "a chain past its table"))
          (t (next (aref table at) (1+ seen) (cons at list))))))

(defun cfb-gather (source sectors size count)
  "COUNT bytes from SECTORS of SIZE bytes each, in order; SOURCE gives a sector's (octets . start)."
  (let ((out (make-array count :element-type '(unsigned-byte 8))) (k 0))
    (dolist (s sectors out)
      (when (< k count)
        (destructuring-bind (octets . at) (funcall source s)
          (let ((n (min size (- count k))))
            (replace out octets :start1 k :start2 at :end2 (+ at n))
            (incf k n)))))))

(defun cfb-chain-bytes (file start &optional count)
  "The bytes of FILE's chain at START: COUNT of them, or all its sectors'."
  (let ((sectors (cfb-chain (cfb-file/fat file) start)) (size (cfb-file/size file)))
    (cfb-gather (lambda (s) (cons (cfb-file/octets file) (cfb-sector file s))) sectors size
                (or count (* size (length sectors))))))

(defun cfb-field (index at)
  "Where field AT of directory entry INDEX is in the directory's bytes."
  (+ (* 128 index) at))

(defun cfb-entry-u32 (file index at)
  "The 32-bit field AT of FILE's directory entry INDEX."
  (cfb-u32 (cfb-file/directory file) (cfb-field index at)))

(defun cfb-entry-name (file index)
  "The name of FILE's directory entry INDEX."
  (let* ((directory (cfb-file/directory file))
         (length (max 0 (1- (floor (min 64 (cfb-u16 directory (cfb-field index 64))) 2))))
         (name (make-string length)))
    (dotimes (k length name) (setf (char name k) (code-char (cfb-u16 directory (cfb-field index (* 2 k))))))))

(defun cfb-stream-bytes (file index)
  "The bytes of FILE's stream entry INDEX: from the mini stream below the cutoff, else from its own chain (a
version 3 file's size being its low 32 bits)."
  (let ((count (+ (cfb-entry-u32 file index 120)
                  (if (= (cfb-file/major file) 3) 0 (ash (cfb-entry-u32 file index 124) 32))))
        (start (cfb-entry-u32 file index 116)))
    (cond ((zerop count) (make-array 0 :element-type '(unsigned-byte 8)))
          ((>= count (cfb-file/cutoff file)) (cfb-chain-bytes file start count))
          (t (let ((mini (cfb-file/mini-stream file)))
               (cfb-gather (lambda (s) (if (<= (* 64 (1+ s)) (length mini)) (cons mini (* 64 s)) (error "past the mini stream")))
                           (cfb-chain (cfb-file/mini-fat file) start) 64 count))))))

(defun cfb-children (file index list)
  "The entries of FILE's sibling tree at INDEX in order, before LIST; an error for one seen before (a loop)."
  (let ((seen (cfb-file/seen file)))
    (cond ((= index +cfb-free-sector+) list)
          ((or (>= index (length seen)) (aref seen index)) (error "a damaged directory tree"))
          (t (setf (aref seen index) t)
             (cfb-children file (cfb-entry-u32 file index 68)
                           (cons index (cfb-children file (cfb-entry-u32 file index 72) list)))))))

(defun cfb-storage (file index)
  "FILE's storage entry INDEX (or its root) as a W-STORAGE-NODE: its class, state bits, streams and storages."
  (let ((node (make-w-storage-node)) (directory (cfb-file/directory file)))
    (setf (w-storage-node/clsid node) (subseq directory (cfb-field index 80) (cfb-field index 96))
          (w-storage-node/state-bits node) (cfb-entry-u32 file index 96)
          (w-storage-node/ctime node) (+ (cfb-entry-u32 file index 100) (ash (cfb-entry-u32 file index 104) 32))
          (w-storage-node/mtime node) (+ (cfb-entry-u32 file index 108) (ash (cfb-entry-u32 file index 112) 32))
          (w-storage-node/elements node)
          (fold-right (lambda (child elements)
                        (case (aref directory (cfb-field child 66))
                          (1 (cons (cons (cfb-entry-name file child) (cfb-storage file child)) elements))
                          (2 (cons (cons (cfb-entry-name file child)
                                         (let ((bytes (cfb-stream-bytes file child)))
                                           (make-w-stream-store bytes (length bytes) 0 nil)))
                                   elements))
                          (t elements)))
                      (cfb-children file (cfb-entry-u32 file index 76) '())
                      '()))
    node))

(defun cfb-read (file)
  "CFB-NODE's work on the CFB-FILE FILE: its tables read, then its root's tree; an error where it is not sound."
  (let ((octets (cfb-file/octets file)))
    (setf (cfb-file/fat file) (cfb-table file (cfb-fat-sectors file)))
    (setf (cfb-file/directory file) (cfb-chain-bytes file (cfb-u32 octets 48)))
    (let ((mini-start (cfb-u32 octets 60)))
      (setf (cfb-file/mini-fat file)
            (if (>= mini-start +cfb-difat-sector+) #() (cfb-table file (cfb-chain (cfb-file/fat file) mini-start)))))
    (unless (= (aref (cfb-file/directory file) 66) 5) (error "no root entry"))
    (setf (cfb-file/mini-stream file) (let ((start (cfb-entry-u32 file 0 116)))
                                        (if (>= start +cfb-difat-sector+) (make-array 0 :element-type '(unsigned-byte 8))
                                            (cfb-chain-bytes file start)))
          (cfb-file/seen file) (make-array (floor (length (cfb-file/directory file)) 128) :initial-element nil))
    (cfb-storage file 0)))

;;; ---- storages on files and ILockBytes

(defun w-storage-backed (node name mode backing)
  "A new root IStorage (a W-COM) opening NODE, named NAME, with MODE, written to BACKING: (:file . DJOS path) or
(:lock-bytes . ILockBytes); a transacted one (STGM_TRANSACTED) keeps what was last committed to revert to."
  (let* ((com (w-storage-new node name mode)) (storage (w-com/state com)))
    (setf (w-storage/backing storage) backing)
    (when (logtest mode +w-stgm-transacted+) (setf (w-storage/snapshot storage) (w-storage-copy node)))
    com))

(defun w-storage-writable? (storage)
  "Whether the root W-STORAGE STORAGE was opened for writing."
  (member (logand (w-storage/mode storage) 3) '(1 2)))

(defun w-lock-bytes-octets (bytes)
  "The contents of the ILockBytes BYTES: a DJOS one's own, any other's read through Stat and ReadAt (in a callback)."
  (let ((com (w-com-of bytes)))
    (if (and com (eq (w-com/kind com) :lock-bytes))
        (let ((store (w-com/state com))) (subseq (w-stream-store/bytes store) 0 (w-stream-store/size store)))
        (let ((cells (w-allocate 96 t)))
          (unwind-protect
               (if (logbitp 31 (w-com-call bytes 9 cells 1))                          ; Stat, STATFLAG_NONAME
                   (zero-octets 0)
                   (let* ((size (w-u64 (+ cells 16))) (buffer (w-allocate (max size 1))))
                     (w-put-u32 (+ cells 88) 0)
                     (w-com-call bytes 3 0 buffer size (+ cells 88))                  ; ReadAt
                     (prog1 (w-read buffer (w-u32 (+ cells 88))) (w-free buffer))))
            (w-free cells))))))

(defun w-lock-bytes-replace (bytes octets)
  "Make OCTETS the contents of the ILockBytes BYTES: a DJOS one's directly, another's through SetSize and WriteAt,
which only a callback can call.  Whether it was done."
  (let ((com (w-com-of bytes)))
    (cond ((and com (eq (w-com/kind com) :lock-bytes))
           (let ((store (w-com/state com)))
             (setf (w-stream-store/bytes store) (copy-seq octets) (w-stream-store/size store) (length octets))
             t))
          ((null *w-invokes*) nil)
          (t (let ((buffer (w-allocate (max (length octets) 1))) (done (w-allocate 8 t)))
               (w-write buffer octets)
               (w-com-call bytes 6 (length octets))                                   ; SetSize
               (w-com-call bytes 4 0 buffer (length octets) done)                     ; WriteAt
               (w-com-call bytes 5)                                                   ; Flush
               (w-free buffer) (w-free done)
               t)))))

(defun w-storage-write-back (storage)
  "Write the root W-STORAGE STORAGE to its backing, unless it was opened only to read; NIL when that must wait for
a callback (another program's ILockBytes) or for a Commit (a transacted one's is the snapshot's)."
  (let ((backing (w-storage/backing storage)))
    (or (null backing) (not (w-storage-writable? storage)) (w-storage/closed? storage)
        (let ((octets (cfb-octets (or (w-storage/snapshot storage) (w-storage/node storage)))))
          (destructuring-bind (kind . target) backing
            (if (eq kind :file)
                (progn (unless (equalp octets (w-storage/written storage))
                         (store-file target octets)
                         (setf (w-storage/written storage) octets (w-storage/unflushed? storage) t))
                       t)
                (w-lock-bytes-replace target octets)))))))

(defun w-storage-flushed (storage)
  "A Commit or the last Release of the root W-STORAGE STORAGE: a file it wrote changes to since the last one dated
now, as Windows' direct mode writes them then (after a SetElementTimes of the root meanwhile, say)."
  (when (w-storage/unflushed? storage)
    (setf (w-storage/unflushed? storage) nil)
    (let ((backing (w-storage/backing storage)))
      (when (and backing (eq (car backing) :file))
        (reporting-errors "dating a compound file" (file-set-date (cdr backing) (get-universal-time)))))))

(defun w-storage-touched (storage)
  "Something opened under the root W-STORAGE STORAGE was released: a direct one written through (D166)."
  (unless (or (w-storage/snapshot storage) (w-storage/closed? storage))
    (w-storage-write-back storage)))

(defun w-storage-gone (storage)
  "The last reference to the W-STORAGE STORAGE went: a root written to its backing a last time (direct mode), or
its file deleted (STGM_DELETEONRELEASE), and its ILockBytes released; under a root, the root touched."
  (cond ((w-storage/backing storage)
         (destructuring-bind (kind . target) (w-storage/backing storage)
           (if (and (eq kind :file) (logtest (w-storage/mode storage) #x4000000))
               (ignore-errors (delete-file target))
               (unless (w-storage/snapshot storage) (w-storage-write-back storage) (w-storage-flushed storage))))
         (setf (w-storage/closed? storage) t)
         (destructuring-bind (kind . target) (w-storage/backing storage)
           (when (eq kind :lock-bytes)
             (let ((com (w-com-of target)))
               (cond ((and com (eq (w-com/kind com) :lock-bytes)) (w-com-unref com))
                     (*w-invokes* (w-com-call target 2)))))))
        ((w-storage/root storage) (w-storage-touched (w-storage/root storage)))))

(define-win32 w-storage-release ("ole32.dll" :callback "DjosStorageRelease") (this)
  "IUnknown::Release of DJOS's storages (W-COM-UNREF, then W-STORAGE-GONE at the last; a callback, as writing to a
program's own ILockBytes calls it)."
  (let ((com (w-com-of this))) (if com (w-com-unref com) 0)))

(define-win32 w-storage-commit ("ole32.dll" :callback "DjosStorageCommit") (this nil)
  "IStorage::Commit: a root written to its backing, a transacted one's changes made what Revert goes back to:
S_OK, or STG_E_ACCESSDENIED for one opened to read."
  (let* ((storage (w-storage-of this)) (root (or (w-storage/root storage) storage)))
    (cond ((null (w-storage/backing root)) 0)
          ((not (w-storage-writable? root)) +w-stg-e-access-denied+)
          (t (when (w-storage/snapshot root)
               (setf (w-storage/snapshot root) (w-storage-copy (w-storage/node root))))
             (w-storage-write-back root)
             (w-storage-flushed root)
             0))))

(define-win32 w-storage-revert ("ole32.dll" "DjosStorageRevert") (this)
  "IStorage::Revert: a transacted root's contents as last committed; S_OK (nothing to do in direct mode)."
  (let* ((storage (w-storage-of this)) (snapshot (w-storage/snapshot storage)))
    (when snapshot
      (let ((node (w-storage/node storage)) (copy (w-storage-copy snapshot)))
        (setf (w-storage-node/elements node) (w-storage-node/elements copy)
              (w-storage-node/clsid node) (w-storage-node/clsid copy)
              (w-storage-node/state-bits node) (w-storage-node/state-bits copy)
              (w-storage-node/ctime node) (w-storage-node/ctime copy)
              (w-storage-node/mtime node) (w-storage-node/mtime copy))))
    0))

(defun w-temporary-docfile-name ()
  "A name for a temporary docfile no file has, as Windows makes one: ~DF, 16 hexadecimal digits and .TMP in the
program's directory for temporary files."
  (let next ()
    (let ((name (format nil "~A\\~~DF~8,'0X~8,'0X.TMP" (w-temporary-directory) (random #x100000000) (random #x100000000))))
      (if (w-find-path name) (next) name))))

(defun w-docfile-create (name mode out)
  "StgCreateDocfile's work: a new root storage at OUT, the compound file NAME made now and written through (D166):
STG_E_FILEALREADYEXISTS when it is there without STGM_CREATE, STG_E_PATHNOTFOUND when its directory is not.  A NULL
NAME makes a temporary docfile, as Windows does: a file of a new name in the directory for temporary files, which
Stat names and which stays unless STGM_DELETEONRELEASE."
  (cond ((zerop out) +w-stg-e-invalid-pointer+)
        ((null name) (w-docfile-create (w-temporary-docfile-name) (logior mode #x1000) out))
        ((and (w-find-file name) (not (logtest mode +w-stgm-create+))) (w-put-u64 out 0) +w-stg-e-file-already-exists+)
        (t (let ((key (w-new-path name)))
             (if (null key)
                 (progn (w-put-u64 out 0) +w-stg-e-path-not-found+)
                 (let ((com (w-storage-backed (w-storage-node-new) (w-windows-path (w-drive-path name)) mode
                                              (cons :file key))))
                   (w-storage-write-back (w-com/state com))
                   (w-put-u64 out (w-com/address com))
                   0))))))

(define-win32 w-stg-create-docfile ("ole32.dll" "StgCreateDocfile") ((name :wide) (mode :uint) nil out)
  "A new root storage at OUT (W-DOCFILE-CREATE)."
  (w-docfile-create name mode out))

(defun w-storage-exclude (node snb)
  "Empty the elements of the storage NODE that the SNB at SNB names (a NULL-ended array of wide strings; 0 for
none): a stream left with no bytes, a storage with no elements, as StgOpenStorage's exclusions open them."
  (unless (zerop snb)
    (let next ((at snb))
      (let ((name (w-u64 at)))
        (unless (zerop name)
          (let ((element (w-storage-element node (w-wstring name))))
            (when element
              (if (w-storage-node-p (cdr element))
                  (setf (w-storage-node/elements (cdr element)) '())
                  (setf (cdr element) (make-w-stream-store (zero-octets 0) 0 0 nil)))))
          (next (+ at 8)))))))

(defun w-docfile-open (name mode out &optional (snb 0))
  "StgOpenStorage's work: the compound file NAME opened as a root storage at OUT (D166), the elements SNB names
excluded (W-STORAGE-EXCLUDE): STG_E_FILENOTFOUND, or STG_E_FILEALREADYEXISTS for a file that is not one.  A
priority open (STGM_PRIORITY, to read) without sharing flags shares with everyone (STGM_SHARE_DENY_NONE), as
Windows records it."
  (let ((key (and name (w-find-file name)))
        (mode (if (and (logtest mode +w-stgm-priority+) (zerop (logand mode #x70))) (logior mode #x40) mode)))
    (cond ((zerop out) +w-stg-e-invalid-pointer+)
          ((null key) (w-put-u64 out 0) +w-stg-e-file-not-found+)
          (t (let* ((octets (or (w-file-octets key) (zero-octets 0))) (node (cfb-node octets)))
               (if (null node)
                   (progn (w-put-u64 out 0) +w-stg-e-file-already-exists+)
                   (let ((com (progn (w-storage-exclude node snb)
                                     (w-storage-backed node (w-windows-path (w-drive-path name)) mode (cons :file key)))))
                     (setf (w-storage/written (w-com/state com)) octets)
                     (w-put-u64 out (w-com/address com))
                     0)))))))

(define-win32 w-stg-open-storage ("ole32.dll" :callback "StgOpenStorage") ((name :wide) priority (mode :uint) snb nil out)
  "The compound file NAME opened as a root storage at OUT, the elements SNB names excluded (W-DOCFILE-OPEN).
D166: a priority open (STGM_PRIORITY) may only read (else STG_E_INVALIDFLAG); with no NAME, the file of the
storage PRIORITY a priority open gave is opened again with MODE, PRIORITY released (STG_E_INVALIDNAME with
neither)."
  (cond ((zerop out) +w-stg-e-invalid-pointer+)
        ((and (logtest mode +w-stgm-priority+) (/= (logand mode 3) 0)) (w-put-u64 out 0) +w-stg-e-invalid-flag+)
        (name (w-docfile-open name mode out snb))
        ((zerop priority) (w-put-u64 out 0) +w-stg-e-invalid-name+)
        (t (let* ((storage (w-storage-of priority)) (backing (and storage (w-storage/backing storage))))
             (if (not (and backing (eq (car backing) :file)))
                 (progn (w-put-u64 out 0) +w-stg-e-invalid-parameter+)
                 (let ((file (w-storage/name storage)))
                   (w-com-unref (w-com-of priority))
                   (w-docfile-open file mode out snb)))))))

(defun w-storage-ex (result cell iid out)
  "StgCreateStorageEx's and StgOpenStorageEx's answer: the storage RESULT left at CELL through the interface IID
at OUT (its QueryInterface, the storage's own reference then let go); RESULT when it failed."
  (let ((storage (w-u64 cell)))
    (w-free cell)
    (w-put-u64 out 0)
    (if (logbitp 31 result)
        result
        (let* ((com (w-com-of storage)) (answer (w-com-query com (w-guid iid) out)))
          (w-com-unref com)
          answer))))

(defun w-storage-file-format (iid)
  "STGFMT_FILE's answer on DJOS's volumes, as on a FAT volume of Windows', which keeps no property sets beside a
file: STG_E_PATHNOTFOUND, whatever the interface IID (D167)."
  (declare (ignore iid))
  +w-stg-e-path-not-found+)

(define-win32 w-stg-create-storage-ex ("ole32.dll" "StgCreateStorageEx")
    ((name :wide) (mode :uint) (format :uint) nil nil nil iid out)
  "A new compound file as StgCreateDocfile makes it (FORMAT STGFMT_STORAGE or STGFMT_DOCFILE), through the interface
IID at OUT (D166; IPropertySetStorage too, D167); STGFMT_FILE as on FAT (W-STORAGE-FILE-FORMAT),
STG_E_INVALIDPARAMETER for another format."
  (cond ((zerop out) +w-stg-e-invalid-pointer+)
        ((= format 3) (w-put-u64 out 0) (w-storage-file-format iid))
        ((not (member format '(0 5))) (w-put-u64 out 0) +w-stg-e-invalid-parameter+)
        (t (let ((cell (w-allocate 8 t))) (w-storage-ex (w-docfile-create name mode cell) cell iid out)))))

(define-win32 w-stg-open-storage-ex ("ole32.dll" "StgOpenStorageEx")
    ((name :wide) (mode :uint) (format :uint) nil nil nil iid out)
  "A compound file opened as StgOpenStorage opens it (FORMAT STGFMT_STORAGE, STGFMT_ANY or STGFMT_DOCFILE), through
the interface IID at OUT (D166; IPropertySetStorage too, D167); STGFMT_FILE as on FAT (W-STORAGE-FILE-FORMAT),
STG_E_INVALIDPARAMETER for another format."
  (cond ((zerop out) +w-stg-e-invalid-pointer+)
        ((= format 3) (w-put-u64 out 0) (w-storage-file-format iid))
        ((not (member format '(0 4 5))) (w-put-u64 out 0) +w-stg-e-invalid-parameter+)
        (t (let ((cell (w-allocate 8 t))) (w-storage-ex (w-docfile-open name mode cell) cell iid out)))))

(defun w-lock-bytes-hold (bytes)
  "Take a reference to the ILockBytes BYTES (its AddRef; another program's own through a callback)."
  (let ((com (w-com-of bytes)))
    (if (and com (eq (w-com/kind com) :lock-bytes)) (incf (w-com/refs com)) (w-com-call bytes 1))))

(define-win32 w-stg-create-docfile-on-ilockbytes ("ole32.dll" :callback "StgCreateDocfileOnILockBytes")
    (bytes (mode :uint) nil out)
  "A new root storage at OUT on the ILockBytes BYTES, written into it now and through (D166).  S_OK."
  (if (zerop out)
      +w-stg-e-invalid-pointer+
      (let ((com (w-storage-backed (w-storage-node-new) nil mode (cons :lock-bytes bytes))))
        (w-lock-bytes-hold bytes)
        (w-storage-write-back (w-com/state com))
        (w-put-u64 out (w-com/address com))
        0)))

(define-win32 w-stg-open-storage-on-ilockbytes ("ole32.dll" :callback "StgOpenStorageOnILockBytes")
    (bytes nil (mode :uint) snb nil out)
  "The compound file the ILockBytes BYTES holds opened as a root storage at OUT (D166), the elements SNB names
excluded; STG_E_FILEALREADYEXISTS when it holds none."
  (let ((node (and (/= bytes 0) (cfb-node (w-lock-bytes-octets bytes)))))
    (cond ((zerop out) +w-stg-e-invalid-pointer+)
          ((null node) (w-put-u64 out 0) +w-stg-e-file-already-exists+)
          (t (w-storage-exclude node snb)
             (w-lock-bytes-hold bytes)
             (w-put-u64 out (w-com/address (w-storage-backed node nil mode (cons :lock-bytes bytes))))
             0))))

(define-win32 w-stg-is-storage-file ("ole32.dll" "StgIsStorageFile") ((name :wide))
  "S_OK when the file NAME is a compound file, S_FALSE when not, STG_E_FILENOTFOUND."
  (let ((key (and name (w-find-file name))))
    (cond ((null key) +w-stg-e-file-not-found+)
          ((cfb-octets? (or (w-file-octets key) (zero-octets 0))) 0)
          (t 1))))

(define-win32 w-stg-is-storage-ilockbytes ("ole32.dll" :callback "StgIsStorageILockBytes") (bytes)
  "S_OK when the ILockBytes BYTES holds a compound file, else S_FALSE."
  (if (cfb-octets? (w-lock-bytes-octets bytes)) 0 1))
