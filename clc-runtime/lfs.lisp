;;; -*- mode: lisp; -*-
;;; LFS (docs/LFS.md; DECISIONS.md D55): DJOS's log-structured, copy-on-write file system.  This file
;;; is the core, in portable Common Lisp: a volume reaches its device only through three functions,
;;; (READ block count) -> octets, (WRITE block octets) and (FLUSH), so the host loads these forms too
;;; (into a package of its own) to format images, to check what the target wrote and to simulate
;;; crashes.  lfs-mount.lisp mounts volumes on block devices into CL's file functions.
;;;
;;; Objects (files and directories) are byte strings in checksummed extents; a reference is
;;; (bytes . extents), an extent (first-block block-count crc).  A change loads the directories on
;;; its paths as nodes, edits them, then LFS-COMMIT writes the dirty nodes deepest first, flushes,
;;; writes the next superblock to the other slot, flushes, and only then frees what was replaced.

(in-package "DJOS-SYSTEM")

(defconstant +lfs-block+ 4096 "Bytes per LFS allocation block, the unit of extent starts and lengths.")
(defparameter +lfs-root-extents+ 248 "The most extents the superblock's root reference may have.")

(define-condition lfs-error (simple-error) ()
  (:documentation "An LFS volume refused an operation, or found itself damaged."))

(defun signal-lfs-error (format &rest arguments)
  "Signal an LFS-ERROR with the supplied format control and arguments."
  (error 'lfs-error :format-control format :format-arguments arguments))

;;; ---- octets, CRC-32, UTF-8 (little-endian fields: bytes.lisp)

(defvar *lfs-crc-table*
  (let ((table (make-array 256)))
    (dotimes (n 256 table)
      (let ((c n))
        (dotimes (k 8) (setq c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
        (setf (aref table n) c))))
  "Reflected CRC-32 remainders indexed by byte for the portable LFS checksum loop.")

(defun lfs-crc32 (v &optional (start 0) (end (length v)))
  "The CRC-32 (ISO-HDLC) of the octets of V from START below END.  On DJOS, the runtime's CRC32 (the
kernel's routine, natively); on the host, where these forms load into DJOS-LFS, this loop."
  (if (fboundp 'crc32)
      (funcall 'crc32 v start end)
      (lfs-crc32-loop v start end)))

(defun lfs-crc32-loop (v start end)
  "Compute the ISO-HDLC CRC-32 of V from START up to but excluding END using the byte table."
  (let ((c #xFFFFFFFF) (table *lfs-crc-table*))
    (do ((i start (+ i 1))) ((>= i end))
      (setq c (logxor (aref table (logand (logxor c (aref v i)) 255)) (ash c -8))))
    (logxor c #xFFFFFFFF)))

(defun lfs-utf8 (string)
  "STRING as UTF-8 octets."
  (let ((bytes '()))
    (map nil (lambda (ch)
               (let ((c (char-code ch)))
                 (cond ((< c #x80) (push c bytes))
                       ((< c #x800) (push (logior #xC0 (ash c -6)) bytes)
                        (push (logior #x80 (logand c 63)) bytes))
                       ((< c #x10000) (push (logior #xE0 (ash c -12)) bytes)
                        (push (logior #x80 (logand (ash c -6) 63)) bytes)
                        (push (logior #x80 (logand c 63)) bytes))
                       (t (push (logior #xF0 (ash c -18)) bytes)
                          (push (logior #x80 (logand (ash c -12) 63)) bytes)
                          (push (logior #x80 (logand (ash c -6) 63)) bytes)
                          (push (logior #x80 (logand c 63)) bytes)))))
         string)
    ;; BYTES is in reverse: fill V from its end
    (let* ((i (length bytes)) (v (zero-octets i)))
      (dolist (b bytes) (setq i (- i 1)) (setf (aref v i) b))
      v)))

(defun lfs-string (v start end)
  "The UTF-8 octets of V from START below END as a string."
  (let ((chars '()) (i start))
    (do () ((>= i end))
      (let* ((b (aref v i))
             (n (cond ((< b #x80) 1) ((< b #xE0) 2) ((< b #xF0) 3) (t 4)))
             (c (case n (1 b) (2 (logand b #x1F)) (3 (logand b #x0F)) (t (logand b #x07)))))
        (do ((j 1 (+ j 1))) ((>= j n))
          (setq c (logior (ash c 6) (logand (aref v (+ i j)) 63))))
        (push (code-char c) chars)
        (setq i (+ i n))))
    (coerce (nreverse chars) 'string)))

(defun lfs-magic? (octets)
  "True if OCTETS (the first bytes of a volume) begin with an LFS superblock's magic."
  (and (>= (length octets) 8)
       (every (lambda (b c) (= b (char-code c))) octets "DJOSLFS1")))

;;; ---- the volume

(defstruct (lfs-volume (:conc-name lfs-volume/)
                       (:predicate lfs-volume?) (:constructor make-lfs-volume) (:copier nil))
  "An LFS volume over block I/O callbacks. The commit sequence and root identify the current
tree; the in-memory bitmap and next-fit head guide allocation for copy-on-write changes."
  (read-fn nil :read-only t) (write-fn nil :read-only t) (flush-fn nil :read-only t)
  (blocks nil :read-only t)                                ; in the volume
  (sequence 0)                          ; of the last commit
  (head 2)                              ; next-fit allocation head
  (label "" :read-only t)
  (id nil :read-only t)                                    ; 16 octets
  (live 2)                              ; blocks in use: the superblocks and the tree
  (bitmap nil :read-only t)                                ; octets, one bit per block, set when in use
  root                                  ; the root directory's reference
  (root-node nil)                       ; the committed tree's root node, once loaded (directories
                                        ; are read once each, then kept)
  read-only)                            ; NIL, or why

(defun lfs-read-blocks (fs start count)
  "Read COUNT LFS blocks from START through FS's reader and return their octets."
  (funcall (lfs-volume/read-fn fs) start count))
(defun lfs-write-blocks (fs start octets)
  "Pass OCTETS to FS's writer starting at LFS block START."
  (funcall (lfs-volume/write-fn fs) start octets))
(defun lfs-flush (fs)
  "Invoke FS's flush callback to make preceding block writes durable."
  (funcall (lfs-volume/flush-fn fs)))

(defun lfs-used? (fs b)
  "Test the allocation bit for block B in FS's in-memory map."
  (logbitp (logand b 7) (aref (lfs-volume/bitmap fs) (ash b -3))))

(defun lfs-mark (fs b used)
  "Set or clear block B's allocation bit according to USED without adjusting the live count."
  (let* ((map (lfs-volume/bitmap fs)) (i (ash b -3)) (bit (ash 1 (logand b 7))))
    (setf (aref map i) (if used (logior (aref map i) bit) (logand (aref map i) (logxor 255 bit))))))

(defvar *lfs-allocated* nil "The runs allocated by the change in progress, (start count) each.")

(defun lfs-allocate (fs count)
  "COUNT free blocks, next-fit from the head: a list of (start count) runs, now marked in use."
  (let ((n (lfs-volume/blocks fs)) (runs '()) (need count) (b (lfs-volume/head fs)) (seen 0))
    (when (or (< b 2) (>= b n)) (setq b 2))
    (do () ((not (and (plusp need) (< seen n))))
      (cond ((>= b n) (setq b 2))
            ((and (zerop (logand b 7)) (<= (+ b 8) n) (= (aref (lfs-volume/bitmap fs) (ash b -3)) 255))
             (setq b (+ b 8) seen (+ seen 8)))
            ((lfs-used? fs b) (setq b (+ b 1) seen (+ seen 1)))
            (t (let ((start b))
                 (do () ((not (and (< b n) (plusp need) (not (lfs-used? fs b)))))
                   (lfs-mark fs b t)
                   (setq b (+ b 1) seen (+ seen 1) need (- need 1)))
                 (push (list start (- b start)) runs)))))
    (when (plusp need)
      (dolist (r runs) (dotimes (k (second r)) (lfs-mark fs (+ (first r) k) nil)))
      (signal-lfs-error "the volume is full: ~D blocks wanted" count))
    (setf (lfs-volume/head fs) (if (>= b n) 2 b))
    (setf (lfs-volume/live fs) (+ (lfs-volume/live fs) count))
    (setq runs (nreverse runs))
    (setq *lfs-allocated* (append runs *lfs-allocated*))
    runs))

(defun lfs-free-runs (fs runs)
  "Clear the allocation bits for RUNS and subtract their lengths from FS's live block count."
  (dolist (r runs)
    (dotimes (k (second r)) (lfs-mark fs (+ (first r) k) nil))
    (setf (lfs-volume/live fs) (- (lfs-volume/live fs) (second r)))))

;;; ---- objects

(defun lfs-ref-blocks (ref)
  "Sum the block counts of all extents in object reference REF."
  (fold-left (lambda (sum e) (+ sum (second e))) 0 (cdr ref)))

(defun lfs-read-object (fs ref)
  "The octets of the object REF, every extent's CRC checked."
  (let* ((bytes (car ref)) (out (zero-octets bytes)) (pos 0))
    (dolist (e (cdr ref) out)
      (let ((data (lfs-read-blocks fs (first e) (second e))))
        (unless (= (lfs-crc32 data) (third e))
          (signal-lfs-error "the extent of ~D blocks at block ~D fails its CRC" (second e) (first e)))
        (let ((n (min (length data) (- bytes pos))))
          (when (plusp n) (replace out data :start1 pos :end2 n))
          (setq pos (+ pos n)))))
    (when (< pos bytes) (signal-lfs-error "an object of ~D bytes has extents for ~D" bytes pos))
    out))

(defun lfs-write-object (fs octets)
  "Writes OCTETS to newly allocated blocks: their reference."
  (let* ((bytes (length octets)) (pos 0))
    (cons bytes
          (mapcar (lambda (run)
                    (destructuring-bind (start count &rest more) run
                      (declare (ignore more))
                      (let ((data (zero-octets (* count +lfs-block+))))
                        (replace data octets :start2 pos :end2 (min bytes (+ pos (length data))))
                        (setq pos (+ pos (length data)))
                        (lfs-write-blocks fs start data)
                        (list start count (lfs-crc32 data)))))
                  (lfs-allocate fs (ceiling bytes +lfs-block+))))))

(defconstant +lfs-file-extents+ 64
  "The most extents a file may keep from its old contents when some of its blocks change; one in more pieces is written
anew, since its directory, which lists them, is itself written at every change.")

(defun lfs-cut-extents (extents start end)
  "The extents of the blocks from number START to before END of the object with EXTENTS.  One that had to be cut has NIL
in place of its CRC."
  (let next ((extents extents) (at 0) (part '()))
    (if (or (endp extents) (>= at end))
        (nreverse part)
        (destructuring-bind (first count crc) (first extents)
          (let ((a (max at start)) (b (min (+ at count) end)))
            (next (rest extents) (+ at count)
                  (if (< a b)
                      (cons (list (+ first (- a at)) (- b a) (and (= (- b a) count) crc)) part)
                      part)))))))

(defun lfs-complete-extents (extents octets)
  "EXTENTS, which hold the object OCTETS, with the CRCs that are missing computed."
  (let ((at 0))
    (mapcar (lambda (extent)
              (destructuring-bind (first count crc) extent
                (let ((start (* at +lfs-block+)) (bytes (* count +lfs-block+)))
                  (setq at (+ at count))
                  (list first count
                        (or crc (lfs-crc32 (replace (zero-octets bytes) octets
                                                    :start2 start :end2 (min (length octets) (+ start bytes)))))))))
            extents)))

(defun lfs-rewrite-object (fs ref octets prefix suffix)
  "Write the object OCTETS, whose first PREFIX and last SUFFIX bytes are those of the object REF: new blocks for the part
between, REF's own for the others (D221).  Its reference, then a reference to the blocks of REF that it does not use."
  (multiple-value-bind (first old-end new-end) (changed-blocks (car ref) (length octets) prefix suffix +lfs-block+)
    (let ((head (lfs-cut-extents (cdr ref) 0 first))
          (tail (lfs-cut-extents (cdr ref) old-end (lfs-ref-blocks ref))))
      (if (> (+ (length head) (length tail)) +lfs-file-extents+)
          (values (lfs-write-object fs octets) ref)
          (let* ((start (* first +lfs-block+)) (end (min (length octets) (* new-end +lfs-block+)))
                 (changed (lfs-write-object fs (replace (zero-octets (- end start)) octets :start2 start :end2 end))))
            (values (cons (length octets) (lfs-complete-extents (append head (cdr changed) tail) octets))
                    (cons 0 (lfs-cut-extents (cdr ref) first old-end))))))))

(defun lfs-ref-size (ref)
  "Return the encoded byte length of REF, including the size and extent count fields."
  (+ 12 (* 16 (length (cdr ref)))))

(defun lfs-put-ref (v i ref)
  "Encode REF's byte size and checksummed extents into V at I and return the next byte offset."
  (put-u64 v i (car ref))
  (put-u32 v (+ i 8) (length (cdr ref)))
  (let ((o (+ i 12)))
    (dolist (e (cdr ref))
      (put-u64 v o (first e)) (put-u32 v (+ o 8) (second e)) (put-u32 v (+ o 12) (third e))
      (setq o (+ o 16))))
  (+ i (lfs-ref-size ref)))

(defun lfs-get-ref (v i)
  "The reference at I of V, and the index after it."
  (let ((k (little-endian-u32 v (+ i 8))))
    (when (> (+ i 12 (* 16 k)) (length v)) (signal-lfs-error "an object reference runs past its directory"))
    (values (cons (u64 v i)
                  (let ((extents '()))
                    (dotimes (j k (nreverse extents))
                      (let ((o (+ i 12 (* 16 j))))
                        (push (list (u64 v o) (little-endian-u32 v (+ o 8)) (little-endian-u32 v (+ o 12))) extents)))))
            (+ i 12 (* 16 k)))))

;;; ---- directories

(defstruct (lfs-entry (:conc-name lfs-entry/) (:predicate lfs-entry?)
                      (:constructor make-lfs-entry (name kind mtime ref)) (:copier nil))
  "A named file or subdirectory with a universal-time modification date and an object reference.
A newly created directory can have an in-memory node before it has an on-disk reference."
  name
  (kind nil :read-only t)                                  ; 1 file, 2 directory
  mtime                                 ; universal time
  ref                                   ; the object, or NIL for a directory made by this change
  (node nil))                           ; a directory's node, once loaded

(defstruct (lfs-node (:conc-name lfs-node/)
                     (:predicate lfs-node?) (:constructor make-lfs-node (ref entries)) (:copier nil))
  "An in-memory directory with entries sorted by name. A dirty node needs a new on-disk
directory object at commit."
  ref                                   ; the directory object this node was read from, or NIL
  entries                               ; sorted by name
  (dirty nil))

(defun lfs-parse-directory (v)
  "Decode directory octets V into entries in disk order, rejecting a bad signature or unknown entry
kind."
  (unless (and (>= (length v) 8) (= (aref v 0) 76) (= (aref v 1) 70) (= (aref v 2) 83) (= (aref v 3) 68))
    (signal-lfs-error "a directory lacks its magic"))
  (let ((i 8) (entries '()))
    (dotimes (k (little-endian-u32 v 4) (nreverse entries))
      (let* ((kind (aref v i))
             (length (u16 v (+ i 1)))
             (name (lfs-string v (+ i 3) (+ i 3 length)))
             (mtime (u64 v (+ i 3 length))))
        (unless (member kind '(1 2)) (signal-lfs-error "a directory entry of kind ~D" kind))
        (multiple-value-bind (ref next) (lfs-get-ref v (+ i 11 length))
          (setq i next)
          (push (make-lfs-entry name kind mtime ref) entries))))))

(defun lfs-directory-octets (entries)
  "Serialize ENTRIES as an LFSD directory with UTF-8 names, modification times and object
references."
  (let* ((names (mapcar (lambda (e) (lfs-utf8 (lfs-entry/name e))) entries))
         (v (zero-octets (+ 8 (fold-left (lambda (sum e name)
                                           (+ sum 11 (length name) (lfs-ref-size (lfs-entry/ref e))))
                                         0 entries names))))
         (i 8))
    (replace v (lfs-utf8 "LFSD"))
    (put-u32 v 4 (length entries))
    (mapc (lambda (e name)
            (setf (aref v i) (lfs-entry/kind e))
            (put-u16 v (+ i 1) (length name))
            (replace v name :start1 (+ i 3))
            (put-u64 v (+ i 3 (length name)) (lfs-entry/mtime e))
            (setq i (lfs-put-ref v (+ i 11 (length name)) (lfs-entry/ref e))))
          entries names)
    v))

(defun lfs-load-node (fs ref)
  "Read and verify the directory object at REF and wrap its parsed entries in a node."
  (make-lfs-node ref (lfs-parse-directory (lfs-read-object fs ref))))

(defun lfs-root-node (fs)
  "The root node of the last commit, its directories loaded as they are reached and kept."
  (or (lfs-volume/root-node fs) (setf (lfs-volume/root-node fs) (lfs-load-node fs (lfs-volume/root fs)))))

(defun lfs-child (fs entry)
  "Return the directory node cached in ENTRY, loading it from FS on first use."
  (or (lfs-entry/node entry)
      (setf (lfs-entry/node entry) (lfs-load-node fs (lfs-entry/ref entry)))))

(defun lfs-find (node name)
  "Find the entry named NAME in NODE by case-sensitive comparison, or return NIL."
  (find name (lfs-node/entries node) :key #'lfs-entry/name :test #'string=))

(defun lfs-insert (node entry)
  "Insert ENTRY in NODE in name order, replacing any entry of the same name."
  (setf (lfs-node/entries node)
        (merge 'list (list entry) (remove (lfs-entry/name entry) (lfs-node/entries node)
                                          :key #'lfs-entry/name :test #'string=)
               #'string< :key #'lfs-entry/name)))

(defun lfs-remove (node name)
  "Remove entries named NAME from NODE's in-memory directory list."
  (setf (lfs-node/entries node) (remove name (lfs-node/entries node) :key #'lfs-entry/name :test #'string=)))

;;; ---- paths ("a/b/c", directories "a/b/"; relative to the volume's root)

(defun lfs-split (rest)
  "Split REST into nonempty slash-separated components, rejecting dot entries and names exceeding
65535 UTF-8 bytes."
  (let ((parts '()) (start 0))
    (do ((i 0 (+ i 1))) ((> i (length rest)))
      (when (or (= i (length rest)) (char= (char rest i) #\/))
        (when (> i start) (push (subseq rest start i) parts))
        (setq start (+ i 1))))
    (setq parts (nreverse parts))
    (dolist (p parts parts)
      (when (or (string= p ".") (string= p "..") (> (length (lfs-utf8 p)) 65535))
        (signal-lfs-error "~S is not a name LFS takes" p)))))

(defun lfs-walk (fs root parts)
  "The nodes from ROOT down the directories PARTS, root first, or NIL if one is missing."
  (let ((nodes (list root)))
    (dolist (p parts (nreverse nodes))
      (let ((e (lfs-find (first nodes) p)))
        (unless (and e (= (lfs-entry/kind e) 2)) (return nil))
        (push (lfs-child fs e) nodes)))))

(defun lfs-touch (nodes)
  "Mark all directory NODES dirty so the next commit rewrites them."
  (dolist (n nodes) (setf (lfs-node/dirty n) t)))

;;; ---- commits

(defun lfs-check-writable (fs)
  "Signal LFS-ERROR with the reason if FS is read-only."
  (when (lfs-volume/read-only fs) (signal-lfs-error "the volume is read-only: ~A" (lfs-volume/read-only fs))))

(defun lfs-superblock-octets (fs sequence root live)
  "Build a checksummed superblock for SEQUENCE, root reference ROOT and LIVE blocks, rejecting a
root with too many extents."
  (let ((v (zero-octets +lfs-block+)) (label (lfs-utf8 (lfs-volume/label fs))))
    (when (> (length (cdr root)) +lfs-root-extents+)
      (signal-lfs-error "the root directory has ~D extents" (length (cdr root))))
    (replace v (lfs-utf8 "DJOSLFS1"))
    (put-u32 v 8 1)
    (put-u32 v 12 +lfs-block+)
    (put-u64 v 16 (lfs-volume/blocks fs))
    (put-u64 v 24 sequence)
    (put-u64 v 32 (lfs-volume/head fs))
    (put-u64 v 40 (get-universal-time))
    (replace v label :start1 48 :end2 (min 32 (length label)))
    (replace v (lfs-volume/id fs) :start1 80)
    (put-u64 v 96 live)
    (lfs-put-ref v 104 root)
    (put-u32 v 4092 (lfs-crc32 v 0 4092))
    v))

(defun lfs-commit (fs root freed)
  "Writes the dirty nodes under ROOT, flushes, writes the next superblock, flushes, then frees the
objects FREED (references) and the directory copies the commit replaced."
  (let ((replaced freed) (now (get-universal-time)))
    (labels ((write-node (node)
               (dolist (e (lfs-node/entries node))
                 (let ((child (lfs-entry/node e)))
                   (when (and child (lfs-node/dirty child))
                     (setf (lfs-entry/ref e) (write-node child)
                           (lfs-entry/mtime e) now))))
               (when (lfs-node/ref node) (push (lfs-node/ref node) replaced))
               (let ((ref (lfs-write-object fs (lfs-directory-octets (lfs-node/entries node)))))
                 (setf (lfs-node/ref node) ref (lfs-node/dirty node) nil)
                 ref)))
      (let* ((new-root (write-node root))
             (sequence (+ (lfs-volume/sequence fs) 1))
             (live (- (lfs-volume/live fs) (fold-left (lambda (sum r) (+ sum (lfs-ref-blocks r))) 0 replaced)))
             (superblock (lfs-superblock-octets fs sequence new-root live)))
        (lfs-flush fs)
        ;; from here a failure leaves the volume's state unknown until it is mounted again
        (setf (lfs-volume/read-only fs) "a commit failed")
        (lfs-write-blocks fs (mod sequence 2) superblock)
        (lfs-flush fs)
        (setf (lfs-volume/read-only fs) nil (lfs-volume/sequence fs) sequence (lfs-volume/root fs) new-root)
        (dolist (r replaced) (lfs-free-runs fs (mapcar (lambda (e) (list (first e) (second e))) (cdr r))))
        sequence))))

(defun lfs-change (fs function)
  "Calls FUNCTION with the root node; it edits nodes (marking them dirty), may write file objects,
and returns the references it replaced.  Then commits.  If anything fails before the superblock is
written, the blocks this change allocated are free again and the volume is as it was."
  (lfs-check-writable fs)
  (let ((*lfs-allocated* '()) (done nil))
    (unwind-protect
         ;; the change edits the kept tree: committed, it is the new tree; else it is dropped
         (let* ((root (lfs-root-node fs))
                (freed (funcall function root)))
           (setf (lfs-node/dirty root) t)
           (prog1 (lfs-commit fs root freed) (setq done t)))
      (unless done
        (setf (lfs-volume/root-node fs) nil)
        (unless (lfs-volume/read-only fs)
          (lfs-free-runs fs *lfs-allocated*))))))

;;; ---- format and open

(defun lfs-volume-id ()
  "Derive a 16-byte volume identifier from universal and internal real time."
  (let ((v (zero-octets 16)) (n (+ (* (get-universal-time) 1000003) (get-internal-real-time))))
    (dotimes (i 16 v) (setf (aref v i) (logand (ash n (* -5 i)) 255)))))

(defun lfs-format (read write flush blocks &key (label "lfs"))
  "Writes an empty LFS volume of BLOCKS blocks through the functions READ, WRITE and FLUSH: commit
1, an empty root directory.  Returns the volume, open."
  (when (< blocks 16) (signal-lfs-error "~D blocks are too few for an LFS volume" blocks))
  (let ((fs (make-lfs-volume :read-fn read :write-fn write :flush-fn flush :blocks blocks
                              :label label :id (lfs-volume-id)
                              :bitmap (zero-octets (ceiling blocks 8)))))
    (lfs-mark fs 0 t) (lfs-mark fs 1 t)
    (lfs-write-blocks fs 0 (zero-octets (* 2 +lfs-block+)))
    (lfs-flush fs)
    (let ((root (make-lfs-node nil '())))
      (setf (lfs-node/dirty root) t)
      (lfs-commit fs root '()))
    fs))

(defun lfs-parse-superblock (v blocks)
  "The fields of a valid superblock in V for a volume of BLOCKS blocks, as a plist, or NIL."
  (and (lfs-magic? v)
       (= (little-endian-u32 v 8) 1) (= (little-endian-u32 v 12) +lfs-block+) (= (u64 v 16) blocks)
       (= (little-endian-u32 v 4092) (lfs-crc32 v 0 4092))
       (list :sequence (u64 v 24) :head (u64 v 32) :time (u64 v 40)
             :label (lfs-string v 48 (or (position 0 v :start 48 :end 80) 80))
             :id (subseq v 80 96) :live (u64 v 96)
             :root (values (lfs-get-ref v 104)))))

(defun lfs-mark-tree (fs ref read-files)
  "Marks the blocks of the directory REF and everything under it; returns the files and the
directories counted.  With READ-FILES every file is read too, so its CRCs are checked."
  (let ((files 0) (directories 0))
    (labels ((mark (r)
               (dolist (e (cdr r))
                 (destructuring-bind (start count crc) e
                   (declare (ignore crc))
                   (when (or (< start 2) (> (+ start count) (lfs-volume/blocks fs)) (zerop count))
                     (signal-lfs-error "an extent at block ~D of ~D blocks lies outside the volume" start count))
                   (dotimes (k count)
                     (let ((b (+ start k)))
                       (when (lfs-used? fs b) (signal-lfs-error "block ~D is used twice" b))
                       (lfs-mark fs b t)))
                   (setf (lfs-volume/live fs) (+ (lfs-volume/live fs) count)))))
             (walk-directory (r)
               (mark r)
               (setq directories (+ directories 1))
               (dolist (e (lfs-parse-directory (lfs-read-object fs r)))
                 (if (= (lfs-entry/kind e) 2)
                     (walk-directory (lfs-entry/ref e))
                     (progn (mark (lfs-entry/ref e))
                            (setq files (+ files 1))
                            (when read-files (lfs-read-object fs (lfs-entry/ref e))))))))
      (walk-directory ref)
      (values files directories))))

(defun lfs-open (read write flush blocks &key read-only)
  "Opens the LFS volume of BLOCKS blocks reached through READ, WRITE and FLUSH: the newer valid
superblock, then the tree walked into the free map.  A damaged tree opens read-only.  Signals
LFS-ERROR when neither superblock is valid."
  (let* ((slots (remove nil (list (lfs-parse-superblock (funcall read 0 1) blocks)
                                  (lfs-parse-superblock (funcall read 1 1) blocks))))
         (super (first (sort slots #'> :key (lambda (s) (getf s :sequence))))))
    (unless super (signal-lfs-error "no valid LFS superblock"))
    (let ((fs (make-lfs-volume :read-fn read :write-fn write :flush-fn flush :blocks blocks
                                :sequence (getf super :sequence) :head (getf super :head)
                                :label (getf super :label) :id (getf super :id)
                                :root (getf super :root) :bitmap (zero-octets (ceiling blocks 8)))))
      (lfs-mark fs 0 t) (lfs-mark fs 1 t)
      (handler-case
          (progn (lfs-mark-tree fs (lfs-volume/root fs) nil)
                 (unless (= (lfs-volume/live fs) (getf super :live))
                   (signal-lfs-error "the tree has ~D live blocks, the superblock says ~D" (lfs-volume/live fs) (getf super :live))))
        (lfs-error (e) (setf (lfs-volume/read-only fs) (format nil "damaged: ~A" e))))
      (when (and read-only (not (lfs-volume/read-only fs)))
        (setf (lfs-volume/read-only fs) (if (stringp read-only) read-only "asked")))
      fs)))

(defun lfs-verify (fs)
  "Reads every object of FS and checks every CRC and the free map: the files, the directories and the
live blocks; signals LFS-ERROR on damage."
  (let ((copy (make-lfs-volume :read-fn (lfs-volume/read-fn fs) :write-fn (lfs-volume/write-fn fs) :flush-fn (lfs-volume/flush-fn fs)
                                :blocks (lfs-volume/blocks fs) :bitmap (zero-octets (ceiling (lfs-volume/blocks fs) 8)))))
    (lfs-mark copy 0 t) (lfs-mark copy 1 t)
    (multiple-value-bind (files directories) (lfs-mark-tree copy (lfs-volume/root fs) t)
      (unless (= (lfs-volume/live copy) (lfs-volume/live fs))
        (signal-lfs-error "the tree has ~D live blocks, the free map ~D" (lfs-volume/live copy) (lfs-volume/live fs)))
      (values files directories (lfs-volume/live copy)))))

;;; ---- operations (REST is a path relative to the volume's root)

(defun lfs-file (fs rest)
  "The file REST: (octets . write-date), or NIL if there is no such file."
  (let ((e (lfs-file-entry fs rest)))
    (and e (cons (lfs-read-object fs (lfs-entry/ref e)) (lfs-entry/mtime e)))))

(defun lfs-file-date (fs rest)
  "The write date of the file REST, or NIL if there is no such file; its contents are not read."
  (let ((e (lfs-file-entry fs rest)))
    (and e (lfs-entry/mtime e))))

(defun lfs-file-entry (fs rest)
  "Resolve REST to a regular file entry in FS without reading its contents, or return NIL."
  ;; the directory entry of the file REST, or NIL
  (let* ((parts (lfs-split rest))
         (nodes (and parts (lfs-walk fs (lfs-root-node fs) (butlast parts))))
         (e (and nodes (lfs-find (car (last nodes)) (car (last parts))))))
    (and e (= (lfs-entry/kind e) 1) e)))

(defun lfs-directory? (fs rest)
  "Test whether REST names a directory in FS, with an empty path denoting the root."
  (and (lfs-walk fs (lfs-root-node fs) (lfs-split rest)) t))

(defun lfs-files (fs rest &optional recursive)
  "The paths of the files in the directory REST, and in its subdirectories when RECURSIVE."
  (let ((nodes (lfs-walk fs (lfs-root-node fs) (lfs-split rest)))
        (prefix (if (or (string= rest "") (char= (char rest (- (length rest) 1)) #\/)) rest (concatenate 'string rest "/"))))
    (when nodes
      (labels ((walk (node prefix)
                 ;; every list spliced is fresh: WALK's result, or a LIST
                 (mapcan (lambda (e)
                           (if (= (lfs-entry/kind e) 2)
                               (and recursive
                                    (walk (lfs-child fs e)
                                          (concatenate 'string prefix (lfs-entry/name e) "/")))
                               (list (concatenate 'string prefix (lfs-entry/name e)))))
                         (lfs-node/entries node))))
        (walk (car (last nodes)) prefix)))))

(defun lfs-parent (fs root rest)
  "The nodes down to REST's directory and REST's name; an error if the directory is missing."
  (let* ((parts (lfs-split rest))
         (nodes (and parts (lfs-walk fs root (butlast parts)))))
    (unless nodes (signal-lfs-error "no directory for ~A" rest))
    (values nodes (car (last parts)))))

(defun lfs-store (fs rest octets &optional (prefix 0) (suffix 0))
  "Creates or replaces the file REST with OCTETS; the commit's sequence.  The caller knows that the first PREFIX and the
last SUFFIX bytes, which do not overlap, are the old file's: whole blocks of them are kept and not written again."
  (lfs-change fs
    (lambda (root)
      (multiple-value-bind (nodes name) (lfs-parent fs root rest)
        (let ((old (lfs-find (car (last nodes)) name)))
          (when (and old (= (lfs-entry/kind old) 2)) (signal-lfs-error "~A is a directory" rest))
          (multiple-value-bind (ref replaced)
              (if old
                  (lfs-rewrite-object fs (lfs-entry/ref old) octets prefix suffix)
                  (lfs-write-object fs octets))
            (lfs-touch nodes)
            (lfs-insert (car (last nodes)) (make-lfs-entry name 1 (get-universal-time) ref))
            (and replaced (list replaced))))))))

(defun lfs-make-directory (fs rest)
  "Makes the directory REST in its existing parent; NIL if it exists already."
  (let ((parts (lfs-split rest)))
    (unless (lfs-directory? fs rest)
      (lfs-change fs
        (lambda (root)
          (multiple-value-bind (nodes name) (lfs-parent fs root rest)
            (when (lfs-find (car (last nodes)) name) (signal-lfs-error "~A is a file" rest))
            (let ((e (make-lfs-entry name 2 (get-universal-time) nil))
                  (node (make-lfs-node nil '())))
              (setf (lfs-node/dirty node) t (lfs-entry/node e) node)
              (lfs-touch nodes)
              (lfs-insert (car (last nodes)) e)
              '()))))
      parts)))

(defun lfs-delete (fs rest &optional directory)
  "Deletes the file REST, or with DIRECTORY the empty directory REST."
  (lfs-change fs
    (lambda (root)
      (multiple-value-bind (nodes name) (lfs-parent fs root rest)
        (let ((e (lfs-find (car (last nodes)) name)))
          (cond ((null e) (signal-lfs-error "no ~:[file~;directory~] ~A" directory rest))
                ((and directory (/= (lfs-entry/kind e) 2)) (signal-lfs-error "~A is not a directory" rest))
                ((and (not directory) (/= (lfs-entry/kind e) 1)) (signal-lfs-error "~A is a directory" rest))
                ((and directory (lfs-node/entries (lfs-child fs e))) (signal-lfs-error "~A is not empty" rest)))
          (lfs-touch nodes)
          (lfs-remove (car (last nodes)) name)
          (list (lfs-entry/ref e)))))))

(defun lfs-rename (fs rest new-rest)
  "Moves the file or directory REST to NEW-REST, replacing a file there."
  (let ((from (lfs-split rest)) (to (lfs-split new-rest)))
    (when (and (<= (length from) (length to)) (equal from (subseq to 0 (length from))) (not (equal from to)))
      (signal-lfs-error "~A cannot move into itself" rest))
    (lfs-change fs
      (lambda (root)
        (multiple-value-bind (source name) (lfs-parent fs root rest)
          (multiple-value-bind (target new-name) (lfs-parent fs root new-rest)
            (let ((e (lfs-find (car (last source)) name))
                  (old (lfs-find (car (last target)) new-name)))
              (unless e (signal-lfs-error "no file ~A" rest))
              (when (eq e old) (return-from lfs-rename nil))
              (when (and old (= (lfs-entry/kind old) 2)) (signal-lfs-error "~A is a directory" new-rest))
              (lfs-touch source) (lfs-touch target)
              (lfs-remove (car (last source)) name)
              (setf (lfs-entry/name e) new-name (lfs-entry/mtime e) (get-universal-time))
              (lfs-insert (car (last target)) e)
              (and old (list (lfs-entry/ref old))))))))))

(defun lfs-set-date (fs rest date)
  "Give the file REST the modification date DATE (a universal time), committed: T."
  (lfs-change fs
    (lambda (root)
      (multiple-value-bind (nodes name) (lfs-parent fs root rest)
        (let ((e (lfs-find (car (last nodes)) name)))
          (unless (and e (= (lfs-entry/kind e) 1)) (signal-lfs-error "no file ~A" rest))
          (lfs-touch nodes)
          (setf (lfs-entry/mtime e) date)
          nil))))
  t)

(defun lfs-statistics (fs)
  "A plist: the volume's blocks, live blocks, commit sequence, label and read-only reason."
  (list :blocks (lfs-volume/blocks fs) :live (lfs-volume/live fs) :sequence (lfs-volume/sequence fs)
        :label (lfs-volume/label fs) :read-only (lfs-volume/read-only fs)))
