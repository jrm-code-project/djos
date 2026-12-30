;;; -*- mode: lisp; -*-
;;; The operations of a mounted FAT32 volume: whole files, directories, files by range, and
;;; VOLUME-HANDLER, which pathnames.lisp's mount table calls.

(in-package "DJOS-SYSTEM")

;;; ---- the operations of a mounted volume (pathnames.lisp's mount table)

(defun signal-file-error (rest format &rest arguments)
  "Signal a SIMPLE-FILE-ERROR for pathname REST using FORMAT and ARGUMENTS."
  (error 'simple-file-error :pathname rest :format-control format :format-arguments arguments))

(defun vol-entry (v rest)
  "Return (octets . write-date) for file REST on V, or NIL for a directory or missing file."
  (multiple-value-bind (directory name e) (resolve-fat-entry v rest)
    (declare (ignore name))
    (and directory e (not (dirent-directory? e))
         (cons (read-chain v (fat-cluster-chain v (dirent/cluster e)) (dirent/size e))
               (fat-universal-time (dirent/date e) (dirent/time e))))))

(defun vol-date (v rest)
  "Return file REST's universal write time from its directory entry without reading file data, or
NIL if no file matches."
  (multiple-value-bind (directory name e) (resolve-fat-entry v rest)
    (declare (ignore name))
    (and directory e (not (dirent-directory? e))
         (fat-universal-time (dirent/date e) (dirent/time e)))))

(defun contents-octets (contents)
  "The bytes a volume stores for CONTENTS: a string in UTF-8, an octet array itself, and any other vector (text written
into a file of bytes) with its integers as bytes and its characters in UTF-8."
  (cond ((stringp contents) (utf-8-octets contents))
        ((%octet-data contents) contents)     ; bytes already (stored at once, so not copied)
        (t (let ((out (zero-octets (* 4 (length contents)))) (end 0))
             (dotimes (i (length contents) (octet-subseq out 0 end))
               (let ((x (aref contents i)))
                 (if (and (characterp x) (>= (char-code x) #x80))
                     (let ((octets (utf-8-octets (string x))))
                       (replace out octets :start1 end)
                       (incf end (length octets)))
                     (progn (setf (aref out end) (if (characterp x) (char-code x) x))
                            (incf end)))))))))

(defun write-chain-chunks (v chain size producer)
  "Stream sector-aligned chunks into a fresh chain, splitting only at fragmented runs."
  (let ((clusters (coerce chain 'vector)) (offset 0) (device (fat-volume/device v)))
    (call-with-block-output device producer
      (lambda (buffer count)
        (declare (ignore buffer))
        (unless (and (<= (+ offset count) size)
                     (or (zerop (mod count 512)) (= size (+ offset count))))
          (error "Invalid file chunk"))
        (clusters-span v clusters offset (+ offset (round-up count 512))
          (lambda (sector a b at)
            (declare (ignore at))
            (%block-write-buffer! device (+ (fat-volume/first v) sector) (- a offset) (- b a))))
        (incf offset count)))
    (unless (= offset size) (error "Incomplete file"))
    (let ((end (round-up size (cluster-bytes v))) (start (round-up size 512)))
      (when (< start end)
        (clusters-span v clusters start end
          (lambda (sector a b at)
            (declare (ignore at))
            (vwrite v sector (zero-octets (- b a)))))))))

(defun vol-store (v rest contents &optional producer)
  "Creates or replaces the file REST (DATA-DISK.md 6.5): data, flush; FAT, flush; entry, flush; the
old chain freed, flush."
  (check-writable v)
  (let* ((octets (unless producer (contents-octets contents)))
         (size (if producer contents (length octets))))
    (multiple-value-bind (directory name e bytes chain) (resolve-fat-entry v rest)
      (unless directory (signal-file-error rest "no directory for ~A" rest))
      (when (and e (dirent-directory? e)) (signal-file-error rest "~A is a directory" rest))
      (let* ((n (ceiling size (cluster-bytes v)))
             (new (allocate-fat-clusters v n))
             (old (and e (fat-cluster-chain v (dirent/cluster e))))
             (cluster (if new (first new) 0)))
        (if producer (write-chain-chunks v new size producer) (write-chain v new octets))
        (vflush v)
        (link-chain v new)
        (fat-write v)
        (vflush v)
        (cond (e (vol-patch-dirent v bytes chain e cluster size))
              (t (insert-entries v directory (name-entries name (taken-short-names v directory) #x20 cluster size))
                 (vflush v)))
        (when old
          (free-chain v old)
          (fat-write v)
          (vflush v))
        t))))

(defun vol-delete (v rest &optional directory-wanted)
  "Delete file REST or, with DIRECTORY-WANTED, an empty directory. Flush the deletion before
freeing its chain; return NIL if the entry is missing or of the wrong kind."
  (check-writable v)
  (multiple-value-bind (directory name e) (resolve-fat-entry v (string-right-trim "/" rest))
    (declare (ignore name))
    (when (and directory e (eq (and (dirent-directory? e) t) (and directory-wanted t)))
      (when (and directory-wanted (parse-directory (read-directory v (dirent/cluster e))))
        (signal-file-error rest "the directory ~A is not empty" rest))
      (let ((chain (fat-cluster-chain v (dirent/cluster e))))
        (when directory-wanted (remhash (dirent/cluster e) (fat-volume/directories v)))
        (mark-deleted v directory e)
        (vflush v)
        (free-chain v chain)
        (fat-write v)
        (vflush v)
        t))))

(defun vol-directory? (v rest)
  "Return true if REST resolves to a directory on V."
  (let ((parts (split-rest rest)))
    (and (resolve-directory v parts) t)))

(defun vol-make-directory (v rest)
  "Makes the directory REST (\"a/b/\") in its existing parent: its cluster with . and .., flush;
FAT, flush; the entry, flush."
  (check-writable v)
  (let* ((parts (split-rest rest))
         (parent (resolve-directory v (butlast parts)))
         (name (car (last parts))))
    (unless (and parent name) (signal-file-error rest "no directory for ~A" rest))
    (unless (find-dirent v parent name)
      (let* ((cluster (first (allocate-fat-clusters v 1)))
             (dots (zero-octets 64)))
        (multiple-value-bind (date time) (fat-now)
          (mapc (lambda (o c dot)
                  (dotimes (k #.djos-constants:+fat-name-bytes+) (setf (aref dots (+ o k)) (char-code (char dot k))))
                  (setf (aref dots (+ o #.djos-constants:+fat-attr-offset+)) #x10)
                  (put-u16 dots (+ o 14) time) (put-u16 dots (+ o 16) date)
                  (put-u16 dots (+ o 22) time) (put-u16 dots (+ o 24) date)
                  (put-u16 dots (+ o 20) (ash c -16)) (put-u16 dots (+ o 26) (logand c #xFFFF)))
                '(0 #.djos-constants:+fat-dirent-bytes+) (list cluster (if (= parent (fat-volume/root v)) 0 parent))
                '(".          " "..         ")))
        (write-chain v (list cluster) dots)
        (vflush v)
        (fat-set v cluster #.djos-constants:+fat32-eoc+)
        (fat-write v)
        (vflush v)
        (insert-entries v parent (name-entries name (taken-short-names v parent) #x10 cluster 0))
        (vflush v)))
    t))

(defun vol-rename (v rest new-rest)
  "Moves the file or directory REST to NEW-REST (replacing a file there): the new entry, flush; the
old one deleted, flush."
  (check-writable v)
  (multiple-value-bind (directory name e) (resolve-fat-entry v (string-right-trim "/" rest))
    (declare (ignore name))
    (unless (and directory e) (signal-file-error rest "no file ~A" rest))
    (multiple-value-bind (to new-name target) (resolve-fat-entry v (string-right-trim "/" new-rest))
      (unless to (signal-file-error new-rest "no directory for ~A" new-rest))
      (when (and target (not (eq (dirent/offset target) (dirent/offset e))))
        (if (dirent-directory? target)
            (signal-file-error new-rest "~A is a directory" new-rest)
            (vol-delete v (string-right-trim "/" new-rest))))
      (multiple-value-bind (bytes) (read-directory v directory)
        (let* ((o (dirent/offset e))
               (entries (name-entries new-name (taken-short-names v to) (dirent/attr e)
                                       (dirent/cluster e) (dirent/size e)))
               (short (car (last entries))))
          ;; the new short entry keeps the old one's attributes, times and first cluster
          (replace short bytes :start1 13 :start2 (+ o 13) :end2 (+ o #.djos-constants:+fat-dirent-bytes+))
          ;; E's offsets stay valid: insertions only take free slots or grow the directory
          (insert-entries v to entries)
          (vflush v)
          (mark-deleted v directory e)
          (vflush v)
          ;; a directory moved elsewhere: its .. names the new parent
          (when (and (dirent-directory? e) (/= to directory))
            (remhash (dirent/cluster e) (fat-volume/directories v))
            (let ((dots (read-chain v (list (dirent/cluster e)) (cluster-bytes v)))
                  (c (if (= to (fat-volume/root v)) 0 to)))
              (put-u16 dots (+ #.djos-constants:+fat-dirent-bytes+ 20) (ash c -16))
              (put-u16 dots (+ #.djos-constants:+fat-dirent-bytes+ 26) (logand c #xFFFF))
              (write-chain v (list (dirent/cluster e)) dots)
              (vflush v)))
          t)))))

(defun vol-files (v rest recursive &optional include-directories)
  "List mount-relative files below REST. Optionally include directory names ending in slash."
  (let ((cluster (resolve-directory v (split-rest rest)))
        (prefix (if (or (string= rest "") (char= (char rest (- (length rest) 1)) #\/)) rest (concatenate 'string rest "/"))))
    (when cluster
      ;; every list spliced is fresh: VOL-FILES's result, or a LIST
      (mapcan (lambda (e)
                (if (dirent-directory? e)
                    (let ((child (concatenate 'string prefix (dirent/name e) "/")))
                      (cond (recursive (vol-files v child t))
                            (include-directories (list child))))
                    (list (concatenate 'string prefix (dirent/name e)))))
              (nth-value 3 (directory-for-lookup v cluster))))))

;;; Files by range (D90): reads of the clusters that hold the range, writes in place, new clusters
;;; linked to the tail, then the directory entry

(defun file-clusters (v first)
  "The chain from cluster FIRST as a vector with a fill pointer (empty for 0), cached until the FAT
changes; a write that makes the file longer pushes its new clusters onto it."
  (or (and (plusp first) (gethash first (fat-volume/chains v)))
      (let* ((chain (fat-cluster-chain v first))
             (clusters (make-array (length chain) :adjustable t :fill-pointer (length chain))))
        ;; by index: :INITIAL-CONTENTS copies a long list through more memory than the heap has
        (do ((k 0 (+ k 1)) (c chain (cdr c))) ((null c)) (setf (aref clusters k) (car c)))
        (when (plusp first) (setf (gethash first (fat-volume/chains v)) clusters))
        clusters)))

(defun vol-file (v rest)
  "The directory entry of the file REST, or NIL; then its directory's bytes and chain."
  (multiple-value-bind (directory name e bytes chain) (resolve-fat-entry v rest)
    (declare (ignore name))
    (if (and directory e (not (dirent-directory? e)))
        (values e bytes chain)
        nil)))

(defun vol-size (v rest)
  "Return the byte size of file REST on V, or NIL when no file matches."
  (let ((e (vol-file v rest))) (and e (dirent/size e))))

(defun clusters-span (v clusters start end function)
  "Calls FUNCTION for each run of consecutive clusters of CLUSTERS that holds bytes of [START, END)
of the file: with the run's first sector, the run's part of the range, as a first and an end byte
of the file, and the file byte at that first sector."
  (let* ((cb (cluster-bytes v)) (last (floor (- end 1) cb)) (k (floor start cb)))
    (when (>= last (length clusters))
      (setf (fat-volume/read-only v) t)
      (volume-error v "a cluster chain from ~D is shorter than its file"
                     (if (plusp (length clusters)) (aref clusters 0) 0)))
    (do () ((> k last))
      (let ((n 1))
        (do () ((not (and (<= (+ k n) last) (= (aref clusters (+ k n)) (+ (aref clusters k) n)))))
          (incf n))
        (let* ((run-start (* k cb))
               (a (max start run-start)) (b (min end (* (+ k n) cb)))
               (s0 (floor (- a run-start) +block-sector-bytes+)))
          (funcall function (+ (cluster-sector v (aref clusters k)) s0) a b (+ run-start (* +block-sector-bytes+ s0))))
        (incf k n)))))

(defun read-file-clusters (v e start end out index)
  "Read the bytes [START, END) of the file with directory entry E on V into the octet vector OUT from INDEX."
  (when (< start end)
    (clusters-span v (file-clusters v (dirent/cluster e)) start end
                   (lambda (sector a b at)
                     (block-read-into (fat-volume/device v) (+ (fat-volume/first v) sector) (- a at)
                                      out (+ index (- a start)) (- b a))))))

(defun vol-read-range (v rest offset count)
  "The COUNT bytes of the file REST from OFFSET (fewer at its end), read from the clusters that hold
them; NIL when there is no such file."
  (let ((e (vol-file v rest)))
    (when e
      (let* ((size (dirent/size e))
             (start (min offset size)) (end (min size (+ offset (max count 0))))
             (out (zero-octets (max 0 (- end start)))))
        (read-file-clusters v e start end out 0)
        out))))

(defun vol-read-into (v rest offset out index count)
  "Read the COUNT bytes of the file REST from OFFSET (fewer at its end) into the octet vector OUT from INDEX.
Return how many there were, or NIL when there is no such file."
  (let ((e (vol-file v rest)))
    (when e
      (let ((end (min (dirent/size e) (+ offset count))))
        (read-file-clusters v e offset end out index)
        (max 0 (- end offset))))))

(defun vol-patch-dirent (v bytes chain e cluster size)
  "Writes E's first CLUSTER, SIZE and the time now into its directory (BYTES on CHAIN), then flushes."
  (multiple-value-bind (date time) (fat-now)
    (let ((o (dirent/offset e)))
      (put-u16 bytes (+ o 20) (ash cluster -16)) (put-u16 bytes (+ o 26) (logand cluster #xFFFF))
      (put-u32 bytes (+ o 28) size)
      (put-u16 bytes (+ o 22) time) (put-u16 bytes (+ o 24) date)
      (write-directory-range v bytes chain o (+ o #.djos-constants:+fat-dirent-bytes+))))
  (vflush v))

(defun vol-set-date (v rest date)
  "Give the file REST the write date DATE (a universal time) in its directory entry, then flush: T, or NIL when
there is no such file."
  (check-writable v)
  (multiple-value-bind (directory name e bytes chain) (resolve-fat-entry v rest)
    (declare (ignore name))
    (when (and directory e (not (dirent-directory? e)))
      (multiple-value-bind (fat-date fat-time) (fat-date-time date)
        (let ((o (dirent/offset e)))
          (put-u16 bytes (+ o 22) fat-time) (put-u16 bytes (+ o 24) fat-date)
          (write-directory-range v bytes chain o (+ o #.djos-constants:+fat-dirent-bytes+))))
      (vflush v)
      t)))

(defun vol-write-range (v rest offset octets)
  "Writes OCTETS into the file REST at OFFSET (D90), creating it when there is none: the bytes in
place, and in new clusters (zeros in a gap), flush; the new clusters linked to the tail, flush; the
directory entry's size, flush."
  (check-writable v)
  (unless (vol-file v rest)
    (multiple-value-bind (directory name e) (resolve-fat-entry v rest)
      (declare (ignore name))
      (unless directory (signal-file-error rest "no directory for ~A" rest))
      (when e (signal-file-error rest "~A is a directory" rest)))
    (vol-store v rest (zero-octets 0)))
  (multiple-value-bind (e bytes chain) (vol-file v rest)
    (let* ((size (dirent/size e))
           (end (+ offset (length octets))) (new-size (max size end))
           (from (min offset size))
           (clusters (file-clusters v (dirent/cluster e)))
           (old-count (length clusters))
           (needed (ceiling new-size (cluster-bytes v)))
           (new '())
           (linked nil))
      (when (> new-size #xFFFFFFFF) (signal-file-error rest "~A: a FAT32 file holds less than 4 GiB" rest))
      (when (> needed old-count) (setq new (allocate-fat-clusters v (- needed old-count))))
      ;; the new clusters on the cached chain, taken off again unless they are linked
      (dolist (c new) (vector-push-extend c clusters))
      (unwind-protect
           (progn
             (when (< from end)
               (clusters-span v clusters from end
                               (lambda (sector a b at)
                                 ;; whole sectors; a partial first or last one with old bytes is read first
                                 (let* ((count (ceiling (- b at) +block-sector-bytes+)) (buffer (zero-octets (* +block-sector-bytes+ count))))
                                   (when (and (/= a at) (< at size))
                                     (replace buffer (vread v sector 1)))
                                   (when (and (/= 0 (mod (- b at) +block-sector-bytes+)) (< b size) (or (> count 1) (= a at)))
                                     (replace buffer (vread v (+ sector count -1) 1) :start1 (* +block-sector-bytes+ (- count 1))))
                                   ;; zeros from the old end to OFFSET, then the octets
                                   (when (< (max a size) (min b offset))
                                     (fill buffer 0 :start (- (max a size) at) :end (- (min b offset) at)))
                                   (when (< (max a offset) b)
                                     (replace buffer octets :start1 (- (max a offset) at)
                                                            :start2 (- (max a offset) offset) :end2 (- b offset)))
                                   (vwrite v sector buffer)))))
             (vflush v)
             (when new
               (link-chain v new)
               (when (plusp old-count) (fat-set v (aref clusters (- old-count 1)) (first new)))
               (fat-write v)
               (vflush v)
               (setf (gethash (aref clusters 0) (fat-volume/chains v)) clusters))
             (setq linked t))
        (unless linked (setf (fill-pointer clusters) old-count)))
      (vol-patch-dirent v bytes chain e (if (plusp (length clusters)) (aref clusters 0) 0) new-size)
      t)))

(defun vol-replace-clusters (v e bytes chain octets first end)
  "Give the file of the directory entry E (in BYTES on CHAIN) the contents OCTETS, as long as the old ones and different
from them only in its clusters from number FIRST to before END.  Those are written to free clusters, flush; the new
clusters linked to each other and to the old cluster END, flush; then the one link that led to the old cluster FIRST
is changed, flush.  That is the FAT entry of the cluster before, or the directory entry, so a crash leaves the old file
or the new one, and at worst clusters that belong to no file (D221)."
  (let* ((clusters (file-clusters v (dirent/cluster e))) (count (length clusters))
         (new (allocate-fat-clusters v (- end first)))
         (old (let next ((k (- end 1)) (old '()))
                (if (< k first) old (next (- k 1) (cons (aref clusters k) old))))))
    (write-chain v new (octet-subseq octets (* first (cluster-bytes v)) (min (length octets) (* end (cluster-bytes v)))))
    (vflush v)
    (link-chain v new)
    (when (< end count) (fat-set v (car (last new)) (aref clusters end)))
    (fat-write v)
    (vflush v)
    (when (plusp first)
      (fat-set v (aref clusters (- first 1)) (first new))
      (fat-write v)
      (vflush v))
    (replace clusters new :start1 first)
    ;; this switches the chain when FIRST is 0, and brings the date up to date either way
    (vol-patch-dirent v bytes chain e (aref clusters 0) (length octets))
    (free-chain v old)
    (fat-write v)
    (vflush v)
    (setf (gethash (aref clusters 0) (fat-volume/chains v)) clusters)
    t))

(defun vol-store-changed (v rest octets prefix suffix)
  "Make OCTETS the contents of the file REST, whose first PREFIX and last SUFFIX bytes are the old file's: an addition
is written as a range, and contents of the old length by the clusters that change.  Anything else replaces the file: a
chain can lead to a cluster from one place only, so an old and a new file of different lengths cannot share one."
  (check-writable v)
  (multiple-value-bind (e bytes chain) (vol-file v rest)
    (let* ((size (length octets)) (cb (cluster-bytes v)) (old-size (if e (dirent/size e) 0)))
      (cond ((zerop old-size) (vol-store v rest octets))
            ((and (< old-size size) (= prefix old-size))
             (vol-write-range v rest old-size (octet-subseq octets old-size size)))
            ((or (/= old-size size) (< (length (file-clusters v (dirent/cluster e))) (ceiling size cb)))
             (vol-store v rest octets))
            ((= prefix size) (vol-patch-dirent v bytes chain e (dirent/cluster e) size) t)
            (t (vol-replace-clusters v e bytes chain octets (floor prefix cb) (ceiling (- size suffix) cb)))))))

(defun vol-truncate (v rest size)
  "Makes the file REST SIZE bytes long (D90): zeros written past its end, or the directory entry's
size, flush, then the clusters past SIZE freed, flush.  NIL when there is no such file."
  (check-writable v)
  (multiple-value-bind (e bytes chain) (vol-file v rest)
    (cond ((null e) nil)
          ((> size (dirent/size e))
           (do ((at (dirent/size e) (+ at 1048576))) ((>= at size) t)
             (vol-write-range v rest at (zero-octets (min 1048576 (- size at))))))
          (t (let* ((clusters (file-clusters v (dirent/cluster e)))
                    (keep (ceiling size (cluster-bytes v))))
               (vol-patch-dirent v bytes chain e (if (plusp keep) (aref clusters 0) 0) size)
               (when (< keep (length clusters))
                 (when (plusp keep) (fat-set v (aref clusters (- keep 1)) #.djos-constants:+fat32-eoc+))
                 (do ((k keep (+ k 1))) ((>= k (length clusters))) (fat-set v (aref clusters k) 0))
                 (fat-write v)
                 (vflush v))
               t)))))

(defun volume-handler (v)
  "Return a mount handler that serializes pathname operations, including range I/O, under V's
mutex."
  (lambda (operation rest &rest arguments)
    (call-with-io-mutex (fat-volume/mutex v)
      (lambda ()
        (ecase operation
          (:entry (vol-entry v rest))
          (:date (vol-date v rest))
          (:store (vol-store v rest (first arguments)))
          (:store-changed (vol-store-changed v rest (first arguments) (second arguments) (third arguments)))
          (:store-chunks (vol-store v rest (first arguments) (second arguments)))
          (:delete (vol-delete v rest))
          (:delete-directory (vol-delete v rest t))
          (:rename (vol-rename v rest (first arguments)))
          (:directory-p (vol-directory? v rest))
          (:make-directory (vol-make-directory v rest))
          (:files (vol-files v rest (first arguments)))
          (:directory-entries (vol-files v rest nil t))
          (:operations '(:size :read-range :read-into :write-range :truncate :flush :store-changed :store-chunks :directory-entries
                         :set-date))
          (:set-date (vol-set-date v rest (first arguments)))
          (:flush (vflush v))
          (:size (vol-size v rest))
          (:read-range (vol-read-range v rest (first arguments) (second arguments)))
          (:read-into (vol-read-into v rest (first arguments) (second arguments) (third arguments) (fourth arguments)))
          (:write-range (vol-write-range v rest (first arguments) (second arguments)))
          (:truncate (vol-truncate v rest (first arguments))))))))
