;;; -*- mode: lisp; -*-
;;; FAT32's directories (DATA-DISK.md 6; split from fat.lisp): reading entries and long names, looking names up, and
;;; adding and removing entries.

(in-package "DJOS-SYSTEM")

;;; ---- directories

(defstruct (dirent (:conc-name dirent/) (:predicate dirent?)
                   (:constructor make-dirent (name short attr cluster size date time offset first-offset)))
  "A decoded FAT directory entry with its 8.3 alias and optional long name. FIRST-OFFSET and
OFFSET locate the first and last 32-byte slots of the entry in the directory, in bytes."
  (name nil :read-only t)                                  ; the long name, or the short one with its case bits
  (short nil :read-only t)                                 ; the 11 bytes of the short name, a string
  (attr nil :read-only t) (cluster nil :read-only t) (size nil :read-only t)
  (date nil :read-only t) (time nil :read-only t)
  (offset nil :read-only t)                                ; of the short entry in the directory
  (first-offset nil :read-only t))                         ; of its first long-name entry (or the short entry)

(defun dirent-directory? (e)
  "Test the directory attribute bit in FAT entry E."
  (logtest (dirent/attr e) #x10))

(defun lfn-checksum (bytes o)
  "Compute the VFAT long-name checksum of the eleven short-name bytes at offset O in BYTES."
  (let ((sum 0))
    (dotimes (k #.djos-constants:+fat-name-bytes+ sum)
      (setq sum (logand (+ (ash (logand sum 1) 7) (ash sum -1) (aref bytes (+ o k))) 255)))))

(defparameter *lfn-positions* '(1 3 5 7 9 14 16 18 20 22 24 28 30)
  "Byte offsets of the thirteen UTF-16 code units in a VFAT long-name entry, in name order.")

(defun short-display-name (bytes o)
  "Decode the padded 8.3 entry at offset O in BYTES, restoring an escaped first byte and applying
the base and extension case bits."
  (let* ((raw (map 'string #'code-char (subseq bytes o (+ o #.djos-constants:+fat-name-bytes+))))
         (base (string-right-trim " " (subseq raw 0 8)))
         (ext (string-right-trim " " (subseq raw 8 #.djos-constants:+fat-name-bytes+)))
         (case-bits (aref bytes (+ o 12))))
    (when (and (plusp (length base)) (char= (char base 0) (code-char 5)))
      (setf (char base 0) (code-char #.djos-constants:+fat-deleted+)))
    (when (logtest case-bits 8) (setq base (string-downcase base)))
    (when (logtest case-bits 16) (setq ext (string-downcase ext)))
    (if (plusp (length ext)) (concatenate 'string base "." ext) base)))

(defun parse-directory (bytes)
  "The entries of the directory BYTES (no volume label, . or ..): a list of DIRENT."
  (let ((entries '()) (parts nil) (count 0) (sum 0) (start 0))
    (do ((o 0 (+ o #.djos-constants:+fat-dirent-bytes+))) ((>= o (length bytes)))
      (let ((b0 (aref bytes o)) (attr (aref bytes (+ o #.djos-constants:+fat-attr-offset+))))
        (cond ((zerop b0) (return))
              ((= b0 #.djos-constants:+fat-deleted+) (setq parts nil))
              ((= (logand attr #x3F) #.djos-constants:+lfn-attr+)
               (let ((ordinal (logand b0 #x3F)))
                 (when (logtest b0 #x40)
                   (setq count ordinal parts (make-array (max ordinal 1) :initial-element nil)
                         sum (aref bytes (+ o #.djos-constants:+lfn-checksum-offset+)) start o))
                 (if (and parts (<= 1 ordinal count) (= sum (aref bytes (+ o #.djos-constants:+lfn-checksum-offset+))))
                     (setf (aref parts (- ordinal 1))
                           (mapcar (lambda (p) (u16 bytes (+ o p))) *lfn-positions*))
                     (setq parts nil))))
              ((logtest attr 8) (setq parts nil))            ; the volume label
              (t
               (let* ((short (map 'string #'code-char (subseq bytes o (+ o #.djos-constants:+fat-name-bytes+))))
                      (long (and parts (= sum (lfn-checksum bytes o)) (every #'identity parts)
                                 (let ((name '()))                ; each part's units, to a 0 or #xFFFF
                                   (map nil (lambda (units)
                                              (dolist (u units)
                                                (when (or (= u 0) (= u #xFFFF)) (return))
                                                (push u name)))
                                        parts)
                                   (map 'string #'code-char (nreverse name))))))
                 (unless (or (string= short ".          ") (string= short "..         "))
                   (push (make-dirent (or long (short-display-name bytes o)) short attr
                                       (logior (ash (u16 bytes (+ o 20)) 16) (u16 bytes (+ o 26)))
                                       (little-endian-u32 bytes (+ o 28)) (u16 bytes (+ o 24)) (u16 bytes (+ o 22))
                                       o (if long start o))
                         entries))
                 (setq parts nil))))))
    (nreverse entries)))

(defun read-directory (v cluster)
  "The bytes of the directory at CLUSTER and its chain: two values."
  (let ((chain (fat-cluster-chain v cluster)))
    (values (read-chain v chain (* (length chain) (cluster-bytes v))) chain)))

(defun write-directory-range (v bytes chain start end)
  "Write the sectors of directory BYTES on CHAIN that overlap bytes START through END exclusive."
  (remhash (first chain) (fat-volume/directories v))
  (let ((cb (cluster-bytes v)) (last (floor (- end 1) +block-sector-bytes+)))
    (do ((k (floor start +block-sector-bytes+) (+ k 1))) ((> k last))
      (let ((cluster (nth (floor (* k +block-sector-bytes+) cb) chain)))
        (vwrite v (+ (cluster-sector v cluster) (floor (mod (* k +block-sector-bytes+) cb) +block-sector-bytes+))
                 (subseq bytes (* k +block-sector-bytes+) (* (+ k 1) +block-sector-bytes+)))))))

(defun split-rest (rest)
  "The components of REST (\"a/b/c.txt\"), without empty ones."
  (let ((parts '()))
    (let next ((start 0))
      (let ((slash (position #\/ rest :start start)))
        (let ((part (subseq rest start (or slash (length rest)))))
          (when (plusp (length part)) (push part parts)))
        (if slash (next (+ slash 1)) (nreverse parts))))))

(defun directory-for-lookup (v cluster)
  "Cache directory bytes, chain, a case-insensitive index of both FAT names and entries.
Keep the first entry for each spelling, as a linear scan in disk order would."
  (let* ((cache (fat-volume/directories v))
         (cached (gethash cluster cache)))
    (if cached
        (values-list cached)
        (multiple-value-bind (bytes chain) (read-directory v cluster)
          (let ((index (make-hash-table :test 'equalp)) (entries (parse-directory bytes)))
            (dolist (e entries)
              (let ((name (dirent/name e)) (offset (dirent/offset e)))
                (unless (gethash name index) (setf (gethash name index) e))
                (when (/= offset (dirent/first-offset e))
                  (let ((alias (short-display-name bytes offset)))
                    (unless (gethash alias index) (setf (gethash alias index) e))))))
            (when (>= (hash-table-count cache) 64) (clrhash cache))
            (setf (gethash cluster cache) (list bytes chain index entries))
            (values bytes chain index entries))))))

(defun find-dirent (v cluster name)
  "The entry named NAME (without regard to case) in the directory at CLUSTER, or NIL; then the
directory's bytes and chain."
  (multiple-value-bind (bytes chain index) (directory-for-lookup v cluster)
    (values (gethash name index) bytes chain)))

(defun resolve-directory (v parts)
  "The cluster of the directory named by the components PARTS, or NIL."
  (let ((cluster (fat-volume/root v)))
    (dolist (part parts cluster)
      (let ((e (find-dirent v cluster part)))
        (unless (and e (dirent-directory? e)) (return nil))
        (setq cluster (if (zerop (dirent/cluster e)) (fat-volume/root v) (dirent/cluster e)))))))

(defun resolve-fat-entry (v rest)
  "For the file REST: its directory's cluster (NIL when it does not exist), its name, and its entry
or NIL, the directory's bytes and chain."
  (let* ((parts (split-rest rest))
         (directory (and parts (resolve-directory v (butlast parts))))
         (name (car (last parts))))
    (if directory
        (multiple-value-bind (e bytes chain) (find-dirent v directory name)
          (values directory name e bytes chain))
        (values nil name nil nil nil))))

;;; ---- names written (DATA-DISK.md 6.3)

(defun valid-long-name? (name)
  "Test whether NAME meets the FAT writer's length, character and trailing-dot or space
restrictions and is not a dot entry."
  (and (<= 1 (length name) 255)
       (not (member name '("." "..") :test #'string=))
       (every (lambda (c) (and (>= (char-code c) 32) (< (char-code c) #x10000) (not (find c "\"*/:<>?\\|")))) name)
       (not (find (char name (- (length name) 1)) " ."))))

(defun short-char? (c)
  "Test whether C is accepted in the base or extension of an 8.3 name."
  (or (char<= #\A (char-upcase c) #\Z) (digit-char-p c) (find c "$%'-_@~`!(){}^#&")))

(defun single-case-8.3 (name)
  "For a name that is a valid 8.3 name with each part in one case: its 11-byte short name and its
NTRes case bits; else NIL."
  (let* ((dot (position #\. name))
         (base (subseq name 0 (or dot (length name))))
         (ext (if dot (subseq name (+ dot 1)) "")))
    (flet ((one-case (s) (or (string= s (string-upcase s)) (string= s (string-downcase s))))
           (lower (s) (and (some #'alpha-char-p s) (string= s (string-downcase s)))))
      (when (and (<= 1 (length base) 8) (<= (length ext) 3)
                 (or (null dot) (plusp (length ext)))
                 (every #'short-char? base) (every #'short-char? ext)
                 (one-case base) (one-case ext))
        (values (format nil "~8A~3A" (string-upcase base) (string-upcase ext))
                (logior (if (lower base) 8 0) (if (lower ext) 16 0)))))))

(defun alias-short-name (name taken)
  "The numeric-tail alias BASIS~N of NAME, unique among the short names TAKEN."
  (flet ((clean (s limit)
           (let ((kept (map 'string (lambda (c) (if (short-char? c) (char-upcase c) #\_))
                            (remove-if (lambda (c) (or (char= c #\Space) (char= c #\.))) s))))
             (subseq kept 0 (min limit (length kept))))))
    (let* ((dot (position #\. name :from-end t))
           (basis (clean (subseq name 0 (or dot (length name))) 8))
           (ext (if dot (clean (subseq name (+ dot 1)) 3) "")))
      (when (string= basis "") (setq basis "F"))
      (let next ((n 1))
        (let* ((tail (format nil "~~~D" n))
               (short (format nil "~8A~3A"
                              (concatenate 'string (subseq basis 0 (min (length basis) (- 8 (length tail)))) tail)
                              ext)))
          (if (member short taken :test #'string=) (next (+ n 1)) short))))))

(defun name-entries (name taken attr cluster size)
  "The 32-byte entries for a new entry NAME (LFN entries, then the short entry): a list of octet
vectors."
  (unless (valid-long-name? name) (error 'simple-file-error :pathname name :format-control "~S is not a valid FAT name" :format-arguments (list name)))
  (multiple-value-bind (direct case-bits) (single-case-8.3 name)
    (when (and direct (member direct taken :test #'string=)) (setq direct nil))
    (let* ((short (or direct (alias-short-name name taken)))
           (entry (zero-octets #.djos-constants:+fat-dirent-bytes+)))
      (multiple-value-bind (date time) (fat-now)
        (dotimes (k #.djos-constants:+fat-name-bytes+) (setf (aref entry k) (char-code (char short k))))
        (setf (aref entry #.djos-constants:+fat-attr-offset+) attr (aref entry 12) (if direct case-bits 0))
        (put-u16 entry 14 time) (put-u16 entry 16 date) (put-u16 entry 18 date)
        (put-u16 entry 20 (ash cluster -16)) (put-u16 entry 22 time) (put-u16 entry 24 date)
        (put-u16 entry 26 (logand cluster #xFFFF)) (put-u32 entry 28 size))
      (if direct
          (list entry)
          (let* ((count (ceiling (length name) #.djos-constants:+lfn-units+))
                 (units (append (map 'list #'char-code name)
                                (when (plusp (mod (length name) #.djos-constants:+lfn-units+)) (list 0))
                                (make-list (* #.djos-constants:+lfn-units+ count) :initial-element #xFFFF)))
                 (sum (lfn-checksum entry 0)))
            ;; the LFN entries from the last ordinal down to 1, then the short entry
            (let ((lfns '()))
              (dotimes (k count (append lfns (list entry)))
                (let ((ordinal (+ k 1)) (e (zero-octets #.djos-constants:+fat-dirent-bytes+)))
                  (setf (aref e 0) (if (= ordinal count) (logior ordinal #x40) ordinal)
                        (aref e #.djos-constants:+fat-attr-offset+) #.djos-constants:+lfn-attr+
                        (aref e #.djos-constants:+lfn-checksum-offset+) sum)
                  (mapc (lambda (p u) (put-u16 e p u)) *lfn-positions* (nthcdr (* #.djos-constants:+lfn-units+ (- ordinal 1)) units))
                  (push e lfns)))))))))

(defun insert-entries (v directory entries)
  "Writes ENTRIES (32-byte vectors) into free slots of the directory at DIRECTORY, growing it by a
zeroed cluster when there is no room; the offset of the last one."
  (multiple-value-bind (bytes chain) (read-directory v directory)
    (let* ((k (length entries))
           (slot (let ((run 0))               ; the first K free entries in a row
                   (do ((o 0 (+ o #.djos-constants:+fat-dirent-bytes+))) ((>= o (length bytes)) nil)
                     (if (member (aref bytes o) '(0 #.djos-constants:+fat-deleted+)) (incf run) (setq run 0))
                     (when (= run k) (return (- o (* #.djos-constants:+fat-dirent-bytes+ (- k 1)))))))))
      (unless slot
        ;; one more cluster: zeroed and flushed before the FAT links it
        (remhash directory (fat-volume/directories v))
        (let ((new (first (allocate-fat-clusters v 1))))
          (write-chain v (list new) (zero-octets 0))
          (vflush v)
          (fat-set v new #.djos-constants:+fat32-eoc+)
          (fat-set v (car (last chain)) new)
          (fat-write v)
          (vflush v)
          (return-from insert-entries (insert-entries v directory entries))))
      (let ((o slot)) (dolist (e entries) (replace bytes e :start1 o) (incf o #.djos-constants:+fat-dirent-bytes+)))
      (write-directory-range v bytes chain slot (+ slot (* #.djos-constants:+fat-dirent-bytes+ k)))
      (+ slot (* #.djos-constants:+fat-dirent-bytes+ (- k 1))))))

(defun mark-deleted (v directory e)
  "Marks the entries of E in the directory at DIRECTORY deleted."
  (multiple-value-bind (bytes chain) (read-directory v directory)
    (do ((o (dirent/first-offset e) (+ o #.djos-constants:+fat-dirent-bytes+))) ((> o (dirent/offset e)))
      (setf (aref bytes o) #.djos-constants:+fat-deleted+))
    (write-directory-range v bytes chain (dirent/first-offset e) (+ (dirent/offset e) #.djos-constants:+fat-dirent-bytes+))))

(defun taken-short-names (v directory)
  "List the raw, space-padded short names in DIRECTORY on V for alias collision checks."
  (multiple-value-bind (bytes) (read-directory v directory)
    (let ((names '()))
      (do ((o 0 (+ o #.djos-constants:+fat-dirent-bytes+))) ((or (>= o (length bytes)) (zerop (aref bytes o))) (nreverse names))
        (unless (or (= (aref bytes o) #.djos-constants:+fat-deleted+)
                    (= (logand (aref bytes (+ o #.djos-constants:+fat-attr-offset+)) #x3F) #.djos-constants:+lfn-attr+))
          (push (map 'string #'code-char (subseq bytes o (+ o #.djos-constants:+fat-name-bytes+))) names))))))
