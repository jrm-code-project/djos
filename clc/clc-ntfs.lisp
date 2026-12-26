;;; -*- mode: lisp; -*-
;;; NTFS on the host (DECISIONS.md D69).  The reader, clc-runtime/ntfs.lisp, is portable Common
;;; Lisp: its forms are evaluated here in DJOS-NTFS and read the test volume Windows made
;;; (tools/make-ntfs-fixture.ps1), which is kept packed in clc-tests/ntfs-fixture.bin.  CLC-QEMU
;;; ntfs-volume mounts the same disk on the target.

(defpackage "DJOS-NTFS" (:use "COMMON-LISP")
  (:documentation "Host namespace for portable NTFS readers, writers and byte
helpers.  Tests use the runtime implementation directly on in-memory copies
of a Windows fixture and on disks modified by the guest.")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(eval-when (:compile-toplevel :load-toplevel :execute) (require :sb-md5))

(in-package "DJOS-CLC-TEST")

(defun load-ntfs-core ()
  "Evaluates the forms of clc-runtime/bytes.lisp, ntfs.lisp and ntfs-write.lisp in DJOS-NTFS (their
IN-PACKAGE skipped)."
  (let ((*package* (find-package "DJOS-NTFS")))
    (dolist (file '("clc-runtime/bytes.lisp" "clc-runtime/ntfs.lisp" "clc-runtime/ntfs-write.lisp"))
      (with-open-file (in (asdf:system-relative-pathname "djos-clc" file))
        (do ((form (read in nil in) (read in nil in)))
            ((eq form in))
          (unless (and (consp form) (string= (symbol-name (car form)) "IN-PACKAGE"))
            (eval form)))))))

(load-ntfs-core)

;;; ---- the fixture: the disk as "DJOSNTF1", its length (u64), then pieces of (zeros u32, literal
;;; length u32, the literal bytes), the runs of 16 or more zeros left out.  Packing changes one thing
;;; Windows wrote: the $LogFile past its two restart pages is zeroed (the reader never reads it, and
;;; its records were most of the fixture's size).

(defparameter *ntfs-fixture* (asdf:system-relative-pathname "djos-clc" "clc-tests/ntfs-fixture.bin")
  "Default pathname of the packed Windows test disk, not a mountable image.
UNPACK-NTFS-FIXTURE expands it into fresh disk bytes for each test.")

(defun pack-ntfs-fixture (image &optional (out *ntfs-fixture*))
  "Pack the raw IMAGE made by tools/make-ntfs-fixture.ps1 into OUT and return
its packed size in bytes.  Zero the journal beyond its two restart pages in
memory and encode zero runs separately from literals in DJOSNTF1 format."
  (let* ((disk (read-octets-file image)) (n (length disk)) (pieces '()) (i 0))
    (let* ((first (djos-ntfs::u64 disk (+ 1024 32)))
           (fs (fixture-volume disk))
           (log (djos-ntfs::ntfs-find (djos-ntfs::ntfs-attributes fs 2) #x80)))
      (map nil (lambda (run)
                 (destructuring-bind (vcn count lcn) run
                   (when lcn
                     (do ((k (max vcn 2) (1+ k))) ((>= k (+ vcn count)))
                       (let ((o (+ (* 512 first) (* 4096 (+ lcn (- k vcn))))))
                         (fill disk 0 :start o :end (+ o 4096)))))))
           (djos-ntfs::ntfs-attr/runs log)))
    (flet ((zero-run (j)
             "Count consecutive zero bytes beginning at J, stopping at the disk's end."
             (do ((k j (1+ k))) ((not (and (< k n) (zerop (aref disk k)))) (- k j)))))
      (do () ((>= i n))
        (let* ((zeros (zero-run i)) (start (+ i zeros)) (j start))
          ;; the literal ends where 16 zeros (or the disk) begin
          (do () ((not (and (< j n) (or (plusp (aref disk j)) (< (zero-run j) 16))))) (incf j))
          (push (list zeros start j) pieces)
          (setq i j))))
    (with-open-file (s out :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (flet ((u (x bytes)
               "Emit the low BYTES of X least significant byte first to the fixture stream."
               (dotimes (k bytes) (write-byte (ldb (byte 8 (* 8 k)) x) s))))
        (write-sequence (map 'vector #'char-code "DJOSNTF1") s)
        (u n 8)
        (dolist (piece (nreverse pieces))
          (destructuring-bind (zeros start end) piece
            (u zeros 4) (u (- end start) 4) (write-sequence disk s :start start :end end))))
      (file-length s))))

(defun unpack-ntfs-fixture (&optional (packed *ntfs-fixture*))
  "Expand the DJOSNTF1 file at PACKED into a fresh disk octet vector.
Check the signature and assert that zero runs and literals fill the declared size."
  (let* ((p (read-octets-file packed)) (i 16))
    (flet ((u (at bytes)
             "Read a little-endian unsigned field of BYTES octets at packed offset AT."
             (let ((sum 0)) (dotimes (k bytes sum) (incf sum (ash (aref p (+ at k)) (* 8 k)))))))
      (assert (equal (map 'string #'code-char (subseq p 0 8)) "DJOSNTF1"))
      (let ((disk (make-array (u 8 8) :element-type '(unsigned-byte 8) :initial-element 0)) (o 0))
        (do () ((>= i (length p)))
          (let ((zeros (u i 4)) (literal (u (+ i 4) 4)))
            (incf o zeros)
            (replace disk p :start1 o :start2 (+ i 8) :end2 (+ i 8 literal))
            (incf o literal)
            (setq i (+ i 8 literal))))
        (assert (= o (length disk)))
        disk))))

(defun fixture-volume (disk)
  "Opens the NTFS volume of the first GPT partition of DISK (octets)."
  (let* ((entry 1024) (first (djos-ntfs::u64 disk (+ entry 32))) (last (djos-ntfs::u64 disk (+ entry 40))))
    (djos-ntfs::ntfs-open (lambda (sector count)
                            (subseq disk (* 512 (+ first sector)) (* 512 (+ first sector count))))
                          (+ (- last first) 1))))

(defun ntfs-block? (octets k &optional (o (* k 4096)))
  "True if the 4 KiB at O of OCTETS (by default its K-th block) are the fixture's block K: its name,
then zeros."
  (let ((name (map '(vector (unsigned-byte 8)) #'char-code (format nil "block ~5,'0D~%" k))))
    (and (equalp (subseq octets o (+ o (length name))) name)
         (not (position-if-not #'zerop octets :start (+ o (length name)) :end (+ o 4096))))))

(defun compressed-fixture-text ()
  "Reconstruct the expected uncompressed fixture text independently of NTFS:
6,000 newline-terminated records numbered from zero."
  (with-output-to-string (s) (dotimes (i 6000) (format s "line ~D of the compressed file~%" i))))

(defun ntfs-string (octets)
  "Interpret each fixture byte in OCTETS as a character code, not as part
of a multibyte encoding, and return the resulting string."
  (map 'string #'code-char octets))

(in-suite clc)

(test ntfs-reads-windows-volume
  "The reader opens the volume Windows made and reads it as Windows wrote it: the label and version,
the root without its metadata files or DOS names, a 400-file directory of several INDX records in
collation order, resident and non-resident files, a file in 308 runs spread by an attribute list
over extension records, an LZNT1-compressed file (against the same bytes stored plainly), a sparse
file, Unicode names, lookups without regard to case and by 8.3 name, and write dates."
  (let ((fs (fixture-volume (unpack-ntfs-fixture))))
    (is (equal (djos-ntfs::ntfs-volume-label fs) "ntfsdata"))
    (is (equal (djos-ntfs::ntfs-volume-version fs) "3.1"))
    (is (not (djos-ntfs::ntfs-volume-dirty? fs)))
    (is (equal (mapcar #'first (djos-ntfs::ntfs-directory fs ""))
               (list "empty.dat" "fragmented.bin" "many" "noise.bin" "packed" "readme.txt" "sparse.bin" "src"
                     "System Volume Information" (format nil "~Cn~Ccode ~C.txt" (code-char #xDC) (code-char #xEF) (code-char #x3BB)))))
    (is (equal (djos-ntfs::ntfs-files fs "many/" nil)
               (let ((names '()))
                 (dotimes (i 400 (nreverse names)) (push (format nil "many/file~4,'0D.bin" i) names)))))
    (is (equal (djos-ntfs::ntfs-files fs "src/" t) '("src/Deeper Still/Long File Name.text" "src/hello.lisp")))
    (is (equal (ntfs-string (car (djos-ntfs::ntfs-file fs "readme.txt"))) (format nil "hello from Windows~%second line~%")))
    (is (= (djos-ntfs::ntfs-file-date fs "README.TXT") (encode-universal-time 0 0 12 10 12 2026 0)))
    (is (= (cdr (djos-ntfs::ntfs-file fs "readme.txt")) (djos-ntfs::ntfs-file-date fs "readme.txt")))
    (is (equal (ntfs-string (car (djos-ntfs::ntfs-file fs "SRC/deeper still/LONGFI~1.TEX"))) "deep"))
    (is (equal (ntfs-string (car (djos-ntfs::ntfs-file fs (format nil "~Cn~Ccode ~C.TXT" (code-char #xFC) (code-char #xCF) (code-char #x39B)))))
               "unicode")
        "$UpCase folds beyond ASCII")
    (is (equalp (car (djos-ntfs::ntfs-file fs "empty.dat")) #()))
    (is (ntfs-block? (car (djos-ntfs::ntfs-file fs "many/file0399.bin")) 399 0))
    (let* ((n (djos-ntfs::ntfs-resolve fs "fragmented.bin"))
           (data (djos-ntfs::ntfs-find (djos-ntfs::ntfs-attributes fs n) #x80))
           (octets (car (djos-ntfs::ntfs-file fs "fragmented.bin"))))
      (is (find #x20 (djos-ntfs::ntfs-record-attributes (djos-ntfs::ntfs-record fs n)) :key #'djos-ntfs::ntfs-attr/type)
          "fragmented.bin has an attribute list")
      (is (> (length (djos-ntfs::ntfs-attr/runs data)) 200))
      (is (= (length octets) (* 1500 4096)))
      (is-true (dotimes (k 1500 t) (unless (ntfs-block? octets k) (return nil)))))
    (let* ((n (djos-ntfs::ntfs-resolve fs "packed/compressed.txt"))
           (data (djos-ntfs::ntfs-find (djos-ntfs::ntfs-attributes fs n) #x80))
           (octets (car (djos-ntfs::ntfs-file fs "packed/compressed.txt")))
           (text (map '(vector (unsigned-byte 8)) #'char-code (compressed-fixture-text)))
           (noise (car (djos-ntfs::ntfs-file fs "noise.bin"))))
      (is (and (logtest (djos-ntfs::ntfs-attr/flags data) 1) (= (djos-ntfs::ntfs-attr/compression-unit data) 4)))
      (is (some (lambda (r) (null (third r))) (djos-ntfs::ntfs-attr/runs data)) "some units are compressed")
      (is (= (length noise) 70000))
      (is (equalp octets (concatenate '(vector (unsigned-byte 8)) text noise text))))
    (let ((octets (car (djos-ntfs::ntfs-file fs "sparse.bin"))))
      (is (= (length octets) (* 1024 1024)))
      (is (equal (ntfs-string (subseq octets 0 12)) (format nil "block 00001~%")))
      (is (equal (ntfs-string (subseq octets (- (length octets) 4096) (- (length octets) 4084))) (format nil "block 00255~%")))
      (is (= (count 0 octets) (- (length octets) 24))))
    (is (null (djos-ntfs::ntfs-file fs "missing.txt")))
    (is (null (djos-ntfs::ntfs-file fs "many/")) "a directory is no file")
    (is (null (djos-ntfs::ntfs-file fs "readme.txt/x")))
    (is (djos-ntfs::ntfs-directory? fs "src/deeper still/"))
    (is (not (djos-ntfs::ntfs-directory? fs "readme.txt/")))
    (is (null (djos-ntfs::ntfs-files fs "nowhere/" t)))))

(test ntfs-detects-damage
  "A record whose update sequence does not match (a torn write) is an error when it is read, never
data; a volume without an NTFS boot sector does not open."
  (let* ((disk (unpack-ntfs-fixture)) (fs (fixture-volume disk))
         (n (djos-ntfs::ntfs-resolve fs "readme.txt"))
         (first (djos-ntfs::u64 disk (+ 1024 32)))
         (mft (djos-ntfs::ntfs-volume/mft fs))
         (vcn (floor (* n 1024) 4096))
         (lcn (djos-ntfs::ntfs-lcn-at mft vcn))
         (at (+ (* 512 first) (* lcn 4096) (mod (* n 1024) 4096) 510)))
    (incf (aref disk at))
    (signals djos-ntfs::ntfs-error (djos-ntfs::ntfs-file (fixture-volume disk) "readme.txt"))
    (decf (aref disk at))
    (is (ntfs-string (car (djos-ntfs::ntfs-file (fixture-volume disk) "readme.txt"))))
    (fill disk 0 :start (* 512 first) :end (* 512 (+ first 1)))
    (signals djos-ntfs::ntfs-error (fixture-volume disk))))

;;; ---- writing (D71)

(defun writable-fixture-volume (disk)
  "Opens the NTFS volume of the first GPT partition of DISK (octets) for changes, written into DISK."
  (let* ((entry 1024) (first (djos-ntfs::u64 disk (+ entry 32))) (last (djos-ntfs::u64 disk (+ entry 40))))
    (djos-ntfs::ntfs-open (lambda (sector count)
                            (subseq disk (* 512 (+ first sector)) (* 512 (+ first sector count))))
                          (+ (- last first) 1)
                          :write (lambda (sector octets)
                                   (assert (zerop (mod (length octets) 512)))
                                   (replace disk octets :start1 (* 512 (+ first sector))))
                          :flush (lambda () t))))

(defun ntfs-tree (fs)
  "Every file of the volume but those of System Volume Information: a hash table, path -> octets."
  (let ((tree (make-hash-table :test #'equal)))
    (dolist (path (djos-ntfs::ntfs-files fs "" t) tree)
      (unless (eql 0 (search "System Volume Information/" path))
        (setf (gethash path tree) (car (djos-ntfs::ntfs-file fs path)))))))

(defun ntfs-log-octets (disk)
  "Read the $LogFile data stream from record 2 of DISK's fixture partition.
Return the journal bytes so tests can compare them before and after writes."
  (let ((fs (fixture-volume disk)))
    (djos-ntfs::ntfs-attr-octets fs (djos-ntfs::ntfs-find (djos-ntfs::ntfs-attributes fs 2) #x80))))

(defun ntfs-free-clusters (fs)
  "Count unallocated clusters in FS by checking each logical cluster number
against the volume bitmap, independently of the files visible in directories."
  (let ((free 0))
    (dotimes (lcn (djos-ntfs::ntfs-total-clusters fs) free)
      (unless (djos-ntfs::ntfs-cluster-used? fs lcn) (incf free)))))

(defun change-ntfs-fixture (disk)
  "Changes the fixture volume of DISK as a user would, then closes it: the tree of files expected,
a hash table path -> octets."
  (let* ((fs (writable-fixture-volume disk))
         (tree (ntfs-tree fs)))
    (labels ((store (path octets &optional (prefix 0) (suffix 0))
               "Write OCTETS at PATH, PREFIX and SUFFIX bytes as they were, and record them in the expected tree."
               (djos-ntfs::ntfs-store fs path octets prefix suffix) (setf (gethash path tree) octets))
             (remove-file (path)
               "Delete PATH from both the fixture and the expected tree."
               (djos-ntfs::ntfs-delete fs path) (remhash path tree))
             (move (from to)
               "Rename FROM to TO and update all descendant paths in the expected tree."
               (djos-ntfs::ntfs-rename fs from to)
               (let ((moved '()))
                 (maphash (lambda (path octets)
                            (cond ((string= path from) (push (cons to octets) moved))
                                  ((eql 0 (search (concatenate 'string from "/") path))
                                   (push (cons (concatenate 'string to (subseq path (length from))) octets) moved))))
                          tree)
                 (dolist (m moved)
                   (remhash (if (string= (car m) to) from (concatenate 'string from (subseq (car m) (length to)))) tree)
                   (setf (gethash (car m) tree) (cdr m))))))
      (store "hello.txt" (text-octets "hello from DJOS"))
      (store "big.bin" (let ((v (make-array 100000 :element-type '(unsigned-byte 8))))
                         (dotimes (i (length v) v) (setf (aref v i) (mod i 251)))))
      ;; random edits, which keep the clusters that stay the same (D221)
      (let ((state (sb-ext:seed-random-state 221)))
        (dotimes (k 12)
          (multiple-value-bind (new prefix suffix) (random-edit (gethash "big.bin" tree) state)
            (when (> (length new) 20000) (store "big.bin" new prefix suffix)))))
      (store "readme.txt" (text-octets "rewritten by DJOS"))
      (store "packed/compressed.txt" (text-octets "no longer compressed"))
      (store "empty.dat" (text-octets "no longer empty"))
      (djos-ntfs::ntfs-make-directory fs "made/")
      (store "made/inner.txt" (text-octets "inner"))
      (dotimes (i 150) (store (format nil "many/new~3,'0D.txt" i) (text-octets (format nil "new file ~D" i))))
      (dotimes (i 50) (remove-file (format nil "many/file~4,'0D.bin" (* 2 i))))
      (remove-file "fragmented.bin")
      (move "noise.bin" "made/noise-moved.bin")
      (move "src" "made/src2")
      (djos-ntfs::ntfs-make-directory fs "empty-dir/")
      (djos-ntfs::ntfs-make-directory fs "gone-dir/")
      (djos-ntfs::ntfs-delete-directory fs "gone-dir/")
      (move "hello.txt" "Hello Again.txt")
      (store "victim.txt" (text-octets "to be replaced"))
      (store "mover.txt" (text-octets "moved over"))
      (move "mover.txt" "victim.txt")
      (djos-ntfs::ntfs-set-date fs "made/inner.txt" (encode-universal-time 12 10 9 8 7 2022 0))   ; SetFileTime
      (djos-ntfs::ntfs-close fs))
    tree))

(defun ntfs-trees-equal? (expected actual)
  "Return true if EXPECTED and ACTUAL contain exactly the same file paths
and equal octet contents, irrespective of hash table traversal order."
  (and (= (hash-table-count expected) (hash-table-count actual))
       (block compare
         (maphash (lambda (path octets)
                    (unless (equalp octets (gethash path actual)) (return-from compare nil)))
                  expected)
         t)))

(in-suite clc)

(test ntfs-writes-volume
  "DJOS changes the volume Windows made (D71): files created resident and in clusters, replaced
(a compressed one now plain, a file with an alternate stream keeping it), deleted (one in 308 runs
with an attribute list), renamed within a directory, into another and over a file, directories
made, moved and deleted; 150 files added to a directory of 400 and 50 taken out, growing the MFT
and rebuilding the index as INDX records under a root.  Reopened, the volume holds exactly the
expected tree, its $LogFile is as Windows left it (clean), its dirty flag clear, and the clusters of
what was deleted are free again."
  (let* ((disk (unpack-ntfs-fixture))
         (log (ntfs-log-octets disk))
         (records (floor (djos-ntfs::ntfs-attr/data-size (djos-ntfs::ntfs-volume/mft (fixture-volume disk))) 1024))
         (expected (change-ntfs-fixture disk))
         (fs (fixture-volume disk)))
    (is (ntfs-trees-equal? expected (ntfs-tree fs)))
    (is (gethash "many/new149.txt" expected))
    (is (equal (mapcar #'first (djos-ntfs::ntfs-directory fs "made/")) '("inner.txt" "noise-moved.bin" "src2")))
    (is (equal (djos-ntfs::ntfs-files fs "many/" nil)
               (sort (copy-list (remove-if-not (lambda (p) (eql 0 (search "many/" p)))
                                               (let ((paths '()))
                                                 (maphash (lambda (k v) (declare (ignore v)) (push k paths)) expected)
                                                 (nreverse paths))))
                     #'string-lessp)))
    (is (djos-ntfs::ntfs-directory? fs "empty-dir/"))
    (is (null (djos-ntfs::ntfs-directory fs "empty-dir/")))
    (is (not (djos-ntfs::ntfs-directory? fs "gone-dir/")))
    (is (> (floor (djos-ntfs::ntfs-attr/data-size (djos-ntfs::ntfs-volume/mft fs)) 1024) records) "the MFT grew")
    (let ((many (djos-ntfs::ntfs-find (djos-ntfs::ntfs-attributes fs (djos-ntfs::ntfs-resolve fs "many/")) #xA0 "$I30")))
      (is (> (djos-ntfs::ntfs-attr/data-size many) (* 10 4096)) "many/ is an index of INDX records"))
    (is (djos-ntfs::ntfs-find (djos-ntfs::ntfs-attributes fs (djos-ntfs::ntfs-resolve fs "readme.txt")) #x80 "extra")
        "readme.txt keeps its alternate data stream")
    (is (not (djos-ntfs::ntfs-volume-dirty? fs)))
    (is (equalp log (ntfs-log-octets disk)) "the $LogFile is untouched")
    (is (null (djos-ntfs::ntfs-write-problem (writable-fixture-volume disk))) "it can be changed again")
    ;; a file stored then deleted gives its clusters back
    (let* ((fs (writable-fixture-volume disk)) (free (ntfs-free-clusters fs)))
      (djos-ntfs::ntfs-store fs "transient.bin" (make-array 200000 :element-type '(unsigned-byte 8) :initial-element 1))
      (is (= (ntfs-free-clusters fs) (- free (ceiling 200000 4096))))
      (djos-ntfs::ntfs-delete fs "transient.bin")
      (is (= (ntfs-free-clusters fs) free))
      ;; SetFileTime's write date (D166): the record's $STANDARD_INFORMATION, read back by a new session too
      (let ((date (encode-universal-time 8 6 5 4 3 2021 0)))
        (is (eq t (djos-ntfs::ntfs-set-date fs "readme.txt" date)))
        (is (= date (djos-ntfs::ntfs-file-date fs "readme.txt")))
        (signals djos-ntfs::ntfs-error (djos-ntfs::ntfs-set-date fs "no-such-file.txt" date))
        (djos-ntfs::ntfs-close fs)
        (is (= date (djos-ntfs::ntfs-file-date (writable-fixture-volume disk) "readme.txt")))))))

(test ntfs-changed-files
  "Three hundred random edits store only the clusters they change (D221): the file is right each time, also to a new
session, and once it is deleted no cluster is missing.  A compressed, a sparse and a resident file are replaced."
  (let* ((disk (unpack-ntfs-fixture)) (fs (writable-fixture-volume disk)) (state (sb-ext:seed-random-state 221))
         (contents (make-array 100000 :element-type '(unsigned-byte 8) :initial-element 9))
         (free (ntfs-free-clusters fs)) (bad 0))
    (djos-ntfs::ntfs-store fs "edited.bin" contents)
    (dotimes (k 300)
      (multiple-value-bind (new prefix suffix) (random-edit contents state)
        (when (< 20000 (length new) 300000)
          (djos-ntfs::ntfs-store fs "edited.bin" new prefix suffix)
          (setq contents new)
          (unless (and (equalp new (car (djos-ntfs::ntfs-file fs "edited.bin")))
                       (= (ntfs-free-clusters fs) (- free (ceiling (length new) 4096))))
            (incf bad)))))
    (is (zerop bad))
    (is (equalp contents (car (djos-ntfs::ntfs-file (fixture-volume disk) "edited.bin"))))
    ;; one byte changed: one cluster of the file's is another
    (djos-ntfs::ntfs-store fs "edited.bin" contents)
    (flet ((clusters ()
             "The numbers of the clusters of edited.bin, in order."
             (mapcan (lambda (run) (let ((first (third run))) (loop for i below (second run) collect (+ first i))))
                     (coerce (djos-ntfs::ntfs-attr/runs
                              (djos-ntfs::ntfs-find (djos-ntfs::ntfs-attributes fs (djos-ntfs::ntfs-resolve fs "edited.bin")) #x80))
                             'list))))
      (let ((before (clusters)))
        (setf (aref contents 9000) (logxor 255 (aref contents 9000)))
        (djos-ntfs::ntfs-store fs "edited.bin" contents 9000 (- (length contents) 9001))
        (is (= 1 (count nil (mapcar #'= before (clusters)))))
        (is (equalp contents (car (djos-ntfs::ntfs-file fs "edited.bin"))))))
    (djos-ntfs::ntfs-delete fs "edited.bin")
    (is (= free (ntfs-free-clusters fs)))
    (dolist (path '("packed/compressed.txt" "sparse.bin" "readme.txt" "fragmented.bin"))
      (let* ((old (car (djos-ntfs::ntfs-file fs path))) (new (copy-seq old)))
        (setf (aref new 3) (logxor 1 (aref new 3)))
        ;; the last has an attribute list, which DJOS does not change
        (if (string= path "fragmented.bin")
            (signals djos-ntfs::ntfs-error (djos-ntfs::ntfs-store fs path new 3 (- (length new) 4)))
            (progn (djos-ntfs::ntfs-store fs path new 3 (- (length new) 4))
                   (is (equalp new (car (djos-ntfs::ntfs-file fs path))) "~A" path)))))
    (djos-ntfs::ntfs-close fs)
    (is (not (djos-ntfs::ntfs-volume-dirty? (fixture-volume disk))))))

(test ntfs-refuses-changes
  "A volume is changed only when Windows left it clean: not when it is dirty, nor when its
$LogFile was not shut down cleanly, nor when opened without a write function; names with a slash,
and a directory over a file, are refused; a change that fails (the volume full) leaves the volume
as it was."
  (let ((disk (unpack-ntfs-fixture)))
    (is (search "read-only" (djos-ntfs::ntfs-write-problem (fixture-volume disk))))
    (signals djos-ntfs::ntfs-error (djos-ntfs::ntfs-store (fixture-volume disk) "x.txt" (text-octets "x")))
    ;; dirty: $VOLUME_INFORMATION's flag set by hand
    (let* ((d (copy-seq disk)) (fs (writable-fixture-volume d)))
      (djos-ntfs::ntfs-set-volume-dirty fs t)
      (let ((fs (writable-fixture-volume d)))
        (is (search "dirty" (djos-ntfs::ntfs-write-problem fs)))
        (signals djos-ntfs::ntfs-error (djos-ntfs::ntfs-store fs "x.txt" (text-octets "x")))))
    ;; an unclean $LogFile: the restart areas' clean flag cleared
    (let* ((d (copy-seq disk)) (fs (writable-fixture-volume d))
           (log (djos-ntfs::ntfs-find (djos-ntfs::ntfs-attributes fs 2) #x80)))
      (dolist (o '(0 4096))
        (let ((page (djos-ntfs::ntfs-read-range fs log o 4096)))
          (when (djos-ntfs::ntfs-magic? page 0 "RSTR")
            (let ((area (djos-ntfs::u16 page 24)))
              (djos-ntfs::put-u16 page (+ area 14) 0)
              (djos-ntfs::ntfs-attr-write fs log o page)))))
      (is (search "shut it down" (djos-ntfs::ntfs-write-problem (writable-fixture-volume d)))))
    (let ((fs (writable-fixture-volume disk)))
      (signals djos-ntfs::ntfs-error (djos-ntfs::ntfs-store fs "a/b/c.txt" (text-octets "x")))
      (signals djos-ntfs::ntfs-error (djos-ntfs::ntfs-make-directory fs "readme.txt/"))
      (signals djos-ntfs::ntfs-error (djos-ntfs::ntfs-delete-directory fs "many/"))
      (let ((free (ntfs-free-clusters fs)) (tree (ntfs-tree fs)))
        (signals djos-ntfs::ntfs-error
          (djos-ntfs::ntfs-store fs "huge.bin" (make-array (* 40 1024 1024) :element-type '(unsigned-byte 8))))
        (is (= free (ntfs-free-clusters fs)))
        (is (ntfs-trees-equal? tree (ntfs-tree fs)))
        (djos-ntfs::ntfs-store fs "after.txt" (text-octets "still works"))
        (is (equalp (car (djos-ntfs::ntfs-file fs "after.txt")) (text-octets "still works"))))
      (djos-ntfs::ntfs-close fs))))

;;; ---- Windows checks what DJOS wrote (opt-in: run-tests.lisp --windows, elevated)

(def-suite clc-windows :description "NTFS volumes DJOS changed, checked by Windows' chkdsk (D71; opt-in)")

(defun windows-check-ntfs (disk)
  "Runs tools/check-ntfs-image.ps1 on DISK (octets): chkdsk's exit code and the files Windows sees,
a hash table path -> (md5 . length), the whole output, and a hash table path -> write time (a string
yyyyMMddHHmmss, UTC)."
  (let ((file (merge-pathnames (format nil "djos-ntfs-check-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (write-octets-file file disk)
    (unwind-protect
         (let* ((output (with-output-to-string (out)
                          (sb-ext:run-program "powershell.exe"
                                              (list "-NoProfile" "-NonInteractive" "-ExecutionPolicy" "Bypass" "-File"
                                                    (namestring (asdf:system-relative-pathname "djos-clc" "tools/check-ntfs-image.ps1"))
                                                    "-Image" (namestring file))
                                              :search t :output out :error out :external-format :utf-8)))
                (files (make-hash-table :test #'equal))
                (times (make-hash-table :test #'equal))
                (code nil))
           (with-input-from-string (in output)
             (do ((line (read-line in nil) (read-line in nil))) ((null line))
               (let ((line (string-right-trim '(#\Return) line)))
                 (cond ((eql 0 (search "CHKDSK-EXIT " line)) (setq code (parse-integer line :start 12)))
                       ((eql 0 (search "TIME " line))
                        (let ((a (position #\Space line :start 5)))
                          (setf (gethash (subseq line (+ a 1)) times) (subseq line 5 a))))
                       ((eql 0 (search "FILE " line))
                        (let* ((a (position #\Space line :start 5)) (b (position #\Space line :start (+ a 1))))
                          (setf (gethash (subseq line (+ b 1)) files)
                                (cons (subseq line 5 a) (parse-integer line :start (+ a 1) :end b)))))))))
           (values code files output times))
      (ignore-errors (delete-file file)))))

(defun check-windows-sees (expected disk)
  "Assert that Windows chkdsk accepts DISK and that the mounted file inventory
matches EXPECTED, a path-to-octets table, by count, name, length and MD5.
Requires the elevated Windows environment used by the CLC-WINDOWS suite."
  (multiple-value-bind (code files output) (windows-check-ntfs disk)
    (is (eql code 0) "chkdsk found problems:~%~A" output)
    (is (= (hash-table-count files) (hash-table-count expected)) "Windows sees ~D files, not ~D:~%~A"
        (hash-table-count files) (hash-table-count expected) output)
    (maphash (lambda (path octets)
               (let ((seen (gethash path files)))
                 (is (and seen (= (cdr seen) (length octets))
                          (string-equal (car seen) (format nil "~{~2,'0X~}" (coerce (sb-md5:md5sum-sequence octets) 'list))))
                     "Windows reads ~A otherwise: ~S" path seen)))
             expected)))

(in-suite clc-windows)

(test ntfs-windows-accepts-host-writes
  "chkdsk finds no problem on the volume after the changes of CHANGE-NTFS-FIXTURE, and Windows reads
every file as DJOS wrote it."
  (let* ((disk (unpack-ntfs-fixture)) (expected (change-ntfs-fixture disk)))
    (check-windows-sees expected disk)
    ;; the write date NTFS-SET-DATE gave made/inner.txt (CHANGE-NTFS-FIXTURE), as Windows reads it
    (is (equal "20220708091012" (gethash "made/inner.txt" (nth-value 3 (windows-check-ntfs disk)))))))

(in-suite clc-qemu)

(defparameter *ntfs-target-forms*
  '((in-package "DJOS-CL-USER")
    (flet ((octets (path)
             (with-open-file (s path :element-type '(unsigned-byte 8))
               (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
                 (read-sequence v s) v))))
      (format t "~&MOUNTED ~S~%" (djos-system::mount-disks))
      (with-open-file (s "/ntfsdata/readme.txt")
        (format t "~&README ~S ~S~%" (read-line s) (read-line s)))
      (let ((*package* (find-package "COMMON-LISP-USER"))) (load "/ntfsdata/SRC/hello.lisp"))
      (format t "~&LOADED ~S~%" (funcall (find-symbol "NTFS-HELLO" "COMMON-LISP-USER")))
      (format t "~&ROOT ~S~%" (mapcar #'namestring (directory "/ntfsdata/*.*")))
      (format t "~&MANY ~D~%" (length (directory "/ntfsdata/many/*.bin")))
      (format t "~&DEEP ~S~%" (mapcar #'namestring (directory "/ntfsdata/src/**/*.*")))
      (let ((f (octets "/ntfsdata/fragmented.bin")))
        (format t "~&FRAGMENTED ~D ~:[BAD~;OK~]~%" (length f)
                (block blocks
                  (dotimes (k (floor (length f) 4096) t)
                    (let ((name (format nil "block ~5,'0D" k)))
                      (dotimes (j 11)
                        (unless (= (aref f (+ (* k 4096) j)) (char-code (char name j)))
                          (return-from blocks nil))))))))
      (let ((c (octets "/ntfsdata/packed/compressed.txt")))
        (format t "~&COMPRESSED ~D ~D~%" (length c) (djos-system::crc32 c 0 (length c))))
      (let ((s (octets "/ntfsdata/sparse.bin")))
        (format t "~&SPARSE ~D ~D~%" (length s) (count 0 s)))
      (format t "~&PROBE ~S ~S ~S~%" (and (probe-file "/ntfsdata/noise.bin") t) (probe-file "/ntfsdata/none.txt")
              (and (probe-file "/ntfsdata/many/") t))
      (format t "~&DATE ~D~%" (file-write-date "/ntfsdata/readme.txt"))
      ;; changes (D71)
      (with-open-file (s "/ntfsdata/new.txt" :direction :output) (write-line "written by DJOS" s))
      (with-open-file (s "/ntfsdata/new.txt") (format t "~&NEW ~S~%" (read-line s)))
      (with-open-file (s "/ntfsdata/readme.txt" :direction :output :if-exists :supersede)
        (write-string "replaced on DJOS" s))
      (ensure-directories-exist "/ntfsdata/made/deep/")
      (with-open-file (s "/ntfsdata/made/deep/code.lisp" :direction :output)
        (write-string "(defun ntfs-made () (list :made-on 'djos))" s))
      (let ((*package* (find-package "COMMON-LISP-USER"))) (load "/ntfsdata/made/deep/code.lisp"))
      (format t "~&MADE ~S~%" (funcall (find-symbol "NTFS-MADE" "COMMON-LISP-USER")))
      (rename-file "/ntfsdata/noise.bin" "/ntfsdata/made/noise.bin")
      (format t "~&MOVED ~S ~S~%" (probe-file "/ntfsdata/noise.bin") (length (octets "/ntfsdata/made/noise.bin")))
      (with-open-file (s "/ntfsdata/made/noise.bin" :direction :output :if-exists :overwrite :element-type '(unsigned-byte 8))
        (file-position s 40000)         ; one cluster changes (D221)
        (write-sequence #(1 2 3) s))
      (format t "~&DELETED ~S ~S~%" (delete-file "/ntfsdata/fragmented.bin") (probe-file "/ntfsdata/fragmented.bin"))
      (dotimes (i 60)
        (with-open-file (s (format nil "/ntfsdata/many/target~2,'0D.txt" i) :direction :output)
          (format s "target file ~D" i)))
      (format t "~&MANY-AFTER ~D~%" (length (directory "/ntfsdata/many/*.*")))
      ;; a shared mapping (D72) reaching past the end: written back, the file longer
      (djos-system::with-mapped-file (m "/ntfsdata/new.txt" :direction :io :length 20)
        (djos-system::replace-mapped-file m (map '(vector (unsigned-byte 8)) #'char-code "djos") :start 11)
        (setf (djos-system::mapped-file-ref8 m 19) 33))
      (format t "~&MAPPED-NTFS~{ ~D~}~%" (coerce (octets "/ntfsdata/new.txt") 'list))
      (djos-system::unmount)))
  "Guest program shared by the QEMU and Windows NTFS checks.  Mount the
fixture, report file contents, change its directory tree and extend a file
through a writable mapping before unmounting for host inspection.")

(defun ntfs-target-session ()
  "Boots *NTFS-TARGET-FORMS* with the fixture disk attached: the serial output and the disk after."
  (let ((file (merge-pathnames (format nil "djos-ntfs-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (write-octets-file file (unpack-ntfs-fixture))
    (unwind-protect
         (let ((output (boot-split *ntfs-target-forms*
                                   :timeout 300
                                   :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                                                         "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))))
           (values output (read-octets-file file)))
      (ignore-errors (delete-file file)))))

(defun ntfs-target-expected ()
  "The tree of files *NTFS-TARGET-FORMS* leaves on the volume."
  (let* ((tree (ntfs-tree (fixture-volume (unpack-ntfs-fixture)))))
    (setf (gethash "new.txt" tree) (text-octets (format nil "written by djos~%~C~C~C!" (code-char 0) (code-char 0) (code-char 0)))
          (gethash "readme.txt" tree) (text-octets "replaced on DJOS")
          (gethash "made/deep/code.lisp" tree) (text-octets "(defun ntfs-made () (list :made-on 'djos))")
          (gethash "made/noise.bin" tree) (replace (copy-seq (gethash "noise.bin" tree)) #(1 2 3) :start1 40000))
    (remhash "noise.bin" tree)
    (remhash "fragmented.bin" tree)
    (dotimes (i 60) (setf (gethash (format nil "many/target~2,'0D.txt" i) tree) (text-octets (format nil "target file ~D" i))))
    tree))

(test ntfs-volume
  "The target mounts the NTFS volume Windows made (mount-disks: a GPT partition, by its boot sector)
at /ntfsdata/ and reads it through CL's file functions: read-line, load, directory, a fragmented
file with an attribute list, a compressed one, a sparse one, probe-file and file-write-date.  Then
it changes it (D71): a new file, a replaced one, a directory made by ensure-directories-exist with
a file it loads, a file renamed into it, the fragmented file deleted, 60 files added to many/; at
unmount the volume is marked clean, and the host reads back exactly the expected tree."
  (multiple-value-bind (output disk) (ntfs-target-session)
    (let* ((fs (fixture-volume (unpack-ntfs-fixture)))
           (compressed (car (djos-ntfs::ntfs-file fs "packed/compressed.txt"))))
      (flet ((has (s)
               "Require S in the NTFS session log and report recent output on failure."
               (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
        (has "(NTFS 3.1 \"ntfsdata\", 31 MiB) at /ntfsdata/")
        (is (not (search "read-only" output)))
        (has "MOUNTED (\"/ntfsdata/\")")
        (has "README \"hello from Windows\" \"second line\"")
        (has "LOADED (:HELLO 69)")
        (has (format nil "ROOT (\"/ntfsdata/empty.dat\" \"/ntfsdata/fragmented.bin\" \"/ntfsdata/noise.bin\" \"/ntfsdata/readme.txt\" \"/ntfsdata/sparse.bin\" \"/ntfsdata/~Cn~Ccode ~C.txt\")"
                     (code-char #xDC) (code-char #xEF) (code-char #x3BB)))
        (has "MANY 400")
        (has "DEEP (\"/ntfsdata/src/Deeper Still/Long File Name.text\" \"/ntfsdata/src/hello.lisp\")")
        (has (format nil "FRAGMENTED ~D OK" (* 1500 4096)))
        (has (format nil "COMPRESSED ~D ~D" (length compressed) (djos-clc::octets-crc32 compressed)))
        (has (format nil "SPARSE ~D ~D" (* 1024 1024) (- (* 1024 1024) 24)))
        (has "PROBE T NIL T")
        (has (format nil "DATE ~D" (encode-universal-time 0 0 12 10 12 2026 0)))
        (has "NEW \"written by DJOS\"")
        (has "MADE (:MADE-ON DJOS)")
        (has "MOVED NIL 70000")
        (has "DELETED T NIL")
        (has "MANY-AFTER 460")
        (has (format nil "MAPPED-NTFS~{ ~D~}" (coerce (text-octets (format nil "written by djos~%~C~C~C!" (code-char 0) (code-char 0) (code-char 0))) 'list)))
        (has "DJOS: unmounted /ntfsdata/")
        (has "DJOS: compiled code returned")))
    (let ((after (fixture-volume disk)))
      (is (ntfs-trees-equal? (ntfs-target-expected) (ntfs-tree after)))
      (is (not (djos-ntfs::ntfs-volume-dirty? after)) "unmounting cleared the dirty flag")
      (is (equalp (ntfs-log-octets disk) (ntfs-log-octets (unpack-ntfs-fixture))) "the $LogFile is untouched"))))

(in-suite clc-windows)

(test ntfs-windows-accepts-target-writes
  "chkdsk finds no problem on the volume the target changed (CLC-QEMU NTFS-VOLUME's program), and
Windows reads every file as DJOS wrote it."
  (multiple-value-bind (output disk) (ntfs-target-session)
    (is (search "DJOS: unmounted /ntfsdata/" output) "the session did not finish:~%~A"
        (subseq output (max 0 (- (length output) 3000))))
    (check-windows-sees (ntfs-target-expected) disk)))
