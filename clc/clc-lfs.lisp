;;; -*- mode: lisp; -*-
;;; LFS on the host (docs/LFS.md; DECISIONS.md D55).  The core, clc-runtime/lfs.lisp, is portable
;;; Common Lisp: its forms are evaluated here in DJOS-LFS, so the host formats LFS images, reads back
;;; what the target wrote, and replays every prefix of a change's writes to check that a crash
;;; anywhere leaves the old tree or the new one.

(defpackage "DJOS-LFS" (:use "COMMON-LISP")
  (:documentation "Host copy of the portable LFS and byte-access routines.  The
tests use these definitions to build disk images, inspect guest changes and
check recovery without booting the target.")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-CLC-TEST")

(load-runtime-files "DJOS-LFS" '("bytes" "lfs"))

;;; ---- a disk in memory, which can record its writes

(defstruct (memory-disk (:conc-name memory-disk/) (:predicate memory-disk?)
                        (:constructor make-memory-disk (blocks &aux (bytes (make-array (* blocks 4096) :element-type '(unsigned-byte 8) :initial-element 0)))))
  "Zero-filled disk of BLOCKS 4 KiB blocks backed by the octet vector BYTES.
A list in LOG records writes and flushes newest first for crash replay;
set LOG to :OFF to disable recording without changing the contents."
  (blocks nil :read-only t) (bytes nil :read-only t)
  (log nil))                            ; when a list: (block . octets) and :FLUSH, newest first

(defun memory-disk-functions (disk)
  "Return the four arguments for the LFS device interface: a reader taking
block and count, a writer taking block and octets, a zero-argument flush
function and the capacity in blocks.  Reads and logged writes copy the data."
  (values (lambda (block count)
            (subseq (memory-disk/bytes disk) (* block 4096) (* (+ block count) 4096)))
          (lambda (block octets)
            (when (listp (memory-disk/log disk)) (setf (memory-disk/log disk)
                                                       (cons (cons block (copy-seq octets)) (memory-disk/log disk))))
            (replace (memory-disk/bytes disk) octets :start1 (* block 4096)))
          (lambda ()
            (when (listp (memory-disk/log disk)) (setf (memory-disk/log disk)
                                                       (cons :flush (memory-disk/log disk)))))
          (memory-disk/blocks disk)))

(defun memory-disk-copy (disk)
  "Snapshot DISK into an independent memory disk with logging disabled.
The copy includes every block but none of the source's write history."
  (let ((copy (make-memory-disk (memory-disk/blocks disk))))
    (replace (memory-disk/bytes copy) (memory-disk/bytes disk))
    (setf (memory-disk/log copy) :off)
    copy))

(defun lfs-format-memory (disk &key (label "lfs"))
  "Initialize DISK in place as a fresh LFS volume named LABEL and return
the open filesystem.  Formatting uses the same logged callbacks as later writes."
  (multiple-value-bind (read write flush blocks) (memory-disk-functions disk)
    (djos-lfs::lfs-format read write flush blocks :label label)))

(defun lfs-open-memory (disk &key read-only)
  "Open the existing LFS volume on DISK through its block callbacks.
Pass READ-ONLY through to the filesystem rather than formatting a new volume."
  (multiple-value-bind (read write flush blocks) (memory-disk-functions disk)
    (djos-lfs::lfs-open read write flush blocks :read-only read-only)))

(defun lfs-tree (fs)
  "Everything on the volume FS, comparable with EQUAL: the directories and (path . contents) of
each file, sorted."
  (let ((directories '()) (files '()))
    (labels ((walk (rest)
               "Collect directory REST, its immediate files and every nested directory."
               (push rest directories)
               (dolist (f (djos-lfs::lfs-files fs rest nil))
                 (push (cons f (coerce (car (djos-lfs::lfs-file fs f)) 'list)) files))
               (dolist (e (djos-lfs::lfs-node/entries (djos-lfs::lfs-load-node fs (djos-lfs::lfs-volume-root-ref fs rest))))
                 (when (= (djos-lfs::lfs-entry/kind e) 2)
                   (walk (concatenate 'string rest (djos-lfs::lfs-entry/name e) "/"))))))
      (walk ""))
    (list (sort directories #'string<) (sort files #'string< :key #'car))))

(defun djos-lfs::lfs-volume-root-ref (fs rest)
  "The reference of the directory REST of FS (host helper)."
  (let ((nodes (djos-lfs::lfs-walk fs (djos-lfs::lfs-load-node fs (djos-lfs::lfs-volume/root fs)) (djos-lfs::lfs-split rest))))
    (djos-lfs::lfs-node/ref (car (last nodes)))))

(defun lfs-image-bytes (blocks files &key (label "lfs") directories)
  "An LFS volume of BLOCKS blocks as octets, holding DIRECTORIES (\"a/\", \"a/b/\") and FILES
((path . octets-or-string) ...)."
  (let* ((disk (make-memory-disk blocks)) (fs (lfs-format-memory disk :label label)))
    (dolist (d directories) (djos-lfs::lfs-make-directory fs d))
    (dolist (file files)
      (let ((path (car file)) (contents (cdr file)))
        (djos-lfs::lfs-store fs path (if (stringp contents) (text-octets contents) contents))))
    (memory-disk/bytes disk)))

(in-suite clc)

(test lfs-round-trip
  "The host's LFS: format, directories, files of every size class, replace, rename, delete; the
volume reopened from its bytes holds the same tree and passes LFS-VERIFY."
  (let* ((disk (make-memory-disk 1024)) (fs (lfs-format-memory disk :label "test")))
    (is (equal (lfs-tree fs) '(("") ())))
    (djos-lfs::lfs-make-directory fs "src/")
    (djos-lfs::lfs-make-directory fs "src/deep/")
    (is (null (djos-lfs::lfs-make-directory fs "src/")))
    (djos-lfs::lfs-store fs "empty" (text-octets ""))
    (djos-lfs::lfs-store fs "src/hello.lisp" (text-octets "(print 'hello)"))
    (let ((big (make-array 70000 :element-type '(unsigned-byte 8))))
      (dotimes (i (length big)) (setf (aref big i) (mod (* i 13) 256)))
      (djos-lfs::lfs-store fs "src/deep/big.bin" big)
      (is (equalp (car (djos-lfs::lfs-file fs "src/deep/big.bin")) big)))
    (djos-lfs::lfs-store fs "Ünïcode name.txt" (text-octets "x"))
    (djos-lfs::lfs-store fs "src/hello.lisp" (text-octets "(print 'again)"))
    (is (equalp (car (djos-lfs::lfs-file fs "src/hello.lisp")) (text-octets "(print 'again)")))
    (djos-lfs::lfs-rename fs "src/hello.lisp" "hello.lisp")
    (djos-lfs::lfs-rename fs "src/deep" "deeper")
    (is (null (djos-lfs::lfs-file fs "src/hello.lisp")))
    (is (equal (djos-lfs::lfs-files fs "" t) '("deeper/big.bin" "empty" "hello.lisp" "Ünïcode name.txt")))
    (signals djos-lfs::lfs-error (djos-lfs::lfs-delete fs "deeper" t))
    (signals djos-lfs::lfs-error (djos-lfs::lfs-rename fs "deeper" "deeper/inside"))
    (signals djos-lfs::lfs-error (djos-lfs::lfs-store fs "missing/file" (text-octets "x")))
    (djos-lfs::lfs-delete fs "deeper/big.bin")
    (djos-lfs::lfs-delete fs "deeper" t)
    (is (djos-lfs::lfs-directory? fs "src/"))
    (is (not (djos-lfs::lfs-directory? fs "deeper/")))
    (let ((tree (lfs-tree fs)) (live (djos-lfs::lfs-volume/live fs)))
      (multiple-value-bind (files directories verified-live) (djos-lfs::lfs-verify fs)
        (is (= files 3)) (is (= directories 2)) (is (= verified-live live)))
      (let ((again (lfs-open-memory disk)))
        (is (null (djos-lfs::lfs-volume/read-only again)))
        (is (equal (djos-lfs::lfs-volume/label again) "test"))
        (is (= (djos-lfs::lfs-volume/live again) live))
        (is (equal (lfs-tree again) tree))))))

(test lfs-space-is-reused
  "Writing far more than the volume holds, file by file over the same names, works: replaced blocks
come back; a file too large for the free space is refused and leaves the volume as it was."
  (let* ((disk (make-memory-disk 64)) (fs (lfs-format-memory disk)) (data (make-array 20000 :element-type '(unsigned-byte 8))))
    (dotimes (round 100)
      (fill data (mod round 256))
      (djos-lfs::lfs-store fs (format nil "f~D" (mod round 3)) data))
    (is (equalp (car (djos-lfs::lfs-file fs "f0")) (fill data (mod 99 256))))
    (let ((tree (lfs-tree fs)) (live (djos-lfs::lfs-volume/live fs)))
      (signals djos-lfs::lfs-error (djos-lfs::lfs-store fs "huge" (make-array (* 60 4096) :element-type '(unsigned-byte 8))))
      (is (= (djos-lfs::lfs-volume/live fs) live))
      (is (equal (lfs-tree fs) tree))
      (djos-lfs::lfs-store fs "small" (text-octets "still writable"))
      (is (equal (lfs-tree (lfs-open-memory disk)) (lfs-tree fs))))))

(test lfs-detects-damage
  "A flipped byte in a file's extent is an error when the file is read, never data; in a directory
it mounts the volume read-only; with both superblocks gone the volume does not open."
  (let* ((disk (make-memory-disk 128)) (fs (lfs-format-memory disk)))
    (djos-lfs::lfs-make-directory fs "d/")
    (djos-lfs::lfs-store fs "d/file" (text-octets "precious"))
    (let* ((parent (djos-lfs::lfs-load-node fs (djos-lfs::lfs-volume-root-ref fs "d/")))
           (block (first (first (cdr (djos-lfs::lfs-entry/ref (first (djos-lfs::lfs-node/entries parent))))))))
      (setf (aref (memory-disk/bytes disk) (+ (* block 4096) 3)) 0)
      (signals djos-lfs::lfs-error (djos-lfs::lfs-file (lfs-open-memory disk) "d/file"))
      (let ((dblock (first (first (cdr (djos-lfs::lfs-volume-root-ref fs "d/"))))))
        (setf (aref (memory-disk/bytes disk) (+ (* dblock 4096) 9)) 255)
        (let ((damaged (lfs-open-memory disk)))
          (is (search "damaged" (djos-lfs::lfs-volume/read-only damaged)))
          (signals djos-lfs::lfs-error (djos-lfs::lfs-store damaged "x" (text-octets "y"))))))
    (fill (memory-disk/bytes disk) 0 :end 8192)
    (signals djos-lfs::lfs-error (lfs-open-memory disk))))

(defun crash-images (before log)
  "The disks a crash could leave, given the disk BEFORE a change and the change's LOG (oldest first):
after each prefix of the writes, and with the last write of the prefix torn in half."
  (let ((images '()) (disk (memory-disk-copy before)))
    (push (memory-disk-copy disk) images)
    (dolist (entry log (nreverse images))
      (unless (eq entry :flush)
        (destructuring-bind (block . octets) entry
          (let ((torn (memory-disk-copy disk)))
            (replace (memory-disk/bytes torn) octets :start1 (* block 4096) :end2 (floor (length octets) 2))
            (push torn images))
          (replace (memory-disk/bytes disk) octets :start1 (* block 4096))
          (push (memory-disk-copy disk) images))))))

(test lfs-crash-consistency
  "For each kind of change, every crash point (each prefix of its writes, and the last write torn)
leaves a volume that opens writable, verifies, and holds the tree from before the change or the
tree after it; nothing written before the final flush shows without the superblock."
  (let* ((disk (make-memory-disk 256)) (fs (lfs-format-memory disk)) (bad 0) (points 0))
    (djos-lfs::lfs-make-directory fs "a/")
    (djos-lfs::lfs-store fs "a/one" (text-octets "one"))
    (dolist (change (list (lambda (fs) (djos-lfs::lfs-store fs "a/two" (make-array 9000 :element-type '(unsigned-byte 8) :initial-element 7)))
                          (lambda (fs) (djos-lfs::lfs-store fs "a/one" (text-octets "ONE, replaced")))
                          (lambda (fs)     ; the middle block of three (D221)
                            (let ((v (make-array 9000 :element-type '(unsigned-byte 8) :initial-element 7)))
                              (setf (aref v 5000) 8)
                              (djos-lfs::lfs-store fs "a/two" v 5000 3999)))
                          (lambda (fs) (djos-lfs::lfs-make-directory fs "a/b/"))
                          (lambda (fs) (djos-lfs::lfs-rename fs "a/one" "a/b/one"))
                          (lambda (fs) (djos-lfs::lfs-delete fs "a/two"))
                          (lambda (fs) (djos-lfs::lfs-rename fs "a/b" "b"))))
      (let ((before (memory-disk-copy disk)) (old (lfs-tree fs)))
        (setf (memory-disk/log disk) '())
        (funcall change fs)
        (let ((log (reverse (memory-disk/log disk))) (new (lfs-tree fs)))
          (setf (memory-disk/log disk) :off)
          (is (eq (car (last log)) :flush))
          (dolist (image (crash-images before log))
            (incf points)
            (let* ((v (lfs-open-memory image)) (tree (lfs-tree v)))
              (unless (and (null (djos-lfs::lfs-volume/read-only v))
                           (or (equal tree old) (equal tree new))
                           (ignore-errors (djos-lfs::lfs-verify v)))
                (incf bad)))))))
    (is (> points 40))
    (is (= bad 0) "~D of ~D crash points left a bad volume" bad points)))

(defun random-edit (old state)
  "A random change of the octets OLD: the new octets, some bytes overwritten, inserted, deleted, added at the end or cut
off, at times by whole blocks; then how many bytes at the start and at the end are the same, not overlapping."
  (flet ((octets (n)
           "N random octets."
           (let ((v (make-array n :element-type '(unsigned-byte 8)))) (dotimes (i n v) (setf (aref v i) (random 256 state))))))
    (let* ((size (length old)) (at (random (+ size 1) state))
           (n (if (zerop (random 3 state)) (* 4096 (+ 1 (random 3 state))) (random 6000 state)))
           (end (min size (+ at n)))
           (new (ecase (random 5 state)
                  (0 (concatenate '(vector (unsigned-byte 8)) (subseq old 0 at) (octets (- end at)) (subseq old end)))
                  (1 (concatenate '(vector (unsigned-byte 8)) (subseq old 0 at) (octets n) (subseq old at)))
                  (2 (concatenate '(vector (unsigned-byte 8)) (subseq old 0 at) (subseq old end)))
                  (3 (concatenate '(vector (unsigned-byte 8)) old (octets n)))
                  (4 (subseq old 0 at))))
           (prefix (or (mismatch old new) (length new)))
           (rest (- (min size (length new)) prefix))
           (different (mismatch old new :from-end t)))
      (values new prefix (if different (min rest (- size different)) rest)))))

(test lfs-changed-files
  "Five hundred random edits store only the blocks they change (D221), and every file is right, with every CRC and the
free map; edits that would leave a file in too many pieces write it whole."
  (let* ((disk (make-memory-disk 512)) (fs (lfs-format-memory disk)) (state (sb-ext:seed-random-state 221))
         (contents (make-array 100000 :element-type '(unsigned-byte 8) :initial-element 9)) (bad 0) (most 0))
    (djos-lfs::lfs-store fs "f" contents)
    (dotimes (k 500)
      (multiple-value-bind (new prefix suffix) (random-edit contents state)
        (when (< 20000 (length new) 300000)
          (djos-lfs::lfs-store fs "f" new prefix suffix)
          (setq contents new
                most (max most (length (cdr (djos-lfs::lfs-entry/ref (djos-lfs::lfs-file-entry fs "f"))))))
          (unless (and (equalp new (car (djos-lfs::lfs-file fs "f")))
                       (ignore-errors (djos-lfs::lfs-verify fs))
                       (null (djos-lfs::lfs-volume/read-only (lfs-open-memory disk))))
            (incf bad)))))
    (is (zerop bad))
    (is (< 4 most 68) "~D extents" most)
    (is (equalp contents (car (djos-lfs::lfs-file (lfs-open-memory disk) "f"))))
    ;; a byte in the middle: one block of data, one directory, one superblock
    (djos-lfs::lfs-store fs "f" contents)
    (setf (memory-disk/log disk) '())
    (setf (aref contents 9000) (logxor 255 (aref contents 9000)))
    (djos-lfs::lfs-store fs "f" contents 9000 (- (length contents) 9001))
    (is (= 3 (count :flush (memory-disk/log disk) :test-not #'eq)))
    (is (= (* 3 4096) (fold-left (lambda (sum entry) (if (consp entry) (+ sum (length (cdr entry))) sum)) 0
                                 (memory-disk/log disk))))
    (setf (memory-disk/log disk) :off)
    (is (equalp contents (car (djos-lfs::lfs-file (lfs-open-memory disk) "f"))))))

(in-suite clc-qemu)

(defun write-octets-file (path octets)
  "Write OCTETS verbatim to a binary file at PATH, replacing any previous
contents.  Return PATH after closing the file so QEMU can open the image."
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence octets out))
  path)

(defun memory-disk-from (octets)
  "Copy the complete 4 KiB blocks of OCTETS into a memory disk for inspection.
Ignore any trailing partial block and disable write logging on the new disk."
  (let ((disk (make-memory-disk (floor (length octets) 4096))))
    (replace (memory-disk/bytes disk) octets)
    (setf (memory-disk/log disk) :off)
    disk))

(test lfs-volume
  "The target mounts an LFS volume the host made (mount-disks: whole disk, by its magic) and works
on it through CL's file functions: read, load, ensure-directories-exist, write, replace, rename,
delete, directory; LFS-CHECK verifies it.  It formats a blank second disk with FORMAT-LFS and writes
there.  The host then opens both images with the same core: the trees are what the target made, and
every CRC holds."
  (let* ((directory (uiop:temporary-directory))
         (a (merge-pathnames (format nil "djos-lfs-a-~D.img" (random 1000000 (make-random-state t))) directory))
         (b (merge-pathnames (format nil "djos-lfs-b-~D.img" (random 1000000 (make-random-state t))) directory)))
    (write-octets-file a (lfs-image-bytes 4096 `(("readme.txt" . ,(format nil "hello from the host~%second line~%"))
                                                 ("src/hello.lisp" . "(defun lfs-hello () (list :hello 55))"))
                                          :label "lfsdata" :directories '("src/")))
    (write-octets-file b (make-array (* 2048 4096) :element-type '(unsigned-byte 8) :initial-element 0))
    (unwind-protect
         (let ((output (boot-split
                        '((in-package "DJOS-CL-USER")
                          (let ((ds (djos-system::block-devices)))
                            (format t "~&DEVICES ~D~%" (length ds))
                            (format t "~&MOUNTED ~S~%" (djos-system::mount-disks))
                            (with-open-file (s "/lfsdata/readme.txt")
                              (format t "~&README ~S ~S~%" (read-line s) (read-line s)))
                            (let ((*package* (find-package "COMMON-LISP-USER"))) (load "/lfsdata/src/hello.lisp"))
                            (format t "~&LOADED ~S~%" (funcall (find-symbol "LFS-HELLO" "COMMON-LISP-USER")))
                            (ensure-directories-exist "/lfsdata/out/deeper/")
                            (with-open-file (s "/lfsdata/out/Result File.txt" :direction :output)
                              (format s "written on DJOS~%~A~%" (make-string 3000 :initial-element #\x)))
                            (with-open-file (s "/lfsdata/out/deeper/data.bin" :direction :output :element-type '(unsigned-byte 8))
                              (dotimes (i 70000) (write-byte (mod i 251) s)))
                            (let ((writes (djos-system::block-device/writes (first ds))))   ; one byte changed (D221)
                              (with-open-file (s "/lfsdata/out/deeper/data.bin" :direction :output :if-exists :overwrite
                                                                                :element-type '(unsigned-byte 8))
                                (file-position s 40000)
                                (write-byte 252 s))
                              (format t "~&CHANGED ~S~%" (< 0 (- (djos-system::block-device/writes (first ds)) writes) 100)))
                            (with-open-file (s "/lfsdata/notes.txt" :direction :output) (write-line "first" s))
                            (with-open-file (s "/lfsdata/notes.txt" :direction :output :if-exists :supersede) (write-line "replaced" s))
                            (rename-file "/lfsdata/readme.txt" "/lfsdata/out/readme-moved.txt")
                            (delete-file "/lfsdata/src/hello.lisp")
                            (format t "~&PROBE ~S ~S~%" (and (probe-file "/lfsdata/readme.txt") t) (and (probe-file "/lfsdata/out/readme-moved.txt") t))
                            (format t "~&DATE ~:[NONE~;SOME~]~%" (file-write-date "/lfsdata/notes.txt"))
                            (format t "~&AFTER ~S~%" (mapcar #'namestring (directory "/lfsdata/**/*.*")))
                            (let ((check (djos-system::lfs-check "/lfsdata/")))
                              (format t "~&CHECK ~S ~S~%" (getf check :files) (getf check :directories)))
                            (format t "~&FORMATTED ~D~%" (djos-system::format-lfs (second ds) :label "fresh"))
                            (format t "~&MOUNT-B ~S~%" (djos-system::mount (second ds)))
                            (with-open-file (s "/fresh/a.txt" :direction :output) (write-line "on a fresh volume" s))
                            (format t "~&FRESH ~S~%" (mapcar #'namestring (directory "/fresh/*.*")))
                            (djos-system::disks)
                            (djos-system::unmount)
                            ;; the second volume at /data/, then a data partition found on the first disk
                            (let ((partitions #'djos-system::disk-partitions) (data (first ds)))
                              (djos-system::mount (second ds) :at "/data/")
                              (setf (symbol-function 'djos-system::disk-partitions)
                                    (lambda (d)
                                      (if (eq d data)
                                          (list (djos-system::make-partition d 0 0 (djos-system::block-device/sectors d)
                                                                             "DJOS-DATA" :whole-disk nil))
                                          (funcall partitions d))))
                              (unwind-protect (djos-system::mount-disks)
                                (setf (symbol-function 'djos-system::disk-partitions) partitions)))
                            (format t "~&AT-DATA ~D~%" (count "/data/" djos-system::*mounts* :key #'car :test #'string=))
                            (djos-system::unmount)))
                        :timeout 300
                        :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring a))
                                              "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"
                                              "-drive" (format nil "file=~A,if=none,format=raw,id=blk1" (namestring b))
                                              "-device" "virtio-blk-pci,drive=blk1,disable-legacy=on"))))
           (has output "DEVICES 3")                           ; and the ESP, AHCI port 0
           (has output "DJOS: mounted virtio-blk at ")
           (has output "(LFS \"lfsdata\", 16 MiB, commit 4) at /lfsdata/")
           (has output "README \"hello from the host\" \"second line\"")
           (has output "LOADED (:HELLO 55)")
           (has output "CHANGED T")
           (has output "PROBE NIL T")
           (has output "DATE SOME")
           (has output "AFTER (\"/lfsdata/notes.txt\" \"/lfsdata/out/Result File.txt\" \"/lfsdata/out/deeper/data.bin\" \"/lfsdata/out/readme-moved.txt\")")
           (has output "CHECK 4 4")
           (has output "FORMATTED 2048")
           (has output "MOUNT-B \"/fresh/\"")
           (has output "FRESH (\"/fresh/a.txt\")")
           (has output ", mounted at /lfsdata/")               ; what DISKS prints
           (has output ", mounted at /fresh/")
           (has output "AT-DATA 1")
           (has output "DJOS: unmounted /lfsdata/")
           (has output "DJOS: compiled code returned")
           (let* ((fs (lfs-open-memory (memory-disk-from (read-octets-file a))))
                  (files (djos-lfs::lfs-files fs "" t)))
             (is (null (djos-lfs::lfs-volume/read-only fs)))
             (is (equal files '("notes.txt" "out/Result File.txt" "out/deeper/data.bin" "out/readme-moved.txt")))
             (is (equal (map 'string #'code-char (car (djos-lfs::lfs-file fs "notes.txt"))) (format nil "replaced~%")))
             (let ((data (car (djos-lfs::lfs-file fs "out/deeper/data.bin"))))
               (is (and (= (length data) 70000) (dotimes (i 70000 t) (unless (= (aref data i) (if (= i 40000) 252 (mod i 251))) (return nil))))))
             (is (equal (multiple-value-list (djos-lfs::lfs-verify fs)) (list 4 4 (djos-lfs::lfs-volume/live fs)))))
           (let ((fs (lfs-open-memory (memory-disk-from (read-octets-file b)))))
             (is (equal (djos-lfs::lfs-volume/label fs) "fresh"))
             (is (equal (map 'string #'code-char (car (djos-lfs::lfs-file fs "a.txt"))) (format nil "on a fresh volume~%")))))
      (ignore-errors (delete-file a))
      (ignore-errors (delete-file b)))))
