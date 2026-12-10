;;; -*- mode: lisp; -*-
;;; NTFS on the host (DECISIONS.md D69).  The reader, clc-runtime/ntfs.lisp, is portable Common
;;; Lisp: its forms are evaluated here in DJOS-NTFS and read the test volume Windows made
;;; (tools/make-ntfs-fixture.ps1), which is kept packed in clc-tests/ntfs-fixture.bin.  CLC-QEMU
;;; ntfs-volume mounts the same disk on the target.

(defpackage "DJOS-NTFS" (:use "COMMON-LISP"))

(in-package "DJOS-CLC-TEST")

(defun load-ntfs-core ()
  "Evaluates clc-runtime/ntfs.lisp's forms in DJOS-NTFS (its IN-PACKAGE skipped)."
  (let ((*package* (find-package "DJOS-NTFS")))
    (with-open-file (in (asdf:system-relative-pathname "djos-clc" "clc-runtime/ntfs.lisp"))
      (loop for form = (read in nil in)
            until (eq form in)
            unless (and (consp form) (string= (symbol-name (car form)) "IN-PACKAGE"))
              do (eval form)))))

(load-ntfs-core)

;;; ---- the fixture: the disk as "DJOSNTF1", its length (u64), then pieces of (zeros u32, literal
;;; length u32, the literal bytes), the runs of 16 or more zeros left out.  Packing changes one thing
;;; Windows wrote: the $LogFile past its two restart pages is zeroed (the reader never reads it, and
;;; its records were most of the fixture's size).

(defparameter *ntfs-fixture* (asdf:system-relative-pathname "djos-clc" "clc-tests/ntfs-fixture.bin"))

(defun pack-ntfs-fixture (image &optional (out *ntfs-fixture*))
  "Packs the raw disk IMAGE (tools/make-ntfs-fixture.ps1's output) into OUT; OUT's size in bytes."
  (let* ((disk (read-octets-file image)) (n (length disk)) (pieces '()) (i 0))
    (let* ((first (djos-ntfs::%ntfs-u64 disk (+ 1024 32)))
           (fs (fixture-volume disk))
           (log (djos-ntfs::%ntfs-find (djos-ntfs::%ntfs-attributes fs 2) #x80)))
      (loop for (vcn count lcn) across (djos-ntfs::%ntfs-attr-runs log)
            when lcn
              do (loop for k from (max vcn 2) below (+ vcn count)
                       for o = (+ (* 512 first) (* 4096 (+ lcn (- k vcn))))
                       do (fill disk 0 :start o :end (+ o 4096)))))
    (flet ((zero-run (j) (let ((k j)) (loop while (and (< k n) (zerop (aref disk k))) do (incf k)) (- k j))))
      (loop while (< i n)
            do (let* ((zeros (zero-run i)) (start (+ i zeros)) (j start))
                 ;; the literal ends where 64 zeros (or the disk) begin
                 (loop while (and (< j n) (or (plusp (aref disk j)) (< (zero-run j) 16))) do (incf j))
                 (push (list zeros start j) pieces)
                 (setq i j))))
    (with-open-file (s out :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (flet ((u (x bytes) (dotimes (k bytes) (write-byte (ldb (byte 8 (* 8 k)) x) s))))
        (write-sequence (map 'vector #'char-code "DJOSNTF1") s)
        (u n 8)
        (loop for (zeros start end) in (nreverse pieces)
              do (u zeros 4) (u (- end start) 4) (write-sequence disk s :start start :end end)))
      (file-length s))))

(defun unpack-ntfs-fixture (&optional (packed *ntfs-fixture*))
  "The disk packed in PACKED, an octet vector."
  (let* ((p (read-octets-file packed)) (i 16))
    (flet ((u (at bytes) (loop for k below bytes sum (ash (aref p (+ at k)) (* 8 k)))))
      (assert (equal (map 'string #'code-char (subseq p 0 8)) "DJOSNTF1"))
      (let ((disk (make-array (u 8 8) :element-type '(unsigned-byte 8) :initial-element 0)) (o 0))
        (loop while (< i (length p))
              do (let ((zeros (u i 4)) (literal (u (+ i 4) 4)))
                   (incf o zeros)
                   (replace disk p :start1 o :start2 (+ i 8) :end2 (+ i 8 literal))
                   (incf o literal)
                   (setq i (+ i 8 literal))))
        (assert (= o (length disk)))
        disk))))

(defun fixture-volume (disk)
  "Opens the NTFS volume of the first GPT partition of DISK (octets)."
  (let* ((entry 1024) (first (djos-ntfs::%ntfs-u64 disk (+ entry 32))) (last (djos-ntfs::%ntfs-u64 disk (+ entry 40))))
    (djos-ntfs::ntfs-open (lambda (sector count)
                            (subseq disk (* 512 (+ first sector)) (* 512 (+ first sector count))))
                          (+ (- last first) 1))))

(defun ntfs-block-p (octets k &optional (o (* k 4096)))
  "True if the 4 KiB at O of OCTETS (by default its K-th block) are the fixture's block K: its name,
then zeros."
  (let ((name (map '(vector (unsigned-byte 8)) #'char-code (format nil "block ~5,'0D~%" k))))
    (and (equalp (subseq octets o (+ o (length name))) name)
         (loop for j from (+ o (length name)) below (+ o 4096) always (zerop (aref octets j))))))

(defun compressed-fixture-text ()
  (with-output-to-string (s) (dotimes (i 6000) (format s "line ~D of the compressed file~%" i))))

(defun ntfs-string (octets) (map 'string #'code-char octets))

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
    (is (not (djos-ntfs::ntfs-volume-dirty-p fs)))
    (is (equal (mapcar #'first (djos-ntfs::ntfs-directory fs ""))
               (list "empty.dat" "fragmented.bin" "many" "noise.bin" "packed" "readme.txt" "sparse.bin" "src"
                     "System Volume Information" (format nil "~Cn~Ccode ~C.txt" (code-char #xDC) (code-char #xEF) (code-char #x3BB)))))
    (is (equal (djos-ntfs::ntfs-files fs "many/" nil) (loop for i below 400 collect (format nil "many/file~4,'0D.bin" i))))
    (is (equal (djos-ntfs::ntfs-files fs "src/" t) '("src/Deeper Still/Long File Name.text" "src/hello.lisp")))
    (is (equal (ntfs-string (car (djos-ntfs::ntfs-file fs "readme.txt"))) (format nil "hello from Windows~%second line~%")))
    (is (= (djos-ntfs::ntfs-file-date fs "README.TXT") (encode-universal-time 0 0 12 10 12 2026 0)))
    (is (= (cdr (djos-ntfs::ntfs-file fs "readme.txt")) (djos-ntfs::ntfs-file-date fs "readme.txt")))
    (is (equal (ntfs-string (car (djos-ntfs::ntfs-file fs "SRC/deeper still/LONGFI~1.TEX"))) "deep"))
    (is (equal (ntfs-string (car (djos-ntfs::ntfs-file fs (format nil "~Cn~Ccode ~C.TXT" (code-char #xFC) (code-char #xCF) (code-char #x39B)))))
               "unicode")
        "$UpCase folds beyond ASCII")
    (is (equalp (car (djos-ntfs::ntfs-file fs "empty.dat")) #()))
    (is (ntfs-block-p (car (djos-ntfs::ntfs-file fs "many/file0399.bin")) 399 0))
    (let* ((n (djos-ntfs::%ntfs-resolve fs "fragmented.bin"))
           (data (djos-ntfs::%ntfs-find (djos-ntfs::%ntfs-attributes fs n) #x80))
           (octets (car (djos-ntfs::ntfs-file fs "fragmented.bin"))))
      (is (find #x20 (djos-ntfs::%ntfs-record-attributes (djos-ntfs::%ntfs-record fs n)) :key #'djos-ntfs::%ntfs-attr-type)
          "fragmented.bin has an attribute list")
      (is (> (length (djos-ntfs::%ntfs-attr-runs data)) 200))
      (is (= (length octets) (* 1500 4096)))
      (is (loop for k below 1500 always (ntfs-block-p octets k))))
    (let* ((n (djos-ntfs::%ntfs-resolve fs "packed/compressed.txt"))
           (data (djos-ntfs::%ntfs-find (djos-ntfs::%ntfs-attributes fs n) #x80))
           (octets (car (djos-ntfs::ntfs-file fs "packed/compressed.txt")))
           (text (map '(vector (unsigned-byte 8)) #'char-code (compressed-fixture-text)))
           (noise (car (djos-ntfs::ntfs-file fs "noise.bin"))))
      (is (and (logtest (djos-ntfs::%ntfs-attr-flags data) 1) (= (djos-ntfs::%ntfs-attr-compression-unit data) 4)))
      (is (some (lambda (r) (null (third r))) (djos-ntfs::%ntfs-attr-runs data)) "some units are compressed")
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
    (is (djos-ntfs::ntfs-directory-p fs "src/deeper still/"))
    (is (not (djos-ntfs::ntfs-directory-p fs "readme.txt/")))
    (is (null (djos-ntfs::ntfs-files fs "nowhere/" t)))))

(test ntfs-detects-damage
  "A record whose update sequence does not match (a torn write) is an error when it is read, never
data; a volume without an NTFS boot sector does not open."
  (let* ((disk (unpack-ntfs-fixture)) (fs (fixture-volume disk))
         (n (djos-ntfs::%ntfs-resolve fs "readme.txt"))
         (first (djos-ntfs::%ntfs-u64 disk (+ 1024 32)))
         (mft (djos-ntfs::%nv-mft fs))
         (vcn (floor (* n 1024) 4096))
         (lcn (djos-ntfs::%ntfs-lcn-at mft vcn))
         (at (+ (* 512 first) (* lcn 4096) (mod (* n 1024) 4096) 510)))
    (incf (aref disk at))
    (signals djos-ntfs::ntfs-error (djos-ntfs::ntfs-file (fixture-volume disk) "readme.txt"))
    (decf (aref disk at))
    (is (ntfs-string (car (djos-ntfs::ntfs-file (fixture-volume disk) "readme.txt"))))
    (fill disk 0 :start (* 512 first) :end (* 512 (+ first 1)))
    (signals djos-ntfs::ntfs-error (fixture-volume disk))))

(in-suite clc-qemu)

(test ntfs-volume
  "The target mounts the NTFS volume Windows made (mount-disks: a GPT partition, by its boot sector)
read-only at /ntfsdata/ and reads it through CL's file functions: read-line, load, directory, a
fragmented file with an attribute list, a compressed one, a sparse one, probe-file and
file-write-date; writing is a file error."
  (let ((file (merge-pathnames (format nil "djos-ntfs-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory)))
        (disk (unpack-ntfs-fixture)))
    (write-octets-file file disk)
    (unwind-protect
         (let* ((fs (fixture-volume disk))
                (compressed (car (djos-ntfs::ntfs-file fs "packed/compressed.txt")))
                (output (boot-split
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
                                       (loop for k below (floor (length f) 4096)
                                             always (let ((name (format nil "block ~5,'0D" k)))
                                                      (loop for j below 11 always (= (aref f (+ (* k 4096) j)) (char-code (char name j))))))))
                             (let ((c (octets "/ntfsdata/packed/compressed.txt")))
                               (format t "~&COMPRESSED ~D ~D~%" (length c) (djos-system::%crc32 c 0 (length c))))
                             (let ((s (octets "/ntfsdata/sparse.bin")))
                               (format t "~&SPARSE ~D ~D~%" (length s) (count 0 s)))
                             (format t "~&PROBE ~S ~S ~S~%" (and (probe-file "/ntfsdata/noise.bin") t) (probe-file "/ntfsdata/none.txt")
                                     (and (probe-file "/ntfsdata/many/") t))
                             (format t "~&DATE ~D~%" (file-write-date "/ntfsdata/readme.txt"))
                             (format t "~&WRITE ~A~%"
                                     (handler-case (with-open-file (s "/ntfsdata/new.txt" :direction :output) (write-line "x" s) :written)
                                       (file-error () :file-error)))
                             (format t "~&DELETE ~A~%" (handler-case (delete-file "/ntfsdata/readme.txt") (file-error () :file-error)))
                             (djos-system::unmount)))
                         :timeout 300
                         :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                                               "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))))
           (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "(NTFS 3.1 \"ntfsdata\", 31 MiB) at /ntfsdata/, read-only")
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
             (has "WRITE FILE-ERROR")
             (has "DELETE FILE-ERROR")
             (has "DJOS: unmounted /ntfsdata/")
             (has "DJOS: compiled code returned")))
      (ignore-errors (delete-file file)))))
