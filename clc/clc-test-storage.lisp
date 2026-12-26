;;; -*- mode: lisp; -*-
;;; Disks and files on the target (split from clc-test.lisp): virtio-blk, NVMe and AHCI, partitions, FAT32, ranges of
;;; files, and pathnames.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- block devices (M6): virtio-blk on a raw disk file

(defun test-disk-byte (sector offset)
  "Return the expected byte at OFFSET in SECTOR of a test disk.  Vary both coordinates
so the guest can detect shifted reads as well as wrong data within a sector."
  (mod (+ (* sector 7) offset) 251))

(defun check-virtio-blk (device-options interrupts)
  "Boots with a virtio-blk disk (-device virtio-blk-pci with DEVICE-OPTIONS added) and checks that the
target reads sectors the host wrote (one, and 300 across request boundaries), writes sectors and
flushes, its requests completing by INTERRUPTS (\"MSI-X\" or \"INTx\"); the host then finds the writes
in the disk file."
  (let ((file (merge-pathnames (format nil "djos-blk-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory)))
        (sectors 4096))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (let ((sector (make-array 512 :element-type '(unsigned-byte 8))))
        (dotimes (s sectors)
          (dotimes (j 512) (setf (aref sector j) (test-disk-byte s j)))
          (write-sequence sector out))))
    (unwind-protect
         (let ((output (boot-split
                        '((in-package "DJOS-CL-USER")
                          (defun expected (s j) (mod (+ (* s 7) j) 251))
                          (let* ((devices (djos-system::block-devices)) (d (first devices)))
                            (format t "~&DEVICES ~D SECTORS ~D~%" (length devices) (djos-system::block-device/sectors d))
                            (let ((a (djos-system::block-read d 0 1)) (b (djos-system::block-read d 100 300)))
                              (format t "~&READ-1 ~:[BAD~;OK~]~%"
                                      (dotimes (j 512 t) (unless (= (aref a j) (expected 0 j)) (return nil))))
                              (format t "~&READ-300 ~:[BAD~;OK~] ~D~%"
                                      (dotimes (k (* 300 512) t)
                                        (unless (= (aref b k) (expected (+ 100 (floor k 512)) (mod k 512))) (return nil)))
                                      (length b)))
                            (let ((w (make-array (* 200 512) :element-type '(unsigned-byte 8))))
                              (dotimes (k (length w)) (setf (aref w k) (mod (* k 3) 256)))
                              (format t "~&WROTE ~D~%" (djos-system::block-write d 1000 w))
                              (format t "~&FLUSH ~S~%" (djos-system::block-flush d))
                              (format t "~&READ-BACK ~:[BAD~;OK~]~%" (equalp (djos-system::block-read d 1000 200) w)))
                            (format t "~&OUTSIDE ~S~%" (handler-case (djos-system::block-read d 4095 2) (error () :error)))
                            (let ((vector (djos-system::block-device/vector d)))
                              (format t "~&BLK-VECTOR ~:[NONE~;SOME~] BLK-INTERRUPTS ~:[NONE~;SOME~]~%" (plusp vector)
                                      (and (plusp vector) (plusp (djos-system::interrupt-count vector))))
                              (format t "~&LEVEL-ROUTE ~S UNEXPECTED ~D~%"
                                      (and (plusp vector) (logbitp 31 (djos-system::%mem-ref32 (djos-system::level-route-address vector))))
                                      (djos-system::interrupt-field #.(djos-constants:interrupt-offset :unexpected))))))
                        :timeout 300
                        :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                                              "-device" (format nil "virtio-blk-pci,drive=blk0,disable-legacy=on~A" device-options)))))
           (flet ((has (s)
                    "Require S in the virtio block transfer log, showing the tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "DJOS: block: virtio-blk at ")
             (has "DEVICES 2 SECTORS 4096")              ; and the ESP, AHCI port 0
             (has "READ-1 OK")
             (has "READ-300 OK 153600")
             (has "WROTE 200")
             (has "FLUSH T")
             (has "READ-BACK OK")
             (has "OUTSIDE :ERROR")
             (has "BLK-VECTOR SOME BLK-INTERRUPTS SOME")
             (has (format nil "sectors (2 MiB), ~A vector" interrupts))
             (has (if (equal interrupts "INTx") "LEVEL-ROUTE T UNEXPECTED 0" "LEVEL-ROUTE NIL UNEXPECTED 0"))
             (has "DJOS: compiled code returned"))
           ;; the writes reached the file; the sectors around them are untouched
           (let ((bytes (read-octets-file file)))
             (is-true (dotimes (k (* 200 512) t)
                   (unless (= (aref bytes (+ (* 1000 512) k)) (mod (* k 3) 256)) (return nil))))
             (is-true (dotimes (j 512 t)
                   (unless (and (= (aref bytes (+ (* 999 512) j)) (test-disk-byte 999 j))
                                (= (aref bytes (+ (* 1200 512) j)) (test-disk-byte 1200 j)))
                     (return nil))))))
      (ignore-errors (delete-file file)))))

(test virtio-blk
  "Check virtio-blk transfers with MSI-X completion (D49).  Read host patterns across
request boundaries, then verify the guest's flushed writes in the backing file."
  (check-virtio-blk "" "MSI-X"))

(test virtio-blk-intx
  "virtio-blk without MSI-X (vectors=0) on its INTx line, level-triggered (D98): QEMU's q35 has OVMF set
the line to ISA IRQ 11, which the MADT overrides to level, active high; the kernel masks the line at
each interrupt and the driver unmasks it after reading the ISR status.  No interrupt goes unhandled."
  (check-virtio-blk ",vectors=0" "INTx"))

;;; ---- GPT and FAT32 (M6): a disk written by disk-image.lisp, mounted, changed, checked again

(defun fat-test-pattern (n)
  "Return an N-byte test file whose byte at index I is 13 times I modulo 256, for
byte-for-byte checks after the file passes through a volume or guest program."
  (let ((v (make-array n :element-type '(unsigned-byte 8)))) (dotimes (i n v) (setf (aref v i) (mod (* i 13) 256)))))

(test disk-discovery
  "Unformatted media are quiet. Report failures and continue at the next partition."
  (let ((output
          (boot-split
           '((let* ((buffer (djos-system::%dma-allocate 4096))
                    (disk (djos-system::make-block-device "probe" nil 128 t 0 nil buffer))
                    (bad nil))
               (setf (djos-system::block-device/request-fn disk)
                     (lambda (d type sector bytes)
                       (declare (ignore d type))
                       (when (eql sector bad) (error "read failed"))
                       (dotimes (i bytes) (djos-system::%mem-set8 (+ buffer i) 0))
                       (when (= sector 64)
                         (djos-system::%mem-set8 (+ buffer 510) #x55)
                         (djos-system::%mem-set8 (+ buffer 511) #xAA)
                         (dotimes (i 8)
                           (djos-system::%mem-set8 (+ buffer 82 i) (char-code (char "FAT32   " i)))))))
               (format t "~&BLANK ~S~%" (with-output-to-string (*standard-output*)
                                           (djos-system::discover-partitions disk)))
               (setq bad 1)
               (djos-system::discover-partitions disk)
               (setq bad 32)
               (let ((p (find-if #'djos-system::discover-volume-kind
                                 (list (djos-system::make-partition disk 1 32 32 nil nil nil)
                                       (djos-system::make-partition disk 2 64 32 nil nil nil)))))
                 (format t "~&FOUND ~D~%" (djos-system::partition/index p))))))))
    (is (search "BLANK \"\"" output))
    (is (search "probe: reading partition table: read failed" output))
    (is (search "probe: partition 1 at sector 32: read failed" output))
    (is (search "FOUND 2" output))))

(test binary-file-ranges
  "Bound prefix reads and measure the cost of two buffered append commits."
  (uiop:with-temporary-file (:pathname file :type "img")
    (djos-disk-image:write-disk-image file (list (cons "BIG.BIN" (fat-test-pattern 1048576))) :size-mib 64)
    (let ((output
            (boot-split
             '((djos-system::mount 0)
               (defun list-string (&rest codes) (map 'string #'code-char codes))
               (defun used-bytes ()
                 (+ (djos-system::%generation-bytes 0) (djos-system::%generation-bytes 1)
                    (djos-system::%generation-bytes 2) (djos-system::%generation-bytes 3)))
               (djos-system::%gc 3)
               (let* ((disk (djos-system::resolve-block-device 0))
                      (path "/djos/BIG.BIN")
                      (buf (make-array 32 :element-type '(unsigned-byte 8)))
                      (reads (djos-system::block-device/reads disk))
                      (heap (used-bytes)))
                 (with-open-file (s path :element-type '(unsigned-byte 8))
                   (read-sequence buf s)
                   (let ((sectors (- (djos-system::block-device/reads disk) reads)))
                     (format t "~&PREFIX ~D ~D BOUNDED ~S~%" sectors (- (used-bytes) heap)
                             (and (< sectors 128) (= (file-position s) 32) (listen s))))
                   (file-position s 16380)
                   (format t "~&WINDOW ~D ~D ~D " (read-sequence buf s :start 1 :end 10)
                           (aref buf 1) (aref buf 9))
                   (file-position s :end)
                   (format t "~S~%" (read-byte s nil :end))
                   (file-position s :start)
                   (format t "~&REWIND ~S ~D ~D~%" (file-position s 1048577) (read-byte s) (read-byte s)))
                 (djos-system::%gc 3)
                 (let ((r (djos-system::block-device/reads disk))
                       (w (djos-system::block-device/writes disk))
                       (h (used-bytes)))
                   (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :append)
                     (write-byte 42 s)
                     (write-sequence #(43 44) s)
                     (force-output s)
                     (format t "~&UNCOMMITTED ~D~%" (djos-system::file-size path))
                     (finish-output s)
                     (write-byte 45 s))
                   (format t "~&APPEND ~D ~D ~D~%" (- (djos-system::block-device/reads disk) r)
                           (- (djos-system::block-device/writes disk) w) (- (used-bytes) h)))
                 ;; an append writes its own sectors and the FAT's and the directory's, not the file again
                 (let ((w (djos-system::block-device/writes disk)))
                   (with-open-file (s "/djos/TEXT.TXT" :direction :output)
                     (write-string (make-string 100000 :initial-element #\x) s))
                   (let ((stored (djos-system::block-device/writes disk)))
                     (with-open-file (s "/djos/TEXT.TXT" :direction :output :if-exists :append)
                       (write-string (list-string 233 8364 10) s))
                     (let ((appended (djos-system::block-device/writes disk)))
                       (with-open-file (s "/djos/TEXT.TXT" :direction :output :if-exists :overwrite)
                         (write-string "y" s))
                       (format t "~&WRITES ~S~%"
                               (list (- stored w) (- appended stored) (- (djos-system::block-device/writes disk) appended)))))
                   (with-open-file (s "/djos/TEXT.TXT")
                     (let ((line (read-line s)))
                       (format t "~&TEXT ~S~%"
                               (list (length line) (char line 0) (char line 1)
                                     (char-code (char line 100000)) (char-code (char line 100001)))))))
                 (with-open-file (s path :element-type '(unsigned-byte 8))
                   (file-position s 1048575)
                   (format t "~&TAIL ~D ~D ~S~%" (file-length s) (read-sequence buf s)
                           (subseq buf 0 5))))
               (djos-system::unmount))
             :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                                   "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))))
      (is (< (output-number (format nil "~%APPEND") output) 3000))
      (let* ((at (search "APPEND " output)) (writes (nth-value 1 (parse-integer output :start (+ at 7) :junk-allowed t))))
        (is (< (parse-integer output :start writes :junk-allowed t) 200) "two appends wrote too many sectors"))
      (is (search "TEXT (100002 #\\y #\\x 233 8364)" output))
      ;; one character changed in a file of 100,000 is not the file again (D221)
      (destructuring-bind (stored appended changed)
          (let ((at (search "WRITES (" output))) (if at (read-from-string output t nil :start (+ at 7)) '(0 0 0)))
        (is (> stored 190))
        (is (< 0 appended 32))
        (is (< 0 changed 32)))
      (dolist (tag '("PREFIX " "APPEND " "WRITES " "TEXT "))
        (let ((at (search tag output)))
          (when at (write-line (subseq output at (position #\Newline output :start at))))))
      (is (search "BOUNDED T" output))
      (is (search "WINDOW 10 204 52 :END" output))
      (is (search "REWIND NIL 0 13" output))
      (is (search "UNCOMMITTED 1048576" output))
      (is (search "TAIL 1048580 5 #(243 42 43 44 45)" output)))))

(test changed-file-crashes
  "A change of some clusters of a FAT32 file (D221) writes those, the FAT and the directory only; stopped in the
middle of any one of its writes, it leaves the old file or the new one, whether the first, a middle or the last cluster changes."
  (uiop:with-temporary-file (:pathname file :type "img")
    (djos-disk-image:write-disk-image file (list (cons "F.BIN" (fat-test-pattern 200001))) :size-mib 64)
    (let ((output
            (boot-split
             '((defvar *writes-left* nil)
               (defvar *disk-write* #'djos-system::block-write)
               (setf (fdefinition 'djos-system::block-write)
                     (lambda (d sector octets)
                       (when *writes-left*
                         (when (zerop *writes-left*)
                           ;; the first half of its sectors reach the disk, and nothing after them
                           (setq *writes-left* -1)
                           (when (> (length octets) 512)
                             (funcall *disk-write* d sector (subseq octets 0 (* 512 (floor (length octets) 1024))))))
                         (when (minusp *writes-left*) (error "The power is off"))
                         (decf *writes-left*))
                       (funcall *disk-write* d sector octets)))
               (defun remount-after-crash ()
                 ;; nothing of the volume in memory survives; then change it again although it is marked dirty
                 (setq djos-system::*volumes* '()
                       djos-system::*mounts* (remove "/djos/" djos-system::*mounts* :key #'car :test #'string=))
                 (djos-system::mount 0)
                 (setf (djos-system::fat-volume/read-only (first djos-system::*volumes*)) nil))
               (defun contents ()
                 (djos-system::contents-octets (car (djos-system::file-entry "/djos/F.BIN"))))
               (defun change (new)
                 (let ((key (djos-system::file-key (pathname "/djos/F.BIN"))))
                   (djos-system::store-changed-file key (djos-system::mount-of key)
                                                    (djos-system::file-entry "/djos/F.BIN") new)))
               (defun crash-at-every-write (at)
                 ;; the crash points, how many left the old file and the new one, and what else was found
                 (let* ((old (contents)) (new (copy-seq old)) (kept 0) (changed 0) (bad 0))
                   (dolist (i at) (setf (aref new i) (logxor 255 (aref new i))))
                   (do ((k 0 (+ k 1)) (done nil)) (done (list k kept changed bad))
                     (setq *writes-left* k)
                     (setq done (handler-case (progn (change new) t) (error () nil)))
                     (setq *writes-left* nil)
                     (remount-after-crash)
                     (let ((found (contents)))
                       (cond ((equalp found old) (incf kept))
                             ((equalp found new) (incf changed) (rotatef old new))
                             (t (incf bad)))))))
               (djos-system::mount 0)
               (format t "~&CLUSTER ~D~%" (djos-system::cluster-bytes (first djos-system::*volumes*)))
               (dolist (at '((0) (100000) (200000) (70000 71000 90000) (0 200000) (511 512)))
                 (format t "~&CRASHES ~S ~S~%" at (crash-at-every-write at)))
               (let* ((d (djos-system::resolve-block-device 0)) (w (djos-system::block-device/writes d))
                      (new (copy-seq (contents))))
                 (setf (aref new 100000) (logxor 255 (aref new 100000)))
                 (change new)
                 (format t "~&SECTORS ~D ~S~%" (- (djos-system::block-device/writes d) w) (equalp new (contents)))
                 ;; the cached chain is the one on the disk
                 (remount-after-crash)
                 (format t "~&AGAIN ~S~%" (equalp new (contents)))))
             :timeout 300
             :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                                   "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on")))
          (start 0))
      (dotimes (n 6)
        (let ((at (search "CRASHES (" output :start2 start)))
          (is (integerp at) "missing crash run ~D in:~%~A" n (subseq output (max 0 (- (length output) 3000))))
          (when at
            (setq start (+ at 1))
            (let ((line (subseq output at (position #\Newline output :start at))))
              (write-line line)
              (destructuring-bind (points kept changed bad) (read-from-string line t nil :start (search "(" line :from-end t))
                (is (> points 4) "~A" line)
                (is (plusp kept) "~A" line)
                (is (plusp changed) "~A" line)
                (is (zerop bad) "~A" line))))))
      (is (< (or (output-number (format nil "~%SECTORS") output) 1000) 64))
      (is (search " T" output :start2 (or (search "SECTORS " output) 0)))
      (is (search "AGAIN T" output)))))

(test pathname-captures
  "Backtrack greedily without losing empty captures or reversing nested matches."
  (let ((output
          (boot-split
           '((format t "~&GLOB ~S~%"
                     (nth-value 1 (djos-system::glob-match "*a*b*" "xAyazB")))
             (format t "~&DIR ~S~%"
                     (nth-value 1
                       (djos-system::directory-match
                        '(:absolute "src" "a" "b" "lib" "tail")
                        '(:absolute "s*" :wild-inferiors "lib" :wild :wild-inferiors))))
             (format t "~&MISS ~S~%"
                     (djos-system::glob-match "*z" (make-string 10000 :initial-element #\a)))))))
    (is (search "GLOB (\"xAy\" \"z\" \"\")" output))
    (is (search "DIR (\"rc\" (\"a\" \"b\") \"tail\" NIL)" output))
    (is (search "MISS NIL" output))))

(test concurrent-file-commits
  "Two independently dirty streams race to create the same file. Exactly one wins."
  (let ((output
          (boot-split
           '((let* ((go-now nil)
                    (writers
                      (mapcar (lambda (text)
                                (let ((s (open "/race" :direction :output :if-exists :supersede)))
                                  (write-string text s)
                                  (djos-system::make-thread
                                   (lambda ()
                                     (let wait () (unless go-now (djos-system::thread-yield) (wait)))
                                     (handler-case (progn (close s) text)
                                       (file-error () (close s :abort t) nil))))))
                              '("first" "second"))))
               (setq go-now t)
               (let ((winners (remove nil (mapcar #'djos-system::join-thread writers))))
                 (format t "~&WINNER ~D ~S~%" (length winners)
                         (equal winners (list (with-open-file (s "/race") (read-line s))))))))
           :qemu-arguments '("-smp" "2"))))
    (is (search "WINNER 1 T" output) "~A" output)))

(test fat32-volume
  "The target finds the GPT of a disk the host wrote, mounts its FAT32 volume at /djos/ and through
the CL file functions lists, reads and loads files (long names too), writes files and directories,
renames and deletes; after the unmount the host finds the changes with its own FAT reader, both FATs
equal and the volume marked clean."
  (let ((file (merge-pathnames (format nil "djos-fat-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (djos-disk-image:write-disk-image
     file (list (cons "README.TXT" (map 'vector #'char-code (format nil "hello from the host~%second line~%")))
                (cons "src/hello.lisp" (map 'vector #'char-code "(defun fat-hello () (list :hello 42))"))
                (cons "A Long File Name.text" (map 'vector #'char-code "long"))
                (cons "BIG.BIN" (fat-test-pattern 100000)))
     :size-mib 64)
    (unwind-protect
         (let ((output (boot-split
                        '((in-package "DJOS-CL-USER")
                          (format t "~&MOUNTED ~A~%" (djos-system::mount 0))
                          (djos-system::disks)
                          ;; OVMF writes NvVars on the ESP of a disk it finds
                          (format t "~&TOP ~S~%" (remove "/djos/NvVars" (mapcar #'namestring (directory "/djos/*.*")) :test #'string=))
                          (format t "~&SRC ~S~%" (mapcar #'namestring (directory "/djos/src/*.lisp")))
                          (format t "~&ALL ~D~%" (length (remove "NvVars" (directory "/djos/**/*.*") :key #'pathname-name :test #'equal)))
                          (with-open-file (s "/djos/readme.txt") (format t "~&README ~S ~S~%" (read-line s) (read-line s)))
                          (let* ((disk (djos-system::resolve-block-device 0))
                                 (before (djos-system::block-device/reads disk)))
                            (format t "~&CACHED ~S ~D~%"
                                    (and (probe-file "/djos/A LONG File Name.text")
                                         (not (probe-file "/djos/notes2.txt")))
                                    (- (djos-system::block-device/reads disk) before)))
                          (format t "~&LONG ~S~%" (with-open-file (s "/djos/a long file name.TEXT") (read-line s)))
                          (dolist (path '("/commit.txt" "/djos/commit.txt"))
                            (flet ((save-text (text action)
                                     (catch 'abort-write
                                       (with-open-file (s path :direction :output :if-exists :supersede)
                                         (write-string text s)
                                         (when (eq action :flush)
                                           (finish-output s) (write-string "extra" s))
                                         (when action (throw 'abort-write nil)))))
                                   (contents () (with-open-file (s path) (read-line s nil :empty))))
                              (save-text "partial" :abort)
                              (let ((absent (null (probe-file path))))
                                (save-text "original" nil)
                                (save-text "partial" :abort)
                                (let ((old (contents)))
                                  (with-open-file (idle path :direction :io :if-exists :overwrite)
                                    (save-text "new" :flush))
                                  (let ((new (contents)))
                                    (with-open-file (s path :direction :output :if-exists :supersede))
                                    (format t "~&COMMIT ~A ~S ~S ~S ~S~%" path absent old new (contents)))))
                              (let ((stale (open path :direction :output :if-exists :supersede)))
                                (write-string "old" stale)
                                (finish-output stale)
                                (write-string "stale" stale)
                                (with-open-file (fresh (if (string= path "/commit.txt") path "/djos/COMMIT.TXT")
                                                       :direction :output :if-exists :supersede)
                                  (write-string "OLD" fresh))
                                (format t "~&STALE ~A ~S ~S ~S~%" path
                                        (handler-case (finish-output stale) (file-error () :conflict))
                                        (handler-case (close stale) (file-error () :conflict))
                                        (contents))
                                (close stale :abort t))
                              (delete-file path)))
                          (with-open-file (s "/djos/BIG.BIN" :element-type '(unsigned-byte 8))
                            (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
                              (read-sequence v s)
                              (format t "~&BIG ~D ~:[BAD~;OK~]~%" (length v)
                                      (dotimes (i (length v) t) (unless (= (aref v i) (mod (* i 13) 256)) (return nil))))))
                          (let ((*package* (find-package "COMMON-LISP-USER"))) (load "/djos/src/hello.lisp"))
                          (format t "~&LOADED ~S~%" (funcall (find-symbol "FAT-HELLO" "COMMON-LISP-USER")))
                          (ensure-directories-exist "/djos/out/deeper/")
                          (with-open-file (s "/djos/out/Result File.txt" :direction :output)
                            (format s "written on DJOS~%~A~%" (make-string 3000 :initial-element #\x)))
                          (with-open-file (s "/djos/wide.bin" :direction :output :element-type '(signed-byte 16)) ; D222
                            (write-sequence '(1000 -2) s)
                            (finish-output s)
                            (write-byte -32768 s))
                          (flet ((contents (type)
                                   (with-open-file (s "/djos/wide.bin" :element-type type)
                                     (let ((elements (make-list (file-length s)))) (read-sequence elements s) elements))))
                            (format t "~&WIDE ~S ~S~%" (contents '(signed-byte 16)) (contents '(unsigned-byte 8))))
                          (delete-file "/djos/wide.bin")
                          (with-open-file (s "/djos/NOTES.TXT" :direction :output) (write-line "upper" s))
                          (with-open-file (s "/djos/notes2.txt" :direction :output) (write-line "lower" s))
                          (with-open-file (s "/djos/out/deeper/data.bin" :direction :output :element-type '(unsigned-byte 8))
                            (dotimes (i 70000) (write-byte (mod i 251) s)))
                          (with-open-file (s "/djos/NOTES.TXT" :direction :output :if-exists :supersede) (write-line "replaced" s))
                          (rename-file "/djos/README.TXT" "/djos/out/readme-moved.txt")
                          (delete-file "/djos/BIG.BIN")
                          (format t "~&PROBE ~S ~S ~S~%" (and (probe-file "/djos/BIG.BIN") t) (and (probe-file "/djos/out/readme-moved.txt") t)
                                  (and (probe-file "/djos/out/") t))
                          (format t "~&DATE ~:[NONE~;SOME~]~%" (file-write-date "/djos/notes2.txt"))
                          (format t "~&NOFILE ~S~%" (handler-case (with-open-file (s "/djos/missing.txt") (read-line s)) (file-error () :file-error)))
                          (format t "~&AFTER ~S~%" (mapcar #'namestring (directory "/djos/out/**/*.*")))
                          (djos-system::unmount))
                        :timeout 300
                        :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                                              "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))))
           (flet ((has (s)
                    "Require S in the guest FAT32 test log, showing the tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "DJOS: mounted virtio-blk at ")
             (has "MOUNTED /djos/")
             (has "TOP (\"/djos/A Long File Name.text\" \"/djos/BIG.BIN\" \"/djos/README.TXT\")")
             (has "SRC (\"/djos/src/hello.lisp\")")
             (has "ALL 4")
             (has "README \"hello from the host\" \"second line\"")
             (has "CACHED T 0")
             (has "LONG \"long\"")
             (has "BIG 100000 OK")
             (has "COMMIT /commit.txt T \"original\" \"new\" :EMPTY")
             (has "COMMIT /djos/commit.txt T \"original\" \"new\" :EMPTY")
             (has "STALE /commit.txt :CONFLICT :CONFLICT \"OLD\"")
             (has "STALE /djos/commit.txt :CONFLICT :CONFLICT \"OLD\"")
             (has "LOADED (:HELLO 42)")
             (has "WIDE (1000 -2 -32768) (232 3 254 255 0 128)")
             (has "PROBE NIL T T")
             (has "DATE SOME")
             (has "NOFILE :FILE-ERROR")
             (has "AFTER (\"/djos/out/Result File.txt\" \"/djos/out/deeper/data.bin\" \"/djos/out/readme-moved.txt\")")
             (has "DJOS: unmounted /djos/")
             (has "DJOS: compiled code returned"))
           (let ((disk (read-octets-file file)))
             (flet ((text (path)
                      "Read PATH from the guest-modified disk as text, or NIL when absent."
                      (let ((b (djos-disk-image:read-disk-file disk path))) (and b (map 'string #'code-char b)))))
               (is (djos-disk-image:gpt-valid? disk))
               (is (equal (text "out/Result File.txt")
                          (format nil "written on DJOS~%~A~%" (make-string 3000 :initial-element #\x))))
               (is (equal (text "NOTES.TXT") (format nil "replaced~%")))
               (is (equal (text "NOTES2.TXT") (format nil "lower~%")))
               (is (equal (text "out/readme-moved.txt") (format nil "hello from the host~%second line~%")))
               (is (null (djos-disk-image:read-disk-file disk "README.TXT")))
               (is (null (djos-disk-image:read-disk-file disk "BIG.BIN")))
               (is (equalp (djos-disk-image:read-disk-file disk "out/deeper/data.bin")
                           (let ((v (make-array 70000 :element-type '(unsigned-byte 8)))) (dotimes (i 70000 v) (setf (aref v i) (mod i 251)))))))
             ;; both FATs equal, the volume clean (FAT entry 1 bit 27 set, boot sector byte #x41 bit 0 clear)
             (let* ((base (* djos-disk-image:+esp-first-lba+ 512))
                    (reserved (djos-disk-image::get-integer disk (+ base 14) 2))
                    (fat-sectors (djos-disk-image::get-integer disk (+ base 36) 4))
                    (fat1 (+ base (* reserved 512))) (fat2 (+ fat1 (* fat-sectors 512))))
               (is (null (mismatch disk disk :start1 fat1 :end1 fat2 :start2 fat2 :end2 (+ fat2 (* fat-sectors 512))))
                   "the two FATs differ")
               (is (logbitp 27 (djos-disk-image::get-integer disk (+ fat1 4) 4)))
               (is (not (logbitp 0 (aref disk (+ base #x41))))))))
      (ignore-errors (delete-file file)))))

;;; ---- NVMe (DRIVERS.md 9.3; D52)

(test nvme-volume
  "The target finds an NVMe controller (QEMU's nvme device) with one namespace, reads sectors the
host wrote and writes and flushes through the I/O queue, completing by MSI-X; then mounts the
FAT32 data volume on it at /data/, reads the host's file and writes one, which the host finds."
  (let* ((directory (uiop:temporary-directory))
         (file (merge-pathnames (format nil "djos-nvme-~D.img" (random 1000000 (make-random-state t))) directory)))
    (djos-disk-image:write-data-disk file :size-mib 64 :cluster-bytes 512
                                          :files (list (cons "hello.txt" (map 'vector #'char-code (format nil "from the host~%")))))
    (unwind-protect
         (let ((output (boot-split
                        '((in-package "DJOS-CL-USER")
                          (let* ((devices (djos-system::block-devices)) (d (first devices)))
                            (format t "~&DEVICES ~D SECTORS ~D~%" (length devices) (djos-system::block-device/sectors d))
                            (format t "~&PROTECTIVE ~:[BAD~;OK~]~%"
                                    (let ((mbr (djos-system::block-read d 0 1)))
                                      (and (= (aref mbr 510) #x55) (= (aref mbr 511) #xAA) (= (aref mbr 450) #xEE))))
                            (let ((w (make-array (* 300 512) :element-type '(unsigned-byte 8)))
                                  (last (- (djos-system::block-device/sectors d) 400)))
                              (dotimes (k (length w)) (setf (aref w k) (mod (* k 7) 256)))
                              (format t "~&WROTE ~D~%" (djos-system::block-write d last w))
                              (format t "~&FLUSH ~S~%" (djos-system::block-flush d))
                              (format t "~&READ-BACK ~:[BAD~;OK~]~%" (equalp (djos-system::block-read d last 300) w)))
                            (format t "~&MOUNTED ~S~%" (djos-system::mount-disks))
                            (format t "~&HELLO ~S~%" (with-open-file (s "/data/hello.txt") (read-line s)))
                            (with-open-file (s "/data/from-nvme.txt" :direction :output :if-exists :supersede)
                              (write-line "written over NVMe" s))
                            (djos-system::unmount "/data/")
                            (let ((vector (djos-system::block-device/vector d)))
                              (format t "~&NVME-VECTOR ~:[NONE~;SOME~] NVME-INTERRUPTS ~:[NONE~;SOME~]~%" (plusp vector)
                                      (and (plusp vector) (plusp (djos-system::interrupt-count vector)))))))
                        :timeout 300
                        :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=nvm0" (namestring file))
                                              "-device" "nvme,serial=djos0001,drive=nvm0"))))
           (flet ((has (s)
                    "Require S in the NVMe test transcript, showing the tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "DJOS: block: NVMe at ")
             (has "DEVICES 2 SECTORS 131072")            ; and the ESP, AHCI port 0
             (has "PROTECTIVE OK")
             (has "WROTE 300")
             (has "FLUSH T")
             (has "READ-BACK OK")
             (has "MOUNTED (")
             (has "HELLO \"from the host\"")
             (has "NVME-VECTOR SOME NVME-INTERRUPTS SOME")
             (has "DJOS: compiled code returned"))
           (let ((disk (read-octets-file file)))
             (is (equal (map 'string #'code-char (or (djos-disk-image:read-disk-file disk "from-nvme.txt") #()))
                        (format nil "written over NVMe~%")))))
      (ignore-errors (delete-file file)))))

;;; ---- AHCI (SATA, DRIVERS.md 9)

(test ahci-volume
  "The target finds q35's AHCI controller with two disks: the ESP QEMU boots from (port 0) and a
64 MiB data disk on port 1.  It reads sectors the host wrote near the data disk's end (one, and
300 across request boundaries), writes 300 and flushes, reads them back, completing by MSI; then
mounts the FAT32 data volume at /data/, reads the host's file and writes one, which the host finds
with the target's sectors."
  (let* ((directory (uiop:temporary-directory))
         (file (merge-pathnames (format nil "djos-ahci-~D.img" (random 1000000 (make-random-state t))) directory))
         (pattern 129000))                ; 600 sectors of TEST-DISK-BYTE, in the volume's free clusters
    (djos-disk-image:write-data-disk file :size-mib 64 :cluster-bytes 512
                                          :files (list (cons "hello.txt" (map 'vector #'char-code (format nil "from the host~%")))))
    (with-open-file (out file :direction :io :element-type '(unsigned-byte 8) :if-exists :overwrite)
      (let ((sector (make-array 512 :element-type '(unsigned-byte 8))))
        (file-position out (* pattern 512))
        (dotimes (s 600)
          (dotimes (j 512) (setf (aref sector j) (test-disk-byte (+ pattern s) j)))
          (write-sequence sector out))))
    (unwind-protect
         (let ((output (boot-split
                        `((in-package "DJOS-CL-USER")
                          (defun expected (s j) (mod (+ (* s 7) j) 251))
                          (let* ((devices (djos-system::block-devices))
                                 (ahci (remove-if-not (lambda (d) (search "AHCI" (djos-system::block-device/name d))) devices))
                                 (d (find 131072 ahci :key #'djos-system::block-device/sectors)))
                            (format t "~&AHCI-DEVICES ~D DISK ~:[NONE~;FOUND~]~%" (length ahci) d)
                            (let ((a (djos-system::block-read d ,pattern 1)) (b (djos-system::block-read d ,(+ pattern 100) 300)))
                              (format t "~&READ-1 ~:[BAD~;OK~]~%"
                                      (dotimes (j 512 t) (unless (= (aref a j) (expected ,pattern j)) (return nil))))
                              (format t "~&READ-300 ~:[BAD~;OK~] ~D~%"
                                      (dotimes (k (* 300 512) t)
                                        (unless (= (aref b k) (expected (+ ,(+ pattern 100) (floor k 512)) (mod k 512))) (return nil)))
                                      (length b)))
                            (format t "~&PROTECTIVE ~:[BAD~;OK~]~%"
                                    (let ((mbr (djos-system::block-read d 0 1)))
                                      (and (= (aref mbr 510) #x55) (= (aref mbr 511) #xAA) (= (aref mbr 450) #xEE))))
                            (let ((w (make-array (* 300 512) :element-type '(unsigned-byte 8))))
                              (dotimes (k (length w)) (setf (aref w k) (mod (* k 3) 256)))
                              (format t "~&WROTE ~D~%" (djos-system::block-write d ,(+ pattern 200) w))
                              (format t "~&FLUSH ~S~%" (djos-system::block-flush d))
                              (format t "~&READ-BACK ~:[BAD~;OK~]~%" (equalp (djos-system::block-read d ,(+ pattern 200) 300) w)))
                            (format t "~&OUTSIDE ~S~%" (handler-case (djos-system::block-read d 131071 2) (error () :error)))
                            (format t "~&MOUNTED ~S~%" (djos-system::mount-disks))
                            (format t "~&HELLO ~S~%" (with-open-file (s "/data/hello.txt") (read-line s)))
                            (with-open-file (s "/data/from-ahci.txt" :direction :output :if-exists :supersede)
                              (write-line "written over AHCI" s))
                            (djos-system::unmount "/data/")
                            (let ((vector (djos-system::block-device/vector d)))
                              (format t "~&AHCI-VECTOR ~:[NONE~;SOME~] AHCI-INTERRUPTS ~:[NONE~;SOME~]~%" (plusp vector)
                                      (and (plusp vector) (plusp (djos-system::interrupt-count vector)))))))
                        :timeout 300
                        :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=sata0" (namestring file))
                                              "-device" "ide-hd,drive=sata0,bus=ide.1"))))
           (flet ((has (s)
                    "Require S in the AHCI test transcript, showing the tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "DJOS: block: AHCI at 0:31.2 port 1 (QEMU HARDDISK), 131072 sectors (64 MiB), MSI vector ")
             (has "AHCI-DEVICES 2 DISK FOUND")
             (has "READ-1 OK")
             (has "READ-300 OK 153600")
             (has "PROTECTIVE OK")
             (has "WROTE 300")
             (has "FLUSH T")
             (has "READ-BACK OK")
             (has "OUTSIDE :ERROR")
             (has "MOUNTED (")
             (has "HELLO \"from the host\"")
             (has "AHCI-VECTOR SOME AHCI-INTERRUPTS SOME")
             (has "DJOS: compiled code returned"))
           (let ((disk (read-octets-file file)))
             ;; the target's sectors, and the host's around them untouched
             (is-true (dotimes (k (* 300 512) t)
                        (unless (= (aref disk (+ (* (+ pattern 200) 512) k)) (mod (* k 3) 256)) (return nil))))
             (is-true (dotimes (j 512 t)
                        (unless (and (= (aref disk (+ (* (+ pattern 199) 512) j)) (test-disk-byte (+ pattern 199) j))
                                     (= (aref disk (+ (* (+ pattern 500) 512) j)) (test-disk-byte (+ pattern 500) j)))
                          (return nil))))
             (is (equal (map 'string #'code-char (or (djos-disk-image:read-disk-file disk "from-ahci.txt") #()))
                        (format nil "written over AHCI~%")))))
      (ignore-errors (delete-file file)))))
