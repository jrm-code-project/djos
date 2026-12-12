;;; -*- mode: lisp; -*-
;;; Tests of the data disk (DATA-DISK.md 12): the writer on the host (suite OS), virtio-blk, the
;;; block layer and FAT32 in QEMU (suite OS-QEMU), and the round trip through Windows (suite
;;; WINDOWS, opt-in: it mounts VHDX files, which needs the Hyper-V module and an elevated shell).

(in-package "DJOS-OS-TEST")

(def-suite windows :description "The data disk shared with Windows through Mount-VHD (opt-in)")

(defun le (octets offset bytes)
  (let ((sum 0))
    (dotimes (i bytes sum) (incf sum (ash (aref octets (+ offset i)) (* 8 i))))))

(defun serial (control &rest arguments)
  "FORMAT's output as it arrives over the serial console, where each newline is CR LF."
  (with-output-to-string (out)
    (map nil (lambda (c)
               (if (char= c #\Newline)
                   (progn (write-char #\Return out) (write-char #\Newline out))
                   (write-char c out)))
         (apply #'format nil control arguments))))

(defun sparse-blocks (disk) (djos-disk-image::sparse-disk-blocks disk))

;;; ---------------------------------------------------------------------------------------------
(in-suite os)

(test data-disk-structures
  ;; read back through the on-disk structures only, as the ESP tests do
  (let* ((files (list (cons "HELLO.TXT" (octets "hello")) (cons "EMPTY" (octets ""))))
         (disk (djos-disk-image:sparse-octets
                (djos-disk-image:make-data-disk :size-mib 64 :cluster-bytes 512 :files files)))
         (base (* 2048 512))
         (entry 1024))
    (is (= (* 64 1024 1024) (length disk)))
    (is-true (djos-disk-image:gpt-valid? disk))
    ;; one basic-data partition named DJOS-DATA, 1 MiB aligned
    (is (equalp #(#xA2 #xA0 #xD0 #xEB #xE5 #xB9 #x33 #x44 #x87 #xC0 #x68 #xB6 #xB7 #x26 #x99 #xC7)
                (subseq disk entry (+ entry 16))))
    (is (string= "DJOS-DATA" (map 'string (lambda (i) (code-char (le disk (+ entry 56 (* 2 i)) 2)))
                                  '(0 1 2 3 4 5 6 7 8))))
    (is (= 0 (le disk (+ entry 56 18) 2)))
    (is (= 2048 (le disk (+ entry 32) 8)))
    (is (every #'zerop (subseq disk (+ entry 128) (+ entry 256))) "only one partition")
    ;; FAT32 boot sector: label, data region on a 1 MiB boundary, enough clusters, signatures
    (let* ((spc (aref disk (+ base 13))) (reserved (le disk (+ base 14) 2))
           (fats (aref disk (+ base 16))) (fat-sectors (le disk (+ base 36) 4)) (total (le disk (+ base 32) 4))
           (data (+ 2048 reserved (* fats fat-sectors))))
      (is (= 512 (le disk (+ base 11) 2)))
      (is (string= "DJOSDATA   " (map 'string #'code-char (subseq disk (+ base 71) (+ base 82)))))
      (is (zerop (mod data 2048)) "data region at sector ~D" data)
      (is (>= (floor (- total reserved (* fats fat-sectors)) spc) 65525))
      (is (= #x41615252 (le disk (+ base 512) 4)))
      (is (= #x61417272 (le disk (+ base 512 484) 4)))
      ;; clean: FAT[1] bit 27 set, boot sector byte #x41 bit 0 clear (DATA-DISK.md 6.6)
      (is (logbitp 27 (le disk (+ base (* reserved 512) 4) 4)))
      (is (zerop (logand 1 (aref disk (+ base #x41))))))
    (dolist (file files)
      (is (equalp (cdr file) (djos-disk-image:read-disk-file disk (car file))) "~A" (car file)))
    (is (equalp disk (djos-disk-image:sparse-octets
                      (djos-disk-image:make-data-disk :size-mib 64 :cluster-bytes 512 :files files)))
        "reproducible")))

(test data-disk-default-size
  ;; the default 1 GiB disk with 4 KiB clusters touches only a few MiB, so its VHDX is small; a
  ;; size the heap can hold round-trips through the VHDX writer and reader
  (let ((g (djos-disk-image:data-geometry (* 1024 2048) 4096)))
    (is (= 8 (getf g :sectors-per-cluster)))
    (is (>= (getf g :clusters) 65525)))
  (let ((disk (djos-disk-image:make-data-disk)))
    (is (< (length (djos-disk-image:make-vhdx-from-blocks
                    (* 1024 1024 1024) (lambda (b) (gethash b (sparse-blocks disk)))))
           (* 12 1024 1024))))
  (let* ((small (djos-disk-image:make-data-disk :size-mib 300))
         (raw (djos-disk-image:sparse-octets small)))
    (is (equalp raw (djos-disk-image:read-vhdx
                     (djos-disk-image:make-vhdx-from-blocks
                      (length raw) (lambda (b) (gethash b (sparse-blocks small))))))))
  (signals error (djos-disk-image:make-data-disk :size-mib 64) "64 MiB of 4 KiB clusters is too few for FAT32")
  (signals error (djos-disk-image:make-data-disk :size-mib 64 :cluster-bytes 1000)))

(test data-disk-long-names
  ;; DATA-DISK.md 6.3: a name that is not an upper-case 8.3 name gets VFAT long-name entries before
  ;; an alias BASE~N.EXT; the host reader finds the file by its alias
  (let* ((disk (djos-disk-image:sparse-octets
                (djos-disk-image:make-data-disk :size-mib 64 :cluster-bytes 512
                                                :files (list (cons "lib.fasl" (octets "fasl"))
                                                             (cons "HELLO.TXT" (octets "hi"))
                                                             (cons "A long name.text" (octets "long"))))))
         (root (+ (* 2048 512) (* 512 (+ (le disk (+ (* 2048 512) 14) 2) (* 2 (le disk (+ (* 2048 512) 36) 4)))))))
    (is (equalp (octets "fasl") (djos-disk-image:read-disk-file disk "LIB~1.FAS")))
    (is (equalp (octets "hi") (djos-disk-image:read-disk-file disk "HELLO.TXT")))
    (is (equalp (octets "long") (djos-disk-image:read-disk-file disk "ALONGN~2.TEX")))
    ;; label, then lib.fasl's one LFN entry (last, ordinal 1) and its alias
    (is (= #x41 (aref disk (+ root 32))))
    (is (= #x0F (aref disk (+ root 32 11))))
    (is (equalp (octets "LIB~1   FAS") (subseq disk (+ root 64) (+ root 75))))
    (is (= (char-code #\l) (aref disk (+ root 33))))
    ;; "A long name.text" takes two LFN entries, the last one (ordinal 2) first
    (is (= #x42 (aref disk (+ root 128))))
    (is (= 1 (aref disk (+ root 160))))))

(test qemu-arguments-attach-the-data-disk
  (let* ((directory (scratch-directory "args"))
         (data (merge-pathnames "data.vhdx" directory)))
    (ensure-directories-exist directory)
    (unwind-protect
         (let ((arguments (djos-os:qemu-arguments "djos.img" :data-disk data)))
           (is (member "virtio-blk-pci,drive=data,disable-legacy=on" arguments :test #'string=))
           (is (find-if (lambda (a) (search "format=vhdx,if=none,id=data" a)) arguments))
           (is (find-if (lambda (a) (search "data-ovmf-vars.fd" a)) arguments)
               "a variable store, so that OVMF writes no NvVars file into the data volume")
           (is (probe-file (merge-pathnames "data-ovmf-vars.fd" directory)))
           (is (member "base=localtime" arguments :test #'string=))
           (is (notany (lambda (a) (search "id=data" a)) (djos-os:qemu-arguments "djos.img"))))
      (remove-directory directory))))

;;; ---------------------------------------------------------------------------------------------
(in-suite os-qemu)

(defparameter *block-test-forms*
  '((defun block-test-next (x) (rem (+ (* x 75) 74) 65537))
    ;; N random writes of 1-8 sectors on the first block device, each read back and compared;
    ;; returns the number of mismatched bytes.  The host replays the sequence (BLOCK-TEST-IMAGE).
    (defun block-test (n seed)
      (let ((dev (car (st-ref 1))) (out (dma 4096)) (in (dma 4096)) (x seed) (bad 0) (k 0))
        (let ((limit (- (svref dev 4) 8)))
          (progn
            (while (< k n)
              (setq x (block-test-next x))
              (let ((sector (rem (* x 7) limit)) (count 0) (j 0))
                (progn
                  (setq x (block-test-next x))
                  (setq count (+ 1 (rem x 8)))
                  (while (< j (* count 512)) (mem-set8! (+ out j) (logand (+ (* k 13) j) 255)) (setq j (+ j 1)))
                  (dev-io dev t sector count out)
                  (mem-fill! in 0 4096)
                  (dev-io dev nil sector count in)
                  (setq j 0)
                  (while (< j (* count 512))
                    (if (= (mem-ref8 (+ in j)) (mem-ref8 (+ out j))) nil (setq bad (+ bad 1)))
                    (setq j (+ j 1)))))
              (setq k (+ k 1)))
            (dev-flush dev)
            bad))))
    (defun storage-probe ()
      (progn (virtio-probe)
             (os-command "BLOCK-TEST" (lambda (n seed) (block-test n seed))))))
  "Test-only additions to the OS program; this STORAGE-PROBE replaces the real one.")

(defun with-forms (program forms)
  "PROGRAM with FORMS added, each replacing a DEFUN of the same name."
  (flet ((name (f) (symbol-name (second f))))
    (append (remove-if (lambda (f) (find (name f) forms :key #'name :test #'string=)) program) forms)))

(defun block-test-image (sectors n seed)
  "The contents BLOCK-TEST leaves on a zeroed disk of SECTORS sectors."
  (let ((disk (make-array (* sectors 512) :element-type '(unsigned-byte 8) :initial-element 0))
        (limit (- sectors 8))
        (x seed))
    (flet ((next (x) (rem (+ (* x 75) 74) 65537)))
      (dotimes (k n disk)
        (setf x (next x))
        (let ((sector (rem (* x 7) limit)))
          (setf x (next x))
          (dotimes (j (* 512 (+ 1 (rem x 8))))
            (setf (aref disk (+ (* sector 512) j)) (logand (+ (* k 13) j) 255))))))))

(defun build-data-image (name &optional forms)
  (let ((directory (scratch-directory name)))
    (values (djos-os:build-os! directory :program (with-forms djos-os:*os-program* forms)) directory)))

(test virtio-blk-random-blocks
  ;; DATA-DISK.md 11, step 1: random multi-sector writes, each read back in the guest, then the
  ;; whole disk file checked on the host against a replay of the same writes
  (multiple-value-bind (image directory) (build-data-image "blocks" *block-test-forms*)
    (unwind-protect
         (let ((scratch (merge-pathnames "scratch.img" directory))
               (sectors (* 16 2048)))
           (with-open-file (s scratch :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
             (file-position s (1- (* sectors 512)))
             (write-byte 0 s))
           (with-os-session (session image :data-disk scratch)
             (is-true (read-until session "DJOS> " :timeout 60))
             (is (search "no data volume" (session-text session)) "a disk without a GPT")
             (is (search "vda  16 MiB  virtio-blk" (exchange session "(disks)")))
             (is (search (serial "~%0~%") (exchange session "(block-test 10000 1234)" :timeout 600))
                 "no mismatch in the guest")
             (send-line session "quit")
             (is-true (wait-for-exit session 30)))
           (is (equalp (block-test-image sectors 10000 1234) (read-octets scratch))
               "the disk file holds exactly the writes"))
      (remove-directory directory))))

(defun fat-entry-1 (disk)
  "FAT entry 1 of the data volume on DISK (octets)."
  (let ((base (* 2048 512)))
    (le disk (+ base (* (le disk (+ base 14) 2) 512) 4) 4)))

(defun volume-clean? (disk)
  (and (logbitp 27 (fat-entry-1 disk)) (zerop (logand 1 (aref disk (+ (* 2048 512) #x41))))))

(test fat32-session
  ;; DATA-DISK.md 12.2: the file commands over the serial console, then the volume read on the host
  (multiple-value-bind (image directory) (build-data-image "fat")
    (unwind-protect
         (let ((data (merge-pathnames "data.img" directory)))
           (djos-disk-image:write-data-disk
            data :size-mib 64 :cluster-bytes 512
                 :files (list (cons "HOST.TXT" (octets (format nil "from the host~C~C" #\Return #\Newline)))))
           (with-os-session (session image :data-disk data)
             (is-true (read-until session "DJOS> " :timeout 60))
             (is (search "data volume vda1 (DJOSDATA) mounted read-write" (session-text session)))
             (is (search "vda1  62 MiB  basic data  \"DJOS-DATA\"  mounted" (exchange session "(disks)")))
             (is (search (serial "\"from the host~%\"") (exchange session "(read-file \"host.txt\")"))
                 "CRLF reads as one newline")
             (is (search (serial "~%11~%") (exchange session "(write-file \"NOTE.TXT\" \"hello there\")")))
             (is (search "T" (exchange session "(make-directory \"Lisp Code\")")))
             (is (search "22" (exchange session "(write-file \"Lisp Code/square.lisp\" \"(defun sq (x) (* x x))\")")))
             (is (search "square.lisp" (exchange session "(dir \"lisp code\")")))
             (is (search "T" (exchange session "(load \"Lisp Code/square.lisp\")")))
             (is (search (serial "~%49~%") (exchange session "(sq 7)")))
             ;; numeric tails for long names that share a basis
             (dotimes (i 3)
               (exchange session (format nil "(write-file \"long file name ~D.text\" \"~D\")" i i)))
             (let ((listing (exchange session "(dir)")))
               (dotimes (i 3) (is (search (serial "long file name ~D.text" i) listing))))
             (is (search "\"2\"" (exchange session "(read-file \"LONGFI~3.TEX\")")) "found by its short name")
             ;; replace, rename, delete
             (is (search (serial "~%3~%") (exchange session "(write-file \"note.txt\" \"new\")")))
             (is (search "T" (exchange session "(rename-file \"long file name 0.text\" \"Lisp Code/moved.text\")")))
             (is (search "\"0\"" (exchange session "(read-file \"lisp code/moved.text\")")))
             (is (search "not empty" (exchange session "(delete-directory \"Lisp Code\")")))
             (is (search "T" (exchange session "(delete-file \"long file name 1.text\")")))
             (is (search "no such file" (exchange session "(read-file \"long file name 1.text\")")))
             (is (search "invalid character" (exchange session "(write-file \"a?b\" \"x\")")))
             ;; a directory grows past one cluster (16 entries per 512-byte cluster)
             (is (search "no such directory" (exchange session "(write-file \"many/x.txt\" \"x\")")))
             (exchange session "(make-directory \"many\")")
             (dotimes (i 40) (exchange session (format nil "(write-file \"many/f~D.txt\" \"~D\")" i i)))
             (is (search (serial "~%40~%") (exchange session "(dir \"many\")")))
             (send-line session "quit")
             (is-true (wait-for-exit session 30))
             (is (search "data volume unmounted" (session-text session))))
           ;; the host reads the volume through its own structures; quit left it clean
           (let ((disk (read-octets data)))
             (is (equalp (octets "new") (djos-disk-image:read-disk-file disk "NOTE.TXT")))
             (is (equalp (octets "39") (djos-disk-image:read-disk-file disk "MANY/F39.TXT")))
             (is-true (volume-clean? disk) "clean after quit"))
           ;; a session killed after a write leaves the volume dirty; the next boot mounts it read-only
           (with-os-session (session image :data-disk data)
             (is-true (read-until session "DJOS> " :timeout 60))
             (exchange session "(write-file \"unclean.txt\" \"x\")"))
           (is-false (volume-clean? (read-octets data)) "dirty after a kill")
           (with-os-session (session image :data-disk data)
             (is-true (read-until session "DJOS> " :timeout 60))
             (is (search "mounted read-only: it was not unmounted cleanly" (session-text session)))
             (is (search "read-only" (exchange session "(write-file \"x.txt\" \"x\")")))
             (is (search "\"x\"" (exchange session "(read-file \"unclean.txt\")")) "the flushed write is there")))
      (remove-directory directory))))

(test directory-wildcards
  ;; DATA-DISK.md 7: (directory pattern) lists the truenames of the matches, names as stored, in
  ;; directory order
  (multiple-value-bind (image directory) (build-data-image "directory")
    (unwind-protect
         (let ((data (merge-pathnames "data.img" directory)))
           (djos-disk-image:write-data-disk
            data :size-mib 64 :cluster-bytes 512
                 :files (list (cons "HELLO.TXT" (octets "hello")) (cons "NOTES.TXT" (octets "notes"))
                              (cons "DATA.BIN" (octets "data"))))
           (with-os-session (session image :data-disk data)
             (is-true (read-until session "DJOS> " :timeout 60))
             (exchange session "(make-directory \"Lisp Code\")")
             (exchange session "(write-file \"Lisp Code/a.lisp\" \"1\")")
             (exchange session "(write-file \"Lisp Code/b.lisp\" \"2\")")
             (exchange session "(write-file \"Lisp Code/notes.txt\" \"3\")")
             (is (search "(#P\"/HELLO.TXT\" #P\"/NOTES.TXT\")" (exchange session "(directory \"*.txt\")")))
             (is (search "(#P\"/HELLO.TXT\" #P\"/NOTES.TXT\" #P\"/DATA.BIN\" #P\"/Lisp Code/\")"
                         (exchange session "(directory \"*\")")))
             (is (search "(#P\"/Lisp Code/a.lisp\" #P\"/Lisp Code/b.lisp\")"
                         (exchange session "(directory \"lisp code/*.LISP\")"))
                 "case-insensitive, names as stored")
             (is (search "(#P\"/Lisp Code/a.lisp\" #P\"/Lisp Code/b.lisp\")" (exchange session "(directory \"*/?.lisp\")"))
                 "wildcards in every component")
             (is (search "(#P\"/Lisp Code/notes.txt\")" (exchange session "(directory #P\"L*/n*\")"))
                 "a pathname pattern")
             (is (search "(#P\"/NOTES.TXT\")" (exchange session "(directory \"notes.txt\")"))
                 "without wildcards, one path")
             (is (search "(#P\"/Lisp Code/\")" (exchange session "(directory \"LISP CODE\")")))
             (is (search "(#P\"/\")" (exchange session "(directory \"\")")) "the root")
             (is (search (serial "~%NIL~%") (exchange session "(directory \"*.none\")")))
             (is (search (serial "~%NIL~%") (exchange session "(directory \"missing/*\")")))
             (is (search "not a path name or string" (exchange session "(directory 3)")))
             ;; probe-file, truename, and the file commands taking pathnames
             (is (search "#P\"/Lisp Code/a.lisp\"" (exchange session "(probe-file \"lisp code/A.LISP\")")))
             (is (search (serial "~%NIL~%") (exchange session "(probe-file \"nothing.txt\")")))
             (is (search "#P\"/NOTES.TXT\"" (exchange session "(truename (make-pathname :name \"notes\" :type \"txt\"))")))
             (is (search "no such file or directory" (exchange session "(truename \"nothing.txt\")")))
             (is (search "wild path name" (exchange session "(probe-file \"*.txt\")")))
             (is (search "\"notes\"" (exchange session "(read-file #P\"/NOTES.TXT\")")))
             (is (search "T" (exchange session "(rename-file #P\"data.bin\" (merge-pathnames \"data.old\" \"/Lisp Code/\"))")))
             (is (search "#P\"/Lisp Code/data.old\"" (exchange session "(probe-file \"/lisp code/data.old\")")))))
      (remove-directory directory))))

(test pathname-functions
  ;; the pathname functions of PATHNAMES.LISP, which need no data volume
  (multiple-value-bind (image directory) (build-data-image "pathnames")
    (unwind-protect
         (with-os-session (session image)
           (is-true (read-until session "DJOS> " :timeout 60))
           (flet ((is-result (expected form)
                    (let ((text (exchange session form)))
                      (is (search (serial "~%~A~%" expected) text) "~A gave ~S" form text))))
             ;; parsing and namestrings
             (is-result "#P\"/src/a.lisp\"" "(pathname \"/src/a.lisp\")")
             (is-result "#P\"/src/a.lisp\"" "#P\"\\\\src\\\\a.lisp\"")
             (is-result "(:ABSOLUTE \"src\" \"lib\")" "(pathname-directory \"/src/lib/x.y.lisp\")")
             (is-result "\"x.y\"" "(pathname-name \"/src/lib/x.y.lisp\")")
             (is-result "\"lisp\"" "(pathname-type \"/src/lib/x.y.lisp\")")
             (is-result "(:RELATIVE \"src\")" "(pathname-directory \"src/a\")")
             (is-result "NIL" "(pathname-directory \"a.txt\")")
             (is-result "\".emacs\"" "(pathname-name \".emacs\")")
             (is-result "NIL" "(pathname-type \".emacs\")")
             (is-result "NIL" "(pathname-name \"/src/\")")
             (is-result "(NIL NIL NIL)" "(list (pathname-host \"a\") (pathname-device \"a\") (pathname-version \"a\"))")
             (is-result "\"a.lisp\"" "(file-namestring \"/src/a.lisp\")")
             (is-result "\"/src/\"" "(directory-namestring \"/src/a.lisp\")")
             (is-result "\"/src/a.lisp\"" "(namestring #P\"/src/a.lisp\")")
             (is-result "T" "(pathnamep #P\"a\")")
             (is-result "NIL" "(pathnamep \"a\")")
             (is-result "T" "(equal #P\"/a/b.c\" (pathname \"/a/b.c\"))")
             (is-result "NIL" "(equal #P\"/a/b.c\" #P\"/a/b.d\")")
             ;; make-pathname and merge-pathnames
             (is-result "#P\"/src/lib/a.lisp\"" "(make-pathname :directory '(:absolute \"src\" \"lib\") :name \"a\" :type \"lisp\")")
             (is-result "#P\"/src/b.lisp\"" "(make-pathname :name \"b\" :defaults \"/src/a.lisp\")")
             (is-result "#P\"/top/x.txt\"" "(make-pathname :directory \"top\" :name \"x\" :type \"txt\")")
             (is-result "#P\"/docs/notes.txt\"" "(merge-pathnames \"notes.txt\" \"/docs/old.lisp\")")
             (is-result "#P\"/docs/sub/a.lisp\"" "(merge-pathnames \"sub/a\" \"/docs/b.lisp\")")
             (is-result "#P\"/a.lisp\"" "(merge-pathnames \"a.lisp\")")
             (is-result "#P\"/x/y.txt\"" "(merge-pathnames \"/x/y.txt\" \"/docs/\")")
             ;; wildcards
             (is-result ":WILD" "(pathname-name \"/src/*.lisp\")")
             (is-result "T" "(wild-pathname-p \"/src/*.lisp\")")
             (is-result "T" "(wild-pathname-p \"/s?c/a.lisp\")")
             (is-result "NIL" "(wild-pathname-p \"/src/a.lisp\")")
             (is-result "T" "(pathname-match-p \"/src/a.lisp\" \"/src/*.lisp\")")
             (is-result "T" "(pathname-match-p \"/SRC/Abc.LISP\" \"/src/a*.lisp\")")
             (is-result "NIL" "(pathname-match-p \"/src/a.txt\" \"/src/*.lisp\")")
             (is-result "NIL" "(pathname-match-p \"/src/lib/a.lisp\" \"/src/*.lisp\")")
             (is-result "T" "(pathname-match-p \"/src/lib/a.lisp\" \"/*/*/*.*\")")
             (is (search "type error" (exchange session "(pathname 3)")))))
      (remove-directory directory))))

(test repl-loads-library-fasl
  ;; COLD.md 6.7: (load-fasl path) at the REPL links a library FASL and binds its functions in
  ;; COMMON-LISP-USER, where the evaluator calls them; a file that is not a FASL is an error that
  ;; returns to the prompt
  (multiple-value-bind (image directory) (build-data-image "library")
    (unwind-protect
         (multiple-value-bind (fasl exports) (djos-cold:build-library)
           (let ((data (merge-pathnames "data.img" directory)))
             (djos-disk-image:write-data-disk data :size-mib 64 :cluster-bytes 512
                                                   :files (list (cons "lib.fasl" fasl)
                                                                (cons "BAD.FAS" (octets "not a FASL file at all"))))
             (with-os-session (session image :data-disk data)
               (is-true (read-until session "DJOS> " :timeout 60))
               (is (search "not a FASL bundle" (exchange session "(load-fasl \"bad.fas\")")))
               (is (search (format nil "DJOS: loaded lib.fasl, ~D functions" (length exports))
                           (exchange session "(load-fasl \"lib.fasl\")")))
               (is (search "(1 2 3 4)" (exchange session "(flatten '(1 (2 (3)) 4))")))
               (is (search "(10 11 12)" (exchange session "(iota 3 10)")) "an optional argument supplied")
               (is (search "\"cba\"" (exchange session "(string-reverse \"abc\")")))
               (is (search (serial "~%6~%") (exchange session "(gcd 12 18)")))
               (is (search (serial "~%3~%") (exchange session "(count-if #'primep '(2 3 4 5))"))
                   "a library function passed to another")
               (is (search "(\"a\" \"b\")" (exchange session "(split-string \"a b\" \" \")")))
               (send-line session "quit")
               (is-true (wait-for-exit session 30)))))
      (remove-directory directory))))

(test repl-saves-and-restores-image
  ;; SAVE-RESTORE.md 8: (disk-save path) writes the whole heap as an image file; (disk-restore path)
  ;; goes back to the state it holds, in the same session (the library's members are the session's
  ;; own, so they are shared) and after a reboot (the members are relinked from the image, which
  ;; moves the closures' entries).  A FASL is not an image and an image is not a FASL.
  (multiple-value-bind (image directory) (build-data-image "image")
    (unwind-protect
         (let ((data (merge-pathnames "data.img" directory))
               (restored (serial "DJOS: restored image.fasl~%")))
           (djos-disk-image:write-data-disk data :size-mib 64 :cluster-bytes 512
                                                 :files (list (cons "lib.fasl" (djos-cold:build-library))))
           (with-os-session (session image :data-disk data)
             (is-true (read-until session "DJOS> " :timeout 60))
             (is (search "DJOS: loaded lib.fasl" (exchange session "(load-fasl \"lib.fasl\")")))
             (exchange session "(defun twice (x) (* 2 x))")
             (exchange session "(setq counter 7)")
             (let ((out (exchange session "(disk-save \"image.fasl\")" :timeout 120)))
               (is (search "DJOS: saved image.fasl, " out) "~A" out))
             (exchange session "(setq counter 8)")
             (exchange session "(defun twice (x) (* 3 x))")
             (is (search "not an image" (exchange session "(disk-restore \"lib.fasl\")")))
             (is (search "an image, not a FASL file" (exchange session "(load-fasl \"image.fasl\")")))
             (let ((out (exchange session "(disk-restore \"image.fasl\")" :timeout 120)))
               (is (search restored out) "~A" out))
             (is (search (serial "~%7~%") (exchange session "counter")))
             (is (search (serial "~%10~%") (exchange session "(twice 5)")))
             (is (search "(1 2 3)" (exchange session "(flatten '(1 (2 (3))))")))
             (exchange session "(gc)" :timeout 60)
             (is (search "(2 3 5 7)" (exchange session "(primes-below 10)")))
             (send-line session "quit")
             (is-true (wait-for-exit session 30)))
           (with-os-session (session image :data-disk data)
             (is-true (read-until session "DJOS> " :timeout 60))
             (is (search "undefined function" (exchange session "(twice 5)")))
             (let ((out (exchange session "(disk-restore \"image.fasl\")" :timeout 120)))
               (is (search restored out) "~A" out))
             (is (search (serial "~%7~%") (exchange session "counter")))
             (is (search (serial "~%10~%") (exchange session "(twice 5)")))
             (is (search "(2 3 5 7 11 13 17 19)" (exchange session "(primes-below 20)"))
                 "a relinked library member calling another")
             (is (search "\"cba\"" (exchange session "(string-reverse \"abc\")")))
             (exchange session "(gc)" :timeout 60)
             (is (search "(1 2 3)" (exchange session "(flatten '(1 (2 (3))))")))
             (send-line session "quit")
             (is-true (wait-for-exit session 30))))
      (remove-directory directory))))

;;; ---------------------------------------------------------------------------------------------
;;; The Windows round trip (DATA-DISK.md 12.3).  Run with (fiveam:run! 'djos-os-test::windows) in an
;;; elevated SBCL on a machine with the Hyper-V PowerShell module.

(in-suite windows)

(defun powershell (script)
  "Runs SCRIPT in PowerShell; returns its standard output as a string."
  (with-output-to-string (out)
    (sb-ext:run-program "powershell.exe" (list "-NoProfile" "-NonInteractive" "-Command" script)
                        :search t :output out :error out)))

(defun mount-script (vhdx body)
  "A PowerShell script that mounts VHDX, binds $L to the data volume's drive letter, runs BODY and
dismounts, even if BODY fails."
  (format nil "$ErrorActionPreference = 'Stop'; $v = '~A'
$d = Mount-VHD -Path $v -Passthru | Get-Disk
try {
  Start-Sleep -Seconds 2
  $p = $d | Get-Partition | Where-Object { $_.Type -eq 'Basic' }
  if (-not $p.DriveLetter) { $p | Add-PartitionAccessPath -AssignDriveLetter; $p = $d | Get-Partition | Where-Object { $_.Type -eq 'Basic' } }
  $L = \"$($p.DriveLetter):\"
  ~A
} finally { Dismount-VHD -Path $v }"
          (substitute #\\ #\/ (namestring vhdx)) body))

(test windows-round-trip
  (multiple-value-bind (image directory) (build-data-image "windows")
    (unwind-protect
         (let ((data (merge-pathnames "data.vhdx" directory)))
           (djos-disk-image:write-data-disk data)
           ;; 1: Windows writes long names, mixed case, Latin-1, nested directories, an empty file,
           ;; CRLF text with a byte-order mark, and a file larger than the block cache
           (let ((out (powershell
                       (mount-script data "
New-Item -ItemType Directory \"$L\\Source Files\\Deeper Still\" | Out-Null
[IO.File]::WriteAllText(\"$L\\Source Files\\Deeper Still\\cube.lisp\", '(defun cube (x) (* x (* x x)))')
[IO.File]::WriteAllText(\"$L\\Mixed Case Name.TXT\", \"Line one`r`nZ$([char]0xFC)rich$([char]0x2014)caf$([char]0xE9)`r`n\", [Text.UTF8Encoding]::new($true))
[IO.File]::WriteAllText(\"$L\\empty.txt\", '')
[IO.File]::WriteAllText(\"$L\\big.txt\", ('0123456789abcdef' * 131072))
'written'"))))
             (is (search "written" out) "~A" out))
           ;; 2: DJOS reads them and writes its own
           (with-os-session (session image :data-disk data)
             (is-true (read-until session "DJOS> " :timeout 60))
             (let ((listing (exchange session "(dir)")))
               (is (search "Mixed Case Name.TXT" listing) "~A" listing)
               (is (search "Source Files/" listing)))
             (is (search "T" (exchange session "(load \"source files/deeper still/cube.lisp\")")))
             (is (search (serial "~%27~%") (exchange session "(cube 3)")))
             (is (search (serial "\"Line one~%Z~Crich?caf~C~%\"" (code-char 252) (code-char 233))
                         (exchange session "(read-file \"mixed case name.txt\")"))
                 "UTF-8 decoded, BOM skipped, CRLF folded, a character beyond Latin-1 as ?")
             (is (search "\"\"" (exchange session "(read-file \"empty.txt\")")))
             (is (search (serial "~%2097152~%") (exchange session "(string-length (read-file \"big.txt\"))" :timeout 120)))
             (is (search "T" (exchange session "(make-directory \"From DJOS\")")))
             (is (search "15" (exchange session "(write-file \"From DJOS/hello.txt\" \"Written by DJOS\")")))
             (exchange session "(write-file \"UPPER.TXT\" \"upper\")")
             (exchange session "(write-file \"lower.txt\" \"lower\")")
             (send-line session "quit")
             (is-true (wait-for-exit session 30)))
           ;; 3: Windows reads DJOS's files with the names as written, chkdsk finds nothing to fix
           (let ((out (powershell
                       (mount-script data "
\"dirty: $(((fsutil dirty query $L) -join ' ') -match 'NOT Dirty')\"
\"hello: $([IO.File]::ReadAllText(\"$L\\From DJOS\\hello.txt\"))\"
\"names: $((Get-ChildItem $L -Name | Sort-Object) -join ',')\"
\"cube: $([IO.File]::ReadAllText(\"$L\\Source Files\\Deeper Still\\cube.lisp\"))\"
$c = chkdsk $L 2>&1 | Out-String
\"chkdsk: $($c -match 'found no problems')\""))))
             (is (search "dirty: True" out) "~A" out)
             (is (search "hello: Written by DJOS" out) "~A" out)
             (is (search "From DJOS" out))
             (is (search "lower.txt" out) "a lower-case 8.3 name keeps its case")
             (is (search "UPPER.TXT" out))
             (is (search "cube: (defun cube" out))
             (is (search "chkdsk: True" out) "~A" out)))
      (remove-directory directory))))
