;;; -*- mode: lisp; -*-
;;; Host tests of the disk builders and the console tables the CLC disks use (D97 step 3): the GPT +
;;; FAT32 writer and reader (disk-image.lisp), VHDX (vhdx.lisp), the data disk (data-disk.lisp,
;;; DATA-DISK.md 12), the keymaps and the font.  Suite DISK; nothing boots.

(defpackage "DJOS-DISK-TEST"
  (:use "COMMON-LISP" "FIVEAM")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:import-from "DJOS-KERNEL" "INTEGER-RANGE"))

(in-package "DJOS-DISK-TEST")

(def-suite disk :description "Host checks of the disk builders, keymaps and font")

(defun octets (string)
  "STRING's character codes as octets."
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defun sparse-blocks (disk)
  "The table of the blocks DISK has."
  (djos-disk-image::sparse-disk/blocks disk))

(in-suite disk)

(test disk-image-round-trip
  ;; nested directories, an empty file and a file spanning many clusters come back byte for byte
  (let* ((big (let ((v (make-array 70000 :element-type '(unsigned-byte 8))))
                (dotimes (i (length v) v) (setf (aref v i) (mod (* i 7) 251)))))
         (files (list (cons "EFI/BOOT/BOOTX64.EFI" big)
                      (cons "EFI/BOOT/README.TXT" (octets "hello"))
                      (cons "EMPTY" (octets ""))
                      (cons "A/B/C/DEEP.BIN" (octets "deep"))))
         (disk (djos-disk-image:make-disk-image files :size-mib 48)))
    (is (= (* 48 1024 1024) (length disk)))
    (is-true (djos-disk-image:gpt-valid? disk))
    (dolist (file files)
      (is (equalp (cdr file) (djos-disk-image:read-disk-file disk (car file))) "~A" (car file)))
    (is (null (djos-disk-image:read-disk-file disk "EFI/BOOT/MISSING.EFI")))
    (is (null (djos-disk-image:read-disk-file disk "EMPTY/X")) "a file is not a directory")))

(test disk-image-structures
  (let* ((disk (djos-disk-image:make-disk-image (list (cons "X.TXT" (octets "x")))))
         (base (* djos-disk-image:+esp-first-lba+ djos-disk-image:+sector-bytes+))
         (geometry (djos-disk-image:esp-geometry (floor (length disk) 512))))
    ;; FAT32 by the cluster-count rule, with the signatures firmware checks
    (is (>= (getf geometry :clusters) 65525))
    (is (equalp #(#x55 #xAA) (subseq disk (+ base 510) (+ base 512))))
    (is (string= "FAT32   " (map 'string #'code-char (subseq disk (+ base 82) (+ base 90)))))
    (is (= #xEE (aref disk 450)) "protective MBR")
    ;; the ESP type GUID C12A7328-F81F-11D2-BA4B-00A0C93EC93B, mixed-endian, in the first entry
    (is (equalp #(#x28 #x73 #x2A #xC1 #x1F #xF8 #xD2 #x11 #xBA #x4B #x00 #xA0 #xC9 #x3E #xC9 #x3B)
                (subseq disk 1024 1040)))
    ;; reproducible, and every CRC is checked
    (is (equalp disk (djos-disk-image:make-disk-image (list (cons "X.TXT" (octets "x"))))))
    (setf (aref disk 1030) (logxor (aref disk 1030) 1))
    (is-false (djos-disk-image:gpt-valid? disk) "a flipped partition-entry bit fails the CRC")))

(test disk-image-long-names
  ;; a name that is not an upper-case 8.3 name (warm.bundle on the cold image's ESP) gets long-name
  ;; entries before an alias BASE~N.EXT, in subdirectories too; the reader finds it by either name
  (let* ((files (list (cons "warm.bundle" (octets "warm"))
                      (cons "EFI/BOOT/BOOTX64.EFI" (octets "efi"))
                      (cons "EFI/a much longer file name.text" (octets "long"))
                      (cons "TOOLONGNAME.TXT" (octets "x"))))
         (disk (djos-disk-image:make-disk-image files :size-mib 48)))
    (dolist (file files)
      (is (equalp (cdr file) (djos-disk-image:read-disk-file disk (car file))) "~A" (car file)))
    (is (equalp (octets "warm") (djos-disk-image:read-disk-file disk "WARM.BUNDLE")) "long names ignore case")
    (is (equalp (octets "warm") (djos-disk-image:read-disk-file disk "WARM~1.BUN")) "the alias")
    (is (equalp (octets "x") (djos-disk-image:read-disk-file disk "TOOLON~2.TXT")))
    (is (equalp (octets "long") (djos-disk-image:read-disk-file disk "EFI/AMUCHL~1.TEX")))
    ;; the root: label, then warm.bundle's one long-name entry (ordinal 1, last) and its alias
    (let ((root (+ (* djos-disk-image:+esp-first-lba+ 512)
                   (* 512 (getf (djos-disk-image:esp-geometry (floor (length disk) 512)) :data-sector)))))
      (is (= #x41 (aref disk (+ root 32))))
      (is (= #x0F (aref disk (+ root 32 11))))
      (is (string= "WARM~1  BUN" (map 'string #'code-char (subseq disk (+ root 64) (+ root 75))))))))

(test disk-image-rejects-bad-input
  (signals error (djos-disk-image:make-disk-image (list (cons "X" #()) (cons "X" #()))))
  (signals error (djos-disk-image:make-disk-image (list (cons "a.bundle" #()) (cons "A.BUNDLE" #())))
    "names that differ only in case")
  (signals error (djos-disk-image:make-disk-image '() :size-mib 16) "too small for FAT32"))

(test crc32c-check-values
  ;; the standard check value of CRC-32C, and the iSCSI (RFC 3720 B.4) vector of 32 zero bytes
  (is (= #xE3069283 (djos-disk-image:crc32c (octets "123456789"))))
  (is (= #x8A9136AA (djos-disk-image:crc32c (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))))

(test vhdx-round-trip
  ;; blocks with data are stored, all-zero blocks are left out, and the reader restores the disk
  (let ((disk (make-array (* 6 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref disk 0) 1                                     ; block 0
          (aref disk (1- (* 3 1024 1024))) 2                  ; last byte of block 2
          (aref disk (* 5 1024 1024)) 3)                      ; block 5
    (let ((file (djos-disk-image:make-vhdx disk)))
      (is (= (* (+ 4 3) 1024 1024) (length file)) "4 MiB of metadata plus 3 payload blocks")
      (is (equalp (djos-disk-image:read-vhdx file) disk))
      (is (string= "vhdxfile" (map 'string #'code-char (subseq file 0 8))))
      ;; damage the current header (header 2, at 128 KiB): its checksum no longer matches
      (let ((bad (copy-seq file)))
        (incf (aref bad (+ (* 128 1024) 100)))
        (signals error (djos-disk-image:read-vhdx bad))))
    (signals error (djos-disk-image:make-vhdx (make-array 1000 :element-type '(unsigned-byte 8) :initial-element 0)))))

(test keymap-tables
  (let ((normal (djos-constants:keymap-bytes nil))
        (shifted (djos-constants:keymap-bytes t)))
    (is (= 128 (length normal) (length shifted)))
    (dolist (key '((#x1E #\a #\A) (#x02 #\1 #\!) (#x0A #\9 #\() (#x0B #\0 #\))
                   (#x0D #\= #\+) (#x28 #\' #\") (#x2B #\\ #\|) (#x35 #\/ #\?)))
      (destructuring-bind (code plain shift) key
        (is (= (char-code plain) (nth code normal)))
        (is (= (char-code shift) (nth code shifted)))))
    (is (= 13 (nth #x1C normal)) "Enter")
    (is (= 8 (nth #x0E normal)) "Backspace")
    (is (= 0 (nth #x2A normal)) "Shift is not a character")))

(test keymap-lisp-dvorak
  "The modified Dvorak layout (D84): Dvorak's letters and punctuation, with ( ) unshifted and [ ]
shifted on the two keys right of L, where Dvorak has / = and ? +; / = and ? + on the top row in
place of Dvorak's [ ] and { }, and { } on shift-9 and shift-0."
  (let ((normal (djos-constants:keymap-bytes nil :lisp-dvorak))
        (shifted (djos-constants:keymap-bytes t :lisp-dvorak)))
    (is (= 128 (length normal) (length shifted)))
    (dolist (key '((#x0A #\9 #\{) (#x0B #\0 #\}) (#x0C #\/ #\?) (#x0D #\= #\+)
                   (#x1A #\( #\[) (#x1B #\) #\]) (#x10 #\' #\") (#x13 #\p #\P)
                   (#x1E #\a #\A) (#x1F #\o #\O) (#x26 #\n #\N) (#x28 #\- #\_)
                   (#x2C #\; #\:) (#x2D #\q #\Q) (#x35 #\z #\Z)))
      (destructuring-bind (code plain shift) key
        (is (= (char-code plain) (nth code normal)) "~X unshifted" code)
        (is (= (char-code shift) (nth code shifted)) "~X shifted" code)))
    ;; every character of the US layout is on some key, once
    (let ((qwerty (append (djos-constants:keymap-bytes nil) (djos-constants:keymap-bytes t)))
          (dvorak (append normal shifted)))
      (is (equal (sort (remove 0 (copy-list qwerty)) #'<) (sort (remove 0 (copy-list dvorak)) #'<))))
    (is (= 0 (djos-kernel::keyboard-layout-index :qwerty)))
    (is (= 1 (djos-kernel::keyboard-layout-index :lisp-dvorak)))
    ;; the runtime's tables (streams.lisp *KEYMAPS*): each layout's unshifted then shifted table
    (is (equal (append (djos-constants:keymap-bytes nil) (djos-constants:keymap-bytes t) normal shifted)
               (djos-constants:keymap-octets)))))

(test font-covers-ascii
  (mapc (lambda (glyphs bytes)
          (flet ((glyph (code) (subseq glyphs (* bytes (- code 32)) (* bytes (- code 31)))))
            (is (= (* bytes (1+ (- djos-font:+last-glyph+ djos-font:+first-glyph+))) (length glyphs)))
            (is (every #'zerop (glyph 32)) "space is blank")
            (is (notevery #'zerop (glyph (char-code #\A))))))
        (list djos-font:*glyphs* djos-font:*window-glyphs*) (list djos-constants:+cell-bytes+ 16)))

(test font-files
  "fonts/console.font and fonts/window.font (D188, D225), read as tools/mkfont.py describes them: length and CRC-32, a
sound index, the kernel's glyphs for ASCII, known glyphs, and nothing where there is no character."
  (flet ((check (name magic bytes ascii narrow wide)
           (let ((font (with-open-file (in (asdf:system-relative-pathname "djos-disk" name) :element-type '(unsigned-byte 8))
                         (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence v in) v))))
             (labels ((entry (code)
                        (let ((page (djos-disk-image::get-integer font (+ 16 (* 2 (ash code -8))) 2)))
                          (if (zerop page)
                              0
                              (djos-disk-image::get-integer font (+ 528 (* 1024 (1- page)) (* 4 (logand code 255))) 4))))
                      (start (entry) (ash (ldb (byte 31 0) entry) -1))
                      (end (entry) (+ (start entry) (* (if (oddp entry) 2 1) (if (logbitp 31 entry) 16 bytes))))
                      (glyph (code)
                        (let ((entry (entry code)))
                          (and (plusp entry) (coerce (subseq font (start entry) (end entry)) 'list)))))
               (is (string= magic (map 'string #'code-char (subseq font 0 8))))
               (is (= (length font) (djos-disk-image::get-integer font 8 4)))
               (is (= (djos-disk-image::crc32 font 16 (length font)) (djos-disk-image::get-integer font 12 4)))
               (is (every (lambda (code)
                            (equal (glyph code) (coerce (subseq ascii (* bytes (- code 32)) (* bytes (- code 31))) 'list)))
                          (integer-range 32 127)))
               (is (= 57021 (count-if #'plusp (integer-range 0 #x10000) :key #'entry)))
               (is (every (lambda (code) (let ((entry (entry code))) (or (zerop entry) (<= (end entry) (length font)))))
                          (integer-range 0 #x10000)))
               (is (equal narrow (glyph 955)) "lambda")
               (is (equal wide (glyph #x4E00)) "a wide glyph, its left cell first")
               (is (= bytes (length (glyph #xFFFD))))
               (is (every (lambda (code) (null (glyph code))) '(0 10 127 #x9F #xD800 #xE000 #xFFFF)))
               #'glyph)))
         (row (bytes before after) (append (make-list before :initial-element 0) bytes (make-list after :initial-element 0))))
    (check "fonts/window.font" "DJOSFNT1" 16 djos-font:*window-glyphs*
           '(0 0 0 0 #x20 #x20 #x10 #x10 #x08 #x18 #x24 #x24 #x42 #x42 0 0) (append (row '(#xFF) 7 8) (row '(#xFE) 7 8)))
    (let ((glyph (check "fonts/console.font" "DJOSFNT2" djos-constants:+cell-bytes+ djos-font:*glyphs*
                        djos-font:*lambda-glyph* (append (row '(#xFF) 7 8) (row '(#xFE) 7 8)))))
      ;; Greek, mathematics and the symbols of drawing are in the font, and none takes two cells
      (is (every (lambda (range)
                   (every (lambda (code) (= djos-constants:+cell-bytes+ (length (funcall glyph code)))) (apply #'integer-range range)))
                 '((#x391 #x3A2) (#x3A3 #x3CF) (#x2190 #x2300) (#x2500 #x2600)))))))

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
    (is (string= "DJOS-DATA" (map 'string (lambda (i) (code-char (djos-disk-image::get-integer disk (+ entry 56 (* 2 i)) 2)))
                                  '(0 1 2 3 4 5 6 7 8))))
    (is (= 0 (djos-disk-image::get-integer disk (+ entry 56 18) 2)))
    (is (= 2048 (djos-disk-image::get-integer disk (+ entry 32) 8)))
    (is (every #'zerop (subseq disk (+ entry 128) (+ entry 256))) "only one partition")
    ;; FAT32 boot sector: label, data region on a 1 MiB boundary, enough clusters, signatures
    (let* ((spc (aref disk (+ base 13))) (reserved (djos-disk-image::get-integer disk (+ base 14) 2))
           (fats (aref disk (+ base 16))) (fat-sectors (djos-disk-image::get-integer disk (+ base 36) 4)) (total (djos-disk-image::get-integer disk (+ base 32) 4))
           (data (+ 2048 reserved (* fats fat-sectors))))
      (is (= 512 (djos-disk-image::get-integer disk (+ base 11) 2)))
      (is (string= "DJOSDATA   " (map 'string #'code-char (subseq disk (+ base 71) (+ base 82)))))
      (is (zerop (mod data 2048)) "data region at sector ~D" data)
      (is (>= (floor (- total reserved (* fats fat-sectors)) spc) 65525))
      (is (= #x41615252 (djos-disk-image::get-integer disk (+ base 512) 4)))
      (is (= #x61417272 (djos-disk-image::get-integer disk (+ base 512 484) 4)))
      ;; clean: FAT[1] bit 27 set, boot sector byte #x41 bit 0 clear (DATA-DISK.md 6.6)
      (is (logbitp 27 (djos-disk-image::get-integer disk (+ base (* reserved 512) 4) 4)))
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
         (root (+ (* 2048 512) (* 512 (+ (djos-disk-image::get-integer disk (+ (* 2048 512) 14) 2) (* 2 (djos-disk-image::get-integer disk (+ (* 2048 512) 36) 4)))))))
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

(test data-disk-directories
  ;; directories of more than a cluster, below each other, on a volume with its own names
  (let* ((files (append (loop for i below 100
                              collect (cons (format nil "VECTORS/some-collection/record-~D.sexp" i)
                                            (octets (format nil "~D" i))))
                        (list (cons "VECTORS/some-collection/EMPTY" (octets ""))
                              (cons "PERSONAS/V/Diary/1.txt" (make-array 1500 :element-type '(unsigned-byte 8)
                                                                              :initial-element 7)))))
         (disk (djos-disk-image:sparse-octets
                (djos-disk-image:make-data-disk :size-mib 64 :cluster-bytes 512 :files files :label "MEMORY"
                                                :partition-name "DJOS-MEMORY"))))
    (is-true (djos-disk-image:gpt-valid? disk))
    (is (string= "DJOS-MEMORY" (map 'string (lambda (i) (code-char (djos-disk-image::get-integer disk (+ 1024 56 (* 2 i)) 2)))
                                    (integer-range 0 11))))
    (is (every (lambda (file) (equalp (cdr file) (djos-disk-image:read-disk-file disk (car file)))) files))
    (signals error (djos-disk-image:make-data-disk
                    :size-mib 64 :cluster-bytes 512 :files (list (cons "BIG" (djos-disk-image::make-octets (* 64 1024 1024)))))
      "more than the volume holds")))

(test memory-disk
  ;; the chatbot's directories are copied without locks, checkouts and caches; one that is missing is left out
  (let ((home (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "djos-memory-~36R" (random (expt 36 8) (make-random-state t)))
                                (uiop:temporary-directory)))))
    (unwind-protect
         (let ((disk (merge-pathnames "memory.vhdx" home)))
           (dolist (name '("vectors/id/collection.sexp" "vectors/id/records.log" "vectors/id/vectors.f32" "vectors/store.lock"
                           "personas/V/.git/HEAD" "personas/V/config.lisp" "personas/V/Diary/1.txt"
                           "personas/V/project/.git/HEAD" "personas/V/project/a.lisp"))
             (djos-disk-image::write-octets (merge-pathnames name home) (octets name)))
           (is (= 5 (nth-value 1 (djos-disk-image:write-memory-disk disk :vectors (merge-pathnames "vectors/" home)
                                                                         :minions (merge-pathnames "minions/" home)
                                                                         :personas (merge-pathnames "personas/" home)))))
           (let ((raw (djos-disk-image:read-vhdx (djos-disk-image::file-octets disk))))
             (dolist (name '("vectors/id/collection.sexp" "vectors/id/records.log" "vectors/id/vectors.f32"
                             "personas/V/config.lisp" "personas/V/Diary/1.txt"))
               (is (equalp (octets name) (djos-disk-image:read-disk-file raw name)) "~A" name))))
      (uiop:delete-directory-tree home :validate t :if-does-not-exist :ignore))))

(test model-disk
  ;; the file's bytes are the disk's from the first on; a model disk is replaced, and no other file is
  (let* ((home (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "djos-model-~36R" (random (expt 36 8) (make-random-state t)))
                                 (uiop:temporary-directory))))
         (gguf (merge-pathnames (uiop:parse-native-namestring "a model [1].gguf") home)) (disk (merge-pathnames "model.vhdx" home)))
    (flet ((write-model (size)
             (let ((octets (make-array size :element-type '(unsigned-byte 8))))
               (dotimes (i size) (setf (aref octets i) (mod (* i 7) 251)))
               (replace octets (octets "GGUF"))
               (djos-disk-image::write-octets gguf octets)
               (is (= size (nth-value 1 (djos-disk-image:write-model-disk disk gguf))))
               (let ((raw (djos-disk-image:read-vhdx (djos-disk-image::file-octets disk))))
                 (is (= (* 1048576 (ceiling size 1048576)) (length raw)))
                 (is (null (mismatch octets raw :end2 size)))
                 (is (every #'zerop (subseq raw size)))))))
      (unwind-protect
           (progn
             (write-model 2500000)
             (write-model 1048576)
             (is (equal (list disk) (directory (merge-pathnames "model.*" home))) "nothing is left beside the disk")
             (let ((before (djos-disk-image::file-octets disk)))
               (djos-disk-image::write-octets gguf (octets "GGML file"))
               (signals error (djos-disk-image:write-model-disk disk gguf))
               (is (equalp before (djos-disk-image::file-octets disk)) "a refused source leaves the disk as it was"))
             (djos-disk-image::write-octets gguf (octets "GGUF file"))
             (djos-disk-image::write-octets disk (octets "something of the user's"))
             (signals error (djos-disk-image:write-model-disk disk gguf))
             (is (equalp (octets "something of the user's") (djos-disk-image::file-octets disk))))
        (uiop:delete-directory-tree home :validate t :if-does-not-exist :ignore)))))
