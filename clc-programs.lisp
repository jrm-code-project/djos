;;; -*- mode: lisp; -*-
;;; Foreign programs on the target (D85, D88; STRATEGY.md M11 steps 4-7): a pinned static busybox
;;; (musl), fetched once into build/busybox/ and checked against its SHA-256, run by RUN-PROGRAM on files
;;; of a mounted FAT32 volume and an LFS volume, its output compared with what the host computes; a
;;; pinned Go program; and the dynamically linked programs of a pinned Alpine root.

(in-package "DJOS-CLC-TEST")

(defparameter *busybox*
  '(:url "https://busybox.net/downloads/binaries/1.35.0-x86_64-linux-musl/busybox"
    :version "1.35.0-x86_64-linux-musl"
    :size 1131168
    :sha256 "6e123e7f3202a8c1e9b1f94d8941580a25135382b99e8d3e34fb858bba311348")
  "The static busybox the tests run (STRATEGY.md M11: pinned, checksummed static binaries).")

;;; SHA-256 (FIPS 180-4), for the pin and for checking sha256sum's output

(defparameter *sha256-k*
  (coerce '(#x428a2f98 #x71374491 #xb5c0fbcf #xe9b5dba5 #x3956c25b #x59f111f1 #x923f82a4 #xab1c5ed5
            #xd807aa98 #x12835b01 #x243185be #x550c7dc3 #x72be5d74 #x80deb1fe #x9bdc06a7 #xc19bf174
            #xe49b69c1 #xefbe4786 #x0fc19dc6 #x240ca1cc #x2de92c6f #x4a7484aa #x5cb0a9dc #x76f988da
            #x983e5152 #xa831c66d #xb00327c8 #xbf597fc7 #xc6e00bf3 #xd5a79147 #x06ca6351 #x14292967
            #x27b70a85 #x2e1b2138 #x4d2c6dfc #x53380d13 #x650a7354 #x766a0abb #x81c2c92e #x92722c85
            #xa2bfe8a1 #xa81a664b #xc24b8b70 #xc76c51a3 #xd192e819 #xd6990624 #xf40e3585 #x106aa070
            #x19a4c116 #x1e376c08 #x2748774c #x34b0bcb5 #x391c0cb3 #x4ed8aa4a #x5b9cca4f #x682e6ff3
            #x748f82ee #x78a5636f #x84c87814 #x8cc70208 #x90befffa #xa4506ceb #xbef9a3f7 #xc67178f2)
          'vector))

(defun sha256-hex (octets)
  "The SHA-256 of OCTETS (a vector of bytes) as 64 lower-case hex digits."
  (flet ((rotr (x n) (logand #xFFFFFFFF (logior (ash x (- n)) (ash x (- 32 n)))))
         (add (&rest xs) (logand #xFFFFFFFF (apply #'+ xs))))
    (let* ((length (length octets))
           (padded (make-array (* 64 (ceiling (+ length 9) 64)) :element-type '(unsigned-byte 8) :initial-element 0))
           (h (vector #x6a09e667 #xbb67ae85 #x3c6ef372 #xa54ff53a #x510e527f #x9b05688c #x1f83d9ab #x5be0cd19))
           (w (make-array 64)))
      (replace padded octets)
      (setf (aref padded length) #x80)
      (dotimes (k 8) (setf (aref padded (- (length padded) 1 k)) (ldb (byte 8 (* 8 k)) (* 8 length))))
      (do ((chunk 0 (+ chunk 64))) ((>= chunk (length padded)))
        (dotimes (i 16)
          (setf (aref w i) (let ((word 0))
                             (dotimes (k 4 word)
                               (incf word (ash (aref padded (+ chunk (* 4 i) k)) (* 8 (- 3 k))))))))
        (do ((i 16 (1+ i))) ((>= i 64))
          (let* ((a (aref w (- i 15))) (b (aref w (- i 2)))
                 (s0 (logxor (rotr a 7) (rotr a 18) (ash a -3)))
                 (s1 (logxor (rotr b 17) (rotr b 19) (ash b -10))))
            (setf (aref w i) (add (aref w (- i 16)) s0 (aref w (- i 7)) s1))))
        (let ((a (aref h 0)) (b (aref h 1)) (c (aref h 2)) (d (aref h 3))
              (e (aref h 4)) (f (aref h 5)) (g (aref h 6)) (hh (aref h 7)))
          (dotimes (i 64)
            (let* ((t1 (add hh (logxor (rotr e 6) (rotr e 11) (rotr e 25))
                            (logxor (logand e f) (logand (logxor e #xFFFFFFFF) g))
                            (aref *sha256-k* i) (aref w i)))
                   (t2 (add (logxor (rotr a 2) (rotr a 13) (rotr a 22))
                            (logxor (logand a b) (logand a c) (logand b c)))))
              (setf hh g g f f e e (add d t1) d c c b b a a (add t1 t2))))
          (do ((xs (list a b c d e f g hh) (cdr xs))
               (i 0 (1+ i)))
              ((endp xs))
            (setf (aref h i) (add (aref h i) (car xs))))))
      (format nil "~(~{~8,'0X~}~)" (coerce h 'list)))))

;;; The pinned binary

(defun read-octets-file (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence b in)
      b)))

(defun busybox-octets ()
  "The pinned busybox, from build/busybox/VERSION/ (fetched with the host's curl when missing, and
checked against its size and SHA-256 every time)."
  (let ((file (merge-pathnames (format nil "build/busybox/~A/busybox" (getf *busybox* :version))
                               (asdf:system-source-directory "djos-clc"))))
    (unless (probe-file file)
      (ensure-directories-exist file)
      ;; checked below, and deleted when it does not match the pin
      (uiop:run-program (list "curl" "-sSfL" "--max-time" "120" "-o" (uiop:native-namestring file)
                              (getf *busybox* :url))
                        :error-output t))
    (let* ((bytes (read-octets-file file)) (sha (sha256-hex bytes)))
      (unless (and (= (length bytes) (getf *busybox* :size)) (string= sha (getf *busybox* :sha256)))
        (delete-file file)
        (error "~A is ~D bytes with SHA-256 ~A; the pin says ~D and ~A."
               file (length bytes) sha (getf *busybox* :size) (getf *busybox* :sha256)))
      bytes)))

;;; The Go program (D87, STRATEGY.md M11 step 6): built from programs/go-test/ by a pinned Go
;;; toolchain, fetched once into build/go/ and checked against its SHA-256.  A Go build is
;;; reproducible (-trimpath, no VCS stamp), so the binary depends only on the toolchain and the source.

(defparameter *go-toolchain*
  '(:url "https://go.dev/dl/go1.27.5.windows-amd64.zip"
    :version "go1.27.5"
    :size 79174232
    :sha256 "d32fac0b088b92c35df5c230fd5e8a71f3b68c5196c5c53dd349cbcb989e1847")
  "The Go toolchain that builds the test program, for the Windows host.")

(defun djos-build-file (name)
  (merge-pathnames name (asdf:system-source-directory "djos-clc")))

(defun go-toolchain ()
  "The pinned toolchain's go.exe, under build/go/VERSION/ (fetched and unpacked when missing)."
  (let* ((root (djos-build-file (format nil "build/go/~A/" (getf *go-toolchain* :version))))
         (go (merge-pathnames "go/bin/go.exe" root))
         (zip (merge-pathnames "go.zip" root)))
    (unless (probe-file go)
      (ensure-directories-exist zip)
      (unless (probe-file zip)
        (uiop:run-program (list "curl" "-sSfL" "--max-time" "900" "-o" (uiop:native-namestring zip)
                                (getf *go-toolchain* :url))
                          :error-output t))
      (let* ((bytes (read-octets-file zip)) (sha (sha256-hex bytes)))
        (unless (and (= (length bytes) (getf *go-toolchain* :size)) (string= sha (getf *go-toolchain* :sha256)))
          (delete-file zip)
          (error "~A is ~D bytes with SHA-256 ~A; the pin says ~D and ~A."
                 zip (length bytes) sha (getf *go-toolchain* :size) (getf *go-toolchain* :sha256))))
      ;; Windows's own tar (bsdtar) reads zip archives
      (uiop:run-program (list "C:/Windows/System32/tar.exe" "-xf" (uiop:native-namestring zip)
                              "-C" (uiop:native-namestring root))
                        :error-output t)
      (delete-file zip))
    go))

(defun go-test-octets ()
  "The Go test program, a static linux/amd64 executable, built into build/go/go-test when its
source is newer."
  (let ((source (djos-build-file "programs/go-test/main.go"))
        (binary (djos-build-file "build/go/go-test")))
    (unless (and (probe-file binary) (>= (file-write-date binary) (file-write-date source)))
      (let ((go (go-toolchain)) (cache (djos-build-file "build/go/cache/")))
        (ensure-directories-exist cache)
        (let ((process (sb-ext:run-program
                        (uiop:native-namestring go)
                        (list "build" "-trimpath" "-buildvcs=false" "-o" (uiop:native-namestring binary) ".")
                        :directory (uiop:native-namestring (djos-build-file "programs/go-test/"))
                        :environment (append (list "GOOS=linux" "GOARCH=amd64" "CGO_ENABLED=0" "GOTOOLCHAIN=local"
                                                   "GOFLAGS=" "GOWORK=off"
                                                   (format nil "GOCACHE=~A" (uiop:native-namestring cache)))
                                             (remove-if (lambda (v) (and (> (length v) 2) (string-equal "GO" v :end2 2)))
                                                        (sb-ext:posix-environ)))
                        :output *standard-output* :error *standard-output* :search nil)))
          (unless (eql 0 (sb-ext:process-exit-code process))
            (error "go build failed (~S)." (sb-ext:process-exit-code process))))))
    (read-octets-file binary)))

(in-suite clc)

(test sha256-matches-fips
  "SHA-256 of FIPS 180-4's examples."
  (is (string= (sha256-hex (map 'vector #'char-code "abc"))
               "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"))
  (is (string= (sha256-hex #())
               "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))
  (is (string= (sha256-hex (map 'vector #'char-code "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"))
               "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1")))

;;; busybox on FAT32 and LFS

(in-suite clc-qemu)

(defun word-count (octets)
  (let ((n 0) (in nil))
    (map nil (lambda (b)
               (if (member b '(32 9 10 11 12 13))
                   (setq in nil)
                   (unless in (setq in t) (incf n))))
         octets)
    n))

(defun busybox-wc-line (octets name)
  "wc's line for OCTETS: lines, words, bytes, then NAME (compared field by field)."
  (format nil "~D ~D ~D ~A" (count 10 octets) (word-count octets) (length octets) name))

(defun whitespace-fields (text)
  (let ((fields '()) (start nil))
    (dotimes (i (1+ (length text)))     ; one past the end, to close the last field
      (let ((white (or (= i (length text)) (member (char text i) '(#\Space #\Tab #\Newline)))))
        (cond ((and white start) (push (subseq text start i) fields) (setq start nil))
              ((and (not white) (null start)) (setq start i)))))
    (nreverse fields)))

(defun busybox-results (output)
  "The (arguments status text) of every \"BB \" line of OUTPUT, read back with the host's reader."
  (let ((results '()) (start 0))
    (do ((p (search (format nil "~%BB (") output :start2 start)
            (search (format nil "~%BB (") output :start2 start)))
        ((null p))
      (with-input-from-string (in output :start (+ p 4))
        (let ((*read-eval* nil))
          (ignore-errors (push (list (read in) (read in) (read in)) results))))
      (setq start (+ p 1)))
    (nreverse results)))

(test busybox-on-volumes
  "A static busybox (musl) from a FAT32 volume runs in ring 3 (D85, STRATEGY.md M11 step 4):
`cat`, `ls`, `wc` and `sha256sum` on files of the FAT32 volume and of an LFS volume give what the
host computes, and `echo` writes a file that Lisp then reads."
  (let* ((busybox (busybox-octets))
         (directory (uiop:temporary-directory))
         (fat (merge-pathnames (format nil "djos-bb-fat-~D.img" (random 1000000 (make-random-state t))) directory))
         (lfs (merge-pathnames (format nil "djos-bb-lfs-~D.img" (random 1000000 (make-random-state t))) directory))
         (readme (format nil "hello from the host~%second line, five words~%"))
         (big (fat-test-pattern 100000))
         (poem (format nil "one two three~%four five~%~%six~%")))
    (djos-disk-image:write-disk-image
     fat (list (cons "README.TXT" (map 'vector #'char-code readme))
               (cons "BIG.BIN" big)
               (cons "bin/busybox" busybox))
     :size-mib 64)
    (write-octets-file lfs (lfs-image-bytes 4096 `(("poem.txt" . ,poem)
                                                   ("src/a.lisp" . "(a)")
                                                   ("src/b.lisp" . "(b)"))
                                            :label "lfsdata" :directories '("src/")))
    (unwind-protect
         (let ((output (boot-split
                        '((in-package "DJOS-CL-USER")
                          (djos-system::mount-disks)
                          (flet ((bb (&rest arguments)
                                   (let* ((status nil)
                                          (text (with-output-to-string (s)
                                                  (setq status (djos-system::run-program
                                                                "/djos/bin/busybox" :arguments arguments
                                                                :output s :error-output s :directory "/lfsdata")))))
                                     (format t "~&BB ~S ~S ~S~%" arguments status text))))
                            (bb "cat" "/djos/readme.txt")
                            (bb "cat" "poem.txt")
                            (bb "ls" "/lfsdata/src")
                            (bb "ls" "/lfsdata")
                            (bb "wc" "/djos/readme.txt" "/lfsdata/poem.txt")
                            (bb "sha256sum" "/djos/big.bin" "poem.txt")
                            (bb "sh" "-c" "echo written by busybox > /lfsdata/out.txt")
                            (with-open-file (s "/lfsdata/out.txt") (format t "~&OUT ~S~%" (read-line s)))
                            (bb "cat" "/lfsdata/missing.txt"))
                          (djos-system::unmount))
                        :timeout 600 :memory 1024
                        ;; SMEP and SMAP on: the kernel reaches ring 3's memory only through frames
                        :qemu-arguments (list "-cpu" "max" "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring fat))
                                              "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"
                                              "-drive" (format nil "file=~A,if=none,format=raw,id=blk1" (namestring lfs))
                                              "-device" "virtio-blk-pci,drive=blk1,disable-legacy=on"))))
           (let ((results (busybox-results output)))
             (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))
                    (ran (arguments status text &key fields)
                      (let ((r (assoc arguments results :test #'equal)))
                        (is (and r (eql (second r) status)
                                 (if fields
                                     (equal (whitespace-fields (third r)) (whitespace-fields text))
                                     (string= (third r) text)))
                            "busybox ~S: ~S, expected ~S ~S" arguments r status text))))
               (let ((r (map 'vector #'char-code readme)) (p (map 'vector #'char-code poem)))
                 (ran '("cat" "/djos/readme.txt") 0 readme)
                 (ran '("cat" "poem.txt") 0 poem)
                 (ran '("ls" "/lfsdata/src") 0 (format nil "a.lisp~%b.lisp~%"))
                 (ran '("ls" "/lfsdata") 0 (format nil "poem.txt~%src~%"))
                 (ran '("wc" "/djos/readme.txt" "/lfsdata/poem.txt") 0
                      (format nil "~A~%~A~%~A~%"
                              (busybox-wc-line r "/djos/readme.txt")
                              (busybox-wc-line p "/lfsdata/poem.txt")
                              (format nil "~D ~D ~D total" (+ (count 10 r) (count 10 p))
                                      (+ (word-count r) (word-count p)) (+ (length r) (length p))))
                      :fields t)
                 (ran '("sha256sum" "/djos/big.bin" "poem.txt") 0
                      (format nil "~A  /djos/big.bin~%~A  poem.txt~%" (sha256-hex big) (sha256-hex p)))
                 (ran '("sh" "-c" "echo written by busybox > /lfsdata/out.txt") 0 "")
                 (has "OUT \"written by busybox\"")
                 (ran '("cat" "/lfsdata/missing.txt") 1
                      (format nil "cat: can't open '/lfsdata/missing.txt': No such file or directory~%"))
                 (is (not (search ";; system call" output)) "a system call failed")
                 (has "DJOS: compiled code returned")))))
      (ignore-errors (delete-file fat))
      (ignore-errors (delete-file lfs)))))

;;; A Go program (D87, STRATEGY.md M11 step 6)

(test go-program
  "The Go test program (programs/go-test/main.go, built by the pinned toolchain) runs to completion
under -smp 4 while two Lisp threads allocate, so that Lisp's collections park its threads: its
goroutines, channels and collector, its timers (which sleep in epoll_pwait), mutexes (futexes) and
asynchronous preemption (SIGURG by tgkill to a thread running in ring 3, a signal frame on the
goroutine's alternate stack, rt_sigreturn) all work, and its lines match what the host computes."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (let* ((text (djos-system::%file-bytes "/extra/go-test"))
                          (bytes (make-array (length text) :element-type '(unsigned-byte 8))))
                     (dotimes (i (length text)) (setf (aref bytes i) (char-code (char text i))))
                     (djos-system::%write-file-bytes "/bin/go-test" bytes))
                   (format t "~&GO-START~%")
                   (let* ((stop nil)
                          (collections (djos-system::%gc-count))
                          (workers (let ((threads '()))
                                     (dotimes (i 2 (nreverse threads))
                                       (push (djos-system::make-thread
                                              (lambda () (do () (stop) (make-list 2000))))
                                             threads)))))
                     (format t "~&GO-STATUS ~S~%" (multiple-value-list (djos-system::run-program "/bin/go-test")))
                     (setq stop t)
                     (mapc #'djos-system::join-thread workers)
                     (format t "~&GO-LISP-COLLECTIONS ~S~%" (> (djos-system::%gc-count) collections))))
                 :extra-files (list (cons "/extra/go-test" (go-test-octets)))
                 :memory 2048 :qemu-arguments '("-smp" "4" "-cpu" "max") :timeout 900)))
    ;; what the program printed, from its start (a Go crash prints its goroutines' stacks)
    (flet ((tail () (subseq output (or (search "GO-START" output) (max 0 (- (length output) 4000))))))
      (unless (search "GO-DONE" output) (format t "~&~A~%" (tail)))
      (dolist (line '("GO-CPUS 4" "GO-SIEVE 500 3571" "GO-CHURN 640000" "GO-MUTEX 160000"
                      "GO-TIMERS true true true" "GO-PREEMPT true" "GO-GC true" "GO-DONE"
                      "GO-STATUS (0 NIL)" "GO-LISP-COLLECTIONS T"))
        (is (search line output) "missing ~S" line))
      (is (not (search "DJOS lacks system call" output)) "~A" (tail)))))

;;; Dynamically linked programs (D88, STRATEGY.md M11 step 7): Alpine Linux's minirootfs, pinned and
;;; checksummed, fetched once into build/alpine/.  Its files are read from the tarball on the host
;;; (gunzipped by the host Quicklisp's own gunzipper), symbolic links resolved, and written to a
;;; FAT32 volume that a program sees as its root.

(defparameter *alpine-rootfs*
  '(:url "https://dl-cdn.alpinelinux.org/alpine/v3.21/releases/x86_64/alpine-minirootfs-3.21.3-x86_64.tar.gz"
    :version "3.21.3"
    :size 3507952
    :sha256 "1a694899e406ce55d32334c47ac0b2efb6c06d7e878102d1840892ad44cd5239")
  "The Alpine root file system whose musl programs and libraries the tests run (STRATEGY.md M11:
binaries from a pinned distribution).")

(defparameter *ubuntu-rootfs*
  '(:url "https://cdimage.ubuntu.com/ubuntu-base/releases/24.04/release/ubuntu-base-24.04.3-base-amd64.tar.gz"
    :name "ubuntu" :version "24.04.3"
    :size 29983772
    :sha256 "6bc2cde3930ad088b3bb46fa45279e96d25bc3810f209850ecbe4722711874f9")
  "Ubuntu's base root file system, whose glibc programs and libraries the tests run.")

(defun rootfs-tarball (pin)
  "The pinned root file system PIN, gunzipped: build/NAME/VERSION/rootfs.tar (made once from the
tarball fetched with the host's curl, which is checked against its size and SHA-256)."
  (let* ((directory (djos-build-file (format nil "build/~A/~A/" (getf pin :name "alpine") (getf pin :version))))
         (gz (merge-pathnames "rootfs.tar.gz" directory))
         (tar (merge-pathnames "rootfs.tar" directory)))
    (unless (probe-file tar)
      (ensure-directories-exist gz)
      (unless (probe-file gz)
        (uiop:run-program (list "curl" "-sSfL" "--max-time" "300" "-o" (uiop:native-namestring gz)
                                (getf pin :url))
                          :error-output t))
      (let* ((bytes (read-octets-file gz)) (sha (sha256-hex bytes)))
        (unless (and (= (length bytes) (getf pin :size)) (string= sha (getf pin :sha256)))
          (delete-file gz)
          (error "~A is ~D bytes with SHA-256 ~A; the pin says ~D and ~A."
                 gz (length bytes) sha (getf pin :size) (getf pin :sha256))))
      (let ((partial (merge-pathnames "rootfs.tar.partial" directory)))
        (uiop:symbol-call "QL-GUNZIPPER" "GUNZIP" gz partial)
        (rename-file partial tar)))
    tar))

(defun tar-string (octets start end)
  "The NUL-terminated ASCII field of OCTETS in [START, END)."
  (map 'string #'code-char (subseq octets start (or (position 0 octets :start start :end end) end))))

(defun tar-entries (octets)
  "The entries of the tar archive OCTETS (ustar, with pax and GNU long names), a hash table from a
path without its leading \"./\" to (:file . bytes), (:link . target) or (:directory)."
  (let ((entries (make-hash-table :test #'equal)) (long-name nil) (long-link nil))
    (flet ((clean (name)
             (string-right-trim "/" (string-left-trim "./" name))))
      (do ((at 0)) ((or (> (+ at 512) (length octets)) (every #'zerop (subseq octets at (+ at 512)))))
        (let* ((size (parse-integer (string-trim '(#\Space #\Nul) (tar-string octets (+ at 124) (+ at 136)))
                                    :radix 8 :junk-allowed t))
               (type (code-char (aref octets (+ at 156))))
               (prefix (tar-string octets (+ at 345) (+ at 500)))
               (name (or long-name (if (string= prefix "") (tar-string octets at (+ at 100))
                                       (concatenate 'string prefix "/" (tar-string octets at (+ at 100))))))
               (link (or long-link (tar-string octets (+ at 157) (+ at 257))))
               (data (subseq octets (+ at 512) (+ at 512 (or size 0)))))
          (case type
            ((#\x #\g)                   ; pax: "LEN key=value\n" records
             (setq long-name nil long-link nil)
             (when (char= type #\x)
               (let ((text (map 'string #'code-char data)) (p 0))
                 (do () ((>= p (length text)))
                   (let* ((space (position #\Space text :start p))
                          (len (parse-integer text :start p :end space))
                          (record (subseq text (1+ space) (+ p len -1)))
                          (equals (position #\= record)))
                     (cond ((string= (subseq record 0 equals) "path") (setq long-name (subseq record (1+ equals))))
                           ((string= (subseq record 0 equals) "linkpath") (setq long-link (subseq record (1+ equals)))))
                     (setq p (+ p len)))))))     ; they describe the next entry
            (#\L (setq long-name (tar-string data 0 (length data))))
            (#\K (setq long-link (tar-string data 0 (length data))))
            (t (setf (gethash (clean name) entries)
                     (case type
                       ((#\0 #\Nul #\7) (cons :file data))
                       (#\2 (cons :link link))
                       (#\1 (cons :link (concatenate 'string "/" (clean link)))) ; a hard link: the same bytes
                       (#\5 (list :directory))
                       (t (list :other))))
               (setq long-name nil long-link nil)))
          (setq at (+ at 512 (* 512 (ceiling (or size 0) 512)))))))
    entries))

(defun tar-resolve (entries path &optional (depth 0))
  "PATH (absolute, or from the archive's root) as a path of the tar ENTRIES with every symbolic link
along it followed, directories' included (/lib64 -> usr/lib64): its parts, from the root."
  (when (> depth 32) (error "Too many symbolic links resolving ~A." path))
  (fold-left (lambda (parts part)
               (cond ((member part '("" ".") :test #'string=) parts)
                     ((string= part "..") (butlast parts))
                     (t (let* ((candidate (append parts (list part)))
                               (entry (gethash (format nil "~{~A~^/~}" candidate) entries)))
                          (if (eq (car entry) :link)
                              (let ((target (cdr entry)))
                                (tar-resolve entries
                                             (if (and (> (length target) 0) (char= (char target 0) #\/))
                                                 target
                                                 (format nil "~{~A/~}~A" parts target))
                                             (1+ depth)))
                              candidate)))))
             '()
             (uiop:split-string path :separator "/")))

(defun tar-file (entries path)
  "The bytes of the file PATH in the tar ENTRIES, symbolic links followed; NIL when there is none."
  (let ((entry (gethash (format nil "~{~A~^/~}" (tar-resolve entries path)) entries)))
    (and (eq (car entry) :file) (cdr entry))))

(defun rootfs-files (pin paths)
  "The files PATHS of the pinned root file system PIN, links resolved: (path . bytes) for a disk
image, each under the path a program names it by."
  (let ((entries (tar-entries (read-octets-file (rootfs-tarball pin)))))
    (mapcar (lambda (path)
              (cons path (or (tar-file entries path) (error "~A is not in ~A." path (getf pin :url)))))
            paths)))

(defparameter *alpine-test-files*
  '("lib/ld-musl-x86_64.so.1" "bin/busybox" "sbin/apk" "usr/lib/libapk.so.2.14.0"
    "usr/lib/libcrypto.so.3" "usr/lib/libssl.so.3" "usr/lib/libz.so.1")
  "The files of Alpine's root the test puts on its volume: musl's loader (its C library too),
the dynamically linked busybox, and apk with the libraries it links.")

(defun run-in-root (files runs &key (size-mib 64) (memory 1024) prelude)
  "Boots with FILES ((path . bytes)) on a FAT32 volume of SIZE-MIB MiB, mounted at /djos/, and runs
each of RUNS, (directory program argument ...), with /djos as the program's root (D88), after the
forms PRELUDE.  Returns the boot's output and the (program-and-arguments status text) of each run,
status a number or (:signal N).  The output also has the frame pool's use before and after the
runs, the page cache's aside (D93): \"FRAMES before after\"."
  (let ((disk (merge-pathnames (format nil "djos-root-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (djos-disk-image:write-disk-image disk files :size-mib size-mib)
    (unwind-protect
         (let ((output (boot-split
                        `((in-package "DJOS-CL-USER")
                          (djos-system::mount-disks)
                          ,@prelude
                          (defparameter *frames-before* (- (djos-system::pool-frames-used) (djos-system::%page-cache-frames)))
                          (dolist (run ',runs)
                            (destructuring-bind (directory program &rest arguments) run
                              (let* ((status nil)
                                     (text (with-output-to-string (s)
                                             (multiple-value-bind (code signal)
                                                 (djos-system::run-program program :arguments arguments :root "/djos"
                                                                                   :directory directory
                                                                                   :output s :error-output s)
                                               (setq status (or code (list :signal signal)))))))
                                (format t "~&BB ~S ~S ~S~%" (cons program arguments) status text))))
                          ;; orphans are released by threads of their own: a moment for them
                          (sleep 1/2)
                          (format t "~&FRAMES ~D ~D~%" *frames-before* (- (djos-system::pool-frames-used) (djos-system::%page-cache-frames)))
                          (djos-system::unmount))
                        :timeout 600 :memory memory
                        :qemu-arguments (list "-cpu" "max" "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring disk))
                                              "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))))
           (values output (busybox-results output)))
      (ignore-errors (delete-file disk)))))

(defun check-runs (output results expectations)
  "Checks each of EXPECTATIONS, (program-and-arguments status text-or-predicate), against RESULTS,
and that no system call failed."
  (dolist (e expectations)
    (destructuring-bind (arguments status test) e
      (let ((r (assoc arguments results :test #'equal)))
        (is (and r (equal (second r) status)
                 (if (stringp test) (string= (third r) test) (funcall test (third r))))
            "~S: ~S, expected ~S ~S~%~A" arguments r status test
            (subseq output (max 0 (- (length output) 3000)))))))
  (is (not (search ";; system call" output)) "a system call failed")
  (let ((lacks (search "DJOS lacks system call" output)))
    (is (not lacks) "~A" (and lacks (subseq output lacks (min (length output) (+ lacks 200))))))
  (is (search "DJOS: compiled code returned" output)))

(test shared-file-pages
  "Processes share the pages of the files they map and of the programs they run (D93): Ubuntu's
bash, whose loader maps libc and libtinfo from their files, runs three times.  The first run fills the page cache; the second
finds its pages there, writes into its private copies of them (relocations, copy-on-write) and
adds none; rewriting libtinfo, with the same bytes, makes the cache forget it, and the third run
fills it again.  The frame pool's use comes back after each run but for the cache's pages."
  (let ((disk (merge-pathnames (format nil "djos-root-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (djos-disk-image:write-disk-image disk (rootfs-files *ubuntu-rootfs* *ubuntu-test-files*) :size-mib 64)
    (unwind-protect
         (let* ((output
                  (boot-split
                   `((in-package "DJOS-CL-USER")
                     (djos-system::mount-disks)
                     (defun cached-keys ()
                       (let ((keys '()))
                         (when djos-system::%*page-cache*
                           (maphash (lambda (k v) (declare (ignore v)) (push k keys)) djos-system::%*page-cache*))
                         keys))
                     (defun bash (command)
                       (let* ((status nil)
                              (text (with-output-to-string (s)
                                      (setq status (djos-system::run-program "/usr/bin/bash" :arguments (list "-c" command)
                                                                                             :root "/djos" :output s :error-output s)))))
                         (sleep 1/2)
                         (format t "~&RUN ~S ~S ~S CACHE ~D HITS ~D FRAMES ~D TINFO ~:[NIL~;T~]~%"
                                 command status text djos-system::%*page-cache-count* djos-system::%*page-cache-hits*
                                 (djos-system::pool-frames-used)
                                 (find-if (lambda (k) (search "libtinfo" k)) (cached-keys)))))
                     (format t "~&START FRAMES ~D~%" (djos-system::pool-frames-used))
                     (bash "echo one $((6*7))")
                     (bash "echo two $((6*7))")
                     (format t "~&KEYS ~S~%" (cached-keys))
                     (let* ((path (find-if (lambda (k) (search "libtinfo" k)) (cached-keys)))
                            (bytes (with-open-file (s path :element-type '(unsigned-byte 8))
                                     (let ((b (make-array (file-length s) :element-type '(unsigned-byte 8))))
                                       (read-sequence b s) b))))
                       (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
                         (write-sequence bytes s))
                       (format t "~&REWROTE ~A ~D~%" path (length bytes)))
                     (bash "echo three $((6*7))")
                     (djos-system::unmount))
                   :timeout 600 :memory 1024
                   :qemu-arguments (list "-cpu" "max" "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring disk))
                                         "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on")))
                (runs (let ((all '()) (at 0))
                        (do () (nil)
                          (let ((p (search "RUN \"" output :start2 at)))
                            (unless p (return (nreverse all)))
                            (let ((line (subseq output p (position #\Newline output :start (search " TINFO " output :start2 p)))))
                              (push (read-from-string (format nil "(~A)" (substitute #\Space #\: line))) all))
                            (setq at (1+ p)))))))
           (format t "~&~{~S~%~}" runs)
           (format t "~&~A~%" (let ((k (search "KEYS" output))) (and k (subseq output k (position #\Newline output :start k)))))
           (is (= 3 (length runs)) "~A" (subseq output (max 0 (- (length output) 3000))))
           (when (= 3 (length runs))
             (destructuring-bind (one two three) runs
               ;; (RUN command status text CACHE n HITS n FRAMES n TINFO t-or-nil)
               (flet ((field (run name)
                        (second (member name run :test (lambda (a b) (and (symbolp b) (string= a (symbol-name b))))))))
                 (is (equal (list (third one) (fourth one)) (list 0 (format nil "one 42~%"))))
                 (is (equal (list (third two) (fourth two)) (list 0 (format nil "two 42~%"))))
                 (is (equal (list (third three) (fourth three)) (list 0 (format nil "three 42~%"))))
                 (is (> (field one "CACHE") 50) "the first run cached ~D pages" (field one "CACHE"))
                 (is (<= (field two "CACHE") (field one "CACHE")) "the second run added pages: ~D, ~D" (field one "CACHE") (field two "CACHE"))
                 (is (> (- (field two "HITS") (field one "HITS")) 50) "the second run's hits: ~D" (- (field two "HITS") (field one "HITS")))
                 (is (eq (field two "TINFO") 't))
                 (is (search "REWROTE" output))
                 (is (eq (field three "TINFO") 't) "the third run maps libtinfo again")
                 (is (< (- (field three "HITS") (field two "HITS")) (- (field two "HITS") (field one "HITS")))
                     "the third run filled libtinfo's pages again: hits ~D, then ~D"
                     (- (field two "HITS") (field one "HITS")) (- (field three "HITS") (field two "HITS")))
                 (is (<= (abs (- (- (field two "FRAMES") (field two "CACHE")) (- (field one "FRAMES") (field one "CACHE")))) 64)
                     "the pool's use, the cache's pages aside: ~D then ~D"
                     (- (field one "FRAMES") (field one "CACHE")) (- (field two "FRAMES") (field two "CACHE"))))))
           ;; the ELF loader's own segments too: the program and its interpreter
           (let ((keys (let ((k (search "KEYS" output))) (and k (subseq output k (position #\Newline output :start k))))))
             (is (and keys (search "usr/bin/bash" keys) (search "ld-linux-x86-64.so.2" keys)) "~A" keys))
           (is (not (search "DJOS lacks system call" output))))
      (ignore-errors (delete-file disk)))))

(test dynamic-programs
  "Programs of a distribution run from a volume that is their root (D88, STRATEGY.md M11 step 7):
Alpine's busybox (ET_DYN, PT_INTERP /lib/ld-musl-x86_64.so.1) and apk, whose libraries musl's
loader maps from their files; the loader run as the program, loading busybox itself."
  (let* ((files (rootfs-files *alpine-rootfs* *alpine-test-files*))
         (greeting (format nil "hello from the host~%")))
    (multiple-value-bind (output results)
        (run-in-root (cons (cons "etc/greeting.txt" (map 'vector #'char-code greeting)) files)
                     '(("/" "/bin/busybox" "echo" "hello from alpine")
                       ("/" "/bin/busybox" "cat" "/etc/greeting.txt")
                       ("/" "/bin/busybox" "ls" "/usr/lib")
                       ("/usr/lib" "/bin/busybox" "pwd")
                       ("/" "/bin/busybox" "readlink" "/proc/self/exe")
                       ("/usr" "/bin/busybox" "sha256sum" "lib/libz.so.1")
                       ("/" "/sbin/apk" "--version")
                       ("/" "/lib/ld-musl-x86_64.so.1" "/bin/busybox" "echo" "through the loader")))
      (check-runs output results
                  `((("/bin/busybox" "echo" "hello from alpine") 0 ,(format nil "hello from alpine~%"))
                    (("/bin/busybox" "cat" "/etc/greeting.txt") 0 ,greeting)
                    (("/bin/busybox" "ls" "/usr/lib") 0
                     ,(format nil "libapk.so.2.14.0~%libcrypto.so.3~%libssl.so.3~%libz.so.1~%"))
                    (("/bin/busybox" "pwd") 0 ,(format nil "/usr/lib~%"))
                    (("/bin/busybox" "readlink" "/proc/self/exe") 0 ,(format nil "/bin/busybox~%"))
                    (("/bin/busybox" "sha256sum" "lib/libz.so.1") 0
                     ,(format nil "~A  lib/libz.so.1~%" (sha256-hex (cdr (assoc "usr/lib/libz.so.1" files :test #'string=)))))
                    (("/sbin/apk" "--version") 0 ,(lambda (text) (eql 0 (search "apk-tools 2.14" text))))
                    (("/lib/ld-musl-x86_64.so.1" "/bin/busybox" "echo" "through the loader") 0
                     ,(format nil "through the loader~%")))))))

(defparameter *ubuntu-test-files*
  '("lib64/ld-linux-x86-64.so.2" "usr/bin/ls" "usr/bin/cat" "usr/bin/readlink" "usr/bin/wc" "usr/bin/bash"
    "usr/lib/x86_64-linux-gnu/libc.so.6" "usr/lib/x86_64-linux-gnu/libselinux.so.1"
    "usr/lib/x86_64-linux-gnu/libpcre2-8.so.0" "usr/lib/x86_64-linux-gnu/libtinfo.so.6")
  "The files of Ubuntu's root the test puts on its volume: glibc's loader (found through the
/lib64 link) and C library, coreutils, bash, and the libraries ls and bash link.")

(test glibc-programs
  "glibc programs of a distribution run from a volume that is their root (D88, STRATEGY.md M11 step
7): Ubuntu's coreutils and bash through ld-linux-x86-64.so.2, which finds libc, libselinux,
libpcre2-8 and libtinfo in its default directories; the loader run as the program."
  (let* ((files (rootfs-files *ubuntu-rootfs* *ubuntu-test-files*))
         (greeting (format nil "hello from the host~%")))
    (multiple-value-bind (output results)
        (run-in-root (cons (cons "etc/greeting.txt" (map 'vector #'char-code greeting)) files)
                     '(("/" "/usr/bin/cat" "/etc/greeting.txt")
                       ("/" "/usr/bin/ls" "/usr/lib/x86_64-linux-gnu")
                       ("/" "/usr/bin/readlink" "/proc/self/exe")
                       ("/etc" "/usr/bin/wc" "-c" "greeting.txt")
                       ("/usr" "/usr/bin/bash" "-c" "echo $((6*7)) in $PWD")
                       ("/" "/lib64/ld-linux-x86-64.so.2" "/usr/bin/cat" "/etc/greeting.txt")))
      (check-runs output results
                  `((("/usr/bin/cat" "/etc/greeting.txt") 0 ,greeting)
                    (("/usr/bin/ls" "/usr/lib/x86_64-linux-gnu") 0
                     ,(format nil "libc.so.6~%libpcre2-8.so.0~%libselinux.so.1~%libtinfo.so.6~%"))
                    (("/usr/bin/readlink" "/proc/self/exe") 0 ,(format nil "/usr/bin/readlink~%"))
                    (("/usr/bin/wc" "-c" "greeting.txt") 0 ,(format nil "~D greeting.txt~%" (length greeting)))
                    (("/usr/bin/bash" "-c" "echo $((6*7)) in $PWD") 0 ,(format nil "42 in /usr~%"))
                    (("/lib64/ld-linux-x86-64.so.2" "/usr/bin/cat" "/etc/greeting.txt") 0 ,greeting))))))

;;; Processes (D89, STRATEGY.md M11 step 8): busybox sh runs a script with pipelines, redirections,
;;; subshells, command substitution, background jobs and wait.  The pinned static busybox stands in
;;; for every command, under the names the shell looks for on its PATH.

(defparameter *shell-script*
  "echo start
echo 'one two three' | wc -w
printf 'c\\nb\\na\\n' | sort | head -n 2
echo redirected > /work/out.txt
cat /work/out.txt
echo appended >> /work/out.txt
wc -l < /work/out.txt
(cd /work && echo \"subshell in $(pwd)\")
pwd
x=$(echo captured | tr a-z A-Z); echo \"$x\"
(echo bg1; echo bg2) > /work/bg.txt &
sleep 0 &
wait
cat /work/bg.txt
echo hidden > /dev/null
false || echo 'false failed'
sh -c 'exit 3'; echo \"status $?\"
cat /work/missing.txt 2> /dev/null || echo 'cat failed quietly'
echo done
"
  "The script CLC-QEMU shell-scripts runs; *SHELL-SCRIPT-OUTPUT* is what it writes.")

(defparameter *shell-script-output*
  (format nil "start~%3~%a~%b~%redirected~%2~%subshell in /work~%/~%CAPTURED~%bg1~%bg2~%false failed~%status 3~%cat failed quietly~%done~%"))

(test shell-scripts
  "busybox sh runs a script with pipelines, redirections, subshells, command substitution,
background jobs and wait (D89, STRATEGY.md M11 step 8): fork with copy-on-write address spaces,
execve, wait4, pipes, close-on-exec and /dev/null; its output is the script's, and the frame pool
is back where it was once every process is released."
  (let* ((busybox (busybox-octets))
         (files (append (mapcar (lambda (name) (cons (format nil "bin/~A" name) busybox))
                                '("sh" "cat" "wc" "sort" "head" "tr" "sleep"))
                        (list (cons "test.sh" (map 'vector #'char-code *shell-script*))
                              (cons "work/keep.txt" (map 'vector #'char-code "kept"))))))
    (multiple-value-bind (output results)
        (run-in-root files '(("/" "/bin/sh" "/test.sh")))
      (check-runs output results `((("/bin/sh" "/test.sh") 0 ,*shell-script-output*)))
      (let* ((at (search "FRAMES " output))
             (numbers (and at (with-input-from-string (in output :start (+ at 7)) (list (read in) (read in))))))
        (is (and numbers (= (first numbers) (second numbers)))
            "the frame pool: ~S before the runs and after" numbers)))))

;;; Files by range (D90, STRATEGY.md M11 step 9): a descriptor refers to an open file, one per path,
;;; and reads and writes the volume by range, so a program reads a file larger than the heap, and
;;; descriptors on one file, in one process or several, see each other's writes.

(defparameter *large-file-bytes* (* 300 1024 1024)
  "The length of the file CLC-QEMU large-files reads: more than the whole arena of a 512 MiB boot,
which starts at ARENA_BASE (256 MiB) and ends below the top of memory; the test checks it against
the arena the boot reports.")

(defun large-file-octets (n)
  "N bytes of a pattern that differs from sector to sector."
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v)
      (declare (type fixnum i))
      (setf (aref v i) (logand #xFF (+ (* i 7) (ash i -9) (ash i -18)))))))

(defun md5-hex (octets)
  "The MD5 of OCTETS as 32 lower-case hex digits (SBCL's sb-md5)."
  (require :sb-md5)
  (format nil "~(~{~2,'0X~}~)" (coerce (funcall (intern "MD5SUM-SEQUENCE" "SB-MD5") octets) 'list)))

(defparameter *open-file-script*
  "echo one >> /work/log
(echo two >> /work/log)
sh -c 'echo three >> /work/log'
exec 3< /work/log
echo four >> /work/log
cat <&3
exec 3<&-
exec 4> /work/two 5>> /work/two
echo aaaa >&4
echo bb >&5
echo c >&4
exec 4>&- 5>&-
cat /work/two
truncate -s 3 /work/two
cat /work/two; echo
printf x | dd of=/work/gap bs=1 seek=1000 2> /dev/null
wc -c < /work/gap
tr -d '\\000' < /work/gap; echo
"
  "Appends from three processes, a descriptor opened before a write that reads it, two descriptors
writing one file (one at a position, one appending), truncate, and a write past the end.")

(defparameter *open-file-script-output*
  (format nil "one~%two~%three~%four~%aaaa~%c~%~%aaa~%1001~%x~%"))

(test large-files
  "Files by range (D90, STRATEGY.md M11 step 9): busybox reads a file on the FAT32 volume that is
larger than the boot's whole arena, and md5sum and wc -c agree with the host; a shell script's
processes share open files: O_APPEND from three processes, a reader sees a later write, two
descriptors on one file, truncate and a gap that reads as zeros."
  (let* ((busybox (busybox-octets))
         (big (large-file-octets *large-file-bytes*))
         (md5 (md5-hex big))
         (files (append (mapcar (lambda (name) (cons (format nil "bin/~A" name) busybox))
                                '("sh" "cat" "md5sum" "wc" "dd" "tr" "truncate"))
                        (list (cons "test.sh" (map 'vector #'char-code *open-file-script*))
                              (cons "work/big.bin" big)))))
    (multiple-value-bind (output results)
        (run-in-root files '(("/" "/bin/md5sum" "/work/big.bin")
                             ("/" "/bin/wc" "-c" "/work/big.bin")
                             ("/" "/bin/sh" "/test.sh"))
                     :size-mib 400 :memory 512
                     ;; the arena's size: 32 U, U the nursery's (GC state block +8)
                     :prelude '((let ((u (+ (djos-system::%mem-ref32 (+ (djos-system::%static-base) 136))
                                            (ash (djos-system::%mem-ref32 (+ (djos-system::%static-base) 140)) 32))))
                                  (format t "~&ARENA ~D~%" (* 32 u)))))
      (check-runs output results
                  `((("/bin/md5sum" "/work/big.bin") 0 ,(format nil "~A  /work/big.bin~%" md5))
                    (("/bin/wc" "-c" "/work/big.bin") 0 ,(format nil "~D /work/big.bin~%" *large-file-bytes*))
                    (("/bin/sh" "/test.sh") 0 ,*open-file-script-output*)))
      (let* ((at (search "ARENA " output))
             (arena (and at (parse-integer output :start (+ at 6) :junk-allowed t))))
        (is (and arena (> *large-file-bytes* arena))
            "the file (~D bytes) is not larger than the arena (~S bytes)" *large-file-bytes* arena)
        (format t "~&large-files: arena ~S bytes, file ~D bytes~%" arena *large-file-bytes*)))))

;;; ---- the kernel lock's contention (D117; STRATEGY.md section 11)

(defun kernel-lock-figures (output)
  "The lines KLC NAME ACQUIRED CONTENDED WAIT-CYCLES GC-WAIT-CYCLES ELAPSED-CYCLES COLLECTIONS
HELD-CYCLES SHOOTDOWN-CYCLES SHOOTDOWNS of OUTPUT, each as a list."
  (let ((figures '()) (start 0))
    (do ((p (search "KLC " output :start2 start) (search "KLC " output :start2 start)))
        ((null p) (nreverse figures))
      (let ((end (or (position #\Newline output :start p) (length output))))
        (with-standard-io-syntax
          (let ((*read-eval* nil))
            (push (ignore-errors (read-from-string (format nil "(~A)" (subseq output (+ p 4) end)))) figures)))
        (setq start end)))))

(test kernel-lock-contention
  "How much the kernel lock is contended (D117), and that a TLB shootdown does not wait longer than
its answers take: four threads on four CPUs run each workload at once,
and the kernel's counters (interrupt fields :KLOCK-ACQUIRED, :KLOCK-CONTENDED, :KLOCK-WAIT-CYCLES)
give the acquisitions, the ones that waited and the TSC cycles spent waiting, against the elapsed
cycles of all four CPUs.  Workloads: small objects (conses, small vectors, floats: chunk refills and
collections), large vectors (each one under the lock), memory regions made and destroyed (page
tables, the frame pool, shootdowns), and busybox processes (fork and exec in sh, sha256sum of a
100 KB file: address spaces, page faults and copies to ring 3)."
  (let* ((busybox (busybox-octets))
         (fat (merge-pathnames (format nil "djos-klc-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (djos-disk-image:write-disk-image
     fat (list (cons "BIG.BIN" (fat-test-pattern 100000)) (cons "bin/busybox" busybox)) :size-mib 64)
    (unwind-protect
         (let* ((output
                  (boot-split
                   '((in-package "DJOS-CL-USER")
                     (djos-system::mount-disks)
                     (defun klc-field (offset) (djos-system::%interrupt-field offset))
                     (defun klc-measure (name work)
                       ;; WORK runs on four threads at once; its results must all be T
                       (let ((acquired (klc-field 672)) (contended (klc-field 680)) (waited (klc-field 688))
                             (gc-waited (klc-field 696)) (gcs (djos-system::%gc-count))
                             (held (klc-field 704)) (shot (klc-field 720)) (shootdowns (klc-field 304))
                             (start (djos-system::%read-tsc)))
                         (let ((results (mapcar #'djos-system::join-thread
                                                (mapcar (lambda (k) (djos-system::make-thread (lambda () (funcall work k))))
                                                        '(0 1 2 3)))))
                           ;; %READ-TSC is the TSC / 4: the cycles of four CPUs are 16 times its change
                           (format t "~&KLC ~A ~D ~D ~D ~D ~D ~D ~D ~D ~D~%~A-OK ~S~%"
                                   name (- (klc-field 672) acquired) (- (klc-field 680) contended)
                                   (- (klc-field 688) waited) (- (klc-field 696) gc-waited)
                                   (* 16 (- (djos-system::%read-tsc) start)) (- (djos-system::%gc-count) gcs)
                                   (- (klc-field 704) held) (- (klc-field 720) shot) (- (klc-field 304) shootdowns)
                                   name (every (lambda (r) (eq r t)) results)))))
                     (defun klc-busybox (&rest arguments)
                       (let ((text (with-output-to-string (s)
                                     (djos-system::run-program "/djos/bin/busybox" :arguments arguments
                                                               :output s :error-output s))))
                         text))
                     (klc-measure "SMALL"
                                  (lambda (k)
                                    (let ((total 0))
                                      (dotimes (round 40)
                                        (let ((items '()))
                                          (dotimes (j 4000) (push (list j (make-array 3 :initial-element k) (* 1d0 j)) items))
                                          (dolist (item items) (incf total (first item)))))
                                      (= total (* 40 (/ (* 3999 4000) 2))))))
                     (klc-measure "LARGE"
                                  (lambda (k)
                                    (let ((ok t))
                                      (dotimes (i 3000 ok)
                                        (let ((v (make-array 10000 :initial-element k)))
                                          (unless (eql (svref v 9999) k) (setq ok nil)))))))
                     (klc-measure "REGIONS"
                                  (lambda (k)
                                    (declare (ignore k))
                                    (let ((ok t))
                                      (dotimes (i 300 ok)
                                        (let ((r (djos-system::make-memory-region 65536)))
                                          (setf (djos-system::memory-region-ref8 r 65535) 7)
                                          (unless (eql (djos-system::memory-region-ref8 r 65535) 7) (setq ok nil))
                                          (djos-system::destroy-memory-region r))))))
                     (klc-measure "PROCESSES"
                                  (lambda (k)
                                    (declare (ignore k))
                                    (and (search "20" (klc-busybox "sh" "-c"
                                                                   "i=0; while [ $i -lt 20 ]; do /djos/bin/busybox true; i=$((i+1)); done; echo $i"))
                                         (let ((ok t))
                                           (dotimes (i 5 ok)
                                             (unless (search "big.bin" (klc-busybox "sha256sum" "/djos/big.bin")) (setq ok nil))))
                                         t)))
                     (djos-system::unmount))
                   :timeout 900 :memory 1024
                   :qemu-arguments (list "-smp" "4" "-cpu" "max"
                                         "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring fat))
                                         "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on")))
                (figures (kernel-lock-figures output)))
           (dolist (name '("SMALL" "LARGE" "REGIONS" "PROCESSES"))
             (is (search (format nil "~A-OK T" name) output) "~A failed:~%~A" name output))
           (is (eql 4 (length figures)) "~A" output)
           (format t "~&kernel-lock-contention (cycles of four CPUs):~%")
           (dolist (f figures)
             (when f
               (destructuring-bind (name acquired contended waited gc-waited elapsed collections
                                    held shot shootdowns)
                   f
                 (is (<= 0 contended acquired) "~S" f)
                 (is (<= 0 gc-waited waited) "~S" f)
                 ;; D117: a shootdown returns once every CPU has answered; it used to wait out 20000
                 ;; pauses (over a million cycles) every time
                 (let ((each (if (plusp shootdowns) (round shot shootdowns) 0)))
                   (is (< each 1000000) "~A: shootdowns of ~D cycles each" name each))
                 (format t "~&  ~10A ~8D acquisitions, ~7D waited (~5,1F%); time waiting ~5,2F% of ~
                            the CPUs', ~5,2F% outside collections (~D collections)~%~
                            ~13Theld ~5,2F% of one CPU's time, shootdowns ~5,2F% (~D, ~D cycles each)~%"
                         name acquired contended
                         (if (plusp acquired) (* 100 (/ contended acquired)) 0)
                         (if (plusp elapsed) (* 100 (/ waited elapsed)) 0)
                         (if (plusp elapsed) (* 100 (/ (- waited gc-waited) elapsed)) 0)
                         collections
                         (if (plusp elapsed) (* 400 (/ held elapsed)) 0)
                         (if (plusp elapsed) (* 400 (/ shot elapsed)) 0)
                         shootdowns (if (plusp shootdowns) (round shot shootdowns) 0))))))
      (ignore-errors (delete-file fat)))))

;;; ---- D90's PCID path under Hyper-V (test-hyperv-pcid.ps1; STRATEGY.md section 11 item 5)

(defparameter *hyperv-pcid-script*
  "(cold-boot)
(load-warm-modules)
(defun pcid-run (program &rest arguments)
  (let* ((status nil)
         (text (with-output-to-string (s)
                 (setq status (djos-system::run-program program :arguments arguments :output s :error-output s)))))
    (values text status)))
(handler-case
    (progn
      (format t \"~&CHECK PCID ~S ~S~%\" (logbitp 17 (djos-system::%cpuid 1 0 2)) (logbitp 17 (djos-system::%cr4)))
      (format t \"~&CHECK CPUS ~D~%\" (count-if (lambda (c) (getf c :online)) (djos-system::machine-cpus)))
      (format t \"~&CHECK ROOM ~D~%\"
              (floor (- (djos-system::%interrupt-field (djos-constants:interrupt-offset :heap-limit))
                        (djos-system::%interrupt-field (djos-constants:interrupt-offset :heap-next)))
                     (* 4 1024 1024)))
      ;; the memory layout: boot heap, DMA pool, thread 0's guard, frame pool, high regions, arena
      (let ((sb (djos-system::%static-base)))
        (flet ((i (k) (djos-system::%interrupt-field (djos-constants:interrupt-offset k)))
               (c (k) (djos-system::%word (+ sb 4096 (djos-constants:console-offset k))))
               (g (gen field) (djos-system::%word (+ sb 256 (* 64 gen) field))))
          (format t \"~&CHECK LAYOUT heap-next ~X heap-limit ~X dma ~X-~X guard ~X frames ~X-~X high ~D~%\"
                  (i :heap-next) (i :heap-limit) (c :dma-base) (c :dma-limit) (c :guard)
                  (i :frame-next) (i :frame-limit) (i :high-count))
          (format t \"~&CHECK ARENA ~{~X~^ ~}~%\" (list (g 0 0) (g 0 8) (g 4 0) (g 4 8) (g 4 16) (g 4 24)))
          (dotimes (k (i :high-count))
            (let ((at (+ (djos-system::%interrupt-state) (djos-constants:interrupt-offset :high-regions) (* 32 k))))
              (format t \"~&CHECK REGION ~X ~X ~X~%\"
                      (djos-system::%word at) (djos-system::%word (+ at 8)) (djos-system::%word (+ at 24)))))))
      (let ((busybox (map '(vector (unsigned-byte 8)) #'char-code (djos-system::%file-bytes \"/extra/busybox\"))))
        (dolist (name '(\"sh\" \"cat\" \"wc\" \"sort\" \"head\" \"tr\" \"sleep\" \"true\" \"sha256sum\"))
          (djos-system::%write-file-bytes (format nil \"/bin/~A\" name) busybox)))
      (djos-system::%write-file-bytes \"/bin/cost\" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::%file-bytes \"/extra/cost\")))
      (djos-system::%write-file-bytes \"/work/big.bin\" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::%file-bytes \"/extra/big.bin\")))
      (djos-system::%write-file-bytes \"/work/keep.txt\" (map '(vector (unsigned-byte 8)) #'char-code \"kept\"))
      (format t \"~&CHECK COST-STATUS ~S~%\" (djos-system::run-program \"/bin/cost\"))
      (let ((frames (- (djos-system::pool-frames-used) (djos-system::%page-cache-frames)))
            (expected (djos-system::%file-bytes \"/extra/expected.txt\"))
            (sum (string-right-trim '(#\\Newline) (djos-system::%file-bytes \"/extra/big.sha\"))))
        ;; fork, copy-on-write, execve and wait4, one process after another, more address spaces
        ;; than a CPU has PCID slots
        (dotimes (k 6)
          (multiple-value-bind (text status) (pcid-run \"/bin/sh\" \"/extra/test.sh\")
            (format t \"~&CHECK SCRIPT ~D ~:[BAD~;OK~] ~S~%\" k (and (eql status 0) (string= text expected))
                    (if (string= text expected) status text))))
        ;; four processes at once, started without waiting (the boot heap of this disk has room
        ;; for about ten thread areas): PCIDs on every CPU, shootdowns between them
        (flet ((together (arguments test)
                 (let* ((streams (list (make-string-output-stream) (make-string-output-stream)
                                       (make-string-output-stream) (make-string-output-stream)))
                        (processes (mapcar (lambda (s)
                                             (djos-system::run-program (first arguments) :arguments (rest arguments)
                                                                       :output s :error-output s :wait nil))
                                           streams)))
                   (mapcar (lambda (p s)
                             (let ((status (djos-system::process-exit-code (djos-system::process-wait p))) (text (get-output-stream-string s)))
                               (or (and (eql status 0) (funcall test text)) (list status text))))
                           processes streams))))
          (let ((results '()))
            (dotimes (round 4)
              (push (together '(\"/bin/sh\" \"-c\" \"i=0; while [ $i -lt 20 ]; do /bin/true; i=$((i+1)); done; echo $i\")
                              (lambda (text) (search \"20\" text)))
                    results)
              (push (together (list \"/bin/sha256sum\" \"/work/big.bin\") (lambda (text) (search sum text))) results))
            (format t \"~&CHECK PARALLEL ~S~%\"
                    (if (every (lambda (r) (every (lambda (x) (not (consp x))) r)) results)
                        '(t t t t)
                        (reverse results)))))
        (sleep 1/2)
        (format t \"~&CHECK FRAMES ~D ~D~%\" frames (- (djos-system::pool-frames-used) (djos-system::%page-cache-frames))))
      (format t \"~&CHECK SHOOTDOWNS ~D ~D~%\" (djos-system::%interrupt-field 304) (djos-system::%interrupt-field 720))
      (format t \"~&CHECK DONE~%\"))
  (serious-condition (e) (format t \"~&CHECK ERROR ~A~%\" e)))
"
  "The script of the Hyper-V PCID disk: whether CPUID offers PCID and CR4.PCIDE is on, the
system-call cost program, busybox sh running *SHELL-SCRIPT* six times, then four threads starting
processes at once (a loop of 20 `true`, sha256sum of 100 KB), and the frame pool before and after.")

(defun build-hyperv-pcid-disk! (directory)
  "Writes DIRECTORY/djos-hyperv-pcid.{img,vhdx}, a genesis disk that runs *HYPERV-PCID-SCRIPT* and
ends the boot (test-hyperv-pcid.ps1)."
  (let ((big (fat-test-pattern 100000)))
    (build-genesis-disk! directory :name "djos-hyperv-pcid" :selfhost *hyperv-pcid-script*
                         :extra-files (list (cons "/extra/busybox" (busybox-octets))
                                            (cons "/extra/cost" (cost-elf))
                                            (cons "/extra/test.sh" (map 'vector #'char-code *shell-script*))
                                            (cons "/extra/expected.txt" (map 'vector #'char-code *shell-script-output*))
                                            (cons "/extra/big.bin" big)
                                            (cons "/extra/big.sha" (map 'vector #'char-code (sha256-hex big)))))))

;;; ---- NT drivers (M10, WINDRV.md): N0, the PE loader (D119)

(defparameter *nt-test-imports*
  '(("DbgPrint" :iat-dbgprint) ("RtlInitUnicodeString" :iat-rtlinit) ("KeGetCurrentIrql" :iat-irql))
  "The ntoskrnl.exe imports of the N0 test driver.")

(defun nt-test-driver (&key (imports *nt-test-imports*) (image-base #x140000000))
  "A PE32+ driver (subsystem NATIVE) assembled with LAP, and the RVAs of its labels (an alist).
Sections: .text (DriverEntry, Unload), .rdata (a message, a UTF-16 string), .data (a pointer to
the message, which needs a DIR64 base relocation, a UNICODE_STRING, the IRQL and a flag), .idata
(LAP's import tables for IMPORTS from ntoskrnl.exe) and .reloc.  DriverEntry prints the message
with DbgPrint, makes the UNICODE_STRING with RtlInitUnicodeString, stores KeGetCurrentIrql's
value, sets the flag when the relocated pointer is the message's address, sets DriverUnload in the
DRIVER_OBJECT and returns STATUS_SUCCESS."
  (flet ((program (message-address)
           `((:label :driver-entry)
             (sub :rsp 40)
             (mov (@ (+ :rsp 48)) :rcx)
             (lea :rcx (@ :message))
             (call (@ :iat-dbgprint))
             (lea :rcx (@ :unicode))
             (lea :rdx (@ :wide))
             (call (@ :iat-rtlinit))
             (call (@ :iat-irql))
             (mov (@ :irql) :al)
             (mov :rax (@ :message-pointer))
             (lea :rdx (@ :message))
             (cmp :rax :rdx)
             (jne :relocation-wrong)
             (mov :qword (@ :relocated) 1)
             (:label :relocation-wrong)
             (mov :rcx (@ (+ :rsp 48)))
             (lea :rax (@ :unload))
             (mov (@ (+ :rcx #x68)) :rax)
             (xor :eax :eax)
             (add :rsp 40)
             (ret)
             (:label :unload)
             (ret)
             (:align 4096)
             (:label :rdata)
             (:data :asciz :message "DjosTest: DriverEntry")
             (:align 2)
             (:label :wide)
             (:data :word ,@(map 'list #'char-code "Hello") 0)
             (:align 4096)
             (:label :data)
             (:label :message-pointer)
             (:data :qword ,message-address)
             (:label :unicode)
             (:data :qword 0 0)
             (:label :irql)
             (:data :qword #xFF)
             (:label :relocated)
             (:data :qword 0))))
    (let* ((lap-imports (list (list :dll "ntoskrnl.exe" :functions imports)))
           (idata-rva #x4000)
           (reloc-rva #x5000))
      (multiple-value-bind (idata symbols directories) (lap::build-import-section lap-imports idata-rva)
        (let* ((externs (mapcar (lambda (s) (cons (car s) (+ image-base (cdr s)))) symbols))
               (origin (+ image-base #x1000))
               (labels (nth-value 1 (lap:assemble (program 0) :origin origin :externs externs)))
               (rva (lambda (label) (- (cdr (assoc label labels)) image-base))))
          (multiple-value-bind (bytes labels)
              (lap:assemble (program (cdr (assoc :message labels))) :origin origin :externs externs)
            (assert (= (funcall rva :rdata) #x2000))
            (assert (= (funcall rva :data) #x3000))
            (assert (< (length bytes) (- idata-rva #x1000)))
            (let* ((pointer (funcall rva :message-pointer))
                   (reloc (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0))
                   (file (merge-pathnames (format nil "djos-nt-~D.sys" (random 1000000 (make-random-state t)))
                                          (uiop:temporary-directory))))
              ;; one block: page #x3000, a DIR64 entry, an ABSOLUTE one to pad it to 4 bytes
              (lap::put-little-endian! reloc 0 (logand pointer (lognot #xFFF)) 4)
              (lap::put-little-endian! reloc 4 12 4)
              (lap::put-little-endian! reloc 8 (logior (ash 10 12) (logand pointer #xFFF)) 2)
              (with-open-file (s file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
                (lap::write-pe-image
                 s (list (lap::make-pe-section ".text" #x1000 (subseq bytes 0 #x1000) #x60000020)
                         (lap::make-pe-section ".rdata" #x2000 (subseq bytes #x1000 #x2000) #x40000040)
                         (lap::make-pe-section ".data" #x3000 (subseq bytes #x2000) #xC0000040)
                         (lap::make-pe-section ".idata" idata-rva idata #xC0000040)
                         (lap::make-pe-section ".reloc" reloc-rva reloc #x42000040))
                 (funcall rva :driver-entry) image-base :native
                 (list (cons 1 (getf directories :import-directory))
                       (cons 12 (getf directories :iat))
                       (cons 5 (list reloc-rva 12)))))
              (multiple-value-prog1 (values (read-octets-file file)
                             (mapcar (lambda (entry) (cons (car entry) (- (cdr entry) image-base))) labels))
                (delete-file file)))))))))

(test nt-driver-entry
  "N0 of M10 (D119, WINDRV.md 12.1): the PE loader lays a driver out in a memory region, applies its
DIR64 base relocation, binds its ntoskrnl.exe imports to the personality's stubs and protects each
section (.text read and execute, .rdata read, .data read and write); its DriverEntry, called with
a DRIVER_OBJECT and a registry path, prints with DbgPrint, makes a UNICODE_STRING, reads the IRQL,
sees its relocated pointer and sets DriverUnload.  .text cannot be written.  A driver importing
what the personality lacks is refused, naming it, and leaves no region behind."
  (multiple-value-bind (driver labels) (nt-test-driver)
    (let* ((missing (nt-test-driver :imports (append *nt-test-imports* '(("NoSuchExport" :iat-none)))))
           (rva (lambda (label) (cdr (assoc label labels))))
           (output
             (boot-split
              `((in-package "DJOS-CL-USER")
                (djos-system::load-warm-modules :verbose nil)
                (flet ((octets (name) (map '(vector (unsigned-byte 8)) #'char-code (djos-system::%file-bytes name))))
                  (let ((image (djos-system::nt-load-image (octets "/extra/test.sys") :name "DjosTest")))
                    (format t "~&NT-PROTECTION ~S~%"
                            (mapcar (lambda (rva) (djos-system::nt-image-protection image rva))
                                    '(0 #x1000 #x2000 #x3000 #x4000 #x5000)))
                    (multiple-value-bind (status object) (djos-system::nt-start-driver image)
                      (let ((base (djos-system::nt-image-base image)))
                        (format t "~&NT-STATUS ~X~%" status)
                        (format t "~&NT-MESSAGES ~S~%" (djos-system::nt-debug-messages))
                        (format t "~&NT-UNICODE ~D ~D ~S~%"
                                (djos-system::%mem-ref16 (+ base ,(funcall rva :unicode)))
                                (djos-system::%mem-ref16 (+ base ,(+ 2 (funcall rva :unicode))))
                                (= (djos-system::%word (+ base ,(+ 8 (funcall rva :unicode)))) (+ base ,(funcall rva :wide))))
                        (format t "~&NT-IRQL ~D~%" (djos-system::%mem-ref8 (+ base ,(funcall rva :irql))))
                        (format t "~&NT-RELOCATED ~D~%" (djos-system::%word (+ base ,(funcall rva :relocated))))
                        (format t "~&NT-UNLOAD ~S~%" (= (djos-system::%word (+ object #x68)) (+ base ,(funcall rva :unload))))
                        (format t "~&NT-DISPATCH ~X~%"
                                (djos-system::nt-call (djos-system::%word (+ object #x70)) 0 0))))
                    (format t "~&NT-TEXT-WRITE ~S~%"
                            (handler-case (progn (setf (djos-system::memory-region-ref8 (djos-system::nt-image-region image) #x1000) 0)
                                                 :written)
                              (djos-system::memory-fault-error () :fault))))
                  (let ((regions (length (djos-system::memory-regions))))
                    (format t "~&NT-MISSING ~A~%"
                            (handler-case (progn (djos-system::nt-load-image (octets "/extra/missing.sys") :name "Missing") :loaded)
                              (djos-system::nt-load-error (e) (princ-to-string e))))
                    (format t "~&NT-REGIONS ~D ~D~%" regions (length (djos-system::memory-regions))))))
              :extra-files (list (cons "/extra/test.sys" driver) (cons "/extra/missing.sys" missing))
              :timeout 300)))
      (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
        (has "NT-PROTECTION (:READ :READ-EXECUTE :READ :READ-WRITE :READ-WRITE :READ)")
        (has "NT-STATUS 0")
        (has "NT-MESSAGES (\"DjosTest: DriverEntry\")")
        (has "NT-UNICODE 10 12 T")
        (has "NT-IRQL 0")
        (has "NT-RELOCATED 1")
        (has "NT-UNLOAD T")
        (has "NT-DISPATCH C0000010")
        (has "NT-TEXT-WRITE :FAULT")
        (has "NT-MISSING Cannot load the driver Missing: missing import ntoskrnl.exe!NoSuchExport")
        (let ((p (search "NT-REGIONS " output)))
          (is (and p (with-input-from-string (in output :start (+ p 11)) (= (read in) (read in))))
              "a refused driver left a region: ~A" (and p (subseq output p (min (length output) (+ p 30))))))))))

