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
  "Download URL, cache version, byte count and SHA-256 of the static Linux x86-64 BusyBox
binary used by the process and volume tests.  BUSYBOX-OCTETS checks the pin before use.")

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
          'vector)
  "The 64 unsigned 32-bit round constants of FIPS 180-4, indexed from zero in the
SHA256-HEX compression loop for each 512-bit message block.")

(defun sha256-hex (octets)
  "The SHA-256 of OCTETS (a vector of bytes) as 64 lower-case hex digits."
  (flet ((rotr (x n)
           "Rotate the unsigned 32-bit word X right by N bits, wrapping within the word."
           (logand #xFFFFFFFF (logior (ash x (- n)) (ash x (- 32 n)))))
         (add (&rest xs)
           "Sum the SHA-256 words XS modulo two to the power of 32."
           (logand #xFFFFFFFF (apply #'+ xs))))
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
  "Read the entire binary file at PATH into a fresh unsigned-byte 8 vector, preserving
the exact bytes used for digest checks and guest executables."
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
  "Pinned Windows Go distribution for building the Linux guest program.  The version
selects the local cache, and the URL and digest identify the archive to install there.")

(defun djos-build-file (name)
  "Resolve NAME relative to the ASDF source directory of djos-clc, independent of the
working directory from which the test suite was launched."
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
  "Check SHA256-HEX against known digests for the empty input, abc and the 56-byte
FIPS example whose padding requires a second compression block."
  (is (string= (sha256-hex (map 'vector #'char-code "abc"))
               "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"))
  (is (string= (sha256-hex #())
               "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"))
  (is (string= (sha256-hex (map 'vector #'char-code "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"))
               "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1")))

;;; busybox on FAT32 and LFS

(in-suite clc-qemu)

(defun word-count (octets)
  "Count runs of non-whitespace bytes in OCTETS as BusyBox wc does for the test files.
Space and ASCII codes 9 through 13 delimit words; no final newline is required."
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
  "Split TEXT at runs of spaces, tabs or newlines, returning nonempty fields in order.
Use this to compare wc output without depending on numeric column padding."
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
             (flet ((has (s)
                      "Require marker S in the volume test log, showing the tail if absent."
                      (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))
                    (ran (arguments status text &key fields)
                      "Check status and output for ARGUMENTS, ignoring field padding when FIELDS is true."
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
                   (let* ((text (djos-system::file-bytes "/extra/go-test"))
                          (bytes (make-array (length text) :element-type '(unsigned-byte 8))))
                     (dotimes (i (length text)) (setf (aref bytes i) (char-code (char text i))))
                     (djos-system::write-file-bytes "/bin/go-test" bytes))
                   (format t "~&GO-START~%")
                   (let* ((stop nil)
                          (collections (djos-system::gc-count))
                          (workers (let ((threads '()))
                                     (dotimes (i 2 (nreverse threads))
                                       (push (djos-system::make-thread
                                              (lambda () (do () (stop) (make-list 2000))))
                                             threads)))))
                     (format t "~&GO-STATUS ~S~%" (multiple-value-list (djos-system::run-program "/bin/go-test")))
                     (setq stop t)
                     (mapc #'djos-system::join-thread workers)
                     (format t "~&GO-LISP-COLLECTIONS ~S~%" (> (djos-system::gc-count) collections))))
                 :extra-files (list (cons "/extra/go-test" (go-test-octets)))
                 :memory 2048 :qemu-arguments '("-smp" "4" "-cpu" "max") :timeout 900)))
    ;; what the program printed, from its start (a Go crash prints its goroutines' stacks)
    (flet ((tail ()
             "Return the log from GO-START, or its last 4000 characters if startup failed."
             (subseq output (or (search "GO-START" output) (max 0 (- (length output) 4000))))))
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
             "Trim leading dots and slashes and trailing slashes from an archive key."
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
                          (defparameter *frames-before* (- (djos-system::pool-frames-used) (djos-system::page-cache-frames)))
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
                          (format t "~&FRAMES ~D ~D~%" *frames-before* (- (djos-system::pool-frames-used) (djos-system::page-cache-frames)))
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
                         (when djos-system::*page-cache*
                           (maphash (lambda (k v) (declare (ignore v)) (push k keys)) djos-system::*page-cache*))
                         keys))
                     (defun bash (command)
                       (let* ((status nil)
                              (text (with-output-to-string (s)
                                      (setq status (djos-system::run-program "/usr/bin/bash" :arguments (list "-c" command)
                                                                                             :root "/djos" :output s :error-output s)))))
                         (sleep 1/2)
                         (format t "~&RUN ~S ~S ~S CACHE ~D HITS ~D FRAMES ~D TINFO ~:[NIL~;T~]~%"
                                 command status text djos-system::*page-cache-count* djos-system::*page-cache-hits*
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
                        "Read the value after the symbol named NAME in a guest cache report."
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
  "BusyBox sh input for SHELL-SCRIPTS and the Hyper-V process stress test.  Exercise
pipelines, subshells, redirection, background jobs and exit statuses in one script.")

(defparameter *shell-script-output*
  (format nil "start~%3~%a~%b~%redirected~%2~%subshell in /work~%/~%CAPTURED~%bg1~%bg2~%false failed~%status 3~%cat failed quietly~%done~%")
  "Exact expected output of *SHELL-SCRIPT*, including line endings and the ordering
of the background job's redirected lines after the shell waits for it.")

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
  (format nil "one~%two~%three~%four~%aaaa~%c~%~%aaa~%1001~%x~%")
  "Expected transcript of *OPEN-FILE-SCRIPT*, including the shortened file after truncation
and the size and final byte observed after writing beyond the end of the file.")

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
                     :prelude '((let ((u (+ (djos-system::%mem-ref32 (+ (djos-system::static-space-base) 136))
                                            (ash (djos-system::%mem-ref32 (+ (djos-system::static-space-base) 140)) 32))))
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
                     (defun klc-field (offset) (djos-system::interrupt-field offset))
                     (defun klc-measure (name work)
                       ;; WORK runs on four threads at once; its results must all be T
                       (let ((acquired (klc-field 672)) (contended (klc-field 680)) (waited (klc-field 688))
                             (gc-waited (klc-field 696)) (gcs (djos-system::gc-count))
                             (held (klc-field 704)) (shot (klc-field 720)) (shootdowns (klc-field 304))
                             (start (djos-system::read-tsc)))
                         (let ((results (mapcar #'djos-system::join-thread
                                                (mapcar (lambda (k) (djos-system::make-thread (lambda () (funcall work k))))
                                                        '(0 1 2 3)))))
                           ;; READ-TSC is the TSC / 4: the cycles of four CPUs are 16 times its change
                           (format t "~&KLC ~A ~D ~D ~D ~D ~D ~D ~D ~D ~D~%~A-OK ~S~%"
                                   name (- (klc-field 672) acquired) (- (klc-field 680) contended)
                                   (- (klc-field 688) waited) (- (klc-field 696) gc-waited)
                                   (* 16 (- (djos-system::read-tsc) start)) (- (djos-system::gc-count) gcs)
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
              (floor (- (djos-system::interrupt-field (djos-constants:interrupt-offset :heap-limit))
                        (djos-system::interrupt-field (djos-constants:interrupt-offset :heap-next)))
                     (* 4 1024 1024)))
      ;; the memory layout: boot heap, DMA pool, thread 0's guard, frame pool, high regions, arena
      (let ((sb (djos-system::static-space-base)))
        (flet ((i (k) (djos-system::interrupt-field (djos-constants:interrupt-offset k)))
               (c (k) (djos-system::%word (+ sb 4096 (djos-constants:console-offset k))))
               (g (gen field) (djos-system::%word (+ sb 256 (* 64 gen) field))))
          (format t \"~&CHECK LAYOUT heap-next ~X heap-limit ~X dma ~X-~X guard ~X frames ~X-~X high ~D~%\"
                  (i :heap-next) (i :heap-limit) (c :dma-base) (c :dma-limit) (c :guard)
                  (i :frame-next) (i :frame-limit) (i :high-count))
          (format t \"~&CHECK ARENA ~{~X~^ ~}~%\" (list (g 0 0) (g 0 8) (g 4 0) (g 4 8) (g 4 16) (g 4 24)))
          (dotimes (k (i :high-count))
            (let ((at (+ (djos-system::interrupt-state-address) (djos-constants:interrupt-offset :high-regions) (* 32 k))))
              (format t \"~&CHECK REGION ~X ~X ~X~%\"
                      (djos-system::%word at) (djos-system::%word (+ at 8)) (djos-system::%word (+ at 24)))))))
      (let ((busybox (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes \"/extra/busybox\"))))
        (dolist (name '(\"sh\" \"cat\" \"wc\" \"sort\" \"head\" \"tr\" \"sleep\" \"true\" \"sha256sum\"))
          (djos-system::write-file-bytes (format nil \"/bin/~A\" name) busybox)))
      (djos-system::write-file-bytes \"/bin/cost\" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes \"/extra/cost\")))
      (djos-system::write-file-bytes \"/work/big.bin\" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes \"/extra/big.bin\")))
      (djos-system::write-file-bytes \"/work/keep.txt\" (map '(vector (unsigned-byte 8)) #'char-code \"kept\"))
      (format t \"~&CHECK COST-STATUS ~S~%\" (djos-system::run-program \"/bin/cost\"))
      (let ((frames (- (djos-system::pool-frames-used) (djos-system::page-cache-frames)))
            (expected (djos-system::file-bytes \"/extra/expected.txt\"))
            (sum (string-right-trim '(#\\Newline) (djos-system::file-bytes \"/extra/big.sha\"))))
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
        (format t \"~&CHECK FRAMES ~D ~D~%\" frames (- (djos-system::pool-frames-used) (djos-system::page-cache-frames))))
      (format t \"~&CHECK SHOOTDOWNS ~D ~D~%\" (djos-system::interrupt-field 304) (djos-system::interrupt-field 720))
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
  "Pairs of ntoskrnl.exe export names and import address table labels used to assemble
the N0 DriverEntry probe for printing, Unicode string initialization and IRQL queries.")

(defun nt-driver-pe (program imports &key (image-base #x140000000) pointer)
  "A PE32+ driver (subsystem NATIVE) assembled with LAP, and the RVAs of its labels (an alist).
PROGRAM, called with the labels' addresses of a first assembly (NIL the first time), gives the LAP
code: .text from RVA #x1000, then its label :RDATA at #x2000 and :DATA at #x3000, up to #x4000.
.idata (LAP's import tables for IMPORTS, (name iat-label), from ntoskrnl.exe) follows at #x4000
and .reloc at #x5000, with one DIR64 relocation for the quadword at label POINTER."
  (let* ((lap-imports (list (list :dll "ntoskrnl.exe" :functions imports)))
         (idata-rva #x4000)
         (reloc-rva #x5000))
    (multiple-value-bind (idata symbols directories) (lap::build-import-section lap-imports idata-rva)
      (let* ((externs (mapcar (lambda (s) (cons (car s) (+ image-base (cdr s)))) symbols))
             (origin (+ image-base #x1000))
             (labels (nth-value 1 (lap:assemble (funcall program nil) :origin origin :externs externs)))
             (rva (lambda (label) (- (cdr (assoc label labels)) image-base))))
        (multiple-value-bind (bytes labels)
            (lap:assemble (funcall program labels) :origin origin :externs externs)
          (assert (= (funcall rva :rdata) #x2000))
          (assert (= (funcall rva :data) #x3000))
          (assert (< (length bytes) (- idata-rva #x1000)))
          (let* ((pointer (funcall rva pointer))
                 (reloc (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0))
                 (file (merge-pathnames (format nil "djos-nt-~D.sys" (random 1000000 (make-random-state t)))
                                        (uiop:temporary-directory))))
            ;; one block: the pointer's page, a DIR64 entry, an ABSOLUTE one to pad it to 4 bytes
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
              (delete-file file))))))))

(defun nt-test-driver (&key (imports *nt-test-imports*))
  "N0's driver (NT-DRIVER-PE), and the RVAs of its labels.  .text has DriverEntry and Unload,
.rdata a message and a UTF-16 string, .data a pointer to the message (the DIR64 relocation), a
UNICODE_STRING, the IRQL and a flag.  DriverEntry prints the message with DbgPrint, makes the
UNICODE_STRING with RtlInitUnicodeString, stores KeGetCurrentIrql's value, sets the flag when the
relocated pointer is the message's address, sets DriverUnload in the DRIVER_OBJECT and returns
STATUS_SUCCESS."
  (nt-driver-pe (lambda (labels)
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
             (:data :qword ,(or (cdr (assoc :message labels)) 0))
             (:label :unicode)
             (:data :qword 0 0)
             (:label :irql)
             (:data :qword #xFF)
             (:label :relocated)
             (:data :qword 0)))
                imports :pointer :message-pointer))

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
                (flet ((octets (name) (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes name))))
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
      (flet ((has (s)
               "Require marker S in the DriverEntry log, showing its tail on failure."
               (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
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

;;; ---- NT drivers: N1, the bridge (D120)

(defun nt-bridge-lap ()
  "The LAP source of the bridge's stubs (WINDRV.md 4; clc-runtime/nt.lisp, D120), by name: what
nt.lisp's byte lists must assemble from (test NT-BRIDGE-GOLDEN-BYTES).  ENTER calls a driver
function: RAX = the function, RCX RDX R8 R9 its arguments, R10 the alien stack's top.  RESUME
returns to a driver from an export: RAX = the export's frame, RCX = the result.  EXPORT-COMMON is
where every Lisp export's stub jumps with EAX = its index.  Each returns to Lisp, from whichever
of ENTER and RESUME Lisp called last, RAX = the driver's 32-bit result times 2 when the function
returned, or the export frame's address plus 1 when the driver called a Lisp export."
  (let ((foreign-sp (djos-constants::thread-offset :foreign-sp))
        (current-thread (djos-constants::cpu-offset :current-thread))
        (card-base (djos-kernel::interrupt-address :card-base))
        (heap-next (djos-kernel::interrupt-address :heap-next)))
    `((:enter
       ;; RBX = the IRQL (CR8) the function runs at
       (push :rbp)
       (mov (@ (+ :r13 ,foreign-sp)) :rsp)
       (mov :rsp :r10)
       (and :rsp -16)
       (push :rbx)
       (sub :rsp 40)
       (mov :cr8 :rbx)
       (call :rax)
       (mov :rcx :cr8)                  ; the IRQL it returned at
       (xor :edx :edx)
       (mov :cr8 :rdx)
       (mov :r13 (@ :gs ,current-thread))
       (mov :r12 (@ ,card-base))
       (cld)
       (mov :rsp (@ (+ :r13 ,foreign-sp)))
       (mov :qword (@ (+ :r13 ,foreign-sp)) 0)
       (mov :eax :eax)
       (shl :rcx 32)
       (or :rax :rcx)
       (shl :rax 1)
       (pop :rbp)
       (ret))
      (:resume
       (push :rbp)
       (mov (@ (+ :r13 ,foreign-sp)) :rsp)
       (mov :rsp :rax)
       (mov :rax (@ (+ :rsp 40)))       ; the driver's IRQL
       (mov :cr8 :rax)
       (mov :rax :rcx)
       (add :rsp 48)
       (:data :byte #x48 #x0F #xAE #x0C #x24)   ; fxrstor64 [rsp]
       (add :rsp 520)
       (pop :r15) (pop :r14) (pop :r13) (pop :r12) (pop :rsi) (pop :rdi) (pop :rbp) (pop :rbx)
       (ret))
      (:export-common
       (push :rbx) (push :rbp) (push :rdi) (push :rsi) (push :r12) (push :r13) (push :r14) (push :r15)
       (sub :rsp 520)
       (:data :byte #x48 #x0F #xAE #x04 #x24)   ; fxsave64 [rsp]
       (sub :rsp 48)
       (mov (@ :rsp) :rax)
       (mov :rax :cr8)                  ; Lisp runs at PASSIVE_LEVEL, the driver's IRQL kept
       (mov (@ (+ :rsp 40)) :rax)
       (xor :eax :eax)
       (mov :cr8 :rax)
       (mov (@ (+ :rsp 8)) :rcx)
       (mov (@ (+ :rsp 16)) :rdx)
       (mov (@ (+ :rsp 24)) :r8)
       (mov (@ (+ :rsp 32)) :r9)
       (cld)
       (mov :r13 (@ :gs ,current-thread))
       (mov :r12 (@ ,card-base))
       (mov :r15 (@ ,heap-next))
       (lea :rax (@ (+ :rsp 1)))
       (mov :rsp (@ (+ :r13 ,foreign-sp)))
       (mov :qword (@ (+ :r13 ,foreign-sp)) 0)
       (pop :rbp)
       (ret))
      ;; leaf exports (WINDRV.md 4.3): no Lisp, nothing saved beyond what they clobber
      (:memcpy
       (push :rdi) (push :rsi)
       (mov :rax :rcx) (mov :rdi :rcx) (mov :rsi :rdx) (mov :rcx :r8)
       (rep (movs :byte))
       (pop :rsi) (pop :rdi)
       (ret))
      (:memmove
       (push :rdi) (push :rsi)
       (mov :rax :rcx) (mov :rdi :rcx) (mov :rsi :rdx) (mov :rcx :r8)
       (cmp :rdi :rsi)
       (jbe :forward)
       (mov :r9 :rsi)
       (add :r9 :rcx)
       (cmp :rdi :r9)
       (jae :forward)
       (add :rsi :rcx) (sub :rsi 1) (add :rdi :rcx) (sub :rdi 1)
       (std)
       (rep (movs :byte))
       (cld)
       (jmp :done)
       (:label :forward)
       (rep (movs :byte))
       (:label :done)
       (pop :rsi) (pop :rdi)
       (ret))
      (:memset
       (push :rdi)
       (mov :r9 :rcx) (mov :rdi :rcx) (mov :eax :edx) (mov :rcx :r8)
       (rep (stos :byte))
       (mov :rax :r9)
       (pop :rdi)
       (ret))
;; IRQL is CR8, as on Windows x64 (D121)
      (:irql-get                        ; KeGetCurrentIrql
       (mov :rax :cr8)
       (ret))
      (:irql-raise                      ; KfRaiseIrql (new): the old
       (movzx :ecx :cl)
       (mov :rax :cr8)
       (mov :cr8 :rcx)
       (ret))
      (:irql-lower                      ; KeLowerIrql, KfLowerIrql (new)
       (movzx :ecx :cl)
       (mov :cr8 :rcx)
       (ret))
      (:irql-raise-to-dpc               ; KeRaiseIrqlToDpcLevel: the old
       (mov :rax :cr8)
       (mov :ecx 2)
       (mov :cr8 :rcx)
       (ret))
      ;; spin locks: bit 0 of the KSPIN_LOCK word
      (:spin-acquire-raise              ; KeAcquireSpinLockRaiseToDpc (lock): the old IRQL
       (mov :rax :cr8)
       (mov :edx 2)
       (mov :cr8 :rdx)
       (:label :try)
       (lock (bts :qword (@ :rcx) 0))
       (jae :taken)                     ; CF clear: taken
       (:label :wait)
       (pause)
       (test :byte (@ :rcx) 1)
       (jne :wait)
       (jmp :try)
       (:label :taken)
       (ret))
      (:spin-acquire                    ; KeAcquireSpinLockAtDpcLevel (lock)
       (:label :try)
       (lock (bts :qword (@ :rcx) 0))
       (jae :taken)                     ; CF clear: taken
       (:label :wait)
       (pause)
       (test :byte (@ :rcx) 1)
       (jne :wait)
       (jmp :try)
       (:label :taken)
       (ret))
      (:spin-try                        ; KeTryToAcquireSpinLockAtDpcLevel (lock): TRUE if taken
       (lock (bts :qword (@ :rcx) 0))
       (mov :eax 0)
       (jb :busy)
       (mov :eax 1)
       (:label :busy)
       (ret))
      (:spin-release-lower              ; KeReleaseSpinLock (lock, irql)
       (mov :qword (@ :rcx) 0)
       (movzx :edx :dl)
       (mov :cr8 :rdx)
       (ret))
      (:spin-release                    ; KeReleaseSpinLockFromDpcLevel (lock)
       (mov :qword (@ :rcx) 0)
       (ret))
      ;; events: SignalState, the DISPATCHER_HEADER's 32-bit word at +4, which a Lisp wait blocks on
      (:event-set                       ; KeSetEvent (event, increment, wait): the previous state
       (mov :eax 1)
       (xchg (@ (+ :rcx 4)) :eax)
       (ret))
      (:event-reset                     ; KeResetEvent (event): the previous state
       (xor :eax :eax)
       (xchg (@ (+ :rcx 4)) :eax)
       (ret))
      (:event-clear                     ; KeClearEvent (event)
       (mov :dword (@ (+ :rcx 4)) 0)
       (ret))
      (:event-read                      ; KeReadStateEvent (event)
       (mov :eax (@ (+ :rcx 4)))
       (ret))
      ;; KeInsertQueueDpc (dpc, argument1, argument2): onto the personality's DPC list, its wake word
      ;; counted up; FALSE if it was queued already.  The data page's address replaces the
      ;; immediate (bytes 2-9) when the stub is written.
      (:dpc-insert
       (mov :r10 #x1122334455667788)
       (xor :eax :eax)
       (mov :r9 1)
       (lock (cmpxchg (@ (+ :rcx #x38)) :r9))   ; DpcData: 0 -> 1
       (jne :queued)
       (mov (@ (+ :rcx #x28)) :rdx)
       (mov (@ (+ :rcx #x30)) :r8)
       (mov :rax (@ :r10))
       (:label :push)
       (mov (@ (+ :rcx 8)) :rax)
       (lock (cmpxchg (@ :r10) :rcx))
       (jne :push)
       (lock (add (@ (+ :r10 8)) :r9))
       (mov :eax 1)
       (ret)
       (:label :queued)
       (xor :eax :eax)
       (ret))
      ;; KeSynchronizeExecution (interrupt, routine, context): ROUTINE (CONTEXT) at the interrupt's
      ;; synchronize IRQL under its spin lock.  The personality's KINTERRUPT: +8 the lock, +#x10 the
      ;; IRQL, +#x18 the service routine, +#x20 its context.
      (:sync-execute
       (push :rbx) (push :rsi)
       (sub :rsp 40)
       (mov :rbx :rcx)
       (mov :rsi :cr8)
       (mov :rax (@ (+ :rbx #x10)))
       (mov :cr8 :rax)
       (:label :try)
       (lock (bts :qword (@ (+ :rbx 8)) 0))
       (jae :taken)                     ; CF clear: taken
       (:label :wait)
       (pause)
       (test :byte (@ (+ :rbx 8)) 1)
       (jne :wait)
       (jmp :try)
       (:label :taken)
       (mov :rcx :r8)
       (call :rdx)
       (mov :qword (@ (+ :rbx 8)) 0)
       (mov :cr8 :rsi)
       (add :rsp 40) (pop :rsi) (pop :rbx)
       (ret))
      ;; the service routine of the KINTERRUPT in RCX, (interrupt, context), under its lock; entered
      ;; at its IRQL by the interrupt's thread: the routine's BOOLEAN
      (:isr-call
       (push :rbx)
       (sub :rsp 32)
       (mov :rbx :rcx)
       (:label :try)
       (lock (bts :qword (@ (+ :rbx 8)) 0))
       (jae :taken)                     ; CF clear: taken
       (:label :wait)
       (pause)
       (test :byte (@ (+ :rbx 8)) 1)
       (jne :wait)
       (jmp :try)
       (:label :taken)
       (mov :rcx :rbx)
       (mov :rdx (@ (+ :rbx #x20)))
       (call (@ (+ :rbx #x18)))
       (mov :qword (@ (+ :rbx 8)) 0)
       (movzx :eax :al)
       (add :rsp 32) (pop :rbx)
       (ret))
      (:invalid-request                 ; a dispatch routine refusing every request
       (mov :eax #xC0000010)            ; STATUS_INVALID_DEVICE_REQUEST
       (ret)))))

(defun nt-bridge-bytes ()
  "NT-BRIDGE-LAP assembled: (name . octets) for each stub."
  (mapcar (lambda (entry) (cons (car entry) (coerce (lap:assemble (cdr entry) :origin 0) 'list)))
          (nt-bridge-lap)))

(defparameter *nt-bridge-imports*
  '(("DbgPrint" :iat-dbgprint) ("RtlInitUnicodeString" :iat-rtlinit) ("IoCreateDevice" :iat-create)
    ("IoDeleteDevice" :iat-delete) ("IofCompleteRequest" :iat-complete)
    ("ExAllocatePoolWithTag" :iat-allocate) ("ExFreePoolWithTag" :iat-free) ("memset" :iat-memset)
    ("memcpy" :iat-memcpy) ("KeBugCheckEx" :iat-bugcheck) ("DjosTestCollect" :iat-collect))
  "Export names and import address table labels for the N1 bridge driver.  Alongside
the ntoskrnl.exe routines, DjosTestCollect calls a test export that forces a collection.")

(defun nt-bridge-driver ()
  "N1's driver (NT-DRIVER-PE), and the RVAs of its labels.  DriverEntry prints with DbgPrint (five
arguments, one on the stack), makes \\Device\\DjosTest with IoCreateDevice (seven), allocates
256 bytes of pool with ExAllocatePoolWithTag and fills them with memset, and sets its
IRP_MJ_DEVICE_CONTROL routine and DriverUnload.  The dispatch routine serves IOCTL #x222000 (copy
the input into the pool block with memcpy, write each byte plus 1 back, print, complete), #x222004
(KeBugCheckEx #xDEAD 1 2 3 4), #x222008 (as many rounds as input bytes of: allocate and free 64
bytes, print \"tick N\", call DjosTestCollect); anything else is completed as
STATUS_INVALID_DEVICE_REQUEST.  Unload frees the block and deletes the device.  SPIN waits until
the 32-bit word its argument points at is not 0 and returns 7; WRITE-TEXT writes its own code."
  (nt-driver-pe
   (lambda (labels)
     (declare (ignore labels))
     `((:label :driver-entry)
       (sub :rsp 88)
       (mov (@ (+ :rsp 96)) :rcx)
       (mov (@ (+ :rsp 104)) :rdx)
       ;; DbgPrint ("DjosTest: entry %s %d %x %wZ", "N1", -5, #xBEEF, RegistryPath)
       (mov (@ (+ :rsp 32)) :rdx)
       (mov :rcx (@ :format-pointer))   ; relocated
       (lea :rdx (@ :n1))
       (mov :r8 -5)
       (mov :r9 #xBEEF)
       (call (@ :iat-dbgprint))
       (lea :rcx (@ :name))
       (lea :rdx (@ :device-name))
       (call (@ :iat-rtlinit))
       ;; IoCreateDevice (DriverObject, 64, &name, FILE_DEVICE_UNKNOWN, 0, FALSE, &device)
       (mov :rcx (@ (+ :rsp 96)))
       (mov :rdx 64)
       (lea :r8 (@ :name))
       (mov :r9 #x22)
       (mov :qword (@ (+ :rsp 32)) 0)
       (mov :qword (@ (+ :rsp 40)) 0)
       (lea :rax (@ :device))
       (mov (@ (+ :rsp 48)) :rax)
       (call (@ :iat-create))
       (test :eax :eax)
       (jne :entry-done)
       ;; the pool block: 256 bytes tagged 'Djos', filled with #x5A, its address in the extension
       (xor :ecx :ecx)
       (mov :rdx 256)
       (mov :r8 #x736F6A44)
       (call (@ :iat-allocate))
       (mov (@ :pool) :rax)
       (mov :rcx (@ :device))
       (mov :rcx (@ (+ :rcx #x40)))
       (mov (@ :rcx) :rax)
       (mov :rcx :rax)
       (mov :rdx #x5A)
       (mov :r8 256)
       (call (@ :iat-memset))
       (mov :rcx (@ (+ :rsp 96)))
       (lea :rax (@ :dispatch))
       (mov (@ (+ :rcx ,(+ #x70 (* 8 #x0E)))) :rax)
       (lea :rax (@ :unload))
       (mov (@ (+ :rcx #x68)) :rax)
       (mov :rcx (@ :device))
       (and :dword (@ (+ :rcx #x30)) -129)   ; DO_DEVICE_INITIALIZING off
       (xor :eax :eax)
       (:label :entry-done)
       (add :rsp 88)
       (ret)
       ;; the IRP_MJ_DEVICE_CONTROL routine (DeviceObject, Irp)
       (:label :dispatch)
       (sub :rsp 88)
       (mov (@ (+ :rsp 96)) :rcx)
       (mov (@ (+ :rsp 104)) :rdx)
       (mov :rax (@ (+ :rdx #xB8)))        ; the current stack location
       (mov :ecx (@ (+ :rax #x18)))        ; IoControlCode
       (mov (@ (+ :rsp 64)) :rcx)
       (mov :r8 (@ (+ :rax #x10)))         ; InputBufferLength (its padding is 0)
       (mov (@ (+ :rsp 72)) :r8)
       (cmp :ecx #x222004)
       (je :bugcheck)
       (cmp :ecx #x222008)
       (je :rounds)
       (cmp :ecx #x222000)
       (jne :invalid)
       (mov :rcx (@ :pool))
       (mov :rdx (@ (+ :rdx #x18)))        ; AssociatedIrp.SystemBuffer
       (call (@ :iat-memcpy))
       (mov :rdx (@ (+ :rsp 104)))
       (mov :rdx (@ (+ :rdx #x18)))
       (mov :rcx (@ :pool))
       (mov :r8 (@ (+ :rsp 72)))
       (:label :increment)
       (test :r8 :r8)
       (je :incremented)
       (mov :al (@ :rcx))
       (add :al 1)
       (mov (@ :rdx) :al)
       (add :rcx 1)
       (add :rdx 1)
       (sub :r8 1)
       (jmp :increment)
       (:label :incremented)
       (lea :rcx (@ :ioctl-format))
       (mov :rdx (@ (+ :rsp 64)))
       (mov :r8 (@ (+ :rsp 72)))
       (call (@ :iat-dbgprint))
       (:label :success)
       (mov :rcx (@ (+ :rsp 104)))
       (mov :dword (@ (+ :rcx #x30)) 0)
       (mov :rax (@ (+ :rsp 72)))
       (mov (@ (+ :rcx #x38)) :rax)
       (xor :edx :edx)
       (call (@ :iat-complete))
       (xor :eax :eax)
       (jmp :dispatch-done)
       (:label :rounds)
       (mov :qword (@ (+ :rsp 80)) 0)
       (:label :round)
       (mov :rax (@ (+ :rsp 80)))
       (cmp :rax (@ (+ :rsp 72)))
       (jae :success)
       (xor :ecx :ecx)
       (mov :rdx 64)
       (mov :r8 #x736F6A44)
       (call (@ :iat-allocate))
       (mov :rcx :rax)
       (mov :rdx #x736F6A44)
       (call (@ :iat-free))
       (lea :rcx (@ :tick-format))
       (mov :rdx (@ (+ :rsp 80)))
       (call (@ :iat-dbgprint))
       (call (@ :iat-collect))
       (add :qword (@ (+ :rsp 80)) 1)
       (jmp :round)
       (:label :bugcheck)
       (mov :rcx #xDEAD)
       (mov :rdx 1)
       (mov :r8 2)
       (mov :r9 3)
       (mov :qword (@ (+ :rsp 32)) 4)
       (call (@ :iat-bugcheck))
       (:label :invalid)
       (mov :rcx (@ (+ :rsp 104)))
       (mov :eax #xC0000010)
       (mov (@ (+ :rcx #x30)) :eax)
       (mov :qword (@ (+ :rcx #x38)) 0)
       (xor :edx :edx)
       (call (@ :iat-complete))
       (mov :eax #xC0000010)
       (:label :dispatch-done)
       (add :rsp 88)
       (ret)
       ;; DriverUnload (DriverObject)
       (:label :unload)
       (sub :rsp 88)
       (mov :rcx (@ :pool))
       (mov :rdx #x736F6A44)
       (call (@ :iat-free))
       (mov :rcx (@ :device))
       (call (@ :iat-delete))
       (lea :rcx (@ :unload-format))
       (call (@ :iat-dbgprint))
       (add :rsp 88)
       (ret)
       ;; SPIN (word): waits for the word to be set, then returns 7
       (:label :spin)
       (pause)
       (cmp :dword (@ :rcx) 0)
       (je :spin)
       (mov :eax 7)
       (ret)
       ;; WRITE-TEXT: a write to its own code, which is read and execute
       (:label :write-text)
       (lea :rax (@ :driver-entry))
       (mov :byte (@ :rax) #xCC)
       (ret)
       (:align 4096)
       (:label :rdata)
       (:data :asciz :entry-format "DjosTest: entry %s %d %x %wZ")
       (:data :asciz :n1 "N1")
       (:data :asciz :ioctl-format "DjosTest: ioctl %x %u")
       (:data :asciz :tick-format "tick %d")
       (:data :asciz :unload-format "DjosTest: unload")
       (:align 2)
       (:label :device-name)
       (:data :word ,@(map 'list #'char-code "\\Device\\DjosTest") 0)
       (:align 4096)
       (:label :data)
       (:label :format-pointer)
       (:data :qword ,(or (cdr (assoc :entry-format labels)) 0))
       (:label :name)
       (:data :qword 0 0)
       (:label :device)
       (:data :qword 0)
       (:label :pool)
       (:data :qword 0)))
   *nt-bridge-imports* :pointer :format-pointer))

(test (nt-bridge-golden-bytes :suite clc)
  "N1 (D120, WINDRV.md 12.2): the bridge's and the leaf exports' machine code in
clc-runtime/nt.lisp (+NT-STUB-CODE+) is what NT-BRIDGE-LAP assembles to."
  (let ((table (with-open-file (in (merge-pathnames "clc-runtime/nt.lisp" (asdf:system-source-directory "djos-clc")))
                 (let ((*package* (find-package "DJOS-SYSTEM")))
                   (loop for form = (read in nil in)
                         until (eq form in)
                         when (and (consp form) (eq (first form) 'defparameter)
                                   (string= (symbol-name (second form)) "+NT-STUB-CODE+"))
                           return (second (third form)))))))
    (is (consp table))
    (dolist (entry (nt-bridge-bytes))
      (is (equal (cdr (assoc (car entry) table)) (cdr entry)) "stub ~S differs" (car entry)))))

(test nt-bridge
  "N1 of M10 (D120, WINDRV.md 4, 12.1): a driver calls exports written in Lisp through the bridge,
on its thread's alien stack.  DriverEntry prints with DbgPrint (a stack argument, %s %d %x %wZ),
makes a device with IoCreateDevice (seven arguments) and a pool block; IRPs sent to it come back
completed, its pool block holds the input, a driver loop calling a Lisp export that collects
leaves the pool as it was, a KeBugCheckEx unwinds the Lisp that called the driver as an NT-BUGCHECK
and the driver serves the next request.  A collection runs while another thread spins in the
driver, whose stack is scanned from where it left Lisp; a driver writing its own code ends its
thread only.  DriverUnload frees the block and deletes the device."
  (multiple-value-bind (driver labels) (nt-bridge-driver)
    (let* ((rva (lambda (label) (cdr (assoc label labels))))
           (output
             (boot-split
              `((in-package "DJOS-CL-USER")
                (djos-system::load-warm-modules :verbose nil)
                (djos-system::nt-define-export "ntoskrnl.exe" "DjosTestCollect"
                                               (lambda (frame) (declare (ignore frame)) (djos-system::%gc 1) 0))
                (let* ((octets (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/bridge.sys")))
                       (image (djos-system::nt-load-image octets :name "DjosBridge"))
                       (base (djos-system::nt-image-base image))
                       (blocks (length (djos-system::nt-pool-blocks))))
                  (multiple-value-bind (status object) (djos-system::nt-start-driver image)
                    (format t "~&NT-ENTRY ~X ~S~%" status (djos-system::nt-debug-messages))
                    (format t "~&NT-DEVICES ~S~%" (mapcar #'car (djos-system::nt-devices)))
                    (let ((device (djos-system::nt-device-named "\\Device\\DjosTest")))
                      (multiple-value-bind (status information octets completed)
                          (djos-system::nt-device-control device #x222000 (coerce '(1 2 3 250 255) '(vector (unsigned-byte 8))))
                        (format t "~&NT-IOCTL ~X ~D ~S ~S ~S~%" status information (coerce octets 'list) completed
                                (djos-system::nt-debug-messages)))
                      (let ((block (djos-system::%word (djos-system::%word (+ device #x40)))))
                        (format t "~&NT-POOL ~S~%" (loop for k below 6 collect (djos-system::%mem-ref8 (+ block k)))))
                      (format t "~&NT-INVALID ~X~%" (djos-system::nt-device-control device #x222010 #()))
                      (let ((before (djos-system::gc-count))
                            (pool (length (djos-system::nt-pool-blocks))))
                        (multiple-value-bind (status information)
                            (djos-system::nt-device-control device #x222008 (make-array 40 :element-type '(unsigned-byte 8)))
                          (let ((messages (djos-system::nt-debug-messages)))
                            (format t "~&NT-ROUNDS ~X ~D ~D ~S ~S ~S ~S~%" status information (length messages)
                                    (first messages) (car (last messages))
                                    (>= (- (djos-system::gc-count) before) 40) (= pool (length (djos-system::nt-pool-blocks)))))))
                      (format t "~&NT-BUGCHECK ~A~%"
                              (handler-case (progn (djos-system::nt-device-control device #x222004 #()) :returned)
                                (djos-system::nt-bugcheck (c)
                                  (list (djos-system::nt-bugcheck-code c) (djos-system::nt-bugcheck-parameters c)))))
                      (format t "~&NT-AFTER ~S~%"
                              (coerce (nth-value 2 (djos-system::nt-device-control device #x222000 (coerce '(9) '(vector (unsigned-byte 8)))))
                                      'list))
                      (djos-system::nt-debug-messages)
                      ;; a collection while another thread runs in the driver
                      (let* ((flag (djos-system::make-memory-region 4096))
                             (word (djos-system::memory-region-address flag))
                             (thread (djos-system::make-thread (lambda () (djos-system::nt-call (+ base ,(funcall rva :spin)) word)))))
                        (sleep 0.05)
                        (dotimes (k 5) (djos-system::%gc 3))
                        (let ((problems (djos-system::gc-verify)))
                          (djos-system::%mem-set32 word 1)
                          (format t "~&NT-PARALLEL ~S ~S~%" (djos-system::join-thread thread :default :ended) problems))
                        (djos-system::destroy-memory-region flag))
                      (let ((thread (djos-system::make-thread (lambda () (djos-system::nt-call (+ base ,(funcall rva :write-text)))))))
                        (format t "~&NT-FAULT ~S ~X~%" (djos-system::join-thread thread :default :ended)
                                (djos-system::%mem-ref8 (+ base ,(funcall rva :driver-entry)))))
                      (format t "~&NT-UNLOAD ~S ~S ~S ~S~%" (djos-system::nt-unload-driver object)
                              (djos-system::nt-debug-messages) (djos-system::nt-devices)
                              (= blocks (length (djos-system::nt-pool-blocks))))))))
              :extra-files (list (cons "/extra/bridge.sys" driver))
              :qemu-arguments '("-smp" "2")
              :timeout 300)))
      (flet ((has (line)
               "Check for LINE in the guest log of bridge calls and driver cleanup."
               (is (search line output) "missing ~S in:~%~A" line output)))
        (has "NT-ENTRY 0 (\"DjosTest: entry N1 -5 beef \\\\Registry\\\\Machine\\\\System\\\\CurrentControlSet\\\\Services\\\\DjosBridge\")")
        (has "NT-DEVICES (\"\\\\Device\\\\DjosTest\")")
        (has "NT-IOCTL 0 5 (2 3 4 251 0) T (\"DjosTest: ioctl 222000 5\")")
        (has "NT-POOL (1 2 3 250 255 90)")
        (has "NT-INVALID C0000010")
        (has "NT-ROUNDS 0 40 40 \"tick 0\" \"tick 39\" T T")
        (has "NT-BUGCHECK (57005 (1 2 3 4))")
        (has "NT-AFTER (10)")
        (has "NT-PARALLEL 7 0")
        (has "NT-FAULT :ENDED 48")
        (has "NT-UNLOAD T (\"DjosTest: unload\") NIL T")))))

;;; ---- NT drivers: N2, IRQL, DPCs, timers, events and interrupts (D121)

(defparameter *nt-edu-imports*
  '(("RtlInitUnicodeString" :iat-rtlinit) ("IoCreateDevice" :iat-create) ("IoDeleteDevice" :iat-delete)
    ("IofCompleteRequest" :iat-complete) ("KeInitializeEvent" :iat-event-init)
    ("KeInitializeDpc" :iat-dpc-init) ("KeInitializeTimer" :iat-timer-init) ("KeSetTimer" :iat-timer-set)
    ("KeWaitForSingleObject" :iat-wait) ("KeSetEvent" :iat-event-set) ("KeInsertQueueDpc" :iat-dpc-insert)
    ("KeAcquireSpinLockRaiseToDpc" :iat-spin-acquire) ("KeReleaseSpinLock" :iat-spin-release)
    ("MmMapIoSpace" :iat-map) ("MmUnmapIoSpace" :iat-unmap) ("IoConnectInterrupt" :iat-connect)
    ("IoDisconnectInterrupt" :iat-disconnect))
  "Pairs of ntoskrnl.exe names and import address table labels for the N2 edu driver,
covering device setup, mapped I/O, interrupt handling, timers and synchronization.")

(defun nt-edu-driver ()
  "N2's driver (NT-DRIVER-PE) for QEMU's edu device (PCI 1234:11E8), and the RVAs of its labels.
DriverEntry makes \\Device\\DjosEdu, a synchronization event, a DPC, a timer and its DPC.  IOCTLs:
#x222100 ATTACH (input: BAR 0's physical address, the vector, the IRQL) maps the registers with
MmMapIoSpace, connects the interrupt with IoConnectInterrupt and returns the identification
register; #x222104 FACTORIAL (n) asks the device for n! with an interrupt when done and waits for
the event (one second at most), which the ISR's DPC sets: n!, the IRQL the ISR ran at and the one
the DPC ran at; #x222108 TIMER sets the timer 20 ms ahead with its DPC and waits for it: the timer
DPC's count and the wait's status; #x22210C SPIN takes a spin lock with KeAcquireSpinLockRaiseToDpc
and reads CR8 before, while and after; #x222110 LIVENESS writes the liveness register and reads it
back; #x222114 HOLD (raise, word) reads the 32-bit word at WORD, spins about 60 million TSC counts
(at DISPATCH_LEVEL when RAISE is not 0) and reads it again.  The ISR acks the device and queues
the DPC; the DPC reads the result and sets the event.  Unload disconnects the interrupt and
deletes the device."
  (nt-driver-pe
   (lambda (labels)
     (flet ((complete (status information-register)
              "Emit IRP completion with STATUS and the byte count in INFORMATION-REGISTER."
              ;; IoStatus, IofCompleteRequest, return STATUS (an immediate)
              `((mov :rcx (@ (+ :rsp 152)))
                (mov :eax ,status)
                (mov (@ (+ :rcx #x30)) :eax)
                (mov (@ (+ :rcx #x38)) ,information-register)
                (xor :edx :edx)
                (call (@ :iat-complete))
                (mov :eax ,status)
                (jmp :dispatch-done))))
       `((:label :driver-entry)
         (sub :rsp 136)
         (mov (@ (+ :rsp 144)) :rcx)
         (lea :rcx (@ :name))
         (lea :rdx (@ :device-name))
         (call (@ :iat-rtlinit))
         (mov :rcx (@ (+ :rsp 144)))
         (xor :edx :edx)
         (lea :r8 (@ :name))
         (mov :r9 #x22)
         (mov :qword (@ (+ :rsp 32)) 0)
         (mov :qword (@ (+ :rsp 40)) 0)
         (lea :rax (@ :device))
         (mov (@ (+ :rsp 48)) :rax)
         (call (@ :iat-create))
         (test :eax :eax)
         (jne :entry-done)
         (lea :rcx (@ :event))
         (mov :rdx 1)                     ; SynchronizationEvent
         (xor :r8d :r8d)
         (call (@ :iat-event-init))
         (lea :rcx (@ :dpc))
         (lea :rdx (@ :edu-dpc))
         (xor :r8d :r8d)
         (call (@ :iat-dpc-init))
         (lea :rcx (@ :timer))
         (call (@ :iat-timer-init))
         (lea :rcx (@ :timer-dpc))
         (lea :rdx (@ :timer-routine))
         (xor :r8d :r8d)
         (call (@ :iat-dpc-init))
         (mov :rcx (@ (+ :rsp 144)))
         (lea :rax (@ :dispatch))
         (mov (@ (+ :rcx ,(+ #x70 (* 8 #x0E)))) :rax)
         (lea :rax (@ :unload))
         (mov (@ (+ :rcx #x68)) :rax)
         (mov :rcx (@ :device))
         (and :dword (@ (+ :rcx #x30)) -129)
         (xor :eax :eax)
         (:label :entry-done)
         (add :rsp 136)
         (ret)
         ;; IRP_MJ_DEVICE_CONTROL (DeviceObject, Irp); [RSP+152] the IRP, [RSP+96] the buffer
         (:label :dispatch)
         (sub :rsp 136)
         (mov (@ (+ :rsp 152)) :rdx)
         (mov :rax (@ (+ :rdx #x18)))
         (mov (@ (+ :rsp 96)) :rax)
         (mov :rax (@ (+ :rdx #xB8)))
         (mov :ecx (@ (+ :rax #x18)))
         (cmp :ecx #x222100) (je :attach)
         (cmp :ecx #x222104) (je :factorial)
         (cmp :ecx #x222108) (je :timer-test)
         (cmp :ecx #x22210C) (je :spin)
         (cmp :ecx #x222110) (je :liveness)
         (cmp :ecx #x222114) (je :hold)
         (xor :r9d :r9d)
         ,@(complete #xC0000010 :r9)
         (:label :attach)
         (mov :rax (@ (+ :rsp 96)))
         (mov :rcx (@ :rax))              ; the physical address
         (mov :rdx #x1000)
         (xor :r8d :r8d)                  ; MmNonCached
         (call (@ :iat-map))
         (mov (@ :regs) :rax)
         ;; IoConnectInterrupt (&interrupt, Isr, NULL, NULL, vector, irql, irql, Latched, FALSE, 1, FALSE)
         (mov :rax (@ (+ :rsp 96)))
         (mov :ecx (@ (+ :rax 8)))
         (mov (@ (+ :rsp 32)) :rcx)
         (mov :ecx (@ (+ :rax 12)))
         (mov (@ (+ :rsp 40)) :rcx)
         (mov (@ (+ :rsp 48)) :rcx)
         (mov :qword (@ (+ :rsp 56)) 1)
         (mov :qword (@ (+ :rsp 64)) 0)
         (mov :qword (@ (+ :rsp 72)) 1)
         (mov :qword (@ (+ :rsp 80)) 0)
         (lea :rcx (@ :interrupt))
         (lea :rdx (@ :isr))
         (xor :r8d :r8d)
         (xor :r9d :r9d)
         (call (@ :iat-connect))
         (test :eax :eax)
         (jne :attach-failed)
         (mov :rcx (@ :regs))
         (mov :eax (@ :rcx))              ; the identification register
         (mov :rcx (@ (+ :rsp 96)))
         (mov (@ :rcx) :eax)
         (mov :r9 4)
         ,@(complete 0 :r9)
         (:label :attach-failed)
         (mov :rcx (@ (+ :rsp 152)))
         (mov (@ (+ :rcx #x30)) :eax)
         (mov :qword (@ (+ :rcx #x38)) 0)
         (mov (@ (+ :rsp 104)) :rax)
         (xor :edx :edx)
         (call (@ :iat-complete))
         (mov :rax (@ (+ :rsp 104)))
         (jmp :dispatch-done)
         (:label :factorial)
         (mov :rax (@ (+ :rsp 96)))
         (mov :eax (@ :rax))
         (mov :rcx (@ :regs))
         (mov :dword (@ (+ :rcx #x20)) #x80)   ; an interrupt when the factorial is done
         (mov (@ (+ :rcx 8)) :eax)
         (mov :rax -10000000)               ; one second
         (mov (@ (+ :rsp 112)) :rax)
         (lea :rcx (@ :event))
         (xor :edx :edx)
         (xor :r8d :r8d)
         (xor :r9d :r9d)
         (lea :rax (@ (+ :rsp 112)))
         (mov (@ (+ :rsp 32)) :rax)
         (call (@ :iat-wait))
         (mov :rcx (@ (+ :rsp 96)))
         (mov :edx (@ :result))
         (mov (@ :rcx) :edx)
         (mov :edx (@ :isr-irql))
         (mov (@ (+ :rcx 4)) :edx)
         (mov :edx (@ :dpc-irql))
         (mov (@ (+ :rcx 8)) :edx)
         (mov (@ (+ :rcx 12)) :eax)         ; the wait's status
         (mov :r9 16)
         ,@(complete 0 :r9)
         (:label :timer-test)
         (lea :rcx (@ :timer))
         (mov :rdx -200000)                 ; 20 ms
         (lea :r8 (@ :timer-dpc))
         (call (@ :iat-timer-set))
         (mov :rax -10000000)
         (mov (@ (+ :rsp 112)) :rax)
         (lea :rcx (@ :timer))
         (xor :edx :edx)
         (xor :r8d :r8d)
         (xor :r9d :r9d)
         (lea :rax (@ (+ :rsp 112)))
         (mov (@ (+ :rsp 32)) :rax)
         (call (@ :iat-wait))
         (mov :rcx (@ (+ :rsp 96)))
         (mov :edx (@ :timer-count))
         (mov (@ :rcx) :edx)
         (mov (@ (+ :rcx 4)) :eax)
         (mov :r9 8)
         ,@(complete 0 :r9)
         (:label :spin)
         (mov :rax :cr8)                    ; KeGetCurrentIrql, inline as drivers have it
         (mov :rcx (@ (+ :rsp 96)))
         (mov (@ :rcx) :al)
         (lea :rcx (@ :lock))
         (call (@ :iat-spin-acquire))
         (mov (@ (+ :rsp 104)) :rax)
         (mov :rax :cr8)
         (mov :rcx (@ (+ :rsp 96)))
         (mov (@ (+ :rcx 1)) :al)
         (lea :rcx (@ :lock))
         (mov :rdx (@ (+ :rsp 104)))
         (call (@ :iat-spin-release))
         (mov :rax :cr8)
         (mov :rcx (@ (+ :rsp 96)))
         (mov (@ (+ :rcx 2)) :al)
         (mov :r9 3)
         ,@(complete 0 :r9)
         (:label :liveness)
         (mov :rax (@ (+ :rsp 96)))
         (mov :edx (@ :rax))
         (mov :rcx (@ :regs))
         (mov (@ (+ :rcx 4)) :edx)
         (mov :edx (@ (+ :rcx 4)))
         (mov (@ :rax) :edx)
         (mov :r9 4)
         ,@(complete 0 :r9)
         (:label :hold)
         (mov :rax (@ (+ :rsp 96)))
         (mov :rcx (@ :rax))                ; RAISE
         (mov (@ (+ :rsp 104)) :rcx)
         (test :rcx :rcx)
         (je :hold-passive)
         (lea :rcx (@ :lock))
         (call (@ :iat-spin-acquire))
         (mov (@ (+ :rsp 112)) :rax)
         (:label :hold-passive)
         (mov :rax (@ (+ :rsp 96)))
         (mov :rcx (@ (+ :rax 8)))          ; WORD
         (mov :ecx (@ :rcx))
         (mov :rax (@ (+ :rsp 96)))
         (mov (@ :rax) :ecx)
         (rdtsc)
         (shl :rdx 32)
         (or :rax :rdx)
         (mov :r8 :rax)
         (:label :hold-spin)
         (pause)
         (rdtsc)
         (shl :rdx 32)
         (or :rax :rdx)
         (sub :rax :r8)
         (cmp :rax 60000000)
         (jb :hold-spin)
         (mov :rax (@ (+ :rsp 96)))
         (mov :rcx (@ (+ :rax 8)))
         (mov :ecx (@ :rcx))
         (mov (@ (+ :rax 4)) :ecx)
         (cmp :qword (@ (+ :rsp 104)) 0)
         (je :hold-done)
         (lea :rcx (@ :lock))
         (mov :rdx (@ (+ :rsp 112)))
         (call (@ :iat-spin-release))
         (:label :hold-done)
         (mov :r9 8)
         ,@(complete 0 :r9)
         (:label :dispatch-done)
         (add :rsp 136)
         (ret)
         ;; the ISR (Interrupt, ServiceContext): ack, queue the DPC with the status
         (:label :isr)
         (sub :rsp 40)
         (mov :rcx (@ :regs))
         (mov :edx (@ (+ :rcx #x24)))       ; interrupt status
         (xor :eax :eax)
         (test :edx :edx)
         (je :isr-done)
         (mov (@ (+ :rcx #x64)) :edx)       ; acknowledge
         (mov :rax :cr8)
         (mov (@ :isr-irql) :eax)
         (lea :rcx (@ :dpc))
         (xor :r8d :r8d)
         (call (@ :iat-dpc-insert))
         (mov :eax 1)
         (:label :isr-done)
         (add :rsp 40)
         (ret)
         ;; the DPC (Dpc, Context, Argument1, Argument2): the result, then the event
         (:label :edu-dpc)
         (sub :rsp 40)
         (mov :rcx (@ :regs))
         (mov :eax (@ (+ :rcx 8)))
         (mov (@ :result) :eax)
         (mov :rax :cr8)
         (mov (@ :dpc-irql) :eax)
         (lea :rcx (@ :event))
         (xor :edx :edx)
         (xor :r8d :r8d)
         (call (@ :iat-event-set))
         (add :rsp 40)
         (ret)
         (:label :timer-routine)
         (add :dword (@ :timer-count) 1)
         (ret)
         ;; DriverUnload (DriverObject)
         (:label :unload)
         (sub :rsp 40)
         (mov :rcx (@ :interrupt))
         (test :rcx :rcx)
         (je :unload-device)
         (call (@ :iat-disconnect))
         (mov :rcx (@ :regs))
         (mov :rdx #x1000)
         (call (@ :iat-unmap))
         (:label :unload-device)
         (mov :rcx (@ :device))
         (call (@ :iat-delete))
         (add :rsp 40)
         (ret)
         (:align 4096)
         (:label :rdata)
         (:align 2)
         (:label :device-name)
         (:data :word ,@(map 'list #'char-code "\\Device\\DjosEdu") 0)
         (:align 4096)
         (:label :data)
         (:label :self-pointer)
         (:data :qword ,(or (cdr (assoc :data labels)) 0))
         (:label :name) (:data :qword 0 0)
         (:label :device) (:data :qword 0)
         (:label :regs) (:data :qword 0)
         (:label :interrupt) (:data :qword 0)
         (:label :lock) (:data :qword 0)
         (:label :result) (:data :qword 0)
         (:label :isr-irql) (:data :qword #xFF)
         (:label :dpc-irql) (:data :qword #xFF)
         (:label :timer-count) (:data :qword 0)
         (:label :event) (:data :qword 0 0 0)
         (:label :dpc) (:data :qword 0 0 0 0 0 0 0 0)
         (:label :timer) (:data :qword 0 0 0 0 0 0 0 0)
         (:label :timer-dpc) (:data :qword 0 0 0 0 0 0 0 0))))
   *nt-edu-imports* :pointer :self-pointer))

(test nt-edu
  "N2 of M10 (D121, WINDRV.md 6.2-6.4, 12.1): a WDM driver serves QEMU's edu device.  It maps the
registers and connects the device's MSI with IoConnectInterrupt; its ISR runs at the vector's IRQL
and queues a DPC, which runs at DISPATCH_LEVEL and sets the event the dispatch routine waits for
with KeWaitForSingleObject, so the factorials come back.  A timer's DPC fires and the timer is
signalled; KeAcquireSpinLockRaiseToDpc raises CR8 to 2 and KeReleaseSpinLock lowers it.  On one
CPU, a thread at DISPATCH_LEVEL is not preempted (another thread's counter stands still while it
spins), while at PASSIVE_LEVEL it is.  Unload disconnects the interrupt."
  (multiple-value-bind (driver labels) (nt-edu-driver)
    (declare (ignore labels))
    (let ((output
            (boot-split
             `((in-package "DJOS-CL-USER")
               (djos-system::load-warm-modules :verbose nil)
               (flet ((octets (&rest values)
                        ;; little-endian 32-bit words, a value above 32 bits as two
                        (let ((v (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
                          (dolist (x values (coerce v '(simple-array (unsigned-byte 8) (*))))
                            (dotimes (k (if (> x #xFFFFFFFF) 8 4)) (vector-push-extend (ldb (byte 8 (* 8 k)) x) v)))))
                      (quad (x)
                        (let ((v (make-array 8 :element-type '(unsigned-byte 8))))
                          (dotimes (k 8 v) (setf (aref v k) (ldb (byte 8 (* 8 k)) x)))))
                      (words (octets)
                        (loop for k from 0 below (length octets) by 4
                              collect (logior (aref octets k) (ash (aref octets (+ k 1)) 8)
                                              (ash (aref octets (+ k 2)) 16) (ash (aref octets (+ k 3)) 24)))))
                 (let* ((edu (find #x11E81234 (djos-system::pci-functions) :key #'fourth))
                        (bus (first edu)) (dev (second edu)) (fn (third edu))
                        (vector (djos-system::allocate-vector))
                        (irql (ash vector -4)))
                   (djos-system::pci-write32 bus dev fn 4 (logior (djos-system::pci-read32 bus dev fn 4) 6))
                   (format t "~&NT-EDU-MSI ~S~%" (and (djos-system::pci-msi-enable bus dev fn vector) t))
                   (let* ((image (djos-system::nt-load-image
                                  (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/edu.sys"))
                                  :name "DjosEdu"))
                          (object (nth-value 1 (djos-system::nt-start-driver image)))
                          (device (djos-system::nt-device-named "\\Device\\DjosEdu")))
                     (multiple-value-bind (status information output)
                         (djos-system::nt-device-control device #x222100
                                                         (concatenate '(vector (unsigned-byte 8))
                                                                      (quad (djos-system::pci-bar bus dev fn 0))
                                                                      (octets vector irql))
                                                         :output-length 16)
                       (declare (ignore information))
                       (format t "~&NT-EDU-ATTACH ~X ~X~%" status (first (words output))))
                     (dolist (n '(5 10))
                       (multiple-value-bind (status information output)
                           (djos-system::nt-device-control device #x222104 (octets n) :output-length 16)
                         (declare (ignore information))
                         (let ((w (words output)))
                           (format t "~&NT-EDU-FACTORIAL ~D ~X ~D ~:[WRONG-ISR-IRQL~;ISR-IRQL~] ~D ~X~%"
                                   n status (first w) (= (second w) irql) (third w) (fourth w)))))
                     (format t "~&NT-EDU-TIMER ~S~%"
                             (words (nth-value 2 (djos-system::nt-device-control device #x222108 #() :output-length 8))))
                     (format t "~&NT-EDU-SPIN ~S~%"
                             (coerce (nth-value 2 (djos-system::nt-device-control device #x22210C #() :output-length 3)) 'list))
                     (format t "~&NT-EDU-LIVENESS ~X~%"
                             (first (words (nth-value 2 (djos-system::nt-device-control device #x222110 (octets #x12345678))))))
                     ;; another thread counts in a word while the driver spins, at each IRQL
                     (let* ((region (djos-system::make-memory-region 4096))
                            (word (djos-system::memory-region-address region))
                            (stop nil)
                            (counter (djos-system::make-thread
                                      (lambda ()
                                        (do () (stop)
                                          (djos-system::%mem-set32 word (logand (+ 1 (djos-system::%mem-ref32 word)) #xFFFFFFFF)))))))
                       (dolist (raise '(1 0))
                         (let ((w (words (nth-value 2 (djos-system::nt-device-control
                                                       device #x222114
                                                       (concatenate '(vector (unsigned-byte 8)) (quad raise) (quad word))
                                                       :output-length 8)))))
                           (format t "~&NT-EDU-HOLD ~D ~:[MOVED~;STILL~]~%" raise (= (first w) (second w)))))
                       (setq stop t)
                       (djos-system::join-thread counter :default nil)
                       (djos-system::destroy-memory-region region))
                     (format t "~&NT-EDU-UNLOAD ~S ~S ~S~%" (djos-system::nt-unload-driver object)
                             (djos-system::nt-devices) djos-system::*nt-interrupts*)))))
             :extra-files (list (cons "/extra/edu.sys" driver))
             :qemu-arguments '("-device" "edu")
             :timeout 300)))
      (flet ((has (line)
               "Require LINE in the edu driver's serial transcript, reporting the log on failure."
               (is (search line output) "missing ~S in:~%~A" line output)))
        (has "NT-EDU-MSI T")
        (has "NT-EDU-ATTACH 0 10000ED")
        (has "NT-EDU-FACTORIAL 5 0 120 ISR-IRQL 2 0")
        (has "NT-EDU-FACTORIAL 10 0 3628800 ISR-IRQL 2 0")
        (has "NT-EDU-TIMER (1 0)")
        (has "NT-EDU-SPIN (0 2 0)")
        (has "NT-EDU-LIVENESS EDCBA987")
        (has "NT-EDU-HOLD 1 STILL")
        (has "NT-EDU-HOLD 0 MOVED")
        (has "NT-EDU-UNLOAD T NIL NIL")))))

;;; ---- Win32 programs in ring 3 (D122)

(defun win32-ring3-lap ()
  "The ring-3 code of the Win32 personality (clc-runtime/win32.lisp), which runs in the program's
address space at the system image's base, Microsoft x64 convention.  START is the first thread's
first instruction (RSP 16-byte aligned): it calls each entry of the start table (function, RCX,
RDX, R8; the TLS callbacks and DllMain of each module with DLL_PROCESS_ATTACH), and at the entry
whose function is 0 calls the program's entry point (the entry's second word) with the PEB (third)
and passes its result to ExitProcess (fourth).  INITTERM is msvcrt's _initterm: it calls every
function pointer that is not 0 in [RCX, RDX).  QSORT is qsort(base, count, size, compare), an
insertion sort swapping elements byte by byte: both call the program back, which a system call
cannot."
  `((:label :start)
    (sub :rsp 32)
    (mov :rbx ,(+ #x7FF000000000 #x10000))   ; the start table: the system image's data page
    (:label :start-next)
    (mov :rax (@ :rbx))
    (test :rax :rax)
    (je :start-main)
    (mov :rcx (@ (+ :rbx 8)))
    (mov :rdx (@ (+ :rbx 16)))
    (mov :r8 (@ (+ :rbx 24)))
    (add :rbx 32)
    (call :rax)
    (jmp :start-next)
    (:label :start-main)
    (mov :rax (@ (+ :rbx 8)))
    (mov :rcx (@ (+ :rbx 16)))
    (call :rax)
    (mov :ecx :eax)
    (mov :rax (@ (+ :rbx 24)))
    (call :rax)
    (:label :start-stop)
    (jmp :start-stop)
    (:label :initterm)
    (push :rbx)
    (push :rsi)
    (sub :rsp 40)
    (mov :rbx :rcx)
    (mov :rsi :rdx)
    (:label :initterm-next)
    (cmp :rbx :rsi)
    (jae :initterm-done)
    (mov :rax (@ :rbx))
    (test :rax :rax)
    (je :initterm-skip)
    (call :rax)
    (:label :initterm-skip)
    (add :rbx 8)
    (jmp :initterm-next)
    (:label :initterm-done)
    (add :rsp 40)
    (pop :rsi)
    (pop :rbx)
    (ret)
    (:label :qsort)
    (push :rbx)
    (push :rsi)
    (push :rdi)
    (push :r12)
    (push :r13)
    (push :r14)
    (push :r15)
    (sub :rsp 32)
    (mov :r12 :rcx)                          ; base
    (mov :r13 :rdx)                          ; count
    (mov :r14 :r8)                           ; size
    (mov :r15 :r9)                           ; compare
    (mov :ebx 1)                             ; i
    (:label :qsort-outer)
    (cmp :rbx :r13)
    (jae :qsort-done)
    (mov :rsi :rbx)                          ; j
    (:label :qsort-inner)
    (test :rsi :rsi)
    (je :qsort-next)
    (mov :rax :rsi)
    (sub :rax 1)
    (imul :rax :r14)
    (lea :rdi (@ (+ :r12 :rax)))             ; element j-1
    (mov :rcx :rdi)
    (lea :rdx (@ (+ :rdi :r14)))             ; element j
    (call :r15)
    (test :eax :eax)
    (jle :qsort-next)
    (lea :r10 (@ (+ :rdi :r14)))
    (mov :r11 :r14)
    (:label :qsort-swap)
    (mov :al (@ :rdi))
    (mov :cl (@ :r10))
    (mov (@ :rdi) :cl)
    (mov (@ :r10) :al)
    (add :rdi 1)
    (add :r10 1)
    (sub :r11 1)
    (jne :qsort-swap)
    (sub :rsi 1)
    (jmp :qsort-inner)
    (:label :qsort-next)
    (add :rbx 1)
    (jmp :qsort-outer)
    (:label :qsort-done)
    (add :rsp 32)
    (pop :r15)
    (pop :r14)
    (pop :r13)
    (pop :r12)
    (pop :rdi)
    (pop :rsi)
    (pop :rbx)
    (ret)
    ;; CALLBACK-ENTRY (D123): the stubs of the functions that may call the program back jump here
    ;; with the call as it came (RAX the index, R10 RDX R8 R9 and the stack its arguments).  While
    ;; the system call's answer has R10 = 1, it calls RAX with RCX RDX R8 R9 (a window procedure,
    ;; say) and passes its result in R10 to system call #xFFFF, whose answer is the next step; R10 =
    ;; 0 returns RAX to the caller.
    (:label :callback-entry)
    (syscall)
    (:label :callback-check)
    (test :r10 :r10)
    (je :callback-done)
    (sub :rsp 40)
    (call :rax)
    (add :rsp 40)
    (mov :r10 :rax)
    (mov :eax #xFFFF)
    (syscall)
    (jmp :callback-check)
    (:label :callback-done)
    (ret)))

(defun win32-ring3-bytes ()
  "WIN32-RING3-LAP assembled: its octets as a list, and (label . offset) of START, INITTERM, QSORT
and CALLBACK-ENTRY."
  (multiple-value-bind (octets labels) (lap:assemble (win32-ring3-lap) :origin 0)
    (values (coerce octets 'list)
            (mapcar (lambda (l) (cons l (let ((v (if (hash-table-p labels) (gethash l labels) (cdr (assoc l labels))))) v)))
                    '(:start :initterm :qsort :callback-entry)))))

(test (win32-ring3-golden-bytes :suite clc)
  "D122: the Win32 personality's ring-3 code in clc-runtime/win32.lisp (+W-RING3-CODE+, and its
entries) is what WIN32-RING3-LAP assembles to."
  (let ((forms (with-open-file (in (merge-pathnames "clc-runtime/win32.lisp" (asdf:system-source-directory "djos-clc")))
                 (let ((*package* (find-package "DJOS-SYSTEM")))
                   (loop for form = (read in nil in)
                         until (eq form in)
                         when (and (consp form) (eq (first form) 'defparameter)
                                   (member (symbol-name (second form)) '("+W-RING3-CODE+" "+W-RING3-ENTRIES+")
                                           :test #'string=))
                           collect (cons (symbol-name (second form)) (second (third form))))))))
    (multiple-value-bind (octets entries) (win32-ring3-bytes)
      (is (equal (cdr (assoc "+W-RING3-CODE+" forms :test #'string=)) octets))
      (is (equal (cdr (assoc "+W-RING3-ENTRIES+" forms :test #'string=)) entries)))))

(defparameter *tcc*
  '(:url "https://download.savannah.gnu.org/releases/tinycc/tcc-0.9.27-win64-bin.zip"
    :sha256 "34a721949a2583fdff725312da092fa0f5f1f284b702e6f811c6954714faabb2")
  "Tiny C Compiler 0.9.27, the official win64 binary release (tcc.exe, libtcc.dll, its headers and
libraries), which D122's test runs as a Win32 program.")

(defun tcc-directory ()
  "The tcc tree of *TCC*'s archive, fetched into build/tcc/ with the host's curl (checked against
its SHA-256 every time) and unpacked once with the host's tar."
  (let* ((dir (djos-build-file "build/tcc/"))
         (zip (merge-pathnames "tcc-0.9.27-win64-bin.zip" dir))
         (tree (merge-pathnames "extract/tcc/" dir)))
    (unless (probe-file zip)
      (ensure-directories-exist zip)
      (uiop:run-program (list "curl" "-sSfL" "--max-time" "120" "-o" (uiop:native-namestring zip) (getf *tcc* :url))
                        :error-output t))
    (let ((sha (sha256-hex (read-octets-file zip))))
      (unless (string= sha (getf *tcc* :sha256))
        (delete-file zip)
        (error "~A has SHA-256 ~A; the pin says ~A." zip sha (getf *tcc* :sha256))))
    (unless (probe-file (merge-pathnames "tcc.exe" tree))
      (ensure-directories-exist (merge-pathnames "extract/" dir))
      (uiop:run-program (list "tar" "-xf" (uiop:native-namestring zip)
                              "-C" (uiop:native-namestring (merge-pathnames "extract/" dir)))
                        :error-output t))
    tree))

(defun tcc-files ()
  "The tcc tree's files as extra files under /w/tcc/, their names in lower case (libtcc lowers the
path it finds itself at): tcc.exe, libtcc.dll, include/ and lib/."
  (let* ((tree (tcc-directory)) (root (namestring tree)))
    (loop for file in (directory (merge-pathnames "**/*.*" tree))
          for name = (substitute #\/ #\\ (subseq (namestring file) (length root)))
          when (and (pathname-name file)
                    (or (member name '("tcc.exe" "libtcc.dll") :test #'string=)
                        (eql 0 (search "include/" name)) (eql 0 (search "lib/" name))))
            collect (cons (concatenate 'string "/w/tcc/" (string-downcase name))
                          (read-octets-file file)))))

(defparameter *tcc-hello*
  "#include <stdio.h>
#include <string.h>
#include <stdlib.h>

static int compare(const void *a, const void *b) { return *(const int *)a - *(const int *)b; }

int main(int argc, char **argv) {
    int v[] = {5, 3, 9, 1, 7};
    char buffer[64];
    int i;
    qsort(v, 5, sizeof v[0], compare);
    sprintf(buffer, \"%d %d %d %d %d\", v[0], v[1], v[2], v[3], v[4]);
    printf(\"hello from tcc: argc %d, sorted %s, %.3f, %s\\n\", argc, buffer, 2.0 / 3, argv[argc - 1]);
    return 42;
}
"
  "C source supplied to the guest's Win32 tcc.exe by TCC-PROGRAM.  The test runs the
resulting executable on DJOS as a separate check of the compiler's output.")

(test tcc-program
  "D122: tcc.exe, the Tiny C Compiler's official Win32 x64 build (MinGW's CRT, TLS, libtcc.dll),
runs in ring 3 on DJOS's Win32 personality: tcc -v prints its version; tcc -run compiles a C
program in memory (headers and libtcc1-64.a from C:\\tcc, msvcrt resolved with LoadLibraryA and
GetProcAddress, the code made executable with VirtualProtect) and runs it, qsort calling back into
it; tcc -o writes a PE executable to the volume, which DJOS then runs as a Win32 program too."
  (let ((output
          (boot-split
           `((in-package "DJOS-CL-USER")
             (djos-system::load-warm-modules :verbose nil)
             (djos-system::write-file-bytes "/w/hello.c" (map '(vector (unsigned-byte 8)) #'char-code ,*tcc-hello*))
             (flet ((tcc (&rest arguments)
                      (let ((code (handler-case (djos-system::run-windows-program "C:\\tcc\\tcc.exe" :arguments arguments :root "/w")
                                    (error (c) (format t "~&TCC-ERROR ~A~%" c) :error))))
                        (format t "~&TCC-EXIT ~S~%" code))))
               (tcc "-v")
               (tcc "-run" "C:\\hello.c" "world")
               (tcc "-o" "C:\\hello.exe" "C:\\hello.c")
               (format t "~&TCC-HELLO-EXE ~S~%" (probe-file "/w/hello.exe"))
               (format t "~&TCC-EXIT ~S~%"
                       (handler-case (djos-system::run-windows-program "C:\\hello.exe" :arguments '("again") :root "/w")
                         (error (c) (format t "~&TCC-ERROR ~A~%" c) :error)))
               (format t "~&TCC-FRAMES ~D~%" (djos-system::pool-frames-used))))
           :extra-files (tcc-files)
           :timeout 600)))
    ;; the programs' own lines, for the log
    (with-input-from-string (in output)
      (loop for line = (read-line in nil) while line
            when (or (search "tcc" line) (search "TCC-" line)) do (format t "~&  ~A~%" line)))
    (flet ((has (line)
             "Require LINE in the log of compilation and guest executable runs."
             (is (search line output) "missing ~S in:~%~A" line output)))
      (has "tcc version 0.9.27 (x86_64 Windows)")
      (has "hello from tcc: argc 2, sorted 1 3 5 7 9, 0.667, world")
      (has "TCC-EXIT 42")
      (has "TCC-HELLO-EXE #P\"/w/hello.exe\"")
      (has "hello from tcc: argc 2, sorted 1 3 5 7 9, 0.667, again")
      (is (not (search "TCC-ERROR" output)) "~A" output))))

(defparameter *wine*
  '(:url "https://deb.debian.org/debian/pool/main/w/wine/libwine_8.0~repack-4_amd64.deb"
    :sha256 "512b715f32fccf2ebec2b63f23d9d83394d30e27cc5570a8ef92c5d3627ef305"
    :member "./usr/lib/x86_64-linux-gnu/wine/x86_64-windows/winemine.exe"
    :winemine-sha256 "21e69100b4be9df99b877a75609f0222954349a98d3f43368117ecabdb434a13")
  "Debian's libwine 8.0~repack-4 for amd64, whose Windows half holds Wine's PE builds; D123's test
runs its winemine.exe (Wine's Minesweeper, a GUI program) as a Win32 program.")

(defun winemine-file ()
  "winemine.exe out of *WINE*'s package: the package fetched into build/wine/8.0-repack-4/ with the
host's curl, checked against its SHA-256, and the program taken out once with the host's tar (which
reads the ar archive and the xz tarball inside); the program is checked against its SHA-256 too."
  (let* ((dir (djos-build-file "build/wine/8.0-repack-4/"))
         (deb (merge-pathnames "libwine.deb" dir))
         (exe (merge-pathnames "winemine.exe" dir)))
    (flet ((check (file sha)
             "Delete FILE and signal an error if its SHA-256 differs from the pinned SHA."
             (let ((actual (sha256-hex (read-octets-file file))))
               (unless (string= actual sha)
                 (delete-file file)
                 (error "~A has SHA-256 ~A; the pin says ~A." file actual sha)))))
      (unless (probe-file exe)
        (unless (probe-file deb)
          (ensure-directories-exist deb)
          (uiop:run-program (list "curl" "-sSfL" "--max-time" "900" "-o" (uiop:native-namestring deb) (getf *wine* :url))
                            :error-output t))
        (check deb (getf *wine* :sha256))
        (let ((work (merge-pathnames "extract/" dir)))
          (ensure-directories-exist work)
          (uiop:run-program (list "tar" "-xf" (uiop:native-namestring deb) "-C" (uiop:native-namestring work) "data.tar.xz")
                            :error-output t)
          (uiop:run-program (list "tar" "-xf" (uiop:native-namestring (merge-pathnames "data.tar.xz" work))
                                  "-C" (uiop:native-namestring work) (getf *wine* :member))
                            :error-output t)
          (let ((bytes (read-octets-file (merge-pathnames (subseq (getf *wine* :member) 2) work))))
            (with-open-file (out exe :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
              (write-sequence bytes out)))
          (uiop:delete-directory-tree work :validate t)))
      (check exe (getf *wine* :winemine-sha256))
      exe)))

(defparameter *winemine-forms*
  '((in-package "DJOS-CL-USER")
    (djos-system::load-warm-modules :verbose nil)
    (djos-system::set-framebuffer-mode 640 480 (djos-system::framebuffer))
    ;; where the window's client area goes: its title on the screen's 8x16 text grid
    (djos-system::win32-registry-set "HKCU\\Software\\Microsoft\\WinMine" "Xpos" 248)
    (djos-system::win32-registry-set "HKCU\\Software\\Microsoft\\WinMine" "Ypos" 148)
    (defun winemine-client ()
      (fourth (first (djos-system::win32-windows))))
    (defun winemine-bitmap (process width height)
      (let ((found nil))
        (maphash (lambda (h object)
                   (declare (ignore h))
                   (when (and (djos-system::w-bitmap-p object)
                              (= (djos-system::w-bitmap-width object) width)
                              (= (djos-system::w-bitmap-height object) height))
                     (setq found object)))
                 (djos-system::w-gui-handles (djos-system::win32-gui (djos-system::process-win32 process))))
        found))
    (defun winemine-tile (bitmap size x y)
      ;; which SIZE x SIZE tile of BITMAP the screen shows at X, Y, or NIL
      (let ((pixels (djos-system::canvas-pixels djos-system::*w-screen*))
            (width (djos-system::canvas-width djos-system::*w-screen*))
            (tiles (djos-system::w-bitmap-pixels bitmap))
            (bw (djos-system::w-bitmap-width bitmap)))
        (dotimes (tile (floor (djos-system::w-bitmap-height bitmap) size) nil)
          (when (dotimes (row size t)
                  (unless (dotimes (i (* 4 bw) t)
                            (unless (= (aref pixels (+ (* 4 (+ (* (+ y row) width) x)) i))
                                       (aref tiles (+ (* 4 bw (+ (* tile size) row)) i)))
                              (return nil)))
                    (return nil)))
            (return tile)))))
    (defun winemine-board (process)
      (let ((mines (winemine-bitmap process 16 256)) (client (winemine-client)))
        (loop for row below 9
              collect (coerce (loop for column below 9
                                    collect (let ((tile (winemine-tile mines 16 (+ (first client) 5 (* 16 column))
                                                                       (+ (second client) 33 (* 16 row)))))
                                              (if tile (char ".12345678#F?*XMq" tile) #\~)))
                              'string))))
    (defun winemine-face (process)
      (winemine-tile (winemine-bitmap process 24 120) 24 (+ (first (winemine-client)) 65) (+ (second (winemine-client)) 5)))
    (defun winemine-cell (column row)
      (list (+ (first (winemine-client)) 5 (* 16 column) 8) (+ (second (winemine-client)) 33 (* 16 row) 8)))
    (defun winemine-sum ()
      ;; the mine field's pixels as the host's screendump has them
      (let ((client (winemine-client)) (sum 0))
        (dotimes (y 144 sum)
          (dotimes (x 144)
            (let ((p (djos-system::canvas-pixel djos-system::*w-screen* (+ (first client) 5 x) (+ (second client) 33 y))))
              (setq sum (mod (+ (* sum 31) (logand p #xFFFFFF)) 4294967296)))))))
    (defun winemine-show (label process)
      (format t "~&~A FACE ~S~%" label (winemine-face process))
      (dolist (line (winemine-board process)) (format t "~&~A |~A|~%" label line)))
    (let ((p (handler-case (djos-system::run-windows-program "C:\\winemine.exe" :root "/w" :wait nil)
               (error (c) (format t "~&WINEMINE-ERROR ~A~%" c) nil))))
      (when p
        (format t "~&IDLE ~S~%" (djos-system::win32-wait-idle p :timeout 60))
        (format t "~&WINDOWS ~S~%" (djos-system::win32-windows))
        (winemine-show "START" p)
        ;; the first click never finds a mine
        (apply #'djos-system::win32-click (winemine-cell 4 4))
        (djos-system::win32-wait-idle p)
        (winemine-show "CLICKED" p)
        ;; the mouse's pointer out of the mine field (D124)
        (djos-system::set-canvas-cursor djos-system::*w-screen* 0 0)
        (sleep 0.3)
        (format t "~&SUM ~D~%" (winemine-sum))
        (format t "~&SHOT 1~%")
        (sleep 3)
        ;; a flag on the first covered cell
        (let* ((board (winemine-board p))
               (row (position-if (lambda (line) (find #\# line)) board))
               (column (and row (position #\# (nth row board)))))
          (when row
            (apply #'djos-system::win32-click (append (winemine-cell column row) '(:button :right)))
            (djos-system::win32-wait-idle p)
            (format t "~&FLAGGED ~S~%" (char (nth row (winemine-board p)) column))))
        ;; F2: the accelerator for a new game
        (djos-system::win32-key #x71)
        (djos-system::win32-wait-idle p)
        (winemine-show "NEW" p)
        ;; the close box
        (let ((window (first (djos-system::win32-windows))))
          (djos-system::win32-click (- (third (fourth window)) 10) (+ (second (third window)) 3 8)))
        (djos-system::process-wait p)
        (format t "~&EXIT ~S~%" (djos-system::process-exit-code p))
        (format t "~&WINDOWS-AFTER ~S~%" (djos-system::win32-windows))
        (format t "~&SAVED ~S ~S ~S~%"
                (djos-system::win32-registry-value "HKCU\\Software\\Microsoft\\WinMine" "Xpos")
                (djos-system::win32-registry-value "HKCU\\Software\\Microsoft\\WinMine" "Difficulty")
                (djos-system::win32-registry-value "HKCU\\Software\\Microsoft\\WinMine" "Name1")))))
  "Guest forms for WINEMINE-PROGRAM.  Read the rendered board and face from the Win32
client bitmap and report game state, window lifetime and registry values for host checks.")

(test winemine-program
  "D123: Wine's Minesweeper (winemine.exe 8.0, a GUI program built with MinGW against ucrtbase) runs in
ring 3 on DJOS's Win32 personality: its window procedure is called back from CreateWindowExW,
DispatchMessageW and the rest; it loads its bitmaps, strings, menu and accelerators from its own
resources and draws the board with BitBlt on the screen.  A click opens cells, a right click
flags one, F2 starts a new game through the accelerator, and the close box ends the program, which
saves its settings in the registry.  The screendump shows the title and the same mine field."
  (require :sb-bsd-sockets)
  (let* ((port (djos-kernel::qemu-port 45971))
         (ppm (merge-pathnames (format nil "djos-winemine-~D.ppm" port) (uiop:temporary-directory)))
         (monitor nil) (shot nil))
    (ignore-errors (delete-file ppm))
    (let ((output (unwind-protect
                       (boot-split *winemine-forms*
                                   :extra-files (list (cons "/w/winemine.exe" (read-octets-file (winemine-file))))
                                   :timeout 300
                                   :qemu-arguments (list "-monitor" (format nil "tcp:127.0.0.1:~D,server=on,wait=off" port))
                                   :poll (lambda ()
                                           (unless monitor (ignore-errors (setq monitor (monitor-stream port))))
                                           (when (and monitor (not shot)
                                                      (search "SHOT 1" (or (ignore-errors (read-file-string *boot-serial*)) "")))
                                             (setq shot t)
                                             (format monitor "screendump ~A~%" (substitute #\/ #\\ (namestring ppm)))
                                             (finish-output monitor))))
                    (when monitor (ignore-errors (close monitor))))))
      (with-input-from-string (in output)
        (loop for line = (read-line in nil) while line
              when (or (search "WINEMINE" line) (search "DJOS:" line) (search "|" line)
                       (some (lambda (p) (eql 0 (search p line)))
                             '("IDLE" "WINDOWS" "START" "CLICKED" "SUM" "FLAGGED" "NEW" "EXIT" "SAVED")))
                do (format t "~&  ~A~%" line)))
      (flet ((has (s)
               "Check for S in the guest's Win32 log, showing the tail on failure."
               (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))
             (board (label)
               "Collect board rows in display order, stripping the guest's LABEL prefix."
               (with-input-from-string (in output)
                 (loop for line = (read-line in nil) while line
                       when (eql 0 (search (format nil "~A |" label) line))
                         collect (subseq line (1+ (length label)))))))
        (has "IDLE T")
        (has "WINDOWS ((")
        (has "\"WineMine\" (245 109 160 224) (248 148 402 330)")
        (has "START FACE 4")
        (is (equal (board "START") (make-list 9 :initial-element "|#########|")) "~S" (board "START"))
        (has "CLICKED FACE 4")
        (let ((clicked (board "CLICKED")))
          (is (= 9 (length clicked)))
          (when (= 9 (length clicked))
            (is (char/= #\# (char (nth 4 clicked) 5)) "~S" clicked)
            (is (every (lambda (line) (every (lambda (c) (find c "|#.12345678")) line)) clicked) "~S" clicked)))
        (has "FLAGGED #\\F")
        (is (equal (board "NEW") (make-list 9 :initial-element "|#########|")) "~S" (board "NEW"))
        (has "EXIT 0")
        (has "WINDOWS-AFTER NIL")
        (has "SAVED 248 0 \"Nobody\"")
        (is (not (search "WINEMINE-ERROR" output)))
        (is (not (search "DJOS lacks" output)))
        ;; the screen
        (sleep 0.5)
        (is (probe-file ppm) "no screendump")
        (when (probe-file ppm)
          (multiple-value-bind (width height rgb) (ppm-pixels ppm)
            (is (= 640 width))
            (is (= 480 height))
            (when (and (= width 640) (= height 480))
              (is (search "WineMine" (nth 7 (ppm-text-lines width height rgb))) "~S" (ppm-text-lines width height rgb))
              (let ((sum 0))
                (dotimes (y 144)
                  (dotimes (x 144)
                    (let ((i (* 3 (+ (* (+ 148 33 y) width) 248 5 x))))
                      (setq sum (mod (+ (* sum 31) (* 65536 (aref rgb i)) (* 256 (aref rgb (+ i 1))) (aref rgb (+ i 2)))
                                     4294967296)))))
                (has (format nil "SUM ~D" sum))))))))))

(defparameter *winemine-mouse-forms*
  (append
   (butlast *winemine-forms*)
   '((defvar *winemine-request* 0)
     (defun winemine-wait-mouse (test)
       ;; until TEST of the pointer's x, y and buttons holds, 3 s at most
       (let ((end (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
         (loop (when (multiple-value-call test (djos-system::mouse-position)) (return t))
               (when (> (get-internal-real-time) end) (return nil))
               (sleep 1/50))))
     (defun winemine-mouse-to (x y)
       ;; asks the host to move QEMU's mouse until the pointer is at X, Y
       (dotimes (try 20 nil)
         (multiple-value-bind (mx my) (djos-system::mouse-position)
           (when (and (= mx x) (= my y)) (return t))
           (format t "~&MOVE ~D ~D ~D~%" (incf *winemine-request*) (- x mx) (- y my))
           (winemine-wait-mouse (lambda (ax ay &rest r) (declare (ignore r)) (not (and (= ax mx) (= ay my))))))))
     (defun winemine-buttons (qemu-mask bits process)
       ;; asks the host for QEMU's buttons QEMU-MASK (1 left, 2 right, 4 middle), seen as BITS (the same)
       (format t "~&BUTTON ~D ~D~%" (incf *winemine-request*) qemu-mask)
       (winemine-wait-mouse (lambda (x y b &rest r) (declare (ignore x y r)) (= b bits)))
       (djos-system::win32-wait-idle process))
     (let ((p (handler-case (djos-system::run-windows-program "C:\\winemine.exe" :root "/w" :wait nil)
                (error (c) (format t "~&WINEMINE-ERROR ~A~%" c) nil))))
       (when p
         (format t "~&IDLE ~S~%" (djos-system::win32-wait-idle p :timeout 60))
         (format t "~&MOUSE-START ~S~%" (multiple-value-list (djos-system::mouse-position)))
         (winemine-show "START" p)
         ;; a left click on cell (4,4)
         (format t "~&AT ~S~%" (apply #'winemine-mouse-to (winemine-cell 4 4)))
         (winemine-buttons 1 1 p)
         (winemine-buttons 0 0 p)
         (winemine-show "CLICKED" p)
         ;; a right click on the first covered cell
         (let* ((board (winemine-board p))
                (row (position-if (lambda (line) (find #\# line)) board))
                (column (and row (position #\# (nth row board)))))
           (when row
             (apply #'winemine-mouse-to (winemine-cell column row))
             (winemine-buttons 2 2 p)
             (winemine-buttons 0 0 p)
             (format t "~&FLAGGED ~S~%" (char (nth row (winemine-board p)) column))))
         (multiple-value-bind (x y b packets) (djos-system::mouse-position)
           (declare (ignore b))
           (format t "~&POINTER ~D ~D~%" x y)
           (format t "~&PACKETS ~S~%" (> packets 0)))
         (sleep 0.3)
         (format t "~&SHOT 1~%")
         (sleep 2)
         ;; the close box, clicked
         (let ((window (first (djos-system::win32-windows))))
           (winemine-mouse-to (- (third (fourth window)) 10) (+ (second (third window)) 3 8)))
         (winemine-buttons 1 1 p)
         (winemine-buttons 0 0 p)
         (djos-system::process-wait p)
         (format t "~&EXIT ~S~%" (djos-system::process-exit-code p))
         (format t "~&WINDOWS-AFTER ~S~%" (djos-system::win32-windows))))))
  "Guest forms for PS2-MOUSE-WINEMINE.  Coordinate numbered movement and button requests
with the host's QEMU monitor and report cursor state, board changes and window cleanup.")

(defun mouse-requests (serial done)
  "The MOVE and BUTTON requests in the guest's SERIAL output numbered above DONE, in order:
(n kind a [b])."
  (with-input-from-string (in serial)
    (loop for line = (read-line in nil) while line
          for words = (and (or (eql 0 (search "MOVE " line)) (eql 0 (search "BUTTON " line)))
                           (ignore-errors (read-from-string (format nil "(~A)" line))))
          when (and words (integerp (second words)) (> (second words) done))
            collect (cons (second words) (cons (first words) (cddr words))))))

(test ps2-mouse-winemine
  "D124: the PS/2 mouse plays Wine's Minesweeper.  QEMU's PS/2 mouse, moved and clicked through the
monitor (mouse_move, mouse_button) as the guest asks, sends packets the driver (mouse.lisp) reads
from the i8042's aux port; the pointer, drawn over the screen, goes where they say, and its button
changes become winemine's messages: a left click opens a cell, a right click flags one, and a
click on the close box ends the program.  The screendump shows the pointer."
  (require :sb-bsd-sockets)
  (let* ((port (djos-kernel::qemu-port 45973))
         (ppm (merge-pathnames (format nil "djos-mouse-~D.ppm" port) (uiop:temporary-directory)))
         (monitor nil) (done 0) (shot nil))
    (ignore-errors (delete-file ppm))
    (let ((output (unwind-protect
                       (boot-split *winemine-mouse-forms*
                                   :extra-files (list (cons "/w/winemine.exe" (read-octets-file (winemine-file))))
                                   :timeout 300
                                   :qemu-arguments (list "-monitor" (format nil "tcp:127.0.0.1:~D,server=on,wait=off" port))
                                   :poll (lambda ()
                                           (unless monitor (ignore-errors (setq monitor (monitor-stream port))))
                                           (when monitor
                                             (let ((serial (or (ignore-errors (read-file-string *boot-serial*)) "")))
                                               (dolist (r (mouse-requests serial done))
                                                 (destructuring-bind (n kind a &optional b) r
                                                   (if (string= (symbol-name kind) "MOVE")
                                                       (format monitor "mouse_move ~D ~D~%" a b)
                                                       (format monitor "mouse_button ~D~%" a))
                                                   (finish-output monitor)
                                                   (setq done n)))
                                               (when (and (not shot) (search "SHOT 1" serial))
                                                 (setq shot t)
                                                 (format monitor "screendump ~A~%" (substitute #\/ #\\ (namestring ppm)))
                                                 (finish-output monitor))))))
                    (when monitor (ignore-errors (close monitor))))))
      (with-input-from-string (in output)
        (loop for line = (read-line in nil) while line
              when (or (search "WINEMINE" line) (search "DJOS:" line) (search "|" line)
                       (some (lambda (p) (eql 0 (search p line)))
                             '("IDLE" "MOUSE" "AT" "MOVE" "BUTTON" "FLAGGED" "POINTER" "PACKETS" "EXIT" "WINDOWS")))
                do (format t "~&  ~A~%" line)))
      (flet ((has (s)
               "Require S in the guest's mouse test log, showing the tail on failure."
               (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))
             (board (label)
               "Collect the board rows marked LABEL after the corresponding mouse action."
               (with-input-from-string (in output)
                 (loop for line = (read-line in nil) while line
                       when (eql 0 (search (format nil "~A |" label) line))
                         collect (subseq line (1+ (length label)))))))
        (has "IDLE T")
        (has "MOUSE-START (320 240 0 0)")
        (has "AT T")
        (let ((clicked (board "CLICKED")))
          (is (= 9 (length clicked)) "~S" clicked)
          (when (= 9 (length clicked))
            (is (char/= #\# (char (nth 4 clicked) 5)) "~S" clicked)))
        (has "FLAGGED #\\F")
        (has "PACKETS T")
        (has "EXIT 0")
        (has "WINDOWS-AFTER NIL")
        (is (not (search "WINEMINE-ERROR" output)))
        ;; the pointer on the screen: its black tip and the white inside of its third row
        (sleep 0.5)
        (is (probe-file ppm) "no screendump")
        (let ((at (search "POINTER " output)))
          (when (and at (probe-file ppm))
            (destructuring-bind (x y) (read-from-string (format nil "(~A)" (subseq output (+ at 8) (position #\Newline output :start at))))
              (multiple-value-bind (width height rgb) (ppm-pixels ppm)
                (declare (ignore height))
                (flet ((pixel (px py)
                         "Return the red, green and blue sample values at screen coordinate PX,PY."
                         (let ((i (* 3 (+ (* py width) px)))) (list (aref rgb i) (aref rgb (+ i 1)) (aref rgb (+ i 2))))))
                  (is (equal '(0 0 0) (pixel x y)) "tip ~S" (pixel x y))
                  (is (equal '(255 255 255) (pixel (1+ x) (+ y 2))) "inside ~S" (pixel (1+ x) (+ y 2))))))))))))
