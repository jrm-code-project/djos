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
