;;; -*- mode: lisp; -*-
;;; Foreign programs on the target: dynamically linked programs, shell scripts and files by range (D88-D93).
;;; Part of the program tests begun in clc-programs.lisp.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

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

(defun publish-rootfs-file (partial path)
  "Publish a complete cache entry, allowing another QEMU shard to finish first."
  (handler-case (unless (probe-file path) (rename-file partial path))
    (file-error (e) (unless (probe-file path) (error e)))))

(defun rootfs-tarball (pin)
  "The pinned root file system PIN, gunzipped: build/NAME/VERSION/rootfs.tar (made once from the
tarball fetched with the host's curl, which is checked against its size and SHA-256)."
  (let* ((directory (djos-build-file (format nil "build/~A/~A/" (getf pin :name "alpine") (getf pin :version))))
         (gz (merge-pathnames "rootfs.tar.gz" directory))
         (tar (merge-pathnames "rootfs.tar" directory)))
    (unless (probe-file tar)
      (ensure-directories-exist gz)
      (unless (probe-file gz)
        (uiop:with-temporary-file (:directory directory :pathname partial :type "gz")
          (uiop:run-program (list "curl" "-sSfL" "--max-time" "300" "-o" (uiop:native-namestring partial)
                                  (getf pin :url))
                            :error-output t)
          (publish-rootfs-file partial gz)))
      (let* ((bytes (read-octets-file gz)) (sha (sha256-hex bytes)))
        (unless (and (= (length bytes) (getf pin :size)) (string= sha (getf pin :sha256)))
          (delete-file gz)
          (error "~A is ~D bytes with SHA-256 ~A; the pin says ~D and ~A."
                 gz (length bytes) sha (getf pin :size) (getf pin :sha256))))
      (uiop:with-temporary-file (:directory directory :pathname partial :type "tar")
        (delete-file partial)
        (uiop:symbol-call "QL-GUNZIPPER" "GUNZIP" gz partial)
        (publish-rootfs-file partial tar)))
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

(defun run-in-root (files runs &key (size-mib 64) (memory 1024) prelude (cpus 1)
                               qemu-arguments (timeout 600))
  "Boots with FILES ((path . bytes)) on a FAT32 volume of SIZE-MIB MiB, mounted at /djos/, and runs
each of RUNS, (directory program argument ...), with /djos as the program's root (D88), after the
forms PRELUDE, with QEMU-ARGUMENTS on QEMU's command line too.  Returns the boot's output and the (program-and-arguments status text) of each run,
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
                        :timeout timeout :memory memory
                        :qemu-arguments (list* "-cpu" "max" "-smp" (princ-to-string cpus)
                                               "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring disk))
                                               "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on" qemu-arguments))))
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

(test elf-mapping-runs
  "Contiguous ELF file pages coalesce, but holes, file discontinuities, permissions and
overlapping segments remain distinct. Splitting a run preserves the remaining file offsets.
A program that is cut short is refused with an error that names it."
  (let* ((page (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0))
         (elf (djos-elf-image:elf-executable
               (list (djos-elf-image:elf-segment #x400000 (concatenate 'vector page page page))
                     (djos-elf-image:elf-segment #x407000 page)
                     (djos-elf-image:elf-segment #x403000 page)
                     (djos-elf-image:elf-segment #x404000 page :flags 4)
                     (djos-elf-image:elf-segment #x405000 page :flags 4)
                     (djos-elf-image:elf-segment #x405100 #(1) :flags 6))
               #x400000))
         (output
           (boot-split
            '((in-package "DJOS-CL-USER")
              (djos-system::load-warm-modules :verbose nil)
              (let* ((bytes (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/runs")))
                     (space (djos-system::address-space-create))
                     (p (djos-system::make-process space "/runs" nil nil nil)))
                (setf (djos-system::process/maps p) (nth-value 4 (djos-system::elf-load space bytes 0 "/runs")))
                (format t "~&RUNS ~D~%" (length (djos-system::process/maps p)))
                (format t "~&GAP ~S~%" (djos-system::sys-mprotect p #x400000 #x8000 1))
                (format t "~&SPLIT ~S~%" (djos-system::sys-mprotect p #x401000 4096 1))
                (dolist (a '(#x400fff #x401000 #x402000 #x403000 #x404000 #x405000 #x406000 #x407000))
                  (let ((v (djos-system::vma-at p a)))
                    (format t "~&PAGE ~D ~S ~S~%" (ash (- a #x400000) -12)
                            (and v (djos-system::vma/protection v))
                            (and v (djos-system::vma/source v) (djos-system::vma/offset v)))))
                (djos-system::%address-space-free space))
              ;; a damaged program is refused by name (D215)
              (format t "~&CUT ~A~%" (handler-case (djos-system::run-program "/cut") (error (c) c))))
            :extra-files (list (cons "/runs" elf) (cons "/cut" (subseq elf 0 100))))))
    (dolist (line '("RUNS 5" "GAP -12" "SPLIT 0" "PAGE 0 5 4096" "PAGE 1 1 8192"
                    "PAGE 2 5 12288" "PAGE 3 5 20480" "PAGE 4 1 24576" "PAGE 5 3 NIL"
                    "PAGE 6 NIL NIL" "PAGE 7 5 16384" "CUT /cut cannot be loaded: its headers are cut short"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 650)))))))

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

(defun linux-library-helper (interpreter libc-bytes)
  "Build the RPC executable against the pinned distribution's own libc, without host headers."
  ;; Listener disks build concurrently in different QEMU shards.
  (uiop:with-temporary-file (:pathname libc :type "so")
    (write-octets-file libc libc-bytes)
    (uiop:with-temporary-file (:pathname obj :type "o")
      (uiop:run-program (list "clang" "--target=x86_64-linux-gnu" "-c"
                              (uiop:native-namestring (djos-build-file "programs/cffi-linux.S"))
                              "-o" (uiop:native-namestring obj)) :error-output t)
      (uiop:with-temporary-file (:pathname helper)
        (uiop:run-program (list #+win32 "ld.lld.exe" #-win32 "ld.lld" "-pie" "-z" "now"
                                "--dynamic-linker" interpreter
                                "-o" (uiop:native-namestring helper) (uiop:native-namestring obj)
                                (uiop:native-namestring libc)) :error-output t)
        (cons "bin/djos-cffi" (read-octets-file helper))))))

(defun zlib-worker-files ()
  "The complete, read-only Linux root needed by libz, independent of SQLite and OpenSSL."
  (let ((files (rootfs-files *alpine-rootfs* '("lib/ld-musl-x86_64.so.1" "usr/lib/libz.so.1"))))
    (cons (linux-library-helper "/lib/ld-musl-x86_64.so.1" (cdar files)) files)))

(defun linux-library-files ()
  "The musl worker and stock distribution files, including the pinned v3.21 SQLite package."
  (let* ((files (rootfs-files *alpine-rootfs* '("usr/lib/libcrypto.so.3" "usr/lib/libssl.so.3"
                                                "etc/ssl/certs/ca-certificates.crt")))
         (dir (djos-build-file "build/alpine/3.21.3/"))
         (apk (merge-pathnames "sqlite-libs-3.48.0-r4.apk" dir))
         (sql (merge-pathnames "usr/lib/libsqlite3.so.0.8.6" dir)))
    (unless (probe-file apk)
      (uiop:run-program (list "curl" "-fsSL" "--max-time" "120" "-o" (uiop:native-namestring apk)
                              "https://dl-cdn.alpinelinux.org/alpine/v3.21/main/x86_64/sqlite-libs-3.48.0-r4.apk")
                        :error-output t))
    (unless (string= (sha256-hex (read-octets-file apk))
                     "56b55029cce8d43a67f5076e07c96b68b80b26dc412b205b7f0b5c63704ab234")
      (error "Unexpected Alpine SQLite package checksum"))
    (uiop:run-program (list "tar" "-xf" (uiop:native-namestring apk) "-C" (uiop:native-namestring dir)
                            "usr/lib/libsqlite3.so.0.8.6") :error-output t)
    (list* (cons "zlib.lisp" (read-octets-file (djos-build-file "clc-runtime/zlib.lisp")))
           (cons "data/seed" #(0))
           (cons "usr/lib/libsqlite3.so.0" (read-octets-file sql)) (append (zlib-worker-files) files))))

(defun library-script-output (files script)
  "Read the script in the guest where CFFI is defined, not in the host's packages."
  (run-in-root files nil :memory 2048 :cpus 2
               :prelude `((handler-case
                              (with-input-from-string (in ,script)
                                (let next ()
                                  (let ((form (read in nil nil)))
                                    (when form (eval form) (next)))))
                            (serious-condition (e) (format t "~&DSO ERROR ~A~%" e))))))

(test linux-library-cages
  "Use stock DSOs, not test doubles, through the public CFFI package in a Linux process."
  (let* ((script (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" "programs/cffi-linux-test.lisp")))
         (files (cons (cons "usr/lib/fixture.so" (cffi-test-library "gnu")) (linux-library-files)))
         (output (library-script-output files script)))
    (dolist (line '("DSO MISSING T" "DSO HANDLE #<" "DSO ZLIB 3421780262 1.3.1"
                    "DSO ZLIB ROUNDTRIP T T" "DSO ZLIB ERRORS -5 -3" "DSO SQL 42"
                    "DSO DENIED T" "DSO DISK 73" "DSO BUSY 5"
                    "DSO OVERLAP 11 10" "DSO TLS T" "DSO SHA T" "DSO RANDOM T"
                    "DSO SSL T" "DSO CALLBACK 81 201 13.0d0" "DSO FAULT 6" "DSO END 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 850)))))))

(test glibc-library-cage
  "Use the same RPC source with Ubuntu's versioned glibc and unmodified libssl."
  (let* ((files (rootfs-files *ubuntu-rootfs* '("usr/lib/x86_64-linux-gnu/libc.so.6" "lib64/ld-linux-x86-64.so.2"
                                                "usr/lib/x86_64-linux-gnu/libssl.so.3" "usr/lib/x86_64-linux-gnu/libcrypto.so.3")))
         (helper (linux-library-helper "/lib64/ld-linux-x86-64.so.2" (cdar files)))
         (output (library-script-output
                  (cons helper files)
                  "(cffi:load-foreign-library \"libssl.so.3\" :linux-root \"/djos\")
                   (format t \"~&DSO VERSION ~A~%\" (cffi:foreign-funcall \"OpenSSL_version\" :int 0 :string))
                   (cffi:close-foreign-library \"libssl.so.3\")")))
    (is (search "DSO VERSION OpenSSL 3." output) "~A" (subseq output (max 0 (- (length output) 850))))
    (is (search "FRAMES 0 0" output))))

(test tls-reset-while-kept
  "D210: what hung the chatbot.  An HTTPS client's kept connection has been reset; from the error's handler, on top
of the write that failed, it closes the TLS stream with :ABORT and opens another.  Against OpenSSL's s_server on the
host, which answers each line reversed: the close sends nothing and signals nothing, and the new connection answers."
  (let ((openssl (host-openssl)))
    (if (null openssl)
        (skip "no openssl on the host")
        (let* ((directory (merge-pathnames (format nil "djos-pki-~36R/" (random (expt 36 8) (make-random-state t))) (uiop:temporary-directory)))
               ;; s_server serves one connection at a time, and nobody tells it of the reset
               (ports (list (unused-tcp-port) (unused-tcp-port)))
               (servers '()))
          (ensure-directories-exist directory)
          (make-test-pki openssl directory)
          (unwind-protect
               (let ((root (rootfs-files *alpine-rootfs* '("lib/ld-musl-x86_64.so.1" "usr/lib/libcrypto.so.3" "usr/lib/libssl.so.3"))))
                 (dolist (port ports)
                   (push (uiop:launch-program (list openssl "s_server" "-accept" (princ-to-string port) "-rev" "-quiet"
                                                    "-cert" "leaf-rsa.pem" "-key" "leaf-rsa.key")
                                              :directory (uiop:native-namestring directory) :output nil :error-output nil :input :stream)
                         servers))
                 (sleep 1)
                 (let ((output
                         (run-in-root
                          (list* (linux-library-helper "/lib/ld-musl-x86_64.so.1" (cdar root))
                                 (cons "etc/ssl/certs/ca-certificates.crt" (read-octets-file (merge-pathnames "ca-rsa.pem" directory)))
                                 (cons "client.lisp" (read-octets-file (djos-build-file "ql-overrides/cl+ssl/client.lisp")))
                                 root)
                          nil :memory 2048 :cpus 2 :timeout 90 :qemu-arguments *qemu-network-arguments*
                          :prelude
                          `(,@*connection-reset-forms*
                            (load "/djos/client.lisp")
                            (set (intern "*LINUX-ROOT*" "CL+SSL") "/djos")
                            (djos-system::network-start)
                            (handler-case
                                (let ((socket nil))
                                  (flet ((connect (port)
                                           (setq socket (djos-system::open-tcp-stream "10.0.2.2" port))
                                           (funcall (intern "MAKE-SSL-CLIENT-STREAM" "CL+SSL") socket :hostname "localhost")))
                                    (let ((stream (connect ,(first ports))))
                                      (format t "~&FIRST ~S~%" (ask stream "first"))
                                      (reset-connection (djos-system::tcp-stream/connection socket))
                                      (multiple-value-bind (answer stream)
                                          (ask-again stream (djos-system::tcp-stream/connection socket) "second"
                                                     (lambda () (connect ,(second ports))))
                                        (format t "~&AGAIN ~S~%" answer)
                                        (close stream)
                                        (format t "~&CLOSED ~S~%" (open-stream-p stream))))))
                              (serious-condition (e) (format t "~&TLS ERROR ~A~%" e)))))))
                   (check-guest-lines output "FIRST \"tsrif\""
                                      (format nil "BROKEN TCP connection to 10.0.2.2:~D reset by the peer. LOCKS (NIL NIL)" (first ports))
                                      "ABORT (T NIL)" "AGAIN \"dnoces\"" "CLOSED NIL")
                   (is (not (search "TLS ERROR" output)) "~A" output)))
            (dolist (server servers) (ignore-errors (uiop:terminate-process server :urgent t)))
            (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))))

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
