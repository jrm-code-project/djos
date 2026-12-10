;;; -*- mode: lisp; -*-
;;; Quicklisp for DJOS, on the host (DECISIONS.md D44): the Quicklisp client downloaded from
;;; beta.quicklisp.org and cross-compiled by CLC into native FASLs for the target.
;;;
;;; The client is the release quicklisp.sexp names (client-info: the tar's URL, size and MD5); it is
;;; kept in build/quicklisp/VERSION/ and fetched only when missing, so later builds work offline.
;;; Each client file becomes one unit, compiled as the target's COMPILE-FILE would (each form read
;;; after the one before it is processed, the target's *FEATURES*) and then loaded into the host,
;;; as ASDF would load it before compiling the next (later files' macros and load-time forms use
;;; what earlier ones define).  The DJOS port is ql-djos-setup.lisp and ql-djos.lisp.  The host has Quicklisp loaded too, under the same package names: while the client is
;;; compiled, the host's QL-* packages are renamed out of the way, so the compile-time effects of the
;;; client's DEFPACKAGEs and EVAL-WHENs land in fresh packages, which are deleted afterwards.

(in-package "DJOS-CLC-TEST")

(defparameter *quicklisp-client-info-url* "http://beta.quicklisp.org/client/quicklisp.sexp"
  "The current client's client-info (Quicklisp's subscription URL).")

(defparameter *quicklisp-client-files*
  '("package" "utils" "config" "impl" "impl-util" "network" "progress" "http" "deflate" "minitar" "cdb"
    "dist" "setup" "client" "fetch-gzipped" "client-info" "client-update" "dist-update" "misc"
    "local-projects")
  "The client's files, in quicklisp.asd's order, without bundle.lisp (BUNDLE-SYSTEMS): it reads
bundle-template.lisp, beside its own source, when it loads.")

(defun quicklisp-cache-directory ()
  (merge-pathnames "build/quicklisp/" (asdf:system-source-directory "djos-clc")))

(defun host-fetch (url file)
  "Fetches URL to FILE with the host's Quicklisp (plain HTTP); returns FILE."
  (ensure-directories-exist file)
  (funcall (find-symbol "FETCH" "QL-HTTP") url file :quietly t)
  file)

(defun read-sexp-file (file)
  (with-open-file (in file)
    (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
      (read in))))

(defun md5-hex (file)
  (require :sb-md5)
  (format nil "~(~{~2,'0X~}~)" (coerce (funcall (find-symbol "MD5SUM-FILE" "SB-MD5") file) 'list)))

(defun quicklisp-client-info (&key refresh)
  "The client-info plist of the Quicklisp client, from the cache (fetched when missing or REFRESH)."
  (let ((file (merge-pathnames "client-info.sexp" (quicklisp-cache-directory))))
    (when (or refresh (not (probe-file file)))
      (host-fetch *quicklisp-client-info-url* file))
    (read-sexp-file file)))

(defun cached-checked-file (spec relative)
  "The file SPEC (a client-info plist: :URL, :SIZE, :MD5) describes, in the cache at RELATIVE,
fetched and checked when missing."
  (let ((file (merge-pathnames relative (quicklisp-cache-directory))))
    (unless (probe-file file)
      (let ((partial (make-pathname :type "part" :defaults file)))
        (host-fetch (getf spec :url) partial)
        (let ((size (with-open-file (in partial :element-type '(unsigned-byte 8)) (file-length in)))
              (md5 (md5-hex partial)))
          (unless (and (eql size (getf spec :size)) (string-equal md5 (getf spec :md5)))
            (delete-file partial)
            (error "~A is ~D bytes with MD5 ~A; client-info says ~D and ~A."
                   (getf spec :url) size md5 (getf spec :size) (getf spec :md5))))
        (rename-file partial file)))
    file))

(defun quicklisp-client-tar (&key refresh)
  "The pathname of the client's tar, in the cache under its version, fetched and checked (size, MD5)
when missing."
  (let ((info (quicklisp-client-info :refresh refresh)))
    (cached-checked-file (getf info :client-tar) (format nil "~A/quicklisp.tar" (getf info :version)))))

(defun djos-fallback (not-implemented djos-form why)
  "A patch putting #+DJOS DJOS-FORM before UIOP's (NOT-IMPLEMENTED-ERROR ...) form NOT-IMPLEMENTED,
which stays for other implementations: the reader conditional before it, #-(OR ...), then reads
DJOS's form."
  (list not-implemented (format nil "#+djos ~A #-djos ~A" djos-form not-implemented) why))

(defparameter *asdf-patches*
  (list '("(or (featurep '(:or :unix :cygwin)) (os-macosx-p))"
          "(or (featurep '(:or :unix :cygwin :djos)) (os-macosx-p))"
          "OS-UNIX-P: DJOS's pathnames are Unix's (no devices, / between directories).")
        '("#-(or abcl allegro clasp clisp clozure cmucl cormanlisp ecl gcl genera lispworks mcl mkcl sbcl scl xcl)
(error \"ASDF is not supported on your implementation. Please help us port it.\")"
          "#-(or abcl allegro clasp clisp clozure cmucl cormanlisp djos ecl gcl genera lispworks mcl mkcl sbcl scl xcl)
(error \"ASDF is not supported on your implementation. Please help us port it.\")"
          "UIOP/COMMON-LISP: DJOS is an implementation UIOP supports.")
        '("(:lwpe :lispworks-personal-edition) (:lw :lispworks)
       :mcl :mkcl :sbcl :scl (:smbx :symbolics) :xcl)))"
          "(:lwpe :lispworks-personal-edition) (:lw :lispworks)
       :mcl :mkcl :sbcl :scl (:smbx :symbolics) :xcl :djos)))"
          "IMPLEMENTATION-TYPE: :DJOS.")
        '("       :unix
       :genera)))"
          "       :unix
       :genera :djos)))"
          "OPERATING-SYSTEM: :DJOS (DJOS is its own operating system).")
        '("#+(or abcl clasp clozure cmucl ecl genera lispworks mcl mkcl sbcl scl xcl) (machine-instance)"
          "#+(or abcl clasp clozure cmucl djos ecl genera lispworks mcl mkcl sbcl scl xcl) (machine-instance)"
          "HOSTNAME: MACHINE-INSTANCE.")
        (djos-fallback "(not-implemented-error 'getenv)" "nil" "DJOS has no environment variables.")
        (djos-fallback "(not-implemented-error 'getcwd)" "*default-pathname-defaults*"
                       "The current directory is *DEFAULT-PATHNAME-DEFAULTS*, as on ABCL.")
        (djos-fallback "(not-implemented-error 'chdir)" "(setf *default-pathname-defaults* (truename x))"
                       "The current directory is *DEFAULT-PATHNAME-DEFAULTS*, as on ABCL.")
        (djos-fallback "(not-implemented-error 'delete-empty-directory \"(on your platform)\")"
                       "(djos-system::delete-directory directory-pathname)" "fat.lisp's DELETE-DIRECTORY.")
        (djos-fallback "(not-implemented-error 'quit \"(called with exit code ~S)\" code)"
                       "(progn code (djos-system::quit))" "Leaves the listener (system.lisp).")
        (djos-fallback "(not-implemented-error 'raw-command-line-arguments)" "nil"
                       "DJOS programs have no command line."))
  "Changes made to asdf.lisp's text before it is compiled for DJOS (DECISIONS.md D57): (old new why)
each; OLD must occur exactly once.")

(defun patch-text (text patches)
  (dolist (patch patches text)
    (destructuring-bind (old new why) patch
      (declare (ignore why))
      (let ((at (search old text)))
        (unless (and at (null (search old text :start2 (+ at 1))))
          (error "The patch ~S does not match exactly once." old))
        (setq text (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old)))))))))

(defun quicklisp-asdf-source ()
  "The text of the asdf.lisp the Quicklisp client's client-info names (ASDF and UIOP in one file),
from the cache under ASDF's version, fetched and checked when missing."
  (let* ((spec (getf (quicklisp-client-info) :asdf))
         (version (let ((url (getf spec :url))) ; .../asdf/3.2.1/asdf.lisp
                    (subseq url (+ 1 (position #\/ url :end (position #\/ url :from-end t) :from-end t))
                            (position #\/ url :from-end t)))))
    (patch-text (remove #\Return (uiop:read-file-string (cached-checked-file spec (format nil "asdf/~A/asdf.lisp" version))
                                                        :external-format :utf-8))
                *asdf-patches*)))

(defun tar-members (bytes)
  "The regular files of the tar BYTES (ustar or old format): a list of (name . bytes)."
  (flet ((field (start length)
           (let ((end (or (position 0 bytes :start start :end (+ start length)) (+ start length))))
             (map 'string #'code-char (subseq bytes start end))))
         (octal (start length)
           (let ((text (string-trim '(#\Space #\Nul) (map 'string #'code-char (subseq bytes start (+ start length))))))
             (if (string= text "") 0 (parse-integer text :radix 8)))))
    (loop with offset = 0
          while (and (<= (+ offset 512) (length bytes)) (plusp (aref bytes offset)))
          for name = (let ((prefix (field (+ offset 345) 155)) (name (field offset 100)))
                       (if (and (string= (field (+ offset 257) 5) "ustar") (plusp (length prefix)))
                           (format nil "~A/~A" prefix name)
                           name))
          for size = (octal (+ offset 124) 12)
          for type = (code-char (aref bytes (+ offset 156)))
          when (member type '(#\0 #\Nul))
            collect (cons name (subseq bytes (+ offset 512) (+ offset 512 size)))
          do (incf offset (+ 512 (* 512 (ceiling size 512)))))))

(defun quicklisp-client-sources (&key refresh)
  "The client's files: an alist from a file's name without directory or type (\"http\") to its text."
  (let ((bytes (with-open-file (in (quicklisp-client-tar :refresh refresh) :element-type '(unsigned-byte 8))
                 (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence v in) v))))
    (loop for (name . data) in (tar-members bytes)
          when (string-equal (pathname-type name) "lisp")
            collect (cons (pathname-name name) (remove #\Return (sb-ext:octets-to-string data :external-format :utf-8))))))

(defun asdf-sections (text)
  "asdf.lisp's TEXT in sections, each one unit: it is a concatenation of UIOP's and ASDF's files,
separated by lines of ;;;; -----, and one unit for the whole is more than a COFF section's 65535
relocations.  Each section after the first begins with the last IN-PACKAGE before it (CLC binds
*PACKAGE* per unit, and some sections begin in the middle of a file).  A list of (name . text)."
  (let ((starts (list 0)) (marker (format nil "~%;;;; -----")))
    (loop for at = (search marker text :start2 (+ (first starts) 1))
          while at do (push (+ at 1) starts))
    (setq starts (nreverse starts))
    (loop for (start end) on starts
          for i from 1
          collect (let* ((package-at (search (format nil "~%(in-package ") text :from-end t :end2 start))
                         (prefix (if package-at
                                     (subseq text (+ package-at 1) (+ 1 (position #\) text :start package-at)))
                                     "")))
                    (cons (format nil "asdf-~2,'0D" i)
                          (concatenate 'string prefix (string #\Newline) (subseq text start end)))))))

(defun quicklisp-host-package-p (package)
  "True for the host's Quicklisp packages, and for its ASDF and UIOP packages: the client's files read
ASDF's names as the target's, and compiling asdf.lisp defines UIOP's functions at compile time,
which must not replace the running host's."
  (let ((name (package-name package)))
    (or (eql 0 (search "QL-" name)) (string= name "QUICKLISP-CLIENT") (string= name "QUICKLISP")
        (eql 0 (search "ASDF" name)) (eql 0 (search "UIOP" name))
        (member "ASDF" (package-nicknames package) :test #'string=))))

(defun call-with-host-quicklisp-aside (thunk)
  "Calls THUNK with the host's Quicklisp packages renamed (%HOST-name, no nicknames); afterwards
deletes every package made meanwhile and gives the host's their names back."
  (let ((before (list-all-packages)) (saved '()))
    (dolist (p before)
      (when (quicklisp-host-package-p p)
        (push (list p (package-name p) (package-nicknames p)) saved)
        (rename-package p (format nil "%HOST-~A" (package-name p)) '())))
    (unwind-protect (funcall thunk)
      (let ((made (set-difference (list-all-packages) before)))
        ;; packages that use each other go in any order: unuse first
        (dolist (p made) (dolist (u (package-use-list p)) (unuse-package u p)))
        (dolist (p made)
          (handler-bind ((error (lambda (c) (let ((r (find-restart 'continue c))) (when r (invoke-restart r))))))
            (delete-package p))))
      (dolist (s saved) (rename-package (first s) (second s) (third s))))))

(defun cross-compile-source (name text)
  "The COFF object of TEXT, a file of Common Lisp for the target, compiled by CLC as the target's
COMPILE-FILE would: each form read after the one before it is processed, with the target's features,
starting in COMMON-LISP-USER, its macros compiled for the target too (ASDF's DEFSYSTEM is used there)."
  (let ((*features* *target-features*)
        (djos-clc::*dump-macros* t)
        (*package* (find-package "DJOS-CL-USER"))
        (*read-default-float-format* 'single-float)
        (*gensym-counter* 0))
    (with-input-from-string (in text)
      (djos-clc::unit-object-bytes (lambda ()
                                     (let ((form (read in nil in)))
                                       (if (eq form in) (values nil t) (values form nil))))
                                   :name (string-upcase name)))))

(defun host-load-source (text)
  "Loads TEXT, a file of Common Lisp for the target, into the host, with the target's features,
starting in COMMON-LISP-USER (the host's DJOS-CL-USER): what ASDF does between files, so that the
next file's macros find the functions and variables this one defines (Quicklisp's DEFINTERFACE
records each interface in *INTERFACES* when it expands)."
  (let ((*features* *target-features*)
        (*package* (find-package "DJOS-CL-USER"))
        (*read-default-float-format* 'single-float))
    (with-input-from-string (in text)
      (handler-bind ((warning #'muffle-warning))
        (load in)))))

(defun cross-compile-units (sources)
  "SOURCES, a list of (name text host-load-p), each compiled by CROSS-COMPILE-SOURCE and then, when
HOST-LOAD-P, loaded into the host: a list of (name . COFF bytes).  ASDF's sections are not loaded:
compiling them gave the host what the files after them need (their EVAL-WHENs, packages and macros)."
  (loop for (name text host-load-p) in sources
        collect (prog1 (cons name (cross-compile-source name text))
                  (when host-load-p (host-load-source text)))))

(defun quicklisp-info-source ()
  "The source of package QL-INFO, which the client's quicklisp.asd defines (not a file of its own):
its *VERSION*, the client's version, goes in the User-Agent of Quicklisp's HTTP requests."
  (format nil "(defpackage \"QL-INFO\" (:use \"COMMON-LISP\") (:export \"*VERSION*\"))~%~
               (defvar ql-info:*version* ~S)~%"
          (getf (quicklisp-client-info) :version)))

(defvar *quicklisp-units* nil "QUICKLISP-UNITS' result, once per session.")

(defun quicklisp-units ()
  "QL-INFO, ASDF (and UIOP) in sections, the client's files and the DJOS port (ql-djos-setup.lisp
after package.lisp, ql-djos.lisp last), cross-compiled: a list of (name . COFF bytes)."
  (or *quicklisp-units*
      (setq *quicklisp-units* (compile-quicklisp-units))))

(defun compile-quicklisp-units ()
  (split-runtime)                       ; the runtime's macros, for the compiler
  (let ((sources (quicklisp-client-sources))
        (asdf (asdf-sections (quicklisp-asdf-source)))
        (setup (port-source "ql-djos-setup"))
        (port (port-source "ql-djos")))
    (call-with-host-quicklisp-aside
     (lambda ()
       (cross-compile-units
        (append (list (list "ql-info" (quicklisp-info-source) t))
                (loop for (name . text) in asdf collect (list name text nil))
                (loop for name in *quicklisp-client-files*
                      collect (list name (or (cdr (assoc name sources :test #'string=))
                                             (error "The Quicklisp client has no ~A.lisp." name))
                                    t)
                      ;; QL-SETUP, which the files after package.lisp use as they load
                      when (string= name "package")
                        collect (list "ql-djos-setup" setup t))
                (list (list "ql-djos" port t))))))))

(defun port-source (name)
  (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" (format nil "~A.lisp" name))))

(defvar *quicklisp-compiler-fasl* nil
  "The stage-0 compiler as a FASL bundle, made once per session.")

(defun quicklisp-initrd-files (units)
  "UNITS as initrd files that genesis loads in order, after the runtime and the stage-0 compiler
(/warm/compiler.fasl: COMPILE-FILE is native, so ASDF writes native FASLs): /boot/ql-NN-name.fasl."
  (unless *quicklisp-compiler-fasl*
    (split-runtime)                     ; the runtime's macros first: the compiler's unit uses them
    (setf *quicklisp-compiler-fasl* (fasl-bundle (list (host-compiler-unit)))))
  (cons (cons "/warm/compiler.fasl" *quicklisp-compiler-fasl*)
        (loop for (name . bytes) in units for i from 1
              collect (cons (format nil "/boot/ql-~2,'0D-~A.fasl" i name) (fasl-bundle (list bytes))))))

(defun quicklisp-genesis-files ()
  "The Quicklisp units (ASDF and UIOP, the client, the DJOS port) as initrd files of a genesis disk,
which carries the stage-0 compiler already: genesis loads them after it, before the listener."
  (rest (quicklisp-initrd-files (quicklisp-units))))

(in-suite clc-qemu)

(test quicklisp-http-fetch
  "The Quicklisp client's network files, downloaded and cross-compiled on the host, load on the
target after the runtime; with the DJOS port, QL-HTTP:FETCH downloads Quicklisp's dist file over
the network.  Needs the host to reach beta.quicklisp.org."
  (if (not (host-resolves? "beta.quicklisp.org"))
      (skip "the host cannot resolve beta.quicklisp.org")
      (let ((output (boot-split '((djos-system::network-start)
                                  (funcall (intern "FETCH" "QL-HTTP") "http://beta.quicklisp.org/dist/quicklisp.txt"
                                           "/tmp/quicklisp.txt")
                                  (with-open-file (s "/tmp/quicklisp.txt")
                                    (format t "~&QLFIRST ~A~%" (read-line s))))
                                :timeout 300 :memory 2048 :dma-pool-bytes *selfhost-dma-pool-bytes*
                                :qemu-arguments *qemu-network-arguments*
                                :extra-files (quicklisp-initrd-files (quicklisp-units)))))
        (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
          (has (format nil "DJOS: fasloaded /boot/ql-~2,'0D-ql-djos.fasl" (length (quicklisp-units))))
          (has "QLFIRST name: quicklisp")
          (has "DJOS: compiled code returned")))))

(test asdf-load-system
  "ASDF and UIOP on the target (with the Quicklisp client's units and the compiler): ASDF identifies
DJOS, finds a system through *CENTRAL-REGISTRY* in the volume in memory, compiles its files (a
package, then a macro and a function using it) into native FASLs under its output translations in
/home/.cache/ and loads them; LOAD-SYSTEM again finds nothing to do."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (flet ((asdf (name &rest arguments) (apply (find-symbol name "ASDF") arguments))
                          (uiop (name &rest arguments) (apply (find-symbol name "UIOP") arguments)))
                     (format t "~&ASDF ~A ~S ~A~%" (asdf "ASDF-VERSION") (uiop "DETECT-OS") (uiop "IMPLEMENTATION-IDENTIFIER"))
                     (ensure-directories-exist "/src/hello/")
                     (with-open-file (s "/src/hello/hello.asd" :direction :output)
                       (write-string "(asdf:defsystem \"hello\" :components ((:file \"package\") (:file \"hello\" :depends-on (\"package\"))))" s))
                     (with-open-file (s "/src/hello/package.lisp" :direction :output)
                       (write-string "(defpackage \"HELLO\" (:use \"COMMON-LISP\") (:export \"GREET\"))" s))
                     (with-open-file (s "/src/hello/hello.lisp" :direction :output)
                       (write-string "(in-package \"HELLO\") (defmacro twice (x) `(list ,x ,x)) (defun greet () (twice :hello))" s))
                     (push #p"/src/hello/" (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
                     (format t "~&FOUND ~A~%" (asdf "COMPONENT-NAME" (asdf "FIND-SYSTEM" "hello")))
                     (format t "~&LOADED ~S~%" (asdf "LOAD-SYSTEM" "hello"))
                     (format t "~&GREET ~S~%" (funcall (find-symbol "GREET" "HELLO")))
                     (format t "~&OUTPUT ~S~%" (mapcar #'namestring (directory "/home/.cache/**/*.fasl")))
                     ;; the compiler is loaded, so COMPILE-FILE wrote native FASLs, and LOAD linked them
                     (format t "~&NATIVE ~S~%"
                             (mapcar (lambda (file)
                                       (with-open-file (s file :element-type '(unsigned-byte 8))
                                         (let ((head (make-array 4 :element-type '(unsigned-byte 8))))
                                           (read-sequence head s)
                                           (map 'string #'code-char head))))
                                     (directory "/home/.cache/**/*.fasl")))
                     (format t "~&AGAIN ~S~%" (asdf "LOAD-SYSTEM" "hello"))))
                 :timeout 600 :memory 2048 :dma-pool-bytes *selfhost-dma-pool-bytes*
                 :extra-files (quicklisp-initrd-files (quicklisp-units)))))
    (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "ASDF 3.2.1 :OS-UNIX djos-0.1-djos-x64")
      (has "FOUND hello")
      (has "LOADED T")
      (has "GREET (:HELLO :HELLO)")
      (has "OUTPUT (\"/home/.cache/common-lisp/djos-0.1-djos-x64/src/hello/hello.fasl\" \"/home/.cache/common-lisp/djos-0.1-djos-x64/src/hello/package.fasl\")")
      (has "NATIVE (\"LFB1\" \"LFB1\")")
      (has "AGAIN T")
      (has "DJOS: compiled code returned"))))

(test quicklisp-setup
  "The whole Quicklisp client with ASDF on the target: QL:SETUP installs the Quicklisp dist into
/quicklisp/ (its distinfo, then the release and system indexes as CDB files); ENSURE-INSTALLED
downloads a release's .tgz, gunzips and untars it; QUICKLOAD loads it with ASDF, and its functions
work.  Needs the host to reach beta.quicklisp.org."
  (if (not (host-resolves? "beta.quicklisp.org"))
      (skip "the host cannot resolve beta.quicklisp.org")
      (let ((output (boot-split '((flet ((ql (name package &rest arguments)
                                           (apply (find-symbol name package) arguments)))
                                    (djos-system::network-start)
                                    (format t "~&SETUP ~S~%" (ql "SETUP" "QUICKLISP-CLIENT"))
                                    (format t "~&DISTS ~S~%" (mapcar (find-symbol "NAME" "QL-DIST") (ql "ALL-DISTS" "QL-DIST")))
                                    (let ((system (ql "FIND-SYSTEM" "QL-DIST" "alexandria")))
                                      (format t "~&SYSTEM ~A~%" (ql "NAME" "QL-DIST" system))
                                      (ql "ENSURE-INSTALLED" "QL-DIST" (ql "RELEASE" "QL-DIST" "alexandria"))
                                      (let ((file (ql "INSTALLED-ASDF-SYSTEM-FILE" "QL-DIST" system)))
                                        (format t "~&ASD ~A ~S~%" (file-namestring file) (and (probe-file file) t))
                                        (with-open-file (s file) (format t "~&ASD-FORM ~S~%" (car (read s))))))
                                    (format t "~&QUICKLOAD ~S~%" (ql "QUICKLOAD" "QUICKLISP-CLIENT" "alexandria" :silent t))
                                    (format t "~&FLATTEN ~S~%" (funcall (find-symbol "FLATTEN" "ALEXANDRIA") '((1 (2)) 3)))))
                                :timeout 900 :memory 2048 :dma-pool-bytes *selfhost-dma-pool-bytes*
                                :qemu-arguments *qemu-network-arguments*
                                :extra-files (quicklisp-initrd-files (quicklisp-units)))))
        (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
          (has "SETUP T")
          (has "DISTS (\"quicklisp\")")
          (has "SYSTEM alexandria")
          (has "ASD alexandria.asd T")
          (has "ASD-FORM DEFSYSTEM")
          (has "QUICKLOAD (\"alexandria\")")
          (has "FLATTEN (1 2 3)")
          (has "DJOS: compiled code returned")))))

(defun quicklisp-volume-boot (disk forms &key network)
  "Boots the Quicklisp units with DISK (an LFS image file) as a virtio-blk disk, mounts it, runs
FORMS (in DJOS-CL-USER, with the function QL as in QUICKLISP-SETUP) and unmounts; the serial output."
  (boot-split `((in-package "DJOS-CL-USER")
                (flet ((ql (name package &rest arguments)
                         (apply (find-symbol name package) arguments))
                       (fasls ()
                         ;; how many, the latest write date, and how many are native (the bundle magic)
                         (let ((files (directory "/data/cache/**/*.fasl")))
                           (format t "~&FASLS ~D ~D ~D~%" (length files)
                                   (reduce #'max files :key #'file-write-date :initial-value 0)
                                   (count-if (lambda (file)
                                               (with-open-file (s file :element-type '(unsigned-byte 8))
                                                 (let ((head (make-array 4 :element-type '(unsigned-byte 8))))
                                                   (read-sequence head s)
                                                   (equalp head #(76 70 66 49)))))
                                             files)))))
                  (format t "~&MOUNTED ~S~%" (djos-system::mount-disks))
                  ,@(when network '((djos-system::network-start)))
                  (format t "~&HOME ~A~%" (ql "USE-VOLUME" "QUICKLISP-CLIENT" "/data/"))
                  ,@forms
                  (let ((start (get-internal-real-time)))
                    (format t "~&QUICKLOAD ~S~%" (ql "QUICKLOAD" "QUICKLISP-CLIENT" "alexandria" :silent t))
                    (format t "~&QUICKLOAD-MS ~D~%" (round (* 1000 (- (get-internal-real-time) start))
                                                           internal-time-units-per-second)))
                  (format t "~&FLATTEN ~S~%" (funcall (find-symbol "FLATTEN" "ALEXANDRIA") '((1 (2)) 3)))
                  ;; a second QUICKLOAD in the session: ASDF checks every file's date again
                  (let ((start (get-internal-real-time)))
                    (ql "QUICKLOAD" "QUICKLISP-CLIENT" "alexandria" :silent t)
                    (format t "~&QUICKLOAD-AGAIN-MS ~D~%" (round (* 1000 (- (get-internal-real-time) start))
                                                                 internal-time-units-per-second)))
                  (fasls)
                  (djos-system::unmount)))
              :timeout 900 :memory 2048 :dma-pool-bytes *selfhost-dma-pool-bytes*
              :qemu-arguments (append (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring disk))
                                            "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on")
                                      (and network *qemu-network-arguments*))
              :extra-files (quicklisp-initrd-files (quicklisp-units))))

(test quicklisp-volume
  "Quicklisp's home and ASDF's FASL cache on a mounted LFS volume (D59): the first boot installs the
dist and alexandria there and compiles it into native FASLs (D61); the second, with no network,
quickloads it from the volume without compiling anything.  Needs the host to reach beta.quicklisp.org."
  (if (not (host-resolves? "beta.quicklisp.org"))
      (skip "the host cannot resolve beta.quicklisp.org")
      (let ((disk (merge-pathnames (format nil "djos-ql-volume-~D.img" (random 1000000 (make-random-state t)))
                                   (uiop:temporary-directory))))
        (write-octets-file disk (lfs-image-bytes 32768 '() :label "data"))
        (unwind-protect
             (let* ((first (quicklisp-volume-boot disk '() :network t))
                    (second (quicklisp-volume-boot
                             disk '((format t "~&INSTALLED ~S~%"
                                     (mapcar (find-symbol "NAME" "QL-DIST")
                                             (ql "INSTALLED-RELEASES" "QL-DIST" (ql "DIST" "QL-DIST" "quicklisp")))))))
                    (fasls (lambda (output)
                             (let ((p (search "FASLS " output)))
                               (and p (with-input-from-string (s output :start (+ p 6))
                                        (list (read s) (read s) (read s))))))))
               (dolist (output (list first second))
                 (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
                   (has "(LFS \"data\", 128 MiB")
                   (has "HOME /data/quicklisp/")
                   (has "QUICKLOAD (\"alexandria\")")
                   (has "FLATTEN (1 2 3)")
                   (has "DJOS: unmounted /data/")
                   (has "DJOS: compiled code returned")))
               (is (search "INSTALLED (\"alexandria\")" second) "~A" (subseq second (max 0 (- (length second) 3000))))
               (is (plusp (or (first (funcall fasls first)) 0)) "no FASLs in the cache")
               (is (eql (first (funcall fasls first)) (third (funcall fasls first)))
                   "not every FASL is native: ~S" (funcall fasls first))
               (is (equal (funcall fasls first) (funcall fasls second))
                   "the second boot compiled again: ~S then ~S" (funcall fasls first) (funcall fasls second)))
          (delete-file disk)))))

(test quicklisp-genesis-disk
  "The Quicklisp disk (build.lisp, run-qemu.ps1 -Genesis -Quicklisp): the genesis listener disk with
ASDF, UIOP and the Quicklisp client loaded before the listener.  Typed at the listener: ASDF finds a
system on the data disk (FAT32, mounted at /data/), compiles it natively and loads it.  When the host
can resolve beta.quicklisp.org, also the user's steps: NETWORK-START, QL:USE-VOLUME on /data/, then
QL:QUICKLOAD of alexandria, onto the FAT32 volume."
  (let* ((directory (merge-pathnames "djos-genesis-ql-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory :name "djos-genesis-quicklisp" :quicklisp t))
         (data (merge-pathnames (format nil "djos-data-~D.img" (random 1000000 (make-random-state t))) directory))
         (online (host-resolves? "beta.quicklisp.org")))
    (djos-disk-image:write-data-disk data :size-mib 512 :cluster-bytes 4096)
    (unwind-protect
         (let ((output (listener-session
                        image
                        (append
                         '("(list (package-name (find-package \"QL\")) (asdf:asdf-version))"
                           "(ensure-directories-exist \"/data/hello/\")"
                           "(with-open-file (s \"/data/hello/hello.asd\" :direction :output) (write-string \"(asdf:defsystem \\\"hello\\\" :components ((:file \\\"hello\\\")))\" s))"
                           "(with-open-file (s \"/data/hello/hello.lisp\" :direction :output) (write-string \"(defpackage \\\"HELLO\\\" (:use \\\"CL\\\") (:export \\\"GREET\\\")) (in-package \\\"HELLO\\\") (defun greet () (list :hello :from :fat32))\" s))"
                           "(push #p\"/data/hello/\" asdf:*central-registry*)"
                           "(asdf:load-system \"hello\")"
                           "(hello:greet)")
                         (when online
                           '("(network-start)"
                             "(ql:use-volume \"/data/\")"
                             "(ql:quickload \"alexandria\" :silent t)"
                             "(alexandria:flatten '((1 (2)) 3))"))
                         '("(quit)"))
                        :timeout 1200
                        :qemu-arguments (append (list "-drive" (format nil "file=~A,if=none,format=raw,id=data" (namestring data))
                                                      "-device" "virtio-blk-pci,drive=data,disable-legacy=on")
                                                *qemu-network-arguments*))))
           (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "DJOS: fasloaded /warm/compiler.fasl")
             (has "DJOS: fasloaded /boot/ql-")
             (has "DJOS listener:")
             (has "(\"QUICKLISP-CLIENT\" \"3.2.1\")")
             (has (format nil "(asdf:load-system \"hello\")~%T"))
             (has "(:HELLO :FROM :FAT32)")
             (when online
               (has "/data/quicklisp/")
               (has "(\"alexandria\")")
               (has "(1 2 3)"))
             (has "DJOS: listener done")))
      (ignore-errors (delete-file data)))))
