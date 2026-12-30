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
  "Return the build/quicklisp/ directory pathname relative to the djos-clc
system source.  Fetches create the directories only when files are needed."
  (merge-pathnames "build/quicklisp/" (asdf:system-source-directory "djos-clc")))

(defun host-fetch (url file)
  "Fetches URL to FILE with the host's Quicklisp (plain HTTP); returns FILE."
  (ensure-directories-exist file)
  (funcall (find-symbol "FETCH" "QL-HTTP") url file :quietly t)
  file)

(defun read-sexp-file (file)
  "Read the first form in FILE as Quicklisp metadata.  Use the KEYWORD
package for unqualified symbols and disable evaluation by the reader."
  (with-open-file (in file)
    (let ((*read-eval* nil) (*package* (find-package "KEYWORD")))
      (read in))))

(defun file-md5-hex (file)
  "Return the MD5 digest of FILE's bytes as 32 lowercase hexadecimal digits
for comparison with the checksum published in the client metadata."
  (require :sb-md5)
  (octets-hex (funcall (find-symbol "MD5SUM-FILE" "SB-MD5") file)))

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
              (md5 (file-md5-hex partial)))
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
        '("(defparameter *unspecific-pathname-type*"
          "(defparameter *unspecific-pathname-type* #+djos nil"
          "DJOS uses NIL for extensionless files; without an initializer UIOP uses the docstring.")
        '("(mapcar 'parse-unix-namestring '(\"/etc/xdg/\"))"
          "#+djos (list (subpathname (user-homedir-pathname) \".config/\"))
                    #-djos (mapcar 'parse-unix-namestring '(\"/etc/xdg/\"))"
          "XDG-CONFIG-DIRS: use the data disk's configuration directory instead of /etc/xdg/.")
        '("(xdg-config-pathname *source-registry-file* direction)"
          "#+djos (find-preferred-file (xdg-config-dirs *source-registry-file*) :direction direction)
    #-djos (xdg-config-pathname *source-registry-file* direction)"
          "USER-SOURCE-REGISTRY: XDG_CONFIG_HOME can be the host's (/config/), whose registry names the host's directories.")
        '("(xdg-config-pathname *source-registry-directory* direction)"
          "#+djos (find-preferred-file (xdg-config-dirs *source-registry-directory*) :direction direction)
    #-djos (xdg-config-pathname *source-registry-directory* direction)"
          "USER-SOURCE-REGISTRY-DIRECTORY: likewise.")
        '("#-(or cmucl (and lispworks os-unix) sbcl scl) (file-write-date p)"
          "#+djos (probe-file p)
             #-(or cmucl djos (and lispworks os-unix) sbcl scl) (file-write-date p)"
          "PROBE-FILE*: DJOS directories exist without a file write date.")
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
        '("           #-(or abcl cormanlisp genera xcl)
           (wild "
          "           #-(or abcl cormanlisp djos genera xcl)
           (wild "
          "SUBDIRECTORIES: DJOS needs no pattern, see the next patch.")
        '("             #-(or abcl cormanlisp genera xcl)
             (ignore-errors"
          "             #+djos (remove-if-not 'directory-pathname-p (symbol-call :ql-impl-util :directory-entries directory))
             #-(or abcl cormanlisp djos genera xcl)
             (ignore-errors"
          "SUBDIRECTORIES: DIRECTORY lists only files on DJOS; ql-djos.lisp lists directories too.")
        (djos-fallback "(not-implemented-error 'getenv)" "(when (fboundp 'djos-system::posix-getenv) (funcall 'djos-system::posix-getenv x))"
                       "The environment is Lisp's own (sb-ext.lisp); the host, which evaluates UIOP as it compiles it, has none.")
        (djos-fallback "'(not-implemented-error '(setf getenv))" "`(djos-system::set-environment-variable ,x ,val)"
                       "Likewise.")
        (djos-fallback "(not-implemented-error 'getcwd)" "*default-pathname-defaults*"
                       "The current directory is *DEFAULT-PATHNAME-DEFAULTS*, as on ABCL.")
        (djos-fallback "(not-implemented-error 'chdir)" "(setf *default-pathname-defaults* (truename x))"
                       "The current directory is *DEFAULT-PATHNAME-DEFAULTS*, as on ABCL.")
        (djos-fallback "(not-implemented-error 'delete-empty-directory \"(on your platform)\")"
                       "(djos-system::delete-directory directory-pathname)" "mounts.lisp's DELETE-DIRECTORY.")
        (djos-fallback "(not-implemented-error 'quit \"(called with exit code ~S)\" code)"
                       "(progn code (djos-system::quit))" "Leaves the listener (system.lisp).")
        (djos-fallback "(not-implemented-error 'raw-command-line-arguments)" "nil"
                       "DJOS programs have no command line."))
  "Changes made to asdf.lisp's text before it is compiled for DJOS (DECISIONS.md D57): (old new why)
each; OLD must occur exactly once.")

(defun patch-text (text patches)
  "Apply PATCHES to TEXT in order without modifying the original string.
Each (old new reason) replaces one literal occurrence in the current text;
signal an error if a pattern is absent or ambiguous in this ASDF version."
  (dolist (patch patches text)
    (destructuring-bind (old new why) patch
      (declare (ignore why))
      (let ((at (search old text)))
        (unless (and at (null (search old text :start2 (+ at 1))))
          (error "The patch ~S does not match exactly once." old))
        (setq text (concatenate 'string (subseq text 0 at) new (subseq text (+ at (length old)))))))))

(defun quicklisp-asdf-source ()
  "Return ASDF and UIOP source from the version named by Quicklisp's metadata.
Fetch and verify a missing cache entry, decode UTF-8, remove carriage returns
and apply *ASDF-PATCHES* in memory, leaving the cached file unchanged."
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
           "Decode a header field of at most LENGTH bytes at START, stopping at NUL."
           (let ((end (or (position 0 bytes :start start :end (+ start length)) (+ start length))))
             (map 'string #'code-char (subseq bytes start end))))
         (octal (start length)
           "Parse a space- or NUL-padded octal header field, treating blanks as zero."
           (let ((text (string-trim '(#\Space #\Nul) (map 'string #'code-char (subseq bytes start (+ start length))))))
             (if (string= text "") 0 (parse-integer text :radix 8)))))
    (let next ((offset 0) (members '()))
      (if (not (and (<= (+ offset 512) (length bytes)) (plusp (aref bytes offset))))
          (nreverse members)
          (let* ((name (let ((prefix (field (+ offset 345) 155)) (name (field offset 100)))
                         (if (and (string= (field (+ offset 257) 5) "ustar") (plusp (length prefix)))
                             (format nil "~A/~A" prefix name)
                             name)))
                 (size (octal (+ offset 124) 12))
                 (type (code-char (aref bytes (+ offset 156)))))
            (next (+ offset 512 (* 512 (ceiling size 512)))
                  (if (member type '(#\0 #\Nul))
                      (cons (cons name (subseq bytes (+ offset 512) (+ offset 512 size))) members)
                      members)))))))

(defun quicklisp-client-sources ()
  "The client's files: an alist from a file's name without directory or type (\"http\") to its text."
  (let ((bytes (read-octets-file (quicklisp-client-tar))))
    (mapcan (lambda (entry)
              (let ((name (car entry)) (data (cdr entry)))
                (when (string-equal (pathname-type name) "lisp")
                  (list (cons (pathname-name name)
                              (remove #\Return (sb-ext:octets-to-string data :external-format :utf-8)))))))
            (tar-members bytes))))

(defun asdf-sections (text)
  "asdf.lisp's TEXT in sections, each one unit: it is a concatenation of UIOP's and ASDF's files,
separated by lines of ;;;; -----, and one unit for the whole is more than a COFF section's 65535
relocations.  Each section after the first begins with the last IN-PACKAGE before it (CLC binds
*PACKAGE* per unit, and some sections begin in the middle of a file).  A list of (name . text)."
  (let ((starts (list 0)) (marker (format nil "~%;;;; -----")))
    (do ((at (search marker text :start2 (+ (first starts) 1))
             (search marker text :start2 (+ (first starts) 1))))
        ((null at))
      (push (+ at 1) starts))
    (setq starts (nreverse starts))
    (let ((sections '()))
      (do ((tail starts (cdr tail))
           (i 1 (1+ i)))
          ((endp tail) (nreverse sections))
        (let* ((start (first tail))
               (end (second tail))
               (package-at (search (format nil "~%(in-package ") text :from-end t :end2 start))
               (prefix (if package-at
                           (subseq text (+ package-at 1) (+ 1 (position #\) text :start package-at)))
                           "")))
          (push (cons (format nil "asdf-~2,'0D" i)
                      (concatenate 'string prefix (string #\Newline) (subseq text start end)))
                sections))))))

(defun quicklisp-host-package? (package)
  "True for the host's Quicklisp packages, and for its ASDF and UIOP packages: the client's files read
ASDF's names as the target's, and compiling asdf.lisp defines UIOP's functions at compile time,
which must not replace the running host's."
  (let ((name (package-name package)))
    (or (eql 0 (search "QL-" name)) (string= name "QUICKLISP-CLIENT") (string= name "QUICKLISP")
        (eql 0 (search "ASDF" name)) (eql 0 (search "UIOP" name))
        (member "ASDF" (package-nicknames package) :test #'string=))))

(defun call-with-host-quicklisp-aside (thunk)
  "Call THUNK with host Quicklisp, ASDF and UIOP packages renamed to %HOST-
names without nicknames.  On exit, delete packages created during the call
and restore the originals.  This changes the process-wide package registry."
  (let ((before (list-all-packages)) (saved '()))
    (dolist (p before)
      (when (quicklisp-host-package? p)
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
  (mapcar (lambda (source)
            (destructuring-bind (name text host-load-p) source
              (prog1 (cons name (cross-compile-source name text))
                (when host-load-p (host-load-source text)))))
          sources))

(defun quicklisp-info-source ()
  "The source of package QL-INFO, which the client's quicklisp.asd defines (not a file of its own):
its *VERSION*, the client's version, goes in the User-Agent of Quicklisp's HTTP requests."
  (format nil "(defpackage \"QL-INFO\" (:use \"COMMON-LISP\") (:export \"*VERSION*\"))~%~
               (defvar ql-info:*version* ~S)~%"
          (getf (quicklisp-client-info) :version)))

(defvar *quicklisp-units* nil
  "Session cache of (unit-name . COFF-octets) pairs in target load order.
NIL tells QUICKLISP-UNITS to rebuild the client and its dependencies.")

(defun quicklisp-units ()
  "QL-INFO, ASDF (and UIOP) in sections, the client's files and the DJOS port (ql-djos-setup.lisp
after package.lisp, ql-djos.lisp last), cross-compiled: a list of (name . COFF bytes)."
  (or *quicklisp-units*
      (setq *quicklisp-units* (compile-quicklisp-units))))

(defun compile-quicklisp-units ()
  "Build a fresh list of (name . COFF bytes) pairs for the target, in load
order.  Prepare runtime macros, then isolate the host packages while compiling
QL-INFO, ASDF/UIOP sections, the Quicklisp client and the DJOS port.  Load the
setup adapter immediately after the client's package definitions."
  (split-runtime)                       ; the runtime's macros, for the compiler
  (let ((sources (quicklisp-client-sources))
        (asdf (asdf-sections (quicklisp-asdf-source)))
        (setup (port-source "ql-djos-setup"))
        (port (port-source "ql-djos")))
    (call-with-host-quicklisp-aside
     (lambda ()
       (cross-compile-units
        (append (list (list "ql-info" (quicklisp-info-source) t))
                (mapcar (lambda (section) (list (car section) (cdr section) nil)) asdf)
                (mapcan (lambda (name)
                          (cons (list name (or (cdr (assoc name sources :test #'string=))
                                               (error "The Quicklisp client has no ~A.lisp." name))
                                      t)
                                ;; QL-SETUP, which the files after package.lisp use as they load
                                (when (string= name "package")
                                  (list (list "ql-djos-setup" setup t)))))
                        *quicklisp-client-files*)
                (list (list "ql-djos" port t))))))))

(defun port-source (name)
  "Read the DJOS Quicklisp adapter named NAME from the djos-clc source
directory.  Supply the basename without its .lisp extension."
  (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" (format nil "~A.lisp" name))))

(defun quicklisp-initrd-files (units)
  "UNITS as initrd files that genesis loads in order, after the runtime and the stage-0 compiler
(/warm/compiler.fasl: COMPILE-FILE is native, so ASDF writes native FASLs): /boot/ql-NN-name.fasl."
  (cons (cons "/warm/compiler.fasl" (compiler-fasl))
        (let ((i 0))
          (mapcar (lambda (unit)
                    (cons (format nil "/boot/ql-~2,'0D-~A.fasl" (incf i) (car unit))
                          (fasl-bundle (list (cdr unit)))))
                  units))))

(defun quicklisp-dist-files ()
  "The current Quicklisp dist's index files as boot-volume files, laid out as an installed dist under
the default home: /quicklisp/dists/quicklisp/{distinfo,releases,systems}.txt and an empty enabled.txt.
Fetched into build/quicklisp/dist/ with the host's Quicklisp when missing (the dist's archives are
downloaded on demand)."
  (let* ((directory (merge-pathnames "dist/" (quicklisp-cache-directory)))
         (subscription (host-fetch "http://beta.quicklisp.org/dist/quicklisp.txt"
                                   (merge-pathnames "subscription.txt" directory)))
         (distinfo (mapcan (lambda (line)
                             (let ((colon (position #\: line)))
                               (when colon
                                 (list (cons (string-trim " " (subseq line 0 colon))
                                             (string-trim '(#\Space #\Return) (subseq line (1+ colon))))))))
                           (uiop:read-file-lines subscription)))
         (version (cdr (assoc "version" distinfo :test #'string=)))
         (cache (merge-pathnames (format nil "~A/" version) directory)))
    (flet ((url (key) (cdr (assoc key distinfo :test #'string=)))
           (octets (file) (read-octets-file file)))
      (list (cons "/quicklisp/dists/quicklisp/distinfo.txt"
                  (octets (host-fetch (url "canonical-distinfo-url") (merge-pathnames "distinfo.txt" cache))))
            (cons "/quicklisp/dists/quicklisp/releases.txt"
                  (octets (host-fetch (url "release-index-url") (merge-pathnames "releases.txt" cache))))
            (cons "/quicklisp/dists/quicklisp/systems.txt"
                  (octets (host-fetch (url "system-index-url") (merge-pathnames "systems.txt" cache))))
            (cons "/quicklisp/dists/quicklisp/enabled.txt"
                  (make-array 1 :element-type '(unsigned-byte 8) :initial-element 10))))))

(defun private-google-config? (name)
  "Recognize the private configuration subtree at any depth in a boot file name."
  (search "/.config/googleapis/" (concatenate 'string "/" (substitute #\/ #\\ name))
          :test #'char-equal))

(defun quicklisp-override-files (&optional (root (asdf:system-relative-pathname "djos-clc" "ql-overrides/")))
  "The DJOS ports in ql-overrides/ as boot-volume files under /quicklisp/local-projects/, with a
MANIFEST listing them, which QUICKLISP-CLIENT::SEED-LOCAL-PROJECTS copies to the home at boot."
  (let* ((names (sort (remove-if #'private-google-config?
                                 (mapcar (lambda (file) (substitute #\/ #\\ (enough-namestring file root)))
                                         (remove-if-not #'pathname-name (directory (merge-pathnames "**/*.*" root)))))
                      #'string<))
         (files (mapcar (lambda (name)
                          (cons (concatenate 'string "/quicklisp/local-projects/" name)
                                (read-octets-file (merge-pathnames name root))))
                        names)))
    (cons (cons "/quicklisp/local-projects/MANIFEST"
                (map '(vector (unsigned-byte 8)) #'char-code
                     (format nil "~{~A~%~}" names)))
          files)))

(defun quicklisp-genesis-files ()
  "The Quicklisp units (ASDF and UIOP, the client, the DJOS port) as initrd files of a genesis disk,
which carries the stage-0 compiler already: genesis loads them after it, before the listener; and the
dist's index files, which the listener copies to Quicklisp's home at boot (QUICKLISP-CLIENT::BOOT-SETUP); and the
DJOS ports of bordeaux-threads and its dependencies (QUICKLISP-OVERRIDE-FILES)."
  (append (rest (quicklisp-initrd-files (quicklisp-units)))
          (quicklisp-dist-files)
          (quicklisp-override-files)))

(in-suite clc-qemu)

(test asdf-load-system
  "ASDF and UIOP on the target (with the Quicklisp client's units and the compiler): ASDF identifies
DJOS, finds a system through *CENTRAL-REGISTRY* in the volume in memory, compiles its files (a
package, then a macro and a function using it) into native FASLs under its output translations in
/data/.cache/ and loads them; LOAD-SYSTEM again finds nothing to do."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (flet ((asdf (name &rest arguments) (apply (find-symbol name "ASDF") arguments))
                          (uiop (name &rest arguments) (apply (find-symbol name "UIOP") arguments)))
                     (format t "~&ASDF ~A ~S ~A~%" (asdf "ASDF-VERSION") (uiop "DETECT-OS") (uiop "IMPLEMENTATION-IDENTIFIER"))
                     (ensure-directories-exist "/data/.config/googleapis/")
                     (format t "~&CONFIG ~S ~S ~S ~S~%"
                             (equal (mapcar #'namestring (uiop "XDG-CONFIG-DIRS")) '("/data/.config/"))
                             (equal (mapcar #'namestring (uiop "XDG-CONFIG-DIRS" "app/")) '("/data/.config/app/"))
                             (equal (namestring (uiop "XDG-CONFIG-PATHNAME" "googleapis/")) "/data/.config/googleapis/")
                             (null (uiop "XDG-CONFIG-PATHNAME" "missing/")))
                     (ensure-directories-exist "/src/hello/")
                     (with-open-file (s "/src/hello/version" :direction :output)
                       (write-line "1.2.3" s))
                     (with-open-file (s "/src/hello/hello.asd" :direction :output)
                       (write-string "(asdf:defsystem \"hello\" :version (:read-file-line \"version\") :components ((:file \"package\") (:file \"hello\" :depends-on (\"package\"))))" s))
                     (with-open-file (s "/src/hello/package.lisp" :direction :output)
                       (write-string "(defpackage \"HELLO\" (:use \"COMMON-LISP\") (:export \"GREET\"))" s))
                     (with-open-file (s "/src/hello/hello.lisp" :direction :output)
                       (write-string "(in-package \"HELLO\") (defmacro twice (x) `(list ,x ,x)) (defun greet () (twice :hello))" s))
                     (push #p"/src/hello/" (symbol-value (find-symbol "*CENTRAL-REGISTRY*" "ASDF")))
                     (format t "~&FOUND ~A~%" (asdf "COMPONENT-NAME" (asdf "FIND-SYSTEM" "hello")))
                     (format t "~&VERSION ~A~%" (asdf "COMPONENT-VERSION" (asdf "FIND-SYSTEM" "hello")))
                     (format t "~&LOADED ~S~%" (asdf "LOAD-SYSTEM" "hello"))
                     (format t "~&GREET ~S~%" (funcall (find-symbol "GREET" "HELLO")))
                     (format t "~&OUTPUT ~S~%" (mapcar #'namestring (directory "/data/.cache/**/*.fasl")))
                     ;; the compiler is loaded, so COMPILE-FILE wrote native FASLs, and LOAD linked them
                     (format t "~&NATIVE ~S~%"
                             (mapcar (lambda (file)
                                       (with-open-file (s file :element-type '(unsigned-byte 8))
                                         (let ((head (make-array 4 :element-type '(unsigned-byte 8))))
                                           (read-sequence head s)
                                           (map 'string #'code-char head))))
                                     (directory "/data/.cache/**/*.fasl")))
                     (format t "~&AGAIN ~S~%" (asdf "LOAD-SYSTEM" "hello"))))
                 :timeout 600 :memory 2048 :dma-pool-bytes *selfhost-dma-pool-bytes*
                 :extra-files (quicklisp-initrd-files (quicklisp-units)))))
    (has output "ASDF 3.2.1 :OS-UNIX djos-0.2-djos-x64" "CONFIG T T T T" "FOUND hello" "VERSION 1.2.3"
                "LOADED T" "GREET (:HELLO :HELLO)"
                "OUTPUT (\"/data/.cache/common-lisp/djos-0.2-djos-x64/src/hello/hello.fasl\" \"/data/.cache/common-lisp/djos-0.2-djos-x64/src/hello/package.fasl\")"
                "NATIVE (\"LFB1\" \"LFB1\")" "AGAIN T" "DJOS: compiled code returned")))

(defun quicklisp-volume-boot (disk forms &key network)
  "Boot with DISK attached as a writable virtio-blk LFS volume and a NIC
only when NETWORK is true.  Run FORMS in DJOS-CL-USER with a local QL helper,
quickload Alexandria twice, report cache statistics and unmount.  Return
the serial transcript; changes to DISK persist across boots."
  (boot-split `((in-package "DJOS-CL-USER")
                (flet ((ql (name package &rest arguments)
                         (apply (find-symbol name package) arguments))
                       (fasls ()
                         ;; how many, the latest write date, and how many are native (the bundle magic)
                         (let ((files (directory "/data/cache/**/*.fasl")))
                           (format t "~&FASLS ~D ~D ~D~%" (length files)
                                   (fold-left #'max 0 (mapcar #'file-write-date files))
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
              :qemu-arguments (append (virtio-disk-arguments disk)
                                      (and network *qemu-network-arguments*))
              :extra-files (quicklisp-initrd-files (quicklisp-units))))

(test quicklisp-volume
  "Quicklisp's home and ASDF's FASL cache on a mounted LFS volume (D59): the first boot installs the
dist and alexandria there and compiles it into native FASLs (D61); the second, with no network,
quickloads it from the volume without compiling anything.  Needs the host to reach beta.quicklisp.org."
  (if (not (host-resolves? "beta.quicklisp.org"))
      (skip "the host cannot resolve beta.quicklisp.org")
      (let ((disk (temporary-path "djos-ql-volume" "img")))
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
                 (has output "(LFS \"data\", 128 MiB" "HOME /data/quicklisp/" "QUICKLOAD (\"alexandria\")"
                             "FLATTEN (1 2 3)" "DJOS: unmounted /data/" "DJOS: compiled code returned"))
               (is (search "INSTALLED (\"alexandria\")" second) "~A" (text-tail second))
               (is (plusp (or (first (funcall fasls first)) 0)) "no FASLs in the cache")
               (is (eql (first (funcall fasls first)) (third (funcall fasls first)))
                   "not every FASL is native: ~S" (funcall fasls first))
               (is (equal (funcall fasls first) (funcall fasls second))
                   "the second boot compiled again: ~S then ~S" (funcall fasls first) (funcall fasls second)))
          (delete-file-patiently disk)))))

(test host-configuration-directory
  "D233: with the host's configuration directory mounted at /config/ a boot sets XDG_CONFIG_HOME, so UIOP finds files
there first and those of the home directory second; ASDF ignores its source registry, whose directories are the host's."
  (let* ((directory (merge-pathnames "djos-genesis-configuration/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory :name "djos-genesis-configuration" :quicklisp t))
         (config (temporary-path "djos-config" "img" directory)))
    (flet ((files (&rest names-and-texts)
             (loop for (name text) on names-and-texts by #'cddr collect (cons name (text-octets text)))))
      (djos-disk-image:write-disk-image
       config (files "googleapis/default-project" "asphalt"
                     "common-lisp/source-registry.conf.d/10.conf" "(:directory #p\"D:/lisp/\")")
       :size-mib 64 :label "CONFIG")
      (unwind-protect
           (let ((output (listener-session
                          image '("(ensure-directories-exist \"/data/.config/only-here/\")"
                                  "(list :environment (uiop:getenv \"XDG_CONFIG_HOME\") (uiop:getenv \"NONE\") (sb-ext:posix-environ))"
                                  "(list :found (uiop:xdg-config-pathname \"googleapis/default-project\") (uiop:xdg-config-pathname \"only-here/\"))"
                                  "(progn (setf (uiop:getenv \"A\") \"1\") (setf (uiop:getenv \"A\") \"2\") (list :set (uiop:getenv \"A\") (length (sb-ext:posix-environ))))"
                                  "(list :registry (asdf:initialize-source-registry) (asdf:component-name (asdf:find-system \"asdf\")))"
                                  "(quit)")
                          :qemu-arguments (virtio-disk-arguments config :id "config"))))
             (has output "(:ENVIRONMENT \"/config\" NIL (\"XDG_CONFIG_HOME=/config\"))"
                         "(:FOUND #P\"/config/googleapis/default-project\" #P\"/data/.config/only-here/\")"
                         "(:SET \"2\" 2)" "(:REGISTRY NIL \"asdf\")"))
        (delete-file-patiently config)))))

(test chatbot-memory-disk
  "D229: the listener mounts the partition DJOS-MEMORY at /memory/ beside /data/, and loading a system named chatbot points
its vector store, minions and personas there.  A persona that only the home directory has is still found there, UIOP lists
the directories of a volume, SB-SYS has what the store reads vectors with (D230), sums over them and large reads are right (D231), and what DJOS writes to the disk is there for the host."
  (let* ((directory (merge-pathnames "djos-genesis-memory-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory :name "djos-genesis-memory" :quicklisp t))
         (data (temporary-path "djos-data" "img" directory))
         (memory (temporary-path "djos-memory" "img" directory)))
    (flet ((files (&rest names-and-texts)
             (loop for (name text) on names-and-texts by #'cddr collect (cons name (text-octets text)))))
      (djos-disk-image:write-data-disk
       data :size-mib 64 :cluster-bytes 512
            :files (files ".Personas/Home/config.lisp" "()"
                          "chatbot/chatbot.asd" "(defsystem \"chatbot\" :serial t :components ((:file \"package\") (:file \"lisp-vector-store\") (:file \"personas\") (:file \"conversation-persistence\")))"
                          "chatbot/package.lisp" "(defpackage \"CHATBOT\" (:use \"CL\"))"
                          "chatbot/lisp-vector-store.lisp" "(in-package \"CHATBOT\") (defparameter *vector-store-directory* nil)"
                          "chatbot/conversation-persistence.lisp" "(in-package \"CHATBOT\") (defparameter *minions-data-directory* nil)"
                          "chatbot/personas.lisp" "(in-package \"CHATBOT\") (defun default-persona-directory-path (name) (pathname (format nil \"/data/.Personas/~A/\" name)))"))
      (djos-disk-image:write-data-disk
       memory :size-mib 64 :cluster-bytes 512 :label "OTHER" :partition-name "DJOS-MEMORY"
              :files (files "VECTORS/one-collection/collection.sexp" "(:name \"One\")" "VECTORS/one-collection/records.log" "log"
                            "VECTORS/two-collection/collection.sexp" "(:name \"Two\")"
                            "MINIONS/V.json" "{}" "PERSONAS/V/config.lisp" "()"))
      (unwind-protect
           (let ((output (listener-session
                          image '("(push #p\"/data/chatbot/\" asdf:*central-registry*)"
                                  "(list :loaded (asdf:load-system \"chatbot\"))"
                                  "(list :memory chatbot::*vector-store-directory* chatbot::*minions-data-directory*)"
                                  "(list :personas (chatbot::default-persona-directory-path \"V\") (chatbot::default-persona-directory-path \"Home\"))"
                                  "(list :collections (mapcar #'namestring (uiop:subdirectories \"/memory/vectors/\")))"
                                  "(list :one (with-open-file (s \"/memory/vectors/one-collection/collection.sexp\") (read s)))"
                                  "(let ((v (make-array 12 :element-type '(unsigned-byte 8)))) (sb-sys:with-pinned-objects (v) (setf (sb-sys:sap-ref-single (sb-sys:vector-sap v) 5) -0.15625) (list :sap (coerce v 'list) (sb-sys:sap-ref-single (sb-sys:vector-sap v) 5) (handler-case (sb-sys:sap-ref-single (sb-sys:vector-sap v) 9) (error () :outside)))))"
                                  "(defun floats (count start f) (let ((v (make-array (+ start (* 4 count)) :element-type '(unsigned-byte 8) :initial-element 255))) (dotimes (i count v) (setf (sb-sys:sap-ref-single (sb-sys:vector-sap v) (+ start (* 4 i))) (float (funcall f i) 1.0)))))"
                                  "(list :float-sums (every (lambda (n) (let* ((f (lambda (i) (- (mod (* 7 i) 11) 5))) (g (lambda (i) (- (mod (* 5 i) 13) 6))) (a (floats n 3 f)) (b (floats n 8 g)) (dot 0) (square 0)) (dotimes (i n) (incf dot (* (funcall f i) (funcall g i))) (incf square (expt (- (funcall f i) (funcall g i)) 2))) (and (= dot (djos-system::float-octets-dot-product a 3 b 8 n)) (= square (djos-system::float-octets-squared-distance a 3 b 8 n))))) '(0 1 3 4 15 16 17 33 63 3072 4096 4097 9001)))"
                                  "(list :float-bounds (mapcar (lambda (start count) (handler-case (djos-system::float-octets-dot-product (floats 4 0 #'identity) start (floats 9 0 #'identity) 0 count) (error () :outside))) '(0 4 -4 0) '(4 4 1 5)))"
                                  "(let ((s (make-string-input-stream (format nil \"~S ~S \\\"\\\" x\" (format nil \"a\\\"b\\\\~%~C\" (code-char 955)) (format nil \"p~%q\"))))) (list :strings (map 'list #'char-code (read s)) (map 'list #'char-code (read s)) (read s) (read s) (djos-system::stream/line-number s) (handler-case (read-from-string \"\\\"open\") (end-of-file () :end))))"
                                  "(list :utf-8 (map 'list #'char-code (sb-ext:octets-to-string (coerce '(97 206 187 98) '(vector (unsigned-byte 8))))) (handler-case (sb-ext:octets-to-string (coerce '(97 98 206) '(vector (unsigned-byte 8)))) (error () :bad)))"
                                  "(list :files (length (directory \"/memory/**/*.*\")))"
                                  "(let ((v (make-array 1200000 :element-type '(unsigned-byte 8)))) (funcall (compile nil '(lambda (v) (dotimes (i (length v)) (setf (aref v i) (mod (* i 31) 251))))) v) (with-open-file (s \"/memory/big\" :direction :output :element-type '(unsigned-byte 8)) (write-sequence v s)) (with-open-file (s \"/memory/big\" :element-type '(unsigned-byte 8)) (let ((w (make-array 1200000 :element-type '(unsigned-byte 8) :initial-element 255))) (list :big-read (read-byte s) (read-sequence w s :start 1 :end 40000) (file-position s) (read-sequence w s :start 40000) (read-sequence w s) (progn (setf (aref w 0) (aref v 0)) (equalp v w)) (progn (file-position s 1190000) (read-sequence w s)) (= (aref w 0) (aref v 1190000))))))"
                                  "(with-open-file (s \"/memory/minions/new.json\" :direction :output) (write-string \"[1]\" s))"
                                  "(quit)")
                          :timeout 600
                          :qemu-arguments (append (virtio-disk-arguments data) (virtio-disk-arguments memory :id "memory")))))
             (has output "(\"OTHER\", 61 MiB) at /memory/" "(:LOADED T)"
                         "(:FLOAT-SUMS T)" "(:FLOAT-BOUNDS (14.0d0 :OUTSIDE :OUTSIDE :OUTSIDE))"
                         "(:BIG-READ 0 40000 40000 1200000 0 T 10000 T)"
                         "(:STRINGS (97 34 98 92 10 955) (112 10 113) \"\" X 2 :END)" "(:UTF-8 (97 955 98) :BAD)"
                         "(:MEMORY #P\"/memory/vectors/\" #P\"/memory/minions/\")"
                         "(:PERSONAS #P\"/memory/personas/V/\" #P\"/data/.Personas/Home/\")"
                         "(:COLLECTIONS (\"/memory/vectors/one-collection/\" \"/memory/vectors/two-collection/\"))"
                         "(:ONE (:NAME \"One\"))" "(:SAP (0 0 0 0 0 0 0 32 190 0 0 0) -0.15625 :OUTSIDE)" "(:FILES 5)"
                         "DJOS: unmounted /memory/")
             (is (equalp (text-octets "[1]") (djos-disk-image:read-disk-file (read-octets-file memory) "MINIONS/new.json"))))
        (delete-file-patiently data)
        (delete-file-patiently memory)))))

(test quicklisp-genesis-disk
  "The listener disk as build.lisp writes it: the genesis listener disk with
ASDF, UIOP and the Quicklisp client loaded before the listener.  Typed at the listener: ASDF finds a
system on the data disk (FAT32, mounted at /data/), compiles it natively and loads it.  When the host
can resolve beta.quicklisp.org, also the user's steps: NETWORK-START, QL:USE-VOLUME on /data/, then
QL:QUICKLOAD of Alexandria, SERIES, CL-UNICODE and STR onto the FAT32 volume."
  (let* ((directory (merge-pathnames "djos-genesis-ql-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory :name "djos-genesis-quicklisp" :quicklisp t))
         (data (temporary-path "djos-data" "img" directory))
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
                           "(let ((key (ql::build-fingerprint))) (list :linked-cache (eql 0 (search \"units-\" key)) (equal uiop::*user-cache* (ql::cache-directory #p\"/data/\"))))"
                           "(ensure-directories-exist \"/data/hello/empty/\")"
                           "(list :entries (mapcar #'namestring (ql-impl-util::directory-entries #p\"/data/hello/\")))"
                           "(hello:greet)")
                         (when online
                           '("(ql:use-volume \"/data/\")"
                             "(ql:quickload \"alexandria\" :silent t)"
                             "(alexandria:flatten '((1 (2)) 3))"
                             "(ql:quickload :series :silent t)"
                             "(list :series-sum (series:collect-sum (series:scan '(1 2 3))))"
                             "(list :series-print (prin1-to-string (series:scan '(1 2 3))))"
                             "(ql:quickload :cl-unicode :silent t)"
                             "(list :unicode (cl-unicode:general-category #\\A) (cl-unicode:unicode-name #x3bb))"
                             "(ql:quickload :str :silent t)"
                             "(list :str-trim (str:trim (map 'string #'code-char '(11 133 65 160 12288))))"))
                         '(;; Simulate the same-size USOCKET source left by the old TCP accessors.
                           "(let* ((p \"/data/quicklisp/local-projects/usocket/usocket.lisp\") (b (ql::read-octets p))) (setf (aref b (+ (search (map 'vector #'char-code \"tcp-stream/timeout\") b :from-end t) 10)) 45) (with-open-file (s p :direction :output :if-exists :supersede :element-type '(unsigned-byte 8)) (write-sequence b s) nil))"
                           "(ensure-directories-exist \"/data/quicklisp/local-projects/my-local/\")"
                           "(with-open-file (s \"/data/quicklisp/local-projects/my-local/my-local.asd\" :direction :output) (write-line \"(asdf:defsystem \\\"my-local\\\")\" s))"
                           "(ql:use-volume \"/data/\" :install nil)"
                           "(ql:quickload :my-local :silent t)"
                           "(ql:quickload :closer-mop :silent t)"
                           "(defpackage :mop-client (:use :c2cl))"
                           "(let ((*package* (find-package :mop-client))) (read-from-string \"NIL\"))"
                           "(asdf:load-system :closer-mop :force t)"
                           "(list :mop-nil (multiple-value-list (find-symbol \"NIL\" :mop-client)))"
                           "(c2cl:defclass mop-sample () ((payload :initarg :payload)))"
                           "(let ((c (c2mop:ensure-finalized (find-class 'mop-sample)))) (list :mop (c2mop:classp c) (c2mop:subclassp c 'standard-object) (mapcar #'c2cl:slot-definition-name (closer-mop:class-slots c)) (eq 'sb-mop:class-slots 'c2cl:class-slots) (not (null (member :closer-mop *features*)))))"
                           "(c2mop:defgeneric mop-test (x))"
                           "(c2mop:ensure-method #'mop-test '(lambda (x) (+ x 2)))"
                           "(let ((gf #'mop-test)) (multiple-value-bind (form options) (c2mop:compute-effective-method gf (c2mop:generic-function-method-combination gf) (compute-applicable-methods gf '(40))) (list :mop-call (mop-test 40) (funcall (c2mop:compute-effective-method-function gf form options) 40))))"
                           "(ql:quickload '(:trivial-gray-streams :flexi-streams :usocket :trivial-cltl2) :silent t)"
                           "(defclass gray-body (trivial-gray-streams:fundamental-input-stream) ((data :initform (list 0 65 255) :accessor body-data)))"
                           "(defmethod stream-element-type ((s gray-body)) '(unsigned-byte 8))"
                           "(defmethod trivial-gray-streams:stream-read-byte ((s gray-body)) (or (pop (body-data s)) :eof))"
                           "(let ((s (make-instance 'gray-body)) (v (make-array 4 :initial-element 9))) (list :gray-body (streamp s) (typep s 'stream) (read-byte s) (read-sequence v s :start 1) v (read-byte s nil :end)))"
                           "(defclass gray-text (trivial-gray-streams:fundamental-character-input-stream) ((data :initform (list #\\A #\\B) :accessor text-data)))"
                           "(defmethod trivial-gray-streams:stream-read-char ((s gray-text)) (or (pop (text-data s)) :eof))"
                           "(with-open-stream (s (make-instance 'gray-text)) (unread-char (read-char s) s) (list :gray-text (read-line s) (read-char s nil :end)))"
                           "(trivial-cltl2:define-declaration strategy (spec env) (declare (ignore env)) (values :declare (cons 'strategy (second spec))))"
                           "(defmacro strategy-value (&environment env) (trivial-cltl2:declaration-information 'strategy env))"
                           "(defmacro quality (name &environment env) (second (assoc name (trivial-cltl2:declaration-information 'optimize env))))"
                           "(with-open-file (s \"/tmp/strategy.lisp\" :direction :output) (write-line \"(defun strategies () (declare (strategy :outer) (optimize (space 0))) (list :strategies (locally (declare (strategy :inner)) (strategy-value)) (strategy-value) (locally (declare (optimize space)) (quality space)) (quality space) (quality speed)))\" s))"
                           "(load (compile-file \"/tmp/strategy.lisp\"))"
                           "(strategies)"
                           "(defclass gray-sink (trivial-gray-streams:fundamental-character-output-stream) ((text :initform (make-string-output-stream) :reader sink-text)))"
                           "(defmethod trivial-gray-streams:stream-write-char ((s gray-sink) c) (write-char c (sink-text s)))"
                           "(let ((s (make-instance 'gray-sink))) (write-string \"-abc-\" s :start 1 :end 4) (format s \"~D\" 42) (list :gray-default (get-output-stream-string (sink-text s))))"
                           "(defmethod trivial-gray-streams:stream-write-string ((s gray-sink) text &optional start end) (write-char #\\! (sink-text s)) (write-string text (sink-text s) :start (or start 0) :end end))"
                           "(let ((s (make-instance 'gray-sink))) (write-char #\\A s) (write-string \"-true-\" s :start 1 :end 5) (list :gray-bulk (get-output-stream-string (sink-text s))))"
                           "(let ((s (djos-system::make-tcp-stream nil 60))) (setf (usocket:socket-option s :receive-timeout) 17) (list :receive-timeout (usocket:socket-option s :receive-timeout)))"
                           "(with-open-stream (s (flex:make-in-memory-input-stream #(1 0 255 2) :start 1 :end 3)) (list :octets (read-byte s) (read-byte s) (read-byte s nil :end) (open-stream-p s)))"
                           "(flex:with-input-from-sequence (s '(1 0 255 2) :start 1 :end 3) (list :list-input (read-byte s) (read-byte s) (read-byte s nil :end)))"
                           "(let* ((f (flex:make-external-format :latin-1 :eol-style :lf)) (s (flex:octets-to-string #(195 169 255) :external-format f))) (list :latin-1 (flex:external-format-name f) (map 'list #'char-code s) (coerce (flex:string-to-octets s :external-format f) 'list)))"
                           "(with-open-stream (s (flex:make-flexi-stream (flex:make-in-memory-input-stream #(65 195 169 226 130 172 240 159 152 128 10)) :external-format '(:utf-8 :eol-style :lf))) (list :utf8 (map 'list #'char-code (read-line s)) (read-char s nil :end)))"
                           "(list :decoded (map 'list #'char-code (flex:octets-to-string #(255 65 226 130 172 240 159 152 128 255) :start 1 :end 9 :external-format :utf-8)))"
                           "(list :invalid-utf8 (mapcar (lambda (v) (handler-case (read-char (flex:make-flexi-stream (flex:make-in-memory-input-stream v))) (error () :bad))) '(#(195) #(195 65) #(224 128 128) #(237 160 128) #(244 144 128 128))))"
                           "(quit)"))
                        :timeout 1200 :memory 8192    ; to compile SERIES: the heap runs out with 4,096
                        :qemu-arguments (append (virtio-disk-arguments data)
                                                *qemu-network-arguments*))))
           (has output "DJOS: fasloaded /boot-volume/warm/compiler.fasl")   ; from the boot volume (D98)
           (has output "DJOS: fasloaded /boot-volume/boot/ql-" "DJOS listener:"
                       "(\"QUICKLISP-CLIENT\" \"3.2.1\")")
           (has output (format nil "(asdf:load-system \"hello\")~%T"))
           (has output "(:HELLO :FROM :FAT32)" "(:LINKED-CACHE T T)"
                       "(:ENTRIES (\"/data/hello/empty/\" \"/data/hello/hello.asd\" \"/data/hello/hello.lisp\"))"
                       "(:MY-LOCAL)" "(:MOP-NIL (NIL :INHERITED))" "(:MOP T T (PAYLOAD) T T)"
                       "(:MOP-CALL 42 42)" "(:GRAY-DEFAULT \"abc42\")" "(:GRAY-BODY T T 0 3 #(9 65 255 9) :END)"
                       "(:GRAY-TEXT \"AB\" :END)" "(:GRAY-BULK \"A!true\")" "(:STRATEGIES :INNER :OUTER 3 0 1)"
                       "(:RECEIVE-TIMEOUT 17)" "(:OCTETS 0 255 :END T)" "(:LIST-INPUT 0 255 :END)"
                       "(:LATIN-1 :ISO-8859-1 (195 169 255) (195 169 255))" "(:UTF8 (65 233 8364 128512) :END)"
                       "(:DECODED (65 8364 128512))" "(:INVALID-UTF8 (:BAD :BAD :BAD :BAD :BAD))")
           (when online
             (has output "/data/quicklisp/" "(\"alexandria\")" "(1 2 3)" "(:SERIES-SUM 6)"
                         "(:SERIES-PRINT \"#Z(1 2 3)\")" "(:UNICODE \"Lu\" \"GREEK SMALL LETTER LAMDA\")"
                         "(:STR-TRIM \"A\")"))
           (has output "DJOS: listener done")
           (let ((read-only
                   (listener-session
                    image '("(list :projects (mapcar #'namestring ql:*local-project-directories*))"
                            "(ql:quickload :my-local :silent t)" "(quit)")
                    :qemu-arguments
                    (list "-drive" (format nil "file=~A,if=none,format=raw,id=data,readonly=on" (namestring data))
                          "-device" "virtio-blk-pci,drive=data,disable-legacy=on"))))
             (is (search "(:PROJECTS (\"/data/quicklisp/local-projects/\"))" read-only))
             (is (search "(:MY-LOCAL)" read-only) "~A" (text-tail read-only 1200))))
      (ignore-errors (delete-file data)))))
