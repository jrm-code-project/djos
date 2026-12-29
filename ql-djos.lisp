;;; -*- mode: lisp; -*-
;;; Quicklisp on DJOS (DECISIONS.md D44): DJOS as one of the client's implementations.
;;;
;;; Quicklisp knows its implementations by feature (its impl.lisp, DEFINE-IMPLEMENTATION-PACKAGE);
;;; for one it does not know, *IMPLEMENTATION* stays NIL and OPEN-CONNECTION says "not supported".
;;; This file is loaded on the target after the client's network.lisp: it makes DJOS an
;;; implementation and gives it a network connection, the runtime's binary TCP stream (net.lisp),
;;; for which the default READ-OCTETS, WRITE-OCTETS and CLOSE-CONNECTION (READ-SEQUENCE,
;;; WRITE-SEQUENCE plus FINISH-OUTPUT, CLOSE) are right.  QL-SETUP is ql-djos-setup.lisp's.  It also
;;; lists, dates and deletes directories, which Quicklisp leaves to each implementation (impl-util.lisp).

(in-package "QL-IMPL")

(defclass djos (lisp) ()
  (:documentation "The Lisp implementation Quicklisp's client dispatches on under DJOS."))

(setf *implementation* (make-instance 'djos))

(in-package "QL-NETWORK")

(defimplementation (open-connection :for ql-impl::djos) (host port)
  (djos-system::open-tcp-stream host port))

(in-package "QL-IMPL-UTIL")

(defun inferred-directory-entries (directory)
  "Collect immediate entries for volumes that only enumerate files."
  ;; DJOS's DIRECTORY lists files only: the subdirectories are those the files below DIRECTORY
  ;; are in, and the empty ones made on the volume in memory
  (let* ((directory (merge-pathnames directory))
         (depth (length (pathname-directory directory)))
         (entries '()))
    (flet ((note (pathname)
             (let ((d (pathname-directory pathname)))
               (if (= (length d) depth)
                   (push pathname entries)
                   (pushnew (make-pathname :directory (subseq d 0 (+ depth 1)) :name nil :type nil
                                           :version nil :defaults directory)
                            entries :test #'equal)))))
      (mapc #'note (directory (merge-pathnames (make-pathname :directory '(:relative :wild-inferiors)
                                                              :name :wild :type :wild)
                                               directory)))
      (maphash (lambda (key value)
                 (declare (ignore value))
                 (let ((p (pathname key)))
                   (when (and (> (length (pathname-directory p)) depth)
                              (equal (subseq (pathname-directory p) 0 depth) (pathname-directory directory)))
                     (note p))))
               djos-system::*directories*))
    entries))

(defimplementation (directory-entries :for ql-impl::djos) (directory)
  (let* ((key (djos-system::file-key directory))
         (mount (djos-system::mount-of key)))
    (sort (if (djos-system::native-operation? mount :directory-entries)
              (mapcar (lambda (rest) (pathname (concatenate 'string (car mount) rest)))
                      (djos-system::mount-call mount :directory-entries key))
              (inferred-directory-entries directory))
          #'string< :key #'namestring)))

(defimplementation (delete-directory :for ql-impl::djos) (entry)
  (djos-system::delete-directory entry))

(defimplementation (directory-write-date :for ql-impl::djos) (pathname)
  ;; DJOS keeps no write date for a directory (FILE-WRITE-DATE is NIL): the latest of its entries'
  ;; (as a Unix directory's changes when an entry is added), 0 when it has none
  (djos-system::fold-left (lambda (latest entry) (max latest (or (ignore-errors (file-write-date entry)) 0)))
                          0 (directory-entries pathname)))

(in-package "QUICKLISP-CLIENT")

(defun quri-etld-input (source)
  "Select QURI's load-time suffix table builder instead of compiling thousands
of individual insertions. Keep the downloaded source intact and cache the port."
  (let* ((text (uiop:read-file-string source))
         (guard "(or abcl (and ecl win32 msvc))")
         (positive (search (concatenate 'string "#+" guard) text))
         (negative (search (concatenate 'string "#-" guard) text)))
    (if (and positive negative (< positive negative))
        (let ((copy (merge-pathnames "quri-etld.lisp" uiop::*user-cache*))
              (port (concatenate 'string (subseq text 0 (+ positive 2)) "djos"
                                 (subseq text (+ positive 2 (length guard)) (+ negative 2))
                                 "djos" (subseq text (+ negative 2 (length guard))))))
          (unless (and (probe-file copy) (string= port (uiop:read-file-string copy)))
            (ensure-directories-exist copy)
            (with-open-file (out copy :direction :output :if-exists :supersede)
              (write-string port out)))
          copy)
        source)))

(defmethod asdf:input-files :around ((operation asdf:compile-op) (file asdf:cl-source-file))
  (let ((inputs (call-next-method)))
    (if (and inputs (string= "etld" (asdf:component-name file))
             (string= "quri" (asdf:component-name (asdf:component-system file))))
        (cons (quri-etld-input (first inputs)) (rest inputs))
        inputs)))

(defmethod asdf:perform :around ((operation asdf:compile-op) (file asdf:cl-source-file))
  ;; Let PPCRE hoist constant scanners into LOAD-TIME-VALUE instead of
  ;; recompiling each regex for every Unicode data field.
  (let ((djos-clc::*use-compiler-macros*
          (or djos-clc::*use-compiler-macros*
              (member (asdf:component-name (asdf:component-system file))
                      '("cl-unicode/base" "cl-unicode/build" "cl-unicode") :test #'equal))))
    (declare (special djos-clc::*use-compiler-macros*))
    (call-next-method)))

(defun use-chatbot-memory (file)
  "Point what the chatbot's FILE, just loaded, defines at the memory disk (D229), where that has it: the vector store,
the minions' states, or the personas.  A persona that is not on the disk is looked for in the home directory as before."
  (flet ((use-directory (variable directory)
           (let ((symbol (find-symbol variable "CHATBOT")))
             (when (and symbol (probe-file directory)) (setf (symbol-value symbol) (pathname directory))))))
    (cond ((string= file "lisp-vector-store") (use-directory "*VECTOR-STORE-DIRECTORY*" "/memory/vectors/"))
          ((string= file "conversation-persistence") (use-directory "*MINIONS-DATA-DIRECTORY*" "/memory/minions/"))
          ((string= file "personas")
           (let* ((symbol (find-symbol "DEFAULT-PERSONA-DIRECTORY-PATH" "CHATBOT"))
                  (home-path (and symbol (fboundp symbol) (fdefinition symbol))))
             ;; loading the file has just defined the function anew, so this never wraps itself
             (when home-path
               (setf (fdefinition symbol)
                     (lambda (persona)
                       (or (uiop:directory-exists-p (format nil "/memory/personas/~A/" persona))
                           (funcall home-path persona))))))))))

(defmethod asdf:perform :after ((operation asdf:load-op) (file asdf:cl-source-file))
  ;; SERIES 2.2.11 imports COMPILER-LET by implementation. Supply DJOS's
  ;; symbol after S-PACKAGE loads and before the reader interns it in S-CODE.
  (when (and (string= "s-package" (asdf:component-name file))
             (string= "series" (asdf:component-name (asdf:component-system file))))
    (import 'djos-let:compiler-let "SERIES"))
  (when (string= "chatbot" (asdf:component-name (asdf:component-system file)))
    (use-chatbot-memory (asdf:component-name file))))

(defun read-octets (file)
  "FILE's octets."
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((data (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence data in)
      data)))

(defun write-octets (file octets)
  "Writes OCTETS as FILE, in place of an older one."
  (with-open-file (out file :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (write-sequence octets out)))

(defun seed-dist ()
  "Copies the dist's index files from the boot volume (/boot-volume/quicklisp/dists/quicklisp/, put
there by the disk build) into the home's dists/quicklisp/ unless the home has a dist already, so
the first QUICKLOAD needs no dist installation, only the archives of what it loads."
  (let ((source (probe-file "/boot-volume/quicklisp/dists/quicklisp/distinfo.txt"))
        (target (merge-pathnames "dists/quicklisp/" ql-setup::*quicklisp-home*)))
    (when (and source (not (probe-file (merge-pathnames "distinfo.txt" target))))
      (ensure-directories-exist target)
      (dolist (name '("releases.txt" "systems.txt" "enabled.txt" "distinfo.txt"))
        (write-octets (merge-pathnames name target)
                      (read-octets (merge-pathnames name (directory-namestring source))))))))

(defun seed-local-projects ()
  "Copies the DJOS ports of systems the dist's own copies cannot load
from the boot volume (/boot-volume/quicklisp/local-projects/, listed
in its MANIFEST, one relative path per line) into the home's local-projects/, where they shadow the
dist's.  Replace stale copies even for same-length edits such as an accessor rename.
Returns true when something was written."
  (let ((manifest (probe-file "/boot-volume/quicklisp/local-projects/MANIFEST"))
        (target (merge-pathnames "local-projects/" ql-setup::*quicklisp-home*))
        (written nil))
    (when manifest
      (with-open-file (in manifest)
        (djos-let:let next ((line (read-line in nil)))
          (when line
            (let ((name (string-trim '(#\Space #\Return) line)))
              (when (plusp (length name))
                (let* ((octets (read-octets (concatenate 'string "/boot-volume/quicklisp/local-projects/" name)))
                       (destination (merge-pathnames name target))
                       (existing (probe-file destination)))
                  (unless (and existing (equalp octets (read-octets existing)))
                    (ensure-directories-exist destination)
                    (write-octets destination octets)
                    (setf written t)))))
            (next (read-line in nil)))))
      ;; Include user projects too, even when the old index predates a
      ;; nested .asd that did not change the top-level directory date.
      (make-system-index target))
    written))

(defvar *build-fingerprint* nil
  "Cache key captured before Quicklisp loads user systems, retained across volume changes.")

(defvar *build-unit-count* (ignore-errors (length (djos-system::image-units)))
  "How many units were linked when this file, the client's last, was loaded: the build (runtime, compiler, ASDF,
the client), not the program linked after it, whose unit would otherwise change the cache key from one program to
the next and have ASDF compile everything again in a new directory.  NIL on the host, which loads the client's
files while cross-compiling them.")

(defun build-fingerprint ()
  "Fingerprint the linked build's original COFF bytes (the units linked up to this client, *BUILD-UNIT-COUNT*),
independent of boot volume availability and of the program that runs."
  (or *build-fingerprint*
      (let* ((all (djos-system::image-units))
             (units (if *build-unit-count* (subseq all 0 (min *build-unit-count* (length all))) all)))
        (unless units (error "No linked units for the Quicklisp cache."))
        (setf *build-fingerprint*
              (format nil "units-~(~36R~)"
                      (djos-system::fold-left
                       (lambda (hash unit)
                         (let ((crc (djos-system::%memory-crc32 (third unit) (fourth unit))))
                           (logand #xffffffff (+ (* 31 hash) crc))))
                       0 units))))))

(defun cache-directory (root)
  "ASDF's FASL cache under ROOT for this build."
  (merge-pathnames (format nil "cache/common-lisp/~A/" (build-fingerprint)) root))

(defun setup-quicklisp-home (root install)
  "Select the home and project search path before seeding or running local init files.
On a read-only FAT volume use the existing index and keep new FASLs in memory."
  (let* ((volume (and root (find (namestring root) djos-system::*volumes*
                                 :key #'djos-system::fat-volume/mount-point :test #'string-equal)))
         (read-only (and volume (djos-system::fat-volume/read-only volume))))
    (when root
      (let ((home (merge-pathnames "quicklisp/" root)))
        (setf ql-setup::*quicklisp-home* home
              *local-project-directories* (list (merge-pathnames "local-projects/" home))
              uiop::*user-cache* (cache-directory (if read-only #p"/tmp/" root))))
      (asdf:clear-output-translations))
    (unless read-only
      (seed-dist)
      (seed-local-projects))
    (when (or (and install (not read-only))
              (probe-file (merge-pathnames "dists/quicklisp/distinfo.txt" ql-setup::*quicklisp-home*)))
      (setup))
    ql-setup::*quicklisp-home*))

(defun boot-setup ()
  "Use /data/ when mounted, otherwise the in-memory home. Seed and set up without network access."
  (build-fingerprint)
  (setup-quicklisp-home (probe-file "/data/") nil))

(defun use-volume (root &key (install t))
  "Keeps Quicklisp's files under ROOT, a mounted volume's directory such as \"/data/\" (D59): its home
in ROOT/quicklisp/, and ASDF's FASL cache in ROOT/cache/common-lisp/, so what QUICKLOAD installs and
compiles survives a reboot.  The dist's index files come from the boot volume when ROOT has none.
Then runs SETUP, which installs the Quicklisp dist only when there is none (that needs the network);
with INSTALL false, SETUP runs only when the dist is already there.  Returns the new home."
  (let ((root (pathname root)))
    (unless (probe-file root)
      (error "~A is not a mounted volume's directory." (namestring root)))
    (setup-quicklisp-home root install)))

(export 'use-volume "QUICKLISP-CLIENT") ; *PACKAGE* is not this package when the FASL loads
