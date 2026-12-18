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

(defclass djos (lisp) ())

(setf *implementation* (make-instance 'djos))

(in-package "QL-NETWORK")

(defimplementation (open-connection :for ql-impl::djos) (host port)
  (djos-system::open-tcp-stream host port))

(in-package "QL-IMPL-UTIL")

(defimplementation (directory-entries :for ql-impl::djos) (directory)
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
    (sort entries #'string< :key #'namestring)))

(defimplementation (delete-directory :for ql-impl::djos) (entry)
  (djos-system::delete-directory entry))

(defimplementation (directory-write-date :for ql-impl::djos) (pathname)
  ;; DJOS keeps no write date for a directory (FILE-WRITE-DATE is NIL): the latest of its entries'
  ;; (as a Unix directory's changes when an entry is added), 0 when it has none
  (reduce #'max (directory-entries pathname)
          :key (lambda (entry) (or (ignore-errors (file-write-date entry)) 0))
          :initial-value 0))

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

(defun seed-dist ()
  "Copies the dist's index files from the boot volume (/boot-volume/quicklisp/dists/quicklisp/, put
there by the disk build) into the home's dists/quicklisp/ unless the home has a dist already, so
the first QUICKLOAD needs no dist installation, only the archives of what it loads."
  (let ((source (probe-file "/boot-volume/quicklisp/dists/quicklisp/distinfo.txt"))
        (target (merge-pathnames "dists/quicklisp/" ql-setup::*quicklisp-home*)))
    (when (and source (not (probe-file (merge-pathnames "distinfo.txt" target))))
      (ensure-directories-exist target)
      (dolist (name '("releases.txt" "systems.txt" "enabled.txt" "distinfo.txt"))
        (let* ((from (merge-pathnames name (directory-namestring source)))
               (octets (with-open-file (in from :element-type '(unsigned-byte 8))
                         (let ((data (make-array (file-length in) :element-type '(unsigned-byte 8))))
                           (read-sequence data in)
                           data))))
          (with-open-file (out (merge-pathnames name target) :direction :output :if-exists :supersede
                                                             :element-type '(unsigned-byte 8))
            (write-sequence octets out)))))))

(defun read-octets (file)
  (with-open-file (in file :element-type '(unsigned-byte 8))
    (let ((data (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence data in)
      data)))

(defun seed-local-projects ()
  "Copies the DJOS ports of systems the dist's own copies cannot load
from the boot volume (/boot-volume/quicklisp/local-projects/, listed
in its MANIFEST, one relative path per line) into the home's local-projects/, where they shadow the
dist's.  A file is rewritten when its length differs.  Returns true when something was written."
  (let ((manifest (probe-file "/boot-volume/quicklisp/local-projects/MANIFEST"))
        (target (merge-pathnames "local-projects/" ql-setup::*quicklisp-home*))
        (written nil))
    (when manifest
      (with-open-file (in manifest)
        (loop for line = (read-line in nil)
              while line
              do (let ((name (string-trim '(#\Space #\Return) line)))
                   (when (plusp (length name))
                     (let* ((octets (read-octets (concatenate 'string "/boot-volume/quicklisp/local-projects/" name)))
                            (destination (merge-pathnames name target))
                            (existing (probe-file destination)))
                       (unless (and existing
                                    (with-open-file (old existing :element-type '(unsigned-byte 8))
                                      (= (file-length old) (length octets))))
                         (ensure-directories-exist destination)
                         (with-open-file (out destination :direction :output :if-exists :supersede
                                                          :element-type '(unsigned-byte 8))
                           (write-sequence octets out))
                         (setf written t)))))))
      ;; written here because MAKE-SYSTEM-INDEX (truename, :rename-and-delete) does not work on the target
      (let ((asds '()))
        (with-open-file (in manifest)
          (loop for line = (read-line in nil)
                while line
                do (let ((name (string-trim '(#\Space #\Return) line)))
                     (when (and (> (length name) 4) (string-equal ".asd" name :start2 (- (length name) 4)))
                       (push name asds)))))
        (with-open-file (out (merge-pathnames "system-index.txt" target) :direction :output :if-exists :supersede)
          (dolist (name (sort asds #'string<))
            (write-line name out)))))
    written))

(defun build-fingerprint ()
  "A short string that changes whenever the boot volume's compiler or runtime modules change, so
FASLs cached on /data/ by another build (which may call functions this one lacks) are not reused."
  (let ((h 0))
    (ignore-errors
     (dolist (p (append (directory "/boot-volume/boot/*.fasl") (directory "/boot-volume/warm/*.fasl")))
       (with-open-file (s p :element-type '(unsigned-byte 8))
         (setf h (logand (+ (* h 31) (file-length s) 1) #xFFFFFFFF)))))
    (format nil "~(~36R~)" h)))

(defun cache-directory (root)
  "ASDF's FASL cache under ROOT for this build."
  (merge-pathnames (format nil "cache/common-lisp/~A/" (build-fingerprint)) root))

(defun boot-setup ()
  "What the listener does at boot: Quicklisp's home goes on /data/ when that volume is mounted
writable, else stays in memory; the dist's index files are seeded from the boot volume; then SETUP.
Nothing here needs the network."
  (let ((root (probe-file "/data/")))
    (when root
      (setf ql-setup::*quicklisp-home* (merge-pathnames "quicklisp/" root)
            uiop::*user-cache* (cache-directory root))
      (asdf:clear-output-translations)))
  (seed-dist)
  (progn (seed-local-projects)
    (when (probe-file (merge-pathnames "dists/quicklisp/distinfo.txt" ql-setup::*quicklisp-home*))
      (setup)
      (setf *local-project-directories* (list (merge-pathnames "local-projects/" ql-setup::*quicklisp-home*)))))
  ql-setup::*quicklisp-home*)

(defun use-volume (root &key (install t))
  "Keeps Quicklisp's files under ROOT, a mounted volume's directory such as \"/data/\" (D59): its home
in ROOT/quicklisp/, and ASDF's FASL cache in ROOT/cache/common-lisp/, so what QUICKLOAD installs and
compiles survives a reboot.  The dist's index files come from the boot volume when ROOT has none.
Then runs SETUP, which installs the Quicklisp dist only when there is none (that needs the network);
with INSTALL false, SETUP runs only when the dist is already there.  Returns the new home."
  (let ((root (pathname root)))
    (unless (probe-file root)
      (error "~A is not a mounted volume's directory." (namestring root)))
    (setf ql-setup::*quicklisp-home* (merge-pathnames "quicklisp/" root)
          uiop::*user-cache* (cache-directory root))
    (asdf:clear-output-translations)
    (seed-dist)
    (progn (seed-local-projects)
      (when (or install (probe-file (merge-pathnames "dists/" ql-setup::*quicklisp-home*)))
        (setup)
        (setf *local-project-directories* (list (merge-pathnames "local-projects/" ql-setup::*quicklisp-home*)))))
    ql-setup::*quicklisp-home*))

(export 'use-volume "QUICKLISP-CLIENT") ; *PACKAGE* is not this package when the FASL loads
