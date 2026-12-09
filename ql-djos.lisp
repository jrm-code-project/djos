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
               djos-system::%*directories*))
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

(defun use-volume (root)
  "Keeps Quicklisp's files under ROOT, a mounted volume's directory such as \"/data/\" (D59): its home
in ROOT/quicklisp/, and ASDF's FASL cache in ROOT/cache/common-lisp/, so what QUICKLOAD installs and
compiles survives a reboot.  Then runs SETUP, which installs the Quicklisp dist only when ROOT has
none (that needs the network).  Returns the new home."
  (let ((root (pathname root)))
    (unless (probe-file root)
      (error "~A is not a mounted volume's directory." (namestring root)))
    (setf ql-setup::*quicklisp-home* (merge-pathnames "quicklisp/" root)
          uiop::*user-cache* (merge-pathnames "cache/common-lisp/" root))
    (asdf:clear-output-translations)
    (setup)
    ql-setup::*quicklisp-home*))

(export 'use-volume "QUICKLISP-CLIENT") ; *PACKAGE* is not this package when the FASL loads
