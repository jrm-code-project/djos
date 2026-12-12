;;; -*- mode: lisp; -*-
;;; The host side of the cold load (COLD.md 11.1): compiles the cold and warm source files to COFF
;;; members, links them into FASL bundles (FASL.md 11) and writes a bootable cold image.
;;;
;;; A source holds DEFUN forms in the subset DJOS-COMPILER accepts and becomes one member.  It is a
;;; file, or a program that another system builds as a list of DEFUNs, named (:PROGRAM name system
;;; function): the storage stack is one (STORAGE.LISP, COLD-STORAGE-PROGRAM), so the cold image and
;;; the OS session compile the same definitions.
;;; Calls to functions defined by earlier members are direct calls through undefined COFF symbols
;;; that the on-target loader (KERNEL.LISP, :LOAD-FASL) resolves against the members already loaded,
;;; so the warm bundle links against the cold one without knowing its addresses.

(defpackage "DJOS-COLD"
  (:use "COMMON-LISP")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "CRC32" "COMPILE-MEMBER" "MEMBER-FRAME" "BUILD-BUNDLE" "BUILD-COLD-IMAGE"
           "*COLD-SOURCES*" "*WARM-SOURCES*" "SOURCE-DEFINITIONS" "SOURCE-FORMS" "SOURCE-NAME"
           "*LIBRARY-SOURCES*" "BUILD-LIBRARY" "WRITE-LIBRARY"
           "FASL-MEMBER" "BUILD-FASL-BUNDLE" "COLD-FASLOAD-PROGRAM"))

(in-package "DJOS-COLD")

(defun source-pathname (name)
  (asdf:system-relative-pathname "djos-kernel" name))

(defparameter *cold-sources*
  (list (source-pathname "cold/numbers.lisp")
        (source-pathname "cold/lists.lisp")
        '(:program "pathnames" "djos-os" "DJOS-OS:PATHNAME-PROGRAM")
        '(:program "storage" "djos-os" "DJOS-OS:COLD-STORAGE-PROGRAM")
        '(:program "fasl-loader" "djos-os" "DJOS-OS:FASL-LOADER-PROGRAM")
        '(:program "cold-fasload" "djos-kernel" "DJOS-COLD:COLD-FASLOAD-PROGRAM")
        (source-pathname "cold/main.lisp"))
  "The cold set in link order (COLD.md 7); the last member's first function is its entry.")

(defparameter *warm-sources*
  (list (source-pathname "warm/main.lisp"))
  "The warm set (COLD.md 6.5): FASL members (FASL-WRITER.LISP) that the UEFI stage stages from
\warm.bundle on the boot volume and the cold member COLD-FASLOAD loads.")

(defparameter *library-sources*
  (list (source-pathname "lib/lists.lisp")
        (source-pathname "lib/numbers.lisp")
        (source-pathname "lib/strings.lisp"))
  "The library (COLD.md 6.7) in link order: each member may call the functions of earlier ones.
BUILD-LIBRARY links them into one FASL file that LOAD-FASL (FASL-LOADER.LISP) loads at run time.")

(defpackage "DJOS-COLD-SOURCE"
  (:use "COMMON-LISP"))

(defun program-source-p (source)
  (and (consp source) (member (first source) '(:program :forms))))

(defun source-name (source)
  "The name the manifest records for SOURCE: a file's name, or a program's."
  (if (program-source-p source) (second source) (file-namestring source)))

(defun program-forms (source)
  "The DEFUNs of the program SOURCE, (:PROGRAM name system function): FUNCTION, a string naming a
symbol in SYSTEM, is called with no arguments.  SYSTEM is loaded first if its package is missing,
since it depends on this one and so cannot be loaded before it."
  (destructuring-bind (name system function) (rest source)
    (declare (ignore name))
    (let ((colon (position #\: function)))
      (unless (find-package (subseq function 0 colon))
        (asdf:load-system system))
      (funcall (find-symbol (subseq function (1+ colon)) (subseq function 0 colon))))))

(defun source-forms (source)
  "The DEFUN forms of SOURCE: a file, a program (:PROGRAM name system function) or forms given
directly, (:FORMS name forms).  A file's top-level forms are read into DJOS-COLD-SOURCE, which uses
only COMMON-LISP so the compiler sees the standard symbols whatever the user's init file does."
  (if (program-source-p source)
      (if (eq (first source) :forms) (third source) (program-forms source))
      (let ((*package* (find-package "DJOS-COLD-SOURCE"))
            (*read-eval* nil))
        (with-open-file (stream source)
          (let next ((forms '()))
            (let ((form (read stream nil stream)))
              (if (eq form stream)
                  (nreverse forms)
                  (next (cons form forms)))))))))

(defun defun-form-p (form)
  (and (consp form) (symbolp (first form)) (string= (symbol-name (first form)) "DEFUN")))

(defun optional-position (parameters)
  (position "&OPTIONAL" parameters :test (lambda (key p) (and (symbolp p) (string= key (symbol-name p))))))

(defun source-definitions (forms)
  "Alist of (name . arity) of the DEFUNs in FORMS; the arity counts every parameter, optional ones
included, as the compiled function takes them."
  (mapcan (lambda (form)
            (when (defun-form-p form)
              (list (cons (symbol-name (second form))
                          (count-if-not (lambda (p) (and (symbolp p) (string= (symbol-name p) "&OPTIONAL")))
                                        (third form))))))
          forms))

(defun source-minimums (forms)
  "Alist of (name . required-parameter-count) of the DEFUNs in FORMS that take &optional parameters."
  (mapcan (lambda (form)
            (let ((position (and (defun-form-p form) (optional-position (third form)))))
              (when position (list (cons (symbol-name (second form)) position)))))
          forms))

(defun crc32 (bytes)
  "The CRC-32 (reflected, polynomial #xEDB88320) of BYTES, as in FASL.md 11."
  (let ((crc #xFFFFFFFF))
    (map nil (lambda (byte)
               (setf crc (logxor crc byte))
               (dotimes (k 8)
                 (setf crc (if (logtest crc 1)
                               (logxor (ash crc -1) #xEDB88320)
                               (ash crc -1)))))
         bytes)
    (logxor crc #xFFFFFFFF)))

(defun compile-member (forms externals &optional minimums)
  "The COFF object (an octet vector) for the DEFUN forms FORMS.  EXTERNALS is an alist of
(name . arity) of functions defined by earlier members, MINIMUMS one of (name . required count) of
those that take &optional parameters."
  (let ((pathname (merge-pathnames "djos-member.obj" (uiop:temporary-directory)))
        (djos-compiler::*external-functions* externals)
        (djos-compiler::*external-minimums* minimums))
    (unwind-protect
         (progn (djos-compiler:compile-defun-to-object forms pathname)
                (with-open-file (stream pathname :element-type '(unsigned-byte 8))
                  (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
                    (read-sequence bytes stream)
                    bytes)))
      (ignore-errors (delete-file pathname)))))

(defun u32 (value)
  (mapcar (lambda (shift) (ldb (byte 8 shift) value)) '(0 8 16 24)))

(defun member-frame (bytes index)
  "BYTES preceded by its 16-byte bundle frame: \"LFB1\", length, index, CRC-32."
  (concatenate '(vector (unsigned-byte 8))
               (map 'vector #'char-code "LFB1")
               (u32 (length bytes)) (u32 index) (u32 (crc32 bytes))
               bytes))

(defun build-bundle (sources &key externals external-minimums)
  "Compiles each of SOURCES in order and links them into a bundle.  Returns the bundle (an octet
vector), the alist of (name . arity) of everything defined, EXTERNALS included, and the alist of
(name . required count) of the functions among them that take &optional parameters."
  (let ((definitions (copy-list externals))
        (minimums (copy-list external-minimums))
        (frames '()))
    (let ((index 0))
      (dolist (source sources)
        (let ((forms (source-forms source)))
          (push (member-frame (compile-member forms definitions minimums) index) frames)
          (setf definitions (append (source-definitions forms) definitions)
                minimums (append (source-minimums forms) minimums)))
        (incf index)))
    (values (coerce (apply #'concatenate '(vector (unsigned-byte 8)) (reverse frames))
                    '(simple-array (unsigned-byte 8) (*)))
            definitions
            minimums)))

(defun library-exports-source (definitions)
  "The last member of a library FASL: LIBRARY-EXPORTS, its entry, takes no arguments and returns an
alist of (name . function) for every function named in DEFINITIONS, an alist of (name . arity), in
order.  The functions are defined by earlier members, so each (FUNCTION name) is a closure over an
entry that the on-target loader resolves."
  (let ((pairs (mapcar (lambda (definition)
                         (let ((name (first definition)))
                           `(cons ,name (function ,(intern name "DJOS-COLD-SOURCE")))))
                       definitions)))
    (list :forms "exports"
          `((defun ,(intern "LIBRARY-EXPORTS" "DJOS-COLD-SOURCE") ()
              ,(reduce (lambda (pair rest) `(cons ,pair ,rest)) pairs :from-end t :initial-value nil))))))

(defun build-library (&optional (sources *library-sources*))
  "Compiles SOURCES (by default *LIBRARY-SOURCES*) into a library FASL (COLD.md 6.7): an LFB1 bundle
of their members in order, then the member of LIBRARY-EXPORTS-SOURCE.  The library links against
nothing but the kernel's exports, so the cold image and the OS session can both load it.  Returns
the bundle and the alist of (name . arity) of the functions it exports."
  (multiple-value-bind (bundle definitions minimums) (build-bundle sources)
    ;; SOURCE-DEFINITIONS returns a fresh list, so MAPCAN may splice them
    (let ((exports (mapcan (lambda (source) (source-definitions (source-forms source))) sources)))
      (when (/= (length exports) (length (remove-duplicates exports :key #'car :test #'string=)))
        (error "A library defines a function twice: ~S" (mapcar #'car exports)))
      (values (concatenate '(simple-array (unsigned-byte 8) (*))
                           bundle
                           (member-frame (compile-member (source-forms (library-exports-source exports))
                                                         definitions minimums)
                                         (length sources)))
              exports))))

(defun write-library (pathname &optional (sources *library-sources*))
  "Writes BUILD-LIBRARY's FASL for SOURCES to PATHNAME; returns PATHNAME and the exports."
  (multiple-value-bind (bundle exports) (build-library sources)
    (values (write-octets pathname bundle) exports)))

(defun write-octets (pathname bytes)
  (ensure-directories-exist pathname)
  (with-open-file (stream pathname :direction :output :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
    (write-sequence bytes stream))
  pathname)

(defun serial-warm-source (source)
  "SOURCE reduced to its DEFUNs, for the serial transport, whose kernel loader links plain COFF
members and calls the first function of the last one."
  (list :forms (source-name source) (remove-if-not #'defun-form-p (source-forms source))))

(defun build-cold-image (directory &key (cold *cold-sources*) (warm *warm-sources*)
                                     (warm-transport :esp) (argument 5) semispace-limit)
  "Builds the cold image under DIRECTORY: esp/EFI/BOOT/BOOTX64.EFI (the boot kernel with the
cold bundle linked in), cold.bundle, warm.bundle and manifest.sexp.  With WARM-TRANSPORT :ESP (the
default) the warm bundle is a bundle of FASL members (BUILD-FASL-BUNDLE) written to esp/warm.bundle,
which the UEFI stage stages and COLD-FASLOAD loads (COLD.md 6.1, 6.5); with :SERIAL it is a plain
bundle of the warm sources' DEFUNs that the kernel reads from the serial port and links itself.
Returns a plist with the bundles and definitions."
  (check-type warm-transport (member :esp :serial))
  (multiple-value-bind (cold-bundle cold-definitions cold-minimums) (build-bundle cold)
    (let ((warm-bundle (and warm (if (eq warm-transport :esp)
                                     (build-fasl-bundle warm :externals cold-definitions
                                                             :external-minimums cold-minimums)
                                     (build-bundle (mapcar #'serial-warm-source warm)
                                                   :externals cold-definitions
                                                   :external-minimums cold-minimums))))
          (kernel (merge-pathnames "esp/EFI/BOOT/BOOTX64.EFI" directory))
          (staged (merge-pathnames "esp/warm.bundle" directory)))
      (ensure-directories-exist kernel)
      (funcall (find-symbol "BUILD-KERNEL!" "DJOS-KERNEL") kernel nil argument
               :bundle cold-bundle :warm (and warm (if (eq warm-transport :esp) :esp t))
               :semispace-limit semispace-limit)
      (write-octets (merge-pathnames "cold.bundle" directory) cold-bundle)
      (when warm-bundle (write-octets (merge-pathnames "warm.bundle" directory) warm-bundle))
      (if (and warm-bundle (eq warm-transport :esp))
          (write-octets staged warm-bundle)
          (when (probe-file staged) (delete-file staged)))
      (with-open-file (stream (merge-pathnames "manifest.sexp" directory)
                              :direction :output :if-exists :supersede)
        (let ((*package* (find-package "KEYWORD")))
          (prin1 (list :cold (mapcar #'source-name cold)
                       :warm (mapcar #'source-name warm) :warm-transport warm-transport
                       :cold-bytes (length cold-bundle) :cold-crc32 (crc32 cold-bundle)
                       :warm-bytes (length warm-bundle)
                       :definitions (reverse cold-definitions))
                 stream)))
      (list :cold-bundle cold-bundle :warm-bundle warm-bundle :definitions cold-definitions
            :kernel kernel))))
