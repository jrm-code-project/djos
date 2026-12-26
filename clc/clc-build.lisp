;;; -*- mode: lisp; -*-
;;; The runtime's build (D43, D48): which runtime files make the genesis unit and the warm modules,
;;; the forms each unit is compiled from, FASL frames and the initrd.  Portable: the host's tests
;;; (clc-test.lisp, clc-selfhost.lisp) and the target (M7, which rebuilds the runtime and compares
;;; it with what it booted from) run the same code.  READ-FILE arguments are functions from a
;;; runtime file's name ("lists") to its forms, read as the target reads them.

(in-package "DJOS-CLC")

(defparameter *runtime-files*
  '("macros" "loop" "boot" "genesis" "lists" "struct" "sequences" "arrays" "numbers" "floats" "strings" "types"
    "packages" "symbols" "conditions" "hashtables" "keyboard-events" "keystate" "ps2-keyboard" "vmbus-keyboard" "streams" "reader" "print" "format" "pprint" "syntax" "eval" "clos" "clos-classes" "clos-generics" "clos-dispatch" "clos-standard" "clos-mop" "subtypep" "pathnames" "environment"
    "kernel-interface" "time" "address-spaces" "text-console" "frame-pool" "thread-areas" "room"
    "bytes" "acpi" "system" "debug" "lexical-environments" "inspect" "threads" "stepper" "weak-pointers" "random" "advice" "completion-ports" "security" "regions"
    "pci" "virtio" "virtio-net" "net" "net-udp" "net-tcp" "net-tcp-connections" "net-http" "net6"
    "graphics" "block" "nvme" "ahci" "storvsc" "netvsc" "e1000" "xhci" "usbip" "camera" "iommu" "mouse" "hv-util" "hypervisor" "hyperv" "hypervisor-qemu"
    "partitions" "fat" "fat-directories" "fat-files" "mounts" "boot-volume" "boot-disks"
    "lfs" "lfs-mount" "ntfs" "ntfs-write" "ntfs-mount" "mapped-files" "sha256" "store" "object-files" "elf" "processes" "process-memory" "process-files" "syscalls" "process-signals" "process-fork" "process-terminal" "process-epoll" "run-program"
    "cffi-elf" "cffi-linux" "cffi" "zlib" "crypto" "x509" "tls"
    "pe" "nt" "win32" "win32-files" "win32-printf" "win32-libc" "win32-functions" "win32-run"
    "win32-gui" "win32-screen" "win32-painting" "win32-focus" "win32-dcs" "win32-resources"
    "win32-windows" "win32-messages" "win32-registry" "win32-gui-functions" "win32-input"
    "win32-console" "win32-crt" "win32-crt-strings" "win32-crt-streams" "win32-crt-files" "win32-crt-processes" "win32-crt-time" "win32-system" "win32-crt-math"
    "win32-threads" "win32-exceptions" "win32-sockets"
    "win32-async" "win32-async-sockets" "win32-async-files" "win32-thread-pool" "win32-go" "win32-schannel"
    "win32-gdi" "win32-truetype" "win32-cff" "win32-font-variations" "win32-font-raster" "win32-tt-instructions" "win32-fonts"
    "win32-icons" "win32-images" "win32-ole-drag" "win32-clipboard" "win32-com" "win32-storage" "win32-compound-files" "win32-automation" "win32-property-sets" "win32-com-classes"
    "win32-dialogs" "win32-dialog-drawing" "win32-dialog-controls" "win32-dialog-input" "win32-dialog-items"
    "win32-control-windows" "win32-common" "win32-listview" "win32-treeview" "win32-tabs" "win32-tooltips" "win32-library"
    "sb-thread" "sb-concurrency" "sb-ext")
  "The runtime's files (clc-runtime/NAME.lisp) in load order.")

(defparameter *macro-files* '("macros" "loop")
  "Runtime files of macros and their compile-time helpers: compiled twice, first for the host only,
then (at the end of the runtime) for the target only.")

(defparameter *genesis-files* '("boot" "genesis")
  "The runtime files of the genesis unit, besides the macro files (compiled for the host only).")

(defvar *trace-load* nil
  "NIL disables load tracing. T reports completed files; a file name also traces its top-level forms.")

(defun trace-marker (text)
  "Generate a target form that writes TEXT and a newline one character at a time, without relying
on the warm printer or streams."
  `(progn ,@(map 'list (lambda (c) `(djos-system::bootstrap-write-char ,c)) (format nil "~A~%" text))))

(defun traced-file-forms (name forms)
  "Add load progress markers to FORMS according to *TRACE-LOAD*. A matching file name requests
per-form tracing rather than just file completion."
  ;; *TRACE-LOAD* naming a file reports each of its toplevel forms; T reports each file
  (append (if (equal *trace-load* name)
              (let ((i -1))
                (mapcan (lambda (f)
                          (incf i)
                          (list f (trace-marker (format nil "CLC-FORM ~A ~D ~A" name i
                                                        (if (consp f) (if (consp (cdr f)) (second f) (car f)) f)))))
                        forms))
              forms)
          (when *trace-load* (list (trace-marker (format nil "CLC-LOADED ~A" name))))))

(defun defined-function-names (forms)
  "Collect DEFUN names in FORMS, including definitions inside PROGN and EVAL-WHEN, to avoid
generating duplicate primitive wrappers."
  (let ((names '()))
    (labels ((walk (f)
               (when (consp f)
                 (cond ((member (car f) '(progn eval-when)) (mapc #'walk (if (eq (car f) 'progn) (cdr f) (cddr f))))
                       ((eq (car f) 'defun) (push (second f) names))))))
      (mapc #'walk forms))
    names))

(defparameter *frame-primitives*
  '(djos-system::%nargs djos-system::%arg djos-system::%arg-supplied? djos-system::%rest-list
    djos-system::%raw-call djos-system::%lap
    djos-system::%structure-read djos-system::%structure-write djos-system::%structure-test)
  "Primitives that have no function of their own: those that read the calling function's frame,
and %LAP (D94), whose first argument is code.")

(defun primitive-function-forms (defined)
  "DEFUNs giving each fixed-arity open-coded primitive not otherwise DEFINED a function (for
FUNCALL, APPLY, #' and EVAL)."
  (let ((forms '()))
    (maphash (lambda (name entry)
               (destructuring-bind (min max &rest more) entry
                 (declare (ignore more))
                 (when (and (eql min max) (not (member name defined)) (not (member name *frame-primitives*)))
                   (let ((args (let ((names '()))
                                 (dotimes (i min (nreverse names))
                                   (push (intern (format nil "A~D" i) "DJOS-SYSTEM") names)))))
                     (push `(defun ,name ,args (,name ,@args)) forms)))))
             *primitives*)
    (sort forms #'string< :key (lambda (f) (symbol-name (second f))))))

(defun genesis-forms (read-file)
  "The genesis unit: the runtime's macros for the host, then boot.lisp, the primitives' functions and
genesis.lisp, then the call that loads the warm modules from the initrd."
  (let ((defined (mapcan (lambda (name) (defined-function-names (funcall read-file name))) *runtime-files*)))
    (append
     ;; the host's compiler learns the runtime's macros from their files.  The target's compiler has
     ;; them already, from the runtime it runs: evaluating the files again would replace the running
     ;; system's macros and their helpers.
     #-djos '((djos-system::compile-mode :host-only))
     #-djos (fold-right #'append (mapcar read-file *macro-files*) nil)
     '((djos-system::compile-mode :normal :dump-macros t))
     (fold-right #'append
                 (mapcar (lambda (name)
                           (append (traced-file-forms name (funcall read-file name))
                                   (when (string= name "boot")
                                     (primitive-function-forms defined))))
                         *genesis-files*)
                 nil)
     '((djos-system::%genesis-load)))))

(defun warm-module-names ()
  "The warm modules in load order: each runtime file after genesis, then the macro files."
  (append (remove-if (lambda (name) (or (member name *genesis-files* :test #'string=)
                                        (member name *macro-files* :test #'string=)))
                     *runtime-files*)
          *macro-files*))

(defun warm-module-unit-forms (name read-file)
  "The forms of the warm module NAME: a macro file for the target only, any other with its macros
installed at load time."
  (if (member name *macro-files* :test #'string=)
      (append '((djos-system::compile-mode :target-only))
              (traced-file-forms name (funcall read-file name))
              '((djos-system::compile-mode :normal)))
      (append '((djos-system::compile-mode :normal :dump-macros t))
              (traced-file-forms name (funcall read-file name)))))

(defun warm-module-forms (read-file)
  "The warm modules in load order: a list of (name . forms)."
  (mapcar (lambda (name) (cons name (warm-module-unit-forms name read-file))) (warm-module-names)))

;;; ---- FASL bundles and the initrd

(defun octets-crc32 (bytes)
  "The CRC-32 (reflected, polynomial #xEDB88320) of the octet vector BYTES, as in FASL.md 11."
  (let ((crc #xFFFFFFFF))
    (dotimes (i (length bytes))
      (setf crc (logxor crc (aref bytes i)))
      (dotimes (k 8)
        (setf crc (if (logtest crc 1)
                      (logxor (ash crc -1) #xEDB88320)
                      (ash crc -1)))))
    (logxor crc #xFFFFFFFF)))

(defun string-octets (string)
  "Copy character codes into an octet vector for the initrd. Reject codes above 255 rather than
silently truncating them."
  (map '(simple-array (unsigned-byte 8) (*))
       (lambda (c) (let ((code (char-code c))) (assert (< code 256)) code))
       string))

(defun octet-writer (size)
  "An octet vector of SIZE bytes and a function that writes an octet vector or a 32-bit
little-endian integer at the next position: the build's outputs are made at their final size,
which keeps building a large initrd from allocating its size many times over."
  (let ((out (make-array size :element-type '(unsigned-byte 8) :initial-element 0)) (position 0))
    (values out
            (lambda (x)
              (if (integerp x)
                  (dotimes (k 4) (setf (aref out position) (ldb (byte 8 (* 8 k)) x)) (incf position))
                  (progn (replace out x :start1 position) (incf position (length x))))))))

(defun fasl-bundle (members)
  "A FASL bundle (FASL.md 11) of the byte vectors MEMBERS: each preceded by its 16-byte frame,
\"LFB1\", length, index, CRC-32."
  (multiple-value-bind (out put)
      (octet-writer (fold-left (lambda (size m) (+ size djos-constants:+lfb-header-bytes+ (length m)))
                               0 members))
    (let emit ((remaining members) (index 0))
      (if (endp remaining)
          out
          (let ((m (first remaining)))
            (funcall put djos-constants:+lfb-magic+)
            (funcall put (length m)) (funcall put index) (funcall put (octets-crc32 m))
            (funcall put m)
            (emit (rest remaining) (1+ index)))))))

(defun write-initrd (files put)
  "Writes the initrd (clc-runtime/system.lisp) of FILES, a list of (name . contents), through PUT, a
function of an octet vector or a 32-bit little-endian integer (OCTET-WRITER).  CONTENTS is a string,
an octet vector, or a function that returns one when the file is written."
  (funcall put (string-octets "DJOSINRD"))
  (funcall put 1) (funcall put (length files))
  (dolist (file files)
    (let* ((contents (cdr file))
           (name (string-octets (car file)))
           (data (cond ((functionp contents) (funcall contents))
                       ((stringp contents) (string-octets contents))
                       (t contents)))
           (entry (+ 8 (length name) (length data))))
      ;; each entry is padded to 8 bytes, so every entry starts 8-aligned after the 16-byte header
      (funcall put (length name)) (funcall put (length data))
      (funcall put name) (funcall put data)
      (funcall put (make-array (mod (- entry) 8) :element-type '(unsigned-byte 8) :initial-element 0)))))

(defun initrd-bytes (files)
  "The initrd of FILES (WRITE-INITRD) as an octet vector; contents are strings or octet vectors."
  (multiple-value-bind (out put)
      (octet-writer (fold-left (lambda (size file)
                                 (destructuring-bind (name . contents) file
                                   (let ((entry (+ 8 (length name) (length contents))))
                                     (+ size entry (mod (- entry) 8)))))
                               16 files))
    (write-initrd files put)
    out))

(defun map-runtime-units (function read-file)
  "Compiles the runtime from the files READ-FILE reads, in load order (each unit sees the
compile-time definitions of the ones before it, and the bodies of their functions declaimed INLINE), and calls FUNCTION with the name and the COFF bytes
of each unit as it is made: \"genesis\", then each warm module.  One file's forms at a time, and
the caller keeps what it wants."
  (let ((*inline-bodies* (make-hash-table :test #'eq)))
    (funcall function "genesis" (unit-object-bytes (genesis-forms read-file) :name "RT" :runtime t))
    (dolist (name (warm-module-names))
      (funcall function name (unit-object-bytes (warm-module-unit-forms name read-file) :name (string-upcase name))))))

(defun build-runtime (read-file)
  "The runtime compiled from the files READ-FILE reads: the genesis unit's COFF bytes, and the warm
modules, a list of (name . COFF bytes) in load order."
  (let ((genesis nil) (modules '()))
    (map-runtime-units (lambda (name bytes)
                         (if (string= name "genesis") (setq genesis bytes) (push (cons name bytes) modules)))
                       read-file)
    (values genesis (nreverse modules))))
