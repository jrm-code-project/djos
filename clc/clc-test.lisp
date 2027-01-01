;;; -*- mode: lisp; -*-
;;; CLC tests.  CLC-QEMU compiles the runtime and a list of test forms into one unit, boots it in
;;; QEMU and compares what the target prints for each form (PRIN1 of the list of its values) with
;;; what the host prints for the same form.
;;;
;;; This file is the harness, the corpora and the harness's own tests; the other tests are in clc-test-NAME.lisp,
;;; loaded in this order: compiler, kernel, threads, ring3, processes, waits, network, servers, usbip, storage,
;;; images, memory (CLC-QEMU), and ir (CLC, on the host).  Each needs its own IN-SUITE (EVERY-TEST-HAS-A-SUITE).

(defpackage "DJOS-CLC-TEST"
  (:documentation "Host-side FiveAM suites and test harness for CLC.  RUN-TARGET compiles and boots
forms under QEMU; COMPARE-ON-TARGET checks their printed results against host evaluation.")
  (:use "COMMON-LISP" "FIVEAM")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT")
  (:export "CLC" "CLC-QEMU" "RUN-TARGET" "COMPARE-ON-TARGET")
  (:import-from "DJOS-KERNEL" "INTEGER-RANGE")
  ;; the runtime's build (clc-build.lisp), which the target runs too
  (:import-from "DJOS-CLC" "*RUNTIME-FILES*" "*MACRO-FILES*" "*GENESIS-FILES*" "*TRACE-LOAD*"
                "TRACE-MARKER" "TRACED-FILE-FORMS" "DEFINED-FUNCTION-NAMES" "*FRAME-PRIMITIVES*"
                "PRIMITIVE-FUNCTION-FORMS" "FASL-BUNDLE" "INITRD-BYTES"))

(in-package "DJOS-CLC-TEST")

(def-suite clc :description "Host-only checks of CLC's IR, optimizer, assembler and build tools.")
(def-suite clc-qemu :description "Boot CLC programs in QEMU to compare corpus results with SBCL and
exercise the kernel, runtime, drivers and applications on the target.")

;;; The target's backquote on the host (M7): the target's reader (clc-runtime/reader.lisp) expands
;;; backquote as it reads, into APPEND, LIST and COPY-LIST; SBCL's reader leaves quasiquote
;;; structures that CLC expands into CONS and APPEND.  Reading the target's sources with this
;;; readtable makes the code the host compiles the code the target compiles.

(defvar *target-backquote-depth* 0
  "Number of enclosing backquotes still in effect while reading target source.  Each comma
temporarily removes one level while reading its operand; a comma at depth zero is an error.")

(defun target-unquote? (x)
  "Return true if X is a marker form for comma, comma-at or comma-dot in *TARGET-READTABLE*."
  (and (consp x) (member (car x) '(target-unquote target-unquote-splicing target-unquote-nsplicing))))

(defun target-backquote-expand (x)
  "Return the target reader's expansion of backquoted X.  Expand lists and simple vectors
recursively, unwrap an ordinary comma and reject a splice directly under the backquote."
  ;; BACKQUOTE-EXPAND, clc-runtime/reader.lisp
  (cond ((and (consp x) (eq (car x) 'target-unquote)) (second x))
        ((target-unquote? x) (error ",@ after backquote in ~S." x))
        ((consp x) (target-backquote-list x))
        ((simple-vector-p x) (list 'apply '#'vector (target-backquote-list (coerce x 'list))))
        ((or (symbolp x) (consp x)) (list 'quote x))
        (t x)))

(defun target-backquote-list (x)
  "Build the target's list-construction form for X, including a dotted or unquoted tail.
Ordinary elements become singleton lists; comma-at copies its splice and comma-dot uses it
directly.  Omit APPEND for a single LIST form to match the target's generated code."
  ;; BACKQUOTE-LIST, clc-runtime/reader.lisp
  (let ((pieces (let next ((x x) (pieces '()))
                  (cond ((null x) (nreverse pieces))
                        ((or (atom x) (eq (car x) 'target-unquote))
                         (nreverse (cons (target-backquote-expand x) pieces)))
                        ((and (consp (car x)) (eq (caar x) 'target-unquote-splicing))
                         (next (cdr x) (cons (list 'copy-list (second (car x))) pieces)))
                        ((and (consp (car x)) (eq (caar x) 'target-unquote-nsplicing))
                         (next (cdr x) (cons (second (car x)) pieces)))
                        (t (next (cdr x) (cons (list 'list (target-backquote-expand (car x))) pieces)))))))
    (if (and pieces (null (cdr pieces)) (consp (car pieces)) (eq (caar pieces) 'list))
        (car pieces)
        (cons 'append pieces))))

(defparameter *target-readtable*
  (let ((readtable (copy-readtable nil)))
    (set-macro-character
     #\` (lambda (stream char)
           (declare (ignore char))
           (target-backquote-expand (let ((*target-backquote-depth* (1+ *target-backquote-depth*)))
                                      (read stream t nil t))))
     nil readtable)
    (set-macro-character
     #\, (lambda (stream char)
           (declare (ignore char))
           (when (<= *target-backquote-depth* 0) (error "Comma not inside a backquote."))
           (let* ((next (read-char stream t nil t))
                  (kind (case next
                          (#\@ 'target-unquote-splicing)
                          (#\. 'target-unquote-nsplicing)
                          (t (unread-char next stream) 'target-unquote))))
             (list kind (let ((*target-backquote-depth* (1- *target-backquote-depth*)))
                          (read stream t nil t)))))
     nil readtable)
    readtable)
  "The host's readtable for the target's sources: backquote as the target's reader expands it.")

(defun runtime-source-text (name)
  "Use the same LF source for host compilation and the self-host initrd, including inside strings."
  (remove #\Return (uiop:read-file-string
                    (asdf:system-relative-pathname "djos-clc" (format nil "clc-runtime/~A.lisp" name)))))

(defun text-lines (text)
  "The lines of the string TEXT, without their newlines; one that TEXT ends in the middle of counts too."
  (with-input-from-string (in text)
    (let next ((lines '()))
      (let ((line (read-line in nil)))
        (if line (next (cons line lines)) (nreverse lines))))))

(defun runtime-file-forms (name)
  "Read the forms of clc-runtime/NAME.lisp with the target's backquote expansion so that
host and self-hosted builds compile the same source forms."
  (let ((*readtable* *target-readtable*))
    (with-input-from-string (stream (runtime-source-text name))
      (djos-clc::read-source-stream stream "DJOS-SYSTEM"))))

(defparameter *separate-runtime-files* '("win32-console" "win32-crt" "win32-crt-strings" "win32-crt-streams" "win32-crt-files" "win32-crt-processes" "win32-crt-time" "win32-system" "win32-crt-math"
                                                "win32-threads" "win32-exceptions" "win32-sockets"
                                                "win32-async" "win32-async-sockets" "win32-async-files" "win32-thread-pool" "win32-go"
                                                "crypto" "x509" "tls" "win32-schannel" "win32-gdi" "win32-truetype" "win32-cff" "win32-font-variations"
                                                "win32-font-raster" "win32-tt-instructions" "win32-fonts"
                                                "win32-icons" "win32-images" "win32-ole-drag" "win32-clipboard" "win32-com" "win32-storage" "win32-compound-files" "win32-automation" "win32-property-sets" "win32-com-classes"
                                                "win32-dialogs" "win32-dialog-drawing" "win32-dialog-controls" "win32-dialog-input" "win32-dialog-items"
                                                "win32-control-windows" "win32-common" "win32-listview" "win32-treeview" "win32-tabs" "win32-tooltips" "win32-library")
  "Runtime files RUNTIME-FORMS leaves out (D150): with them one unit has more than the 65535 relocations a
COFF section can count, and nothing the single-unit runtime is booted for needs them.")

(defun runtime-forms ()
  "Return the runtime as one compilation unit's forms, without *SEPARATE-RUNTIME-FILES*.  Install macros on
the host first, insert wrappers for primitives not defined by the runtime after boot.lisp, and emit
the target's macro definitions last.  Restore normal compilation mode at the end."
  (let* ((files (mapcar (lambda (name) (cons name (runtime-file-forms name)))
                        (remove-if (lambda (name) (member name *separate-runtime-files* :test #'string=)) *runtime-files*)))
         (defined (apply #'append (mapcar (lambda (file) (defined-function-names (cdr file))) files))))
    (flet ((macro-file? (file)
             "Identify a source entry compiled separately for host and target macro definitions."
             (member (car file) *macro-files* :test #'string=)))
      (append
       '((djos-system::compile-mode :host-only))
       (apply #'append (mapcar (lambda (file) (and (macro-file? file) (cdr file))) files))
       '((djos-system::compile-mode :normal :dump-macros t))
       (apply #'append (mapcar (lambda (file)
                                 (append (and (not (macro-file? file)) (traced-file-forms (car file) (cdr file)))
                                         (and (string= (car file) "boot") (primitive-function-forms defined))))
                               files))
       '((djos-system::compile-mode :target-only))
       (apply #'append (mapcar (lambda (file) (and (macro-file? file) (traced-file-forms (car file) (cdr file))))
                               files))
       '((djos-system::compile-mode :normal))))))

;;; ---- the split runtime (COLD.md 6.9, D43): a small genesis unit linked into the kernel, and the
;;; other runtime files as warm modules, native FASLs in the initrd that genesis loads in order

(defun genesis-forms ()
  "Return the forms linked into the kernel for a split boot, including host macro setup,
primitive wrappers and the call that loads the remaining runtime from the initrd."
  (djos-clc::genesis-forms #'runtime-file-forms))
(defun warm-module-forms ()
  "Return (name . forms) pairs for the runtime units loaded after genesis, in load order.
Read each source with the same target readtable as the embedded unit."
  (djos-clc::warm-module-forms #'runtime-file-forms))

(defvar *split-runtime* nil
  "Last split runtime compiled, as (trace-load genesis-bytes . ((name . unit-bytes) ...)).
SPLIT-RUNTIME reuses it while *TRACE-LOAD* is unchanged; clear it to force a rebuild.")

(defun split-runtime ()
  "The genesis unit's COFF bytes and the warm modules, a list of (name . COFF bytes), compiled on the
host in load order (each unit sees the compile-time definitions of the ones before it)."
  (unless (and *split-runtime* (equal (first *split-runtime*) *trace-load*))
    (multiple-value-bind (genesis modules) (djos-clc::build-runtime #'runtime-file-forms)
      (setf *split-runtime* (list* *trace-load* genesis modules))))
  (values (second *split-runtime*) (cddr *split-runtime*)))

;; the disks and boots of one process hold the same modules, and their checksums take seconds
(defvar *module-bundles* (make-hash-table :test #'eq :weakness :key)
  "The FASL bundles MODULE-FILES made, by the octet vector of the module.")

(defun module-files (modules)
  "MODULES, warm modules as SPLIT-RUNTIME gives them, as initrd files: ((\"/boot/NAME.fasl\" . bundle) ...)."
  (mapcar (lambda (module)
            (destructuring-bind (name . bytes) module
              (cons (format nil "/boot/~A.fasl" name)
                    (or (gethash bytes *module-bundles*)
                        (setf (gethash bytes *module-bundles*) (fasl-bundle (list bytes)))))))
          modules))

(defconstant +test-memory-mib+ 768
  "Guest RAM for ordinary runtime boots, including the contiguous Lisp arena above 256 MiB.")

(defconstant +test-dma-pool-bytes+ (* 48 1024 1024)
  "The DMA pool of ordinary runtime boots: the warm modules' code (2 MiB pages from its top, D108) and the drivers'
buffers.  32 MiB stopped leaving room for an LFS boot's AHCI ports once D167's modules took another code page.")

(defun unit-forms-objects (forms name)
  "FORMS, to run after the runtime, compiled as one unit called NAME: a list of its COFF bytes, or of the bytes of
several units, each of a part of FORMS in order, when it has more relocations than a COFF section can count."
  (handler-case
      ;; as in the single unit, their macros are dumped
      (list (djos-clc::unit-object-bytes (cons '(djos-system::compile-mode :normal :dump-macros t) forms) :name name))
    (error (e)
      (if (and (search "too many relocations" (princ-to-string e)) (rest forms))
          (let* ((middle (ceiling (length forms) 2)) (first (subseq forms 0 middle))
                 ;; the second part begins in the package the first one ends in
                 (package (find-if (lambda (form) (and (consp form) (eq (first form) 'in-package))) first :from-end t)))
            (append (unit-forms-objects first name)
                    (unit-forms-objects (append (and package (list package)) (subseq forms middle)) name)))
          (error e)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *wait-until-form*
    '(defun wait-until (test &optional (seconds 10))
      "Wait until TEST, a function of no arguments, returns true, SECONDS at most, and say so if it does not; its last value."
      (let ((end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
        (let next ()
          (let ((value (funcall test)))
            (cond (value)
                  ((> (get-internal-real-time) end) (format t "~&;; waited ~D s in vain~%" seconds) nil)
                  (t (sleep 1/100) (next)))))))
    "WAIT-UNTIL's definition, for the host, for the units of BOOT-SPLIT that call it and for WIN32-SCRIPT's scripts."))

(defun boot-split (unit-forms &key extra-files (timeout 120) (expect "DJOS: compiled code returned")
                                   (memory +test-memory-mib+) (dma-pool-bytes +test-dma-pool-bytes+) (unit-name "TEST")
                                   qemu-arguments poll)
  "Boots the split runtime: the genesis unit in the kernel, an initrd holding the warm modules
(/boot/NAME.fasl, in load order), EXTRA-FILES (a list of (name . contents)) and last, when
UNIT-FORMS is not empty, the unit of UNIT-FORMS (/boot/zz-UNIT-NAME.fasl, or several, numbered, when one cannot
hold them all: UNIT-FORMS-OBJECTS).  QEMU-ARGUMENTS are added
to QEMU's command line; POLL, a function, is called a few times a second while the guest runs.  UNIT-FORMS may call
WAIT-UNTIL.
Returns the serial output."
  (multiple-value-bind (genesis modules) (split-runtime)
    (let* ((units (and unit-forms
                       (unit-forms-objects (if (mentions? 'wait-until unit-forms) (cons *wait-until-form* unit-forms) unit-forms)
                                           unit-name)))
           (initrd (initrd-bytes
                    (append (module-files modules)
                            extra-files
                            (let ((index -1))
                              (mapcar (lambda (unit)
                                        (incf index)
                                        (cons (format nil "/boot/zz-~(~A~)~:[-~2,'0D~;~].fasl" unit-name (endp (rest units)) index)
                                              (fasl-bundle (list unit))))
                                      units))))))
      (boot-bundle (fasl-bundle (list genesis)) :timeout timeout :expect expect :initrd initrd
                   :memory memory :dma-pool-bytes dma-pool-bytes :qemu-arguments qemu-arguments
                   :poll poll))))

(macrolet ((define-wait-until () *wait-until-form*))
  (define-wait-until))

(defun mentions? (symbol form)
  "Whether SYMBOL is somewhere in FORM."
  (if (consp form)
      (or (mentions? symbol (car form)) (mentions? symbol (cdr form)))
      (eq symbol form)))

(defun read-octets-file (pathname)
  "The contents of the file PATHNAME, a fresh vector of (UNSIGNED-BYTE 8)."
  (with-open-file (in pathname :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b)))

(defun write-octets-file (path octets)
  "Write OCTETS verbatim to a binary file at PATH, replacing any previous
contents.  Return PATH after closing the file so QEMU can open the image."
  (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence octets out))
  path)

(defun octets-hex (octets)
  "OCTETS as lower-case hexadecimal digits, two for each."
  (format nil "~(~{~2,'0X~}~)" (coerce octets 'list)))

(defun temporary-path (name type &optional (directory (uiop:temporary-directory)))
  "A file NAME-number.TYPE in DIRECTORY, with a random number: parallel test runs must not share it."
  (merge-pathnames (format nil "~A-~D.~A" name (random 1000000000 (make-random-state t)) type) directory))

(defun virtio-disk-arguments (file &key (id "blk0") (format "raw"))
  "QEMU's arguments for a virtio-blk disk on FILE, in FORMAT (raw or vhdx); each disk of a guest needs its own ID."
  (list "-drive" (format nil "file=~A,if=none,format=~A,id=~A" file format id)
        "-device" (format nil "virtio-blk-pci,drive=~A,disable-legacy=on" id)))

(defun sock (name)
  "The symbol NAME of SB-BSD-SOCKETS, looked up at run time: the package is there only once a test has required it."
  (values (find-symbol name "SB-BSD-SOCKETS")))

(defun load-runtime-files (package names)
  "Evaluate on the host, in PACKAGE, the forms of the portable runtime files NAMES, but for their IN-PACKAGE, and IMPORTs
into COMMON-LISP-USER that serve the target."
  (let ((*package* (find-package package)))
    (dolist (name names)
      (with-open-file (in (asdf:system-relative-pathname "djos-clc" (format nil "clc-runtime/~A.lisp" name)))
        (let next ()
          (let ((form (read in nil in)))
            (unless (eq form in)
              (unless (and (consp form) (member (car form) '("IN-PACKAGE" "IMPORT") :test #'string=)) (eval form))
              (next))))))))

(defun text-octets (string)
  "STRING's character codes, all below 256, as octets."
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defparameter *qemu*
  (or (uiop:getenvp "DJOS_QEMU") (uiop:getenvp "QEMU")
      #+win32 "C:/Program Files/qemu/qemu-system-x86_64.exe"
      #-win32 "/usr/bin/qemu-system-x86_64")
  "Host path of the x86-64 QEMU executable launched by the target test harness.")
(defparameter *firmware*
  (or (uiop:getenvp "DJOS_FIRMWARE") (uiop:getenvp "OVMF")
      #+win32 "C:/Program Files/qemu/share/edk2-x86_64-code.fd"
      #-win32 "/usr/share/OVMF/OVMF_CODE.fd")
  "UEFI firmware image attached as read-only flash so QEMU can boot the test kernel from the ESP.")
(defvar *direct-loader* nil
  "The file of the direct loader (D239) that starts guests instead of *FIRMWARE*, or NIL; it sees only virtio-blk disks.")
(defvar *boot-count* 0
  "Per-process sequence number appended to timestamps to distinguish serial logs of rapid boots.")
(defvar *boot-serial* nil "The serial output file of the boot BOOT-BUNDLE is running, for POLL functions.")

(defun read-file-string (pathname)
  "Read PATHNAME as UTF-8, returning an empty string before QEMU creates the serial log.
Replace invalid or incomplete sequences with question marks so polling can race with writes."
  (with-open-file (stream pathname :if-does-not-exist nil :external-format '(:utf-8 :replacement #\?))
    (if stream
        (let ((s (make-string (file-length stream))))
          (subseq s 0 (read-sequence s stream)))
        "")))

(defun file-follower (pathname)
  "A function that returns what was written to PATHNAME since its last call, as Latin-1, after the end of what
it returned then: a message shorter than that end is whole in one of the results."
  (let ((position 0) (end ""))
    (lambda ()
      (with-open-file (in pathname :if-does-not-exist nil :external-format :latin-1)
        (let* ((new (make-string (if in (max 0 (- (file-length in) position)) 0)))
               (count (cond (in (file-position in position) (read-sequence new in)) (t 0)))
               (text (concatenate 'string end (subseq new 0 count))))
          (incf position count)
          (setq end (subseq text (max 0 (- (length text) 200))))
          text)))))

(defparameter *fatal-messages*
  '("DJOS: panic" "DJOS: PANIC" "arena exhausted" "Unhandled " "halted" "DJOS: stack overflow" "CLC error" "CLC: ")
  "What the kernel and the runtime print when a boot cannot go on.")

(defun await-boot (process serial expect timeout &key poll (failed? (constantly nil)))
  "Wait until SERIAL, the file that QEMU's PROCESS writes COM1 to, has EXPECT or one of *FATAL-MESSAGES*, or FAILED? is
true of its latest text, or TIMEOUT seconds of polling are over; call POLL, if given, between the looks.  Return QEMU's
exit code if it ended first, else NIL."
  (let ((new-text (file-follower serial)))
    (dotimes (count (* 20 timeout) nil)
      (let ((text (funcall new-text)))
        (when (search expect text) (return nil))
        (when (or (some (lambda (message) (search message text)) *fatal-messages*) (funcall failed? text))
          (sleep 1)                     ; the rest of the message may not be written yet
          (return nil)))
      (unless (sb-ext:process-alive-p process) (return (sb-ext:process-exit-code process)))
      (when poll (funcall poll))
      (sleep 0.05))))

;; a QEMU that was just killed can hold its files a little longer on Windows, all the more when
;; other test runs load the machine; a file left behind is not a test failure
(defun delete-file-patiently (pathname)
  "Deletes PATHNAME, retrying for up to 10 s; gives up quietly."
  (dotimes (attempt 100)
    (when (or (not (probe-file pathname)) (ignore-errors (delete-file pathname) t))
      (return))
    (sleep 0.1)))

;;; ---- starting QEMU: every guest of the harness goes through START-QEMU and STOP-QEMU

(defparameter *host-memory-reserve-mib* 8192
  "The most memory a starting guest must leave for the rest of the host, in MiB. A smaller guest leaves
its own size, so the many small ones run in what the 16 GiB ones left.")

(defun host-memory-mib ()
  "The memory the host can still promise to processes and the most it could, in MiB: Windows' available
commit and commit limit, which a guest's whole memory counts against from its start. NIL elsewhere,
where a guest takes its memory page by page."
  #+win32
  (let ((status (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0)))
    (setf (aref status 0) 64)           ; MEMORYSTATUSEX: its length, then seven sizes in bytes
    (sb-sys:with-pinned-objects (status)
      (sb-alien:alien-funcall
       (sb-alien:extern-alien "GlobalMemoryStatusEx" (function sb-alien:int sb-sys:system-area-pointer))
       (sb-sys:vector-sap status)))
    (values (ash (aref status 4) -20) (ash (aref status 3) -20))))

(defun host-room (memory &optional (available #'host-memory-mib))
  "Whether a guest of MEMORY MiB may start now: true if AVAILABLE cannot tell or the host has the memory
and as much again, up to the reserve; :NEVER if its limit is below that; else NIL. Also the free MiB."
  (let ((need (+ memory (min memory *host-memory-reserve-mib*))))
    (multiple-value-bind (free limit) (funcall available)
      (values (cond ((or (null free) (>= free need)) t) ((< limit need) :never) (t nil)) free))))

(defun wait-for-host-memory (memory &key (available #'host-memory-mib) (interval 2) (attempts 900))
  "Wait until HOST-ROOM lets a guest of MEMORY MiB start, so guests of test runs side by side take
turns. Return true once it does; NIL if it never could, or not within ATTEMPTS checks INTERVAL seconds
apart (30 minutes)."
  (dotimes (attempt attempts nil)
    (multiple-value-bind (room free) (host-room memory available)
      (when room (return (not (eq room :never))))
      (when (zerop attempt)
        (format t "~&; a ~D MiB guest waits for memory: the host has ~D MiB free~%" memory free)
        (finish-output)))
    (sleep interval)))

(defun call-with-guest-start-lock (thunk)
  "THUNK's values, computed while no other thread or test process of this Windows session is in here: a
guest's memory is checked and taken before the next guest looks. The system releases the mutex of a
process that dies. After 2 minutes go on without it, since a stuck holder must not stop every run."
  #-win32 (funcall thunk)
  #+win32
  (let ((mutex (sb-alien:alien-funcall
                (sb-alien:extern-alien "CreateMutexA" (function sb-alien:unsigned-long-long sb-alien:unsigned-long-long
                                                                sb-alien:int sb-alien:c-string))
                0 0 "Local\\djos-start-qemu"))
        (locked? nil))
    (when (zerop mutex) (error "CreateMutexA failed"))
    (unwind-protect
         (progn
           ;; 0: acquired; #x80: acquired from a holder that died
           (setq locked? (member (sb-alien:alien-funcall
                                  (sb-alien:extern-alien "WaitForSingleObject" (function sb-alien:unsigned-int sb-alien:unsigned-long-long
                                                                                         sb-alien:unsigned-int))
                                  mutex 120000)
                                 '(0 #x80)))
           (funcall thunk))
      (when locked?
        (sb-alien:alien-funcall (sb-alien:extern-alien "ReleaseMutex" (function sb-alien:int sb-alien:unsigned-long-long)) mutex))
      (sb-alien:alien-funcall (sb-alien:extern-alien "CloseHandle" (function sb-alien:int sb-alien:unsigned-long-long)) mutex))))

(defun qemu-messages (process)
  "What PROCESS, started by START-QEMU, has written to its standard error."
  (string-trim '(#\Return #\Newline #\Space) (read-file-string (getf (sb-ext:process-plist process) :messages))))

(defun connect-serial (process port)
  "A socket connected to the serial port QEMU's PROCESS serves at localhost PORT, or NIL if it ended first."
  (require :sb-bsd-sockets)
  (let ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp)))
    (dotimes (attempt 80 (error "No connection to the guest's serial port ~D" port))
      (unless (sb-ext:process-alive-p process) (return nil))
      (handler-case
          (progn (funcall (sock "SOCKET-CONNECT") socket #(127 0 0 1) port)
                 (return socket))
        (error () (sleep 0.25))))))

(defun launch-qemu (memory arguments machine serial-port)
  "Run QEMU as START-QEMU describes. Return its process, and the socket connected to SERIAL-PORT if
given, once it has claimed its memory or ended."
  (let* ((messages (merge-pathnames (format nil "qemu-messages-~D-~D.txt" (get-universal-time) (incf *boot-count*))
                                    (uiop:temporary-directory)))
         (process (sb-ext:run-program
                   *qemu*
                   ;; -nic none: no default NIC, whose option ROM OVMF would load (network tests add theirs)
                   ;; -cpu max: the launchers' CPU, unless ARGUMENTS name another (the last one counts)
                   (list* "-machine" machine "-m" (princ-to-string memory) "-display" "none" "-no-reboot" "-nic" "none"
                          "-cpu" "max"
                          (append (if *direct-loader*
                                      (list "-bios" "qboot.rom" "-kernel" (uiop:native-namestring *direct-loader*))
                                      (list "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" *firmware*)))
                                  (and serial-port
                                       (list "-serial" (format nil "tcp:127.0.0.1:~D,server=on,wait=on" serial-port)))
                                  arguments (djos-kernel:qemu-accelerator-arguments)))
                   :wait nil :output nil :error messages :if-error-exists :supersede)))
    (setf (getf (sb-ext:process-plist process) :messages) messages)
    (flet ((settle ()
             "Give QEMU 0.25 s: it claims its memory, or ends for lack of it or for bad arguments, in 0.1 s."
             (dotimes (poll 10) (when (sb-ext:process-alive-p process) (sleep 0.025)))))
      (settle)
      ;; a QEMU that waits for a connection claims its memory only after it
      (let ((socket (and serial-port
                         (handler-case (connect-serial process serial-port)
                           (error (c) (stop-qemu process) (error c))))))
        (when socket (settle))
        (values process socket)))))

(defun start-qemu (memory arguments &key (machine "q35") serial-port)
  "Start a headless guest of MEMORY MiB on MACHINE with the firmware or *DIRECT-LOADER*, no default NIC, ARGUMENTS and the
accelerator, once the host has the memory. With SERIAL-PORT, COM1 is that localhost port and the
second value a socket connected to it before the guest runs; a serial port in ARGUMENTS must not make
QEMU wait. If QEMU gives up at once, wait again when something else took the memory first, else signal
an error with its message. The caller ends it with STOP-QEMU."
  (let ((failures 0))
    (do () (nil)
      (let ((room? (wait-for-host-memory memory)))
        ;; wait without the lock, so a large guest does not hold up small ones; look again with it
        (multiple-value-bind (process socket)
            (call-with-guest-start-lock
             (lambda ()
               (when (or (not room?) (host-room memory))
                 (launch-qemu memory arguments machine serial-port))))
          (when process
            (when (or (sb-ext:process-alive-p process) (eql (sb-ext:process-exit-code process) 0))
              (return (values process socket)))
            (let ((text (qemu-messages process)))
              (when socket (ignore-errors (funcall (sock "SOCKET-CLOSE") socket)))
              (delete-file-patiently (getf (sb-ext:process-plist process) :messages))
              (unless (and room? (< (incf failures) 10)
                           (or (search "cannot set up guest memory" text) (search "failed to map GPA range" text)))
                (error "QEMU ended at once with code ~D: ~A" (sb-ext:process-exit-code process) text)))))))))

(defun stop-qemu (process)
  "End PROCESS, started by START-QEMU, if it still runs. If it had failed by itself, print why."
  (if (sb-ext:process-alive-p process)
      (progn (sb-ext:process-kill process 9)
             (sb-ext:process-wait process))
      (unless (eql (sb-ext:process-exit-code process) 0)
        (format t "~&; QEMU ended with code ~D: ~A~%" (sb-ext:process-exit-code process) (qemu-messages process))
        (finish-output)))
  (delete-file-patiently (getf (sb-ext:process-plist process) :messages)))

(defun boot-bundle (bundle &key (timeout 120) (expect "DJOS: compiled code returned") initrd (memory +test-memory-mib+)
                                (dma-pool-bytes (* 4 1024 1024)) qemu-arguments poll)
  "Build a kernel carrying BUNDLE and boot it in QEMU with MEMORY MiB and DMA-POOL-BYTES
reserved for DMA.  Write optional INITRD bytes to the ESP as warm.bundle (D42).  Append
QEMU-ARGUMENTS to the launch options and call POLL with no arguments between serial checks.
Stop QEMU on EXPECT, a fatal diagnostic or expiry of the TIMEOUT polling budget in seconds.
Return the serial log even if incomplete; the caller checks whether the boot succeeded.  The second value is
QEMU's exit code if the guest ended it (a power off: 0), else NIL."
  ;; A bare boot must not have to delete a previous boot's still-open warm.bundle on Windows.
  (let* ((root (merge-pathnames (if initrd "djos-clc-qemu/" "djos-clc-bare/")
                                (uiop:temporary-directory)))
         (boot (merge-pathnames "esp/EFI/BOOT/" root))
         (warm (merge-pathnames "esp/warm.bundle" root))
         (serial (merge-pathnames (format nil "serial-~D-~D.txt" (get-universal-time) (incf *boot-count*)) root))
         (code nil))
    (ensure-directories-exist boot)
    (setq *boot-serial* serial)
    (when initrd
      (write-octets-file warm initrd))
    (djos-kernel::build-kernel! (merge-pathnames "BOOTX64.EFI" boot) :bundle bundle
                                :warm (and initrd :esp) :dma-pool-bytes dma-pool-bytes)
    (let ((process (start-qemu memory
                               (list* "-drive" (format nil "file=fat:rw:~A,format=raw" (namestring (merge-pathnames "esp/" root)))
                                      "-serial" (format nil "file:~A" (namestring serial))
                                      qemu-arguments))))
      (unwind-protect
           (setq code (await-boot process serial expect timeout :poll poll))
        (stop-qemu process))
      (values (read-file-string serial) code))))

(defparameter *defining-operators*
  '(defun defvar defparameter defconstant defmacro defstruct defclass defgeneric
    defmethod deftype define-condition defsetf define-symbol-macro define-modify-macro
    define-setf-expander define-compiler-macro define-method-combination defpackage declaim)
  "Operators of the toplevel forms a corpus reports by name, not by value.")

(defun defining-form? (form)
  "Whether FORM is reported by name, and kept at toplevel so that its compile-time effects happen."
  (and (consp form) (member (car form) *defining-operators*)))

(defvar *genesis-boot* t
  "True: RUN-TARGET boots the split runtime (genesis unit plus warm modules from the initrd, D43);
false: one unit of the whole runtime and the test forms, linked into the kernel.")

(defun run-target (test-forms &key (timeout 120))
  "Compile TEST-FORMS in DJOS-CL-USER and return the serial log from a QEMU boot with a
TIMEOUT in seconds.  Report definitions by name and other forms by their list of values,
numbered from one.  *GENESIS-BOOT* selects split loading or a single embedded runtime unit."
  (let ((forms (append (list '(in-package "DJOS-CL-USER"))
                       (let next ((fs test-forms) (i 1) (reports '()))
                         (if (null fs)
                             (nreverse reports)
                             (let ((f (first fs)))
                               (next (rest fs) (1+ i)
                                     (cons (if (defining-form? f)
                                               `(progn ,f (djos-system::report-test-values ,i (list ',(let ((name (second f))) (if (consp name) (car name) name)))))
                                               `(djos-system::report-guarded ,i (lambda () (multiple-value-list ,f))))
                                           reports))))))))
    (if *genesis-boot*
        (boot-split forms :timeout timeout)
        (boot-bundle (fasl-bundle (list (djos-clc::unit-object-bytes (append (runtime-forms) forms) :name "RT" :runtime t)))
                     :timeout timeout))))

(defparameter *host-stack-bytes* (* 1024 1024 1024)
  "Control stack of the thread that evaluates corpus forms on the host.  SBCL does not make every call
DJOS makes a tail call (a primary method after :BEFORE methods, D46), so a loop a million calls deep
needs more than SBCL's default 2 MiB.")

(defun call-with-host-stack (thunk)
  "THUNK's value, computed in a thread whose control stack is *HOST-STACK-BYTES*.
SBCL makes a new thread in the memory of a finished one, laid out for the stack size of the moment, without
comparing sizes: a 2 MiB thread's memory taken for a 1 GiB one ends SBCL with `GC invariant lost'.  So finished
threads' memory is freed before each change of the size."
  (let ((size (sb-alien:extern-alien "thread_control_stack_size" sb-alien:unsigned))
        (result nil))
    (flet ((change-size (bytes)
             "Make BYTES the stack size of new threads, once no finished thread's memory is left for them."
             (sb-sys:without-interrupts (sb-thread::%dispose-thread-structs))
             (setf (sb-alien:extern-alien "thread_control_stack_size" sb-alien:unsigned) bytes)))
      (change-size *host-stack-bytes*)
      (unwind-protect
           (sb-thread:join-thread (sb-thread:make-thread (lambda () (setf result (funcall thunk)))
                                                         :name "corpus host evaluation"))
        (change-size size)))
    result))

(defun host-result (form)
  "Return the host comparison string for FORM, evaluating it on a fresh thread with enough
control stack for the recursive corpus tests."
  (call-with-host-stack (lambda () (host-result-1 form))))

(defun host-result-1 (form)
  "Evaluate FORM in DJOS-CL-USER and print its values as a list without pretty printing or
truncation.  Mirror RUN-TARGET by reporting a definition's name instead of its values.
Turn evaluation or printing errors into a diagnostic string for comparison."
  (let ((*package* (find-package "DJOS-CL-USER")) (*print-pretty* nil) (*print-circle* nil)
        (*print-length* nil) (*print-level* nil) (*print-lines* nil) (*print-right-margin* nil)
        (*print-miser-width* nil) (*print-pprint-dispatch* (copy-pprint-dispatch nil)))
    (handler-case (if (defining-form? form)
                      ;; reported by name, as on the target
                      (progn (eval form)
                             (prin1-to-string (list (let ((name (second form))) (if (consp name) (car name) name)))))
                      (prin1-to-string (multiple-value-list (eval form))))
      (error (e) (format nil "ERROR ~A" e)))))

(defun target-results (output)
  "Index serial OUTPUT by the integer following each line-initial CLC-TEST marker.  Return
a hash table of result strings, stripping carriage returns but retaining embedded newlines
up to the next result or DJOS diagnostic."
  ;; a result runs from its "CLC-TEST n " to the next line that starts a result or a kernel message
  (let ((results (make-hash-table))
        (text (remove #\Return output)))
    (flet ((line-start? (p)
             "Reject marker matches inside a line of printed result text."
             (or (= p 0) (char= (char text (1- p)) #\Newline)))
           (result-end (from)
             "Find the exclusive end of the multiline result starting at FROM."
             (let next ((q (position #\Newline text :start from)))
               (if (or (null q)
                       (eql (search "CLC-TEST " text :start2 (1+ q)) (1+ q))
                       (eql (search "DJOS: " text :start2 (1+ q)) (1+ q)))
                   (or q (length text))
                   (next (position #\Newline text :start (1+ q)))))))
      (let next ((start 0))
        (let ((p (search "CLC-TEST " text :start2 start)))
          (when p
            (if (not (line-start? p))
                (next (1+ p))
                (let* ((rest (+ p 9))
                       (space (position #\Space text :start rest))
                       (end (result-end (1+ space))))
                  (setf (gethash (parse-integer text :start rest :end space) results)
                        (subseq text (1+ space) end))
                  (next (max end (1+ p)))))))))
    results))

(defun compare-on-target (forms &key (timeout 120))
  "Run FORMS in one target boot with TIMEOUT in seconds, then evaluate them on the host.
Return mismatches in source order as (form host-string target-string), with NIL for missing
target results, and the full serial output as a second value."
  (let* ((output (run-target forms :timeout timeout))
         (results (target-results output)))
    (values (let next ((fs forms) (i 1) (diffs '()))
              (if (null fs)
                  (nreverse diffs)
                  (let* ((f (first fs))
                         (host (host-result f))
                         (target (gethash i results)))
                    (next (rest fs) (1+ i) (if (equal host target) diffs (cons (list f host target) diffs))))))
            output)))

(defun read-test-forms (name)
  "Return all forms in clc-tests/NAME.lisp in source order, interning unqualified names
in DJOS-CL-USER for both host evaluation and target compilation."
  (with-open-file (s (asdf:system-relative-pathname "djos-clc" (format nil "clc-tests/~A.lisp" name)))
    (let ((*package* (find-package "DJOS-CL-USER")))
      (unless (equal (read s) '(in-package "DJOS-CL-USER"))
        (error "Expected DJOS-CL-USER package declaration in corpus ~A" name))
      (let next ((forms '()))
        (let ((f (read s nil s)))
          (if (eq f s) (nreverse forms) (next (cons f forms))))))))

(in-suite clc-qemu)

(test qemu-start-failures
  "START-QEMU reports why QEMU gave up instead of leaving a test to wait for a guest that is not there."
  (flet ((failure (memory arguments)
           (handler-case (progn (stop-qemu (start-qemu memory arguments)) "started")
             (error (c) (princ-to-string c)))))
    (is (search "no-such-option" (failure 256 '("-no-such-option"))))
    ;; 16 TiB is beyond any commit limit, so it is an error at once, not a wait
    #+win32 (is (search "cannot set up guest memory" (failure (* 16 1024 1024) '())))
    (is (equal "started" (failure 256 '())))))

(test guests-claim-memory-before-the-next-starts
  "START-QEMU returns with the guest's memory taken from the host, also for a guest with SERIAL-PORT,
which waits for its connection first: otherwise the next guest would count the same memory as free."
  (dolist (port (list nil (djos-kernel::qemu-port 45890)))
    (let* ((free (progn (wait-for-host-memory 4096) (host-memory-mib))) (claimed nil))
      (multiple-value-bind (process socket) (start-qemu 4096 '() :serial-port port)
        (unwind-protect (setq claimed (and free (- free (host-memory-mib))))
          (when socket (funcall (sock "SOCKET-CLOSE") socket))
          (stop-qemu process))
        (is (eq (null port) (null socket)))
        ;; other guests of a parallel run come and go meanwhile, so check the amount only when alone
        (format t "~&; guest of 4096 MiB claimed ~D MiB~%" claimed)
        (when (and claimed (zerop djos-kernel::*qemu-port-offset*))
          (is (> claimed 3500) "only ~D MiB claimed" claimed))))))

(defparameter *corpora*
  '("core" "library" "eval" "clos" "types" "files" "pprint" "combination" "environment" "conformance"
    "forms" "objects" "floats" "symbols" "clos2" "mop" "iteration" "tail-calls" "tail-calls-dispatch"
    "specials" "inlining" "lifting" "open-coded" "declared-floats" "unboxed-floats"
    "malformed" "declarations" "code-shapes" "extents" "versions")
  "File stems in clc-tests/ in evaluation order.  CHECK-CORPORA runs them in one boot and
one shared host package, so definitions must be compatible across files.")

(defun check-corpora (names &key (timeout 900))
  "Runs the forms of the corpora NAMES in one boot, in order, and checks every form against the host;
a difference names its corpus.  (The host evaluates them in one package too: no two corpora may
define a name differently.)"
  (let* ((sources (mapcar (lambda (name) (cons name (read-test-forms name))) names))
         (forms (apply #'append (mapcar #'cdr sources)))
         (corpus (make-hash-table :test #'eq)))
    (dolist (source sources) (dolist (f (cdr source)) (setf (gethash f corpus) (car source))))
    (multiple-value-bind (diffs output) (compare-on-target forms :timeout timeout)
      (is (search "DJOS: compiled code returned" output) "the run did not finish:~%~A"
          (text-tail output 2000))
      (dolist (d diffs)
        (let ((*package* (find-package "DJOS-CL-USER")))
          (fail "~A: ~S~%  host:   ~A~%  target: ~A" (gethash (first d) corpus) (first d) (second d) (third d))))
      (dolist (source sources)
        (pass "~A: ~D forms" (car source) (length (cdr source)))))))

(defun check-test-file (name &key (timeout 120))
  "Runs clc-tests/NAME.lisp on the target (allowing it TIMEOUT seconds) and checks every form against
the host."
  (check-corpora (list name) :timeout timeout))

(test corpora
  "Every corpus in clc-tests/ (*CORPORA*), in one boot: each form's printed values are SBCL's.
CHECK-TEST-FILE runs one corpus alone."
  (check-corpora *corpora*))

(defun text-tail (text &optional (length 3000))
  "The last LENGTH characters of TEXT, for the report of a failed check."
  (subseq text (max 0 (- (length text) length))))

(defun text-from (text mark)
  "TEXT from the first MARK on, or its TEXT-TAIL if it has none."
  (let ((start (search mark text)))
    (if start (subseq text start) (text-tail text))))

(defun has (output &rest strings)
  "Check that OUTPUT contains each of STRINGS, in any order."
  (dolist (string strings)
    (is (search string output) "missing ~S in:~%~A" string (text-tail output 5000))))

(defun lacks (output &rest strings)
  "Check that OUTPUT contains none of STRINGS."
  (dolist (string strings)
    (is (not (search string output)) "unexpected ~S in:~%~A" string (text-tail output 5000))))

(defun has-in-order (output &rest strings)
  "Check that OUTPUT contains STRINGS in this order, each after the end of the one before."
  (let ((start 0))
    (dolist (string strings)
      (let ((at (search string output :start2 start)))
        (is (integerp at) "missing ~S in:~%~A" string (subseq output start (min (length output) (+ start 3000))))
        (when at (setq start (+ at (length string))))))))

(defun count-matches (pattern text)
  "How many times PATTERN occurs in TEXT."
  (do ((at (search pattern text) (search pattern text :start2 (1+ at))) (n 0 (1+ n))) ((null at) n)))

(defun output-number (label output)
  "The integer after LABEL and a space in OUTPUT, or NIL."
  (let ((p (search (concatenate 'string label " ") output)))
    (and p (parse-integer output :start (+ p (length label) 1) :junk-allowed t))))

;;; ---- the harness itself, on the host

(in-suite clc)

(test host-stack-after-finished-threads
  "A thread with a large stack can follow finished ones with small stacks, and the other way round."
  (is (equal '(1 2 1 2 1 2)
             (loop repeat 3
                   collect (progn (dotimes (i 2) (sb-thread:join-thread (sb-thread:make-thread (constantly 0))))
                                  (sb-thread:join-thread (sb-thread:make-thread (constantly 1))))
                   collect (call-with-host-stack (constantly 2))))))

(test every-test-has-a-suite
  "Every test of this package is in a suite RUN-TESTS.LISP knows.  A file without an IN-SUITE puts its tests in none,
or in the suite some file loaded before it named, and they never run where they should: 43 did not."
  (let ((known '()))
    (dolist (suite '(clc clc-qemu clc-selfhost clc-windows clc-smoke))
      (maphash (lambda (name test) (declare (ignore test)) (push name known))
               (fiveam::%tests (fiveam::tests (fiveam:get-test suite)))))
    (let ((stray (remove-if (lambda (name)
                              (or (not (eq (symbol-package name) (find-package "DJOS-CLC-TEST"))) (member name known)
                                  (typep (fiveam:get-test name) 'fiveam::test-suite)))
                            (fiveam:test-names))))
      (is (null stray) "In no suite: ~{~A~^ ~}" stray))))

(test guest-start-lock
  "CALL-WITH-GUEST-START-LOCK lets one thread in at a time, returns values and is released by an exit."
  (let ((inside 0) (most 0) (entered 0))
    (flet ((enter ()
             (call-with-guest-start-lock (lambda ()
                                           (setq most (max most (incf inside)))
                                           (sleep 0.02)
                                           (decf inside)
                                           (incf entered)))))
      #+win32 (mapc #'sb-thread:join-thread
                    (mapcar (lambda (k) (sb-thread:make-thread #'enter :name (format nil "guest ~D" k))) '(1 2 3 4 5 6)))
      #+win32 (is (equal '(1 6) (list most entered)))
      (is (equal '(1 2) (multiple-value-list (call-with-guest-start-lock (lambda () (values 1 2))))))
      (is (eq :out (block nil (call-with-guest-start-lock (lambda () (return :out))))))
      ;; still free for another thread
      (is (eql 7 (sb-thread:join-thread (sb-thread:make-thread (lambda () (call-with-guest-start-lock (lambda () 7))))))))))

(test guests-wait-for-host-memory
  "WAIT-FOR-HOST-MEMORY waits while other guests hold the memory, and not when waiting cannot help."
  (let ((*host-memory-reserve-mib* 1000) (free '(100 2999 3000 9000)) (checks 0))
    (flet ((wait (memory limit)
             (setq checks 0)
             (let ((*standard-output* (make-broadcast-stream)))
               (wait-for-host-memory memory :interval 0 :attempts 4
                                            :available (lambda () (incf checks) (values (nth (1- checks) free) limit))))))
      (is-true (wait 2000 10000))
      (is (= 3 checks) "starts at the first check with the guest's memory and the reserve free")
      (is-true (wait 50 10000))
      (is (= 1 checks) "a small guest leaves its own size, not the reserve")
      (is-false (wait 9500 20000) "gives up after ATTEMPTS checks")
      (is (= 4 checks))
      (is-false (wait 9500 10000) "a host too small for the guest")
      (is (= 1 checks))
      (is-true (wait-for-host-memory 2000 :available (lambda () nil)) "a host that cannot tell"))))
