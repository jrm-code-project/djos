;;; -*- mode: lisp; -*-
;;; CLC tests.  CLC-QEMU compiles the runtime and a list of test forms into one unit, boots it in
;;; QEMU and compares what the target prints for each form (PRIN1 of the list of its values) with
;;; what the host prints for the same form.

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

(defparameter *separate-runtime-files* '("win32-console" "win32-crt" "win32-threads" "win32-exceptions" "win32-sockets" "win32-async"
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

(defconstant +test-memory-mib+ 768
  "Guest RAM for ordinary runtime boots, including the contiguous Lisp arena above 256 MiB.")

(defconstant +test-dma-pool-bytes+ (* 48 1024 1024)
  "The DMA pool of ordinary runtime boots: the warm modules' code (2 MiB pages from its top, D108) and the drivers'
buffers.  32 MiB stopped leaving room for an LFS boot's AHCI ports once D167's modules took another code page.")

(defun boot-split (unit-forms &key extra-files (timeout 120) (expect "DJOS: compiled code returned")
                                   (memory +test-memory-mib+) (dma-pool-bytes +test-dma-pool-bytes+) (unit-name "TEST")
                                   qemu-arguments poll)
  "Boots the split runtime: the genesis unit in the kernel, an initrd holding the warm modules
(/boot/NAME.fasl, in load order), EXTRA-FILES (a list of (name . contents)) and last, when
UNIT-FORMS is not empty, the unit of UNIT-FORMS (/boot/zz-UNIT-NAME.fasl).  QEMU-ARGUMENTS are added
to QEMU's command line; POLL, a function, is called a few times a second while the guest runs.
Returns the serial output."
  (multiple-value-bind (genesis modules) (split-runtime)
    (let* ((unit (and unit-forms
                      ;; the forms run after the runtime, as in the single unit: their macros are dumped
                      (djos-clc::unit-object-bytes (cons '(djos-system::compile-mode :normal :dump-macros t) unit-forms)
                                                   :name unit-name)))
           (initrd (initrd-bytes
                    (append (mapcar (lambda (module)
                                      (destructuring-bind (name . bytes) module
                                        (cons (format nil "/boot/~A.fasl" name) (fasl-bundle (list bytes)))))
                                    modules)
                            extra-files
                            (and unit (list (cons (format nil "/boot/zz-~(~A~).fasl" unit-name) (fasl-bundle (list unit)))))))))
      (boot-bundle (member-frame genesis 0) :timeout timeout :expect expect :initrd initrd
                   :memory memory :dma-pool-bytes dma-pool-bytes :qemu-arguments qemu-arguments
                   :poll poll))))

(defun file-octets (pathname)
  "The contents of the file PATHNAME, an octet vector."
  (with-open-file (in pathname :element-type '(unsigned-byte 8))
    (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b)))

(defun member-frame (bytes index)
  "BYTES preceded by its 16-byte bundle frame (FASL.md 11): \"LFB1\", length, index, CRC-32."
  (flet ((u32 (value)
           "Encode the low 32 bits of VALUE as a list of four little-endian frame bytes."
           (mapcar (lambda (shift) (ldb (byte 8 shift) value)) '(0 8 16 24))))
    (concatenate '(vector (unsigned-byte 8))
                 (map 'vector #'char-code "LFB1")
                 (u32 (length bytes)) (u32 index) (u32 (djos-disk-image::crc32 bytes))
                 bytes)))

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
(defvar *boot-count* 0
  "Per-process sequence number appended to timestamps to distinguish serial logs of rapid boots.")
(defvar *boot-serial* nil "The serial output file of the boot BOOT-BUNDLE is running, for POLL functions.")

(defun read-file-string (pathname)
  "Read PATHNAME as UTF-8, returning an empty string before QEMU creates the serial log.
Replace invalid or incomplete sequences with question marks so polling can race with writes."
  ;; the console writes UTF-8; a sequence cut off by a read while QEMU writes becomes #\?
  (with-open-file (stream pathname :if-does-not-exist nil :external-format '(:utf-8 :replacement #\?))
    (if stream
        (let ((s (make-string (file-length stream))))
          (subseq s 0 (read-sequence s stream)))
        "")))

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
  (let ((socket (make-instance (find-symbol "INET-SOCKET" "SB-BSD-SOCKETS") :type :stream :protocol :tcp)))
    (dotimes (attempt 80 (error "No connection to the guest's serial port ~D" port))
      (unless (sb-ext:process-alive-p process) (return nil))
      (handler-case
          (progn (funcall (find-symbol "SOCKET-CONNECT" "SB-BSD-SOCKETS") socket #(127 0 0 1) port)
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
                   (list* "-machine" machine "-m" (princ-to-string memory) "-display" "none" "-no-reboot" "-nic" "none"
                          "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" *firmware*)
                          (append (and serial-port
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
  "Start a headless guest of MEMORY MiB on MACHINE with the firmware, no default NIC, ARGUMENTS and the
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
              (when socket (ignore-errors (funcall (find-symbol "SOCKET-CLOSE" "SB-BSD-SOCKETS") socket)))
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
      (with-open-file (out warm :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (write-sequence initrd out)))
    (djos-kernel::build-kernel! (merge-pathnames "BOOTX64.EFI" boot) :bundle bundle
                                :warm (and initrd :esp) :dma-pool-bytes dma-pool-bytes)
    (let ((process (start-qemu memory
                               (list* "-drive" (format nil "file=fat:rw:~A,format=raw" (namestring (merge-pathnames "esp/" root)))
                                      "-serial" (format nil "file:~A" (namestring serial))
                                      qemu-arguments))))
      (unwind-protect
           (dotimes (poll-count (* 20 timeout))
             (when (let ((s (read-file-string serial)))
                     ;; the kernel's fatal messages end the run at once
                     (or (search expect s)
                         (and (or (search "DJOS: panic" s) (search "DJOS: PANIC" s)
                                  (search "arena exhausted" s) (search "Unhandled " s) (search "halted" s)
                                  (search "DJOS: stack overflow" s)
                                  (search "CLC error" s) (search "CLC: " s))
                              ;; the rest of the message may not be written yet
                              (progn (sleep 1) t))))
               (return))
             (unless (sb-ext:process-alive-p process) (setq code (sb-ext:process-exit-code process)) (return))
             (when poll (funcall poll))
             (sleep 0.05))
        (stop-qemu process))
      (values (read-file-string serial) code))))

(defun defining-form? (form)
  "Forms reported by name, kept at toplevel so their compile-time effects happen."
  (and (consp form)
       (member (car form) '(defun defvar defparameter defconstant defmacro defstruct defclass defgeneric
                            defmethod deftype define-condition defsetf define-symbol-macro define-modify-macro
                            define-setf-expander define-compiler-macro define-method-combination defpackage))))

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
        (boot-bundle (member-frame (djos-clc::unit-object-bytes (append (runtime-forms) forms) :name "RT" :runtime t) 0)
                     :timeout timeout))))

(defparameter *host-stack-bytes* (* 1024 1024 1024)
  "Control stack of the thread that evaluates corpus forms on the host.  SBCL does not make every call
DJOS makes a tail call (a primary method after :BEFORE methods, D46), so a loop a million calls deep
needs more than SBCL's default 2 MiB.")

(defun call-with-host-stack (thunk)
  "THUNK's value, computed in a thread whose control stack is *HOST-STACK-BYTES*."
  (let ((size (sb-alien:extern-alien "thread_control_stack_size" sb-alien:unsigned))
        (result nil))
    (setf (sb-alien:extern-alien "thread_control_stack_size" sb-alien:unsigned) *host-stack-bytes*)
    (unwind-protect
         (sb-thread:join-thread (sb-thread:make-thread (lambda () (setf result (funcall thunk)))
                                                       :name "corpus host evaluation"))
      (setf (sb-alien:extern-alien "thread_control_stack_size" sb-alien:unsigned) size))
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

(defun check-test-file (name &key (timeout 120))
  "Runs clc-tests/NAME.lisp on the target (allowing it TIMEOUT seconds) and checks every form against
the host."
  (let ((forms (read-test-forms name)))
    (multiple-value-bind (diffs output) (compare-on-target forms :timeout timeout)
      (is (search "DJOS: compiled code returned" output) "~A: the run did not finish:~%~A" name
          (subseq output (max 0 (- (length output) 2000))))
      (dolist (d diffs)
        (let ((*package* (find-package "DJOS-CL-USER")))
          (fail "~A: ~S~%  host:   ~A~%  target: ~A" name (first d) (second d) (third d))))
      (pass "~A: ~D forms" name (length forms)))))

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
          (when socket (funcall (find-symbol "SOCKET-CLOSE" "SB-BSD-SOCKETS") socket))
          (stop-qemu process))
        (is (eq (null port) (null socket)))
        ;; other guests of a parallel run come and go meanwhile, so check the amount only when alone
        (format t "~&; guest of 4096 MiB claimed ~D MiB~%" claimed)
        (when (and claimed (zerop djos-kernel::*qemu-port-offset*))
          (is (> claimed 3500) "only ~D MiB claimed" claimed))))))

(defparameter *corpora*
  '("core" "library" "eval" "clos" "types" "files" "pprint" "combination" "environment" "conformance"
    "forms" "objects" "floats" "symbols" "clos2" "mop" "iteration" "tail-calls" "tail-calls-dispatch"
    "specials" "inlining" "lifting" "open-coded" "declared-floats" "unboxed-floats")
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
          (subseq output (max 0 (- (length output) 2000))))
      (dolist (d diffs)
        (let ((*package* (find-package "DJOS-CL-USER")))
          (fail "~A: ~S~%  host:   ~A~%  target: ~A" (gethash (first d) corpus) (first d) (second d) (third d))))
      (dolist (source sources)
        (pass "~A: ~D forms" (car source) (length (cdr source)))))))

(test corpora
  "Every corpus in clc-tests/ (*CORPORA*), in one boot: each form's printed values are SBCL's.
CHECK-TEST-FILE runs one corpus alone."
  (check-corpora *corpora*))

;;; ---- interrupts (M5): the local APIC timer

(defun output-number (label output)
  "The integer after LABEL and a space in OUTPUT, or NIL."
  (let ((p (search (concatenate 'string label " ") output)))
    (and p (parse-integer output :start (+ p (length label) 1) :junk-allowed t))))

(test timer-interrupts
  "The kernel runs Lisp with the local APIC timer interrupting 1000 times a second: half a second of
SLEEP (timed by the TSC, calibrated by the kernel) takes at most about 500 ticks.  Under TCG QEMU
drops periodic ticks the slow guest has not taken yet (about a third of them), so ticks measure
scheduling slices, never time."
  (let* ((output (boot-split '((in-package "DJOS-CL-USER")
                               (let ((ticks (djos-system::timer-ticks)) (real (get-internal-real-time)))
                                 (sleep 1/2)
                                 (format t "~&TICKS ~D~%REAL ~D~%SOURCE ~D~%"
                                         (- (djos-system::timer-ticks) ticks) (- (get-internal-real-time) real)
                                         (djos-system::interrupt-field 64))))))
         (ticks (output-number "TICKS" output))
         (real (output-number "REAL" output)))
    (is (search "DJOS: interrupts on, 1000 Hz local APIC timer" output) "no timer:~%~A" output)
    (is (and ticks (<= 150 ticks 650)) "~A ticks in half a second:~%~A" ticks output)
    (is (and real (<= 500 real 520)) "SLEEP 1/2 took ~A ms" real)
    (is (member (output-number "SOURCE" output) '(1 2)) "the timer was not calibrated:~%~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test named-advice
  "Exercise runtime-dispatched calls from compiled and interpreted code, including
definition changes, independent tracing, generic dispatch and concurrent publication."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *events* nil)
             (defun observed (&optional (x 0))
               (push x *events*)
               (case x (:escape (throw 'escape :escaped)) (:none (values)) (:nil nil)
                     (otherwise (values x (1+ x)))))
             (defvar *saved-observed* #'observed)
             (defun observe-call (x) (observed x))
             (djos-system::add-advice 'observed :entry 'a (lambda (args) (push (list :a args) *events*)))
             (djos-system::add-advice 'observed :entry 'b (lambda (args) (declare (ignore args)) (push :b *events*)))
             (djos-system::add-advice 'observed :exit 'a (lambda (args results) (push (list :x args results) *events*)))
             (djos-system::add-advice 'observed :exit 'b (lambda (a r) (declare (ignore a r)) (push :y *events*)))
             (djos-system::add-advice 'observed :around 'inner
                                      (lambda (next args) (declare (ignore args)) (push :inner *events*) (funcall next)))
             (djos-system::add-advice 'observed :around 'outer
                                      (lambda (next args)
                                        (push :outer *events*)
                                        (if (eq (car args) :skip) (values 7 8)
                                            (progn (funcall next nil) (funcall next args)))))
             (format t "~&ORDER ~S~%"
                     (and (equal (multiple-value-list (observe-call 5)) '(5 6))
                          (equal (reverse *events*)
                                 '(:outer :inner (:a nil) :b 0 :y (:x nil (0 1))
                                   :inner (:a (5)) :b 5 :y (:x (5) (5 6))))))
             (setq *events* nil)
             (format t "~&SKIP ~S~%" (list (multiple-value-list (observed :skip)) *events*))
             (djos-system::remove-advice 'observed :around 'outer)
             (djos-system::remove-advice 'observed :around 'inner)
             (setq *events* nil)
             (format t "~&ESCAPE ~S~%" (list (catch 'escape (observed :escape)) (reverse *events*)))
             (format t "~&RESULTS ~S~%" (list (multiple-value-list (observed :none))
                                               (multiple-value-list (observed :nil))))
             (djos-system::add-advice 'observed :entry 'a (lambda (args) (declare (ignore args)) (push :new *events*)))
             (setf (caar (djos-system::list-advice 'observed)) :changed)
             (setq *events* nil)
             (funcall *saved-observed* 1)
             (eval '(observed 2))
             (format t "~&REPLACE ~S~%" (list (mapcar #'first (djos-system::list-advice 'observed))
                                               (reverse *events*)))
             (defun (setf advice-place) (value x) (+ value x))
             (djos-system::add-advice '(setf advice-place) :around 'replace
                                      (lambda (next args) (funcall next (cons 10 (cdr args)))))
             (format t "~&SETTER ~S~%" (list (funcall #'(setf advice-place) 1 2)
                                              (djos-system::remove-advice '(setf advice-place) :around 'replace)
                                              (funcall #'(setf advice-place) 1 2)))
             (defun changing () 1)
             (djos-system::add-advice 'changing :around 'increment
                                      (lambda (next args) (declare (ignore args)) (1+ (funcall next))))
             (defun changing () 2)
             (format t "~&REDEFINE ~S~%"
                     (list (changing) (progn (eval '(defun changing () 3)) (changing))
                           (progn (compile 'changing '(lambda () 4)) (changing))
                           (progn (setf (symbol-function 'changing) (lambda () 5)) (changing))
                           (progn (setf (fdefinition 'changing) (lambda () 6)) (changing))
                           (djos-system::remove-advice 'changing :around 'increment) (changing)))
             (djos-system::add-advice 'changing :entry 'fail (lambda (args) (error "hook ~S" args)))
             (format t "~&ERRORS ~S~%"
                     (list (handler-case (changing) (error () :caught))
                           (progn (fmakunbound 'changing) (djos-system::list-advice 'changing))
                           (every (lambda (name)
                                    (handler-case (progn (djos-system::add-advice name :entry 'bad #'identity) nil)
                                      (error () t))) '(changing if when (not setf)))))
             (defclass watched-gf (standard-generic-function) () (:metaclass sb-mop:funcallable-standard-class))
             (defmethod sb-mop:compute-discriminating-function ((gf watched-gf))
               (let ((base (call-next-method)))
                 (lambda (&rest args) (push :dispatch *events*) (apply base args))))
             (defgeneric watched (x) (:generic-function-class watched-gf))
             (defmethod watched (x) :default)
             (defvar *saved-gf* #'watched)
             (setf (fdefinition 'watched-alias) *saved-gf*)
             (djos-system::add-advice 'watched :entry 'log (lambda (args) (push (car args) *events*)))
             (defmethod watched ((x integer)) :integer)
             (defmethod watched :around ((x integer)) (list :method (call-next-method)))
             (setq *events* nil)
             (let ((*trace-output* (make-string-output-stream)))
               (trace watched)
               (trace watched)
               (format t "~&GENERIC ~S~%"
                       (list (eq *saved-gf* (fdefinition 'watched)) (funcall *saved-gf* 1)
                             (apply #'watched-alias '(2)) (length (djos-system::list-advice 'watched))
                             (handler-case (djos-system::add-advice 'watched-alias :entry 'x #'identity)
                               (error () :conflict))))
               (untrace watched)
               (remove-method *saved-gf* (find-method *saved-gf* nil (list (find-class 'integer))))
               (format t "~&REFRESH ~S~%" (list (watched 3) (reverse *events*)
                                                 (not (null (search "returned" (get-output-stream-string *trace-output*)))))))
             (djos-system::remove-advice 'watched :entry 'log)
             (defun switch-target (x) x)
             (let ((*trace-output* (make-string-output-stream)))
               (trace switch-target)
               (djos-system::add-advice 'switch-target :around :user
                                        (lambda (next args) (declare (ignore args)) (list :user (funcall next))))
               (setf (fdefinition 'switch-target) *saved-gf*)
               (let ((gf-result (switch-target :first)))
                 (setf (fdefinition 'switch-target) #'identity)
                 (djos-system::remove-advice 'switch-target :around :user)
                 (format t "~&SWITCH ~S~%" (list gf-result (watched :second) (switch-target :third)
                                                 (not (null (member 'switch-target (trace)))))))
               (untrace))
             (djos-system::add-advice 'switch-target :entry :user #'identity)
             (setf (macro-function 'switch-target) (lambda (form env) (declare (ignore form env)) 1))
             (format t "~&MACRO ~S~%" (djos-system::list-advice 'switch-target))
             (defun observe-keys (x &rest args &key y) (values x y args))
             (djos-system::add-advice 'observe-keys :around :change
                                      (lambda (next args) (funcall next (list (car args) :y 9))))
             (format t "~&KEYS ~S~%" (multiple-value-list (observe-keys 4 :y 3)))
             (djos-system::add-advice 'observe-keys :around :bad
                                      (lambda (next args) (declare (ignore args)) (funcall next '(1 . 2))))
             (format t "~&INVALID ~S~%" (handler-case (observe-keys 4) (type-error () :rejected)))
             (defvar *list-visits* 0)
             (djos-system::add-advice 'list :exit 'count
                                      (lambda (a r) (declare (ignore a r)) (incf *list-visits*)))
             (let ((before *list-visits*))
               (funcall (symbol-function 'list) 42)
               (let ((after *list-visits*))
                 (djos-system::remove-advice 'list :exit 'count)
                 (format t "~&HELPER ~S~%" (> after before))))
             (defun snapshot () :original)
             (djos-system::add-advice 'snapshot :entry 'once
                                      (lambda (a) (declare (ignore a))
                                        (djos-system::remove-advice 'snapshot :exit 'finish)))
             (djos-system::add-advice 'snapshot :exit 'finish
                                      (lambda (a r) (declare (ignore a r)) (push :done *events*)))
             (setq *events* nil)
             (snapshot) (snapshot)
             (format t "~&SNAPSHOT ~S~%" *events*)
             (defun concurrent-target (x) x)
             (let ((reader (djos-system::make-thread
                            (lambda () (dotimes (i 10000 :ok) (assert (= i (concurrent-target i))))))))
               (dotimes (i 100)
                 (djos-system::add-advice 'concurrent-target :entry :watch #'identity)
                 (djos-system::remove-advice 'concurrent-target :entry :watch))
               (format t "~&CONCURRENT ~S~%" (djos-system::join-thread reader))))
           :qemu-arguments '("-smp" "2"))))
    (dolist (expected '("ORDER T" "SKIP ((7 8) (:OUTER))" "ESCAPE (:ESCAPED ((:A (:ESCAPE)) :B :ESCAPE))"
                        "RESULTS (NIL (NIL))" "REPLACE ((:ENTRY :ENTRY :EXIT :EXIT) (1 :NEW :B 2 :Y (:X (2) (2 3))))"
                        "SETTER (12 T 3)" "REDEFINE (3 4 5 6 7 T 6)" "ERRORS (:CAUGHT NIL T)"
                        "GENERIC (T (:METHOD :INTEGER) (:METHOD :INTEGER) 1 :CONFLICT)"
                        "REFRESH ((:METHOD :DEFAULT) (1 :DISPATCH 2 :DISPATCH 3 :DISPATCH) T)"
                        "SWITCH ((:USER :DEFAULT) :DEFAULT :THIRD T)" "MACRO NIL"
                        "KEYS (4 9 (:Y 9))" "INVALID :REJECTED" "HELPER T"
                        "SNAPSHOT (:DONE)" "CONCURRENT :OK"))
      (is (search expected output) "Missing ~A in ~A" expected output))))

(test advice-tail-calls
  "D46: compare RBP within the same hook, not just the final answer. Around advice
must tail-forward through both NEXT forms and the refreshed GF discriminator."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *visits* 0)
             (defvar *anchor* nil)
             (defun sample-depth (args)
               (incf *visits*)
               (when (evenp (car args))
                 (let ((p (djos-system::%frame-pointer)))
                   (if *anchor* (assert (= p *anchor*)) (setq *anchor* p)))))
             (defun alternate-a (n) (if (zerop n) (values :done nil) (alternate-b (1- n) t)))
             (defun alternate-b (n flag) (declare (ignore flag)) (apply #'alternate-a (list (1- n))))
             (defgeneric advised-gf (n))
             (defmethod advised-gf (n) (if (zerop n) (values :done nil) (advised-gf (1- n))))
             (eval '(defun interpreted-loop (n) (if (zerop n) (values :done nil) (interpreted-loop (1- n)))))
             (defun measure-advice (name depth)
               (setq *anchor* nil *visits* 0)
               (let ((result (multiple-value-list (funcall name depth))))
                 (format t "~&DEPTH ~S ~D~%" result *visits*)))
             (dolist (name '(alternate-a alternate-b advised-gf interpreted-loop))
               (djos-system::add-advice name :entry :count #'sample-depth))
             (measure-advice 'alternate-a 1000000)
             (dolist (name '(advised-gf interpreted-loop))
               (djos-system::add-advice name :around :inner (lambda (next args) (funcall next args)))
               (djos-system::add-advice name :around :outer
                                        (lambda (next args) (declare (ignore args)) (funcall next)))
               (djos-system::add-advice name :exit :temporary (lambda (a r) (declare (ignore a r)) nil))
               (djos-system::remove-advice name :exit :temporary))
             (defmethod advised-gf ((n integer)) (call-next-method))
             (measure-advice 'advised-gf 300000)
             (measure-advice 'interpreted-loop 300002))
           :timeout 600)))
    (dolist (count '(1000001 300001 300003))
      (is (search (format nil "DEPTH (:DONE NIL) ~D" count) output) "~A" output))))

(test inline-declarations
  "Calls compiled INLINE retain the original body; NOTINLINE observes the replacement."
  (let* ((djos-clc::*verify-ir* t)
         (output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (declaim (inline inline-probe))
             (defun below-zero (x) (minusp x))
             (defun inline-probe (x &optional (y 1))
               (when (below-zero x) (return-from inline-probe (values 0 y)))
               (values (+ x y) x))
             (defun early-probe (x) (inline-probe x))
             (eval-when (:compile-toplevel) (proclaim '(notinline inline-probe)))
             (defun proclaimed-probe (x) (inline-probe x))
             (eval-when (:compile-toplevel) (proclaim '(inline inline-probe)))
             (defun restored-probe (x) (inline-probe x))
             (declaim (notinline inline-probe))
             (defun late-probe (x) (inline-probe x))
             (defun mixed-probe ()
               (declare (inline inline-probe))
               (let ((n 0))
                 (flet ((below-zero (x) (declare (ignore x)) t))
                   (list (multiple-value-list (inline-probe (incf n) (incf n)))
                         (multiple-value-list (funcall #'inline-probe -1 7))
                         (locally (declare (notinline inline-probe)) (inline-probe n))
                         n))))
             (defun inline-probe (x &optional y) (declare (ignore y)) (+ 100 x))
             (format t "~&PROCLAIM ~D ~D~%" (proclaimed-probe 1) (restored-probe 1))
             (declaim (inline countdown))
             (defun countdown (n) (if (zerop n) :done (countdown (1- n))))
             (format t "~&RECURSIVE ~S ~S~%" (countdown 10000)
                     (labels ((down (n) (if (zerop n) :done (down (1- n)))))
                       (declare (inline down))
                       (down 10000)))
             (declaim (inline (setf inline-cell)))
             (defun (setf inline-cell) (value cell) (setf (car cell) value))
             (defun early-store (x) (funcall #'(setf inline-cell) 42 x))
             (defun (setf inline-cell) (value cell) (declare (ignore value cell)) :changed)
             (format t "~&SETTER ~S~%" (early-store (list nil)))
             (format t "~&INLINE ~S ~S ~S~%" (multiple-value-list (early-probe 4))
                     (late-probe 4) (mixed-probe))
             (format t "~&LOCAL ~S~%"
                     (let ((n 3))
                       (flet ((bump (x) (incf n x)))
                         (declare (inline bump))
                         (list (bump 2) (bump 4) (locally (declare (notinline bump)) (bump 1)) n))))))))
    (is (search "INLINE (5 4) 104 ((3 1) (0 7) 102 2)" output) "~A" output)
    (is (search "SETTER 42" output))
    (is (search "PROCLAIM 101 2" output))
    (is (search "RECURSIVE :DONE :DONE" output))
    (is (search "LOCAL (5 9 10 10)" output))))

(defparameter *inline-evaluation-cases*
  '((order (defun f1 (a b c) (list c b a a)) (f1 (tr 1) (tr 2) (tr 3)))
    (unused (defun f1 (a b) (declare (ignore a)) b) (f1 (tr 1) (tr 2)))
    (optional (defun f1 (a &optional (b (tr (+ a 1)) b?) (c (tr (+ b 1)))) (list a b b? c))
     (list (f1 (tr 1)) (f1 (tr 1) (tr 9)) (f1 (tr 1) (tr nil) (tr 3))))
    (key (defun f1 (a &key (b (tr 5)) (c (tr b) c?)) (list a b c c?)) (list (f1 (tr 1) :c (tr 2) :b (tr 3)) (f1 0 :b (tr 1) :b (tr 2))))
    (rest (defun f1 (a &rest r) (setf (car r) :x) (list a r r)) (f1 (tr 1) (tr 2) (tr 3)))
    (assigned (defun f1 (a) (setq a (+ a 1)) (incf a) a) (cl:let ((x 5)) (list (f1 x) x (f1 (tr x)) x)))
    (arguments (defun f1 (a b) (list a b)) (cl:let ((x 1)) (list (f1 x (setq x 2)) (f1 (incf x) (incf x)) x)))
    (caller-assigns (defun f1 (a g) (funcall g) a) (cl:let ((x 1)) (list (f1 x (lambda () (setq x 2))) x)))
    (special-argument (defvar *inlined* 1) (defun f1 (a) (cl:let ((*inlined* 2)) (list a *inlined*)))
     (list (f1 *inlined*) (cl:let ((*inlined* 5)) (f1 *inlined*))))
    (nested (defun f1 (a b) (- a b)) (f1 (f1 (tr 10) (tr 3)) (f1 (tr 5) (tr 1))))
    (exits (defun f1 (a b) (when (= a 1) (return-from f1 (tr :early))) (list a b))
     (list (f1 (tr 1) (tr 2)) (block nil (f1 (tr 3) (return (tr 4))))))
    (values (defun f1 (a) (values a (+ a 1))) (multiple-value-call #'list (f1 (tr 1)) (values (f1 2))))
    (captures (defun g1 (x) (list :global x)) (defun f1 (x) (cl:let ((y (* x 10))) (g1 (+ x y))))
     (cl:let ((y 3)) (flet ((g1 (x) (list :local x))) (list (f1 y) (g1 y)))))
    (setter (defun f1 (x) (car x)) (defun (setf f1) (v x) (setf (car x) v))
     (cl:let ((c (list 1 2))) (list (incf (f1 (progn (tr :c) c))) c)))
    (cleanup (defun f1 (a) (unwind-protect (tr a) (tr :cleanup))) (list (f1 (tr 1)) (block nil (f1 (return (tr 2))))))
    ;; loops and closures
    (loop (defun f1 (n g) (cl:let ((s '())) (dotimes (i n (nreverse s)) (push (funcall g i) s))))
     (cl:let ((k 10)) (list (f1 (tr 3) (lambda (i) (tr (* i (incf k))))) (f1 2 #'list) k)))
    (loop-closures (defun f1 (n) (cl:let ((fs '())) (dotimes (i n fs) (cl:let ((j i)) (push (lambda () (incf j)) fs)))))
     (mapcar (lambda (f) (list (funcall f) (funcall f))) (append (f1 3) (f1 2))))
    (jump-from-closure (defun f1 (n) (cl:let ((k 0)) (tagbody again (mapc (lambda (x) (when (and (= x 2) (< (incf k) n)) (go again))) (list 1 2 3))) (tr k)))
     (list (f1 3) (f1 5)))
    (local-recursion (defun f1 (n g) (labels ((down (k acc) (if (= k 0) acc (down (- k 1) (cons (funcall g k) acc))))) (down n '())))
     (list (f1 3 #'tr) (f1 2 (lambda (x) (f1 x #'-)))))
    (local-notinline (defun f1 (x) (flet ((h (y) (tr y))) (declare (notinline h)) (h (+ x 1)))) (list (f1 1) (f1 2)))
    (thunk (defun f1 (thunk) (unwind-protect (funcall thunk) (tr :out)))
     (list (block b (f1 (lambda () (return-from b (tr 1))))) (f1 (lambda () (f1 (lambda () (tr 2)))))))
    (handler (defun f1 (thunk) (handler-case (funcall thunk) (error () (tr :caught))))
     (list (f1 (lambda () (error 'type-error :datum 1 :expected-type 'cons))) (f1 (lambda () (tr 5)))))
    ;; a DEFUN that is not at toplevel replaces the body too
    (redefined (defun f1 (x) (list :old x)) (cl:let ((n 0)) (defun f1 (x) (list :new x (incf n)))) (list (f1 (tr 1)) (f1 (tr 2)))))
  "(name definition... call): what F1 and G1 are, and a form that calls them; TR notes its argument and returns it.")

(defun inline-evaluation-parts (policies)
  "The cases with the functions declaimed as each of POLICIES says (NIL: not at all): a list of (definitions calls).  The
calls print a line, the value and what TR noted."
  (labels ((renamed (form suffix)
             (cond ((member form '(f1 g1)) (intern (format nil "~A-~A" form suffix) (symbol-package 'f1)))
                   ((consp form) (cons (renamed (car form) suffix) (renamed (cdr form) suffix)))
                   (t form))))
    (mapcan (lambda (entry)
              (destructuring-bind (name . forms) entry
                (mapcar (lambda (policy)
                          (let* ((suffix (format nil "~A-~A" name policy))
                                 (f (renamed 'f1 suffix))
                                 (run (renamed 'g1 (format nil "RUN-~A" suffix))))
                            `((,@(when policy `((declaim (,policy ,f (setf ,f)))))
                               ,@(renamed (butlast forms) suffix))
                              ((defun ,run () ,@(renamed (last forms) suffix))
                               (setq *noted* '())
                               (format t "~&EVALUATED ~A ~S ~S~%" ,suffix (,run) (reverse *noted*))))))
                        policies)))
            *inline-evaluation-cases*)))

(defparameter *inline-evaluation-start* '((defvar *noted* '()) (defun tr (x) (push x *noted*) x))
  "What the cases' calls use.")

(defun evaluated-lines (text)
  "The lines the cases printed in TEXT."
  (remove-if-not (lambda (line) (eql (search "EVALUATED " line) 0)) (text-lines (remove #\Return text))))

(defun host-evaluated-lines (forms)
  "The lines the cases FORMS print on the host."
  (evaluated-lines (with-output-to-string (*standard-output*)
                     (let ((*print-pretty* nil) (*error-output* (make-broadcast-stream)))
                       (handler-bind ((warning #'muffle-warning)) (mapc #'eval forms))))))

(test inline-evaluation
  "A call evaluates its arguments once, in order and in the caller's scope whatever is declared INLINE: the host's results."
  (let* ((forms (append *inline-evaluation-start*
                        (apply #'append (apply #'append (inline-evaluation-parts '(nil inline notinline))))))
         (djos-clc::*verify-ir* t)
         (host (host-evaluated-lines forms))
         (guest (evaluated-lines (boot-split (cons '(in-package "DJOS-CLC-TEST") forms)))))
    (is (= (* 3 (length *inline-evaluation-cases*)) (length host) (length guest)))
    (mapc (lambda (line other) (is (string= line other))) host guest)))

(test inline-across-units
  "The cases of INLINE-EVALUATION with the functions in one unit of a build and the calls in the next: the host's results,
from bodies that were saved and copied (D202)."
  (split-runtime)
  (let* ((djos-clc::*verify-ir* t)
         (parts (inline-evaluation-parts '(inline)))
         (definitions (append *inline-evaluation-start* (mapcan (lambda (part) (copy-list (first part))) parts)))
         (calls (mapcan (lambda (part) (copy-list (second part))) parts))
         (host (host-evaluated-lines (append definitions calls))))
    (flet ((unit (name forms)
             (djos-clc::unit-object-bytes (list* '(djos-system::compile-mode :normal :dump-macros t)
                                                 '(in-package "DJOS-CLC-TEST") forms)
                                          :name name)))
      (let* ((out-of-line (unit "CALLS" calls))
             (djos-clc::*inline-bodies* (make-hash-table :test #'eq))
             (first-unit (unit "DEFINITIONS" definitions))
             (saved (hash-table-count djos-clc::*inline-bodies*))
             (second-unit (unit "CALLS" calls)))
        ;; a function for each case but REDEFINED, whose last DEFUN is not at toplevel, and SETTER's second one
        (is (= (length *inline-evaluation-cases*) saved))
        (is (not (equalp out-of-line second-unit)))
        (let ((guest (evaluated-lines (boot-split '() :extra-files (list (cons "/boot/ya.fasl" (fasl-bundle (list first-unit)))
                                                                          (cons "/boot/yb.fasl" (fasl-bundle (list second-unit))))))))
          (is (= (length *inline-evaluation-cases*) (length host) (length guest)))
          (mapc (lambda (line other) (is (string= line other))) host guest))))))

(test compiler-let
  "Compile under nested, parallel dynamic bindings without emitting them."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defparameter *clt-mode* 99)
             (djos-let:compiler-let ((*clt-mode* 7))
               (defmacro clt-mode () (symbol-value '*clt-mode*))
               (defun clt-probe (x)
                 (list (clt-mode)
                       (djos-let:compiler-let ((*clt-mode* 8)
                                               (old (symbol-value '*clt-mode*)) unset)
                         (macrolet ((previous () (symbol-value 'old))
                                    (missing () (symbol-value 'unset)))
                           (list x (clt-mode) (previous) (missing) *clt-mode*)))
                       (clt-mode))))
             (format t "~&CLT ~S~%" (clt-probe 42))
             (format t "~&CLT-EVAL ~S~%"
                     (list (special-operator-p 'djos-let:compiler-let)
                           (eval '(djos-let:compiler-let ((*clt-mode* 17))
                                    (symbol-value '*clt-mode*)))
                           *clt-mode*))))))
    (is (search "CLT (7 (42 8 7 NIL 99) 7)" output) "~A" output)
    (is (search "CLT-EVAL (T 17 99)" output) "~A" output)))

(test continuations
  "Copy live frames and TLS across collection and repeated invocation, crossing
only distinct dynamic extents. Entry hooks see their own outer bindings."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *saved* nil)
             (defvar *events* nil)
             (defvar *scope* :global)
             (defun note-wind (event) (push (list event *scope*) *events*))
             (defun cc-inner ()
               (let ((*scope* :middle))
                 (djos-system::dynamic-wind
                  (lambda () (note-wind :in))
                  (lambda ()
                    (let ((*scope* (list :local)))
                      (unwind-protect
                           (let ((args (multiple-value-list
                                        (djos-system::call-with-current-continuation
                                         (lambda (k) (setq *saved* k) (values :first nil))))))
                             (format t "~&CC-VALUES ~S ~S~%" args *scope*)
                             (setq *scope* :changed))
                        (note-wind :plain))))
                  (lambda () (note-wind :out)))))
             (defvar *visits* 0)
             (defun cc-outer ()
               (let ((*scope* :outer))
                 (djos-system::dynamic-wind
                  (lambda () (note-wind :open)) #'cc-inner (lambda () (note-wind :close)))))
             (cc-outer)
             (format t "~&CC-WIND ~S~%" (reverse *events*))
             (setq *events* nil)
             (incf *visits*)
             (when (< *visits* 3)
               (djos-system::%gc 3)
               (let ((*scope* :other))
                 (unwind-protect
                      (if (= *visits* 1) (funcall *saved* 17 25) (funcall *saved*))
                   (note-wind :leave))))
             (format t "~&CC-END ~S ~S ~S~%" *scope* (djos-system::%interrupt-mask)
                     (djos-system::gc-verify))
             (setq *events* nil)
             (djos-system::dynamic-wind
              (lambda () (note-wind :enter))
              (lambda ()
                (unwind-protect
                     (format t "~&CC-ESCAPE ~S~%"
                             (+ 1 (djos-system::call/cc (lambda (exit) (funcall exit 41) 0))))
                  (note-wind :unwind)))
              (lambda () (note-wind :exit)))
             (format t "~&CC-COMMON ~S~%" (reverse *events*))
             (format t "~&CC-THREAD ~S~%"
                     (djos-system::join-thread
                      (djos-system::make-thread
                       (lambda () (handler-case (funcall *saved*) (error () :rejected))))))
             (format t "~&CC-EVAL ~S~%"
                     (eval (read-from-string "(call/cc (lambda (escape) (funcall escape :ok) :wrong))")))
             (format t "~&CC-OVERRIDE ~S~%"
                     (catch 'override
                       (unwind-protect (funcall *saved* :wrong) (throw 'override :cleanup))))
             (setq *events* nil *saved* nil)
             (let ((answer
                     (catch 'outside
                       (djos-system::dynamic-wind
                        (lambda () (note-wind :before) (when *saved* (throw 'outside :escaped)))
                        (lambda ()
                          (catch 'outside
                            (djos-system::call/cc (lambda (k) (setq *saved* k) :initial))))
                        (lambda () (note-wind :after))))))
               (when (eq answer :initial) (funcall *saved* :wrong))
               (format t "~&CC-HOOK ~S ~S~%" answer (reverse *events*)))
             (format t "~&CC-KERNEL ~S~%"
                     (handler-case
                         (djos-system::%call-with-kernel-lock
                          (lambda () (djos-system::call/cc (lambda (k) :wrong))))
                       (error () :rejected)))
             (setq *events* nil)
             (defun cc-sibling (name)
               (djos-system::dynamic-wind
                (lambda () (push name *events*))
                (lambda ()
                  (if (eq name :left)
                      (djos-system::call/cc (lambda (k) (setq *saved* k) :first))
                      (funcall *saved* :again)))
                (lambda () (push :out *events*))))
             (djos-system::dynamic-wind
              (lambda () (push :open *events*))
              (lambda ()
                (when (eq (cc-sibling :left) :first) (cc-sibling :right)))
              (lambda () (push :close *events*)))
             (format t "~&CC-SIBLING ~S~%" (reverse *events*))
             (defvar *cc-lock* (djos-system::make-mutex))
             (let ((answer
                     (djos-system::call-with-mutex
                      *cc-lock*
                      (lambda ()
                        (let ((value (djos-system::call/cc (lambda (k) (setq *saved* k) :first))))
                          (list value (djos-system::holding-mutex? *cc-lock*)))))))
               (when (eq (first answer) :first) (funcall *saved* :again))
               (format t "~&CC-LOCK ~S ~S~%" answer (djos-system::holding-mutex? *cc-lock*)))
             (format t "~&CC-MASK ~S ~S~%"
                     (djos-system::without-interrupts
                       (djos-system::call/cc
                        (lambda (k) (djos-system::with-interrupts (funcall k))))
                       (djos-system::%interrupt-mask))
                     (djos-system::%interrupt-mask)))
           :timeout 60)))
    (flet ((has (text)
             (is (search text output) "Missing ~S:~%~A" text (subseq output (max 0 (- (length output) 1500))))))
      (has "CC-VALUES (:FIRST NIL) (:LOCAL)")
      (has "CC-VALUES (17 25) (:LOCAL)")
      (has "CC-VALUES NIL (:LOCAL)")
      (has "CC-WIND ((:LEAVE :OTHER) (:OPEN :OUTER) (:IN :MIDDLE) (:PLAIN :CHANGED) (:OUT :MIDDLE) (:CLOSE :OUTER))")
      (has "CC-END :GLOBAL 0 0")
      (has "CC-ESCAPE 42")
      (has "CC-COMMON ((:ENTER :GLOBAL) (:UNWIND :GLOBAL) (:EXIT :GLOBAL))")
      (has "CC-THREAD :REJECTED")
      (has "CC-EVAL :OK")
      (has "CC-OVERRIDE :CLEANUP")
      (has "CC-HOOK :ESCAPED ((:BEFORE :GLOBAL) (:AFTER :GLOBAL) (:BEFORE :GLOBAL))")
      (has "CC-LOCK (:AGAIN T) NIL")
      (has "CC-KERNEL :REJECTED")
      (has "CC-SIBLING (:OPEN :LEFT :OUT :RIGHT :OUT :LEFT :OUT :CLOSE)")
      (has "CC-MASK 1 0"))))

(test amb
  "Enumerate a search in depth-first order and retry across a GC, dynamic
bindings and a nested search. Workers must not inherit the listener's choices."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *answers* nil)
             (defvar *color* :outside)
             (handler-case
                 (djos-system::with-amb
                   (let* ((*color* (apply #'djos-system::amb '(:red :blue)))
                          (n (djos-system::amb nil 1 2)))
                     (push (list *color* n) *answers*)
                     (setq *color* :changed)
                     (djos-system::amb)))
               (djos-system::amb-exhausted ()
                 (format t "~&AMB-ALL ~S ~S~%" (reverse *answers*) *color*)))
             (let ((x (djos-system::amb 1 2)))
               (when (= x 1)
                 (djos-system::with-amb (djos-system::amb :unused :wrong))
                 (format t "~&AMB-THREAD ~S~%"
                         (djos-system::join-thread
                          (djos-system::make-thread
                           (lambda ()
                             (handler-case (djos-system::amb)
                               (djos-system::amb-exhausted () :empty))))))
                 (djos-system::%gc 3)
                 (djos-system::amb))
               (format t "~&AMB-RETRY ~S~%" x))
             (format t "~&AMB-EVAL ~S~%"
                     (eval (read-from-string
                            "(with-amb (let ((x (amb 1 2 3)) (y (amb 4 5)))
                               (unless (= (+ x y) 8) (amb)) (list x y)))")))
             (format t "~&AMB-END ~S~%"
                     (handler-case (djos-system::amb)
                       (djos-system::amb-exhausted () :empty))))
           :timeout 60)))
    (is (search "AMB-ALL ((:RED NIL) (:RED 1) (:RED 2) (:BLUE NIL) (:BLUE 1) (:BLUE 2)) :OUTSIDE" output))
    (is (search "AMB-THREAD :EMPTY" output))
    (is (search "AMB-RETRY 2" output))
    (is (search "AMB-EVAL (3 5)" output))
    (is (search "AMB-END :EMPTY" output))))

(test integer-specialization
  "Exercise both ends of the target range, guard scope, assignment and mixed numeric dispatch."
  (let ((output
          (boot-split
           '((defun checked-product (x y)
               (declare (type fixnum x y))
               (* x y))
             (defun checked-step (x delta)
               (declare (fixnum x delta))
               (values (+ x delta) (- x delta)))
             (defun blend (x y)
               (declare (type (unsigned-byte 8) x y))
               (let ((difference (- x y)))
                 (list (* difference difference) (+ (* x 3) (* y 5)) (< x y))))
             (defun guarded (x)
               (if (djos-system::fixnum? x) (< x 0) (+ x 1)))
             (defun changed (x y)
               (if (djos-system::fixnum? x) (setq x y))
               (let ((z 1)) (setq z x) (+ z 1)))
             (format t "~&LIMITS ~S~%"
                     (list (checked-product -4611686018427387904 -1)
                           (nth-value 0 (checked-step 4611686018427387903 1))
                           (nth-value 1 (checked-step -4611686018427387904 1))))
             (format t "~&BOUNDS ~S ~S~%" (blend 0 255) (blend 255 0))
             (format t "~&GENERIC ~S~%"
                     (list (guarded -1) (guarded 3) (guarded 1/2) (changed 1 1/2)
                           (let* ((x :old) (x (if (eq x :old) 5 0))) (declare (fixnum x)) (+ x 1))))
             (defun at-index (v i) (declare (fixnum i)) (svref v i))
             (format t "~&INDEX ~S~%"
                     (mapcar (lambda (i) (handler-case (at-index #(7) i) (type-error () :bad)))
                             '(0 -1 1 :not-an-index)))))))
    (is (search "LIMITS (4611686018427387904 4611686018427387904 -4611686018427387905)" output) "~A" output)
    (is (search "BOUNDS (65025 1275 T) (65025 765 NIL)" output))
    (is (search "GENERIC (T NIL 3/2 3/2 6)" output))
    (is (search "INDEX (7 :BAD :BAD :BAD)" output))))

(test checked-integers
  "Check type failures before publication, including boxed stores, and preserve THE's values."
  (let ((output
          (boot-split
           '((defun checked-add (x y)
               (declare (fixnum x) (type (unsigned-byte 8) y))
               (+ x y))
             (defun rejection (thunk)
               (handler-case (funcall thunk)
                 (type-error (c) (list (type-error-datum c) (type-error-expected-type c)))))
             (format t "~&CHECK ~S~%"
                     (list (rejection (lambda () (checked-add :bad 2)))
                           (rejection (lambda () (checked-add 2 -1)))
                           (rejection (lambda () (checked-add 2 256)))
                           (checked-add 3 255)))
             (let ((x 5))
               (declare (type fixnum x))
               (format t "~&STORE ~S ~D~%" (rejection (lambda () (setq x :bad))) x))
             (format t "~&UNUSED ~S ~S~%"
                     (rejection (lambda () (let ((x :bad)) (declare (fixnum x)) :ignored)))
                     (rejection (lambda () (the fixnum :bad) :ignored)))
             (format t "~&MVB ~S~%"
                     (rejection (lambda () (multiple-value-bind (x y) (values 1 :bad)
                                             (declare (fixnum x y)) y))))
             (let ((count 0))
               (format t "~&CHECKED-VALUES ~S ~D~%"
                       (multiple-value-list (the fixnum (values (incf count) :second))) count))))))
    (is (search "CHECK ((:BAD FIXNUM) (-1 (UNSIGNED-BYTE 8)) (256 (UNSIGNED-BYTE 8)) 258)" output) "~A" output)
    (is (search "STORE (:BAD FIXNUM) 5" output))
    (is (search "UNUSED (:BAD FIXNUM) (:BAD FIXNUM)" output))
    (is (search "MVB (:BAD FIXNUM)" output))
    (is (search "CHECKED-VALUES (1 :SECOND) 1" output))))

(test checked-floats
  "Declared floats (D183) are checked at bindings, stores and THE in compiled code, on an operation's fast
and slow paths. Corpus declared-floats has the rest: these differ in the interpreter, which checks nothing."
  (let ((output
          (boot-split
           '((defun rejection (function &rest arguments)
               (handler-case (apply function arguments)
                 (type-error (c) (list (type-error-datum c) (type-error-expected-type c)))))
             (defun single-product (a b) (declare (single-float a b)) (* a b 2))
             (defun double-sum (a b) (declare (type double-float a) (type (double-float 0d0) b)) (+ a b 1))
             (defun accumulate (x) (let ((s 1.0)) (declare (single-float s)) (setq s (* s x)) s))
             (format t "~&PARAMETERS ~S~%"
                     (list (single-product 1.5 2.0) (rejection #'single-product 1 2.0) (rejection #'single-product 1.0 2d0)
                           (double-sum 1d0 2d0) (rejection #'double-sum 1.0 2d0) (rejection #'double-sum 1d0 nil)))
             (format t "~&RESULTS ~S~%"
                     (list (accumulate 2.5) (accumulate 3) (accumulate 1/2) (rejection #'accumulate 2d0)
                           (rejection #'accumulate #c(1.0 2.0)) (rejection #'accumulate :bad)))
             (let ((s 1d0))
               (declare (double-float s))
               (format t "~&STORE ~S ~S~%" (rejection (lambda (x) (setq s x)) 1.0) s))
             (format t "~&UNUSED ~S ~S~%"
                     (rejection (lambda (x) (let ((y x)) (declare (single-float y)) :ignored)) 1d0)
                     (rejection (lambda (x) (the double-float x) :ignored) 1.0))
             (format t "~&MVB ~S~%"
                     (rejection (lambda (x) (multiple-value-bind (a b) (values 1.0 x) (declare (single-float a b)) (+ a b))) 2))
             (format t "~&FLOAT-VALUES ~S~%" (multiple-value-list (the single-float (values 1.0 :second))))))))
    (is (search "PARAMETERS (6.0 (1 SINGLE-FLOAT) (2.0d0 SINGLE-FLOAT) 4.0d0 (1.0 DOUBLE-FLOAT) (NIL DOUBLE-FLOAT))" output) "~A" output)
    (is (search "RESULTS (2.5 3.0 0.5 (2.0d0 SINGLE-FLOAT) (#C(1.0 2.0) SINGLE-FLOAT) (:BAD " output))
    (is (search "STORE (1.0 DOUBLE-FLOAT) 1.0d0" output))
    (is (search "UNUSED (1.0d0 SINGLE-FLOAT) (1.0 DOUBLE-FLOAT)" output))
    (is (search "MVB (2 SINGLE-FLOAT)" output))
    (is (search "FLOAT-VALUES (1.0 :SECOND)" output))))

(test binding-parity
  "Run identical binding forms through CLC and EVAL, checking both against explicit results."
  (signals error (macroexpand-1 '(let again)))
  (signals error (djos-clc::named-let-form '(cl:let again)))
  (let* ((cases
           '(((let ((x 7) (order 0))
                (let again ((x (incf order)) (y (list x (incf order))))
                  (list x y order)))
              (1 (7 2) 2))
             ((let ((x 9))
                (declare (special x))
                (flet ((current () (declare (special x)) x))
                  (list (let again ((x (1+ (current)))) (declare (special x)) (current))
                        (current))))
              (10 9))
             (((lambda (x &optional (y (1+ x) yp) &key (z (1+ y) zp))
                 (list y yp z zp)) 3)
              (4 nil 5 nil))
             (((lambda (x &optional (y x yp) &key (z y zp)) (list y yp z zp))
               3 nil :z 7 :z 8)
              (nil t 7 t))
             ((handler-case (funcall (lambda (&key x) x) :x)
                (program-error () :odd)) :odd)
             ((handler-case (funcall (lambda (&key x) x) :y 1)
                (program-error () :unknown)) :unknown)))
         (output (boot-split
                  (cons '(format t "~&MISSING-BINDINGS ~S~%"
                                 (handler-case (eval '(cl:let again)) (error () :rejected)))
                        (mapcar (lambda (case index)
                                  (destructuring-bind (form expected) case
                                    `(format t "~&PARITY ~D ~S ~S~%" ,index
                                             (equal ,form ',expected) (equal (eval ',form) ',expected))))
                                cases '(0 1 2 3 4 5))))))
    (is (search "MISSING-BINDINGS :REJECTED" output) "~A" output)
    (dotimes (i (length cases))
      (is (search (format nil "PARITY ~D T T" i) output) "~A" output))))

(test named-let
  "Scheme's named LET, a DJOS extension: (LET NAME ((VAR INIT) ...) ...) and the macro NAMED-LET
(in COMMON-LISP-USER), compiled and interpreted.  A call in tail position loops a million times in
constant stack; a call elsewhere recurses; the initial values are computed outside the loop's
scope; a bare variable is bound to NIL; (LET () ...) is still CL's."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (format t "~&NL-SUM ~D~%"
                                      (djos-system::named-let next ((i 0) (acc 0))
                                        (if (= i 1000000) acc (next (1+ i) (+ acc i)))))
                              (format t "~&NL-FACT ~D~%"
                                      (djos-system::named-let fact ((n 20))
                                        (if (= n 0) 1 (* n (fact (1- n))))))
                              (format t "~&NL-SCOPE ~S~%"
                                      (let ((x 7))
                                        (djos-system::named-let walk ((x (list x x)) (seen))
                                          (if (null x) seen (walk (rest x) (cons (first x) seen))))))
                              (format t "~&NL-INIT ~D~%"
                                      (flet ((step-of (x) (* x 10)))
                                        (djos-system::named-let step-of ((i (step-of 4))) i)))
                              (format t "~&NL-LET ~D~%"
                                      (let next ((i 0) (acc '())) (if (= i 5) (length acc) (next (1+ i) (cons i acc)))))
                              (format t "~&NL-EVAL ~S~%"
                                      (eval '(let next ((i 0) (acc 1)) (if (= i 100000) acc (next (1+ i) (- acc))))))
                              (format t "~&NL-PLAIN ~S~%" (let () :empty))
                              (format t "~&NL-FOLDS ~S~%"
                                      (list (fold-left (lambda (state x) (cons x state)) '() '(1 2 3))
                                            (fold-right #'cons '(1 2 3) '())
                                            (fold-left (lambda (state a b) (+ state (* a b))) 0 '(1 2 3) '(4 5 6 7))
                                            (fold-right (lambda (a b state) (cons (cons a b) state)) '(1 2) '(4 5 6) '())
                                            (fold-left #'+ 0 (make-list 100000 :initial-element 1))
                                            (eq (find-symbol "FOLD-LEFT" "COMMON-LISP-USER")
                                                (find-symbol "FOLD-LEFT" "DJOS-LET"))))
                              (format t "~&NL-USER ~S~%"
                                      (eq (find-symbol "NAMED-LET" "COMMON-LISP-USER") 'djos-system::named-let))))))
    (is (eql 499999500000 (output-number "NL-SUM" output)) "~A" output)
    (is (eql 2432902008176640000 (output-number "NL-FACT" output)) "~A" output)
    (is (search "NL-SCOPE (7 7)" output) "~A" output)
    (is (eql 40 (output-number "NL-INIT" output)) "an initial value saw the loop's name:~%~A" output)
    (is (eql 5 (output-number "NL-LET" output)) "LET with a name, compiled:~%~A" output)
    (is (eql 1 (output-number "NL-EVAL" output)) "LET with a name, interpreted:~%~A" output)
    (is (search "NL-PLAIN :EMPTY" output) "~A" output)
    (is (search "NL-FOLDS ((3 2 1) (1 2 3) 32 ((1 . 4) (2 . 5)) 100000 T)" output) "the folds:~%~A" output)
    (is (search "NL-USER T" output) "~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test inline-lap
  "Inline LAP (D94): %LAP loads Lisp values into named registers, untagging the :RAW ones, runs its
instructions in a pseudo-atomic section and returns a register, tagged when :RAW.  A compare-and-
swap on a word of the DMA pool succeeds, then fails; a macro emits the same loop label twice in one
function and each gets its own; a %LAP for effect only returns NIL; a list passed through a
register survives the collections a loop's allocation causes; the interpreter refuses %LAP."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (defun lap-cas (address old new)
                                (djos-system::%lap ((:r8 address :raw) (:rax old :raw) (:rdx new :raw)) (:rax :raw)
                                  (lock (cmpxchg (@ :r8) :rdx))))
                              (defmacro count-to (n)
                                `(djos-system::%lap () (:rcx :raw)
                                   (xor :ecx :ecx) (:label :again) (add :rcx 1) (cmp :rcx ,n) (jne :again)))
                              (defun counts () (list (count-to 3) (count-to 5)))
                              (defun lap-identity (object) (djos-system::%lap ((:rdi object)) (:rdi)))
                              (defun lap-effect (x) (djos-system::%lap ((:rsi x)) nil (mov :rax :rsi)) x)
                              (let ((a (djos-system::%dma-allocate 4096)))
                                (djos-system::%mem-set32 a 7)
                                (let ((first (lap-cas a 7 9)) (after (djos-system::%mem-ref32 a)))
                                  (format t "~&LAP-CAS ~D ~D~%" first after))
                                (let ((first (lap-cas a 7 11)) (after (djos-system::%mem-ref32 a)))
                                  (format t "~&LAP-CAS-FAIL ~D ~D~%" first after)))
                              (format t "~&LAP-LABELS ~S~%" (counts))
                              (format t "~&LAP-EFFECT ~S ~S~%" (djos-system::%lap () nil) (lap-effect :sym))
                              (let ((x '()))
                                (dotimes (i 300000) (setq x (lap-identity (cons (make-string 4) (cons i x)))))
                                (format t "~&LAP-GC ~D ~D~%" (length x) (second x)))
                              (format t "~&LAP-EVAL ~A~%"
                                      (handler-case (eval '(djos-system::%lap () nil)) (error (e) (princ-to-string e))))))))
    (is (search "LAP-CAS 7 9" output) "~A" output)
    (is (search "LAP-CAS-FAIL 9 9" output) "~A" output)
    (is (search "LAP-LABELS (3 5)" output) "~A" output)
    (is (search "LAP-EFFECT NIL :SYM" output) "~A" output)
    (is (search "LAP-GC 600000 299999" output) "~A" output)
    (is (search "is for compiled code only" output) "~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test failed-links
  "A rejected COFF unit must not consume code, object space or an image unit."
  (let* ((object (djos-clc::asm-object-bytes
                  '((:global :entry) (:label :entry) (call :missing-import) (ret))))
         (output
           (boot-split
            '((in-package "DJOS-CL-USER")
              (djos-system::load-warm-modules :verbose nil)
              (defun link-usage ()
                (list (length (djos-system::image-units))
                      (djos-system::%static-ref #.(djos-constants:static-root :unit-table))
                      (djos-system::iommu-console #.(djos-constants:console-offset :dma-limit))
                      (djos-system::iommu-console #.(djos-constants:console-offset :dma-next))
                      (djos-system::iommu-console #.(djos-constants:console-offset :code-next))))
              (let* ((bytes (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/bad")))
                     (reloc (djos-system::little-endian-u32 bytes 44))
                     (symbols (djos-system::little-endian-u32 bytes 8))
                     (failures 0))
                (let ((before (link-usage)))
                  (flet ((reject ()
                           (dotimes (i 3)
                             (handler-case (djos-system::link-unit bytes 0)
                               (error () (incf failures))))))
                    (reject)
                    ;; Turn the import into a reference to the entry, with a REL32
                    ;; addend that underflows when adjusted for the call's return PC.
                    (let* ((place (+ (djos-system::little-endian-u32 bytes 40)
                                     (djos-system::little-endian-u32 bytes reloc)))
                           (table (second before))
                           (capacity (djos-system::%word (+ table 8)))
                           (cursor (+ (djos-system::console-block) #.(djos-constants:console-offset :dma-next))))
                      (dotimes (i (djos-system::little-endian-u32 bytes 12))
                        (when (= 1 (djos-system::u16 bytes (+ symbols (* 18 i) 12)))
                          (djos-system::put-u32 bytes (+ reloc 4) i)))
                      (djos-system::put-u32 bytes place #x80000000)
                      (reject)
                      (format t "~&REL32 ~D ~S~%" failures (equal before (link-usage)))
                      (djos-system::put-u32 bytes place 0)
                      (unwind-protect
                           (progn
                             (djos-system::%word-set cursor (third before))
                             (let ((full (link-usage)))
                               (reject)
                               (format t "~&NO-OBJECT ~D ~S~%" failures (equal full (link-usage))))
                             (djos-system::%word-set cursor (- (third before) 4096))
                             (djos-system::%word-set (+ table 8) (first before))
                             (let ((full (link-usage)))
                               (reject)
                               (format t "~&NO-TABLE ~D ~S~%" failures (equal full (link-usage)))))
                        (djos-system::%word-set cursor (fourth before))
                        (djos-system::%word-set (+ table 8) capacity)))
                    (let ((valid (copy-seq bytes)))
                      (djos-system::put-u16 bytes (+ reloc 8) 0)
                      (reject)
                      (dotimes (i (djos-system::little-endian-u32 bytes 12))
                        (setf (aref bytes (+ symbols (* 18 i) 16)) 0))
                      (reject)
                      (format t "~&LINK-FAILED ~D ~S~%" failures (equal before (link-usage)))
                      (let ((address (djos-system::link-unit valid 0)))
                        (format t "~&LINK-RECOVERED ~S~%"
                                (and (= (1+ (first before)) (first (link-usage)))
                                     (= #xfffffffb (djos-system::%mem-ref32 (1+ address)))))))))))
            :extra-files (list (cons "/extra/bad" object)))))
    (is (search "REL32 6 T" output) "~A" output)
    (is (search "NO-OBJECT 9 T" output))
    (is (search "NO-TABLE 12 T" output))
    (is (search "LINK-FAILED 18 T" output))
    (is (search "LINK-RECOVERED T" output) "~A" output)))

(test boot-link
  "D125: the last member calls an earlier one by an eight-byte inline name
and a string-table name. The original member CRC still guards the copy."
  (let* ((first (djos-clc::asm-object-bytes
                 '((:global :add-eight) (:label :add-eight) (add :rdx 16) (ret)
                   (:global :add-more) (:label :add-more) (add :rdx 68) (ret))))
         (last (djos-clc::asm-object-bytes
                '((:global :start) (:label :start) (call :add-eight) (call :add-more) (ret))))
         (bundle (fasl-bundle (list first last))))
    (is (search "compiled code returned 42" (boot-bundle bundle :expect "compiled code returned 42")))
    (signals error (djos-kernel::kernel-program :bundle (fasl-bundle (list last))))
    (setf (aref bundle 12) (logxor 1 (aref bundle 12)))
    (is (search "bundle member CRC mismatch" (boot-bundle bundle :expect "bundle member CRC mismatch")))))

(defparameter *restricted-probe*
  '((defun restricted-entry () (djos-system::%fx+ 2 (twice 20)))
    (defun twice (n) (if (djos-system::%fx< n 0) 0 (djos-system::%fx* n 2))))
  "Runtime-free input shared by the restricted entry and stack tests.  The entry adds two
to the result of TWICE, keeping one operand live across the nested call.")

(test restricted-entry
  "A restricted unit runs directly as the embedded payload, without any CLC runtime."
  (let* ((bytes (djos-clc::unit-object-bytes *restricted-probe* :restricted-stack-bytes 112))
         (output (boot-bundle (member-frame bytes 0) :expect "DJOS: compiled code returned 42")))
    (is (search "DJOS: compiled code returned 42" output) "~A" output)))

(test restricted-iteration
  "Run 100,000 named-LET iterations in a restricted unit with a 192-byte stack budget.
Returning 42 checks that the back edge reuses the frame and swaps both values in parallel."
  (let* ((forms '((defun swap-many ()
                    (cl:let next ((n 100000) (left 42) (right 7))
                      (if (djos-system::%fx= n 0) left
                          (next (djos-system::%fx- n 1) right left))))))
         (bytes (djos-clc::unit-object-bytes forms :restricted-stack-bytes 192))
         (output (boot-bundle (member-frame bytes 0) :expect "DJOS: compiled code returned 42")))
    (is (search "DJOS: compiled code returned 42" output) "~A" output)))

(test kernel-probes
  "The kernel's own checks that the KERNEL suite made through the old compiler (D97 step 1), as CLC
probes on one boot.  The collector: a collection counts once and %GC returns the count; a list ages
through generations 1, 2 and 3 as (%gc n) collects 0..n; immediates are in no generation; an old
vector and cons keep young objects stored into them through minor collections (dirty cards); a
vector bigger than half the nursery is allocated in generation 3, and young objects stored deep
inside it survive; strings of every length among small vectors scan cleanly; retained data ages
while minor collections outnumber major ones; and GC-VERIFY finds no inconsistency after each.
The services: the kernel's CRC-32 of \"123456789\" is the standard check value, RESOLVE-NAME finds
an export and returns 0 for an unknown name, the boot information block begins \"DJOSBOOT\", and
port I/O reads the q35 host bridge's vendor ID through PCI configuration space."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (defun gen (x) (djos-system::generation-of x))
                   (defun verify () (djos-system::gc-verify))
                   (defun nursery-bytes ()
                     ;; generation 0's extent in the GC state block's generation table
                     (djos-system::%mem-ref32 (+ (djos-system::static-space-base) 128 128 8)))
                   (let ((g (djos-system::gc-count)))
                     (format t "~&KP-COUNT ~S ~S~%" (= (djos-system::%gc 0) (djos-system::gc-count))
                             (- (djos-system::gc-count) g)))
                   (let ((l (list 1 2 3)) (gens '()))
                     (push (gen l) gens)
                     (dotimes (n 4) (djos-system::%gc n) (push (gen l) gens))
                     (format t "~&KP-PROMOTE ~S ~S ~S~%" (reverse gens) l (verify)))
                   (format t "~&KP-IMMEDIATE ~S ~S ~S~%" (gen 5) (gen nil) (gen #\a))
                   (let ((v (vector 0 1)))
                     (format t "~&KP-OBJECT-SET ~S ~S~%"
                             (setf (djos-system::%object-ref v 1) 42) (svref v 1)))
                   (let ((v (make-array 4)) (c (cons 0 0)))
                     (djos-system::%gc 2)
                     (let ((old (list (gen v) (gen c))))
                       (dotimes (i 200)
                         (setf (svref v (mod i 4)) (list i (make-string 3)))
                         (rplaca c (cons i i))
                         (cons i i))
                       (djos-system::%gc 0)
                       (djos-system::%gc 0)
                       (format t "~&KP-OLD-YOUNG ~S ~S ~S ~S~%" old (first (svref v 3)) (car c) (verify))))
                   (let* ((n (floor (nursery-bytes) 8)) (big (make-array n)) (s (make-string 700)) (w (make-array 3)))
                     (format t "~&KP-LARGE ~S~%" (gen big))
                     (dotimes (i 50)
                       (setf (svref big (- n 1 (* i 997))) (list i))
                       (setf (svref w (mod i 3)) (cons i s))
                       (make-list 100))
                     (djos-system::%gc 0)
                     (format t "~&KP-DEEP ~S ~S ~S ~S~%" (svref big (- n 1)) (svref big (- n 1 (* 49 997)))
                             (car (svref w 1)) (verify)))
                   (let ((keep '()))
                     (dotimes (i 300) (push (make-string (mod i 41)) keep) (push (make-array (1+ (mod i 3))) keep))
                     (djos-system::%gc 1)
                     (format t "~&KP-STRINGS ~S ~S~%" (length keep) (verify)))
                   (let ((l '()))
                     (dotimes (i 20000) (push i l) (make-list 20))
                     (let ((counts (mapcar #'djos-system::%generation-count '(0 1 2 3))))
                       (format t "~&KP-AGES ~S ~S ~S~%" (length l) (apply #'> counts) (verify))))
                   (let ((a (djos-system::%dma-allocate 4096)))
                     (dotimes (i 9) (djos-system::%mem-set8 (+ a i) (+ 49 i)))
                     (format t "~&KP-CRC ~S~%" (djos-system::%kernel-crc32 a 9))
                     (let ((v (make-array 32)))
                       (dotimes (i 32)
                         (setf (aref v i) (mod (* 173 i) 256))
                         (djos-system::%mem-set8 (+ a 1 i) (aref v i)))
                       (format t "~&KP-CRC-TAILS ~S~%"
                               (every (lambda (n) (= (djos-system::%kernel-crc32 (1+ a) n)
                                                     (djos-system::crc32 v 0 n)))
                                      '(0 1 7 8 16 17 18 19 20 21 22 23 32))))
                     (flet ((resolve (name)
                              (dotimes (i (length name)) (djos-system::%mem-set8 (+ a i) (char-code (char name i))))
                              (djos-system::%mem-set8 (+ a (length name)) 0)
                              (djos-system::genesis-resolve-name a)))
                       (format t "~&KP-RESOLVE ~S ~S~%" (/= 0 (resolve "GENERIC-GC")) (resolve "NO-SUCH-NAME"))))
                   (let ((b (djos-system::boot-info-address)))
                     (format t "~&KP-BOOT-INFO ~A~%"
                             (map 'string (lambda (i) (code-char (djos-system::%mem-ref8 (+ b i)))) '(0 1 2 3 4 5 6 7))))
                   (djos-system::%io-out32 #xCF8 #x80000000)
                   (format t "~&KP-PCI ~X~%" (logand (djos-system::%io-in32 #xCFC) #xFFFF)))
                 :timeout 300)))
    (is (search "KP-COUNT T 1" output) "~A" output)
    (is (search "KP-PROMOTE (0 1 2 3 3) (1 2 3) 0" output))
    (is (search "KP-IMMEDIATE -1 -1 -1" output))
    (is (search "KP-OBJECT-SET 42 42" output))
    (is (search "KP-OLD-YOUNG (3 3) 199 (199 . 199) 0" output))
    (is (search "KP-LARGE 3" output))
    (is (search "KP-DEEP (0) (49) 49 0" output))
    (is (search "KP-STRINGS 600 0" output))
    (is (search "KP-AGES 20000 T 0" output))
    (is (search "KP-CRC 3421780262" output))
    (is (search "KP-CRC-TAILS T" output))
    (is (search "KP-RESOLVE T 0" output))
    (is (search "KP-BOOT-INFO DJOSBOOT" output))
    (is (search "KP-PCI 8086" output))))

(test kernel-stops
  "The ways the kernel stops the machine (D97 step 1, from the KERNEL suite): an exception thread 0
takes is a panic naming its vector; unbounded recursion on thread 0 signals CONTROL-STACK-EXHAUSTED
(D115; unhandled here), never the stack running into what lies below its guard page; and a vector
bigger than the arena is \"arena exhausted\"."
  (let ((panic (boot-split '((in-package "DJOS-CL-USER")
                             (format t "~&KS-BEFORE~%")
                             (djos-system::%lap () nil (:data :byte #x0F #x0B))
                             (format t "~&KS-AFTER~%"))
                           :expect "PANIC" :timeout 120))
        (overflow (boot-split '((in-package "DJOS-CL-USER")
                                (defun deep (n) (1+ (deep n)))
                                (format t "~&KS-DEEP ~S~%" (deep 0)))
                              :expect "Control stack exhausted" :timeout 120))
        (exhausted (boot-split '((in-package "DJOS-CL-USER")
                                 (format t "~&KS-HUGE ~S~%" (length (make-array 30000000))))
                               :expect "arena exhausted" :timeout 120)))
    (is (search "KS-BEFORE" panic) "~A" panic)
    (is (search "DJOS: PANIC: exception 6" panic))
    (is (not (search "KS-AFTER" panic)))
    (is (search "CONTROL-STACK-EXHAUSTED: Control stack exhausted" overflow) "~A" overflow)
    (is (not (search "DJOS: stack overflow" overflow)) "~A" overflow)
    (is (not (search "KS-DEEP" overflow)))
    (is (search "DJOS: arena exhausted" exhausted) "~A" exhausted)
    (is (not (search "KS-HUGE" exhausted)))))

(test stack-guards
  "The guard-page audit (OS.md 4.6, D114), on two CPUs.  A thread whose stack runs out ends alone,
wherever it runs out: in Lisp code (recursion, with and without consing, and APPLY of a list longer
than the stack), entering a collection or the allocation trap within +LOCK-STACK-RESERVE-BYTES+ of the
stack's end (the kernel lock refuses to start there, so no collection runs into the guard halfway and
leaves the world stopped), or taking an interrupt within +INTERRUPT-STACK-RESERVE-BYTES+ of it (the
handler ends the thread and acknowledges the vector).  A collection well above the reserve runs.
Afterwards the timer still ticks, threads still run, the heap verifies and only thread 0 is left."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defun sg-low () (- (djos-system::control-stack-high) #.djos-constants:+thread-stack-bytes+))
             (defun sg-edge (margin f)
               ;; recurses until the frame lies MARGIN bytes above the stack's end, then calls F; the
               ;; thread's soft limit (D115) is off, or it would signal long before
               (djos-system::%word-set (+ (djos-system::current-thread-block)
                                          #.(djos-constants:thread-offset :stack-limit))
                                       0)
               (if (> (- (djos-system::%frame-pointer) (sg-low)) margin)
                   (let ((r (sg-edge margin f))) r)
                   (funcall f)))
             (defun sg-run (f)
               (djos-system::join-thread (djos-system::make-thread f) :default :died))
             (defun sg-deep (n) (+ 1 (sg-deep (+ n 1))))
             (defun sg-cons-deep (n) (cons (make-array 3) (sg-cons-deep (+ n 1))))
             (format t "~&SG-GC ~S~%"
                     (mapcar (lambda (margin)
                               (sg-run (lambda () (sg-edge margin (lambda () (djos-system::%gc 0) :ok)))))
                             '(65536 4096 512 128 32)))
             (format t "~&SG-CONS ~S~%"
                     (mapcar (lambda (margin)
                               (sg-run (lambda () (sg-edge margin (lambda () (length (make-list 300000)))))))
                             '(65536 4096 128)))
             ;; between the two reserves: no lock is taken, only the timer's interrupts arrive
             (format t "~&SG-INTERRUPT ~S~%"
                     (sg-run (lambda () (sg-edge 18432 (lambda () (let ((s 0)) (dotimes (i 20000000) (setq s (logxor s i))) :ok))))))
             (format t "~&SG-LISP ~S~%"
                     (list (sg-run (lambda () (sg-deep 0)))
                           (sg-run (lambda () (sg-cons-deep 0)))
                           (sg-run (lambda () (length (apply #'list (make-list 1500000)))))))
             (format t "~&SG-ROUNDS ~S~%"
                     (let ((died 0))
                       (dotimes (round 10 died)
                         (dolist (thread (list (djos-system::make-thread (lambda () (sg-deep 0)))
                                               (djos-system::make-thread (lambda () (sg-cons-deep 0)))
                                               (djos-system::make-thread (lambda () (sg-deep 0)))))
                           (when (eq (djos-system::join-thread thread :default :died) :died)
                             (incf died))))))
             (let ((t0 (djos-system::timer-ticks)))
               (sleep 1/5)
               (format t "~&SG-TICKS ~D~%" (- (djos-system::timer-ticks) t0)))
             (format t "~&SG-WORK ~S~%"
                     (mapcar #'djos-system::join-thread
                             (mapcar (lambda (i)
                                       (djos-system::make-thread
                                        (lambda () (let ((s 0)) (dotimes (j 100000 s) (incf s (length (list i j))))))))
                                     '(1 2 3 4))))
             (djos-system::%gc 0)
             (format t "~&SG-VERIFY ~S~%SG-THREADS ~D~%"
                     (djos-system::gc-verify) (djos-system::interrupt-field 88)))
           :timeout 300 :qemu-arguments '("-smp" "2"))))
    (is (search "SG-GC (:OK :DIED :DIED :DIED :DIED)" output) "~A" output)
    (is (search "SG-CONS (300000 :DIED :DIED)" output) "~A" output)
    (is (search "SG-INTERRUPT :DIED" output) "~A" output)
    (is (search "SG-LISP (:DIED :DIED :DIED)" output) "~A" output)
    (is (search "SG-ROUNDS 30" output) "~A" output)
    (is (< 100 (or (output-number "SG-TICKS" output) 0)) "~A" output)
    (is (search "SG-WORK (200000 200000 200000 200000)" output) "~A" output)
    (is (search "SG-VERIFY 0" output) "~A" output)
    (is (eql 1 (output-number "SG-THREADS" output)) "~A" output)
    (is (not (search "DJOS: stack overflow" output)) "~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test stack-exhausted
  "D115 (OS.md 4.6): unbounded recursion signals CONTROL-STACK-EXHAUSTED, a STORAGE-CONDITION, on the
thread's own stack, on thread 0 and on other threads.  HANDLER-CASE catches it, UNWIND-PROTECT
cleanups run and special bindings are undone on the way out, and the unwind puts the soft limit back,
so a second overflow signals again.  Unhandled, it ends its thread like an error; a handler that
recurses again ends the thread through the kernel's reserves (D114).  The machine stays sound."
  (let ((output
          (boot-split
           `((in-package "DJOS-CL-USER")
             (defvar *se-special* :global)
             (defun se-deep (n) (+ 1 (se-deep (+ n 1))))
             (defun se-deep-bound (n) (let ((*se-special* n)) (+ 1 (se-deep-bound (+ n 1)))))
             (defun se-catch (f)
               (handler-case (funcall f)
                 (storage-condition (c)
                   (list :caught (string (type-of c)) (search "Control stack exhausted" (princ-to-string c))))))
             (defun se-low ()
               (+ (djos-system::%word (+ (djos-system::current-thread-block)
                                         ,(djos-constants:thread-offset :control-stack-guard)))
                  ,djos-constants:+large-page-bytes+))
             (defun se-limit-armed? ()
               (let ((block (djos-system::current-thread-block)))
                 (= (djos-system::%word (+ block ,(djos-constants:thread-offset :stack-limit)))
                    (+ (se-low) ,djos-constants:+stack-soft-limit-bytes+))))
             (defun se-checks ()
               (let ((cleaned (list nil)))
                 (list (se-limit-armed?)
                       (se-catch (lambda () (se-deep 0)))
                       (se-limit-armed?)
                       (se-catch (lambda () (unwind-protect (se-deep 0) (setf (car cleaned) :cleaned))))
                       (car cleaned)
                       (se-catch (lambda () (se-deep-bound 0)))
                       *se-special*
                       (se-limit-armed?)
                       ;; APPLY's pushes are checked too
                       (se-catch (lambda ()
                                   (let ((words (ash (- (djos-system::control-stack-high) (se-low)) -3)))
                                     (length (apply #'list (make-list words))))))
                       (se-limit-armed?))))
             (format t "~&SE-MAIN ~S~%" (se-checks))
             (format t "~&SE-THREAD ~S~%" (djos-system::join-thread (djos-system::make-thread #'se-checks)))
             (format t "~&SE-UNHANDLED ~S~%"
                     (djos-system::join-thread (djos-system::make-thread (lambda () (se-deep 0))) :default :died))
             (format t "~&SE-AGAIN ~S~%"
                     (djos-system::join-thread
                      (djos-system::make-thread
                       (lambda () (handler-bind ((storage-condition (lambda (c) (declare (ignore c)) (se-deep 0))))
                                    (se-deep 0))))
                      :default :died))
             (format t "~&SE-AFTER ~S ~S~%"
                     (se-catch (lambda () (se-deep 0)))
                     (djos-system::join-thread (djos-system::make-thread (lambda () (+ 1 2)))))
             (djos-system::%gc 0)
             (format t "~&SE-VERIFY ~S~%SE-THREADS ~D~%"
                     (djos-system::gc-verify) (djos-system::interrupt-field 88)))
           :timeout 300 :qemu-arguments '("-smp" "2"))))
    (let ((caught "(:CAUGHT \"CONTROL-STACK-EXHAUSTED\" 0)"))
      (is (search (format nil "SE-MAIN (T ~A T ~A :CLEANED ~A :GLOBAL T ~A T)" caught caught caught caught) output) "~A" output)
      (is (search (format nil "SE-THREAD (T ~A T ~A :CLEANED ~A :GLOBAL T ~A T)" caught caught caught caught) output) "~A" output)
      (is (search "SE-UNHANDLED :DIED" output) "~A" output)
      (is (search "failed: Control stack exhausted" output) "~A" output)
      (is (search "SE-AGAIN :DIED" output) "~A" output)
      (is (search (format nil "SE-AFTER ~A 3" caught) output) "~A" output))
    (is (search "SE-VERIFY 0" output) "~A" output)
    (is (eql 1 (output-number "SE-THREADS" output)) "~A" output)
    (is (not (search "DJOS: stack overflow" output)) "~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test hash-table-literal
  "Quoted tables share identity across references and are rehashed using the target's test."
  (let ((table (make-hash-table :test 'equalp))
        (empty (make-hash-table :test 'eq)))
    (setf (gethash "Name" table) 42
          (gethash :self table) table
          (gethash :other table) empty)
    (let ((output (boot-split
                   `((in-package "DJOS-CL-USER")
                     (defun literal-table () ',table)
                     (let ((nested (first ',(list table))) (other (svref ',(vector empty) 0)))
                       (format t "~&HASH ~S~%"
                               (list (gethash "name" nested) (eq nested (literal-table))
                                     (eq nested (gethash :self nested))
                                     (eq other (gethash :other nested))
                                     (hash-table-count other) (hash-table-test other))))))))
      (is (search "HASH (42 T T T 0 EQ)" output) "~A" output))))

(test packed-integer-tree
  "Large literal tables preserve strings, symbol identity, nesting and the fixnum/bignum boundary."
  (let* ((row '(0 1 #x3fffffffffffffff #x4000000000000000 #xabcdef0123456789 #xffffffffffffffff
                ("" . :empty) ("LATIN CAPITAL LETTER A" . 65) (car . :name)))
         (table (make-list 4096 :initial-element row))
         (output (boot-split
                  `((in-package "DJOS-CL-USER")
                    (defvar *packed-table* ',table)
                    (format t "~&TABLE ~S ~S~%" (length *packed-table*)
                            (every (lambda (r) (equal r ',row)) *packed-table*))))))
    (is (search "TABLE 4096 T" output) "~A" output)))

(test heap-exhausted
  "Filling the heap with live data signals HEAP-EXHAUSTED, a STORAGE-CONDITION, in the allocating
thread instead of halting the kernel; HANDLER-CASE recovers it, the data becomes garbage, a
following collection ends the episode, and the heap can be filled and recovered a second time."
  (let ((output
          (boot-split
           `((in-package "DJOS-CL-USER")
             (defun he-fill ()
               (let ((live '()) (count 0))
                 (handler-case
                     (loop (push (make-array 20000 :initial-element count) live) (incf count))
                   (storage-condition (c)
                     (list :caught (string (type-of c)) (> count 10))))))
             (defvar *he-root* (vector nil))
             (djos-system::%gc 3)
             (format t "~&HE-ONE ~S~%" (he-fill))
             (setf (svref *he-root* 0) (list :young))
             (djos-system::%gc 3)
             (format t "~&HE-YOUNG ~S~%" (djos-system::generation-of (svref *he-root* 0)))
             (format t "~&HE-TWO ~S~%" (he-fill))
             (djos-system::%gc 3)
             (format t "~&HE-AFTER ~S~%" (length (make-array 1000)))
             (format t "~&HE-VERIFY ~S~%" (djos-system::gc-verify)))
           :timeout 600)))
    (is (search "HE-ONE (:CAUGHT \"HEAP-EXHAUSTED\" T)" output) "~A" output)
    (is (search "HE-YOUNG 3" output) "~A" output)
    (is (search "HE-TWO (:CAUGHT \"HEAP-EXHAUSTED\" T)" output) "~A" output)
    (is (search "HE-AFTER 1000" output) "~A" output)
    (is (search "HE-VERIFY 0" output) "~A" output)
    (is (not (search "DJOS: arena exhausted" output)) "~A" output)))

(test data-no-execute
  "D107, D108: static space, the arena and the DMA pool's buffers are no-execute, and code memory is
read-only.  A RET in code memory (%CODE-ALLOCATE), written through its alias, runs and returns; the
same byte in a DMA buffer, in an octet vector on the heap and in NIL's words in static space, called
from another thread, is a page fault that ends that thread only (D79), as is a write to code memory
at its own address."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (defun call-address (address)
                                (djos-system::%lap ((:rax address :raw)) nil (call :rax)) :returned)
                              (defun call-octets (octets)
                                (djos-system::%lap ((:rax octets)) nil (add :rax 1) (call :rax)) :returned)
                              (defun on-thread (function)
                                (djos-system::join-thread (djos-system::make-thread function) :default :died))
                              (let ((code (djos-system::%code-allocate 16)))
                                (djos-system::%mem-set8 (+ code #.djos-constants:+code-alias-base+) #xC3)
                                (format t "~&NX-CODE ~S ~S ~S~%" (zerop (mod code 16)) (call-address code)
                                        (on-thread (lambda () (djos-system::%mem-set8 code #x90) :written)))
                                (format t "~&NX-CODE-BYTE ~X~%" (djos-system::%mem-ref8 code)))
                              (let ((a (djos-system::%dma-allocate 4096)))
                                (djos-system::%mem-set8 a #xC3)
                                (format t "~&NX-DMA ~S~%" (on-thread (lambda () (call-address a)))))
                              (let ((octets (djos-system::%make-octets 16)))
                                (dotimes (i 16) (djos-system::%octet-set octets i #xC3))
                                (format t "~&NX-HEAP ~S ~S~%" (on-thread (lambda () (call-octets octets)))
                                        (djos-system::%octet-ref octets 0)))
                              (format t "~&NX-STATIC ~S~%"
                                      (on-thread (lambda () (call-address #.djos-constants:+nil-address+))))
                              (format t "~&NX-AFTER ~S~%" (+ 1 2))))))
    (is (search "NX-CODE T :RETURNED :DIED" output) "~A" output)
    (is (search "NX-CODE-BYTE C3" output) "~A" output)
    (is (search "NX-DMA :DIED" output) "~A" output)
    (is (search "NX-HEAP :DIED 195" output) "~A" output)
    (is (search "NX-STATIC :DIED" output) "~A" output)
    ;; each by a page fault (without D107, the heap's RET returns and NIL's words are an invalid opcode)
    (is (= 4 (let next ((p (search "DJOS: a thread took exception 14" output)) (n 0))
               (if p (next (search "DJOS: a thread took exception 14" output :start2 (1+ p)) (1+ n)) n)))
        "~A" output)
    (is (search "NX-AFTER 3" output) "~A" output)))

(test iommu
  "D110: under QEMU's intel-iommu, IOMMU-START finds the VT-d unit in the DMAR table and turns
translation on with a domain mapping only the DMA pool's buffers.  The AHCI disk (the ESP) still reads
through it; a read whose buffer is a frame outside the pool leaves the frame as it was and is recorded
as a write fault from the AHCI function naming that frame (QEMU's AHCI reports the command done all
the same); the disk reads again afterwards.  D111: virtio-blk and virtio-net with iommu_platform=on
(VIRTIO_F_ACCESS_PLATFORM accepted) work through the domain, a disk write and read back and DHCP and a
ping; a virtio-blk read into a frame outside the pool is a fault from the virtio function.  D113: the
remapping tables are outside the DMA pool, and a read aimed at the root table is blocked."
  (let ((file (merge-pathnames (format nil "djos-iommu-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence (make-array (* 4096 512) :element-type '(unsigned-byte 8) :initial-element 7) out))
    (unwind-protect
         (let ((output
                 (boot-split
                  '((in-package "DJOS-CL-USER")
                    (let ((status (djos-system::iommu-start)))
                      (format t "~&IOMMU ~S ~S ~S~%" (getf status :levels) (getf status :translating)
                              (plusp (getf status :pages)))
                      ;; D113: the tables lie outside the DMA pool, which is all a device can reach
                      (let ((root (getf status :root))
                            (base (djos-system::iommu-console #.(djos-constants:console-offset :dma-base)))
                            (limit (djos-system::iommu-console #.(djos-constants:console-offset :dma-limit))))
                        (format t "~&TABLES-OUTSIDE ~S~%" (not (<= base root (- limit 1))))))
                    (defun outside (d set-buffer)
                      ;; a read into a frame outside the pool: the frame afterwards, and the faults
                      (let ((frame (djos-system::%with-kernel-lock (djos-system::%frame-allocate))))
                        (djos-system::%mem-set32 frame #x12345678)
                        (funcall set-buffer frame)
                        (handler-case (djos-system::block-read d 0 1) (error () :error))
                        (list (djos-system::%mem-ref32 frame)
                              (mapcar (lambda (f) (list (getf f :source) (= (getf f :address) frame) (getf f :write)))
                                      (djos-system::iommu-faults)))))
                    (let* ((devices (djos-system::block-devices))
                           (ahci (find-if (lambda (d) (search "AHCI" (djos-system::block-device/name d))) devices))
                           (blk (find-if (lambda (d) (search "virtio" (djos-system::block-device/name d))) devices)))
                      (format t "~&READ ~X~%" (aref (djos-system::block-read ahci 0 1) 510))
                      (let* ((port (djos-system::block-device/queue ahci)) (saved (djos-system::ahci-port/buffer port)))
                        (format t "~&AHCI-OUTSIDE ~X ~S~%"
                                (first (outside ahci (lambda (f) (setf (djos-system::ahci-port/buffer port) f))))
                                (second (progn (setf (djos-system::ahci-port/buffer port) saved) nil)))
                        (setf (djos-system::ahci-port/buffer port) saved))
                      (format t "~&AGAIN ~X~%" (aref (djos-system::block-read ahci 0 1) 510))
                      (format t "~&FAULTS-CLEAR ~S~%" (djos-system::iommu-faults))
                      ;; a read aimed at the root table is blocked, and translation still works after it
                      (let* ((port (djos-system::block-device/queue ahci)) (saved (djos-system::ahci-port/buffer port))
                             (root (getf (djos-system::iommu-status) :root))
                             (before (djos-system::%mem-ref32 root)))
                        (setf (djos-system::ahci-port/buffer port) root)
                        (handler-case (djos-system::block-read ahci 0 1) (error () nil))
                        (setf (djos-system::ahci-port/buffer port) saved)
                        (format t "~&ROOT-KEPT ~S ~S~%" (= before (djos-system::%mem-ref32 root))
                                (mapcar (lambda (f) (= (getf f :address) root)) (djos-system::iommu-faults)))
                        (format t "~&ROOT-AGAIN ~X~%" (aref (djos-system::block-read ahci 0 1) 510)))
                      ;; virtio-blk
                      (let ((w (make-array 1024 :element-type '(unsigned-byte 8))))
                        (dotimes (i 1024) (setf (aref w i) (mod (* i 7) 256)))
                        (djos-system::block-write blk 10 w)
                        (format t "~&BLK ~S ~S~%" (aref (djos-system::block-read blk 0 1) 0)
                                (equalp (djos-system::block-read blk 10 2) w)))
                      (let ((saved (djos-system::block-device/buffer blk)))
                        (let ((result (outside blk (lambda (f) (setf (djos-system::block-device/buffer blk) f)))))
                          (setf (djos-system::block-device/buffer blk) saved)
                          (format t "~&BLK-OUTSIDE ~X ~S~%" (first result)
                                  (mapcar (lambda (f) (cons (search "0:" (first f)) (rest f))) (second result)))))
                      (format t "~&BLK-AGAIN ~S~%" (aref (djos-system::block-read blk 0 1) 0)))
                    ;; virtio-net
                    (format t "~&NET ~A~%" (djos-system::network-start))
                    (format t "~&PING ~D~%" (djos-system::ping "10.0.2.2" :count 2))
                    (format t "~&NET-FAULTS ~S~%" (djos-system::iommu-faults)))
                  :timeout 240
                  :qemu-arguments
                  (list "-device" "intel-iommu,intremap=off"
                        "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                        "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on,iommu_platform=on"
                        "-netdev" "user,id=net0"
                        "-device" "virtio-net-pci,netdev=net0,disable-legacy=on,iommu_platform=on"))))
           (flet ((has (s)
                    "Require S in the IOMMU probe log, showing the tail if absent."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000))))))
             (has "DJOS: IOMMU: 1 VT-d unit")
             (has "IOMMU 3 T T")
             (has "READ 55")
             (has "AHCI-OUTSIDE 12345678")
             (has "AGAIN 55")
             (has "FAULTS-CLEAR NIL")
             (has "TABLES-OUTSIDE T")
             (has "ROOT-KEPT T (T)")
             (has "ROOT-AGAIN 55")
             (has "BLK 7 T")
             (has "BLK-OUTSIDE 12345678 ((0 T T))")
             (has "BLK-AGAIN 7")
             (has "NET 10.0.2.15")
             (has "PING 2")
             (has "NET-FAULTS NIL")
             (has "DJOS: compiled code returned"))
           (let ((p (search "DJOS: IOMMU:" output)))
             (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p))))))
      (delete-file-patiently file))))

(test kernel-lock-sections
  "Lisp code holding the kernel lock (D96), on four CPUs: interrupts are off inside a section and
back on after it, nested or not; an error inside is signalled again outside, a THROW leaves the
section and values come through.  Four threads each bump a word in DMA memory 2,000 times, read and
written apart with allocation (and so collections, which stop the world) in between, while a fifth
allocates outside any section: the count is exact.  A second boot yields inside a section, and a third
traps in a thread inside one (D190): the kernel stops with its message."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (defun if-flag ()
                                (djos-system::%lap () (:rax :raw) (pushfq) (pop :rax) (shr :rax 9) (and :eax 1)))
                              (defun kl-bump (cell n)
                                (dotimes (i n)
                                  (djos-system::%with-kernel-lock
                                    (let ((v (djos-system::%mem-ref32 cell)))
                                      (make-list 200)
                                      (djos-system::%mem-set32 cell (1+ v))))))
                              (format t "~&KL-FLAGS ~S~%"
                                      (list (if-flag)
                                            (djos-system::%with-kernel-lock (if-flag))
                                            (djos-system::%with-kernel-lock
                                              (djos-system::%with-kernel-lock (if-flag)))
                                            (if-flag)))
                              (format t "~&KL-ERROR ~S~%"
                                      (handler-case (djos-system::%with-kernel-lock (error "boom"))
                                        (error (e) (list (if-flag) (princ-to-string e)))))
                              ;; D189: handlers outside see an error, after the section, and nothing else
                              (let ((seen '()))
                                (handler-bind ((condition (lambda (c) (push (list (type-of c) (if-flag)) seen))))
                                  (djos-system::%with-kernel-lock
                                    (djos-system::%with-kernel-lock (signal 'simple-condition))
                                    (let ((*error-output* (make-broadcast-stream))) (warn "inside")))
                                  (handler-case (djos-system::%with-kernel-lock
                                                  (djos-system::%with-kernel-lock (error "boom")))
                                    (error () nil)))
                                (format t "~&KL-SIGNAL ~S~%" seen))
                              (let ((own (djos-system::%with-kernel-lock
                                           (handler-case (signal 'simple-condition)
                                             (condition () :own)))))
                                (format t "~&KL-OWN ~S~%" own))
                              (format t "~&KL-THROW ~S~%"
                                      (list (catch :out (djos-system::%with-kernel-lock (throw :out (if-flag))))
                                            (if-flag)))
                              (format t "~&KL-VALUES ~S~%"
                                      (multiple-value-list (djos-system::%with-kernel-lock (values 1 2 3))))
                              (let* ((cell (djos-system::%dma-allocate 4096))
                                     (stop (list nil))
                                     (garbage (djos-system::make-thread
                                               (lambda () (do () ((car stop)) (make-list 1000)))))
                                     (bumpers (mapcar (lambda (k)
                                                        (declare (ignore k))
                                                        (djos-system::make-thread (lambda () (kl-bump cell 2000))))
                                                      '(0 1 2 3))))
                                (mapc #'djos-system::join-thread bumpers)
                                (setf (car stop) t)
                                (djos-system::join-thread garbage)
                                (format t "~&KL-COUNT ~D~%" (djos-system::%mem-ref32 cell))))
                            :timeout 600 :qemu-arguments '("-smp" "4")))
        (blocked (boot-split '((in-package "DJOS-CL-USER")
                               (djos-system::%with-kernel-lock (djos-system::%thread-yield)))
                             :expect "held the kernel lock"))
        (trapped (boot-split '((in-package "DJOS-CL-USER")
                               (djos-system::join-thread
                                (djos-system::make-thread
                                 (lambda ()
                                   (djos-system::%with-kernel-lock
                                     (djos-system::%lap () (nil :pa nil) (:data :byte #x0F #x0B))))))
                               (format t "~&KL-AFTER-TRAP~%"))
                             :expect "PANIC: exception 6" :timeout 60)))
    (is (search "KL-FLAGS (1 0 0 1)" output) "~A" output)
    (is (search "KL-ERROR (1 \"boom\")" output) "~A" output)
    (is (search "KL-SIGNAL NIL" output) "~A" output)
    (is (search "KL-OWN :OWN" output) "~A" output)
    (is (search "KL-THROW (0 1)" output) "~A" output)
    (is (search "KL-VALUES (1 2 3)" output) "~A" output)
    (is (eql 8000 (output-number "KL-COUNT" output)) "~A" output)
    (is (search "DJOS: a trap in a thread that holds the kernel lock (D190)" trapped) "~A" trapped)
    (is (search "DJOS: PANIC: exception 6" trapped) "~A" trapped)
    (is (not (search "KL-AFTER-TRAP" trapped)))
    (is (search "DJOS: compiled code returned" output))
    (is (search "DJOS: a thread yielded or waited while it held the kernel lock (D96)" blocked) "~A" blocked)))

(defparameter *threads-forms*
  '((in-package "DJOS-CL-USER")
    (defvar *thread-special* :global)
    (defun thread-stress (seed)
      (let ((total 0) (items '()))
        (dotimes (round 30)
          (setf items '())
          (dotimes (j 4000)
            (push (list j (make-array 3 :initial-element (+ seed j)) (* 1d0 j)) items))
          (dolist (item items)
            (incf total (+ (first item) (aref (second item) 2) (floor (third item))))))
        total))
    (defun thread-deep (n) (+ 1 (thread-deep (+ n 1))))
    (let ((threads (mapcar (lambda (i)
                             (djos-system::make-thread (lambda () (values (* i i) :done))
                                                       :name i))
                           '(0 1 2 3))))
      (format t "~&RESULTS ~S~%"
              (mapcar (lambda (thread) (multiple-value-list (djos-system::join-thread thread)))
                      threads)))
    (let* ((stop (list nil)) (a (list 0)) (b (list 0))
           (ta (djos-system::make-thread (lambda () (do () ((car stop)) (incf (car a))))))
           (tb (djos-system::make-thread (lambda () (do () ((car stop)) (incf (car b)))))))
      (sleep 1/5)
      (setf (car stop) t)
      (djos-system::join-thread ta)
      (djos-system::join-thread tb)
      (format t "~&PREEMPTED ~A~%" (if (and (plusp (car a)) (plusp (car b))) "BOTH" "NOT")))
    (let ((*thread-special* :main))
      (format t "~&SPECIALS ~S~%"
              (list *thread-special*
                    (djos-system::join-thread (djos-system::make-thread (lambda () *thread-special*)))
                    (djos-system::join-thread
                     (djos-system::make-thread (lambda ()
                                                 (let ((*thread-special* :inner))
                                                   (djos-system::thread-yield)
                                                   *thread-special*))))
                    *thread-special*)))
    (let* ((mutex (djos-system::make-mutex :name "counter")) (counter (list 0))
           (threads (map-into (make-list 4)
                              (lambda ()
                                (djos-system::make-thread
                                 (lambda ()
                                   (dotimes (i 3000)
                                     (djos-system::call-with-mutex
                                      mutex (lambda ()
                                              (let ((v (car counter)))
                                                (when (zerop (mod i 5)) (djos-system::thread-yield))
                                                (setf (car counter) (1+ v))))))))))))
      (mapc #'djos-system::join-thread threads)
      (format t "~&MUTEX ~D~%" (car counter)))
    (let* ((gcs (djos-system::gc-count))
           (threads (mapcar (lambda (seed) (djos-system::make-thread (lambda () (thread-stress seed))))
                            '(0 1 2 3)))
           (mine (thread-stress 9)))
      (format t "~&STRESS ~S ~S~%GCS ~D~%"
              (cons mine (mapcar #'djos-system::join-thread threads))
              (cons (thread-stress 9) (mapcar #'thread-stress '(0 1 2 3)))
              (- (djos-system::gc-count) gcs)))
    (format t "~&FAILED ~S~%"
            (list (djos-system::join-thread (djos-system::make-thread (lambda () (error "boom")))
                                            :default :failed)
                  (djos-system::join-thread (djos-system::make-thread (lambda () (thread-deep 0)))
                                            :default :died)))
    (format t "~&SWITCHES ~D~%THREADS ~D~%" (djos-system::interrupt-field 128)
            (djos-system::interrupt-field 88)))
  "Guest forms shared by THREADS and THREADS-SMP.  Exercise scheduling, special bindings,
mutexes, allocation under GC and worker failure, printing markers for CHECK-THREADS-OUTPUT.")

(defun check-threads-output (output)
  "Check the common single- and multi-CPU thread results in serial OUTPUT.  Compare worker
sums with the main thread's reference, require actual switches and collections, and verify
that only the main thread remains after the failure cases."
  (let ((stress (search "STRESS " output)))
    (is (search "RESULTS ((0 :DONE) (1 :DONE) (4 :DONE) (9 :DONE))" output) "~A" output)
    (is (search "PREEMPTED BOTH" output))
    (is (search "SPECIALS (:MAIN :GLOBAL :INNER :MAIN)" output))
    (is (search "MUTEX 12000" output))
    (is (and stress
             (let ((line (subseq output (+ stress 7) (position #\Newline output :start stress))))
               (with-standard-io-syntax
                 (let* ((*read-eval* nil)
                        (got (read-from-string line))
                        (want (read-from-string line t nil :start (nth-value 1 (read-from-string line)))))
                   (equal got want)))))
        "the threads' sums differ from the main thread's:~%~A" output)
    (is (< 3 (or (output-number "GCS" output) 0)) "too few collections to test anything")
    (is (search "FAILED (:FAILED :DIED)" output))
    (is (search "failed: Control stack exhausted" output) "~A" output)
    (is (< 10 (or (output-number "SWITCHES" output) 0)))
    (is (eql 1 (output-number "THREADS" output)) "threads left in the ring:~%~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test threads
  "Threads on the kernel's preemptive scheduler (D45 step 4).  Threads return values to JOIN-THREAD;
two threads that never yield both make progress (only preemption lets the main thread stop them); a
thread sees the global value of a special the main thread has bound, and its own bindings stay its
own; a mutex keeps 4 x 3000 increments exact although the holder yields inside; four threads cons
lists, vectors and boxed doubles through many collections while the others are preempted at
arbitrary points, and every sum comes out right; an error or a stack overflow ends only its thread."
  (check-threads-output (boot-split *threads-forms* :timeout 600)))

(test futures
  "Deferred work runs once, retaining all values or the original condition."
  (let ((output
          (boot-split
           '((let* ((calls 0)
                    (f (djos-system::delay (incf calls) (values nil 42))))
               (format t "~&F-DEFER ~S ~S~%" calls (djos-system::future-ready? f))
               (format t "~&F-VALUES ~S ~S ~S ~S~%"
                       (multiple-value-list (djos-system::touch f))
                       (multiple-value-list (djos-system::touch f))
                       calls (djos-system::future-ready? f)))
             (let* ((problem (make-condition 'simple-error :format-control "future failure"))
                    (f (djos-system::future (error problem))))
               (flet ((failed? ()
                        (handler-case (djos-system::touch f)
                          (simple-error (c) (eq c problem)))))
                 (format t "~&F-ERROR ~S ~S~%" (failed?) (failed?))))
             (format t "~&F-EMPTY ~S ~S~%"
                     (multiple-value-list (djos-system::touch (djos-system::future (values))))
                     (djos-system::touch 17))
             (let ((f nil))
               (setq f (djos-system::delay (djos-system::touch f)))
               (format t "~&F-SELF ~S~%"
                       (handler-case (djos-system::touch f) (error () :rejected))))
             (let ((f (djos-system::delay (throw 'escape :left))))
               (format t "~&F-EXIT ~S ~S~%"
                       (catch 'escape (djos-system::touch f))
                       (handler-case (djos-system::touch f) (error () :aborted)))))
           :timeout 60)))
    (is (search "F-DEFER 0 NIL" output))
    (is (search "F-VALUES (NIL 42) (NIL 42) 1 T" output))
    (is (search "F-ERROR T T" output))
    (is (search "F-EMPTY NIL 17" output))
    (is (search "F-SELF :REJECTED" output))
    (is (search "F-EXIT :LEFT :ABORTED" output))))

(test parked-waiters
  "A parked contender must recover even when an exiting owner never signals.
Also exercise a notification between the wait-word sample and the kernel wait."
  (let ((output
          (boot-split
           '((let* ((mutex (djos-system::make-mutex))
                    (owner (djos-system::make-thread
                            (lambda ()
                              (djos-system::grab-mutex mutex)
                              (let wait ()
                                (unless (djos-system::mutex/wake-offset mutex)
                                  (djos-system::thread-yield)
                                  (wait)))))))
               (let wait ()
                 (unless (eq owner (djos-system::mutex/owner mutex))
                   (djos-system::thread-yield)
                   (wait)))
               (djos-system::grab-mutex mutex)
               (format t "~&RECOVERED ~D~%" (djos-system::mutex/abandoned mutex))
               (djos-system::release-mutex mutex)
               (djos-system::join-thread owner))
             (let ((queue (djos-system::make-waitqueue)) (ready nil))
               (format t "~&NOTIFIED ~S~%"
                       (djos-system::await-notification
                        queue nil (lambda ()
                                    (or ready (progn (setf ready t)
                                                     (djos-system::condition-notify queue) nil)))))))
           :qemu-arguments '("-smp" "2"))))
    (is (search "RECOVERED 1" output))
    (is (search "NOTIFIED T" output))))

(test futures-smp
  "Four eager jobs must enter before any touch. Saturate the pool, touch nested
work, and share a single computation between concurrent readers across GC."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (let* ((gate (djos-system::make-mutex))
                    (entered nil)
                    (release nil)
                    (jobs (mapcar
                           (lambda (n)
                             (djos-system::future
                               (djos-system::call-with-mutex
                                gate (lambda () (push (djos-system::current-thread) entered)))
                               (do () (release) (djos-system::thread-yield))
                               (djos-system::touch (djos-system::future (* n n)))))
                           '(1 2 3 4)))
                    (backlog (mapcar (lambda (n) (djos-system::future (1+ n))) '(10 20 30))))
               (do () ((= (length entered) 4)) (djos-system::thread-yield))
               (format t "~&F-QUEUED ~S~%" (notany #'djos-system::future-ready? backlog))
               (setq release t)
               (do () ((every #'djos-system::future-ready? (append jobs backlog)))
                 (djos-system::thread-yield))
               (format t "~&F-DRAINED ~S~%" (mapcar #'djos-system::touch backlog))
               (format t "~&F-WORKERS ~S ~S~%" (length (remove-duplicates entered))
                       (mapcar #'djos-system::touch jobs)))
             (let* ((calls 0)
                    (release nil)
                    (job (djos-system::future
                           (incf calls)
                           (do () (release) (djos-system::thread-yield))
                           (values (list :shared) 42)))
                    (readers (mapcar (lambda (n)
                                       (djos-system::make-thread
                                        (lambda ()
                                          (multiple-value-bind (value answer) (djos-system::touch job)
                                            (list value (+ n answer))))))
                                     '(1 2 3 4 5 6))))
               (format t "~&F-PARKED ~S~%"
                       (let wait ((remaining 100))
                         (or (some (lambda (reader)
                                     (= (djos-system::%mem-ref32
                                         (+ (djos-system::thread/block reader) #.(djos-constants:thread-offset :state)))
                                        #.djos-constants:+thread-blocked+))
                                   readers)
                             (and (plusp remaining) (progn (sleep 0.01) (wait (1- remaining)))))))
               (djos-system::%gc 3)
               (setq release t)
               (let ((results (mapcar #'djos-system::join-thread readers)))
                 (format t "~&F-SHARED ~S ~S ~S~%" calls
                         (every (lambda (pair) (eq (first pair) (djos-system::touch job))) results)
                         (mapcar #'second results))))
             (let ((bad (djos-system::future (error "worker error"))))
               (do () ((djos-system::future-ready? bad)) (djos-system::thread-yield))
               (format t "~&F-FAILED ~S~%"
                       (handler-case (djos-system::touch bad) (simple-error () :caught))))
             (format t "~&F-EVAL ~S~%"
                     (eval (read-from-string
                            "(let ((f (future (+ 17 25)))) (list (future? f) (touch f) (touch (delay 7))))"))))
           :timeout 60 :qemu-arguments '("-smp" "4"))))
    (is (search "F-WORKERS 4 (1 4 9 16)" output))
    (is (search "F-QUEUED T" output))
    (is (search "F-DRAINED (11 21 31)" output))
    (is (search "F-SHARED 1 T (43 44 45 46 47 48)" output))
    (is (search "F-PARKED T" output))
    (is (search "F-FAILED :CAUGHT" output))
    (is (search "F-EVAL (T 42 7)" output))))

(test thread-interrupts
  "INTERRUPT-THREAD is asynchronous (D135): the target runs the function wherever it is outside
WITHOUT-INTERRUPTS.  A thread sleeping in a loop is stopped by an interrupt that signals an error
(HANDLER-CASE catches it there); a thread in CONDITION-WAIT leaves by THROW and still holds its mutex;
interrupts queued to a thread run in order; a finished thread is not interrupted; WITHOUT-INTERRUPTS
holds one back; a thread in a consing loop that never waits is stopped; DESTROY-THREAD ends a thread
and runs its cleanup forms."
  (let ((output (boot-split
                 '((let ((th (djos-system::make-thread
                              (lambda () (handler-case (loop (sleep 0.02)) (error () :got))))))
                     (sleep 0.1)
                     (djos-system::interrupt-thread th (lambda () (error "stop")))
                     (format t "~&INT-SLEEP ~S~%" (djos-system::join-thread th)))
                   (let* ((mutex (djos-system::make-mutex))
                          (queue (djos-system::make-waitqueue))
                          (th (djos-system::make-thread
                               (lambda ()
                                 (djos-system::grab-mutex mutex)
                                 (catch :out (djos-system::condition-wait queue mutex))
                                 (prog1 (djos-system::holding-mutex? mutex)
                                   (djos-system::release-mutex mutex))))))
                     (sleep 0.1)
                     (djos-system::interrupt-thread th (lambda () (throw :out nil)))
                     (format t "~&INT-WAIT ~S~%" (djos-system::join-thread th)))
                   (let* ((log '())
                          (gate nil)
                          (th (djos-system::make-thread
                               (lambda ()
                                 (djos-system::without-interrupts
                                   (do () (gate) (djos-system::thread-yield)))
                                 (sleep 0.1)
                                 (reverse log)))))
                     (djos-system::interrupt-thread th (lambda () (push 1 log)))
                     (djos-system::interrupt-thread th (lambda () (push 2 log)))
                     (setf gate t)
                     (format t "~&INT-ORDER ~S~%" (djos-system::join-thread th)))
                   (let ((th (djos-system::make-thread (lambda () 1))))
                     (djos-system::join-thread th)
                     (format t "~&INT-DEAD ~S~%" (djos-system::interrupt-thread th (lambda () nil))))
                   (let* ((n 0)
                          (th (djos-system::make-thread
                               (lambda () (catch :out (loop (incf n) (cons n n)))))))
                     (sleep 0.1)
                     (djos-system::interrupt-thread th (lambda () (throw :out :stopped)))
                     (format t "~&INT-LOOP ~S ~S~%" (djos-system::join-thread th) (> n 0))
                     (format t "~&INT-MASK ~S~%"
                             (djos-system::join-thread
                              (djos-system::make-thread (lambda () (djos-system::%interrupt-mask))))))
                   (let* ((cleaned nil)
                          (th (djos-system::make-thread
                               (lambda () (unwind-protect (loop (cons 1 2)) (setf cleaned t))))))
                     (sleep 0.1)
                     (djos-system::destroy-thread th)
                     (djos-system::join-thread th)
                     (format t "~&INT-DESTROY ~S ~S~%" cleaned (djos-system::thread-alive? th))))
                 :timeout 300)))
     (is (search "INT-LOOP :STOPPED T" output) "~A" output)
     (is (search "INT-MASK 0" output) "~A" output)
     (is (search "INT-DESTROY T NIL" output) "~A" output)
    (is (search "INT-SLEEP :GOT" output) "~A" output)
    (is (search "INT-WAIT T" output) "~A" output)
    (is (search "INT-ORDER (1 2)" output) "~A" output)
    (is (search "INT-DEAD NIL" output) "~A" output)))
(test interrupt-state
  "D135: exercise the real interrupt stub, including a moving collection, an exit across
cleanup and PROGV, a second queued interrupt, and a switch to another XMM user."
  (let ((output
          (boot-split
           '((defvar *interrupt-binding* :outer)
             (let* ((gate (djos-system::%dma-allocate 4096))
                    (worker
                      (progn
                        (djos-system::%mem-set32 gate 0)
                        (djos-system::make-thread
                         (lambda ()
                           (djos-system::%lap ((:rdi gate :raw)) (:rax :raw :pa nil)
                             (mov :eax 314159)
                             (movq :xmm0 :rax)
                             (mov :dword (@ :rdi) 1)
                             (:label :waiting)
                             (cmp :dword (@ :rdi) 2)
                             (jne :waiting)
                             (movq :rax :xmm0)))))))
               (do () ((= 1 (djos-system::%mem-ref32 gate))) (djos-system::thread-yield))
               (djos-system::%lap () nil (xor :eax :eax) (movq :xmm0 :rax))
               (djos-system::interrupt-thread
                worker (lambda ()
                         (djos-system::%gc 3)
                         (djos-system::%lap () nil (xor :eax :eax) (movq :xmm0 :rax))
                         (djos-system::%mem-set32 gate 2)))
               (format t "~&INT-FX ~S~%" (djos-system::join-thread worker)))
             (let ((seen nil) (self (djos-system::current-thread)))
               (catch :first
                 (progv '(*interrupt-binding*) '(:inner)
                   (unwind-protect
                        (progn
                          (djos-system::without-interrupts
                            (djos-system::interrupt-thread self (lambda () (throw :first nil)))
                            (djos-system::interrupt-thread self (lambda () (push *interrupt-binding* seen))))
                          (sleep 0.1))
                     (push (list *interrupt-binding* (plusp (djos-system::%interrupt-mask))) seen))))
               (sleep 0.05)
               (format t "~&INT-NLX ~S ~S ~S~%" seen *interrupt-binding* (djos-system::%interrupt-mask)))
             (format t "~&INT-CLEANUP ~S ~S~%"
                     (block out (unwind-protect :ignored (return-from out :cleanup)))
                     (djos-system::%interrupt-mask))
             (let ((seen nil))
               (djos-system::call-with-masked-mutex
                djos-system::*output-lock*
                (lambda ()
                  (djos-system::interrupt-thread
                   (djos-system::current-thread)
                   (lambda () (setq seen (if (djos-system::holding-mutex? djos-system::*output-lock*)
                                              :held :free))))
                  (sleep 0.02)))
               (sleep 0.05)
               (format t "~&INT-OUTPUT ~S~%" seen)))
           :timeout 120)))
    (is (search "INT-FX 314159" output) "~A" output)
    (is (search "INT-NLX (:OUTER (:INNER T)) :OUTER 0" output) "~A" output)
    (is (search "INT-CLEANUP :CLEANUP 0" output) "~A" output)
    (is (search "INT-OUTPUT :FREE" output) "~A" output)))

(test thread-interrupts-smp
  "Interrupts on four CPUs (D135): the main thread interrupts three consing workers 300 times each
with handlers that cons too, through many collections, while a worker that masks interrupts defers
its own; every handler ran exactly once, the workers' sums stay exact and the heap verifies."
  (let ((output (boot-split
                 '((let* ((hits (list 0 0 0))
                          (sums (list 0 0 0))
                          (stop (list nil))
                          (workers
                            (let ((index -1))
                              (map-into (make-list 3)
                                        (lambda ()
                                          (let ((i (incf index)))
                                            (djos-system::make-thread
                                             (lambda ()
                                               (let ((sum 0))
                                                 (do () ((car stop))
                                                   (let ((list (make-list 50 :initial-element 1)))
                                                     (setq sum (+ sum (length list)))))
                                                 (setf (nth i sums) sum)
                                                 sum)))))))))
                     (dotimes (round 300)
                       (dolist (w workers)
                         (let ((i (position w workers)))
                           (djos-system::interrupt-thread
                            w (lambda () (make-list 30) (incf (nth i hits)))))))
                     (sleep 0.3)
                     (setf (car stop) t)
                     (let ((totals (mapcar #'djos-system::join-thread workers)))
                       (format t "~&SMPINT ~S ~S ~S~%" hits (every (lambda (s) (zerop (mod s 50))) totals)
                               (djos-system::gc-verify))))
                   (format t "~&SMPINT-GC ~S~%" (> (djos-system::gc-count) 1)))
                 :timeout 600 :qemu-arguments '("-smp" "4"))))
    (is (search "SMPINT (300 300 300) T 0" output) "~A" output)))

(test threads-smp
  "The same threads on four CPUs (D45 step 5): the APs come up from the BSP's INIT-SIPI-SIPI, threads
run on several CPUs at once, every collection stops the world (each other CPU's thread parks at a
safe point) and the results stay exact."
  (let ((output (boot-split (append *threads-forms*
                                    '((let* ((stop (list nil))
                                             (threads
                                               (map-into (make-list 6)
                                                         (lambda ()
                                                           (djos-system::make-thread
                                                            (lambda ()
                                                              (let ((cpus '()))
                                                                (do () ((car stop))
                                                                  (pushnew (djos-system::%mem-ref32
                                                                            (+ (djos-system::thread/block
                                                                                (djos-system::current-thread))
                                                                               #xC0))
                                                                           cpus))
                                                                cpus)))))))
                                        (sleep 1/2)
                                        (setf (car stop) t)
                                        (format t "~&CPUS-USED ~D~%CPUS-ONLINE ~D~%"
                                                (length (remove-duplicates
                                                         (apply #'append (mapcar #'djos-system::join-thread threads))))
                                                (djos-system::interrupt-field 176)))))
                            :timeout 600 :qemu-arguments '("-smp" "4"))))
    (is (search "DJOS: 4 CPUs online" output) "the APs did not come up:~%~A" output)
    (is (eql 4 (output-number "CPUS-ONLINE" output)))
    (is (<= 3 (or (output-number "CPUS-USED" output) 0)) "threads ran on too few CPUs:~%~A" output)
    (check-threads-output output)))

(test equalp-vector-keys
  (let ((output
          (boot-split
           '((defun equivalent-keys (x y)
               (let ((table (make-hash-table :test 'equalp)))
                 (setf (gethash x table) :first)
                 (dotimes (i 80) (setf (gethash i table) i))
                 (djos-system::%gc 3)
                 (and (eq (gethash y table) :first)
                      (eq (setf (gethash y table) :second) :second)
                      (= 81 (hash-table-count table))
                      (eq (gethash x table) :second))))
             (let ((a (make-array 3 :fill-pointer 2 :initial-contents '(1 2 3)))
                   (b (vector 1 2)) (c (vector #\a #\b)))
               (format t "~&VECTOR-KEYS ~S~%"
                       (and (equivalent-keys "AB" c) (equivalent-keys c "AB")
                            (equivalent-keys a b) (progn (setf (aref a 2) 9)
                                                        (equivalent-keys b a)))))))))
    (is (search "VECTOR-KEYS T" output))))

(test hash-table-insertion-order
  "Object encoders need stable traversal through collisions, growth, moving GC and updates."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (let ((table (make-hash-table :test 'eq))
                   (keys (make-list 40)) (seen nil))
               (dotimes (i 40)
                 (let ((key (if (oddp i) (list i) (* i 64))))
                   (setf (nth i keys) key (gethash key table) i)))
               (djos-system::%gc 3)
               (setf (gethash (nth 2 keys) table) 42)
               (dolist (i '(0 20 39)) (remhash (nth i keys) table))
               (setf (gethash 0 table) 99)
               (maphash (lambda (k v) (push (cons k v) seen) (remhash k table)) table)
               (format t "~&ORDER ~S~%"
                       (list (equal (mapcar #'car (reverse seen))
                                    (append (subseq keys 1 20) (subseq keys 21 39) '(0)))
                             (cdr (assoc 128 seen)) (cdar seen) (hash-table-count table)))
               (setf (gethash :old table) t)
               (clrhash table)
               (setf (gethash :new table) t)
               (format t "~&CLEARED ~S~%" (loop for k being the hash-keys of table collect k)))))))
    (is (search "ORDER (T 42 99 0)" output) "~A" output)
    (is (search "CLEARED (:NEW)" output) "~A" output)))

(test hash-tables-smp
  "Hash tables are thread safe: four threads on four CPUs insert disjoint keys into one EQL table and
one EQUAL table, remove half and read them back, with garbage enough for collections and address
rehashes; the counts and every surviving value stay exact."
  (let ((output (boot-split (append *threads-forms*
                                    '((let* ((eql-table (make-hash-table))
                                             (equal-table (make-hash-table :test 'equal))
                                             (threads
                                               (let ((index -1))
                                                 (map-into (make-list 4)
                                                           (lambda ()
                                                             (let ((base (* 10000 (incf index))))
                                                               (djos-system::make-thread
                                                                (lambda ()
                                                                  (dotimes (i 1500)
                                                                    (setf (gethash (+ base i) eql-table) i)
                                                                    (setf (gethash (list base i) equal-table) i)
                                                                    (make-list 20))
                                                                  (dotimes (i 750)
                                                                    (remhash (+ base i) eql-table)
                                                                    (remhash (list base i) equal-table))
                                                                  (let ((bad 0))
                                                                    (dotimes (i 1500 bad)
                                                                      (let ((a (gethash (+ base i) eql-table))
                                                                            (b (gethash (list base i) equal-table)))
                                                                        (unless (if (< i 750)
                                                                                    (and (null a) (null b))
                                                                                    (and (eql a i) (eql b i)))
                                                                          (incf bad)))))))))))))
                                        (format t "~&BAD ~D~%COUNTS ~D ~D~%"
                                                (apply #'+ (mapcar #'djos-system::join-thread threads))
                                                (hash-table-count eql-table)
                                                (hash-table-count equal-table)))))
                            :timeout 600 :qemu-arguments '("-smp" "4"))))
    (is (eql 0 (output-number "BAD" output)) "~A" output)
    (is (search "COUNTS 3000 3000" output) "~A" output)))

(test hash-tables-outside-the-lock
  "Hashing, key comparison and allocation run outside the kernel lock (D189): a handler for the stack
running out in GETHASH, or the heap in PUTHASH, runs with interrupts on and no lock held, and may
yield; and a thread comparing two circular EQUAL keys, for ever, holds up no other thread."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (defun lock-state ()
                     (list (djos-system::%lap () (:rax :raw) (pushfq) (pop :rax) (shr :rax 9) (and :eax 1))
                           (djos-system::interrupt-field #.(djos-constants:interrupt-offset :kernel-lock-depth))))
                   (defvar *keys* (make-hash-table :test 'equal))
                   (setf (gethash (list 1 2) *keys*) 1)
                   (defun deep (n)
                     (gethash (list 1 2) *keys*)
                     (setf (gethash (mod n 8) *keys*) n)
                     (remhash (mod n 8) *keys*)
                     (+ 1 (deep (+ n 1))))
                   (let ((seen nil))
                     (dotimes (i 5)
                       (handler-case (handler-bind ((storage-condition
                                                      (lambda (c) (declare (ignore c))
                                                        (push (lock-state) seen)
                                                        (djos-system::%thread-yield))))
                                       (deep i))
                         (storage-condition () nil)))
                     (format t "~&HL-STACK ~S ~S~%" (remove-duplicates seen :test 'equal) (lock-state)))
                   (let ((seen nil) (table (make-hash-table)))
                     (handler-case (handler-bind ((storage-condition (lambda (c) (declare (ignore c))
                                                                       (setq seen (lock-state)))))
                                     (do ((i 0 (+ i 1))) (nil) (setf (gethash i table) i)))
                       (storage-condition () (setq table nil)))
                     (format t "~&HL-HEAP ~S ~S~%" seen (lock-state)))
                   (let ((a (list 1 2)) (b (list 1 2)) (table (make-hash-table :test 'equal)))
                     (setf (cddr a) a (cddr b) b (gethash a table) t)
                     (djos-system::make-thread (lambda () (gethash b table)))
                     (sleep 1/2)
                     (setf (gethash (list 3) table) :added)
                     (make-list 1000000)
                     (format t "~&HL-CIRCULAR ~S ~S~%" (gethash (list 3) table) (lock-state))))
                 :expect "HL-CIRCULAR" :timeout 120 :qemu-arguments '("-smp" "2"))))
    (is (search "HL-STACK ((1 0)) (1 0)" output) "~A" output)
    (is (search "HL-HEAP (1 0) (1 0)" output) "~A" output)
    (is (search "HL-CIRCULAR :ADDED (1 0)" output) "~A" output)))

(test hash-tables-relinked-smp
  "Searches walk buckets that other CPUs relink (D189): one thread grows and empties the tables, two
insert and remove keys of their own, some hashed by address, and one collects garbage, while
every thread looks up keys that never leave: no lookup misses, and each table's count, its list of
entries and its removals agree at the end."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (defun churn (table fixed base rounds)
                     (let ((bad 0) (n (length fixed)))
                       (dotimes (round rounds bad)
                         (let ((own (let ((keys nil))
                                      (dotimes (i 300 keys)
                                        (push (if (evenp i) (+ base i) (make-symbol "K")) keys)))))
                           (dolist (key own) (setf (gethash key table) round))
                           (dotimes (i 1000)
                             (let ((k (mod (* i 7) n)))
                               (unless (eql k (gethash (svref fixed k) table)) (incf bad))))
                           (dolist (key own) (unless (eql round (gethash key table)) (incf bad)))
                           (dolist (key own) (unless (remhash key table) (incf bad)))
                           (dolist (key own) (when (gethash key table) (incf bad)))))))
                   (dolist (test '(eq eql equal))
                     (let ((bad 0) (left 0))
                       (dotimes (i 20)
                         (let* ((table (make-hash-table :test test))
                                (fixed (let ((v (make-array 40)))
                                         (dotimes (i 40 v)
                                           (setf (svref v i) (if (evenp i) (make-symbol "F") (- -1 i)))))))
                           (dotimes (i 40) (setf (gethash (svref fixed i) table) i))
                           (let ((threads (mapcar (lambda (base)
                                                    (djos-system::make-thread
                                                     (lambda () (churn table fixed base 10))))
                                                  '(1000 2000 3000)))
                                 (collector (djos-system::make-thread
                                             (lambda ()
                                               (let ((bad 0))
                                                 (dotimes (i 10 bad)
                                                   (djos-system::%gc 0)
                                                   (dotimes (j 40)
                                                     (unless (eql j (gethash (svref fixed j) table))
                                                       (incf bad)))))))))
                             (dolist (thread (cons collector threads))
                               (incf bad (djos-system::join-thread thread :default 1000000)))
                             (unless (= 40 (hash-table-count table)
                                        (let ((n 0)) (maphash (lambda (k v) k v (incf n)) table) n))
                               (incf left)))))
                       (format t "~&HR-~A ~D ~D~%" test bad left)))
                   (format t "~&HR-VERIFY ~D~%" (djos-system::gc-verify)))
                 :timeout 300 :qemu-arguments '("-smp" "4"))))
    (dolist (line '("HR-EQ 0 0" "HR-EQL 0 0" "HR-EQUAL 0 0" "HR-VERIFY 0"))
      (is (search line output) "~A: ~A" line output))))

(defparameter *klock-turns-forms*
  '((in-package "DJOS-CL-USER")
    ;; four threads take the lock again as soon as they have released it, holding it for a while; each
    ;; counts how often the others took it more than eight times while it waited
    (defvar *taken* (list 0))
    (defun hog (go stop k results)
      (do () ((car go)))
      (do ((n 0 (+ n 1)) (overtaken 0)) ((car stop) (setf (svref results k) (cons n overtaken)))
        (let ((before (car *taken*)))
          (djos-system::%kernel-lock)
          (let ((others (- (car *taken*) before)))
            (setf (car *taken*) (+ (car *taken*) 1))
            (djos-system::%lap () nil (mov :ecx 2000) (:label :spin) (sub :ecx 1) (jne :spin))
            (djos-system::%kernel-unlock)
            (when (> others 8) (incf overtaken))))))
    (let* ((go (list nil)) (stop (list nil)) (results (make-array 4))
           (threads (mapcar (lambda (k) (djos-system::make-thread (lambda () (hog go stop k results))))
                            '(0 1 2 3))))
      (setf (car go) t)
      (let ((end (+ (djos-system::read-tsc) (floor (* 2000 (djos-system::interrupt-field 32)) 4))))
        (do () ((> (djos-system::read-tsc) end))))
      (setf (car stop) t)
      (mapc #'djos-system::join-thread threads)
      (let ((results (coerce results 'list)))
        (format t "~&KT-RESULTS ~S~%KT-OVERTAKEN ~D~%" results
                (floor (* 10000 (fold-left #'+ 0 (mapcar #'cdr results))) (fold-left #'+ 0 (mapcar #'car results)))))
      (format t "~&KT-WAITERS ~D~%" (djos-system::%mem-ref32
                                     (+ (djos-system::interrupt-state-address)
                                        #.(djos-constants:interrupt-offset :klock-waiters))))))
  "The program of the test that threads take turns at the kernel lock.")

(test kernel-lock-turns
  "CPUs take turns at the kernel lock (D190): of four threads on five CPUs that each take it again as
soon as they have released it, for two seconds, hardly any wait (at most 0.3%, for threads preempted
on the way) lets the others take it more than eight times; afterwards no CPU is counted as waiting."
  (let ((output (boot-split *klock-turns-forms* :timeout 120 :qemu-arguments '("-smp" "5"))))
    (is (<= (or (output-number "KT-OVERTAKEN" output) 10000) 30) "~A" output)
    (is (eql 0 (output-number "KT-WAITERS" output)) "~A" output)))

(test kernel-lock-interrupts-off
  "A thread that waits for the kernel lock with RFLAGS.IF clear, as an NT driver's that executes CLI and then calls
an import, parks for a collection by the lock's holder (D192), which waited for it for ever; interrupts stay off for
it, and the timer still runs on every CPU afterwards."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (defun interrupts (on)
                     (if on (djos-system::%lap () (nil :pa nil) (sti)) (djos-system::%lap () (nil :pa nil) (cli))))
                   (defun interrupts-on? ()
                     (logbitp 9 (djos-system::%lap () (:rax :raw) (pushfq) (pop :rax))))
                   (let* ((stop (list nil)) (turns (list 0)) (on (list 0))
                          (takers (mapcar (lambda (k)
                                            (declare (ignore k))
                                            (djos-system::make-thread
                                             (lambda ()
                                               (do () ((car stop) :done)
                                                 (interrupts nil)
                                                 (dotimes (i 20)
                                                   (djos-system::%kernel-lock)
                                                   (djos-system::%kernel-unlock)
                                                   (when (interrupts-on?) (setf (car on) 1)))
                                                 (interrupts t)
                                                 (setf (car turns) (+ 1 (car turns)))))))
                                          '(1 2))))
                     (sleep 1/10)
                     (format t "~&IO-START~%")
                     (dotimes (i 300) (djos-system::%gc 0))
                     (setf (car stop) t)
                     (format t "~&IO-TAKERS ~S ~S ~D~%" (mapcar #'djos-system::join-thread takers) (> (car turns) 10) (car on))
                     ;; threads that never yield still share the CPUs: every CPU's timer interrupts
                     (let* ((go (list nil))
                            (spinners (mapcar (lambda (k) (djos-system::make-thread (lambda () (do () ((car go) k))))) '(1 2 3 4 5 6))))
                       (sleep 1/5)
                       (setf (car go) t)
                       (format t "~&IO-SPINNERS ~S~%" (mapcar #'djos-system::join-thread spinners)))
                     (format t "~&IO-VERIFY ~D~%" (djos-system::gc-verify))))
                 :timeout 60 :expect "IO-VERIFY" :qemu-arguments '("-smp" "3"))))
    (dolist (line '("IO-TAKERS (:DONE :DONE) T 0" "IO-SPINNERS (1 2 3 4 5 6)" "IO-VERIFY 0"))
      (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 1500)))))
    (is (not (search "does not stop" output)))))

(defparameter *relink-wait-forms*
  '((in-package "DJOS-CL-USER")
    ;; the first lookup after a collection relinks 300,000 address-hashed entries, while a thread on
    ;; another CPU keeps taking the lock and notes its longest wait
    (let* ((n 300000) (keys (make-array n)) (table (make-hash-table :test 'eq :size n))
           (phase (list nil)) (longest (list 0)) (turns (list 0)) (waits nil) (lookups nil) (bad 0)
           (prober (djos-system::make-thread
                    (lambda ()
                      (do () ((eq (car phase) :stop))
                        (let ((counted (eq (car phase) :lookup)) (start (djos-system::read-tsc)))
                          (djos-system::%kernel-lock)
                          (djos-system::%kernel-unlock)
                          (when counted
                            (let ((wait (- (djos-system::read-tsc) start)))
                              (when (> wait (car longest)) (setf (car longest) wait)))))
                        (incf (car turns)))))))
      (dotimes (i n) (setf (svref keys i) (list i) (gethash (svref keys i) table) i))
      (dotimes (round 8)
        (djos-system::%gc 0)
        (setf (car longest) 0 (car phase) :lookup)
        ;; the prober may still come out of a wait for the collection: only waits begun from here on count
        (let ((before (car turns))) (do () ((> (car turns) (+ before 1)))))
        (let ((start (djos-system::read-tsc)))
          (unless (eql 7 (gethash (svref keys 7) table)) (incf bad))
          (unless (null (gethash (list 7) table)) (incf bad))
          (push (- (djos-system::read-tsc) start) lookups))
        ;; the prober may only now come out of its longest wait: let it note that
        (let ((before (car turns))) (do () ((> (car turns) (+ before 1)))))
        (setf (car phase) nil)
        (push (car longest) waits))
      (setf (car phase) :stop)
      (djos-system::join-thread prober)
      (dotimes (i n) (unless (eql i (gethash (svref keys i) table)) (incf bad)))
      (format t "~&RW-BAD ~D~%RW-LOOKUPS ~S~%RW-WAITS ~S~%RW-PERCENT ~D~%" bad lookups waits
              (floor (* 100 (fold-left #'min (first waits) (rest waits))) (fold-left #'min (first lookups) (rest lookups))))))
  "The program of the test that a table's relinking after a collection leaves the kernel lock free between
steps.")

(test hash-table-relink-steps
  "Relinking a big table leaves the kernel lock free between steps (D190): while the first lookups after
a collection relink 300,000 entries, another CPU never waits for the lock for as much as a tenth of
the time they take (the best of eight rounds, as the hypervisor may stop either CPU)."
  (let ((output (boot-split *relink-wait-forms* :timeout 120 :qemu-arguments '("-smp" "3"))))
    (is (eql 0 (output-number "RW-BAD" output)) "~A" output)
    (is (< (or (output-number "RW-PERCENT" output) 100) 10) "~A" output)))

(test hash-tables-relinked-in-steps-smp
  "Threads that insert, remove, clear and look up while tables of thousands of entries are relinked step
by step, and collections interrupt that (D190), lose nothing: keys that never leave are always found,
and each table's count agrees with its entries."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (dolist (test '(eq equal))
                     (let ((bad 0) (left 0) (cleared 0))
                       (dotimes (round 6)
                         (let* ((table (make-hash-table :test test)) (other (make-hash-table :test test))
                                (fixed (make-array 100)))
                           (dotimes (i 100)
                             (setf (svref fixed i) (make-symbol "F") (gethash (svref fixed i) table) i))
                           (let ((threads
                                   (mapcar
                                    (lambda (base)
                                      (djos-system::make-thread
                                       (lambda ()
                                         (let ((bad 0) (own (make-array 3000)))
                                           (dotimes (i 3000)
                                             (let ((key (if (oddp i) (+ base i) (make-symbol "K"))))
                                               (setf (svref own i) key (gethash key table) i (gethash key other) i))
                                             (when (= 0 (mod i 1000)) (clrhash other))
                                             (let ((k (mod i 100)))
                                               (unless (eql k (gethash (svref fixed k) table)) (incf bad))))
                                           (dotimes (i 3000)
                                             (unless (eql i (gethash (svref own i) table)) (incf bad))
                                             (unless (remhash (svref own i) table) (incf bad))
                                             (when (gethash (svref own i) table) (incf bad)))
                                           bad))))
                                    '(10000 20000 30000)))
                                 (collector (djos-system::make-thread
                                             (lambda () (dotimes (i 100 0) (djos-system::%gc 0))))))
                             (dolist (thread (cons collector threads))
                               (incf bad (djos-system::join-thread thread :default 1000000)))
                             (unless (= 100 (hash-table-count table) (length (djos-system::hash-table-alist table)))
                               (incf left))
                             (unless (= (hash-table-count other) (length (djos-system::hash-table-alist other)))
                               (incf cleared)))))
                       (format t "~&RS-~A ~D ~D ~D~%" test bad left cleared)))
                   (format t "~&RS-VERIFY ~D~%" (djos-system::gc-verify)))
                 :timeout 300 :qemu-arguments '("-smp" "4"))))
    (dolist (line '("RS-EQ 0 0 0" "RS-EQUAL 0 0 0" "RS-VERIFY 0"))
      (is (search line output) "~A: ~A" line output))))

(test kernel-lock-misuse
  "What would hang or corrupt the system silently stops it, or is reported, with a message (D189): a
release by a CPU that does not hold the kernel lock; a page fault in a memory region while holding it;
and, reported only, a CPU that keeps a collection waiting, which goes on once the CPU stops."
  (let ((unowned (boot-split '((in-package "DJOS-CL-USER") (djos-system::%kernel-unlock))
                             :expect "without holding it" :timeout 60))
        (fault (boot-split '((in-package "DJOS-CL-USER")
                             (let* ((region (djos-system::make-memory-region 4096 :populate nil))
                                    (address (djos-system::memory-region/address region)))
                               (format t "~&KM-BEFORE~%")
                               (djos-system::%with-kernel-lock (djos-system::%mem-ref32 address))
                               (format t "~&KM-AFTER~%")))
                           :expect "in a memory region while" :timeout 60))
        (slow (boot-split '((in-package "DJOS-CL-USER")
                            (let* ((started (list nil))
                                   (spinner (djos-system::make-thread
                                            (lambda ()
                                              (setf (car started) t)
                                              (djos-system::%lap () (nil :pa nil)
                                                (pushfq) (cli) (mov :ecx 300000000)
                                                (:label :spin) (pause) (sub :ecx 1) (jne :spin)
                                                (popfq))
                                              :done))))
                              ;; no SLEEP: the spinner may be on CPU 0, which counts the ticks
                              (do () ((car started)))
                              (dotimes (i 1000000))
                              (djos-system::%gc 0)
                              (format t "~&KM-COLLECTED ~S~%" (djos-system::join-thread spinner))))
                          :timeout 200 :qemu-arguments '("-smp" "2"))))
    (is (search "DJOS: a CPU released the kernel lock without holding it (D189)" unowned) "~A" unowned)
    (is (search "KM-BEFORE" fault) "~A" fault)
    (is (search "DJOS: a page fault in a memory region while holding the kernel lock (D189)" fault) "~A" fault)
    (is (not (search "KM-AFTER" fault)))
    (is (search "DJOS: a collection is waiting for a CPU that does not stop" slow) "~A" slow)
    (is (search "KM-COLLECTED :DONE" slow) "~A" slow)))

(test vector-regions-smp
  "Small vectors, strings and closures come from each thread's vector region without the kernel lock
(D63): four threads on four CPUs keep objects with known contents while making enough garbage for
nursery collections, a large vector now and then on the locked path; every kept object stays exact."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (let ((gc0 (djos-system::gc-count)))
                     (let ((threads
                             (mapcar (lambda (k)
                                       (djos-system::make-thread
                                        (lambda ()
                                          (let ((bad 0) (letter (code-char (+ 64 k))))
                                            (dotimes (round 40)
                                              (let ((keep (let ((items '()))
                                                            (dotimes (i 300 (nreverse items))
                                                              (push (case (mod i 3)
                                                                      (0 (vector k i round))
                                                                      (1 (make-string 3 :initial-element letter))
                                                                      (t (let ((x (* k i))) (lambda () x))))
                                                                    items))))
                                                    (big (make-array 3000 :initial-element k)))
                                                (dotimes (j 20000)
                                                  (if (= 0 (mod j 5000)) (make-array 3000) (vector j j)))
                                                (do ((i 0 (1+ i)) (os keep (rest os)))
                                                    ((or (= i 300) (null os)))
                                                  (let ((o (first os)))
                                                    (unless (case (mod i 3)
                                                              (0 (and (eql (svref o 0) k) (eql (svref o 1) i)
                                                                      (eql (svref o 2) round)))
                                                              (1 (and (= (length o) 3) (every (lambda (c) (eql c letter)) o)))
                                                              (t (eql (funcall o) (* k i))))
                                                      (incf bad))))
                                                (unless (every (lambda (e) (eql e k)) big) (incf bad))))
                                            bad))))
                                     '(1 2 3 4))))
                       (format t "~&REGIONS-BAD ~D~%REGIONS-GCS ~D~%"
                               (fold-left #'+ 0 (mapcar #'djos-system::join-thread threads))
                               (- (djos-system::gc-count) gc0)))))
                 :timeout 600 :qemu-arguments '("-smp" "4"))))
    (is (search "DJOS: 4 CPUs online" output) "the APs did not come up:~%~A" output)
    (is (eql 0 (output-number "REGIONS-BAD" output)) "objects changed:~%~A" output)
    (is (plusp (or (output-number "REGIONS-GCS" output) 0)) "no collection ran:~%~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test tlb-generation-smp
  "Unmapping a new thread area's guard page is a synchronous TLB shootdown (D116; lazy before, D64):
the TLB generation moves once per new area, and every CPU has flushed when the unmap returns.
Reused areas unmap nothing."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (let ((before (djos-system::interrupt-field 256))
                         (shootdowns (djos-system::interrupt-field 304)))
                     (let ((threads (map-into (make-list 6)
                                              (lambda ()
                                                (djos-system::make-thread
                                                 (lambda () (let ((x 0)) (dotimes (i 3000000) (setq x (+ x 1))) x)))))))
                       (format t "~&TLB-JOINED ~S~%" (mapcar #'djos-system::join-thread threads)))
                     (let ((after-new (djos-system::interrupt-field 256)))
                       (mapc #'djos-system::join-thread
                             (map-into (make-list 6) (lambda () (djos-system::make-thread (lambda () 1)))))
                       (sleep 1/10)
                       (let ((base (djos-system::interrupt-field 192))
                             (now (djos-system::interrupt-field 256)))
                         (format t "~&TLB-SHOOTDOWNS ~D~%" (- (djos-system::interrupt-field 304) shootdowns))
                         (format t "~&TLB-NEW ~D~%TLB-REUSED ~D~%TLB-CPUS ~S~%" (- after-new before) (- now after-new)
                                 (let ((behind '()))
                                   (dotimes (i (djos-system::interrupt-field 176) (nreverse behind))
                                     (push (- now (djos-system::%mem-ref32 (+ base (* i #x9000) #x78))) behind))))))))
                 :timeout 600 :qemu-arguments '("-smp" "4"))))
    (flet ((list-after (label)
             "Read the CPU lag list after LABEL, returning NIL if missing or unreadable."
             (let ((p (search label output)))
               (and p (ignore-errors (read-from-string output t nil :start (+ p (length label) 1)))))))
      (is (search "TLB-JOINED (3000000 3000000 3000000 3000000 3000000 3000000)" output) "~A" output)
      (is (eql 6 (output-number "TLB-NEW" output)) "six new areas, six unmaps:~%~A" output)
      (is (eql 0 (output-number "TLB-REUSED" output)) "reused areas unmap nothing:~%~A" output)
      (let ((behind (list-after "TLB-CPUS")))
        (is (and behind (every (lambda (b) (>= b 0)) behind)) "a CPU ahead of the generation: ~S" behind)
        (is (and (eql 4 (length behind)) (every #'zerop behind)) "a CPU has not flushed: ~S" behind))
      (is (eql 6 (output-number "TLB-SHOOTDOWNS" output)) "one shootdown per new area:~%~A" output))))

;;; ---- ring 3 (D85, STRATEGY.md M11 step 2)

(defparameter *ring3-registers*
  (mapcar (lambda (register k) (list register (+ #x1000000 (* k #x10101))))
          '(:rax :rbx :rcx :rdx :rsi :rdi :rbp :r8 :r9 :r10 :r11 :r12 :r13 :r14 :r15)
          '(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15))
  "Pairs of general-purpose registers and distinct sentinel values that RING3-PAGE loads
and checks while the guest scheduler switches between ring-3 and Lisp threads.")

(defun ring3-page ()
  "The code page of the ring-3 test, at #x400000: from #x400000 a loop that keeps known values in its
registers (after loading a ring-3 selector into GS) and counts in the data page at #x401000 until
the word at #x401008 is set, then executes HLT (a #GP in ring 3); a register found changed sets
#x401010 and does the same.  At #x400800 a load from an unmapped page (#PF), at #x400900 HLT (#GP)."
  (let ((page (make-array 4096 :element-type '(unsigned-byte 8) :initial-element #xCC)))
    (flet ((put (offset forms)
             "Assemble FORMS at the guest address of OFFSET and insert their bytes into PAGE."
             (replace page (lap:assemble forms :origin (+ #x400000 offset) :enforce-pic nil) :start1 offset)))
      (put 0 `((mov :eax #x33)
               (mov :gs :ax)
               ,@(mapcar (lambda (entry) `(mov ,(first entry) ,(second entry))) *ring3-registers*)
               (:label :ring3-loop)
               (add :qword (@ #x401000) 1)
               ,@(mapcan (lambda (entry) (list `(cmp ,(first entry) ,(second entry)) '(jne :ring3-bad)))
                         *ring3-registers*)
               (cmp :rsp #x800000)
               (jne :ring3-bad)
               (cmp :qword (@ #x401008) 0)
               (je :ring3-loop)
               (hlt)
               (:label :ring3-bad)
               (mov :qword (@ #x401010) 1)
               (hlt)))
      (put #x800 '((mov :rax (@ #x10))))
      (put #x900 '((hlt))))
    (coerce page 'list)))

(defun cffi-test-library (hash-style)
  "Build the freestanding test DSO with Clang and LLD, without a target sysroot."
  (uiop:with-temporary-file (:pathname obj :type "o" :stream stream)
    (close stream)
    (uiop:with-temporary-file (:pathname lib :type "so" :stream out)
      (close out)
      (uiop:run-program
       (list "clang" "--target=x86_64-linux-gnu" "-O1" "-ffreestanding" "-fPIC" "-c"
             (uiop:native-namestring (asdf:system-relative-pathname "djos-clc" "programs/cffi-test.c"))
             "-o" (uiop:native-namestring obj)) :error-output t)
      (uiop:run-program (list #+win32 "ld.lld.exe" #-win32 "ld.lld" "-shared" (concatenate 'string "--hash-style=" hash-style)
                              (uiop:native-namestring obj) "-o" (uiop:native-namestring lib)) :error-output t)
      (file-octets lib))))

(test cffi-cages
  "Run real ELF functions in a private address space and recover from hardware faults."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (djos-system::load-warm-modules :verbose nil)
             (dolist (path '("/fixture.so" "/sysv.so"))
               (djos-system::write-file-bytes
                path (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes path))))
             (handler-case (djos-system::run-initrd-script "/cffi.lisp")
               (error (e) (format t "~&CAGE-ERROR ~A~%" e))))
           :extra-files (list (cons "/fixture.so" (cffi-test-library "gnu"))
                              (cons "/sysv.so" (cffi-test-library "sysv"))
                              (cons "/cffi.lisp" (uiop:read-file-string
                                                 (asdf:system-relative-pathname "djos-clc" "programs/cffi-test.lisp"))))
           :memory 1024 :qemu-arguments '("-smp" "2"))))
    (dolist (line '("CAGE-INVALID T" "CAGE-STATE 41 42" "CAGE-SEPARATE 41 43" "CAGE-SUM 36"
                    "CAGE-SSE T T" "CAGE-MEM -45 5 hello" "CAGE-IN 77" "CAGE-OUT 99 T"
                    "CAGE-OVERLAP 11 10" "CAGE-RANGES T 77" "CAGE-PF 14 0 T" "CAGE-NEW 41"
                    "CAGE-CALLBACK 81 201 13.0d0 7654321 (\"one\" \"two\")" "CAGE-CALLBACK-ERROR refused 5"
                    "CAGE-CALLBACK-RECOVERED 16" "CAGE-UD 6" "CAGE-END 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 650)))))))

(test ring3-thread
  "Threads in ring 3 (D85, STRATEGY.md M11 step 2), on two CPUs beside Lisp threads that collect: a
ring-3 loop in an address space of its own runs, is preempted and parked by every collection, and
finds its registers (GS's selector changed by itself) as it left them; a #PF and a #GP in other
ring-3 threads end those threads only, and so does the loop's own HLT when told to stop."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (let* ((space (djos-system::address-space-create))
                          (code (djos-system::%user-map space #x400000))
                          (data (djos-system::%user-map space #x401000))
                          (stack (djos-system::%user-map space #x7FF000)))
                     (format t "~&RING3-PAGES ~S~%" (every #'plusp (list space code data stack)))
                     (let ((i 0))
                       (dolist (b ',(ring3-page)) (djos-system::%mem-set8 (+ code i) b) (setq i (+ i 1))))
                     ;; the faults one after the other: the kernel's reports from two CPUs at
                     ;; once would interleave on the serial line
                     (let* ((loop-thread (djos-system::%user-thread-create space #x400000 #x800000 0))
                            (pf (djos-system::%user-thread-create space #x400800 #x800000 0))
                            (gp (progn (sleep 1/10) (djos-system::%user-thread-create space #x400900 #x800000 0))))
                       (sleep 1/5)
                       (format t "~&RING3-FAULTS ~D ~D~%"
                               (djos-system::%mem-ref32 (+ pf #xEC)) (djos-system::%mem-ref32 (+ gp #xEC)))
                       (let ((start (djos-system::%mem-ref32 data))
                             (gc0 (djos-system::gc-count)))
                         (mapc #'djos-system::join-thread
                               (mapcar (lambda (k)
                                         (declare (ignore k))
                                         (djos-system::make-thread
                                          (lambda ()
                                            (dotimes (round 30)
                                              (let ((l '()))
                                                (dotimes (j 20000) (push (vector j j) l))
                                                (length l))))))
                                       '(1 2)))
                         (sleep 1/5)
                         (format t "~&RING3-COUNTED ~S~%RING3-GCS ~D~%"
                                 (> (djos-system::%mem-ref32 data) start)
                                 (- (djos-system::gc-count) gc0))
                         (format t "~&RING3-STARTED ~S~%" (plusp start)))
                       (djos-system::%mem-set32 (+ data 8) 1)
                       (sleep 1/5)
                       (format t "~&RING3-BAD ~D~%RING3-LOOP-STATE ~D~%"
                               (djos-system::%mem-ref32 (+ data 16))
                               (djos-system::%mem-ref32 (+ loop-thread #xEC))))))
                 :timeout 600 :qemu-arguments '("-smp" "2"))))
    (is (search "DJOS: 2 CPUs online" output) "the AP did not come up:~%~A" output)
    (is (search "RING3-PAGES T" output) "no address space or pages:~%~A" output)
    (is (search "RING3-FAULTS 5 5" output) "the faulting threads did not end:~%~A" output)
    (is (search "DJOS: a thread took exception 14" output) "no #PF reported:~%~A" output)
    (is (<= 2 (let next ((p (search "DJOS: a thread took exception 13" output)) (n 0))
                (if p (next (search "DJOS: a thread took exception 13" output :start2 (1+ p)) (1+ n)) n)))
        "#GPs not reported:~%~A" output)
    (is (search "RING3-STARTED T" output) "the ring-3 loop did not run:~%~A" output)
    (is (search "RING3-COUNTED T" output) "the ring-3 loop stopped running:~%~A" output)
    (is (plusp (or (output-number "RING3-GCS" output) 0)) "no collection ran:~%~A" output)
    (is (eql 0 (output-number "RING3-BAD" output)) "ring 3's registers changed:~%~A" output)
    (is (eql 5 (output-number "RING3-LOOP-STATE" output)) "the loop did not end at its HLT:~%~A" output)
    (is (search "DJOS: compiled code returned" output) "the machine did not go on:~%~A" output)))

;;; ---- system calls and a static ELF (D85, STRATEGY.md M11 step 3)

(defun hello-elf ()
  "A static Linux x86-64 executable: writes argv[1] and a newline, then \"hello from ring 3\" on
standard output, checks its .bss page reads 0 and that write returned the count, writes to an
unopened descriptor (expecting -EBADF), makes an unknown call (expecting -ENOSYS), and seeks
past the fixnum range on its own executable without extending it, then exits
with status 42, or 1 if a check failed."
  (let* ((message (map '(vector (unsigned-byte 8)) #'char-code (format nil "hello from ring 3~%")))
         (code (lap:assemble
                `((mov :rax (@ :rsp))            ; argc
                  (cmp :rax 2)
                  (jne :bad)
                  (mov :rsi (@ (+ :rsp 16)))     ; argv[1]
                  (xor :edx :edx)
                  (:label :length)
                  (cmp :byte (@ (+ :rsi :rdx)) 0)
                  (je :length-done)
                  (add :rdx 1)
                  (jmp :length)
                  (:label :length-done)
                  (mov :edi 1)
                  (mov :eax 1)
                  (:data :byte #x0F #x05)        ; syscall
                  (mov :edi 1)
                  (mov :esi #x601000)
                  (mov :edx 1)
                  (mov :eax 1)
                  (:data :byte #x0F #x05)
                  (cmp :qword (@ #x600000) 0)    ; .bss
                  (jne :bad)
                  (cmp :qword (@ #x600FF8) 0)
                  (jne :bad)
                  (mov :edi 1)
                  (mov :esi #x500000)
                  (mov :edx ,(length message))
                  (mov :eax 1)
                  (:data :byte #x0F #x05)
                  (cmp :rax ,(length message))
                  (jne :bad)
                  (mov :edi 7)                   ; not open
                  (mov :eax 1)
                  (:data :byte #x0F #x05)
                  (cmp :rax -9)
                  (jne :bad)
                  (mov :eax 999)
                  (:data :byte #x0F #x05)
                  (cmp :rax -38)
                  (jne :bad)
                  (mov :rdi (@ (+ :rsp 8)))      ; open(argv[0], O_RDONLY)
                  (xor :esi :esi)
                  (mov :eax 2)
                  (:data :byte #x0F #x05)
                  (mov :rdi :rax)
                  (mov :rsi #x7FFFFFFFFFFFFFFF)  ; lseek(fd, INT64_MAX, SEEK_SET)
                  (xor :edx :edx)
                  (mov :eax 8)
                  (:data :byte #x0F #x05)
                  (cmp :rax :rsi)
                  (jne :bad)
                  (mov :esi 1)                  ; overflow must not move the file position
                  (mov :edx 1)                  ; SEEK_CUR
                  (mov :eax 8)
                  (:data :byte #x0F #x05)
                  (cmp :rax -75)                ; -EOVERFLOW
                  (jne :bad)
                  (mov :rsi -4611686018427387905)
                  (mov :eax 8)
                  (:data :byte #x0F #x05)
                  (mov :rsi #x3FFFFFFFFFFFFFFE)
                  (cmp :rax :rsi)
                  (jne :bad)
                  (mov :edi 42)
                  (mov :eax 231)                 ; exit_group
                  (:data :byte #x0F #x05)
                  (:label :bad)
                  (mov :edi 1)
                  (mov :eax 60)                  ; exit
                  (:data :byte #x0F #x05)
                  (hlt))
                :origin #x401000 :enforce-pic nil)))
    (djos-elf-image:elf-executable
     (list (djos-elf-image:elf-segment #x401000 code)
           (djos-elf-image:elf-segment #x500000 message :flags 4)
           ;; .bss: a page of zeros below one holding the newline the program writes
           (djos-elf-image:elf-segment #x600000 #() :memory-size 4096 :flags 6)
           (djos-elf-image:elf-segment #x601000 (vector 10) :flags 6))
     #x401000)))

(test elf-program
  "A static ELF written on the host runs in ring 3 (D85, STRATEGY.md M11 step 3): it prints its
argument and a line through write on SYSCALL, finds its .bss zeroed and errors returned for a bad
descriptor and an unknown call, and RUN-PROGRAM returns its exit status; twice at once on two CPUs."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   ;; the initrd's files onto the volume in memory, the program as a binary file
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/hello" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/hello")))
                   (format t "~&ELF-STATUS ~S~%" (djos-system::run-program "/bin/hello" :arguments '("ARG-FIRST")))
                   (let ((threads (mapcar (lambda (name)
                                            (djos-system::make-thread
                                             (lambda () (djos-system::run-program "/bin/hello" :arguments (list name)))))
                                          '("ARG-SECOND" "ARG-THIRD"))))
                     (format t "~&ELF-STATUSES ~S~%" (mapcar #'djos-system::join-thread threads)))
                   (format t "~&ELF-ARGC-STATUS ~S~%" (djos-system::run-program "/bin/hello")))
                 :extra-files (list (cons "/extra/hello" (hello-elf)))
                 :qemu-arguments '("-smp" "2") :timeout 300)))
    (dolist (line '("ARG-FIRST" "ARG-SECOND" "ARG-THIRD" "hello from ring 3" "ELF-STATUS 42"
                    "ELF-STATUSES (42 42)" "ELF-ARGC-STATUS 1"))
      (is (search line output) "missing ~S in~%~A" line output))
    (is (= 3 (let next ((start 0) (n 0))
               (let ((p (search "hello from ring 3" output :start2 start)))
                 (if p (next (1+ p) (1+ n)) n)))))))

(defun fb0-elf ()
  "A static executable that opens /dev/fb0, reads both screen-information structures, maps the
framebuffer shared and writable, stores a pixel and reads it back, checks that an unknown ioctl gives
-ENOTTY and that an unaligned map offset is refused, then unmaps; exits 42, or the number of the first
failed step."
  (let ((code (lap:assemble
               `((mov :edi #x500000) (mov :esi 2) (mov :eax 2)               ; open("/dev/fb0", O_RDWR)
                 (:data :byte #x0F #x05)
                 (test :rax :rax) (js :bad1)
                 (mov :r12 :rax)
                 (mov :rdi :r12) (mov :esi #x4600) (mov :edx #x600000) (mov :eax 16)
                 (:data :byte #x0F #x05)
                 (test :rax :rax) (jne :bad2)
                 (mov :ecx (@ #x600000)) (test :ecx :ecx) (je :bad3)           ; xres
                 (cmp :dword (@ #x600018) 32) (jne :bad4)                      ; bits_per_pixel
                 (mov :rdi :r12) (mov :esi #x4602) (mov :edx #x600100) (mov :eax 16)
                 (:data :byte #x0F #x05)
                 (test :rax :rax) (jne :bad5)
                 (cmp :byte (@ #x600100) 100) (jne :bad6)                      ; "d"
                 (mov :rdi :r12) (mov :esi #x1234) (mov :edx #x600200) (mov :eax 16)
                 (:data :byte #x0F #x05)
                 (cmp :rax -25) (jne :bad7)                                    ; -ENOTTY
                 (xor :edi :edi) (mov :esi (@ #x600118)) (mov :edx 3) (mov :r10d 1) (mov :r8 :r12) (xor :r9d :r9d)
                 (mov :eax 9)                                                  ; mmap the whole screen
                 (:data :byte #x0F #x05)
                 (cmp :rax -4096) (ja :bad8)
                 (mov :r13 :rax)
                 (mov :dword (@ :r13) #x00BBCCDD)
                 (cmp :dword (@ :r13) #x00BBCCDD) (jne :bad9)
                 (mov :ecx (@ #x600118)) (sub :ecx 4)
                 (mov :dword (@ :r13 :rcx) #x00112233)                         ; the last pixel
                 (cmp :dword (@ :r13 :rcx) #x00112233) (jne :bad9)
                 (mov :rdi :r13) (mov :esi (@ #x600118)) (mov :eax 11)         ; munmap
                 (:data :byte #x0F #x05)
                 (test :rax :rax) (jne :bad10)
                 (mov :edi 42)
                 (mov :eax 231)
                 (:data :byte #x0F #x05)
                 ,@(mapcan (lambda (n)
                             (list `(:label ,(intern (format nil "BAD~D" n) :keyword))
                                   `(mov :edi ,n) '(mov :eax 231) '(:data :byte #x0F #x05)))
                           (integer-range 1 11))
                 (hlt))
               :origin #x401000 :enforce-pic nil)))
    (djos-elf-image:elf-executable
     (list (djos-elf-image:elf-segment #x401000 code)
           (djos-elf-image:elf-segment #x500000 (map 'vector #'char-code (format nil "/dev/fb0~C" (code-char 0))) :flags 4)
           (djos-elf-image:elf-segment #x600000 #() :memory-size 4096 :flags 6))
     #x401000)))

(test fb0-device
  "A ring-3 program uses /dev/fb0 (D133): open, both screen-information ioctls, a shared writable mmap
of the framebuffer's physical pages, -ENOTTY for another request."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/fb0" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/fb0")))
                   (format t "~&FB0-STATUS ~S~%" (djos-system::run-program "/bin/fb0")))
                 :extra-files (list (cons "/extra/fb0" (fb0-elf)))
                 :timeout 300)))
    (is (search "FB0-STATUS 42" output) "~A" output)))

;;; ring 3's x87/SSE state and FS base (STRATEGY.md M11 step 4)

(defun xmm-value (n)
  "Return the distinct five-byte repeated pattern STATE-ELF uses to detect changes to XMM register N."
  (* (+ n 1) #x0101010101))

(defun movq-xmm (direction n)
  "The bytes of MOVQ between RAX and XMMn: :to-xmm (66 REX.W 0F 6E) or :from-xmm (66 REX.W 0F 7E)."
  `(:data :byte #x66 ,(if (< n 8) #x48 #x4C) #x0F ,(if (eq direction :to-xmm) #x6E #x7E)
          ,(logior #xC0 (ash (logand n 7) 3))))

(defun state-elf ()
  "A static executable that sets its FS base (arch_prctl) to a page whose first word is #x1234, all
sixteen XMM registers and MXCSR = #x7F80 (round toward zero), then makes 20,000 getpid calls,
checking all of them after each; exits 42, or 1 at the first difference."
  (let ((code (lap:assemble
               `((mov :edi #x1002)
                 (mov :esi #x600000)
                 (mov :eax 158)
                 (:data :byte #x0F #x05)
                 (test :rax :rax)
                 (jne :bad)
                 ,@(do ((n 0 (1+ n))
                        (forms '() (revappend `((mov :rax ,(xmm-value n)) ,(movq-xmm :to-xmm n)) forms)))
                       ((= n 16) (nreverse forms)))
                 (push #x7F80)
                 (:data :byte #x0F #xAE #x14 #x24)      ; ldmxcsr [rsp]
                 (mov :r12d 20000)
                 (:label :round)
                 (mov :eax 39)
                 (:data :byte #x0F #x05)
                 ,@(do ((n 0 (1+ n))
                        (forms '() (revappend `(,(movq-xmm :from-xmm n) (mov :rcx ,(xmm-value n))
                                                (cmp :rax :rcx) (jne :bad))
                                              forms)))
                       ((= n 16) (nreverse forms)))
                 (:data :byte #x0F #xAE #x1C #x24)      ; stmxcsr [rsp]
                 (cmp :dword (@ :rsp) #x7F80)
                 (jne :bad)
                 (:data :byte #x64 #x48 #x8B #x04 #x25 0 0 0 0)   ; mov rax, fs:[0]
                 (cmp :rax #x1234)
                 (jne :bad)
                 (sub :r12 1)
                 (jne :round)
                 (mov :edi 42)
                 (mov :eax 231)
                 (:data :byte #x0F #x05)
                 (:label :bad)
                 (mov :edi 1)
                 (mov :eax 231)
                 (:data :byte #x0F #x05))
               :origin #x401000 :enforce-pic nil)))
    (djos-elf-image:elf-executable
     (list (djos-elf-image:elf-segment #x401000 code)
           (djos-elf-image:elf-segment #x600000 (vector #x34 #x12 0 0 0 0 0 0) :flags 6))
     #x401000)))

(test ring3-state-preserved
  "A ring-3 program's XMM registers, MXCSR and FS base survive 20,000 system calls and every
preemption while Lisp threads compute with floats and collect on two CPUs (STRATEGY.md M11 step 4)."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/state" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/state")))
                   (let* ((floats (mapcar (lambda (k)
                                            (declare (ignore k))
                                            (djos-system::make-thread
                                             (lambda ()
                                               (let ((x 0d0) (l '()))
                                                 (dotimes (i 300000 x)
                                                   (setq x (+ x (sqrt (float i 1d0))))
                                                   (when (zerop (mod i 10)) (push (* x 1.5d0) l)))))))
                                          '(1 2)))
                          (programs (mapcar (lambda (k)
                                              (declare (ignore k))
                                              (djos-system::make-thread
                                               (lambda () (djos-system::run-program "/bin/state"))))
                                            '(1 2))))
                     (format t "~&STATE-STATUSES ~S~%" (mapcar #'djos-system::join-thread programs))
                     ;; CR4.SMEP and CR4.SMAP are on wherever CPUID offers them
                     (let ((features (djos-system::%cpuid 7 0 1)) (cr4 (djos-system::%cr4)))
                       (format t "~&SMEP-SMAP ~S ~S~%"
                               (list (logbitp 7 features) (logbitp 20 features))
                               (list (logbitp 20 cr4) (logbitp 21 cr4))))
                     (format t "~&FLOATS ~S~%" (mapcar (lambda (th) (floatp (djos-system::join-thread th))) floats))))
                 :extra-files (list (cons "/extra/state" (state-elf)))
                 ;; a CPU model that offers SMEP and SMAP, where the accelerator has them
                 :qemu-arguments '("-smp" "2" "-cpu" "max") :timeout 300)))
    (is (search "STATE-STATUSES (42 42)" output) "~A" (subseq output (max 0 (- (length output) 2000))))
    (is (search "FLOATS (T T)" output))
    (let* ((p (search "SMEP-SMAP " output))
           (line (and p (subseq output (+ p 10) (position #\Newline output :start p)))))
      (is (stringp line) "no SMEP-SMAP line")
      (when line
        (format t "~&; SMEP-SMAP (offered) (on): ~A~%" line)
        (with-input-from-string (in line)
          (is (equal (read in) (read in))))))))

;;; process lifetime (D86, STRATEGY.md M11 step 5)

;;; ---- the cost of a system call (D90, STRATEGY.md M11 step 9)

(defparameter *system-call-cycles* 30000
  "The most cycles a getpid round trip may cost on average (D90): entry, the Lisp dispatcher and
exit.  Under WHPX it costs about 6,700 alone and about 13,700 while the whole suite runs beside
it, with or without global pages; neither WHPX nor TCG offers the guest PCID.")

(defun cost-elf ()
  "A static executable that times, with RDTSC, 100,000 getpid calls, and then 20,000 rounds of a
getpid call and a write to each of 128 pages, and writes the cycles of each on standard output as
\"CALL-CYCLES n\" and \"ROUND-CYCLES n\".  When every crossing flushes the TLB, each round misses on
all 128 pages again."
  (flet ((timed (label count body)
           "Emit a counted loop over BODY that prints average TSC cycles under LABEL."
           `((mov :r12d ,count)
             (:data :byte #x0F #x31)                ; rdtsc
             (shl :rdx 32)
             (or :rax :rdx)
             (mov :r13 :rax)
             (:label ,(intern (format nil "~A-LOOP" label) "KEYWORD"))
             ,@body
             (sub :r12 1)
             (jne ,(intern (format nil "~A-LOOP" label) "KEYWORD"))
             (:data :byte #x0F #x31)
             (shl :rdx 32)
             (or :rax :rdx)
             (sub :rax :r13)
             (xor :edx :edx)
             (mov :ecx ,count)
             (div :rcx)
             (mov :r14 ,(if (string= label "CALL") #x500000 #x500010))
             (call :print))))
    (let ((code (lap:assemble
                 `(,@(timed "CALL" 100000 '((mov :eax 39) (:data :byte #x0F #x05)))
                   ,@(timed "ROUND" 20000
                            `((mov :eax 39)
                              (:data :byte #x0F #x05)
                              (mov :ecx #x600000)
                              (:label :touch)
                              (mov (@ :rcx) :eax)
                              (add :rcx 4096)
                              (cmp :rcx ,(+ #x600000 (* 128 4096)))
                              (jb :touch)))
                   (xor :edi :edi)
                   (mov :eax 231)
                   (:data :byte #x0F #x05)
                   ;; PRINT: R14 = a 16-byte label, RAX = the number: writes "label number\n"
                   (:label :print)
                   (mov :rsi #x780040)
                   (mov :byte (@ :rsi) 10)
                   (mov :ecx 10)
                   (:label :digit)
                   (xor :edx :edx)
                   (div :rcx)
                   (add :edx 48)
                   (sub :rsi 1)
                   (mov (@ :rsi) :dl)
                   (test :rax :rax)
                   (jne :digit)
                   (mov :rcx 16)
                   (:label :label-copy)
                   (sub :rsi 1)
                   (sub :rcx 1)
                   (mov :dl (@ (+ :r14 :rcx)))
                   (mov (@ :rsi) :dl)
                   (test :rcx :rcx)
                   (jne :label-copy)
                   (mov :edx #x780041)
                   (sub :rdx :rsi)
                   (mov :edi 1)
                   (mov :eax 1)
                   (:data :byte #x0F #x05)
                   (ret))
                 :origin #x401000 :enforce-pic nil))
          (labels (map '(vector (unsigned-byte 8)) #'char-code
                       (format nil "~16A~16A" (format nil "~%CALL-CYCLES ") (format nil "~%ROUND-CYCLES ")))))
      (djos-elf-image:elf-executable
       (list (djos-elf-image:elf-segment #x401000 code)
             (djos-elf-image:elf-segment #x500000 labels :flags 4)
             (djos-elf-image:elf-segment #x600000 #() :memory-size (* 128 4096) :flags 6)
             (djos-elf-image:elf-segment #x780000 #() :memory-size 4096 :flags 6))
       #x401000))))

(test system-call-cost
  "A getpid round trip costs under *SYSTEM-CALL-CYCLES* cycles (D90, STRATEGY.md M11 step 9), under
-cpu max and under QEMU's default CPU model; both are reported, with whether CPUID offers PCID and
CR4.PCIDE is on.  Where it is, the kernel's CR3 keeps the TLB on entry and a process's PCID keeps
it on exit, so the rounds of a call and 128 page writes no longer miss on every page."
  (flet ((measure (cpu)
           "Boot the cost probe on CPU or the default model and return PCID and cycle readings."
           (let ((output (boot-split
                          `((in-package "DJOS-CL-USER")
                            (djos-system::load-warm-modules :verbose nil)
                            (djos-system::write-file-bytes
                             "/bin/cost" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/cost")))
                            (format t "~&PCID ~S ~S~%" (logbitp 17 (djos-system::%cpuid 1 0 2)) (logbitp 17 (djos-system::%cr4)))
                            (format t "~&COST-STATUS ~S~%" (djos-system::run-program "/bin/cost")))
                          :extra-files (list (cons "/extra/cost" (cost-elf)))
                          :qemu-arguments (and cpu (list "-cpu" cpu)) :timeout 300)))
             (is (search "COST-STATUS 0" output) "~A" (subseq output (max 0 (- (length output) 2000))))
             (let ((pcid (search "PCID " output)))
               (list :pcid (and pcid (subseq output (+ pcid 5) (position #\Newline output :start pcid)))
                     :call (output-number "CALL-CYCLES" output)
                     :round (output-number "ROUND-CYCLES" output))))))
    (let ((max (measure "max")) (default (measure nil)))
      (format t "~&; system calls, -cpu max: ~S~%; system calls, default model: ~S~%" max default)
      (dolist (measured (list max default))
        (is (and (numberp (getf measured :call)) (< (getf measured :call) *system-call-cycles*))
            "a getpid round trip took ~S cycles, not under ~D" (getf measured :call) *system-call-cycles*)
        ;; where CPUID offers PCID the kernel turns it on
        (is (member (getf measured :pcid) '("NIL NIL" "T T") :test #'equal)
            "PCID offered, but CR4.PCIDE ~S" (getf measured :pcid))))))

;;; ---- frames above 4 GiB (D90, STRATEGY.md M11 step 9)

(test canonical-heap
  "Exercise first touch and copying past the 32-bit offset boundary with a low DMA pool."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *high-data* (make-array 8388608 :element-type '(unsigned-byte 8) :initial-element 93))
             (djos-system::%gc 3)
             (let ((code (djos-system::%code-allocate 16))
                   (dma (djos-system::%dma-allocate 4096))
                   (address (djos-system::%lap ((:rax *high-data*)) (:rax :raw) (and :rax -16))))
               (format t "~&HIGH-HEAP ~S ~S ~S ~S ~S ~D ~D~%"
                       (<= #.djos-constants:+immobile-space-start+ code
                           #.(1- (+ djos-constants:+immobile-space-start+ djos-constants:+immobile-space-size+)))
                       (< 0 dma #x100000000)
                       (> address #.(+ djos-constants:+dynamic-space-start+ #x100000000))
                       (>= (djos-system::%word #.(djos-constants:static-address :heap-physical)) #x100000000)
                       (plusp (djos-system::%word #.(djos-constants:static-address :heap-faults)))
                       (aref *high-data* 8388607) (djos-system::gc-verify))))
           :memory 16384 :qemu-arguments '("-smp" "2"))))
    (is (search "HIGH-HEAP T T T T T 93 0" output) "~A" (subseq output (max 0 (- (length output) 900))))))

(test high-frames
  "With 3 GiB, of which QEMU's q35 puts 1 GiB above 4 GiB, the UEFI stage records that region and
identity-maps it, and the frame pool takes its chunks from it first (D90, STRATEGY.md M11 step 9):
an address space's pages are frames above 4 GiB that Lisp reads and writes through their identity
addresses; busybox sh forks and pipes on such frames; and the pool ends where it began."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (let ((bytes (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/busybox"))))
                     (dolist (name '("sh" "cat" "wc" "tr"))
                       (djos-system::write-file-bytes (format nil "/bin/~A" name) bytes)))
                   (let ((count (djos-system::interrupt-field 336)) (regions '()))
                     (dotimes (k count)
                       (push (list (djos-system::interrupt-field (+ 344 (* 32 k)))
                                   (djos-system::interrupt-field (+ 352 (* 32 k))))
                             regions))
                     (format t "~&HIGH-REGIONS ~D ~S~%" count (reverse regions)))
                   (defparameter *frames-before* (- (djos-system::pool-frames-used) (djos-system::page-cache-frames)))
                   (let* ((space (djos-system::address-space-create))
                          (frames (let ((l '()))
                                    (dotimes (k 600 (nreverse l))
                                      (push (djos-system::%user-map space (* (+ 16 k) 4096)) l)))))
                     ;; every frame its own page: written through its identity address, read back
                     (dolist (frame frames) (djos-system::%mem-set32 (+ frame 8) (logand frame #xFFFFFFF)))
                     (format t "~&HIGH-PAGES ~D ~D ~S~%"
                             (count-if (lambda (frame) (>= frame #x100000000)) frames)
                             (length frames)
                             (every (lambda (frame) (= (djos-system::%mem-ref32 (+ frame 8)) (logand frame #xFFFFFFF)))
                                    frames))
                     (djos-system::%address-space-free space))
                   (let* ((status nil)
                          (text (with-output-to-string (s)
                                  (setq status (djos-system::run-program
                                                "/bin/sh" :arguments '("-c" "echo one two | wc -w; x=$(echo high | tr a-z A-Z); echo $x")
                                                          :output s :error-output s)))))
                     (format t "~&HIGH-SH ~S ~S~%" status text))
                   (sleep 1/2)
                   (format t "~&HIGH-FRAMES ~D ~D~%" *frames-before* (- (djos-system::pool-frames-used) (djos-system::page-cache-frames))))
                 :extra-files (list (cons "/extra/busybox" (busybox-octets)))
                 :memory 3072 :timeout 600)))
    (let ((regions (search "HIGH-REGIONS " output)))
      (is (and regions (plusp (output-number "HIGH-REGIONS" output)))
          "no region above 4 GiB recorded: ~A" (subseq output (max 0 (- (length output) 1500))))
      (when regions (format t "~&; ~A~%" (subseq output regions (position #\Newline output :start regions)))))
    (is (search "HIGH-PAGES 600 600 T" output) "pages not above 4 GiB, or not read back: ~A"
        (let ((p (search "HIGH-PAGES" output))) (and p (subseq output p (position #\Newline output :start p)))))
    (is (search (format nil "HIGH-SH 0 ~S" (format nil "2~%HIGH~%")) output)
        "busybox sh: ~A" (let ((p (search "HIGH-SH" output))) (and p (subseq output p (min (length output) (+ p 200))))))
    (let* ((p (search "HIGH-FRAMES " output))
           (numbers (and p (with-input-from-string (in output :start (+ p 12)) (list (read in) (read in))))))
      (is (and numbers (= (first numbers) (second numbers))) "the frame pool: ~S before and after" numbers))))

(defun lifetime-elf ()
  "A static executable whose argv[1]'s first letter picks what it does.  o: maps 64 KiB anonymous,
writes each page (faults that fill them), unmaps the second half, grows its brk heap by 64 KiB and
writes both ends, makes its first mmap page read-only and reads it, exits 0.  w and u: the same,
then writes the read-only page (w) or the unmapped half (u).  s: loads from address #x10.  i:
UD2.  d: divides by zero.  f: loops forever."
  (flet ((sys (n)
           "Emit a Linux system call numbered N with arguments already in registers."
           `((mov :eax ,n) (:data :byte #x0F #x05)))
         (exit (n)
           "Emit exit_group with status N to report the selected lifetime probe's result."
           `((mov :edi ,n) (mov :eax 231) (:data :byte #x0F #x05))))
    (let ((code (lap:assemble
                 `((mov :rax (@ (+ :rsp 16)))
                   (mov :rax (@ :rax))
                   (and :eax 255)
                   (mov :r14 :rax)
                   (cmp :eax ,(char-code #\s)) (je :segv)
                   (cmp :eax ,(char-code #\i)) (je :ill)
                   (cmp :eax ,(char-code #\d)) (je :fpe)
                   (cmp :eax ,(char-code #\f)) (je :forever)
                   ;; mmap(0, 65536, PROT_READ|PROT_WRITE, MAP_PRIVATE|MAP_ANONYMOUS, -1, 0)
                   (xor :edi :edi) (mov :esi 65536) (mov :edx 3) (mov :r10d #x22) (mov :r8 -1) (xor :r9d :r9d)
                   ,@(sys 9)
                   (cmp :rax 0) (jl :bad)
                   (mov :r12 :rax)
                   (xor :ecx :ecx)
                   (:label :touch)
                   (mov :byte (@ (+ :r12 :rcx)) 1)
                   (add :rcx 4096)
                   (cmp :rcx 65536)
                   (jb :touch)
                   ;; munmap(the second half)
                   (lea :rdi (@ (+ :r12 32768))) (mov :esi 32768)
                   ,@(sys 11)
                   (test :rax :rax) (jne :bad)
                   ;; brk(0), brk(+64 KiB), and both ends of the new heap
                   (xor :edi :edi)
                   ,@(sys 12)
                   (mov :r13 :rax)
                   (lea :rdi (@ (+ :r13 65536)))
                   ,@(sys 12)
                   (lea :rcx (@ (+ :r13 65536)))
                   (cmp :rax :rcx) (jne :bad)
                   (mov :byte (@ :r13) 1)
                   (mov :byte (@ (+ :r13 65535)) 1)
                   ;; mprotect(the first page, 4096, PROT_READ), then a read of it
                   (mov :rdi :r12) (mov :esi 4096) (mov :edx 1)
                   ,@(sys 10)
                   (test :rax :rax) (jne :bad)
                   (cmp :byte (@ :r12) 1) (jne :bad)
                   (cmp :r14d ,(char-code #\w)) (jne :not-w)
                   (mov :byte (@ :r12) 2)
                   (:label :not-w)
                   (cmp :r14d ,(char-code #\u)) (jne :not-u)
                   (mov :byte (@ (+ :r12 40000)) 2)
                   (:label :not-u)
                   ,@(exit 0)
                   (:label :bad)
                   ,@(exit 3)
                   (:label :segv)
                   (mov :rax (@ #x10))
                   ,@(exit 4)
                   (:label :ill)
                   (:data :byte #x0F #x0B)       ; ud2
                   ,@(exit 4)
                   (:label :fpe)
                   (xor :edx :edx)
                   (xor :eax :eax)
                   (xor :ecx :ecx)
                   (div :rcx)
                   ,@(exit 4)
                   (:label :forever)
                   (jmp :forever))
                 :origin #x401000 :enforce-pic nil)))
      (djos-elf-image:elf-executable (list (djos-elf-image:elf-segment #x401000 code)) #x401000))))

(defparameter *lifetime-modes*
  '(("o" 0 nil) ("s" nil 11) ("i" nil 4) ("d" nil 8) ("w" nil 11) ("u" nil 11))
  "Each mode of LIFETIME-ELF with the exit status and signal it ends with.")

(test process-lifetime
  "1,000 short-lived programs one after another (D86, STRATEGY.md M11 step 5): demand-filled mmap
and brk memory, munmap and mprotect; a #PF, #UD, #DE, a write to a read-only page and one to an
unmapped page each end their program with SIGSEGV, SIGILL or SIGFPE; a program looping in ring 3 is
ended by PROCESS-KILL.  Afterwards the frame pool holds exactly as many frames in use as before."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/life" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/life")))
                   ;; one run first, so that whatever a first run sets up once is counted before
                   (djos-system::run-program "/bin/life" :arguments '("o"))
                   (let ((before (djos-system::pool-frames-used)) (wrong '()) (counts (make-hash-table :test 'equal))
                         (start (get-internal-real-time)))
                     (dotimes (i 1000)
                       (destructuring-bind (mode code signal) (nth (mod i 6) ',*lifetime-modes*)
                         (multiple-value-bind (c s) (djos-system::run-program "/bin/life" :arguments (list mode))
                           (incf (gethash mode counts 0))
                           (unless (and (eql c code) (eql s signal))
                             (push (list i mode c s) wrong)))))
                     (format t "~&LIFE-WRONG ~S~%" (subseq (reverse wrong) 0 (min 5 (length wrong))))
                     (format t "~&LIFE-SECONDS ~,1F~%" (/ (- (get-internal-real-time) start) internal-time-units-per-second))
                     (let ((p (djos-system::run-program "/bin/life" :arguments '("f") :wait nil)))
                       (sleep 1/5)
                       (format t "~&LIFE-RUNNING ~S ~S~%" (djos-system::process-status p)
                               (> (djos-system::pool-frames-used) before))
                       (djos-system::process-kill p)
                       (djos-system::process-wait p)
                       (format t "~&LIFE-KILLED ~S ~S~%" (djos-system::process-status p) (djos-system::process/signal p)))
                     (format t "~&LIFE-FRAMES ~D ~D~%" before (djos-system::pool-frames-used))))
                 :extra-files (list (cons "/extra/life" (lifetime-elf)))
                 :qemu-arguments '("-smp" "2" "-cpu" "max") :timeout 900)))
    (flet ((tail ()
             "Return up to 3000 trailing characters of the process lifetime log for diagnostics."
             (subseq output (max 0 (- (length output) 3000)))))
      (is (search "LIFE-WRONG NIL" output) "~A" (tail))
      ;; a running program holds frames, so the count of frames in use moves
      (is (search "LIFE-RUNNING :RUNNING T" output) "~A" (tail))
      (is (search "LIFE-KILLED :SIGNALED 9" output) "~A" (tail))
      (let ((frames (search "LIFE-FRAMES " output)))
        (is (integerp frames) "~A" (tail))
        (when frames
          (with-input-from-string (in output :start (+ frames 12))
            (let ((before (read in)) (after (read in)))
              (is (eql before after) "frames in use ~S before, ~S after" before after)))))
      (dolist (key '("LIFE-SECONDS " "LIFE-FRAMES "))
        (let ((p (search key output)))
          (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p)))))))))

;;; addresses outside ring 3's half (D191)

(defparameter *kernel-range-calls*
  '(("munmap of the entry area" 22 11 -512 4096)
    ("munmap past the half" 22 11 #x7FFFFFFFF000 8192)
    ("munmap of 2^62 bytes" 22 11 #x10000000 #x4000000000000000)
    ("madvise of the entry area" 22 28 -512 4096 4)
    ("mmap of the entry area" 22 9 -512 4096 3 #x32 -1 0)
    ("mprotect of the entry area" 12 10 -512 4096 1)
    ("mprotect of -4096 bytes" 12 10 #x401000 -4096 1)
    ("mprotect of nothing" 0 10 #x401000 0 1)
    ("arch_prctl of 2^63" 1 158 #x1002 :top)
    ("arch_prctl of the entry area" 1 158 #x1002 -512)
    ("clone with TLS at 2^63" 1 56 #x3D0F00 #x500000 0 0 :top)
    ("munmap of a hole" 0 11 #x10000000 4096)
    ("mmap" 0 9 #x10000000 4096 3 #x32 -1 0))
  "System calls: what, the errno expected (0 for success), the number and the arguments: -512 stands for
the entry area's address, -512 GiB, and :TOP for 2^63, which is not canonical.")

(defun kernel-range-elf ()
  "A static executable that does what argv[1]'s first letter says: a, b, ... one of *KERNEL-RANGE-CALLS*, its
exit status the errno; S: UD2 with a SIGILL handler at 2^63; R: a getpid with RSP there, exit 0 after it;
F: loops forever."
  (flet ((sys (n) `((mov :eax ,n) (:data :byte #x0F #x05)))
         (constant (register value)
           (case value
             (-512 `((mov ,register -1) (shl ,register 39)))
             (:top `((mov ,register 1) (shl ,register 63)))
             (t `((mov ,register ,value)))))
         (label (k) (intern (format nil "CALL-~D" k) "KEYWORD")))
    (let ((code (lap:assemble
                 `((mov :rax (@ (+ :rsp 16)))
                   (mov :rax (@ :rax))
                   (and :eax 255)
                   ,@(mapcan (lambda (k) (list `(cmp :eax ,(+ k (char-code #\a))) `(je ,(label k))))
                             (integer-range 0 (length *kernel-range-calls*)))
                   (cmp :eax ,(char-code #\S)) (je :signal)
                   (cmp :eax ,(char-code #\R)) (je :stack)
                   (:label :forever) (jmp :forever)
                   ,@(apply #'append
                            (mapcar (lambda (call k)
                                      (destructuring-bind (number . arguments) (cddr call)
                                        `((:label ,(label k))
                                          ,@(apply #'append (mapcar (lambda (value register) (constant register value))
                                                                    arguments '(:rdi :rsi :rdx :r10 :r8 :r9)))
                                          ,@(sys number)
                                          (jmp :done))))
                                    *kernel-range-calls*
                                    (integer-range 0 (length *kernel-range-calls*))))
                   (:label :done)            ; an address is success too
                   (xor :edi :edi)
                   (cmp :rax 0) (jge :exit)
                   (sub :rdi :rax)
                   (:label :exit)
                   ,@(sys 231)
                   (:label :signal)
                   (sub :rsp 64)
                   ,@(constant :rax :top)
                   (mov (@ :rsp) :rax) (mov :qword (@ (+ :rsp 8)) #x4000000)
                   (mov (@ (+ :rsp 16)) :rax) (mov :qword (@ (+ :rsp 24)) 0)
                   (mov :edi 4) (mov :rsi :rsp) (xor :edx :edx) (mov :r10d 8)
                   ,@(sys 13)
                   (:data :byte #x0F #x0B)
                   (:label :stack)
                   ,@(constant :rsp :top)
                   ,@(sys 39)
                   (xor :edi :edi)
                   (jmp :exit))
                 :origin #x401000 :enforce-pic nil)))
      (djos-elf-image:elf-executable (list (djos-elf-image:elf-segment #x401000 code)) #x401000))))

(defun bad-entry-elf ()
  "An executable whose entry point is 2^63."
  (djos-elf-image:elf-executable (list (djos-elf-image:elf-segment #x401000 (lap:assemble '((:data :byte #x0F #x0B)) :origin #x401000)))
                                 (ash 1 63)))

(test ring3-kernel-range
  "Addresses outside ring 3's half, the kernel's or not canonical, cost a program an errno or its life and
never the system (D191): in system calls, where a signal handler, the program's entry, its stack or its FS
base should be, in brk near the half's end, and in Win32's VirtualAlloc, VirtualFree and VirtualProtect.  The
kernel's own functions refuse them too."
  (let ((output
          (boot-split
           `((in-package "DJOS-CL-USER")
             (djos-system::load-warm-modules :verbose nil)
             (dolist (name '("range" "entry"))
               (djos-system::write-file-bytes
                (concatenate 'string "/bin/" name)
                (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes (concatenate 'string "/extra/" name)))))
             (defun range (mode)
               (multiple-value-list (djos-system::run-program "/bin/range" :arguments (list (string mode)))))
             (format t "~&RK-START ~S~%" (range #\m))   ; a program that asks for nothing wrong
             (let ((before (djos-system::pool-frames-used)))
               (dotimes (k ,(length *kernel-range-calls*))
                 (format t "~&RK-~D ~S~%" k (range (code-char (+ k 97)))))
               (format t "~&RK-SIGNAL ~S~%" (range #\S))
               (format t "~&RK-STACK ~S~%" (range #\R))
               (format t "~&RK-ENTRY ~S~%" (multiple-value-list (djos-system::run-program "/bin/entry")))
               ;; what no system call lets through: the FS base itself, at the next return to ring 3
               (let ((p (djos-system::run-program "/bin/range" :arguments '("F") :wait nil)))
                 (sleep 1/10)
                 (djos-system::%frame-set (djos-system::process-task/block (first (djos-system::process/tasks p)))
                                          ,(djos-constants:thread-offset :fs-base) (ash 1 63))
                 (djos-system::process-wait p)
                 (format t "~&RK-FS ~S~%" (djos-system::process/signal p)))
               (format t "~&RK-FRAMES ~D~%" (- (djos-system::pool-frames-used) before)))
             (let* ((space (djos-system::address-space-create)) (top (- (ash 1 47) 4096)) (entry (- (ash 1 39))))
               (flet ((refused (function &rest arguments)
                        (handler-case (progn (apply function arguments) nil) (error () t))))
                 (format t "~&RK-FUNCTIONS ~S~%"
                         (list (refused #'djos-system::%user-unmap space entry 1)
                               (refused #'djos-system::%user-unmap space top 2)
                               (refused #'djos-system::%user-unmap space 0 -1)
                               (refused #'djos-system::%user-protect space entry 1 0)
                               (djos-system::%user-query space entry)
                               (djos-system::%user-unshare space entry)
                               (djos-system::%user-unmap space top 1))))
               ;; brk: the heap starts two pages below the end of the half
               (let ((p (djos-system::make-process space "x" nil nil nil)))
                 (setf (djos-system::process/break-start p) (- top 4096) (djos-system::process/break p) (- top 4096))
                 (format t "~&RK-BRK ~S~%"
                         (mapcar (lambda (a) (- (djos-system::sys-brk p a) top)) (list (+ top 4096) (+ top 4097) (- top 4096)))))
               ;; Win32's calls, as their program's Lisp thread does them
               (let* ((p (djos-system::make-process space "w" nil nil nil))
                      (djos-system::*w-process* p) (djos-system::*w* (djos-system::make-win32 "/" "/" '() '()))
                      (djos-system::*w-thread* (djos-system::make-w-thread 0)))
                 (flet ((call (function &rest arguments)
                          (setf (djos-system::w-thread/last-error djos-system::*w-thread*) 0)
                          (let* ((djos-system::*w-args* arguments) (value (funcall function)))
                            (list value (djos-system::w-thread/last-error djos-system::*w-thread*)))))
                   (setf (djos-system::process/map-next p) #x20000000)
                   (format t "~&RK-WIN ~S~%"
                           (list (call 'djos-system::w-virtual-alloc entry 4096 #x3000 4)
                                 (call 'djos-system::w-virtual-alloc top 8192 #x3000 4)
                                 (call 'djos-system::w-virtual-alloc 0 -4096 #x3000 4)
                                 (call 'djos-system::w-virtual-free entry 4096 #x4000)
                                 (call 'djos-system::w-virtual-free top 8192 #x4000)
                                 (call 'djos-system::w-virtual-protect entry 4096 2 0)
                                 (call 'djos-system::w-virtual-protect top 8192 2 0)))
                   (format t "~&RK-WIN-GOOD ~S~%"
                           (list (call 'djos-system::w-virtual-alloc 0 8192 #x3000 4)
                                 (call 'djos-system::w-virtual-protect #x20000000 4096 2 0)
                                 (call 'djos-system::w-virtual-free #x20000000 4096 #x4000)
                                 (call 'djos-system::w-virtual-free #x20000000 0 #x8000)))))
               (djos-system::%address-space-free space))
             (format t "~&RK-END~%"))
           :extra-files (list (cons "/extra/range" (kernel-range-elf)) (cons "/extra/entry" (bad-entry-elf)))
           :expect "RK-END" :qemu-arguments '("-smp" "2") :timeout 120)))
    (flet ((line? (control &rest arguments)
             (let ((line (apply #'format nil control arguments)))
               (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))))
      (line? "RK-START (0 NIL)")
      (mapc (lambda (call k) (line? "RK-~D (~D NIL)" k (second call)))
            *kernel-range-calls*
            (integer-range 0 (length *kernel-range-calls*)))
      (line? "RK-SIGNAL (NIL 11)")
      (line? "RK-STACK (0 NIL)")
      (line? "RK-ENTRY (NIL 11)")
      (line? "RK-FS 11")
      (line? "RK-FRAMES 0")
      (line? "RK-FUNCTIONS (T T T T 0 0 0)")
      (line? "RK-BRK (4096 4096 -4096)")
      (line? "RK-WIN ((0 487) (0 487) (0 87) (0 487) (0 487) (0 487) (0 487))")
      (line? "RK-WIN-GOOD ((~D 0) (1 0) (1 0) (1 0))" #x20000000)
      (line? "RK-END"))))

(test process-exit-lock
  "While a finished program's memory, 128 MiB of pages, goes back to the pool, another thread's look for its process,
which every system call does, never waits for a third of that time (D192; the best of six rounds).  Two threads that
wait for the same process both return only when the memory is back."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (defvar *phase* (list nil)) (defvar *longest* (list 0)) (defvar *turns* (list 0))
                   (defun program (pages)
                     (let ((space (djos-system::address-space-create)))
                       (dotimes (i pages) (djos-system::%user-map space (+ #x10000000 (* i 4096))))
                       (djos-system::make-process space "x" nil nil nil)))
                   (let* ((before (djos-system::pool-frames-used)) (waits '()) (times '())
                          (prober (djos-system::make-thread
                                   (lambda ()
                                     (do () ((eq (car *phase*) :stop))
                                       (let ((counted (eq (car *phase*) :on)) (start (djos-system::read-tsc)))
                                         (djos-system::task-of-thread nil)
                                         (when counted
                                           (setf (car *longest*) (max (car *longest*) (- (djos-system::read-tsc) start)))))
                                       (setf (car *turns*) (+ 1 (car *turns*))))))))
                     (dotimes (round 6)
                       (let ((p (program 32768)))
                         (setf (car *longest*) 0 (car *phase*) :on)
                         (let ((turns (car *turns*))) (do () ((> (car *turns*) (+ turns 1)))))
                         (let ((start (djos-system::read-tsc)))
                           (djos-system::process-wait p)
                           (push (- (djos-system::read-tsc) start) times))
                         (let ((turns (car *turns*))) (do () ((> (car *turns*) (+ turns 1)))))
                         (setf (car *phase*) nil)
                         (push (car *longest*) waits)))
                     (setf (car *phase*) :stop)
                     (djos-system::join-thread prober)
                     (format t "~&PX-PERCENT ~D~%" (floor (* 100 (fold-left #'min (first waits) (rest waits))) (fold-left #'min (first times) (rest times))))
                     (let ((early 0))
                       (dotimes (round 10)
                         (let* ((p (program 8192))
                                (threads (mapcar (lambda (k)
                                                   (declare (ignore k))
                                                   (djos-system::make-thread
                                                    (lambda () (djos-system::process-wait p) (- (djos-system::pool-frames-used) before))))
                                                 '(1 2))))
                           (dolist (thread threads) (unless (eql 0 (djos-system::join-thread thread)) (incf early)))))
                       (format t "~&PX-EARLY ~D~%PX-FRAMES ~D~%" early (- (djos-system::pool-frames-used) before)))))
                 :timeout 100 :expect "PX-FRAMES" :memory 2048 :qemu-arguments '("-smp" "3"))))
    (format t "~&; longest wait ~A% of the time~%" (output-number "PX-PERCENT" output))
    (is (< (or (output-number "PX-PERCENT" output) 100) 33) "~A" (subseq output (max 0 (- (length output) 1500))))
    (dolist (line '("PX-EARLY 0" "PX-FRAMES 0")) (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 1500)))))))

;;; long operations on ring 3's memory (D191)

(test copy-on-write-second-fault
  "Of two threads that write the same copy-on-write page, the second finds it writable already: its fault is
resolved, not a SIGSEGV, and a system call that writes there does not fail (D191).  A page the program may not
write still is refused."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (let* ((space (djos-system::address-space-create)) (p (djos-system::make-process space "x" nil nil nil)))
                     (setf (djos-system::process/maps p) (list (djos-system::make-vma #x10000000 #x10002000 3)
                                                               (djos-system::make-vma #x10002000 #x10003000 1)))
                     (dotimes (k 3) (djos-system::%user-map space (+ #x10000000 (* k 4096))))
                     (djos-system::%user-protect space #x10002000 1 1)
                     (let ((copy (djos-system::%address-space-fork space)) (djos-system::*demand-process* p))
                       (flet ((fault (page) (djos-system::fill-faulted-page p 14 7 page)))
                         (format t "~&CW-FAULTS ~S~%" (list (fault #x10000000) (fault #x10000000) (fault #x10002000) (fault #x10003000))))
                       (format t "~&CW-FILLS ~S~%" (list (djos-system::user-fill #x10001000 4096 t) (djos-system::user-fill #x10001000 4096 t)
                                                         (djos-system::user-fill #x10001000 8192 t) (djos-system::user-fill #x10000000 12288 nil)))
                       (djos-system::%address-space-free copy)
                       (djos-system::%address-space-free space)))
                   (format t "~&CW-FRAMES ~D~%" (djos-system::pool-frames-used)))
                 :timeout 120 :expect "CW-FRAMES 0")))
    (dolist (line '("CW-FAULTS (T T NIL NIL)" "CW-FILLS (T T NIL T)" "CW-FRAMES 0"))
      (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 2000)))))))

(defparameter *user-memory-forms*
  '((in-package "DJOS-CL-USER")
    (defvar *phase* (list nil))
    (defvar *longest* (list 0))
    (defvar *turns* (list 0))
    (defun space-of (pages apart)
      (let ((space (djos-system::address-space-create)))
        (dotimes (i pages space) (djos-system::%user-map space (+ #x10000000 (* i apart))))))
    ;; the shortest of the longest waits for the lock on another CPU, in percent of the operation's shortest time
    (defun wait-percent (name make operate finish &optional (rounds 8))
      (let ((waits '()) (times '()))
        (dotimes (round rounds)
          (let ((space (funcall make)))
            (setf (car *longest*) 0 (car *phase*) :on)
            ;; only waits begun from here on count
            (let ((turns (car *turns*))) (do () ((> (car *turns*) (+ turns 1)))))
            (let ((start (djos-system::read-tsc)))
              (funcall operate space)
              (push (- (djos-system::read-tsc) start) times))
            ;; the prober may only now come out of its longest wait: let it note that
            (let ((turns (car *turns*))) (do () ((> (car *turns*) (+ turns 1)))))
            (setf (car *phase*) nil)
            (push (car *longest*) waits)
            (funcall finish space)))
        (format t "~&UM-~A ~D~%" name (floor (* 100 (fold-left #'min (first waits) (rest waits))) (fold-left #'min (first times) (rest times))))))
    (let* ((octets (djos-system::%octet-data (make-array 16777216 :element-type '(unsigned-byte 8)))) (copy 0)
           (before (djos-system::pool-frames-used))
           (dense (lambda () (space-of 4096 4096)))
           (free #'djos-system::%address-space-free)
           (prober (djos-system::make-thread
                    (lambda ()
                      (do () ((eq (car *phase*) :stop))
                        (let ((counted (eq (car *phase*) :on)) (start (djos-system::read-tsc)))
                          (djos-system::%kernel-lock)
                          (djos-system::%kernel-unlock)
                          (when counted
                            (setf (car *longest*) (max (car *longest*) (- (djos-system::read-tsc) start)))))
                        (incf (car *turns*)))))))
      (wait-percent "SPARSE" (lambda () (space-of 128 2097152))
                    (lambda (s) (djos-system::%user-unmap s #x10000000 (* 128 512))) free
                    64)             ; so short that one interruption of a CPU spoils a round: 8 rounds failed 1 run in 20
      (wait-percent "UNMAP" dense (lambda (s) (djos-system::%user-unmap s #x10000000 4096)) free)
      (wait-percent "PROTECT" dense (lambda (s) (djos-system::%user-protect s #x10000000 4096 1)) free)
      (wait-percent "FORK" dense (lambda (s) (setq copy (djos-system::%address-space-fork s)))
                    (lambda (s) (funcall free copy) (funcall free s)))
      (wait-percent "FREE" dense free #'identity)
      (wait-percent "COPY" dense (lambda (s) (djos-system::%user-copy-in octets s #x10000000 16777216)) free)
      (setf (car *phase*) :stop)
      (djos-system::join-thread prober)
      (format t "~&UM-FRAMES ~D~%" (- (djos-system::pool-frames-used) before))))
  "The program of the tests that changing a program's memory leaves the kernel lock free between steps.")

(test user-memory-steps
  "Unmapping, protecting, forking, freeing and copying a program's memory leaves the kernel lock free between
page tables (D191): meanwhile another CPU never waits for it for a third of the operation's time, 16 MiB of
pages, nor for a tenth where each of 128 tables has one page (the best of eight rounds, there of 64, as the
hypervisor may stop either CPU)."
  (let ((output (boot-split *user-memory-forms* :timeout 120 :expect "UM-FRAMES 0" :memory 2048 :qemu-arguments '("-smp" "3"))))
    (mapc (lambda (name most)
            (let ((percent (output-number (format nil "UM-~A" name) output)))
              (format t "~&; ~A: longest wait ~A% of the time~%" name percent)
              (is (< (or percent 100) most) "~A ~A%: ~A" name percent (subseq output (max 0 (- (length output) 1500))))))
          '("SPARSE" "UNMAP" "PROTECT" "FORK" "FREE" "COPY")
          '(10 33 33 33 33 33))
    (is (search "UM-FRAMES 0" output))))

(test user-memory-smp
  "Four threads on four CPUs map, fill, fork, unshare, unmap and free address spaces of 1,300 pages with holes
between, from one frame pool, while a fifth collects (D191): every page has the bytes it should in parent and
child, and every frame comes back."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defun page-at (i) (+ #x10000000 (* i 4096) (* (floor i 100) 2097152)))
             (defun put (space i n)
               (let ((b (make-array 4 :element-type '(unsigned-byte 8))))
                 (dotimes (k 4) (setf (aref b k) (ldb (byte 8 (* 8 k)) n)))
                 (djos-system::%user-copy-out (djos-system::%octet-data b) space (page-at i) 4)))
             (defun get-back (space i)
               (let ((b (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)) (n 0))
                 (and (= 4 (djos-system::%user-copy-in (djos-system::%octet-data b) space (page-at i) 4))
                      (dotimes (k 4 n) (incf n (ash (aref b k) (* 8 k)))))))
             (defun work (id)
               (let ((bad 0) (n 1300))
                 (flet ((check (true) (unless true (incf bad))))
                   (dotimes (round 10 bad)
                     (let ((space (djos-system::address-space-create)))
                       (dotimes (i n) (djos-system::%user-map space (page-at i)) (put space i (+ (* id 1000000) i)))
                       (let ((child (djos-system::%address-space-fork space)))
                         (dotimes (i n)
                           (when (= 0 (mod i 3))
                             (check (eql 0 (put space i 1)))      ; copy-on-write: refused
                             (check (eql 1 (djos-system::%user-unshare space (page-at i))))
                             (put space i (+ 50000000 i))))
                         (dotimes (i n)
                           (check (eql (get-back child i) (+ (* id 1000000) i)))
                           (check (eql (get-back space i) (+ (if (= 0 (mod i 3)) 50000000 (* id 1000000)) i))))
                         (check (eql 650 (djos-system::%user-unmap child #x10000000 (floor (- (page-at 650) #x10000000) 4096))))
                         (dotimes (i n) (check (eq (null (get-back child i)) (< i 650))))
                         ;; the last page outlives the other address space, whichever goes first
                         (let ((first (if (oddp round) space child)) (second (if (oddp round) child space)))
                           (djos-system::%address-space-free first)
                           (check (eql (get-back second 1298) (+ (* id 1000000) 1298)))
                           (djos-system::%address-space-free second))))))))
             (let* ((before (djos-system::pool-frames-used))
                    (threads (mapcar (lambda (id) (djos-system::make-thread (lambda () (work id)))) '(1 2 3 4)))
                    (collector (djos-system::make-thread (lambda () (dotimes (i 60 0) (djos-system::%gc 0) (sleep 1/100))))))
               (format t "~&US-BAD ~S~%" (mapcar (lambda (th) (djos-system::join-thread th :default :failed)) (cons collector threads)))
               (format t "~&US-FRAMES ~D VERIFY ~D~%" (- (djos-system::pool-frames-used) before) (djos-system::gc-verify))))
           :timeout 200 :expect "US-FRAMES" :memory 2048 :qemu-arguments '("-smp" "4"))))
    (dolist (line '("US-BAD (0 0 0 0 0)" "US-FRAMES 0 VERIFY 0"))
      (is (search line output) "~A: ~A" line (subseq output (max 0 (- (length output) 2000)))))))

;;; threads and signals (D87, STRATEGY.md M11 step 6)

(defun threads-elf ()
  "A static executable whose argv[1]'s first letter picks a test; it exits 0 when the test passes
(c: with the CPU mask's low byte), else with the number of the check that failed.  R15 holds a
1 MiB anonymous mapping throughout: 0 a counter, 8 the stack pointer a handler saw, 16 and 24
flags, 64-72 the clear-child-tid words of three threads, whose stacks end at #x40000, #x80000 and
#xC0000, from 256 scratch.
t: three threads clone'd with CLONE_CHILD_CLEARTID add 100,000 each to the counter with LOCK ADD;
   the first waits for each in FUTEX_WAIT on its tid word.
s: a SIGUSR1 handler on an alternate stack (SA_ONSTACK) runs for tgkill to itself and keeps R12-R14;
   a SIGSEGV handler moves the faulting RIP past a load from #x10; a thread spinning in ring 3
   without a system call is stopped by its SIGUSR1 handler; a blocked SIGUSR1 waits for the unblock.
e: a thread sleeps in epoll_wait on an eventfd until the first writes it, after a 30 ms nanosleep
   measured by CLOCK_MONOTONIC.
c: sched_getaffinity."
  (labels ((sys (n)
             "Emit Linux system call N, leaving setup of the argument registers to the caller."
             `((mov :eax ,n) (:data :byte #x0F #x05)))
           (exit (n)
             "Emit exit_group so status N ends the whole thread group."
             `((mov :edi ,n) (mov :eax 231) (:data :byte #x0F #x05)))
           (failure (n)
             "Return the one-element branch target list for numbered failure N."
             `(,(intern (format nil "FAIL-~D" n) "KEYWORD")))
           (clone (child stack tid)
             "Emit a clone that branches to CHILD with STACK and TID offsets relative to R15."
             `((mov :edi #x350F00)      ; VM FS FILES SIGHAND THREAD SYSVSEM PARENT_SETTID CHILD_CLEARTID
               (lea :rsi (@ (+ :r15 ,stack)))
               (lea :rdx (@ (+ :r15 ,tid)))
               (mov :r10 :rdx)
               (xor :r8d :r8d)
               ,@(sys 56)
               (test :rax :rax)
               (je ,child)
               (cmp :rax 0)
               (jl :fail-1)))
           (wait-tid (tid name)
             "Emit a futex wait until TID clears, using NAME to distinguish loop labels."
             (let ((again (intern (format nil "WAIT-~A" name) "KEYWORD"))
                   (done (intern (format nil "WAITED-~A" name) "KEYWORD")))
               `((:label ,again)
                 (mov :edx (@ (+ :r15 ,tid)))
                 (test :edx :edx)
                 (je ,done)
                 (lea :rdi (@ (+ :r15 ,tid)))
                 (xor :esi :esi)
                 (xor :r10d :r10d)
                 ,@(sys 202)
                 (jmp ,again)
                 (:label ,done))))
           (self-usr1 ()
             "Emit getpid, gettid and tgkill to deliver SIGUSR1 to the calling thread."
             `(,@(sys 39) (mov :rbx :rax) ,@(sys 186)
               (mov :rsi :rax) (mov :rdi :rbx) (mov :edx 10) ,@(sys 234)))
           (sleep-ms (ms)
             "Emit a nanosleep for MS milliseconds using the probe's shared timespec."
             `((mov :qword (@ (+ :r15 352)) 0)
               (mov :qword (@ (+ :r15 360)) ,(* ms 1000000))
               (lea :rdi (@ (+ :r15 352)))
               (xor :esi :esi)
               ,@(sys 35))))
    (let ((code
            (lap:assemble
             `((mov :rax (@ (+ :rsp 16)))
               (mov :rax (@ :rax))
               (and :eax 255)
               (mov :r14 :rax)
               (xor :edi :edi) (mov :esi #x100000) (mov :edx 3) (mov :r10d #x22) (mov :r8 -1) (xor :r9d :r9d)
               ,@(sys 9)
               (cmp :rax 0) (jl :fail-1)
               (mov :r15 :rax)
               (cmp :r14d ,(char-code #\t)) (je :threads)
               (cmp :r14d ,(char-code #\s)) (je :signals)
               (cmp :r14d ,(char-code #\e)) (je :events)
               (cmp :r14d ,(char-code #\c)) (je :cpus)
               (jmp :fail-1)
               ;; c
               (:label :cpus)
               (xor :edi :edi) (mov :esi 8) (lea :rdx (@ (+ :r15 416)))
               ,@(sys 204)
               (cmp :rax 8) (jne :fail-2)
               (mov :rdi (@ (+ :r15 416)))
               (and :edi 255)
               (mov :eax 231)
               (:data :byte #x0F #x05)
               ;; t
               (:label :threads)
               ,@(clone :thread-child #x40000 64)
               ,@(clone :thread-child #x80000 68)
               ,@(clone :thread-child #xC0000 72)
               ,@(wait-tid 64 "T1") ,@(wait-tid 68 "T2") ,@(wait-tid 72 "T3")
               (cmp :qword (@ :r15) 300000) (jne :fail-2)
               ,@(exit 0)
               (:label :thread-child)
               (mov :ecx 100000)
               (:label :thread-loop)
               (lock (add :qword (@ :r15) 1))
               (sub :ecx 1)
               (jne :thread-loop)
               (xor :edi :edi) ,@(sys 60)
               ;; s
               (:label :signals)
               (lea :rax (@ (+ :r15 #x10000))) (mov (@ (+ :r15 576)) :rax)
               (mov :qword (@ (+ :r15 584)) 0)
               (mov :qword (@ (+ :r15 592)) #x8000)
               (lea :rdi (@ (+ :r15 576))) (xor :esi :esi)
               ,@(sys 131)
               (test :rax :rax) (jne :fail-2)
               (lea :rax (@ :usr1)) (mov (@ (+ :r15 512)) :rax)
               (mov :qword (@ (+ :r15 520)) #x0C000004)   ; SA_SIGINFO SA_RESTORER SA_ONSTACK
               (lea :rax (@ :restorer)) (mov (@ (+ :r15 528)) :rax)
               (mov :qword (@ (+ :r15 536)) 0)
               (mov :edi 10) (lea :rsi (@ (+ :r15 512))) (xor :edx :edx) (mov :r10d 8)
               ,@(sys 13)
               (test :rax :rax) (jne :fail-2)
               (lea :rax (@ :segv)) (mov (@ (+ :r15 512)) :rax)
               (mov :qword (@ (+ :r15 520)) #x04000004)   ; SA_SIGINFO SA_RESTORER
               (mov :edi 11) (lea :rsi (@ (+ :r15 512))) (xor :edx :edx) (mov :r10d 8)
               ,@(sys 13)
               (test :rax :rax) (jne :fail-2)
               ;; 1: to itself, on the alternate stack, registers kept
               (mov :r12 #x1111) (mov :r13 #x2222) (mov :r14 #x3333)
               ,@(self-usr1)
               (cmp :qword (@ :r15) 1) (jne :fail-3)
               (cmp :r12 #x1111) (jne :fail-4)
               (cmp :r13 #x2222) (jne :fail-4)
               (cmp :r14 #x3333) (jne :fail-4)
               (mov :rax (@ (+ :r15 8)))
               (lea :rcx (@ (+ :r15 #x10000))) (cmp :rax :rcx) (jb :fail-5)
               (lea :rcx (@ (+ :r15 #x18000))) (cmp :rax :rcx) (jae :fail-5)
               ;; 2: a fault the handler steps over
               (mov :rax (@ #x10))
               (:label :after-fault)
               (cmp :qword (@ (+ :r15 16)) 1) (jne :fail-6)
               ;; 3: to a thread spinning in ring 3
               (mov :qword (@ (+ :r15 24)) 0)
               ,@(clone :spin-child #x40000 64)
               (mov :r12 :rax)
               ,@(sleep-ms 20)
               ,@(sys 39)
               (mov :rdi :rax) (mov :rsi :r12) (mov :edx 10)
               ,@(sys 234)
               (test :rax :rax) (jne :fail-7)
               ,@(wait-tid 64 "SPIN")
               (cmp :qword (@ :r15) 2) (jne :fail-7)
               ;; 4: blocked until unblocked
               (mov :qword (@ (+ :r15 608)) #x200)
               (xor :edi :edi) (lea :rsi (@ (+ :r15 608))) (xor :edx :edx) (mov :r10d 8)
               ,@(sys 14)
               ,@(self-usr1)
               (cmp :qword (@ :r15) 2) (jne :fail-8)
               (mov :edi 1) (lea :rsi (@ (+ :r15 608))) (xor :edx :edx) (mov :r10d 8)
               ,@(sys 14)
               (cmp :qword (@ :r15) 3) (jne :fail-9)
               ,@(exit 0)
               (:label :spin-child)
               (cmp :qword (@ (+ :r15 24)) 0)
               (je :spin-child)
               (xor :edi :edi) ,@(sys 60)
               (:label :usr1)
               (lock (add :qword (@ :r15) 1))
               (mov :qword (@ (+ :r15 24)) 1)
               (mov (@ (+ :r15 8)) :rsp)
               (ret)
               (:label :segv)
               (lea :rax (@ :after-fault))
               (mov (@ (+ :rdx 168)) :rax)      ; uc_mcontext's RIP
               (mov :qword (@ (+ :r15 16)) 1)
               (ret)
               (:label :restorer)
               ,@(sys 15)
               ;; e
               (:label :events)
               (xor :edi :edi) (xor :esi :esi)
               ,@(sys 290)
               (cmp :rax 0) (jl :fail-2)
               (mov :r12 :rax)
               (xor :edi :edi)
               ,@(sys 291)
               (cmp :rax 0) (jl :fail-2)
               (mov :r13 :rax)
               ;; Both poll variants: inaccessible, invalid and zero relative deadlines.
               (mov :qword (@ (+ :r15 416)) 0)
               ,@(apply #'append (mapcar
                  (lambda (spec)
                    (destructuring-bind ((op operand) nanos expected) spec
                      `((mov :qword (@ (+ :r15 424)) ,nanos)
                        (xor :edi :edi) (xor :esi :esi) (,op :rdx ,operand)
                        ,@(sys 271) (cmp :rax ,expected) (jne :fail-2)
                        (mov :rdi :r13) (lea :rsi (@ (+ :r15 320))) (mov :edx 1)
                        (,op :r10 ,operand)
                        ,@(sys 441) (cmp :rax ,expected) (jne :fail-2))))
                  '(((mov 1) 0 -14) ((lea (@ (+ :r15 416))) 1000000000 -22)
                    ((lea (@ (+ :r15 416))) 0 0))))
               (mov :dword (@ (+ :r15 32)) 1)
               (mov :qword (@ (+ :r15 36)) #x1234)
               (mov :rdi :r13) (mov :esi 1) (mov :rdx :r12) (lea :r10 (@ (+ :r15 32)))
               ,@(sys 233)
               (test :rax :rax) (jne :fail-2)
               ,@(clone :event-child #x40000 64)
               (mov :edi 1) (lea :rsi (@ (+ :r15 384)))
               ,@(sys 228)
               ,@(sleep-ms 30)
               (mov :edi 1) (lea :rsi (@ (+ :r15 400)))
               ,@(sys 228)
               (mov :qword (@ (+ :r15 368)) 5)
               (mov :rdi :r12) (lea :rsi (@ (+ :r15 368))) (mov :edx 8)
               ,@(sys 1)
               (cmp :rax 8) (jne :fail-3)
               ,@(wait-tid 64 "EVENT")
               (cmp :qword (@ (+ :r15 320)) 1) (jne :fail-4)
               (cmp :qword (@ (+ :r15 328)) #x1234) (jne :fail-5)
               (cmp :qword (@ (+ :r15 336)) 5) (jne :fail-6)
               (mov :rax (@ (+ :r15 400))) (sub :rax (@ (+ :r15 384)))
               (mov :rcx (@ (+ :r15 408))) (sub :rcx (@ (+ :r15 392)))
               (:label :event-seconds)
               (test :rax :rax)
               (je :event-elapsed)
               (add :rcx 1000000000)
               (sub :rax 1)
               (jmp :event-seconds)
               (:label :event-elapsed)
               (cmp :rcx 30000000) (jl :fail-7)
               ,@(exit 0)
               (:label :event-child)
               (mov :rdi :r13) (lea :rsi (@ (+ :r15 256))) (mov :edx 4) (mov :r10 -1)
               ,@(sys 232)
               (mov (@ (+ :r15 320)) :rax)
               (mov :rax (@ (+ :r15 260)))
               (mov (@ (+ :r15 328)) :rax)
               (mov :rdi :r12) (lea :rsi (@ (+ :r15 336))) (mov :edx 8)
               ,@(sys 0)
               (xor :edi :edi) ,@(sys 60)
               ,@(do ((n 1 (1+ n))
                      (forms '() (revappend `((:label ,@(failure n)) ,@(exit n)) forms)))
                     ((> n 9) (nreverse forms))))
             :origin #x401000 :enforce-pic nil)))
      (djos-elf-image:elf-executable (list (djos-elf-image:elf-segment #x401000 code)) #x401000))))

(test threads-and-signals
  "Ring-3 threads and signals (D87, STRATEGY.md M11 step 6) under -smp 4: clone, futex wait and wake,
CLONE_CHILD_CLEARTID; rt_sigaction, a handler on sigaltstack's stack, rt_sigreturn, a SIGSEGV
handler resuming elsewhere, tgkill to a thread running in ring 3, rt_sigprocmask; nanosleep,
CLOCK_MONOTONIC, eventfd and epoll_wait; sched_getaffinity.  The frame pool is back where it was."
  (let ((output (boot-split
                 `((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (djos-system::write-file-bytes
                    "/bin/threads" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/threads")))
                   (djos-system::run-program "/bin/threads" :arguments '("c"))
                   (let ((before (djos-system::pool-frames-used)))
                     (dolist (mode '("c" "t" "s" "e"))
                       (format t "~&THREADS-~A ~S~%" mode
                               (multiple-value-list (djos-system::run-program "/bin/threads" :arguments (list mode)))))
                     (let ((wrong '()))
                       (dotimes (i 30)
                         (let ((mode (nth (mod i 3) '("t" "s" "e"))))
                           (multiple-value-bind (code signal) (djos-system::run-program "/bin/threads" :arguments (list mode))
                             (unless (and (eql code 0) (null signal)) (push (list i mode code signal) wrong)))))
                       (format t "~&THREADS-AGAIN ~S~%" (reverse wrong)))
                     (format t "~&THREADS-FRAMES ~D ~D~%" before (djos-system::pool-frames-used))))
                 :extra-files (list (cons "/extra/threads" (threads-elf)))
                 :qemu-arguments '("-smp" "4" "-cpu" "max") :timeout 600)))
    (flet ((tail ()
             "Return up to 3000 trailing characters of the thread and signal test log."
             (subseq output (max 0 (- (length output) 3000)))))
      (is (search "THREADS-c (15 NIL)" output) "~A" (tail))
      (is (search "THREADS-t (0 NIL)" output) "~A" (tail))
      (is (search "THREADS-s (0 NIL)" output) "~A" (tail))
      (is (search "THREADS-e (0 NIL)" output) "~A" (tail))
      (is (search "THREADS-AGAIN NIL" output) "~A" (tail))
      (is (not (search "DJOS lacks system call" output)) "~A" (tail))
      (let ((frames (search "THREADS-FRAMES " output)))
        (is (integerp frames) "~A" (tail))
        (when frames
          (with-input-from-string (in output :start (+ frames 15))
            (let ((before (read in)) (after (read in)))
              (is (eql before after) "frames in use ~S before, ~S after" before after))))))))

;;; ---- device interrupts and blocking (M6, D47)

(test blocking-waits
  "Threads block in the kernel (D47): a thread waiting on a word in DMA memory sleeps until the main
thread changes it; a bounded wait ends after its ticks; SLEEP blocks, so a spinning thread gets the
CPU meanwhile; device vectors are handed out from 49."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (let* ((word (djos-system::%dma-allocate 4096))
                          (woken (list nil))
                          (waiter (djos-system::make-thread
                                   (lambda ()
                                     (djos-system::%wait-word word 0 0)
                                     (setf (car woken) (djos-system::%mem-ref32 word))))))
                     (sleep 1/10)
                     (format t "~&BEFORE ~S~%" (car woken))
                     (djos-system::%mem-set32 word 7)
                     (djos-system::join-thread waiter)
                     (format t "~&WOKEN ~S~%" (car woken))
                     (let ((start (djos-system::timer-ticks)))
                       (djos-system::%wait-word word 7 50)
                       (format t "~&TIMEOUT ~D~%" (- (djos-system::timer-ticks) start))))
                   (let* ((stop (list nil)) (count (list 0))
                          (spinner (djos-system::make-thread
                                    (lambda () (do () ((car stop)) (incf (car count)))))))
                     (sleep 1/5)
                     (setf (car stop) t)
                     (djos-system::join-thread spinner)
                     (format t "~&SPUN ~A~%" (if (> (car count) 1000) "YES" "NO")))
                   (format t "~&VECTORS ~D ~D~%"
                           (djos-system::allocate-vector) (djos-system::allocate-vector)))
                 :timeout 300)))
    (is (search "BEFORE NIL" output) "the waiter did not block:~%~A" output)
    (is (search "WOKEN 7" output) "~A" output)
    (let ((ticks (output-number "TIMEOUT" output)))
      (is (and ticks (<= 50 ticks 80)) "a 50-tick wait took ~A ticks" ticks))
    (is (search "SPUN YES" output))
    (is (search "VECTORS 49 50" output))
    (is (search "DJOS: compiled code returned" output))))

;;; ---- the network (D44): virtio-net on QEMU's user network

(defparameter *qemu-network-arguments*
  '("-netdev" "user,id=net0" "-device" "virtio-net-pci,netdev=net0,disable-legacy=on")
  "A virtio-net device (modern only) on QEMU's user network: QEMU's DHCP server gives the guest
10.0.2.15; the gateway 10.0.2.2 answers ARP and ICMP echo and forwards UDP to the host's 127.0.0.1;
10.0.2.3 forwards DNS queries to the host's resolver.")

(test virtio-net-ping
  "The target finds the virtio-net device, takes a static address, resolves the gateway's MAC
address with ARP and gets replies to ICMP echo requests from it; received frames arrive by MSI-X."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (format t "~&CHECKSUM ~X~%"   ; RFC 1071's example sums to DDF2
                                      (djos-system::internet-checksum
                                       (coerce '(0 1 #xF2 3 #xF4 #xF5 #xF6 #xF7) '(vector (unsigned-byte 8)))))
                              (djos-system::network-start :address "10.0.2.15" :gateway "10.0.2.2" :dns "10.0.2.3")
                              (format t "~&GATEWAY ~A~%" (djos-system::mac-address-string (djos-system::arp-resolve "10.0.2.2")))
                              (format t "~&REPLIES ~D~%" (djos-system::ping "10.0.2.2" :count 3))
                              (format t "~&STATUS ~S~%" (djos-system::network-status))
                              (let ((vector (djos-system::nic/vector
                                             (djos-system::network-interface/nic (djos-system::current-interface)))))
                                (format t "~&NIC-VECTOR ~D~%NIC-INTERRUPTS ~A~%" vector
                                        (if (plusp (djos-system::interrupt-count vector)) "SOME" "NONE"))))
                            :timeout 300 :qemu-arguments *qemu-network-arguments*)))
    (flet ((has (s)
             "Check for S in the virtio-net ping transcript, showing its tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "CHECKSUM 220D")
      (has "DJOS: network: virtio-net at ")
      (has "MAC 52:54:00:12:34:56")
      (has "address 10.0.2.15, netmask 255.255.255.0, gateway 10.0.2.2, DNS 10.0.2.3")
      (has "GATEWAY 52:55:0a:00:02:02")
      (has "icmp_seq=3")
      (has "REPLIES 3")
      (has "NIC-VECTOR 49")                ; received frames interrupt through MSI-X (D47)
      (has "NIC-INTERRUPTS SOME")
      (has "DJOS: compiled code returned"))))

;;; UDP servers on the host's 127.0.0.1, which the guest reaches as 10.0.2.2: an echo, and a DNS
;;; server that knows one name

(defun udp-server-socket ()
  "A non-blocking UDP socket bound to an ephemeral port of 127.0.0.1; the socket and its port."
  (let ((socket (make-instance (find-symbol "INET-SOCKET" "SB-BSD-SOCKETS") :type :datagram :protocol :udp)))
    (funcall (find-symbol "SOCKET-BIND" "SB-BSD-SOCKETS") socket #(127 0 0 1) 0)
    (funcall (fdefinition (list 'setf (find-symbol "NON-BLOCKING-MODE" "SB-BSD-SOCKETS"))) t socket)
    (values socket (nth-value 1 (funcall (find-symbol "SOCKET-NAME" "SB-BSD-SOCKETS") socket)))))

(defun udp-serve (socket reply)
  "Answers every datagram waiting on SOCKET with (funcall REPLY bytes), unless that is NIL."
  (let ((buffer (make-array 2048 :element-type '(unsigned-byte 8))))
    (let next ()
      (multiple-value-bind (data length host port)
          (handler-case (funcall (find-symbol "SOCKET-RECEIVE" "SB-BSD-SOCKETS") socket buffer 2048)
            (error () nil))
        ;; with nothing waiting, Windows reports the length as 4294967295 (-1)
        (when (and data length (< 0 length 2049))
          (let ((answer (funcall reply (subseq buffer 0 length))))
            (when answer
              (funcall (find-symbol "SOCKET-SEND" "SB-BSD-SOCKETS") socket answer (length answer)
                       :address (list host port))))
          (next))))))

(defun dns-name-at (bytes i)
  "The dotted name at I in BYTES (no compression: a question as the client sent it)."
  (with-output-to-string (out)
    (let next ((i i))
      (let ((n (aref bytes i)))
        (unless (zerop n)
          (unless (= i 12) (write-char #\. out))
          (dotimes (k n) (write-char (code-char (aref bytes (+ i 1 k))) out))
          (next (+ i 1 n)))))))

(defun fake-dns-reply (query)
  "The reply to QUERY: test.djos.example is a CNAME of www.djos.example, which is 192.0.2.7 (both
records name their owner by compression pointers); any other name does not exist."
  (let* ((question-end (+ 12 (1+ (let next ((i 12))
                                   (let ((n (aref query i)))
                                     (if (zerop n) (- i 12) (next (+ i 1 n))))))
                          4))
         (name (dns-name-at query 12))
         (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (flet ((u8 (b)
             "Append one DNS record byte B to the response buffer."
             (vector-push-extend b out))
           (u16 (v)
             "Append a 16-bit DNS field V in network byte order."
             (vector-push-extend (ldb (byte 8 8) v) out) (vector-push-extend (ldb (byte 8 0) v) out)))
      (u16 (+ (* 256 (aref query 0)) (aref query 1)))
      (let ((found (string-equal name "test.djos.example")))
        (u16 (if found #x8180 #x8183))
        (u16 1) (u16 (if found 2 0)) (u16 0) (u16 0)
        (map nil #'u8 (subseq query 12 question-end))
        (when found
          ;; the CNAME: owner -> the question's name (offset 12); its target "www" + pointer to "djos.example"
          (u16 #xC00C) (u16 5) (u16 1) (u16 0) (u16 60) (u16 6)
          (let ((target (length out)))
            (u8 3) (map nil (lambda (c) (u8 (char-code c))) "www") (u16 (+ #xC000 12 5))
            ;; the A record, owner -> the CNAME's target
            (u16 (+ #xC000 target)) (u16 1) (u16 1) (u16 0) (u16 30) (u16 4)
            (u8 192) (u8 0) (u8 2) (u8 7)))))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun host-resolves? (name)
  "Return true if the host resolver can look up NAME.  Treat lookup errors as unavailable
DNS so the guest test can distinguish external connectivity from its local DNS checks."
  (handler-case (progn (funcall (find-symbol "GET-HOST-BY-NAME" "SB-BSD-SOCKETS") name) t)
    (error () nil)))

(test udp-dhcp-dns
  "DHCP from QEMU's server configures the interface; a UDP datagram goes to an echo server on the
host and comes back; the resolver follows a CNAME (with compressed names) to an A record from a DNS
server on the host, and reports a name that does not exist; and, when the host itself can resolve
it, beta.quicklisp.org resolves through QEMU's DNS forwarder."
  (require :sb-bsd-sockets)
  (multiple-value-bind (echo echo-port) (udp-server-socket)
    (multiple-value-bind (dns dns-port) (udp-server-socket)
      (unwind-protect
           (let* ((real (host-resolves? "beta.quicklisp.org"))
                  (output
                    (boot-split
                     `((in-package "DJOS-CL-USER")
                       (djos-system::network-start)
                       (format t "~&STATUS ~S~%" (djos-system::network-status))
                       (let ((port (djos-system::udp-open)))
                         (djos-system::udp-send "10.0.2.2" ,echo-port
                                                (map '(vector (unsigned-byte 8)) #'char-code "hello, djos")
                                                :source-port port)
                         (multiple-value-bind (data source source-port) (djos-system::udp-receive port :timeout 5)
                           (format t "~&ECHO ~S ~A ~D~%" (and data (map 'string #'code-char data))
                                   (and source (djos-system::ip-address-string source)) source-port))
                         (djos-system::udp-close port))
                       (multiple-value-bind (address all)
                           (djos-system::resolve-host "test.djos.example" :server "10.0.2.2" :port ,dns-port)
                         (format t "~&DNS ~A ~D~%" (and address (djos-system::ip-address-string address)) (length all)))
                       (format t "~&NX ~S~%" (multiple-value-list
                                              (djos-system::resolve-host "missing.djos.example" :server "10.0.2.2"
                                                                                                :port ,dns-port)))
                       (format t "~&LITERAL ~A~%" (djos-system::ip-address-string (djos-system::resolve-host "10.0.2.3")))
                       ,@(when real
                           '((let ((address (djos-system::resolve-host "beta.quicklisp.org")))
                               (format t "~&REAL ~A~%" (if address (djos-system::ip-address-string address) "NONE"))))))
                     :timeout 300 :qemu-arguments *qemu-network-arguments*
                     :poll (lambda ()
                             (udp-serve echo (lambda (data) (concatenate '(vector (unsigned-byte 8)) (map 'vector #'char-code "echo: ") data)))
                             (udp-serve dns #'fake-dns-reply)))))
             (flet ((has (s)
                      "Require S in the DHCP, UDP and DNS transcript, showing its tail on failure."
                      (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
               (has "address 10.0.2.15 (DHCP), netmask 255.255.255.0, gateway 10.0.2.2, DNS 10.0.2.3")
               (has ":LEASE 86400")
               (has (format nil "ECHO \"echo: hello, djos\" 10.0.2.2 ~D" echo-port))
               (has "DNS 192.0.2.7 1")
               (has "NX (NIL :NOT-FOUND)")
               (has "LITERAL 10.0.2.3")
               (if real
                   (progn (is (search "REAL " output))
                          (is (not (search "REAL NONE" output)) "beta.quicklisp.org did not resolve on the target"))
                   (skip "the host cannot resolve beta.quicklisp.org"))
               (has "DJOS: compiled code returned")))
        (funcall (find-symbol "SOCKET-CLOSE" "SB-BSD-SOCKETS") echo)
        (funcall (find-symbol "SOCKET-CLOSE" "SB-BSD-SOCKETS") dns)))))

;;; A TCP server on the host's 127.0.0.1 (the guest's 10.0.2.2), polled: each connection sends one
;;; line, a command, and the server answers and closes:
;;;   ECHO text      -> text and a newline
;;;   SEND n         -> n bytes, byte i being (7i + 3) mod 256
;;;   RECV n         -> reads n more bytes, then answers "GOT n s" (s: bytes not (13i + 5) mod 256)

(defun sock (name)
  "Look up NAME in SB-BSD-SOCKETS at run time, returning the symbol and its accessibility
status without interning socket names in the test package."
  (find-symbol name "SB-BSD-SOCKETS"))

(defstruct (tcp-peer (:conc-name tcp-peer/) (:predicate tcp-peer?))
  "One nonblocking connection to the host test server.  INPUT collects the command line;
MODE selects command parsing, payload verification or completion.  REMAINING, INDEX and BAD
track an upload, while OUTPUT and OFFSET retain a partial reply between QEMU polls."
  (socket nil :read-only t)
  (input (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0) :read-only t)
  (output nil) (offset 0) (mode :command) (remaining 0) (index 0) (bad 0))

(defun tcp-server-socket ()
  "A non-blocking listening socket on an ephemeral port of 127.0.0.1; the socket and its port."
  (let ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp)))
    (funcall (fdefinition (list 'setf (sock "SOCKOPT-REUSE-ADDRESS"))) t socket)
    (funcall (sock "SOCKET-BIND") socket #(127 0 0 1) 0)
    (funcall (sock "SOCKET-LISTEN") socket 8)
    (funcall (fdefinition (list 'setf (sock "NON-BLOCKING-MODE"))) t socket)
    (values socket (nth-value 1 (funcall (sock "SOCKET-NAME") socket)))))

(defun unused-tcp-port ()
  "Return the loopback port assigned to a temporary listening socket after closing it.
The port is a candidate for the closed-port probe, not a reservation."
  (multiple-value-bind (socket port) (tcp-server-socket)
    (funcall (sock "SOCKET-CLOSE") socket)
    port))

(defun tcp-peer-command (peer line)
  "Process PEER's command LINE without its newline.  Queue an echo or a patterned SEND
reply, switch to receive mode for the requested RECV byte count, or queue BAD for an
unknown command.  TCP-SERVE performs the actual writes."
  (let* ((space (position #\Space line))
         (verb (subseq line 0 space))
         (argument (if space (subseq line (1+ space)) "")))
    (cond ((string= verb "ECHO")
           (setf (tcp-peer/output peer) (map '(vector (unsigned-byte 8)) #'char-code (format nil "~A~%" argument))))
          ((string= verb "SEND")
           (let* ((n (parse-integer argument)) (v (make-array n :element-type '(unsigned-byte 8))))
             (dotimes (i n) (setf (aref v i) (mod (+ (* 7 i) 3) 256)))
             (setf (tcp-peer/output peer) v)))
          ((string= verb "RECV")
           (setf (tcp-peer/mode peer) :receive (tcp-peer/remaining peer) (parse-integer argument)))
          (t (setf (tcp-peer/output peer) (map '(vector (unsigned-byte 8)) #'char-code (format nil "BAD~%")))))))

(defun tcp-peer-take (peer bytes)
  "Consume BYTES in PEER's current state, even when a command and payload share a read.
Check each RECV byte against the expected pattern and queue the total and mismatch counts
when the advertised length has arrived."
  (map nil (lambda (b)
             (ecase (tcp-peer/mode peer)
               (:command
                (if (= b 10)
                    (progn (setf (tcp-peer/mode peer) :done)
                           (tcp-peer-command peer (map 'string #'code-char (tcp-peer/input peer))))
                    (vector-push-extend b (tcp-peer/input peer))))
               (:receive
                (unless (= b (mod (+ (* 13 (tcp-peer/index peer)) 5) 256)) (incf (tcp-peer/bad peer)))
                (incf (tcp-peer/index peer))
                (when (zerop (decf (tcp-peer/remaining peer)))
                  (setf (tcp-peer/mode peer) :done
                        (tcp-peer/output peer) (map '(vector (unsigned-byte 8)) #'char-code
                                                    (format nil "GOT ~D ~D~%" (tcp-peer/index peer) (tcp-peer/bad peer))))))
               (:done)))
       bytes))

(defun tcp-serve (listener peers)
  "Service LISTENER and PEERS for one nonblocking poll.  Accept pending connections,
drain available input and advance partial writes.  Close peers on EOF or after sending
their reply and return the list to pass to the next poll."
  (let next ()
    (let ((socket (handler-case (funcall (sock "SOCKET-ACCEPT") listener) (error () nil))))
      (when socket
        (funcall (fdefinition (list 'setf (sock "NON-BLOCKING-MODE"))) t socket)
        (push (make-tcp-peer :socket socket) peers)
        (next))))
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8))))
    (remove-if
     (lambda (peer)
       (let ((socket (tcp-peer/socket peer)) (closed nil))
         ;; input
         (let next ()
           (multiple-value-bind (data length)
               (handler-case (funcall (sock "SOCKET-RECEIVE") socket buffer 65536) (error () nil))
             (cond ((and data length (< 0 length 65537)) (tcp-peer-take peer (subseq buffer 0 length)) (next))
                   ((and data (eql length 0)) (setq closed t)))))
         ;; output: as much as the socket takes; close once it is all sent
         (let ((output (tcp-peer/output peer)))
           (when output
             (let next ()
               (when (< (tcp-peer/offset peer) (length output))
                 (let* ((end (min (length output) (+ (tcp-peer/offset peer) 16384)))
                        (sent (handler-case (funcall (sock "SOCKET-SEND") socket
                                                     (subseq output (tcp-peer/offset peer) end) nil)
                                (error () nil))))
                   (when (and sent (< 0 sent 65537))
                     (setf (tcp-peer/offset peer) (+ (tcp-peer/offset peer) sent))
                     (next)))))
             (when (= (tcp-peer/offset peer) (length output)) (setq closed t))))
         (when closed (ignore-errors (funcall (sock "SOCKET-CLOSE") socket)))
         closed))
     peers)))

(test tcp-connections
  "TCP to a server on the host: a line echoed; 300000 bytes from the host (many windows, the peer's
FIN); 200000 bytes to the host, checked there; 5000 bytes through a binary TCP stream
(OPEN-TCP-STREAM); a connection to a closed port fails (QEMU's user
network on Windows drops that SYN instead of answering RST, so it times out); and, when the host
itself can resolve it, an HTTP/1.0 GET of beta.quicklisp.org/dist/quicklisp.txt."
  (require :sb-bsd-sockets)
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let ((peers '()) (closed-port (unused-tcp-port)) (real (host-resolves? "beta.quicklisp.org")))
      (unwind-protect
           (let ((output
                   (boot-split
                    `((in-package "DJOS-CL-USER")
                      (defun bytes-of (string) (map '(vector (unsigned-byte 8)) #'char-code string))
                      (defun read-all (connection)
                        "Everything up to the end of the stream, as a byte vector."
                        (let ((all (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
                              (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
                          (do ((n (djos-system::tcp-read connection buffer) (djos-system::tcp-read connection buffer)))
                              ((zerop n) all)
                            (dotimes (i n) (vector-push-extend (aref buffer i) all)))))
                      (djos-system::network-start)
                      (let ((c (djos-system::tcp-connect "10.0.2.2" ,port)))
                        (djos-system::tcp-write c (bytes-of (format nil "ECHO hello over tcp~%")))
                        (format t "~&TECHO ~S~%" (map 'string #'code-char (read-all c)))
                        (djos-system::tcp-close c)
                        (format t "~&TSTATE ~S~%" (multiple-value-list (djos-system::tcp-connection-state c))))
                      (let* ((c (djos-system::tcp-connect "10.0.2.2" ,port))
                             (start (get-internal-real-time)))
                        (djos-system::tcp-write c (bytes-of (format nil "SEND 300000~%")))
                        (let ((data (read-all c)))
                          (format t "~&TSEND ~D ~D ~D ms~%" (length data)
                                  (let ((bad 0))
                                    (dotimes (i (length data) bad)
                                      (when (/= (aref data i) (mod (+ (* 7 i) 3) 256)) (incf bad))))
                                  (- (get-internal-real-time) start)))
                        (djos-system::tcp-close c))
                      (let ((c (djos-system::tcp-connect "10.0.2.2" ,port))
                            (data (make-array 200000 :element-type '(unsigned-byte 8))))
                        (dotimes (i 200000) (setf (aref data i) (mod (+ (* 13 i) 5) 256)))
                        (djos-system::tcp-write c (bytes-of (format nil "RECV 200000~%")))
                        (djos-system::tcp-write c data)
                        (format t "~&TRECV ~S~%" (map 'string #'code-char (read-all c)))
                        (djos-system::tcp-close c))
                      (let ((s (djos-system::open-tcp-stream "10.0.2.2" ,port))
                            (buffer (make-array 5000 :element-type '(unsigned-byte 8))))
                        (write-sequence (bytes-of (format nil "SEND 5000~%")) s)
                        (finish-output s)
                        (format t "~&TSTREAM ~S ~D ~D ~S~%" (stream-element-type s) (read-sequence buffer s)
                                (let ((bad 0))
                                  (dotimes (i 5000 bad)
                                    (when (/= (aref buffer i) (mod (+ (* 7 i) 3) 256)) (incf bad))))
                                (read-byte s nil :eof))
                        (close s))
                      (format t "~&TREFUSED ~A~%"
                              (handler-case (progn (djos-system::tcp-connect "10.0.2.2" ,closed-port :timeout 5) "CONNECTED")
                                (error (e) (princ-to-string e))))
                      ,@(when real
                          '((let ((c (djos-system::tcp-connect "beta.quicklisp.org" 80)))
                              (djos-system::tcp-write c (bytes-of (format nil "GET /dist/quicklisp.txt HTTP/1.0~C~CHost: beta.quicklisp.org~C~C~C~C"
                                                                          #\Return #\Newline #\Return #\Newline #\Return #\Newline)))
                              (let ((text (map 'string #'code-char (read-all c))))
                                (format t "~&THTTP ~A~%" (subseq text 0 (or (position #\Return text) 0)))
                                (format t "~&TBODY ~A~%" (if (search "name: quicklisp" text) "QUICKLISP" "OTHER")))
                              (djos-system::tcp-close c)))))
                    :timeout 600 :qemu-arguments *qemu-network-arguments*
                    :poll (lambda () (setq peers (tcp-serve listener peers))))))
             (flet ((has (s)
                      "Require S in the guest TCP client's log, showing the tail on failure."
                      (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
               (has (format nil "TECHO \"hello over tcp~%\""))
               (has "TSTATE (:CLOSED NIL)")
               (has "TSEND 300000 0 ")
               (has (format nil "TRECV \"GOT 200000 0~%\""))
               (has "TSTREAM (UNSIGNED-BYTE 8) 5000 0 :EOF")
               (has "TREFUSED TCP connection to 10.0.2.2:")
               (if real
                   (progn (has "THTTP HTTP/1.1 200 OK") (has "TBODY QUICKLISP"))
                   (skip "the host cannot resolve beta.quicklisp.org"))
               (has "DJOS: compiled code returned")
               (let ((p (search "TSEND " output)))
                 (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p)))))))
        (dolist (peer peers) (ignore-errors (funcall (sock "SOCKET-CLOSE") (tcp-peer/socket peer))))
        (funcall (sock "SOCKET-CLOSE") listener)))))

(defparameter *connection-reset-forms*
  '((defun reset-connection (tcb)
      "Have TCB's peer reset it: a RST segment with the next sequence number arrives."
      (let ((segment (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0))
            (remote (djos-system::tcb/remote tcb)) (local (djos-system::tcb/local tcb)))
        (djos-system::put-be16 segment 0 (djos-system::tcb/remote-port tcb))
        (djos-system::put-be16 segment 2 (djos-system::tcb/local-port tcb))
        (djos-system::put-be32 segment 4 (djos-system::tcb/rcv-nxt tcb))
        (djos-system::put-be16 segment 12 (logior (ash 5 12) djos-system::+tcp-rst+))
        (djos-system::put-be16 segment 16 (djos-system::pseudo-checksum remote local djos-system::+ip-tcp+ segment))
        (djos-system::call-with-net djos-system::*interface*
          (lambda () (djos-system::%tcp-receive djos-system::*interface* remote local segment)))))
    (defun locks-held (tcb)
      "Whether the running thread holds TCB's lock, and the interface's."
      (list (djos-system::holding-mutex? (djos-system::tcb/lock tcb))
            (djos-system::holding-mutex? (djos-system::network-interface/lock djos-system::*interface*))))
    (defun text-octets (text)
      "TEXT, ASCII, and a newline as bytes."
      (concatenate '(vector (unsigned-byte 8)) (map 'vector #'char-code text) '(10)))
    (defun ask (stream text)
      "Send the line TEXT on STREAM and return the line that comes back."
      (write-sequence (text-octets text) stream)
      (finish-output stream)
      (let next ((characters '()))
        (let ((byte (read-byte stream nil)))
          (if (or (null byte) (= byte 10))
              (coerce (nreverse characters) 'string)
              (next (cons (code-char byte) characters))))))
    (defun ask-again (stream tcb text connect)
      "ASK as an HTTP client with a pool of connections does: on an error of the kept STREAM, over TCB, close it in
the error's handler, open another with CONNECT and ask that.  Return the answer and the stream it came from."
      (let ((reusing t))
        (block nil
          (tagbody
           retry
             (handler-bind ((error (lambda (e)
                                     (when reusing
                                       (format t "~&BROKEN ~A LOCKS ~S~%" e (locks-held tcb))
                                       (format t "~&WRITE ~A~%"
                                               (handler-case (djos-system::tcp-write tcb #(65)) (error (e) (princ-to-string e))))
                                       (format t "~&ABORT ~S~%"
                                               (handler-case (list (close stream :abort t) (open-stream-p stream))
                                                 (error (e) (princ-to-string e))))
                                       (setq reusing nil stream (funcall connect))
                                       (go retry)))))
               (return (values (ask stream text) stream))))))))
  "Guest functions for the tests of connections the peer has reset: the reset itself, and a client that recovers in
the error's handler, as Dexador does.")

(test tcp-reset-while-kept
  "D210: a connection kept for reuse has been reset by its peer.  The error reaches a handler with neither the
connection's lock nor the interface's held, whether a write, a read, a write that waits for the peer's window or a
connect signals it; so the handler can use the connection, close it and open another, which answers.  CLOSE with
:ABORT sends only its FIN, not what is buffered, which CLOSE without it does."
  (require :sb-bsd-sockets)
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let ((peers '()) (closed-port (unused-tcp-port)))
      (unwind-protect
           (let ((output
                   (boot-split
                    `((in-package "DJOS-CL-USER")
                      ,@*connection-reset-forms*
                      (djos-system::network-start)
                      (flet ((connect () (djos-system::open-tcp-stream "10.0.2.2" ,port))
                             (tcb (stream) (djos-system::tcp-stream/connection stream)))
                        (let ((stream (connect)))
                          (reset-connection (tcb stream))
                          (multiple-value-bind (answer stream) (ask-again stream (tcb stream) "ECHO answered" #'connect)
                            (format t "~&ANSWER ~S~%" answer)
                            (close stream)))
                        (let ((c (tcb (connect))))
                          (reset-connection c)
                          (format t "~&READ ~S~%"
                                  (block nil
                                    (handler-bind ((error (lambda (e) (return (list (princ-to-string e) (locks-held c))))))
                                      (djos-system::tcp-read c (make-array 1 :element-type '(unsigned-byte 8)))))))
                        (let ((c (tcb (connect))))
                          (setf (djos-system::tcb/snd-wnd c) 0)
                          (djos-system::make-thread (lambda () (sleep 1/5) (reset-connection c)))
                          (format t "~&WINDOW ~S~%"
                                  (block nil
                                    (handler-bind ((error (lambda (e) (return (list (princ-to-string e) (locks-held c))))))
                                      (djos-system::tcp-write c #(1 2 3) :timeout 10)))))
                        (format t "~&CONNECT ~S~%"
                                (block nil
                                  (handler-bind ((error (lambda (e)
                                                          (return (list (not (null (search "TCP connection to 10.0.2.2" (princ-to-string e))))
                                                                        (djos-system::holding-mutex?
                                                                         (djos-system::network-interface/lock djos-system::*interface*)))))))
                                    (djos-system::tcp-connect "10.0.2.2" ,closed-port :timeout 1))))
                        (dolist (abort '(nil t))
                          (let* ((stream (connect)) (c (tcb stream)) (before (djos-system::tcb/snd-nxt c)))
                            (write-sequence (text-octets "ECHO kept back") stream)
                            (close stream :abort abort)
                            (format t "~&CLOSE ~S SENT ~D~%" abort (logand (- (djos-system::tcb/snd-nxt c) before) #xFFFFFFFF))))))
                    :timeout 60 :qemu-arguments (append '("-smp" "2") *qemu-network-arguments*)
                    :poll (lambda () (setq peers (tcp-serve listener peers))))))
             (check-guest-lines output
                                (format nil "BROKEN TCP connection to 10.0.2.2:~D reset by the peer. LOCKS (NIL NIL)" port)
                                (format nil "WRITE TCP connection to 10.0.2.2:~D reset by the peer." port)
                                "ABORT (T NIL)" "ANSWER \"answered\""
                                (format nil "READ (\"TCP connection to 10.0.2.2:~D reset by the peer.\" (NIL NIL))" port)
                                (format nil "WINDOW (\"TCP connection to 10.0.2.2:~D reset by the peer.\" (NIL NIL))" port)
                                "CONNECT (T NIL)"
                                ;; the line and the FIN; the FIN alone
                                "CLOSE NIL SENT 16" "CLOSE T SENT 1"))
        (dolist (peer peers) (ignore-errors (funcall (sock "SOCKET-CLOSE") (tcp-peer/socket peer))))
        (funcall (sock "SOCKET-CLOSE") listener)))))

;;; ---- server-side TCP (M9): the guest listens, a host thread connects through QEMU's port forwarding

(defun host-tcp-exchange (port send &key half-close (timeout 60))
  "Connects to PORT on 127.0.0.1, sends the bytes SEND (then shuts its side down when HALF-CLOSE),
and reads until the peer closes or TIMEOUT seconds pass; the bytes received, or :ERROR."
  (handler-case
      (let ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp))
            (all (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
            (buffer (make-array 65536 :element-type '(unsigned-byte 8)))
            (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
        (unwind-protect
             (progn
               (funcall (sock "SOCKET-CONNECT") socket #(127 0 0 1) port)
               (let next ((offset 0))
                 (when (< offset (length send))
                   (next (+ offset (funcall (sock "SOCKET-SEND") socket
                                            (subseq send offset (min (length send) (+ offset 16384))) nil)))))
               (when half-close (funcall (sock "SOCKET-SHUTDOWN") socket :direction :output))
               (funcall (fdefinition (list 'setf (sock "NON-BLOCKING-MODE"))) t socket)
               (do () ((> (get-internal-real-time) deadline) all)
                 (multiple-value-bind (data length) (funcall (sock "SOCKET-RECEIVE") socket buffer 65536)
                   (cond ((and data length (< 0 length 65537))
                          (dotimes (i length) (vector-push-extend (aref buffer i) all)))
                         ((and data (eql length 0)) (return all))
                         (t (sleep 0.02))))))
          (ignore-errors (funcall (sock "SOCKET-CLOSE") socket))))
    (error () :error)))

(defun octets-string (octets)
  "Map each byte of a TCP reply to the character with that code.  For a non-vector
diagnostic returned instead of bytes, use its PRINC representation."
  (if (vectorp octets) (map 'string #'code-char octets) (princ-to-string octets)))

(defun pattern-octets (n multiplier addend)
  "Return N bytes with byte I equal to MULTIPLIER times I plus ADDEND modulo 256.
The host and guest generate this pattern independently to check large transfers."
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (mod (+ (* multiplier i) addend) 256)))))

(defun tcp-server-client (port)
  "Drive TCP-SERVER through the forwarded host PORT, retrying the initial echo until the
guest listens or the deadline expires.  Return a plist of replies for checking transfers,
half-close handling and concurrent connections."
  (let ((results '()) (ascii (lambda (s) (map '(vector (unsigned-byte 8)) #'char-code s))))
    ;; 1: a line echoed; tried again while the guest does not listen yet (its RST closes the connection)
    (let ((deadline (+ (get-internal-real-time) (* 300 internal-time-units-per-second))))
      (do ((answer (host-tcp-exchange port (funcall ascii (format nil "hello~%")))
                   (host-tcp-exchange port (funcall ascii (format nil "hello~%")))))
          ((or (and (vectorp answer) (plusp (length answer))) (> (get-internal-real-time) deadline))
           (push (octets-string answer) results) (push :echo results))
        (sleep 0.5)))
    ;; 2: 300000 bytes to the guest, then the host's FIN
    (push (octets-string (host-tcp-exchange port (pattern-octets 300000 13 5) :half-close t)) results)
    (push :upload results)
    ;; 3: 300000 bytes from the guest
    (let ((data (host-tcp-exchange port #())))
      (push (if (vectorp data) (list (length data) (count nil (map 'list #'= data (pattern-octets (length data) 7 3)))) data)
            results)
      (push :download results))
    ;; 4: three connections waiting in the listener's queue at once
    (let ((threads (mapcar (lambda (name)
                             (sb-thread:make-thread
                              (lambda () (octets-string (host-tcp-exchange port (funcall ascii (format nil "~A~%" name)))))))
                           '("one" "two" "three"))))
      (push (mapcar #'sb-thread:join-thread threads) results)
      (push :queued results))
    ;; 5: after TCP-UNLISTEN the port refuses
    (push (let ((answer (host-tcp-exchange port (funcall ascii (format nil "late~%")) :timeout 20)))
            (if (or (eq answer :error) (zerop (length answer))) :refused (octets-string answer)))
          results)
    (push :refused results)
    results))                           ; pushed value then key: a plist

(test tcp-server
  "The guest listens on port 7000, which QEMU forwards from a host port, and a host thread connects:
a line echoed (the peer's address and port, a second listen on the port refused); 300000 bytes to
the guest ending with the host's FIN; 300000 bytes from it; three connections queued before the
guest accepts any; after TCP-UNLISTEN, a connection refused."
  (require :sb-bsd-sockets)
  (let* ((port (unused-tcp-port))
         (client (sb-thread:make-thread (lambda () (tcp-server-client port)) :name "tcp-server client"))
         (output
           (boot-split
            '((in-package "DJOS-CL-USER")
              (defun bytes-of (string) (map '(vector (unsigned-byte 8)) #'char-code string))
              (defun read-line-bytes (s)
                (let ((chars '()))
                  (do ((b (read-byte s nil nil) (read-byte s nil nil)))
                      ((or (null b) (= b 10)) (coerce (nreverse chars) 'string))
                    (push (code-char b) chars))))
              (djos-system::network-start)
              (let ((l (djos-system::tcp-listen 7000)))
                (format t "~&SLISTEN ~D~%" (djos-system::tcp-listener-port l))
                (format t "~&SAGAIN ~A~%" (handler-case (progn (djos-system::tcp-listen 7000) "LISTENING")
                                            (error () "REFUSED")))
                ;; 1: echo
                (let* ((c (djos-system::tcp-accept l :timeout 300))
                       (s (djos-system::tcp-connection-stream c)))
                  (format t "~&SPEER ~A~%" (djos-system::tcp-connection-peer c))
                  (let ((line (read-line-bytes s)))
                    (write-sequence (bytes-of (format nil "hello from djos: ~A~%" line)) s)
                    (close s))
                  (format t "~&SSTATE ~S~%" (multiple-value-list (djos-system::tcp-connection-state c))))
                ;; 2: upload, to the host's FIN
                (let ((c (djos-system::tcp-accept l :timeout 120))
                      (buffer (make-array 65536 :element-type '(unsigned-byte 8))) (n 0) (bad 0))
                  (do ((k (djos-system::tcp-read c buffer) (djos-system::tcp-read c buffer))) ((zerop k))
                    (dotimes (i k) (unless (= (aref buffer i) (mod (+ (* 13 (+ n i)) 5) 256)) (incf bad)))
                    (incf n k))
                  (format t "~&SUPLOAD ~D ~D~%" n bad)
                  (djos-system::tcp-write c (bytes-of (format nil "GOT ~D ~D~%" n bad)))
                  (djos-system::tcp-close c))
                ;; 3: download
                (let ((c (djos-system::tcp-accept l :timeout 120))
                      (data (make-array 300000 :element-type '(unsigned-byte 8))))
                  (dotimes (i 300000) (setf (aref data i) (mod (+ (* 7 i) 3) 256)))
                  (djos-system::tcp-write c data)
                  (djos-system::tcp-close c :timeout 30)
                  (format t "~&SDOWNLOAD ~S~%" (multiple-value-list (djos-system::tcp-connection-state c))))
                ;; 4: three queued before any is accepted
                (djos-system::net-wait (lambda () (>= (length (djos-system::tcp-listener-state/queue l)) 3)) 120000)
                (format t "~&SQUEUED ~D~%" (length (djos-system::tcp-listener-state/queue l)))
                (let ((cs (list (djos-system::tcp-accept l :timeout 10) (djos-system::tcp-accept l :timeout 10)
                                (djos-system::tcp-accept l :timeout 10))))
                  (djos-system::tcp-unlisten l)
                  (format t "~&SACCEPT-CLOSED ~A~%" (handler-case (progn (djos-system::tcp-accept l :timeout 1) "ACCEPTED")
                                                      (error () "REFUSED")))
                  (dolist (c cs)
                    (let* ((s (djos-system::tcp-connection-stream c)) (line (read-line-bytes s)))
                      (write-sequence (bytes-of (format nil "ACK ~A~%" line)) s)
                      (close s))))
                ;; 5: the host's late connection is refused while the network runs
                (djos-system::net-wait (lambda () nil) 15000)
                (format t "~&SDONE~%")))
            :timeout 600
            :qemu-arguments (list "-netdev" (format nil "user,id=net0,hostfwd=tcp:127.0.0.1:~D-:7000" port)
                                  "-device" "virtio-net-pci,netdev=net0,disable-legacy=on")))
         (host (sb-thread:join-thread client :default :timeout)))
    (flet ((has (s)
             "Check for S in the guest TCP server's log, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "SLISTEN 7000")
      (has "SAGAIN REFUSED")
      (has "SPEER 10.0.2.2")
      (has "SSTATE (:CLOSED NIL)")
      (has "SUPLOAD 300000 0")
      (has "SDOWNLOAD (:CLOSED NIL)")
      (has "SQUEUED 3")
      (has "SACCEPT-CLOSED REFUSED")
      (has "SDONE"))
    (is (listp host) "the host's client: ~S" host)
    (when (listp host)
      (is (equal (getf host :echo) (format nil "hello from djos: hello~%")) "echo: ~S" (getf host :echo))
      (is (equal (getf host :upload) (format nil "GOT 300000 0~%")) "upload: ~S" (getf host :upload))
      (is (equal (getf host :download) '(300000 0)) "download: ~S" (getf host :download))
      (is (equal (getf host :queued) (mapcar (lambda (n) (format nil "ACK ~A~%" n)) '("one" "two" "three")))
          "queued: ~S" (getf host :queued))
      (is (eq (getf host :refused) :refused) "after unlisten: ~S" (getf host :refused)))))

(defun parse-http-response (octets)
  "The status, the headers (an alist of lower-case names) and the body of the response OCTETS, or
NIL when they hold no complete head."
  (when (vectorp octets)
    (let ((end (search #(13 10 13 10) octets)))
      (when end
        (let* ((lines (uiop:split-string (map 'string #'code-char (subseq octets 0 end)) :separator '(#\Newline)))
               (lines (mapcar (lambda (l) (string-right-trim '(#\Return) l)) lines))
               (status (parse-integer (second (uiop:split-string (first lines) :separator " ")) :junk-allowed t)))
          (list status
                (mapcar (lambda (l) (let ((c (position #\: l)))
                                      (cons (string-downcase (subseq l 0 c)) (string-trim " " (subseq l (1+ c))))))
                        (rest lines))
                (subseq octets (+ end 4))))))))

(defun http-server-client (port)
  "The host's side of HTTP-SERVER: an alist from each request's name to its parsed response."
  (let ((ascii (lambda (s) (map '(vector (unsigned-byte 8)) #'char-code s)))
        (results '()))
    (flet ((request (name text &optional (body #()))
             "Send TEXT and binary BODY over a fresh connection and save the parsed reply under NAME."
             (push (cons name (parse-http-response
                               (host-tcp-exchange port (concatenate '(vector (unsigned-byte 8)) (funcall ascii text) body))))
                   results)))
      ;; the first, again while the guest does not listen yet
      (let ((deadline (+ (get-internal-real-time) (* 300 internal-time-units-per-second))))
        (do ((answer nil)) ((or answer (> (get-internal-real-time) deadline)) (push (cons :root answer) results))
          ;; the guest listens as soon as its network is up: an attempt made sooner waits for it
          (setq answer (parse-http-response
                        (host-tcp-exchange port (funcall ascii (format nil "GET / HTTP/1.1~C~CHost: djos~C~C~C~C"
                                                                       #\Return #\Newline #\Return #\Newline #\Return #\Newline)))))
          (unless answer (sleep 0.5))))
      (let ((crlf (format nil "~C~C" #\Return #\Newline)))
        (request :echo (format nil "POST /echo?x=1 HTTP/1.1~AHost: djos~AContent-Length: 100000~A~A" crlf crlf crlf crlf)
                 (pattern-octets 100000 13 5))
        (request :big (format nil "GET /big HTTP/1.0~A~A" crlf crlf))
        (request :boom (format nil "GET /boom HTTP/1.1~A~A" crlf crlf))
        (request :missing (format nil "GET /nothing HTTP/1.1~A~A" crlf crlf))
        (request :head (format nil "HEAD / HTTP/1.1~A~A" crlf crlf))
        (request :garbage (format nil "garbage~A~A" crlf crlf))
        (request :lambda (format nil "GET /lambda HTTP/1.1~A~A" crlf crlf))))
    results))

(defun check-http-server (device name)
  "HTTP-SERVE on the guest's port 8080, on QEMU's NIC model DEVICE (its driver's name starts with
NAME), which QEMU forwards from a host port, answers a host thread's eight requests, one per
connection: the default page; a POST of 100000 bytes echoed with a status and a header of the
handler's; a 200000-byte body; an error in the handler (500); a path the handler does not know (404);
HEAD (the length, no body); a malformed request (400); a string body as UTF-8.  The guest then pings
the gateway (not before: the host's first connection may reach it before it listens, and a reset
does not always close QEMU's end, so the host would wait out its timeout)."
  (require :sb-bsd-sockets)
  (let* ((port (unused-tcp-port))
         (client (sb-thread:make-thread (lambda () (http-server-client port)) :name "http-server client"))
         (output
           (boot-split
            '((in-package "DJOS-CL-USER")
              (defun handle (r)
                (let ((path (djos-system::http-request-path r)))
                  (cond ((string= path "/") (djos-system::http-default-handler r))
                        ((string= path "/echo")
                         (values (djos-system::http-request/body r) 201
                                 (list (cons "Content-Type" "application/octet-stream")
                                       (cons "X-Query" (djos-system::http-request-query r))
                                       (cons "X-Length" (djos-system::http-header r "content-LENGTH")))))
                        ((string= path "/big") (make-string 200000 :initial-element #\z))
                        ((string= path "/boom") (error "boom in the handler"))
                        ((string= path "/lambda") (concatenate 'string (string (code-char 955)) "x"))
                        (t nil))))
              (djos-system::network-start)
              (format t "~&HSERVED ~D~%"
                      (djos-system::http-serve :handler #'handle :port 8080 :count 8 :log *standard-output*))
              (format t "~&HPING ~D~%" (let ((*standard-output* (make-broadcast-stream)))
                                         (djos-system::ping "10.0.2.2" :count 2))))
            :timeout 600
            :qemu-arguments (list "-netdev" (format nil "user,id=net0,hostfwd=tcp:127.0.0.1:~D-:8080" port)
                                  "-device" (format nil "~A,netdev=net0" device))))
         (host (sb-thread:join-thread client :default :timeout)))
    (flet ((has (s)
             "Require S in the HTTP server log, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
           (response (name)
             "Look up the parsed HTTP response for NAME, or NIL if the host client failed."
             (cdr (assoc name (if (listp host) host '()))))
           (text (octets)
             "Interpret ASCII response bytes as characters for the default-page checks."
             (map 'string #'code-char octets)))
      (has (format nil "DJOS: network: ~A" name))
      (let ((p (search "DJOS: network: " output)))
        (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p)))))
      (has "HPING 2")
      (has "HSERVED 8")
      (has "10.0.2.2 GET /boom 500")
      (has "10.0.2.2 - - 400")
      (is (listp host) "the host's client: ~S" host)
      (destructuring-bind (&optional status headers body) (response :root)
        (is (eql status 200) "/: ~S" (response :root))
        (is (search "Hello from DJOS." (text body)) "/: ~S" (text body))
        (is (search "You asked for /" (text body)))
        (is (equal (cdr (assoc "connection" headers :test #'string=)) "close")))
      (destructuring-bind (&optional status headers body) (response :echo)
        (is (eql status 201) "echo: ~S" status)
        (is (equalp body (pattern-octets 100000 13 5)) "echo: ~D bytes" (length body))
        (is (equal (cdr (assoc "x-query" headers :test #'string=)) "x=1"))
        (is (equal (cdr (assoc "x-length" headers :test #'string=)) "100000"))
        (is (equal (cdr (assoc "content-type" headers :test #'string=)) "application/octet-stream")))
      (destructuring-bind (&optional status headers body) (response :big)
        (is (eql status 200) "big: ~S" status)
        (is (and (= (length body) 200000) (every (lambda (b) (= b (char-code #\z))) body)) "big: ~D bytes" (length body))
        (is (equal (cdr (assoc "content-length" headers :test #'string=)) "200000")))
      (destructuring-bind (&optional status headers body) (response :boom)
        (declare (ignore headers))
        (is (eql status 500) "boom: ~S" status)
        (is (search "boom in the handler" (text body)) "boom: ~S" (text body)))
      (is (eql (first (response :missing)) 404) "missing: ~S" (response :missing))
      (destructuring-bind (&optional status headers body) (response :head)
        (is (eql status 200) "head: ~S" status)
        (is (zerop (length body)) "head: a body of ~D bytes" (length body))
        (is (plusp (parse-integer (or (cdr (assoc "content-length" headers :test #'string=)) "0")))))
      (is (eql (first (response :garbage)) 400) "garbage: ~S" (response :garbage))
      (is (equalp (third (response :lambda)) #(206 187 120)) "lambda: ~S" (third (response :lambda))))))

(test http-server
  "Exercise the guest HTTP server over virtio-net.  Check the host's eight responses,
including binary bodies and error statuses, and verify the guest can ping the gateway."
  (check-http-server "virtio-net-pci,disable-legacy=on" "virtio-net"))

(test e1000-network
  "D105: CHECK-HTTP-SERVER on QEMU's e1000 (an 82540EM: INTx, level-triggered) and e1000e (an
82574L: MSI): DHCP, ping, and bulk TCP both ways through the e1000 driver."
  (check-http-server "e1000" "e1000 100e")
  (check-http-server "e1000e" "e1000 10d3"))

(defun usbip-test-descriptors (name version streaming)
  "The descriptors of a camera called NAME for USBIP-TEST-SERVE: (value . octets), VALUE being GET_DESCRIPTOR's.  VERSION is
its video class version, 2 octets, and STREAMING the descriptors of its video streaming interface (number 1)."
  (let ((configuration (append '(9 2 0 0 2 7 0 #x80 50)
                               '(9 4 0 0 1 14 1 0 0) (list* 13 #x24 1 (append version '(13 0 0 0 0 0 1 1))) '(7 5 #x84 3 64 0 8)
                               '(9 4 1 0 0 14 2 0 0) streaming)))
    (setf (nth 2 configuration) (length configuration))
    (flet ((text (string) (list* (+ 2 (* 2 (length string))) 3 (mapcan (lambda (c) (list (char-code c) 0)) (coerce string 'list)))))
      (list (cons #x100 '(18 1 0 3 239 2 1 9 9 18 1 0 0 1 1 2 3 1))
            (cons #x200 configuration)
            (cons #x300 '(4 3 9 4))
            (cons #x302 (text name))))))

(defparameter *usbip-test-descriptors*
  (usbip-test-descriptors "Test Camera" '(0 1)
                          (append '(11 #x24 6 2 1 0 1 0 0 0 0)            ; motion JPEG, one size: 1280 by 720
                                  '(30 #x24 7 4 0 0 5 #xD0 2 0 0 0 0 0 0 0 0 0 0 0 0 #x0A #x8B 2 0 1 #x15 #x16 5 0)
                                  '(9 4 1 1 1 14 2 0 0) '(7 5 #x81 1 0 4 1) '(6 #x30 0 0 0 4)
                                  ;; 16384 bytes in a packet: more than a host's driver passes on
                                  '(9 4 1 2 1 14 2 0 0) '(7 5 #x81 1 0 4 1) '(6 #x30 3 3 0 64)))
  "A camera whose video streaming interface has alternate settings with an isochronous endpoint.")

(defparameter *usbip-test-card-descriptors*
  (usbip-test-descriptors "Test Card" '(#x50 1)
                          (append '(27 #x24 4 1 1 #x59 #x55 #x59 #x32 0 0 #x10 0 #x80 0 0 #xAA 0 #x38 #x9B #x71 16 1 0 0 0 0)
                                  '(30 #x24 5 1 0 #x80 7 #x38 4 0 0 0 0 0 0 0 0 0 0 0 0 #x63 #x17 5 0 1 #x63 #x17 5 0)
                                  '(11 #x24 6 2 1 0 2 0 0 0 0)            ; motion JPEG, one size: 1920 by 1080
                                  '(30 #x24 7 2 0 #x80 7 #x38 4 0 0 0 0 0 0 0 0 0 0 0 0 #x63 #x17 5 0 1 #x63 #x17 5 0)
                                  '(7 5 #x83 2 0 4 1) '(6 #x30 7 0 0 0)))
  "A capture card, as the Elgato 4K X describes itself: video class 1.5, uncompressed pictures too, and no alternate
settings, but a bulk endpoint.")

(defparameter *usbip-test-stream*
  '(((2 0 9 9) (2 2 #xFF #xD9)                                    ; the end of a picture: it began before
     (2 1 #xFF #xD8 1) (2 #x41 2) (2 3 #xFF #xD9)                 ; a picture with an error in it
     (2 0 #xFF #xD8 #xFF) () (2 0) (2 0 5 6))                     ; a whole one, with an empty packet,
    ((2 0 7) (2 2 #xFF #xD9 0 0)))                                ; over two transfers, and padded
  "The payloads that USBIP-TEST-SERVE's camera sends in its transfers, by turns: a header of 2 bytes (its length and
flags: 1 alternates by picture, 2 ends one, #x40 is an error), then a piece of a JPEG.")

(defparameter *usbip-test-card-stream*
  '(((2 2 #xFF #xD8 0 #xFF #xD9) (2 3 #xFF #xD8 0 #xFF #xD9))     ; a second of whole but black pictures
    ((2 0 #xFF #xD8 1) (2 #x42 #xFF #xD9)                         ; then one with an error in it,
     (2 1 #xFF #xD8 7) (2 1 8) (2 3 #xFF #xD9)))                  ; and one of three payloads
  "The payloads that USBIP-TEST-SERVE's capture card sends, one in a transfer, for a second and from then on.")

(defvar *usbip-test-commits* '() "How many bytes each commit of a video format had, the last first.")
(defvar *usbip-test-settings* '() "The alternate settings of its video interface the test device was told, the last first.")
(defvar *usbip-test-unanswered* '() "The camera transfers the test device left without an answer, by number.")
(defvar *usbip-test-cancelled* '() "The transfers that the guest took back, by number.")

(defun usbip-test-answer (stream number status data &key (length (length data)) (packets '()) (command 3))
  "Write a USB/IP answer to the transfer NUMBER on STREAM: its header, DATA and isochronous PACKETS' lengths."
  (flet ((words (&rest words)
           (dolist (word words) (dotimes (k 4) (write-byte (ldb (byte 8 (- 24 (* 8 k))) word) stream)))))
    (words command number 0 0 0 (ldb (byte 32 0) status) length 0 (if packets (length packets) #xFFFFFFFF) 0 0 0)
    (write-sequence data stream)
    (let ((offset 0))
      (dolist (packet packets)
        (words offset 1024 packet 0)
        (incf offset 1024)))
    (finish-output stream)))

(defun usbip-test-transfers (stream descriptors)
  "Answer the transfers that arrive on STREAM for the test device with DESCRIPTORS, until its end.  Endpoint 1 IN is
isochronous (packet K holds K+1 bytes K); 2 IN answers its second transfer before its first; 2 OUT answers with
the sum of the bytes as the count taken; 3 IN is a capture card's, *USBIP-TEST-CARD-STREAM*, from its start
again after its halt feature is cleared, and stops unless 450 more transfers are always asked for; 4 IN never answers, but lets a transfer be taken back; 5 IN breaks off in
the middle of an answer.  The control request #x99 stalls.  A camera's probe is answered with the wish for
packets of 16384 bytes, and transfers of 96 packets with *USBIP-TEST-STREAM*, but only the first 13 on a
connection: then the camera has stopped, and answers none."
  (let ((held nil) (pictures 0) (payloads 0) (streaming-since nil) (asked '()))
    (let next ()
      (let ((header (make-array 48 :element-type '(unsigned-byte 8))))
        (when (= (read-sequence header stream) 48)
          (flet ((word (i) (fold-left (lambda (n k) (+ (* 256 n) (aref header (+ i k)))) 0 '(0 1 2 3)))
                 (take (n) (let ((v (make-array n :element-type '(unsigned-byte 8)))) (read-sequence v stream) v)))
            (let* ((number (word 4)) (in? (= (word 12) 1)) (endpoint (word 16)) (length (word 24)) (count (word 32))
                   (data (if (or in? (= (word 0) 2)) #() (take length))))
              (unless (or (= (word 0) 2) (= count #xFFFFFFFF)) (take (* 16 count)))
              (cond ((= (word 0) 2)
                     (push (word 20) *usbip-test-cancelled*)
                     (setq asked (remove (word 20) asked))
                     (usbip-test-answer stream number -104 #() :command 4))
                    ((and (= endpoint 0) (= (aref header 41) #x99)) (usbip-test-answer stream number -32 #()))
                    ((and (= endpoint 0) (= (aref header 40) #xA1))
                     (usbip-test-answer stream number 0 (append (make-list 22 :initial-element 0) '(0 64 0 0))))
                    ((= endpoint 0)
                     (when (and (= (aref header 40) 2) (= (aref header 41) 1) (= (aref header 44) #x83)) (setq streaming-since nil))
                     (when (and (= (aref header 40) #x21) (= (aref header 43) 2)) (push length *usbip-test-commits*))
                     (when (and (= (aref header 40) 1) (= (aref header 41) 11)) (push (aref header 42) *usbip-test-settings*))
                     (let ((descriptor (cdr (assoc (+ (aref header 42) (* 256 (aref header 43))) descriptors))))
                       (usbip-test-answer stream number 0 (if in? (subseq descriptor 0 (min length (length descriptor))) #()))))
                    ((and (= endpoint 1) (= count 96) (= pictures 13)) (push number *usbip-test-unanswered*))
                    ((and (= endpoint 1) (= count 96))
                     (let ((payloads (nth (mod pictures 2) *usbip-test-stream*)))
                       (incf pictures)
                       (usbip-test-answer stream number 0 (apply #'append payloads)
                                          :packets (replace (make-list count :initial-element 0) (mapcar #'length payloads)))))
                    ((= endpoint 1)
                     (usbip-test-answer stream number 0
                                        (apply #'append (mapcar (lambda (k) (make-list (+ k 1) :initial-element k)) (alexandria:iota count)))
                                        :packets (alexandria:iota count :start 1)))
                    ((and in? (= endpoint 3))
                     (unless streaming-since (setq streaming-since (get-internal-real-time)))
                     (destructuring-bind (black pictures) *usbip-test-card-stream*
                       (let ((sent (if (< (- (get-internal-real-time) streaming-since) internal-time-units-per-second) black pictures)))
                         (setq asked (append asked (list number)))
                         (when (> (length asked) 450)
                           (usbip-test-answer stream (pop asked) 0 (nth (mod payloads (length sent)) sent))
                           (incf payloads)))))
                    ((and in? (= endpoint 2) held)
                     (usbip-test-answer stream number 0 '(2 2))
                     (usbip-test-answer stream (shiftf held nil) 0 '(1)))
                    ((and in? (= endpoint 2)) (setq held number))
                    ((= endpoint 2) (usbip-test-answer stream number 0 #() :length (fold-left #'+ 0 (coerce data 'list))))
                    ((= endpoint 5) (write-sequence '(0 0 0 3 0 0) stream) (finish-output stream)))
              (unless (= endpoint 5) (next)))))))))

(defun usbip-test-serve (listener finished? &optional (descriptors *usbip-test-descriptors*))
  "A USB/IP host on LISTENER, one connection after another until FINISHED? returns true: it shares 1-6
(0fd9:0094), which has DESCRIPTORS, and 2-1 (1209:0001), which is in use.  How many times 1-6 was handed over."
  (let ((imports 0))
    (flet ((record (bus-id vendor product interfaces)
             (let ((v (make-array (+ 312 (if interfaces 8 0)) :element-type '(unsigned-byte 8) :initial-element 0)))
               (replace v (map 'vector #'char-code bus-id) :start1 256)
               (replace v (list 0 0 0 1 0 0 0 6 0 0 0 5 (ash vendor -8) (logand vendor 255) (ash product -8) (logand product 255)
                                1 0 239 2 1 1 1 2)
                        :start1 288)
               v)))
      (let next ()
        (unless (funcall finished?)
          (let ((socket (handler-case (funcall (sock "SOCKET-ACCEPT") listener) (error () nil))))
            (if (null socket)
                (sleep 0.02)
                (unwind-protect
                     (let ((stream (funcall (sock "SOCKET-MAKE-STREAM") socket :input t :output t :buffering :full
                                                                               :element-type '(unsigned-byte 8) :timeout 60))
                           (request (make-array 8 :element-type '(unsigned-byte 8)))
                           (name (make-array 32 :element-type '(unsigned-byte 8))))
                       (ignore-errors
                        (read-sequence request stream)
                        (cond ((= (aref request 3) 5)
                               (write-sequence '(1 #x11 0 5 0 0 0 0 0 0 0 2) stream)
                               (write-sequence (record "1-6" #x0fd9 #x0094 t) stream)
                               (write-sequence (record "2-1" #x1209 #x0001 t) stream)
                               (finish-output stream))
                              (t
                               (read-sequence name stream)
                               (let ((free? (= (aref name 0) (char-code #\1))))
                                 (write-sequence (list 1 #x11 0 3 0 0 0 (if free? 0 2)) stream)
                                 (when free?
                                   (incf imports)
                                   (write-sequence (record "1-6" #x0fd9 #x0094 nil) stream))
                                 (finish-output stream)
                                 (when free? (usbip-test-transfers stream descriptors)))))))
                  (ignore-errors (funcall (sock "SOCKET-CLOSE") socket)))))
          (next))))
    imports))

(test usbip-camera
  "D212: CAMERA-SNAPSHOT from a host thread that plays a camera (USBIP-TEST-SERVE).  It takes the first picture that
is whole, not the one the stream was joined in nor one with an error, over a transfer's end and without its
padding, at the setting whose packets a host can pass on; it stops the stream.  A camera that is attached
stays so, one that is not is given back; a size the camera lacks is an error that names those it has, and one
that no camera can have a TYPE-ERROR.  A camera that stops in the middle of a stream is an error of its own,
for which the seven transfers it left unanswered are taken back, and no other; it stays attached."
  (require :sb-bsd-sockets)
  (setq *usbip-test-settings* '() *usbip-test-unanswered* '() *usbip-test-cancelled* '())
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let* ((finished nil)
           (host (sb-thread:make-thread (lambda () (usbip-test-serve listener (lambda () finished))) :name "USB/IP host"))
           (output
             (unwind-protect
                  (boot-split
                   `((in-package "DJOS-CL-USER")
                     (djos-system::network-start)
                     (format t "~&BORROWED ~S ~S~%" (djos-system::camera-snapshot :name "0fd9:0094" :port ,port) (djos-system::usb-devices))
                     (djos-system::usbip-attach "0fd9:0094" :port ,port)
                     (format t "~&ATTACHED ~S ~D~%" (djos-system::camera-snapshot) (length (djos-system::usb-devices)))
                     (format t "~&SIZE ~A~%" (handler-case (djos-system::camera-snapshot :width 640 :height 480)
                                               (djos-system::camera-size-unsupported (e) (princ-to-string e))))
                     (format t "~&TYPE ~S~%" (handler-case (djos-system::camera-snapshot :width 0) (type-error (e) (type-error-datum e))))
                     (format t "~&STOPPED ~A ~D~%" (handler-case (djos-system::camera-snapshot)
                                                     (djos-system::camera-stopped (e) (princ-to-string e)))
                             (length (djos-system::usb-devices)))
                     (format t "~&TOO LARGE ~S~%" (djos-system::camera-choose-alternate '((1 129 16384)) 100))
                     (format t "~&REPORTS ~{~A~^ ~}~%"
                             (mapcar (lambda (type) (princ-to-string (make-condition type :camera "X")))
                                     '(djos-system::camera-setting-unsupported djos-system::camera-picture-incomplete)))
                     (format t "~&FREE ~S~%" (djos-system::holding-mutex? djos-system::*camera-lock*)))
                   :timeout 60 :qemu-arguments *qemu-network-arguments*)
               (setq finished t))))
      (is (eql 2 (sb-thread:join-thread host :default :timeout :timeout 70)))
      (funcall (sock "SOCKET-CLOSE") listener)
      (is (equal '(0 1 0 1 0 1) *usbip-test-settings*))
      (is (= 7 (length *usbip-test-unanswered*)))
      (is (equal (sort (copy-list *usbip-test-unanswered*) #'<) (sort (copy-list *usbip-test-cancelled*) #'<)))
      (check-guest-lines output
                         "BORROWED #(255 216 255 5 6 7 255 217) NIL"
                         "ATTACHED #(255 216 255 5 6 7 255 217) 1"
                         "SIZE USB device Test Camera sends no motion JPEG of 640x480; it has 1280x720."
                         "TYPE 0"
                         "STOPPED Camera Test Camera has stopped sending. 1"
                         "TOO LARGE NIL"
                         "REPORTS Camera X has no setting that a USB/IP host can pass on. Camera X sent no whole picture."
                         "FREE NIL"))))

(test usbip-capture-card
  "D213: CAMERA-SNAPSHOT from a host thread that plays a capture card with a bulk endpoint, *USBIP-TEST-CARD-STREAM*.  The
black pictures that come first are read and thrown away, and so is one with an error; 512 transfers are always
under way, or the card would stop, and are all taken back; the commit is as long as the card's offer, not as
its version says.  An attached card gives a second picture, from a new stream."
  (require :sb-bsd-sockets)
  (setq *usbip-test-commits* '() *usbip-test-settings* '() *usbip-test-cancelled* '())
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let* ((finished nil)
           (host (sb-thread:make-thread (lambda () (usbip-test-serve listener (lambda () finished) *usbip-test-card-descriptors*))
                                        :name "USB/IP host"))
           (output
             (unwind-protect
                  (boot-split
                   `((in-package "DJOS-CL-USER")
                     (djos-system::network-start)
                     (flet ((peek (&rest options)
                              (apply #'djos-system::camera-snapshot :name "0fd9:0094" :width 1920 :height 1080 options)))
                       (format t "~&BORROWED ~S ~S~%" (peek :port ,port) (djos-system::usb-devices))
                       (djos-system::usbip-attach "0fd9:0094" :port ,port)
                       (format t "~&ATTACHED ~S ~S ~D~%" (peek) (peek) (length (djos-system::usb-devices))))
                     (format t "~&SIZE ~A~%" (handler-case (djos-system::camera-snapshot)
                                               (djos-system::camera-size-unsupported (e) (princ-to-string e)))))
                   :timeout 60 :qemu-arguments *qemu-network-arguments*)
               (setq finished t))))
      (is (eql 2 (sb-thread:join-thread host :default :timeout :timeout 70)))
      (funcall (sock "SOCKET-CLOSE") listener)
      (is (equal '(26 26 26) *usbip-test-commits*))
      (is (eq '() *usbip-test-settings*))
      (is (= (* 3 512) (length *usbip-test-cancelled*)))
      (check-guest-lines output
                         "BORROWED #(255 216 7 8 255 217) NIL"
                         "ATTACHED #(255 216 7 8 255 217) #(255 216 7 8 255 217) 1"
                         "SIZE USB device Test Card sends no motion JPEG of 1280x720; it has 1920x1080."))))

(test usbip-client
  "D211: USB devices of the host over USB/IP, from a host thread that plays one (USBIP-TEST-SERVE).  The guest
lists what is shared, attaches the devices that QEMU's setting opt/djos/usb names, as the listener does, one of
which is not shared, and USB-DEVICES describes the other; transfers of each kind, answers out of order, a transfer taken back, a stall;
detaching and attaching again; an answer that breaks off is an error, after which the device is gone."
  (require :sb-bsd-sockets)
  (multiple-value-bind (listener port) (tcp-server-socket)
    (let* ((finished nil)
           (host (sb-thread:make-thread (lambda () (usbip-test-serve listener (lambda () finished))) :name "USB/IP host"))
           (output
             (unwind-protect
                  (boot-split
                   `((in-package "DJOS-CL-USER")
                     (defmacro reason (&body body)
                       "The text of the error that BODY signals."
                       `(handler-case (progn ,@body) (error (e) (princ-to-string e))))
                     (djos-system::network-start)
                     (format t "~&SHARED ~S~%" (mapcar (lambda (d) (list (getf d :bus-id) (getf d :vendor) (getf d :product) (getf d :speed)))
                                                       (djos-system::usbip-list :port ,port)))
                     (format t "~&SETTINGS ~S ~S~%" (djos-system::qemu-setting "opt/djos/usb") (djos-system::qemu-setting "opt/djos/none"))
                     (format t "~&SEVERAL ~A~%" (reason (djos-system::usbip-attach nil :port ,port)))
                     (format t "~&ABSENT ~A~%" (reason (djos-system::usbip-attach "1234:5678" :port ,port)))
                     (format t "~&BUSY ~A~%" (reason (djos-system::usbip-attach "2-1" :port ,port)))
                     (djos-system::usbip-boot-attach :port ,port)
                     (format t "~&DEVICES ~S~%" (djos-system::usb-devices))
                     (let ((d (first djos-system::*usbip-devices*)))
                       (format t "~&STALL ~A~%" (reason (djos-system::usbip-control d #x80 #x99 0 0 8)))
                       (format t "~&ISOCHRONOUS ~S~%"
                               (multiple-value-list
                                (djos-system::usbip-wait d (djos-system::usbip-submit d #x81 3072 :packets '(1024 1024 1024)))))
                       (let* ((one (djos-system::usbip-submit d #x82 8)) (two (djos-system::usbip-submit d #x82 8)))
                         (format t "~&ORDER ~S ~S~%" (djos-system::usbip-wait d one) (djos-system::usbip-wait d two)))
                       (format t "~&OUT ~S~%"
                               (djos-system::usbip-wait d (djos-system::usbip-submit d 2 100000 :data (make-array 100000 :element-type '(unsigned-byte 8)
                                                                                                                 :initial-element 3))))
                       (let ((silent (djos-system::usbip-submit d #x84 8)))
                         (format t "~&SILENT ~S ~S ~S~%" (djos-system::usbip-wait d silent :timeout 1/2)
                                 (djos-system::usbip-cancel d silent) (djos-system::usbip-device/replies d))))
                     (format t "~&DETACHED ~S ~S~%" (djos-system::usbip-detach) (djos-system::usb-devices))
                     (djos-system::usbip-attach "1-6" :port ,port)
                     (let* ((d (first djos-system::*usbip-devices*)) (n (djos-system::usbip-submit d #x85 8)))
                       (format t "~&BROKEN ~A~%" (reason (djos-system::usbip-wait d n)))
                       (format t "~&GONE ~S ~A~%" (djos-system::usb-devices) (reason (djos-system::usbip-submit d #x85 8)))
                       (format t "~&HELD ~S~%" (mapcar #'djos-system::holding-mutex?
                                                       (list (djos-system::usbip-device/send-lock d) (djos-system::usbip-device/receive-lock d))))))
                   :timeout 60
                   :qemu-arguments (list* "-fw_cfg" "name=opt/djos/usb,string=1234:5678 0fd9:0094" *qemu-network-arguments*))
               (setq finished t))))
      (is (eql 2 (sb-thread:join-thread host :default :timeout :timeout 70)))
      (funcall (sock "SOCKET-CLOSE") listener)
      (check-guest-lines output
                         "SHARED ((\"1-6\" 4057 148 :SUPER) (\"2-1\" 4617 1 :SUPER))"
                         "SETTINGS \"1234:5678 0fd9:0094\" NIL"
                         "SEVERAL USB/IP: the host shares several USB devices; name one of 1-6, 2-1."
                         "ABSENT USB/IP: the host shares no USB device 1234:5678."
                         "BUSY USB/IP: the host did not hand over 2-1: it is in use."
                         "DJOS: USB: USB/IP: the host shares no USB device 1234:5678."
                         "DJOS: USB: attached Test Camera (0fd9:0094) from 10.0.2.2"
                         "DEVICES ((:HOST \"10.0.2.2\" :BUS-ID \"1-6\" :SPEED :SUPER :VENDOR 4057 :PRODUCT 148 :NAME \"Test Camera\" :INTERFACES ((14 1 0 0) (14 2 0 1)) :KIND :OTHER))"
                         "STALL USB device Test Camera: control request 153 failed (-32)."
                         "ISOCHRONOUS (#(0 1 1 2 2 2) 0 ((1 0) (2 0) (3 0)))"
                         "ORDER #(1) #(2 2)" "OUT 300000" "SILENT NIL T NIL" "DETACHED 1 NIL"
                         "BROKEN USB/IP: the host ended the connection." "GONE NIL TCP connection" "HELD (NIL NIL)"))))

(test printer-identity-lifetime
  "Printer IDs survive moves without keeping transient objects alive or sharing circle labels."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (let* ((x (list 1)) (id (djos-system::object-identity x))
                    (weak (djos-system::join-thread
                           (djos-system::make-thread
                            (lambda ()
                              (let ((temp (vector 1)))
                                (djos-system::object-identity temp)
                                (dotimes (i 2000) (djos-system::object-identity (list i)))
                                (djos-system::make-weak-pointer temp)))))))
               (djos-system::%gc 3)
               (format t "~&IDENTITIES ~S ~S~%" (= id (djos-system::object-identity x))
                       (null (djos-system::weak-pointer-value weak)))
               (setf (cdr x) x)
               (let ((*print-circle* t) (*print-pretty* nil))
                 (format t "~&CIRCLES ~A ~S~%" x x)))))))
    (is (search "IDENTITIES T T" output) "~A" output)
    (is (search "CIRCLES #1=(1 . #1#) #1=(1 . #1#)" output) "~A" output)))

(test tcp-background-timers
  "A silent fake NIC never ACKs. No NET-WAIT runs and another connection stays locked."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (let* ((nic (djos-system::make-nic "silent" 1 nil nil 0))
                    (net (djos-system::make-interface nic 1 1 #xffffffff 0 0))
                    (c (djos-system::make-tcb net 1234 2 80))
                    (busy (djos-system::make-tcb net 1235 2 80))
                    (sent 0))
               (setq djos-system::*interface* net)
               (setf (djos-system::nic/receive-fn nic) (lambda (n) (declare (ignore n)) nil)
                     (djos-system::nic/send-fn nic) (lambda (n frame) (declare (ignore n frame)) (incf sent))
                     (gethash 2 (djos-system::network-interface/arp net)) 2
                     (djos-system::tcb/local c) 1 (djos-system::tcb/state c) :established
                     (djos-system::tcb/snd-wnd c) 4096 (djos-system::tcb/rto c) 50)
               (djos-system::call-with-net net
                 (lambda () (djos-system::%tcp-register c) (djos-system::%tcp-register busy)))
               (djos-system::tcp-write c #(42))
               (djos-system::call-with-mutex (djos-system::tcb/lock busy) (lambda () (sleep 1/2)))
               (djos-system::call-with-net net
                 (lambda ()
                   (format t "~&TIMER-RETRY ~S~%" (> sent 1))
                   (djos-system::call-with-tcp busy (lambda () (djos-system::%tcp-end busy nil)))))
               (djos-system::tcp-abort c)
               (sleep 1/5)
               (format t "~&TIMER-IDLE ~S~%" (null (djos-system::network-interface/timer net)))))
           :qemu-arguments '("-smp" "2"))))
    (is (search "TIMER-RETRY T" output) "~A" output)
    (is (search "TIMER-IDLE T" output) "~A" output)))

(test network-threads
  "D104: four guest threads (on two CPUs) accept from one listener and serve twelve host connections
made at once, each uploading 50000 bytes to its FIN and getting the count back, while a fifth
thread pings the gateway: the interface's lock keeps the stack whole."
  (require :sb-bsd-sockets)
  (let* ((port (unused-tcp-port))
         (clients
           (mapcar (lambda (k)
                     (sb-thread:make-thread
                      (lambda ()
                        (let ((deadline (+ (get-internal-real-time) (* 300 internal-time-units-per-second))))
                          (let next ()
                            (let ((a (host-tcp-exchange port (pattern-octets 50000 13 5) :half-close t)))
                              (cond ((and (vectorp a) (plusp (length a))) (octets-string a))
                                    (t (sleep (+ 0.5 (* 0.05 k)))
                                       (if (> (get-internal-real-time) deadline) nil (next))))))))
                      :name (format nil "network-threads client ~D" k)))
                   (integer-range 0 12)))
         (output
           (boot-split
            '((in-package "DJOS-CL-USER")
              (defvar *active* 0)
              (defvar *most* 0)
              (defvar *count-lock* (djos-system::make-mutex))
              (defun count-active (delta)
                (djos-system::call-with-mutex *count-lock*
                  (lambda () (setq *active* (+ *active* delta) *most* (max *most* *active*)))))
              (defun serve-uploads (l n)
                (let ((buffer (make-array 8192 :element-type '(unsigned-byte 8))) (served 0))
                  (dotimes (k n served)
                    (let ((c (djos-system::tcp-accept l :timeout 300)) (total 0) (bad 0))
                      (when c
                        (count-active 1)
                        (do ((m (djos-system::tcp-read c buffer) (djos-system::tcp-read c buffer))) ((zerop m))
                          (dotimes (i m) (unless (= (aref buffer i) (mod (+ (* 13 (+ total i)) 5) 256)) (incf bad)))
                          (incf total m))
                        (djos-system::tcp-write c (map '(vector (unsigned-byte 8)) #'char-code
                                                       (format nil "GOT ~D ~D~%" total bad)))
                        (djos-system::tcp-close c)
                        (count-active -1)
                        (incf served))))))
              (djos-system::network-start)
              (let* ((l (djos-system::tcp-listen 7000 :backlog 16))
                     (pinger (djos-system::make-thread
                              (lambda () (let ((*standard-output* (make-broadcast-stream)))
                                           (djos-system::ping "10.0.2.2" :count 8 :timeout 2)))))
                     (workers (list (djos-system::make-thread (lambda () (serve-uploads l 3)))
                                    (djos-system::make-thread (lambda () (serve-uploads l 3)))
                                    (djos-system::make-thread (lambda () (serve-uploads l 3)))
                                    (djos-system::make-thread (lambda () (serve-uploads l 3))))))
                (format t "~&NWORKERS ~S~%" (mapcar (lambda (w) (djos-system::join-thread w :default :failed)) workers))
                (format t "~&NPINGS ~S~%" (djos-system::join-thread pinger :default :failed))
                (format t "~&NMOST ~D~%" *most*)
                (djos-system::tcp-unlisten l)))
            :timeout 600
            :qemu-arguments (list "-smp" "2"
                                  "-netdev" (format nil "user,id=net0,hostfwd=tcp:127.0.0.1:~D-:7000" port)
                                  "-device" "virtio-net-pci,netdev=net0,disable-legacy=on")))
         (answers (mapcar (lambda (c) (sb-thread:join-thread c :default :timeout)) clients)))
    (flet ((has (s)
             "Check for S in the concurrent network workers' log, showing its tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "NWORKERS (3 3 3 3)")
      (let ((pings (output-number "NPINGS" output)) (most (output-number "NMOST" output)))
        (is (and pings (>= pings 6)) "~A of 8 pings answered" pings)
        (is (and most (>= most 2)) "at most ~A connections were served at once" most)
        (format t "~&; network-threads: ~A pings, ~A connections at once~%" pings most)))
    (is (every (lambda (a) (equal a (format nil "GOT 50000 0~%"))) answers) "answers: ~S" answers)))

;;; ---- block devices (M6): virtio-blk on a raw disk file

(defun test-disk-byte (sector offset)
  "Return the expected byte at OFFSET in SECTOR of a test disk.  Vary both coordinates
so the guest can detect shifted reads as well as wrong data within a sector."
  (mod (+ (* sector 7) offset) 251))

(defun check-virtio-blk (device-options interrupts)
  "Boots with a virtio-blk disk (-device virtio-blk-pci with DEVICE-OPTIONS added) and checks that the
target reads sectors the host wrote (one, and 300 across request boundaries), writes sectors and
flushes, its requests completing by INTERRUPTS (\"MSI-X\" or \"INTx\"); the host then finds the writes
in the disk file."
  (let ((file (merge-pathnames (format nil "djos-blk-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory)))
        (sectors 4096))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (let ((sector (make-array 512 :element-type '(unsigned-byte 8))))
        (dotimes (s sectors)
          (dotimes (j 512) (setf (aref sector j) (test-disk-byte s j)))
          (write-sequence sector out))))
    (unwind-protect
         (let ((output (boot-split
                        '((in-package "DJOS-CL-USER")
                          (defun expected (s j) (mod (+ (* s 7) j) 251))
                          (let* ((devices (djos-system::block-devices)) (d (first devices)))
                            (format t "~&DEVICES ~D SECTORS ~D~%" (length devices) (djos-system::block-device/sectors d))
                            (let ((a (djos-system::block-read d 0 1)) (b (djos-system::block-read d 100 300)))
                              (format t "~&READ-1 ~:[BAD~;OK~]~%"
                                      (dotimes (j 512 t) (unless (= (aref a j) (expected 0 j)) (return nil))))
                              (format t "~&READ-300 ~:[BAD~;OK~] ~D~%"
                                      (dotimes (k (* 300 512) t)
                                        (unless (= (aref b k) (expected (+ 100 (floor k 512)) (mod k 512))) (return nil)))
                                      (length b)))
                            (let ((w (make-array (* 200 512) :element-type '(unsigned-byte 8))))
                              (dotimes (k (length w)) (setf (aref w k) (mod (* k 3) 256)))
                              (format t "~&WROTE ~D~%" (djos-system::block-write d 1000 w))
                              (format t "~&FLUSH ~S~%" (djos-system::block-flush d))
                              (format t "~&READ-BACK ~:[BAD~;OK~]~%" (equalp (djos-system::block-read d 1000 200) w)))
                            (format t "~&OUTSIDE ~S~%" (handler-case (djos-system::block-read d 4095 2) (error () :error)))
                            (let ((vector (djos-system::block-device/vector d)))
                              (format t "~&BLK-VECTOR ~:[NONE~;SOME~] BLK-INTERRUPTS ~:[NONE~;SOME~]~%" (plusp vector)
                                      (and (plusp vector) (plusp (djos-system::interrupt-count vector))))
                              (format t "~&LEVEL-ROUTE ~S UNEXPECTED ~D~%"
                                      (and (plusp vector) (logbitp 31 (djos-system::%mem-ref32 (djos-system::level-route-address vector))))
                                      (djos-system::interrupt-field #.(djos-constants:interrupt-offset :unexpected))))))
                        :timeout 300
                        :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                                              "-device" (format nil "virtio-blk-pci,drive=blk0,disable-legacy=on~A" device-options)))))
           (flet ((has (s)
                    "Require S in the virtio block transfer log, showing the tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "DJOS: block: virtio-blk at ")
             (has "DEVICES 2 SECTORS 4096")              ; and the ESP, AHCI port 0
             (has "READ-1 OK")
             (has "READ-300 OK 153600")
             (has "WROTE 200")
             (has "FLUSH T")
             (has "READ-BACK OK")
             (has "OUTSIDE :ERROR")
             (has "BLK-VECTOR SOME BLK-INTERRUPTS SOME")
             (has (format nil "sectors (2 MiB), ~A vector" interrupts))
             (has (if (equal interrupts "INTx") "LEVEL-ROUTE T UNEXPECTED 0" "LEVEL-ROUTE NIL UNEXPECTED 0"))
             (has "DJOS: compiled code returned"))
           ;; the writes reached the file; the sectors around them are untouched
           (with-open-file (in file :element-type '(unsigned-byte 8))
             (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
               (read-sequence bytes in)
               (is-true (dotimes (k (* 200 512) t)
                     (unless (= (aref bytes (+ (* 1000 512) k)) (mod (* k 3) 256)) (return nil))))
               (is-true (dotimes (j 512 t)
                     (unless (and (= (aref bytes (+ (* 999 512) j)) (test-disk-byte 999 j))
                                  (= (aref bytes (+ (* 1200 512) j)) (test-disk-byte 1200 j)))
                       (return nil)))))))
      (ignore-errors (delete-file file)))))

(test virtio-blk
  "Check virtio-blk transfers with MSI-X completion (D49).  Read host patterns across
request boundaries, then verify the guest's flushed writes in the backing file."
  (check-virtio-blk "" "MSI-X"))

(test virtio-blk-intx
  "virtio-blk without MSI-X (vectors=0) on its INTx line, level-triggered (D98): QEMU's q35 has OVMF set
the line to ISA IRQ 11, which the MADT overrides to level, active high; the kernel masks the line at
each interrupt and the driver unmasks it after reading the ISR status.  No interrupt goes unhandled."
  (check-virtio-blk ",vectors=0" "INTx"))

;;; ---- GPT and FAT32 (M6): a disk written by disk-image.lisp, mounted, changed, checked again

(defun fat-test-pattern (n)
  "Return an N-byte test file whose byte at index I is 13 times I modulo 256, for
byte-for-byte checks after the file passes through a volume or guest program."
  (let ((v (make-array n :element-type '(unsigned-byte 8)))) (dotimes (i n v) (setf (aref v i) (mod (* i 13) 256)))))

(test disk-discovery
  "Unformatted media are quiet. Report failures and continue at the next partition."
  (let ((output
          (boot-split
           '((let* ((buffer (djos-system::%dma-allocate 4096))
                    (disk (djos-system::make-block-device "probe" nil 128 t 0 nil buffer))
                    (bad nil))
               (setf (djos-system::block-device/request-fn disk)
                     (lambda (d type sector bytes)
                       (declare (ignore d type))
                       (when (eql sector bad) (error "read failed"))
                       (dotimes (i bytes) (djos-system::%mem-set8 (+ buffer i) 0))
                       (when (= sector 64)
                         (djos-system::%mem-set8 (+ buffer 510) #x55)
                         (djos-system::%mem-set8 (+ buffer 511) #xAA)
                         (dotimes (i 8)
                           (djos-system::%mem-set8 (+ buffer 82 i) (char-code (char "FAT32   " i)))))))
               (format t "~&BLANK ~S~%" (with-output-to-string (*standard-output*)
                                           (djos-system::discover-partitions disk)))
               (setq bad 1)
               (djos-system::discover-partitions disk)
               (setq bad 32)
               (let ((p (find-if #'djos-system::discover-volume-kind
                                 (list (djos-system::make-partition disk 1 32 32 nil nil nil)
                                       (djos-system::make-partition disk 2 64 32 nil nil nil)))))
                 (format t "~&FOUND ~D~%" (djos-system::partition/index p))))))))
    (is (search "BLANK \"\"" output))
    (is (search "probe: reading partition table: read failed" output))
    (is (search "probe: partition 1 at sector 32: read failed" output))
    (is (search "FOUND 2" output))))

(test binary-file-ranges
  "Bound prefix reads and measure the cost of two buffered append commits."
  (uiop:with-temporary-file (:pathname file :type "img")
    (djos-disk-image:write-disk-image file (list (cons "BIG.BIN" (fat-test-pattern 1048576))) :size-mib 64)
    (let ((output
            (boot-split
             '((djos-system::mount 0)
               (defun used-bytes ()
                 (+ (djos-system::%generation-bytes 0) (djos-system::%generation-bytes 1)
                    (djos-system::%generation-bytes 2) (djos-system::%generation-bytes 3)))
               (djos-system::%gc 3)
               (let* ((disk (djos-system::resolve-block-device 0))
                      (path "/djos/BIG.BIN")
                      (buf (make-array 32 :element-type '(unsigned-byte 8)))
                      (reads (djos-system::block-device/reads disk))
                      (heap (used-bytes)))
                 (with-open-file (s path :element-type '(unsigned-byte 8))
                   (read-sequence buf s)
                   (let ((sectors (- (djos-system::block-device/reads disk) reads)))
                     (format t "~&PREFIX ~D ~D BOUNDED ~S~%" sectors (- (used-bytes) heap)
                             (and (< sectors 128) (= (file-position s) 32) (listen s))))
                   (file-position s 16380)
                   (format t "~&WINDOW ~D ~D ~D " (read-sequence buf s :start 1 :end 10)
                           (aref buf 1) (aref buf 9))
                   (file-position s :end)
                   (format t "~S~%" (read-byte s nil :end))
                   (file-position s :start)
                   (format t "~&REWIND ~S ~D ~D~%" (file-position s 1048577) (read-byte s) (read-byte s)))
                 (djos-system::%gc 3)
                 (let ((r (djos-system::block-device/reads disk))
                       (w (djos-system::block-device/writes disk))
                       (h (used-bytes)))
                   (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :append)
                     (write-byte 42 s)
                     (write-sequence #(43 44) s)
                     (force-output s)
                     (format t "~&UNCOMMITTED ~D~%" (djos-system::file-size path))
                     (finish-output s)
                     (write-byte 45 s))
                   (format t "~&APPEND ~D ~D ~D~%" (- (djos-system::block-device/reads disk) r)
                           (- (djos-system::block-device/writes disk) w) (- (used-bytes) h)))
                 (with-open-file (s path :element-type '(unsigned-byte 8))
                   (file-position s 1048575)
                   (format t "~&TAIL ~D ~D ~S~%" (file-length s) (read-sequence buf s)
                           (subseq buf 0 5))))
               (djos-system::unmount))
             :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                                   "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))))
      (dolist (tag '("PREFIX " "APPEND "))
        (let ((at (search tag output)))
          (when at (write-line (subseq output at (position #\Newline output :start at))))))
      (is (search "BOUNDED T" output))
      (is (search "WINDOW 10 204 52 :END" output))
      (is (search "REWIND NIL 0 13" output))
      (is (search "UNCOMMITTED 1048576" output))
      (is (search "TAIL 1048580 5 #(243 42 43 44 45)" output)))))

(test room-report
  "ROOM reports both spaces, counts an allocated byte vector and respects the detail level."
  (let ((output
          (boot-split
           '((defvar *room-payload* (make-array 1048576 :element-type '(unsigned-byte 8)))
             (let ((bins (make-array #.djos-constants:+room-slots+ :initial-element 0)))
               (djos-system::%with-kernel-lock (djos-system::%heap-usage bins))
               (multiple-value-bind (bytes count rows) (djos-system::room-dynamic bins)
                 (format t "~&CENSUS ~S~%"
                         (and (plusp count) (> bytes (length *room-payload*))
                              (= bytes (let sum ((i #.djos-constants:+room-type-slots+) (total 0))
                                         (if (= i (length bins)) total
                                             (sum (+ i 4) (+ total (svref bins i) (svref bins (1+ i)))))))
                              (>= (svref bins #.(* 2 (djos-constants:widetag :simple-array-unsigned-byte-8)))
                                  (length *room-payload*))
                              (every (lambda (row) (and (plusp (first row)) (plusp (second row)))) rows)))))
             (format t "~&VALUES ~S~%" (multiple-value-list (room)))
             (let ((short (with-output-to-string (*standard-output*) (room nil)))
                   (full (with-output-to-string (*standard-output*) (room t))))
               (format t "~&DETAIL ~S ~S ~D~%"
                       (and (search "Control stack usage" short) (not (search "Breakdown" short)))
                       (and (search "code 64 KiB to <1 MiB" full)
                            (not (null (search "simple-array-unsigned-byte-8" full))))
                       (djos-system::gc-verify))))
           :qemu-arguments '("-smp" "2"))))
    (is (search "CENSUS T" output) "~A" output)
    (is (search "Dynamic space usage is:" output))
    (is (search "0 nursery" output))
    (is (search "3 old" output))
    (is (search "Free for DMA or code:" output))
    (is (search "dynamic objects (space total)" output))
    (is (search "code objects" output))
    (is (search "immobile objects (space total)" output))
    (is (search "VALUES NIL" output))
    (is (search "DETAIL T T 0" output) "~A" output)))

(test pathname-captures
  "Backtrack greedily without losing empty captures or reversing nested matches."
  (let ((output
          (boot-split
           '((format t "~&GLOB ~S~%"
                     (nth-value 1 (djos-system::glob-match "*a*b*" "xAyazB")))
             (format t "~&DIR ~S~%"
                     (nth-value 1
                       (djos-system::directory-match
                        '(:absolute "src" "a" "b" "lib" "tail")
                        '(:absolute "s*" :wild-inferiors "lib" :wild :wild-inferiors))))
             (format t "~&MISS ~S~%"
                     (djos-system::glob-match "*z" (make-string 10000 :initial-element #\a)))))))
    (is (search "GLOB (\"xAy\" \"z\" \"\")" output))
    (is (search "DIR (\"rc\" (\"a\" \"b\") \"tail\" NIL)" output))
    (is (search "MISS NIL" output))))

(test concurrent-file-commits
  "Two independently dirty streams race to create the same file. Exactly one wins."
  (let ((output
          (boot-split
           '((let* ((go-now nil)
                    (writers
                      (mapcar (lambda (text)
                                (let ((s (open "/race" :direction :output :if-exists :supersede)))
                                  (write-string text s)
                                  (djos-system::make-thread
                                   (lambda ()
                                     (let wait () (unless go-now (djos-system::thread-yield) (wait)))
                                     (handler-case (progn (close s) text)
                                       (file-error () (close s :abort t) nil))))))
                              '("first" "second"))))
               (setq go-now t)
               (let ((winners (remove nil (mapcar #'djos-system::join-thread writers))))
                 (format t "~&WINNER ~D ~S~%" (length winners)
                         (equal winners (list (with-open-file (s "/race") (read-line s))))))))
           :qemu-arguments '("-smp" "2"))))
    (is (search "WINNER 1 T" output) "~A" output)))

(test fat32-volume
  "The target finds the GPT of a disk the host wrote, mounts its FAT32 volume at /djos/ and through
the CL file functions lists, reads and loads files (long names too), writes files and directories,
renames and deletes; after the unmount the host finds the changes with its own FAT reader, both FATs
equal and the volume marked clean."
  (let ((file (merge-pathnames (format nil "djos-fat-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (djos-disk-image:write-disk-image
     file (list (cons "README.TXT" (map 'vector #'char-code (format nil "hello from the host~%second line~%")))
                (cons "src/hello.lisp" (map 'vector #'char-code "(defun fat-hello () (list :hello 42))"))
                (cons "A Long File Name.text" (map 'vector #'char-code "long"))
                (cons "BIG.BIN" (fat-test-pattern 100000)))
     :size-mib 64)
    (unwind-protect
         (let ((output (boot-split
                        '((in-package "DJOS-CL-USER")
                          (format t "~&MOUNTED ~A~%" (djos-system::mount 0))
                          (djos-system::disks)
                          ;; OVMF writes NvVars on the ESP of a disk it finds
                          (format t "~&TOP ~S~%" (remove "/djos/NvVars" (mapcar #'namestring (directory "/djos/*.*")) :test #'string=))
                          (format t "~&SRC ~S~%" (mapcar #'namestring (directory "/djos/src/*.lisp")))
                          (format t "~&ALL ~D~%" (length (remove "NvVars" (directory "/djos/**/*.*") :key #'pathname-name :test #'equal)))
                          (with-open-file (s "/djos/readme.txt") (format t "~&README ~S ~S~%" (read-line s) (read-line s)))
                          (let* ((disk (djos-system::resolve-block-device 0))
                                 (before (djos-system::block-device/reads disk)))
                            (format t "~&CACHED ~S ~D~%"
                                    (and (probe-file "/djos/A LONG File Name.text")
                                         (not (probe-file "/djos/notes2.txt")))
                                    (- (djos-system::block-device/reads disk) before)))
                          (format t "~&LONG ~S~%" (with-open-file (s "/djos/a long file name.TEXT") (read-line s)))
                          (dolist (path '("/commit.txt" "/djos/commit.txt"))
                            (flet ((save-text (text action)
                                     (catch 'abort-write
                                       (with-open-file (s path :direction :output :if-exists :supersede)
                                         (write-string text s)
                                         (when (eq action :flush)
                                           (finish-output s) (write-string "extra" s))
                                         (when action (throw 'abort-write nil)))))
                                   (contents () (with-open-file (s path) (read-line s nil :empty))))
                              (save-text "partial" :abort)
                              (let ((absent (null (probe-file path))))
                                (save-text "original" nil)
                                (save-text "partial" :abort)
                                (let ((old (contents)))
                                  (with-open-file (idle path :direction :io :if-exists :overwrite)
                                    (save-text "new" :flush))
                                  (let ((new (contents)))
                                    (with-open-file (s path :direction :output :if-exists :supersede))
                                    (format t "~&COMMIT ~A ~S ~S ~S ~S~%" path absent old new (contents)))))
                              (let ((stale (open path :direction :output :if-exists :supersede)))
                                (write-string "old" stale)
                                (finish-output stale)
                                (write-string "stale" stale)
                                (with-open-file (fresh (if (string= path "/commit.txt") path "/djos/COMMIT.TXT")
                                                       :direction :output :if-exists :supersede)
                                  (write-string "OLD" fresh))
                                (format t "~&STALE ~A ~S ~S ~S~%" path
                                        (handler-case (finish-output stale) (file-error () :conflict))
                                        (handler-case (close stale) (file-error () :conflict))
                                        (contents))
                                (close stale :abort t))
                              (delete-file path)))
                          (with-open-file (s "/djos/BIG.BIN" :element-type '(unsigned-byte 8))
                            (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
                              (read-sequence v s)
                              (format t "~&BIG ~D ~:[BAD~;OK~]~%" (length v)
                                      (dotimes (i (length v) t) (unless (= (aref v i) (mod (* i 13) 256)) (return nil))))))
                          (let ((*package* (find-package "COMMON-LISP-USER"))) (load "/djos/src/hello.lisp"))
                          (format t "~&LOADED ~S~%" (funcall (find-symbol "FAT-HELLO" "COMMON-LISP-USER")))
                          (ensure-directories-exist "/djos/out/deeper/")
                          (with-open-file (s "/djos/out/Result File.txt" :direction :output)
                            (format s "written on DJOS~%~A~%" (make-string 3000 :initial-element #\x)))
                          (with-open-file (s "/djos/NOTES.TXT" :direction :output) (write-line "upper" s))
                          (with-open-file (s "/djos/notes2.txt" :direction :output) (write-line "lower" s))
                          (with-open-file (s "/djos/out/deeper/data.bin" :direction :output :element-type '(unsigned-byte 8))
                            (dotimes (i 70000) (write-byte (mod i 251) s)))
                          (with-open-file (s "/djos/NOTES.TXT" :direction :output :if-exists :supersede) (write-line "replaced" s))
                          (rename-file "/djos/README.TXT" "/djos/out/readme-moved.txt")
                          (delete-file "/djos/BIG.BIN")
                          (format t "~&PROBE ~S ~S ~S~%" (and (probe-file "/djos/BIG.BIN") t) (and (probe-file "/djos/out/readme-moved.txt") t)
                                  (and (probe-file "/djos/out/") t))
                          (format t "~&DATE ~:[NONE~;SOME~]~%" (file-write-date "/djos/notes2.txt"))
                          (format t "~&NOFILE ~S~%" (handler-case (with-open-file (s "/djos/missing.txt") (read-line s)) (file-error () :file-error)))
                          (format t "~&AFTER ~S~%" (mapcar #'namestring (directory "/djos/out/**/*.*")))
                          (djos-system::unmount))
                        :timeout 300
                        :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                                              "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))))
           (flet ((has (s)
                    "Require S in the guest FAT32 test log, showing the tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "DJOS: mounted virtio-blk at ")
             (has "MOUNTED /djos/")
             (has "TOP (\"/djos/A Long File Name.text\" \"/djos/BIG.BIN\" \"/djos/README.TXT\")")
             (has "SRC (\"/djos/src/hello.lisp\")")
             (has "ALL 4")
             (has "README \"hello from the host\" \"second line\"")
             (has "CACHED T 0")
             (has "LONG \"long\"")
             (has "BIG 100000 OK")
             (has "COMMIT /commit.txt T \"original\" \"new\" :EMPTY")
             (has "COMMIT /djos/commit.txt T \"original\" \"new\" :EMPTY")
             (has "STALE /commit.txt :CONFLICT :CONFLICT \"OLD\"")
             (has "STALE /djos/commit.txt :CONFLICT :CONFLICT \"OLD\"")
             (has "LOADED (:HELLO 42)")
             (has "PROBE NIL T T")
             (has "DATE SOME")
             (has "NOFILE :FILE-ERROR")
             (has "AFTER (\"/djos/out/Result File.txt\" \"/djos/out/deeper/data.bin\" \"/djos/out/readme-moved.txt\")")
             (has "DJOS: unmounted /djos/")
             (has "DJOS: compiled code returned"))
           (let ((disk (with-open-file (in file :element-type '(unsigned-byte 8))
                         (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))))
             (flet ((text (path)
                      "Read PATH from the guest-modified disk as text, or NIL when absent."
                      (let ((b (djos-disk-image:read-disk-file disk path))) (and b (map 'string #'code-char b)))))
               (is (djos-disk-image:gpt-valid? disk))
               (is (equal (text "out/Result File.txt")
                          (format nil "written on DJOS~%~A~%" (make-string 3000 :initial-element #\x))))
               (is (equal (text "NOTES.TXT") (format nil "replaced~%")))
               (is (equal (text "NOTES2.TXT") (format nil "lower~%")))
               (is (equal (text "out/readme-moved.txt") (format nil "hello from the host~%second line~%")))
               (is (null (djos-disk-image:read-disk-file disk "README.TXT")))
               (is (null (djos-disk-image:read-disk-file disk "BIG.BIN")))
               (is (equalp (djos-disk-image:read-disk-file disk "out/deeper/data.bin")
                           (let ((v (make-array 70000 :element-type '(unsigned-byte 8)))) (dotimes (i 70000 v) (setf (aref v i) (mod i 251)))))))
             ;; both FATs equal, the volume clean (FAT entry 1 bit 27 set, boot sector byte #x41 bit 0 clear)
             (let* ((base (* djos-disk-image:+esp-first-lba+ 512))
                    (reserved (djos-disk-image::get-integer disk (+ base 14) 2))
                    (fat-sectors (djos-disk-image::get-integer disk (+ base 36) 4))
                    (fat1 (+ base (* reserved 512))) (fat2 (+ fat1 (* fat-sectors 512))))
               (is (null (mismatch disk disk :start1 fat1 :end1 fat2 :start2 fat2 :end2 (+ fat2 (* fat-sectors 512))))
                   "the two FATs differ")
               (is (logbitp 27 (djos-disk-image::get-integer disk (+ fat1 4) 4)))
               (is (not (logbitp 0 (aref disk (+ base #x41))))))))
      (ignore-errors (delete-file file)))))

;;; ---- bootable images (D65, SAVE-RESTORE.md 9)

(defparameter *image-main-forms*
  '((defun image-report (tag)
      (format t "~&~A-PRESSURE ~D~%" tag (aref *image-pressure* (1- (length *image-pressure*))))
      (format t "~&~A-MATRIX ~S~%" tag       ; its layout's root came with the image (D181)
              (and (eq (djos-system::%static-ref #.(djos-constants:static-root :array-layout))
                       (djos-system::find-layout 'djos-system::array-header))
                   t))
      (format t "~&~A-LIST ~S~%" tag *image-list*)
      (format t "~&~A-TABLE ~S ~S ~S~%" tag (gethash *image-key* *image-table*) (gethash 'image-symbol *image-table*)
              (hash-table-count *image-table*))
      (format t "~&~A-GF ~S ~S~%" tag (image-describe *image-point*) (image-describe 7))
      (format t "~&~A-CLOSURE ~S~%" tag (funcall *image-closure*))
      (format t "~&~A-LATER ~S~%" tag (linked-later 5))
      (format t "~&~A-SPECIAL ~S ~S~%" tag (let ((*image-special* 20)) (image-special)) (image-special))
      (format t "~&~A-READ ~S~%" tag (read-from-string "(a b #\\c 1.5 \"s\")"))
      (format t "~&~A-EVAL ~S~%" tag (eval '(let ((x 3)) (* x x))))
      (format t "~&~A-INTERN ~S~%" tag (eq (intern "IMAGE-REPORT" (symbol-package 'image-report)) 'image-report))
      ;; a few collections: the restored heap is the collector's like any other
      (let ((before (djos-system::gc-count)) (keep '()))
        (dotimes (i 5000) (push (make-array 2000 :initial-element i) keep) (when (> (length keep) 20) (setq keep (subseq keep 0 10))))
        (format t "~&~A-GC ~:[NONE~;SOME~] ~S ~S ~S~%" tag (> (djos-system::gc-count) before)
                (gethash *image-key* *image-table*) (image-describe *image-point*) *image-list*)))
    (defun image-special () *image-special*)
    (defun image-main ()
      (image-report "IMAGE")
      ;; the devices were forgotten: the disk is found and mounted again, and a second image saved
      (format t "~&IMAGE-MOUNTED ~A~%" (djos-system::mount 0))
      (djos-system::save-lisp-and-die "/djos/second.core" :toplevel 'image-main-2))
    (defun image-main-2 ()
      (image-report "SECOND")
      :second-done))
  "Guest entry points for two successive image restores.  Report preserved data, closures,
methods and linked functions across GC; the first restore remounts the disk and saves the
second image with a different toplevel.")

(test image-snapshot-lease
  "Dirty a protected vector after capture. The frozen bytes survive a minor GC;
an intervening major invalidates the lease instead of exposing recycled pages."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *payload* (make-array 8388608 :element-type '(unsigned-byte 8) :initial-element 37))
             (defvar *chunk* (djos-system::dma-allocate 65536))
             (let* ((s (djos-system::%image-snapshot))
                    (base (djos-system::%memory-word (+ s 16)))
                    (size (djos-system::%memory-word (+ s 24))))
               (unwind-protect
                    (progn
                      (setf (aref *payload* 4194304) 99)
                      (djos-system::%gc 0)
                      (let next ((at base) (crc 0))
                        (if (= at (+ base size))
                            (format t "~&FROZEN ~S ~D~%" (= crc (djos-system::%mem-ref32 (+ s 168)))
                                    (aref *payload* 4194304))
                            (let ((n (min 65536 (- (+ base size) at)
                                          (- 2097152 (mod at 2097152)))))
                              (assert (djos-system::%image-read *chunk* 0 at n))
                              (next (+ at n) (djos-system::%extend-image-crc crc *chunk* n)))))
                      (djos-system::%gc 3)
                      (format t "~&INVALID ~S ~S~%" (djos-system::%image-snapshot)
                              (djos-system::%image-read *chunk* 0 base 1)))
                 (djos-system::%image-release)))
             (let ((again (djos-system::%image-snapshot)))
               (djos-system::%image-release)
               (format t "~&RELEASED ~S ~D~%" (integerp again) (djos-system::gc-verify))))
           :memory 1024 :qemu-arguments '("-smp" "2"))))
    (is (search "FROZEN T 99" output) "~A" output)
    (is (search "INVALID NIL NIL" output) "~A" output)
    (is (search "RELEASED T 0" output) "~A" output)))

(test image-save-and-boot
  "An image (D65): a genesis boot saves its heap and the code of every unit it linked, then a boot from
that image alone (no module loaded) finds the same objects, calls the same code and collects; it saves
again, and that image boots too."
  (let ((file (merge-pathnames (format nil "djos-image-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory)))
        (later (fasl-bundle (list (djos-clc::unit-object-bytes
                                   '((in-package "DJOS-CL-USER") (defun linked-later (x) (list :later x)))
                                   :name "LATER")))))
    (djos-disk-image:write-disk-image file (list (cons "README.TXT" (map 'vector #'char-code "images"))) :size-mib 256)
    (unwind-protect
         (labels ((disk-args ()
                    "Attach the same writable virtio disk on each image boot."
                    (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                          "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))
                  (disk-file (name)
                    "Read a saved image by NAME from the latest disk contents, or NIL if absent."
                    (let ((disk (with-open-file (in file :element-type '(unsigned-byte 8))
                                  (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))))
                      (let ((b (djos-disk-image:read-disk-file disk name)))
                        (and b (coerce b '(simple-array (unsigned-byte 8) (*)))))))
                  (boot-image (image expect)
                    "Restore IMAGE with the original DMA pool size; return serial output and elapsed seconds."
                    (let ((start (get-internal-real-time)))
                      (values (boot-bundle (member-frame (split-runtime) 0) :initrd image :memory 1536 :timeout 600
                                           ;; the kernel BOOT-SPLIT built: the same DMA pool
                                           :dma-pool-bytes +test-dma-pool-bytes+
                                           :expect expect :qemu-arguments (disk-args))
                              (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0))))
                  (has (output s)
                    "Require S in the selected image boot's OUTPUT, showing the log tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))
                  (report (output tag)
                    "Check the restored data and runtime operations reported under TAG in OUTPUT."
                    (has output (format nil "~A-PRESSURE 73" tag))
                    (has output (format nil "~A-LIST (1 2 3 \"three\" #\\x 1.5d0 1267650600228229401496703205376 3/4)" tag))
                    (has output (format nil "~A-MATRIX T" tag))
                    (has output (format nil "~A-TABLE :FOUND :SYMBOL 2" tag))
                    (has output (format nil "~A-GF (:POINT 1) (:INTEGER 7)" tag))
                    (has output (format nil "~A-LATER (:LATER 5)" tag))
                    (has output (format nil "~A-SPECIAL 20 10" tag))
                    (has output (format nil "~A-READ (A B #\\c 1.5 \"s\")" tag))
                    (has output (format nil "~A-EVAL 9" tag))
                    (has output (format nil "~A-INTERN T" tag))
                    (has output (format nil "~A-GC SOME :FOUND (:POINT 1) (1 2 3 \"three\" #\\x 1.5d0 1267650600228229401496703205376 3/4)" tag))))
           (let* ((start (get-internal-real-time))
                  (first (boot-split
                          (append
                           '((in-package "DJOS-CL-USER")
                             (format t "~&MOUNTED ~A~%" (djos-system::mount 0))
                             (defvar *image-list* (list 1 2 3 "three" #\x 1.5d0 (expt 2 100) 3/4))
                             (defvar *image-key* (list :key))
                             (defvar *image-table* (make-hash-table :test 'eq))
                             (setf (gethash *image-key* *image-table*) :found (gethash 'image-symbol *image-table*) :symbol)
                             (defclass image-point () ((x :initarg :x :reader image-point-x) (y :initarg :y)))
                             (defvar *image-point* (make-instance 'image-point :x 1 :y 2))
                             (defgeneric image-describe (x))
                             (defmethod image-describe ((x integer)) (list :integer x))
                             (defmethod image-describe ((x image-point)) (list :point (image-point-x x)))
                             (defvar *image-closure* (let ((n 0)) (lambda () (setq n (+ n 1)))))
                             (defvar *image-special* 10)
                             ;; a unit linked at run time (system.lisp LINK-UNIT), not by genesis
                             (djos-system::load-warm-modules :verbose nil)
                             (djos-system::fasload-octets
                              (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/later.lfb"))))
                           *image-main-forms*
                           '((defvar *image-pressure*
                               ;; 1.3U alone cannot fit twice below the 2.5U trigger (U: GC state +8).
                               (make-array (floor (* 13 (djos-system::%mem-ref32
                                                         (+ (djos-system::static-space-base) 128 8))) 10)
                                           :element-type '(unsigned-byte 8) :initial-element 73))
                             (format t "~&FIRST-CLOSURE ~S~%" (funcall *image-closure*))
                             (format t "~&FIRST-LATER ~S~%" (linked-later 4))
                             (djos-system::save-lisp-and-die "/djos/test.core" :toplevel 'image-main)))
                          :extra-files (list (cons "/extra/later.lfb" later))
                          :memory 1024 :timeout 600 :expect "DJOS: saved image" :qemu-arguments (disk-args)))
                  (first-seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0)))
             (has first "MOUNTED /djos/")
             (has first "FIRST-CLOSURE 1")
             (has first "FIRST-LATER (:LATER 4)")
             (has first "DJOS: saved image /djos/test.core")
             (sleep 1)
             (let ((image (disk-file "test.core")))
               (is (and image (> (length image) 100000)) "no image on the disk")
               (when image
                 (multiple-value-bind (second second-seconds) (boot-image image "DJOS: saved image")
                   (has second "DJOS: genesis: image of ")
                   (is (not (search "DJOS: fasloaded" second)) "an image boot loaded modules:~%~A" second)
                   (has second "DJOS: image started")
                   (report second "IMAGE")
                   (has second "IMAGE-CLOSURE 2")
                   (has second "IMAGE-MOUNTED /djos/")
                   (has second "DJOS: saved image /djos/second.core")
                   (format t "~&;; image: ~D bytes; genesis boot to the save ~,1F s, image boot to the second save ~,1F s~%"
                           (length image) first-seconds second-seconds)
                   (sleep 1)
                   (let ((again (disk-file "second.core")))
                     (is (and again (> (length again) 100000)) "no second image on the disk")
                     (when again
                       (let ((third (boot-image again "DJOS: compiled code returned")))
                         (has third "DJOS: genesis: image of ")
                         (is (not (search "DJOS: fasloaded" third)))
                         (report third "SECOND")
                         (has third "SECOND-CLOSURE 3")
                         (has third "DJOS: compiled code returned")))))))))
      (ignore-errors (delete-file file)))))

;;; ---- ACPI and the MADT (HAL.md H2, 6; D51)

(test acpi-madt
  "The kernel finds the RSDP in the UEFI configuration table; the runtime walks the XSDT and reads
the MADT of QEMU's q35 with two CPUs: both local APICs (enabled, online), the I/O APIC at #xFEC00000
with its 24 pins, ISA IRQ 0's override to GSI 2 and the LINT1 NMI; COM1's IRQ 4 is routed through
it."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (let ((tables (djos-system::acpi-tables)) (m (djos-system::madt)))
                                (format t "~&TABLES ~:[NO~;FACP~] ~:[NO~;APIC~]~%"
                                        (member "FACP" tables :test #'string=) (member "APIC" tables :test #'string=))
                                (format t "~&LAPIC ~X PCAT ~S~%" (djos-system::madt/local-apic-address m)
                                        (djos-system::madt/pc-at-compatible m))
                                (format t "~&CPUS ~S~%" (djos-system::machine-cpus))
                                (format t "~&IOAPICS ~S~%" (mapcar (lambda (a) (list (second a) (third a) (fourth a)))
                                                                    (djos-system::madt/io-apics m)))
                                (format t "~&IRQ0 ~S~%" (second (assoc 0 (djos-system::madt/overrides m))))
                                (format t "~&NMI-LINT ~S~%" (mapcar #'second (djos-system::madt/nmis m)))
                                (format t "~&COM1-VECTOR ~:[NONE~;SOME~]~%" (plusp (djos-system::console-interrupts-start)))))
                            :timeout 300 :qemu-arguments '("-smp" "2"))))
    (flet ((has (s)
             "Check for S in the ACPI discovery log, showing its tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "DJOS: 2 CPUs online")
      (has "TABLES FACP APIC")
      (has "LAPIC FEE00000 PCAT T")
      (has "CPUS ((:APIC-ID 0 :ENABLED T :ONLINE T) (:APIC-ID 1 :ENABLED T :ONLINE T))")
      (has "IOAPICS ((4273995776 0 24))")
      (has "IRQ0 2")
      (has "NMI-LINT (1)")
      (has "COM1-VECTOR SOME")
      (has "DJOS: compiled code returned"))))

;;; ---- NVMe (DRIVERS.md 9.3; D52)

(test nvme-volume
  "The target finds an NVMe controller (QEMU's nvme device) with one namespace, reads sectors the
host wrote and writes and flushes through the I/O queue, completing by MSI-X; then mounts the
FAT32 data volume on it at /data/, reads the host's file and writes one, which the host finds."
  (let* ((directory (uiop:temporary-directory))
         (file (merge-pathnames (format nil "djos-nvme-~D.img" (random 1000000 (make-random-state t))) directory)))
    (djos-disk-image:write-data-disk file :size-mib 64 :cluster-bytes 512
                                          :files (list (cons "hello.txt" (map 'vector #'char-code (format nil "from the host~%")))))
    (unwind-protect
         (let ((output (boot-split
                        '((in-package "DJOS-CL-USER")
                          (let* ((devices (djos-system::block-devices)) (d (first devices)))
                            (format t "~&DEVICES ~D SECTORS ~D~%" (length devices) (djos-system::block-device/sectors d))
                            (format t "~&PROTECTIVE ~:[BAD~;OK~]~%"
                                    (let ((mbr (djos-system::block-read d 0 1)))
                                      (and (= (aref mbr 510) #x55) (= (aref mbr 511) #xAA) (= (aref mbr 450) #xEE))))
                            (let ((w (make-array (* 300 512) :element-type '(unsigned-byte 8)))
                                  (last (- (djos-system::block-device/sectors d) 400)))
                              (dotimes (k (length w)) (setf (aref w k) (mod (* k 7) 256)))
                              (format t "~&WROTE ~D~%" (djos-system::block-write d last w))
                              (format t "~&FLUSH ~S~%" (djos-system::block-flush d))
                              (format t "~&READ-BACK ~:[BAD~;OK~]~%" (equalp (djos-system::block-read d last 300) w)))
                            (format t "~&MOUNTED ~S~%" (djos-system::mount-disks))
                            (format t "~&HELLO ~S~%" (with-open-file (s "/data/hello.txt") (read-line s)))
                            (with-open-file (s "/data/from-nvme.txt" :direction :output :if-exists :supersede)
                              (write-line "written over NVMe" s))
                            (djos-system::unmount "/data/")
                            (let ((vector (djos-system::block-device/vector d)))
                              (format t "~&NVME-VECTOR ~:[NONE~;SOME~] NVME-INTERRUPTS ~:[NONE~;SOME~]~%" (plusp vector)
                                      (and (plusp vector) (plusp (djos-system::interrupt-count vector)))))))
                        :timeout 300
                        :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=nvm0" (namestring file))
                                              "-device" "nvme,serial=djos0001,drive=nvm0"))))
           (flet ((has (s)
                    "Require S in the NVMe test transcript, showing the tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "DJOS: block: NVMe at ")
             (has "DEVICES 2 SECTORS 131072")            ; and the ESP, AHCI port 0
             (has "PROTECTIVE OK")
             (has "WROTE 300")
             (has "FLUSH T")
             (has "READ-BACK OK")
             (has "MOUNTED (")
             (has "HELLO \"from the host\"")
             (has "NVME-VECTOR SOME NVME-INTERRUPTS SOME")
             (has "DJOS: compiled code returned"))
           (let ((disk (with-open-file (in file :element-type '(unsigned-byte 8))
                         (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))))
             (is (equal (map 'string #'code-char (or (djos-disk-image:read-disk-file disk "from-nvme.txt") #()))
                        (format nil "written over NVMe~%")))))
      (ignore-errors (delete-file file)))))

;;; ---- AHCI (SATA, DRIVERS.md 9)

(test ahci-volume
  "The target finds q35's AHCI controller with two disks: the ESP QEMU boots from (port 0) and a
64 MiB data disk on port 1.  It reads sectors the host wrote near the data disk's end (one, and
300 across request boundaries), writes 300 and flushes, reads them back, completing by MSI; then
mounts the FAT32 data volume at /data/, reads the host's file and writes one, which the host finds
with the target's sectors."
  (let* ((directory (uiop:temporary-directory))
         (file (merge-pathnames (format nil "djos-ahci-~D.img" (random 1000000 (make-random-state t))) directory))
         (pattern 129000))                ; 600 sectors of TEST-DISK-BYTE, in the volume's free clusters
    (djos-disk-image:write-data-disk file :size-mib 64 :cluster-bytes 512
                                          :files (list (cons "hello.txt" (map 'vector #'char-code (format nil "from the host~%")))))
    (with-open-file (out file :direction :io :element-type '(unsigned-byte 8) :if-exists :overwrite)
      (let ((sector (make-array 512 :element-type '(unsigned-byte 8))))
        (file-position out (* pattern 512))
        (dotimes (s 600)
          (dotimes (j 512) (setf (aref sector j) (test-disk-byte (+ pattern s) j)))
          (write-sequence sector out))))
    (unwind-protect
         (let ((output (boot-split
                        `((in-package "DJOS-CL-USER")
                          (defun expected (s j) (mod (+ (* s 7) j) 251))
                          (let* ((devices (djos-system::block-devices))
                                 (ahci (remove-if-not (lambda (d) (search "AHCI" (djos-system::block-device/name d))) devices))
                                 (d (find 131072 ahci :key #'djos-system::block-device/sectors)))
                            (format t "~&AHCI-DEVICES ~D DISK ~:[NONE~;FOUND~]~%" (length ahci) d)
                            (let ((a (djos-system::block-read d ,pattern 1)) (b (djos-system::block-read d ,(+ pattern 100) 300)))
                              (format t "~&READ-1 ~:[BAD~;OK~]~%"
                                      (dotimes (j 512 t) (unless (= (aref a j) (expected ,pattern j)) (return nil))))
                              (format t "~&READ-300 ~:[BAD~;OK~] ~D~%"
                                      (dotimes (k (* 300 512) t)
                                        (unless (= (aref b k) (expected (+ ,(+ pattern 100) (floor k 512)) (mod k 512))) (return nil)))
                                      (length b)))
                            (format t "~&PROTECTIVE ~:[BAD~;OK~]~%"
                                    (let ((mbr (djos-system::block-read d 0 1)))
                                      (and (= (aref mbr 510) #x55) (= (aref mbr 511) #xAA) (= (aref mbr 450) #xEE))))
                            (let ((w (make-array (* 300 512) :element-type '(unsigned-byte 8))))
                              (dotimes (k (length w)) (setf (aref w k) (mod (* k 3) 256)))
                              (format t "~&WROTE ~D~%" (djos-system::block-write d ,(+ pattern 200) w))
                              (format t "~&FLUSH ~S~%" (djos-system::block-flush d))
                              (format t "~&READ-BACK ~:[BAD~;OK~]~%" (equalp (djos-system::block-read d ,(+ pattern 200) 300) w)))
                            (format t "~&OUTSIDE ~S~%" (handler-case (djos-system::block-read d 131071 2) (error () :error)))
                            (format t "~&MOUNTED ~S~%" (djos-system::mount-disks))
                            (format t "~&HELLO ~S~%" (with-open-file (s "/data/hello.txt") (read-line s)))
                            (with-open-file (s "/data/from-ahci.txt" :direction :output :if-exists :supersede)
                              (write-line "written over AHCI" s))
                            (djos-system::unmount "/data/")
                            (let ((vector (djos-system::block-device/vector d)))
                              (format t "~&AHCI-VECTOR ~:[NONE~;SOME~] AHCI-INTERRUPTS ~:[NONE~;SOME~]~%" (plusp vector)
                                      (and (plusp vector) (plusp (djos-system::interrupt-count vector)))))))
                        :timeout 300
                        :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=sata0" (namestring file))
                                              "-device" "ide-hd,drive=sata0,bus=ide.1"))))
           (flet ((has (s)
                    "Require S in the AHCI test transcript, showing the tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
             (has "DJOS: block: AHCI at 0:31.2 port 1 (QEMU HARDDISK), 131072 sectors (64 MiB), MSI vector ")
             (has "AHCI-DEVICES 2 DISK FOUND")
             (has "READ-1 OK")
             (has "READ-300 OK 153600")
             (has "PROTECTIVE OK")
             (has "WROTE 300")
             (has "FLUSH T")
             (has "READ-BACK OK")
             (has "OUTSIDE :ERROR")
             (has "MOUNTED (")
             (has "HELLO \"from the host\"")
             (has "AHCI-VECTOR SOME AHCI-INTERRUPTS SOME")
             (has "DJOS: compiled code returned"))
           (let ((disk (with-open-file (in file :element-type '(unsigned-byte 8))
                         (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))))
             ;; the target's sectors, and the host's around them untouched
             (is-true (dotimes (k (* 300 512) t)
                        (unless (= (aref disk (+ (* (+ pattern 200) 512) k)) (mod (* k 3) 256)) (return nil))))
             (is-true (dotimes (j 512 t)
                        (unless (and (= (aref disk (+ (* (+ pattern 199) 512) j)) (test-disk-byte (+ pattern 199) j))
                                     (= (aref disk (+ (* (+ pattern 500) 512) j)) (test-disk-byte (+ pattern 500) j)))
                          (return nil))))
             (is (equal (map 'string #'code-char (or (djos-disk-image:read-disk-file disk "from-ahci.txt") #()))
                        (format nil "written over AHCI~%")))))
      (ignore-errors (delete-file file)))))

;;; Memory regions (D70; OS.md 9.1)

(defparameter *memory-region-forms*
  '((in-package "DJOS-CL-USER")
    (defun region-fault (function)
      ;; :READ, :WRITE or :EXECUTE when FUNCTION's access faults (and whether a region was named),
      ;; else :NONE
      (handler-case (progn (funcall function) :none)
        (djos-system::memory-fault-error (e)
          (list (djos-system::memory-fault-error-access e)
                (if (djos-system::memory-fault-error-region e) :region :no-region)))))
    (defun region-frames () (djos-system::interrupt-field 264))
    (let* ((frames (region-frames))
           (r (djos-system::make-memory-region 10000))
           (address (djos-system::memory-region/address r)))
      (format t "~&WINDOW ~:[NO~;YES~]~%" (= address (djos-system::region-window-base)))
      (format t "~&FRAMES ~D~%" (- (region-frames) frames))
      (format t "~&PROTECTION ~S~%" (djos-system::memory-region-protection r))
      (format t "~&ZERO ~D~%" (let ((sum 0))
                                (dotimes (i 10000 sum) (incf sum (djos-system::memory-region-ref8 r i)))))
      (setf (djos-system::memory-region-ref8 r 0) 42)
      (setf (djos-system::memory-region-ref32 r 9996) #xDEADBEEF)
      (setf (djos-system::memory-region-ref16 r 5000) 1234)
      (format t "~&READ ~D ~X ~D~%" (djos-system::memory-region-ref8 r 0) (djos-system::memory-region-ref32 r 9996)
              (djos-system::memory-region-ref16 r 5000))
      (multiple-value-bind (physical protection uncached) (djos-system::memory-region-page r 0)
        (format t "~&PAGE ~:[NONE~;SOME~] ~S ~S~%" (plusp physical) protection uncached))
      (format t "~&BOUNDS ~A~%" (handler-case (djos-system::memory-region-ref8 r 10000)
                                  (djos-system::memory-fault-error () :fault) (error () :error)))
      (djos-system::protect-memory-region r :read)
      (format t "~&READ-ONLY ~S ~S ~D~%" (region-fault (lambda () (setf (djos-system::memory-region-ref8 r 1) 7)))
              (djos-system::memory-region-protection r) (djos-system::memory-region-ref8 r 0))
      (djos-system::protect-memory-region r :none)
      (format t "~&NO-ACCESS ~S~%" (region-fault (lambda () (djos-system::memory-region-ref8 r 0))))
      (djos-system::protect-memory-region r :read-write :start 4096 :end 4097)
      (format t "~&MIXED ~S ~S ~S~%" (djos-system::memory-region-protection r 0)
              (djos-system::memory-region-protection r 4096) (djos-system::memory-region-protection r 8192))
      (setf (djos-system::memory-region-ref8 r 4100) 9)
      ;; a handler that fixes the protection and tries again
      (format t "~&RETRY ~D~%"
              (handler-case (djos-system::memory-region-ref8 r 0)
                (djos-system::memory-fault-error ()
                  (djos-system::protect-memory-region r :read-write)
                  (djos-system::memory-region-ref8 r 0))))
      (format t "~&GUARD ~S~%" (region-fault (lambda () (djos-system::%mem-ref8 (+ address 12288)))))
      ;; no-execute: mov rdx, 84 (fixnum 42); ret
      (djos-system::replace-memory-region r (coerce '(#x48 #xC7 #xC2 84 0 0 0 #xC3) '(vector (unsigned-byte 8))))
      (format t "~&NX ~D ~S~%" (djos-system::interrupt-field 296)
              (region-fault (lambda () (djos-system::%call-unit-entry address))))
      (djos-system::protect-memory-region r :read-execute :end 4096)
      (format t "~&EXECUTE ~D~%" (djos-system::%call-unit-entry address))
      (format t "~&DESTROY ~S ~S ~D~%" (djos-system::destroy-memory-region r) (djos-system::destroy-memory-region r)
              (- (region-frames) frames))
      (format t "~&AFTER ~S ~A~%" (region-fault (lambda () (djos-system::%mem-ref8 address)))
              (handler-case (djos-system::memory-region-ref8 r 0) (error () :error)))
      (let ((again (djos-system::make-memory-region 4096)))
        (format t "~&REUSED ~:[NO~;YES~] ~D~%" (= (djos-system::memory-region/address again) address)
                (djos-system::memory-region-ref8 again 0))
        (djos-system::destroy-memory-region again)))
    ;; a region of 768 pages takes two kernel calls each way
    (let* ((frames (region-frames)) (r (djos-system::make-memory-region (* 3 1024 1024))))
      (setf (djos-system::memory-region-ref8 r (- (* 3 1024 1024) 1)) 77)
      (format t "~&BIG ~D ~D~%" (- (region-frames) frames) (djos-system::memory-region-ref8 r (- (* 3 1024 1024) 1)))
      (djos-system::destroy-memory-region r)
      (format t "~&BIG-FREED ~D~%" (- (region-frames) frames)))
    ;; physical memory a region maps but does not own: a DMA block
    (let* ((frames (region-frames))
           (block (djos-system::%dma-allocate 4096)))
      (djos-system::%mem-set8 (+ block 10) 99)
      (let ((r (djos-system::make-memory-region 4096 :physical block)))
        (multiple-value-bind (physical protection uncached) (djos-system::memory-region-page r 0)
          (format t "~&PHYSICAL ~:[NO~;YES~] ~S ~S ~D~%" (= physical block) protection uncached
                  (djos-system::memory-region-ref8 r 10)))
        (setf (djos-system::memory-region-ref8 r 11) 98)
        (djos-system::destroy-memory-region r)
        (format t "~&SHARED ~D ~D ~D~%" (djos-system::%mem-ref8 (+ block 11)) (djos-system::%mem-ref8 (+ block 10))
                (- (region-frames) frames))))
    ;; uncached frames of its own (no other mapping of them is used meanwhile)
    (let ((r (djos-system::make-memory-region 4096 :uncached t)))
      (setf (djos-system::memory-region-ref32 r 8) 123456)
      (format t "~&UNCACHED ~S ~D~%" (nth-value 2 (djos-system::memory-region-page r 0))
              (djos-system::memory-region-ref32 r 8))
      (djos-system::destroy-memory-region r))
    ;; an unhandled fault ends a thread, not the system
    (let ((r (djos-system::make-memory-region 4096 :protection :none)))
      (format t "~&THREAD ~S~%" (djos-system::join-thread
                                 (djos-system::make-thread (lambda () (djos-system::memory-region-ref8 r 0)))
                                 :default :ended))
      (djos-system::destroy-memory-region r))
    (format t "~&REGIONS ~D~%" (length (djos-system::memory-regions))))
  "Guest probes shared by both memory-region tests.  Exercise allocation, access faults,
page protections, physical mappings and frame reuse, printing results for the host.")

(defun check-memory-region-output (output)
  "Assert the common memory-region markers in serial OUTPUT, including fault types,
successful retries, shared physical contents and zero live regions after cleanup."
  (flet ((has (s)
           "Require S in the region probe's serial output, showing the tail on failure."
           (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
    (has "WINDOW YES")
    (has "FRAMES 3")
    (has "PROTECTION :READ-WRITE")
    (has "ZERO 0")
    (has "READ 42 DEADBEEF 1234")
    (has "PAGE SOME :READ-WRITE NIL")
    (has "BOUNDS ERROR")
    (has "READ-ONLY (:WRITE :REGION) :READ 42")
    (has "NO-ACCESS (:READ :REGION)")
    (has "MIXED :NONE :READ-WRITE :NONE")
    (has "RETRY 42")
    (has "GUARD (:READ :NO-REGION)")
    (has "NX 1 (:EXECUTE :REGION)")
    (has "EXECUTE 42")
    (has "DESTROY T NIL 0")
    (has "AFTER (:READ :NO-REGION) ERROR")
    (has "REUSED YES 0")
    (has "BIG 768 77")
    (has "BIG-FREED 0")
    (has "PHYSICAL YES :READ-WRITE NIL 99")
    (has "SHARED 98 99 0")
    (has "UNCACHED T 123456")
    (has "THREAD :ENDED")
    (has "REGIONS 0")
    (has "DJOS: compiled code returned")))

(test memory-regions
  "Regions in the region window (D70): zeroed frames of the boot heap, read and written within
bounds; protection changed for the whole region or a page of it, an access it refuses (or a guard
page's, or a destroyed region's) a MEMORY-FAULT-ERROR naming the access, which a handler can answer
by changing the protection and trying again; no-execute pages and executable ones; frames back to
the pool when destroyed and the window's addresses reused; a region over physical memory it does
not own; an unhandled fault ends its thread only."
  (check-memory-region-output (boot-split *memory-region-forms* :timeout 300)))

(test memory-regions-smp
  "The same on four CPUs, then the synchronous TLB shootdown (D70): threads on other CPUs read a
region in a loop, holding its translation, while thread 0 takes the read permission away, and again
while it destroys another region: every thread faults on its next read, none goes on reading."
  (let ((output (boot-split
                 (append *memory-region-forms*
                         '((let ((before (djos-system::interrupt-field 304)))
                             (dolist (action (list (lambda (r) (djos-system::protect-memory-region r :none))
                                                   (lambda (r) (djos-system::destroy-memory-region r))))
                               (let* ((r (djos-system::make-memory-region 4096))
                                      (address (djos-system::memory-region/address r))
                                      (counts (make-array 3 :initial-element 0))
                                      (threads
                                        (mapcar (lambda (k)
                                                  (djos-system::make-thread
                                                   (lambda ()
                                                     (region-fault
                                                      (lambda ()
                                                        (do () (nil)
                                                          (djos-system::%mem-ref8 address)
                                                          (setf (aref counts k) (+ (aref counts k) 1))))))))
                                                '(0 1 2))))
                                 ;; every thread has read the page (and holds its translation)
                                 (do () ((every #'plusp counts)) (djos-system::thread-yield))
                                 (funcall action r)
                                 (format t "~&SHOT ~S~%" (mapcar #'djos-system::join-thread threads))
                                 (when (djos-system::memory-region/live r) (djos-system::destroy-memory-region r))))
                             (format t "~&SHOOTDOWNS ~:[NONE~;SOME~]~%" (> (djos-system::interrupt-field 304) before))
                             (format t "~&CPUS-ONLINE ~D~%" (djos-system::interrupt-field 176)))))
                 :timeout 600 :qemu-arguments '("-smp" "4"))))
    (check-memory-region-output output)
    (is (eql 4 (output-number "CPUS-ONLINE" output)))
    (is (search "SHOT ((:READ :REGION) (:READ :REGION) (:READ :REGION))" output) "~A" output)
    (is (search "SHOT ((:READ :NO-REGION) (:READ :NO-REGION) (:READ :NO-REGION))" output) "~A" output)
    (is (search "SHOOTDOWNS SOME" output))))

(defparameter *mapped-file-forms*
  '((in-package "DJOS-CL-USER")
    (defun file-bytes (path)
      (with-open-file (s path :element-type '(unsigned-byte 8))
        (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
    (defun write-bytes (path bytes)
      (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (write-sequence bytes s)))
    (defun outcome (function)
      (handler-case (funcall function)
        (djos-system::memory-fault-error (e) (list :fault (djos-system::memory-fault-error-access e)))
        (file-error () :file-error)
        (error () :error)))
    (let ((data (make-array 10000 :element-type '(unsigned-byte 8))))
      (dotimes (i 10000) (setf (aref data i) (mod i 251)))
      (write-bytes "/maps/a.bin" data)
      ;; read-only
      (let ((m (djos-system::map-file "/maps/a.bin")))
        (format t "~&INPUT ~D ~D ~X ~:[NO~;YES~] ~S~%" (djos-system::mapped-file/length m)
                (djos-system::mapped-file-ref8 m 5000) (djos-system::mapped-file-ref32 m 0)
                (<= (djos-system::region-window-base) (djos-system::mapped-file-address m))
                (djos-system::memory-region-protection (djos-system::mapped-file/region m)))
        (format t "~&RAW ~D~%" (djos-system::%mem-ref8 (+ (djos-system::mapped-file-address m) 9999)))
        (format t "~&READ-ONLY ~S ~S~%" (outcome (lambda () (setf (djos-system::mapped-file-ref8 m 0) 1)))
                (djos-system::sync-mapped-file m))
        (format t "~&UNMAP ~S ~S ~S~%" (djos-system::unmap-file m) (djos-system::unmap-file m)
                (outcome (lambda () (djos-system::mapped-file-ref8 m 0)))))
      ;; private: never written back
      (let ((m (djos-system::map-file "/maps/a.bin" :direction :private :offset 100 :length 10)))
        (setf (djos-system::mapped-file-ref8 m 0) 200)
        (format t "~&PRIVATE ~D ~S ~S ~D~%" (djos-system::mapped-file-ref8 m 0) (djos-system::sync-mapped-file m)
                (djos-system::unmap-file m) (aref (file-bytes "/maps/a.bin") 100)))
      ;; shared, a window of the file: written back where it lies
      (let ((m (djos-system::map-file "/maps/a.bin" :direction :io :offset 4096 :length 100)))
        (format t "~&WINDOW ~D~%" (djos-system::mapped-file-ref8 m 0))
        (format t "~&CLEAN ~S~%" (djos-system::sync-mapped-file m))
        (djos-system::replace-mapped-file m (coerce '(1 2 3 4) '(vector (unsigned-byte 8))) :start 96)
        (format t "~&BEFORE-SYNC ~D~%" (aref (file-bytes "/maps/a.bin") 4192))
        (format t "~&SYNC ~S ~S~%" (djos-system::sync-mapped-file m) (djos-system::sync-mapped-file m))
        (let ((after (file-bytes "/maps/a.bin")))
          (format t "~&SYNCED ~D ~S ~D~%" (length after) (coerce (subseq after 4191 4197) 'list)
                  (count-if-not #'identity (map 'list (lambda (a b) (= a b)) after data))))
        (djos-system::unmap-file m))
      ;; two threads writing halves of one mapping
      (let* ((m (djos-system::map-file "/maps/a.bin" :direction :io :offset 0 :length 8192))
             (threads (mapcar (lambda (k)
                                (djos-system::make-thread
                                 (lambda () (do ((i (* k 4096) (1+ i))) ((>= i (* (1+ k) 4096)))
                                              (setf (djos-system::mapped-file-ref8 m i) (+ k 7))))))
                              '(0 1))))
        (mapc #'djos-system::join-thread threads)
        (djos-system::unmap-file m)
        (let ((after (file-bytes "/maps/a.bin")))
          (format t "~&THREADS ~D ~D ~D~%" (count 7 after :end 4096) (count 8 after :start 4096 :end 8192)
                  (aref after 8192)))))
    ;; demand paged (D73): pages filled when touched, written pages dirty until synced
    (let* ((frames (djos-system::interrupt-field 264))
           (m (djos-system::map-file "/maps/a.bin" :direction :io)))
      (format t "~&PAGED ~D ~D ~D ~S~%" (- (djos-system::interrupt-field 264) frames)
              (djos-system::mapped-file-ref8 m 9000) (- (djos-system::interrupt-field 264) frames)
              (djos-system::mapped-file-dirty-pages m))
      (setf (djos-system::mapped-file-ref8 m 5000) 1)
      (setf (djos-system::mapped-file-ref8 m 5001) 2)
      (format t "~&DIRTY ~S ~D~%" (djos-system::mapped-file-dirty-pages m) (- (djos-system::interrupt-field 264) frames))
      (format t "~&RESYNC ~S ~S ~S" (djos-system::sync-mapped-file m) (djos-system::mapped-file-dirty-pages m)
              (djos-system::sync-mapped-file m))
      (setf (djos-system::mapped-file-ref8 m 5002) 3)
      (format t " ~S ~S~%" (djos-system::mapped-file-dirty-pages m) (djos-system::unmap-file m))
      (format t "~&PAGES-WRITTEN ~S~%" (coerce (subseq (file-bytes "/maps/a.bin") 5000 5003) 'list)))
    ;; a text file mapped past its end: longer when written back
    (with-open-file (s "/maps/t.txt" :direction :output) (write-string "hello" s))
    (djos-system::with-mapped-file (m "/maps/t.txt" :direction :io :length 8)
      (djos-system::replace-mapped-file m (coerce (map 'list #'char-code "!!!") '(vector (unsigned-byte 8))) :start 5))
    (with-open-file (s "/maps/t.txt") (format t "~&GROWN ~S~%" (read-line s)))
    ;; created
    (djos-system::with-mapped-file (m "/maps/new.bin" :direction :io :if-does-not-exist :create :length 4096)
      (setf (djos-system::mapped-file-ref32 m 4092) #xCAFEBABE))
    (let ((b (file-bytes "/maps/new.bin")))
      (format t "~&CREATED ~D ~X~%" (length b) (logior (aref b 4092) (ash (aref b 4093) 8) (ash (aref b 4094) 16) (ash (aref b 4095) 24))))
    (format t "~&MISSING ~S ~S ~S~%" (djos-system::map-file "/maps/none.bin" :if-does-not-exist nil)
            (outcome (lambda () (djos-system::map-file "/maps/none.bin")))
            (outcome (lambda () (djos-system::map-file "/maps/none.bin" :if-does-not-exist :create))))
    (format t "~&BAD ~S ~S ~S~%" (outcome (lambda () (djos-system::map-file "/maps/t.txt" :length 0)))
            (outcome (lambda () (djos-system::map-file "/maps/t.txt" :offset 4 :length 10)))
            (outcome (lambda () (djos-system::map-file "/maps/t.txt" :direction :output))))
    ;; left by an error: unmapped, and written back
    (format t "~&UNWOUND ~S~%" (outcome (lambda () (djos-system::with-mapped-file (m "/maps/t.txt" :direction :io)
                                                     (setf (djos-system::mapped-file-ref8 m 0) 72)
                                                     (error "leaving")))))
    (with-open-file (s "/maps/t.txt") (format t "~&KEPT ~S~%" (read-line s)))
    (format t "~&LEFT ~D ~D~%" (length (djos-system::mapped-files)) (length (djos-system::memory-regions))))
  "Guest forms for MAPPED-FILES.  Create files on the in-memory volume and report how
mapping protections, concurrent updates and writeback affect the bytes read through files.")

(test orthogonal-sls-pages
  "Write through an explicit slot-zero mount, then rediscover the same pages in slot one.
Pages start at +SLS-PAGE-START+ (9 GiB), above the checkpoint banks (D168)."
  (let* ((size (ash 11 30))
         (file (merge-pathnames (format nil "sls-~D.vhdx" (random 1000000000 (make-random-state t)))
                                (uiop:temporary-directory)))
         (block (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace block (djos-constants:sls-initial-header size))
    (setf (aref block (+ 32768 17)) 73)
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
      (write-sequence (djos-disk-image::make-vhdx-from-blocks
                       size (lambda (b) (when (or (zerop b) (= b (- (* 9 1024) 256))) block)))
                      out))
    (unwind-protect
         (flet ((boot (forms expected)
                  (let ((log (boot-split
                              (cons '(in-package "DJOS-SYSTEM") forms)
                              :qemu-arguments
                              (list "-drive" (format nil "file=~A,if=none,format=vhdx,id=sls" file)
                                    "-device" "virtio-blk-pci,drive=sls,disable-legacy=on" "-smp" "2"))))
                    (is (search expected log) "~A" (subseq log (max 0 (- (length log) 1500)))))))
           (boot '((assert (handler-case (progn (djos-system::mount-sls 0 #x240000000 #x300000000) nil)
                             (error () t)))
                   (assert (handler-case (progn (djos-system::mount-sls 0 #x200000000 #x240000000) nil)
                             (error () t)))
                   (djos-system::mount-sls 0 #x240000000 #x280000000 2)
                   (assert (= 73 (djos-system::%mem-ref8 #x240000011)))
                   (djos-system::%mem-set8 #x240000011 91)
                   (djos-system::%mem-set8 #x240001000 42)
                   (djos-system::%mem-set8 #x27fffffff 55)
                   (assert (minusp (djos-system::%region-query #x240000000)))
                   (assert (= 91 (djos-system::%mem-ref8 #x240000011)))
                   (let ((djos-system::*hypervisor-backends* nil))
                     (assert (eq :flushed (djos-system::checkpoint-system))))
                   (djos-system::sync-store! :evict t)
                   (assert (= 1 (djos-system::store-generation)))
                   ;; Evictions after commit, with no new anchor, must not alter home pages.
                   (djos-system::%mem-set8 #x240000011 99)
                   (djos-system::%mem-set8 #x240001000 98)
                   (djos-system::%mem-set8 #x240002000 97)
                   (djos-system::block-flush 0)
                   (write-line "SLS WRITTEN"))
                 "SLS WRITTEN")
           (boot '((assert (djos-system::discover-sls))
                   (let ((base (+ djos-system::+sls-window+ #x240000000)))
                     (format t "~&SLS READ ~D ~D ~D~%" (djos-system::%mem-ref8 (+ base 17))
                             (djos-system::%mem-ref8 (+ base 4096))
                             (djos-system::%mem-ref8 (+ base #x3fffffff)))))
                 "SLS READ 91 42 55")
           (boot '((djos-system::discover-sls)
                   (defvar *sls-page* (+ djos-system::+sls-window+ #x240000000))
                   (djos-system::%mem-set8 (+ *sls-page* 17) 111)
                   (djos-system::%mem-set8 (+ *sls-page* 4096) 112)
                   (djos-system::call-with-masked-mutex djos-system::*store-lock*
                     (lambda ()
                       (djos-system::%store-write-page djos-system::*sls* *sls-page*)
                       (djos-system::%store-write-page djos-system::*sls* (+ *sls-page* 4096))
                       (djos-system::%sls-publish djos-system::*sls*)
                       (multiple-value-bind (data lba)
                           (djos-system::sls-record (first (djos-system::block-devices)) 2 0)
                         (djos-system::block-write 0 lba data))
                       ;; A torn primary leaves only the redo anchor for discovery.
                       (djos-system::block-write 0 0 (djos-system::lfs-octets 512))
                       (djos-system::block-flush 0)))
                   (write-line "SLS INTERRUPTED"))
                 "SLS INTERRUPTED")
           (boot '((djos-system::discover-sls)
                   (assert (= 2 (djos-system::store-generation)))
                   (let ((base (+ djos-system::+sls-window+ #x240000000)))
                     (assert (= 111 (djos-system::%mem-ref8 (+ base 17))))
                     (assert (= 112 (djos-system::%mem-ref8 (+ base 4096))))
                     (djos-system::%mem-set8 (+ base 17) 113))
                   (assert (= 3 (djos-system::store-checkpoint!)))
                   (write-line "SLS RECOVERED"))
                 "SLS RECOVERED"))
      (delete-file-patiently file))))

(test single-level-store
  "Two frames, three pages, a raw address, an interior pointer, and a fresh boot."
  (let ((file (merge-pathnames (format nil "djos-store-~D.img" (random 1000000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
      (write-sequence (make-array (* 2 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0) out))
    (unwind-protect
         (flet ((check-boot (forms expected)
                  (let ((log (boot-split (cons '(in-package "DJOS-SYSTEM") forms)
                                         :qemu-arguments
                                         (list "-drive" (format nil "file=~A,if=none,format=raw,id=store" file)
                                               "-device" "virtio-blk-pci,drive=store,disable-legacy=on"
                                               "-smp" "2"))))
                    (dolist (e (if (listp expected) expected (list expected)))
                      (is (search e log) "Missing ~S: ~A" e (subseq log (max 0 (- (length log) 2000))))))))
           (check-boot
            '((assert (not (djos-system::mount-store)))
              (djos-system::initialize-store! 0)
              (assert (handler-case (progn (djos-system::initialize-store! 0) nil) (error () t)))
              (djos-system::mount-store 0 2)
              (let* ((root (djos-system::segment-address ">root" 4096))
                     (data (djos-system::segment-address ">data" 8192)))
                (assert (zerop (djos-system::store-byte data)))
                (setf (djos-system::store-pointer root) (+ data 19))
                (djos-system::join-thread
                 (djos-system::make-thread (lambda () (setf (djos-system::store-byte (+ data 19)) 87))))
                (djos-system::%mem-set8 (+ data 4096) 92)
                (assert (minusp (djos-system::%region-query data)))
                (assert (= (djos-system::store-byte (djos-system::store-pointer root)) 87))
                (assert (handler-case (progn (djos-system::%mem-ref8 (+ root 4096)) nil)
                          (djos-system::memory-fault-error () t)))
                (assert (handler-case (progn (djos-system::segment-address ">root" 8192) nil) (error () t)))
                (assert (handler-case (progn (djos-system::segment-address "full" 2097152) nil) (error () t)))
                (djos-system::sync-store! :evict t)
                (assert (minusp (djos-system::%region-query (+ data 4096))))
                (assert (= (djos-system::%mem-ref8 (+ data 4096)) 92))
                (djos-system::sync-store!)
                (setf (djos-system::store-byte (+ data 4096)) 93)
                (djos-system::sync-store!)
                (setf (djos-system::store-root) (+ data 19))
                (assert (= 1 (djos-system::store-checkpoint!)))
                (assert (handler-case (progn (setf (djos-system::store-root) 5) nil) (error () t)))
                (write-line "STORE COMMITTED")))
            "STORE COMMITTED")
           (check-boot
            '((djos-system::make-memory-region 8192)
              (assert (djos-system::mount-store))
              (let* ((pointer (djos-system::store-pointer (djos-system::segment-address ">root")))
                     (data (djos-system::segment-address ">data")))
                (format t "~&STORE RESTORED ~S ~D ~D~%" (= pointer (+ data 19))
                        (djos-system::store-byte pointer) (djos-system::store-byte (+ data 4096)))
                (format t "~&STORE ANCHOR ~S ~D~%" (= (djos-system::store-root) (+ data 19))
                        (djos-system::store-generation))
                (djos-system::store-shutdown!)))
            '("STORE RESTORED T 87 93" "STORE ANCHOR T 1" "not closed cleanly"))
           (check-boot
            '((assert (djos-system::mount-store))
              (write-line "STORE CLEAN"))
            "STORE CLEAN")
           (check-boot
            '((let ((entry (djos-system::block-read 0 1 1)))
                (incf (aref entry 30))
                (djos-system::block-write 0 1 entry))
              (assert (handler-case (progn (djos-system::mount-store) nil) (error () t)))
              (assert (null djos-system::*store-base*))
              (write-line "DAMAGED DIRECTORY REFUSED"))
            "DAMAGED DIRECTORY REFUSED"))
      (delete-file-patiently file))))

(test mapped-files
  "Memory-mapped files (D72) on the volume in memory: a read-only mapping read through its accessors
and as raw memory, a write to it a memory fault; a private mapping never written back; a shared
window of a file written back where it lies, only when changed; two threads writing one mapping; a
text file mapped past its end grows when written back; a file created by mapping it; missing files
and bad arguments; WITH-MAPPED-FILE left by an error still writes back and unmaps; no mapping or
region is left."
  (let ((output (boot-split *mapped-file-forms* :timeout 300)))
    (flet ((has (s)
             "Check for S in the file mapping log, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "INPUT 10000 231 3020100 YES :READ")
      (has "RAW 210")
      (has "READ-ONLY (:FAULT :WRITE) NIL")
      (has "UNMAP T NIL :ERROR")
      (has "PRIVATE 200 NIL T 100")
      (has "WINDOW 80")
      (has "CLEAN NIL")
      (has "BEFORE-SYNC 176")
      (has "SYNC T NIL")
      (has "SYNCED 10000 (175 1 2 3 4 180) 4")
      (has "THREADS 4096 4096 160")
      (has "PAGED 0 215 1 NIL")
      (has "DIRTY (4096) 2")
      (has "RESYNC T NIL NIL (4096) T")
      (has "PAGES-WRITTEN (1 2 3)")
      (has "GROWN \"hello!!!\"")
      (has "CREATED 4096 CAFEBABE")
      (has "MISSING NIL :FILE-ERROR :ERROR")
      (has "BAD :ERROR :ERROR :ERROR")
      (has "UNWOUND :ERROR")
      (has "KEPT \"Hello!!!\"")
      (has "LEFT 0 0")
      (has "DJOS: compiled code returned"))))

(defparameter *page-fault-forms*
  '((in-package "DJOS-CL-USER")
    (defun region-frames () (djos-system::interrupt-field 264))
    (defun fault-outcome (function)
      (handler-case (funcall function)
        (djos-system::memory-fault-error (e) (list :fault (djos-system::memory-fault-error-access e)))
        (error () :error)))
    ;; demand zero: nothing mapped until touched
    (let* ((frames (region-frames))
           (r (djos-system::make-memory-region (* 3 4096) :populate nil)))
      (format t "~&LAZY ~D ~S ~S~%" (- (region-frames) frames) (djos-system::memory-region-populated? r 0)
              (djos-system::memory-region-protection r 4096))
      (format t "~&TOUCH ~D ~D ~S ~S~%" (djos-system::memory-region-ref8 r 5000) (- (region-frames) frames)
              (djos-system::memory-region-populated? r 4096) (djos-system::memory-region-populated? r 0))
      ;; a raw store (a pseudo-atomic primitive) to a page not mapped yet
      (djos-system::%mem-set8 (+ (djos-system::memory-region/address r) 8200) 77)
      (format t "~&RAW ~D ~D~%" (djos-system::memory-region-ref8 r 8200) (- (region-frames) frames))
      ;; an access across two pages, the second not mapped
      (djos-system::release-memory-region-pages r)
      (setf (djos-system::memory-region-ref32 r 4094) #x11223344)
      (format t "~&ACROSS ~X ~D~%" (djos-system::memory-region-ref32 r 4094) (- (region-frames) frames))
      (format t "~&RELEASED ~D ~D ~S ~D~%" (djos-system::release-memory-region-pages r) (- (region-frames) frames)
              (djos-system::memory-region-populated? r 4096) (djos-system::memory-region-ref8 r 4095))
      ;; protection given to pages not mapped yet, kept until they are
      (djos-system::protect-memory-region r :none :start 8192)
      (format t "~&PENDING ~S ~S~%" (djos-system::memory-region-protection r 8192)
              (fault-outcome (lambda () (djos-system::memory-region-ref8 r 8192))))
      (djos-system::destroy-memory-region r)
      (format t "~&LAZY-FREED ~D~%" (- (region-frames) frames)))
    ;; a pager: each page filled when first touched, with its page number
    (let* ((fills 0)
           (r (djos-system::make-memory-region (* 8 4096)
                                               :protection :read
                                               :fill (lambda (region offset address)
                                                       (declare (ignore region))
                                                       (incf fills)
                                                       (dotimes (i 4096) (djos-system::%mem-set8 (+ address i) (floor offset 4096)))))))
      (let ((sum 0) (live (list 1 2 3)))
        (dotimes (i 8) (incf sum (+ i (djos-system::memory-region-ref8 r (+ 100 (* i 4096))))))
        (format t "~&FILLED ~D ~D ~S ~S~%" sum fills (djos-system::memory-region-protection r 0) live))
      (dotimes (i 8) (djos-system::memory-region-ref8 r (* i 4096)))
      (format t "~&ONCE ~D ~S~%" fills (fault-outcome (lambda () (setf (djos-system::memory-region-ref8 r 0) 1))))
      (djos-system::destroy-memory-region r))
    ;; a collection while a fault is being answered: what the faulting code holds survives it
    (let* ((before (djos-system::gc-count))
           (r (djos-system::make-memory-region 4096 :fill (lambda (region offset address)
                                                            (declare (ignore region offset))
                                                            (let ((junk nil))
                                                              (dotimes (i 400000) (push (list i i) junk))
                                                              (djos-system::%mem-set8 address (length junk))))))
           (keep (let ((strings '()))
                   (dotimes (i 1000 (nreverse strings))
                     (push (make-string 3 :initial-element (code-char (+ 65 (mod i 26)))) strings)))))
      (let ((value (djos-system::memory-region-ref8 r 0)))
        (format t "~&COLLECTED ~:[NO~;YES~] ~D ~D ~S~%" (> (djos-system::gc-count) before) value (length keep)
                (list (first keep) (nth 999 keep))))
      (djos-system::destroy-memory-region r))
    ;; a fault handler: writes to a read-only region opened page by page
    (let* ((handled 0)
           (r (djos-system::make-memory-region (* 2 4096) :protection :read
                                               :fault-handler (lambda (region offset access)
                                                                (incf handled)
                                                                ;; true either way: a read is
                                                                ;; "answered" without a change
                                                                (when (eq access :write)
                                                                  (djos-system::protect-memory-region
                                                                   region :read-write :start (* 4096 (floor offset 4096))
                                                                   :end (* 4096 (1+ (floor offset 4096)))))
                                                                t))))
      (setf (djos-system::memory-region-ref8 r 10) 5)
      (setf (djos-system::memory-region-ref8 r 11) 6)
      (format t "~&HANDLED ~D ~D ~S ~S~%" handled (djos-system::memory-region-ref8 r 10)
              (djos-system::memory-region-protection r 0) (djos-system::memory-region-protection r 4096))
      ;; a handler that answers without changing anything: the fault becomes an error
      (djos-system::protect-memory-region r :none)
      (setq handled 0)
      (format t "~&UNANSWERED ~S ~D~%" (fault-outcome (lambda () (djos-system::memory-region-ref8 r 0))) handled)
      (djos-system::destroy-memory-region r))
    ;; four threads touching one region on four CPUs: each page filled once
    (let* ((fills (make-array 64 :initial-element 0))
           (r (djos-system::make-memory-region (* 64 4096)
                                               :fill (lambda (region offset address)
                                                       (declare (ignore region))
                                                       (incf (aref fills (floor offset 4096)))
                                                       (djos-system::%mem-set8 address 1))))
           (threads (mapcar (lambda (k)
                              (djos-system::make-thread
                               (lambda ()
                                 (let ((sum 0))
                                   (dotimes (p 64 sum)
                                     (incf sum (djos-system::memory-region-ref8 r (* 4096 (mod (+ p (* 16 k)) 64)))))))))
                            '(0 1 2 3))))
      (format t "~&THREADS ~S ~S~%" (mapcar #'djos-system::join-thread threads)
              (remove-duplicates (coerce fills 'list)))
      (djos-system::destroy-memory-region r))
    ;; four threads after the same pages (D175): a fault may arrive after another thread has filled the
    ;; page, or, in every other round, while the page is being released; the access is retried
    (let ((wrong '()))
      (dotimes (round 600)
        (let* ((r (djos-system::make-memory-region (* 64 4096)
                                                   :fill (lambda (region offset address)
                                                           (declare (ignore region offset))
                                                           (djos-system::%mem-set8 address 1))))
               (threads (mapcar (lambda (k)
                                  (declare (ignore k))
                                  (djos-system::make-thread
                                   (lambda ()
                                     (handler-case (let ((sum 0))
                                                     (dotimes (p 64 sum)
                                                       (incf sum (djos-system::memory-region-ref8 r (* 4096 p)))))
                                       (error () :fault)))))
                                '(0 1 2 3))))
          (when (oddp round) (dotimes (i 4) (djos-system::release-memory-region-pages r)))
          (dolist (sum (mapcar #'djos-system::join-thread threads))
            (unless (eql sum 64) (push (list (if (oddp round) :released :filled) sum) wrong)))
          (djos-system::destroy-memory-region r)))
      (format t "~&RACES ~D ~S~%" (length wrong) (remove-duplicates wrong :test #'equal)))
    ;; the states those races pass through, held on purpose (D175): a fault already answered; a page
    ;; whose entry another thread, holding the mutex, has closed or unmapped for 50 ms
    (let* ((r (djos-system::make-memory-region 4096 :fill (lambda (region offset address)
                                                            (declare (ignore region offset))
                                                            (djos-system::%mem-set8 address 7))))
           (at (djos-system::memory-region/address r)))
      (flet ((meanwhile (change restore)
               (let* ((ready nil)
                      (other (djos-system::make-thread
                              (lambda ()
                                (djos-system::call-with-mutex (djos-system::memory-region/mutex r)
                                  (lambda ()
                                    (funcall change)
                                    (setq ready t)
                                    (sleep 1/20)
                                    (funcall restore)))))))
                 (do () (ready) (djos-system::thread-yield))
                 (prog1 (fault-outcome (lambda () (djos-system::memory-region-ref8 r 0)))
                   (djos-system::join-thread other)))))
        (format t "~&STATES ~S ~S ~S ~S~%"
                (djos-system::memory-region-ref8 r 0)
                (fault-outcome (lambda () (djos-system::%region-fault at 0 0)))
                (meanwhile (lambda () (djos-system::%region-protect at 1 0))
                           (lambda () (djos-system::%region-protect at 1 3)))
                (meanwhile (lambda () (djos-system::%region-unmap at 1))
                           (lambda () (setf (svref (djos-system::memory-region/populated r) 0) nil))))
        ;; a protection that does refuse is still an error
        (djos-system::protect-memory-region r :none)
        (format t "~&REFUSED ~S~%" (fault-outcome (lambda () (djos-system::memory-region-ref8 r 0)))))
      (djos-system::destroy-memory-region r))
    (format t "~&REGIONS ~D~%" (length (djos-system::memory-regions))))
  "Guest forms for PAGE-FAULTS.  Report frame use and access outcomes as deferred pages
are populated, including faults raised concurrently by several worker threads.")

(test page-faults
  "Resumable page faults (D73), on four CPUs: regions populated on demand, zeroed or filled by a
pager when first touched (by the accessors, by a raw pseudo-atomic store, by an access across two
pages), released and filled again, with protections given to pages not mapped yet; a collection
inside a fault leaves what the faulting code holds intact; a fault handler opens pages for writing
and the writes go on; one that answers without changing anything makes the fault an error; four
threads touching one region fill each page once; 600 rounds of four threads after the same pages, some
being released meanwhile, see no false fault (D175)."
  (let ((output (boot-split *page-fault-forms* :timeout 300 :qemu-arguments '("-smp" "4"))))
    (flet ((has (s)
             "Require S in the page fault probe's log, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "LAZY 0 NIL :READ-WRITE")
      (has "TOUCH 0 1 T NIL")
      (has "RAW 77 2")
      (has "ACROSS 11223344 2")
      (has "RELEASED 2 0 NIL 0")
      (has "PENDING :NONE (:FAULT :READ)")
      (has "LAZY-FREED 0")
      (has "FILLED 56 8 :READ (1 2 3)")
      (has "ONCE 8 (:FAULT :WRITE)")
      (has "COLLECTED YES 128 1000 (\"AAA\" \"LLL\")")
      (has "HANDLED 1 5 :READ-WRITE :READ")
      (has "UNANSWERED (:FAULT :READ) 17")
      (has "THREADS (64 64 64 64) (1)")
      (has "RACES 0 NIL")
      (has "STATES 7 NIL 7 7")
      (has "REFUSED (:FAULT :READ)")
      (has "REGIONS 0")
      (has "DJOS: compiled code returned"))))

(defparameter *completion-port-forms*
  '((in-package "DJOS-CL-USER")
    (defun cp-wait-until (predicate)
      ;; yields until PREDICATE is true, for at most about 5 seconds
      (let ((end (+ (get-internal-real-time) (* 5 internal-time-units-per-second))))
        (do () ((or (funcall predicate) (> (get-internal-real-time) end))) (djos-system::thread-yield))
        (funcall predicate)))
    ;; FIFO: packets come out in the order they went in
    (let ((port (djos-system::make-completion-port :name "fifo")))
      (dotimes (i 20) (djos-system::post-completion port i :bytes (* i 10)))
      (format t "~&QUEUED ~D~%" (djos-system::completion-port-queued-count port))
      (format t "~&FIFO ~S~%" (let ((in-order t))
                                (dotimes (i 20 in-order)
                                  (unless (eql (djos-system::completion/key (djos-system::get-completion port)) i)
                                    (setq in-order nil)))))
      (format t "~&RUNNING ~D~%" (djos-system::completion-port-running-count port))
      ;; nothing queued: a timeout of 0 returns at once, a short one after its time
      (let ((start (get-internal-real-time)))
        (format t "~&TIMEOUT ~S ~S ~S ~D~%"
                (djos-system::get-completion port :timeout 0)
                (djos-system::get-completion port :timeout 1/10)
                (>= (- (get-internal-real-time) start) (floor internal-time-units-per-second 20))
                (djos-system::completion-port-waiting-count port))))
    ;; LIFO: the worker that waited last gets the first packet
    (let* ((port (djos-system::make-completion-port :name "lifo" :concurrency 4))
           (worker (lambda (name) (lambda () (list name (djos-system::completion/key (djos-system::get-completion port :timeout 10))))))
           (a (djos-system::make-thread (funcall worker :a)))
           (ok-a (cp-wait-until (lambda () (= (djos-system::completion-port-waiting-count port) 1))))
           (b (djos-system::make-thread (funcall worker :b)))
           (ok-b (cp-wait-until (lambda () (= (djos-system::completion-port-waiting-count port) 2)))))
      (djos-system::post-completion port :first)
      (let ((first (djos-system::join-thread b :default :failed)))
        (djos-system::post-completion port :second)
        (format t "~&LIFO ~S ~S ~S ~S~%" ok-a ok-b first (djos-system::join-thread a :default :failed))))
    ;; the ceiling: six workers on a port that runs two at a time
    (let* ((port (djos-system::make-completion-port :name "ceiling" :concurrency 2))
           (lock (djos-system::make-mutex))
           (active 0) (most 0) (done 0)
           (work (lambda (packet)
                   (declare (ignore packet))
                   (djos-system::call-with-mutex lock (lambda () (incf active) (setf most (max most active))))
                   (sleep 1/500)
                   (djos-system::call-with-mutex lock (lambda () (decf active) (incf done)))))
           (workers (map-into (make-list 6)
                              (lambda ()
                                (djos-system::make-thread
                                 (lambda ()
                                   (djos-system::run-completion-worker
                                    port :until (lambda (packet) (eq (djos-system::completion/key packet) :stop)))
                                   t))))))
      (dotimes (i 60) (djos-system::post-completion port i :context work))
      (dotimes (i 6) (djos-system::post-completion port :stop))
      (let ((joined (mapcar #'djos-system::join-thread workers)))
        (format t "~&CEILING ~D ~D ~S ~D~%" most done joined (djos-system::completion-port-running-count port))))
    ;; a worker whose thread ends without leaving frees its slot
    (let ((port (djos-system::make-completion-port :name "dead")))
      (djos-system::post-completion port 1)
      (djos-system::join-thread (djos-system::make-thread (lambda () (djos-system::get-completion port))))
      (djos-system::post-completion port 2)
      (format t "~&DEAD-SLOT ~S~%"
              (let ((p (djos-system::get-completion port :timeout 2))) (and p (djos-system::completion/key p)))))
    ;; requests: ISSUE-IO returns at once; the packets come back in order, with their statuses
    (let* ((port (djos-system::make-completion-port :name "io"))
           (resumed '())
           (s1 (djos-system::issue-io port :read (lambda () (sleep 1/20) 512)
                                      :context (lambda (packet) (push (list :resumed (djos-system::completion/bytes packet)) resumed))))
           (state (djos-system::io-status/state s1))
           (s2 (djos-system::issue-io port :fail (lambda () (error "device gone"))))
           (s3 (djos-system::issue-io port :write (lambda () (values 4 :written)))))
      (let ((packets (map-into (make-list 3) (lambda () (djos-system::get-completion port :timeout 5)))))
        (dolist (p packets) (when (functionp (djos-system::completion/context p)) (funcall (djos-system::completion/context p) p)))
        (format t "~&IO ~S ~S ~S ~S ~S ~S ~S ~S~%" state (mapcar #'djos-system::completion/key packets)
                (djos-system::io-status/state s1) (djos-system::io-status/information s1) resumed
                (djos-system::io-status/state s2)
                (princ-to-string (first (djos-system::io-status/values s2)))
                (djos-system::io-status/values s3))
        (format t "~&SAME-STATUS ~S~%" (eq (djos-system::completion/status (first packets)) s1)))
      (djos-system::close-completion-port port)
      (format t "~&CLOSED ~S~%" (djos-system::completion-port/io-thread port)))
    ;; many short timeouts against many posts on four CPUs: no packet is lost or taken twice
    (let* ((port (djos-system::make-completion-port :name "stress" :concurrency 4))
           (lock (djos-system::make-mutex))
           (count 0) (sum 0)
           (workers (map-into (make-list 6)
                              (lambda ()
                                (djos-system::make-thread
                                 (lambda ()
                                   (do () ((>= count 2000))
                                     (let ((p (djos-system::get-completion port :timeout 1/1000)))
                                       (when p
                                         (djos-system::call-with-mutex
                                          lock (lambda () (incf count) (incf sum (djos-system::completion/key p)))))))))))))
      (dotimes (i 2000)
        (djos-system::post-completion port i)
        (when (zerop (mod i 7)) (djos-system::thread-yield)))
      (mapc #'djos-system::join-thread workers)
      (format t "~&STRESS ~D ~D ~D ~D~%" count sum (djos-system::completion-port-queued-count port)
              (djos-system::completion-port-waiting-count port))))
  "Guest forms for COMPLETION-PORTS.  Report packet order, wait timeouts and the results
of dispatching queued I/O completions to workers on multiple CPUs.")

(test completion-ports
  "I/O completion ports (D78), on four CPUs: packets come out in order; a timeout returns NIL; the
worker that waited last is woken first; six workers on a port of concurrency 2 never run more than
two packets at once; a worker's thread that ends frees its slot; ISSUE-IO returns a pending status at
once, and its packets arrive in order with the operation's values, an error, and a continuation; 2000
packets against workers with 1 ms timeouts arrive once each."
  (let ((output (boot-split *completion-port-forms* :timeout 300 :qemu-arguments '("-smp" "4"))))
    (flet ((has (s)
             "Require S in the completion port transcript, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "QUEUED 20")
      (has "FIFO T")
      (has "RUNNING 1")
      (has "TIMEOUT NIL NIL T 0")
      (has "LIFO T T (:B :FIRST) (:A :SECOND)")
      (has "CEILING 2 60 (T T T T T T) 0")
      (has "DEAD-SLOT 2")
      (has "IO :PENDING (:READ :FAIL :WRITE) :SUCCESS 512 ((:RESUMED 512)) :ERROR \"device gone\" (4 :WRITTEN)")
      (has "SAME-STATUS T")
      (has "CLOSED NIL")
      (has "STRESS 2000 1999000 0 0")
      (has "DJOS: compiled code returned"))))

(defparameter *hang-forms*
  '((in-package "DJOS-CL-USER")
    ;; 1. a task whose thread is over, and another thread that got its block
    (let* ((over (djos-system::make-thread (lambda () t)))
           (process (djos-system::make-process 0 "/over" over nil nil))
           (task (djos-system::make-task process over 77))
           (go-on t))
      (djos-system::join-thread over)
      (setf (djos-system::process-task/block task) (djos-system::thread/block over)
            (djos-system::process-task/pending task) 512)
      (let* ((others (let more ((n 0) (threads '()))
                       (if (or (= n 40)
                               (and threads (eql (djos-system::thread/block (first threads)) (djos-system::thread/block over))))
                           threads
                           (more (1+ n) (cons (djos-system::make-thread
                                               (lambda () (let wait () (when go-on (sleep 1/100) (wait)))))
                                              threads)))))
             (block (djos-system::thread/block over))
             (word (lambda (offset) (djos-system::%mem-ref32 (+ block offset)))))
        (format t "~&REUSED-BLOCK ~S~%" (eql (djos-system::thread/block (first others)) block))
        (let ((wake (funcall word #.(djos-constants:thread-offset :wake))))
          (djos-system::signal-update task)
          (djos-system::kill-task task)
          (format t "~&STALE-TASK ~D ~D ~D~%" (funcall word #.(djos-constants:thread-offset :kill))
                  (funcall word #.(djos-constants:thread-offset :signal))
                  (- (funcall word #.(djos-constants:thread-offset :wake)) wake)))
        ;; a task whose thread lives hears of both
        (let ((live (djos-system::make-task process (first others) 78)))
          (setf (djos-system::process-task/block live) block (djos-system::process-task/pending live) 512)
          (djos-system::signal-update live)
          (djos-system::kill-task live)
          (format t "~&LIVE-TASK ~D ~D~%" (funcall word #.(djos-constants:thread-offset :kill))
                  (funcall word #.(djos-constants:thread-offset :signal)))
          (djos-system::%mem-set32 (+ block #.(djos-constants:thread-offset :kill)) 0)
          (djos-system::%mem-set32 (+ block #.(djos-constants:thread-offset :signal)) 0))
        (setq go-on nil)
        (mapc #'djos-system::join-thread others)))
    ;; 2. another worker empties a Win32 port as soon as this one's wait has ended
    (let ((port (djos-system::make-w-port)) (wait #'djos-system::w-wait-until))
      (unwind-protect
           (progn
             (setf (symbol-function 'djos-system::w-wait-until)
                   (lambda (test milliseconds &rest keys)
                     (declare (ignore milliseconds keys))
                     (prog1 (if (funcall test) :done :timeout) (djos-system::w-take-packets port 10))))
             (djos-system::w-post-packet port 1 2 0 3)
             (format t "~&RIVAL ~S~%" (multiple-value-list (djos-system::w-wait-packets port 1 1000)))
             (format t "~&NONE ~S~%" (multiple-value-list (djos-system::w-wait-packets port 1 1000)))
             (setf (djos-system::w-port/closed port) t)
             (format t "~&SHUT ~S~%" (multiple-value-list (djos-system::w-wait-packets port 1 1000))))
        (setf (symbol-function 'djos-system::w-wait-until) wait)))
    ;; 4. a worker is handed a packet, then thrown out of its wait: the packet stays first in the queue
    (let* ((port (djos-system::make-completion-port :name "thrown")) (go-on t)
           (worker (djos-system::make-thread
                    (lambda ()
                      (catch :out (djos-system::get-completion port))
                      (let wait () (when go-on (sleep 1/100) (wait)))))))
      (let wait () (unless (= 1 (djos-system::completion-port-waiting-count port)) (djos-system::thread-yield) (wait)))
      (djos-system::interrupt-thread worker
                                     (lambda ()
                                       (djos-system::post-completion port :first)
                                       (djos-system::post-completion port :second)
                                       (throw :out nil)))
      (sleep 1/5)
      (flet ((next () (let ((p (djos-system::get-completion port :timeout 1))) (and p (djos-system::completion/key p)))))
        (format t "~&THROWN ~S ~S ~D ~D~%" (next) (next) (djos-system::completion-port-queued-count port)
                (djos-system::completion-port-running-count port))
        ;; the queue's tail is right after the packet went back
        (djos-system::post-completion port :third)
        (format t "~&TAIL ~S~%" (next)))
      (setq go-on nil)
      (djos-system::join-thread worker))
    ;; no memory for a wake word: the port and its I/O queue stay usable
    (let ((port (djos-system::make-completion-port :name "poor")) (take #'djos-system::take-wake-word))
      (setf (symbol-function 'djos-system::take-wake-word) (lambda () (error "no DMA memory")))
      (unwind-protect
           (format t "~&POOR ~S ~S ~D~%"
                   (handler-case (djos-system::get-completion port :timeout 1) (error () :refused))
                   (handler-case (djos-system::issue-io port :lost (lambda () 1)) (error () :refused))
                   (length (djos-system::completion-port/io-requests port)))
        (setf (symbol-function 'djos-system::take-wake-word) take))
      (format t "~&LOCKS ~S ~S~%" (djos-system::mutex/owner (djos-system::completion-port/lock port))
              (djos-system::mutex/owner (djos-system::completion-port/io-lock port)))
      (when (djos-system::mutex/owner (djos-system::completion-port/lock port))
        (djos-system::release-mutex (djos-system::completion-port/lock port)))
      (djos-system::post-completion port :after)
      (format t "~&AFTER ~S~%" (djos-system::completion/key (djos-system::get-completion port :timeout 1))))
    ;; 3. a device's mutex: an interrupt waits for its release, and handlers of an error run without it
    (let* ((mutex (djos-system::make-mutex :name "device")) (holding nil) (seen '())
           (worker (djos-system::make-thread
                    (lambda ()
                      (djos-system::call-with-io-mutex mutex
                        (lambda ()
                          (setq holding t)
                          (let wait ((end (+ (get-internal-real-time) (floor internal-time-units-per-second 5))))
                            (when (< (get-internal-real-time) end) (djos-system::thread-yield) (wait end)))
                          (push :released seen)))))))
      (let wait () (unless holding (djos-system::thread-yield) (wait)))
      (djos-system::interrupt-thread worker
                                     (lambda () (push (if (djos-system::holding-mutex? mutex) :held :free) seen)))
      (djos-system::join-thread worker)
      (format t "~&INTERRUPTED ~S~%" (reverse seen))
      (format t "~&HANDLER ~S~%"
              (block nil
                (handler-bind ((error (lambda (e) (return (list (princ-to-string e) (djos-system::mutex/owner mutex))))))
                  (djos-system::call-with-io-mutex mutex (lambda () (error "device gone")))))))
    ;; a mutex the thread holds already: refused at once, however it is taken
    (let ((mutex (djos-system::make-mutex :name "mine")))
      (flet ((outcome (thunk) (handler-case (funcall thunk) (djos-system::mutex-self-deadlock (e) (princ-to-string e)))))
        (djos-system::grab-mutex mutex)
        (format t "~&AGAIN ~S~%" (outcome (lambda () (djos-system::grab-mutex mutex))))
        (format t "~&NESTED ~S~%" (outcome (lambda () (djos-system::call-with-mutex mutex (lambda () :ran)))))
        (format t "~&TRY ~S ~S ~S~%" (djos-system::grab-mutex mutex :waitp nil)
                (djos-system::call-with-recursive-mutex mutex (lambda () :recursive))
                (djos-system::holding-mutex? mutex))
        (djos-system::release-mutex mutex)
        (format t "~&FREE ~S~%" (djos-system::call-with-mutex mutex (lambda () :ran))))))
  "Guest forms for HANGS: each brings about on purpose an interleaving that left a thread waiting for ever.")

(test hangs
  "D209: a signal or a kill for a program's thread that is over does not reach the thread that got its block; a
Win32 completion port's waiter keeps the packet its wait saw, and hears of a closed port only when it is closed; a
worker thrown out of GET-COMPLETION leaves its packet to another; a wake word that cannot be made leaves no lock
held; an interrupt or an error's handler never runs with a device's mutex held; waiting for one's own mutex is an
error."
  (let ((output (boot-split *hang-forms* :qemu-arguments '("-smp" "2"))))
    (dolist (line '("REUSED-BLOCK T" "STALE-TASK 0 0 0" "LIVE-TASK 1 1"
                    "RIVAL (:DONE ((1 2 0 3)))" "NONE (:TIMEOUT NIL)" "SHUT (:CLOSED NIL)"
                    "THROWN :FIRST :SECOND 0 1" "TAIL :THIRD"
                    "POOR :REFUSED :REFUSED 0" "LOCKS NIL NIL" "AFTER :AFTER"
                    "INTERRUPTED (:RELEASED :FREE)" "HANDLER (\"device gone\" NIL)"
                    "AGAIN \"This thread already holds the mutex \\\"mine\\\": waiting for it would never end.\""
                    "NESTED \"This thread already holds the mutex \\\"mine\\\": waiting for it would never end.\""
                    "TRY NIL :RECURSIVE T" "FREE :RAN"))
      (is (search line output) "missing ~S in:~%~A" line (subseq output (max 0 (- (length output) 4000)))))))

(defparameter *driver-failure-forms*
  '((in-package "DJOS-CL-USER")
    (defun df-general-protection () (djos-system::%mem-ref8 #x800000000000))   ; not canonical: #GP
    (defun df-page-fault () (djos-system::%mem-ref8 #x7FF000000000))           ; not mapped: #PF
    ;; an exception in a thread other than thread 0 ends that thread only
    (format t "~&EXCEPTIONS ~S~%"
            (list (djos-system::join-thread (djos-system::make-thread #'df-general-protection) :default :died)
                  (djos-system::join-thread (djos-system::make-thread #'df-page-fault) :default :died)
                  (djos-system::join-thread (djos-system::make-thread (lambda () (+ 1 2))) :default :died)))
    ;; a mutex whose owner died is taken over
    (let* ((mutex (djos-system::make-mutex :name "device"))
           (crasher (djos-system::make-thread (lambda () (djos-system::grab-mutex mutex) (df-general-protection)))))
      (djos-system::join-thread crasher :default nil)
      (format t "~&ABANDONED ~S ~D ~S~%" (djos-system::grab-mutex mutex) (djos-system::mutex/abandoned mutex)
              (djos-system::holding-mutex? mutex))
      (djos-system::release-mutex mutex)
      (format t "~&REUSED ~S ~D~%"
              (djos-system::join-thread (djos-system::make-thread
                                         (lambda () (djos-system::call-with-mutex mutex (lambda () :ok)))))
              (djos-system::mutex/abandoned mutex)))
    ;; a completion port's I/O thread crashes: its request fails, the next ones run on a new thread
    (let* ((port (djos-system::make-completion-port :name "disk"))
           (before (djos-system::issue-io port :before (lambda () 1)))
           (crash (djos-system::issue-io port :crash #'df-page-fault))
           (after (djos-system::issue-io port :after (lambda () 2)))
           (packets (map-into (make-list 3) (lambda () (djos-system::get-completion port :timeout 10)))))
      (format t "~&PORT ~S ~S ~S ~S~%"
              (mapcar (lambda (p) (and p (djos-system::completion/key p))) packets)
              (mapcar #'djos-system::io-status/state (list before crash after))
              (typep (first (djos-system::io-status/values crash)) 'djos-system::driver-failure)
              (djos-system::io-status/values after))
      (let ((s (djos-system::issue-io port :again (lambda () 3))))
        (djos-system::get-completion port :timeout 10)
        (format t "~&AGAIN ~S ~S~%" (djos-system::io-status/state s) (djos-system::io-status/values s)))
      (djos-system::close-completion-port port))
    ;; the machine goes on: threads and collections still work
    (format t "~&STILL ~S~%"
            (mapcar #'djos-system::join-thread
                    (mapcar (lambda (i)
                              (djos-system::make-thread
                               (lambda () (length (map-into (make-list (* 20000 (1+ i))) (lambda () (list i)))))))
                            '(0 1 2)))))
  "Guest forms for DRIVER-FAILURES.  Trigger processor faults in workers and report their
termination, mutex recovery and the ability of other threads to allocate afterward.")

(test driver-failures
  "Driver failures are contained in software (D79), on two CPUs: a general-protection fault and a
page fault in threads other than thread 0 end those threads only; a mutex whose owner died is taken
over; a completion port whose I/O thread crashes fails the request it was running with a
DRIVER-FAILURE, keeps the order of the packets and runs the later requests on a new thread; threads
and collections go on."
  (let ((output (boot-split *driver-failure-forms* :timeout 300 :qemu-arguments '("-smp" "2"))))
    (flet ((has (s)
             "Require S in the driver fault log, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "DJOS: a thread took exception 13 at RIP ")
      (has "DJOS: a thread took exception 14 at RIP ")
      (has "EXCEPTIONS (:DIED :DIED 3)")
      (has "ABANDONED T 1 T")
      (has "REUSED :OK 1")
      (has "PORT (:BEFORE :CRASH :AFTER) (:SUCCESS :ERROR :SUCCESS) T (2)")
      (has "AGAIN :SUCCESS (3)")
      (has "STILL (20000 40000 60000)")
      (has "DJOS: compiled code returned")
      (is (not (search "PANIC" output)) "a panic:~%~A" output))))

;;; ------------------------------------------------------------------------------------------
;;; The IR (D74): conversion, analysis and the verifier, on the host

(in-suite clc)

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

(test restricted-stack
  "Check that the restricted stack bound includes the caller's live operand and argument
at a nested call.  Reject an undersized or missing bound and incompatible runtime mode."
  (multiple-value-bind (code bounds)
      (djos-clc:compile-unit-to-lap *restricted-probe* :restricted-stack-bytes 112)
    (is (equal '((restricted-entry . 112) (twice . 64)) bounds))
    (is (plusp (length (djos-clc::asm-object-bytes code)))))
  (signals error (djos-clc:compile-unit-to-lap *restricted-probe* :restricted-stack-bytes 111))
  (signals error (djos-clc:compile-unit-to-lap *restricted-probe* :restricted-stack-bytes nil))
  (signals error (djos-clc:compile-unit-to-lap *restricted-probe* :runtime t :restricted-stack-bytes 512))
  (is (plusp (length (djos-clc::unit-object-bytes
                      '((defun copy-byte (dst src)
                          (djos-system::%mem-set8 dst (djos-system::%mem-ref8 src))))
                      :restricted-stack-bytes 128)))))

(test restricted-effects
  "No unchecked call, implicit runtime fallback, dynamic state or escape into inline code."
  (dolist (body '((cons n nil) (if nil (cons n n) n) (+ n 1) (lambda () n)
                  (djos-system::%wait-word n 0 1) (djos-system::%thread-yield)
                  (unwind-protect n n) (catch n (throw n 0))
                  (let ((*s* n)) (declare (special *s*)) *s*)
                  (funcall n) (unknown n) (djos-system::%raw-call unknown n)
                  (djos-system::%lap () nil (nop)) (djos-system::%arg 1)
                  (cl:let next ((i n)) (djos-system::%fx+ (next i) 1))
                  (cl:let next ((i n)) (next i i))
                  (cl:let next ((i n)) (function next))
                  (cl:let next ((i n (cons n n))) i)
                  (probe) (probe n)))
    (signals error
      (djos-clc:compile-unit-to-lap `((defun probe (n) ,body)) :restricted-stack-bytes 1024)))
  (signals error
    (djos-clc:compile-unit-to-lap '((defun a () (b)) (defun b () (a))) :restricted-stack-bytes 1024))
  (signals error
    (djos-clc:compile-unit-to-lap '((defun a () (b)) (defun b () (cons nil nil))) :restricted-stack-bytes 1024)))

(defun analyzed-ir (form)
  "The root function whose body is FORM, converted in the null lexical environment, verified,
analyzed and verified again."
  (let ((root (djos-clc::make-fn :name 'root)))
    (let ((djos-clc::*current-fn* root) (djos-clc::*ltv-forms* '()) (djos-clc::*ltv-cells* '()))
      (setf (djos-clc::fn/body root) (djos-clc::convert form nil)))
    (djos-clc::verify-ir root)
    (djos-clc::analyze-function root)
    (djos-clc::verify-ir root :analyzed t)))

(defun ir-nodes (fn kind)
  "Return nodes of KIND in depth-first preorder through FN's body, descending into
each closure's function body when its closure node is visited."
  (let ((found '()))
    (labels ((walk (node)
               "Collect matching NODE before traversing nested functions and ordinary children."
               (when (eq (djos-clc::node/kind node) kind) (push node found))
               (when (djos-clc::closure-node? node)
                 (walk (djos-clc::fn/body (djos-clc::closure-node/fn node))))
               (djos-clc::map-children #'walk node)))
      (walk (djos-clc::fn/body fn)))
    (nreverse found)))

(test ir-closure-analysis
  "Check that analysis boxes an assigned capture but not a read-only one.  Nested closures
must list free variables in first-reference order, including variables carried for an inner closure."
  (let* ((root (analyzed-ir '(let ((n 0) (m 1) (k 2))
                              (lambda () (setq n (cons m n)) (lambda () (cons k m))))))
         (closures (mapcar #'djos-clc::closure-node/fn (ir-nodes root :closure)))
         (vars (djos-clc::bind-node/vars (first (ir-nodes root :bind)))))
    (destructuring-bind (n m k) vars
      (is (and (djos-clc::var/captured n) (djos-clc::var/assigned n) (djos-clc::var-boxed? n)))
      (is (and (djos-clc::var/captured m) (not (djos-clc::var-boxed? m))))
      (is (and (djos-clc::var/captured k) (not (djos-clc::var/assigned k))))
      ;; free lists in the order of first references; the outer closure carries the inner one's
      (is (equal (list n m k) (djos-clc::fn/free (first closures))))
      (is (equal (list k m) (djos-clc::fn/free (second closures)))))))

(test ir-exit-analysis
  "Distinguish local RETURN-FROM and GO nodes from exits that require unwinding across
closures, special bindings, protected forms or CATCH.  Check both node IDs and TAGBODY state."
  (flet ((return-ids (form)
           "Map FORM's analyzed RETURN nodes to booleans indicating nonlocal exit IDs."
           (mapcar (lambda (node) (and (djos-clc::return-node/id node) t))
                   (ir-nodes (analyzed-ir form) :return))))
    ;; local, from a closure, across a special binding, across UNWIND-PROTECT's protected form only
    (is (equal '(nil) (return-ids '(block b (return-from b 1)))))
    (is (equal '(t) (return-ids '(block b (lambda () (return-from b 1))))))
    (is (equal '(t nil) (return-ids '(block b (let ((x 1)) (declare (special x)) (return-from b x))
                                      (block c (let ((y 1)) (return-from c y)))))))
    ;; Exiting the cleanup must also restore the destination's interrupt mask.
    (is (equal '(t t) (return-ids '(block b (unwind-protect (return-from b 1) (return-from b 2))))))
    (is (equal '(nil) (return-ids '(unwind-protect nil (block b (return-from b 2))))))
    (let* ((root (analyzed-ir '(tagbody top (catch 'x (go top)) (go top))))
           (tb (djos-clc::tagbody-node/tb (first (ir-nodes root :tagbody)))))
      (is (djos-clc::tb/nonlocal tb))
      (is (equal '(t nil) (mapcar (lambda (node) (and (djos-clc::go-node/id node) t)) (ir-nodes root :go)))))))

(test ir-sexp-shape
  "Check the exact IR-SEXP representation of a lexical binding, conditional and global
call, and of a local block exit whose return node needs no nonlocal ID."
  (is (equal '(:bind ((:var x)) ((:const 1)) (:if (:ref (:var x)) (:gcall foo ((:const "a"))) (:const nil)))
             (djos-clc::ir-sexp (djos-clc::fn/body (analyzed-ir '(let ((x 1)) (if x (foo "a") nil)))))))
  (is (equal '(:block b (:return b nil (:const 1)))
             (djos-clc::ir-sexp (djos-clc::fn/body (analyzed-ir '(block b (return-from b 1))))))))

(test ir-verifier-rejects
  "Require the verifier to reject out-of-scope references and returns, malformed fields,
duplicate bindings and missing free variables after analysis, but accept a valid binding."
  (flet ((rejects? (body &rest keys)
           "Build a fresh function with BODY and return true if VERIFY-IR signals with KEYS."
           (let ((root (djos-clc::make-fn :name 'root)))
             (setf (djos-clc::fn/body root) (funcall body root))
             (handler-case (progn (apply #'djos-clc::verify-ir root keys) nil)
               (error () t)))))
    ;; a reference outside the variable's scope
    (is (rejects? (lambda (root) (djos-clc::make-ref-node (djos-clc::make-var 'x nil root)))))
    ;; a field of the wrong type
    (is (rejects? (lambda (root) (declare (ignore root)) (djos-clc::make-if-node 1 2 3))))
    ;; a variable bound twice
    (is (rejects? (lambda (root)
                    (let ((x (djos-clc::make-var 'x nil root)))
                      (djos-clc::make-bind-node (list x) (list djos-clc::+nil-node+)
                                                (djos-clc::make-bind-node (list x) (list djos-clc::+nil-node+)
                                                                          djos-clc::+nil-node+))))))
    ;; a RETURN outside its block
    (is (rejects? (lambda (root)
                    (djos-clc::make-return-node (djos-clc::make-blk :name 'b :owner root) djos-clc::+nil-node+))))
    ;; analyzed, but the closed-over variable is on no free list
    (is (rejects? (lambda (root)
                    (let* ((x (djos-clc::make-var 'x nil root))
                           (inner (djos-clc::make-fn :name 'inner :parent root
                                                     :body (djos-clc::make-ref-node x))))
                      (setf (djos-clc::var/captured x) t)
                      (djos-clc::make-bind-node (list x) (list djos-clc::+nil-node+)
                                                (djos-clc::make-closure-node inner))))
                  :analyzed t))
    ;; and a well-formed tree passes
    (is (not (rejects? (lambda (root)
                         (let ((x (djos-clc::make-var 'x nil root)))
                           (djos-clc::make-bind-node (list x) (list djos-clc::+nil-node+) (djos-clc::make-ref-node x)))))))))

(test labels-are-not-interned
  "The labels of a unit are uninterned and go with it: SBCL's space for interned keywords holds 63 MB and never grows,
and a build that interned its labels came within 2 MB of filling it."
  (let ((labels (remove-if-not #'lap::label?
                               (mapcar (lambda (item) (and (consp item) (eq (first item) :label) (second item)))
                                       (djos-clc:compile-unit-to-lap
                                        '((defun kept (f g) (multiple-value-prog1 (funcall f) (if (funcall g) (list f) g))))
                                        :name "UNINTERNED")))))
    (is (find-if (lambda (label) (search "-FIRST" (symbol-name label))) labels)) ; made from another label
    (is (null (remove-if-not (lambda (label) (and (eql 0 (search "UNINTERNED-" (symbol-name label)))
                                                  (or (symbol-package label) (find-symbol (symbol-name label) "KEYWORD"))))
                             labels)))))

(test ir-verifies-runtime
  "Compile the runtime as one unit, and each of *SEPARATE-RUNTIME-FILES* and each corpus separately, with IR verification
enabled before and after analysis.  Require every compilation to emit a nonempty object."
  (let ((djos-clc::*verify-ir* t))
    (split-runtime)                     ; the runtime's macros, for the corpora
    (is (plusp (length (djos-clc::unit-object-bytes (runtime-forms) :name "RT" :runtime t))))
    (dolist (file *separate-runtime-files*)
      (is (plusp (length (djos-clc::unit-object-bytes (runtime-file-forms file) :name "RT" :runtime t)))))
    (dolist (corpus *corpora*)
      (is (plusp (length (djos-clc::unit-object-bytes (cons '(djos-system::compile-mode :normal :dump-macros t)
                                                             (read-test-forms corpus))
                                                       :name "TEST")))))))

;;; The optimizer (D75)

(defun optimized-sexp (form)
  "IR-SEXP of FORM's tree after analysis and optimization, verified."
  (let ((root (analyzed-ir form)))
    (djos-clc::optimize-function root)
    (djos-clc::verify-ir root :analyzed t)
    (djos-clc::ir-sexp (djos-clc::fn/body root))))

(defun lifted-sexps (form)
  "The IR-SEXP of FORM's tree after lifting, hoisting and drifting, and of each function lifted out of it, verified."
  (let ((root (analyzed-ir form)) (djos-clc::*ltv-cells* '()) (sexps '()))
    (djos-clc::optimize-function root)
    (djos-clc::lift-and-drift root)
    (djos-clc::map-unit-functions
     (lambda (fn)
       (djos-clc::verify-ir fn :analyzed t)
       (push (djos-clc::ir-sexp (djos-clc::fn/body fn)) sexps))
     root)
    (nreverse sexps)))

(test lambda-lifting
  "Which local functions are lifted and which closures are hoisted (D178). A form's own LAMBDA stands for a DEFUN's."
  (flet ((calls (form) (ir-contains? (lifted-sexps form) :kcall))
         (functions (form) (length (lifted-sexps form)))
         (closures (form)
           (labels ((walk (x) (if (consp x) (+ (if (eq (car x) :closure) 1 0) (walk (car x)) (walk (cdr x))) 0)))
             (walk (lifted-sexps form)))))
    ;; a loop over a free variable
    (let ((form '(lambda (n) (labels ((next (i) (if (= i n) i (next (+ i 1))))) (next 0)))))
      (is (calls form)) (is (= 2 (functions form))) (is (= 1 (closures form))))
    ;; used as a value too, closing over nothing: a constant and direct calls
    (let ((form '(lambda (l) (labels ((f (x) (if (g x) (mapcar #'f x) x))) (f l)))))
      (is (calls form)) (is (ir-contains? (lifted-sexps form) :ltv-ref)) (is (= 1 (functions form))))
    ;; an assigned free variable: its value cell is passed (D180), and nothing is left to close over it
    (let ((form '(lambda (n) (let ((c 0)) (labels ((f (x) (setq c (+ c x)) (if (g x) (f (- x 1)) c))) (list (f n) c))))))
      (is (calls form)) (is (ir-contains? (lifted-sexps form) :value-cell)) (is (= 1 (closures form))))
    ;; a function that keeps its closure is such a variable to those that call it
    (let ((form '(lambda (n) (labels ((k (x) (if (g x) (mapcar #'k x) n)) (f (x) (if (g x) (f (k x)) (k n)))) (f n)))))
      (is (calls form)) (is (= 2 (closures form))))
    ;; the parent must not take the variable for constant, though no assignment is left in it
    (let ((root (analyzed-ir '(lambda (n) (let ((c 0)) (labels ((f (x) (setq c x) (if (g x) (f (- x 1)) x))) (f n) c)))))
          (djos-clc::*ltv-cells* '()) (vars '()))
      (djos-clc::optimize-function root)
      (djos-clc::lift-and-drift root)
      (labels ((walk (node)
                 (when (djos-clc::value-cell-node? node) (push (djos-clc::value-cell-node/var node) vars))
                 (when (djos-clc::closure-node? node) (walk (djos-clc::fn/body (djos-clc::closure-node/fn node))))
                 (djos-clc::map-children #'walk node)))
        (djos-clc::map-unit-functions (lambda (fn) (walk (djos-clc::fn/body fn))) root))
      (is (= 2 (length vars)))
      (is (every #'djos-clc::var/assigned vars))
      (is (every #'djos-clc::var-boxed? vars)))
    ;; not lifted: an exit, a value that closes over a variable, a wrong count
    (dolist (form '((lambda (n) (block b (flet ((f (x) (if (g x) (return-from b n)))) (f 1) (f 2))))
                    (lambda (n) (labels ((f (x) (if (g x) (mapcar #'f x) n))) (f n)))
                    (lambda (n) (labels ((f (x) (if (g x) (f) n))) (f n)))))
      (is (not (calls form)) "~S should keep its closure" form))
    ;; a closure in a loop is made before it unless it needs what the loop binds
    (flet ((hoisted (form)
             (let ((sexp (lifted-sexps form)))
               (labels ((loops (x) (cond ((atom x) '()) ((eq (car x) :tagbody) (list x)) (t (append (loops (car x)) (loops (cdr x)))))))
                 (not (ir-contains? (loops sexp) :closure))))))
      (is (hoisted '(lambda (l n) (tagbody top (h l (lambda (x) (g x n))) (if (p) (go top))))))
      (is (not (hoisted '(lambda (l) (tagbody top (let ((n (q))) (h l (lambda (x) (g x n)))) (if (p) (go top)))))))
      (is (not (hoisted '(lambda (l n) (tagbody (if (p) (go end)) (h l (lambda (x) (g x n))) end))))))))

(test lambda-drifting
  "Closures move down to the paths that use them, and no further (D179). Each needs a closure, since it
is a value that closes over a variable."
  (labels ((find-kind (x kind)
             (cond ((atom x) nil) ((eq (car x) kind) x) (t (or (find-kind (car x) kind) (find-kind (cdr x) kind)))))
           (body (form) (find-kind (cddr (find-kind (lifted-sexps form) :fn)) :bind))
           (in-arm? (form) (ir-contains? (cddr (find-kind (body form) :if)) :closure))
           (first-closure-in (form kind) (ir-contains? (find-kind (body form) kind) :closure)))
    ;; into the arm that uses it, with a use of its own or a chain of them, and a LABELS as a whole
    (is (in-arm? '(lambda (n p) (let ((f (lambda (x) (g x n)))) (if p (h f) 0)))))
    (is (in-arm? '(lambda (n p) (let ((f (lambda (x) (g x n)))) (if p (h f f) 0)))))
    (is (in-arm? '(lambda (n p) (let ((f (lambda (x) (g x n)))) (let ((k (lambda (y) (f2 f y)))) (if p (h k) 0))))))
    (is (in-arm? '(lambda (n p) (labels ((f (x) (if (g x) (mapcar #'f x) n))) (if p (h #'f) 0)))))
    ;; past a statement that may leave
    (is (first-closure-in '(lambda (n p) (block b (let ((f (lambda (x) (g x n)))) (if p (return-from b 0)) (h f f)))) :seq))
    ;; but not past one that always goes on, which would gain nothing
    (is (not (first-closure-in '(lambda (n p) (let ((f (lambda (x) (g x n)))) (if p (k 0)) (h f f))) :seq)))
    ;; used by both arms or the test, it stays
    (is (not (in-arm? '(lambda (n p) (let ((f (lambda (x) (g x n)))) (if p (h f) (k f)))))))
    (is (not (in-arm? '(lambda (n) (let ((f (lambda (x) (g x n)))) (if (h f) (k f) 0))))))
    ;; not into a loop
    (is (not (first-closure-in '(lambda (n p) (let ((f (lambda (x) (g x n)))) (tagbody top (if (p) (h f)) (if (q) (go top))))) :tagbody)))
    ;; nor into another function
    (is (not (ir-contains? (find-kind (cddr (find-kind (lifted-sexps '(lambda (n) (let ((f (lambda (x) (g x n)))) (h (lambda (y) (if y (k f) 0)) f)))) :fn)) :if) :closure)))))

(test host-let
  "The host's LET (named-let.lisp): this package's LET is DJOS-LET:LET, which runs the named form on
SBCL (a million steps through a tail call), and CLC compiles both of its forms exactly as CL:LET's."
  (is (eq 'let (find-symbol "LET" "DJOS-LET")))
  (is (not (eq 'let 'cl:let)))
  (is (eql 499999500000 (let next ((i 0) (acc 0)) (if (= i 1000000) acc (next (1+ i) (+ acc i))))))
  (is (equal '(1 2) (let ((a 1) (b 2)) (list a b))))
  (is (equal (optimized-sexp '(let ((x (f))) (g x x)))
             (optimized-sexp '(cl:let ((x (f))) (g x x)))))
  (is (equal (optimized-sexp '(let next ((i 0)) (if (f i) (next (g i)) i)))
             (optimized-sexp '(cl:let next ((i 0)) (if (f i) (next (g i)) i)))))
  (is (equal "COMMON-LISP" (djos-clc::target-package-name 'let)))
  ;; the folds: the state first for FOLD-LEFT, last for FOLD-RIGHT, as the call's arguments are
  (is (equal '(3 2 1) (fold-left (lambda (state x) (cons x state)) '() '(1 2 3))))
  (is (equal '(1 2 3) (fold-right #'cons '(1 2 3) '())))
  (is (eql 32 (fold-left (lambda (state a b) (+ state (* a b))) 0 '(1 2 3) '(4 5 6 7))))
  (is (equal '((1 . 4) (2 . 5)) (fold-right (lambda (a b state) (cons (cons a b) state)) '(1 2) '(4 5 6) '())))
  (is (eql 7 (fold-left #'+ 7 '())))
  (is (eql 500000500000 (fold-left #'+ 0 (do ((i 1000000 (1- i)) (integers '() (cons i integers)))
                                            ((< i 1) integers)))))
  (is (equal "DJOS-SYSTEM" (djos-clc::target-package-name 'fold-left))))

(test optimizer-integer-bounds
  "Proven results need neither overflow branches nor generic arithmetic. Unknowns retain both."
  (flet ((code (decls optimize)
           (let ((djos-clc::*optimize* optimize) (djos-clc::*verify-ir* t))
             (djos-clc:compile-unit-to-lap
              `((defun blend (x y) (declare ,@decls) (+ (* x 3) (* y 5))))))))
    (let* ((decls '((type (unsigned-byte 8) x y)))
           (small (code decls t))
           (generic (code decls nil)))
      (is (not (find 'djos-clc::jo small :key #'first)))
      (is (find 'djos-clc::jo (code '((fixnum x y)) t) :key #'first))
      (is (find 'djos-clc::jo (code nil t) :key #'first))
      (is (< (length (djos-clc::asm-object-bytes small))
             (length (djos-clc::asm-object-bytes generic)))))))

(test optimizer-rewrites
  "Check the optimized trees for constant and copy propagation, branch simplification,
sequence flattening and removal of unused bindings and functions.  Calls must stay ordered."
  ;; constant propagation, IF on a constant, NOT folded into the branches, the binding dropped
  (is (equal '(:gcall g ()) (optimized-sexp '(let ((x 1)) (if (not x) (f) (g))))))
  (is (equal '(:if (:gcall p ()) (:gcall b ()) (:gcall a ()))
             (optimized-sexp '(if (null (p)) (a) (b)))))
  ;; a SEQ test's statements go before the IF
  (is (equal '(:seq ((:gcall f ()) (:gcall b ()))) (optimized-sexp '(if (progn (f) nil) (a) (b)))))
  ;; nested PROGNs flattened, statements without effect dropped
  (is (equal '(:seq ((:gcall f ()) (:gcall g ()) (:const 3)))
             (optimized-sexp '(progn 1 (f) (progn 'x (g)) 3))))
  ;; a block no RETURN-FROM exits, and an unused local function, disappear
  (is (equal '(:gcall f ()) (optimized-sexp '(block b (flet ((unused () (g))) (f))))))
  ;; copy propagation through a chain, into a closure
  (destructuring-bind (kind vars inits body) (optimized-sexp '(let ((a (f))) (let ((b a)) (let ((c b)) (lambda () c)))))
    (is (eq :bind kind))
    (is (equal '((:var a)) vars))
    (is (equal '((:gcall f ())) inits))
    (is (equal '(:closure (:fn nil () (:ref (:var a)))) body))))

(test optimizer-keeps
  "Verify optimization retains assigned and special bindings, effectful initializers
and reachable block exits.  A variable assigned by a closure must remain boxed."
  ;; an assigned variable, a special variable, an effect, a calling init and a block exited
  (is (equal '(:bind ((:var x)) ((:const 1)) (:seq ((:set (:var x) (:const 2)) (:ref (:var x)))))
             (optimized-sexp '(let ((x 1)) (setq x 2) x))))
  (is (equal '(:bind ((:var x)) ((:const 1)) (:gref x))
             (optimized-sexp '(let ((x 1)) (declare (special x)) x))))
  (is (equal '(:bind ((:var x)) ((:gcall f ())) (:const 2)) (optimized-sexp '(let ((x (f))) 2))))
  (is (equal '(:block b (:if (:gcall p ()) (:return b nil (:const 1)) (:const 2)))
             (optimized-sexp '(block b (if (p) (return-from b 1) 2)))))
  ;; a variable assigned in a closure is not propagated, and stays boxed
  (let ((root (analyzed-ir '(let ((n 0)) (f (lambda () (setq n 1))) n))))
    (djos-clc::optimize-function root)
    (let ((n (first (djos-clc::bind-node/vars (djos-clc::fn/body root)))))
      (is (djos-clc::var-boxed? n)))))

(defun plain-names (sexp)
  "SEXP with uninterned symbols (the optimizer's variables) replaced by their names."
  (cond ((and (symbolp sexp) sexp (null (symbol-package sexp))) (symbol-name sexp))
        ((consp sexp) (cons (plain-names (car sexp)) (plain-names (cdr sexp))))
        (t sexp)))

(defun ir-contains? (sexp kind)
  "Return true if KIND occurs by EQ anywhere in the cons tree SEXP.  This checks for
surviving IR markers without depending on generated names or surrounding tree shape."
  (or (eq sexp kind) (and (consp sexp) (or (ir-contains? (car sexp) kind) (ir-contains? (cdr sexp) kind)))))

(test float-declarations
  "Which checks and hints declarations leave in the IR (D183)."
  (is (equal '(:checked :single-float (:gref x)) (optimized-sexp '(the single-float x))))
  (is (equal '(:checked :double-float (:gref x)) (optimized-sexp '(the (double-float 0d0 1d0) x))))
  (is (equal '(:gref x) (optimized-sexp '(the float x))))
  (flet ((var-of (form)
           "The first variable FORM, a LET, binds."
           (first (djos-clc::bind-node/vars (djos-clc::convert form nil)))))
    (let ((djos-clc::*current-fn* (djos-clc::make-fn)))
      (is (eq :double-float (djos-clc::var/check (var-of '(cl:let ((v 1d0)) (declare (type long-float v)) v)))))
      (is (eq :single-float (djos-clc::var/check (var-of '(cl:let ((v 1.0)) (declare (single-float v)) v)))))
      (is (null (djos-clc::var/check (var-of '(cl:let ((v 1.0)) (declare (type (or null single-float) v)) v)))))
      (is (eq :double-float (djos-clc::var/elements (var-of '(cl:let ((v a)) (declare (type (simple-array double-float (* *)) v)) v)))))
      (is (null (djos-clc::var/elements (var-of '(cl:let ((v a)) (declare (type (simple-array fixnum (*)) v)) v))))))))

;;; ---- type inference and unboxed double-floats (D217)

(defun unboxed-names (form)
  "The names of the variables that FORM's functions keep unboxed, and :PARAMETER and :RESULT for each such parameter and
result of a lifted function, in the order of their code."
  (let ((root (analyzed-ir form)) (djos-clc::*ltv-cells* '()) (names '()))
    (djos-clc::optimize-function root)
    (djos-clc::lift-and-drift root)
    (djos-clc::infer-and-unbox root)
    (labels ((note (vars)
               (dolist (var vars) (when (djos-clc::var-raw? var) (push (intern (string (djos-clc::var/name var)) "KEYWORD") names))))
             (walk (node)
               (case (djos-clc::node/kind node)
                 (:bind (note (djos-clc::bind-node/vars node)))
                 (:mvbind (note (djos-clc::mvbind-node/vars node)))
                 (:closure (walk (djos-clc::fn/body (djos-clc::closure-node/fn node)))))
               (djos-clc::map-children #'walk node)))
      (djos-clc::map-unit-functions
       (lambda (fn)
         (dotimes (i (length (djos-clc::fn/parameters fn))) (when (djos-clc::parameter-raw? fn i) (push :parameter names)))
         (walk (djos-clc::fn/body fn))
         (when (djos-clc::result-raw? fn) (push :result names)))
       root))
    (nreverse names)))

(test inferred-types
  "The types arithmetic and tests give: classes of numbers, ranges of integers, signs of floats."
  (flet ((arithmetic (name left right)
           (let ((type (djos-clc::arithmetic-type name left right)))
             (list (djos-clc::value-type/classes type) (djos-clc::value-type/low type) (djos-clc::value-type/high type))))
         (range (low high) (djos-clc::integer-type low high)))
    (is (equal (list djos-clc::+integer-class+ 1 30) (arithmetic '+ (range 0 10) (range 1 20))))
    (is (equal (list djos-clc::+integer-class+ -20 9) (arithmetic '- (range 0 10) (range 1 20))))
    (is (equal (list djos-clc::+integer-class+ -100 50) (arithmetic '* (range -10 5) (range 0 10))))
    (is (equal (list djos-clc::+integer-class+ 0 nil) (arithmetic '+ (range 0 nil) (range 0 5))))
    (is (djos-clc::type-within? (djos-clc::arithmetic-type '* djos-clc::+double-type+ djos-clc::+double-type+) djos-clc::+doubles+))
    (is (djos-clc::type-within? (djos-clc::arithmetic-type '+ djos-clc::+single-type+ (range 0 5)) djos-clc::+singles+))
    ;; a product with an exact zero is rational or a float, as the implementation likes: DJOS gives a float
    (is (djos-clc::type-within? (djos-clc::arithmetic-type '* djos-clc::+double-type+ (range nil nil)) djos-clc::+doubles+))
    ;; nothing is known of a sum with what may be no real number
    (is (not (djos-clc::type-within? (djos-clc::arithmetic-type '+ djos-clc::+double-type+ djos-clc::+any-type+) djos-clc::+doubles+)))))

(test unboxed-choices
  "Which variables, parameters and results are kept unboxed (D217): those proved to be double-floats that are computed
more often than an object of them is needed."
  (flet ((loop-of (init step &optional (result 's))
           `(lambda (n x)
              (cl:let ((s ,init) (i 0))
                (block nil
                  (tagbody top (if (>= i n) (return-from nil ,result) nil) (setq s ,step) (setq i (+ i 1)) (go top)))))))
    ;; proved from the initial value and every assignment, without a declaration
    (is (equal '(:s) (unboxed-names (loop-of 0d0 '(+ s (* i 0.5d0))))))
    (is (equal '(:s) (unboxed-names (loop-of 0d0 '(- (sqrt (abs s)) 1d0)))) "the root of an absolute value is real")
    (is (null (unboxed-names (loop-of 0d0 '(sqrt (- s 1d0))))) "the root of a negative number is complex")
    ;; X may be anything, so the sum may be
    (is (null (unboxed-names (loop-of 0d0 '(+ s x)))))
    (is (null (unboxed-names (loop-of 0 '(+ s 0.5d0)))) "starts as an integer")
    (is (null (unboxed-names (loop-of 0.0 '(+ s 0.5)))) "a single-float is immediate already")
    ;; an object is needed as often as one is computed
    (is (null (unboxed-names (loop-of 0d0 '(progn (f s) (+ s 1d0))))))
    ;; assigned and closed over: other functions reach it
    (is (null (unboxed-names (loop-of 0d0 '(progn (g (lambda () s)) (+ s 1d0))))))
    ;; a loop by calls: the parameter and what the function returns
    (is (equal '(:parameter :acc :result)
               (unboxed-names '(lambda (n)
                                (labels ((next (i acc) (if (= i n) acc (next (+ i 1) (+ acc 0.5d0))))) (+ 1d0 (next 0 0d0)))))))
    ;; a result of two kinds is an object
    (is (not (member :result (unboxed-names '(lambda (n)
                                              (labels ((next (i acc) (if (= i n) :done (next (+ i 1) (+ acc 0.5d0))))) (next 0 0d0)))))))
    ;; declarations are checked, so they prove
    (is (equal '(:s) (unboxed-names '(lambda (n a)
                                      (cl:let ((s 0d0) (i 0))
                                        (declare (double-float s))
                                        (block nil
                                          (tagbody top (if (>= i n) (return-from nil s) nil) (setq s (+ s (f i))) (setq s (* s 2d0))
                                             (setq i (+ i 1)) (go top))))))))))

(test unboxed-code
  "Unboxed double-floats on the target (D217): loops of them allocate nothing, and their words survive collections and
preemption, whatever their bits look like."
  (let ((output
          (boot-split
           '((defun uc-sum (n) (declare (fixnum n)) (let ((s 0d0)) (dotimes (i n s) (setq s (+ s (* i 0.5d0))))))
             (defun uc-call (n) (declare (fixnum n)) (labels ((next (i acc) (if (= i n) acc (next (+ i 1) (+ (* acc 0.5d0) 1d0))))) (next 0 0d0)))
             (defun uc-dot (a n) (declare (type (simple-array double-float (*)) a) (fixnum n))
               (let ((s 0d0)) (declare (double-float s)) (dotimes (i n s) (incf s (* (aref a (logand i 3)) 0.5d0)))))
             (defun uc-root (n) (declare (fixnum n)) (let ((s 2d0)) (dotimes (i n s) (setq s (sqrt (+ (abs (- s)) 1d0))))))
             (defun uc-allocated (f &rest arguments)
               ;; the collections of a run that would need dozens with one object a step
               (let ((before (djos-system::gc-count))) (apply f arguments) (- (djos-system::gc-count) before)))
             (format t "~&LOOPS ~S~%"
                     (list (uc-allocated #'uc-sum 5000000) (uc-allocated #'uc-call 5000000) (uc-allocated #'uc-root 5000000)
                           (uc-allocated #'uc-dot (make-array 4 :element-type 'double-float :initial-element 1.5d0) 5000000)))
             ;; words that would be fixnums, conses, functions and objects of either half of the address space
             (defun uc-hold (a b c n)
               (declare (double-float a b c) (fixnum n))
               (let ((x (* a 1d0)) (y (* b 1d0)) (z (* c 1d0)))
                 (dotimes (i n) (make-array 500 :initial-element i) (setq x (- (- x)) y (abs y) z (+ z 0d0)))
                 (list x y z)))
             (defun uc-same? (a b c n) (equal (uc-hold a b c n) (list a b c)))
             (defun uc-from-bits (high low) (djos-system::make-double-from-halves high low))
             (format t "~&HELD ~S~%"
                     (list (uc-same? 0.1d0 0.5d0 1.7976931348623157d308 20000)
                           ;; denormalized: the bits of small addresses, with each pointer's low bits
                           (uc-same? (uc-from-bits 0 #x20000007) (uc-from-bits 2 #x0000000F) (uc-from-bits 2 #x0000100B) 20000)
                           (uc-same? (uc-from-bits 0 1) (uc-from-bits #x7FFF 3) (uc-from-bits 1 #x10000003) 20000)))
             (let ((threads (mapcar (lambda (k)
                                      (djos-system::make-thread (lambda ()
                                                     (let ((r '()))
                                                       (dotimes (i 40 (every #'identity r))
                                                         (push (= (uc-sum 100000) 2.499975d9) r)
                                                         (push (uc-same? (+ k 0.1d0) (uc-from-bits 2 (+ 7 (* 16 k))) 3d0 200) r))))))
                                    '(1 2 3 4))))
               (dotimes (i 200000) (make-array 1000))
               (format t "~&THREADS ~S~%" (mapcar #'djos-system::join-thread threads)))
             (format t "~&NAN ~S~%" (let ((nan (uc-from-bits #x-1 #xFFFFFFFF)))
                                      (labels ((keep (x n) (declare (double-float x)) (if (= n 0) (list :kept) (keep (max x x) (- n 1))))) (keep nan 3))))
             (defun uc-polynomial (coefficients x)
               (declare (double-float x))
               (let ((acc 0d0)) (declare (double-float acc)) (dolist (c coefficients acc) (setq acc (+ (* acc x) (the double-float c))))))
             (format t "~&WRONG ~S~%" (list (uc-polynomial '(1d0 2d0) 2d0)
                                            (handler-case (uc-polynomial '(1d0 2) 2d0) (type-error (c) (list :type (type-error-datum c))))))
             (format t "~&VERIFY ~S~%" (djos-system::gc-verify)))
           :memory 2048 :timeout 200)))
    (is (search "LOOPS (0 0 0 0)" output) "~A" output)
    (is (search "HELD (T T T)" output) "~A" output)
    (is (search "THREADS (T T T T)" output) "~A" output)
    (is (search "WRONG (4.0d0 (:TYPE 2))" output) "~A" output)
    (is (search "VERIFY 0" output) "~A" output)))

(test optimizer-inline-policy
  "Check call boundaries and declaration shadowing directly in optimized IR."
  (is (ir-contains? (optimized-sexp '(flet ((h (x) (f x))) (declare (notinline h)) (h 1))) :call))
  (is (ir-contains? (optimized-sexp '(labels ((h (x) (f x))) (declare (notinline h)) (funcall #'h 1))) :call))
  (is (not (ir-contains? (optimized-sexp '(flet ((h (x) (f x))) (declare (inline h)) (h 1) (funcall #'h 2))) :call)))
  (is (not (ir-contains? (optimized-sexp '(labels ((h (x) (f x))) (declare (inline h)) (h 1) (h 2))) :call)))
  (is (not (ir-contains? (optimized-sexp '(locally (declare (notinline h)) (flet ((h () 1)) (h)))) :call)))
  ;; a function that loops is copied, and the function it is given with it: no closure and no call are left
  (let ((loops '(flet ((each (f) (dotimes (i 3) (funcall f i)))) (declare (inline each)) (each (lambda (i) (g i))) (each (lambda (i) (h i))))))
    (is (not (ir-contains? (optimized-sexp loops) :closure)))
    (is (not (ir-contains? (optimized-sexp loops) :call)))
    (is (ir-contains? (optimized-sexp (subst 'notinline 'inline loops)) :call)))
  (is (equal '(:gcall car ((:gref x))) (optimized-sexp '(locally (declare (notinline car)) (car x)))))
  (is (equal '(:gcall atom ((:gref x))) (optimized-sexp '(locally (declare (notinline atom)) (atom x)))))
  (is (equal '(:if (:prim consp ((:gref x))) (:const 2) (:const 1)) (optimized-sexp '(if (atom x) 1 2))))
  ;; NUMBERP is a primitive and GET a loop (D172), whose only call is for NIL, T and errors
  (is (equal '(:prim numberp ((:gref x))) (optimized-sexp '(numberp x))))
  (is (equal '(:gcall numberp ((:gref x))) (optimized-sexp '(locally (declare (notinline numberp)) (numberp x)))))
  (is (not (ir-contains? (optimized-sexp '(get x 'a)) 'get)))
  (dolist (form '((get x) (get x 'a 1 2) (locally (declare (notinline get)) (get x 'a))))
    (is (ir-contains? (optimized-sexp form) 'get) "~S should stay a call" form))
  ;; steps and signs are arithmetic primitives (D176), and so is AREF with two subscripts (D181)
  (is (equal '(:prim + ((:gref x) (:const 1))) (optimized-sexp '(1+ x))))
  (is (equal '(:prim = ((:gref x) (:const 0))) (optimized-sexp '(zerop x))))
  (is (equal '(:gcall 1+ ((:gref x))) (optimized-sexp '(locally (declare (notinline 1+)) (1+ x)))))
  (is (equal '(:prim djos-system::%aref2 ((:gref a) (:gref i) (:gref j))) (optimized-sexp '(aref a i j))))
  ;; and with one a primitive (D177)
  (is (equal '(:prim djos-system::%aref1 ((:gref a) (:gref i))) (optimized-sexp '(aref a i))))
  (dolist (form '((aref a) (aref a i j k) (locally (declare (notinline aref)) (aref a i)) (locally (declare (notinline aref)) (aref a i j))))
    (is (ir-contains? (optimized-sexp form) 'aref) "~S should call AREF" form))
  ;; CHAR reads like AREF, and arithmetic with more arguments is nested from the left (D182)
  (is (equal '(:prim djos-system::%aref1 ((:gref s) (:gref i))) (optimized-sexp '(char s i))))
  (is (equal '(:prim string ((:gref s))) (optimized-sexp '(string s))))
  (dolist (op '(+ - * / logand logior logxor))
    (is (equal `(:prim ,op ((:prim ,op ((:prim ,op ((:gref a) (:gref b))) (:gref c))) (:gref d))) (optimized-sexp `(,op a b c d)))))
  (dolist (form '((+ a) (- a) (< a b c) (max a b) (locally (declare (notinline +)) (+ a b c)) (locally (declare (notinline char)) (char s i))))
    (is (ir-contains? (optimized-sexp form) :gcall) "~S should stay a call" form))
  ;; the functions of a structure the unit defined are primitives, unless shadowed, NOTINLINE or miscalled (D177)
  (let ((djos-clc::*structure-functions* (make-hash-table :test #'eq)) (djos-clc::*ltv-cells* '()) (djos-clc::*toplevel-nodes* '()))
    (djos-system::note-structure-functions 'pt 'pt? '((pt-x 1 nil) (pt-y 2 t)))
    (is (ir-contains? (optimized-sexp '(pt-x p)) 'djos-system::%structure-read))
    (is (ir-contains? (optimized-sexp '(funcall #'(setf pt-x) 1 p)) 'djos-system::%structure-write))
    (is (ir-contains? (optimized-sexp '(pt? p)) 'djos-system::%structure-test))
    (dolist (form '((pt-x) (pt-x p q) (funcall #'(setf pt-y) 1 p) (locally (declare (notinline pt-x)) (pt-x p)) (flet ((pt-x (p) (f p))) (pt-x p))))
      (is (not (ir-contains? (optimized-sexp form) :ltv-ref)) "~S should not be open-coded" form)))
  ;; ASSOC and MEMBER with a constant :TEST are loops (D171); other calls stay calls
  (is (not (ir-contains? (optimized-sexp '(member x l :test #'eq)) :gcall)))
  (is (not (ir-contains? (optimized-sexp '(assoc x l :test 'eq)) :gcall)))
  ;; without keywords the test is EQL (D173), called only for a number: never for a literal that is not
  (dolist (form '((member 'a l) (assoc :k l) (member #\a l) (assoc 5 l :test #'eql) (member nil l)))
    (is (not (ir-contains? (optimized-sexp form) :gcall)) "~S should call nothing" form))
  (dolist (form '((member x l) (assoc x l) (member 1.5 l) (member (f) l :test 'eql)))
    (is (ir-contains? (optimized-sexp form) 'eql))
    (is (not (ir-contains? (optimized-sexp form) (first form)))))
  (is (ir-contains? (optimized-sexp '(locally (declare (notinline assoc)) (assoc x l))) 'assoc))
  (dolist (form '((member x) (member x l :test f) (member x l :test #'eq :key #'car) (member x l :test-not #'eq)
                  (member x l :test nil) (member x l :test 'nil) (assoc x l :key #'car) (assoc x l :test)
                  (assoc x l :test (function (lambda (a b) (eq a b))))
                  (locally (declare (notinline member)) (member x l :test #'eq))))
    (is (ir-contains? (optimized-sexp form) :gcall) "~S should stay a call" form))
  (is (ir-contains? (optimized-sexp '(locally (declare (notinline car))
                                       (locally (declare (inline car)) (car x)))) :prim))
  (let ((djos-clc::*use-compiler-macros* t))
    (unwind-protect
         (progn
           (setf (compiler-macro-function 'inline-cm-probe)
                 (lambda (form env) (declare (ignore form env)) 42))
           (is (equal '(:const 42) (optimized-sexp '(inline-cm-probe))))
           (is (equal '(:gcall inline-cm-probe ())
                      (optimized-sexp '(locally (declare (notinline inline-cm-probe)) (inline-cm-probe)))))
           (is (null (djos-clc::host-compiler-macro-function
                      'inline-cm-probe (djos-clc::bind-environment nil nil '((notinline inline-cm-probe)))))))
      (setf (compiler-macro-function 'inline-cm-probe) nil))))

(test optimizer-inlines
  "Check argument evaluation, optional defaults, rest lists and local exits after inlining
immediate lambdas and single-use FLET functions.  Keep bad-arity calls and reused closures."
  ;; a lambda called in place: its parameter is bound to the argument, without a temporary
  (is (equal '(:bind ((:var x)) ((:gcall g ())) (:gcall f ((:ref (:var x)))))
             (plain-names (optimized-sexp '((lambda (x) (f x)) (g))))))
  ;; constant arguments propagate; a missing optional argument takes its default
  (is (equal '(:gcall f ((:const 1) (:const 2)))
             (optimized-sexp '(funcall (lambda (a &optional (b 2) (c nil c-p)) (f a (if c-p c b))) 1))))
  ;; a rest list is consed in place
  (is (equal '(:bind ((:var r)) ((:prim cons ((:const 1) (:prim cons ((:const 2) (:const nil))))))
             (:gcall f ((:ref (:var r)))))
             (optimized-sexp '((lambda (&rest r) (f r)) 1 2))))
  ;; too few arguments: the call stays, to signal
  (is (ir-contains? (optimized-sexp '((lambda (x) (f x)))) :closure))
  ;; a local function used once is inlined, one used twice is not
  (is (not (ir-contains? (optimized-sexp '(flet ((h (x) (f x x))) (h (g)))) :closure)))
  (is (ir-contains? (optimized-sexp '(flet ((h (x) (f x))) (h 1) (h 2))) :closure))
  ;; a RETURN-FROM out of the inlined lambda becomes a local exit
  (is (equal '(:block b (:seq ((:gcall f ()) (:return b nil (:const 1)))))
             (optimized-sexp '(block b ((lambda () (f) (return-from b 1))) 2)))))

(test optimizer-inlines-labels
  "Check that optimization inlines chains of single-use LABELS functions and drops dead
chains, but retains recursive, mutually recursive, multiply called and escaping functions."
  ;; a LABELS function called once
  (is (equal '(:gcall g ((:const 1))) (optimized-sexp '(labels ((f (x) (g x))) (f 1)))))
  ;; a chain: G (called once, from F) first, then F, which no longer refers to G
  (is (equal '(:const 1) (optimized-sexp '(labels ((f () (g)) (g () 1)) (f)))))
  ;; an unused LABELS function disappears, and so does the one only it called
  (is (equal '(:const 2) (optimized-sexp '(labels ((u () (v)) (v () 1)) 2))))
  ;; recursive, mutually recursive, called twice, or passed as a value: kept
  (is (ir-contains? (optimized-sexp '(labels ((f (n) (if (p n) 0 (f (h n))))) (f 3))) :closure))
  (is (ir-contains? (optimized-sexp '(labels ((ev (n) (if (p n) t (od (h n))))
                                              (od (n) (if (p n) nil (ev (h n)))))
                                      (ev 10)))
                    :closure))
  (is (ir-contains? (optimized-sexp '(labels ((f (x) (g x))) (f 1) (f 2))) :closure))
  (is (ir-contains? (optimized-sexp '(labels ((f (x) (g x))) (mapcar #'f (h)))) :closure)))
