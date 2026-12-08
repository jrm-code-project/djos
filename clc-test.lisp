;;; -*- mode: lisp; -*-
;;; CLC tests.  CLC-QEMU compiles the runtime and a list of test forms into one unit, boots it in
;;; QEMU and compares what the target prints for each form (PRIN1 of the list of its values) with
;;; what the host prints for the same form.

(defpackage "DJOS-CLC-TEST"
  (:use "COMMON-LISP" "FIVEAM")
  (:export "CLC" "CLC-QEMU" "RUN-TARGET" "COMPARE-ON-TARGET"))

(in-package "DJOS-CLC-TEST")

(def-suite clc :description "CLC on the host")
(def-suite clc-qemu :description "CLC-compiled code on the target, compared with the host")

(defparameter *runtime-files*
  '("macros" "loop" "boot" "genesis" "lists" "struct" "sequences" "arrays" "numbers" "floats" "strings" "types"
    "packages" "symbols" "conditions" "hashtables" "streams" "reader" "print" "format" "pprint" "eval" "clos" "subtypep" "pathnames" "environment"
    "system" "net"))

(defvar *trace-load* nil "Whether the runtime reports each file as it finishes loading.")

(defun trace-marker (text)
  `(progn ,@(map 'list (lambda (c) `(djos-system::%write-char ,c)) (format nil "~A~%" text))))

(defparameter *macro-files* '("macros" "loop")
  "Runtime files of macros and their compile-time helpers: compiled twice, first for the host only,
then (at the end of the runtime) for the target only.")

(defun runtime-file-forms (name)
  (djos-clc:read-source-file (asdf:system-relative-pathname "djos-clc" (format nil "clc-runtime/~A.lisp" name))))

(defun traced-file-forms (name forms)
  ;; *TRACE-LOAD* naming a file reports each of its toplevel forms; T reports each file
  (append (if (equal *trace-load* name)
              (loop for f in forms for i from 0
                    collect f
                    collect (trace-marker (format nil "CLC-FORM ~A ~D ~A" name i
                                                  (if (consp f) (if (consp (cdr f)) (second f) (car f)) f))))
              forms)
          (when *trace-load* (list (trace-marker (format nil "CLC-LOADED ~A" name))))))

(defun defined-function-names (forms)
  (let ((names '()))
    (labels ((walk (f)
               (when (consp f)
                 (cond ((member (car f) '(progn eval-when)) (mapc #'walk (if (eq (car f) 'progn) (cdr f) (cddr f))))
                       ((eq (car f) 'defun) (push (second f) names))))))
      (mapc #'walk forms))
    names))

(defparameter *frame-primitives*
  '(djos-system::%nargs djos-system::%arg djos-system::%arg-supplied-p djos-system::%rest-list
    djos-system::%raw-call)
  "Primitives that read the calling function's frame: they have no function of their own.")

(defun primitive-function-forms (defined)
  "DEFUNs giving each fixed-arity open-coded primitive not otherwise DEFINED a function (for
FUNCALL, APPLY, #' and EVAL)."
  (let ((forms '()))
    (maphash (lambda (name entry)
               (destructuring-bind (min max &rest more) entry
                 (declare (ignore more))
                 (when (and (eql min max) (not (member name defined)) (not (member name *frame-primitives*)))
                   (let ((args (loop for i below min collect (intern (format nil "A~D" i) "DJOS-SYSTEM"))))
                     (push `(defun ,name ,args (,name ,@args)) forms)))))
             djos-clc::*primitives*)
    (sort forms #'string< :key (lambda (f) (symbol-name (second f))))))

(defun runtime-forms ()
  (let* ((files (loop for name in *runtime-files* collect (cons name (runtime-file-forms name))))
         (defined (loop for (nil . forms) in files append (defined-function-names forms))))
    (append
     '((djos-system::%compile-mode :host-only))
     (loop for (name . forms) in files
           when (member name *macro-files* :test #'string=) append forms)
     '((djos-system::%compile-mode :normal :dump-macros t))
     (loop for (name . forms) in files
           unless (member name *macro-files* :test #'string=)
             append (traced-file-forms name forms)
           when (string= name "boot")
             append (primitive-function-forms defined))
     '((djos-system::%compile-mode :target-only))
     (loop for (name . forms) in files
           when (member name *macro-files* :test #'string=) append (traced-file-forms name forms))
     '((djos-system::%compile-mode :normal)))))

;;; ---- the split runtime (COLD.md 6.9, D43): a small genesis unit linked into the kernel, and the
;;; other runtime files as warm modules, native FASLs in the initrd that genesis loads in order

(defparameter *genesis-files* '("boot" "genesis")
  "The runtime files of the genesis unit, besides the macro files (compiled for the host only).")

(defun genesis-forms ()
  "The genesis unit: the runtime's macros for the host, then boot.lisp, the primitives' functions and
genesis.lisp, then the call that loads the warm modules from the initrd."
  (let ((defined (loop for name in *runtime-files* append (defined-function-names (runtime-file-forms name)))))
    (append
     '((djos-system::%compile-mode :host-only))
     (loop for name in *macro-files* append (runtime-file-forms name))
     '((djos-system::%compile-mode :normal :dump-macros t))
     (loop for name in *genesis-files*
           append (traced-file-forms name (runtime-file-forms name))
           when (string= name "boot")
             append (primitive-function-forms defined))
     '((djos-system::%genesis-load)))))

(defun warm-module-forms ()
  "The warm modules in load order: a list of (name . forms), one per runtime file after genesis, then
the macro files for the target."
  (append
   (loop for name in *runtime-files*
         unless (or (member name *genesis-files* :test #'string=) (member name *macro-files* :test #'string=))
           collect (cons name (append '((djos-system::%compile-mode :normal :dump-macros t))
                                      (traced-file-forms name (runtime-file-forms name)))))
   (loop for name in *macro-files*
         collect (cons name (append '((djos-system::%compile-mode :target-only))
                                    (traced-file-forms name (runtime-file-forms name))
                                    '((djos-system::%compile-mode :normal)))))))

(defvar *split-runtime* nil
  "(trace-load genesis-bytes . ((name . unit-bytes) ...)) of the last split runtime compiled: the
runtime is compiled once per value of *TRACE-LOAD* in a session.")

(defun split-runtime ()
  "The genesis unit's COFF bytes and the warm modules, a list of (name . COFF bytes), compiled on the
host in load order (each unit sees the compile-time definitions of the ones before it)."
  (unless (and *split-runtime* (equal (first *split-runtime*) *trace-load*))
    (let* ((genesis (djos-clc::unit-object-bytes (genesis-forms) :name "RT" :runtime t))
           (modules (loop for (name . forms) in (warm-module-forms)
                          collect (cons name (djos-clc::unit-object-bytes forms :name (string-upcase name))))))
      (setf *split-runtime* (list* *trace-load* genesis modules))))
  (values (second *split-runtime*) (cddr *split-runtime*)))

(defun boot-split (unit-forms &key extra-files (timeout 120) (expect "DJOS: compiled code returned")
                                   (memory 512) (dma-pool-bytes (* 32 1024 1024)) (unit-name "TEST")
                                   qemu-arguments)
  "Boots the split runtime: the genesis unit in the kernel, an initrd holding the warm modules
(/boot/NAME.fasl, in load order), EXTRA-FILES (a list of (name . contents)) and last, when
UNIT-FORMS is not empty, the unit of UNIT-FORMS (/boot/zz-UNIT-NAME.fasl).  QEMU-ARGUMENTS are added
to QEMU's command line.  Returns the serial output."
  (multiple-value-bind (genesis modules) (split-runtime)
    (let* ((unit (and unit-forms
                      ;; the forms run after the runtime, as in the single unit: their macros are dumped
                      (djos-clc::unit-object-bytes (cons '(djos-system::%compile-mode :normal :dump-macros t) unit-forms)
                                                   :name unit-name)))
           (initrd (initrd-bytes
                    (append (loop for (name . bytes) in modules
                                  collect (cons (format nil "/boot/~A.fasl" name) (fasl-bundle (list bytes))))
                            extra-files
                            (and unit (list (cons (format nil "/boot/zz-~(~A~).fasl" unit-name) (fasl-bundle (list unit)))))))))
      (boot-bundle (djos-cold::member-frame genesis 0) :timeout timeout :expect expect :initrd initrd
                   :memory memory :dma-pool-bytes dma-pool-bytes :qemu-arguments qemu-arguments))))

(defparameter *qemu* "C:/Program Files/qemu/qemu-system-x86_64.exe")
(defparameter *firmware* "C:/Program Files/qemu/share/edk2-x86_64-code.fd")
(defvar *boot-count* 0)

(defun read-file-string (pathname)
  ;; the console writes UTF-8; a sequence cut off by a read while QEMU writes becomes #\?
  (with-open-file (stream pathname :if-does-not-exist nil :external-format '(:utf-8 :replacement #\?))
    (if stream
        (let ((s (make-string (file-length stream))))
          (subseq s 0 (read-sequence s stream)))
        "")))

(defun boot-bundle (bundle &key (timeout 120) (expect "DJOS: compiled code returned") initrd (memory 512)
                                (dma-pool-bytes djos-kernel::+dma-pool-bytes+) qemu-arguments)
  "Boots a kernel carrying BUNDLE in QEMU; returns the serial output.  INITRD (bytes) goes on the boot
volume as \warm.bundle, which the UEFI stage stages for the runtime (D42).  QEMU-ARGUMENTS are added
to QEMU's command line."
  (let* ((root (merge-pathnames "djos-clc-qemu/" (uiop:temporary-directory)))
         (boot (merge-pathnames "esp/EFI/BOOT/" root))
         (warm (merge-pathnames "esp/warm.bundle" root))
         (serial (merge-pathnames (format nil "serial-~D-~D.txt" (get-universal-time) (incf *boot-count*)) root)))
    (ensure-directories-exist boot)
    (if initrd
        (with-open-file (out warm :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
          (write-sequence initrd out))
        (when (probe-file warm) (delete-file warm)))
    (djos-kernel::build-kernel! (merge-pathnames "BOOTX64.EFI" boot) nil 0 :bundle bundle
                                :warm (and initrd :esp) :dma-pool-bytes dma-pool-bytes)
    (let ((process (sb-ext:run-program
                    *qemu*
                    (list* "-machine" "q35" "-m" (princ-to-string memory) "-display" "none" "-no-reboot"
                          "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" *firmware*)
                          "-drive" (format nil "file=fat:rw:~A,format=raw" (namestring (merge-pathnames "esp/" root)))
                          "-serial" (format nil "file:~A" (namestring serial))
                          (append qemu-arguments (djos-kernel:qemu-accelerator-arguments)))
                    :wait nil :output nil :error nil)))
      (unwind-protect
           (loop repeat (* 4 timeout)
                 until (let ((s (read-file-string serial)))
                         ;; the kernel's fatal messages end the run at once
                         (or (search expect s) (search "DJOS: panic" s) (search "DJOS: PANIC" s)
                             (search "arena exhausted" s) (search "Unhandled " s) (search "halted" s)
                             (search "CLC error" s) (search "CLC: " s)))
                 do (sleep 0.25))
        (sb-ext:process-kill process 9)
        (sb-ext:process-wait process))
      (sleep 0.3)
      (read-file-string serial))))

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
  "Serial output of the runtime plus TEST-FORMS (reported with %REPORT) run on the target."
  (let ((forms (append (list '(in-package "DJOS-CL-USER"))
                       (loop for f in test-forms for i from 1
                             collect (if (defining-form? f)
                                         `(progn ,f (djos-system::%report ,i (list ',(let ((name (second f))) (if (consp name) (car name) name)))))
                                         `(djos-system::%report-guarded ,i (lambda () (multiple-value-list ,f))))))))
    (if *genesis-boot*
        (boot-split forms :timeout timeout)
        (boot-bundle (djos-cold::member-frame (djos-clc::unit-object-bytes (append (runtime-forms) forms) :name "RT" :runtime t) 0)
                     :timeout timeout))))

(defun host-result (form)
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
  ;; a result runs from its "CLC-TEST n " to the next line that starts a result or a kernel message
  (let ((results (make-hash-table))
        (text (remove #\Return output)))
    (flet ((line-start? (p) (or (= p 0) (char= (char text (1- p)) #\Newline)))
           (result-end (from)
             (loop for q = (position #\Newline text :start from) then (position #\Newline text :start (1+ q))
                   when (or (null q)
                            (eql (search "CLC-TEST " text :start2 (1+ q)) (1+ q))
                            (eql (search "DJOS: " text :start2 (1+ q)) (1+ q)))
                     return (or q (length text)))))
      (loop with start = 0
            for p = (search "CLC-TEST " text :start2 start)
            while p
            do (if (not (line-start? p))
                   (setf start (1+ p))
                   (let* ((rest (+ p 9))
                          (space (position #\Space text :start rest))
                          (end (result-end (1+ space))))
                     (setf (gethash (parse-integer text :start rest :end space) results)
                           (subseq text (1+ space) end))
                     (setf start (max end (1+ p)))))))
    results))

(defun compare-on-target (forms &key (timeout 120))
  "Runs FORMS on the target; returns a list of (form host target) for those that differ."
  (let* ((output (run-target forms :timeout timeout))
         (results (target-results output)))
    (values (loop for f in forms for i from 1
                  for host = (host-result f)
                  for target = (gethash i results)
                  unless (equal host target) collect (list f host target))
            output)))

(defun read-test-forms (name)
  (with-open-file (s (asdf:system-relative-pathname "djos-clc" (format nil "clc-tests/~A.lisp" name)))
    (let ((*package* (find-package "DJOS-CL-USER")))
      (loop for f = (read s nil s) until (eq f s) collect f))))

(defun check-test-file (name)
  "Runs clc-tests/NAME.lisp on the target and checks every form against the host."
  (let ((forms (read-test-forms name)))
    (multiple-value-bind (diffs output) (compare-on-target forms)
      (is (search "DJOS: compiled code returned" output) "~A: the run did not finish:~%~A" name
          (subseq output (max 0 (- (length output) 2000))))
      (dolist (d diffs)
        (let ((*package* (find-package "DJOS-CL-USER")))
          (fail "~A: ~S~%  host:   ~A~%  target: ~A" name (first d) (second d) (third d))))
      (pass "~A: ~D forms" name (length forms)))))

(in-suite clc-qemu)

(test core (check-test-file "core"))
(test library (check-test-file "library"))
(test eval (check-test-file "eval"))
(test clos (check-test-file "clos"))
(test types (check-test-file "types"))
(test files (check-test-file "files"))
(test pprint (check-test-file "pprint"))
(test combination (check-test-file "combination"))
(test environment (check-test-file "environment"))
(test conformance (check-test-file "conformance"))
(test forms (check-test-file "forms"))
(test objects (check-test-file "objects"))
(test floats (check-test-file "floats"))
(test symbols (check-test-file "symbols"))
(test clos2 (check-test-file "clos2"))
(test mop (check-test-file "mop"))
(test iteration (check-test-file "iteration"))

;;; ---- the network (D44): virtio-net on QEMU's user network

(defparameter *qemu-network-arguments*
  '("-netdev" "user,id=net0" "-device" "virtio-net-pci,netdev=net0,disable-legacy=on")
  "A virtio-net device (modern only) on QEMU's user network: the guest is 10.0.2.15, the gateway
10.0.2.2 answers ARP and ICMP echo.")

(test virtio-net-ping
  "The target finds the virtio-net device, resolves the gateway's MAC address with ARP and gets
replies to ICMP echo requests from it."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (format t "~&CHECKSUM ~X~%"   ; RFC 1071's example sums to DDF2
                                      (djos-system::internet-checksum
                                       (coerce '(0 1 #xF2 3 #xF4 #xF5 #xF6 #xF7) '(vector (unsigned-byte 8)))))
                              (djos-system::network-start)
                              (format t "~&GATEWAY ~A~%" (djos-system::mac-address-string (djos-system::arp-resolve "10.0.2.2")))
                              (format t "~&REPLIES ~D~%" (djos-system::ping "10.0.2.2" :count 3))
                              (format t "~&STATUS ~S~%" (djos-system::network-status)))
                            :timeout 300 :qemu-arguments *qemu-network-arguments*)))
    (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "CHECKSUM 220D")
      (has "DJOS: network: virtio-net at ")
      (has "MAC 52:54:00:12:34:56, address 10.0.2.15, gateway 10.0.2.2")
      (has "GATEWAY 52:55:0a:00:02:02")
      (has "icmp_seq=3")
      (has "REPLIES 3")
      (has "DJOS: compiled code returned"))))
