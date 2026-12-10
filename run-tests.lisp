;;; Usage: sbcl --non-interactive --load run-tests.lisp [--no-qemu] [--windows] [--lap] [--selfhost]
;;;        [--accel tcg|whpx|kvm|hvf] [--serial]
;;; Loads LAP and DJOS from sibling directories and runs every test suite.  The host suites run first;
;;; then the QEMU suites run side by side, in child SBCLs: KERNEL; OS-QEMU then CLC-QEMU; and with
;;; --selfhost each test of CLC-SELFHOST.  Each child has a temporary directory of its own (TEMP, TMP and TMPDIR),
;;; so the files the suites build in it cannot collide, and its output comes prefixed with its group.
;;; --serial runs the QEMU suites one after another in this process instead.
;;; (--suites A,B, used for the children, runs just those suites.)

;; The suites share one process, and SBCL's default 1 GiB heap runs out (data-disk-default-size
;; builds a 1 GiB disk after the earlier suites).  The heap size is fixed at startup, so with a
;; smaller heap the run starts again in a child SBCL with 4 GiB, passing on the arguments above and
;; exiting with its code.  DJOS_TESTS_HEAP guards against starting it more than once.
(let ((mib 4096))
  (when (and (< (sb-ext:dynamic-space-size) (* mib 1024 1024))
             (not (sb-ext:posix-getenv "DJOS_TESTS_HEAP")))
    (let ((child (sb-ext:run-program sb-ext:*runtime-pathname*
                                     (list* "--dynamic-space-size" (princ-to-string mib)
                                            "--non-interactive" "--load" (namestring *load-truename*)
                                            (rest sb-ext:*posix-argv*))
                                     :input t :output t :error t
                                     :environment (cons "DJOS_TESTS_HEAP=1" (sb-ext:posix-environ)))))
      (sb-ext:exit :code (sb-ext:process-exit-code child) :abort t))))

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(dolist (dir '(#p"D:/repositories/lap/" #p"D:/repositories/djos/"))
  (pushnew dir asdf:*central-registry* :test #'equal))

(defvar *failed* nil)

;; --accel NAME: the QEMU accelerator of every QEMU suite (whpx, the default on Windows; tcg, the
;; default elsewhere; kvm, hvf);
;; read once DJOS-KERNEL is loaded, which every QEMU suite loads first
(defvar *accel* (let ((tail (member "--accel" sb-ext:*posix-argv* :test #'string=)))
                  (and tail (second tail))))

(defun option? (name) (member name sb-ext:*posix-argv* :test #'string=))

(defun run-suite (system package suite &optional test)
  "Runs SUITE (or only its TEST, a name) from SYSTEM's PACKAGE and says how long it took."
  (asdf:find-system (subseq system 0 (position #\/ system)))
  (ql:quickload system :silent t)
  (when (and *accel* (find-package "DJOS-KERNEL"))
    (setf (symbol-value (find-symbol "*QEMU-ACCELERATOR*" "DJOS-KERNEL"))
          (intern (string-upcase *accel*) "KEYWORD")))
  (let ((start (get-internal-real-time)))
    (unless (fiveam:run! (find-symbol (or test suite) package))
      (push system *failed*))
    (format t "~&SUITE ~A~@[/~A~]: ~D s~%" suite test (round (- (get-internal-real-time) start) internal-time-units-per-second))
    (finish-output)))

(defparameter *qemu-suites*
  '(("KERNEL" "djos-kernel/test" "DJOS-KERNEL-TEST")
    ("OS-QEMU" "djos-os/test" "DJOS-OS-TEST")
    ("CLC-QEMU" "djos-clc/test" "DJOS-CLC-TEST")
    ("CLC-SELFHOST" "djos-clc/test" "DJOS-CLC-TEST"))
  "The suites that boot QEMU: (suite system package).")

(defun run-named-suites (names)
  "Runs the QEMU suites NAMES in order; a name SUITE/TEST runs one test of SUITE."
  (dolist (name names)
    (let ((slash (position #\/ name)))
      (destructuring-bind (suite system package) (assoc (subseq name 0 slash) *qemu-suites* :test #'string=)
        (run-suite system package suite (and slash (subseq name (1+ slash))))))))

(defun suite-test-names (suite package)
  "The names of SUITE's tests, in definition order (SUITE's system is loaded)."
  (mapcar #'symbol-name
          (reverse (funcall (find-symbol "%TEST-NAMES" "IT.BESE.FIVEAM")
                            (funcall (find-symbol "TESTS" "IT.BESE.FIVEAM")
                                     (fiveam:get-test (find-symbol suite package)))))))

(defun group-label (group)
  "How a group's output is labelled, and its temporary directory named: its first suite or test."
  (substitute #\- #\/ (first group)))

(defun run-suite-groups (groups)
  "Runs each group of QEMU suites (a list of names) in a child SBCL, all groups at once; their output,
line by line with the group's first suite as prefix.  Records a group that fails in *FAILED*."
  (let ((lock (sb-thread:make-mutex))
        (children '()))
    (dolist (group groups)
      (let* ((temp (merge-pathnames (format nil "djos-tests-~(~A~)/" (group-label group)) (uiop:temporary-directory)))
             (native (substitute #\\ #\/ (namestring temp)))
             (child (progn
                      (ensure-directories-exist temp)
                      (sb-ext:run-program sb-ext:*runtime-pathname*
                                          (append (list "--dynamic-space-size" "4096" "--noinform" "--non-interactive"
                                                        "--load" (namestring *load-truename*) "--end-toplevel-options"
                                                        "--suites" (format nil "~{~A~^,~}" group))
                                                  (and *accel* (list "--accel" *accel*)))
                                          :input nil :output :stream :error :output :wait nil
                                          :environment (append (list "DJOS_TESTS_HEAP=1" (format nil "TEMP=~A" native)
                                                                     (format nil "TMP=~A" native) (format nil "TMPDIR=~A" native))
                                                               (remove-if (lambda (e) (member (subseq e 0 (or (position #\= e) 0))
                                                                                              '("DJOS_TESTS_HEAP" "TEMP" "TMP" "TMPDIR")
                                                                                              :test #'string-equal))
                                                                          (sb-ext:posix-environ)))))))
        (push (list group child
                    (sb-thread:make-thread
                     (lambda ()
                       (loop for line = (read-line (sb-ext:process-output child) nil)
                             while line
                             do (sb-thread:with-mutex (lock)
                                  (format t "~&[~A] ~A~%" (group-label group) (string-right-trim '(#\Return) line))
                                  (finish-output))))
                     :name (format nil "~A output" (first group))))
              children)))
    (dolist (c (reverse children))
      (destructuring-bind (group child reader) c
        (sb-ext:process-wait child)
        (sb-thread:join-thread reader)
        (unless (eql (sb-ext:process-exit-code child) 0)
          (push (format nil "~{~A~^ ~}" group) *failed*))))))

(let ((suites (second (member "--suites" sb-ext:*posix-argv* :test #'string=))))
  (when suites
    ;; a child of RUN-SUITE-GROUPS: just these suites
    (run-named-suites (uiop:split-string suites :separator ","))
    (sb-ext:exit :code (if *failed* 1 0))))

(run-suite "djos-constants/test" "DJOS-CONSTANTS-TEST" "CONSTANTS")

(run-suite "djos-gc-sim/test" "DJOS-GC-SIM-TEST" "GC-SIM")
(run-suite "djos-gc-sim/test" "DJOS-GC-GEN-SIM-TEST" "GC-GEN-SIM")
(run-suite "sysraw/test" "DJOS-SYSRAW-TEST" "SYSRAW")
(run-suite "djos-compiler/test" "DJOS-COMPILER-TEST" "COMPILER")
(run-suite "djos-os/test" "DJOS-OS-TEST" "OS")
(run-suite "djos-clc/test" "DJOS-CLC-TEST" "CLC")
;; the QEMU suites; --selfhost adds CLC compiling itself on the target to fixed points (D42, D48),
;; each of those long tests in a child of its own
(let ((groups (append (and (not (option? "--no-qemu")) '(("KERNEL") ("OS-QEMU" "CLC-QEMU")))
                      (and (option? "--selfhost")
                           (if (option? "--serial")
                               '(("CLC-SELFHOST"))
                               (loop for test in (suite-test-names "CLC-SELFHOST" "DJOS-CLC-TEST")
                                     collect (list (format nil "CLC-SELFHOST/~A" test))))))))
  (if (option? "--serial")
      (run-named-suites (reduce #'append groups))
      (when groups (run-suite-groups groups))))

;; the data disk shared with Windows (DATA-DISK.md 12.3): needs an elevated shell and Hyper-V's
;; PowerShell module, for Mount-VHD
(when (member "--windows" sb-ext:*posix-argv* :test #'string=)
  (run-suite "djos-os/test" "DJOS-OS-TEST" "WINDOWS"))

(when (member "--lap" sb-ext:*posix-argv* :test #'string=)
  (asdf:find-system "lap")
  (ql:quickload "lap-test" :silent t)
  (unless (fiveam:run! (find-symbol "LAP-SUITE" "LAP")) (push "lap-test" *failed*)))

(sb-ext:exit :code (if *failed* 1 0))
