;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Usage: sbcl --non-interactive --load run-tests.lisp [--no-qemu] [--windows] [--lap] [--selfhost]
;;;        [--accel tcg|whpx|kvm|hvf] [--serial] [--ansi]
;;; Loads LAP and DJOS from sibling directories and runs every test suite.  The host suites run first,
;;; the last of them, CLC, in five shards side by side in child SBCLs;
;;; then the QEMU suites do the same: CLC-QEMU in five shards, and with
;;; --selfhost each test of CLC-SELFHOST.  Each child has a temporary
;;; directory of its own (TEMP, TMP and TMPDIR), so the files the suites build in it cannot collide,
;;; and its own fixed QEMU ports (DJOS_QEMU_PORT_OFFSET, djos-kernel:qemu-port); its output comes
;;; prefixed with its group.
;;; --serial runs the same child groups one at a time.
;;; --ansi adds the ANSI Common Lisp test suite, from the checkout the environment variable ANSI_TEST names.
;;; --smoke runs only the suite CLC-SMOKE, one boot in this process, for a quick answer while working.
;;; (--suites A,B, used for the children, runs just those suites.)

;; The first suites share one process, and SBCL's default 1 GiB heap runs out (data-disk-default-size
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

(let ((root (uiop:pathname-directory-pathname *load-truename*)))
  (dolist (dir (list (merge-pathnames "../lap/" root) root))
    (push (truename dir) asdf:*central-registry*)))

(defvar *failed* nil
  "The systems with a failed suite so far.")
(defparameter *reported-test-paths* nil
  "Whether the paths of the QEMU tests' files have been reported.")

;; --accel NAME: the QEMU accelerator of every QEMU suite (whpx, the default on Windows; tcg, the
;; default elsewhere; kvm, hvf);
;; read once DJOS-KERNEL is loaded, which every QEMU suite loads first
(defvar *accel* (let ((tail (member "--accel" sb-ext:*posix-argv* :test #'string=)))
                  (and tail (second tail)))
  "The name after --accel on the command line, or NIL.")

(defun option? (name)
  "Whether the command line has the option NAME."
  (member name sb-ext:*posix-argv* :test #'string=))

(defun refuse-warnings (system warnings)
  "Compiling SYSTEM gave WARNINGS (not STYLE-WARNINGs), such as a misspelled variable's: say which and count SYSTEM as
failed.  Its FASLs are deleted, so that the next run compiles it again and does not pass."
  (format t "~&~A was compiled with ~D warning~:P:~%~{  ~A~%~}" system (length warnings) warnings)
  (push system *failed*)
  (dolist (component (asdf:required-components system :keep-component 'asdf:cl-source-file))
    (when (uiop:subpathp (asdf:component-pathname component) (uiop:pathname-directory-pathname *load-truename*))
      (mapc #'uiop:delete-file-if-exists (asdf:output-files 'asdf:compile-op component)))))

(defun load-suite-system (system)
  "Load SYSTEM, a test system, and for djos-clc/test set the QEMU accelerator and report the test paths once."
  (asdf:find-system (subseq system 0 (position #\/ system)))
  (let* ((warnings '())
         ;; :VERBOSE, or Quicklisp hides what the compiler says.  An undefined variable is only written of, when the
         ;; compilation unit ends, and not signalled, so this reads the output.
         (output (with-output-to-string (out)
                   (let ((*standard-output* out) (*error-output* out))
                     (ql:quickload system :verbose t)))))
    (do ((at (search "caught WARNING:" output) (search "caught WARNING:" output :start2 (1+ at))))
        ((null at))
      (let* ((line (1+ (or (position #\Newline output :start at) (1- (length output)))))
             (text (string-trim "; " (subseq output line (position #\Newline output :start line)))))
        (pushnew text warnings :test #'search)))
    (when warnings (refuse-warnings system (reverse warnings))))
  (when (and (string= system "djos-clc/test") (not *reported-test-paths*)
             (not (uiop:getenvp "DJOS_QEMU_PORT_OFFSET")))
    (format t "~&DJOS: ~A~%LAP: ~A~%QEMU: ~A~%Firmware: ~A~%"
            (asdf:system-source-directory "djos-clc") (asdf:system-source-directory "lap")
            (symbol-value (find-symbol "*QEMU*" "DJOS-CLC-TEST"))
            (symbol-value (find-symbol "*FIRMWARE*" "DJOS-CLC-TEST")))
    (setq *reported-test-paths* t))
  (when (and *accel* (find-package "DJOS-KERNEL"))
    (setf (symbol-value (find-symbol "*QEMU-ACCELERATOR*" "DJOS-KERNEL"))
          (intern (string-upcase *accel*) "KEYWORD"))))

(defun run-suite (system package suite &optional tests label)
  "Runs SUITE from SYSTEM's PACKAGE, or only its TESTS (names) when given, and says how long it took,
naming it LABEL (else SUITE)."
  (load-suite-system system)
  (let ((start (get-internal-real-time)))
    (unless (if tests
                (let ((results (apply #'append (mapcar (lambda (name) (fiveam:run (find-symbol name package))) tests))))
                  (fiveam:explain! results)
                  (and results (fiveam:results-status results)))   ; no result is no success
                (fiveam:run! (find-symbol suite package)))
      (push system *failed*))
    (format t "~&SUITE ~A: ~D s~%" (or label suite) (round (- (get-internal-real-time) start) internal-time-units-per-second))
    (finish-output)))

(defparameter *child-suites*
  '(("CLC" "djos-clc/test" "DJOS-CLC-TEST")
    ("CLC-QEMU" "djos-clc/test" "DJOS-CLC-TEST")
    ("CLC-SELFHOST" "djos-clc/test" "DJOS-CLC-TEST")
    ("CLC-ANSI" "djos-clc/test" "DJOS-CLC-TEST"))
  "The suites that run in child processes: (suite system package).")

(defun suite-test-names (suite package)
  "The names of SUITE's tests, in definition order (SUITE's system is loaded)."
  (mapcar #'symbol-name
          (reverse (funcall (find-symbol "%TEST-NAMES" "IT.BESE.FIVEAM")
                            (funcall (find-symbol "TESTS" "IT.BESE.FIVEAM")
                                     (fiveam:get-test (find-symbol suite package)))))))

(defparameter *shard-together*
  '(("CLC-QEMU" "QUICKLISP-VOLUME" "QUICKLISP-GENESIS-DISK" "ASDF-LOAD-SYSTEM" "SLS-LISTENER-CHECKPOINT"))
  "(suite test ...): tests that share a costly once-per-process setup (here QUICKLISP-UNITS, which
cross-compiles ASDF, UIOP and the Quicklisp client), so a sharded suite runs them in its first shard,
and nothing else there (they are a shard's worth).")

(defun shard-test-names (suite package k n)
  "The tests of shard K (from 1) of N of SUITE in definition order: *SHARD-TOGETHER*'s tests in
shard 1, the others dealt round-robin over the other shards (over all N when there are none)."
  (let* ((together (rest (assoc suite *shard-together* :test #'string=)))
         (first (if (and together (> n 1)) 2 1))
         (index -1)
         (names '()))
    (dolist (name (suite-test-names suite package) (nreverse names))
      (when (if (member name together :test #'string=)
                (= k 1)
                (and (>= k first) (= (mod (incf index) (- n (1- first))) (- k first))))
        (push name names)))))

(defun run-named-suites (names)
  "Runs the child suites NAMES in order: a name SUITE runs the suite, SUITE/TEST one of its tests,
SUITE#K-N shard K (from 1) of N of its tests (SHARD-TEST-NAMES)."
  (dolist (name names)
    (let* ((slash (position #\/ name))
           (hash (position #\# name))
           (suite (subseq name 0 (or slash hash))))
      (destructuring-bind (system package) (rest (assoc suite *child-suites* :test #'string=))
        (cond (slash (run-suite system package suite (list (subseq name (1+ slash))) name))
              (hash (let* ((dash (position #\- name :start hash))
                           (k (parse-integer name :start (1+ hash) :end dash))
                           (n (parse-integer name :start (1+ dash))))
                      (load-suite-system system)
                      (when (string= suite "CLC-ANSI") (load-ansi-tests))
                      (run-suite system package suite (shard-test-names suite package k n) name)))
              (t (run-suite system package suite)))))))

(defun load-ansi-tests ()
  "Define the tests of CLC-ANSI, whose sources are not in this repository (clc/clc-ansi.lisp)."
  (load (asdf:system-relative-pathname "djos-clc" "clc/clc-ansi.lisp"))
  (funcall (find-symbol "DEFINE-ANSI-TESTS" "DJOS-CLC-TEST")))

(defun shards (suite n)
  "The group names of SUITE in N shards, one group each."
  (let ((groups '()))
    (dotimes (k n (nreverse groups))
      (push (list (format nil "~A#~D-~D" suite (1+ k) n)) groups))))

(defun group-label (group)
  "How a group's output is labelled, and its temporary directory named: its first suite or test."
  (substitute #\- #\# (substitute #\- #\/ (first group))))

(defun run-suite-groups (groups)
  "Runs each group of child suites (a list of names) in a child SBCL, all groups at once; their output,
line by line with the group's first suite as prefix.  Records a group that fails in *FAILED*."
  ;; compile every test system here first: children compiling the same file into ASDF's cache at
  ;; once collide on Windows (the rename of a fresh FASL is refused)
  (dolist (system (remove-duplicates (mapcar #'second *child-suites*) :test #'string=))
    (load-suite-system system))
  (let ((lock (sb-thread:make-mutex))
        (children '()))
    (let ((index 0))
      (dolist (group groups)
        (let* ((group group)            ; a binding of its own, for the output thread's closure
               (temp (merge-pathnames (format nil "djos-tests-~(~A~)/" (group-label group)) (uiop:temporary-directory)))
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
                                                                       ;; fixed QEMU ports apart: one child's span 82 ports
                                                                       (format nil "DJOS_QEMU_PORT_OFFSET=~D" (* 100 index))
                                                                       (format nil "TMP=~A" native) (format nil "TMPDIR=~A" native))
                                                                 (remove-if (lambda (e) (member (subseq e 0 (or (position #\= e) 0))
                                                                                                '("DJOS_TESTS_HEAP" "DJOS_QEMU_PORT_OFFSET" "TEMP" "TMP" "TMPDIR")
                                                                                                :test #'string-equal))
                                                                            (sb-ext:posix-environ)))))))
          (push (list group child
                      (sb-thread:make-thread
                       (lambda ()
                         (do ((line (read-line (sb-ext:process-output child) nil)
                                    (read-line (sb-ext:process-output child) nil)))
                             ((null line))
                           (sb-thread:with-mutex (lock)
                             (format t "~&[~A] ~A~%" (group-label group) (string-right-trim '(#\Return) line))
                             (finish-output))))
                       :name (format nil "~A output" (first group))))
                children))
        (incf index)))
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

;; the inner loop's quick answer, instead of everything below
(when (option? "--smoke")
  (run-suite "djos-clc/test" "DJOS-CLC-TEST" "CLC-SMOKE")
  (format t "~&SMOKE ~A in ~D s~%" (if *failed* "RED" "GREEN") (round (get-internal-real-time) internal-time-units-per-second))
  (finish-output)
  (sb-ext:exit :code (if *failed* 1 0)))

(run-suite "djos-constants/test" "DJOS-CONSTANTS-TEST" "CONSTANTS")

(run-suite "djos-gc-sim/test" "DJOS-GC-SIM-TEST" "GC-SIM")
(run-suite "djos-gc-sim/test" "DJOS-GC-GEN-SIM-TEST" "GC-GEN-SIM")
(run-suite "sysraw/test" "DJOS-SYSRAW-TEST" "SYSRAW")
(run-suite "djos-disk/test" "DJOS-DISK-TEST" "DISK")

(defun run-groups (groups)
  "Runs GROUPS in child processes, all at once or, with --serial, one after another."
  (if (option? "--serial")
      (dolist (group groups) (run-suite-groups (list group)))
      (when groups (run-suite-groups groups))))

;; the compiler's host suite in five shards, for speed: in one process it takes more than twice as long
(run-groups (shards "CLC" 5))
;; the QEMU suites: CLC-QEMU in five shards; --selfhost adds CLC compiling itself
;; on the target to fixed points (D42, D48), each of those long tests in a child of its own
(let ((groups (append (and (not (option? "--no-qemu"))
                           (shards "CLC-QEMU" 5))
                      (and (option? "--selfhost")
                           (mapcar (lambda (test) (list (format nil "CLC-SELFHOST/~A" test)))
                                   (suite-test-names "CLC-SELFHOST" "DJOS-CLC-TEST"))))))
  (run-groups groups))

;; the ANSI Common Lisp test suite, compiled by CLC (D38): needs ANSI_TEST
(when (option? "--ansi") (run-groups (shards "CLC-ANSI" 8)))

;; NTFS volumes DJOS changed, checked by chkdsk (D71): needs an elevated shell and Hyper-V's
;; PowerShell module, for Mount-VHD
(when (member "--windows" sb-ext:*posix-argv* :test #'string=)
  (run-suite "djos-clc/test" "DJOS-CLC-TEST" "CLC-WINDOWS"))

(when (member "--lap" sb-ext:*posix-argv* :test #'string=)
  (asdf:find-system "lap")
  (ql:quickload "lap-test" :silent t)
  (unless (fiveam:run! (find-symbol "LAP-SUITE" "LAP")) (push "lap-test" *failed*)))

(sb-ext:exit :code (if *failed* 1 0))
