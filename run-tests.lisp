;;; Usage: sbcl --non-interactive --load run-tests.lisp [--no-qemu] [--windows] [--lap] [--selfhost]
;;;        [--accel tcg|whpx|kvm|hvf]
;;; Loads LAP and DJOS from sibling directories and runs every test suite.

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

(defun run-suite (system package suite)
  (asdf:find-system (subseq system 0 (position #\/ system)))
  (ql:quickload system :silent t)
  (when (and *accel* (find-package "DJOS-KERNEL"))
    (setf (symbol-value (find-symbol "*QEMU-ACCELERATOR*" "DJOS-KERNEL"))
          (intern (string-upcase *accel*) "KEYWORD")))
  (unless (fiveam:run! (find-symbol suite package))
    (push system *failed*)))

(run-suite "djos-constants/test" "DJOS-CONSTANTS-TEST" "CONSTANTS")

(run-suite "djos-gc-sim/test" "DJOS-GC-SIM-TEST" "GC-SIM")
(run-suite "djos-gc-sim/test" "DJOS-GC-GEN-SIM-TEST" "GC-GEN-SIM")
(run-suite "sysraw/test" "DJOS-SYSRAW-TEST" "SYSRAW")
(run-suite "djos-compiler/test" "DJOS-COMPILER-TEST" "COMPILER")
(run-suite "djos-os/test" "DJOS-OS-TEST" "OS")
(run-suite "djos-clc/test" "DJOS-CLC-TEST" "CLC")
(unless (member "--no-qemu" sb-ext:*posix-argv* :test #'string=)
  (run-suite "djos-kernel/test" "DJOS-KERNEL-TEST" "KERNEL")
  (run-suite "djos-os/test" "DJOS-OS-TEST" "OS-QEMU")
  (run-suite "djos-clc/test" "DJOS-CLC-TEST" "CLC-QEMU"))

;; CLC compiling itself on the target to a fixed point (D42): about 15 minutes of QEMU
(when (member "--selfhost" sb-ext:*posix-argv* :test #'string=)
  (run-suite "djos-clc/test" "DJOS-CLC-TEST" "CLC-SELFHOST"))

;; the data disk shared with Windows (DATA-DISK.md 12.3): needs an elevated shell and Hyper-V's
;; PowerShell module, for Mount-VHD
(when (member "--windows" sb-ext:*posix-argv* :test #'string=)
  (run-suite "djos-os/test" "DJOS-OS-TEST" "WINDOWS"))

(when (member "--lap" sb-ext:*posix-argv* :test #'string=)
  (asdf:find-system "lap")
  (ql:quickload "lap-test" :silent t)
  (unless (fiveam:run! (find-symbol "LAP-SUITE" "LAP")) (push "lap-test" *failed*)))

(sb-ext:exit :code (if *failed* 1 0))
