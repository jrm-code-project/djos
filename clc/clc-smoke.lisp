;;; -*- mode: lisp; -*-
;;; The smoke suite: one boot that says within a minute whether DJOS is broken (run-tests.lisp --smoke).
;;; It is for the inner loop; CLC-QEMU has the thorough tests of the same things, so nothing here runs there.

(in-package "DJOS-CLC-TEST")

(def-suite clc-smoke :description "One boot: heap and collector, a static ELF, a PE with callbacks, power off (--smoke)")
(in-suite clc-smoke)

(defparameter *smoke-forms*
  '((in-package "DJOS-CL-USER")
    ;; a step's failure is reported and the next one still runs
    (defun smoke-step (name thunk)
      (handler-case (format t "~&SMOKE-~A ~S~%" name (multiple-value-list (funcall thunk)))
        (error (c) (format t "~&SMOKE-~A ERROR ~A~%" name c))))
    (smoke-step "LOAD" (lambda () (djos-system::load-warm-modules :verbose nil) t))
    (smoke-step "GC"
                (lambda ()
                  (let* ((kept (let ((l '())) (dotimes (i 20000 l) (push (list i (make-string 3)) l))))
                         (young (djos-system::generation-of kept))
                         (count (djos-system::gc-count)))       ; after the lists, which may fill the nursery
                    (dotimes (n 3) (djos-system::%gc n))
                    (list (>= (- (djos-system::gc-count) count) 3) young (djos-system::generation-of kept)
                          (length kept) (fold-left #'+ 0 (mapcar #'first kept)) (djos-system::gc-verify)))))
    (smoke-step "ELF"
                (lambda ()
                  (djos-system::write-file-bytes
                   "/bin/hello" (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/hello")))
                  (djos-system::run-program "/bin/hello" :arguments '("SMOKE-ARGUMENT"))))
    (smoke-step "PE" (lambda () (djos-system::run-program "/narrow.exe" :root "/w")))
    (format t "~&SMOKE-END~%")
    (djos-system::%reset-system 2))                           ; EfiResetShutdown
  "Guest forms of the smoke boot: each step prints SMOKE-name and its values, then the machine powers off.")

(defvar *smoke-boot* nil "The smoke boot's serial output and QEMU's exit code, a list, once it has run.")

(defun smoke-boot ()
  "The serial output of the one boot the smoke tests share, and QEMU's exit code: 0 when the guest powered off, NIL
when it was still running and had to be stopped."
  (unless *smoke-boot*
    (split-runtime)                                           ; compiled first, so the time below is the boot's
    (let ((start (get-internal-real-time)))
      (setq *smoke-boot*
            (multiple-value-list
             ;; a hang is red within a minute too: a boot that works takes some ten seconds, but minutes under tcg
             (boot-split *smoke-forms* :extra-files (cons (cons "/extra/hello" (hello-elf)) (win32-fixture-files '("narrow")))
                                       :timeout (if (eq djos-kernel:*qemu-accelerator* :tcg) 300 15))))
      (format t "~&; smoke boot: ~,1F s~%" (/ (- (get-internal-real-time) start) internal-time-units-per-second))))
  (values (remove #\Return (first *smoke-boot*)) (second *smoke-boot*)))

(defun check-smoke-lines (lines)
  "Check that each of LINES is in the smoke boot's output, the end of which a failure shows."
  (let ((output (smoke-boot)))
    (dolist (line lines)
      (is (search line output) "missing ~S in:~%~A" line (subseq output (max 0 (- (length output) 3000)))))))

(test smoke-kernel
  "The kernel boots, genesis and the warm modules load, three collections keep 20,000 lists whole and age them, and the
machine powers off."
  (check-smoke-lines '("SMOKE-LOAD (T)" "SMOKE-GC ((T 0 3 20000 199990000 0))" "SMOKE-END"))
  (is (eql 0 (nth-value 1 (smoke-boot))) "QEMU did not end by the guest's power off"))

(test smoke-elf
  "A static ELF runs in ring 3: it writes its argument and a line by system calls, sees errors for a bad descriptor and an
unknown call, and exits with 42 (HELLO-ELF)."
  (check-smoke-lines '("SMOKE-ARGUMENT" "hello from ring 3" "SMOKE-ELF (42 NIL)")))

(test smoke-win32
  "A PE bound to KERNEL32 and USER32 (clc-tests/win32/narrow.c) gets its window procedures called through CALLBACK-ENTRY,
prints what Windows 11 printed and exits with 0."
  (let ((program (map 'string #'code-char (read-octets-file (djos-build-file "clc-tests/win32/narrow.exe")))))
    (dolist (dll '("KERNEL32.dll" "USER32.dll")) (is (search dll program :test #'char-equal) "narrow.exe does not import ~A" dll)))
  (check-smoke-lines (list (format nil "~{~A~%~}" *win32-narrow-output*) "SMOKE-PE (0 NIL)"))
  ;; the ELF before it makes an unknown call on purpose
  (let ((output (smoke-boot)))
    (is (not (search "DJOS lacks" output :start2 (or (search "SMOKE-ELF" output) 0))) "a function is missing:~%~A" output)))
