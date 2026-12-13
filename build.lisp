;;; Usage: sbcl --non-interactive --load build.lisp
;;; Builds DJOS's disks into build/genesis/, each a GPT disk with a FAT32 EFI System Partition, raw
;;; (.img, QEMU) and as VHDX (Hyper-V generation 2): djos-genesis, the listener disk that
;;; RUN-QEMU.PS1 / RUN-QEMU.SH and RUN-HYPERV.PS1 boot; djos-genesis-quicklisp, the same with ASDF,
;;; UIOP and the Quicklisp client (-Quicklisp); djos-genesis-selfhost, the self-host check
;;; (RUN-HYPERV.PS1 -SelfHost).  Also the library build/lib.fasl.  LAP is expected in ../lap/ next
;;; to this directory, as for RUN-TESTS.LISP.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(defparameter cl-user::*djos-directory*
  (make-pathname :name nil :type nil :version nil :defaults *load-truename*))

(dolist (dir (list (merge-pathnames "../lap/" cl-user::*djos-directory*) cl-user::*djos-directory*))
  (pushnew (truename dir) asdf:*central-registry* :test #'equal))

(ql:quickload "djos-os" :silent t)
;; the keyboard layout the disks' console kernels start in (D84): the environment variable
;; DJOS_KEYBOARD (qwerty, lisp-dvorak), else the modified Dvorak; (set-keyboard-layout ...) changes it
(setf (symbol-value (find-symbol "*KEYBOARD-LAYOUT*" "DJOS-KERNEL"))
      (let ((name (uiop:getenv "DJOS_KEYBOARD")))
        (if (and name (plusp (length name))) (intern (string-upcase name) "KEYWORD") :lisp-dvorak)))
(funcall (find-symbol "KEYBOARD-LAYOUT-INDEX" "DJOS-KERNEL") (symbol-value (find-symbol "*KEYBOARD-LAYOUT*" "DJOS-KERNEL")))
(format t "~&Keyboard layout: ~(~A~)~%" (symbol-value (find-symbol "*KEYBOARD-LAYOUT*" "DJOS-KERNEL")))

;; the listener disk (COLD.md 6.9, D43, D97): the kernel with only CLC's genesis unit, and an initrd
;; of the runtime modules, the compiler and the listener; .\run-qemu.ps1 and .\run-hyperv.ps1 boot it
(ql:quickload "djos-clc/test" :silent t)
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*))
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))
;; the Quicklisp disk: the genesis disk whose initrd also holds ASDF, UIOP and the Quicklisp client
;; (cross-compiled; the client is downloaded into build/quicklisp/ the first time);
;; .\run-qemu.ps1 -Quicklisp boots it
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*)
             :name "djos-genesis-quicklisp" :quicklisp t)
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))
;; the self-host disk: boots with no input and compiles the compiler twice to the same bytes;
;; .\run-hyperv.ps1 -SelfHost boots it
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*)
             :name "djos-genesis-selfhost" :selfhost t)
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))

;; the library (lib/*.lisp, COLD.md 6.7) as a FASL file; copy it to the data volume and (load-fasl "lib.fasl")
(format t "~&Built ~A~%"
        (namestring (funcall (find-symbol "WRITE-LIBRARY" "DJOS-COLD")
                             (merge-pathnames "build/lib.fasl" cl-user::*djos-directory*))))
