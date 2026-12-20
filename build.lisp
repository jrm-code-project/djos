;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Usage: sbcl --non-interactive --load build.lisp
;;; Builds DJOS's disks into build/genesis/, each a GPT disk with a FAT32 EFI System Partition, raw
;;; (.img, QEMU) and as VHDX (Hyper-V generation 2): djos-genesis, the listener disk that
;; RUN-QEMU.PS1 / RUN-QEMU.SH and RUN-HYPERV.PS1 boot, with ASDF, UIOP and the Quicklisp client
;; loaded before the listener starts; djos-genesis-selfhost, the self-host check
;;; (RUN-HYPERV.PS1 -SelfHost).  LAP is expected in ../lap/ next to this directory, as for
;;; RUN-TESTS.LISP.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))

(defparameter cl-user::*djos-directory*
  (make-pathname :name nil :type nil :version nil :defaults *load-truename*))

(dolist (dir (list (merge-pathnames "../lap/" cl-user::*djos-directory*) cl-user::*djos-directory*))
  (pushnew (truename dir) asdf:*central-registry* :test #'equal))

(ql:quickload "djos-kernel" :silent t)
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
;; Build release media from source, never from a previously booted disk.
(when (member "--release" (uiop:command-line-arguments) :test #'string=)
  (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST")
           (merge-pathnames "build/release/" cl-user::*djos-directory*) :name "djos-boot" :quicklisp t)
  (uiop:quit 0))
;; ASDF, UIOP and the Quicklisp client are loaded before the listener starts (cross-compiled; the
;; client is downloaded into build/quicklisp/ the first time)
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*)
             :quicklisp t)
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))
;; the self-host disk: boots with no input and compiles the compiler twice to the same bytes;
;; .\run-hyperv.ps1 -SelfHost boots it
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*)
             :name "djos-genesis-selfhost" :selfhost t)
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))
