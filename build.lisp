;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Usage: sbcl --non-interactive --load build.lisp
;;; Builds DJOS's disks into build/genesis/, each a GPT disk with a FAT32 EFI System Partition, raw
;;; (.img, QEMU) and as VHDX (Hyper-V generation 2): djos-genesis, the listener disk that
;; RUN-QEMU.PS1 / RUN-QEMU.SH and RUN-HYPERV.PS1 boot, with ASDF, UIOP and the Quicklisp client
;; loaded before the listener starts; djos-genesis-selfhost, the self-host check
;;; (RUN-HYPERV.PS1 -SelfHost); and djos-loader.elf, which starts a boot disk in QEMU without UEFI
;;; firmware (RUN-QEMU.PS1 -FastBoot, D239).  LAP is expected in ../lap/ next to this directory, as for
;;; RUN-TESTS.LISP.

;; Building the disks needs more than SBCL's default 1 GiB heap, whose size is fixed at
;; startup: with a smaller one the build runs in a child SBCL with 4 GiB, which gets the arguments
;; meant for this file, and exits with its code.  DJOS_BUILD_HEAP guards against starting it twice.
(let ((mib 4096))
  (when (and (< (sb-ext:dynamic-space-size) (* mib 1024 1024))
             (not (sb-ext:posix-getenv "DJOS_BUILD_HEAP")))
    (let ((child (sb-ext:run-program sb-ext:*runtime-pathname*
                                     (list* "--dynamic-space-size" (princ-to-string mib)
                                            "--non-interactive" "--load" (namestring *load-truename*)
                                            ;; SBCL has removed its own options from the list
                                            (and (rest sb-ext:*posix-argv*)
                                                 (cons "--end-toplevel-options" (rest sb-ext:*posix-argv*))))
                                     :input t :output t :error t
                                     :environment (cons "DJOS_BUILD_HEAP=1" (sb-ext:posix-environ)))))
      (sb-ext:exit :code (sb-ext:process-exit-code child) :abort t))))

(load (merge-pathnames "script-setup.lisp" *load-truename*))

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
  (funcall (find-symbol "BUILD-DIRECT-LOADER!" "DJOS-KERNEL")
           (merge-pathnames "build/release/djos-loader.elf" cl-user::*djos-directory*))
  (uiop:quit 0))
;; ASDF, UIOP and the Quicklisp client are loaded before the listener starts (cross-compiled; the
;; client is downloaded into build/quicklisp/ the first time)
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*)
             :quicklisp t)
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))
(format t "~&Built ~A~%" (namestring (funcall (find-symbol "BUILD-DIRECT-LOADER!" "DJOS-KERNEL")
                                             (merge-pathnames "build/genesis/djos-loader.elf" cl-user::*djos-directory*))))
;; the self-host disk: boots with no input and compiles the compiler twice to the same bytes;
;; .\run-hyperv.ps1 -SelfHost boots it
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*)
             :name "djos-genesis-selfhost" :selfhost t)
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))
