;;; Usage: sbcl --non-interactive --load build.lisp
;;; Builds the bootable OS (OS.LISP) into build/: build/djos.img, a GPT disk image with a FAT32 EFI
;;; System Partition, the same disk as build/djos.vhdx (Hyper-V), and build/esp/EFI/BOOT/BOOTX64.EFI.  LAP is expected in ../lap/ next to this
;;; directory, as for RUN-TESTS.LISP.  RUN-QEMU.PS1 / RUN-QEMU.SH boot the result.  It also builds
;;; the cold image into build/cold/ (djos-cold.img, djos-cold.vhdx; RUN-HYPERV.PS1 -Cold), the
;;; genesis disks build/genesis/ (djos-genesis.img, djos-genesis.vhdx; RUN-QEMU.PS1 -Genesis; with
;;; Quicklisp, djos-genesis-quicklisp.img and .vhdx, RUN-QEMU.PS1 -Genesis -Quicklisp; the self-host
;;; disk) and the library build/lib.fasl.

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

(multiple-value-bind (image efi vhdx)
    (funcall (find-symbol "BUILD-OS!" "DJOS-OS") (merge-pathnames "build/" cl-user::*djos-directory*))
  (format t "~&Built ~A~%      ~A~%      ~A~%" (namestring image) (namestring efi) (namestring vhdx)))

;; the cold image (COLD.md) as a boot disk: the cold load, then the warm load of \warm.bundle;
;; .\run-hyperv.ps1 -Cold boots it
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-COLD-DISK!" "DJOS-OS") (merge-pathnames "build/cold/" cl-user::*djos-directory*))
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))

;; the genesis disk (COLD.md 6.9, D43): the kernel with only CLC's genesis unit, and an initrd of the
;; runtime modules, the compiler and the listener; .\run-qemu.ps1 -Genesis boots it
(ql:quickload "djos-clc/test" :silent t)
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*))
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))
;; the Quicklisp disk: the genesis disk whose initrd also holds ASDF, UIOP and the Quicklisp client
;; (cross-compiled; the client is downloaded into build/quicklisp/ the first time);
;; .\run-qemu.ps1 -Genesis -Quicklisp boots it
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*)
             :name "djos-genesis-quicklisp" :quicklisp t)
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))
;; the self-host disk: boots with no input and compiles the compiler twice to the same bytes;
;; .\run-hyperv.ps1 -Genesis -SelfHost boots it
(multiple-value-bind (image vhdx)
    (funcall (find-symbol "BUILD-GENESIS-DISK!" "DJOS-CLC-TEST") (merge-pathnames "build/genesis/" cl-user::*djos-directory*)
             :name "djos-genesis-selfhost" :selfhost t)
  (format t "~&Built ~A~%      ~A~%" (namestring image) (namestring vhdx)))

;; the library (lib/*.lisp, COLD.md 6.7) as a FASL file; copy it to the data volume and (load-fasl "lib.fasl")
(format t "~&Built ~A~%"
        (namestring (funcall (find-symbol "WRITE-LIBRARY" "DJOS-COLD")
                             (merge-pathnames "build/lib.fasl" cl-user::*djos-directory*))))
