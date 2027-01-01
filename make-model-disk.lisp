;;; -*- mode: lisp; -*-

(in-package "COMMON-LISP-USER")

;;; Usage: sbcl --non-interactive --load make-model-disk.lisp
;;;          --eval '(defparameter cl-user::*gguf-source* "D:/Models/gemma-4-E2B-it-Q4_K_M.gguf")'
;;;          [--eval '(defparameter cl-user::*model-disk* "data/djos-model.vhdx")']
;;; Writes the model disk (DATA-DISK.md 2.6): a dynamic VHDX, by default data/djos-model.vhdx, whose sectors are the bytes of
;;; the GGUF file, from the first on.  DJOS finds the disk as it starts and maps the model on it.  An existing model disk is
;;; replaced, so the next boot has the new model.  The --eval options may also come before --load.

(load (merge-pathnames "script-setup.lisp" *load-truename*))

(ql:quickload "djos-disk" :silent t)

;; SBCL takes its options in order, so those after --load have yet to be evaluated.  *POSIX-ARGV* leaves SBCL's own out.
(let ((argv (sb-alien:extern-alien "posix_argv" (cl:* (sb-alien:c-string #+win32 :external-format #+win32 :ucs-2)))))
  (do ((i 1 (1+ i))) ((null (sb-alien:deref argv i)))
    (when (string= (sb-alien:deref argv (1- i)) "--eval")
      (let ((form (read-from-string (sb-alien:deref argv i))))
        (when (and (consp form) (member (second form) '(cl-user::*gguf-source* cl-user::*model-disk*))) (eval form))))))

(defvar cl-user::*gguf-source*)
(defvar cl-user::*model-disk* (merge-pathnames "data/djos-model.vhdx" cl-user::*djos-directory*))

(if (boundp 'cl-user::*gguf-source*)
    (let ((source (uiop:parse-native-namestring cl-user::*gguf-source*)))
      (format t "~&Writing ~A to ~A~%" (uiop:native-namestring source) (namestring (merge-pathnames cl-user::*model-disk*)))
      (finish-output)
      (multiple-value-bind (path bytes)
          (funcall (find-symbol "WRITE-MODEL-DISK" "DJOS-DISK-IMAGE") (merge-pathnames cl-user::*model-disk*) source)
        (format t "~&Created ~A with ~:D bytes of model~%" (namestring path) bytes)))
    (progn (format t "~&No model: set cl-user::*gguf-source* to the path of a GGUF file~%")
           (sb-ext:exit :code 1)))
