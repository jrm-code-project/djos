;;; -*- mode: lisp; -*-
;;; sbcl --script tools\format-sls.lisp NEW.vhdx [size-in-MiB [dynamic]]
(require :asdf)
(push (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))
      asdf:*central-registry*)
(asdf:load-system "djos-constants")

(defpackage "DJOS-FORMAT-SLS"
  (:use "COMMON-LISP" "DJOS-CONSTANTS")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))
(in-package "DJOS-FORMAT-SLS")

(defun qemu-tool (name)
  "Find the Windows QEMU installation, falling back to PATH."
  (let ((path (format nil "C:\\Program Files\\qemu\\~A.exe" name)))
    (if (probe-file path) path name)))

(defun format-sls! (path bytes kind)
  "Create a new VHDX of KIND, \"Fixed\" or \"Dynamic\" (it grows as pages are written). Write through the virtual block device, never at container offset zero."
  (let ((header (sls-initial-header bytes))
        (file (uiop:native-namestring (uiop:ensure-absolute-pathname path))))
    (unless (string-equal (pathname-type path) "vhdx") (error "Expected a new .vhdx path"))
    (uiop:with-temporary-file (:stream out :pathname source :element-type '(unsigned-byte 8))
      (write-sequence header out)
      (close out)
      (when (probe-file file) (error "Refusing to replace ~A" file))
      ;; QEMU's fixed VHDX can still be an NTFS sparse file, which Hyper-V refuses.
      (uiop:run-program
       (list "powershell.exe" "-NoProfile" "-NonInteractive" "-Command"
             (format nil "$ErrorActionPreference='Stop'; New-VHD -~A -LogicalSectorSizeBytes 512 -SizeBytes ~D -Path ([Console]::ReadLine()) | Out-Null" kind bytes))
       :input (make-string-input-stream (format nil "~A~%" file)) :error-output t)
      (uiop:run-program (list (qemu-tool "qemu-io") "-f" "vhdx" "-c"
                              (format nil "write -s ~A 0 ~D" (file-namestring source) (length header))
                              "-c" "flush" file)
                        :directory (uiop:pathname-directory-pathname source) :output t))
    (format t "~&Created ~A (~D bytes, generation 0).~%" file bytes)))

(destructuring-bind (path &optional size kind) (uiop:command-line-arguments)
  (unless (member kind '(nil "dynamic") :test #'equal) (error "Expected dynamic, not ~A" kind))
  (format-sls! path (if size (ash (parse-integer size) 20) +sls-total-bytes+) (if kind "Dynamic" "Fixed")))
