;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

(defun check-utf-8-format (format)
  "Accept the default DJOS encoding and its UTF-8 aliases."
  (unless (member format '(:default :utf-8 :utf8) :test #'string-equal)
    (error "Unsupported external format ~S" format)))

(defun octets-to-string (octets &key (external-format :default) (start 0) end)
  "Decode a UTF-8 byte range, rejecting malformed sequences rather than using the file reader's fallback."
  (check-utf-8-format external-format)
  (check-type octets vector)
  (let ((limit (or end (length octets))) (data (%octet-data octets)))
    (unless (<= 0 start limit (length octets))
      (error "Invalid octet range ~D to ~D" start limit))
    (let ((text (make-string (- limit start))))
      (let next ((i start) (j 0))
        (cond ((= i limit) (if (= j (length text)) text (subseq text 0 j)))
              ;; most text is ASCII in an octet vector: no call for those (D231)
              ((and data (< (%octet-ref data i) #x80))
               (setf (schar text j) (code-char (%octet-ref data i)))
               (next (+ i 1) (+ j 1)))
              (t (multiple-value-bind (char width) (utf-8-decode-at octets i limit)
                   (unless (and char
                                (<= (case width (1 0) (2 #x80) (3 #x800) (4 #x10000))
                                    (char-code char) (if (= width 1) #x7f #x10ffff))
                                (not (<= #xd800 (char-code char) #xdfff)))
                     (error "Invalid UTF-8 sequence at byte ~D" i))
                   (setf (char text j) char)
                   (next (+ i width) (1+ j)))))))))

(defun string-to-octets (string &key (external-format :default) (start 0) end null-terminate)
  "Encode the selected character range in UTF-8, optionally appending a zero byte."
  (check-utf-8-format external-format)
  (check-type string string)
  (let ((text (if (and (zerop start) (null end)) string (subseq string start end))))
    (utf-8-octets (if null-terminate (concatenate 'string text (string #\Null)) text))))

;;; ---- the environment of Lisp: no process hands it down, so each boot starts one

(defvar *environment* '() "The environment variables: (name . value), both strings.")

(defun posix-getenv (name)
  "The value of the environment variable NAME, a string, or NIL."
  (cdr (assoc name *environment* :test #'string=)))

(defun set-environment-variable (name value)
  "Gives the environment variable NAME the string VALUE; VALUE."
  (setf *environment* (acons name value (remove name *environment* :key #'car :test #'string=)))
  value)

(defun posix-environ ()
  "The environment variables as strings NAME=VALUE."
  (mapcar (lambda (entry) (format nil "~A=~A" (car entry) (cdr entry))) *environment*))

(defun start-environment ()
  "Sets the variables a boot starts with, once its disks are mounted: XDG_CONFIG_HOME when the host's configuration
directory is there (run-qemu.ps1 -ConfigDirectory).  Without it UIOP uses .config/ in the home directory."
  (when (assoc "/config/" *mounts* :test #'string-equal)
    (set-environment-variable "XDG_CONFIG_HOME" "/config")))

(let ((package (or (find-package "SB-EXT") (make-package "SB-EXT" :use nil)))
      (symbols '(octets-to-string string-to-octets posix-environ posix-getenv)))
  (import symbols package)
  (export symbols package))
