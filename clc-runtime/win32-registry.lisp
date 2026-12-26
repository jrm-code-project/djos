;;; -*- mode: lisp; -*-
;;;; ADVAPI32's registry (D123; split from win32-gui.lisp), kept in *W-REGISTRY*: its functions, and
;;;; WIN32-REGISTRY-SET and WIN32-REGISTRY-VALUE for Lisp.

(in-package "DJOS-SYSTEM")

(defun w-root-key (handle)
  "Return the full registry root name for a predefined 32-bit key HANDLE, or NIL."
  (case handle
    (#x80000000 "HKEY_CLASSES_ROOT") (#x80000001 "HKEY_CURRENT_USER") (#x80000002 "HKEY_LOCAL_MACHINE")
    (#x80000003 "HKEY_USERS") (t nil)))

(defun w-key-path (handle)
  "Resolve a predefined or open registry key HANDLE to its path, or NIL for other handles."
  (or (w-root-key (ldb (byte 32 0) handle))
      (let ((object (w-object handle))) (and (consp object) (eq (car object) :key) (cdr object)))))

(defun w-registry-path (key)
  "KEY (\"HKCU\\\\Software\\\\...\" or the full root's name) as the registry's table has it."
  (let* ((key (string-upcase (string-right-trim "\\" key)))
         (slash (position #\\ key))
         (root (subseq key 0 (or slash (length key)))))
    (concatenate 'string
                 (cond ((string= root "HKCU") "HKEY_CURRENT_USER") ((string= root "HKLM") "HKEY_LOCAL_MACHINE") (t root))
                 (if slash (subseq key slash) ""))))

(defun w-reg-open (create)
  "Open a registry subkey and write its handle, making missing keys and reporting disposition in
CREATE mode."
  ;; RegOpenKeyExW (key, subkey, options, sam, &result) / RegCreateKeyExW (key, subkey, 0, class,
  ;; options, sam, security, &result, &disposition)
  (let ((base (w-key-path (%w-arg 0))))
    (if (null base)
        6                               ; ERROR_INVALID_HANDLE
        (let* ((sub (if (= (%w-arg 1) 0) "" (w-wstring (%w-arg 1))))
               (path (w-registry-path (if (string= sub "") base (concatenate 'string base "\\" sub))))
               (exists (gethash path *w-registry*)))
          (cond ((or exists create)
                 (unless exists (setf (gethash path *w-registry*) (make-hash-table :test 'equal)))
                 (w-put-u64 (%w-arg (if create 7 4)) (w-new-handle (cons :key path)))
                 (when (and create (/= (%w-arg 8) 0)) (w-put-u32 (%w-arg 8) (if exists 2 1)))
                 0)
                (t 2))))))                ; ERROR_FILE_NOT_FOUND

(defun w-reg-open-key ()
  "Open an existing registry subkey without creating it; return a Windows error code or zero."
  (w-reg-open nil))
(defun w-reg-create-key ()
  "Open or create the requested registry key and optionally report whether it already existed."
  (w-reg-open t))
(defun w-reg-close-key ()
  "Drop the open registry handle without deleting the key or its values."
  (remhash (%w-arg 0) (w-gui/handles (current-w-gui))) 0)

(defun w-reg-query-value ()
  "Report a registry value's type and byte count, copying data on request or returning
ERROR_MORE_DATA if too small."
  ;; RegQueryValueExW (key, name, reserved, &type, data, &size)
  (let* ((path (w-key-path (%w-arg 0)))
         (values (and path (gethash path *w-registry*)))
         (entry (and values (gethash (string-upcase (if (= (%w-arg 1) 0) "" (w-wstring (%w-arg 1)))) values))))
    (cond ((null path) 6)
          ((null entry) 2)
          (t (let* ((octets (cdr entry)) (size-at (%w-arg 5)) (room (if (= size-at 0) 0 (w-u32 size-at))))
               (unless (= (%w-arg 3) 0) (w-put-u32 (%w-arg 3) (car entry)))
               (cond ((= (%w-arg 4) 0) (unless (= size-at 0) (w-put-u32 size-at (length octets))) 0)
                     ((< room (length octets)) (w-put-u32 size-at (length octets)) 234) ; ERROR_MORE_DATA
                     (t (w-write (%w-arg 4) octets) (w-put-u32 size-at (length octets)) 0)))))))

(defun w-reg-set-value ()
  "Store the caller's type and raw bytes under the case-insensitive value name, using the empty name
for NULL."
  ;; RegSetValueExW (key, name, reserved, type, data, size)
  (let* ((path (w-key-path (%w-arg 0)))
         (values (and path (gethash path *w-registry*))))
    (if (null values)
        6
        (progn (setf (gethash (string-upcase (if (= (%w-arg 1) 0) "" (w-wstring (%w-arg 1)))) values)
                     (cons (w-uint 3) (if (= (w-uint 5) 0) (make-array 0 :element-type '(unsigned-byte 8))
                                           (w-read (%w-arg 4) (w-uint 5)))))
               0))))

(defun win32-registry-set (key name value)
  "Sets the registry value NAME of KEY (\"HKCU\\\\Software\\\\...\"; made when missing) to VALUE: an
integer (REG_DWORD), a string (REG_SZ) or octets (REG_BINARY)."
  (let* ((path (w-registry-path key))
         (values (or (gethash path *w-registry*) (setf (gethash path *w-registry*) (make-hash-table :test 'equal)))))
    (setf (gethash (string-upcase name) values)
          (etypecase value
            (integer (let ((b (make-array 4 :element-type '(unsigned-byte 8)))) (put-u32 b 0 (ldb (byte 32 0) value)) (cons 4 b)))
            (string (cons 1 (w-wide-octets value)))
            (vector (cons 3 (coerce value '(vector (unsigned-byte 8)))))))
    value))

(defun win32-registry-value (key name)
  "The registry value NAME of KEY: an integer for REG_DWORD, a string for REG_SZ, else octets; NIL
when there is none.  Its type is the second value."
  (let* ((values (gethash (w-registry-path key) *w-registry*))
         (entry (and values (gethash (string-upcase name) values))))
    (when entry
      (let ((octets (cdr entry)))
        (values (case (car entry)
                  (4 (little-endian-u32 octets 0))
                  ((1 2) (let ((s (make-string-output-stream)))
                           (do ((i 0 (+ i 2))) ((or (>= (1+ i) (length octets)) (= (u16 octets i) 0)))
                             (write-char (code-char (u16 octets i)) s))
                           (get-output-stream-string s)))
                  (t octets))
                (car entry))))))
