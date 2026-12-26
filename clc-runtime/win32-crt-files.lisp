;;; -*- mode: lisp; -*-
;;;; The C runtime's descriptors, files and directories (D150; split from win32-crt.lisp): _open and its kin, paths,
;;;; file status, and _findfirst.

(in-package "DJOS-SYSTEM")

;;; ---- descriptors, files and directories

(defun w-set-fd (fd file)
  "Make descriptor FD, whose old file was let go, FILE; a standard one is the standard handle too, for the
programs started after."
  (let ((table (win32/descriptors *w*)))
    (do () ((< fd (length table))) (vector-push-extend nil table))
    (setf (aref table fd) (w-file-keep file))
    (when (< fd 3) (setf (nth fd (win32/standard *w*)) (w-file-handle file)))
    fd))
(define-win32 w-dup2 ("ucrtbase.dll" "_dup2" "dup2") ((from :int) (to :int)) "Make descriptor TO the file of FROM."
  (let ((file (w-fd from)))
    (cond ((null file) (w-errno 9) -1)
          ((= from to) 0)
          (t (let ((old (w-fd to))
                   (stream (and (< to 3) (+ +w-data+ +w-iob+ (* 48 to)))))
               (w-set-fd to file)
               (when stream (setf (gethash stream (win32/files *w*)) file))
               (when old (w-file-drop old))
               0)))))
(define-win32 w-pipe ("ucrtbase.dll" "_pipe") (result) "Make a pipe and store its two descriptors."
  (multiple-value-bind (reader writer) (w-make-pipe)
    (w-put-u32 result (w-new-fd reader))
    (w-put-u32 (+ result 4) (w-new-fd writer))
    0))
(define-win32 w-get-osfhandle ("ucrtbase.dll" "_get_osfhandle") ((fd :int)) "A descriptor's handle, or -1."
  (let ((file (w-fd fd))) (if file (w-file-handle file) (progn (w-errno 9) +w-invalid-handle+))))
(define-win32 w-open-osfhandle ("ucrtbase.dll" "_open_osfhandle") (handle) "A descriptor of a handle, or -1."
  (let ((file (w-handle-file handle))) (if file (w-new-fd file) (progn (w-errno 9) -1))))
(define-win32 w-lseeki64 ("ucrtbase.dll" "_lseeki64") ((fd :int) offset (whence :int)) "Move a descriptor."
  (let ((file (w-fd fd))) (if file (w-file-seek file (w-s64 offset) whence) -1)))
(define-win32 w-tell ("ucrtbase.dll" "_telli64" "_tell") ((fd :int)) "A descriptor's position."
  (let ((file (w-fd fd))) (if file (w-file/position file) -1)))
(define-win32 w-filelength ("ucrtbase.dll" "_filelength" "_filelengthi64") ((fd :int)) "The size of a descriptor's file."
  (let ((file (w-fd fd))) (if file (w-file-length file) -1)))
(define-win32 w-wopen ("ucrtbase.dll" "_wopen") ((name :wide) (flags :int)) "Open a file by its wide name: a descriptor, or -1."
  (w-open-name name flags))
(define-win32-both w-sopen-s ("ucrtbase.dll" ("_sopen_s") ("_wsopen_s")) (result (name :text) (flags :int))
  "Open a file into *RESULT: zero, or errno with -1 there."
  (let ((fd (w-open-name name flags)))
    (w-put-u32 result (ldb (byte 32 0) fd))
    (if (< fd 0) (w-u32 (w-errno-address)) 0)))
(defun w-open-name (name flags)
  "_open's work for the file NAME with the CRT's FLAGS: a descriptor, or -1 with errno."
  (let* ((there (w-find-file name))
         (mode (cond ((logtest flags #x200) (if (logtest flags 2) "w+" "w"))
                     ((logtest flags 8) "a")
                     ((logtest flags 3) (if there "r+" "w+"))
                     (t "r")))
         (file (if (and (null there) (logtest flags 3) (not (logtest flags #x100)))
                   (progn (w-errno 2) nil)
                   (w-file-open name mode))))
    (if file (w-new-fd file) -1)))

(defun w-crt-result (success error)
  "Zero when SUCCESS is one, a BOOL's truth, else -1 with errno ERROR."
  (if (eql success 1) 0 (progn (w-errno error) -1)))
(define-win32 w-wunlink ("ucrtbase.dll" "_wunlink" "_wremove") ((name :wide)) "Delete a file." (w-crt-result (w-delete name) 2))
(define-win32-both w-rename ("ucrtbase.dll" ("rename") ("_wrename")) ((from :text) (to :text)) "Rename a file or directory." (w-crt-result (w-move from to nil) 13))
(define-win32-both w-mkdir ("ucrtbase.dll" ("_mkdir" "mkdir") ("_wmkdir")) ((name :text)) "Make a directory." (w-crt-result (w-make-directory name) 17))
(define-win32-both w-rmdir ("ucrtbase.dll" ("_rmdir" "rmdir") ("_wrmdir")) ((name :text)) "Remove an empty directory." (w-crt-result (w-remove-directory-named name) 41))
(define-win32-both w-chdir ("ucrtbase.dll" ("_chdir" "chdir") ("_wchdir")) ((name :text)) "Change the working directory." (w-crt-result (w-change-directory name) 2))
(define-win32-both w-access ("ucrtbase.dll" ("_access" "access") ("_waccess")) ((name :text)) "Zero when a file or directory is there." (if (w-find-path name) 0 (progn (w-errno 2) -1)))
(define-win32 w-wgetcwd ("ucrtbase.dll" "_wgetcwd") (buffer (size :int)) "The working directory; a null buffer gets a new one."
  (let ((path (w-windows-path (win32/cwd *w*))))
    (cond ((= buffer 0) (w-new-text path t)) ((< (length path) size) (w-put-wstring buffer path) buffer) (t (w-errno 34) 0))))
(define-win32-both w-fullpath ("ucrtbase.dll" ("_fullpath") ("_wfullpath")) (buffer (name :text) size) "A path made absolute; a null buffer gets a new one."
  (let ((path (w-full-path name)))
    (cond ((= buffer 0) (w-new-text path wide?)) ((< (length path) size) (w-put-text buffer path wide?) buffer) (t 0))))
(define-win32-both w-splitpath ("ucrtbase.dll" ("_splitpath") ("_wsplitpath")) ((path :text) drive directory name extension)
  "A path's drive, directory, name and extension, each stored unless its pointer is null."
  (let* ((colon (if (and (> (length path) 1) (char= (char path 1) #\:)) 2 0))
         (slash (position-if (lambda (c) (find c "\\/")) path :from-end t))
         (start (if slash (1+ slash) colon))
         (dot (or (position #\. path :from-end t :start start) (length path))))
    (mapc (lambda (entry)
            (destructuring-bind (address from to) entry
              (unless (= address 0) (w-put-text address (subseq path from to) wide?))))
          (list (list drive 0 colon) (list directory colon start) (list name start dot) (list extension dot (length path))))
    0))

(defun w-put-stat (address layout key directory size console)
  "Write struct _stat64 (LAYOUT :WIDE-SIZE) or _stat64i32 at ADDRESS; zero."
  (let* ((big (eq layout :wide-size)) (b (make-array (if big 56 48) :element-type '(unsigned-byte 8) :initial-element 0))
         (date (if key (path-date key) 0)) (time (if (= date 0) 0 (- date 2208988800))))
    (put-u16 b 6 (cond (console #x2000) (directory #x41FF) (t #x81B6)))
    (put-u16 b 8 1)
    (if big (put-u64 b 24 size) (put-u32 b 20 (ldb (byte 32 0) size)))
    (dolist (o (if big '(32 40 48) '(24 32 40))) (put-u64 b o time))
    (w-write address b)
    0))
(defun w-stat-named (name address layout)
  "stat of the Windows path NAME: zero, or -1 with ENOENT."
  (multiple-value-bind (key directory) (w-find-path name)
    (cond ((null key) (w-errno 2) -1)
          (t (w-put-stat address layout key directory (if directory 0 (or (path-file-size key) 0)) nil)))))
(define-win32-both w-stat64 ("ucrtbase.dll" ("_stat64" "_stati64") ("_wstat64" "_wstati64")) ((name :text) result) "A file's status, its size in 64 bits."
  (w-stat-named name result :wide-size))
(define-win32-both w-stat ("ucrtbase.dll" ("_stat64i32" "_stat") ("_wstat64i32" "_wstat")) ((name :text) result) "A file's status."
  (w-stat-named name result :narrow-size))
(defun w-stat-fd (fd address layout)
  "fstat: zero, or -1 with EBADF."
  (let ((file (w-fd fd)))
    (cond ((null file) (w-errno 9) -1)
          (t (w-put-stat address layout (w-file/key file) nil (w-file-length file) (w-file/console file))))))
(define-win32 w-fstat64 ("ucrtbase.dll" "_fstat64" "_fstati64") ((fd :int) result) "A descriptor's status, its size in 64 bits." (w-stat-fd fd result :wide-size))
(define-win32 w-fstat ("ucrtbase.dll" "_fstat64i32" "_fstat") ((fd :int) result) "A descriptor's status." (w-stat-fd fd result :narrow-size))

(defun w-put-finddata (address entry wide? layout)
  "Write struct __finddata64_t (LAYOUT :WIDE-SIZE) or __finddata64i32_t for ENTRY (W-FIND-ENTRIES)."
  (destructuring-bind (name key directory) entry
    (let* ((big (eq layout :wide-size)) (b (make-array 40 :element-type '(unsigned-byte 8) :initial-element 0))
           (date (path-date key)) (time (if (= date 0) 0 (- date 2208988800))) (size (if directory 0 (or (path-file-size key) 0))))
      (put-u32 b 0 (if directory 16 32))
      (dolist (o '(8 16 24)) (put-u64 b o time))
      (if big (put-u64 b 32 size) (put-u32 b 32 (ldb (byte 32 0) size)))
      (w-write address b 0 (if big 40 36))
      (w-put-text (+ address (if big 40 36)) name wide?)
      0)))
(defun w-find-first-data (pattern address wide? layout)
  "_findfirst: a search's handle, or -1 with ENOENT."
  (let ((entries (w-find-entries pattern)))
    (cond ((null entries) (w-errno 2) -1)
          (t (w-put-finddata address (first entries) wide? layout) (w-add-handle (list :find (rest entries)))))))
(defun w-find-next-data (handle address wide? layout)
  "_findnext: zero, or -1 with ENOENT after the last."
  (let ((search (w-handle-object handle)))
    (if (and (consp search) (second search)) (w-put-finddata address (pop (second search)) wide? layout) (progn (w-errno 2) -1))))
(define-win32-both w-findfirst64 ("ucrtbase.dll" ("_findfirst64") ("_wfindfirst64")) ((pattern :text) result) "Begin a search." (w-find-first-data pattern result wide? :wide-size))
(define-win32-both w-findnext64 ("ucrtbase.dll" ("_findnext64") ("_wfindnext64")) (handle result) "Go on with a search." (w-find-next-data handle result wide? :wide-size))
(define-win32-both w-findfirst ("ucrtbase.dll" ("_findfirst64i32" "_findfirst") ("_wfindfirst64i32" "_wfindfirst")) ((pattern :text) result) "Begin a search." (w-find-first-data pattern result wide? :narrow-size))
(define-win32-both w-findnext ("ucrtbase.dll" ("_findnext64i32" "_findnext") ("_wfindnext64i32" "_wfindnext")) (handle result) "Go on with a search." (w-find-next-data handle result wide? :narrow-size))
(define-win32 w-findclose ("ucrtbase.dll" "_findclose") (handle) "End a search." (w-close-handle-value handle) 0)
