;;; -*- mode: lisp; -*-
;;;; The C runtime's view of the process (D150; split from win32-crt.lisp): the environment, _spawn, system and _popen,
;;;; start-up and exit, the variables of the data page, the locale, and aligned memory.

(in-package "DJOS-SYSTEM")

;;; ---- the environment, starting programs

(define-win32 w-wgetenv ("ucrtbase.dll" "_wgetenv") ((name :wide)) "An environment variable's value, a copy, or zero."
  (let ((value (w-environment-value name))) (if value (w-new-text value t) 0)))
(define-win32-both w-putenv ("ucrtbase.dll" ("_putenv" "putenv") ("_wputenv")) ((entry :text)) "Set NAME=value, or remove NAME=."
  (let ((equals (position #\= entry)))
    (cond ((null equals) -1)
          (t (w-set-environment-value (subseq entry 0 equals) (and (< (1+ equals) (length entry)) (subseq entry (1+ equals)))) 0))))
(define-win32-both w-putenv-s ("ucrtbase.dll" ("_putenv_s") ("_wputenv_s")) ((name :text) (value :text)) "Set an environment variable, or remove it for an empty value."
  (w-set-environment-value name (and (string/= value "") value)) 0)

(defun w-standard-files ()
  "The W-FILEs a child inherits: the running program's standard handles'."
  (mapcar (lambda (h) (let ((o (w-handle-object h))) (if (w-file? o) o (make-w-file nil :null)))) (win32/standard *w*)))
(defun w-await (process)
  "Wait for the child PROCESS to end; its exit code as an int."
  (w-wait-for (list process) nil nil)
  (w-s32 (w-exit-code process)))
(defun w-spawn-words (mode name words environment search?)
  "_spawn's work: run the program NAME with the argument WORDS, argv[0] first, joined by spaces as the C
runtime does.  MODE 0 waits and gives the exit code, 2 ends this program with it, others give the handle; -1
with errno when it does not start."
  (let* ((path (w-search-path name (if search? (w-search-directories) '(".")) ".exe"))
         (child (and path (w-spawn path (format nil "~{~A~^ ~}" words) (win32/cwd *w*)
                                   (or environment (win32/environment *w*)) (w-standard-files)))))
    (cond ((null child) (w-errno (if path 8 2)) -1)
          ((= mode 0) (w-await child))
          ((= mode 2) (let ((code (w-await child))) (w-close-all) (w-exit-with code) :ended))
          (t (w-add-handle child)))))
(defun w-pointer-strings (address wide?)
  "The strings of the NULL-terminated vector of pointers at ADDRESS."
  (do ((k 0 (1+ k)) (strings '())) (nil)
    (let ((p (w-u64 (+ address (* 8 k)))))
      (when (= p 0) (return (nreverse strings)))
      (push (w-text p wide?) strings))))
(defun w-listed-strings (first wide?)
  "The strings among the call's arguments from the one numbered FIRST to a null pointer."
  (do ((k first (1+ k)) (strings '())) ((= (%w-arg k) 0) (nreverse strings))
    (push (w-text (%w-arg k) wide?) strings)))
(define-win32-both w-spawnv ("ucrtbase.dll" ("_spawnv" "spawnv") ("_wspawnv")) ((mode :int) (name :text) words) "Run a program with a vector of arguments."
  (w-spawn-words mode name (w-pointer-strings words wide?) nil nil))
(define-win32-both w-spawnvp ("ucrtbase.dll" ("_spawnvp" "spawnvp") ("_wspawnvp")) ((mode :int) (name :text) words) "Run a program looked for on PATH."
  (w-spawn-words mode name (w-pointer-strings words wide?) nil t))
(define-win32-both w-spawnve ("ucrtbase.dll" ("_spawnve" "spawnve") ("_wspawnve")) ((mode :int) (name :text) words environment) "Run a program with an environment."
  (w-spawn-words mode name (w-pointer-strings words wide?) (and (/= environment 0) (w-pointer-strings environment wide?)) nil))
(define-win32-both w-spawnvpe ("ucrtbase.dll" ("_spawnvpe") ("_wspawnvpe")) ((mode :int) (name :text) words environment) "Run a program looked for on PATH with an environment."
  (w-spawn-words mode name (w-pointer-strings words wide?) (and (/= environment 0) (w-pointer-strings environment wide?)) t))
(define-win32-both w-spawnl ("ucrtbase.dll" ("_spawnl") ("_wspawnl")) ((mode :int) (name :text)) "Run a program with the arguments listed."
  (w-spawn-words mode name (w-listed-strings 2 wide?) nil nil))
(define-win32-both w-spawnlp ("ucrtbase.dll" ("_spawnlp") ("_wspawnlp")) ((mode :int) (name :text)) "Run a program looked for on PATH with the arguments listed."
  (w-spawn-words mode name (w-listed-strings 2 wide?) nil t))
(define-win32-both w-execv ("ucrtbase.dll" ("_execv" "execv") ("_wexecv")) ((name :text) words) "End this program with another's exit code."
  (w-spawn-words 2 name (w-pointer-strings words wide?) nil nil))
(define-win32-both w-execvp ("ucrtbase.dll" ("_execvp" "execvp") ("_wexecvp")) ((name :text) words) "End this program with that of another looked for on PATH."
  (w-spawn-words 2 name (w-pointer-strings words wide?) nil t))
(define-win32 w-cwait ("ucrtbase.dll" "_cwait") (status handle) "Wait for a started program and store its exit code; its handle, or -1."
  (let ((process (w-handle-object handle)))
    (cond ((not (process? process)) (w-errno 10) -1)
          (t (w-put-when status (w-await process)) handle))))

(defun w-command-process (command files)
  "The child that runs COMMAND: COMSPEC's program with /c, or without one the program that COMMAND begins
with; NIL when neither is there."
  (let* ((shell (w-find-shell)) (path (or shell (w-find-program command))))
    (and path (w-spawn path (if shell (format nil "~A /c ~A" (w-quote-argument shell) command) command)
                       (win32/cwd *w*) (win32/environment *w*) files))))
(defun w-find-shell ()
  "The full path of the command interpreter, or NIL when it is not there."
  (let ((name (w-environment-value "COMSPEC"))) (and name (w-find-file name) (w-full-path name))))
(define-win32-both w-system ("ucrtbase.dll" ("system") ("_wsystem")) ((command :text)) "Run a command and wait: its exit code; for a null pointer, whether there is a shell."
  (cond ((null command) (w-truth (w-find-shell)))
        (t (maphash (lambda (a file) (declare (ignore a)) (w-file-store file)) (win32/files *w*))
           (let ((child (w-command-process command (w-standard-files))))
             (if child (w-await child) (progn (w-errno 2) 1))))))
(define-win32-both w-popen ("ucrtbase.dll" ("_popen" "popen") ("_wpopen")) ((command :text) (mode :text)) "Run a command with a pipe from its output or to its input: the pipe's stream."
  (multiple-value-bind (reader writer) (w-make-pipe)
    (destructuring-bind (in out err) (w-standard-files)
      (let* ((read? (find #\r mode))
             (child (w-command-process command (if read? (list in writer err) (list reader out err)))))
        (cond ((null child) 0)
              (t (let ((stream (w-new-stream (if read? reader writer))))
                   (setf (gethash stream (win32/handles *w*)) child)
                   stream)))))))
(define-win32 w-pclose ("ucrtbase.dll" "_pclose" "pclose") (stream) "Close a command's pipe and wait for it: its exit code."
  (let ((child (gethash stream (win32/handles *w*))))
    (cond ((null child) (w-errno 9) -1)
          (t (remhash stream (win32/handles *w*)) (w-fclose) (w-await child)))))

;;; ---- start-up, exit and settings

(defun w-run-exit-functions ()
  "Call the functions registered for exit, the last first."
  (do () ((null (win32/exit-functions *w*))) (%w-call-back (pop (win32/exit-functions *w*)))))
(define-win32 w-cexit ("ucrtbase.dll" :callback "_cexit") () "Do what exit does without ending the program." (w-run-exit-functions) (w-close-all) 0)
(define-win32 w-c-exit ("ucrtbase.dll" "_c_exit") () "Store the files." (w-close-all) 0)
(define-win32 w-crt-at-exit ("ucrtbase.dll" "_crt_atexit") (function) "Register a function for exit." (push function (win32/exit-functions *w*)) 0)
(define-win32 w-register-onexit ("ucrtbase.dll" "_register_onexit_function") (nil function) "Register a module's function for exit."
  (push function (win32/exit-functions *w*)) 0)
(define-win32 w-initterm-e ("ucrtbase.dll" :callback "_initterm_e") (start end) "Call the functions of a table until one fails: its result, or zero."
  (do ((a start (+ a 8))) ((>= a end) 0)
    (let* ((function (w-u64 a)) (result (if (= function 0) 0 (ldb (byte 32 0) (%w-call-back function)))))
      (when (/= result 0) (return result)))))
(define-win32 w-crt-nothing ("ucrtbase.dll" "_initialize_narrow_environment" "_initialize_onexit_table" "_execute_onexit_table" "_set_fmode"
                             "_set_new_mode" "_set_new_handler" "_configthreadlocale" "_register_thread_local_exe_atexit_callback" "_crt_at_quick_exit" "_controlfp_s"
                             "_callnewh" "_set_invalid_parameter_handler" "_set_error_mode" "_set_abort_behavior" "_CrtSetReportMode" "_flushall"
                             "fegetround" "fesetround" "_clearfp" "_statusfp" "_XcptFilter")
    () "Zero: a setting taken as it is, or no thread." 0)
(define-win32 w-seh-filter ("ucrtbase.dll" "_seh_filter_exe" "_seh_filter_dll") () "Go on looking for a handler." 0)
(define-win32 w-set-terminate ("ucrtbase.dll" "set_terminate") (function) "Set what terminate calls; what it called before."
  (let ((old (gethash :terminate (win32/handles *w*) 0))) (setf (gethash :terminate (win32/handles *w*)) function) old))
(define-win32 w-get-terminate ("ucrtbase.dll" "_get_terminate") () "What terminate calls, or zero." (gethash :terminate (win32/handles *w*) 0))
(define-win32 w-terminate-call ("ucrtbase.dll" :callback "terminate") () "Call set_terminate's function, and end the program if it returns."
  (let ((function (w-get-terminate))) (when (/= function 0) (%w-call-back function)) (w-abort)))
(define-win32 w-terminate ("ucrtbase.dll" "_invalid_parameter_noinfo_noreturn" "_purecall") () "End the program as abort does." (w-abort))
(define-win32 w-invalid-parameter ("ucrtbase.dll" "_invalid_parameter_noinfo") () "Set EINVAL." (w-errno 22) 0)
(define-win32 w-set-errno ("ucrtbase.dll" "_set_errno") ((n :int)) "Set errno." (w-errno n) 0)
(define-win32 w-get-errno ("ucrtbase.dll" "_get_errno") (result) "Store errno." (w-put-u32 result (w-u32 (w-errno-address))) 0)
(define-win32 w-doserrno ("ucrtbase.dll" "__doserrno") () "Errno's address serves as _doserrno's." (w-errno-address))
(define-win32 w-p-argv ("ucrtbase.dll" "__p___argv") () "__argv's address." (+ +w-data+ +w-argv+))
(define-win32 w-p-environ ("ucrtbase.dll" "__p__environ") () "_environ's address." (+ +w-data+ +w-environ+))
(define-win32 w-p-wenviron ("ucrtbase.dll" "__p__wenviron") () "_wenviron's address." (+ +w-data+ +w-wenviron+))
(define-win32 w-p-fmode ("ucrtbase.dll" "__p__fmode") () "_fmode's address." (+ +w-data+ +w-fmode+))
(define-win32 w-p-commode ("ucrtbase.dll" "__p__commode") () "_commode's address." (+ +w-data+ +w-commode+))
(define-win32 w-p-acmdln ("ucrtbase.dll" "__p__acmdln") () "_acmdln's address." (+ +w-data+ +w-acmdln+))
(define-win32 w-p-wcmdln ("ucrtbase.dll" "__p__wcmdln") () "_wcmdln's address." (+ +w-data+ +w-wcmdln+))
(define-win32 w-initial-environment ("ucrtbase.dll" "_get_initial_narrow_environment") () "The narrow environment's vector." (w-u64 (+ +w-data+ +w-environ+)))
(define-win32 w-winmain-line ("ucrtbase.dll" "_get_narrow_winmain_command_line") () "The narrow command line." (w-u64 (+ +w-data+ +w-acmdln+)))
(define-win32 w-winmain-line-wide ("ucrtbase.dll" "_get_wide_winmain_command_line") () "The wide command line." (w-u64 (+ +w-data+ +w-wcmdln+)))
(define-win32 w-wgetmainargs ("msvcrt.dll" "__wgetmainargs") (argc argv environment) "Store the argument count, the wide arguments and the wide environment."
  (w-put-u32 argc (w-u32 (+ +w-data+ +w-argc+)))
  (w-put-u64 argv (w-u64 (+ +w-data+ +w-wargv+)))
  (w-put-u64 environment (w-u64 (+ +w-data+ +w-wenviron+)))
  0)
(setq *w-more-functions* (list* '("msvcrt.dll" "_commode" :data #x748) '("msvcrt.dll" "_wcmdln" :data #x710) '("msvcrt.dll" "__wargv" :data #x700)
                                '("msvcrt.dll" "_wenviron" :data #x708) *w-more-functions*))

(defun w-cached (key make)
  "The program's address kept under KEY, made by MAKE the first time."
  (or (gethash key (win32/handles *w*)) (setf (gethash key (win32/handles *w*)) (funcall make))))
(define-win32-both w-setlocale ("ucrtbase.dll" ("setlocale") ("_wsetlocale")) () "The only locale is C."
  (w-cached (if wide? :wide-locale :locale) (lambda () (w-new-text "C" wide?))))
(define-win32 w-localeconv ("ucrtbase.dll" "localeconv") () "The C locale's struct lconv."
  (w-cached :lconv (lambda ()
                     (let ((address (w-allocate 152 t)) (empty (w-new-text "" nil)) (wide (w-new-text "" t)))
                       (dotimes (k 10) (w-put-u64 (+ address (* 8 k)) (if (= k 0) (w-new-text "." nil) empty)))
                       (w-put-u64 (+ address 80) #x7F7F7F7F7F7F7F7F)
                       (dotimes (k 8) (w-put-u64 (+ address 88 (* 8 k)) (if (= k 0) (w-new-text "." t) wide)))
                       address))))
(define-win32 w-lc-codepage ("ucrtbase.dll" "___lc_codepage_func") () "The C locale's code page, UTF-8." 65001)
(define-win32 w-lc-collate-codepage ("ucrtbase.dll" "___lc_collate_cp_func") () "The C locale's code page for order, UTF-8." 65001)
(define-win32 w-lc-names ("ucrtbase.dll" "___lc_locale_name_func") () "The six categories' locale names, null pointers: all are C."
  (w-cached :locale-names (lambda () (w-allocate 48 t))))
(define-win32 w-pctype ("ucrtbase.dll" "__pctype_func") () "The types of the characters 0 to 255, 16 bits each; EOF's zero comes before them."
  (w-cached :pctype (lambda ()
                      (let ((b (make-array 514 :element-type '(unsigned-byte 8) :initial-element 0)) (address (w-allocate 514)))
                        (dotimes (c 128) (put-u16 b (+ 2 (* 2 c)) (w-character-type c)))
                        (w-write address b)
                        (+ address 2)))))
(define-win32 w-mb-cur-max ("ucrtbase.dll" "___mb_cur_max_func") () "A character has at most four bytes." 4)

(define-win32 w-aligned-malloc ("ucrtbase.dll" "_aligned_malloc") (size alignment) "Allocate aligned: a block whose address is kept with the aligned one."
  (let* ((block (w-allocate (+ size alignment))) (address (* alignment (ceiling block alignment))))
    (cond ((= block 0) 0)
          (t (unless (= address block) (setf (gethash address (win32/reservations *w*)) (list block))) address))))
(define-win32 w-aligned-free ("ucrtbase.dll" "_aligned_free") (address) "Free an aligned block."
  (let ((block (gethash address (win32/reservations *w*))))
    (cond ((consp block) (remhash address (win32/reservations *w*)) (w-free (first block))) (t (w-free address)))))
(define-win32 w-msize ("ucrtbase.dll" "_msize") (address) "A block's size." (or (gethash address (win32/blocks *w*)) +w-invalid-handle+))
(define-win32 w-bsearch ("ucrtbase.dll" :callback "bsearch") (key base count size compare) "Find KEY in a sorted array: the element's address, or zero."
  (let next ((low 0) (high count))
    (if (>= low high)
        0
        (let* ((middle (floor (+ low high) 2)) (at (+ base (* middle size))) (order (w-s32 (%w-call-back compare key at))))
          (cond ((= order 0) at) ((< order 0) (next low middle)) (t (next (1+ middle) high)))))))
