;;; -*- mode: lisp; -*-
;;;; Win32 programs: strings and memory, time, and the process (exit, environment).
;;;; Part of the Win32 runtime begun in win32.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- strings and memory

(defun w-compare (a b n fold)
  "C's comparison of the octet vectors A and B (their first N bytes at most)."
  (dotimes (k n 0)
    (let ((x (if (< k (length a)) (aref a k) 0)) (y (if (< k (length b)) (aref b k) 0)))
      (when fold
        (when (<= 65 x 90) (incf x 32))
        (when (<= 65 y 90) (incf y 32)))
      (cond ((/= x y) (return (if (< x y) -1 1)))
            ((= x 0) (return 0))))))

(defun w-strcmp ()
  "Compare two C strings by unsigned byte value and return -1, 0 or 1."
  (let ((a (w-cbytes (%w-arg 0))) (b (w-cbytes (%w-arg 1)))) (w-compare a b (1+ (max (length a) (length b))) nil)))
(defun w-stricmp ()
  "Compare two C strings after folding ASCII uppercase letters to lowercase."
  (let ((a (w-cbytes (%w-arg 0))) (b (w-cbytes (%w-arg 1)))) (w-compare a b (1+ (max (length a) (length b))) t)))
(defun w-strncmp ()
  "Compare two C strings bytewise up to the requested length or a terminating NUL."
  (w-compare (w-cbytes (%w-arg 0)) (w-cbytes (%w-arg 1)) (%w-arg 2) nil))
(defun w-strnicmp ()
  "Compare at most the requested number of bytes of two C strings, ignoring ASCII letter case."
  (w-compare (w-cbytes (%w-arg 0)) (w-cbytes (%w-arg 1)) (%w-arg 2) t))

(defun w-memcmp ()
  "Compare two memory ranges as unsigned bytes including embedded zeros, returning -1, 0 or 1."
  (let ((n (%w-arg 2)))
    (if (= n 0) 0
        (let ((a (w-read (%w-arg 0) n)) (b (w-read (%w-arg 1) n)))
          (dotimes (k n 0)
            (when (/= (aref a k) (aref b k)) (return (if (< (aref a k) (aref b k)) -1 1))))))))

(defun w-memmove ()
  "Copy bytes between possibly overlapping program buffers and return the destination address."
  (let ((n (%w-arg 2)))
    (when (> n 0) (w-write (%w-arg 0) (w-read (%w-arg 1) n)))
    (%w-arg 0)))

(defun w-memset ()
  "Fill the destination range with the low byte of the second argument and return its address."
  (let ((n (%w-arg 2)))
    (when (> n 0) (w-write (%w-arg 0) (make-array n :element-type '(unsigned-byte 8) :initial-element (logand (%w-arg 1) 255))))
    (%w-arg 0)))

(defun w-strlen ()
  "Count bytes before the first NUL in the supplied C string."
  (length (w-cbytes (%w-arg 0))))

(defun w-strchr ()
  "Return the address of the first matching byte in the C string, including its terminator, or
zero."
  (let* ((s (%w-arg 0)) (b (w-cbytes s)) (c (logand (w-int 1) 255)))
    (if (= c 0) (+ s (length b)) (let ((p (position c b))) (if p (+ s p) 0)))))

(defun w-strrchr ()
  "Return the address of the last matching byte in the C string, including its terminator, or zero."
  (let* ((s (%w-arg 0)) (b (w-cbytes s)) (c (logand (w-int 1) 255)))
    (if (= c 0) (+ s (length b)) (let ((p (position c b :from-end t))) (if p (+ s p) 0)))))

(defun w-strstr ()
  "Return the address of the first occurrence of the second C string in the first, or zero."
  (let* ((s (%w-arg 0)) (p (search (w-cbytes (%w-arg 1)) (w-cbytes s)))) (if p (+ s p) 0)))

(defun w-strcpy ()
  "Copy the source C string including NUL and return the destination pointer."
  (w-put-cstring (%w-arg 0) (w-cbytes (%w-arg 1))) (%w-arg 0))

(defun w-strcat ()
  "Append the second C string at the first string's terminator and return the first pointer."
  (let ((d (%w-arg 0)))
    (w-put-cstring (+ d (length (w-cbytes d))) (w-cbytes (%w-arg 1)))
    d))

(defun w-strncpy ()
  "Copy exactly the specified byte count, padding a shorter C string with zeros but not terminating
a full buffer."
  (let* ((n (%w-arg 2)) (b (w-cbytes (%w-arg 1)))
         (v (make-array n :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace v b)
    (when (> n 0) (w-write (%w-arg 0) v))
    (%w-arg 0)))

(defun w-strdup ()
  "Allocate a separate NUL-terminated copy of the supplied C string and return its address."
  (let* ((b (w-cbytes (%w-arg 0))) (a (w-allocate (1+ (length b)))))
    (w-put-cstring a b)
    a))

(defun w-strlwr ()
  "Lowercase ASCII letters in place and return the original string pointer."
  (let ((b (w-cbytes (%w-arg 0))))
    (dotimes (k (length b)) (when (<= 65 (aref b k) 90) (incf (aref b k) 32)))
    (w-write (%w-arg 0) b)
    (%w-arg 0)))

(defun w-isspace ()
  "Return the CRT whitespace flag 8 for ASCII whitespace and zero otherwise."
  (if (w-space? (w-int 0)) 8 0))
(defun w-islower ()
  "Return the CRT lowercase flag 2 for ASCII a through z and zero otherwise."
  (if (<= 97 (w-int 0) 122) 2 0))
(defun w-isupper ()
  "Return the CRT uppercase flag 1 for ASCII A through Z and zero otherwise."
  (if (<= 65 (w-int 0) 90) 1 0))
(defun w-isdigit ()
  "Return the CRT digit flag 4 for ASCII decimal digits and zero otherwise."
  (if (<= 48 (w-int 0) 57) 4 0))
(defun w-isalpha ()
  "Return the CRT alphabetic mask #x103 for ASCII letters and zero otherwise."
  (if (or (<= 97 (w-int 0) 122) (<= 65 (w-int 0) 90)) #x103 0))
(defun w-tolower ()
  "Convert an ASCII uppercase code to lowercase and leave other integers unchanged."
  (let ((c (w-int 0))) (if (<= 65 c 90) (+ c 32) c)))
(defun w-toupper ()
  "Convert an ASCII lowercase code to uppercase and leave other integers unchanged."
  (let ((c (w-int 0))) (if (<= 97 c 122) (- c 32) c)))

(defun w-strerror ()
  "Write a description of the supplied errno to the CRT's shared error buffer and return its
address."
  (let ((a (+ +w-data+ +w-strerror+)))
    (w-put-cstring a (w-octets (case (w-int 0) (2 "No such file or directory") (9 "Bad file descriptor")
                                   (12 "Not enough space") (13 "Permission denied") (22 "Invalid argument")
                                   (t (format nil "Unknown error ~D" (w-int 0))))))
    a))

;;; ---- time

(defun w-unix-time ()
  "Return the current whole seconds since the Unix epoch."
  (- (get-universal-time) 2208988800))

(defun w-time ()
  "Return Unix time in seconds and store it as a 64-bit value if a pointer was supplied."
  (let ((now (w-unix-time)))
    (unless (eql (%w-arg 0) 0) (w-put-u64 (%w-arg 0) now))
    now))

(defun w-localtime ()
  "Decode the pointed-to Unix time, or now for NULL, into the shared struct tm using UTC and return
its address."
  (let ((time (if (eql (%w-arg 0) 0) (w-unix-time) (w-u64 (%w-arg 0))))
        (a (+ +w-data+ +w-tm+)))
    (multiple-value-bind (second minute hour date month year day) (decode-universal-time (+ time 2208988800) 0)
      (let ((b (make-array 36 :element-type '(unsigned-byte 8) :initial-element 0))
            (yday (- (floor (- (+ time 2208988800) (encode-universal-time 0 0 0 1 1 year 0)) 86400) 0)))
        (loop for v in (list second minute hour date (1- month) (- year 1900) (mod (1+ day) 7) yday 0)
              for k from 0 do (put-u32 b (* 4 k) v))
        (w-write a b)))
    a))

(defun w-filetime ()
  "Now as a FILETIME: 100 ns units since 1601."
  (* (+ (w-unix-time) 11644473600) 10000000))

;;; ---- the process

(defun w-exit-with (code)
  "End the current Windows process with the low 32 bits of CODE as its exit status."
  (process-end *w-process* (ldb (byte 32 0) code) nil)
  0)

(defun w-exit ()
  "Flush buffered files and end the current process with the CRT exit status."
  (w-close-all) (w-exit-with (w-int 0)))

(defun w-exit-running-functions ()
  "The CRT's exit (D150): calls the functions atexit registered, the last first, then ends the program."
  (let ((code (w-int 0)))
    (do () ((null (win32/exit-functions *w*)))
      (%w-call-back (pop (win32/exit-functions *w*))))
    (w-close-all)
    (w-exit-with code)))

(defun w-at-exit ()
  "Register the first argument, a function's address, to be called at exit; zero for success (D150)."
  (push (%w-arg 0) (win32/exit-functions *w*)) 0)
(defun w-on-exit ()
  "Register the first argument to be called at exit, as W-AT-EXIT, and return it."
  (push (%w-arg 0) (win32/exit-functions *w*)) (%w-arg 0))

(defun w-close-all ()
  "Persist pending writes for all streams and descriptors before process exit."
  (maphash (lambda (a file) (declare (ignore a)) (w-file-store file)) (win32/files *w*))
  (loop for file across (win32/descriptors *w*) when file do (w-file-store file)))

(defun w-abort ()
  "Report abnormal termination on stderr and end the program with status 3."
  (w-console-write (gethash (+ +w-data+ +w-iob+ 96) (win32/files *w*))
                    (w-octets (format nil "~%abnormal program termination~%")))
  (w-exit-with 3))

(defun w-amsg-exit ()
  "Print the numbered CRT runtime error on stderr and exit with status 255."
  (w-console-write (gethash (+ +w-data+ +w-iob+ 96) (win32/files *w*))
                    (w-octets (format nil "~%runtime error R60~2,'0D~%" (w-int 0))))
  (w-exit-with 255))

(defun w-string-vector (strings)
  "A NULL-terminated vector of the STRINGS in the heap, each its own block."
  (let ((v (w-allocate (* 8 (1+ (length strings))))))
    (loop for s in strings for k from 0 do (w-put-u64 (+ v (* 8 k)) (w-allocate-string s)))
    (w-put-u64 (+ v (* 8 (length strings))) 0)
    v))

(defun w-command-line (w)
  "The command line of the program W: as CreateProcess was given it, or made of its arguments (D150)."
  (or (win32/command-line w)
      (format nil "~{~A~^ ~}" (mapcar #'w-quote-argument (win32/arguments w)))))

(defun w-set-arguments ()
  "Initialize the CRT argument count, narrow and wide argument and environment vectors, and both
command lines."
  (let ((w *w*))
    (w-put-u32 (+ +w-data+ +w-argc+) (length (win32/arguments w)))
    (w-put-u64 (+ +w-data+ +w-argv+) (w-string-vector (win32/arguments w)))
    (let ((envp (w-string-vector (win32/environment w))))
      (w-put-u64 (+ +w-data+ +w-environ+) envp)
      (w-put-u64 (+ +w-data+ +w-initenv+) envp))
    (w-put-u64 (+ +w-data+ +w-acmdln+)
                (w-allocate-string (w-command-line w)))
    ;; the wide ones (D123)
    (flet ((wide (string) (let* ((o (w-wide-octets string)) (a (w-allocate (length o)))) (w-write a o) a))
           (wide-vector (strings)
             (let ((v (w-allocate (* 8 (1+ (length strings))))))
               (loop for s in strings for k from 0 do (w-put-u64 (+ v (* 8 k)) (let* ((o (w-wide-octets s)) (a (w-allocate (length o)))) (w-write a o) a)))
               (w-put-u64 (+ v (* 8 (length strings))) 0)
               v)))
      (w-put-u64 (+ +w-data+ +w-wargv+) (wide-vector (win32/arguments w)))
      (w-put-u64 (+ +w-data+ +w-wenviron+) (wide-vector (win32/environment w)))
      (w-put-u64 (+ +w-data+ +w-wcmdln+)
                  (wide (w-command-line w))))))

(defun w-getmainargs ()
  "Store the startup argument count, narrow argument vector and environment at the three supplied
addresses."
  ;; __getmainargs(&argc, &argv, &env, glob, &startinfo)
  (w-put-u32 (%w-arg 0) (w-u32 (+ +w-data+ +w-argc+)))
  (w-put-u64 (%w-arg 1) (w-u64 (+ +w-data+ +w-argv+)))
  (w-put-u64 (%w-arg 2) (w-u64 (+ +w-data+ +w-environ+)))
  0)

(defun w-getenv ()
  "Look up an environment name without regard to case and return a heap copy of its value, or zero
if absent."
  (let* ((name (w-string (%w-arg 0)))
         (entry (find-if (lambda (e) (and (> (length e) (length name)) (char= (char e (length name)) #\=)
                                          (string-equal name e :end2 (length name))))
                         (win32/environment *w*))))
    (if entry (w-allocate-string (subseq entry (1+ (length name)))) 0)))

(defun w-errno-address ()
  "Return the program address of the CRT's errno cell."
  (+ +w-data+ +w-errno+))
(defun w-iob ()
  "Return the base address of the CRT array of standard FILE objects."
  (+ +w-data+ +w-iob+))
(defun w-zero ()
  "Supply a zero result for Win32 and CRT imports implemented as no-ops."
  0)
(defun w-one ()
  "Report unconditional success for imports that expect a nonzero result."
  1)
(defun w-minus-one ()
  "Set errno to ENOENT and return -1 for the unsupported _spawnvp and _cwait calls."
  (w-errno 2) -1)
(defun w-first-argument ()
  "Pass the first argument through unchanged as the imported function's result."
  (%w-arg 0))
(defun w-controlfp ()
  "Report a fixed floating-point control word without modifying the processor state."
  #x9001F)

