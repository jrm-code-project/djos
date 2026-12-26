;;; -*- mode: lisp; -*-
;;;; The C runtime's streams (D150; split from win32-crt.lisp): characters and lines of FILEs, positions, opening,
;;;; formatted input and output, and the console's keys.

(in-package "DJOS-SYSTEM")

;;; ---- streams: characters in and out

(defun w-stdin () "The W-FILE of stdin." (gethash (+ +w-data+ +w-iob+) (win32/files *w*)))
(defun w-file-byte (file)
  "FILE's next byte, or -1 at its end."
  (let ((v (w-file-read file 1))) (if (= (length v) 0) (progn (setf (w-file/eof file) t) -1) (aref v 0))))
(defun w-file-unread (file octets)
  "Put OCTETS back before what FILE gives next."
  (when (> (length octets) 0)
    (setf (w-file/eof file) nil)
    (if (or (w-file/console file) (w-file/pending file) (< (w-file/position file) (length octets)))
        (setf (w-file/pending file)
              (concatenate '(vector (unsigned-byte 8)) octets (or (w-file/pending file) '#())))
        (decf (w-file/position file) (length octets)))))

(define-win32 w-fgetc ("ucrtbase.dll" "fgetc" "getc" "_fgetc_nolock" "_getc_nolock") (stream) "The next byte of a stream, or EOF." (w-file-byte (w-file-of stream)))
(define-win32 w-getchar ("ucrtbase.dll" "getchar" "_fgetchar") () "The next byte of stdin, or EOF." (w-file-byte (w-stdin)))
(define-win32 w-ungetc ("ucrtbase.dll" "ungetc") ((c :int) stream) "Put a byte back."
  (unless (= c -1) (w-file-unread (w-file-of stream) (vector (logand c 255)))) c)
(define-win32 w-gets ("ucrtbase.dll" "gets") (buffer) "stdin's next line without its end, or zero at the end."
  (let ((v (w-file-line (w-stdin) 65536)))
    (cond ((= (length v) 0) 0)
          (t (w-put-cstring buffer (if (= (aref v (1- (length v))) 10) (subseq v 0 (1- (length v))) v)) buffer))))
(define-win32 w-gets-s ("ucrtbase.dll" "gets_s") (buffer size) "GETS into SIZE bytes; a longer line is cut."
  (let* ((v (w-file-line (w-stdin) 65536)) (end (if (and (> (length v) 0) (= (aref v (1- (length v))) 10)) (1- (length v)) (length v))))
    (cond ((= (length v) 0) 0)
          (t (w-put-cstring buffer (subseq v 0 (min end (1- size)))) buffer))))

(defun w-file-unit (file)
  "FILE's next character, UTF-8, as a UTF-16 unit, or #xFFFF (WEOF) at its end."
  (let ((b (w-file-byte file)))
    (if (< b #x80)
        (if (< b 0) #xFFFF b)
        (let* ((more (cond ((< b #xC0) 0) ((< b #xE0) 1) ((< b #xF0) 2) (t 3)))
               (octets (concatenate '(vector (unsigned-byte 8)) (vector b) (w-file-read file more))))
          (char-code (char (w-octets-units octets) 0))))))
(define-win32 w-fgetwc ("ucrtbase.dll" "fgetwc" "getwc") (stream) "The next character of a stream, or WEOF." (w-file-unit (w-file-of stream)))
(define-win32 w-getwchar ("ucrtbase.dll" "getwchar" "_fgetwchar") () "The next character of stdin, or WEOF." (w-file-unit (w-stdin)))
(define-win32 w-ungetwc ("ucrtbase.dll" "ungetwc") ((c :uint) stream) "Put a character back."
  (unless (= c #xFFFF) (w-file-unread (w-file-of stream) (w-units-octets (string (code-char (logand c #xFFFF)))))) c)
(define-win32 w-fgetws ("ucrtbase.dll" "fgetws") (buffer (n :int) stream) "A line as wide text, or zero at the end."
  (let ((v (w-file-line (w-file-of stream) (max 0 (1- n)))))
    (cond ((= (length v) 0) (setf (w-file/eof (w-file-of stream)) t) 0)
          (t (w-put-wstring buffer (w-octets-units v)) buffer))))
(define-win32 w-fputws ("ucrtbase.dll" "fputws") ((s :wide) stream) "Write wide text, as UTF-8." (w-file-write (w-file-of stream) (w-units-octets s)) 0)
(define-win32 w-putws ("ucrtbase.dll" "_putws") ((s :wide)) "Write a line of wide text on stdout."
  (w-file-write (w-stdout) (w-units-octets (concatenate 'string s (string #\Newline)))) 0)
(define-win32 w-fputwc ("ucrtbase.dll" "fputwc" "putwc") ((c :uint) stream) "Write a character."
  (w-file-write (w-file-of stream) (w-units-octets (string (code-char (logand c #xFFFF))))) c)
(define-win32 w-putwchar ("ucrtbase.dll" "putwchar" "_fputwchar") ((c :uint)) "Write a character on stdout."
  (w-file-write (w-stdout) (w-units-octets (string (code-char (logand c #xFFFF))))) c)
(define-win32 w-feof ("ucrtbase.dll" "feof") (stream) "Whether a read met the stream's end." (w-truth (w-file/eof (w-file-of stream))))
(define-win32 w-ferror ("ucrtbase.dll" "ferror") () "No stream is in error." 0)
(define-win32 w-clearerr ("ucrtbase.dll" "clearerr") (stream) "Forget a stream's end." (setf (w-file/eof (w-file-of stream)) nil) 0)
(define-win32 w-perror ("ucrtbase.dll" "perror") ((s :narrow)) "Write a message and errno's meaning on stderr."
  (let ((code (w-u32 (w-errno-address))))
    (w-file-write (gethash (+ +w-data+ +w-iob+ 96) (win32/files *w*))
                  (w-octets (format nil "~@[~A: ~]~A~%" (and s (string/= s "") s)
                                    (case code (0 "No error") (2 "No such file or directory") (13 "Permission denied")
                                      (17 "File exists") (22 "Invalid argument") (t (format nil "Unknown error ~D" code))))))
    0))

(defun w-seek-stream (stream offset whence)
  "fseek: zero, or -1; what was pushed back is dropped."
  (let ((file (w-file-of stream)))
    (cond ((w-file/console file) -1)
          (t (when (and (= whence 1) (w-file/pending file)) (decf offset (length (w-file/pending file))))
             (setf (w-file/pending file) nil)
             (if (< (w-file-seek file offset whence) 0) -1 0)))))
(defun w-s64 (word) "WORD as a signed 64-bit integer." (if (logbitp 63 word) (- (ldb (byte 64 0) word) (ash 1 64)) word))
(define-win32 w-fseeki64 ("ucrtbase.dll" "_fseeki64") (stream offset (whence :int)) "Move a stream." (w-seek-stream stream (w-s64 offset) whence))
(define-win32 w-ftelli64 ("ucrtbase.dll" "_ftelli64") (stream) "A stream's position." (w-file/position (w-file-of stream)))
(define-win32 w-rewind ("ucrtbase.dll" "rewind") (stream) "Move a stream to its start." (w-seek-stream stream 0 0) 0)
(define-win32 w-fgetpos ("ucrtbase.dll" "fgetpos") (stream result) "Store a stream's position." (w-put-u64 result (w-file/position (w-file-of stream))) 0)
(define-win32 w-fsetpos ("ucrtbase.dll" "fsetpos") (stream address) "Move a stream to a stored position." (w-seek-stream stream (w-u64 address) 0))
(define-win32 w-stream-pointers ("ucrtbase.dll" "_get_stream_buffer_pointers") (stream base next count)
  "Store the addresses of a stream's buffer pointers and count, always zero in its FILE: its buffer is not the program's."
  (w-put-u64 base (+ stream 16)) (w-put-u64 next stream) (w-put-u64 count (+ stream 8)) 0)
(define-win32 w-stream-setting ("ucrtbase.dll" "setvbuf" "setbuf" "_lock_locales" "_unlock_locales" "_lock_file" "_unlock_file" "_commit") () "Buffers and locks need nothing." 0)
(define-win32 w-setmode ("ucrtbase.dll" "_setmode" "setmode") () "Say that a descriptor's mode was _O_TEXT." #x4000)

(define-win32 w-fopen-wide ("ucrtbase.dll" "_wfopen") ((name :wide) (mode :wide)) "Open a file by its wide name." (w-fopen-named name mode))
(define-win32-both w-fopen-s ("ucrtbase.dll" ("fopen_s") ("_wfopen_s")) (result (name :text) (mode :text)) "Open a file and store its stream."
  (let ((stream (w-fopen-named name mode))) (w-put-u64 result stream) (if (= stream 0) 2 0)))
(define-win32-both w-fsopen ("ucrtbase.dll" ("_fsopen") ("_wfsopen")) ((name :text) (mode :text)) "Open a file; how it is shared does not matter."
  (w-fopen-named name mode))
(define-win32-both w-freopen ("ucrtbase.dll" ("freopen") ("_wfreopen")) ((name :text) (mode :text) stream) "Make a stream one of another file."
  (let ((file (and name (w-file-open name (if (find #\b mode) (remove #\t mode) (concatenate 'string mode "t")))))
        (fd (w-u32 (+ stream 24))))
    (cond ((null file) 0)
          (t (when (w-fd fd) (w-file-drop (w-fd fd)))
             (w-set-fd fd file)
             (setf (gethash stream (win32/files *w*)) file)
             stream))))
(define-win32 w-fileno ("ucrtbase.dll" "_fileno" "fileno") (stream) "A stream's descriptor." (w-u32 (+ stream 24)))
(define-win32 w-isatty ("ucrtbase.dll" "_isatty" "isatty") ((fd :int)) "Whether a descriptor is the terminal's." (if (w-terminal-of (w-fd fd)) 64 0))

;;; formatted

(defun w-put-units (options buffer size octets)
  "The end of a vswprintf: OCTETS (UTF-8) as units in BUFFER of SIZE; their count, or -1 (with option 2 the
count) when they do not fit."
  (let* ((units (w-octets-units octets)) (n (length units)))
    (cond ((= buffer 0) n)
          ((< n size) (w-put-wstring buffer units) n)
          (t (when (> size 0) (w-put-wstring buffer (subseq units 0 (1- size)))) (if (logtest options 2) n -1)))))
(defun w-format-wide (options format list)
  "What a wide printf makes of the FORMAT string: UTF-8.  Option 4 is Microsoft's own rule for %s: wide."
  (w-format (w-units-octets format) (w-va-list list) :utf-8 (not (logtest options 4))))
(define-win32 w-common-vswprintf ("ucrtbase.dll" "__stdio_common_vswprintf") (options buffer size (format :wide) nil list) "Format wide text into a buffer."
  (w-put-units options buffer size (w-format-wide options format list)))
(define-win32 w-common-vswprintf-s ("ucrtbase.dll" "__stdio_common_vswprintf_s") (options buffer size (format :wide) nil list) "Format wide text that fits."
  (w-put-units (logandc2 options 2) buffer size (w-format-wide options format list)))
(define-win32 w-common-vsnwprintf-s ("ucrtbase.dll" "__stdio_common_vsnwprintf_s") (options buffer size count (format :wide) nil list) "Format wide text, cut to COUNT."
  (w-put-units (logandc2 options 2) buffer (min size (if (= count #xFFFFFFFFFFFFFFFF) size (1+ count))) (w-format-wide options format list)))
(defun w-put-formatted (buffer size octets)
  "Write OCTETS and a NUL in BUFFER of SIZE; their count, or -1 when they are cut."
  (cond ((< (length octets) size) (w-put-cstring buffer octets) (length octets))
        (t (when (> size 0) (w-put-cstring buffer (subseq octets 0 (1- size)))) -1)))
(define-win32 w-common-vsprintf-s ("ucrtbase.dll" "__stdio_common_vsprintf_s") (nil buffer size format nil list) "Format text that fits."
  (w-put-formatted buffer size (w-format (w-cbytes format) (w-va-list list))))
(define-win32 w-common-vsnprintf-s ("ucrtbase.dll" "__stdio_common_vsnprintf_s") (nil buffer size count format nil list) "Format text, cut to COUNT."
  (w-put-formatted buffer (min size (if (= count #xFFFFFFFFFFFFFFFF) size (1+ count))) (w-format (w-cbytes format) (w-va-list list))))
(define-win32 w-common-vfprintf ("ucrtbase.dll" "__stdio_common_vfprintf" "__stdio_common_vfprintf_s") (nil stream format nil list) "Format text on a stream."
  (w-file-write (w-file-of stream) (w-format (w-cbytes format) (w-va-list list))))
(define-win32 w-common-vfwprintf ("ucrtbase.dll" "__stdio_common_vfwprintf" "__stdio_common_vfwprintf_s") (options stream (format :wide) nil list) "Format wide text on a stream."
  (w-file-write (w-file-of stream) (w-format-wide options format list)))
(define-win32 w-wprintf ("msvcrt.dll" "wprintf") ((format :wide)) "Format wide text on stdout."
  (w-file-write (w-stdout) (w-format (w-units-octets format) (w-arguments-from 1) :utf-8)))
(define-win32 w-fwprintf ("msvcrt.dll" "fwprintf") (stream (format :wide)) "Format wide text on a stream."
  (w-file-write (w-file-of stream) (w-format (w-units-octets format) (w-arguments-from 2) :utf-8)))
(define-win32 w-vfwprintf ("msvcrt.dll" "vfwprintf") (stream (format :wide) list) "Format a va_list as wide text on a stream."
  (w-file-write (w-file-of stream) (w-format-wide 4 format list)))
(define-win32 w-snwprintf ("msvcrt.dll" "_snwprintf") (buffer size (format :wide)) "Format wide text into a buffer."
  (w-put-units 0 buffer size (w-format (w-units-octets format) (w-arguments-from 3) :utf-8)))
(define-win32 w-vsnwprintf ("msvcrt.dll" "_vsnwprintf") (buffer size (format :wide) list) "Format a va_list as wide text into a buffer."
  (w-put-units 0 buffer size (w-format-wide 4 format list)))

(defun w-file-scan (file format arguments)
  "scanf from FILE by the octets FORMAT, storing where the words of ARGUMENTS (a function that makes a
function giving them) say.  It takes lines while a field could go on, and puts back what is left."
  (let ((have '#()))
    (do () (nil)
      (multiple-value-bind (count taken more) (w-scan have format (funcall arguments))
        (let ((line (if more (w-file-line file 4096) '#())))
          (cond ((> (length line) 0) (setq have (concatenate '(vector (unsigned-byte 8)) have line)))
                (t (w-file-unread file (subseq have taken))
                   (return count))))))))
(define-win32 w-scanf ("msvcrt.dll" "scanf") (format) "Read fields from stdin."
  (w-file-scan (w-stdin) (w-cbytes format) (lambda () (w-arguments-from 1))))
(define-win32 w-fscanf ("msvcrt.dll" "fscanf") (stream format) "Read fields from a stream."
  (w-file-scan (w-file-of stream) (w-cbytes format) (lambda () (w-arguments-from 2))))
(define-win32 w-common-vfscanf ("ucrtbase.dll" "__stdio_common_vfscanf") (nil stream format nil list) "Read a va_list's fields from a stream."
  (w-file-scan (w-file-of stream) (w-cbytes format) (lambda () (w-va-list list))))
(define-win32 w-common-vsscanf ("ucrtbase.dll" "__stdio_common_vsscanf") (nil buffer nil format nil list) "Read a va_list's fields from a string."
  (nth-value 0 (w-scan (w-cbytes buffer) (w-cbytes format) (w-va-list list))))

;;; the console's keys
(define-win32 w-getch ("ucrtbase.dll" "_getch" "getch" "_getwch") () "Wait for a key, without echo." (w-read-key (w-stdin)))
(define-win32 w-getche ("ucrtbase.dll" "_getche" "_getwche") () "Wait for a key and echo it."
  (let ((key (w-read-key (w-stdin)))) (when (>= key 0) (w-file-write (w-stdout) (vector key))) key))
(define-win32 w-kbhit ("ucrtbase.dll" "_kbhit" "kbhit") () "Whether a key waits."
  (let ((terminal (process/terminal *w-process*)))
    (when terminal (setf (tty/lflag terminal) (logandc2 (tty/lflag terminal) (logior +icanon+ +echo+))))
    (w-truth (> (w-typed-count (w-stdin)) 0))))
(define-win32 w-putch ("ucrtbase.dll" "_putch" "_putwch") ((c :uint)) "Write a character on the console."
  (w-file-write (w-stdout) (w-units-octets (string (code-char (logand c #xFFFF))))) c)
(define-win32 w-cputs ("ucrtbase.dll" "_cputs") ((s :narrow)) "Write text on the console." (w-file-write (w-stdout) (w-octets s)) 0)
