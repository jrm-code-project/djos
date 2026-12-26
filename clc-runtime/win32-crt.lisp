;;; -*- mode: lisp; -*-
;;;; The rest of the C runtime for console programs (D150), and text functions of other DLLs.  MSVCRT and UCRTBASE have
;;;; each other's functions (W-EXPORT).  Part of the Win32 runtime begun in win32.lisp.  This file has
;;;; DEFINE-WIN32-BOTH, UTF-16 text, code pages and characters.  The rest follows, in this order:
;;;;   win32-crt-strings    strings and numbers in text, narrow and wide
;;;;   win32-crt-streams    FILE streams, printf and scanf on them, the console's keys
;;;;   win32-crt-files      descriptors, files and directories
;;;;   win32-crt-processes  the environment, starting programs, start-up and exit, settings, the heap
;;;;   win32-crt-time       dates and times, KERNEL32's too
;;;;   win32-system         FormatMessage, the shell, the machine, the version of Windows
;;;;   win32-crt-math       mathematics
;;;;
;;;; A later DEFINE-WIN32 of a DLL's function replaces an earlier one, so their order across files matters.

(in-package "DJOS-SYSTEM")

(defmacro define-win32-both (name (dll narrow wide) arguments documentation &body body)
  "DEFINE-WIN32 twice, for a function's NARROW names (a list) and its WIDE ones, as NAME and NAME-WIDE: an
argument of type :TEXT is a :NARROW (:UTF-8 for USER32 and GDI32) or a :WIDE string, and WIDE? tells the body which."
  (flet ((typed (kind) (mapcar (lambda (a) (if (and (consp a) (eq (second a) :text)) (list (first a) kind) a)) arguments)))
    `(progn
       (define-win32 ,name (,dll ,@narrow) ,(typed (if (member dll '("user32.dll" "gdi32.dll") :test #'string=) :utf-8 :narrow)) ,documentation
         (let ((wide? nil)) (declare (ignorable wide?)) ,@body))
       (define-win32 ,(intern (concatenate 'string (symbol-name name) "-WIDE") (symbol-package name))
           (,dll ,@wide) ,(typed :wide) ,documentation
         (let ((wide? t)) (declare (ignorable wide?)) ,@body)))))

;;; ---- UTF-16 units (and UTF-8: W-UNITS-OCTETS, W-OCTETS-UNITS in win32.lisp)

(defun w-read-units (address count)
  "The string of COUNT UTF-16 units at ADDRESS."
  (let ((b (if (= count 0) '#() (w-read address (* 2 count)))) (s (make-string count)))
    (dotimes (k count s) (setf (char s k) (code-char (logior (aref b (* 2 k)) (ash (aref b (1+ (* 2 k))) 8)))))))

(defun w-text (address wide?)
  "The string at ADDRESS, wide or narrow."
  (if wide? (w-wstring address) (w-string address)))
(defun w-put-text (address string wide?)
  "Write STRING and its NUL at ADDRESS, wide or narrow."
  (if wide? (w-put-wstring address string) (w-put-cstring address (w-octets string))))
(defun w-unit (wide?) "The bytes of a character." (if wide? 2 1))
(defun w-new-text (string wide?)
  "A copy of STRING in the program's heap, wide or narrow."
  (let ((address (w-allocate (* (w-unit wide?) (1+ (length string))))))
    (w-put-text address string wide?)
    address))
(defun w-counted-units (address count)
  "COUNT units at ADDRESS, or for a negative count the string there with its NUL."
  (if (< count 0)
      (concatenate 'string (w-wstring address) (string (code-char 0)))
      (w-read-units address count)))

(define-win32 w-multi-byte-to-wide-char ("kernel32.dll" "MultiByteToWideChar") (nil nil source (count :int) buffer (size :int))
  "UTF-8 to UTF-16: how many units, or that many needed when the buffer's size is zero."
  (let* ((octets (cond ((< count 0) (concatenate '(vector (unsigned-byte 8)) (w-cbytes source) '(0)))
                       ((= count 0) '#())
                       (t (w-read source count))))
         (units (w-octets-units octets)) (n (length units)))
    (cond ((= count 0) (w-fail 87))
          ((= size 0) n)
          ((> n size) (w-fail 122))
          (t (w-write buffer (w-wide-octets units) 0 (* 2 n)) n))))
(define-win32 w-wide-char-to-multi-byte ("kernel32.dll" "WideCharToMultiByte")
    (nil nil source (count :int) buffer (size :int) nil used-default)
  "UTF-16 to UTF-8: how many bytes, or that many needed when the buffer's size is zero."
  (let* ((octets (if (= count 0) '#() (w-units-octets (w-counted-units source count)))) (n (length octets)))
    (w-put-when used-default 0)
    (cond ((= count 0) (w-fail 87))
          ((= size 0) n)
          ((> n size) (w-fail 122))
          (t (w-write buffer octets) n))))

(define-win32 w-get-cp-info ("kernel32.dll" "GetCPInfo") (nil result)
  "UTF-8's: four bytes at most, no lead byte ranges."
  (let ((b (make-array 20 :element-type '(unsigned-byte 8) :initial-element 0)))
    (put-u32 b 0 4) (setf (aref b 4) 63)
    (w-write result b)
    1))

;;; ---- characters

(defun w-character-type (code)
  "CT_CTYPE1's bits of the character CODE, which are the C runtime's too: upper 1, lower 2, digit 4, space 8,
punctuation 16, control 32, blank 64, hexadecimal 128, alphabetic #x100."
  (let ((c (code-char code)))
    (logior (if (or (< code 32) (= code 127)) 32 0)
            (if (or (<= 9 code 13) (= code 32)) 8 0)
            (if (member code '(9 32)) 64 0)
            (cond ((<= 48 code 57) (+ 4 128))
                  ((and c (alpha-char-p c))
                   (logior #x100 (cond ((upper-case-p c) 1) ((lower-case-p c) 2) (t 0))
                           (if (or (<= 65 code 70) (<= 97 code 102)) 128 0)))
                  ((or (<= 33 code 126) (> code 160)) 16)
                  (t 0)))))

(define-win32 w-get-string-type ("kernel32.dll" "GetStringTypeW") ((kind :uint) source (count :int) result)
  "Store each character's CT_CTYPE1 bits; zeros for the other kinds."
  (let* ((s (w-counted-units source count)) (b (make-array (* 2 (length s)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (when (= kind 1) (dotimes (k (length s)) (put-u16 b (* 2 k) (w-character-type (char-code (char s k))))))
    (when (> (length b) 0) (w-write result b))
    1))

(defmacro define-win32-classes (&rest entries)
  "ENTRIES are (name mask import...): functions of a character, whether its type has one of MASK's bits."
  `(progn ,@(mapcar (lambda (entry)
                      `(define-win32 ,(first entry) ("ucrtbase.dll" ,@(cddr entry)) ((c :uint))
                         "The character's bits of this class, zero when it is not of it."
                         (if (> c #xFFFF) 0 (logand (w-character-type c) ,(second entry)))))
                    entries)))
(define-win32-classes
    (w-is-alnum #x104 "isalnum" "iswalnum") (w-is-xdigit 128 "isxdigit" "iswxdigit") (w-is-punct 16 "ispunct" "iswpunct")
    (w-is-cntrl 32 "iscntrl" "iswcntrl") (w-is-graph #x114 "isgraph" "iswgraph") (w-is-blank 64 "isblank" "iswblank")
    (w-is-wdigit 4 "iswdigit") (w-is-wspace 8 "iswspace") (w-is-walpha #x100 "iswalpha")
    (w-is-wupper 1 "iswupper") (w-is-wlower 2 "iswlower"))
(define-win32 w-is-print ("ucrtbase.dll" "isprint" "iswprint") ((c :uint))
  "Whether the character is printed, space included." (w-truth (and (<= 32 c) (/= c 127) (<= c #xFFFF))))
(define-win32 w-iswctype ("ucrtbase.dll" "iswctype" "_isctype") ((c :uint) (mask :uint))
  "The character's bits of the MASK." (if (> c #xFFFF) 0 (logand (w-character-type c) mask)))
(define-win32 w-towupper ("ucrtbase.dll" "towupper") ((c :uint)) "The character in upper case."
  (char-code (char-upcase (code-char (logand c #xFFFF)))))
(define-win32 w-towlower ("ucrtbase.dll" "towlower") ((c :uint)) "The character in lower case."
  (char-code (char-downcase (code-char (logand c #xFFFF)))))

(define-win32 w-is-char-alpha ("user32.dll" "IsCharAlphaW") ((c :uint)) "Whether the character is a letter."
  (w-truth (logtest (w-character-type (logand c #xFFFF)) #x100)))
(define-win32 w-is-char-alphanumeric ("user32.dll" "IsCharAlphaNumericW") ((c :uint)) "Whether it is a letter or a digit."
  (w-truth (logtest (w-character-type (logand c #xFFFF)) #x104)))
(define-win32 w-is-char-upper ("user32.dll" "IsCharUpperW") ((c :uint)) "Whether it is an upper case letter."
  (w-truth (logtest (w-character-type (logand c #xFFFF)) 1)))
(define-win32 w-is-char-lower ("user32.dll" "IsCharLowerW") ((c :uint)) "Whether it is a lower case letter."
  (w-truth (logtest (w-character-type (logand c #xFFFF)) 2)))

(defun w-recase (address count function)
  "Replace the COUNT characters at ADDRESS by FUNCTION's of them; the count."
  (when (> count 0)
    (w-write address (w-wide-octets (map 'string function (w-read-units address count))) 0 (* 2 count)))
  count)
(define-win32 w-char-upper-buff ("user32.dll" "CharUpperBuffW") (address (count :uint)) "Characters to upper case, in place."
  (w-recase address count #'char-upcase))
(define-win32 w-char-lower-buff ("user32.dll" "CharLowerBuffW") (address (count :uint)) "Characters to lower case, in place."
  (w-recase address count #'char-downcase))
(defun w-char-case (word function)
  "CharUpperW and CharLowerW: WORD is a character, or a string's address, changed in place."
  (cond ((< word #x10000) (char-code (funcall function (code-char word))))
        (t (w-recase word (length (w-wstring word)) function) word)))
(define-win32 w-char-upper ("user32.dll" "CharUpperW") (word) "A character or a string to upper case." (w-char-case word #'char-upcase))
(define-win32 w-char-lower ("user32.dll" "CharLowerW") (word) "A character or a string to lower case." (w-char-case word #'char-downcase))
(define-win32 w-char-next ("user32.dll" "CharNextW") (address) "The next character's address, the end's own at the end."
  (if (string= (w-wstring address) "") address (+ address 2)))
(define-win32 w-char-prev ("user32.dll" "CharPrevW") (start address) "The character before ADDRESS, not before START."
  (max start (- address 2)))
(define-win32 w-char-next-a ("user32.dll" "CharNextA") (address) "The next byte's address, the end's own at the end."
  (if (= (aref (w-read address 1) 0) 0) address (1+ address)))
(define-win32 w-char-next-ex ("user32.dll" "CharNextExA") (nil address) "The next UTF-8 character's address."
  (let ((b (aref (w-read address 1) 0)))
    (if (= b 0) address (do ((a (1+ address) (1+ a))) ((/= (logand (aref (w-read a 1) 0) #xC0) #x80) a)))))
