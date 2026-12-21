;;; -*- mode: lisp; -*-
;;;; win32-crt.lisp -- the rest of the C runtime for console programs (D150): UTF-16 text and code pages,
;;;; the wide and 64-bit string functions, stdin's functions and scanf, file status and directories,
;;;; dates, starting programs, start-up and exit, mathematics; then the text functions of KERNEL32,
;;;; USER32 and SHELL32.  MSVCRT and UCRTBASE have each other's functions (W-EXPORT).  Part of the Win32
;;;; runtime begun in win32.lisp.

(in-package "DJOS-SYSTEM")

(defmacro define-win32-both (name (dll narrow wide) arguments documentation &body body)
  "DEFINE-WIN32 twice, for a function's NARROW names (a list) and its WIDE ones, as NAME and NAME-WIDE: an
argument of type :TEXT is a :NARROW or a :WIDE string, and WIDE? tells the body which."
  (flet ((typed (kind) (mapcar (lambda (a) (if (and (consp a) (eq (second a) :text)) (list (first a) kind) a)) arguments)))
    `(progn
       (define-win32 ,name (,dll ,@narrow) ,(typed :narrow) ,documentation
         (let ((wide? nil)) (declare (ignorable wide?)) ,@body))
       (define-win32 ,(intern (concatenate 'string (symbol-name name) "-WIDE") (symbol-package name))
           (,dll ,@wide) ,(typed :wide) ,documentation
         (let ((wide? t)) (declare (ignorable wide?)) ,@body)))))

;;; ---- UTF-16 units and UTF-8

(defun w-units-octets (string)
  "STRING, whose characters are UTF-16 units (or code points), in UTF-8."
  (let ((out (octet-buffer '#())) (n (length string)) (i 0))
    (flet ((put (b) (vector-push-extend b out)))
      (do () ((>= i n))
        (let ((c (char-code (char string i))))
          (incf i)
          (when (and (<= #xD800 c #xDBFF) (< i n) (<= #xDC00 (char-code (char string i)) #xDFFF))
            (setq c (+ #x10000 (ash (- c #xD800) 10) (- (char-code (char string i)) #xDC00)))
            (incf i))
          (cond ((< c #x80) (put c))
                ((< c #x800) (put (logior #xC0 (ash c -6))) (put (logior #x80 (logand c 63))))
                ((< c #x10000) (put (logior #xE0 (ash c -12))) (put (logior #x80 (logand (ash c -6) 63)))
                 (put (logior #x80 (logand c 63))))
                (t (put (logior #xF0 (ash c -18))) (put (logior #x80 (logand (ash c -12) 63)))
                   (put (logior #x80 (logand (ash c -6) 63))) (put (logior #x80 (logand c 63))))))))
    (octet-subseq out 0 (length out))))

(defun w-octets-units (octets)
  "The UTF-8 OCTETS as a string of UTF-16 units; a byte that is no UTF-8 is U+FFFD."
  (let ((n (length octets)) (i 0))
    (with-output-to-string (out)
      (do () ((>= i n))
        (let* ((b (aref octets i))
               (more (cond ((< b #x80) 0) ((<= #xC2 b #xDF) 1) ((<= #xE0 b #xEF) 2) ((<= #xF0 b #xF4) 3) (t -1)))
               (end (+ i more 1)))
          (cond ((= more 0) (write-char (code-char b) out) (incf i))
                ((or (< more 0) (> end n)
                     (do ((k (1+ i) (1+ k))) ((= k end) nil) (unless (= (logand (aref octets k) #xC0) #x80) (return t))))
                 (write-char (code-char #xFFFD) out) (incf i))
                (t (let ((c (logand b (ash #x3F (- more)))))
                     (do ((k (1+ i) (1+ k))) ((= k end)) (setq c (logior (ash c 6) (logand (aref octets k) 63))))
                     (cond ((< c #x10000) (write-char (code-char c) out))
                           (t (write-char (code-char (+ #xD800 (ash (- c #x10000) -10))) out)
                              (write-char (code-char (+ #xDC00 (logand (- c #x10000) #x3FF))) out)))
                     (setq i end)))))))))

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

;;; ---- strings

(defun w-order (left right fold &optional limit)
  "C's comparison of the strings LEFT and RIGHT, LIMIT characters at most, letters' case ignored with FOLD."
  (let ((left (if limit (subseq left 0 (min limit (length left))) left))
        (right (if limit (subseq right 0 (min limit (length right))) right)))
    (cond ((if fold (string-lessp left right) (string< left right)) -1)
          ((if fold (string-equal left right) (string= left right)) 0)
          (t 1))))

(define-win32 w-wcscmp ("ucrtbase.dll" "wcscmp" "wcscoll") ((left :wide) (right :wide)) "Compare wide strings." (w-order left right nil))
(define-win32 w-wcsicmp ("ucrtbase.dll" "_wcsicmp" "_wcsicoll") ((left :wide) (right :wide)) "Compare wide strings in any case."
  (w-order left right t))
(define-win32 w-wcsncmp ("ucrtbase.dll" "wcsncmp") ((left :wide) (right :wide) n) "Compare the starts of wide strings."
  (w-order left right nil n))
(define-win32 w-wcsnicmp ("ucrtbase.dll" "_wcsnicmp") ((left :wide) (right :wide) n) "Compare the starts of wide strings in any case."
  (w-order left right t n))
(define-win32 w-strcoll ("ucrtbase.dll" "strcoll") ((left :narrow) (right :narrow)) "strcmp: the locale is C." (w-order left right nil))
(define-win32 w-lstrcmp ("kernel32.dll" "lstrcmpW") ((left :wide) (right :wide)) "Compare strings, a small letter before its capital."
  (- (w-collate left right nil) 2))
(define-win32 w-lstrcmpi ("kernel32.dll" "lstrcmpiW") ((left :wide) (right :wide)) "Compare strings in any case." (w-order (or left "") (or right "") t))
(define-win32 w-lstrcmp-a ("kernel32.dll" "lstrcmpA") ((left :narrow) (right :narrow)) "Compare narrow strings, a small letter before its capital."
  (- (w-collate left right nil) 2))
(define-win32 w-lstrcmpi-a ("kernel32.dll" "lstrcmpiA") ((left :narrow) (right :narrow)) "Compare narrow strings in any case."
  (w-order (or left "") (or right "") t))

(defun w-collate (left right ignore-case)
  "CompareString's answer, 1, 2 or 3 for less, equal or greater: case counts only between strings that are
the same without it, a small letter first."
  (let ((order (w-order left right t)))
    (+ 2 (if (or (/= order 0) ignore-case) order (- (w-order left right nil))))))
(defun w-counted (address count)
  "The COUNT characters at ADDRESS, a negative count's up to the NUL."
  (if (< count 0) (w-wstring address) (w-read-units address count)))
(define-win32 w-compare-string ("kernel32.dll" "CompareStringW" "CompareStringEx") (nil (flags :uint) left (left-count :int) right (right-count :int))
  "Compare counted strings." (w-collate (w-counted left left-count) (w-counted right right-count) (logtest flags #x10000011)))
(define-win32 w-compare-string-ordinal ("kernel32.dll" "CompareStringOrdinal") (left (left-count :int) right (right-count :int) (fold :int))
  "Compare counted strings by their characters' codes."
  (+ 2 (w-order (w-counted left left-count) (w-counted right right-count) (/= fold 0))))
(define-win32 w-lc-map-string ("kernel32.dll" "LCMapStringW" "LCMapStringEx") (nil (flags :uint) source (count :int) buffer (size :int))
  "A counted string in lower or upper case, or a copy; its length."
  (let* ((s (w-counted-units source count))
         (s (cond ((logtest flags #x200) (string-upcase s)) ((logtest flags #x100) (string-downcase s)) (t s))))
    (cond ((= size 0) (length s))
          ((> (length s) size) (w-fail 122))
          (t (w-write buffer (w-wide-octets s) 0 (* 2 (length s))) (length s)))))

(define-win32 w-wcslen ("ucrtbase.dll" "wcslen") ((s :wide)) "A wide string's length." (length s))
(define-win32 w-lstrlen ("kernel32.dll" "lstrlenW") ((s :wide)) "A wide string's length, zero for a null pointer." (length s))
(define-win32 w-lstrlen-a ("kernel32.dll" "lstrlenA") ((s :narrow)) "A string's length, zero for a null pointer." (length s))
(define-win32-both w-strnlen ("ucrtbase.dll" ("strnlen") ("wcsnlen")) (address n)
  "A string's length, N at most; only N characters are looked at."
  (do ((k 0 (1+ k)))
      ((or (>= k n) (every #'zerop (w-read (+ address (* k (w-unit wide?))) (w-unit wide?)))) k)))
(define-win32 w-wcscpy ("ucrtbase.dll" "wcscpy") (to (s :wide)) "Copy a wide string." (w-put-wstring to s) to)
(define-win32 w-lstrcpy ("kernel32.dll" "lstrcpyW") (to (s :wide)) "Copy a wide string." (w-put-wstring to s) to)
(define-win32 w-wcscat ("ucrtbase.dll" "wcscat") (to (s :wide)) "Append a wide string."
  (w-put-wstring (+ to (* 2 (length (w-wstring to)))) s) to)
(define-win32 w-lstrcat ("kernel32.dll" "lstrcatW") (to (s :wide)) "Append a wide string."
  (w-put-wstring (+ to (* 2 (length (w-wstring to)))) s) to)
(define-win32 w-lstrcpyn ("kernel32.dll" "lstrcpynW") (to (s :wide) (n :int)) "Copy a wide string into N characters."
  (when (> n 0) (w-put-wstring to (subseq s 0 (min (length s) (1- n))))) to)
(define-win32 w-wcsncpy ("ucrtbase.dll" "wcsncpy") (to from n) "Copy N characters of a wide string, padded with NULs."
  (let ((s (w-wstring from)))
    (when (> n 0) (w-write to (w-wide-octets (concatenate 'string (subseq s 0 (min n (length s)))
                                                          (make-string (max 0 (- n (length s))) :initial-element (code-char 0))))
                           0 (* 2 n)))
    to))
(define-win32-both w-strncat ("ucrtbase.dll" ("strncat") ("wcsncat")) (to (s :text) n) "Append N characters at most, and a NUL."
  (w-put-text (+ to (* (w-unit wide?) (length (w-text to wide?)))) (subseq s 0 (min n (length s))) wide?) to)

;; the _s functions: EINVAL or ERANGE and an empty string when it does not fit
(defun w-put-checked (to size string wide?)
  "Write STRING at TO, SIZE characters long: zero, or ERANGE (34) and an empty string there."
  (cond ((< (length string) size) (w-put-text to string wide?) 0)
        (t (when (> size 0) (w-put-text to "" wide?)) (w-errno 34) 34)))
(define-win32-both w-strcpy-s ("ucrtbase.dll" ("strcpy_s") ("wcscpy_s")) (to size (s :text)) "Copy a string that fits."
  (w-put-checked to size s wide?))
(define-win32-both w-strcat-s ("ucrtbase.dll" ("strcat_s") ("wcscat_s")) (to size (s :text)) "Append a string that fits."
  (w-put-checked to size (concatenate 'string (w-text to wide?) s) wide?))
(define-win32-both w-strncpy-s ("ucrtbase.dll" ("strncpy_s") ("wcsncpy_s")) (to size (s :text) n) "Copy N characters at most, cut to fit for _TRUNCATE."
  (let ((truncate (= n #xFFFFFFFFFFFFFFFF)))
    (w-put-checked to size (subseq s 0 (min (length s) (if truncate (max 0 (1- size)) n))) wide?)))
(define-win32 w-memcpy-s ("ucrtbase.dll" "memcpy_s" "memmove_s") (to size from count) "Copy bytes that fit."
  (cond ((> count size) (w-errno 34) 34) (t (when (> count 0) (w-write to (w-read from count))) 0)))
(define-win32 w-wmemcpy ("ucrtbase.dll" "wmemcpy" "wmemmove") (to from count) "Copy wide characters."
  (when (> count 0) (w-write to (w-read from (* 2 count)))) to)

(define-win32 w-wcschr ("ucrtbase.dll" "wcschr") (address (c :uint)) "The first C in a wide string, or zero."
  (let* ((s (w-wstring address)) (p (if (= (logand c #xFFFF) 0) (length s) (position (code-char (logand c #xFFFF)) s))))
    (if p (+ address (* 2 p)) 0)))
(define-win32 w-wcsrchr ("ucrtbase.dll" "wcsrchr") (address (c :uint)) "The last C in a wide string, or zero."
  (let* ((s (w-wstring address)) (p (if (= (logand c #xFFFF) 0) (length s) (position (code-char (logand c #xFFFF)) s :from-end t))))
    (if p (+ address (* 2 p)) 0)))
(define-win32 w-wcsstr ("ucrtbase.dll" "wcsstr") (address (part :wide)) "The first PART in a wide string, or zero."
  (let ((p (search part (w-wstring address)))) (if p (+ address (* 2 p)) 0)))
(define-win32 w-memchr ("ucrtbase.dll" "memchr") (address (c :uint) n) "The first byte C of N, or zero."
  (let ((p (and (> n 0) (position (logand c 255) (w-read address n))))) (if p (+ address p) 0)))
(define-win32-both w-strpbrk ("ucrtbase.dll" ("strpbrk") ("wcspbrk")) (address (set :text)) "The first character of a SET, or zero."
  (let ((p (position-if (lambda (c) (find c set)) (w-text address wide?)))) (if p (+ address (* (w-unit wide?) p)) 0)))
(define-win32-both w-strspn ("ucrtbase.dll" ("strspn") ("wcsspn")) ((s :text) (set :text)) "How many characters of a SET it begins with."
  (or (position-if-not (lambda (c) (find c set)) s) (length s)))
(define-win32 w-wcscspn ("ucrtbase.dll" "wcscspn") ((s :wide) (set :wide)) "How many characters outside a SET it begins with."
  (or (position-if (lambda (c) (find c set)) s) (length s)))

(defun w-next-token (address set cell wide?)
  "strtok: the next token from ADDRESS, or for zero from where the last one ended, which is kept at CELL."
  (let* ((at (if (= address 0) (w-u64 cell) address)) (s (if (= at 0) "" (w-text at wide?)))
         (start (position-if-not (lambda (c) (find c set)) s)) (unit (w-unit wide?)))
    (cond ((null start) (w-put-u64 cell 0) 0)
          (t (let ((end (position-if (lambda (c) (find c set)) s :start start)))
               (cond (end (w-write (+ at (* unit end)) (make-array unit :element-type '(unsigned-byte 8) :initial-element 0))
                          (w-put-u64 cell (+ at (* unit (1+ end)))))
                     (t (w-put-u64 cell 0)))
               (+ at (* unit start)))))))
(defconstant +w-strtok+ #x740 "strtok's place: a pointer in the data page (D150).")
(defconstant +w-commode+ #x748 "_commode, an int in the data page (D150).")
(define-win32 w-strtok ("ucrtbase.dll" "strtok") (address (set :narrow)) "The next token." (w-next-token address set (+ +w-data+ +w-strtok+) nil))
(define-win32 w-msvcrt-wcstok ("msvcrt.dll" "wcstok") (address (set :wide)) "The next wide token." (w-next-token address set (+ +w-data+ +w-strtok+) t))
(define-win32-both w-strtok-s ("ucrtbase.dll" ("strtok_s") ("wcstok_s" "wcstok")) (address (set :text) cell) "The next token, its place the caller's."
  (w-next-token address set cell wide?))

(define-win32 w-wcsdup ("ucrtbase.dll" "_wcsdup" "wcsdup") ((s :wide)) "A copy of a wide string, or zero." (if s (w-new-text s t) 0))
(defun w-rewrite (address function wide?)
  "Replace the string at ADDRESS by FUNCTION's of it, as long; the address."
  (w-put-text address (funcall function (w-text address wide?)) wide?) address)
(define-win32 w-wcslwr ("ucrtbase.dll" "_wcslwr") (address) "A wide string to lower case, in place." (w-rewrite address #'string-downcase t))
(define-win32-both w-strupr ("ucrtbase.dll" ("_strupr") ("_wcsupr")) (address) "A string to upper case, in place." (w-rewrite address #'string-upcase wide?))
(define-win32-both w-strrev ("ucrtbase.dll" ("_strrev") ("_wcsrev")) (address) "A string reversed, in place." (w-rewrite address #'reverse wide?))

;;; numbers

(defun w-parse-bounded (address end base wide? low high)
  "strtol's work for a type from LOW to HIGH: the number at ADDRESS, the address after it at END."
  (multiple-value-bind (value index) (w-parse-integer (w-units-octets (w-text address wide?)) 0 base)
    (unless (= end 0) (w-put-u64 end (+ address (* (w-unit wide?) index))))
    (cond ((null value) 0)
          ((> value high) (w-errno 34) high)
          ((< value (if (= low 0) (- high) low)) (w-errno 34) (if (= low 0) high low))
          (t value))))
(define-win32 w-wcstol ("ucrtbase.dll" "wcstol") (address end (base :int)) "A long in wide text."
  (w-parse-bounded address end base t (- (ash 1 31)) (1- (ash 1 31))))
(define-win32 w-wcstoul ("ucrtbase.dll" "wcstoul") (address end (base :int)) "An unsigned long in wide text."
  (ldb (byte 32 0) (w-parse-bounded address end base t 0 (1- (ash 1 32)))))
(define-win32-both w-strtoll ("ucrtbase.dll" ("strtoll" "_strtoi64" "strtoimax") ("wcstoll" "_wcstoi64" "wcstoimax")) (address end (base :int))
  "A 64-bit integer in text." (w-parse-bounded address end base wide? (- (ash 1 63)) (1- (ash 1 63))))
(define-win32-both w-strtoull ("ucrtbase.dll" ("strtoull" "_strtoui64" "strtoumax") ("wcstoull" "_wcstoui64" "wcstoumax")) (address end (base :int))
  "An unsigned 64-bit integer in text." (ldb (byte 64 0) (w-parse-bounded address end base wide? 0 (1- (ash 1 64)))))
(define-win32-both w-atoll ("ucrtbase.dll" ("_atoi64" "atoll" "atol") ("_wtoi64" "_wtoll" "_wtoi" "_wtol")) (address) "A decimal integer in text."
  (w-parse-bounded address 0 10 wide? (- (ash 1 63)) (1- (ash 1 63))))
(define-win32 w-wcstod ("ucrtbase.dll" :double "wcstod") (address end) "A double in wide text."
  (multiple-value-bind (x index) (w-parse-float (w-units-octets (w-wstring address)) 0)
    (unless (= end 0) (w-put-u64 end (+ address (* 2 index))))
    (w-bits-of-double (or x 0d0))))

(define-win32 w-strtof ("ucrtbase.dll" :double "strtof") () "A float in text." (w-single-bits (w-strtod)))
(define-win32 w-wcstof ("ucrtbase.dll" :double "wcstof") () "A float in wide text." (w-single-bits (w-wcstod)))
(define-win32 w-strncnt ("ucrtbase.dll" "__strncnt") ((s :narrow) limit) "A string's length, at most LIMIT." (min (length s) limit))
(define-win32 w-rand-s ("ucrtbase.dll" "rand_s") (result) "Store 32 random bits." (w-put-u32 result (secure-random-integer (ash 1 32))) 0)

(defun w-number-text (value radix bits signed)
  "VALUE's low BITS in RADIX, in small letters; a minus sign only for radix 10 when SIGNED."
  (let* ((n (ldb (byte bits 0) value)) (n (if (and signed (= radix 10) (logbitp (1- bits) n)) (- n (ash 1 bits)) n)))
    (string-downcase (write-to-string n :base radix :radix nil))))
(define-win32-both w-itoa ("ucrtbase.dll" ("_itoa" "_ltoa") ("_itow" "_ltow")) (value to (radix :int)) "An int's digits."
  (w-put-text to (w-number-text value radix 32 t) wide?) to)
(define-win32-both w-ultoa ("ucrtbase.dll" ("_ultoa") ("_ultow")) (value to (radix :int)) "An unsigned long's digits."
  (w-put-text to (w-number-text value radix 32 nil) wide?) to)
(define-win32-both w-i64toa ("ucrtbase.dll" ("_i64toa") ("_i64tow")) (value to (radix :int)) "A 64-bit integer's digits."
  (w-put-text to (w-number-text value radix 64 t) wide?) to)
(define-win32-both w-ui64toa ("ucrtbase.dll" ("_ui64toa") ("_ui64tow")) (value to (radix :int)) "An unsigned 64-bit integer's digits."
  (w-put-text to (w-number-text value radix 64 nil) wide?) to)
(define-win32-both w-itoa-s ("ucrtbase.dll" ("_itoa_s" "_ltoa_s") ("_itow_s" "_ltow_s")) (value to size (radix :int)) "An int's digits, if they fit."
  (w-put-checked to size (w-number-text value radix 32 t) wide?))
(define-win32 w-abs ("ucrtbase.dll" "abs" "labs") ((n :int)) "An int's absolute value." (abs n))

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
    (loop for (address from to) in (list (list drive 0 colon) (list directory colon start) (list name start dot) (list extension dot (length path)))
          do (unless (= address 0) (w-put-text address (subseq path from to) wide?)))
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

;;; ---- dates and times

(defparameter +w-days+ '("Sunday" "Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday") "The days' names, tm_wday's order.")
(defparameter +w-months+ '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December")
  "The months' names.")

(defun w-write-tm (address time)
  "Write the Unix TIME, UTC, as a struct tm at ADDRESS."
  (let ((universal (max 0 (+ time 2208988800))) (b (make-array 36 :element-type '(unsigned-byte 8) :initial-element 0)))
    (multiple-value-bind (second minute hour date month year day) (decode-universal-time universal 0)
      (loop for v in (list second minute hour date (1- month) (- year 1900) (mod (1+ day) 7)
                           (floor (- universal (encode-universal-time 0 0 0 1 1 year 0)) 86400) 0)
            for k from 0 do (put-u32 b (* 4 k) v))
      (w-write address b)
      address)))
(defun w-read-tm (address) "The nine ints of the struct tm at ADDRESS." (loop for k below 9 collect (w-s32 (w-u32 (+ address (* 4 k))))))
(define-win32 w-gmtime ("ucrtbase.dll" "_gmtime64") (address) "A time as a struct tm, UTC." (w-write-tm (w-tm-address) (w-s64 (w-u64 address))))
(define-win32 w-localtime-s ("ucrtbase.dll" "_localtime64_s" "_gmtime64_s") (result address) "A time as the caller's struct tm; local time is UTC."
  (w-write-tm result (w-s64 (w-u64 address))) 0)
(define-win32 w-mktime ("ucrtbase.dll" "_mktime64" "_mkgmtime64" "mktime") (address) "A struct tm's time; its fields are put in range."
  (destructuring-bind (second minute hour date month year &rest others) (w-read-tm address)
    (declare (ignore others))
    (multiple-value-bind (years month) (floor month 12)
      (let ((time (+ (encode-universal-time 0 0 0 1 (1+ month) (max 1900 (+ 1900 year years)) 0) (* 86400 (1- date)) (* 3600 hour) (* 60 minute)
                     second -2208988800)))
        (w-write-tm address time)
        time))))
(define-win32 w-difftime ("ucrtbase.dll" :double "_difftime64" "difftime") (later earlier) "The seconds between two times." (w-bits-of-double (- (w-s64 later) (w-s64 earlier))))
(define-win32 w-clock ("ucrtbase.dll" "clock") () "Milliseconds since DJOS started." (floor (* (get-internal-real-time) 1000) internal-time-units-per-second))
(defun w-time-text (tm)
  "asctime's text of a struct tm's ints."
  (destructuring-bind (second minute hour date month year day &rest others) tm
    (declare (ignore others))
    (format nil "~A ~A ~2D ~2,'0D:~2,'0D:~2,'0D ~D~%" (subseq (nth day +w-days+) 0 3) (subseq (nth month +w-months+) 0 3) date hour minute second (+ 1900 year))))
(define-win32 w-asctime ("ucrtbase.dll" "asctime") (address) "A struct tm in words."
  (w-put-cstring (w-cached :asctime (lambda () (w-allocate 32))) (w-octets (w-time-text (w-read-tm address)))) (w-cached :asctime (lambda () 0)))
(define-win32 w-ctime ("ucrtbase.dll" "_ctime64") (address) "A time in words."
  (let ((tm (w-write-tm (w-tm-address) (w-s64 (w-u64 address)))))
    (w-put-cstring (w-cached :asctime (lambda () (w-allocate 32))) (w-octets (w-time-text (w-read-tm tm)))) (w-cached :asctime (lambda () 0))))
(defun w-strftime-text (format tm)
  "strftime's text of FORMAT, in the C locale."
  (destructuring-bind (second minute hour date month year day yday &rest others) tm
    (declare (ignore others))
    (let ((hour12 (1+ (mod (1- hour) 12))) (full (+ 1900 year)))
      (with-output-to-string (out)
        (do ((i 0 (1+ i))) ((>= i (length format)))
          (let ((c (char format i)))
            (if (or (char/= c #\%) (>= (1+ i) (length format)))
                (write-char c out)
                (flet ((two (n) (format out "~2,'0D" n)))
                  (incf i)
                  (when (and (char= (char format i) #\#) (< (1+ i) (length format))) (incf i))
                  (case (char format i)
                    (#\Y (format out "~D" full)) (#\y (two (mod full 100))) (#\C (two (floor full 100))) (#\m (two (1+ month))) (#\d (two date))
                    (#\e (format out "~2D" date)) (#\H (two hour)) (#\I (two hour12)) (#\M (two minute)) (#\S (two second)) (#\j (format out "~3,'0D" (1+ yday)))
                    (#\p (write-string (if (< hour 12) "AM" "PM") out)) (#\a (write-string (nth day +w-days+) out :end 3)) (#\A (write-string (nth day +w-days+) out))
                    ((#\b #\h) (write-string (nth month +w-months+) out :end 3)) (#\B (write-string (nth month +w-months+) out))
                    (#\w (format out "~D" day)) (#\u (format out "~D" (if (= day 0) 7 day)))
                    (#\F (format out "~D-~2,'0D-~2,'0D" full (1+ month) date)) ((#\D #\x) (format out "~2,'0D/~2,'0D/~2,'0D" (1+ month) date (mod full 100)))
                    ((#\T #\X) (format out "~2,'0D:~2,'0D:~2,'0D" hour minute second)) (#\R (format out "~2,'0D:~2,'0D" hour minute))
                    (#\r (format out "~2,'0D:~2,'0D:~2,'0D ~A" hour12 minute second (if (< hour 12) "AM" "PM")))
                    (#\c (write-string (string-right-trim '(#\Newline) (w-time-text tm)) out))
                    (#\z (write-string "+0000" out)) (#\Z (write-string "UTC" out)) (#\n (terpri out)) (#\t (write-char #\Tab out)) (t (write-char (char format i) out)))))))))))
(define-win32-both w-strftime ("ucrtbase.dll" ("strftime") ("wcsftime")) (buffer size (format :text) tm) "A struct tm by a format: its length, zero when it does not fit."
  (let ((s (w-strftime-text format (w-read-tm tm)))) (if (< (length s) size) (progn (w-put-text buffer s wide?) (length s)) 0)))

;; for the C++ library's locales, which have only the C locale's names here: the last argument of _Strftime is _Gettnames's
(define-win32-both w-formatted-time ("ucrtbase.dll" ("_Strftime") ("_Wcsftime")) () "strftime." (if wide? (w-strftime-wide) (w-strftime)))
(define-win32-both w-day-names ("ucrtbase.dll" ("_Getdays") ("_W_Getdays")) () "The days' names, short and long, a colon before each, in a new block."
  (w-new-text (format nil "~{:~A:~A~}" (loop for day in +w-days+ collect (subseq day 0 3) collect day)) wide?))
(define-win32-both w-month-names ("ucrtbase.dll" ("_Getmonths") ("_W_Getmonths")) () "The months' names, short and long, a colon before each, in a new block."
  (w-new-text (format nil "~{:~A:~A~}" (loop for month in +w-months+ collect (subseq month 0 3) collect month)) wide?))
(define-win32 w-time-names ("ucrtbase.dll" "_Gettnames" "_W_Gettnames") () "A block that stands for the locale's names." (w-allocate 16 t))

(defun w-write-system-time (address filetime)
  "Write the FILETIME as a SYSTEMTIME at ADDRESS; one."
  (multiple-value-bind (seconds ticks) (floor filetime 10000000)
    (multiple-value-bind (second minute hour date month year day) (decode-universal-time (max 0 (- seconds 9435484800)) 0)
      (let ((b (make-array 16 :element-type '(unsigned-byte 8))))
        (loop for v in (list year month (mod (1+ day) 7) date hour minute second (floor ticks 10000)) for o from 0 by 2 do (put-u16 b o v))
        (w-write address b)
        1))))
(defun w-read-system-time (address)
  "The SYSTEMTIME at ADDRESS, now for zero, as a list: year month day-of-week day hour minute second milliseconds."
  (when (= address 0)
    (multiple-value-bind (second minute hour date month year day) (decode-universal-time (get-universal-time) 0)
      (return-from w-read-system-time (list year month (mod (1+ day) 7) date hour minute second 0))))
  (let ((b (w-read address 16))) (loop for o from 0 below 16 by 2 collect (u16 b o))))
(define-win32 w-filetime-to-system-time ("kernel32.dll" "FileTimeToSystemTime") (filetime result) "A FILETIME's date and time." (w-write-system-time result (w-u64 filetime)))
(define-win32 w-system-time-to-filetime ("kernel32.dll" "SystemTimeToFileTime") (address result) "A date and time as a FILETIME."
  (destructuring-bind (year month day date hour minute second milliseconds) (w-read-system-time address)
    (declare (ignore day))
    (cond ((not (and (<= 1900 year) (<= 1 month 12) (<= 1 date 31) (< hour 24) (< minute 60) (< second 60))) (w-fail 87))
          (t (w-put-u64 result (+ (* 10000 milliseconds) (w-date-filetime (encode-universal-time second minute hour date month year 0)))) 1))))
(define-win32 w-filetime-to-local ("kernel32.dll" "FileTimeToLocalFileTime" "LocalFileTimeToFileTime") (address result) "Local time is UTC." (w-put-u64 result (w-u64 address)) 1)
(define-win32 w-to-local-time ("kernel32.dll" "SystemTimeToTzSpecificLocalTime" "TzSpecificLocalTimeToSystemTime") (nil address result) "Local time is UTC." (w-write result (w-read address 16)) 1)
(define-win32 w-get-local-time ("kernel32.dll" "GetLocalTime" "GetSystemTime") (result) "The date and time, UTC." (w-write-system-time result (w-filetime)))
(define-win32 w-precise-time ("kernel32.dll" "GetSystemTimePreciseAsFileTime") (result) "Now as a FILETIME, from the realtime clock." (w-put-u64 result (+ (floor (realtime-ns) 100) 116444736000000000)) 0)
(define-win32 w-compare-filetime ("kernel32.dll" "CompareFileTime") (left right) "-1, 0 or 1 as LEFT is earlier, the same or later." (let ((l (w-u64 left)) (r (w-u64 right))) (cond ((< l r) -1) ((= l r) 0) (t 1))))
(define-win32 w-time-zone ("kernel32.dll" "GetTimeZoneInformation" "GetDynamicTimeZoneInformation") (result) "UTC, which has no summer time."
  (w-write result (make-array 172 :element-type '(unsigned-byte 8) :initial-element 0)) (w-put-wstring (+ result 4) "UTC") 0)

(defun w-picture (picture time)
  "The date or time TIME (W-READ-SYSTEM-TIME) by Windows' PICTURE: d dd ddd dddd M MM MMM MMMM yy yyyy h hh H HH m mm s ss t tt, text in ' '."
  (destructuring-bind (year month day date hour minute second milliseconds) time
    (declare (ignore milliseconds))
    (with-output-to-string (out)
      (let ((i 0) (n (length picture)))
        (do () ((>= i n))
          (let* ((c (char picture i)) (end (or (position c picture :start i :test #'char/=) n)) (count (- end i)))
            (flet ((number (v) (format out (if (= count 1) "~D" "~2,'0D") v)))
              (case c
                (#\' (let ((close (or (position #\' picture :start (1+ i)) n)))
                       (write-string (if (= close (1+ i)) "'" (subseq picture (1+ i) close)) out) (setq end (min n (1+ close)))))
                (#\d (cond ((< count 3) (number date)) (t (write-string (nth day +w-days+) out :end (if (= count 3) 3 nil)))))
                (#\M (cond ((< count 3) (number month)) (t (write-string (nth (1- month) +w-months+) out :end (if (= count 3) 3 nil)))))
                (#\y (if (< count 3) (format out "~2,'0D" (mod year 100)) (format out "~4,'0D" year)))
                (#\h (number (1+ (mod (1- hour) 12)))) (#\H (number hour)) (#\m (number minute)) (#\s (number second))
                (#\t (write-string (if (< hour 12) "AM" "PM") out :end (min count 2)))
                (t (write-string picture out :start i :end end))))
            (setq i end)))))))
(defun w-return-counted (string buffer size)
  "Give STRING and its NUL in the wide BUFFER of SIZE: the count with the NUL, which a size of zero asks for."
  (let ((n (1+ (length string))))
    (cond ((= size 0) n) ((> n size) (w-fail 122)) (t (w-put-wstring buffer string) n))))
(define-win32 w-get-date-format ("kernel32.dll" "GetDateFormatW" "GetDateFormatEx") (nil (flags :uint) time (picture :wide) buffer (size :int)) "A date by a picture, M/d/yyyy or a long one."
  (w-return-counted (w-picture (or picture (if (logtest flags 2) "dddd, MMMM d, yyyy" "M/d/yyyy")) (w-read-system-time time)) buffer size))
(define-win32 w-get-time-format ("kernel32.dll" "GetTimeFormatW" "GetTimeFormatEx") (nil (flags :uint) time (picture :wide) buffer (size :int)) "A time by a picture, or h:mm:ss tt."
  (w-return-counted (w-picture (or picture (if (logtest flags 2) "h:mm tt" "h:mm:ss tt")) (w-read-system-time time)) buffer size))
(define-win32 w-get-locale-info ("kernel32.dll" "GetLocaleInfoW" "GetLocaleInfoEx") (nil (kind :uint) buffer (size :int)) "What the English locale says of separators and formats."
  (let ((text (case (logand kind #xFFFF) (#xC ",") (#xE ".") (#xF ",") (#x10 "3;0") (#x11 "2") (#x1D "/") (#x1E ":") (#x1F "M/d/yyyy") (#x20 "dddd, MMMM d, yyyy")
                 (#x21 "0") (#x23 "0") (#x25 "0") (#x28 "AM") (#x29 "PM") (#x59 "en") (#x5A "US") (#x5C "en-US") (#x79 "h:mm tt") (#x1002 "United States")
                 (#x1001 "English") (#x1003 "h:mm:ss tt") (#x1004 "65001") (#xB "65001") (t nil))))
    (cond ((null text) (w-fail 87))
          ((logtest kind #x20000000)      ; LOCALE_RETURN_NUMBER
           (unless (= size 0) (w-put-u32 buffer (or (parse-integer text :junk-allowed t) 0))) 2)
          (t (w-return-counted text buffer size)))))
(define-win32 w-locale-id ("kernel32.dll" "GetUserDefaultLCID" "GetSystemDefaultLCID" "GetThreadLocale" "GetUserDefaultLangID" "GetSystemDefaultLangID" "GetUserDefaultUILanguage" "GetSystemDefaultUILanguage" "LocaleNameToLCID" "SetThreadUILanguage")
    () "U.S. English." #x409)
(define-win32 w-locale-name ("kernel32.dll" "GetUserDefaultLocaleName" "GetSystemDefaultLocaleName") (buffer (size :int)) "U.S. English's name." (w-return-counted "en-US" buffer size))

;;; ---- messages

(defparameter +w-error-texts+
  '((258 . "The wait operation timed out.")
    (231 . "All pipe instances are busy.")
    (995 . "The I/O operation has been aborted because of either a thread exit or an application request.")
    (996 . "Overlapped I/O event is not in a signaled state.")
    (997 . "Overlapped I/O operation is in progress.")
    (1168 . "Element not found.")
    (1225 . "The remote computer refused the network connection.")
    (10004 . "A blocking operation was interrupted by a call to WSACancelBlockingCall.")
    (10013 . "An attempt was made to access a socket in a way forbidden by its access permissions.")
    (10014 . "The system detected an invalid pointer address in attempting to use a pointer argument in a call.")
    (10022 . "An invalid argument was supplied.")
    (10035 . "A non-blocking socket operation could not be completed immediately.")
    (10038 . "An operation was attempted on something that is not a socket.")
    (10040 . "A message sent on a datagram socket was larger than the internal message buffer or some other network limit, or the buffer used to receive a datagram into was smaller than the datagram itself.")
    (10045 . "The attempted operation is not supported for the type of object referenced.")
    (10047 . "An address incompatible with the requested protocol was used.")
    (10048 . "Only one usage of each socket address (protocol/network address/port) is normally permitted.")
    (10049 . "The requested address is not valid in its context.")
    (10050 . "A socket operation encountered a dead network.")
    (10051 . "A socket operation was attempted to an unreachable network.")
    (10053 . "An established connection was aborted by the software in your host machine.")
    (10054 . "An existing connection was forcibly closed by the remote host.")
    (10056 . "A connect request was made on an already connected socket.")
    (10057 . "A request to send or receive data was disallowed because the socket is not connected and (when sending on a datagram socket using a sendto call) no address was supplied.")
    (10058 . "A request to send or receive data was disallowed because the socket had already been shut down in that direction with a previous shutdown call.")
    (10060 . "A connection attempt failed because the connected party did not properly respond after a period of time, or established connection failed because connected host has failed to respond.")
    (10061 . "No connection could be made because the target machine actively refused it.")
    (10065 . "A socket operation was attempted to an unreachable host.")
    (11001 . "No such host is known.")
    (11004 . "The requested name is valid, but no data of the requested type was found.")
    (0 . "The operation completed successfully.") (1 . "Incorrect function.") (2 . "The system cannot find the file specified.")
    (3 . "The system cannot find the path specified.") (5 . "Access is denied.") (6 . "The handle is invalid.")
    (8 . "Not enough memory resources are available to process this command.") (18 . "There are no more files.")
    (50 . "The request is not supported.") (80 . "The file exists.") (87 . "The parameter is incorrect.") (109 . "The pipe has been ended.")
    (122 . "The data area passed to a system call is too small.") (126 . "The specified module could not be found.")
    (127 . "The specified procedure could not be found.") (145 . "The directory is not empty.")
    (183 . "Cannot create a file when that file already exists.") (193 . "%1 is not a valid Win32 application.")
    (203 . "The system could not find the environment option that was entered.") (232 . "The pipe is being closed.")
    (267 . "The directory name is invalid."))
  "The system's messages for the errors these functions set.")

(defun w-insert-message (format insert)
  "FORMAT with FormatMessage's inserts: %1!format! by INSERT (a function of the number and the printf
conversion, NIL without one), %n a new line, %0 the end, %% and %c the character."
  (let ((i 0) (n (length format)))
    (with-output-to-string (out)
      (do () ((>= i n))
        (let ((c (char format i)) (next (if (< (1+ i) n) (char format (1+ i)) nil)))
          (cond ((or (char/= c #\%) (null next)) (write-char c out) (incf i))
                ((char= next #\0) (setq i n))
                ((char= next #\n) (write-char #\Return out) (write-char #\Newline out) (incf i 2))
                ((char= next #\r) (write-char #\Return out) (incf i 2))
                ((digit-char-p next)
                 (let* ((end (or (position-if-not #'digit-char-p format :start (1+ i) :end (min n (+ i 3))) (min n (+ i 3))))
                        (number (parse-integer format :start (1+ i) :end end)))
                   (let ((close (and (< end n) (char= (char format end) #\!) (position #\! format :start (1+ end)))))
                     (write-string (funcall insert number (and close (subseq format (1+ end) close))) out)
                     (setq i (if close (1+ close) end)))))
                (t (write-char next out) (incf i 2))))))))

(define-win32-both w-format-message ("kernel32.dll" ("FormatMessageA") ("FormatMessageW")) ((flags :uint) source (id :uint) nil buffer (size :uint) arguments)
  "A message from the caller's text or for a system error, with its inserts."
  (let* ((from-string (logtest flags #x400))
         (text (cond (from-string (w-text source wide?))
                     ((and (logtest flags #x1000) (assoc id +w-error-texts+))
                      (format nil "~A~C~C" (cdr (assoc id +w-error-texts+)) #\Return #\Newline))
                     (t nil)))
         (words (cond ((= arguments 0) 0) ((logtest flags #x2000) arguments) (t (w-u64 arguments))))
         (message (and text
                       (if (or (logtest flags #x200) (= words 0))
                           (if from-string text (w-insert-message text (lambda (k conversion) (declare (ignore conversion)) (format nil "%~D" k))))
                           (w-insert-message text
                                             (lambda (k conversion)
                                               (w-octets-units
                                                (w-format (w-octets (concatenate 'string "%" (or conversion "s")))
                                                          (w-va-list (+ words (* 8 (1- k)))) (if wide? :utf-8 nil)))))))))
    (cond ((null message) (w-fail 317))
          ((logtest flags #x100)          ; FORMAT_MESSAGE_ALLOCATE_BUFFER
           (w-put-u64 buffer (w-new-text message wide?)) (length message))
          (t (if wide? (w-return-message message buffer size) (w-return-narrow message buffer size))))))
(defun w-return-message (message buffer size)
  "Give MESSAGE in the wide BUFFER of SIZE: its length, or zero with error 122."
  (cond ((< (length message) size) (w-put-wstring buffer message) (length message)) (t (w-fail 122))))

;;; ---- the shell

(define-win32 w-command-line-to-argv ("shell32.dll" "CommandLineToArgvW") ((line :wide) count) "A command line's arguments: one block with their pointers and texts."
  (let* ((words (if (string= line "") (list (w-module/path (w-exe))) (w-parse-command-line line)))
         (at (* 8 (1+ (length words)))) (address (w-allocate (+ at (* 2 (reduce #'+ words :key (lambda (s) (1+ (length s)))))))))
    (loop for word in words for k from 0
          do (w-put-u64 (+ address (* 8 k)) (+ address at))
             (w-put-wstring (+ address at) word)
             (incf at (* 2 (1+ (length word)))))
    (w-put-u64 (+ address (* 8 (length words))) 0)
    (w-put-u32 count (length words))
    address))
(define-win32 w-sh-get-file-info ("shell32.dll" "SHGetFileInfoW") ((name :wide) nil nil nil (flags :uint)) "With SHGFI_EXETYPE, a program's signature, its subsystem version above it when it has windows; else zero."
  (let* ((key (and (logtest flags #x2000) (w-find-file name))) (b (and key (w-file-octets key)))
         (pe (and b (> (length b) 256) (= (u16 b 0) #x5A4D) (little-endian-u32 b #x3C))))
    (cond ((not (and pe (< (+ pe 96) (length b)) (= (little-endian-u32 b pe) #x4550))) 0)
          ((= (u16 b (+ pe 24 68)) 2) (logior #x4550 (ash (logior (ash (u16 b (+ pe 24 48)) 8) (u16 b (+ pe 24 50))) 16)))
          (t #x4550))))
(define-win32 w-find-executable ("shell32.dll" "FindExecutableW") ((name :wide) (directory :wide) result) "A program's path; 31 (no association) for another file, 2 for none."
  (let ((path (w-search-path name (if directory (cons directory (w-search-directories)) (w-search-directories)) ".exe")))
    (cond ((null path) 2)
          ((search ".exe" path :test #'char-equal) (w-put-wstring result path) 33)
          (t 31))))

(defun w-delete-tree (key)
  "Delete the file or directory KEY, a DJOS path, and what is in it; true."
  (cond ((path-directory? key)
         (dolist (name (w-directory-names key)) (w-delete-tree (concatenate 'string (directory-key key) name)))
         (ignore-errors (delete-directory (directory-key key))))
        (t (delete-file key)))
  t)
(define-win32 w-sh-file-operation ("shell32.dll" "SHFileOperationW") (operation) "FO_DELETE (3), directories' contents too: zero, or an error."
  (let ((key (w-find-path (w-wstring (w-u64 (+ operation 16))))))
    (cond ((/= (w-u32 (+ operation 8)) 3) 120) ((null key) 2) ((eql (w-changing (w-delete-tree key)) 1) 0) (t 5))))
(define-win32 w-reg-no-more ("advapi32.dll" "RegEnumKeyExW" "RegEnumValueW") () "No more items: the registry here is not listed." 259)
(define-win32 w-reg-not-there ("advapi32.dll" "RegDeleteKeyW" "RegDeleteValueW" "RegDeleteTreeW") () "File not found: nothing is deleted from the registry." 2)
(define-win32 w-no-security ("advapi32.dll" "GetFileSecurityW" "GetSecurityDescriptorOwner" "LookupAccountSidW" "OpenProcessToken" "OpenThreadToken" "GetTokenInformation")
    () "Fail with error 50: files and processes have no Windows security here." (w-fail 50))

;;; ---- what a program can ask of the machine and is told little about

(define-win32 w-unsupported ("kernel32.dll" "OpenProcess" "OpenThread" "GetFileInformationByHandleEx" "SetFileInformationByHandle" "DeviceIoControl"
                             "CreateSymbolicLinkW" "CreateHardLinkW" "SetVolumeLabelW" "GetConsoleScreenBufferInfoEx" "GetCurrentConsoleFont" "GetCurrentConsoleFontEx"
                             "AllocConsole" "AttachConsole" "FreeConsole" "GenerateConsoleCtrlEvent" "PeekConsoleInputW" "PeekConsoleInputA" "CreateToolhelp32Snapshot" "ReadDirectoryChangesW" "FindResourceW" "FindResourceExW")
    () "Fail with error 50 (not supported): these have no counterpart." (w-fail 50))
(define-win32 w-affinity ("kernel32.dll" "GetProcessAffinityMask") (nil process-mask system-mask) "The program may use every processor."
  (let ((mask (1- (ash 1 (min 64 (w-processors)))))) (w-put-u64 process-mask mask) (w-put-u64 system-mask mask) 1))
(define-win32 w-process-times ("kernel32.dll" "GetProcessTimes" "GetThreadTimes") (nil created ended system user) "Zero times but now for the start."
  (w-put-u64 created (w-filetime)) (w-put-u64 ended 0) (w-put-u64 system 0) (w-put-u64 user 0) 1)
(define-win32 w-memory-status ("kernel32.dll" "GlobalMemoryStatusEx") (result) "2 GiB, half of them free."
  (w-put-u32 (+ result 4) 50)
  (loop for o from 8 below 56 by 16 do (w-put-u64 (+ result o) (ash 1 31)) (w-put-u64 (+ result o 8) (ash 1 30)))
  (w-put-u64 (+ result 56) 0) 1)
(define-win32 w-drive-strings ("kernel32.dll" "GetLogicalDriveStringsW") ((size :uint) buffer) "Drive C:." (when (> size 4) (w-write buffer (w-wide-octets (format nil "C:\\~C" (code-char 0))))) 4)
(define-win32 w-image-name ("kernel32.dll" "QueryFullProcessImageNameW") (nil nil buffer size) "The program's path."
  (let ((path (w-module/path (w-exe)))) (cond ((< (length path) (w-u32 size)) (w-put-wstring buffer path) (w-put-u32 size (length path)) 1) (t (w-fail 122)))))
(define-win32 w-mul-div ("kernel32.dll" "MulDiv") ((a :int) (b :int) (c :int)) "A times B over C, rounded." (if (= c 0) -1 (round (* a b) c)))

;;; ---- mathematics

(defun w-single-bits (bits)
  "The bits of the float nearest to the double whose bits are BITS."
  (let ((x (w-double-bits bits)) (sign (ash (ldb (byte 1 63) bits) 31)))
    (cond ((/= x x) #x7FC00000)
          ((not (<= (abs x) 3.4028235677973366d38)) (logior sign #x7F800000))
          ((< (abs x) 1.1754943508222875d-38) (logior sign (round (* (rational (abs x)) (expt 2 149)))))
          (t (ldb (byte 32 0) (%single-bits (coerce x 'single-float)))))))
(defun w-single (bits)
  "The float whose bits are the low 32 of BITS, as a double's bits."
  (let ((sign (ash (ldb (byte 1 31) bits) 63)) (exponent (ldb (byte 8 23) bits)) (fraction (ldb (byte 23 0) bits)))
    (case exponent
      (255 (logior sign (ash #x7FF 52) (ash fraction 29)))
      (0 (logior sign (w-bits-of-double (scale-float (coerce fraction 'double-float) -149))))
      (t (logior sign (ash (+ exponent 896) 52) (ash fraction 29))))))
(defun w-log-gamma (x)
  "The natural logarithm of the magnitude of the gamma function of the double X (Lanczos' approximation)."
  (if (< x 1/2)
      (- (log (abs (/ pi (sin (* pi x))))) (w-log-gamma (- 1 x)))
      (let* ((x (- x 1)) (t0 (+ x 7.5d0))
             (sum (loop with sum = 0.99999999999980993d0 for i from 1
                        for c in '(676.5203681218851d0 -1259.1392167224028d0 771.32342877765313d0 -176.61502916214059d0 12.507343278686905d0
                                   -0.13857109526572012d0 9.9843695780195716d-6 1.5056327351493116d-7)
                        do (incf sum (/ c (+ x i))) finally (return sum))))
        (+ (* 0.5d0 (log (* 2 pi))) (* (+ x 0.5d0) (log t0)) (- t0) (log sum)))))

(defun w-calculate (thunk)
  "THUNK's number as a double's bits, NaN's when the operation has no value."
  (handler-case (let ((x (funcall thunk))) (if (complexp x) #x7FF8000000000000 (w-bits-of-double x)))
    (error () #x7FF8000000000000)))
(defun w-finite? (x) "Whether the double X is neither infinite nor NaN." (and (= x x) (<= (abs x) most-positive-double-float)))

(defmacro define-win32-math (kind variables &rest entries)
  "ENTRIES are (name (import...) expression): functions of the doubles VARIABLES, called through stubs of KIND."
  `(progn ,@(mapcar (lambda (entry)
                      `(define-win32 ,(first entry) ("ucrtbase.dll" ,kind ,@(second entry)) ,(mapcar (lambda (v) (list v :double)) variables)
                         "This function of doubles; NaN where it has no value." (w-calculate (lambda () ,(third entry)))))
                    entries)))
(define-win32-math :ldexp (x)
  (w-sin ("sin") (sin x)) (w-cos ("cos") (cos x)) (w-tan ("tan") (tan x)) (w-asin ("asin") (asin x)) (w-acos ("acos") (acos x))
  (w-atan ("atan") (atan x)) (w-sinh ("sinh") (sinh x)) (w-cosh ("cosh") (cosh x)) (w-tanh ("tanh") (tanh x)) (w-exp ("exp") (exp x))
  (w-log2 ("log2") (/ (log x) (log 2d0))) (w-exp2 ("exp2") (expt 2d0 x)) (w-sqrt ("sqrt") (if (< x 0) (error "Of a negative number.") (sqrt x)))
  (w-cbrt ("cbrt") (if (< x 0) (- (expt (- x) (/ 1d0 3))) (expt x (/ 1d0 3)))) (w-fabs ("fabs") (abs x))
  (w-floor ("floor") (if (w-finite? x) (floor x) x)) (w-ceil ("ceil") (if (w-finite? x) (ceiling x) x))
  (w-trunc ("trunc") (if (w-finite? x) (truncate x) x)) (w-rint ("rint" "nearbyint") (if (w-finite? x) (round x) x))
  (w-round ("round") (if (w-finite? x) (* (if (< x 0) -1 1) (floor (+ (rational (abs x)) 1/2))) x)))
(defun w-log-bits (x scale)
  "The bits of X's logarithm times SCALE: minus infinity's of zero, NaN's of a negative number."
  (cond ((= x 0) #xFFF0000000000000) ((< x 0) #x7FF8000000000000) (t (w-calculate (lambda () (* scale (log x)))))))
(define-win32 w-log ("ucrtbase.dll" :ldexp "log") ((x :double)) "The natural logarithm." (w-log-bits x 1d0))
(define-win32 w-log10 ("ucrtbase.dll" :ldexp "log10") ((x :double)) "The decimal logarithm." (w-log-bits x (/ (log 10d0))))
(define-win32-math :math2 (x y)
  (w-pow ("pow") (cond ((= y 0) 1) ((and (= y (ffloor y)) (< (abs y) 1024)) (expt x (floor y))) (t (expt x y))))
  (w-atan2 ("atan2") (atan x y)) (w-hypot ("hypot" "_hypot") (sqrt (+ (* x x) (* y y)))) (w-fmod ("fmod") (rem (rational x) (rational y)))
  (w-fmax ("fmax") (max x y)) (w-fmin ("fmin") (min x y)) (w-copysign ("copysign" "_copysign") (float-sign y (abs x))))
(define-win32 w-modf ("ucrtbase.dll" :ldexp "modf") ((x :double) result) "A double's fraction; its whole part is stored."
  (multiple-value-bind (whole part) (if (w-finite? x) (truncate x) (values x 0)) (w-put-u64 result (w-bits-of-double whole)) (w-bits-of-double part)))
(define-win32 w-frexp ("ucrtbase.dll" :ldexp "frexp") ((x :double) result) "A double's fraction from 1/2 to 1; its power of two is stored."
  (if (or (= x 0) (not (w-finite? x)))
      (progn (w-put-u32 result 0) (w-bits-of-double x))
      (multiple-value-bind (fraction exponent sign) (decode-float x) (w-put-u32 result exponent) (w-bits-of-double (* sign fraction)))))
(define-win32 w-lgamma ("ucrtbase.dll" :ldexp "lgamma" "lgammal") ((x :double)) "The gamma function's logarithm; infinity's bits at its poles."
  (if (and (w-finite? x) (<= x 0) (= x (ffloor x))) #x7FF0000000000000 (w-calculate (lambda () (w-log-gamma x)))))
(define-win32 w-lgammaf ("ucrtbase.dll" :ldexp "lgammaf") (bits) "The gamma function's logarithm, of a float."
  (let ((x (w-double-bits (w-single bits)))) (w-single-bits (if (and (w-finite? x) (<= x 0) (= x (ffloor x))) #x7FF0000000000000 (w-calculate (lambda () (w-log-gamma x)))))))
(define-win32 w-powf ("ucrtbase.dll" :math2 "powf") (left right) "A float to the power of another."
  (let ((x (w-double-bits (w-single left))) (y (w-double-bits (w-single right))))
    (w-single-bits (w-calculate (lambda () (cond ((= y 0) 1) ((= y (ffloor y)) (expt x (floor y))) (t (expt x y))))))))
(define-win32 w-dsign ("ucrtbase.dll" :ldexp "_dsign") (bits) "A double's sign bit, #x8000 when it is set." (ash (ldb (byte 1 63) bits) 15))
(define-win32 w-fdsign ("ucrtbase.dll" :ldexp "_fdsign") (bits) "A float's sign bit, #x8000 when it is set." (ash (ldb (byte 1 31) bits) 15))
(define-win32 w-fdclass ("ucrtbase.dll" :ldexp "_fdclass") (bits) "_dclass, of a float."
  (let ((exponent (ldb (byte 8 23) bits)) (fraction (ldb (byte 23 0) bits)))
    (case exponent (255 (if (= fraction 0) 1 2)) (0 (if (= fraction 0) 0 -2)) (t -1))))
(define-win32 w-isnan ("ucrtbase.dll" :ldexp "_isnan") ((x :double)) "Whether a double is NaN." (w-truth (/= x x)))
(define-win32 w-finite ("ucrtbase.dll" :ldexp "_finite") ((x :double)) "Whether a double is finite." (w-truth (w-finite? x)))
(define-win32 w-dclass ("ucrtbase.dll" :ldexp "_dclass") ((x :double)) "FP_NAN, FP_INFINITE, FP_ZERO, FP_SUBNORMAL or FP_NORMAL."
  (cond ((/= x x) 2) ((not (w-finite? x)) 1) ((= x 0) 0) ((< (abs x) 2.2250738585072014d-308) -2) (t -1)))

;;; ---- the version of Windows, compared

(define-win32 w-ver-set-condition-mask ("kernel32.dll" "VerSetConditionMask") (mask (type :uint) (condition :uint))
  "MASK with CONDITION (3 bits) for each VER_ field of TYPE, at three times the field's bit's position."
  (let ((mask (ldb (byte 64 0) mask)))
    (dotimes (bit 8 mask)
      (when (logbitp bit type) (setq mask (dpb condition (byte 3 (* 3 bit)) mask))))))
(defun w-version-compare? (ours theirs condition)
  "Whether OURS stands to THEIRS (lists compared in order) as the VER_ CONDITION says."
  (let ((order (do ((a ours (rest a)) (b theirs (rest b))) ((or (null a) (/= (first a) (first b))) (cond ((null a) 0) ((< (first a) (first b)) -1) (t 1))))))
    (case condition (1 (= order 0)) (2 (> order 0)) (3 (>= order 0)) (4 (< order 0)) (5 (<= order 0)) (t nil))))
(define-win32-both w-verify-version-info ("kernel32.dll" ("VerifyVersionInfoA") ("VerifyVersionInfoW")) (info (type :uint) mask)
  "Compare Windows 10.0.19045, workstation, no service pack, with the OSVERSIONINFOEX's fields TYPE names, by the
conditions of MASK: major, minor and service pack together, by the first condition given, the others alone."
  (let* ((mask (ldb (byte 64 0) mask))
         (sp (if wide? 276 148))
         (fields (list (list 2 10 (w-u32 (+ info 4))) (list 1 0 (w-u32 (+ info 8)))
                       (list #x20 0 (w-u16 (+ info sp))) (list #x10 0 (w-u16 (+ info sp 2)))))
         (chosen (remove-if-not (lambda (f) (logtest type (first f))) fields))
         (condition-of (lambda (bit) (ldb (byte 3 (* 3 (1- (integer-length bit)))) mask)))
         (ok (and (or (null chosen)
                      (w-version-compare? (mapcar #'second chosen) (mapcar #'third chosen) (funcall condition-of (first (first chosen)))))
                  (or (not (logtest type 4)) (w-version-compare? '(19045) (list (w-u32 (+ info 12))) (funcall condition-of 4)))
                  (or (not (logtest type 8)) (w-version-compare? '(2) (list (w-u32 (+ info 16))) (funcall condition-of 8)))
                  (or (not (logtest type #x80)) (w-version-compare? '(1) (list (aref (w-read (+ info sp 6) 1) 0)) (funcall condition-of #x80))))))
    (if ok 1 (w-fail 1150 0))))
