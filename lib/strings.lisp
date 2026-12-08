;;; Library member 2: string functions (LIBRARY.md).  Characters are Latin-1 codes, as SCHAR and
;;; STRING-SET see them.

(defun char-upcase-code (c)
  (if (or (and (>= c 97) (<= c 122)) (and (>= c 224) (<= c 254) (not (= c 247)))) (- c 32) c))

(defun char-downcase-code (c)
  (if (or (and (>= c 65) (<= c 90)) (and (>= c 192) (<= c 222) (not (= c 215)))) (+ c 32) c))

;;; (map-string f s): a new string of (f code) for each character code of S
(defun map-string (f s)
  (let ((n (string-length s)) (r (make-string (string-length s))) (i 0))
    (progn (while (< i n) (string-set r i (funcall f (schar s i))) (setq i (+ i 1)))
           r)))

(defun string-upcase (s) (map-string (function char-upcase-code) s))

(defun string-downcase (s) (map-string (function char-downcase-code) s))

(defun string-reverse (s)
  (let ((n (string-length s)) (r (make-string (string-length s))) (i 0))
    (progn (while (< i n) (string-set r i (schar s (- n (+ i 1)))) (setq i (+ i 1)))
           r)))

;;; (string-join strings separator): the STRINGS with SEPARATOR between them
(defun string-join (strings separator)
  (if (null strings)
      ""
      (let ((r (car strings)))
        (progn (dolist (x (cdr strings)) (setq r (string-append r (string-append separator x))))
               r))))

;;; (split-string s separator): the pieces of S between occurrences of SEPARATOR's first character
(defun split-string (s separator)
  (let ((c (schar separator 0)) (n (string-length s)) (start 0) (i 0) (r nil))
    (progn (while (< i n)
             (if (= (schar s i) c)
                 (progn (setq r (cons (substring s start i) r)) (setq start (+ i 1)))
                 nil)
             (setq i (+ i 1)))
           (reverse (cons (substring s start n) r)))))

(defun string-prefix-p (prefix s)
  (and (<= (string-length prefix) (string-length s))
       (string= prefix (substring s 0 (string-length prefix)))))

;;; (string-search needle haystack): the index of the first occurrence of NEEDLE, or NIL
(defun string-search (needle haystack)
  (let ((n (string-length needle)) (limit (- (string-length haystack) (string-length needle)))
        (i 0) (r nil))
    (progn (while (and (null r) (<= i limit))
             (if (string= needle (substring haystack i (+ i n))) (setq r i) nil)
             (setq i (+ i 1)))
           r)))
