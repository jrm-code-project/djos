;;; -*- mode: lisp; -*-
;;; Pathnames (OS.md 11, RUNTIME.md): the Common Lisp pathname functions for the data volume, in the
;;; subset DJOS-COMPILER accepts.  *PATHNAME-PROGRAM* is cold member 2 (COLD.md 7.1) and part of the
;;; OS session; the storage stack (STORAGE.LISP) builds on it.
;;;
;;; A pathname is an instance of eight slots: 0 the tag 112 (a fixnum, so the printer
;;; and EQUAL recognize pathnames without the package system; packages hold a string there and
;;; structures a symbol), 1 host, 2 device, 3 directory, 4 name, 5 type, 6 version, 7 the namestring,
;;; made once since pathnames are never changed.
;;;
;;; Namestrings are POSIX-like: components separated by / (\ is accepted when parsing), a leading /
;;; for an absolute directory, the type after the last dot of the file name (a leading dot is part
;;; of the name).  A component * is :WILD; other components with * or ? are kept as strings and
;;; match as patterns.  Host, device and version are always NIL: there is one volume, and no
;;; logical pathnames yet.

(in-package "DJOS-OS")

(defparameter *pathname-program*
  '((defun pathnamep (x) (and (instancep x) (eq (object-ref x 0) 112)))
    (defun make-pathname-object (directory name type)
      (let ((p (make-instance-object 8)))
        (progn (object-set p 0 112)
               (object-set p 1 nil)
               (object-set p 2 nil)
               (object-set p 3 directory)
               (object-set p 4 name)
               (object-set p 5 type)
               (object-set p 6 nil)
               (object-set p 7 (unparse-pathname directory name type))
               p)))

    ;; namestrings
    (defun component-text (c) (if (eq c (intern-keyword "WILD")) "*" c))
    (defun unparse-directory (directory)
      (if (null directory) ""
          (let ((s (if (eq (car directory) (intern-keyword "ABSOLUTE")) "/" "")))
            (progn (dolist (c (cdr directory)) (setq s (string-append (string-append s (component-text c)) "/")))
                   s))))
    (defun unparse-file (name type)
      (let ((s (if name (component-text name) "")))
        (if type (string-append (string-append s ".") (component-text type)) s)))
    (defun unparse-pathname (directory name type)
      (string-append (unparse-directory directory) (unparse-file name type)))
    (defun parse-component (s) (if (string= s "*") (intern-keyword "WILD") s))
    (defun separator? (c) (or (= c 47) (= c 92)))
    ;; the position of the dot that starts the type, or -1; a leading dot is part of the name
    (defun type-dot (s)
      (let ((i (- (string-length s) 1)) (r -1))
        (progn (while (and (> i 0) (< r 0))
                 (if (= (schar s i) 46) (setq r i) nil)
                 (setq i (- i 1)))
               r)))
    (defun parse-file (directory file)
      (if (= (string-length file) 0) (make-pathname-object directory nil nil)
          (let ((dot (type-dot file)))
            (if (< dot 0)
                (make-pathname-object directory (parse-component file) nil)
                (make-pathname-object directory (parse-component (substring file 0 dot))
                                      (parse-component (substring file (+ dot 1) (string-length file))))))))
    (defun parse-path-text (s)
      (let ((n (string-length s)) (i 0) (start 0) (parts nil))
        (progn (while (< i n)
                 (if (separator? (schar s i))
                     (progn (if (> i start) (setq parts (cons (parse-component (substring s start i)) parts)) nil)
                            (setq start (+ i 1)))
                     nil)
                 (setq i (+ i 1)))
               (parse-file (if (and (> n 0) (separator? (schar s 0)))
                               (cons (intern-keyword "ABSOLUTE") (reverse parts))
                               (if parts (cons (intern-keyword "RELATIVE") (reverse parts)) nil))
                           (substring s start n)))))
    (defun parse-namestring (x)
      (cond ((pathnamep x) x)
            ((stringp x) (parse-path-text x))
            (t (trap-type))))
    (defun pathname (x) (parse-namestring x))
    (defun namestring (x) (object-ref (pathname x) 7))
    (defun file-namestring (x) (let ((p (pathname x))) (unparse-file (object-ref p 4) (object-ref p 5))))
    (defun directory-namestring (x) (unparse-directory (object-ref (pathname x) 3)))

    ;; components
    (defun pathname-host (x) (object-ref (pathname x) 1))
    (defun pathname-device (x) (object-ref (pathname x) 2))
    (defun pathname-directory (x) (copy-list (object-ref (pathname x) 3)))
    (defun pathname-name (x) (object-ref (pathname x) 4))
    (defun pathname-type (x) (object-ref (pathname x) 5))
    (defun pathname-version (x) (object-ref (pathname x) 6))

    ;; MAKE-PATHNAME's keyword arguments as a list (:name "a" :type "b" ...).  Compiled code has no
    ;; &key and at most six parameters, so the compiled MAKE-PATHNAME takes up to three keyword
    ;; pairs as optional parameters; the REPL's MAKE-PATHNAME, an interpreted &rest function, passes
    ;; any number as a list (STORAGE-INSTALL-COMMANDS)
    (defun directory-argument (v)
      (cond ((null v) nil)
            ((eq v (intern-keyword "WILD")) (list (intern-keyword "ABSOLUTE") v))
            ((stringp v) (list (intern-keyword "ABSOLUTE") (parse-component v)))
            ((and (consp v) (or (eq (car v) (intern-keyword "ABSOLUTE")) (eq (car v) (intern-keyword "RELATIVE"))))
             (let ((r (list (car v))))
               (progn (dolist (c (cdr v))
                        (setq r (cons (cond ((stringp c) (parse-component c))
                                            ((eq c (intern-keyword "WILD")) c)
                                            (t (trap-type)))
                                      r)))
                      (reverse r))))
            (t (trap-type))))
    (defun component-argument (v)
      (cond ((null v) nil)
            ((eq v (intern-keyword "WILD")) v)
            ((stringp v) (parse-component v))
            (t (trap-type))))
    (defun make-pathname-from-list (arguments)
      (let ((defaults nil) (directory nil) (name nil) (type nil)
            (directory? nil) (name? nil) (type? nil) (l arguments))
        (progn (while (consp l)
                 (let ((k (car l)) (v (car (cdr l))))
                   (cond ((eq k (intern-keyword "DEFAULTS")) (setq defaults (pathname v)))
                         ((eq k (intern-keyword "DIRECTORY")) (progn (setq directory (directory-argument v)) (setq directory? t)))
                         ((eq k (intern-keyword "NAME")) (progn (setq name (component-argument v)) (setq name? t)))
                         ((eq k (intern-keyword "TYPE")) (progn (setq type (component-argument v)) (setq type? t)))
                         ((or (eq k (intern-keyword "HOST")) (eq k (intern-keyword "DEVICE")) (eq k (intern-keyword "VERSION"))) nil)
                         (t (trap-type))))
                 (setq l (cdr (cdr l))))
               (make-pathname-object (if directory? directory (if defaults (object-ref defaults 3) nil))
                                     (if name? name (if defaults (object-ref defaults 4) nil))
                                     (if type? type (if defaults (object-ref defaults 5) nil))))))
    (defun make-pathname (&optional k1 v1 k2 v2 k3 v3)
      (make-pathname-from-list (cons k1 (cons v1 (cons k2 (cons v2 (cons k3 (cons v3 nil))))))))

    ;; MERGE-PATHNAMES: missing components come from DEFAULTS (the root when omitted); a relative
    ;; directory is appended to an absolute default one
    (defun merge-directories (directory default)
      (cond ((null directory) default)
            ((and (eq (car directory) (intern-keyword "RELATIVE")) default)
             (cons (car default) (append (cdr default) (cdr directory))))
            (t directory)))
    (defun merge-pathnames (x &optional (defaults nil))
      (let ((p (pathname x))
            (d (if defaults (pathname defaults) (make-pathname-object (list (intern-keyword "ABSOLUTE")) nil nil))))
        (make-pathname-object (merge-directories (object-ref p 3) (object-ref d 3))
                              (if (object-ref p 4) (object-ref p 4) (object-ref d 4))
                              (if (object-ref p 5) (object-ref p 5) (object-ref d 5)))))

    ;; wildcards: * matches any run of characters and ? one character, without regard to case
    (defun wild? (s)
      (let ((i 0) (r nil))
        (progn (while (< i (string-length s))
                 (if (or (= (schar s i) 42) (= (schar s i) 63)) (setq r t) nil)
                 (setq i (+ i 1)))
               r)))
    ;; Latin-1 letters too, as FAT compares names (STORAGE.LISP)
    (defun upcase-code (c)
      (if (or (and (>= c 97) (<= c 122)) (and (>= c 224) (<= c 254) (not (= c 247)))) (- c 32) c))
    ;; does the pattern P from position I match the name S from position J?
    (defun wild-match? (p i s j)
      (cond ((= i (string-length p)) (= j (string-length s)))
            ((= (schar p i) 42) (or (wild-match? p (+ i 1) s j)
                                    (and (< j (string-length s)) (wild-match? p i s (+ j 1)))))
            ((= j (string-length s)) nil)
            ((or (= (schar p i) 63) (= (upcase-code (schar p i)) (upcase-code (schar s j))))
             (wild-match? p (+ i 1) s (+ j 1)))
            (t nil)))
    (defun wild-component? (c) (or (eq c (intern-keyword "WILD")) (and (stringp c) (wild? c))))
    (defun wild-pathname-p (x)
      (let ((p (pathname x)) (r nil))
        (progn (dolist (c (cdr (object-ref p 3))) (if (wild-component? c) (setq r t) nil))
               (or r (wild-component? (object-ref p 4)) (wild-component? (object-ref p 5))))))
    ;; a component C against the wildcard's W: a missing W matches anything
    (defun component-match? (c w)
      (cond ((null w) t)
            ((eq w (intern-keyword "WILD")) t)
            ((and (stringp c) (stringp w)) (wild-match? w 0 c 0))
            (t (eq c w))))
    (defun components-match? (cs ws)
      (cond ((and (null cs) (null ws)) t)
            ((or (null cs) (null ws)) nil)
            ((component-match? (car cs) (car ws)) (components-match? (cdr cs) (cdr ws)))
            (t nil)))
    (defun pathname-match-p (x wildcard)
      (let ((p (pathname x)) (w (pathname wildcard)))
        (and (or (null (object-ref w 3)) (components-match? (object-ref p 3) (object-ref w 3)))
             (component-match? (object-ref p 4) (object-ref w 4))
             (component-match? (object-ref p 5) (object-ref w 5))))))
  "The pathname functions; the storage stack's DIRECTORY, PROBE-FILE and TRUENAME return them.")

(defun pathname-program ()
  "*PATHNAME-PROGRAM*, as the cold set names it (COLD.LISP)."
  *pathname-program*)
