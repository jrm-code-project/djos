;;; -*- mode: lisp; -*-
;;; Packages (CLHS 11), over the representation of boot.lisp.

(in-package "DJOS-SYSTEM")

(defun packagep (x)
  "Test whether X has the runtime's nine-word package representation."
  (and (instancep x) (fixnump (%object-ref x 0)) (= (%object-length x) 9)))

(defun %package-tables (p)
  "Return P's internal and external symbol tables as two values."
  (values (%object-ref p 5) (%object-ref p 6)))

(defun package-name (p)
  "Return the primary name of the designated package, NIL for a deleted package object."
  (%object-ref (find-package-or-lose p) 1))
(defun package-nicknames (p)
  "Return the alternate names of the package designated by P."
  (%object-ref (find-package-or-lose p) 2))
(defun package-use-list (p)
  "List the packages from which P directly inherits external symbols."
  (%object-ref (find-package-or-lose p) 3))
(defun package-used-by-list (p)
  "List the packages that directly use P."
  (%object-ref (find-package-or-lose p) 4))
(defun package-shadowing-symbols (p)
  "Return the symbols designated to shadow inherited names in P."
  (%object-ref (find-package-or-lose p) 7))
(defun list-all-packages ()
  "Return a fresh list of the packages in the runtime registry."
  (copy-list (%raw-call %registry)))

(defun simple-string-of (s)
  "Return S if simple; otherwise copy its characters into a simple string."
  ;; the package tables hash and compare simple strings only
  (if (simple-string-representation-p s)
      s
      (let* ((n (length s)) (r (new-string n (array-element-type s))))
        (dotimes (i n r) (%set-schar r i (char s i))))))

(defun name-string (name)
  "Require a string and normalize it for package table lookup."
  ;; FIND-SYMBOL and INTERN take a string, not a string designator
  (unless (stringp name) (error 'type-error :datum name :expected-type 'string))
  (simple-string-of name))

(defun find-package (name)
  "Accept a package directly or look it up by name or nickname, returning NIL on failure."
  (if (packagep name)
      name
      (%raw-call %package-named (simple-string-of (string name)))))

(defun find-package-or-lose (designator)
  "Resolve DESIGNATOR or signal a package error naming it."
  (or (find-package designator)
      (error 'simple-package-error :package designator
             :format-control "The package ~S does not exist." :format-arguments (list designator))))

(defvar *package* (find-package "COMMON-LISP-USER")
  "Current package for reading, interning and package operations that omit a package.")

(defun make-package (name &key nicknames (use nil))
  "Create a package with NICKNAMES and USE dependencies, offering restarts for name clashes."
  (let ((name (simple-string-of (string name))))
    (when (find-package name)
      ;; a correctable error (CLHS MAKE-PACKAGE): CONTINUE returns the existing package
      (restart-case (error 'simple-package-error :package name
                           :format-control "A package named ~S already exists." :format-arguments (list name))
        (continue ()
          :report (lambda (s) (format s "Return the existing package ~S." name))
          (return-from make-package (find-package name)))))
    (dolist (n nicknames)
      (let ((n (string n)))
        (when (find-package n)
          (restart-case (error 'simple-package-error :package n
                               :format-control "A package named ~S already exists." :format-arguments (list n))
            (continue ()
              :report (lambda (s) (format s "Leave out the nickname ~S." n))
              (setq nicknames (remove n nicknames :test #'string=)))))))
    (let ((p (%raw-call %raw-make-package (copy-seq name))))
      (%object-set p 2 (mapcar (lambda (n) (copy-seq (simple-string-of (string n)))) nicknames))
      (use-package use p)
      p)))

(defun package-find-own (name p)
  "The symbol named NAME present in P and :EXTERNAL or :INTERNAL, or NIL NIL."
  (let ((s (%raw-call %table-find (%object-ref p 6) name)))
    ;; the symbol NIL is found as NIL: tell it apart from no symbol
    (when (and (null s) (string= name "NIL") (eq p (find-package "COMMON-LISP")))
      (return-from package-find-own (values nil :external)))
    (if s
        (values s :external)
        (let ((s (%raw-call %table-find (%object-ref p 5) name)))
          (if s (values s :internal) (values nil nil))))))

(defun find-symbol (name &optional (package *package*))
  "Return the accessible symbol and its status, or two NILs when NAME is inaccessible."
  (let ((p (find-package-or-lose package)) (name (name-string name)))
    (multiple-value-bind (s status) (package-find-own name p)
      (cond
        (status (values s status))
        ;; NIL is static, in no table: it is external in COMMON-LISP
        ((and (string= name "NIL") (eq p (find-package "COMMON-LISP"))) (values nil :external))
        (t
          (dolist (used (%object-ref p 3) (values nil nil))
            (let ((s (%raw-call %table-find (%object-ref used 6) name)))
              (when s (return (values s :inherited)))
              (when (and (string= name "NIL") (eq used (find-package "COMMON-LISP")))
                (return (values nil :inherited))))))))))

(defun intern (name &optional (package *package*))
  "Return the accessible symbol and status or create a new symbol and return it with NIL."
  (let ((p (find-package-or-lose package)) (name (name-string name)))
    (multiple-value-bind (s status) (find-symbol name p)
      (if status
          (values s status)
          (let ((s (make-symbol (copy-seq name))))
            (%symbol-set s 4 p)
            (if (eq p (find-package "KEYWORD"))
                (progn (%symbol-set s 0 s) (%symbol-set s 5 5)
                       (%raw-call %table-add (%object-ref p 6) s))
                (%raw-call %table-add (%object-ref p 5) s))
            (values s nil))))))

(defun make-symbol (name)
  "Create an uninterned symbol from the string NAME."
  (unless (stringp name) (error 'type-error :datum name :expected-type 'string))
  (%raw-call %raw-make-symbol name))

(defun symbol-name (s)
  "Return the name string of symbol S."
  (%raw-call %raw-symbol-name (check-symbol s)))
(defun symbol-package (s)
  "Return S's home package, or NIL if S has none."
  (check-symbol s)
  (if (or (eq s nil) (eq s t)) (find-package "COMMON-LISP") (%symbol-ref s 4)))
(defun check-symbol (s)
  "Return S if it is a symbol, otherwise signal TYPE-ERROR."
  (if (symbolp s) s (error 'type-error :datum s :expected-type 'symbol)))
(defun keywordp (x)
  "Test whether X is a symbol marked as a keyword."
  (and (symbolp x) (not (eq x nil)) (not (eq x t)) (= (logand (%symbol-ref x 5) 1) 1)))

(defun package-list (designator)
  "Resolve one package designator or a list of them to a list of package objects."
  (mapcar #'find-package-or-lose (if (listp designator) designator (list designator))))

(defun symbol-list (designator)
  "Leave lists unchanged and wrap a single non-list designator in a list."
  (if (listp designator) designator (list designator)))

(defun export (symbols &optional (package *package*))
  "Make accessible SYMBOLS external, checking for conflicts in packages using PACKAGE."
  (let ((p (find-package-or-lose package)))
    (dolist (s (symbol-list symbols) t)
      (multiple-value-bind (found status) (find-symbol (symbol-name s) p)
        (unless (eq found s) (setq status nil))
        ;; exporting must not make a package that uses P see two symbols of one name (CLHS 11.1.1.2.5)
        (when status
          (dolist (user (%object-ref p 4))
            (multiple-value-bind (other other-status) (find-symbol (symbol-name s) user)
              (when (and other-status (not (eq other s))
                         (not (member other (%object-ref user 7))))
                (cerror "Export it anyway." 'simple-package-error :package p
                        :format-control "Exporting ~S from ~A conflicts with ~S in ~A."
                        :format-arguments (list s (package-name p) other (package-name user)))))))
        (case status
          (:internal (%raw-call %table-remove (%object-ref p 5) s)
           (%raw-call %table-add (%object-ref p 6) s))
          (:external nil)
          (:inherited (%raw-call %table-add (%object-ref p 6) s))
          ((nil) (error 'simple-package-error :package p
                        :format-control "The symbol ~S is not accessible in ~A."
                        :format-arguments (list s (package-name p)))))))))

(defun unexport (symbols &optional (package *package*))
  "Make external SYMBOLS internal and reject symbols inaccessible in PACKAGE."
  (let ((p (find-package-or-lose package)))
    (dolist (s (symbol-list symbols) t)
      (multiple-value-bind (found status) (find-symbol (symbol-name s) p)
        (unless (and status (eq found s))
          (error 'simple-package-error :package p
                 :format-control "The symbol ~S is not accessible in ~A."
                 :format-arguments (list s (package-name p)))))
      (when (eq (nth-value 1 (find-symbol (symbol-name s) p)) :external)
        (%raw-call %table-remove (%object-ref p 6) s)
        (%raw-call %table-add (%object-ref p 5) s)))))

(defun import (symbols &optional (package *package*))
  "Make SYMBOLS present, offering skip or shadowing restarts for conflicting present names."
  (let ((p (find-package-or-lose package)))
    (dolist (s (symbol-list symbols) t)
      (multiple-value-bind (found status) (find-symbol (symbol-name s) p)
        (cond ((and status (not (eq found s)) (not (eq status :inherited)))
               ;; correctable (CLHS IMPORT): skip the symbol, or replace the one present
               (restart-case (error 'simple-package-error :package p
                                    :format-control "Importing ~S conflicts with ~S." :format-arguments (list s found))
                 (continue ()
                   :report (lambda (st) (format st "Do not import ~S." s))
                   nil)
                 (shadowing-import ()
                   :report (lambda (st) (format st "Unintern ~S and import ~S." found s))
                   (shadowing-import s p))))
              ((and (eq found s) (member status '(:internal :external))))
              (t (%raw-call %table-add (%object-ref p 5) s)
                 (when (null (symbol-package s)) (%symbol-set s 4 p))))))))

(defun shadow (names &optional (package *package*))
  "Ensure each name has a present shadowing symbol, creating one if needed."
  (let ((p (find-package-or-lose package)))
    (dolist (name (symbol-list names) t)
      (let ((name (simple-string-of (string name))))
        (multiple-value-bind (s status) (package-find-own name p)
          (unless status
            (setq s (make-symbol (copy-seq name)))
            (%symbol-set s 4 p)
            (%raw-call %table-add (%object-ref p 5) s))
          (%object-set p 7 (adjoin s (%object-ref p 7))))))))

(defun shadowing-import (symbols &optional (package *package*))
  "Install SYMBOLS as shadowing symbols, replacing conflicting present symbols."
  (let ((p (find-package-or-lose package)))
    (dolist (s (symbol-list symbols) t)
      (multiple-value-bind (found status) (package-find-own (symbol-name s) p)
        (when (and status (not (eq found s)))
          (%raw-call %table-remove (%object-ref p (if (eq status :external) 6 5)) found)))
      (unless (eq (nth-value 0 (package-find-own (symbol-name s) p)) s)
        (%raw-call %table-add (%object-ref p 5) s))
      (%object-set p 7 (adjoin s (%object-ref p 7))))))

(defun use-package (packages &optional (package *package*))
  "Check name conflicts before linking each used package to PACKAGE for inheritance."
  (let ((p (find-package-or-lose package)))
    (dolist (used (package-list packages) t)
      (unless (or (member used (%object-ref p 3)) (eq used p))
        ;; a symbol USED exports must not clash with one accessible in P (CLHS 11.1.1.2.5)
        (dolist (s (table-symbols (%object-ref used 6)))
          (multiple-value-bind (other status) (find-symbol (symbol-name s) p)
            (when (and status (not (eq other s)) (not (member other (%object-ref p 7))))
              (error 'simple-package-error :package p
                     :format-control "Using ~A in ~A would make ~S and ~S clash."
                     :format-arguments (list (package-name used) (package-name p) s other)))))
        (%object-set p 3 (append (%object-ref p 3) (list used)))
        (%object-set used 4 (cons p (%object-ref used 4)))))))

(defun unuse-package (packages &optional (package *package*))
  "Remove use relationships with PACKAGES in both directions."
  (let ((p (find-package-or-lose package)))
    (dolist (used (package-list packages) t)
      (%object-set p 3 (remove used (%object-ref p 3)))
      (%object-set used 4 (remove p (%object-ref used 4))))))

(defun unintern (symbol &optional (package *package*))
  "Remove a present SYMBOL, checking for exposed conflicts, and report success."
  (let ((p (find-package-or-lose package)))
    (multiple-value-bind (s status) (package-find-own (symbol-name symbol) p)
      (when (and status (eq s symbol) (member s (%object-ref p 7)))
        ;; removing a shadowing symbol must not expose two inherited symbols of its name
        (let ((seen '()))
          (dolist (used (%object-ref p 3))
            (let ((other (%raw-call %table-find (%object-ref used 6) (symbol-name s))))
              (when other (pushnew other seen))))
          (when (cdr seen)
            (cerror "Unintern it anyway." 'simple-package-error :package p
                    :format-control "Uninterning ~S from ~A exposes conflicting symbols ~S."
                    :format-arguments (list s (package-name p) seen)))))
      (if (and status (eq s symbol))
          (progn (%raw-call %table-remove (%object-ref p (if (eq status :external) 6 5)) s)
                 (%object-set p 7 (remove s (%object-ref p 7)))
                 (when (eq (%symbol-ref s 4) p) (%symbol-set s 4 nil))
                 t)
          nil))))

(defun rename-package (package new-name &optional new-nicknames)
  "Replace the package's name and nicknames with copies and return the package."
  (let ((p (find-package-or-lose package)))
    (%object-set p 1 (copy-seq (simple-string-of (if (packagep new-name) (package-name new-name) (string new-name)))))
    (%object-set p 2 (mapcar (lambda (n) (copy-seq (simple-string-of (string n)))) new-nicknames))
    p))

(defun delete-package (package)
  "Unlink and unregister PACKAGE, clearing its name and its symbols' home references."
  (let ((p (if (packagep package) package (find-package package))))
    (cond
      ((null p)
       ;; a name that names no package: a correctable error, then NIL (CLHS DELETE-PACKAGE)
       (cerror "Return NIL." 'simple-package-error :package package
               :format-control "There is no package named ~S." :format-arguments (list package))
       nil)
      ;; already deleted
      ((null (%object-ref p 1)) nil)
      (t
       (when (%object-ref p 4)
         (cerror "Remove it from their use lists." 'simple-package-error :package p
                 :format-control "Package ~A is used by ~S."
                 :format-arguments (list (package-name p) (mapcar #'package-name (%object-ref p 4))))
         (dolist (user (%object-ref p 4)) (unuse-package p user)))
       (unuse-package (%object-ref p 3) p)
       ;; its symbols lose their home package
       (dolist (table (list (%object-ref p 5) (%object-ref p 6)))
         (dolist (s (table-symbols table))
           (when (eq (%symbol-ref s 4) p) (%symbol-set s 4 nil))))
       (%static-set #.(djos-constants:static-root :runtime-registry) (remove p (%raw-call %registry)))
       (%object-set p 1 nil)
       t))))

(defun table-symbols (table)
  "Collect the symbols in all buckets of a package table."
  (let ((result nil))
    (dotimes (i (%vector-length table) result)
      (dolist (s (svref table i)) (push s result)))))

(defun package-symbols (p kinds)
  "Collect (symbol . status) pairs for the requested accessibility kinds in P."
  ;; a list of (symbol . status) for the symbols of P of the KINDS (:internal :external :inherited)
  (let ((result nil))
    (when (member :external kinds)
      (dolist (s (table-symbols (%object-ref p 6))) (push (cons s :external) result)))
    (when (member :internal kinds)
      (dolist (s (table-symbols (%object-ref p 5))) (push (cons s :internal) result)))
    (when (member :inherited kinds)
      (dolist (used (%object-ref p 3))
        (dolist (s (table-symbols (%object-ref used 6)))
          (when (eq (find-symbol (symbol-name s) p) s) (push (cons s :inherited) result)))))
    result))

(defun find-all-symbols (name)
  "List distinct symbols named NAME present in any registered package."
  (let ((name (simple-string-of (string name))) (result nil))
    (dolist (p (list-all-packages) result)
      (multiple-value-bind (s status) (package-find-own name p)
        (when status (pushnew s result))))))

(defun gensym (&optional (x "G"))
  "Make an uninterned symbol using a prefix and counter or G and an explicit integer."
  (unless (or (stringp x) (and (integerp x) (>= x 0)))
    (error 'type-error :datum x :expected-type '(or string unsigned-byte)))
  (unless (or (integerp x) (and (integerp *gensym-counter*) (>= *gensym-counter* 0)))
    (error 'type-error :datum *gensym-counter* :expected-type 'unsigned-byte))
  (if (integerp x)
      (make-symbol (concatenate 'string "G" (integer-to-string x 10)))
      (prog1 (make-symbol (concatenate 'string (string x) (integer-to-string *gensym-counter* 10)))
        (setq *gensym-counter* (+ *gensym-counter* 1)))))

(defvar *gensym-counter* 0
  "Next numeric suffix used by GENSYM when no integer is supplied.")

(defvar *gentemp-counter* 0
  "Last numeric suffix tried by GENTEMP, including unsuccessful attempts.")
(defun gentemp (&optional (prefix "T") (package *package*))
  "Intern a fresh name by trying numbered variants of PREFIX until one is inaccessible."
  (unless (stringp prefix) (error 'type-error :datum prefix :expected-type 'string))
  (setq package (find-package-or-lose package))
  (let next ()
    (setq *gentemp-counter* (+ *gentemp-counter* 1))
    (let ((name (concatenate 'string (string prefix) (integer-to-string *gentemp-counter* 10))))
      (if (nth-value 1 (find-symbol name package))
          (next)
          (values (intern name package))))))

;;; ---- the standard packages (the loader made them as it met their symbols)

(defun ensure-package (name nicknames use)
  "Find or create the named package and add missing nicknames and use relationships."
  (let ((p (or (find-package name) (%raw-call %raw-make-package name))))
    (dolist (n nicknames)
      (unless (member n (%object-ref p 2) :test #'string=)
        (%object-set p 2 (cons n (%object-ref p 2)))))
    (use-package use p)
    p))

(ensure-package "COMMON-LISP" '("CL") '())
(ensure-package "KEYWORD" '() '())
(ensure-package "COMMON-LISP-USER" '("CL-USER") '("COMMON-LISP"))
(ensure-package "DJOS-SYSTEM" '("SYS") '("COMMON-LISP"))
(setq *package* (find-package "COMMON-LISP-USER"))
