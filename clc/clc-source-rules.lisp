;;; -*- mode: lisp; -*-
;;; Rules about the sources themselves, kept by host tests: what a review found and removed on 2026-12-26 stays removed.
;;; CLAUDE.md, "Rules for new code", says them in words.

(in-package "DJOS-CLC-TEST")

(in-suite clc)

(defun source-files (&rest patterns)
  "The files that PATTERNS name, relative to the repository, in the order of their names."
  (sort (mapcan (lambda (pattern) (directory (djos-build-file pattern))) patterns) #'string< :key #'namestring))

(defun toplevel-forms (path)
  "The toplevel forms of the source file PATH, those in an EVAL-WHEN each by itself."
  (mapcan (lambda (form)
            (if (and (consp form) (eq (first form) 'eval-when)) (copy-list (cddr form)) (list form)))
          (let ((*readtable* *target-readtable*)) (djos-clc::read-source-file path))))

(defvar *runtime-toplevel-forms* nil "RUNTIME-TOPLEVEL-FORMS' value, once made.")

(defun runtime-toplevel-forms ()
  "The runtime's toplevel forms: (file name . form) each."
  (or *runtime-toplevel-forms*
      (setq *runtime-toplevel-forms*
            (mapcan (lambda (path) (mapcar (lambda (form) (cons (pathname-name path) form)) (toplevel-forms path)))
                    (source-files "clc-runtime/*.lisp")))))

(defun map-conses (function tree)
  "Call FUNCTION with each list and tail of a list in TREE."
  (let next ((tree tree))
    (when (consp tree)
      (funcall function tree)
      (next (car tree))
      (next (cdr tree)))))

(defun definition? (form &rest operators)
  "Whether FORM is a definition by one of OPERATORS, symbols of COMMON-LISP."
  (and (consp form) (member (first form) operators) t))

;;; ---- written once

(defun function-body (form)
  "The lambda list and the body, without its docstring, of the DEFUN FORM."
  (destructuring-bind (lambda-list &rest body) (cddr form)
    (cons lambda-list (if (and (stringp (first body)) (rest body)) (rest body) body))))

(defun functions-written-twice (forms &key (smallest 14))
  "Lists of the functions in FORMS, (file . form) each, that have the same lambda list and body, but for bodies of fewer
than SMALLEST conses."
  (let ((seen (make-hash-table :test #'equal)) (twice '()))
    (dolist (entry forms)
      (destructuring-bind (file . form) entry
        (when (definition? form 'defun)
          (let ((body (function-body form)) (size 0))
            (map-conses (lambda (tail) (declare (ignore tail)) (incf size)) body)
            (when (>= size smallest) (push (list file (second form)) (gethash body seen)))))))
    (maphash (lambda (body names) (declare (ignore body)) (when (rest names) (push names twice))) seen)
    twice))

(test runtime-functions-have-one-copy
  "No two functions of the runtime are the same under two names; (SETF BIT) and (SETF SBIT) are the standard's."
  (let ((twice (remove-if (lambda (names) (equal (mapcar #'second names) '((setf sbit) (setf bit))))
                          (functions-written-twice (runtime-toplevel-forms)))))
    (is (null twice) "the same function twice: ~S" twice))
  (is (equal '((("b" two) ("a" one)))
             (functions-written-twice '(("a" defun one (x) "Doc." (list x (car x))) ("b" defun two (x) (list x (car x))) ("b" defun three (y) y))
                                      :smallest 4))
      "the search finds nothing"))

;;; ---- used

(defun count-names (paths)
  "How often each name, in lower case, stands in the texts of PATHS: a hash table."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (path paths counts)
      (let ((text (string-downcase (uiop:read-file-string path :external-format :latin-1))) (start nil))
        (flet ((name-ends (end)
                 (when start (incf (gethash (subseq text start end) counts 0)) (setq start nil))))
          (dotimes (i (length text) (name-ends (length text)))
            (let ((c (char text i)))
              (cond ((or (alphanumericp c) (find c "-+*/?!%<>=&$_.")) (unless start (setq start i)))
                    (t (name-ends i))))))))))

(defparameter *unused-on-purpose* '("*declaration-symbols*")
  "Definitions of the runtime nothing uses: *DECLARATION-SYMBOLS* makes the target have the symbols in it.")

(test runtime-definitions-are-used
  "Something uses each function, macro and variable of the runtime: its name stands somewhere besides its definition.
Constants may be there for completeness, and COMMON-LISP's own names for the user."
  (let ((counts (count-names (source-files "*.lisp" "*.ps1" "kernel/*.lisp" "disk/*.lisp" "gc-sim/*.lisp" "clc/*.lisp"
                                           "clc-runtime/*.lisp" "clc-tests/*.lisp" "programs/**/*.lisp" "ql-overrides/**/*.lisp")))
        (unused '()))
    (dolist (entry (runtime-toplevel-forms))
      (destructuring-bind (file . form) entry
        (when (and (definition? form 'defun 'defmacro 'defvar 'defparameter) (symbolp (second form))
                   (not (eq (symbol-package (second form)) (find-package "COMMON-LISP"))))
          (let ((name (string-downcase (second form))))
            (when (and (<= (gethash name counts 0) 1) (not (member name *unused-on-purpose* :test #'string=)))
              (push (list file name) unused))))))
    (is (null unused) "defined and never used: ~S" unused)))

;;; ---- documented once

(defun documentation-count (form)
  "How many docstrings the definition FORM has, or NIL if it is none that needs one."
  (cond ((definition? form 'defun 'defmacro)
         (cond ((not (and (stringp (fourth form)) (nthcdr 4 form))) 0)
               ;; a string that comes last is the value
               ((and (stringp (fifth form)) (nthcdr 5 form)) 2)
               (t 1)))
        ((definition? form 'defclass 'define-condition 'defgeneric)
         (count-if (lambda (option) (and (consp option) (eq (first option) :documentation))) (cdddr form)))))

(test runtime-definitions-have-one-docstring
  "Each function, macro, class, condition and generic function of the runtime has a docstring, and only one."
  (let ((wrong '()))
    (dolist (entry (runtime-toplevel-forms))
      (destructuring-bind (file . form) entry
        (unless (member (documentation-count form) '(nil 1)) (push (list file (second form)) wrong))))
    (is (null wrong) "no docstring, or two: ~S" wrong)))

;;; ---- errors

(defparameter *most-ignored-errors* 49
  "How many IGNORE-ERRORS the runtime has.  Lower it when one goes.")

(test runtime-errors-are-not-hidden
  "No new IGNORE-ERRORS: work that goes on after an error says so by REPORTING-ERRORS (macros.lisp).  One that hides an error
because it says nothing new (a closed connection closed again) raises *MOST-IGNORED-ERRORS*, for a reviewer to see."
  (let ((count 0))
    (dolist (entry (runtime-toplevel-forms))
      (map-conses (lambda (tail)
                    (when (and (consp (first tail)) (eq (first (first tail)) 'ignore-errors)) (incf count)))
                  (cdr entry)))
    (is (= count *most-ignored-errors*) "~D IGNORE-ERRORS, and *MOST-IGNORED-ERRORS* is ~D" count *most-ignored-errors*)))

;;; ---- numbers with names

(defun nameless-numbers (form)
  "The uses in FORM of a control's style bits, or of a result of structured storage, as a number instead of its constant."
  (let ((found '()))
    (map-conses (lambda (tail)
                  (when (and (symbolp (first tail)) (string= (first tail) "W-STYLE?") (consp (rest tail)) (integerp (third tail)))
                    (push (list 'style (third tail)) found))
                  (when (typep (first tail) '(integer #x80030001 #x800300FF)) (push (list 'result (first tail)) found)))
                form)
    found))

(test win32-numbers-have-names
  "Styles of controls and results of structured storage are written as constants with Windows' names."
  (let ((nameless '()))
    (dolist (entry (runtime-toplevel-forms))
      (destructuring-bind (file . form) entry
        (unless (definition? form 'defconstant)
          (dolist (number (nameless-numbers form)) (push (list* file (second form) number) nameless)))))
    (is (null nameless) "numbers without names: ~:{~A ~S: ~A #x~X~%~}" nameless))
  (is (= 2 (length (nameless-numbers '(if (djos-system::w-style? control 2) #x80030005 0)))) "the search finds nothing"))
