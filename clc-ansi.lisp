;;; Runs chapters of the ANSI Common Lisp test suite (ansi-test, gitlab.common-lisp.net/ansi-test)
;;; on the target, compiled by CLC.  The suite is not part of this repository: point ANSI_TEST (or
;;; *ANSI-ROOT*) at a checkout.  Load after the djos-clc/test system, then
;;;   (djos-clc-test::run-ansi-chapter "cons")
;;; Each DEFTEST becomes compiled code that runs the test form under a handler and compares its
;;; values with the expected ones by rt's EQUALP-WITH-CASE; the target prints ANSI-FAIL lines and an
;;; ANSI-SUMMARY.  Forms CLC cannot compile are skipped (CLC-UNIT::*SKIP-FAILING-FORMS*) and listed.

(in-package "DJOS-CLC-TEST")

(defparameter *ansi-root*
  (let ((env (sb-ext:posix-getenv "ANSI_TEST")))
    (if env (pathname (if (find (char env (1- (length env))) "/\\") env (concatenate 'string env "/"))) nil)))

(defparameter *ansi-features* '(:common-lisp :ansi-cl :x86-64 :64-bit :little-endian :ieee-floating-point :djos)
  "*FEATURES* while reading the suite, so that its #+ and #- choose no implementation's branch.")

(defun ansi-file (&rest parts)
  (merge-pathnames (format nil "~{~A~^/~}" parts) *ansi-root*))

(defun ensure-ansi-host-packages ()
  ;; the host needs the suite's packages to read it; the target makes them as it meets their symbols
  (unless (find-package "REGRESSION-TEST")
    (load (ansi-file "rt-package.lsp")))
  (unless (find-package "CL-TEST")
    (let ((*package* (find-package "CL-USER")))
      (load (ansi-file "cl-test-package.lsp")))))

(defun read-ansi-forms (path)
  "The toplevel forms of PATH, read as the suite would be, following its IN-PACKAGE forms."
  (let ((*package* (find-package "CL-TEST"))
        (*features* *ansi-features*)
        (*read-default-float-format* 'single-float)
        (forms '()))
    (with-open-file (s path)
      (let next ()
        (let ((form (handler-case (read s nil s)
                      (error (e) (format t "~&; read error in ~A: ~A~%" path e) s))))
          (unless (eq form s)
            (when (and (consp form) (eq (car form) 'in-package))
              (setf *package* (find-package (second form))))
            ;; later forms may name the package's symbols
            (when (and (consp form) (eq (car form) 'defpackage))
              (handler-case (eval form) (error () nil)))
            (push form forms)
            (next)))))
    (nreverse forms)))

(defun deftest-form? (form)
  (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "DEFTEST")))

(defun loader-form? (form)
  ;; COMPILE-AND-LOAD, LOAD and friends: the driver gathers the files itself
  (and (consp form) (symbolp (car form))
       (member (symbol-name (car form)) '("COMPILE-AND-LOAD" "COMPILE-AND-LOAD*" "LOAD") :test #'string=)))

(defparameter *disabled-notes* '(:nil-vectors-are-strings :allow-nil-arrays :no-floating-point-underflow-by-default :negative-zero-is-similar-to-positive-zero
                           :make-condition-with-compound-name :loop-iteration-values-in-finally)
  "Notes (rt's names for optional interpretations of the standard) CLC does not follow: tests that
carry one are not run, as rt's DISABLE-NOTE does.  Arrays of element type NIL are upgraded to T
(so they are not strings), and floating-point underflow quietly gives zero or a denormal.")

(defun ansi-test-call (form)
  "The target call that runs the DEFTEST FORM, or NIL when one of its notes is disabled."
  (destructuring-bind (name &rest body) (cdr form)
    (let ((notes '()))
      (do () ((not (keywordp (first body))))
        (let ((key (pop body)) (value (pop body)))
          (when (eq key :notes) (setf notes (if (listp value) value (list value))))))
      (unless (intersection notes *disabled-notes*)
        (let ((test (first body)) (expected (rest body)))
          `(djos-system::%ansi-run ',name (lambda () ,test) ',expected))))))

(defun test-forms (form)
  "The DEFTESTs FORM defines, if it is a call of one of the suite's own macros that expands into
DEFTESTs (DEF-FOLD-TEST, DEFHARMLESS, ...): expanded with the host definitions host-load-forms made."
  (cond ((deftest-form? form) (list form))
        ((and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "PROGN"))
         (let ((inner (mapcar #'test-forms (cdr form)))) (and (every #'identity inner) (reduce #'append inner))))
        ((and (consp form) (symbolp (car form)) (eq (symbol-package (car form)) (find-package "CL-TEST"))
              (macro-function (car form)))
         (let ((expansion (ignore-errors (macroexpand-1 form))))
           (and expansion (not (equal expansion form)) (test-forms expansion))))
        (t nil)))

(defun eval-when-tests (form)
  "FORM, an EVAL-WHEN for load time that holds DEFTESTs (DEFSTRUCT-WITH-TESTS expands into one),
with each DEFTEST replaced by its target call; NIL if it holds none."
  (when (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "EVAL-WHEN")
             (intersection (second form) '(:load-toplevel :execute load eval)))
    (let ((found nil))
      (let ((body (mapcan (lambda (f)
                            (let ((tests (test-forms f)))
                              (if tests
                                  (progn (setf found t) (remove nil (mapcar #'ansi-test-call tests)))
                                  (list f))))
                          (cddr form))))
        (and found `(progn ,@body))))))

(defun ansi-unit-forms (forms)
  ;; the suite's macros intern the names they make in *PACKAGE*, as when the suite loads
  (let ((*package* (find-package "CL-TEST")))
    (ansi-unit-forms-1 forms)))

(defun ansi-unit-forms-1 (forms)
  (mapcan (lambda (form)
            (let* ((tests (test-forms form))
                   (expansion (and (null tests) (consp form) (symbolp (car form))
                                   (eq (symbol-package (car form)) (find-package "CL-TEST"))
                                   (macro-function (car form))
                                   (ignore-errors (macroexpand-1 form))))
                   (nested (and (null tests) (or (eval-when-tests form) (eval-when-tests expansion)))))
              (unless (loader-form? form)
                (cond (tests (remove nil (mapcar #'ansi-test-call tests)))
                      (nested (list nested))
                      (t (list (hoisted-definition form)))))))
          forms))

(defun hoisted-definition (form)
  "FORM, unless it is a top-level (IGNORE-ERRORS <definition>) of something the compiler must know
when it compiles later forms (a setf expander, macro or type): then the definition itself.  rt
loads every file before it compiles a test, so such a definition is in effect for the tests even
though IGNORE-ERRORS keeps it from being a top-level form; compiled as one unit, the tests see it
only as a top-level form."
  (if (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "IGNORE-ERRORS")
           (consp (cdr form)) (null (cddr form)) (consp (second form)) (symbolp (car (second form)))
           (member (symbol-name (car (second form)))
                   '("DEFINE-SETF-EXPANDER" "DEFSETF" "DEFMACRO" "DEFTYPE" "DEFINE-MODIFY-MACRO") :test #'string=))
      (second form)
      form))

(defun chapter-files (chapter)
  "(aux-files test-files) named by CHAPTER/load.lsp."
  (let ((aux '()) (tests '()))
    (labels ((walk (form)
               (when (consp form)
                 (cond ((and (symbolp (car form)) (string= (symbol-name (car form)) "COMPILE-AND-LOAD*"))
                        (push (second form) aux))
                       ((and (symbolp (car form)) (string= (symbol-name (car form)) "LOAD") (stringp (second form)))
                        (push (second form) tests))
                       (t (mapc #'walk form))))))
      (mapc #'walk (read-ansi-forms (ansi-file chapter "load.lsp"))))
    (list (nreverse aux) (nreverse tests))))

(defparameter *ansi-prelude-text* "
((in-package \"DJOS-SYSTEM\")
 (defvar %*ansi-pass* 0)
 (defvar %*ansi-fail* 0)
 (defvar %*ansi-trace* nil)
 (defun %ansi-describe (values)
   (handler-case (let ((*print-length* 8) (*print-level* 4) (*print-readably* nil))
                   (prin1-to-string values))
     (error () \"<unprintable>\")))
 ;; as rt's DEFTEST and DO-TESTS: tests are registered as the files load and run, in order, once
 ;; they have all loaded (a test may use what a later top-level form defines)
 (defvar %*ansi-tests* '())
 (defun %ansi-run (name thunk expected)
   (push (list name thunk expected) %*ansi-tests*))
 (defun %ansi-run-tests ()
   (dolist (test (reverse %*ansi-tests*)) (apply '%ansi-run-now test)))
 (defun %ansi-run-now (name thunk expected)
   ;; the name first: when a test crashes the machine, the log says which
   (when %*ansi-trace* (format t \"~&ANSI-RUN ~A~%\" name))
   (let* ((failure nil)
          (values (block run
                    (handler-bind ((serious-condition
                                     (lambda (c)
                                       (setq failure (handler-case (format nil \"~A: ~A\" (type-of c) c)
                                                       (error () (format nil \"~A\" (type-of c)))))
                                       (return-from run nil))))
                      (multiple-value-list (funcall thunk))))))
     (if (and (null failure) (funcall 'regression-test::equalp-with-case values expected))
         (setq %*ansi-pass* (+ %*ansi-pass* 1))
         (progn (setq %*ansi-fail* (+ %*ansi-fail* 1))
                (format t \"~&ANSI-FAIL ~A ~A~%\" name (or failure (%ansi-describe values)))))))
 ;; as cl-test-package.lsp: the unit made the packages as it met their symbols, using nothing
 (let ((rt (find-package \"REGRESSION-TEST\")) (cl-test (find-package \"CL-TEST\")))
   (when rt (use-package \"COMMON-LISP\" rt))
   (when cl-test
     (shadow '(\"HANDLER-CASE\" \"HANDLER-BIND\") cl-test)
     (use-package \"COMMON-LISP\" cl-test)
     (when rt (use-package rt cl-test))))
 ;; LOAD would leave *PACKAGE* at the suite's package while its forms run; a unit's IN-PACKAGE
 ;; changes it only at compile time (defstruct names its functions in *PACKAGE* when evaluated)
 (setq *package* (find-package \"CL-TEST\"))
 (in-package \"CL-TEST\"))"
  "The target's test runner: read in DJOS-SYSTEM (where the calls the tests become name it) once
the suite's packages exist, since it names rt's EQUALP-WITH-CASE.")

(defun ansi-prelude ()
  (let ((*package* (find-package "DJOS-SYSTEM"))) (read-from-string *ansi-prelude-text*)))

(defun host-load-forms (forms)
  "Evaluates FORMS (all but the tests) on the host in order, as the suite's COMPILE-AND-LOAD would
have: macros defined in the suite call its functions and read its variables while expanding.
Errors are ignored; the target gets every form regardless."
  (let ((*package* (find-package "CL-TEST")))
    (handler-bind ((warning #'muffle-warning))
      (dolist (form forms)
        (cond ((and (consp form) (eq (car form) 'in-package)) (setf *package* (find-package (second form))))
              ((or (deftest-form? form) (loader-form? form)))
              (t (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
                   (ignore-errors (eval form)))))))))

(defun marked-forms (file forms)
  ;; a progress line on the serial port as the target reaches FILE's forms
  (cons `(cl:format cl:t "~&ANSI-FILE ~A~%" ,file) forms))

(defun ansi-chapter-forms (chapter &key (start 0) end)
  "The unit for CHAPTER's test files START below END (all by default; a chapter can be too large
for one unit)."
  (ensure-ansi-host-packages)
  (destructuring-bind (aux all-tests) (chapter-files chapter)
    (let ((tests (subseq all-tests (min start (length all-tests)) (and end (min end (length all-tests))))))
    (host-load-forms (append (read-ansi-forms (ansi-file "rt.lsp"))
                             (read-ansi-forms (ansi-file "auxiliary" "ansi-aux-macros.lsp"))
                             (read-ansi-forms (ansi-file "universe.lsp"))
                             (read-ansi-forms (ansi-file "auxiliary" "random-aux.lsp"))
                             (read-ansi-forms (ansi-file "auxiliary" "ansi-aux.lsp"))
                             (read-ansi-forms (ansi-file "cl-symbol-names.lsp"))
                             (mapcan (lambda (a) (read-ansi-forms (ansi-file "auxiliary" a))) aux)
                             (mapcan (lambda (f) (read-ansi-forms (ansi-file chapter f))) tests)))
    (append (ansi-prelude)
            (sandbox-file-forms)
            (marked-forms "rt.lsp" (read-ansi-forms (ansi-file "rt.lsp")))
            (marked-forms "ansi-aux-macros.lsp" (read-ansi-forms (ansi-file "auxiliary" "ansi-aux-macros.lsp")))
            (marked-forms "universe.lsp" (read-ansi-forms (ansi-file "universe.lsp")))
            (marked-forms "random-aux.lsp" (read-ansi-forms (ansi-file "auxiliary" "random-aux.lsp")))
            (marked-forms "ansi-aux.lsp" (read-ansi-forms (ansi-file "auxiliary" "ansi-aux.lsp")))
            (marked-forms "cl-symbol-names.lsp" (read-ansi-forms (ansi-file "cl-symbol-names.lsp")))
            ;; the tests run in the sandbox (rt.lsp's DO-TESTS, doit2.lsp), where CLTEST: leads too
            '((cl:setf cl:*default-pathname-defaults* (cl:pathname "/sandbox/")))
            (mapcan (lambda (a) (marked-forms a (read-ansi-forms (ansi-file "auxiliary" a)))) aux)
            (mapcan (lambda (f) (marked-forms f (ansi-unit-forms (read-ansi-forms (ansi-file chapter f))))) tests)
            '((djos-system::%ansi-run-tests)
              (format t "~&ANSI-SUMMARY ~D passed, ~D failed~%" djos-system::%*ansi-pass* djos-system::%*ansi-fail*))))))

;;; the suite runs in its sandbox directory, whose files some tests read: the target gets them in
;;; its in-memory file system
(defun sandbox-file-forms ()
  (mapcar (lambda (path)
            `(cl:with-open-file (djos-system::%s ,(concatenate 'string "/sandbox/" (file-namestring path))
                                                 :direction :output :if-exists :supersede)
               (cl:write-string ,(remove #\Return (with-open-file (in path) (let ((text (make-string (file-length in))))
                                                                            (subseq text 0 (read-sequence text in)))))
                                djos-system::%s)))
          (remove nil (directory (ansi-file "sandbox" "*.*")) :key #'pathname-name)))

(defun run-ansi-chapter (chapter &key (timeout 1200) (start 0) end)
  "Compiles and runs CHAPTER; returns (values passed failed failures skipped-forms)."
  (let* ((djos-clc::*skip-failing-forms* t)
         (djos-clc::*skipped-forms* '())
         (forms (append (runtime-forms) (ansi-chapter-forms chapter :start start :end end)))
         (bytes (djos-clc::unit-object-bytes forms :name "RT" :runtime t))
         (skipped djos-clc::*skipped-forms*)
         (output (remove #\Return (boot-bundle (djos-cold::member-frame bytes 0) :timeout timeout)))
         (failures (with-input-from-string (s output)
                     (let next ((failures '()))
                       (let ((line (read-line s nil)))
                         (cond ((null line) (nreverse failures))
                               ((eql 0 (search "ANSI-FAIL " line)) (next (cons (subseq line 10) failures)))
                               (t (next failures)))))))
         (summary (let ((p (search "ANSI-SUMMARY " output)))
                    ;; "ANSI-SUMMARY <passed> passed, <failed> failed"
                    (and p (multiple-value-bind (passed end) (parse-integer output :start (+ p 13) :junk-allowed t)
                             (list passed (parse-integer output :start (+ (search "," output :start2 end) 1) :junk-allowed t)))))))
    (values (first summary) (second summary) failures skipped output)))
