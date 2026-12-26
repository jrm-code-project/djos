;;; -*- mode: lisp; -*-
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
    (if env (pathname (if (find (char env (1- (length env))) "/\\") env (concatenate 'string env "/"))) nil))
  "Directory of the external ansi-test checkout.  Initialized from ANSI_TEST; if unset,
bind this to a directory pathname before reading or running a chapter.")

(defparameter *ansi-features* '(:common-lisp :ansi-cl :x86-64 :64-bit :little-endian :ieee-floating-point :djos)
  "Feature list for reading the suite on the host.  Select DJOS and its architecture
instead of SBCL when the tests use reader conditionals.")

(defun ansi-file (&rest parts)
  "Join PARTS in order as a slash-separated path relative to *ANSI-ROOT*.
Return a pathname without checking that the corresponding suite file exists."
  (merge-pathnames (format nil "~{~A~^/~}" parts) *ansi-root*))

(defun ensure-ansi-host-packages ()
  "Load the suite's REGRESSION-TEST and CL-TEST package definitions if missing.
The host reader needs these packages before it can read qualified test symbols."
  (unless (find-package "REGRESSION-TEST")
    (load (ansi-file "rt-package.lsp")))
  (unless (find-package "CL-TEST")
    (let ((*package* (find-package "CL-USER")))
      (load (ansi-file "cl-test-package.lsp")))))

(defun read-ansi-forms (path)
  "Read PATH under *ANSI-FEATURES*, beginning in CL-TEST.  Follow IN-PACKAGE
and attempt DEFPACKAGE definitions so later qualified names can be read.
Report a reader error and return the forms read before it, in source order."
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
  "Recognize a list headed by a symbol named DEFTEST, regardless of its package."
  (and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "DEFTEST")))

(defun loader-form? (form)
  "Recognize LOAD and the suite's two COMPILE-AND-LOAD operators by name.
The chapter driver collects their files itself rather than emitting these calls."
  (and (consp form) (symbolp (car form))
       (member (symbol-name (car form)) '("COMPILE-AND-LOAD" "COMPILE-AND-LOAD*" "LOAD") :test #'string=)))

(defparameter *disabled-notes* '(:nil-vectors-are-strings :allow-nil-arrays :no-floating-point-underflow-by-default :negative-zero-is-similar-to-positive-zero
                           :make-condition-with-compound-name :loop-iteration-values-in-finally)
  "Notes (rt's names for optional interpretations of the standard) CLC does not follow: tests that
carry one are not run, as rt's DISABLE-NOTE does.  Arrays of element type NIL are upgraded to T
(so they are not strings), and floating-point underflow quietly gives zero or a denormal.")

(defun ansi-test-call (form)
  "Turn a DEFTEST FORM into a target registration call with a thunk and quoted
expected values.  Return NIL if any :NOTES entry appears in *DISABLED-NOTES*."
  (destructuring-bind (name &rest body) (cdr form)
    (let ((notes '()))
      (do () ((not (keywordp (first body))))
        (let ((key (pop body)) (value (pop body)))
          (when (eq key :notes) (setf notes (if (listp value) value (list value))))))
      (unless (intersection notes *disabled-notes*)
        (let ((test (first body)) (expected (rest body)))
          `(djos-system::ansi-run ',name (lambda () ,test) ',expected))))))

(defun test-forms (form)
  "The DEFTESTs FORM defines, if it is a call of one of the suite's own macros that expands into
DEFTESTs (DEF-FOLD-TEST, DEFHARMLESS, ...): expanded with the host definitions host-load-forms made."
  (cond ((deftest-form? form) (list form))
        ((and (consp form) (symbolp (car form)) (string= (symbol-name (car form)) "PROGN"))
         (let ((inner (mapcar #'test-forms (cdr form)))) (and (every #'identity inner) (apply #'append inner))))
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
  "Translate suite FORMS for one target unit, binding *PACKAGE* to CL-TEST
so macros intern generated names where the suite would intern them at load time."
  (let ((*package* (find-package "CL-TEST")))
    (ansi-unit-forms-1 forms)))

(defun ansi-unit-forms-1 (forms)
  "Return target forms in source order, omitting loaders and disabled tests.
Replace direct and macro-generated tests with registrations, including those
inside load-time EVAL-WHENs, and expose definitions needed at compile time."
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
  "Return two lists in one list: auxiliary files and test files named by
CHAPTER/load.lsp, each in encounter order.  Scan the loader without running it."
  (let ((aux '()) (tests '()))
    (labels ((walk (form)
               "Collect COMPILE-AND-LOAD* arguments and literal LOAD paths from FORM."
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
 (defvar *ansi-pass* 0 \"Number of registered tests whose returned values matched the expected list.\")
 (defvar *ansi-fail* 0 \"Number of tests that signalled a serious condition or returned unexpected values.\")
 (defvar *ansi-trace* nil \"When true, print the test name before entering each thunk to identify a stalled test.\")
 (defun ansi-describe (values)
   \"Format VALUES with bounded depth and length, returning a placeholder if printing fails.\"
   (handler-case (let ((*print-length* 8) (*print-level* 4) (*print-readably* nil))
                   (prin1-to-string values))
     (error () \"<unprintable>\")))
 ;; as rt's DEFTEST and DO-TESTS: tests are registered as the files load and run, in order, once
 ;; they have all loaded (a test may use what a later top-level form defines)
 (defvar *ansi-tests* '() \"Registered names, test thunks and expected results in reverse definition order.\")
 (defun ansi-run (name thunk expected)
   \"Queue THUNK under NAME for comparison with EXPECTED once all support definitions have loaded.\"
   (push (list name thunk expected) *ansi-tests*))
 (defun ansi-run-tests ()
   \"Run the registered tests in definition order after the chapter has finished loading.\"
   (dolist (test (reverse *ansi-tests*)) (apply 'ansi-run-now test)))
 (defun ansi-run-now (name thunk expected)
   \"Collect THUNK's values, compare them with EXPECTED and update the pass or failure count for NAME.\"
   ;; the name first: when a test crashes the machine, the log says which
   (when *ansi-trace* (format t \"~&ANSI-RUN ~A~%\" name))
   (let* ((failure nil)
          (values (block run
                    (handler-bind ((serious-condition
                                     (lambda (c)
                                       (setq failure (handler-case (format nil \"~A: ~A\" (type-of c) c)
                                                       (error () (format nil \"~A\" (type-of c)))))
                                       (return-from run nil))))
                      (multiple-value-list (funcall thunk))))))
     (if (and (null failure) (funcall 'regression-test::equalp-with-case values expected))
         (setq *ansi-pass* (+ *ansi-pass* 1))
         (progn (setq *ansi-fail* (+ *ansi-fail* 1))
                (format t \"~&ANSI-FAIL ~A ~A~%\" name (or failure (ansi-describe values)))))))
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
  "Read the target runner as a list of forms with DJOS-SYSTEM as the initial
package.  The suite's packages must already exist for qualified names to resolve."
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
  "Prepend a target FORMAT call announcing FILE on the serial log before FORMS run."
  (cons `(cl:format cl:t "~&ANSI-FILE ~A~%" ,file) forms))

(defun ansi-chapter-forms (chapter &key (start 0) end)
  "Build the target runner, sandbox, support definitions and tests for CHAPTER.
Select test files by zero-based START inclusive and END exclusive, clamped to
the file count.  Load support forms on the host first for macro expansion."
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
            '((djos-system::ansi-run-tests)
              (format t "~&ANSI-SUMMARY ~D passed, ~D failed~%" djos-system::*ansi-pass* djos-system::*ansi-fail*))))))

;;; the suite runs in its sandbox directory, whose files some tests read: the target gets them in
;;; its in-memory file system
(defun sandbox-file-forms ()
  "Generate target forms that recreate the suite's named sandbox files under
/sandbox/ as text, dropping carriage returns and replacing existing contents."
  (mapcar (lambda (path)
            `(cl:with-open-file (djos-system::%s ,(concatenate 'string "/sandbox/" (file-namestring path))
                                                 :direction :output :if-exists :supersede)
               (cl:write-string ,(remove #\Return (with-open-file (in path) (let ((text (make-string (file-length in))))
                                                                            (subseq text 0 (read-sequence text in)))))
                                djos-system::%s)))
          (remove nil (directory (ansi-file "sandbox" "*.*")) :key #'pathname-name)))

(defun run-ansi-chapter (chapter &key (timeout 1200) (start 0) end)
  "Compile CHAPTER's test files from START up to but excluding END as one unit, then
boot it after the runtime's (BOOT-SPLIT) with TIMEOUT in seconds.  Return five values: pass and fail
counts (both NIL without a summary), ANSI-FAIL messages in order, forms skipped
by the compiler, and serial output with carriage returns removed."
  (split-runtime)                       ; first: the runtime skips nothing, and its macros expand the chapter's forms
  (let* ((djos-clc::*skipped-forms* '())
         (output (remove #\Return (let ((djos-clc::*skip-failing-forms* t))
                                   (boot-split (ansi-chapter-forms chapter :start start :end end)
                                               :timeout timeout :memory 2048 :unit-name "ANSI"))))
         (skipped djos-clc::*skipped-forms*)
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

;;; ---- the whole suite as fiveam tests (run-tests.lisp --ansi)

(defparameter *ansi-chapters*
  '("symbols" "eval-and-compile" "data-and-control-flow" "iteration" "objects" "conditions" "cons" "arrays"
    "hash-tables" "packages" "numbers" "sequences" "structures" "types-and-classes" "strings" "characters"
    "pathnames" "files" "streams" "printer" "reader" "system-construction" "environment" "misc")
  "The suite's chapters, in the order its gclload2.lsp loads them.")

(defconstant +ansi-slice-bytes+ 100000
  "About how much source of tests one boot runs, so that the suite's shards take about as long.")

(defun ansi-slices (chapter)
  "CHAPTER's test files in slices, (start . end) each, of about +ANSI-SLICE-BYTES+ or of one larger file."
  (let ((sizes (mapcar (lambda (file) (with-open-file (in (ansi-file chapter file) :element-type '(unsigned-byte 8)) (file-length in)))
                       (second (chapter-files chapter)))))
    (let next ((sizes sizes) (index 0) (start 0) (total 0) (slices '()))
      (cond ((endp sizes) (nreverse (if (< start index) (cons (cons start index) slices) slices)))
            ((and (< start index) (> (+ total (first sizes)) +ansi-slice-bytes+))
             (next sizes index index 0 (cons (cons start index) slices)))
            (t (next (rest sizes) (1+ index) start (+ total (first sizes)) slices))))))

(defun check-ansi-slice (chapter start end)
  "Run CHAPTER's test files START to END: none may fail, and only the suite's own loading of an auxiliary file, which
the harness loads itself, may be left out."
  (multiple-value-bind (passed failed failures skipped output) (run-ansi-chapter chapter :start start :end end)
    (format t "~&; ~A ~D-~D: ~D passed, ~D failed~%" chapter start end passed failed)
    (is (eql failed 0) "~A ~D-~D: ~:[no summary: ~A~;~:*~D failed~*:~{~%  ~A~}~]" chapter start end failed
        (subseq output (max 0 (- (length output) 1500))) failures)
    (is (null (remove-if (lambda (entry) (search "COMPILE-AND-LOAD*" (prin1-to-string (car entry)))) skipped))
        "~A ~D-~D: not compiled: ~S" chapter start end skipped)))

(def-suite clc-ansi :description "The ANSI Common Lisp test suite on the target, a test per slice of a chapter.")

(defun define-ansi-tests ()
  "Define CLC-ANSI's tests from the checkout at *ANSI-ROOT*."
  (unless (and *ansi-root* (probe-file (ansi-file "gclload2.lsp")))
    (error "The ANSI tests need the environment variable ANSI_TEST, the directory of a checkout of ~
https://gitlab.common-lisp.net/ansi-test/ansi-test (it is ~:[not set~;~:*~A~])." *ansi-root*))
  (ensure-ansi-host-packages)
  (dolist (chapter *ansi-chapters*)
    (dolist (slice (ansi-slices chapter))
      (destructuring-bind (start . end) slice
        (eval `(test (,(intern (format nil "ANSI-~:@(~A~)-~D" chapter start) "DJOS-CLC-TEST") :suite clc-ansi)
                 (check-ansi-slice ,chapter ,start ,end)))))))
