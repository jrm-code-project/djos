;;;; The Gabriel benchmarks timed on this Lisp, DJOS or SBCL, with the same code.
;;;; compare.lisp runs this on both and writes REPORT.md.
;;;;
;;;; Each benchmark is repeated until a batch lasts +BATCH-SECONDS+, then +ROUNDS+ batches are timed.
;;;; Every line that matters starts with "GABRIEL ": (name iterations best median worst consed value), the
;;;; times in milliseconds per call, bytes consed per call (NIL where unknown) and a printable result.

(defpackage :gabriel-bench (:use :common-lisp) (:export #:run-all))
(in-package :gabriel-bench)

(defconstant +rounds+ 5)
(defconstant +batch-seconds+ 1/5)

(defparameter *benchmarks*
  '(("TAK" cl-bench.gabriel:run-tak) ("CTAK" cl-bench.gabriel:run-ctak) ("TRTAK" cl-bench.gabriel:run-trtak)
    ("TAKL" cl-bench.gabriel:run-takl) ("STAK" cl-bench.gabriel:run-stak) ("BOYER" cl-bench.gabriel:boyer)
    ("BROWSE" cl-bench.gabriel:browse) ("DERIV" cl-bench.gabriel:deriv-run)
    ("DDERIV" cl-bench.gabriel:dderiv-run) ("DESTRUCTIVE" cl-bench.gabriel:run-destructive)
    ("DIV2 (iterative)" cl-bench.gabriel:run-div2-test1) ("DIV2 (recursive)" cl-bench.gabriel:run-div2-test2)
    ("FFT" cl-bench.gabriel:run-fft) ("FRPOLY (fixnum)" cl-bench.gabriel:run-frpoly/fixnum)
    ("FRPOLY (bignum)" cl-bench.gabriel:run-frpoly/bignum) ("FRPOLY (float)" cl-bench.gabriel:run-frpoly/float)
    ("PUZZLE" cl-bench.gabriel:run-puzzle) ("TRIANGLE" cl-bench.gabriel:run-triangle)
    ("TRAVERSE" cl-bench.gabriel:run-traverse)))

(defun collect-garbage ()
  #+sbcl (sb-ext:gc :full t)
  #-sbcl (djos-system::%gc 3))

(defun forget-symbols ()
  "Unintern the symbols GENTEMP made, T and a number. BROWSE makes a hundred a run, whose property lists would stay in
the heap for the benchmarks after it."
  (do-symbols (symbol *package*)
    (let ((name (symbol-name symbol)))
      (when (and (> (length name) 1) (char= (char name 0) #\T) (every #'digit-char-p (subseq name 1)))
        (unintern symbol)))))

(defun bytes-consed ()
  #+sbcl (sb-ext:get-bytes-consed)
  #-sbcl nil)

(defun batch-seconds (function iterations)
  (let ((start (get-internal-real-time)))
    (dotimes (i iterations) (funcall function))
    (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

(defun iterations-for (function)
  "A count of calls that takes at least +BATCH-SECONDS+."
  (do ((n 1 (* n 2)))
      ((>= (batch-seconds function n) +batch-seconds+) n)))

(defun printable (value)
  (if (or (numberp value) (symbolp value)) (prin1-to-string value) (string (type-of-name value))))

(defun type-of-name (value)
  (typecase value (cons "a cons") (string "a string") (vector "a vector") (t "an object")))

(defun run-one (name function)
  (let* ((value (funcall function))
         (n (iterations-for function))
         (times '()))
    (collect-garbage)
    (let ((before (bytes-consed)))
      (dotimes (round +rounds+) (push (/ (* 1000d0 (batch-seconds function n)) n) times))
      (let ((consed (and before (round (- (bytes-consed) before) (* n +rounds+))))
            (sorted (sort times #'<)))
        (format t "~&GABRIEL (~S ~D ~,6F ~,6F ~,6F ~S ~S)~%" name n
                (first sorted) (nth (floor +rounds+ 2) sorted) (car (last sorted)) consed (printable value))
        (finish-output)))
    (forget-symbols)))

(defun run-all ()
  (dolist (benchmark *benchmarks*)
    (handler-case (run-one (first benchmark) (symbol-function (second benchmark)))
      (error (e) (format t "~&GABRIEL-ERROR ~A: ~A~%" (first benchmark) e))))
  (format t "~&GABRIEL-DONE~%")
  (finish-output))
