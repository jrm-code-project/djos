;;;; Time the Gabriel benchmarks on SBCL and on DJOS and put the table in REPORT.md:
;;;;   sbcl --dynamic-space-size 4096 --noinform --non-interactive --load gabriel/compare.lisp
;;;; Takes about three minutes. Nothing runs side by side, since that would skew the times: SBCL, then
;;;; DJOS (two passes in one 16 GiB guest), then SBCL again. Each system compiles gabriel.lisp and
;;;; bench.lisp with its own COMPILE-FILE. Only the text between REPORT.md's result markers is replaced.

(require :asdf)
(defparameter cl-user::*gabriel-directory* (uiop:pathname-directory-pathname *load-truename*))
(push (merge-pathnames "../" cl-user::*gabriel-directory*) asdf:*central-registry*)
(push (merge-pathnames "../../lap/" cl-user::*gabriel-directory*) asdf:*central-registry*)
(ql:quickload "djos-clc/test" :silent t)
(in-package "DJOS-CLC-TEST")

(defun gabriel-file (name) (merge-pathnames name cl-user::*gabriel-directory*))

(defun gabriel-text (name) (uiop:read-file-string (gabriel-file name) :external-format :utf-8))

(defun sbcl-output ()
  "Compile and run the benchmarks in a fresh SBCL, without the user's init files."
  (uiop:with-temporary-file (:pathname fasl :type "fasl")
    (uiop:run-program
     (list* sb-ext:*runtime-pathname* "--noinform" "--no-sysinit" "--no-userinit" "--non-interactive"
            (append (mapcan (lambda (name)
                              (list "--eval" (format nil "(load (compile-file ~S :output-file ~S))"
                                                     (namestring (gabriel-file name)) (namestring fasl))))
                            (list "gabriel.lisp" "bench.lisp"))
                    (list "--eval" "(gabriel-bench:run-all)")))
     :output :string :error-output :output)))

(defun djos-output ()
  "Boot a guest that compiles the benchmarks and runs them twice."
  (selfhost-boot "(cold-boot)
(load-warm-modules)
(load (compile-file \"/src/gabriel.lisp\" :output-file \"/tmp/gabriel.fasl\"))
(load (compile-file \"/src/bench.lisp\" :output-file \"/tmp/bench.fasl\"))
(dotimes (pass 2) (funcall (intern \"RUN-ALL\" \"GABRIEL-BENCH\")))
"
                 :timeout 600
                 :extra-files (list (cons "/src/gabriel.lisp" (gabriel-text "gabriel.lisp"))
                                    (cons "/src/bench.lisp" (gabriel-text "bench.lisp")))))

(defun results (output passes)
  "The (name iterations best median worst consed value) lists in OUTPUT, which must hold PASSES complete passes."
  (let ((lines (mapcar (lambda (line) (string-right-trim '(#\Return) line)) (uiop:split-string output :separator '(#\Newline)))))
    (flet ((starting (prefix) (remove-if-not (lambda (line) (uiop:string-prefix-p prefix line)) lines)))
      (unless (and (= passes (length (starting "GABRIEL-DONE"))) (null (starting "GABRIEL-ERROR")))
        (error "The benchmarks did not finish:~%~A" (subseq output (max 0 (- (length output) 3000)))))
      (let ((*read-default-float-format* 'double-float))
        (mapcar (lambda (line) (read-from-string line t nil :start (length "GABRIEL "))) (starting "GABRIEL ("))))))

(defun summary (name results)
  "Best time of the benchmark NAME, the spread of its passes' medians in percent, bytes consed and value."
  (let* ((mine (remove name results :key #'first :test-not #'string=))
         (medians (mapcar #'fourth mine)))
    (list (reduce #'min (mapcar #'third mine))
          (* 100 (- (/ (reduce #'max medians) (reduce #'min medians)) 1))
          (sixth (first mine))
          (remove-duplicates (mapcar #'seventh mine) :test #'string=))))

(defun milliseconds (x) (format nil (cond ((< x 1) "~,3F") ((< x 100) "~,2F") (t "~,1F")) x))

(defun table (sbcl djos)
  (with-output-to-string (out)
    (multiple-value-bind (s m h day month year) (get-decoded-time)
      (declare (ignore s))
      (format out "Measured ~4D-~2,'0D-~2,'0D ~2,'0D:~2,'0D; SBCL ~A; QEMU accelerator ~(~A~).~%~%"
              year month day h m (lisp-implementation-version) djos-kernel:*qemu-accelerator*))
    (format out "| Benchmark | SBCL, ms | DJOS, ms | DJOS / SBCL | Bytes consed (SBCL) | Drift, SBCL / DJOS |~%")
    (format out "| :--- | ---: | ---: | ---: | ---: | ---: |~%")
    (dolist (name (remove-duplicates (mapcar #'first sbcl) :test #'string= :from-end t))
      (destructuring-bind (s-best s-drift consed s-value) (summary name sbcl)
        (destructuring-bind (d-best d-drift ignore d-value) (summary name djos)
          (declare (ignore ignore))
          (unless (equal s-value d-value) (error "~A returned ~S on SBCL and ~S on DJOS" name s-value d-value))
          (let ((ratio (/ d-best s-best)))
            (format out "| ~A | ~A | ~A | ~A | ~:D | ~,1F% / ~,1F% |~%" name (milliseconds s-best) (milliseconds d-best)
                    (if (< ratio 10) (format nil "~,1Fx" ratio) (format nil "~:Dx" (round ratio)))
                    consed s-drift d-drift)))))))

(defun write-results (table)
  (let* ((report (gabriel-text "REPORT.md")) (start "<!-- results -->") (end "<!-- end of results -->")
         (from (+ (search start report) (length start))) (to (search end report)))
    (with-open-file (out (gabriel-file "REPORT.md") :direction :output :if-exists :supersede :external-format :utf-8)
      (format out "~A~%~A~A" (subseq report 0 from) table (subseq report to)))))

(let* ((before (results (sbcl-output) 1))
       (djos (results (djos-output) 2))
       (after (results (sbcl-output) 1))
       (table (table (append before after) djos)))
  (write-string table)
  (write-results table))
