;;; -*- mode: lisp; -*-
;;; The debugging tools on a listener disk (split from clc-genesis.lisp): the disassembler, the stepper, the debugger,
;;; the inspector and lexical environments.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(defparameter *disassembler-hashes*
  '(let ((bytes (make-array 65536 :element-type '(unsigned-byte 8))) (state 12345)
         (*package* (find-package "LAP")) (*print-case* :downcase) (*print-pretty* nil) (*print-base* 10))
    (dotimes (i 65536)
      (setq state (mod (+ (* state 1103515245) 12345) 2147483648))
      (setf (aref bytes i)
            ;; now and then an escape or prefix byte, to reach every opcode map
            (if (zerop (mod i 11)) (aref #(#x62 #xC4 #xC5 #x0F #x66 #xF3 #xF2 #x48) (mod (floor state 65536) 8))
                (mod (floor state 65536) 256))))
    (let ((hashes '()))
      (dotimes (k 16 (nreverse hashes))
        (let ((hash 0))
          (dolist (item (lap:disassemble bytes (* k 4096) (* (1+ k) 4096)))
            (map nil (lambda (c) (setq hash (mod (+ (* hash 31) (char-code c)) 1073741789))) (prin1-to-string item)))
          (push hash hashes)))))
  "A form for host and target: hashes of what LAP makes of 64 KiB of pseudorandom bytes.")

(test disassembler
  "D184: LAP's disassembler decodes on the target as on the host.  DISASSEMBLE prints compiled,
interpreted, generic and macro functions, names what their operands refer to, and leaves an
interpreted function interpreted; the debugger's :DIS marks the call of the selected frame."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))
                                     :extra-files (list (cons "/src/hashes.lisp"
                                                              (with-standard-io-syntax
                                                                (let ((*package* (find-package "DJOS-CLC-TEST")))
                                                                  (prin1-to-string *disassembler-hashes*)))))))
         (output (listener-session
                  image
                  '("(with-open-file (s \"/tmp/d.lisp\" :direction :output) (write-string \"(defun f1 (x) (car x)) (defun f2 (x) (let ((delta (+ x 2))) (list 'marker \\\"a string\\\" delta (f1 x)))) (defun f3 (seed) (lambda (step) (list seed step)))\" s))"
                    "(fasload (compile-file \"/tmp/d.lisp\" :output-file \"/tmp/d.fasl\"))"
                    "(list :f2 (disassemble 'f2))"
                    "(list :lambda (disassemble '(lambda (y) (declare (ignorable y)) (list 'in-lambda y))))"
                    "(defun typed (z) \"Doc.\" (if z (return-from typed 'early) 'late))"
                    "(list :typed (disassemble 'typed) (typed 1))"
                    "(list :inner (disassemble (let ((q 1)) (lambda () q))))"
                    "(list :generic (disassemble 'print-object))"
                    "(list :macro (disassemble 'when))"
                    "(list :closure (disassemble (f3 1)))"
                    "(handler-case (disassemble 'no-such-function) (undefined-function () :undefined))"
                    (:raw "(f2 5)")
                    ":b 5"
                    ":dis"
                    ":frame 1"
                    ":dis 4"
                    ":dis :all"
                    ":dis x"
                    ":a"
                    "(with-open-file (s \"/boot-volume/src/hashes.lisp\") (list :hashes (eval (read s))))"
                    "(quit)")
                  :timeout 300)))
    (flet ((part (from to)
             "The transcript from the echo of FROM to the next TO."
             (let* ((start (or (search from output) (length output)))
                    (end (or (search to output :start2 start) (length output))))
               (subseq output start end))))
      (macrolet ((has (part &rest strings)
                   `(let ((part ,part))
                      (dolist (s (list ,@strings)) (is (search s part) "missing ~S in:~%~A" s part)))))
        (is (notany (lambda (line) (and (search "(lea :rsp" line) (search " ; " line)))
                    (uiop:split-string output :separator '(#\Newline)))
            "a stack reset is labelled as a variable")
        (has (part "(disassemble 'f2)" "(:F2 NIL)")
             "; F2:"
             "0  (push :rbp)" "(ret)" "; MARKER" "\"a string\"" "; DELTA" "; F1" "thread's stack-limit" "clc-stack-exhausted"
             "generic-alloc-trap" "; fixnum 2")
        (has (part "(list :lambda" "(:LAMBDA NIL)") "is interpreted; compiled, it is:" "; IN-LAMBDA" "(ret)")
        (has (part "(list :typed" "(:TYPED NIL EARLY)") "; TYPED is interpreted" "; EARLY" "; LATE" "(ret)")
        (has (part "(list :inner" "(:INNER NIL)") "has no machine code of its own")
        (has (part "(list :generic" "(:GENERIC NIL)") "The discriminating function of PRINT-OBJECT:" "(ret)")
        (has (part "(list :macro" "(:MACRO NIL)") "(ret)")
        (has (part "(list :closure" "(:CLOSURE NIL)") "(ret)")
        (has output "(:TYPED NIL EARLY)" ":UNDEFINED" "Usage: :dis"
             (format nil "(:HASHES (~{~D~^ ~}))" (eval *disassembler-hashes*)))
        (let ((window (part "debug[1]> :dis 4" "debug[1]> :dis :all")) (all (part "debug[1]> :dis :all" "debug[1]> :dis x")))
          (has window "; =>" "(call (@ (+ :rax 5)))" "...")
          (is (not (search "(push :rbp)" window)))
          (has all "; =>" "(push :rbp)" "(ret)" "; MARKER"))))
))

(defparameter *stepper-source*
  "(defun step-callee (x) (declare (optimize (debug 3))) (* x 2))
(defun step-plain (x) (list x x))
(defun step-main (a b)
  (declare (optimize (debug 3)))
  (let ((sum (+ a b)))
    (when (> sum 3) (print (step-callee sum)))
    (list 'done sum \"lit\" (step-plain a))))
(defun step-spin (n acc) (declare (optimize (debug 3))) (if (= n 0) acc (step-spin (- n 1) (cons n acc))))
(defun step-thrower (x) (declare (optimize (debug 3))) (throw 'out (+ x 1)))
(defun step-catcher (x) (declare (optimize (debug 3))) (let ((v (catch 'out (step-thrower x) 7))) (list v x)))
(defvar *step-cleanup* nil)
(defun step-protected (x)
  (declare (optimize (debug 3)))
  (unwind-protect (step-catcher x) (setq *step-cleanup* x)))
(defun step-collecting (n)
  (declare (optimize (debug 3)))
  (let ((l (make-list n :initial-element 1.5)))
    (djos-system::%gc 0)
    (length (mapcar (lambda (x) (cons x x)) l))))
(defun step-values (x) (declare (optimize (debug 3))) (multiple-value-list (floor (* x 1.5) 2)))
(defun step-nested (x) (declare (optimize (debug 3))) (list (step (step-callee x)) x))
(defgeneric step-area (x))
(defmethod step-area ((x integer)) (declare (optimize (debug 3))) (+ x 100))
(defun step-script (commands f &rest args)
  (let ((*debug-io* (make-two-way-stream (make-string-input-stream (format nil \"~{~S~%~}\" commands))
                                         *standard-output*)))
    (apply #'step-function f args)))
(defun step-quietly (n command f &rest args)
  (let ((result nil))
    (list (let ((text (with-output-to-string (*standard-output*)
                        (setq result (apply #'step-script (make-list n :initial-element command) f args)))))
            (and (search \"step> \" text) t))
          result)))
"
  "Functions the test STEPPER steps, compiled on the target.")

(test stepper
  "D196: STEP stops at the expressions of compiled, interpreted and generic functions and shows values,
instructions and registers; stepped code computes what it does otherwise, through tail calls, non-local
exits, collections, nested uses and in other threads; and stepping ends with the call."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))
                                     :extra-files (list (cons "/src/steps.lisp" *stepper-source*))))
         (output (listener-session
                  image
                  '("(fasload (compile-file \"/boot-volume/src/steps.lisp\" :output-file \"/tmp/steps.fasl\"))"
                    "(step (step-main 1 5))"
                    ":s" ":v" ":b" ":s" ":n" ":s" ":s" ":s" ":n" "(* 6 7)" ":dis" ":nonsense" ":o"
                    "(list :spin (step-script '(:s :s :s) 'step-spin 2 nil))"
                    "(list :over (step-script '(:n :n :n :n :n) 'step-catcher 4))"
                    "(list :plain (step-script '(:i :i :j) 'step-plain 4))"
                    "(list :area (step-script '(:s) 'step-area 4))"
                    "(defun typed-step (x) (if (> x 1) (list (step-callee x) x) 'small))"
                    "(list :typed (step-script '(:s :s :s :s) 'typed-step 3))"
                    "(list :quiet (step-quietly 2000 :s 'step-spin 100 nil))"
                    "(list :quiet (step-quietly 3000 :i 'step-values 7) (step-quietly 3000 :j 'step-collecting 3000))"
                    "(list :quiet (step-quietly 900 :i 'step-protected 3) *step-cleanup* (step-quietly 900 :j 'step-nested 3))"
                    "(list :quiet (dotimes (k 100) (step-quietly k :i 'step-protected k)) (step-quietly 9 :o 'step-main 4 5))"
                    "(list :thread (join-thread (make-thread (lambda () (step-quietly 3000 :i 'step-values 9)))))"
                    "(defun heap-errors () (djos-system::gc-verify))"
                    "(list :heap (heap-errors))"
                    "(step (step-main 3 4))" ":a"
                    "(list :after (step-main 1 1))"
                    "(quit)")
                  :timeout 300)))
    (flet ((has (&rest strings)
             "Check that the transcript holds STRINGS in this order."
             (let ((start 0))
               (dolist (s strings)
                 (let ((at (search s output :start2 start)))
                   (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 3000))))
                   (when at (setq start (+ at (length s)))))))))
      (has "(step-main 1 5)" "STEP-MAIN +" ": (+ a b)" "; A" "RAX 000000000000000A 5" "RIP 0000" "R13 0000" " thread"
           "Arguments: A=1 B=5" ">  0: (step-main 1 5)"
           "(+ a b) => 6" ": (let ((sum (+ a b)))" "RAX 000000000000000C 6" ": (> sum 3)" "; SUM"
           "(> sum 3) => T" "RAX 000000000F00004F T" ": (step-callee sum)"
           "(step-callee sum) => 12" (format nil "~%42~%") "(push :rbp)" "(ret)" "Unknown command :NONSENSE"
           "12" "(DONE 6 \"lit\" (1 1))")
      (has "(list :spin" "STEP-SPIN +" ": (= n 0)" "(= n 0) => NIL" "(:SPIN (1 2))")
      (has "(list :over" ": (step-thrower x)" "(catch (quote out) (step-thrower x) 7) => 5" "(:OVER (5 4))")
      (has "(list :plain" "does not record its source" "STEP-PLAIN +0" "(push :rbp)" "STEP-PLAIN +1" "(mov :rbp :rsp)"
           "STEP-PLAIN +4" "(:PLAIN (4 4))")
      (has "(list :area" "(METHOD STEP-AREA) +" ": (+ x 100)" "(:AREA 104)")
      (has "(list :typed" "TYPED-STEP +" ": (> x 1)" "STEP-CALLEE +" ": (* x 2)" "(step-callee x) => 6" "(:TYPED (6 3))")
      (has (format nil "(:QUIET (T (~{~D~^ ~})))" (integer-range 1 101))
           "(:QUIET (T (5 0.5)) (T 3000))" "(:QUIET (T (4 3)) 3 (T (6 3)))" "(:QUIET NIL (T (DONE 9 \"lit\" (4 4))))"
           "(:THREAD (T (6 1.5)))" "(:HEAP 0)" ": (step-main 3 4)" ";; back in the listener" "(:AFTER (DONE 2 \"lit\" (1 1)))"))))

(defparameter *unboxed-source*
  "(defun ub-stop (x n)
  (declare (double-float x))
  (let ((sum 0d0)) (dotimes (i n) (setq sum (+ sum x))) (break \"unboxed\") (setq sum (* sum 2d0)) (list sum (- sum))))
(defun ub-loop (n)
  (labels ((ub-next (i total) (if (= i n) (progn (break \"in the loop\") total) (ub-next (+ i 1) (+ total 0.25d0))))) (* 2d0 (ub-next 0 1d0))))
(defun ub-step (x) (declare (double-float x) (optimize (debug 3))) (let ((y (* x 0.5d0))) (setq y (+ y 1d0)) (setq y (* y y)) y))
"
  "Functions with unboxed double-floats for the test UNBOXED-DEBUGGING.")

(test unboxed-debugging
  "The debugger and the stepper show unboxed double-floats (D217) as numbers: variables, arguments of local functions and
the values of expressions."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-unboxed/" (uiop:temporary-directory))
                                     :extra-files (list (cons "/src/unboxed.lisp" *unboxed-source*))))
         (output (listener-session
                  image
                  '("(fasload (compile-file \"/boot-volume/src/unboxed.lisp\" :output-file \"/tmp/unboxed.fasl\"))"
                    "(ub-stop 1.5d0 3)" ":v" ":eval (* sum 10)" ":c"
                    "(ub-loop 4)" ":b" ":v" ":c"
                    "(step (ub-step 3d0))" ":s" ":s" ":s" ":s" ":s" ":s" ":s" ":s" ":s" ":s" ":s"
                    "(list :alive 1)" "(quit)")
                  :memory 2048 :timeout 150))
         (start 0))
    (dolist (s '("SUM = 4.5d0" "X   = 1.5d0" ":eval (* sum 10)" "45.0d0" "(9.0d0 -9.0d0)"
                 "4 2.0d0" "TOTAL = 2.0d0" "4.0d0" "(* x 0.5d0) => 1.5d0" "(+ y 1.0d0) => 2.5d0" "(* y y) => 6.25d0" "(:ALIVE 1)"))
      (let ((at (search s output :start2 start)))
        (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 2500))))
        (when at (setq start (+ at (length s))))))))

(defparameter *debugger-step-source*
  "(defun dbg-inner (x) (declare (optimize (debug 3))) (let ((y (+ x 1))) (break \"here\") (list y (* y 2))))
(defun dbg-outer (x) (declare (optimize (debug 3))) (list :outer (dbg-inner x) (+ x 7)))
(defun dbg-car (x) (declare (optimize (debug 3))) (list (car x) :done))
(defun dbg-plain (x) (list (car x) :done))
(defun dbg-ask (x)
  (declare (optimize (debug 3)))
  (let ((v (restart-case (error \"no ~A\" x) (use-value (v) :interactive (lambda () (list 99)) v))))
    (list v x)))
(defvar *spin* t)
(defun dbg-spin (n) (declare (optimize (debug 3))) (do ((i 0 (1+ i))) ((not *spin*) (list :spun n))))
(defun dbg-double (x) (declare (optimize (debug 3))) (* x 2))
"
  "Functions the test STEPPER-FROM-DEBUGGER stops in, compiled on the target.")

(test stepper-from-debugger
  "The debugger's :STEP (D196) goes on under the stepper from BREAK, a restart and Ctrl-C, also inside a
form being stepped; :STEP :RESTART calls the function again, or evaluates an interpreted form again; STEP
works at the debugger's prompt; and afterwards nothing is stepped or masked."
  (let ((output (listener-session
                 (build-genesis-disk! (merge-pathnames "djos-step-debugger/" (uiop:temporary-directory))
                                      :extra-files (list (cons "/src/steps.lisp" *debugger-step-source*)))
                 `("(fasload (compile-file \"/boot-volume/src/steps.lisp\" :output-file \"/tmp/steps.fasl\"))"
                   "(list :break (dbg-outer 1))" ":step" ":s" ":s" ":s" ":c"
                   "(list :again (dbg-outer 2))" ":frame 1" ":step :restart" ":n" ":n" "0" ":c"
                   "(list :ask (dbg-ask 3))" ":step" ":step 0" ":c"
                   "(dbg-car 5)" ":step :restart" ":v" ":a"
                   "(dbg-plain 5)" ":step :restart" ":i" "(list :nested (step (dbg-double 21)))" ":s" ":c" ":a"
                   "(defun typed (x) (list (dbg-double x) (car x)))"
                   "(list :typed (typed 5))" ":step 0" ":step :restart" ":s" ":s" ":s" ":c" ":a" ":a"
                   "(list :inside (step (dbg-outer 3)))" ":n" ":step" ":s" ":c"
                   "(progn (print :spinning) (dbg-spin 4))"
                   (:after ,(format nil "~%:SPINNING") (3))
                   ":b" ":v" ":step" ":s" "(setq *spin* nil)" ":c"
                   "(list :end (dbg-double 4) (djos-system::%interrupt-mask))"
                   "(quit)")
                 :memory 2048 :timeout 150))
        (start 0))
    (dolist (s (list "(list :break" "debug[1]> :step" "DBG-INNER +" ": (list y (* y 2))" "(* y 2) => 4" "(dbg-inner x) => (2 4)"
                     "DBG-OUTER +" "(:BREAK (:OUTER (2 4) 8))"
                     "(list :again" ":step :restart" "DBG-OUTER +" ": (list :outer" "Debugger level 1 --" "(dbg-inner x) => (3 6)"
                     "(:AGAIN (:OUTER (3 6) 9))"
                     "(list :ask" "no CONTINUE restart to step from" ":step 0" " => 99" "DBG-ASK +" "(:ASK (99 3))"
                     "(dbg-car 5)" ":step :restart" "DBG-CAR +" ": (car x)" "Arguments: X=5" ";; back in the listener"
                     "(dbg-plain 5)" "DBG-PLAIN does not record its source" "DBG-PLAIN +0" "DBG-PLAIN +1"
                     "DBG-DOUBLE +" ": (* x 2)" "(:NESTED 42)" ";; back in the listener"
                     "(list :typed" "Interpreted code cannot be stepped" "Evaluating (LIST :TYPED (TYPED 5)) again"
                     "TYPED +" ": (dbg-double x)" "DBG-DOUBLE +" "Debugger level 2 --"
                     "(list :inside" "Debugger level 1 --" ":step" "DBG-INNER +" "(:INSIDE (:OUTER (4 8) 10))"
                     "Keyboard interrupt" "(dbg-spin 4)" "      I = " ":step" "DBG-SPIN +" "RAX " "(:SPUN 4)"
                     "(:END 8 0)"))
      (let ((at (search s output :start2 start)))
        (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 2500))))
        (when at (setq start (+ at (length s))))))))

;;; What the program does with its streams is no business of the debugger's (D220).

(test debugger-with-redirected-streams
  "The debugger and the stepper talk on *DEBUG-IO*: they are seen when the program discards its output, stay out of
output it collects, and leave alone the input it reads; the program's own streams are back when it goes on."
  (let ((output (listener-session
                 (build-genesis-disk! (merge-pathnames "djos-debug-streams/" (uiop:temporary-directory))
                                      :extra-files (list (cons "/src/steps.lisp" *debugger-step-source*)))
                 '("(fasload (compile-file \"/boot-volume/src/steps.lisp\" :output-file \"/tmp/steps.fasl\"))"
                   "(defmacro silently (&body body) `(let* ((*standard-output* (make-broadcast-stream)) (*error-output* *standard-output*) (*trace-output* *standard-output*)) ,@body))"
                   "(silently (print :unseen) (dbg-car 5))" "(list :typed (+ 1 2))" ":a"
                   "(list :kept (with-output-to-string (*standard-output*) (princ \"one\") (cerror \"Go on.\" \"Between\") (princ \" two\")))" ":c"
                   "(list :read (with-input-from-string (*standard-input* \"17\") (cerror \"Go on.\" \"Before reading\") (read)))" ":c"
                   "(list :stepped (silently (step (dbg-double 21))))" ":c"
                   "(quit)")
                 :memory 2048 :timeout 150))
        (start 0))
    (is (not (search (format nil "~%:UNSEEN") output)) "what the program discards must stay discarded")
    (dolist (s (list "Debugger level 1 --" "The value 5 is not of type LIST." "In (dbg-car 5)" "debug[1]> (list :typed" "(:TYPED 3)"
                     ";; back in the listener"
                     "Debugger level 1 --" "Between" "(:KEPT \"one two\")"
                     "Debugger level 1 --" "Before reading" "(:READ 17)"
                     "DBG-DOUBLE +" "step> :c" "(:STEPPED 42)"))
      (let ((at (search s output :start2 start)))
        (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 2500))))
        (when at (setq start (+ at (length s))))))))

(defparameter *debugger-command-source*
  "(defun dc-car (x) (car x))
(defun dc-outer (x) (declare (optimize (debug 3))) (let ((y (* x 2))) (list :sum (+ y (dc-car x)))))
(defun dc-ask () (cerror \"Go on.\" \"first~%second ~S\" 3) :went-on)
(defun dc-aref (v) (list (aref v 9)))
"
  "Functions the test DEBUGGER-COMMANDS stops in, compiled on the target.")

(test debugger-commands
  "Every command of the debugger, by its names and by prefix, and its misuse (D208): the program's own call is
selected, the system's frames are hidden, each command acts on the selected frame, and nothing typed at the
prompt can leave the listener by accident."
  (let ((image (build-genesis-disk! (merge-pathnames "djos-debug-commands/" (uiop:temporary-directory))
                                    :extra-files (list (cons "/src/commands.lisp" *debugger-command-source*)))))
    (labels ((check (output strings)
               (let ((start 0))
                 (dolist (s strings)
                   (let ((at (search s output :start2 start)))
                     (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 1500))))
                     (when at (setq start (+ at (length s))))))))
             (line (control &rest arguments) (format nil "~?" control arguments))
             (typed (command &rest lines) (line "debug[1]> ~A~%~{~A~^~%~}" command lines)))
      (let ((output (listener-session
                     image
                     `("(fasload (compile-file \"/boot-volume/src/commands.lisp\" :output-file \"/tmp/commands.fasl\"))"
                       "(list (dc-outer 5))" ":b" ":backtrace 1" ":bt 1" ":back :all" ":b 0" ":v" ":down" ":up" ":variables"
                       ":eval (list y x)" ":eval (setq x 1)" ":eval" ":u" ":d" ":f" ":frame 0" ":frame 77" ":frame x" ":f 1 2"
                       ":dis 1" ":disassemble x" ":environment" ":q" ":env :i" ":env 1" ":c" ":re" ":zork" ":help :retry" ":help x" ":?"
                       "(list 1 2) (list 3 4)" "(list * **)" ":q"
                       ;; naming the frames must not add symbols: each time it did, until the heap was full
                       ,(line "(flet ((present () (let ((n 0)) (do-symbols (s ~S n) (setq n (+ n 1)))))) ~
                                 (let ((before (present))) (djos-system::code-names) (list :interned (- (present) before))))"
                              "DJOS-SYSTEM")
                       "(quit)")
                     :memory 2048 :timeout 150)))
        (check output
               (list "---- Debugger level 1 ---- TYPE-ERROR ---" "The value 5 is not of type LIST." "In (dc-car 5)" "0: [ABORT] Return to the listener."
                     (typed ":b" "" "Backtrace, innermost call first (> is the selected frame):" ">  0: (dc-car 5)" "   1: (dc-outer 5)")
                     "(list (dc-outer 5))   [the form you typed]" "of the system's not shown"
                     "debug[1]> :backtrace 1" "2 more" "debug[1]> :bt 1" ">  0: (dc-car 5)" "2 more" "debug[1]> :back :all" "(listener)" (typed ":b 0" "Usage: :backtrace [n | :all]")
                     (typed ":v" "      X = 5") (typed ":down" "This is the innermost frame.")
                     (typed ":up" ">  1: (dc-outer 5)" "      at (dc-car x)" "      Y = 10" "      X = 5") (typed ":variables" "      Y = 10")
                     (typed ":eval (list y x)" "(10 5)") "X was not changed" (typed ":eval" "Usage: :eval form")
                     (typed ":u" ">") "[the form you typed]" "No variables." (typed ":d" ">  1: ") (typed ":f" ">  1: ") (typed ":frame 0" ">  0: ")
                     (typed ":frame 77" "There is no frame 77; :b shows them.") (typed ":frame x" "Usage: :frame [n]") (typed ":f 1 2" "Usage: :frame [n]")
                     (typed ":dis 1" "; In DC-CAR:") "; =>" (typed ":disassemble x" "Usage: :dis [n | :all]")
                     "debug[1]> :environment" "the variables of a call of DC-CAR" (typed ":env :i" "There is no interpreted code")
                     (typed ":env 1" "Usage: :env [:i]") (typed ":c" "This error has no CONTINUE restart.")
                     (typed ":re" ":re could be :return, :restart.") (typed ":zork" "There is no command :zork; :help lists them.")
                     (typed ":help :retry" "  :restart :retry ") (typed ":help x" "There is no command X.") (typed ":?" "" "Go on")
                     (typed "(list 1 2) (list 3 4)" "(1 2)" "(3 4)") (typed "(list * **)" "((3 4) (1 2))")
                     "(:INTERNED 0)")))
      (let ((output (listener-session
                     image
                     '("(fasload (compile-file \"/boot-volume/src/commands.lisp\" :output-file \"/tmp/commands.fasl\"))"
                       "(list (dc-outer 5))" "(values)" ")" "no-such-package:x" "99"
                       "(car 6)" "(dc-ask)" ":error" ":a" ":c" ":abort" ":e" ":quit"
                       "(list (dc-outer 6))" ":up" ":return" ":return 1 2" ":r (values :a :b)"
                       "(list (dc-outer 7))" ":up" ":up" ":return (values 8 9)"
                       "(list (dc-outer 8))" ":restart" ":up" ":up" ":retry" ":a"
                       "(dc-ask)" ":continue"
                       "(list (dc-aref (vector 1)))" ":b :all" ":frame 0" ":a"
                       "(car 1)" "(list (dc-outer 9))" ":up" ":up" ":s :restart" ":a" ":a" ":step 9" ":step x" ":q"
                       "(list :alive (+ 40 2))" "(quit)")
                     :memory 2048 :timeout 150)))
        (check output
               (list (typed "(values)" ";; No values") (typed ")" "That cannot be read: ") (typed "no-such-package:x" "That cannot be read: ")
                     (typed "99" "There is no restart 99; :e shows them.")
                     "Debugger level 2 --" "The value 6 is not" "In (car ...)" "Debugger level 3 --" (line "  first~%  second 3~%") "In (dc-ask)"
                     "0: [CONTINUE] Go on." ":c continue" "debug[3]> :error" "Debugger level 3 --"
                     (line "debug[3]> :a~%~%Back in debugger level 2 ---- TYPE-ERROR: The value 6 is not") (line "debug[2]> :c~%This error has no")
                     (line "debug[2]> :abort~%~%Back in debugger level 1 --") "debug[1]> :e" "In (dc-car 5)" (typed ":quit" ";; back in the listener")
                     (typed ":return" "Usage: :return form") (typed ":return 1 2" "Usage: :return form") (typed ":r (values :a :b)" "(:A)")
                     ;; from the outermost frame: the form's own values, and the listener lives on
                     "[the form you typed]" (typed ":return (values 8 9)" "8" "9")
                     "debug[1]> :restart" "The value 8 is not" "debug[1]> :retry" "The value 8 is not" ";; back in the listener"
                     (typed ":continue" ":WENT-ON")
                     "In (dc-aref #(1))" "debug[1]> :b :all" "   0: (aref1 #(1) 9)" (typed ":frame 0" ">  0: (aref1 #(1) 9)")
                     ;; only this level's form is stepped
                     "debug[2]> :s :restart" "Evaluating (LIST (DC-OUTER 9)) again" ": (dc-outer 9)" "step> :a"
                     (typed ":step 9" "There is no restart 9; :e shows them.") (typed ":step x" "Usage: :step [n | :restart]")
                     ";; back in the listener" "(:ALIVE 42)" "DJOS: listener done"))))))

(test debugger-colors
  "D216: the debugger colors its text on COM1 and on the framebuffer, whose grid takes colors from any program and shows
none of an escape sequence, however it ends; scrolling back keeps the colors.  Text that does not go to the console has no
sequences, *DEBUGGER-COLORS* turns them off, and they do not disturb the lines."
  (let* ((directory (merge-pathnames "djos-debug-colors/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (screens (mapcar (lambda (name) (merge-pathnames name directory)) '("colors-1.ppm" "colors-2.ppm" "colors-3.ppm")))
         (commands '("(car 5)" ":b" ":v" ":help :a" ":a"))
         (escape (string #\Escape)))
    (labels ((ink (screen text)
               "The brightest pixel, (red green blue), of TEXT's first character on SCREEN, in the last line with it."
               (multiple-value-bind (width height rgb) (read-ppm screen)
                 (declare (ignore height))
                 (let* ((lines (screen-lines screen))
                        (row (position-if (lambda (line) (search text line)) lines :from-end t))
                        (column (and row (search text (nth row lines)))) (best '(0 0 0)))
                   (when row
                     (dotimes (i 128 best)
                       (let* ((at (* 3 (+ (* width (+ (* 16 row) (floor i 8))) (* 8 column) (mod i 8))))
                              (pixel (coerce (subseq rgb at (+ at 3)) 'list)))
                         (when (> (reduce #'+ pixel) (reduce #'+ best)) (setf best pixel))))))))
             (colored (parameters text) (format nil "~A[~Am~A~A[0m" escape parameters text escape))
             (after (text marker) (let ((at (search marker text))) (if at (subseq text at) ""))))
      (unwind-protect
           (let* ((output
                    (listener-session
                     image
                     `("(defun esc (s) (format t \"~C[~A\" (code-char 27) s) (values))"
                       ,(format nil "(progn (write-char (code-char 12)) ~{(esc ~S) (princ ~S) ~}(terpri) (values))"
                                '("31m" "red" "0m" " plain " "1;34m" "blue" "0;38;5;32m" "still" "39;22m" " " "m" "usual" "2J" "" "?25l" "end"))
                       (:screen ,(first screens))
                       ,@commands
                       (:screen ,(second screens))
                       "(dotimes (i 60) (terpri))"
                       (:press ,(format nil "~A[5~~~A[5~~" escape escape))
                       (:screen ,(third screens))
                       "(list :string (let ((s (with-output-to-string (*standard-output*) (djos-system::call-with-color :heading (lambda () (princ 7)))))) s))"
                       "(progn (setq *debugger-colors* nil) :off)"
                       ,@commands "(quit)")
                     :memory 2048 :timeout 150 :colors t))
                  (off (after output "(setq *debugger-colors* nil)"))
                  (on (subseq output 0 (- (length output) (length off)))))
             (dolist (text (list (colored "91" "  The value 5 is not of type LIST.") (colored "36" "  0: [ABORT]") (colored "1" "Restarts (type a number):")
                                 (format nil "~%~A> " (colored "91" "debug[1]")) (format nil "~%~A~A" (colored "1;32" ">") (colored "1;32" "  0: "))
                                 (colored "90" "   [the form you typed]") (format nil "~A[1;91m---- Debugger level 1" escape)))
               (is (search text on) "missing ~S in:~%~A" text on))
             (is (search "(:STRING \"7\")" output) "~A" output)
             ;; a color before the mark of the selected frame must not make it look like a prompt
             (let next ((start 0))
               (let ((end (search "> " output :start2 start)))
                 (when end
                   (let ((line (without-colors (subseq output (1+ (or (position #\Newline output :end end :from-end t) -1)) (+ end 2)))))
                     (when (listener-prompt? (subseq output 0 (+ end 2)))
                       (is (listener-prompt? (format nil "~%~A" line)) "~S looks like a prompt" line)))
                   (next (+ end 2)))))
             (is (search "---- Debugger level 1" off) "~A" off)
             (is (not (find #\Escape off)) "~A" off)
             ;; the same lines with colors and without
             (flet ((session (text) (let* ((start (search "(car 5)" text)) (end (search ";; back in the listener" text)))
                                      (and start end (subseq text start end)))))
               (is-true (session off))
               (is (equal (session (without-colors on)) (session off))))
             (is (every #'probe-file screens) "no screendump")
             (when (every #'probe-file screens)
               (destructuring-bind (grid debugger back) screens
                 (is (member "red plain bluestill usualend" (screen-lines grid) :test #'string=) "~{~A~%~}" (screen-lines grid))
                 (is (equal '((197 15 31) (224 224 224) (59 120 255) (224 224 224))
                            (mapcar (lambda (text) (ink grid text)) '("red plain" "plain blue" "bluestill" "usualend"))))
                 (dolist (screen (list debugger back))
                   (is (equal '((231 72 86) (58 150 221) (22 198 12) (224 224 224))
                              (mapcar (lambda (text) (ink screen text)) '("The value 5" "[ABORT] Return" ">  0: (car" "(car ...)")))
                       "~{~A~%~}" (screen-lines screen))))))
        (dolist (screen screens) (ignore-errors (delete-file screen)))))))

(test debugger-restarts
  "A mistyped variable or function can be repaired from the debugger (D196): USE-VALUE and STORE-VALUE ask for
the value, CONTINUE tries again, :STEP n asks before it steps, an error in the value typed leaves the first
error to return to, and any number of errors can nest."
  (let ((output (listener-session
                 (build-genesis-disk! (merge-pathnames "djos-restarts/" (uiop:temporary-directory))
                                      :extra-files (list (cons "/src/fib.lisp" "(defun cfib (n) (declare (optimize (debug 3))) (if (< n 2) l (+ (cfib (- n 1)) (cfib (- n 2)))))
(defun ccall (n) (declare (optimize (debug 3))) (list (no-such n) n))
(defvar *spin* t)
(defun cspin (n) (declare (optimize (debug 3))) (do ((i 0 (1+ i))) ((not *spin*) (list n))))")))
                 '("(defun fib (n) (if (< n 2) l (+ (fib (- n 1)) (fib (- n 2)))))"
                   "(list :use (fib 3))"
                   "1" (:after "this time: " "1") "1" (:after "this time: " "(+ 1 1)") "(use-value 3)"
                   "(list :store (fib 3))" "2" (:after "value for L: " "1")
                   "(list :kept l (fib 4))" "(makunbound 'l)"
                   "(list :retry (fib 3))" "0" "(setq l 2)" "0" "(makunbound 'l)"
                   "(fasload (compile-file \"/boot-volume/src/fib.lisp\" :output-file \"/tmp/fib.fasl\"))"
                   "(list :typo (cfib 2))" "2" (:after "value for L: " "m") "3" (:after "value for L: " "(* 2 2)") "(makunbound 'l)"
                   "(list :typo (cfib 2))" ":step 2" (:after "value for L: " "5")
                   ":s" ":c"
                   "(list :call (ccall 4))" "1" (:after "this time: " "'1+")
                   "(list :define (ccall 4))" "2" (:after "NO-SUCH as: " "(lambda (x) (* x 10))")
                   "(list :defined (ccall 5))"
                   ;; interrupted in an assembly routine too, a backtrace shows the function
                   "(defvar *lost* nil)"
                   "(defun look () (let ((names (djos-system::backtrace-names))) (unless (member 'cspin names) (push names *lost*))))"
                   "(let ((th (djos-system::make-thread (lambda () (cspin 1))))) (sleep 0.5) (dotimes (i 1000) (djos-system::interrupt-thread th #'look) (sleep 0.002)) (setq *spin* nil) (list :spun (djos-system::join-thread th) :lost *lost*))"
                   "(car 1)" "(car 2)" "(car 3)" "(car 4)" "(car 5)" "(car 6)" "(car 7)" ":a" "(list :at 6)" ":a" "4" "(car 8)" ":a"
                   "(list :end (+ 40 2))" "(quit)")
                 :memory 2048 :timeout 150))
        (start 0))
    (dolist (s (list "The variable L is unbound" "0: [CONTINUE]" "1: [USE-VALUE]" "2: [STORE-VALUE]" "3: [ABORT]"
                     "(:USE 6)" "(:STORE 3)" "(:KEPT 1 5)"
                     "(list :retry" "Debugger level 1 --" "debug[1]> 0" "The variable L is unbound" "(setq l 2)" "(:RETRY 6)"
                     "(list :typo" "Debugger level 2 --" "The variable M is unbound"
                     "3: [ENTER-AGAIN]" "New value for L:" "(:TYPO 8)" "(makunbound 'l)" ":step 2" "New value for L:" "(cfib (- n 1)) => 5"
                     "CFIB +" "(:TYPO 10)"
                     "The function NO-SUCH is undefined" "(:CALL (5 4))" "(:DEFINE (40 4))" "(:DEFINED (50 5))" "(:SPUN (1) :LOST NIL)"
                     "Debugger level 7 --" "0: [ABORT] Return to debugger level 6." "6: [ABORT] Return to the listener."
                     "Back in debugger level 6 --" "The value 6 is not" "debug[6]> (list :at 6)"
                     "Back in debugger level 5 --" "debug[5]> 4" ";; back in the listener" "Debugger level 1 --" ";; back in the listener" "(:END 42)"))
      (let ((at (search s output :start2 start)))
        (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 2500))))
        (when at (setq start (+ at (length s))))))))

(test inspector
  "D185: INSPECT shows the parts of each kind of object, moves into them and back, pages through big
ones, stores into them, evaluates forms, and is still there after an error in one."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))))
         (output (listener-session
                  image
                  '("(with-open-file (s \"/tmp/i.lisp\" :direction :output) (write-string \"(defstruct ship name (crew 3)) (defclass base () ((shared :initform 'all :allocation :class) (own :initarg :own) (empty))) (defun counter (step) (let ((total 10)) (lambda () (incf total step))))\" s))"
                    "(fasload (compile-file \"/tmp/i.lisp\" :output-file \"/tmp/i.fasl\"))"
                    "(progn (defvar *table* (make-hash-table :test 'equal)) (setf (gethash \"k\" *table*) (make-ship :name 'argo)) (defvar *vector* (make-array 50 :initial-element 7)) (defvar *counter* (counter 5)) (defvar *ring* (list 1 2 3)) (setf (cdr (last *ring*)) *ring*) nil)"
                    "(inspect *table*)"
                    ":k 0" ":u" "0" ":set 1 (+ 40 2)" "(list :crew (ship-crew *inspected*))"
                    "9" ":set 0" ":bogus" "(car" ":p" ":u" ":u"
                    ":i *vector*" ":n" ":set 25 'marked" ":n" ":n"
                    ":i (make-instance 'base :own 1)" "2" ":set 2 'filled"
                    ":i *counter*" ":set 1 100" "(list :total (funcall *inspected*))"
                    ":i *ring*" ":i '(1 2 . 3)" ":i #2A((1 2) (3 4))" ":i 'car" ":i (find-package \"KEYWORD\")"
                    ":i 1/3" ":i 1.5d0" ":i 255" ":i #\\A" ":i nil" ":i #'print-object" ":i (find-class 'base)"
                    ":i (lambda (x) (list x))" ":i #p\"/tmp/i.lisp\"" ":i (make-condition 'simple-error :format-control \"oops\")"
                    ":i *standard-output*" ":i (djos-system::make-weak-pointer *vector*)"
                    "(car 5)" "0" "(list :still *inspected*)"
                    "(inspect 'nested)" ":q" "(list :outer (null *inspected*))"
                    ":help" ":q"
                    "(list :after (aref *vector* 25) *inspected*)"
                    "(quit)")
                  :timeout 300)))
    (flet ((part (from to)
             "The transcript from the echo of FROM to the next TO."
             (let* ((start (or (search from output) (length output)))
                    (end (or (search to output :start2 (min (length output) (1+ start))) (length output))))
               (subseq output start end))))
      (macrolet ((has (part &rest strings)
                   `(let ((part ,part))
                      (dolist (s (list ,@strings)) (is (search s part) "missing ~S in:~%~A" s part)))))
        (has (part "(inspect *table*)" "inspect> ") "a hash table, test EQUAL" "0: \"k\" => #S(SHIP")
        (has (part "inspect> :k 0" "inspect> :u") "a vector of 1 element, element type" "0: #\\k")
        (has (part "inspect> 0" "inspect> :set") "a structure of type SHIP" "0: NAME = ARGO" "1: CREW = 3")
        (has output "(:CREW 42)" "Choose a part from 0 to 1." "Usage: :set n form" "Unknown command :BOGUS"
             "Incomplete form" "No more parts." "This is the first object.")
        (has (part "inspect> :i *vector*" "inspect> :n") "a vector of 50 elements" "19: 7" "0 to 19 of 50 -- :n for more")
        (has (part "inspect> :set 25" "inspect> :n") "20: 7" "25: MARKED" "20 to 39 of 50")
        (has (part "inspect> :i (make-instance" "inspect> 2") "an instance of BASE" "SHARED (shared) = ALL" "OWN = 1"
             "EMPTY = <unbound>")
        (has (part "inspect> :set 2 'filled" "inspect> :i") "EMPTY = FILLED")
        (has output "has no value: unbound" "(:TOTAL 105)")
        (has (part "inspect> :i *counter*" "inspect> :set") "a compiled function" "1: TOTAL = 10" "2: STEP = 5")
        (has (part "inspect> :i *ring*" "inspect> :i '") "a circular list" "car = 1")
        (has (part "inspect> :i '(1 2" "inspect> :i #2A") "a dotted list of 2 elements" "tail = 3")
        (has (part "inspect> :i #2A" "inspect> :i 'car") "of dimensions (2 2)" "2: (1 0) = 3")
        (has (part "inspect> :i 'car" "inspect> :i (find") "a symbol" "name = \"CAR\"" "value = <unbound>" "function = ")
        (has (part "inspect> :i (find-package" "inspect> :i 1/3") "a package" "name = \"KEYWORD\"" "external symbols = (")
        (has output "numerator = 1" "significand = " "rational = 3/2" "a fixnum of 8 bits, #xFF" "code = 65")
        (has (part "inspect> :i nil" "inspect> :i #'") "a symbol" "value = NIL")
        (has (part "inspect> :i #'print-object" "inspect> :i (find-class") "an instance of STANDARD-GENERIC-FUNCTION")
        (has (part "inspect> :i (find-class" "inspect> :i (lambda") "an instance of STANDARD-CLASS")
        (has (part "inspect> :i (lambda" "inspect> :i #p") "an interpreted function" "lambda list = (X)" "body = ((LIST X))")
        (has (part "inspect> :i #p" "inspect> :i (make-cond") "a structure of type PATHNAME")
        (has (part "inspect> :i (make-condition" "inspect> :i *stand") "\"oops\"")
        (has output "a weak pointer" "[RETURN-TO-INSPECTOR]" "(:STILL #<" "(:OUTER NIL)" "Leave the inspector"
             "(:AFTER MARKED NIL)")
        (is (not (search "cannot be read" output)))
        (is (not (search "#<unprintable>" output)))))))

(test lexical-environments
  "D186: the inspector browses the environments of compiled and interpreted closures and of
suspended calls, marks shadowed names, stores into shared variables and evaluates forms in scope."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))))
         (output (listener-session
                  image
                  '("(with-open-file (s \"/tmp/e.lisp\" :direction :output) (write-string \"(defun counter (step) (let ((total 10)) (lambda () (incf total step)))) (defun user (tick) (lambda () (funcall tick))) (defun fails (alpha beta) (let ((beta (list beta)) (sum 0)) (dolist (x beta) (incf sum x)) (let ((inner (lambda () (incf sum)))) (list alpha (funcall (identity inner)) (car alpha) beta sum)))) (defmacro show-env (&environment e) (print-environment e) nil) (defun shown (p) (let ((q p)) (flet ((local () q)) (symbol-macrolet ((sm 1)) (block out (show-env) (list (local) sm))))))\" s))"
                    "(fasload (compile-file \"/tmp/e.lisp\" :output-file \"/tmp/e.fasl\"))"
                    "(progn (defvar *c* (counter 5)) (defvar *u* (user *c*)) nil)"
                    "(print-environment *u*)"
                    "(let ((n 0)) (walk-environment (lambda (kind name value depth) (declare (ignore kind name value)) (setq n (max n depth))) *u*) (list :depth n))"
                    "(inspect *c*)" ":eval (list :sum (+ total step))" ":eval (setq total 50)" ":d" "(list :next (funcall *inspected*))"
                    ":i 5" ":tree" ":eval 1" ":q"
                    "(defvar *i* (let ((x 1) (y 2)) (flet ((f (z) (+ x z))) (let ((x 10)) (lambda () (incf x (f y)))))))"
                    "(inspect-environment *i*)" ":set 0 20" "(list :called (funcall *i*))" ":eval (list :f (f 100) x y)" ":q"
                    "(progn (print-environment *i*) (list :printed))"
                    "(fails 7 8)" ":b 4" ":frame 0" ":env" ":eval (list :frame alpha beta sum)" ":eval (setq sum 99)" ":d" ":eval (setq alpha 0)"
                    "(progn (defvar *stale* *inspected*) nil)" ":q" "(inspect *stale*)" ":q" ":a"
                    "(let ((outer 1)) (let ((deep 'here)) (list (car deep) outer)))" ":env :i" ":tree" ":q" ":a"
                    "(inspect-environment #'car)" ":q" "(inspect-environment (lambda () 1))" ":q"
                    "(quit)")
                  :timeout 300)))
    (flet ((part (from to)
             "The transcript from the echo of FROM to the next TO."
             (let* ((start (or (search from output) (length output)))
                    (end (or (search to output :start2 (min (length output) (1+ start))) (length output))))
               (subseq output start end))))
      (macrolet ((has (part &rest strings)
                   `(let ((part ,part))
                      (dolist (s (list ,@strings)) (is (search s part) "missing ~S in:~%~A" s part)))))
        (has (part "(fasload (compile-file" "(progn (defvar *c*") "block OUT = " "symbol-macro SM = 1" "function LOCAL = "
             "Q = " "P = ")
        (has (part "(print-environment *u*)" "(let ((n 0))") "TICK = #<FUNCTION>" "    TOTAL = 10" "    STEP = 5")
        (has output "(:DEPTH 1)" "(:SUM 15)" "(:NEXT 55)" "This is no function or environment.")
        (has (part "inspect> :d" "inspect> (list :next") "TOTAL = 50")
        (has (part "(inspect-environment *i*)" "inspect> :set") "a lexical environment of interpreted code" "0: X = 10"
             "X (shadowed) = 1" "Y = 2" "function F = #<FUNCTION>")
        (has output "(:CALLED 23)" "(:F 101 23 2)")
        (has (part "(progn (print-environment *i*)" "(:PRINTED)") "  X = 23" "function F = " "    X = 1")
        (has (part "debug[1]> :env" "inspect> :eval") "the variables of a call of FAILS" "0: INNER = #<FUNCTION>" "1: BETA = (8)"
             "2: SUM = 9" "3: BETA (shadowed) = 8" "4: ALPHA = 7")
        (has output "(:FRAME 7 (8) 9)" "no longer suspended in the debugger")
        (has (part "inspect> :eval (setq sum 99)" "inspect> (progn") "SUM = 99")
        (has output "ALPHA was not changed: compiled code keeps it by value.")
        (is (not (search "5: BETA" output)) "a parameter is listed as an argument too")
        (has (part "debug[1]> :env :i" "inspect> :q") "a lexical environment of interpreted code" "0: DEEP = HERE" "1: OUTER = 1")
        (has (part "(inspect-environment #'car)" "(inspect-environment (lambda") "a compiled function, named CAR")
        (has (part "(inspect-environment (lambda" "CL-USER> (quit)") "the null lexical environment")))))

(test definitions-at-the-listener
  "D223: a definition typed at the listener keeps its docstring, and COMPILE and COMPILE-FILE warn of malformed code and report
failure; its functions signal a PROGRAM-ERROR when they reach it.  Files are compiled under the listener's qualities."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))))
         (output (listener-session
                  image
                  '("(defun twice (x) \"Doubles X.\" (* 2 x))"
                    "(list :doc (documentation 'twice 'function) (documentation #'twice t))"
                    "(compile 'twice)"
                    "(list :still (documentation 'twice 'function))"
                    "(defun flags (definition) (rest (multiple-value-list (compile nil definition))))"
                    "(list :compile (flags '(lambda () (if))) (flags '(lambda (x) x)) (flags '(lambda (x) (let ((y 1 2)) (list x y)))) (flags '(lambda (x) (when x (cond 5)))))"
                    "(with-open-file (s \"/tmp/bad.lisp\" :direction :output) (print '(defun bad (x) (if x (let ((y 1 2)) y) :fine)) s) (print '(defun typed (x) (declare (type (integer 0 9) x)) x) s))"
                    "(list :file (rest (multiple-value-list (compile-file \"/tmp/bad.lisp\"))))"
                    "(load \"/tmp/bad.fasl\")"
                    "(defun outcome (f x) (handler-case (funcall f x) (program-error () :malformed) (type-error () :type)))"
                    "(list :loaded (outcome #'bad nil) (outcome #'bad t) (outcome #'typed 10))"
                    "(progn (proclaim '(optimize (safety 3))) (compile-file \"/tmp/bad.lisp\") (load \"/tmp/bad.fasl\"))"
                    "(list :strict (outcome #'typed 9) (outcome #'typed 10))"
                    "(quit)")
                  :timeout 300)))
    (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 5000))))))
      (has "(:DOC \"Doubles X.\" \"Doubles X.\")")
      (has "(:STILL \"Doubles X.\")")
      (has "(:COMPILE (T T) (NIL NIL) (T T) (T T))")
      (has "Malformed code: (Y 1 2) is not a binding")
      (has "(:FILE (T T))")
      (has "(:LOADED :FINE :MALFORMED 10)")
      (has "(:STRICT 9 :TYPE)"))))

(test dribble-and-prompts
  "D222: DRIBBLE records what the console shows, what is typed and the debugger, survives a broken transcript, and adds to
the file when it starts again.  Y-OR-N-P and YES-OR-NO-P at the listener ask until they are answered."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))))
         (output (listener-session
                  image
                  '("(dribble \"/tmp/session.txt\")"
                    "(progn (print 'shown) (car 5))" ":a"
                    "(list :answered (y-or-n-p \"Go on\"))" (:after "(y or n) " "perhaps") (:after "(y or n) " "y")
                    "(dribble)"
                    "(print 'between)"
                    "(dribble \"/tmp/session.txt\")" "(print 'later)" "(dribble)" "(dribble)"
                    "(list :asked (yes-or-no-p \"Sure\"))" (:after "(yes or no) " "y") (:after "(yes or no) " "no")
                    "(let ((text (with-open-file (s \"/tmp/session.txt\") (let ((v (make-string (file-length s)))) (subseq v 0 (read-sequence v s)))))) (list :found (mapcar (lambda (x) (and (search x text) t)) '(\"(progn (print 'shown)\" \"SHOWN\" \"debug[1]\" \"perhaps\" \"Please answer y or n.\" \"(:ANSWERED T)\" \"LATER\" \"BETWEEN\"))))"
                    "(progn (dribble \"/tmp/session.txt\") (with-open-file (s \"/tmp/session.txt\" :direction :output :if-exists :supersede) (write-line \"other\" s)) :spoiled)"
                    "(list :alive djos-system::*dribble*)"
                    "(quit)")
                  :timeout 300)))
    (flet ((has (s) (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 5000))))))
      (has "(:ANSWERED T)")
      (has "Please answer yes or no.")
      (has "(:ASKED NIL)")
      (has "(:FOUND (T T T T T T T NIL))")
      (has "DRIBBLE stopped: ")
      (has "(:ALIVE NIL)"))))
