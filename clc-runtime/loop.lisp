;;; -*- mode: lisp; -*-
;;; LOOP (CLHS 6.1), simple and extended forms.  The expander runs on the host while cross-compiling.
;;;
;;; Expansion:
;;;   (block NAME
;;;     (let* (VARIABLES...)
;;;       (macrolet ((loop-finish () '(go END)))
;;;         (tagbody PROLOGUE (initially forms, then each FOR clause's first value and test)
;;;          NEXT  BODY (the main clauses) STEPS (each FOR clause's next value and test) (go NEXT)
;;;          END   EPILOGUE (finally forms) (return-from NAME RESULT)))))

(in-package "DJOS-SYSTEM")

(eval-when (:compile-toplevel)
  (defvar *loop-tokens* nil
    "Unconsumed clauses of the current extended LOOP, in source order.")
  (defvar *loop-name* nil
    "Block name targeted by RETURN clauses, or NIL for an unnamed loop.")
  (defvar *loop-vars* nil
    "Ordered variable and initializer pairs for the expansion's enclosing LET*.")
  (defvar *loop-prologue* nil
    "Forms that establish and test iteration variables before the first pass.")
  (defvar *loop-initially* nil
    "INITIALLY forms to run before the first iteration values are established.")
  (defvar *loop-body* nil
    "Main clause forms to execute once per successful iteration.")
  (defvar *loop-steps* nil
    "Forms that advance iteration variables and test for termination after the body.")
  (defvar *loop-epilogue* nil
    "FINALLY forms to run on normal loop termination.")
  (defvar *loop-result* nil
    "Form yielding the implicit result after the epilogue.")
  (defvar *loop-accumulators* nil
    "Alist mapping each accumulation name to its kind, value variable and optional tail variable.")
  (defvar *loop-end-tag* nil
    "Fresh tag targeted by LOOP-FINISH and normal termination tests.")
  (defvar *loop-terminating* nil
    "ALWAYS, NEVER or THEREIS clause to check for conflicts with implicit accumulation.")
  (defvar *loop-user-vars* nil
    "Explicitly bound names already seen, used to reject duplicate iteration variables (CLHS 6.1.1.7).")

  (defun loop-error (control &rest arguments)
    "Report malformed LOOP syntax as a program error when the condition class is available."
    ;; a malformed LOOP is a PROGRAM-ERROR (on the host, where expansion errors become one anyway,
    ;; any error)
    (if (find-class 'simple-program-error nil)
        (error 'simple-program-error :format-control control :format-arguments arguments)
        (apply #'error control arguments)))
  (defun loop-kw? (token &rest names)
    "Test a clause symbol against keyword names without regard to its package."
    (and (symbolp token) token (member (symbol-name token) names :test #'string=)))
  (defun loop-peek ()
    "Return the next clause token without consuming it, or NIL at end of input."
    (first *loop-tokens*))
  (defun loop-pop ()
    "Consume and return the next token from the current LOOP expansion."
    (pop *loop-tokens*))
  (defun loop-pop-kw (&rest names)
    "Consume a token matching one of NAMES or report the unexpected clause token."
    (if (apply #'loop-kw? (loop-peek) names) (loop-pop) (loop-error "LOOP: expected one of ~S, got ~S" names (loop-peek))))

  (defun loop-add-var (var &optional init)
    "Register a variable and its initializer once, recursively handling destructuring patterns."
    (cond ((null var))
          ((consp var)
           (loop-add-var (car var))
           (loop-add-var (cdr var)))
          (t (unless (assoc var *loop-vars*) (setf *loop-vars* (append *loop-vars* (list (list var init))))))))

  (defun loop-declare (pattern)
    "Notes the variables of PATTERN; naming one twice is an error."
    (cond ((null pattern))
          ((consp pattern) (loop-declare (car pattern)) (loop-declare (cdr pattern)))
          ((member pattern *loop-user-vars*) (loop-error "LOOP: the variable ~S is bound twice." pattern))
          (t (push pattern *loop-user-vars*))))

  (defun loop-destructure-bindings (pattern value)
    "(var init) bindings giving the variables of PATTERN (NIL-tolerant destructuring) from VALUE."
    (cond ((null pattern) nil)
          ((symbolp pattern) (list (list pattern value)))
          (t (let ((g (gensym "D")))
               (append (list (list g value))
                       (loop-destructure-bindings (car pattern) `(car ,g))
                       (loop-destructure-bindings (cdr pattern) `(cdr ,g)))))))

  (defun loop-default-bindings (pattern type)
    "Bindings for the variables of PATTERN without a value: zero of a numeric type, else NIL."
    (cond ((null pattern) nil)
          ((symbolp pattern)
           (list (list pattern (if (member type '(fixnum integer number float single-float double-float short-float long-float))
                                   (loop-zero type)
                                   nil))))
          (t (append (loop-default-bindings (car pattern) (if (consp type) (car type) type))
                     (loop-default-bindings (cdr pattern) (if (consp type) (cdr type) type))))))

  (defun loop-destructure-setq (pattern value)
    "Forms setting the variables of PATTERN (NIL-tolerant destructuring) from VALUE."
    (cond ((null pattern) nil)
          ((symbolp pattern) (list `(setq ,pattern ,value)))
          (t (let ((g (gensym "D")))
               (loop-add-var g)
               (append (list `(setq ,g ,value))
                       (loop-destructure-setq (car pattern) `(car ,g))
                       (loop-destructure-setq (cdr pattern) `(cdr ,g)))))))

  (defun loop-skip-type ()
    "Reads an optional type spec; returns it (or NIL)."
    (cond ((loop-kw? (loop-peek) "OF-TYPE") (loop-pop) (loop-pop))
          ((and (symbolp (loop-peek))
                (member (loop-peek) '(fixnum float t nil integer number single-float double-float short-float long-float string character)))
           (loop-pop))))

  (defun loop-zero (type)
    "Choose an integer or floating-point zero appropriate for TYPE."
    ;; the initial value of a numeric accumulator or variable of TYPE
    (case (if (consp type) (car type) type) ((float single-float short-float) 0.0) ((double-float long-float) 0d0) (t 0)))

  (defun loop-main-clause-start? (token)
    "Recognize a token that can end a preceding clause and begin a new LOOP clause."
    (loop-kw? token "DO" "DOING" "RETURN" "COLLECT" "COLLECTING" "APPEND" "APPENDING" "NCONC" "NCONCING"
              "COUNT" "COUNTING" "SUM" "SUMMING" "MAXIMIZE" "MAXIMIZING" "MINIMIZE" "MINIMIZING"
              "WHEN" "IF" "UNLESS" "WHILE" "UNTIL" "ALWAYS" "NEVER" "THEREIS" "REPEAT"
              "INITIALLY" "FINALLY" "FOR" "AS" "WITH" "NAMED" "AND" "ELSE" "END"))

  (defun loop-compound-forms ()
    "Consume consecutive compound forms in source order, stopping before the next clause."
    (let ((forms '()))
      (loop while (and *loop-tokens* (consp (loop-peek))) do (push (loop-pop) forms))
      (nreverse forms)))

  (defun loop-accumulator (kind into &optional type)
    "Find or allocate the accumulator state for INTO or the default result."
    (let ((name (or into '%loop-default)))
      (or (cdr (assoc name *loop-accumulators*))
          (let* ((var (or into (gensym "ACC")))
                 (tail (and (member kind '(:list)) (gensym "TAIL")))
                 (entry (list kind var tail)))
            (when into (loop-declare into))
            (loop-add-var var (case kind (:list nil) ((:sum :count) (loop-zero type)) (t nil)))
            (when tail (loop-add-var tail nil))
            (push (cons name entry) *loop-accumulators*)
            (unless into (setf *loop-result* var))
            entry))))

  (defun loop-parse-for ()
    "Parse an iteration specification and prepare its bindings, initial tests and step forms."
    (let ((var (loop-pop)))
      (loop-declare var)
      (loop-skip-type)
      (let ((kw (loop-pop)))
        (cond
          ((loop-kw? kw "IN" "ON")
           (let ((list (loop-pop)) (step '#'cdr) (tail (gensym "LIST")) (step-var (gensym "STEP")))
             (when (loop-kw? (loop-peek) "BY") (loop-pop) (setf step (loop-pop)))
             (loop-add-var tail)
             (loop-add-var step-var)
             (loop-add-var var)
             (let ((set (if (loop-kw? kw "IN")
                            (loop-destructure-setq var `(car ,tail))
                            (loop-destructure-setq var tail)))
                   (test (if (loop-kw? kw "IN") `(endp ,tail) `(atom ,tail))))
               ;; the BY form is evaluated once, after the list form
               (setf *loop-prologue* (append *loop-prologue* `((setq ,tail ,list ,step-var ,step) (when ,test (go ,*loop-end-tag*)) ,@set)))
               (setf *loop-steps* (append *loop-steps* `((setq ,tail (funcall ,step-var ,tail)) (when ,test (go ,*loop-end-tag*)) ,@set))))))
          ((loop-kw? kw "=")
           (let ((init (loop-pop)))
             (loop-add-var var)
             (if (loop-kw? (loop-peek) "THEN")
                 (let ((then (progn (loop-pop) (loop-pop))))
                   (setf *loop-prologue* (append *loop-prologue* (loop-destructure-setq var init)))
                   (setf *loop-steps* (append *loop-steps* (loop-destructure-setq var then))))
                 (progn
                   (setf *loop-prologue* (append *loop-prologue* (loop-destructure-setq var init)))
                   (setf *loop-steps* (append *loop-steps* (loop-destructure-setq var init)))))))
          ((loop-kw? kw "ACROSS")
           (let ((vector (gensym "VECTOR")) (index (gensym "INDEX")))
             (loop-add-var vector) (loop-add-var index 0) (loop-add-var var)
             (let ((set (loop-destructure-setq var `(aref ,vector ,index))))
               (setf *loop-prologue* (append *loop-prologue* `((setq ,vector ,(loop-pop) ,index 0)
                                                               (when (>= ,index (length ,vector)) (go ,*loop-end-tag*))
                                                               ,@set)))
               (setf *loop-steps* (append *loop-steps* `((setq ,index (+ ,index 1))
                                                         (when (>= ,index (length ,vector)) (go ,*loop-end-tag*))
                                                         ,@set))))))
          ((loop-kw? kw "BEING")
           (loop-pop-kw "THE" "EACH")
           (let ((what (loop-pop)))
             ;; the package of a symbol iteration defaults to *PACKAGE*
             (let ((source (if (and (not (loop-kw? (loop-peek) "OF" "IN"))
                                    (loop-kw? what "SYMBOL" "SYMBOLS" "PRESENT-SYMBOL" "PRESENT-SYMBOLS"
                                              "EXTERNAL-SYMBOL" "EXTERNAL-SYMBOLS"))
                               '*package*
                               (progn (loop-pop-kw "OF" "IN") (loop-pop))))
                   (other nil))
               (when (loop-kw? (loop-peek) "USING")
                 (loop-pop)
                 (setf other (second (loop-pop))))
               (cond
                 ((loop-kw? what "HASH-KEY" "HASH-KEYS" "HASH-VALUE" "HASH-VALUES")
                  (let ((entries (gensym "ENTRIES")) (keys? (loop-kw? what "HASH-KEY" "HASH-KEYS")))
                    (loop-add-var entries) (loop-add-var var) (when other (loop-declare other) (loop-add-var other))
                    (let ((set (append (loop-destructure-setq var (if keys? `(caar ,entries) `(cdar ,entries)))
                                       (when other (loop-destructure-setq other (if keys? `(cdar ,entries) `(caar ,entries)))))))
                      (setf *loop-prologue* (append *loop-prologue* `((setq ,entries (hash-table-alist ,source))
                                                                      (when (endp ,entries) (go ,*loop-end-tag*)) ,@set)))
                      (setf *loop-steps* (append *loop-steps* `((setq ,entries (cdr ,entries))
                                                                (when (endp ,entries) (go ,*loop-end-tag*)) ,@set))))))
                 ((loop-kw? what "SYMBOL" "SYMBOLS" "PRESENT-SYMBOL" "PRESENT-SYMBOLS" "EXTERNAL-SYMBOL" "EXTERNAL-SYMBOLS")
                  (let ((entries (gensym "SYMBOLS"))
                        (kinds (cond ((loop-kw? what "SYMBOL" "SYMBOLS") ''(:internal :external :inherited))
                                     ((loop-kw? what "PRESENT-SYMBOL" "PRESENT-SYMBOLS") ''(:internal :external))
                                     (t ''(:external)))))
                    (loop-add-var entries) (loop-add-var var)
                    (setf *loop-prologue* (append *loop-prologue* `((setq ,entries (package-symbols (find-package-or-lose ,source) ,kinds))
                                                                    (when (endp ,entries) (go ,*loop-end-tag*))
                                                                    ,@(loop-destructure-setq var `(caar ,entries)))))
                    (setf *loop-steps* (append *loop-steps* `((setq ,entries (cdr ,entries))
                                                              (when (endp ,entries) (go ,*loop-end-tag*))
                                                              ,@(loop-destructure-setq var `(caar ,entries)))))))
                 (t (loop-error "LOOP: unknown iteration ~S" what))))))
          ((loop-kw? kw "FROM" "DOWNFROM" "UPFROM" "TO" "UPTO" "BELOW" "DOWNTO" "ABOVE" "BY")
           (push kw *loop-tokens*)
           (let ((start nil) (end nil) (step nil) (direction nil) (inclusive t) (end-var (gensym "END")) (step-var (gensym "STEP"))
                 (inits '()))           ; the forms, in the order written (CLHS 6.1.2.1.1)
             (when (null var) (setf var (gensym "I")))
             (loop
               (let ((k (loop-peek)))
                 (cond ((loop-kw? k "FROM") (loop-pop) (setf start (loop-pop)) (push `(setq ,var ,start) inits))
                       ((loop-kw? k "DOWNFROM") (loop-pop) (setf start (loop-pop) direction :down) (push `(setq ,var ,start) inits))
                       ((loop-kw? k "UPFROM") (loop-pop) (setf start (loop-pop) direction :up) (push `(setq ,var ,start) inits))
                       ((loop-kw? k "TO") (loop-pop) (setf end (loop-pop)) (push `(setq ,end-var ,end) inits))
                       ((loop-kw? k "UPTO") (loop-pop) (setf end (loop-pop) direction :up) (push `(setq ,end-var ,end) inits))
                       ((loop-kw? k "BELOW") (loop-pop) (setf end (loop-pop) inclusive nil direction (or direction :up)) (push `(setq ,end-var ,end) inits))
                       ((loop-kw? k "DOWNTO") (loop-pop) (setf end (loop-pop) direction :down) (push `(setq ,end-var ,end) inits))
                       ((loop-kw? k "ABOVE") (loop-pop) (setf end (loop-pop) inclusive nil direction :down) (push `(setq ,end-var ,end) inits))
                       ((loop-kw? k "BY") (loop-pop) (setf step (loop-pop)) (push `(setq ,step-var ,step) inits))
                       (t (return)))))
             (setf inits (nreverse inits))
             (unless start (push `(setq ,var 0) inits))
             (unless step (setf inits (append inits `((setq ,step-var 1)))))
             (let* ((down (eq direction :down))
                    (test (and end (if down
                                       (if inclusive `(< ,var ,end-var) `(<= ,var ,end-var))
                                       (if inclusive `(> ,var ,end-var) `(>= ,var ,end-var))))))
               (loop-add-var var 0)
               (when end (loop-add-var end-var))
               (loop-add-var step-var)
               (setf *loop-prologue* (append *loop-prologue*
                                             `(,@inits
                                               ,@(when test `((when ,test (go ,*loop-end-tag*)))))))
               (setf *loop-steps* (append *loop-steps*
                                          `((setq ,var (,(if down '- '+) ,var ,step-var))
                                            ,@(when test `((when ,test (go ,*loop-end-tag*))))))))))
          (t (loop-error "LOOP: unknown FOR clause ~S ~S" var kw))))))

  (defun loop-parse-conditional (kind)
    "Expand a conditional clause and its optional ELSE, binding the test value once."
    (let* ((test (loop-pop))
           (it (gensym "IT"))
           (then (loop-parse-clause-group it))
           (else (when (loop-kw? (loop-peek) "ELSE") (loop-pop) (loop-parse-clause-group it))))
      (when (loop-kw? (loop-peek) "END") (loop-pop))
      (loop-add-var it)
      `(if ,(if (loop-kw? kind "UNLESS") `(not (setq ,it ,test)) `(setq ,it ,test))
           (progn ,@then)
           (progn ,@else))))

  (defun loop-parse-clause-group (it)
    "Read AND-linked selectable clauses, making IT available only in the first."
    ;; IT names the test's value in the first clause only
    (let ((forms (list (loop-parse-selectable it))))
      (loop while (loop-kw? (loop-peek) "AND")
            do (loop-pop) (setf forms (append forms (list (loop-parse-selectable)))))
      forms))

  (defun loop-value-form (it)
    "Consume a value form, substituting the conditional test variable for IT when in scope."
    (if (and it (loop-kw? (loop-peek) "IT")) (progn (loop-pop) it) (loop-pop)))

  (defun loop-parse-selectable (&optional it)
    "Expand a clause permitted inside a conditional branch, optionally using IT."
    (let ((kw (loop-pop)))
      (cond
        ((loop-kw? kw "DO" "DOING") `(progn ,@(loop-compound-forms)))
        ((loop-kw? kw "RETURN") `(return-from ,*loop-name* ,(loop-value-form it)))
        ((loop-kw? kw "COLLECT" "COLLECTING" "APPEND" "APPENDING" "NCONC" "NCONCING")
         (let* ((form (loop-value-form it))
                (into (when (loop-kw? (loop-peek) "INTO") (loop-pop) (loop-pop)))
                (acc (loop-accumulator :list into))
                (var (second acc)) (tail (third acc))
                (new (cond ((loop-kw? kw "COLLECT" "COLLECTING") `(list ,form))
                           ((loop-kw? kw "APPEND" "APPENDING") `(copy-list ,form))
                           (t form))))
           (if tail
               `(let ((new ,new))
                  (if ,tail (rplacd ,tail new) (setq ,var new))
                  (when new (setq ,tail (last new))))
               `(setq ,var (nconc ,var ,new)))))
        ((loop-kw? kw "COUNT" "COUNTING" "SUM" "SUMMING" "MAXIMIZE" "MAXIMIZING" "MINIMIZE" "MINIMIZING")
         (let* ((form (loop-value-form it))
                (into (when (loop-kw? (loop-peek) "INTO") (loop-pop) (loop-pop)))
                (kind (cond ((loop-kw? kw "COUNT" "COUNTING") :count)
                            ((loop-kw? kw "SUM" "SUMMING") :sum)
                            ((loop-kw? kw "MAXIMIZE" "MAXIMIZING") :max)
                            (t :min)))
                (type (loop-skip-type))
                (var (second (loop-accumulator kind into type))))
           (ecase kind
             (:count `(when ,form (setq ,var (+ ,var 1))))
             (:sum `(setq ,var (+ ,var ,form)))
             (:max `(let ((v ,form)) (when (or (null ,var) (> v ,var)) (setq ,var v))))
             (:min `(let ((v ,form)) (when (or (null ,var) (< v ,var)) (setq ,var v)))))))
        ((loop-kw? kw "WHEN" "IF" "UNLESS") (loop-parse-conditional kw))
        (t (loop-error "LOOP: unexpected ~S" kw)))))

  (defun loop-parse-clause ()
    "Consume one extended LOOP clause and update the current expansion state."
    (let ((kw (loop-peek)))
      (cond
        ((loop-kw? kw "NAMED") (loop-pop) (setf *loop-name* (loop-pop)))
        ((loop-kw? kw "WITH")
         (loop-pop)
         ;; bound in order, each with its value (a later one sees the earlier ones)
         ;; clauses joined by AND bind in parallel: their values are computed first (into
         ;; temporaries, in order), then the variables are bound
         (let ((pending '()))
           (loop
             (let* ((var (loop-pop)) (type (loop-skip-type)))
               (loop-declare var)
               (if (loop-kw? (loop-peek) "=")
                   (let ((g (gensym "WITH")))
                     (loop-pop)
                     ;; even a NIL variable's value is computed
                     (setf *loop-vars* (append *loop-vars* (list (list g (loop-pop)))))
                     (push (cons var g) pending))
                   (dolist (b (loop-default-bindings var type))
                     (push (cons b nil) pending))))
             (if (loop-kw? (loop-peek) "AND") (loop-pop) (return)))
           (dolist (entry (reverse pending))
             (if (cdr entry)
                 (dolist (b (loop-destructure-bindings (car entry) (cdr entry)))
                   (setf *loop-vars* (append *loop-vars* (list b))))
                 (setf *loop-vars* (append *loop-vars* (list (car entry))))))))
        ((loop-kw? kw "FOR" "AS")
         (loop-pop)
         ;; clauses joined by AND step in parallel: each sees the others' values from before the step
         (let ((clauses '()))         ; (variables . step forms) of each clause
           (loop (let ((nvars (length *loop-vars*)) (nsteps (length *loop-steps*)))
                   (loop-parse-for)
                   (push (cons (mapcar #'first (nthcdr nvars *loop-vars*)) (nthcdr nsteps *loop-steps*)) clauses)
                   (setf *loop-steps* (subseq *loop-steps* 0 nsteps)))
                 (if (loop-kw? (loop-peek) "AND") (loop-pop) (return)))
           (setf clauses (nreverse clauses))
           (if (null (cdr clauses))
               (setf *loop-steps* (append *loop-steps* (cdr (first clauses))))
               (let ((olds '()) (forms '()))
                 (dolist (c clauses)
                   (let ((binds (mapcar (lambda (o) (list (car o) (cdr o))) olds)))
                     (setf forms (append forms (if binds `((let ,binds ,@(cdr c))) (cdr c)))))
                   (dolist (v (car c)) (push (cons v (gensym "OLD")) olds)))
                 (setf *loop-steps*
                       (append *loop-steps* `((let ,(mapcar (lambda (o) (list (cdr o) (car o))) olds) ,@forms))))))))
        ((loop-kw? kw "REPEAT")
         (loop-pop)
         (let ((count (gensym "REPEAT")))
           (loop-add-var count)
           (setf *loop-prologue* (append *loop-prologue* `((setq ,count ,(loop-pop)))))
           (setf *loop-body* (append *loop-body* `((when (<= ,count 0) (go ,*loop-end-tag*)) (setq ,count (- ,count 1)))))))
        ((loop-kw? kw "INITIALLY") (loop-pop) (setf *loop-initially* (append *loop-initially* (loop-compound-forms))))
        ((loop-kw? kw "FINALLY") (loop-pop) (setf *loop-epilogue* (append *loop-epilogue* (loop-compound-forms))))
        ((loop-kw? kw "WHILE") (loop-pop) (setf *loop-body* (append *loop-body* `((unless ,(loop-pop) (go ,*loop-end-tag*))))))
        ((loop-kw? kw "UNTIL") (loop-pop) (setf *loop-body* (append *loop-body* `((when ,(loop-pop) (go ,*loop-end-tag*))))))
        ((loop-kw? kw "ALWAYS") (setf *loop-terminating* (loop-pop))
         (setf *loop-result* t)
         (setf *loop-body* (append *loop-body* `((unless ,(loop-pop) (return-from ,*loop-name* nil))))))
        ((loop-kw? kw "NEVER") (setf *loop-terminating* (loop-pop))
         (setf *loop-result* t)
         (setf *loop-body* (append *loop-body* `((when ,(loop-pop) (return-from ,*loop-name* nil))))))
        ((loop-kw? kw "THEREIS") (setf *loop-terminating* (loop-pop))
         (setf *loop-body* (append *loop-body* `((let ((v ,(loop-pop))) (when v (return-from ,*loop-name* v)))))))
        (t (setf *loop-body* (append *loop-body* (list (loop-parse-selectable))))))))

  (defun loop-expand (forms)
    "Generate a simple indefinite loop or parse extended clauses into a block and iteration body."
    (if (or (null forms) (consp (first forms)))
        (let ((top (gensym "LOOP")))
          `(block nil (tagbody ,top (progn ,@forms) (go ,top))))
        (let ((*loop-tokens* forms) (*loop-name* nil) (*loop-vars* '()) (*loop-prologue* '()) (*loop-initially* '())
              (*loop-body* '()) (*loop-steps* '()) (*loop-epilogue* '()) (*loop-result* nil)
              (*loop-accumulators* '()) (*loop-end-tag* (gensym "END")) (*loop-user-vars* '()) (*loop-terminating* nil))
          (loop while *loop-tokens* do (loop-parse-clause))
          ;; ALWAYS, NEVER and THEREIS give the loop's value, as does an unnamed accumulation
          (when (and *loop-terminating* (assoc '%loop-default *loop-accumulators*))
            (loop-error "LOOP: ~A with an accumulation clause." *loop-terminating*))
          (let ((next (gensym "NEXT")))
            `(block ,*loop-name*
               (let* ,*loop-vars*
                 (macrolet ((loop-finish () '(go ,*loop-end-tag*)))
                   (tagbody
                      ,@*loop-initially* ,@*loop-prologue*
                      ,next
                      ,@*loop-body*
                      ,@*loop-steps*
                      (go ,next)
                      ,*loop-end-tag*
                      ,@*loop-epilogue*
                      (return-from ,*loop-name* ,*loop-result*))))))))))

(defmacro loop (&rest forms)
  "Repeat a body indefinitely or use extended clauses for iteration, accumulation and termination."
  (loop-expand forms))
