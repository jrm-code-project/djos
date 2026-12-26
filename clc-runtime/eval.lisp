;;; -*- mode: lisp; -*-
;;; EVAL and COMPILE on the target: an evaluator over lexical environments.  Functions it makes are
;;; ordinary closures (compiled code calls them like any other), special bindings go through
;;; PROGV, non-local exits through CATCH and THROW.  The environment object is also what macro
;;; expanders get as &ENVIRONMENT, so MACROEXPAND sees local macros and symbol macros.

(in-package "DJOS-SYSTEM")

;;; ---- lexical environments

(defstruct (eval-env (:conc-name eval-env/)
                     (:constructor make-env (vars funs blocks tags &optional safety)) (:copier nil) (:predicate eval-env?))
  "Interpreter environment mapping names to variable, function, block and tag bindings."
  (vars nil :read-only t)     ; alist: name -> (value [checked type]) | :special | (:symbol-macro . expansion)
  (funs nil :read-only t)     ; alist: name -> function | (:macro . expander)
  (blocks nil :read-only t)   ; alist: name -> catch tag
  (tags nil :read-only t)     ; alist: go tag -> (catch tag . forms after the go tag)
  (safety nil :read-only t))  ; the OPTIMIZE quality SAFETY declared here, or NIL

(defun env-extend (env &key vars funs blocks tags)
  "Extend ENV with the supplied lexical bindings, preserving the enclosing scopes."
  (if env
      (make-env (append vars (eval-env/vars env)) (append funs (eval-env/funs env))
                 (append blocks (eval-env/blocks env)) (append tags (eval-env/tags env))
                 (eval-env/safety env))
      (make-env vars funs blocks tags)))

(defun lookup-environment-variable (env name)
  "Find the innermost variable or symbol-macro entry for NAME in ENV, or NIL."
  (and env (assoc name (eval-env/vars env) :test #'eq)))
(defun env-fun (env name)
  "Find the innermost function or macro binding in ENV, comparing names with EQUAL."
  (and env (assoc name (eval-env/funs env) :test #'equal)))

;;; A lexical environment that is a list is the compiler's (CLC running on the target, D42): the
;;; runtime's macros get it as &ENVIRONMENT when CLC expands them, and look things up in it through
;;; these functions, which the compiler sets when it is loaded.
(defvar *foreign-environment-macro* nil
  "(lambda (environment symbol)): the macro expander of SYMBOL in a compiler environment, :SHADOWED
for a local function, NIL to use the global definition.")
(defvar *foreign-environment-symbol-macro* nil
  "(lambda (environment symbol)): (expansion) for a symbol macro, :SHADOWED for a variable, NIL to
use the global definition.")

(defun environment-macro (environment symbol)
  "Return the local macro expander, :SHADOWED for a function binding, or NIL if absent."
  ;; a local macro's expander, :SHADOWED for a local function, NIL when not local
  (if (listp environment)
      (and *foreign-environment-macro* (funcall *foreign-environment-macro* environment symbol))
      (let ((entry (env-fun environment symbol)))
        (cond ((null entry) nil)
              ((and (consp (cdr entry)) (eq (cadr entry) :macro)) (cddr entry))
              (t :shadowed)))))

(defun symbol-macro-expansion (symbol environment)
  "Return the visible symbol-macro expansion wrapped in a list, or NIL if none applies."
  ;; (expansion) for a symbol macro, else NIL
  (if (and environment (listp environment))
      (let ((local (and *foreign-environment-symbol-macro*
                        (funcall *foreign-environment-symbol-macro* environment symbol))))
        (cond ((eq local :shadowed) nil)
              (local local)
              (t (get symbol '%symbol-macro))))
      (let ((entry (lookup-environment-variable environment symbol)))
        (cond ((null entry) (get symbol '%symbol-macro))
              ((and (consp (cdr entry)) (eq (cadr entry) :symbol-macro)) (list (cddr entry)))
              (t nil)))))

(defun globally-special? (symbol)
  "Test the special proclamation bit in the symbol flags."
  (logtest (%symbol-flags symbol) 2))
(defun constant-symbol? (symbol)
  "Test the constant bit in the symbol flags."
  (logtest (%symbol-flags symbol) 4))

;;; ---- declarations and bodies

(defvar *safety* 1 "The global value of the OPTIMIZE quality SAFETY: at 3, declared types are checked (D223).")
(defvar *speed* 1 "The global value of the OPTIMIZE quality SPEED, for files compiled later.")

(defun declaration-specifiers (decls)
  "The specifiers in DECLS, a list of DECLARE expressions, as one list."
  (if (and decls (null (cdr decls)))
      (cdr (car decls))
      (mapcan (lambda (declare) (copy-list (cdr declare))) decls)))

(defun environment-safety (env decls)
  "The value of the quality SAFETY in the scope of DECLS, a list of DECLARE expressions, in ENV."
  (or (and decls (declared-quality 'safety (declaration-specifiers decls)))
      (and env (eval-env/safety env))
      *safety*))

(defun with-safety (env safety)
  "ENV with the quality SAFETY declared in it, unless that is NIL or what ENV has."
  (cond ((or (null safety) (and env (eql safety (eval-env/safety env)))) env)
        (env (make-env (eval-env/vars env) (eval-env/funs env) (eval-env/blocks env) (eval-env/tags env) safety))
        (t (make-env '() '() '() '() safety))))

(defun checked-specifiers (env decls)
  "The specifiers in DECLS if the types they declare are to be checked, else NIL."
  (and decls (= (environment-safety env decls) 3) (declaration-specifiers decls)))

(defun lexical-entry (name value specifiers)
  "The environment's entry for a variable NAME.  SPECIFIERS, from CHECKED-SPECIFIERS, may give a type, which VALUE and
those assigned later must have."
  (let ((type (if specifiers (declared-type name specifiers) t)))
    (if (eq type t)
        (list name value)
        (list name (check-declared-type value type) type))))

(defun eval-declared-specials (decls)
  "Collect the names declared SPECIAL in the leading declarations."
  (let ((names '()))
    (dolist (d decls names)
      (dolist (spec (cdr d))
        (when (and (consp spec) (eq (car spec) 'special))
          (setq names (append (cdr spec) names)))))))

(defun body-parts (body &optional doc-allowed)
  "Return declarations and executable forms separately, skipping an allowed documentation string."
  ;; (values declarations forms)
  (let ((decls '()))
    (do () (nil)
      (cond ((and (consp (first body)) (eq (car (first body)) 'declare)) (push (pop body) decls))
            ((and doc-allowed (stringp (first body)) (rest body)) (pop body) (setq doc-allowed nil))
            (t (return (values (nreverse decls) body)))))))

(defun special-binding? (name specials)
  "Test whether NAME is special globally or in the current declarations."
  (or (member name specials) (globally-special? name)))

(defun body-env (env decls)
  "ENV with what DECLS, of a form that binds no variables, say of the body."
  (if decls
      (with-safety (free-special-env env (eval-declared-specials decls) '())
                   (declared-quality 'safety (declaration-specifiers decls)))
      env))

(defun free-special-env (env specials bound)
  "Mark declared specials not bound here as dynamic references in the body environment."
  ;; references to names declared special (and not bound here) are dynamic in the body
  (let ((free (remove-if (lambda (n) (member n bound)) specials)))
    (if free (env-extend env :vars (mapcar (lambda (n) (cons n :special)) free)) env)))

;;; ---- the evaluator

(defun eval (form)
  "Evaluate FORM in the null lexical environment with the current dynamic bindings."
  (eval-in-environment form nil))

(defun eval-body (forms env)
  "Evaluate FORMS in order in ENV, preserving all values of the last form."
  ;; the last form is evaluated as a tail call, so interpreted code keeps its tail calls (D46)
  (cond ((null forms) nil)
        ((null (cdr forms)) (eval-in-environment (car forms) env))
        (t (eval-in-environment (car forms) env) (eval-body (cdr forms) env))))

(defun eval-in-environment (form env)
  "Interpret FORM in ENV, distinguishing variable references, compound forms and literals."
  (cond ((symbolp form) (eval-symbol form env))
        ((atom form) form)
        ((symbolp (car form)) (eval-compound form env))
        (t (check-form form)            ; its operator is a lambda expression, or this signals an error
           (apply (make-function (car form) env nil) (eval-arguments (cdr form) env)))))

(defun unassignable? (symbol)
  "Is SYMBOL a constant, which no code may bind or assign?"
  (or (null symbol) (eq symbol t) (keywordp symbol) (constant-symbol? symbol)))

(defun check-form (form)
  "Signal a PROGRAM-ERROR if FORM, a list headed by a special operator or a lambda expression, is malformed."
  (let ((problem (form-problem form #'unassignable?)))
    (when problem
      (error 'simple-program-error :format-control "Malformed code: ~A in ~S." :format-arguments (list problem form)))))

(defun eval-symbol (symbol env)
  "Resolve a symbol macro or read the lexical or dynamic value of SYMBOL in ENV."
  (cond ((or (null symbol) (eq symbol t) (keywordp symbol)) symbol)
        (t (let ((entry (lookup-environment-variable env symbol)))
             (cond ((null entry)
                    (let ((expansion (get symbol '%symbol-macro)))
                      (if expansion (eval-in-environment (car expansion) env) (symbol-value symbol))))
                   ((eq (cdr entry) :special) (symbol-value symbol))
                   ((eq (cadr entry) :symbol-macro) (eval-in-environment (cddr entry) env))
                   (t (cadr entry)))))))

(defun eval-arguments (forms env)
  "Evaluate arguments left to right. A captured continuation can reuse
the partial list, so reversing it must not change its links."
  (let ((values '()))
    (do ((tail forms (cdr tail))) ((null tail) (reverse values))
      (unless (consp tail)
        (error 'simple-program-error :format-control "Malformed code: the arguments ~S are a dotted list."
                                     :format-arguments (list forms)))
      (push (eval-in-environment (car tail) env) values))))

(defun expand-for-eval (expander form env)
  "The expansion of FORM.  An error in its macro's EXPANDER means the form is malformed: it is signalled as a
PROGRAM-ERROR, as compiled code does, but inside the expander's call, where the debugger can show it."
  (handler-bind ((error (lambda (condition)
                          (unless (typep condition 'program-error)
                            (error 'simple-program-error :format-control "Expanding ~S signalled: ~A"
                                                         :format-arguments (list (car form) condition))))))
    (funcall *macroexpand-hook* expander form env)))

(defun eval-compound (form env)
  "Dispatch a compound form to its special operator, macro expander or function."
  (let* ((head (car form))
         (handler (get head '%special-form)))
    (cond (handler (check-form form) (funcall handler form env))
          (t (let ((local (env-fun env head)))
               (cond ((and local (consp (cdr local)) (eq (cadr local) :macro))
                      (eval-in-environment (expand-for-eval (cddr local) form env) env))
                     (local (apply (cdr local) (eval-arguments (cdr form) env)))
                     ((macro-function head)
                      (eval-in-environment (expand-for-eval (macro-function head) form env) env))
                     ((eq head 'declare) (check-form form))
                     (t (let ((function (fdefinition head)))
                          (apply function (eval-arguments (cdr form) env))))))))))

(defmacro define-evaluator (name (form env) &body body)
  "Install BODY as the interpreter for special operator NAME, given the whole form and environment."
  `(setf (get ',name '%special-form)
         (named-lambda ,(symbolicate "EVAL-" name) (,form ,env)
           (declare (ignorable ,env))
           ,@body)))

;;; ---- simple special forms

(define-evaluator quote (form env)
  "Return the quoted object without interpreting it in ENV."
  (second form))

(define-evaluator if (form env)
  "Evaluate only the branch chosen by the primary value of the test."
  (if (eval-in-environment (second form) env) (eval-in-environment (third form) env) (eval-in-environment (fourth form) env)))

(define-evaluator progn (form env)
  "Evaluate the body in order with its last form in tail position."
  (eval-body (cdr form) env))

(define-evaluator the (form env)
  "Evaluate the value form, and check its values' types where the quality SAFETY is 3."
  (if (and (= (environment-safety env nil) 3) (not (eq (second form) t)))
      (multiple-value-call #'check-declared-values (second form) (eval-in-environment (third form) env))
      (eval-in-environment (third form) env)))

(define-evaluator eval-when (form env)
  "Run the body only when the situations include :EXECUTE or EVAL."
  (if (or (member :execute (second form)) (member 'eval (second form)))
      (eval-body (cddr form) env)
      nil))

(define-evaluator load-time-value (form env)
  "Compute the value immediately in the null lexical environment."
  (eval-in-environment (second form) nil))

(define-evaluator locally (form env)
  "Interpret the body with its local special declarations in effect."
  (multiple-value-bind (decls body) (body-parts (cdr form))
    (eval-body body (body-env env decls))))

(define-evaluator setq (form env)
  "Process assignments from left to right and return the last assigned value."
  (let ((pairs (cdr form)) (value nil))
    (do () ((null pairs) value)
      (setq value (eval-assign (first pairs) (second pairs) env))
      (setq pairs (cddr pairs)))))

(defun eval-assign (symbol value-form env)
  "Assign VALUE-FORM to a symbol macro place, lexical cell or special variable in ENV."
  (let ((entry (lookup-environment-variable env symbol)))
    (cond ((and entry (consp (cdr entry)) (eq (cadr entry) :symbol-macro))
           (eval-in-environment `(setf ,(cddr entry) ,value-form) env))
          ((and (null entry) (get symbol '%symbol-macro))
           (eval-in-environment `(setf ,(car (get symbol '%symbol-macro)) ,value-form) env))
          ((or (null entry) (eq (cdr entry) :special))
           (set symbol (eval-in-environment value-form env)))
          (t (let ((value (eval-in-environment value-form env)))
             (when (cddr entry) (check-declared-type value (caddr entry)))
             (rplaca (cdr entry) value)
             value)))))

(define-evaluator multiple-value-call (form env)
  "Pass all values of each argument form in order to the designated function."
  (let ((function (function-designator (eval-in-environment (second form) env)))
        (arguments '()))
    (dolist (f (cddr form))
      (setq arguments (append arguments (multiple-value-list (eval-in-environment f env)))))
    (apply function arguments)))

(define-evaluator multiple-value-prog1 (form env)
  "Preserve all values of the first form while evaluating the rest for effect."
  (multiple-value-prog1 (eval-in-environment (second form) env)
    (eval-body (cddr form) env)))

(define-evaluator multiple-value-bind (form env)
  "Interpret the body with successive results bound to the supplied variables."
  (destructuring-bind (vars values-form &body body) (cdr form)
    (let ((values (multiple-value-list (eval-in-environment values-form env))))
      (eval-let (mapcar (lambda (v) (list v (list 'quote (pop values)))) vars) body env nil))))

(define-evaluator funcall (form env)
  "Invoke the evaluated function designator with the primary argument values."
  (unless (cdr form)
    (error 'simple-program-error :format-control "FUNCALL needs a function." :format-arguments '()))
  (apply (function-designator (eval-in-environment (second form) env)) (eval-arguments (cddr form) env)))

(define-evaluator values (form env)
  "Return the primary results of the argument forms as separate values."
  (values-list (eval-arguments (cdr form) env)))

(defun function-designator (f)
  "Return F if already a function, otherwise look up its global definition."
  (if (functionp f) f (fdefinition f)))

;;; ---- bindings

(defun eval-let (bindings body env sequential)
  "Evaluate the bindings and body of LET, or LET* when SEQUENTIAL is true."
  (multiple-value-bind (decls forms) (body-parts body)
    (let* ((specials (eval-declared-specials decls))
           (names (mapcar (lambda (b) (if (consp b) (car b) b)) bindings))
           (checked (checked-specifiers env decls))
           (safety (and decls (declared-quality 'safety (declaration-specifiers decls)))))
      (if sequential
          (bind-sequentially bindings forms env specials names checked safety)
          (let ((lexical '()) (special-names '()) (special-values '()))
            (dolist (b bindings)
              (let ((name (if (consp b) (car b) b))
                    (value (if (and (consp b) (cdr b)) (eval-in-environment (second b) env) nil)))
                (if (special-binding? name specials)
                    (progn (push name special-names) (push (second (lexical-entry name value checked)) special-values)
                           (push (cons name :special) lexical))
                    (push (lexical-entry name value checked) lexical))))
            (let ((inner (with-safety (free-special-env (env-extend env :vars lexical) specials names) safety)))
              (if special-names
                  (progv special-names special-values (eval-body forms inner))
                  (eval-body forms inner))))))))

(defun bind-sequentially (bindings forms env specials names checked safety)
  "Establish LET* bindings in order so each initializer sees earlier bindings. CHECKED are the declarations of types to
check, SAFETY the quality declared for FORMS or NIL."
  (if (null bindings)
      (eval-body forms (with-safety (free-special-env env specials names) safety))
      (let* ((b (car bindings))
             (name (if (consp b) (car b) b))
             (value (if (and (consp b) (cdr b)) (eval-in-environment (second b) env) nil))
             ;; of a name bound twice, the declarations are about the last
             (entry (lexical-entry name value
                                   (and checked
                                        (not (member name (cdr bindings) :key (lambda (b) (if (consp b) (car b) b))))
                                        checked))))
        (if (special-binding? name specials)
            (progv (list name) (cdr entry)
              (bind-sequentially (cdr bindings) forms (env-extend env :vars (list (cons name :special)))
                                  specials names checked safety))
            (bind-sequentially (cdr bindings) forms (env-extend env :vars (list entry))
                                specials names checked safety)))))

(defun expand-named-let (form)
  "The plain form of a named LET, (LET NAME ((VAR INIT) ...) . BODY): as CLC's NAMED-LET-FORM."
  (destructuring-bind (name bindings &rest body) (rest form)
    (let ((vars (mapcar (lambda (b) (if (consp b) (first b) b)) bindings))
          (inits (mapcar (lambda (b) (if (consp b) (second b) nil)) bindings)))
      `((lambda ,vars (labels ((,name ,vars ,@body)) (,name ,@vars))) ,@inits))))

(define-evaluator let (form env)
  "Evaluate parallel bindings or rewrite a named LET into a local recursive function."
  (if (and (second form) (symbolp (second form)))
      (eval-in-environment (expand-named-let form) env)
      (eval-let (second form) (cddr form) env nil)))
(define-evaluator compiler-let (form env)
  "Without a separate compilation phase, bind the variables dynamically during evaluation."
  (let* ((bindings (second form))
         (names (mapcar (lambda (b) (if (consp b) (first b) b)) bindings)))
    (eval-let bindings (cons `(declare (special ,@names)) (cddr form)) env nil)))

(define-evaluator let* (form env)
  "Evaluate each initializer in the environment extended by earlier bindings."
  (eval-let (second form) (cddr form) env t))

(define-evaluator %lap (form env)
  "Reject inline machine instructions outside compiled code."
  (error "~S is for compiled code only (D94): ~S" '%lap (progn env form)))

(define-evaluator progv (form env)
  "Interpret the body under dynamic bindings computed from symbol and value lists."
  (progv (eval-in-environment (second form) env) (eval-in-environment (third form) env)
    (eval-body (cdddr form) env)))

;;; ---- functions

(defstruct (interpreted (:conc-name interpreted/) (:copier nil) (:predicate interpreted?)
                        (:constructor make-interpreted (name lambda-list declarations env specials forms checked safety)))
  "What an interpreted function is made of, the only object its closure captures: DISASSEMBLE finds it there."
  (name nil :read-only t) (lambda-list nil :read-only t) (declarations nil :read-only t)
  (env nil :read-only t) (specials nil :read-only t) (forms nil :read-only t)
  ;; the declarations of types to check, and the quality SAFETY its body runs under
  (checked nil :read-only t) (safety nil :read-only t))

(defun function-source (function)
  "The INTERPRETED object of FUNCTION, or NIL for compiled code."
  ;; a closure's words are its entry, its unit's constants, then the captures
  (and (= (%object-length function) 3)
       (interpreted? (%object-ref function 2))
       (%object-ref function 2)))

(defun make-function (lambda-expression env name)
  "Close LAMBDA-EXPRESSION over ENV, using NAME for the implicit block when supplied."
  ;; (lambda lambda-list . body) as a closure over ENV; NAME, when given, also names a block
  (let* ((lambda-list (second lambda-expression))
         (body (cddr lambda-expression)))
    (multiple-value-bind (decls forms) (body-parts body t)
      (let ((source (make-interpreted name lambda-list decls env (eval-declared-specials decls)
                                      (if name `((block ,(if (consp name) (second name) name) ,@forms)) forms)
                                      (checked-specifiers env decls) (environment-safety env decls))))
        (lambda (&rest arguments)
          (bind-lambda-list (interpreted/lambda-list source) arguments (interpreted/env source)
                            (interpreted/specials source) (interpreted/forms source)
                            (interpreted/checked source) (interpreted/safety source)))))))

(defun bind-variable (name value env specials checked k)
  "Call K with the extended environment while NAME is bound lexically or dynamically to VALUE, whose type CHECKED, the
declarations of types to check, may tell."
  ;; calls K with ENV extended by NAME, bound dynamically if special
  (if (special-binding? name specials)
      (progv (list name) (cdr (lexical-entry name value checked))
        (funcall k (env-extend env :vars (list (cons name :special)))))
      (funcall k (env-extend env :vars (list (lexical-entry name value checked))))))

(defun bind-lambda-list (lambda-list arguments env specials forms checked safety)
  "Bind interpreted function parameters to ARGUMENTS and evaluate FORMS in their scope. CHECKED are the declarations of
types to check, SAFETY the quality FORMS run under."
  (let ((names (lambda-list-names lambda-list)))
    (labels ((finish (env) (eval-body forms (with-safety (free-special-env env specials names) (if (eql safety *safety*) nil safety))))
             (required (ll args env)
               (cond ((or (null ll) (member (car ll) lambda-list-keywords))
                      (optional ll args env))
                     ((null args) (error 'simple-program-error :format-control "Too few arguments: ~S needs more than ~D."
                                                                :format-arguments (list lambda-list (length arguments))))
                     (t (bind-variable (car ll) (car args) env specials checked
                                        (lambda (env) (required (cdr ll) (cdr args) env))))))
             (optional (ll args env)
               (if (eq (car ll) '&optional)
                   (optional-items (cdr ll) args env)
                   (rest-part ll args env)))
             (optional-items (ll args env)
               (if (or (null ll) (member (car ll) lambda-list-keywords))
                   (rest-part ll args env)
                   (let* ((item (car ll))
                          (name (if (consp item) (first item) item))
                          (init (if (consp item) (second item) nil))
                          (supplied (and (consp item) (third item)))
                          (present (not (null args))))
                     (bind-variable name (if present (car args) (eval-in-environment init env)) env specials checked
                                     (lambda (env)
                                       (if supplied
                                           (bind-variable supplied present env specials checked
                                                           (lambda (env) (optional-items (cdr ll) (cdr args) env)))
                                           (optional-items (cdr ll) (cdr args) env)))))))
             (rest-part (ll args env)
               (if (member (car ll) '(&rest &body))
                   (bind-variable (second ll) args env specials checked (lambda (env) (keys (cddr ll) args env t)))
                   (keys ll args env nil)))
             (keys (ll args env rest-p)
               (cond ((eq (car ll) '&key)
                      (when (oddp (length args))
                        (error 'simple-program-error :format-control "Odd number of keyword arguments: ~S"
                                                     :format-arguments (list args)))
                      (let* ((after (member-if (lambda (x) (member x lambda-list-keywords)) (cdr ll)))
                             (specs (ldiff (cdr ll) after)))
                        (unless (or (eq (car after) '&allow-other-keys) (getf args :allow-other-keys))
                          (check-keywords args specs))
                        (key-items specs args env (if (eq (car after) '&allow-other-keys) (cdr after) after))))
                     ((and args (not rest-p) (not (eq (car ll) '&aux)))
                      (error 'simple-program-error :format-control "Too many arguments for ~S: ~S"
                                                   :format-arguments (list lambda-list arguments)))
                     (t (aux ll env))))
             (key-items (specs args env after)
               (if (null specs)
                   (aux after env)
                   (let* ((item (car specs))
                          (spec (if (consp item) (first item) item))
                          (name (if (consp spec) (second spec) spec))
                          (keyword (if (consp spec) (first spec) (intern (symbol-name spec) "KEYWORD")))
                          (init (if (consp item) (second item) nil))
                          (supplied (and (consp item) (third item)))
                          (cell (key-cell args keyword)))
                     (bind-variable name (if cell (cadr cell) (eval-in-environment init env)) env specials checked
                                     (lambda (env)
                                       (if supplied
                                           (bind-variable supplied (not (null cell)) env specials checked
                                                           (lambda (env) (key-items (cdr specs) args env after)))
                                           (key-items (cdr specs) args env after)))))))
             (aux (ll env)
               (cond ((null ll) (finish env))
                     ((eq (car ll) '&aux) (aux-items (cdr ll) env))
                     (t (error "Malformed lambda list ~S." lambda-list))))
             (aux-items (ll env)
               (if (null ll)
                   (finish env)
                   (let ((item (car ll)))
                     (bind-variable (if (consp item) (first item) item)
                                     (if (consp item) (eval-in-environment (second item) env) nil)
                                     env specials checked (lambda (env) (aux-items (cdr ll) env)))))))
      (required lambda-list arguments env))))

(defun check-keywords (args specs)
  "Check the supplied keyword arguments against the accepted parameter specifications."
  (let ((allowed (mapcar (lambda (item)
                           (let ((spec (if (consp item) (first item) item)))
                             (if (consp spec) (first spec) (intern (symbol-name spec) "KEYWORD"))))
                         specs)))
    (do ((tail args (cddr tail))) ((null tail))
      (unless (or (member (car tail) allowed) (eq (car tail) :allow-other-keys))
        (error 'simple-program-error :format-control "Unknown keyword argument ~S; expected one of ~S."
                                     :format-arguments (list (car tail) allowed))))))

(defun lambda-list-names (lambda-list)
  "Collect parameter names for distinguishing bound and free special declarations."
  (let ((names '()))
    (dolist (item lambda-list names)
      (unless (member item lambda-list-keywords)
        (let ((spec (if (consp item) (first item) item)))
          (push (if (consp spec) (second spec) spec) names)
          (when (and (consp item) (third item)) (push (third item) names)))))))

(define-evaluator function (form env)
  "Resolve a lexical or global function name, or close a lambda expression over ENV."
  (let ((name (second form)))
    (cond ((and (consp name) (eq (car name) 'lambda)) (make-function name env nil))
          ((and (consp name) (eq (car name) 'named-lambda))
           (make-function (cons 'lambda (cddr name)) env (second name)))
          (t (let ((local (env-fun env name)))
               (cond ((and local (consp (cdr local)) (eq (cadr local) :macro))
                      (error "~S names a local macro." name))
                     (local (cdr local))
                     ((and (symbolp name) (macro-function name)) (error "~S names a macro." name))
                     ((and (symbolp name) (special-operator-p name)) (error "~S names a special operator." name))
                     (t (fdefinition name))))))))

(define-evaluator lambda (form env)
  "Construct an anonymous interpreted closure capturing ENV."
  (make-function form env nil))

(define-evaluator named-lambda (form env)
  "Capture ENV and establish the named function's implicit block on invocation."
  (make-function (cons 'lambda (cddr form)) env (second form)))

(define-evaluator flet (form env)
  "Bind local functions for the body only, closing their definitions over the outer environment."
  (let ((functions (mapcar (lambda (d) (cons (first d) (make-function (cons 'lambda (cdr d)) env (first d))))
                           (second form))))
    (multiple-value-bind (decls body) (body-parts (cddr form))
      (eval-body body (body-env (env-extend env :funs functions) decls)))))

(define-evaluator labels (form env)
  "Bind mutually recursive functions in a shared lexical environment."
  ;; the functions see each other: their environment is the one they are added to
  (let* ((cells (mapcar (lambda (d) (cons (first d) nil)) (second form)))
         (inner (env-extend env :funs cells)))
    (mapc (lambda (d cell) (rplacd cell (make-function (cons 'lambda (cdr d)) inner (first d))))
          (second form) cells)
    (multiple-value-bind (decls body) (body-parts (cddr form))
      (eval-body body (body-env inner decls)))))

(define-evaluator macrolet (form env)
  "Install local macro expanders while interpreting the body."
  (let ((macros (mapcar (lambda (d)
                          (cons (first d) (cons :macro (make-macro-expander (first d) (second d) (cddr d) env))))
                        (second form))))
    (multiple-value-bind (decls body) (body-parts (cddr form))
      (eval-body body (body-env (env-extend env :funs macros) decls)))))

(define-evaluator symbol-macrolet (form env)
  "Interpret the body with lexical expansions for the specified variable names."
  (let ((macros (mapcar (lambda (d) (cons (first d) (cons :symbol-macro (second d)))) (second form))))
    (multiple-value-bind (decls body) (body-parts (cddr form))
      ;; a special variable or a constant cannot be a symbol macro (CLHS SYMBOL-MACROLET)
      (dolist (m macros)
        (let ((name (car m)))
          (when (or (not (symbolp name)) (constantp name) (globally-special? name)
                    (member name (eval-declared-specials decls)))
            (error 'simple-program-error :format-control "~S cannot be a symbol macro." :format-arguments (list name)))))
      (eval-body body (body-env (env-extend env :vars macros) decls)))))

;;; ---- control

(define-evaluator block (form env)
  "Establish a named exit only if the body might use it, retaining tail calls otherwise."
  ;; a block nothing in its body can leave needs no catch, and its last form stays a tail call (D46)
  (let* ((tag (list (second form)))
         (inner (env-extend env :blocks (list (cons (second form) tag)))))
    (if (block-exit-possible? (second form) (cddr form) env)
        (catch tag (eval-body (cddr form) inner))
        (eval-body (cddr form) inner))))

(defun block-exit-possible? (name body env)
  "Keep the catch for explicit exits, references to NAME, and user macros that
can introduce a RETURN-FROM without mentioning NAME at the call site."
  (let ((seen 0))
    (labels ((walk (x)
               (when (consp x)
                 (when (> (setq seen (+ seen 1)) 100000) (return-from block-exit-possible? t))
                 (let ((head (car x)))
                   (cond ((and (eq head 'return-from) (consp (cdr x)) (eq (cadr x) name))
                          (return-from block-exit-possible? t))
                         ((and (null name) (eq head 'return)) (return-from block-exit-possible? t))
                         ((and (symbolp head) head
                               (or (eq head 'macrolet)
                                   (and (not (eq (symbol-package head) (symbol-package 'car)))
                                        (macro-function head env))))
                          (return-from block-exit-possible? t))
                         ;; #'NAME cannot leave a block, so a function naming itself keeps its tail
                         ;; calls; only a lambda expression's body is looked into
                         ((eq head 'function)
                          (when (and (consp (cdr x)) (consp (cadr x))) (walk (cadr x))))
                         ((and name (symbolp head) (not (eq head 'quote)))
                          (walk-arguments (cdr x)))
                         ;; quoted data may be a template a MACROLET expander returns, such as
                         ;; '(RETURN-FROM #:BLOCK NIL): for a named block, mentioning NAME anywhere
                         ;; in it counts
                         ((eq head 'quote)
                          (when (and name (consp (cdr x))) (mentions (cadr x))))
                         (t (walk head) (walk-arguments (cdr x)))))))
             (mentions (x)
               (cond ((eq x name) (return-from block-exit-possible? t))
                     ((consp x)
                      (when (> (setq seen (+ seen 1)) 100000) (return-from block-exit-possible? t))
                      (mentions (car x))
                      (mentions (cdr x)))))
             (walk-arguments (list)
               (do ((tail list (cdr tail))) ((atom tail))
                 (let ((x (car tail)))
                   (if (and name (eq x name))
                       (return-from block-exit-possible? t)
                       (walk x))))))
      (walk-arguments body)
      nil)))

(define-evaluator return-from (form env)
  "Transfer the result values to the lexically visible block of the given name."
  (let ((entry (and env (assoc (second form) (eval-env/blocks env) :test #'eq))))
    (unless entry (error 'simple-program-error :format-control "No block named ~S." :format-arguments (list (second form))))
    (throw (cdr entry) (eval-in-environment (third form) env))))

(define-evaluator tagbody (form env)
  "Interpret statements with lexical GO targets and return NIL on fallthrough."
  (let* ((id (list 'tagbody))
         (body (cdr form))
         (tags (mapcon (lambda (tail)
                         (when (or (symbolp (car tail)) (integerp (car tail)))
                           (list (cons (car tail) (cons id (cdr tail))))))
                       body))
         (inner (env-extend env :tags tags)))
    (block run
      (do () (nil)
        (setq body (catch id
                     (dolist (f body)
                       (unless (or (symbolp f) (integerp f)) (eval-in-environment f inner)))
                     (return-from run nil)))))))

(define-evaluator go (form env)
  "Resume the enclosing TAGBODY at the lexically resolved tag."
  (let ((entry (and env (assoc (second form) (eval-env/tags env) :test #'eql))))
    (unless entry (error 'simple-program-error :format-control "No tag ~S." :format-arguments (list (second form))))
    (throw (cadr entry) (cddr entry))))

(define-evaluator catch (form env)
  "Establish a dynamic exit using the evaluated tag while interpreting the body."
  (catch (eval-in-environment (second form) env) (eval-body (cddr form) env)))

(define-evaluator throw (form env)
  "Transfer all result values to the nearest active catch with the evaluated tag."
  (throw (eval-in-environment (second form) env) (eval-in-environment (third form) env)))

(define-evaluator unwind-protect (form env)
  "Run the cleanup forms on both normal and nonlocal exits from the protected form."
  (unwind-protect (eval-in-environment (second form) env)
    (eval-body (cddr form) env)))

;;; ---- macros

(defun extract-environment-parameter (lambda-list)
  "Return the macro lambda list without &ENVIRONMENT and the removed parameter name."
  (let ((items '()) (env nil))
    (do () (nil)
      (cond ((atom lambda-list) (return (values (append (nreverse items) lambda-list) env)))
            ((eq (car lambda-list) '&environment)
             (setq env (second lambda-list) lambda-list (cddr lambda-list)))
            (t (push (pop lambda-list) items))))))

(defun macro-lambda-expression (name lambda-list body)
  "Build a named expander lambda that destructures a macro call and binds its environment."
  ;; (named-lambda name (form env) ...) destructuring FORM by the macro lambda list
  (multiple-value-bind (lambda-list env-var) (extract-environment-parameter lambda-list)
    (let ((whole nil) (form (gensym "FORM")) (env (gensym "ENV")))
      (when (and (consp lambda-list) (eq (car lambda-list) '&whole))
        (setq whole (second lambda-list) lambda-list (cddr lambda-list)))
      (multiple-value-bind (decls forms) (body-parts body t)
        `(named-lambda ,name (,form ,env)
           (declare (ignorable ,env))
           (let* (,@(when whole `((,whole ,form))) ,@(when env-var `((,env-var ,env))))
             (destructuring-bind ,lambda-list (cdr ,form)
               ,@decls
               (block ,name ,@forms))))))))

(defun make-macro-expander (name lambda-list body env)
  "Create a macro expander closed over the interpreter environment ENV."
  (eval-in-environment `(function ,(macro-lambda-expression name lambda-list body)) env))

;;; ---- the defining macros for evaluated code (compiled code has the compiler's own)

(defun body-documentation (body)
  "The documentation string among the declarations BODY begins with, or NIL."
  (do ((tail body (cdr tail))) ((null (cdr tail)) nil)
    (let ((form (car tail)))
      (cond ((stringp form) (return form))
            ((not (and (consp form) (eq (car form) 'declare))) (return nil))))))

(define-target-macro defmacro (name lambda-list &body body)
  "Install a target macro expander at compile time, load time and evaluation time."
  `(progn (eval-when (:compile-toplevel :load-toplevel :execute)
            (set-macro-function ',name (function ,(macro-lambda-expression name lambda-list body))))
          (set-definition-documentation ',name 'function ,(body-documentation body))
          ',name))

(define-target-macro defun (name lambda-list &body body)
  "Install a named closure as the global function definition and return its name."
  (multiple-value-bind (decls forms) (body-parts body t)
    ;; not a SETF form, whose bindings would close the function over an environment (DISASSEMBLE)
    `(progn (funcall (function (setf fdefinition))
                     (function (named-lambda ,name ,lambda-list ,@decls ,@forms))
                     ',name)
            (set-definition-documentation ',name 'function ,(body-documentation body))
            ',name)))

(define-target-macro named-lambda (name lambda-list &body body)
  "Wrap a named lambda expression in FUNCTION, retaining its implicit block name."
  `(function (named-lambda ,name ,lambda-list ,@body)))

(define-target-macro lambda (lambda-list &body body)
  "Treat a lambda expression in value position as a function literal."
  `(function (lambda ,lambda-list ,@body)))

(define-target-macro defvar (name &optional (value nil value-p) documentation)
  "Proclaim NAME special and evaluate the supplied initializer only if NAME is unbound."
  `(progn (proclaim-special ',name)
          ,@(when value-p `((unless (boundp ',name) (set ',name ,value))))
          ,@(when documentation `((note-documentation ',name 'variable ,documentation)))
          ',name))

(define-target-macro defparameter (name value &optional documentation)
  "Proclaim NAME special and assign the evaluated VALUE even if NAME was already bound."
  `(progn (proclaim-special ',name) (set ',name ,value)
          ,@(when documentation `((note-documentation ',name 'variable ,documentation)))
          ',name))

(define-target-macro defconstant (name value &optional documentation)
  "Initialize the global value cell and mark NAME as a constant."
  ;; NIL is a list cell with no symbol's slots to write: storing through it would stop the kernel
  (when (or (not (symbolp name)) (member name '(nil t)))
    (error 'simple-program-error :format-control "~S cannot be defined as a constant." :format-arguments (list name)))
  `(progn (%symbol-set ',name 0 ,value) (proclaim-constant ',name)
          ,@(when documentation `((note-documentation ',name 'variable ,documentation)))
          ',name))

(define-target-macro define-symbol-macro (name expansion)
  "Record the unevaluated expansion for global references to NAME."
  `(progn (setf (get ',name '%symbol-macro) (list ',expansion)) ',name))

(define-target-macro declaim (&rest specs)
  "Apply each declaration specifier as a global proclamation."
  `(progn ,@(mapcar (lambda (s) `(proclaim ',s)) specs) nil))

(define-target-macro in-package (name)
  "Select the existing package designated by the literal NAME for subsequent input."
  `(setq *package* (find-package-or-die ,(string name))))

(defun find-package-or-die (name)
  "Resolve a package designator or signal an error if it names no package."
  (or (find-package name) (error 'simple-package-error :package name :format-control "No package named ~S."
                                                       :format-arguments (list name))))

(defun proper-list? (x)
  "Test whether a finite CDR chain ends in NIL rather than a dotted tail."
  (do ((x x (cdr x))) ((atom x) (null x))))

(defun proclaim (spec)
  "Validate global declarations and record special variables, function inlining policy and the qualities SAFETY and SPEED."
  ;; a declaration specifier is a proper list headed by a symbol (or a type specifier)
  (unless (and (consp spec) (proper-list? spec)
               (or (not (member (car spec) '(type ftype))) (consp (cdr spec))))
    (error 'type-error :datum spec :expected-type '(cons t list)))
  (case (first spec)
    (special (dolist (name (rest spec)) (proclaim-special name)))
    (optimize (setq *safety* (or (declared-quality 'safety (list spec)) *safety*)
                    *speed* (or (declared-quality 'speed (list spec)) *speed*)))
    ((inline notinline)
     (dolist (name (rest spec)) (setf (get (function-name-symbol name) 'inline-policy) (first spec)))))
  nil)

;;; The bodies of functions declaimed INLINE (D202), for the files compiled after theirs is loaded.  The compiler makes
;;; and reads them (clc-convert.lisp SAVED-BODY).

(defun note-inline-body (function name body)
  "Keep BODY, the compiler's record of FUNCTION, which was just installed as NAME's definition.  Return FUNCTION."
  (setf (get name 'inline-body) (cons function body))
  function)

(defun loaded-inline-body (name)
  "The body kept for NAME if the function it belongs to is still NAME's: not redefined, undefined or advised.  Else NIL."
  (let ((saved (get name 'inline-body)))
    (and saved (eq (car saved) (%symbol-ref name 1)) (cdr saved))))

;;; ---- COMPILE

(defvar *definition-checker* nil
  "The compiler, when it is loaded: a function of a lambda expression that signals the WARNINGs compiling it would, and
returns whether there were any and whether any was more than a STYLE-WARNING.")

(defun compile (name &optional definition)
  "Resolve or create a function, install a named definition, and return the name or function, and whether the definition
gave warnings and whether any was more than a STYLE-WARNING."
  (let ((function (cond ((null definition)
                         (if (and (symbolp name) (macro-function name)) (macro-function name) (fdefinition name)))
                        ((functionp definition) definition)
                        (t (eval-in-environment (list 'function definition) nil)))))
    (when (and name definition)
      (if (and (symbolp name) (macro-function name))
          (setf (macro-function name) function)
          (setf (fdefinition name) function)))
    (multiple-value-bind (warnings? failure?)
        (let ((source (and *definition-checker*
                           (if (consp definition)
                               definition
                               (let ((source (function-source function)))
                                 (and source (null (interpreted/env source))
                                      `(lambda ,(interpreted/lambda-list source) ,@(interpreted/declarations source)
                                         ,@(interpreted/forms source))))))))
          (if source (funcall *definition-checker* source) (values nil nil)))
      (values (or name function) warnings? failure?))))

(defun compiled-function-p (x)
  "Treat every function object as compiled, including closures produced by the interpreter."
  (functionp x))

(defun expand-once-in-environment (form env)
  "Request a single macro expansion in ENV and return the expansion and success flag."
  (macroexpand-1 form env))

(defconstant lambda-list-keywords
  '(&optional &rest &body &key &allow-other-keys &aux &whole &environment)
  "Markers recognized when separating parameter groups in Lisp lambda lists.")
