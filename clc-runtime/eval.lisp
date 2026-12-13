;;; -*- mode: lisp; -*-
;;; EVAL and COMPILE on the target: an evaluator over lexical environments.  Functions it makes are
;;; ordinary closures (compiled code calls them like any other), special bindings go through
;;; PROGV, non-local exits through CATCH and THROW.  The environment object is also what macro
;;; expanders get as &ENVIRONMENT, so MACROEXPAND sees local macros and symbol macros.

(in-package "DJOS-SYSTEM")

;;; ---- lexical environments

(defstruct (%env (:constructor %make-env (vars funs blocks tags)) (:copier nil) (:predicate %env-p))
  vars     ; alist: name -> (value) | :special | (:symbol-macro . expansion)
  funs     ; alist: name -> function | (:macro . expander)
  blocks   ; alist: name -> catch tag
  tags)    ; alist: go tag -> (catch tag . forms after the go tag)

(defun %env-extend (env &key vars funs blocks tags)
  (if env
      (%make-env (append vars (%env-vars env)) (append funs (%env-funs env))
                 (append blocks (%env-blocks env)) (append tags (%env-tags env)))
      (%make-env vars funs blocks tags)))

(defun %env-var (env name) (and env (assoc name (%env-vars env) :test #'eq)))
(defun %env-fun (env name) (and env (assoc name (%env-funs env) :test #'equal)))

;;; A lexical environment that is a list is the compiler's (CLC running on the target, D42): the
;;; runtime's macros get it as &ENVIRONMENT when CLC expands them, and look things up in it through
;;; these functions, which the compiler sets when it is loaded.
(defvar %*foreign-environment-macro* nil
  "(lambda (environment symbol)): the macro expander of SYMBOL in a compiler environment, :SHADOWED
for a local function, NIL to use the global definition.")
(defvar %*foreign-environment-symbol-macro* nil
  "(lambda (environment symbol)): (expansion) for a symbol macro, :SHADOWED for a variable, NIL to
use the global definition.")

(defun %environment-macro (environment symbol)
  ;; a local macro's expander, :SHADOWED for a local function, NIL when not local
  (if (listp environment)
      (and %*foreign-environment-macro* (funcall %*foreign-environment-macro* environment symbol))
      (let ((entry (%env-fun environment symbol)))
        (cond ((null entry) nil)
              ((and (consp (cdr entry)) (eq (cadr entry) :macro)) (cddr entry))
              (t :shadowed)))))

(defun %symbol-macro-expansion (symbol environment)
  ;; (expansion) for a symbol macro, else NIL
  (if (and environment (listp environment))
      (let ((local (and %*foreign-environment-symbol-macro*
                        (funcall %*foreign-environment-symbol-macro* environment symbol))))
        (cond ((eq local :shadowed) nil)
              (local local)
              (t (get symbol '%symbol-macro))))
      (let ((entry (%env-var environment symbol)))
        (cond ((null entry) (get symbol '%symbol-macro))
              ((and (consp (cdr entry)) (eq (cadr entry) :symbol-macro)) (list (cddr entry)))
              (t nil)))))

(defun %globally-special-p (symbol) (logtest (%symbol-flags symbol) 2))
(defun %constant-symbol-p (symbol) (logtest (%symbol-flags symbol) 4))

;;; ---- declarations and bodies

(defun %declared-specials (decls)
  (let ((names '()))
    (dolist (d decls names)
      (dolist (spec (cdr d))
        (when (and (consp spec) (eq (car spec) 'special))
          (setq names (append (cdr spec) names)))))))

(defun %body-parts (body &optional doc-allowed)
  ;; (values declarations forms)
  (let ((decls '()))
    (do () (nil)
      (cond ((and (consp (first body)) (eq (car (first body)) 'declare)) (push (pop body) decls))
            ((and doc-allowed (stringp (first body)) (rest body)) (pop body) (setq doc-allowed nil))
            (t (return (values (nreverse decls) body)))))))

(defun %special-binding-p (name specials)
  (or (member name specials) (%globally-special-p name)))

(defun %free-special-env (env specials bound)
  ;; references to names declared special (and not bound here) are dynamic in the body
  (let ((free (remove-if (lambda (n) (member n bound)) specials)))
    (if free (%env-extend env :vars (mapcar (lambda (n) (cons n :special)) free)) env)))

;;; ---- the evaluator

(defun eval (form) (%eval form nil))

(defun %eval-body (forms env)
  ;; the last form is evaluated as a tail call, so interpreted code keeps its tail calls (D46)
  (cond ((null forms) nil)
        ((null (cdr forms)) (%eval (car forms) env))
        (t (%eval (car forms) env) (%eval-body (cdr forms) env))))

(defun %eval (form env)
  (cond ((symbolp form) (%eval-symbol form env))
        ((atom form) form)
        ((symbolp (car form)) (%eval-compound form env))
        ((and (consp (car form)) (eq (caar form) 'lambda))
         (apply (%make-function (car form) env nil) (%eval-arguments (cdr form) env)))
        (t (error 'simple-program-error :format-control "Illegal function call: ~S" :format-arguments (list form)))))

(defun %eval-symbol (symbol env)
  (cond ((or (null symbol) (eq symbol t) (keywordp symbol)) symbol)
        (t (let ((entry (%env-var env symbol)))
             (cond ((null entry)
                    (let ((expansion (get symbol '%symbol-macro)))
                      (if expansion (%eval (car expansion) env) (symbol-value symbol))))
                   ((eq (cdr entry) :special) (symbol-value symbol))
                   ((eq (cadr entry) :symbol-macro) (%eval (cddr entry) env))
                   (t (cadr entry)))))))

(defun %eval-arguments (forms env)
  (let ((values '()))
    (dolist (f forms (nreverse values)) (push (%eval f env) values))))

(defun %eval-compound (form env)
  (let* ((head (car form))
         (handler (get head '%special-form)))
    (cond (handler (funcall handler form env))
          (t (let ((local (%env-fun env head)))
               (cond ((and local (consp (cdr local)) (eq (cadr local) :macro))
                      (%eval (funcall *macroexpand-hook* (cddr local) form env) env))
                     (local (apply (cdr local) (%eval-arguments (cdr form) env)))
                     ((macro-function head)
                      (%eval (funcall *macroexpand-hook* (macro-function head) form env) env))
                     (t (let ((function (fdefinition head)))
                          (apply function (%eval-arguments (cdr form) env))))))))))

(defmacro %define-evaluator (name (form env) &body body)
  `(setf (get ',name '%special-form)
         (named-lambda ,(%symbolicate "EVAL-" name) (,form ,env)
           (declare (ignorable ,env))
           ,@body)))

;;; ---- simple special forms

(%define-evaluator quote (form env) (second form))

(%define-evaluator if (form env)
  (if (%eval (second form) env) (%eval (third form) env) (%eval (fourth form) env)))

(%define-evaluator progn (form env) (%eval-body (cdr form) env))

(%define-evaluator the (form env) (%eval (third form) env))

(%define-evaluator eval-when (form env)
  (if (or (member :execute (second form)) (member 'eval (second form)))
      (%eval-body (cddr form) env)
      nil))

(%define-evaluator load-time-value (form env) (%eval (second form) nil))

(%define-evaluator locally (form env)
  (multiple-value-bind (decls body) (%body-parts (cdr form))
    (%eval-body body (%free-special-env env (%declared-specials decls) '()))))

(%define-evaluator setq (form env)
  (let ((pairs (cdr form)) (value nil))
    (when (oddp (length pairs)) (error "Odd number of arguments to SETQ: ~S" form))
    (do () ((null pairs) value)
      (setq value (%eval-assign (first pairs) (second pairs) env))
      (setq pairs (cddr pairs)))))

(defun %eval-assign (symbol value-form env)
  (unless (symbolp symbol) (error "~S is not a variable." symbol))
  (let ((entry (%env-var env symbol)))
    (cond ((and entry (consp (cdr entry)) (eq (cadr entry) :symbol-macro))
           (%eval `(setf ,(cddr entry) ,value-form) env))
          ((and (null entry) (get symbol '%symbol-macro))
           (%eval `(setf ,(car (get symbol '%symbol-macro)) ,value-form) env))
          ((or (null entry) (eq (cdr entry) :special))
           (when (%constant-symbol-p symbol) (error "~S is a constant." symbol))
           (set symbol (%eval value-form env)))
          (t (let ((value (%eval value-form env))) (rplaca (cdr entry) value) value)))))

(%define-evaluator multiple-value-call (form env)
  (let ((function (%function-designator (%eval (second form) env)))
        (arguments '()))
    (dolist (f (cddr form))
      (setq arguments (append arguments (multiple-value-list (%eval f env)))))
    (apply function arguments)))

(%define-evaluator multiple-value-prog1 (form env)
  (multiple-value-prog1 (%eval (second form) env)
    (%eval-body (cddr form) env)))

(%define-evaluator multiple-value-bind (form env)
  (destructuring-bind (vars values-form &body body) (cdr form)
    (let ((values (multiple-value-list (%eval values-form env))))
      (%eval-let (mapcar (lambda (v) (list v (list 'quote (pop values)))) vars) body env nil))))

(%define-evaluator funcall (form env)
  (unless (cdr form)
    (error 'simple-program-error :format-control "FUNCALL needs a function." :format-arguments '()))
  (apply (%function-designator (%eval (second form) env)) (%eval-arguments (cddr form) env)))

(%define-evaluator values (form env)
  (values-list (%eval-arguments (cdr form) env)))

(defun %function-designator (f)
  (if (functionp f) f (fdefinition f)))

;;; ---- bindings

(defun %eval-let (bindings body env sequential)
  (multiple-value-bind (decls forms) (%body-parts body)
    (let* ((specials (%declared-specials decls))
           (names (mapcar (lambda (b) (if (consp b) (car b) b)) bindings)))
      (if sequential
          (%bind-sequentially bindings forms env specials names)
          (let ((lexical '()) (special-names '()) (special-values '()))
            (dolist (b bindings)
              (let ((name (if (consp b) (car b) b))
                    (value (if (and (consp b) (cdr b)) (%eval (second b) env) nil)))
                (if (%special-binding-p name specials)
                    (progn (push name special-names) (push value special-values)
                           (push (cons name :special) lexical))
                    (push (list name value) lexical))))
            (let ((inner (%free-special-env (%env-extend env :vars lexical) specials names)))
              (if special-names
                  (progv special-names special-values (%eval-body forms inner))
                  (%eval-body forms inner))))))))

(defun %bind-sequentially (bindings forms env specials names)
  (if (null bindings)
      (%eval-body forms (%free-special-env env specials names))
      (let* ((b (car bindings))
             (name (if (consp b) (car b) b))
             (value (if (and (consp b) (cdr b)) (%eval (second b) env) nil)))
        (if (%special-binding-p name specials)
            (progv (list name) (list value)
              (%bind-sequentially (cdr bindings) forms (%env-extend env :vars (list (cons name :special)))
                                  specials names))
            (%bind-sequentially (cdr bindings) forms (%env-extend env :vars (list (list name value)))
                                specials names)))))

(defun %named-let-form (form)
  "The plain form of a named LET, (LET NAME ((VAR INIT) ...) . BODY): as CLC's NAMED-LET-FORM."
  (destructuring-bind (name bindings &rest body) (rest form)
    (let ((vars (mapcar (lambda (b) (if (consp b) (first b) b)) bindings))
          (inits (mapcar (lambda (b) (if (consp b) (second b) nil)) bindings)))
      `((lambda ,vars (labels ((,name ,vars ,@body)) (,name ,@vars))) ,@inits))))

(%define-evaluator let (form env)
  (if (and (second form) (symbolp (second form)))
      (%eval (%named-let-form form) env)
      (%eval-let (second form) (cddr form) env nil)))
(%define-evaluator let* (form env) (%eval-let (second form) (cddr form) env t))

(%define-evaluator %lap (form env)
  (error "~S is for compiled code only (D94): ~S" '%lap (progn env form)))

(%define-evaluator progv (form env)
  (progv (%eval (second form) env) (%eval (third form) env)
    (%eval-body (cdddr form) env)))

;;; ---- functions

(defun %make-function (lambda-expression env name)
  ;; (lambda lambda-list . body) as a closure over ENV; NAME, when given, also names a block
  (let* ((lambda-list (second lambda-expression))
         (body (cddr lambda-expression)))
    (multiple-value-bind (decls forms) (%body-parts body t)
      (let ((specials (%declared-specials decls))
            (forms (if name `((block ,(if (consp name) (second name) name) ,@forms)) forms)))
        (%check-lambda-list lambda-list)
        (lambda (&rest arguments)
          (%bind-lambda-list lambda-list arguments env specials forms))))))

(defun %check-lambda-list (lambda-list)
  (unless (listp lambda-list) (error "Malformed lambda list ~S." lambda-list)))

(defun %bind-variable (name value env specials k)
  ;; calls K with ENV extended by NAME, bound dynamically if special
  (if (%special-binding-p name specials)
      (progv (list name) (list value) (funcall k (%env-extend env :vars (list (cons name :special)))))
      (funcall k (%env-extend env :vars (list (list name value))))))

(defun %bind-lambda-list (lambda-list arguments env specials forms)
  (let ((names (%lambda-list-names lambda-list)))
    (labels ((finish (env) (%eval-body forms (%free-special-env env specials names)))
             (required (ll args env)
               (cond ((or (null ll) (member (car ll) lambda-list-keywords))
                      (optional ll args env))
                     ((null args) (error 'simple-program-error :format-control "Too few arguments: ~S needs more than ~D."
                                                                :format-arguments (list lambda-list (length arguments))))
                     (t (%bind-variable (car ll) (car args) env specials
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
                     (%bind-variable name (if present (car args) (%eval init env)) env specials
                                     (lambda (env)
                                       (if supplied
                                           (%bind-variable supplied present env specials
                                                           (lambda (env) (optional-items (cdr ll) (cdr args) env)))
                                           (optional-items (cdr ll) (cdr args) env)))))))
             (rest-part (ll args env)
               (if (member (car ll) '(&rest &body))
                   (%bind-variable (second ll) args env specials (lambda (env) (keys (cddr ll) args env t)))
                   (keys ll args env nil)))
             (keys (ll args env rest-p)
               (cond ((eq (car ll) '&key)
                      (when (oddp (length args))
                        (error 'simple-program-error :format-control "Odd number of keyword arguments: ~S"
                                                     :format-arguments (list args)))
                      (let* ((after (member-if (lambda (x) (member x lambda-list-keywords)) (cdr ll)))
                             (specs (ldiff (cdr ll) after)))
                        (unless (or (eq (car after) '&allow-other-keys) (getf args :allow-other-keys))
                          (%check-keywords args specs))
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
                          (cell (%key-cell args keyword)))
                     (%bind-variable name (if cell (cadr cell) (%eval init env)) env specials
                                     (lambda (env)
                                       (if supplied
                                           (%bind-variable supplied (not (null cell)) env specials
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
                     (%bind-variable (if (consp item) (first item) item)
                                     (if (consp item) (%eval (second item) env) nil)
                                     env specials (lambda (env) (aux-items (cdr ll) env)))))))
      (required lambda-list arguments env))))

(defun %check-keywords (args specs)
  (let ((allowed (mapcar (lambda (item)
                           (let ((spec (if (consp item) (first item) item)))
                             (if (consp spec) (first spec) (intern (symbol-name spec) "KEYWORD"))))
                         specs)))
    (do ((tail args (cddr tail))) ((null tail))
      (unless (or (member (car tail) allowed) (eq (car tail) :allow-other-keys))
        (error 'simple-program-error :format-control "Unknown keyword argument ~S; expected one of ~S."
                                     :format-arguments (list (car tail) allowed))))))

(defun %lambda-list-names (lambda-list)
  (let ((names '()))
    (dolist (item lambda-list names)
      (unless (member item lambda-list-keywords)
        (let ((spec (if (consp item) (first item) item)))
          (push (if (consp spec) (second spec) spec) names)
          (when (and (consp item) (third item)) (push (third item) names)))))))

(%define-evaluator function (form env)
  (let ((name (second form)))
    (cond ((and (consp name) (eq (car name) 'lambda)) (%make-function name env nil))
          ((and (consp name) (eq (car name) 'named-lambda))
           (%make-function (cons 'lambda (cddr name)) env (second name)))
          (t (let ((local (%env-fun env name)))
               (cond ((and local (consp (cdr local)) (eq (cadr local) :macro))
                      (error "~S names a local macro." name))
                     (local (cdr local))
                     ((and (symbolp name) (macro-function name)) (error "~S names a macro." name))
                     ((and (symbolp name) (special-operator-p name)) (error "~S names a special operator." name))
                     (t (fdefinition name))))))))

(%define-evaluator lambda (form env) (%make-function form env nil))

(%define-evaluator named-lambda (form env) (%make-function (cons 'lambda (cddr form)) env (second form)))

(%define-evaluator flet (form env)
  (let ((functions (mapcar (lambda (d) (cons (first d) (%make-function (cons 'lambda (cdr d)) env (first d))))
                           (second form))))
    (multiple-value-bind (decls body) (%body-parts (cddr form))
      (%eval-body body (%free-special-env (%env-extend env :funs functions) (%declared-specials decls) '())))))

(%define-evaluator labels (form env)
  ;; the functions see each other: their environment is the one they are added to
  (let* ((cells (mapcar (lambda (d) (cons (first d) nil)) (second form)))
         (inner (%env-extend env :funs cells)))
    (mapc (lambda (d cell) (rplacd cell (%make-function (cons 'lambda (cdr d)) inner (first d))))
          (second form) cells)
    (multiple-value-bind (decls body) (%body-parts (cddr form))
      (%eval-body body (%free-special-env inner (%declared-specials decls) '())))))

(%define-evaluator macrolet (form env)
  (let ((macros (mapcar (lambda (d)
                          (cons (first d) (cons :macro (%make-macro-expander (first d) (second d) (cddr d) env))))
                        (second form))))
    (multiple-value-bind (decls body) (%body-parts (cddr form))
      (%eval-body body (%free-special-env (%env-extend env :funs macros) (%declared-specials decls) '())))))

(%define-evaluator symbol-macrolet (form env)
  (let ((macros (mapcar (lambda (d) (cons (first d) (cons :symbol-macro (second d)))) (second form))))
    (multiple-value-bind (decls body) (%body-parts (cddr form))
      ;; a special variable or a constant cannot be a symbol macro (CLHS SYMBOL-MACROLET)
      (dolist (m macros)
        (let ((name (car m)))
          (when (or (not (symbolp name)) (constantp name) (%globally-special-p name)
                    (member name (%declared-specials decls)))
            (error 'simple-program-error :format-control "~S cannot be a symbol macro." :format-arguments (list name)))))
      (%eval-body body (%free-special-env (%env-extend env :vars macros) (%declared-specials decls) '())))))

;;; ---- control

(%define-evaluator block (form env)
  ;; a block nothing in its body can leave needs no catch, and its last form stays a tail call (D46)
  (let* ((tag (list (second form)))
         (inner (%env-extend env :blocks (list (cons (second form) tag)))))
    (if (%block-exit-possible-p (second form) (cddr form) env)
        (catch tag (%eval-body (cddr form) inner))
        (%eval-body (cddr form) inner))))

(defun %block-exit-possible-p (name body env)
  "Whether BODY might leave the block NAME: it says RETURN-FROM NAME, or mentions NAME other than as
an operator (a macro may build the RETURN-FROM), quoted data included (a MACROLET's template), or, for
NIL, says RETURN or uses a macro that is not standard, which might expand into RETURN."
  (let ((seen 0))
    (labels ((walk (x)
               (when (consp x)
                 (when (> (setq seen (+ seen 1)) 100000) (return-from %block-exit-possible-p t))
                 (let ((head (car x)))
                   (cond ((and (eq head 'return-from) (consp (cdr x)) (eq (cadr x) name))
                          (return-from %block-exit-possible-p t))
                         ((and (null name) (eq head 'return)) (return-from %block-exit-possible-p t))
                         ((and (null name) (symbolp head) head
                               (or (eq head 'macrolet)
                                   (%env-fun env head)
                                   (and (macro-function head)
                                        (not (eq (symbol-package head) (find-package "COMMON-LISP"))))))
                          (return-from %block-exit-possible-p t))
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
               (cond ((eq x name) (return-from %block-exit-possible-p t))
                     ((consp x)
                      (when (> (setq seen (+ seen 1)) 100000) (return-from %block-exit-possible-p t))
                      (mentions (car x))
                      (mentions (cdr x)))))
             (walk-arguments (list)
               (do ((tail list (cdr tail))) ((atom tail))
                 (let ((x (car tail)))
                   (if (and name (eq x name))
                       (return-from %block-exit-possible-p t)
                       (walk x))))))
      (walk-arguments body)
      nil)))

(%define-evaluator return-from (form env)
  (let ((entry (and env (assoc (second form) (%env-blocks env) :test #'eq))))
    (unless entry (error 'simple-program-error :format-control "No block named ~S." :format-arguments (list (second form))))
    (throw (cdr entry) (%eval (third form) env))))

(%define-evaluator tagbody (form env)
  (let* ((id (list 'tagbody))
         (body (cdr form))
         (tags (mapcon (lambda (tail)
                         (when (or (symbolp (car tail)) (integerp (car tail)))
                           (list (cons (car tail) (cons id (cdr tail))))))
                       body))
         (inner (%env-extend env :tags tags)))
    (block run
      (do () (nil)
        (setq body (catch id
                     (dolist (f body)
                       (unless (or (symbolp f) (integerp f)) (%eval f inner)))
                     (return-from run nil)))))))

(%define-evaluator go (form env)
  (let ((entry (and env (assoc (second form) (%env-tags env) :test #'eql))))
    (unless entry (error 'simple-program-error :format-control "No tag ~S." :format-arguments (list (second form))))
    (throw (cadr entry) (cddr entry))))

(%define-evaluator catch (form env)
  (catch (%eval (second form) env) (%eval-body (cddr form) env)))

(%define-evaluator throw (form env)
  (throw (%eval (second form) env) (%eval (third form) env)))

(%define-evaluator unwind-protect (form env)
  (unwind-protect (%eval (second form) env)
    (%eval-body (cddr form) env)))

;;; ---- macros

(defun %split-environment-parameter (lambda-list)
  (let ((items '()) (env nil))
    (do () (nil)
      (cond ((atom lambda-list) (return (values (append (nreverse items) lambda-list) env)))
            ((eq (car lambda-list) '&environment)
             (setq env (second lambda-list) lambda-list (cddr lambda-list)))
            (t (push (pop lambda-list) items))))))

(defun %macro-lambda-expression (name lambda-list body)
  ;; (named-lambda name (form env) ...) destructuring FORM by the macro lambda list
  (multiple-value-bind (lambda-list env-var) (%split-environment-parameter lambda-list)
    (let ((whole nil) (form (gensym "FORM")) (env (gensym "ENV")))
      (when (and (consp lambda-list) (eq (car lambda-list) '&whole))
        (setq whole (second lambda-list) lambda-list (cddr lambda-list)))
      (multiple-value-bind (decls forms) (%body-parts body t)
        `(named-lambda ,name (,form ,env)
           (declare (ignorable ,env))
           (let* (,@(when whole `((,whole ,form))) ,@(when env-var `((,env-var ,env))))
             (destructuring-bind ,lambda-list (cdr ,form)
               ,@decls
               (block ,name ,@forms))))))))

(defun %make-macro-expander (name lambda-list body env)
  (%eval `(function ,(%macro-lambda-expression name lambda-list body)) env))

;;; ---- the defining macros for evaluated code (compiled code has the compiler's own)

(%define-target-macro defmacro (name lambda-list &body body)
  `(progn (eval-when (:compile-toplevel :load-toplevel :execute)
            (%set-macro-function ',name (function ,(%macro-lambda-expression name lambda-list body))))
          ',name))

(%define-target-macro defun (name lambda-list &body body)
  (multiple-value-bind (decls forms) (%body-parts body t)
    `(progn (setf (fdefinition ',name)
                  (function (named-lambda ,name ,lambda-list ,@decls ,@forms)))
            ',name)))

(%define-target-macro named-lambda (name lambda-list &body body)
  `(function (named-lambda ,name ,lambda-list ,@body)))

(%define-target-macro lambda (lambda-list &body body)
  `(function (lambda ,lambda-list ,@body)))

(%define-target-macro defvar (name &optional (value nil value-p) documentation)
  (declare (ignore documentation))
  `(progn (%proclaim-special ',name)
          ,@(when value-p `((unless (boundp ',name) (set ',name ,value))))
          ',name))

(%define-target-macro defparameter (name value &optional documentation)
  (declare (ignore documentation))
  `(progn (%proclaim-special ',name) (set ',name ,value) ',name))

(%define-target-macro defconstant (name value &optional documentation)
  (declare (ignore documentation))
  `(progn (%symbol-set ',name 0 ,value) (%proclaim-constant ',name) ',name))

(%define-target-macro define-symbol-macro (name expansion)
  `(progn (setf (get ',name '%symbol-macro) (list ',expansion)) ',name))

(%define-target-macro declaim (&rest specs)
  `(progn ,@(mapcar (lambda (s) `(proclaim ',s)) specs) nil))

(%define-target-macro in-package (name)
  `(setq *package* (%find-package-or-die ,(string name))))

(defun %find-package-or-die (name)
  (or (find-package name) (error 'simple-package-error :package name :format-control "No package named ~S."
                                                       :format-arguments (list name))))

(defun %proper-list-p (x)
  (do ((x x (cdr x))) ((atom x) (null x))))

(defun proclaim (spec)
  ;; a declaration specifier is a proper list headed by a symbol (or a type specifier)
  (unless (and (consp spec) (%proper-list-p spec)
               (or (not (member (car spec) '(type ftype))) (consp (cdr spec))))
    (error 'type-error :datum spec :expected-type '(cons t list)))
  (when (and (consp spec) (eq (car spec) 'special))
    (dolist (name (cdr spec)) (%proclaim-special name)))
  nil)

;;; ---- COMPILE

(defun compile (name &optional definition)
  (let ((function (cond ((null definition)
                         (if (and (symbolp name) (macro-function name)) (macro-function name) (fdefinition name)))
                        ((functionp definition) definition)
                        (t (%eval (list 'function definition) nil)))))
    (when (and name definition)
      (if (and (symbolp name) (macro-function name))
          (setf (macro-function name) function)
          (setf (fdefinition name) function)))
    (values (or name function) nil nil)))

(defun compiled-function-p (x) (functionp x))

(defun %macroexpand-1 (form env) (macroexpand-1 form env))

(defconstant lambda-list-keywords
  '(&optional &rest &body &key &allow-other-keys &aux &whole &environment))
