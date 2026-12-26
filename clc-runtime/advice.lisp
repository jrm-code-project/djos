;;; -*- mode: lisp; -*-
;;; Named call advice (D131). Publish whole closures: callers never acquire the registry lock.
(in-package "DJOS-SYSTEM")

(defstruct (advised (:conc-name advised/) (:predicate advised?)
                    (:constructor make-advised (name symbol gf target hooks wrapper)) (:copier nil))
  "One installed chain. TARGET is the ordinary definition or GF's unwrapped discriminator.
HOOKS are (kind id function) triples in registration order, never modified after publication."
  (name nil :read-only t) (symbol nil :read-only t) (gf nil :read-only t)
  (target nil :read-only t) (hooks nil :read-only t) (wrapper nil :read-only t))

(defvar *advised-functions* nil
  "Current chains, indexed by function-cell symbol and, for generic functions, by object identity.")
(defvar *advice-lock* (make-mutex :name "Function advice")
  "Serialize changes to registrations, definitions and discriminating functions, not calls.")
(defvar *managing-advice* nil
  "Bypass advice while manipulating the registry itself, including on the mutex and list helpers.")

(defun call-with-advice-lock (thunk)
  "Run registry bookkeeping without calling user advice, even if a helper itself is advised."
  (let ((*managing-advice* t))
    (call-with-mutex *advice-lock* thunk)))

(defun advice-core (target entries exits)
  "Build a list-argument dispatcher. Without exits the final APPLY must replace this frame
even for recursive calls through a generic function's discriminator (D46)."
  ;; Use only open-coded operations for traversal and value capture: LIST, ENDP,
  ;; APPLY and VALUES-LIST can themselves have advice.
  (flet ((enter (args)
           (let visit ((hooks entries))
             (when hooks
               (funcall (car hooks) args)
               (visit (cdr hooks))))))
    (if exits
        (lambda (args)
          (enter args)
          (let ((results (multiple-value-call (lambda (&rest values) values) (%apply target args))))
            (let visit ((hooks exits))
              (when hooks
                (funcall (car hooks) args results)
                (visit (cdr hooks))))
            (%values-list results)))
        (lambda (args)
          (enter args)
          (%apply target args)))))

(defun advice-layer (hook inner)
  "Wrap INNER with HOOK. NEXT takes an optional replacement argument list, including NIL.
Neither forwarding call retains a frame when HOOK itself tail-calls NEXT."
  (lambda (args)
    (funcall hook
             (lambda (&optional (replacement args))
               (unless (eq replacement args)
                 (let ((*managing-advice* t))
                   (unless (list-length replacement)
                     (error "NEXT requires a finite argument list."))))
               (funcall inner replacement))
             args)))

(defun advice-wrapper (target hooks)
  "Compose a snapshot with newest around advice outermost and reverse-order exits."
  (flet ((functions-of (kind)
           "The functions of the hooks of KIND, in the order of HOOKS; TRACE's hook is an around hook."
           (mapcar #'third (remove-if-not (lambda (hook)
                                            (eq kind (if (member (first hook) '(:entry :exit)) (first hook) :around)))
                                          hooks))))
    (let ((chain (fold-left (lambda (inner hook) (advice-layer hook inner))
                            (advice-core target (functions-of :entry) (reverse (functions-of :exit)))
                            (functions-of :around))))
      (lambda (&rest args)
        (if *managing-advice* (%apply target args) (funcall chain args))))))

(defun publish-advice (previous name symbol gf target hooks)
  "Replace PREVIOUS under the registry lock. Build the new chain before touching either
function cell, and restore a detached generic function's current discriminator."
  (let* ((owner (and gf (find gf *advised-functions* :key #'advised/gf)))
         (wrapper (if hooks (advice-wrapper target hooks) target))
         (state (and hooks (make-advised name symbol gf target hooks wrapper)))
         (others (remove previous *advised-functions*)))
    (when (and owner (not (eq owner previous)))
      (error "Generic function already advised as ~S." (advised/name owner)))
    (when (and previous (advised/gf previous) (not (eq gf (advised/gf previous))))
      (setf (%object-ref (advised/gf previous) 2) (advised/target previous)))
    (when gf (setf (%object-ref gf 2) wrapper))
    (publish-definition symbol (or gf wrapper) nil)
    (setq *advised-functions* (if state (cons state others) others))))

(defun install-advised-dispatch (instance function)
  "Refresh an advised discriminator after a method or class change without wrapping the GF."
  (call-with-advice-lock
   (lambda ()
     (let ((old (find instance *advised-functions* :key #'advised/gf)))
       (if old
           (publish-advice old (advised/name old) (advised/symbol old) instance
                           function (advised/hooks old))
           (setf (%object-ref instance 2) function))))))

(defun install-definition (symbol function macro)
  "Replace the bootstrap writer. Keep hooks on function replacement and discard them
when SYMBOL is unbound or becomes a macro. Return the definition, not its wrapper."
  (call-with-advice-lock
   (lambda ()
     (let ((old (find symbol *advised-functions* :key #'advised/symbol)))
       (cond ((not old) (publish-definition symbol function macro))
             ((or macro (not function))
              (when (advised/gf old) (setf (%object-ref (advised/gf old) 2) (advised/target old)))
              (setq *advised-functions* (remove old *advised-functions*))
              (publish-definition symbol function macro))
             ((eq function (or (advised/gf old) (advised/wrapper old))) function)
             (t (let ((gf (function-generic-function function)))
                  (publish-advice old (advised/name old) symbol gf
                                  (if gf (%object-ref gf 2) function) (advised/hooks old))))))))
  function)

(defun change-advice (name kind id function)
  "Install or replace one hook in order, or remove it for NIL FUNCTION. Return true on change.
The private :TRACE kind cannot collide with a user ID."
  (let ((symbol (function-name-symbol name)))
    (call-with-advice-lock
     (lambda ()
       (let* ((old (find symbol *advised-functions* :key #'advised/symbol))
              (hooks (and old (advised/hooks old)))
              (previous (find-if (lambda (h) (and (eq kind (first h)) (eq id (second h)))) hooks)))
         (when (or previous function)
           (when (or (special-operator-p symbol) (macro-function symbol)
                     (member symbol '(install-definition publish-definition install-advised-dispatch
                                      call-with-advice-lock)))
             (error "Cannot advise ~S." name))
           (let* ((gf (if old (advised/gf old) (function-generic-function (fdefinition name))))
                  (target (cond (old (advised/target old)) (gf (%object-ref gf 2))
                                (t (fdefinition name))))
                  (hook (list kind id function))
                  (updated (cond ((not function) (remove previous hooks))
                                 (previous (substitute hook previous hooks))
                                 (t (append hooks (list hook))))))
             (publish-advice old (if (consp name) (copy-list name) name) symbol gf target updated)
             t)))))))

(defun add-advice (name kind id function)
  "Attach FUNCTION to NAME under symbolic ID, replacing an existing ID of the same KIND
in place. :ENTRY receives arguments, :EXIT arguments and normal results, :AROUND NEXT
and arguments. Lists are read-only. Return ID. Only runtime-dispatched calls are affected."
  (unless (and (member kind '(:entry :exit :around)) (symbolp id) (functionp function))
    (error "Invalid advice registration for ~S: ~S ~S ~S." name kind id function))
  (change-advice name kind id function)
  id)

(defun remove-advice (name kind id)
  "Remove NAME's hook of KIND and symbolic ID. Return NIL if absent, T if removed.
Removing the last hook restores the latest definition, not the original at registration."
  (unless (and (member kind '(:entry :exit :around)) (symbolp id))
    (error "Invalid advice key: ~S ~S." kind id))
  (change-advice name kind id nil))

(defun list-advice (name)
  "Return fresh (kind id function) lists in registration order for NAME, excluding TRACE."
  (let ((symbol (function-name-symbol name)))
    (call-with-advice-lock
     (lambda ()
       (let ((state (find symbol *advised-functions* :key #'advised/symbol)))
         (when state (mapcar #'copy-list (remove :trace (advised/hooks state) :key #'first))))))))

(defvar *trace-depth* 0
  "Dynamic nesting level used to indent calls and returns on *TRACE-OUTPUT*.")

(defun traced-names ()
  "List names with a private TRACE registration, independent of all user hooks."
  (call-with-advice-lock
   (lambda ()
     (mapcar #'advised/name
             (remove-if-not (lambda (state) (assoc :trace (advised/hooks state))) *advised-functions*)))))

(defun trace-functions (names)
  "Trace calls and normal returns using a private around hook and return all traced names."
  (dolist (name names)
    (let ((label name))
      (change-advice
       name :trace nil
       (lambda (next args)
         (let ((*trace-depth* (+ *trace-depth* 1)))
           (format *trace-output* "~&~V@T~D: ~S~%" (* 2 (- *trace-depth* 1)) *trace-depth* (cons label args))
           (let ((results (multiple-value-list (funcall next))))
             (format *trace-output* "~&~V@T~D: ~S returned~{ ~S~}~%"
                     (* 2 (- *trace-depth* 1)) *trace-depth* label results)
             (values-list results)))))))
  (traced-names))

(defun untrace-functions (names)
  "Remove only the private TRACE registrations on NAMES, or all of them for NIL."
  (dolist (name (or names (traced-names))) (change-advice name :trace nil nil))
  t)

(import '(add-advice remove-advice list-advice) "COMMON-LISP-USER")
