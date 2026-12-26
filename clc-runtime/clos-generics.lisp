;;; -*- mode: lisp; -*-
;;; CLOS: generic function definition, specializers and methods.
;;; Part of the CLOS runtime begun in clos.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- generic functions: definition

(defun required-count (lambda-list)
  "Count parameters before the first lambda-list keyword."
  (or (position-if (lambda (x) (member x lambda-list-keywords)) lambda-list) (length lambda-list)))

(defun find-generic-function (name)
  "Find NAME's generic function, including a traced one, or return NIL."
  (and (fboundp name) (function-generic-function (fdefinition name))))

(defun standard-generic-function? (gf)
  "Test whether GF's exact class is STANDARD-GENERIC-FUNCTION."
  (eq (%instance-class gf) (gethash 'standard-generic-function *classes*)))

(defun ensure-generic-function-definition (name &rest options &key (generic-function-class nil class-p) &allow-other-keys)
  "Create or update NAME's generic function, using the protocol for custom classes."
  ;; the generic function NAME, made or brought up to date: internally for a standard generic
  ;; function, else by ENSURE-GENERIC-FUNCTION-USING-CLASS
  (let* ((existing (find-generic-function name))
         (standard (gethash 'standard-generic-function *classes*))
         (class (cond (class-p (if (class? generic-function-class) generic-function-class (find-class generic-function-class)))
                      (existing (%instance-class existing))
                      (t standard))))
    (if (and (eq class standard) (or (null existing) (eq (%instance-class existing) standard)))
        (let ((gf (or existing
                      (progn
                        (when (and (symbolp name) (macro-function name)) (error "~S names a macro." name))
                        (let ((gf (new-generic-function standard)))
                          (setf (%gf-name gf) name)
                          (setf (fdefinition name) gf)
                          gf)))))
          (initialize-generic-function gf (null existing) (remove-key options :generic-function-class))
          gf)
        (apply #'ensure-generic-function-using-class existing name
               :generic-function-class class
               (remove-key options :generic-function-class)))))

(defun new-generic-function (class)
  "Allocate a funcallable generic function and evaluate its local slot defaults."
  (let ((gf (allocate-funcallable-instance class)))
    (dolist (s (%class-slots class) gf)
      (let ((location (%slotd-location s)))
        (when (and (integerp location) (%slotd-initfunction s))
          (setf (svref (%instance-slots gf) location) (funcall (%slotd-initfunction s))))))))

(defun initialize-generic-function (gf initializing options)
  "Apply generic function options, compute precedence positions and invalidate cached dispatch."
  ;; the initialization arguments of a generic function (AMOP 5.4.4), after the slots that take
  ;; them directly
  (flet ((given (key) (get-properties options (list key))))
    (when (given :name) (setf (%gf-name gf) (getf options :name)))
    (when (given :lambda-list) (setf (%gf-lambda-list gf) (getf options :lambda-list)))
    (when (given :documentation) (setf (%gf-documentation gf) (getf options :documentation)))
    (when (given :declarations) (setf (%gf-declarations gf) (getf options :declarations)))
    (when (given :method-class)
      (let ((mc (getf options :method-class)))
        (setf (%gf-method-class gf) (if (class? mc) mc (find-class mc)))))
    (when (null (%gf-method-class gf)) (setf (%gf-method-class gf) (gethash 'standard-method *classes*)))
    (let ((mc (getf options :method-combination)))
      (cond ((consp mc) (setf (%gf-method-combination gf) (lookup-method-combination mc)))
            ((and mc (given :method-combination)) (setf (%gf-method-combination gf) mc))
            ((or initializing (null (%gf-method-combination gf)))
             (setf (%gf-method-combination gf) (lookup-method-combination '(standard))))))
    (when (or (given :argument-precedence-order) (given :lambda-list) initializing)
      (let ((order (getf options :argument-precedence-order (%gf-argument-precedence-order gf))))
        (setf (%gf-argument-precedence-order gf) order)
        (setf (%gf-precedence gf)
              (and order (let ((required (subseq (%gf-lambda-list gf) 0 (required-count (%gf-lambda-list gf)))))
                           (mapcar (lambda (n) (position n required)) order)))))))
  ;; the order of the methods may change: cached effective methods are stale
  (setq *dispatch-epoch* (+ *dispatch-epoch* 1))
  (install-discriminating-function gf)
  gf)

(defun install-discriminating-function (gf)
  "Set GF's call target to its standard or protocol-computed discriminating function."
  (set-funcallable-instance-function
   gf (if (or (standard-generic-function? gf) (not *mop-ready*))
          (standard-discriminating-function gf)
          (compute-discriminating-function gf))))

(defun standard-discriminating-function (gf)
  "Return a function that dispatches its argument list through GF."
  (lambda (&rest arguments) (dispatch-generic-function gf arguments)))

(defun ensure-generic-function (name &rest options)
  "Validate NAME and options and ensure a generic function congruent with existing methods."
  ;; NAME must not name an ordinary function, a macro or a special operator (CLHS 7.7)
  (when (oddp (length options))
    (error 'simple-program-error :format-control "Odd number of keyword arguments: ~S." :format-arguments (list options)))
  (unless (or (symbolp name) (and (consp name) (eq (car name) 'setf) (consp (cdr name)) (symbolp (cadr name)) (null (cddr name))))
    (error 'type-error :datum name :expected-type '(or symbol (cons (eql setf) (cons symbol null)))))
  (when (and (symbolp name) (or (special-operator-p name) (macro-function name)))
    (error 'simple-error :format-control "~S names a macro or special operator." :format-arguments (list name)))
  (let ((existing (find-generic-function name))
        (lambda-list (getf options :lambda-list :none)))
    (when (and (fboundp name) (not existing))
      (error 'simple-error :format-control "~S names an ordinary function." :format-arguments (list name)))
    ;; a new lambda list must be congruent with the methods already there
    (when (and existing (listp lambda-list) (%gf-methods existing)
               (/= (required-count lambda-list) (required-count (%gf-lambda-list existing))))
      (error 'simple-error :format-control "~S is not congruent with the methods of ~S." :format-arguments (list lambda-list name)))
    (apply #'ensure-generic-function-definition name options)))

(defun resolve-generic-function (designator)
  "Resolve a generic function or its name without exposing its discriminating function."
  (cond ((gf-object? designator) designator)
        ((functionp designator) (error "~S is not a generic function." designator))
        (t (function-generic-function (fdefinition designator)))))

(defmacro defgeneric (name lambda-list &rest options)
  "Define a generic function and replace the methods supplied through its :METHOD options."
  (let ((methods '()) (combination nil) (documentation nil) (precedence nil) (others '()) (declarations '()))
    (dolist (option options)
      (case (car option)
        (:method (push `(defmethod ,name ,@(cdr option)) methods))
        (:argument-precedence-order (setq precedence (cdr option)))
        (:method-combination (setq combination (cdr option)))
        (:documentation (setq documentation (second option)))
        (declare (setq declarations (append declarations (cdr option))))
        ((:generic-function-class :method-class) (setq others (list* `',(second option) (car option) others)))))
    `(progn
       (check-defgeneric ',name ',lambda-list ',options)
       (ensure-generic-function-definition ',name :lambda-list ',lambda-list
                                        ,@(when combination `(:method-combination ',combination))
                                        ,@(when documentation `(:documentation ',documentation))
                                        ,@(when precedence `(:argument-precedence-order ',precedence))
                                        ,@(when declarations `(:declarations ',declarations))
                                        ,@(reverse others))
       (remove-defgeneric-methods ',name)
       ,@(mapcar (lambda (m) `(mark-defgeneric-method ,m)) (reverse methods))
       (fdefinition ',name))))

(defun check-defgeneric (name lambda-list options)
  "Check DEFGENERIC syntax, argument precedence and compatibility with existing definitions."
  ;; the errors CLHS DEFGENERIC names, signalled as PROGRAM-ERRORs
  (let ((seen '()) (required (subseq lambda-list 0 (position-if (lambda (x) (member x lambda-list-keywords))
                                                                       lambda-list))))
    (dolist (option options)
      (unless (and (consp option)
                   (member (car option) '(:argument-precedence-order declare :documentation :method-combination
                                          :generic-function-class :method-class :method)))
        (signal-program-error "DEFGENERIC ~S: unknown option ~S." name option))
      (unless (member (car option) '(:method declare))
        (when (member (car option) seen)
          (signal-program-error "DEFGENERIC ~S: the option ~S is given twice." name (car option)))
        (push (car option) seen))
      (when (eq (car option) :argument-precedence-order)
        (let ((order (cdr option)))
          (unless (and (= (length order) (length required))
                       (every (lambda (r) (= (count r order) 1)) required))
            (signal-program-error "DEFGENERIC ~S: ~S is not a permutation of ~S." name order required)))))
    ;; a generic function lambda list has no &AUX and no default values (CLHS 3.4.2)
    (let ((state :required))
      (dolist (item lambda-list)
        (cond ((eq item '&aux) (signal-program-error "DEFGENERIC ~S: &AUX in ~S." name lambda-list))
              ((member item lambda-list-keywords) (setq state item))
              ((and (consp item) (member state '(&optional &key)) (cdr item))
               (signal-program-error "DEFGENERIC ~S: a default value in ~S." name lambda-list))))))
  (when (and (symbolp name) (or (special-operator-p name) (macro-function name)))
    (signal-program-error "~S names a macro or special operator." name))
  (when (and (fboundp name) (not (function-generic-function (fdefinition name)))
             ;; the runtime's own placeholders before their DEFGENERIC
             (not (member (symbol-package (if (consp name) (second name) name))
                          (list (find-package "COMMON-LISP") (find-package "DJOS-SYSTEM")))))
    (signal-program-error "~S names an ordinary function." name))
  (let ((existing (find-generic-function name)))
    (when (and existing
               (some (lambda (m) (not (getf (%method-plist m) :from-defgeneric))) (%gf-methods existing))
               (not (equal (lambda-list-shape lambda-list) (lambda-list-shape (%gf-lambda-list existing)))))
      (error "DEFGENERIC ~S: ~S is not congruent with its methods." name lambda-list))))

(defun remove-defgeneric-methods (name)
  "Remove methods installed by earlier :METHOD options for NAME."
  ;; methods made by an earlier DEFGENERIC's :METHOD options go when it is evaluated again
  (let ((gf (resolve-generic-function name)))
    (dolist (m (%gf-methods gf))
      (when (getf (%method-plist m) :from-defgeneric)
        (remove-method-from-gf gf m)))))

(defun mark-defgeneric-method (method)
  "Tag METHOD for removal on the next DEFGENERIC evaluation and return it."
  (setf (getf (%method-plist method) :from-defgeneric) t)
  method)

;;; ---- specializers

(defvar *eql-specializers* (make-hash-table :test 'eql)
  "Canonical specializer objects indexed by the EQL values they match.")

(defun intern-eql-specializer (object)
  "Return the shared specializer matching OBJECT by EQL, creating it if needed."
  (or (gethash object *eql-specializers*)
      (let ((s (new-metaobject (gethash 'eql-specializer *classes*))))
        (setf (%eql-specializer-object s) object)
        (setf (gethash object *eql-specializers*) s))))

(defun resolve-specializer (designator)
  "Resolve a specializer designator to its class or interned EQL specializer."
  (cond ((class? designator) designator)
        ((eql-specializer? designator) designator)
        ((and (consp designator) (eq (car designator) 'eql)) (intern-eql-specializer (second designator)))
        (t (find-class designator))))

(defun specializer-matches? (specializer arg)
  "Test ARG against a specializer by EQL or class membership."
  (if (eql-specializer? specializer)
      (eql arg (%eql-specializer-object specializer))
      (instance-of-class? arg specializer)))

(defun specializer-name (s)
  "Express S as a class name or an (EQL object) list."
  (if (eql-specializer? s) (list 'eql (%eql-specializer-object s)) (%class-name s)))

;;; ---- methods

;; DEFMETHOD's expander uses it: once for the host (compile time), once for the target
(eval-when (:compile-toplevel)
(defun method-lambda-list-parts (lambda-list)
  "Split a specialized lambda list into plain parameters and specializer forms at host compile time."
  ;; (values plain-lambda-list specializer-forms)
  (let ((plain '()) (specializers '()) (required t))
    (dolist (item lambda-list)
      (cond ((member item lambda-list-keywords) (setq required nil) (push item plain))
            ((and required (consp item))
             (push (first item) plain)
             (push (let ((s (second item)))
                     (if (and (consp s) (eq (car s) 'eql)) `(list 'eql ,(second s)) `',s))
                   specializers))
            (required (push item plain) (push ''t specializers))
            (t (push item plain))))
    (values (nreverse plain) (nreverse specializers)))))

(defun method-lambda-list-parts (lambda-list)
  "Return the plain lambda list and specializer forms for target method expansion."
  ;; (values plain-lambda-list specializer-forms)
  (let ((plain '()) (specializers '()) (required t))
    (dolist (item lambda-list)
      (cond ((member item lambda-list-keywords) (setq required nil) (push item plain))
            ((and required (consp item))
             (push (first item) plain)
             (push (let ((s (second item)))
                     (if (and (consp s) (eq (car s) 'eql)) `(list 'eql ,(second s)) `',s))
                   specializers))
            (required (push item plain) (push ''t specializers))
            (t (push item plain))))
    (values (nreverse plain) (nreverse specializers))))

;;; A method function (AMOP 5.4.5 and RUNTIME.md 2.1) takes the list of arguments and the list of
;;; next methods.  DEFMETHOD compiles the function the standard MAKE-METHOD-LAMBDA would make, and
;;; passes the method lambda as well: a generic function whose MAKE-METHOD-LAMBDA has a method of
;;; its own gets the function of that method's result instead, evaluated in the null lexical
;;; environment.
(defmacro defmethod (name &rest rest)
  "Define and install a method from its qualifiers, specialized parameters and body."
  (let ((qualifiers '()))
    (do () ((or (null rest) (listp (car rest)))) (push (pop rest) qualifiers))
    (let ((lambda-list (pop rest)) (body rest))
      (multiple-value-bind (plain specializers) (method-lambda-list-parts lambda-list)
        (multiple-value-bind (decls forms doc) (split-body body t)
          (let* ((args (gensym "ARGS")) (next (gensym "NEXT"))
                 (block-name (if (consp name) (second name) name))
                 (plain (if (and (member '&key plain) (not (member '&allow-other-keys plain)))
                            (let ((aux (member '&aux plain))) (append (ldiff plain aux) '(&allow-other-keys) aux))
                            plain)))
            `(add-method-definition
              ',name ',(reverse qualifiers) (list ,@specializers) ',lambda-list
              (lambda (,args ,next)
                (flet ((call-next-method (&rest arguments)
                         (invoke-next-method ,next (if arguments (check-next-method-arguments ,args arguments ,next) ,args)))
                       (next-method-p () (not (null ,next))))
                  (apply (lambda ,plain ,@decls (block ,block-name ,@forms)) ,args)))
              ',doc
              '(lambda ,plain ,@decls (block ,block-name ,@forms)))))))))

(defun standard-method-lambda (lambda-expression)
  "Wrap LAMBDA-EXPRESSION in a method lambda accepting arguments and next methods."
  ;; the standard MAKE-METHOD-LAMBDA: a lambda of the arguments and the next methods
  (let ((args (gensym "ARGS")) (next (gensym "NEXT")))
    `(lambda (,args ,next)
       (flet ((call-next-method (&rest arguments)
                (invoke-next-method ,next (if arguments (check-next-method-arguments ,args arguments ,next) ,args)))
              (next-method-p () (not (null ,next))))
         (apply ,lambda-expression ,args)))))

(defun add-method-definition (name qualifiers specializers lambda-list function &optional documentation lambda-expression)
  "Ensure the generic function, construct and attach its method, and return the method."
  (let* ((gf (or (find-generic-function name)
                 (ensure-generic-function-definition name :lambda-list (gf-lambda-list-from-method lambda-list))))
         (method-class (%gf-method-class gf))
         ;; a method's lambda list is the unspecialized one (AMOP METHOD-LAMBDA-LIST)
         (initargs (list :qualifiers qualifiers :specializers (mapcar #'resolve-specializer specializers)
                         :lambda-list (values (method-lambda-list-parts lambda-list)) :documentation documentation)))
    (when (and lambda-expression *mop-ready* (not (standard-generic-function? gf)))
      (let ((prototype (class-prototype method-class)))
        (unless (every (lambda (m) (getf (%method-plist m) :standard))
                       (applicable-methods-for-arguments (resolve-generic-function 'make-method-lambda)
                                                    (list gf prototype lambda-expression nil)))
          ;; the generic function's own MAKE-METHOD-LAMBDA
          (multiple-value-bind (method-lambda more-initargs)
              (make-method-lambda gf prototype lambda-expression nil)
            (setq function (eval method-lambda))
            (setq initargs (append more-initargs initargs))))))
    (let ((method (make-method-object method-class (list* :function function initargs))))
      (add-method-to-gf gf method)
      method)))

(defun standard-method-class? (class)
  "Recognize the standard method, reader and writer classes handled internally."
  (member class (list (gethash 'standard-method *classes*) (gethash 'standard-reader-method *classes*)
                      (gethash 'standard-writer-method *classes*))))

(defun make-method-object (method-class initargs)
  "Build a method directly for standard classes or via MAKE-INSTANCE for custom classes."
  (if (or (not *mop-ready*) (standard-method-class? method-class))
      (let ((m (new-metaobject method-class)))
        (setf (%method-qualifiers m) (getf initargs :qualifiers)
              (%method-specializers m) (getf initargs :specializers)
              (%method-lambda-list m) (getf initargs :lambda-list)
              (%method-function m) (getf initargs :function)
              (%method-documentation m) (getf initargs :documentation))
        (when (getf initargs :slot-definition) (setf (%method-slot-definition m) (getf initargs :slot-definition)))
        m)
      (apply #'make-instance method-class initargs)))

(defun add-method-to-gf (gf method)
  "Attach METHOD to GF, bypassing ADD-METHOD for an entirely standard pair."
  ;; ADD-METHOD, internally for a standard generic function and method
  (if (and (standard-generic-function? gf) (standard-method-class? (%instance-class method)))
      (install-method gf method)
      (add-method gf method)))

(defun remove-method-from-gf (gf method)
  "Detach METHOD from GF using the internal or generic removal protocol as appropriate."
  (if (and (standard-generic-function? gf) (standard-method-class? (%instance-class method)))
      (detach-method gf method)
      (remove-method gf method)))

(defun gf-lambda-list-from-method (lambda-list)
  "Derive a generic lambda list by removing specializers, defaults and auxiliary bindings."
  (let ((result '()) (state :required))
    (dolist (item lambda-list (nreverse result))
      (cond ((member item lambda-list-keywords)
             (setq state item)
             (unless (member item '(&aux)) (push item result)))
            ((eq state '&aux))
            ((eq state :required) (push (if (consp item) (first item) item) result))
            (t (push (if (consp item) (if (consp (first item)) (second (first item)) (first item)) item) result))))))

(defun lambda-list-shape (lambda-list)
  "Return a list of required count, optional count and whether more arguments are accepted."
  ;; (required optional rest-or-keys) for congruence (CLHS 7.6.4)
  (let ((required 0) (optional 0) (more nil) (state :required))
    (dolist (item lambda-list)
      (cond ((member item '(&rest &key &body)) (setq more t) (setq state :other))
            ((eq item '&optional) (setq state :optional))
            ((member item lambda-list-keywords) (setq state :other))
            ((eq state :required) (setq required (+ required 1)))
            ((eq state :optional) (setq optional (+ optional 1)))))
    (list required optional more)))

(defun method-keyword-names (lambda-list)
  "Return keyword names and flags for &KEY, &ALLOW-OTHER-KEYS and a rest parameter."
  ;; (values keyword-names key-p allow-other-keys-p rest-p)
  (let ((state nil) (keys '()) (key-p nil) (allow nil) (rest-p nil))
    (dolist (item lambda-list)
      (cond ((eq item '&key) (setq state :key key-p t))
            ((eq item '&allow-other-keys) (setq allow t))
            ((member item '(&rest &body)) (setq rest-p t state nil))
            ((member item lambda-list-keywords) (setq state nil))
            ((eq state :key)
             (let ((spec (if (consp item) (first item) item)))
               (push (if (consp spec) (first spec) (intern (symbol-name spec) "KEYWORD")) keys)))))
    (values (nreverse keys) key-p allow rest-p)))

(defun check-method-congruence (gf method)
  "Reject methods owned elsewhere or incompatible with GF's arity or keywords."
  (let ((owner (%method-generic-function method)))
    (when (and owner (not (eq owner gf)))
      (error "~S already belongs to ~S." method (%gf-name owner))))
  (when (or (%gf-methods gf) (%gf-lambda-list gf))
    (let ((gf-shape (lambda-list-shape (%gf-lambda-list gf)))
          (method-shape (lambda-list-shape (%method-lambda-list method))))
      (unless (equal gf-shape method-shape)
        (error "The lambda list ~S is not congruent with that of ~S, ~S."
               (%method-lambda-list method) (%gf-name gf) (%gf-lambda-list gf)))
      ;; the method accepts the generic function's keywords (CLHS 7.6.4 point 4)
      (let ((gf-keys (method-keyword-names (%gf-lambda-list gf))))
        (multiple-value-bind (keys key-p allow rest-p) (method-keyword-names (%method-lambda-list method))
          (unless (or allow (and rest-p (not key-p)) (subsetp gf-keys keys))
            (error "The method lambda list ~S does not accept the keywords ~S of ~S."
                   (%method-lambda-list method) gf-keys (%gf-name gf))))))))

(defun install-method (gf method)
  "Install METHOD, replacing a matching method and refreshing dispatch and specializer links."
  ;; the standard ADD-METHOD
  (check-method-congruence gf method)
  (let ((old (lookup-method gf (%method-qualifiers method) (%method-specializers method) nil)))
    (when old (remove-method-from-gf gf old)))
  (setf (%method-generic-function method) gf)
  (push method (%gf-methods gf))
  (dolist (s (%method-specializers method))
    (if *mop-ready* (add-direct-method s method) (pushnew method (%specializer-methods s))))
  (setq *dispatch-epoch* (+ *dispatch-epoch* 1))
  (install-discriminating-function gf)
  (when *mop-ready* (update-dependents gf 'add-method method))
  gf)

(defun detach-method (gf method)
  "Unlink METHOD if present, refresh dispatch and return GF."
  ;; the standard REMOVE-METHOD
  (when (member method (%gf-methods gf))
    (setf (%gf-methods gf) (remove method (%gf-methods gf)))
    (setf (%method-generic-function method) nil)
    (dolist (s (%method-specializers method))
      (if *mop-ready*
          (remove-direct-method s method)
          (setf (%specializer-methods s) (remove method (%specializer-methods s)))))
    (setq *dispatch-epoch* (+ *dispatch-epoch* 1))
    (install-discriminating-function gf)
    (when *mop-ready* (update-dependents gf 'remove-method method)))
  gf)

(defun lookup-method (gf qualifiers specializers &optional (errorp t))
  "Find a method by qualifiers and specializers, signaling on absence unless ERRORP is false."
  (let* ((gf (resolve-generic-function gf))
         (required (first (lambda-list-shape (%gf-lambda-list gf))))
         (specializers (if (or (= (length specializers) required) (null (%gf-lambda-list gf)))
                           specializers
                           ;; an error even when ERRORP is false (CLHS FIND-METHOD)
                           (error "~S needs ~D specializers, not ~S." (%gf-name gf) required specializers)))
         (specializers (mapcar #'resolve-specializer specializers))
         (found (find-if (lambda (m) (and (equal (%method-qualifiers m) qualifiers)
                                          (= (length (%method-specializers m)) (length specializers))
                                          (every #'eq (%method-specializers m) specializers)))
                         (%gf-methods gf))))
    (if (or found (not errorp))
        found
        (error "No method of ~S with qualifiers ~S and specializers ~S." gf qualifiers specializers))))

