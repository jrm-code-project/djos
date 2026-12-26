;;; -*- mode: lisp; -*-
;;; CLOS: the standard generic functions of CLHS 7.7, printing and WITH-SLOTS.
;;; Part of the CLOS runtime begun in clos.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- the generic functions of the standard (CLHS 7.7)

(defgeneric no-applicable-method (generic-function &rest arguments)
  (:documentation "Handle a call to GENERIC-FUNCTION when no method accepts ARGUMENTS."))
(defmethod no-applicable-method ((gf t) &rest arguments)
  "Signal a SIMPLE-ERROR naming the generic function and showing the rejected arguments."
  (error 'simple-error :format-control "No applicable method for ~S with arguments ~S."
                       :format-arguments (list (%gf-name gf) arguments)))

(defgeneric no-next-method (generic-function method &rest arguments)
  (:documentation "Handle CALL-NEXT-METHOD when METHOD has no successor for ARGUMENTS."))
(defmethod no-next-method ((gf t) (method t) &rest arguments)
  "Signal an error reporting the generic function name and the arguments to the failed call."
  (error "No next method for ~S with arguments ~S." (%gf-name gf) arguments))

(defgeneric slot-missing (class object slot-name operation &optional new-value)
  (:documentation "Handle OPERATION on a nonexistent slot of OBJECT, with NEW-VALUE for a write."))
(defmethod slot-missing ((class t) object slot-name operation &optional new-value)
  "Signal a SIMPLE-ERROR identifying the missing slot, the object and the attempted operation."
  (declare (ignore new-value))
  (error 'simple-error :format-control "The slot ~S is missing from ~S (~S)."
                       :format-arguments (list slot-name object operation)))

(defgeneric slot-unbound (class object slot-name)
  (:documentation "Supply a value or signal a condition when a read finds SLOT-NAME unbound in OBJECT."))
(defmethod slot-unbound ((class t) object slot-name)
  "Signal UNBOUND-SLOT with OBJECT as its instance and SLOT-NAME as its name."
  (error 'unbound-slot :name slot-name :instance object))

(defun check-initarg-list (initargs)
  "Check that INITARGS consists of symbol keys paired with values."
  ;; an initialization argument list is a property list of symbols (CLHS 7.1.1)
  (when (oddp (length initargs))
    (signal-program-error "Odd number of initialization arguments: ~S." initargs))
  (do ((tail initargs (cddr tail))) ((null tail))
    (unless (symbolp (car tail)) (signal-program-error "~S is not an initialization argument name." (car tail)))))

(defgeneric shared-initialize (instance slot-names &rest initargs &key &allow-other-keys)
  (:documentation "Apply INITARGS to INSTANCE and consider initforms for SLOT-NAMES, or all slots for T."))
(defmethod shared-initialize ((instance standard-object) slot-names &rest initargs)
  "Use each slot's leftmost matching initarg; otherwise run its initform only if selected and unbound."
  (check-initarg-list initargs)
  (dolist (slot (%class-slots (ensure-finalized (class-of instance))) instance)
    (let* ((name (%slotd-name slot))
           (found (do ((tail initargs (cddr tail))) ((null tail) nil)
                    (when (member (car tail) (%slotd-initargs slot)) (return tail)))))
      (cond (found (setf (slot-value instance name) (cadr found)))
            ((and (or (eq slot-names t) (member name slot-names))
                  (%slotd-initfunction slot)
                  (not (slot-boundp instance name)))
             (setf (slot-value instance name) (funcall (%slotd-initfunction slot))))))))

(defgeneric initialize-instance (instance &rest initargs &key &allow-other-keys)
  (:documentation "Initialize a newly allocated INSTANCE with the initialization arguments from MAKE-INSTANCE."))
(defmethod initialize-instance ((instance standard-object) &rest initargs)
  "Call SHARED-INITIALIZE with T so every unbound slot is eligible for its initform."
  (apply #'shared-initialize instance t initargs))

(defgeneric reinitialize-instance (instance &rest initargs &key &allow-other-keys)
  (:documentation "Update an existing INSTANCE from INITARGS without applying creation defaults."))
(defmethod reinitialize-instance ((instance standard-object) &rest initargs)
  "Validate the keys and call SHARED-INITIALIZE with no slots selected for initforms."
  (check-initarg-list initargs)
  ;; valid here: slot initargs and the keys of REINITIALIZE-INSTANCE and SHARED-INITIALIZE methods (CLHS 7.1.2)
  (check-initargs (class-of instance) initargs '(reinitialize-instance shared-initialize))
  (apply #'shared-initialize instance '() initargs))

(defgeneric allocate-instance (class &rest initargs &key &allow-other-keys)
  (:documentation "Allocate storage for an instance of CLASS without calling INITIALIZE-INSTANCE."))
(defmethod allocate-instance ((class standard-class) &rest initargs)
  "Finalize CLASS as needed and return an instance with all local slots unbound."
  (declare (ignore initargs))
  (allocate-standard-instance class))
(defmethod allocate-instance ((class funcallable-standard-class) &rest initargs)
  "Allocate unbound local slots and a call target that signals until a function is installed."
  (declare (ignore initargs))
  (allocate-funcallable-instance class))
(defmethod allocate-instance ((class structure-class) &rest initargs)
  "Allocate a structure with the named layout and fill its slots with NIL, ignoring INITARGS."
  (declare (ignore initargs))
  ;; a structure of the class's layout, its slots NIL
  (let* ((layout (find-layout (%class-name class)))
         (x (%make-instance-object (+ 1 (length (svref layout 4))))))
    (setf (%object-ref x 0) layout)
    (dotimes (i (length (svref layout 4))) (setf (%object-ref x (+ i 1)) nil))
    x))
(defmethod allocate-instance ((class class) &rest initargs)
  "Signal a SIMPLE-ERROR when no more specific method supplies an allocator for CLASS."
  (declare (ignore initargs))
  (error 'simple-error :format-control "Cannot allocate an instance of ~S." :format-arguments (list class)))

(defgeneric make-instance (class &rest initargs &key &allow-other-keys)
  (:documentation "Create and initialize an instance of the class designated by CLASS using INITARGS."))
(defmethod make-instance ((class symbol) &rest initargs)
  "Resolve the class name with FIND-CLASS and pass all initialization arguments on unchanged."
  (apply #'make-instance (find-class class) initargs))
(defmethod make-instance ((class class) &rest initargs)
  "Reject classes without a construction method, including built-in and structure classes."
  ;; built-in and structure classes have no MAKE-INSTANCE
  (declare (ignore initargs))
  (error 'simple-error :format-control "Cannot make an instance of ~S with MAKE-INSTANCE." :format-arguments (list class)))
(defun make-standard-instance (class initargs)
  "Apply and check defaults, allocate an instance, initialize it and return it."
  (when (oddp (length initargs))
    (error 'simple-program-error :format-control "Odd number of initialization arguments: ~S." :format-arguments (list initargs)))
  (let* ((class (class-for-instance class))
         (initargs (merge-default-initargs class initargs)))
    (check-initargs class initargs)
    (let ((instance (apply #'allocate-instance class initargs)))
      (apply #'initialize-instance instance initargs)
      instance)))
(defmethod make-instance ((class standard-class) &rest initargs)
  "Supply missing defaults, validate the arguments, then allocate and initialize a standard instance."
  (make-standard-instance class initargs))
(defmethod make-instance ((class funcallable-standard-class) &rest initargs)
  "Apply the class defaults and pass the checked arguments to allocation and initialization of the callable object."
  (make-standard-instance class initargs))

(defun merge-default-initargs (class initargs)
  "Augment INITARGS by evaluating CLASS's defaults only for absent keys."
  (let ((extra '()))
    (dolist (d (%class-default-initargs class))
      (unless (do ((tail initargs (cddr tail))) ((null tail) nil) (when (eq (car tail) (first d)) (return t)))
        (setq extra (append extra (list (first d) (funcall (third d)))))))
    (append initargs extra)))

(defun check-initargs (class initargs &optional (generics '(initialize-instance shared-initialize allocate-instance)))
  "Reject initialization keys not accepted by slots or GENERICS unless other keys are allowed."
  (unless (getf initargs :allow-other-keys)
    (let ((valid (valid-initargs class generics)))
      (unless (eq valid t)
        (do ((tail initargs (cddr tail))) ((null tail))
          (unless (or (member (car tail) valid) (eq (car tail) :allow-other-keys))
            (error 'simple-program-error :format-control "Invalid initialization argument ~S for ~S."
                                         :format-arguments (list (car tail) (%class-name class)))))))))

(defun valid-initargs (class generics)
  "Collect slot and applicable method initargs, returning T for unrestricted keywords."
  ;; slot initargs plus the keywords of the applicable methods of GENERICS; T if any of those
  ;; accepts all keywords
  (let ((valid (mapcan (lambda (s) (copy-list (%slotd-initargs s))) (%class-slots (ensure-finalized class)))))
    (dolist (name generics valid)
      (let ((gf (function-generic-function (fdefinition name))))
        (when gf
          (dolist (m (%gf-methods gf))
            (let ((spec (first (%method-specializers m))))
              (when (and (class? spec) (subclass? class spec))
                (multiple-value-bind (keys key-p allow) (method-keyword-names (%method-lambda-list m))
                  (declare (ignore key-p))
                  (when allow (return-from valid-initargs t))
                  (setq valid (append keys valid)))))))))))

(defgeneric update-instance-for-redefined-class (instance added-slots discarded-slots property-list
                                                 &rest initargs &key &allow-other-keys)
  (:documentation "Update INSTANCE after a layout change; PROPERTY-LIST records values of discarded bound slots."))
(defmethod update-instance-for-redefined-class ((instance standard-object) added discarded plist &rest initargs)
  "Apply INITARGS and consider initforms only for ADDED slots, ignoring discarded values."
  (declare (ignore discarded plist))
  (apply #'shared-initialize instance added initargs))

(defgeneric update-instance-for-different-class (previous current &rest initargs &key &allow-other-keys)
  (:documentation "Complete a class change using PREVIOUS for the old state and CURRENT for the changed instance."))
(defmethod update-instance-for-different-class ((previous standard-object) (current standard-object) &rest initargs)
  "Apply INITARGS to CURRENT and select for initforms only slots whose names were absent from PREVIOUS."
  (let ((added (remove-if (lambda (name) (slot-exists-p previous name))
                          (mapcar #'%slotd-name (%class-slots (class-of current))))))
    (apply #'shared-initialize current added initargs)))

(defgeneric change-class (instance new-class &rest initargs &key &allow-other-keys)
  (:documentation "Convert INSTANCE in place to NEW-CLASS and pass INITARGS to the class change protocol."))
(defmethod change-class ((instance standard-object) (new-class symbol) &rest initargs)
  "Look up NEW-CLASS by name and retry the conversion with its class object."
  (apply #'change-class instance (find-class new-class) initargs))
(defun change-instance-class (instance new-class initargs)
  "Change INSTANCE in place, preserving shared slot names and invoking the class change protocol."
  (check-initarg-list initargs)
  ;; valid: slot initargs and keys of UPDATE-INSTANCE-FOR-DIFFERENT-CLASS and SHARED-INITIALIZE methods (CLHS 7.1.2)
  (check-initargs new-class initargs '(update-instance-for-different-class shared-initialize))
  (check-wrapper instance)            ; brings an obsolete instance up to date first
  (unless (eq (and (funcallable-instance? instance) t) (and (funcallable-class? new-class) t))
    (error "Cannot change ~S to the class ~S." instance new-class))
  (let ((previous (if (funcallable-instance? instance) (%make-funcallable-instance) (%make-instance-object 3)))
        (new (allocate-instance new-class)))
    ;; PREVIOUS keeps the old class and slots, INSTANCE takes the new ones
    (%set-instance-class previous (%instance-class instance))
    (%set-instance-slots previous (%instance-slots instance))
    (%set-instance-wrapper previous (%instance-wrapper instance))
    (%set-instance-class instance (%instance-class new))
    (%set-instance-slots instance (%instance-slots new))
    (%set-instance-wrapper instance (%instance-wrapper new))
    (dolist (slot (%class-slots new-class))
      (let ((name (%slotd-name slot)))
        (when (and (eq (%slotd-allocation slot) :instance) (slot-exists-p previous name)
                   (slot-boundp previous name))
          (setf (slot-value instance name) (slot-value previous name)))))
    (apply #'update-instance-for-different-class previous instance initargs)
    instance))
(defmethod change-class ((instance standard-object) (new-class standard-class) &rest initargs)
  "Move an ordinary instance to the new layout, copying bound values into matching local slots."
  (change-instance-class instance new-class initargs))
(defmethod change-class ((instance standard-object) (new-class funcallable-standard-class) &rest initargs)
  "Require a funcallable instance and migrate its slots without replacing its call target."
  (change-instance-class instance new-class initargs))

(defgeneric make-instances-obsolete (class)
  (:documentation "Mark existing instances of CLASS for lazy migration and return the class."))
(defun obsolete-class-instances (class)
  "Replace CLASS's wrapper so existing instances migrate on their next wrapper check."
  (ensure-finalized class)
  (setf (%class-wrapper class) (copy-seq (%class-wrapper class)))
  class)
(defmethod make-instances-obsolete ((class standard-class))
  "Replace the class wrapper so existing instances update at their next wrapper check."
  (obsolete-class-instances class))
(defmethod make-instances-obsolete ((class funcallable-standard-class))
  "Invalidate the slot layout of existing callable instances by changing wrapper identity."
  (obsolete-class-instances class))
(defmethod make-instances-obsolete ((class symbol))
  "Resolve CLASS with FIND-CLASS and mark instances of that class obsolete."
  (make-instances-obsolete (find-class class)))

(defgeneric describe-object (object stream)
  (:documentation "Write a description of OBJECT to STREAM for DESCRIBE."))
(defmethod describe-object ((object t) stream)
  "Print OBJECT followed by its class name in brackets."
  (format stream "~&~S~%  [~A]~%" object (%class-name (class-of object))))
(defmethod describe-object ((object standard-object) stream)
  "List effective slots after the class name, displaying unbound slots and NIL values as unbound."
  (format stream "~&~S~%  [~A]~%" object (%class-name (class-of object)))
  (dolist (slot (%class-slots (ensure-finalized (class-of object))))
    (let ((name (%slotd-name slot)))
      (format stream "  ~S = ~:[unbound~;~:*~S~]~%" name
              (if (slot-boundp object name) (slot-value object name) nil)))))

(defun describe (object &optional stream)
  "Send OBJECT to DESCRIBE-OBJECT on the designated output stream and return no values."
  (describe-object object (resolve-output-stream (if (eq stream t) *terminal-io* stream)))
  (values))

(defvar *documentation* (make-hash-table :test 'equal)
  "Runtime documentation indexed by (object . doc-type) pairs compared with EQUAL.")
(defgeneric documentation (x doc-type)
  (:documentation "Return the documentation string for X and DOC-TYPE, or NIL if none is available."))
(defun documentation-key (x doc-type)
  "Build a documentation key, treating T and FUNCTION alike for function objects."
  ;; for a function object, doc types T and FUNCTION are one (CLHS DOCUMENTATION)
  (cons x (if (and (functionp x) (eq doc-type t)) 'function doc-type)))
(defmethod documentation ((x t) doc-type)
  "Prefer an explicit entry, falling back to DEFGENERIC documentation for a function or its name."
  (multiple-value-bind (doc found) (gethash (documentation-key x doc-type) *documentation*)
    (cond (found doc)
          ;; a function typed at the listener: what its definition said is kept under its name
          ((and (member doc-type '(function t)) (functionp x) (function-source x)
                (let ((name (interpreted/name (function-source x))))
                  (and name (fboundp name) (eq (fdefinition name) x)
                       (values (gethash (cons name 'function) *documentation*))))))
          ((and (eq doc-type 'type) x (symbolp x) (find-class x nil)) (%class-documentation (find-class x)))
          ;; a generic function keeps the documentation DEFGENERIC gave it
          ((let ((f (cond ((and (member doc-type '(function t)) (functionp x)) x)
                          ((and (eq doc-type 'function) (or (symbolp x) (consp x)) (fboundp x)) (fdefinition x)))))
             (let ((gf (and f (function-generic-function f))))
               (and gf (%gf-documentation gf)))))
          (t nil))))
(defmethod documentation ((x class) doc-type)
  "Use the class definition's documentation for T or TYPE unless explicitly overridden."
  (multiple-value-bind (doc found) (gethash (cons x doc-type) *documentation*)
    (if found doc (and (member doc-type '(t type)) (%class-documentation x)))))
(defmethod documentation ((x slot-definition) doc-type)
  "Use the slot's declared documentation for T when there is no explicit entry."
  (multiple-value-bind (doc found) (gethash (cons x doc-type) *documentation*)
    (if found doc (and (eq doc-type t) (%slotd-documentation x)))))
(defun note-documentation (x doc-type documentation)
  "Record DOCUMENTATION for X under DOC-TYPE in the runtime documentation table."
  ;; DEFVAR, DEFPARAMETER and DEFCONSTANT record their documentation here
  (setf (gethash (cons x doc-type) *documentation*) documentation))
(defun set-definition-documentation (name doc-type documentation)
  "Record what NAME's new definition, as a DOC-TYPE, says, forgetting what an older one said if DOCUMENTATION is NIL."
  (if documentation
      (note-documentation name doc-type documentation)
      (remhash (cons name doc-type) *documentation*)))
(defgeneric (setf documentation) (new-value x doc-type)
  (:documentation "Set the documentation for X and DOC-TYPE to NEW-VALUE, which may be NIL."))
(defmethod (setf documentation) (new-value (x t) doc-type)
  "Store and return NEW-VALUE, sharing the T and FUNCTION entries for a function object."
  (setf (gethash (documentation-key x doc-type) *documentation*) new-value))

(defgeneric function-keywords (method)
  (:documentation "Return METHOD's keyword parameter names and whether it permits other keywords."))
(defmethod function-keywords ((method standard-method))
  "Extract keywords and the &ALLOW-OTHER-KEYS flag from the method's plain lambda list."
  (multiple-value-bind (keys key-p allow) (method-keyword-names (%method-lambda-list method))
    (declare (ignore key-p))
    (values keys allow)))

(defgeneric make-load-form (object &optional environment)
  (:documentation "Return a creation form and optionally an initialization form for reconstructing OBJECT at load time."))
;; the defaults: an error for standard objects, structures and conditions (CLHS MAKE-LOAD-FORM);
;; a class is found again by its name
(defmethod make-load-form ((object standard-object) &optional environment)
  "Reject a standard instance unless a more specific method defines how to reconstruct it."
  (declare (ignore environment))
  (error "~S has no MAKE-LOAD-FORM method." object))
(defmethod make-load-form ((object structure-object) &optional environment)
  "Signal an error rather than assuming a structure can be restored from its slots."
  (declare (ignore environment))
  (error "~S has no MAKE-LOAD-FORM method." object))
(defmethod make-load-form ((object condition) &optional environment)
  "Signal an error for a condition with no specialized load form."
  (declare (ignore environment))
  (error "~S has no MAKE-LOAD-FORM method." object))
(defmethod make-load-form ((object class) &optional environment)
  "Return a FIND-CLASS form if the name still denotes OBJECT; otherwise signal an error."
  (declare (ignore environment))
  (let ((name (%class-name object)))
    (if (and name (eq (find-class name nil) object))
        `(find-class ',name)
        (error "The class ~S has no proper name." object))))

;;; ---- printing

(defgeneric print-object (object stream)
  (:documentation "Write OBJECT's representation to STREAM under the current printer controls and return OBJECT."))
(defvar *default-printing* nil "The object the default PRINT-OBJECT method is printing.")
(defmethod print-object ((object t) stream)
  "Delegate to the runtime printer while marking OBJECT to avoid recursive default dispatch."
  (let ((*default-printing* object)) (dispatch-print-object object stream))
  object)
(defmethod print-object ((object standard-object) stream)
  "Print an unreadable representation containing the instance type and identity."
  (print-unreadable-object (object stream :type t :identity t))
  object)
(defmethod print-object ((object class) stream)
  "Print the metaclass and class name in unreadable-object notation."
  (print-unreadable-object (object stream :type t)
    (prin1 (%class-name object) stream))
  object)
(defmethod print-object ((object generic-function) stream)
  "Print the generic function's type and name without enumerating its methods."
  (print-unreadable-object (object stream :type t)
    (prin1 (%gf-name object) stream))
  object)
(defmethod print-object ((object method) stream)
  "Show the owning function name if known, the qualifiers and the specializer names."
  (print-unreadable-object (object stream :type t)
    (let ((gf (and (standard-method? object) (%method-generic-function object))))
      (format stream "~S ~{~S ~}~S"
              (and gf (%gf-name gf))
              (method-qualifiers object)
              (mapcar #'specializer-name (method-specializers object)))))
  object)
(defmethod print-object ((object slot-definition) stream)
  "Identify the slot definition by type, slot name and object identity."
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (%slotd-name object) stream))
  object)
(defmethod print-object ((object eql-specializer) stream)
  "Print the object matched by EQL inside the specializer's unreadable representation."
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (%eql-specializer-object object) stream))
  object)
(defmethod print-object ((object method-combination) stream)
  "Identify the method combination by type, registered name and object identity."
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (%mc-name object) stream))
  object)

(defun standard-method? (x)
  "Test whether X belongs to STANDARD-METHOD or one of its subclasses."
  (instance-of-class-named? x 'standard-method))

(defun print-standard-object (x stream)
  "Delegate printing X on STREAM to the PRINT-OBJECT generic function."
  (print-object x stream))

(defun print-object-method? (x)
  "Look for a nondefault class-specialized printer for X without reentering default printing."
  ;; whether a PRINT-OBJECT method more specific than the defaults applies to the structure X
  (let ((gf (find-generic-function 'print-object)))
    (and gf (not (eq x *default-printing*))
         (some (lambda (m)
                 (let ((s (first (%method-specializers m))))
                   (and (class? s)
                        (not (member (%class-name s) '(t standard-object structure-object condition)))
                        (instance-of-class? x s))))
               (%gf-methods gf)))))

;;; ---- WITH-SLOTS, WITH-ACCESSORS

(defmacro with-slots (slots instance &body body)
  "Evaluate INSTANCE once and expose named slots as local settable symbol macros in BODY."
  (let ((object (gensym "INSTANCE")))
    `(let ((,object ,instance))
       (symbol-macrolet ,(mapcar (lambda (s)
                                   (if (consp s)
                                       `(,(first s) (slot-value ,object ',(second s)))
                                       `(,s (slot-value ,object ',s))))
                                 slots)
         ,@body))))

(defmacro with-accessors (accessors instance &body body)
  "Bind local symbol macros to accessor calls on the once-evaluated INSTANCE."
  (let ((object (gensym "INSTANCE")))
    `(let ((,object ,instance))
       (symbol-macrolet ,(mapcar (lambda (a) `(,(first a) (,(second a) ,object))) accessors)
         ,@body))))

;;; ---- more generic functions of the standard: the machinery above calls the %-functions, so
;;; dispatching on these never needs them

(defgeneric add-method (generic-function method)
  (:documentation "Install METHOD on GENERIC-FUNCTION, replacing any method with identical qualifiers and specializers."))
(defmethod add-method ((generic-function standard-generic-function) (method method))
  "Check congruence, update specializer links and dispatch, notify dependents and return GENERIC-FUNCTION."
  (install-method generic-function method))
(defgeneric remove-method (generic-function method)
  (:documentation "Detach METHOD from GENERIC-FUNCTION if present and return the generic function."))
(defmethod remove-method ((generic-function standard-generic-function) (method method))
  "Unlink an installed method from its specializers, refresh dispatch and notify dependents."
  (detach-method generic-function method))
(defgeneric find-method (generic-function qualifiers specializers &optional errorp)
  (:documentation "Find the exact method for QUALIFIERS and SPECIALIZERS; absence signals unless ERRORP is false."))
(defmethod find-method ((generic-function t) qualifiers specializers &optional (errorp t))
  "Resolve specializer designators and match them by identity, checking arity even when ERRORP is NIL."
  (lookup-method generic-function qualifiers specializers errorp))
(defgeneric compute-applicable-methods (generic-function function-arguments)
  (:documentation "Return methods applicable to FUNCTION-ARGUMENTS in decreasing order of specificity."))
(defmethod compute-applicable-methods ((generic-function generic-function) function-arguments)
  "Match class and EQL specializers against the actual arguments and sort by argument precedence."
  (applicable-methods-for-arguments generic-function function-arguments))
(defgeneric method-qualifiers (method)
  (:documentation "Return METHOD's ordered list of qualifiers, which is empty for an unqualified method."))
(defmethod method-qualifiers ((method standard-method))
  "Read the qualifiers recorded separately from the standard method's lambda list."
  (%method-qualifiers method))
(defgeneric class-name (class)
  (:documentation "Return the name recorded on CLASS, or NIL for an anonymous class."))
(defmethod class-name ((class class))
  "Read the class metaobject's name without consulting the FIND-CLASS registry."
  (%class-name class))
(defgeneric (setf class-name) (new-value class)
  (:documentation "Change CLASS's recorded name to NEW-VALUE and return it."))
(defmethod (setf class-name) (new-value (class class))
  "Reinitialize the class with :NAME rather than assigning a FIND-CLASS binding."
  (reinitialize-instance class :name new-value)
  new-value)

