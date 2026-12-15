;;; -*- mode: lisp; -*-
;;; CLOS: the metaobject protocol (AMOP 6) and the SB-MOP package.
;;; Part of the CLOS runtime begun in clos.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- the metaobject protocol (AMOP 6)

;; readers
(defgeneric class-default-initargs (class)
  (:documentation "Return the effective default initialization arguments of CLASS, including inherited defaults."))
(defmethod class-default-initargs ((class class))
  "Read the stored list of default argument names, forms and initialization functions."
  (%class-default-initargs class))
(defgeneric class-direct-default-initargs (class)
  (:documentation "Return default initialization arguments declared directly on CLASS."))
(defmethod class-direct-default-initargs ((class class))
  "Read the local default triples before merging defaults from superclasses."
  (%class-direct-default-initargs class))
(defgeneric class-direct-slots (class)
  (:documentation "Return the direct slot definitions declared by CLASS, excluding inherited definitions."))
(defmethod class-direct-slots ((class class))
  "Read the class's own slot metaobjects before definitions with the same name are combined."
  (%class-direct-slots class))
(defgeneric class-direct-subclasses (class)
  (:documentation "List classes that name CLASS as an immediate superclass."))
(defmethod class-direct-subclasses ((class class))
  "Return the subclass links maintained by ADD-DIRECT-SUBCLASS and REMOVE-DIRECT-SUBCLASS."
  (%class-direct-subclasses class))
(defgeneric class-direct-superclasses (class)
  (:documentation "Return the immediate superclasses of CLASS in local precedence order."))
(defmethod class-direct-superclasses ((class class))
  "Read the ordered superclass links used to compute class precedence."
  (%class-direct-superclasses class))
(defgeneric class-finalized-p (class)
  (:documentation "Test whether inheritance information has been computed for CLASS."))
(defmethod class-finalized-p ((class class))
  "Read the finalization flag without triggering finalization."
  (%class-finalized-p class))
(defgeneric class-precedence-list (class)
  (:documentation "List CLASS and its ancestors from most to least specific."))
(defmethod class-precedence-list ((class class))
  "Use the finalized order, computing a provisional order if forward references prevent finalization."
  (provisional-class-precedence-list class))
(defgeneric class-slots (class)
  (:documentation "Return CLASS's effective slot definitions, including inherited slots."))
(defmethod class-slots ((class class))
  "Finalize CLASS if necessary before reading its merged slot definitions."
  (%class-slots (ensure-finalized class)))
(defgeneric class-prototype (class)
  (:documentation "Return a representative instance of CLASS for use by the metaobject protocol."))
(defmethod class-prototype ((class class))
  "Finalize CLASS and cache an ALLOCATE-INSTANCE result without running INITIALIZE-INSTANCE."
  (ensure-finalized class)
  (or (%class-prototype-cell class)
      (setf (%class-prototype-cell class) (allocate-instance class))))

(defgeneric generic-function-argument-precedence-order (generic-function)
  (:documentation "List required parameter names in the order used to compare method specificity."))
(defmethod generic-function-argument-precedence-order ((gf generic-function))
  "Use the explicit precedence order or the required parameters in lambda-list order."
  (or (%gf-argument-precedence-order gf)
      (subseq (%gf-lambda-list gf) 0 (required-count (%gf-lambda-list gf)))))
(defgeneric generic-function-declarations (generic-function)
  (:documentation "Return the declaration specifiers associated with GENERIC-FUNCTION."))
(defmethod generic-function-declarations ((gf generic-function))
  "Read the declarations recorded during generic function initialization."
  (%gf-declarations gf))
(defgeneric generic-function-lambda-list (generic-function)
  (:documentation "Return the parameter list governing method congruence for GENERIC-FUNCTION."))
(defmethod generic-function-lambda-list ((gf generic-function))
  "Read the generic lambda list, not the specialized parameters of an individual method."
  (%gf-lambda-list gf))
(defgeneric generic-function-method-class (generic-function)
  (:documentation "Return the class used to construct new methods for GENERIC-FUNCTION."))
(defmethod generic-function-method-class ((gf generic-function))
  "Read the resolved method class metaobject rather than its name."
  (%gf-method-class gf))
(defgeneric generic-function-method-combination (generic-function)
  (:documentation "Return the method combination governing how applicable methods contribute to a call."))
(defmethod generic-function-method-combination ((gf generic-function))
  "Read the configured combination object, including its ordering or options."
  (%gf-method-combination gf))
(defgeneric generic-function-methods (generic-function)
  (:documentation "Return all methods attached to GENERIC-FUNCTION, regardless of applicability."))
(defmethod generic-function-methods ((gf generic-function))
  "Read the installed method list without sorting it for a particular call."
  (%gf-methods gf))
(defgeneric generic-function-name (generic-function)
  (:documentation "Return the function name recorded on GENERIC-FUNCTION."))
(defmethod generic-function-name ((gf generic-function))
  "Read the stored name, which may be a symbol or a SETF function name."
  (%gf-name gf))
(defgeneric (setf generic-function-name) (new-value generic-function)
  (:documentation "Change the recorded name of GENERIC-FUNCTION to NEW-VALUE and return it."))
(defmethod (setf generic-function-name) (new-value (gf generic-function))
  "Reinitialize GF with :NAME without assigning a new global function binding."
  (reinitialize-instance gf :name new-value)
  new-value)

(defgeneric method-function (method)
  (:documentation "Return the callable implementation of METHOD."))
(defmethod method-function ((method standard-method))
  "Return the function that takes an argument list and a list of next methods."
  (%method-function method))
(defgeneric method-generic-function (method)
  (:documentation "Return the generic function that owns METHOD, or NIL if it is unattached."))
(defmethod method-generic-function ((method standard-method))
  "Read the backpointer set on installation and cleared on removal."
  (%method-generic-function method))
(defgeneric method-lambda-list (method)
  (:documentation "Return METHOD's parameter list without specializer annotations."))
(defmethod method-lambda-list ((method standard-method))
  "Read the plain lambda list used for congruence and keyword checks."
  (%method-lambda-list method))
(defgeneric method-specializers (method)
  (:documentation "Return the specializer metaobjects for METHOD's required parameters in parameter order."))
(defmethod method-specializers ((method standard-method))
  "Read the resolved class and EQL specializers, including the class T for unrestricted arguments."
  (%method-specializers method))
(defgeneric accessor-method-slot-definition (method)
  (:documentation "Return the direct slot definition for which accessor METHOD was created."))
(defmethod accessor-method-slot-definition ((method standard-accessor-method))
  "Follow the reader or writer method's link to its originating slot definition."
  (%method-slot-definition method))

(defgeneric slot-definition-allocation (slot-definition)
  (:documentation "Return the slot's storage policy, normally :INSTANCE or :CLASS."))
(defmethod slot-definition-allocation ((s standard-slot-definition))
  "Read whether each instance has its own value or shares a class slot."
  (%slotd-allocation s))
(defgeneric slot-definition-initargs (slot-definition)
  (:documentation "List the initialization argument names that may supply this slot's value."))
(defmethod slot-definition-initargs ((s standard-slot-definition))
  "Read the keys matched against supplied initargs by SHARED-INITIALIZE."
  (%slotd-initargs s))
(defgeneric slot-definition-initform (slot-definition)
  (:documentation "Return the unevaluated initialization form associated with this slot."))
(defmethod slot-definition-initform ((s standard-slot-definition))
  "Read the stored form; use SLOT-DEFINITION-INITFUNCTION to distinguish a NIL form from no form."
  (%slotd-initform s))
(defgeneric slot-definition-initfunction (slot-definition)
  (:documentation "Return a zero-argument function for the slot's initform or NIL if none was supplied."))
(defmethod slot-definition-initfunction ((s standard-slot-definition))
  "Read the function that evaluates the initform in its defining environment without calling it."
  (%slotd-initfunction s))
(defgeneric slot-definition-name (slot-definition)
  (:documentation "Return the symbol identifying the slot described by SLOT-DEFINITION."))
(defmethod slot-definition-name ((s standard-slot-definition))
  "Read the name used to merge direct definitions and look up the effective slot."
  (%slotd-name s))
(defgeneric slot-definition-type (slot-definition)
  (:documentation "Return the type specifier associated with the slot."))
(defmethod slot-definition-type ((s standard-slot-definition))
  "Read the recorded type constraint without checking a slot value."
  (%slotd-type s))
(defgeneric slot-definition-readers (slot-definition)
  (:documentation "List reader function names requested by a direct slot definition."))
(defmethod slot-definition-readers ((s standard-direct-slot-definition))
  "Return the names contributed by :READER and the reading side of :ACCESSOR."
  (%slotd-readers s))
(defgeneric slot-definition-writers (slot-definition)
  (:documentation "List writer function names requested by a direct slot definition."))
(defmethod slot-definition-writers ((s standard-direct-slot-definition))
  "Return explicit :WRITER names together with SETF names derived from :ACCESSOR."
  (%slotd-writers s))
(defgeneric slot-definition-location (slot-definition)
  (:documentation "Return the storage location assigned to an effective slot."))
(defmethod slot-definition-location ((s standard-effective-slot-definition))
  "Read the instance vector index or the shared (name . value) cell for a class slot."
  ;; a class slot's location is its cell (name . value)
  (%slotd-location s))

(defgeneric eql-specializer-object (eql-specializer)
  (:documentation "Return the object whose EQL matches determine applicability of this specializer."))
(defmethod eql-specializer-object ((s eql-specializer))
  "Read the value used to intern this specializer, without coercing it to a class."
  (%eql-specializer-object s))
(defgeneric specializer-direct-methods (specializer)
  (:documentation "List methods that use SPECIALIZER directly for a required parameter."))
(defmethod specializer-direct-methods ((s specializer))
  "Return the specializer's recorded method links, excluding methods inherited through other classes."
  (%specializer-methods s))
(defgeneric specializer-direct-generic-functions (specializer)
  (:documentation "List generic functions with at least one method directly using SPECIALIZER."))
(defmethod specializer-direct-generic-functions ((s specializer))
  "Collect distinct owners of S's direct methods, skipping unattached methods."
  (let ((result '()))
    (dolist (m (%specializer-methods s) (nreverse result))
      (let ((gf (%method-generic-function m)))
        (when gf (pushnew gf result))))))
(defgeneric add-direct-method (specializer method)
  (:documentation "Record that METHOD directly uses SPECIALIZER."))
(defmethod add-direct-method ((s specializer) (method method))
  "Add METHOD once to S's method links and return METHOD."
  (pushnew method (%specializer-methods s))
  method)
(defgeneric remove-direct-method (specializer method)
  (:documentation "Forget the direct link from SPECIALIZER to METHOD."))
(defmethod remove-direct-method ((s specializer) (method method))
  "Remove METHOD from S's links without changing its owner and return METHOD."
  (setf (%specializer-methods s) (remove method (%specializer-methods s)))
  method)

;; class initialization and finalization
(defgeneric validate-superclass (class superclass)
  (:documentation "Test whether the metaclasses permit CLASS to inherit directly from SUPERCLASS."))
(defmethod validate-superclass ((class class) (superclass class))
  "Accept T, forward references, equal metaclasses and compatible standard or funcallable metaclasses."
  (let ((meta (class-of class)) (super-meta (class-of superclass))
        (standard (find-class 'standard-class)) (funcallable (find-class 'funcallable-standard-class)))
    (or (eq superclass (find-class t))
        (eq meta super-meta)
        (forward-referenced-class-p superclass)
        (and (eq meta standard) (eq super-meta funcallable))
        (and (eq meta funcallable) (eq super-meta standard))
        ;; a subclass of a standard metaclass may inherit from classes of the standard metaclasses
        (and (subclassp meta standard) (eq super-meta standard))
        (and (subclassp meta funcallable) (or (eq super-meta standard) (eq super-meta funcallable))))))
(defgeneric add-direct-subclass (superclass subclass)
  (:documentation "Record SUBCLASS as an immediate descendant of SUPERCLASS."))
(defmethod add-direct-subclass ((superclass class) (subclass class))
  "Append SUBCLASS unless already linked, preserving the order of existing subclasses."
  (unless (member subclass (%class-direct-subclasses superclass))
    (setf (%class-direct-subclasses superclass) (append (%class-direct-subclasses superclass) (list subclass))))
  subclass)
(defgeneric remove-direct-subclass (superclass subclass)
  (:documentation "Remove the immediate descendant link from SUPERCLASS to SUBCLASS."))
(defmethod remove-direct-subclass ((superclass class) (subclass class))
  "Drop SUBCLASS from the superclass's direct list and return SUBCLASS."
  (setf (%class-direct-subclasses superclass) (remove subclass (%class-direct-subclasses superclass)))
  subclass)
(defgeneric direct-slot-definition-class (class &rest initargs)
  (:documentation "Choose the class for a direct slot definition given its initialization arguments."))
(defmethod direct-slot-definition-class ((class class) &rest initargs)
  "Use STANDARD-DIRECT-SLOT-DEFINITION regardless of the slot options."
  (declare (ignore initargs))
  (find-class 'standard-direct-slot-definition))
(defgeneric effective-slot-definition-class (class &rest initargs)
  (:documentation "Choose the class for an effective slot after combining its direct definitions."))
(defmethod effective-slot-definition-class ((class class) &rest initargs)
  "Use STANDARD-EFFECTIVE-SLOT-DEFINITION for the merged slot."
  (declare (ignore initargs))
  (find-class 'standard-effective-slot-definition))
(defgeneric reader-method-class (class direct-slot &rest initargs)
  (:documentation "Select the method class for a reader generated from DIRECT-SLOT."))
(defmethod reader-method-class ((class class) direct-slot &rest initargs)
  "Use STANDARD-READER-METHOD independently of the slot and method initargs."
  (declare (ignore direct-slot initargs))
  (find-class 'standard-reader-method))
(defgeneric writer-method-class (class direct-slot &rest initargs)
  (:documentation "Select the method class for a writer generated from DIRECT-SLOT."))
(defmethod writer-method-class ((class class) direct-slot &rest initargs)
  "Use STANDARD-WRITER-METHOD for both explicit writers and accessor setters."
  (declare (ignore direct-slot initargs))
  (find-class 'standard-writer-method))
(defgeneric finalize-inheritance (class)
  (:documentation "Complete CLASS's inheritance information before its effective layout is used."))
(defmethod finalize-inheritance ((class class))
  "Finalize ancestors, compute precedence and install applicable slot locations and defaults; return NIL."
  (standard-finalize-inheritance class) nil)
(defmethod finalize-inheritance ((class forward-referenced-class))
  "Signal an error naming the unresolved class rather than finalizing a placeholder."
  (error "The class ~S is not defined yet." (%class-name class)))
(defgeneric compute-class-precedence-list (class)
  (:documentation "Compute a linear order of CLASS and its ancestors consistent with local precedence."))
(defmethod compute-class-precedence-list ((class class))
  "Order each class before its direct superclasses and signal an error on inconsistent constraints."
  (standard-class-precedence-order class))
(defgeneric compute-slots (class)
  (:documentation "Compute the effective slot definitions of CLASS from its class precedence list."))
(defmethod compute-slots ((class standard-class))
  "Merge direct definitions by name, introducing names from general classes first."
  (standard-compute-slots class))
(defmethod compute-slots ((class funcallable-standard-class))
  "Use the standard slot merge for callable instances, with one effective slot per name."
  (standard-compute-slots class))
(defgeneric compute-effective-slot-definition (class name direct-slot-definitions)
  (:documentation "Combine the direct definitions of NAME, most specific first, into one effective slot for CLASS."))
(defmethod compute-effective-slot-definition ((class class) name direct-slot-definitions)
  "Instantiate the selected effective slot class with merged options and retain any shared storage cell."
  (let* ((initargs (effective-slot-initargs class name direct-slot-definitions))
         (cell (getf initargs 'class-slot-cell))
         (initargs (remove-key initargs 'class-slot-cell))
         (slot (apply #'make-instance (apply #'effective-slot-definition-class class initargs) initargs)))
    (when cell (setf (%slotd-location slot) cell))
    slot))
(defgeneric compute-default-initargs (class)
  (:documentation "Compute CLASS's effective set of default initialization arguments."))
(defmethod compute-default-initargs ((class class))
  "Traverse the precedence list and keep only the most specific default for each argument name."
  (standard-compute-default-initargs class))

(defmethod shared-initialize :after ((class standard-class) slot-names &rest initargs
                                     &key direct-superclasses direct-slots direct-default-initargs documentation)
  "Update superclass links, direct slots and defaults after initializing the standard class's slots."
  (declare (ignore direct-superclasses direct-slots direct-default-initargs documentation))
  (initialize-class class (eq slot-names t) initargs))
(defmethod shared-initialize :after ((class funcallable-standard-class) slot-names &rest initargs
                                     &key direct-superclasses direct-slots direct-default-initargs documentation)
  "Process the callable class's inheritance and slot options, treating SLOT-NAMES of T as creation."
  (declare (ignore direct-superclasses direct-slots direct-default-initargs documentation))
  (initialize-class class (eq slot-names t) initargs))
(defmethod reinitialize-instance :after ((class class) &rest initargs)
  "Notify the class's dependents of the completed reinitialization with the original INITARGS."
  (apply #'update-dependents class initargs))

(defgeneric ensure-class-using-class (class name &rest arguments
                                      &key direct-default-initargs direct-slots direct-superclasses metaclass
                                      &allow-other-keys)
  (:documentation "Create or revise the class named NAME according to the existing class and requested metaclass."))
(defmethod ensure-class-using-class ((class null) name &rest arguments &key (metaclass 'standard-class) &allow-other-keys)
  "Instantiate the requested metaclass, register the new class under NAME and return it."
  (let ((class (apply #'make-instance (coerce-metaclass metaclass) :name name (class-initargs arguments))))
    (setf (find-class name) class)
    class))
(defmethod ensure-class-using-class ((class class) name &rest arguments &key (metaclass 'standard-class) &allow-other-keys)
  "Change metaclass if necessary, reinitialize the existing class and register it under NAME."
  (let ((meta (coerce-metaclass metaclass)))
    (unless (eq meta (class-of class)) (change-class class meta))
    (apply #'reinitialize-instance class (class-initargs arguments))
    (setf (find-class name) class)
    class))
(defmethod ensure-class-using-class ((class forward-referenced-class) name &rest arguments
                                     &key (metaclass 'standard-class) &allow-other-keys)
  "Resolve the forward reference in place so existing superclass links continue to denote the class."
  (change-class class (coerce-metaclass metaclass))
  (apply #'reinitialize-instance class (class-initargs arguments))
  (setf (find-class name) class)
  class)

;; slot access
(defun slot-location-or-error (object slot)
  "Refresh OBJECT's wrapper and require SLOT to have an assigned storage location."
  (check-wrapper object)
  (or (%slotd-location slot) (error "The slot ~S of ~S has no location." (%slotd-name slot) object)))
(defgeneric slot-value-using-class (class object slot)
  (:documentation "Read OBJECT's slot through its effective slot definition and the metaclass of CLASS."))
(defmethod slot-value-using-class ((class standard-class) object (slot standard-effective-slot-definition))
  "Check the wrapper and read the local or shared value, invoking SLOT-UNBOUND for the unbound marker."
  (let* ((location (slot-location-or-error object slot))
         (value (if (consp location) (cdr location) (svref (%instance-slots object) location))))
    (if (eq value (unbound-marker)) (values (slot-unbound class object (%slotd-name slot))) value)))
(defmethod slot-value-using-class ((class funcallable-standard-class) object (slot standard-effective-slot-definition))
  "Read the callable object's slot vector or shared cell and defer unbound reads to SLOT-UNBOUND."
  (let* ((location (slot-location-or-error object slot))
         (value (if (consp location) (cdr location) (svref (%instance-slots object) location))))
    (if (eq value (unbound-marker)) (values (slot-unbound class object (%slotd-name slot))) value)))
(defgeneric (setf slot-value-using-class) (new-value class object slot)
  (:documentation "Store NEW-VALUE in OBJECT's effective SLOT using CLASS's slot access protocol."))
(defun standard-set-slot-value (value object slot)
  "Write VALUE to SLOT's shared cell or local vector position and return VALUE."
  (let ((location (slot-location-or-error object slot)))
    (if (consp location) (rplacd location value) (setf (svref (%instance-slots object) location) value))
    value))
(defmethod (setf slot-value-using-class) (new-value (class standard-class) object (slot standard-effective-slot-definition))
  "Write the shared cell or local vector entry after checking the wrapper and return NEW-VALUE."
  (standard-set-slot-value new-value object slot))
(defmethod (setf slot-value-using-class) (new-value (class funcallable-standard-class) object (slot standard-effective-slot-definition))
  "Update the callable object's local slot or shared class cell and return NEW-VALUE."
  (standard-set-slot-value new-value object slot))
(defgeneric slot-boundp-using-class (class object slot)
  (:documentation "Test whether OBJECT's effective SLOT has a value without invoking SLOT-UNBOUND."))
(defun standard-slot-boundp (object slot)
  "Check SLOT's shared or local value against the unbound marker."
  (let ((location (slot-location-or-error object slot)))
    (not (eq (if (consp location) (cdr location) (svref (%instance-slots object) location)) (unbound-marker)))))
(defmethod slot-boundp-using-class ((class standard-class) object (slot standard-effective-slot-definition))
  "Compare the local vector entry or class cell value with the unbound marker."
  (standard-slot-boundp object slot))
(defmethod slot-boundp-using-class ((class funcallable-standard-class) object (slot standard-effective-slot-definition))
  "Test the callable instance's local or shared slot, counting NIL as a bound value."
  (standard-slot-boundp object slot))
(defgeneric slot-makunbound-using-class (class object slot)
  (:documentation "Make OBJECT's effective SLOT unbound through the metaclass protocol and return OBJECT."))
(defun standard-slot-makunbound (object slot)
  "Store the unbound marker in SLOT and return OBJECT."
  (standard-set-slot-value (unbound-marker) object slot)
  object)
(defmethod slot-makunbound-using-class ((class standard-class) object (slot standard-effective-slot-definition))
  "Write the unbound marker to the instance slot or shared class cell and return OBJECT."
  (standard-slot-makunbound object slot))
(defmethod slot-makunbound-using-class ((class funcallable-standard-class) object (slot standard-effective-slot-definition))
  "Clear the callable instance's local or shared slot without changing its call target."
  (standard-slot-makunbound object slot))

;; generic function initialization and invocation
(defmethod shared-initialize :after ((gf standard-generic-function) slot-names &rest initargs)
  "Apply generic function options, recompute argument precedence and refresh dispatch after slot initialization."
  (initialize-generic-function gf (eq slot-names t) initargs))
(defmethod reinitialize-instance :after ((gf generic-function) &rest initargs)
  "Pass the reinitialization arguments to each dependent of GF after the update."
  (apply #'update-dependents gf initargs))
(defgeneric ensure-generic-function-using-class (generic-function function-name
                                                 &key argument-precedence-order declarations documentation
                                                   generic-function-class lambda-list method-class
                                                   method-combination name &allow-other-keys)
  (:documentation "Create or reinitialize FUNCTION-NAME's generic function using the requested class and options."))
(defmethod ensure-generic-function-using-class ((gf null) name &rest options
                                                &key (generic-function-class 'standard-generic-function) &allow-other-keys)
  "Reject macro names, construct the requested generic function and install it as NAME's definition."
  (let* ((class (if (classp generic-function-class) generic-function-class (find-class generic-function-class)))
         (gf (progn
               (when (and (symbolp name) (macro-function name)) (error "~S names a macro." name))
               (apply #'make-instance class :name name (remove-key options :generic-function-class)))))
    (setf (fdefinition name) gf)
    gf))
(defmethod ensure-generic-function-using-class ((gf generic-function) name &rest options
                                                &key (generic-function-class nil class-p) &allow-other-keys)
  "Change GF's class only when requested, then reinitialize and return the existing function."
  (declare (ignore name))
  (when class-p
    (let ((class (if (classp generic-function-class) generic-function-class (find-class generic-function-class))))
      (unless (eq class (class-of gf)) (change-class gf class))))
  (apply #'reinitialize-instance gf (remove-key options :generic-function-class))
  gf)
(defgeneric compute-applicable-methods-using-classes (generic-function classes)
  (:documentation "Return methods ordered by specificity and a second value saying whether CLASSES suffice for dispatch."))
(defmethod compute-applicable-methods-using-classes ((gf generic-function) classes)
  "Return NIL and NIL if an EQL match may require actual arguments; otherwise return ordered methods and T."
  (applicable-methods-for-classes gf classes))
(defgeneric compute-effective-method (generic-function method-combination methods)
  (:documentation "Construct the effective method form for an ordered list of applicable METHODS."))
(defmethod compute-effective-method ((gf generic-function) method-combination methods)
  "Build the form according to the standard, short or long method combination selected for GF."
  (effective-method-form gf method-combination methods))
(defgeneric compute-discriminating-function (generic-function)
  (:documentation "Return a function that dispatches calls to GENERIC-FUNCTION."))
(defmethod compute-discriminating-function ((gf generic-function))
  "Capture GF in a variadic function that passes each argument list to the runtime dispatcher."
  (standard-discriminating-function gf))
(defgeneric make-method-lambda (generic-function method lambda-expression environment)
  (:documentation "Transform a method lambda into a method function lambda and return additional method initargs."))
(defmethod make-method-lambda ((gf generic-function) (method method) lambda-expression environment)
  "Wrap the lambda with next-method support and return an empty list of extra initargs."
  (declare (ignore environment))
  (values (standard-method-lambda lambda-expression) '()))
(defgeneric find-method-combination (generic-function method-combination-type-name method-combination-options)
  (:documentation "Resolve a method combination name and options to a combination metaobject for GENERIC-FUNCTION."))
(defmethod find-method-combination ((gf generic-function) name options)
  "Construct the standard combination or customize a registered copy, signaling on unknown names."
  (lookup-method-combination (cons name options)))
(defmethod shared-initialize :after ((method standard-method) slot-names &rest initargs)
  "Resolve the method's specializer designators to classes or interned EQL specializers."
  (declare (ignore slot-names initargs))
  (setf (%method-specializers method) (mapcar #'resolve-specializer (%method-specializers method))))

;; dependents
(defgeneric add-dependent (metaobject dependent)
  (:documentation "Register DEPENDENT to receive UPDATE-DEPENDENT notifications when METAOBJECT changes."))
(defmethod add-dependent ((metaobject class) dependent)
  "Add DEPENDENT once to the class's list of reinitialization observers."
  (pushnew dependent (%class-dependents metaobject)))
(defmethod add-dependent ((metaobject generic-function) dependent)
  "Register DEPENDENT once for generic function reinitialization and method changes."
  (pushnew dependent (%gf-dependents metaobject)))
(defgeneric remove-dependent (metaobject dependent)
  (:documentation "Stop sending METAOBJECT's change notifications to DEPENDENT."))
(defmethod remove-dependent ((metaobject class) dependent)
  "Remove DEPENDENT from the class's reinitialization observers."
  (setf (%class-dependents metaobject) (remove dependent (%class-dependents metaobject))))
(defmethod remove-dependent ((metaobject generic-function) dependent)
  "Remove DEPENDENT from the generic function's method and reinitialization observers."
  (setf (%gf-dependents metaobject) (remove dependent (%gf-dependents metaobject))))
(defgeneric map-dependents (metaobject function)
  (:documentation "Call FUNCTION once with each registered dependent of METAOBJECT."))
(defmethod map-dependents ((metaobject class) function)
  "Visit each member of the class's dependent list and return NIL."
  (dolist (d (%class-dependents metaobject)) (funcall function d)))
(defmethod map-dependents ((metaobject generic-function) function)
  "Visit the generic function's dependents in list order and return NIL."
  (dolist (d (%gf-dependents metaobject)) (funcall function d)))
(defgeneric update-dependent (metaobject dependent &rest initargs)
  (:documentation "Notify DEPENDENT of reinitialization arguments or an ADD-METHOD or REMOVE-METHOD event."))

;; lambda lists (AMOP EXTRACT-LAMBDA-LIST, EXTRACT-SPECIALIZER-NAMES)
(defun extract-lambda-list (specialized-lambda-list)
  "Remove specializers from a method lambda list and return only the plain lambda list."
  (values (method-lambda-list-parts specialized-lambda-list)))
(defun extract-specializer-names (specialized-lambda-list)
  "List required parameter specializer names in order, defaulting unspecialized ones to T."
  (let ((names '()))
    (dolist (item specialized-lambda-list (nreverse names))
      (when (member item lambda-list-keywords) (return (nreverse names)))
      (push (if (consp item) (second item) t) names))))

;; the methods above of MAKE-METHOD-LAMBDA are the runtime's own: DEFMETHOD needs no other
(dolist (m (%gf-methods (resolve-generic-function 'make-method-lambda)))
  (setf (getf (%method-plist m) :standard) t))

;;; From here on, classes and generic functions of other classes are made through the protocol.
(setq *mop-ready* t)

;;; ---- the SB-MOP package (D40): SBCL's exports from it.  The runtime's own MOP names are SB-MOP's
;;; symbols (the host's DJOS-SYSTEM imports them), so the loader made the package.

(let ((mop (or (find-package "SB-MOP") (make-package "SB-MOP" :use '()))))
  (dolist (entry '#.(cl:let ((mop-names '()))
                      (cl:do-external-symbols (mop-symbol "SB-MOP")
                        (cl:push (cl:list (cl:symbol-name mop-symbol)
                                          (cl:string= (cl:package-name (cl:symbol-package mop-symbol)) "COMMON-LISP"))
                                 mop-names))
                      (cl:sort mop-names #'cl:string< :key #'cl:car)))
    (let ((symbol (if (second entry)
                      (let ((s (find-symbol (first entry) "COMMON-LISP"))) (import (list s) mop) s)
                      (intern (first entry) mop))))
      (export (list symbol) mop)
      ;; DJOS-SYSTEM has SB-MOP's own symbols, as the host's does (clc.lisp): the runtime's sources,
      ;; read in DJOS-SYSTEM on the target, then name the same symbols as the host-compiled runtime
      (unless (or (second entry) (eq (find-symbol (first entry) "DJOS-SYSTEM") symbol))
        (shadowing-import (list symbol) "DJOS-SYSTEM")))))
