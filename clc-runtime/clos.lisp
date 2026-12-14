;;; -*- mode: lisp; -*-
;;; CLOS (CLHS 7) and the metaobject protocol (AMOP chapters 5 and 6; RUNTIME.md 2.1, D40).
;;;
;;; Every metaobject is a standard instance.  A standard instance is an instance object of three
;;; elements: its class, a simple-vector of its slot values, and its wrapper: the vector of its
;;; class's instance slot names when the slots were made.  A different wrapper in the class means
;;; the class was redefined (or its instances made obsolete) since.  A funcallable instance (a
;;; generic function) is a closure whose entry is the unit's trampoline; its element 2 is its
;;; function and elements 3-5 hold the same three things.
;;;
;;; The slots a standard metaobject class defines keep fixed positions in every subclass (the
;;; layouts below), and the runtime reads them by position.  Instances of classes whose metaclass
;;; is STANDARD-CLASS or FUNCALLABLE-STANDARD-CLASS, and generic functions whose class is
;;; STANDARD-GENERIC-FUNCTION, take internal paths for slot access and dispatch: a portable
;;; program may not specialize the protocol on those classes (AMOP 5.3.1.2), so the protocol could
;;; only reach the standard methods.  Other metaclasses and generic function classes go through
;;; the protocol generic functions.  Structure and condition types get classes on demand, from
;;; their layouts.

(in-package "DJOS-SYSTEM")

;;; ---- instances

(defun std-instance-p (x)
  "Recognize an ordinary standard instance by its class object in word zero."
  ;; element 0 is the class (an instance), where a structure has its layout (a simple-vector)
  (and (instancep x) (instancep (%object-ref x 0))))

(defun standard-object-p (x)
  "Test for either an ordinary or a funcallable standard instance."
  (or (std-instance-p x) (funcallable-instance-p x)))

(defun %instance-class (x)
  "Read the class field of either representation of a standard object."
  (if (funcallable-instance-p x) (%object-ref x 3) (%object-ref x 0)))
(defun %instance-slots (x)
  "Return X's slot vector without bringing obsolete instances up to date."
  (if (funcallable-instance-p x) (%object-ref x 4) (%object-ref x 1)))
(defun %instance-wrapper (x)
  "Read the slot-name vector identifying the layout used when X's slots were allocated."
  (if (funcallable-instance-p x) (%object-ref x 5) (%object-ref x 2)))
(defun %set-instance-class (x class)
  "Replace the class field of an ordinary or funcallable instance."
  (if (funcallable-instance-p x) (%object-set x 3 class) (%object-set x 0 class)))
(defun %set-instance-slots (x slots)
  "Install SLOTS as X's slot vector without changing its wrapper."
  (if (funcallable-instance-p x) (%object-set x 4 slots) (%object-set x 1 slots)))
(defun %set-instance-wrapper (x wrapper)
  "Record WRAPPER as the layout corresponding to X's current slots."
  (if (funcallable-instance-p x) (%object-set x 5 wrapper) (%object-set x 2 wrapper)))

(defun set-funcallable-instance-function (instance function)
  "Install FUNCTION as INSTANCE's call target and return the funcallable instance."
  (unless (funcallable-instance-p instance)
    (error 'type-error :datum instance :expected-type 'funcallable-standard-object))
  (%object-set instance 2 function)
  instance)

(defun standard-instance-access (instance location)
  "Read the instance slot at numeric LOCATION without checking for unbound values."
  (svref (%instance-slots instance) location))
(defun (setf standard-instance-access) (value instance location)
  "Store VALUE directly at LOCATION in the standard instance's slot vector."
  (setf (svref (%instance-slots instance) location) value))
(defun funcallable-standard-instance-access (instance location)
  "Fetch the raw slot at LOCATION from the funcallable instance's slot vector."
  (svref (%instance-slots instance) location))
(defun (setf funcallable-standard-instance-access) (value instance location)
  "Write VALUE to the funcallable instance slot at LOCATION and return VALUE."
  (setf (svref (%instance-slots instance) location) value))

;;; ---- the layouts of the standard metaobject classes
;;;
;;; Each slot: (name accessor initarg default).  The variable holds (index name initarg
;;; initfunction initform) for each, the indexes counted from START.

(defmacro define-metaobject-layout (variable start &rest slots)
  "Define a fixed metaobject layout and its positional readers and writers starting at START."
  (let ((index (- start 1)) (entries '()) (accessors '()))
    (dolist (s slots)
      (setq index (+ index 1))
      (push `(list ,index ',(first s) ',(third s) (lambda () ,(fourth s)) ',(fourth s)) entries)
      (push `(defun ,(second s) (x)
               "Read this metaobject slot by its fixed index without invoking the slot access protocol."
               (svref (%instance-slots x) ,index)) accessors)
      (push `(defun (setf ,(second s)) (value x)
               "Store and return VALUE at this metaobject slot's fixed index, bypassing the slot protocol."
               (setf (svref (%instance-slots x) ,index) value)) accessors))
    `(progn (defparameter ,variable (list ,@(reverse entries))
              "Fixed slot descriptors in index order: index, name, initarg, initfunction and initform.")
            ,@(reverse accessors))))

(define-metaobject-layout *specializer-layout* 0
  (%direct-methods %specializer-methods nil nil))

(define-metaobject-layout *class-layout* 1
  (%name %class-name :name nil)
  (%direct-superclasses %class-direct-superclasses nil nil)
  (%direct-subclasses %class-direct-subclasses nil nil)
  (%precedence-list %class-cpl nil nil)
  (%direct-slots %class-direct-slots nil nil)
  (%slots %class-slots nil nil)
  (%wrapper %class-wrapper nil nil)
  (%direct-default-initargs %class-direct-default-initargs nil nil)
  (%default-initargs %class-default-initargs nil nil)
  (%finalized-p %class-finalized-p nil nil)
  (%documentation %class-documentation nil nil)
  (%prototype %class-prototype-cell nil nil)
  (%dependents %class-dependents nil nil)
  (%plist %class-plist nil nil))

(define-metaobject-layout *eql-specializer-layout* 1
  (%object %eql-specializer-object :object nil))

(define-metaobject-layout *slot-definition-layout* 0
  (%name %slotd-name :name nil)
  (%initform %slotd-initform :initform nil)
  (%initfunction %slotd-initfunction :initfunction nil)
  (%initargs %slotd-initargs :initargs nil)
  (%readers %slotd-readers :readers nil)
  (%writers %slotd-writers :writers nil)
  (%allocation %slotd-allocation :allocation :instance)
  (%type %slotd-type :type t)
  (%documentation %slotd-documentation :documentation nil)
  (%location %slotd-location nil nil)
  (%allocation-class %slotd-allocation-class nil nil))

(define-metaobject-layout *method-layout* 0
  (%generic-function %method-generic-function nil nil)
  (%qualifiers %method-qualifiers :qualifiers nil)
  (%specializers %method-specializers :specializers nil)
  (%lambda-list %method-lambda-list :lambda-list nil)
  (%function %method-function :function nil)
  (%documentation %method-documentation :documentation nil)
  (%plist %method-plist nil nil))

(define-metaobject-layout *accessor-method-layout* 7
  (%slot-definition %method-slot-definition :slot-definition nil))

(define-metaobject-layout *generic-function-layout* 0
  (%name %gf-name :name nil)
  (%lambda-list %gf-lambda-list :lambda-list nil)
  (%methods %gf-methods nil nil)
  (%method-combination %gf-method-combination :method-combination nil)
  (%cache %gf-cache nil nil)
  (%cache-epoch %gf-cache-epoch nil -1)
  (%documentation %gf-documentation :documentation nil)
  (%declarations %gf-declarations :declarations nil)
  (%precedence %gf-precedence nil nil)
  (%argument-precedence-order %gf-argument-precedence-order :argument-precedence-order nil)
  (%method-class %gf-method-class :method-class nil)
  (%dependents %gf-dependents nil nil)
  (%plist %gf-plist nil nil))

(define-metaobject-layout *method-combination-layout* 0
  (%name %mc-name :name nil)
  (%operator %mc-operator :operator nil)
  (%identity %mc-identity :identity-with-one-argument nil)
  (%order %mc-order :order :most-specific-first)
  (%function %mc-function :function nil)
  (%options %mc-options :options nil))

;;; ---- the standard metaobject classes, made by hand (AMOP 5.3.1)

(defvar *dispatch-epoch* 0 "Changes when any method or class changes: caches made before are stale.")
(defvar *generic-functions* (make-hash-table :test 'eq)
  "Map TRACE wrappers to their underlying generic functions for method lookup.")
(defvar *classes* (make-hash-table :test 'eq)
  "Class metaobjects indexed by name, including unresolved forward references.")
(defvar *mop-ready* nil "True once the protocol generic functions exist: classes made after use them.")
(defvar *bootstrapping* t "True while the standard metaobject classes are made.")
(defvar *raw-objects* '() "Objects made while bootstrapping, given their wrappers at the end.")

(defparameter *bootstrap-classes*
  ;; (name metaclass superclasses layout), each class after its superclasses
  '((t built-in-class () nil)
    (function built-in-class (t) nil)
    (standard-object standard-class (t) nil)
    (funcallable-standard-object funcallable-standard-class (standard-object function) nil)
    (metaobject standard-class (standard-object) nil)
    (specializer standard-class (metaobject) *specializer-layout*)
    (class standard-class (specializer) *class-layout*)
    (built-in-class standard-class (class) nil)
    (standard-class standard-class (class) nil)
    (funcallable-standard-class standard-class (class) nil)
    (forward-referenced-class standard-class (class) nil)
    (structure-class standard-class (class) nil)
    (condition-class standard-class (class) nil)
    (eql-specializer standard-class (specializer) *eql-specializer-layout*)
    (slot-definition standard-class (metaobject) *slot-definition-layout*)
    (direct-slot-definition standard-class (slot-definition) nil)
    (effective-slot-definition standard-class (slot-definition) nil)
    (standard-slot-definition standard-class (slot-definition) nil)
    (standard-direct-slot-definition standard-class (standard-slot-definition direct-slot-definition) nil)
    (standard-effective-slot-definition standard-class (standard-slot-definition effective-slot-definition) nil)
    (method standard-class (metaobject) nil)
    (standard-method standard-class (method) *method-layout*)
    (standard-accessor-method standard-class (standard-method) *accessor-method-layout*)
    (standard-reader-method standard-class (standard-accessor-method) nil)
    (standard-writer-method standard-class (standard-accessor-method) nil)
    (method-combination standard-class (metaobject) *method-combination-layout*)
    (generic-function funcallable-standard-class (metaobject funcallable-standard-object) *generic-function-layout*)
    (standard-generic-function funcallable-standard-class (generic-function) nil))
  "Bootstrap class specifications giving name, metaclass, direct superclasses and layout variable.")

(defun %raw-object (class size)
  "Allocate a bootstrap object with SIZE empty slots and defer installing its wrapper."
  ;; a standard instance whose wrapper is set at the end of the bootstrap
  (let ((x (%make-instance-object 3)))
    (%object-set x 0 class)
    (%object-set x 1 (make-array size :initial-element nil))
    (%object-set x 2 nil)
    (push x *raw-objects*)
    x))

(defun fill-layout-defaults (object layout)
  "Initialize OBJECT's fixed slots by calling the default functions in LAYOUT."
  (dolist (entry layout object)
    (setf (svref (%instance-slots object) (first entry)) (funcall (fourth entry)))))

(defun %raw-slot-definition (class)
  "Make a bootstrap slot definition with the standard slot-definition defaults."
  (fill-layout-defaults (%raw-object class (length *slot-definition-layout*)) *slot-definition-layout*))

(let ((class-size (+ (length *specializer-layout*) (length *class-layout*))))
  ;; the class objects
  (dolist (spec *bootstrap-classes*)
    (let ((c (%raw-object nil class-size)))
      (fill-layout-defaults c *specializer-layout*)
      (fill-layout-defaults c *class-layout*)
      (setf (%class-name c) (first spec))
      (setf (gethash (first spec) *classes*) c)))
  ;; their metaclasses, superclasses and direct slots
  (let ((direct-slot-class (gethash 'standard-direct-slot-definition *classes*)))
    (dolist (spec *bootstrap-classes*)
      (let ((c (gethash (first spec) *classes*)))
        (%object-set c 0 (gethash (second spec) *classes*))
        (setf (%class-direct-superclasses c) (mapcar (lambda (n) (gethash n *classes*)) (third spec)))
        (dolist (s (%class-direct-superclasses c))
          (setf (%class-direct-subclasses s) (append (%class-direct-subclasses s) (list c))))
        (when (fourth spec)
          (setf (%class-direct-slots c)
                (mapcar (lambda (entry)
                          (let ((s (%raw-slot-definition direct-slot-class)))
                            (setf (%slotd-name s) (second entry)
                                  (%slotd-initargs s) (and (third entry) (list (third entry)))
                                  (%slotd-initform s) (fifth entry)
                                  (%slotd-initfunction s) (fourth entry))
                            s))
                        (symbol-value (fourth spec)))))))))

;;; ---- allocation

(defun allocate-standard-instance (class)
  "Finalize CLASS if needed and allocate a standard instance with all local slots unbound."
  (ensure-finalized class)
  (let ((wrapper (%class-wrapper class))
        (x (%make-instance-object 3)))
    (%object-set x 0 class)
    (%object-set x 1 (make-array (%vector-length wrapper) :initial-element (unbound-marker)))
    (%object-set x 2 wrapper)
    x))

(defun allocate-funcallable-instance (class)
  "Allocate an instance with unbound slots and a call target that signals until replaced."
  (ensure-finalized class)
  (let ((wrapper (%class-wrapper class))
        (x (%make-funcallable-instance)))
    (%object-set x 2 (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (error "The funcallable instance ~S has no function." x)))
    (%object-set x 3 class)
    (%object-set x 4 (make-array (%vector-length wrapper) :initial-element (unbound-marker)))
    (%object-set x 5 wrapper)
    x))

;;; ---- class objects

(defun subclassp (class other)
  "Test whether OTHER occurs in CLASS's precedence list, including CLASS itself."
  (and (member other (provisional-class-precedence-list class) :test #'eq) t))

(defun metaclass-is-p (class name)
  "Check whether CLASS's metaclass is the named class or one of its subclasses."
  (let ((meta (%object-ref class 0)) (target (gethash name *classes*)))
    (or (eq meta target) (subclassp meta target))))

(defun classp (x)
  "Recognize a class metaobject, including instances of user-defined metaclasses."
  (and (std-instance-p x)
       (let ((meta (%object-ref x 0)))
         (or (eq meta (gethash 'standard-class *classes*))
             (eq meta (gethash 'built-in-class *classes*))
             (eq meta (gethash 'structure-class *classes*))
             (and (std-instance-p meta) (subclassp meta (gethash 'class *classes*)))))))

(defun standard-class-p (x)
  "Test for classes with standard or funcallable standard metaclasses or their subclasses."
  ;; a class DEFCLASS can define: its metaclass is STANDARD-CLASS, FUNCALLABLE-STANDARD-CLASS or below
  (and (classp x) (or (metaclass-is-p x 'standard-class) (metaclass-is-p x 'funcallable-standard-class))))
(defun built-in-class-p (x)
  "Recognize class objects whose metaclass is or inherits from BUILT-IN-CLASS."
  (and (classp x) (metaclass-is-p x 'built-in-class)))
(defun structure-class-p (x)
  "Test whether X is a class governed by STRUCTURE-CLASS or a subclass."
  (and (classp x) (metaclass-is-p x 'structure-class)))
(defun condition-class-p (x)
  "Test whether X is a class governed by CONDITION-CLASS or a subclass."
  (and (classp x) (metaclass-is-p x 'condition-class)))
(defun forward-referenced-class-p (x)
  "Recognize a placeholder whose exact metaclass is FORWARD-REFERENCED-CLASS."
  (and (std-instance-p x) (eq (%object-ref x 0) (gethash 'forward-referenced-class *classes*))))
(defun funcallable-class-p (class)
  "Check whether CLASS uses a funcallable standard metaclass."
  (metaclass-is-p class 'funcallable-standard-class))

(defun standard-metaclass-p (class)
  "Test for an exact standard metaclass permitting direct slot access without MOP dispatch."
  ;; the slots of CLASS's instances are read without the slot access protocol
  (let ((meta (%instance-class class)))
    (or (eq meta (gethash 'standard-class *classes*)) (eq meta (gethash 'funcallable-standard-class *classes*)))))

(defun gf-object-p (x)
  "Recognize a funcallable instance of GENERIC-FUNCTION or one of its subclasses."
  (and (funcallable-instance-p x) (subclassp (%object-ref x 3) (gethash 'generic-function *classes*))))

(defun function-generic-function (f)
  "Return F's generic function, looking through registered trace wrappers, or NIL."
  (cond ((gf-object-p f) f)
        ((functionp f) (values (gethash f *generic-functions*)))
        (t nil)))

(defun methodp (x)
  "Test whether X is a standard instance belonging to the METHOD hierarchy."
  (and (std-instance-p x) (subclassp (%object-ref x 0) (gethash 'method *classes*))))
(defun eql-specializer-p (x)
  "Recognize an instance of EQL-SPECIALIZER or a subclass."
  (and (std-instance-p x) (subclassp (%object-ref x 0) (gethash 'eql-specializer *classes*))))

;;; ---- the class table

(defun find-class (name &optional (errorp t) environment)
  "Resolve NAME to a defined class; suppress missing or forward-reference errors with NIL ERRORP."
  (declare (ignore environment))
  (let ((class (and (symbolp name) (or (gethash name *classes*) (structure-class-named name)))))
    (cond ((and class (not (forward-referenced-class-p class))) class)
          (errorp (error 'simple-error :format-control "There is no class named ~S." :format-arguments (list name)))
          (t nil))))

(defun (setf find-class) (class name &optional errorp environment)
  "Associate NAME with CLASS or remove its entry for NIL, invalidating dispatch caches."
  (declare (ignore errorp environment))
  (if class (setf (gethash name *classes*) class) (remhash name *classes*))
  (setq *dispatch-epoch* (+ *dispatch-epoch* 1))
  class)

(defun find-class-or-forward (name)
  "Resolve a superclass name, registering a forward reference when it is not yet defined."
  ;; a superclass named before its DEFCLASS: a forward-referenced class until then
  (or (gethash name *classes*) (structure-class-named name)
      (let ((class (new-metaobject (gethash 'forward-referenced-class *classes*))))
        (setf (%class-name class) name)
        (setf (gethash name *classes*) class))))

(defun structure-class-named (name)
  "Return the class corresponding to NAME's structure layout, or NIL if none exists."
  (let ((layout (and (symbolp name) name (find-layout name nil))))
    (and layout (layout-class layout))))

(defun new-metaobject (class)
  "Allocate a standard metaobject with local defaults without calling MAKE-INSTANCE."
  ;; an instance of a standard metaobject class, its slots at their defaults, made without
  ;; MAKE-INSTANCE (the runtime's own classes, methods and generic functions)
  (let ((x (allocate-standard-instance class)))
    (dolist (s (%class-slots class) x)
      (let ((location (%slotd-location s)))
        (when (and (integerp location) (%slotd-initfunction s))
          (setf (svref (%instance-slots x) location) (funcall (%slotd-initfunction s))))))))

(defun new-class (metaclass-name name supers)
  "Make a named class and add it to each direct superclass's subclass list."
  (let ((class (new-metaobject (gethash metaclass-name *classes*))))
    (setf (%class-name class) name
          (%class-direct-superclasses class) supers)
    (dolist (s supers) (setf (%class-direct-subclasses s) (append (%class-direct-subclasses s) (list class))))
    class))

(defun layout-class (layout)
  "Create and finalize a layout's class on first use and cache it by name."
  ;; the class of a structure (or condition) type, made the first time it is asked for
  (let ((name (svref layout 0)))
    (or (gethash name *classes*)
        (let* ((inherits (svref layout 1))   ; the ancestors' layouts, then the layout itself
               (depth (svref layout 2))
               (parent (and (> depth 0) (svref (svref inherits (- depth 1)) 0)))
               (extras (cdr (assoc :parents (svref layout 6))))
               (supers (cond ((and parent extras) (cons parent (remove parent extras)))
                             (parent (list parent))
                             (extras extras)
                             ((eq name 'condition) (list t))
                             (t (list 'structure-object))))
               (condition-p (or (eq name 'condition) (and (> depth 0) (eq (svref (svref inherits 0) 0) 'condition))))
               (class (cond ((eq name 'logical-pathname) (new-class 'built-in-class name (list (find-class 'pathname))))
                            (condition-p (new-class 'condition-class name (mapcar #'find-class supers)))
                            (t (new-class 'structure-class name (mapcar #'find-class supers))))))
          (setf (gethash name *classes*) class)
          (finalize-class class)
          class))))

(defun built-in-class-name (x)
  "Choose X's built-in class name from its runtime representation, defaulting to T."
  (cond ((null x) 'null)
        ((consp x) 'cons)
        ((symbolp x) 'symbol)
        ((characterp x) 'character)
        ((integerp x) 'integer)
        ((floatp x) (if (double-p x) 'double-float 'single-float))
        ((rationalp x) 'ratio)
        ((complexp x) 'complex)
        ((functionp x) 'function)
        ((stringp x) 'string)
        ((bit-vector-p x) 'bit-vector)
        ((vectorp x) 'vector)
        ((arrayp x) 'array)
        ((packagep x) 'package)
        (t 't)))

(defun class-of (x)
  "Return X's class, resolving layouts and built-in representations as needed."
  (cond ((std-instance-p x) (%object-ref x 0))
        ((funcallable-instance-p x) (%object-ref x 3))
        ;; a package's slot 0 is reserved, not a layout
        ((packagep x) (find-class 'package))
        ;; a non-simple array is an ARRAY-HEADER header: its class is an array class
        ((array-header-p x) (find-class (built-in-class-name x)))
        ((and (instancep x) (simple-vector-p (%object-ref x 0))) (layout-class (%object-ref x 0)))
        (t (find-class (built-in-class-name x)))))

(defun class-name-of (x)
  "Return the name recorded on X's class."
  (%class-name (class-of x)))

(defun instance-of-class-p (x class)
  "Test whether X's direct class is CLASS or a subclass of it."
  (subclassp (class-of x) class))

(defun provisional-class-precedence-list (class)
  "Return CLASS's precedence list, computing a provisional order for unresolved ancestry."
  (cond ((%class-finalized-p class) (%class-cpl class))
        ;; a class below a forward-referenced one cannot be finalized yet: its order so far
        ((some #'forward-referenced-class-p (all-superclasses class)) (standard-class-precedence-order class))
        (t (finalize-class class) (%class-cpl class))))

;;; ---- class precedence (CLHS 4.3.5)

(defun all-superclasses (class)
  "Collect CLASS and its ancestors once each in depth-first order."
  (let ((result '()))
    (labels ((walk (c)
               (unless (member c result :test #'eq)
                 (push c result)
                 (dolist (s (%class-direct-superclasses c)) (walk s)))))
      (walk class))
    (nreverse result)))

(defun standard-class-precedence-order (class)
  "Order classes by local precedence constraints or signal an inconsistent hierarchy."
  (let* ((classes (all-superclasses class))
         (pairs '())
         (cpl '()))
    (dolist (c classes)
      (let ((previous c))
        (dolist (s (%class-direct-superclasses c))
          (push (cons previous s) pairs)
          (setq previous s))))
    (do () ((null classes) (nreverse cpl))
      (let ((candidates (remove-if (lambda (c) (find c pairs :key #'cdr :test #'eq)) classes)))
        (when (null candidates)
          (error "Inconsistent class precedence for ~S." (%class-name class)))
        (let ((next (if (null (cdr candidates))
                        (car candidates)
                        ;; the candidate with a direct subclass rightmost in the order so far
                        (dolist (c cpl (car candidates))
                          (let ((hit (find-if (lambda (k) (member k (%class-direct-superclasses c) :test #'eq))
                                              candidates)))
                            (when hit (return hit)))))))
          (push next cpl)
          (setq classes (remove next classes :test #'eq))
          (setq pairs (remove-if (lambda (p) (eq (car p) next)) pairs)))))))

;;; ---- finalization (AMOP 5.5.2): precedence list, effective slots, default initargs

(defun finalize-class (class)
  "Finalize CLASS via the inheritance protocol or its bootstrap implementation."
  ;; FINALIZE-INHERITANCE once it exists; before, the standard behaviour
  (if *mop-ready* (finalize-inheritance class) (standard-finalize-inheritance class)))

(defun ensure-finalized (class)
  "Finalize CLASS only if needed and return it."
  (unless (%class-finalized-p class) (finalize-class class))
  class)

(defun standard-finalize-inheritance (class)
  "Finalize superclasses and compute precedence, effective slots and applicable defaults."
  (dolist (s (%class-direct-superclasses class))
    (when (forward-referenced-class-p s)
      (error "The class ~S has the undefined superclass ~S." (%class-name class) (%class-name s)))
    (ensure-finalized s))
  (setf (%class-cpl class)
        (if *mop-ready* (compute-class-precedence-list class) (standard-class-precedence-order class)))
  (when (slot-bearing-class-p class)
    (let ((slots (if *mop-ready* (compute-slots class) (standard-compute-slots class))))
      (assign-slot-locations class slots)
      (setf (%class-slots class) slots))
    (setf (%class-default-initargs class)
          (if *mop-ready* (compute-default-initargs class) (standard-compute-default-initargs class))))
  (setf (%class-finalized-p class) t)
  class)

(defun slot-bearing-class-p (class)
  "Identify classes needing slot computation without recursing into bootstrap metaclasses."
  ;; STANDARD-CLASS-P, without asking the metaclass for its precedence list while the bootstrap
  ;; classes are finalized (their metaclasses are the standard ones then)
  (let ((meta (%object-ref class 0)))
    (or (eq meta (gethash 'standard-class *classes*))
        (eq meta (gethash 'funcallable-standard-class *classes*))
        (and (not *bootstrapping*) (standard-class-p class)))))

(defun standard-compute-slots (class)
  "Merge direct slots by name, ordering names from general to specific classes."
  ;; one effective slot per name, the names in the order of the most general class first
  (let ((names '()) (cpl (%class-cpl class)))
    (dolist (c (reverse cpl))
      (dolist (d (%class-direct-slots c))
        (unless (member (%slotd-name d) names) (setq names (append names (list (%slotd-name d)))))))
    (mapcar (lambda (name)
              (let ((directs (remove nil (mapcar (lambda (c) (find name (%class-direct-slots c) :key #'%slotd-name)) cpl))))
                (if *mop-ready*
                    (compute-effective-slot-definition class name directs)
                    (make-effective-slot-definition class name directs))))
            names)))

(defun effective-slot-initargs (class name directs)
  "Combine direct definitions into effective slot arguments, intersecting declared types."
  (let* ((first (first directs))
         (with-init (find-if #'%slotd-initfunction directs))
         (allocation (%slotd-allocation first))
         (types (remove t (mapcar #'%slotd-type directs))))
    (list :name name
          :initform (and with-init (%slotd-initform with-init))
          :initfunction (and with-init (%slotd-initfunction with-init))
          :initargs (remove-duplicates (mapcan (lambda (d) (copy-list (%slotd-initargs d))) directs) :from-end t)
          :allocation allocation
          :type (cond ((null types) t) ((null (cdr types)) (car types)) (t (cons 'and types)))
          :documentation (some #'%slotd-documentation directs)
          'class-slot-cell
          (and (eq allocation :class)
               ;; a class slot is shared by the class that defines it and its subclasses
               (class-slot-cell (find-if (lambda (c) (member first (%class-direct-slots c))) (%class-cpl class)) first)))))

(defun make-effective-slot-definition (class name directs)
  "Build a standard effective slot definition from the merged direct definitions."
  (let ((s (if *bootstrapping*
               (%raw-slot-definition (gethash 'standard-effective-slot-definition *classes*))
               (new-metaobject (gethash 'standard-effective-slot-definition *classes*))))
        (initargs (effective-slot-initargs class name directs)))
    (setf (%slotd-name s) name
          (%slotd-initform s) (getf initargs :initform)
          (%slotd-initfunction s) (getf initargs :initfunction)
          (%slotd-initargs s) (getf initargs :initargs)
          (%slotd-allocation s) (getf initargs :allocation)
          (%slotd-type s) (getf initargs :type)
          (%slotd-documentation s) (getf initargs :documentation)
          (%slotd-location s) (getf initargs 'class-slot-cell))
    s))

(defun class-slot-cell (owner direct)
  "Return or initialize the shared (name . value) cell of a direct class slot."
  (declare (ignore owner))
  (or (%slotd-location direct)
      (setf (%slotd-location direct)
            (cons (%slotd-name direct)
                  (if (%slotd-initfunction direct) (funcall (%slotd-initfunction direct)) (unbound-marker))))))

(defun fixed-layout-names (class)
  "Return slot names from the most specific fixed-layout class in CLASS's precedence list."
  ;; the instance slots of the most specific standard metaobject class CLASS inherits from: they
  ;; keep their positions
  (dolist (c (%class-cpl class) '())
    (when (getf (%class-plist c) :fixed-layout)
      (return (coerce (%class-wrapper c) 'list)))))

(defun assign-slot-locations (class slots)
  "Number instance slots with fixed slots first and replace the wrapper only if needed."
  ;; instance slots get positions (the fixed ones first); class slots have their shared cells
  (let* ((instance-names (mapcar #'%slotd-name (remove-if-not (lambda (s) (eq (%slotd-allocation s) :instance)) slots)))
         (fixed (fixed-layout-names class))
         (order (append fixed (remove-if (lambda (n) (member n fixed)) instance-names))))
    (dolist (s slots)
      (when (eq (%slotd-allocation s) :instance)
        (setf (%slotd-location s) (position (%slotd-name s) order))))
    (let ((old (%class-wrapper class)) (new (coerce order 'simple-vector)))
      ;; a redefinition that keeps the slots keeps the wrapper: the instances stay current
      (unless (and old (equalp old new))
        (setf (%class-wrapper class) new)))))

;;; A class slot's location is a cons: (name . value).
(defun class-slot-value-cell-p (location)
  "Distinguish shared class slot cells from numeric instance slot locations."
  (consp location))

(defun standard-compute-default-initargs (class)
  "Collect default initargs in precedence order, keeping the most specific entry per key."
  (let ((result '()))
    (dolist (c (%class-cpl class) (nreverse result))
      (dolist (d (%class-direct-default-initargs c))
        (unless (assoc (first d) result) (push d result))))))

;; the bootstrap classes are finalized, the objects made so far given their wrappers, and the
;; standard metaobject classes' slots fixed in place
(dolist (spec *bootstrap-classes*)
  (standard-finalize-inheritance (gethash (first spec) *classes*)))
(dolist (x *raw-objects*)
  (%object-set x 2 (%class-wrapper (%object-ref x 0))))
(setq *raw-objects* '())
(setq *bootstrapping* nil)
(dolist (spec *bootstrap-classes*)
  (let ((c (gethash (first spec) *classes*)))
    (when (fourth spec) (setf (%class-plist c) (list :fixed-layout t)))))

;; the other built-in classes, now that classes can be made
(defun define-class-1 (metaclass-name name supers)
  "Register and finalize a class from its metaclass name and named direct superclasses."
  (let ((class (new-class metaclass-name name (mapcar #'find-class supers))))
    (setf (gethash name *classes*) class)
    (finalize-class class)
    class))
(define-class-1 'structure-class 'structure-object '(t))
(dolist (spec '((number t) (real number) (rational real) (integer rational) (ratio rational)
                (float real) (single-float float) (double-float float) (complex number)
                (character t) (symbol t) (sequence t) (list sequence) (cons list) (null symbol list)
                (array t) (vector array sequence) (string vector) (bit-vector vector)
                (package t) (pathname t)))
  (define-class-1 'built-in-class (first spec) (rest spec)))

;;; ---- instances: slots

(defun class-for-instance (class-designator)
  "Resolve a class or class name and ensure inheritance has been finalized."
  (ensure-finalized (if (classp class-designator) class-designator (find-class class-designator))))

(defun check-wrapper (object)
  "Finalize OBJECT's class and migrate OBJECT if its wrapper is out of date."
  ;; brings an instance of a redefined class up to date
  (let ((class (%instance-class object)))
    (unless (%class-finalized-p class) (finalize-class class))
    (unless (eq (%instance-wrapper object) (%class-wrapper class))
      (update-obsolete-instance object))))

(defun update-obsolete-instance (object)
  "Move retained slots by name and notify the redefinition protocol of added and discarded slots."
  ;; the class was redefined: the slots kept move to their new places, the new ones start unbound
  ;; (then UPDATE-INSTANCE-FOR-REDEFINED-CLASS initialises them from their initforms)
  (let* ((class (%instance-class object))
         (old-names (%instance-wrapper object))
         (old-slots (%instance-slots object))
         (old-values (let ((r '()))
                       (dotimes (i (%vector-length old-names) (nreverse r))
                         (push (cons (svref old-names i) (svref old-slots i)) r))))
         (wrapper (%class-wrapper class))
         (slots (make-array (%vector-length wrapper) :initial-element (unbound-marker))))
    (%set-instance-slots object slots)
    (%set-instance-wrapper object wrapper)
    (let ((added '()) (discarded '()) (plist '()))
      (dolist (slot (%class-slots class))
        (when (eq (%slotd-allocation slot) :instance)
          (let ((old (assoc (%slotd-name slot) old-values)))
            (if old
                (setf (svref slots (%slotd-location slot)) (cdr old))
                (push (%slotd-name slot) added)))))
      (dolist (old old-values)
        (unless (let ((slot (find-slot class (car old)))) (and slot (eq (%slotd-allocation slot) :instance)))
          (push (car old) discarded)
          (unless (eq (cdr old) (unbound-marker)) (setq plist (list* (car old) (cdr old) plist)))))
      (update-instance-for-redefined-class object (nreverse added) (nreverse discarded) plist))))

(defun find-slot (class name)
  "Return the effective slot named NAME in CLASS, or NIL if absent."
  (dolist (s (%class-slots class) nil) (when (eq (%slotd-name s) name) (return s))))

(defun slot-location (object name)
  "Refresh OBJECT and find NAME's slot index, shared cell or NIL if missing."
  ;; the index of an instance slot NAME in the slot vector, or the cell of a class slot, or NIL
  (check-wrapper object)
  (let ((slot (find-slot (%instance-class object) name)))
    (and slot (%slotd-location slot))))

(defun protocol-slot (object name)
  "Return OBJECT's finalized class and the effective slot named NAME for protocol dispatch."
  ;; the class and effective slot of NAME in an object whose metaclass is not standard
  (let ((class (ensure-finalized (%instance-class object))))
    (check-wrapper object)
    (values class (find-slot class name))))

(defun slot-value (object slot-name)
  "Read a named slot, using direct access for standard metaclasses and the MOP for others."
  (cond ((not (standard-object-p object)) (structure-slot-value object slot-name))
        ((standard-metaclass-p (%instance-class object))
         (let* ((location (slot-location object slot-name))
                (value (cond ((integerp location) (svref (%instance-slots object) location))
                             ((consp location) (cdr location))
                             (t (return-from slot-value
                                  (values (slot-missing (class-of object) object slot-name 'slot-value)))))))
           (if (eq value (unbound-marker))
               (values (slot-unbound (class-of object) object slot-name))
               value)))
        (t (multiple-value-bind (class slot) (protocol-slot object slot-name)
             (if slot
                 (slot-value-using-class class object slot)
                 (values (slot-missing class object slot-name 'slot-value)))))))

(defun (setf slot-value) (new-value object slot-name)
  "Store NEW-VALUE in a named slot or invoke SLOT-MISSING, then return NEW-VALUE."
  (cond ((not (standard-object-p object)) (set-structure-slot-value object slot-name new-value))
        ((standard-metaclass-p (%instance-class object))
         (let ((location (slot-location object slot-name)))
           (cond ((integerp location) (setf (svref (%instance-slots object) location) new-value))
                 ((consp location) (rplacd location new-value))
                 (t (slot-missing (class-of object) object slot-name 'setf new-value)))
           new-value))
        (t (multiple-value-bind (class slot) (protocol-slot object slot-name)
             (if slot
                 (setf (slot-value-using-class class object slot) new-value)
                 (slot-missing class object slot-name 'setf new-value))
             new-value))))

(defun structure-slot-position (object name)
  "Find NAME's zero-based position among structure slots, or NIL if unavailable."
  ;; the slot NAME of a structure; NIL for other objects (built-in ones have no slots)
  (and (instancep object) (simple-vector-p (%object-ref object 0))
       (let ((names (svref (%object-ref object 0) 4))) (and (listp names) (position name names)))))

(defun structure-slot-value (object name)
  "Read the named structure slot or call SLOT-MISSING for a missing slot."
  (let ((i (structure-slot-position object name)))
    (if i (%object-ref object (+ i 1)) (values (slot-missing (class-of object) object name 'slot-value)))))

(defun set-structure-slot-value (object name value)
  "Write a named structure slot or call SLOT-MISSING, returning VALUE."
  (let ((i (structure-slot-position object name)))
    (if i (%object-set object (+ i 1) value) (slot-missing (class-of object) object name 'setf value))
    value))

(defun slot-boundp (object slot-name)
  "Check whether the named slot is bound, treating present structure slots as bound."
  (cond ((not (standard-object-p object))
         ;; other objects have no slots by that name (structures keep theirs by name)
         (if (structure-slot-position object slot-name)
             t
             (values (slot-missing (class-of object) object slot-name 'slot-boundp))))
        ((standard-metaclass-p (%instance-class object))
         (let ((location (slot-location object slot-name)))
           (cond ((integerp location) (not (eq (svref (%instance-slots object) location) (unbound-marker))))
                 ((consp location) (not (eq (cdr location) (unbound-marker))))
                 (t (values (slot-missing (class-of object) object slot-name 'slot-boundp))))))
        (t (multiple-value-bind (class slot) (protocol-slot object slot-name)
             (if slot
                 (and (slot-boundp-using-class class object slot) t)
                 (values (slot-missing class object slot-name 'slot-boundp)))))))

(defun slot-makunbound (object slot-name)
  "Unbind a standard object's named slot and return OBJECT; leave present structure slots alone."
  (cond ((not (standard-object-p object))
         (unless (structure-slot-position object slot-name)
           (slot-missing (class-of object) object slot-name 'slot-makunbound)))
        ((standard-metaclass-p (%instance-class object))
         (let ((location (slot-location object slot-name)))
           (cond ((integerp location) (setf (svref (%instance-slots object) location) (unbound-marker)))
                 ((consp location) (rplacd location (unbound-marker)))
                 (t (slot-missing (class-of object) object slot-name 'slot-makunbound)))))
        (t (multiple-value-bind (class slot) (protocol-slot object slot-name)
             (if slot
                 (slot-makunbound-using-class class object slot)
                 (slot-missing class object slot-name 'slot-makunbound)))))
  object)

(defun slot-exists-p (object slot-name)
  "Test whether OBJECT has a slot named SLOT-NAME regardless of its value."
  (if (standard-object-p object)
      (and (find-slot (ensure-finalized (%instance-class object)) slot-name) t)
      (and (structure-slot-position object slot-name) t)))

;;; ---- defining classes

(eval-when (:compile-toplevel)
  (defun check-defclass (slots options)
    "Check host DEFCLASS expansions for duplicate slot names, malformed options and repeated keys."
    ;; CLHS DEFCLASS: errors detected when the form is processed (signalled as PROGRAM-ERRORs)
    (let ((names (mapcar (lambda (s) (if (consp s) (car s) s)) slots)))
      (mapl (lambda (tail) (when (member (car tail) (cdr tail)) (error "Slot ~S appears twice." (car tail))))
            names))
    (dolist (spec slots)
      (when (consp spec)
        (let ((seen '()))
          (unless (evenp (length (cdr spec))) (error "Malformed slot specifier ~S." spec))
          (do ((tail (cdr spec) (cddr tail))) ((atom tail))
            (let ((key (car tail)))
              (when (and (member key '(:initform :allocation :type :documentation)) (member key seen))
                (error "Slot option ~S appears twice." key))
              (push key seen))))))
    (let ((seen '()))
      (dolist (option options)
        (unless (consp option) (error "Malformed class option ~S." option))
        (when (and (member (car option) '(:metaclass :documentation :default-initargs)) (member (car option) seen))
          (error "Class option ~S appears twice." (car option)))
        (push (car option) seen)
        (when (eq (car option) :default-initargs)
          (do ((tail (cdr option) (cddr tail))) ((atom tail))
            (when (do ((more (cddr tail) (cddr more))) ((atom more) nil)
                    (when (eq (car tail) (car more)) (return t)))
              (error "Initarg ~S appears twice in :DEFAULT-INITARGS." (car tail)))))))))

;; DEFCLASS's expander uses it on the target too
(defun signal-program-error (control &rest arguments)
  "Signal a SIMPLE-PROGRAM-ERROR with the supplied format control and arguments."
  (error 'simple-program-error :format-control control :format-arguments arguments))

(defun check-defclass (slots options)
  "Validate target DEFCLASS slot and class options, reporting malformed or duplicate entries."
  ;; CLHS DEFCLASS: errors detected when the form is processed (signalled as PROGRAM-ERRORs)
  (let ((names (mapcar (lambda (s) (if (consp s) (car s) s)) slots)))
    (mapl (lambda (tail)
            (when (member (car tail) (cdr tail)) (signal-program-error "Slot ~S appears twice." (car tail))))
          names))
  (dolist (spec slots)
    (when (consp spec)
      (let ((seen '()))
        (unless (evenp (length (cdr spec))) (signal-program-error "Malformed slot specifier ~S." spec))
        (do ((tail (cdr spec) (cddr tail))) ((atom tail))
          (let ((key (car tail)))
            (when (and (member key '(:initform :allocation :type :documentation)) (member key seen))
              (signal-program-error "Slot option ~S appears twice." key))
            (push key seen))))))
  (let ((seen '()))
    (dolist (option options)
      (unless (consp option) (signal-program-error "Malformed class option ~S." option))
      (when (and (member (car option) '(:metaclass :documentation :default-initargs)) (member (car option) seen))
        (signal-program-error "Class option ~S appears twice." (car option)))
      (push (car option) seen)
      (when (eq (car option) :default-initargs)
        (do ((tail (cdr option) (cddr tail))) ((atom tail))
          (when (do ((more (cddr tail) (cddr more))) ((atom more) nil)
                  (when (eq (car tail) (car more)) (return t)))
            (signal-program-error "Initarg ~S appears twice in :DEFAULT-INITARGS." (car tail))))))))

;;; DEFCLASS expands into ENSURE-CLASS with the canonicalized slot specifications and class
;;; options of AMOP 5.4.2: an option the standard does not name is passed on as a keyword whose
;;; value is the list of the option's arguments, a slot option likewise as its value (the list of
;;; its values when it is repeated), and the metaclass's initialization accepts it or signals an
;;; error.
(defmacro defclass (name superclasses slots &rest options)
  "Expand a class definition into an ENSURE-CLASS call with canonical slots and options."
  (check-defclass slots options)
  (let ((class-options '()) (initargs-p nil) (documentation-p nil))
    (dolist (option options)
      (case (car option)
        (:metaclass (setq class-options (list* `',(second option) :metaclass class-options)))
        (:documentation (setq documentation-p t)
                        (setq class-options (list* `',(second option) :documentation class-options)))
        (:default-initargs
         (setq initargs-p t)
         (let ((initargs '()))
           (do ((tail (cdr option) (cddr tail))) ((null tail))
             (push `(list ',(first tail) ',(second tail) (lambda () ,(second tail))) initargs))
           (setq class-options (list* `(list ,@(reverse initargs)) :direct-default-initargs class-options))))
        (t (setq class-options (list* `',(cdr option) `',(car option) class-options)))))
    (let ((slot-forms
            (mapcar (lambda (spec)
                      (let* ((spec (if (consp spec) spec (list spec)))
                             (slot-name (car spec))
                             (initargs '()) (readers '()) (writers '()) (others '())
                             (initform nil) (init-p nil) (allocation :instance) (type t) (doc nil))
                        (do ((tail (cdr spec) (cddr tail))) ((null tail))
                          (let ((value (second tail)))
                            (case (first tail)
                              (:initarg (push value initargs))
                              (:initform (setq initform value init-p t))
                              (:reader (push value readers))
                              (:writer (push value writers))
                              (:accessor (push value readers) (push `(setf ,value) writers))
                              (:allocation (setq allocation value))
                              (:type (setq type value))
                              (:documentation (setq doc value))
                              (t (let ((entry (assoc (first tail) others)))
                                   (if entry (push value (cdr entry)) (push (list (first tail) value) others)))))))
                        `(list :name ',slot-name :initargs ',initargs :readers ',(reverse readers)
                               :writers ',(reverse writers) :allocation ',allocation :type ',type :documentation ',doc
                               ,@(when init-p `(:initform ',initform :initfunction (lambda () ,initform)))
                               ,@(mapcan (lambda (o)
                                           (list `',(car o) (if (cddr o) `',(reverse (cdr o)) `',(second o))))
                                         (reverse others)))))
                    slots)))
      `(ensure-class ',name :direct-superclasses ',superclasses :direct-slots (list ,@slot-forms)
                     ,@(unless initargs-p '(:direct-default-initargs '()))
                     ,@(unless documentation-p '(:documentation 'nil))
                     ,@(reverse class-options)))))

(defun ensure-class (name &rest arguments &key &allow-other-keys)
  "Create or redefine NAME through ENSURE-CLASS-USING-CLASS, respecting proper class names."
  (let ((existing (gethash name *classes*)))
    (apply #'ensure-class-using-class
           ;; redefined only while NAME is still its proper name (CLHS DEFCLASS)
           (and existing (eq (%class-name existing) name) existing)
           name arguments)))

(defun coerce-metaclass (metaclass)
  "Accept a metaclass object or resolve its name with FIND-CLASS."
  (if (classp metaclass) metaclass (find-class metaclass)))

(defun remove-key (plist key)
  "Copy PLIST without pairs whose indicator is EQ to KEY."
  (let ((result '()))
    (do ((tail plist (cddr tail))) ((null tail) (nreverse result))
      (unless (eq (car tail) key) (push (car tail) result) (push (cadr tail) result)))))

(defun class-initargs (arguments)
  "Prepare ENSURE-CLASS options for initialization by resolving superclass designators."
  ;; ENSURE-CLASS's arguments as initialization arguments: superclass names become classes
  (let ((result '()))
    (do ((tail arguments (cddr tail))) ((null tail) (nreverse result))
      (case (car tail)
        (:metaclass)
        (:direct-superclasses
         (push :direct-superclasses result)
         (push (mapcar (lambda (s) (if (classp s) s (find-class-or-forward s))) (cadr tail)) result))
        (t (push (car tail) result) (push (cadr tail) result))))))

(defun initialize-class (class initializing arguments)
  "Update a class's superclass links, direct slots, default initargs and documentation."
  ;; what the initialization of a standard or funcallable standard class does with its
  ;; arguments (AMOP 5.4.2), beyond the slots that take them directly
  (let ((supers-p (get-properties arguments '(:direct-superclasses)))
        (slots-p (get-properties arguments '(:direct-slots)))
        (initargs-p (get-properties arguments '(:direct-default-initargs)))
        (documentation-p (get-properties arguments '(:documentation))))
    (when (or initializing supers-p)
      (let ((supers (or (getf arguments :direct-superclasses)
                        (list (find-class (if (funcallable-class-p class) 'funcallable-standard-object 'standard-object))))))
        (dolist (s supers)
          (unless (validate-superclass class s)
            (error "~S cannot be a superclass of ~S." s class)))
        (dolist (s (%class-direct-superclasses class))
          (unless (member s supers) (remove-direct-subclass s class)))
        (dolist (s supers)
          (unless (member class (%class-direct-subclasses s)) (add-direct-subclass s class)))
        (setf (%class-direct-superclasses class) supers)))
    (when (or initializing slots-p)
      (remove-accessor-methods class)
      (setf (%class-direct-slots class)
            (mapcar (lambda (plist)
                      (apply #'make-instance (apply #'direct-slot-definition-class class plist) plist))
                    (getf arguments :direct-slots)))
      (add-accessor-methods class))
    (when (or initializing initargs-p)
      (setf (%class-direct-default-initargs class) (getf arguments :direct-default-initargs)))
    (when documentation-p
      (setf (%class-documentation class) (getf arguments :documentation)))
    (invalidate-class class)
    class))

(defun invalidate-class (class)
  "Clear cached finalization state and prototypes for CLASS and its affected descendants."
  ;; after a (re)definition: the class and its subclasses are finalized again when next needed
  (setq *dispatch-epoch* (+ *dispatch-epoch* 1))
  (labels ((walk (c)
             (when (%class-finalized-p c)
               (setf (%class-finalized-p c) nil)
               (setf (%class-prototype-cell c) nil)
               (dolist (sub (%class-direct-subclasses c)) (walk sub)))))
    (setf (%class-finalized-p class) t)
    (walk class)))

(defun add-accessor-methods (class)
  "Install and record reader and writer methods requested by CLASS's direct slots."
  ;; the methods the :READER, :WRITER and :ACCESSOR slot options name (AMOP 5.4.2)
  (let ((methods '()))
    (dolist (slot (%class-direct-slots class))
      (let ((name (%slotd-name slot)))
        (dolist (reader (%slotd-readers slot))
          (let* ((gf (ensure-generic-function-definition reader :lambda-list '(object)))
                 (method (make-method-object (reader-method-class class slot)
                                              (list :qualifiers '() :specializers (list class) :lambda-list '(object)
                                                    :slot-definition slot
                                                    :function (lambda (arguments next)
                                                                (declare (ignore next))
                                                                (slot-value (car arguments) name))))))
            (add-method-to-gf gf method)
            (push method methods)))
        (dolist (writer (%slotd-writers slot))
          (let* ((gf (ensure-generic-function-definition writer :lambda-list '(new-value object)))
                 (method (make-method-object (writer-method-class class slot)
                                              (list :qualifiers '() :specializers (list (find-class t) class)
                                                    :lambda-list '(new-value object)
                                                    :slot-definition slot
                                                    :function (lambda (arguments next)
                                                                (declare (ignore next))
                                                                (setf (slot-value (second arguments) name) (first arguments)))))))
            (add-method-to-gf gf method)
            (push method methods)))))
    (setf (getf (%class-plist class) :accessor-methods) methods)))

(defun remove-accessor-methods (class)
  "Detach previously generated accessor methods and clear CLASS's record of them."
  (dolist (m (getf (%class-plist class) :accessor-methods))
    (let ((gf (%method-generic-function m)))
      (when gf (remove-method-from-gf gf m))))
  (setf (getf (%class-plist class) :accessor-methods) '()))

;;; ---- generic functions: definition

(defun required-count (lambda-list)
  "Count parameters before the first lambda-list keyword."
  (or (position-if (lambda (x) (member x lambda-list-keywords)) lambda-list) (length lambda-list)))

(defun find-generic-function (name)
  "Find NAME's generic function, including a traced one, or return NIL."
  (and (fboundp name) (function-generic-function (fdefinition name))))

(defun standard-generic-function-p (gf)
  "Test whether GF's exact class is STANDARD-GENERIC-FUNCTION."
  (eq (%instance-class gf) (gethash 'standard-generic-function *classes*)))

(defun ensure-generic-function-definition (name &rest options &key (generic-function-class nil class-p) &allow-other-keys)
  "Create or update NAME's generic function, using the protocol for custom classes."
  ;; the generic function NAME, made or brought up to date: internally for a standard generic
  ;; function, else by ENSURE-GENERIC-FUNCTION-USING-CLASS
  (let* ((existing (find-generic-function name))
         (standard (gethash 'standard-generic-function *classes*))
         (class (cond (class-p (if (classp generic-function-class) generic-function-class (find-class generic-function-class)))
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
        (setf (%gf-method-class gf) (if (classp mc) mc (find-class mc)))))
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
   gf (if (or (standard-generic-function-p gf) (not *mop-ready*))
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
  "Resolve a generic function designator, including a function wrapped by tracing."
  (cond ((gf-object-p designator) designator)
        ((functionp designator) (or (function-generic-function designator)
                                    (error "~S is not a generic function." designator)))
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
  (cond ((classp designator) designator)
        ((eql-specializer-p designator) designator)
        ((and (consp designator) (eq (car designator) 'eql)) (intern-eql-specializer (second designator)))
        (t (find-class designator))))

(defun specializer-matches-p (specializer arg)
  "Test ARG against a specializer by EQL or class membership."
  (if (eql-specializer-p specializer)
      (eql arg (%eql-specializer-object specializer))
      (instance-of-class-p arg specializer)))

(defun specializer-name (s)
  "Express S as a class name or an (EQL object) list."
  (if (eql-specializer-p s) (list 'eql (%eql-specializer-object s)) (%class-name s)))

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
                            (append plain '(&allow-other-keys))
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
    (when (and lambda-expression *mop-ready* (not (standard-generic-function-p gf)))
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

(defun standard-method-class-p (class)
  "Recognize the standard method, reader and writer classes handled internally."
  (member class (list (gethash 'standard-method *classes*) (gethash 'standard-reader-method *classes*)
                      (gethash 'standard-writer-method *classes*))))

(defun make-method-object (method-class initargs)
  "Build a method directly for standard classes or via MAKE-INSTANCE for custom classes."
  (if (or (not *mop-ready*) (standard-method-class-p method-class))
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
  (if (and (standard-generic-function-p gf) (standard-method-class-p (%instance-class method)))
      (install-method gf method)
      (add-method gf method)))

(defun remove-method-from-gf (gf method)
  "Detach METHOD from GF using the internal or generic removal protocol as appropriate."
  (if (and (standard-generic-function-p gf) (standard-method-class-p (%instance-class method)))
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

;;; ---- dispatch

(defun applicable-p (method arguments)
  "Check that ARGUMENTS supplies a matching argument for every method specializer."
  (let ((args arguments))
    (dolist (s (%method-specializers method) t)
      (when (null args) (return nil))
      (unless (specializer-matches-p s (pop args)) (return nil)))))

(defun precedence-positions (gf a b)
  "Return GF's comparison order or the shared specializer positions from left to right."
  (or (%gf-precedence gf)
      (let ((positions '()))
        (dotimes (i (min (length (%method-specializers a)) (length (%method-specializers b)))
                    (nreverse positions))
          (push i positions)))))

(defun more-specific-p (gf a b classes)
  "Decide whether A precedes B using argument order, EQL priority and class precedence."
  ;; whether method A precedes method B for arguments of CLASSES: left to right, or in the
  ;; argument precedence order
  (let ((sas (%method-specializers a)) (sbs (%method-specializers b)))
    (dolist (i (precedence-positions gf a b) nil)
      (let ((sa (nth i sas)) (sb (nth i sbs)))
        (unless (eq sa sb)
          (return (cond ((eql-specializer-p sa) t)
                        ((eql-specializer-p sb) nil)
                        (t (let ((cpl (provisional-class-precedence-list (nth i classes))))
                             (< (position sa cpl) (position sb cpl)))))))))))

(defun sort-methods (gf methods classes)
  "Stably sort a copy of METHODS by specificity for CLASSES."
  (stable-sort (copy-list methods) (lambda (a b) (more-specific-p gf a b classes))))

(defun applicable-methods-for-arguments (gf arguments)
  "Return GF's applicable methods for ARGUMENTS, most specific first."
  (sort-methods gf (remove-if-not (lambda (m) (applicable-p m arguments)) (%gf-methods gf))
                 (mapcar #'class-of arguments)))

(defun applicable-methods-for-classes (gf classes)
  "Return ordered methods and a certainty flag, declining when EQL may require actual values."
  ;; (values methods definitive): not definitive when an EQL specializer might apply
  (let ((methods '()))
    (dolist (m (%gf-methods gf))
      (let ((applicable t))
        (do ((ss (%method-specializers m) (cdr ss)) (cs classes (cdr cs))) ((or (endp ss) (endp cs)))
          (let ((s (car ss)) (c (car cs)))
            (cond ((eql-specializer-p s)
                   (when (instance-of-class-p (%eql-specializer-object s) c)
                     (return-from applicable-methods-for-classes (values '() nil)))
                   (setq applicable nil))
                  ((not (subclassp c s)) (setq applicable nil)))))
        (when applicable (push m methods))))
    (values (sort-methods gf (nreverse methods) classes) t)))

(defun dispatch-key (gf arguments)
  "Build a cache key from classes and singleton lists for matching EQL arguments."
  ;; classes of the specialized arguments; an argument an EQL specializer names stands for itself
  (let ((key '()) (args arguments))
    (dotimes (i (gf-specialized-count gf) (nreverse key))
      (when (null args) (return (nreverse key)))
      (let ((arg (pop args)))
        (push (if (eql-specialized-p gf i arg) (list arg) (class-of arg)) key)))))

(defun gf-specialized-count (gf)
  "Return the largest specializer count among GF's methods, or zero for none."
  (let ((n 0))
    (dolist (m (%gf-methods gf) n)
      (setq n (max n (length (%method-specializers m)))))))

(defun eql-specialized-p (gf position arg)
  "Test whether GF has an EQL specializer matching ARG at zero-based POSITION."
  (dolist (m (%gf-methods gf) nil)
    (let ((s (nth position (%method-specializers m))))
      (when (and (eql-specializer-p s) (eql (%eql-specializer-object s) arg)) (return t)))))

(defun check-gf-arity (gf arguments)
  "Signal a program error for argument counts outside GF's lambda-list bounds."
  ;; a call with too few or too many arguments for the generic function's lambda list
  (let ((required 0) (optional 0) (rest nil) (state :required))
    (dolist (item (%gf-lambda-list gf))
      (cond ((member item '(&rest &key &body)) (setq rest t) (return))
            ((eq item '&optional) (setq state :optional))
            ((member item lambda-list-keywords) (return))
            ((eq state :required) (setq required (+ required 1)))
            (t (setq optional (+ optional 1)))))
    (let ((n (length arguments)))
      (when (or (< n required) (and (not rest) (> n (+ required optional))))
        (error 'simple-program-error :format-control "~S called with ~D argument~:P."
                                     :format-arguments (list (%gf-name gf) n))))))

(defun dispatch-generic-function (gf arguments)
  "Check the call and invoke the cached or newly computed effective method for ARGUMENTS."
  ;; (a generic function made without a lambda list takes what its methods take)
  (when (%gf-lambda-list gf) (check-gf-arity gf arguments))
  (unless (eql (%gf-cache-epoch gf) *dispatch-epoch*)
    (setf (%gf-cache gf) '()
          (%gf-cache-epoch gf) *dispatch-epoch*))
  (let* ((key (dispatch-key gf arguments))
         (entry (assoc key (%gf-cache gf) :test #'equal)))
    (unless entry
      (if (or (standard-generic-function-p gf) (not *mop-ready*))
          (let ((methods (applicable-methods-for-arguments gf arguments)))
            (setq entry (list* key (build-effective-method gf methods) (accepted-keywords gf methods)))
            (push entry (%gf-cache gf)))
          ;; the invocation protocol (AMOP 5.4.6)
          (let ((classes (mapcar #'class-of (subseq arguments 0 (min (length arguments) (required-count (%gf-lambda-list gf)))))))
            (multiple-value-bind (methods definitive) (compute-applicable-methods-using-classes gf classes)
              (unless definitive (setq methods (compute-applicable-methods gf arguments)))
              (setq entry (list* key
                                 (if methods
                                     (emf-closure (compute-effective-method gf (%gf-method-combination gf) methods))
                                     (lambda (args) (apply #'no-applicable-method gf args)))
                                 (accepted-keywords gf methods)))
              (when definitive (push entry (%gf-cache gf)))))))
    (unless (eq (cddr entry) :any) (check-gf-keywords gf (cddr entry) arguments))
    (funcall (cadr entry) arguments)))

(defun accepted-keywords (gf methods)
  "Collect keywords accepted by GF and applicable methods, or :ANY if unrestricted."
  ;; the keywords a call may pass: the generic function's and its applicable methods' (CLHS 7.6.5);
  ;; :ANY without &KEY, or when one of them allows other keys
  (multiple-value-bind (keys key-p allow) (method-keyword-names (%gf-lambda-list gf))
    (if (or (not key-p) allow)
        :any
        (let ((all keys))
          (dolist (m methods all)
            (multiple-value-bind (method-keys method-key-p method-allow)
                (method-keyword-names (%method-lambda-list m))
              (declare (ignore method-key-p))
              (when method-allow (return :any))
              (setq all (union all method-keys))))))))

(defun check-gf-keywords (gf accepted arguments)
  "Reject unknown keywords unless the first :ALLOW-OTHER-KEYS permits them."
  (let* ((shape (lambda-list-shape (%gf-lambda-list gf)))
         (keys (nthcdr (+ (first shape) (second shape)) arguments)))
    ;; only the first :ALLOW-OTHER-KEYS counts (CLHS 3.4.1.4.1)
    (unless (do ((tail keys (cddr tail))) ((atom tail) nil)
              (when (eq (car tail) :allow-other-keys) (return (and (cdr tail) (cadr tail)))))
      (do ((tail keys (cddr tail))) ((atom tail))
        (unless (or (member (car tail) accepted) (eq (car tail) :allow-other-keys))
          (signal-program-error "~S does not accept the keyword ~S." (%gf-name gf) (car tail)))))))

(defun invoke-method (method arguments next)
  "Call an effective-method closure or pass ARGUMENTS and NEXT to a method function."
  (if (functionp method)
      (funcall method arguments)
      (funcall (%method-function method) arguments next)))

(defun check-next-method-arguments (old new next)
  "Return NEW after checking that applicable methods are unchanged when GF can be recovered."
  ;; new arguments must select the same applicable methods as the old ones (CLHS CALL-NEXT-METHOD)
  (let ((m (find-if #'methodp next)))
    (when (and m (%method-generic-function m))
      (let ((gf (%method-generic-function m)))
        (unless (equal (applicable-methods-for-arguments gf old) (applicable-methods-for-arguments gf new))
          (error 'simple-error :format-control "CALL-NEXT-METHOD with arguments ~S selects other methods than ~S."
                               :format-arguments (list new old))))))
  new)

(defun invoke-next-method (next arguments)
  "Call the next method with ARGUMENTS and the remaining chain, or report its absence."
  (if next
      (invoke-method (car next) arguments (cdr next))
      (error 'simple-error :format-control "No next method." :format-arguments '())))

;;; ---- method combination

(defvar *method-combinations* '()
  "Association list of method combination names and their prototype metaobjects.")

(defun new-method-combination (name operator identity order)
  "Create a method combination with its operator, one-argument identity flag and ordering."
  (let ((mc (new-metaobject (gethash 'method-combination *classes*))))
    (setf (%mc-name mc) name (%mc-operator mc) operator (%mc-identity mc) identity (%mc-order mc) order)
    mc))

(defun copy-metaobject (x)
  "Copy an ordinary metaobject's slot vector while sharing its class, wrapper and slot values."
  (let ((copy (%make-instance-object 3)))
    (%object-set copy 0 (%object-ref x 0))
    (%object-set copy 1 (copy-seq (%object-ref x 1)))
    (%object-set copy 2 (%object-ref x 2))
    copy))

(defun lookup-method-combination (spec)
  "Instantiate a standard or registered method combination with the requested options."
  (let* ((name (car spec))
         (entry (assoc name *method-combinations*)))
    (cond ((eq name 'standard) (new-method-combination 'standard nil nil :most-specific-first))
          (entry (let ((mc (copy-metaobject (cdr entry))))
                   (if (%mc-function mc)
                       (setf (%mc-options mc) (cdr spec))
                       (when (second spec) (setf (%mc-order mc) (second spec))))
                   mc))
          (t (error "Unknown method combination ~S." name)))))

;;; The :ARGUMENTS lambda list of a long-form method combination (CLHS 7.6.6.4): its variables, in
;;; order (supplied-p variables after theirs), and the forms they name for a generic function:
;;; arguments the generic function does not take read as NIL or the default

(eval-when (:compile-toplevel)
  (defun mc-argument-variables (lambda-list)
    "Collect host expansion variables for :ARGUMENTS, including supplied-p parameters in order."
    (let ((state :required) (variables '()))
      (dolist (p lambda-list (nreverse variables))
        (cond ((member p '(&optional &rest &body &key &whole &aux))
               (setq state (if (eq p '&body) '&rest p)))
              ((eq p '&allow-other-keys))
              ((member state '(:required &rest &whole))
               (push (if (consp p) (car p) p) variables)
               (when (eq state '&whole) (setq state :required)))
              ((eq state '&key)
               (let ((spec (if (consp p) (car p) p)))
                 (push (if (consp spec) (second spec) spec) variables)
                 (when (and (consp p) (third p)) (push (third p) variables))))
              (t (push (if (consp p) (car p) p) variables)
                 (when (and (consp p) (eq state '&optional) (third p)) (push (third p) variables))))))))
(defun mc-argument-variables (lambda-list)
  "List target method combination variables with each supplied-p name after its parameter."
  (let ((state :required) (variables '()))
    (dolist (p lambda-list (nreverse variables))
      (cond ((member p '(&optional &rest &body &key &whole &aux))
             (setq state (if (eq p '&body) '&rest p)))
            ((eq p '&allow-other-keys))
            ((member state '(:required &rest &whole))
             (push (if (consp p) (car p) p) variables)
             (when (eq state '&whole) (setq state :required)))
            ((eq state '&key)
             (let ((spec (if (consp p) (car p) p)))
               (push (if (consp spec) (second spec) spec) variables)
               (when (and (consp p) (third p)) (push (third p) variables))))
            (t (push (if (consp p) (car p) p) variables)
               (when (and (consp p) (eq state '&optional) (third p)) (push (third p) variables)))))))

(defun mc-argument-forms (gf lambda-list)
  "Build forms for reading :ARGUMENTS variables from GF's call arguments and defaults."
  (let* ((gf-lambda-list (%gf-lambda-list gf))
         (required (required-count gf-lambda-list))
         (optional (let ((tail (cdr (member '&optional gf-lambda-list))))
                     (or (position-if (lambda (x) (member x lambda-list-keywords)) tail) (length tail))))
         (more (+ required optional))
         (state :required) (i 0) (j 0) (forms '()))
    (dolist (p lambda-list (nreverse forms))
      (cond ((member p '(&optional &rest &body &key &whole &aux))
             (setq state (if (eq p '&body) '&rest p)))
            ((eq p '&allow-other-keys))
            ((eq state '&whole) (push 'effective-method-arguments forms) (setq state :required))
            ((eq state :required)
             (push (if (< i required) `(nth ,i effective-method-arguments) nil) forms)
             (setq i (+ i 1)))
            ((eq state '&optional)
             (let ((default (and (consp p) (second p))) (supplied (and (consp p) (third p))))
               (if (< j optional)
                   (let ((index (+ required j)))
                     (push `(if (nthcdr ,index effective-method-arguments) (nth ,index effective-method-arguments) ,default) forms)
                     (when supplied (push `(if (nthcdr ,index effective-method-arguments) t nil) forms)))
                   (progn (push default forms) (when supplied (push nil forms))))
               (setq j (+ j 1))))
            ((eq state '&rest) (push `(nthcdr ,more effective-method-arguments) forms))
            ((eq state '&key)
             (let* ((spec (if (consp p) (car p) p))
                    (key (if (consp spec) (car spec) (intern (symbol-name spec) "KEYWORD")))
                    (default (and (consp p) (second p))) (supplied (and (consp p) (third p))))
               (push `(getf (nthcdr ,more effective-method-arguments) ',key ,default) forms)
               (when supplied (push `(if (get-properties (nthcdr ,more effective-method-arguments) '(,key)) t nil) forms))))
            (t (push (and (consp p) (second p)) forms))))))

(defmacro define-method-combination (name &rest options)
  "Register a short operator combination or a long form that groups methods and builds a form."
  (if (and options (listp (first options)))
      ;; long form (CLHS 7.6.6.4): NAME LAMBDA-LIST (METHOD-GROUP-SPECIFIER*) [(:ARGUMENTS . LL)]
      ;; [(:GENERIC-FUNCTION VAR)] DECLARATION* FORM*
      (let* ((lambda-list (first options))
             (groups (second options))
             (body (cddr options))
             (arguments nil) (gf-var nil))
        (do () ((not (and (consp (car body)) (member (caar body) '(:arguments :generic-function)))))
          (if (eq (caar body) :arguments) (setq arguments (cdar body)) (setq gf-var (cadar body)))
          (pop body))
        (let ((argument-variables (mc-argument-variables arguments))
              (group-specs
                (mapcar (lambda (g)
                          (let ((rest (cdr g)) (patterns '()))
                            (do () ((or (null rest) (keywordp (car rest))))
                              (push (pop rest) patterns))
                            (setq patterns (nreverse patterns))
                            `(list ',(car g)
                                   ,(if (and (= (length patterns) 1) (symbolp (car patterns)) (car patterns)
                                             (not (eq (car patterns) '*)))
                                        `(function ,(car patterns))
                                        `',patterns)
                                   ,(getf rest :order :most-specific-first)
                                   ,(getf rest :required nil))))
                        groups)))
          `(progn
             (push (cons ',name
                         (let ((mc (new-method-combination ',name nil nil :most-specific-first)))
                           (setf (%mc-function mc)
                                 (lambda (%gf %methods %options)
                                   (declare (ignorable %gf))
                                   (apply (lambda ,lambda-list
                                            (let (,@(when gf-var `((,gf-var %gf))))
                                              ;; each :ARGUMENTS variable names the form that reads that argument
                                              (destructuring-bind ,argument-variables
                                                  (mc-argument-forms %gf ',arguments)
                                                (destructuring-bind ,(mapcar #'car groups)
                                                    (partition-methods %methods (list ,@group-specs))
                                                  ,@body))))
                                          %options)))
                           mc))
                   *method-combinations*)
             ',name)))
      (let ((operator (getf options :operator name))
            (identity (getf options :identity-with-one-argument nil)))
        `(progn (push (cons ',name (new-method-combination ',name ',operator ',identity :most-specific-first))
                      *method-combinations*)
                ',name))))

(defun qualifier-pattern-match-p (pattern qualifiers)
  "Match method qualifiers, allowing * to stand for a single item or the remaining tail."
  (cond ((eq pattern '*) t)
        ((null pattern) (null qualifiers))
        ((and (consp pattern) (consp qualifiers))
         (and (or (eq (car pattern) '*) (equal (car pattern) (car qualifiers)))
              (qualifier-pattern-match-p (cdr pattern) (cdr qualifiers))))
        (t nil)))

(defun partition-methods (methods specs)
  "Assign each method to its first matching group in SPECS and order each group as requested.
Signal an error for an unmatched method or an empty required group."
  (let ((groups (make-list (length specs))))
    (dolist (m methods)
      (let ((q (%method-qualifiers m)) (i 0))
        (unless (dolist (spec specs nil)
                  (when (if (functionp (second spec))
                            (funcall (second spec) q)
                            (some (lambda (p) (qualifier-pattern-match-p p q)) (second spec)))
                    (push m (nth i groups))
                    (return t))
                  (setq i (+ i 1)))
          (invalid-method-error m "The qualifiers ~S match no method group." q))))
    (let ((i 0))
      (mapcar (lambda (spec)
                (let ((group (nreverse (nth i groups))))
                  (setq i (+ i 1))
                  (when (and (fourth spec) (null group))
                    (method-combination-error "No methods in the required group ~S." (first spec)))
                  (if (eq (third spec) :most-specific-last) (reverse group) group)))
              specs))))

(defun invalid-method-error (method format-control &rest arguments)
  "Signal an error naming METHOD and formatting the reason it is invalid."
  (error "Invalid method ~S: ~?" method format-control arguments))

(defun method-combination-error (format-control &rest arguments)
  "Signal a method combination error using FORMAT-CONTROL and ARGUMENTS."
  (error "Method combination error: ~?" format-control arguments))

(defun materialize-method (m)
  "Turn a MAKE-METHOD form into a closure and leave other method designators unchanged."
  (if (and (consp m) (eq (car m) 'make-method)) (emf-closure (second m)) m))

(defun call-method-expansion (method next)
  "Expand CALL-METHOD with the effective method's argument list and materialized next methods."
  (list 'invoke-method (list 'quote (materialize-method method)) 'effective-method-arguments
        (list 'quote (mapcar #'materialize-method next))))

(defun emf-closure (form)
  "A function of the argument list that evaluates the effective method FORM."
  (eval `(lambda (effective-method-arguments)
           (declare (ignorable effective-method-arguments))
           (macrolet ((call-method (method &optional next) (call-method-expansion method next))
                      (make-method (form) (list 'quote (emf-closure form))))
             ,form))))

(dolist (op '(progn and or list append nconc max min +))
  (push (cons op (new-method-combination op op (member op '(progn and or max min +)) :most-specific-first))
        *method-combinations*))

(defun build-effective-method (gf methods)
  "Build the combined callable for METHODS, falling back to NO-APPLICABLE-METHOD if empty."
  (if (null methods)
      (lambda (args) (apply #'no-applicable-method gf args))
      (let ((mc (%gf-method-combination gf)))
        (cond ((eq (%mc-name mc) 'standard) (standard-effective-method gf methods))
              ((%mc-function mc) (emf-closure (funcall (%mc-function mc) gf methods (%mc-options mc))))
              (t (operator-effective-method gf mc methods))))))

(defun standard-method-groups (methods)
  "Return around, before, primary and after lists in call order, rejecting invalid qualifiers."
  ;; (values around before primary after), AFTER least specific first
  (let ((around '()) (before '()) (primary '()) (after '()))
    (dolist (m methods)
      (let ((q (%method-qualifiers m)))
        (cond ((null q) (push m primary))
              ((equal q '(:around)) (push m around))
              ((equal q '(:before)) (push m before))
              ((equal q '(:after)) (push m after))
              (t (invalid-method-error m "The qualifiers ~S are not valid for standard method combination." q)))))
    (values (nreverse around) (nreverse before) (nreverse primary) after)))

(defun standard-effective-method (gf methods)
  "Build a standard effective method preserving the primary values across after methods."
  (multiple-value-bind (around before primary after) (standard-method-groups methods)
    (when (null primary)
      (return-from standard-effective-method
        (lambda (args) (declare (ignore args))
          (error "No primary method for ~S." (%gf-name gf)))))
    ;; the primary method is a tail call unless :AFTER methods follow it (D46)
    (let ((main (cond ((and (null before) (null after))
                       (lambda (args) (invoke-method (car primary) args (cdr primary))))
                      ((null after)
                       (lambda (args)
                         (dolist (m before) (invoke-method m args nil))
                         (invoke-method (car primary) args (cdr primary))))
                      (t (lambda (args)
                           (dolist (m before) (invoke-method m args nil))
                           (multiple-value-prog1 (invoke-method (car primary) args (cdr primary))
                             (dolist (m after) (invoke-method m args nil))))))))
      (if around
          (lambda (args) (invoke-method (car around) args (append (cdr around) (list main))))
          main))))

(defun operator-method-groups (mc methods)
  "Return around methods and operator-qualified primaries in the requested order."
  ;; (values around primary)
  (let ((around '()) (primary '()))
    (dolist (m methods)
      (let ((q (%method-qualifiers m)))
        (cond ((equal q '(:around)) (push m around))
              ((equal q (list (%mc-name mc))) (push m primary))
              (t (invalid-method-error m "The qualifiers ~S are not valid for ~S method combination." q (%mc-name mc))))))
    (setq around (nreverse around) primary (nreverse primary))
    (values around (if (eq (%mc-order mc) :most-specific-last) (reverse primary) primary))))

(defun operator-effective-method (gf mc methods)
  "Build a short-form effective method with around methods and the optional identity shortcut."
  (multiple-value-bind (around primary) (operator-method-groups mc methods)
    (when (null primary)
      (return-from operator-effective-method
        (lambda (args) (declare (ignore args)) (error "No primary method for ~S." (%gf-name gf)))))
    (let* ((operator (%mc-operator mc))
           (main (if (and (null (cdr primary)) (%mc-identity mc))
                     (lambda (args) (invoke-method (car primary) args nil))
                     (lambda (args) (combine-operator operator primary args)))))
      (if around
          (lambda (args) (invoke-method (car around) args (append (cdr around) (list main))))
          main))))

(defun combine-operator (operator methods args)
  "Combine method results by OPERATOR, handling PROGN, AND and OR without eager evaluation."
  ;; PROGN, AND and OR call their last method as a tail call, and return all its values (D46)
  (case operator
    ((progn) (combine-progn methods args))
    ((and) (combine-and methods args))
    ((or) (combine-or methods args))
    (t (apply (fdefinition operator) (mapcar (lambda (m) (invoke-method m args nil)) methods)))))

(defun combine-progn (methods args)
  "Run METHODS sequentially and return all values from the last method."
  (if (cdr methods)
      (progn (invoke-method (car methods) args nil) (combine-progn (cdr methods) args))
      (invoke-method (car methods) args nil)))

(defun combine-and (methods args)
  "Stop on a false result or return all values of the last method."
  (if (cdr methods)
      (if (invoke-method (car methods) args nil) (combine-and (cdr methods) args) nil)
      (invoke-method (car methods) args nil)))

(defun combine-or (methods args)
  "Stop at the first true primary value or return all values from the final method."
  (if (cdr methods)
      (or (invoke-method (car methods) args nil) (combine-or (cdr methods) args))
      (invoke-method (car methods) args nil)))

(defun effective-method-form (gf mc methods)
  "Construct the effective method form for GF using MC and the applicable METHODS."
  ;; the standard COMPUTE-EFFECTIVE-METHOD: a form of CALL-METHOD and MAKE-METHOD
  (cond ((eq (%mc-name mc) 'standard)
         (multiple-value-bind (around before primary after) (standard-method-groups methods)
           (if (null primary)
               `(error "No primary method for ~S." ',(%gf-name gf))
               (let ((main (cond ((and (null before) (null after))
                                  `(call-method ,(car primary) ,(cdr primary)))
                                 ((null after)
                                  `(progn ,@(mapcar (lambda (m) `(call-method ,m)) before)
                                          (call-method ,(car primary) ,(cdr primary))))
                                 (t
                               `(multiple-value-prog1
                                    (progn ,@(mapcar (lambda (m) `(call-method ,m)) before)
                                           (call-method ,(car primary) ,(cdr primary)))
                                  ,@(mapcar (lambda (m) `(call-method ,m)) after))))))
                 (if around
                     `(call-method ,(car around) (,@(cdr around) (make-method ,main)))
                     main)))))
        ((%mc-function mc) (funcall (%mc-function mc) gf methods (%mc-options mc)))
        (t (multiple-value-bind (around primary) (operator-method-groups mc methods)
             (if (null primary)
                 `(error "No primary method for ~S." ',(%gf-name gf))
                 (let ((main (if (and (null (cdr primary)) (%mc-identity mc))
                                 `(call-method ,(car primary))
                                 `(,(%mc-operator mc) ,@(mapcar (lambda (m) `(call-method ,m)) primary)))))
                   (if around
                       `(call-method ,(car around) (,@(cdr around) (make-method ,main)))
                       main)))))))

;;; ---- dependents (AMOP 5.4.8)

(defun update-dependents (metaobject &rest initargs)
  "Notify each registered class or generic function dependent of the supplied change."
  (dolist (d (if (gf-object-p metaobject) (%gf-dependents metaobject) (%class-dependents metaobject)))
    (apply #'update-dependent metaobject d initargs)))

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
    (%object-set x 0 layout)
    (dotimes (i (length (svref layout 4))) (%object-set x (+ i 1) nil))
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
              (when (and (classp spec) (subclassp class spec))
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
  (unless (eq (and (funcallable-instance-p instance) t) (and (funcallable-class-p new-class) t))
    (error "Cannot change ~S to the class ~S." instance new-class))
  (let ((previous (if (funcallable-instance-p instance) (%make-funcallable-instance) (%make-instance-object 3)))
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
    (let ((gf (and (standard-method-p object) (%method-generic-function object))))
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

(defun standard-method-p (x)
  "Test whether X belongs to STANDARD-METHOD or one of its subclasses."
  (and (std-instance-p x) (subclassp (%object-ref x 0) (gethash 'standard-method *classes*))))

(defun print-standard-object (x stream)
  "Delegate printing X on STREAM to the PRINT-OBJECT generic function."
  (print-object x stream))

(defun print-object-method-p (x)
  "Look for a nondefault class-specialized printer for X without reentering default printing."
  ;; whether a PRINT-OBJECT method more specific than the defaults applies to the structure X
  (let ((gf (find-generic-function 'print-object)))
    (and gf (not (eq x *default-printing*))
         (some (lambda (m)
                 (let ((s (first (%method-specializers m))))
                   (and (classp s)
                        (not (member (%class-name s) '(t standard-object structure-object condition)))
                        (instance-of-class-p x s))))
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
