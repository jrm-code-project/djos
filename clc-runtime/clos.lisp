;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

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
;;;
;;; The rest follows in clos-classes (finalization, slots, DEFCLASS), clos-generics, clos-dispatch (dispatch,
;;; method combination), clos-standard (CLHS 7.7's generic functions, printing) and clos-mop (AMOP 6).

;;; ---- instances

(defun std-instance? (x)
  "Recognize an ordinary standard instance by its class object in word zero."
  ;; element 0 is the class (an instance), where a structure has its layout (a simple-vector)
  (and (instance? x) (instance? (%object-ref x 0))))

(defun standard-object? (x)
  "Test for either an ordinary or a funcallable standard instance."
  (or (std-instance? x) (funcallable-instance? x)))

(defun %instance-class (x)
  "Read the class field of either representation of a standard object."
  (if (funcallable-instance? x) (%object-ref x 3) (%object-ref x 0)))
(defun %instance-slots (x)
  "Return X's slot vector without bringing obsolete instances up to date."
  (if (funcallable-instance? x) (%object-ref x 4) (%object-ref x 1)))
(defun %instance-wrapper (x)
  "Read the slot-name vector identifying the layout used when X's slots were allocated."
  (if (funcallable-instance? x) (%object-ref x 5) (%object-ref x 2)))
(defun %set-instance-class (x class)
  "Replace the class field of an ordinary or funcallable instance."
  (if (funcallable-instance? x) (setf (%object-ref x 3) class) (setf (%object-ref x 0) class)))
(defun %set-instance-slots (x slots)
  "Install SLOTS as X's slot vector without changing its wrapper."
  (if (funcallable-instance? x) (setf (%object-ref x 4) slots) (setf (%object-ref x 1) slots)))
(defun %set-instance-wrapper (x wrapper)
  "Record WRAPPER as the layout corresponding to X's current slots."
  (if (funcallable-instance? x) (setf (%object-ref x 5) wrapper) (setf (%object-ref x 2) wrapper)))

(defun set-funcallable-instance-function (instance function)
  "Install FUNCTION as INSTANCE's call target and return the funcallable instance."
  (unless (funcallable-instance? instance)
    (error 'type-error :datum instance :expected-type 'funcallable-standard-object))
  (if (%symbol-ref 'install-advised-dispatch 1)
      (install-advised-dispatch instance function)
      (setf (%object-ref instance 2) function))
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
  (%finalized-p %class-finalized? nil nil)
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
    (setf (%object-ref x 0) class)
    (setf (%object-ref x 1) (make-array size :initial-element nil))
    (setf (%object-ref x 2) nil)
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
        (setf (%object-ref c 0) (gethash (second spec) *classes*))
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
    (setf (%object-ref x 0) class)
    (setf (%object-ref x 1) (make-array (%vector-length wrapper) :initial-element (unbound-marker)))
    (setf (%object-ref x 2) wrapper)
    x))

(defun allocate-funcallable-instance (class)
  "Allocate an instance with unbound slots and a call target that signals until replaced."
  (ensure-finalized class)
  (let ((wrapper (%class-wrapper class))
        (x (%make-funcallable-instance)))
    (setf (%object-ref x 2) (lambda (&rest arguments)
                              (declare (ignore arguments))
                              (error "The funcallable instance ~S has no function." x)))
    (setf (%object-ref x 3) class)
    (setf (%object-ref x 4) (make-array (%vector-length wrapper) :initial-element (unbound-marker)))
    (setf (%object-ref x 5) wrapper)
    x))

;;; ---- class objects

(defun subclass? (class other)
  "Test whether OTHER occurs in CLASS's precedence list, including CLASS itself."
  (and (member other (provisional-class-precedence-list class) :test #'eq) t))

(defun metaclass-is? (class name)
  "Check whether CLASS's metaclass is the named class or one of its subclasses."
  (let ((meta (%object-ref class 0)) (target (gethash name *classes*)))
    (or (eq meta target) (subclass? meta target))))

(defun class? (x)
  "Recognize a class metaobject, including instances of user-defined metaclasses."
  (and (std-instance? x)
       (let ((meta (%object-ref x 0)))
         (or (eq meta (gethash 'standard-class *classes*))
             (eq meta (gethash 'built-in-class *classes*))
             (eq meta (gethash 'structure-class *classes*))
             (and (std-instance? meta) (subclass? meta (gethash 'class *classes*)))))))

(defun standard-class? (x)
  "Test for classes with standard or funcallable standard metaclasses or their subclasses."
  ;; a class DEFCLASS can define: its metaclass is STANDARD-CLASS, FUNCALLABLE-STANDARD-CLASS or below
  (and (class? x) (or (metaclass-is? x 'standard-class) (metaclass-is? x 'funcallable-standard-class))))
(defun built-in-class? (x)
  "Recognize class objects whose metaclass is or inherits from BUILT-IN-CLASS."
  (and (class? x) (metaclass-is? x 'built-in-class)))
(defun structure-class? (x)
  "Test whether X is a class governed by STRUCTURE-CLASS or a subclass."
  (and (class? x) (metaclass-is? x 'structure-class)))
(defun condition-class? (x)
  "Test whether X is a class governed by CONDITION-CLASS or a subclass."
  (and (class? x) (metaclass-is? x 'condition-class)))
(defun forward-referenced-class? (x)
  "Recognize a placeholder whose exact metaclass is FORWARD-REFERENCED-CLASS."
  (and (std-instance? x) (eq (%object-ref x 0) (gethash 'forward-referenced-class *classes*))))
(defun funcallable-class? (class)
  "Check whether CLASS uses a funcallable standard metaclass."
  (metaclass-is? class 'funcallable-standard-class))

(defun standard-metaclass? (class)
  "Test for an exact standard metaclass permitting direct slot access without MOP dispatch."
  ;; the slots of CLASS's instances are read without the slot access protocol
  (let ((meta (%instance-class class)))
    (or (eq meta (gethash 'standard-class *classes*)) (eq meta (gethash 'funcallable-standard-class *classes*)))))

(defun gf-object? (x)
  "Recognize a funcallable instance of GENERIC-FUNCTION or one of its subclasses."
  (and (funcallable-instance? x) (subclass? (%object-ref x 3) (gethash 'generic-function *classes*))))

(defun function-generic-function (f)
  "Return F itself if it is a generic function, including when advised or traced."
  (and (gf-object? f) f))

(defun instance-of-class-named? (x name)
  "Whether X is a standard instance of the class NAME or a subclass."
  (and (std-instance? x) (subclass? (%object-ref x 0) (gethash name *classes*))))
(defun method? (x)
  "Test whether X is a standard instance belonging to the METHOD hierarchy."
  (instance-of-class-named? x 'method))
(defun eql-specializer? (x)
  "Recognize an instance of EQL-SPECIALIZER or a subclass."
  (instance-of-class-named? x 'eql-specializer))

;;; ---- the class table

(defun find-class (name &optional (errorp t) environment)
  "Resolve NAME to a defined class; suppress missing or forward-reference errors with NIL ERRORP."
  (declare (ignore environment))
  (let ((class (and (symbolp name) (or (gethash name *classes*) (structure-class-named name)))))
    (cond ((and class (not (forward-referenced-class? class))) class)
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
        ((floatp x) (if (double? x) 'double-float 'single-float))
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
  (cond ((std-instance? x) (%object-ref x 0))
        ((funcallable-instance? x) (%object-ref x 3))
        ;; a package's slot 0 is reserved, not a layout
        ((packagep x) (find-class 'package))
        ;; a non-simple array is an ARRAY-HEADER header: its class is an array class
        ((array-header? x) (find-class (built-in-class-name x)))
        ((and (instance? x) (simple-vector-p (%object-ref x 0))) (layout-class (%object-ref x 0)))
        (t (find-class (built-in-class-name x)))))

(defun class-name-of (x)
  "Return the name recorded on X's class."
  (%class-name (class-of x)))

(defun instance-of-class? (x class)
  "Test whether X's direct class is CLASS or a subclass of it."
  (subclass? (class-of x) class))

(defun provisional-class-precedence-list (class)
  "Return CLASS's precedence list, computing a provisional order for unresolved ancestry."
  (cond ((%class-finalized? class) (%class-cpl class))
        ;; a class below a forward-referenced one cannot be finalized yet: its order so far
        ((some #'forward-referenced-class? (all-superclasses class)) (standard-class-precedence-order class))
        (t (finalize-class class) (%class-cpl class))))

