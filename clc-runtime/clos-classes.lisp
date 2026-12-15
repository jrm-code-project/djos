;;; -*- mode: lisp; -*-
;;; CLOS: class precedence, finalization, slot access and defining classes.
;;; Part of the CLOS runtime begun in clos.lisp.

(in-package "DJOS-SYSTEM")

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

