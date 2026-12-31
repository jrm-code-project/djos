;;; -*- mode: lisp; -*-

(in-package "DJOS-CLC")

;;; CLC type inference (D217): the last phase before code generation, on a unit's toplevel function and
;;; the functions lifted out of it.  It changes no tree.  It finds the type of each value and decides
;;; which double-floats are kept unboxed.
;;;
;;; Types.  A VALUE-TYPE is the set of the numeric classes a value may belong to, with an interval for
;;; the integers.  Every variable, every parameter and result of a function whose callers are all known,
;;; and every BLOCK is a PLACE; its type is the union of the types of all the values that reach it.  The
;;; places start empty and the functions are walked until no place grows: the least fixed point, so what
;;; a loop does to its own variables is proved, not assumed.  Bounds that keep growing are widened.
;;;
;;; Flow.  The walk carries a STATE, a list of (variable . type) for what is known of a variable here and not
;;; everywhere: the value just assigned, or what a test proved.  It is how (DOTIMES (I N) ...) learns that
;;; I + 1 is a fixnum.  A loop starts without what is known of the variables it assigns; :DEAD is the
;;; state after an exit.
;;;
;;; Unboxing.  A place that holds nothing but double-floats can hold their bits instead of a pointer to an object.
;;; That saves an allocation where a computed double is stored, and costs one where an object is needed.
;;; Both are counted, weighted by the loops around them, and a place that would lose stays boxed.
;;;
;;; Nothing is concluded from the names of global functions except where the code generator checks the result
;;; (TRUSTED-DOUBLE?).

(defvar *infer-types* t "Whether an optimized unit infers types and leaves double-floats unboxed.")

;;; ------------------------------------------------------------------------------------------
;;; Types

(defconstant +integer-class+ 1 "Class bit of the integers.")
(defconstant +ratio-class+ 2 "Class bit of the ratios.")
(defconstant +single-class+ 4 "Class bit of the single-floats, except those below zero.")
(defconstant +negative-single-class+ 8 "Class bit of the single-floats below zero.")
(defconstant +double-class+ 16 "Class bit of the double-floats, minus zero and NaNs included, except those below zero.")
(defconstant +negative-double-class+ 32 "Class bit of the double-floats below zero.")
(defconstant +other-class+ 64 "Class bit of everything else: complex numbers and all that is no number.")

(defconstant +singles+ 12 "Class bits of all single-floats.")
(defconstant +doubles+ 48 "Class bits of all double-floats.")
(defconstant +negative-floats+ 40 "Class bits of the floats below zero.")
(defconstant +reals+ 63 "Class bits of all real numbers.")
(defconstant +all-classes+ 127 "Class bits of every object.")

(defstruct (value-type (:conc-name value-type/) (:predicate nil) (:copier nil) (:constructor make-value-type (classes &optional low high)))
  "The objects of CLASSES, a set of class bits. LOW and HIGH bound the integers among them; NIL is no bound."
  (classes 0 :read-only t) (low nil :read-only t) (high nil :read-only t))

(defparameter +no-type+ (make-value-type 0) "The type of an expression that never returns, or is not yet known to.")
(defparameter +any-type+ (make-value-type +all-classes+) "The type of every object.")
(defparameter +other-type+ (make-value-type +other-class+) "The type of what is no real number.")
(defparameter +double-type+ (make-value-type +doubles+) "The type of the double-floats.")
(defparameter +single-type+ (make-value-type +singles+) "The type of the single-floats.")

(defun integer-type (low high)
  "The type of the integers from LOW to HIGH."
  (make-value-type +integer-class+ low high))

(defconstant +index-limit+ (ash 1 48) "Above every array index: an element takes at least a byte of the address space.")

(defun type-within? (type classes)
  "True if TYPE has a value and all its values are of CLASSES."
  (and type (plusp (value-type/classes type)) (zerop (logandc2 (value-type/classes type) classes))))

(defun has-class? (type classes)
  "True if some value of TYPE may be of CLASSES."
  (not (zerop (logand (value-type/classes type) classes))))

(defun same-type? (left right)
  "Are LEFT and RIGHT the same set?"
  (or (eq left right)
      (and (= (value-type/classes left) (value-type/classes right))
           (eql (value-type/low left) (value-type/low right)) (eql (value-type/high left) (value-type/high right)))))

(defun join-types (left right)
  "The type of a value that is of LEFT or of RIGHT."
  (cond ((or (eq left right) (zerop (value-type/classes right))) left)
        ((zerop (value-type/classes left)) right)
        ((not (has-class? left +integer-class+))
         (make-value-type (logior (value-type/classes left) (value-type/classes right)) (value-type/low right) (value-type/high right)))
        ((not (has-class? right +integer-class+)) (join-types right left))
        (t (let ((a (value-type/low left)) (b (value-type/low right)) (c (value-type/high left)) (d (value-type/high right)))
             (make-value-type (logior (value-type/classes left) (value-type/classes right))
                              (and a b (min a b)) (and c d (max c d)))))))

(defun restrict-type (type classes &optional low high)
  "The values of TYPE that are of CLASSES and, if integers, from LOW to HIGH."
  (let* ((classes (logand (value-type/classes type) classes))
         (a (value-type/low type)) (b (value-type/high type))
         (low (if (and a low) (max a low) (or a low))) (high (if (and b high) (min b high) (or b high))))
    (cond ((zerop (logand classes +integer-class+)) (make-value-type classes))
          ((and low high (< high low)) (make-value-type (logandc2 classes +integer-class+)))
          (t (make-value-type classes low high)))))

(defun check-type-of-value (check)
  "The type of the values that pass CHECK, a variable's or a CHECKED node's."
  (ecase check
    ((nil) +any-type+)
    ((:fixnum :octet) (destructuring-bind (low . high) (check-bounds check) (integer-type low high)))
    (:single-float +single-type+)
    (:double-float +double-type+)))

(defun checked-type (type check)
  "TYPE's values that pass CHECK."
  (if check
      (let ((limit (check-type-of-value check)))
        (restrict-type type (value-type/classes limit) (value-type/low limit) (value-type/high limit)))
      type))

(defun literal-type (x)
  "The type of the literal X."
  (typecase x
    (integer (integer-type x x))
    (ratio (make-value-type +ratio-class+))
    (single-float (make-value-type (if (< x 0) +negative-single-class+ +single-class+)))
    (double-float (make-value-type (if (< x 0) +negative-double-class+ +double-class+)))
    (t +other-type+)))

(defun may-be-negative? (type)
  "May a value of TYPE, a real number, be below zero?"
  (or (has-class? type (logior +ratio-class+ +negative-floats+))
      (and (has-class? type +integer-class+) (or (null (value-type/low type)) (minusp (value-type/low type))))))

(defun interval-arithmetic (op a b)
  "The bounds of the integer results of OP, + - or *, on the integers of the types A and B, as two values."
  (let ((a-low (value-type/low a)) (a-high (value-type/high a)) (b-low (value-type/low b)) (b-high (value-type/high b)))
    (flet ((combine (function x y) (and x y (funcall function x y))))
      (ecase op
        (+ (values (combine #'+ a-low b-low) (combine #'+ a-high b-high)))
        (- (values (combine #'- a-low b-high) (combine #'- a-high b-low)))
        (* (cond ((and a-low a-high b-low b-high)
                  (let ((products (list (* a-low b-low) (* a-low b-high) (* a-high b-low) (* a-high b-high))))
                    (values (apply #'min products) (apply #'max products))))
                 ((and a-low b-low (<= 0 a-low) (<= 0 b-low)) (values (* a-low b-low) nil))
                 (t (values nil nil))))))))

(defun arithmetic-type (op a b &optional square?)
  "The type of OP, + - * or /, on values of the types A and B, by the rules of float contagion. With SQUARE?, both
operands are the same value. An error leaves no value, so only numbers count as operands."
  (cond ((or (zerop (value-type/classes a)) (zerop (value-type/classes b))) +no-type+)
        ;; a complex number, whose sums may even be exact and real
        ((or (has-class? a +other-class+) (has-class? b +other-class+)) +any-type+)
        (t
         (let ((classes 0) (low nil) (high nil)
               (exact (logior +integer-class+ +ratio-class+)))
           (when (and (has-class? a exact) (has-class? b exact))
             (setf classes (if (and (not (eq op '/)) (type-within? a (logandc2 +reals+ +ratio-class+)) (type-within? b (logandc2 +reals+ +ratio-class+)))
                               +integer-class+
                               exact))
             (when (= classes +integer-class+) (multiple-value-setq (low high) (interval-arithmetic op a b))))
           (let ((sign (if (ecase op
                             (- t)
                             (+ (or (may-be-negative? a) (may-be-negative? b)))
                             ((* /) (and (not square?) (or (may-be-negative? a) (may-be-negative? b)))))
                           -1
                           (lognot +negative-floats+))))
             (when (or (has-class? a +doubles+) (has-class? b +doubles+))
               (setf classes (logior classes (logand +doubles+ sign))))
             (when (or (and (has-class? a +singles+) (has-class? b (logandc2 +reals+ +doubles+)))
                       (and (has-class? b +singles+) (has-class? a (logandc2 +reals+ +doubles+))))
               (setf classes (logior classes (logand +singles+ sign)))))
           (make-value-type classes low high)))))

;;; ------------------------------------------------------------------------------------------
;;; Places

(defstruct (place (:conc-name place/) (:predicate nil) (:copier nil) (:constructor make-place (&optional (type +no-type+))))
  "What holds the values of a variable, a parameter, a function's result or a block: the TYPE of those found so far and how
often it has GROWN. RAW? is true if it holds unboxed double-floats. BLOCKED? forbids that; GAIN and COST estimate the
instructions that keeping them saves and spends."
  (type +no-type+) (grown 0) (raw? nil) (blocked? nil) (gain 0) (cost 0))

(defvar *places-grown* nil "True when a place has grown in the current walk over the unit.")

(defparameter *widening-delay* 3 "How often a place's bounds may grow before they are widened.")

(defun widened-bound (bound limits outside?)
  "The first of LIMITS that BOUND is not OUTSIDE? of, or NIL."
  (find-if-not (lambda (limit) (funcall outside? bound limit)) limits))

(defun note-value (place type)
  "Values of TYPE reach PLACE."
  (let* ((old (place/type place)) (new (join-types old type)))
    (unless (same-type? old new)
      (when (> (incf (place/grown place)) *widening-delay*)
        (let ((low (value-type/low new)) (high (value-type/high new)) (fixnums (check-bounds :fixnum)))
          (setf new (make-value-type (value-type/classes new)
                                     (and low (if (eql low (value-type/low old)) low (widened-bound low (list 0 (car fixnums)) #'<)))
                                     (and high (if (eql high (value-type/high old)) high (widened-bound high (list 255 (cdr fixnums)) #'>)))))))
      (setf (place/type place) new *places-grown* t))))

(defun var-raw? (var)
  "Does VAR's frame slot hold an unboxed double-float?"
  (and (var/place var) (place/raw? (var/place var))))

(defun result-raw? (fn)
  "Does the known function FN return an unboxed double-float?"
  (and (fn/result fn) (place/raw? (fn/result fn))))

(defun parameter-place (fn index)
  "The place of the argument INDEX of FN, or NIL if not all its callers are known."
  (nth index (fn/parameters fn)))

(defun parameter-raw? (fn index)
  "Is the argument INDEX of FN passed as an unboxed double-float?"
  (let ((place (parameter-place fn index))) (and place (place/raw? place))))

;;; ------------------------------------------------------------------------------------------
;;; States

(defun state-type (var state)
  "The type of VAR's value in STATE."
  (let ((known (assoc var state)))
    (cond (known (cdr known))
          ((var/place var) (place/type (var/place var)))
          ;; a version, before the walk gets to what gives it a value
          ((var/home var) +no-type+)
          (t +any-type+))))

(defun version-place (var)
  "The place of VAR, a version or a home, made here if need be: no binding makes a version's."
  (or (var/place var) (setf (var/place var) (make-place))))

(defun share-place (version home)
  "The place of HOME holds what that of VERSION does, if types were inferred."
  (when (var/place version)
    (let ((place (version-place home)))
      (setf (place/type place) (join-types (place/type place) (place/type (var/place version)))))))

(defun trackable? (var)
  "Can only code the walk follows assign VAR? A closure or lifted function may assign one kept in a value cell."
  (not (or (var-boxed? var) (var/shared var) (var/special var))))

(defun know (var type state)
  "STATE, with VAR's value known to be of TYPE."
  (if (or (eq state :dead) (not (trackable? var)))
      state
      (acons var type (remove var state :key #'car))))

(defun forget (vars state)
  "STATE without what is known of VARS."
  (if (or (eq state :dead) (null vars) (null state))
      state
      (remove-if (lambda (entry) (member (car entry) vars)) state)))

(defun join-states (left right)
  "What is known where the flows of LEFT and RIGHT meet."
  (cond ((or (eq left right) (eq right :dead)) left)
        ((eq left :dead) right)
        (t (mapcan (lambda (entry)
                     (let ((other (assoc (car entry) right)))
                       (and other (list (cons (car entry) (join-types (cdr entry) (cdr other)))))))
                   left))))

(defvar *assigned-in* nil "NODE -> the variables assigned in it, for the loops and exits asked about.")

(defun assigned-in (node)
  "The variables NODE assigns that a state may know something of."
  (multiple-value-bind (vars known?) (gethash node *assigned-in*)
    (if known?
        vars
        (let ((vars '()))
          (labels ((walk (node)
                     (when (and (set-node? node) (trackable? (set-node/var node))) (pushnew (set-node/var node) vars))
                     (map-children #'walk node)))
            (walk node))
          (setf (gethash node *assigned-in*) vars)))))

(defun after-loss (node state)
  "What of STATE, that before NODE, still holds after NODE was left at some unknown point."
  (if (consp state) (forget (assigned-in node) state) state))

;;; ------------------------------------------------------------------------------------------
;;; Inference

(defvar *typed-fn* nil "The function whose body the inference is walking.")
(defvar *recording-types* nil "True in the last walk, which leaves each node's type in the node.")

(defun node-type (node)
  "The type of NODE's primary value, after inference."
  (cond ((const-node? node) (literal-type (const-node/value node)))
        ((node/type node))
        ((checked-node? node) (check-type-of-value (checked-node/check node)))
        (t +any-type+)))

(defun double-node? (node)
  "Is NODE's value certainly a double-float?"
  (type-within? (node-type node) +doubles+))

(defun trusted-double? (name types)
  "Does the standard function NAME return a double-float for arguments of TYPES? The code generator checks that it did."
  (case name
    ((sin cos tan sinh cosh tanh exp signum random) (and (= (length types) 1) (type-within? (first types) +doubles+)))
    (atan (and (<= 1 (length types) 2) (every (lambda (type) (type-within? type +reals+)) types)
               (some (lambda (type) (type-within? type +doubles+)) types)))
    ((max min) (and types (every (lambda (type) (type-within? type +doubles+)) types)))))

(defun gcall-type (name args types)
  "The type of a call of the global function NAME with ARGS, of TYPES. Only the results of FLOAT-OPERATORs, which are
computed in place, and those the code generator checks are known."
  (let ((type (first types)))
    (cond ((unary-float-operation name args)
           (destructuring-bind (operation format) (unary-float-operation name args)
             (cond ((zerop (value-type/classes type)) +no-type+)
                   ((and (eq operation :convert) (type-within? type +reals+))
                    (let ((negative? (may-be-negative? type)))
                      (make-value-type (if (eq format :double-float)
                                           (if negative? +doubles+ +double-class+)
                                           (if negative? +singles+ +single-class+)))))
                   ((not (or (type-within? type +doubles+) (type-within? type +singles+))) +any-type+)
                   (t (ecase operation
                        (:negate (make-value-type (if (type-within? type +doubles+) +doubles+ +singles+)))
                        (:absolute (make-value-type (if (type-within? type +doubles+) +double-class+ +single-class+)))
                        (:root (if (may-be-negative? type) +any-type+ type)))))))
          ((trusted-double? name types) (if (eq name 'exp) (make-value-type +double-class+) +double-type+))
          ;; ERROR never returns
          ((eq name 'error) +no-type+)
          (t +any-type+))))

(defun same-variable? (left right)
  "Do the nodes LEFT and RIGHT read one variable, with nothing between them that could assign it?"
  (and (ref-node? left) (ref-node? right) (eq (ref-node/var left) (ref-node/var right))))

(defun logical-type (name a b)
  "The type of LOGAND, LOGIOR or LOGXOR on integers of the types A and B."
  (flet ((natural? (type) (and (type-within? type +integer-class+) (value-type/low type) (<= 0 (value-type/low type)))))
    (cond ((and (eq name 'logand) (or (natural? a) (natural? b)))
           (let ((limits (append (and (natural? a) (value-type/high a) (list (value-type/high a)))
                                 (and (natural? b) (value-type/high b) (list (value-type/high b))))))
             (integer-type 0 (and limits (apply #'min limits)))))
          ((and (natural? a) (natural? b) (value-type/high a) (value-type/high b))
           (integer-type 0 (1- (ash 1 (integer-length (max (value-type/high a) (value-type/high b)))))))
          (t (make-value-type +integer-class+)))))

(defun prim-type (name args types)
  "The type of the primitive NAME on ARGS, of TYPES."
  (case name
    ((+ - * /) (arithmetic-type name (first types) (second types) (same-variable? (first args) (second args))))
    ((logand logior logxor) (logical-type name (first types) (second types)))
    (lognot (make-value-type +integer-class+))
    ((djos-system::%octet-ref djos-system::%mem-ref8) (integer-type 0 255))
    (djos-system::%mem-ref16 (integer-type 0 65535))
    ((djos-system::%mem-ref32 djos-system::%single-bits) (integer-type 0 4294967295))
    (char-code (integer-type 0 2147483647))
    ((djos-system::%fx+ djos-system::%fx- djos-system::%fx* djos-system::%fx-and djos-system::%double-to-fixnum)
     (check-type-of-value :fixnum))
    ((djos-system::%d+ djos-system::%d- djos-system::%d* djos-system::%d/ djos-system::%dsqrt djos-system::%fixnum-to-double
      djos-system::%single-to-double)
     +double-type+)
    ((djos-system::%double-to-single djos-system::%make-single) +single-type+)
    ((< > <= >= = eq eql null not consp listp numberp characterp functionp cons) +other-type+)
    (djos-system::%arg
     (let ((place (and (const-node? (first args)) (parameter-place *typed-fn* (const-node/value (first args))))))
       (if place (place/type place) +any-type+)))
    ;; its primary value; without one, NIL
    (values (if types (first types) +other-type+))
    (t +any-type+)))

(defun infer-all (nodes state)
  "Infer NODES in order from STATE. Return their types and the state after them."
  (let ((types '()))
    (dolist (node nodes (values (nreverse types) state))
      (multiple-value-bind (type after) (infer node state)
        (push type types)
        (setf state after)))))

(defun infer (node state)
  "The type of NODE's primary value when evaluated in STATE, and the state after it."
  (multiple-value-bind (type after) (infer-node node state)
    (when (and *recording-types* (not (eq state :dead)) (or (ref-node? node) (not (immutable-leaf? node))))
      ;; a leaf may occur in several places
      (setf (node/type node) (if (node/type node) (join-types (node/type node) type) type)))
    (values type after)))

(defparameter *indexed-primitives*
  '((svref 1) (djos-system::%aref1 1) (djos-system::%svset 1) (djos-system::%set-aref1 2) (djos-system::%aref2 1 2)
    (djos-system::%set-aref2 2 3))
  "Primitives that return only if some of their arguments, at these positions, are valid array indexes.")

(defun know-indexes (name args types state)
  "STATE after the primitive NAME returned for ARGS, of TYPES: the variables it used as array indexes were such."
  (dolist (position (rest (assoc name *indexed-primitives*)) state)
    (let ((arg (nth position args)))
      ;; the later arguments' evaluation may have assigned it
      (when (and (ref-node? arg) (every #'movable? args))
        (setf state (know (ref-node/var arg) (restrict-type (nth position types) +integer-class+ 0 +index-limit+) state))))))

(defun infer-bindings (vars types body state)
  "Infer BODY with VARS bound to values of TYPES."
  (mapc (lambda (var type)
          (let ((type (checked-type (if (var/shared var) +any-type+ type) (var/check var)))
                (place (or (var/place var) (setf (var/place var) (make-place)))))
            ;; other functions may assign one whose value cell they are given
            (unless (eq state :dead) (note-value place type))
            (when (var/assigned var) (setf state (know var type state)))))
        vars types)
  (multiple-value-bind (type after) (infer body state)
    (values type (forget vars after))))

(defun values-call? (node)
  "Is NODE a call of VALUES, whose values are known one by one?"
  (and (prim-node? node) (eq (prim-node/name node) 'values)))

(defun infer-node (node state)
  "INFER without recording the type."
  (case (node/kind node)
    (:const (values (literal-type (const-node/value node)) state))
    (:ref (values (if (eq state :dead) +no-type+ (state-type (ref-node/var node) state)) state))
    ((:ltv-ref :value-cell :gref :gfun) (values +any-type+ state))
    (:closure
     (let ((*typed-fn* (closure-node/fn node)))
       ;; it may run at any time: only what holds of variables never assigned is known in it
       (infer (fn/body *typed-fn*) (if (consp state) (remove-if (lambda (entry) (var/assigned (car entry))) state) state)))
     (values +any-type+ state))
    (:set
     (multiple-value-bind (type after) (infer (set-node/value node) state)
       (let* ((var (set-node/var node)) (type (checked-type type (var/check var))))
         (when (var/home var) (version-place var))
         (when (and (var/place var) (not (eq after :dead))) (note-value (var/place var) type))
         (values type (know var type after)))))
    (:pass
     (multiple-value-bind (type after) (infer (pass-node/form node) state)
       (mapc (lambda (parameter argument)
               (let ((type (infer argument after)))
                 (unless (eq after :dead) (note-value (version-place parameter) type))))
             (pass-node/parameters node) (pass-node/arguments node))
       (values type after)))
    (:checked
     (multiple-value-bind (type after) (infer (checked-node/value node) state)
       (values (checked-type type (checked-node/check node)) after)))
    (:if
     (multiple-value-bind (then-state else-state) (infer-test (if-node/test node) state)
       (multiple-value-bind (then then-after) (infer (if-node/then node) then-state)
         (multiple-value-bind (else else-after) (infer (if-node/else node) else-state)
           (values (cond ((eq then-after :dead) else) ((eq else-after :dead) then) (t (join-types then else)))
                   (join-states then-after else-after))))))
    (:seq
     (multiple-value-bind (types after) (infer-all (seq-node/nodes node) state)
       (values (car (last types)) after)))
    (:bind
     (multiple-value-bind (types after) (infer-all (bind-node/inits node) state)
       (infer-bindings (bind-node/vars node) types (bind-node/body node) after)))
    (:mvbind
     (let ((form (mvbind-node/form node)) (vars (mvbind-node/vars node)))
       (multiple-value-bind (types after)
           (if (values-call? form)
               (infer-all (prim-node/args form) state)
               (values (mapcar (constantly +any-type+) vars) (nth-value 1 (infer form state))))
         (infer-bindings vars (mapcar (lambda (var) (declare (ignore var)) (if types (pop types) +other-type+)) vars)
                         (mvbind-node/body node) after))))
    (:kcall
     (multiple-value-bind (types after) (infer-all (kcall-node/args node) state)
       (let ((fn (kcall-node/fn node)))
         (unless (eq after :dead)
           (mapc (lambda (place type) (note-value place type)) (fn/parameters fn) types))
         (values (if (fn/result fn) (place/type (fn/result fn)) +any-type+) after))))
    (:gcall
     (multiple-value-bind (types after) (infer-all (gcall-node/args node) state)
       (let ((type (gcall-type (gcall-node/name node) (gcall-node/args node) types)))
         (values type (if (eq (gcall-node/name node) 'error) :dead after)))))
    (:prim
     (multiple-value-bind (types after) (infer-all (prim-node/args node) state)
       (values (prim-type (prim-node/name node) (prim-node/args node) types)
               (know-indexes (prim-node/name node) (prim-node/args node) types after))))
    (:block
     (let ((place (or (blk/place (block-node/blk node)) (setf (blk/place (block-node/blk node)) (make-place)))))
       (multiple-value-bind (type after) (infer (block-node/body node) state)
         (unless (eq after :dead) (note-value place type))
         (values (place/type place) (join-states (after-loss node state) after)))))
    (:return
     (multiple-value-bind (type after) (infer (return-node/value node) state)
       (let ((place (blk/place (return-node/blk node))))
         (when (and place (not (eq after :dead))) (note-value place type)))
       (values +no-type+ :dead)))
    (:go (values +no-type+ :dead))
    (:throw (infer-all (list (throw-node/tag node) (throw-node/value node)) state) (values +no-type+ :dead))
    (:tagbody
     (let ((entry (after-loss node state)))
       (dolist (item (tagbody-node/items node))
         (setf state (if (tag? item) entry (nth-value 1 (infer item state)))))
       (values +other-type+ state)))
    (:catch
     (multiple-value-bind (type inside) (infer (catch-node/tag node) state)
       (declare (ignore type))
       (infer (catch-node/body node) inside)
       (values +any-type+ (after-loss node inside))))
    (:uwp
     (multiple-value-bind (type after) (infer (uwp-node/protected node) state)
       (infer (uwp-node/cleanup node) (after-loss (uwp-node/protected node) state))
       (values type (after-loss (uwp-node/cleanup node) after))))
    (:mvprog1
     (multiple-value-bind (types after) (infer-all (list (mvprog1-node/form node) (mvprog1-node/body node)) state)
       (values (first types) after)))
    (:loop-head (infer (loop-head-node/body node) state))
    ((:call :mvcall :progv :gset :ltv-init)
     (map-children (lambda (child) (setf state (nth-value 1 (infer child state)))) node)
     (values +any-type+ state))
    (t (error "CLC inference: no rule for ~S" (node/kind node)))))

;;; Tests.  The state after a test depends on its outcome.

(defun mirrored (comparison)
  "The comparison that holds of its operands exchanged when COMPARISON holds."
  (ecase comparison (< '>) (> '<) (<= '>=) (>= '<=) (= '=)))

(defun negated (comparison)
  "The comparison that holds of real numbers when COMPARISON does not, or NIL. A NaN satisfies neither, which
the classes of VALUE-TYPE allow for."
  (ecase comparison (< '>=) (> '<=) (<= '>) (>= '<) (= nil)))

(defun never-negative? (node type)
  "Is NODE's value, of TYPE, a number and not below zero, so that what compares above it is not either? A computed float
might be a NaN, above which the runtime's comparisons find everything, so a float must be a constant."
  (and (type-within? type (if (const-node? node) +reals+ +integer-class+)) (not (may-be-negative? type))))

(defun compared-type (type comparison limit positive?)
  "The values of TYPE that may satisfy COMPARISON with one of LIMIT, which is NEVER-NEGATIVE? if POSITIVE?."
  (let ((low (and (type-within? limit +integer-class+) (value-type/low limit)))
        (high (and (type-within? limit +integer-class+) (value-type/high limit)))
        (above (if positive? (logandc2 +reals+ +negative-floats+) +reals+)))
    (case comparison
      (< (restrict-type type +reals+ nil (and high (1- high))))
      (<= (restrict-type type +reals+ nil high))
      (> (restrict-type type above (and low (1+ low))))
      (>= (restrict-type type above low))
      (= (restrict-type type +all-classes+ low high)))))

(defun know-comparison (comparison args types state)
  "STATE where COMPARISON holds of ARGS, of TYPES."
  (destructuring-bind ((left right) (left-type right-type)) (list args types)
    (flet ((note (node type comparison other limit state)
             (if (ref-node? node)
                 (know (ref-node/var node) (compared-type type comparison limit (never-negative? other limit)) state)
                 state)))
      (if (null comparison)
          state
          (note left left-type comparison right right-type
                (note right right-type (mirrored comparison) left left-type state))))))

(defun infer-test (node state)
  "Infer NODE, the test of an IF. Return the states in which it is true and false."
  (flet ((unknown () (let ((after (nth-value 1 (infer node state)))) (values after after)))
         (record (type) (when (and *recording-types* (not (eq state :dead))) (setf (node/type node) type))))
    (cond ((const-node? node) (if (const-node/value node) (values state :dead) (values :dead state)))
          ;; AND, and OR of two tests
          ((if-node? node)
           (multiple-value-bind (then-state else-state) (infer-test (if-node/test node) state)
             (multiple-value-bind (then-true then-false) (infer-test (if-node/then node) then-state)
               (multiple-value-bind (else-true else-false) (infer-test (if-node/else node) else-state)
                 (values (join-states then-true else-true) (join-states then-false else-false))))))
          ((and (prim-node? node) (member (prim-node/name node) '(< > <= >= =)))
           (let ((args (prim-node/args node)) (comparison (prim-node/name node)))
             (multiple-value-bind (types after) (infer-all args state)
               (record +other-type+)
               ;; the second operand's evaluation may have assigned the first
               (if (and (ref-node? (first args)) (not (movable? (second args))))
                   (values after after)
                   (values (know-comparison comparison args types after)
                           (know-comparison (negated comparison) args types after))))))
          ((and (prim-node? node) (member (prim-node/name node) '(djos-system::fixnum? djos-system::single-float?))
                (ref-node? (first (prim-node/args node))))
           (let* ((fixnum? (eq (prim-node/name node) 'djos-system::fixnum?)) (var (ref-node/var (first (prim-node/args node)))))
             (multiple-value-bind (types after) (infer-all (prim-node/args node) state)
               (record +other-type+)
               (values (know var (checked-type (first types) (if fixnum? :fixnum :single-float)) after)
                       (if fixnum? after (know var (restrict-type (first types) (logandc2 +all-classes+ +singles+)) after))))))
          (t (unknown)))))

(defun make-function-places (root)
  "Give each function lifted out of ROOT places for its arguments, if every call passes just those, and its result."
  (dolist (fn (fn/lifted root))
    (setf (fn/result fn) (make-place)
          (fn/parameters fn)
          (and (fixed-frame? fn)
               (let ((places '())) (dotimes (i (fn/nreq fn) places) (push (make-place) places)))))))

(defun infer-types (root)
  "Leave the types of ROOT, a unit's toplevel function, and of the functions lifted out of it in their places and nodes."
  (let ((*assigned-in* (make-hash-table :test #'eq)))
    (make-function-places root)
    (flet ((walk ()
             (map-unit-functions (lambda (fn)
                                   (let ((*typed-fn* fn))
                                     (multiple-value-bind (type after) (infer (fn/body fn) '())
                                       (when (and (fn/result fn) (not (eq after :dead))) (note-value (fn/result fn) type)))))
                                 root)))
      (let ((*recording-types* nil))
        (do ((*places-grown* t)) ((not *places-grown*))
          (setf *places-grown* nil)
          (walk)))
      (let ((*recording-types* t)) (walk)))))

;;; ------------------------------------------------------------------------------------------
;;; Which places are unboxed

(defparameter *box-cost* 12 "Instructions an allocation of a double-float is worth.")
(defparameter *unbox-cost* 1 "Instructions a load of an object's double-float is worth, above one of a slot's.")
(defparameter *loop-weight* 8 "How many times the body of a loop is taken to run.")
(defparameter *maximum-weight* 4096 "The weight of code in deeply nested loops.")

(defvar *block-wants* '() "(blk . want) for the blocks around the node being weighed.")

(defun double-place? (place)
  "Can PLACE hold unboxed double-floats?"
  (and place (not (place/blocked? place)) (type-within? (place/type place) +doubles+)))

(defun candidate-place (var)
  "VAR's place if it may be unboxed: only this function, by name, reaches it."
  (and (not (var/captured var)) (not (var/shared var)) (not (var/special var))
       (double-place? (var/place var)) (var/place var)))

(defun charge (place amount)
  "Unboxing PLACE would cost AMOUNT."
  (when (and place (place/raw? place)) (incf (place/cost place) amount)))

(defun credit (place amount)
  "Unboxing PLACE saves AMOUNT."
  (when place (incf (place/gain place) amount)))

(defun weigh-copy (from want weight)
  "A double-float in the place FROM, NIL for an object, goes to WANT. See WEIGH."
  (let ((raw? (and from (place/raw? from))) (box (* *box-cost* weight)) (unbox (* *unbox-cost* weight)))
    (cond ((eq want :effect))
          ((eq want :value) (when raw? (charge from box)))
          ((eq want :raw) (when raw? (credit from unbox)))
          ((place/raw? want) (if raw? (progn (credit from unbox) (credit want unbox)) (charge want unbox)))
          (raw? (charge from box) (credit want box)))))

(defun computes-double? (node)
  "Does NODE leave a double-float in a register: proved to be one, or arithmetic that is expected to give one, whose
slow path is checked?"
  (or (double-node? node)
      (and (prim-node? node) (member (prim-node/name node) '(+ - * /)) (eq (float-format node) :double-float))))

(defun stored? (want)
  "Is WANT, as WEIGH takes it, a place?"
  (not (keywordp want)))

(defun weigh (node want weight)
  "Count what unboxed places save and cost in NODE, which runs WEIGHT times. WANT says what becomes of its value: :VALUE, an
object is needed; :RAW, the bits are; :EFFECT, nothing; or the place it is stored in."
  (labels ((objects (nodes) (dolist (node nodes) (weigh node :value weight)))
           (computed ()
             ;; a new double-float
             (when (and (stored? want) (computes-double? node)) (credit want (* *box-cost* weight))))
           (other ()
             (when (stored? want)
               ;; an unboxed result is one value, and leaves nothing to do after a tail call.  What never returns may
               (if (and (eq want (fn/result *typed-fn*)) (node/type node) (plusp (value-type/classes (node/type node))))
                   (setf (place/blocked? want) t)
                   (charge want (* *unbox-cost* weight)))))
           (operands (nodes)
             (dolist (node nodes) (weigh node (if (double-node? node) :raw :value) weight))))
    (case (node/kind node)
      (:const nil)
      (:ref (weigh-copy (candidate-place (ref-node/var node)) want weight))
      (:set
       (let ((place (candidate-place (set-node/var node))))
         (weigh (set-node/value node) (or place :value) weight)
         (weigh-copy place want weight)))
      (:checked
       (if (computes-double? (checked-node/value node))
           (weigh (checked-node/value node) want weight)
           (progn (weigh (checked-node/value node) :value weight)
                  (other))))
      (:if (weigh (if-node/test node) :value weight)
       (weigh (if-node/then node) want weight)
       (weigh (if-node/else node) want weight))
      (:seq (let next ((nodes (seq-node/nodes node)))
              (cond ((rest nodes) (weigh (first nodes) :effect weight) (next (rest nodes)))
                    (t (weigh (first nodes) want weight)))))
      (:bind
       (mapc (lambda (var init) (weigh init (or (candidate-place var) :value) weight)) (bind-node/vars node) (bind-node/inits node))
       (weigh (bind-node/body node) want weight))
      (:mvbind
       (weigh (mvbind-node/form node) :value weight)
       (dolist (var (mvbind-node/vars node)) (charge (candidate-place var) (* *unbox-cost* weight)))
       (weigh (mvbind-node/body node) want weight))
      (:block
       (let ((want (if (blk/nonlocal (block-node/blk node)) (progn (other) :value) want)))
         (let ((*block-wants* (acons (block-node/blk node) want *block-wants*)))
           (weigh (block-node/body node) want weight))))
      (:return
       (when (return-node/id node) (weigh (return-node/id node) :value weight))
       (weigh (return-node/value node)
              (if (return-node/id node) :value (or (cdr (assoc (return-node/blk node) *block-wants*)) :value))
              weight))
      (:go nil)
      (:loop-head (weigh (loop-head-node/body node) want weight))
      (:tagbody
       (let ((weight (if (looping-tagbody? node) (min *maximum-weight* (* *loop-weight* weight)) weight)))
         (dolist (item (tagbody-node/items node)) (when (node? item) (weigh item :effect weight)))))
      (:kcall
       (let ((fn (kcall-node/fn node)) (index -1))
         (dolist (arg (kcall-node/args node))
           (let ((place (parameter-place fn (incf index))))
             (weigh arg (if (double-place? place) place :value) weight)))
         (let ((result (and (double-place? (fn/result fn)) (fn/result fn))))
           (if (and (stored? want) (eq want (fn/result *typed-fn*)) (not (and result (place/raw? result))))
               (other)
               (weigh-copy result want weight)))))
      (:closure
       (let ((*typed-fn* (closure-node/fn node)) (*block-wants* '()))
         (weigh (fn/body *typed-fn*) :value 1)))
      (:prim
       (let ((name (prim-node/name node)) (args (prim-node/args node)))
         (cond ((eq name 'djos-system::%arg)
                (let ((place (and (const-node? (first args)) (parameter-place *typed-fn* (const-node/value (first args))))))
                  (if (double-place? place) (weigh-copy place want weight) (other))))
               ((or (member name '(+ - * / < > <= >= =)) (unchecked-float-operation name))
                (operands args) (computed))
               (t (objects args) (other)))))
      (:gcall
       (let ((name (gcall-node/name node)) (args (gcall-node/args node)))
         (if (and (unary-float-operation name args) (double-node? node))
             (progn (operands args) (computed))
             (progn (objects args)
                    ;; one the code generator checks has one value
                    (if (and (stored? want) (double-node? node)) (charge want (* *unbox-cost* weight)) (other))))))
      (t (map-children (lambda (child) (weigh child :value weight)) node) (other)))))

(defun map-places (function root)
  "Call FUNCTION on each place in ROOT and the functions lifted out of it that may be unboxed."
  (labels ((visit (place) (when (double-place? place) (funcall function place)))
           (walk (node)
             (dolist (var (node-variables node)) (visit (candidate-place var)))
             (when (closure-node? node) (walk (fn/body (closure-node/fn node))))
             (map-children #'walk node)))
    (map-unit-functions (lambda (fn)
                          (visit (fn/result fn))
                          (mapc #'visit (fn/parameters fn))
                          (walk (fn/body fn)))
                        root)))

(defun choose-unboxed (root)
  "Decide which places of ROOT and the functions lifted out of it are unboxed: suppose all are that can be, and take back
those that lose by it until none does."
  (let ((places '()))
    (map-places (lambda (place) (setf (place/raw? place) t) (push place places)) root)
    (do ((changed places)) ((null changed))
      (dolist (place places) (setf (place/gain place) 0 (place/cost place) 0))
      (map-unit-functions (lambda (fn)
                            (let ((*typed-fn* fn) (*block-wants* '()))
                              (weigh (fn/body fn) (if (double-place? (fn/result fn)) (fn/result fn) :value)
                                     (if (calls-itself? fn) *loop-weight* 1))))
                          root)
      (setf changed (remove-if-not (lambda (place)
                                     (and (place/raw? place) (or (place/blocked? place) (<= (place/gain place) (place/cost place)))))
                                   places))
      (dolist (place changed) (setf (place/raw? place) nil)))))

(defun calls-itself? (fn)
  "Does FN, a lifted function, call itself directly?"
  (labels ((calls? (node)
             (or (and (kcall-node? node) (eq (kcall-node/fn node) fn))
                 (some-child? #'calls? node))))
    (and (fn/result fn) (calls? (fn/body fn)))))

(defun infer-and-unbox (root)
  "The phase, on ROOT, a unit's toplevel function after lifting."
  (infer-types root)
  ;; versions of one variable share its slot, so they are unboxed together or not at all
  (resolve-versions root)
  (choose-unboxed root)
  root)
