;;; -*- mode: lisp; -*-
;;; SUBTYPEP (CLHS 4.2.2).  A type becomes a set description: leaf kinds of non-numbers (arrays by
;;; simpleness, rank 1 or not, and upgraded element type), intervals of each numeric kind,
;;; classes, and single objects.  AND, OR and NOT become intersection, union and complement.
;;; Parts that cannot be described exactly (SATISFIES, array dimensions, CONS element types, ...)
;;; are approximated, and the description records whether it may be larger (OVER) or smaller
;;; (UNDER) than the type; an answer that depends on an approximation is (VALUES NIL NIL).

(in-package "DJOS-SYSTEM")

(defparameter *array-element-kinds* '(t character base-char bit (unsigned-byte 8) fixnum nil)
  "Upgraded element types distinguished by the array leaf representation.")   ; NIL: arrays of no elements' type, not empty

(defparameter *array-leaves*
  (let ((leaves '()))
    (dolist (simple '(t nil))
      (dolist (rank1 '(t nil))
        (dolist (e *array-element-kinds*)
          (push (list :array simple rank1 e) leaves))))
    (nreverse leaves))
  "Array categories indexed by simplicity, rank-one status and element type.")

(defparameter *leaf-universe*
  (append '(:base-char :extended-char :null :keyword :symbol :cons :complex :function :instance :other) *array-leaves*)
  "All leaf categories used for complements outside the real-number intervals.")

(defparameter *number-kinds* '(:integer :ratio :single-float :double-float)
  "Real-number categories tracked with separate interval sets.")

(defstruct (type-approximation (:conc-name type-approximation/)
                               (:predicate type-approximation?) (:constructor make-parts))
  "Type approximation combining leaves, numeric ranges, classes and objects with upper and lower bounds."
  (leaves nil :read-only t)     ; leaf kinds (EQUAL)
  (ranges nil :read-only t)     ; alist: number kind -> sorted disjoint intervals (lo . hi), a bound :INF or (value . open-p)
  (classes nil :read-only t)    ; non-built-in classes (each within :INSTANCE)
  (objects nil :read-only t)    ; single non-number objects
  (over t)   ; the description contains the type
  (under t)) ; the type contains the description

(defun full-range ()
  "Return a singleton interval list unbounded at both ends."
  (list (cons :inf :inf)))

(defun parts-universe ()
  "Describe the universal type using every leaf and every numeric range."
  (make-parts :leaves *leaf-universe* :ranges (mapcar (lambda (k) (cons k (full-range))) *number-kinds*)))

(defun parts-empty ()
  "Return an exact set description with no members."
  (make-parts))

(defun approximate (parts &key (over (type-approximation/over parts)) (under (type-approximation/under parts)))
  "Set PARTS' upper and lower approximation guarantees and return PARTS."
  (setf (type-approximation/over parts) over (type-approximation/under parts) under)
  parts)

;;; ---- intervals

(defun bound-value (b)
  "Extract the numeric endpoint of a finite bound."
  (car b))

(defun lo<= (a b)
  "Test whether lower bound A starts no later than B, accounting for openness."
  ;; lower bound A starts no later than lower bound B
  (cond ((eq a :inf) t)
        ((eq b :inf) nil)
        ((< (car a) (car b)) t)
        ((> (car a) (car b)) nil)
        (t (or (not (cdr a)) (cdr b)))))

(defun hi>= (a b)
  "Test whether upper bound A extends at least as far as B, including endpoint ties."
  ;; upper bound A ends no earlier than upper bound B
  (cond ((eq a :inf) t)
        ((eq b :inf) nil)
        ((> (car a) (car b)) t)
        ((< (car a) (car b)) nil)
        (t (or (not (cdr a)) (cdr b)))))

(defun interval-empty? (i)
  "Detect reversed bounds or coincident bounds with an excluded endpoint."
  (let ((lo (car i)) (hi (cdr i)))
    (and (not (eq lo :inf)) (not (eq hi :inf))
         (or (> (car lo) (car hi))
             (and (= (car lo) (car hi)) (or (cdr lo) (cdr hi)))))))

(defun integer-interval (i)
  "Replace finite bounds by inclusive integer limits preserving the integers in I."
  ;; closed integer bounds
  (let ((lo (car i)) (hi (cdr i)))
    (cons (if (eq lo :inf) :inf (cons (if (cdr lo) (+ (floor (car lo)) 1) (ceiling (car lo))) nil))
          (if (eq hi :inf) :inf (cons (if (cdr hi) (- (ceiling (car hi)) 1) (floor (car hi))) nil)))))

(defun touching? (a b integer)
  "Test whether ordered intervals overlap or adjoin, counting consecutive integers."
  ;; whether interval B (starting no earlier than A) overlaps or adjoins A
  (let ((hi (cdr a)) (lo (car b)))
    (cond ((or (eq hi :inf) (eq lo :inf)) t)
          (integer (>= (+ (car hi) 1) (car lo)))
          ((> (car hi) (car lo)) t)
          ((< (car hi) (car lo)) nil)
          (t (not (and (cdr hi) (cdr lo)))))))

(defun normalize-intervals (intervals kind)
  "Sort and merge nonempty intervals, closing integer bounds for the integer kind."
  (let* ((integer (eq kind :integer))
         (list (remove-if #'interval-empty?
                          (if integer (mapcar #'integer-interval intervals) (copy-list intervals))))
         (sorted (sort list (lambda (a b) (and (lo<= (car a) (car b)) (not (equal (car a) (car b))))))))
    (nreverse
     (fold-left (lambda (merged interval)
                  (if (and merged (touching? (first merged) interval integer))
                      (destructuring-bind ((low . high) . others) merged
                        (cons (cons low (if (hi>= high (cdr interval)) high (cdr interval))) others))
                      (cons interval merged)))
                '() sorted))))

(defun intersect-intervals (as bs kind)
  "Return the normalized pairwise intersections of AS and BS for KIND."
  (let ((result '()))
    (dolist (a as)
      (dolist (b bs)
        (push (cons (if (lo<= (car a) (car b)) (car b) (car a))
                    (if (hi>= (cdr a) (cdr b)) (cdr b) (cdr a)))
              result)))
    (normalize-intervals result kind)))

(defun complement-intervals (intervals kind)
  "Return the gaps outside INTERVALS, using adjacent endpoints for integers."
  (let ((result '()) (lo :inf) (integer (eq kind :integer)))
    (dolist (i (normalize-intervals intervals kind))
      (unless (eq (car i) :inf)
        (push (cons lo (if integer
                           (cons (- (car (car i)) 1) nil)
                           (cons (car (car i)) (not (cdr (car i))))))
              result))
      (if (eq (cdr i) :inf)
          (return-from complement-intervals (normalize-intervals result kind))
          (setq lo (if integer (cons (+ (car (cdr i)) 1) nil) (cons (car (cdr i)) (not (cdr (cdr i))))))))
    (push (cons lo :inf) result)
    (normalize-intervals result kind)))

(defun intervals-subset? (as bs kind)
  "Test whether the normalized ranges in AS are covered by those in BS."
  (let ((bs (normalize-intervals bs kind)))
    (every (lambda (a) (some (lambda (b) (and (lo<= (car b) (car a)) (hi>= (cdr b) (cdr a)))) bs))
           (normalize-intervals as kind))))

(defun range (parts kind)
  "Return the list of intervals for numeric KIND in PARTS."
  (cdr (assoc kind (type-approximation/ranges parts))))

;;; ---- set operations

(defun object-leaf (x)
  "Classify X for leaf membership, retaining array shape category and element kind."
  (cond ((characterp x) (if (< (char-code x) 256) :base-char :extended-char))
        ((null x) :null)
        ((keywordp x) :keyword)
        ((symbolp x) :symbol)
        ((consp x) :cons)
        ((complexp x) :complex)
        ((functionp x) :function)
        ((arrayp x)
         (list :array
               (or (not (array-header? x)) (array-simple? x))
               (= (array-rank x) 1)
               (let ((e (array-element-type x))) (if (member e *array-element-kinds* :test #'equal) e t))))
        ((instance? x) :instance)
        (t :other)))

(defun object-in-parts? (x parts)
  "Check X against PARTS' leaves, classes and individual objects, not numeric ranges."
  (or (member (object-leaf x) (type-approximation/leaves parts) :test #'equal)
      (and (instance? x) (some (lambda (c) (typep x c)) (type-approximation/classes parts)))
      (member x (type-approximation/objects parts))))

(defun class-in-parts? (class parts)
  "Check whether PARTS covers CLASS via the instance leaf or an included superclass."
  (or (member :instance (type-approximation/leaves parts))
      (some (lambda (d) (subclass? class d)) (type-approximation/classes parts))))

(defun parts-union (a b)
  "Unite set descriptions, merging numeric ranges and dropping redundant singletons."
  (let* ((leaves (union (type-approximation/leaves a) (type-approximation/leaves b) :test #'equal))
         (instance (member :instance leaves)))
    (make-parts
     :leaves leaves
     :ranges (mapcar (lambda (k) (cons k (normalize-intervals (append (range a k) (range b k)) k))) *number-kinds*)
     :classes (if instance '() (union (type-approximation/classes a) (type-approximation/classes b)))
     :objects (remove-if (lambda (x) (member (object-leaf x) leaves :test #'equal))
                         (union (type-approximation/objects a) (type-approximation/objects b)))
     :over (and (type-approximation/over a) (type-approximation/over b))
     :under (and (type-approximation/under a) (type-approximation/under b)))))

(defun parts-intersection (a b)
  "Intersect descriptions and flag possible loss of shared subclasses."
  (let ((under (and (type-approximation/under a) (type-approximation/under b)))
        (classes '()))
    (dolist (c (type-approximation/classes a))
      (if (class-in-parts? c b) (pushnew c classes)
          ;; unrelated classes may still share subclasses: dropped, so the result may be smaller
          (when (type-approximation/classes b) (setq under nil))))
    (dolist (c (type-approximation/classes b))
      (when (class-in-parts? c a) (pushnew c classes)))
    (make-parts
     :leaves (intersection (type-approximation/leaves a) (type-approximation/leaves b) :test #'equal)
     :ranges (mapcar (lambda (k) (cons k (intersect-intervals (range a k) (range b k) k))) *number-kinds*)
     :classes classes
     :objects (union (remove-if-not (lambda (x) (object-in-parts? x b)) (type-approximation/objects a))
                     (remove-if-not (lambda (x) (object-in-parts? x a)) (type-approximation/objects b)))
     :over (and (type-approximation/over a) (type-approximation/over b))
     :under under)))

(defun parts-complement (a)
  "Complement leaves and ranges, allowing for excluded classes and singletons."
  (let ((exact-sets (and (null (type-approximation/classes a)) (null (type-approximation/objects a)))))
    (make-parts
     :leaves (set-difference *leaf-universe* (type-approximation/leaves a) :test #'equal)
     :ranges (mapcar (lambda (k) (cons k (complement-intervals (range a k) k))) *number-kinds*)
     ;; the leaves of excluded classes and objects stay whole: larger than the complement
     :over (type-approximation/under a)
     :under (and (type-approximation/over a) exact-sets))))

(defun parts-subset? (a b)
  "Return the subset result and whether the approximation guarantees support it."
  ;; (values result certain)
  (let ((result (and (subsetp (type-approximation/leaves a) (type-approximation/leaves b) :test #'equal)
                     (every (lambda (k) (intervals-subset? (range a k) (range b k) k)) *number-kinds*)
                     (every (lambda (c) (class-in-parts? c b)) (type-approximation/classes a))
                     (every (lambda (x) (object-in-parts? x b)) (type-approximation/objects a)))))
    (if result
        (values t (and (type-approximation/over a) (type-approximation/under b)))
        (values nil (and (type-approximation/under a) (type-approximation/over b))))))

;;; ---- types to descriptions

(defun number-parts (kinds lo hi)
  "Describe the range from LO to HI separately for each selected numeric kind."
  (let ((interval (cons (type-bound lo) (type-bound hi))))
    (make-parts :ranges (mapcar (lambda (k) (cons k (if (member k kinds) (normalize-intervals (list interval) k) '())))
                                 *number-kinds*))))

(defun type-bound (b)
  "Convert a type bound to :INF or a pair of rational endpoint and open flag."
  (cond ((or (eq b '*) (null b)) :inf)
        ((consp b) (cons (rational (car b)) t))
        (t (cons (rational b) nil))))

(defun leaves-parts (&rest leaves)
  "Build a set description containing just the supplied leaf categories."
  (make-parts :leaves leaves))

(defun array-parts (simple rank element dims)
  "Select matching array leaves and flag any ignored dimension constraints."
  ;; SIMPLE: T, NIL or :ANY; RANK: 1, :MD or :ANY; ELEMENT: an upgraded type, * or :STRING (either
  ;; character element type: STRING is (OR (VECTOR CHARACTER) (VECTOR BASE-CHAR)))
  (let ((leaves (remove-if-not (lambda (leaf)
                                 (destructuring-bind (s r e) (cdr leaf)
                                   (and (or (eq simple :any) (eq s simple))
                                        (or (eq rank :any) (eq r (eql rank 1)))
                                        (or (eq element '*) (equal e element)
                                            (and (eq element :string) (member e '(character base-char)))))))
                               *array-leaves*)))
    (make-parts :leaves leaves :under (not dims))))

(defun array-type-parts (simple args default-element)
  "Reduce array type arguments to upgraded element type, rank category and size constraints."
  ;; (array element dimensions)
  (let* ((element (if (and args (not (eq (first args) '*))) (upgrade-element-type (first args)) default-element))
         (dims (if (cdr args) (second args) '*))
         (rank (cond ((eq dims '*) :any)
                     ((integerp dims) (if (= dims 1) 1 :md))
                     ((= (length dims) 1) 1)
                     (t :md)))
         (sized (and (consp dims) (notevery (lambda (d) (eq d '*)) dims))))
    (array-parts simple rank element sized)))

(defun vector-type-parts (simple element size)
  "Describe a rank-one array, marking an explicit size as an approximation."
  (array-parts simple 1 element (and size (not (eq size '*)))))

(defparameter *standard-chars*
  (coerce "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789!$\"'(),_-./:;?+<=>#%&*@[\\]{|}`^~ " 'list)
  "Character objects used to represent STANDARD-CHAR in subtype comparisons.")

(defun type-parts (type)
  "Translate TYPE to a set description carrying approximation guarantees."
  (cond ((eq type t) (parts-universe))
        ((null type) (parts-empty))
        ((class? type) (class-parts type))
        ((symbolp type) (or (symbol-type-parts type) (named-type-parts type)))
        ((consp type) (compound-type-parts (car type) (cdr type)))
        (t (error "Bad type specifier ~S." type))))

(defun class-parts (class)
  "Describe CLASS by its built-in type when recognized, otherwise by the class itself."
  (or (and (built-in-class? class) (symbol-type-parts (%class-name class)))
      (make-parts :classes (list class))))

(defun symbol-type-parts (type)
  "Translate a recognized built-in type name into parts or return NIL."
  (case type
    ((atom) (parts-complement (leaves-parts :cons)))
    ((symbol) (leaves-parts :null :keyword :symbol))
    ((keyword) (leaves-parts :keyword))
    ((null) (leaves-parts :null))
    ((boolean) (make-parts :leaves '(:null) :objects '(t)))
    ((list) (leaves-parts :null :cons))
    ((cons) (leaves-parts :cons))
    ((sequence) (parts-union (leaves-parts :null :cons) (array-parts :any 1 '* nil)))
    ((number) (parts-union (number-parts *number-kinds* '* '*) (leaves-parts :complex)))
    ((real) (number-parts *number-kinds* '* '*))
    ((rational) (number-parts '(:integer :ratio) '* '*))
    ((integer signed-byte) (number-parts '(:integer) '* '*))
    ((unsigned-byte) (number-parts '(:integer) 0 '*))
    ((ratio) (number-parts '(:ratio) '* '*))
    ((float) (number-parts '(:single-float :double-float) '* '*))
    ((single-float short-float) (number-parts '(:single-float) '* '*))
    ((double-float long-float) (number-parts '(:double-float) '* '*))
    ((fixnum) (number-parts '(:integer) most-negative-fixnum most-positive-fixnum))
    ((bignum) (parts-intersection (number-parts '(:integer) '* '*)
                                   (parts-complement (number-parts '(:integer) most-negative-fixnum most-positive-fixnum))))
    ((bit) (number-parts '(:integer) 0 1))
    ((complex) (leaves-parts :complex))
    ((character) (leaves-parts :base-char :extended-char))
    ((base-char) (leaves-parts :base-char))
    ((standard-char) (make-parts :objects *standard-chars*))
    ((extended-char) (leaves-parts :extended-char))
    ((function compiled-function) (leaves-parts :function))
    ((generic-function standard-generic-function)
     ;; called through closures: within FUNCTION
     (approximate (leaves-parts :function) :under nil))
    ((array) (array-parts :any :any '* nil))
    ((simple-array) (array-parts t :any '* nil))
    ((vector) (array-parts :any 1 '* nil))
    ((simple-vector) (array-parts t 1 t nil))
    ((string) (array-parts :any 1 :string nil))
    ((base-string) (array-parts :any 1 'base-char nil))
    ((simple-string) (array-parts t 1 :string nil))
    ((simple-base-string) (array-parts t 1 'base-char nil))
    ((bit-vector) (array-parts :any 1 'bit nil))
    ((simple-bit-vector) (array-parts t 1 'bit nil))
    (t nil)))

(defun named-type-parts (type)
  "Resolve a type expander or class, using the universe as an upper bound for unknown names."
  (let ((expander (type-expander type)))
    (if expander
        (type-parts (funcall expander))
        (let ((class (find-class type nil)))
          (cond ((null class) (approximate (parts-universe) :under nil)) ; unknown: anything
                ((built-in-class? class) (make-parts :classes (list class)))
                (t (class-parts class)))))))

(defun member-parts (objects)
  "Describe a finite set, representing real numbers by single-point intervals."
  (let ((parts (parts-empty)))
    (dolist (x objects parts)
      (setq parts (parts-union parts (if (realp x)
                                          (number-parts (list (cond ((integerp x) :integer) ((rationalp x) :ratio)
                                                                     ((double? x) :double-float) (t :single-float)))
                                                         x x)
                                          (if (null x) (leaves-parts :null) (make-parts :objects (list x)))))))))

(defun compound-type-parts (head args)
  "Translate (HEAD . ARGS) to set operations, ranges or approximations as appropriate."
  (flet ((bounds (kinds) (number-parts kinds (if args (first args) '*) (if (cdr args) (second args) '*)))
         (inexact (parts) (approximate parts :under nil)))
    (case head
      ((and) (let ((parts (parts-universe)))
               (dolist (a args parts) (setq parts (parts-intersection parts (type-parts a))))))
      ((or) (let ((parts (parts-empty)))
              (dolist (a args parts) (setq parts (parts-union parts (type-parts a))))))
      ((not) (parts-complement (type-parts (first args))))
      ((member) (member-parts args))
      ((eql) (member-parts (list (first args))))
      ((satisfies) (inexact (parts-universe)))
      ((integer) (bounds '(:integer)))
      ((rational) (bounds '(:integer :ratio)))
      ((real) (bounds *number-kinds*))
      ((float) (bounds '(:single-float :double-float)))
      ((single-float short-float) (bounds '(:single-float)))
      ((double-float long-float) (bounds '(:double-float)))
      ((mod) (number-parts '(:integer) 0 (list (first args))))
      ((unsigned-byte) (if (or (null args) (eq (first args) '*))
                           (number-parts '(:integer) 0 '*)
                           (number-parts '(:integer) 0 (- (expt 2 (first args)) 1))))
      ((signed-byte) (if (or (null args) (eq (first args) '*))
                         (number-parts '(:integer) '* '*)
                         (let ((limit (expt 2 (- (first args) 1)))) (number-parts '(:integer) (- limit) (- limit 1)))))
      ((cons) (let ((car-type (if args (first args) '*)) (cdr-type (if (cdr args) (second args) '*)))
                (cond ((or (and (not (eq car-type '*)) (type-empty? car-type))
                           (and (not (eq cdr-type '*)) (type-empty? cdr-type)))
                       (parts-empty))
                      ((and (member car-type '(* t)) (member cdr-type '(* t))) (leaves-parts :cons))
                      (t (inexact (leaves-parts :cons))))))
      ((complex) (if (or (null args) (eq (first args) '*)) (leaves-parts :complex) (inexact (leaves-parts :complex))))
      ((function) (leaves-parts :function))
      ((array) (array-type-parts :any args '*))
      ((simple-array) (array-type-parts t args '*))
      ((vector) (vector-type-parts :any (if (and args (not (eq (first args) '*))) (upgrade-element-type (first args)) '*)
                                    (second args)))
      ((simple-vector) (vector-type-parts t t (first args)))
      ((string) (vector-type-parts :any :string (first args)))
      ((base-string) (vector-type-parts :any 'base-char (first args)))
      ((simple-string) (vector-type-parts t :string (first args)))
      ((simple-base-string) (vector-type-parts t 'base-char (first args)))
      ((bit-vector) (vector-type-parts :any 'bit (first args)))
      ((simple-bit-vector) (vector-type-parts t 'bit (first args)))
      ((values) (inexact (parts-universe)))
      (t (let ((expander (type-expander head)))
           (if expander
               (type-parts (apply expander args))
               (inexact (parts-universe))))))))

(defun type-empty? (type)
  "Test whether TYPE is known with certainty to be a subtype of NIL."
  (multiple-value-bind (empty certain) (subtypep type nil)
    (and empty certain)))

(defun type-tree-equal (a b)
  "Compare type trees structurally but use EQL for EQL and MEMBER operands."
  ;; EQUAL, except that objects in (EQL x) and (MEMBER ...) compare by EQL
  (cond ((and (consp a) (member (car a) '(eql member)))
         (and (consp b) (eq (car a) (car b)) (= (length a) (length b)) (every #'eql (cdr a) (cdr b))))
        ((consp a)
         (and (consp b) (type-tree-equal (car a) (car b)) (type-tree-equal (cdr a) (cdr b))))
        (t (eql a b))))

(defun array-spec (type)
  "Normalize an array type to simplicity, element type and dimensions, or return NIL."
  ;; (simple element dimensions) for an array type: SIMPLE is T or :ANY, ELEMENT an upgraded type
  ;; or *, DIMENSIONS * or a list of integers and *; NIL for other types
  (flet ((spec (simple element dims)
           (list simple (if (member element '(* :string)) element (upgrade-element-type element))
                 (cond ((eq dims '*) '*)
                       ((integerp dims) (make-list dims :initial-element '*))
                       (t dims))))
         (size (args) (if (and args (not (eq (first args) '*))) (list (first args)) '(*))))
    (if (symbolp type)
        (case type
          ((array) (spec :any '* '*))
          ((simple-array) (spec t '* '*))
          ((vector) (spec :any '* '(*)))
          ((simple-vector) (spec t t '(*)))
          ((string) (spec :any :string '(*)))
          ((base-string) (spec :any 'base-char '(*)))
          ((simple-string) (spec t :string '(*)))
          ((simple-base-string) (spec t 'base-char '(*)))
          ((bit-vector) (spec :any 'bit '(*)))
          ((simple-bit-vector) (spec t 'bit '(*))))
        (when (and (consp type) (listp (cdr type)))
          (let ((args (cdr type)))
            (case (car type)
              ((array simple-array)
               (let ((dims (if (cdr args) (second args) '*)))
                 (when (or (eq dims '*) (and (integerp dims) (>= dims 0))
                           (and (listp dims) (every (lambda (d) (or (eq d '*) (and (integerp d) (>= d 0)))) dims)))
                   (spec (if (eq (car type) 'array) :any t) (if args (first args) '*) dims))))
              ((vector) (spec :any (if args (first args) '*) (size (cdr args))))
              ((simple-vector) (spec t t (size args)))
              ((string) (spec :any :string (size args)))
              ((base-string) (spec :any 'base-char (size args)))
              ((simple-string) (spec t :string (size args)))
              ((simple-base-string) (spec t 'base-char (size args)))
              ((bit-vector) (spec :any 'bit (size args)))
              ((simple-bit-vector) (spec t 'bit (size args)))))))))

(defun array-spec-subtype? (a b)
  "Check inclusion of normalized array specs, honoring wildcard dimensions and element types."
  (destructuring-bind (simple1 element1 dims1) a
    (destructuring-bind (simple2 element2 dims2) b
      (and (or (eq simple2 :any) (eq simple1 t))
           (or (eq element2 '*) (and (not (eq element1 '*)) (equal element1 element2))
               ;; :STRING is either character element type
               (and (eq element2 :string) (member element1 '(character base-char))))
           (or (eq dims2 '*)
               (and (listp dims1) (= (length dims1) (length dims2))
                    (every (lambda (d1 d2) (or (eq d2 '*) (eql d1 d2))) dims1 dims2)))))))

(defun class-as-type (type)
  "Substitute a class name only when it still resolves to that class."
  ;; a class with a proper name is the type its name names
  (if (class? type)
      (let ((name (%class-name type)))
        (if (and name (symbolp name) (eq (find-class name nil) type)) name type))
      type))

(defun classes-as-types (type)
  "Normalize class references in a type tree without rewriting literal predicate or member data."
  ;; the classes anywhere in a compound type, by name where they have a proper one
  (cond ((class? type) (class-as-type type))
        ((and (consp type) (member (car type) '(eql member satisfies))) type)
        ((consp type)
         (let ((parts (mapcar (lambda (x) (if (or (class? x) (consp x)) (classes-as-types x) x)) (cdr type))))
           (if (every #'eq parts (cdr type)) type (cons (car type) parts))))
        (t type)))

(defun conflicting-and? (type)
  "Detect an AND containing a type and the negation of one of its supertypes."
  (and (consp type) (eq (car type) 'and)
       (let ((args (cdr type)))
         (some (lambda (n)
                 (and (consp n) (eq (car n) 'not) (consp (cdr n))
                      (some (lambda (a) (and (not (and (consp a) (eq (car a) 'not)))
                                             (eq (subtypep a (second n)) t)))
                            args)))
               args))))

(defun standard-class-names-subtype? (type1 type2)
  "Compare named classes by precedence when one is standard, returning :YES, :NO or NIL."
  ;; :YES or :NO when both name classes and one is a standard class; NIL otherwise
  (when (and (symbolp type1) (symbolp type2) (fboundp 'standard-class?) (fboundp 'provisional-class-precedence-list))
    (let ((c1 (find-class type1 nil)) (c2 (find-class type2 nil)))
      (when (and c1 c2 (or (standard-class? c1) (standard-class? c2)))
        (if (member c2 (provisional-class-precedence-list c1)) :yes :no)))))

;;; Types built with AND, OR and NOT from user-defined standard classes (and T, NIL) are decided
;;; exactly: an object's class has its precedence list, so TYPE1 is a subtype of TYPE2 when each
;;; class whose instances are of TYPE1 has them of TYPE2 too.  Every subclass of a user class is a
;;; DEFCLASS, recorded in *CLASSES*.

(defun complex-type? (type)
  "Recognize COMPLEX alone or with zero or one part-type argument."
  (or (eq type 'complex)
      (and (consp type) (eq (car type) 'complex) (listp (cdr type)) (null (cddr type)))))

(defun complex-subtype? (type1 type2)
  "Compare complex types by wildcard, upgraded part type and part-type inclusion."
  ;; (COMPLEX A) holds the complexes whose parts upgrade as A's do: a subtype of (COMPLEX B) when
  ;; the upgraded part types are the same or A is a subtype of B
  ;; (COMPLEX) is (COMPLEX *)
  (let ((a (if (and (consp type1) (cdr type1)) (second type1) '*))
        (b (if (and (consp type2) (cdr type2)) (second type2) '*)))
    (cond ((eq b '*) t)
          ((eq a '*) (eq (upgraded-complex-part-type b) 'real))
          (t (or (equal (upgraded-complex-part-type a) (upgraded-complex-part-type b))
                 (and (subtypep a b) t))))))

(defun class-combination? (type)
  "Recognize Boolean combinations of user standard classes, T and NIL."
  (cond ((member type '(t nil)) t)
        ((symbolp type)
         (let ((c (find-class type nil)))
           (and c (standard-class? c)
                (not (member (symbol-package type) (list (find-package "COMMON-LISP") (find-package "DJOS-SYSTEM")))))))
        ((and (consp type) (member (car type) '(and or)) (listp (cdr type)))
         (every #'class-combination? (cdr type)))
        ((and (consp type) (eq (car type) 'not) (consp (cdr type)) (null (cddr type)))
         (class-combination? (second type)))
        (t nil)))

(defun class-in-type? (precedence type)
  "Evaluate a Boolean class type against a direct instance's class precedence list."
  ;; whether the direct instances of the class with PRECEDENCE list are of TYPE
  (cond ((eq type t) t)
        ((null type) nil)
        ((symbolp type) (and (member (find-class type) precedence) t))
        ((eq (car type) 'and) (every (lambda (x) (class-in-type? precedence x)) (cdr type)))
        ((eq (car type) 'or) (some (lambda (x) (class-in-type? precedence x)) (cdr type)))
        (t (not (class-in-type? precedence (second type))))))

(defun class-combination-subtype? (type1 type2)
  "Decide supported class combinations over registered precedences, or return NIL if inapplicable."
  ;; :YES or :NO, or NIL when the types are not such combinations (or mention no class)
  (when (and (fboundp 'standard-class?) (boundp '*classes*)
             (or (consp type1) (consp type2))
             (class-combination? type1) (class-combination? type2))
    (let ((precedences '()))
      (maphash (lambda (name class)
                 (declare (ignore name))
                 (when (standard-class? class)
                   (let ((precedence (ignore-errors (provisional-class-precedence-list class))))
                     (when precedence (push precedence precedences)))))
               *classes*)
      (if (every (lambda (p) (or (not (class-in-type? p type1)) (class-in-type? p type2))) precedences)
          :yes
          :no))))

(defun subtypep (type1 type2 &optional environment)
  "Return whether TYPE1 is a subtype of TYPE2 and whether that answer is certain."
  (declare (ignore environment))
  (setq type1 (classes-as-types type1) type2 (classes-as-types type2))
  (cond ((type-tree-equal type1 type2) (values t t))
        ((or (null type1) (eq type2 t)) (values t t))
        ;; (AND .. A .. (NOT B) ..) with A a subtype of B is empty (classes have no exact complement)
        ((conflicting-and? type1) (values t t))
        ;; class names, one of them a standard class: precedence lists decide
        ((standard-class-names-subtype? type1 type2)
         (values (eq (standard-class-names-subtype? type1 type2) :yes) t))
        ;; two complex types: by their upgraded part types (CLHS 12.1.5.3)
        ((and (complex-type? type1) (complex-type? type2))
         (values (complex-subtype? type1 type2) t))
        ;; AND, OR and NOT of user classes: decided over the classes there are
        ((class-combination-subtype? type1 type2)
         (values (eq (class-combination-subtype? type1 type2) :yes) t))
        ;; two array types compare exactly, dimensions included
        ((let ((a (array-spec type1)) (b (array-spec type2)))
           (and a b (progn (setq type1 a type2 b) t)))
         (values (array-spec-subtype? type1 type2) t))
        (t (multiple-value-bind (result certain) (parts-subset? (type-parts type1) (type-parts type2))
             (if certain (values result t) (values nil nil))))))
