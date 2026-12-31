;;; -*- mode: lisp; -*-
;;; CLC conversion: source form -> IR (clc-ir.lisp).
;;;
;;; Conversion macroexpands, resolves every name in its lexical environment (clc.lisp) and builds the
;;; IR tree: nodes, and the binding objects they share, with their scoping fields.  It decides
;;; nothing about closures or exits: which variables are closed over or assigned, and which exits
;;; are non-local, is the analysis phase's (clc-analyze.lisp).  LOAD-TIME-VALUE makes a cell, which
;;; the unit gives a constant slot before code generation.

(in-package "DJOS-CLC")

(defparameter +symbol-widetag+ (djos-constants:widetag :symbol)
  "Low header byte identifying heap symbols independently of their TLS index.")

(defvar *current-fn* nil "The function whose body is being converted: the owner of new bindings.")
(defvar *ltv-forms* nil
  "Load-time-value forms of the toplevel form being converted, newest first: (cell . form).")
(defvar *ltv-cells* nil
  "LOAD-TIME-VALUE cells accumulated newest first; the unit assigns their slots in source order.")
(defvar *literal-cells* nil
  "Objects rebuilt once per unit and their load-time cells, keyed by identity.")

(defun hash-table-literal (table)
  "Rebuild TABLE once on the target, never dumping host buckets or function pointers.
Register the empty table before visiting entries so shared and recursive references
use the same load-time cell."
  (let ((cell (cdr (assoc table *literal-cells* :test #'eq))))
    (unless cell
      (setf cell (make-ltv-cell))
      (push (cons table cell) *literal-cells*)
      (push cell *ltv-cells*)
      (push (make-ltv-init-node
             cell (make-gcall-node 'make-hash-table
                                   (mapcar #'const
                                           (list :test (hash-table-test table)
                                                 :size (hash-table-count table)
                                                 :rehash-size (hash-table-rehash-size table)
                                                 :rehash-threshold (hash-table-rehash-threshold table)))))
            *toplevel-nodes*)
      (maphash (lambda (key value)
                 (push (make-gcall-node (sys "PUTHASH")
                                        (list (const key) (make-ltv-ref-node cell) (const value)))
                       *toplevel-nodes*))
               table))
    (make-ltv-ref-node cell)))

(defun load-form-literal (object)
  "Compile MAKE-LOAD-FORM in the unit's top-level scope. Publish the cell
after creation but before initialization so slot values can refer back to it."
  (let ((entry (assoc object *literal-cells* :test #'eq)))
    (when entry
      (unless (cdr entry) (error "Circular MAKE-LOAD-FORM creation for ~S." (type-of object)))
      (return-from load-form-literal (make-ltv-ref-node (cdr entry))))
    (let* ((cell (make-ltv-cell))
           (pending (cons object nil))
           (*current-fn* (let root ((fn *current-fn*))
                           (if (fn/parent fn) (root (fn/parent fn)) fn)))
           (*ltv-forms* nil))
      (push pending *literal-cells*)
      (push cell *ltv-cells*)
      (multiple-value-bind (create init) (make-load-form object)
        (add-toplevel-node (make-ltv-init-node cell (convert create nil)))
        (setf (cdr pending) cell)
        (when init (add-toplevel-node (convert init nil))))
      (make-ltv-ref-node cell))))

(defun literal-array-contents (array dimensions index)
  "Return nested initial contents and the next unread row-major index.
An empty dimension consumes no elements; a scalar consumes exactly one."
  (if (endp dimensions)
      (values (row-major-aref array index) (1+ index))
      (let collect-rows ((n (first dimensions)) (at index) (rows nil))
        (if (zerop n)
            (values (nreverse rows) at)
            (multiple-value-bind (row next) (literal-array-contents array (rest dimensions) at)
              (collect-rows (1- n) next (cons row rows)))))))

(defun const (x)
  "Construct IR for literal X. Rebuild hash tables, pathnames, named classes and nontrivial arrays on the
target rather than embedding host objects in the unit."
  ;; a literal pathname is rebuilt from its namestring when evaluated (pathnames are not dumpable)
  (cond ((hash-table-p x) (hash-table-literal x))
        ((pathnamep x)
         (make-gcall-node 'parse-namestring (list (make-const-node (namestring x)))))
        ((and (typep x 'class) (class-name x) (eq (find-class (class-name x) nil) x))
         ;; a literal class (from #. in the source) is looked up by name
         (make-gcall-node 'find-class (list (make-const-node (class-name x)))))
        ((and (arrayp x) (not (simple-vector-p x)) (not (stringp x)))
         ;; a multidimensional or specialised array literal: rebuilt from its contents when evaluated
         (let ((dimensions (array-dimensions x)))
           (make-gcall-node 'make-array
                            (list (make-const-node dimensions) (make-const-node :element-type)
                                  (make-const-node (array-element-type x)) (make-const-node :initial-contents)
                                  (const (literal-array-contents x dimensions 0))))))
        #-sbcl
        ((djos-system::needs-load-form? x) (load-form-literal x))
        ((and (or (consp x) (simple-vector-p x)) (rebuilt-literal-inside? x))
         ;; a list or vector holding such a literal: built by code too
         (if (consp x)
             (make-gcall-node 'cons (list (const (car x)) (const (cdr x))))
             (make-gcall-node 'coerce (list (const (coerce x 'list)) (make-const-node 'simple-vector)))))
        (t (make-const-node x))))

(defun rebuilt-literal-inside? (x)
  "True if the list or vector X holds a literal CONST rebuilds with code."
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((walk (y)
               (cond ((or (hash-table-p y) (pathnamep y) (typep y 'class)) t)
                     ((and (arrayp y) (not (simple-vector-p y)) (not (stringp y))) t)
                     #-sbcl
                     ((djos-system::needs-load-form? y) t)
                     ((gethash y seen) nil)
                     ((consp y) (setf (gethash y seen) t) (or (walk (car y)) (walk (cdr y))))
                     ((simple-vector-p y) (setf (gethash y seen) t) (some #'walk y))
                     (t nil))))
      (walk x))))

(defvar *special-operators* (make-hash-table :test #'eq)
  "Table of source operators with dedicated conversion rules. Each handler receives the entire
form and its lexical environment and returns IR.")

(defmacro define-special (name (form env) &body body)
  "Register the converter for NAME, binding FORM to the original expression and ENV to its
lexical scope. BODY must return a node."
  `(setf (gethash ',name *special-operators*) (lambda (,form ,env) ,@body)))

(defvar *primitives* (make-hash-table :test #'eq)
  "Map a primitive name to (minimum-arity maximum-arity emitter). A NIL maximum accepts
any number of operands above the minimum, including the minimum itself.")

(defun primitive? (symbol nargs)
  "Check whether SYMBOL has a registered emitter accepting NARGS, treating a missing upper arity
bound as unlimited."
  (let ((p (gethash symbol *primitives*)))
    (and p (<= (first p) nargs) (or (null (second p)) (<= nargs (second p))))))

(defun convert-body (forms env)
  "Convert FORMS in order in ENV. Return the shared NIL node for an empty body and avoid a
sequence wrapper for a single form."
  (cond ((null forms) +nil-node+)
        ((null (rest forms)) (convert (first forms) env))
        (t (make-seq-node (mapcar (lambda (f) (convert f env)) forms)))))

(defun convert-arguments (forms env)
  "Convert each argument in source order in the same lexical environment, returning the argument
nodes for the call."
  (mapcar (lambda (a) (convert a env)) forms))

(defun written-forms (name lambda-list forms)
  "An EQ table of the conses in a function's LAMBDA-LIST and FORMS as written.  The implicit block of a
function called NAME is left out: nobody wrote it."
  (let ((table (make-hash-table :test #'eq))
        (block-name (if (consp name) (second name) name)))
    (labels ((walk (x)
               (when (and (consp x) (not (gethash x table)))
                 (setf (gethash x table) t)
                 (walk (car x))
                 (walk (cdr x)))))
      (walk lambda-list)
      (walk (let ((form (first forms)))
              (if (and name (consp form) (null (rest forms)) (eq (first form) 'block)
                       (eq (second form) block-name))
                  (cddr form)
                  forms))))
    table))

(defconstant +source-text-limit+ 240 "The most characters kept of an expression's source text.")

(defun source-text (form)
  "FORM as the stepper shows it: abbreviated, on one line, in the package its symbols were read in."
  (let ((text (handler-case
                  (let ((*print-pretty* nil) (*print-case* :downcase) (*print-length* 12) (*print-level* 8)
                        (*print-circle* nil) (*print-readably* nil) (*print-base* 10) (*print-radix* nil)
                        (*print-escape* t) (*print-gensym* nil))
                    (substitute #\Space #\Newline (prin1-to-string form)))
                (error () "#<unprintable source>"))))
    (if (> (length text) +source-text-limit+)
        (concatenate 'string (subseq text 0 (- +source-text-limit+ 3)) "...")
        text)))

(defun convert (form env)
  "Translate one source expression into IR in ENV, noting its text on the node if the function records
its source and the expression was written there.  The innermost expression keeps a node to itself."
  (let ((node (convert-form form env)))
    (when (and *source-forms* (consp form) (gethash form *source-forms*)
               (null (node/source node)) (not (immutable-leaf? node)))
      (setf (node/source node) (source-text form)))
    node))

(defun convert-form (form env)
  "Translate one source expression into IR in ENV, distinguishing literals, variables, immediate
lambda applications and operator forms."
  (cond ((null form) +nil-node+)
        ((eq form t) (const t))
        ((keywordp form) (const form))
        ((symbolp form) (convert-symbol form env))
        ((host-global-function-name form) (convert-global-function-literal form env))
        ((packagep form) (convert-package-literal form env))
        ((gethash form *expander-sources*) (convert-expander-literal form))
        ((atom form) (const form))
        ((quasiquote-form? form) (convert (qq-expand (second form)) env))
        ((let ((replacement (malformed-replacement form))) (and replacement (convert replacement env))))
        ((consp (car form)) (convert `(funcall ,(car form) ,@(cdr form)) env))
        (t (convert-compound form env))))

(defun convert-symbol (symbol env)
  "Resolve SYMBOL in value position. Prefer lexical bindings and local symbol macros before
consulting global expansions, constants and dynamic values."
  (let ((entry (lookup :var symbol env)))
    (cond ((and entry (eq (first entry) :var))
           (let ((var (third entry)))
             (if (var/special var)
                 (make-gref-node symbol)
                 (make-ref-node var))))
          ((and entry (eq (first entry) :symbol-macro)) (convert (third entry) env))
          (entry (make-gref-node symbol))   ; locally declared special
          ((nth-value 1 (global-symbol-macro symbol)) (convert (global-symbol-macro symbol) env))
          ((nth-value 1 (global-constant symbol))
           (let ((value (global-constant symbol)))
             (if (or (numberp value) (characterp value) (symbolp value) (stringp value))
                 (const value)
                 (make-gref-node symbol))))
          (t (make-gref-node symbol)))))

(defvar *use-compiler-macros* nil
  "Opt in to compiler macro expansion of eligible global calls.")
(defvar *optimize*)

(defun defined-name (form)
  "The function name that FORM, what a DEFUN or DEFMACRO expands into, defines, as a cell's symbol; or NIL."
  (and (consp form) (eq (first form) 'djos-system::install-definition)
       (consp (second form)) (eq (first (second form)) 'quote) (second (second form))))

(defun forget-definition (form)
  "FORM may replace a function: later calls in this unit no longer get the body or the slot access it had."
  (let ((name (and *inline-definitions* (defined-name form))))
    (when name
      (setf (gethash name *inline-definitions*) nil)
      (when *inline-bodies* (remhash name *inline-bodies*))
      ;; a function of an accessor's name replaces it
      (remhash name *structure-functions*))))

(defun convert-toplevel (form env)
  "Keep the converted closure of a top-level DEFUN for later calls in this unit, and the body of one declaimed INLINE for
later units.  Converting it forgets a previous definition first (FORGET-DEFINITION), so that recursive calls are calls."
  (let ((name (and *inline-definitions* (defined-name form))))
    (let ((node (convert form env)))
      (when (and name (gcall-node? node) (null (fourth form)))
        (let ((closure (second (gcall-node/args node))))
          (when (closure-node? closure)
            (setf (gethash name *inline-definitions*) (closure-node/fn closure)
                  node (save-definition name (closure-node/fn closure) node)))))
      node)))

(defun save-definition (name fn node)
  "Keep the body of FN, NAME's new definition, for the units compiled later, if NAME is declaimed INLINE (D202).  NODE
installs the definition; the node to use instead, which in a unit that is no part of a build saves the body when loaded."
  (let ((body (and (eq (inline-policy name nil) 'inline) (saved-body fn))))
    (cond ((null body) node)
          (*inline-bodies* (setf (gethash name *inline-bodies*) body) node)
          (t (make-gcall-node (sys "NOTE-INLINE-BODY") (list node (const name) (const body)))))))

(defun inline-definition (name)
  "The FN whose body an INLINE call of the global function NAME may copy, or NIL: this unit's definition, else the body
saved by a unit before it in the build, or by a file that was loaded."
  (multiple-value-bind (fn known?) (gethash name *inline-definitions*)
    (if known?
        fn
        (let ((body (if *inline-bodies*
                        (gethash name *inline-bodies*)
                        #+sbcl nil #-sbcl (djos-system::loaded-inline-body name))))
          (setf (gethash name *inline-definitions*) (and body (restored-fn body)))))))

(defconstant +inline-budget+ 512 "The most IR nodes an INLINE call copies.")

(defun saved-body (fn)
  "FN, fresh from conversion, as a list RESTORED-FN makes an equal function of in another unit, or NIL.  Macros are expanded
and names resolved in it, so what they mean where the call is does not matter.  See SAVED-FN for the list.
Declined are what INLINE-COPY declines, LOAD-TIME-VALUE, and literals with an identity, which a copy in another file
would not share."
  (let ((numbers (make-hash-table :test #'eq)) (budget +inline-budget+))
    (labels ((decline () (return-from saved-body nil))
             (portable-symbol (symbol) (if (or (null symbol) (symbol-package symbol)) symbol (decline)))
             (shown-name (name) (and (symbolp name) (symbol-package name) name))
             (number (thing) (or (gethash thing numbers) (setf (gethash thing numbers) (hash-table-count numbers))))
             (saved-variable (var)
               (list (number var)
                     (if (var/special var) (portable-symbol (var/name var)) (shown-name (var/name var)))
                     (and (var/special var) t) (var/check var) (var/elements var) (var/notinline var)
                     (var/trusted var) (var/hint var)))
             (saved-fn (fn)
               ;; (name required-names optional-names rest? body)
               (when (fn/raw fn) (decline))
               (multiple-value-bind (required optional) (parse-lambda-list (fn/lambda-list fn))
                 (list (shown-name (fn/name fn)) (mapcar #'shown-name required)
                       (mapcar (lambda (spec) (shown-name (first spec))) optional)
                       (and (fn/rest? fn) t) (save (fn/body fn)))))
             (field (type value)
               (case type
                 ((:node) (save value))
                 ((:nodes) (mapcar #'save value))
                 ((:items) (mapcar (lambda (item) (if (node? item) (save item) (tag/index item))) value))
                 ((:var :blk) (number value))
                 ((:vars) (mapcar #'saved-variable value))
                 ((:tb) (cons (number value) (mapcar (lambda (tag) (shown-name (tag/name tag))) (tb/tags value))))
                 ((:tag) (cons (number (tag/tb value)) (tag/index value)))
                 ((:fn) (saved-fn value))
                 ((:symbol) (if (symbolp value) (portable-symbol value) (decline)))
                 ((:datum) (cond ((symbolp value) (portable-symbol value))
                                 ((or (numberp value) (characterp value)) value)
                                 (t (decline))))
                 (t (decline))))
             (save (node)
               (when (minusp (decf budget)) (decline))
               ;; the keywords a &KEY list accepts: a literal, but no program sees it
               (when (and (gcall-node? node) (eq (gcall-node/name node) (sys "CHECK-KEYS")))
                 (destructuring-bind (keys accepted others) (gcall-node/args node)
                   (return-from save
                     (list :gcall (gcall-node/name node)
                           (list (save keys) (list :const (const-node/value accepted)) (save others))))))
               (cons (node/kind node)
                     (mapcan (lambda (description)
                               (unless (fourth description)
                                 (list (field (second description) (funcall (third description) node)))))
                             (node-fields node)))))
      (saved-fn fn))))

(defun restored-fn (saved)
  "The function that SAVED, a SAVED-BODY, describes, to be copied by INLINE-COPY.  Each binding is saved where it is made,
before what refers to it, and belongs to the function it is made in."
  (let ((things (make-hash-table)))
    (labels ((restore-fn (saved parent)
               (destructuring-bind (name required optional rest? body) saved
                 (flet ((shown (name) (or name (make-symbol "ARG"))))
                   (let ((fn (make-fn :name name :parent parent :nreq (length required) :nopt (length optional) :rest? rest?
                                      :lambda-list (append (mapcar #'shown required)
                                                           (when optional (cons '&optional (mapcar #'shown optional)))))))
                     (setf (fn/body fn) (restore body fn))
                     fn))))
             (restore-variable (saved fn)
               ;; files compiled before D223 save six fields
               (destructuring-bind (number name special check elements notinline &optional trusted hint) saved
                 (let ((var (make-var (or name (make-symbol "VAR")) special fn check elements trusted hint)))
                   (setf (var/notinline var) notinline
                         (gethash number things) var))))
             (restore-tagbody (saved fn)
               (destructuring-bind (number &rest names) saved
                 (let ((tb (make-tb :owner fn)) (index -1))
                   (setf (tb/tags tb) (mapcar (lambda (name) (make-tag :name name :tb tb :index (incf index))) names)
                         (gethash number things) tb))))
             (field (type value fn)
               (case type
                 ((:node) (restore value fn))
                 ((:nodes) (mapcar (lambda (node) (restore node fn)) value))
                 ((:var) (gethash value things))
                 ((:vars) (mapcar (lambda (variable) (restore-variable variable fn)) value))
                 ;; the BLOCK comes before its RETURNs
                 ((:blk) (or (gethash value things) (setf (gethash value things) (make-blk :name nil :owner fn))))
                 ((:tb) (restore-tagbody value fn))
                 ((:tag) (nth (cdr value) (tb/tags (gethash (car value) things))))
                 ((:fn) (restore-fn value fn))
                 (t value)))
             (restore (saved fn)
               (destructuring-bind (kind &rest values) saved
                 (if (eq kind :tagbody)
                     (destructuring-bind (tb items) values
                       (let ((tb (restore-tagbody tb fn)))
                         (make-tagbody-node tb (mapcar (lambda (item) (if (integerp item) (nth item (tb/tags tb)) (restore item fn)))
                                                       items))))
                     (apply (gethash kind *node-constructors*)
                            (mapcar (lambda (description value) (field (second description) value fn))
                                    (remove-if #'fourth (gethash kind *node-kinds*))
                                    values))))))
      (restore-fn saved nil))))

(defun inline-copy (fn nargs)
  "Copy a small converted function for the existing immediate-lambda inliner, with the functions it makes closures of.
Bindings, exits and tags made in it are fresh, so that the copy shares no analysis state; free references stay.  Decline a
function of more than +INLINE-BUDGET+ nodes.  Never expand macros twice."
  (when (and fn *optimize* (inlinable? fn nargs))
    (let ((fresh (make-hash-table :test #'eq)) (budget +inline-budget+))
      (labels ((resolve (old) (gethash old fresh old))
               (copy-variable (var owner)
                 (let ((new (make-var (var/name var) (var/special var) owner (var/check var) (var/elements var)
                                      (var/trusted var) (var/hint var))))
                   (setf (var/notinline new) (var/notinline var)
                         (gethash var fresh) new)))
               (copy-variables (vars owner) (mapcar (lambda (var) (copy-variable var owner)) vars))
               (copy-tagbody (tb owner)
                 (let ((new (make-tb :owner owner)))
                   (setf (tb/tags new)
                         (mapcar (lambda (tag)
                                   (setf (gethash tag fresh) (make-tag :name (tag/name tag) :tb new :index (tag/index tag))))
                                 (tb/tags tb)))
                   new))
               (copy-fn (fn parent)
                 (when (fn/raw fn) (return-from inline-copy nil))
                 (let ((copy (make-fn :name (fn/name fn) :parent parent :lambda-list (fn/lambda-list fn)
                                      :nreq (fn/nreq fn) :nopt (fn/nopt fn) :rest? (fn/rest? fn))))
                   (setf (fn/body copy) (rewrite (fn/body fn) copy))
                   copy))
               (rewrite (node owner)
                 (when (minusp (decf budget)) (return-from inline-copy nil))
                 (flet ((again (node) (rewrite node owner)))
                   (case (node/kind node)
                     (:closure (make-closure-node (copy-fn (closure-node/fn node) owner)))
                     (:ref (make-ref-node (resolve (ref-node/var node))))
                     (:set (make-set-node (resolve (set-node/var node)) (again (set-node/value node))))
                     ;; the initial values are outside the scope of the variables
                     (:bind (let ((inits (mapcar #'again (bind-node/inits node))))
                              (make-bind-node (copy-variables (bind-node/vars node) owner) inits (again (bind-node/body node)))))
                     (:mvbind (let ((form (again (mvbind-node/form node))))
                                (make-mvbind-node (copy-variables (mvbind-node/vars node) owner) form
                                                  (again (mvbind-node/body node)))))
                     (:block (let* ((old (block-node/blk node)) (new (make-blk :name (blk/name old) :owner owner)))
                               (setf (gethash old fresh) new)
                               (make-block-node new (again (block-node/body node)))))
                     (:return (make-return-node (resolve (return-node/blk node)) (again (return-node/value node))))
                     (:tagbody (let ((tb (copy-tagbody (tagbody-node/tb node) owner)))
                                 (make-tagbody-node tb (mapcar (lambda (item) (if (tag? item) (resolve item) (again item)))
                                                               (tagbody-node/items node)))))
                     (:go (make-go-node (resolve (go-node/tag node))))
                     (t (map-node #'again node))))))
        (make-closure-node (copy-fn fn *current-fn*))))))

(defun local-function-ref (entry policy)
  "Retain a requested call boundary even if this is the binding's only use."
  (when (eq policy 'notinline) (setf (var/notinline (third entry)) t))
  (make-ref-node (third entry)))

(defun convert-local-call (entry args env)
  "Apply the call site's policy to the specific lexical binding in ENTRY."
  (let ((policy (inline-policy (second entry) env)))
    (make-call-node (or (and (eq policy 'inline) (inline-copy (fourth entry) (length args)))
                        (local-function-ref entry policy))
                    (convert-arguments args env))))

(defun convert-compound (form env)
  "Resolve the operator in a nonempty call. Lexical functions and macros take precedence over
special converters, global macros, primitives and global calls."
  (let* ((op (car form))
         (entry (lookup :fun op env))
         (special (gethash op *special-operators*)))
    (cond ((and entry (eq (first entry) :fun))
           (convert-local-call entry (rest form) env))
          ((and entry (eq (first entry) :macro))
           (convert (expand-macro-form (third entry) form env) env))
          ((and special (not (and (member op '(funcall values)) (eq (inline-policy op env) 'notinline))))
           (funcall special form env))
          ((global-macro-function op)
           (convert (expand-macro-form (global-macro-function op) form env) env))
          (t (convert-global-call form env)))))

(defun constant-test (keys env)
  "The function form of a call's keyword arguments KEYS if they are exactly :TEST and #'NAME or 'NAME
for an ordinary function, else NIL. A quoted name means the global function, so a lexical one of that
name in ENV declines it."
  (when (and (consp keys) (eq (first keys) :test) (consp (cdr keys)) (null (cddr keys)))
    (let ((test (second keys)))
      (when (and (consp test) (member (first test) '(quote function)) (consp (cdr test)) (null (cddr test)))
        (let* ((name (second test)) (entry (and name (symbolp name) (lookup :fun name env))))
          (when (and name (symbolp name)
                     (if entry
                         (and (eq (first test) 'function) (eq (first entry) :fun))
                         (not (or (global-macro-function name) (gethash name *special-operators*)))))
            `(function ,name)))))))

(defun eq-comparable-literal? (form)
  "True if FORM is a constant that EQL compares as EQ does: a quoted symbol, a keyword, NIL, T, a
character or an integer that is a fixnum on the target."
  (or (null form) (eq form t) (keywordp form) (characterp form)
      (typep form '(signed-byte 63))
      (and (consp form) (eq (first form) 'quote) (consp (cdr form)) (symbolp (second form)))))

(defun list-search-form (form env)
  "FORM, a call of ASSOC or MEMBER, as a loop that calls its constant :TEST directly, or NIL if FORM
is any other call. Without keywords the test is EQL, which differs from EQ only for numbers: whether
the item is one is decided once, before the loop, or here for a literal item. The loop binds its
variables after evaluating the arguments and otherwise contains only the test's name, so the fixed
names capture nothing (GENSYM names could differ between hosts)."
  (let* ((test (and (member (first form) '(assoc member)) (consp (cddr form))
                    (if (cdddr form) (constant-test (cdddr form) env) '(function eql))))
         (eql? (and (equal test '(function eql)) (not (eq (inline-policy 'eql env) 'notinline))))
         (literal? (and eql? (eq-comparable-literal? (second form)))))
    (flet ((matches (element)
             "The form comparing the item with ELEMENT, a form that may be evaluated only once."
             (cond (literal? `(eq djos-system::search-item ,element))
                   (eql? `(cl:let ((djos-system::search-element ,element))
                            (if (eq djos-system::search-item djos-system::search-element)
                                t
                                (if djos-system::search-number
                                    (eql djos-system::search-item djos-system::search-element)
                                    nil))))
                   (t `(funcall ,test djos-system::search-item ,element)))))
      (when test
        `(cl:let ((djos-system::search-item ,(second form)) (djos-system::search-list ,(third form)))
           (cl:let (,@(when (and eql? (not literal?))
                        '((djos-system::search-number (if (djos-system::fixnum? djos-system::search-item)
                                                          nil
                                                          (numberp djos-system::search-item))))))
             (block djos-system::search
               (tagbody
                djos-system::search-next
                  (if (endp djos-system::search-list) (return-from djos-system::search nil) nil)
                  ,(if (eq (first form) 'member)
                       `(if ,(matches '(djos-system::%car djos-system::search-list))
                            (return-from djos-system::search djos-system::search-list)
                            nil)
                       `(cl:let ((djos-system::search-pair (djos-system::%car djos-system::search-list)))
                          (if (if djos-system::search-pair ,(matches '(car djos-system::search-pair)) nil)
                              (return-from djos-system::search djos-system::search-pair)
                              nil)))
                  (setq djos-system::search-list (djos-system::%cdr djos-system::search-list))
                  (go djos-system::search-next)))))))))

(defun property-search-form (form)
  "FORM, a call of GET, as a loop over the symbol's property list, or NIL if FORM is any other call or
has a wrong number of arguments. SYMBOL-PLIST handles NIL and T, whose lists are kept aside, and the
type error. The names capture nothing, as in LIST-SEARCH-FORM."
  (when (and (eq (first form) 'get) (<= 2 (length (rest form)) 3))
    `(cl:let ((djos-system::search-symbol ,(second form)) (djos-system::search-item ,(third form))
              (djos-system::search-default ,(fourth form)))
       (cl:let ((djos-system::search-list
                  (if (if (djos-system::other-pointer? djos-system::search-symbol)
                          ;; T has a symbol's header but no slots
                          (if (eq djos-system::search-symbol t)
                              nil
                              (= (djos-system::%widetag djos-system::search-symbol) ,+symbol-widetag+))
                          nil)
                      (djos-system::%symbol-ref djos-system::search-symbol 2)
                      (symbol-plist djos-system::search-symbol))))
         (block djos-system::search
           (tagbody
            djos-system::search-next
              (if djos-system::search-list
                  (if (eq (car djos-system::search-list) djos-system::search-item)
                      (return-from djos-system::search (car (cdr djos-system::search-list)))
                      nil)
                  (return-from djos-system::search djos-system::search-default))
              (setq djos-system::search-list (cdr (cdr djos-system::search-list)))
              (go djos-system::search-next)))))))

(defun djos-system::note-structure-functions (name predicate accessors)
  "At the end of a toplevel DEFSTRUCT of NAME, let the unit's later calls of its PREDICATE (or NIL) and of
ACCESSORS, a list of (reader index read-only? type), be open-coded. They share one constant, the layout,
stored when the unit is loaded. A structure of another unit is not known here, since whether the
compiler has seen it could differ between the host and the target."
  (when (and *structure-functions* (not (eq *toplevel-mode* :host-only)))
    (let ((cell (make-ltv-cell)))
      (push cell *ltv-cells*)
      (push (make-ltv-init-node cell (make-gcall-node 'djos-system::find-layout (list (const name)))) *toplevel-nodes*)
      (when predicate
        (setf (gethash predicate *structure-functions*) (list 'djos-system::%structure-test cell nil t)))
      (dolist (accessor accessors)
        (destructuring-bind (reader index read-only? &optional (type t)) accessor
          (setf (gethash reader *structure-functions*) (list 'djos-system::%structure-read cell index type))
          (unless read-only?
            (setf (gethash (setf-function-symbol reader) *structure-functions*)
                  (list 'djos-system::%structure-write cell index type))))))))

(defun structure-function-node (op args env)
  "The open-coded call of OP, a function of a structure this unit defined, or NIL."
  (let ((entry (and *structure-functions* (gethash op *structure-functions*))))
    (when entry
      (destructuring-bind (primitive cell index type) entry
        (when (= (length args) (if (eq primitive 'djos-system::%structure-write) 2 1))
          (let ((nodes (convert-arguments args env)) (use (and (not (eq type t)) (declared-type-use '() env))))
            ;; the slot's type is declared of what is stored, first of the writer's arguments, and of what is read
            (when (and use (eq primitive 'djos-system::%structure-write))
              (setf nodes (cons (typed-node type (first nodes) use) (rest nodes))))
            (let ((node (make-prim-node primitive
                                        (append nodes (list (make-ltv-ref-node cell) (const index) (const op))))))
              (if (and (eq use :trust) (eq primitive 'djos-system::%structure-read))
                  (typed-node type node use)
                  node))))))))

(defparameter *steps-and-signs*
  '((1+ + 1) (1- - 1) (zerop = 0) (plusp > 0) (minusp < 0))
  "Functions of one number that are a primitive of it and a constant (D176).")

(defparameter *two-argument-functions* '((append . djos-system::append-two) (nconc . djos-system::nconc-two))
  "Functions of a &REST list with what does the same for two arguments without making the list.")

(defparameter *list-accessors*
  '((first car) (rest cdr) (second cdr car) (third cdr cdr car) (fourth cdr cdr cdr car)
    (caar car car) (cadr cdr car) (cdar car cdr) (cddr cdr cdr)
    (caaar car car car) (caadr cdr car car) (cadar car cdr car) (caddr cdr cdr car)
    (cdaar car car cdr) (cdadr cdr car cdr) (cddar car cdr cdr) (cdddr cdr cdr cdr) (cadddr cdr cdr cdr car))
  "Functions of one list with the primitives they apply to it, in order.")

;; Not of comparisons, MAX or MIN: those would need their arguments twice.
(defparameter *left-associative* '(+ - * / logand logior logxor)
  "Functions whose call with more than two arguments is a chain of calls with two (D182).")

(defun chained-node (op args env)
  "A call of OP with more than two arguments as nested primitives of two, from the left as the function
itself works, or NIL."
  (when (and (> (length args) 2) (member op *left-associative*))
    (let ((nodes (convert-arguments args env)))
      (fold-left (lambda (a b) (make-prim-node op (list a b))) (first nodes) (rest nodes)))))

(defun aref-node (op args env)
  "A call of OP, AREF or its setter, with one or two subscripts as a primitive (D177, D181), or
NIL. AREF itself takes more than one as a list. CHAR reads like AREF (D182)."
  (let ((read? (or (eq op 'aref) (and (eq op 'char) (= (length args) 2)))))
    (when (or read? (eq op (setf-function-symbol 'aref)))
      (case (- (length args) (if read? 1 2))
        (1 (make-prim-node (if read? 'djos-system::%aref1 'djos-system::%set-aref1) (convert-arguments args env)))
        (2 (make-prim-node (if read? 'djos-system::%aref2 'djos-system::%set-aref2) (convert-arguments args env)))))))

(defun convert-global-call (form env)
  "NOTINLINE requires a late global lookup, even for primitives and compiler macros."
  ;; a DEFUN anywhere, also one inside a LET or a function, which has no body to keep
  (forget-definition form)
  (let* ((op (first form)) (args (rest form)) (policy (inline-policy op env)))
    (cond ((eq policy 'notinline) (make-gcall-node op (convert-arguments args env)))
          ;; ATOM is (NOT (CONSP x)): as the test of an IF, the optimizer drops the NOT
          ((and (eq op 'atom) (= (length args) 1))
           (make-prim-node 'not (list (make-prim-node 'consp (convert-arguments args env)))))
          ((primitive? op (length args)) (make-prim-node op (convert-arguments args env)))
          ((and (assoc op *steps-and-signs*) (= (length args) 1))
           (destructuring-bind (primitive constant) (rest (assoc op *steps-and-signs*))
             (make-prim-node primitive (append (convert-arguments args env) (list (const constant))))))
          ((and (assoc op *two-argument-functions*) (= (length args) 2))
           (make-gcall-node (cdr (assoc op *two-argument-functions*)) (convert-arguments args env)))
          ((and (assoc op *list-accessors*) (= (length args) 1))
           (fold-left (lambda (node primitive) (make-prim-node primitive (list node)))
                      (convert (first args) env) (rest (assoc op *list-accessors*))))
          ((chained-node op args env))
          ((aref-node op args env))
          ((structure-function-node op args env))
          (t (let* ((expander (and *use-compiler-macros* (compiler-macro-function op #-sbcl env)))
                    (expanded (cond ((list-search-form form env)) ((property-search-form form)) (expander (funcall expander form env)) (t form))))
               (if (eq expanded form)
                   (let ((copy (and (eq policy 'inline) *inline-definitions*
                                    (inline-copy (inline-definition op) (length args))))
                         (nodes (convert-arguments args env)))
                     (if copy (make-call-node copy nodes) (make-gcall-node op nodes)))
                   (convert expanded env)))))))

;;; ---- the special operators

(define-special quote (form env)
  "Convert a literal without evaluating it, reconstructing host-only objects such as named
functions, packages and macro expanders for the target."
  (cond ((host-global-function-name (second form)) (convert-global-function-literal (second form) env))
        ((packagep (second form)) (convert-package-literal (second form) env))
        ((and (functionp (second form)) (gethash (second form) *expander-sources*))
         (convert-expander-literal (second form)))
        (t (const (unquasiquote (second form))))))

;;; A function is no externalizable object (CLHS 3.2.4), but a literal one that is the global
;;; definition of a name on the host (#.(SYMBOL-FUNCTION 'F) read while the unit's forms are also
;;; evaluated on the host) stands for that name's definition on the target, fetched where it is used
(defun host-global-function-name (x)
  "Return X's name only when its current global function definition is exactly X. Exclude macros
and special operators that cannot be reconstructed as ordinary function values."
  (and (functionp x)
       (let ((name (nth-value 2 (function-lambda-expression x))))
         (and (or (and (symbolp name) name) (and (consp name) (eq (car name) 'setf) (symbolp (second name))))
              (fboundp name) (not (and (symbolp name) (or (macro-function name) (special-operator-p name))))
              (eq (fdefinition name) x)
              name))))

(defun convert-global-function-literal (x env)
  "Replace a known host function object with a target FDEFINITION lookup by its global name."
  (convert `(fdefinition ',(host-global-function-name x)) env))

;;; A literal package (a macro may splice one into its expansion, as ansi-test's DEF-PPRINT-TEST
;;; does): the target package of that name, looked up when the code runs
(defun convert-package-literal (x env)
  "Generate a target FIND-PACKAGE lookup for X, translating the host package name before
embedding the name as a constant."
  (let ((name (package-name x)))
    (convert `(find-package ,(or (cdr (assoc name *host-to-target-packages* :test #'string=)) name)) env)))

;;; A literal host expander of a local macro (MACRO-FUNCTION with a MACROLET's environment, quoted
;;; into the expansion): the same expander compiled for the target, from its source.  A MACROLET's
;;; expander is defined in the null lexical environment but for local macro definitions (CLHS
;;; MACROLET), so only those come along; one closure per evaluation, as a function literal is one
;;; object per evaluation of its code
(defun convert-expander-literal (x)
  "Recompile a quoted host macro expander from its recorded lambda source and captured macro
environment."
  (destructuring-bind (source macros) (gethash x *expander-sources*)
    (convert `(function ,source) macros)))

(defun contains-quasiquote? (x)
  "Search conses and simple vectors for SBCL backquote or comma syntax, visiting shared or cyclic
containers at most once."
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((walk (x)
               (cond ((or (comma? x) (quasiquote-form? x)) t)
                     ((and (consp x) (not (gethash x seen)))
                      (setf (gethash x seen) t)
                      (or (walk (car x)) (walk (cdr x))))
                     ((and (simple-vector-p x) (not (gethash x seen)))
                      (setf (gethash x seen) t)
                      (some #'walk x))
                     (t nil))))
      (walk x))))

(defun unquasiquote (x)
  "Quoted data X with the host reader's quasiquote structures replaced by their expansions, as
the target reader expands backquote (code quoted for EVAL on the target)."
  (if (contains-quasiquote? x)
      (labels ((walk (x)
                 (cond ((quasiquote-form? x) (walk (qq-expand (second x))))
                       ((consp x) (cons (walk (car x)) (walk (cdr x))))
                       ((simple-vector-p x) (map 'simple-vector #'walk x))
                       (t x))))
        (walk x))
      x))

(define-special if (form env)
  "Build a conditional node with separately converted branches; an omitted alternative converts
to NIL."
  (make-if-node (convert (second form) env) (convert (third form) env) (convert (fourth form) env)))

(define-special progn (form env)
  "Convert the body as a sequence whose last expression supplies the result values."
  (convert-body (cdr form) env))

(define-special setq (form env)
  "Convert successive name and value pairs into assignments in source order, retaining the final
assignment's value."
  (let ((pairs (cdr form)) (nodes '()))
    (do () ((null pairs))
      (let ((name (pop pairs)) (value (pop pairs)))
        (push (convert-setq name value env) nodes)))
    (cond ((null nodes) +nil-node+)
          ((null (rest nodes)) (first nodes))
          (t (make-seq-node (nreverse nodes))))))

(defun convert-setq (name value env)
  "Resolve NAME as a lexical store, a SETF of a symbol-macro expansion, or a dynamic value-cell
store. VALUE is still a source form.  NAME is no constant (FORM-PROBLEM)."
  (let ((entry (lookup :var name env)))
    (cond ((and entry (eq (first entry) :var) (not (var/special (third entry))))
           (make-set-node (third entry) (checked-value (third entry) (convert value env))))
          ((and entry (eq (first entry) :symbol-macro))
           (convert `(setf ,(third entry) ,value) env))
          ((and (null entry) (nth-value 1 (global-symbol-macro name)))
           (convert `(setf ,(global-symbol-macro name) ,value) env))
          (t (make-gset-node name (convert value env))))))

(defun bind-environment (vars env decls)
  "Extend ENV with bindings and the body's declaration specifiers for macro expanders."
  (let ((env env))
    (when decls (push (list :declarations nil decls) env))
    (dolist (v vars) (push (list :var (var/name v) v) env))
    (dolist (s (declared-specials decls))
      (unless (find s vars :key #'var/name) (push (list :special s) env)))
    env))

(defvar *restricted-conversion* nil
  "When true, lower named LET iteration to local IR branches so checked units need neither a
recursive call nor a closure.")

(defun float-type-format (type)
  "The check for a float format's type specifier, whose limits, if any, are not checked, or NIL (D183)."
  (case (if (consp type) (first type) type)
    ((single-float short-float) :single-float)
    ((double-float long-float) :double-float)))

(defun float-check (check)
  "CHECK if it is a float format's, else NIL."
  (and (member check '(:single-float :double-float)) check))

(defun integer-type-bounds (type)
  "The inclusive bounds of the integers TYPE names, as two values, if both are given; else NIL."
  (flet ((bound (x step)
           (cond ((integerp x) x)
                 ((and (consp x) (integerp (first x)) (null (rest x))) (+ (first x) step)))))
    (if (eq type 'bit)
        (values 0 1)
        (when (and (consp type) (null (cdddr type)))
          (destructuring-bind (head &optional a b) type
            (case head
              (integer (let ((low (bound a 1)) (high (bound b -1))) (if (and low high) (values low high) nil)))
              (mod (if (and (integerp a) (plusp a)) (values 0 (1- a)) nil))
              (unsigned-byte (if (typep a '(integer 1 64)) (values 0 (1- (ash 1 a))) nil))
              (signed-byte (if (typep a '(integer 1 64)) (values (- (ash 1 (1- a))) (1- (ash 1 (1- a)))) nil))))))))

(defun type-check (type)
  "The check every value of TYPE passes, or NIL if there is none, and whether nothing else passes it.
Restricted units have no condition handler."
  (cond (*restricted-conversion* (values nil nil))
        ((eq type 'fixnum) (values :fixnum t))
        ((float-type-format type) (values (float-type-format type) (atom type)))
        (t (multiple-value-bind (low high) (integer-type-bounds type)
             (cond ((null low) (values nil nil))
                   ((<= 0 low high 255) (values :octet (and (= low 0) (= high 255))))
                   ((within-check? (cons low high) :fixnum) (values :fixnum nil))
                   (t (values nil nil)))))))

(defun binding-elements (name decls)
  "The float format that DECLS give the elements of the array NAME, or NIL."
  (dolist (decl decls nil)
    (let* ((explicit (eq (first decl) 'type)) (type (if explicit (second decl) (first decl))))
      (when (and (consp type) (member (first type) '(array simple-array vector)) (consp (rest type))
                 (member name (if explicit (cddr decl) (cdr decl))))
        (let ((format (float-type-format (second type))))
          (when format (return format)))))))

(defun new-var (name specials &optional decls env)
  "The new binding of NAME in the scope of the specifiers DECLS inside ENV, with what they tell of its type (D223).
Dynamic bindings can change outside lexical stores: a type declared of one is checked when it is bound, never inferred from."
  (let* ((special (and (special-binding? name specials) t))
         (type (if decls (djos-system::declared-type name decls) t))
         (use (and (not (eq type t)) (declared-type-use decls env)))
         (elements (unless special (binding-elements name decls))))
    (multiple-value-bind (check exact?) (if (eq type t) (values nil nil) (type-check type))
      (case use
        ;; where no single check says all of the type, the code CHECKED-VALUE makes does
        (:check (let* ((code? (and (not *restricted-conversion*) (or special (not exact?))))
                       (var (make-var name special *current-fn* (unless special check) elements code?)))
                  (when code? (setf (var/type var) type))
                  var))
        (:trust (make-var name special *current-fn* (unless special check) elements t))
        (t (make-var name special *current-fn* nil elements nil (unless special (float-check check))))))))

(defun checked-value (var node)
  "NODE, a value to bind or store in VAR, with the code that checks its declared type if VAR needs some."
  (if (var/type var)
      (make-gcall-node 'djos-system::check-declared-type (list node (const (var/type var))))
      node))

(defun typed-node (type node use)
  "NODE, whose values are declared to be of TYPE, which USE, a DECLARED-TYPE-USE, says to check, to trust or neither."
  (if (or (null use) (eq type t))
      node
      (multiple-value-bind (check exact?) (type-check type)
        (cond ((and check (or exact? (eq use :trust))) (make-checked-node check node (eq use :trust)))
              ((or (eq use :trust) *restricted-conversion*) node)
              (t (make-mvcall-node (make-gfun-node 'djos-system::check-declared-values) (list (const type) node)))))))

(defun named-let-form (form)
  "The plain form of a named LET, (LET NAME ((VAR INIT) ...) . BODY), Scheme's: a DJOS extension,
since CL's LET takes no symbol there.  The INITs are evaluated left to right outside the scope of
NAME and the VARs; NAME is a local function of the VARs whose body is BODY, so a call to it in
tail position loops (D46).  A lambda called in place binds the initial values under the VARs' own
names, which needs no gensym."
  (destructuring-bind (name bindings &rest body) (rest form)
    (let ((vars (mapcar (lambda (b) (if (consp b) (first b) b)) bindings))
          (inits (mapcar (lambda (b) (if (consp b) (second b) nil)) bindings)))
      `((lambda ,vars (labels ((,name ,vars ,@body)) (,name ,@vars))) ,@inits))))

(defun restricted-iteration (form env)
  "Lower a named LET to a local back edge. Only tail calls of the lexical name can
become jumps. Stage every new value before replacing any iteration variable."
  (destructuring-bind (name bindings &rest body) (rest form)
    (unless (and (every (lambda (b) (and (consp b) (= (length b) 2)
                                         (symbolp (first b)) (first b)
                                         (not (eq (first b) t)) (not (keywordp (first b)))))
                        bindings)
                 (= (length bindings) (length (remove-duplicates bindings :key #'first))))
      (error "Restricted CLC: expected distinct (variable init) bindings in ~S" form))
    (let* ((fn (make-var name nil *current-fn*))
           (vars (mapcar (lambda (b) (new-var (first b) nil)) bindings))
           (inits (convert-arguments (mapcar #'second bindings) env))
           (inner (bind-environment vars (cons (list :fun name fn) env) nil))
           (exit (make-blk :name name :owner *current-fn*))
           (tb (make-tb :owner *current-fn*))
           (tag (make-tag :name name :tb tb :index 0)))
      (setf (tb/tags tb) (list tag))
      (labels ((tail (node)
                 (case (node/kind node)
                   (:if (make-if-node (if-node/test node) (tail (if-node/then node)) (tail (if-node/else node))))
                   (:bind (make-bind-node (bind-node/vars node) (bind-node/inits node) (tail (bind-node/body node))))
                   (:seq (let ((nodes (seq-node/nodes node)))
                           (make-seq-node (append (butlast nodes) (list (tail (car (last nodes))))))))
                   (:call
                    (let ((callee (call-node/callee node)) (args (call-node/args node)))
                      (unless (and (ref-node? callee) (eq (ref-node/var callee) fn) (= (length args) (length vars)))
                        (error "Restricted CLC: invalid iteration call in ~S" name))
                      (let ((temps (mapcar (lambda (v) (make-var (var/name v) nil *current-fn*)) vars)))
                        (make-bind-node temps args
                          (make-seq-node
                           (append (mapcar (lambda (v tmp) (make-set-node v (make-ref-node tmp))) vars temps)
                                   (list (make-go-node tag))))))))
                   (otherwise node))))
        (let ((result (tail (convert-body body (cons (list :block name exit) inner)))))
          (make-bind-node vars inits
            (make-block-node exit (make-tagbody-node tb (list tag (make-return-node exit result))))))))))

(define-special cl:let (form env)
  "Distinguish parallel bindings from named iteration. In restricted units convert the latter
directly to a checked local back edge."
  (if (and (second form) (symbolp (second form)))
      (if *restricted-conversion* (restricted-iteration form env) (convert (named-let-form form) env))
      (convert-plain-let form env)))

(defun convert-plain-let (form env)
  "Convert all initializer forms in the outer environment, then extend the body scope with the
parallel bindings and SPECIAL declarations."
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (let* ((specials (declared-specials decls))
           (bindings (second form))
           (names (mapcar (lambda (b) (if (consp b) (first b) b)) bindings))
           (inits (mapcar (lambda (b) (if (and (consp b) (rest b)) (convert (second b) env) +nil-node+)) bindings))
           (vars (mapcar (lambda (n) (new-var n specials decls env)) names)))
      (make-bind-node vars (mapcar #'checked-value vars inits) (convert-body body (bind-environment vars env decls))))))

(define-special djos-let:compiler-let (form env)
  "Expand and convert the body without emitting runtime bindings."
  (call-with-compiler-let form env #'convert-body))

(define-special let* (form env)
  "Separate declarations from the body and convert each binding in the scope of its predecessors."
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (convert-let* (second form) body (declared-specials decls) env decls)))

(defun convert-let* (bindings body specials env decls)
  "Nest one binding node per initializer so later bindings see earlier values. Apply free SPECIAL
declarations in the body scope."
  (if (null bindings)
      (convert-body body (bind-environment '() env decls))
      (let* ((b (first bindings))
             (name (if (consp b) (first b) b))
             (init (if (and (consp b) (rest b)) (convert (second b) env) +nil-node+))
             (var (new-var name specials
                           (unless (and decls (find name (rest bindings)
                                                    :key (lambda (item) (if (consp item) (first item) item))))
                             decls)
                           env))
             (inner (bind-environment (list var) env '())))
        (make-bind-node (list var) (list (checked-value var init)) (convert-let* (rest bindings) body specials inner decls)))))

(define-special djos-system::target-code (form env)
  "Convert target-only expressions as a sequence. Top-level processing suppresses host evaluation
even in compile-time-too mode."
  ;; like PROGN, but at toplevel never evaluated by the host, even in compile-time-too mode
  (convert-body (cdr form) env))

(define-special locally (form env)
  "Convert the body in ENV extended by its local special declarations without introducing new
variable bindings."
  (multiple-value-bind (decls body) (parse-body (cdr form))
    (convert-body body (bind-environment '() env decls))))

(define-special the (form env)
  "Check or trust the type as the qualities in force say, also where the value is not used."
  (typed-node (second form) (convert (third form) env) (declared-type-use '() env)))

(define-special eval-when (form env)
  "Outside top-level processing, retain only bodies whose situations include :EXECUTE or EVAL."
  (if (intersection (second form) '(:execute eval))
      (convert-body (cddr form) env)
      +nil-node+))

(define-special block (form env)
  "Create a distinct exit binding owned by the current function and make it visible to
RETURN-FROM in the body."
  (let* ((blk (make-blk :name (second form) :owner *current-fn*))
         (body (convert-body (cddr form) (cons (list :block (second form) blk) env))))
    (make-block-node blk body)))

(define-special return-from (form env)
  "Resolve the lexical block and convert its result expression, rejecting a reference to an
unknown block before analysis."
  (let ((entry (lookup :block (second form) env)))
    (if entry
        (make-return-node (third entry) (convert (third form) env))
        (convert (malformed-code "RETURN-FROM names ~S, which is no block around it." (second form)) env))))

(define-special tagbody (form env)
  "Bind all tags before converting statements so forward and backward jumps refer to the same
ordered tag objects."
  (let* ((tb (make-tb :owner *current-fn*))
         (index -1)
         (tags (mapcan (lambda (item)
                         (when (or (symbolp item) (integerp item))
                           (list (make-tag :name item :tb tb :index (incf index)))))
                       (cdr form)))
         (env (append (mapcar (lambda (tag) (list :tag (tag/name tag) tag)) tags) env)))
    (setf (tb/tags tb) tags)
    (make-tagbody-node tb
                       (mapcar (lambda (item)
                                 (if (or (symbolp item) (integerp item))
                                     (find item tags :key #'tag/name)
                                     (convert item env)))
                               (cdr form)))))

(define-special go (form env)
  "Resolve a lexical jump target by tag identity, including integer tags. Leave the local versus
nonlocal decision to analysis."
  (let ((entry (lookup :tag (second form) env)))
    (if entry
        (make-go-node (third entry))
        (convert (malformed-code "GO names ~S, which is no tag around it." (second form)) env))))

(define-special catch (form env)
  "Convert the dynamically evaluated tag and the sequence protected by the corresponding catch
point."
  (make-catch-node (convert (second form) env) (convert-body (cddr form) env)))

(define-special throw (form env)
  "Build an exit node from the computed catch tag and the expression supplying the values to
transfer."
  (make-throw-node (convert (second form) env) (convert (third form) env)))

(define-special unwind-protect (form env)
  "Separate the protected expression from the cleanup sequence that must run on both normal and
nonlocal exits."
  (make-uwp-node (convert (second form) env) (convert-body (cddr form) env)))

(define-special multiple-value-call (form env)
  "Convert the function and each producer separately so code generation can pass every value
delivered by every producer."
  (make-mvcall-node (convert (second form) env) (convert-arguments (cddr form) env)))

(define-special multiple-value-prog1 (form env)
  "Keep the first expression's complete result distinct from the sequence evaluated afterward for
effect."
  (make-mvprog1-node (convert (second form) env) (convert-body (cddr form) env)))

(define-special progv (form env)
  "Convert the symbol list, value list and body for a dynamic binding whose variable names are
not known until execution."
  (make-progv-node (convert (second form) env) (convert (third form) env) (convert-body (cdddr form) env)))

(define-special load-time-value (form env)
  "Allocate a unit constant slot and queue its initializer for the enclosing top-level form,
outside the current lexical scope."
  (declare (ignore env))
  ;; a constant slot of the unit, set when the toplevel form containing this one is loaded
  (let ((cell (make-ltv-cell)))
    (push cell *ltv-cells*)
    (push (cons cell (second form)) *ltv-forms*)
    (make-ltv-ref-node cell)))

(defun add-toplevel-node (node)
  "Adds NODE to the unit's toplevel code, preceded by the load-time-value forms it contains."
  (let ((inits '()))
    (do () ((null *ltv-forms*))
      (destructuring-bind (cell . form) (pop *ltv-forms*)
        (push (make-ltv-init-node cell (convert form nil)) inits)))
    (dolist (i (reverse inits)) (push i *toplevel-nodes*))
    (push node *toplevel-nodes*)))

(define-special function (form env)
  "Resolve lexical and global function names, including SETF names, or construct a closure node
for a lambda expression."
  (let ((name (second form)))
    (cond ((and (consp name) (eq (car name) 'lambda))
           (convert-lambda (second name) (cddr name) env nil))
          ((and (consp name) (eq (car name) (sys "NAMED-LAMBDA")))
           (convert-lambda (third name) (cdddr name) env (second name)))
          ((and (consp name) (eq (car name) 'setf) (not (lookup :fun name env)))
           (make-gfun-node (setf-function-symbol (second name))))
          (t (let ((entry (lookup :fun name env)))
               (if (and entry (eq (first entry) :fun))
                   (local-function-ref entry (inline-policy name env))
                   (make-gfun-node name)))))))

(defun setf-function-symbol (name)
  "The symbol whose function cell holds #'(SETF NAME): |(SETF name)| in the name's package."
  (or (gethash name *setf-functions*)
      (setf (gethash name *setf-functions*)
            ;; the same name SETTER-FUNCTION-SYMBOL computes on the target
            (let ((package (target-package-name name)))
              (intern (if (member package '(nil "COMMON-LISP" "DJOS-SYSTEM") :test #'equal)
                          (format nil "(SETF ~A)" (symbol-name name))
                          (format nil "(SETF ~A::~A)" package (symbol-name name)))
                      (find-package "DJOS-SYSTEM"))))))

(defun local-function-body (name body)
  "BODY of the local function NAME inside the implicit block NAME (the second element of a
(SETF F) name), its declarations kept outside."
  (multiple-value-bind (decls forms) (parse-body body t)
    `(,@(when decls `((declare ,@decls))) (block ,(if (consp name) (second name) name) ,@forms))))

(define-special flet (form env)
  "Convert local definitions in the outer environment and bind the resulting functions only while
converting the body."
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (let* ((definitions (second form))
           (vars (mapcar (lambda (d) (make-var (first d) nil *current-fn*)) definitions))
           (closures (mapcar (lambda (d) (convert-lambda (second d) (local-function-body (first d) (cddr d)) env (first d))) definitions))
           (inner (append (mapcar (lambda (v c) (list :fun (var/name v) v (closure-node/fn c))) vars closures) env)))
      (make-bind-node vars closures
                      (convert-body body (bind-environment '() inner decls))))))

(define-special labels (form env)
  "Establish local function bindings before converting any definition so self and mutual
references resolve lexically."
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (let* ((definitions (second form))
           (vars (mapcar (lambda (d) (make-var (first d) nil *current-fn*)) definitions))
           (inner (append (mapcar (lambda (v) (list :fun (var/name v) v)) vars) env))
           (scope (bind-environment nil inner
                                    (remove-if-not (lambda (d) (and (consp d) (member (first d) '(inline notinline))))
                                                   decls)))
           (closures (mapcar (lambda (d) (convert-lambda (second d) (local-function-body (first d) (cddr d)) scope (first d))) definitions))
           (body-env (append (mapcar (lambda (v c) (list :fun (var/name v) v (closure-node/fn c))) vars closures) env)))
      ;; each function is created in the scope of all of them; the variables are assigned once
      (make-bind-node vars (mapcar (lambda (v) (declare (ignore v)) +nil-node+) vars)
                      (make-seq-node (append (mapcar #'make-set-node vars closures)
                                             (list (convert-body body (bind-environment nil body-env decls)))))))))

(define-special macrolet (form env)
  "Build lexical macro expanders using the surrounding environment and convert the body with
those expanders in scope."
  (multiple-value-bind (decls body) (parse-body (cddr form))
    (convert-body body (bind-environment '() (macrolet-environment (second form) env) decls))))

(define-special symbol-macrolet (form env)
  "Extend the body scope with unevaluated symbol expansions, rejecting conflicts with constants
or special bindings."
  (multiple-value-bind (decls body) (parse-body (cddr form))
    ;; a special variable or constant cannot be a symbol macro, nor declared special in one
    (let ((bad (find-if (lambda (name) (or (special-variable? name) (nth-value 1 (global-constant name))
                                           (member name (declared-specials decls))
                                           (keywordp name) (member name '(t nil))))
                        (mapcar #'first (second form)))))
      (if bad
          (convert `(error ',(sys "SIMPLE-PROGRAM-ERROR") :format-control "~S cannot be a symbol macro."
                           :format-arguments '(,bad))
                   env)
          (convert-body body (bind-environment '() (symbol-macrolet-environment (second form) env) decls))))))

;;; Not special operators in CL, but special to CLC.

(define-special funcall (form env)
  "Recover a direct call for an unshadowed global function literal; otherwise convert the
computed callee and arguments separately."
  (let ((f (second form)))
    (cond ((null (cdr form))
           ;; (FUNCALL) is a call with too few arguments
           (convert '(error 'program-error) env))
          ((and (consp f) (eq (car f) 'function)
                (or (symbolp (second f)) (and (consp (second f)) (eq (first (second f)) 'setf))))
           (let ((entry (lookup :fun (second f) env)))
             (cond ((null entry) (convert `(,(inline-name (second f)) ,@(cddr form)) env))
                   ((eq (first entry) :fun) (convert-local-call entry (cddr form) env))
                   (t (make-call-node (convert f env) (convert-arguments (cddr form) env))))))
          (t (make-call-node (convert f env) (convert-arguments (cddr form) env))))))

(define-special lambda (form env)
  "Handle a lambda in expression position as a FUNCTION form, preserving its enclosing lexical
environment."
  (convert `(function ,form) env))

(define-special multiple-value-bind (form env)
  "Build bindings that receive successive results from one producer and convert the body under
its declarations."
  ;; (multiple-value-bind (var...) values-form decl* form*)
  (multiple-value-bind (decls body) (parse-body (cdddr form))
    (let* ((specials (declared-specials decls))
           (vars (mapcar (lambda (n) (new-var n specials decls env)) (second form)))
           (producer (convert (third form) env))
           (body (convert-body body (bind-environment vars env decls))))
      (if (notany #'var/type vars)
          (make-mvbind-node vars producer body)
          ;; the values arrive in variables of their own, and are checked as they are bound
          (let ((arrived (mapcar (lambda (var) (declare (ignore var)) (make-var (make-symbol "VALUE") nil *current-fn*)) vars)))
            (make-mvbind-node arrived producer
                              (make-bind-node vars
                                              (mapcar (lambda (var value) (checked-value var (make-ref-node value))) vars arrived)
                                              body)))))))

(define-special values (form env)
  "Preserve the ordered result expressions in a primitive node, including the zero-value case."
  (make-prim-node 'values (convert-arguments (cdr form) env)))

(define-special djos-system::%raw-call (form env)
  "Record the raw entry name as a constant operand and convert the remaining expressions as
arguments, bypassing closure lookup."
  (make-prim-node (sys "%RAW-CALL") (cons (const (second form)) (convert-arguments (cddr form) env))))

;;; ---- %lap: inline LAP (D94)

(defparameter *lap-registers* '(:rax :rbx :rcx :rdx :rsi :rdi :r8 :r9 :r10 :r11)
  "The registers %LAP loads its inputs into and returns from: CLC keeps nothing live in them
across a primitive.")

(defparameter *lap-reserved-names*
  '("RSP" "ESP" "SP" "SPL" "RBP" "EBP" "BP" "BPL"
    "R12" "R12D" "R12W" "R12B" "R13" "R13D" "R13W" "R13B"
    "R14" "R14D" "R14W" "R14B" "R15" "R15D" "R15W" "R15B")
  "The registers no %LAP instruction may write: the stack pointer, the frame pointer (backtraces
walk RBP), the card table's base, the thread block, R14 (reserved) and the boot-heap pointer.")

(defparameter *lap-word-names*
  '("LABEL" "DATA" "ALIGN" "GLOBAL" "BYTE" "WORD" "DWORD" "QWORD" "ASCII" "ASCIZ")
  "Keywords of LAP's own that a %LAP label may not be named, since renaming rewrites every
occurrence of a label's keyword.")

(defun lap-inner (instruction)
  "Strip nested LOCK or REP prefixes so validation inspects the operation they modify."
  (if (and (consp instruction) (symbolp (car instruction)) (not (keywordp (car instruction)))
           (member (symbol-name (car instruction)) '("LOCK" "REP") :test #'string=)
           (consp (second instruction)))
      (lap-inner (second instruction))
      instruction))

(defun lap-op (instruction)
  "The operation name of INSTRUCTION (through a prefix), or NIL for a directive such as (:label x)."
  (let ((inner (lap-inner instruction)))
    (and (consp inner) (symbolp (car inner)) (not (keywordp (car inner)))
         (symbol-name (car inner)))))

(defun lap-spec (inputs output instructions)
  "Checks the parts of a %LAP form (D94) and returns its spec for the code generator: ((register
raw) ...) for the inputs, the output register or NIL, whether the output is raw, whether the body
runs pseudo-atomic, and the instructions."
  (flet ((fail (control &rest arguments)
           (error "%LAP: ~?" control arguments))
         (named (x names)
           (and (symbolp x) (member (symbol-name x) names :test #'string=))))
    (unless (listp inputs) (fail "the inputs ~S are not a list" inputs))
    (let ((input-spec '()) (out nil) (raw nil) (pa t))
      (dolist (input inputs)
        (unless (and (consp input) (consp (cdr input))
                     (or (null (cddr input)) (and (eq (third input) :raw) (null (cdddr input)))))
          (fail "an input is (register expression [:raw]), not ~S" input))
        (unless (member (first input) *lap-registers*)
          (fail "~S is not one of the input registers ~S" (first input) *lap-registers*))
        (when (assoc (first input) input-spec)
          (fail "~S is given twice" (first input)))
        (push (list (first input) (eq (third input) :raw)) input-spec))
      (unless (listp output) (fail "the output ~S is not NIL or a list" output))
      (when output
        (let ((options (rest output)))
          (setq out (first output))
          (when (eq (first options) :raw) (setq raw t options (rest options)))
          (do ((rest options (cddr rest))) ((null rest))
            (unless (and (eq (first rest) :pa) (consp (cdr rest)))
              (fail "unknown output option ~S" (first rest)))
            (setq pa (second rest))))
        (unless (or (null out) (member out *lap-registers*))
          (fail "the output ~S is not one of ~S" out *lap-registers*))
        (when (and raw (null out)) (fail "a :RAW output needs a register")))
      (let ((defined '()) (pushes 0) (pops 0))
        (dolist (instruction instructions)
          (unless (consp instruction) (fail "~S is not an instruction" instruction))
          (when (eq (car instruction) :label)
            (let ((label (second instruction)))
              (unless (keywordp label) (fail "the label ~S is not a keyword" label))
              (when (or (member label *lap-registers*) (named label *lap-reserved-names*)
                        (named label *lap-word-names*)
                        (let ((name (symbol-name label)))
                          (and (> (length name) 1)
                               (member (subseq name 0 (min 3 (length name))) '("XMM" "CR0" "CR1" "CR2" "CR3" "CR4" "CR8")
                                       :test #'string=))))
                (fail "the label ~S is named like a register or a LAP keyword" label))
              (when (member label defined) (fail "the label ~S is defined twice" label))
              (push label defined)))
          (let* ((op (lap-op instruction)) (inner (lap-inner instruction))
                 (destinations (cond ((null op) '())
                                     ((member op '("PUSH" "CMP" "TEST" "CALL" "JMP" "INT" "OUT") :test #'string=) '())
                                     ((string= op "XCHG") (list (second inner) (third inner)))
                                     (t (list (second inner))))))
            (when op
              (when (member op '("PUSH" "PUSHFQ") :test #'string=) (incf pushes))
              (when (member op '("POP" "POPFQ") :test #'string=) (incf pops))
              (dolist (d destinations)
                (when (named d *lap-reserved-names*)
                  (fail "~S writes ~S, which %LAP must leave as it is" instruction d)))
              (when pa
                (when (member op '("CLI" "STI" "HLT" "IRETQ") :test #'string=)
                  (fail "~S under :PA T; pass :PA NIL" instruction))
                (when (and (string= op "MOV") (symbolp (second inner))
                           (let ((name (symbol-name (second inner))))
                             (and (>= (length name) 3) (string= (subseq name 0 2) "CR")
                                  (digit-char-p (char name 2)))))
                  (fail "~S writes a control register under :PA T; pass :PA NIL" instruction))
                (when (and (string= op "CALL") (eq (second inner) :klock))
                  (fail "~S under :PA T: a thread waiting for the kernel lock must be parkable" instruction))))))
        (unless (= pushes pops)
          (fail "~D push~:P and ~D pop~:P: RSP must leave as it came" pushes pops)))
      (list (nreverse input-spec) out raw pa instructions))))

(define-special djos-system::%lap (form env)
  "Validate an inline LAP specification and separate its constant register and instruction data
from the input expressions evaluated at runtime."
  ;; (%lap ((register expression [:raw]) ...) output instruction ...): the checked spec is a
  ;; constant the code generator reads, the expressions are the prim's arguments (D94)
  (unless (and (consp (cdr form)) (consp (cddr form)))
    (error "%LAP: (%lap inputs output instruction ...), not ~S" form))
  (destructuring-bind (inputs output &rest instructions) (rest form)
    (let ((spec (lap-spec inputs output instructions)))
      (make-prim-node (sys "%LAP")
                      (cons (const spec) (convert-arguments (mapcar #'second inputs) env))))))

;;; ---- lambda

(defun parse-lambda-list (lambda-list)
  "Required, optional ((name init supplied)...), rest, key-p, keys (((keyword name) init supplied)...),
allow-other-keys, aux ((name init)...)."
  (let ((state :required) required optional rest key-p keys allow aux)
    (dolist (item lambda-list)
      (case item
        (&optional (setf state :optional))
        ((&rest &body) (setf state :rest))
        (&key (setf state :key key-p t))
        (&allow-other-keys (setf allow t))
        (&aux (setf state :aux))
        (t (ecase state
             (:required (push item required))
             (:optional (push (if (consp item)
                                  (list (first item) (second item) (third item))
                                  (list item nil nil))
                              optional))
             (:rest (setf rest item))
             (:key (push (let* ((spec (if (consp item) (first item) item))
                                (name (if (consp spec) (second spec) spec))
                                (keyword (if (consp spec) (first spec) (intern (symbol-name spec) "KEYWORD"))))
                           (list (list keyword name)
                                 (and (consp item) (second item))
                                 (and (consp item) (third item))))
                         keys))
             (:aux (push (if (consp item) (list (first item) (second item)) (list item nil)) aux))))))
    (values (nreverse required) (nreverse optional) rest key-p (nreverse keys) allow (nreverse aux))))

(defun convert-lambda (lambda-list body env name &key raw)
  "Return a closure node for NAME in ENV. Record the entry arity and lower parameter
bindings into the body of a new function. RAW marks an entry called by label rather
than through a heap closure; capture and exit analysis happens after conversion."
  (let* ((fn (make-fn :name name :parent *current-fn* :raw raw :lambda-list lambda-list))
         (*current-fn* fn))
    (multiple-value-bind (required optional rest key-p keys allow aux) (parse-lambda-list lambda-list)
      (multiple-value-bind (decls forms doc) (parse-body body t)
        (declare (ignore doc))
        (setf (fn/nreq fn) (length required)
              (fn/nopt fn) (length optional)
              (fn/rest? fn) (or (and rest t) key-p))
        (let* ((index -1)
               (keys-var (and key-p (or rest (gensym "KEYS"))))
               (bindings
                 (append
                  (mapcar (lambda (r) `(,r (,(sys "%ARG") ,(incf index)))) required)
                  (mapcan (lambda (spec)
                            (let ((o (first spec)) (init (second spec)) (supplied (third spec))
                                  (i (incf index)))
                              (list* `(,o (if (,(sys "%ARG-SUPPLIED?") ,i) (,(sys "%ARG") ,i) ,init))
                                     (when supplied `((,supplied (,(sys "%ARG-SUPPLIED?") ,i)))))))
                          optional)
                  (when (or rest key-p) `((,(or rest keys-var) (,(sys "%REST-LIST") ,(incf index)))))
                  (when key-p
                    `((,(gensym "CHECK") (,(sys "CHECK-KEYS") ,keys-var
                                           ',(mapcar #'caar keys) ,(if allow 't 'nil)))))
                  (mapcan (lambda (spec)
                            (let ((keyword (first (first spec))) (name (second (first spec)))
                                  (init (second spec)) (supplied (third spec))
                                  (cell (gensym "CELL")))
                              (list* `(,cell (,(sys "KEY-CELL") ,keys-var ',keyword))
                                     `(,name (if ,cell (car (cdr ,cell)) ,init))
                                     (when supplied `((,supplied (if ,cell t nil)))))))
                          keys)
                  aux)))
          (let ((*source-forms* (or *source-forms*
                                    (and (not raw) (or *source-policy* (records-source? decls))
                                         (written-forms name lambda-list forms)))))
            (setf (fn/body fn)
                  (convert `(let* ,bindings (declare ,@decls) ,@forms) env))))))
    (make-closure-node fn)))
