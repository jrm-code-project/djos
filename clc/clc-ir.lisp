;;; -*- mode: lisp; -*-

(in-package "DJOS-CLC")

;;; CLC's intermediate representation (DECISIONS.md D74).
;;;
;;; The IR is a tree of nodes, one per evaluation, in the order the code evaluates them; nodes refer
;;; to binding objects (variables, functions, blocks, tagbodies, tags and load-time-value cells),
;;; which they share.  Three phases see it, each through its own fields:
;;;
;;;   conversion (clc-convert.lisp)  source -> IR: makes the nodes and the binding objects' scoping
;;;                                  fields (names, owners, specialness, lambda lists, bodies).  A
;;;                                  node's fields never change after it is made.
;;;   analysis (clc-analyze.lisp)    IR -> IR: fills the analysis fields: which variables are closed
;;;                                  over or assigned, each function's free variables, which blocks
;;;                                  and tagbodies are exited non-locally, and the identity variable
;;;                                  a non-local RETURN-FROM or GO designates its exit by.
;;;   optimization                   IR -> IR (D75): rewrites the trees with what the analysis found
;;;     (clc-optimize.lisp)          (new nodes; a closure's FN gets a new body), using the
;;;                                  optimization fields, and analyzes the result again.
;;;   versions                       IR -> IR (D236): each assignment of a variable without a value cell defines
;;;     (clc-versions.lisp)          a variable of its own, until inference is done.
;;;   lifting and drifting           IR -> IR (D178-D180): gives local functions their free variables as
;;;     (clc-lift.lisp)              parameters, makes closures once or only where needed, and analyzes the
;;;                                  result again.
;;;   extents                        decides which closures and value cells cannot outlive the frame that makes them
;;;     (clc-extent.lisp)            (D235), changing no tree: it fills EXTENT fields.
;;;   inference                      finds the types of values and which double-floats are kept unboxed
;;;     (clc-types.lisp)             (D217), changing no tree: it fills PLACE fields and nodes' TYPE.
;;;   code generation                IR -> LAP: reads the analyzed tree, and keeps its own
;;;     (clc-codegen.lisp)           annotations in the code-generation fields (frame slots, labels,
;;;                                  exit points).
;;;   registers                      LAP -> LAP (D237): gives the frame slots loops read most copies in
;;;     (clc-registers.lisp)         registers.
;;;
;;; The unit (clc-unit.lisp) runs them in that order over all the unit's functions, then assigns
;;; load-time-value cells their constant slots, then generates code.  VERIFY-IR checks a tree's
;;; well-formedness (and, after analysis, that the analysis is consistent with it); IR-SEXP prints
;;; one as a list.

;;; ------------------------------------------------------------------------------------------
;;; Binding objects

(defstruct (var (:conc-name var/)
                (:predicate var?) (:constructor make-var (name &optional special owner check elements trusted hint)) (:copier nil))
  "Binding identity shared by references and assignments. Conversion records the owner; analysis
decides capture and boxing before code generation assigns storage."
  ;; conversion: the name (for messages and special bindings), whether the binding is special, and
  ;; the function whose frame holds the binding
  (name nil :read-only t) (special nil :read-only t) owner
  (check nil :read-only t)              ; what every value bound or stored is: checked then, unless TRUSTED
  (trusted nil :read-only t)            ; CHECK is the program's word, or checked by code already in the tree (D223)
  (hint nil :read-only t)               ; the float format a declaration names that is neither checked nor trusted
  (type nil)                            ; conversion: the declared type that code in the tree checks, or NIL
  ;; the float format its declaration gives an array's elements: a hint, since arrays do not record it (D183)
  (elements nil)
  (bounds nil)                         ; code generation: proven inclusive fixnum interval
  (float nil) (float-certain nil)      ; code generation: the float format expected, and whether it is proven
  ;; analysis: referenced from a function other than its owner; the target of a SET node
  (captured nil) (assigned nil)
  ;; optimization: its REF and SET nodes; the node that stands for its value (a CONST, or a REF of
  ;; another variable), when it is never assigned; the FN of the closure it is bound to, when its
  ;; one use is a call that may inline it (:INLINED once inlined)
  (uses 0) (substitute nil) (inline nil)
  ;; versions: the variable this is a version of, whose slot it has, or NIL (clc-versions.lisp)
  (home nil)
  (notinline nil)                       ; a local function referenced under NOTINLINE
  ;; lifting: the index of the argument it holds, when it is a parameter given to a lifted function
  (parameter nil)
  ;; lifting: true if its value cell is passed to lifted functions; :GIVEN if it is a parameter that
  ;; receives such a cell. Assignments may then be in another root function: it always counts as assigned
  (shared nil)
  ;; extents: where its value is kept: :LOCAL, in a frame slot, which closures copy; in a value cell that is
  ;; :DYNAMIC, inside the frame, or :HEAP; NIL if special or not analyzed.  How far the values it holds get, a reach
  (extent nil) (reach 0)
  ;; inference: the PLACE that holds its values' type and whether it is unboxed (clc-types.lisp)
  (place nil)
  ;; code generation: the frame slot in its owner's frame; the FRAME-STORAGE of a :DYNAMIC value cell
  (slot nil) (storage nil))

(defun var-boxed? (var)
  "True if VAR's value lives in a cons (a value cell): assigned, and closed over or shared with a
lifted function.  After analysis."
  (and (or (var/captured var) (var/shared var)) (var/assigned var) (not (var/special var))))

(defstruct (fn (:conc-name fn/) (:predicate fn?) (:copier nil))
  "One function in the compilation unit, from its source lambda list and lexical parent through
its IR body, free-variable ordering and generated entry."
  ;; conversion: the function's name (a symbol, a (SETF F) list or NIL), the function its closure is
  ;; made in (NIL for a unit's roots), its lambda list, the arity the entry checks, whether it is a
  ;; raw function (called by label, no closure, no constants), and its body (a node)
  (name nil :read-only t) parent (lambda-list nil :read-only t) (nreq 0) (nopt 0) rest?
  (raw nil :read-only t) body
  ;; analysis: the variables of enclosing functions it references, in the order of their first
  ;; references; its closure holds them (or their value cells)
  (free '())
  ;; lifting, in a unit's toplevel function: the local functions made root functions, newest first
  (lifted '())
  ;; extents: of its closure, :DYNAMIC if none is used after the frame that makes it has gone, else :HEAP; NIL if not
  ;; analyzed.  Bit masks by index of the arguments that get further than its own calls: anywhere, and only into a tail call
  (extent nil) (escaping 0) (leaving 0)
  ;; inference, in a lifted function: the PLACE of its result, and those of its arguments if every call passes as many
  (result nil) (parameters '())
  ;; code generation: the entry label; whether its code has been generated; the FRAME-STORAGE of a :DYNAMIC closure
  (label nil) (compiled nil) (storage nil))

(defun accepts-count? (fn count)
  "Does FN's lambda list accept COUNT arguments?"
  (and (>= count (fn/nreq fn))
       (or (fn/rest? fn) (<= count (+ (fn/nreq fn) (fn/nopt fn))))))

(defun fixed-arity? (fn)
  "Does FN take exactly its required arguments, so that each lies at a constant distance from RBP?"
  (and (zerop (fn/nopt fn)) (not (fn/rest? fn))))

(defstruct (exit-scope (:conc-name exit-scope/) (:constructor nil) (:copier nil) (:predicate nil))
  "What a BLOCK and a TAGBODY, the two things code can leave, have in common."
  ;; conversion: the function it is in
  owner
  ;; analysis: exited from another function or across a dynamic-state boundary; the variable that
  ;; holds the exit's identity for such exits
  (nonlocal nil) (idvar nil)
  ;; code generation: an EXIT-POINT
  (exit nil))

(defstruct (blk (:include exit-scope) (:conc-name blk/) (:predicate blk?) (:copier nil))
  "Lexically scoped BLOCK exit shared by its RETURN-FROM nodes. A nonlocal exit requires a
runtime identity in addition to the local continuation."
  ;; conversion: the BLOCK's name
  (name nil :read-only t)
  ;; optimization: its RETURN nodes
  (returns 0)
  ;; inference: the PLACE of its values
  (place nil))

(defstruct (tb (:include exit-scope) (:conc-name tb/) (:predicate tb?) (:copier nil))
  "TAGBODY scope owning an ordered set of jumps. Analysis records whether any GO must unwind
across a function or dynamic boundary."
  ;; conversion: its tags (TAG objects, in order)
  (tags '()))

(defstruct (tag (:conc-name tag/) (:predicate tag?) (:copier nil))
  "Distinct GO target in a particular TAGBODY, with source name, ordinal for nonlocal dispatch
and eventual machine label."
  ;; conversion: the go tag (a symbol or an integer), its tagbody and its index there
  (name nil :read-only t) (tb nil :read-only t) (index nil :read-only t)
  ;; code generation: its label
  (label nil))

(defstruct (ltv-cell (:conc-name ltv-cell/) (:predicate ltv-cell?) (:copier nil))
  "Shared identity of a LOAD-TIME-VALUE initializer and its uses. The unit assigns its
constant-vector index before code generation."
  (index nil))

;;; ------------------------------------------------------------------------------------------
;;; Nodes
;;;
;;; Each kind of node is a structure including NODE, whose KIND is a keyword naming it.  A field's
;;; type says what it holds:
;;;   :node a node   :nodes a list of nodes   :items a list of nodes and tags (a tagbody's body)
;;;   :node? a node or NIL   :var a var   :vars a list of vars   :fn a fn   :blk a blk   :tag a tag
;;;   :callee a fn called by its label, whose body is not part of the node
;;;   :tb a tb   :cell an ltv-cell   :symbol a symbol   :datum any object (a literal)
;;; Fields of types :node, :nodes, :node? and :items hold the node's children, in evaluation order.
;;; A field marked :analysis is not given to the constructor: the analysis phase sets it.

(defstruct (node (:conc-name node/) (:constructor nil) (:copier nil) (:predicate node?))
  "Common immutable kind discriminator for compiler IR nodes. DEFINE-NODE supplies each concrete
layout and the metadata used by traversal and verification."
  (kind nil :read-only t)
  ;; the text of the source expression the node computes, where the function records its source (D196)
  (source nil)
  ;; inference: the VALUE-TYPE of the node's primary value, or NIL if not known
  (type nil))

(defvar *node-kinds* (make-hash-table :test #'eq)
  "Node kind -> its fields, a list of (name type accessor analysis-p).")

(defvar *node-constructors* (make-hash-table :test #'eq)
  "Node kind -> its constructor, which takes the fields that are not analysis fields, in order.")

(defmacro define-node (kind documentation &rest fields)
  "Defines the node KIND (a keyword): the structure KIND-NODE with FIELDS, each (name type
[:analysis]), the constructor MAKE-KIND-NODE taking the fields that are not :ANALYSIS in order, and
the predicate KIND-NODE?."
  (let* ((type (intern (format nil "~A-NODE" (symbol-name kind)) "DJOS-CLC"))
         (constructor (intern (format nil "MAKE-~A" (symbol-name type)) "DJOS-CLC"))
         (accessor (lambda (field) (intern (format nil "~A/~A" (symbol-name type) (symbol-name (first field))) "DJOS-CLC")))
         (given (remove-if (lambda (field) (member :analysis (cddr field))) fields)))
    `(progn
       (defstruct (,type (:conc-name ,(intern (format nil "~A/" (symbol-name type)) "DJOS-CLC"))
                         (:include node (kind ,kind))
                         (:constructor ,constructor ,(mapcar #'first given))
                         (:predicate ,(intern (format nil "~A?" (symbol-name type)) "DJOS-CLC"))
                         (:copier nil))
         ,documentation
         ,@(mapcar (lambda (field)
                     (if (member :analysis (cddr field))
                         (list (first field) nil)
                         (list (first field) nil :read-only t)))
                   fields))
       (setf (gethash ,kind *node-kinds*)
             (list ,@(mapcar (lambda (field)
                               `(list ',(first field) ',(second field) (function ,(funcall accessor field))
                                      ,(and (member :analysis (cddr field)) t)))
                             fields))
             (gethash ,kind *node-constructors*) (function ,constructor))
       ',type)))

(define-node :const "A literal VALUE, represented by an immediate or an entry in the unit constant vector."
  (value :datum))
(define-node :ltv-ref "The value of a LOAD-TIME-VALUE: the unit's constant slot CELL."
  (cell :cell))
(define-node :ltv-init "Stores VALUE in the constant slot CELL (in the unit's toplevel code)."
  (cell :cell) (value :node))
(define-node :ref "The value of the lexical variable VAR (a local function is a variable too)."
  (var :var))
(define-node :value-cell "The cell that holds the value of the shared variable VAR, as an argument of a KCALL (clc-lift.lisp)."
  (var :var))
(define-node :set "Assigns VALUE to the lexical variable VAR."
  (var :var) (value :node))
(define-node :pass "The values of FORM; then the versions PARAMETERS have the values of ARGUMENTS, where control goes (clc-versions.lisp)."
  (form :node) (parameters :vars) (arguments :nodes))
(define-node :gref "The dynamic value of the symbol NAME."
  (name :symbol))
(define-node :gset "Assigns VALUE to the dynamic value of the symbol NAME."
  (name :symbol) (value :node))
(define-node :if "Evaluate TEST for its primary value and execute only THEN or ELSE, preserving the selected branch's values."
  (test :node) (then :node) (else :node))
(define-node :seq "Evaluate NODES in order for effect, retaining only the values of the final expression."
  (nodes :nodes))
(define-node :bind "Binds VARS, in parallel, to the values of INITS around BODY."
  (vars :vars) (inits :nodes) (body :node))
(define-node :mvbind "Binds VARS to the values of FORM around BODY."
  (vars :vars) (form :node) (body :node))
(define-node :closure "A closure of FN over the variables FN references (its FREE list)."
  (fn :fn))
(define-node :call "Calls the function CALLEE evaluates to with ARGS."
  (callee :node) (args :nodes))
(define-node :kcall "Calls the known function FN, which closes over nothing, with ARGS (clc-lift.lisp)."
  (fn :callee) (args :nodes))
(define-node :loop-head "The function's tail calls of itself go on at BODY, in the same frame: bindings around it last (clc-lift.lisp)."
  (body :node))
(define-node :gcall "Calls the global function NAME with ARGS."
  (name :symbol) (args :nodes))
(define-node :gfun "Look up the current function binding of NAME as a value, without calling it."
  (name :symbol))
(define-node :prim "The primitive NAME (clc-codegen.lisp DEFPRIM) on ARGS."
  (name :symbol) (args :nodes))
(define-node :checked "Check VALUE's primary result against CHECK, preserving all returned values. If TRUSTED, only assume it."
  (check :symbol) (value :node) (trusted :symbol))
(define-node :block "Evaluate BODY with BLK as a lexical exit, accepting either normal results or a matching RETURN-FROM."
  (blk :blk) (body :node))
(define-node :return "RETURN-FROM BLK with VALUE; ID, if any, designates the exit (a non-local exit)."
  (blk :blk) (id :node? :analysis) (value :node))
(define-node :tagbody "TAGBODY: ITEMS are its tags (of TB) and statements."
  (tb :tb) (items :items))
(define-node :go "GO to TAG; ID, if any, designates the exit (a non-local exit)."
  (tag :tag) (id :node? :analysis))
(define-node :catch "Evaluate TAG and establish a dynamic destination for matching throws during BODY."
  (tag :node) (body :node))
(define-node :throw "Transfer all results of VALUE to the innermost active catch matching the evaluated TAG."
  (tag :node) (value :node))
(define-node :uwp "Run CLEANUP on normal or nonlocal exit from PROTECTED, preserving the original results or pending transfer."
  (protected :node) (cleanup :node))
(define-node :mvcall "Call CALLEE with the concatenated values of the argument producers in ARGS, in source order."
  (callee :node) (args :nodes))
(define-node :mvprog1 "MULTIPLE-VALUE-PROG1: FORM's values, after BODY."
  (form :node) (body :node))
(define-node :progv "Dynamically bind the computed list of SYMBOLS to the values in VALS for the extent of BODY."
  (symbols :node) (vals :node) (body :node))

(defparameter +nil-node+ (make-const-node nil)
  "Shared constant IR node for NIL, used for empty bodies and missing alternatives without
allocating a fresh node for each occurrence.")

(defun node-fields (node)
  "Return the field descriptors registered for NODE's kind, in declaration order. Reject unknown
kinds instead of silently skipping children."
  (or (gethash (node/kind node) *node-kinds*)
      (error "~S is not an IR node." node)))

(defun immutable-leaf? (node)
  "Can traversal skip this node's fields? Closure bodies belong to the nested FN, and
GO is not a leaf here because it can carry an analysis-supplied identity reference."
  (case (node/kind node)
    ((:const :ltv-ref :ref :value-cell :gref :gfun :closure) t)))

(defun map-children (function node)
  "Visit direct child expressions in evaluation order, skipping absent children and TAGBODY
labels. FUNCTION's results are ignored; use MAP-NODE to rebuild the parent."
  (when (immutable-leaf? node) (return-from map-children nil))
  (dolist (field (node-fields node))
    (let ((value (funcall (third field) node)))
      (case (second field)
        ((:node) (funcall function value))
        ((:node?) (when value (funcall function value)))
        ((:nodes) (dolist (child value) (funcall function child)))
        ((:items) (dolist (item value) (when (node? item) (funcall function item))))))))

(defun some-child? (predicate node)
  "Is PREDICATE true of one of NODE's direct child expressions? In evaluation order, up to the first."
  (map-children (lambda (child) (when (funcall predicate child) (return-from some-child? t))) node)
  nil)

(defun node-variables (node)
  "The variables a :BIND or :MVBIND node binds; no other kind binds any."
  (case (node/kind node)
    (:bind (bind-node/vars node))
    (:mvbind (mvbind-node/vars node))
    (t '())))

(defun node-exit-scope (node)
  "The EXIT-SCOPE a :BLOCK or :TAGBODY node makes, or NIL."
  (case (node/kind node)
    (:block (block-node/blk node))
    (:tagbody (tagbody-node/tb node))
    (t nil)))

(defun same-source (node new)
  "NEW, a node that takes NODE's place, with NODE's source text unless it has its own.  A leaf can be
shared by several expressions, so it never has one."
  (when (and (node/source node) (null (node/source new)) (not (immutable-leaf? new)))
    (setf (node/source new) (node/source node)))
  new)

(defun map-node (function node)
  "A node of NODE's kind whose children are FUNCTION's results on NODE's children, called in
evaluation order (a tagbody's tags stay); its other fields are NODE's, and its analysis fields
are empty. Immutable leaves can be shared."
  (when (immutable-leaf? node) (return-from map-node node))
  (same-source
   node
   (apply (gethash (node/kind node) *node-constructors*)
          (let ((arguments '()))
            (dolist (field (node-fields node) (nreverse arguments))
              (let ((value (funcall (third field) node)))
                (unless (fourth field)
                  (push (case (second field)
                          ((:node) (funcall function value))
                          ((:node?) (and value (funcall function value)))
                          ((:nodes) (mapcar function value))
                          ((:items) (mapcar (lambda (item) (if (node? item) (funcall function item) item)) value))
                          (t value))
                        arguments))))))))

;;; ------------------------------------------------------------------------------------------
;;; Printing

(defun ir-sexp (node)
  "NODE as a list (kind field...): variables as (:var name), functions as (:fn name lambda-list
body), blocks, tagbodies and tags by name; for reading, not for compiling."
  (labels ((item (type value)
             (case type
               ((:node) (ir-sexp value))
               ((:node?) (and value (ir-sexp value)))
               ((:nodes) (mapcar #'ir-sexp value))
               ((:items) (mapcar (lambda (i) (if (node? i) (ir-sexp i) (tag/name i))) value))
               ((:var) (list :var (var/name value)))
               ((:vars) (mapcar (lambda (v) (list :var (var/name v))) value))
               ((:fn) (list :fn (fn/name value) (fn/lambda-list value) (ir-sexp (fn/body value))))
               ((:callee) (fn/name value))
               ((:blk) (blk/name value))
               ((:tb) :tagbody)
               ((:tag) (tag/name value))
               ((:cell) (list :cell (ltv-cell/index value)))
               (t value))))
    (cons (node/kind node)
          (mapcar (lambda (field) (item (second field) (funcall (third field) node)))
                  (node-fields node)))))

;;; ------------------------------------------------------------------------------------------
;;; Verification

(defun ir-error (format-control &rest arguments)
  "Signal a formatted compiler invariant violation with the CLC IR prefix so malformed nodes are
distinguishable from source errors."
  (error "CLC IR: ~?" format-control arguments))

(defun verify-ir (fn &key analyzed)
  "Checks the IR of the root function FN and the functions it makes closures of: each field holds
what its type says; variables, blocks and tags are used only inside their scope and by the function
that owns them or one nested in it; a tagbody's tags are its own.  With ANALYZED, also that the
analysis is consistent: assigned and closed-over variables are marked so, each function's free list
holds every variable of an enclosing function it references, and only non-local exits have an
identity.  Returns FN."
  (let ((bound (make-hash-table :test #'eq)))
    (labels ((check-type-of (type value node)
               (unless (case type
                         ((:node) (node? value))
                         ((:node?) (or (null value) (node? value)))
                         ((:nodes) (and (listp value) (every #'node? value)))
                         ((:items) (and (listp value) (every (lambda (i) (or (node? i) (tag? i))) value)))
                         ((:var) (var? value))
                         ((:vars) (and (listp value) (every #'var? value)))
                         ((:fn) (fn? value))
                         ((:callee) (and (fn? value) (not (fn/raw value)) (null (fn/free value))))
                         ((:blk) (blk? value))
                         ((:tb) (tb? value))
                         ((:tag) (tag? value))
                         ((:cell) (ltv-cell? value))
                         ((:symbol) (symbolp value))
                         ((:datum) t))
                 (ir-error "a ~S node holds ~S where it needs a ~S" (node/kind node) value type)))
             (visible? (owner current)
               ;; OWNER is CURRENT or encloses it
               (do ((f current (fn/parent f)))
                   ((null f) nil)
                 (when (eq f owner) (return t))))
             (check-reference (var current scope node)
               (unless (member (or (var/home var) var) scope)
                 (ir-error "~S refers to ~S outside its scope" (node/kind node) (var/name var)))
               (unless (visible? (var/owner var) current)
                 (ir-error "~S is used in ~S, which its owner ~S does not enclose"
                           (var/name var) (fn/name current) (fn/name (var/owner var))))
               (when (and analyzed (not (eq (var/owner var) current)))
                 (unless (var/captured var)
                   (ir-error "~S is closed over but not marked captured" (var/name var)))
                 (do ((f current (fn/parent f)))
                     ((eq f (var/owner var)))
                   (unless (member var (fn/free f))
                     (ir-error "~S is not in the free list of ~S" (var/name var) (fn/name f))))))
             (bind (vars node)
               (dolist (v vars)
                 (when (gethash v bound) (ir-error "~S is bound twice (~S)" (var/name v) (node/kind node)))
                 (setf (gethash v bound) t)))
             (check-exit (thing id current exits node)
               ;; THING (a blk or tb) must enclose NODE; ID is the exit's identity
               (let ((owner (exit-scope/owner thing)))
                 (unless (member thing exits)
                   (ir-error "~S outside the ~S it exits" (node/kind node) (if (blk? thing) (blk/name thing) :tagbody)))
                 (unless (visible? owner current)
                   (ir-error "~S in ~S, which does not enclose it" (node/kind node) (fn/name current)))
                 (when analyzed
                   (when (and (not (eq owner current)) (null id))
                     (ir-error "a non-local ~S has no identity" (node/kind node)))
                   (when id
                     (unless (and (exit-scope/nonlocal thing) (ref-node? id)
                                  (eq (ref-node/var id) (exit-scope/idvar thing)))
                       (ir-error "a ~S's identity is not its exit's identity variable" (node/kind node)))))))
             (walk (node current scope exits)
               (unless (node? node) (ir-error "~S is not a node" node))
               (dolist (field (node-fields node))
                 (check-type-of (second field) (funcall (third field) node) node))
               (case (node/kind node)
                 ((:ref) (check-reference (ref-node/var node) current scope node))
                 ((:value-cell)
                  (let ((var (value-cell-node/var node)))
                    (check-reference var current scope node)
                    (unless (and (var/shared var) (or (not analyzed) (var-boxed? var)))
                      (ir-error "the cell of ~S is passed, but it has none" (var/name var)))))
                 ((:set)
                  (let ((var (set-node/var node)))
                    (check-reference var current scope node)
                    (when (var/special var) (ir-error "SET of the special variable ~S" (var/name var)))
                    (when (and analyzed (not (var/assigned (or (var/home var) var))))
                      (ir-error "~S is assigned but not marked so" (var/name var))))
                  (walk (set-node/value node) current scope exits))
                 ((:pass)
                  (unless (= (length (pass-node/parameters node)) (length (pass-node/arguments node)))
                    (ir-error "a PASS node with ~D parameters and ~D arguments"
                              (length (pass-node/parameters node)) (length (pass-node/arguments node))))
                  (dolist (var (pass-node/parameters node))
                    (unless (var/home var) (ir-error "~S is passed a value but is no version" (var/name var)))
                    (check-reference var current scope node))
                  (map-children (lambda (child) (walk child current scope exits)) node))
                 ((:bind)
                  (dolist (init (bind-node/inits node)) (walk init current scope exits))
                  (unless (= (length (bind-node/vars node)) (length (bind-node/inits node)))
                    (ir-error "a BIND node with ~D variables and ~D values"
                              (length (bind-node/vars node)) (length (bind-node/inits node))))
                  (bind (bind-node/vars node) node)
                  (walk (bind-node/body node) current (append (bind-node/vars node) scope) exits))
                 ((:mvbind)
                  (walk (mvbind-node/form node) current scope exits)
                  (bind (mvbind-node/vars node) node)
                  (walk (mvbind-node/body node) current (append (mvbind-node/vars node) scope) exits))
                 ((:closure)
                  (let ((fn (closure-node/fn node)))
                    (unless (eq (fn/parent fn) current)
                      (ir-error "the closure of ~S is made in ~S, not in its parent" (fn/name fn) (fn/name current)))
                    (when (fn/raw fn) (ir-error "a closure of the raw function ~S" (fn/name fn)))
                    (when (eq (fn/extent fn) :heap)
                      (dolist (var (fn/free fn))
                        (when (eq (var/extent var) :dynamic)
                          (ir-error "~S outlives the cell of ~S, which it closes over" (fn/name fn) (var/name var)))))
                    (walk (fn/body fn) fn scope exits)))
                 ((:block)
                  (let* ((blk (block-node/blk node))
                         (idvar (blk/idvar blk)))
                    (unless (eq (blk/owner blk) current)
                      (ir-error "block ~S is owned by ~S, not by ~S" (blk/name blk) (fn/name (blk/owner blk)) (fn/name current)))
                    (when idvar (bind (list idvar) node))
                    (walk (block-node/body node) current (if idvar (cons idvar scope) scope) (cons blk exits))))
                 ((:return)
                  (check-exit (return-node/blk node) (return-node/id node) current exits node)
                  (map-children (lambda (child) (walk child current scope exits)) node))
                 ((:tagbody)
                  (let* ((tb (tagbody-node/tb node))
                         (idvar (tb/idvar tb))
                         (items (tagbody-node/items node))
                         (scope (if idvar (cons idvar scope) scope)))
                    (unless (eq (tb/owner tb) current) (ir-error "a tagbody in ~S owned by another function" (fn/name current)))
                    (unless (equal (tb/tags tb) (remove-if-not #'tag? items))
                      (ir-error "a tagbody's tags are not its TB's"))
                    (do ((tags (tb/tags tb) (cdr tags)) (k 0 (1+ k)))
                        ((endp tags))
                      (let ((tag (car tags)))
                        (unless (and (eq (tag/tb tag) tb) (eql (tag/index tag) k))
                          (ir-error "tag ~S is not tag ~D of its tagbody" (tag/name tag) k))))
                    (when idvar (bind (list idvar) node))
                    (dolist (item items)
                      (when (node? item) (walk item current scope (cons tb exits))))))
                 ((:go)
                  (check-exit (tag/tb (go-node/tag node)) (go-node/id node) current exits node)
                  (map-children (lambda (child) (walk child current scope exits)) node))
                 (t (map-children (lambda (child) (walk child current scope exits)) node)))))
      (when (fn/parent fn) (ir-error "~S is not a root function" (fn/name fn)))
      (walk (fn/body fn) fn '() '())
      fn)))
