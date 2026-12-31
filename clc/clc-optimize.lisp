;;; -*- mode: lisp; -*-

(in-package "DJOS-CLC")

;;; CLC optimization (D75): IR -> IR, between analysis and code generation.
;;;
;;; It takes an analyzed root function (clc-analyze.lisp) and rewrites its tree and its closures'
;;; bodies in rounds, each a simplification and then a pruning, until a round changes nothing.  Then
;;; it clears the analysis fields and analyzes the result again, so the code generator sees free
;;; lists and non-local exits that match the tree it gets.
;;;
;;; Only rewrites that hold whatever the program does are made: global functions may be redefined,
;;; specials rebound, and errors must still happen where the source has them, so calls (of
;;; primitives too), global references and assignments are never removed or moved.
;;;
;;; Simplification:
;;;   - copy and constant propagation: a lexical variable never assigned, bound by a BIND to a
;;;     CONST or to a REF of another variable never assigned, is replaced by that node wherever it
;;;     is referenced, in closures too (which then need not close over it);
;;;   - IF on a constant test is the chosen branch; IF on (NOT x) or (NULL x) is IF on x with the
;;;     branches exchanged (no boolean is made); a SEQ as IF's test leaves its statements before
;;;     the IF;
;;;   - a SEQ is flattened, its statements without effect (CONST, REF, LTV-REF, CLOSURE) other than
;;;     the last are dropped, and so are those after a RETURN, GO or THROW;
;;;   - inlining: a CALL of a CLOSURE node (a LAMBDA called in place), or of a local function whose
;;;     one use is that call (an FLET function: a variable never assigned, bound by a BIND to a
;;;     CLOSURE; a LABELS function: a variable whose only assignment is its LABELS's, whose body
;;;     refers to no function of its LABELS, so it is not recursive), becomes a
;;;     BIND of new variables to the arguments around the function's body, in which the primitives
;;;     that read the frame (%ARG, %ARG-SUPPLIED?, %REST-LIST, %NARGS) read those variables or are
;;;     constants; the body's bindings, blocks, tagbodies and closures move to the calling function.
;;;     So does an APPLY of a LAMBDA with only required parameters, if the list has the right length (D235).
;;;     A call whose argument count the lambda list refuses is left to signal.  The next round's
;;;     propagation dissolves the parameters' bindings and decides the optional parameters' tests.
;;; Pruning, from use counts made after the simplification:
;;;   - a BIND variable (not special) with no REF or SET whose value has no effect is no longer
;;;     bound (an unused FLET function, a propagated variable); a BIND left with none is its body;
;;;   - a LABELS function whose only use is its assignment is no longer bound;
;;;   - a macro's temporary read once, before anything that could matter to its value, gives its place to that value;
;;;   - a BLOCK no RETURN exits is its body.

(defvar *optimize* t "Whether the unit optimizes its functions (clc-unit.lisp PREPARE-FUNCTION).")

(defvar *optimizer-changed* nil "True when a rewrite of the current round changed the tree.")

(defun optimizer-changed ()
  "Mark the current rewrite round as productive so the optimizer performs another pass before
final analysis."
  (setf *optimizer-changed* t))

(defvar *simplify-fn* nil "The function whose body SIMPLIFY is rewriting: the owner of inlined code.")

(defun optimize-function (fn)
  "Optimizes the analyzed root function FN and the functions it makes closures of, then analyzes
the result again.  Returns FN."
  (dotimes (pass 16)
    (let ((*optimizer-changed* nil) (*simplify-fn* fn))
      (count-uses (fn/body fn))                       ; for inlining local functions
      (setf (fn/body fn) (simplify (fn/body fn)))
      (count-uses (fn/body fn))
      (setf (fn/body fn) (prune (fn/body fn)))
      (unless *optimizer-changed* (return))))
  (clear-analysis (fn/body fn))
  (analyze-function fn))

(defun pure-node? (node)
  "True if evaluating NODE has no effect and cannot signal: it can be dropped when its value is not
used."
  (case (node/kind node)
    ((:const :ref :ltv-ref) t)
    ((:closure) (not (fn/raw (closure-node/fn node))))
    (t nil)))

(defun exit-node? (node)
  "Recognize unconditional RETURN, GO and THROW nodes so a sequence can drop unreachable successors."
  (member (node/kind node) '(:return :go :throw)))

(defun make-seq* (nodes)
  "A node evaluating NODES in order to the last one's value: nested SEQs flattened, statements
without effect other than the last dropped, and so are the statements after an exit."
  (let ((flat '()))
    (dolist (node nodes)
      (cond ((and flat (exit-node? (first flat))) (optimizer-changed))
            ((seq-node? node)
             (optimizer-changed)
             (dolist (n (seq-node/nodes node))
               (unless (and flat (exit-node? (first flat))) (push n flat))))
            (t (push node flat))))
    ;; FLAT is reversed: its first element is the value
    (let ((kept (cons (first flat)
                      (remove-if (lambda (n) (and (pure-node? n) (optimizer-changed))) (rest flat)))))
      (if (rest kept)
          (make-seq-node (nreverse kept))
          (first kept)))))

;;; ------------------------------------------------------------------------------------------
;;; Simplification

(defun propagatable? (var init)
  "Test whether references to an unassigned lexical VAR can safely be replaced with INIT, either
a literal or a reference to another unassigned variable."
  (and (not (var/special var)) (not (var/assigned var)) (not (var/check var))
       (or (const-node? init)
           (and (ref-node? init) (not (var/assigned (ref-node/var init)))))))

(defun simplify (node)
  "Rewrite NODE in the current function, propagating stable values, folding conditionals and
inlining eligible calls while preserving evaluation order."
  (case (node/kind node)
    ((:ref)
     (let ((substitute (var/substitute (ref-node/var node))))
       (if substitute
           ;; a node of its own, since what is known of the variable differs from place to place
           (progn (optimizer-changed) (if (ref-node? substitute) (make-ref-node (ref-node/var substitute)) substitute))
           node)))
    ((:if) (same-source node (simplify-if (simplify (if-node/test node)) (if-node/then node) (if-node/else node))))
    ((:seq) (same-source node (make-seq* (mapcar #'simplify (seq-node/nodes node)))))
    ((:bind)
     (let ((vars (bind-node/vars node))
           (inits (mapcar #'simplify (bind-node/inits node))))
       ;; the inits refer to variables outside the BIND: a substitute is already resolved
       (mapc (lambda (var init)
               (setf (var/inline var) nil)
               (cond ((propagatable? var init)
                      (setf (var/substitute var) init)
                      ;; what a declaration says of the copy's elements holds for the original's
                      (when (and (ref-node? init) (var/elements var) (null (var/elements (ref-node/var init))))
                        (setf (var/elements (ref-node/var init)) (var/elements var)))
                      ;; a copy would be a second use of a local function
                      (when (ref-node? init) (setf (var/inline (ref-node/var init)) nil)))
                     ((and (not (var/special var)) (not (var/check var)) (not (var/assigned var)) (= (var/uses var) 1)
                           (closure-node? init) (not (fn/raw (closure-node/fn init))))
                      (setf (var/inline var) (closure-node/fn init)))))
             vars inits)
       ;; a LABELS function used once (its assignment, and a call), not recursive
       (let ((functions (labels-functions node)))
         (dolist (entry functions)
           (let ((var (car entry)) (closure (cdr entry)))
             (when (and (= (var/uses var) 2) (not (fn/raw (closure-node/fn closure)))
                        (not (refers-to-any? (fn/body (closure-node/fn closure)) (mapcar #'car functions))))
               (setf (var/inline var) (closure-node/fn closure))))))
       ;; an inlined local function is no longer bound, nor assigned
       (same-source node
                    (remove-functions (make-bind-node vars inits (simplify (bind-node/body node)))
                                      (remove-if-not (lambda (var) (eq (var/inline var) :inlined)) vars)))))
    ((:mvbind)
     (let ((vars (mvbind-node/vars node)))
       (if (and vars (null (rest vars)))
           ;; a binding takes the primary value too
           (progn (optimizer-changed)
                  (simplify (same-source node (make-bind-node vars (list (mvbind-node/form node)) (mvbind-node/body node)))))
           (map-node #'simplify node))))
    ((:set)
     ;; the assignment of a LABELS function inlined earlier in this round goes
     (if (eq (var/inline (set-node/var node)) :inlined)
         +nil-node+
         (map-node #'simplify node)))
    ((:closure)
     (let ((fn (closure-node/fn node)))
       (let ((*simplify-fn* fn))
         (setf (fn/body fn) (simplify (fn/body fn))))
       node))
    ((:call)
     (let ((callee (simplify (call-node/callee node)))
           (args (mapcar #'simplify (call-node/args node))))
       (same-source node (or (inline-call callee args)
                             (make-call-node callee args)))))
    ((:gcall)
     (let ((node (map-node #'simplify node)))
       (same-source node (or (and (eq (gcall-node/name node) 'apply) (inline-apply (gcall-node/args node))) node))))
    (t (map-node #'simplify node))))

(defun simplify-if (test then else)
  "Given an already simplified TEST, remove NOT or NULL by exchanging branches and
fold a constant test before simplifying THEN or ELSE, avoiding work on dead code."
  (do () (nil)
    (cond ((const-node? test)
           (optimizer-changed)
           (return (simplify (if (const-node/value test) then else))))
          ((and (prim-node? test) (member (prim-node/name test) '(not null))
                (= (length (prim-node/args test)) 1))
           (optimizer-changed)
           (rotatef then else)
           (setf test (first (prim-node/args test))))
          ((seq-node? test)
           (optimizer-changed)
           (let ((nodes (seq-node/nodes test)))
             (return (make-seq* (append (butlast nodes)
                                        (list (simplify-if (car (last nodes)) then else)))))))
          (t (return (make-if-node test (simplify then) (simplify else)))))))

;;; ------------------------------------------------------------------------------------------
;;; Inlining

(defparameter *frame-primitive-names*
  '(djos-system::%nargs djos-system::%arg djos-system::%arg-supplied? djos-system::%rest-list)
  "The primitives that read the frame of the function they are in: its arguments and their count.")

(defun inline-call (callee args)
  "The inlined form of the call of CALLEE (simplified) with ARGS (simplified), or NIL."
  (let ((fn (cond ((closure-node? callee) (closure-node/fn callee))
                  ((and (ref-node? callee) (not (var/notinline (ref-node/var callee)))
                        (fn? (var/inline (ref-node/var callee))))
                   (var/inline (ref-node/var callee)))
                  (t nil))))
    (when (and fn (inlinable? fn (length args)))
      (when (ref-node? callee) (setf (var/inline (ref-node/var callee)) :inlined))
      (optimizer-changed)
      (inline-body fn args))))

(defun labels-functions (node)
  "If the BIND NODE is a LABELS's (its variables bound to NIL, then each assigned a closure, in
order, first thing in its body): a list of (var . closure-node).  Else NIL."
  (let ((vars (bind-node/vars node)) (body (bind-node/body node)))
    (and vars (seq-node? body)
         (every (lambda (init) (and (const-node? init) (null (const-node/value init)))) (bind-node/inits node))
         (> (length (seq-node/nodes body)) (length vars))
         (every (lambda (var item)
                  (and (not (var/special var)) (not (var/check var)) (set-node? item) (eq (set-node/var item) var)
                       (closure-node? (set-node/value item))))
                vars (seq-node/nodes body))
         (mapcar (lambda (var item) (cons var (set-node/value item))) vars (seq-node/nodes body)))))

(defun refers-to-any? (node vars)
  "True if NODE, or a function it makes a closure of, refers to one of VARS."
  (or (and (ref-node? node) (member (ref-node/var node) vars) t)
      (and (set-node? node) (member (set-node/var node) vars) t)
      (and (value-cell-node? node) (member (value-cell-node/var node) vars) t)
      (and (closure-node? node) (refers-to-any? (fn/body (closure-node/fn node)) vars))
      (some-child? (lambda (child) (refers-to-any? child vars)) node)))

(defun remove-functions (node doomed)
  "The BIND NODE without the local functions DOOMED (variables of its own), their bindings and
their assignments (at the head of its body)."
  (if (null doomed)
      node
      (let ((vars '()) (inits '()) (body (bind-node/body node)))
        (optimizer-changed)
        (mapc (lambda (var init) (unless (member var doomed) (push var vars) (push init inits)))
              (bind-node/vars node) (bind-node/inits node))
        (when (seq-node? body)
          (setf body (make-seq* (remove-if (lambda (item) (and (set-node? item) (member (set-node/var item) doomed)))
                                           (seq-node/nodes body)))))
        (if vars
            (make-bind-node (nreverse vars) (nreverse inits) body)
            body))))

(defun inlinable? (fn nargs)
  "True if FN's body can replace a call of FN with NARGS arguments: its lambda list accepts them,
and its frame primitives have constant indexes."
  (and (not (fn/raw fn))
       (accepts-count? fn nargs)
       (labels ((ok? (node)
                  (and (or (not (prim-node? node))
                           (not (member (prim-node/name node) *frame-primitive-names*))
                           (null (prim-node/args node))
                           (let ((index (first (prim-node/args node))))
                             (and (const-node? index) (typep (const-node/value index) '(integer 0)))))
                       ;; a closure's frame primitives read its own frame
                       (or (closure-node? node)
                           (not (some-child? (lambda (child) (not (ok? child))) node))))))
         (ok? (fn/body fn)))))

(defun inline-body (fn args)
  "FN's body as code of the function being simplified, reading its arguments from new variables
bound to ARGS."
  (let* ((owner *simplify-fn*)
         (n (length args))
         (temps (mapcar (lambda (arg) (declare (ignore arg)) (make-var (make-symbol "ARG") nil owner)) args)))
    (labels ((rest-list (vars)
               (if vars
                   (make-prim-node 'cons (list (make-ref-node (first vars)) (rest-list (rest vars))))
                   +nil-node+))
             (rewrite (node)
               (case (node/kind node)
                 ((:prim)
                  (let ((name (prim-node/name node)))
                    (if (member name *frame-primitive-names*)
                        (let ((k (and (prim-node/args node) (const-node/value (first (prim-node/args node))))))
                          (cond ((eq name 'djos-system::%nargs) (make-const-node n))
                                ((eq name 'djos-system::%arg) (if (< k n) (make-ref-node (nth k temps)) +nil-node+))
                                ((eq name 'djos-system::%arg-supplied?) (make-const-node (< k n)))
                                (t (rest-list (nthcdr k temps)))))
                        (map-node #'rewrite node))))
                 ((:bind :mvbind) (dolist (v (node-variables node)) (setf (var/owner v) owner)) (map-node #'rewrite node))
                 ((:block :tagbody) (setf (exit-scope/owner (node-exit-scope node)) owner) (map-node #'rewrite node))
                 ((:closure) (setf (fn/parent (closure-node/fn node)) owner) node)
                 (t (map-node #'rewrite node)))))
      (let ((body (rewrite (fn/body fn))))
        (if temps (make-bind-node temps args body) body)))))

(defun inline-apply (args)
  "The inlined form of APPLY with the simplified ARGS, or NIL if the first is no LAMBDA with only required parameters."
  (let* ((fn (and (closure-node? (first args)) (closure-node/fn (first args))))
         (given (butlast (rest args)))
         (count (and fn (- (fn/nreq fn) (length given)))))
    (when (and fn (rest args) (fixed-arity? fn) (<= 0 count) (inlinable? fn (fn/nreq fn)) (not (fn/raw *simplify-fn*)))
      (optimizer-changed)
      (let* ((vars (mapcar (lambda (arg) (declare (ignore arg)) (make-var (make-symbol "ARG") nil *simplify-fn*)) (rest args)))
             (list (car (last vars))) (tail (make-ref-node list)) (elements '()))
        (dotimes (k count)
          (push (make-prim-node 'car (list tail)) elements)
          (setf tail (make-prim-node 'cdr (list tail))))
        (make-bind-node
         vars (rest args)
         (make-if-node
          (make-prim-node 'eql (list (make-gcall-node 'length (list (make-ref-node list))) (make-const-node count)))
          (inline-body fn (append (mapcar #'make-ref-node (butlast vars)) (nreverse elements)))
          ;; a function with the same parameters refuses the count
          (make-prim-node 'djos-system::%apply
                          (list (make-closure-node (make-fn :name (fn/name fn) :parent *simplify-fn* :body +nil-node+
                                                            :lambda-list (fn/lambda-list fn) :nreq (fn/nreq fn)))
                                (fold-right (lambda (var rest) (make-prim-node 'cons (list (make-ref-node var) rest)))
                                            (butlast vars) (make-ref-node list))))))))))

;;; ------------------------------------------------------------------------------------------
;;; Use counts and pruning

(defun count-uses (node)
  "Sets the use counts of the variables bound and the blocks in NODE (closures included)."
  (case (node/kind node)
    ((:bind :mvbind) (dolist (v (node-variables node)) (setf (var/uses v) 0)))
    ((:block) (setf (blk/returns (block-node/blk node)) 0))
    ((:ref) (incf (var/uses (ref-node/var node))))
    ((:set) (incf (var/uses (set-node/var node))))
    ((:return) (incf (blk/returns (return-node/blk node))))
    ((:closure) (count-uses (fn/body (closure-node/fn node)))))
  (map-children #'count-uses node))

(defun prune (node)
  "Use recorded reference counts to drop unused bindings and blocks while retaining initializer
effects and reachable local functions."
  (case (node/kind node)
    ((:bind)
     ;; a LABELS function only assigned is never called
     (let ((unused (mapcan (lambda (entry) (when (= (var/uses (car entry)) 1) (list (car entry))))
                           (labels-functions node))))
       (when unused
         (let ((rest (remove-functions node unused)))
           (return-from prune (prune rest)))))
     (let ((vars '()) (inits '()))
       (mapc (lambda (var init)
               (if (and (not (var/special var)) (not (var/check var)) (zerop (var/uses var)) (pure-node? init))
                   (optimizer-changed)
                   (progn (push var vars) (push (prune init) inits))))
             (bind-node/vars node) (bind-node/inits node))
       (let ((body (prune (bind-node/body node))))
         (same-source node (cond ((null vars) body)
                                 ((and (null (rest vars)) (fold-temporary (first vars) (first inits) body)))
                                 (t (make-bind-node (nreverse vars) (nreverse inits) body)))))))
    ((:block)
     (if (zerop (blk/returns (block-node/blk node)))
         (progn (optimizer-changed) (same-source node (prune (block-node/body node))))
         (same-source node (make-block-node (block-node/blk node) (prune (block-node/body node))))))
    ((:seq) (same-source node (make-seq* (mapcar #'prune (seq-node/nodes node)))))
    ((:closure)
     (let ((fn (closure-node/fn node)))
       (setf (fn/body fn) (prune (fn/body fn)))
       node))
    (t (map-node #'prune node))))

;;; ---- Temporaries.  INCF binds its delta, then adds.  In (SETQ S (+ S (* X Y))) the product can stay in a register;
;;; bound to a variable, it is an object unless inference proves its type.  SETF binds the subforms of its place and the
;;; new value.

(defparameter *folding-primitives*
  '(+ - * / < > <= >= = car cdr cons eq eql null not consp svref schar djos-system::%svset djos-system::%aref1 djos-system::%set-aref1
    djos-system::%aref2 djos-system::%set-aref2 djos-system::%car djos-system::%cdr)
  "Primitives that evaluate all their arguments, in order, and in which a temporary's value may take its place.")

(defun fold-temporary (var init body)
  "BODY with INIT in place of the only reference to VAR, a macro's temporary, if BODY evaluates that first; else NIL."
  (when (and (null (symbol-package (var/name var)))
             (not (var/special var)) (not (var/check var)) (not (var/assigned var)) (not (var/shared var))
             (= (var/uses var) 1) (not (closure-node? init)))
    (let ((folded (replace-first body var init)))
      (when folded (optimizer-changed))
      folded)))

(defun replace-first (node var init)
  "NODE with INIT in place of an operand of it that is a reference to VAR, if nothing evaluated before that could make a
difference to INIT, or INIT to it; else NIL."
  (flet ((operand (node)
           (if (and (ref-node? node) (eq (ref-node/var node) var)) init (replace-first node var init)))
         (indifferent? (node)
           (or (const-node? node)
               ;; the value of a variable is the same later unless something assigns it
               (and (ref-node? init)
                    (let ((copied (ref-node/var init)))
                      (not (or (var/special copied) (var/captured copied) (var/shared copied) (assigns? node copied)
                               (refers-to-any? node (list var))))))
               (and (ref-node? node) (not (eq (ref-node/var node) var))
                    (let ((read (ref-node/var node)))
                      (or (not (var/assigned read))
                          (not (or (var/captured read) (var/shared read) (assigns? init read)))))))))
    (case (node/kind node)
      (:set (let ((value (operand (set-node/value node))))
              (and value (same-source node (make-set-node (set-node/var node) value)))))
      (:seq (let ((first (operand (first (seq-node/nodes node)))))
              (and first (same-source node (make-seq-node (cons first (rest (seq-node/nodes node))))))))
      (:if (let ((test (operand (if-node/test node))))
             (and test (same-source node (make-if-node test (if-node/then node) (if-node/else node))))))
      (:bind (let ((value (and (bind-node/inits node) (operand (first (bind-node/inits node))))))
               (and value (same-source node (make-bind-node (bind-node/vars node) (cons value (rest (bind-node/inits node)))
                                                            (bind-node/body node))))))
      (:prim (when (member (prim-node/name node) *folding-primitives*)
               (let next ((before '()) (args (prim-node/args node)))
                 (when args
                   (let ((value (operand (first args))))
                     (cond (value (same-source node (make-prim-node (prim-node/name node) (revappend before (cons value (rest args))))))
                           ((indifferent? (first args)) (next (cons (first args) before) (rest args)))))))))
      (t nil))))

(defun assigns? (node var)
  "Does NODE itself, apart from the functions it makes, assign VAR?"
  (or (and (set-node? node) (eq (set-node/var node) var))
      (some-child? (lambda (child) (assigns? child var)) node)))

;;; ------------------------------------------------------------------------------------------
;;; Clearing the analysis

(defun clear-analysis (node)
  "Empties the analysis fields of the bindings in NODE and of the functions it makes closures of."
  (flet ((clear-var (var) (setf (var/captured var) nil (var/assigned var) (and (var/shared var) t))))
    (case (node/kind node)
      ((:bind :mvbind) (mapc #'clear-var (node-variables node)))
      ((:block :tagbody) (let ((scope (node-exit-scope node))) (setf (exit-scope/nonlocal scope) nil (exit-scope/idvar scope) nil)))
      ((:return) (setf (return-node/id node) nil))
      ((:go) (setf (go-node/id node) nil))
      ((:closure)
       (let ((fn (closure-node/fn node)))
         (setf (fn/free fn) '())
         (clear-analysis (fn/body fn))))))
  (map-children #'clear-analysis node))
