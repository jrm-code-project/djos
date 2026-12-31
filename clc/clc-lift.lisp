;;; -*- mode: lisp; -*-

(in-package "DJOS-CLC")

;;; CLC lambda lifting, closure hoisting (D178) and lambda drifting (D179): IR -> IR, after optimization
;;; and before code generation, on a unit's toplevel function.  All three make fewer closures.
;;;
;;; Lifting.  A local function (FLET, LABELS, named LET) whose every use is a call is given the
;;; variables it closes over as further parameters, and each call passes them.  It then closes over
;;; nothing: it is a root function, and its calls are KCALL nodes, which jump to its label.  No
;;; closure is made, and for LABELS no value cell.  For a variable that is assigned, its value cell is
;;; passed (a VALUE-CELL node), which it had already since the function closed over it (D180); the
;;; parameter that receives it reads and assigns the same cell.  The identity of an exit cannot be passed,
;;; as the function must stay inside its BLOCK or TAGBODY: such a function keeps its closure.  What a function
;;; needs includes what the lifted functions it calls need, so the answer is a greatest fixed point:
;;; all are assumed liftable, and those that fail are taken out until none does.
;;;
;;; A local function that closes over nothing but such functions needs no parameters, so it may be
;;; used as a value too: its calls are KCALLs, and as a value it is a constant (see hoisting).
;;;
;;; A lifted function's tail call of itself is a loop in its frame (CG-SELF-TAIL-CALL), which does not
;;; pass again the parameters that stay the same: passing them at each step made long loops slower
;;; than their closures did.
;;;
;;; Hoisting.  A closure is made as far out as what it closes over allows, without new parameters:
;;;   - one that closes over nothing is made once, when the unit is loaded, and kept in a constant
;;;     slot, as a LOAD-TIME-VALUE is;
;;;   - one inside a loop (a TAGBODY with a GO backward) that closes over nothing bound in the loop is
;;;     made once before the loop.  A value cell is made where its variable is bound, so sharing one
;;;     closure shares the same cells.
;;; Two evaluations of a FUNCTION form may thus return one object, which CLHS 3.1.2.1.3 permits.
;;;
;;; A lifted function that calls itself in tail position is a loop too, in one frame.  What closes over nothing but
;;; parameters that every call of itself passes on is made before a :LOOP-HEAD node, to which those calls go back (D235).
;;;
;;; A closure in a conditional part of a loop is then made even if that part never runs, once for each
;;; time the loop is entered.
;;;
;;; Drifting.  A closure bound to a variable (an FLET or LET, or the functions of a LABELS together)
;;; is made further down, at the innermost place that encloses its uses, when some path through the
;;; function then never makes it: the place is in an arm of an IF, or after a statement that may have
;;; left.  It does not enter a loop or another function, which would make it more often.  Making it later
;;; changes nothing: a closed-over variable is either never assigned or read through its value cell.
;;;
;;; Decisions use hash tables only to look things up, never to enumerate, and names come from
;;; MAKE-SYMBOL: the host's and the target's units must be identical.

(defvar *lambda-lifting* t "Whether an optimized unit lifts its local functions, and hoists and drifts its closures.")

(defparameter *maximum-lifted-variables* 8
  "The most variables a function is given as parameters. Each call pushes them, which for many would
cost more than the closure.")

(defstruct (local-function (:conc-name local-function/) (:copier nil) (:predicate nil))
  "A local function that may be lifted."
  (var nil :read-only t) (fn nil :read-only t)
  (liftable? t)
  (value? nil)                          ; referenced other than as the callee of a call
  (assignments 0)                       ; its LABELS's is the only one allowed
  (extras '())                          ; the variables it needs as parameters
  (cell nil))                           ; the constant slot that holds it as a value

(defvar *local-functions* nil "Variable -> its LOCAL-FUNCTION, for the root function being lifted.")
(defvar *lifted-root* nil "The unit's toplevel function.")
(defvar *constant-closures* '() "(cell . fn) for each closure to make at load time, newest first.")

;;; ------------------------------------------------------------------------------------------
;;; Which functions can be lifted

(defun lifted (var)
  "The LOCAL-FUNCTION bound to VAR if it can be lifted, as far as is known, else NIL."
  (let ((entry (gethash var *local-functions*)))
    (and entry (local-function/liftable? entry) entry)))

(defun fixed-frame? (fn)
  "Can FN take further arguments after its own? Not if it has optional ones or reads their count."
  (and (zerop (fn/nopt fn)) (not (fn/rest? fn))
       (labels ((ok? (node)
                  (and (not (and (prim-node? node)
                                 (not (eq (prim-node/name node) 'djos-system::%arg))
                                 (member (prim-node/name node) *frame-primitive-names*)))
                       (not (some-child? (lambda (child) (not (ok? child))) node)))))
         (ok? (fn/body fn)))))

(defun collect-local-functions (root)
  "Enter ROOT's local functions in *LOCAL-FUNCTIONS* with their uses. Return them in order, and a table
of the variables that hold the identity of an exit."
  (let ((found '()) (exits (make-hash-table :test #'eq)))
    (labels ((enter (var fn)
               (unless (fn/raw fn)
                 (let ((entry (make-local-function :var var :fn fn)))
                   (setf (gethash var *local-functions*) entry)
                   (push entry found))))
             (note-exit (id)
               (when id (setf (gethash (ref-node/var id) exits) t)))
             (walk (node)
               (case (node/kind node)
                 ((:bind)
                  (dolist (entry (labels-functions node)) (enter (car entry) (closure-node/fn (cdr entry))))
                  (mapc (lambda (var init)
                          (when (and (closure-node? init) (not (var/special var)) (not (var/check var)) (not (var/assigned var)))
                            (enter var (closure-node/fn init))))
                        (bind-node/vars node) (bind-node/inits node))
                  (map-children #'walk node))
                 ((:ref)
                  (let ((entry (gethash (ref-node/var node) *local-functions*)))
                    (when entry (setf (local-function/value? entry) t))))
                 ((:set)
                  (let ((entry (gethash (set-node/var node) *local-functions*)))
                    (when (and entry (> (incf (local-function/assignments entry)) 1))
                      (setf (local-function/liftable? entry) nil)))
                  (walk (set-node/value node)))
                 ((:call)
                  (let* ((callee (call-node/callee node))
                         (entry (and (ref-node? callee) (gethash (ref-node/var callee) *local-functions*))))
                    (cond ((null entry) (walk callee))
                          ;; a call with a wrong number of arguments is left to signal
                          ((not (accepts-count? (local-function/fn entry) (length (call-node/args node))))
                           (setf (local-function/liftable? entry) nil)))
                    (mapc #'walk (call-node/args node))))
                 ((:closure) (walk (fn/body (closure-node/fn node))))
                 ((:return) (note-exit (return-node/id node)) (map-children #'walk node))
                 ((:go) (note-exit (go-node/id node)))
                 (t (map-children #'walk node)))))
      (walk (fn/body root)))
    (values (nreverse found) exits)))

(defun decide-lifting (entries exits)
  "Leave LIFTABLE? true in those of ENTRIES that can be lifted, with their EXTRAS."
  (labels ((add (entry var)
             (unless (member var (local-function/extras entry))
               (setf (local-function/extras entry) (append (local-function/extras entry) (list var)))
               t))
           (propagate ()
             ;; what each needs itself, then what the functions it calls need, until nothing is added
             (dolist (entry entries)
               (setf (local-function/extras entry)
                     (remove-if #'lifted (fn/free (local-function/fn entry)))))
             (do ((changed t)) ((not changed))
               (setf changed nil)
               (dolist (entry entries)
                 (when (local-function/liftable? entry)
                   (dolist (var (fn/free (local-function/fn entry)))
                     (let ((callee (lifted var)))
                       (when (and callee (not (eq callee entry)))
                         (dolist (extra (local-function/extras callee))
                           (when (add entry extra) (setf changed t))))))))))
           (possible? (entry)
             (let ((extras (local-function/extras entry)))
               (or (null extras)
                   (and (not (local-function/value? entry))
                        (<= (length extras) *maximum-lifted-variables*)
                        (notany (lambda (var) (gethash var exits)) extras)
                        (fixed-frame? (local-function/fn entry)))))))
    (do ((failed t)) ((not failed))
      (setf failed nil)
      (propagate)
      ;; a function that fails becomes a variable its callers need
      (dolist (entry (remove-if #'possible? (remove-if-not #'local-function/liftable? entries)))
        (setf (local-function/liftable? entry) nil failed t)))
    (dolist (entry entries)
      (when (local-function/liftable? entry)
        (dolist (var (local-function/extras entry))
          (when (var/assigned var) (setf (var/shared var) t)))))))

;;; ------------------------------------------------------------------------------------------
;;; Lifting them

(defun constant-closure (fn)
  "Make FN, which closes over nothing, a closure of the toplevel function made when the unit is loaded.
Return the constant slot's cell."
  (let ((cell (make-ltv-cell)))
    (push cell *ltv-cells*)
    (push (cons cell fn) *constant-closures*)
    (setf (fn/parent fn) *lifted-root*)
    cell))

(defun lift-calls (node substitutes)
  "NODE without the bindings of the lifted functions, its calls of them passing their extra variables.
SUBSTITUTES maps variables to the parameters that stand for them in the function NODE is in."
  (labels ((current (var) (or (cdr (assoc var substitutes)) var))
           (pass (var) (if (var/shared var) (make-value-cell-node (current var)) (make-ref-node (current var))))
           (constant (entry)
             (or (local-function/cell entry)
                 (setf (local-function/cell entry) (constant-closure (local-function/fn entry)))))
           (walk (node)
             (case (node/kind node)
               ((:ref)
                (let* ((var (ref-node/var node)) (entry (lifted var)))
                  (cond (entry (make-ltv-ref-node (constant entry)))
                        ((assoc var substitutes) (make-ref-node (current var)))
                        (t node))))
               ((:set) (same-source node (make-set-node (current (set-node/var node)) (walk (set-node/value node)))))
               ((:call)
                (let* ((callee (call-node/callee node))
                       (entry (and (ref-node? callee) (lifted (ref-node/var callee)))))
                  (if entry
                      (same-source node
                                   (make-kcall-node (local-function/fn entry)
                                                    (append (mapcar #'walk (call-node/args node))
                                                            (mapcar #'pass (local-function/extras entry)))))
                      (map-node #'walk node))))
               ((:bind)
                (let ((doomed (remove-if-not #'lifted (bind-node/vars node))))
                  (dolist (var doomed) (lift-body (lifted var)))
                  (if doomed
                      (same-source node (walk (remove-functions node doomed)))
                      (map-node #'walk node))))
               ((:closure)
                (let ((fn (closure-node/fn node)))
                  (setf (fn/body fn) (walk (fn/body fn)))
                  node))
               (t (map-node #'walk node)))))
    (walk node)))

(defun lift-body (entry)
  "Make the function of ENTRY a root function that takes its extra variables after its own arguments."
  (let* ((fn (local-function/fn entry)) (extras (local-function/extras entry)) (first (fn/nreq fn))
         (parameters (mapcar (lambda (var)
                               (let ((parameter (make-var (var/name var) nil fn (var/check var) (var/elements var) (var/trusted var) (var/hint var))))
                                 (when (var/shared var) (setf (var/shared parameter) :given (var/assigned parameter) t))
                                 parameter))
                             extras))
         (body (lift-calls (fn/body fn) (mapcar #'cons extras parameters))))
    (setf (fn/free fn) '()
          (fn/nreq fn) (+ first (length extras)))
    ;; one used as a value has become, or will, a closure of the toplevel function
    (unless (local-function/value? entry)
      (setf (fn/parent fn) nil)
      (push fn (fn/lifted *lifted-root*)))
    (setf (fn/body fn)
          (if extras
              (let ((index (1- first)))
                (make-bind-node parameters
                                (mapcar (lambda (parameter)
                                          (setf (var/parameter parameter) (incf index))
                                          (make-prim-node 'djos-system::%arg (list (make-const-node index))))
                                        parameters)
                                body))
              body))))

;;; ------------------------------------------------------------------------------------------
;;; Hoisting

(defun hoist-constants (node owner)
  "NODE, in the function OWNER, with each closure that closes over nothing read from a constant slot."
  (labels ((walk (node)
             (if (closure-node? node)
                 (let ((fn (closure-node/fn node)))
                   (setf (fn/body fn) (hoist-constants (fn/body fn) fn))
                   ;; the toplevel function's own are made once already
                   (if (or (fn/free fn) (fn/raw fn) (eq owner *lifted-root*))
                       node
                       (make-ltv-ref-node (constant-closure fn))))
                 (map-node #'walk node))))
    (walk node)))

(defun looping-tagbody? (node)
  "Does the TAGBODY NODE have a GO to a tag at or before the statement the GO is in?"
  (let ((passed '()))
    (labels ((goes-back? (node)
               (or (and (go-node? node) (member (go-node/tag node) passed) t)
                   (and (closure-node? node) (goes-back? (fn/body (closure-node/fn node))))
                   (some-child? #'goes-back? node))))
      (dolist (item (tagbody-node/items node) nil)
        (cond ((tag? item) (push item passed))
              ((goes-back? item) (return t)))))))

(defun variables-bound-in (node)
  "A table of the variables bound in NODE, those of its closures' bodies and exits' identities included."
  (let ((table (make-hash-table :test #'eq)))
    (labels ((enter (var) (when var (setf (gethash var table) t)))
             (walk (node)
               (mapc #'enter (node-variables node))
               (let ((scope (node-exit-scope node))) (when scope (enter (exit-scope/idvar scope))))
               (when (closure-node? node) (walk (fn/body (closure-node/fn node))))
               (map-children #'walk node)))
      (walk node))
    table))

(defun extract-closures (node owner lasting?)
  "NODE, in the function OWNER, with each closure that closes only over LASTING? variables read from a new variable. Also
those variables, and the closures' nodes."
  (let ((vars '()) (closures '()))
    (labels ((walk (node)
               (cond ((and (closure-node? node) (not (fn/raw (closure-node/fn node)))
                           (every lasting? (fn/free (closure-node/fn node))))
                      (let ((var (make-var (make-symbol "HOISTED") nil owner)))
                        (push var vars)
                        (push node closures)
                        (make-ref-node var)))
                     (t (map-node #'walk node)))))
      (let ((rest (walk node)))
        (values rest (nreverse vars) (nreverse closures))))))

(defun hoist-from-loops (node owner)
  "NODE, in the function OWNER, with the closures that do not depend on a loop made before it."
  (labels ((walk (node)
             (case (node/kind node)
               ((:closure)
                (let ((fn (closure-node/fn node)))
                  (setf (fn/body fn) (hoist-from-loops (fn/body fn) fn))
                  node))
               ((:tagbody) (if (looping-tagbody? node) (walk-loop node) (map-node #'walk node)))
               (t (map-node #'walk node))))
           (walk-loop (loop)
             (let ((inside (variables-bound-in loop)))
               (multiple-value-bind (rest vars closures) (extract-closures loop owner (lambda (var) (not (gethash var inside))))
                 (let ((rest (map-node #'walk rest)))
                   (if vars
                       (make-bind-node vars (mapcar #'walk closures) rest)
                       rest))))))
    (walk node)))

(defun tail-calls-itself? (fn)
  "Does FN, a lifted function, call itself in tail position, other than by a RETURN?"
  (labels ((tail? (node)
             (case (node/kind node)
               (:kcall (eq (kcall-node/fn node) fn))
               (:if (or (tail? (if-node/then node)) (tail? (if-node/else node))))
               (:seq (tail? (car (last (seq-node/nodes node)))))
               (:bind (and (notany #'var/special (bind-node/vars node)) (tail? (bind-node/body node))))
               (:mvbind (and (notany #'var/special (mvbind-node/vars node)) (tail? (mvbind-node/body node))))
               (:block (and (not (blk/nonlocal (block-node/blk node))) (tail? (block-node/body node)))))))
    (and (fixed-arity? fn) (tail? (fn/body fn)))))

(defun argument-index (node)
  "The index of the argument that NODE reads, or NIL if it is no %ARG with a constant index."
  (and (prim-node? node) (eq (prim-node/name node) 'djos-system::%arg)
       (const-node? (first (prim-node/args node)))
       (const-node/value (first (prim-node/args node)))))

(defun passed-on? (var index calls)
  "Does each of CALLS, all those FN's own body makes of FN, pass VAR, bound to its argument INDEX, in the same place, so that
it is the same in every turn?"
  (let ((cell? (eq (var/shared var) :given)))
    (and (or cell? (not (var/assigned var)))
         (every (lambda (call)
                  (let ((arg (nth index (kcall-node/args call))))
                    (if cell?
                        (and (value-cell-node? arg) (eq (value-cell-node/var arg) var))
                        (and (ref-node? arg) (eq (ref-node/var arg) var)))))
                calls))))

(defun hoist-from-tail-loop (fn)
  "If the lifted function FN is a loop, make the closures that are the same in every turn before a :LOOP-HEAD."
  (when (tail-calls-itself? fn)
    (let ((calls '()) (lasting '()) (varying '()) (body (fn/body fn)))
      (labels ((note-calls (node)
                 (when (and (kcall-node? node) (eq (kcall-node/fn node) fn)) (push node calls))
                 (map-children #'note-calls node))
               (wrap (bindings body)
                 (if bindings (make-bind-node (mapcar #'car bindings) (mapcar #'cdr bindings) body) body)))
        (note-calls body)
        ;; the parameters are bound first, by one or more BINDs
        (do () ((not (and (bind-node? body) (notany #'var/special (bind-node/vars body))
                          (every #'argument-index (bind-node/inits body)))))
          (mapc (lambda (var init)
                  (if (passed-on? var (argument-index init) calls)
                      (push (cons var init) lasting)
                      (push (cons var init) varying)))
                (bind-node/vars body) (bind-node/inits body))
          (setf body (bind-node/body body)))
        (multiple-value-bind (rest vars closures) (extract-closures body fn (lambda (var) (assoc var lasting)))
          (when vars
            (setf (fn/body fn)
                  (wrap (reverse lasting)
                        (make-bind-node vars closures (make-loop-head-node (wrap (reverse varying) rest)))))))))))

;;; ------------------------------------------------------------------------------------------
;;; Drifting

(defun may-exit? (node)
  "Does NODE contain a RETURN, GO or THROW of the function it is in?"
  (or (exit-node? node)
      (some-child? #'may-exit? node)))

(defun drift-down (node vars wrap)
  "Move the bindings of VARS, which WRAP puts around a node, from NODE to the innermost place in it that
encloses their uses. Return the new node, or NIL if every path would still make the closures."
  (let ((gain nil))
    (labels ((user (node)
               ;; the one child of NODE that uses VARS, if it can hold their bindings
               (let ((users '()))
                 (map-children (lambda (child) (when (refers-to-any? child vars) (push child users))) node)
                 (and users (null (rest users))
                      (not (immutable-leaf? (first users)))
                      (not (and (tagbody-node? node) (looping-tagbody? node)))
                      (not (loop-head-node? node))
                      (first users))))
             (skipped? (node child)
               ;; can control leave NODE without reaching CHILD?
               (case (node/kind node)
                 ((:if) (not (eq child (if-node/test node))))
                 ((:tagbody) t)
                 (t (block siblings
                      (map-children (lambda (sibling)
                                      (cond ((eq sibling child) (return-from siblings nil))
                                            ((may-exit? sibling) (return-from siblings t))))
                                    node)
                      nil))))
             (descend (node)
               (let ((child (user node)))
                 (cond (child
                        (when (skipped? node child) (setf gain t))
                        (map-node (lambda (n) (if (eq n child) (descend n) n)) node))
                       (t (funcall wrap node))))))
      (let ((new (descend node)))
        (and gain new)))))

(defun drift-closures (node)
  "NODE with the closures it binds to variables made only on the paths that use them."
  (labels ((walk (node)
             (case (node/kind node)
               ((:closure)
                (let ((fn (closure-node/fn node)))
                  (setf (fn/body fn) (drift-closures (fn/body fn)))
                  node))
               ;; the inner ones first: a function may be used only by one that has drifted
               ((:bind) (drift (map-node #'walk node)))
               (t (map-node #'walk node))))
           (drift (node)
             (let ((functions (labels-functions node)))
               (if functions
                   (or (drift-group node (length functions)) node)
                   (drift-each node))))
           (drift-group (node count)
             ;; a LABELS's functions refer to each other through their variables, and stay together
             (let ((vars (bind-node/vars node)) (nodes (seq-node/nodes (bind-node/body node))))
               (drift-down (make-seq* (nthcdr count nodes)) vars
                           (lambda (body)
                             (make-bind-node vars (bind-node/inits node)
                                             (make-seq-node (append (subseq nodes 0 count) (list body))))))))
           (drift-each (node)
             (let ((vars '()) (inits '()) (body (bind-node/body node)))
               (mapc (lambda (var init)
                       (let ((new (and (closure-node? init) (not (var/special var)) (not (var/check var)) (not (var/assigned var))
                                       (drift-down body (list var) (lambda (body) (make-bind-node (list var) (list init) body))))))
                         (cond (new (setf body new))
                               (t (push var vars) (push init inits)))))
                     (bind-node/vars node) (bind-node/inits node))
               (cond ((null vars) body)
                     ((eq body (bind-node/body node)) node)
                     (t (make-bind-node (nreverse vars) (nreverse inits) body))))))
    (walk node)))

;;; ------------------------------------------------------------------------------------------
;;; The phase

(defun map-unit-functions (function root)
  "Call FUNCTION on ROOT and then on each function lifted out of it."
  (funcall function root)
  (mapc function (fn/lifted root)))

(defun reanalyze (root)
  "Analyze ROOT and the functions lifted out of it again after their trees changed."
  (map-unit-functions (lambda (fn) (clear-analysis (fn/body fn))) root)
  (map-unit-functions #'analyze-function root))

(defun lift-and-drift (root)
  "Lift the local functions of ROOT, a unit's analyzed toplevel function, and hoist and drift its closures.
FN/LIFTED holds the lifted ones, themselves analyzed. Return ROOT."
  (let ((*local-functions* (make-hash-table :test #'eq)) (*lifted-root* root) (*constant-closures* '())
        (*optimizer-changed* nil))
    (multiple-value-bind (entries exits) (collect-local-functions root)
      (decide-lifting entries exits)
      (setf (fn/body root) (lift-calls (fn/body root) '()))
      (make-constant-closures root)
      (reanalyze root))
    (map-unit-functions (lambda (fn) (setf (fn/body fn) (hoist-constants (fn/body fn) fn))) root)
    (make-constant-closures root)
    (map-unit-functions (lambda (fn) (setf (fn/body fn) (hoist-from-loops (fn/body fn) fn))) root)
    (mapc #'hoist-from-tail-loop (fn/lifted root))
    (map-unit-functions (lambda (fn) (setf (fn/body fn) (drift-closures (fn/body fn)))) root)
    (reanalyze root)
    root))

(defun make-constant-closures (root)
  "Store the closures hoisted to load time so far in their constant slots before anything else in ROOT runs."
  (when *constant-closures*
    (setf (fn/body root)
          (make-seq-node (append (mapcar (lambda (entry) (make-ltv-init-node (car entry) (make-closure-node (cdr entry))))
                                         (reverse *constant-closures*))
                                 (list (fn/body root))))
          *constant-closures* '())))
