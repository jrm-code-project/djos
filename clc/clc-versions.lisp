;;; -*- mode: lisp; -*-

(in-package "DJOS-CLC")

;;; CLC versions (D236): static single assignment for the variables that live in frame slots.  IR -> IR, after the
;;; optimizer.  Lifting, the extents and inference see the result; then RESOLVE-VERSIONS undoes it for the code generator.
;;;
;;; Versions.  Every SET of such a variable, its home, defines a new variable, a version (VAR/HOME), and each REF names the
;;; version it reads.  The home itself is the version its binding defines.  So no variable without a value cell is
;;; ever assigned: a version has one definition, which every path to its uses passes.
;;;
;;; Parameters.  Where paths meet that bring different versions, a version is defined that stands for all: a parameter of
;;; the tag, the end of the BLOCK or the end of the IF.  A :PASS node on each path gives it its value, as a call would.  So
;;; the variables of a loop are the parameters of its tag, and a GO passes the next values.
;;;
;;; What it is for.  A version is a constant or a copy for good, or not at all.  References to one that is a constant are
;;; the constant.  It has one type, and a parameter that of all it is passed.  References to a copy of another variable are
;;; that variable, where its current version is still the one copied.  A SET whose version nothing reads goes, if its value
;;; has no effect.  All this enables the optimizer again, so they take turns.
;;;
;;; Undoing it.  Of the versions of a home only the current one is ever read, so they never need to exist at once: all
;;; have the home's slot.  A :PASS between versions of one home moves nothing.  So the home still counts as assigned: what
;;; its slot holds changes, and no phase may take it for constant.  Each node keeps the type its version gave it.  Without
;;; the versions the tree is what the code generator's loops in registers (D234) are made for: one variable a loop variable.
;;;
;;; Left alone, and still assigned: variables with value cells, those that are assigned within a CATCH, UNWIND-PROTECT, or
;;; BLOCK or TAGBODY left by an unwinder and bound outside it, for control may come from anywhere inside; those bound to
;;; closures, which lifting takes care of; and functions that record their source, whose debugger shows variables.

(defvar *variable-versions* t "Whether an optimized unit gives assigned variables versions.")

(defvar *homes* nil "The variables that get versions in the function being converted: var -> T.")
(defvar *current-versions* '()
  "(home . version) for each home in scope, innermost first, or :DEAD where control does not get to.")
(defvar *visible-variables* '() "The variables bound around the node.")
(defvar *version-values* nil "Version -> the CONST or REF node whose value it has.")
(defvar *passed-versions* nil "Parameter -> the versions passed to it.")
(defvar *version-targets* '() "(blk-or-tag homes parameters . whether control gets there) for the exits in scope.")

;;; ------------------------------------------------------------------------------------------
;;; Which variables

(defun barrier? (node)
  "Can control come from anywhere inside NODE to code of its function that runs after or in it?"
  (case (node/kind node)
    ((:catch :uwp) t)
    ((:block :tagbody) (exit-scope/nonlocal (node-exit-scope node)))
    (t nil)))

(defun find-homes (fn)
  "A table of the variables of the analyzed function FN that get versions; empty if it records its source."
  (let ((homes (make-hash-table :test #'eq)))
    (labels ((candidate? (var)
               (and (var/assigned var) (not (var/special var)) (not (var/captured var)) (not (var/shared var))))
             (enter (node)
               (let ((functions (mapcar #'car (and (bind-node? node) (labels-functions node))))
                     (inits (and (bind-node? node) (bind-node/inits node))))
                 (dolist (var (node-variables node))
                   (let ((init (pop inits)))
                     (when (and (candidate? var) (not (member var functions)) (not (and init (closure-node? init))))
                       (setf (gethash var homes) t))))))
             (walk (node inside)
               ;; INSIDE is the variables bound within the innermost barrier, or :ALL without one
               (when (node/source node) (return-from find-homes (make-hash-table :test #'eq)))
               (enter node)
               (when (and (set-node? node) (not (eq inside :all)) (not (member (set-node/var node) inside)))
                 (remhash (set-node/var node) homes))
               (let ((inside (cond ((barrier? node) '())
                                   ((eq inside :all) :all)
                                   (t (append (node-variables node) inside)))))
                 (map-children (lambda (child) (walk child inside)) node))))
      (walk (fn/body fn) :all))
    homes))

(defun homes-assigned-in (node)
  "The homes in scope that NODE assigns, in the order of *CURRENT-VERSIONS*."
  (let ((assigned '()))
    (labels ((walk (node)
               (when (and (set-node? node) (gethash (set-node/var node) *homes*)) (pushnew (set-node/var node) assigned))
               (map-children #'walk node)))
      (walk node))
    (and (consp *current-versions*)
         (mapcan (lambda (entry) (and (member (car entry) assigned) (list (car entry)))) *current-versions*))))

;;; ------------------------------------------------------------------------------------------
;;; Conversion

(defun make-version (home)
  "A new version of HOME, which means what its declarations say of it."
  (let ((version (make-var (var/name home) nil (var/owner home) (var/check home) (var/elements home) (var/trusted home) (var/hint home))))
    (setf (var/home version) home (var/type version) (var/type home))
    version))

(defun current-version (home)
  "The version of HOME read here; HOME itself in code that is never reached."
  (or (and (consp *current-versions*) (cdr (assoc home *current-versions*))) home))

(defun with-versions (homes versions current)
  "CURRENT with VERSIONS as the current ones of HOMES."
  (if (or (null homes) (eq current :dead))
      current
      (mapcar (lambda (entry)
                (let ((position (position (car entry) homes)))
                  (if position (cons (car entry) (nth position versions)) entry)))
              current)))

(defun note-version-value (version node)
  "VERSION has the value of NODE: remember it if a REF of VERSION can be replaced by NODE."
  (when (and (null (var/check version)) (null (var/hint version)) (null (var/elements version))
             (or (const-node? node)
                 (and (ref-node? node)
                      (let ((var (ref-node/var node)))
                        (or (var/home var) (gethash var *homes*) (not (or (var/assigned var) (var/special var))))))))
    (setf (gethash version *version-values*) node)))

(defun still-current? (var)
  "Has VAR, a version or a variable never assigned, its value in its slot here?"
  (let ((home (or (var/home var) var)))
    (if (gethash home *homes*)
        (and (consp *current-versions*) (eq (cdr (assoc home *current-versions*)) var))
        (member var *visible-variables*))))

(defun version-reference (var)
  "The node to read the version VAR: its REF, or what is known to have the same value."
  (let ((value (gethash var *version-values*)))
    (cond ((null value) (make-ref-node var))
          ((const-node? value) (optimizer-changed) value)
          ((still-current? (ref-node/var value)) (optimizer-changed) (version-reference (ref-node/var value)))
          (t (make-ref-node var)))))

(defun pass-versions (form homes parameters)
  "FORM, after which the current versions of HOMES are passed to PARAMETERS, if control gets that far."
  (if (or (null homes) (eq *current-versions* :dead))
      form
      (make-pass-node form parameters
                      (mapcar (lambda (home parameter)
                                (let ((version (current-version home)))
                                  (push version (gethash parameter *passed-versions*))
                                  (make-ref-node version)))
                              homes parameters))))

(defun note-merged-value (parameter)
  "All that is passed to PARAMETER is known: if it is always one constant or one variable's value, so is PARAMETER."
  (let ((values (mapcar (lambda (version) (gethash version *version-values*)) (gethash parameter *passed-versions*))))
    (flet ((same? (value)
             (let ((first (first values)))
               (cond ((or (null first) (null value)) nil)
                     ((and (const-node? first) (const-node? value)) (eql (const-node/value first) (const-node/value value)))
                     ((and (ref-node? first) (ref-node? value)) (eq (ref-node/var first) (ref-node/var value)))))))
      (when (and values (every #'same? values)) (note-version-value parameter (first values))))))

(defun convert-if (node)
  "CONVERT-VERSIONS of an IF: what its arms leave different becomes parameters of its end."
  (let* ((test (convert-versions (if-node/test node))) (before *current-versions*)
         (then (convert-versions (if-node/then node))) (after-then *current-versions*)
         (else (progn (setf *current-versions* before) (convert-versions (if-node/else node)))) (after-else *current-versions*))
    (cond ((eq after-then :dead))
          ((eq after-else :dead) (setf *current-versions* after-then))
          (t (let* ((homes (mapcan (lambda (left right) (and (not (eq (cdr left) (cdr right))) (list (car left)))) after-then after-else))
                    (parameters (mapcar #'make-version homes)))
               (setf else (pass-versions else homes parameters)
                     *current-versions* after-then
                     then (pass-versions then homes parameters))
               (mapc #'note-merged-value parameters)
               (setf *current-versions* (with-versions homes parameters after-then)))))
    (make-if-node test then else)))

(defun convert-block (node)
  "CONVERT-VERSIONS of a BLOCK: its end has parameters for the homes assigned in it."
  (let* ((blk (block-node/blk node)) (homes (homes-assigned-in node)) (parameters (mapcar #'make-version homes))
         (before *current-versions*) (target (list blk homes parameters (blk/nonlocal blk))))
    (let* ((body (let ((*version-targets* (cons target *version-targets*))) (convert-versions (block-node/body node))))
           (body (pass-versions body homes parameters)))
      (mapc #'note-merged-value parameters)
      (setf *current-versions*
            (if (or (fourth target) (not (eq *current-versions* :dead))) (with-versions homes parameters before) :dead))
      (make-block-node blk body))))

(defun convert-tagbody (node)
  "CONVERT-VERSIONS of a TAGBODY: each tag has parameters for the homes assigned in it."
  (let* ((homes (homes-assigned-in node)) (before *current-versions*) (items '())
         (targets (mapcar (lambda (tag) (list tag homes (mapcar #'make-version homes) t)) (tb/tags (tagbody-node/tb node)))))
    (let ((*version-targets* (append targets *version-targets*)))
      (dolist (item (tagbody-node/items node))
        (cond ((tag? item)
               (let ((parameters (third (assoc item targets))))
                 (when (and homes (not (eq *current-versions* :dead)))
                   (push (pass-versions +nil-node+ homes parameters) items))
                 (setf *current-versions* (with-versions homes parameters before))
                 (push item items)))
              (t (push (convert-versions item) items)))))
    (make-tagbody-node (tagbody-node/tb node) (nreverse items))))

(defun convert-binding (node)
  "CONVERT-VERSIONS of a BIND or MVBIND, whose variables are their own first versions."
  (let* ((vars (node-variables node)) (homes (remove-if-not (lambda (var) (gethash var *homes*)) vars))
         (inits (if (bind-node? node)
                    (mapcar #'convert-versions (bind-node/inits node))
                    (list (convert-versions (mvbind-node/form node))))))
    (when (bind-node? node)
      (mapc (lambda (var init) (when (gethash var *homes*) (note-version-value var init))) vars inits))
    (unless (eq *current-versions* :dead)
      (setf *current-versions* (append (mapcar (lambda (home) (cons home home)) homes) *current-versions*)))
    (let ((body (let ((*visible-variables* (append vars *visible-variables*)))
                  (convert-versions (if (bind-node? node) (bind-node/body node) (mvbind-node/body node))))))
      (when (consp *current-versions*)
        (setf *current-versions* (nthcdr (length homes) *current-versions*)))
      (if (bind-node? node)
          (make-bind-node vars inits body)
          (make-mvbind-node vars (first inits) body)))))

(defun convert-versions (node)
  "NODE with versions for the *HOMES* it reads and assigns; *CURRENT-VERSIONS* goes from before it to after it."
  (same-source node (convert-node node)))

(defun convert-node (node)
  "CONVERT-VERSIONS without the source text."
  (case (node/kind node)
    ((:ref) (let ((var (ref-node/var node))) (if (gethash var *homes*) (version-reference (current-version var)) node)))
    ((:set)
     (let ((home (set-node/var node)) (value (convert-versions (set-node/value node))))
       (cond ((gethash home *homes*)
              (let ((version (make-version home)))
                (note-version-value version value)
                (setf *current-versions* (with-versions (list home) (list version) *current-versions*))
                (make-set-node version value)))
             (t (make-set-node home value)))))
    ((:closure) (convert-function (closure-node/fn node)) node)
    ((:bind :mvbind) (convert-binding node))
    ((:if) (convert-if node))
    ((:block) (convert-block node))
    ((:tagbody) (convert-tagbody node))
    ((:return)
     (let ((value (convert-versions (return-node/value node))) (target (assoc (return-node/blk node) *version-targets*)))
       (unless (or (return-node/id node) (eq *current-versions* :dead))
         (setf value (pass-versions value (second target) (third target)) (fourth target) t))
       (setf *current-versions* :dead)
       (make-return-node (return-node/blk node) value)))
    ((:go)
     (let* ((target (and (null (go-node/id node)) (assoc (go-node/tag node) *version-targets*)))
            (pass (pass-versions +nil-node+ (second target) (third target))) (go (make-go-node (go-node/tag node))))
       (setf *current-versions* :dead)
       (if (pass-node? pass) (make-seq-node (list pass go)) go)))
    ((:throw) (prog1 (map-node #'convert-versions node) (setf *current-versions* :dead)))
    ((:catch)
     ;; a THROW may get here though the body does not
     (let* ((tag (convert-versions (catch-node/tag node))) (before *current-versions*) (body (convert-versions (catch-node/body node))))
       (setf *current-versions* before)
       (make-catch-node tag body)))
    ((:uwp)
     (let* ((before *current-versions*) (protected (convert-versions (uwp-node/protected node))) (after *current-versions*))
       (setf *current-versions* before)
       (let ((cleanup (convert-versions (uwp-node/cleanup node))))
         (unless (eq *current-versions* :dead) (setf *current-versions* after))
         (make-uwp-node protected cleanup))))
    (t (map-node #'convert-versions node))))

(defun convert-function (fn)
  "Give the variables of the analyzed FN versions, and those of the functions it makes closures of."
  (let ((*homes* (find-homes fn)) (*current-versions* '()) (*visible-variables* '()) (*version-targets* '()))
    (setf (fn/body fn) (convert-versions (fn/body fn)))))

;;; ------------------------------------------------------------------------------------------
;;; Versions that nothing reads

(defun remove-unread-versions (fn)
  "Remove the parameters of versions that no code of the converted FN reads, other than to pass them on, and the assignments
of such versions whose values have no effect."
  (let ((read (make-hash-table :test #'eq)) (pending '()))
    (labels ((note (var)
               (unless (gethash var read) (setf (gethash var read) t) (push var pending)))
             (walk (node)
               (case (node/kind node)
                 ((:ref) (note (ref-node/var node)))
                 ((:pass) (walk (pass-node/form node)))
                 ((:closure) (walk (fn/body (closure-node/fn node))))
                 (t (map-children #'walk node))))
             (prune (node)
               (case (node/kind node)
                 ((:set)
                  (let ((var (set-node/var node)) (value (prune (set-node/value node))))
                    (cond ((or (null (var/home var)) (gethash var read) (and (var/check var) (not (var/trusted var)))
                               ;; without its SET, a computation that stays could not be in a run (D234)
                               (not (pure-node? value)))
                           (make-set-node var value))
                          (t (optimizer-changed) value))))
                 ((:pass)
                  (let ((parameters '()) (arguments '()) (form (prune (pass-node/form node))))
                    (mapc (lambda (parameter argument)
                            (when (gethash parameter read) (push parameter parameters) (push argument arguments)))
                          (pass-node/parameters node) (pass-node/arguments node))
                    (if parameters (make-pass-node form (nreverse parameters) (nreverse arguments)) form)))
                 ((:closure) (let ((fn (closure-node/fn node))) (setf (fn/body fn) (prune (fn/body fn))) node))
                 (t (map-node #'prune node)))))
      (walk (fn/body fn))
      (do () ((null pending)) (mapc #'note (gethash (pop pending) *passed-versions*)))
      (setf (fn/body fn) (prune (fn/body fn))))))

;;; ------------------------------------------------------------------------------------------
;;; Undoing it, and the phase

(defun without-versions (node)
  "NODE with each version replaced by its home, and with the types and exit identities NODE has."
  (let ((new (resolve-node node)))
    (unless (or (eq new node) (immutable-leaf? node) (pass-node? node))
      (setf (node/type new) (node/type node))
      (case (node/kind node)
        ((:return) (setf (return-node/id new) (return-node/id node)))
        ((:go) (setf (go-node/id new) (go-node/id node)))))
    (same-source node new)))

(defun home-of (version)
  "The home of VERSION, which gets VERSION's values, or VERSION if it is no version."
  (cond ((var/home version) (share-place version (var/home version)) (var/home version))
        (t version)))

(defun statements (node)
  "A list of NODE, a statement whose value nobody wants, without what only gave that value; empty if nothing is left."
  (cond ((and (seq-node? node) (null (node/source node)) (pure-node? (first (last (seq-node/nodes node)))))
         (let ((nodes (butlast (seq-node/nodes node))))
           (statements (if (rest nodes) (make-seq-node nodes) (first nodes)))))
        ((pure-node? node) '())
        (t (list node))))

(defun resolve-node (node)
  "WITHOUT-VERSIONS but for what the analyses left in NODE."
  (case (node/kind node)
    ((:ref)
     (if (var/home (ref-node/var node))
         (let ((new (make-ref-node (var/home (ref-node/var node))))) (setf (node/type new) (node/type node)) new)
         node))
    ((:set) (make-set-node (home-of (set-node/var node)) (without-versions (set-node/value node))))
    ((:pass)
     (mapc #'home-of (pass-node/parameters node))
     (without-versions (pass-node/form node)))
    ((:seq)
     ;; what was only a :PASS is gone
     (let* ((nodes (mapcar #'without-versions (seq-node/nodes node)))
            (kept (append (remove-if #'const-node? (butlast nodes)) (last nodes))))
       (if (rest kept) (make-seq-node kept) (first kept))))
    ((:tagbody)
     (make-tagbody-node (tagbody-node/tb node)
                        (mapcan (lambda (item)
                                  (if (tag? item) (list item) (statements (without-versions item))))
                                (tagbody-node/items node))))
    ((:closure) (let ((fn (closure-node/fn node))) (setf (fn/body fn) (without-versions (fn/body fn))) node))
    (t (map-node #'without-versions node))))

(defun resolve-versions (root)
  "Replace the versions in ROOT and the functions lifted out of it by their homes. What was analyzed stays so."
  (map-unit-functions (lambda (fn) (setf (fn/body fn) (without-versions (fn/body fn)))) root))

(defun optimize-versions (root)
  "The phase, on ROOT, a unit's optimized toplevel function: convert it to versions, and if that made anything known, undo it,
optimize again and start over. ROOT is left with versions, and analyzed."
  (dotimes (round 4)
    (let ((*optimizer-changed* nil) (*passed-versions* (make-hash-table :test #'eq)) (*version-values* (make-hash-table :test #'eq)))
      (convert-function root)
      (remove-unread-versions root)
      (reanalyze root)
      (when (or (not *optimizer-changed*) (= round 3)) (return root)))
    (resolve-versions root)
    (reanalyze root)
    (optimize-function root)))
