;;; -*- mode: lisp; -*-

(in-package "DJOS-CLC")

;;; CLC extents (D235): which closures and value cells may live in the frame of the function that makes them.  It
;;; runs on a unit's toplevel function and the functions lifted out of it, after lifting, and changes no tree.
;;;
;;; Extents.  A variable is :LOCAL if a frame slot holds its value: nothing closes over it, or it is never assigned and
;;; closures copy it.  Otherwise it has a value cell.  A cell, like a closure, is :DYNAMIC if it is never used after the
;;; frame that makes it has gone, and is then made in that frame; else it is :HEAP.
;;;
;;; Reaches.  Where a value goes is one of three:
;;;   +STAYS+    only to code that runs while the frame that evaluates the expression exists;
;;;   +LEAVES+   into a tail call.  The call takes the place of the frame, so what this frame holds is lost; but what was
;;;              made in the frame of a caller is not, since that called with a frame that waits;
;;;   +ESCAPES+  anywhere: returned, stored, or given to a function of which nothing is known.
;;; The function called in tail position is as lost as the arguments, for it reads what it closes over from its closure.
;;;
;;; An argument that is not in tail position is not thereby safe: a function may keep what it is given.  It stays
;;; only if the callee is a function of this unit whose own body lets the parameter stay, or one of
;;; *DOWNWARD-FUNCTIONS*, which programs may not redefine (CLHS 11.1.2.1.2).
;;;
;;; All is assumed to stay, and the functions are walked until no reach grows: functions that call each other
;;; and closures that hold each other are settled together.
;;;
;;; Lifetime.  An object in a frame is made anew in the same words when its expression is evaluated again, so the one before
;;; must be out of use by then.  It is: a value that stays is held only by temporaries and by variables bound inside the
;;; expression that receives it (an assignment, other than those of LABELS, lets its value escape), and to evaluate an
;;; expression again in one frame, control must leave all that by a GO, or by a tail call of the function itself.  The latter
;;; may pass on what was made before its :LOOP-HEAD, which it does not make again.

(defvar *frame-allocation* t "Whether an optimized unit makes closures and value cells in frames where it can.")

(defconstant +stays+ 0 "The reach of a value used only while the frame exists.")
(defconstant +leaves+ 1 "The reach of a value passed to a tail call.")
(defconstant +escapes+ 2 "The reach of a value that may be kept.")

(defparameter *downward-functions*
  '((mapcar 0) (mapc 0) (mapcan 0) (maplist 0) (mapl 0) (mapcon 0) (map 1) (map-into 1) (maphash 0) (apply 0)
    (every 0) (some 0) (notany 0) (notevery 0)
    (find-if 0 :keys 2) (find-if-not 0 :keys 2) (position-if 0 :keys 2) (position-if-not 0 :keys 2)
    (count-if 0 :keys 2) (count-if-not 0 :keys 2) (member-if 0 :keys 2) (member-if-not 0 :keys 2)
    (assoc-if 0 :keys 2) (assoc-if-not 0 :keys 2) (rassoc-if 0 :keys 2) (rassoc-if-not 0 :keys 2)
    (remove-if 0 :keys 2) (remove-if-not 0 :keys 2) (delete-if 0 :keys 2) (delete-if-not 0 :keys 2)
    (substitute-if 1 :keys 3) (substitute-if-not 1 :keys 3) (nsubstitute-if 1 :keys 3) (nsubstitute-if-not 1 :keys 3)
    (reduce 0 :keys 2) (sort 1 :keys 2) (stable-sort 1 :keys 2) (merge 3 :keys 4)
    (find nil :keys 2) (position nil :keys 2) (count nil :keys 2) (member nil :keys 2) (assoc nil :keys 2) (rassoc nil :keys 2)
    (remove nil :keys 2) (delete nil :keys 2) (substitute nil :keys 3) (nsubstitute nil :keys 3)
    (remove-duplicates nil :keys 1) (delete-duplicates nil :keys 1) (adjoin nil :keys 2) (union nil :keys 2)
    (intersection nil :keys 2) (set-difference nil :keys 2) (set-exclusive-or nil :keys 2) (subsetp nil :keys 2))
  "Standard functions that call a function they are given and do not keep it: the name, the index of that argument, and of
the first keyword, whose :KEY, :TEST and :TEST-NOT are such arguments too.")

(defvar *extent-fn* nil "The function whose body is being walked.")
(defvar *extents-changed* nil "True when a reach grew in this round.")
(defvar *known-callees* nil "Variable -> the only function it is ever bound to.")
(defvar *block-reaches* '() "(blk . reach of its values), for the blocks around the node.")
(defvar *bound-around* '() "The variables bound around the node in its function.")
(defvar *lasting-variables* '()
  "The variables whose values a tail call of the function itself may pass on: parameters, and those bound before its loop.")

;;; ------------------------------------------------------------------------------------------
;;; What is known

(defun note-reach (var reach)
  "A value of VAR gets as far as REACH."
  (when (> reach (var/reach var))
    (setf (var/reach var) reach *extents-changed* t)))

(defun move-cell-to-heap (var)
  "The value cell of VAR, if it has one, outlives the frame, and so does what is in it."
  (when (eq (var/extent var) :dynamic)
    (setf (var/extent var) :heap *extents-changed* t)))

(defun held-reach (var)
  "How far a value gets that VAR is bound to."
  (if (or (var/special var) (var/check var) (eq (var/extent var) :heap)) +escapes+ (var/reach var)))

(defun note-argument (fn mask reach)
  "The arguments of FN whose bits are in MASK get as far as REACH in its body."
  (flet ((grown (old) (unless (= old (logior old mask)) (setf *extents-changed* t)) (logior old mask)))
    (cond ((= reach +escapes+) (setf (fn/escaping fn) (grown (fn/escaping fn))))
          ((= reach +leaves+) (setf (fn/leaving fn) (grown (fn/leaving fn)))))))

(defun argument-reach (fn index node tail)
  "How far the value of NODE gets as argument INDEX of the known function FN, called in tail position if TAIL."
  (cond ((logbitp index (fn/escaping fn)) +escapes+)
        ((not tail) +stays+)
        ;; the frame goes on: only what the parameter does counts
        ((and (eq fn *extent-fn*) (ref-node? node) (member (ref-node/var node) *lasting-variables*))
         (if (logbitp index (fn/leaving fn)) +leaves+ +stays+))
        (t +leaves+)))

(defun downward-argument? (name index args)
  "Does the standard function NAME, called with ARGS, use argument INDEX only as a function to call before it returns?"
  (let ((entry (assoc name *downward-functions*)))
    (when entry
      (destructuring-bind (position &key keys) (rest entry)
        (or (eql index position)
            (and keys (> index keys) (oddp (- index keys))
                 (let ((key (nth (1- index) args)))
                   (and (const-node? key) (member (const-node/value key) '(:key :test :test-not)) t))))))))

(defun given-parameter (fn index)
  "The parameter of the lifted function FN that receives a value cell as argument INDEX."
  (labels ((search-bindings (node)
             (case (node/kind node)
               (:bind (or (find index (bind-node/vars node) :key #'var/parameter) (search-bindings (bind-node/body node))))
               (:loop-head (search-bindings (loop-head-node/body node)))
               (t (error "CLC extents: ~S has no parameter for the cell it is given" (fn/name fn))))))
    (search-bindings (fn/body fn))))

(defun assume-bounded (node)
  "Give what NODE binds and makes the smallest extents, and enter the functions bound to variables in *KNOWN-CALLEES*."
  (flet ((enter (var closure)
           (unless (or (var/special var) (var/shared var)) (setf (gethash var *known-callees*) (closure-node/fn closure)))))
    (dolist (var (node-variables node))
      (setf (var/reach var) +stays+
            (var/extent var) (cond ((var/special var) nil) ((var-boxed? var) :dynamic) (t :local))))
    (case (node/kind node)
      ((:bind)
       (mapc (lambda (var init) (when (closure-node? init) (enter var init))) (bind-node/vars node) (bind-node/inits node))
       (dolist (entry (labels-functions node)) (enter (car entry) (cdr entry))))
      ((:set)
       (let ((var (set-node/var node)) (value (set-node/value node)))
         (unless (and (closure-node? value) (eq (closure-node/fn value) (gethash var *known-callees*)))
           (remhash var *known-callees*))))
      ((:closure)
       (let ((fn (closure-node/fn node)))
         (setf (fn/extent fn) :dynamic (fn/escaping fn) 0 (fn/leaving fn) 0)
         (assume-bounded (fn/body fn))))))
  (map-children #'assume-bounded node))

;;; ------------------------------------------------------------------------------------------
;;; The walk

(defun flow-all (nodes reach)
  "The values of NODES, none in tail position, get as far as REACH."
  (dolist (node nodes) (flow node reach nil)))

(defun flow-arguments (fn args tail)
  "ARGS are given to the known function FN, in tail position if TAIL."
  (let ((index -1))
    (dolist (arg args)
      (incf index)
      (if (value-cell-node? arg)
          (let ((var (value-cell-node/var arg)) (parameter (given-parameter fn index)))
            ;; one the function was given itself is in the frame of a caller
            (when (and tail (eq (var/owner var) *extent-fn*) (not (eq (var/shared var) :given))) (move-cell-to-heap var))
            ;; code that assigns the parameter must know whether the cell has a card, so all it is given are alike
            (when (eq (var/extent var) :heap) (move-cell-to-heap parameter))
            (when (eq (var/extent parameter) :heap) (move-cell-to-heap var))
            (when (= (var/reach parameter) +escapes+) (note-reach var +escapes+)))
          (flow arg (argument-reach fn index arg tail) nil)))))

(defun flow-closure (fn reach)
  "A closure of FN gets as far as REACH, and all it closes over with it."
  (when (and (> reach +stays+) (eq (fn/extent fn) :dynamic))
    (setf (fn/extent fn) :heap *extents-changed* t))
  (when (eq (fn/extent fn) :heap)
    (dolist (var (fn/free fn))
      (move-cell-to-heap var)
      (note-reach var +escapes+)))
  (flow-function fn))

(defun flow-function (fn)
  "Walk the body of FN, whose values any caller may receive."
  (let ((*extent-fn* fn) (*block-reaches* '()) (*bound-around* '()) (*lasting-variables* '()))
    (flow (fn/body fn) +escapes+ t)))

(defun flow-primitive (name args tail reach)
  "The primitive NAME is given ARGS, and its value gets as far as REACH."
  (case name
    ((eq null not functionp) (flow-all args +stays+))
    ((djos-system::%apply)
     (flow (first args) (if tail +leaves+ +stays+) nil)
     (flow-all (rest args) +escapes+))
    ((djos-system::%arg djos-system::%rest-list)
     ;; a list holds its elements in the heap, wherever it goes itself
     (let ((index (cond ((null args) 0) ((const-node? (first args)) (const-node/value (first args))))))
       (cond ((null index) (note-argument *extent-fn* -1 +escapes+))
             ((eq name 'djos-system::%arg) (note-argument *extent-fn* (ash 1 index) reach))
             (t (note-argument *extent-fn* (ash -1 index) +escapes+))))
     (flow-all args +escapes+))
    (t (flow-all args +escapes+))))

(defun flow-binding (node reach tail)
  "FLOW for the BIND NODE."
  (let* ((vars (bind-node/vars node)) (body (bind-node/body node)) (functions (labels-functions node))
         (parameters (mapcan (lambda (var init) (and (argument-index init) (list var))) vars (bind-node/inits node)))
         (tail (and tail (notany #'var/special vars))))
    (mapc (lambda (var init) (flow init (held-reach var) nil)) vars (bind-node/inits node))
    (let ((*bound-around* (append vars *bound-around*))
          (*lasting-variables* (append parameters *lasting-variables*)))
      ;; the assignments of a LABELS are bindings
      (dolist (entry functions) (flow-closure (closure-node/fn (cdr entry)) (held-reach (car entry))))
      (if functions
          (flow-sequence (nthcdr (length functions) (seq-node/nodes body)) reach tail)
          (flow body reach tail)))))

(defun flow-sequence (nodes reach tail)
  "FLOW for NODES in order; the value of the last gets as far as REACH."
  (flow-all (butlast nodes) +stays+)
  (flow (car (last nodes)) reach tail))

(defun flow (node reach tail)
  "The value of NODE gets as far as REACH; TAIL is true where the code generator makes a call a tail call."
  (case (node/kind node)
    ((:ref)
     (let ((var (ref-node/var node)))
       ;; a tail call of this function does not end the frame of another, where the variable is bound
       (when (or (= reach +escapes+) (eq (var/owner var) *extent-fn*)) (note-reach var reach))))
    ((:closure) (flow-closure (closure-node/fn node) reach))
    ((:bind) (flow-binding node reach tail))
    ((:mvbind)
     (flow (mvbind-node/form node) +escapes+ nil)
     (flow (mvbind-node/body node) reach (and tail (notany #'var/special (mvbind-node/vars node)))))
    ((:if)
     (flow (if-node/test node) +stays+ nil)
     (flow (if-node/then node) reach tail)
     (flow (if-node/else node) reach tail))
    ((:seq) (flow-sequence (seq-node/nodes node) reach tail))
    ((:loop-head)
     (let ((*lasting-variables* (append *bound-around* *lasting-variables*)))
       (flow (loop-head-node/body node) reach tail)))
    ((:pass)
     (flow (pass-node/form node) reach tail)
     (mapc (lambda (parameter argument) (flow argument (held-reach parameter) nil)) (pass-node/parameters node) (pass-node/arguments node)))
    ((:checked) (flow (checked-node/value node) +escapes+ tail))
    ((:block)
     (let ((*block-reaches* (acons (block-node/blk node) reach *block-reaches*)))
       (flow (block-node/body node) reach (and tail (not (blk/nonlocal (block-node/blk node)))))))
    ((:return)
     (flow (return-node/value node)
           (if (return-node/id node) +escapes+ (cdr (assoc (return-node/blk node) *block-reaches*)))
           nil))
    ((:tagbody) (dolist (item (tagbody-node/items node)) (when (node? item) (flow item +stays+ nil))))
    ((:call)
     (let* ((callee (call-node/callee node)) (args (call-node/args node))
            (fn (cond ((closure-node? callee) (closure-node/fn callee))
                      ((ref-node? callee) (gethash (ref-node/var callee) *known-callees*)))))
       (flow callee (if tail +leaves+ +stays+) nil)
       (if (and fn (accepts-count? fn (length args)))
           (flow-arguments fn args tail)
           (flow-all args +escapes+))))
    ((:kcall) (flow-arguments (kcall-node/fn node) (kcall-node/args node) tail))
    ((:gcall)
     (let ((args (gcall-node/args node)) (index -1))
       (dolist (arg args)
         (flow arg
               (cond ((not (downward-argument? (gcall-node/name node) (incf index) args)) +escapes+) (tail +leaves+) (t +stays+))
               nil))))
    ((:prim) (flow-primitive (prim-node/name node) (prim-node/args node) tail reach))
    ((:mvcall)
     (flow (mvcall-node/callee node) (if tail +leaves+ +stays+) nil)
     (flow-all (mvcall-node/args node) +escapes+))
    (t (map-children (lambda (child) (flow child +escapes+ nil)) node))))

(defun find-extents (root)
  "The phase, on ROOT, a unit's toplevel function after lifting."
  (let ((*known-callees* (make-hash-table :test #'eq)))
    (map-unit-functions (lambda (fn)
                          (setf (fn/escaping fn) 0 (fn/leaving fn) 0)
                          (assume-bounded (fn/body fn)))
                        root)
    (do ((*extents-changed* t)) ((not *extents-changed*))
      (setf *extents-changed* nil)
      (map-unit-functions #'flow-function root)))
  root)
