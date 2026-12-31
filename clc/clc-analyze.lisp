;;; -*- mode: lisp; -*-
;;; CLC analysis: fills the IR's analysis fields (clc-ir.lisp) from the trees conversion made.
;;;
;;; One walk over a root function's body and, in place, the bodies of the closures it makes, in
;;; evaluation order:
;;;   - a variable referenced (REF, SET) from a function other than its owner is captured, and goes
;;;     on the free list of each function between the reference and the owner (in the order of first
;;;     references, which is the order of the closure's slots);
;;;   - a variable that is the target of a SET is assigned (captured and assigned means boxed);
;;;   - a RETURN or GO is non-local when it leaves its function, or when it crosses a dynamic-state
;;;     boundary of its own function (the body of a BIND or MVBIND of a special variable, of a CATCH
;;;     or a PROGV, or either arm of an UNWIND-PROTECT), which the code generator cannot
;;;     undo with a jump: its block or tagbody is then non-local, gets an identity variable, and the
;;;     exit refers to it (its ID).

(in-package "DJOS-CLC")

(defvar *analysis-fn* nil "The function whose body the analysis is walking.")
(defvar *dynamic-level* 0 "The number of dynamic-state boundaries around the node being analyzed.")
(defvar *exit-levels* '() "(blk-or-tb . dynamic level at its entry), for the exits in scope.")

(defun analyze-function (fn)
  "Analyzes the root function FN (a unit's toplevel function, a raw function, a constant builder)
and the functions it makes closures of.  Returns FN."
  (let ((*analysis-fn* fn) (*dynamic-level* 0) (*exit-levels* '()))
    (analyze (fn/body fn))
    fn))

(defun note-reference (var)
  "VAR is referenced from the function being analyzed: each function between it and VAR's owner
closes over VAR."
  (do ((f *analysis-fn* (fn/parent f)))
      ((eq f (var/owner var)))
    (unless f
      (error "CLC analysis: ~S is referenced outside the function that binds it." (var/name var)))
    (setf (var/captured var) t)
    (unless (member var (fn/free f))
      (setf (fn/free f) (append (fn/free f) (list var))))))

(defun analyze-dynamic (node)
  "Analyze NODE one dynamic level deeper so exits that cross this boundary use the unwinder."
  (let ((*dynamic-level* (1+ *dynamic-level*)))
    (analyze node)))

(defun exit-identity (thing)
  "THING (a blk or tb) is exited non-locally from the function being analyzed: the REF node of its
identity variable."
  (let ((var (exit-scope/idvar thing)))
    (unless var
      ;; MAKE-SYMBOL, not GENSYM: the analysis must not change the names later gensyms get
      (setf var (make-var (make-symbol "EXIT") nil (exit-scope/owner thing))
            (exit-scope/idvar thing) var
            (exit-scope/nonlocal thing) t))
    (note-reference var)
    (make-ref-node var)))

(defun nonlocal-exit? (thing)
  "Test whether reaching the enclosing block or tagbody THING crosses a function or dynamic-state
boundary and therefore needs unwinding."
  (let ((owner (exit-scope/owner thing))
        (level (cdr (or (assoc thing *exit-levels*)
                        (error "CLC analysis: an exit from outside its BLOCK or TAGBODY.")))))
    (or (not (eq owner *analysis-fn*)) (> *dynamic-level* level))))

(defun analyze (node)
  "Walk NODE in the current function, marking captured and assigned variables and annotating
exits that require a dynamic identity."
  (case (node/kind node)
    ((:ref) (note-reference (ref-node/var node)))
    ((:value-cell) (note-reference (value-cell-node/var node)))
    ((:set)
     (let ((var (set-node/var node)))
       (note-reference var)
       ;; a version never is, but the slot it shares with its home is
       (setf (var/assigned (or (var/home var) var)) t))
     (analyze (set-node/value node)))
    ((:pass)
     (dolist (var (pass-node/parameters node)) (setf (var/assigned (var/home var)) t))
     (map-children #'analyze node))
    ((:bind)
     (dolist (init (bind-node/inits node)) (analyze init))
     (if (some #'var/special (bind-node/vars node))
         (analyze-dynamic (bind-node/body node))
         (analyze (bind-node/body node))))
    ((:mvbind)
     (analyze (mvbind-node/form node))
     (if (some #'var/special (mvbind-node/vars node))
         (analyze-dynamic (mvbind-node/body node))
         (analyze (mvbind-node/body node))))
    ((:closure)
     (let ((*analysis-fn* (closure-node/fn node)))
       (analyze (fn/body *analysis-fn*))))
    ((:block)
     (let ((*exit-levels* (acons (block-node/blk node) *dynamic-level* *exit-levels*)))
       (analyze (block-node/body node))))
    ((:return)
     (let ((blk (return-node/blk node)))
       (when (nonlocal-exit? blk)
         (setf (return-node/id node) (exit-identity blk))))
     (analyze (return-node/value node)))
    ((:tagbody)
     (let ((*exit-levels* (acons (tagbody-node/tb node) *dynamic-level* *exit-levels*)))
       (dolist (item (tagbody-node/items node))
         (when (node? item) (analyze item)))))
    ((:go)
     (let ((tb (tag/tb (go-node/tag node))))
       (when (nonlocal-exit? tb)
         (setf (go-node/id node) (exit-identity tb)))))
    ((:catch)
     (analyze (catch-node/tag node))
     (analyze-dynamic (catch-node/body node)))
    ((:uwp)
     (analyze-dynamic (uwp-node/protected node))
     (analyze-dynamic (uwp-node/cleanup node)))
    ((:progv)
     (analyze (progv-node/symbols node))
     (analyze (progv-node/vals node))
     (analyze-dynamic (progv-node/body node)))
    (t (map-children #'analyze node))))
