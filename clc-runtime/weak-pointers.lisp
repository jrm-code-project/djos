;;; -*- mode: lisp; -*-
;;; Weak cells and deferred finalization. The collector only updates cells;
;;; callbacks run in an ordinary Lisp thread after the world has restarted.

(in-package "DJOS-SYSTEM")

(defun make-weak-pointer (object)
  "Allocate an immutable weak reference no older than OBJECT. The collector
owns the second slot: zero until the reference breaks, then fixnum one."
  (let ((cell (%make-object #.(djos-constants:widetag :weak-pointer) 2)))
    (setf (%object-ref cell 0) object)
    cell))

(defun weak-pointer? (object)
  "Recognize a weak cell, including a broken one."
  (widetag-is object #.(djos-constants:widetag :weak-pointer)))

(defun weak-pointer-value (cell)
  "Return the referent and T, or NIL and NIL after collection. Load the
referent first so it becomes a strong root before checking the flag."
  (unless (weak-pointer? cell) (error "Not a weak pointer: ~S" cell))
  (let ((value (%object-ref cell 0)))
    (if (zerop (%object-ref cell 1)) (values value t) (values nil nil))))

(defvar *identities* (make-hash-table :test 'eql)
  "Current EQ hash to weak cell and printer number. Keys are integers, not GC roots.")
(defvar *identity-stamp* -1
  "The last number given to an object for printing it unreadably.")
(defvar *identity-lock* (make-mutex :name "Printer identities")
  "Held while objects are given such numbers.")

(defun weak-object-identity (object)
  "Keep display numbers stable for live objects. Reindex moved referents and discard
broken cells on the first lookup after GC. Retry if allocation itself moved the keys."
  (call-with-masked-mutex *identity-lock*
    (lambda ()
      (let retry ()
        (let ((stamp (gc-count)))
          (unless (= stamp *identity-stamp*)
            (let ((fresh (make-hash-table :test 'eql)))
              (maphash (lambda (key bucket)
                         (declare (ignore key))
                         (dolist (entry bucket)
                           (multiple-value-bind (value live) (weak-pointer-value (car entry))
                             (when live (push entry (gethash (eq-hash value) fresh))))))
                       *identities*)
              (setq *identities* fresh *identity-stamp* stamp)))
          (let* ((key (eq-hash object))
                 (entry (find object (gethash key *identities*) :key (lambda (pair) (weak-pointer-value (car pair)))
                              :test #'eq)))
            (cond ((/= stamp (gc-count)) (retry))
                  (entry (cdr entry))
                  (t (let ((id (incf *identity-counter* 16)))
                       (push (cons (make-weak-pointer object) id) (gethash key *identities*))
                       id)))))))))

(defvar *finalizers* nil "Pairs of weak cells and strongly held callbacks.")
(defvar *finalizer-lock* (make-mutex :name "Finalizers")
  "Held while the finalizers change.")
(defvar *finalizer-thread* nil
  "The thread that runs finalizers, or NIL before there is one.")

(defun take-finalizers ()
  "Detach broken registrations under the mutex. Test only the flag: loading
live referents here could keep them on the worker's stack across collections."
  (call-with-masked-mutex
   *finalizer-lock*
   (lambda ()
     (let next ((rest *finalizers*) (previous nil) (ready nil))
       (cond ((null rest) ready)
             ((zerop (%object-ref (caar rest) 1)) (next (cdr rest) rest ready))
             (t (let ((tail (cdr rest)))
                  (if previous (setf (cdr previous) tail) (setq *finalizers* tail))
                  (setf (cdr rest) ready)
                  (next tail previous rest))))))))

(defun run-finalizers ()
  "Wait on the low word of the tagged GC count. Sampling before the scan
prevents a collection during the scan or a callback from being missed."
  (let ((word (+ (static-space-base)
                 #.(+ (djos-constants:static-offset :gc-state) djos-constants:+gc-count-offset+))))
    (let next ()
      (let ((seen (%mem-ref32 word)))
        (dolist (entry (take-finalizers))
          (handler-case (funcall (cdr entry))
            (serious-condition (condition) (report-failure "a finalizer" condition))))
        (%wait-word word seen 0))
      (next))))

(defun ensure-finalizer-thread ()
  "Start the worker once, serialized by the registry mutex or during image startup."
  (unless (and *finalizer-thread* (thread-alive? *finalizer-thread*))
    (setq *finalizer-thread* (make-thread #'run-finalizers :name "Finalizers"))))

(defun finalize (object function)
  "Register a zero-argument callback and return OBJECT. FUNCTION must not
keep OBJECT reachable, even indirectly."
  (unless (or (functionp function) (and (symbolp function) (fboundp function)))
    (error "Not a finalizer function: ~S" function))
  (let ((entry (cons (make-weak-pointer object) function)))
    (call-with-masked-mutex *finalizer-lock*
                     (lambda ()
                       (ensure-finalizer-thread)
                       (push entry *finalizers*))))
  object)

(defun cancel-finalization (object)
  "Remove every registration whose still-live referent is EQ to OBJECT."
  (call-with-masked-mutex
   *finalizer-lock*
   (lambda ()
     (setq *finalizers*
           (delete-if (lambda (entry)
                        (multiple-value-bind (value live) (weak-pointer-value (car entry))
                          (and live (eq value object))))
                      *finalizers*))))
  nil)

(defun restart-finalizers ()
  "Restore registrations with a fresh mutex and worker, never a saved thread block."
  (setq *finalizer-lock* (make-mutex :name "Finalizers") *finalizer-thread* nil)
  (when *finalizers* (ensure-finalizer-thread)))

(push 'restart-finalizers *init-hooks*)
