;;; -*- mode: lisp; -*-
;;; The condition system (CLHS 9).  Conditions are structures under CONDITION; a condition type's
;;; layout carries its MAKE-CONDITION constructor (slot 7) and report function (in slot 6).

(in-package "DJOS-SYSTEM")

(defvar *handler-clusters* nil)
(defvar *restart-clusters* nil)
(defvar *debugger-hook* nil)
(defvar *break-on-signals* nil)

(defun %set-condition-info (name constructor report)
  (let ((layout (%find-layout name)))
    (%svset layout 7 constructor)
    (%set-layout-extra layout :report report)
    name))

(defun make-condition (type &rest initargs)
  ;; a class stands for its name
  (when (and type (not (symbolp type)) (not (consp type)) (fboundp '%class-name)) (setq type (%class-name type)))
  (let* ((layout (%find-layout type nil))
         (constructor (and layout (svref layout 7))))
    (if constructor
        (apply constructor initargs)
        (error 'simple-type-error :datum type :expected-type 'condition
               :format-control "~S is not a condition type." :format-arguments (list type)))))

(defun %condition-report-function (condition)
  (%layout-report-function (%object-ref condition 0)))

(defun %layout-direct-parents (layout)
  ;; the primary parent (in the inherits chain), then the other parents of a condition type
  (let ((depth (svref layout 2)))
    (append (and (> depth 0) (list (svref (svref layout 1) (- depth 1))))
            (mapcar #'%find-layout (cdr (assoc :parents (svref layout 6)))))))

(defun %layout-precedence (layout)
  ;; depth first over the direct parents in order, each type kept at its last occurrence: the
  ;; class precedence list for condition hierarchies
  (let ((walk '()))
    (labels ((visit (l) (push l walk) (dolist (p (%layout-direct-parents l)) (visit p))))
      (visit layout))
    (let ((result '()))
      (dolist (l walk result)               ; WALK is reversed: keep each layout's first occurrence here
        (unless (member l result :test #'eq) (push l result))))))

(defun %layout-report-function (layout)
  ;; the report of the most specific type that has one
  (dolist (l (%layout-precedence layout) nil)
    (let ((report (cdr (assoc :report (svref l 6)))))
      (when report (return report)))))

(defun %report-condition (condition stream)
  (let ((report (%condition-report-function condition)))
    (cond ((stringp report) (write-string report stream))
          (report (funcall report condition stream))
          (t (format stream "Condition of type ~S" (type-of condition))))))

(defun %coerce-to-condition (datum arguments default-type)
  (cond ((typep datum 'condition)
         ;; a condition object takes no further arguments (CLHS 9.1.2.1)
         (when arguments
           (error 'simple-type-error :datum arguments :expected-type 'null
                  :format-control "Arguments ~S given with the condition ~S." :format-arguments (list arguments datum)))
         datum)
        ((symbolp datum) (apply #'make-condition datum arguments))
        ((or (stringp datum) (functionp datum))
         (make-condition default-type :format-control datum :format-arguments arguments))
        (t (error 'simple-type-error :datum datum :expected-type '(or condition symbol string function)
                  :format-control "~S is not a condition designator." :format-arguments (list datum)))))

(defun signal (datum &rest arguments)
  (let ((condition (%coerce-to-condition datum arguments 'simple-condition)))
    (when (and *break-on-signals* (typep condition *break-on-signals*))
      (invoke-debugger condition))
    (let ((clusters *handler-clusters*))
      (do () ((null clusters) nil)
        (let ((cluster (car clusters)))
          (setq clusters (cdr clusters))
          (let ((*handler-clusters* clusters))
            (dolist (handler cluster)
              (when (typep condition (car handler))
                (funcall (cdr handler) condition)))))))))

(defun error (datum &rest arguments)
  (let ((condition (%coerce-to-condition datum arguments 'simple-error)))
    (signal condition)
    (invoke-debugger condition)))

(defun cerror (continue-format-control datum &rest arguments)
  (with-simple-restart (continue "~?" continue-format-control arguments)
    (apply #'error datum arguments))
  nil)

(defun warn (datum &rest arguments)
  (let ((condition (%coerce-to-condition datum arguments 'simple-warning)))
    (unless (typep condition 'warning) (error 'type-error :datum condition :expected-type 'warning))
    (restart-case (progn (signal condition)
                         (format *error-output* "~&WARNING: ~A~%" condition))
      (muffle-warning () nil))
    nil))

(defvar %*debugger-interactive* nil
  "True where an unhandled condition enters the interactive debugger (debug.lisp, D81): the
listener binds it.  Elsewhere the condition is reported and the thread unwinds to its toplevel.")

(defun invoke-debugger (condition)
  (when *debugger-hook*
    (let ((hook *debugger-hook*) (*debugger-hook* nil))
      (funcall hook condition hook)))
  ;; the debugger returns only when its input ends
  (when (and %*debugger-interactive* (fboundp '%debugger))
    (funcall '%debugger condition))
  (%unhandled-condition condition))

(defvar %*toplevel-catch* nil)

(defvar %*in-unhandled* nil)

(defun %unhandled-condition (condition)
  ;; prints the condition; if that cannot work (early in the load, or a failing printer), falls
  ;; back to the primitive printer instead of recursing
  (if (or %*in-unhandled* (null (%symbol-ref 'format 1)) (eq (%symbol-ref '*error-output* 0) (%unbound-marker)))
      (let ((%*in-unhandled* t))
       (%write-string "Unhandled condition ")
             (%early-print (%structure-name condition))
             (%write-string ": ")
             (%early-print (%condition-early-datum condition))
             (%write-char #\Newline))
      (let ((%*in-unhandled* t))
        (format *error-output* "~&Unhandled ~S: ~A~%" (type-of condition) condition)))
  (if %*toplevel-catch*
      (throw '%toplevel condition)
      (%halt)))

(defun %condition-early-datum (condition)
  ;; the first slot holding a non-NIL symbol, string or fixnum: usually the datum, name or control
  (let ((n (%object-length condition)) (found nil))
    (do ((i 1 (+ i 1))) ((or found (>= i n)) found)
      (let ((x (%object-ref condition i)))
        (when (and x (or (symbolp x) (%fixnump x) (%simple-string-p x))) (setq found x))))))

(defun break (&optional (format-control "Break") &rest arguments)
  ;; in the interactive debugger, with a CONTINUE restart that returns NIL (CLHS BREAK); elsewhere
  ;; a report only
  (if (and %*debugger-interactive* (fboundp '%debugger))
      (with-simple-restart (continue "Return from BREAK.")
        (let ((*debugger-hook* nil))
          (invoke-debugger (make-condition 'simple-condition :format-control format-control
                                                             :format-arguments arguments))))
      (format *error-output* "~&Break: ~?~%" format-control arguments))
  nil)

;;; ---- restarts

(defstruct (restart (:constructor %make-restart (name function report-function interactive-function test-function)))
  name function report-function interactive-function test-function
  (conditions nil))                     ; the conditions WITH-CONDITION-RESTARTS associates it with

(defun %restart-visible-p (restart condition)
  ;; a restart associated with some conditions is visible for those only (CLHS 9.1.4.2.4)
  (and (or (null condition) (null (restart-conditions restart))
           (member condition (restart-conditions restart)))
       (or (null (restart-test-function restart))
           (funcall (restart-test-function restart) condition))))

(defun compute-restarts (&optional condition)
  (let ((result nil))
    (dolist (cluster *restart-clusters*)
      (dolist (restart cluster)
        (when (%restart-visible-p restart condition) (push restart result))))
    (nreverse result)))

(defun find-restart (identifier &optional condition)
  (if (restart-p identifier)
      identifier
      (dolist (cluster *restart-clusters* nil)
        (dolist (restart cluster)
          (when (and (eq (restart-name restart) identifier) (%restart-visible-p restart condition))
            (return-from find-restart restart))))))

(defun invoke-restart (restart &rest arguments)
  (let ((r (find-restart restart)))
    (unless r (error '%simple-control-error :format-control "No restart ~S is active." :format-arguments (list restart)))
    (apply (restart-function r) arguments)))

(defun invoke-restart-interactively (restart)
  (let ((r (find-restart restart)))
    (unless r (error '%simple-control-error :format-control "No restart ~S is active." :format-arguments (list restart)))
    (apply (restart-function r)
           (if (restart-interactive-function r) (funcall (restart-interactive-function r)) nil))))

(defun abort (&optional condition)
  (invoke-restart (find-restart 'abort condition))
  (error '%simple-control-error :format-control "ABORT restart failed to transfer control."))
(defun continue (&optional condition)
  (let ((r (find-restart 'continue condition))) (when r (invoke-restart r))))
(defun muffle-warning (&optional condition)
  (invoke-restart (find-restart 'muffle-warning condition))
  (error '%simple-control-error :format-control "No MUFFLE-WARNING restart."))
(defun store-value (value &optional condition)
  (let ((r (find-restart 'store-value condition))) (when r (invoke-restart r value))))
(defun use-value (value &optional condition)
  (let ((r (find-restart 'use-value condition))) (when r (invoke-restart r value))))

(defun %print-restart (restart stream)
  (let ((report (restart-report-function restart)))
    (cond ((stringp report) (write-string report stream))
          (report (funcall report stream))
          (t (prin1 (restart-name restart) stream)))))

;;; ---- the standard condition types

(define-condition condition () ())
(define-condition warning (condition) ())
(define-condition style-warning (warning) ())
(define-condition serious-condition (condition) ())
(define-condition error (serious-condition) ())
(define-condition simple-condition (condition)
  ((format-control :initarg :format-control :reader simple-condition-format-control :initform nil)
   (format-arguments :initarg :format-arguments :reader simple-condition-format-arguments :initform nil))
  (:report (lambda (c s) (apply #'format s (simple-condition-format-control c) (simple-condition-format-arguments c)))))
(define-condition simple-warning (simple-condition warning) ())
(define-condition simple-error (simple-condition error) ())
(define-condition storage-condition (serious-condition) ())
(define-condition control-stack-exhausted (storage-condition) ()
  ;; D115 (OS.md 4.6): a compiled function was entered below its thread's stack limit
  (:report (lambda (c s)
             (declare (ignore c))
             (write-string "Control stack exhausted (no more space for function call frames): probably unbounded recursion." s))))
(define-condition type-error (error)
  ((datum :initarg :datum :reader type-error-datum)
   (expected-type :initarg :expected-type :reader type-error-expected-type))
  (:report (lambda (c s) (format s "The value ~S is not of type ~S." (type-error-datum c) (type-error-expected-type c)))))
(define-condition simple-type-error (simple-condition type-error) ())
(define-condition program-error (error) ())
(define-condition simple-program-error (simple-condition program-error) ())
(define-condition control-error (error) ())
(define-condition %simple-control-error (simple-condition control-error) ())
(define-condition parse-error (error) ())
(define-condition stream-error (error) ((stream :initarg :stream :reader stream-error-stream)))
(define-condition end-of-file (stream-error) ()
  (:report (lambda (c s) (format s "End of file on ~S." (stream-error-stream c)))))
(define-condition reader-error (parse-error stream-error) ())
(define-condition file-error (error) ((pathname :initarg :pathname :reader file-error-pathname)))
(define-condition package-error (error) ((package :initarg :package :reader package-error-package)))
(define-condition simple-package-error (simple-condition package-error) ())
(define-condition cell-error (error) ((name :initarg :name :reader cell-error-name)))
(define-condition unbound-variable (cell-error) ()
  (:report (lambda (c s) (format s "The variable ~S is unbound." (cell-error-name c)))))
(define-condition undefined-function (cell-error) ()
  (:report (lambda (c s) (format s "The function ~S is undefined." (cell-error-name c)))))
(define-condition unbound-slot (cell-error) ((instance :initarg :instance :reader unbound-slot-instance))
  (:report (lambda (c s) (format s "The slot ~S is unbound in the object ~S." (cell-error-name c) (unbound-slot-instance c)))))
(define-condition arithmetic-error (error)
  ((operation :initarg :operation :reader arithmetic-error-operation :initform nil)
   (operands :initarg :operands :reader arithmetic-error-operands :initform nil))
  (:report (lambda (c s) (format s "Arithmetic error in ~S on ~S." (arithmetic-error-operation c) (arithmetic-error-operands c)))))
(define-condition division-by-zero (arithmetic-error) ())
(define-condition floating-point-overflow (arithmetic-error) ())
(define-condition floating-point-underflow (arithmetic-error) ())
(define-condition floating-point-inexact (arithmetic-error) ())
(define-condition floating-point-invalid-operation (arithmetic-error) ())
(define-condition print-not-readable (error) ((object :initarg :object :reader print-not-readable-object)))

;;; ---- the runtime routines' errors (asm traps and %RUNTIME-ERROR codes) become conditions

(defparameter *trap-types* #(list cons fixnum symbol simple-vector simple-string character function
                             (integer 0 *) t base-char (simple-array (unsigned-byte 8) (*))
                             (unsigned-byte 8)))

(defvar %*runtime-error-depth* 0)

(defun %runtime-error (code datum extra)
  ;; an error while signalling errors: report it with primitives and stop
  (when (> %*runtime-error-depth* 3)
    (%write-string "Recursive runtime error ")
    (%write-fixnum code)
    (%write-string ": ")
    (%early-print datum)
    (%write-string " ")
    (%early-print extra)
    (%write-char (code-char 10))
    (%halt))
  (let ((%*runtime-error-depth* (+ %*runtime-error-depth* 1)))
    (%signal-runtime-error code datum extra)))

(defun %signal-runtime-error (code datum extra)
  (case code
    (0 (error 'type-error :datum datum
              :expected-type (if (%fixnump extra) (svref *trap-types* extra) extra)))
    (1 (or (%setf-function-fallback datum)
           (restart-case (error 'undefined-function :name datum)
             (use-value (f) f))))
    (2 (restart-case (error 'unbound-variable :name datum)
         (use-value (v) v)))
    (3 (error 'program-error-arity :function datum :count extra))
    (4 (error 'type-error :datum datum :expected-type 'function))
    (5 (error '%simple-control-error :format-control "Attempt to THROW to a tag that does not exist: ~S"
              :format-arguments (list datum)))
    (6 (error '%simple-control-error :format-control "Attempt to exit to a block or tag that no longer exists."))
    (7 (error "No thread-local storage index is left for ~S." datum))
    (8 (error 'control-stack-exhausted))
    (100 (error 'type-error :datum (if (numberp datum) extra datum) :expected-type 'number))
    (101 (error 'program-error-odd-keys :keys datum))
    (102 (error 'program-error-unknown-key :key datum :allowed extra))
    (103 (error 'program-error-destructure :format-control "~S does not match the lambda list ~S"
                :format-arguments (list datum extra)))
    (104 (error 'program-error-destructure :format-control "Too many elements: ~S" :format-arguments (list datum)))
    (110 (error "~S is not a structure type." datum))
    (t (error "Runtime error ~S: ~S ~S" code datum extra))))

(define-condition program-error-arity (program-error)
  ((function :initarg :function) (count :initarg :count))
  (:report (lambda (c s) (format s "Wrong number of arguments (~D)." (slot-value-of c 'count)))))
(define-condition program-error-odd-keys (program-error) ((keys :initarg :keys))
  (:report "Odd number of keyword arguments."))
(define-condition program-error-unknown-key (program-error) ((key :initarg :key) (allowed :initarg :allowed))
  (:report (lambda (c s) (format s "Unknown keyword argument ~S." (slot-value-of c 'key)))))
(define-condition program-error-destructure (program-error simple-condition) ())

(defun slot-value-of (instance name)
  (let ((names (svref (%object-ref instance 0) 4)) (i 1))
    (dolist (n names nil)
      (when (eq n name) (return (%object-ref instance i)))
      (setq i (+ i 1)))))

(%static-set #.(djos-constants:static-root :runtime-error) #'%runtime-error)

(define-condition simple-parse-error (parse-error simple-condition) ())
(define-condition simple-stream-error (stream-error simple-condition) ())
(define-condition simple-reader-error (reader-error simple-condition) ())
(define-condition simple-reader-package-error (reader-error package-error simple-condition) ())

;;; Signalled by the code ECASE, CCASE and CHECK-TYPE expand into.
(defun %case-failure (key keys)
  (error 'type-error :datum key :expected-type (cons 'member keys)))
(defun %check-type-error (place value type type-string)
  (error 'simple-type-error :datum value :expected-type type
         :format-control "The value of ~S is ~S, which is not ~:[of type ~S~;~:*~A~]."
         :format-arguments (list place value type-string type)))
(defun %assert-prompt (place)
  (format *query-io* "~&Value for ~S: " place)
  (finish-output *query-io*)
  (eval (read *query-io*)))
(defun %etypecase-failure (key type)
  (error 'type-error :datum key :expected-type type))
