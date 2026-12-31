;;; -*- mode: lisp; -*-
;;; The condition system (CLHS 9).  Conditions are structures under CONDITION; a condition type's
;;; layout carries its MAKE-CONDITION constructor (slot 7) and report function (in slot 6).

(in-package "DJOS-SYSTEM")

(defvar *handler-clusters* nil
  "Dynamic groups of (type . handler) pairs, innermost group first.")
(defvar *restart-clusters* nil
  "Groups of active restarts in dynamic search order.")
(defvar *debugger-hook* nil
  "Optional function called with the condition and itself before debugger entry.")
(defvar *break-on-signals* nil
  "Condition type that triggers debugger entry before SIGNAL searches handlers.")

(defun set-condition-info (name constructor report)
  "Save the constructor and report on NAME's condition layout and return NAME."
  (let ((layout (find-layout name)))
    (%svset layout 7 constructor)
    (set-layout-extra layout :report report)
    name))

(defun make-condition (type &rest initargs)
  "Apply the constructor registered for the condition type or class to INITARGS."
  ;; a class stands for its name
  (when (and type (not (symbolp type)) (not (consp type)) (fboundp '%class-name)) (setq type (%class-name type)))
  (let* ((layout (find-layout type nil))
         (constructor (and layout (svref layout 7))))
    (if constructor
        (apply constructor initargs)
        (error 'simple-type-error :datum type :expected-type 'condition
               :format-control "~S is not a condition type." :format-arguments (list type)))))

(defun condition-report-function (condition)
  "Find the report string or function inherited by CONDITION, if any."
  (layout-report-function (%object-ref condition 0)))

(defun layout-direct-parents (layout)
  "List the primary parent layout followed by any additional condition parents."
  ;; the primary parent (in the inherits chain), then the other parents of a condition type
  (let ((depth (svref layout 2)))
    (append (and (> depth 0) (list (svref (svref layout 1) (- depth 1))))
            (mapcar #'find-layout (cdr (assoc :parents (svref layout 6)))))))

(defun layout-precedence (layout)
  "Order layouts depth first, keeping the last visit to each shared ancestor."
  ;; depth first over the direct parents in order, each type kept at its last occurrence: the
  ;; class precedence list for condition hierarchies
  (let ((walk '()))
    (labels ((visit (l) (push l walk) (dolist (p (layout-direct-parents l)) (visit p))))
      (visit layout))
    (let ((result '()))
      (dolist (l walk result)               ; WALK is reversed: keep each layout's first occurrence here
        (unless (member l result :test #'eq) (push l result))))))

(defun layout-report-function (layout)
  "Return the first non-NIL report in LAYOUT's precedence order."
  ;; the report of the most specific type that has one
  (dolist (l (layout-precedence layout) nil)
    (let ((report (cdr (assoc :report (svref l 6)))))
      (when report (return report)))))

(defun report-condition (condition stream)
  "Write CONDITION's report to STREAM, falling back to a message naming its type."
  (let ((report (condition-report-function condition)))
    (cond ((stringp report) (write-string report stream))
          (report (funcall report condition stream))
          (t (format stream "Condition of type ~S" (type-of condition))))))

(defun coerce-to-condition (datum arguments default-type)
  "Interpret DATUM as a condition, a type with initargs or a format control for DEFAULT-TYPE."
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
  "Call matching handlers with only outer clusters active; return NIL if all decline."
  (let ((condition (coerce-to-condition datum arguments 'simple-condition)))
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
  "Signal the condition and invoke the debugger if signaling returns."
  (let ((condition (coerce-to-condition datum arguments 'simple-error)))
    (signal condition)
    (invoke-debugger condition)))

(defun cerror (continue-format-control datum &rest arguments)
  "Signal an error with a CONTINUE restart that returns NIL from CERROR."
  (with-simple-restart (continue "~?" continue-format-control arguments)
    (apply #'error datum arguments))
  nil)

(defun warn (datum &rest arguments)
  "Signal a warning and print it to *ERROR-OUTPUT* unless a handler muffles it."
  (let ((condition (coerce-to-condition datum arguments 'simple-warning)))
    (unless (typep condition 'warning) (error 'type-error :datum condition :expected-type 'warning))
    (restart-case (progn (signal condition)
                         (format *error-output* "~&WARNING: ~A~%" condition))
      (muffle-warning () nil))
    nil))

(defvar *debugger-interactive* nil
  "True where an unhandled condition enters the interactive debugger (debug.lisp, D81): the
listener binds it.  Elsewhere the condition is reported and the thread unwinds to its toplevel.")

(defun invoke-debugger (condition)
  "Call the debugger hook, try the interactive debugger if enabled, then handle failure."
  (when *debugger-hook*
    (let ((hook *debugger-hook*) (*debugger-hook* nil))
      (funcall hook condition hook)))
  ;; the debugger returns only when its input ends
  (when (and *debugger-interactive* (fboundp 'run-debugger))
    (funcall 'run-debugger condition))
  (unhandled-condition condition))

(defvar *toplevel-catch* nil
  "True when an unhandled condition can unwind to a %TOPLEVEL catch instead of halting.")

(defvar *in-unhandled* nil
  "True while reporting an unhandled condition, forcing recursive reports to use primitives.")

(defun unhandled-condition (condition)
  "Report CONDITION, then throw to the active top level or halt if there is none."
  ;; prints the condition; if that cannot work (early in the load, or a failing printer), falls
  ;; back to the primitive printer instead of recursing
  (if (or *in-unhandled* (null (%symbol-ref 'format 1)) (eq (%symbol-ref '*error-output* 0) (unbound-marker)))
      (let ((*in-unhandled* t))
       (bootstrap-write-string "Unhandled condition ")
             (early-print (structure-name condition))
             (bootstrap-write-string ": ")
             (early-print (condition-early-datum condition))
             (bootstrap-write-char #\Newline))
      (let ((*in-unhandled* t))
        (format *error-output* "~&Unhandled ~S: ~A~%" (type-of condition) condition)))
  (if *toplevel-catch*
      (throw '%toplevel condition)
      (%halt)))

(defun condition-early-datum (condition)
  "Find a non-NIL symbol, fixnum or simple string slot for the primitive error printer."
  ;; the first slot holding a non-NIL symbol, string or fixnum: usually the datum, name or control
  (let ((n (%object-length condition)) (found nil))
    (do ((i 1 (+ i 1))) ((or found (>= i n)) found)
      (let ((x (%object-ref condition i)))
        (when (and x (or (symbolp x) (fixnum? x) (simple-string-representation? x))) (setq found x))))))

(defun break (&optional (format-control "Break") &rest arguments)
  "Enter the interactive debugger with CONTINUE, or just print a break message."
  ;; in the interactive debugger, with a CONTINUE restart that returns NIL (CLHS BREAK); elsewhere
  ;; a report only
  (if (and *debugger-interactive* (fboundp 'run-debugger))
      (with-simple-restart (continue "Return from BREAK.")
        (let ((*debugger-hook* nil))
          (invoke-debugger (make-condition 'simple-condition :format-control format-control
                                                             :format-arguments arguments))))
      (format *error-output* "~&Break: ~?~%" format-control arguments))
  nil)

;;; ---- restarts

(defstruct (restart (:conc-name restart/) (:predicate restart?)
                    (:constructor make-restart (name function report-function interactive-function test-function)))
  "Dynamically available recovery action with reporting, argument collection and applicability functions."
  (name nil :read-only t) (function nil :read-only t) (report-function nil :read-only t)
  (interactive-function nil :read-only t) (test-function nil :read-only t)
  (conditions nil))                     ; the conditions WITH-CONDITION-RESTARTS associates it with

(defun restart-name (restart)
  "RESTART's name, NIL for an anonymous one."
  (restart/name restart))

(defun restart-visible? (restart condition)
  "Check RESTART's condition associations and optional test function."
  ;; a restart associated with some conditions is visible for those only (CLHS 9.1.4.2.4)
  (and (or (null condition) (null (restart/conditions restart))
           (member condition (restart/conditions restart)))
       (or (null (restart/test-function restart))
           (funcall (restart/test-function restart) condition))))

(defun compute-restarts (&optional condition)
  "List restarts visible for CONDITION in dynamic search order."
  (mapcan (lambda (cluster)
            (mapcan (lambda (restart) (when (restart-visible? restart condition) (list restart))) cluster))
          *restart-clusters*))

(defun find-restart (identifier &optional condition)
  "Accept a restart object directly or find the first visible restart of the given name."
  (if (restart? identifier)
      identifier
      (dolist (cluster *restart-clusters* nil)
        (dolist (restart cluster)
          (when (and (eq (restart/name restart) identifier) (restart-visible? restart condition))
            (return-from find-restart restart))))))

(defun invoke-restart (restart &rest arguments)
  "Apply the designated restart to ARGUMENTS, signaling a control error if missing."
  (let ((r (find-restart restart)))
    (unless r (error '%simple-control-error :format-control "No restart ~S is active." :format-arguments (list restart)))
    (apply (restart/function r) arguments)))

(defun invoke-restart-interactively (restart)
  "Invoke the restart with arguments from its interactive function or none by default."
  (let ((r (find-restart restart)))
    (unless r (error '%simple-control-error :format-control "No restart ~S is active." :format-arguments (list restart)))
    (apply (restart/function r) (restart-arguments r))))

(defun restart-arguments (restart)
  "The arguments RESTART's interactive function asks the user for, or none if it has no such function."
  (if (restart/interactive-function restart) (funcall (restart/interactive-function restart)) nil))

(defun abort (&optional condition)
  "Invoke the ABORT restart for CONDITION and signal a control error if it returns."
  (invoke-restart (find-restart 'abort condition))
  (error '%simple-control-error :format-control "ABORT restart failed to transfer control."))
(defun continue (&optional condition)
  "Invoke the applicable CONTINUE restart or return NIL if none is visible."
  (let ((r (find-restart 'continue condition))) (when r (invoke-restart r))))
(defun muffle-warning (&optional condition)
  "Transfer control to the MUFFLE-WARNING restart for CONDITION or signal a control error."
  (invoke-restart (find-restart 'muffle-warning condition))
  (error '%simple-control-error :format-control "No MUFFLE-WARNING restart."))
(defun store-value (value &optional condition)
  "Pass VALUE to the visible STORE-VALUE restart, if any."
  (let ((r (find-restart 'store-value condition))) (when r (invoke-restart r value))))
(defun use-value (value &optional condition)
  "Offer VALUE as a substitute via USE-VALUE, returning NIL if no such restart applies."
  (let ((r (find-restart 'use-value condition))) (when r (invoke-restart r value))))

(defun print-restart (restart stream)
  "Write RESTART's report to STREAM, printing its name if no report is supplied."
  (let ((report (restart/report-function restart)))
    (cond ((stringp report) (write-string report stream))
          (report (funcall report stream))
          (t (prin1 (restart/name restart) stream)))))

;;; ---- the standard condition types

(define-condition condition () ()
  (:documentation "Root of the hierarchy of objects communicated by SIGNAL and handled by HANDLER-BIND."))
(define-condition warning (condition) ()
  (:documentation "A nonfatal condition that WARN reports unless a handler invokes MUFFLE-WARNING."))
(define-condition style-warning (warning) ()
  (:documentation "A warning about a questionable construct that need not prevent execution."))
(define-condition serious-condition (condition) ()
  (:documentation "A condition serious enough to merit debugger intervention if left unhandled."))
(define-condition error (serious-condition) ()
  (:documentation "A failure for which ERROR enters the debugger when no handler transfers control."))
(define-condition simple-condition (condition)
  ((format-control :initarg :format-control :reader simple-condition-format-control :initform nil)
   (format-arguments :initarg :format-arguments :reader simple-condition-format-arguments :initform nil))
  (:report (lambda (c s) (apply #'format s (simple-condition-format-control c) (simple-condition-format-arguments c))))
  (:documentation "A condition whose report is specified by a format control and argument list."))
(define-condition simple-warning (simple-condition warning) ()
  (:documentation "A warning with a caller-supplied format control and arguments."))
(define-condition simple-error (simple-condition error) ()
  (:documentation "An error reported using the format control and arguments supplied to ERROR."))
(define-condition storage-condition (serious-condition) ()
  (:documentation "A serious condition caused by exhaustion of a storage resource."))
(define-condition control-stack-exhausted (storage-condition) ()
  ;; D115 (OS.md 4.6): a compiled function was entered below its thread's stack limit
  (:report (lambda (c s)
             (declare (ignore c))
             (write-string "Control stack exhausted (no more space for function call frames): probably unbounded recursion." s)))
  (:documentation "A compiled function entered below the thread's soft stack limit, leaving space for handlers."))
(define-condition heap-exhausted (storage-condition) ()
  ;; the old generation ended a major collection over its trigger (kernel :heap-pressure)
  (:report (lambda (c s)
             (declare (ignore c))
             (write-string "Heap exhausted: the old generation is nearly full after a full collection." s)))
  (:documentation "Signalled in the thread whose allocation left the heap's reserve in use; unwinding and dropping references recovers."))
(define-condition type-error (error)
  ((datum :initarg :datum :reader type-error-datum)
   (expected-type :initarg :expected-type :reader type-error-expected-type))
  (:report (lambda (c s) (format s "The value ~S is not of type ~S." (type-error-datum c) (type-error-expected-type c))))
  (:documentation "A datum did not satisfy the expected type recorded with the condition."))
(define-condition simple-type-error (simple-condition type-error) ()
  (:documentation "A type mismatch with an explicit formatted report in addition to the datum and expected type."))
(define-condition program-error (error) ()
  (:documentation "Invalid program syntax or a violation of the calling conventions of a Lisp operator."))
(define-condition simple-program-error (simple-error program-error) ()
  (:documentation "A program error with a formatted diagnostic, such as a malformed macro call."))
(define-condition control-error (error) ()
  (:documentation "An invalid transfer of control, such as attempting to invoke an unavailable restart."))
(define-condition %simple-control-error (simple-condition control-error) ()
  (:documentation "A control transfer failure with a caller-supplied formatted report."))
(define-condition parse-error (error) ()
  (:documentation "An input representation could not be parsed according to the expected syntax."))
(define-condition stream-error (error) ((stream :initarg :stream :reader stream-error-stream))
  (:documentation "An I/O failure identifying the stream on which the operation failed."))
(define-condition end-of-file (stream-error) ()
  (:report (lambda (c s) (format s "End of file on ~S." (stream-error-stream c))))
  (:documentation "An input operation required more data after the stream reached its end."))
(define-condition reader-error (parse-error stream-error) ()
  (:documentation "A syntax error encountered while reading a Lisp object from a stream."))
(define-condition file-error (error) ((pathname :initarg :pathname :reader file-error-pathname :initform nil))
  (:report (lambda (c s) (format s "File error~@[ for ~S~]." (file-error-pathname c))))
  (:documentation "A file operation failed for the pathname supplied with the condition."))
(define-condition package-error (error) ((package :initarg :package :reader package-error-package))
  (:documentation "A package operation failed; PACKAGE-ERROR-PACKAGE identifies the package designator."))
(define-condition simple-package-error (simple-condition package-error) ()
  (:documentation "A package error with a formatted explanation of the failed operation."))
(define-condition cell-error (error) ((name :initarg :name :reader cell-error-name))
  (:documentation "A named binding was unavailable; CELL-ERROR-NAME identifies the missing binding."))
(define-condition unbound-variable (cell-error) ()
  (:report (lambda (c s) (format s "The variable ~S is unbound." (cell-error-name c))))
  (:documentation "A variable was read without a bound value."))
(define-condition undefined-function (cell-error) ()
  (:report (lambda (c s) (format s "The function ~S is undefined." (cell-error-name c))))
  (:documentation "A function name was used without an available function definition."))
(define-condition unbound-slot (cell-error) ((instance :initarg :instance :reader unbound-slot-instance))
  (:report (lambda (c s) (format s "The slot ~S is unbound in the object ~S." (cell-error-name c) (unbound-slot-instance c))))
  (:documentation "A slot was read before being bound; the condition identifies both slot and instance."))
(define-condition arithmetic-error (error)
  ((operation :initarg :operation :reader arithmetic-error-operation :initform nil)
   (operands :initarg :operands :reader arithmetic-error-operands :initform nil))
  (:report (lambda (c s) (format s "Arithmetic error in ~S on ~S." (arithmetic-error-operation c) (arithmetic-error-operands c))))
  (:documentation "A numeric operation failed; the condition records the operator and its operands."))
(define-condition division-by-zero (arithmetic-error) ()
  (:documentation "An arithmetic operation attempted division by a zero divisor."))
(define-condition floating-point-overflow (arithmetic-error) ()
  (:documentation "A floating-point result exceeded the available exponent range."))
(define-condition floating-point-underflow (arithmetic-error) ()
  (:documentation "A nonzero floating-point result was too small to represent at normal precision."))
(define-condition floating-point-inexact (arithmetic-error) ()
  (:documentation "A floating-point operation required rounding its exact result."))
(define-condition floating-point-invalid-operation (arithmetic-error) ()
  (:documentation "The requested floating-point operation has no defined numeric result for its operands."))
(define-condition print-not-readable (error) ((object :initarg :object :reader print-not-readable-object))
  (:documentation "The printer cannot produce a readable representation of the requested object."))

;;; ---- the runtime routines' errors (asm traps and HANDLE-RUNTIME-ERROR codes) become conditions

(defparameter *trap-types* #(list cons fixnum symbol simple-vector simple-string character function
                             (integer 0 *) t base-char (simple-array (unsigned-byte 8) (*))
                             (unsigned-byte 8) single-float double-float)
  "Expected type specifiers indexed by the numeric type codes of runtime traps.")

(defvar *runtime-error-depth* 0
  "Current nesting depth of runtime error translation and signaling.")

(defun handle-runtime-error (code datum extra)
  "Dispatch a runtime error, halting with a primitive report on excessive recursion."
  (when (> *runtime-error-depth* 3)
    (bootstrap-write-string "Recursive runtime error ")
    (write-fixnum code)
    (bootstrap-write-string ": ")
    (early-print datum)
    (bootstrap-write-string " ")
    (early-print extra)
    (bootstrap-write-char (code-char 10))
    (%halt))
  (let ((*runtime-error-depth* (+ *runtime-error-depth* 1)))
    (signal-runtime-error code datum extra)))

(defun in-frame? (object)
  "Does OBJECT, a function, lie in a frame of this thread's stack (D235), which what refers to it may outlive?"
  (< (%frame-pointer) (%lap ((:rax object)) (:rax :raw)) (control-stack-high)))

(defun evaluate-typed-form (form)
  "Evaluate FORM, which the user typed at a prompt.  Its errors are new ones, not errors while signalling
the error that led to the prompt, so they do not count towards HANDLE-RUNTIME-ERROR's limit."
  (let ((*runtime-error-depth* 0)) (eval form)))

(defun prompt-for-value (control &rest arguments)
  "Prompt on *QUERY-IO* with CONTROL and ARGUMENTS, evaluate the form read, and return a list of its value,
as a restart's interactive function must.  After an error in it, the ENTER-AGAIN restart prompts again."
  (do () (nil)
    (restart-case
        (progn
          (format *query-io* "~&~?" control arguments)
          (finish-output *query-io*)
          (return (list (evaluate-typed-form (read *query-io*)))))
      (enter-again () :report "Enter the value again." nil))))

(defun unbound-variable-value (name)
  "Signal that the variable NAME is unbound, and return the value the restart chosen gives this reference."
  (restart-case (error 'unbound-variable :name name)
    (continue ()
      :report (lambda (s) (format s "Retry, if you have given ~S a value." name))
      (if (boundp name) (symbol-value name) (unbound-variable-value name)))
    (use-value (value)
      :report (lambda (s) (format s "Enter a value to use for ~S this time only." name))
      :interactive (lambda () (prompt-for-value "Value to use for ~S this time: " name))
      value)
    (store-value (value)
      :report (lambda (s) (format s "Enter a value to set ~S to." name))
      :interactive (lambda () (prompt-for-value "New value for ~S: " name))
      (set name value))))

(defun undefined-function-value (name)
  "Signal that the function NAME is undefined, and return the function the restart chosen gives this call."
  (flet ((designated (function) (if (functionp function) function (fdefinition function))))
    (restart-case (error 'undefined-function :name name)
      (continue ()
        :report (lambda (s) (format s "Retry, if you have defined ~S." name))
        (if (and (fboundp name) (not (special-operator-p name)) (not (macro-function name)))
            (fdefinition name)
            (undefined-function-value name)))
      (use-value (function)
        :report (lambda (s) (format s "Enter a function to call instead of ~S this time only." name))
        :interactive (lambda () (prompt-for-value "Function to call instead of ~S this time: " name))
        (designated function))
      (store-value (function)
        :report (lambda (s) (format s "Enter a function to define ~S as." name))
        :interactive (lambda () (prompt-for-value "Function to define ~S as: " name))
        (setf (fdefinition name) (designated function))))))

(defun signal-runtime-error (code datum extra)
  "Translate CODE and its operands to a condition or a recoverable lookup result."
  (case code
    (0 (error 'type-error :datum datum
              :expected-type (if (fixnum? extra) (svref *trap-types* extra) extra)))
    (1 (or (setf-function-fallback datum) (undefined-function-value datum)))
    (2 (unbound-variable-value datum))
    (3 (error 'program-error-arity :function (unless (in-frame? datum) datum) :count extra))
    (4 (error 'type-error :datum datum :expected-type 'function))
    (5 (error '%simple-control-error :format-control "Attempt to THROW to a tag that does not exist: ~S"
              :format-arguments (list datum)))
    (6 (error '%simple-control-error :format-control "Attempt to exit to a block or tag that no longer exists."))
    (7 (error "No thread-local storage index is left for ~S." datum))
    (8 (error 'control-stack-exhausted))
    (9 (error 'heap-exhausted))
    (100 (error 'type-error :datum (if (numberp datum) extra datum) :expected-type 'number))
    (101 (error 'program-error-odd-keys :keys datum))
    (102 (error 'program-error-unknown-key :key datum :allowed extra))
    (103 (error 'program-error-destructure :format-control "~S does not match the lambda list ~S"
                :format-arguments (list datum extra)))
    (104 (error 'program-error-destructure :format-control "Too many elements: ~S" :format-arguments (list datum)))
    (110 (error "~S is not a structure type." datum))
    (t (error "Runtime error ~S: ~S ~S" code datum extra))))

(define-condition program-error-arity (program-error)
  ((function :initarg :function)        ; NIL for one that lay in a frame
   (count :initarg :count))
  (:report (lambda (c s) (format s "Wrong number of arguments (~D)." (slot-value-of c 'count))))
  (:documentation "A function call supplied a number of arguments outside the permitted range."))
(define-condition program-error-odd-keys (program-error) ((keys :initarg :keys))
  (:report "Odd number of keyword arguments.")
  (:documentation "A keyword argument list contained a key without a corresponding value."))
(define-condition program-error-unknown-key (program-error) ((key :initarg :key) (allowed :initarg :allowed))
  (:report (lambda (c s) (format s "Unknown keyword argument ~S." (slot-value-of c 'key))))
  (:documentation "An unrecognized keyword was supplied without permission to accept other keys."))
(define-condition program-error-destructure (program-error simple-condition) ()
  (:documentation "A value did not match the required shape of a destructuring lambda list."))

(defun slot-value-of (instance name)
  "Read a raw structure slot by name, returning NIL for an unknown slot."
  (let ((names (svref (%object-ref instance 0) 4)) (i 1))
    (dolist (n names nil)
      (when (eq n name) (return (%object-ref instance i)))
      (setq i (+ i 1)))))

(%static-set #.(djos-constants:static-root :runtime-error) #'handle-runtime-error)

(define-condition simple-parse-error (parse-error simple-condition) ()
  (:documentation "A parse failure with a formatted description of the invalid input."))
(define-condition simple-stream-error (stream-error simple-condition) ()
  (:documentation "An I/O error carrying both the affected stream and a formatted report."))
(define-condition simple-reader-error (reader-error simple-condition) ()
  (:documentation "A Lisp reader error with a formatted explanation of the offending syntax."))
(define-condition simple-reader-package-error (reader-error package-error simple-condition) ()
  (:documentation "The reader could not resolve package syntax; the condition identifies the stream and package."))

;;; Signalled by the code ECASE, CCASE and CHECK-TYPE expand into.
(defun case-failure (key keys)
  "Signal a type error describing KEYS as the permitted members for KEY."
  (error 'type-error :datum key :expected-type (cons 'member keys)))
(defun check-type-error (place value type type-string)
  "Report a failed CHECK-TYPE with the place, value and optional type description."
  (error 'simple-type-error :datum value :expected-type type
         :format-control "The value of ~S is ~S, which is not ~:[of type ~S~;~:*~A~]."
         :format-arguments (list place value type-string type)))
(defun assert-prompt (place)
  "Prompt on *QUERY-IO* for a replacement for PLACE and evaluate the form read."
  (first (prompt-for-value "Value for ~S: " place)))
(defun etypecase-failure (key type)
  "Signal that KEY failed to match the expected TYPE in an exhaustive type dispatch."
  (error 'type-error :datum key :expected-type type))
