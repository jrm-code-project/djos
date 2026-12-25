;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;;; The inspector (D185; CLHS 25.2, INSPECT).  It shows an object and its numbered parts, a page at
;;;; a time, and reads commands at the prompt "inspect> ", a line each as in the debugger:
;;;;   a number                   inspects that part
;;;;   :k n                       inspects the key of a hash table's part n
;;;;   :i form                    inspects the form's value
;;;;   :u                         back to the object inspected before
;;;;   :d :n :p                   the object again, its next page, its previous page
;;;;   :set n form                stores the form's value in part n
;;;;   :tree                      the variables a function or an environment sees, and those of the
;;;;                              closures among them
;;;;   :eval form                 evaluates the form in the function's or environment's scope
;;;;   :q                         leaves the inspector
;;;;   :help                      the commands
;;;;   anything else              forms, evaluated and their values printed; *INSPECTED* is the object
;;;; An error in a form enters the debugger, which offers a restart back to the inspector.
;;;;
;;;; OBJECT-PARTS knows the representations.  It gives a count and a function from an index to a
;;;; part, so a page of a big vector makes only that page's parts.

(defvar *inspected* nil "The object the innermost inspector shows.")
(defvar *inspector-page-size* 20 "The number of parts the inspector shows at a time.")

(defstruct (part (:conc-name part/) (:copier nil) (:predicate nil)
                 (:constructor make-part (label value &key writer missing key key?)))
  "One component of an inspected object. WRITER stores a new value, or is NIL if there is no way to.
MISSING is a string saying why there is no value. KEY is a hash table entry's key if KEY? is true."
  (label nil :read-only t) (value nil :read-only t) (writer nil :read-only t) (missing nil :read-only t)
  (key nil :read-only t) (key? nil :read-only t))

(defun listed-parts (parts)
  "The count and the accessor of the list PARTS, as OBJECT-PARTS returns them."
  (let ((vector (coerce parts 'simple-vector)))
    (values (length vector) (lambda (i) (svref vector i)))))

(defun symbol-parts (symbol)
  "The cells of SYMBOL, and the class it names if any."
  (list* (make-part "name" (symbol-name symbol))
         (make-part "package" (symbol-package symbol))
         (let ((writer (and (not (constantp symbol)) (lambda (value) (set symbol value)))))
           (if (boundp symbol)
               (make-part "value" (symbol-value symbol) :writer writer)
               (make-part "value" nil :writer writer :missing "unbound")))
         (cond ((special-operator-p symbol) (make-part "function" nil :missing "a special operator"))
               ((macro-function symbol) (make-part "macro function" (macro-function symbol)))
               (t (let ((writer (lambda (value) (setf (fdefinition symbol) value))))
                    (if (fboundp symbol)
                        (make-part "function" (fdefinition symbol) :writer writer)
                        (make-part "function" nil :writer writer :missing "undefined")))))
         (make-part "property list" (symbol-plist symbol)
                    :writer (lambda (value) (setf (symbol-plist symbol) value)))
         (let ((class (find-class symbol nil)))
           (and class (list (make-part "class" class))))))

(defun list-conses (list)
  "The conses of LIST in order, its last CDR, and whether it is circular (then without the conses)."
  (let next ((tail list) (slow list) (n 0) (conses nil))
    (cond ((atom tail) (values (nreverse conses) tail nil))
          ((and (plusp n) (eq tail slow)) (values nil nil t))
          (t (next (cdr tail) (if (oddp n) (cdr slow) slow) (1+ n) (cons tail conses))))))

(defun cons-parts (list)
  "Describe a list by its elements, and a circular one by its first cons."
  (multiple-value-bind (conses tail circular?) (list-conses list)
    (if circular?
        (multiple-value-call #'values "a cons of a circular list"
          (listed-parts (list (make-part "car" (car list) :writer (lambda (value) (rplaca list value)))
                              (make-part "cdr" (cdr list) :writer (lambda (value) (rplacd list value))))))
        (let* ((vector (coerce conses 'simple-vector)) (n (length vector)))
          (values (format nil "a ~:[dotted ~;~]list of ~D element~:P" (null tail) n)
                  (if tail (1+ n) n)
                  (lambda (i)
                    (if (< i n)
                        (let ((cell (svref vector i)))
                          (make-part nil (car cell) :writer (lambda (value) (rplaca cell value))))
                        (let ((cell (svref vector (1- n))))
                          (make-part "tail" tail :writer (lambda (value) (rplacd cell value)))))))))))

(defun row-major-subscripts (array index)
  "The subscripts of ARRAY's element at the row-major INDEX."
  (let ((subscripts nil))
    (dolist (dimension (reverse (array-dimensions array)) subscripts)
      (multiple-value-bind (quotient remainder) (floor index dimension)
        (push remainder subscripts)
        (setq index quotient)))))

(defun inspected-array-parts (array)
  "Describe ARRAY by all its elements in row-major order, those past a fill pointer too."
  (values (format nil "~A, element type ~S~@[, fill pointer ~D~]~:[~;, displaced~]"
                  (if (vectorp array)
                      (format nil "a vector of ~D element~:P" (array-dimension array 0))
                      (format nil "an array of dimensions (~{~D~^ ~})" (array-dimensions array)))
                  (array-element-type array)
                  (and (array-has-fill-pointer-p array) (fill-pointer array))
                  (array-displacement array))
          (array-total-size array)
          (lambda (i)
            (make-part (and (/= (array-rank array) 1) (format nil "(~{~D~^ ~})" (row-major-subscripts array i)))
                       (row-major-aref array i)
                       :writer (lambda (value) (setf (row-major-aref array i) value))))))

(defun hash-table-parts (table)
  "Describe TABLE by its entries in insertion order, labelled with their keys."
  (let ((entries (coerce (hash-table-alist table) 'simple-vector)))
    (values (format nil "~:[a~;a weak~] hash table, test ~S" (hash-table/weakness table) (hash-table-test table))
            (length entries)
            (lambda (i)
              (let ((key (car (svref entries i))))
                (make-part nil (cdr (svref entries i)) :key key :key? t
                           :writer (lambda (value) (setf (gethash key table) value))))))))

(defun package-parts (package)
  "Describe PACKAGE by its names, its relations and the symbols present in it."
  (flet ((symbols (kind)
           "The symbols of KIND, sorted by name."
           (sort (mapcar #'car (package-symbols package (list kind))) #'string< :key #'symbol-name)))
    (list (make-part "name" (package-name package))
          (make-part "nicknames" (package-nicknames package))
          (make-part "uses" (package-use-list package))
          (make-part "used by" (package-used-by-list package))
          (make-part "shadowing symbols" (package-shadowing-symbols package))
          (make-part "external symbols" (symbols :external))
          (make-part "internal symbols" (symbols :internal)))))

(defun structure-parts (structure)
  "The slots of a structure or a condition. A slot's declared type is not checked by the writer."
  (let ((i 0))
    (mapcar (lambda (name)
              (let* ((index (incf i))
                     (bound? (not (eq (%object-ref structure index) (unbound-marker)))))
                (make-part name (and bound? (%object-ref structure index)) :missing (if bound? nil "unbound")
                           :writer (lambda (value) (setf (%object-ref structure index) value)))))
            (svref (%object-ref structure 0) 4))))

(defun instance-parts (object)
  "The effective slots of a standard object, through the slot access protocol."
  (mapcar (lambda (slot)
            (let* ((name (%slotd-name slot))
                   (bound? (slot-boundp object name)))
              (make-part (if (eq (%slotd-allocation slot) :class) (format nil "~S (shared)" name) name)
                         (and bound? (slot-value object name)) :missing (if bound? nil "unbound")
                         :writer (lambda (value) (setf (slot-value object name) value)))))
          (%class-slots (ensure-finalized (class-of object)))))

(defun binding-parts (bindings)
  "Show BINDINGS (lexical-environments.lisp), of which only variables with a cell can be set."
  (mapcar (lambda (b)
            (let ((cell (binding/cell b)))
              (make-part (format nil "~:[~(~A~) ~;~*~]~A~:[~; (shadowed)~]" (eq (binding/kind b) :variable)
                                 (binding/kind b) (binding/name b) (binding/shadowed? b))
                         (binding/value b) :missing (binding/missing b)
                         :writer (and cell (lambda (value) (rplaca cell value))))))
          bindings))

(defun environment? (object)
  "Whether the inspector's :TREE and :EVAL apply to OBJECT."
  (or (eval-env? object) (frame-environment? object) (compiler-environment? object)
      (and (functionp object) (not (funcallable-instance? object)))))

(defun function-parts (function)
  "Describe FUNCTION, showing an interpreted function's source."
  (let ((source (function-source function)))
    (if source
        (multiple-value-call #'values "an interpreted function"
          (listed-parts (list (make-part "name" (interpreted/name source))
                              (make-part "lambda list" (interpreted/lambda-list source))
                              (make-part "declarations" (interpreted/declarations source))
                              (make-part "body" (interpreted/forms source))
                              (make-part "environment" (interpreted/env source)))))
        (let* ((entry (%function-entry function)) (name (code-name entry)))
          (multiple-value-call #'values
            ;; the nearest global function: this one, or the one its code comes after
            (format nil "a compiled function, ~:[in or after ~S~;named ~S~]"
                    (and name (not (eq name :toplevel)) (fboundp name) (= entry (%function-entry (fdefinition name))))
                    name)
            (listed-parts (cons (make-part "constants" (%object-ref function 1))
                                (binding-parts (compiled-closure-bindings function)))))))))

(defun float-parts (float)
  "The integer decoding and the exact value of FLOAT, or nothing for an infinity or a NaN."
  (handler-case
      (multiple-value-bind (significand exponent sign) (integer-decode-float float)
        (list (make-part "significand" significand) (make-part "exponent" exponent) (make-part "sign" sign)
              (make-part "rational" (rational float))))
    (error () nil)))

(defun object-parts (object)
  "A string describing OBJECT, the number of its parts, and a function from an index to a part."
  (flet ((listed (description parts)
           (multiple-value-call #'values description (listed-parts parts))))
    (cond ((symbolp object) (listed "a symbol" (symbol-parts object)))
          ((consp object) (cons-parts object))
          ((characterp object)
           (listed "a character" (list (make-part "code" (char-code object)) (make-part "name" (char-name object)))))
          ((integerp object)
           (listed (format nil "a~:[ bignum~; fixnum~] of ~D bit~:P, #x~X" (typep object 'fixnum) (integer-length object) object)
                   nil))
          ((floatp object) (listed (format nil "a ~(~A~)" (type-of object)) (float-parts object)))
          ((rationalp object)
           (listed "a ratio" (list (make-part "numerator" (numerator object)) (make-part "denominator" (denominator object)))))
          ((complexp object)
           (listed "a complex number" (list (make-part "real part" (realpart object))
                                            (make-part "imaginary part" (imagpart object)))))
          ((hash-table-p object) (hash-table-parts object))
          ((arrayp object) (inspected-array-parts object))
          ((packagep object) (listed "a package" (package-parts object)))
          ((standard-object? object)
           (listed (format nil "an instance of ~S" (type-of object)) (instance-parts object)))
          ((functionp object) (function-parts object))
          ((weak-pointer? object)
           (multiple-value-bind (value live?) (weak-pointer-value object)
             (listed "a weak pointer" (list (make-part "value" value :missing (if live? nil "collected"))))))
          ((eval-env? object)
           (listed "a lexical environment of interpreted code" (binding-parts (environment-bindings object))))
          ((frame-environment? object)
           (listed (format nil "the variables of a call of ~S" (frame-environment/name object))
                   (binding-parts (environment-bindings object))))
          ((compiler-environment? object)
           (listed (if (compiler-environment/entries object) "a compiler environment" "the null lexical environment")
                   (binding-parts (environment-bindings object))))
          ((and (instance? object) (simple-vector-p (%object-ref object 0)))
           (listed (format nil "a structure of type ~S" (structure-name object)) (structure-parts object)))
          (t (listed "an object with no parts to show" nil)))))

(defun print-part (index part)
  "Print one line for PART: its number, its label or key, and its value abbreviated."
  (format t "~&~4D: " index)
  (cond ((part/key? part) (debugger-value (part/key part)) (write-string " => "))
        ((part/label part) (format t "~A = " (part/label part))))
  (if (part/missing part)
      (format t "<~A>" (part/missing part))
      (debugger-value (part/value part)))
  (terpri))

(defun print-inspected (object start)
  "Print OBJECT and the page of its parts from START. Return their number and accessor."
  (fresh-line)
  (terpri)
  (debugger-value object)
  (multiple-value-bind (description count part)
      (handler-case (object-parts object)
        (error (e) (values (format nil "an object whose parts cannot be read: ~A" e) 0 #'identity)))
    (format t "~&  ~A~%" description)
    (let ((end (min count (+ start *inspector-page-size*))))
      (for-each-in-range start end (lambda (i) (print-part i (funcall part i))))
      (when (< (- end start) count)
        (format t "~&  ~D to ~D of ~D~:[~; -- :n for more~]~%" start (1- end) count (< end count))))
    (values count part)))

(defun inspector-help ()
  "Print the commands accepted at the inspector's prompt."
  (format t "~&~%  number       Inspect that part~%  :k n         Inspect the key of hash table entry n~%  :i form      Inspect the form's value~%  :u           Back to the object before~%  :d           Show the object again~%  :n / :p      Next / previous page~%")
  (format t "  :set n form  Store the form's value in part n~%  :tree        Show a function's or environment's variables and their closures'~%  :eval form   Evaluate a form in a function's or environment's scope~%  :q           Leave the inspector~%  form         Evaluate a form; *INSPECTED* is the object~%  :help        Show these commands~%~%"))

(defun print-values (values)
  "Print each of VALUES on a line of its own, as the listener does."
  (if values
      (dolist (v values) (fresh-line) (prin1 v))
      (progn (fresh-line) (write-string ";; No values"))))

(defun line-forms (line)
  "The forms on LINE, and T; or NIL and NIL after reporting that they cannot be read."
  (handler-case
      (let ((eof (list nil)))
        (let next ((start 0) (forms nil))
          (multiple-value-bind (form end) (read-from-string line nil eof :start start)
            (if (eq form eof)
                (values (nreverse forms) t)
                (next end (cons form forms))))))
    (end-of-file () (format t "~&Incomplete form; type it on one line.~%") (values nil nil))
    (error (e) (format t "~&~A~%" e) (values nil nil))))

(defun inspect (object)
  "Show OBJECT and its parts, and read commands until :Q or the end of input. Return no values."
  (let ((*inspected* object) (start 0) (count 0) (part nil) (history nil))
    (labels ((show ()
               "Print the current page; the numbers typed next refer to it."
               (multiple-value-setq (count part) (print-inspected *inspected* start)))
             (enter (new)
               "Inspect NEW, keeping the way back."
               (push (cons *inspected* start) history)
               (setq *inspected* new start 0)
               (show))
             (numbered (index)
               "The part INDEX, or NIL after saying that there is none."
               (cond ((and (integerp index) (< -1 index count)) (funcall part index))
                     ((zerop count) (format t "~&This object has no parts.~%") nil)
                     (t (format t "~&Choose a part from 0 to ~D.~%" (1- count)) nil)))
             (page (new)
               "Show the page from NEW if there is one."
               (cond ((< -1 new count) (setq start new) (show))
                     (t (format t "~&No more parts.~%"))))
             (command (name arguments)
               (case name
                 (:k (let ((p (numbered (first arguments))))
                       (cond ((null p))
                             ((part/key? p) (enter (part/key p)))
                             (t (format t "~&Only hash table entries have keys.~%")))))
                 (:i (if arguments (enter (evaluate-typed-form (first arguments))) (format t "~&Usage: :i form~%")))
                 (:u (cond (history
                            (let ((before (pop history))) (setq *inspected* (car before) start (cdr before)))
                            (show))
                           (t (format t "~&This is the first object.~%"))))
                 (:d (show))
                 (:n (page (+ start *inspector-page-size*)))
                 (:p (page (if (plusp start) (max 0 (- start *inspector-page-size*)) -1)))
                 (:set (if (= (length arguments) 2)
                           (let ((p (numbered (first arguments))))
                             (cond ((null p))
                                   ((part/writer p)
                                    (funcall (part/writer p) (evaluate-typed-form (second arguments)))
                                    (show))
                                   (t (format t "~&Part ~D cannot be set.~%" (first arguments)))))
                           (format t "~&Usage: :set n form~%")))
                 (:tree (if (environment? *inspected*)
                            (print-environment *inspected*)
                            (format t "~&This is no function or environment.~%")))
                 (:eval (cond ((not (environment? *inspected*)) (format t "~&This is no function or environment.~%"))
                              (arguments
                               (print-values (multiple-value-list
                                              (eval-in-scope (first arguments) *inspected*))))
                              (t (format t "~&Usage: :eval form~%"))))
                 ((:help :h :?) (inspector-help))
                 (t (format t "~&Unknown command ~S; :help lists them.~%" name)))))
      (show)
      (let next ((first t))
        (format t "~&inspect> ")
        (finish-output)
        (let* ((line (read-line *standard-input* nil nil))
               ;; the end of the line that called INSPECT is still pending: it is no input
               (line (if (and first line (zerop (length (string-trim '(#\Space #\Tab #\Return) line))))
                         (read-line *standard-input* nil nil)
                         line))
               (forms (if line (line-forms line) '()))
               (form (first forms)))
          (unless (or (null line) (member form '(:q :quit)))
            (with-simple-restart (return-to-inspector "Return to the inspector.")
              (cond ((null forms))
                    ((integerp form)
                     (let ((p (numbered form)))
                       (cond ((null p))
                             ((part/missing p) (format t "~&Part ~D has no value: ~A.~%" form (part/missing p)))
                             (t (enter (part/value p))))))
                    ((keywordp form) (command form (rest forms)))
                    (t (dolist (f forms) (print-values (multiple-value-list (evaluate-typed-form f)))))))
            (next nil))))))
  (values))

(import '(*inspected* *inspector-page-size*) "COMMON-LISP-USER")
