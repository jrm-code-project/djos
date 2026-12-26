;;; -*- mode: lisp; -*-
;;; CLOS: dispatch, method combination and dependents.
;;; Part of the CLOS runtime begun in clos.lisp.

(in-package "DJOS-SYSTEM")

;;; ---- dispatch

(defun applicable? (method arguments)
  "Check that ARGUMENTS supplies a matching argument for every method specializer."
  (let ((args arguments))
    (dolist (s (%method-specializers method) t)
      (when (null args) (return nil))
      (unless (specializer-matches? s (pop args)) (return nil)))))

(defun precedence-positions (gf a b)
  "Return GF's comparison order or the shared specializer positions from left to right."
  (or (%gf-precedence gf)
      (map-range 0 (min (length (%method-specializers a)) (length (%method-specializers b))) #'identity)))

(defun more-specific? (gf a b classes)
  "Decide whether A precedes B using argument order, EQL priority and class precedence."
  ;; whether method A precedes method B for arguments of CLASSES: left to right, or in the
  ;; argument precedence order
  (let ((sas (%method-specializers a)) (sbs (%method-specializers b)))
    (dolist (i (precedence-positions gf a b) nil)
      (let ((sa (nth i sas)) (sb (nth i sbs)))
        (unless (eq sa sb)
          (return (cond ((eql-specializer? sa) t)
                        ((eql-specializer? sb) nil)
                        (t (let ((cpl (provisional-class-precedence-list (nth i classes))))
                             (< (position sa cpl) (position sb cpl)))))))))))

(defun sort-methods (gf methods classes)
  "Stably sort a copy of METHODS by specificity for CLASSES."
  (stable-sort (copy-list methods) (lambda (a b) (more-specific? gf a b classes))))

(defun applicable-methods-for-arguments (gf arguments)
  "Return GF's applicable methods for ARGUMENTS, most specific first."
  (sort-methods gf (remove-if-not (lambda (m) (applicable? m arguments)) (%gf-methods gf))
                 (mapcar #'class-of arguments)))

(defun applicable-methods-for-classes (gf classes)
  "Return ordered methods and a certainty flag, declining when EQL may require actual values."
  ;; (values methods definitive): not definitive when an EQL specializer might apply
  (let ((methods '()))
    (dolist (m (%gf-methods gf))
      (let ((applicable t))
        (do ((ss (%method-specializers m) (cdr ss)) (cs classes (cdr cs))) ((or (endp ss) (endp cs)))
          (let ((s (car ss)) (c (car cs)))
            (cond ((eql-specializer? s)
                   (when (instance-of-class? (%eql-specializer-object s) c)
                     (return-from applicable-methods-for-classes (values '() nil)))
                   (setq applicable nil))
                  ((not (subclass? c s)) (setq applicable nil)))))
        (when applicable (push m methods))))
    (values (sort-methods gf (nreverse methods) classes) t)))

(defun dispatch-key (gf arguments)
  "Build a cache key from classes and singleton lists for matching EQL arguments."
  ;; classes of the specialized arguments; an argument an EQL specializer names stands for itself
  (let ((key '()) (args arguments))
    (dotimes (i (gf-specialized-count gf) (nreverse key))
      (when (null args) (return (nreverse key)))
      (let ((arg (pop args)))
        (push (if (eql-specialized? gf i arg) (list arg) (class-of arg)) key)))))

(defun gf-specialized-count (gf)
  "Return the largest specializer count among GF's methods, or zero for none."
  (let ((n 0))
    (dolist (m (%gf-methods gf) n)
      (setq n (max n (length (%method-specializers m)))))))

(defun eql-specialized? (gf position arg)
  "Test whether GF has an EQL specializer matching ARG at zero-based POSITION."
  (dolist (m (%gf-methods gf) nil)
    (let ((s (nth position (%method-specializers m))))
      (when (and (eql-specializer? s) (eql (%eql-specializer-object s) arg)) (return t)))))

(defun check-gf-arity (gf arguments)
  "Signal a program error for argument counts outside GF's lambda-list bounds."
  ;; a call with too few or too many arguments for the generic function's lambda list
  (let ((required 0) (optional 0) (rest nil) (state :required))
    (dolist (item (%gf-lambda-list gf))
      (cond ((member item '(&rest &key &body)) (setq rest t) (return))
            ((eq item '&optional) (setq state :optional))
            ((member item lambda-list-keywords) (return))
            ((eq state :required) (setq required (+ required 1)))
            (t (setq optional (+ optional 1)))))
    (let ((n (length arguments)))
      (when (or (< n required) (and (not rest) (> n (+ required optional))))
        (error 'simple-program-error :format-control "~S called with ~D argument~:P."
                                     :format-arguments (list (%gf-name gf) n))))))

(defun dispatch-generic-function (gf arguments)
  "Check the call and invoke the cached or newly computed effective method for ARGUMENTS."
  ;; (a generic function made without a lambda list takes what its methods take)
  (when (%gf-lambda-list gf) (check-gf-arity gf arguments))
  (unless (eql (%gf-cache-epoch gf) *dispatch-epoch*)
    (setf (%gf-cache gf) '()
          (%gf-cache-epoch gf) *dispatch-epoch*))
  (let* ((key (dispatch-key gf arguments))
         (entry (assoc key (%gf-cache gf) :test #'equal)))
    (unless entry
      (if (or (standard-generic-function? gf) (not *mop-ready*))
          (let ((methods (applicable-methods-for-arguments gf arguments)))
            (setq entry (list* key (build-effective-method gf methods) (accepted-keywords gf methods)))
            (push entry (%gf-cache gf)))
          ;; the invocation protocol (AMOP 5.4.6)
          (let ((classes (mapcar #'class-of (subseq arguments 0 (min (length arguments) (required-count (%gf-lambda-list gf)))))))
            (multiple-value-bind (methods definitive) (compute-applicable-methods-using-classes gf classes)
              (unless definitive (setq methods (compute-applicable-methods gf arguments)))
              (setq entry (list* key
                                 (if methods
                                     (emf-closure (compute-effective-method gf (%gf-method-combination gf) methods))
                                     (lambda (args) (apply #'no-applicable-method gf args)))
                                 (accepted-keywords gf methods)))
              (when definitive (push entry (%gf-cache gf)))))))
    (unless (eq (cddr entry) :any) (check-gf-keywords gf (cddr entry) arguments))
    (funcall (cadr entry) arguments)))

(defun accepted-keywords (gf methods)
  "Collect keywords accepted by GF and applicable methods, or :ANY if unrestricted."
  ;; the keywords a call may pass: the generic function's and its applicable methods' (CLHS 7.6.5);
  ;; :ANY without &KEY, or when one of them allows other keys
  (multiple-value-bind (keys key-p allow) (method-keyword-names (%gf-lambda-list gf))
    (if (or (not key-p) allow)
        :any
        (let ((all keys))
          (dolist (m methods all)
            (multiple-value-bind (method-keys method-key-p method-allow)
                (method-keyword-names (%method-lambda-list m))
              (declare (ignore method-key-p))
              (when method-allow (return :any))
              (setq all (union all method-keys))))))))

(defun check-gf-keywords (gf accepted arguments)
  "Reject unknown keywords unless the first :ALLOW-OTHER-KEYS permits them."
  (let* ((shape (lambda-list-shape (%gf-lambda-list gf)))
         (keys (nthcdr (+ (first shape) (second shape)) arguments)))
    ;; only the first :ALLOW-OTHER-KEYS counts (CLHS 3.4.1.4.1)
    (unless (do ((tail keys (cddr tail))) ((atom tail) nil)
              (when (eq (car tail) :allow-other-keys) (return (and (cdr tail) (cadr tail)))))
      (do ((tail keys (cddr tail))) ((atom tail))
        (unless (or (member (car tail) accepted) (eq (car tail) :allow-other-keys))
          (signal-program-error "~S does not accept the keyword ~S." (%gf-name gf) (car tail)))))))

(defun invoke-method (method arguments next)
  "Call an effective-method closure or pass ARGUMENTS and NEXT to a method function."
  (if (functionp method)
      (funcall method arguments)
      (funcall (%method-function method) arguments next)))

(defun check-next-method-arguments (old new next)
  "Return NEW after checking that applicable methods are unchanged when GF can be recovered."
  ;; new arguments must select the same applicable methods as the old ones (CLHS CALL-NEXT-METHOD)
  (let ((m (find-if #'method? next)))
    (when (and m (%method-generic-function m))
      (let ((gf (%method-generic-function m)))
        (unless (equal (applicable-methods-for-arguments gf old) (applicable-methods-for-arguments gf new))
          (error 'simple-error :format-control "CALL-NEXT-METHOD with arguments ~S selects other methods than ~S."
                               :format-arguments (list new old))))))
  new)

(defun invoke-next-method (next arguments)
  "Call the next method with ARGUMENTS and the remaining chain, or report its absence."
  (if next
      (invoke-method (car next) arguments (cdr next))
      (error 'simple-error :format-control "No next method." :format-arguments '())))

;;; ---- method combination

(defvar *method-combinations* '()
  "Association list of method combination names and their prototype metaobjects.")

(defun new-method-combination (name operator identity order)
  "Create a method combination with its operator, one-argument identity flag and ordering."
  (let ((mc (new-metaobject (gethash 'method-combination *classes*))))
    (setf (%mc-name mc) name (%mc-operator mc) operator (%mc-identity mc) identity (%mc-order mc) order)
    mc))

(defun copy-metaobject (x)
  "Copy an ordinary metaobject's slot vector while sharing its class, wrapper and slot values."
  (let ((copy (%make-instance-object 3)))
    (setf (%object-ref copy 0) (%object-ref x 0))
    (setf (%object-ref copy 1) (copy-seq (%object-ref x 1)))
    (setf (%object-ref copy 2) (%object-ref x 2))
    copy))

(defun lookup-method-combination (spec)
  "Instantiate a standard or registered method combination with the requested options."
  (let* ((name (car spec))
         (entry (assoc name *method-combinations*)))
    (cond ((eq name 'standard) (new-method-combination 'standard nil nil :most-specific-first))
          (entry (let ((mc (copy-metaobject (cdr entry))))
                   (if (%mc-function mc)
                       (setf (%mc-options mc) (cdr spec))
                       (when (second spec) (setf (%mc-order mc) (second spec))))
                   mc))
          (t (error "Unknown method combination ~S." name)))))

;;; The :ARGUMENTS lambda list of a long-form method combination (CLHS 7.6.6.4): its variables, in
;;; order (supplied-p variables after theirs), and the forms they name for a generic function:
;;; arguments the generic function does not take read as NIL or the default

(eval-when (:compile-toplevel)
  (defun mc-argument-variables (lambda-list)
    "Collect host expansion variables for :ARGUMENTS, including supplied-p parameters in order."
    (let ((state :required) (variables '()))
      (dolist (p lambda-list (nreverse variables))
        (cond ((member p '(&optional &rest &body &key &whole &aux))
               (setq state (if (eq p '&body) '&rest p)))
              ((eq p '&allow-other-keys))
              ((member state '(:required &rest &whole))
               (push (if (consp p) (car p) p) variables)
               (when (eq state '&whole) (setq state :required)))
              ((eq state '&key)
               (let ((spec (if (consp p) (car p) p)))
                 (push (if (consp spec) (second spec) spec) variables)
                 (when (and (consp p) (third p)) (push (third p) variables))))
              (t (push (if (consp p) (car p) p) variables)
                 (when (and (consp p) (eq state '&optional) (third p)) (push (third p) variables))))))))
(defun mc-argument-variables (lambda-list)
  "List target method combination variables with each supplied-p name after its parameter."
  (let ((state :required) (variables '()))
    (dolist (p lambda-list (nreverse variables))
      (cond ((member p '(&optional &rest &body &key &whole &aux))
             (setq state (if (eq p '&body) '&rest p)))
            ((eq p '&allow-other-keys))
            ((member state '(:required &rest &whole))
             (push (if (consp p) (car p) p) variables)
             (when (eq state '&whole) (setq state :required)))
            ((eq state '&key)
             (let ((spec (if (consp p) (car p) p)))
               (push (if (consp spec) (second spec) spec) variables)
               (when (and (consp p) (third p)) (push (third p) variables))))
            (t (push (if (consp p) (car p) p) variables)
               (when (and (consp p) (eq state '&optional) (third p)) (push (third p) variables)))))))

(defun mc-argument-forms (gf lambda-list)
  "Build forms for reading :ARGUMENTS variables from GF's call arguments and defaults."
  (let* ((gf-lambda-list (%gf-lambda-list gf))
         (required (required-count gf-lambda-list))
         (optional (let ((tail (cdr (member '&optional gf-lambda-list))))
                     (or (position-if (lambda (x) (member x lambda-list-keywords)) tail) (length tail))))
         (more (+ required optional))
         (state :required) (i 0) (j 0) (forms '()))
    (dolist (p lambda-list (nreverse forms))
      (cond ((member p '(&optional &rest &body &key &whole &aux))
             (setq state (if (eq p '&body) '&rest p)))
            ((eq p '&allow-other-keys))
            ((eq state '&whole) (push 'effective-method-arguments forms) (setq state :required))
            ((eq state :required)
             (push (if (< i required) `(nth ,i effective-method-arguments) nil) forms)
             (setq i (+ i 1)))
            ((eq state '&optional)
             (let ((default (and (consp p) (second p))) (supplied (and (consp p) (third p))))
               (if (< j optional)
                   (let ((index (+ required j)))
                     (push `(if (nthcdr ,index effective-method-arguments) (nth ,index effective-method-arguments) ,default) forms)
                     (when supplied (push `(if (nthcdr ,index effective-method-arguments) t nil) forms)))
                   (progn (push default forms) (when supplied (push nil forms))))
               (setq j (+ j 1))))
            ((eq state '&rest) (push `(nthcdr ,more effective-method-arguments) forms))
            ((eq state '&key)
             (let* ((spec (if (consp p) (car p) p))
                    (key (if (consp spec) (car spec) (intern (symbol-name spec) "KEYWORD")))
                    (default (and (consp p) (second p))) (supplied (and (consp p) (third p))))
               (push `(getf (nthcdr ,more effective-method-arguments) ',key ,default) forms)
               (when supplied (push `(if (get-properties (nthcdr ,more effective-method-arguments) '(,key)) t nil) forms))))
            (t (push (and (consp p) (second p)) forms))))))

(defmacro define-method-combination (name &rest options)
  "Register a short operator combination or a long form that groups methods and builds a form."
  (if (and options (listp (first options)))
      ;; long form (CLHS 7.6.6.4): NAME LAMBDA-LIST (METHOD-GROUP-SPECIFIER*) [(:ARGUMENTS . LL)]
      ;; [(:GENERIC-FUNCTION VAR)] DECLARATION* FORM*
      (let* ((lambda-list (first options))
             (groups (second options))
             (body (cddr options))
             (arguments nil) (gf-var nil))
        (do () ((not (and (consp (car body)) (member (caar body) '(:arguments :generic-function)))))
          (if (eq (caar body) :arguments) (setq arguments (cdar body)) (setq gf-var (cadar body)))
          (pop body))
        (let ((argument-variables (mc-argument-variables arguments))
              (body-parts (multiple-value-list (split-body body t)))
              (group-specs
                (mapcar (lambda (g)
                          (let ((rest (cdr g)) (patterns '()))
                            (do () ((or (null rest) (keywordp (car rest))))
                              (push (pop rest) patterns))
                            (setq patterns (nreverse patterns))
                            `(list ',(car g)
                                   ,(if (and (= (length patterns) 1) (symbolp (car patterns)) (car patterns)
                                             (not (eq (car patterns) '*)))
                                        `(function ,(car patterns))
                                        `',patterns)
                                   ,(getf rest :order :most-specific-first)
                                   ,(getf rest :required nil))))
                        groups)))
          `(progn
             (push (cons ',name
                         (let ((mc (new-method-combination ',name nil nil :most-specific-first)))
                           (setf (%mc-function mc)
                                 (lambda (%gf %methods %options)
                                   (declare (ignorable %gf))
                                   (apply (lambda ,lambda-list
                                            (let (,@(when gf-var `((,gf-var %gf))))
                                              ;; each :ARGUMENTS variable names the form that reads that argument
                                              (destructuring-bind ,argument-variables
                                                  (mc-argument-forms %gf ',arguments)
                                                (destructuring-bind ,(mapcar #'car groups)
                                                    (partition-methods %methods (list ,@group-specs))
                                                  ,@(first body-parts) ,@(second body-parts)))))
                                          %options)))
                           mc))
                   *method-combinations*)
             ,@(documentation-forms name (third body-parts) 'method-combination)
             ',name)))
      (let ((operator (getf options :operator name))
            (identity (getf options :identity-with-one-argument nil)))
        `(progn (push (cons ',name (new-method-combination ',name ',operator ',identity :most-specific-first))
                      *method-combinations*)
                ,@(documentation-forms name (getf options :documentation) 'method-combination)
                ',name))))

(defun qualifier-pattern-match? (pattern qualifiers)
  "Match method qualifiers, allowing * to stand for a single item or the remaining tail."
  (cond ((eq pattern '*) t)
        ((null pattern) (null qualifiers))
        ((and (consp pattern) (consp qualifiers))
         (and (or (eq (car pattern) '*) (equal (car pattern) (car qualifiers)))
              (qualifier-pattern-match? (cdr pattern) (cdr qualifiers))))
        (t nil)))

(defun partition-methods (methods specs)
  "Assign each method to its first matching group in SPECS and order each group as requested.
Signal an error for an unmatched method or an empty required group."
  (let ((groups (make-list (length specs))))
    (dolist (m methods)
      (let ((q (%method-qualifiers m)) (i 0))
        (unless (dolist (spec specs nil)
                  (when (if (functionp (second spec))
                            (funcall (second spec) q)
                            (some (lambda (p) (qualifier-pattern-match? p q)) (second spec)))
                    (push m (nth i groups))
                    (return t))
                  (setq i (+ i 1)))
          (invalid-method-error m "The qualifiers ~S match no method group." q))))
    (let ((i 0))
      (mapcar (lambda (spec)
                (let ((group (nreverse (nth i groups))))
                  (setq i (+ i 1))
                  (when (and (fourth spec) (null group))
                    (method-combination-error "No methods in the required group ~S." (first spec)))
                  (if (eq (third spec) :most-specific-last) (reverse group) group)))
              specs))))

(defun invalid-method-error (method format-control &rest arguments)
  "Signal an error naming METHOD and formatting the reason it is invalid."
  (error "Invalid method ~S: ~?" method format-control arguments))

(defun method-combination-error (format-control &rest arguments)
  "Signal a method combination error using FORMAT-CONTROL and ARGUMENTS."
  (error "Method combination error: ~?" format-control arguments))

(defun materialize-method (m)
  "Turn a MAKE-METHOD form into a closure and leave other method designators unchanged."
  (if (and (consp m) (eq (car m) 'make-method)) (emf-closure (second m)) m))

(defun call-method-expansion (method next)
  "Expand CALL-METHOD with the effective method's argument list and materialized next methods."
  (list 'invoke-method (list 'quote (materialize-method method)) 'effective-method-arguments
        (list 'quote (mapcar #'materialize-method next))))

(defun emf-closure (form)
  "A function of the argument list that evaluates the effective method FORM."
  (eval `(lambda (effective-method-arguments)
           (declare (ignorable effective-method-arguments))
           (macrolet ((call-method (method &optional next) (call-method-expansion method next))
                      (make-method (form) (list 'quote (emf-closure form))))
             ,form))))

(dolist (op '(progn and or list append nconc max min +))
  (push (cons op (new-method-combination op op (member op '(progn and or max min +)) :most-specific-first))
        *method-combinations*))

(defun build-effective-method (gf methods)
  "Build the combined callable for METHODS, falling back to NO-APPLICABLE-METHOD if empty."
  (if (null methods)
      (lambda (args) (apply #'no-applicable-method gf args))
      (let ((mc (%gf-method-combination gf)))
        (cond ((eq (%mc-name mc) 'standard) (standard-effective-method gf methods))
              ((%mc-function mc) (emf-closure (funcall (%mc-function mc) gf methods (%mc-options mc))))
              (t (operator-effective-method gf mc methods))))))

(defun standard-method-groups (methods)
  "Return around, before, primary and after lists in call order, rejecting invalid qualifiers."
  ;; (values around before primary after), AFTER least specific first
  (let ((around '()) (before '()) (primary '()) (after '()))
    (dolist (m methods)
      (let ((q (%method-qualifiers m)))
        (cond ((null q) (push m primary))
              ((equal q '(:around)) (push m around))
              ((equal q '(:before)) (push m before))
              ((equal q '(:after)) (push m after))
              (t (invalid-method-error m "The qualifiers ~S are not valid for standard method combination." q)))))
    (values (nreverse around) (nreverse before) (nreverse primary) after)))

(defun standard-effective-method (gf methods)
  "Build a standard effective method preserving the primary values across after methods."
  (multiple-value-bind (around before primary after) (standard-method-groups methods)
    (when (null primary)
      (return-from standard-effective-method
        (lambda (args) (declare (ignore args))
          (error "No primary method for ~S." (%gf-name gf)))))
    ;; the primary method is a tail call unless :AFTER methods follow it (D46)
    (let ((main (cond ((and (null before) (null after))
                       (lambda (args) (invoke-method (car primary) args (cdr primary))))
                      ((null after)
                       (lambda (args)
                         (dolist (m before) (invoke-method m args nil))
                         (invoke-method (car primary) args (cdr primary))))
                      (t (lambda (args)
                           (dolist (m before) (invoke-method m args nil))
                           (multiple-value-prog1 (invoke-method (car primary) args (cdr primary))
                             (dolist (m after) (invoke-method m args nil))))))))
      (if around
          (lambda (args) (invoke-method (car around) args (append (cdr around) (list main))))
          main))))

(defun operator-method-groups (mc methods)
  "Return around methods and operator-qualified primaries in the requested order."
  ;; (values around primary)
  (let ((around '()) (primary '()))
    (dolist (m methods)
      (let ((q (%method-qualifiers m)))
        (cond ((equal q '(:around)) (push m around))
              ((equal q (list (%mc-name mc))) (push m primary))
              (t (invalid-method-error m "The qualifiers ~S are not valid for ~S method combination." q (%mc-name mc))))))
    (setq around (nreverse around) primary (nreverse primary))
    (values around (if (eq (%mc-order mc) :most-specific-last) (reverse primary) primary))))

(defun operator-effective-method (gf mc methods)
  "Build a short-form effective method with around methods and the optional identity shortcut."
  (multiple-value-bind (around primary) (operator-method-groups mc methods)
    (when (null primary)
      (return-from operator-effective-method
        (lambda (args) (declare (ignore args)) (error "No primary method for ~S." (%gf-name gf)))))
    (let* ((operator (%mc-operator mc))
           (main (if (and (null (cdr primary)) (%mc-identity mc))
                     (lambda (args) (invoke-method (car primary) args nil))
                     (lambda (args) (combine-operator operator primary args)))))
      (if around
          (lambda (args) (invoke-method (car around) args (append (cdr around) (list main))))
          main))))

(defun combine-operator (operator methods args)
  "Combine method results by OPERATOR, handling PROGN, AND and OR without eager evaluation."
  ;; PROGN, AND and OR call their last method as a tail call, and return all its values (D46)
  (case operator
    ((progn) (combine-progn methods args))
    ((and) (combine-and methods args))
    ((or) (combine-or methods args))
    (t (apply (fdefinition operator) (mapcar (lambda (m) (invoke-method m args nil)) methods)))))

(defun combine-progn (methods args)
  "Run METHODS sequentially and return all values from the last method."
  (if (cdr methods)
      (progn (invoke-method (car methods) args nil) (combine-progn (cdr methods) args))
      (invoke-method (car methods) args nil)))

(defun combine-and (methods args)
  "Stop on a false result or return all values of the last method."
  (if (cdr methods)
      (if (invoke-method (car methods) args nil) (combine-and (cdr methods) args) nil)
      (invoke-method (car methods) args nil)))

(defun combine-or (methods args)
  "Stop at the first true primary value or return all values from the final method."
  (if (cdr methods)
      (or (invoke-method (car methods) args nil) (combine-or (cdr methods) args))
      (invoke-method (car methods) args nil)))

(defun effective-method-form (gf mc methods)
  "Construct the effective method form for GF using MC and the applicable METHODS."
  ;; the standard COMPUTE-EFFECTIVE-METHOD: a form of CALL-METHOD and MAKE-METHOD
  (cond ((eq (%mc-name mc) 'standard)
         (multiple-value-bind (around before primary after) (standard-method-groups methods)
           (if (null primary)
               `(error "No primary method for ~S." ',(%gf-name gf))
               (let ((main (cond ((and (null before) (null after))
                                  `(call-method ,(car primary) ,(cdr primary)))
                                 ((null after)
                                  `(progn ,@(mapcar (lambda (m) `(call-method ,m)) before)
                                          (call-method ,(car primary) ,(cdr primary))))
                                 (t
                               `(multiple-value-prog1
                                    (progn ,@(mapcar (lambda (m) `(call-method ,m)) before)
                                           (call-method ,(car primary) ,(cdr primary)))
                                  ,@(mapcar (lambda (m) `(call-method ,m)) after))))))
                 (if around
                     `(call-method ,(car around) (,@(cdr around) (make-method ,main)))
                     main)))))
        ((%mc-function mc) (funcall (%mc-function mc) gf methods (%mc-options mc)))
        (t (multiple-value-bind (around primary) (operator-method-groups mc methods)
             (if (null primary)
                 `(error "No primary method for ~S." ',(%gf-name gf))
                 (let ((main (if (and (null (cdr primary)) (%mc-identity mc))
                                 `(call-method ,(car primary))
                                 `(,(%mc-operator mc) ,@(mapcar (lambda (m) `(call-method ,m)) primary)))))
                   (if around
                       `(call-method ,(car around) (,@(cdr around) (make-method ,main)))
                       main)))))))

;;; ---- dependents (AMOP 5.4.8)

(defun update-dependents (metaobject &rest initargs)
  "Notify each registered class or generic function dependent of the supplied change."
  (dolist (d (if (gf-object? metaobject) (%gf-dependents metaobject) (%class-dependents metaobject)))
    (apply #'update-dependent metaobject d initargs)))

