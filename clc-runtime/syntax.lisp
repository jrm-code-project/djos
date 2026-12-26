;;; -*- mode: lisp; -*-
;;; What the evaluator (eval.lisp) and the compiler (clc-convert.lisp) must agree on (D223): which special forms are
;;; malformed, what declarations say, and the checks of declared types.  The host loads this file too, for the
;;; compiler, so it uses nothing of the runtime but standard Common Lisp.

(in-package "DJOS-SYSTEM")

;;; ---- malformed code
;;;
;;; The functions called ...-PROBLEM return NIL, or a string that says what is wrong.  CONSTANT? is a predicate of
;;; symbols, true of one that no code may bind or assign: the evaluator and the compiler know different constants.

(defun proper-length (x)
  "The length of the proper list X, or NIL if X is anything else."
  (do ((tail x (cdr tail)) (n 0 (+ n 1))) ((atom tail) (if (null tail) n nil))))

(defun variable-problem (name constant?)
  "What keeps NAME from being bound or assigned as a variable."
  (cond ((not (symbolp name)) (format nil "~S is not the name of a variable" name))
        ((funcall constant? name) (format nil "~S is a constant and cannot be bound or assigned" name))
        (t nil)))

(defun repetition-problem (names)
  "What is wrong with NAMES if one is there twice."
  (do ((tail names (cdr tail))) ((null tail) nil)
    (when (member (car tail) (cdr tail) :test #'equal)
      (return (format nil "~S occurs more than once" (car tail))))))

(defun binding-problem (binding constant?)
  "What is wrong with one BINDING of a LET."
  (cond ((atom binding) (variable-problem binding constant?))
        ((member (proper-length binding) '(1 2)) (variable-problem (car binding) constant?))
        (t (format nil "~S is not a binding, NAME or (NAME VALUE)" binding))))

(defun bindings-problem (bindings sequential? constant?)
  "What is wrong with the BINDINGS of a LET, or of a LET* if SEQUENTIAL?, which may bind a name again."
  (if (null (proper-length bindings))
      (format nil "~S is not a list of bindings" bindings)
      (or (dolist (binding bindings nil)
            (let ((problem (binding-problem binding constant?))) (when problem (return problem))))
          (and (not sequential?) (cdr bindings)
               (repetition-problem (mapcar (lambda (binding) (if (consp binding) (car binding) binding)) bindings))))))

(defun lambda-list-problem (lambda-list constant?)
  "What is wrong with an ordinary LAMBDA-LIST."
  (let ((names '()) (state 0) (rest? nil))
    (labels ((wrong (control &rest arguments)
               (return-from lambda-list-problem (format nil "~? in the lambda list ~S" control arguments lambda-list)))
             (parameter (name)
               (let ((problem (variable-problem name constant?)))
                 (when problem (wrong "~A" problem))
                 (when (member name names :test #'eq) (wrong "~S occurs more than once" name))
                 (push name names)))
             ;; &OPTIONAL and &KEY: NAME or (NAME [INIT [SUPPLIED?]]), where &KEY's name may be (KEYWORD NAME)
             (parameter-with-default (item key?)
               (cond ((atom item) (parameter item))
                     ((not (member (proper-length item) '(1 2 3))) (wrong "~S is not a parameter" item))
                     (t (let ((name (car item)))
                          (cond ((atom name) (parameter name))
                                ((and key? (eql (proper-length name) 2) (symbolp (car name))) (parameter (second name)))
                                (t (wrong "~S is not a parameter" item))))
                        (when (cddr item) (parameter (third item)))))))
      (unless (proper-length lambda-list)
        (return-from lambda-list-problem (format nil "~S is not a lambda list" lambda-list)))
      (dolist (item lambda-list)
        (let ((next (case item
                      (&optional 1) ((&rest &body) 2) (&key 3) (&allow-other-keys 4) (&aux 5)
                      ((&whole &environment) 0) (t nil))))
          (cond (next
                 (when (or (<= next state) (and (= next 4) (/= state 3)) (and (= state 2) (not rest?)))
                   (wrong "~S is misplaced" item))
                 (setq state next))
                (t (case state
                     (0 (parameter item))
                     (1 (parameter-with-default item nil))
                     (2 (when rest? (wrong "~S follows the &REST parameter" item))
                        (parameter item)
                        (setq rest? t))
                     (3 (parameter-with-default item t))
                     (4 (wrong "~S follows &ALLOW-OTHER-KEYS" item))
                     ;; bound one after the other like LET*'s, so a name may come back
                     (5 (let ((problem (binding-problem item constant?))) (when problem (wrong "~A" problem)))))))))
      (when (and (= state 2) (not rest?)) (wrong "&REST has no parameter"))
      nil)))

(defun declarations-problem (body documentation-allowed?)
  "What is wrong with the declarations BODY begins with."
  (do ((tail body (cdr tail))) ((atom tail) nil)
    (let ((form (car tail)))
      (cond ((and (consp form) (eq (car form) 'declare))
             (unless (proper-length form) (return (format nil "~S is not a list" form)))
             (dolist (specifier (cdr form))
               (unless (and (consp specifier) (proper-length specifier)
                            (or (not (member (car specifier) '(type ftype))) (cdr specifier))
                            (or (not (eq (car specifier) 'special)) (every #'symbolp (cdr specifier))))
                 (return-from declarations-problem (format nil "~S is not a declaration" specifier)))))
            ((and documentation-allowed? (stringp form)) nil)
            (t (return nil))))))

(defun function-name? (x)
  "Is X a symbol or a list (SETF symbol)?"
  (or (symbolp x) (and (eql (proper-length x) 2) (eq (car x) 'setf) (symbolp (second x)))))

(defun lambda-problem (lambda-list-and-body constant?)
  "What is wrong with what follows LAMBDA, or the name in a definition."
  (if (not (consp lambda-list-and-body))
      "a lambda list is missing"
      (or (lambda-list-problem (car lambda-list-and-body) constant?)
          (declarations-problem (cdr lambda-list-and-body) t))))

(defun definitions-problem (definitions macros? constant?)
  "What is wrong with the DEFINITIONS of a FLET or LABELS, or of a MACROLET if MACROS?.  A name may be there twice, as in
SBCL."
  (if (null (proper-length definitions))
      (format nil "~S is not a list of definitions" definitions)
      (dolist (definition definitions nil)
        (let ((problem (cond ((or (null (proper-length definition)) (null (cdr definition))
                                  (not (if macros? (symbolp (car definition)) (function-name? (car definition)))))
                              (format nil "~S is not a definition, (NAME LAMBDA-LIST . BODY)" definition))
                             (macros? nil)
                             (t (lambda-problem (cdr definition) constant?)))))
          (when problem (return problem))))))

(defun lambda-expression? (x)
  "Is X a list headed by LAMBDA?"
  (and (consp x) (eq (car x) 'lambda)))

(defun form-problem (form constant?)
  "What is malformed in the compound FORM itself, not in the forms inside it: a string, or NIL.  Forms of macros are the
macros' to check."
  (let ((length (proper-length form)) (operator (car form)))
    (flet ((operands (low high)
             (let ((count (- length 1)))
               (if (and (<= low count) (or (null high) (<= count high)))
                   nil
                   (format nil "~D operand~:P where ~A" count
                           (cond ((null high) (format nil "at least ~D must be" low))
                                 ((= low high) (format nil "~D must be" low))
                                 (t (format nil "~D to ~D may be" low high))))))))
      (cond
        ((null length) "it is a dotted list")
        ((not (symbolp operator))
         (if (lambda-expression? operator)
             (lambda-problem (cdr operator) constant?)
             (format nil "~S is neither an operator nor a lambda expression" operator)))
        (t
         (case operator
           (if (operands 2 3))
           (quote (operands 1 1))
           ;; the host's packages have a LET of their own
           ((let cl:let)
            (let ((bindings (second form)))
              (cond ((operands 1 nil))
                    ;; the named form: (LET NAME ((VARIABLE VALUE) ...) . BODY)
                    ((and bindings (symbolp bindings))
                     (or (operands 2 nil) (variable-problem bindings constant?)
                         (bindings-problem (third form) nil constant?)))
                    (t (or (bindings-problem bindings nil constant?) (declarations-problem (cddr form) nil))))))
           (let* (or (operands 1 nil) (bindings-problem (second form) t constant?) (declarations-problem (cddr form) nil)))
           (setq (if (evenp length)
                     "a variable has no value"
                     (do ((tail (cdr form) (cddr tail))) ((null tail) nil)
                       (let ((problem (variable-problem (car tail) constant?))) (when problem (return problem))))))
           (function
            (let ((name (second form)))
              (cond ((operands 1 1))
                    ((lambda-expression? name) (lambda-problem (cdr name) constant?))
                    ((and (consp name) (eq (car name) 'named-lambda)) (lambda-problem (cddr name) constant?))
                    ((function-name? name) nil)
                    (t (format nil "~S is not the name of a function" name)))))
           (lambda (lambda-problem (cdr form) constant?))
           (multiple-value-bind
            (or (operands 2 nil)
                (if (proper-length (second form)) nil (format nil "~S is not a list of variables" (second form)))
                (dolist (name (second form) nil)
                  (let ((problem (variable-problem name constant?))) (when problem (return problem))))
                (repetition-problem (second form))
                (declarations-problem (cdddr form) nil)))
           (block (or (operands 1 nil) (if (symbolp (second form)) nil (format nil "~S is not the name of a block" (second form)))))
           (return-from (operands 1 2))
           (tagbody
            ;; NIL may stand in a body many times without being meant as a tag
            (repetition-problem (remove-if-not (lambda (item) (or (integerp item) (and item (symbolp item)))) (cdr form))))
           (go (or (operands 1 1)
                   (if (or (symbolp (second form)) (integerp (second form))) nil (format nil "~S is not a tag" (second form)))))
           ((flet labels) (or (operands 1 nil) (definitions-problem (second form) nil constant?) (declarations-problem (cddr form) nil)))
           (macrolet (or (operands 1 nil) (definitions-problem (second form) t constant?) (declarations-problem (cddr form) nil)))
           (symbol-macrolet
            (or (operands 1 nil)
                (if (and (proper-length (second form))
                         (every (lambda (definition) (and (eql (proper-length definition) 2) (symbolp (car definition)))) (second form)))
                    nil
                    (format nil "~S is not a list of (NAME EXPANSION)" (second form)))
                (declarations-problem (cddr form) nil)))
           (locally (declarations-problem (cdr form) nil))
           (the (operands 2 2))
           (eval-when
            (or (operands 1 nil)
                (if (and (proper-length (second form))
                         (every (lambda (situation)
                                  (member situation '(:compile-toplevel :load-toplevel :execute compile load eval)))
                                (second form)))
                    nil
                    (format nil "~S is not a list of situations" (second form)))))
           (load-time-value (operands 1 2))
           (progv (operands 2 nil))
           ((catch unwind-protect multiple-value-call multiple-value-prog1) (operands 1 nil))
           (throw (operands 2 2))
           (declare "a declaration is not a form, and is allowed only at the start of certain bodies")
           (t nil)))))))

;;; ---- what declarations say.  SPECIFIERS is a list of declaration specifiers, DECLARE itself taken off.

(defun declared-quality (quality specifiers)
  "The value, 0 to 3, that SPECIFIERS give the OPTIMIZE QUALITY, or NIL."
  (dolist (specifier specifiers nil)
    (when (and (consp specifier) (eq (car specifier) 'optimize))
      (dolist (item (cdr specifier))
        (cond ((eq item quality) (return-from declared-quality 3))
              ((and (consp item) (eq (car item) quality) (member (second item) '(0 1 2 3)))
               (return-from declared-quality (second item))))))))

(defun declared-type (name specifiers)
  "The type SPECIFIERS declare the variable NAME to have, several being joined by AND, or T."
  (let ((types '()))
    (dolist (specifier specifiers)
      (when (consp specifier)
        (case (car specifier)
          (type (when (member name (cddr specifier) :test #'eq) (push (second specifier) types)))
          ((special ignore ignorable optimize inline notinline ftype dynamic-extent declaration) nil)
          ;; a type itself, or a declaration nobody here knows, which CHECK-DECLARED-TYPE lets pass
          (t (when (member name (cdr specifier) :test #'eq) (push (car specifier) types))))))
    (cond ((null types) t) ((null (cdr types)) (car types)) (t (cons 'and (reverse types))))))

;;; ---- the checks at safety 3

(defun testable-type (type)
  "TYPE, as it may be declared, as TYPEP takes it: a function type with its arguments is just FUNCTION."
  (cond ((atom type) (if (eq type '*) t type))
        ((eq (car type) 'function) 'function)
        ((member (car type) '(and or cons)) (cons (car type) (mapcar #'testable-type (cdr type))))
        (t type)))

(defun check-declared-type (value type)
  "Return VALUE, or signal a TYPE-ERROR if it is not of the declared TYPE.  A type that is not defined checks nothing."
  (if (or (eq type t)
          (handler-case (typep value (testable-type type)) (error () t)))
      value
      (error 'type-error :datum value :expected-type type)))

(defun check-declared-values (type &rest values)
  "Return VALUES, or signal a TYPE-ERROR if they are not as (THE TYPE ...) says.  Those beyond TYPE's are not checked,
and a missing one is NIL."
  (if (and (consp type) (eq (car type) 'values))
      (let ((rest nil) (state :required) (remaining values))
        (dolist (item (cdr type))
          (cond ((member item '(&optional &rest &allow-other-keys)) (setq state item))
                ((eq state '&rest) (setq rest (list item)))
                ((or remaining (eq state :required))
                 (check-declared-type (car remaining) item)
                 (setq remaining (cdr remaining)))))
        (when rest (dolist (value remaining) (check-declared-type value (car rest)))))
      (check-declared-type (car values) type))
  (values-list values))
