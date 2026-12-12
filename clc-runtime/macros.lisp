;;; -*- mode: lisp; -*-
;;; The standard macros of Common Lisp (CLHS), as source for CLC.  While cross-compiling, CLC
;;; expands them with the host: their bodies, and the helpers in EVAL-WHEN (:COMPILE-TOPLEVEL),
;;; run on the host and may use only standard CL there.

(in-package "DJOS-SYSTEM")

(eval-when (:compile-toplevel)
  (defun %parse-body (body &optional doc-allowed)
    (let ((decls '()) (doc nil))
      (do () (nil)
        (cond ((and (consp (first body)) (eq (car (first body)) 'declare))
               (push (pop body) decls))
              ((and doc-allowed (stringp (first body)) (rest body) (null doc))
               (setf doc (pop body)))
              (t (return (values (nreverse decls) body doc)))))))
  (defun %symbolicate (&rest parts)
    (intern (apply #'concatenate 'string (mapcar #'string parts))))
  (defun %literal-key-clauses (clauses)
    ;; ECASE and CCASE clauses for CASE: a key T or OTHERWISE is a key
    (mapcar (lambda (c) (if (member (first c) '(t otherwise)) (cons (list (first c)) (rest c)) c)) clauses))
  (defun %body-in-block (name body)
    ;; BODY's declarations, then its forms in a block NAME
    (multiple-value-bind (decls forms) (%parse-body body)
      `(,@decls (block ,name ,@forms)))))

;;; ---- control

(defmacro when (test &body body) `(if ,test (progn ,@body) nil))
(defmacro unless (test &body body) `(if ,test nil (progn ,@body)))

(defmacro and (&rest forms)
  (cond ((null forms) t)
        ((null (rest forms)) (first forms))
        (t `(if ,(first forms) (and ,@(rest forms)) nil))))

(defmacro or (&rest forms)
  (cond ((null forms) nil)
        ((null (rest forms)) (first forms))
        (t (let ((g (gensym "OR")))
             `(let ((,g ,(first forms))) (if ,g ,g (or ,@(rest forms))))))))

(defmacro cond (&rest clauses)
  (if (null clauses)
      nil
      (let ((clause (first clauses)))
        (if (rest clause)
            `(if ,(first clause) (progn ,@(rest clause)) (cond ,@(rest clauses)))
            `(or ,(first clause) (cond ,@(rest clauses)))))))

(defmacro return (&optional value) `(return-from nil ,value))

(defmacro prog1 (first &body body)
  (let ((g (gensym "PROG1"))) `(let ((,g ,first)) ,@body ,g)))

(defmacro prog2 (first second &body body) `(progn ,first (prog1 ,second ,@body)))

(defmacro prog (bindings &body body)
  (multiple-value-bind (decls forms) (%parse-body body)
    `(block nil (let ,bindings ,@decls (tagbody ,@forms)))))

(defmacro prog* (bindings &body body)
  (multiple-value-bind (decls forms) (%parse-body body)
    `(block nil (let* ,bindings ,@decls (tagbody ,@forms)))))

(defmacro case (key &body clauses)
  (let ((k (gensym "KEY")))
    `(let ((,k ,key))
       (cond ,@(mapcar (lambda (clause)
                         (let ((keys (first clause)))
                           (cond ((member keys '(t otherwise)) `(t ,@(or (rest clause) '(nil))))
                                 ((listp keys) `((or ,@(mapcar (lambda (x) `(eql ,k ',x)) keys)) ,@(or (rest clause) '(nil))))
                                 (t `((eql ,k ',keys) ,@(or (rest clause) '(nil)))))))
                       clauses)))))

(defmacro ecase (key &body clauses)
  ;; T and OTHERWISE are keys here, not catch-all clauses
  (let ((k (gensym "KEY")))
    `(let ((,k ,key))
       (case ,k ,@(%literal-key-clauses clauses)
         (t (%case-failure ,k ',(mapcan (lambda (c) (if (listp (first c)) (copy-list (first c)) (list (first c))))
                                         clauses)))))))

(defmacro ccase (keyplace &body clauses)
  ;; the STORE-VALUE restart sets KEYPLACE and tries again
  (let ((top (gensym "CCASE")) (v (gensym "V")))
    `(block ,top
       (do () (nil)
         (restart-case
             (return-from ,top
               (case ,keyplace ,@(%literal-key-clauses clauses)
                 (t (%case-failure ,keyplace
                                   ',(mapcan (lambda (c)
                                               (if (listp (first c)) (copy-list (first c)) (list (first c))))
                                             clauses)))))
           (store-value (,v)
             :report (lambda (s) (format s "Supply a new value for ~S." ',keyplace))
             :interactive (lambda () (list (eval (read *query-io*))))
             (setf ,keyplace ,v)))))))

(defmacro typecase (key &body clauses)
  (let ((k (gensym "KEY")))
    `(let ((,k ,key))
       (cond ,@(mapcar (lambda (clause)
                         (if (member (first clause) '(t otherwise))
                             `(t ,@(or (rest clause) '(nil)))
                             `((typep ,k ',(first clause)) ,@(or (rest clause) '(nil)))))
                       clauses)))))

(defmacro etypecase (key &body clauses)
  (let ((k (gensym "KEY")))
    `(let ((,k ,key))
       (typecase ,k ,@clauses
         (t (%etypecase-failure ,k '(or ,@(mapcar #'first clauses))))))))

(defmacro ctypecase (keyplace &body clauses)
  (let ((top (gensym "CTYPECASE")) (v (gensym "V")))
    `(block ,top
       (do () (nil)
         (restart-case
             (return-from ,top
               (typecase ,keyplace ,@clauses
                 (t (%etypecase-failure ,keyplace '(or ,@(mapcar #'first clauses))))))
           (store-value (,v)
             :report (lambda (s) (format s "Supply a new value for ~S." ',keyplace))
             :interactive (lambda () (list (eval (read *query-io*))))
             (setf ,keyplace ,v)))))))

;;; ---- iteration

(defmacro do (bindings (end-test &rest result) &body body)
  (multiple-value-bind (decls forms) (%parse-body body)
    (let ((top (gensym "DO")) (test (gensym "TEST")))
      `(block nil
         (let ,(mapcar (lambda (b) (if (consp b) (list (first b) (second b)) b)) bindings)
           ,@decls
           (tagbody
              ,top
              (if ,end-test (go ,test) nil)
              ,@forms
              (psetq ,@(mapcan (lambda (b) (when (and (consp b) (cddr b)) (list (first b) (third b)))) bindings))
              (go ,top)
              ,test)
           (return-from nil (progn ,@result)))))))

(defmacro do* (bindings (end-test &rest result) &body body)
  (multiple-value-bind (decls forms) (%parse-body body)
    (let ((top (gensym "DO")) (test (gensym "TEST")))
      `(block nil
         (let* ,(mapcar (lambda (b) (if (consp b) (list (first b) (second b)) b)) bindings)
           ,@decls
           (tagbody
              ,top
              (if ,end-test (go ,test) nil)
              ,@forms
              (setq ,@(mapcan (lambda (b) (when (and (consp b) (cddr b)) (list (first b) (third b)))) bindings))
              (go ,top)
              ,test)
           (return-from nil (progn ,@result)))))))

(defmacro dotimes ((var count &optional result) &body body)
  (multiple-value-bind (decls forms) (%parse-body body)
    (let ((n (gensym "COUNT")) (top (gensym "TOP")) (end (gensym "END")))
      `(block nil
         (let ((,n ,count) (,var 0))
           ,@decls
           (tagbody
              ,top
              (if (>= ,var ,n) (go ,end) nil)
              ,@forms
              (setq ,var (+ ,var 1))
              (go ,top)
              ,end)
           ,result)))))

(defmacro dolist ((var list &optional result) &body body)
  (multiple-value-bind (decls forms) (%parse-body body)
    (let ((tail (gensym "TAIL")) (top (gensym "TOP")) (end (gensym "END")))
      `(block nil
         (let ((,tail ,list))
           (tagbody
              ,top
              (if (endp ,tail) (go ,end) nil)
              (let ((,var (car ,tail)))
                ,@decls
                (tagbody ,@forms))
              (setq ,tail (cdr ,tail))
              (go ,top)
              ,end)
           ;; the body's declarations cover the result form too
           (let ((,var nil)) (declare (ignorable ,var)) ,@decls ,result))))))

(defmacro psetq (&rest pairs)
  ;; as PSETF: a variable may be a symbol macro
  `(psetf ,@pairs))

;;; ---- multiple values

(defmacro multiple-value-list (form) `(multiple-value-call #'list ,form))

(defmacro multiple-value-bind (vars form &body body)
  ;; CLHS makes this a macro, so it has a macro function; CLC's compiler and evaluator treat the
  ;; form directly and never expand it
  (let ((rest (gensym "REST")))
    `(multiple-value-call (lambda (&optional ,@vars &rest ,rest) (declare (ignore ,rest)) ,@body) ,form)))

(defmacro multiple-value-setq (vars form)
  ;; a variable may be a symbol macro, so as (SETF VALUES)
  (if vars
      `(values (setf (values ,@vars) ,form))
      `(values ,form)))

(defmacro nth-value (n form)
  `(nth ,n (multiple-value-list ,form)))

;;; ---- places

(eval-when (:compile-toplevel)
  (defvar *setf-expanders* (make-hash-table :test #'eq)
    "symbol -> function (args) returning the setter form given the new value variable")
  (defvar *setf-expansion-functions* (make-hash-table :test #'eq)
    "symbol -> function (place env) returning the five values of GET-SETF-EXPANSION (DEFINE-SETF-EXPANDER)")
  (defun %define-setf-expansion-function (name function)
    (setf (gethash name *setf-expansion-functions*) function))
  (defun %setf-expansion (place env)
    "Like GET-SETF-EXPANSION: temporaries, their values, the store variables, the storing form and
the accessing form."
    (cond ((and (consp place) (gethash (car place) *setf-expansion-functions*))
           (funcall (gethash (car place) *setf-expansion-functions*) place env))
          ((symbolp place)
           (multiple-value-bind (expansion expanded) (%macroexpand-1 place env)
             (if expanded
                 (%setf-expansion expansion env)
                 (let ((store (gensym "NEW")))
                   (values '() '() (list store) `(setq ,place ,store) place)))))
          ((and (consp place) (gethash (car place) *setf-expanders*))
           (let* ((temps (mapcar (lambda (a) (declare (ignore a)) (gensym "T")) (cdr place)))
                  (store (gensym "NEW")))
             (values temps (cdr place) (list store)
                     (funcall (gethash (car place) *setf-expanders*) temps store)
                     `(,(car place) ,@temps))))
          ((and (consp place) (eq (car place) 'the))
           (%setf-expansion (third place) env))
          ((and (consp place) (eq (car place) 'getf))
           (multiple-value-bind (temps vals stores setter getter) (%setf-expansion (second place) env)
             (let ((indicator (gensym "INDICATOR")) (default (gensym "DEFAULT")) (store (gensym "NEW")))
               (values (append temps (list indicator) (when (cdddr place) (list default)))
                       (append vals (list (third place)) (when (cdddr place) (list (fourth place))))
                       (list store)
                       `(let ((,(first stores) (%putf ,getter ,indicator ,store))) ,setter ,store)
                       `(getf ,getter ,indicator ,@(when (cdddr place) (list default)))))))
          ((and (consp place) (member (car place) '(ldb mask-field)))
           ;; (ldb bytespec place), (mask-field bytespec place): store into the integer PLACE holds
           (multiple-value-bind (temps vals stores setter getter) (%setf-expansion (third place) env)
             (let ((spec (gensym "BYTESPEC")) (store (gensym "NEW")))
               ;; the byte spec is evaluated before the place's subforms (left to right)
               (values (cons spec temps) (cons (second place) vals) (list store)
                       `(let ((,(first stores) (,(if (eq (car place) 'ldb) 'dpb 'deposit-field) ,store ,spec ,getter)))
                          ,setter ,store)
                       `(,(car place) ,spec ,getter)))))
          ((and (consp place) (eq (car place) 'apply) (consp (second place))
                (member (car (second place)) '(function quote)))
           ;; (apply #'f args...): CLHS 5.1.2.5
           (let* ((temps (mapcar (lambda (a) (declare (ignore a)) (gensym "T")) (cddr place)))
                  (store (gensym "NEW")) (f (second (second place))))
             (values temps (cddr place) (list store)
                     `(apply #'(setf ,f) ,store ,@temps)
                     `(apply #',f ,@temps))))
          ((and (consp place) (eq (car place) 'values))
           (let ((temps '()) (vals '()) (stores '()) (setters '()) (getters '()))
             ;; each subplace takes one value: its first store variable gets it, the others NIL
             (dolist (p (cdr place))
               (multiple-value-bind (ts vs ss setter getter) (%setf-expansion p env)
                 (let ((store (gensym "NEW")))
                   (setf temps (append temps ts) vals (append vals vs) stores (append stores (list store)))
                   (push `(let* ((,(first ss) ,store) ,@(mapcar #'list (rest ss))) (values ,setter)) setters)
                   (push getter getters))))
             (values temps vals stores `(values ,@(nreverse setters)) `(values ,@(nreverse getters)))))
          ((consp place)
           (multiple-value-bind (expansion expanded) (%macroexpand-1 place env)
             (if expanded
                 (%setf-expansion expansion env)
                 (let* ((temps (mapcar (lambda (a) (declare (ignore a)) (gensym "T")) (cdr place)))
                        (store (gensym "NEW")))
                   (values temps (cdr place) (list store)
                           `(funcall #'(setf ,(car place)) ,store ,@temps)
                           `(,(car place) ,@temps))))))
          (t (error "Not a place: ~S" place))))
  (defun %define-setter (name function)
    ;; replaces an earlier full expansion (long-form DEFSETF, DEFINE-SETF-EXPANDER)
    (remhash name *setf-expansion-functions*)
    (setf (gethash name *setf-expanders*) function))
  (defmacro %simple-setter (name (&rest args) store form)
    `(%define-setter ',name (lambda (temps ,store) (destructuring-bind ,args temps ,form))))
  (%simple-setter car (x) v `(progn (rplaca ,x ,v) ,v))
  (%simple-setter cdr (x) v `(progn (rplacd ,x ,v) ,v))
  (%simple-setter first (x) v `(progn (rplaca ,x ,v) ,v))
  (%simple-setter rest (x) v `(progn (rplacd ,x ,v) ,v))
  (%simple-setter caar (x) v `(progn (rplaca (car ,x) ,v) ,v))
  (%simple-setter cadr (x) v `(progn (rplaca (cdr ,x) ,v) ,v))
  (%simple-setter cdar (x) v `(progn (rplacd (car ,x) ,v) ,v))
  (%simple-setter cddr (x) v `(progn (rplacd (cdr ,x) ,v) ,v))
  (%simple-setter second (x) v `(progn (rplaca (cdr ,x) ,v) ,v))
  (%simple-setter third (x) v `(progn (rplaca (cddr ,x) ,v) ,v))
  (%simple-setter fourth (x) v `(progn (rplaca (nthcdr 3 ,x) ,v) ,v))
  (%simple-setter fifth (x) v `(progn (rplaca (nthcdr 4 ,x) ,v) ,v))
  (%simple-setter sixth (x) v `(progn (rplaca (nthcdr 5 ,x) ,v) ,v))
  (%simple-setter seventh (x) v `(progn (rplaca (nthcdr 6 ,x) ,v) ,v))
  (%simple-setter eighth (x) v `(progn (rplaca (nthcdr 7 ,x) ,v) ,v))
  (%simple-setter ninth (x) v `(progn (rplaca (nthcdr 8 ,x) ,v) ,v))
  (%simple-setter tenth (x) v `(progn (rplaca (nthcdr 9 ,x) ,v) ,v))
  (%simple-setter nth (n x) v `(progn (rplaca (nthcdr ,n ,x) ,v) ,v))
  (%simple-setter svref (x i) v `(%svset ,x ,i ,v))
  (%simple-setter schar (s i) v `(%set-schar ,s ,i ,v))
  (%simple-setter symbol-value (s) v `(set ,s ,v))
  (%simple-setter symbol-function (s) v `(%set-symbol-function ,s ,v))
  (%simple-setter fdefinition (s) v `(%set-fdefinition ,s ,v))
  (%simple-setter get (s indicator &optional default) v `(%put ,s ,indicator ,v)))

(defmacro setf (&rest pairs &environment env)
  (cond ((null pairs) nil)
        ((cddr pairs) `(progn ,@(do ((tail pairs (cddr tail))
                                     (forms '() (cons `(setf ,(first tail) ,(second tail)) forms)))
                                    ((atom tail) (nreverse forms)))))
        ((symbolp (first pairs))
         (multiple-value-bind (expansion expanded) (%macroexpand-1 (first pairs) env)
           (if expanded `(setf ,expansion ,(second pairs)) `(setq ,(first pairs) ,(second pairs)))))
        (t (multiple-value-bind (temps vals stores setter) (%setf-expansion (first pairs) env)
             `(let* (,@(mapcar #'list temps vals))
                (multiple-value-bind ,stores ,(second pairs)
                  ,setter))))))

(defmacro psetf (&rest pairs &environment env)
  (let ((bindings '()) (setters '()))
    (do ((tail pairs (cddr tail))) ((atom tail))
      (multiple-value-bind (temps vals stores setter) (%setf-expansion (first tail) env)
        (push (list (mapcar #'list temps vals) stores (second tail)) bindings)
        (push setter setters)))
    ;; each place's subforms, then its value, left to right; then all the stores
    (let ((form `(progn ,@(reverse setters) nil)))
      (dolist (b bindings form)
        (setf form `(let* ,(first b) (multiple-value-bind ,(second b) ,(third b) ,form)))))))

(defmacro %modify (place env function &rest args)
  (multiple-value-bind (temps vals stores setter getter) (%setf-expansion place env)
    `(let* (,@(mapcar #'list temps vals) (,(first stores) (,function ,getter ,@args)))
       ,setter)))

(defmacro incf (place &optional (delta 1) &environment env)
  (multiple-value-bind (temps vals stores setter getter) (%setf-expansion place env)
    ;; the place's subforms, then DELTA, then the place is read (CLHS 5.1.3)
    (let ((d (if (constantp delta) delta (gensym "DELTA"))))
      `(let* (,@(mapcar #'list temps vals) ,@(unless (eq d delta) `((,d ,delta))) (,(first stores) (+ ,getter ,d)))
         ,setter))))

(defmacro decf (place &optional (delta 1) &environment env)
  (multiple-value-bind (temps vals stores setter getter) (%setf-expansion place env)
    ;; the place's subforms, then DELTA, then the place is read (CLHS 5.1.3)
    (let ((d (if (constantp delta) delta (gensym "DELTA"))))
      `(let* (,@(mapcar #'list temps vals) ,@(unless (eq d delta) `((,d ,delta))) (,(first stores) (- ,getter ,d)))
         ,setter))))

(defmacro push (item place &environment env)
  (let ((g (gensym "ITEM")))
    (multiple-value-bind (temps vals stores setter getter) (%setf-expansion place env)
      `(let* ((,g ,item) ,@(mapcar #'list temps vals) (,(first stores) (cons ,g ,getter)))
         ,setter))))

(defmacro pushnew (item place &rest keys &environment env)
  (let ((g (gensym "ITEM")))
    (multiple-value-bind (temps vals stores setter getter) (%setf-expansion place env)
      `(let* ((,g ,item) ,@(mapcar #'list temps vals) (,(first stores) (adjoin ,g ,getter ,@keys)))
         ,setter))))

(defmacro pop (place &environment env)
  (let ((g (gensym "LIST")))
    (multiple-value-bind (temps vals stores setter getter) (%setf-expansion place env)
      `(let* (,@(mapcar #'list temps vals) (,g ,getter) (,(first stores) (cdr ,g)))
         ,setter
         (car ,g)))))

(defmacro rotatef (&rest places &environment env)
  (if (null (rest places))
      nil
      (let ((expansions (mapcar (lambda (p) (multiple-value-list (%setf-expansion p env))) places)))
        `(let* ,(mapcan (lambda (e) (mapcar #'list (first e) (second e))) expansions)
           (multiple-value-bind ,(third (first (last expansions))) ,(fifth (first expansions))
             ,@(mapcar (lambda (e next) `(multiple-value-bind ,(third e) ,(fifth next) ,(fourth e)))
                       expansions (rest expansions))
             ,(fourth (first (last expansions))))
           nil))))

(defmacro shiftf (&rest places-and-value &environment env)
  (let* ((places (butlast places-and-value))
         (value (first (last places-and-value)))
         (expansions (mapcar (lambda (p) (multiple-value-list (%setf-expansion p env))) places))
         (result (gensym "OLD")))
    `(let* ,(mapcan (lambda (e) (mapcar #'list (first e) (second e))) expansions)
       (let ((,result ,(fifth (first expansions))))
         ,@(maplist (lambda (tail)
                      (let ((e (first tail)) (next (second tail)))
                        `(multiple-value-bind ,(third e) ,(if next (fifth next) value) ,(fourth e))))
                    expansions)
         ,result))))

(defmacro defsetf (access-fn update-fn-or-lambda-list &rest more)
  ;; installed when compiled (for the code that follows) and when loaded or evaluated
  (let ((definition
          (if (and (symbolp update-fn-or-lambda-list) update-fn-or-lambda-list)
              `(%define-setter ',access-fn (lambda (temps store) `(,',update-fn-or-lambda-list ,@temps ,store)))
              (let* ((lambda-list update-fn-or-lambda-list)
                     (env-tail (member '&environment lambda-list))
                     (env-var (if env-tail (second env-tail) (gensym "ENV")))
                     (lambda-list (if env-tail (append (ldiff lambda-list env-tail) (cddr env-tail)) lambda-list))
                     (store-vars (first more))
                     (body (rest more)))
                ;; a full setf expansion: one store variable per STORE-VARS (CLHS DEFSETF); the body
                ;; is in an implicit block named ACCESS-FN
                (multiple-value-bind (decls forms) (%parse-body body)
                  `(%define-setf-expansion-function
                    ',access-fn
                    (lambda (place ,env-var)
                      (declare (ignorable ,env-var))
                      (let* ((temps (mapcar (lambda (a) (declare (ignore a)) (gensym "T")) (cdr place)))
                             (stores (list ,@(mapcar (lambda (v) `(gensym ,(symbol-name v))) store-vars))))
                        (values temps (cdr place) stores
                                (destructuring-bind ,lambda-list temps
                                  (destructuring-bind ,store-vars stores
                                    ,@decls
                                    (block ,access-fn ,@forms)))
                                (list* ',access-fn temps))))))))))
    `(progn (eval-when (:compile-toplevel) ,definition)
            (eval-when (:load-toplevel :execute) ,definition)
            ',access-fn)))

;;; ---- destructuring

(eval-when (:compile-toplevel)
  (defun %destructuring-bindings (lambda-list value)
    "LET* bindings that destructure VALUE (a variable) by LAMBDA-LIST."
    (let ((bindings '()) (tail value) (state :required) (rest-seen nil))
      (flet ((bind (pattern form)
               (if (consp pattern)
                   (let ((g (gensym "D")))
                     (push (list g form) bindings)
                     (dolist (b (%destructuring-bindings pattern g)) (push b bindings)))
                   (push (list pattern form) bindings))))
        (do () ((null lambda-list))
          (cond ((symbolp lambda-list)
                 ;; a dotted tail takes the rest, like &rest
                 (bind lambda-list tail)
                 (setf state :rest)
                 (return))
                (t (let ((item (pop lambda-list)))
                     (case item
                       (&optional (setf state :optional))
                       ((&rest &body) (setf state :rest))
                       (&key (setf state :key)
                        (unless rest-seen (let ((g (gensym "KEYS"))) (push (list g tail) bindings) (setf tail g))))
                       (&allow-other-keys nil)
                       (&aux (setf state :aux))
                       (&whole (bind (pop lambda-list) value))
                       (t (ecase state
                            (:required
                             ;; NIL names no variable (CLHS 3.4.4)
                             (when (null item) (error 'program-error))
                             (let ((g (gensym "TAIL")))
                               (push (list g `(%destructure-pop ,tail ',lambda-list)) bindings)
                               (bind item `(car ,g))
                               (let ((g2 (gensym "TAIL"))) (push (list g2 `(cdr ,g)) bindings) (setf tail g2))))
                            (:optional
                             (let ((name (if (consp item) (first item) item))
                                   (init (and (consp item) (second item)))
                                   (supplied (and (consp item) (third item))))
                               (when supplied (push (list supplied `(if ,tail t nil)) bindings))
                               (bind name `(if ,tail (car ,tail) ,init))
                               (let ((g (gensym "TAIL"))) (push (list g `(cdr ,tail)) bindings) (setf tail g))))
                            (:rest (setf rest-seen t) (bind item tail))
                            (:key
                             (let* ((spec (if (consp item) (first item) item))
                                    (name (if (consp spec) (second spec) spec))
                                    (keyword (if (consp spec) (first spec) (intern (symbol-name spec) "KEYWORD")))
                                    (init (and (consp item) (second item)))
                                    (supplied (and (consp item) (third item)))
                                    (cell (gensym "CELL")))
                               (push (list cell `(%key-cell ,tail ',keyword)) bindings)
                               (bind name `(if ,cell (car (cdr ,cell)) ,init))
                               (when supplied (push (list supplied `(if ,cell t nil)) bindings))))
                            (:aux (if (consp item) (bind (first item) (second item)) (bind item nil))))))))))
        (when (member state '(:required :optional))
          (push (list (gensym "END") `(%destructure-end ,tail)) bindings)))
      (nreverse bindings))))

(defmacro destructuring-bind (lambda-list expression &body body)
  (let ((g (gensym "WHOLE")))
    (multiple-value-bind (decls forms) (%parse-body body)
      `(let* ((,g ,expression) ,@(%destructuring-bindings lambda-list g))
         ,@decls
         ,@forms))))

;;; ---- miscellany

(defmacro assert (test &optional places datum &rest arguments)
  ;; the CONTINUE restart lets the user give new values for PLACES, then tests again
  (let ((top (gensym "ASSERT")))
    `(block ,top
       (do () (nil)
         (when ,test (return-from ,top nil))
         (restart-case ,(if datum `(error ,datum ,@arguments) `(error "The assertion ~S failed." ',test))
           (continue ()
             :report (lambda (s) (format s "Retry assertion~:[~; with new value~P for ~{~S~^, ~}~]."
                                         ',places ,(length places) ',places))
             ,@(mapcar (lambda (p) `(setf ,p (%assert-prompt ',p))) places)))))))

(defmacro check-type (place type &optional type-string)
  (let ((top (gensym "CHECK-TYPE")) (v (gensym "V")))
    `(block ,top
       (do () (nil)
         (when (typep ,place ',type) (return-from ,top nil))
         (restart-case (%check-type-error ',place ,place ',type ,type-string)
           (store-value (,v)
             :report (lambda (s) (format s "Supply a new value for ~S." ',place))
             :interactive (lambda () (list (eval (read *query-io*))))
             (setf ,place ,v)))))))


(defmacro lambda-list-keywords-placeholder () nil)

;;; ---- structures

(eval-when (:compile-toplevel)
  (defvar *structures* (make-hash-table :test #'eq)
    "name -> (slots type named initial-offset); slots are (name default type read-only)")
  (defun %struct-slots (name) (first (gethash name *structures*))))

(defmacro defstruct (name-and-options &rest slot-descriptions)
  (let* ((name (if (consp name-and-options) (first name-and-options) name-and-options))
         (options (if (consp name-and-options) (rest name-and-options) '()))
         (conc-name (%symbolicate name "-"))
         (constructors '()) (default-constructor t)
         (copier (%symbolicate "COPY-" name))
         (predicate-given nil)
         (predicate (%symbolicate name "-P"))
         (include nil) (include-overrides '())
         (print-function nil) (print-object nil)
         (type nil) (named nil) (initial-offset 0))
    (when (stringp (first slot-descriptions)) (pop slot-descriptions))
    (dolist (option options)
      (let ((key (if (consp option) (first option) option))
            (args (if (consp option) (rest option) '())))
        (case key
          (:conc-name (setf conc-name (if (and args (first args)) (%symbolicate (first args)) nil)))
          ;; an option without its argument means the default name (CLHS DEFSTRUCT)
          (:constructor (cond ((null args) (push (list (%symbolicate "MAKE-" name)) constructors))
                              ((null (first args)) (setf default-constructor nil))
                              (t (setf default-constructor nil)
                                 (push args constructors))))
          (:copier (when args (setf copier (first args))))
          (:predicate (when args (setf predicate (first args) predicate-given t)))
          (:include (setf include (first args) include-overrides (rest args)))
          (:print-function (setf print-function (first args)))
          (:print-object (setf print-object (first args)))
          (:type (setf type (first args)))
          (:named (setf named t))
          (:initial-offset (setf initial-offset (first args))))))
    ;; a predicate needs the name stored in the structure (CLHS DEFSTRUCT :PREDICATE, :NAMED)
    (when (and type (or (not named)
                        (and (consp type) (not (subtypep 'symbol (second type))))))
      (when (and predicate-given predicate)
        (error "DEFSTRUCT ~S: a typed structure without its name stored has no predicate." name))
      (when (and named (consp type) (not (subtypep 'symbol (second type))))
        (error "DEFSTRUCT ~S: the name cannot be stored in a ~S." name type)))
    (when (and default-constructor (not (assoc (%symbolicate "MAKE-" name) constructors)))
      (push (list (%symbolicate "MAKE-" name)) constructors))
    (let* ((own (mapcar (lambda (s)
                          (if (consp s)
                              (list (first s) (second s) (getf (cddr s) :type t) (getf (cddr s) :read-only))
                              (list s nil t nil)))
                        slot-descriptions))
           (inherited (mapcar (lambda (s)
                                (let ((override (find (first s) include-overrides
                                                      :key (lambda (o) (if (consp o) (first o) o)))))
                                  (if (consp override)
                                      (list (first s) (second override) (third s) (fourth s))
                                      s)))
                              (and include (%struct-slots include))))
           (slots (append inherited own))
           (vector-type (and type (if (consp type) 'vector type)))
           (offset (+ initial-offset (if (and type named) 1 0)
                      (if (and include type) (fourth (gethash include *structures*)) 0)))
           ;; found at load time, or (for a DEFSTRUCT not at toplevel, which runs later) when used
           (layout `(or (load-time-value (%find-layout ',name nil)) (%find-layout ',name)))
           (object (gensym "OBJECT"))
           ;; a typed structure's elements: the included structure's, then this one's initial
           ;; offset, its name and its own slots (CLHS DEFSTRUCT :INCLUDE, :INITIAL-OFFSET)
           (parent-spec (and type include (fifth (gethash include *structures*))))
           (spec (and type (append parent-spec
                                   (make-list initial-offset :initial-element '(:fixed nil))
                                   (when named (list (list :fixed name)))
                                   (mapcar (lambda (s) (list :slot (first s))) own))))
           (slot-positions (do ((tail spec (cdr tail))
                                (i 0 (+ i 1))
                                (positions '() (if (eq (first (car tail)) :slot) (cons i positions) positions)))
                               ((null tail) (nreverse positions))))
           (name-index (+ (length parent-spec) initial-offset)))
      (declare (ignorable offset))
      (setf (gethash name *structures*) (list slots type named offset spec))
      (flet ((accessor-index (k) (if type (nth k slot-positions) (+ 1 k)))
             (constructor-body (values)
               (let ((elements (mapcar (lambda (e) (if (eq (first e) :slot) (pop values) `',(second e))) spec)))
                 (cond ((eq vector-type 'list) `(list ,@elements))
                       ;; (:TYPE (VECTOR BIT)) and the like: a vector of that element type
                       ((consp type) `(coerce (list ,@elements) ',type))
                       (vector-type `(vector ,@elements))
                       (t `(%make-structure ,layout ,@values))))))
        `(progn
           (eval-when (:compile-toplevel)
             (setf (gethash ',name *structures*) ',(list slots type named offset spec)))
           ,@(unless type
               `((%define-structure ',name ',include ',(mapcar #'first slots))
                 ,@(when print-function
                     `((%set-structure-printer ',name
                                               ,(if (symbolp print-function) `#',print-function `#',print-function))))
                 ,@(when print-object
                     `((%set-structure-printer ',name
                                               (lambda (o s d) (declare (ignore d))
                                                 (funcall ,(if (symbolp print-object) `#',print-object `#',print-object) o s)))))))
           ,@(mapcar (lambda (c)
                       (let ((cname (first c)))
                         (if (rest c)
                             ;; a BOA constructor: its lambda list names slots; others get defaults
                             (let* ((lambda-list (second c))
                                    (vars (mapcan (lambda (item)
                                                    (unless (member item lambda-list-keywords)
                                                      (list (let ((x (if (consp item) (first item) item)))
                                                              (if (consp x) (second x) x)))))
                                                  lambda-list))
                                    (full (let ((state :required))
                                            (mapcar (lambda (item)
                                                      (when (member item lambda-list-keywords) (setf state item))
                                                      (if (and (member state '(&optional &key)) (symbolp item)
                                                               (not (member item lambda-list-keywords)))
                                                          (let ((s (assoc item slots)))
                                                            (if s (list item (second s)) item))
                                                          item))
                                                    lambda-list))))
                               `(defun ,cname ,full
                                  ,(constructor-body
                                    (mapcar (lambda (s) (if (member (first s) vars) (first s) (second s))) slots))))
                             ;; fresh variables: a slot may be named by a special variable,
                             ;; a keyword or a constant, and later initforms see the outer binding
                             (let ((vars (mapcar (lambda (s) (declare (ignore s)) (gensym "SLOT")) slots)))
                               `(defun ,cname (&key ,@(mapcar (lambda (s v)
                                                                (list (list (intern (symbol-name (first s)) "KEYWORD") v)
                                                                      (second s)))
                                                              slots vars))
                                  ,(constructor-body vars))))))
                     constructors)
           ,@(let ((keyword-constructor (find-if (lambda (c) (null (rest c))) constructors)))
               (when (and keyword-constructor (not type))
                 `((%set-layout-extra (%find-layout ',name) :constructor #',(first keyword-constructor)))))
           ,@(when (and predicate (or (not type) named))
               `((defun ,predicate (,object)
                   ,(if type
                        `(and ,(if (eq vector-type 'list) `(consp ,object) `(vectorp ,object))
                              (> (length ,object) ,name-index)
                              (eq (elt ,object ,name-index) ',name))
                        `(%structure-typep ,object ,layout)))))
           ,@(when copier
               `((defun ,copier (,object)
                   ,(cond ((eq vector-type 'list) `(copy-list ,object))
                          (vector-type `(copy-seq ,object))
                          (t `(copy-structure (%check-structure ,object ,layout)))))))
           ,@(let ((k -1))
               (mapcan (lambda (s)
                         (let ((accessor (if conc-name (%symbolicate conc-name (first s)) (first s)))
                               (index (accessor-index (incf k))))
                           (list* `(defun ,accessor (,object)
                                     ,(cond ((eq vector-type 'list) `(nth ,index ,object))
                                            (vector-type `(elt ,object ,index))
                                            (t `(%instance-ref (%check-structure ,object ,layout) ,index))))
                                  (unless (fourth s)
                                    (list `(defun (setf ,accessor) (value ,object)
                                             ,(cond ((eq vector-type 'list) `(setf (nth ,index ,object) value))
                                                    (vector-type `(setf (elt ,object ,index) value))
                                                    (t `(%instance-set (%check-structure ,object ,layout)
                                                                       ,index value)))))))))
                       slots))
           ',name)))))

(defmacro deftype (name lambda-list &body body)
  (let ((args (gensym "ARGS")))
    `(progn
       (eval-when (:compile-toplevel) (%note-deftype ',name ',lambda-list ',body))
       (%set-type-expander ',name
                           (lambda (&rest ,args)
                             ;; the body is in a block named NAME
                             (destructuring-bind ,(%deftype-lambda-list lambda-list) ,args
                               ,@(nth-value 0 (%parse-body body t))
                               (block ,name ,@(nth-value 1 (%parse-body body t))))))
       ',name)))

(eval-when (:compile-toplevel)
  (defvar *deftypes* (make-hash-table :test #'eq))
  (defun %note-deftype (name lambda-list body)
    (setf (gethash name *deftypes*)
          (compile nil `(lambda (&rest args) (destructuring-bind ,(%deftype-lambda-list lambda-list) args
                                                ,@(nth-value 0 (%parse-body body t))
                                                (block ,name ,@(nth-value 1 (%parse-body body t))))))))
  (defun %deftype-lambda-list (lambda-list)
    ;; optional and key parameters default to * in DEFTYPE
    (let ((state nil))
      (mapcar (lambda (item)
                (cond ((member item lambda-list-keywords) (setf state item) item)
                      ((and (member state '(&optional &key)) (symbolp item)) (list item ''*))
                      (t item)))
              lambda-list))))

;;; ---- conditions

(eval-when (:compile-toplevel)
  (defvar *condition-slots* (make-hash-table :test #'eq)
    "condition type -> its slots, each (name initargs initform-p initform readers writers)"))

(defmacro define-condition (name parent-types slot-specs &rest options)
  ;; no parents means CONDITION
  (let* ((parent-types (or parent-types (if (eq name 'condition) '() '(condition))))
         (parent (first parent-types))
         (inherited (and parent (gethash parent *condition-slots*)))
         (own (mapcar (lambda (spec)
                        (let ((spec (if (consp spec) spec (list spec))))
                          (let ((initargs '()) (initform nil) (initform-p nil) (readers '()) (writers '()))
                            (do ((tail (rest spec) (cddr tail))) ((atom tail))
                              (let ((value (second tail)))
                                (case (first tail)
                                  (:initarg (push value initargs))
                                  (:initform (setf initform value initform-p t))
                                  (:reader (push value readers))
                                  (:writer (push value writers))
                                  (:accessor (push value readers) (push `(setf ,value) writers)))))
                            (list (first spec) (nreverse initargs) initform-p initform readers writers))))
                      slot-specs))
         ;; secondary parents contribute their slots too
         (extra (mapcan (lambda (p)
                          (copy-list (remove-if (lambda (s) (or (assoc (first s) inherited) (assoc (first s) own)))
                                                (gethash p *condition-slots*))))
                        (rest parent-types)))
         (slots (append (remove-if (lambda (s) (assoc (first s) own)) inherited) extra own))
         (default-initargs (rest (assoc :default-initargs options)))
         (report (second (assoc :report options)))
         (object (gensym "C")))
    (setf (gethash name *condition-slots*) slots)
    `(progn
       (eval-when (:compile-toplevel) (setf (gethash ',name *condition-slots*) ',slots))
       (%define-structure ',name ',parent ',(mapcar #'first slots))
       (%set-condition-parents ',name ',parent-types)
       (%set-condition-info
        ',name
        ;; the layout found at the first call (not at load time: the DEFINE-CONDITION may
        ;; not be at toplevel)
        (let ((layout nil))
         (lambda (&rest initargs)
          (%make-structure
           (or layout (setq layout (%find-layout ',name)))
           ,@(mapcar (lambda (s)
                       (let ((default (let ((d (do ((tail default-initargs (cddr tail))) ((atom tail) nil)
                                                 (when (member (first tail) (second s))
                                                   (return (list (second tail)))))))
                                        (cond (d (first d)) ((third s) (fourth s)) (t '(%unbound-marker))))))
                         (if (second s)
                             `(let ((cell ,(if (cdr (second s))
                                              ;; the leftmost of several initargs wins
                                              `(do ((tail initargs (cddr tail)))
                                                   ((or (atom tail) (member (car tail) ',(second s))) tail))
                                              `(%key-cell initargs ',(first (second s))))))
                                (if cell (cadr cell) ,default))
                             default)))
                     slots))))
        ,(cond ((null report) nil)
               ((stringp report) report)
               ((symbolp report) `#',report)
               (t `(function ,report))))
       ,@(mapcan (lambda (s)
                   (append
                    ;; by name: with several parents a slot's position differs between subtypes
                    (mapcar (lambda (reader) `(%define-condition-reader ',reader ',(first s) ',name))
                            (fifth s))
                    (mapcar (lambda (writer) `(%define-condition-writer ',writer ',(first s) ',name))
                            (sixth s))))
                 own)
       ',name)))

(defmacro handler-bind (bindings &body body)
  `(let ((*handler-clusters*
           (cons (list ,@(mapcar (lambda (b) `(cons ',(first b) ,(second b))) bindings))
                 *handler-clusters*)))
     ,@body))

(defmacro handler-case (form &rest clauses)
  (let* ((no-error (find :no-error clauses :key #'first))
         (clauses (remove no-error clauses))
         (block (gensym "HANDLER-CASE"))
         (condition (gensym "CONDITION"))
         (tags (mapcar (lambda (c) (declare (ignore c)) (gensym "HANDLER")) clauses)))
    (if no-error
        (let ((normal (gensym "NORMAL")))
          ;; the form's values go to the :NO-ERROR function; a clause's value leaves directly
          `(block ,normal
             (multiple-value-call (lambda ,(second no-error) ,@(cddr no-error))
               (handler-case ,form
                 ,@(mapcar (lambda (c)
                             `(,(first c) ,(second c)
                               ,@(nth-value 0 (%parse-body (cddr c)))
                               (return-from ,normal (let () ,@(nth-value 1 (%parse-body (cddr c)))))))
                           clauses)))))
        `(block ,block
           (let ((,condition nil))
             (declare (ignorable ,condition))
             (tagbody
                (return-from ,block
                  (handler-bind ,(mapcar (lambda (c tag)
                                           `(,(first c) (lambda (c) (setq ,condition c) (go ,tag))))
                                         clauses tags)
                    ,form))
                ,@(mapcan (lambda (c tag)
                            (list tag
                                  `(return-from ,block
                                     ,(if (second c)
                                          `(let ((,(first (second c)) ,condition)) ,@(cddr c))
                                          `(let () ,@(cddr c))))))
                          clauses tags)))))))

(defmacro ignore-errors (&body body)
  `(handler-case (progn ,@body) (error (c) (values nil c))))

(defmacro restart-bind (bindings &body body)
  `(let ((*restart-clusters*
           (cons (list ,@(mapcar (lambda (b)
                                   (destructuring-bind (name function &key report-function interactive-function test-function) b
                                     `(%make-restart ',name ,function ,report-function ,interactive-function ,test-function)))
                                 bindings))
                 *restart-clusters*)))
     ,@body))

(defmacro restart-case (form &rest clauses &environment env)
  ;; a macro form (or symbol macro) that expands into SIGNAL, ERROR, CERROR or WARN counts as that call
  (do () ((not (or (and form (symbolp form) (not (keywordp form)))
                   (and (consp form) (symbolp (car form)) (not (member (car form) '(signal error cerror warn)))))))
    (multiple-value-bind (expansion expanded) (%macroexpand-1 form env)
      (if expanded (setq form expansion) (return))))
  (let ((block (gensym "RESTART-CASE"))
        (arguments (gensym "ARGS"))
        (tags (mapcar (lambda (c) (declare (ignore c)) (gensym "RESTART")) clauses)))
    (flet ((parse (clause)
             ;; (name lambda-list [:report r] [:interactive i] [:test t] . body)
             (let ((body (cddr clause)) (report nil) (interactive nil) (test nil))
               (do () ((not (member (first body) '(:report :interactive :test))))
                 (case (first body)
                   (:report (setf report (second body) body (cddr body)))
                   (:interactive (setf interactive (second body) body (cddr body)))
                   (:test (setf test (second body) body (cddr body)))))
               (list (first clause) (second clause) report interactive test body))))
      (let ((parsed (mapcar #'parse clauses))
            ;; around SIGNAL, ERROR, CERROR or WARN the restarts belong to the condition signalled
            ;; (CLHS RESTART-CASE)
            (form (let ((head (and (consp form) (car form))))
                    (if (member head '(signal error cerror warn))
                        (let ((c (gensym "CONDITION"))
                              (datum (if (eq head 'cerror) (third form) (second form)))
                              (args (if (eq head 'cerror) (cdddr form) (cddr form))))
                          `(let ((,c (%coerce-to-condition ,datum (list ,@args)
                                                           ',(case head (signal 'simple-condition) (warn 'simple-warning) (t 'simple-error)))))
                             (with-condition-restarts ,c (first *restart-clusters*)
                               ,(if (eq head 'cerror) `(cerror ,(second form) ,c) `(,head ,c)))))
                        form))))
        `(block ,block
           (let ((,arguments nil))
             (declare (ignorable ,arguments))
             (tagbody
                (return-from ,block
                  (restart-bind
                      ,(mapcar (lambda (p tag)
                                 (destructuring-bind (name lambda-list report interactive test body) p
                                   (declare (ignore lambda-list body))
                                   `(,name (lambda (&rest args) (setq ,arguments args) (go ,tag))
                                           ,@(when report
                                               `(:report-function
                                                 ,(if (stringp report)
                                                      `(lambda (stream) (write-string ,report stream))
                                                      `(function ,report))))
                                           ,@(when interactive `(:interactive-function (function ,interactive)))
                                           ,@(when test `(:test-function (function ,test))))))
                               parsed tags)
                    ,form))
                ,@(mapcan (lambda (p tag)
                            (list tag `(return-from ,block (apply (lambda ,(second p) ,@(sixth p)) ,arguments))))
                          parsed tags))))))))

(defmacro with-simple-restart ((name format-control &rest args) &body body)
  `(restart-case (progn ,@body)
     (,name () :report (lambda (stream) (format stream ,format-control ,@args)) (values nil t))))

(defmacro with-condition-restarts (condition restarts &body body)
  (let ((c (gensym "CONDITION")) (rs (gensym "RESTARTS")))
    `(let ((,c ,condition) (,rs ,restarts))
       (dolist (r ,rs) (setf (restart-conditions r) (cons ,c (restart-conditions r))))
       (unwind-protect (progn ,@body)
         (dolist (r ,rs) (setf (restart-conditions r) (remove ,c (restart-conditions r) :count 1)))))))
;;; ---- streams and printing

(defmacro with-output-to-string ((var &optional string &key (element-type nil element-type-p)) &body body)
  ;; ELEMENT-TYPE is evaluated after STRING; with a STRING it is unused (the stream fills STRING)
  (multiple-value-bind (decls body) (%parse-body body)
    (if string
        `(let ((,var (let ((string ,string)) ,@(when element-type-p `(,element-type)) (%make-fill-pointer-output-stream string))))
           ,@decls
           (unwind-protect (progn ,@body) (close ,var)))
        `(let ((,var (make-string-output-stream ,@(when element-type-p `(:element-type ,element-type)))))
           ,@decls
           (unwind-protect (progn ,@body (get-output-stream-string ,var)) (close ,var))))))

(defmacro with-input-from-string ((var string &key index (start 0) end) &body body)
  (multiple-value-bind (decls body) (%parse-body body)
    `(let ((,var (make-string-input-stream ,string ,start ,end)))
       ,@decls
       (multiple-value-prog1 (unwind-protect (progn ,@body) (close ,var))
         ,@(when index `((setf ,index (%string-input-stream-index ,var))))))))

(defmacro with-open-stream ((var stream) &body body)
  (multiple-value-bind (decls body) (%parse-body body)
    `(let ((,var ,stream))
       ,@decls
       (unwind-protect (progn ,@body) (when ,var (close ,var))))))

(defmacro with-open-file ((var filespec &rest options) &body body)
  (multiple-value-bind (decls body) (%parse-body body)
    (let ((abort (gensym "ABORT")))
      `(let ((,var (open ,filespec ,@options)) (,abort t))
         ,@decls
         (unwind-protect (multiple-value-prog1 (progn ,@body) (setq ,abort nil))
           (when ,var (close ,var :abort ,abort)))))))

(defmacro pprint-logical-block ((stream-symbol object &key (prefix nil prefix-p) (per-line-prefix nil per-line-p)
                                                (suffix ""))
                                &body body)
  (let ((var (cond ((null stream-symbol) '*standard-output*) ((eq stream-symbol t) '*terminal-io*) (t stream-symbol)))
        (list (gensym "LIST")) (count (gensym "COUNT")) (exit (gensym "BLOCK")))
    `(%pprint-logical-block ,var ,object ,(if per-line-p per-line-prefix (if prefix-p prefix "")) ,per-line-p ,suffix
                            (lambda (,var ,list)
                              (declare (ignorable ,var ,list))
                              (let ((,count 0))
                                (declare (ignorable ,count))
                                (block ,exit
                                  (macrolet ((pprint-exit-if-list-exhausted ()
                                               '(when (null ,list) (return-from ,exit nil)))
                                             (pprint-pop ()
                                               '(progn (when (%pprint-pop-stop-p ,list ,count ,var) (return-from ,exit nil))
                                                       (setq ,count (+ ,count 1))
                                                       (pop ,list))))
                                    ,@body)))))))

(defmacro print-unreadable-object ((object stream &key type identity) &body body)
  `(%print-unreadable-object ,object ,stream ,type ,identity ,(if body `(lambda () ,@body) nil)))

(defmacro with-standard-io-syntax (&body body)
  `(let ((*package* (find-package "COMMON-LISP-USER"))
         (*print-array* t) (*print-base* 10) (*print-case* :upcase) (*print-circle* nil)
         (*print-escape* t) (*print-gensym* t) (*print-length* nil) (*print-level* nil)
         (*print-lines* nil) (*print-miser-width* nil) (*print-pretty* nil) (*print-radix* nil)
         (*print-readably* t) (*print-right-margin* nil)
         (*read-base* 10) (*read-default-float-format* 'single-float) (*read-eval* t)
         (*read-suppress* nil) (*readtable* (%standard-readtable)) (*print-pprint-dispatch* nil))
     ,@body))

(defmacro remf (place indicator &environment env)
  (multiple-value-bind (temps vals stores setter getter) (%setf-expansion place env)
    ;; the place's subforms, then INDICATOR, then the place is read (CLHS 5.1.3)
    (let ((removed (gensym "REMOVED")) (ind (gensym "INDICATOR")))
      `(let* (,@(mapcar #'list temps vals) (,ind ,indicator))
         (multiple-value-bind (,(first stores) ,removed) (%remf ,getter ,ind)
           (when ,removed ,setter)
           ,removed)))))

;;; ---- packages, iteration, places and the environment (CLHS 11, 5.1.2.9, 3.2.2.1, 25)

(defmacro defpackage (name &rest options)
  ;; the package exists at compile time too, for the rest of the file (CLHS DEFPACKAGE)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (%defpackage ,(string name) ',options)))

(defmacro do-symbols ((var &optional (package '*package*) result) &body body)
  `(%do-package-symbols (,var (list ,package) '(:internal :external :inherited) ,result) ,@body))
(defmacro do-external-symbols ((var &optional (package '*package*) result) &body body)
  `(%do-package-symbols (,var (list ,package) '(:external) ,result) ,@body))
(defmacro do-all-symbols ((var &optional result) &body body)
  `(%do-package-symbols (,var (list-all-packages) '(:internal :external) ,result) ,@body))
(defmacro %do-package-symbols ((var packages kinds result) &body body)
  (multiple-value-bind (decls forms) (%parse-body body)
    (let ((tail (gensym "TAIL")) (next (gensym "NEXT")))
      ;; no DOLIST: its own NIL block would catch the body's RETURN
      `(block nil
         (let ((,tail (%symbols-of-packages ,packages ,kinds)))
           (tagbody
              ,next
              (when ,tail
                (let ((,var (car (car ,tail))))
                  ,@decls
                  (tagbody ,@forms))
                (setq ,tail (cdr ,tail))
                (go ,next))))
         ;; the body's declarations apply to the result form too
         (let ((,var nil)) (declare (ignorable ,var)) ,@decls ,result)))))

(defmacro with-package-iterator ((name package-list &rest symbol-types) &body body)
  ;; at least one of :INTERNAL, :EXTERNAL, :INHERITED (CLHS WITH-PACKAGE-ITERATOR)
  (when (or (null symbol-types) (set-difference symbol-types '(:internal :external :inherited)))
    (error 'simple-program-error :format-control "WITH-PACKAGE-ITERATOR needs symbol types from :INTERNAL, :EXTERNAL and :INHERITED, not ~S."
                                 :format-arguments (list symbol-types)))
  (let ((cell (gensym "ITERATOR")))
    `(let ((,cell (list (%package-iterator-entries ,package-list ',symbol-types))))
       (macrolet ((,name () '(%iterator-next ,cell)))
         ,@body))))

(defmacro with-hash-table-iterator ((name hash-table) &body body)
  (let ((cell (gensym "ITERATOR")))
    `(let ((,cell (list (%hash-table-iterator-entries ,hash-table))))
       (macrolet ((,name () '(%iterator-next ,cell)))
         ,@body))))

(defmacro define-modify-macro (name lambda-list function &optional documentation)
  (declare (ignore documentation))
  (let ((place (gensym "PLACE")) (env (gensym "ENV")) (names '()) (rest nil) (state :required))
    (dolist (p lambda-list)
      (cond ((eq p '&optional) (setq state :optional))
            ((eq p '&rest) (setq state :rest))
            ((eq state :rest) (setq rest p))
            (t (push (if (consp p) (car p) p) names))))
    `(defmacro ,name (,place ,@lambda-list &environment ,env)
       (list* '%modify ,place ,env ',function (list* ,@(reverse names) ,rest)))))

(defmacro define-setf-expander (access-fn lambda-list &body body)
  (let* ((env-tail (member '&environment lambda-list))
         (env-var (if env-tail (second env-tail) (gensym "ENV")))
         (lambda-list (if env-tail
                          (append (ldiff lambda-list env-tail) (cddr env-tail))
                          lambda-list))
         (place (gensym "PLACE"))
         (definition `(%define-setf-expansion-function
                         ',access-fn
                         (lambda (,place ,env-var)
                           (declare (ignorable ,env-var))
                           (destructuring-bind ,lambda-list (cdr ,place)
                             ,@(%body-in-block access-fn body))))))
    `(progn (eval-when (:compile-toplevel) ,definition)
            (eval-when (:load-toplevel :execute) ,definition)
            ',access-fn)))

(defmacro define-compiler-macro (name lambda-list &body body)
  ;; compiler macros are recorded (COMPILER-MACRO-FUNCTION) but CLC does not apply them
  (let ((form (gensym "FORM")) (env (gensym "ENV")))
    (multiple-value-bind (lambda-list whole)
        (if (eq (car lambda-list) '&whole) (values (cddr lambda-list) (second lambda-list)) (values lambda-list nil))
      `(progn (setf (compiler-macro-function ',name)
                    (lambda (,form ,env)
                      (declare (ignorable ,env))
                      (let (,@(when whole `((,whole ,form))))
                        (destructuring-bind ,lambda-list
                            (if (and (eq (car ,form) 'funcall) (consp (cadr ,form)) (eq (car (cadr ,form)) 'function))
                                (cddr ,form)
                                (cdr ,form))
                          ,@body))))
              ',name))))

(defmacro time (form)
  `(%time (lambda () ,form)))

(defmacro step (form) form)

(defmacro trace (&rest names) `(%trace ',names))
(defmacro untrace (&rest names) `(%untrace ',names))

(defmacro with-compilation-unit ((&rest options) &body body)
  (declare (ignore options))
  `(progn ,@body))

;;; ---- DJOS extensions

(defmacro named-let (name bindings &body body)
  "(NAMED-LET NAME ((VAR INIT) ...) DECLARATION* FORM*): Scheme's named LET, the same as DJOS's
(LET NAME ((VAR INIT) ...) ...).  The INITs are evaluated left to right outside the scope of NAME
and the VARs; then BODY runs with each VAR bound to its value and NAME bound, as a local function,
to a function of the VARs that runs BODY again with new values.  A call to NAME in tail position
loops in constant stack (D46); a call elsewhere recurses.  A binding may be a bare VAR or (VAR),
bound to NIL.  Returns the values of BODY."
  `(let ,name ,bindings ,@body))
