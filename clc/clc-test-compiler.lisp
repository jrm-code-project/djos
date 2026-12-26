;;; -*- mode: lisp; -*-
;;; What compiled code does on the target (split from clc-test.lisp): inlining and advice, continuations, checked
;;; arithmetic, binding, %LAP, linking, and restricted units.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(test named-advice
  "Exercise runtime-dispatched calls from compiled and interpreted code, including
definition changes, independent tracing, generic dispatch and concurrent publication."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *events* nil)
             (defun observed (&optional (x 0))
               (push x *events*)
               (case x (:escape (throw 'escape :escaped)) (:none (values)) (:nil nil)
                     (otherwise (values x (1+ x)))))
             (defvar *saved-observed* #'observed)
             (defun observe-call (x) (observed x))
             (djos-system::add-advice 'observed :entry 'a (lambda (args) (push (list :a args) *events*)))
             (djos-system::add-advice 'observed :entry 'b (lambda (args) (declare (ignore args)) (push :b *events*)))
             (djos-system::add-advice 'observed :exit 'a (lambda (args results) (push (list :x args results) *events*)))
             (djos-system::add-advice 'observed :exit 'b (lambda (a r) (declare (ignore a r)) (push :y *events*)))
             (djos-system::add-advice 'observed :around 'inner
                                      (lambda (next args) (declare (ignore args)) (push :inner *events*) (funcall next)))
             (djos-system::add-advice 'observed :around 'outer
                                      (lambda (next args)
                                        (push :outer *events*)
                                        (if (eq (car args) :skip) (values 7 8)
                                            (progn (funcall next nil) (funcall next args)))))
             (format t "~&ORDER ~S~%"
                     (and (equal (multiple-value-list (observe-call 5)) '(5 6))
                          (equal (reverse *events*)
                                 '(:outer :inner (:a nil) :b 0 :y (:x nil (0 1))
                                   :inner (:a (5)) :b 5 :y (:x (5) (5 6))))))
             (setq *events* nil)
             (format t "~&SKIP ~S~%" (list (multiple-value-list (observed :skip)) *events*))
             (djos-system::remove-advice 'observed :around 'outer)
             (djos-system::remove-advice 'observed :around 'inner)
             (setq *events* nil)
             (format t "~&ESCAPE ~S~%" (list (catch 'escape (observed :escape)) (reverse *events*)))
             (format t "~&RESULTS ~S~%" (list (multiple-value-list (observed :none))
                                               (multiple-value-list (observed :nil))))
             (djos-system::add-advice 'observed :entry 'a (lambda (args) (declare (ignore args)) (push :new *events*)))
             (setf (caar (djos-system::list-advice 'observed)) :changed)
             (setq *events* nil)
             (funcall *saved-observed* 1)
             (eval '(observed 2))
             (format t "~&REPLACE ~S~%" (list (mapcar #'first (djos-system::list-advice 'observed))
                                               (reverse *events*)))
             (defun (setf advice-place) (value x) (+ value x))
             (djos-system::add-advice '(setf advice-place) :around 'replace
                                      (lambda (next args) (funcall next (cons 10 (cdr args)))))
             (format t "~&SETTER ~S~%" (list (funcall #'(setf advice-place) 1 2)
                                              (djos-system::remove-advice '(setf advice-place) :around 'replace)
                                              (funcall #'(setf advice-place) 1 2)))
             (defun changing () 1)
             (djos-system::add-advice 'changing :around 'increment
                                      (lambda (next args) (declare (ignore args)) (1+ (funcall next))))
             (defun changing () 2)
             (format t "~&REDEFINE ~S~%"
                     (list (changing) (progn (eval '(defun changing () 3)) (changing))
                           (progn (compile 'changing '(lambda () 4)) (changing))
                           (progn (setf (symbol-function 'changing) (lambda () 5)) (changing))
                           (progn (setf (fdefinition 'changing) (lambda () 6)) (changing))
                           (djos-system::remove-advice 'changing :around 'increment) (changing)))
             (djos-system::add-advice 'changing :entry 'fail (lambda (args) (error "hook ~S" args)))
             (format t "~&ERRORS ~S~%"
                     (list (handler-case (changing) (error () :caught))
                           (progn (fmakunbound 'changing) (djos-system::list-advice 'changing))
                           (every (lambda (name)
                                    (handler-case (progn (djos-system::add-advice name :entry 'bad #'identity) nil)
                                      (error () t))) '(changing if when (not setf)))))
             (defclass watched-gf (standard-generic-function) () (:metaclass sb-mop:funcallable-standard-class))
             (defmethod sb-mop:compute-discriminating-function ((gf watched-gf))
               (let ((base (call-next-method)))
                 (lambda (&rest args) (push :dispatch *events*) (apply base args))))
             (defgeneric watched (x) (:generic-function-class watched-gf))
             (defmethod watched (x) :default)
             (defvar *saved-gf* #'watched)
             (setf (fdefinition 'watched-alias) *saved-gf*)
             (djos-system::add-advice 'watched :entry 'log (lambda (args) (push (car args) *events*)))
             (defmethod watched ((x integer)) :integer)
             (defmethod watched :around ((x integer)) (list :method (call-next-method)))
             (setq *events* nil)
             (let ((*trace-output* (make-string-output-stream)))
               (trace watched)
               (trace watched)
               (format t "~&GENERIC ~S~%"
                       (list (eq *saved-gf* (fdefinition 'watched)) (funcall *saved-gf* 1)
                             (apply #'watched-alias '(2)) (length (djos-system::list-advice 'watched))
                             (handler-case (djos-system::add-advice 'watched-alias :entry 'x #'identity)
                               (error () :conflict))))
               (untrace watched)
               (remove-method *saved-gf* (find-method *saved-gf* nil (list (find-class 'integer))))
               (format t "~&REFRESH ~S~%" (list (watched 3) (reverse *events*)
                                                 (not (null (search "returned" (get-output-stream-string *trace-output*)))))))
             (djos-system::remove-advice 'watched :entry 'log)
             (defun switch-target (x) x)
             (let ((*trace-output* (make-string-output-stream)))
               (trace switch-target)
               (djos-system::add-advice 'switch-target :around :user
                                        (lambda (next args) (declare (ignore args)) (list :user (funcall next))))
               (setf (fdefinition 'switch-target) *saved-gf*)
               (let ((gf-result (switch-target :first)))
                 (setf (fdefinition 'switch-target) #'identity)
                 (djos-system::remove-advice 'switch-target :around :user)
                 (format t "~&SWITCH ~S~%" (list gf-result (watched :second) (switch-target :third)
                                                 (not (null (member 'switch-target (trace)))))))
               (untrace))
             (djos-system::add-advice 'switch-target :entry :user #'identity)
             (setf (macro-function 'switch-target) (lambda (form env) (declare (ignore form env)) 1))
             (format t "~&MACRO ~S~%" (djos-system::list-advice 'switch-target))
             (defun observe-keys (x &rest args &key y) (values x y args))
             (djos-system::add-advice 'observe-keys :around :change
                                      (lambda (next args) (funcall next (list (car args) :y 9))))
             (format t "~&KEYS ~S~%" (multiple-value-list (observe-keys 4 :y 3)))
             (djos-system::add-advice 'observe-keys :around :bad
                                      (lambda (next args) (declare (ignore args)) (funcall next '(1 . 2))))
             (format t "~&INVALID ~S~%" (handler-case (observe-keys 4) (type-error () :rejected)))
             (defvar *list-visits* 0)
             (djos-system::add-advice 'list :exit 'count
                                      (lambda (a r) (declare (ignore a r)) (incf *list-visits*)))
             (let ((before *list-visits*))
               (funcall (symbol-function 'list) 42)
               (let ((after *list-visits*))
                 (djos-system::remove-advice 'list :exit 'count)
                 (format t "~&HELPER ~S~%" (> after before))))
             (defun snapshot () :original)
             (djos-system::add-advice 'snapshot :entry 'once
                                      (lambda (a) (declare (ignore a))
                                        (djos-system::remove-advice 'snapshot :exit 'finish)))
             (djos-system::add-advice 'snapshot :exit 'finish
                                      (lambda (a r) (declare (ignore a r)) (push :done *events*)))
             (setq *events* nil)
             (snapshot) (snapshot)
             (format t "~&SNAPSHOT ~S~%" *events*)
             (defun concurrent-target (x) x)
             (let ((reader (djos-system::make-thread
                            (lambda () (dotimes (i 10000 :ok) (assert (= i (concurrent-target i))))))))
               (dotimes (i 100)
                 (djos-system::add-advice 'concurrent-target :entry :watch #'identity)
                 (djos-system::remove-advice 'concurrent-target :entry :watch))
               (format t "~&CONCURRENT ~S~%" (djos-system::join-thread reader))))
           :qemu-arguments '("-smp" "2"))))
    (dolist (expected '("ORDER T" "SKIP ((7 8) (:OUTER))" "ESCAPE (:ESCAPED ((:A (:ESCAPE)) :B :ESCAPE))"
                        "RESULTS (NIL (NIL))" "REPLACE ((:ENTRY :ENTRY :EXIT :EXIT) (1 :NEW :B 2 :Y (:X (2) (2 3))))"
                        "SETTER (12 T 3)" "REDEFINE (3 4 5 6 7 T 6)" "ERRORS (:CAUGHT NIL T)"
                        "GENERIC (T (:METHOD :INTEGER) (:METHOD :INTEGER) 1 :CONFLICT)"
                        "REFRESH ((:METHOD :DEFAULT) (1 :DISPATCH 2 :DISPATCH 3 :DISPATCH) T)"
                        "SWITCH ((:USER :DEFAULT) :DEFAULT :THIRD T)" "MACRO NIL"
                        "KEYS (4 9 (:Y 9))" "INVALID :REJECTED" "HELPER T"
                        "SNAPSHOT (:DONE)" "CONCURRENT :OK"))
      (is (search expected output) "Missing ~A in ~A" expected output))))

(test advice-tail-calls
  "D46: compare RBP within the same hook, not just the final answer. Around advice
must tail-forward through both NEXT forms and the refreshed GF discriminator."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *visits* 0)
             (defvar *anchor* nil)
             (defun sample-depth (args)
               (incf *visits*)
               (when (evenp (car args))
                 (let ((p (djos-system::%frame-pointer)))
                   (if *anchor* (assert (= p *anchor*)) (setq *anchor* p)))))
             (defun alternate-a (n) (if (zerop n) (values :done nil) (alternate-b (1- n) t)))
             (defun alternate-b (n flag) (declare (ignore flag)) (apply #'alternate-a (list (1- n))))
             (defgeneric advised-gf (n))
             (defmethod advised-gf (n) (if (zerop n) (values :done nil) (advised-gf (1- n))))
             (eval '(defun interpreted-loop (n) (if (zerop n) (values :done nil) (interpreted-loop (1- n)))))
             (defun measure-advice (name depth)
               (setq *anchor* nil *visits* 0)
               (let ((result (multiple-value-list (funcall name depth))))
                 (format t "~&DEPTH ~S ~D~%" result *visits*)))
             (dolist (name '(alternate-a alternate-b advised-gf interpreted-loop))
               (djos-system::add-advice name :entry :count #'sample-depth))
             (measure-advice 'alternate-a 1000000)
             (dolist (name '(advised-gf interpreted-loop))
               (djos-system::add-advice name :around :inner (lambda (next args) (funcall next args)))
               (djos-system::add-advice name :around :outer
                                        (lambda (next args) (declare (ignore args)) (funcall next)))
               (djos-system::add-advice name :exit :temporary (lambda (a r) (declare (ignore a r)) nil))
               (djos-system::remove-advice name :exit :temporary))
             (defmethod advised-gf ((n integer)) (call-next-method))
             (measure-advice 'advised-gf 300000)
             (measure-advice 'interpreted-loop 300002))
           :timeout 600)))
    (dolist (count '(1000001 300001 300003))
      (is (search (format nil "DEPTH (:DONE NIL) ~D" count) output) "~A" output))))

(test inline-declarations
  "Calls compiled INLINE retain the original body; NOTINLINE observes the replacement."
  (let* ((djos-clc::*verify-ir* t)
         (output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (declaim (inline inline-probe))
             (defun below-zero (x) (minusp x))
             (defun inline-probe (x &optional (y 1))
               (when (below-zero x) (return-from inline-probe (values 0 y)))
               (values (+ x y) x))
             (defun early-probe (x) (inline-probe x))
             (eval-when (:compile-toplevel) (proclaim '(notinline inline-probe)))
             (defun proclaimed-probe (x) (inline-probe x))
             (eval-when (:compile-toplevel) (proclaim '(inline inline-probe)))
             (defun restored-probe (x) (inline-probe x))
             (declaim (notinline inline-probe))
             (defun late-probe (x) (inline-probe x))
             (defun mixed-probe ()
               (declare (inline inline-probe))
               (let ((n 0))
                 (flet ((below-zero (x) (declare (ignore x)) t))
                   (list (multiple-value-list (inline-probe (incf n) (incf n)))
                         (multiple-value-list (funcall #'inline-probe -1 7))
                         (locally (declare (notinline inline-probe)) (inline-probe n))
                         n))))
             (defun inline-probe (x &optional y) (declare (ignore y)) (+ 100 x))
             (format t "~&PROCLAIM ~D ~D~%" (proclaimed-probe 1) (restored-probe 1))
             (declaim (inline countdown))
             (defun countdown (n) (if (zerop n) :done (countdown (1- n))))
             (format t "~&RECURSIVE ~S ~S~%" (countdown 10000)
                     (labels ((down (n) (if (zerop n) :done (down (1- n)))))
                       (declare (inline down))
                       (down 10000)))
             (declaim (inline (setf inline-cell)))
             (defun (setf inline-cell) (value cell) (setf (car cell) value))
             (defun early-store (x) (funcall #'(setf inline-cell) 42 x))
             (defun (setf inline-cell) (value cell) (declare (ignore value cell)) :changed)
             (format t "~&SETTER ~S~%" (early-store (list nil)))
             (format t "~&INLINE ~S ~S ~S~%" (multiple-value-list (early-probe 4))
                     (late-probe 4) (mixed-probe))
             (format t "~&LOCAL ~S~%"
                     (let ((n 3))
                       (flet ((bump (x) (incf n x)))
                         (declare (inline bump))
                         (list (bump 2) (bump 4) (locally (declare (notinline bump)) (bump 1)) n))))))))
    (is (search "INLINE (5 4) 104 ((3 1) (0 7) 102 2)" output) "~A" output)
    (is (search "SETTER 42" output))
    (is (search "PROCLAIM 101 2" output))
    (is (search "RECURSIVE :DONE :DONE" output))
    (is (search "LOCAL (5 9 10 10)" output))))

(defparameter *inline-evaluation-cases*
  '((order (defun f1 (a b c) (list c b a a)) (f1 (tr 1) (tr 2) (tr 3)))
    (unused (defun f1 (a b) (declare (ignore a)) b) (f1 (tr 1) (tr 2)))
    (optional (defun f1 (a &optional (b (tr (+ a 1)) b?) (c (tr (+ b 1)))) (list a b b? c))
     (list (f1 (tr 1)) (f1 (tr 1) (tr 9)) (f1 (tr 1) (tr nil) (tr 3))))
    (key (defun f1 (a &key (b (tr 5)) (c (tr b) c?)) (list a b c c?)) (list (f1 (tr 1) :c (tr 2) :b (tr 3)) (f1 0 :b (tr 1) :b (tr 2))))
    (rest (defun f1 (a &rest r) (setf (car r) :x) (list a r r)) (f1 (tr 1) (tr 2) (tr 3)))
    (assigned (defun f1 (a) (setq a (+ a 1)) (incf a) a) (cl:let ((x 5)) (list (f1 x) x (f1 (tr x)) x)))
    (arguments (defun f1 (a b) (list a b)) (cl:let ((x 1)) (list (f1 x (setq x 2)) (f1 (incf x) (incf x)) x)))
    (caller-assigns (defun f1 (a g) (funcall g) a) (cl:let ((x 1)) (list (f1 x (lambda () (setq x 2))) x)))
    (special-argument (defvar *inlined* 1) (defun f1 (a) (cl:let ((*inlined* 2)) (list a *inlined*)))
     (list (f1 *inlined*) (cl:let ((*inlined* 5)) (f1 *inlined*))))
    (nested (defun f1 (a b) (- a b)) (f1 (f1 (tr 10) (tr 3)) (f1 (tr 5) (tr 1))))
    (exits (defun f1 (a b) (when (= a 1) (return-from f1 (tr :early))) (list a b))
     (list (f1 (tr 1) (tr 2)) (block nil (f1 (tr 3) (return (tr 4))))))
    (values (defun f1 (a) (values a (+ a 1))) (multiple-value-call #'list (f1 (tr 1)) (values (f1 2))))
    (captures (defun g1 (x) (list :global x)) (defun f1 (x) (cl:let ((y (* x 10))) (g1 (+ x y))))
     (cl:let ((y 3)) (flet ((g1 (x) (list :local x))) (list (f1 y) (g1 y)))))
    (setter (defun f1 (x) (car x)) (defun (setf f1) (v x) (setf (car x) v))
     (cl:let ((c (list 1 2))) (list (incf (f1 (progn (tr :c) c))) c)))
    (cleanup (defun f1 (a) (unwind-protect (tr a) (tr :cleanup))) (list (f1 (tr 1)) (block nil (f1 (return (tr 2))))))
    ;; loops and closures
    (loop (defun f1 (n g) (cl:let ((s '())) (dotimes (i n (nreverse s)) (push (funcall g i) s))))
     (cl:let ((k 10)) (list (f1 (tr 3) (lambda (i) (tr (* i (incf k))))) (f1 2 #'list) k)))
    (loop-closures (defun f1 (n) (cl:let ((fs '())) (dotimes (i n fs) (cl:let ((j i)) (push (lambda () (incf j)) fs)))))
     (mapcar (lambda (f) (list (funcall f) (funcall f))) (append (f1 3) (f1 2))))
    (jump-from-closure (defun f1 (n) (cl:let ((k 0)) (tagbody again (mapc (lambda (x) (when (and (= x 2) (< (incf k) n)) (go again))) (list 1 2 3))) (tr k)))
     (list (f1 3) (f1 5)))
    (local-recursion (defun f1 (n g) (labels ((down (k acc) (if (= k 0) acc (down (- k 1) (cons (funcall g k) acc))))) (down n '())))
     (list (f1 3 #'tr) (f1 2 (lambda (x) (f1 x #'-)))))
    (local-notinline (defun f1 (x) (flet ((h (y) (tr y))) (declare (notinline h)) (h (+ x 1)))) (list (f1 1) (f1 2)))
    (thunk (defun f1 (thunk) (unwind-protect (funcall thunk) (tr :out)))
     (list (block b (f1 (lambda () (return-from b (tr 1))))) (f1 (lambda () (f1 (lambda () (tr 2)))))))
    (handler (defun f1 (thunk) (handler-case (funcall thunk) (error () (tr :caught))))
     (list (f1 (lambda () (error 'type-error :datum 1 :expected-type 'cons))) (f1 (lambda () (tr 5)))))
    ;; a DEFUN that is not at toplevel replaces the body too
    (redefined (defun f1 (x) (list :old x)) (cl:let ((n 0)) (defun f1 (x) (list :new x (incf n)))) (list (f1 (tr 1)) (f1 (tr 2)))))
  "(name definition... call): what F1 and G1 are, and a form that calls them; TR notes its argument and returns it.")

(defun inline-evaluation-parts (policies)
  "The cases with the functions declaimed as each of POLICIES says (NIL: not at all): a list of (definitions calls).  The
calls print a line, the value and what TR noted."
  (labels ((renamed (form suffix)
             (cond ((member form '(f1 g1)) (intern (format nil "~A-~A" form suffix) (symbol-package 'f1)))
                   ((consp form) (cons (renamed (car form) suffix) (renamed (cdr form) suffix)))
                   (t form))))
    (mapcan (lambda (entry)
              (destructuring-bind (name . forms) entry
                (mapcar (lambda (policy)
                          (let* ((suffix (format nil "~A-~A" name policy))
                                 (f (renamed 'f1 suffix))
                                 (run (renamed 'g1 (format nil "RUN-~A" suffix))))
                            `((,@(when policy `((declaim (,policy ,f (setf ,f)))))
                               ,@(renamed (butlast forms) suffix))
                              ((defun ,run () ,@(renamed (last forms) suffix))
                               (setq *noted* '())
                               (format t "~&EVALUATED ~A ~S ~S~%" ,suffix (,run) (reverse *noted*))))))
                        policies)))
            *inline-evaluation-cases*)))

(defparameter *inline-evaluation-start* '((defvar *noted* '()) (defun tr (x) (push x *noted*) x))
  "What the cases' calls use.")

(defun evaluated-lines (text)
  "The lines the cases printed in TEXT."
  (remove-if-not (lambda (line) (eql (search "EVALUATED " line) 0)) (text-lines (remove #\Return text))))

(defun host-evaluated-lines (forms)
  "The lines the cases FORMS print on the host."
  (evaluated-lines (with-output-to-string (*standard-output*)
                     (let ((*print-pretty* nil) (*error-output* (make-broadcast-stream)))
                       (handler-bind ((warning #'muffle-warning)) (mapc #'eval forms))))))

(test inline-evaluation
  "A call evaluates its arguments once, in order and in the caller's scope whatever is declared INLINE: the host's results."
  (let* ((forms (append *inline-evaluation-start*
                        (apply #'append (apply #'append (inline-evaluation-parts '(nil inline notinline))))))
         (djos-clc::*verify-ir* t)
         (host (host-evaluated-lines forms))
         (guest (evaluated-lines (boot-split (cons '(in-package "DJOS-CLC-TEST") forms)))))
    (is (= (* 3 (length *inline-evaluation-cases*)) (length host) (length guest)))
    (mapc (lambda (line other) (is (string= line other))) host guest)))

(test inline-across-units
  "The cases of INLINE-EVALUATION with the functions in one unit of a build and the calls in the next: the host's results,
from bodies that were saved and copied (D202)."
  (split-runtime)
  (let* ((djos-clc::*verify-ir* t)
         (parts (inline-evaluation-parts '(inline)))
         (definitions (append *inline-evaluation-start* (mapcan (lambda (part) (copy-list (first part))) parts)))
         (calls (mapcan (lambda (part) (copy-list (second part))) parts))
         (host (host-evaluated-lines (append definitions calls))))
    (flet ((unit (name forms)
             (djos-clc::unit-object-bytes (list* '(djos-system::compile-mode :normal :dump-macros t)
                                                 '(in-package "DJOS-CLC-TEST") forms)
                                          :name name)))
      (let* ((out-of-line (unit "CALLS" calls))
             (djos-clc::*inline-bodies* (make-hash-table :test #'eq))
             (first-unit (unit "DEFINITIONS" definitions))
             (saved (hash-table-count djos-clc::*inline-bodies*))
             (second-unit (unit "CALLS" calls)))
        ;; a function for each case but REDEFINED, whose last DEFUN is not at toplevel, and SETTER's second one
        (is (= (length *inline-evaluation-cases*) saved))
        (is (not (equalp out-of-line second-unit)))
        (let ((guest (evaluated-lines (boot-split '() :extra-files (list (cons "/boot/ya.fasl" (fasl-bundle (list first-unit)))
                                                                          (cons "/boot/yb.fasl" (fasl-bundle (list second-unit))))))))
          (is (= (length *inline-evaluation-cases*) (length host) (length guest)))
          (mapc (lambda (line other) (is (string= line other))) host guest))))))

(test compiler-let
  "Compile under nested, parallel dynamic bindings without emitting them."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defparameter *clt-mode* 99)
             (djos-let:compiler-let ((*clt-mode* 7))
               (defmacro clt-mode () (symbol-value '*clt-mode*))
               (defun clt-probe (x)
                 (list (clt-mode)
                       (djos-let:compiler-let ((*clt-mode* 8)
                                               (old (symbol-value '*clt-mode*)) unset)
                         (macrolet ((previous () (symbol-value 'old))
                                    (missing () (symbol-value 'unset)))
                           (list x (clt-mode) (previous) (missing) *clt-mode*)))
                       (clt-mode))))
             (format t "~&CLT ~S~%" (clt-probe 42))
             (format t "~&CLT-EVAL ~S~%"
                     (list (special-operator-p 'djos-let:compiler-let)
                           (eval '(djos-let:compiler-let ((*clt-mode* 17))
                                    (symbol-value '*clt-mode*)))
                           *clt-mode*))))))
    (is (search "CLT (7 (42 8 7 NIL 99) 7)" output) "~A" output)
    (is (search "CLT-EVAL (T 17 99)" output) "~A" output)))

(test continuations
  "Copy live frames and TLS across collection and repeated invocation, crossing
only distinct dynamic extents. Entry hooks see their own outer bindings."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *saved* nil)
             (defvar *events* nil)
             (defvar *scope* :global)
             (defun note-wind (event) (push (list event *scope*) *events*))
             (defun cc-inner ()
               (let ((*scope* :middle))
                 (djos-system::dynamic-wind
                  (lambda () (note-wind :in))
                  (lambda ()
                    (let ((*scope* (list :local)))
                      (unwind-protect
                           (let ((args (multiple-value-list
                                        (djos-system::call-with-current-continuation
                                         (lambda (k) (setq *saved* k) (values :first nil))))))
                             (format t "~&CC-VALUES ~S ~S~%" args *scope*)
                             (setq *scope* :changed))
                        (note-wind :plain))))
                  (lambda () (note-wind :out)))))
             (defvar *visits* 0)
             (defun cc-outer ()
               (let ((*scope* :outer))
                 (djos-system::dynamic-wind
                  (lambda () (note-wind :open)) #'cc-inner (lambda () (note-wind :close)))))
             (cc-outer)
             (format t "~&CC-WIND ~S~%" (reverse *events*))
             (setq *events* nil)
             (incf *visits*)
             (when (< *visits* 3)
               (djos-system::%gc 3)
               (let ((*scope* :other))
                 (unwind-protect
                      (if (= *visits* 1) (funcall *saved* 17 25) (funcall *saved*))
                   (note-wind :leave))))
             (format t "~&CC-END ~S ~S ~S~%" *scope* (djos-system::%interrupt-mask)
                     (djos-system::gc-verify))
             (setq *events* nil)
             (djos-system::dynamic-wind
              (lambda () (note-wind :enter))
              (lambda ()
                (unwind-protect
                     (format t "~&CC-ESCAPE ~S~%"
                             (+ 1 (djos-system::call/cc (lambda (exit) (funcall exit 41) 0))))
                  (note-wind :unwind)))
              (lambda () (note-wind :exit)))
             (format t "~&CC-COMMON ~S~%" (reverse *events*))
             (format t "~&CC-THREAD ~S~%"
                     (djos-system::join-thread
                      (djos-system::make-thread
                       (lambda () (handler-case (funcall *saved*) (error () :rejected))))))
             (format t "~&CC-EVAL ~S~%"
                     (eval (read-from-string "(call/cc (lambda (escape) (funcall escape :ok) :wrong))")))
             (format t "~&CC-OVERRIDE ~S~%"
                     (catch 'override
                       (unwind-protect (funcall *saved* :wrong) (throw 'override :cleanup))))
             (setq *events* nil *saved* nil)
             (let ((answer
                     (catch 'outside
                       (djos-system::dynamic-wind
                        (lambda () (note-wind :before) (when *saved* (throw 'outside :escaped)))
                        (lambda ()
                          (catch 'outside
                            (djos-system::call/cc (lambda (k) (setq *saved* k) :initial))))
                        (lambda () (note-wind :after))))))
               (when (eq answer :initial) (funcall *saved* :wrong))
               (format t "~&CC-HOOK ~S ~S~%" answer (reverse *events*)))
             (format t "~&CC-KERNEL ~S~%"
                     (handler-case
                         (djos-system::%call-with-kernel-lock
                          (lambda () (djos-system::call/cc (lambda (k) :wrong))))
                       (error () :rejected)))
             (setq *events* nil)
             (defun cc-sibling (name)
               (djos-system::dynamic-wind
                (lambda () (push name *events*))
                (lambda ()
                  (if (eq name :left)
                      (djos-system::call/cc (lambda (k) (setq *saved* k) :first))
                      (funcall *saved* :again)))
                (lambda () (push :out *events*))))
             (djos-system::dynamic-wind
              (lambda () (push :open *events*))
              (lambda ()
                (when (eq (cc-sibling :left) :first) (cc-sibling :right)))
              (lambda () (push :close *events*)))
             (format t "~&CC-SIBLING ~S~%" (reverse *events*))
             (defvar *cc-lock* (djos-system::make-mutex))
             (let ((answer
                     (djos-system::call-with-mutex
                      *cc-lock*
                      (lambda ()
                        (let ((value (djos-system::call/cc (lambda (k) (setq *saved* k) :first))))
                          (list value (djos-system::holding-mutex? *cc-lock*)))))))
               (when (eq (first answer) :first) (funcall *saved* :again))
               (format t "~&CC-LOCK ~S ~S~%" answer (djos-system::holding-mutex? *cc-lock*)))
             (format t "~&CC-MASK ~S ~S~%"
                     (djos-system::without-interrupts
                       (djos-system::call/cc
                        (lambda (k) (djos-system::with-interrupts (funcall k))))
                       (djos-system::%interrupt-mask))
                     (djos-system::%interrupt-mask)))
           :timeout 60)))
    (flet ((has (text)
             (is (search text output) "Missing ~S:~%~A" text (subseq output (max 0 (- (length output) 1500))))))
      (has "CC-VALUES (:FIRST NIL) (:LOCAL)")
      (has "CC-VALUES (17 25) (:LOCAL)")
      (has "CC-VALUES NIL (:LOCAL)")
      (has "CC-WIND ((:LEAVE :OTHER) (:OPEN :OUTER) (:IN :MIDDLE) (:PLAIN :CHANGED) (:OUT :MIDDLE) (:CLOSE :OUTER))")
      (has "CC-END :GLOBAL 0 0")
      (has "CC-ESCAPE 42")
      (has "CC-COMMON ((:ENTER :GLOBAL) (:UNWIND :GLOBAL) (:EXIT :GLOBAL))")
      (has "CC-THREAD :REJECTED")
      (has "CC-EVAL :OK")
      (has "CC-OVERRIDE :CLEANUP")
      (has "CC-HOOK :ESCAPED ((:BEFORE :GLOBAL) (:AFTER :GLOBAL) (:BEFORE :GLOBAL))")
      (has "CC-LOCK (:AGAIN T) NIL")
      (has "CC-KERNEL :REJECTED")
      (has "CC-SIBLING (:OPEN :LEFT :OUT :RIGHT :OUT :LEFT :OUT :CLOSE)")
      (has "CC-MASK 1 0"))))

(test amb
  "Enumerate a search in depth-first order and retry across a GC, dynamic
bindings and a nested search. Workers must not inherit the listener's choices."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *answers* nil)
             (defvar *color* :outside)
             (handler-case
                 (djos-system::with-amb
                   (let* ((*color* (apply #'djos-system::amb '(:red :blue)))
                          (n (djos-system::amb nil 1 2)))
                     (push (list *color* n) *answers*)
                     (setq *color* :changed)
                     (djos-system::amb)))
               (djos-system::amb-exhausted ()
                 (format t "~&AMB-ALL ~S ~S~%" (reverse *answers*) *color*)))
             (let ((x (djos-system::amb 1 2)))
               (when (= x 1)
                 (djos-system::with-amb (djos-system::amb :unused :wrong))
                 (format t "~&AMB-THREAD ~S~%"
                         (djos-system::join-thread
                          (djos-system::make-thread
                           (lambda ()
                             (handler-case (djos-system::amb)
                               (djos-system::amb-exhausted () :empty))))))
                 (djos-system::%gc 3)
                 (djos-system::amb))
               (format t "~&AMB-RETRY ~S~%" x))
             (format t "~&AMB-EVAL ~S~%"
                     (eval (read-from-string
                            "(with-amb (let ((x (amb 1 2 3)) (y (amb 4 5)))
                               (unless (= (+ x y) 8) (amb)) (list x y)))")))
             (format t "~&AMB-END ~S~%"
                     (handler-case (djos-system::amb)
                       (djos-system::amb-exhausted () :empty))))
           :timeout 60)))
    (is (search "AMB-ALL ((:RED NIL) (:RED 1) (:RED 2) (:BLUE NIL) (:BLUE 1) (:BLUE 2)) :OUTSIDE" output))
    (is (search "AMB-THREAD :EMPTY" output))
    (is (search "AMB-RETRY 2" output))
    (is (search "AMB-EVAL (3 5)" output))
    (is (search "AMB-END :EMPTY" output))))

(test integer-specialization
  "Exercise both ends of the target range, guard scope, assignment and mixed numeric dispatch."
  (let ((output
          (boot-split
           '((defun checked-product (x y)
               (declare (type fixnum x y))
               (* x y))
             (defun checked-step (x delta)
               (declare (fixnum x delta))
               (values (+ x delta) (- x delta)))
             (defun blend (x y)
               (declare (type (unsigned-byte 8) x y))
               (let ((difference (- x y)))
                 (list (* difference difference) (+ (* x 3) (* y 5)) (< x y))))
             (defun guarded (x)
               (if (djos-system::fixnum? x) (< x 0) (+ x 1)))
             (defun changed (x y)
               (if (djos-system::fixnum? x) (setq x y))
               (let ((z 1)) (setq z x) (+ z 1)))
             (format t "~&LIMITS ~S~%"
                     (list (checked-product -4611686018427387904 -1)
                           (nth-value 0 (checked-step 4611686018427387903 1))
                           (nth-value 1 (checked-step -4611686018427387904 1))))
             (format t "~&BOUNDS ~S ~S~%" (blend 0 255) (blend 255 0))
             (format t "~&GENERIC ~S~%"
                     (list (guarded -1) (guarded 3) (guarded 1/2) (changed 1 1/2)
                           (let* ((x :old) (x (if (eq x :old) 5 0))) (declare (fixnum x)) (+ x 1))))
             (defun at-index (v i) (declare (fixnum i)) (svref v i))
             (format t "~&INDEX ~S~%"
                     (mapcar (lambda (i) (handler-case (at-index #(7) i) (type-error () :bad)))
                             '(0 -1 1 :not-an-index)))))))
    (is (search "LIMITS (4611686018427387904 4611686018427387904 -4611686018427387905)" output) "~A" output)
    (is (search "BOUNDS (65025 1275 T) (65025 765 NIL)" output))
    (is (search "GENERIC (T NIL 3/2 3/2 6)" output))
    (is (search "INDEX (7 :BAD :BAD :BAD)" output))))

(test checked-integers
  "Check type failures before publication, including boxed stores, and preserve THE's values."
  (let ((output
          (boot-split
           '((declaim (optimize (safety 3)))
             (defun checked-add (x y)
               (declare (fixnum x) (type (unsigned-byte 8) y))
               (+ x y))
             (defun rejection (thunk)
               (handler-case (funcall thunk)
                 (type-error (c) (list (type-error-datum c) (type-error-expected-type c)))))
             (format t "~&CHECK ~S~%"
                     (list (rejection (lambda () (checked-add :bad 2)))
                           (rejection (lambda () (checked-add 2 -1)))
                           (rejection (lambda () (checked-add 2 256)))
                           (checked-add 3 255)))
             (let ((x 5))
               (declare (type fixnum x))
               (format t "~&STORE ~S ~D~%" (rejection (lambda () (setq x :bad))) x))
             (format t "~&UNUSED ~S ~S~%"
                     (rejection (lambda () (let ((x :bad)) (declare (fixnum x)) :ignored)))
                     (rejection (lambda () (the fixnum :bad) :ignored)))
             (format t "~&MVB ~S~%"
                     (rejection (lambda () (multiple-value-bind (x y) (values 1 :bad)
                                             (declare (fixnum x y)) y))))
             (let ((count 0))
               (format t "~&CHECKED-VALUES ~S ~D~%"
                       (multiple-value-list (the fixnum (values (incf count) :second))) count))))))
    (is (search "CHECK ((:BAD FIXNUM) (-1 (UNSIGNED-BYTE 8)) (256 (UNSIGNED-BYTE 8)) 258)" output) "~A" output)
    (is (search "STORE (:BAD FIXNUM) 5" output))
    (is (search "UNUSED (:BAD FIXNUM) (:BAD FIXNUM)" output))
    (is (search "MVB (:BAD FIXNUM)" output))
    (is (search "CHECKED-VALUES (1 :SECOND) 1" output))))

(test checked-floats
  "At safety 3 declared floats (D183, D223) are checked at bindings, stores and THE in compiled code, on an operation's
fast and slow paths. Corpus declared-floats has the rest."
  (let ((output
          (boot-split
           '((declaim (optimize (safety 3)))
             (defun rejection (function &rest arguments)
               (handler-case (apply function arguments)
                 (type-error (c) (list (type-error-datum c) (type-error-expected-type c)))))
             (defun single-product (a b) (declare (single-float a b)) (* a b 2))
             (defun double-sum (a b) (declare (type double-float a) (type (double-float 0d0) b)) (+ a b 1))
             (defun accumulate (x) (let ((s 1.0)) (declare (single-float s)) (setq s (* s x)) s))
             (format t "~&PARAMETERS ~S~%"
                     (list (single-product 1.5 2.0) (rejection #'single-product 1 2.0) (rejection #'single-product 1.0 2d0)
                           (double-sum 1d0 2d0) (rejection #'double-sum 1.0 2d0) (rejection #'double-sum 1d0 nil)))
             (format t "~&RESULTS ~S~%"
                     (list (accumulate 2.5) (accumulate 3) (accumulate 1/2) (rejection #'accumulate 2d0)
                           (rejection #'accumulate #c(1.0 2.0)) (rejection #'accumulate :bad)))
             (let ((s 1d0))
               (declare (double-float s))
               (format t "~&STORE ~S ~S~%" (rejection (lambda (x) (setq s x)) 1.0) s))
             (format t "~&UNUSED ~S ~S~%"
                     (rejection (lambda (x) (let ((y x)) (declare (single-float y)) :ignored)) 1d0)
                     (rejection (lambda (x) (the double-float x) :ignored) 1.0))
             (format t "~&MVB ~S~%"
                     (rejection (lambda (x) (multiple-value-bind (a b) (values 1.0 x) (declare (single-float a b)) (+ a b))) 2))
             (format t "~&FLOAT-VALUES ~S~%" (multiple-value-list (the single-float (values 1.0 :second))))))))
    (is (search "PARAMETERS (6.0 (1 SINGLE-FLOAT) (2.0d0 SINGLE-FLOAT) 4.0d0 (1.0 DOUBLE-FLOAT) (NIL (DOUBLE-FLOAT 0.0d0)))" output) "~A" output)
    (is (search "RESULTS (2.5 3.0 0.5 (2.0d0 SINGLE-FLOAT) (#C(1.0 2.0) SINGLE-FLOAT) (:BAD " output))
    (is (search "STORE (1.0 DOUBLE-FLOAT) 1.0d0" output))
    (is (search "UNUSED (1.0d0 SINGLE-FLOAT) (1.0 DOUBLE-FLOAT)" output))
    (is (search "MVB (2 SINGLE-FLOAT)" output))
    (is (search "FLOAT-VALUES (1.0 :SECOND)" output))))

(test malformed-code
  "Malformed code SBCL lets pass, or reports as another error than a PROGRAM-ERROR; corpus malformed has the rest (D223)."
  (let ((output
          (boot-split
           '((defmacro fails-to-expand (x) (if (eq x 1) (error "no such thing") x))
             (defun outcome (form) (handler-case (eval form) (program-error () :malformed) (error () :error)))
             (format t "~&MALFORMED ~S~%"
                     (remove :malformed
                             (mapcar (lambda (form) (list (outcome form) form))
                                     '((quote) (quote a b) (eval-when) (cond 5) (cond (nil 1) 5) (function) (function car cdr) (labels) (macrolet) (load-time-value) (if . 1) (list 1 . 2) (progn 1 . 2)
                                       (setq *print-base*) (locally (declare 5) 1) (let ((x 1)) (declare (type)) x) (fails-to-expand 1)))
                             :key #'first))
             (format t "~&FINE ~S~%"
                     (mapcar #'outcome '((fails-to-expand 2) (tagbody nil nil) (let ((x :symbol)) (declare (unheard-of x)) x)
                                         (flet ((f () 1) (f () 2)) (declare (ignorable (function f))) 3))))))))
    (is (search "MALFORMED NIL" output) "~A" output)
    (is (search "FINE (2 NIL :SYMBOL 3)" output) "~A" output)))

(test declaration-policy
  "Declared types are checked only at safety 3 (D223): elsewhere a wrong one passes, in compiled code and in the evaluator.
PROCLAIM sets the evaluator's quality, a function keeps what it was defined under, and LOAD restores it."
  (let ((output
          (boot-split
           '((defun outcome (thunk) (handler-case (funcall thunk) (type-error () :type-error)))
             (defmacro outcomes (&rest forms) `(list ,@(mapcar (lambda (form) `(outcome (lambda () ,form))) forms)))
             (defstruct loose (slot 0 :type fixnum))
             (format t "~&DEFAULT ~S~%"
                     (outcomes (the fixnum :a) (let ((x :a)) (declare (fixnum x)) x) (let ((x 1)) (declare (double-float x)) (setq x :a) x)
                               (multiple-value-bind (x) :a (declare (string x)) x) (loose-slot (make-loose :slot :a))
                               (let ((s (make-loose))) (setf (loose-slot s) :a)) (funcall (lambda (x y) (declare (double-float x y)) (+ x y)) 1 2)))
             (defun trusting (x) (declare (optimize (speed 3) (safety 0)) (fixnum x)) x)
             (format t "~&TRUSTED ~S~%" (outcomes (trusting :a) (locally (declare (optimize speed)) (the (integer 0 5) :a))
                                                  (locally (declare (optimize speed (safety 3))) (the (integer 0 5) :a))))
             (defun evaluated (form) (outcome (lambda () (eval form))))
             (let ((forms '((the fixnum :a) (let ((x :a)) (declare (fixnum x)) x) (let ((x 1)) (declare (fixnum x)) (setq x :a) x)
                            (locally (declare (optimize (safety 3))) (the fixnum :a)) (defined-loosely :a))))
               (eval '(defun defined-loosely (x) (declare (fixnum x)) x))
               (format t "~&EVALUATED ~S~%" (mapcar #'evaluated forms))
               (proclaim '(optimize (safety 3)))
               (format t "~&PROCLAIMED ~S~%" (mapcar #'evaluated forms))
               (eval '(defun defined-strictly (x) (declare (fixnum x)) (list (the symbol x))))
               (with-input-from-string (s "(declaim (optimize (safety 0) (speed 3)))") (load s))
               (format t "~&LOADED ~S~%" (list djos-system::*safety* djos-system::*speed*))
               (proclaim '(optimize (safety 1)))
               (format t "~&KEPT ~S~%" (list (evaluated '(defined-strictly :a)) (evaluated '(defined-strictly 1)))))))))
    (is (search "DEFAULT (:A :A :A :A :A :A 3)" output) "~A" output)
    (is (search "TRUSTED (:A :A :TYPE-ERROR)" output) "~A" output)
    (is (search "EVALUATED (:A :A :A :TYPE-ERROR :A)" output) "~A" output)
    (is (search "PROCLAIMED (:TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :TYPE-ERROR :A)" output) "~A" output)
    (is (search "LOADED (3 1)" output) "~A" output)
    (is (search "KEPT (:TYPE-ERROR :TYPE-ERROR)" output) "~A" output)))

(test binding-parity
  "Run identical binding forms through CLC and EVAL, checking both against explicit results."
  (signals error (macroexpand-1 '(let again)))
  (signals error (djos-clc::named-let-form '(cl:let again)))
  (let* ((cases
           '(((let ((x 7) (order 0))
                (let again ((x (incf order)) (y (list x (incf order))))
                  (list x y order)))
              (1 (7 2) 2))
             ((let ((x 9))
                (declare (special x))
                (flet ((current () (declare (special x)) x))
                  (list (let again ((x (1+ (current)))) (declare (special x)) (current))
                        (current))))
              (10 9))
             (((lambda (x &optional (y (1+ x) yp) &key (z (1+ y) zp))
                 (list y yp z zp)) 3)
              (4 nil 5 nil))
             (((lambda (x &optional (y x yp) &key (z y zp)) (list y yp z zp))
               3 nil :z 7 :z 8)
              (nil t 7 t))
             ((handler-case (funcall (lambda (&key x) x) :x)
                (program-error () :odd)) :odd)
             ((handler-case (funcall (lambda (&key x) x) :y 1)
                (program-error () :unknown)) :unknown)))
         (output (boot-split
                  (cons '(format t "~&MISSING-BINDINGS ~S~%"
                                 (handler-case (eval '(cl:let again)) (error () :rejected)))
                        (mapcar (lambda (case index)
                                  (destructuring-bind (form expected) case
                                    `(format t "~&PARITY ~D ~S ~S~%" ,index
                                             (equal ,form ',expected) (equal (eval ',form) ',expected))))
                                cases '(0 1 2 3 4 5))))))
    (is (search "MISSING-BINDINGS :REJECTED" output) "~A" output)
    (dotimes (i (length cases))
      (is (search (format nil "PARITY ~D T T" i) output) "~A" output))))

(test named-let
  "Scheme's named LET, a DJOS extension: (LET NAME ((VAR INIT) ...) ...) and the macro NAMED-LET
(in COMMON-LISP-USER), compiled and interpreted.  A call in tail position loops a million times in
constant stack; a call elsewhere recurses; the initial values are computed outside the loop's
scope; a bare variable is bound to NIL; (LET () ...) is still CL's."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (format t "~&NL-SUM ~D~%"
                                      (djos-system::named-let next ((i 0) (acc 0))
                                        (if (= i 1000000) acc (next (1+ i) (+ acc i)))))
                              (format t "~&NL-FACT ~D~%"
                                      (djos-system::named-let fact ((n 20))
                                        (if (= n 0) 1 (* n (fact (1- n))))))
                              (format t "~&NL-SCOPE ~S~%"
                                      (let ((x 7))
                                        (djos-system::named-let walk ((x (list x x)) (seen))
                                          (if (null x) seen (walk (rest x) (cons (first x) seen))))))
                              (format t "~&NL-INIT ~D~%"
                                      (flet ((step-of (x) (* x 10)))
                                        (djos-system::named-let step-of ((i (step-of 4))) i)))
                              (format t "~&NL-LET ~D~%"
                                      (let next ((i 0) (acc '())) (if (= i 5) (length acc) (next (1+ i) (cons i acc)))))
                              (format t "~&NL-EVAL ~S~%"
                                      (eval '(let next ((i 0) (acc 1)) (if (= i 100000) acc (next (1+ i) (- acc))))))
                              (format t "~&NL-PLAIN ~S~%" (let () :empty))
                              (format t "~&NL-FOLDS ~S~%"
                                      (list (fold-left (lambda (state x) (cons x state)) '() '(1 2 3))
                                            (fold-right #'cons '(1 2 3) '())
                                            (fold-left (lambda (state a b) (+ state (* a b))) 0 '(1 2 3) '(4 5 6 7))
                                            (fold-right (lambda (a b state) (cons (cons a b) state)) '(1 2) '(4 5 6) '())
                                            (fold-left #'+ 0 (make-list 100000 :initial-element 1))
                                            (eq (find-symbol "FOLD-LEFT" "COMMON-LISP-USER")
                                                (find-symbol "FOLD-LEFT" "DJOS-LET"))))
                              (format t "~&NL-USER ~S~%"
                                      (eq (find-symbol "NAMED-LET" "COMMON-LISP-USER") 'djos-system::named-let))))))
    (is (eql 499999500000 (output-number "NL-SUM" output)) "~A" output)
    (is (eql 2432902008176640000 (output-number "NL-FACT" output)) "~A" output)
    (is (search "NL-SCOPE (7 7)" output) "~A" output)
    (is (eql 40 (output-number "NL-INIT" output)) "an initial value saw the loop's name:~%~A" output)
    (is (eql 5 (output-number "NL-LET" output)) "LET with a name, compiled:~%~A" output)
    (is (eql 1 (output-number "NL-EVAL" output)) "LET with a name, interpreted:~%~A" output)
    (is (search "NL-PLAIN :EMPTY" output) "~A" output)
    (is (search "NL-FOLDS ((3 2 1) (1 2 3) 32 ((1 . 4) (2 . 5)) 100000 T)" output) "the folds:~%~A" output)
    (is (search "NL-USER T" output) "~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test inline-lap
  "Inline LAP (D94): %LAP loads Lisp values into named registers, untagging the :RAW ones, runs its
instructions in a pseudo-atomic section and returns a register, tagged when :RAW.  A compare-and-
swap on a word of the DMA pool succeeds, then fails; a macro emits the same loop label twice in one
function and each gets its own; a %LAP for effect only returns NIL; a list passed through a
register survives the collections a loop's allocation causes; the interpreter refuses %LAP."
  (let ((output (boot-split '((in-package "DJOS-CL-USER")
                              (defun lap-cas (address old new)
                                (djos-system::%lap ((:r8 address :raw) (:rax old :raw) (:rdx new :raw)) (:rax :raw)
                                  (lock (cmpxchg (@ :r8) :rdx))))
                              (defmacro count-to (n)
                                `(djos-system::%lap () (:rcx :raw)
                                   (xor :ecx :ecx) (:label :again) (add :rcx 1) (cmp :rcx ,n) (jne :again)))
                              (defun counts () (list (count-to 3) (count-to 5)))
                              (defun lap-identity (object) (djos-system::%lap ((:rdi object)) (:rdi)))
                              (defun lap-effect (x) (djos-system::%lap ((:rsi x)) nil (mov :rax :rsi)) x)
                              (let ((a (djos-system::%dma-allocate 4096)))
                                (djos-system::%mem-set32 a 7)
                                (let ((first (lap-cas a 7 9)) (after (djos-system::%mem-ref32 a)))
                                  (format t "~&LAP-CAS ~D ~D~%" first after))
                                (let ((first (lap-cas a 7 11)) (after (djos-system::%mem-ref32 a)))
                                  (format t "~&LAP-CAS-FAIL ~D ~D~%" first after)))
                              (format t "~&LAP-LABELS ~S~%" (counts))
                              (format t "~&LAP-EFFECT ~S ~S~%" (djos-system::%lap () nil) (lap-effect :sym))
                              (let ((x '()))
                                (dotimes (i 300000) (setq x (lap-identity (cons (make-string 4) (cons i x)))))
                                (format t "~&LAP-GC ~D ~D~%" (length x) (second x)))
                              (format t "~&LAP-EVAL ~A~%"
                                      (handler-case (eval '(djos-system::%lap () nil)) (error (e) (princ-to-string e))))))))
    (is (search "LAP-CAS 7 9" output) "~A" output)
    (is (search "LAP-CAS-FAIL 9 9" output) "~A" output)
    (is (search "LAP-LABELS (3 5)" output) "~A" output)
    (is (search "LAP-EFFECT NIL :SYM" output) "~A" output)
    (is (search "LAP-GC 600000 299999" output) "~A" output)
    (is (search "is for compiled code only" output) "~A" output)
    (is (search "DJOS: compiled code returned" output))))

(test failed-links
  "A rejected COFF unit must not consume code, object space or an image unit."
  (let* ((object (djos-clc::asm-object-bytes
                  '((:global :entry) (:label :entry) (call :missing-import) (ret))))
         (output
           (boot-split
            '((in-package "DJOS-CL-USER")
              (djos-system::load-warm-modules :verbose nil)
              (defun link-usage ()
                (list (length (djos-system::image-units))
                      (djos-system::%static-ref #.(djos-constants:static-root :unit-table))
                      (djos-system::iommu-console #.(djos-constants:console-offset :dma-limit))
                      (djos-system::iommu-console #.(djos-constants:console-offset :dma-next))
                      (djos-system::iommu-console #.(djos-constants:console-offset :code-next))))
              (let* ((bytes (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/bad")))
                     (reloc (djos-system::little-endian-u32 bytes 44))
                     (symbols (djos-system::little-endian-u32 bytes 8))
                     (failures 0))
                (let ((before (link-usage)))
                  (flet ((reject ()
                           (dotimes (i 3)
                             (handler-case (djos-system::link-unit bytes 0)
                               (error () (incf failures))))))
                    (reject)
                    ;; Turn the import into a reference to the entry, with a REL32
                    ;; addend that underflows when adjusted for the call's return PC.
                    (let* ((place (+ (djos-system::little-endian-u32 bytes 40)
                                     (djos-system::little-endian-u32 bytes reloc)))
                           (table (second before))
                           (capacity (djos-system::%word (+ table 8)))
                           (cursor (+ (djos-system::console-block) #.(djos-constants:console-offset :dma-next))))
                      (dotimes (i (djos-system::little-endian-u32 bytes 12))
                        (when (= 1 (djos-system::u16 bytes (+ symbols (* 18 i) 12)))
                          (djos-system::put-u32 bytes (+ reloc 4) i)))
                      (djos-system::put-u32 bytes place #x80000000)
                      (reject)
                      (format t "~&REL32 ~D ~S~%" failures (equal before (link-usage)))
                      (djos-system::put-u32 bytes place 0)
                      (unwind-protect
                           (progn
                             (djos-system::%word-set cursor (third before))
                             (let ((full (link-usage)))
                               (reject)
                               (format t "~&NO-OBJECT ~D ~S~%" failures (equal full (link-usage))))
                             (djos-system::%word-set cursor (- (third before) 4096))
                             (djos-system::%word-set (+ table 8) (first before))
                             (let ((full (link-usage)))
                               (reject)
                               (format t "~&NO-TABLE ~D ~S~%" failures (equal full (link-usage)))))
                        (djos-system::%word-set cursor (fourth before))
                        (djos-system::%word-set (+ table 8) capacity)))
                    (let ((valid (copy-seq bytes)))
                      (djos-system::put-u16 bytes (+ reloc 8) 0)
                      (reject)
                      (dotimes (i (djos-system::little-endian-u32 bytes 12))
                        (setf (aref bytes (+ symbols (* 18 i) 16)) 0))
                      (reject)
                      (format t "~&LINK-FAILED ~D ~S~%" failures (equal before (link-usage)))
                      (let ((address (djos-system::link-unit valid 0)))
                        (format t "~&LINK-RECOVERED ~S~%"
                                (and (= (1+ (first before)) (first (link-usage)))
                                     (= #xfffffffb (djos-system::%mem-ref32 (1+ address)))))))))))
            :extra-files (list (cons "/extra/bad" object)))))
    (is (search "REL32 6 T" output) "~A" output)
    (is (search "NO-OBJECT 9 T" output))
    (is (search "NO-TABLE 12 T" output))
    (is (search "LINK-FAILED 18 T" output))
    (is (search "LINK-RECOVERED T" output) "~A" output)))

(test boot-link
  "D125: the last member calls an earlier one by an eight-byte inline name
and a string-table name. The original member CRC still guards the copy."
  (let* ((first (djos-clc::asm-object-bytes
                 '((:global :add-eight) (:label :add-eight) (add :rdx 16) (ret)
                   (:global :add-more) (:label :add-more) (add :rdx 68) (ret))))
         (last (djos-clc::asm-object-bytes
                '((:global :start) (:label :start) (call :add-eight) (call :add-more) (ret))))
         (bundle (fasl-bundle (list first last))))
    (is (search "compiled code returned 42" (boot-bundle bundle :expect "compiled code returned 42")))
    (signals error (djos-kernel::kernel-program :bundle (fasl-bundle (list last))))
    (setf (aref bundle 12) (logxor 1 (aref bundle 12)))
    (is (search "bundle member CRC mismatch" (boot-bundle bundle :expect "bundle member CRC mismatch")))))

(defparameter *restricted-probe*
  '((defun restricted-entry () (djos-system::%fx+ 2 (twice 20)))
    (defun twice (n) (if (djos-system::%fx< n 0) 0 (djos-system::%fx* n 2))))
  "Runtime-free input shared by the restricted entry and stack tests.  The entry adds two
to the result of TWICE, keeping one operand live across the nested call.")

(test restricted-entry
  "A restricted unit runs directly as the embedded payload, without any CLC runtime."
  (let* ((bytes (djos-clc::unit-object-bytes *restricted-probe* :restricted-stack-bytes 112))
         (output (boot-bundle (member-frame bytes 0) :expect "DJOS: compiled code returned 42")))
    (is (search "DJOS: compiled code returned 42" output) "~A" output)))

(test restricted-iteration
  "Run 100,000 named-LET iterations in a restricted unit with a 192-byte stack budget.
Returning 42 checks that the back edge reuses the frame and swaps both values in parallel."
  (let* ((forms '((defun swap-many ()
                    (cl:let next ((n 100000) (left 42) (right 7))
                      (if (djos-system::%fx= n 0) left
                          (next (djos-system::%fx- n 1) right left))))))
         (bytes (djos-clc::unit-object-bytes forms :restricted-stack-bytes 192))
         (output (boot-bundle (member-frame bytes 0) :expect "DJOS: compiled code returned 42")))
    (is (search "DJOS: compiled code returned 42" output) "~A" output)))
