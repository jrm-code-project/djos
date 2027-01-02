;;; -*- mode: lisp; -*-
;;; CLC on the host.  The IR (D74): conversion, analysis and the verifier; then the
;;; optimizer (D75), lifting, and type inference.

(in-package "DJOS-CLC-TEST")

(in-suite clc)

(test restricted-stack
  "Check that the restricted stack bound includes the caller's live operand and argument
at a nested call.  Reject an undersized or missing bound and incompatible runtime mode."
  (multiple-value-bind (code bounds)
      (djos-clc:compile-unit-to-lap *restricted-probe* :restricted-stack-bytes 88)
    (is (equal '((restricted-entry . 88) (twice . 48)) bounds))
    (is (plusp (length (djos-clc::asm-object-bytes code)))))
  (signals error (djos-clc:compile-unit-to-lap *restricted-probe* :restricted-stack-bytes 87))
  (signals error (djos-clc:compile-unit-to-lap *restricted-probe* :restricted-stack-bytes nil))
  (signals error (djos-clc:compile-unit-to-lap *restricted-probe* :runtime t :restricted-stack-bytes 512))
  (is (plusp (length (djos-clc::unit-object-bytes
                      '((defun copy-byte (dst src)
                          (djos-system::%mem-set8 dst (djos-system::%mem-ref8 src))))
                      :restricted-stack-bytes 128)))))

(test restricted-effects
  "No unchecked call, implicit runtime fallback, dynamic state or escape into inline code."
  (dolist (body '((cons n nil) (if nil (cons n n) n) (+ n 1) (lambda () n)
                  (djos-system::%wait-word n 0 1) (djos-system::%thread-yield)
                  (unwind-protect n n) (catch n (throw n 0))
                  (let ((*s* n)) (declare (special *s*)) *s*)
                  (funcall n) (unknown n) (djos-system::%raw-call unknown n)
                  (djos-system::%lap () nil (nop)) (djos-system::%arg 1)
                  (cl:let next ((i n)) (djos-system::%fx+ (next i) 1))
                  (cl:let next ((i n)) (next i i))
                  (cl:let next ((i n)) (function next))
                  (cl:let next ((i n (cons n n))) i)
                  (probe) (probe n)))
    (signals error
      (djos-clc:compile-unit-to-lap `((defun probe (n) ,body)) :restricted-stack-bytes 1024)))
  (signals error
    (djos-clc:compile-unit-to-lap '((defun a () (b)) (defun b () (a))) :restricted-stack-bytes 1024))
  (signals error
    (djos-clc:compile-unit-to-lap '((defun a () (b)) (defun b () (cons nil nil))) :restricted-stack-bytes 1024)))

(defun analyzed-ir (form)
  "The root function whose body is FORM, converted in the null lexical environment, verified,
analyzed and verified again."
  (let ((root (djos-clc::make-fn :name 'root)))
    (let ((djos-clc::*current-fn* root) (djos-clc::*ltv-forms* '()) (djos-clc::*ltv-cells* '()))
      (setf (djos-clc::fn/body root) (djos-clc::convert form nil)))
    (djos-clc::verify-ir root)
    (djos-clc::analyze-function root)
    (djos-clc::verify-ir root :analyzed t)))

(defun ir-nodes (fn kind)
  "Return nodes of KIND in depth-first preorder through FN's body, descending into
each closure's function body when its closure node is visited."
  (let ((found '()))
    (labels ((walk (node)
               "Collect matching NODE before traversing nested functions and ordinary children."
               (when (eq (djos-clc::node/kind node) kind) (push node found))
               (when (djos-clc::closure-node? node)
                 (walk (djos-clc::fn/body (djos-clc::closure-node/fn node))))
               (djos-clc::map-children #'walk node)))
      (walk (djos-clc::fn/body fn)))
    (nreverse found)))

(test ir-closure-analysis
  "Check that analysis boxes an assigned capture but not a read-only one.  Nested closures
must list free variables in first-reference order, including variables carried for an inner closure."
  (let* ((root (analyzed-ir '(let ((n 0) (m 1) (k 2))
                              (lambda () (setq n (cons m n)) (lambda () (cons k m))))))
         (closures (mapcar #'djos-clc::closure-node/fn (ir-nodes root :closure)))
         (vars (djos-clc::bind-node/vars (first (ir-nodes root :bind)))))
    (destructuring-bind (n m k) vars
      (is (and (djos-clc::var/captured n) (djos-clc::var/assigned n) (djos-clc::var-boxed? n)))
      (is (and (djos-clc::var/captured m) (not (djos-clc::var-boxed? m))))
      (is (and (djos-clc::var/captured k) (not (djos-clc::var/assigned k))))
      ;; free lists in the order of first references; the outer closure carries the inner one's
      (is (equal (list n m k) (djos-clc::fn/free (first closures))))
      (is (equal (list k m) (djos-clc::fn/free (second closures)))))))

(test ir-exit-analysis
  "Distinguish local RETURN-FROM and GO nodes from exits that require unwinding across
closures, special bindings, protected forms or CATCH.  Check both node IDs and TAGBODY state."
  (flet ((return-ids (form)
           "Map FORM's analyzed RETURN nodes to booleans indicating nonlocal exit IDs."
           (mapcar (lambda (node) (and (djos-clc::return-node/id node) t))
                   (ir-nodes (analyzed-ir form) :return))))
    ;; local, from a closure, across a special binding, across UNWIND-PROTECT's protected form only
    (is (equal '(nil) (return-ids '(block b (return-from b 1)))))
    (is (equal '(t) (return-ids '(block b (lambda () (return-from b 1))))))
    (is (equal '(t nil) (return-ids '(block b (let ((x 1)) (declare (special x)) (return-from b x))
                                      (block c (let ((y 1)) (return-from c y)))))))
    ;; Exiting the cleanup must also restore the destination's interrupt mask.
    (is (equal '(t t) (return-ids '(block b (unwind-protect (return-from b 1) (return-from b 2))))))
    (is (equal '(nil) (return-ids '(unwind-protect nil (block b (return-from b 2))))))
    (let* ((root (analyzed-ir '(tagbody top (catch 'x (go top)) (go top))))
           (tb (djos-clc::tagbody-node/tb (first (ir-nodes root :tagbody)))))
      (is (djos-clc::tb/nonlocal tb))
      (is (equal '(t nil) (mapcar (lambda (node) (and (djos-clc::go-node/id node) t)) (ir-nodes root :go)))))))

(test ir-sexp-shape
  "Check the exact IR-SEXP representation of a lexical binding, conditional and global
call, and of a local block exit whose return node needs no nonlocal ID."
  (is (equal '(:bind ((:var x)) ((:const 1)) (:if (:ref (:var x)) (:gcall foo ((:const "a"))) (:const nil)))
             (djos-clc::ir-sexp (djos-clc::fn/body (analyzed-ir '(let ((x 1)) (if x (foo "a") nil)))))))
  (is (equal '(:block b (:return b nil (:const 1)))
             (djos-clc::ir-sexp (djos-clc::fn/body (analyzed-ir '(block b (return-from b 1))))))))

(test ir-verifier-rejects
  "Require the verifier to reject out-of-scope references and returns, malformed fields,
duplicate bindings and missing free variables after analysis, but accept a valid binding."
  (flet ((rejects? (body &rest keys)
           "Build a fresh function with BODY and return true if VERIFY-IR signals with KEYS."
           (let ((root (djos-clc::make-fn :name 'root)))
             (setf (djos-clc::fn/body root) (funcall body root))
             (handler-case (progn (apply #'djos-clc::verify-ir root keys) nil)
               (error () t)))))
    ;; a reference outside the variable's scope
    (is (rejects? (lambda (root) (djos-clc::make-ref-node (djos-clc::make-var 'x nil root)))))
    ;; a field of the wrong type
    (is (rejects? (lambda (root) (declare (ignore root)) (djos-clc::make-if-node 1 2 3))))
    ;; a variable bound twice
    (is (rejects? (lambda (root)
                    (let ((x (djos-clc::make-var 'x nil root)))
                      (djos-clc::make-bind-node (list x) (list djos-clc::+nil-node+)
                                                (djos-clc::make-bind-node (list x) (list djos-clc::+nil-node+)
                                                                          djos-clc::+nil-node+))))))
    ;; a RETURN outside its block
    (is (rejects? (lambda (root)
                    (djos-clc::make-return-node (djos-clc::make-blk :name 'b :owner root) djos-clc::+nil-node+))))
    ;; analyzed, but the closed-over variable is on no free list
    (is (rejects? (lambda (root)
                    (let* ((x (djos-clc::make-var 'x nil root))
                           (inner (djos-clc::make-fn :name 'inner :parent root
                                                     :body (djos-clc::make-ref-node x))))
                      (setf (djos-clc::var/captured x) t)
                      (djos-clc::make-bind-node (list x) (list djos-clc::+nil-node+)
                                                (djos-clc::make-closure-node inner))))
                  :analyzed t))
    ;; and a well-formed tree passes
    (is (not (rejects? (lambda (root)
                         (let ((x (djos-clc::make-var 'x nil root)))
                           (djos-clc::make-bind-node (list x) (list djos-clc::+nil-node+) (djos-clc::make-ref-node x)))))))))

(test labels-are-not-interned
  "The labels of a unit are uninterned and go with it: SBCL's space for interned keywords holds 63 MB and never grows,
and a build that interned its labels came within 2 MB of filling it."
  (let ((labels (remove-if-not #'lap::label?
                               (mapcar (lambda (item) (and (consp item) (eq (first item) :label) (second item)))
                                       (djos-clc:compile-unit-to-lap
                                        '((defun kept (f g) (multiple-value-prog1 (funcall f) (if (funcall g) (list f) g))))
                                        :name "UNINTERNED")))))
    (is (find-if (lambda (label) (search "-FIRST" (symbol-name label))) labels)) ; made from another label
    (is (null (remove-if-not (lambda (label) (and (eql 0 (search "UNINTERNED-" (symbol-name label)))
                                                  (or (symbol-package label) (find-symbol (symbol-name label) "KEYWORD"))))
                             labels)))))

(test ir-verifies-runtime
  "Compile the runtime as one unit, and each of *SEPARATE-RUNTIME-FILES* and each corpus separately, with IR verification
enabled before and after analysis.  Require every compilation to emit a nonempty object."
  (let ((djos-clc::*verify-ir* t))
    ;; first: its macros expand the corpora's forms
    (is (plusp (length (djos-clc::unit-object-bytes (runtime-forms) :name "RT" :runtime t))))
    (dolist (file *separate-runtime-files*)
      (is (plusp (length (djos-clc::unit-object-bytes (runtime-file-forms file) :name "RT" :runtime t)))))
    (dolist (corpus *corpora*)
      (is (plusp (length (djos-clc::unit-object-bytes (cons '(djos-system::compile-mode :normal :dump-macros t)
                                                             (read-test-forms corpus))
                                                       :name "TEST")))))))

;;; The optimizer (D75)

(defun optimized-sexp (form)
  "IR-SEXP of FORM's tree after analysis and optimization, verified."
  (let ((root (analyzed-ir form)))
    (djos-clc::optimize-function root)
    (djos-clc::verify-ir root :analyzed t)
    (djos-clc::ir-sexp (djos-clc::fn/body root))))

(defun lifted-sexps (form)
  "The IR-SEXP of FORM's tree after lifting, hoisting and drifting, and of each function lifted out of it, verified."
  (let ((root (analyzed-ir form)) (djos-clc::*ltv-cells* '()) (sexps '()))
    (djos-clc::optimize-function root)
    (djos-clc::lift-and-drift root)
    (djos-clc::map-unit-functions
     (lambda (fn)
       (djos-clc::verify-ir fn :analyzed t)
       (push (djos-clc::ir-sexp (djos-clc::fn/body fn)) sexps))
     root)
    (nreverse sexps)))

(test lambda-lifting
  "Which local functions are lifted and which closures are hoisted (D178). A form's own LAMBDA stands for a DEFUN's."
  (flet ((calls (form) (ir-contains? (lifted-sexps form) :kcall))
         (functions (form) (length (lifted-sexps form)))
         (closures (form)
           (labels ((walk (x) (if (consp x) (+ (if (eq (car x) :closure) 1 0) (walk (car x)) (walk (cdr x))) 0)))
             (walk (lifted-sexps form)))))
    ;; a loop over a free variable
    (let ((form '(lambda (n) (labels ((next (i) (if (= i n) i (next (+ i 1))))) (next 0)))))
      (is (calls form)) (is (= 2 (functions form))) (is (= 1 (closures form))))
    ;; used as a value too, closing over nothing: a constant and direct calls
    (let ((form '(lambda (l) (labels ((f (x) (if (g x) (mapcar #'f x) x))) (f l)))))
      (is (calls form)) (is (ir-contains? (lifted-sexps form) :ltv-ref)) (is (= 1 (functions form))))
    ;; an assigned free variable: its value cell is passed (D180), and nothing is left to close over it
    (let ((form '(lambda (n) (let ((c 0)) (labels ((f (x) (setq c (+ c x)) (if (g x) (f (- x 1)) c))) (list (f n) c))))))
      (is (calls form)) (is (ir-contains? (lifted-sexps form) :value-cell)) (is (= 1 (closures form))))
    ;; a function that keeps its closure is such a variable to those that call it
    (let ((form '(lambda (n) (labels ((k (x) (if (g x) (mapcar #'k x) n)) (f (x) (if (g x) (f (k x)) (k n)))) (f n)))))
      (is (calls form)) (is (= 2 (closures form))))
    ;; the parent must not take the variable for constant, though no assignment is left in it
    (let ((root (analyzed-ir '(lambda (n) (let ((c 0)) (labels ((f (x) (setq c x) (if (g x) (f (- x 1)) x))) (f n) c)))))
          (djos-clc::*ltv-cells* '()) (vars '()))
      (djos-clc::optimize-function root)
      (djos-clc::lift-and-drift root)
      (labels ((walk (node)
                 (when (djos-clc::value-cell-node? node) (push (djos-clc::value-cell-node/var node) vars))
                 (when (djos-clc::closure-node? node) (walk (djos-clc::fn/body (djos-clc::closure-node/fn node))))
                 (djos-clc::map-children #'walk node)))
        (djos-clc::map-unit-functions (lambda (fn) (walk (djos-clc::fn/body fn))) root))
      (is (= 2 (length vars)))
      (is (every #'djos-clc::var/assigned vars))
      (is (every #'djos-clc::var-boxed? vars)))
    ;; not lifted: an exit, a value that closes over a variable, a wrong count
    (dolist (form '((lambda (n) (block b (flet ((f (x) (if (g x) (return-from b n)))) (f 1) (f 2))))
                    (lambda (n) (labels ((f (x) (if (g x) (mapcar #'f x) n))) (f n)))
                    (lambda (n) (labels ((f (x) (if (g x) (f) n))) (f n)))))
      (is (not (calls form)) "~S should keep its closure" form))
    ;; a closure in a loop is made before it unless it needs what the loop binds
    (flet ((hoisted (form)
             (let ((sexp (lifted-sexps form)))
               (labels ((loops (x) (cond ((atom x) '()) ((eq (car x) :tagbody) (list x)) (t (append (loops (car x)) (loops (cdr x)))))))
                 (not (ir-contains? (loops sexp) :closure))))))
      (is (hoisted '(lambda (l n) (tagbody top (h l (lambda (x) (g x n))) (if (p) (go top))))))
      (is (not (hoisted '(lambda (l) (tagbody top (let ((n (q))) (h l (lambda (x) (g x n)))) (if (p) (go top)))))))
      (is (not (hoisted '(lambda (l n) (tagbody (if (p) (go end)) (h l (lambda (x) (g x n))) end))))))))

(test lambda-drifting
  "Closures move down to the paths that use them, and no further (D179). Each needs a closure, since it
is a value that closes over a variable."
  (labels ((find-kind (x kind)
             (cond ((atom x) nil) ((eq (car x) kind) x) (t (or (find-kind (car x) kind) (find-kind (cdr x) kind)))))
           (body (form) (find-kind (cddr (find-kind (lifted-sexps form) :fn)) :bind))
           (in-arm? (form) (ir-contains? (cddr (find-kind (body form) :if)) :closure))
           (first-closure-in (form kind) (ir-contains? (find-kind (body form) kind) :closure)))
    ;; into the arm that uses it, with a use of its own or a chain of them, and a LABELS as a whole
    (is (in-arm? '(lambda (n p) (let ((f (lambda (x) (g x n)))) (if p (h f) 0)))))
    (is (in-arm? '(lambda (n p) (let ((f (lambda (x) (g x n)))) (if p (h f f) 0)))))
    (is (in-arm? '(lambda (n p) (let ((f (lambda (x) (g x n)))) (let ((k (lambda (y) (f2 f y)))) (if p (h k) 0))))))
    (is (in-arm? '(lambda (n p) (labels ((f (x) (if (g x) (mapcar #'f x) n))) (if p (h #'f) 0)))))
    ;; past a statement that may leave
    (is (first-closure-in '(lambda (n p) (block b (let ((f (lambda (x) (g x n)))) (if p (return-from b 0)) (h f f)))) :seq))
    ;; but not past one that always goes on, which would gain nothing
    (is (not (first-closure-in '(lambda (n p) (let ((f (lambda (x) (g x n)))) (if p (k 0)) (h f f))) :seq)))
    ;; used by both arms or the test, it stays
    (is (not (in-arm? '(lambda (n p) (let ((f (lambda (x) (g x n)))) (if p (h f) (k f)))))))
    (is (not (in-arm? '(lambda (n) (let ((f (lambda (x) (g x n)))) (if (h f) (k f) 0))))))
    ;; not into a loop
    (is (not (first-closure-in '(lambda (n p) (let ((f (lambda (x) (g x n)))) (tagbody top (if (p) (h f)) (if (q) (go top))))) :tagbody)))
    ;; nor into another function
    (is (not (ir-contains? (find-kind (cddr (find-kind (lifted-sexps '(lambda (n) (let ((f (lambda (x) (g x n)))) (h (lambda (y) (if y (k f) 0)) f)))) :fn)) :if) :closure)))))

(test host-let
  "The host's LET (named-let.lisp): this package's LET is DJOS-LET:LET, which runs the named form on
SBCL (a million steps through a tail call), and CLC compiles both of its forms exactly as CL:LET's."
  (is (eq 'let (find-symbol "LET" "DJOS-LET")))
  (is (not (eq 'let 'cl:let)))
  (is (eql 499999500000 (let next ((i 0) (acc 0)) (if (= i 1000000) acc (next (1+ i) (+ acc i))))))
  (is (equal '(1 2) (let ((a 1) (b 2)) (list a b))))
  (is (equal (optimized-sexp '(let ((x (f))) (g x x)))
             (optimized-sexp '(cl:let ((x (f))) (g x x)))))
  (is (equal (optimized-sexp '(let next ((i 0)) (if (f i) (next (g i)) i)))
             (optimized-sexp '(cl:let next ((i 0)) (if (f i) (next (g i)) i)))))
  (is (equal "COMMON-LISP" (djos-clc::target-package-name 'let)))
  ;; the folds: the state first for FOLD-LEFT, last for FOLD-RIGHT, as the call's arguments are
  (is (equal '(3 2 1) (fold-left (lambda (state x) (cons x state)) '() '(1 2 3))))
  (is (equal '(1 2 3) (fold-right #'cons '(1 2 3) '())))
  (is (eql 32 (fold-left (lambda (state a b) (+ state (* a b))) 0 '(1 2 3) '(4 5 6 7))))
  (is (equal '((1 . 4) (2 . 5)) (fold-right (lambda (a b state) (cons (cons a b) state)) '(1 2) '(4 5 6) '())))
  (is (eql 7 (fold-left #'+ 7 '())))
  (is (eql 500000500000 (fold-left #'+ 0 (do ((i 1000000 (1- i)) (integers '() (cons i integers)))
                                            ((< i 1) integers)))))
  (is (equal "DJOS-SYSTEM" (djos-clc::target-package-name 'fold-left))))

(defvar *seen-while-compiling* nil "What the forms of NOTED-CONSTANTS saw while they were compiled.")

(test noted-constants
  "Code evaluated while compiling sees the constants of its unit, which only CLC knows, where it reads the variable: the
same symbol can also be defined again, or name a function, a slot, a key of CASE or a macro's argument."
  (split-runtime)                       ; defines CASE and the rest for the compiler
  (let ((djos-clc::*constants* (make-hash-table :test #'eq))
        (*seen-while-compiling* '()))
    (flet ((noted (&rest forms)
             "What FORMS, evaluated while compiling after the constants, push on *SEEN-WHILE-COMPILING*, and the warnings."
             (setf *seen-while-compiling* '())
             (let ((warnings '()))
               (handler-bind ((warning (lambda (warning) (push (princ-to-string warning) warnings) (muffle-warning warning))))
                 (djos-clc::unit-object-bytes
                  `((djos-system::compile-mode :normal :dump-macros t)
                    (in-package "DJOS-CLC-TEST")
                    (defconstant noted-two 2)
                    (defconstant noted-list '(a b))
                    (defmacro noted-key (x) (case x ((noted-list noted-two) noted-two) (t `(quote (,x ,noted-two ,@noted-list)))))
                    (eval-when (:compile-toplevel :load-toplevel :execute) ,@forms))
                  :name "NOTED"))
               (values (reverse *seen-while-compiling*) warnings))))
      (is (equalp '((3 (2 a b) #(2 4)))
                 (noted '(push (list (1+ noted-two) `(,noted-two ,@noted-list) `#(,noted-two ,(* 2 noted-two))) *seen-while-compiling*))))
      (is (equal '(:yes 7)
                 (noted '(defun noted-case (x) (case x ((noted-list noted-two) :yes) (t :no)))
                        '(defstruct noted-slots noted-two)
                        '(push (noted-case 'noted-two) *seen-while-compiling*)
                        '(push (noted-slots-noted-two (make-noted-slots :noted-two 7)) *seen-while-compiling*))))
      (is (equal '((2 (z 2 a b)))
                 (noted '(push (list (djos-clc::clc-macroexpand-1 '(noted-key noted-two))
                                     (second (djos-clc::clc-macroexpand-1 '(noted-key z))))
                               *seen-while-compiling*))))
      (multiple-value-bind (seen warnings)
          (noted '(declaim (inline noted-two))
                 '(defun noted-two (x) (list x noted-two))
                 '(push (noted-two 1) *seen-while-compiling*)
                 '(defconstant noted-two 2)
                 '(push noted-two *seen-while-compiling*))
        (is (equal '((1 2) 2) seen))
        (is (null warnings) "~S" warnings)))))

(test optimizer-integer-bounds
  "Proven results need neither overflow branches nor generic arithmetic. Unknowns retain both."
  (flet ((code (decls optimize)
           (let ((djos-clc::*optimize* optimize) (djos-clc::*verify-ir* t))
             (djos-clc:compile-unit-to-lap
              `((defun blend (x y) (declare ,@decls) (+ (* x 3) (* y 5)))))))
         (overflow-branch? (code) (find-if (lambda (form) (member (first form) '(djos-clc::jo djos-clc::jno))) code)))
    (let* ((decls '((optimize (speed 2)) (type (unsigned-byte 8) x y)))
           (small (code decls t))
           (generic (code decls nil)))
      (is (not (overflow-branch? small)))
      (is (overflow-branch? (code '((optimize (speed 2)) (fixnum x y)) t)))
      (is (overflow-branch? (code nil t)))
      (is (< (length (djos-clc::asm-object-bytes small))
             (length (djos-clc::asm-object-bytes generic)))))))

(test optimizer-rewrites
  "Check the optimized trees for constant and copy propagation, branch simplification,
sequence flattening and removal of unused bindings and functions.  Calls must stay ordered."
  ;; constant propagation, IF on a constant, NOT folded into the branches, the binding dropped
  (is (equal '(:gcall g ()) (optimized-sexp '(let ((x 1)) (if (not x) (f) (g))))))
  (is (equal '(:if (:gcall p ()) (:gcall b ()) (:gcall a ()))
             (optimized-sexp '(if (null (p)) (a) (b)))))
  ;; a SEQ test's statements go before the IF
  (is (equal '(:seq ((:gcall f ()) (:gcall b ()))) (optimized-sexp '(if (progn (f) nil) (a) (b)))))
  ;; nested PROGNs flattened, statements without effect dropped
  (is (equal '(:seq ((:gcall f ()) (:gcall g ()) (:const 3)))
             (optimized-sexp '(progn 1 (f) (progn 'x (g)) 3))))
  ;; a block no RETURN-FROM exits, and an unused local function, disappear
  (is (equal '(:gcall f ()) (optimized-sexp '(block b (flet ((unused () (g))) (f))))))
  ;; copy propagation through a chain, into a closure
  (destructuring-bind (kind vars inits body) (optimized-sexp '(let ((a (f))) (let ((b a)) (let ((c b)) (lambda () c)))))
    (is (eq :bind kind))
    (is (equal '((:var a)) vars))
    (is (equal '((:gcall f ())) inits))
    (is (equal '(:closure (:fn nil () (:ref (:var a)))) body))))

(test optimizer-keeps
  "Verify optimization retains assigned and special bindings, effectful initializers
and reachable block exits.  A variable assigned by a closure must remain boxed."
  ;; an assigned variable, a special variable, an effect, a calling init and a block exited
  (is (equal '(:bind ((:var x)) ((:const 1)) (:seq ((:set (:var x) (:const 2)) (:ref (:var x)))))
             (optimized-sexp '(let ((x 1)) (setq x 2) x))))
  (is (equal '(:bind ((:var x)) ((:const 1)) (:gref x))
             (optimized-sexp '(let ((x 1)) (declare (special x)) x))))
  (is (equal '(:bind ((:var x)) ((:gcall f ())) (:const 2)) (optimized-sexp '(let ((x (f))) 2))))
  (is (equal '(:block b (:if (:gcall p ()) (:return b nil (:const 1)) (:const 2)))
             (optimized-sexp '(block b (if (p) (return-from b 1) 2)))))
  ;; a variable assigned in a closure is not propagated, and stays boxed
  (let ((root (analyzed-ir '(let ((n 0)) (f (lambda () (setq n 1))) n))))
    (djos-clc::optimize-function root)
    (let ((n (first (djos-clc::bind-node/vars (djos-clc::fn/body root)))))
      (is (djos-clc::var-boxed? n)))))

(defun plain-names (sexp)
  "SEXP with uninterned symbols (the optimizer's variables) replaced by their names."
  (cond ((and (symbolp sexp) sexp (null (symbol-package sexp))) (symbol-name sexp))
        ((consp sexp) (cons (plain-names (car sexp)) (plain-names (cdr sexp))))
        (t sexp)))

(defun ir-contains? (sexp kind)
  "Return true if KIND occurs by EQ anywhere in the cons tree SEXP.  This checks for
surviving IR markers without depending on generated names or surrounding tree shape."
  (or (eq sexp kind) (and (consp sexp) (or (ir-contains? (car sexp) kind) (ir-contains? (cdr sexp) kind)))))

(test float-declarations
  "Which checks, facts and hints declarations leave in the IR (D183), by the qualities SAFETY and SPEED (D223)."
  (flet ((the-form (type &rest qualities) (optimized-sexp `(locally (declare (optimize ,@qualities)) (the ,type x)))))
    (is (equal '(:gref x) (the-form 'single-float)) "neither checked nor trusted")
    (is (equal '(:checked :single-float (:gref x) nil) (the-form 'single-float '(safety 3))))
    (is (equal '(:checked :single-float (:gref x) nil) (the-form 'single-float 'speed '(safety 3))) "safety wins")
    (is (equal '(:checked :single-float (:gref x) t) (the-form 'single-float '(speed 2))))
    (is (equal '(:checked :double-float (:gref x) t) (the-form '(double-float 0d0 1d0) '(speed 2) '(safety 0))))
    (is (equal '(:checked :fixnum (:gref x) t) (the-form '(integer 0 1000) '(speed 2))))
    (is (equal '(:checked :octet (:gref x) t) (the-form '(mod 7) '(speed 2))))
    (is (equal '(:gref x) (the-form '(integer 0 *) '(speed 2))))
    ;; no single check says all of the type
    (is (eq :mvcall (first (the-form '(double-float 0d0 1d0) '(safety 3)))))
    (is (eq :mvcall (first (the-form 'float '(safety 3)))))
    (is (equal '(:gref x) (the-form 't '(safety 3)))))
  (flet ((var-of (form)
           "The first variable FORM, a LET, binds."
           (first (djos-clc::bind-node/vars (djos-clc::convert form nil)))))
    (let ((var (let ((djos-clc::*current-fn* (djos-clc::make-fn))) (var-of '(cl:let ((v 1d0)) (declare (double-float v)) v)))))
      (is (null (djos-clc::var/check var)))
      (is (eq :double-float (djos-clc::var/hint var))))
    (let ((djos-clc::*current-fn* (djos-clc::make-fn)) (djos-clc::*unit-safety* 3))
      (is (eq :double-float (djos-clc::var/check (var-of '(cl:let ((v 1d0)) (declare (type long-float v)) v)))))
      (is (eq :single-float (djos-clc::var/check (var-of '(cl:let ((v 1.0)) (declare (single-float v)) v)))))
      (is (null (djos-clc::var/check (var-of '(cl:let ((v 1.0)) (declare (type (or null single-float) v)) v)))))
      (is (eq :double-float (djos-clc::var/elements (var-of '(cl:let ((v a)) (declare (type (simple-array double-float (* *)) v)) v)))))
      (is (null (djos-clc::var/elements (var-of '(cl:let ((v a)) (declare (type (simple-array fixnum (*)) v)) v))))))))

;;; ---- type inference and unboxed double-floats (D217)

(defun unboxed-names (form)
  "The names of the variables that FORM's functions keep unboxed, and :PARAMETER and :RESULT for each such parameter and
result of a lifted function, in the order of their code.  Declarations are checked, so that they prove types."
  (let* ((djos-clc::*unit-safety* 3) (root (analyzed-ir form)) (djos-clc::*ltv-cells* '()) (names '()))
    (djos-clc::optimize-function root)
    (djos-clc::lift-and-drift root)
    (djos-clc::infer-and-unbox root)
    (labels ((note (vars)
               (dolist (var vars) (when (djos-clc::var-raw? var) (push (intern (string (djos-clc::var/name var)) "KEYWORD") names))))
             (walk (node)
               (case (djos-clc::node/kind node)
                 (:bind (note (djos-clc::bind-node/vars node)))
                 (:mvbind (note (djos-clc::mvbind-node/vars node)))
                 (:closure (walk (djos-clc::fn/body (djos-clc::closure-node/fn node)))))
               (djos-clc::map-children #'walk node)))
      (djos-clc::map-unit-functions
       (lambda (fn)
         (dotimes (i (length (djos-clc::fn/parameters fn))) (when (djos-clc::parameter-raw? fn i) (push :parameter names)))
         (walk (djos-clc::fn/body fn))
         (when (djos-clc::result-raw? fn) (push :result names)))
       root))
    (nreverse names)))

(test inferred-types
  "The types arithmetic and tests give: classes of numbers, ranges of integers, signs of floats."
  (flet ((arithmetic (name left right)
           (let ((type (djos-clc::arithmetic-type name left right)))
             (list (djos-clc::value-type/classes type) (djos-clc::value-type/low type) (djos-clc::value-type/high type))))
         (range (low high) (djos-clc::integer-type low high)))
    (is (equal (list djos-clc::+integer-class+ 1 30) (arithmetic '+ (range 0 10) (range 1 20))))
    (is (equal (list djos-clc::+integer-class+ -20 9) (arithmetic '- (range 0 10) (range 1 20))))
    (is (equal (list djos-clc::+integer-class+ -100 50) (arithmetic '* (range -10 5) (range 0 10))))
    (is (equal (list djos-clc::+integer-class+ 0 nil) (arithmetic '+ (range 0 nil) (range 0 5))))
    (is (djos-clc::type-within? (djos-clc::arithmetic-type '* djos-clc::+double-type+ djos-clc::+double-type+) djos-clc::+doubles+))
    (is (djos-clc::type-within? (djos-clc::arithmetic-type '+ djos-clc::+single-type+ (range 0 5)) djos-clc::+singles+))
    ;; a product with an exact zero is rational or a float, as the implementation likes: DJOS gives a float
    (is (djos-clc::type-within? (djos-clc::arithmetic-type '* djos-clc::+double-type+ (range nil nil)) djos-clc::+doubles+))
    ;; nothing is known of a sum with what may be no real number
    (is (not (djos-clc::type-within? (djos-clc::arithmetic-type '+ djos-clc::+double-type+ djos-clc::+any-type+) djos-clc::+doubles+)))))

(test unboxed-choices
  "Which variables, parameters and results are kept unboxed (D217): those proved to be double-floats that are computed
more often than an object of them is needed."
  (flet ((loop-of (init step &optional (result 's))
           `(lambda (n x)
              (cl:let ((s ,init) (i 0))
                (block nil
                  (tagbody top (if (>= i n) (return-from nil ,result) nil) (setq s ,step) (setq i (+ i 1)) (go top)))))))
    ;; proved from the initial value and every assignment, without a declaration
    (is (equal '(:s) (unboxed-names (loop-of 0d0 '(+ s (* i 0.5d0))))))
    (is (equal '(:s) (unboxed-names (loop-of 0d0 '(- (sqrt (abs s)) 1d0)))) "the root of an absolute value is real")
    (is (null (unboxed-names (loop-of 0d0 '(sqrt (- s 1d0))))) "the root of a negative number is complex")
    ;; X may be anything, so the sum may be
    (is (null (unboxed-names (loop-of 0d0 '(+ s x)))))
    (is (null (unboxed-names (loop-of 0 '(+ s 0.5d0)))) "starts as an integer")
    (is (null (unboxed-names (loop-of 0.0 '(+ s 0.5)))) "a single-float is immediate already")
    ;; an object is needed as often as one is computed
    (is (null (unboxed-names (loop-of 0d0 '(progn (f s) (+ s 1d0))))))
    ;; assigned and closed over: other functions reach it
    (is (null (unboxed-names (loop-of 0d0 '(progn (g (lambda () s)) (+ s 1d0))))))
    ;; a loop by calls: the parameter and what the function returns
    (is (equal '(:parameter :acc :result)
               (unboxed-names '(lambda (n)
                                (labels ((next (i acc) (if (= i n) acc (next (+ i 1) (+ acc 0.5d0))))) (+ 1d0 (next 0 0d0)))))))
    ;; a result of two kinds is an object
    (is (not (member :result (unboxed-names '(lambda (n)
                                              (labels ((next (i acc) (if (= i n) :done (next (+ i 1) (+ acc 0.5d0))))) (next 0 0d0)))))))
    ;; declarations are checked, so they prove
    (is (equal '(:s) (unboxed-names '(lambda (n a)
                                      (cl:let ((s 0d0) (i 0))
                                        (declare (double-float s))
                                        (block nil
                                          (tagbody top (if (>= i n) (return-from nil s) nil) (setq s (+ s (f i))) (setq s (* s 2d0))
                                             (setq i (+ i 1)) (go top))))))))))

(test unboxed-code
  "Unboxed double-floats on the target (D217): loops of them allocate nothing, and their words survive collections and
preemption, whatever their bits look like."
  (let ((output
          (boot-split
           '((declaim (optimize (safety 3)))
             (defun uc-sum (n) (declare (fixnum n)) (let ((s 0d0)) (dotimes (i n s) (setq s (+ s (* i 0.5d0))))))
             (defun uc-call (n) (declare (fixnum n)) (labels ((next (i acc) (if (= i n) acc (next (+ i 1) (+ (* acc 0.5d0) 1d0))))) (next 0 0d0)))
             (defun uc-dot (a n) (declare (type (simple-array double-float (*)) a) (fixnum n))
               (let ((s 0d0)) (declare (double-float s)) (dotimes (i n s) (incf s (* (aref a (logand i 3)) 0.5d0)))))
             (defun uc-root (n) (declare (fixnum n)) (let ((s 2d0)) (dotimes (i n s) (setq s (sqrt (+ (abs (- s)) 1d0))))))
             (defun uc-allocated (f &rest arguments)
               ;; the collections of a run that would need dozens with one object a step
               (let ((before (djos-system::gc-count))) (apply f arguments) (- (djos-system::gc-count) before)))
             (format t "~&LOOPS ~S~%"
                     (list (uc-allocated #'uc-sum 5000000) (uc-allocated #'uc-call 5000000) (uc-allocated #'uc-root 5000000)
                           (uc-allocated #'uc-dot (make-array 4 :element-type 'double-float :initial-element 1.5d0) 5000000)))
             ;; words that would be fixnums, conses, functions and objects of either half of the address space
             (defun uc-hold (a b c n)
               (declare (double-float a b c) (fixnum n))
               (let ((x (* a 1d0)) (y (* b 1d0)) (z (* c 1d0)))
                 (dotimes (i n) (make-array 500 :initial-element i) (setq x (- (- x)) y (abs y) z (+ z 0d0)))
                 (list x y z)))
             (defun uc-same? (a b c n) (equal (uc-hold a b c n) (list a b c)))
             (defun uc-from-bits (high low) (djos-system::make-double-from-halves high low))
             (format t "~&HELD ~S~%"
                     (list (uc-same? 0.1d0 0.5d0 1.7976931348623157d308 20000)
                           ;; denormalized: the bits of small addresses, with each pointer's low bits
                           (uc-same? (uc-from-bits 0 #x20000007) (uc-from-bits 2 #x0000000F) (uc-from-bits 2 #x0000100B) 20000)
                           (uc-same? (uc-from-bits 0 1) (uc-from-bits #x7FFF 3) (uc-from-bits 1 #x10000003) 20000)))
             (let ((threads (mapcar (lambda (k)
                                      (djos-system::make-thread (lambda ()
                                                     (let ((r '()))
                                                       (dotimes (i 40 (every #'identity r))
                                                         (push (= (uc-sum 100000) 2.499975d9) r)
                                                         (push (uc-same? (+ k 0.1d0) (uc-from-bits 2 (+ 7 (* 16 k))) 3d0 200) r))))))
                                    '(1 2 3 4))))
               (dotimes (i 200000) (make-array 1000))
               (format t "~&THREADS ~S~%" (mapcar #'djos-system::join-thread threads)))
             (format t "~&NAN ~S~%" (let ((nan (uc-from-bits #x-1 #xFFFFFFFF)))
                                      (labels ((keep (x n) (declare (double-float x)) (if (= n 0) (list :kept) (keep (max x x) (- n 1))))) (keep nan 3))))
             (defun uc-polynomial (coefficients x)
               (declare (double-float x))
               (let ((acc 0d0)) (declare (double-float acc)) (dolist (c coefficients acc) (setq acc (+ (* acc x) (the double-float c))))))
             (format t "~&WRONG ~S~%" (list (uc-polynomial '(1d0 2d0) 2d0)
                                            (handler-case (uc-polynomial '(1d0 2) 2d0) (type-error (c) (list :type (type-error-datum c))))))
             (format t "~&VERIFY ~S~%" (djos-system::gc-verify)))
           :memory 2048 :timeout 200)))
    (has output "LOOPS (0 0 0 0)" "HELD (T T T)" "THREADS (T T T T)" "WRONG (4.0d0 (:TYPE 2))" "VERIFY 0")))

(defun extents-of (form)
  "What the extent phase finds in FORM (D235): (name . extent) of each variable and closure that is not made by the phases
themselves, closures by their first parameter, and :LOOP-HEAD for each of those, in the order of the tree."
  (let ((root (analyzed-ir form)) (djos-clc::*ltv-cells* '()) (found '()))
    (djos-clc::optimize-function root)
    (djos-clc::lift-and-drift root)
    (djos-clc::find-extents root)
    (labels ((walk (node)
               (dolist (var (djos-clc::node-variables node)) (push (cons (djos-clc::var/name var) (djos-clc::var/extent var)) found))
               (when (djos-clc::loop-head-node? node) (push :loop-head found))
               (when (djos-clc::closure-node? node)
                 (let ((fn (djos-clc::closure-node/fn node)))
                   (push (list :fn (first (djos-clc::fn/lambda-list fn)) (djos-clc::fn/extent fn)) found)
                   (walk (djos-clc::fn/body fn))))
               (djos-clc::map-children #'walk node)))
      (djos-clc::map-unit-functions (lambda (fn) (djos-clc::verify-ir fn :analyzed t) (walk (djos-clc::fn/body fn))) root))
    (nreverse found)))

(test extents
  "Which closures and value cells may be made in frames (D235). A form's own LAMBDA stands for a DEFUN's."
  (flet ((closure (form &optional (parameter 'x)) (third (find-if (lambda (entry) (and (consp entry) (eq (first entry) :fn) (eq (second entry) parameter)))
                                                                  (extents-of form))))
         (variable (form name) (cdr (assoc name (remove-if-not #'consp (extents-of form)))))
         (loop? (form) (member :loop-head (extents-of form))))
    ;; given to a function that does not keep it, but not in tail position
    (let ((form '(lambda (l) (cl:let ((c 0)) (mapc (lambda (x) (setq c (+ c x))) l) c))))
      (is (eq :dynamic (closure form))) (is (eq :dynamic (variable form 'c))) (is (eq :local (variable form 'l))))
    (let ((form '(lambda (l) (cl:let ((c 0)) (mapcar (lambda (x) (setq c (+ c x))) l)))))
      (is (eq :heap (closure form))) (is (eq :heap (variable form 'c))))
    ;; only as a function to call; by keyword
    (is (eq :dynamic (closure '(lambda (l n) (list (find n l :key (lambda (x) (+ x n))))))))
    (is (eq :heap (closure '(lambda (l n) (list (find (lambda (x) (+ x n)) l))))))
    (is (eq :heap (closure '(lambda (l n) (list (find n l :start (lambda (x) (+ x n))))))))
    ;; an unknown function may keep it, wherever the call is
    (is (eq :heap (closure '(lambda (n) (list (g (lambda (x) (+ x n))))))))
    ;; returned, stored, assigned, a value of several
    (dolist (form '((lambda (n) (lambda (x) (+ x n)))
                    (lambda (n) (setq *g* (lambda (x) (+ x n))) n)
                    (lambda (n l) (cl:let ((f nil)) (g f) (setq f (lambda (x) (+ x n))) (mapc f l) n))
                    (lambda (n) (list (cons (lambda (x) (+ x n)) n)))
                    (lambda (n) (multiple-value-bind (f g) (values (lambda (x) (+ x n)) 1) (mapc f g) n))
                    (lambda (n l) (cl:let ((f (lambda (x) (+ x n)))) (mapc f l) (h) f))))
      (is (eq :heap (closure form)) "~S" form))
    ;; assigned, but nothing closes over it
    (is (eq :local (variable '(lambda (l) (cl:let ((c 0)) (dolist (x l) (setq c (+ c x))) c)) 'c)))
    ;; one that closes over another keeps it, and its cells
    (let ((form '(lambda (n l) (cl:let ((c 0)) (cl:let ((f (lambda (x) (setq c (+ x n))))) (mapc f l) (g (lambda (y) (funcall f y))) c)))))
      (is (eq :heap (closure form))) (is (eq :heap (closure form 'y))) (is (eq :heap (variable form 'c))))
    ;; known functions: the parameter decides. A tail call in one does not end the frame of its caller
    (flet ((passed (body) `(lambda (k) (flet ((w (f z) ,body)) (list (w (lambda (x) (+ x k)) 1) (w #'car 2))))))
      (is (eq :dynamic (closure (passed '(if (g z) (list (funcall f z)) (funcall f 1))))))
      (is (eq :dynamic (closure (passed '(if (g z) (mapcar f z) z)))))
      (is (eq :heap (closure (passed '(if (g z) f z)))))
      (is (eq :heap (closure (passed '(if (g z) (h f) z))))))
    (is (eq :heap (closure '(lambda (k) (labels ((w (f z) (if (g z) (w f (h z)) (list (funcall f z))))) (w (lambda (x) (+ x k)) 1))))))
    ;; the function called: read by the callee, so lost in a tail call too
    (flet ((called (call) `(lambda (n) (list (block b (flet ((f (x) (if (g x) (return-from b n) x))) (h (f 1)) (h (f 2)))) ,@call))))
      (is (eq :dynamic (closure (called '())))))
    (is (eq :heap (closure '(lambda (n l) (cl:let ((f (lambda (&optional (x n)) x))) (h (funcall f 1)) (mapc f l) (funcall f 2))) '&optional)))
    ;; called in place: no closure at all
    (is (null (closure '(lambda (n) (funcall (lambda (x) (+ x n)) 1)))))
    ;; what is left of an APPLY's refuses a wrong count, and is made once, when the unit is loaded
    (is (ir-contains? (lifted-sexps '(lambda (n l) (apply (lambda (x y) (list x y n)) l))) :ltv-init))
    (is (not (ir-contains? (lifted-sexps '(lambda (n l) (apply (lambda (x y) (list x y n)) l))) 'apply)))
    ;; a loop by tail calls: what every turn passes on is closed over once, before it
    (flet ((turning (closed &rest next)
             `(lambda (n l) (labels ((next (i k) (if (= i n) k (progn (mapc (lambda (x) (g x ,closed)) l) (next (+ i 1) ,@next))))) (next 0 1)))))
      (is (loop? (turning 'n 'k))) (is (eq :dynamic (closure (turning 'n 'k))))
      (is (loop? (turning 'k 'k)))
      (is (not (loop? (turning 'k '(+ k 1))))) (is (eq :dynamic (closure (turning 'k '(+ k 1)))))
      (is (not (loop? (turning 'i 'k)))))
    ;; passed to the next turn: safe if made before the loop, else overwritten by that turn's
    (flet ((carried (closed)
             `(lambda (n) (list (labels ((next (i f) (if (= i 0) (mapcar f n) (next (- i 1) (lambda (x) (g x ,closed)))))) (next 9 #'car))))))
      (is (eq :heap (closure (carried 'i)))))
    (is (eq :dynamic (closure '(lambda (n) (list (labels ((next (i f) (if (= i 0) (list (mapcar f n)) (next (- i 1) (lambda (x) (g x n)))))) (next 9 #'car)))))))))

(test extents-on-target
  "Closures and value cells in frames (D235) allocate nothing, and hold their values through collections, preemption and
interrupts of the thread. One in the heap still does what it did."
  (let ((output
          (boot-split
           '((defun ex-allocated (f &rest arguments)
               ;; the collections of a run that would need several with one object a step
               (let ((before (djos-system::gc-count))) (apply f arguments) (- (djos-system::gc-count) before)))
             ;; a closure and a cell for each step's binding, a closure for each call, and one before a loop of tail calls
             (defun ex-step (n l) (let ((r 0)) (dotimes (i n r) (let ((j i)) (every (lambda (x) (setq j (+ j x))) l) (setq r (logand j 1023))))))
             (defun ex-one (i l) (if (some (lambda (x) (eql x i)) l) 1 0))
             (defun ex-call (n l) (let ((r 0)) (dotimes (i n r) (setq r (+ r (ex-one i l))))))
             (defun ex-turn (n l) (labels ((next (i r) (if (= i n) r (next (+ i 1) (if (some (lambda (x) (eql x n)) l) (+ r 1) r))))) (next 0 0)))
             (defun ex-turns (n l) (let ((r 0)) (dotimes (i n r) (setq r (+ r (ex-turn 3 l))))))
             (defun ex-tail (i l) (some (lambda (x) (eql x i)) l))
             (defun ex-heap (n l) (let ((r 0)) (dotimes (i n r) (when (ex-tail i l) (setq r (+ r 1))))))
             (format t "~&FRAMES ~S~%" (mapcar (lambda (f) (ex-allocated f 5000000 '(5 7))) (list #'ex-step #'ex-call #'ex-turns)))
             (format t "~&HEAP ~S~%" (plusp (ex-allocated #'ex-heap 5000000 '(5 7))))
             (defun ex-hold (n seed)
               (let ((cell (list seed)) (count 0) (sum 0d0))
                 (dotimes (i n)
                   (mapc (lambda (x)
                           (setq cell (cons x cell) count (+ count 1) sum (+ sum 0.5d0))
                           (when (> (length cell) 9) (setq cell (last cell)))
                           (make-array 200 :initial-element x))
                         '(1 2 3)))
                 (and (equal (last cell) (list seed)) (= count (* 3 n)) (= sum (* 1.5d0 n)))))
             (let* ((threads (mapcar (lambda (k) (djos-system::make-thread (lambda () (let ((ok t)) (dotimes (i 60 ok) (unless (ex-hold 2000 (list k i)) (setq ok nil)))))))
                                     '(1 2 3 4)))
                    (ticks (list 0)))
               (dotimes (i 300)
                 (make-array 100000)
                 (dolist (thread threads)
                   (when (djos-system::thread-alive? thread)
                     (ignore-errors (djos-system::interrupt-thread thread (lambda () (incf (car ticks)) (make-array 3000)))))))
               (format t "~&HELD ~S ~S~%" (mapcar #'djos-system::join-thread threads) (plusp (car ticks))))
             (defun ex-arity (l n) (handler-case (list (mapcar (lambda (x y) (list x y n)) l)) (program-error (c) c)))
             (format t "~&ARITY ~S~%" (slot-value (ex-arity '(1) 2) 'djos-system::function))
             (format t "~&VERIFY ~S~%" (progn (djos-system::%gc 0) (djos-system::gc-verify))))
           :memory 2048 :timeout 200)))
    (has output "FRAMES (0 0 0)" "HEAP T" "HELD (T T T T) T" "ARITY NIL" "VERIFY 0")))

(defun versions-nodes (form kind)
  "The nodes of KIND in FORM's tree and its functions' with versions (D236), verified."
  (let ((root (analyzed-ir form)))
    (djos-clc::optimize-function root)
    (djos-clc::optimize-versions root)
    (djos-clc::verify-ir root :analyzed t)
    (ir-nodes root kind)))

(test versions
  "Assigned variables in single-assignment form (D236). A form's own LAMBDA stands for a DEFUN's."
  (flet ((versions? (form kind) (versions-nodes form kind)))
    ;; each SET is a definition of its own: a constant for good, or a copy
    (is (not (versions? '(lambda () (cl:let ((x 1)) (g x) (setq x 2) (g x))) :set)))
    (is (not (versions? '(lambda (a b) (cl:let ((x a)) (g x) (setq x b) (g x))) :set)))
    ;; where two meet, they are passed; so are a loop's variables
    (is (versions? '(lambda (a) (cl:let ((x 1)) (if a (setq x (f)) (setq x (h))) (g x))) :pass))
    (is (versions? '(lambda (n) (cl:let ((c 0)) (tagbody again (setq c (+ c 1)) (if (< c n) (go again))) c)) :pass))
    ;; nothing reads it: the assignment goes, the call stays
    (let ((form '(lambda () (cl:let ((x 0)) (setq x (f)) (g)))))
      (is (= 2 (length (versions? form :gcall)))))
    ;; a version that is a constant is one wherever it is read
    (is (equal '(1 2) (mapcar (lambda (call) (djos-clc::const-node/value (first (djos-clc::gcall-node/args call))))
                              (versions? '(lambda () (cl:let ((x 1)) (g x) (setq x 2) (g x) nil)) :gcall))))
    ;; one with a value cell, and one that a THROW may leave with either value, stay as they are
    (dolist (form '((lambda (l) (cl:let ((c 0)) (h (lambda (x) (setq c x))) (g c)))
                    (lambda () (cl:let ((x 1)) (catch 'k (setq x 2) (h) (setq x 3)) (g x)))))
      (is (versions? form :set) "~S" form)
      (is (not (versions? form :pass)) "~S" form))))

(defun plain-jumps (code)
  "CODE without the jumps to the label that comes next, and without :QWORD, which a register says itself."
  (let ((plain '()))
    (do ((rest code (cdr rest))) ((endp rest) (nreverse plain))
      (let ((instruction (first rest)))
        (unless (and (eq (first instruction) 'djos-clc::jmp)
                     (loop for next in (rest rest) while (eq (first next) :label) thereis (eq (second next) (second instruction))))
          (push (remove :qword instruction) plain))))))

(defun without-copies (code registers)
  "CODE, a function's body from ALLOCATE-REGISTERS, with every use of a copy in one of REGISTERS made a read of its slot, and without the copies,
landing pads and code that control does not get to. An error if on some path a register does not have the slot's value, or has another slot's."
  (let ((at-labels (make-hash-table :test #'eq)) (pads (make-hash-table :test #'eq)) (changed t) (result '()))
    (labels ((jump? (instruction) (or (eq (first instruction) 'djos-clc::jmp) (member (first instruction) djos-clc::*conditional-jumps*)))
             (label? (x) (and x (symbolp x) (nth-value 1 (gethash x at-labels))))
             (pad? (label) (search "-PAD" (symbol-name label)))
             (arrive (label holds)
               (let* ((old (gethash label at-labels)) (new (if (eq old :any) holds (intersection old holds :test #'equal))))
                 (unless (and (listp old) (= (length old) (length new))) (setf (gethash label at-labels) new changed t))))
             (search-labels (tree) (cond ((consp tree) (search-labels (car tree)) (search-labels (cdr tree))) ((label? tree) (arrive tree '()))))
             (original (tree holds instruction)
               (cond ((consp tree) (cons (original (car tree) holds instruction) (original (cdr tree) holds instruction)))
                     ((member tree registers) `(djos-clc::@ (+ :rbp ,(or (cdr (assoc tree holds)) (error "~S holds no slot's value in ~S" tree instruction)))))
                     (t tree)))
             (walk (collect?)
               (let ((holds '()) (previous nil) (in-pad? nil))
                 (dolist (instruction code)
                   (destructuring-bind (operator &optional a b &rest more) instruction
                     (declare (ignore more))
                     (cond ((eq operator :label)
                            (when (listp holds) (arrive a holds))
                            (setf holds (gethash a at-labels) in-pad? (pad? a))
                            (when (and collect? (not in-pad?)) (push instruction result)))
                           ((eq holds :any))
                           ((and (eq operator 'djos-clc::mov) (member a registers))
                            ;; a load, or the value just stored
                            (let ((offset (or (djos-clc::slot-offset b)
                                              (and (equal b (third previous)) (djos-clc::slot-stored previous))
                                              (error "~S is no copy" instruction))))
                              (setf holds (acons a offset (remove a holds :key #'car)))))
                           (t (when (and collect? (not in-pad?))
                                (push (if (jump? instruction) (list operator (or (gethash a pads) a)) (original instruction holds instruction)) result))
                              ;; a deferred switch to another thread is the only call that keeps registers
                              (when (and (eq operator 'djos-clc::call) (not (eq a :generic-pa-yield))) (setf holds '()))
                              (dolist (operand (rest instruction))
                                (let ((offset (djos-clc::slot-offset operand)))
                                  (when (and offset (not (djos-clc::moves-rsp? instruction)) (not (eql offset (djos-clc::slot-read instruction))))
                                    (setf holds (remove (* 8 (floor offset 8)) holds :key #'cdr)))))
                              (if (jump? instruction) (arrive a holds) (search-labels (rest instruction)))
                              (when (member operator '(djos-clc::jmp djos-clc::ret)) (setf holds :any)))))
                   (setf previous instruction)))))
      (dolist (instruction code) (when (eq (first instruction) :label) (setf (gethash (second instruction) at-labels) :any)))
      ;; where each pad goes
      (let ((pad nil))
        (dolist (instruction code)
          (cond ((eq (first instruction) :label) (setf pad (and (pad? (second instruction)) (second instruction))))
                ((and pad (eq (first instruction) 'djos-clc::jmp)) (setf (gethash pad pads) (second instruction) pad nil)))))
      (loop while changed do (setf changed nil) (walk nil))
      (walk t))
    (nreverse result)))

(defun copies-made (forms)
  "Compile FORMS and check each function's code (D237). Return the number of functions, of those with copies, and those that differ."
  (let ((functions 0) (copied 0) (wrong '()))
    (sb-int:encapsulate 'djos-clc::allocate-registers 'check
                        (lambda (function code)
                          (let ((new (funcall function code)))
                            (incf functions)
                            (unless (eq new code)
                              (incf copied)
                              (unless (equal (plain-jumps (without-copies code '())) (plain-jumps (without-copies new (djos-clc::unnamed-registers code))))
                                (push (djos-clc::fn/name djos-clc::*fn*) wrong)))
                            new)))
    (unwind-protect (djos-clc::unit-object-bytes forms :name "RT" :runtime t)
      (sb-int:unencapsulate 'djos-clc::allocate-registers 'check))
    (values functions copied wrong)))

(test register-copies
  "Copies of frame slots in registers (D237), on code made up for it: where they are made, and where they must not be used."
  (let ((loop-code '((mov (@ (+ :rbp -40)) :rax) (:label turn) (mov :rax (@ (+ :rbp -40))) (cmp :rax (@ (+ :rbp -48))) (je done)
                     (add :rax (@ (+ :rbp -40))) (cmp :rax (@ (+ :rbp -48))) (jmp turn) (:label done) (ret) (:label end))))
    (flet ((allocated (code)
             (let ((djos-clc::*label-counter* 0)) (djos-clc::allocate-registers (sublis '((mov . djos-clc::mov) (@ . djos-clc::@) (cmp . djos-clc::cmp) (je . djos-clc::je) (add . djos-clc::add)
                                                       (jmp . djos-clc::jmp) (ret . djos-clc::ret) (call . djos-clc::call) (lea . djos-clc::lea) (cpuid . djos-clc::cpuid)) code))))
           (loads (code) (count-if (lambda (i) (and (eq (first i) 'djos-clc::mov) (member (second i) djos-clc::*copy-registers*) (djos-clc::slot-offset (third i)))) code))
           (after (label &rest instructions)
             (loop for i in loop-code collect i when (equal i `(:label ,label)) append instructions)))
      ;; loaded before the loop, and in it only registers
      (let* ((new (allocated loop-code)) (turn (member '(:label turn) new :test #'equal)))
        (is (= 1 (loads new))) (is (= 0 (loads turn)))
        (is (not (search ":RBP" (prin1-to-string (ldiff turn (member '(:label done) turn :test #'equal))))))
        (is (equal (plain-jumps (without-copies new djos-clc::*copy-registers*)) (plain-jumps (sublis '((mov . djos-clc::mov) (@ . djos-clc::@) (cmp . djos-clc::cmp) (je . djos-clc::je) (add . djos-clc::add) (jmp . djos-clc::jmp) (ret . djos-clc::ret)) loop-code))))
        ;; the checker sees a wrong one: the load before the loop left out
        (signals error (without-copies (remove-if (lambda (i) (and (member (second i) djos-clc::*copy-registers*) (djos-clc::slot-offset (third i)))) new) djos-clc::*copy-registers*)))
      ;; a call in each turn: whatever is used after it is loaded after it
      (finishes (without-copies (allocated (after 'turn '(call :clc-tls-index))) djos-clc::*copy-registers*))
      ;; code not in a loop, an instruction that may use any register, all registers named, and a slot whose address is taken
      (dolist (code (list (remove '(jmp turn) loop-code :test #'equal)
                          (after 'turn '(cpuid))
                          (append '((mov :rbx :rax) (mov :esi :eax) (mov :rdi :rax) (mov :r10b :al) (mov :r9 :rax) (mov :r11 :rax)) loop-code)
                          (append '((lea :rcx (@ (+ :rbp -40))) (lea :rcx (@ (+ :rbp -48)))) loop-code)))
        (is (= 0 (loads (allocated code))) "~S" code))
      ;; the unwinder may go to a label whose address is taken, with nothing in registers
      (let* ((read '(cmp :rax (@ (+ :rbp -40)))) (new (allocated (cons '(lea :rcx turn) (after 'turn '(mov :rax (@ (+ :rbp -40))) read read read read read)))))
        (is (plusp (loads (member '(:label turn) new :test #'equal))))
        (finishes (without-copies new djos-clc::*copy-registers*))))))

(test register-copies-in-runtime
  "In every function of the runtime, a register read for a slot has the slot's value on every path, and without the copies the
code is what it was (D237)."
  (multiple-value-bind (functions copied wrong) (copies-made (runtime-forms))
    (is (< 1000 copied functions))
    (is (null wrong) "~S" wrong)))

(test optimizer-inline-policy
  "Check call boundaries and declaration shadowing directly in optimized IR."
  (is (ir-contains? (optimized-sexp '(flet ((h (x) (f x))) (declare (notinline h)) (h 1))) :call))
  (is (ir-contains? (optimized-sexp '(labels ((h (x) (f x))) (declare (notinline h)) (funcall #'h 1))) :call))
  (is (not (ir-contains? (optimized-sexp '(flet ((h (x) (f x))) (declare (inline h)) (h 1) (funcall #'h 2))) :call)))
  (is (not (ir-contains? (optimized-sexp '(labels ((h (x) (f x))) (declare (inline h)) (h 1) (h 2))) :call)))
  (is (not (ir-contains? (optimized-sexp '(locally (declare (notinline h)) (flet ((h () 1)) (h)))) :call)))
  ;; a function that loops is copied, and the function it is given with it: no closure and no call are left
  (let ((loops '(flet ((each (f) (dotimes (i 3) (funcall f i)))) (declare (inline each)) (each (lambda (i) (g i))) (each (lambda (i) (h i))))))
    (is (not (ir-contains? (optimized-sexp loops) :closure)))
    (is (not (ir-contains? (optimized-sexp loops) :call)))
    (is (ir-contains? (optimized-sexp (subst 'notinline 'inline loops)) :call)))
  (is (equal '(:gcall car ((:gref x))) (optimized-sexp '(locally (declare (notinline car)) (car x)))))
  (is (equal '(:gcall atom ((:gref x))) (optimized-sexp '(locally (declare (notinline atom)) (atom x)))))
  (is (equal '(:if (:prim consp ((:gref x))) (:const 2) (:const 1)) (optimized-sexp '(if (atom x) 1 2))))
  ;; NUMBERP is a primitive and GET a loop (D172), whose only call is for NIL, T and errors
  (is (equal '(:prim numberp ((:gref x))) (optimized-sexp '(numberp x))))
  (is (equal '(:gcall numberp ((:gref x))) (optimized-sexp '(locally (declare (notinline numberp)) (numberp x)))))
  (is (not (ir-contains? (optimized-sexp '(get x 'a)) 'get)))
  (dolist (form '((get x) (get x 'a 1 2) (locally (declare (notinline get)) (get x 'a))))
    (is (ir-contains? (optimized-sexp form) 'get) "~S should stay a call" form))
  ;; steps and signs are arithmetic primitives (D176), and so is AREF with two subscripts (D181)
  (is (equal '(:prim + ((:gref x) (:const 1))) (optimized-sexp '(1+ x))))
  (is (equal '(:prim = ((:gref x) (:const 0))) (optimized-sexp '(zerop x))))
  (is (equal '(:gcall 1+ ((:gref x))) (optimized-sexp '(locally (declare (notinline 1+)) (1+ x)))))
  (is (equal '(:prim djos-system::%aref2 ((:gref a) (:gref i) (:gref j))) (optimized-sexp '(aref a i j))))
  ;; and with one a primitive (D177)
  (is (equal '(:prim djos-system::%aref1 ((:gref a) (:gref i))) (optimized-sexp '(aref a i))))
  (dolist (form '((aref a) (aref a i j k) (locally (declare (notinline aref)) (aref a i)) (locally (declare (notinline aref)) (aref a i j))))
    (is (ir-contains? (optimized-sexp form) 'aref) "~S should call AREF" form))
  ;; CHAR reads like AREF, and arithmetic with more arguments is nested from the left (D182)
  (is (equal '(:prim djos-system::%aref1 ((:gref s) (:gref i))) (optimized-sexp '(char s i))))
  (is (equal '(:prim string ((:gref s))) (optimized-sexp '(string s))))
  (dolist (op '(+ - * / logand logior logxor))
    (is (equal `(:prim ,op ((:prim ,op ((:prim ,op ((:gref a) (:gref b))) (:gref c))) (:gref d))) (optimized-sexp `(,op a b c d)))))
  (dolist (form '((+ a) (- a) (< a b c) (max a b) (locally (declare (notinline +)) (+ a b c)) (locally (declare (notinline char)) (char s i))))
    (is (ir-contains? (optimized-sexp form) :gcall) "~S should stay a call" form))
  ;; the functions of a structure the unit defined are primitives, unless shadowed, NOTINLINE or miscalled (D177)
  (let ((djos-clc::*structure-functions* (make-hash-table :test #'eq)) (djos-clc::*ltv-cells* '()) (djos-clc::*toplevel-nodes* '()))
    (djos-system::note-structure-functions 'pt 'pt? '((pt-x 1 nil) (pt-y 2 t)))
    (is (ir-contains? (optimized-sexp '(pt-x p)) 'djos-system::%structure-read))
    (is (ir-contains? (optimized-sexp '(funcall #'(setf pt-x) 1 p)) 'djos-system::%structure-write))
    (is (ir-contains? (optimized-sexp '(pt? p)) 'djos-system::%structure-test))
    (dolist (form '((pt-x) (pt-x p q) (funcall #'(setf pt-y) 1 p) (locally (declare (notinline pt-x)) (pt-x p)) (flet ((pt-x (p) (f p))) (pt-x p))))
      (is (not (ir-contains? (optimized-sexp form) :ltv-ref)) "~S should not be open-coded" form)))
  ;; ASSOC and MEMBER with a constant :TEST are loops (D171); other calls stay calls
  (is (not (ir-contains? (optimized-sexp '(member x l :test #'eq)) :gcall)))
  (is (not (ir-contains? (optimized-sexp '(assoc x l :test 'eq)) :gcall)))
  ;; without keywords the test is EQL (D173), called only for a number: never for a literal that is not
  (dolist (form '((member 'a l) (assoc :k l) (member #\a l) (assoc 5 l :test #'eql) (member nil l)))
    (is (not (ir-contains? (optimized-sexp form) :gcall)) "~S should call nothing" form))
  (dolist (form '((member x l) (assoc x l) (member 1.5 l) (member (f) l :test 'eql)))
    (is (ir-contains? (optimized-sexp form) 'eql))
    (is (not (ir-contains? (optimized-sexp form) (first form)))))
  (is (ir-contains? (optimized-sexp '(locally (declare (notinline assoc)) (assoc x l))) 'assoc))
  (dolist (form '((member x) (member x l :test f) (member x l :test #'eq :key #'car) (member x l :test-not #'eq)
                  (member x l :test nil) (member x l :test 'nil) (assoc x l :key #'car) (assoc x l :test)
                  (assoc x l :test (function (lambda (a b) (eq a b))))
                  (locally (declare (notinline member)) (member x l :test #'eq))))
    (is (ir-contains? (optimized-sexp form) :gcall) "~S should stay a call" form))
  (is (ir-contains? (optimized-sexp '(locally (declare (notinline car))
                                       (locally (declare (inline car)) (car x)))) :prim))
  (let ((djos-clc::*use-compiler-macros* t))
    (unwind-protect
         (progn
           (setf (compiler-macro-function 'inline-cm-probe)
                 (lambda (form env) (declare (ignore form env)) 42))
           (is (equal '(:const 42) (optimized-sexp '(inline-cm-probe))))
           (is (equal '(:gcall inline-cm-probe ())
                      (optimized-sexp '(locally (declare (notinline inline-cm-probe)) (inline-cm-probe)))))
           (is (null (djos-clc::host-compiler-macro-function
                      'inline-cm-probe (djos-clc::bind-environment nil nil '((notinline inline-cm-probe)))))))
      (setf (compiler-macro-function 'inline-cm-probe) nil))))

(test optimizer-inlines
  "Check argument evaluation, optional defaults, rest lists and local exits after inlining
immediate lambdas and single-use FLET functions.  Keep bad-arity calls and reused closures."
  ;; a lambda called in place: its parameter is bound to the argument, without a temporary
  (is (equal '(:bind ((:var x)) ((:gcall g ())) (:gcall f ((:ref (:var x)))))
             (plain-names (optimized-sexp '((lambda (x) (f x)) (g))))))
  ;; constant arguments propagate; a missing optional argument takes its default
  (is (equal '(:gcall f ((:const 1) (:const 2)))
             (optimized-sexp '(funcall (lambda (a &optional (b 2) (c nil c-p)) (f a (if c-p c b))) 1))))
  ;; a rest list is consed in place
  (is (equal '(:bind ((:var r)) ((:prim cons ((:const 1) (:prim cons ((:const 2) (:const nil))))))
             (:gcall f ((:ref (:var r)))))
             (optimized-sexp '((lambda (&rest r) (f r)) 1 2))))
  ;; too few arguments: the call stays, to signal
  (is (ir-contains? (optimized-sexp '((lambda (x) (f x)))) :closure))
  ;; a local function used once is inlined, one used twice is not
  (is (not (ir-contains? (optimized-sexp '(flet ((h (x) (f x x))) (h (g)))) :closure)))
  (is (ir-contains? (optimized-sexp '(flet ((h (x) (f x))) (h 1) (h 2))) :closure))
  ;; a RETURN-FROM out of the inlined lambda becomes a local exit
  (is (equal '(:block b (:seq ((:gcall f ()) (:return b nil (:const 1)))))
             (optimized-sexp '(block b ((lambda () (f) (return-from b 1))) 2)))))

(test optimizer-inlines-labels
  "Check that optimization inlines chains of single-use LABELS functions and drops dead
chains, but retains recursive, mutually recursive, multiply called and escaping functions."
  ;; a LABELS function called once
  (is (equal '(:gcall g ((:const 1))) (optimized-sexp '(labels ((f (x) (g x))) (f 1)))))
  ;; a chain: G (called once, from F) first, then F, which no longer refers to G
  (is (equal '(:const 1) (optimized-sexp '(labels ((f () (g)) (g () 1)) (f)))))
  ;; an unused LABELS function disappears, and so does the one only it called
  (is (equal '(:const 2) (optimized-sexp '(labels ((u () (v)) (v () 1)) 2))))
  ;; recursive, mutually recursive, called twice, or passed as a value: kept
  (is (ir-contains? (optimized-sexp '(labels ((f (n) (if (p n) 0 (f (h n))))) (f 3))) :closure))
  (is (ir-contains? (optimized-sexp '(labels ((ev (n) (if (p n) t (od (h n))))
                                              (od (n) (if (p n) nil (ev (h n)))))
                                      (ev 10)))
                    :closure))
  (is (ir-contains? (optimized-sexp '(labels ((f (x) (g x))) (f 1) (f 2))) :closure))
  (is (ir-contains? (optimized-sexp '(labels ((f (x) (g x))) (mapcar #'f (h)))) :closure)))
