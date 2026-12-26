;;; -*- mode: lisp; -*-
;;; CLC code generation: arithmetic on operands known or expected to be floats (D183).
;;; Part of the code generator begun in clc-codegen.lisp.

(in-package "DJOS-CLC")

;;; Declarations and literals say which operands are floats. FLOAT-FORMAT derives from them the format an
;;; expression will have, and whether that is certain. An operation with such an operand is compiled
;;; together with the operations that feed it: their operands, the leaves, are evaluated first, then
;;; one pseudo-atomic section computes everything in XMM registers and only the result becomes an object.
;;;
;;; A leaf whose format is not certain is tested. If one is not what the section needs, or a result is
;;; infinite or not a number, the operations are done again one at a time by the runtime, from the saved
;;; leaves. So a wrong expectation costs time only, and errors are those of the generic functions.
;;;
;;; Unboxed double-floats (D217).  Where the inference (clc-types.lisp) says so, a frame slot, an argument or a result is
;;; the 64 bits of a double-float instead of an object.  Such a word, which the context :DOUBLE leaves in RAX, is the
;;; bits INVERTED.  The collector takes for a reference only a word whose high 16 bits are zero.  The bits
;;; of a small denormalized number look like that, but inverted, only those of a NaN that no operation makes; UNBOX-WORD
;;; changes one.  So the word is safe wherever a descriptor is, outside pseudo-atomic sections too.

;;; ------------------------------------------------------------------------------------------
;;; Formats

(defparameter *float-functions* '(sin cos tan asin acos atan sinh cosh tanh exp log sqrt abs signum)
  "Functions that usually return a float of their first argument's format.")

(defun literal-format (x)
  "The format of the literal X if it is a float, else NIL."
  (typecase x (single-float :single-float) (double-float :double-float)))

(defun wider-format (a b)
  "The format of an operation on formats A and B, one of which may be NIL."
  (cond ((or (eq a :double-float) (eq b :double-float)) :double-float)
        ((or a b) :single-float)))

(defun float-format (node &optional (depth 6))
  "The float format expected of NODE's primary value, or NIL, and whether it is certain on normal return.
What inference has not proved, declarations and the shape of NODE suggest. Bound the lookahead, as INTEGER-BOUNDS does."
  (cond
    ((or (not *optimize*) *restricted-code* (not (plusp depth))) (values nil nil))
    ((node/type node)
     (let ((format (type-format (node/type node))))
       (if format (values format t) (values (suggested-format node depth) nil))))
    (t (suggested-format node depth))))

(defun type-format (type)
  "The float format all values of TYPE have, or NIL."
  (cond ((type-within? type +doubles+) :double-float)
        ((type-within? type +singles+) :single-float)))

(defun suggested-format (node depth)
  "FLOAT-FORMAT without the inferred type of NODE itself."
  (case (node/kind node)
    (:const (let ((format (literal-format (const-node/value node)))) (values format (and format t))))
    (:ref (let ((var (ref-node/var node))) (values (var/float var) (var/float-certain var))))
    (:checked (let ((format (float-check (checked-node/check node)))) (values format (and format t))))
    (:if (multiple-value-bind (then then-certain) (float-format (if-node/then node) (1- depth))
           (multiple-value-bind (else else-certain) (float-format (if-node/else node) (1- depth))
             (if (eq then else) (values then (and then-certain else-certain)) (values nil nil)))))
    (:prim
     (let ((args (prim-node/args node)))
       (case (prim-node/name node)
         ((+ - * /) (operation-format (first args) (second args) (1- depth)))
         ((djos-system::%aref1 djos-system::%aref2)
          (values (and (ref-node? (first args)) (var/elements (ref-node/var (first args)))) nil))
         (t (values nil nil)))))
    (:gcall
     (let ((name (gcall-node/name node)) (args (gcall-node/args node)))
       (values (cond ((null args) nil)
                     ((and (eq name '-) (null (rest args))) (values (float-format (first args) (1- depth))))
                     ((member name *float-functions*) (values (float-format (first args) (1- depth))))
                     ((and (member name '(coerce float)) (= (length args) 2))
                      (if (eq name 'float)
                          (values (float-format (second args) (1- depth)))
                          (and (const-node? (second args)) (float-type-format (const-node/value (second args)))))))
               nil)))
    (t (values nil nil))))

(defun operation-format (a b &optional (depth 6))
  "FLOAT-FORMAT of an arithmetic operation on the nodes A and B. A double makes the result a double and a
single and an integer make a single; any other pairing is only an expectation."
  (multiple-value-bind (left left-certain) (float-format a depth)
    (multiple-value-bind (right right-certain) (float-format b depth)
      (let ((format (wider-format left right)))
        (values format
                (and format
                     (or (and (or left-certain (and (integer-bounds a) t))
                              (or right-certain (and (integer-bounds b) t)))
                         (eq format (type-format (arithmetic-type '+ (node-type a) (node-type b)))))))))))

(defun note-float-binding (var init)
  "Record what binding VAR to INIT (or to an unknown value, if NIL) tells of its format. A declared format
is checked at every store. Without one the initial value is evidence, and proof if VAR is never assigned."
  (let ((declared (float-check (var/check var))))
    (multiple-value-bind (format certain) (if (and init (not (var/special var)) (not (eq (var/shared var) :given)))
                                              (float-format init)
                                              (values nil nil))
      (setf (var/float var) (or declared format (var/hint var))
            (var/float-certain var) (and (or declared (and certain (not (var/assigned var)))) t))
      (when (and init (null (var/elements var)) (ref-node? init))
        (setf (var/elements var) (var/elements (ref-node/var init)))))))

;;; ------------------------------------------------------------------------------------------
;;; Operation trees

(defstruct (float-op (:conc-name float-op/) (:predicate float-op?) (:copier nil))
  "An operation done in XMM registers: a primitive's NAME, or a unary operation's (see UNARY-FLOAT-OPERATION), the FORMAT
of its result, its operands (RIGHT is NIL if it has one) and the format in which to compute a unary one's."
  (name nil :read-only t) (format nil :read-only t) (left nil :read-only t) (right nil :read-only t)
  (operand-format nil :read-only t))

(defstruct (float-leaf (:conc-name float-leaf/) (:predicate float-leaf?) (:copier nil))
  "An operand that is not computed in the section: a float literal's VALUE in the operation's format, or
a NODE of the EXPECTED format or NIL, whose value is taken unboxed if RAW?. WORD is the stack word that saves it; a
variable read in place has none."
  (node nil :read-only t) (value nil :read-only t) (expected nil :read-only t) (certain nil :read-only t)
  (raw? nil :read-only t)
  (word nil))

(defparameter *float-registers* '(:xmm0 :xmm1 :xmm2 :xmm3 :xmm4 :xmm5 :xmm6 :xmm7)
  "Registers of a section. An operand on the right of an operation needs one more than the one on its left.")

(defun unary-float-operation (name args)
  "If the global function NAME with the nodes ARGS may be an operation on one float, or a conversion to one: the operation
\(:NEGATE, :ABSOLUTE, :ROOT or :CONVERT) and a conversion's format, as a list."
  (let ((second (second args)))
    (case (length args)
      (1 (case name (- '(:negate nil)) (abs '(:absolute nil)) (sqrt '(:root nil))))
      (2 (and (const-node? second)
              (let ((format (case name
                              (coerce (and (symbolp (const-node/value second)) (float-type-format (const-node/value second))))
                              (float (literal-format (const-node/value second))))))
                (and format (list :convert format))))))))

(defparameter *unchecked-float-operations*
  '((djos-system::%d+ +) (djos-system::%d- -) (djos-system::%d* *) (djos-system::%d/ /) (djos-system::%dsqrt :root)
    (djos-system::%fixnum-to-double :fixnum) (djos-system::%single-to-double :convert)
    (djos-system::%d<) (djos-system::%d=) (djos-system::%double-to-fixnum) (djos-system::%double-to-single))
  "The runtime's primitives on known doubles, which may give infinities and NaNs, with the operation done in XMM registers
by each that has a double as its result.")

(defun unchecked-float-operation (name)
  "NAME's entry in *UNCHECKED-FLOAT-OPERATIONS*, or NIL."
  (assoc name *unchecked-float-operations*))

(defun movable? (node)
  "True if evaluating NODE changes nothing and calls nothing of the program's, so that it may come before an
earlier operation that signals an error, and before the reading of a variable."
  (case (node/kind node)
    ((:const :ref :gref :ltv-ref) t)
    (:checked (movable? (checked-node/value node)))
    (:prim (and (member (prim-node/name node)
                        '(+ - * / < > <= >= = car cdr svref schar char-code djos-system::%car djos-system::%cdr
                          djos-system::%aref1 djos-system::%aref2 djos-system::%structure-read djos-system::%arg
                          djos-system::%d+ djos-system::%d- djos-system::%d* djos-system::%d/ djos-system::%dsqrt
                          djos-system::%fixnum-to-double djos-system::%single-to-double))
                (every #'movable? (prim-node/args node))))
    (:gcall (and (or (member (gcall-node/name node) *float-functions*)
                     (unary-float-operation (gcall-node/name node) (gcall-node/args node)))
                 (every #'movable? (gcall-node/args node))))))

(defun map-leaves (function tree)
  "Call FUNCTION on TREE's leaves in evaluation order."
  (if (float-leaf? tree)
      (funcall function tree)
      (progn (map-leaves function (float-op/left tree))
             (when (float-op/right tree) (map-leaves function (float-op/right tree))))))

(defun movable-leaves? (tree)
  "True if every operand saved for TREE is movable."
  (map-leaves (lambda (leaf) (unless (movable? (float-leaf/node leaf)) (return-from movable-leaves? nil))) tree)
  t)

(defun raw-source? (node)
  "Can NODE, whose value is certainly a double-float, give it unboxed at no cost?"
  (and (double-node? node)
       (case (node/kind node)
         (:const nil)
         (:ref (var-raw? (ref-node/var node)))
         (:kcall (result-raw? (kcall-node/fn node)))
         (:prim (let ((name (prim-node/name node)))
                  (or (member name '(+ - * /))
                      (second (unchecked-float-operation name))
                      (and (eq name 'djos-system::%arg) (parameter-raw? *fn* (const-node/value (first (prim-node/args node))))))))
         (:gcall (unary-float-operation (gcall-node/name node) (gcall-node/args node)))
         ((:if :seq :bind :mvbind :set) t)
         (:block (not (blk/nonlocal (block-node/blk node)))))))

(defun node-leaf (node format)
  "A leaf for NODE, an operand of an operation in FORMAT. A literal that FORMAT holds exactly is converted now."
  (multiple-value-bind (expected certain) (float-format node)
    (let ((x (and (const-node? node) (const-node/value node))))
      (make-float-leaf :node node :expected expected :certain certain :raw? (and (raw-source? node) t)
                       :value (cond ((eq (literal-format x) format) x)
                                    ((and (typep x 'single-float) (eq format :double-float)) (float x 1d0))
                                    ((integerp x)
                                     (if (eq format :double-float)
                                         (and (<= (abs x) (expt 2 53)) (float x 1d0))
                                         (and (<= (abs x) (expt 2 24)) (float x 1.0)))))))))

(defun unary-tree (name args register)
  "The tree of the call of the function NAME with ARGS if it is a unary operation worth doing in XMM registers, or NIL."
  (destructuring-bind (&optional operation format) (unary-float-operation name args)
    (when operation
      (let* ((node (first args)) (expected (values (float-format node))))
        ;; a conversion of what may be anything is better left to the function
        (when (or expected (and format (type-within? (node-type node) +reals+)))
          (let ((operand-format (or expected format)))
            (make-float-op :name operation :format (or format expected) :operand-format operand-format
                           :left (operand-tree node operand-format register))))))))

(defun operand-tree (node format register)
  "The tree of NODE, an operand in the REGISTERth register of an operation in FORMAT."
  (let ((tree (and (< (1+ register) (length *float-registers*))
                   (cond ((and (prim-node? node) (member (prim-node/name node) '(+ - * /)))
                          (let ((own (values (operation-format (first (prim-node/args node)) (second (prim-node/args node))))))
                            (and own (operation-tree (prim-node/name node) (prim-node/args node) own register))))
                         ((gcall-node? node) (unary-tree (gcall-node/name node) (gcall-node/args node) register))))))
    (if (and tree (or (eq (float-op/format tree) format) (eq format :double-float)))
        tree
        (node-leaf node format))))

(defun operation-tree (name args format register)
  "The tree of the operation NAME on two nodes. If the right operand may have effects, the left one's
operations come before them, so its value is a leaf."
  (let ((left (operand-tree (first args) format register)) (right (operand-tree (second args) format (1+ register))))
    (when (and (float-op? left) (not (movable-leaves? right)))
      (setf left (node-leaf (first args) format)))
    (make-float-op :name name :format format :left left :right right)))

(defun save-leaves (tree)
  "Evaluate TREE's leaves in order onto the stack. A literal needs no word, nor does a variable that nothing
evaluated meanwhile can assign."
  (let ((quiet (movable-leaves? tree)))
    (map-leaves (lambda (leaf)
                  (let ((node (float-leaf/node leaf)))
                    (unless (or (const-node? node)
                                (and (ref-node? node) (or quiet (not (var/assigned (ref-node/var node))))))
                      (cg node (if (float-leaf/raw? leaf) :double :value))
                      (setf (float-leaf/word leaf) *depth*)
                      (push-rax))))
                tree)))

(defun load-leaf (leaf)
  "RAX = the value of LEAF as an object."
  (load-leaf-word leaf)
  (when (float-leaf/raw? leaf) (box-word)))

(defun load-leaf-word (leaf)
  "RAX = the value of LEAF: an object, or if RAW? an unboxed double-float."
  (let ((node (float-leaf/node leaf)) (word (float-leaf/word leaf)))
    (cond (word (emit `(mov :rax (@ (+ :rsp ,(* 8 (- *depth* word 1)))))))
          ((const-node? node) (cg-constant (const-node/value node)))
          ((float-leaf/raw? leaf) (load-var-cell (ref-node/var node)))
          (t (load-var (ref-node/var node))))))

;;; ------------------------------------------------------------------------------------------
;;; The section

(defvar *detours* '()
  "Functions that emit the rarer conversions of the section being generated, after its main path.")

(defun load-float-literal (x register)
  "REGISTER = the float X, from its bits."
  (if (typep x 'double-float)
      (emit `(mov :rax ,(double-float-word x)) `(movq ,register :rax))
      (emit `(mov :eax ,(ash (single-float-descriptor x) -32)) `(movd ,register :eax))))

(defun unpack-single (register format)
  "REGISTER = the single-float object in RAX, in FORMAT."
  (emit '(shr :rax 32) `(movd ,register :eax))
  (when (eq format :double-float) (emit `(cvtss2sd ,register ,register))))

(defun convert-fixnum (register format slow)
  "REGISTER = the fixnum in RAX in FORMAT, if that holds it exactly; go to SLOW for anything else."
  (destructuring-bind (digits convert) (if (eq format :double-float) '(53 cvtsi2sd) '(24 cvtsi2ss))
    (emit '(test :al 1) `(jne ,slow)
          '(mov :r9 :rax) `(sar :r9 ,(1+ digits)) '(add :r9 1) '(cmp :r9 1) `(ja ,slow)
          '(mov :r9 :rax) '(sar :r9 1) `(,convert ,register :r9))))

(defun compute-leaf (leaf format register slow)
  "REGISTER = LEAF's value in FORMAT. A leaf expected to have that format must have it, or the operation
might not have it either; any other is converted if that is exact."
  (if (float-leaf/value leaf)
      (load-float-literal (float-leaf/value leaf) register)
      (let ((single-tag (djos-constants:widetag :single-float)) (expected (float-leaf/expected leaf))
            (strict (eq (float-leaf/expected leaf) format)))
        (load-leaf-word leaf)
        (cond ((float-leaf/raw? leaf) (emit '(xor :rax -1) `(movq ,register :rax)))
              ((and (float-leaf/certain leaf) (eq expected :single-float)) (unpack-single register format))
              ((and (float-leaf/certain leaf) (eq format :double-float)) (emit-load-double :rax register))
              (t (let ((other (if strict slow (new-label "FOTHER"))) (done (new-label "FLEAF")))
                   (if (eq format :double-float)
                       (progn (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
                                    `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,other)
                                    `(cmp :byte (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :double-float))
                                    `(jne ,slow))
                              (emit-load-double :rax register))
                       (progn (emit `(cmp :al ,single-tag) `(jne ,other))
                              (unpack-single register format)))
                   (emit `(:label ,done))
                   (unless strict
                     (push (lambda ()
                             (emit `(:label ,other))
                             (when (eq format :double-float)
                               (let ((fixnum (new-label "FFIX")))
                                 (emit `(cmp :al ,single-tag) `(jne ,fixnum))
                                 (unpack-single register format)
                                 (emit `(jmp ,done) `(:label ,fixnum))))
                             (convert-fixnum register format slow)
                             (emit `(jmp ,done)))
                           *detours*))))))))

(defun check-finite (register format slow)
  "Go to SLOW if REGISTER holds an infinity or a NaN, whose exponent is all ones."
  (if (eq format :double-float)
      (emit `(movq :r9 ,register) '(shl :r9 1) '(shr :r9 53) '(cmp :r9 #x7FF) `(je ,slow))
      (emit `(movd :r9d ,register) '(and :r9d #x7F800000) '(cmp :r9d #x7F800000) `(je ,slow))))

(defun compute-operand (tree format index slow)
  "The INDEXth register = TREE's value in FORMAT."
  (let ((register (nth index *float-registers*)))
    (if (float-leaf? tree)
        (compute-leaf tree format register slow)
        (progn (compute-tree tree index slow)
               (unless (eq (float-op/format tree) format) (emit `(cvtss2sd ,register ,register)))))))

(defun compute-tree (tree index slow)
  "The INDEXth register = the result of TREE. Sums, differences and products with an infinity or a NaN
give one again, so testing the last result is enough; but a quotient by an infinity is zero, so a
computed divisor is tested first. Without SLOW, nothing is tested."
  (let ((format (float-op/format tree)) (name (float-op/name tree)) (right (float-op/right tree))
        (a (nth index *float-registers*)) (b (nth (1+ index) *float-registers*)))
    (if (null right)
        (compute-unary tree index slow)
        (progn
          (compute-operand (float-op/left tree) format index slow)
          (compute-operand right format (1+ index) slow)
          (when (and slow (eq name '/) (float-op? right)) (check-finite b format slow))
          (emit (list (ecase name
                        (+ (if (eq format :double-float) 'addsd 'addss))
                        (- (if (eq format :double-float) 'subsd 'subss))
                        (* (if (eq format :double-float) 'mulsd 'mulss))
                        (/ (if (eq format :double-float) 'divsd 'divss)))
                      a b))))))

(defun compute-unary (tree index slow)
  "The INDEXth register = the result of TREE, an operation on one operand. The root of a number below zero is left to SLOW."
  (let* ((a (nth index *float-registers*)) (format (float-op/format tree)) (double? (eq format :double-float))
         (operand (float-op/left tree)) (operand-format (float-op/operand-format tree)))
    (flet ((through-word (&rest instructions)
             "Change A by INSTRUCTIONS on its bits in R9."
             (emit (if double? `(movq :r9 ,a) `(movd :r9d ,a)))
             (emit-list instructions)
             (emit (if double? `(movq ,a :r9) `(movd ,a :r9d)))))
      (if (eq (float-op/name tree) :fixnum)
          (progn (load-leaf operand) (emit '(sar :rax 1) `(cvtsi2sd ,a :rax)))
          (compute-operand operand operand-format index slow))
      (ecase (float-op/name tree)
        (:fixnum nil)
        (:convert (unless (eq format operand-format) (emit (list (if double? 'cvtss2sd 'cvtsd2ss) a a))))
        (:negate (if double?
                     (through-word '(mov :r8 #x8000000000000000) '(xor :r9 :r8))
                     (through-word '(mov :r8d #x80000000) '(xor :r9d :r8d))))
        (:absolute (if double? (through-word '(shl :r9 1) '(shr :r9 1)) (through-word '(shl :r9d 1) '(shr :r9d 1))))
        (:root
         ;; unsigned, the bits of a number below zero are above those of minus zero
         (when (and slow (or (float-op? operand) (may-be-negative? (node-type (float-leaf/node operand)))))
           (if double?
               (emit `(movq :r9 ,a) '(mov :r8 #x8000000000000000) '(cmp :r9 :r8) `(ja ,slow))
               (emit `(movd :r9d ,a) '(mov :r8d #x80000000) '(cmp :r9d :r8d) `(ja ,slow))))
         (if double?
             (emit `(sqrtsd ,a ,a))
             ;; rounded twice, a single's root is still the nearest
             (emit `(cvtss2sd ,a ,a) `(sqrtsd ,a ,a) `(cvtsd2ss ,a ,a))))))))

(defun call-two-arg (function)
  "RAX = the global FUNCTION of two arguments applied to RAX and RCX."
  (emit '(push :rax) '(push :rcx))
  (load-global-function function)
  (emit `(mov :ecx 4) `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
  (set-rsp *base* *depth*))

(defun recompute-unary (tree)
  "RAX = the result of TREE, an operation on one operand, done by the global function."
  (recompute-tree (float-op/left tree))
  (cond ((eq (float-op/name tree) :convert)
         (push-rax)
         (load-symbol (if (eq (float-op/format tree) :double-float) 'double-float 'single-float))
         (emit '(mov :rcx :rax))
         (pop-reg :rax)
         (call-two-arg 'coerce))
        (t (emit '(push :rax))
           (load-global-function (ecase (float-op/name tree) (:negate '-) (:absolute 'abs) (:root 'sqrt)))
           (emit `(mov :ecx 2) `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
           (set-rsp *base* *depth*))))

(defun recompute-tree (tree)
  "RAX = TREE's result, each operation done on objects by the unit's float routine or the generic function."
  (cond
    ((float-leaf? tree) (load-leaf tree))
    ((null (float-op/right tree)) (recompute-unary tree))
    (t
     (let ((done (new-label "FDONE")))
       (recompute-operands (float-op/left tree) (float-op/right tree))
       (destructuring-bind (routine function)
           (ecase (float-op/name tree)
             (+ (list :clc-float-add (sys "TWO-ARG-+")))
             (- (list :clc-float-subtract (sys "TWO-ARG--")))
             (* (list :clc-float-multiply (sys "TWO-ARG-*")))
             (/ (list :clc-float-divide (sys "TWO-ARG-/"))))
         (try-float-routine routine nil nil done)
         (call-two-arg function))
       (emit `(:label ,done))))))

(defun recompute-operands (left right)
  "RAX and RCX = the results of the trees LEFT and RIGHT."
  (recompute-tree left)
  (push-rax)
  (recompute-tree right)
  (emit '(mov :rcx :rax))
  (pop-reg :rax))

(defun drop-leaves (depth)
  "Take the saved leaves off the stack, back to DEPTH words, without touching the flags or results."
  (when (> *depth* depth) (set-rsp *base* depth)))

(defun cg-float-operation (name args ctx &optional check)
  "Compile the arithmetic primitive NAME on ARGS if a float is expected, and return true. With CHECK, the
format expected, a result that might not have it is checked. Otherwise emit nothing and return NIL."
  (multiple-value-bind (format certain) (operation-format (first args) (second args))
    (when format
      (cg-float-tree (operation-tree name args format 0) ctx (and (not certain) check))
      t)))

(defun cg-float-call (name args ctx)
  "Compile the call of the global function NAME with ARGS in place if it is an operation on one float, and return true.
Otherwise emit nothing and return NIL."
  (let ((tree (and *optimize* (unary-tree name args 0))))
    (when tree
      (cg-float-tree tree ctx nil)
      t)))

(defun cg-float-tree (tree ctx check)
  "Compile TREE. A result of the slow path is checked against CHECK, if any."
  (let ((format (float-op/format tree)) (depth *depth*) (*detours* '())
        (slow (new-label "FSLOW")) (done (new-label "FLOAT")))
    (save-leaves tree)
    (pa-begin)
    (compute-tree tree 0 slow)
    (check-finite :xmm0 format slow)
    (cond ((eq ctx :double) (emit '(movq :rax :xmm0) '(xor :rax -1)))
          ((eq format :double-float) (emit-box-double))
          (t (emit '(movd :eax :xmm0) '(shl :rax 32) `(or :rax ,(djos-constants:widetag :single-float)))))
    (pa-end)
    (drop-leaves depth)
    (emit `(jmp ,done))
    (mapc #'funcall (reverse *detours*))
    (emit `(:label ,slow))
    (pa-end)
    (recompute-tree tree)
    (drop-leaves depth)
    (setf *depth* depth)
    (cond ((eq ctx :double) (unbox-word t))
          (check (check-primary-result check)))
    (emit `(:label ,done))
    (single ctx)))

(defun cg-float-comparison (args ctx jump function)
  "Compile the comparison that JUMP selects after comparing integers, if either of ARGS is expected to be a
float, and return true. FUNCTION is the generic one. An unordered comparison goes to it."
  (let ((format (values (operation-format (first args) (second args)))))
    (when format
      (let* ((tree (operation-tree jump args format 0)) (depth *depth*) (*detours* '())
             (left (float-op/left tree)) (right (float-op/right tree))
             (slow (new-label "FSLOW")) (true (new-label "FTRUE")) (compare (new-label "COMPARE")) (done (new-label "FCMP")))
        (save-leaves tree)
        (pa-begin)
        (compute-operand left format 0 slow)
        (compute-operand right format 1 slow)
        (when (float-op? left) (check-finite :xmm0 format slow))
        (when (float-op? right) (check-finite :xmm1 format slow))
        (emit `(,(if (eq format :double-float) 'ucomisd 'ucomiss) :xmm0 :xmm1) `(jp ,slow)
              ;; the moves leave the flags, which the end of the section does not
              '(mov :r9d 2) `(,(ecase jump (jl 'jb) (jg 'ja) (jle 'jbe) (jge 'jae) (je 'je)) ,true)
              '(mov :r9d 0) `(:label ,true))
        (pa-end)
        (drop-leaves depth)
        (emit '(test :r9d :r9d))
        (boolean-result 'jne)
        (emit `(jmp ,done))
        (mapc #'funcall (reverse *detours*))
        (emit `(:label ,slow))
        (pa-end)
        (recompute-operands left right)
        (try-float-routine :clc-float-compare nil nil compare)
        (call-two-arg function)
        (drop-leaves depth)
        (emit `(jmp ,done) `(:label ,compare))
        (drop-leaves depth)
        (emit '(cmp :rax :rcx))
        (boolean-result jump)
        (setf *depth* depth)
        (emit `(:label ,done))
        (single ctx)
        t))))

;;; ------------------------------------------------------------------------------------------
;;; The runtime's operations on known doubles.  They test nothing: they are what the generic functions are made of.

(defun unchecked-tree (node register)
  "The tree of NODE, a known double in the REGISTERth register."
  (let ((operation (and (prim-node? node) (second (unchecked-float-operation (prim-node/name node))))))
    (if (and operation (< (1+ register) (length *float-registers*)))
        (unchecked-operation-tree operation (prim-node/args node) register)
        (make-float-leaf :node node :expected :double-float :certain t :raw? (and (raw-source? node) t)
                         :value (and (const-node? node) (typep (const-node/value node) 'double-float) (const-node/value node))))))

(defun unchecked-operation-tree (operation args register)
  "The tree of OPERATION on the nodes ARGS. The operations have no effects, so their order does not matter."
  (destructuring-bind (left &optional right) args
    (case operation
      ((:fixnum :convert)
       (make-float-op :name operation :format :double-float :operand-format :single-float
                      :left (make-float-leaf :node left :expected :single-float :certain t)))
      (t (make-float-op :name operation :format :double-float :operand-format :double-float
                        :left (unchecked-tree left register)
                        :right (and right (unchecked-tree right (1+ register))))))))

(defun compute-unchecked (args)
  "Begin a section, with the known doubles ARGS in its first registers."
  (let ((trees '()) (index -1) (depth *depth*))
    (dolist (arg args) (push (unchecked-tree arg (incf index)) trees))
    (setf trees (nreverse trees) index -1)
    (dolist (tree trees) (save-leaves tree))
    (pa-begin)
    (dolist (tree trees) (compute-operand tree :double-float (incf index) nil))
    (drop-leaves depth)
    (setf *depth* depth)))

(defun cg-unchecked-operation (name args ctx)
  "Compile the primitive NAME, whose result is a double, on ARGS with the operations that feed it."
  (let ((tree (unchecked-operation-tree (second (unchecked-float-operation name)) args 0)) (depth *depth*))
    (save-leaves tree)
    (pa-begin)
    (compute-tree tree 0 nil)
    (if (eq ctx :double)
        (emit '(movq :rax :xmm0) '(xor :rax -1))
        (emit-box-double))
    (pa-end)
    (drop-leaves depth)
    (setf *depth* depth)
    (single ctx)))

;;; ------------------------------------------------------------------------------------------
;;; Unboxed double-floats

(defun box-word ()
  "RAX = an object of the unboxed double-float in RAX."
  (pa-begin)
  (emit '(xor :rax -1) '(movq :xmm0 :rax))
  (emit-box-double)
  (pa-end))

(defun unbox-word (check?)
  "RAX = the unboxed double-float of the object in RAX. With CHECK?, any other object is a type error."
  (when check? (check-primary-result :double-float))
  (let ((ok (new-label "UNBOXED")))
    (pa-begin)
    (emit-double-bits :rax)
    (emit '(xor :r8 -1) '(mov :rax :r8) '(shr :r8 48) `(jne ,ok)
          ;; this NaN's word could be taken for a reference: change its payload
          '(mov :r8 #x1000000000000) '(or :rax :r8)
          `(:label ,ok))
    (pa-end)))

(defun cg-double (node tail)
  "RAX = the value of NODE as an unboxed double-float: computed so where that is possible, else taken from the object, which
is checked unless inference proved its type. TAIL is true in tail position of a function that returns one."
  (flet ((object (check?)
           (cg-node node :value nil)
           (unbox-word check?)))
    (case (node/kind node)
      (:const (if (typep (const-node/value node) 'double-float)
                  (emit `(mov :rax ,(logxor (double-float-word (const-node/value node)) #xFFFFFFFFFFFFFFFF)))
                  (object t)))
      (:ref (if (var-raw? (ref-node/var node))
                (load-var-cell (ref-node/var node))
                (object (not (double-node? node)))))
      (:set (let ((var (set-node/var node)))
              (if (var-raw? var)
                  (progn (cg-checked (set-node/value node) (var/check var) :double nil (var/trusted var)) (store-var var))
                  (object (not (double-node? node))))))
      (:checked (cg-checked (checked-node/value node) (checked-node/check node) :double tail (checked-node/trusted node)))
      (:if (cg-if node :double tail))
      (:seq (let next ((nodes (seq-node/nodes node)))
              (cond ((rest nodes) (cg (first nodes) :effect) (next (rest nodes)))
                    (t (let ((*tail* tail)) (cg (first nodes) :double))))))
      (:bind (cg-bind (bind-node/vars node) (bind-node/inits node) nil (bind-node/body node) :double tail))
      (:mvbind (cg-bind (mvbind-node/vars node) nil (mvbind-node/form node) (mvbind-node/body node) :double tail))
      (:block (if (blk/nonlocal (block-node/blk node))
                  (object (not (double-node? node)))
                  (cg-block node :double tail)))
      (:kcall (cond ((result-raw? (kcall-node/fn node)) (cg-known-call (kcall-node/fn node) (kcall-node/args node) tail))
                    (t (object (not (double-node? node))))))
      (:prim (let ((name (prim-node/name node)) (args (prim-node/args node)))
               (cond ((and (member name '(+ - * /)) (eq (operation-format (first args) (second args)) :double-float))
                      (cg-float-operation name args :double))
                     ((second (unchecked-float-operation name)) (cg-unchecked-operation name args :double))
                     ((and (eq name 'djos-system::%arg) (parameter-raw? *fn* (const-node/value (first args))))
                      (cg-prim name args :double))
                     (t (object (not (double-node? node)))))))
      (:gcall (let ((tree (unary-tree (gcall-node/name node) (gcall-node/args node) 0)))
                (if (and tree (eq (float-op/format tree) :double-float))
                    (cg-float-tree tree :double nil)
                    (object (not (double-node? node))))))
      ;; control does not come back
      ((:return :go :throw) (cg-node node :value nil))
      (t (object (not (double-node? node)))))))
