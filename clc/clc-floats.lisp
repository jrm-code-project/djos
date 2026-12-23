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
Bound the lookahead, as INTEGER-BOUNDS does."
  (if (or (not *optimize*) *restricted-code* (not (plusp depth)))
      (values nil nil)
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
                         ((member name *float-functions*) (values (float-format (first args) (1- depth))))
                         ((and (member name '(coerce float)) (= (length args) 2))
                          (if (eq name 'float)
                              (values (float-format (second args) (1- depth)))
                              (and (const-node? (second args)) (float-type-format (const-node/value (second args)))))))
                   nil)))
        (t (values nil nil)))))

(defun operation-format (a b &optional (depth 6))
  "FLOAT-FORMAT of an arithmetic operation on the nodes A and B. A double makes the result a double and a
single and an integer make a single; any other pairing is only an expectation."
  (multiple-value-bind (left left-certain) (float-format a depth)
    (multiple-value-bind (right right-certain) (float-format b depth)
      (let ((format (wider-format left right)))
        (values format
                (and format
                     (or left-certain (and (integer-bounds a) t))
                     (or right-certain (and (integer-bounds b) t))))))))

(defun note-float-binding (var init)
  "Record what binding VAR to INIT (or to an unknown value, if NIL) tells of its format. A declared format
is checked at every store. Without one the initial value is evidence, and proof if VAR is never assigned."
  (let ((declared (float-check (var/check var))))
    (multiple-value-bind (format certain) (if (and init (not (var/special var)) (not (eq (var/shared var) :given)))
                                              (float-format init)
                                              (values nil nil))
      (setf (var/float var) (or declared format)
            (var/float-certain var) (and (or declared (and certain (not (var/assigned var)))) t))
      (when (and init (null (var/elements var)) (ref-node? init))
        (setf (var/elements var) (var/elements (ref-node/var init)))))))

;;; ------------------------------------------------------------------------------------------
;;; Operation trees

(defstruct (float-op (:conc-name float-op/) (:predicate float-op?) (:copier nil))
  "An operation done in XMM registers: a primitive's NAME, the FORMAT it works in and its operands."
  (name nil :read-only t) (format nil :read-only t) (left nil :read-only t) (right nil :read-only t))

(defstruct (float-leaf (:conc-name float-leaf/) (:predicate float-leaf?) (:copier nil))
  "An operand that is not computed in the section: a float literal's VALUE in the operation's format, or
a NODE of the EXPECTED format or NIL. WORD is the stack word that saves it; a variable read in place has none."
  (node nil :read-only t) (value nil :read-only t) (expected nil :read-only t) (certain nil :read-only t)
  (word nil))

(defparameter *float-registers* '(:xmm0 :xmm1 :xmm2 :xmm3 :xmm4 :xmm5 :xmm6 :xmm7)
  "Registers of a section. An operand on the right of an operation needs one more than the one on its left.")

(defun movable? (node)
  "True if evaluating NODE changes nothing and calls nothing of the program's, so that it may come before an
earlier operation that signals an error, and before the reading of a variable."
  (case (node/kind node)
    ((:const :ref :gref :ltv-ref) t)
    (:checked (movable? (checked-node/value node)))
    (:prim (and (member (prim-node/name node)
                        '(+ - * / < > <= >= = car cdr svref schar char-code djos-system::%car djos-system::%cdr
                          djos-system::%aref1 djos-system::%aref2 djos-system::%structure-read))
                (every #'movable? (prim-node/args node))))
    (:gcall (and (member (gcall-node/name node) *float-functions*) (every #'movable? (gcall-node/args node))))))

(defun map-leaves (function tree)
  "Call FUNCTION on TREE's leaves in evaluation order."
  (if (float-leaf? tree)
      (funcall function tree)
      (progn (map-leaves function (float-op/left tree)) (map-leaves function (float-op/right tree)))))

(defun movable-leaves? (tree)
  "True if every operand saved for TREE is movable."
  (map-leaves (lambda (leaf) (unless (movable? (float-leaf/node leaf)) (return-from movable-leaves? nil))) tree)
  t)

(defun node-leaf (node format)
  "A leaf for NODE, an operand of an operation in FORMAT. A literal that FORMAT holds exactly is converted now."
  (multiple-value-bind (expected certain) (float-format node)
    (let ((x (and (const-node? node) (const-node/value node))))
      (make-float-leaf :node node :expected expected :certain certain
                       :value (cond ((eq (literal-format x) format) x)
                                    ((and (typep x 'single-float) (eq format :double-float)) (float x 1d0))
                                    ((integerp x)
                                     (if (eq format :double-float)
                                         (and (<= (abs x) (expt 2 53)) (float x 1d0))
                                         (and (<= (abs x) (expt 2 24)) (float x 1.0)))))))))

(defun operand-tree (node format register)
  "The tree of NODE, an operand in the REGISTERth register of an operation in FORMAT."
  (let ((own (and (prim-node? node) (member (prim-node/name node) '(+ - * /))
                  (< (1+ register) (length *float-registers*))
                  (values (float-format node)))))
    (if (and own (or (eq own format) (eq format :double-float)))
        (operation-tree (prim-node/name node) (prim-node/args node) own register)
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
                      (cg node :value)
                      (setf (float-leaf/word leaf) *depth*)
                      (push-rax))))
                tree)))

(defun load-leaf (leaf)
  "RAX = the value of LEAF as an object."
  (let ((node (float-leaf/node leaf)) (word (float-leaf/word leaf)))
    (cond (word (emit `(mov :rax (@ (+ :rsp ,(* 8 (- *depth* word 1)))))))
          ((const-node? node) (cg-constant (const-node/value node)))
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
        (load-leaf leaf)
        (cond ((and (float-leaf/certain leaf) (eq expected :single-float)) (unpack-single register format))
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
computed divisor is tested first."
  (let ((format (float-op/format tree)) (name (float-op/name tree)) (right (float-op/right tree))
        (a (nth index *float-registers*)) (b (nth (1+ index) *float-registers*)))
    (compute-operand (float-op/left tree) format index slow)
    (compute-operand right format (1+ index) slow)
    (when (and (eq name '/) (float-op? right)) (check-finite b format slow))
    (emit (list (ecase name
                  (+ (if (eq format :double-float) 'addsd 'addss))
                  (- (if (eq format :double-float) 'subsd 'subss))
                  (* (if (eq format :double-float) 'mulsd 'mulss))
                  (/ (if (eq format :double-float) 'divsd 'divss)))
                a b))))

(defun call-two-arg (function)
  "RAX = the global FUNCTION of two arguments applied to RAX and RCX."
  (emit '(push :rax) '(push :rcx))
  (load-global-function function)
  (emit `(mov :ecx 4) `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
  (set-rsp *base* *depth*))

(defun recompute-tree (tree)
  "RAX = TREE's result, each operation done on objects by the unit's float routine or the generic function."
  (if (float-leaf? tree)
      (load-leaf tree)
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
        (emit `(:label ,done)))))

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
      (let ((tree (operation-tree name args format 0)) (depth *depth*) (*detours* '())
            (slow (new-label "FSLOW")) (done (new-label "FLOAT")))
        (save-leaves tree)
        (pa-begin)
        (compute-tree tree 0 slow)
        (check-finite :xmm0 format slow)
        (if (eq format :double-float)
            (emit-box-double)
            (emit '(movd :eax :xmm0) '(shl :rax 32) `(or :rax ,(djos-constants:widetag :single-float))))
        (pa-end)
        (drop-leaves depth)
        (emit `(jmp ,done))
        (mapc #'funcall (reverse *detours*))
        (emit `(:label ,slow))
        (pa-end)
        (recompute-tree tree)
        (drop-leaves depth)
        (setf *depth* depth)
        (when (and check (not certain)) (check-primary-result check))
        (emit `(:label ,done))
        (single ctx)
        t))))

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
