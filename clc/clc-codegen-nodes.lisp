;;; -*- mode: lisp; -*-
;;; CLC code generation: tail calls, special variables, exit points, node generation and functions.
;;; Part of the code generator begun in clc-codegen.lisp.

(in-package "DJOS-CLC")

;;; ------------------------------------------------------------------------------------------
;;; Code generation for nodes

;;; Tail calls (D46).  A call whose value the function returns as it is, with nothing of the frame
;;; left to undo (no unwind entry, no special binding, no dynamic stack region), replaces the frame:
;;; EMIT-TAIL-CALL.  *TAIL* is true while generating such a node; CG passes it on only to the
;;; subnodes in tail position of IF, SEQ, BIND (without specials) and local BLOCKs.  Every call that
;;; returns restores RSP from the frame (SET-RSP), never by popping its arguments, so a callee may
;;; return with RSP anywhere below its arguments: a tail call can take more arguments than its
;;; function did.

(defvar *tail* nil
  "True while generating a node in tail position of the function being compiled.")

(defvar *optimize*)
(defvar *guarded-fixnums* nil
  "Immutable lexical bindings known to pass FIXNUM? in the current IF arm.")

(defun check-bounds (check)
  "Inclusive target fixnum bounds guaranteed by CHECK on normal return."
  (case check
    (:fixnum '(-4611686018427387904 . 4611686018427387903))
    (:octet '(0 . 255))))

(defun within-check? (bounds check)
  "True only if every integer in BOUNDS satisfies CHECK."
  (let ((limit (check-bounds check)))
    (and bounds limit (<= (car limit) (car bounds) (cdr bounds) (cdr limit)))))

(defun arithmetic-bounds (op left right)
  "Bound the exact result, returning NIL if a bignum could be needed."
  (when (and left right)
    (let* ((a (car left)) (b (cdr left)) (c (car right)) (d (cdr right))
           (bounds (ecase op
                     (+ (cons (+ a c) (+ b d)))
                     (- (cons (- a d) (- b c)))
                     (* (let ((ac (* a c)) (ad (* a d)) (bc (* b c)) (bd (* b d)))
                          (cons (min ac ad bc bd) (max ac ad bc bd)))))))
      (and (within-check? bounds :fixnum) bounds))))

(defun integer-bounds (node &optional (depth 6))
  "Prove an inclusive fixnum interval for NODE's primary value. Never infer from global
function names. Bound the lookahead so nested arithmetic takes linear compilation time."
  (when (and *optimize* (not *restricted-code*) (plusp depth))
    (or (type-bounds (node/type node))
        (derived-bounds node depth))))

(defun type-bounds (type)
  "The inclusive interval of the inferred TYPE's values if all are fixnums, else NIL (D217)."
  (and (type-within? type +integer-class+)
       (let ((bounds (cons (value-type/low type) (value-type/high type))))
         (and (car bounds) (cdr bounds) (within-check? bounds :fixnum) bounds))))

(defun derived-bounds (node depth)
  "INTEGER-BOUNDS from the shape of NODE, looking DEPTH levels into it."
  (case (node/kind node)
    (:const (let ((n (const-node/value node)))
              (when (and (integerp n) (immediate-constant? n)) (cons n n))))
    (:ref (let ((var (ref-node/var node)))
            (or (var/bounds var) (and (member var *guarded-fixnums*) (check-bounds :fixnum)))))
    (:checked (check-bounds (checked-node/check node)))
    (:prim
     (let ((op (prim-node/name node)) (args (prim-node/args node)))
       (case op
         ((djos-system::%octet-ref djos-system::%mem-ref8) (check-bounds :octet))
         (djos-system::%mem-ref16 '(0 . 65535))
         (djos-system::%mem-ref32 '(0 . 4294967295))
         (char-code '(0 . 2147483647))
         ((+ - *) (arithmetic-bounds op (integer-bounds (first args) (1- depth))
                                        (integer-bounds (second args) (1- depth)))))))))

(defun cg-checked (value check ctx tail trusted?)
  "Keep a proven assertion transparent, including for tail calls, and so one that is TRUSTED?. Otherwise check even
an unused primary value, without replacing a plural result with a single one. An object made an unboxed double-float is
always tested, since its type decides how it is read."
  (when (and trusted? (not (eq ctx :double)))
    (return-from cg-checked (let ((*tail* tail)) (cg value ctx))))
  (when (eq ctx :double)
    (return-from cg-checked
      (if (member check '(nil :double-float))
          ;; making an unboxed double-float of an object checks it
          (let ((*tail* tail)) (cg value :double))
          (progn (cg-checked value check :value nil trusted?) (unbox-word t)))))
  (multiple-value-bind (format certain) (if (float-check check) (float-format value) (values nil nil))
    (cond ((or (not check) (within-check? (integer-bounds value) check) (and certain (eq format check)))
           (let ((*tail* tail)) (cg value ctx)))
          ;; an operation done in the format checked needs no check but on its slow path
          ((and format (eq format check) (prim-node? value) (member (prim-node/name value) '(+ - * /))
                (cg-float-operation (prim-node/name value) (prim-node/args value) ctx check)))
          (t (cg value (if (eq ctx :mv) :mv :value))
             (check-primary-result check)))))

(defun source-recorded? (node)
  "Does the frame data say where the code of NODE is, whose source is known (D196)?"
  (and (node/source node) (not *restricted-code*) (not (fn/raw *fn*))))

(defun cg-recording-source (node kind raw? emit &optional (index 0))
  "Call EMIT to generate NODE's code, between two labels if it is SOURCE-RECORDED?, as a record of KIND and INDEX."
  (if (source-recorded? node)
      (let ((start (new-label "SOURCE")) (end (new-label "SOURCEEND")))
        (emit `(:label ,start))
        (funcall emit)
        (emit `(:label ,end))
        (frame-record start end kind index (node/source node) raw?))
      (funcall emit)))

(defparameter *test-primitives*
  '(eq eql consp listp endp numberp characterp functionp < > <= >= = djos-system::fixnum? djos-system::other-pointer?
    djos-system::instance? djos-system::%fx< djos-system::%fx= djos-system::%structure-test)
  "Primitives whose emitters take a BRANCH for a context: they end in CG-CONDITION on every path.")

(defun cg-test (node ctx)
  "Emit NODE as the test CTX, a BRANCH. Comparisons go to its label without making a boolean first."
  (let ((*tail* nil) (sense (branch/sense ctx)))
    (flet ((value ()
             (cg-recording-source node 6 nil (lambda () (cg-node node :value nil)))
             (emit `(cmp :rax ,+nil+))
             (branch-on 'jne ctx))
           (recorded (emit &optional (index 0)) (cg-recording-source node 7 nil emit index)))
      (case (node/kind node)
        (:const (when (eq (and (const-node/value node) t) sense) (emit `(jmp ,(branch/label ctx)))))
        (:ref (let ((var (ref-node/var node)))
                (cond ((and (eq (var/owner var) *fn*) (not (var-boxed? var)) (not (var-raw? var)))
                       (emit `(cmp :qword ,(slot (var/slot var)) ,+nil+))
                       (branch-on 'jne ctx))
                      (t (value)))))
        (:if (recorded (lambda () (cg-if node ctx nil))))
        (:seq (recorded (lambda ()
                          (let next ((nodes (seq-node/nodes node)))
                            (cond ((rest nodes) (cg (first nodes) :effect) (next (rest nodes)))
                                  (t (cg (first nodes) ctx)))))))
        ;; the jump out would skip undoing a special binding
        (:bind (if (some #'var/special (bind-node/vars node))
                   (value)
                   (recorded (lambda ()
                               (cg-bind (bind-node/vars node) (bind-node/inits node) nil (bind-node/body node) ctx nil)))))
        (:prim (let ((name (prim-node/name node)) (args (prim-node/args node)))
                 (cond ((member name '(null not))
                        (recorded (lambda () (cg (first args) (make-branch (branch/label ctx) (not sense))))))
                       ((member name *test-primitives*)
                        (recorded (lambda () (cg-prim name args ctx)) (if sense 1 2)))
                       (t (value)))))
        (t (value))))))

(defun cg (node ctx)
  "Emit NODE for effects (:EFFECT), its primary value (:VALUE), all values (:MV), for :DOUBLE
an unboxed double-float (clc-floats.lisp), or as the test a BRANCH describes. Only :MV, and :DOUBLE in a function that returns one, can inherit
tail position; nested nodes must be explicitly selected to inherit it again."
  (when (branch? ctx) (return-from cg (cg-test node ctx)))
  (cg-run-exit node)
  (let ((tail (and *tail* (or (eq ctx :mv) (eq ctx :double)))) (*tail* nil))
    (cg-recording-source node (if (eq ctx :effect) 7 6) (eq ctx :double) (lambda () (cg-node node ctx tail)))))

(defun ltv-cell-offset (cell)
  "Return the payload displacement for CELL in the unit constants vector, rejecting an unassigned
LOAD-TIME-VALUE cell before emitting a load or store."
  (element-offset (or (ltv-cell/index cell) (error "A load-time-value cell without a constant slot"))))

(defun cg-node (node ctx tail)
  "Dispatch an analyzed IR node to its LAP emitter. CTX selects the required values; TAIL permits
frame replacement where no cleanup is pending. Restricted global calls use raw entry labels."
  (when (eq ctx :double) (return-from cg-node (cg-double node tail)))
  (ecase (node/kind node)
    (:const (unless (eq ctx :effect) (cg-constant (const-node/value node))) (single ctx))
    (:ltv-ref (emit `(mov :rax ,(slot 2))
                    `(mov :rax (@ (+ :rax ,(ltv-cell-offset (ltv-ref-node/cell node))))))
     (single ctx))
    (:ltv-init (cg (ltv-init-node/value node) :value)
     (emit `(mov :r8 ,(slot 2)))
     (let ((offset (ltv-cell-offset (ltv-init-node/cell node))))
       (barriered-store `(@ (+ :r8 ,offset)) :rax))
     (single ctx))
    (:ref (unless (eq ctx :effect) (load-var (ref-node/var node))) (single ctx))
    (:value-cell (load-var-cell (value-cell-node/var node)) (single ctx))
    (:checked (cg-checked (checked-node/value node) (checked-node/check node) ctx tail (checked-node/trusted node)))
    (:set
     (let ((var (set-node/var node)))
       (cg-checked (set-node/value node) (var/check var) (if (var-raw? var) :double :value) nil (var/trusted var))
       (store-var var)
       (when (and (var-raw? var) (not (eq ctx :effect))) (box-word))
       (single ctx)))
    (:gref (cg-gref (gref-node/name node)) (single ctx))
    (:gset (cg-gset (gset-node/name node) (gset-node/value node)) (single ctx))
    (:if (cg-if node ctx tail))
    (:seq (let ((nodes (seq-node/nodes node)))
            (cond ((eq ctx :effect) (cg-effects nodes))
                  (t (cg-effects (butlast nodes))
                     (let ((*tail* tail)) (cg (first (last nodes)) ctx))))))
    (:bind (cg-bind (bind-node/vars node) (bind-node/inits node) nil (bind-node/body node) ctx tail))
    (:mvbind (cg-bind (mvbind-node/vars node) nil (mvbind-node/form node) (mvbind-node/body node) ctx tail))
    (:closure (cg-closure (closure-node/fn node)) (single ctx))
    (:call (cg-call (call-node/callee node) (call-node/args node) tail))
    (:kcall (let ((raw? (result-raw? (kcall-node/fn node))))
              ;; what is left to do after the call takes one more frame, never a chain of them: a function with
              ;; an unboxed result leaves its own tail only to others like it
              (cg-known-call (kcall-node/fn node) (kcall-node/args node) (and tail (not raw?)))
              (when raw?
                (unless (eq ctx :effect) (box-word))
                (single ctx))))
    (:gcall (cond (*restricted-code*
                   (cg-prim (sys "%RAW-CALL")
                            (cons (const (gcall-node/name node)) (gcall-node/args node)) ctx))
                  ((cg-float-call (gcall-node/name node) (gcall-node/args node) ctx))
                  ;; the inference trusted the function's name (TRUSTED-DOUBLE?)
                  ((double-node? node)
                   (cg-gcall (gcall-node/name node) (gcall-node/args node))
                   (check-primary-result :double-float)
                   (single ctx))
                  (t (cg-gcall (gcall-node/name node) (gcall-node/args node) tail))))
    (:loop-head (cg-loop-head node ctx tail))
    (:gfun (cg-gfun (gfun-node/name node)) (single ctx))
    (:prim (if (and tail (eq (prim-node/name node) 'djos-system::%apply))
               (cg-apply (prim-node/args node) t)
               (cg-prim (prim-node/name node) (prim-node/args node) ctx)))
    (:block (cg-block node ctx tail))
    (:return (cg-return node))
    (:tagbody (cg-tagbody node) (single ctx))
    (:go (cg-go node))
    (:catch (cg-catch node ctx))
    (:throw (cg-throw node))
    (:uwp (cg-uwp node))
    (:mvcall (cg-mvcall node tail))
    (:mvprog1 (cg-mvprog1 node ctx))
    (:progv (cg-progv node ctx))))

(defun cg-if (node ctx tail)
  "Branch on the primary value of NODE's test, compiling both alternatives in CTX with the same
tail position."
  (let* ((test (if-node/test node)) (then (if-node/then node)) (else (if-node/else node))
         (operand (and *optimize* (not *restricted-code*) (prim-node? test)
                       (eq (prim-node/name test) 'djos-system::fixnum?)
                       (first (prim-node/args test))))
         (var (and operand (ref-node? operand) (ref-node/var operand)))
         (else-label (new-label "ELSE")) (end (new-label "ENDIF")))
    (flet ((exit (node)
             "Where the test CTX goes when its value is that of the literal NODE."
             (if (eq (and (const-node/value node) t) (branch/sense ctx)) (branch/label ctx) end)))
     (cond ((and (eq ctx :effect) (const-node? then))
           (cg test (make-branch end t))
           (cg else ctx))
          ;; OR and AND
          ((and (branch? ctx) (const-node? then))
           (cg test (make-branch (exit then) t))
           (cg else ctx))
          ((and (branch? ctx) (const-node? else) (null var))
           (cg test (make-branch (exit else) nil))
           (cg then ctx))
          (t
           (cg test (make-branch else-label nil))
           (let ((*tail* tail)
                 (*guarded-fixnums* (if (and var (not (var/assigned var)) (not (var/special var)))
                                        (cons var *guarded-fixnums*) *guarded-fixnums*)))
             (cg then ctx))
           (unless (and (eq ctx :effect) (const-node? else)) (emit `(jmp ,end)))
           (emit `(:label ,else-label))
           (let ((*tail* tail)) (cg else ctx)))))
    (emit `(:label ,end))))

(defun load-symbol (symbol)
  "Emit a load of SYMBOL's descriptor into RAX, not its value cell. NIL has a fixed descriptor."
  (if (null symbol) (emit `(mov :eax ,+nil+)) (cg-constant symbol)))

;;; Special variables (THREADS.md 4, D45): a symbol's binding in this thread is the TLS cell at R13 +
;;; its TLS index (the high 32 bits of its header, assigned when it is first bound); a cell holding
;;; the no-TLS-value marker, or no index, means the global value in the symbol's value cell.

(defun cg-gref (symbol)
  "Emit a special-variable read into RAX, using the current binding or global cell. Pass SYMBOL
to the unbound-variable handler if the selected cell contains the unbound marker."
  (let ((ok (new-label "BOUND")) (global (new-label "GLOBAL")) (value (new-label "GREF")))
    (cg-constant symbol :r9)
    (special-cell global)
    (emit '(mov :rax (@ (+ :r13 :r8))) `(jmp ,value)
          `(:label ,global)
          `(mov :rax (@ (+ :r9 ,(element-offset 0))))
          `(:label ,value)
          `(cmp :rax ,+unbound+) `(jne ,ok)
          '(mov :rax :r9)
          '(call :clc-unbound-variable)
          `(:label ,ok))))

(defun cg-gset (symbol value)
  "Compile VALUE once, store it through SYMBOL's current special binding or global cell, and
leave the assigned descriptor in RAX."
  (let ((global (new-label "GLOBAL")) (done (new-label "GSET")))
    (cg value :value)
    (cg-constant symbol :r9)
    (special-cell global)
    (emit `(mov (@ (+ :r13 :r8)) :rax) `(jmp ,done)
          `(:label ,global)
          '(mov :rcx :rax) '(mov :rax :r9)
          '(call :clc-special-set) '(mov :rax :rcx)
          `(:label ,done))))

(defun special-cell (global)
  "R8 = the offset in the thread's block of the cell of the symbol in R9, or go to GLOBAL if it is not bound in this thread."
  (emit `(mov :r8d (@ (+ :r9 ,(- 4 djos-constants:+other-lowtag+))))
        '(test :r8d :r8d) `(je ,global)
        `(cmp :qword (@ (+ :r13 :r8)) ,+no-tls+) `(je ,global)))

(defun bind-special (symbol value-slot)
  "Pushes a binding record (old TLS cell, symbol, link) for SYMBOL and gives it the value in
VALUE-SLOT in this thread."
  (let ((indexed (new-label "TLS")))
    (cg-constant symbol :rax)
    (emit `(mov :r8d (@ (+ :rax ,(- 4 djos-constants:+other-lowtag+))))
          '(test :r8d :r8d) `(jne ,indexed)
          '(call :clc-tls-index)
          `(:label ,indexed)
          `(push :qword ,(thread-operand +binding-offset+))
          '(push :rax)
          '(push :qword (@ (+ :r13 :r8)))
          ;; the record is whole before it is linked, and linked before the cell changes, so an
          ;; interrupt that unwinds from between them restores the old value
          `(mov ,(thread-operand +binding-offset+) :rsp)
          `(mov :r9 ,(slot value-slot))
          '(mov (@ (+ :r13 :r8)) :r9)))
  (incf *depth* 3))

(defun unbind-special ()
  "Pops a binding record, restoring the old TLS cell; RAX and RCX are preserved. The record stays linked and on the stack
until the cell is restored, so an interrupt that unwinds from here restores it again."
  (emit '(mov :r9 (@ (+ :rsp 8)))
        `(mov :r10d (@ (+ :r9 ,(- 4 djos-constants:+other-lowtag+))))
        '(mov :r8 (@ :rsp))
        '(mov (@ (+ :r13 :r10)) :r8)
        '(mov :r8 (@ (+ :rsp 16)))
        `(mov ,(thread-operand +binding-offset+) :r8)
        '(add :rsp 24))
  (decf *depth* 3))

(defvar *frame-records* nil
  "Debug ranges in the current unit, in reverse emission order.")

(defun frame-record (start end kind index name &optional raw?)
  "Record a descriptor location valid in [START,END). KIND is 0 for the
frame, 1 for a positional argument, 2/3 for a slot and 4/5 for a capture
(odd means boxed for slots and captures). KIND 6 is an expression whose value is in
RAX at END, 7 one evaluated for effect; NAME, a string, is its source (D196). INDEX 1 or 2 makes
kind 7 a test that falls through to END, and jumps elsewhere if it is true or, 2, false (D234).
RAW? marks an unboxed double-float in place of the descriptor (D217)."
  (push (list start end
              (+ kind (if (minusp index) (+ (* 8 (- -1 index)) djos-constants:+caller-word-location+) (* 8 index))
                 (if raw? djos-constants:+raw-double-location+ 0))
              (if name (string name) ""))
        *frame-records*))

(defun frame-data (entry)
  "Append a relocatable scope table to the text, after all executable code.
The last two dwords locate it without relying on a function's global name."
  (when *frame-records*
    (let ((table (new-label "FRAMES")))
      (append `((:label ,table))
              (mapcan (lambda (record)
                        (destructuring-bind (start end location name) record
                          (let ((codes (map 'list #'char-code name)))
                            `((:data :dword (:diff ,start ,entry) (:diff ,end ,entry)
                                     ,location ,(length codes) ,@codes)))))
                      (reverse *frame-records*))
              `((:data :dword (:diff ,table ,entry) #x31474244)))))) ; DBG1

(defun frame-variable? (var)
  "Exclude compiler temporaries and dynamic bindings from lexical frame data."
  (let ((name (var/name var)))
    (and name (symbolp name) (symbol-package name) (not (var/special var)))))

(defun frame-variable (start end var kind index)
  "Record a lexical binding and whether its value lives in a shared cell."
  (when (frame-variable? var)
    (frame-record start end (if (var-boxed? var) (1+ kind) kind) index (var/name var) (var-raw? var))))

(defun argument-position (index)
  "The slot number, below zero, of argument INDEX of the current function, whose arity is fixed."
  (- index (fn/nreq *fn*) 2))

(defun argument-slot (var init)
  "If VAR, bound to INIT, can stay where the caller pushed it, its slot number, below zero; else NIL. It must keep the
value it was called with, which restarting the frame needs (:CLC-FRAME-RESTART)."
  (when (and init (prim-node? init) (eq (prim-node/name init) 'djos-system::%arg) (fixed-arity? *fn*)
             (not (var/special var)) (not (var/assigned var)) (not (var/shared var)))
    (let ((index (const-node/value (first (prim-node/args init)))))
      (and (eq (and (var-raw? var) t) (and (parameter-raw? *fn* index) t))
           (argument-position index)))))

(defun cg-bind (vars inits mv-form body ctx tail)
  "Stage parallel INITS or the values of MV-FORM in frame slots, padding missing values with NIL.
Install lexical slots, shared boxes and special bindings before BODY. Only specials require
unbinding afterward and therefore prevent BODY from inheriting TAIL."
  (let* ((first-slot *next-slot*) (arguments inits)
         (temps (mapcar (lambda (v)
                         "Reserve one temporary per binding, even when the variable is special."
                         (or (argument-slot v (pop arguments)) (new-slot))) vars)))
    (if mv-form
        (let ((multi (new-label "MVB")) (done (new-label "MVBDONE")))
          (cg mv-form :mv)
          (emit '(cmp :rcx 2) `(jne ,multi))
          (do ((rest temps (cdr rest)) (k 0 (1+ k)))
              ((endp rest))
            (if (zerop k)
                (emit `(mov ,(slot (car rest)) :rax))
                (emit `(mov :qword ,(slot (car rest)) ,+nil+))))
          (emit `(jmp ,done) `(:label ,multi))
          (do ((rest temps (cdr rest)) (k 0 (1+ k)))
              ((endp rest))
            (let ((skip (new-label "MVBSKIP")))
              (emit `(mov :r8d ,+nil+)
                    `(cmp :rcx ,(fixnum-value k)) `(jle ,skip)
                    `(mov :r8 ,(buffer-operand k))
                    `(:label ,skip)
                    `(mov ,(slot (car rest)) :r8))))
          (emit `(:label ,done))
          (mapc (lambda (var temp)
                  (when (or (and (var/check var) (not (var/trusted var))) (var-raw? var))
                    (emit `(mov :rax ,(slot temp)))
                    (when (and (var/check var) (not (var/trusted var))) (check-primary-result (var/check var)))
                    (when (var-raw? var)
                      (unbox-word nil)
                      (emit `(mov ,(slot temp) :rax)))))
                vars temps))
        (mapc (lambda (var init temp)
                "Save INIT's primary result in TEMP before any of the parallel bindings takes effect."
                ;; a value cell given to a lifted function is not itself the value
                (let ((check (and (not (eq (var/shared var) :given)) (var/check var))))
                  (cond ((not (minusp temp))
                         (cg-checked init check (if (var-raw? var) :double :value) nil (var/trusted var))
                         (emit `(mov ,(slot temp) :rax)))
                        ;; an argument that stays where the caller put it
                        ((and check (not (var/trusted var)) (not (var-raw? var)))
                         (cg-checked init check :value nil nil)))))
              vars inits temps))
    (let ((specials 0) (remaining inits))
      (mapc (lambda (var temp)
              "Install VAR from TEMP, sharing the slot directly when no box or TLS binding is needed."
              (let ((init (pop remaining)))
                (setf (var/bounds var)
                      (or (check-bounds (var/check var))
                          (and init (not (var/special var)) (not (var/assigned var)) (integer-bounds init))))
                (note-float-binding var init))
              (cond ((var/special var)
                     (bind-special (var/name var) temp)
                     (incf specials))
                    ((and (var-boxed? var) (not (eq (var/shared var) :given)))
                     (emit `(mov :rax ,(slot temp)) `(mov :ecx ,+nil+))
                     (if (var/storage var) (emit-frame-cell (var/storage var)) (emit-cons))
                     (emit `(mov ,(slot temp) :rax))
                     (setf (var/slot var) temp))
                    (t (setf (var/slot var) temp))))
            vars temps)
      (let* ((*tail* (and tail (zerop specials)))
             (debug (and (not *restricted-code*) (not (fn/raw *fn*))
                         (some #'frame-variable? vars)))
             (start (and debug (new-label "SCOPE")))
             (end (and debug (new-label "END"))))
        (when debug
          (emit `(:label ,start))
          (mapc (lambda (v k) (frame-variable start end v 2 k)) vars temps))
        (cg body ctx)
        (when debug (emit `(:label ,end))))
      (dotimes (k specials) (unbind-special)))
    (setf *next-slot* first-slot)))

(defun cg-closure (fn)
  "Queue FN for compilation and emit construction of its closure in RAX, in the frame if it is :DYNAMIC. Store the entry
address, unit constants and captures in free-list order, sharing cells for boxed variables."
  (when (fn/raw fn) (error "A raw function cannot be a closure: ~S" (fn/name fn)))
  (push fn *pending-fns*)
  (let* ((free (fn/free fn)) (length (fixnum-value (+ 2 (length free)))) (heap? (not (fn/storage fn))))
    ;; the frame does not move, and its words are roots one by one: no section
    (cond (heap? (pa-begin)
                 (emit `(mov :eax ,length)
                       '(call :generic-vector-alloc)
                       '(mov :r9 :rax)))
          (t (load-storage-address (fn/storage fn) :r9)
             (emit `(add :r9 ,djos-constants:+other-lowtag+)
                   `(mov :qword (@ (+ :r9 ,(- 8 djos-constants:+other-lowtag+))) ,length))))
    (emit `(mov :qword (@ (+ :r9 ,(- djos-constants:+other-lowtag+))) ,+closure-widetag+)
          `(lea :rcx (@ ,(fn-entry-label fn)))
          `(mov (@ (+ :r9 ,(element-offset 0))) :rcx)
          `(mov :rcx ,(slot 2))
          `(mov (@ (+ :r9 ,(element-offset 1))) :rcx))
    (do ((rest free (cdr rest)) (k 2 (1+ k)))
        ((endp rest))
      (load-var-cell (car rest))
      (emit `(mov (@ (+ :r9 ,(element-offset k))) :rax)))
    (emit `(lea :rax (@ (+ :r9 ,(- djos-constants:+fun-lowtag+ djos-constants:+other-lowtag+)))))
    (when heap? (pa-end))))

(defun check-function-in-rax ()
  "Emit a function lowtag test on RAX. Send other designators to the runtime for coercion before
an indirect call, leaving the callable descriptor in RAX."
  (let ((ok (new-label "FUNOK")))
    (emit `(lea :r8d (@ (+ :rax ,(- djos-constants:+fun-lowtag+)))) `(test :r8b ,djos-constants:+lowtag-mask+) `(je ,ok)
          '(call :clc-coerce-function)
          `(:label ,ok))))

(defun push-arguments (args)
  "Compile ARGS left to right, pushing each primary value and tracking the resulting stack depth."
  (dolist (a args) (cg-push a)))

(defun immediate-word (x)
  "The descriptor of the literal X as a signed integer if an instruction can hold it, sign-extended from 32 bits; else NIL."
  (let ((word (cond ((null x) +nil+)
                    ((eq x t) +t+)
                    ((characterp x) (+ (ash (char-code x) 8) (djos-constants:widetag :character)))
                    ((and (integerp x) (immediate-constant? x)) (fixnum-value x)))))
    (and word (<= (- (expt 2 31)) word (1- (expt 2 31))) word)))

(defun cg-push (node)
  "Push the primary value of NODE, a word at the current depth."
  (let ((word (and (const-node? node) (immediate-word (const-node/value node))))
        (var (and (ref-node? node) (ref-node/var node))))
    (cond
      ;; LAP makes a byte of a constant from 128 to 255, which would be sign-extended
      ((and word (not (<= 128 word 255))) (emit `(push ,word)) (incf *depth*))
      ((and var (eq (var/owner var) *fn*) (not (var-boxed? var)) (not (var-raw? var)))
       (emit `(push :qword ,(slot (var/slot var)))) (incf *depth*))
      (t (cg node :value) (push-rax)))))

(defun emit-tail-call (n &optional label)
  "Jumps to the function in RAX (at LABEL, if given) with the N arguments at RSP (the first one deepest) in place of this
frame.  The arguments move to end where this function's own arguments end (slot 1 has their count),
under the return address, and RBP becomes the caller's again; the callee may take more arguments
than this function did, since every caller restores RSP from its own frame."
  (when (and (fixed-arity? *fn*) (= n (fn/nreq *fn*)))
    ;; they take the places of this function's own
    (dotimes (i n)
      (emit `(mov :r11 (@ (+ :rsp ,(* 8 (- n 1 i)))))
            `(mov ,(slot (argument-position i)) :r11)))
    (emit '(mov :rsp :rbp) '(pop :rbp) `(mov :ecx ,(fixnum-value n))
          `(jmp ,(or label `(@ (+ :rax ,(fun-element-offset 0))))))
    (return-from emit-tail-call nil))
  (emit '(mov :r8 (@ (+ :rbp 8)))                    ; the return address
        '(mov :r9 (@ :rbp))                          ; the caller's RBP
        `(mov :r10 ,(slot 1))
        '(lea :r10 (@ (+ :rbp (* :r10 4) 16))))      ; the end of this function's arguments
  ;; the destination is above the source: copying from the first (highest) argument down is safe
  (dotimes (i n)
    (emit `(mov :r11 (@ (+ :rsp ,(* 8 (- n 1 i)))))
          `(mov (@ (+ :r10 ,(* -8 (1+ i)))) :r11)))
  (emit `(lea :rsp (@ (+ :r10 ,(* -8 (1+ n)))))
        '(mov (@ :rsp) :r8)
        '(mov :rbp :r9)
        `(mov :ecx ,(fixnum-value n))
        `(jmp ,(or label `(@ (+ :rax ,(fun-element-offset 0)))))))

(defun emit-tail-call-counted ()
  "EMIT-TAIL-CALL for a count known at run time: RCX = the count (a fixnum), the arguments at RSP."
  (let ((loop (new-label "TAILCOPY")) (done (new-label "TAILJUMP")))
    (emit '(mov :r8 (@ (+ :rbp 8)))
          '(mov :r9 (@ :rbp))
          `(mov :r10 ,(slot 1))
          '(lea :r10 (@ (+ :rbp (* :r10 4) 16)))
          '(lea :rdi (@ (+ :rsp (* :rcx 4) -8)))     ; the first argument
          '(lea :rsi (@ (+ :r10 -8)))                ; where it goes
          '(mov :rdx :rcx)
          `(:label ,loop)
          '(test :rdx :rdx) `(je ,done)
          '(mov :r11 (@ :rdi)) '(mov (@ :rsi) :r11)
          '(sub :rdi 8) '(sub :rsi 8) '(sub :rdx 2)
          `(jmp ,loop)
          `(:label ,done)
          '(mov :rsp :rsi)
          '(mov (@ :rsp) :r8)
          '(mov :rbp :r9)
          `(jmp (@ (+ :rax ,(fun-element-offset 0)))))))

(defun finish-call (n tail base depth &optional label)
  "Call the function in RAX (at LABEL, if given) with the N arguments at RSP: a jump if TAIL, else its primary value goes
to RAX and RSP back to (BASE . DEPTH), in one instruction (D46)."
  (cond (tail (emit-tail-call n label))
        (t (emit `(mov :ecx ,(fixnum-value n)) `(call ,(or label `(@ (+ :rax ,(fun-element-offset 0))))) '(mov :rax :rdx))
           (set-rsp base depth)))
  (setf *depth* depth))

(defun finish-counted-call (tail base depth)
  "FINISH-CALL for as many arguments as the tagged count in RCX says."
  (cond (tail (emit-tail-call-counted))
        (t (emit `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
           (set-rsp base depth)))
  (setf *depth* depth))

(defun cg-call (fnode args tail)
  "Evaluate FNODE before ARGS and check its saved designator after pushing the arguments. Emit
a tail jump or an indirect call that moves the primary result to RAX and restores the stack."
  (let ((n (length args)) (base *base*) (depth *depth*))
    (cond ((and (direct? fnode) (lasting? fnode))
           (push-arguments args)
           (load-direct fnode :rax))
          (t (cg-push fnode)
             (push-arguments args)
             (emit `(mov :rax (@ (+ :rsp ,(* 8 n)))))))
    (check-function-in-rax)
    (finish-call n tail base depth)))

(defvar *self-call-label* nil
  "The label at the current function's entry that a tail call of itself jumps to, once there is one.")
(defvar *loop-head-label* nil
  "The label of the current function's :LOOP-HEAD, where a tail call of itself inside it jumps to, or NIL.")

(defun cg-loop-head (node ctx tail)
  "Emit the body of the :LOOP-HEAD NODE behind the label its turns come back to. Each tests the stack limit, as at a
function's entry: a thread also learns by it that the heap is low."
  (setf *loop-head-label* (new-label "LOOP"))
  (emit `(:label ,*loop-head-label*)
        `(cmp :rsp ,(thread-operand (djos-constants:thread-offset :stack-limit)))
        '(jb :clc-stack-exhausted))
  (let ((*tail* tail)) (cg (loop-head-node/body node) ctx)))

(defun cg-self-tail-call (args)
  "Call the current function, which takes exactly ARGS, again in its own frame. A parameter lifting
gave it that is passed on is in its place already. The jump goes to the :LOOP-HEAD or the entry, before the stack check;
nothing is pending in tail position that needs a new frame."
  (let ((depth *depth*) (n (length args)) (stores '()) (index -1))
    (dolist (arg args)
      (incf index)
      (let ((var (cond ((ref-node? arg) (ref-node/var arg)) ((value-cell-node? arg) (value-cell-node/var arg)))))
        (unless (and var (eq (var/owner var) *fn*) (eql (var/parameter var) index))
          (cg arg (if (parameter-raw? *fn* index) :double :value))
          (push-rax)
          (push `(mov (@ (+ :rbp ,(+ 8 (* 8 (- n index))))) :rax) stores))))
    (dolist (store stores) (pop-reg :rax) (emit store))
    (set-rsp nil 0)
    (if *loop-head-label*
        (emit `(jmp ,*loop-head-label*))
        ;; the count, for the arity check after the stack check
        (emit `(mov :ecx ,(fixnum-value n))
              `(jmp ,(or *self-call-label* (setf *self-call-label* (new-label "SELF"))))))
    (setf *depth* depth)))

(defun cg-known-call (fn args &optional tail)
  "Call FN of this unit by its label. It closes over nothing, so all it needs from a closure is the
unit's constants, and the current function's own closure serves."
  (when (and tail (eq fn *fn*) (fixed-arity? fn))
    (return-from cg-known-call (cg-self-tail-call args)))
  (push fn *pending-fns*)
  (let ((n (length args)) (base *base*) (depth *depth*) (label (fn-entry-label fn)) (index -1))
    (dolist (arg args)
      (cond ((parameter-raw? fn (incf index)) (cg arg :double) (push-rax))
            (t (cg-push arg))))
    (emit `(mov :rax ,(slot 0)))
    (finish-call n tail base depth label)))

(defun load-global-function (symbol)
  "Load SYMBOL's function cell into RAX and check its function lowtag. On failure, report the
original symbol to the undefined-function handler."
  (let ((ok (new-label "FDEF")))
    (cg-constant symbol :r8)
    (emit `(mov :rax (@ (+ :r8 ,(element-offset 1))))
          `(lea :ecx (@ (+ :rax ,(- djos-constants:+fun-lowtag+)))) `(test :cl ,djos-constants:+lowtag-mask+) `(je ,ok)
          '(mov :rax :r8)
          '(call :clc-unit-undefined-function)
          `(:label ,ok))))

(defun cg-gcall (symbol args &optional tail)
  "Compile a named call, looking up SYMBOL's current definition after evaluating ARGS. Replace
the frame for a tail call; otherwise restore RSP from the caller's saved stack position."
  (let ((n (length args)) (base *base*) (depth *depth*))
    (push-arguments args)
    (load-global-function symbol)
    (finish-call n tail base depth)))

(defun cg-gfun (symbol)
  "Emit a global FUNCTION reference, returning the checked definition of SYMBOL in RAX without calling it."
  (load-global-function symbol))

(defstruct (exit-point (:conc-name exit-point/)
                       (:predicate exit-point?) (:constructor make-exit-point (label ctx)) (:copier nil))
  "Where a BLOCK or TAGBODY being generated is left to: LABEL (a block's end or resume point; unused
for a tagbody, whose tags have their own), the stack position (BASE . DEPTH) and the number of
unwind entries pushed there, and the value context CTX of the block."
  (label nil :read-only t) (ctx nil :read-only t) (base *base* :read-only t)
  (depth *depth* :read-only t) (entries (length *unwind-entries*) :read-only t))

(defun note-exit-point (thing label ctx)
  "Records the current stack position as THING's (a blk's or tb's) exit point."
  (setf (exit-scope/exit thing) (make-exit-point label ctx)))

(defun store-exit-identity (var)
  "VAR, the identity variable of the exit just pushed, gets a slot holding the entry's address."
  (emit '(mov :rax :rsp))
  (setf (var/slot var) (new-slot))
  (store-var var))

(defun cg-block (node ctx tail)
  "Record a BLOCK's exit location and value context for RETURN-FROM. A nonlocal target requires
an unwind entry and resume label; only a purely local block can pass TAIL through to its body."
  (let ((blk (block-node/blk node)) (body (block-node/body node)))
    (if (blk/nonlocal blk)
        (let ((resume (new-label "BLOCK")))
          (push-unwind-entry :lexical resume)
          (when (blk/idvar blk) (store-exit-identity (blk/idvar blk)))
          (note-exit-point blk resume ctx)
          (cg body ctx)
          (emit `(:label ,resume))
          (pop-unwind-entry))
        (let ((exit (new-label "BLOCKEND")))
          (note-exit-point blk exit ctx)
          (let ((*tail* tail)) (cg body ctx))
          (emit `(:label ,exit))))))

(defun cg-return (node)
  "Compile RETURN-FROM in the destination block's value context. Restore the stack and jump for
a local exit, or pass the saved target identity in R8 and the result values to the unwinder."
  (let* ((id (return-node/id node)) (value (return-node/value node))
         (exit (blk/exit (return-node/blk node)))
         (ctx (or (exit-point/ctx exit) :mv)))
      (if (null id)
          (progn (cg value ctx)
                 (local-exit (exit-point/base exit) (exit-point/depth exit) (exit-point/entries exit))
                 (emit `(jmp ,(exit-point/label exit))))
          (progn (cg id :value)
                 (push-rax)
                 (cg value (if (eq ctx :mv) :mv :value))
                 (single (if (eq ctx :mv) nil :mv))
                 (pop-reg :r8)
                 (emit '(jmp :clc-unwind))))))

(defun cg-tagbody (node)
  "Assign labels to TAGBODY tags and emit its statements, returning NIL on fall-through. For
nonlocal GO, install a resume point that dispatches on the tag index returned in RAX."
  (let ((tb (tagbody-node/tb node)) (items (tagbody-node/items node)))
    (dolist (tag (tb/tags tb)) (setf (tag/label tag) (new-label "TAG")))
    (if (tb/nonlocal tb)
        (let ((resume (new-label "TBRESUME")) (start (new-label "TBSTART")))
          (push-unwind-entry :lexical resume)
          (when (tb/idvar tb) (store-exit-identity (tb/idvar tb)))
          (note-exit-point tb nil nil)
          (emit `(jmp ,start) `(:label ,resume))
          (dolist (tag (tb/tags tb))
            (emit `(cmp :rax ,(fixnum-value (tag/index tag))) `(je ,(tag/label tag))))
          (emit `(:label ,start))
          (cg-tagbody-items items)
          (pop-unwind-entry))
        (progn (note-exit-point tb nil nil)
               (cg-tagbody-items items)))
    (emit `(mov :eax ,+nil+))))

(defun cg-tagbody-items (items)
  "Emit the labels already assigned to tags in ITEMS and evaluate intervening forms for effects."
  (let ((statements '()))
    (flet ((end-statements () (cg-effects (nreverse statements)) (setf statements '())))
      (let next ((items items))
        (when items
          (let* ((item (first items)) (body (and (tag? item) (not (tb/nonlocal (tag/tb item))) (run-loop-body item (rest items)))))
            (cond ((tag? item) (end-statements) (emit `(:label ,(tag/label item))) (cg-run-entry item))
                  (t (push item statements)))
            (when body (cg-loop item body))
            (next (nthcdr (length body) (rest items))))))
      (end-statements))))

(defun cg-go (node)
  "Emit GO as a local stack adjustment and branch, or unwind to the target TAGBODY with the
tag index as a single value so intervening cleanups can save and restore it."
  (let ((tag (go-node/tag node)) (id (go-node/id node)))
    (let ((exit (tb/exit (tag/tb tag))))
      (if (null id)
          (progn (local-exit (exit-point/base exit) (exit-point/depth exit) (exit-point/entries exit))
                 (emit `(jmp ,(tag/label tag))))
          (progn (cg id :value)
                 (emit '(mov :r8 :rax)
                       `(mov :eax ,(fixnum-value (tag/index tag)))
                       ;; one value (the tag index): an UNWIND-PROTECT on the way saves RAX/RCX
                       '(mov :ecx 2)
                       '(jmp :clc-unwind)))))))

(defun cg-catch (node ctx)
  "Evaluate the catch tag and link an unwind entry around the body. Normal completion and a
matching THROW share the entry removal code, preserving results unless only effects are wanted."
  (let ((tag (catch-node/tag node)) (body (catch-node/body node)))
    (let ((resume (new-label "CATCH")) (ctx (if (eq ctx :effect) :effect :mv)))
      (cg tag :value)
      (push-unwind-entry :catch resume t)
      (cg body ctx)
      (emit `(:label ,resume))
      (pop-unwind-entry))))

(defun cg-throw (node)
  "Save the tag while compiling the result in multiple-value context, then jump to the runtime
catch search with the tag in R8 and all result values available."
  (let ((tag (throw-node/tag node)) (value (throw-node/value node)))
    (cg tag :value)
    (push-rax)
    (cg value :mv)
    (pop-reg :r8)
    (emit '(jmp :clc-throw))))

(defun cg-preserving-values (node)
  "Compile NODE for effect, keeping the values in RAX/RCX and the values buffer."
  (with-dynamic-base
    (save-values)
    (with-dynamic-base (cg node :effect))
    (restore-values)))

(defun cg-uwp (node)
  "Compile UNWIND-PROTECT with separate normal and unwinding cleanup paths. Both save all values
across the cleanup; the latter also saves the ultimate target in order to resume unwinding."
  (let ((protected (uwp-node/protected node)) (cleanup (uwp-node/cleanup node)))
    (let ((unwinding (new-label "UNWINDING")) (done (new-label "UWPDONE")))
      (push-unwind-entry :protect unwinding)
      (cg protected :mv)
      ;; Once the entry is unlinked no second exit may bypass its cleanup.
      (emit (mask-interrupts))
      (pop-unwind-entry)
      (cg-preserving-values cleanup)
      (emit-list (unmask-and-yield done))
      (emit `(jmp ,done))
      ;; reached from CLC-UNWIND with RSP at the entry, R8 = the target, the values in RAX/RCX
      (emit `(:label ,unwinding) `(add :rsp ,djos-constants:+unwind-bytes+) '(push :r8))
      (cg-preserving-values cleanup)
      (emit '(pop :r8) '(jmp :clc-unwind))
      (emit `(:label ,done)))))

(defun cg-mvcall (node tail)
  "Compile MULTIPLE-VALUE-CALL, accumulating each argument form's values and a tagged total count.
Save a new stack base before each form since earlier result counts are known only at run time."
  (let ((fnode (mvcall-node/callee node)) (args (mvcall-node/args node)))
    (let ((count (new-slot)) (outer-base *base*) (outer-depth *depth*))
      (cg fnode :value)
      (push-rax)
      (emit `(mov :qword ,(slot count) 0))
      (let ((b (new-slot)))
        (dolist (arg args)
          (save-dynamic-base b)
          (let ((*base* b) (*depth* 0))
            (cg arg :mv))
          (push-values-dynamically)
          (emit `(add ,(slot count) :rcx))))
      (emit `(mov :r8 ,(slot count))
            '(mov :rax (@ (+ :rsp (* :r8 4)))))
      (check-function-in-rax)
      (emit `(mov :rcx ,(slot count)))
      (finish-counted-call tail outer-base outer-depth))))

(defun cg-mvprog1 (node ctx)
  "Preserve the first form's result across the remaining effects. Save the dynamic values and
count for :MV, or just push the primary descriptor in other contexts."
  (let ((first (mvprog1-node/form node)) (rest (mvprog1-node/body node)))
    (case ctx
      (:mv (cg first :mv)
       (cg-preserving-values rest))
      (t (cg first :value)
       (push-rax)
       (cg rest :effect)
       (pop-reg :rax)))))

(defun cg-progv (node ctx)
  "Emit dynamic bindings from PROGV's symbol and value lists, using the unbound marker for missing
values. Compile the body relative to the resulting RSP, then restore the old chain and stack."
  (let ((symbols (progv-node/symbols node)) (values (progv-node/vals node)) (body (progv-node/body node)))
    (let ((saved (new-slot)) (loop (new-label "PROGV")) (done (new-label "PROGVDONE"))
          (save (new-label "PROGVSAVE")) (restore (new-label "PROGVRESTORE"))
          (unbound (new-label "PROGVUNBOUND")) (set (new-label "PROGVSET"))
          (outer-base *base*) (outer-depth *depth*))
      (cg symbols :value)
      (push-rax)
      (cg values :value)
      (emit '(mov :r10 :rax))
      (pop-reg :r9)
      ;; Like the dynamic stack base, a nonzero binding link must move with the frame.
      (emit `(mov :r8 ,(thread-operand +binding-offset+))
            '(test :r8 :r8)
            `(je ,save)
            '(sub :r8 :rbp)
            `(:label ,save)
            `(mov ,(slot saved) :r8)
            `(:label ,loop)
            `(cmp :r9 ,+nil+) `(je ,done)
            '(mov :rax (@ (+ :r9 -7)))
            `(mov :r8 ,(thread-operand +binding-offset+)) '(push :r8)
            '(push :rax)
            '(call :clc-tls-index)
            '(mov :r11 (@ (+ :r13 :r8))) '(push :r11)
            (mask-interrupts)
            `(mov ,(thread-operand +binding-offset+) :rsp)
            `(cmp :r10 ,+nil+) `(je ,unbound)
            '(mov :r11 (@ (+ :r10 -7)))
            '(mov :r10 (@ (+ :r10 1)))
            `(jmp ,set)
            `(:label ,unbound)
            `(mov :r11 ,+unbound+)
            `(:label ,set)
            '(mov (@ (+ :r13 :r8)) :r11)
            (unmask-interrupts))
      (emit '(mov :r9 (@ (+ :r9 1)))
            `(jmp ,loop)
            `(:label ,done))
      (with-dynamic-base (cg body ctx))
      (emit `(mov :r8 ,(slot saved))
            '(test :r8 :r8)
            `(je ,restore)
            '(add :r8 :rbp)
            `(:label ,restore)
            (mask-interrupts)
            '(call :clc-unbind-to)
            (unmask-interrupts))
      (set-rsp outer-base outer-depth)
      (setf *base* outer-base *depth* outer-depth))))

;;; ------------------------------------------------------------------------------------------
;;; Functions

(defun cg-function (fn &optional (*restricted-code* nil))
  "Return complete LAP for analyzed FN, resolving stack adjustments after the body has allocated
its slots. Raw functions export their labels and need no constants vector. Restricted code also
omits stack and arity checks and relies on the caller to exclude preemption and collection."
  (let* ((*fn* fn) (*self-call-label* nil) (*loop-head-label* nil) (*code* '()) (*depth* 0) (*base* nil) (*unwind-entries* '())
         (body-start (new-label "BODY"))
         (end (unless (or *restricted-code* (fn/raw fn)) (new-label "FEND")))
         (*nslots* (if end 4 3)) (*next-slot* *nslots*))
    (reserve-frame-storage fn)
    (when end
      ;; A kind-0 record with index 4 covers the prologue, so the table tells where a function starts.
      (frame-record (fn-entry-label fn) body-start 0 4 nil)
      ;; A kind-0 record with index 3 advertises the saved entry mask in slot 3.
      (frame-record body-start end 0 3 nil)
      (multiple-value-bind (required optional) (parse-lambda-list (fn/lambda-list fn))
        (let ((index -1))
          (dolist (name (append required (mapcar #'first optional)))
            (incf index)
            (when (symbol-package name) (frame-record body-start end 1 index name (parameter-raw? fn index))))))
      (let ((index 1))
        (dolist (v (fn/free fn)) (frame-variable body-start end v 4 (incf index)))))
    (let ((*tail* t)) (cg (fn/body fn) (if (result-raw? fn) :double :mv)))
    (emit '(mov :rdx :rax) '(mov :rsp :rbp) '(pop :rbp) '(ret))
    (when end (emit `(:label ,end)))
    (let* ((nslots *nslots*)
           (body (%resolve-pseudo *code* nslots))
           (body (if (and end *optimize* *register-allocation*) (allocate-registers body) body))
           (label (fn-entry-label fn))
           (nreq (fn/nreq fn)) (nopt (fn/nopt fn)))
      `((:align 16)
        ,@(when (fn/raw fn) `((:global ,label)))
        (:label ,label)
        (push :rbp)
        (mov :rbp :rsp)
        (sub :rsp ,(* 8 nslots))
        (mov ,(slot 0) :rax)
        (mov ,(slot 1) :rcx)
        ,@(when end
            `((mov :r8d ,(thread-operand +interrupt-mask-offset+))
              (mov ,(slot 3) :r8)))
        ,@(let ((stores '()))
            (do ((k (if end 4 2) (1+ k))) ((>= k nslots) (nreverse stores))
              (push `(mov :qword ,(slot k) 0) stores)))
        ,@(unless (fn/raw fn)
            `((mov :r8 (@ (+ :rax ,(fun-element-offset 1))))
              (mov ,(slot 2) :r8)))
        ;; D115: entered below the thread's stack limit, with the frame's slots valid: signals
        ;; CONTROL-STACK-EXHAUSTED (OS.md 4.6)
        ,@(when *self-call-label* `((:label ,*self-call-label*)))
        ,@(unless *restricted-code*
            `((cmp :rsp ,(thread-operand (djos-constants:thread-offset :stack-limit)))
              (jb :clc-stack-exhausted)
              ,@(if (fixed-arity? fn)
                    `((cmp :rcx ,(fixnum-value nreq)) (jne :clc-arity-error))
                    `(,@(when (plusp nreq) `((cmp :rcx ,(fixnum-value nreq)) (jl :clc-arity-error)))
                      ,@(unless (fn/rest? fn) `((cmp :rcx ,(fixnum-value (+ nreq nopt))) (jg :clc-arity-error)))))))
        ,@(when end `((:label ,body-start)))
        . ,body))))
