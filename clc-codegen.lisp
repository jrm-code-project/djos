;;; -*- mode: lisp; -*-
;;; CLC code generation: IR (clc-ir.lisp, after clc-analyze.lisp) -> LAP.  Its own annotations live
;;; in the binding objects' code-generation fields: frame slots, labels and EXIT-POINTs.
;;;
;;; Every value lives in RAX or on the stack: expressions leave their value in RAX (and, in a
;;; multiple-value context, the value count as a fixnum in RCX, with all the values in the values
;;; buffer when the count is not 1).  Temporaries are pushed; *DEPTH* counts them, relative to the
;;; frame's slots or, inside a region whose stack depth is only known at run time (multiple values
;;; being collected, PROGV bindings), to an RSP saved in a slot (*BASE*).  Local exits restore RSP
;;; from the (base, depth) of their target.
;;;
;;; Per-thread state of the generated code and its runtime, in the thread block at R13 (THREADS.md
;;; 3, D45): the unwind chain (CATCH_BLOCK), the binding chain (BINDING_SP) and the values buffer
;;; (the top 2 KiB of the TLS area).
;;;   unwind entry (6 words, on the control stack): link, catch tag, RBP, binding chain, resume
;;;     address, kind (fixnum 0 catch, 1 block/tagbody, 2 unwind-protect)
;;;   binding record (3 words): old value, symbol, link

(in-package "DJOS-CLC")

(defconstant +chain-offset+ (djos-constants:thread-offset :catch-block)
  "Head of the unwind chain (a stack address or 0): the thread block's CATCH_BLOCK.")
(defconstant +binding-offset+ (djos-constants:thread-offset :binding-sp)
  "Head of the binding chain (a stack address or 0): the thread block's BINDING_SP.")
(defconstant +values-offset+ djos-constants:+values-offset+ "The values buffer, in the thread block.")
(defconstant +values-limit+ djos-constants:+values-slots+ "MULTIPLE-VALUES-LIMIT.")
(defconstant +tls-start+ djos-constants:+tls-start+ "The first TLS index.")
(defconstant +pa-offset+ (djos-constants:thread-offset :pseudo-atomic) "PSEUDO_ATOMIC in the thread block (THREADS.md 6).")
(defconstant +lisp-thread-offset+ (djos-constants:thread-offset :lisp-thread) "LISP_THREAD in the thread block (THREADS.md 3).")
(defconstant +cons-end-offset+ (djos-constants:thread-offset :cons-end)
  "CONS_END in the thread block; CONS_FREE is at offset 0, (@ :R13).")
(defconstant +tls-next-address+ (djos-constants:static-address :tls-next)
  "The next unassigned TLS index (THREADS.md 4), shared by every thread.")
(defconstant +runtime-root-slot+ (djos-constants:static-root :runtime-registry)
  "Static root slot of the runtime's package registry.")

(defconstant +tls-lock-address+ (djos-constants:static-address :tls-lock)
  "The spinlock over the TLS counter (D45 step 5); the kernel zeroes it at boot.")

(defconstant +nil+ djos-constants:+nil-descriptor+)
(defconstant +t+ djos-constants:+t-descriptor+)
(defparameter +unbound+ (djos-constants:widetag :unbound-marker))
(defparameter +no-tls+ (djos-constants:widetag :no-tls-value-marker))
(defparameter +closure-widetag+ (djos-constants:widetag :closure))
(defparameter +symbol-widetag+ (djos-constants:widetag :symbol))

(defun fixnum-value (n) (* 2 n))

;;; Symbol (OBJECT-LAYOUT.md 7, as packages.lisp lays it out): value, function, plist, name, package,
;;; flags.  Element E of an other-pointer object is at descriptor + 1 + 8E.
(defun element-offset (e) (+ 1 (* 8 e)))
(defun fun-element-offset (e) (+ 5 (* 8 e)))

;;; ------------------------------------------------------------------------------------------
;;; Per-unit and per-function state

(defvar *code*)
(defvar *fn*)
(defvar *depth*)
(defvar *base*)
(defvar *unwind-entries* '()
  "Stack positions (base . depth) of the unwind entries the code being generated has pushed, innermost first.")
(defvar *nslots*)
(defvar *pending-fns*)
(defvar *unit-constants*)            ; hash: object -> index
(defvar *unit-constant-list*)        ; objects in index order (reversed)
(defvar *unit-literals*)             ; alist (string . label)
(defvar *label-counter* 0)
(defvar *unit-name* "U")

(defun emit (&rest instructions) (dolist (i instructions) (push i *code*)))
(defun emit-list (instructions) (dolist (i instructions) (push i *code*)))

(defun new-label (prefix)
  (intern (format nil "~A-~A~D" *unit-name* prefix (incf *label-counter*)) "KEYWORD"))

(defun new-slot () (prog1 *nslots* (incf *nslots*)))
(defun slot (k) `(@ (+ :rbp ,(* -8 (1+ k)))))

(defun push-rax () (emit '(push :rax)) (incf *depth*))
(defun pop-reg (reg) (emit `(pop ,reg)) (decf *depth*))

(defun absolute (address) `(@ ,address))
(defun thread-operand (offset) `(@ (+ :r13 ,offset)))

(defun fn-entry-label (fn)
  (or (fn-label fn)
      (setf (fn-label fn)
            (if (fn-raw fn)
                (raw-label (fn-name fn))
                (new-label (format nil "F-~A-" (let ((n (fn-name fn)))
                                                 (if (symbolp n) (remove-if-not #'alphanumericp (symbol-name n)) "LAMBDA"))))))))

(defun raw-label (name)
  (intern (format nil "CLC-RAW-~A" (symbol-name name)) "KEYWORD"))

;;; ------------------------------------------------------------------------------------------
;;; Constants

(defun single-float-descriptor (x)
  (logior (ash (ldb (byte 32 0) #+sbcl (sb-kernel:single-float-bits x) #-sbcl (djos-system::%single-bits x)) 32)
          (djos-constants:widetag :single-float)))

(defun immediate-constant? (x)
  (or (null x) (eq x t) (characterp x) (typep x 'single-float)
      (and (integerp x) (<= (- (expt 2 62)) x (1- (expt 2 62))))
      (and (stringp x) (every (lambda (c) (< (char-code c) 256)) x))))

(defun constant-index (x)
  (when (symbolp x) (setf x (target-symbol x)))   ; DJOS-LET:LET and CL:LET are one constant
  (or (gethash x *unit-constants*)
      (progn (when (fn-raw *fn*) (error "Raw function ~S uses the constant ~S" (fn-name *fn*) x))
             (push x *unit-constant-list*)
             (setf (gethash x *unit-constants*) (hash-table-count *unit-constants*)))))

(defun literal-label (string)
  (or (cdr (assoc string *unit-literals* :test #'string=))
      (let ((label (new-label "STR")))
        (push (cons string label) *unit-literals*)
        label)))

(defun cg-constant (x)
  (cond ((null x) (emit `(mov :eax ,+nil+)))
        ((eq x t) (emit `(mov :eax ,+t+)))
        ((characterp x) (emit `(mov :eax ,(+ (ash (char-code x) 8) (djos-constants:widetag :character)))))
        ((typep x 'single-float) (emit `(mov :rax ,(single-float-descriptor x))))
        ((and (integerp x) (<= (- (expt 2 62)) x (1- (expt 2 62))))
         (let ((v (fixnum-value x)))
           (if (<= (- (expt 2 31)) v (1- (expt 2 31)))
               (emit `(mov :rax ,v))
               (emit `(mov :rax ,(ldb (byte 64 0) v))))))
        ((and (stringp x) (every (lambda (c) (< (char-code c) 256)) x))
         (emit `(lea :rax (@ ,(literal-label (coerce x 'simple-string))))
               `(add :rax ,djos-constants:+other-lowtag+)))
        (t (let ((k (constant-index x)))
             (emit `(mov :rax ,(slot 2))
                   `(mov :rax (@ (+ :rax ,(element-offset k)))))))))

(defun literal-data ()
  (flet ((qword-bytes (n)
           ;; N's 8 bytes, least significant first
           (let ((bytes '()))
             (dotimes (k 8 (nreverse bytes))
               (push (ldb (byte 8 (* 8 k)) n) bytes)))))
    (mapcan (lambda (entry)
              (let* ((string (car entry)) (label (cdr entry))
                     (characters (map 'list #'char-code string))
                     (padding (- (* 16 (ceiling (+ 16 (length characters) 1) 16)) 16 (length characters))))
                (list '(:align 16)
                      `(:label ,label)
                      `(:data :byte ,@(qword-bytes (djos-constants:widetag :simple-base-string))
                              ,@(qword-bytes (* 2 (length characters)))
                              ,@characters ,@(make-list padding :initial-element 0)))))
            (reverse *unit-literals*))))

;;; ------------------------------------------------------------------------------------------
;;; Variables

(defun free-index (var)
  (or (position var (fn-free *fn*))
      (error "Variable ~S is not available in ~S" (var-name var) (fn-name *fn*))))

(defun load-var-cell (var)
  "RAX = the slot contents of VAR as seen from the current function (the value, or its value cell)."
  (if (eq (var-owner var) *fn*)
      (emit `(mov :rax ,(slot (var-slot var))))
      (emit `(mov :rax ,(slot 0))
            `(mov :rax (@ (+ :rax ,(fun-element-offset (+ 2 (free-index var)))))))))

(defun load-var (var)
  (load-var-cell var)
  (when (var-boxed? var) (emit '(mov :rax (@ (+ :rax -7))))))

;;; Pseudo-atomic sections (THREADS.md 6, D45 step 4).  A thread is preempted anywhere outside
;;; them, and another thread may then collect.  The collector treats a preempted thread's registers
;;; and stack words as ambiguous roots: it moves only what they designate exactly and rewrites them.
;;; So a section must enclose every instruction sequence that keeps in a register a raw heap address
;;; (a cons being made, an element's address), a raw integer that might look like a descriptor, a
;;; float in an XMM register (a switch does not save them), or a store whose card is not marked yet.
;;; No section may contain a type-error trap or a call that does not return, or the flag would stay
;;; set.  Leaving clears PA_ACTIVE; a result of zero means no preemption was deferred meanwhile.

(defun pa-begin ()
  (emit `(or :qword ,(thread-operand +pa-offset+) 1)))

(defun pa-end ()
  "Clobbers the flags only."
  (let ((done (new-label "PA")))
    (emit `(and :qword ,(thread-operand +pa-offset+) -2) `(je ,done)
          '(call :generic-pa-yield) `(:label ,done))))

(defun barriered-store (store register offset)
  "STORE (one instruction, to REGISTER + OFFSET), then the card mark, in one pseudo-atomic section."
  (pa-begin)
  (emit store)
  (card-mark register offset)
  (pa-end))

(defun card-mark (register &optional (offset 0))
  "Marks the card of the address REGISTER + OFFSET (clobbers R11)."
  (emit `(lea :r11 (@ (+ ,register ,offset)))
        '(shr :r11 9)
        '(mov :byte (@ (+ :r12 :r11)) 0)))

(defun store-var (var)
  "Stores RAX into VAR; RAX and RCX are preserved."
  (cond ((and (eq (var-owner var) *fn*) (not (var-boxed? var)))
         (emit `(mov ,(slot (var-slot var)) :rax)))
        ((var-boxed? var)
         (if (eq (var-owner var) *fn*)
             (emit `(mov :r8 ,(slot (var-slot var))))
             (emit `(mov :r8 ,(slot 0))
                   `(mov :r8 (@ (+ :r8 ,(fun-element-offset (+ 2 (free-index var))))))))
         (barriered-store '(mov (@ (+ :r8 -7)) :rax) :r8 -7))
        (t (error "Assignment to the closed-over variable ~S, which is not boxed" (var-name var)))))

;;; ------------------------------------------------------------------------------------------
;;; Allocation

(defun emit-cons ()
  "RAX = (cons RAX RCX)."
  (let ((retry (new-label "CONS")) (ok (new-label "CONSOK")))
    ;; the cons region is the thread block's CONS_FREE/CONS_END (THREADS.md 3)
    (pa-begin)
    (emit `(:label ,retry)
          '(mov :r8 (@ :r13))
          '(add :r8 16)
          `(cmp :r8 (@ (+ :r13 ,+cons-end-offset+)))
          `(jbe ,ok)
          '(push :rax)
          '(push :rcx)
          '(call :generic-alloc-trap)
          '(pop :rcx)
          '(pop :rax)
          `(jmp ,retry)
          `(:label ,ok)
          '(mov (@ :r13) :r8)
          '(mov (@ (+ :r8 -16)) :rax)
          '(mov (@ (+ :r8 -8)) :rcx)
          `(lea :rax (@ (+ :r8 ,(- djos-constants:+list-lowtag+ 16)))))
    (pa-end)))

;;; ------------------------------------------------------------------------------------------
;;; Stack bases

(defun set-rsp (base depth)
  (emit `(:set-rsp ,base ,depth)))

(defun resolve-pseudo (instructions nslots)
  ;; RSP moves in one instruction: never above the words pushed below the base, even for one
  ;; instruction, since an interrupt's frame lands right under RSP and would overwrite them
  ;; (binding records, pushed arguments).  R11 is never live across a :SET-RSP.
  (mapcan (lambda (i)
            (if (and (consp i) (eq (first i) :set-rsp))
                (destructuring-bind (base depth) (rest i)
                  (cond ((null base) (list `(lea :rsp (@ (+ :rbp ,(* -8 (+ nslots depth)))))))
                        ((plusp depth) (list `(mov :r11 ,(slot base)) `(lea :rsp (@ (+ :r11 ,(* -8 depth))))))
                        (t (list `(mov :rsp ,(slot base))))))
                (list i)))
          instructions))

(defmacro with-dynamic-base ((slot-var) &body body)
  "Runs BODY (which emits code) with the stack base moved to the current RSP, saved in a new slot."
  `(let ((,slot-var (new-slot)))
     (emit `(mov ,(slot ,slot-var) :rsp))
     (let ((*base* ,slot-var) (*depth* 0))
       ,@body)))

;;; ------------------------------------------------------------------------------------------
;;; Multiple values

(defun buffer-operand (k) `(@ (+ :r13 ,(+ +values-offset+ (* 8 k)))))

(defun single (ctx) (when (eq ctx :mv) (emit '(mov :ecx 2))))

(defun push-values-dynamically ()
  "Pushes the values in RAX/RCX (first value pushed first); leaves the count in RCX."
  (let ((multi (new-label "MV")) (loop (new-label "MVLOOP")) (done (new-label "MVDONE")))
    (emit '(cmp :rcx 2) `(jne ,multi)
          '(push :rax) `(jmp ,done)
          `(:label ,multi)
          '(xor :r10d :r10d)
          `(lea :r11 (@ (+ :r13 ,+values-offset+)))
          `(:label ,loop)
          '(cmp :r10 :rcx) `(jae ,done)
          '(mov :r9 (@ (+ :r11 (* :r10 4))))
          '(push :r9)
          '(add :r10 2)
          `(jmp ,loop)
          `(:label ,done))))

(defun save-values ()
  "Pushes the values in RAX/RCX and then their count."
  (push-values-dynamically)
  (emit '(push :rcx)))

(defun restore-values ()
  "Pops what SAVE-VALUES pushed into RAX/RCX and the values buffer."
  (let ((multi (new-label "RV")) (loop (new-label "RVLOOP")) (done (new-label "RVDONE")))
    (emit '(pop :rcx)
          '(cmp :rcx 2) `(jne ,multi)
          '(pop :rax) `(jmp ,done)
          `(:label ,multi)
          '(mov :r10 :rcx)
          `(lea :r11 (@ (+ :r13 ,+values-offset+)))
          `(:label ,loop)
          '(test :r10 :r10) `(je ,(intern (format nil "~A-FIRST" loop) "KEYWORD"))
          '(sub :r10 2)
          '(pop :r9)
          '(mov (@ (+ :r11 (* :r10 4))) :r9)
          `(jmp ,loop)
          `(:label ,(intern (format nil "~A-FIRST" loop) "KEYWORD"))
          `(mov :eax ,+nil+)
          '(test :rcx :rcx) `(je ,done)
          '(mov :rax (@ :r11))
          `(:label ,done))))

;;; ------------------------------------------------------------------------------------------
;;; Unwind entries

(defun push-unwind-entry (kind resume &optional tag-in-rax)
  "Pushes an unwind entry (the catch tag is RAX if TAG-IN-RAX) and makes it the chain's head."
  (emit `(push ,(fixnum-value kind))
        `(lea :r8 (@ ,resume)) '(push :r8)
        `(mov :r8 ,(thread-operand +binding-offset+)) '(push :r8)
        '(push :rbp)
        (if tag-in-rax '(push :rax) '(push 0))
        `(mov :r8 ,(thread-operand +chain-offset+)) '(push :r8)
        `(mov ,(thread-operand +chain-offset+) :rsp))
  (incf *depth* 6)
  (push (cons *base* *depth*) *unwind-entries*))

(defun pop-unwind-entry ()
  (emit '(mov :r8 (@ :rsp))
        `(mov ,(thread-operand +chain-offset+) :r8)
        '(add :rsp 48))
  (decf *depth* 6)
  (pop *unwind-entries*))

(defun local-exit (base depth entries)
  "Moves RSP to (BASE . DEPTH) for a local jump out to a point where ENTRIES unwind entries were
pushed: a block or tagbody that closures exit non-locally has one, and a jump out of it must take
the entries it leaves off the chain."
  (let ((extra (- (length *unwind-entries*) entries)))
    (when (plusp extra)
      (let ((outermost (nth (1- extra) *unwind-entries*)))
        (set-rsp (car outermost) (cdr outermost))
        (emit '(mov :r8 (@ :rsp)) `(mov ,(thread-operand +chain-offset+) :r8))))
    (set-rsp base depth)))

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

(defun cg (node ctx)
  (let ((tail (and *tail* (eq ctx :mv))) (*tail* nil))
    (cg-node node ctx tail)))

(defun ltv-cell-offset (cell)
  (element-offset (or (ltv-cell-index cell) (error "A load-time-value cell without a constant slot"))))

(defun cg-node (node ctx tail)
  (ecase (node-kind node)
    (:const (cg-constant (const-node-value node)) (single ctx))
    (:ltv-ref (emit `(mov :rax ,(slot 2))
                    `(mov :rax (@ (+ :rax ,(ltv-cell-offset (ltv-ref-node-cell node))))))
     (single ctx))
    (:ltv-init (cg (ltv-init-node-value node) :value)
     (emit `(mov :r8 ,(slot 2)))
     (let ((offset (ltv-cell-offset (ltv-init-node-cell node))))
       (barriered-store `(mov (@ (+ :r8 ,offset)) :rax) :r8 offset))
     (single ctx))
    (:ref (load-var (ref-node-var node)) (single ctx))
    (:set (cg (set-node-value node) :value) (store-var (set-node-var node)) (single ctx))
    (:gref (cg-gref (gref-node-name node)) (single ctx))
    (:gset (cg-gset (gset-node-name node) (gset-node-value node)) (single ctx))
    (:if (cg-if node ctx tail))
    (:seq (do ((nodes (seq-node-nodes node) (cdr nodes)))
              ((atom nodes))
            (if (cdr nodes)
                (cg (car nodes) :effect)
                (let ((*tail* tail)) (cg (car nodes) ctx)))))
    (:bind (cg-bind (bind-node-vars node) (bind-node-inits node) nil (bind-node-body node) ctx tail))
    (:mvbind (cg-bind (mvbind-node-vars node) nil (mvbind-node-form node) (mvbind-node-body node) ctx tail))
    (:closure (cg-closure (closure-node-fn node)) (single ctx))
    (:call (cg-call (call-node-callee node) (call-node-args node) tail))
    (:gcall (cg-gcall (gcall-node-name node) (gcall-node-args node) tail))
    (:gfun (cg-gfun (gfun-node-name node)) (single ctx))
    (:prim (if (and tail (eq (prim-node-name node) 'djos-system::%apply))
               (cg-apply (prim-node-args node) ctx t)
               (cg-prim (prim-node-name node) (prim-node-args node) ctx)))
    (:block (cg-block node ctx tail))
    (:return (cg-return node))
    (:tagbody (cg-tagbody node) (single ctx))
    (:go (cg-go node))
    (:catch (cg-catch node ctx))
    (:throw (cg-throw node))
    (:uwp (cg-uwp node ctx))
    (:mvcall (cg-mvcall node tail))
    (:mvprog1 (cg-mvprog1 node ctx))
    (:progv (cg-progv node ctx))))

(defun cg-if (node ctx &optional tail)
  (let ((test (if-node-test node)) (then (if-node-then node)) (else (if-node-else node)))
    (let ((else-label (new-label "ELSE")) (end (new-label "ENDIF")))
      (cg test :value)
      (emit `(cmp :rax ,+nil+) `(je ,else-label))
      (let ((*tail* tail)) (cg then ctx))
      (emit `(jmp ,end) `(:label ,else-label))
      (let ((*tail* tail)) (cg else ctx))
      (emit `(:label ,end)))))

(defun load-symbol (symbol)
  (if (null symbol) (emit `(mov :eax ,+nil+)) (cg-constant symbol)))

;;; Special variables (THREADS.md 4, D45): a symbol's binding in this thread is the TLS cell at R13 +
;;; its TLS index (the high 32 bits of its header, assigned when it is first bound); a cell holding
;;; the no-TLS-value marker, or no index, means the global value in the symbol's value cell.

(defun cg-gref (symbol)
  (let ((ok (new-label "BOUND")))
    (load-symbol symbol)
    (emit '(mov :r9 :rax)
          '(call :clc-special-ref)
          `(cmp :rax ,+unbound+) `(jne ,ok)
          '(mov :rax :r9)
          '(call :clc-unbound-variable)
          `(:label ,ok))))

(defun cg-gset (symbol value)
  (cg value :value)
  (push-rax)
  (load-symbol symbol)
  (pop-reg :rcx)
  (emit '(call :clc-special-set) '(mov :rax :rcx)))

(defun bind-special (symbol value-slot)
  "Pushes a binding record (old TLS cell, symbol, link) for SYMBOL and gives it the value in
VALUE-SLOT in this thread."
  (emit `(mov :r8 ,(thread-operand +binding-offset+)) '(push :r8))
  (load-symbol symbol)
  (emit '(call :clc-tls-index)
        '(push :rax)
        '(mov :r9 (@ (+ :r13 :r8))) '(push :r9)
        `(mov ,(thread-operand +binding-offset+) :rsp)
        `(mov :r9 ,(slot value-slot))
        '(mov (@ (+ :r13 :r8)) :r9))
  (incf *depth* 3))

(defun unbind-special ()
  "Pops a binding record, restoring the old TLS cell; RAX and RCX are preserved."
  (emit '(pop :r8) '(pop :r9)
        `(mov :r10 (@ (+ :r9 ,(- djos-constants:+other-lowtag+)))) '(shr :r10 32)
        '(mov (@ (+ :r13 :r10)) :r8)
        '(pop :r8) `(mov ,(thread-operand +binding-offset+) :r8))
  (decf *depth* 3))

(defun cg-bind (vars inits mv-form body ctx &optional tail)
  (let ((temps (mapcar (lambda (v) (declare (ignore v)) (new-slot)) vars)))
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
          (emit `(:label ,done)))
        (mapc (lambda (init temp)
                (cg init :value)
                (emit `(mov ,(slot temp) :rax)))
              inits temps))
    (let ((specials 0))
      (mapc (lambda (var temp)
              (cond ((var-special var)
                     (bind-special (var-name var) temp)
                     (incf specials))
                    ((var-boxed? var)
                     (emit `(mov :rax ,(slot temp)) `(mov :ecx ,+nil+))
                     (emit-cons)
                     (emit `(mov ,(slot temp) :rax))
                     (setf (var-slot var) temp))
                    (t (setf (var-slot var) temp))))
            vars temps)
      (let ((*tail* (and tail (zerop specials)))) (cg body ctx))
      (dotimes (k specials) (unbind-special)))))

(defun cg-closure (fn)
  (when (fn-raw fn) (error "A raw function cannot be a closure: ~S" (fn-name fn)))
  (push fn *pending-fns*)
  (let ((free (fn-free fn)))
    (emit `(mov :eax ,(fixnum-value (+ 2 (length free))))
          '(call :generic-vector-alloc)
          '(mov :r9 :rax)
          `(mov :qword (@ (+ :r9 ,(- djos-constants:+other-lowtag+))) ,+closure-widetag+)
          `(lea :rcx (@ ,(fn-entry-label fn)))
          `(mov (@ (+ :r9 ,(element-offset 0))) :rcx)
          `(mov :rcx ,(slot 2))
          `(mov (@ (+ :r9 ,(element-offset 1))) :rcx))
    (do ((rest free (cdr rest)) (k 2 (1+ k)))
        ((endp rest))
      (load-var-cell (car rest))
      (emit `(mov (@ (+ :r9 ,(element-offset k))) :rax)))
    (emit `(lea :rax (@ (+ :r9 ,(- djos-constants:+fun-lowtag+ djos-constants:+other-lowtag+)))))))

(defun check-function-in-rax ()
  (let ((ok (new-label "FUNOK")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+fun-lowtag+) `(je ,ok)
          '(call :clc-coerce-function)
          `(:label ,ok))))

(defun push-arguments (args)
  (dolist (a args) (cg a :value) (push-rax)))

(defun emit-tail-call (n)
  "Jumps to the function in RAX with the N arguments at RSP (the first one deepest) in place of this
frame.  The arguments move to end where this function's own arguments end (slot 1 has their count),
under the return address, and RBP becomes the caller's again; the callee may take more arguments
than this function did, since every caller restores RSP from its own frame."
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
        `(jmp (@ (+ :rax ,(fun-element-offset 0))))))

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

(defun cg-call (fnode args &optional tail)
  (let ((n (length args)) (base *base*) (depth *depth*))
    (cg fnode :value)
    (push-rax)
    (push-arguments args)
    (emit `(mov :rax (@ (+ :rsp ,(* 8 n)))))
    (check-function-in-rax)
    (if tail
        (emit-tail-call n)
        (progn (emit `(mov :ecx ,(fixnum-value n))
                     `(call (@ (+ :rax ,(fun-element-offset 0))))
                     '(mov :rax :rdx))
               (set-rsp base depth)))
    (setf *depth* depth)))

(defun load-global-function (symbol)
  (let ((ok (new-label "FDEF")))
    (load-symbol symbol)
    (emit '(mov :r8 :rax)
          `(mov :rax (@ (+ :rax ,(element-offset 1))))
          '(mov :ecx :eax) `(and :ecx ,djos-constants:+lowtag-mask+)
          `(cmp :ecx ,djos-constants:+fun-lowtag+) `(je ,ok)
          '(mov :rax :r8)
          '(call :clc-undefined-function)
          `(:label ,ok))))

(defun cg-gcall (symbol args &optional tail)
  (let ((n (length args)) (base *base*) (depth *depth*))
    (push-arguments args)
    (load-global-function symbol)
    (if tail
        (emit-tail-call n)
        (progn (emit `(mov :ecx ,(fixnum-value n))
                     `(call (@ (+ :rax ,(fun-element-offset 0))))
                     '(mov :rax :rdx))
               (set-rsp base depth)))
    (setf *depth* depth)))

(defun cg-gfun (symbol) (load-global-function symbol))

(defstruct (exit-point (:constructor make-exit-point (label ctx)) (:copier nil))
  "Where a BLOCK or TAGBODY being generated is left to: LABEL (a block's end or resume point; unused
for a tagbody, whose tags have their own), the stack position (BASE . DEPTH) and the number of
unwind entries pushed there, and the value context CTX of the block."
  label ctx (base *base*) (depth *depth*) (entries (length *unwind-entries*)))

(defun note-exit-point (thing label ctx)
  "Records the current stack position as THING's (a blk's or tb's) exit point."
  (let ((exit (make-exit-point label ctx)))
    (if (blk-p thing) (setf (blk-exit thing) exit) (setf (tb-exit thing) exit))))

(defun store-exit-identity (var)
  "VAR, the identity variable of the exit just pushed, gets a slot holding the entry's address."
  (emit '(mov :rax :rsp))
  (setf (var-slot var) (new-slot))
  (store-var var))

(defun cg-block (node ctx &optional tail)
  (let ((blk (block-node-blk node)) (body (block-node-body node)))
    (if (blk-nonlocal blk)
        (let ((resume (new-label "BLOCK")))
          (push-unwind-entry 1 resume)
          (when (blk-idvar blk) (store-exit-identity (blk-idvar blk)))
          (note-exit-point blk resume ctx)
          (cg body ctx)
          (emit `(:label ,resume))
          (pop-unwind-entry))
        (let ((exit (new-label "BLOCKEND")))
          (note-exit-point blk exit ctx)
          (let ((*tail* tail)) (cg body ctx))
          (emit `(:label ,exit))))))

(defun cg-return (node)
  (let* ((id (return-node-id node)) (value (return-node-value node))
         (exit (blk-exit (return-node-blk node)))
         (ctx (or (exit-point-ctx exit) :mv)))
      (if (null id)
          (progn (cg value ctx)
                 (local-exit (exit-point-base exit) (exit-point-depth exit) (exit-point-entries exit))
                 (emit `(jmp ,(exit-point-label exit))))
          (progn (cg id :value)
                 (push-rax)
                 (cg value (if (eq ctx :mv) :mv :value))
                 (single (if (eq ctx :mv) nil :mv))
                 (pop-reg :r8)
                 (emit '(jmp :clc-unwind))))))

(defun cg-tagbody (node)
  (let ((tb (tagbody-node-tb node)) (items (tagbody-node-items node)))
    (dolist (tag (tb-tags tb)) (setf (tag-label tag) (new-label "TAG")))
    (if (tb-nonlocal tb)
        (let ((resume (new-label "TBRESUME")) (start (new-label "TBSTART")))
          (push-unwind-entry 1 resume)
          (when (tb-idvar tb) (store-exit-identity (tb-idvar tb)))
          (note-exit-point tb nil nil)
          (emit `(jmp ,start) `(:label ,resume))
          (dolist (tag (tb-tags tb))
            (emit `(cmp :rax ,(fixnum-value (tag-index tag))) `(je ,(tag-label tag))))
          (emit `(:label ,start))
          (cg-tagbody-items items)
          (pop-unwind-entry))
        (progn (note-exit-point tb nil nil)
               (cg-tagbody-items items)))
    (emit `(mov :eax ,+nil+))))

(defun cg-tagbody-items (items)
  (dolist (item items)
    (if (tag-p item)
        (emit `(:label ,(tag-label item)))
        (cg item :effect))))

(defun cg-go (node)
  (let ((tag (go-node-tag node)) (id (go-node-id node)))
    (let ((exit (tb-exit (tag-tb tag))))
      (if (null id)
          (progn (local-exit (exit-point-base exit) (exit-point-depth exit) (exit-point-entries exit))
                 (emit `(jmp ,(tag-label tag))))
          (progn (cg id :value)
                 (emit '(mov :r8 :rax)
                       `(mov :eax ,(fixnum-value (tag-index tag)))
                       ;; one value (the tag index): an UNWIND-PROTECT on the way saves RAX/RCX
                       '(mov :ecx 2)
                       '(jmp :clc-unwind)))))))

(defun cg-catch (node ctx)
  (let ((tag (catch-node-tag node)) (body (catch-node-body node)))
    (let ((resume (new-label "CATCH")) (ctx (if (eq ctx :effect) :effect :mv)))
      (cg tag :value)
      (push-unwind-entry 0 resume t)
      (cg body ctx)
      (emit `(:label ,resume))
      (pop-unwind-entry))))

(defun cg-throw (node)
  (let ((tag (throw-node-tag node)) (value (throw-node-value node)))
    (cg tag :value)
    (push-rax)
    (cg value :mv)
    (pop-reg :r8)
    (emit '(jmp :clc-throw))))

(defun cg-uwp (node ctx)
  (let ((protected (uwp-node-protected node)) (cleanup (uwp-node-cleanup node)))
    (let ((unwinding (new-label "UNWINDING")) (done (new-label "UWPDONE")))
      (push-unwind-entry 2 unwinding)
      (cg protected :mv)
      (pop-unwind-entry)
      (with-dynamic-base (s)
        (declare (ignorable s))
        (save-values)
        (with-dynamic-base (s2)
          (declare (ignorable s2))
          (cg cleanup :effect))
        (restore-values))
      (emit `(jmp ,done))
      ;; reached from CLC-UNWIND with RSP at the entry, R8 = the target, the values in RAX/RCX
      (emit `(:label ,unwinding) '(add :rsp 48) '(push :r8))
      (with-dynamic-base (s)
        (declare (ignorable s))
        (save-values)
        (with-dynamic-base (s2)
          (declare (ignorable s2))
          (cg cleanup :effect))
        (restore-values))
      (emit '(pop :r8) '(jmp :clc-unwind))
      (emit `(:label ,done))
      (when (eq ctx :value) nil))))

(defun cg-mvcall (node &optional tail)
  (let ((fnode (mvcall-node-callee node)) (args (mvcall-node-args node)))
    (let ((count (new-slot)) (outer-base *base*) (outer-depth *depth*))
      (cg fnode :value)
      (push-rax)
      (emit `(mov :qword ,(slot count) 0))
      (let ((b (new-slot)))
        (dolist (arg args)
          (emit `(mov ,(slot b) :rsp))
          (let ((*base* b) (*depth* 0))
            (cg arg :mv))
          (push-values-dynamically)
          (emit `(add ,(slot count) :rcx))))
      (emit `(mov :r8 ,(slot count))
            '(mov :rax (@ (+ :rsp (* :r8 4)))))
      (check-function-in-rax)
      (emit `(mov :rcx ,(slot count)))
      (if tail
          (emit-tail-call-counted)
          (progn (emit `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
                 (set-rsp outer-base outer-depth)))
      (setf *depth* outer-depth))))

(defun cg-mvprog1 (node ctx)
  (let ((first (mvprog1-node-form node)) (rest (mvprog1-node-body node)))
    (case ctx
      (:mv (cg first :mv)
       (let ((outer-base *base*) (outer-depth *depth*))
         (with-dynamic-base (s)
           (declare (ignorable s))
           (save-values)
           (with-dynamic-base (s2)
             (declare (ignorable s2))
             (cg rest :effect))
           (restore-values))
         (setf *base* outer-base *depth* outer-depth)))
      (t (cg first :value)
       (push-rax)
       (cg rest :effect)
       (pop-reg :rax)))))

(defun cg-progv (node ctx)
  (let ((symbols (progv-node-symbols node)) (values (progv-node-vals node)) (body (progv-node-body node)))
    (let ((saved (new-slot)) (loop (new-label "PROGV")) (done (new-label "PROGVDONE"))
          (unbound (new-label "PROGVUNBOUND")) (set (new-label "PROGVSET"))
          (outer-base *base*) (outer-depth *depth*))
      (cg symbols :value)
      (push-rax)
      (cg values :value)
      (emit '(mov :r10 :rax))
      (pop-reg :r9)
      (emit `(mov :r8 ,(thread-operand +binding-offset+))
            `(mov ,(slot saved) :r8)
            `(:label ,loop)
            `(cmp :r9 ,+nil+) `(je ,done)
            '(mov :rax (@ (+ :r9 -7)))
            `(mov :r8 ,(thread-operand +binding-offset+)) '(push :r8)
            '(push :rax)
            '(call :clc-tls-index)
            '(mov :r11 (@ (+ :r13 :r8))) '(push :r11)
            `(mov ,(thread-operand +binding-offset+) :rsp)
            `(cmp :r10 ,+nil+) `(je ,unbound)
            '(mov :r11 (@ (+ :r10 -7)))
            '(mov :r10 (@ (+ :r10 1)))
            `(jmp ,set)
            `(:label ,unbound)
            `(mov :r11 ,+unbound+)
            `(:label ,set)
            '(mov (@ (+ :r13 :r8)) :r11))
      (emit '(mov :r9 (@ (+ :r9 1)))
            `(jmp ,loop)
            `(:label ,done))
      (with-dynamic-base (s)
        (declare (ignorable s))
        (cg body ctx))
      (emit `(mov :r8 ,(slot saved))
            '(call :clc-unbind-to))
      (set-rsp outer-base outer-depth)
      (setf *base* outer-base *depth* outer-depth))))

;;; ------------------------------------------------------------------------------------------
;;; Functions

(defun cg-function (fn)
  "The LAP for FN."
  (let* ((*fn* fn) (*code* '()) (*depth* 0) (*base* nil) (*unwind-entries* '()) (*nslots* 3)
         (body-start (new-label "BODY")))
    (declare (ignorable body-start))
    (let ((*tail* t)) (cg (fn-body fn) :mv))
    (let* ((nslots *nslots*)
           (body (resolve-pseudo (reverse *code*) nslots))
           (label (fn-entry-label fn))
           (nreq (fn-nreq fn)) (nopt (fn-nopt fn)))
      `((:align 16)
        ,@(when (fn-raw fn) `((:global ,label)))
        (:label ,label)
        (push :rbp)
        (mov :rbp :rsp)
        (sub :rsp ,(* 8 nslots))
        (mov ,(slot 0) :rax)
        (mov ,(slot 1) :rcx)
        ,@(let ((stores '()))
            (do ((k 2 (1+ k))) ((>= k nslots) (nreverse stores))
              (push `(mov :qword ,(slot k) 0) stores)))
        ,@(unless (fn-raw fn)
            `((mov :r8 (@ (+ :rax ,(fun-element-offset 1))))
              (mov ,(slot 2) :r8)))
        ,@(when (plusp nreq) `((cmp :rcx ,(fixnum-value nreq)) (jl :clc-arity-error)))
        ,@(unless (fn-rest-p fn) `((cmp :rcx ,(fixnum-value (+ nreq nopt))) (jg :clc-arity-error)))
        ,@body
        (mov :rdx :rax)
        (mov :rsp :rbp)
        (pop :rbp)
        (ret)))))

;;; ------------------------------------------------------------------------------------------
;;; Primitives

(defmacro defprim (name (min &optional (max min)) (args ctx) &body body)
  `(setf (gethash ',name *primitives*)
         (list ,min ,max (lambda (,args ,ctx) (declare (ignorable ,args ,ctx)) ,@body))))

(defun cg-prim (name args ctx)
  (funcall (third (gethash name *primitives*)) args ctx))

(defun cg-args (args)
  "Evaluates ARGS; the values end up in RAX, RCX, R9, R10 in order."
  (let ((registers '(:rax :rcx :r9 :r10)))
    (when (> (length args) 4) (error "Too many primitive arguments"))
    (do ((rest args (cdr rest)))
        ((atom rest))
      (cg (car rest) :value)
      (when (cdr rest) (push-rax)))
    (when args
      (let ((n (length args)))
        (unless (= n 1)
          (emit `(mov ,(nth (1- n) registers) :rax))
          (do ((k (- n 2) (1- k))) ((< k 0)) (pop-reg (nth k registers))))))))

(defun boolean-result (jump-if-true)
  "RAX = T if the flags satisfy JUMP-IF-TRUE, else NIL."
  (let ((yes (new-label "T")) (done (new-label "BOOL")))
    (emit `(,jump-if-true ,yes) `(mov :eax ,+nil+) `(jmp ,done)
          `(:label ,yes) `(mov :eax ,+t+) `(:label ,done))))

(defun type-error-trap (code)
  "Calls the type-error handler with the datum in RAX and the expected type CODE."
  (emit `(mov :r8d ,(fixnum-value code)) '(call :clc-type-error)))

(defparameter *type-codes*
  '((:list . 0) (:cons . 1) (:fixnum . 2) (:symbol . 3) (:simple-vector . 4) (:simple-string . 5)
    (:character . 6) (:function . 7) (:index . 8) (:other . 9) (:base-char . 10) (:octets . 11)
    (:octet . 12)))

(defun check-type-code (name) (cdr (assoc name *type-codes*)))

(defun check-lowtag (lowtag type &optional (register :rax))
  (let ((ok (new-label "TYPEOK")))
    (emit `(mov :r8d ,(if (eq register :rax) :eax :ecx)) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,lowtag) `(je ,ok))
    (unless (eq register :rax) (emit `(mov :rax ,register)))
    (type-error-trap (check-type-code type))
    (emit `(:label ,ok))))

(defun check-fixnum (register)
  (let ((ok (new-label "FIXOK")))
    (emit `(test ,(if (eq register :rax) :al :cl) 1) `(je ,ok))
    (unless (eq register :rax) (emit `(mov :rax ,register)))
    (type-error-trap (check-type-code :fixnum))
    (emit `(:label ,ok))))

(defun check-widetag (widetag type &optional (register :rax))
  "Traps unless REGISTER holds an other-pointer whose header is WIDETAG."
  (let ((bad (new-label "TYPEBAD")) (ok (new-label "TYPEOK")))
    (emit `(mov :r8d ,(if (eq register :rax) :eax (ecase register (:rcx :ecx) (:r9 :r9d)))) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,bad)
          `(cmp :byte (@ (+ ,register ,(- djos-constants:+other-lowtag+))) ,widetag) `(je ,ok)
          `(:label ,bad))
    (unless (eq register :rax) (emit `(mov :rax ,register)))
    (type-error-trap (check-type-code type))
    (emit `(:label ,ok))))

(defprim cons (2) (args ctx)
  (cg-args args) (emit-cons) (single ctx))

(defun cg-car-cdr (args ctx offset checked)
  (cg-args args)
  (if checked
      (let ((done (new-label "CXR")))
        (emit `(cmp :rax ,+nil+) `(je ,done))
        (check-lowtag djos-constants:+list-lowtag+ :list)
        (emit `(mov :rax (@ (+ :rax ,offset))) `(:label ,done)))
      (emit `(mov :rax (@ (+ :rax ,offset)))))
  (single ctx))

(defprim car (1) (args ctx) (cg-car-cdr args ctx -7 t))
(defprim cdr (1) (args ctx) (cg-car-cdr args ctx 1 t))
(defprim djos-system::%car (1) (args ctx) (cg-car-cdr args ctx -7 nil))
(defprim djos-system::%cdr (1) (args ctx) (cg-car-cdr args ctx 1 nil))

(defun cg-rplac (args ctx offset)
  (cg-args args)
  (check-lowtag djos-constants:+list-lowtag+ :cons)
  (let ((ok (new-label "RPLOK")))
    (emit `(cmp :rax ,+nil+) `(jne ,ok))
    (type-error-trap (check-type-code :cons))
    (emit `(:label ,ok)))
  (barriered-store `(mov (@ (+ :rax ,offset)) :rcx) :rax offset)
  (single ctx))

(defprim rplaca (2) (args ctx) (cg-rplac args ctx -7))
(defprim rplacd (2) (args ctx) (cg-rplac args ctx 1))

(defprim eq (2) (args ctx)
  (cg-args args) (emit '(cmp :rax :rcx)) (boolean-result 'je) (single ctx))

(defun cg-predicate (args ctx test)
  "TEST emits code on RAX that leaves the flags for JE meaning true."
  (cg-args args) (funcall test) (boolean-result 'je) (single ctx))

(defprim null (1) (args ctx) (cg-predicate args ctx (lambda () (emit `(cmp :rax ,+nil+)))))
(defprim not (1) (args ctx) (cg-predicate args ctx (lambda () (emit `(cmp :rax ,+nil+)))))
(defprim djos-system::%fixnump (1) (args ctx) (cg-predicate args ctx (lambda () (emit '(test :al 1)))))
(defprim characterp (1) (args ctx)
  (cg-predicate args ctx (lambda () (emit `(cmp :al ,(djos-constants:widetag :character))))))
(defprim functionp (1) (args ctx)
  (cg-predicate args ctx (lambda () (emit `(and :eax ,djos-constants:+lowtag-mask+) `(cmp :eax ,djos-constants:+fun-lowtag+)))))
(defprim consp (1) (args ctx)
  (cg-args args)
  (let ((no (new-label "NOTCONS")) (done (new-label "CONSP")))
    (emit `(cmp :rax ,+nil+) `(je ,no)
          `(and :eax ,djos-constants:+lowtag-mask+) `(cmp :eax ,djos-constants:+list-lowtag+) `(jne ,no)
          `(mov :eax ,+t+) `(jmp ,done)
          `(:label ,no) `(mov :eax ,+nil+) `(:label ,done)))
  (single ctx))
(defprim listp (1) (args ctx)
  (cg-predicate args ctx (lambda () (emit `(and :eax ,djos-constants:+lowtag-mask+) `(cmp :eax ,djos-constants:+list-lowtag+)))))
(defprim djos-system::%lowtag (1) (args ctx)
  (cg-args args) (emit `(and :eax ,djos-constants:+lowtag-mask+) '(shl :eax 1)) (single ctx))
(defprim djos-system::%other-pointer-p (1) (args ctx)
  (cg-predicate args ctx (lambda () (emit `(and :eax ,djos-constants:+lowtag-mask+) `(cmp :eax ,djos-constants:+other-lowtag+)))))
(defprim djos-system::%instancep (1) (args ctx)
  ;; instances are other-pointers with the INSTANCE widetag (the collector moves no other lowtag)
  (cg-args args)
  (let ((no (new-label "NOTINST")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,no)
          `(cmp :byte (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :instance))
          `(:label ,no)))
  (boolean-result 'je)
  (single ctx))
(defprim djos-system::%read-tsc (0) (args ctx)
  (pa-begin)
  ;; the time-stamp counter divided by 4, as a fixnum
  (emit '(rdtsc) '(shl :rdx 32) '(or :rax :rdx) '(shr :rax 2) '(shl :rax 1))
  (pa-end) (single ctx))
(defprim djos-system::%cmos-read (1) (args ctx)
  ;; the byte in CMOS register N (the real-time clock)
  (cg-args args) (pa-begin)
  (emit '(shr :eax 1) '(out #x70 :al) '(in :al #x71) '(movzx :eax :al) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::%io-in8 (1) (args ctx)
  ;; the byte read from the I/O port (0-65535)
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(xor :eax :eax) '(in :al :dx) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::%io-out8 (2) (args ctx)
  ;; writes the byte to the I/O port; returns the byte
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(mov :r8 :rcx) '(mov :rax :rcx) '(shr :eax 1) '(out :dx :al) '(mov :rax :r8))
  (pa-end) (single ctx))
;;; 16- and 32-bit port I/O (PCI configuration space through ports CF8/CFC, net.lisp)
(defprim djos-system::%io-in16 (1) (args ctx)
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(xor :eax :eax) '(in :ax :dx) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::%io-out16 (2) (args ctx)
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(mov :r8 :rcx) '(mov :rax :rcx) '(shr :eax 1) '(out :dx :ax) '(mov :rax :r8))
  (pa-end) (single ctx))
(defprim djos-system::%io-in32 (1) (args ctx)
  ;; the unsigned 32-bit word read from the I/O port
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(in :eax :dx) '(shl :rax 1))
  (pa-end) (single ctx))
(defprim djos-system::%io-out32 (2) (args ctx)
  ;; writes the low 32 bits of the value to the I/O port; returns the value
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(mov :r8 :rcx) '(mov :rax :rcx) '(shr :rax 1) '(out :dx :eax) '(mov :rax :r8))
  (pa-end) (single ctx))
;;; Hyper-V and the console keyboards (system.lisp, DRIVERS.md 7a).  Values are fixnums: an MSR as two
;;; 32-bit halves, a hypercall's result its 16-bit status.
(defprim djos-system::%cr4 (0) (args ctx)
  ;; (%cr4): this CPU's CR4 (D85: SMEP is bit 20, SMAP bit 21)
  (declare (ignore args))
  (emit '(mov :rax :cr4) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%cpuid (3) (args ctx)
  ;; (%cpuid leaf subleaf k): register K (0 EAX, 1 EBX, 2 ECX, 3 EDX) of CPUID
  (cg-args args) (pa-begin)
  (let ((not-1 (new-label "CPUID")) (not-2 (new-label "CPUID")) (not-3 (new-label "CPUID")))
    (emit '(sar :rax 1) '(sar :rcx 1) '(mov :r8 :r9) '(sar :r8 1) '(cpuid)
          '(cmp :r8 1) `(jne ,not-1) '(mov :eax :ebx) `(:label ,not-1)
          '(cmp :r8 2) `(jne ,not-2) '(mov :eax :ecx) `(:label ,not-2)
          '(cmp :r8 3) `(jne ,not-3) '(mov :eax :edx) `(:label ,not-3)
          '(mov :eax :eax) '(shl :rax 1)))
  (pa-end) (single ctx))
(defprim djos-system::%rdmsr-lo (1) (args ctx)
  ;; the low 32 bits of the MSR
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :rcx :rax) '(rdmsr) '(mov :eax :eax) '(shl :rax 1))
  (pa-end) (single ctx))
(defprim djos-system::%wrmsr (3) (args ctx)
  ;; (%wrmsr msr high low); returns 0
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(mov :rdx :rcx) '(mov :rcx :rax) '(mov :eax :r9d) '(wrmsr)
        '(xor :eax :eax))
  (pa-end) (single ctx))
(defprim djos-system::%hypercall (4) (args ctx)
  ;; (%hypercall page control input output): a slow hypercall through the hypercall PAGE with the
  ;; input and output pages' physical addresses; its status
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(sar :r10 1) '(mov :r11 :rax) '(mov :rdx :r9) '(mov :r8 :r10)
        '(call :r11) '(and :eax #xFFFF) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::%hypercall-fast (3) (args ctx)
  ;; (%hypercall-fast page control parameter): a fast hypercall with one register parameter; its status
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(mov :r11 :rax) '(mov :rdx :r9) '(call :r11)
        '(and :eax #xFFFF) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::%mfence (0) (args ctx)
  (emit '(mfence) '(xor :eax :eax))
  (single ctx))
(defprim djos-system::%input-poll (0) (args ctx)
  ;; the next input byte (COM1, and in a console kernel the PS/2 and Hyper-V keyboards), or -1
  (emit '(call :generic-input-poll) '(shl :rax 1))
  (single ctx))
(defprim djos-system::%vkbd-attach (2) (args ctx)
  ;; (%vkbd-attach ring mask): the console polls the synthetic keyboard's inbound RING from now on;
  ;; returns 0
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(call :generic-vkbd-attach) '(xor :eax :eax))
  (pa-end) (single ctx))
(defprim djos-system::%widetag (1) (args ctx)
  ;; the header's widetag for an other-pointer; the immediate's low byte otherwise
  (cg-args args)
  (let ((imm (new-label "IMM")) (done (new-label "WT")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,imm)
          `(mov :al (@ (+ :rax ,(- djos-constants:+other-lowtag+)))) '(movzx :eax :al) `(jmp ,done)
          `(:label ,imm) '(movzx :eax :al) `(:label ,done) '(shl :eax 1)))
  (single ctx))

;;; fixnum arithmetic: a fast path, else the generic function in the runtime

(defun cg-arith (args ctx op slow)
  (cg-args args)
  (let ((slow-label (new-label "SLOW")) (done (new-label "ARITH")))
    (emit '(mov :r8 :rax) '(or :r8 :rcx) '(test :r8b 1) `(jne ,slow-label))
    (ecase op
      (+ (emit '(mov :r8 :rax) '(add :r8 :rcx) `(jo ,slow-label) '(mov :rax :r8)))
      (- (emit '(mov :r8 :rax) '(sub :r8 :rcx) `(jo ,slow-label) '(mov :rax :r8)))
      (* (let ((overflow (new-label "OVERFLOW")) (product (new-label "PRODUCT")))
           (pa-begin)
           (emit '(mov :r8 :rax) '(sar :r8 1) '(imul :r8 :rcx) `(jo ,overflow) '(mov :rax :r8) `(jmp ,product)
                 `(:label ,overflow))
           (pa-end)
           (emit `(jmp ,slow-label) `(:label ,product))
           (pa-end))))
    (emit `(jmp ,done) `(:label ,slow-label)
          '(push :rax) '(push :rcx))
    (load-global-function slow)
    (emit `(mov :ecx 4) `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
    (set-rsp *base* *depth*)
    (emit `(:label ,done))
    (single ctx)))

(defprim + (2) (args ctx) (cg-arith args ctx '+ (sys "%TWO-ARG-+")))
(defprim - (2) (args ctx) (cg-arith args ctx '- (sys "%TWO-ARG--")))
(defprim * (2) (args ctx) (cg-arith args ctx '* (sys "%TWO-ARG-*")))

(defun cg-compare (args ctx jump slow)
  (cg-args args)
  (let ((slow-label (new-label "SLOW")) (done (new-label "CMP")))
    (emit '(mov :r8 :rax) '(or :r8 :rcx) '(test :r8b 1) `(jne ,slow-label)
          '(cmp :rax :rcx))
    (boolean-result jump)
    (emit `(jmp ,done) `(:label ,slow-label) '(push :rax) '(push :rcx))
    (load-global-function slow)
    (emit `(mov :ecx 4) `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
    (set-rsp *base* *depth*)
    (emit `(:label ,done))
    (single ctx)))

(defprim < (2) (args ctx) (cg-compare args ctx 'jl (sys "%TWO-ARG-<")))
(defprim > (2) (args ctx) (cg-compare args ctx 'jg (sys "%TWO-ARG->")))
(defprim <= (2) (args ctx) (cg-compare args ctx 'jle (sys "%TWO-ARG-<=")))
(defprim >= (2) (args ctx) (cg-compare args ctx 'jge (sys "%TWO-ARG->=")))
(defprim = (2) (args ctx) (cg-compare args ctx 'je (sys "%TWO-ARG-=")))

;;; unchecked fixnum operations for the runtime
(defun cg-fixnum-op (args ctx instructions)
  (cg-args args) (emit-list instructions) (single ctx))
(defprim djos-system::%fx+ (2) (args ctx) (cg-fixnum-op args ctx '((add :rax :rcx))))
(defprim djos-system::%fx- (2) (args ctx) (cg-fixnum-op args ctx '((sub :rax :rcx))))
(defprim djos-system::%fx* (2) (args ctx)
  (cg-args args) (pa-begin) (emit '(sar :rax 1) '(imul :rax :rcx)) (pa-end) (single ctx))
(defprim djos-system::%fx< (2) (args ctx) (cg-args args) (emit '(cmp :rax :rcx)) (boolean-result 'jl) (single ctx))
(defprim djos-system::%fx= (2) (args ctx) (cg-args args) (emit '(cmp :rax :rcx)) (boolean-result 'je) (single ctx))
(defprim djos-system::%fx-truncate (2) (args ctx)
  ;; quotient; the remainder is the second value
  (cg-args args)
  (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(cqo) '(idiv :rcx) '(shl :rax 1) '(shl :rdx 1))
  (pa-end)
  (if (eq ctx :mv)
      (emit `(mov ,(buffer-operand 0) :rax) `(mov ,(buffer-operand 1) :rdx) '(mov :ecx 4))
      nil))

(defun cg-logical (args ctx instruction slow)
  ;; fixnums inline; anything else (bignums, type errors) through the generic function SLOW
  (cg-args args)
  (let ((slow-label (new-label "SLOW")) (done (new-label "LOGICAL")))
    (emit '(mov :r8 :rax) '(or :r8 :rcx) '(test :r8b 1) `(jne ,slow-label)
          `(,instruction :rax :rcx) `(jmp ,done)
          `(:label ,slow-label) '(push :rax) '(push :rcx))
    (load-global-function slow)
    (emit `(mov :ecx 4) `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
    (set-rsp *base* *depth*)
    (emit `(:label ,done)))
  (single ctx))
(defprim logand (2) (args ctx) (cg-logical args ctx 'and (sys "%TWO-ARG-LOGAND")))
(defprim logior (2) (args ctx) (cg-logical args ctx 'or (sys "%TWO-ARG-LOGIOR")))
(defprim logxor (2) (args ctx) (cg-logical args ctx 'xor (sys "%TWO-ARG-LOGXOR")))
(defprim lognot (1) (args ctx)
  (cg-args args)
  (let ((slow-label (new-label "SLOW")) (done (new-label "LOGNOT")))
    (emit '(test :al 1) `(jne ,slow-label) '(xor :rax -2) `(jmp ,done)
          `(:label ,slow-label) '(push :rax))
    (load-global-function 'lognot)
    (emit `(mov :ecx 2) `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
    (set-rsp *base* *depth*)
    (emit `(:label ,done)))
  (single ctx))
(defprim djos-system::%fx-ash (2) (args ctx)
  ;; (ash fixnum count) without overflow checks; count in -63..63
  (cg-args args) (pa-begin)
  (let ((right (new-label "ASHR")) (done (new-label "ASH")))
    (emit '(sar :rcx 1) '(test :rcx :rcx) `(jl ,right)
          '(shl :rax :cl) `(jmp ,done)
          `(:label ,right) '(mov :r8 :rcx) '(xor :ecx :ecx) '(sub :rcx :r8) '(sar :rax :cl) '(and :rax -2)
          `(:label ,done)))
  (pa-end) (single ctx))

;;; objects

(defun cg-index-check (object-register index-register)
  "Traps unless INDEX-REGISTER is a fixnum below the length of the vector-shaped object."
  (let ((ok (new-label "IDXOK")))
    (check-fixnum index-register)
    (emit `(cmp ,index-register (@ (+ ,object-register ,(- 8 djos-constants:+other-lowtag+)))) `(jb ,ok))
    (emit `(mov :rax ,index-register))
    (type-error-trap (check-type-code :index))
    (emit `(:label ,ok))))

(defprim svref (2) (args ctx)
  (cg-args args)
  (check-widetag (djos-constants:widetag :simple-vector) :simple-vector)
  (cg-index-check :rax :rcx)
  (emit `(mov :rax (@ (+ :rax (* :rcx 4) ,(element-offset 0)))))
  (single ctx))

(defprim djos-system::%svset (3) (args ctx)
  (cg-args args)
  (check-widetag (djos-constants:widetag :simple-vector) :simple-vector)
  (cg-index-check :rax :rcx)
  (pa-begin)
  (emit `(lea :r8 (@ (+ :rax (* :rcx 4) ,(element-offset 0))))
        '(mov (@ :r8) :r9)
        '(shr :r8 9) '(mov :byte (@ (+ :r12 :r8)) 0)
        '(mov :rax :r9))
  (pa-end)
  (single ctx))

(defprim djos-system::%make-vector (1) (args ctx)
  (cg-args args) (check-fixnum :rax) (emit '(call :generic-vector-alloc)) (single ctx))

(defprim djos-system::%vector-length (1) (args ctx)
  (cg-args args) (emit `(mov :rax (@ (+ :rax ,(- 8 djos-constants:+other-lowtag+))))) (single ctx))

(defprim djos-system::%object-ref (2) (args ctx)
  (cg-args args) (pa-begin)
  (emit '(and :rax -16) `(mov :rax (@ (+ :rax (* :rcx 4) 16))))
  (pa-end) (single ctx))

(defprim djos-system::%object-set (3) (args ctx)
  (cg-args args) (pa-begin)
  (emit '(and :rax -16) `(lea :r8 (@ (+ :rax (* :rcx 4) 16)))
        '(mov (@ :r8) :r9)
        '(shr :r8 9) '(mov :byte (@ (+ :r12 :r8)) 0)
        '(mov :rax :r9))
  (pa-end) (single ctx))

(defprim djos-system::%object-length (1) (args ctx)
  (cg-args args) (pa-begin) (emit '(and :rax -16) '(mov :rax (@ (+ :rax 8)))) (pa-end) (single ctx))

(defprim djos-system::%make-object (2) (args ctx)
  ;; (%make-object widetag length): a vector-shaped object with the other-pointer lowtag
  (cg-args args)
  (emit '(push :rax) '(mov :rax :rcx) '(call :generic-vector-alloc)
        '(pop :rcx) '(sar :rcx 1)
        `(mov (@ (+ :rax ,(- djos-constants:+other-lowtag+))) :rcx))
  (single ctx))

(defprim djos-system::%make-instance-object (1) (args ctx)
  (cg-args args)
  (emit '(call :generic-vector-alloc)
        `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :instance)))
  (single ctx))

(defprim djos-system::%set-widetag (2) (args ctx)
  (cg-args args) (pa-begin)
  (emit '(sar :rcx 1) '(mov :r8 :rax) '(and :r8 -16) '(mov (@ :r8) :cl))
  (pa-end) (single ctx))

;;; Funcallable instances (RUNTIME.md 2.1): closures whose entry is CLC-FIN-TRAMPOLINE.  Element 1 is
;;; the unit's constants, as in every closure; 2 the instance function, 3 the class, 4 the slot
;;; vector, 5 the slot-name vector (the last three as a standard instance's elements 0-2).

(defconstant +fin-length+ 6)

(defprim djos-system::%make-funcallable-instance (0) (args ctx)
  (emit `(mov :eax ,(fixnum-value +fin-length+))
        '(call :generic-vector-alloc)
        `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,+closure-widetag+)
        '(lea :rcx (@ :clc-fin-trampoline))
        `(mov (@ (+ :rax ,(element-offset 0))) :rcx)
        `(mov :rcx ,(slot 2))
        `(mov (@ (+ :rax ,(element-offset 1))) :rcx))
  (do ((k 2 (1+ k))) ((>= k +fin-length+))
    (emit `(mov :qword (@ (+ :rax ,(element-offset k))) ,+nil+)))
  (emit `(sub :rax ,(- djos-constants:+other-lowtag+ djos-constants:+fun-lowtag+)))
  (single ctx))

(defprim djos-system::%funcallable-instance-p (1) (args ctx)
  (cg-args args)
  (let ((no (new-label "NOTFIN")) (done (new-label "FINP")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+fun-lowtag+) `(jne ,no)
          `(mov :r8 (@ (+ :rax ,(fun-element-offset 0))))
          '(lea :r9 (@ :clc-fin-trampoline))
          '(cmp :r8 :r9) `(jne ,no)
          `(mov :eax ,+t+) `(jmp ,done)
          `(:label ,no) `(mov :eax ,+nil+) `(:label ,done)))
  (single ctx))

(defprim djos-system::%make-closure-object (2) (args ctx)
  ;; (%make-closure-object template length) copies the entry and constants of TEMPLATE
  (cg-args args)
  (emit '(push :rax) '(mov :rax :rcx) '(call :generic-vector-alloc) '(pop :rcx)
        `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,+closure-widetag+)
        `(mov :r8 (@ (+ :rcx ,(fun-element-offset 0)))) `(mov (@ (+ :rax ,(element-offset 0))) :r8)
        `(mov :r8 (@ (+ :rcx ,(fun-element-offset 1)))) `(mov (@ (+ :rax ,(element-offset 1))) :r8)
        `(sub :rax ,(- djos-constants:+other-lowtag+ djos-constants:+fun-lowtag+)))
  (single ctx))

;;; strings and characters (simple-base-string: header, length, bytes)

(defprim djos-system::%make-string (1) (args ctx)
  (cg-args args) (check-fixnum :rax) (emit '(call :generic-string-alloc)) (single ctx))

(defprim djos-system::%string-length (1) (args ctx)
  (cg-args args) (emit `(mov :rax (@ (+ :rax ,(- 8 djos-constants:+other-lowtag+))))) (single ctx))

;;; A simple string is a SIMPLE-BASE-STRING (header, length, a byte per character, codes below 256)
;;; or a SIMPLE-CHARACTER-STRING (header, length, a word per character: the character itself, an
;;; immediate the collector passes over).

(defun check-simple-string ()
  "Traps unless RAX is a simple string of either kind; leaves its widetag in R8D."
  (let ((bad (new-label "STRBAD")) (ok (new-label "STROK")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,bad)
          `(mov :r8 (@ (+ :rax ,(- djos-constants:+other-lowtag+)))) '(and :r8d 255)
          `(cmp :r8d ,(djos-constants:widetag :simple-base-string)) `(je ,ok)
          `(cmp :r8d ,(djos-constants:widetag :simple-character-string)) `(je ,ok)
          `(:label ,bad))
    (type-error-trap (check-type-code :simple-string))
    (emit `(:label ,ok))))

(defprim schar (2) (args ctx)
  (cg-args args)
  (check-simple-string)
  (cg-index-check :rax :rcx)
  (let ((wide (new-label "WIDECHAR")) (done (new-label "SCHAR")))
    (emit `(cmp :r8d ,(djos-constants:widetag :simple-character-string)) `(je ,wide)
          '(sar :rcx 1) `(mov :al (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+)))) '(movzx :eax :al)
          '(shl :eax 8) `(or :eax ,(djos-constants:widetag :character)) `(jmp ,done)
          `(:label ,wide) `(mov :rax (@ (+ :rax (* :rcx 4) ,(element-offset 0))))
          `(:label ,done)))
  (single ctx))

(defprim djos-system::%set-schar (3) (args ctx)
  (cg-args args)
  (check-simple-string)
  (cg-index-check :rax :rcx)
  (let ((wide (new-label "WIDESET")) (done (new-label "SETSCHAR")) (ok (new-label "BASEOK")) (charok (new-label "CHAROK")))
    ;; the new value must be a character; a base string takes only codes below 256
    (emit `(cmp :r9b ,(djos-constants:widetag :character)) `(je ,charok) '(mov :rax :r9))
    (type-error-trap (check-type-code :character))
    (emit `(:label ,charok)
          `(cmp :r8d ,(djos-constants:widetag :simple-character-string)) `(je ,wide)
          '(mov :r8 :r9) '(shr :r8 8) '(cmp :r8 256) `(jb ,ok) '(mov :rax :r9))
    (type-error-trap (check-type-code :base-char))
    (emit `(:label ,ok)
          '(sar :rcx 1) `(mov (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+))) :r8b) `(jmp ,done)
          `(:label ,wide) `(mov (@ (+ :rax (* :rcx 4) ,(element-offset 0))) :r9)
          `(:label ,done) '(mov :rax :r9)))
  (single ctx))

;;; Octet vectors (SIMPLE-ARRAY-UNSIGNED-BYTE-8: header, length, a byte per element, laid out as a
;;; simple-base-string, which the collector treats alike): the data of (UNSIGNED-BYTE 8) arrays.

(defun check-octets ()
  "Traps unless RAX is an octet vector."
  (let ((bad (new-label "OCTBAD")) (ok (new-label "OCTOK")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,bad)
          `(mov :r8 (@ (+ :rax ,(- djos-constants:+other-lowtag+)))) '(and :r8d 255)
          `(cmp :r8d ,(djos-constants:widetag :simple-array-unsigned-byte-8)) `(je ,ok)
          `(:label ,bad))
    (type-error-trap (check-type-code :octets))
    (emit `(:label ,ok))))

(defprim djos-system::%make-octets (1) (args ctx)
  ;; N zeroed bytes: the string allocator's object, relabelled (the collector sizes both alike)
  (cg-args args) (check-fixnum :rax) (emit '(call :generic-string-alloc)
                                           `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+)))
                                                 ,(djos-constants:widetag :simple-array-unsigned-byte-8)))
  (single ctx))

(defprim djos-system::%octet-ref (2) (args ctx)
  (cg-args args)
  (check-octets)
  (cg-index-check :rax :rcx)
  (emit '(sar :rcx 1) `(mov :al (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+)))) '(movzx :eax :al) '(shl :eax 1))
  (single ctx))

(defprim djos-system::%octet-set (3) (args ctx)
  (cg-args args)
  (check-octets)
  (cg-index-check :rax :rcx)
  (let ((ok (new-label "OCTETOK")) (bad (new-label "OCTETBAD")))
    ;; the new value must be a fixnum from 0 to 255 (510 tagged; negative ones compare above)
    (emit '(test :r9b 1) `(jne ,bad) '(cmp :r9 510) `(jbe ,ok) `(:label ,bad) '(mov :rax :r9))
    (type-error-trap (check-type-code :octet))
    (emit `(:label ,ok) '(mov :r8 :r9) '(shr :r8 1) '(sar :rcx 1)
          `(mov (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+))) :r8b) '(mov :rax :r9)))
  (single ctx))

(defprim char-code (1) (args ctx)
  (cg-args args)
  (let ((ok (new-label "CHOK")))
    (emit `(cmp :al ,(djos-constants:widetag :character)) `(je ,ok))
    (type-error-trap (check-type-code :character))
    (emit `(:label ,ok) '(shr :rax 7) '(and :eax -2)))
  (single ctx))

(defprim code-char (1) (args ctx)
  (cg-args args) (check-fixnum :rax)
  ;; a code from CHAR-CODE-LIMIT up (or negative: unsigned compare) names no character
  (let ((none (new-label "NOCHAR")) (done (new-label "CODECHAR")))
    (emit `(cmp :rax ,(fixnum-value #x110000)) `(jae ,none)
          '(shl :rax 7) `(or :eax ,(djos-constants:widetag :character)) `(jmp ,done)
          `(:label ,none) `(mov :eax ,+nil+) `(:label ,done)))
  (single ctx))

(defprim djos-system::%write-char (1) (args ctx)
  (cg-args args)
  (emit '(push :rax) '(shr :rax 7) '(and :eax -2) '(call :generic-write-char) '(pop :rax))
  (single ctx))

;;; static roots and markers

(defprim djos-system::%static-ref (1) (args ctx)
  (cg-args args)
  (emit `(mov :r8 ,(djos-constants:static-address :roots)) '(mov :rax (@ (+ :r8 (* :rax 4)))))
  (single ctx))

(defprim djos-system::%static-set (2) (args ctx)
  (cg-args args)
  (emit `(mov :r8 ,(djos-constants:static-address :roots)) '(mov (@ (+ :r8 (* :rax 4))) :rcx) '(mov :rax :rcx))
  (single ctx))

(defprim djos-system::%unbound-marker (0) (args ctx)
  (emit `(mov :eax ,+unbound+)) (single ctx))

;;; arguments (inside a lambda's own frame: argument K is at RBP + 8 + 4*nargs(fixnum) - 8K)

(defprim djos-system::%nargs (0) (args ctx)
  (emit `(mov :rax ,(slot 1))) (single ctx))

(defprim djos-system::%arg (1) (args ctx)
  (let ((k (const-node-value (first args))))
    (emit `(mov :rcx ,(slot 1))
          `(mov :rax (@ (+ :rbp (* :rcx 4) ,(- 8 (* 8 k)))))))
  (single ctx))

(defprim djos-system::%arg-supplied-p (1) (args ctx)
  (let ((k (const-node-value (first args))))
    (emit `(cmp :qword ,(slot 1) ,(fixnum-value k)))
    (boolean-result 'jg))
  (single ctx))

(defprim djos-system::%rest-list (1) (args ctx)
  (let* ((start (const-node-value (first args)))
         (acc (new-slot)) (k (new-slot))
         (loop (new-label "REST")) (done (new-label "RESTDONE")))
    (emit `(mov :qword ,(slot acc) ,+nil+)
          `(mov :rax ,(slot 1)) `(mov ,(slot k) :rax)
          `(:label ,loop)
          `(mov :rax ,(slot k)) `(cmp :rax ,(fixnum-value start)) `(jle ,done)
          '(sub :rax 2) `(mov ,(slot k) :rax)
          `(mov :rcx ,(slot 1)) '(lea :r8 (@ (+ :rbp (* :rcx 4) 8)))
          '(shl :rax 2) '(sub :r8 :rax) '(mov :rax (@ :r8))
          `(mov :rcx ,(slot acc)))
    (emit-cons)
    (emit `(mov ,(slot acc) :rax) `(jmp ,loop)
          `(:label ,done) `(mov :rax ,(slot acc))))
  (single ctx))

;;; multiple values

(defprim values (0 nil) (args ctx)
  (case ctx
    (:mv (case (length args)
           (0 (emit `(mov :eax ,+nil+) '(xor :ecx :ecx)))
           (1 (cg (first args) :value) (emit '(mov :ecx 2)))
           (t (when (> (length args) +values-limit+) (error "Too many values"))
            (push-arguments args)
            (do ((k (1- (length args)) (1- k))) ((< k 0))
              (pop-reg :r8) (emit `(mov ,(buffer-operand k) :r8)))
            (emit `(mov :rax ,(buffer-operand 0)) `(mov :ecx ,(fixnum-value (length args)))))))
    (t (if args
           (progn (cg (first args) :value)
                  (when (rest args)
                    (push-rax)
                    (dolist (a (rest args)) (cg a :effect))
                    (pop-reg :rax)))
           (emit `(mov :eax ,+nil+))))))

(defprim djos-system::%values-list (1) (args ctx)
  ;; the elements of a proper list as multiple values (at most MULTIPLE-VALUES-LIMIT)
  (cg-args args)
  (let ((loop (new-label "VL")) (done (new-label "VLDONE")) (single-label (new-label "VLONE")))
    (emit '(xor :ecx :ecx) `(lea :r11 (@ (+ :r13 ,+values-offset+)))
          `(:label ,loop) `(cmp :rax ,+nil+) `(je ,done)
          '(mov :r8 (@ (+ :rax -7))) '(mov (@ (+ :r11 (* :rcx 4))) :r8)
          '(mov :rax (@ (+ :rax 1))) '(add :rcx 2)
          `(cmp :rcx ,(fixnum-value +values-limit+)) `(jb ,loop)
          `(:label ,done)
          `(mov :eax ,+nil+) '(test :rcx :rcx) `(je ,single-label)
          '(mov :rax (@ :r11))
          `(:label ,single-label)))
  (unless (eq ctx :mv) nil))

;;; raw calls (to raw functions, which need no closure)

(defprim djos-system::%raw-call (1 nil) (args ctx)
  (let ((name (const-node-value (first args))) (n (length (rest args))))
    (push-arguments (rest args))
    (emit '(xor :eax :eax) `(mov :ecx ,(fixnum-value n)) `(call ,(raw-label name)) '(mov :rax :rdx))
    (decf *depth* n)
    (set-rsp *base* *depth*)
    (single ctx)))

;;; %lap: inline LAP (D94; the spec is checked by LAP-SPEC, clc-convert.lisp)

(defun lap-rename-labels (instructions)
  "INSTRUCTIONS with each label they define, and every reference to it, renamed for this emission:
inlining and macros may emit one %LAP form more than once in a unit."
  (let ((renames '()))
    (dolist (instruction instructions)
      (when (and (consp instruction) (eq (car instruction) :label))
        (push (cons (second instruction) (new-label "LAP")) renames)))
    (labels ((walk (x)
               (cond ((consp x) (cons (walk (car x)) (walk (cdr x))))
                     ((and (keywordp x) (assoc x renames)) (cdr (assoc x renames)))
                     (t x))))
      (if renames (mapcar #'walk instructions) instructions))))

(defprim djos-system::%lap (1 nil) (args ctx)
  (destructuring-bind (inputs output raw pa instructions) (const-node-value (first args))
    ;; the inputs left to right, all but the last pushed; then each into its register
    (do ((rest (rest args) (cdr rest))) ((atom rest))
      (cg (car rest) :value)
      (when (cdr rest) (push-rax)))
    (when pa (pa-begin))
    (when inputs
      (let* ((registers (mapcar #'first inputs)) (last-register (car (last registers))))
        (unless (eq last-register :rax) (emit `(mov ,last-register :rax)))
        (dolist (register (reverse (butlast registers))) (pop-reg register))))
    (dolist (input inputs)
      (when (second input) (emit `(sar ,(first input) 1))))
    (emit-list (lap-rename-labels instructions))
    (when output
      (when raw (emit `(shl ,output 1)))
      (unless (eq output :rax) (emit `(mov :rax ,output))))
    (when pa (pa-end))
    (unless output (emit `(mov :eax ,+nil+)))
    (single ctx)))

;;; (%apply function list): calls FUNCTION with the elements of LIST as its arguments

(defprim djos-system::%apply (2) (args ctx) (cg-apply args ctx))

(defun cg-apply (args ctx &optional tail)
  (let ((count (new-slot)) (outer-base *base*) (outer-depth *depth*)
        (loop (new-label "APPLY")) (done (new-label "APPLYDONE")))
    (cg-args args)
    (emit '(push :rax))
    (incf *depth*)
    (emit `(mov :qword ,(slot count) 0)
          `(:label ,loop) `(cmp :rcx ,+nil+) `(je ,done)
          '(mov :r8 (@ (+ :rcx -7))) '(push :r8)
          '(mov :rcx (@ (+ :rcx 1)))
          `(add :qword ,(slot count) 2) `(jmp ,loop)
          `(:label ,done)
          `(mov :r8 ,(slot count))
          '(mov :rax (@ (+ :rsp (* :r8 4)))))
    (check-function-in-rax)
    (emit `(mov :rcx ,(slot count)))
    (if tail
        (emit-tail-call-counted)
        (progn (emit `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
               (set-rsp outer-base outer-depth)))
    (setf *depth* outer-depth)
    (unless (eq ctx :mv) nil)))

;;; symbols' cells

(defprim symbol-value (1) (args ctx)
  ;; NIL and T are constants whose value is themselves
  (cg-args args)
  (let ((self (new-label "SELF")) (ok (new-label "BOUND")) (done (new-label "SV")))
    (emit `(cmp :rax ,+nil+) `(je ,done) `(cmp :rax ,+t+) `(je ,done))
    (check-widetag +symbol-widetag+ :symbol)
    (emit '(mov :r9 :rax) '(call :clc-special-ref) `(cmp :rax ,+unbound+) `(jne ,ok)
          '(mov :rax :r9) '(call :clc-unbound-variable) `(:label ,ok) `(:label ,self) `(:label ,done)))
  (single ctx))

(defprim djos-system::%symbol-dynamic-value (1) (args ctx)
  ;; a heap symbol's value in this thread (its binding, else its global value), the unbound marker
  ;; included
  (cg-args args)
  (emit '(call :clc-special-ref))
  (single ctx))

(defprim djos-system::%set-symbol-dynamic-value (2) (args ctx)
  ;; sets a heap symbol's value in this thread: its binding if it has one, else its global value
  (cg-args args)
  (emit '(call :clc-special-set) '(mov :rax :rcx))
  (single ctx))

(defprim djos-system::%symbol-ref (2) (args ctx)
  ;; (%symbol-ref symbol k): raw access to slot K of a heap symbol
  (cg-args args)
  (emit '(mov :rax (@ (+ :rax (* :rcx 4) 1))))
  (single ctx))

(defprim djos-system::%symbol-set (3) (args ctx)
  (cg-args args) (pa-begin)
  (emit '(lea :r8 (@ (+ :rax (* :rcx 4) 1))) '(mov (@ :r8) :r9)
        '(shr :r8 9) '(mov :byte (@ (+ :r12 :r8)) 0) '(mov :rax :r9))
  (pa-end) (single ctx))

(defprim djos-system::%halt (0) (args ctx)
  (emit '(jmp :generic-abort)))

;;; ------------------------------------------------------------------------------------------
;;; Floats (D38).  A single-float is an immediate: its IEEE bits in the high half, the
;;; SINGLE-FLOAT widetag in the low byte.  A double-float is an other-pointer object with the
;;; DOUBLE-FLOAT widetag and two elements, the high and low 32 bits of its IEEE bits as fixnums,
;;; so that the collector, which scans every word, never sees raw bits.  These primitives are
;;; internal: the Lisp runtime checks the types before using them.

(defun emit-load-double (register xmm)
  "XMM = the double-float in REGISTER (clobbers R8 and RBX)."
  (emit `(mov :r8 (@ (+ ,register ,(element-offset 0)))) '(sar :r8 1) '(shl :r8 32)
        `(mov :rbx (@ (+ ,register ,(element-offset 1)))) '(sar :rbx 1) '(mov :ebx :ebx)
        '(or :r8 :rbx) `(movq ,xmm :r8)))

(defun emit-box-double ()
  "RAX = a new double-float holding XMM0."
  (emit '(movq :rcx :xmm0)
        '(mov :rdx :rcx) '(shr :rdx 32) '(shl :rdx 1)
        '(mov :edi :ecx) '(shl :rdi 1)
        '(mov :eax 4) '(call :generic-vector-alloc)
        `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :double-float))
        `(mov (@ (+ :rax ,(element-offset 0))) :rdx)
        `(mov (@ (+ :rax ,(element-offset 1))) :rdi)))

(macrolet ((define-double-op (name instruction)
             `(defprim ,name (2) (args ctx)
                (cg-args args)
                (pa-begin)
                (emit-load-double :rax :xmm0)
                (emit-load-double :rcx :xmm1)
                (emit '(,instruction :xmm0 :xmm1))
                (emit-box-double)
                (pa-end)
                (single ctx))))
  (define-double-op djos-system::%d+ addsd)
  (define-double-op djos-system::%d- subsd)
  (define-double-op djos-system::%d* mulsd)
  (define-double-op djos-system::%d/ divsd))

(defprim djos-system::%dsqrt (1) (args ctx)
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm1) (emit '(sqrtsd :xmm0 :xmm1)) (emit-box-double) (pa-end)
  (single ctx))

(defprim djos-system::%d< (2) (args ctx)
  ;; ordered and a < b: compare b with a, "above"
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm0) (emit-load-double :rcx :xmm1)
  (emit '(ucomisd :xmm1 :xmm0)) (boolean-result 'ja) (pa-end) (single ctx))

(defprim djos-system::%d= (2) (args ctx)
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm0) (emit-load-double :rcx :xmm1)
  (let ((ordered (new-label "ORDERED")))
    ;; unordered (NaN) sets ZF and PF: clear ZF in that case
    (emit '(ucomisd :xmm0 :xmm1) `(jnp ,ordered) '(test :rsp :rsp) `(:label ,ordered)))
  (boolean-result 'je) (pa-end) (single ctx))

(defprim djos-system::%fixnum-to-double (1) (args ctx)
  (cg-args args) (pa-begin) (emit '(sar :rax 1) '(cvtsi2sd :xmm0 :rax)) (emit-box-double) (pa-end) (single ctx))

(defprim djos-system::%double-to-fixnum (1) (args ctx)
  ;; truncates; the caller makes sure the result fits a fixnum
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm0) (emit '(cvttsd2si :rax :xmm0) '(shl :rax 1)) (pa-end)
  (single ctx))

(defprim djos-system::%double-to-single (1) (args ctx)
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm1)
  (emit '(cvtsd2ss :xmm0 :xmm1) '(movd :eax :xmm0) '(shl :rax 32) `(or :rax ,(djos-constants:widetag :single-float)))
  (pa-end)
  (single ctx))

(defprim djos-system::%single-to-double (1) (args ctx)
  (cg-args args)
  (pa-begin)
  (emit '(shr :rax 32) '(movd :xmm1 :eax) '(cvtss2sd :xmm0 :xmm1))
  (emit-box-double) (pa-end) (single ctx))

(defprim djos-system::%single-bits (1) (args ctx)
  ;; the IEEE bits of a single-float, as a non-negative fixnum
  (cg-args args) (pa-begin) (emit '(shr :rax 32) '(shl :rax 1)) (pa-end) (single ctx))

(defprim djos-system::%make-single (1) (args ctx)
  (cg-args args) (pa-begin) (emit '(shr :rax 1) '(shl :rax 32) `(or :rax ,(djos-constants:widetag :single-float))) (pa-end) (single ctx))

(defprim djos-system::%single-float-p (1) (args ctx)
  (cg-predicate args ctx (lambda () (emit `(cmp :al ,(djos-constants:widetag :single-float))))))

(defprim djos-system::%address (1) (args ctx)
  ;; the object's current address bits as a fixnum: valid only until the next collection
  (cg-args args) (emit '(shl :rax 1)) (single ctx))

(defprim djos-system::%gc-count (0) (args ctx)
  ;; the kernel's collection count (GC state block + 56)
  (emit `(mov :r8 ,(+ djos-constants:+static-base+ 128 56)) '(mov :rax (@ :r8)) '(shl :rax 1))
  (single ctx))

;;; System access for the run-time linker and the initrd (D42): raw memory, the kernel's DMA pool,
;;; its name resolution and boot information block, and calls of raw code.  Addresses and bytes are
;;; fixnums.  The kernel services may clobber every register but RBP, RSP and R12-R15, and the
;;; generated code keeps nothing in registers across a primitive.

(defprim djos-system::%mem-ref8 (1) (args ctx)
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :al (@ :rax)) '(movzx :eax :al) '(shl :eax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set8 (2) (args ctx)
  ;; (%mem-set8 address byte): stores the low byte of BYTE; returns BYTE
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :r8 :rcx) '(sar :r8 1) '(mov (@ :rax) :r8b) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%mem-ref16 (1) (args ctx)
  ;; the unsigned 16-bit word at the address, read in one access (device registers)
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :ax (@ :rax)) '(and :eax #xFFFF) '(shl :eax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set16 (2) (args ctx)
  ;; (%mem-set16 address word): stores the low 16 bits of WORD in one access; returns WORD
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :rdx :rcx) '(sar :rdx 1) '(mov (@ :rax) :dx) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%mem-ref32 (1) (args ctx)
  ;; the unsigned 32-bit word at the address
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :eax (@ :rax)) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set32 (2) (args ctx)
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :r8 :rcx) '(sar :r8 1) '(mov (@ :rax) :r8d) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%dma-allocate (1) (args ctx)
  ;; a zeroed, page-aligned block of the DMA pool of at least N bytes; 0 when the pool is exhausted
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-dma-allocate) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%map-mmio (2) (args ctx)
  ;; (%map-mmio address length): maps the physical window uncached at its own address (kernel export
  ;; GENERIC-MAP-MMIO); returns ADDRESS
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(call :generic-map-mmio) '(shl :rax 1))
  (pa-end) (single ctx))

;;; Memory regions (D70; OS.md 9.1): kernel exports GENERIC-REGION-MAP, -PROTECT, -UNMAP and -QUERY.
;;; Addresses are page-aligned addresses in the region window; a protection is bit 0 read, 1 write,
;;; 2 execute (bit 3 uncached, when mapping).

(defprim djos-system::%region-base (0) (args ctx)
  ;; the region window's first address (constants.lisp +REGION-BASE+)
  (emit `(mov :rax ,(fixnum-value djos-constants:+region-base+)))
  (single ctx))

(defprim djos-system::%region-window-bytes (0) (args ctx)
  (emit `(mov :rax ,(fixnum-value djos-constants:+region-window-bytes+)))
  (single ctx))

(defprim djos-system::%region-map (4) (args ctx)
  ;; (%region-map address pages protection physical): maps PAGES pages from ADDRESS to the physical
  ;; memory at PHYSICAL, or to zeroed frames of the boot heap when PHYSICAL is -1; the pages mapped
  ;; (fewer when one is mapped already or memory runs out)
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(sar :r10 1) '(call :generic-region-map) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%region-protect (3) (args ctx)
  ;; (%region-protect address pages protection): the pages changed (up to the first unmapped one);
  ;; every CPU's TLB is shot down before it returns
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(call :generic-region-protect) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%region-unmap (2) (args ctx)
  ;; (%region-unmap address pages): the pages unmapped; frames of the boot heap go back to its pool
  ;; after every CPU's TLB is shot down
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(call :generic-region-unmap) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%region-query (1) (args ctx)
  ;; (%region-query address): the page's physical address plus bit 0 readable, 1 writable, 2
  ;; executable, 3 uncached, 4 a frame of the pool; -1 when no region maps it
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-region-query) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%resolve-name (1) (args ctx)
  ;; the address of the kernel export or linked member function named by the NUL-terminated string
  ;; at the address, or 0
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-resolve-name) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%kernel-crc32 (2) (args ctx)
  ;; (%kernel-crc32 address count): the CRC-32 (reflected, #xEDB88320) of COUNT bytes of memory at the
  ;; address, by the kernel's routine (export GENERIC-CRC32: RSI bytes, RCX count; EAX; it also
  ;; clobbers RDX and R8, and RDX/RSI may hold this function's arguments: saved around it)
  (cg-args args) (pa-begin)
  (emit '(push :rdx) '(push :rsi) '(push :r8)
        '(sar :rax 1) '(sar :rcx 1) '(mov :rsi :rax) '(call :generic-crc32) '(shl :rax 1)
        '(pop :r8) '(pop :rsi) '(pop :rdx))
  (pa-end) (single ctx))

(defprim djos-system::%octets-crc32 (3) (args ctx)
  ;; (%octets-crc32 octets start end): the CRC-32 of the octet vector's bytes START below END, by the
  ;; kernel's routine; the caller checks 0 <= START <= END <= length.  The data address is an
  ;; interior pointer: one pseudo-atomic section from taking it to the end of the call.
  (cg-args args)
  (check-octets)
  (pa-begin)
  (emit '(push :rdx) '(push :rsi) '(push :r8)   ; the routine clobbers them (see %KERNEL-CRC32)
        '(sar :rcx 1) '(sar :r9 1) '(sub :r9 :rcx)
        `(lea :rsi (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+))))
        '(mov :rcx :r9) '(call :generic-crc32) '(shl :rax 1)
        '(pop :r8) '(pop :rsi) '(pop :rdx))
  (pa-end) (single ctx))

(defprim djos-system::%console-font (0) (args ctx)
  ;; the address of the kernel's 8x16 font (kernel export GENERIC-CONSOLE-FONT, D82): 16 bytes a
  ;; glyph, top row first, bit 7 the leftmost pixel
  (emit '(call :generic-console-font) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%runlight (1) (args ctx)
  ;; (%runlight state): the running thread's runlight state (0 user, 2 I/O; D83), shown at once
  ;; (kernel export GENERIC-RUNLIGHT); returns the old one
  (cg-args args)
  (emit '(sar :rax 1) '(call :generic-runlight) '(shl :rax 1))
  (single ctx))

;;; Pixels (D82): 32-bit stores into an octet vector, and copies from one to memory outside the
;;; heap (a framebuffer).  The caller checks the bounds; the data address is an interior pointer, so
;;; each loop is one pseudo-atomic section.

(defprim djos-system::%octets-fill32 (4) (args ctx)
  ;; (%octets-fill32 octets start count value): VALUE's low 32 bits at byte START, COUNT times
  (cg-args args)
  (check-octets)
  (let ((loop (new-label "FILL")) (done (new-label "FILLED")))
    (pa-begin)
    (emit '(sar :rcx 1) '(sar :r9 1) '(sar :r10 1)
          `(lea :r8 (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+))))
          '(test :r9 :r9) `(je ,done)
          `(:label ,loop)
          '(mov (@ :r8) :r10d) '(add :r8 4) '(sub :r9 1) `(jne ,loop)
          `(:label ,done)
          `(mov :eax ,+nil+))
    (pa-end))
  (single ctx))

(defprim djos-system::%octets-to-memory (4) (args ctx)
  ;; (%octets-to-memory octets start address count): COUNT 32-bit words from byte START of the
  ;; octet vector to ADDRESS (outside the heap)
  (cg-args args)
  (check-octets)
  (let ((loop (new-label "COPY")) (done (new-label "COPIED")))
    (pa-begin)
    (emit '(sar :rcx 1) '(sar :r9 1) '(sar :r10 1)
          `(lea :r8 (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+))))
          '(test :r10 :r10) `(je ,done)
          `(:label ,loop)
          '(mov :r11d (@ :r8)) '(mov (@ :r9) :r11d) '(add :r8 4) '(add :r9 4) '(sub :r10 1) `(jne ,loop)
          `(:label ,done)
          `(mov :eax ,+nil+))
    (pa-end))
  (single ctx))

(defprim djos-system::%boot-info (0) (args ctx)
  (pa-begin)
  ;; the boot information block (kernel.lisp *BOOT-INFO*)
  (emit '(call :generic-boot-info) '(shl :rax 1))
  (pa-end) (single ctx))

;;; Threads (D45 step 4): the kernel's scheduler.  A thread's block address is a fixnum.

(defprim djos-system::%thread-create (2) (args ctx)
  ;; (%thread-create function thread-object): a new thread that calls FUNCTION with no arguments;
  ;; its block, or 0 without a scheduler or without room
  (cg-args args)
  (emit '(call :generic-thread-create) '(shl :rax 1))
  (single ctx))

;;; Ring 3 (D85, STRATEGY.md M11 step 2): address spaces, their pages and ring-3 threads.

(defprim djos-system::%address-space-create (0) (args ctx)
  ;; a new address space: the address of its PML4, or 0 (export GENERIC-ADDRESS-SPACE-CREATE)
  (emit '(call :generic-address-space-create) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%user-map (2) (args ctx)
  ;; (%user-map pml4 address): maps a zeroed page for ring 3 at ADDRESS, a page-aligned lower-half
  ;; address, unless one is mapped there; the page's frame (its identity address), or 0
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(call :generic-user-map) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%user-thread-create (4) (args ctx)
  ;; (%user-thread-create pml4 rip rsp thread): a thread in ring 3 in that address space, starting at
  ;; RIP with RSP and every other register 0, whose Lisp object is THREAD (or 0); its block, or 0
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(call :generic-user-thread-create) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%user-thread-clone (4) (args ctx)
  ;; (%user-thread-clone pml4 rsp fs-base thread), from a ring-3 thread's system call: a thread in
  ;; ring 3 that starts where the call returns to, with the caller's registers but RAX = 0, RSP (0:
  ;; the caller's) and FS-BASE (D87); its block, or 0
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(call :generic-user-thread-clone) '(shl :rax 1))
  (pa-end) (single ctx))

(defun user-copy-primitive (direction args ctx)
  (cg-args args)
  (check-octets)
  (pa-begin)
  ;; the octet vector itself, not its data's interior address: the kernel takes that once it holds
  ;; the kernel lock, since a collection may move the vector while the thread waits for it (D87)
  (emit '(mov :r8 :rax)
        '(mov :rax :rcx) '(sar :rax 1) '(mov :rcx :r9) '(sar :rcx 1) '(sar :r10 1) '(mov :r9 :r8)
        `(mov :r11d ,direction) '(call :generic-user-copy) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%user-copy-in (4) (args ctx)
  ;; (%user-copy-in octets pml4 address count): COUNT bytes of ring 3's memory at ADDRESS into the
  ;; octet vector from index 0 (the caller checks COUNT against its length); the bytes copied,
  ;; fewer when a page is not mapped for ring 3
  (user-copy-primitive 0 args ctx))

(defprim djos-system::%user-copy-out (4) (args ctx)
  ;; (%user-copy-out octets pml4 address count): the octet vector's first COUNT bytes to ring 3's
  ;; memory at ADDRESS; the bytes copied
  (user-copy-primitive 1 args ctx))

(defprim djos-system::%user-unmap (3) (args ctx)
  ;; (%user-unmap pml4 address pages): unmaps the ring-3 pages mapped in the range, their frames back
  ;; to the pool (D86); the pages unmapped
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(call :generic-user-unmap) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%user-protect (4) (args ctx)
  ;; (%user-protect pml4 address pages protection): bit 0 read, 1 write, 2 execute, 0 none, for the
  ;; pages mapped in the range (D86); the pages changed
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(sar :r10 1) '(call :generic-user-protect) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%address-space-free (1) (args ctx)
  ;; (%address-space-free pml4): every frame of an address space no thread runs in, back to the pool
  ;; (D86)
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-address-space-free) `(mov :eax ,+nil+))
  (pa-end) (single ctx))

(defprim djos-system::%address-space-fork (1) (args ctx)
  ;; (%address-space-fork pml4): a new address space sharing every page of PML4's copy-on-write
  ;; (D89), or 0 when the frame pool is empty
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-address-space-fork) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%user-unshare (2) (args ctx)
  ;; (%user-unshare pml4 address): makes the copy-on-write page at ADDRESS writable, with a frame of
  ;; its own when another address space still shares it (D89); 1, or 0 when the page is not
  ;; copy-on-write or the pool is empty
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(call :generic-user-unshare) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%frame-retain (1) (args ctx)
  ;; (%frame-retain frame): counts up a frame the page cache keeps (D93)
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-frame-retain) `(mov :eax ,+nil+))
  (pa-end) (single ctx))

(defprim djos-system::%user-map-frame (3) (args ctx)
  ;; (%user-map-frame pml4 address frame): maps the filled FRAME at ADDRESS read-only and
  ;; copy-on-write, counted up, in one entry write (D93); the frame, or 0 when a page is there
  ;; already or the pool is empty
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(mov :rdx :r9) '(call :generic-user-map-frame) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%frame-release (1) (args ctx)
  ;; (%frame-release frame): counts down a frame the page cache held (D93)
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-frame-release) `(mov :eax ,+nil+))
  (pa-end) (single ctx))

(defprim djos-system::%kernel-lock (0) (args ctx)
  ;; D96: takes the kernel lock (recursive, interrupts off while it is held); kernel export
  ;; GENERIC-KERNEL-LOCK keeps every register.  Use %WITH-KERNEL-LOCK, which releases it however
  ;; its body ends.
  (emit '(call :generic-kernel-lock) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%kernel-unlock (0) (args ctx)
  ;; D96: releases one level of the kernel lock; the outermost restores the interrupt flag
  (emit '(call :generic-kernel-unlock) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%thread-yield (0) (args ctx)
  ;; lets the other runnable threads run; NIL
  (emit '(call :generic-thread-yield) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%wait-word (3) (args ctx)
  ;; (%wait-word address value ticks): blocks the running thread until the 32-bit word at ADDRESS
  ;; (static or DMA memory) differs from VALUE or TICKS ticks pass (0: no bound); NIL.  It may
  ;; return early (kernel export GENERIC-WAIT-WORD, D47)
  (cg-args args)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(call :generic-wait-word) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%current-thread-object (0) (args ctx)
  ;; the Lisp object of the running thread (its block's LISP_THREAD), NIL until one is set
  (emit `(mov :rax ,(thread-operand +lisp-thread-offset+)))
  (single ctx))

;;; Stack frames, for the debugger's backtrace (D81).  Every CLC function opens a frame with
;;; PUSH RBP / MOV RBP,RSP and keeps its closure in the slot below the saved RBP (SLOT 0).

(defprim djos-system::%frame-pointer (0) (args ctx)
  ;; RBP, the frame of the function this is compiled into, as a fixnum
  (emit '(mov :rax :rbp) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%control-stack-high (0) (args ctx)
  ;; the top of the running thread's stack (its block's CONTROL_STACK_HIGH), as a fixnum
  (emit `(mov :rax ,(thread-operand #xA0)) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%stack-object (1) (args ctx)
  ;; the Lisp object in the stack word at ADDRESS (a fixnum); the word must hold a descriptor
  (cg-args args)
  (emit '(sar :rax 1) '(mov :rax (@ :rax)))
  (single ctx))

(defprim djos-system::%set-current-thread-object (1) (args ctx)
  ;; the block is not in the heap: no card to mark
  (cg-args args)
  (emit `(mov ,(thread-operand +lisp-thread-offset+) :rax))
  (single ctx))

(defprim djos-system::%swap-car-fixnum (2) (args ctx)
  ;; (%swap-car-fixnum cons fixnum): stores FIXNUM in the car and returns the old car, atomically
  ;; (XCHG); a fixnum needs no card mark
  (cg-args args)
  (emit '(xchg (@ (+ :rax -7)) :rcx) '(mov :rax :rcx))
  (single ctx))

(defprim djos-system::%interrupt-state (0) (args ctx)
  ;; the interrupt state block's address, a fixnum (D95: no longer a kernel export)
  (emit `(mov :rax ,(ash (djos-constants:static-address :interrupt-state) 1)))
  (single ctx))

;;; Images (D65, SAVE-RESTORE.md 9)

(defprim djos-system::%static-base (0) (args ctx)
  ;; the static space's address (constants.lisp +STATIC-BASE+): static root slots at +1024, the GC
  ;; state at +128, the boot member count at +2040 and the member table at +2048, the TLS counter at
  ;; +8192
  (emit `(mov :rax ,(fixnum-value djos-constants:+static-base+)))
  (single ctx))

(defprim djos-system::%image-snapshot (0) (args ctx)
  ;; a full collection, then the image of the heap that survived it (kernel export
  ;; GENERIC-IMAGE-SNAPSHOT, SAVE-RESTORE.md 8.3) as an octet vector, or NIL when generation 3 has no
  ;; room for it.  The kernel makes a string; it is relabelled, as %MAKE-OCTETS does.  The routine
  ;; keeps RDX, RDI and RSI, which are roots meanwhile.
  (let ((none (new-label "NOIMAGE")))
    (emit '(call :generic-image-snapshot)
          `(cmp :rax ,+nil+) `(je ,none)
          `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+)))
                ,(djos-constants:widetag :simple-array-unsigned-byte-8))
          `(:label ,none)))
  (single ctx))

(defprim djos-system::%image-install (1) (args ctx)
  ;; (%image-install address): installs the checked image whose frame 0 starts at ADDRESS (kernel
  ;; export GENERIC-IMAGE-INSTALL): its heap into generation 3, its pointers relocated, its static
  ;; roots; 0, or 1 when generation 3 has no room.  The routine clobbers RDX, RDI and RSI.
  (cg-args args) (pa-begin)
  (emit '(push :rdx) '(push :rdi) '(push :rsi)
        '(sar :rax 1) '(call :generic-image-install) '(shl :rax 1)
        '(pop :rsi) '(pop :rdi) '(pop :rdx))
  (pa-end) (single ctx))

(defprim djos-system::%call-unit-entry (1) (args ctx)
  ;; calls the entry of a linked unit (CLC-UNIT-name: it builds the constants and runs the toplevel
  ;; forms); returns the toplevel function's value
  (cg-args args)
  (emit '(sar :rax 1) '(call :rax) '(mov :rax :rdx))
  (set-rsp *base* *depth*)
  (single ctx))
