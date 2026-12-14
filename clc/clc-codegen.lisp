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
(defconstant +values-offset+ djos-constants:+values-offset+
  "Byte offset from R13 of the first descriptor in the thread's multiple-value buffer.")
(defconstant +values-limit+ djos-constants:+values-slots+
  "Number of descriptors the thread's values buffer can hold, including the primary value.")
(defconstant +tls-start+ djos-constants:+tls-start+
  "First assignable TLS index, measured in bytes from the start of a thread block.")
(defconstant +pa-offset+ (djos-constants:thread-offset :pseudo-atomic)
  "Offset from R13 of the pseudo-atomic flags: bit 0 active, bit 1 preemption deferred.")
(defconstant +lisp-thread-offset+ (djos-constants:thread-offset :lisp-thread)
  "Offset from R13 of the running thread's Lisp descriptor, initially NIL.")
(defconstant +cons-end-offset+ (djos-constants:thread-offset :cons-end)
  "CONS_END in the thread block; CONS_FREE is at offset 0, (@ :R13).")
(defconstant +tls-next-address+ (djos-constants:static-address :tls-next)
  "The next unassigned TLS index (THREADS.md 4), shared by every thread.")
(defconstant +runtime-root-slot+ (djos-constants:static-root :runtime-registry)
  "Static root slot of the runtime's package registry.")

(defconstant +tls-lock-address+ (djos-constants:static-address :tls-lock)
  "The spinlock over the TLS counter (D45 step 5); the kernel zeroes it at boot.")

(defconstant +nil+ djos-constants:+nil-descriptor+
  "Target descriptor for NIL, both the empty list and the only false value in generated tests.")
(defconstant +t+ djos-constants:+t-descriptor+
  "Target descriptor for T, emitted directly for true predicate results without a constant slot.")
(defparameter +unbound+ (djos-constants:widetag :unbound-marker)
  "Immediate marking an unbound variable, including a PROGV binding with no supplied value.")
(defparameter +no-tls+ (djos-constants:widetag :no-tls-value-marker)
  "TLS marker directing special-variable access to the global cell, distinct from +UNBOUND+.")
(defparameter +closure-widetag+ (djos-constants:widetag :closure)
  "Header tag installed in a newly allocated vector before returning it as a function pointer.")
(defparameter +symbol-widetag+ (djos-constants:widetag :symbol)
  "Low header byte identifying heap symbols independently of their TLS index.")

(defun fixnum-value (n)
  "Encode N as a target fixnum with a zero tag bit. The caller checks the signed 63-bit range."
  (* 2 n))

;;; Symbol (OBJECT-LAYOUT.md 7, as packages.lisp lays it out): value, function, plist, name, package,
;;; flags.  Element E of an other-pointer object is at descriptor + 1 + 8E.
(defun element-offset (e)
  "Byte displacement to zero-based payload word E from a tagged other-pointer, past both header words."
  (+ 1 (* 8 e)))
(defun fun-element-offset (e)
  "Byte displacement from a function descriptor to closure word E: entry 0, constants 1, then captures."
  (+ 5 (* 8 e)))

;;; ------------------------------------------------------------------------------------------
;;; Per-unit and per-function state

(defvar *code* nil
  "LAP instructions for the current function, accumulated in reverse order until its frame size is known.")
(defvar *fn* nil
  "Analyzed function being emitted. Its free-variable list determines the order of closure captures.")
(defvar *restricted-code* nil
  "Only while emitting a checked raw function whose caller excludes preemption and collection.")
(defvar *depth* nil
  "Number of stack words pushed below *BASE*, excluding the fixed slots reserved by the prologue.")
(defvar *base* nil
  "Frame slot saving the current stack base, or NIL to count from the bottom of the fixed frame.")
(defvar *unwind-entries* '()
  "Stack positions (base . depth) of the unwind entries the code being generated has pushed, innermost first.")
(defvar *nslots* nil
  "Next available frame slot. Slots 0 through 2 hold the closure, argument count and unit constants.")
(defvar *pending-fns* nil
  "Work stack of nested functions whose closures have been emitted but whose code is still needed.")
(defvar *unit-constants* nil
  "Per-unit EQL table mapping constants to zero-based slots in the shared constants vector.")
(defvar *unit-constant-list* nil
  "Constants collected for the unit's initialization code, newest slot first.")
(defvar *unit-literals* nil
  "Alist of byte strings and LAP labels for literal data in this unit, newest entry first.")
(defvar *label-counter* 0
  "Serial number incremented for each fresh LAP label, shared across the functions of a unit.")
(defvar *unit-name* "U"
  "Prefix for generated labels that distinguishes the current unit from others linked with it.")

(defun emit (&rest instructions)
  "Queue LAP forms in execution order by pushing each onto the reversed *CODE* list."
  (dolist (i instructions) (push i *code*)))
(defun emit-list (instructions)
  "Queue an existing list of LAP forms just as EMIT would, without splicing them into an argument list."
  (dolist (i instructions) (push i *code*)))

(defun new-label (prefix)
  "Intern a fresh keyword label combining the unit name, PREFIX and the next unit-wide serial number."
  (intern (format nil "~A-~A~D" *unit-name* prefix (incf *label-counter*)) "KEYWORD"))

(defun new-slot ()
  "Reserve one word in the fixed frame and return its zero-based slot number for use with SLOT."
  (prog1 *nslots* (incf *nslots*)))
(defun slot (k)
  "Return the RBP-relative LAP memory operand for frame slot K, with slot zero just below saved RBP."
  `(@ (+ :rbp ,(* -8 (1+ k)))))

(defun push-rax ()
  "Emit a push of the primary value and count the saved word toward the current stack depth."
  (emit '(push :rax)) (incf *depth*))
(defun pop-reg (reg)
  "Emit a pop into REG and remove one word from the compile-time stack depth."
  (emit `(pop ,reg)) (decf *depth*))

(defun absolute (address)
  "Construct a LAP memory operand that dereferences the fixed target ADDRESS rather than loading it."
  `(@ ,address))
(defun thread-operand (offset)
  "Construct a LAP memory operand for the current thread's field at byte OFFSET from R13."
  `(@ (+ :r13 ,offset)))

(defun fn-entry-label (fn)
  "Return FN's cached entry label, assigning a stable raw name or a fresh local label on first use."
  (or (fn-label fn)
      (setf (fn-label fn)
            (if (fn-raw fn)
                (raw-label (fn-name fn))
                (new-label (format nil "F-~A-" (let ((n (fn-name fn)))
                                                 (if (symbolp n) (remove-if-not #'alphanumericp (symbol-name n)) "LAMBDA"))))))))

(defun raw-label (name)
  "Derive the unit-independent keyword label shared by a raw function definition and its direct calls."
  (intern (format nil "CLC-RAW-~A" (symbol-name name)) "KEYWORD"))

;;; ------------------------------------------------------------------------------------------
;;; Constants

(defun single-float-descriptor (x)
  "Pack X's IEEE single bits into the high half of a target word with the single-float widetag below."
  (logior (ash (ldb (byte 32 0) #+sbcl (sb-kernel:single-float-bits x) #-sbcl (djos-system::%single-bits x)) 32)
          (djos-constants:widetag :single-float)))

(defun immediate-constant? (x)
  "Can CG-CONSTANT load X without the unit constants vector? This includes inline byte-string literals."
  (or (null x) (eq x t) (characterp x) (typep x 'single-float)
      (and (integerp x) (<= (- (expt 2 62)) x (1- (expt 2 62))))
      (and (stringp x) (every (lambda (c)
                                "Can C be encoded in a single byte of inline literal data?"
                                (< (char-code c) 256)) x))))

(defun constant-index (x)
  "Find or allocate X's slot in the unit constants vector, canonicalizing symbols to their target
identity. A raw function cannot introduce a new constant because it lacks a closure."
  (when (symbolp x) (setf x (target-symbol x)))   ; DJOS-LET:LET and CL:LET are one constant
  (or (gethash x *unit-constants*)
      (progn (when (fn-raw *fn*) (error "Raw function ~S uses the constant ~S" (fn-name *fn*) x))
             (push x *unit-constant-list*)
             (setf (gethash x *unit-constants*) (hash-table-count *unit-constants*)))))

(defun literal-label (string)
  "Return the data label for STRING, sharing one copy per unit among strings equal under STRING=."
  (or (cdr (assoc string *unit-literals* :test #'string=))
      (let ((label (new-label "STR")))
        (push (cons string label) *unit-literals*)
        label)))

(defun cg-constant (x)
  "Emit a load of X's descriptor into RAX. Use an immediate, a tagged address for an embedded
byte string, or an indexed load through the unit constants vector in frame slot 2."
  (cond ((null x) (emit `(mov :eax ,+nil+)))
        ((eq x t) (emit `(mov :eax ,+t+)))
        ((characterp x) (emit `(mov :eax ,(+ (ash (char-code x) 8) (djos-constants:widetag :character)))))
        ((typep x 'single-float) (emit `(mov :rax ,(single-float-descriptor x))))
        ((and (integerp x) (<= (- (expt 2 62)) x (1- (expt 2 62))))
         (let ((v (fixnum-value x)))
           (if (<= (- (expt 2 31)) v (1- (expt 2 31)))
               (emit `(mov :rax ,v))
               (emit `(mov :rax ,(ldb (byte 64 0) v))))))
        ((and (stringp x) (every (lambda (c)
                                  "Does C fit the byte-string layout emitted by LITERAL-DATA?"
                                  (< (char-code c) 256)) x))
         (emit `(lea :rax (@ ,(literal-label (coerce x 'simple-string))))
               `(add :rax ,djos-constants:+other-lowtag+)))
        (t (let ((k (constant-index x)))
             (emit `(mov :rax ,(slot 2))
                   `(mov :rax (@ (+ :rax ,(element-offset k)))))))))

(defun literal-data ()
  "Return LAP data directives for the unit's byte strings in first-use order. Each aligned object
includes its header, fixnum length, character bytes and at least one trailing zero byte."
  (flet ((qword-bytes (n)
           "Return the low 64 bits of N as eight bytes in target little-endian order."
           (let ((bytes '()))
             (dotimes (k 8 (nreverse bytes))
               (push (ldb (byte 8 (* 8 k)) n) bytes)))))
    (mapcan (lambda (entry)
              "Lay out the string and label in ENTRY as a complete aligned simple base string."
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
  "Find VAR's zero-based position among the current function's captures, or report a missing capture."
  (or (position var (fn-free *fn*))
      (error "Variable ~S is not available in ~S" (var-name var) (fn-name *fn*))))

(defun load-var-cell (var)
  "RAX = the slot contents of VAR as seen from the current function (the value, or its value cell)."
  (if (eq (var-owner var) *fn*)
      (emit `(mov :rax ,(slot (var-slot var))))
      (emit `(mov :rax ,(slot 0))
            `(mov :rax (@ (+ :rax ,(fun-element-offset (+ 2 (free-index var)))))))))

(defun load-var (var)
  "Emit a read of lexical VAR into RAX, following a shared cons cell's CAR for boxed variables."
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
  "Emit entry to a non-nestable pseudo-atomic region unless the restricted caller already excludes
preemption. Pair each generated path with PA-END before transferring control elsewhere."
  (unless *restricted-code*
    (emit `(or :qword ,(thread-operand +pa-offset+) 1))))

(defun pa-end ()
  "Clear the active bit and yield if preemption was deferred, preserving registers but not flags.
Like PA-BEGIN, emit nothing in restricted code."
  (unless *restricted-code*
    (let ((done (new-label "PA")))
      (emit `(and :qword ,(thread-operand +pa-offset+) -2) `(je ,done)
            '(call :generic-pa-yield) `(:label ,done)))))

(defun barriered-store (store register offset)
  "STORE (one instruction, to REGISTER + OFFSET), then the card mark, in one pseudo-atomic section."
  (pa-begin)
  (emit store)
  (card-mark register offset)
  (pa-end))

(defun card-mark (register &optional (offset 0))
  "Marks the card of the address REGISTER + OFFSET (clobbers R11)."
  (emit `(lea :r11 (@ (+ ,register ,offset)))
        '(shr :r11 #.djos-constants:+card-shift+)
        '(mov :byte (@ (+ :r12 :r11)) #.djos-constants:+card-dirty+)))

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
  "Emit allocation of a cons with CAR in RAX and CDR in RCX, returning its descriptor in RAX.
If the thread's region is full, save both roots on the stack across the allocation trap and retry."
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
  "Queue restoration of RSP to DEPTH words below BASE. RESOLVE-PSEUDO supplies the final frame size."
  (emit `(:set-rsp ,base ,depth)))

(defun resolve-pseudo (instructions nslots)
  "Expand :SET-RSP forms using NSLOTS fixed frame words or a saved dynamic base. Compute the final
address before changing RSP so an interrupt cannot overwrite live words during restoration."
  ;; RSP moves in one instruction: never above the words pushed below the base, even for one
  ;; instruction, since an interrupt's frame lands right under RSP and would overwrite them
  ;; (binding records, pushed arguments).  R11 is never live across a :SET-RSP.
  (mapcan (lambda (i)
            "Return the replacement instructions for I, wrapping unchanged instructions in a list."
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

(defun buffer-operand (k)
  "Return the LAP operand for zero-based value K in this thread's multiple-value buffer."
  `(@ (+ :r13 ,(+ +values-offset+ (* 8 k)))))

(defun single (ctx)
  "In :MV context, announce one value in RAX by setting RCX to tagged one; no buffer store is needed."
  (when (eq ctx :mv) (emit '(mov :ecx 2))))

(defun push-values-dynamically ()
  "Emit pushes in value order, reading RAX for one value and the thread buffer otherwise.
Leave the tagged count in RCX; the variable number of pushes is not tracked in *DEPTH*."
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
  "Emit removal of the six-word entry at RSP, restoring the previous chain head. Update the
compile-time stack depth and unwind positions to match the normal fall-through path."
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
  "Emit NODE for effects (:EFFECT), its primary value (:VALUE), or all values (:MV). Only :MV
can inherit tail position; nested nodes must be explicitly selected to inherit it again."
  (let ((tail (and *tail* (eq ctx :mv))) (*tail* nil))
    (cg-node node ctx tail)))

(defun ltv-cell-offset (cell)
  "Return the payload displacement for CELL in the unit constants vector, rejecting an unassigned
LOAD-TIME-VALUE cell before emitting a load or store."
  (element-offset (or (ltv-cell-index cell) (error "A load-time-value cell without a constant slot"))))

(defun cg-node (node ctx tail)
  "Dispatch an analyzed IR node to its LAP emitter. CTX selects the required values; TAIL permits
frame replacement where no cleanup is pending. Restricted global calls use raw entry labels."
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
    (:gcall (if *restricted-code*
                (cg-prim (sys "%RAW-CALL")
                         (cons (const (gcall-node-name node)) (gcall-node-args node)) ctx)
                (cg-gcall (gcall-node-name node) (gcall-node-args node) tail)))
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
  "Branch on the primary value of NODE's test, compiling both alternatives in CTX with the same
tail position. Only the NIL descriptor selects the alternative branch."
  (let ((test (if-node-test node)) (then (if-node-then node)) (else (if-node-else node)))
    (let ((else-label (new-label "ELSE")) (end (new-label "ENDIF")))
      (cg test :value)
      (emit `(cmp :rax ,+nil+) `(je ,else-label))
      (let ((*tail* tail)) (cg then ctx))
      (emit `(jmp ,end) `(:label ,else-label))
      (let ((*tail* tail)) (cg else ctx))
      (emit `(:label ,end)))))

(defun load-symbol (symbol)
  "Emit a load of SYMBOL's descriptor into RAX, not its value cell. NIL has a fixed descriptor."
  (if (null symbol) (emit `(mov :eax ,+nil+)) (cg-constant symbol)))

;;; Special variables (THREADS.md 4, D45): a symbol's binding in this thread is the TLS cell at R13 +
;;; its TLS index (the high 32 bits of its header, assigned when it is first bound); a cell holding
;;; the no-TLS-value marker, or no index, means the global value in the symbol's value cell.

(defun cg-gref (symbol)
  "Emit a special-variable read into RAX, using the current binding or global cell. Pass SYMBOL
to the unbound-variable handler if the selected cell contains the unbound marker."
  (let ((ok (new-label "BOUND")))
    (load-symbol symbol)
    (emit '(mov :r9 :rax)
          '(call :clc-special-ref)
          `(cmp :rax ,+unbound+) `(jne ,ok)
          '(mov :rax :r9)
          '(call :clc-unbound-variable)
          `(:label ,ok))))

(defun cg-gset (symbol value)
  "Compile VALUE once, store it through SYMBOL's current special binding or global cell, and
leave the assigned descriptor in RAX."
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
  "Stage parallel INITS or the values of MV-FORM in frame slots, padding missing values with NIL.
Install lexical slots, shared boxes and special bindings before BODY. Only specials require
unbinding afterward and therefore prevent BODY from inheriting TAIL."
  (let ((temps (mapcar (lambda (v)
                         "Reserve one temporary per binding, even when the variable is special."
                         (declare (ignore v)) (new-slot)) vars)))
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
                "Save INIT's primary result in TEMP before any of the parallel bindings takes effect."
                (cg init :value)
                (emit `(mov ,(slot temp) :rax)))
              inits temps))
    (let ((specials 0))
      (mapc (lambda (var temp)
              "Install VAR from TEMP, sharing the slot directly when no box or TLS binding is needed."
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
  "Queue FN for compilation and emit construction of its closure in RAX. Store the entry address,
unit constants and captures in free-list order, sharing cells for boxed variables."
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
  "Emit a function lowtag test on RAX. Send other designators to the runtime for coercion before
an indirect call, leaving the callable descriptor in RAX."
  (let ((ok (new-label "FUNOK")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+fun-lowtag+) `(je ,ok)
          '(call :clc-coerce-function)
          `(:label ,ok))))

(defun push-arguments (args)
  "Compile ARGS left to right, pushing each primary value and tracking the resulting stack depth."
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
  "Evaluate FNODE before ARGS and check its saved designator after pushing the arguments. Emit
a tail jump or an indirect call that moves the primary result to RAX and restores the stack."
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
  "Load SYMBOL's function cell into RAX and check its function lowtag. On failure, report the
original symbol to the undefined-function handler."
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
  "Compile a named call, looking up SYMBOL's current definition after evaluating ARGS. Replace
the frame for a tail call; otherwise restore RSP from the caller's saved stack position."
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

(defun cg-gfun (symbol)
  "Emit a global FUNCTION reference, returning the checked definition of SYMBOL in RAX without calling it."
  (load-global-function symbol))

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
  "Record a BLOCK's exit location and value context for RETURN-FROM. A nonlocal target requires
an unwind entry and resume label; only a purely local block can pass TAIL through to its body."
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
  "Compile RETURN-FROM in the destination block's value context. Restore the stack and jump for
a local exit, or pass the saved target identity in R8 and the result values to the unwinder."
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
  "Assign labels to TAGBODY tags and emit its statements, returning NIL on fall-through. For
nonlocal GO, install a resume point that dispatches on the tag index returned in RAX."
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
  "Emit the labels already assigned to tags in ITEMS and evaluate intervening forms for effects."
  (dolist (item items)
    (if (tag-p item)
        (emit `(:label ,(tag-label item)))
        (cg item :effect))))

(defun cg-go (node)
  "Emit GO as a local stack adjustment and branch, or unwind to the target TAGBODY with the
tag index as a single value so intervening cleanups can save and restore it."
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
  "Evaluate the catch tag and link an unwind entry around the body. Normal completion and a
matching THROW share the entry removal code, preserving results unless only effects are wanted."
  (let ((tag (catch-node-tag node)) (body (catch-node-body node)))
    (let ((resume (new-label "CATCH")) (ctx (if (eq ctx :effect) :effect :mv)))
      (cg tag :value)
      (push-unwind-entry 0 resume t)
      (cg body ctx)
      (emit `(:label ,resume))
      (pop-unwind-entry))))

(defun cg-throw (node)
  "Save the tag while compiling the result in multiple-value context, then jump to the runtime
catch search with the tag in R8 and all result values available."
  (let ((tag (throw-node-tag node)) (value (throw-node-value node)))
    (cg tag :value)
    (push-rax)
    (cg value :mv)
    (pop-reg :r8)
    (emit '(jmp :clc-throw))))

(defun cg-uwp (node ctx)
  "Compile UNWIND-PROTECT with separate normal and unwinding cleanup paths. Both save all values
across the cleanup; the latter also saves the ultimate target in order to resume unwinding."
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
  "Compile MULTIPLE-VALUE-CALL, accumulating each argument form's values and a tagged total count.
Save a new stack base before each form since earlier result counts are known only at run time."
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
  "Preserve the first form's result across the remaining effects. Save the dynamic values and
count for :MV, or just push the primary descriptor in other contexts."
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
  "Emit dynamic bindings from PROGV's symbol and value lists, using the unbound marker for missing
values. Compile the body relative to the resulting RSP, then restore the old chain and stack."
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

(defun cg-function (fn &optional (*restricted-code* nil))
  "Return complete LAP for analyzed FN, resolving stack adjustments after the body has allocated
its slots. Raw functions export their labels and need no constants vector. Restricted code also
omits stack and arity checks and relies on the caller to exclude preemption and collection."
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
        ;; D115: entered below the thread's stack limit, with the frame's slots valid: signals
        ;; CONTROL-STACK-EXHAUSTED (OS.md 4.6)
        ,@(unless *restricted-code*
            `((cmp :rsp ,(thread-operand (djos-constants:thread-offset :stack-limit)))
              (jb :clc-stack-exhausted)
              ,@(when (plusp nreq) `((cmp :rcx ,(fixnum-value nreq)) (jl :clc-arity-error)))
              ,@(unless (fn-rest-p fn) `((cmp :rcx ,(fixnum-value (+ nreq nopt))) (jg :clc-arity-error)))))
        ,@body
        (mov :rdx :rax)
        (mov :rsp :rbp)
        (pop :rbp)
        (ret)))))

;;; ------------------------------------------------------------------------------------------
;;; Primitives

(defmacro defprim (name (min &optional (max min)) (args ctx) &body body)
  "Register NAME with its accepted arity and a LAP emitter. MAX defaults to MIN; NIL allows any
number above the minimum. BODY is the emitter's lambda body, including optional documentation
and declarations. ARGS holds unevaluated IR nodes and CTX specifies the required results."
  `(setf (gethash ',name *primitives*)
         (list ,min ,max (lambda (,args ,ctx) (declare (ignorable ,args ,ctx)) ,@body))))

(defun cg-prim (name args ctx)
  "Invoke NAME's registered emitter on ARGS in CTX. Conversion has already selected the primitive
and checked that the argument count is within its declared bounds."
  (funcall (third (gethash name *primitives*)) args ctx))

(defun cg-args (args)
  "Evaluate up to four primitive arguments left to right. Save intermediate primary values on
the stack, then arrange the descriptors in RAX, RCX, R9 and R10 in argument order."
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
    (:octet . 12))
  "Expected-type keywords and their untagged runtime error codes. TYPE-ERROR-TRAP tags the code
before passing it to the unit's type-error handler.")

(defun check-type-code (name)
  "Look up the numeric expected-type code for NAME, returning NIL for an unknown keyword."
  (cdr (assoc name *type-codes*)))

(defun check-lowtag (lowtag type &optional (register :rax))
  "Compare the lowtag of RAX or RCX with LOWTAG. On mismatch pass the offending descriptor and
the code for TYPE to the runtime; on success leave the descriptor in place."
  (let ((ok (new-label "TYPEOK")))
    (emit `(mov :r8d ,(if (eq register :rax) :eax :ecx)) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,lowtag) `(je ,ok))
    (unless (eq register :rax) (emit `(mov :rax ,register)))
    (type-error-trap (check-type-code type))
    (emit `(:label ,ok))))

(defun check-fixnum (register)
  "Test bit zero of RAX or RCX and emit a fixnum type error if it is set. Preserve the tagged
operand on success so it can be used in a scaled address or arithmetic instruction."
  (let ((ok (new-label "FIXOK")))
    (emit `(test ,(if (eq register :rax) :al :cl) 1) `(je ,ok))
    (unless (eq register :rax) (emit `(mov :rax ,register)))
    (type-error-trap (check-type-code :fixnum))
    (emit `(:label ,ok))))

(defun check-widetag (widetag type &optional (register :rax))
  "Check the other-pointer lowtag before reading the header byte of REGISTER (RAX, RCX or R9).
Signal a TYPE error for a bad pointer tag or a header byte other than WIDETAG."
  (let ((bad (new-label "TYPEBAD")) (ok (new-label "TYPEOK")))
    (emit `(mov :r8d ,(if (eq register :rax) :eax (ecase register (:rcx :ecx) (:r9 :r9d)))) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,bad)
          `(cmp :byte (@ (+ ,register ,(- djos-constants:+other-lowtag+))) ,widetag) `(je ,ok)
          `(:label ,bad))
    (unless (eq register :rax) (emit `(mov :rax ,register)))
    (type-error-trap (check-type-code type))
    (emit `(:label ,ok))))

(defprim cons (2) (args ctx)
  "Evaluate the CAR and CDR in order and allocate a fresh cons, returning its list descriptor."
  (cg-args args) (emit-cons) (single ctx))

(defun cg-car-cdr (args ctx offset checked)
  "Read the cons field at byte OFFSET from the list descriptor. CHECKED preserves NIL and rejects
non-lists; unchecked callers must supply a cons."
  (cg-args args)
  (if checked
      (let ((done (new-label "CXR")))
        (emit `(cmp :rax ,+nil+) `(je ,done))
        (check-lowtag djos-constants:+list-lowtag+ :list)
        (emit `(mov :rax (@ (+ :rax ,offset))) `(:label ,done)))
      (emit `(mov :rax (@ (+ :rax ,offset)))))
  (single ctx))

(defprim car (1) (args ctx)
  "Return the first word of a cons or NIL for the empty list; reject non-lists."
  (cg-car-cdr args ctx -7 t))
(defprim cdr (1) (args ctx)
  "Return the second word of a cons or NIL for the empty list; reject non-lists."
  (cg-car-cdr args ctx 1 t))
(defprim djos-system::%car (1) (args ctx)
  "Read the CAR directly from a known cons without testing for NIL or checking its tag."
  (cg-car-cdr args ctx -7 nil))
(defprim djos-system::%cdr (1) (args ctx)
  "Read the CDR directly from a known cons without testing for NIL or checking its tag."
  (cg-car-cdr args ctx 1 nil))

(defun cg-rplac (args ctx offset)
  "Require a non-NIL cons, store the second argument at byte OFFSET with a card mark, and
return the original cons rather than the value stored."
  (cg-args args)
  (check-lowtag djos-constants:+list-lowtag+ :cons)
  (let ((ok (new-label "RPLOK")))
    (emit `(cmp :rax ,+nil+) `(jne ,ok))
    (type-error-trap (check-type-code :cons))
    (emit `(:label ,ok)))
  (barriered-store `(mov (@ (+ :rax ,offset)) :rcx) :rax offset)
  (single ctx))

(defprim rplaca (2) (args ctx)
  "Replace a cons's CAR, marking the modified card and returning the cons."
  (cg-rplac args ctx -7))
(defprim rplacd (2) (args ctx)
  "Replace a cons's CDR, marking the modified card and returning the cons."
  (cg-rplac args ctx 1))

(defprim eq (2) (args ctx)
  "Compare the complete descriptor words for identity, without dereferencing either argument."
  (cg-args args) (emit '(cmp :rax :rcx)) (boolean-result 'je) (single ctx))

(defun cg-predicate (args ctx test)
  "TEST emits code on RAX that leaves the flags for JE meaning true."
  (cg-args args) (funcall test) (boolean-result 'je) (single ctx))

(defprim null (1) (args ctx)
  "Test for the empty list by comparing the complete argument descriptor with NIL."
  (cg-predicate args ctx (lambda ()
                           "Set ZF exactly when the argument is the empty list."
                           (emit `(cmp :rax ,+nil+)))))
(defprim not (1) (args ctx)
  "Return T for NIL and NIL for every other descriptor, including fixnum zero."
  (cg-predicate args ctx (lambda ()
                           "Set ZF exactly when the argument is false."
                           (emit `(cmp :rax ,+nil+)))))
(defprim djos-system::fixnump (1) (args ctx)
  "Recognize a fixnum by its clear low bit, irrespective of the remaining lowtag bits."
  (cg-predicate args ctx (lambda ()
                           "Test the low bit without changing the descriptor in RAX."
                           (emit '(test :al 1)))))
(defprim characterp (1) (args ctx)
  "Recognize a character immediate by comparing its low byte with the character widetag."
  (cg-predicate args ctx (lambda ()
                           "Compare AL alone, ignoring the character code in higher bits."
                           (emit `(cmp :al ,(djos-constants:widetag :character))))))
(defprim functionp (1) (args ctx)
  "Test the function lowtag shared by ordinary closures and funcallable instances."
  (cg-predicate args ctx (lambda ()
                           "Discard the address bits and set ZF for a function descriptor."
                           (emit `(and :eax ,djos-constants:+lowtag-mask+)
                                 `(cmp :eax ,djos-constants:+fun-lowtag+)))))
(defprim consp (1) (args ctx)
  "Recognize conses by their list lowtag, explicitly excluding the empty list."
  (cg-args args)
  (let ((no (new-label "NOTCONS")) (done (new-label "CONSP")))
    (emit `(cmp :rax ,+nil+) `(je ,no)
          `(and :eax ,djos-constants:+lowtag-mask+) `(cmp :eax ,djos-constants:+list-lowtag+) `(jne ,no)
          `(mov :eax ,+t+) `(jmp ,done)
          `(:label ,no) `(mov :eax ,+nil+) `(:label ,done)))
  (single ctx))
(defprim listp (1) (args ctx)
  "Recognize NIL or any cons by the list lowtag without traversing the tail."
  (cg-predicate args ctx (lambda ()
                           "Compare the masked lowtag in EAX with the tag shared by NIL and conses."
                           (emit `(and :eax ,djos-constants:+lowtag-mask+)
                                 `(cmp :eax ,djos-constants:+list-lowtag+)))))
(defprim djos-system::lowtag (1) (args ctx)
  "Mask the descriptor to its lowtag bits and return their unsigned value as a fixnum."
  (cg-args args) (emit `(and :eax ,djos-constants:+lowtag-mask+) '(shl :eax 1)) (single ctx))
(defprim djos-system::other-pointer-p (1) (args ctx)
  "Test for the other-pointer lowtag without inspecting the pointed-to object's header."
  (cg-predicate args ctx (lambda ()
                           "Mask EAX to the pointer tag and set ZF for an other-pointer."
                           (emit `(and :eax ,djos-constants:+lowtag-mask+)
                                 `(cmp :eax ,djos-constants:+other-lowtag+)))))
(defprim djos-system::instancep (1) (args ctx)
  "Recognize an instance by checking the other-pointer lowtag followed by the instance widetag."
  ;; instances are other-pointers with the INSTANCE widetag (the collector moves no other lowtag)
  (cg-args args)
  (let ((no (new-label "NOTINST")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,no)
          `(cmp :byte (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :instance))
          `(:label ,no)))
  (boolean-result 'je)
  (single ctx))
(defprim djos-system::read-tsc (0) (args ctx)
  "Combine the two halves of RDTSC and return the unsigned counter divided by four as a fixnum."
  (pa-begin)
  (emit '(rdtsc) '(shl :rdx 32) '(or :rax :rdx) '(shr :rax 2) '(shl :rax 1))
  (pa-end) (single ctx))
(defprim djos-system::%cmos-read (1) (args ctx)
  "Select the requested CMOS register and read its unsigned byte from the real-time clock data port."
  (cg-args args) (pa-begin)
  (emit '(shr :eax 1) '(out #x70 :al) '(in :al #x71) '(movzx :eax :al) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::%io-in8 (1) (args ctx)
  "Read one unsigned byte from the supplied 16-bit I/O port and return a fixnum."
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(xor :eax :eax) '(in :al :dx) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::%io-out8 (2) (args ctx)
  "Write the low byte of the second argument to the specified I/O port and return the original value."
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(mov :r8 :rcx) '(mov :rax :rcx) '(shr :eax 1) '(out :dx :al) '(mov :rax :r8))
  (pa-end) (single ctx))
;;; 16- and 32-bit port I/O (PCI configuration space through ports CF8/CFC, net.lisp)
(defprim djos-system::%io-in16 (1) (args ctx)
  "Read an unsigned 16-bit word from an I/O port in one IN instruction and tag it as a fixnum."
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(xor :eax :eax) '(in :ax :dx) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::%io-out16 (2) (args ctx)
  "Write the low 16 bits of the supplied fixnum to an I/O port and return the original fixnum."
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(mov :r8 :rcx) '(mov :rax :rcx) '(shr :eax 1) '(out :dx :ax) '(mov :rax :r8))
  (pa-end) (single ctx))
(defprim djos-system::%io-in32 (1) (args ctx)
  "Read a 32-bit I/O port value, zero-extending it before conversion to a target fixnum."
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(in :eax :dx) '(shl :rax 1))
  (pa-end) (single ctx))
(defprim djos-system::%io-out32 (2) (args ctx)
  "Write the low 32 bits of the supplied fixnum to an I/O port and return the original fixnum."
  (cg-args args) (pa-begin)
  (emit '(mov :rdx :rax) '(shr :edx 1) '(mov :r8 :rcx) '(mov :rax :rcx) '(shr :rax 1) '(out :dx :eax) '(mov :rax :r8))
  (pa-end) (single ctx))
;;; Hyper-V and the console keyboards (system.lisp, DRIVERS.md 7a).  Values are fixnums: an MSR as two
;;; 32-bit halves, a hypercall's result its 16-bit status.
(defprim djos-system::%cr4 (0) (args ctx)
  "Read this CPU's CR4 control flags as a fixnum, including SMEP at bit 20 and SMAP at bit 21."
  (declare (ignore args))
  (emit '(mov :rax :cr4) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%cpuid (3) (args ctx)
  "Query CPUID for a leaf and subleaf. The third argument selects the unsigned result register:
0 for EAX, 1 for EBX, 2 for ECX or 3 for EDX."
  (cg-args args) (pa-begin)
  (let ((not-1 (new-label "CPUID")) (not-2 (new-label "CPUID")) (not-3 (new-label "CPUID")))
    (emit '(sar :rax 1) '(sar :rcx 1) '(mov :r8 :r9) '(sar :r8 1) '(cpuid)
          '(cmp :r8 1) `(jne ,not-1) '(mov :eax :ebx) `(:label ,not-1)
          '(cmp :r8 2) `(jne ,not-2) '(mov :eax :ecx) `(:label ,not-2)
          '(cmp :r8 3) `(jne ,not-3) '(mov :eax :edx) `(:label ,not-3)
          '(mov :eax :eax) '(shl :rax 1)))
  (pa-end) (single ctx))
(defprim djos-system::%rdmsr-lo (1) (args ctx)
  "Read the named model-specific register and return its low 32 bits as an unsigned fixnum."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :rcx :rax) '(rdmsr) '(mov :eax :eax) '(shl :rax 1))
  (pa-end) (single ctx))
(defprim djos-system::%wrmsr (3) (args ctx)
  "Write a model-specific register from its index, high 32 bits and low 32 bits, in that order.
Return fixnum zero after the write."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(mov :rdx :rcx) '(mov :rcx :rax) '(mov :eax :r9d) '(wrmsr)
        '(xor :eax :eax))
  (pa-end) (single ctx))
(defprim djos-system::%hypercall (4) (args ctx)
  "Issue a slow Hyper-V hypercall through PAGE using CONTROL and the input and output pages'
physical addresses. Return only the low 16 status bits."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(sar :r10 1) '(mov :r11 :rax) '(mov :rdx :r9) '(mov :r8 :r10)
        '(call :r11) '(and :eax #xFFFF) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::%hypercall-fast (3) (args ctx)
  "Call the Hyper-V hypercall page with a control word and one register parameter. Return the
low 16 status bits as a fixnum."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(mov :r11 :rax) '(mov :rdx :r9) '(call :r11)
        '(and :eax #xFFFF) '(shl :eax 1))
  (pa-end) (single ctx))
(defprim djos-system::mfence (0) (args ctx)
  "Emit a full memory fence ordering loads and stores across the call site, then return fixnum zero."
  (emit '(mfence) '(xor :eax :eax))
  (single ctx))
(defprim djos-system::%reset-system (1) (args ctx)
  "Request a cold reset (0), warm reset (1) or shutdown (2) through the kernel's UEFI or hardware
fallback path. Control does not return to Lisp."
  (cg-args args)
  (emit '(call :generic-reset-system))
  (single ctx))

(defprim djos-system::%widetag (1) (args ctx)
  "Return the header's low byte for an other-pointer, or the descriptor's low byte for any other
argument. The result is an unsigned fixnum."
  (cg-args args)
  (let ((imm (new-label "IMM")) (done (new-label "WT")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,imm)
          `(mov :al (@ (+ :rax ,(- djos-constants:+other-lowtag+)))) '(movzx :eax :al) `(jmp ,done)
          `(:label ,imm) '(movzx :eax :al) `(:label ,done) '(shl :eax 1)))
  (single ctx))

;;; fixnum arithmetic: a fast path, else the generic function in the runtime

(defun cg-arith (args ctx op slow)
  "Inline binary fixnum OP (+, - or *). Preserve both operands for a call to SLOW if either is
not a fixnum or if the tagged result overflows."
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

(defprim + (2) (args ctx)
  "Add two tagged fixnums directly, falling back to generic addition on overflow or other types."
  (cg-arith args ctx '+ (sys "TWO-ARG-+")))
(defprim - (2) (args ctx)
  "Subtract two tagged fixnums directly, using generic subtraction for overflow or non-fixnums."
  (cg-arith args ctx '- (sys "TWO-ARG--")))
(defprim * (2) (args ctx)
  "Multiply fixnums after untagging one factor, calling generic multiplication for overflow or other types."
  (cg-arith args ctx '* (sys "TWO-ARG-*")))

(defun cg-compare (args ctx jump slow)
  "Compare two tagged fixnums and convert the condition selected by JUMP to a Lisp boolean.
For other operands invoke the named runtime comparison SLOW."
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

(defprim < (2) (args ctx)
  "Test strict ascending order by signed fixnum comparison or the runtime's numeric predicate."
  (cg-compare args ctx 'jl (sys "TWO-ARG-<")))
(defprim > (2) (args ctx)
  "Test strict descending order by signed fixnum comparison or the runtime's numeric predicate."
  (cg-compare args ctx 'jg (sys "TWO-ARG->")))
(defprim <= (2) (args ctx)
  "Test nondecreasing order inline for fixnums and delegate other operands to generic comparison."
  (cg-compare args ctx 'jle (sys "TWO-ARG-<=")))
(defprim >= (2) (args ctx)
  "Test nonincreasing order inline for fixnums and delegate other operands to generic comparison."
  (cg-compare args ctx 'jge (sys "TWO-ARG->=")))
(defprim = (2) (args ctx)
  "Test numeric equality by descriptor comparison only for two fixnums; use generic equality otherwise."
  (cg-compare args ctx 'je (sys "TWO-ARG-=")))

;;; unchecked fixnum operations for the runtime
(defun cg-fixnum-op (args ctx instructions)
  "Evaluate primitive arguments and emit INSTRUCTIONS on their tagged values without type or
overflow checks. The sequence must leave one tagged result in RAX."
  (cg-args args) (emit-list instructions) (single ctx))
(defprim djos-system::%fx+ (2) (args ctx)
  "Add known fixnums without checking that their sum fits the target fixnum range."
  (cg-fixnum-op args ctx '((add :rax :rcx))))
(defprim djos-system::%fx- (2) (args ctx)
  "Subtract known fixnums without promoting an overflowing difference to a bignum."
  (cg-fixnum-op args ctx '((sub :rax :rcx))))
(defprim djos-system::%fx-and (2) (args ctx)
  "Compute bitwise intersection directly on two known fixnums, preserving the zero tag bit."
  (cg-fixnum-op args ctx '((and :rax :rcx))))
(defprim djos-system::%fx* (2) (args ctx)
  "Multiply known fixnums without overflow checks, untagging one factor to leave a tagged product."
  (cg-args args) (pa-begin) (emit '(sar :rax 1) '(imul :rax :rcx)) (pa-end) (single ctx))
(defprim djos-system::%fx< (2) (args ctx)
  "Compare two known fixnums as signed words and return T if the first is smaller."
  (cg-args args) (emit '(cmp :rax :rcx)) (boolean-result 'jl) (single ctx))
(defprim djos-system::%fx= (2) (args ctx)
  "Compare two known fixnums for equality without invoking generic numeric dispatch."
  (cg-args args) (emit '(cmp :rax :rcx)) (boolean-result 'je) (single ctx))
(defprim djos-system::%fx-truncate (2) (args ctx)
  "Divide known fixnums toward zero and supply the signed remainder as a second value in :MV.
The caller must ensure a nonzero divisor and a representable quotient."
  (cg-args args)
  (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(cqo) '(idiv :rcx) '(shl :rax 1) '(shl :rdx 1))
  (pa-end)
  (if (eq ctx :mv)
      (emit `(mov ,(buffer-operand 0) :rax) `(mov ,(buffer-operand 1) :rdx) '(mov :ecx 4))
      nil))

(defun cg-logical (args ctx instruction slow)
  "Apply the binary bitwise INSTRUCTION directly to tagged fixnums. Delegate bignums and type
errors to the generic function named by SLOW."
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
(defprim logand (2) (args ctx)
  "Intersect bits of two fixnums inline or call the runtime's binary LOGAND for other operands."
  (cg-logical args ctx 'and (sys "TWO-ARG-LOGAND")))
(defprim logior (2) (args ctx)
  "Combine bits of two fixnums with inclusive OR, delegating other operands to the runtime."
  (cg-logical args ctx 'or (sys "TWO-ARG-LOGIOR")))
(defprim logxor (2) (args ctx)
  "Combine bits of two fixnums with exclusive OR, delegating other operands to the runtime."
  (cg-logical args ctx 'xor (sys "TWO-ARG-LOGXOR")))
(defprim lognot (1) (args ctx)
  "Invert every bit except the fixnum tag bit, or call the runtime's LOGNOT for non-fixnums."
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
  "Shift a fixnum by a signed count from -63 to 63 without overflow checks. Negative counts
select an arithmetic right shift followed by clearing the tag bit."
  (cg-args args) (pa-begin)
  (let ((right (new-label "ASHR")) (done (new-label "ASH")))
    (emit '(sar :rcx 1) '(test :rcx :rcx) `(jl ,right)
          '(shl :rax :cl) `(jmp ,done)
          `(:label ,right) '(mov :r8 :rcx) '(xor :ecx :ecx) '(sub :rcx :r8) '(sar :rax :cl) '(and :rax -2)
          `(:label ,done)))
  (pa-end) (single ctx))

;;; objects

(defun cg-index-check (object-register index-register)
  "Check that INDEX-REGISTER holds a nonnegative fixnum strictly below the length stored in
the vector-shaped object in OBJECT-REGISTER. An unsigned comparison also rejects negative indices."
  (let ((ok (new-label "IDXOK")))
    (check-fixnum index-register)
    (emit `(cmp ,index-register (@ (+ ,object-register ,(- 8 djos-constants:+other-lowtag+)))) `(jb ,ok))
    (emit `(mov :rax ,index-register))
    (type-error-trap (check-type-code :index))
    (emit `(:label ,ok))))

(defprim svref (2) (args ctx)
  "Check the simple-vector tag and index bounds before reading the selected descriptor."
  (cg-args args)
  (check-widetag (djos-constants:widetag :simple-vector) :simple-vector)
  (cg-index-check :rax :rcx)
  (emit `(mov :rax (@ (+ :rax (* :rcx 4) ,(element-offset 0)))))
  (single ctx))

(defprim djos-system::%svset (3) (args ctx)
  "Check the simple vector and index, store the new descriptor and dirty its card in one
pseudo-atomic section. Return the stored value."
  (cg-args args)
  (check-widetag (djos-constants:widetag :simple-vector) :simple-vector)
  (cg-index-check :rax :rcx)
  (pa-begin)
  (emit `(lea :r8 (@ (+ :rax (* :rcx 4) ,(element-offset 0))))
        '(mov (@ :r8) :r9)
        '(shr :r8 #.djos-constants:+card-shift+) '(mov :byte (@ (+ :r12 :r8)) #.djos-constants:+card-dirty+)
        '(mov :rax :r9))
  (pa-end)
  (single ctx))

(defprim djos-system::%make-vector (1) (args ctx)
  "Require a fixnum length and invoke the kernel's simple-vector allocator for that many elements."
  (cg-args args) (check-fixnum :rax) (emit '(call :generic-vector-alloc)) (single ctx))

(defprim djos-system::%vector-length (1) (args ctx)
  "Read the tagged length word of a known vector through its other-pointer descriptor."
  (cg-args args) (emit `(mov :rax (@ (+ :rax ,(- 8 djos-constants:+other-lowtag+))))) (single ctx))

(defprim djos-system::%object-ref (2) (args ctx)
  "Strip the pointer lowtag and read a zero-based payload word after the two header words.
The caller supplies a vector-shaped object and a valid fixnum index."
  (cg-args args) (pa-begin)
  (emit '(and :rax -16) `(mov :rax (@ (+ :rax (* :rcx 4) 16))))
  (pa-end) (single ctx))

(defprim djos-system::%object-set (3) (args ctx)
  "Store and return the third argument in an unchecked vector-shaped object slot. Keep the
untagged address and card update within a single pseudo-atomic section."
  (cg-args args) (pa-begin)
  (emit '(and :rax -16) `(lea :r8 (@ (+ :rax (* :rcx 4) 16)))
        '(mov (@ :r8) :r9)
        '(shr :r8 #.djos-constants:+card-shift+) '(mov :byte (@ (+ :r12 :r8)) #.djos-constants:+card-dirty+)
        '(mov :rax :r9))
  (pa-end) (single ctx))

(defprim djos-system::%object-length (1) (args ctx)
  "Strip any pointer lowtag before loading the tagged length word of a vector-shaped object."
  (cg-args args) (pa-begin) (emit '(and :rax -16) '(mov :rax (@ (+ :rax 8)))) (pa-end) (single ctx))

(defprim djos-system::%make-object (2) (args ctx)
  "Allocate a vector of the requested length and replace its header with the first argument's
widetag. Return the original other-pointer descriptor."
  (cg-args args)
  (emit '(push :rax) '(mov :rax :rcx) '(call :generic-vector-alloc)
        '(pop :rcx) '(sar :rcx 1)
        `(mov (@ (+ :rax ,(- djos-constants:+other-lowtag+))) :rcx))
  (single ctx))

(defprim djos-system::%make-instance-object (1) (args ctx)
  "Allocate an instance payload of the requested word count and install the instance widetag
without changing the allocator's other-pointer lowtag."
  (cg-args args)
  (emit '(call :generic-vector-alloc)
        `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :instance)))
  (single ctx))

(defprim djos-system::%set-widetag (2) (args ctx)
  "Replace only the header's low byte with the supplied widetag, returning the original descriptor."
  (cg-args args) (pa-begin)
  (emit '(sar :rcx 1) '(mov :r8 :rax) '(and :r8 -16) '(mov (@ :r8) :cl))
  (pa-end) (single ctx))

;;; Funcallable instances (RUNTIME.md 2.1): closures whose entry is CLC-FIN-TRAMPOLINE.  Element 1 is
;;; the unit's constants, as in every closure; 2 the instance function, 3 the class, 4 the slot
;;; vector, 5 the slot-name vector (the last three as a standard instance's elements 0-2).

(defconstant +fin-length+ 6
  "Payload words of a funcallable instance: trampoline, constants, function, class, slots and slot names.")

(defprim djos-system::%make-funcallable-instance (0) (args ctx)
  "Construct a closure with the funcallable-instance trampoline and current unit constants.
Initialize the instance function, class and both slot vectors to NIL."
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

(defprim djos-system::funcallable-instance-p (1) (args ctx)
  "Distinguish funcallable instances from other function descriptors by their trampoline entry address."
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
  "Allocate a closure of the supplied payload length, copying only the entry and constants
from the template closure. The length must include these first two words."
  (cg-args args)
  (emit '(push :rax) '(mov :rax :rcx) '(call :generic-vector-alloc) '(pop :rcx)
        `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,+closure-widetag+)
        `(mov :r8 (@ (+ :rcx ,(fun-element-offset 0)))) `(mov (@ (+ :rax ,(element-offset 0))) :r8)
        `(mov :r8 (@ (+ :rcx ,(fun-element-offset 1)))) `(mov (@ (+ :rax ,(element-offset 1))) :r8)
        `(sub :rax ,(- djos-constants:+other-lowtag+ djos-constants:+fun-lowtag+)))
  (single ctx))

;;; strings and characters (simple-base-string: header, length, bytes)

(defprim djos-system::%make-string (1) (args ctx)
  "Check that the requested length is a fixnum and allocate a simple base string of that many bytes."
  (cg-args args) (check-fixnum :rax) (emit '(call :generic-string-alloc)) (single ctx))

(defprim djos-system::%string-length (1) (args ctx)
  "Read the tagged character count shared by the byte and word layouts of simple strings."
  (cg-args args) (emit `(mov :rax (@ (+ :rax ,(- 8 djos-constants:+other-lowtag+))))) (single ctx))

;;; A simple string is a SIMPLE-BASE-STRING (header, length, a byte per character, codes below 256)
;;; or a SIMPLE-CHARACTER-STRING (header, length, a word per character: the character itself, an
;;; immediate the collector passes over).

(defun check-simple-string ()
  "Check RAX for a simple base string or simple character string. Leave its widetag in R8D
so the caller can choose between byte and descriptor access."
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
  "Check a simple string and its index, then return the character. Convert a base-string byte
to an immediate or read the existing character descriptor from a wide string."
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
  "Validate the simple string, index and character, rejecting codes above 255 for base strings.
Write a byte or a full descriptor as appropriate and return the character."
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
  "Require an other-pointer in RAX with the simple unsigned-byte-8 array widetag. This checks
the backing vector's representation, not any index or range supplied by the caller."
  (let ((bad (new-label "OCTBAD")) (ok (new-label "OCTOK")))
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,bad)
          `(mov :r8 (@ (+ :rax ,(- djos-constants:+other-lowtag+)))) '(and :r8d 255)
          `(cmp :r8d ,(djos-constants:widetag :simple-array-unsigned-byte-8)) `(je ,ok)
          `(:label ,bad))
    (type-error-trap (check-type-code :octets))
    (emit `(:label ,ok))))

(defprim djos-system::%make-octets (1) (args ctx)
  "Allocate the requested number of zeroed bytes with the string allocator, then install the
octet-vector widetag. The collector sizes both byte layouts identically."
  (cg-args args) (check-fixnum :rax) (emit '(call :generic-string-alloc)
                                           `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+)))
                                                 ,(djos-constants:widetag :simple-array-unsigned-byte-8)))
  (single ctx))

(defprim djos-system::%octet-ref (2) (args ctx)
  "Check the octet vector and index and return the selected byte as a nonnegative fixnum."
  (cg-args args)
  (check-octets)
  (cg-index-check :rax :rcx)
  (emit '(sar :rcx 1) `(mov :al (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+)))) '(movzx :eax :al) '(shl :eax 1))
  (single ctx))

(defprim djos-system::%octet-set (3) (args ctx)
  "Check the vector, index and fixnum range 0 through 255, then store one byte and return its value."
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
  "Check the character widetag and convert the character immediate's code field to a fixnum."
  (cg-args args)
  (let ((ok (new-label "CHOK")))
    (emit `(cmp :al ,(djos-constants:widetag :character)) `(je ,ok))
    (type-error-trap (check-type-code :character))
    (emit `(:label ,ok) '(shr :rax 7) '(and :eax -2)))
  (single ctx))

(defprim code-char (1) (args ctx)
  "Convert a fixnum code to a character immediate, returning NIL outside the range 0 through #x10FFFF."
  (cg-args args) (check-fixnum :rax)
  ;; a code from CHAR-CODE-LIMIT up (or negative: unsigned compare) names no character
  (let ((none (new-label "NOCHAR")) (done (new-label "CODECHAR")))
    (emit `(cmp :rax ,(fixnum-value #x110000)) `(jae ,none)
          '(shl :rax 7) `(or :eax ,(djos-constants:widetag :character)) `(jmp ,done)
          `(:label ,none) `(mov :eax ,+nil+) `(:label ,done)))
  (single ctx))

;;; static roots and markers

(defprim djos-system::%static-ref (1) (args ctx)
  "Load the descriptor at a zero-based fixnum index in the static root table without bounds checks."
  (cg-args args)
  (emit `(mov :r8 ,(djos-constants:static-address :roots)) '(mov :rax (@ (+ :r8 (* :rax 4)))))
  (single ctx))

(defprim djos-system::%static-set (2) (args ctx)
  "Store and return a descriptor in the static root table. The caller supplies a valid slot index."
  (cg-args args)
  (emit `(mov :r8 ,(djos-constants:static-address :roots)) '(mov (@ (+ :r8 (* :rax 4))) :rcx) '(mov :rax :rcx))
  (single ctx))

(defprim djos-system::unbound-marker (0) (args ctx)
  "Return the immediate used for an unbound value cell, distinct from NIL and the no-TLS marker."
  (emit `(mov :eax ,+unbound+)) (single ctx))

;;; arguments (inside a lambda's own frame: argument K is at RBP + 8 + 4*nargs(fixnum) - 8K)

(defprim djos-system::%nargs (0) (args ctx)
  "Load the tagged argument count saved by this function's prologue in frame slot 1."
  (emit `(mov :rax ,(slot 1))) (single ctx))

(defprim djos-system::%arg (1) (args ctx)
  "Fetch the argument at a constant zero-based index, using the saved argument count to locate
the first argument. The caller must ensure that the argument was supplied."
  (let ((k (const-node-value (first args))))
    (emit `(mov :rcx ,(slot 1))
          `(mov :rax (@ (+ :rbp (* :rcx 4) ,(- 8 (* 8 k)))))))
  (single ctx))

(defprim djos-system::%arg-supplied-p (1) (args ctx)
  "Test whether the current function received an argument at the specified constant zero-based index."
  (let ((k (const-node-value (first args))))
    (emit `(cmp :qword ,(slot 1) ,(fixnum-value k)))
    (boolean-result 'jg))
  (single ctx))

(defprim djos-system::%rest-list (1) (args ctx)
  "Build the rest list by consing arguments from the last down to the constant start index,
producing a fresh list in argument order or NIL when no such arguments were supplied."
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
  "Evaluate operands in order. For :MV report their tagged count and buffer plural results;
otherwise retain only the primary value, defaulting to NIL when there are no operands."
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
  "Copy a proper list's elements into the values buffer up to its capacity, returning the count
in RCX and the first element or NIL in RAX."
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
  "Call the raw entry named by the constant first argument with no closure, pushing the remaining
arguments in order. Restore the stack and expose the primary result as a single value."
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
               "Rebuild nested LAP operands, replacing only keyword labels defined in this fragment."
               (cond ((consp x) (cons (walk (car x)) (walk (cdr x))))
                     ((and (keywordp x) (assoc x renames)) (cdr (assoc x renames)))
                     (t x))))
      (if renames (mapcar #'walk instructions) instructions))))

(defprim djos-system::%lap (1 nil) (args ctx)
  "Emit the validated inline LAP specification after evaluating inputs left to right. Rename
local labels per expansion and perform requested raw conversions within the selected preemption
policy. Return the designated output register or NIL when none is specified."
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

(defprim djos-system::%apply (2) (args ctx)
  "Call a function designator with arguments from a proper list. CG-NODE handles tail calls separately."
  (cg-apply args ctx))

(defun cg-apply (args ctx &optional tail)
  "Push the supplied list's elements while checking stack space and counting arguments. Coerce
the saved function designator and emit either a counted tail jump or a stack-restoring call."
  (let ((count (new-slot)) (outer-base *base*) (outer-depth *depth*)
        (loop (new-label "APPLY")) (done (new-label "APPLYDONE")))
    (cg-args args)
    (emit '(push :rax))
    (incf *depth*)
    (emit `(mov :qword ,(slot count) 0)
          `(:label ,loop) `(cmp :rcx ,+nil+) `(je ,done)
          ;; D115: a list longer than the stack holds signals CONTROL-STACK-EXHAUSTED before its
          ;; pushes reach the guard
          `(cmp :rsp ,(thread-operand (djos-constants:thread-offset :stack-limit)))
          '(jb :clc-stack-exhausted)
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
  "Return NIL and T unchanged. For a heap symbol read the current binding or global value,
signalling an unbound-variable error for an unbound cell."
  (cg-args args)
  (let ((self (new-label "SELF")) (ok (new-label "BOUND")) (done (new-label "SV")))
    (emit `(cmp :rax ,+nil+) `(je ,done) `(cmp :rax ,+t+) `(je ,done))
    (check-widetag +symbol-widetag+ :symbol)
    (emit '(mov :r9 :rax) '(call :clc-special-ref) `(cmp :rax ,+unbound+) `(jne ,ok)
          '(mov :rax :r9) '(call :clc-unbound-variable) `(:label ,ok) `(:label ,self) `(:label ,done)))
  (single ctx))

(defprim djos-system::%symbol-dynamic-value (1) (args ctx)
  "Read a heap symbol's thread binding or global value, returning the unbound marker without signalling."
  (cg-args args)
  (emit '(call :clc-special-ref))
  (single ctx))

(defprim djos-system::%set-symbol-dynamic-value (2) (args ctx)
  "Set a heap symbol's thread binding if present, otherwise its global cell. Return the new value."
  (cg-args args)
  (emit '(call :clc-special-set) '(mov :rax :rcx))
  (single ctx))

(defprim djos-system::%symbol-ref (2) (args ctx)
  "Read a heap symbol's zero-based slot directly, bypassing TLS lookup and type and bounds checks."
  (cg-args args)
  (emit '(mov :rax (@ (+ :rax (* :rcx 4) 1))))
  (single ctx))

(defprim djos-system::%symbol-set (3) (args ctx)
  "Write an unchecked heap symbol slot, marking its card before leaving the pseudo-atomic section.
Return the stored value without consulting the thread's dynamic bindings."
  (cg-args args) (pa-begin)
  (emit '(lea :r8 (@ (+ :rax (* :rcx 4) 1))) '(mov (@ :r8) :r9)
        '(shr :r8 #.djos-constants:+card-shift+) '(mov :byte (@ (+ :r12 :r8)) #.djos-constants:+card-dirty+) '(mov :rax :r9))
  (pa-end) (single ctx))

(defprim djos-system::%halt (0) (args ctx)
  "Transfer control to the kernel's abort entry without saving a return address."
  (emit '(jmp :generic-abort)))

;;; ------------------------------------------------------------------------------------------
;;; Floats (D38).  A single-float is an immediate: its IEEE bits in the high half, the
;;; SINGLE-FLOAT widetag in the low byte.  A double-float is an other-pointer object with the
;;; DOUBLE-FLOAT widetag and two elements, the high and low 32 bits of its IEEE bits as fixnums,
;;; so that the collector, which scans every word, never sees raw bits.  These primitives are
;;; internal: the Lisp runtime checks the types before using them.

(defun emit-load-double (register xmm)
  "Reassemble the two fixnum halves of the boxed double in REGISTER into XMM. Clobber R8 and
RBX; the caller keeps the raw bits and XMM contents inside a pseudo-atomic section."
  (emit `(mov :r8 (@ (+ ,register ,(element-offset 0)))) '(sar :r8 1) '(shl :r8 32)
        `(mov :rbx (@ (+ ,register ,(element-offset 1)))) '(sar :rbx 1) '(mov :ebx :ebx)
        '(or :r8 :rbx) `(movq ,xmm :r8)))

(defun emit-box-double ()
  "Box XMM0 into a new double-float in RAX. Convert its high and low halves to fixnums before
allocation so the collector never scans untagged floating-point bits as payload descriptors."
  (emit '(movq :rcx :xmm0)
        '(mov :rdx :rcx) '(shr :rdx 32) '(shl :rdx 1)
        '(mov :edi :ecx) '(shl :rdi 1)
        '(mov :eax 4) '(call :generic-vector-alloc)
        `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :double-float))
        `(mov (@ (+ :rax ,(element-offset 0))) :rdx)
        `(mov (@ (+ :rax ,(element-offset 1))) :rdi)))

(macrolet ((define-double-op (name instruction documentation)
             "Define NAME as an unchecked binary double primitive using scalar SSE INSTRUCTION.
Use DOCUMENTATION for the emitter and keep both unboxed inputs and the result pseudo-atomic."
             `(defprim ,name (2) (args ctx)
                ,documentation
                (cg-args args)
                (pa-begin)
                (emit-load-double :rax :xmm0)
                (emit-load-double :rcx :xmm1)
                (emit '(,instruction :xmm0 :xmm1))
                (emit-box-double)
                (pa-end)
                (single ctx))))
  (define-double-op djos-system::%d+ addsd
    "Add two known double-floats using scalar SSE and return a newly boxed sum.")
  (define-double-op djos-system::%d- subsd
    "Subtract the second boxed double from the first and box the scalar SSE difference.")
  (define-double-op djos-system::%d* mulsd
    "Multiply two known double-floats using scalar SSE and return a newly boxed product.")
  (define-double-op djos-system::%d/ divsd
    "Divide the first boxed double by the second using scalar SSE and box the quotient."))

(defprim djos-system::%dsqrt (1) (args ctx)
  "Compute the scalar SSE square root of a known boxed double and return a freshly boxed result."
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm1) (emit '(sqrtsd :xmm0 :xmm1)) (emit-box-double) (pa-end)
  (single ctx))

(defprim djos-system::%d< (2) (args ctx)
  "Test strict ordering of two known doubles. Comparing the second above the first also rejects
unordered comparisons involving NaN."
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm0) (emit-load-double :rcx :xmm1)
  (emit '(ucomisd :xmm1 :xmm0)) (boolean-result 'ja) (pa-end) (single ctx))

(defprim djos-system::%d= (2) (args ctx)
  "Test two known doubles for numeric equality, rejecting unordered comparisons even when ZF is set."
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm0) (emit-load-double :rcx :xmm1)
  (let ((ordered (new-label "ORDERED")))
    ;; unordered (NaN) sets ZF and PF: clear ZF in that case
    (emit '(ucomisd :xmm0 :xmm1) `(jnp ,ordered) '(test :rsp :rsp) `(:label ,ordered)))
  (boolean-result 'je) (pa-end) (single ctx))

(defprim djos-system::%fixnum-to-double (1) (args ctx)
  "Untag a signed fixnum, convert it to double precision with SSE and box the result."
  (cg-args args) (pa-begin) (emit '(sar :rax 1) '(cvtsi2sd :xmm0 :rax)) (emit-box-double) (pa-end) (single ctx))

(defprim djos-system::%double-to-fixnum (1) (args ctx)
  "Truncate a boxed double toward zero and tag the integer. The caller ensures it fits a fixnum."
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm0) (emit '(cvttsd2si :rax :xmm0) '(shl :rax 1)) (pa-end)
  (single ctx))

(defprim djos-system::%double-to-single (1) (args ctx)
  "Round a boxed double to single precision and pack its IEEE bits into a single-float immediate."
  (cg-args args) (pa-begin) (emit-load-double :rax :xmm1)
  (emit '(cvtsd2ss :xmm0 :xmm1) '(movd :eax :xmm0) '(shl :rax 32) `(or :rax ,(djos-constants:widetag :single-float)))
  (pa-end)
  (single ctx))

(defprim djos-system::%single-to-double (1) (args ctx)
  "Extract an immediate single's high 32 bits, widen to double precision and box the result."
  (cg-args args)
  (pa-begin)
  (emit '(shr :rax 32) '(movd :xmm1 :eax) '(cvtss2sd :xmm0 :xmm1))
  (emit-box-double) (pa-end) (single ctx))

(defprim djos-system::%single-bits (1) (args ctx)
  "Return an immediate single's 32 IEEE bits as a nonnegative fixnum, preserving its sign bit."
  (cg-args args) (pa-begin) (emit '(shr :rax 32) '(shl :rax 1)) (pa-end) (single ctx))

(defprim djos-system::%make-single (1) (args ctx)
  "Build a single-float immediate from a fixnum bit pattern without numeric conversion."
  (cg-args args) (pa-begin) (emit '(shr :rax 1) '(shl :rax 32) `(or :rax ,(djos-constants:widetag :single-float))) (pa-end) (single ctx))

(defprim djos-system::single-float-p (1) (args ctx)
  "Test the immediate single-float widetag without interpreting the IEEE payload."
  (cg-predicate args ctx (lambda ()
                           "Compare AL with the single-float tag, ignoring the entire high word."
                           (emit `(cmp :al ,(djos-constants:widetag :single-float))))))

(defprim djos-system::%address (1) (args ctx)
  "Return the current descriptor bits, including the lowtag, as a fixnum. A moving collection
can invalidate this address; it is not a root."
  (cg-args args) (emit '(shl :rax 1)) (single ctx))

(defprim djos-system::gc-count (0) (args ctx)
  "Read the kernel's already tagged total collection count, including collections during boot."
  (emit `(mov :r8 ,(+ djos-constants:+static-base+ 128 56)) '(mov :rax (@ :r8)))
  (single ctx))

;;; The collector's test exports (D97 step 1: the KERNEL suite's collector checks as CLC probes).
;;; Each takes and returns fixnums; the counters they read are kept tagged.

(defprim djos-system::%gc (1) (args ctx)
  "Request immediate collection through generation N (0 to 3) and return the collection count."
  (cg-args args)
  (emit '(call :generic-gc))
  (single ctx))

(defprim djos-system::gc-verify (0) (args ctx)
  "Stop the world and count inconsistencies across generations 0 through 3: arena pointers outside
used storage of the expected kind and clean cards pointing into younger generations."
  (emit '(call :generic-gc-verify))
  (single ctx))

(defprim djos-system::generation-of (1) (args ctx)
  "Query a heap object's current generation (0 through 3), returning -1 for non-heap values."
  (cg-args args) (pa-begin)
  (emit '(call :generic-generation-of))
  (pa-end) (single ctx))

(defprim djos-system::%generation-count (1) (args ctx)
  "Read the number of collections of the specified generation (0 through 3), not the global total."
  (cg-args args)
  (emit '(call :generic-generation-count))
  (single ctx))

(defprim djos-system::%generation-bytes (1) (args ctx)
  "Read the number of bytes currently in use in the specified generation (0 through 3)."
  (cg-args args)
  (emit '(call :generic-generation-bytes))
  (single ctx))

;;; System access for the run-time linker and the initrd (D42): raw memory, the kernel's DMA pool,
;;; its name resolution and boot information block, and calls of raw code.  Addresses and bytes are
;;; fixnums.  The kernel services may clobber every register but RBP, RSP and R12-R15, and the
;;; generated code keeps nothing in registers across a primitive.

(defprim djos-system::%mem-ref8 (1) (args ctx)
  "Read one byte at a fixnum memory address and return the zero-extended value as a fixnum."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :al (@ :rax)) '(movzx :eax :al) '(shl :eax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set8 (2) (args ctx)
  "Store the low byte of a fixnum at the given address, returning the original untruncated value."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :r8 :rcx) '(sar :r8 1) '(mov (@ :rax) :r8b) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%mem-ref16 (1) (args ctx)
  "Read an unsigned 16-bit word in one memory access, suitable for a word-sized device register."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :ax (@ :rax)) '(and :eax #xFFFF) '(shl :eax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set16 (2) (args ctx)
  "Store the low 16 bits of a fixnum in one memory access and return the original value."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :rdx :rcx) '(sar :rdx 1) '(mov (@ :rax) :dx) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%mem-ref-word (1) (args ctx)
  "Read a machine word known to fit a signed fixnum, such as a canonical address or signed delta.
The conversion does not check for overflow."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :rax (@ :rax)) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set-word (2) (args ctx)
  "Store the untagged signed fixnum as a full machine word at the supplied address and return the fixnum."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :r8 :rcx) '(sar :r8 1) '(mov (@ :rax) :r8) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%mem-u64< (2) (args ctx)
  "Compare the unsigned 64-bit words at two addresses for strict ascending order, without first
converting either word to a fixnum. This accommodates deadlines outside the fixnum range."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(mov :rax (@ :rax)) '(cmp :rax (@ :rcx)))
  (boolean-result 'jb) (pa-end) (single ctx))

(defprim djos-system::%mem-ref32 (1) (args ctx)
  "Read an unsigned 32-bit word at a fixnum address and tag the zero-extended result."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :eax (@ :rax)) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%mem-set32 (2) (args ctx)
  "Store the low 32 bits of a fixnum at the supplied memory address and return its original value."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(mov :r8 :rcx) '(sar :r8 1) '(mov (@ :rax) :r8d) '(mov :rax :rcx))
  (pa-end) (single ctx))

(defprim djos-system::%dma-allocate (1) (args ctx)
  "Request at least N zeroed bytes from the DMA pool. Return the page-aligned address as a fixnum
or zero when the pool is exhausted."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-dma-allocate) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%code-allocate (1) (args ctx)
  "Allocate at least N bytes of read-only executable code memory. Return a 16-byte-aligned address
or zero on exhaustion. Writers use the alias at this address plus DJOS-CONSTANTS:+CODE-ALIAS-BASE+."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(call :generic-code-allocate) '(shl :rax 1))
  (pa-end) (single ctx))

(defprim djos-system::%map-mmio (2) (args ctx)
  "Map a physical window given its address and byte length, using an uncached identity mapping.
Return the window's address as a fixnum."
  (cg-args args) (pa-begin)
  (emit '(sar :rax 1) '(sar :rcx 1) '(call :generic-map-mmio) '(shl :rax 1))
  (pa-end) (single ctx))

;;; Memory regions (D70; OS.md 9.1): kernel exports GENERIC-REGION-MAP, -PROTECT, -UNMAP and -QUERY.
;;; Addresses are page-aligned addresses in the region window; a protection is bit 0 read, 1 write,
;;; 2 execute (bit 3 uncached, when mapping).

(defprim djos-system::region-window-base (0) (args ctx)
  "Return the first virtual address reserved for memory regions as a compile-time fixnum constant."
  (emit `(mov :rax ,(fixnum-value djos-constants:+region-base+)))
  (single ctx))

(defprim djos-system::region-window-bytes (0) (args ctx)
  "Return the total byte span of the region window, independent of which pages are currently mapped."
  (emit `(mov :rax ,(fixnum-value djos-constants:+region-window-bytes+)))
  (single ctx))

(defprim djos-system::%kernel-crc32 (2) (args ctx)
  "Compute reflected CRC-32 (polynomial #xEDB88320) over COUNT bytes at ADDRESS. Pass the raw
pointer in RSI and byte count in RCX to GENERIC-CRC32, returning its unsigned result as a fixnum."
  (cg-args args) (pa-begin)
  (emit '(push :rdx) '(push :rsi) '(push :r8)
        '(sar :rax 1) '(sar :rcx 1) '(mov :rsi :rax) '(call :generic-crc32) '(shl :rax 1)
        '(pop :r8) '(pop :rsi) '(pop :rdx))
  (pa-end) (single ctx))

(defprim djos-system::%octets-crc32 (3) (args ctx)
  "Compute the kernel CRC-32 over octets from START inclusive to END exclusive. The caller checks
0 <= START <= END <= length. Keep the interior data pointer pseudo-atomic throughout the call."
  (cg-args args)
  (check-octets)
  (pa-begin)
  (emit '(push :rdx) '(push :rsi) '(push :r8)   ; the routine clobbers them (see %KERNEL-CRC32)
        '(sar :rcx 1) '(sar :r9 1) '(sub :r9 :rcx)
        `(lea :rsi (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+))))
        '(mov :rcx :r9) '(call :generic-crc32) '(shl :rax 1)
        '(pop :r8) '(pop :rsi) '(pop :rdx))
  (pa-end) (single ctx))

(defprim djos-system::console-font-address (0) (args ctx)
  "Return the address of the kernel's 8x16 font. Each glyph occupies 16 bytes, top row first,
with bit 7 representing the leftmost pixel."
  (emit '(call :generic-console-font) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%runlight (1) (args ctx)
  "Update the running thread's displayed runlight state (0 user, 2 I/O) and return the old state."
  (cg-args args)
  (emit '(sar :rax 1) '(call :generic-runlight) '(shl :rax 1))
  (single ctx))

;;; Pixels (D82): 32-bit stores into an octet vector, and copies from one to memory outside the
;;; heap (a framebuffer).  The caller checks the bounds; the data address is an interior pointer, so
;;; each loop is one pseudo-atomic section.

(defprim djos-system::%octets-fill32 (4) (args ctx)
  "Fill COUNT consecutive 32-bit words of an octet vector from byte START with VALUE's low bits.
The caller checks the range. Return NIL after the pseudo-atomic fill."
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
  "Copy COUNT 32-bit words from byte START of the octet vector to ADDRESS outside the heap.
The caller validates both ranges. Return NIL after the pseudo-atomic copy."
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

(defprim djos-system::boot-info-address (0) (args ctx)
  "Return the fixed address of the boot information block in static space, not a copy of its fields."
  (emit `(mov :rax ,(fixnum-value (djos-constants:static-address :boot-info))))
  (single ctx))

;;; Threads (D45 step 4): the kernel's scheduler.  A thread's block address is a fixnum.

;;; Ring 3 (D85, STRATEGY.md M11 step 2): address spaces, their pages and ring-3 threads.

(defprim djos-system::%thread-enqueue (1) (args ctx)
  "Insert a new thread block after the running thread in the scheduler ring. The caller must
hold the kernel lock; the operation returns NIL."
  (cg-args args)
  (emit '(sar :rax 1) '(call :generic-thread-enqueue) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%unmap-2m (1) (args ctx)
  "Unmap the 2 MiB page at the supplied address to create a thread stack guard. Call only
under the kernel lock; return NIL once the unmap completes."
  (cg-args args)
  (emit '(sar :rax 1) '(call :generic-unmap-2m) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::thread-start-address (0) (args ctx)
  "Return the address of the thread-start thunk for a new thread's initial RIP. The entry calls
the function supplied in the initial frame's RAX."
  (emit '(lea :rax (@ :generic-thread-start)) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%tlb-shootdown (0) (args ctx)
  "Request a synchronous TLB flush on all online CPUs under the kernel lock. Return NIL after
all CPUs have acknowledged the flush."
  (emit '(call :generic-tlb-shootdown) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%kernel-lock (0) (args ctx)
  "Acquire one level of the recursive kernel lock with interrupts disabled and return NIL.
Use %WITH-KERNEL-LOCK to ensure release on every exit."
  (emit '(call :generic-kernel-lock) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%kernel-unlock (0) (args ctx)
  "Release one level of the recursive kernel lock and return NIL. The outermost release restores
the saved interrupt flag."
  (emit '(call :generic-kernel-unlock) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%thread-yield (0) (args ctx)
  "Yield to the scheduler and return NIL on resumption. The caller must not hold the
kernel lock: the kernel cannot park a thread that owns it."
  (emit '(call :generic-thread-yield) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::%wait-word (3) (args ctx)
  "Wait while the 32-bit word at a static or DMA address equals VALUE, for at most TICKS ticks
(zero means no deadline). Return NIL; the caller must recheck the word after possible early wakeups."
  (cg-args args)
  (emit '(sar :rax 1) '(sar :rcx 1) '(sar :r9 1) '(call :generic-wait-word) `(mov :eax ,+nil+))
  (single ctx))

(defprim djos-system::current-thread-object (0) (args ctx)
  "Return the Lisp object associated with the running thread, or NIL before it has been installed."
  (emit `(mov :rax ,(thread-operand +lisp-thread-offset+)))
  (single ctx))

;;; Stack frames, for the debugger's backtrace (D81).  Every CLC function opens a frame with
;;; PUSH RBP / MOV RBP,RSP and keeps its closure in the slot below the saved RBP (SLOT 0).

(defprim djos-system::%frame-pointer (0) (args ctx)
  "Return the enclosing compiled function's RBP as a fixnum for walking the frame chain."
  (emit '(mov :rax :rbp) '(shl :rax 1))
  (single ctx))

(defprim djos-system::control-stack-high (0) (args ctx)
  "Return the high address of the running thread's control stack as a fixnum for bounding a backtrace."
  (emit `(mov :rax ,(thread-operand #xA0)) '(shl :rax 1))
  (single ctx))

(defprim djos-system::%stack-object (1) (args ctx)
  "Read a Lisp descriptor directly from the stack word at a fixnum address. The caller must
ensure the word holds an object rather than an untagged address."
  (cg-args args)
  (emit '(sar :rax 1) '(mov :rax (@ :rax)))
  (single ctx))

(defprim djos-system::%set-current-thread-object (1) (args ctx)
  "Install and return the running thread's Lisp object in its off-heap thread block. This store
requires no heap card mark."
  (cg-args args)
  (emit `(mov ,(thread-operand +lisp-thread-offset+) :rax))
  (single ctx))

(defprim djos-system::%swap-car-fixnum (2) (args ctx)
  "Atomically exchange a cons's CAR with the supplied fixnum using XCHG and return the previous CAR.
The new value must be a fixnum because no card mark is emitted."
  (cg-args args)
  (emit '(xchg (@ (+ :rax -7)) :rcx) '(mov :rax :rcx))
  (single ctx))

(defprim djos-system::interrupt-state-address (0) (args ctx)
  "Load the fixed address of the interrupt state block as a fixnum without calling the kernel."
  (emit `(mov :rax ,(ash (djos-constants:static-address :interrupt-state) 1)))
  (single ctx))

;;; Images (D65, SAVE-RESTORE.md 9)

(defprim djos-system::static-space-base (0) (args ctx)
  "Return the fixed base address of static space as a fixnum. Runtime offsets for GC state,
static roots, boot members and the TLS counter are relative to this address."
  (emit `(mov :rax ,(fixnum-value djos-constants:+static-base+)))
  (single ctx))

(defprim djos-system::%image-snapshot (0) (args ctx)
  "Run a full collection and capture the surviving heap as an octet vector. Return NIL when
generation 3 has insufficient room for the snapshot (SAVE-RESTORE.md 9)."
  (emit '(call :generic-image-snapshot))
  (single ctx))

(defprim djos-system::%image-install (1) (args ctx)
  "Install a checked image from the address of frame zero. The kernel relocates the heap into
generation 3 and restores static roots. Return zero on success or one for insufficient space."
  (cg-args args) (pa-begin)
  (emit '(push :rdx) '(push :rdi) '(push :rsi)
        '(sar :rax 1) '(call :generic-image-install) '(shl :rax 1)
        '(pop :rsi) '(pop :rdi) '(pop :rdx))
  (pa-end) (single ctx))

(defprim djos-system::%call-unit-entry (1) (args ctx)
  "Call a linked unit's entry at the supplied fixnum address to build its constants and run
its top-level forms. Restore the caller's stack and return the primary value."
  (cg-args args)
  (emit '(sar :rax 1) '(call :rax) '(mov :rax :rdx))
  (set-rsp *base* *depth*)
  (single ctx))
