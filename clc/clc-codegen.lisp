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
;;;     address, kind (low dword: fixnum 0 catch, 1 block/tagbody, 2 unwind-protect)
;;;     and interrupt mask (high dword)
;;;   binding record (3 words): old value, symbol, link

(in-package "DJOS-CLC")

(defconstant +chain-offset+ (djos-constants:thread-offset :catch-block)
  "Head of the unwind chain (a stack address or 0): the thread block's CATCH_BLOCK.")
(defconstant +binding-offset+ (djos-constants:thread-offset :binding-sp)
  "Head of the binding chain (a stack address or 0): the thread block's BINDING_SP.")
(defconstant +interrupt-mask-offset+ (djos-constants:thread-offset :interrupt-mask)
  "Depth of asynchronous interrupt inhibition, restored on non-local transfer.")
(defconstant +values-offset+ djos-constants:+values-offset+
  "Byte offset from R13 of the first descriptor in the thread's multiple-value buffer.")
(defconstant +values-limit+ djos-constants:+values-slots+
  "Number of descriptors the thread's values buffer can hold, including the primary value.")
(defconstant +tls-start+ djos-constants:+tls-start+
  "First assignable TLS index, measured in bytes from the start of a thread block.")
(defconstant +pa-offset+ (djos-constants:thread-offset :pseudo-atomic-depth)
  "Offset from R13 of the unsigned pseudo-atomic nesting count.")
(defconstant +lisp-thread-offset+ (djos-constants:thread-offset :lisp-thread)
  "Offset from R13 of the running thread's Lisp descriptor, initially NIL.")
(defconstant +cons-end-offset+ (djos-constants:thread-offset :cons-end)
  "CONS_END in the thread block; CONS_FREE is at offset 0, (@ :R13).")
(defconstant +tls-next-address+ (djos-constants:static-address :tls-next)
  "The next unassigned TLS index (THREADS.md 4), shared by every thread.")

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
  "Number of frame slots used so far. Slots 0 through 2 hold the closure, argument count and unit constants.")
(defvar *next-slot* nil
  "Next available frame slot: the slots of a binding form are free again after it.")
(defvar *pending-fns* nil
  "Work stack of nested functions whose closures have been emitted but whose code is still needed.")
(defvar *unit-constants* nil
  "Per-unit EQL table mapping constants to zero-based slots in the shared constants vector.")
(defvar *unit-constant-list* nil
  "Constants collected for the unit's initialization code, newest slot first.")
(defvar *unit-literals* nil
  "Alist of byte strings and LAP labels for literal data in this unit, newest entry first.")
(defvar *literal-labels* nil
  "Per-unit EQUAL index into *UNIT-LITERALS*, which retains first-use order for emission.")
;;; every slow path of float operands calls the runtime through its unit's own jump: a relocation at
;;; each site would overflow COFF's 16-bit count in a unit the runtime's size
(defparameter *float-routines*
  '((:clc-float-add :clc-unit-float-add addss addsd)
    (:clc-float-subtract :clc-unit-float-subtract subss subsd)
    (:clc-float-multiply :clc-unit-float-multiply mulss mulsd)
    (:clc-float-divide :clc-unit-float-divide divss divsd)
    (:clc-float-compare :clc-unit-float-compare ucomiss ucomisd))
  "The runtime's float routines (D176): label, a unit's jump to it, and the SSE instructions for
single and double operands.")
(defvar *unit-float-routines* '()
  "The routines this unit's code calls, so that a unit without float operations needs none of them.")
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

(defparameter *register-parts*
  '((:rax :eax :al) (:rcx :ecx :cl) (:rdx :edx :dl) (:r8 :r8d :r8b) (:r9 :r9d :r9b) (:r10 :r10d :r10b)
    (:r11 :r11d :r11b) (:rsi :esi :sil) (:rdi :edi :dil) (:rbx :ebx :bl))
  "The registers primitives have operands in: 64 bits, the low 32 and the low 8.")
(defun low-half (register)
  "The name of the low 32 bits of REGISTER."
  (second (assoc register *register-parts*)))
(defun low-byte (register)
  "The name of the low 8 bits of REGISTER."
  (third (assoc register *register-parts*)))

(defun new-label (prefix)
  "A fresh LAP label: an uninterned symbol, so pass it on, whose name combines the unit's, PREFIX and the unit's next
serial number.  It goes with its unit, where an interned one would stay: SBCL's space for keywords, 63 MB that cannot
grow, was once filled by a build's labels.  GENSYM would count with *GENSYM-COUNTER*, but the names are in the object
file and must not depend on what was compiled before.  A large unit makes more than 100,000 of them, so the name is
joined without FORMAT."
  (let next ((number (incf *label-counter*)) (digits nil))
    (multiple-value-bind (quotient digit) (floor number 10)
      (let ((digits (cons (char "0123456789" digit) digits)))
        (if (zerop quotient)
            (make-symbol (concatenate 'string *unit-name* "-" prefix digits))
            (next quotient digits))))))

(defun new-slot ()
  "Reserve one word in the fixed frame and return its zero-based slot number for use with SLOT."
  (prog1 *next-slot* (setf *nslots* (max *nslots* (incf *next-slot*)))))
(defun slot (k)
  "Return the RBP-relative LAP memory operand for frame slot K, with slot zero just below saved RBP. The arguments of a
function of fixed arity have numbers below zero (ARGUMENT-POSITION)."
  `(@ (+ :rbp ,(* -8 (1+ k)))))

(defun push-rax ()
  "Emit a push of the primary value and count the saved word toward the current stack depth."
  (emit '(push :rax)) (incf *depth*))
(defun pop-reg (reg)
  "Emit a pop into REG and remove one word from the compile-time stack depth."
  (emit `(pop ,reg)) (decf *depth*))

(defun thread-operand (offset)
  "Construct a LAP memory operand for the current thread's field at byte OFFSET from R13."
  `(@ (+ :r13 ,offset)))

(defun mask-interrupts ()
  "The instruction that keeps interrupts posted to this thread from being delivered (D135); it nests."
  `(add :dword ,(thread-operand +interrupt-mask-offset+) 1))
(defun unmask-interrupts ()
  "The instruction that undoes one MASK-INTERRUPTS. It leaves an interrupt posted meanwhile pending; UNMASK-AND-YIELD
delivers it."
  `(sub :dword ,(thread-operand +interrupt-mask-offset+) 1))
(defun unmask-and-yield (done)
  "The instructions that undo one MASK-INTERRUPTS and deliver what is pending; they go to the label DONE, which the
caller places, if there is nothing to deliver."
  `(,(unmask-interrupts)
    (jne ,done)
    (cmp :qword ,(thread-operand (djos-constants:thread-offset :interrupt-pending)) 0)
    (je ,done)
    (call :generic-pa-yield)))

(defun fn-entry-label (fn)
  "Return FN's cached entry label, assigning a stable raw name or a fresh local label on first use."
  (or (fn/label fn)
      (setf (fn/label fn)
            (if (fn/raw fn)
                (raw-label (fn/name fn))
                (new-label (format nil "F-~A-" (let ((n (fn/name fn)))
                                                 (if (symbolp n) (remove-if-not #'alphanumericp (symbol-name n)) "LAMBDA"))))))))

(defun raw-label (name)
  "The keyword label of a raw function, the same in every unit: its definition and its direct calls find it by NAME."
  (intern (format nil "CLC-RAW-~A" (symbol-name name)) "KEYWORD"))

;;; ------------------------------------------------------------------------------------------
;;; Constants

(defun single-float-descriptor (x)
  "Pack X's IEEE single bits into the high half of a target word with the single-float widetag below."
  (logior (ash (ldb (byte 32 0) #+sbcl (sb-kernel:single-float-bits x) #-sbcl (djos-system::%single-bits x)) 32)
          (djos-constants:widetag :single-float)))

(defun double-float-word (x)
  "The 64 bits of the double X as an unsigned integer."
  (ldb (byte 64 0)
       #+sbcl (logior (ash (sb-kernel:double-float-high-bits x) 32) (sb-kernel:double-float-low-bits x))
       ;; on the target a double's elements are the halves of its bits
       #-sbcl (logior (ash (djos-system::%object-ref x 0) 32) (djos-system::%object-ref x 1))))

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
      (progn (when (fn/raw *fn*) (error "Raw function ~S uses the constant ~S" (fn/name *fn*) x))
             (push x *unit-constant-list*)
             (setf (gethash x *unit-constants*) (hash-table-count *unit-constants*)))))

(defun literal-label (string)
  "Return the data label for STRING, sharing one copy per unit among strings equal under STRING=."
  (or (gethash string *literal-labels*)
      (let ((label (new-label "STR")))
        (push (cons string label) *unit-literals*)
        (setf (gethash string *literal-labels*) label))))

(defun cg-constant (x &optional (register :rax))
  "Emit a load of X's descriptor into REGISTER. Use an immediate, a tagged address for an embedded
byte string, or an indexed load through the unit constants vector in frame slot 2."
  (cond ((null x) (emit `(mov ,(low-half register) ,+nil+)))
        ((eq x t) (emit `(mov ,(low-half register) ,+t+)))
        ((characterp x) (emit `(mov ,(low-half register) ,(+ (ash (char-code x) 8) (djos-constants:widetag :character)))))
        ((typep x 'single-float) (emit `(mov ,register ,(single-float-descriptor x))))
        ((and (integerp x) (<= (- (expt 2 62)) x (1- (expt 2 62))))
         (let ((v (fixnum-value x)))
           (cond ((<= 0 v (1- (expt 2 31))) (emit `(mov ,(low-half register) ,v)))
                 ((<= (- (expt 2 31)) v -1) (emit `(mov ,register ,v)))
                 (t (emit `(mov ,register ,(ldb (byte 64 0) v)))))))
        ((and (stringp x) (every (lambda (c)
                                  "Does C fit the byte-string layout emitted by LITERAL-DATA?"
                                  (< (char-code c) 256)) x))
         (emit `(lea ,register (@ ,(literal-label (coerce x 'simple-string))))
               `(add ,register ,djos-constants:+other-lowtag+)))
        (t (let ((k (constant-index x)))
             (emit `(mov ,register ,(slot 2))
                   `(mov ,register (@ (+ ,register ,(element-offset k)))))))))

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
  (or (position var (fn/free *fn*))
      (error "Variable ~S is not available in ~S" (var/name var) (fn/name *fn*))))

(defun load-var-cell (var &optional (register :rax))
  "REGISTER = the slot contents of VAR as seen from the current function (the value, or its value cell)."
  (if (eq (var/owner var) *fn*)
      (emit `(mov ,register ,(slot (var/slot var))))
      (emit `(mov ,register ,(slot 0))
            `(mov ,register (@ (+ ,register ,(fun-element-offset (+ 2 (free-index var)))))))))

(defun load-var (var &optional (register :rax))
  "Emit a read of lexical VAR into REGISTER, following a shared cons cell's CAR for boxed variables, and making an
object of an unboxed double-float, for which REGISTER must be RAX."
  (load-var-cell var register)
  (when (var-raw? var) (box-word))
  (when (var-boxed? var) (emit `(mov ,register (@ (+ ,register -7))))))

(defun direct? (node)
  "Can LOAD-DIRECT load NODE's value into any register without touching another?"
  (case (node/kind node)
    (:const t)
    (:ref (not (var-raw? (ref-node/var node))))))

(defun load-direct (node register)
  "REGISTER = the value of NODE, which is DIRECT?."
  (if (const-node? node)
      (cg-constant (const-node/value node) register)
      (load-var (ref-node/var node) register)))

(defun lasting? (node)
  "Is the value of NODE, which is DIRECT?, the same after any code of its scope has run?"
  (or (const-node? node) (not (var/assigned (ref-node/var node)))))

;;; Pseudo-atomic sections (THREADS.md 6, D45 step 4).  A thread is preempted anywhere outside
;;; them, and another thread may then collect.  The collector treats a preempted thread's registers
;;; and stack words as ambiguous roots: it moves only what they designate exactly and rewrites them.
;;; So a section must enclose every instruction sequence that keeps in a register a raw heap address
;;; (a cons being made, an element's address), a raw integer that might look like a descriptor, a
;;; float in an XMM register (a switch does not save them), or a store whose card is not marked yet.
;;; Every path must leave before a trap or non-local transfer.
;;;
;;; The depth is a word the kernel only compares with zero. Sections that contain no other, all that
;;; PA-BEGIN makes, set its top byte with a store and clear it with another. Counting would make each
;;; section wait for the one before it, by a chain of additions in memory. %KERNEL-LOCK, whose section
;;; encloses other code, counts in the low bytes.

(defun pa-begin ()
  "Emit entry to a pseudo-atomic region, which must contain no other, unless the restricted caller already excludes
preemption. Pair each generated path with PA-END before transferring control elsewhere."
  (unless *restricted-code*
    (emit '(clc-leaf-enter))))

(defun pa-end ()
  "Leave PA-BEGIN's region and service deferred work, preserving registers but not flags.
Like PA-BEGIN, emit nothing in restricted code."
  (unless *restricted-code*
    (emit `(clc-leaf-leave ,(new-label "PASLOW") ,(new-label "PA")))))

(defmacro with-pseudo-atomic (&body body)
  "Bracket straight-line LAP emission. BODY must not branch out of the region."
  `(progn (pa-begin) ,@body (pa-end)))

(defun barriered-store (address value)
  "Store VALUE and mark the same ADDRESS in one pseudo-atomic section, clobbering R11."
  (with-pseudo-atomic
    (emit `(clc-store-and-mark ,address ,value :r11))))

(defun store-var (var)
  "Stores RAX into VAR; RAX and RCX are preserved."
  (cond ((and (eq (var/owner var) *fn*) (not (var-boxed? var)))
         (emit `(mov ,(slot (var/slot var)) :rax)))
        ((var-boxed? var)
         (if (eq (var/owner var) *fn*)
             (emit `(mov :r8 ,(slot (var/slot var))))
             (emit `(mov :r8 ,(slot 0))
                   `(mov :r8 (@ (+ :r8 ,(fun-element-offset (+ 2 (free-index var))))))))
         ;; a cell in a frame has no card
         (if (eq (var/extent var) :dynamic)
             (emit '(mov (@ (+ :r8 -7)) :rax))
             (barriered-store '(@ (+ :r8 -7)) :rax)))
        (t (error "Assignment to the closed-over variable ~S, which is not boxed" (var/name var)))))

;;; ------------------------------------------------------------------------------------------
;;; Allocation

(defun emit-cons ()
  "Emit allocation of a cons with CAR in RAX and CDR in RCX, returning its descriptor in RAX.
If the thread's region is full, save both roots on the stack across the allocation trap and retry."
  (let ((retry (new-label "CONS")) (ok (new-label "CONSOK")))
    ;; the cons region is the thread block's CONS_FREE/CONS_END (THREADS.md 3)
    (with-pseudo-atomic
      (emit `(:label ,retry)
          '(mov :r8 (@ :r13))
          '(add :r8 16)
          `(cmp :r8 (@ (+ :r13 ,+cons-end-offset+)))
          `(jbe ,ok)
          '(push :rax)
          '(push :rcx)
          '(call :clc-unit-alloc-trap)
          '(pop :rcx)
          '(pop :rax)
          `(jmp ,retry)
          `(:label ,ok)
          '(mov (@ :r13) :r8)
          '(mov (@ (+ :r8 -16)) :rax)
          '(mov (@ (+ :r8 -8)) :rcx)
          `(lea :rax (@ (+ :r8 ,(- djos-constants:+list-lowtag+ 16))))))))

;;; Frame storage (D235).  A :DYNAMIC closure or value cell is laid out like one in the heap, in words of the frame that no
;;; other slot uses.  It must be aligned like one, and RBP is only a multiple of 8: it has a word to spare.

(defun reserve-frame-storage (fn)
  "Give each closure and value cell that FN makes in its frame its words there."
  (labels ((reserve (words)
             ;; the slot of the second lowest word: its address, rounded down, is where the object starts
             (dotimes (k words) (new-slot))
             (1- (new-slot)))
           (walk (node)
             (dolist (var (node-variables node))
               (when (and (eq (var/extent var) :dynamic) (not (eq (var/shared var) :given)))
                 (setf (var/storage var) (reserve 2))))
             (when (and (closure-node? node) (eq (fn/extent (closure-node/fn node)) :dynamic))
               (setf (fn/storage (closure-node/fn node)) (reserve (+ 4 (length (fn/free (closure-node/fn node)))))))
             (map-children #'walk node)))
    (walk (fn/body fn))))

(defun load-storage-address (storage register)
  "REGISTER = the address of the object in the frame STORAGE."
  (emit `(lea ,register ,(slot storage)) `(and ,register -16)))

(defun emit-frame-cell (storage)
  "EMIT-CONS in the frame STORAGE."
  (load-storage-address storage :r8)
  (emit '(mov (@ :r8) :rax)
        '(mov (@ (+ :r8 8)) :rcx)
        `(lea :rax (@ (+ :r8 ,djos-constants:+list-lowtag+)))))

(defun emit-conses (n)
  "Pop N > 0 descriptors, the last element first, into N adjacent fresh conses and return their list
in RAX. The allocation trap promises room for one cons only, so abandon a region too short for all
N (its rest stays zero) before the trap: the next chunk, or a collection, always has room."
  (let ((retry (new-label "LIST")) (ok (new-label "LISTOK")))
    (with-pseudo-atomic
      (emit `(:label ,retry)
          '(mov :r8 (@ :r13))
          `(add :r8 ,(* 16 n))
          `(cmp :r8 (@ (+ :r13 ,+cons-end-offset+)))
          `(jbe ,ok)
          `(mov :r8 (@ (+ :r13 ,+cons-end-offset+)))
          '(mov (@ :r13) :r8)
          '(call :clc-unit-alloc-trap)
          `(jmp ,retry)
          `(:label ,ok)
          '(mov (@ :r13) :r8)
          `(mov :ecx ,+nil+))
      (dotimes (k n)
        (let ((offset (* -16 (1+ k))))
          (pop-reg :rax)
          (emit `(mov (@ (+ :r8 ,offset)) :rax)
                `(mov (@ (+ :r8 ,(+ offset 8))) :rcx)
                `(lea :rcx (@ (+ :r8 ,(+ offset djos-constants:+list-lowtag+)))))))
      (emit '(mov :rax :rcx)))))

;;; ------------------------------------------------------------------------------------------
;;; Stack bases

(defun set-rsp (base depth)
  "Queue restoration of RSP to DEPTH words below BASE. %RESOLVE-PSEUDO supplies the final frame size."
  (emit `(:set-rsp ,base ,depth)))

(defun %resolve-pseudo (reversed nslots)
  "Expand :SET-RSP while restoring execution order. REVERSED must be EMIT's privately owned
list in reverse order: its spine is consumed, but the instructions may be shared constants."
  ;; RSP moves in one instruction: never above the words pushed below the base, even for one
  ;; instruction, since an interrupt's frame lands right under RSP and would overwrite them
  ;; (binding records, pushed arguments).  R11 is never live across a :SET-RSP.
  (let next ((tail reversed) (code nil))
    (if (endp tail)
        code
        (let ((instruction (car tail)) (remaining (cdr tail)))
          (when (and (consp instruction) (eq (first instruction) :set-rsp))
            (destructuring-bind (base depth) (rest instruction)
              (if base
                  (progn
                    (push `(lea :rsp (@ (+ :rbp :r11 ,(* -8 depth)))) code)
                    (rplaca tail `(mov :r11 ,(slot base))))
                  (rplaca tail `(lea :rsp (@ (+ :rbp ,(* -8 (+ nslots depth)))))))))
          (next remaining (rplacd tail code))))))

(defun save-dynamic-base (slot)
  "Save RSP relative to RBP in SLOT, so a listener checkpoint can move the frame; SLOT."
  (emit '(mov :r11 :rsp) '(sub :r11 :rbp) `(mov ,(slot slot) :r11))
  slot)

(defmacro with-dynamic-base (&body body)
  "Runs BODY (which emits code) with the stack base moved to the current RSP, saved in a new slot."
  `(let ((*base* (save-dynamic-base (new-slot))) (*depth* 0))
     ,@body))

;;; ------------------------------------------------------------------------------------------
;;; Multiple values

(defun buffer-operand (k)
  "Return the LAP operand for zero-based value K in this thread's multiple-value buffer."
  `(@ (+ :r13 ,(+ +values-offset+ (* 8 k)))))

(defun single (ctx)
  "In :MV context, announce one value in RAX by setting RCX to tagged one; no buffer store is needed."
  (when (eq ctx :mv) (emit '(mov :ecx 2))))

(defstruct (branch (:conc-name branch/) (:predicate branch?) (:constructor make-branch (label sense)) (:copier nil))
  "The context of a test: go to LABEL if the value's truth is SENSE, else fall through. RAX is left undefined."
  (label nil :read-only t) (sense nil :read-only t))

(defun opposite-jump (jump)
  "The conditional jump taken exactly when JUMP is not."
  (let ((pairs '((je . jne) (jl . jge) (jg . jle) (jb . jae) (ja . jbe))))
    (or (cdr (assoc jump pairs)) (car (rassoc jump pairs)) (error "No opposite of ~S" jump))))

(defun branch-on (jump ctx)
  "Finish the test CTX, a BRANCH, if the flags satisfy JUMP exactly when the value is true."
  (emit `(,(if (branch/sense ctx) jump (opposite-jump jump)) ,(branch/label ctx))))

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
  (let* ((multi (new-label "RV")) (loop (new-label "RVLOOP")) (done (new-label "RVDONE"))
         (first (make-symbol (format nil "~A-FIRST" (symbol-name loop)))))
    (emit '(pop :rcx)
          '(cmp :rcx 2) `(jne ,multi)
          '(pop :rax) `(jmp ,done)
          `(:label ,multi)
          '(mov :r10 :rcx)
          `(lea :r11 (@ (+ :r13 ,+values-offset+)))
          `(:label ,loop)
          '(test :r10 :r10) `(je ,first)
          '(sub :r10 2)
          '(pop :r9)
          '(mov (@ (+ :r11 (* :r10 4))) :r9)
          `(jmp ,loop)
          `(:label ,first)
          `(mov :eax ,+nil+)
          '(test :rcx :rcx) `(je ,done)
          '(mov :rax (@ :r11))
          `(:label ,done))))

;;; ------------------------------------------------------------------------------------------
;;; Unwind entries

(defun push-unwind-entry (kind resume &optional tag-in-rax)
  "Pushes an unwind entry (the catch tag is RAX if TAG-IN-RAX) and makes it the chain's head."
  (emit `(push ,(djos-constants:unwind-kind kind))
        `(mov :r8d ,(thread-operand +interrupt-mask-offset+))
        `(mov (@ (+ :rsp ,(- (djos-constants:unwind-offset :mask)
                             (djos-constants:unwind-offset :kind)))) :r8d)
        `(lea :r8 (@ ,resume)) '(push :r8)
        `(mov :r8 ,(thread-operand +binding-offset+)) '(push :r8)
        '(push :rbp)
        (if tag-in-rax '(push :rax) '(push 0))
        `(mov :r8 ,(thread-operand +chain-offset+)) '(push :r8)
        ;; Only the final store publishes the fully initialized record.
        `(mov ,(thread-operand +chain-offset+) :rsp))
  (incf *depth* djos-constants:+unwind-words+)
  (push (cons *base* *depth*) *unwind-entries*))

(defun pop-unwind-entry ()
  "Emit removal of the six-word entry at RSP, restoring the previous chain head. Update the
compile-time stack depth and unwind positions to match the normal fall-through path."
  (emit '(mov :r8 (@ :rsp))
        `(mov ,(thread-operand +chain-offset+) :r8)
        `(add :rsp ,djos-constants:+unwind-bytes+))
  (decf *depth* djos-constants:+unwind-words+)
  (pop *unwind-entries*))

(defun local-exit (base depth entries)
  "Moves RSP to (BASE . DEPTH) for a local jump out to a point where ENTRIES unwind entries were
pushed: a block or tagbody that closures exit non-locally has one, and a jump out of it must take
the entries it leaves off the chain."
  (let ((extra (- (length *unwind-entries*) entries)))
    (when (plusp extra)
      (let ((outermost (nth (1- extra) *unwind-entries*)))
        ;; Do not let an interrupt reuse the discarded stack before unlinking it.
        (emit (mask-interrupts))
        (set-rsp (car outermost) (cdr outermost))
        (emit '(mov :r8 (@ :rsp)) `(mov ,(thread-operand +chain-offset+) :r8)
              (unmask-interrupts))))
    (set-rsp base depth)))
