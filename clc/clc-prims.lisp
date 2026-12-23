;;; -*- mode: lisp; -*-
;;; CLC primitives (DEFPRIM): the machinery, type codes, port I/O, Hyper-V, arithmetic and objects.
;;; Part of the code generator begun in clc-codegen.lisp.

(in-package "DJOS-CLC")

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
    (:octet . 12) (:single-float . 13) (:double-float . 14))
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

(defun check-primary-result (check)
  "Validate RAX without disturbing the multiple-value count or buffer on success."
  (ecase check
    (:fixnum (check-fixnum :rax))
    (:double-float (check-widetag (djos-constants:widetag :double-float) :double-float))
    (:single-float
     (let ((ok (new-label "SINGLEOK")))
       (emit `(cmp :al ,(djos-constants:widetag :single-float)) `(je ,ok))
       (type-error-trap (check-type-code :single-float))
       (emit `(:label ,ok))))
    (:octet
     (let ((bad (new-label "BADBYTE")) (ok (new-label "BYTEOK")))
       (emit '(test :al 1) `(jne ,bad) '(cmp :rax 510) `(jbe ,ok) `(:label ,bad))
       (type-error-trap (check-type-code :octet))
       (emit `(:label ,ok))))))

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

(defprim list (0 64) (args ctx)
  "Evaluate the elements in order and allocate their conses at once. Longer calls go to the function."
  (if (null args)
      (emit `(mov :eax ,+nil+))
      (progn (dolist (arg args) (cg arg :value) (push-rax))
             (emit-conses (length args))))
  (single ctx))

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
  (barriered-store `(@ (+ :rax ,offset)) :rcx)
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
(defprim djos-system::fixnum? (1) (args ctx)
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
(defprim endp (1) (args ctx)
  "Test for NIL like NULL, but reject any other atom with a type error for LIST."
  (cg-args args)
  (check-lowtag djos-constants:+list-lowtag+ :list)
  (emit `(cmp :rax ,+nil+)) (boolean-result 'je) (single ctx))
(defprim numberp (1) (args ctx)
  "Recognize fixnums and single floats by their immediate tags, and bignums, ratios, complexes and
double floats, whose widetags are consecutive, by one range test of the header."
  (let ((first (djos-constants:widetag :bignum)) (last (djos-constants:widetag :double-float))
        (yes (new-label "NUM")) (no (new-label "NOTNUM")) (done (new-label "NUMBERP")))
    (unless (equal (list first (djos-constants:widetag :ratio) (djos-constants:widetag :complex) last)
                   (list first (+ first 4) (+ first 8) (+ first 12)))
      (error "The boxed numbers' widetags are not consecutive"))
    (cg-args args)
    (emit '(test :al 1) `(je ,yes)
          `(cmp :al ,(djos-constants:widetag :single-float)) `(je ,yes)
          '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,no)
          `(mov :r8d (@ (+ :rax ,(- djos-constants:+other-lowtag+))))
          '(and :r8d 255) `(sub :r8d ,first) `(cmp :r8d ,(- last first)) `(jbe ,yes)
          `(:label ,no) `(mov :eax ,+nil+) `(jmp ,done)
          `(:label ,yes) `(mov :eax ,+t+) `(:label ,done)))
  (single ctx))
(defprim djos-system::lowtag (1) (args ctx)
  "Mask the descriptor to its lowtag bits and return their unsigned value as a fixnum."
  (cg-args args) (emit `(and :eax ,djos-constants:+lowtag-mask+) '(shl :eax 1)) (single ctx))
(defprim djos-system::other-pointer? (1) (args ctx)
  "Test for the other-pointer lowtag without inspecting the pointed-to object's header."
  (cg-predicate args ctx (lambda ()
                           "Mask EAX to the pointer tag and set ZF for an other-pointer."
                           (emit `(and :eax ,djos-constants:+lowtag-mask+)
                                 `(cmp :eax ,djos-constants:+other-lowtag+)))))
(defprim djos-system::instance? (1) (args ctx)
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

(defun branch-non-fixnums (left right slow)
  "Test just the operands whose low bits are not already known. RAX and RCX stay intact."
  (cond ((and left right) nil)
        (left (emit '(test :cl 1) `(jne ,slow)))
        (right (emit '(test :al 1) `(jne ,slow)))
        (t (emit '(mov :r8 :rax) '(or :r8 :rcx) '(test :r8b 1) `(jne ,slow)))))

(defun emit-fixnum-product ()
  "Multiply without promotion where overflow is excluded. Never expose an untagged root."
  (pa-begin)
  (emit '(sar :rax 1) '(imul :rax :rcx))
  (pa-end))

(defun try-float-routine (routine left right success)
  "At the start of a slow path, let the unit's float ROUTINE try the operands in RAX and RCX and
continue at SUCCESS if it did the work; otherwise fall through with both intact. LEFT and RIGHT are
the operands' known integer bounds: with both, neither is a float, so emit nothing."
  (unless (or (and left right) *restricted-code*)
    (pushnew routine *unit-float-routines*)
    (emit `(call ,(second (assoc routine *float-routines*))) '(test :r8d :r8d) `(jne ,success))))

(defun cg-arith (args ctx op slow)
  "Inline binary fixnum OP (+, - or *). Two floats of one format, or one and a small fixnum, go to the
unit's float routine (D176). Preserve both operands for a call to SLOW if they are anything else, or if the
result is no fixnum or no finite float. If a float is expected, compile for that instead (D183)."
  (when (cg-float-operation op args ctx) (return-from cg-arith nil))
  (cg-args args)
  (let ((left (integer-bounds (first args))) (right (integer-bounds (second args)))
        (slow-label (new-label "SLOW")) (done (new-label "ARITH")))
    (when (arithmetic-bounds op left right)
      (ecase op
        (+ (emit '(add :rax :rcx)))
        (- (emit '(sub :rax :rcx)))
        (* (emit-fixnum-product)))
      (return-from cg-arith (single ctx)))
    (branch-non-fixnums left right slow-label)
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
    (emit `(jmp ,done) `(:label ,slow-label))
    (try-float-routine (ecase op (+ :clc-float-add) (- :clc-float-subtract) (* :clc-float-multiply))
                       left right done)
    (emit '(push :rax) '(push :rcx))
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

(defprim / (2) (args ctx)
  "Divide two fixnums in place when the quotient is an integer, and two floats of one format, or one and
a small fixnum, in the unit's float routine (D181). Generic division makes the ratios and signals the errors."
  (unless (cg-float-operation '/ args ctx) (cg-divide args ctx)))

(defun cg-divide (args ctx)
  "Compile a division whose operands are not expected to be floats."
  (cg-args args)
  (let ((left (integer-bounds (first args))) (right (integer-bounds (second args)))
        (slow-label (new-label "SLOW")) (inexact (new-label "INEXACT")) (exact (new-label "EXACT")) (done (new-label "DIVIDE")))
    (branch-non-fixnums left right slow-label)
    (emit '(test :rcx :rcx) `(je ,slow-label))
    (pa-begin)
    ;; both tagged: an untagged quotient, a tagged remainder.  Only -2^62 by -1 is no fixnum
    (emit '(mov :r8 :rax) '(cqo) '(idiv :rcx) '(test :rdx :rdx) `(jne ,inexact)
          '(shl :rax 1) `(jno ,exact)
          `(:label ,inexact) '(mov :rax :r8) '(xor :edx :edx))
    (pa-end)
    (emit `(jmp ,slow-label) `(:label ,exact))
    (pa-end)
    (emit `(jmp ,done) `(:label ,slow-label))
    (try-float-routine :clc-float-divide left right done)
    (emit '(push :rax) '(push :rcx))
    (load-global-function (sys "TWO-ARG-/"))
    (emit `(mov :ecx 4) `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
    (set-rsp *base* *depth*)
    (emit `(:label ,done)))
  (single ctx))

(defun cg-compare (args ctx jump slow)
  "Compare two tagged fixnums and convert the condition selected by JUMP to a Lisp boolean.
Two floats of one format, or one and a small fixnum, are replaced by fixnums in the same order (D176). For other operands invoke
the named runtime comparison SLOW. If a float is expected, compile for that instead (D183)."
  (when (cg-float-comparison args ctx jump slow) (return-from cg-compare nil))
  (cg-args args)
  (let ((left (integer-bounds (first args))) (right (integer-bounds (second args)))
        (slow-label (new-label "SLOW")) (compare (new-label "COMPARE")) (done (new-label "CMP")))
    (branch-non-fixnums left right slow-label)
    (emit `(:label ,compare) '(cmp :rax :rcx))
    (boolean-result jump)
    (when (and left right) (return-from cg-compare (single ctx)))
    (emit `(jmp ,done) `(:label ,slow-label))
    (try-float-routine :clc-float-compare left right compare)
    (emit '(push :rax) '(push :rcx))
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
  (cg-args args) (emit-fixnum-product) (single ctx))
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

(defun cg-index-check (object-register index-register index)
  "Check that INDEX-REGISTER holds a nonnegative fixnum strictly below the length stored in
the vector-shaped object in OBJECT-REGISTER. An unsigned comparison also rejects negative indices."
  (let ((ok (new-label "IDXOK")))
    (unless (integer-bounds index) (check-fixnum index-register))
    (emit `(cmp ,index-register (@ (+ ,object-register ,(- 8 djos-constants:+other-lowtag+)))) `(jb ,ok))
    (emit `(mov :rax ,index-register))
    (type-error-trap (check-type-code :index))
    (emit `(:label ,ok))))

(defprim svref (2) (args ctx)
  "Check the simple-vector tag and index bounds before reading the selected descriptor."
  (cg-args args)
  (check-widetag (djos-constants:widetag :simple-vector) :simple-vector)
  (cg-index-check :rax :rcx (second args))
  (emit `(mov :rax (@ (+ :rax (* :rcx 4) ,(element-offset 0)))))
  (single ctx))

(defprim djos-system::%svset (3) (args ctx)
  "Check the simple vector and index, store the new descriptor and dirty its card in one
pseudo-atomic section. Return the stored value."
  (cg-args args)
  (check-widetag (djos-constants:widetag :simple-vector) :simple-vector)
  (cg-index-check :rax :rcx (second args))
  (pa-begin)
  (emit `(lea :r8 (@ (+ :rax (* :rcx 4) ,(element-offset 0))))
        '(mov (@ :r8) :r9)
        '(clc-mark-card :r8)
        '(mov :rax :r9))
  (pa-end)
  (single ctx))

(defun branch-unless-tagged (register low widetag slow)
  "Go to SLOW unless REGISTER, whose low half is LOW, holds an other-pointer to an object with WIDETAG."
  (emit `(mov :r8d ,low) `(and :r8d ,djos-constants:+lowtag-mask+)
        `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,slow)
        `(cmp :byte (@ (+ ,register ,(- djos-constants:+other-lowtag+))) ,widetag) `(jne ,slow)))

(defun branch-unless-index (vector index low slow)
  "Go to SLOW unless INDEX, whose low byte is LOW, holds a fixnum in range for the simple vector in VECTOR."
  (emit `(test ,low 1) `(jne ,slow)
        `(cmp ,index (@ (+ ,vector ,(- 8 djos-constants:+other-lowtag+)))) `(jae ,slow)))

(defun slow-call (function registers slow done)
  "Finish an open-coded operation: skip to DONE, and at SLOW call the global FUNCTION with the
descriptors in REGISTERS."
  (emit `(jmp ,done) `(:label ,slow))
  (dolist (register registers) (emit `(push ,register)))
  (load-global-function function)
  (emit `(mov :ecx ,(fixnum-value (length registers))) `(call (@ (+ :rax ,(fun-element-offset 0)))) '(mov :rax :rdx))
  (set-rsp *base* *depth*)
  (emit `(:label ,done)))

(defun store-element (address value)
  "Store the descriptor in VALUE at ADDRESS inside an object, mark its card and leave it in RAX."
  (pa-begin)
  (emit `(lea :r8 ,address) `(mov (@ :r8) ,value) '(clc-mark-card :r8))
  (unless (eq value :rax) (emit `(mov :rax ,value)))
  (pa-end))

(defprim djos-system::%aref1 (2) (args ctx)
  "(AREF A I): read an element of a simple vector or simple string (D182) in place, and call AREF1 for any
other array or an error."
  (let ((slow (new-label "SLOW")) (done (new-label "AREF")) (words (new-label "WORDS"))
        (wide (new-label "WIDE")))
    (cg-args args)
    (emit '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,slow)
          `(mov :r8d (@ (+ :rax ,(- djos-constants:+other-lowtag+)))) '(and :r8d 255)
          `(cmp :r8d ,(djos-constants:widetag :simple-vector)) `(je ,words)
          `(cmp :r8d ,(djos-constants:widetag :simple-base-string)) `(jne ,wide))
    (branch-unless-index :rax :rcx :cl slow)
    (read-base-char)
    (emit `(jmp ,done) `(:label ,wide)
          ;; a wide string holds a character, a descriptor, in each word
          `(cmp :r8d ,(djos-constants:widetag :simple-character-string)) `(jne ,slow)
          `(:label ,words))
    (branch-unless-index :rax :rcx :cl slow)
    (emit `(mov :rax (@ (+ :rax (* :rcx 4) ,(element-offset 0)))))
    (slow-call 'djos-system::aref1 '(:rax :rcx) slow done))
  (single ctx))

(defprim string (1) (args ctx)
  "A simple string itself or a symbol's name in place (D182). For NIL, T, characters, other strings and
errors call the function."
  (let ((slow (new-label "SLOW")) (done (new-label "STRING")))
    (cg-args args)
    ;; NIL and T have no symbol slots
    (emit `(cmp :rax ,+nil+) `(je ,slow) `(cmp :rax ,+t+) `(je ,slow)
          '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
          `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,slow)
          `(mov :r8d (@ (+ :rax ,(- djos-constants:+other-lowtag+)))) '(and :r8d 255)
          `(cmp :r8d ,(djos-constants:widetag :simple-base-string)) `(je ,done)
          `(cmp :r8d ,(djos-constants:widetag :simple-character-string)) `(je ,done)
          `(cmp :r8d ,+symbol-widetag+) `(jne ,slow)
          '(mov :rax (@ (+ :rax 25))))        ; the name, (%SYMBOL-REF S 3)
    (slow-call 'string '(:rax) slow done))
  (single ctx))

(defprim djos-system::%set-aref1 (3) (args ctx)
  "(SETF (AREF A I) VALUE), its arguments the value, the array and the subscript."
  (let ((slow (new-label "SLOW")) (done (new-label "ASET")))
    (cg-args args)
    (branch-unless-tagged :rcx :ecx (djos-constants:widetag :simple-vector) slow)
    (branch-unless-index :rcx :r9 :r9b slow)
    (store-element `(@ (+ :rcx (* :r9 4) ,(element-offset 0))) :rax)
    (slow-call 'djos-system::set-aref1 '(:rax :rcx :r9) slow done))
  (single ctx))

(defun eq-constant? (node)
  "Is NODE a constant that is EQL only to what is EQ to it, whatever the unit: a symbol, character or fixnum?"
  (and (const-node? node)
       (let ((x (const-node/value node)))
         (or (symbolp x) (characterp x) (and (integerp x) (immediate-constant? x))))))

(defprim eql (2) (args ctx)
  "EQ decides, unless the first argument is a boxed number: then call the function (D181)."
  (cg-args args)
  (if (some #'eq-constant? args)
      (progn (emit '(cmp :rax :rcx)) (boolean-result 'je))
      (let ((first (djos-constants:widetag :bignum)) (last (djos-constants:widetag :double-float))
            (yes (new-label "EQL")) (no (new-label "NOTEQL")) (slow (new-label "SLOW")) (done (new-label "EQLDONE")))
        ;; the boxed numbers' widetags are consecutive (NUMBERP checks)
        (emit '(cmp :rax :rcx) `(je ,yes)
              '(mov :r8d :eax) `(and :r8d ,djos-constants:+lowtag-mask+)
              `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,no)
              `(mov :r8d (@ (+ :rax ,(- djos-constants:+other-lowtag+))))
              '(and :r8d 255) `(sub :r8d ,first) `(cmp :r8d ,(- last first)) `(jbe ,slow)
              `(:label ,no) `(mov :eax ,+nil+) `(jmp ,done)
              `(:label ,yes) `(mov :eax ,+t+))
        (slow-call 'eql '(:rax :rcx) slow done)))
  (single ctx))

;;; Two subscripts (D181).  A matrix is an ARRAY-HEADER whose storage is another object.  Its layout is in
;;; a static root, NIL or 0 until arrays.lisp has run, so a unit loaded before that calls the function.

(defparameter *array-header-slots*
  '(:data 1 :dimensions 2 :element-type 4 :displaced-to 6)
  "Elements of an ARRAY-HEADER instance (arrays.lisp), after its layout.")

(defun branch-unless-matrix (array low row column slow)
  "Go to SLOW unless ARRAY, whose low half is LOW, is an undisplaced ARRAY-HEADER of two dimensions over a
simple vector, and ROW and COLUMN are fixnums in range. Leave the storage in R11 and the element's index,
a fixnum, in R8. Clobber RDX. Every register holds a descriptor throughout."
  (flet ((element (slot) `(@ (+ ,array ,(element-offset (getf *array-header-slots* slot))))))
    (branch-unless-tagged array low (djos-constants:widetag :instance) slow)
    (emit `(mov :r8 (@ ,(djos-constants:static-root-address :array-layout)))
          `(cmp (@ (+ ,array ,(element-offset 0))) :r8) `(jne ,slow)
          `(cmp :qword ,(element :displaced-to) ,+nil+) `(jne ,slow)
          `(mov :r8 ,row) `(or :r8 ,column) '(test :r8b 1) `(jne ,slow)
          ;; the dimensions are a proper list of fixnums: it must have two
          `(mov :rdx ,(element :dimensions))
          `(cmp :rdx ,+nil+) `(je ,slow)
          `(cmp ,row (@ (+ :rdx -7))) `(jae ,slow)
          '(mov :rdx (@ (+ :rdx 1)))
          `(cmp :rdx ,+nil+) `(je ,slow)
          `(cmp ,column (@ (+ :rdx -7))) `(jae ,slow)
          `(cmp :qword (@ (+ :rdx 1)) ,+nil+) `(jne ,slow)
          ;; two tagged factors make four times the product, a fixnum too
          '(mov :r8 (@ (+ :rdx -7))) `(imul :r8 ,row) '(sar :r8 1) `(add :r8 ,column)
          `(mov :r11 ,(element :data))
          `(cmp :byte (@ (+ :r11 ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :simple-vector)) `(jne ,slow)
          `(cmp :r8 (@ (+ :r11 ,(- 8 djos-constants:+other-lowtag+)))) `(jae ,slow))))

(defprim djos-system::%aref2 (3) (args ctx)
  "(AREF A I J): read a matrix's element in place, and call AREF2 for any other array or an error."
  (let ((slow (new-label "SLOW")) (done (new-label "AREF")))
    (cg-args args)
    (branch-unless-matrix :rax :eax :rcx :r9 slow)
    (emit `(mov :rax (@ (+ :r11 (* :r8 4) ,(element-offset 0)))))
    (slow-call 'djos-system::aref2 '(:rax :rcx :r9) slow done))
  (single ctx))

(defprim djos-system::%set-aref2 (4) (args ctx)
  "(SETF (AREF A I J) VALUE), its arguments the value, the array and the subscripts. Only an array of
element type T takes any value."
  (let ((slow (new-label "SLOW")) (done (new-label "ASET")))
    (cg-args args)
    (branch-unless-matrix :rcx :ecx :r9 :r10 slow)
    (emit `(cmp :qword (@ (+ :rcx ,(element-offset (getf *array-header-slots* :element-type)))) ,+t+) `(jne ,slow))
    (store-element `(@ (+ :r11 (* :r8 4) ,(element-offset 0))) :rax)
    (slow-call 'djos-system::set-aref2 '(:rax :rcx :r9 :r10) slow done))
  (single ctx))

;;; Functions of a structure the unit defined (D177).  An instance whose layout is exactly the
;;; structure's is handled in place; for any other object the function itself decides: it accepts an
;;; instance of a structure that includes this one, and signals the errors.

(defprim djos-system::%structure-read (4) (args ctx)
  "Arguments: the object, the layout, and as constants the slot's index and the reader's name."
  (destructuring-bind (object layout index name) args
    (let ((slow (new-label "SLOW")) (done (new-label "SLOT")))
      (cg-args (list object layout))
      (branch-unless-tagged :rax :eax (djos-constants:widetag :instance) slow)
      (emit `(cmp (@ (+ :rax ,(element-offset 0))) :rcx) `(jne ,slow)
            `(mov :rax (@ (+ :rax ,(element-offset (const-node/value index))))))
      (slow-call (const-node/value name) '(:rax) slow done)))
  (single ctx))

(defprim djos-system::%structure-write (5) (args ctx)
  "Arguments: the value, the object, the layout, and as constants the slot's index and the writer's name."
  (destructuring-bind (value object layout index name) args
    (let ((slow (new-label "SLOW")) (done (new-label "SETSLOT")))
      (cg-args (list value object layout))
      (branch-unless-tagged :rcx :ecx (djos-constants:widetag :instance) slow)
      (emit `(cmp (@ (+ :rcx ,(element-offset 0))) :r9) `(jne ,slow))
      (store-element `(@ (+ :rcx ,(element-offset (const-node/value index)))) :rax)
      (slow-call (const-node/value name) '(:rax :rcx) slow done)))
  (single ctx))

(defprim djos-system::%structure-test (4) (args ctx)
  "Arguments: the object, the layout, an unused constant and the predicate's name. Only an instance
of another layout, perhaps of a structure that includes this one, needs the call."
  (destructuring-bind (object layout index name) args
    (declare (ignore index))
    (let ((slow (new-label "SLOW")) (no (new-label "NOTSTRUCT")) (done (new-label "STRUCT")) (end (new-label "TESTED")))
      (cg-args (list object layout))
      (branch-unless-tagged :rax :eax (djos-constants:widetag :instance) no)
      (emit `(cmp (@ (+ :rax ,(element-offset 0))) :rcx) `(jne ,slow) `(mov :eax ,+t+))
      (slow-call (const-node/value name) '(:rax) slow done)
      (emit `(jmp ,end) `(:label ,no) `(mov :eax ,+nil+) `(:label ,end))))
  (single ctx))

(defprim djos-system::%make-vector (1) (args ctx)
  "Require a fixnum length and invoke the kernel's simple-vector allocator for that many elements."
  (cg-args args) (check-fixnum :rax)
  (with-pseudo-atomic (emit '(call :generic-vector-alloc)))
  (single ctx))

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
        '(clc-mark-card :r8)
        '(mov :rax :r9))
  (pa-end) (single ctx))

(defprim djos-system::%object-length (1) (args ctx)
  "Strip any pointer lowtag before loading the tagged length word of a vector-shaped object."
  (cg-args args) (pa-begin) (emit '(and :rax -16) '(mov :rax (@ (+ :rax 8)))) (pa-end) (single ctx))

(defprim djos-system::%make-object (2) (args ctx)
  "Allocate a vector of the requested length and replace its header with the first argument's
widetag. Return the original other-pointer descriptor."
  (cg-args args)
  (with-pseudo-atomic
    (emit '(push :rax) '(mov :rax :rcx) '(call :generic-vector-alloc)
          '(pop :rcx) '(sar :rcx 1)
          `(mov (@ (+ :rax ,(- djos-constants:+other-lowtag+))) :rcx)))
  (single ctx))

(defprim djos-system::%make-instance-object (1) (args ctx)
  "Allocate an instance payload of the requested word count and install the instance widetag
without changing the allocator's other-pointer lowtag."
  (cg-args args)
  (with-pseudo-atomic
    (emit '(call :generic-vector-alloc)
          `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :instance))))
  (single ctx))

(defprim djos-system::%set-widetag (2) (args ctx)
  "Replace only the header's low byte with the supplied widetag, returning the original descriptor."
  (cg-args args) (pa-begin)
  (emit '(sar :rcx 1) '(mov :r8 :rax) '(and :r8 -16) '(mov (@ :r8) :cl))
  (pa-end) (single ctx))
