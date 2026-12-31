;;; -*- mode: lisp; -*-
;;; CLC compilation units: a list of toplevel forms becomes one COFF member whose first global
;;; symbol is the unit's entry.  The entry builds the unit's constant vector (symbols are interned
;;; by name at load time, so code never holds heap pointers), wraps the toplevel function in a
;;; closure and calls it.  The runtime unit (:RUNTIME T) also carries the assembly routines below,
;;; which later units reach through COFF symbols resolved by the kernel loader.

(in-package "DJOS-CLC")

(defvar *skip-failing-forms* nil
  "When true, a toplevel form that fails to compile is left out (and pushed on *SKIPPED-FORMS*)
instead of aborting the unit, and a constant that cannot be dumped becomes NIL.  For running large
external test suites.")
(defvar *skipped-forms* '()
  "Failed top-level forms paired with their printed diagnostics, newest first, when
*SKIP-FAILING-FORMS* allows compilation to continue.")

;;; Shared by generated functions and the runtime routines. Keep label allocation
;;; in CLC so expanding a unit twice produces the same branches and symbols.
(lap:deflapconstant clc-card-shift (symbol-value djos-constants:+card-shift+))
(lap:deflapconstant clc-card-dirty (symbol-value djos-constants:+card-dirty+))

(lap:deflapmacro clc-pa-enter ()
  `(add :qword ,(thread-operand +pa-offset+) 1))

(lap:deflapmacro clc-pa-leave (slow done)
  `((sub :qword ,(thread-operand +pa-offset+) 1)
    (jne ,done)
    (cmp :qword ,(thread-operand #.(djos-constants:thread-offset :preemption-pending)) 0)
    (jne ,slow)
    (cmp :qword ,(thread-operand #.(djos-constants:thread-offset :interrupt-pending)) 0)
    (je ,done)
    (:label ,slow)
    (call :generic-pa-yield)
    (:label ,done)))

;;; a section that contains no other (PA-BEGIN): the top byte of the depth is its flag
(lap:deflapmacro clc-leaf-enter ()
  `(mov :byte ,(thread-operand (+ +pa-offset+ 7)) 1))

(lap:deflapmacro clc-leaf-leave (slow done)
  `((mov :byte ,(thread-operand (+ +pa-offset+ 7)) 0)
    (cmp :qword ,(thread-operand #.(djos-constants:thread-offset :preemption-pending)) 0)
    (jne ,slow)
    (cmp :qword ,(thread-operand #.(djos-constants:thread-offset :interrupt-pending)) 0)
    (je ,done)
    (:label ,slow)
    (call :generic-pa-yield)
    (:label ,done)))

(lap:deflapmacro clc-mark-card (address-register)
  `((shr ,address-register clc-card-shift)
    (mov :byte (@ (+ :r12 ,address-register)) clc-card-dirty)))

(lap:deflapmacro clc-store-and-mark (address value scratch)
  `((mov ,address ,value)
    (lea ,scratch ,address)
    (clc-mark-card ,scratch)))

(defparameter *error-codes*
  '((:type-error . 0) (:undefined-function . 1) (:unbound-variable . 2) (:arity-error . 3)
    (:not-a-function . 4) (:no-catch . 5) (:dead-exit . 6) (:tls-exhausted . 7)
    (:stack-exhausted . 8) (:heap-exhausted . 9))
  "Map compiler error keywords to the numeric codes passed to the target Lisp error handler, the static root
:RUNTIME-ERROR, a function (handler code datum extra). Keep
these values in sync with the runtime's dispatch.")

(defconstant +stack-rearm-bytes+ (* 16 1024)
  "D115: how far above a thread's soft stack limit an unwind must land to put the limit back.")

(defun error-code (name)
  "Return the target error handler's numeric code for NAME, or NIL if no such compiler error is
registered."
  (cdr (assoc name *error-codes*)))

(defun call-error-handler (code message-label)
  "LAP: calls the Lisp error handler with CODE, RAX (datum) and R8 (extra); RAX = what it returns.
Without a handler, prints MESSAGE-LABEL's string and aborts."
  (let ((none (new-label "NOHANDLER")))
    `((push :rax) (push :r8)
      (mov :r9 ,(djos-constants:static-root-address :runtime-error))
      (mov :r9 (@ :r9))
      (mov :r10d :r9d) (and :r10d ,djos-constants:+lowtag-mask+)
      (cmp :r10d ,djos-constants:+fun-lowtag+) (jne ,none)
      (pop :r8) (pop :rax)
      ;; a frame, since the handler may return with RSP anywhere below its arguments (D46)
      (push :rbp) (mov :rbp :rsp)
      (push ,(fixnum-value code)) (push :rax) (push :r8)
      (mov :rax :r9)
      (mov :ecx 6)
      (call (@ (+ :rax ,(fun-element-offset 0))))
      (mov :rsp :rbp) (pop :rbp)
      (mov :rax :rdx)
      (ret)
      (:label ,none)
      (add :rsp 16)
      (lea :rax (@ ,message-label))
      (add :rax ,djos-constants:+other-lowtag+)
      (call :generic-write-string)
      (jmp :generic-abort))))

(defun float-routine (name unit-label single-op double-op)
  "LAP of one float routine: RAX and RCX = any two descriptors. It takes two floats of one format, or
one and a fixnum that format holds exactly. If the result is finite, R8 = 1 and RAX = the result; for
a comparison of ordered operands, RAX and RCX = fixnums in the same order. Otherwise R8 = 0 with RAX
and RCX unchanged, and the caller uses the generic function, which signals the errors. Clobbers RBX,
RDX, RDI, R9 and R10."
  (declare (ignore unit-label))
  (let* ((compare? (eq name :clc-float-compare)) (single-tag (djos-constants:widetag :single-float))
         (*code* '())
         (single (new-label "FSINGLE")) (refuse (new-label "FREFUSE")) (leave (new-label "FLEAVE")))
    (labels ((fixnum-operand (register xmm convert digits other)
               "Convert a fixnum of at most DIGITS bits in REGISTER, whose float is exact; go to OTHER
if it is no fixnum."
               (emit `(test ,(if (eq register :rax) :al :cl) 1) `(jne ,other)
                     `(mov :r9 ,register) `(sar :r9 ,(1+ digits)) '(add :r9 1) '(cmp :r9 1) `(ja ,leave)
                     `(mov :r9 ,register) '(sar :r9 1) `(,convert ,xmm :r9)))
             (single-operand (register xmm)
               (let ((float (new-label "FS")) (done (new-label "FSDONE")))
                 (fixnum-operand register xmm 'cvtsi2ss 24 float)
                 (emit `(jmp ,done) `(:label ,float)
                       `(cmp ,(if (eq register :rax) :al :cl) ,single-tag) `(jne ,leave)
                       `(mov :r9 ,register) '(shr :r9 32) `(movd ,xmm :r9d)
                       `(:label ,done))))
             (double-operand (register xmm)
               (let ((float (new-label "FD")) (done (new-label "FDDONE")))
                 (fixnum-operand register xmm 'cvtsi2sd 53 float)
                 (emit `(jmp ,done) `(:label ,float)
                       `(mov :r8d ,(if (eq register :rax) :eax :ecx)) `(and :r8d ,djos-constants:+lowtag-mask+)
                       `(cmp :r8d ,djos-constants:+other-lowtag+) `(jne ,leave)
                       `(cmp :byte (@ (+ ,register ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag :double-float))
                       `(jne ,leave))
                 (emit-load-double register xmm)
                 (emit `(:label ,done))))
             (succeed ()
               (pa-end)
               (emit '(mov :r8d 1) '(ret)))
             (order ()
               ;; parity: unordered, a NaN
               (let ((above (new-label "FABOVE")) (below (new-label "FBELOW")) (ordered (new-label "FORDER")))
                 (emit `(jp ,leave) `(ja ,above) `(jb ,below)
                       '(xor :eax :eax) `(jmp ,ordered)
                       `(:label ,above) `(mov :eax ,(fixnum-value 1)) `(jmp ,ordered)
                       `(:label ,below) `(mov :rax ,(fixnum-value -1))
                       `(:label ,ordered) '(xor :ecx :ecx)))))
      (emit '(:align 16) `(:global ,name) `(:label ,name)
            ;; two fixnums, whose sum or product overflowed
            '(mov :r8 :rax) '(or :r8 :rcx) '(test :r8b 1) `(je ,refuse))
      (pa-begin)
      (emit `(cmp :al ,single-tag) `(je ,single)
            `(cmp :cl ,single-tag) `(je ,single))
      (double-operand :rax :xmm0)
      (double-operand :rcx :xmm1)
      (emit `(,double-op :xmm0 :xmm1))
      ;; an exponent of all ones is an infinity or a NaN
      (if compare?
          (order)
          (progn (emit '(movq :r9 :xmm0) '(shl :r9 1) '(shr :r9 53) '(cmp :r9 #x7FF) `(je ,leave))
                 (emit-box-double)))
      (succeed)
      (emit `(:label ,single))
      (single-operand :rax :xmm0)
      (single-operand :rcx :xmm1)
      (emit `(,single-op :xmm0 :xmm1))
      (if compare?
          (order)
          (emit '(movd :r9d :xmm0) '(mov :r10d :r9d) '(and :r10d #x7F800000) '(cmp :r10d #x7F800000) `(je ,leave)
                '(mov :rax :r9) '(shl :rax 32) `(or :rax ,single-tag)))
      (succeed)
      (emit `(:label ,leave))
      (pa-end)
      (emit `(:label ,refuse) '(xor :r8d :r8d) '(ret)))
    (reverse *code*)))

(defun unwind-routine ()
  "CLC-UNWIND: run the cleanups between here and an unwind entry, then resume there."
  `(;; CLC-UNWIND: R8 = the target unwind entry; RAX/RCX (and the values buffer) are the values
    ;; in flight.  Runs the cleanups of the UNWIND-PROTECTs in between (each returns here),
    ;; then resumes the target with RSP at the entry and its bindings restored.
    (:align 16)
    (:global :clc-unwind)
    (:label :clc-unwind)
    (test :r8b 6) (jne :clc-unwind-start)
    (mov :r9 ,(thread-operand +chain-offset+))
    (:label :clc-unwind-check)
    (test :r9 :r9) (je :clc-unwind-dead)
    (cmp :r9 :r8) (je :clc-unwind-start)
    (mov :r9 (@ :r9))
    (jmp :clc-unwind-check)
    (:label :clc-unwind-start)
    ,(mask-interrupts)
    (:label :clc-unwind-loop)
    (mov :r9 ,(thread-operand +chain-offset+))
    (test :r8b 6) (je :clc-unwind-entry)
    (test :r8b 2) (jne :clc-unwind-debugger)
    (lea :r10 (@ (+ :r9 4)))
    (cmp :r10 :r8) (je :clc-install-continuation)
    (jmp :clc-unwind-entry)
    (:label :clc-unwind-debugger)
    ;; A debugger target is a frame boundary, not an installed catch.
    ;; Consume entries below it, including those owned by that frame.
    (test :r9 :r9) (je :clc-unwind-frame)
    (cmp :r9 :r8) (ja :clc-unwind-frame)
    (:label :clc-unwind-entry)
    (cmp :r9 :r8) (je :clc-unwind-arrive)
    (mov :r10 (@ :r9))
    (mov ,(thread-operand +chain-offset+) :r10)
    (cmp :dword (@ (+ :r9 ,(djos-constants:unwind-offset :kind))) ,(djos-constants:unwind-kind :protect))
    (jne :clc-unwind-loop)
    (push :r8)
    (mov :r8 (@ (+ :r9 ,(djos-constants:unwind-offset :bindings))))
    (call :clc-unbind-to)
    (pop :r8)
    (mov :r10 :r9)
    (call :clc-stack-rearm)
    (mov :rsp :r9)
    (mov :rbp (@ (+ :r9 ,(djos-constants:unwind-offset :frame))))
    ;; The cleanup runs masked, even if it replaces the pending exit.
    (mov :r10d (@ (+ :r9 ,(djos-constants:unwind-offset :mask))))
    (add :r10d 1)
    (mov ,(thread-operand +interrupt-mask-offset+) :r10d)
    (call :clc-step-landing)
    (jmp (@ (+ :r9 ,(djos-constants:unwind-offset :resume))))
    (:label :clc-unwind-arrive)
    (push :r8)
    (mov :r8 (@ (+ :r8 ,(djos-constants:unwind-offset :bindings))))
    (call :clc-unbind-to)
    (pop :r8)
    (mov :r10 :r8)
    (call :clc-stack-rearm)
    (mov :rsp :r8)
    (mov :rbp (@ (+ :r8 ,(djos-constants:unwind-offset :frame))))
    (mov :r10d (@ (+ :r8 ,(djos-constants:unwind-offset :mask))))
    (mov ,(thread-operand +interrupt-mask-offset+) :r10d)
    (call :clc-step-landing)
    (jmp (@ (+ :r8 ,(djos-constants:unwind-offset :resume))))))

(defun unwind-frame-routines ()
  "The stepper's part in an unwind, and the exits to a frame of the debugger's choice: its bindings undone, then a return
from it or a restart of it."
  `(;; CLC-STEP-LANDING (D196): an unwind goes on in the frame RBP.  If the stepper let a call
    ;; run without stopping and the exit leaves that call, stepping goes on from here; an
    ;; exit inside it does not concern the stepper.  Preserves every register.
    (:label :clc-step-landing)
    (cmp :qword ,(thread-operand (djos-constants:thread-offset :step-return)) 0)
    (je :clc-step-landing-done)
    (cmp :rbp ,(thread-operand (djos-constants:thread-offset :step-frame)))
    (jb :clc-step-landing-done)
    (mov :qword ,(thread-operand (djos-constants:thread-offset :step-return)) 0)
    (mov :qword ,(thread-operand (djos-constants:thread-offset :step-last-rip)) 0)
    (pushfq)
    (or :qword (@ :rsp) #x100)
    (popfq)
    (:label :clc-step-landing-done)
    (ret)
    (:label :clc-unwind-frame)
    (mov :r9 :r8)
    (and :r9 -8)
    (mov :r10 :r9)
    (call :clc-stack-rearm)
    (mov :r11 :r8)
    (mov :r8 ,(thread-operand +binding-offset+))
    (:label :clc-frame-bindings)
    (test :r8 :r8) (je :clc-frame-unbind)
    (cmp :r8 :r9) (ja :clc-frame-unbind)
    (mov :r8 (@ (+ :r8 16)))
    (jmp :clc-frame-bindings)
    (:label :clc-frame-unbind)
    (push :r11)
    (call :clc-unbind-to)
    (pop :r11)
    (mov :rbp :r9)
    (call :clc-step-landing)
    (mov :r10d ,(slot 3))
    (test :r11b 4) (jne :clc-frame-restart)
    (mov :rdx :rax)
    (mov :rsp :rbp) (pop :rbp)
    (mov ,(thread-operand +interrupt-mask-offset+) :r10d)
    (ret)
    (:label :clc-frame-restart)
    ;; Reuse the original argument words and return address, even for
    ;; a closure whose displayed name belongs to a different function.
    (mov :rax ,(slot 0))
    (mov :rcx ,(slot 1))
    (mov :rsp :rbp) (pop :rbp)
    (mov ,(thread-operand +interrupt-mask-offset+) :r10d)
    (jmp (@ (+ :rax ,(fun-element-offset 0))))))

(defun continuation-routines ()
  "Put a captured stack back and resume it: a continuation's, or the listener checkpoint's."
  `(;; The packet survives intervening cleanups as a single value.
    ;; Resume the capture site with a fresh thunk, not the receiver.
    (:label :clc-install-continuation)
    (mov :rdx (@ (+ :rax 33)))
    (mov :rcx (@ (+ :rax 9)))
    (mov :r9 (@ (+ :rax 17)))
    (mov :r10 (@ (+ :rax 25)))
    (mov :rax (@ (+ :rax 1)))
    ;; Shared with the SLS listener checkpoint: words, high address,
    ;; binding and exit heads in RAX/RCX/R9/R10, return value in RDX.
    (:global :clc-install-stack)
    (:label :clc-install-stack)
    (clc-pa-enter)
    (sar :rcx 1) (sar :r9 1) (sar :r10 1)
    (mov :r8 (@ (+ :rax -7))) (sar :r8 1)
    (sub :r8 ,djos-constants:+tls-slots+)
    (shl :r8 3) (sub :rcx :r8) (mov :r11 :rcx)
    (lea :rsi (@ (+ :rax 1)))
    (lea :rdi (@ (+ :r13 ,djos-constants:+tls-start+)))
    (mov :ecx ,djos-constants:+tls-slots+)
    (cld) (rep (movs :qword))
    (mov :rsp :r11) (mov :rdi :r11) (mov :rcx :r8) (shr :rcx 3)
    (rep (movs :qword))
    (mov ,(thread-operand +binding-offset+) :r9)
    (mov ,(thread-operand +chain-offset+) :r10)
    (mov :r10 :rsp)
    (call :clc-stack-rearm)
    (pop :rbp)
    (clc-pa-leave :clc-install-slow :clc-install-done)
    (mov :rax :rdx) (mov :ecx 2) (ret)
    (:label :clc-unwind-dead)
    (mov :rax :r8)
    (mov :r8d ,+nil+)
    ,@(call-error-handler (error-code :dead-exit) (literal-label "CLC: exit to a block or tag that no longer exists"))))

(defun throw-routines ()
  "CLC-STACK-REARM, for an unwind that leaves the handling of an exhausted stack, and CLC-THROW."
  `(;; CLC-STACK-REARM (D115): R10 = the RSP an unwind resumes at.  A thread whose stack
    ;; limit was lowered (or cleared) to handle CONTROL-STACK-EXHAUSTED gets it back once
    ;; the unwind lands +STACK-REARM-BYTES+ above it.  Clobbers R10 and R11.
    (:label :clc-stack-rearm)
    (mov :r11 ,(thread-operand (djos-constants:thread-offset :control-stack-guard)))
    (test :r11 :r11)
    (je :clc-stack-rearm-done)
    (add :r11 ,(+ djos-constants:+large-page-bytes+ djos-constants:+stack-soft-limit-bytes+))
    (cmp :r11 ,(thread-operand (djos-constants:thread-offset :stack-limit)))
    (je :clc-stack-rearm-done)
    (sub :r10 :r11)
    (cmp :r10 ,+stack-rearm-bytes+)
    (jl :clc-stack-rearm-done)
    (mov ,(thread-operand (djos-constants:thread-offset :stack-limit)) :r11)
    (:label :clc-stack-rearm-done)
    (ret)
    ;; CLC-THROW: R8 = the catch tag, RAX/RCX the values
    (:align 16)
    (:global :clc-throw)
    (:label :clc-throw)
    (mov :r9 ,(thread-operand +chain-offset+))
    (:label :clc-throw-search)
    (test :r9 :r9) (je :clc-throw-none)
    (cmp :dword (@ (+ :r9 ,(djos-constants:unwind-offset :kind))) ,(djos-constants:unwind-kind :catch))
    (jne :clc-throw-next)
    (cmp (@ (+ :r9 ,(djos-constants:unwind-offset :tag))) :r8) (jne :clc-throw-next)
    (mov :r8 :r9)
    (jmp :clc-unwind)
    (:label :clc-throw-next)
    (mov :r9 (@ :r9))
    (jmp :clc-throw-search)
    (:label :clc-throw-none)
    (mov :rax :r8)
    (mov :r8d ,+nil+)
    ,@(call-error-handler (error-code :no-catch) (literal-label "CLC: throw to a tag with no catch"))))

(defun special-variable-routines ()
  "A special variable's value in this thread, read and set, and the TLS index it gets when first bound."
  `(;; CLC-SPECIAL-REF: RAX = a heap symbol; RAX = its value in this thread (its TLS
    ;; cell, unless that says not bound here or it has no TLS index; else its value
    ;; cell), the unbound marker included.  Clobbers R8.
    (:align 16)
    (:global :clc-special-ref)
    (:label :clc-special-ref)
    (mov :r8 (@ (+ :rax ,(- djos-constants:+other-lowtag+))))
    (shr :r8 32)
    (je :clc-special-ref-global)
    (mov :r8 (@ (+ :r13 :r8)))
    (cmp :r8 ,+no-tls+)
    (je :clc-special-ref-global)
    (mov :rax :r8)
    (ret)
    (:label :clc-special-ref-global)
    (mov :rax (@ (+ :rax ,(element-offset 0))))
    (ret)
    ;; CLC-SPECIAL-SET: RAX = a heap symbol, RCX = a value: sets its binding in this
    ;; thread, or else its global value.  Clobbers R8.
    (:align 16)
    (:global :clc-special-set)
    (:label :clc-special-set)
    (mov :r8 (@ (+ :rax ,(- djos-constants:+other-lowtag+))))
    (shr :r8 32)
    (je :clc-special-set-global)
    (cmp :qword (@ (+ :r13 :r8)) ,+no-tls+)
    (je :clc-special-set-global)
    (mov (@ (+ :r13 :r8)) :rcx)
    (ret)
    (:label :clc-special-set-global)
    (clc-pa-enter)
    (clc-store-and-mark (@ (+ :rax ,(element-offset 0))) :rcx :r8)
    (clc-pa-leave :clc-special-set-slow :clc-special-set-done)
    (ret)
    ;; CLC-TLS-INDEX: RAX = a heap symbol; R8 = its TLS index, which it is given now if
    ;; it has none (THREADS.md 4).  Preserves every other register.
    (:align 16)
    (:global :clc-tls-index)
    (:label :clc-tls-index)
    (mov :r8 (@ (+ :rax ,(- djos-constants:+other-lowtag+))))
    (shr :r8 32)
    (jne :clc-tls-index-done)
    ;; one pseudo-atomic section holding the TLS lock (D45 step 5): no other thread, on
    ;; this CPU or another, takes an index meanwhile, and the holder is never preempted
    (clc-pa-enter)
    (push :r9)
    (push :r10)
    (mov :r10 ,+tls-lock-address+)
    (:label :clc-tls-lock)
    (mov :r9d 1)
    (xchg (@ :r10) :r9)
    (test :r9 :r9)
    (jne :clc-tls-lock)
    (mov :r8 (@ (+ :rax ,(- djos-constants:+other-lowtag+))))
    (shr :r8 32)
    (jne :clc-tls-unlock)            ; another thread gave the symbol one meanwhile
    (mov :r8 (@ ,+tls-next-address+))
    (cmp :r8 ,+values-offset+)
    (jae :clc-tls-exhausted)
    (lea :r9 (@ (+ :r8 8)))
    (mov (@ ,+tls-next-address+) :r9)
    (mov :r9 :r8)
    (shl :r9 32)
    (or (@ (+ :rax ,(- djos-constants:+other-lowtag+))) :r9)
    (:label :clc-tls-unlock)
    (mov :qword (@ :r10) 0)
    (pop :r10)
    (pop :r9)
    (clc-pa-leave :clc-tls-index-slow :clc-tls-index-done)
    (ret)
    (:label :clc-tls-exhausted)
    (mov :qword (@ :r10) 0)
    (pop :r10)
    (pop :r9)
    (clc-pa-leave :clc-tls-error-slow :clc-tls-error-done)
    (mov :r8d ,+nil+)
    ,@(call-error-handler (error-code :tls-exhausted) (literal-label "CLC: no TLS index is left"))))

(defun unbind-routine ()
  "CLC-UNBIND-TO."
  `(;; CLC-UNBIND-TO: undoes bindings until the binding chain is R8.  Preserves RAX, RCX,
    ;; R8, R9; clobbers R10, R11.
    (:align 16)
    (:global :clc-unbind-to)
    (:label :clc-unbind-to)
    (mov :r10 ,(thread-operand +binding-offset+))
    (cmp :r10 :r8) (je :clc-unbind-done)
    (test :r10 :r10) (je :clc-unbind-done)
    (mov :r11 (@ (+ :r10 8)))
    (mov :r11 (@ (+ :r11 ,(- djos-constants:+other-lowtag+))))
    (shr :r11 32)
    (push :rax)
    (mov :rax (@ :r10))
    (mov (@ (+ :r13 :r11)) :rax)
    (pop :rax)
    (mov :r10 (@ (+ :r10 16)))
    (mov ,(thread-operand +binding-offset+) :r10)
    (jmp :clc-unbind-to)
    (:label :clc-unbind-done)
    (ret)))

(defun function-designator-routines ()
  "The entry of funcallable instances, and CLC-COERCE-FUNCTION."
  `(;; CLC-FIN-TRAMPOLINE: the entry of every funcallable instance (RUNTIME.md 2.1).  RAX = the
    ;; instance; calls its instance function (element 2) with the arguments as they are
    (:align 16)
    (:global :clc-fin-trampoline)
    (:label :clc-fin-trampoline)
    (mov :rax (@ (+ :rax ,(fun-element-offset 2))))
    (jmp (@ (+ :rax ,(fun-element-offset 0))))
    ;; CLC-COERCE-FUNCTION: RAX = a function designator that is not a function
    (:align 16)
    (:global :clc-coerce-function)
    (:label :clc-coerce-function)
    (mov :r8d :eax) (and :r8d ,djos-constants:+lowtag-mask+)
    (cmp :r8d ,djos-constants:+other-lowtag+) (jne :clc-coerce-bad)
    (cmp :byte (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,+symbol-widetag+) (jne :clc-coerce-bad)
    (mov :r8 :rax)
    (mov :rax (@ (+ :rax ,(element-offset 1))))
    (mov :r9d :eax) (and :r9d ,djos-constants:+lowtag-mask+)
    (cmp :r9d ,djos-constants:+fun-lowtag+) (jne :clc-coerce-undefined)
    (ret)
    (:label :clc-coerce-undefined)
    (mov :rax :r8)
    (jmp :clc-undefined-function)
    (:label :clc-coerce-bad)
    (mov :r8d ,+nil+)
    ,@(call-error-handler (error-code :not-a-function) (literal-label "CLC: not a function"))))

(defun error-entry-routines ()
  "Where compiled code goes for an undefined function, an unbound variable, a type error or a wrong argument count."
  `((:align 16)
    (:global :clc-undefined-function)
    (:label :clc-undefined-function)
    (mov :r8d ,+nil+)
    ,@(call-error-handler (error-code :undefined-function) (literal-label "CLC: undefined function"))
    (:align 16)
    (:global :clc-unbound-variable)
    (:label :clc-unbound-variable)
    (mov :r8d ,+nil+)
    ,@(call-error-handler (error-code :unbound-variable) (literal-label "CLC: unbound variable"))
    (:align 16)
    (:global :clc-type-error)
    (:label :clc-type-error)
    ,@(call-error-handler (error-code :type-error) (literal-label "CLC: type error"))
    ;; CLC-ARITY-ERROR is jumped to from a function's entry, inside its frame: RAX = the
    ;; function, RCX = the argument count.  If the handler returns, so does the function.
    (:align 16)
    (:global :clc-arity-error)
    (:label :clc-arity-error)
    (mov :r8 :rcx)
    (call :clc-arity-error-handler)
    (mov :rdx :rax)
    (mov :ecx 2)
    (mov :rsp :rbp)
    (pop :rbp)
    (ret)))

(defun stack-exhaustion-routine ()
  "CLC-STACK-EXHAUSTED: signal that the control stack, or the heap, is nearly used up; and the handler of
CLC-ARITY-ERROR."
  `(;; CLC-STACK-EXHAUSTED (D115) is jumped to from a function's entry, inside its frame,
    ;; or from APPLY's loop that pushes the arguments, when RSP is below the thread's
    ;; stack limit.  The first time
    ;; it lowers the limit to +STACK-HANDLER-LIMIT-BYTES+ above the stack's end, so that
    ;; the handlers have room; running out again while they run clears it, and the
    ;; kernel's reserves and the guard end the thread (D114).  If the handler returns,
    ;; so does the function, with its value.
    (:align 16)
    (:global :clc-stack-exhausted)
    (:label :clc-stack-exhausted)
    ;; a stack limit of -1 is the kernel's heap-low signal (the heap's reserve is in use),
    ;; not a stack overflow: the limit goes back to what it was and HEAP-EXHAUSTED is signalled
    (cmp :qword ,(thread-operand (djos-constants:thread-offset :stack-limit)) -1)
    (jne :clc-stack-exhausted-stack)
    (mov :r8 ,(thread-operand (djos-constants:thread-offset :control-stack-guard)))
    (test :r8 :r8)
    (je :clc-heap-low-limit)
    (add :r8 ,(+ djos-constants:+large-page-bytes+ djos-constants:+stack-soft-limit-bytes+))
    (:label :clc-heap-low-limit)
    (mov ,(thread-operand (djos-constants:thread-offset :stack-limit)) :r8)
    (mov :r8d ,+nil+)
    (call :clc-heap-low-handler)
    (mov :rdx :rax)
    (mov :ecx 2)
    (mov :rsp :rbp)
    (pop :rbp)
    (ret)
    (:label :clc-heap-low-handler)
    ,@(call-error-handler (error-code :heap-exhausted) (literal-label "CLC: heap exhausted"))
    (:label :clc-stack-exhausted-stack)
    (mov :r8 ,(thread-operand (djos-constants:thread-offset :control-stack-guard)))
    (add :r8 ,(+ djos-constants:+large-page-bytes+ djos-constants:+stack-soft-limit-bytes+))
    (cmp :r8 ,(thread-operand (djos-constants:thread-offset :stack-limit)))
    (jne :clc-stack-exhausted-again)
    (sub :r8 ,(- djos-constants:+stack-soft-limit-bytes+ djos-constants:+stack-handler-limit-bytes+))
    (mov ,(thread-operand (djos-constants:thread-offset :stack-limit)) :r8)
    (jmp :clc-stack-exhausted-signal)
    (:label :clc-stack-exhausted-again)
    (mov :qword ,(thread-operand (djos-constants:thread-offset :stack-limit)) 0)
    (:label :clc-stack-exhausted-signal)
    (mov :r8d ,+nil+)
    (call :clc-stack-exhausted-handler)
    (mov :rdx :rax)
    (mov :ecx 2)
    (mov :rsp :rbp)
    (pop :rbp)
    (ret)
    (:label :clc-stack-exhausted-handler)
    ,@(call-error-handler (error-code :stack-exhausted) (literal-label "CLC: control stack exhausted"))
    (:label :clc-arity-error-handler)
    ,@(call-error-handler (error-code :arity-error) (literal-label "CLC: wrong number of arguments"))))

(defun runtime-routines ()
  "Generate the shared LAP support code for runtime units, including error dispatch, dynamic
binding, multiple values and nonlocal transfers.  The second value is the literals it adds, messages."
  (let ((*unit-literals* *unit-literals*))
    (let ((routines
           `(,@(unwind-routine)
            ,@(unwind-frame-routines)
            ,@(continuation-routines)
            ,@(throw-routines)
            ,@(mapcan (lambda (routine) (apply #'float-routine routine)) *float-routines*)
            ,@(special-variable-routines)
            ,@(unbind-routine)
            ,@(function-designator-routines)
            ,@(error-entry-routines)
            ,@(stack-exhaustion-routine))))
      (values routines *unit-literals*))))

;;; ------------------------------------------------------------------------------------------
;;; Constant building

(defun uninterned? (x)
  "Whether X is a symbol without a home package, which the loader makes afresh for each unit."
  (and (symbolp x) (null (symbol-package x))))

(defun uninterned-symbols-in (constants)
  "Collect uninterned symbols in reverse discovery order, visiting shared subtrees only once
across the entire unit. Interned symbols and other atomic constants need no table entries."
  (let ((seen (make-hash-table :test #'eq)) (symbols nil))
    (labels ((visit (x)
               (when (and (or (consp x) (simple-vector-p x)
                              (uninterned? x))
                          (not (gethash x seen)))
                 (setf (gethash x seen) t)
                 (cond ((consp x) (visit (car x)) (visit (cdr x)))
                       ((simple-vector-p x) (map nil #'visit x))
                       (t (push x symbols))))))
      (mapc #'visit constants))
    symbols))

(defun number-constant-layout (x)
  "The widetag and elements of the boxed number X on the target (numbers.lisp, D38)."
  (etypecase x
    (integer (values (djos-constants:widetag :bignum)
                     (cons (if (minusp x) -1 1)
                           (let ((digits '()))
                             (do ((m (abs x) (ash m -30)))
                                 ((zerop m) (nreverse digits))
                               (push (ldb (byte 30 0) m) digits))))))
    (ratio (values (djos-constants:widetag :ratio) (list (numerator x) (denominator x))))
    (double-float (let ((bits (double-float-word x)))
                    (values (djos-constants:widetag :double-float) (list (ldb (byte 32 32) bits) (ldb (byte 32 0) bits)))))
    (complex (values (djos-constants:widetag :complex) (list (realpart x) (imagpart x))))))

(defvar *verify-ir* nil
  "When true, the unit checks the IR of each of its functions after conversion and after analysis
(clc-ir.lisp VERIFY-IR).")

(defun prepare-function (fn)
  "Analyzes the root function FN and, when *OPTIMIZE*, optimizes it, lifts its local functions and
hoists and drifts its closures (each of which analyzes it again), finds extents, verifying its IR after each phase when
*VERIFY-IR*, and infers its types.  Returns FN."
  (when *verify-ir* (verify-ir fn))
  (analyze-function fn)
  (when *verify-ir* (verify-ir fn :analyzed t))
  (when *optimize*
    (optimize-function fn)
    (when *verify-ir* (verify-ir fn :analyzed t))
    (unless (or (fn/raw fn) (null *lambda-lifting*))
      (when *variable-versions*
        (optimize-versions fn)
        (when *verify-ir* (verify-ir fn :analyzed t)))
      (lift-and-drift fn)
      (when *frame-allocation* (find-extents fn))
      (when *verify-ir* (map-unit-functions (lambda (fn) (verify-ir fn :analyzed t)) fn))
      (if *infer-types* (infer-and-unbox fn) (resolve-versions fn))
      (when *verify-ir* (map-unit-functions (lambda (fn) (verify-ir fn :analyzed t)) fn))))
  fn)

(defun packed-literal-tree (tree)
  "Encode large tables of unsigned integers, byte strings and interned symbols
as a byte string instead of generating initialization code for every cons.
Reverse prefix order lets the loader rebuild even long lists without recursion."
  (let ((bytes nil) (count 0))
    (let visit ((x tree))
      (cond ((null x) (push (code-char 0) bytes))
            ((consp x)
             (push (code-char 1) bytes)
             (visit (car x))
             (visit (cdr x)))
            ((typep x '(unsigned-byte 64))
             (incf count)
             (dotimes (i 8) (push (code-char (ldb (byte 8 (* i 8)) x)) bytes))
             (push (code-char 2) bytes))
            ((and (stringp x) (immediate-constant? x))
             (incf count)
             (let copy ((i (length x)))
               (unless (zerop i)
                 (push (char x (1- i)) bytes)
                 (copy (1- i))))
             (dotimes (i 4) (push (code-char (ldb (byte 8 (* i 8)) (length x))) bytes))
             (push (code-char 3) bytes))
            ((and (symbolp x) (symbol-package x))
             (push (code-char 4) bytes)
             (visit (symbol-name x))
             (visit (target-package-name x)))
            (t (return-from packed-literal-tree nil))))
    (when (>= count 256) (coerce bytes 'simple-string))))

(defun constant-builder-fn (vector-var)
  "A raw function whose body builds the unit's constant vector."
  (let* ((builder (make-fn :name (intern (format nil "%BUILD-CONSTANTS-~A" *unit-name*) "DJOS-SYSTEM") :raw t))
         (*current-fn* builder)
         (constants (reverse *unit-constant-list*))
         (uninterned (uninterned-symbols-in constants)))
    (setf (var/owner vector-var) builder)   ; made before BUILDER, which it belongs to
    (dolist (u uninterned) (unless (gethash u *unit-constants*)
                             (push u *unit-constant-list*)
                             (setf (gethash u *unit-constants*) (hash-table-count *unit-constants*))))
    (let* ((constants (reverse *unit-constant-list*))
           (n (length constants)))
      (labels ((ref (x)
                 (cond ((immediate-constant? x) (const x))
                       ((uninterned? x)
                        (make-prim-node 'svref (list (make-ref-node vector-var) (const (gethash x *unit-constants*)))))
                       (t (build x))))
               (build-top (x)
                 (let ((packed (and (consp x) (packed-literal-tree x))))
                   (if packed
                       (make-prim-node (sys "%RAW-CALL")
                                       (list (const (sys "%UNPACK-INTEGER-TREE")) (const packed)))
                       (build x))))
               (build (x)
                 (cond ((immediate-constant? x) (const x))
                       ((symbolp x)
                        (if (symbol-package x)
                            (make-prim-node (sys "%RAW-CALL")
                                            (list (const (sys "%INTERN-FOR-LOAD")) (build (symbol-name x))
                                                  (build (target-package-name x))))
                            (make-prim-node (sys "%RAW-CALL")
                                            (list (const (sys "%MAKE-SYMBOL-FOR-LOAD")) (build (symbol-name x))))))
                       ((consp x) (make-prim-node 'cons (list (ref (car x)) (ref (cdr x)))))
                       ((simple-vector-p x)
                        (let ((tmp (make-var (gensym "V") nil builder)))
                          (make-bind-node (list tmp) (list (make-prim-node (sys "%MAKE-VECTOR") (list (const (length x)))))
                                          (make-seq-node (append (let ((sets '()))
                                                                   (dotimes (i (length x) (nreverse sets))
                                                                     (push (make-prim-node (sys "%SVSET")
                                                                                           (list (make-ref-node tmp) (const i) (ref (svref x i))))
                                                                           sets)))
                                                                 (list (make-ref-node tmp)))))))
                       ((typep x '(or integer ratio double-float complex))
                        (multiple-value-bind (widetag elements) (number-constant-layout x)
                          (object widetag elements)))
                       ((stringp x)
                        ;; a string with characters from 256 up (the others are literals in the
                        ;; code): a SIMPLE-CHARACTER-STRING, a word per character
                        (object (djos-constants:widetag :simple-character-string) (coerce x 'list)))
                       (*skip-failing-forms*
                        (push (cons x "undumpable constant") *skipped-forms*)
                        +nil-node+)
                       (t (error "CLC cannot yet dump the constant ~S" x))))
               (object (widetag elements)
                 (let ((tmp (make-var (gensym "N") nil builder)))
                   (make-bind-node (list tmp)
                                   (list (make-prim-node (sys "%MAKE-OBJECT") (list (const widetag) (const (length elements)))))
                                   (make-seq-node (append (let ((i -1))
                                                            (mapcar (lambda (e)
                                                                      (incf i)
                                                                      (make-prim-node (sys "%OBJECT-SET")
                                                                                      (list (make-ref-node tmp) (const i) (ref e))))
                                                                    elements))
                                                          (list (make-ref-node tmp))))))))
        (setf (fn/body builder)
              (make-bind-node (list vector-var)
                              (list (make-prim-node (sys "%MAKE-VECTOR") (list (const n))))
                              (make-seq-node
                               (append
                                ;; uninterned symbols first: other constants refer to them
                                (let ((i -1))
                                  (mapcan (lambda (x)
                                            (incf i)
                                            (when (uninterned? x)
                                              (list (make-prim-node (sys "%SVSET") (list (make-ref-node vector-var) (const i) (build x))))))
                                          constants))
                                (let ((i -1))
                                  (mapcan (lambda (x)
                                            (incf i)
                                            (unless (or (uninterned? x)
                                                        (and (consp x) (eq (car x) :ltv)))
                                              (list (make-prim-node (sys "%SVSET") (list (make-ref-node vector-var) (const i) (build-top x))))))
                                          constants))
                                (list (make-ref-node vector-var))))))
        (prepare-function builder)))))

;;; ------------------------------------------------------------------------------------------
;;; Units

(defun process-unit-form (form)
  "Process an ordinary or raw definition in the current unit. Normally errors propagate;
in skip mode record the failing form and diagnostic in *SKIPPED-FORMS* and return NIL."
  (if *skip-failing-forms*
      (handler-case (let ((*skip-failing-forms* nil)) (process-unit-form form))
        (error (e) (push (cons form (princ-to-string e)) *skipped-forms*) nil))
      (process-unit-form-1 form)))

(defun process-unit-form-1 (form)
  "Convert a raw definition directly to a root function; otherwise process FORM for its
compile-time effects and unit initialization code."
  (if (and (consp form) (eq (car form) (sys "%DEFUN-RAW")))
      (destructuring-bind (name lambda-list &rest body) (rest form)
        (let ((*current-fn* nil))
          (closure-node/fn (convert-lambda lambda-list body nil name :raw t))))
      (progn (process-toplevel form nil nil) nil)))

;;; Restricted units have no load-time code, closure table or runtime dependencies.

(defun check-restricted-function (fn functions)
  "Check the expanded IR, including dead code, before any optimization can hide an effect."
  (labels ((reject (what)
             (error "Restricted CLC ~S: disallowed ~S" (fn/name fn) what))
           (walk (node)
             (case (node/kind node)
               ((:if :seq :ref :set :block :tagbody))
               (:go (when (go-node/id node) (reject :nonlocal-go)))
               (:return (when (return-node/id node) (reject :nonlocal-return)))
               (:bind
                (dolist (var (bind-node/vars node))
                  (when (or (var/special var) (var-boxed? var)) (reject (var/name var)))))
               (:const
                (let ((x (const-node/value node)))
                  (unless (and (immediate-constant? x) (not (stringp x))) (reject x))))
               (:prim
                (let ((name (prim-node/name node)))
                  (cond ((eq name 'djos-system::%arg)
                         (let ((index (first (prim-node/args node))))
                           (unless (and (const-node? index) (integerp (const-node/value index))
                                        (<= 0 (const-node/value index)) (< (const-node/value index) (fn/nreq fn)))
                             (reject name))))
                        ((not (member name '(eq null not djos-system::fixnum?
                                             djos-system::%fx+ djos-system::%fx- djos-system::%fx*
                                             djos-system::%fx< djos-system::%fx= djos-system::%fx-ash djos-system::%fx-and
                                             djos-system::%mem-ref-word djos-system::%mem-set-word djos-system::%mem-u64<
                                             djos-system::%mem-ref8 djos-system::%mem-ref16 djos-system::%mem-ref32
                                             djos-system::%mem-set8 djos-system::%mem-set16 djos-system::%mem-set32)))
                         (reject name)))))
               (:gcall
                (let* ((name (gcall-node/name node)) (callee (gethash name functions)))
                  (unless callee (reject name))
                  (unless (= (fn/nreq callee) (length (gcall-node/args node)))
                    (error "Restricted CLC ~S: wrong argument count for ~S" (fn/name fn) name))))
               (otherwise (reject (node/kind node))))
             (map-children #'walk node)))
    (walk (fn/body fn))))

(defun restricted-frame-depth (instruction depth)
  "Only the fixed prologue, epilogue and %RESOLVE-PSEUDO's frame-relative resets may move the frame."
  (destructuring-bind (op dst src) instruction
    (cond ((and (equal instruction '(mov :rbp :rsp)) (= depth 16)) depth)
          ((equal instruction '(mov :rsp :rbp)) 16)
          ((and (eq op 'sub) (eq dst :rsp) (typep src '(integer 0 *))) (+ depth src))
          ((and (eq op 'lea) (eq dst :rsp))
           (destructuring-bind (at (plus base offset)) src
             (unless (and (eq at '@) (eq plus '+) (eq base :rbp) (integerp offset)
                          (<= (- 16 depth) offset 0))
               (error "Restricted CLC: invalid stack reset ~S" instruction))
             (- 16 offset)))
          (t (error "Restricted CLC: unexpected frame operation ~S" instruction)))))

(defun restricted-stack-use (code callee-use)
  "Walk the emitted control flow. Depth is bytes below the caller's RSP just before CALL.
Each join (including a loop header) must have one depth. CALLEE-USE includes its return PC
but not arguments, which have already been pushed here."
  (let ((labels (make-hash-table :test #'eq)) (seen (make-hash-table :test #'eq))
        (pending nil) (peak 0))
    (mapl (lambda (tail)
            (when (eq (caar tail) :label)
              (setf (gethash (cadar tail) labels) tail)))
          code)
    (flet ((enqueue (tail depth)
             (unless (and tail (>= depth 8)) (error "Restricted CLC: invalid stack or missing RET"))
             (let ((old (gethash tail seen)))
               (cond ((not old) (setf (gethash tail seen) depth) (push tail pending))
                     ((/= old depth) (error "Restricted CLC: unequal stack depths at ~S" (car tail)))))))
      (enqueue code 8)
      (let next ()
        (when pending
          (let* ((tail (pop pending)) (depth (gethash tail seen))
                 (instruction (car tail)) (op (first instruction)) (dst (second instruction)))
            (setf peak (max peak depth))
            (case op
              ((:label :align :global cmp test))
              (push (incf depth 8))
              (pop (unless (member dst '(:rbp :rax :rcx :r9 :r10)) (error "Restricted POP: ~S" instruction))
                   (decf depth 8))
              (call (setf peak (max peak (+ depth (funcall callee-use dst)))))
              ((jmp je jne jl jge jg jle jb jae ja jbe)
               (enqueue (gethash dst labels) depth))
              (ret (unless (= depth 8) (error "Restricted CLC: unbalanced RET")))
              ((mov movzx xor and or shl sar imul add sub lea)
               (when (member dst '(:rsp :esp :sp :spl :rbp :ebp :bp :bpl))
                 (setq depth (restricted-frame-depth instruction depth))))
              (otherwise (error "Restricted CLC: unexpected instruction ~S" instruction)))
            (unless (member op '(jmp ret)) (enqueue (cdr tail) depth)))
          (next))))
    peak))

(defun compile-restricted-unit (forms budget)
  "Compile fixed-arity DEFUNs to a closed set of raw entries. Return LAP and (name . bytes)
pairs including each entry's arguments. The external caller must supply the stated arity,
the verified stack space, valid memory operands and exclusion from preemption and GC."
  (unless (and (integerp budget) (plusp budget) (consp forms))
    (error "Restricted CLC needs DEFUNs and a positive byte budget"))
  (let ((*restricted-conversion* t) (*current-fn* nil) (*ltv-forms* nil) (*ltv-cells* nil) (*literal-cells* nil) (*toplevel-nodes* nil)
        (functions (make-hash-table :test #'eq)) (entries (make-hash-table :test #'eq))
        (bounds (make-hash-table :test #'eq)) (ordered nil))
    (dolist (form forms)
      (destructuring-bind (operator name parameters &rest body) form
        (unless (and (eq operator 'defun) (symbolp name) name (not (eq name t))
                     (not (keywordp name)) (listp parameters)
                     (every (lambda (p) (and (symbolp p) (not (member p lambda-list-keywords)))) parameters)
                     (not (gethash (raw-label name) entries)))
          (error "Restricted CLC: expected a unique fixed-arity DEFUN, got ~S" form))
        (let ((fn (closure-node/fn (convert-lambda parameters (local-function-body name body) nil name :raw t))))
          (setf (gethash name functions) fn (gethash (raw-label name) entries) fn)
          (push fn ordered))))
    (when (or *ltv-forms* *ltv-cells* *toplevel-nodes*)
      (error "Restricted CLC: load-time code is not allowed"))
    (setq ordered (nreverse ordered))
    (dolist (fn ordered)
      (analyze-function fn)
      (verify-ir fn :analyzed t)
      (check-restricted-function fn functions)
      (setf (gethash (fn-entry-label fn) entries) (cg-function fn t)))
    (labels ((bound (label)
               (let ((known (gethash label bounds)) (code (gethash label entries)))
                 (unless code (error "Restricted CLC: unchecked call ~S" label))
                 (when (eq known :active) (error "Restricted CLC: recursive call ~S" label))
                 (or known
                     (progn
                       (setf (gethash label bounds) :active)
                       (setf (gethash label bounds) (restricted-stack-use code #'bound)))))))
      (let ((report
              (mapcar (lambda (fn)
                        (let ((bytes (+ (* 8 (fn/nreq fn)) (bound (fn-entry-label fn)))))
                          (when (> bytes budget)
                            (error "Restricted CLC ~S needs ~D stack bytes, budget ~D" (fn/name fn) bytes budget))
                          (cons (fn/name fn) bytes)))
                      ordered)))
        (values (fold-right (lambda (fn tail) (append (gethash (fn-entry-label fn) entries) tail))
                            ordered nil)
                report)))))

(defun compile-unit-to-lap (forms &key (name "U") runtime (restricted-stack-bytes nil restricted?))
  "LAP for the toplevel FORMS: a list of forms already read, or a function that returns the next
form, or a second value true when there are no more (COMPILE-FILE reads each form after processing
the one before it, which may change *PACKAGE*).  With RUNTIME, the unit also holds the runtime
routines and initialises the unwind and binding chains. With RESTRICTED-STACK-BYTES, compile
only standalone raw entries, returning their verified byte bounds as a second value."
  (when restricted?
    (when runtime (error "Restricted CLC cannot include the ordinary runtime"))
    (let ((*unit-name* name) (*label-counter* 0))
      (return-from compile-unit-to-lap (compile-restricted-unit forms restricted-stack-bytes))))
  (let* ((*package* *package*)
         (*toplevel-mode* :normal) (*dump-macros* *dump-macros*)
         (*inline-policies* (make-hash-table :test #'eq))
         (*inline-definitions* (make-hash-table :test #'eq))
         ;; the runtime in one unit is a build by itself: what saves a loaded body is not there while it loads
         (*inline-bodies* (or *inline-bodies* (and runtime (make-hash-table :test #'eq))))
         (*structure-functions* (make-hash-table :test #'eq))
         (*unit-name* name) (*label-counter* 0)
         (*toplevel-nodes* '()) (*ltv-forms* '()) (*ltv-cells* '()) (*literal-cells* nil)
         (*frame-records* nil) (*source-policy* *source-policy*) (*source-forms* nil)
         ;; a build must not depend on the system that runs it
         (*unit-safety* #+sbcl 1 #-sbcl (if *inline-bodies* 1 djos-system::*safety*))
         (*unit-speed* #+sbcl 1 #-sbcl (if *inline-bodies* 1 djos-system::*speed*))
         ;; the functions a macro's expander is made of are not the user's to be warned of
         #-sbcl (djos-system::*definition-checker* nil)
         (*pending-fns* '())
         (*unit-float-routines* '())
         (*unit-stubs* '())
         (*unit-constants* (make-hash-table :test #'eql))
         (*unit-constant-list* '())
         (*unit-literals* '())
         (*literal-labels* (make-hash-table :test #'equal))
         (top (make-fn :name (intern (format nil "TOPLEVEL-~A" name) "DJOS-SYSTEM")))
         (raw-fns '()))
    (let ((*current-fn* top))
      (flet ((process (form)
               (let ((raw (process-unit-form form)))
                 (when raw (push raw raw-fns)))))
        (if (functionp forms)
            (do () (nil)
              (multiple-value-bind (form done) (funcall forms)
                (when done (return))
                (process form)))
            (dolist (form forms) (process form)))))
    (setf (fn/body top) (make-seq-node (revappend *toplevel-nodes* (list +nil-node+))))
    (prepare-function top)
    (dolist (raw raw-fns) (prepare-function raw))
    ;; the load-time-value cells' constant slots come first, in the order of their forms
    (dolist (cell (reverse *ltv-cells*))
      (let ((placeholder (list :ltv)))
        (push placeholder *unit-constant-list*)
        (setf (ltv-cell/index cell)
              (setf (gethash placeholder *unit-constants*) (hash-table-count *unit-constants*)))))
    (let* ((chunks '())                 ; each function's code, newest first (appending each
           (top-code (cg-function top)))  ; to the whole would be quadratic)
      (do () ((null *pending-fns*))
        (let ((fn (pop *pending-fns*)))
          (unless (fn/compiled fn)
            (setf (fn/compiled fn) t)
            (push (cg-function fn) chunks))))
      (dolist (raw (reverse raw-fns))
        (push (cg-function raw) chunks))
      (let* ((vector-var (make-var (gensym "CONSTANTS")))
             (builder (constant-builder-fn vector-var))
             (builder-code (let ((*pending-fns* '())) (cg-function builder)))
             (entry (make-symbol (format nil "CLC-UNIT-~A" name))))
        (multiple-value-bind (routines literals) (if runtime (runtime-routines) (values nil *unit-literals*))
          (setf *unit-literals* literals)
          ;; Each CG-FUNCTION owns its spine. Prepend newest first, visiting each chunk once.
          (let ((code (nconc builder-code (literal-data) (frame-data entry))))
            (dolist (chunk chunks) (setf code (nconc chunk code)))
            (setf top-code (nconc top-code code)))
          (append
           `((:align 16)
             (:global ,entry)
             (:label ,entry)
             (push :rbp)
             (mov :rbp :rsp)
             ,@(when runtime
                 `((mov :qword ,(thread-operand +chain-offset+) 0)
                   (mov :qword ,(thread-operand +binding-offset+) 0)
                   (mov :r8 ,+tls-start+)
                   (mov (@ ,+tls-next-address+) :r8)))
             (xor :eax :eax)
             (xor :ecx :ecx)
             (call ,(fn-entry-label builder))
             (clc-pa-enter)
             (push :rdx)
             (mov :eax ,(fixnum-value 2))
             (call :generic-vector-alloc)
             (mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,+closure-widetag+)
             (lea :rcx (@ ,(fn-entry-label top)))
             (mov (@ (+ :rax ,(element-offset 0))) :rcx)
             (pop :rcx)
             (mov (@ (+ :rax ,(element-offset 1))) :rcx)
             (sub :rax ,(- djos-constants:+other-lowtag+ djos-constants:+fun-lowtag+))
             (clc-pa-leave :clc-unit-slow :clc-unit-ready)
             (xor :ecx :ecx)
             (call (@ (+ :rax ,(fun-element-offset 0))))
             (mov :rsp :rbp)
             (pop :rbp)
             (ret)
             ;; every cons and list allocation of the unit calls the kernel through this one jump: a
             ;; relocation at each site would overflow COFF's 16-bit count in a unit the runtime's size
             (:label :clc-unit-alloc-trap)
             (jmp :generic-alloc-trap)
             ;; so does every call of a global function that is not defined: most of the compiler's relocations were those
             (:label :clc-unit-undefined-function)
             (jmp :clc-undefined-function)
             ;; and so do its float operations reach the runtime's routines, those it uses
             ,@(mapcan (lambda (routine)
                         (when (member (first routine) *unit-float-routines*)
                           `((:label ,(second routine)) (jmp ,(first routine)))))
                       *float-routines*)
             ,@(mapcan #'stub-code (reverse *unit-stubs*)))
           routines
           top-code))))))

(defun compile-unit-to-object (forms pathname &rest keys)
  "Compile FORMS using the options of COMPILE-UNIT-TO-LAP, replace PATHNAME with the resulting
COFF bytes, and return PATHNAME."
  (let ((bytes (apply #'unit-object-bytes forms keys)))
    (with-open-file (stream pathname :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence bytes stream))
    pathname))

(defun unit-object-bytes (forms &rest keys)
  "The LAP-assembled COFF object of FORMS, as an (UNSIGNED-BYTE 8) vector."
  (asm-object-bytes (apply #'compile-unit-to-lap forms keys)))

(defun read-source-stream (stream package)
  "Read forms starting in PACKAGE, following IN-PACKAGE for subsequent forms."
  (let ((*package* (find-package package)) (forms '()))
    (do ((form (read stream nil stream) (read stream nil stream)))
        ((eq form stream))
      (when (and (consp form) (eq (car form) 'in-package))
        (setf *package* (find-package (second form))))
      (push form forms))
    (nreverse forms)))

(defun read-source-file (pathname &optional (package "DJOS-SYSTEM"))
  "Read the forms at PATHNAME starting in PACKAGE."
  (with-open-file (stream pathname)
    (read-source-stream stream package)))
