;;; -*- mode: lisp; -*-
;;; CLC compilation units: a list of toplevel forms becomes one COFF member whose first global
;;; symbol is the unit's entry.  The entry builds the unit's constant vector (symbols are interned
;;; by name at load time, so code never holds heap pointers), wraps the toplevel function in a
;;; closure and calls it.  The runtime unit (:RUNTIME T) also carries the assembly routines below,
;;; which later units reach through COFF symbols resolved by the kernel loader.

(in-package "DJOS-CLC")

;;; Shared by generated functions and the runtime routines. Keep label allocation
;;; in CLC so expanding a unit twice produces the same branches and symbols.
(lap:deflapconstant clc-card-shift (symbol-value djos-constants:+card-shift+))
(lap:deflapconstant clc-card-dirty (symbol-value djos-constants:+card-dirty+))

(lap:deflapmacro clc-pa-enter ()
  '(add :qword clc-pa-depth 1))

(lap:deflapmacro clc-pa-leave (slow done)
  `((sub :qword clc-pa-depth 1)
    (jne ,done)
    (cmp :qword clc-preemption-pending 0)
    (jne ,slow)
    (cmp :qword clc-interrupt-pending 0)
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

(defconstant +error-handler-slot+ 11
  "Static root slot of the Lisp function the runtime routines call on an error:
(handler code datum extra); codes in *ERROR-CODES*.")

(defparameter *error-codes*
  '((:type-error . 0) (:undefined-function . 1) (:unbound-variable . 2) (:arity-error . 3)
    (:not-a-function . 4) (:no-catch . 5) (:dead-exit . 6) (:tls-exhausted . 7)
    (:stack-exhausted . 8) (:heap-exhausted . 9))
  "Map compiler error keywords to the numeric codes passed to the target Lisp error handler. Keep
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
      (mov :r9 ,(+ djos-constants:+static-base+ 1024 (* 8 +error-handler-slot+)))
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

(defun runtime-routines ()
  "Generate the shared LAP support code for runtime units, including error dispatch, dynamic
binding, multiple values and nonlocal transfers."
  (let ((*unit-literals* *unit-literals*))
    (flet ((message (string) (literal-label string)))
      (let ((routines
              `(;; CLC-UNWIND: R8 = the target unwind entry; RAX/RCX (and the values buffer) are the values
                ;; in flight.  Runs the cleanups of the UNWIND-PROTECTs in between (each returns here),
                ;; then resumes the target with RSP at the entry and its bindings restored.
                (:align 16)
                (:global :clc-unwind)
                (:label :clc-unwind)
                (mov :r9 ,(thread-operand +chain-offset+))
                (:label :clc-unwind-check)
                (test :r9 :r9) (je :clc-unwind-dead)
                (cmp :r9 :r8) (je :clc-unwind-start)
                (mov :r9 (@ :r9))
                (jmp :clc-unwind-check)
                (:label :clc-unwind-start)
                (add :dword ,(thread-operand +interrupt-mask-offset+) 1)
                (:label :clc-unwind-loop)
                (mov :r9 ,(thread-operand +chain-offset+))
                (cmp :r9 :r8) (je :clc-unwind-arrive)
                (mov :r10 (@ :r9))
                (mov ,(thread-operand +chain-offset+) :r10)
                (cmp :dword (@ (+ :r9 40)) ,(fixnum-value 2))
                (jne :clc-unwind-loop)
                (push :r8)
                (mov :r8 (@ (+ :r9 24)))
                (call :clc-unbind-to)
                (pop :r8)
                (mov :r10 :r9)
                (call :clc-stack-rearm)
                (mov :rsp :r9)
                (mov :rbp (@ (+ :r9 16)))
                ;; The cleanup runs masked, even if it replaces the pending exit.
                (mov :r10d (@ (+ :r9 44)))
                (add :r10d 1)
                (mov ,(thread-operand +interrupt-mask-offset+) :r10d)
                (jmp (@ (+ :r9 32)))
                (:label :clc-unwind-arrive)
                (push :r8)
                (mov :r8 (@ (+ :r8 24)))
                (call :clc-unbind-to)
                (pop :r8)
                (mov :r10 :r8)
                (call :clc-stack-rearm)
                (mov :rsp :r8)
                (mov :rbp (@ (+ :r8 16)))
                (mov :r10d (@ (+ :r8 44)))
                (mov ,(thread-operand +interrupt-mask-offset+) :r10d)
                (jmp (@ (+ :r8 32)))
                (:label :clc-unwind-dead)
                (mov :rax :r8)
                (mov :r8d ,+nil+)
                ,@(call-error-handler (error-code :dead-exit) (message "CLC: exit to a block or tag that no longer exists"))
                ;; CLC-STACK-REARM (D115): R10 = the RSP an unwind resumes at.  A thread whose stack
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
                (cmp :dword (@ (+ :r9 40)) 0) (jne :clc-throw-next)
                (cmp (@ (+ :r9 8)) :r8) (jne :clc-throw-next)
                (mov :r8 :r9)
                (jmp :clc-unwind)
                (:label :clc-throw-next)
                (mov :r9 (@ :r9))
                (jmp :clc-throw-search)
                (:label :clc-throw-none)
                (mov :rax :r8)
                (mov :r8d ,+nil+)
                ,@(call-error-handler (error-code :no-catch) (message "CLC: throw to a tag with no catch"))
                ;; CLC-SPECIAL-REF: RAX = a heap symbol; RAX = its value in this thread (its TLS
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
                ,@(call-error-handler (error-code :tls-exhausted) (message "CLC: no TLS index is left"))
                ;; CLC-UNBIND-TO: undoes bindings until the binding chain is R8.  Preserves RAX, RCX,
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
                (ret)
                ;; CLC-FIN-TRAMPOLINE: the entry of every funcallable instance (RUNTIME.md 2.1).  RAX = the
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
                ,@(call-error-handler (error-code :not-a-function) (message "CLC: not a function"))
                (:align 16)
                (:global :clc-undefined-function)
                (:label :clc-undefined-function)
                (mov :r8d ,+nil+)
                ,@(call-error-handler (error-code :undefined-function) (message "CLC: undefined function"))
                (:align 16)
                (:global :clc-unbound-variable)
                (:label :clc-unbound-variable)
                (mov :r8d ,+nil+)
                ,@(call-error-handler (error-code :unbound-variable) (message "CLC: unbound variable"))
                (:align 16)
                (:global :clc-type-error)
                (:label :clc-type-error)
                ,@(call-error-handler (error-code :type-error) (message "CLC: type error"))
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
                (ret)
                ;; CLC-STACK-EXHAUSTED (D115) is jumped to from a function's entry, inside its frame,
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
                ,@(call-error-handler (error-code :heap-exhausted) (message "CLC: heap exhausted"))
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
                ,@(call-error-handler (error-code :stack-exhausted) (message "CLC: control stack exhausted"))
                (:label :clc-arity-error-handler)
                ,@(call-error-handler (error-code :arity-error) (message "CLC: wrong number of arguments")))))
        (values routines *unit-literals*)))))

;;; ------------------------------------------------------------------------------------------
;;; Constant building

(defun uninterned-symbols-in (constants)
  "Collect uninterned symbols in reverse discovery order, visiting shared subtrees only once
across the entire unit. Interned symbols and other atomic constants need no table entries."
  (let ((seen (make-hash-table :test #'eq)) (symbols nil))
    (labels ((visit (x)
               (when (and (or (consp x) (simple-vector-p x)
                              (and (symbolp x) x (not (eq x t)) (null (symbol-package x))))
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
    (double-float (let ((bits (ldb (byte 64 0)
                                   #+sbcl (logior (ash (sb-kernel:double-float-high-bits x) 32)
                                                  (sb-kernel:double-float-low-bits x))
                                   ;; on the target a double's elements are the halves of its bits
                                   #-sbcl (logior (ash (djos-system::%object-ref x 0) 32)
                                                  (djos-system::%object-ref x 1)))))
                    (values (djos-constants:widetag :double-float) (list (ldb (byte 32 32) bits) (ldb (byte 32 0) bits)))))
    (complex (values (djos-constants:widetag :complex) (list (realpart x) (imagpart x))))))

(defvar *verify-ir* nil
  "When true, the unit checks the IR of each of its functions after conversion and after analysis
(clc-ir.lisp VERIFY-IR).")

(defun prepare-function (fn)
  "Analyzes the root function FN and, when *OPTIMIZE*, optimizes it (which analyzes it again),
verifying its IR after each phase when *VERIFY-IR*.  Returns FN."
  (when *verify-ir* (verify-ir fn))
  (analyze-function fn)
  (when *verify-ir* (verify-ir fn :analyzed t))
  (when *optimize*
    (optimize-function fn)
    (when *verify-ir* (verify-ir fn :analyzed t)))
  fn)

(defun packed-integer-tree (tree)
  "Encode large tables of unsigned 64-bit integers as a byte string instead of
generating allocation and initialization code for every cons and bignum.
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
            (t (return-from packed-integer-tree nil))))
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
                       ((and (symbolp x) (null (symbol-package x)))
                        (make-prim-node 'svref (list (make-ref-node vector-var) (const (gethash x *unit-constants*)))))
                       (t (build x))))
               (build-top (x)
                 (let ((packed (and (consp x) (packed-integer-tree x))))
                   (if packed
                       (make-prim-node (sys "%RAW-CALL")
                                       (list (const (sys "%UNPACK-INTEGER-TREE")) (const packed)))
                       (build x))))
               (build (x)
                 (cond ((immediate-constant? x) (const x))
                       ((symbolp x)
                        (if (symbol-package x)
                            (make-prim-node (sys "%RAW-CALL")
                                            (list (const (sys "%INTERN-FOR-LOAD")) (const (symbol-name x))
                                                  (const (target-package-name x))))
                            (make-prim-node (sys "%RAW-CALL")
                                            (list (const (sys "%MAKE-SYMBOL-FOR-LOAD")) (const (symbol-name x))))))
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
                       ((and (consp x) (eq (car x) :ltv)) +nil-node+)
                       ((typep x '(or integer ratio double-float complex))
                        (multiple-value-bind (widetag elements) (number-constant-layout x)
                          (object x widetag elements)))
                       ((stringp x)
                        ;; a string with characters from 256 up (the others are literals in the
                        ;; code): a SIMPLE-CHARACTER-STRING, a word per character
                        (object x (djos-constants:widetag :simple-character-string) (coerce x 'list)))
                       (*skip-failing-forms*
                        (push (cons x "undumpable constant") *skipped-forms*)
                        +nil-node+)
                       (t (error "CLC cannot yet dump the constant ~S" x))))
               (object (x widetag elements)
                 (declare (ignore x))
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
                                            (when (and (symbolp x) x (null (symbol-package x)))
                                              (list (make-prim-node (sys "%SVSET") (list (make-ref-node vector-var) (const i) (build x))))))
                                          constants))
                                (let ((i -1))
                                  (mapcan (lambda (x)
                                            (incf i)
                                            (unless (or (and (symbolp x) x (null (symbol-package x)))
                                                        (and (consp x) (eq (car x) :ltv)))
                                              (list (make-prim-node (sys "%SVSET") (list (make-ref-node vector-var) (const i) (build-top x))))))
                                          constants))
                                (list (make-ref-node vector-var))))))
        (prepare-function builder)))))

;;; ------------------------------------------------------------------------------------------
;;; Units

(defvar *skip-failing-forms* nil
  "When true, a toplevel form that fails to compile is left out (and pushed on *SKIPPED-FORMS*)
instead of aborting the unit, and a constant that cannot be dumped becomes NIL.  For running large
external test suites.")
(defvar *skipped-forms* '()
  "Failed top-level forms paired with their printed diagnostics, newest first, when
*SKIP-FAILING-FORMS* allows compilation to continue.")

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
              ((jmp je jne jl jg jb)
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
  (let ((*restricted-conversion* t) (*current-fn* nil) (*ltv-forms* nil) (*ltv-cells* nil) (*literal-tables* nil) (*toplevel-nodes* nil)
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
        (values (reduce #'append ordered :from-end t
                        :key (lambda (fn) (gethash (fn-entry-label fn) entries)))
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
         (*unit-name* name) (*label-counter* 0)
         (*toplevel-nodes* '()) (*ltv-forms* '()) (*ltv-cells* '()) (*literal-tables* nil)
         (*pending-fns* '())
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
    ;; the load-time-value cells' constant slots come first, in the order of their forms
    (dolist (cell (reverse *ltv-cells*))
      (let ((placeholder (list :ltv)))
        (push placeholder *unit-constant-list*)
        (setf (ltv-cell/index cell)
              (setf (gethash placeholder *unit-constants*) (hash-table-count *unit-constants*)))))
    (prepare-function top)
    (dolist (raw raw-fns) (prepare-function raw))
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
             (entry (intern (format nil "CLC-UNIT-~A" name) "KEYWORD")))
        (multiple-value-bind (routines literals) (if runtime (runtime-routines) (values nil *unit-literals*))
          (setf *unit-literals* literals)
          ;; Each CG-FUNCTION owns its spine. Prepend newest first, visiting each chunk once.
          (let ((code (nconc builder-code (literal-data))))
            (dolist (chunk chunks) (setf code (nconc chunk code)))
            (setf top-code (nconc top-code code)))
          (append
           `((:alias clc-pa-depth (@ (+ :r13 (symbol-value +pa-offset+))))
             (:alias clc-preemption-pending (@ (+ :r13 ,(djos-constants:thread-offset :preemption-pending))))
             (:alias clc-interrupt-pending (@ (+ :r13 ,(djos-constants:thread-offset :interrupt-pending))))
             (:align 16)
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
             (ret))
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
