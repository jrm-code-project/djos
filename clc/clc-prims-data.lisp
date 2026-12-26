;;; -*- mode: lisp; -*-
;;; CLC primitives: funcallable instances, strings, octet vectors, static roots, arguments, multiple values, raw calls, %LAP, %APPLY and symbol cells.
;;; Part of the code generator begun in clc-codegen.lisp.

(in-package "DJOS-CLC")

;;; Funcallable instances (RUNTIME.md 2.1): closures whose entry is CLC-FIN-TRAMPOLINE.  Element 1 is
;;; the unit's constants, as in every closure; 2 the instance function, 3 the class, 4 the slot
;;; vector, 5 the slot-name vector (the last three as a standard instance's elements 0-2).

(defconstant +fin-length+ 6
  "Payload words of a funcallable instance: trampoline, constants, function, class, slots and slot names.")

(defprim djos-system::%make-funcallable-instance (0) (args ctx)
  "Construct a closure with the funcallable-instance trampoline and current unit constants.
Initialize the instance function, class and both slot vectors to NIL."
  (pa-begin)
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
  (pa-end)
  (single ctx))

(defprim djos-system::funcallable-instance? (1) (args ctx)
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
  (pa-begin)
  (emit '(push :rax) '(mov :rax :rcx) '(call :generic-vector-alloc) '(pop :rcx)
        `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+))) ,+closure-widetag+)
        `(mov :r8 (@ (+ :rcx ,(fun-element-offset 0)))) `(mov (@ (+ :rax ,(element-offset 0))) :r8)
        `(mov :r8 (@ (+ :rcx ,(fun-element-offset 1)))) `(mov (@ (+ :rax ,(element-offset 1))) :r8)
        `(sub :rax ,(- djos-constants:+other-lowtag+ djos-constants:+fun-lowtag+)))
  (pa-end)
  (single ctx))

;;; strings and characters (simple-base-string: header, length, bytes)

(defprim djos-system::%make-string (1) (args ctx)
  "Check that the requested length is a fixnum and allocate a simple base string of that many bytes."
  (cg-args args) (check-fixnum :rax)
  (with-pseudo-atomic (emit '(call :generic-string-alloc)))
  (single ctx))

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

(defun read-base-char ()
  "Replace the base string in RAX by its character at the checked fixnum index in RCX. The byte goes through RCX,
a small integer: a byte in the string's own pointer could make it another object's while a thread is preempted."
  (emit '(sar :rcx 1) `(mov :cl (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+)))) '(movzx :eax :cl)
        '(shl :eax 8) `(or :eax ,(djos-constants:widetag :character))))

(defprim schar (2) (args ctx)
  "Check a simple string and its index, then return the character. Convert a base-string byte
to an immediate or read the existing character descriptor from a wide string."
  (cg-args args)
  (check-simple-string)
  (cg-index-check :rax :rcx (second args))
  (let ((wide (new-label "WIDECHAR")) (done (new-label "SCHAR")))
    (emit `(cmp :r8d ,(djos-constants:widetag :simple-character-string)) `(je ,wide))
    (read-base-char)
    (emit `(jmp ,done)
          `(:label ,wide) `(mov :rax (@ (+ :rax (* :rcx 4) ,(element-offset 0))))
          `(:label ,done)))
  (single ctx))

(defprim djos-system::%set-schar (3) (args ctx)
  "Validate the simple string, index and character, rejecting codes above 255 for base strings.
Write a byte or a full descriptor as appropriate and return the character."
  (cg-args args)
  (check-simple-string)
  (cg-index-check :rax :rcx (second args))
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
  (cg-args args) (check-fixnum :rax)
  (with-pseudo-atomic
    (emit '(call :generic-string-alloc)
          `(mov :qword (@ (+ :rax ,(- djos-constants:+other-lowtag+)))
                ,(djos-constants:widetag :simple-array-unsigned-byte-8))))
  (single ctx))

(defprim djos-system::%octet-ref (2) (args ctx)
  "Check the octet vector and index and return the selected byte as a nonnegative fixnum."
  (cg-args args)
  (check-octets)
  (cg-index-check :rax :rcx (second args))
  ;; the byte through RCX, as in READ-BASE-CHAR
  (emit '(sar :rcx 1) `(mov :cl (@ (+ :rax :rcx ,(- 16 djos-constants:+other-lowtag+)))) '(movzx :eax :cl) '(shl :eax 1))
  (single ctx))

(defprim djos-system::%octet-set (3) (args ctx)
  "Check the vector, index and fixnum range 0 through 255, then store one byte and return its value."
  (cg-args args)
  (check-octets)
  (cg-index-check :rax :rcx (second args))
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
  (let ((k (const-node/value (first args))))
    (emit `(mov :rcx ,(slot 1))
          `(mov :rax (@ (+ :rbp (* :rcx 4) ,(- 8 (* 8 k))))))
    (when (and (parameter-raw? *fn* k) (not (member ctx '(:double :effect)))) (box-word)))
  (single ctx))

(defprim djos-system::%arg-supplied? (1) (args ctx)
  "Test whether the current function received an argument at the specified constant zero-based index."
  (let ((k (const-node/value (first args))))
    (emit `(cmp :qword ,(slot 1) ,(fixnum-value k)))
    (boolean-result 'jg))
  (single ctx))

(defprim djos-system::%rest-list (1) (args ctx)
  "Build the rest list by consing arguments from the last down to the constant start index,
producing a fresh list in argument order or NIL when no such arguments were supplied."
  (let* ((start (const-node/value (first args)))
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
  (let ((name (const-node/value (first args))) (n (length (rest args))))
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
  (destructuring-bind (inputs output raw pa instructions) (const-node/value (first args))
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
  "Call a function designator with a list's elements as arguments. CG-NODE handles tail calls separately."
  (cg-apply args ctx))

(defun cg-apply (args ctx &optional tail)
  "Push the supplied list's elements while checking stack space and counting arguments; a tail that
is no list signals a type error. Coerce the saved function designator and emit either a counted tail jump or a stack-restoring call."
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
          '(jb :clc-stack-exhausted))
    (check-lowtag djos-constants:+list-lowtag+ :list :rcx)
    (emit '(mov :r8 (@ (+ :rcx -7))) '(push :r8)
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
        '(clc-mark-card :r8) '(mov :rax :r9))
  (pa-end) (single ctx))

(defprim djos-system::%halt (0) (args ctx)
  "Transfer control to the kernel's abort entry without saving a return address."
  (emit '(jmp :generic-abort)))
