;;; -*- mode: lisp; -*-
;;; CLC's own x86-64 assembler and COFF writer (D42): the instructions CLC's code generator emits,
;;; written in portable Common Lisp so that the compiler can run on the target, where LAP (which
;;; needs SERIES and friends) is not available.  It turns the LAP items of a unit (instructions,
;;; (:label l), (:global l), (:align n), (:data :byte b...)) into the bytes of a one-section COFF
;;; object, exactly as LAP's ASSEMBLE-SECTIONS-TO-OBJECT does: the same encodings (the shortest),
;;; the same branch sizes (LAP's layout rounds, which start from short branches and only grow, are
;;; replayed), and the same symbol table (every label, by address then name; undefined names
;;; after them in the order of their first relocation).
;;;
;;; Operands: registers are keywords (:rax ... :r15, :eax ... :r15d, :ax ... :r15w, :al ... :r15b,
;;; :xmm0 ...);
;;; immediates are integers; memory is (@ expr) with expr an integer, a register, a label keyword,
;;; or (+ term...) / (- term...) of those and (* register scale).  A size keyword (:byte :word :dword
;;; :qword) may precede the operands.  A label operand of a jump or call names its target.

(in-package "DJOS-CLC")

(defun asm-fail (control &rest arguments)
  (error "CLC assembler: ~A" (apply #'format nil control arguments)))

;;; ------------------------------------------------------------------------------------------
;;; Registers

(defvar *asm-registers* nil "keyword -> (index . width), width 8, 4, 1 or :xmm.")

(defun asm-registers ()
  (or *asm-registers*
      (let ((table (make-hash-table :test #'eq)))
        (flet ((add (names width)
                 (loop for name in names for i from 0
                       do (setf (gethash (intern name "KEYWORD") table) (cons i width)))))
          (add '("RAX" "RCX" "RDX" "RBX" "RSP" "RBP" "RSI" "RDI"
                 "R8" "R9" "R10" "R11" "R12" "R13" "R14" "R15") 8)
          (add '("EAX" "ECX" "EDX" "EBX" "ESP" "EBP" "ESI" "EDI"
                 "R8D" "R9D" "R10D" "R11D" "R12D" "R13D" "R14D" "R15D") 4)
          (add '("AX" "CX" "DX" "BX" "SP" "BP" "SI" "DI"
                 "R8W" "R9W" "R10W" "R11W" "R12W" "R13W" "R14W" "R15W") 2)
          (add '("AL" "CL" "DL" "BL" "SPL" "BPL" "SIL" "DIL"
                 "R8B" "R9B" "R10B" "R11B" "R12B" "R13B" "R14B" "R15B") 1)
          (add '("XMM0" "XMM1" "XMM2" "XMM3" "XMM4" "XMM5" "XMM6" "XMM7"
                 "XMM8" "XMM9" "XMM10" "XMM11" "XMM12" "XMM13" "XMM14" "XMM15") :xmm))
        (setf *asm-registers* table))))

(defun asm-register (x) (and (keywordp x) (gethash x (asm-registers))))
(defun asm-reg-index (x) (car (asm-register x)))
(defun asm-reg-width (x) (cdr (asm-register x)))

(defun asm-byte-register-needs-rex? (x)
  ;; SPL BPL SIL DIL exist only with a REX prefix
  (let ((r (asm-register x))) (and r (eql (cdr r) 1) (<= 4 (car r) 7))))

(defun asm-size-keyword? (x) (member x '(:byte :word :dword :qword)))
(defun asm-size-bytes (x) (ecase x (:byte 1) (:word 2) (:dword 4) (:qword 8)))

;;; ------------------------------------------------------------------------------------------
;;; Memory operands: (:mem base index scale displacement label), registers as indexes

(defun asm-memory-form? (x) (and (consp x) (symbolp (car x)) (string= (symbol-name (car x)) "@")))

(defun asm-parse-memory (form)
  (let ((registers '()) (displacement 0) (label nil))
    (labels ((fail () (asm-fail "bad memory operand ~S" form))
             (walk (term sign)
               (cond ((integerp term) (setq displacement (+ displacement (* sign term))))
                     ((asm-register term)
                      (when (minusp sign) (fail))
                      (push (cons (asm-reg-index term) 1) registers))
                     ((keywordp term)
                      (when (or (minusp sign) label) (fail))
                      (setq label term))
                     ((and (consp term) (symbolp (car term)) (string= (symbol-name (car term)) "+"))
                      (dolist (sub (cdr term)) (walk sub sign)))
                     ((and (consp term) (symbolp (car term)) (string= (symbol-name (car term)) "-"))
                      (if (cddr term)
                          (progn (walk (second term) sign)
                                 (dolist (sub (cddr term)) (walk sub (- sign))))
                          (walk (second term) (- sign))))
                     ((and (consp term) (symbolp (car term)) (string= (symbol-name (car term)) "*"))
                      (let* ((a (second term)) (b (third term))
                             (register (if (integerp a) b a)) (scale (if (integerp a) a b)))
                        (unless (and (asm-register register) (member scale '(1 2 4 8)) (plusp sign)) (fail))
                        (push (cons (asm-reg-index register) scale) registers)))
                     (t (fail)))))
      (walk (second form) 1)
      (let* ((registers (reverse registers))
             (scaled (remove-if-not (lambda (r) (> (cdr r) 1)) registers))
             (plain (remove-if (lambda (r) (> (cdr r) 1)) registers))
             (base nil) (index nil) (scale 1))
        (when (cdr scaled) (fail))
        (cond (scaled
               (when (cdr plain) (fail))
               (setq base (car (first plain)) index (car (first scaled)) scale (cdr (first scaled))))
              ((null (cddr plain))
               (let ((a (car (first plain))) (b (car (second plain))))
                 (cond ((null b) (setq base a))
                       ((eql b 4) (setq base b index a))
                       (t (setq base a index b)))))
              (t (fail)))
        (when (eql index 4)
          (if (and (null base) (= scale 1)) (setq base 4 index nil) (fail)))
        (list :mem base index scale displacement label)))))

(defun asm-mem-base (m) (second m))
(defun asm-mem-index (m) (third m))
(defun asm-mem-scale (m) (fourth m))
(defun asm-mem-displacement (m) (fifth m))
(defun asm-mem-label (m) (sixth m))

;;; ------------------------------------------------------------------------------------------
;;; Encoding.  An instruction encodes to a list of bytes, and for a label reference a fixup
;;; (offset addend label): the 4-byte field at OFFSET holds label + addend - the instruction's end.

(defun asm-le (value size)
  (loop for i below size collect (ldb (byte 8 (* 8 i)) value)))

(defun asm-signed-fits? (value bytes)
  (let ((bits (* 8 bytes))) (<= (- (ash 1 (1- bits))) value (1- (ash 1 (1- bits))))))

(defun asm-imm-fits? (value bytes operand-bytes)
  ;; an immediate narrower than the operation is sign-extended; one as wide may also be unsigned
  (if (< bytes operand-bytes)
      (asm-signed-fits? value bytes)
      (<= (- (ash 1 (1- (* 8 bytes)))) value (1- (ash 1 (* 8 bytes))))))

(defun asm-encode (prefixes w opcodes reg rm immediate &optional force-rex)
  "PREFIXES (mandatory prefix bytes), REX.W W, OPCODES (bytes, escape bytes included), REG the
ModRM reg field (a register index or an opcode extension), RM a register index or a memory
operand, IMMEDIATE a list of bytes.  Returns the bytes and the fixup, if any."
  (let ((r (if (logbitp 3 reg) 1 0)) (x 0) (b 0) (modrm-and-rest nil) (fixup nil))
    (if (integerp rm)
        (setq b (if (logbitp 3 rm) 1 0)
              modrm-and-rest (list (logior #xC0 (ash (logand reg 7) 3) (logand rm 7))))
        (let ((base (asm-mem-base rm)) (index (asm-mem-index rm))
              (scale-bits (position (asm-mem-scale rm) '(1 2 4 8)))
              (displacement (asm-mem-displacement rm)) (label (asm-mem-label rm)))
          (when index (setq x (if (logbitp 3 index) 1 0)))
          (cond ((and (null base) label)
                 ;; RIP-relative
                 (setq fixup (list nil displacement label)
                       modrm-and-rest (list* (logior (ash (logand reg 7) 3) 5) (list 0 0 0 0))))
                ((null base)
                 (setq modrm-and-rest
                       (list* (logior (ash (logand reg 7) 3) 4)
                              (logior (ash scale-bits 6) (ash (if index (logand index 7) 4) 3) 5)
                              (asm-le displacement 4))))
                (t
                 (when label (asm-fail "absolute label reference ~S" label))
                 (let* ((low (logand base 7))
                        (sib? (or index (= low 4)))
                        (mod (cond ((and (zerop displacement) (/= low 5)) 0)
                                   ((asm-signed-fits? displacement 1) 1)
                                   (t 2))))
                   (unless (asm-signed-fits? displacement 4) (asm-fail "displacement ~D out of range" displacement))
                   (setq b (if (logbitp 3 base) 1 0)
                         modrm-and-rest
                         (append (list (logior (ash mod 6) (ash (logand reg 7) 3) (if sib? 4 low)))
                                 (when sib? (list (logior (ash scale-bits 6) (ash (if index (logand index 7) 4) 3) low)))
                                 (case mod (0 nil) (1 (asm-le displacement 1)) (t (asm-le displacement 4))))))))))
    (let* ((rex-bits (logior (ash w 3) (ash r 2) (ash x 1) b))
           (head (append prefixes
                         (when (or (plusp rex-bits) force-rex) (list (logior #x40 rex-bits)))
                         opcodes))
           (bytes (append head modrm-and-rest immediate)))
      (when fixup
        ;; the displacement field follows the ModRM byte
        (setf (first fixup) (+ (length head) 1)))
      (values bytes fixup))))

(defun asm-operand-kind (x)
  (cond ((integerp x) :imm)
        ((asm-register x) (if (eq (asm-reg-width x) :xmm) :xmm :reg))
        ((consp x) :mem)
        ((keywordp x) :label)
        (t (asm-fail "bad operand ~S" x))))

(defun asm-rex-for-bytes (&rest operands)
  (some #'asm-byte-register-needs-rex? operands))

;;; Two-operand integer operations of the ADD family: N is the /digit, the base opcode is 8N.
(defun asm-alu (n operands size)
  (destructuring-bind (dst src) operands
    (let* ((dk (asm-operand-kind dst)) (sk (asm-operand-kind src))
           (width (cond ((eq dk :reg) (asm-reg-width dst))
                        ((eq sk :reg) (asm-reg-width src))
                        (size (asm-size-bytes size))
                        (t (asm-fail "operand size needed"))))
           (w (if (eql width 8) 1 0))
           (base (* 8 n))
           (pfx (if (eql width 2) '(#x66) '())))
      (cond ((and (eq dk :reg) (eq sk :reg))
             (asm-encode pfx w (list (+ base (if (eql width 1) 0 1))) (asm-reg-index src) (asm-reg-index dst) nil
                         (asm-rex-for-bytes dst src)))
            ((and (eq dk :reg) (eq sk :mem))
             (asm-encode pfx w (list (+ base (if (eql width 1) 2 3))) (asm-reg-index dst) (asm-parse-memory src) nil
                         (asm-rex-for-bytes dst)))
            ((and (eq dk :mem) (eq sk :reg))
             (asm-encode pfx w (list (+ base (if (eql width 1) 0 1))) (asm-reg-index src) (asm-parse-memory dst) nil
                         (asm-rex-for-bytes src)))
            ((eq sk :imm)
             (let ((rm (if (eq dk :reg) (asm-reg-index dst) (asm-parse-memory dst)))
                   (accumulator (and (eq dk :reg) (eql (asm-reg-index dst) 0)))
                   (rex (and (eq dk :reg) (asm-rex-for-bytes dst))))
               (cond ((eql width 1)
                      (unless (asm-imm-fits? src 1 1) (asm-fail "immediate ~D too wide" src))
                      (if accumulator
                          (values (list (+ base 4) (ldb (byte 8 0) src)) nil)
                          (asm-encode pfx 0 '(#x80) n rm (asm-le src 1) rex)))
                     ((asm-imm-fits? src 1 width)
                      (asm-encode pfx w '(#x83) n rm (asm-le src 1)))
                     ((not (asm-imm-fits? src (min width 4) width))
                      (asm-fail "immediate ~D too wide" src))
                     (accumulator
                      (values (append pfx (when (= w 1) '(#x48)) (list (+ base 5)) (asm-le src (min width 4))) nil))
                     (t (asm-encode pfx w '(#x81) n rm (asm-le src (min width 4)))))))
            (t (asm-fail "bad operands ~S" operands))))))

(defun asm-mov (operands size)
  (destructuring-bind (dst src) operands
    (let* ((dk (asm-operand-kind dst)) (sk (asm-operand-kind src))
           (width (cond ((eq dk :reg) (asm-reg-width dst))
                        ((eq sk :reg) (asm-reg-width src))
                        (size (asm-size-bytes size))
                        (t (asm-fail "operand size needed"))))
           (w (if (eql width 8) 1 0))
           (pfx (if (eql width 2) '(#x66) '())))
      (cond ((and (eq dk :reg) (eq sk :reg))
             (asm-encode pfx w (list (if (eql width 1) #x88 #x89)) (asm-reg-index src) (asm-reg-index dst) nil
                         (asm-rex-for-bytes dst src)))
            ((and (eq dk :reg) (eq sk :mem))
             (asm-encode pfx w (list (if (eql width 1) #x8A #x8B)) (asm-reg-index dst) (asm-parse-memory src) nil
                         (asm-rex-for-bytes dst)))
            ((and (eq dk :mem) (eq sk :reg))
             (asm-encode pfx w (list (if (eql width 1) #x88 #x89)) (asm-reg-index src) (asm-parse-memory dst) nil
                         (asm-rex-for-bytes src)))
            ((and (eq dk :reg) (eq sk :imm))
             (let ((i (asm-reg-index dst)))
               (cond ((eql width 1)
                      (unless (asm-imm-fits? src 1 1) (asm-fail "immediate ~D too wide" src))
                      (values (append (when (or (>= i 8) (asm-byte-register-needs-rex? dst))
                                        (list (logior #x40 (if (>= i 8) 1 0))))
                                      (list (+ #xB0 (logand i 7)) (ldb (byte 8 0) src)))
                              nil))
                     ((and (eql width 8) (asm-imm-fits? src 4 8))
                      (asm-encode nil 1 '(#xC7) 0 i (asm-le src 4)))
                     ((eql width 8)
                      (unless (asm-imm-fits? src 8 8) (asm-fail "immediate ~D too wide" src))
                      (values (list* (logior #x48 (if (>= i 8) 1 0)) (+ #xB8 (logand i 7)) (asm-le src 8)) nil))
                     (t
                      (unless (asm-imm-fits? src width width) (asm-fail "immediate ~D too wide" src))
                      (values (append pfx (when (>= i 8) '(#x41)) (list (+ #xB8 (logand i 7))) (asm-le src width))
                              nil)))))
            ((and (eq dk :mem) (eq sk :imm))
             (let ((bytes (min width 4)))
               (unless (asm-imm-fits? src bytes width) (asm-fail "immediate ~D too wide" src))
               (asm-encode pfx w (list (if (eql width 1) #xC6 #xC7)) 0 (asm-parse-memory dst) (asm-le src bytes))))
            (t (asm-fail "bad operands ~S" operands))))))

(defun asm-test (operands size)
  (destructuring-bind (dst src) operands
    (let* ((dk (asm-operand-kind dst)) (sk (asm-operand-kind src))
           (width (cond ((eq dk :reg) (asm-reg-width dst)) (size (asm-size-bytes size)) (t (asm-fail "operand size needed"))))
           (w (if (eql width 8) 1 0)))
      (cond ((eq sk :reg)
             (asm-encode nil w (list (if (eql width 1) #x84 #x85)) (asm-reg-index src)
                         (if (eq dk :reg) (asm-reg-index dst) (asm-parse-memory dst)) nil
                         (asm-rex-for-bytes dst src)))
            ((eq sk :imm)
             (let ((bytes (min width 4)))
               (unless (asm-imm-fits? src bytes width) (asm-fail "immediate ~D too wide" src))
               (if (and (eq dk :reg) (eql (asm-reg-index dst) 0))
                   (values (append (when (= w 1) '(#x48)) (list (if (eql width 1) #xA8 #xA9)) (asm-le src bytes)) nil)
                   (asm-encode nil w (list (if (eql width 1) #xF6 #xF7)) 0
                               (if (eq dk :reg) (asm-reg-index dst) (asm-parse-memory dst)) (asm-le src bytes)
                               (and (eq dk :reg) (asm-rex-for-bytes dst))))))
            (t (asm-fail "bad operands ~S" operands))))))

(defun asm-shift (n operands)
  (destructuring-bind (dst count) operands
    (let* ((width (asm-reg-width dst)) (w (if (eql width 8) 1 0)) (i (asm-reg-index dst)))
      (cond ((eql count 1) (asm-encode nil w '(#xD1) n i nil))
            ((integerp count) (asm-encode nil w '(#xC1) n i (asm-le count 1)))
            ((eq count :cl) (asm-encode nil w '(#xD3) n i nil))
            (t (asm-fail "bad shift count ~S" count))))))

(defun asm-rm-operand (x)
  (if (asm-register x) (asm-reg-index x) (asm-parse-memory x)))

(defparameter *asm-sse*
  ;; name prefix opcode w (reg operand first)
  '(("ADDSD" #xF2 #x58 0) ("SUBSD" #xF2 #x5C 0) ("MULSD" #xF2 #x59 0) ("DIVSD" #xF2 #x5E 0)
    ("SQRTSD" #xF2 #x51 0) ("UCOMISD" #x66 #x2E 0) ("CVTSD2SS" #xF2 #x5A 0) ("CVTSS2SD" #xF3 #x5A 0)
    ("CVTSI2SD" #xF2 #x2A 1) ("CVTTSD2SI" #xF2 #x2C 1)))

(defparameter *asm-conditions*
  '(("O" . 0) ("NO" . 1) ("B" . 2) ("C" . 2) ("NAE" . 2) ("AE" . 3) ("NB" . 3) ("NC" . 3)
    ("E" . 4) ("Z" . 4) ("NE" . 5) ("NZ" . 5) ("BE" . 6) ("NA" . 6) ("A" . 7) ("NBE" . 7)
    ("S" . 8) ("NS" . 9) ("P" . 10) ("PE" . 10) ("NP" . 11) ("PO" . 11) ("L" . 12) ("NGE" . 12)
    ("GE" . 13) ("NL" . 13) ("LE" . 14) ("NG" . 14) ("G" . 15) ("NLE" . 15)))

(defun asm-condition-code (name)
  (and (> (length name) 1) (char= (char name 0) #\J)
       (cdr (assoc (subseq name 1) *asm-conditions* :test #'string=))))

(defparameter *asm-alu-ops* '(("ADD" . 0) ("OR" . 1) ("ADC" . 2) ("SBB" . 3) ("AND" . 4) ("SUB" . 5) ("XOR" . 6) ("CMP" . 7)))

(defun asm-instruction (item)
  "The encoding of the instruction ITEM: (:bytes bytes) for one without label references,
(:fixed bytes offset addend label) for one with a 4-byte label field, or (:jump code label) for a
branch whose size the layout chooses (CODE is the condition code, or NIL for JMP)."
  (let* ((name (symbol-name (car item)))
         (operands (cdr item))
         (size (and operands (asm-size-keyword? (car operands)) (car operands)))
         (operands (if size (cdr operands) operands)))
    (multiple-value-bind (bytes fixup)
        (let ((alu (assoc name *asm-alu-ops* :test #'string=))
              (sse (assoc name *asm-sse* :test #'string=))
              (cc (asm-condition-code name)))
          (cond
            (alu (asm-alu (cdr alu) operands size))
            ((string= name "MOV") (asm-mov operands size))
            ((string= name "LEA")
             (asm-encode nil 1 '(#x8D) (asm-reg-index (first operands)) (asm-parse-memory (second operands)) nil))
            ((string= name "PUSH")
             (let ((x (first operands)))
               (cond ((asm-register x)
                      (let ((i (asm-reg-index x))) (values (append (when (>= i 8) '(#x41)) (list (+ #x50 (logand i 7)))) nil)))
                     ((and (integerp x) (asm-signed-fits? x 1)) (values (list #x6A (ldb (byte 8 0) x)) nil))
                     ((and (integerp x) (asm-signed-fits? x 4)) (values (cons #x68 (asm-le x 4)) nil))
                     ((asm-memory-form? x) (asm-encode nil 0 '(#xFF) 6 (asm-parse-memory x) nil))
                     (t (asm-fail "bad PUSH ~S" item)))))
            ((string= name "POP")
             (let ((i (asm-reg-index (first operands))))
               (values (append (when (>= i 8) '(#x41)) (list (+ #x58 (logand i 7)))) nil)))
            ((or (string= name "CALL") (string= name "JMP"))
             (let ((x (first operands)) (call (string= name "CALL")))
               (cond ((asm-register x) (asm-encode nil 0 '(#xFF) (if call 2 4) (asm-reg-index x) nil))
                     ((asm-memory-form? x) (asm-encode nil 0 '(#xFF) (if call 2 4) (asm-parse-memory x) nil))
                     ((and (keywordp x) call) (values (list #xE8 0 0 0 0) (list 1 0 x)))
                     ((keywordp x) (return-from asm-instruction (list :jump nil x)))
                     (t (asm-fail "bad ~A ~S" name item)))))
            (cc (return-from asm-instruction (list :jump cc (first operands))))
            ((string= name "TEST") (asm-test operands size))
            ((string= name "SHL") (asm-shift 4 operands))
            ((string= name "SHR") (asm-shift 5 operands))
            ((string= name "SAR") (asm-shift 7 operands))
            ((string= name "IMUL")
             (asm-encode nil 1 '(#x0F #xAF) (asm-reg-index (first operands)) (asm-rm-operand (second operands)) nil))
            ((string= name "IDIV") (asm-encode nil 1 '(#xF7) 7 (asm-rm-operand (first operands)) nil))
            ((string= name "MOVZX")
             (asm-encode nil 0 '(#x0F #xB6) (asm-reg-index (first operands)) (asm-rm-operand (second operands)) nil
                         (asm-rex-for-bytes (second operands))))
            ((string= name "XCHG")
             ;; XCHG r/m64, r64 (87 /r): memory first, as CLC emits it
             (asm-encode nil 1 '(#x87) (asm-reg-index (second operands)) (asm-rm-operand (first operands)) nil))
            ((string= name "RET") (values (list #xC3) nil))
            ((string= name "CQO") (values (list #x48 #x99) nil))
            ((string= name "RDTSC") (values (list #x0F #x31) nil))
            ((string= name "CPUID") (values (list #x0F #xA2) nil))
            ((string= name "RDMSR") (values (list #x0F #x32) nil))
            ((string= name "WRMSR") (values (list #x0F #x30) nil))
            ((string= name "MFENCE") (values (list #x0F #xAE #xF0) nil))
            ;; IN AL/AX/EAX, imm8 or DX; OUT imm8 or DX, AL/AX/EAX
            ((or (string= name "IN") (string= name "OUT"))
             (let* ((in (string= name "IN"))
                    (register (if in (first operands) (second operands)))
                    (port (if in (second operands) (first operands)))
                    (width (asm-reg-width register)))
               (unless (and (eql (asm-reg-index register) 0) (member width '(1 2 4))) (asm-fail "bad ~A ~S" name item))
               (values (append (when (eql width 2) '(#x66))
                               (if (eq port :dx)
                                   (list (+ (if in #xEC #xEE) (if (eql width 1) 0 1)))
                                   (list (+ (if in #xE4 #xE6) (if (eql width 1) 0 1)) port)))
                       nil)))
            ((or (string= name "MOVQ") (string= name "MOVD"))
             (let ((w (if (string= name "MOVQ") 1 0)) (a (first operands)) (b (second operands)))
               (if (eq (asm-operand-kind a) :xmm)
                   (asm-encode '(#x66) w '(#x0F #x6E) (asm-reg-index a) (asm-rm-operand b) nil)
                   (asm-encode '(#x66) w '(#x0F #x7E) (asm-reg-index b) (asm-rm-operand a) nil))))
            (sse
             (destructuring-bind (prefix opcode w) (cdr sse)
               (asm-encode (list prefix) w (list #x0F opcode) (asm-reg-index (first operands))
                           (asm-rm-operand (second operands)) nil)))
            (t (asm-fail "unknown instruction ~S" item))))
      (let ((bytes (coerce bytes '(simple-array (unsigned-byte 8) (*)))))
        (if fixup
            (list :fixed bytes (first fixup) (second fixup) (third fixup))
            (list :bytes bytes))))))

;;; ------------------------------------------------------------------------------------------
;;; Layout (LAP's rounds: every branch starts short and only grows; a round encodes each branch
;;; against the label addresses of the previous round, a label not placed yet counting as the
;;; branch's own address; the layout is final when a round places every label where the previous
;;; one did)

(defun asm-entries (items)
  (let ((entries '()) (globals '()) (defined (make-hash-table :test #'eq)))
    (dolist (item items)
      (cond ((keywordp item) (push (list :label item) entries) (setf (gethash item defined) t))
            ((not (consp item)) (asm-fail "bad item ~S" item))
            ((eq (car item) :label) (push (list :label (second item)) entries) (setf (gethash (second item) defined) t))
            ((eq (car item) :global) (setq globals (append globals (cdr item))))
            ((eq (car item) :align) (push (list :align (second item)) entries))
            ((eq (car item) :data)
             (unless (eq (second item) :byte) (asm-fail "unsupported data ~S" (second item)))
             (push (list :bytes (coerce (mapcar (lambda (b) (ldb (byte 8 0) b)) (cddr item))
                                        '(simple-array (unsigned-byte 8) (*))))
                   entries))
            (t (push (asm-instruction item) entries))))
    (values (coerce (nreverse entries) 'simple-vector) globals defined)))

(defun asm-jump-size (code short)
  (if short 2 (if code 6 5)))

(defun asm-short-fits? (entry pc previous floor defined)
  (let ((label (third entry)))
    (and (<= floor 2) (gethash label defined)
         (multiple-value-bind (target found) (gethash label previous)
           (asm-signed-fits? (- (if found target pc) (+ pc 2)) 1)))))

(defun asm-tables-equal? (a b)
  (and (= (hash-table-count a) (hash-table-count b))
       (block compare
         (maphash (lambda (k v) (unless (eql v (gethash k b)) (return-from compare nil))) a)
         t)))

(defun asm-layout (entries defined)
  "The label addresses and the size of each branch."
  (let* ((n (length entries))
         (floors (make-array n :initial-element 0))
         (previous (make-hash-table :test #'eq)))
    (loop repeat 200
          do (let ((table (make-hash-table :test #'eq)) (pc 0))
               (dotimes (i n)
                 (let ((e (svref entries i)))
                   (case (first e)
                     (:label (setf (gethash (second e) table) pc))
                     (:align (setq pc (+ pc (mod (- pc) (second e)))))
                     (:jump (let ((size (asm-jump-size (second e) (asm-short-fits? e pc previous (svref floors i) defined))))
                              (setf (svref floors i) (max (svref floors i) size))
                              (setq pc (+ pc size))))
                     (t (setq pc (+ pc (length (second e))))))))
               (when (asm-tables-equal? table previous)
                 (return-from asm-layout (values table floors pc)))
               (setq previous table)))
    (asm-fail "layout did not converge")))

(defun asm-assemble (items)
  "Assembles ITEMS: the code bytes, the label alist sorted as LAP sorts it (by address, then
name), the global labels and the relocations ((offset label) for REL32 against an undefined label)."
  (multiple-value-bind (entries globals defined) (asm-entries items)
    (multiple-value-bind (table sizes total) (asm-layout entries defined)
      (let ((code (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
            (relocations '()) (pc 0))
        (flet ((put-bytes (bytes) (replace code bytes :start1 pc) (setq pc (+ pc (length bytes))))
               (patch (offset value) (loop for k below 4 do (setf (aref code (+ offset k)) (ldb (byte 8 (* 8 k)) value)))))
          (dotimes (i (length entries))
            (let ((e (svref entries i)))
              (case (first e)
                (:label nil)
                (:align (let ((fill (mod (- pc) (second e))))
                          (dotimes (k fill) (setf (aref code (+ pc k)) #x90))
                          (setq pc (+ pc fill))))
                (:bytes (put-bytes (second e)))
                (:fixed
                 (destructuring-bind (bytes offset addend label) (rest e)
                   (let* ((start pc) (end (+ pc (length bytes))) (field (+ start offset)))
                     (put-bytes bytes)
                     (if (gethash label defined)
                         (let ((value (- (+ (gethash label table) addend) end)))
                           (unless (asm-signed-fits? value 4) (asm-fail "displacement to ~S out of range" label))
                           (patch field value))
                         (progn (patch field (- addend (- end (+ field 4))))
                                (push (list field label) relocations))))))
                (:jump
                 (let* ((code-byte (second e)) (label (third e)) (size (svref sizes i)) (end (+ pc size)))
                   (cond ((= size 2)
                          (setf (aref code pc) (if code-byte (+ #x70 code-byte) #xEB)
                                (aref code (+ pc 1)) (ldb (byte 8 0) (- (gethash label table) end))))
                         (t (if code-byte
                                (setf (aref code pc) #x0F (aref code (+ pc 1)) (+ #x80 code-byte))
                                (setf (aref code pc) #xE9))
                            (let ((field (- end 4)))
                              (if (gethash label defined)
                                  (patch field (- (gethash label table) end))
                                  (progn (patch field 0) (push (list field label) relocations))))))
                   (setq pc end)))))))
        (let ((labels '()))
          (maphash (lambda (label address) (push (cons label address) labels)) table)
          (values code
                  (sort labels (lambda (a b) (or (< (cdr a) (cdr b))
                                                 (and (= (cdr a) (cdr b))
                                                      (string< (symbol-name (car a)) (symbol-name (car b)))))))
                  globals
                  (sort relocations #'< :key #'first)))))))

;;; ------------------------------------------------------------------------------------------
;;; COFF (COFF.md; the layout LAP's WRITE-OBJECT-IMAGE produces for one .text section)

(defun asm-object-bytes (items)
  "The COFF object for the LAP ITEMS, as an (UNSIGNED-BYTE 8) vector."
  (multiple-value-bind (code labels globals relocations) (asm-assemble items)
    (let* ((global-table (let ((h (make-hash-table :test #'eq))) (dolist (g globals h) (setf (gethash g h) t))))
           ;; symbols: (name value section class)
           (symbols (mapcar (lambda (entry)
                              (list (symbol-name (car entry)) (cdr entry) 1 (if (gethash (car entry) global-table) 2 3)))
                            labels))
           (known (let ((h (make-hash-table :test #'equal))) (dolist (s symbols h) (setf (gethash (first s) h) t))))
           (undefined '()))
      (when (> (length relocations) #xFFFF) (asm-fail "too many relocations"))
      (dolist (r relocations)
        (let ((name (symbol-name (second r))))
          (unless (gethash name known)
            (setf (gethash name known) t)
            (push (list name 0 0 2) undefined))))
      (let* ((symbols (coerce (append symbols (nreverse undefined)) 'simple-vector))
             (index (let ((h (make-hash-table :test #'equal)))
                      (dotimes (i (length symbols) h) (setf (gethash (first (svref symbols i)) h) i))))
             (code-size (length code))
             (raw-pointer (+ 20 40))
             (relocation-pointer (+ raw-pointer (* 4 (ceiling code-size 4))))
             (symbol-pointer (+ relocation-pointer (* 10 (length relocations))))
             (string-size (let ((n 4))
                            (dotimes (i (length symbols) n)
                              (let ((name (first (svref symbols i))))
                                (when (> (length name) 8) (setq n (+ n (length name) 1)))))))
             (total (+ symbol-pointer (* 18 (length symbols)) string-size))
             (out (make-array total :element-type '(unsigned-byte 8) :initial-element 0))
             (pos 0))
        (labels ((u8 (v) (setf (aref out pos) (ldb (byte 8 0) v)) (setq pos (+ pos 1)))
                 (u16 (v) (u8 v) (u8 (ash v -8)))
                 (u32 (v) (u16 (ldb (byte 16 0) v)) (u16 (ldb (byte 16 16) v)))
                 (chars (s) (dotimes (i (length s)) (u8 (char-code (char s i))))))
          ;; file header
          (u16 #x8664) (u16 1) (u32 0) (u32 symbol-pointer) (u32 (length symbols)) (u16 0) (u16 0)
          ;; section header
          (chars ".text") (u8 0) (u8 0) (u8 0)
          (u32 0) (u32 0) (u32 code-size) (u32 raw-pointer)
          (u32 (if relocations relocation-pointer 0)) (u32 0)
          (u16 (length relocations)) (u16 0) (u32 #x60500020)
          ;; raw data, padded to 4 bytes
          (replace out code :start1 pos)
          (setq pos relocation-pointer)
          (dolist (r relocations)
            (u32 (first r)) (u32 (gethash (symbol-name (second r)) index)) (u16 4))
          ;; symbols, long names in the string table
          (let ((string-offset 4))
            (dotimes (i (length symbols))
              (destructuring-bind (name value section class) (svref symbols i)
                (if (> (length name) 8)
                    (progn (u32 0) (u32 string-offset) (setq string-offset (+ string-offset (length name) 1)))
                    (progn (chars name) (dotimes (k (- 8 (length name))) (u8 0))))
                (u32 value) (u16 section) (u16 0) (u8 class) (u8 0))))
          (u32 string-size)
          (dotimes (i (length symbols))
            (let ((name (first (svref symbols i))))
              (when (> (length name) 8) (chars name) (u8 0))))
          out)))))
