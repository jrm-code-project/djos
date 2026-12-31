;;; -*- mode: lisp; -*-

(in-package "DJOS-CLC")

;;; CLC register allocation (D237): copies of frame slots in registers.  LAP -> LAP, on the finished body of a function.
;;;
;;; A variable's value is in its frame slot.  There it stays: every store still goes to the slot, so the collector, the
;;; unwinder, the debugger, continuations and checkpoints find what they always did.  This phase gives the slots that are
;;; read most a register each, and a read becomes one of the register wherever it certainly has the slot's value.
;;;
;;; No register survives a call, so a copy is good until the next one.  Two analyses find where it is worth having:
;;;   - backward: a copy is wanted where some path leads to a read of the slot before a call or a store into it;
;;;   - forward: a copy is there after a load or a store of the slot, where it is wanted.  Where paths meet, it is there if
;;;     it is at the end of one of them, and each of the others can load it at its end: by falling through to the label or by
;;;     a JMP.  A slow path does it in a landing pad after the function's code, so that it takes little room among the rest,
;;;     and there also on the way of a conditional jump.  So a loop's copies are loaded before it is entered, and again
;;;     after the calls on its slow paths.
;;; A register the function's own code names is not used.  Neither is any in a function with an instruction that is not in
;;; *PLAIN-INSTRUCTIONS*, like inline LAP's, as such may use registers they do not name.
;;;
;;; A preempted thread's registers are roots like its stack's words, and an object that is moved is replaced in both.

(defvar *register-allocation* t "Whether frame slots have copies in registers.")

(defparameter *copy-registers* '(:rbx :rsi :rdi :r10 :r9 :r11)
  "The registers for copies, those that ordinary code names least first.")

(defparameter *conditional-jumps* '(je jne jb jbe ja jae jl jle jg jge jo jno jp jnp js))

(defparameter *plain-instructions*
  (append '(mov lea push pop cmp test add sub xor or and imul shl shr sar movzx cqo idiv call jmp ret :label
            clc-leaf-enter clc-leaf-leave clc-mark-card clc-store-and-mark
            movd movq movss movsd movaps addss addsd subss subsd mulss mulsd divss divsd ucomiss ucomisd sqrtss sqrtsd
            cvtsi2ss cvtsi2sd cvtss2sd cvtsd2ss cvttsd2si)
          *conditional-jumps*)
  "Instructions that use only registers they name, RAX, RCX and RDX.")

(defparameter *slot-readers* '(mov cmp test add sub and or xor imul push)
  "Instructions that can have a register in place of a slot they read.")

(defun slot-offset (operand)
  "The offset from RBP if OPERAND is a word of the frame, else NIL."
  (and (consp operand) (eq (first operand) '@) (consp (second operand))
       (destructuring-bind (operator &optional base offset &rest more) (second operand)
         (and (eq operator '+) (eq base :rbp) (integerp offset) (null more) offset))))

(defun unnamed-registers (code)
  "Those of *COPY-REGISTERS* that CODE names neither as a whole nor in part."
  (let ((free (mapcar (lambda (register) (assoc register *register-parts*)) *copy-registers*)))
    (labels ((search-tree (tree)
               (cond ((consp tree) (search-tree (car tree)) (search-tree (cdr tree)))
                     ((keywordp tree) (setf free (remove-if (lambda (names) (member tree names)) free))))))
      (search-tree code))
    (mapcar #'first free)))

(defun operands (instruction)
  "INSTRUCTION's operands, without a :QWORD that gives their size; :PART if it is another size."
  (let ((size (second instruction)))
    (case size
      (:qword (cddr instruction))
      ((:byte :word :dword) :part)
      (t (rest instruction)))))

(defun whole-register? (operand)
  "Is OPERAND the 64 bits of a general register?"
  (and (member operand *register-parts* :key #'first) t))

(defun slot-read (instruction)
  "The offset of the slot that INSTRUCTION reads as a whole word where a register could be, or NIL."
  (let ((operands (operands instruction)))
    (and (member (first instruction) *slot-readers*) (listp operands)
         (let ((target (slot-offset (first operands))) (source (slot-offset (second operands))))
           (cond ((and target (member (first instruction) '(cmp test push))) target)
                 ((and source (whole-register? (first operands))) source))))))

(defun slot-stored (instruction)
  "The offset of the slot into which INSTRUCTION moves a whole register, or NIL."
  (let ((operands (operands instruction)))
    (and (eq (first instruction) 'mov) (listp operands) (whole-register? (second operands)) (slot-offset (first operands)))))

(defun moves-rsp? (instruction)
  "Does INSTRUCTION, a LEA, only set RSP?"
  (and (eq (first instruction) 'lea) (eq (second instruction) :rsp)))

(defun slots-touched (instruction)
  "The offsets of the frame words that INSTRUCTION names other than as SLOT-READ and SLOT-STORED: it may write them."
  (unless (or (slot-read instruction) (slot-stored instruction) (moves-rsp? instruction))
    (mapcan (lambda (operand)
              (let ((offset (slot-offset operand))) (and offset (list (* 8 (floor offset 8))))))
            (rest instruction))))

;;; ------------------------------------------------------------------------------------------
;;; Basic blocks.  A set of slots is an integer, whose bits are their positions in the list of candidates.

(defstruct (code-block (:conc-name code-block/) (:predicate nil) (:copier nil))
  "Instructions that run one after the other: LABEL, or NIL, then CODE. PREDECESSORS is a list of (block . how), HOW being
:FALL, :JUMP or :BRANCH. OUTSIDE? is true if control also comes from elsewhere, with no copies. WANTED and READY are the
sets of copies wanted and there at its start, EFFECTS and AFTER have an entry for each instruction: its EFFECT, and the
copies wanted after it, and DONE those there at its end. RARE? is true of a slow path, LOOP-HEAD? where a loop starts."
  (label nil :read-only t) (code '()) (depth 0) (rare? nil) (loop-head? nil) (predecessors '()) (successors '()) (outside? nil)
  (wanted 0) (ready 0) (done 0) (effects '()) (after '()))

(defun last-instruction (block)
  "The last instruction of BLOCK."
  (first (last (code-block/code block))))

(defparameter *rare-routines*
  '(:clc-type-error :clc-unbound-variable :clc-unit-undefined-function :clc-unit-alloc-trap :clc-tls-index)
  "The runtime's routines that ordinary code calls only on slow paths.")

(defun slow-path? (block)
  "Does BLOCK call one of *RARE-ROUTINES*, or a stub of the unit (CALL-GLOBAL), whose label is no keyword?"
  (some (lambda (instruction)
          (let ((callee (second instruction)))
            (and (eq (first instruction) 'call) (symbolp callee) (or (not (keywordp callee)) (member callee *rare-routines*)))))
        (code-block/code block)))

(defun split-blocks (code)
  "The blocks of CODE, in order."
  (let ((blocks '()) (label nil) (current '()))
    (flet ((finish ()
             (when (or label current) (push (make-code-block :label label :code (nreverse current)) blocks))
             (setf label nil current '())))
      (dolist (instruction code)
        (cond ((eq (first instruction) :label) (finish) (setf label (second instruction)))
              (t (push instruction current)
                 (when (or (member (first instruction) '(jmp ret)) (member (first instruction) *conditional-jumps*)) (finish)))))
      (finish))
    (nreverse blocks)))

(defun connect-blocks (blocks)
  "Fill in how control gets from one of BLOCKS to another, and how deep in loops they are."
  (let ((labels (make-hash-table :test #'eq)) (positions (make-hash-table :test #'eq)) (index -1))
    (dolist (block blocks)
      (setf (gethash block positions) (incf index))
      (when (code-block/label block) (setf (gethash (code-block/label block) labels) block)))
    (setf (code-block/outside? (first blocks)) t)
    (flet ((edge (from to how)
             (push (cons from how) (code-block/predecessors to))
             (push to (code-block/successors from))))
      (do ((rest blocks (cdr rest)))
          ((endp rest))
        (let* ((block (first rest)) (jump (last-instruction block)) (operator (first jump))
               (target (and (or (eq operator 'jmp) (member operator *conditional-jumps*)) (gethash (second jump) labels))))
          (when target (edge block target (if (eq operator 'jmp) :jump :branch)))
          (when (and (rest rest) (not (member operator '(jmp ret)))) (edge block (second rest) :fall))
          ;; a label that is not jumped to but named has its address taken: the unwinder goes there
          (dolist (instruction (code-block/code block))
            (unless (and target (eq instruction jump))
              (labels ((search-tree (tree)
                         (cond ((consp tree) (search-tree (car tree)) (search-tree (cdr tree)))
                               ((and tree (symbolp tree) (gethash tree labels)) (setf (code-block/outside? (gethash tree labels)) t)))))
                (search-tree (rest instruction)))))))
      (dolist (block blocks)
        (let ((before (code-block/predecessors block)))
          (setf (code-block/rare? block)
                (or (slow-path? block)
                    ;; what follows a slow path before it joins the others
                    (and before (not (code-block/outside? block)) (every (lambda (entry) (code-block/rare? (car entry))) before))))))
      (dolist (block blocks)
        (let ((target (gethash (second (last-instruction block)) labels)))
          ;; a jump back closes a loop
          (when (and target (not (code-block/rare? block)) (<= (gethash target positions) (gethash block positions)))
            (setf (code-block/loop-head? target) t)
            (do ((inside (nthcdr (gethash target positions) blocks) (cdr inside)))
                ((eq (first inside) block) (incf (code-block/depth block)))
              (incf (code-block/depth (first inside))))))))))

;;; ------------------------------------------------------------------------------------------
;;; The analyses

(defun keeps-registers? (instruction)
  "Does INSTRUCTION, a CALL, leave all registers as they are?"
  (eq (second instruction) :generic-pa-yield))

(defun slot-bit (offset slots)
  "The set of the slot at OFFSET, if it is in the list SLOTS, or the empty set."
  (let ((position (and offset (position offset slots)))) (if position (ash 1 position) 0)))

(defun lost-copies (instruction slots)
  "The set of those of SLOTS whose copies are not good after INSTRUCTION."
  (if (and (eq (first instruction) 'call) (not (keeps-registers? instruction)))
      -1
      (let ((lost 0)) (dolist (offset (slots-touched instruction) lost) (setf lost (logior lost (slot-bit offset slots)))))))

(defstruct (effect (:conc-name effect/) (:predicate nil) (:copier nil) (:constructor make-effect (read loaded stored lost)))
  "What an instruction does with slots, as sets: those it READs, those of them it only LOADs into a register, the one
STORED from a register, and those LOST, whose copies are not good after it."
  (read 0 :read-only t) (loaded 0 :read-only t) (stored 0 :read-only t) (lost 0 :read-only t))

(defun instruction-effect (instruction slots)
  "The EFFECT of INSTRUCTION on SLOTS."
  (let ((read (slot-bit (slot-read instruction) slots)))
    (make-effect read (if (eq (first instruction) 'mov) read 0) (slot-bit (slot-stored instruction) slots) (lost-copies instruction slots))))

(defun wanted-before (effect wanted)
  "The copies wanted before an instruction with EFFECT if WANTED are after it."
  (logior (logandc2 wanted (logior (effect/lost effect) (effect/stored effect))) (effect/read effect)))

(defun find-wanted (blocks)
  "The backward analysis."
  (let ((backward (mapcar (lambda (block)
                            ;; what the block wants itself, and what it does not pass on
                            (let ((own 0) (stopped 0))
                              (dolist (effect (reverse (code-block/effects block)))
                                (setf own (wanted-before effect own)
                                      stopped (logior stopped (effect/lost effect) (effect/stored effect))))
                              (list block own stopped)))
                          (reverse blocks))))
    (flet ((wanted-at-end (block)
             (let ((wanted 0))
               (dolist (next (code-block/successors block) wanted) (setf wanted (logior wanted (code-block/wanted next)))))))
      (do ((changed t)) ((not changed))
        (setf changed nil)
        (dolist (entry backward)
          (destructuring-bind (block own stopped) entry
            (let ((wanted (logior own (logandc2 (wanted-at-end block) stopped))))
              (unless (= wanted (code-block/wanted block)) (setf (code-block/wanted block) wanted changed t))))))
      (dolist (block blocks)
        (let ((wanted (wanted-at-end block)) (after '()))
          (dolist (effect (reverse (code-block/effects block)))
            (push wanted after)
            (setf wanted (wanted-before effect wanted)))
          (setf (code-block/after block) after))))))

(defun map-copies (function block)
  "Call FUNCTION on each instruction of BLOCK, its effect, the copies there before it and the one made at it. Return those
there at the end."
  (let ((ready (code-block/ready block)))
    (mapc (lambda (instruction effect wanted)
            (let ((new (logand wanted (logior (effect/stored effect) (logandc2 (effect/loaded effect) ready)))))
              (funcall function instruction effect ready new)
              (setf ready (logand wanted (logior (logandc2 ready (logior (effect/lost effect) (effect/stored effect))) new)))))
          (code-block/code block) (code-block/effects block) (code-block/after block))
    ready))

(defun find-ready (blocks)
  "The forward analysis: suppose all that are wanted are there, and take back those that are not until all is consistent."
  (flet ((finish (block) (setf (code-block/done block) (map-copies (constantly nil) block))))
    (dolist (block blocks)
      (setf (code-block/ready block) (if (code-block/outside? block) 0 (code-block/wanted block)))
      (finish block))
    (do ((changed t)) ((not changed))
      (setf changed nil)
      (dolist (block blocks)
        (let ((some 0) (all -1))
          (dolist (entry (code-block/predecessors block))
            (setf some (logior some (code-block/done (car entry))))
            ;; a load on the way of a conditional jump takes another jump
            (when (and (eq (cdr entry) :branch) (not (code-block/rare? (car entry))))
              (setf all (logand all (code-block/done (car entry))))))
          (let ((ready (logand (code-block/ready block) some all)))
            (unless (= ready (code-block/ready block))
              (setf (code-block/ready block) ready changed t)
              (finish block))))))))

(defun missing-copies (block &optional branch?)
  "The copies that BLOCK must load at its end for the block it falls through or jumps to, or if BRANCH? for the one its
conditional jump goes to."
  (let ((missing 0))
    (dolist (next (code-block/successors block) missing)
      (when (some (lambda (entry) (and (eq (car entry) block) (eq (eq (cdr entry) :branch) branch?))) (code-block/predecessors next))
        (setf missing (logior missing (logandc2 (code-block/ready next) (code-block/done block))))))))

;;; ------------------------------------------------------------------------------------------
;;; Which slots, and the new code

(defun candidate-slots (blocks)
  "The offsets of the slots that BLOCKS read in loops, but for those whose addresses they take."
  (let ((slots '()) (exposed '()))
    (dolist (block blocks)
      (let ((loop? (and (plusp (code-block/depth block)) (not (code-block/rare? block)))))
        (dolist (instruction (code-block/code block))
          (let ((offset (and loop? (slot-read instruction)))) (when offset (pushnew offset slots)))
          (when (eq (first instruction) 'lea) (setf exposed (append (slots-touched instruction) exposed))))))
    (nreverse (remove-if (lambda (slot) (member slot exposed)) slots))))

(defparameter *carried-gain* 4
  "Loads that it is worth to have what one turn of a loop stores and the next reads in a register: through memory, each turn
waits for the one before it.")

(defun copy-gains (blocks slots)
  "For each of SLOTS, how many loads its copies save, less the instructions that make copies: those in loops count
*LOOP-WEIGHT* times for each, those on slow paths and outside loops nothing."
  (let ((gains (make-list (length slots) :initial-element 0))
        (carried (reduce #'logior (mapcar #'code-block/ready (remove-if-not #'code-block/loop-head? blocks)))))
    (dolist (block blocks gains)
      (let ((weight (if (or (code-block/rare? block) (zerop (code-block/depth block))) 0 (expt *loop-weight* (min 4 (code-block/depth block))))))
        (flet ((count-slots (set amount)
                 (do ((set set (ash set -1)) (rest gains (cdr rest))) ((zerop set)) (when (oddp set) (incf (car rest) amount)))))
          (map-copies (lambda (instruction effect ready new)
                        (declare (ignore instruction))
                        (count-slots (logand ready (effect/read effect)) weight)
                        (count-slots new (- weight))
                        (when (plusp (code-block/depth block))
                          (count-slots (logand new (effect/stored effect) carried) (* *carried-gain* weight))))
                      block)
          (count-slots (missing-copies block) (- weight)))))))

(defun analyze-copies (blocks slots)
  "Both analyses."
  (dolist (block blocks)
    (setf (code-block/wanted block) 0
          (code-block/effects block) (mapcar (lambda (instruction) (instruction-effect instruction slots)) (code-block/code block))))
  (find-wanted blocks)
  (find-ready blocks))

(defun with-register (instruction offset register)
  "INSTRUCTION with REGISTER in place of the slot at OFFSET, which it reads."
  (cons (first instruction)
        (mapcar (lambda (operand) (if (eql (slot-offset operand) offset) register operand)) (operands instruction))))

(defun copied-code (blocks slots registers)
  "The code of BLOCKS with copies of SLOTS in REGISTERS."
  (let ((code '()) (pads '()))
    (labels ((load-copies (missing)
               (mapcan (lambda (offset register) (and (logtest missing (slot-bit offset slots)) (list `(mov ,register ,(place offset)))))
                       slots registers))
             (pad (loads target)
               "The label of the landing pad that does LOADS and goes to TARGET."
               (let ((key (cons target loads)))
                 (or (cdr (assoc key pads :test #'equal))
                     (let ((label (new-label "PAD"))) (push (cons key label) pads) label))))
             (place (offset) `(@ (+ :rbp ,offset)))
             (register (offset) (nth (position offset slots) registers))
             (rewrite (instruction effect ready new)
               (let ((read (slot-read instruction)))
                 (cond ((logtest new (effect/stored effect))
                        (push instruction code)
                        (push `(mov ,(register (slot-stored instruction)) ,(first (last instruction))) code))
                       ((plusp new)
                        (push `(mov ,(register read) ,(place read)) code)
                        (push (with-register instruction read (register read)) code))
                       ((logtest ready (effect/read effect)) (push (with-register instruction read (register read)) code))
                       (t (push instruction code))))))
      (do ((rest blocks (cdr rest)) (block))
          ((endp rest))
        (setf block (first rest))
        (when (code-block/label block) (push `(:label ,(code-block/label block)) code))
        (map-copies #'rewrite block)
        (let ((jump (and (member (first (last-instruction block)) (cons 'jmp *conditional-jumps*)) (pop code)))
              (loads (load-copies (missing-copies block))) (branch-loads (load-copies (missing-copies block t))))
          (when (and loads (code-block/rare? block))
            ;; the way on is a jump to a pad, which goes where the block fell through to
            (let ((next (if (eq (first jump) 'jmp) (second jump) (and (rest rest) (code-block/label (second rest))))))
              (when next
                (when (eq (first jump) 'jmp) (setf jump nil))
                (setf loads (list `(jmp ,(pad loads next)))))))
          (cond ((eq (first jump) 'jmp) (setf code (cons jump (revappend loads code))))
                (t (when jump (push (if branch-loads (list (first jump) (pad branch-loads (second jump))) jump) code))
                   (setf code (revappend loads code)))))))
    ;; the last instruction is the label of the function's end
    (append (reverse (rest code)) (mapcan (lambda (entry) (destructuring-bind ((target . loads) . label) entry `((:label ,label) ,@loads (jmp ,target))))
                                          (nreverse pads)) (list (first code)))))

(defparameter *least-gain* 16
  "What a slot must gain for a register, in loads outside loops: two in each turn of a loop. Copies also make code larger.")

(defun allocate-registers (code)
  "The phase, on CODE, a function's body: the same with copies of the slots that gain most by it in registers. Only in
loops: elsewhere the processor makes a load of what was just stored nearly free."
  (if (notevery (lambda (instruction) (member (first instruction) *plain-instructions*)) code)
      code
      (let ((blocks (split-blocks code)))
        (connect-blocks blocks)
        (let ((registers (and (some #'code-block/loop-head? blocks) (unnamed-registers code))) (slots (candidate-slots blocks)))
          (when (and registers slots)
            (analyze-copies blocks slots)
            (let ((ranked (stable-sort (remove-if (lambda (entry) (< (cdr entry) *least-gain*))
                                                  (mapcar #'cons slots (copy-gains blocks slots)))
                                       #'> :key #'cdr)))
              (setf slots (mapcar #'car (subseq ranked 0 (min (length ranked) (length registers)))))))
          (cond ((and registers slots)
                 (analyze-copies blocks slots)
                 (copied-code blocks slots registers))
                (t code))))))
