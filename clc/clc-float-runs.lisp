;;; -*- mode: lisp; -*-
;;; CLC code generation: runs, statements on single-floats, fixnums and vectors compiled in registers (D234).
;;; Part of the code generator begun in clc-codegen.lisp.

(in-package "DJOS-CLC")

;;; Compiled by itself, a statement loads every operand anew, tests its type and, on floats, is a pseudo-atomic section.
;;; In the body of a numeric loop that is most of the work. A run is a loop whose statements are all simple, or
;;; consecutive simple statements on floats outside one:
;;;   (SETQ K (+ I N) TR (* (AREF A K) UR)) (SETF (AREF A K) (- (AREF A I) TR)) ...
;;; It is compiled twice. The first copy is one section, in which nothing moves an object and no other thread runs on
;;; this CPU, so variables, vectors and elements stay in registers, and what was tested once is known. A loop, which may
;;; have others in it, tests its variables when it is entered, and in each iteration whether another thread waits. The
;;; second copy is the ordinary code. If an operand is not what the first copy expects, an index is out of range or a result is infinite or not a
;;; number, the first copy stores its variables in their slots and leaves for the same statement in the second. So the
;;; second copy decides, and signals; the first only has to be right about what it does not leave for. A loop's second copy
;;; enters the first again where an iteration starts.
;;;
;;; Whether results are finite is tested for several statements at once, and their stores wait for that. Until then
;;; the way out leads to the first of these statements, which is harmless as long as nothing they read has changed.

;;; ------------------------------------------------------------------------------------------
;;; Which statements

(defun run-variable? (node)
  "Is NODE a reference to a variable that a run can read from the function's frame?"
  (and (ref-node? node)
       (let ((var (ref-node/var node)))
         (and (eq (var/owner var) *fn*) (not (var-boxed? var)) (not (var-raw? var))))))

(defun run-assignable? (var)
  "Can a run keep VAR, which it assigns, in a register and store it later?"
  (and (eq (var/owner var) *fn*) (not (var/special var)) (not (var-boxed? var)) (not (var/shared var)) (not (var-raw? var))
       ;; one bound in the run has no slot yet
       (or (null (var/slot var)) (not (minusp (var/slot var))))))

(defun run-array? (node)
  "Is NODE, an array, a variable or a special one?"
  (or (run-variable? node) (gref-node? node)))

(defun fixnum-literal? (node)
  "Is NODE a fixnum that an instruction can hold?"
  (and (const-node? node) (integerp (const-node/value node)) (immediate-operand node) t))

(defun run-fixnum? (node)
  "Is NODE a variable expected to hold a fixnum, or such a literal?"
  (or (fixnum-literal? node) (and (run-variable? node) (null (values (float-format node))))))

(defun run-sum? (node &optional (depth 3))
  "Is NODE a sum or difference of RUN-FIXNUM?s that can be computed in one register?"
  (and (plusp depth) (prim-node? node) (member (prim-node/name node) '(+ -)) (null (values (float-format node)))
       (destructuring-bind (left right) (prim-node/args node)
         (and (run-fixnum? right) (or (run-fixnum? left) (run-sum? left (1- depth)))))))

(defun run-index? (node)
  "Is NODE a RUN-FIXNUM? or a RUN-SUM??"
  (or (run-fixnum? node) (run-sum? node)))

(defun run-place? (place)
  "Can a run address the element that PLACE, the nodes of a vector and an index, names?"
  (and (run-array? (first place)) (run-index? (second place))
       (or (not (const-node? (second place))) (typep (const-node/value (second place)) '(integer 0 1000000)))))

(defun run-element? (node)
  "Is NODE a read of a vector's element that a run can do?"
  (and (prim-node? node) (member (prim-node/name node) '(svref djos-system::%aref1)) (run-place? (prim-node/args node))))

(defun run-matrix-element? (node)
  "Is NODE a read of a matrix's element that a run can do?"
  (and (prim-node? node) (eq (prim-node/name node) 'djos-system::%aref2)
       (destructuring-bind (matrix row column) (prim-node/args node)
         (and (run-array? matrix) (every (lambda (x) (and (run-variable? x) (run-fixnum? x))) (list row column))))))

(defun run-literal (node)
  "The single-float that NODE, a literal, stands for as an operand of single-float arithmetic, or NIL."
  (and (const-node? node) (float-leaf/value (node-leaf node :single-float))))

(defun run-float? (node &optional (depth 5))
  "Is NODE a computation expected to give a single-float that a run can do in at most DEPTH registers?"
  (and (plusp depth)
       (or (run-literal node)
           (and (or (run-variable? node) (run-element? node)) (eq (values (float-format node)) :single-float))
           (run-operation? node depth))))

(defun run-operation? (node &optional (depth 5))
  "RUN-FLOAT? of an arithmetic operation."
  (and (prim-node? node) (member (prim-node/name node) '(+ - * /))
       (eq (values (float-format node)) :single-float)
       (every (lambda (arg) (run-float? arg (1- depth))) (prim-node/args node))))

(defun run-float-value? (node)
  "RUN-FLOAT? of the whole value of a statement. An integer literal is an operand of float arithmetic, but not a float."
  (if (const-node? node) (typep (const-node/value node) 'single-float) (run-float? node)))

(defun run-stored-word? (node)
  "Is NODE a value other than a float that a run can store in a vector, no reference to the heap?"
  (or (and (const-node? node) (immediate-node? node) (immediate-operand node) t)
      (run-sum? node)
      (and (run-variable? node) (integer-bounds node) t)))

(defun store-operands (node)
  "The value and the place, the nodes of a vector and an index, of NODE if it stores a vector's element, else NIL."
  (when (prim-node? node)
    (let ((args (prim-node/args node)))
      (case (prim-node/name node)
        (djos-system::%set-aref1 (values (first args) (rest args)))
        (djos-system::%svset (values (third args) (list (first args) (second args))))
        (t nil)))))

(defun run-test? (node)
  "Can NODE be the test of an IF in a run?"
  (case (node/kind node)
    (:ref (run-variable? node))
    (:if (and (run-test? (if-node/test node)) (run-test? (if-node/then node))
              (const-node? (if-node/else node)) (null (const-node/value (if-node/else node)))))
    (:prim
     (let ((args (prim-node/args node)))
       (case (prim-node/name node)
         ((null not) (run-test? (first args)))
         ((< > <= >= =) (and (run-index? (first args)) (not (const-node? (first args))) (run-fixnum? (second args))))
         ;; not of characters: (AREF A I) is likely to be a string's
         ((eq eql) (and (run-word? (first args)) (immediate-operand (second args)) (eq-constant? (second args))
                        (not (characterp (const-node/value (second args))))))
         (t (and (run-word? node) (not (run-variable? node)))))))
    (t nil)))

(defun run-word? (node)
  "Is NODE something whose value, of any type, a run can have in a register?"
  (or (run-variable? node) (run-element? node) (run-matrix-element? node)))

(defun run-statement? (node loop?)
  "Can NODE be a statement of a run, of a loop if LOOP?? Code that records its source has none: the stepper shows variables,
which a run has in registers."
  (case (if (source-recorded? node) :recorded (node/kind node))
    (:const t)
    (:seq (every (lambda (n) (run-statement? n loop?)) (seq-node/nodes node)))
    (:set (run-assignment? (set-node/var node) (set-node/value node)))
    (:prim (multiple-value-bind (value place) (store-operands node)
             (and place (run-place? place) (or (run-float-value? value) (run-stored-word? value)))))
    (:if (and loop? (run-test? (if-node/test node))
              (run-statement? (if-node/then node) t) (run-statement? (if-node/else node) t)))
    (:go (and loop? (null (go-node/id node))))
    (:return (and loop? (null (return-node/id node))))
    (:block (and loop? (not (blk/nonlocal (block-node/blk node))) (run-statement? (block-node/body node) t)))
    (:tagbody (and loop? (not (tb/nonlocal (tagbody-node/tb node)))
                   (every (lambda (item) (or (tag? item) (run-statement? item t))) (tagbody-node/items node))))
    (:bind (and loop?
                (every (lambda (var init)
                         ;; as CG-BIND will
                         (note-float-binding var init)
                         (run-assignment? var init))
                       (bind-node/vars node) (bind-node/inits node))
                (run-statement? (bind-node/body node) t)))
    (t nil)))

(defun run-assignment? (var value)
  "Can a run give VAR the value of the node VALUE?"
  (and (run-assignable? var)
       (case (var/check var)
         ((nil) (or (run-float-value? value) (run-index? value)
                    (and (const-node? value) (immediate-node? value) (immediate-operand value) t)))
         (:single-float (run-float-value? value))
         (:fixnum (or (run-sum? value) (fixnum-literal? value))))))

(defun float-statements (node)
  "How many statements in NODE, a RUN-STATEMENT?, handle a float."
  (case (node/kind node)
    (:seq (reduce #'+ (mapcar #'float-statements (seq-node/nodes node))))
    (:set (if (run-float-value? (set-node/value node)) 1 0))
    (:prim (if (run-float-value? (store-operands node)) 1 0))
    (t 0)))

;;; ------------------------------------------------------------------------------------------
;;; What a run keeps in registers

(defun assigned-variables (nodes)
  "The variables that NODES assign, and those they bind."
  (let ((vars '()) (bound '()))
    (labels ((walk (node)
               (case (node/kind node)
                 (:set (pushnew (set-node/var node) vars))
                 (:bind (setf bound (append (bind-node/vars node) bound))))
               (map-children #'walk node)))
      (mapc #'walk nodes))
    (values (union (nreverse vars) bound) bound)))

(defun run-uses (nodes loop?)
  "What the run of the statements NODES has in registers: a list of (key . class), or :CONFLICT if a variable cannot stay
in one. A key is a variable, the symbol of a special one, a list of a float literal, or (:ROW matrix row) for a row of a
matrix that a loop does not change. Classes are :FIXNUM, :VECTOR, :MATRIX, :WORD for any type, :SINGLE, :LITERAL and :ROW."
  (let ((uses '()) (copies '()) (assigned (assigned-variables nodes)))
    (labels ((note (key class)
               (let ((known (assoc key uses :test #'equal)))
                 (cond ((null known) (push (cons key class) uses))
                       ((or (eq class :word) (eq class (cdr known))))
                       ((eq (cdr known) :word) (setf (cdr known) class))
                       (t (return-from run-uses :conflict)))))
             (key (node) (if (ref-node? node) (ref-node/var node) (gref-node/name node)))
             (index (node)
               (cond ((ref-node? node) (note (key node) :fixnum))
                     ((prim-node? node) (mapc #'index (prim-node/args node)))))
             (place (nodes)
               (note (key (first nodes)) :vector)
               (index (second nodes)))
             (float-value (node)
               (cond ((run-literal node) (note (list (run-literal node)) :literal))
                     ((ref-node? node) (note (key node) :single))
                     ((run-element? node) (place (prim-node/args node)))
                     (t (mapc #'float-value (prim-node/args node)))))
             (word (node)
               (cond ((ref-node? node) (note (key node) :word))
                     ((run-element? node) (place (prim-node/args node)))
                     ((run-matrix-element? node)
                      (destructuring-bind (matrix row column) (mapcar #'key (prim-node/args node))
                        (note matrix :matrix)
                        (if (and loop? (not (member row assigned))) (note (list :row matrix row) :row) (note row :fixnum))
                        (note column :fixnum)))))
             (test (node)
               (case (node/kind node)
                 (:if (test (if-node/test node)) (test (if-node/then node)))
                 (:prim (case (prim-node/name node)
                          ((null not) (test (first (prim-node/args node))))
                          ((< > <= >= =) (mapc #'index (prim-node/args node)))
                          ((eq eql) (word (first (prim-node/args node))))
                          (t (word node))))
                 (t (word node))))
             (statement (node)
               (case (node/kind node)
                 (:seq (mapc #'statement (seq-node/nodes node)))
                 (:if (test (if-node/test node)) (statement (if-node/then node)) (statement (if-node/else node)))
                 (:set (assignment (set-node/var node) (set-node/value node)))
                 (:bind (mapc #'assignment (bind-node/vars node) (bind-node/inits node)) (statement (bind-node/body node)))
                 (:block (statement (block-node/body node)))
                 (:tagbody (dolist (item (tagbody-node/items node)) (unless (tag? item) (statement item))))
                 (:prim (multiple-value-bind (value place) (store-operands node)
                          (place place)
                          (if (run-float-value? value) (float-value value) (index value))))))
             (assignment (var value)
               (cond ((run-float-value? value) (note var :single) (float-value value))
                     ((run-sum? value) (note var :fixnum) (index value))
                     (t (note var :word)
                        (when (ref-node? value) (note (key value) :word))
                        (push (cons var value) copies)))))
      (mapc #'statement nodes)
      ;; a variable used as a fixnum must be assigned nothing else
      (dolist (round copies)
        (declare (ignorable round))
        (dolist (copy copies)
          (when (eq (cdr (assoc (car copy) uses)) :fixnum)
            (cond ((ref-node? (cdr copy)) (note (key (cdr copy)) :fixnum))
                  ((not (fixnum-literal? (cdr copy))) (return-from run-uses :conflict))))))
      (dolist (var assigned)
        (unless (member (cdr (assoc var uses)) '(:fixnum :word :single)) (return-from run-uses :conflict))))
    (nreverse uses)))

(defparameter *run-word-registers* '(:rcx :rdx :rsi :rdi :rbx :r8 :r9 :r10)
  "Registers for a run's words. RAX and R11 are for what lasts a few instructions.")
(defparameter *run-float-registers*
  '(:xmm0 :xmm1 :xmm2 :xmm3 :xmm4 :xmm5 :xmm6 :xmm7 :xmm8 :xmm9 :xmm10 :xmm11 :xmm12 :xmm13 :xmm14)
  "Registers for a run's floats. XMM15 is for testing them.")

(defun run-fits? (uses)
  "Are there registers for USES, a value of RUN-USES, and some for elements and intermediate results?"
  (and (not (eq uses :conflict))
       (let ((words 0) (floats 0))
         (dolist (use uses)
           (cond ((member (cdr use) '(:single :literal)) (incf floats))
                 ;; and the address of a special variable's cell
                 ((symbolp (car use)) (incf words 2))
                 (t (incf words))))
         (and (<= words (length *run-word-registers*)) (<= floats 7)))))

;;; ------------------------------------------------------------------------------------------
;;; The state of the first copy

(defstruct (run (:conc-name run/) (:predicate nil))
  "What the first copy knows at one point. WORDS has (key . general register), and (:CELL symbol) for the address of a
special variable's cell. FLOATS has (key . XMM register), newest first, also for a list of a vector and an index, whose
element it is. BUSY lists the registers holding operands of the statement NODE. FACTS has (:FIXNUM variable), (:VECTOR key),
(:VALID vector index), and (:DISTINCT x y) for two vectors or indexes. DIRTY has (variable . register) for what the slots lack.
PENDING is the first statement whose effects are not final: CHECKS lists registers whose values must prove finite first,
STORES has (address . register) for what is then stored in elements, newest first, and STORED their keys; READS and WRITES
list the variables of these statements."
  (loop? nil) (words '()) (floats '()) (busy '()) (facts '()) (dirty '()) (node nil)
  (pending nil) (checks '()) (stores '()) (stored '()) (reads '()) (writes '()))

(defvar *run* nil "The RUN being emitted.")
(defvar *run-stubs* '() "The ways out of the first copy: ((node dirty . undo) . label).")
(defvar *run-exits* :none
  "In a run's second copy, (node . label) for the statements and tags the first leaves for; :NONE outside of one.")
(defvar *run-labels* '() "In a loop's first copy, (tag or BLK . label) for the scopes that are part of it.")

(defstruct (loop-run (:conc-name loop-run/) (:predicate nil) (:copier nil))
  "A loop being emitted as a run: its RUN-USES, the FACTS that entering it establishes and every assignment preserves, the
variables BOUND in it, and as ENTRIES (tag label . dirty) for the tags that start an iteration, with their labels in the
first copy and RUN/DIRTY there."
  (uses '() :read-only t) (facts '() :read-only t) (bound '() :read-only t) (entries '()))

(defvar *loop-run* nil "The LOOP-RUN being emitted, in both copies.")

(defun exit-label (node &optional undo)
  "The label of a way out to the ordinary code of NODE. UNDO is an instruction to do there first."
  (let* ((key (list* node (run/dirty *run*) undo)) (stub (assoc key *run-stubs* :test #'equal)))
    (unless stub
      (setf stub (cons key (new-label "RUNEXIT")))
      (push stub *run-stubs*))
    (cdr stub)))

(defun exit-run (jump &optional undo)
  "Leave the run if the flags satisfy JUMP, for the first statement whose effects are not final."
  (emit `(,jump ,(exit-label (or (run/pending *run*) (run/node *run*)) undo))))

(defun known? (&rest fact)
  "Is FACT established at this point of the run?"
  (member fact (run/facts *run*) :test #'equal))

(defun learn (&rest fact)
  "FACT holds from here on."
  (unless (member fact (run/facts *run*) :test #'equal) (push fact (run/facts *run*))))

(defun element-key? (key)
  "Does KEY, of a run's float, stand for an element?"
  (and (consp key) (rest key) t))

(defun forget-elements (test)
  "Drop from the run's registers the elements whose vector and index satisfy TEST."
  (setf (run/floats *run*)
        (remove-if (lambda (entry) (and (element-key? (car entry)) (funcall test (car entry)))) (run/floats *run*))))

(defun forget-value (var)
  "VAR is assigned: what was known of its old value does not hold any more."
  (forget-elements (lambda (key) (member var key)))
  (setf (run/facts *run*) (remove-if (lambda (fact) (member var (rest fact))) (run/facts *run*))))

(defun flush-variables (dirty)
  "Store the variables of DIRTY, a list of (variable . register), in their slots."
  (dolist (entry dirty)
    (destructuring-bind (at (plus base offset)) (slot (var/slot (car entry)))
      (if (member (cdr entry) *run-float-registers*)
          (emit `(mov :dword (,at (,plus ,base ,offset)) ,(djos-constants:widetag :single-float))
                `(movss (,at (,plus ,base ,(+ offset 4))) ,(cdr entry)))
          (emit `(mov (,at (,plus ,base ,offset)) ,(cdr entry)))))))

;;; ------------------------------------------------------------------------------------------
;;; Words

(defun run-word (key)
  "The register of KEY, a variable or a special one's symbol. A loop loads it on entry; else load it when it is first used."
  (or (cdr (assoc key (run/words *run*) :test #'equal))
      (let ((register (assign-word-register key)))
        (load-word key register)
        register)))

(defun assign-word-register (key)
  "Give KEY a general register that has nothing of the run. RUN-FITS? sees to it that there is one."
  (let ((register (find-if-not (lambda (register) (rassoc register (run/words *run*))) *run-word-registers*)))
    (push (cons key register) (run/words *run*))
    register))

(defun load-word (key register)
  "REGISTER = the value of KEY, a variable or a special one's symbol."
  (if (symbolp key) (load-special key register) (emit `(mov ,register ,(slot (var/slot key))))))

(defun load-special (symbol register)
  "REGISTER = the value of the special variable SYMBOL. In a loop, load its cell's address too."
  (let ((global (new-label "GLOBAL")) (cell (new-label "CELL")))
    (cg-constant symbol register)
    (emit `(mov :r11d (@ (+ ,register ,(- 4 djos-constants:+other-lowtag+))))
          '(test :r11d :r11d) `(je ,global)
          `(cmp :qword (@ (+ :r13 :r11)) ,+no-tls+) `(je ,global)
          '(lea :r11 (@ (+ :r13 :r11))) `(jmp ,cell)
          `(:label ,global)
          `(lea :r11 (@ (+ ,register ,(element-offset 0))))
          `(:label ,cell)
          `(mov ,register (@ :r11))
          `(cmp ,register ,+unbound+))
    (exit-run 'je)
    (when (run/loop? *run*) (emit `(mov ,(run-word (list :cell symbol)) :r11)))))

(defun require-fixnum (var)
  "The register with VAR's value, which is a fixnum from here on."
  (let ((register (run-word var)))
    (unless (or (known? :fixnum var) (var/bounds var))
      (emit `(test ,(low-byte register) 1))
      (exit-run 'jne))
    (learn :fixnum var)
    register))

(defun run-fixnum (node)
  "An operand for NODE, a RUN-FIXNUM?."
  (if (const-node? node) (immediate-operand node) (require-fixnum (ref-node/var node))))

(defun run-index (node register)
  "An operand for NODE, a RUN-INDEX?. A sum is computed in REGISTER."
  (if (run-fixnum? node)
      (run-fixnum node)
      (destructuring-bind (left right) (prim-node/args node)
        (let ((left (run-index left register)) (right (run-fixnum right)))
          (unless (eq left register) (emit `(mov ,register ,left)))
          (emit `(,(if (eq (prim-node/name node) '+) 'add 'sub) ,register ,right))
          (unless (integer-bounds node) (exit-run 'jo))
          register))))

(defun require-vector (key)
  "The register with the value of KEY, which is a simple vector from here on."
  (let ((register (run-word key)))
    (unless (known? :vector key)
      (require-tag register :simple-vector)
      (learn :vector key))
    register))

(defun require-tag (register widetag)
  "Leave the run unless REGISTER points to an object with WIDETAG. Clobber RAX."
  (emit `(lea :eax (@ (+ ,register ,(- djos-constants:+other-lowtag+)))) `(test :al ,djos-constants:+lowtag-mask+))
  (exit-run 'jne)
  (emit `(cmp :byte (@ (+ ,register ,(- djos-constants:+other-lowtag+))) ,(djos-constants:widetag widetag)))
  (exit-run 'jne))

(defun header-part (register part)
  "The operand of PART, a key of *ARRAY-HEADER-SLOTS*, of the array header in REGISTER."
  `(@ (+ ,register ,(element-offset (getf *array-header-slots* part)))))

(defun require-matrix (key)
  "The register with the value of KEY, which is a PLAIN-MATRIX? from here on, except for its shape."
  (let ((register (run-word key)))
    (unless (known? :matrix key)
      (require-tag register :instance)
      (emit `(mov :r11 (@ ,(djos-constants:static-root-address :array-layout)))
            `(cmp (@ (+ ,register ,(element-offset 0))) :r11))
      (exit-run 'jne)
      (learn :matrix key))
    register))

(defun load-row (matrix row register)
  "REGISTER = the address of the elements of the row of the matrix MATRIX that the variable ROW numbers."
  (let ((header (require-matrix matrix)))
    (emit `(mov :rax ,(slot (var/slot row))) '(test :al 1))
    (exit-run 'jne)
    (emit `(cmp :rax ,(header-part header :rows)))
    (exit-run 'jae)
    (emit `(imul :rax ,(header-part header :columns)) '(sar :rax 1)
          `(mov ,register ,(header-part header :data))
          `(lea ,register (@ (+ ,register (* :rax 4) ,(element-offset 0)))))))

(defun node-key (node)
  "The key of NODE, a RUN-FIXNUM? or RUN-ARRAY?; a literal's is its value."
  (case (node/kind node)
    (:ref (ref-node/var node))
    (:gref (gref-node/name node))
    (:const (const-node/value node))))

(defun element-address (place register)
  "The operand of the element that the nodes PLACE name, which exists. A sum for its index is computed in REGISTER."
  (let* ((vector (require-vector (node-key (first place)))) (index (run-index (second place) register))
         (key (and (run-fixnum? (second place)) (mapcar #'node-key place)))
         (length `(@ (+ ,vector ,(- 8 djos-constants:+other-lowtag+)))))
    (unless (and key (apply #'known? :valid key))
      (cond ((integerp index) (emit `(cmp :qword ,length ,index)) (exit-run 'jbe))
            (t (emit `(cmp ,index ,length)) (exit-run 'jae)))
      (when key (apply #'learn :valid key)))
    (if (integerp index)
        `(@ (+ ,vector ,(element-offset (ash index -1))))
        `(@ (+ ,vector (* ,index 4) ,(element-offset 0))))))

(defun load-run-word (node)
  "The register with the value of NODE, a RUN-WORD?: a variable's, or RAX."
  (cond ((ref-node? node) (run-word (ref-node/var node)))
        ((run-element? node)
         (emit `(mov :rax ,(element-address (prim-node/args node) :rax)))
         :rax)
        (t (destructuring-bind (matrix row column) (mapcar #'node-key (prim-node/args node))
             (let* ((header (require-matrix matrix)) (kept (cdr (assoc (list :row matrix row) (run/words *run*) :test #'equal)))
                    (row (if kept nil (require-fixnum row))) (column (require-fixnum column)))
               (unless kept
                 (emit `(cmp ,row ,(header-part header :rows)))
                 (exit-run 'jae))
               (emit `(cmp ,column ,(header-part header :columns)))
               (exit-run 'jae)
               (if kept
                   (emit `(mov :rax (@ (+ ,kept (* ,column 4)))))
                   (emit `(mov :rax ,(header-part header :columns)) `(imul :rax ,row) '(sar :rax 1) `(add :rax ,column)
                         `(mov :r11 ,(header-part header :data))
                         `(mov :rax (@ (+ :r11 (* :rax 4) ,(element-offset 0)))))))
             :rax))))

;;; ------------------------------------------------------------------------------------------
;;; Floats

(defun free-float-register ()
  "An XMM register that holds nothing needed: an element is read again. If there is none, make the pending effects final."
  (flet ((busy? (register) (or (member register (run/busy *run*)) (member register (run/checks *run*))
                               (rassoc register (run/stores *run*)))))
    (or (find-if-not (lambda (register) (or (busy? register) (rassoc register (run/floats *run*)))) *run-float-registers*)
        (let ((entry (find-if (lambda (entry) (and (element-key? (car entry)) (not (busy? (cdr entry)))))
                              (run/floats *run*) :from-end t)))
          (when entry
            (setf (run/floats *run*) (remove (cdr entry) (run/floats *run*) :key #'cdr))
            (cdr entry)))
        (progn (commit-run) (free-float-register)))))

(defun keep-float (key register)
  "REGISTER has the value of KEY from here on. Return REGISTER."
  (push (cons key register) (run/floats *run*))
  register)

(defun kept-float (key)
  "The register with the value of KEY, or NIL."
  (cdr (assoc key (run/floats *run*) :test #'equal)))

(defun load-single (address known? &optional register)
  "Load the single-float whose object is at ADDRESS into REGISTER, or a free one. Test the object's type unless it is KNOWN?."
  (unless known?
    (emit `(cmp :byte ,address ,(djos-constants:widetag :single-float)))
    (exit-run 'jne))
  (let ((register (or register (free-float-register))))
    (emit `(movss ,register (@ (+ ,@(butlast (rest (second address))) ,(+ 4 (car (last (second address))))))))
    register))

(defun run-float-variable (var)
  "The register with the value of VAR, a single-float."
  (or (kept-float var) (keep-float var (load-single (slot (var/slot var)) (single-variable? var)))))

(defun single-variable? (var)
  "Is every value of VAR a single-float, by inference?"
  (type-within? (place/type (var/place var)) +singles+))

(defun separate (key other)
  "Leave the run if the elements KEY and OTHER, lists of a vector and an index, are the same one."
  (destructuring-bind ((vector index) (other-vector other-index)) (list key other)
    (unless (or (and (integerp index) (integerp other-index) (/= index other-index))
                (known? :distinct vector other-vector) (known? :distinct index other-index))
      (cond ((not (eq vector other-vector))
             (emit `(cmp ,(run-word vector) ,(run-word other-vector)))
             (setf index vector other-index other-vector))
            ((integerp index) (emit `(cmp ,(run-word other-index) ,(ash index 1))))
            ((integerp other-index) (emit `(cmp ,(run-word index) ,(ash other-index 1))))
            (t (emit `(cmp ,(run-word index) ,(run-word other-index)))))
      (exit-run 'je)
      (learn :distinct index other-index)
      (learn :distinct other-index index))))

(defun run-float-element (place)
  "The register with the element that the nodes PLACE name, a single-float."
  (if (run-fixnum? (second place))
      (let ((key (mapcar #'node-key place)))
        (or (kept-float key)
            (progn (dolist (stored (run/stored *run*)) (separate key stored))
                   (keep-float key (load-single (element-address place :rax) nil)))))
      ;; its index is not known to differ from any other
      (progn (when (run/stored *run*) (commit-run))
             (load-single (element-address place :rax) nil))))

(defun run-float (node &optional target)
  "The register with the value of NODE, a RUN-FLOAT?, and a list of the registers whose values must be finite if it is. An
operation's result is in TARGET, unless that is NIL."
  (let ((literal (run-literal node)))
    (cond (literal
           (values (or (kept-float (list literal))
                       (let ((register (free-float-register)))
                         (load-float-literal literal register)
                         (keep-float (list literal) register)))
                   '()))
          ((ref-node? node) (let ((register (run-float-variable (ref-node/var node)))) (values register (list register))))
          ((run-element? node) (let ((register (run-float-element (prim-node/args node)))) (values register (list register))))
          (t (run-operation (prim-node/name node) (prim-node/args node) target)))))

(defun run-operation (name args target)
  "RUN-FLOAT of the arithmetic primitive NAME on ARGS. No other value shares the result's register."
  (let ((busy (run/busy *run*)))
    (multiple-value-bind (left left-implied) (run-float (first args) target)
      (push left (run/busy *run*))
      (multiple-value-bind (right right-implied) (run-float (second args))
        (push right (run/busy *run*))
        ;; a quotient by an infinity is zero, and hides it
        (when (and (eq name '/) (run-operation? (second args))) (test-finite right))
        (let ((result (cond ((run-operation? (first args)) left) (target) (t (free-float-register)))))
          (unless (eq result left) (emit `(movaps ,result ,left)))
          (emit `(,(ecase name (+ 'addss) (- 'subss) (* 'mulss) (/ 'divss)) ,result ,right))
          (setf (run/busy *run*) busy)
          (values result (if (eq name '/) left-implied (append left-implied right-implied))))))))

(defun test-finite (register)
  "Leave the run if REGISTER holds an infinity or a NaN. Clobber RAX."
  (emit `(movd :eax ,register) '(add :eax :eax) '(cmp :eax #xFF000000))
  (exit-run 'jae))

(defun store-single (address register)
  "Store the single-float in REGISTER in the element at ADDRESS. In one instruction: a thread on another CPU may store
there too, and half of its reference must not stay. Clobber RAX."
  (emit `(movd :eax ,register) '(shl :rax 32) `(or :rax ,(djos-constants:widetag :single-float)) `(mov ,address :rax)))

(defun commit-run ()
  "Make the effects of the pending statements final, if their results are finite. Clobber RAX."
  (let ((checks (run/checks *run*)))
    (when checks
      ;; a sum is not finite if a term is not. If only the sum is not, the second copy finds nothing wrong
      (cond ((rest checks)
             (emit `(movaps :xmm15 ,(first checks)))
             (dolist (register (rest checks)) (emit `(addss :xmm15 ,register)))
             (test-finite :xmm15))
            (t (test-finite (first checks)))))
    (dolist (store (reverse (run/stores *run*))) (store-single (car store) (cdr store)))
    (setf (run/pending *run*) nil (run/checks *run*) '() (run/stores *run*) '() (run/stored *run*) '()
          (run/reads *run*) '() (run/writes *run*) '())))

(defun check-later (register implied)
  "REGISTER, the result of an operation, must prove finite before the statement's effects are final. That shows it of IMPLIED."
  (setf (run/checks *run*) (cons register (set-difference (run/checks *run*) implied))))

;;; ------------------------------------------------------------------------------------------
;;; Statements

(defun read-variables (nodes)
  "The variables that NODES read."
  (let ((vars '()))
    (labels ((walk (node)
               (when (ref-node? node) (pushnew (ref-node/var node) vars))
               (map-children #'walk node)))
      (mapc #'walk nodes))
    vars))

(defun note-pending (reads writes)
  "The statement being emitted, which reads and writes these variables, is done again if a pending one is."
  (unless (run/pending *run*) (setf (run/pending *run*) (run/node *run*)))
  (setf (run/reads *run*) (union reads (run/reads *run*)) (run/writes *run*) (union writes (run/writes *run*))))

(defun assignment-final? (var reads)
  "Must VAR keep its value until its assignment, from READS, and what is pending are final? Else they could not be done
again; or a handler in this function, which an error unwinds to, could see a value that was never assigned."
  (or *unwind-entries* (member var reads) (member var (run/reads *run*)) (member var (run/writes *run*))))

(defun mark-dirty (var register)
  "VAR's slot does not have the value that is in REGISTER."
  (unless (assoc var (run/dirty *run*)) (push (cons var register) (run/dirty *run*))))

(defun run-assign-float (var value)
  "Assign VAR the value of the node VALUE, a RUN-FLOAT-VALUE?."
  (let* ((operation? (run-operation? value)) (reads (read-variables (list value))) (final? (assignment-final? var reads)) (own nil))
    ;; the statement is done again if it leaves, so VAR's register is free for the result
    (multiple-value-bind (register implied) (run-float value (if final? nil (kept-float var)))
      (push register (run/busy *run*))
      ;; not before: reading VAR may just have given it one
      (setf own (kept-float var))
      (when final?
        (when operation? (note-pending '() '()) (check-later register implied))
        (commit-run))
      (cond (own (unless (eq own register) (emit `(movaps ,own ,register))))
            (operation? (setf own register))
            (t (setf own (free-float-register)) (emit `(movaps ,own ,register))))
      (forget-value var)
      (unless (kept-float var) (keep-float var own))
      (mark-dirty var own)
      (cond (final?)
            (operation? (note-pending reads (list var)) (check-later own implied))
            ((run/pending *run*) (note-pending reads (list var)))))))

(defun run-assign-word (var value)
  "Assign VAR the value of the node VALUE, a RUN-INDEX? or a literal."
  (let* ((reads (read-variables (list value))) (final? (assignment-final? var reads)))
    (when (and final? (run/pending *run*)) (commit-run))
    (let ((fixnum? (or (run-sum? value) (fixnum-literal? value) (and (ref-node? value) (known? :fixnum (ref-node/var value)))))
          (register (or (cdr (assoc var (run/words *run*))) (assign-word-register var))))
      (cond ((run-step? var value) (run-step register value))
            (t (let ((source (cond ((run-sum? value) (run-index value (if final? :rax register)))
                                   ((ref-node? value) (run-word (ref-node/var value)))
                                   (t (immediate-operand value)))))
                 (unless (eq source register) (emit `(mov ,register ,source))))))
      (forget-value var)
      (when fixnum? (learn :fixnum var))
      (mark-dirty var register)
      (when (run/pending *run*) (note-pending reads (list var))))))

(defun run-step? (var value)
  "Is VALUE the sum or difference of VAR and something else?"
  (and (run-sum? value)
       (destructuring-bind (left right) (prim-node/args value)
         (and (ref-node? left) (eq (ref-node/var left) var) (not (and (ref-node? right) (eq (ref-node/var right) var)))))))

(defun run-step (register value)
  "Add to or subtract from the variable in REGISTER as VALUE, a RUN-STEP?, says. The way out for an overflow undoes it."
  (destructuring-bind (left right) (prim-node/args value)
    (require-fixnum (ref-node/var left))
    (let ((right (run-fixnum right)) (add? (eq (prim-node/name value) '+)))
      (emit `(,(if add? 'add 'sub) ,register ,right))
      (unless (integer-bounds value) (exit-run 'jo `(,(if add? 'sub 'add) ,register ,right))))))

(defun run-store-float (value place)
  "Store the value of the node VALUE, a RUN-FLOAT-VALUE?, in the element that the nodes PLACE name."
  (multiple-value-bind (register implied) (run-float value)
    (push register (run/busy *run*))
    (flet ((check () (when (run-operation? value) (note-pending '() '()) (check-later register implied))))
      (cond ((run-fixnum? (second place))
             (let ((key (mapcar #'node-key place)) (address (element-address place :r11)))
               ;; elements in registers stay what they are only if this is none of them
               (dolist (entry (run/floats *run*))
                 (when (and (element-key? (car entry)) (not (equal (car entry) key))) (separate key (car entry))))
               (check)
               (note-pending (read-variables (cons value place)) '())
               (push (cons address register) (run/stores *run*))
               (push key (run/stored *run*))
               (forget-elements (lambda (other) (equal other key)))
               (keep-float key register)))
            (t (check)
               (commit-run)
               (store-single (element-address place :r11) register)
               (forget-elements (constantly t)))))))

(defun run-store-word (value place)
  "Store the value of the node VALUE, a RUN-STORED-WORD?, in the element that the nodes PLACE name."
  (commit-run)
  (let* ((source (if (const-node? value) (immediate-operand value) (run-index value :rax))) (address (element-address place :r11)))
    (emit (if (integerp source) `(mov :qword ,address ,source) `(mov ,address ,source)))
    (forget-elements (constantly t))))

(defun run-jump (jump label sense)
  "Go to LABEL if the flags satisfy JUMP and SENSE is true, or neither."
  (emit `(,(if sense jump (opposite-jump jump)) ,label)))

(defun run-test (node label sense)
  "Go to LABEL if the value of NODE, a RUN-TEST?, is true and SENSE is, or neither."
  (let ((args (and (prim-node? node) (prim-node/args node))))
    (case (if args (prim-node/name node) (node/kind node))
      (:if (cond (sense (let ((no (new-label "RUNNOT")))
                          (run-test (if-node/test node) no nil)
                          (run-test (if-node/then node) label t)
                          (emit `(:label ,no))))
                 (t (run-test (if-node/test node) label nil)
                    (run-test (if-node/then node) label nil))))
      ((null not) (run-test (first args) label (not sense)))
      ((< > <= >= =)
       (let ((left (run-index (first args) :rax)) (right (run-fixnum (second args))))
         (emit `(cmp ,left ,right))
         (run-jump (ecase (prim-node/name node) (< 'jl) (> 'jg) (<= 'jle) (>= 'jge) (= 'je)) label sense)))
      ((eq eql)
       (emit `(cmp ,(load-run-word (first args)) ,(immediate-operand (second args))))
       (run-jump 'je label sense))
      (t (emit `(cmp ,(load-run-word node) ,+nil+))
         (run-jump 'jne label sense)))))

(defun run-if (node)
  "Emit the IF statement NODE. After it only what both branches leave true is known. Return NIL if control gets past neither."
  (commit-run)
  (let ((else (new-label "RUNELSE")) (end (new-label "RUNENDIF")) (before (copy-run *run*)) (then nil)
        (target (run-jump-label (if-node/then node))))
    (cond (target (run-test (if-node/test node) target t)
                  (run-statement (if-node/else node)))
          (t (run-test (if-node/test node) else nil)
             (setf then (run-branch (if-node/then node)))
             (when (and then (not (const-node? (if-node/else node)))) (emit `(jmp ,end)))
             (emit `(:label ,else))
             (setf *run* before)
             (let ((other (run-branch (if-node/else node))))
               (emit `(:label ,end))
               (cond ((and then other)
                      (setf (run/floats *run*) (intersection (run/floats then) (run/floats other) :test #'equal)
                            (run/facts *run*) (intersection (run/facts then) (run/facts other) :test #'equal)))
                     (then (setf *run* then)))
               (or then other))))))

(defun run-branch (node)
  "Emit NODE, a branch of an IF, and return the state after it, or NIL if control does not get there."
  (when (run-statement node)
    (commit-run)
    *run*))

(defun run-jump-label (node)
  "Where to go for NODE if it is a GO or RETURN, else NIL. A jump out of the run is done by its second copy."
  (let ((scope (case (node/kind node)
                 (:go (go-node/tag node))
                 ;; the second copy also evaluates the block's value
                 (:return (and (const-node? (return-node/value node)) (return-node/blk node))))))
    (when (member (node/kind node) '(:go :return))
      (or (cdr (assoc scope *run-labels*)) (exit-label node)))))

(defun run-statement (node)
  "Emit the RUN-STATEMENT? NODE in the first copy. Return NIL if control does not get past it."
  (setf (run/busy *run*) '())
  (unless (member (node/kind node) '(:seq :const :block :tagbody)) (setf (run/node *run*) node))
  (case (node/kind node)
    (:const t)
    (:seq (every #'run-statement (seq-node/nodes node)))
    (:set (run-assign (set-node/var node) (set-node/value node))
     t)
    (:prim (multiple-value-bind (value place) (store-operands node)
             (if (run-float-value? value) (run-store-float value place) (run-store-word value place)))
     t)
    (:if (run-if node))
    (:bind (mapc (lambda (var init) (setf (run/busy *run*) '()) (run-assign var init)) (bind-node/vars node) (bind-node/inits node))
     (when (run-statement (bind-node/body node))
       ;; their slots may be used for others now
       (commit-run)
       (setf (run/dirty *run*) (remove-if (lambda (entry) (member (car entry) (bind-node/vars node))) (run/dirty *run*)))
       t))
    (:block (let ((*run-labels* (acons (block-node/blk node) (new-label "RUNBLOCK") *run-labels*)) (dirty (run/dirty *run*)))
              (when (run-statement (block-node/body node)) (commit-run))
              (run-land (cdr (first *run-labels*)) dirty)
              t))
    (:tagbody (run-tagbody (tagbody-node/items node)))
    (t (commit-run) (emit `(jmp ,(run-jump-label node))) nil)))

(defun run-assign (var value)
  "Assign VAR the value of the node VALUE."
  (if (run-float-value? value) (run-assign-float var value) (run-assign-word var value)))

;;; ---- Labels.  Every register of a variable is the same in the whole loop, so what holds at any label is what holds when
;;; the loop is entered.

(defun run-land (label dirty)
  "Emit LABEL, where jumps arrive with the variables DIRTY in registers, and forget what they do not all know."
  (emit `(:label ,label))
  (setf *run* (make-run :loop? t :words (run/words *run*) :floats (remove-if #'element-key? (run/floats *run*) :key #'car)
                        :facts (loop-run/facts *loop-run*) :dirty dirty)))

(defun goes-to? (node tag)
  "Is there a GO to TAG in NODE?"
  (or (and (go-node? node) (eq (go-node/tag node) tag)) (some-child? (lambda (child) (goes-to? child tag)) node)))

(defun run-tagbody (items)
  "Emit ITEMS, the tags and statements of a TAGBODY in a loop. Return true, since control gets past it."
  (let ((*run-labels* (append (mapcar (lambda (tag) (cons tag (new-label "RUNTAG"))) (remove-if-not #'tag? items)) *run-labels*))
        (dirty (run/dirty *run*)) (live? t))
    (do ((rest items (cdr rest)))
        ((endp rest))
      (let ((item (first rest)))
        (cond ((tag? item)
               (when live? (commit-run))
               (setf live? t)
               (run-land (cdr (assoc item *run-labels*)) dirty)
               (when (some (lambda (other) (and (not (tag? other)) (goes-to? other item))) (rest rest)) (run-iteration item)))
              (live? (setf live? (run-statement item))))))
    (when live? (commit-run))
    live?))

(defun run-iteration (tag)
  "Emit what starts each iteration of the loop at TAG: leave if another thread waits or has assigned a special variable."
  (push (list* tag (cdr (assoc tag *run-labels*)) (run/dirty *run*)) (loop-run/entries *loop-run*))
  (setf (run/node *run*) tag)
  (emit `(cmp :qword ,(thread-operand #.(djos-constants:thread-offset :preemption-pending)) 0))
  (exit-run 'jne)
  (emit `(cmp :qword ,(thread-operand #.(djos-constants:thread-offset :interrupt-pending)) 0))
  (exit-run 'jne)
  (dolist (use (loop-run/uses *loop-run*))
    (when (symbolp (car use))
      (emit `(cmp ,(run-word (car use)) (@ ,(run-word (list :cell (car use))))))
      (exit-run 'jne))))

;;; ------------------------------------------------------------------------------------------
;;; Runs outside loops

(defun cg-effects (nodes)
  "Emit NODES for effects, in order, with consecutive ones that can be a run as one."
  (let ((run '()))
    (flet ((end-run ()
             (let ((items (nreverse run)))
               (setf run '())
               (if (>= (reduce #'+ (mapcar #'float-statements items)) 2)
                   (cg-run items)
                   (dolist (item items) (cg item :effect))))))
      (dolist (node nodes)
        (if (and *optimize* (not *restricted-code*) (eq *run-exits* :none) (run-statement? node nil))
            (progn (unless (run-fits? (run-uses (cons node run) nil)) (end-run))
                   (if (run-fits? (run-uses (list node) nil)) (push node run) (cg node :effect)))
            (progn (end-run) (cg node :effect))))
      (end-run))))

(defun cg-run (items)
  "Emit the statements ITEMS as a run."
  (let ((*run* (make-run)) (*run-stubs* '()))
    (pa-begin)
    (mapc #'run-statement items)
    (commit-run)
    (flush-variables (run/dirty *run*))
    (pa-end)
    (cg-second-copy items)))

(defun cg-second-copy (items &optional tag)
  "Emit the statements ITEMS, after TAG, as ordinary code, which control reaches only by the ways out of the first copy,
and these."
  (let ((*run-exits* '()) (done (new-label "RUNDONE")))
    (dolist (stub *run-stubs*)
      (unless (assoc (caar stub) *run-exits*) (push (cons (caar stub) (new-label "ORDINARY")) *run-exits*)))
    (emit `(jmp ,done))
    (when tag (cg-run-exit tag))
    (dolist (item items) (cg item :effect))
    (emit `(jmp ,done))
    ;; last, since it is the ordinary code that gives the variables bound in the run their slots
    (dolist (stub (reverse *run-stubs*))
      (destructuring-bind ((node dirty . undo) . label) stub
        (emit `(:label ,label))
        (when undo (emit undo))
        (flush-variables dirty)
        (pa-end)
        (emit `(jmp ,(cdr (assoc node *run-exits*))))))
    (emit `(:label ,done))))

(defun cg-run-exit (node)
  "Emit the label of the ordinary code of NODE, or a tag, if a first copy leaves for it."
  (let ((exit (and (listp *run-exits*) (assoc node *run-exits*))))
    (when exit (emit `(:label ,(cdr exit))))))

;;; ------------------------------------------------------------------------------------------
;;; Loops

(defun run-loop-body (tag items)
  "The statements from TAG to the GO that repeats them, if the rest ITEMS of TAG's TAGBODY start with a loop to be a run."
  (let* ((end (position-if (lambda (item) (or (tag? item) (and (go-node? item) (eq (go-node/tag item) tag)))) items))
         (body (and end (not (tag? (nth end items))) (subseq items 0 end))))
    (when (and body *optimize* (not *restricted-code*) (eq *run-exits* :none) (null (go-node/id (nth end items)))
               (every (lambda (node) (run-statement? node t)) body))
      (let ((uses (run-uses body t)))
        (when (and (run-fits? uses) (some (lambda (use) (member (cdr use) '(:vector :matrix :single))) uses))
          body)))))

(defun float-stores (nodes)
  "The keys of the vectors in which NODES store floats."
  (let ((keys '()))
    (labels ((walk (node)
               (multiple-value-bind (value place) (store-operands node)
                 (when (and place (run-float-value? value)) (pushnew (node-key (first place)) keys)))
               (map-children #'walk node)))
      (mapc #'walk nodes))
    keys))

(defun cg-loop (tag body)
  "Emit BODY, the statements of a loop from TAG, as a run that repeats them. The loop's GO follows for its second copy."
  (multiple-value-bind (assigned bound) (assigned-variables body)
    (let* ((uses (run-uses body t)) (*loop-run* (make-loop-run :uses uses :facts (loop-facts uses (float-stores body)) :bound bound))
           (*run* (make-run :loop? t)) (*run-stubs* '()) (head (new-label "RUNLOOP")) (*run-labels* (list (cons tag head))))
      (dolist (use uses)
        (cond ((member (cdr use) '(:single :literal)) (keep-float (car use) (free-float-register)))
              (t (assign-word-register (car use))
                 (when (symbolp (car use)) (assign-word-register (list :cell (car use)))))))
      (let ((dirty (mapcar (lambda (var) (cons var (or (cdr (assoc var (run/words *run*))) (kept-float var))))
                           (set-difference assigned bound))))
        (enter-loop tag dirty)
        (run-land head dirty))
      (run-iteration tag)
      (when (every #'run-statement body)
        (commit-run)
        (emit `(jmp ,head)))
      (cg-second-copy body tag))))

(defun loop-facts (uses stored)
  "The facts for LOOP-RUN/FACTS, from the loop's USES and the vectors STORED into, whose elements in registers stay valid
if the other vectors are not the same ones."
  (let ((facts '()))
    (dolist (use uses facts)
      (when (member (cdr use) '(:fixnum :vector :matrix)) (push (list (cdr use) (car use)) facts))
      (when (eq (cdr use) :vector)
        (dolist (key stored)
          (unless (eq key (car use))
            (push (list :distinct key (car use)) facts)
            (push (list :distinct (car use) key) facts)))))))

(defun enter-loop (tag dirty)
  "Start the section, load what the loop has in registers where the variables DIRTY are its own, and test it. Leave for TAG."
  (setf *run* (make-run :loop? t :node tag :words (run/words *run*)
                        :floats (remove-if #'element-key? (run/floats *run*) :key #'car)))
  (let ((uses (remove-if (lambda (use) (and (member (car use) (loop-run/bound *loop-run*)) (not (assoc (car use) dirty))))
                         (loop-run/uses *loop-run*))))
    (flet ((each (classes function) (dolist (use uses) (when (member (cdr use) classes) (funcall function (car use))))))
      (pa-begin)
      (each '(:vector :matrix :word :fixnum) (lambda (key) (load-word key (run-word key))))
      (each '(:vector) #'require-vector)
      (each '(:matrix) #'require-matrix)
      (each '(:fixnum) #'require-fixnum)
      (each '(:row) (lambda (key) (load-row (second key) (third key) (run-word key))))
      (each '(:single) (lambda (var) (load-single (slot (var/slot var)) (single-variable? var) (kept-float var))))
      (each '(:literal) (lambda (key) (load-float-literal (first key) (kept-float key))))
      (dolist (fact (loop-run/facts *loop-run*))
        (when (eq (first fact) :distinct)
          (unless (apply #'known? fact)
            (emit `(cmp ,(run-word (second fact)) ,(run-word (third fact))))
            (exit-run 'je)
            (apply #'learn fact)
            (learn :distinct (third fact) (second fact))))))))

(defun cg-run-entry (tag)
  "In a loop's second copy, emit what enters the first copy again at TAG, if an iteration starts there."
  (let ((entry (and (listp *run-exits*) (assoc tag (loop-run/entries *loop-run*)))))
    (when entry
      (enter-loop tag (cddr entry))
      (emit `(jmp ,(second entry)))
      (cg-run-exit tag))))
