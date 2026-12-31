;;; -*- mode: lisp; -*-
;;; DISASSEMBLE and the debugger's :DIS on the target (D184).  Only in /src/compiler.lisp, after
;;; LAP's disassembler: loaded on the target, it gives the runtime (debug.lisp) its *CODE-PRINTER*
;;; and *FUNCTION-COMPILER*.  LAP decodes; this file adds what the code's operands mean.

(in-package "DJOS-CLC")

(defun compile-interpreted-function (name lambda-list declarations forms)
  "Compile a function given in the parts the interpreter keeps and link it, installing it nowhere.
Its code memory is not reclaimed, like that of any unit."
  (let ((bytes (let ((*source-policy* t))   ; the stepper shows the expressions (D196)
                 (unit-object-bytes
                  `((setq djos-system::*compiled-function*
                          (function (djos-system::named-lambda ,name ,lambda-list ,@declarations ,@forms))))
                  :name "DISASSEMBLE"))))
    (djos-system::%call-unit-entry (djos-system::link-unit bytes 0))
    (prog1 djos-system::*compiled-function*
      (setq djos-system::*compiled-function* nil))))

(defun routine-names ()
  "A table from address to name of the kernel's exports and the genesis unit's external labels, from
the directory the loader resolves names in."
  (let ((names (make-hash-table))
        (thunks (djos-system::%word (djos-constants:static-address :export-thunks))))
    (let next ((entry (djos-system::%word (djos-constants:static-address :boot-symbols))))
      (let ((size (djos-system::%mem-ref32 entry)))
        (if (zerop size)
            names
            (let ((name (make-string (- size 9))))
              (dotimes (i (length name))
                (setf (char name i) (code-char (djos-system::%mem-ref8 (+ entry 8 i)))))
              (setf (gethash (+ thunks (djos-system::%mem-ref32 (+ entry 4))) names) name)
              (next (+ entry size))))))))

(defun delay-names ()
  "A function that returns ROUTINE-NAMES' table, made when it is first called."
  (let ((names nil))
    (lambda () (or names (setq names (routine-names))))))

(defun branch-target-name (address names unit)
  "The name of the routine at ADDRESS, or where the jump at ADDRESS leads if that is one of UNIT's
stubs, or else the address itself in hexadecimal."
  (or (gethash address names)
      (and unit
           (< -1 (- address (first unit)) (- (second unit) 5))
           (= (djos-system::%mem-ref8 address) #xE9)
           (let ((displacement (djos-system::%mem-ref32 (1+ address))))
             (gethash (+ address 5 (if (logbitp 31 displacement) (- displacement (ash 1 32)) displacement))
                      names)))
      (format nil "#x~X" address)))

(defun operand-base (operand)
  "The base register and displacement of a memory operand without an index, or NIL."
  (let ((address (second operand)))
    (cond ((symbolp address) (values address 0))
          ((and (consp address) (symbolp (second address)) (integerp (third address)) (null (cdddr address)))
           (values (second address) (if (eq (first address) '-) (- (third address)) (third address)))))))

(defun literal-string (address unit)
  "The string literal whose object starts at ADDRESS in UNIT's code (LITERAL-DATA), or NIL."
  (let ((end (and unit (+ (first unit) (second unit)))))
    (when (and unit (zerop (logand address 15)) (<= (first unit) address (- end 16))
               (= (djos-system::%mem-ref32 address) (djos-constants:widetag :simple-base-string)))
      (let ((length (ash (djos-system::%mem-ref32 (+ address 8)) -1)))
        (when (<= (+ address 16 length) end)
          (let ((string (make-string length)))
            (dotimes (i length string)
              (setf (char string i) (code-char (djos-system::%mem-ref8 (+ address 16 i)))))))))))

(defun value-text (value)
  "VALUE as the debugger prints it: abbreviated, and whatever its print method does."
  (with-output-to-string (out)
    (let ((*standard-output* out)) (djos-system::debugger-value value))))

(defun slot-variable (displacement address records)
  "The name of the variable in the frame slot at RBP + DISPLACEMENT when ADDRESS is executed."
  (let ((slot (1- (/ (- displacement) 8))))
    (fourth (find-if (lambda (record)
                       (destructuring-bind (start end location name) record
                         (declare (ignore name))
                         (and (<= start address) (< address end)
                              (<= 2 (logand location 7) 3) (= (djos-system::location-index location) slot))))
                     records))))

(defun loads-constants? (instruction register)
  "Whether INSTRUCTION loads the unit's constants vector, which is in frame slot 2, into REGISTER."
  (and (eq (first instruction) 'lap::mov) (eq (second instruction) register)
       (consp (third instruction))
       (multiple-value-bind (base displacement) (operand-base (third instruction))
         (and (eq base :rbp) (= displacement -24)))))

(defun instruction-comment (instruction previous address next constants records unit)
  "What the operands of INSTRUCTION, at ADDRESS and followed by NEXT, refer to: a constant of the
unit, a variable, a field of the thread block, a string literal or an immediate object; or NIL.
A constant is an indexed load from the vector that PREVIOUS loaded from frame slot 2."
  (let ((memory (find-if (lambda (x) (and (consp x) (eq (car x) 'lap::@))) (cdr instruction)))
        (immediate (find-if #'integerp (cdr instruction))))
    (multiple-value-bind (base displacement) (and memory (operand-base memory))
      (cond ((and (eq base :rbp) (zerop (mod displacement 8)))
             ;; LEA takes the slot's address, usually to reset RSP: that is not the variable
             (and (not (eq (first instruction) 'lap::lea))
                  (slot-variable displacement address records)))
            ((eq base :rbp) nil)
            ((eq base :rip) (let ((string (literal-string (+ next displacement) unit)))
                              (and string (value-text string))))
            ((eq base :r13)
             (do ((fields djos-constants:*thread-fields* (cddr fields)))
                 ((endp fields) nil)
               (when (= (second fields) displacement)
                 (return (format nil "thread's ~(~A~)" (first fields))))))
            ((and base constants
                  (loads-constants? previous base)
                  (= 1 (mod displacement 8))
                  (< -1 (ash displacement -3) (length constants)))
             (value-text (svref constants (ash displacement -3))))
            ((not (and immediate (member (first instruction) '(lap::mov lap::cmp)))) nil)
            ((eql immediate +nil+) "nil")
            ((eql immediate +t+) "t")
            ((not (eq (first instruction) 'lap::mov)) nil)
            ((not (member (second instruction) '(:rax :eax :rcx :ecx))) nil)
            ((and (member (second instruction) '(:eax :ecx))
                  (= (logand immediate 255) (djos-constants:widetag :character)))
             (value-text (code-char (ash immediate -8))))
            ((evenp immediate)
             (format nil "fixnum ~D" (ash immediate -1)))))))

(defun print-machine-code (entry end function return-address context &optional current)
  "Print the instructions from ENTRY up to END with their offsets in hexadecimal; a label :L-1F is
offset 1F.  FUNCTION, a closure over the code's unit or NIL, gives the constants.  The call that
returns to RETURN-ADDRESS, if any, is marked, and with CONTEXT only that many instructions before
and after it are printed.  With CURRENT, print only the instruction at that address."
  (let* ((lines (let ((lines '()))
                  (lap:map-instructions (lambda (instruction start next target)
                                           (push (list instruction start next target) lines))
                                         (djos-system::%memory-bytes entry (- end entry)))
                  (nreverse lines)))
         (call (cond (current (position (- current entry) lines :key #'second))
                     (return-address (position (- return-address entry) lines :key #'third))))
         (first (if (and call context) (- call context) 0))
         (last (if (and call context) (+ call context) (length lines)))
         (unit (find-if (lambda (u) (< -1 (- entry (first u)) (second u))) (djos-system::image-units)))
         (vector (and function (djos-system::%object-ref function 1)))
         (constants (and (simple-vector-p vector) vector))
         (records (mapcar (lambda (r) (list (first r) (second r) (third r) (cdddr r)))
                          (djos-system::frame-records entry end)))
         (names (delay-names)))
    (when (and (plusp first) (not current)) (format t "~&;     ...~%"))
    (do ((tail lines (cdr tail)) (i 0 (1+ i)) (previous nil (first (car tail))))
        ((or (endp tail) (> i last))
         (when (and tail (not current)) (format t "~&;     ...~%")))
      (when (>= i first)
        (destructuring-bind (instruction start next target) (car tail)
          (let* ((outside? (and target (not (< -1 target (- end entry)))))
                 (comment (instruction-comment instruction previous (+ entry start) (+ entry next)
                                               constants records unit))
                 (text (let ((*package* (find-package "LAP")) (*print-case* :downcase) (*print-pretty* nil)
                             (*print-gensym* nil) (*print-base* 10) (*print-radix* nil)
                             (*print-length* nil) (*print-level* nil))
                         (prin1-to-string
                          (if outside?
                              (subst (make-symbol (branch-target-name (+ entry target) (funcall names) unit))
                                     (lap::label-for target) instruction)
                              instruction)))))
            (format t "~&; ~A ~5X  " (if (eql i call) "=>" "  ") start)
            (if comment
                (format t "~44A ; ~A~%" text comment)
                (format t "~A~%" text))))))))

(setq djos-system::*function-compiler* #'compile-interpreted-function
      djos-system::*code-printer* #'print-machine-code)
