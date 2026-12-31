;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;;; The single stepper for compiled code (D196; CLHS STEP).  (STEP form) and (STEP-FUNCTION f arg ...)
;;;; run machine code with RFLAGS.TF set.  The kernel (kernel-interrupts.lisp STEP-ROUTINES) calls
;;;; %STEP-STOPPED after an instruction, on the stepped thread's own stack, wherever the thread could be
;;;; preempted.  That function decides whether to stop for the user: at each new expression in a
;;;; function that records its source, at each instruction in others or on request.
;;;;
;;;; At a stop the stepper shows the value of the expression just finished, the expression whose code
;;;; comes next, that instruction, and the registers.  Commands at "step> ":
;;;;   :s        the next expression, also inside a function called, if that records its source
;;;;   :n        the next expression, running the functions called
;;;;   :o        run until this function returns
;;;;   :i  :j    the next instruction, into the functions called / running them
;;;;   :c        run to the end
;;;;   an empty line repeats the last of these motions
;;;;   :r :v :b :dis   show this stop again, the variables, the backtrace, the function's code
;;;;   :a        abort;  :help  the commands;  anything else is a form to evaluate
;;;;
;;;; The debugger's :STEP goes on with a stopped program under the stepper (DEBUGGER-STEP).
;;;;
;;;; Which expression an instruction belongs to is recorded in DBG1 (kinds 6 and 7) for functions
;;;; compiled with (DECLARE (OPTIMIZE (DEBUG 3))), or after a DECLAIM of it, and for interpreted
;;;; functions, which are compiled to be stepped.  The code is the optimizer's, the same as without the
;;;; records: an expression it computed at compile time or merged with another has no stop.
;;;;
;;;; A call the user does not step into runs at full speed.  Functions called in tail position replace
;;;; their caller, so :N at such a call runs until the caller's caller goes on.

(defmacro step-field (name)
  "The word in field NAME of the running thread's block."
  `(%mem-ref-word (+ (%thread-block-address) ,(djos-constants:thread-offset name))))

(defmacro set-step-field (name value)
  "Store the fixnum VALUE in field NAME of the running thread's block."
  `(%mem-set-word (+ (%thread-block-address) ,(djos-constants:thread-offset name)) ,value))

(defconstant +step-over+ 1 "Thread field :STEP-STATE: calls run without stopping.")
(defconstant +step-into+ 2 "Thread field :STEP-STATE: stop in the function called.")

(defparameter *step-registers*
  '(("RAX" . -16) ("RCX" . -24) ("RDX" . -32) ("RBX" . -40) ("RSI" . -48) ("RDI" . -56)
    ("R8" . -64) ("R9" . -72) ("R10" . -80) ("R11" . -88))
  "The registers :STEP-ENTRY saves that may hold objects, with their offsets from its frame.")

(defstruct (stepped-code (:conc-name stepped-code/) (:copier nil) (:predicate nil)
                         (:constructor make-stepped-code (entry end body name records sourced?)))
  "A compiled function being stepped: its code from ENTRY to END, where its BODY starts after the
prologue, its name, its DBG1 records, and whether they include expressions."
  (entry 0 :read-only t) (end 0 :read-only t) (body 0 :read-only t)
  (name nil)                            ; set again for a method, which is recognized when it is called
  (records nil :read-only t) (sourced? nil :read-only t))

(defstruct (stepper (:conc-name stepper/) (:copier nil) (:predicate nil)
                    (:constructor make-stepper (target driver)))
  "One use of the stepper.  TARGET is the entry of the function to step.  The stepper ends when control is back
in the function that called it, whose code is DRIVER, (entry . length), and whose frame is BASE."
  (target 0) (driver nil) (base 0)
  (started? nil)                        ; the target has been entered
  (again? nil)                          ; the target is entered by a jump, from the debugger's :STEP :RESTART
  (pending nil)                         ; (word . rbp): run until this return address is used, first of all
  (motion :s) (last-motion nil)         ; the command being carried out, and the one an empty line repeats
  (codes '()) (names '())               ; functions seen; names of functions compiled to be stepped, by entry
  (plain nil)                           ; the function without expressions that is stepped by instructions
  (dispatches '())                      ; generic functions being called, innermost first: STEP-DISPATCH
  (dispatching? nil)                    ; the last instruction was one of the dispatch's
  (method nil)                          ; (METHOD name) after a method function until its lambda is entered
  (code nil) (record nil) (rbp 0)       ; where it last stopped
  (outcome nil)                         ; (value) of RECORD, if it is a test that has jumped or not since
  (prompted? nil))

(defvar *stepper* nil "The STEPPER in use in this thread, or NIL.")

;;; ------------------------------------------------------------------------------------------
;;; Registers as objects.  A register may hold anything: only a word the collector would take for a
;;; reference is one (kernel-program.lisp :GC-EVACUATE-AMBIGUOUS).

(defconstant +heap-first-object-field+ 16 "GC state: the biased table of the object that covers each card.")
(defconstant +heap-generations-field+ 128 "GC state: the generation table.")
(defconstant +heap-generation-bytes+ 64 "Bytes per entry of the generation table.")
(defconstant +heap-live-generations+ 4 "Generations that hold objects; the entry after them is the spare.")

(defun %heap-object-size (address)
  "The size in bytes of the vector-shaped object at ADDRESS, a verified object start."
  (let ((tag (%mem-ref-word address)) (length (ash (%mem-ref-word (+ address 8)) -1)))
    (if (or (= tag #.(djos-constants:widetag :simple-array-unsigned-byte-8))
            (= tag #.(djos-constants:widetag :simple-base-string)))
        (+ 16 (logand (+ length 16) -16))
        (* 8 (logand (+ length 3) -2)))))

(defun %heap-reference? (word)
  "Whether WORD designates a cons or the start of a vector-shaped object in the heap.  Under the kernel
lock, so that no collection moves anything meanwhile; allocates nothing."
  (let* ((tag (logand word #.djos-constants:+lowtag-mask+)) (address (- word tag))
         (state #.(djos-constants:static-address :gc-state)))
    (let next ((g 0))
      (when (< g +heap-live-generations+)
        (let* ((entry (+ state +heap-generations-field+ (* +heap-generation-bytes+ g)))
               (start (%mem-ref-word entry)) (half (ash (%mem-ref-word (+ entry 8)) -1)))
          (cond ((not (<= start address (+ start half half -1))) (next (1+ g)))
                ((= tag #.djos-constants:+list-lowtag+) (< address (%mem-ref-word (+ entry 16))))
                ((not (<= (+ start half) address (1- (%mem-ref-word (+ entry 24))))) nil)
                (t
                 (let walk ((object (%mem-ref-word (+ (%mem-ref-word (+ state +heap-first-object-field+))
                                                      (* 8 (ash address #.(- djos-constants:+card-shift+)))))))
                   (cond ((= object address) t)
                         ((or (> object address) (< object (+ start half))) nil)
                         (t (walk (+ object (%heap-object-size object)))))))))))))

(defun %saved-object (address)
  "The object the raw word at the stack ADDRESS designates and T, or NIL and NIL.  Any word is allowed."
  (let* ((low (%mem-ref32 address)) (high (%mem-ref32 (+ address 4))) (byte (logand low 255))
         (tag (logand low #.djos-constants:+lowtag-mask+)))
    (cond ((or (evenp low)
               (and (zerop high) (or (= low #.djos-constants:+nil-descriptor+) (= low #.djos-constants:+t-descriptor+)))
               (and (= byte #.(djos-constants:widetag :character)) (zerop high) (< (ash low -8) #x110000))
               (= low #.(djos-constants:widetag :single-float)))
           (values (%stack-object address) t))
          ((or (>= high #x10000)
               (not (or (= tag #.djos-constants:+list-lowtag+) (= tag #.djos-constants:+other-lowtag+)
                        (= tag #.djos-constants:+fun-lowtag+))))
           (values nil nil))
          ;; a string literal lies in its unit's code
          ((let* ((object (- (%mem-ref-word address) tag))
                  (unit (find-if (lambda (u) (<= (first u) object (+ (first u) (second u) -16))) (image-units))))
             (and unit (= tag #.djos-constants:+other-lowtag+) (zerop (mod object 16))
                  (= (%word object) #.(djos-constants:widetag :simple-base-string))
                  (<= (+ object 16 (ash (%mem-ref32 (+ object 8)) -1)) (+ (first unit) (second unit)))))
           (values (%stack-object address) t))
          (t (%with-kernel-lock
               ;; the word is read again: a collection may have moved the object since
               (if (%heap-reference? (%mem-ref-word address))
                   (values (%stack-object address) t)
                   (values nil nil)))))))

(defconstant +register-text-limit+ 44 "The most characters of an object shown beside its register, the column width in PRINT-REGISTERS.")

(defun register-text (stepper address)
  "What the register saved at ADDRESS holds, for the reader: an object, or what an address points into."
  (let* ((word (%word address))
         (text (cond ((< (%frame-pointer) word (control-stack-high)) "stack")
                     ((find-if (lambda (u) (< -1 (- word (first u)) (second u))) (image-units))
                      (multiple-value-bind (object object?) (%saved-object address)
                        (if (and object? (stringp object))
                            (with-output-to-string (*standard-output*) (debugger-value object))
                            (let ((code (stepped-code-at stepper word)))
                              (if code (format nil "code of ~A" (stepped-code/name code)) "code")))))
                     (t (multiple-value-bind (object object?) (%saved-object address)
                          (cond ((not object?) "")
                                ((functionp object)
                                 (let ((code (stepped-code-at stepper (%function-entry object))))
                                   (if code (format nil "function ~A" (stepped-code/name code)) "generic function")))
                                (t (with-output-to-string (*standard-output*) (debugger-value object)))))))))
    (substitute #\Space #\Newline
                (if (> (length text) +register-text-limit+)
                    (concatenate 'string (subseq text 0 (- +register-text-limit+ 3)) "...")
                    text))))

;;; ------------------------------------------------------------------------------------------
;;; Code

(defun stepped-code-name (stepper entry)
  "The name to show for the function at ENTRY, a string: a local function or lambda is IN the global one
whose code comes before its own."
  (let ((known (assoc entry (stepper/names stepper))) (*print-case* :upcase))
    (if known
        (princ-to-string (or (cdr known) "a lambda"))
        (let ((name (code-name entry)))
          (if (and name (not (eq name :toplevel)) (fboundp name) (= (%function-entry (fdefinition name)) entry))
              (prin1-to-string name)
              (format nil "a function in ~S" (or name '??)))))))

(defun stepped-code-at (stepper address)
  "The STEPPED-CODE of the compiled function that holds ADDRESS, or NIL in an assembly routine."
  (or (find-if (lambda (code) (< -1 (- address (stepped-code/entry code))
                                 (- (stepped-code/end code) (stepped-code/entry code))))
               (stepper/codes stepper))
      (multiple-value-bind (entry end) (code-extent address)
        (when entry
          (let* ((records (frame-records entry end))
                 (code (make-stepped-code entry end
                                          (second (find +frame-entry-location+ records :key #'third))
                                          (stepped-code-name stepper entry)
                                          records
                                          (and (find-if #'source-record? records) t))))
            (push code (stepper/codes stepper))
            code)))))

(defun source-record? (record)
  "Whether the DBG1 RECORD (start end location . name) is an expression's: kind 6 or 7."
  (>= (logand (third record) 7) 6))

(defun expression-at (code address)
  "The DBG1 record of the innermost expression whose code holds ADDRESS, or NIL."
  (fold-left (lambda (best record)
               (if (and (source-record? record)
                        (<= (first record) address (1- (second record)))
                        (or (null best)
                            (< (- (second record) (first record)) (- (second best) (first best)))))
                   record
                   best))
             nil (stepped-code/records code)))

(defun after-call? (address)
  "Whether the instruction at ADDRESS is the MOV RAX, RDX that compiled code has after each call."
  (and (= (%mem-ref8 address) #x48)
       (let ((bytes (%mem-ref16 (1+ address)))) (or (= bytes #xD089) (= bytes #xC28B)))))

(defun compiled-to-step (stepper function)
  "FUNCTION itself if it is compiled; if it is interpreted, the same function compiled with its source
recorded, or NIL if it cannot be compiled alone."
  (let ((source (and (not (funcallable-instance? function)) (function-source function))))
    (cond ((null source) function)
          ((or (null *function-compiler*) (interpreted/env source)) nil)
          (t (let ((compiled (funcall *function-compiler* (interpreted/name source) (interpreted/lambda-list source)
                                      (interpreted/declarations source) (interpreted/forms source))))
               (push (cons (%function-entry compiled) (interpreted/name source)) (stepper/names stepper))
               compiled)))))

;;; ------------------------------------------------------------------------------------------
;;; Where to stop

(defun %run-until-return (word rbp)
  "Let the function whose return address is in the stack WORD run; its caller's frame is RBP.  The value
is what %STEP-STOPPED must return."
  (set-step-field :step-frame rbp)
  word)

(defun %step-stopped (frame)
  "Called by the kernel's :STEP-ENTRY after an instruction of a stepped thread, with interrupts of the
thread masked.  FRAME is the address of its saved registers.  Return 0 to go on instruction by
instruction, or the address of a stack word holding a return address, to run until it is used."
  (let ((stepper (or *stepper* (thread/stepper (current-thread)))))
    (if stepper
        (step-event stepper frame)
        (progn (set-step-field :step-state 0) 0))))

(defun step-end ()
  "Let the thread run without the stepper."
  (setf (thread/stepper (current-thread)) nil)
  (set-step-field :step-state 0))

(defun step-instead (frame rip function compiled)
  "Make the call stopped at the entry RIP of the interpreted FUNCTION one of COMPILED, the same function
compiled, with the same arguments.  Return the entry to go on at."
  (cond ((eq compiled function) rip)
        (t (%lap ((:rax (- frame 16) :raw) (:rcx compiled)) nil (mov (@ :rax) :rcx))
           (%mem-set-word (+ frame 8) (%function-entry compiled))
           (%function-entry compiled))))

(defun step-event (stepper frame)
  "Decide what the instruction boundary at FRAME means to STEPPER.  Values as for %STEP-STOPPED."
  (let* ((rip (%word (+ frame 8))) (rsp (+ frame 16)) (rbp (%word frame))
         (called? (= 1 (step-field :step-called))))
    (let next ()                         ; forget the generic functions that have returned
      (when (and (stepper/dispatches stepper) (> rsp (car (first (stepper/dispatches stepper)))))
        (pop (stepper/dispatches stepper))
        (setf (stepper/method stepper) nil)
        (next)))
    (cond ((stepper/pending stepper)
           (destructuring-bind (word . caller) (stepper/pending stepper)
             (setf (stepper/pending stepper) nil)
             (%run-until-return word caller)))
          ((not (stepper/started? stepper))
           ;; in %STEP-CALL or in what it needs to make the call, or unwinding to the call
           (cond ((and (= rip (stepper/target stepper)) (eq called? (not (stepper/again? stepper))))
                  (step-start stepper frame rip rsp rbp))
                 (called? (%run-until-return rsp rbp))
                 (t 0)))
          ((or (> rbp (stepper/base stepper))
               (and (= rbp (stepper/base stepper))
                    (< -1 (- rip (car (stepper/driver stepper))) (cdr (stepper/driver stepper)))))
           ;; returned from the target, or left it by a non-local exit
           (step-end)
           0)
          (called? (step-enter stepper frame rip rsp rbp))
          (t (let ((code (stepped-code-at stepper rip)))
               (cond ((null code) 0)
                     ;; a tail call; one of the function itself is a loop
                     ((and (= rip (stepped-code/entry code)) (not (eq code (stepper/code stepper))))
                      (step-enter stepper frame rip rsp rbp))
                     (t (setf (stepper/dispatching? stepper)
                              (not (or (stepped-code/sourced? code)
                                       (passes-on? stepper (stepped-code/entry code)))))
                        (step-consider stepper frame code rip rbp))))))))

(defun step-dispatch (stepper function rsp)
  "FUNCTION, a generic function, has been called with its return address at RSP.  Until it returns, the
calls that code without expressions makes, the dispatch's, are followed to the methods, which are
stepped if they record their source.  A dispatch is that address, the generic function's name and the
entries of the methods."
  (let ((gf (and function (function-generic-function function))))
    (push (list* rsp (and gf (%gf-name gf))
                 (and gf (mapcar (lambda (method) (%function-entry (%method-function method))) (%gf-methods gf))))
          (stepper/dispatches stepper)))
  (setf (stepper/dispatching? stepper) t)
  0)

(defun method-function-entry? (stepper entry)
  "Whether ENTRY is a method function's of the generic function being called."
  (and (stepper/dispatches stepper) (member entry (cddr (first (stepper/dispatches stepper)))) t))

(defun passes-on? (stepper entry)
  "Whether the function at ENTRY only calls the one that matters: APPLY, or a method function, which
applies the method's lambda expression."
  (or (= entry (%function-entry #'apply)) (method-function-entry? stepper entry)))

(defun saved-function (frame rip)
  "The function object being called, in the RAX saved in FRAME, if its entry is RIP; else NIL."
  (multiple-value-bind (object object?) (%saved-object (- frame 16))
    (and object? (functionp object) (= (%function-entry object) rip) object)))

(defun step-start (stepper frame rip rsp rbp)
  "The target has been called: step it whatever it is, by instructions if it has no expressions."
  (setf (stepper/started? stepper) t)
  (let ((code (stepped-code-at stepper rip)))
    (cond ((null code) (step-dispatch stepper (saved-function frame rip) rsp))   ; a trampoline
          (t (setf (stepper/code stepper) code)
             (unless (stepped-code/sourced? code)
               (setf (stepper/plain stepper) code)
               (format t "~&; ~A does not record its source: stepping by instructions.~%" (stepped-code/name code)))
             (step-consider stepper frame code rip rbp)))))

(defun step-enter (stepper frame rip rsp rbp)
  "The thread is at the entry RIP of a function or routine, its return address at RSP: go on in it if the
motion leads into it, else let it run."
  (let* ((function (saved-function frame rip))
         (into? (member (stepper/motion stepper) '(:s :i)))
         (compiled (and into? function (compiled-to-step stepper function))))
    (when compiled (setq rip (step-instead frame rip function compiled)))
    (when (method-function-entry? stepper rip)
      (setf (stepper/method stepper) (list 'method (cadr (first (stepper/dispatches stepper))))))
    (let ((code (stepped-code-at stepper rip)))
      (cond ((or (not into?) (and function (not compiled))) (%run-until-return rsp rbp))
            ((null code)
             (if (and function (funcallable-instance? function))
                 (step-dispatch stepper function rsp)
                 (%run-until-return rsp rbp)))
            ((or (stepped-code/sourced? code) (eq (stepper/motion stepper) :i))
             ;; a method's lambda expression has no name of its own
             (when (and (stepper/method stepper) (stepped-code/sourced? code))
               (push (cons rip (stepper/method stepper)) (stepper/names stepper))
               (setf (stepped-code/name code) (stepped-code-name stepper rip) (stepper/method stepper) nil))
             (setf (stepper/code stepper) code)
             (step-consider stepper frame code rip rbp))
            ((or (passes-on? stepper rip) (and (stepper/dispatches stepper) (stepper/dispatching? stepper))) 0)
            (t (%run-until-return rsp rbp))))))

(defun same-expression? (left right)
  "Whether the records LEFT and RIGHT, or NIL, are of one expression.  An inlined call can have a record
inside another with the same source."
  (or (eq left right)
      (and left right (string= (cdddr left) (cdddr right))
           (or (<= (first left) (first right) (second right) (second left))
               (<= (first right) (first left) (second left) (second right))))))

(defun note-outcome (stepper rip rbp)
  "If the expression of the last stop is a test that has just ended at RIP, its value is known by whether it jumped (D234)."
  (let ((record (stepper/record stepper)))
    (when (and record (null (stepper/outcome stepper)) (= rbp (stepper/rbp stepper)) (= (logand (third record) 7) 7)
               (not (and (<= (first record) rip) (< rip (second record)))))
      (let ((jumps-if (location-index (third record))))
        (unless (= jumps-if 0)
          (setf (stepper/outcome stepper) (list (if (= rip (second record)) (= jumps-if 2) (= jumps-if 1)))))))))

(defun step-consider (stepper frame code rip rbp)
  "Stop at RIP in CODE if the motion ends there, and carry out the command given."
  (note-outcome stepper rip rbp)
  (let ((record (expression-at code rip)))
    (flet ((arrive ()
             (setf (stepper/code stepper) code (stepper/record stepper) record (stepper/rbp stepper) rbp
                   (stepper/outcome stepper) nil)))
      (cond ((or (member (stepper/motion stepper) '(:i :j))
                 (eq code (stepper/plain stepper)))
             (let ((value (finished-value stepper frame rip rbp)))
               (unless (stepped-code/sourced? code) (setf (stepper/plain stepper) code))
               (arrive)
               (step-command stepper frame code record rip value)))
            ((or (< rip (stepped-code/body code)) (null record)) 0)
            ;; a tail call restores the caller's RBP before it jumps: still the same expression
            ((and (>= rbp (stepper/rbp stepper)) (same-expression? record (stepper/record stepper))) (arrive) 0)
            ;; back from a function stepped into: its value shows when the call's expression ends
            ((and (> rbp (stepper/rbp stepper)) (after-call? rip)) (arrive) 0)
            (t (let ((value (finished-value stepper frame rip rbp)))
                 (arrive)
                 (step-command stepper frame code record rip value)))))))

(defun finished-value (stepper frame rip rbp)
  "If the expression of the last stop ends just before RIP with its value in RAX, or was a test: its source and value
as a line of text.  Else NIL."
  (let ((record (stepper/record stepper)))
    (when (stepper/outcome stepper)
      (return-from finished-value (format nil "~A => ~S" (cdddr record) (first (stepper/outcome stepper)))))
    (when (and record (= rbp (stepper/rbp stepper)) (= (second record) rip) (= (logand (third record) 7) 6))
      (multiple-value-bind (object object?)
          (if (raw-location? (third record)) (values (%stack-double (- frame 16)) t) (%saved-object (- frame 16)))
        (when object?
          (format nil "~A => ~A" (cdddr record)
                  (with-output-to-string (*standard-output*) (debugger-value object))))))))

;;; ------------------------------------------------------------------------------------------
;;; The user's side

(defun print-registers (stepper frame)
  "Print the registers saved in FRAME, two on a line: hexadecimal, and the object if there is one."
  (do ((tail *step-registers* (cddr tail))) ((endp tail))
    (destructuring-bind ((left . left-offset) (right . right-offset) &rest more) tail
      (declare (ignore more))
      (format t "~&  ~3A ~16,'0X ~44A ~3A ~16,'0X ~A~%"
              left (%word (+ frame left-offset)) (register-text stepper (+ frame left-offset))
              right (%word (+ frame right-offset)) (register-text stepper (+ frame right-offset)))))
  (let ((flags (%word (- frame 8))))
    (format t "~&  RIP ~16,'0X RSP ~16,'0X RBP ~16,'0X  flags~:[~; CF~]~:[~; ZF~]~:[~; SF~]~:[~; OF~]~%"
            (%word (+ frame 8)) (+ frame 16) (%word frame)
            (logbitp 0 flags) (logbitp 6 flags) (logbitp 7 flags) (logbitp 11 flags)))
  ;; these four are the same everywhere in a thread's Lisp code
  (format t "~&  R12 ~16,'0X cards  R13 ~16,'0X thread  R14 ~16,'0X  R15 ~16,'0X~%"
          (%lap () (:rax :raw) (mov :rax :r12)) (%thread-block-address)
          (%lap () (:rax :raw) (mov :rax :r14)) (%lap () (:rax :raw) (mov :rax :r15))))

(defun stepped-function (frame code rip)
  "The closure in the frame of the function stopped at RIP in CODE, or NIL while its prologue runs."
  (and (>= rip (stepped-code/body code))
       (multiple-value-bind (object object?) (%saved-object (- (%word frame) 8))
         (and object? (functionp object) object))))

(defun print-stop (stepper frame code record rip value)
  "Show a stop: the VALUE just computed, the function and expression, the instruction, the registers."
  (format t "~&~%~@[~A~%~]~A +~X~@[: ~A~]~%" value (stepped-code/name code) (- rip (stepped-code/entry code))
          (and record (cdddr record)))
  (when *code-printer*
    (funcall *code-printer* (stepped-code/entry code) (stepped-code/end code) (stepped-function frame code rip)
             nil 0 rip))
  (print-registers stepper frame))

(defun step-frames (stepper frame)
  "The stepped calls, innermost first, as the debugger's frames."
  (let ((names (stepper/names stepper)) (stopped (%word (+ frame 8))))
    (mapcar (lambda (entry)
              (destructuring-bind (stub . pc) entry
                ;; FRAME-PC looks one byte before a return address
                (when (= pc stopped) (setq pc (1+ pc)))
                (let ((code (code-extent (1- pc))))
                  (make-frame (or (cdr (assoc code names)) (code-name (1- pc)) '??) (%word stub) pc))))
            (remove-if (lambda (entry) (>= (car entry) (stepper/base stepper))) (backtrace-frames frame)))))

(defun print-step-variables (frame code rip)
  "Print the arguments and variables of the function stopped at RIP in CODE."
  (if (< rip (stepped-code/body code))
      (write-line "     The function has no frame yet.")
      (let ((*debugger-locations* (make-hash-table)))
        ;; FRAME-PC looks one byte before a return address
        (debugger-print-bindings (make-frame nil (%word frame) (1+ rip))))))

(defun step-help ()
  "Print the stepper's commands."
  (format t "~&~%  :s           Next expression, into functions that record their source~%  :n           Next expression, over calls~%  :o           Run until this function returns~%  :i / :j      Next instruction, into / over calls~%  :c           Run to the end~%  empty line   Repeat the last of these~%")
  (format t "~%  :r           Show this stop again~%  :v           Show arguments and locals~%  :b           Show the calls being stepped~%  :dis         Disassemble the function~%  :a           Abort~%  :help        Show these commands~%  form         Evaluate a Lisp form~%~%"))

(defun step-out-word (frame code rip)
  "The address of the stack word with the return address of the function stopped at RIP in CODE, and its
caller's RBP.  The prologue is PUSH RBP, MOV RBP, RSP, and RET comes after POP RBP."
  (let ((rsp (+ frame 16)) (rbp (%word frame)))
    (cond ((or (= rip (stepped-code/entry code)) (= (%mem-ref8 rip) #xC3)) (values rsp rbp))
          ((= rip (1+ (stepped-code/entry code))) (values (+ rsp 8) rbp))
          (t (values (+ rbp 8) (%word rbp))))))

(defun step-move (stepper frame code rip motion)
  "Start MOTION from the stop at RIP in CODE.  Values as for %STEP-STOPPED."
  (setf (stepper/motion stepper) motion (stepper/last-motion stepper) motion)
  (ecase motion
    ((:s :i) (set-step-field :step-state +step-into+) 0)
    ((:n :j) (set-step-field :step-state +step-over+) 0)
    (:o (set-step-field :step-state +step-over+)
     (multiple-value-bind (word rbp) (step-out-word frame code rip) (%run-until-return word rbp)))
    (:c (step-end) 0)))

(defun step-command (stepper frame code record rip value)
  "Show the stop at RIP and carry out commands until one moves on, talking on *DEBUG-IO* as the debugger does (D220).
Values as for %STEP-STOPPED."
  (let ((eof (list nil)) (*standard-input* *debug-io*) (*standard-output* *debug-io*) (*error-output* *debug-io*))
    (print-stop stepper frame code record rip value)
    (let next ((prompt? t))
      (when prompt?
        (format t "~&step> ")
        (finish-output))
      (let* ((line (read-line *standard-input* nil eof))
             (blank? (and (stringp line) (string= "" (string-trim '(#\Space #\Tab #\Return) line))))
             (first? (not (stepper/prompted? stepper))))
        (setf (stepper/prompted? stepper) t)
        (cond ((eq line eof) (step-move stepper frame code rip :c))
              ;; the rest of the line that called the stepper is still pending: its end is no command
              ((and blank? first?) (next nil))
              ;; the listener takes a form at its last parenthesis: a return typed after it comes here
              ((and blank? (null (stepper/last-motion stepper))) (next t))
              (blank? (step-move stepper frame code rip (stepper/last-motion stepper)))
              (t
               (let ((form (handler-case (read-from-string line nil eof) (error () eof))))
                 (case form
                   ((:s :n :o :i :j :c) (step-move stepper frame code rip form))
                   (t (case form
                        (:r (print-stop stepper frame code record rip value))
                        (:v (print-step-variables frame code rip))
                        (:b (let ((i -1) (*debugger-locations* (make-hash-table)))
                              (dolist (entry (step-frames stepper frame))
                                (debugger-print-frame (incf i) entry (zerop i)))))
                        (:dis (print-code rip (stepped-function frame code rip)))
                        (:a (step-end) (abort))
                        ((:help :h :?) (step-help))
                        (t (cond ((eq form eof) (format t "~&That is not a form.~%"))
                                 ((keywordp form) (format t "~&Unknown command ~S; :help lists them.~%" form))
                                 (t (with-simple-restart (return-to-stepper "Return to the stepper.")
                                      (dolist (v (multiple-value-list (evaluate-typed-form form)))
                                        (fresh-line)
                                        (prin1 v)))))))
                      (next t))))))))))

;;; ------------------------------------------------------------------------------------------
;;; Entry points

(defun %step-call (stepper function arguments)
  "Call FUNCTION, whose entry is STEPPER's target, with TF set.  The stepper ends when control is back
in this function's code or in a caller's frame.  Only for STEP-FUNCTION, which restores the thread's fields."
  (setf (stepper/base stepper) (%frame-pointer))
  (multiple-value-prog1
      (progn (set-step-field :step-last-rip 0)
             (set-step-field :step-skip 0)
             (set-step-field :step-return 0)
             (set-step-field :step-state +step-into+)
             (%lap () nil (pushfq) (or :qword (@ :rsp) #x100) (popfq))
             (%apply function arguments))        ; in line: APPLY would be a call that is not the target
    (set-step-field :step-state 0)))

(defun step-compiled (function names arguments)
  "Call the compiled FUNCTION on ARGUMENTS under the stepper; NAMES maps entries of functions compiled
for this to their names.  Another use of the stepper in this thread goes on afterwards."
  (multiple-value-bind (entry end) (code-extent (%function-entry #'%step-call))
    (let* ((stepper (make-stepper (%function-entry function) (cons entry (- end entry))))
           (state (step-field :step-state)) (return (step-field :step-return)) (frame (step-field :step-frame))
           (called (step-field :step-called)) (rip (step-field :step-rip)) (skip (step-field :step-skip)))
      (setf (stepper/names stepper) names)
      (unwind-protect (let ((*stepper* stepper)) (%step-call stepper function arguments))
        (set-step-field :step-state 0)
        (set-step-field :step-last-rip 0)
        (set-step-field :step-return return)
        (set-step-field :step-frame frame)
        (set-step-field :step-called called)
        (set-step-field :step-rip rip)
        (set-step-field :step-skip skip)
        (set-step-field :step-state state)))))

(defun step-function (function &rest arguments)
  "Call FUNCTION, a function or the name of one, on ARGUMENTS under the single stepper and return its
values.  An interpreted function is compiled for this; one made inside other interpreted code runs
without stops, since compiled alone it would be other code."
  (let* ((function (if (functionp function) function (fdefinition function)))
         (names (make-stepper 0 nil))
         (compiled (compiled-to-step names function)))
    (cond (compiled (step-compiled compiled (stepper/names names) arguments))
          (t (format t "~&; ~S cannot be compiled alone and runs without stepping.~%" function)
             (apply function arguments)))))

(defun step-form (form thunk call)
  "The STEP macro's function: THUNK evaluates FORM, and CALL, if FORM is a function call, returns its
function and evaluated arguments."
  (let ((source (function-source thunk)))
    (cond ((and source (or (interpreted/env source) (null *function-compiler*)))
           (cond (call (apply #'step-function (funcall call)))
                 (t (format t "~&; ~S is inside interpreted code and runs without stepping.~%" form)
                    (funcall thunk))))
          (t (step-function thunk)))))

;;; ------------------------------------------------------------------------------------------
;;; The debugger's :STEP.  FRAMES are its frames from the selected one outward, (name rbp . pc).

(defun %undivert ()
  "Give the call that the stepper lets run its own return address back.  Only for a thread that is not
being stepped at the moment.  False if the address is nowhere in the stack's frames."
  (let ((return (step-field :step-return)) (trampoline (step-field :step-trampoline)))
    (or (zerop return)
        (let ((entry (find-if (lambda (entry) (= (%word (+ (car entry) 8)) trampoline))
                              (backtrace-frames (%frame-pointer)))))
          (when entry
            (%mem-set-word (+ (car entry) 8) return)
            (set-step-field :step-return 0)
            t)))))

(defun frame-function (frame)
  "The function whose call FRAME is.  Only for a frame that satisfies FRAME-EXIT?."
  (%stack-object (- (frame/rbp frame) 8)))

(defun frame-sourced? (stepper frame)
  "Whether the function FRAME is a call of records its expressions."
  (let ((code (stepped-code-at stepper (frame-pc frame))))
    (and code (stepped-code/sourced? code))))

(defun user-frame? (frame)
  "Whether FRAME is a call of a compiled global function of the user's, not the system's."
  (let ((name (frame/name frame)))
    (and (symbolp name) (not (eq name :toplevel)) (code-extent (frame-pc frame))
         (not (member (symbol-package name) (list (find-package "DJOS-SYSTEM") (find-package "COMMON-LISP")))))))

(defun frame-to-step (frames chosen?)
  "The frame of FRAMES to step: the first if the user has CHOSEN it, else the innermost one that records
its source, else the innermost one of the user's.  NIL if they are all the system's, as for interpreted code."
  (if chosen?
      (first frames)
      (let ((stepper (make-stepper 0 nil)))
        (or (find-if (lambda (frame) (frame-sourced? stepper frame)) frames)
            (find-if #'user-frame? frames)))))

(defun listener-thread? ()
  "Whether this thread is evaluating a form for the listener."
  (and *listener-frame* (= (cdr *listener-frame*) (%thread-block-address))
       (< (%frame-pointer) (car *listener-frame*))))

(defun debugger-stepper (frames target)
  "The stepper for going on from the debugger in the frame TARGET of FRAMES: the one in use, or a new
one that ends when the outermost function that records its source returns, or TARGET if there is none."
  (or *stepper*
      (let* ((old (thread/stepper (current-thread))) (stepper (make-stepper 0 nil))
             (last (or (find-if (lambda (frame) (frame-sourced? stepper frame)) frames :from-end t) target))
             (return-address (%word (+ (frame/rbp last) 8))))
        (multiple-value-bind (entry end) (code-extent (1- return-address))
          (setf (stepper/base stepper) (%word (frame/rbp last))
                (stepper/driver stepper) (if entry (cons entry (- end entry)) (cons return-address 16))
                (stepper/names stepper) (and old (stepper/names old))
                (stepper/prompted? stepper) t
                (thread/stepper (current-thread)) stepper)))))

(defun step-ready (stepper frame again?)
  "Prepare STEPPER and the thread's fields for going on in FRAME, or for calling its function AGAIN.
Return the function's STEPPED-CODE."
  (let ((code (stepped-code-at stepper (frame-pc frame))))
    (setf (stepper/started? stepper) (not again?)
          (stepper/again? stepper) again?
          (stepper/dispatches stepper) '() (stepper/method stepper) nil
          (stepper/plain stepper) nil
          (stepper/motion stepper) :s (stepper/last-motion stepper) :s
          (stepper/code stepper) code
          (stepper/record stepper) nil (stepper/rbp stepper) 0)
    (set-step-field :step-last-rip 0)
    (set-step-field :step-skip 0)
    (set-step-field :step-called 0)
    (set-step-field :step-state +step-into+)
    code))

(defun step-on-return (stepper frame)
  "Have STEPPER go on when the call FRAME is in returns.  The kernel replaces that call's return address
at the next instruction boundary."
  (let ((callee (find-if (lambda (entry) (and (= (cdr entry) (frame/return-address frame)) (= (%word (car entry)) (frame/rbp frame))))
                         (backtrace-frames (%frame-pointer))))
        (code (stepper/code stepper)))
    (when callee
      (setf (stepper/record stepper) (and code (expression-at code (frame-pc frame)))
            (stepper/rbp stepper) (frame/rbp frame)
            (stepper/pending stepper) (cons (+ (car callee) 8) (frame/rbp frame)))
      (%lap () nil (pushfq) (or :qword (@ :rsp) #x100) (popfq))
      (do () ((null (stepper/pending stepper))))
      t)))

(defun debugger-step (frames chosen? restart)
  "Invoke RESTART and step from where the program goes on in the frame FRAME-TO-STEP finds: from the next
expression, or by instructions if it records none.  Returns only if that is not possible."
  (let ((frame (frame-to-step frames chosen?)))
    (cond ((null restart)
           (format t "~&This error has no CONTINUE restart to step from. :step n takes restart n and steps; :step :restart runs the frame again.~%"))
          ((null frame)
           (format t "~&Interpreted code cannot be stepped from the middle. :step :restart starts again; a restart's number alone goes on without stepping.~%"))
          ((null (code-extent (frame-pc frame))) (format t "~&This code cannot be stepped.~%"))
          ;; ask for the restart's values first: the user may abort that
          (t (step-into-restart frames frame restart (restart-arguments restart))))))

(defun step-into-restart (frames frame restart arguments)
  "Invoke RESTART with ARGUMENTS and step from where the program goes on in FRAME, one of FRAMES."
  (if (not (%undivert))
      (format t "~&This code cannot be stepped.~%")
      (let* ((stepper (debugger-stepper frames frame)) (code (step-ready stepper frame nil)))
        (unless (stepped-code/sourced? code)
          (setf (stepper/plain stepper) code)
          (format t "~&; ~A does not record its source: stepping by instructions.~%" (stepped-code/name code)))
        (cond ((and *interrupted-frame* (> (frame/rbp frame) *interrupted-frame*))
               ;; interrupted there or in something it called: at the interrupted instruction
               (let ((flags (+ *interrupted-frame* +interrupt-frame-flags+)))
                 (%mem-set-word flags (logior (%word flags) #x100)))
               (apply #'invoke-restart restart arguments))
              ((step-on-return stepper frame) (apply #'invoke-restart restart arguments))
              (t (step-end)
                 (format t "~&This code cannot be stepped.~%"))))))

(defun debugger-step-again (frames chosen? form)
  "Call the function of the frame FRAME-TO-STEP finds again under the stepper, with its original arguments.
Without such a frame, step FORM, the one the user typed, from here and print its values.  Returns only if the
frame cannot be left, or after FORM."
  (let ((frame (frame-to-step frames chosen?)))
    (cond ((and (null frame) (listener-thread?))
           (format t "~&; Evaluating ~S again.~%" form)
           (print-values (multiple-value-list
                          (eval (if (and (consp form) (eq (car form) 'step)) form (list 'step form))))))
          ((not (and frame (frame-exit? frame)))
           (format t "~&This frame cannot be called again: select another with :frame n.~%"))
          ((not (%undivert)) (format t "~&This code cannot be stepped.~%"))
          (t (let ((stepper (debugger-stepper frames frame)))
               (step-ready stepper frame t)
               (setf (stepper/target stepper) (%function-entry (frame-function frame)))
               ;; no call returns to the stepper: :CLC-STEP-LANDING starts it when the unwinding gets there
               (set-step-field :step-frame (frame/rbp frame))
               (set-step-field :step-return 1)
               (debugger-frame-exit frame t nil))))))

(defun step-install ()
  "Put %STEP-STOPPED where the kernel's single-step trap finds it."
  (%static-set #.(djos-constants:static-root :step) #'%step-stopped))
(step-install)
(push 'step-install *init-hooks*)

(import '(step-function) "COMMON-LISP-USER")
