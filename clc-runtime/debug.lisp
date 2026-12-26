;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;;; The interactive debugger (D81, D208; CLHS 9.1.5, INVOKE-DEBUGGER).  Where the listener binds
;;;; *DEBUGGER-INTERACTIVE*, an unhandled condition (and BREAK) enters RUN-DEBUGGER instead of being
;;;; reported and unwound.  The debugger shows the condition, the program's call it came from and the
;;;; restarts, and reads at the prompt "debug[N]> ", N being the nesting level: a restart's number, a
;;;; command (*DEBUGGER-COMMANDS* has them all, and :HELP prints it), or forms to evaluate, in which
;;;; an error enters a nested level.  End of input leaves one level, as :ABORT does.
;;;;
;;;; The backtrace walks the RBP chain: every CLC function opens a frame with PUSH RBP / MOV
;;;; RBP,RSP (clc-codegen.lisp CG-FUNCTION), so the word at RBP is the caller's RBP and the next is
;;;; the return address into the caller.  A frame is named by the function its return address lies
;;;; in: the nearest entry of a global function (a symbol's or a SETF function) at or below the
;;;; address.  Only stack words are read; the walk stops at the thread's CONTROL_STACK_HIGH.
;;;; - A lambda shows as the global function whose code comes before its own, usually the one it
;;;;   was written in.
;;;; - A frame replaced by a tail call is gone (D46).
;;;; - CLC's DBG1 ranges identify live lexical slots and captures. Never interpret scratch
;;;;   slots, raw frames or the return address itself as Lisp objects.

(defvar *debugger-level* 0
  "Current nesting depth of the interactive debugger, used in its prompt.")

(defvar *debugger-colors*
  '((:heading . "1;91") (:report . "91") (:title . "1") (:choice . "36") (:selected . "1;32") (:place . "33")
    (:name . "36") (:note . "90") (:prompt . "91"))
  "The colors of the debugger's text on the console: for each kind of text the parameters of ANSI's ESC [ ... m (D216).  A
kind without an entry is not colored, and with NIL nothing is.")

(defun write-color (parameters)
  "Send the console ESC [ PARAMETERS m, past the stream's column, which FRESH-LINE looks at: it takes no room."
  (map nil #'write-utf-8 (format nil "~C[~Am" (code-char 27) parameters)))

(defun call-with-color (kind thunk)
  "Call THUNK with what it prints in the color *DEBUGGER-COLORS* has for KIND, if standard output is the console itself:
text collected in a string, or sent to a file, gets no escape sequences."
  (let ((parameters (cdr (assoc kind *debugger-colors*))))
    (if (and parameters (eq *standard-output* *console*))
        (unwind-protect (progn (write-color parameters) (funcall thunk))
          (write-color 0))
        (funcall thunk))))

(defmacro with-color ((kind) &body body)
  "Evaluate BODY as the thunk of CALL-WITH-COLOR."
  `(call-with-color ,kind (lambda () ,@body)))

(defvar *code-names* nil
  "A simple vector of (entry . name) for every global function, by entry address, made when a
backtrace needs it.")

(defvar *code-names-units* -1
  "The number of linked units when *CODE-NAMES* was made: a unit linked since (a FASL loaded, a
file compiled) makes it again, or the new unit's functions would be named after older ones.")

(defun linked-unit-count ()
  "Read the unit count used to invalidate cached code names, or zero before linking."
  (let ((table (%static-ref #.(djos-constants:static-root :unit-table))))
    (if (and (integerp table) (plusp table)) (%word table) 0)))

(defun %function-entry (function)
  "Read the raw entry address of a closure, retrying if a collection moved it."
  ;; the raw entry of a closure (its element 0, [closure+5]); read again if a collection moved it
  (let next ()
    (let* ((count (gc-count))
           (entry (%word (+ (%address function) 5))))
      (if (= count (gc-count)) entry (next)))))

(defun last-of-each-address (entries)
  "ENTRIES, a list of (address . name) sorted by address, with only the last of those at one address.  CODE-NAMES pushes
the marks of units last, so they come first, and a function's name wins over a unit's mark.  Neighbors are all there is
to compare: REMOVE-DUPLICATES on the unsorted list compared every pair, which took most of the time."
  (let next ((entries entries) (kept '()))
    (cond ((endp entries) (nreverse kept))
          ((and kept (eql (car (first entries)) (car (first kept)))) (next (rest entries) (cons (first entries) (rest kept))))
          (t (next (rest entries) (cons (first entries) kept))))))

(defun code-names ()
  "Build the address-sorted index of named function entries used for backtraces."
  (let ((entries '()))
    (flet ((note (name)
             (when (fboundp name)
               (let ((f (fdefinition name)))
                 (when (and (functionp f) (not (funcallable-instance? f)))
                   (push (cons (%function-entry f) name) entries))))))
      (do-all-symbols (s)
        (unless (or (macro-function s) (special-operator-p s)) (note s))
        (note (list 'setf s))))
    ;; each linked unit's code (the unit table, static root slot 12, D65): its start marks code
    ;; before its first global function (its toplevel forms), its end code that is no unit's
    (let ((table (%static-ref #.(djos-constants:static-root :unit-table))))
      (when (and (integerp table) (plusp table))
        (dotimes (i (%word table))
          (let ((code (%word (+ table 32 (* 32 i))))
                (size (%word (+ table 40 (* 32 i)))))
            (push (cons code :toplevel) entries)
            (push (cons (+ code size) nil) entries)))))
    (setq *code-names-units* (linked-unit-count))
    (setq *code-names* (coerce (last-of-each-address (stable-sort entries #'< :key #'car)) 'vector))))

(defun code-name (address)
  "The name of the global function whose code holds ADDRESS (the nearest entry at or below it),
:TOPLEVEL in a unit's code before its first global function, or NIL."
  (let* ((names (if (and *code-names* (eql *code-names-units* (linked-unit-count)))
                    *code-names*
                    (code-names))))
    ;; the last entry <= ADDRESS
    (let next ((low 0) (high (length names)))
      (if (< low high)
          (let ((mid (floor (+ low high) 2)))
            (if (<= (car (svref names mid)) address) (next (1+ mid) high) (next low mid)))
          (and (plusp low) (cdr (svref names (1- low))))))))

(defvar *interrupted-frame* nil
  "In an interrupt function, the frame address of the kernel's :INTERRUPT-TRAMPOLINE that called it.")

(defconstant +interrupt-frame-rip+ 96 "The interrupted RIP's offset from *INTERRUPTED-FRAME*.")
(defconstant +interrupt-frame-flags+ 88 "The interrupted RFLAGS' offset from *INTERRUPTED-FRAME*.")
(defconstant +interrupt-frame-end+ 104 "The interrupted RSP's offset from *INTERRUPTED-FRAME*.")

(defun interrupted-address ()
  "The address to show for the code *INTERRUPTED-FRAME* interrupted, as a return address: readers look one
byte before it.  An assembly routine has no frame and no name, so for one it is the return address into the
compiled function that called it, the innermost such address on the stack above that function's frame."
  (let* ((rip (%word (+ *interrupted-frame* +interrupt-frame-rip+)))
         (start (+ *interrupted-frame* +interrupt-frame-end+))
         (end (min (%word *interrupted-frame*) (+ start 512) (control-stack-high))))
    (if (code-extent rip)
        (1+ rip)
        (let next ((address start))
          (cond ((>= address end) (1+ rip))
                ((code-extent (1- (%word address))) (%word address))
                (t (next (+ address 8))))))))

(defun backtrace-frames (rbp)
  "The frames from RBP up: a list of (rbp . return-address), innermost first."
  (let ((high (control-stack-high))
        ;; a call the stepper lets run returns by way of a kernel routine (D196)
        (stepped (%mem-ref-word (+ (%thread-block-address) #.(djos-constants:thread-offset :step-return))))
        (trampoline (%mem-ref-word (+ (%thread-block-address) #.(djos-constants:thread-offset :step-trampoline)))))
    (let next ((rbp rbp) (count 0) (frames '()))
      (if (and (< count 5000) (< 0 rbp high) (zerop (logand rbp 7)))
          (let* ((caller (%word rbp))
                 (return-address (if (eql rbp *interrupted-frame*)
                                     (interrupted-address)
                                     (%word (+ rbp 8))))
                 (frames (cons (cons rbp (if (and (= return-address trampoline) (plusp stepped)) stepped return-address))
                               frames)))
            (if (< rbp caller high) (next caller (+ count 1) frames) (nreverse frames)))
          (nreverse frames)))))

(defun backtrace-names (&optional (rbp (%frame-pointer)))
  "The names of the functions on the stack, innermost first: each frame's caller, from its return
address."
  (mapcar (lambda (frame) (or (code-name (cdr frame)) '??)) (backtrace-frames rbp)))

(defconstant +frame-mask-location+ 24
  "DBG1 kind 0, slot 3: this frame saves the interrupt mask for debugger transfers.")

(defconstant +frame-entry-location+ 32
  "DBG1 kind 0, slot 4: a function's prologue, from its entry to where its other records start.")

(defun frame-records (low high)
  "The (start end location . name) records that overlap the addresses from LOW below HIGH, in the
unit holding LOW; NIL for unmapped code.  The last eight bytes of a CLC unit give its table's offset
and DBG1 signature."
  (let ((unit (find-if (lambda (u) (< -1 (- low (first u)) (second u))) (image-units))))
    (when unit
      (let* ((base (first unit)) (end (+ base (second unit) -8)))
        (when (and (>= end base) (= (%mem-ref32 (+ end 4)) #x31474244))
          (let next ((p (+ base (%mem-ref32 end))) (records nil))
            (cond ((= p end) (nreverse records))
                  ((> (+ p 16) end) nil)
                  (t
                   (let* ((n (%mem-ref32 (+ p 12))) (after (+ p 16 (* 4 n)))
                          (from (+ base (%mem-ref32 p))) (to (+ base (%mem-ref32 (+ p 4)))))
                     (when (and (<= after end) (< from high) (< low to))
                       (let ((name (make-string n)))
                         (dotimes (i n)
                           (setf (char name i) (code-char (%mem-ref32 (+ p 16 (* 4 i))))))
                         (push (list* from to (%mem-ref32 (+ p 8)) name) records)))
                     (next after records))))))))))

(defun frame-locations (pc)
  "Return the live (location . name) records at PC, or NIL for unmapped code."
  (let ((records (mapcar #'cddr (frame-records pc (1+ pc)))))
    (and (or (assoc 0 records) (assoc +frame-mask-location+ records))
         records)))

(defun code-extent (address)
  "The entry and the end of the compiled function whose code holds ADDRESS, or NIL where its unit
does not record them (assembly routines, code compiled before D184)."
  (flet ((record (location address)
           (find location (frame-records address (1+ address)) :key #'third)))
    (let* ((prologue (record +frame-entry-location+ address))
           (body (record +frame-mask-location+ (if prologue (second prologue) address)))
           (prologue (or prologue (and body (record +frame-entry-location+ (1- (first body)))))))
      (when (and prologue body (= (second prologue) (first body)))
        (values (first prologue) (second body))))))

;;; ---- DISASSEMBLE (D184).  LAP's disassembler comes with the compiler, which sets these two.

(defvar *code-printer* nil
  "Function of an entry address, an end address, a closure or NIL, a return address or NIL, a number of
instructions or NIL and optionally the address of the only instruction wanted, which prints that code
(clc-disassemble.lisp); NIL without the compiler.")
(defvar *function-compiler* nil
  "Function that compiles an interpreted function from its name, lambda list, declarations and forms.")
(defvar *compiled-function* nil "Where a unit made by *FUNCTION-COMPILER* leaves its function.")

(defun print-code (address function &key return-address context)
  "Print the code of the compiled function holding ADDRESS, whose closure is FUNCTION if known."
  (multiple-value-bind (entry end) (code-extent address)
    (cond ((null *code-printer*)
           (format t "~&; There is no disassembler: the compiler is not loaded.~%"))
          (entry (funcall *code-printer* entry end function return-address context))
          (t (format t "~&; The extent of the code at #x~X is not recorded.~%" address)))))

(defun disassemble (designator)
  "Print the machine code of a function, a function's or macro's name, or a lambda expression, and
return NIL.  An interpreted function is compiled for this, but stays interpreted."
  (let* ((function (cond ((functionp designator) designator)
                         ((and (consp designator) (eq (car designator) 'lambda)) (compile nil designator))
                         ((and (symbolp designator) (macro-function designator)))
                         (t (fdefinition designator))))
         (code (if (funcallable-instance? function) (%object-ref function 2) function))
         (source (function-source code))
         (title (if (or (functionp designator) (and (consp designator) (eq (car designator) 'lambda)))
                    function
                    designator)))
    (cond ((and source (interpreted/env source))
           (format t "~&; ~S is interpreted, inside other interpreted code: it has no machine code of its own.~%" title))
          ((and source *function-compiler*)
           (let ((compiled (funcall *function-compiler* (interpreted/name source) (interpreted/lambda-list source)
                                    (interpreted/declarations source) (interpreted/forms source))))
             (format t "~&; ~S is interpreted; compiled, it is:~%" title)
             (print-code (%function-entry compiled) compiled)))
          (t (format t "~&; ~:[~;The discriminating function of ~]~S:~%" (not (eq code function)) title)
             (print-code (%function-entry code) code)))
    nil))

(defun debugger-value (value)
  "Keep a long, circular or unprintable value from obscuring the rest of a trace."
  (let ((*print-length* 6) (*print-level* 3) (*print-circle* t)
        (*print-pretty* nil) (*print-readably* nil))
    (handler-case
        (if (and (stringp value) (> (length value) 100))
            (format t "~S..." (subseq value 0 100))
            (prin1 value))
      (error () (write-string "#<unprintable>")))))

(defun raw-location? (location)
  "Whether the word a DBG1 LOCATION designates is an unboxed double-float (D217)."
  (/= 0 (logand location #.djos-constants:+raw-double-location+)))

(defun descriptor-location (location)
  "LOCATION as if its word were an object: its kind and 8 times its index."
  (logand location #.(1- djos-constants:+raw-double-location+)))

(defun %stack-double (address)
  "The double-float whose inverted bits are the stack word at ADDRESS."
  (make-double-from-halves (logxor (%mem-ref32 (+ address 4)) #xFFFFFFFF) (logxor (%mem-ref32 address) #xFFFFFFFF)))

(defun %frame-argument (rbp count index raw?)
  "Argument INDEX of the COUNT that the function with the frame RBP was called with, an unboxed double-float if RAW?."
  ;; pushed left to right above the caller's RBP
  (let ((address (+ rbp 8 (* 8 (- count index)))))
    (if raw? (%stack-double address) (%stack-object address))))

(defun argument-record (index records)
  "The one of RECORDS, (location . name), that names argument INDEX, or NIL."
  (find (+ 1 (* 8 index)) records :key (lambda (record) (descriptor-location (car record)))))

(defun %frame-variable-word (rbp location)
  "Read only a live CLC slot or capture described by LOCATION for the suspended RBP: the value, or
the cons holding it if LOCATION is odd."
  (let ((index (ash (descriptor-location location) -3)))
    (cond
      ((raw-location? location) (%stack-double (- rbp (* 8 (1+ index)))))
      ((logbitp 2 location)
       (%lap ((:rax (%stack-object (- rbp 8))) (:rcx index :raw)) (:rax)
         (mov :rax (@ (+ :rax (* :rcx 8) 5)))))
      (t (%stack-object (- rbp (* 8 (1+ index))))))))

(defun %frame-local (rbp location)
  "The value of the variable at LOCATION, with %FRAME-WORD's requirements."
  (let ((word (%frame-variable-word rbp location)))
    (if (oddp location) (car word) word)))

(defvar *debugger-locations* nil "PC to live bindings for one invocation of the debugger.")

;;; ---- The debugger's view of the stack (D208).  A frame's kind says how it is shown: a :CALL of a compiled
;;; function, a :FORM of interpreted code, a form :TYPED at a debugger's prompt, or, only by :B :ALL, one of
;;; the :SYSTEM's.

(defstruct (frame (:conc-name frame/) (:copier nil) (:predicate nil)
                  (:constructor make-frame (name rbp return-address)))
  "A call on this thread's stack: the NAME of the function it runs, ?? if unknown; the function's RBP; and the
RETURN-ADDRESS at which it goes on after the call it is in.  RBP is an address, good only while the call lasts."
  (name nil :read-only t) (rbp 0 :read-only t) (return-address 0 :read-only t))

(defun frame-pc (frame)
  "The address to look FRAME's function and scope up by: the last byte of the call it is in, since the return
address may lie past the end of either."
  (1- (frame/return-address frame)))

(defparameter *signalling-functions*
  '(error cerror signal warn break invoke-debugger run-debugger handle-runtime-error signal-runtime-error
    undefined-function-value unbound-variable-value case-failure check-type-error keyboard-interrupt
    %run-interrupts ??)
  "Functions that only bring an error or a break to the debugger: its frames start outside them.")

(defun debugger-frames ()
  "The frames outside the debugger and what brought the condition to it, innermost first."
  (let* ((frames (mapcar (lambda (entry)
                           (destructuring-bind (stub . return-address) entry
                             (make-frame (or (code-name return-address) '??) (%word stub) return-address)))
                         (backtrace-frames (%frame-pointer))))
         (start (position 'invoke-debugger frames :key #'frame/name))
         (outside (if start (nthcdr (1+ start) frames) frames)))
    (or (member-if-not (lambda (frame) (member (frame/name frame) *signalling-functions*)) outside) outside)))

(defun frame-arguments (frame)
  "The arguments FRAME's function was called with and T, or NIL and NIL for code that does not record them."
  (let* ((rbp (frame/rbp frame))
         (records (and (< (%frame-pointer) rbp (control-stack-high)) (frame-locations (frame-pc frame))))
         (count (and records (%stack-object (- rbp 16)))))
    (if (and (typep count 'fixnum) (<= 0 count) (<= (+ rbp 16 (* 8 count)) (control-stack-high)))
        (let next ((i (1- count)) (arguments nil))
          (if (minusp i)
              (values arguments t)
              (let ((record (argument-record i records)))
                (next (1- i) (cons (%frame-argument rbp count i (and record (raw-location? (car record)))) arguments)))))
        (values nil nil))))

(defun interpreter-frame? (frame)
  "Whether FRAME runs the interpreter's code, all of which is one unit (eval.lisp)."
  (let* ((entry (%function-entry #'eval-in-environment))
         (unit (find-if (lambda (unit) (< -1 (- entry (first unit)) (second unit))) (image-units))))
    (and unit (< -1 (- (frame-pc frame) (first unit)) (second unit)))))

(defun frame-form (frame)
  "The form FRAME of the interpreter evaluates and its environment, or NIL and NIL for the helpers in between."
  (let ((arguments (frame-arguments frame)))
    (if (and (= (length arguments) 2) (consp (first arguments)) (eval-env? (second arguments))
             (not (member (frame/name frame) '(eval-arguments eval-body))))
        (values (first arguments) (second arguments))
        (values nil nil))))

(defun system-function? (frame)
  "Whether FRAME runs a function of DJOS-SYSTEM's."
  (let ((name (frame/name frame)))
    (and (symbolp name) (eq (symbol-package name) (find-package "DJOS-SYSTEM")))))

(defun frame-kinds (frames)
  "The kind of each of FRAMES, a vector.  Those outside the form this level's error is in, which belong to
the listener or to the debugger levels below, are the system's; so are DJOS-SYSTEM's functions, unless no
others are running."
  (let* ((outside? nil)
         (kinds (mapcar
                 (lambda (frame)
                   (let ((name (frame/name frame)))
                     (cond (outside? :system)
                           ((eq name 'evaluate-typed-form) (setq outside? t) :typed)
                           ((eq name '??) :system)
                           ((interpreter-frame? frame) (if (frame-form frame) :form :system))
                           ((system-function? frame) :helper)
                           (t :call))))
                 frames))
         (helpers (if (or (member :call kinds) (member :form kinds)) :system :call)))
    (map 'vector (lambda (kind) (if (eq kind :helper) helpers kind)) kinds)))

(defun print-frame-name (name)
  "Print a function's name in lower case, without DJOS-SYSTEM's prefix."
  (let ((*print-case* :downcase))
    (if (and (symbolp name) (eq (symbol-package name) (find-package "DJOS-SYSTEM")))
        (princ name)
        (prin1 name))))

(defun print-call (frame)
  "Print FRAME as the call it is, on one line: its function and arguments, abbreviated."
  (if (eq (frame/name frame) :toplevel)
      (write-string "a toplevel form")
      (multiple-value-bind (arguments known?) (frame-arguments frame)
        (write-char #\()
        (print-frame-name (frame/name frame))
        (dolist (argument arguments) (write-char #\Space) (debugger-value argument))
        (unless known? (write-string " ..."))
        (write-char #\)))))

(defun environment-function (environment)
  "The name of the interpreted function that ENVIRONMENT is in, its innermost named block, or NIL."
  (car (find-if #'car (eval-env/blocks environment))))

(defconstant +frame-text-limit+ 110 "The most characters of a call or form a backtrace shows.")

(defun print-frame (frame kind)
  "Print FRAME, of KIND, on the rest of the line: a call with its arguments, or an interpreted form."
  (let ((*print-case* :downcase))
    (flet ((show (thunk)
             (let ((text (substitute #\Space #\Newline (with-output-to-string (*standard-output*) (funcall thunk)))))
               (if (> (length text) +frame-text-limit+)
                   (progn (write-string text *standard-output* :end (- +frame-text-limit+ 3)) (write-string "..."))
                   (write-string text)))))
      (handler-case
          (case kind
            (:form (multiple-value-bind (form environment) (frame-form frame)
                     (show (lambda () (debugger-value form)))
                     (with-color (:note)
                       (format t "   [interpreted~@[, in ~S~]]" (environment-function environment)))))
            (:typed (let ((form (first (frame-arguments frame))))
                      (show (lambda () (debugger-value form)))
                      (with-color (:note) (write-string "   [the form you typed]"))))
            (t (show (lambda () (print-call frame)))))
        (error () (write-string "(a frame that cannot be shown)"))))))

(defun frame-expression (frame)
  "The text of the expression FRAME's function is evaluating, or NIL if its code does not record it."
  (let ((code (and (fboundp 'stepped-code-at) (stepped-code-at (make-stepper 0 nil) (frame-pc frame)))))
    (when (and code (stepped-code/sourced? code))
      (cdddr (expression-at code (frame-pc frame))))))

(defun debugger-print-frame (index frame &optional (selected t) (kind :call))
  "Print one line of a backtrace: FRAME's number, marked if it is the selected one, and its call or form."
  (fresh-line)
  (let ((kind (if selected :selected :note)))
    ;; the color ends right after the mark: an escape sequence and "> " would look like a prompt to run-hyperv.ps1
    (if selected (with-color (kind) (write-char #\>)) (write-char #\Space))
    (with-color (kind) (format t "~3D: " index)))
  (print-frame frame kind)
  (terpri))

(defun debugger-print-bindings (frame)
  "Print the arguments and locals of FRAME on two lines, for the stepper.  Its address is one byte after the
instruction asked about: the last byte of a call is still inside the lexical scope."
  (let* ((rbp (frame/rbp frame)) (pc (frame-pc frame))
         (records (or (gethash pc *debugger-locations*)
                      (setf (gethash pc *debugger-locations*) (frame-locations pc))))
         (names nil) (locals nil))
    (multiple-value-bind (arguments known?) (frame-arguments frame)
      (cond ((not known?) (write-line "     Bindings unavailable."))
            (t (write-string "     Arguments:")
               (unless arguments (write-string " (none)"))
               (let next ((i 0) (tail arguments))
                 (when tail
                   (let ((name (cdr (argument-record i records))))
                     (when name (push (cons name (car tail)) names))
                     (format t " ~@[~A=~]" name)
                     (debugger-value (car tail))
                     (next (1+ i) (cdr tail)))))
               (format t "~%     Locals:")
               (dolist (record records)
                 (let ((location (car record)) (name (cdr record)))
                   (when (<= 2 (logand location 7) 5)
                     (let ((argument (assoc name names :test #'string=))
                           (value (%frame-local rbp location)))
                       ;; Suppress an unchanged parameter's duplicate slot, not a reassignment.
                       (when argument (setq names (remove argument names :count 1)))
                       (unless (and argument (eql value (cdr argument)))
                         (setq locals t)
                         (format t " ~A=" name)
                         (debugger-value value))))))
               (unless locals (write-string " (none)"))
               (terpri))))))

;;; ---- One level of the debugger

(defstruct (debugger (:conc-name debugger/) (:copier nil) (:predicate nil)
                     (:constructor make-debugger (condition level restarts below frames kinds)))
  "One level of the debugger: the CONDITION it is for, the RESTARTS outside it and those of them the
level BELOW has too, the FRAMES with their KINDS, the index of the CURRENT one, and whether the user CHOSE it."
  (condition nil :read-only t) (level 1 :read-only t) (restarts nil :read-only t) (below nil :read-only t)
  (frames nil :read-only t) (kinds nil :read-only t)
  (current 0) (chosen? nil))

(defun debugger-frame (debugger)
  "The selected frame and its kind."
  (values (nth (debugger/current debugger) (debugger/frames debugger))
          (if (debugger/frames debugger) (svref (debugger/kinds debugger) (debugger/current debugger)) nil)))

(defun debugger-restart (debugger name)
  "The innermost restart called NAME outside this level, or NIL."
  (find name (debugger/restarts debugger) :key #'restart-name))

(defun debugger-continuation (debugger)
  "This level's own CONTINUE restart, or NIL: one of a level below would silently leave this one."
  (let ((restart (debugger-restart debugger 'continue)))
    (if (member restart (debugger/below debugger)) nil restart)))

(defvar *debugger* nil "The innermost level of the debugger, a DEBUGGER, or NIL.")

(defun condition-title (condition)
  "What to call CONDITION in a heading: its type, or BREAK for the condition BREAK makes."
  (if (eq (type-of condition) 'simple-condition) 'break (type-of condition)))

(defun print-report (condition)
  "Print CONDITION's report, indented, however many lines it takes."
  (let ((report (handler-case (let ((*print-pretty* t)) (format nil "~A" condition))
                  (error () (format nil "#<~S, whose report failed>" (type-of condition))))))
    (let next ((start 0))
      (let ((end (position #\Newline report :start start)))
        (fresh-line)
        (with-color (:report) (format t "  ~A" (subseq report start end)))
        (terpri)
        (when end (next (1+ end)))))))

(defun debugger-print-restarts (restarts)
  "Print RESTARTS, innermost first, with the numbers that invoke them."
  (let ((width (fold-left (lambda (n r) (max n (length (symbol-name (restart-name r))))) 0 restarts)))
    (format t "~&~%")
    (with-color (:title) (write-string "Restarts (type a number):"))
    (terpri)
    (for-each-from
     0 1 restarts
     (lambda (i r)
       (fresh-line)
       (with-color (:choice) (format t "~3D: [~A]" i (restart-name r)))
       (when (restart/report-function r)
         (write-string (make-string (- (1+ width) (length (symbol-name (restart-name r))))
                                    :initial-element #\Space))
         (handler-case (print-restart r *standard-output*)
           (error () (write-string "(its report failed)"))))
       (terpri)))))

(defun debugger-describe (debugger)
  "Show what happened, where, and what can be done about it."
  (let* ((condition (debugger/condition debugger))
         (thread (current-thread-object)) (name (and thread (thread/name thread)))
         (heading (format nil "---- Debugger level ~D ---- ~S~@[ in thread ~S~] " (debugger/level debugger)
                          (condition-title condition) (if (equal name "main thread") nil name))))
    (when (and *debugger-colors* (eq *standard-output* *console*))
      (write-color 0))                  ; Ctrl-C may have stopped a program in the middle of its own
    (format t "~&~%")
    (with-color (:heading)
      (format t "~A~A" heading (make-string (max 4 (- 76 (length heading))) :initial-element #\-)))
    (format t "~%~%")
    (print-report condition)
    (multiple-value-bind (frame kind) (debugger-frame debugger)
      (when (member kind '(:call :form :typed))
        (format t "~&~%  In ")
        (print-frame frame kind)
        (let ((expression (handler-case (frame-expression frame) (error () nil))))
          (when expression
            (terpri)
            (with-color (:place) (format t "  at ~A" expression))))
        (terpri)))
    (debugger-print-restarts (debugger/restarts debugger))
    (terpri)
    (with-color (:note)
      (format t ":b backtrace   :v variables   :up :down~:[~;   :c continue~]~:[~;   :a abort~]   :help"
              (debugger-continuation debugger) (debugger-restart debugger 'abort)))
    (terpri)))

(defun debugger-resume (debugger)
  "Say which level this is after one above it has been left."
  (let ((report (handler-case (format nil "~A" (debugger/condition debugger))
                  (error () "its report failed"))))
    (format t "~&~%")
    (with-color (:heading)
      (format t "Back in debugger level ~D ---- ~S: ~A" (debugger/level debugger)
              (condition-title (debugger/condition debugger)) (subseq report 0 (position #\Newline report))))
    (terpri)
    (with-color (:note) (write-string "(:e shows it again, with its restarts.)"))
    (terpri)))

;;; ---- The commands.  Each is a function of the DEBUGGER and the forms typed after its name, which returns :USAGE
;;; if it cannot make sense of them.

(defconstant +backtrace-lines+ 20 "The most frames :B shows without being asked for more.")

(defun debugger-backtrace (debugger &optional (count +backtrace-lines+))
  "Show the calls that led here: the innermost COUNT of the program's own, or :ALL frames."
  (if (not (or (eq count :all) (typep count '(integer 1))))
      :usage
      (let ((shown 0) (hidden 0) (left 0) (kinds (debugger/kinds debugger)))
        (format t "~&~%")
        (with-color (:title) (write-string "Backtrace, innermost call first (> is the selected frame):"))
        (terpri)
        (let next ((frames (debugger/frames debugger)) (i 0))
          (when frames
            (let ((kind (svref kinds i)))
              (cond ((and (eq kind :system) (not (eq count :all))) (incf hidden))
                    ((and (integerp count) (>= shown count)) (incf left))
                    (t (incf shown)
                       (debugger-print-frame i (car frames) (= i (debugger/current debugger)) kind))))
            (next (cdr frames) (1+ i))))
        (when (zerop shown) (format t "~&  None of the program's own.~%"))
        (with-color (:note)
          (when (plusp left) (format t "~&      ~D more: :b n shows n of them.~%" left))
          (when (plusp hidden) (format t "~&      ~D of the system's~:[~; and of the levels below~] not shown: :b :all shows every frame.~%"
                    hidden (> (debugger/level debugger) 1)))))))

(defun debugger-show-frame (debugger)
  "Show the selected frame, the expression it is at and its variables."
  (multiple-value-bind (frame kind) (debugger-frame debugger)
    (cond (frame (debugger-print-frame (debugger/current debugger) frame t kind)
                 (let ((expression (handler-case (frame-expression frame) (error () nil))))
                   (when expression
                     (fresh-line)
                     (with-color (:place) (format t "      at ~A" expression))
                     (terpri)))
                 (debugger-print-variables frame kind))
          (t (format t "~&There are no frames.~%")))))

(defun debugger-select (debugger index)
  "Select the frame INDEX and show it."
  (setf (debugger/current debugger) index (debugger/chosen? debugger) t)
  (debugger-show-frame debugger))

(defun debugger-choose-frame (debugger &optional index)
  "Select the frame INDEX, or only show the selected one."
  (cond ((null index) (debugger-show-frame debugger))
        ((not (integerp index)) :usage)
        ((< -1 index (length (debugger/frames debugger))) (debugger-select debugger index))
        (t (format t "~&There is no frame ~D; :b shows them.~%" index))))

(defun debugger-move (debugger step)
  "Select the next of the program's own frames from the selected one: outward if STEP is 1, inward if -1."
  (let ((kinds (debugger/kinds debugger)))
    (let next ((i (+ (debugger/current debugger) step)))
      (cond ((not (< -1 i (length kinds)))
             (format t "~&This is the ~:[innermost~;outermost~] frame.~%" (plusp step)))
            ((eq (svref kinds i) :system) (next (+ i step)))
            (t (debugger-select debugger i))))))

(defun debugger-up (debugger) "Go to the caller." (debugger-move debugger 1))
(defun debugger-down (debugger) "Go to the callee." (debugger-move debugger -1))

(defun debugger-print-variables (frame kind)
  "Print the variables of FRAME, one to a line, innermost scope first."
  (cond
    ((eq kind :typed) (format t "~&      No variables.~%"))
    ((and (not (eq kind :form)) (not (nth-value 1 (frame-arguments frame))))
     (format t "~&      This code does not record its variables.~%"))
    (t (call-with-frame-scope frame kind
        (lambda (environment)
          (let* ((bindings (remove-if-not (lambda (b) (member (binding/kind b) '(:variable :special :symbol-macro)))
                                          (environment-bindings environment)))
                 (width (fold-left (lambda (n b) (max n (length (string (binding/name b))))) 0 bindings)))
            (unless bindings (format t "~&      No variables.~%"))
            (dolist (b bindings)
              (fresh-line)
              (with-color (:name) (format t "      ~VA" width (string (binding/name b))))
              (write-string " = ")
              (if (binding/missing b)
                  (with-color (:note) (format t "<~A>" (binding/missing b)))
                  (debugger-value (binding/value b)))
              (when (binding/shadowed? b) (with-color (:note) (write-string " (shadowed)")))
              (terpri))))))))

(defun debugger-variables (debugger)
  "Show the selected frame's variables."
  (multiple-value-bind (frame kind) (debugger-frame debugger)
    (if frame (debugger-print-variables frame kind) (format t "~&There are no frames.~%"))))

(defun debugger-environment (debugger &optional which)
  "Inspect the selected frame's variables, or with :I those of the interpreted code nearest to it."
  (multiple-value-bind (frame kind) (debugger-frame debugger)
    (cond ((not (member which '(nil :i))) :usage)
          ((null frame) (format t "~&There are no frames.~%"))
          (which (let ((environment (interpreter-environment (nthcdr (debugger/current debugger) (debugger/frames debugger)))))
                   (if environment
                       (inspect environment)
                       (format t "~&There is no interpreted code with variables from here outward.~%"))))
          (t (call-with-frame-scope frame kind #'inspect)))))

(defun debugger-evaluate-in-frame (debugger form)
  "Evaluate FORM where the selected frame's variables are visible, and print its values."
  (multiple-value-bind (frame kind) (debugger-frame debugger)
    (if frame
        (print-values (multiple-value-list
                       (call-with-frame-scope frame kind (lambda (environment)
                                                           (let ((*runtime-error-depth* 0))
                                                             (eval-in-scope form environment))))))
        (format t "~&There are no frames.~%"))))

(defun debugger-disassemble (debugger &optional (context 8))
  "Show the selected frame's code: CONTEXT instructions each way around the call it is in, or :ALL of it."
  (multiple-value-bind (frame kind) (debugger-frame debugger)
    (cond ((not (or (eq context :all) (typep context '(integer 0)))) :usage)
          ((null frame) (format t "~&There are no frames.~%"))
          ((not (eq kind :call)) (format t "~&This frame is interpreted: it has no code of its own.~%"))
          (t (let* ((rbp (frame/rbp frame)) (pc (frame/return-address frame))
                    ;; slot 0 holds a closure only in a function whose extent is recorded
                    (function (and (code-extent (1- pc)) (< (%frame-pointer) rbp (control-stack-high))
                                   (%stack-object (- rbp 8)))))
               (format t "~&; In ~S:~%" (frame/name frame))
               (print-code (1- pc) (and (functionp function) function) :return-address pc
                                                                       :context (if (eq context :all) nil context)))))))

(defun frame-exit? (frame)
  "Whether control can be transferred to FRAME: a live frame inside the listener whose code advertises the
entry mask in slot 3.  Never infer a closure from its printed name.  To return from the listener would end
the system."
  (and *listener-frame* (not (eq (frame/name frame) 'listener)) (= (cdr *listener-frame*) (%thread-block-address))
       (let ((rbp (frame/rbp frame)))
         (and (< (%frame-pointer) rbp (car *listener-frame*))
              (zerop (logand rbp 7))
              (assoc +frame-mask-location+ (frame-locations (frame-pc frame)))
              (functionp (%stack-object (- rbp 8)))))))

(defun debugger-frame-exit (frame restart form)
  "Unwind through FRAME and return FORM's values from it, or with RESTART call its function again."
  (%debug-frame-exit (frame/rbp frame) restart (unless restart (multiple-value-list (evaluate-typed-form form)))))

(defun explain-no-exit (debugger)
  "Say that the selected frame cannot be left or called again, and which one can."
  (let ((other (position-if (lambda (frame) (frame-exit? frame)) (debugger/frames debugger)
                            :start (min (1+ (debugger/current debugger)) (length (debugger/frames debugger))))))
    (format t "~&Frame ~D cannot be returned from or called again.~@[ Frame ~D can: select it with :frame ~:*~D.~]~%"
            (debugger/current debugger)
            (and other (not (eq (svref (debugger/kinds debugger) other) :system)) other))))

(defun debugger-return (debugger form)
  "Return FORM's values from the selected frame, to its caller."
  (let ((frame (debugger-frame debugger)))
    (if (and frame (frame-exit? frame)) (debugger-frame-exit frame nil form) (explain-no-exit debugger))))

(defun debugger-retry (debugger)
  "Call the selected frame's function again with its original arguments, or evaluate its form again."
  (let ((frame (debugger-frame debugger)))
    (if (and frame (frame-exit? frame)) (debugger-frame-exit frame t nil) (explain-no-exit debugger))))

(defun debugger-error (debugger)
  "Show the condition again, with the restarts."
  (debugger-describe debugger))

(defun debugger-continue (debugger)
  "Invoke the CONTINUE restart."
  (let ((restart (debugger-continuation debugger)))
    (if restart
        (invoke-restart-interactively restart)
        (format t "~&This error has no CONTINUE restart. Take a restart by its number, or :return a value from a frame.~%"))))

(defun debugger-abort (debugger)
  "Leave this level, for the one below or for the listener."
  (let ((restart (debugger-restart debugger 'abort)))
    (if restart (invoke-restart restart) (format t "~&There is no ABORT restart outside this level.~%"))))

(defun debugger-quit (debugger)
  "Leave every level, for the listener."
  (let ((restart (find 'abort (debugger/restarts debugger) :key #'restart-name :from-end t)))
    (if restart (invoke-restart restart) (format t "~&There is no ABORT restart outside this level.~%"))))

(defun debugger-step-command (debugger &optional (how nil how?))
  "Go on under the stepper: through CONTINUE, through restart HOW, or with :RESTART from the frame's call."
  (let* ((all (debugger/frames debugger)) (kinds (debugger/kinds debugger)) (current (debugger/current debugger))
         (typed (position :typed kinds))
         ;; those outside the form typed belong to the levels below
         (frames (nthcdr current (if typed (subseq all 0 (max current typed)) all)))
         (form (if typed (first (frame-arguments (nth typed all))) -))
         (restarts (debugger/restarts debugger))
         ;; interpreted code is stepped only as a whole
         (chosen? (and (debugger/chosen? debugger)
                       (not (member (nth-value 1 (debugger-frame debugger)) '(:form :typed))))))
    (cond ((not how?) (debugger-step frames chosen? (debugger-continuation debugger)))
          ((and (integerp how) (< -1 how (length restarts))) (debugger-step frames chosen? (nth how restarts)))
          ((integerp how) (format t "~&There is no restart ~D; :e shows them.~%" how))
          ((member how '(:restart :retry)) (debugger-step-again frames chosen? form))
          (t :usage))))

(defparameter *debugger-commands*
  '(("Go on"
     ((:continue :c) "" debugger-continue "Go on: take the CONTINUE restart")
     ((:abort :a) "" debugger-abort "Leave this level: back to the one below, or to the listener")
     ((:quit :q) "" debugger-quit "Leave all levels: back to the listener")
     ((:return :r) "form" debugger-return "Return the form's values from the selected frame")
     ((:restart :retry) "" debugger-retry "Run the selected frame again, with the same arguments")
     ((:step :s) "[n | :restart]" debugger-step-command "Go on in the stepper: by CONTINUE, by restart n, or as :restart"))
    ("Look around"
     ((:error :e) "" debugger-error "Show the error and the restarts again")
     ((:backtrace :b :bt) "[n | :all]" debugger-backtrace "Show the calls that led here, n of them, or :all frames")
     ((:up :u) "" debugger-up "Select the caller, and show it")
     ((:down :d) "" debugger-down "Select the callee, and show it")
     ((:frame :f) "[n]" debugger-choose-frame "Select frame n, or show the selected one")
     ((:variables :v) "" debugger-variables "Show the selected frame's variables")
     ((:eval) "form" debugger-evaluate-in-frame "Evaluate a form with the frame's variables visible")
     ((:env :environment) "[:i]" debugger-environment "Inspect the frame's variables, or with :i the nearest interpreted code's")
     ((:dis :disassemble) "[n | :all]" debugger-disassemble "Show the frame's machine code: n instructions each way, or :all")
     ((:help :h :?) "[command]" debugger-help "Show the commands, or one of them")))
  "The debugger's commands by group: each has its names, first the one to show, its arguments, its function,
called with the DEBUGGER and the forms typed, and what it does.  Dispatch and :HELP both read this.")

(defun debugger-command (name)
  "The command called NAME, or the only one with a name that starts so.  Otherwise NIL and those that do."
  (let* ((commands (mapcan (lambda (group) (copy-list (cdr group))) *debugger-commands*))
         (exact (find-if (lambda (command) (member name (first command))) commands))
         (prefix (symbol-name name))
         (candidates (remove-if-not (lambda (command)
                                      (some (lambda (n) (eql (mismatch prefix (symbol-name n)) (length prefix))) (first command)))
                                    commands)))
    (cond (exact (values exact nil))
          ((= (length candidates) 1) (values (first candidates) nil))
          (t (values nil candidates)))))

(defun print-command (command)
  "Print one line of help for COMMAND: its names and arguments, and what it does."
  (destructuring-bind (names usage function summary) command
    (declare (ignore function))
    (fresh-line)
    (with-color (:choice) (format t "  ~30A" (format nil "~{~(~S~)~^ ~} ~A" names usage)))
    (format t " ~A~%" summary)))

(defun debugger-help (debugger &optional name)
  "Show every command, or the one called NAME."
  (declare (ignore debugger))
  (if name
      (let ((command (and (keywordp name) (debugger-command name))))
        (if command (print-command command) (format t "~&There is no command ~S.~%" name)))
      (progn
        (dolist (group *debugger-commands*)
          (format t "~&~%")
          (with-color (:title) (write-string (first group)))
          (terpri)
          (mapc #'print-command (rest group)))
        (format t "~&~%")
        (with-color (:title) (write-string "Anything else"))
        (format t "~%  a number                       Take that restart~%  a form                         Evaluate it; it may go on over several lines~%  Ctrl-C                         Drop the line being typed~%")
        (format t "~&~%A command may be shortened as long as it stays unambiguous.~%"))))

(defun debugger-run-command (debugger name arguments)
  "Carry out the command NAME with ARGUMENTS, the forms after it."
  (multiple-value-bind (command candidates) (debugger-command name)
    (cond (command
           (destructuring-bind (names usage function summary) command
             (declare (ignore summary))
             ;; a usage of one word: required unless it is in brackets
             (when (or (> (length arguments) (if (string= usage "") 0 1))
                       (and (null arguments) (string= usage "form"))
                       (eq (apply function debugger arguments) :usage))
               (format t "~&Usage: ~(~S~) ~A~%" (first names) usage))))
          (candidates (format t "~&~(~S~) could be ~{~(~S~)~^, ~}.~%" name (mapcar #'caar candidates)))
          (t (format t "~&There is no command ~(~S~); :help lists them.~%" name)))))

;;; ---- The prompt

(defvar *debugger-reading* nil
  "While the debugger reads at its prompt, a function that drops the line and prompts again, for Ctrl-C.")

(defun read-forms (text)
  "The forms in TEXT, or :MORE if the last is unfinished."
  (let ((eof (list nil)))
    (handler-case
        (let next ((start 0) (forms nil))
          (multiple-value-bind (form end) (read-from-string text nil eof :start start)
            (if (eq form eof) (nreverse forms) (next end (cons form forms)))))
      (end-of-file () :more)
      (error (e) (format t "~&That cannot be read: ~A~%" e) nil))))

(defun debugger-read (level)
  "Prompt and read the forms of one input, going on to further lines while one is unfinished.  :EOF at the end of
input."
  ;; the prompt's end is not colored: run-hyperv.ps1 and the tests know a prompt by it
  (fresh-line)
  (with-color (:prompt) (format t "debug[~D]" level))
  (write-string "> ")
  (finish-output)
  ;; the listener's READ leaves the end of its line
  (when (equal *console-line* '(#\Newline)) (setq *console-line* nil))
  (let ((*prompt-reading* t))
    ;; the lists, strings and comments begun are counted, so that READ sees only finished text
    (let next ((text "") (state :start))
      (let ((line (read-line *standard-input* nil nil)))
        (if (null line)
            :eof
            (multiple-value-bind (depth context)
                (let ((*listener-reading* state)) (listener-line-state (coerce line 'list)))
              (let* ((text (if (eq state :start) line (format nil "~A~%~A" text line)))
                     (forms (if (or (plusp depth) context) :more (read-forms text))))
                (cond ((eq forms :more)
                       (write-string "     ... ")
                       (finish-output)
                       (next text (cons depth context)))
                      (t forms)))))))))

(defun debugger-evaluate (form)
  "Evaluate FORM, typed at the prompt, print its values and keep the first in *, as the listener does."
  (let ((values (multiple-value-list (evaluate-typed-form form))))
    (setq *** ** ** * * (car values))
    (print-values values)))

(defun debugger-obey (debugger forms)
  "Carry out one input: a restart's number, a command with its arguments, or forms to evaluate."
  (let ((first (first forms)) (restarts (debugger/restarts debugger)))
    (cond ((null forms))
          ((and (integerp first) (null (rest forms)))
           (if (< -1 first (length restarts))
               (invoke-restart-interactively (nth first restarts))
               (format t "~&There is no restart ~D; :e shows them.~%" first)))
          ((keywordp first) (debugger-run-command debugger first (rest forms)))
          (t (mapc #'debugger-evaluate forms)))))

(defun run-debugger (condition)
  "The interactive debugger for CONDITION.  Returns only when its input ends and there is no ABORT restart.
It talks on *DEBUG-IO*, whatever the program has done with the standard streams: one that discards its output, as
QUICKLOAD does with :SILENT, would otherwise stop at a prompt that nobody sees (D220)."
  (let* ((*standard-input* *debug-io*) (*standard-output* *debug-io*) (*error-output* *debug-io*)
         (level (1+ *debugger-level*))
         (*debugger-level* level)
         (*debugger-hook* nil)
         (*debugger-locations* (make-hash-table))
         (*debugger-reading* nil)
         (frames (debugger-frames))
         ;; the restarts are those outside this level, innermost first: the ABORT of each level below is among them
         (debugger (make-debugger condition level (compute-restarts condition)
                                  (if *debugger* (debugger/restarts *debugger*) nil) frames (frame-kinds frames)))
         (*debugger* debugger)
         (tag (list 'debugger level)))
    ;; the innermost of the program's own
    (setf (debugger/current debugger)
          (or (position :system (debugger/kinds debugger) :test-not #'eq) 0))
    (debugger-describe debugger)
    ;; an input that comes back here by ABORT makes the catch return true, the end of the input NIL
    (let next ()
      (when (catch tag
              (restart-bind ((abort (lambda () (throw tag t))
                                    :report-function (lambda (s) (format s "Return to debugger level ~D." level))))
                (let next-input ()
                  (let ((forms (catch 'debugger-line
                                 (let ((*debugger-reading* (lambda () (throw 'debugger-line nil))))
                                   (debugger-read level)))))
                    (cond ((not (eq forms :eof)) (debugger-obey debugger forms) (next-input))
                          ((debugger-restart debugger 'abort) (terpri) (debugger-abort debugger) (next-input))
                          (t nil))))))
        (debugger-resume debugger)
        (next)))))

(import '(backtrace-names *debugger-colors*) "COMMON-LISP-USER")
