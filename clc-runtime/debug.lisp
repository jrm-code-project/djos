;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;;; The interactive debugger (D81; CLHS 9.1.5, INVOKE-DEBUGGER).  Where the listener binds
;;;; *DEBUGGER-INTERACTIVE*, an unhandled condition (and BREAK) enters RUN-DEBUGGER instead of being
;;;; reported and unwound.  The debugger shows the condition and the restarts, and reads commands
;;;; at a prompt "N] ", N being the nesting level:
;;;;   a number                   invokes that restart (interactively: it may ask for values)
;;;;   :b [n]                     the backtrace, or its first n frames
;;;;   :up :down :frame [n]       moves the current frame, or shows it
;;;;   :v                         arguments and locals of the current frame
;;;;   :env [:i]                  inspects the current frame's variables, or the environment of the
;;;;                              interpreted code nearest to it
;;;;   :dis [n | :all]            the current frame's code around its call: n instructions each way
;;;;   :restart                   re-enter the current frame with its original arguments
;;;;   :return form               return the form's values to the current frame's caller
;;;;   :e                         the condition again
;;;;   :a                         the innermost ABORT restart outside this level: back to the level
;;;;                              below, or from level 1 to the listener
;;;;   :help                      the commands
;;;;   anything else              a form, evaluated and its values printed; an error in it
;;;;                              enters a nested level
;;;; End of input leaves the debugger, which then reports the condition as before.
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

(defvar *code-names* nil
  "A simple vector of (entry . name) for every global function, by entry address, made when a
backtrace needs it.")

(defvar *code-names-units* -1
  "The number of linked units when *CODE-NAMES* was made: a unit linked since (a FASL loaded, a
file compiled) makes it again, or the new unit's functions would be named after older ones.")

(defun linked-unit-count ()
  "Read the unit count used to invalidate cached code names, or zero before linking."
  (let ((table (%static-ref #.(djos-constants:static-root :unit-table))))
    (if (and (integerp table) (plusp table)) (%stack-word table) 0)))

(defun %stack-word (address)
  "Read a raw 64-bit word at ADDRESS from its two little-endian halves."
  (logior (%mem-ref32 address) (ash (%mem-ref32 (+ address 4)) 32)))

(defun %function-entry (function)
  "Read the raw entry address of a closure, retrying if a collection moved it."
  ;; the raw entry of a closure (its element 0, [closure+5]); read again if a collection moved it
  (do () (nil)
    (let* ((count (gc-count))
           (entry (%stack-word (+ (%address function) 5))))
      (when (= count (gc-count)) (return entry)))))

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
        (dotimes (i (%stack-word table))
          (let ((code (%stack-word (+ table 32 (* 32 i))))
                (size (%stack-word (+ table 40 (* 32 i)))))
            (push (cons code :toplevel) entries)
            (push (cons (+ code size) nil) entries)))))
    ;; the marks were pushed last, so they come first: REMOVE-DUPLICATES keeps the later entry,
    ;; and at one address a function's name wins over a unit's mark
    (setq *code-names-units* (linked-unit-count))
    (setq *code-names* (coerce (sort (remove-duplicates entries :key #'car) #'< :key #'car) 'vector))))

(defun code-name (address)
  "The name of the global function whose code holds ADDRESS (the nearest entry at or below it),
:TOPLEVEL in a unit's code before its first global function, or NIL."
  (let* ((names (if (and *code-names* (eql *code-names-units* (linked-unit-count)))
                    *code-names*
                    (code-names)))
         (low 0) (high (length names)))
    ;; the last entry <= ADDRESS
    (do () ((>= low high))
      (let ((mid (floor (+ low high) 2)))
        (if (<= (car (svref names mid)) address) (setq low (1+ mid)) (setq high mid))))
    (and (plusp low) (cdr (svref names (1- low))))))

(defvar *interrupted-frame* nil
  "In an interrupt function, the frame address of the kernel's :INTERRUPT-TRAMPOLINE that called it.")

(defconstant +interrupt-frame-rip+ 96 "The interrupted RIP's offset from *INTERRUPTED-FRAME*.")
(defconstant +interrupt-frame-flags+ 88 "The interrupted RFLAGS' offset from *INTERRUPTED-FRAME*.")
(defconstant +interrupt-frame-end+ 104 "The interrupted RSP's offset from *INTERRUPTED-FRAME*.")

(defun interrupted-address ()
  "The address to show for the code *INTERRUPTED-FRAME* interrupted, as a return address: readers look one
byte before it.  An assembly routine has no frame and no name, so for one it is the return address into the
compiled function that called it, the innermost such address on the stack above that function's frame."
  (let* ((rip (%stack-word (+ *interrupted-frame* +interrupt-frame-rip+)))
         (start (+ *interrupted-frame* +interrupt-frame-end+))
         (end (min (%stack-word *interrupted-frame*) (+ start 512) (control-stack-high))))
    (if (code-extent rip)
        (1+ rip)
        (let next ((address start))
          (cond ((>= address end) (1+ rip))
                ((code-extent (1- (%stack-word address))) (%stack-word address))
                (t (next (+ address 8))))))))

(defun backtrace-frames (rbp)
  "The frames from RBP up: a list of (rbp . return-address), innermost first."
  (let ((high (control-stack-high)) (frames '())
        ;; a call the stepper lets run returns by way of a kernel routine (D196)
        (stepped (%mem-ref-word (+ (%thread-block-address) #.(djos-constants:thread-offset :step-return))))
        (trampoline (%mem-ref-word (+ (%thread-block-address) #.(djos-constants:thread-offset :step-trampoline)))))
    (do ((count 0 (+ count 1)))
        ((or (>= count 5000) (not (and (> rbp 0) (< rbp high) (zerop (logand rbp 7))))))
      (let ((next (%stack-word rbp))
            (return-address (if (eql rbp *interrupted-frame*)
                                (interrupted-address)
                                (%stack-word (+ rbp 8)))))
        (push (cons rbp (if (and (= return-address trampoline) (plusp stepped)) stepped return-address)) frames)
        (unless (and (> next rbp) (< next high)) (return))
        (setq rbp next)))
    (nreverse frames)))

(defun backtrace-names (&optional (rbp (%frame-pointer)))
  "The names of the functions on the stack, innermost first: each frame's caller, from its return
address."
  (mapcar (lambda (frame) (or (code-name (cdr frame)) '??)) (backtrace-frames rbp)))

(defun debugger-frames ()
  "Pair frame addresses with caller names, omitting debugger frames when identifiable."
  ;; the stack below the debugger: everything after INVOKE-DEBUGGER's caller
  (let* ((frames (backtrace-frames (%frame-pointer)))
         (named (mapcar (lambda (frame)
                          (list* (or (code-name (cdr frame)) '??) (%stack-word (car frame)) (cdr frame)))
                        frames))
         (start (position 'invoke-debugger named :key #'car)))
    (if start (nthcdr (1+ start) named) named)))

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

(defun %frame-variable-word (rbp location)
  "Read only a live CLC slot or capture described by LOCATION for the suspended RBP: the value, or
the cons holding it if LOCATION is odd."
  (let ((index (ash location -3)))
    (if (logbitp 2 location)
        (%lap ((:rax (%stack-object (- rbp 8))) (:rcx index :raw)) (:rax)
          (mov :rax (@ (+ :rax (* :rcx 8) 5))))
        (%stack-object (- rbp (* 8 (1+ index)))))))

(defun %frame-local (rbp location)
  "The value of the variable at LOCATION, with %FRAME-WORD's requirements."
  (let ((word (%frame-variable-word rbp location)))
    (if (oddp location) (car word) word)))

(defvar *debugger-locations* nil "PC to live bindings for one invocation of the debugger.")

(defun debugger-print-bindings (frame &optional call?)
  "Print arguments as a call in a trace, or as named bindings for :V.
Use the last byte of the call, not the next instruction which may be outside
the lexical scope. Arguments are pushed left to right above the caller's RBP."
  (let* ((rbp (second frame)) (pc (1- (cddr frame)))
         (records (or (gethash pc *debugger-locations*)
                      (setf (gethash pc *debugger-locations*) (frame-locations pc))))
         (count (and records (< (%frame-pointer) rbp (control-stack-high))
                     (%stack-object (- rbp 16))))
         (arguments nil) (locals nil))
    (when call?
      (write-char #\()
      (let ((*print-case* :downcase)) (prin1 (car frame))))
    (unless (and (typep count 'fixnum) (<= 0 count)
                 (<= (+ rbp 16 (* 8 count)) (control-stack-high)))
      (if call? (write-line " ...)") (write-line "     Bindings unavailable."))
      (return-from debugger-print-bindings nil))
    (unless call? (write-string "     Arguments:"))
    (dotimes (i count)
      (let ((name (cdr (assoc (+ 1 (* 8 i)) records)))
            (value (%stack-object (+ rbp 8 (* 8 (- count i))))))
        (when name (push (cons name value) arguments))
        (write-char #\Space)
        (when (and name (not call?)) (format t "~A=" name))
        (debugger-value value)))
    (cond (call? (write-char #\)))
          ((zerop count) (write-string " (none)")))
    (unless call? (format t "~%     Locals:"))
    (dolist (record records)
      (let ((location (car record)) (name (cdr record)))
        (when (<= 2 (logand location 7) 5)
          (let ((argument (assoc name arguments :test #'string=))
                (value (%frame-local rbp location)))
            ;; Suppress an unchanged parameter's duplicate slot, not a reassignment.
            (when argument (setq arguments (remove argument arguments :count 1)))
            (unless (and argument (eq value (cdr argument)))
              (when (and call? (not locals)) (format t "~%     Locals:"))
              (setq locals t)
              (format t " ~A=" name)
              (debugger-value value))))))
    (unless (or call? locals) (write-string " (none)"))
    (terpri)))

(defun debugger-print-frame (index frame &optional (selected t))
  "Mark the selected call and show only meaningful bindings below each call."
  (format t "~&~A~2D: " (if selected ">" " ") index)
  (handler-case
      (if (eq (car frame) :toplevel)
          (format t "(a toplevel form)~%")
          (debugger-print-bindings frame t))
    (error () (format t "~&     Bindings unavailable.~%"))))

(defun debugger-describe (condition)
  "Report CONDITION and the current thread, falling back if condition printing fails."
  (format t "~&~%-- Debugger ~D -- ~S~@[  |  Thread: ~S~]~%~%  " *debugger-level* (type-of condition)
          (let ((thread (current-thread-object))) (and thread (thread/name thread))))
  (handler-case (let ((*print-pretty* t)) (format t "~A" condition))
    (error () (format t "#<~S, whose report failed>" (type-of condition))))
  (terpri))

(defun debugger-print-restarts (restarts)
  "Print RESTARTS, innermost first, with the numbers that invoke them."
  (let ((width (fold-left (lambda (n r) (max n (length (symbol-name (restart-name r))))) 0 restarts)))
    (format t "~&~%Restarts  (type a number)~%")
    (do ((tail restarts (cdr tail)) (i 0 (+ i 1))) ((endp tail))
      (let ((r (car tail)))
        (format t "~&~3D: [~A]" i (restart-name r))
        (when (restart/report-function r)
          (write-string (make-string (- (1+ width) (length (symbol-name (restart-name r))))
                                     :initial-element #\Space))
          (handler-case (print-restart r *standard-output*)
            (error () (write-string "(its report failed)"))))
        (terpri)))
    (format t "~%  :b Backtrace    :e Condition    :a Abort    :help Commands~%~%")))

(defun debugger-help ()
  "Print the commands accepted at the interactive debugger prompt."
  (format t "~&~%Recovery~%  number       Invoke a listed restart~%  :a           Abort this level: return to the one below, or to the listener~%  :e           Show the condition again~%")
  (format t "~%Stack~%  :b [n]       Show all frames or the first n~%  :frame [n]   Show or select a frame~%  :up / :down  Move toward the caller / callee~%  :v           Show arguments and locals~%  :env [:i]    Inspect the frame's variables, or the interpreted code's~%  :dis [n]     Disassemble n instructions around the call, or :all~%")
  (format t "  :restart     Retry this frame with its original arguments~%  :return form Return the form's values from this frame~%")
  (format t "~%Stepping~%  :step        Continue under the single stepper~%  :step n      Invoke a listed restart, then step~%  :step :restart  Call this frame's function, or evaluate an interpreted form, again under the stepper~%")
  (format t "~%Evaluation~%  form         Evaluate a Lisp form~%  :help        Show these commands~%~%"))

(defun debugger-disassemble (frame context)
  "Print FRAME's code, marking the call it is in: CONTEXT instructions each way, or all if NIL."
  (let* ((rbp (second frame)) (pc (cddr frame))
         ;; slot 0 holds a closure only in a function whose extent is recorded
         (function (and (code-extent (1- pc)) (< (%frame-pointer) rbp (control-stack-high))
                        (%stack-object (- rbp 8)))))
    (format t "~&; In ~S:~%" (car frame))
    (print-code (1- pc) (and (functionp function) function) :return-address pc :context context)))

(defun frame-exit? (frame)
  "Whether control can be transferred to FRAME: a live frame inside the listener whose code advertises the
entry mask in slot 3.  Never infer a closure from its printed name."
  (let ((rbp (second frame)))
    (and frame *listener-frame* (= (cdr *listener-frame*) (%thread-block-address))
         (< (%frame-pointer) rbp (car *listener-frame*))
         (zerop (logand rbp 7))
         (assoc +frame-mask-location+ (frame-locations (1- (cddr frame))))
         (functionp (%stack-object (- rbp 8))))))

(defun debugger-frame-exit (frame restart form)
  "Unwind through FRAME and return FORM's values from it, or with RESTART call its function again."
  (if (frame-exit? frame)
      (%debug-frame-exit (second frame) restart (unless restart (multiple-value-list (evaluate-typed-form form))))
      (write-line "Select a live compiled frame inside the listener with :frame n.")))

(defun run-debugger (condition)
  "The interactive debugger for CONDITION.  Returns only when its input ends."
  (let* ((level (1+ *debugger-level*))
         (*debugger-level* level)
         (*debugger-hook* nil)
         (*debugger-locations* (make-hash-table))
         ;; those outside this level, innermost first: the ABORT of each level below is among them
         (restarts (compute-restarts condition))
         (frames (debugger-frames))
         (current 0)
         (tag (list 'debugger level))
         (eof (list nil)))
    (do () (nil)
      (debugger-describe condition)
      (catch tag
        (restart-bind ((abort (lambda () (throw tag nil))
                              :report-function (lambda (s) (format s "Return to debugger level ~D." level))))
          (debugger-print-restarts restarts)
          (let ((first t))
            (do () (nil)
              (format t "~&~D] " level)
              (finish-output)
              (let ((line (read-line *standard-input* nil eof)))
                ;; the rest of the line that raised the error is still pending: its end is no input
                (when (and first (stringp line) (zerop (length (string-trim '(#\Space #\Tab #\Return) line))))
                  (setq line (read-line *standard-input* nil eof)))
                (setq first nil)
                (when (eq line eof) (return-from run-debugger nil))
                (multiple-value-bind (form end)
                    (handler-case (read-from-string line nil eof)
                      (end-of-file () (values eof 0)))
                  (cond
                    ((eq form eof))
                    ((and (integerp form) (< -1 form (length restarts)))
                     (invoke-restart-interactively (nth form restarts)))
                    ((integerp form) (format t "~&No restart ~D.~%" form))
                    ((keywordp form)
                     (let ((argument (handler-case (read-from-string line nil eof :start end)
                                       (error () eof))))
                       (case form
                         ((:b :backtrace)
                          (format t "~&~%Backtrace  (> selected frame)~%")
                          (do ((tail frames (cdr tail)) (i 0 (+ i 1)))
                              ((or (endp tail) (and (integerp argument) (>= i argument))))
                            (debugger-print-frame i (car tail) (= i current))))
                         ((:up :u) (if (< (1+ current) (length frames))
                                       (debugger-print-frame (incf current) (nth current frames))
                                       (format t "~&The outermost frame.~%")))
                         ((:down :d) (if (plusp current)
                                         (debugger-print-frame (decf current) (nth current frames))
                                         (format t "~&The innermost frame.~%")))
                         ((:frame :f)
                          (cond ((null frames) (write-line "No frames."))
                                ((eq argument eof) (debugger-print-frame current (nth current frames)))
                                ((and (integerp argument) (< -1 argument (length frames)))
                                 (setq current argument)
                                 (debugger-print-frame current (nth current frames)))
                                (t (format t "~&Choose a frame from 0 to ~D.~%" (1- (length frames))))))
                         ((:e :error) (debugger-describe condition))
                         ((:a :abort)
                          (let ((outer (find 'abort restarts :key #'restart-name)))
                            (if outer (invoke-restart outer) (format t "~&No ABORT restart leaves this level.~%"))))
                         ((:v) (when frames (debugger-print-bindings (nth current frames))))
                         ((:env :environment)
                          (cond ((null frames) (write-line "No frames."))
                                ((eq argument eof) (inspect-frame-environment (nth current frames)))
                                ((eq argument :i)
                                 (let ((env (interpreter-environment (nthcdr current frames))))
                                   (if env (inspect env) (write-line "No interpreted code with bindings here."))))
                                (t (write-line "Usage: :env or :env :i"))))
                         ((:dis :disassemble)
                          (cond ((null frames) (write-line "No frames."))
                                ((eq argument eof) (debugger-disassemble (nth current frames) 8))
                                ((typep argument '(integer 0)) (debugger-disassemble (nth current frames) argument))
                                ((eq argument :all) (debugger-disassemble (nth current frames) nil))
                                (t (write-line "Usage: :dis, :dis n or :dis :all"))))
                         ((:restart :restart-frame)
                          (debugger-frame-exit (nth current frames) t nil))
                         ((:step)
                          (cond ((eq argument eof)
                                 (debugger-step (nthcdr current frames) (plusp current)
                                                (find 'continue restarts :key #'restart-name)))
                                ((and (integerp argument) (< -1 argument (length restarts)))
                                 (debugger-step (nthcdr current frames) (plusp current) (nth argument restarts)))
                                ((member argument '(:restart :restart-frame))
                                 (debugger-step-again (nthcdr current frames) (plusp current)))
                                (t (write-line "Usage: :step, :step n for a restart, or :step :restart"))))
                         ((:r :return :return-from-frame)
                          (if (eq argument eof)
                              (write-line "Usage: :return form")
                              (debugger-frame-exit (nth current frames) nil argument)))
                         ((:help :h :?) (debugger-help))
                         (t (format t "~&Unknown command ~S; :help lists them.~%" form)))))
                    (t (let ((values (multiple-value-list (evaluate-typed-form form))))
                         (if values
                             (dolist (v values) (fresh-line) (prin1 v))
                             (progn (fresh-line) (write-string ";; No values")))))))))))))))

(import '(backtrace-names) "COMMON-LISP-USER")
