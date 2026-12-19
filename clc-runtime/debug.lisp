;;; -*- mode: lisp; -*-

(in-package "DJOS-SYSTEM")

;;;; The interactive debugger (D81; CLHS 9.1.5, INVOKE-DEBUGGER).  Where the listener binds
;;;; *DEBUGGER-INTERACTIVE*, an unhandled condition (and BREAK) enters RUN-DEBUGGER instead of being
;;;; reported and unwound.  The debugger shows the condition and the restarts, and reads commands
;;;; at a prompt "N] ", N being the nesting level:
;;;;   a number                   invokes that restart (interactively: it may ask for values)
;;;;   :b [n]                     the backtrace, or its first n frames
;;;;   :up :down :frame [n]       moves the current frame, or shows it
;;;;   :e                         the condition again
;;;;   :a                         the nearest ABORT restart that leaves this level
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
;;;; - Compiled code keeps no variable names, so the debugger shows no local variables, and it
;;;;   cannot return a value from a frame.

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

(defun backtrace-frames (rbp)
  "The frames from RBP up: a list of (rbp . return-address), innermost first."
  (let ((high (control-stack-high)) (frames '()))
    (do ((count 0 (+ count 1)))
        ((or (>= count 5000) (not (and (> rbp 0) (< rbp high) (zerop (logand rbp 7))))))
      (let ((next (%stack-word rbp)))
        (push (cons rbp (%stack-word (+ rbp 8))) frames)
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
         (named (mapcar (lambda (frame) (cons (or (code-name (cdr frame)) '??) frame)) frames))
         (start (position 'invoke-debugger named :key #'car)))
    (if start (nthcdr (1+ start) named) named)))

(defun debugger-print-frame (index frame)
  "Print INDEX and the caller name, identifying top-level forms separately."
  (if (eq (car frame) :toplevel)
      (format t "~&~3D: (a toplevel form)~%" index)
      (format t "~&~3D: ~S~%" index (car frame))))

(defun debugger-describe (condition)
  "Report CONDITION and the current thread, falling back if condition printing fails."
  (format t "~&~%debugger invoked on a ~S~@[ in thread ~S~]:~%  " (type-of condition)
          (let ((thread (current-thread-object))) (and thread (thread/name thread))))
  (handler-case (format t "~A" condition)
    (error () (format t "#<~S, whose report failed>" (type-of condition))))
  (terpri))

(defun debugger-restarts (condition)
  "Print the numbered restarts applicable to CONDITION and return them in display order.  Only the
outermost ABORT (the listener's) is offered: the other aborts are the debugger levels' and libraries'
own, and each leads to the same prompt or deeper."
  (let* ((all (compute-restarts condition))
         (last-abort (find 'abort all :key #'restart-name :from-end t))
         (restarts (remove-if (lambda (r) (and (eq (restart-name r) 'abort) (not (eq r last-abort)))) all)))
    (format t "~&~%restarts (invoke with the number):~%")
    (do ((tail restarts (cdr tail)) (i 0 (+ i 1))) ((endp tail))
      (let ((r (car tail)))
        (format t "~&~3D: [~A] " i (restart-name r))
        (handler-case (print-restart r *standard-output*)
          (error () (write-string "(its report failed)")))
        (terpri)))
    restarts))

(defun debugger-help ()
  "Print the commands accepted at the interactive debugger prompt."
  (format t "~&  a number     invoke that restart~%  :b [n]       backtrace~%  :up :down    move the current frame~%  :frame [n]   show or select a frame~%  :e           the condition~%  :a           abort this level~%  :help        this text~%  a form       evaluate it~%"))

(defun run-debugger (condition)
  "The interactive debugger for CONDITION.  Returns only when its input ends."
  (let* ((level (1+ *debugger-level*))
         (*debugger-level* level)
         (*debugger-hook* nil)
         (frames (debugger-frames))
         (current 0)
         (tag (list 'debugger level))
         (eof (list nil)))
    (debugger-describe condition)
    (do () (nil)
      (catch tag
        (restart-bind ((abort (lambda () (throw tag nil))
                              :report-function (lambda (s) (format s "Return to debugger level ~D." level))))
          (let ((restarts (debugger-restarts condition)) (first t))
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
                     (let ((argument (ignore-errors (read-from-string line nil nil :start end))))
                       (case form
                         ((:b :backtrace)
                          (do ((tail frames (cdr tail)) (i 0 (+ i 1)))
                              ((or (endp tail) (and (integerp argument) (>= i argument))))
                            (debugger-print-frame i (car tail))))
                         ((:up :u) (if (< (1+ current) (length frames))
                                       (debugger-print-frame (incf current) (nth current frames))
                                       (format t "~&The outermost frame.~%")))
                         ((:down :d) (if (plusp current)
                                         (debugger-print-frame (decf current) (nth current frames))
                                         (format t "~&The innermost frame.~%")))
                         ((:frame :f)
                          (when (and (integerp argument) (< -1 argument (length frames)))
                            (setq current argument))
                          (if frames
                              (debugger-print-frame current (nth current frames))
                              (format t "~&No frames.~%")))
                         ((:e :error) (debugger-describe condition))
                         ((:a :abort)
                          (let ((outer (find 'abort (compute-restarts condition) :key #'restart-name :from-end t)))
                            (if outer (invoke-restart outer) (format t "~&No ABORT restart leaves this level.~%"))))
                         ((:r :v)
                          (format t "~&Compiled code keeps no variable names: no local variables, no return from a frame.~%"))
                         ((:help :h :?) (debugger-help))
                         (t (format t "~&Unknown command ~S; :help lists them.~%" form)))))
                    (t (let ((values (multiple-value-list (eval form))))
                         (if values
                             (dolist (v values) (fresh-line) (prin1 v))
                             (progn (fresh-line) (write-string ";; No values")))))))))))))))

(import '(backtrace-names) "COMMON-LISP-USER")
