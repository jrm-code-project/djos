;;; -*- mode: lisp; -*-
;;; The environment (CLHS 25), package and hash-table iteration support, bit arrays (CLHS 15.2),
;;; and the remaining standard variables and constants.  Split from this file, in this order:
;;;   kernel-interface  the kernel lock, the kernel's state block, words of memory, interrupt counters
;;;   time              universal and internal time, SLEEP and TIME
;;;   address-spaces    ring 3's page tables, and copying to and from its memory
;;;   text-console      the text grid on the framebuffer
;;;   frame-pool        physical page frames and their reference counts
;;;   thread-areas      memory for threads, and making their blocks
;;;   room              ROOM

(in-package "DJOS-SYSTEM")

;;; ---- limits

(defconstant call-arguments-limit 65536
  "Advertised exclusive bound on the number of arguments in a function call.")   ; APPLY verified with 300,000 arguments
(defconstant lambda-parameters-limit 4096
  "Advertised exclusive bound on the number of parameters in a lambda list.")
(defconstant multiple-values-limit 256
  "Advertised exclusive bound on the number of values a form can return.")

;;; ---- REPL variables (CLHS 25.1.1)

(defvar * nil "Primary value of the most recent REPL evaluation.")
(defvar ** nil "Primary value of the second most recent REPL evaluation.")
(defvar *** nil "Primary value of the third most recent REPL evaluation.")
(defvar + nil "Most recent form evaluated by the REPL.")
(defvar ++ nil "Second most recent form evaluated by the REPL.")
(defvar +++ nil "Third most recent form evaluated by the REPL.")
(defvar - nil "Form currently being evaluated by the REPL.")
(defvar / nil "List of all values from the most recent REPL evaluation.")
(defvar // nil "List of all values from the second most recent REPL evaluation.")
(defvar /// nil "List of all values from the third most recent REPL evaluation.")

;;; ---- packages

(defun symbols-of-packages (packages kinds)
  "Collect (symbol . status) pairs of the requested KINDS in PACKAGES order."
  (mapcan (lambda (designator) (package-symbols (find-package-or-lose designator) kinds)) packages))

(defun package-iterator-entries (package-list symbol-types)
  "Snapshot matching symbols as (symbol status package) triples for package iteration."
  (mapcan (lambda (designator)
            (let ((package (find-package-or-lose designator)))
              (mapcar (lambda (entry)
                        (destructuring-bind (symbol . status) entry (list symbol status package)))
                      (package-symbols package symbol-types))))
          (if (listp package-list) package-list (list package-list))))

(defun hash-table-iterator-entries (table)
  "Snapshot TABLE as (key value) pairs in MAPHASH order."
  (let ((result '()))
    (maphash (lambda (k v) (push (list k v) result)) table)
    (nreverse result)))

(defun iterator-next (cell)
  "Pop an entry from the list in CELL's car and return T followed by its fields, or NIL at end."
  (if (car cell)
      (let ((entry (pop (car cell))))
        (values-list (cons t entry)))
      nil))

(defun apply-package-options (name options)
  "Validate DEFPACKAGE options, create or update the named package and return it."
  (let ((nicknames '()) (use '("COMMON-LISP")) (use-given nil) (shadow '()) (shadowing-imports '())
        (imports '()) (exports '()) (interns '()))
    (dolist (option options)
      (let ((arguments (cdr option)))
        (case (car option)
          (:nicknames (setq nicknames (append nicknames (mapcar #'string arguments))))
          (:use (setq use (if use-given (append use arguments) arguments) use-given t))
          (:shadow (setq shadow (append shadow (mapcar #'string arguments))))
          (:shadowing-import-from (push (cons (string (car arguments)) (mapcar #'string (cdr arguments))) shadowing-imports))
          (:import-from (push (cons (string (car arguments)) (mapcar #'string (cdr arguments))) imports))
          (:export (setq exports (append exports (mapcar #'string arguments))))
          (:intern (setq interns (append interns (mapcar #'string arguments))))
          ((:documentation :size)
           (when (> (count (car option) options :key #'car) 1)
             (error 'simple-program-error :format-control "DEFPACKAGE option ~S appears twice." :format-arguments (list (car option)))))
          (t (error 'simple-program-error :format-control "Unknown DEFPACKAGE option ~S." :format-arguments (list option))))))
    ;; a name may appear in only one of :SHADOW, :SHADOWING-IMPORT-FROM, :IMPORT-FROM and :INTERN,
    ;; and not in both :INTERN and :EXPORT (CLHS DEFPACKAGE)
    (flet ((check-disjoint (a b)
             (let ((common (intersection a b :test #'string=)))
               (when common
                 (error 'simple-program-error :format-control "DEFPACKAGE: ~S given in conflicting options."
                                              :format-arguments (list common))))))
      (let ((groups (list shadow (mapcan (lambda (e) (copy-list (cdr e))) shadowing-imports)
                          (mapcan (lambda (e) (copy-list (cdr e))) imports) interns)))
        (mapl (lambda (tail) (dolist (b (cdr tail)) (check-disjoint (car tail) b))) groups))
      (check-disjoint interns exports))
    (let ((p (or (find-package name) (make-package name :use '())))
          (documentation (second (assoc :documentation options))))
      (when (and documentation (fboundp 'note-documentation)) (note-documentation p t documentation))
      (dolist (n nicknames)
        (let ((other (find-package n)))
          ;; a name another package has is a correctable package error (CONTINUE drops it)
          (cond ((and other (not (eq other p)))
                 (cerror "Do not add the nickname." 'simple-package-error :package other
                         :format-control "~A already names the package ~A." :format-arguments (list n (package-name other))))
                ((not (member n (package-nicknames p) :test #'string=))
                 (setf (%object-ref p 2) (cons n (%object-ref p 2)))))))
      (shadow shadow p)
      (flet ((source-symbol (s from)
               ;; a missing symbol is a correctable package error (CONTINUE skips it)
               (multiple-value-bind (symbol status) (find-symbol s from)
                 (if status
                     (values symbol t)
                     (progn (cerror "Skip the symbol." 'simple-package-error :package (find-package from)
                                    :format-control "No symbol ~A in ~A." :format-arguments (list s from))
                            (values nil nil))))))
        (dolist (entry shadowing-imports)
          (dolist (s (cdr entry))
            (multiple-value-bind (symbol found) (source-symbol s (car entry))
              (when found (shadowing-import (list symbol) p)))))
        (use-package use p)
        (dolist (entry imports)
          (dolist (s (cdr entry))
            (multiple-value-bind (symbol found) (source-symbol s (car entry))
              (when found (import (list symbol) p))))))
      (dolist (s interns) (intern s p))
      (export (mapcar (lambda (s) (intern s p)) exports) p)
      p)))

;;; ---- places

(defun setf-function-fallback (symbol)
  "Return a writer for an encoded SETF function name if its expander is available at run time,
otherwise NIL."
  ;; code compiled before a DEFSETF or DEFINE-SETF-EXPANDER that was not at top level calls the
  ;; function |(SETF name)|; once the expander exists at run time, the call stores through it
  (let ((n (and (symbolp symbol) (symbol-name symbol))))
    (when (and n (> (length n) 7) (string= "(SETF " n :end2 6) (char= (char n (- (length n) 1)) #\))
               (eq (symbol-package symbol) (find-package "DJOS-SYSTEM")))
      (let* ((inner (subseq n 6 (- (length n) 1)))
             (colons (search "::" inner))
             (name (if colons
                       (and (find-package (subseq inner 0 colons))
                            (find-symbol (subseq inner (+ colons 2)) (subseq inner 0 colons)))
                       (or (find-symbol inner "COMMON-LISP") (find-symbol inner "DJOS-SYSTEM")))))
        (when (and name (or (gethash name *setf-expanders*) (gethash name *setf-expansion-functions*)))
          (lambda (new &rest arguments)
            ;; the arguments as variables: an expander may take them as places
            (let ((variables (mapcar (lambda (a) (declare (ignore a)) (gensym "ARG")) arguments)))
              (eval `(let ,(mapcar (lambda (v a) (list v (list 'quote a))) variables arguments)
                       (setf (,name ,@variables) ',new))))))))))

(defun get-setf-expansion (place &optional environment)
  "Return the temporaries, value forms, store variables, storing form and accessing form for PLACE
in ENVIRONMENT."
  (setf-expansion place environment))

;; COMPILER-MACRO-FUNCTION: symbols.lisp

;;; ---- bit arrays

(defun bit-array-op (operation array1 array2 result)
  "Apply OPERATION in row-major order, using zero for absent ARRAY2.  Return the destination array:
a fresh one for NIL, ARRAY1 for T, otherwise RESULT."
  (let ((result (cond ((null result) (make-array (array-dimensions array1) :element-type 'bit))
                      ((eq result t) array1)
                      (t result))))
    (dotimes (i (array-total-size array1) result)
      (setf (row-major-aref result i)
            (logand 1 (funcall operation (row-major-aref array1 i) (if array2 (row-major-aref array2 i) 0)))))))

(defun bit-and (a b &optional result)
  "Set a bit only where both A and B have ones.  RESULT selects a new array (NIL), A (T) or
the supplied destination array."
  (bit-array-op #'logand a b result))
(defun bit-ior (a b &optional result)
  "Set a bit wherever either A or B has a one, including where both do.  Return a fresh array
unless RESULT specifies A (T) or another destination."
  (bit-array-op #'logior a b result))
(defun bit-xor (a b &optional result)
  "Return a bit array marking positions where A and B differ.  RESULT defaults to a fresh
array; T stores the differences in A."
  (bit-array-op #'logxor a b result))
(defun bit-eqv (a b &optional result)
  "Return a bit array marking positions where A and B agree.  RESULT defaults to a fresh array;
T stores the matches in A."
  (bit-array-op #'logeqv a b result))
(defun bit-nand (a b &optional result)
  "Return zeros only where both A and B have ones.  Store the bits in a new array for NIL,
in A for T or in the given RESULT array."
  (bit-array-op #'lognand a b result))
(defun bit-nor (a b &optional result)
  "Return ones only where both A and B have zeros.  Store the bits in a new array for NIL,
in A for T or in the given RESULT array."
  (bit-array-op #'lognor a b result))
(defun bit-andc1 (a b &optional result)
  "Keep only the bits of B that are clear in A.  Return a fresh array by default, A for T
or the supplied RESULT array."
  (bit-array-op #'logandc1 a b result))
(defun bit-andc2 (a b &optional result)
  "Keep only the bits of A that are clear in B.  Return a fresh array by default, A for T
or the supplied RESULT array."
  (bit-array-op #'logandc2 a b result))
(defun bit-orc1 (a b &optional result)
  "Combine the complement of A with B by inclusive OR.  RESULT selects a fresh array (NIL),
A (T) or an explicit destination."
  (bit-array-op #'logorc1 a b result))
(defun bit-orc2 (a b &optional result)
  "Combine A with the complement of B by inclusive OR.  RESULT selects a fresh array (NIL),
A (T) or an explicit destination."
  (bit-array-op #'logorc2 a b result))
(defun bit-not (a &optional result)
  "Invert each bit of A into a fresh array or the supplied RESULT array.  T inverts A in place."
  (bit-array-op (lambda (x y) (declare (ignore y)) (lognot x)) a nil result))

;;; ---- the implementation and the machine

(defun lisp-implementation-type ()
  "Return the name of this Common Lisp implementation."
  "DJOS CLC")
(defun lisp-implementation-version ()
  "The ASDF cache key must distinguish code embedding different thread offsets."
  "0.2")
(defun machine-type ()
  "Return the target processor architecture name."
  "X86-64")
(defun machine-version ()
  "Return NIL because the processor version is not reported."
  nil)
(defun machine-instance ()
  "Return the fixed DJOS machine name rather than querying a network hostname."
  "djos")
(defun software-type ()
  "Return the name of the operating system hosting this Lisp."
  "DJOS")
(defun software-version ()
  "Return the DJOS operating system version string."
  "0.1")
(defun short-site-name ()
  "Return NIL since no short site name is configured."
  nil)
(defun long-site-name ()
  "Return NIL since no full site name is configured."
  nil)

(defvar *modules* '() "String names registered by PROVIDE and consulted by REQUIRE.")
(defun provide (module-name)
  "Register MODULE-NAME as a string in *MODULES* unless already present and return T."
  (pushnew (string module-name) *modules* :test #'string=)
  t)
(defun require (module-name &optional pathnames)
  "Unless MODULE-NAME has been provided, load the given pathname or list of pathnames in order,
signaling an error if none was supplied.  Return NIL."
  (let ((name (string module-name)))
    (unless (member name *modules* :test #'string=)
      (if pathnames
          (dolist (p (if (listp pathnames) pathnames (list pathnames))) (load p))
          (error "Don't know how to REQUIRE ~A." name)))
    nil))

;;; ---- debugging tools

(defun apropos-list (string &optional package)
  "Return distinct symbols whose names contain STRING ignoring case, sorted by name.  Search
symbols accessible in PACKAGE or all packages if omitted."
  (let ((string (string string)) (result '()))
    (flet ((consider (s) (when (search string (symbol-name s) :test #'char-equal) (pushnew s result))))
      (if package
          (do-symbols (s package) (consider s))
          (do-all-symbols (s) (consider s))))
    (sort result #'string< :key #'symbol-name)))

(defun apropos (string &optional package)
  "Print the symbols found by APROPOS-LIST with their function, macro and variable binding status."
  (dolist (s (apropos-list string package))
    (prin1 s)
    (when (fboundp s) (write-string (if (macro-function s) " (macro)" " (fbound)")))
    (when (boundp s) (write-string " (bound)"))
    (terpri))
  (values))

(defun ed (&optional x)
  "Report that there is no editor and return NIL."
  (declare (ignore x)) (format t "~&There is no editor.~%") nil)
;;; DRIBBLE taps the console stream itself, so the listener, the debugger and traces are recorded,
;;; whichever variable they reach it through.  Typed characters are echoed below the stream (they can
;;; still be edited), so they are recorded as they are read.

(defvar *dribble* nil
  "NIL, or (file-stream output-function input-function): the open transcript and the console's own functions (boot state).")
(defvar *dribble-busy* nil
  "True while the transcript is written, whose volume may print to the console.")

(defun dribble-end ()
  "Give the console its own functions back and return the transcript's stream, or NIL if there was none."
  (when *dribble*
    (destructuring-bind (transcript output input) *dribble*
      (setf (stream/out *console*) output (stream/in *console*) input *dribble* nil)
      transcript)))

(defun dribble-record (character typed?)
  "Add CHARACTER to the transcript, which is stored at the end of each line TYPED?, so a machine switched
off loses little of it.  A failure ends the transcript with a message: the console must go on."
  (when (and *dribble* (not *dribble-busy*))
    (let ((*dribble-busy* t) (transcript (first *dribble*)))
      (handler-case (progn (stream-write-char transcript character)
                           (when (and typed? (eql character #\Newline)) (finish-output transcript)))
        (error (e) (dribble-end) (format *console* "~&DRIBBLE stopped: ~A~%" e))))))

(defun dribble (&optional pathname)
  "Record what the console shows and what is typed at it at the end of the file PATHNAME, until DRIBBLE
is called without one, which closes the file.  A new PATHNAME ends the transcript before it."
  (let ((last (dribble-end)))
    (when last (close last))
    (when pathname
      (let ((transcript (open pathname :direction :output :if-exists :append :if-does-not-exist :create))
            (output (stream/out *console*)) (input (stream/in *console*)))
        (setq *dribble* (list transcript output input))
        (setf (stream/out *console*)
              (lambda (character)
                (funcall output character)
                (dribble-record character nil))
              (stream/in *console*)
              (lambda ()
                (let ((character (funcall input)))
                  (when character (dribble-record character t))
                  character)))))
    (values)))

;;; ---- miscellany

(defun upgraded-complex-part-type (typespec &optional environment)
  "Return the complex component type for TYPESPEC: NIL, SINGLE-FLOAT, DOUBLE-FLOAT, RATIONAL or
REAL.  ENVIRONMENT is ignored."
  (declare (ignore environment))
  ;; NIL stays NIL: a subtype must upgrade to a subtype
  (cond ((subtypep typespec nil) nil)
        ((subtypep typespec 'single-float) 'single-float)
        ((subtypep typespec 'double-float) 'double-float)
        ((subtypep typespec 'rational) 'rational)
        (t 'real)))

(defun make-load-form-saving-slots (object &key slot-names environment)
  "Return allocation and initialization forms that restore the selected slots of OBJECT, including
unbound slots.  NIL for SLOT-NAMES selects all slots."
  (declare (ignore environment))
  (let* ((class (class-of object))
         ;; a structure's slots are named in its layout
         (names (or slot-names
                    (if (structure? object)
                        (copy-list (svref (%object-ref object 0) 4))
                        (mapcar #'slot-definition-name (class-slots class))))))
    (values `(allocate-instance (find-class ',(%class-name class)))
            `(progn ,@(mapcar (lambda (n)
                                (if (slot-boundp object n)
                                    `(setf (slot-value ,object ',n) ',(slot-value object n))
                                    `(slot-makunbound ,object ',n)))
                              names)))))

;;; External symbols of COMMON-LISP the runtime does not otherwise mention (declaration
;;; identifiers, optimize qualities, documentation types): a symbol of the package exists on the
;;; target once code refers to it.
(defparameter *declaration-symbols*
  '(compilation-speed compiler-macro debug declaration dynamic-extent ftype inline notinline
    optimize safety space speed structure variable)
  "References that make otherwise unused Common Lisp declaration, optimization and documentation
symbols available on the target.")
