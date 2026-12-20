;;; -*- mode: lisp; -*-
;;; The pretty printer (CLHS 22.2).  A logical block on an ordinary stream records its output as
;;; operations (text, conditional newlines, indentation, tabs, nested blocks) on a pretty stream;
;;; when the outermost block ends, the operations are laid out with full lookahead and written to
;;; the target.  The layout follows SBCL's XP algorithm, so that output matches SBCL's:
;;;  - the section after a newline (or a block start) runs to the next newline at the same or an
;;;    enclosing level, or to the end of the output; it fits when it ends at or before the margin;
;;;  - a block whose section fits is printed on one line, newlines and all;
;;;  - in a block that does not fit, linear and mandatory newlines break, miser newlines break in
;;;    miser style, and a fill newline breaks when the section after it does not fit, when a line
;;;    was broken since the block's previous newline, or in miser style;
;;;  - spaces before a break are dropped; a literal newline (a #\Newline written to the stream)
;;;    starts the new line with the per-line prefixes only.

(in-package "DJOS-SYSTEM")

(defstruct (pretty-stream (:conc-name pretty-stream/) (:predicate pretty-stream?)
                          (:include stream) (:constructor make-pretty-stream (target)))
  "Stream buffering text and layout operations until line breaks can be chosen for the target."
  (target nil :read-only t) (ops nil) (depth 0)
  (text (make-array 32 :element-type 'character :fill-pointer 0 :adjustable t) :read-only t))

(defun pp-flush-text (pp)
  "Record buffered characters as a text operation and reset the text buffer."
  (let ((text (pretty-stream/text pp)))
    (when (> (fill-pointer text) 0)
      (setf (pretty-stream/ops pp)
            (cons (list :text (coerce (subseq text 0) 'simple-string)) (pretty-stream/ops pp)))
      (setf (fill-pointer text) 0))))

(defun pp-op (pp op)
  "Flush pending text before recording OP on the pretty stream."
  (pp-flush-text pp)
  (setf (pretty-stream/ops pp) (cons op (pretty-stream/ops pp))))

(defun pp-new (target)
  "Make a recording stream at the current column of TARGET, capturing literal newlines separately."
  (let ((pp (make-pretty-stream target)))
    (setf (stream/column pp) (current-stream-column target))
    (setf (stream/out pp)
          (lambda (c)
            (if (char= c #\Newline)
                (pp-op pp (list :newline :literal (pretty-stream/depth pp)))
                (vector-push-extend c (pretty-stream/text pp)))))
    pp))

(defun pp-start (pp prefix per-line-p suffix)
  "Record a logical block opening and advance the column and nesting depth."
  (pp-op pp (list :start prefix per-line-p suffix (pretty-stream/depth pp)))
  (setf (stream/column pp) (+ (stream/column pp) (length prefix)))
  (setf (pretty-stream/depth pp) (+ (pretty-stream/depth pp) 1)))

(defun pp-end (pp suffix)
  "Record the closing suffix, advance the column and leave one nesting level."
  (pp-op pp (list :end suffix))
  (setf (stream/column pp) (+ (stream/column pp) (length suffix)))
  (setf (pretty-stream/depth pp) (- (pretty-stream/depth pp) 1)))

;;; ---- layout

(defun pp-tab-size (op section-column column)
  "Compute the spaces needed for OP from the line or section origin."
  (let* ((kind (second op)) (colnum (third op)) (colinc (fourth op))
         (origin (if (member kind '(:section :section-relative)) section-column 0))
         (position (- column origin)))
    (cond ((member kind '(:line-relative :section-relative))
           (if (<= colinc 1)
               colnum
               (let ((r (rem (+ position colnum) colinc)))
                 (if (zerop r) colnum (+ colnum (- colinc r))))))
          ((< position colnum) (- colnum position))
          ((zerop colinc) 0)
          (t (- colinc (rem (- position colnum) colinc))))))

(defun pp-flat (ops from to column section-column)
  "The column after printing OPS[FROM, TO) on one line from COLUMN; NIL at a forced newline."
  (do ((i from (+ i 1))) ((>= i to) column)
    (let ((op (svref ops i)))
      (case (car op)
        ((:text :end) (setq column (+ column (length (second op)))))
        (:start (setq column (+ column (length (second op))) section-column column))
        (:newline (when (member (second op) '(:mandatory :literal)) (return nil))
                  (setq section-column column))
        (:tab (setq column (+ column (pp-tab-size op section-column column))))))))

(defun pp-layout (pp)
  "Resolve recorded breaks, tabs and indents with lookahead and write the result to the target."
  (pp-flush-text pp)
  (let* ((ops (coerce (nreverse (pretty-stream/ops pp)) 'simple-vector))
         (n (length ops))
         (target (pretty-stream/target pp))
         (margin (or *print-right-margin* 80))
         (section-end (make-array n :initial-element nil))
         (block-end (make-array n :initial-element nil))
         (out (make-array 64 :element-type 'character :fill-pointer 0 :adjustable t))
         (column (current-stream-column target))
         (line-start 0) (lines 0) (blocks '()) (flat-until nil) (flat-section 0) (flat-sections '()))
    ;; block ends; section ends (the next newline at the same or an enclosing depth)
    (let ((stack '()) (deepest 0))
      (dotimes (i n)
        (let ((op (svref ops i)))
          (case (car op)
            (:start (push i stack) (setq deepest (max deepest (+ (fifth op) 1))))
            (:end (setf (svref block-end (pop stack)) i)))))
      (let ((nearest (make-array (+ deepest 2) :initial-element nil)))
        (do ((i (- n 1) (- i 1))) ((< i 0))
          (let ((op (svref ops i)))
            (case (car op)
              (:newline (let ((d (min (third op) (+ deepest 1))))
                          (setf (svref section-end i) (svref nearest d))
                          (do ((k d (+ k 1))) ((> k (+ deepest 1))) (setf (svref nearest k) i))))
              (:start (setf (svref section-end i) (svref nearest (fifth op)))))))))
    (labels ((emit (string)
               (dotimes (k (length string)) (vector-push-extend (char string k) out))
               (setq column (+ column (length string))))
             (spaces (count) (dotimes (k count) (vector-push-extend #\Space out)) (setq column (+ column (max count 0))))
             (fits (from end start-column section-column)
               (let ((c (pp-flat ops from (or end n) start-column section-column)))
                 (and c (<= c margin))))
             (finish ()
               (dotimes (k (fill-pointer out)) (stream-write-char target (char out k)))
               (return-from pp-layout nil))
             (break-line (frame literal)
               ;; drop the spaces before the break
               (do () ((or (<= (fill-pointer out) line-start)
                           (char/= (char out (- (fill-pointer out) 1)) #\Space)))
                 (setf (fill-pointer out) (- (fill-pointer out) 1)))
               (when (and *print-lines* (not *print-readably*) (>= (+ lines 1) *print-lines*))
                 (emit " ..")
                 (dolist (f blocks) (emit (svref f 4)))
                 (finish))
               (vector-push-extend #\Newline out)
               (setq line-start (fill-pointer out) column 0 lines (+ lines 1))
               (let ((prefix (svref frame 2)))
                 (emit prefix)
                 (unless literal (spaces (- (svref frame 1) (length prefix)))))))
      (dotimes (i n)
        (let ((op (svref ops i)) (frame (car blocks)))
          (case (car op)
            (:text (emit (second op)))
            (:start
             ;; a block's section starts after its prefix (and again after each newline in it)
             (cond (flat-until (emit (second op)) (push flat-section flat-sections) (setq flat-section column))
                   ((fits i (svref section-end i) column (if frame (svref frame 6) column))
                    (setq flat-until (svref block-end i))
                    (emit (second op))
                    (setq flat-section column))
                   (t (let ((before column) (parent-prefix (if frame (svref frame 2) "")))
                        (emit (second op))
                        (push (vector column column
                                      (if (third op)
                                          (concatenate 'string parent-prefix
                                                       (make-string (max 0 (- before (length parent-prefix)))
                                                                    :initial-element #\Space)
                                                       (second op))
                                          parent-prefix)
                                      nil (fourth op) lines column
                                      (and *print-miser-width* (<= (- margin column) *print-miser-width*)))
                              blocks)))))
            (:end
             (emit (second op))
             (cond ((null flat-until) (pop blocks))
                   ((= i flat-until) (setq flat-until nil))
                   (t (setq flat-section (pop flat-sections)))))
            (:indent
             (unless (or flat-until (svref frame 7))
               (setf (svref frame 1)
                     (max (length (svref frame 2))
                          (if (eq (second op) :block) (+ (svref frame 0) (third op)) (+ column (third op)))))))
            (:tab
             (spaces (pp-tab-size op (if (or flat-until (null frame)) flat-section (svref frame 6)) column)))
            (:newline
             (when flat-until (setq flat-section column))
             (unless flat-until
               (let* ((kind (second op))
                      (break (case kind
                               ((:mandatory :literal :linear) t)
                               (:miser (svref frame 7))
                               (t (or (svref frame 7)
                                      (> lines (svref frame 5))
                                      (not (fits (+ i 1) (svref section-end i) column column)))))))
                 (if break
                     (progn (break-line frame (eq kind :literal))
                            (setf (svref frame 5) lines (svref frame 6) column))
                     (setf (svref frame 6) column))))))))
      (finish))))

;;; ---- the user interface (CLHS 22.4)

(defun call-with-logical-block (stream object prefix per-line-p suffix body)
  "Run BODY on a pretty stream for a list, handling labels, print depth and outermost layout."
  ;; called outside WRITE (PPRINT-LINEAR and the like directly): *PRINT-CIRCLE* needs its scan
  (when (and *print-circle* (null *circle-table*) (consp object))
    (let ((*circle-table* (make-hash-table :test 'eq)) (*circle-counter* 0))
      (circle-scan object)
      (return-from call-with-logical-block
        (call-with-logical-block stream object prefix per-line-p suffix body))))
  (let ((stream (resolve-output-stream stream)))
    ;; a block for a shared list called from user code gets its label or reference here
    (when (and *circle-table* (consp object) (not (eq object *circle-checked*)))
      (when (circle-check object (resolve-output-stream stream))
        (return-from call-with-logical-block nil)))
    (unless (stringp prefix) (error 'type-error :datum prefix :expected-type 'string))
    (unless (stringp suffix) (error 'type-error :datum suffix :expected-type 'string))
    (cond ((not (listp object)) (output-object object stream))
          ((and *print-level* (not *print-readably*) (>= *current-level* *print-level*))
           (stream-write-char stream #\#))
          (t (let ((*current-level* (+ *current-level* 1)))
               (if (pretty-stream? stream)
                   (progn (pp-start stream prefix per-line-p suffix)
                          (funcall body stream object)
                          (pp-end stream suffix))
                   (let ((pp (pp-new stream)))
                     (pp-start pp prefix per-line-p suffix)
                     (funcall body pp object)
                     (pp-end pp suffix)
                     (pp-layout pp))))))
    nil))

(defun pprint-pop-stop? (list count stream)
  "PPRINT-POP's checks: true (after printing the abbreviation) when the block should end."
  (cond ((and list (not (listp list)))
         (write-raw ". " stream) (output-object list stream) t)
        ((and *print-length* (not *print-readably*) (>= count *print-length*))
         (write-raw "..." stream) t)
        ((and list (> count 0) *circle-table* (gethash list *circle-table*))
         (write-raw ". " stream) (output-object list stream) t)
        (t nil)))

(defun pprint-newline (kind &optional stream)
  "Request a linear, fill, miser or mandatory break when pretty printing on a pretty stream."
  (unless (member kind '(:linear :fill :miser :mandatory))
    (error 'type-error :datum kind :expected-type '(member :linear :fill :miser :mandatory)))
  (let ((s (resolve-output-stream stream)))
    (when (and *print-pretty* (pretty-stream? s))
      (pp-op s (list :newline kind (pretty-stream/depth s)))
      (when (eq kind :mandatory) (setf (stream/column s) 0))))
  nil)

(defun pprint-indent (relative-to n &optional stream)
  "Request indentation N columns from the block start or current position for subsequent breaks."
  (unless (member relative-to '(:block :current))
    (error 'type-error :datum relative-to :expected-type '(member :block :current)))
  (let ((s (resolve-output-stream stream)))
    (when (and *print-pretty* (pretty-stream? s))
      (pp-op s (list :indent relative-to n))))
  nil)

(defun pprint-tab (kind colnum colinc &optional stream)
  "Request an absolute or relative tab measured from the line or section start."
  (unless (member kind '(:line :section :line-relative :section-relative))
    (error 'type-error :datum kind :expected-type '(member :line :section :line-relative :section-relative)))
  (let ((s (resolve-output-stream stream)))
    (when (and *print-pretty* (pretty-stream? s))
      (pp-op s (list :tab kind colnum colinc))))
  nil)

(defun pprint-fill (stream list &optional (colon-p t) at-sign-p)
  "Print LIST with fill breaks between elements and parentheses when COLON-P is true."
  (declare (ignore at-sign-p))
  (pprint-logical-block (stream list :prefix (if colon-p "(" "") :suffix (if colon-p ")" ""))
    (pprint-exit-if-list-exhausted)
    (do () (nil)
      (write (pprint-pop) :stream stream)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (pprint-newline :fill stream))))

(defun pprint-linear (stream list &optional (colon-p t) at-sign-p)
  "Print LIST with linear breaks between elements and optional surrounding parentheses."
  (declare (ignore at-sign-p))
  (pprint-logical-block (stream list :prefix (if colon-p "(" "") :suffix (if colon-p ")" ""))
    (pprint-exit-if-list-exhausted)
    (do () (nil)
      (write (pprint-pop) :stream stream)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (pprint-newline :linear stream))))

(defun pprint-tabular (stream list &optional (colon-p t) at-sign-p (tabsize 16))
  "Print LIST with fill breaks and section tabs spaced TABSIZE columns apart."
  (declare (ignore at-sign-p))
  (pprint-logical-block (stream list :prefix (if colon-p "(" "") :suffix (if colon-p ")" ""))
    (pprint-exit-if-list-exhausted)
    (do () (nil)
      (write (pprint-pop) :stream stream)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (pprint-tab :section-relative 0 tabsize stream)
      (pprint-newline :fill stream))))

;;; ---- format directives on pretty streams


(defun format-pprint-pop ()
  "Check whether the FORMAT block must end before consuming another argument, then count the pop."
  (when (pprint-pop-stop? *format-arguments* *format-pprint-count* *format-pprint-stream*)
    (throw '%pprint-exit nil))
  (setq *format-pprint-count* (+ *format-pprint-count* 1)))

(defun fill-style-items (items)
  "Insert fill newline directives after runs of spaces in literal text items."
  ;; ~:@>: a fill-style conditional newline after each group of blanks in the body's text
  (let ((result '()))
    (dolist (item items (nreverse result))
      (if (stringp item)
          (let ((start 0) (i 0) (n (length item)))
            (do () ((>= i n))
              (if (char= (char item i) #\Space)
                  (let ((j (do ((j i (+ j 1))) ((or (>= j n) (char/= (char item j) #\Space)) j))))
                    (push (subseq item start j) result)
                    (push (make-directive #\_ nil t nil 0 0) result)
                    (setq start j i j))
                  (setq i (+ i 1))))
            (when (< start n) (push (subseq item start) result)))
          (push item result)))))

(defun format-literal-clause (items)
  "Concatenate the literal strings of a FORMAT clause, ignoring directives."
  (with-output-to-string (s) (dolist (item items) (when (stringp item) (write-string item s)))))

(defun format-pprint-block (stream d)
  "Interpret a FORMAT logical block with its own argument list, prefixes and abbreviation checks."
  (let* ((clauses (format-directive/clauses d))
         (n (length clauses))
         (colon (format-directive/colon d))
         (close (format-directive/close d))
         (per-line (and (> n 1) (format-directive/at (first (format-directive/separators d)))))
         (prefix (cond ((> n 1) (format-literal-clause (first clauses))) (colon "(") (t "")))
         (suffix (cond ((> n 2) (format-literal-clause (third clauses))) (colon ")") (t "")))
         (body (if (> n 1) (second clauses) (first clauses)))
         (body (if (and (format-directive/colon close) (format-directive/at close)) (fill-style-items body) body))
         (arguments (if (format-directive/at d) *format-arguments* (next-argument d))))
    (when (format-directive/at d) (setq *format-arguments* nil))
    (call-with-logical-block stream arguments prefix per-line suffix
                           (lambda (s list)
                             (let ((*format-arguments* list) (*format-all-arguments* list)
                                   (*format-pprint-stream* s) (*format-pprint-count* 0))
                               (catch '%pprint-exit
                                 (catch 'format-up (interpret-format s body))))))))

;;; ---- pprint dispatch tables (CLHS 22.2.1.4)

(defstruct (pprint-dispatch-table (:conc-name pprint-dispatch-table/) (:predicate pprint-dispatch-table?)
                                  (:constructor make-pprint-dispatch-table (entries cons-entries))
                                  (:copier nil))
  "Priority-ordered type printers with a separate index for specialized cons patterns."
  entries        ; ((type-specifier function priority) ...), highest priority first
  (cons-entries nil :read-only t))  ; symbol -> (function . priority), for (CONS (EQL symbol)) types

(defvar *standard-pprint-dispatch* nil
  "Baseline pretty-print rules used when a NIL table designator is supplied.")

(defun copy-dispatch-table (table)
  "Copy the ordered entries and operator index into a new dispatch table."
  (let ((h (make-hash-table :test 'eq)))
    (maphash (lambda (k v) (setf (gethash k h) v)) (pprint-dispatch-table/cons-entries table))
    (make-pprint-dispatch-table (copy-list (pprint-dispatch-table/entries table)) h)))

(defun copy-pprint-dispatch (&optional (table *print-pprint-dispatch*))
  "Copy TABLE, defaulting to the active table and selecting the standard table for explicit NIL."
  (copy-dispatch-table (or table *standard-pprint-dispatch*)))

(defun cons-type-symbols (type)
  "Extract the symbol keys of a CONS type restricted by EQL or MEMBER on its car."
  ;; the symbols of a (CONS (EQL s)) or (CONS (MEMBER s ...)) type, else NIL
  (and (consp type) (eq (car type) 'cons) (consp (cdr type)) (null (cddr type))
       (let ((car-type (second type)))
         (and (consp car-type)
              (case (car car-type)
                (eql (and (symbolp (second car-type)) (list (second car-type))))
                (member (and (every #'symbolp (cdr car-type)) (cdr car-type))))))))

(defun set-pprint-dispatch (type-specifier function &optional (priority 0) (table *print-pprint-dispatch*))
  "Install a printer and its priority for TYPE-SPECIFIER, or remove the rule for NIL FUNCTION."
  (let ((symbols (cons-type-symbols type-specifier))
        (function (if (and function (symbolp function)) (fdefinition function) function)))
    (if symbols
        (dolist (s symbols)
          (if function
              (setf (gethash s (pprint-dispatch-table/cons-entries table)) (cons function priority))
              (remhash s (pprint-dispatch-table/cons-entries table))))
        (let ((entries (remove type-specifier (pprint-dispatch-table/entries table) :key #'car :test #'equal)))
          (when function
            (setq entries (stable-sort (cons (list type-specifier function priority) entries) #'> :key #'third)))
          (setf (pprint-dispatch-table/entries table) entries))))
  nil)

(defun pprint-dispatch-entry (object table)
  "Return the highest-priority matching printer, favoring operator entries on ties."
  (let ((cons-entry (and (consp object) (symbolp (car object))
                         (gethash (car object) (pprint-dispatch-table/cons-entries table)))))
    (dolist (entry (pprint-dispatch-table/entries table) (and cons-entry (car cons-entry)))
      (when (and cons-entry (>= (cdr cons-entry) (third entry))) (return (car cons-entry)))
      (when (typep object (first entry)) (return (second entry))))))

(defun pprint-dispatch (object &optional (table *print-pprint-dispatch*))
  "Return the printer for OBJECT and whether it matched a rule rather than the built-in fallback."
  (let ((f (pprint-dispatch-entry object (or table *standard-pprint-dispatch*))))
    (if f
        (values f t)
        (values (lambda (stream object) (dispatch-print-object object stream)) nil))))

(defun pprint-dispatch-function (x)
  "Find a pretty printer for X in the active table, returning NIL if none applies."
  (and *print-pprint-dispatch* (pprint-dispatch-entry x *print-pprint-dispatch*)))

;;; ---- the standard table's functions (they reproduce SBCL's layouts)

(defun pprint-array (stream array)
  "Lay out array rows with fill breaks between elements and linear breaks between subarrays."
  (cond ((and (not *print-array*) (not *print-readably*)) (dispatch-print-object array stream))
        ((and *print-readably* (or (not (eq (array-element-type array) t)) (dimensions-lost? array)))
         (dispatch-print-object array stream))
        ((vectorp array)
         (pprint-logical-block (stream nil :prefix "#(" :suffix ")")
           (dotimes (i (length array))
             (unless (zerop i) (write-char #\Space stream) (pprint-newline :fill stream))
             (pprint-pop)
             (write (aref array i) :stream stream))))
        (t
         (format stream "#~DA" (array-rank array))
         (labels ((guts (stream index dimensions)
                    (if (null dimensions)
                        (write (row-major-aref array index) :stream stream)
                        (pprint-logical-block (stream nil :prefix "(" :suffix ")")
                          (let ((dim (car dimensions)))
                            (unless (zerop dim)
                              (let* ((dims (cdr dimensions)) (step (fold-left #'* 1 dims)) (count 0))
                                (do () (nil)
                                  (pprint-pop)
                                  (guts stream index dims)
                                  (when (= (setq count (+ count 1)) dim) (return))
                                  (write-char #\Space stream)
                                  (pprint-newline (if dims :linear :fill) stream)
                                  (setq index (+ index step))))))))))
           (guts stream 0 (array-dimensions array))))))

(defun pprint-call-form (stream list &rest noise)
  "Lay out a function call with fill breaks and arguments aligned at their starting column."
  (declare (ignore noise))
  (format stream "~:<~^~W~^ ~:_~:I~@{~W~^ ~:_~}~:>" list))

(defun pprint-data-list (stream list &rest noise)
  "Print a data list using the default parenthesized fill layout."
  (declare (ignore noise))
  (pprint-fill stream list))

(defun pprint-progn (stream list &rest noise)
  "Separate the forms following a PROGN-like operator with linear breaks."
  (declare (ignore noise))
  (format stream "~:<~^~W~@{ ~_~W~}~:>" list))

(defun pprint-block (stream list &rest noise)
  "Give the first operand a hanging indent and align the remaining body forms."
  (declare (ignore noise))
  (format stream "~:<~^~W~^~3I ~:_~W~1I~@{ ~_~W~}~:>" list))

(defun pprint-prog2 (stream list &rest noise)
  "Group two leading operands at a deeper indentation than the remaining forms."
  (declare (ignore noise))
  (format stream "~:<~^~W~^~3I ~:_~W~^ ~_~W~^~1I~@{ ~_~W~}~:>" list))

(defun pprint-let (stream list &rest noise)
  "Lay out a binding list in nested blocks and start the body on a new line."
  (declare (ignore noise))
  (format stream "~:<~^~W~^ ~@_~:<~@{~:<~^~W~@{ ~_~W~}~:>~^ ~_~}~:>~1I~:@_~@{~W~^ ~_~}~:>" list))

(defun pprint-if (stream list &rest noise)
  "Align the branches of an IF with the test and request mandatory breaks before them."
  (declare (ignore noise))
  (format stream "~:<~^~W~^ ~:I~W~^ ~:@_~@{~W~^ ~:@_~}~:>" list))

(defun pprint-setq (stream list &rest noise)
  "Lay out assignments as successive place and value pairs in a logical block."
  (declare (ignore noise))
  (pprint-logical-block (stream list :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (write-char #\Space stream)
    (pprint-newline :miser stream)
    (pprint-indent :current 0 stream)
    (let ((pairs (cdr list)))
      (do () (nil)
        (let ((var (pprint-pop)))
          (if (consp (cdr pairs))
              (let ((value (pprint-pop)))
                (pprint-logical-block (stream nil)
                  (write var :stream stream)
                  (write-char #\Space stream)
                  (pprint-indent :block 2 stream)
                  (pprint-newline :fill stream)
                  (write value :stream stream)))
              (write var :stream stream))
          (setq pairs (cddr pairs)))
        (pprint-exit-if-list-exhausted)
        (write-char #\Space stream)
        (pprint-newline :mandatory stream)))))

(defun pprint-quote (stream list &rest noise)
  "Use quote or function shorthand for single operands and fill layout for other arities."
  (declare (ignore noise))
  (if (and (consp (cdr list)) (null (cddr list)))
      (progn (write-string (if (eq (car list) 'function) "#'" "'") stream)
             (write (cadr list) :stream stream))
      (pprint-fill stream list)))

(defun pprint-lambda-list (stream lambda-list &optional colon at (top t))
  "Lay out parameters by lambda-list section, recursively formatting nested parameter lists."
  (declare (ignore colon at))
  (if (not (listp lambda-list))
      (write lambda-list :stream stream)
      (pprint-logical-block (stream lambda-list :prefix "(" :suffix ")")
        (let ((state :required) (first t))
          (do () (nil)
            (pprint-exit-if-list-exhausted)
            (unless first (write-char #\Space stream))
            (let ((arg (pprint-pop)))
              (if first
                  (when top (pprint-newline :fill stream))
                  (case arg
                    ((&optional &aux) (setq state :optional) (pprint-newline :linear stream))
                    ((&rest &body &whole &environment) (setq state :required) (pprint-newline :linear stream))
                    (&key (setq state :key) (pprint-newline :linear stream))
                    (t (pprint-newline (if top :fill :linear) stream))))
              (cond ((member arg lambda-list-keywords) (write arg :stream stream))
                    ((eq state :required) (pprint-lambda-list stream arg nil nil nil))
                    (t (pprint-fill stream arg))))
            (setq first nil))))))

(defun pprint-defun (stream list &rest noise)
  "Format a named definition with a distinct lambda list and indented body."
  (declare (ignore noise))
  (pprint-logical-block (stream list :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (write-char #\Space stream)
    (pprint-newline :miser stream)
    (pprint-indent :current 0 stream)
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (write-char #\Space stream)
    (pprint-newline :fill stream)
    (pprint-lambda-list stream (pprint-pop))
    (pprint-indent :block 1 stream)
    (do () (nil)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (pprint-newline :linear stream)
      (write (pprint-pop) :stream stream))))

(defun pprint-lambda (stream list &rest noise)
  "Format a LAMBDA expression with its parameter list and body in separate groups."
  (declare (ignore noise))
  (pprint-logical-block (stream list :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (pprint-indent :block 3 stream)
    (write-char #\Space stream)
    (pprint-newline :fill stream)
    (pprint-lambda-list stream (pprint-pop))
    (pprint-indent :block 1 stream)
    (do () (nil)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (pprint-newline :linear stream)
      (write (pprint-pop) :stream stream))))

(defun pprint-tagbody (stream list &rest noise)
  "Give tags less indentation than the forms between them."
  (declare (ignore noise))
  (pprint-logical-block (stream list :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (do () (nil)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (let ((form-or-tag (pprint-pop)))
        (pprint-indent :block (if (atom form-or-tag) 0 1) stream)
        (pprint-newline :linear stream)
        (write form-or-tag :stream stream)))))

(defun pprint-dolist (stream list &rest noise)
  "Group the iteration specification separately from the indented loop body."
  (declare (ignore noise))
  (format stream "~:<~^~W~^~3I ~:_~:<~^~W~^ ~:_~:I~@{~W~^ ~:_~}~:>~1I~@{ ~_~W~}~:>" list))

(defun pprint-declare (stream list &rest noise)
  "Align declaration specifiers and request mandatory breaks between them."
  (declare (ignore noise))
  (format stream "~:<~^~W~^ ~:_~:I~@{~W~^ ~:@_~}~:>" list))

(defun pprint-destructuring-bind (stream list &rest noise)
  "Format the destructuring pattern, input expression and indented body of DESTRUCTURING-BIND."
  (declare (ignore noise))
  (pprint-logical-block (stream list :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (pprint-indent :block 3 stream)
    (write-char #\Space stream)
    (pprint-newline :linear stream)
    (pprint-lambda-list stream (pprint-pop))
    (pprint-exit-if-list-exhausted)
    (write-char #\Space stream)
    (pprint-newline :linear stream)
    (write (pprint-pop) :stream stream)
    (pprint-indent :block 1 stream)
    (do () (nil)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (pprint-newline :linear stream)
      (write (pprint-pop) :stream stream))))

(defun pprint-flet (stream list &rest noise)
  "Lay out a group of local definitions followed by the enclosing body."
  (declare (ignore noise))
  (pprint-logical-block (stream list :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (write-char #\Space stream)
    (pprint-newline :miser stream)
    (let ((definitions (pprint-pop)))
      (if (listp definitions)
          (pprint-logical-block (stream definitions :prefix "(" :suffix ")")
            (do () (nil)
              (pprint-exit-if-list-exhausted)
              (pprint-local-definition stream (pprint-pop))
              (pprint-exit-if-list-exhausted)
              (write-char #\Space stream)
              (pprint-newline :linear stream)))
          (write definitions :stream stream)))
    (pprint-indent :block 1 stream)
    (pprint-exit-if-list-exhausted)
    (pprint-newline :mandatory stream)
    (do () (nil)
      (write (pprint-pop) :stream stream)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (pprint-newline :linear stream))))

(defun pprint-case (stream list &rest noise)
  "Print a selector followed by individually grouped CASE clauses."
  (declare (ignore noise))
  (format stream "~:<~^~W~^~3I ~:_~W~1I~@{ ~_~:<~^~W~@{ ~_~W~}~:>~}~:>" list))

(defun pprint-typecase (stream list &rest noise)
  "Use the CASE layout for a type selector and its clauses."
  (apply #'pprint-case stream list noise))

(defun pprint-local-definition (stream definition)
  "Group a local function name, lambda list and indented body in one logical block."
  (pprint-logical-block (stream definition :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (pprint-indent :block 3 stream)
    (write-char #\Space stream)
    (pprint-newline :fill stream)
    (pprint-lambda-list stream (pprint-pop))
    (pprint-indent :block 1 stream)
    (pprint-exit-if-list-exhausted)
    (pprint-newline :mandatory stream)
    (do () (nil)
      (write (pprint-pop) :stream stream)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (pprint-newline :linear stream))))

(defun pprint-do (stream list &rest noise)
  "Format DO bindings, termination clause and loop body as distinct groups."
  (declare (ignore noise))
  (pprint-logical-block (stream list :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (write-char #\Space stream)
    (pprint-indent :current 0 stream)
    (format stream "~:<~@{~:<~^~W~^ ~@_~:I~W~@{ ~_~W~}~:>~^~:@_~}~:>" (pprint-pop))
    (pprint-exit-if-list-exhausted)
    (write-char #\Space stream)
    (pprint-newline :linear stream)
    (pprint-linear stream (pprint-pop))
    (do () (nil)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (let ((form-or-tag (pprint-pop)))
        (pprint-indent :block (if (atom form-or-tag) 0 1) stream)
        (pprint-newline :linear stream)
        (write form-or-tag :stream stream)))))

(defun pprint-prog (stream list &rest noise)
  "Fill the binding list and indent executable forms farther than PROG tags."
  (declare (ignore noise))
  (pprint-logical-block (stream list :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (write-char #\Space stream)
    (pprint-newline :miser stream)
    (pprint-fill stream (pprint-pop))
    (do () (nil)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (let ((form-or-tag (pprint-pop)))
        (pprint-indent :block (if (atom form-or-tag) 0 1) stream)
        (pprint-newline :linear stream)
        (write form-or-tag :stream stream)))))

(defun pprint-progv (stream list &rest noise)
  "Align the symbol and value forms at a deeper indent than the PROGV body."
  (declare (ignore noise))
  (format stream "~:<~^~W~^~3I ~_~W~^ ~_~W~^~1I~@{ ~_~W~}~:>" list))

(defun pprint-defmethod (stream list &rest noise)
  "Keep method qualifiers with the name before the specialized lambda list and body."
  (declare (ignore noise))
  (pprint-logical-block (stream list :prefix "(" :suffix ")")
    (write (pprint-pop) :stream stream)
    (pprint-exit-if-list-exhausted)
    (write-char #\Space stream)
    (pprint-newline :miser stream)
    (pprint-indent :current 0 stream)
    (write (pprint-pop) :stream stream)
    (do ((rest (cddr list) (cdr rest))) (nil)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (if (listp (car rest))
          (progn (pprint-newline :fill stream) (pprint-lambda-list stream (pprint-pop)) (return))
          (write (pprint-pop) :stream stream)))
    (pprint-indent :block 1 stream)
    (do () (nil)
      (pprint-exit-if-list-exhausted)
      (write-char #\Space stream)
      (pprint-newline :linear stream)
      (write (pprint-pop) :stream stream))))

(defun make-standard-pprint-dispatch ()
  "Build the default rules for arrays, calls, ordinary lists and recognized Lisp operators."
  (let ((table (make-pprint-dispatch-table '() (make-hash-table :test 'eq))))
    (set-pprint-dispatch '(and array (not (or string bit-vector))) #'pprint-array 0 table)
    (set-pprint-dispatch '(cons (and symbol (satisfies fboundp))) #'pprint-call-form -1 table)
    (set-pprint-dispatch 'cons #'pprint-data-list -2 table)
    (dolist (entry '((pprint-setq psetf psetq setf setq)
                     (pprint-progn locally progn step time with-standard-io-syntax)
                     (pprint-block block catch defconstant defparameter defstruct defvar eval-when
                      multiple-value-call multiple-value-prog1 multiple-value-setq pprint-logical-block
                      print-unreadable-object prog1 return-from throw unless unwind-protect when
                      with-compilation-unit with-hash-table-iterator with-input-from-string with-open-file
                      with-open-stream with-output-to-string with-package-iterator with-simple-restart)
                     (pprint-defun define-modify-macro define-setf-expander defmacro defsetf deftype defun)
                     (pprint-prog2 multiple-value-bind prog2)
                     (pprint-typecase ctypecase etypecase typecase)
                     (pprint-do do do*)
                     (pprint-declare declaim declare)
                     (pprint-dolist do-all-symbols do-external-symbols do-symbols dolist dotimes)
                     (pprint-progv progv)
                     (pprint-defmethod defmethod)
                     (pprint-if if)
                     (pprint-case case ccase ecase)
                     (pprint-prog prog prog*)
                     (pprint-lambda lambda)
                     (pprint-flet flet labels macrolet)
                     (pprint-quote function quote)
                     (pprint-let let let* symbol-macrolet)
                     (pprint-destructuring-bind destructuring-bind)
                     (pprint-tagbody tagbody)))
      (dolist (s (cdr entry))
        (setf (gethash s (pprint-dispatch-table/cons-entries table)) (cons (fdefinition (car entry)) 0))))
    table))

(setq *standard-pprint-dispatch* (make-standard-pprint-dispatch))
(setq *print-pprint-dispatch* (copy-pprint-dispatch nil))
