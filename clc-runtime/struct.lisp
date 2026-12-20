;;; -*- mode: lisp; -*-
;;; Structures (CLHS 8).  An instance has the instance lowtag; element 0 is its layout, then its slots.
;;; A layout is a simple-vector: 0 name, 1 inherits (simple-vector of the layouts from the root to
;;; this one), 2 depth (this layout's index in inherits), 3 slot count, 4 slot names, 5 print
;;; function or NIL, 6 the condition/class extras (an alist), 7 constructor for MAKE-CONDITION.
;;; Layouts are found by name in the symbol's plist under %LAYOUT.

(in-package "DJOS-SYSTEM")

(defun find-layout (name &optional (errorp t))
  "Find NAME's layout on its plist; report a missing layout unless ERRORP is false."
  ;; only a symbol (other than the static NIL and T, which have no slots) names a layout
  (let ((layout (and (symbolp name) name (not (eq name t)) (plist-get (%symbol-ref name 2) '%layout))))
    (if (or layout (not errorp)) layout (handle-runtime-error 110 name nil))))

(defun plist-get (plist indicator)
  "Return the first value keyed by INDICATOR using EQ, or NIL if absent."
  (let ((result nil))
    (tagbody
     next
       (when plist
         (if (eq (car plist) indicator)
             (setq result (car (cdr plist)))
             (progn (setq plist (cdr (cdr plist))) (go next)))))
    result))

(defun define-structure (name parent slot-names)
  "Create or update NAME's layout with its primary ancestry and ordered slot names."
  (let* ((parent-layout (and parent (find-layout parent)))
         (inherits-parent (if parent-layout (svref parent-layout 1) (%make-vector 0)))
         (depth (%vector-length inherits-parent))
         (old (find-layout name nil))
         (layout (or old (%make-vector 8)))
         (inherits (%make-vector (+ depth 1))))
    (dotimes (i depth) (%svset inherits i (svref inherits-parent i)))
    (%svset inherits depth layout)
    (%svset layout 0 name)
    (%svset layout 1 inherits)
    (%svset layout 2 depth)
    (%svset layout 3 (length slot-names))
    (%svset layout 4 slot-names)
    (unless old (%svset layout 5 nil) (%svset layout 6 nil) (%svset layout 7 nil))
    (put-symbol-property name '%layout layout)
    layout))

(defun structure-type? (x layout)
  "Test whether X is a structure with LAYOUT or one of its descendants."
  ;; a standard object's element 0 is its class, not a layout
  (and (instance? x) (simple-vector-p (%object-ref x 0)) (layout-subtype? (%object-ref x 0) layout)))

(defun layout-subtype? (l layout)
  "Check whether L inherits LAYOUT, including additional condition parents."
  ;; the primary chain first (constant time), then the extra parents of condition types
  (or (eq l layout)
      (let ((inherits (svref l 1)) (d (svref layout 2)))
        (and (< d (%vector-length inherits)) (eq (svref inherits d) layout)))
      (let ((inherits (svref l 1)) (found nil))
        (dotimes (i (%vector-length inherits) found)
          (dolist (parent (cdr (assoc :parents (svref (svref inherits i) 6))))
            (when (layout-subtype? (find-layout parent) layout) (setq found t) (return)))
          (when found (return t))))))

(defun layout-extra (layout key)
  "Return the metadata value for KEY in LAYOUT, or NIL if absent."
  (cdr (assoc key (svref layout 6))))
(defun set-layout-extra (layout key value)
  "Add or replace KEY in LAYOUT's metadata and return VALUE."
  (let ((entry (assoc key (svref layout 6))))
    (if entry (rplacd entry value) (%svset layout 6 (cons (cons key value) (svref layout 6))))
    value))

(defun set-condition-parents (name parents)
  "Record the parents after the primary condition parent and return NAME."
  ;; the first parent is the primary one (in the inherits chain); the others are searched
  (set-layout-extra (find-layout name) :parents (cdr parents))
  name)

(defun check-structure (x layout)
  "Return X if it satisfies LAYOUT, otherwise report a type error."
  (if (structure-type? x layout) x (handle-runtime-error 0 x (svref layout 0))))

(defun make-structure (layout &rest slots)
  "Allocate an instance with LAYOUT in word zero and fill slots in argument order."
  (let ((x (%make-instance-object (+ (svref layout 3) 1))))
    (setf (%object-ref x 0) layout)
    (let ((i 1))
      (dolist (s slots) (setf (%object-ref x i) s) (setq i (+ i 1))))
    x))

(defun %instance-ref (x i)
  "Read word I of X, counting the layout as word zero."
  (%object-ref x i))
(defun %instance-set (x i v)
  "Store V at the raw instance index I without looking up a slot name."
  (setf (%object-ref x i) v))

(defun copy-structure (x)
  "Shallow-copy X into a new instance sharing its layout and slot values."
  (let* ((n (%object-length x)) (copy (%make-instance-object n)))
    (dotimes (i n) (setf (%object-ref copy i) (%object-ref x i)))
    copy))

(defun structure-name (x)
  "Read the structure type name from X's layout."
  (svref (%object-ref x 0) 0))

(defun put-symbol-property (symbol indicator value)
  "Update or prepend SYMBOL's property for INDICATOR and return VALUE."
  ;; (SETF GET) expands into this: anything but a symbol would have its words overwritten
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  ;; the static NIL and T keep their plists aside (SYMBOL-PLIST)
  (when (or (null symbol) (eq symbol t))
    (setf (symbol-plist symbol) (putf (symbol-plist symbol) indicator value))
    (return-from put-symbol-property value))
  (let ((plist (%symbol-ref symbol 2)))
    (tagbody
     next
       (when plist
         (if (eq (car plist) indicator)
             (progn (rplaca (cdr plist) value) (return-from put-symbol-property value))
             (progn (setq plist (cdr (cdr plist))) (go next)))))
    (%symbol-set symbol 2 (cons indicator (cons value (%symbol-ref symbol 2))))
    value))

(defun set-structure-printer (name function)
  "Install FUNCTION in the printer slot of NAME's layout and return NAME."
  (%svset (find-layout name) 5 function)
  name)

(defun condition-slot-index (instance name)
  "Find NAME's one-based slot index in INSTANCE or signal an error."
  (let ((i 1))
    (dolist (n (svref (%object-ref instance 0) 4) (error "~S has no slot ~S." instance name))
      (when (eq n name) (return i))
      (setq i (+ i 1)))))

(defun condition-slot (instance name)
  "Read a named condition slot, signaling UNBOUND-SLOT if it has no value."
  (let ((value (%object-ref instance (condition-slot-index instance name))))
    (if (eq value (unbound-marker))
        (error 'unbound-slot :name name :instance instance)
        value)))

(defun set-condition-slot (instance name value)
  "Store VALUE in the condition slot identified by NAME."
  (setf (%object-ref instance (condition-slot-index instance name)) value))

;;; DEFINE-CONDITION's readers and writers: methods of generic functions (CLHS DEFINE-CONDITION)
;;; once CLOS is loaded, plain functions for the conditions defined before it

(defun define-condition-reader (reader slot condition-name)
  "Define READER for SLOT as a specialized method or a pre-CLOS function."
  (if (fboundp 'add-method-definition)
      (add-method-definition reader '() (list condition-name) '(condition)
                              (lambda (arguments next) (declare (ignore next)) (condition-slot (car arguments) slot)))
      (setf (fdefinition reader) (lambda (condition) (condition-slot condition slot))))
  reader)

(defun define-condition-writer (writer slot condition-name)
  "Define WRITER for SLOT as a specialized method or a pre-CLOS function."
  (if (fboundp 'add-method-definition)
      (add-method-definition writer '() (list 't condition-name) '(value condition)
                              (lambda (arguments next) (declare (ignore next))
                                (set-condition-slot (cadr arguments) slot (car arguments))))
      (setf (fdefinition writer) (lambda (value condition) (set-condition-slot condition slot value))))
  writer)
