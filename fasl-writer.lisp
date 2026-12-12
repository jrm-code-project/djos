;;; -*- mode: lisp; -*-
;;; The host side of warm FASLs (FASL.md 2-8, COLD.md 6.5): turns a warm source into one COFF member
;;; with the sections .lfasl (the 64-byte FASL header), .ltext (the code), .ldata (data words, if
;;; any) and .linit (the load-time actions), which COLD-FASLOAD (COLD-FASLOAD.LISP) links and runs on
;;; the target.
;;;
;;; A source's top-level forms become actions, in order:
;;;   (defun name ...)               code, then DEFINE-FUNCTION (#x01): fdefn NAME, the function, and
;;;                                  a third, immediate operand: its signature (ENTRY-CLOSURE)
;;;   (defparameter var literal)     an .ldata word holding the descriptor of LITERAL (a fixnum, NIL
;;;                                  or T), then SET-SYMBOL-VALUE (#x02)
;;;   (define-address var "NAME")    an .ldata word with an ADDR64 relocation against the undefined
;;;                                  symbol NAME (a function of the cold set or a kernel export), then
;;;                                  SET-SYMBOL-ADDRESS (#xF0, implementation use): VAR's value is
;;;                                  that address as a fixnum
;;;   anything else                  (defvar, defparameter of another value, any form) a thunk
;;;                                  %TOPLEVEL-<member>-<n> of no arguments, then CALL-THUNK (#x07)
;;; Name operands are undefined symbols of kind #x04 (fdefn) or #x01 (symbol), which the loader
;;; interns instead of linking; "PKG::NAME" names a package, a plain name COMMON-LISP-USER.

(in-package "DJOS-COLD")

(defconstant +fasl-version-major+ 1)
(defconstant +fasl-version-minor+ 0)
(defconstant +fasl-flag-has-init+ 4)
(defconstant +fasl-flag-bundle-member+ 64)

(defconstant +linit-define-function+ #x01)
(defconstant +linit-set-symbol-value+ #x02)
(defconstant +linit-call-thunk+ #x07)
(defconstant +linit-set-symbol-address+ #xF0)

(defconstant +kind-symbol+ #x01)
(defconstant +kind-function+ #x02)
(defconstant +kind-fdefn+ #x04)
(defconstant +kind-heap-object+ #x05)

(defconstant +class-external+ 2)
(defconstant +class-static+ 3)
(defconstant +rel-addr64+ 1)
(defconstant +rel-rel32+ 4)

(defparameter *fasl-magic* (concatenate 'string (string (code-char #x7F)) "LFASL" (string (code-char 0)) (string (code-char 0)))
  "The FASL header's 8-byte magic: \"\\x7FLFASL\" and NUL padding (FASL.md 4).")

(defun octets (string)
  (map '(vector (unsigned-byte 8)) #'char-code string))

(defun word-value (string)
  "STRING (at most 8 characters, NUL-padded) as a little-endian 64-bit word."
  (let ((value 0))
    (dotimes (k (length string) value)
      (incf value (ash (char-code (char string k)) (* 8 k))))))

(defun fasl-layout-hash ()
  "CRC-32 of the object-layout constants compiled code depends on (FASL.md 4 layout_hash)."
  (crc32 (octets (prin1-to-string
                  (list djos-constants:+fixnum-tag-bits+ djos-constants:+instance-lowtag+
                        djos-constants:+list-lowtag+ djos-constants:+fun-lowtag+ djos-constants:+other-lowtag+
                        djos-constants:+nil-descriptor+ djos-constants:+t-descriptor+
                        (djos-constants:widetag :closure) (djos-constants:widetag :symbol)
                        djos-constants:+static-base+)))))

(defun fasl-abi-hash ()
  "CRC-32 of the calling convention of DJOS-COMPILER code (FASL.md 4 abi_hash; CLAUDE.md)."
  (crc32 (octets "args rdx rdi rsi r9 r10 r11; result rdx; value rax; scratch rcx r8; preserved rbp rsp r12-r15; r12 cards; r13 r14 conses; r15 boot heap")))

(defun immediate-descriptor (value)
  "The 64-bit descriptor of VALUE, a fixnum, NIL or T, or NIL if it has none here."
  (cond ((null value) djos-constants:+nil-descriptor+)
        ((eq value t) djos-constants:+t-descriptor+)
        ((and (integerp value) (< (- (expt 2 61)) value (expt 2 61))) (ldb (byte 64 0) (ash value 1)))))

(defun form-head? (form name)
  (and (consp form) (symbolp (first form)) (string= (symbol-name (first form)) name)))

(defun parameter-signature (parameters)
  "ENTRY-CLOSURE's signature for a DEFUN with PARAMETERS: the parameter count, plus (required
count + 1) * 65536 if some are &optional (CLOSURE-HEADER above the widetag)."
  (let ((optional (optional-position parameters))
        (count (count-if-not (lambda (p) (and (symbolp p) (string= (symbol-name p) "&OPTIONAL"))) parameters)))
    (+ count (if optional (ash (1+ optional) 16) 0))))

(defun source-symbol (name)
  (intern name "DJOS-COLD-SOURCE"))

(defun user-symbol-form (name)
  "A form of the compiled subset for the symbol NAME in COMMON-LISP-USER."
  `(,(source-symbol "INTERN") ,name (,(source-symbol "FIND-PACKAGE") "COMMON-LISP-USER")))

(defun classify-warm-forms (forms member-index)
  "The DEFUNs to compile (FORMS' own, then the thunks), the .ldata words, a list of (descriptor
target), and the actions, in order: (:define-function name signature), (:set-symbol-value name word),
(:set-symbol-address name word) or (:call-thunk thunk-name)."
  (let ((defuns '()) (thunks '()) (data '()) (actions '()) (n 0))
    (flet ((data-word (descriptor target)
             (push (list descriptor target) data)
             (1- (length data)))
           (thunk (body)
             (let ((name (format nil "%TOPLEVEL-~D-~D" member-index (incf n))))
               (push `(defun ,(source-symbol name) () ,body) thunks)
               (push (list :call-thunk name) actions))))
      (dolist (form forms)
        (cond ((form-head? form "DEFUN")
               (push form defuns)
               (push (list :define-function (symbol-name (second form)) (parameter-signature (third form)))
                     actions))
              ((and (form-head? form "DEFPARAMETER") (= (length form) 3)
                    (or (atom (third form)) (form-head? (third form) "QUOTE"))
                    (immediate-descriptor (if (consp (third form)) (second (third form)) (third form))))
               (let ((value (if (consp (third form)) (second (third form)) (third form))))
                 (push (list :set-symbol-value (symbol-name (second form))
                             (data-word (immediate-descriptor value) nil))
                       actions)))
              ((form-head? form "DEFINE-ADDRESS")
               (destructuring-bind (variable target) (rest form)
                 (check-type target string)
                 (push (list :set-symbol-address (symbol-name variable) (data-word 0 target)) actions)))
              ((or (form-head? form "DEFVAR") (form-head? form "DEFPARAMETER"))
               (destructuring-bind (variable &optional (value nil value-p)) (rest form)
                 (let ((symbol (user-symbol-form (symbol-name variable))))
                   (when value-p
                     (thunk (if (form-head? form "DEFVAR")
                                `(if (,(source-symbol "BOUNDP") ,symbol) nil (,(source-symbol "SET") ,symbol ,value))
                                `(,(source-symbol "SET") ,symbol ,value)))))))
              (t (thunk form)))))
    (values (append (reverse defuns) (reverse thunks)) (reverse data) (reverse actions))))

;;; COFF objects as DJOS-COMPILER writes them: one section, REL32 relocations, no aux records

(defstruct (coff-symbol (:constructor make-coff-symbol (name value section type class)))
  (name "" :read-only t)
  (value 0 :read-only t)
  (section 0 :read-only t)
  (type 0 :read-only t)
  (class 0 :read-only t))

(defun le (bytes offset count)
  (let ((value 0))
    (dotimes (k count value)
      (incf value (ash (aref bytes (+ offset k)) (* 8 k))))))

(defun parse-compiled-object (bytes)
  "The .text bytes, the relocations (offset symbol-index type) and the symbols of BYTES, a COFF object
written by DJOS-COMPILER."
  (unless (and (= (le bytes 0 2) #x8664) (= (le bytes 2 2) 1))
    (error "Not a one-section x86-64 COFF object."))
  (let* ((symbol-table (le bytes 8 4))
         (symbol-count (le bytes 12 4))
         (string-table (+ symbol-table (* 18 symbol-count)))
         (raw-size (le bytes 36 4))
         (raw-pointer (le bytes 40 4))
         (relocation-pointer (le bytes 44 4))
         (relocation-count (le bytes 52 2)))
    (values (subseq bytes raw-pointer (+ raw-pointer raw-size))
            (let ((relocations '()))
              (dotimes (k relocation-count (nreverse relocations))
                (let ((p (+ relocation-pointer (* 10 k))))
                  (push (list (le bytes p 4) (le bytes (+ p 4) 4) (le bytes (+ p 8) 2)) relocations))))
            (let ((symbols '()))
              (dotimes (i symbol-count (nreverse symbols))
                (let ((p (+ symbol-table (* 18 i))))
                  (unless (zerop (aref bytes (+ p 17)))
                    (error "Unexpected aux records in a compiled object."))
                  (push (make-coff-symbol
                         (if (zerop (le bytes p 4))
                             (let ((start (+ string-table (le bytes (+ p 4) 4))))
                               (map 'string #'code-char (subseq bytes start (position 0 bytes :start start))))
                             (map 'string #'code-char (remove 0 (subseq bytes p (+ p 8)))))
                         (le bytes (+ p 8) 4)
                         (let ((section (le bytes (+ p 12) 2))) (if (>= section #x8000) (- section #x10000) section))
                         (le bytes (+ p 14) 2)
                         (aref bytes (+ p 16)))
                        symbols)))))))

(defun put (vector offset value count)
  (dotimes (k count vector)
    (setf (aref vector (+ offset k)) (ldb (byte 8 (* 8 k)) value))))

(defun fasl-member (forms externals &key minimums (index 0))
  "The FASL member (an octet vector) for the top-level FORMS of a warm source, the INDEX-th member of
its bundle.  EXTERNALS and MINIMUMS describe the functions of earlier members (COMPILE-MEMBER)."
  (multiple-value-bind (defuns data actions) (classify-warm-forms forms index)
    (multiple-value-bind (text relocations symbols)
        (parse-compiled-object (compile-member defuns externals minimums))
      (let* ((symbols (coerce symbols 'list))
             (extra '())
             (next (length symbols)))
        (labels ((add-symbol (name value section type class)
                   (push (make-coff-symbol name value section type class) extra)
                   (prog1 next (incf next)))
                 (defined-function (name)
                   (or (position-if (lambda (s) (and (string= (coff-symbol-name s) name)
                                                     (= (coff-symbol-section s) 1)
                                                     (= (coff-symbol-class s) +class-external+)))
                                    symbols)
                       (error "~A is not a function of this member." name))))
          (let* ((data-symbols (let ((indices '()))
                                 (dotimes (k (length data) (nreverse indices))
                                   (push (add-symbol (format nil ".L~D" k) (* 8 k) 3 +kind-heap-object+ +class-static+)
                                         indices))))
                 (data-relocations
                   (let ((relocations '()))
                     (do ((words data (rest words))
                          (k 0 (1+ k)))
                         ((endp words) (nreverse relocations))
                       (let ((target (second (first words))))
                         (when target
                           (push (list (* 8 k)
                                       (or (position-if (lambda (s) (and (string= (coff-symbol-name s) target)
                                                                         (= (coff-symbol-section s) 0)
                                                                         (zerop (ldb (byte 8 0) (coff-symbol-type s)))))
                                                        symbols)
                                           (add-symbol target 0 0 0 +class-external+))
                                       +rel-addr64+)
                                 relocations))))))
                 (linit
                   (let ((bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
                     (flet ((emit (value count)
                              (dotimes (k count) (vector-push-extend (ldb (byte 8 (* 8 k)) value) bytes)))
                            (name-symbol (name kind)
                              (add-symbol name 0 0 kind +class-external+)))
                       (emit (length actions) 4)
                       (dolist (action actions)
                         (destructuring-bind (op name &optional argument) action
                           (multiple-value-bind (code operands)
                               (ecase op
                                 (:define-function
                                  (values +linit-define-function+
                                          (list (name-symbol name +kind-fdefn+) (defined-function name) argument)))
                                 (:set-symbol-value
                                  (values +linit-set-symbol-value+
                                          (list (name-symbol name +kind-symbol+) (nth argument data-symbols))))
                                 (:set-symbol-address
                                  (values +linit-set-symbol-address+
                                          (list (name-symbol name +kind-symbol+) (nth argument data-symbols))))
                                 (:call-thunk
                                  (values +linit-call-thunk+ (list (defined-function name)))))
                             (emit code 1)
                             (emit (length operands) 1)
                             (dolist (operand operands) (emit operand 4))))))
                     (coerce bytes '(simple-array (unsigned-byte 8) (*)))))
                 (ldata (let ((v (make-array (* 8 (length data)) :element-type '(unsigned-byte 8))))
                          (do ((words data (rest words))
                               (k 0 (1+ k)))
                              ((endp words))
                            (put v (* 8 k) (first (first words)) 8))
                          v))
                 (all-symbols
                   (append (mapcar (lambda (s)
                                     (if (= (coff-symbol-section s) 1)
                                         (make-coff-symbol (coff-symbol-name s) (coff-symbol-value s) 2
                                                           (if (= (coff-symbol-class s) +class-external+)
                                                               (logior #x2000 +kind-function+)
                                                               (coff-symbol-type s))
                                                           (coff-symbol-class s))
                                         s))
                                   symbols)
                           (reverse extra))))
            (write-fasl-member text relocations ldata data-relocations linit (length actions) all-symbols)))))))

(defun write-fasl-member (text text-relocations ldata ldata-relocations linit init-count symbols)
  "Lays out the member: header, section headers, the sections' raw data contiguously (.lfasl, .ltext,
.ldata if not empty, .linit), their relocation tables, the symbol table and the string table."
  (let* ((sections (remove nil (list (list ".lfasl" (make-array 64 :element-type '(unsigned-byte 8)) '() #x40500040)
                                     (list ".ltext" text text-relocations #x60500020)
                                     (when (plusp (length ldata)) (list ".ldata" ldata ldata-relocations #xC0500040))
                                     (list ".linit" linit '() #x40500040))))
         (count (length sections))
         (raw-start (+ 20 (* 40 count)))
         (raw-offsets (let ((offset raw-start))
                        (mapcar (lambda (section) (prog1 offset (incf offset (length (second section)))))
                                sections)))
         (raw-end (+ raw-start (reduce #'+ sections :key (lambda (s) (length (second s))))))
         (relocation-offsets (let ((offset raw-end))
                               (mapcar (lambda (section) (prog1 offset (incf offset (* 10 (length (third section))))))
                                       sections)))
         (symbol-table (+ raw-end (* 10 (reduce #'+ sections :key (lambda (s) (length (third s)))))))
         (strings (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
         (size (+ symbol-table (* 18 (length symbols))))
         (header (second (first sections))))
    ;; long names go to the string table, which starts with its own 4-byte size
    (let ((string-offsets
            (mapcar (lambda (s)
                      (when (> (length (coff-symbol-name s)) 8)
                        (prog1 (+ 4 (length strings))
                          (map nil (lambda (c) (vector-push-extend (char-code c) strings)) (coff-symbol-name s))
                          (vector-push-extend 0 strings))))
                    symbols))
          (bytes nil))
      (setf bytes (make-array (+ size 4 (length strings)) :element-type '(unsigned-byte 8) :initial-element 0))
      ;; the FASL header (FASL.md 4); the digest covers the sections after it, which lie contiguously
      (replace header (octets *fasl-magic*))
      (put header 8 +fasl-version-major+ 2)
      (put header 10 +fasl-version-minor+ 2)
      (put header 12 (logior +fasl-flag-has-init+ +fasl-flag-bundle-member+) 4)
      (put header 16 0 4)
      (put header 20 (fasl-layout-hash) 4)
      (put header 24 (fasl-abi-hash) 4)
      (put header 48 init-count 4)
      (let ((rest (apply #'concatenate '(vector (unsigned-byte 8)) (mapcar #'second (rest sections)))))
        (put header 56 (crc32 rest) 4))
      ;; COFF file header (COFF.md 2.1)
      (put bytes 0 #x8664 2)
      (put bytes 2 count 2)
      (put bytes 8 symbol-table 4)
      (put bytes 12 (length symbols) 4)
      (put bytes 18 #x0024 2)
      (let ((h 20))
        (mapc (lambda (section raw-offset relocation-offset)
                (destructuring-bind (name raw relocations characteristics) section
                  (replace bytes (octets name) :start1 h)
                  (put bytes (+ h 16) (length raw) 4)
                  (put bytes (+ h 20) raw-offset 4)
                  (put bytes (+ h 24) (if relocations relocation-offset 0) 4)
                  (put bytes (+ h 32) (length relocations) 2)
                  (put bytes (+ h 36) characteristics 4)
                  (replace bytes raw :start1 raw-offset)
                  (do ((entries relocations (rest entries))
                       (p relocation-offset (+ p 10)))
                      ((endp entries))
                    (destructuring-bind (offset symbol type) (first entries)
                      (put bytes p offset 4) (put bytes (+ p 4) symbol 4) (put bytes (+ p 8) type 2))))
                (incf h 40))
              sections raw-offsets relocation-offsets))
      (let ((p symbol-table))
        (mapc (lambda (s string-offset)
                (if string-offset
                    (put bytes (+ p 4) string-offset 4)
                    (replace bytes (octets (coff-symbol-name s)) :start1 p))
                (put bytes (+ p 8) (coff-symbol-value s) 4)
                (put bytes (+ p 12) (ldb (byte 16 0) (coff-symbol-section s)) 2)
                (put bytes (+ p 14) (coff-symbol-type s) 2)
                (put bytes (+ p 16) (coff-symbol-class s) 1)
                (incf p 18))
              symbols string-offsets))
      (put bytes size (+ 4 (length strings)) 4)
      (replace bytes strings :start1 (+ size 4))
      bytes)))

(defun warm-definitions (forms)
  "Alist of (name . arity) of the DEFUNs among a warm source's top-level FORMS."
  (source-definitions (remove-if-not #'defun-form-p forms)))

(defun build-fasl-bundle (sources &key externals external-minimums)
  "Like BUILD-BUNDLE, but each of SOURCES becomes a FASL member (FASL-MEMBER) whose .linit actions
define its functions and run its other top-level forms.  Returns the bundle and the alists of
definitions and minimums, EXTERNALS included."
  (let ((definitions (copy-list externals))
        (minimums (copy-list external-minimums))
        (frames '()))
    (let ((index 0))
      (dolist (source sources)
        (let ((forms (source-forms source)))
          (push (member-frame (fasl-member forms definitions :minimums minimums :index index) index) frames)
          (setf definitions (append (warm-definitions forms) definitions)
                minimums (append (source-minimums (remove-if-not #'defun-form-p forms)) minimums)))
        (incf index)))
    (values (coerce (apply #'concatenate '(vector (unsigned-byte 8)) (reverse frames))
                    '(simple-array (unsigned-byte 8) (*)))
            definitions
            minimums)))
