;;; -*- mode: lisp; -*-
;;; Only in /src/compiler.lisp. The host already ran LAP's disassembler
;;; probes; the target uses the same assembler with the resulting templates.
(in-package "LAP")

;;; LAP normally imports these helpers from Alexandria, which is not part of genesis.
(defun proper-list-p (items)
  "Recognize proper lists in LAP directives and integer expressions."
  (djos-system::proper-list? items))

(defun rcurry (function last)
  "Bind the final argument of a binary LAP tree walker."
  (lambda (item) (funcall function item last)))

(defun copy-hash-table (source)
  "Make a shallow copy for one assembly's local constants or aliases."
  (let ((copy (make-hash-table :test (hash-table-test source))))
    (maphash (lambda (key value) (setf (gethash key copy) value)) source)
    copy))

(defun starts-with-subseq (prefix string)
  "Whether STRING starts with PREFIX, for the disassembler's instruction names."
  (and (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

(defun ends-with-subseq (suffix string)
  "Whether STRING ends with SUFFIX, for the disassembler's instruction names."
  (let ((start (- (length string) (length suffix))))
    (and (>= start 0) (string= suffix string :start2 start))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmacro with-gensyms (names &body body)
    "Bind the private parameters of a DEFLAPMACRO expander."
    `(let ,(mapcar (lambda (name) `(,name (gensym))) names) ,@body)))

(defun restore-template (key fields)
  "Reconstitute one candidate from LAP-TEMPLATE-DATA."
  (destructuring-bind (kind lead map opcode w l mode reg rm roles vvvv? vsib disp8) fields
    (make-template :key key :kind kind :lead lead :map map :opcode opcode :w w :l l
                   :mode mode :reg-field reg :rm-field rm :roles roles
                   :vvvv? vvvv? :vsib vsib :disp8 disp8)))

(defun ensure-templates! ()
  "Build both LAP indexes once, reading instruction names in their own package."
  (or *templates*
      (let ((*package* (find-package "LAP"))
            (*readtable* (copy-readtable nil))
            (*read-base* 10)
            (*read-eval* nil)
            (table (make-hash-table :test #'equal))
            (bare (make-hash-table :test #'equal)))
        (with-input-from-string (stream *template-data*)
          (let next ()
            (let ((group (read stream nil nil)))
              (when group
                (let ((key (first group)))
                  (setf (gethash key table)
                        (mapcar (lambda (fields) (restore-template key fields)) (rest group)))
                  (push key (gethash (bare-key key) bare)))
                (next)))))
        (setf *bare-templates* bare *templates* table))))
