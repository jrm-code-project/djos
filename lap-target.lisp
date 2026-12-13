;;; -*- mode: lisp; -*-
;;; Only in /src/compiler.lisp. The host already ran LAP's disassembler
;;; probes; the target uses the same assembler with the resulting templates.
(in-package "LAP")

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
