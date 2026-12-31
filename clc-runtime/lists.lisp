;;; -*- mode: lisp; -*-
;;; Conses and lists (CLHS 14).

(in-package "DJOS-SYSTEM")

;; special before any code binds them: HANDLER-CASE, RESTART-CASE and the reader bind these in
;; files compiled before the DEFVARs that give them values (conditions.lisp, reader.lisp); a binding
;; compiled first would otherwise be lexical in a fresh compiler and special in a later one
(defvar *handler-clusters* (unbound-marker)
  "Dynamically active groups of condition handlers, innermost first; initialized by the condition system.")
(defvar *restart-clusters* (unbound-marker)
  "Dynamically active groups of restarts, innermost first; initialized by the condition system.")
(defvar *readtable* (unbound-marker)
  "Readtable governing character syntax during input; initialized when the reader loads.")

(defun endp (l)
  "Test for the end of a list, signaling TYPE-ERROR for a non-NIL atom."
  (endp l))
(defun list (&rest items)
  "Return a proper list of the arguments in their original order."
  items)
(defun list* (item &rest more)
  "Cons all but the last argument onto the last argument, which need not be a list."
  (if (null more)
      item
      (let* ((result (list item)) (tail result))
        (do () ((null (cdr more)))
          (rplacd tail (list (car more)))
          (setq tail (cdr tail) more (cdr more)))
        (rplacd tail (car more))
        result)))
(defun atom (x)
  "Return true for any object other than a cons."
  (not (consp x)))
(defun identity (x)
  "Return X unchanged as a single value."
  x)

(defun first (l)
  "Return the first element of L, or NIL if the list is shorter."
  (car l))
(defun second (l)
  "Return the second element of L, or NIL if the list is shorter."
  (car (cdr l)))
(defun third (l)
  "Return the third element of L, or NIL if the list is shorter."
  (car (cddr l)))
(defun fourth (l)
  "Return the fourth element of L, or NIL if the list is shorter."
  (car (cdddr l)))
(defun fifth (l)
  "Return the fifth element of L, or NIL if the list is shorter."
  (car (cddddr l)))
(defun sixth (l)
  "Return the sixth element of L, or NIL if the list is shorter."
  (nth 5 l))
(defun seventh (l)
  "Return the seventh element of L, or NIL if the list is shorter."
  (nth 6 l))
(defun eighth (l)
  "Return the eighth element of L, or NIL if the list is shorter."
  (nth 7 l))
(defun ninth (l)
  "Return the ninth element of L, or NIL if the list is shorter."
  (nth 8 l))
(defun tenth (l)
  "Return the tenth element of L, or NIL if the list is shorter."
  (nth 9 l))
(defun rest (l)
  "Return the tail after the first element of L, or NIL for an empty list."
  (cdr l))
(defun caar (l)
  "Apply CAR, then CAR to L."
  (car (car l)))
(defun cadr (l)
  "Apply CDR, then CAR to L."
  (car (cdr l)))
(defun cdar (l)
  "Apply CAR, then CDR to L."
  (cdr (car l)))
(defun cddr (l)
  "Apply CDR, then CDR to L."
  (cdr (cdr l)))
(defun caaar (l)
  "Apply CAR, then CAR, then CAR to L."
  (car (car (car l))))
(defun caadr (l)
  "Apply CDR, then CAR, then CAR to L."
  (car (car (cdr l))))
(defun cadar (l)
  "Apply CAR, then CDR, then CAR to L."
  (car (cdr (car l))))
(defun caddr (l)
  "Apply CDR, then CDR, then CAR to L."
  (car (cdr (cdr l))))
(defun cdaar (l)
  "Apply CAR, then CAR, then CDR to L."
  (cdr (car (car l))))
(defun cdadr (l)
  "Apply CDR, then CAR, then CDR to L."
  (cdr (car (cdr l))))
(defun cddar (l)
  "Apply CAR, then CDR, then CDR to L."
  (cdr (cdr (car l))))
(defun cdddr (l)
  "Apply CDR, then CDR, then CDR to L."
  (cdr (cdr (cdr l))))
(defun caaaar (l)
  "Apply CAR, then CAR, then CAR, then CAR to L."
  (car (caaar l)))
(defun caaadr (l)
  "Apply CDR, then CAR, then CAR, then CAR to L."
  (car (caadr l)))
(defun caadar (l)
  "Apply CAR, then CDR, then CAR, then CAR to L."
  (car (cadar l)))
(defun caaddr (l)
  "Apply CDR, then CDR, then CAR, then CAR to L."
  (car (caddr l)))
(defun cadaar (l)
  "Apply CAR, then CAR, then CDR, then CAR to L."
  (car (cdaar l)))
(defun cadadr (l)
  "Apply CDR, then CAR, then CDR, then CAR to L."
  (car (cdadr l)))
(defun caddar (l)
  "Apply CAR, then CDR, then CDR, then CAR to L."
  (car (cddar l)))
(defun cadddr (l)
  "Apply CDR, then CDR, then CDR, then CAR to L."
  (car (cdddr l)))
(defun cdaaar (l)
  "Apply CAR, then CAR, then CAR, then CDR to L."
  (cdr (caaar l)))
(defun cdaadr (l)
  "Apply CDR, then CAR, then CAR, then CDR to L."
  (cdr (caadr l)))
(defun cdadar (l)
  "Apply CAR, then CDR, then CAR, then CDR to L."
  (cdr (cadar l)))
(defun cdaddr (l)
  "Apply CDR, then CDR, then CAR, then CDR to L."
  (cdr (caddr l)))
(defun cddaar (l)
  "Apply CAR, then CAR, then CDR, then CDR to L."
  (cdr (cdaar l)))
(defun cddadr (l)
  "Apply CDR, then CAR, then CDR, then CDR to L."
  (cdr (cdadr l)))
(defun cdddar (l)
  "Apply CAR, then CDR, then CDR, then CDR to L."
  (cdr (cddar l)))
(defun cddddr (l)
  "Apply CDR, then CDR, then CDR, then CDR to L."
  (cdr (cdddr l)))

;; SETF of these places is open-coded (macros.lisp); the functions are for #'(SETF CADAR) and APPLY
(defun (setf car) (new l)
  "Store NEW where CAR reads L, and return NEW."
  (rplaca l new)
  new)
(defun (setf cdr) (new l)
  "Store NEW where CDR reads L, and return NEW."
  (rplacd l new)
  new)
(defun (setf caar) (new l)
  "Store NEW where CAAR reads L, and return NEW."
  (rplaca (car l) new)
  new)
(defun (setf cadr) (new l)
  "Store NEW where CADR reads L, and return NEW."
  (rplaca (cdr l) new)
  new)
(defun (setf cdar) (new l)
  "Store NEW where CDAR reads L, and return NEW."
  (rplacd (car l) new)
  new)
(defun (setf cddr) (new l)
  "Store NEW where CDDR reads L, and return NEW."
  (rplacd (cdr l) new)
  new)
(defun (setf caaar) (new l)
  "Store NEW where CAAAR reads L, and return NEW."
  (rplaca (caar l) new)
  new)
(defun (setf caadr) (new l)
  "Store NEW where CAADR reads L, and return NEW."
  (rplaca (cadr l) new)
  new)
(defun (setf cadar) (new l)
  "Store NEW where CADAR reads L, and return NEW."
  (rplaca (cdar l) new)
  new)
(defun (setf caddr) (new l)
  "Store NEW where CADDR reads L, and return NEW."
  (rplaca (cddr l) new)
  new)
(defun (setf cdaar) (new l)
  "Store NEW where CDAAR reads L, and return NEW."
  (rplacd (caar l) new)
  new)
(defun (setf cdadr) (new l)
  "Store NEW where CDADR reads L, and return NEW."
  (rplacd (cadr l) new)
  new)
(defun (setf cddar) (new l)
  "Store NEW where CDDAR reads L, and return NEW."
  (rplacd (cdar l) new)
  new)
(defun (setf cdddr) (new l)
  "Store NEW where CDDDR reads L, and return NEW."
  (rplacd (cddr l) new)
  new)
(defun (setf caaaar) (new l)
  "Store NEW where CAAAAR reads L, and return NEW."
  (rplaca (caaar l) new)
  new)
(defun (setf caaadr) (new l)
  "Store NEW where CAAADR reads L, and return NEW."
  (rplaca (caadr l) new)
  new)
(defun (setf caadar) (new l)
  "Store NEW where CAADAR reads L, and return NEW."
  (rplaca (cadar l) new)
  new)
(defun (setf caaddr) (new l)
  "Store NEW where CAADDR reads L, and return NEW."
  (rplaca (caddr l) new)
  new)
(defun (setf cadaar) (new l)
  "Store NEW where CADAAR reads L, and return NEW."
  (rplaca (cdaar l) new)
  new)
(defun (setf cadadr) (new l)
  "Store NEW where CADADR reads L, and return NEW."
  (rplaca (cdadr l) new)
  new)
(defun (setf caddar) (new l)
  "Store NEW where CADDAR reads L, and return NEW."
  (rplaca (cddar l) new)
  new)
(defun (setf cadddr) (new l)
  "Store NEW where CADDDR reads L, and return NEW."
  (rplaca (cdddr l) new)
  new)
(defun (setf cdaaar) (new l)
  "Store NEW where CDAAAR reads L, and return NEW."
  (rplacd (caaar l) new)
  new)
(defun (setf cdaadr) (new l)
  "Store NEW where CDAADR reads L, and return NEW."
  (rplacd (caadr l) new)
  new)
(defun (setf cdadar) (new l)
  "Store NEW where CDADAR reads L, and return NEW."
  (rplacd (cadar l) new)
  new)
(defun (setf cdaddr) (new l)
  "Store NEW where CDADDR reads L, and return NEW."
  (rplacd (caddr l) new)
  new)
(defun (setf cddaar) (new l)
  "Store NEW where CDDAAR reads L, and return NEW."
  (rplacd (cdaar l) new)
  new)
(defun (setf cddadr) (new l)
  "Store NEW where CDDADR reads L, and return NEW."
  (rplacd (cdadr l) new)
  new)
(defun (setf cdddar) (new l)
  "Store NEW where CDDDAR reads L, and return NEW."
  (rplacd (cddar l) new)
  new)
(defun (setf cddddr) (new l)
  "Store NEW where CDDDDR reads L, and return NEW."
  (rplacd (cdddr l) new)
  new)

(defun check-count (n)
  "Signal TYPE-ERROR unless N is a nonnegative integer."
  (unless (and (integerp n) (>= n 0)) (error 'type-error :datum n :expected-type 'unsigned-byte)))

(defun check-list (l)
  "Reject a non-NIL atom without examining the rest of a list."
  (unless (listp l) (error 'type-error :datum l :expected-type 'list)))

(defun nthcdr (n l)
  "Follow N successive CDRs from L, stopping at NIL for a short list."
  (check-count n)
  ;; stops at the end of the list: N may be a bignum
  (do () ((or (eql n 0) (null l)) l)
    (setq l (cdr l) n (- n 1))))
(defun nth (n l)
  "Return element N of L, counting from zero, or NIL beyond the end."
  (car (nthcdr n l)))

(defun list-length (l)
  "Count the elements of L, returning NIL if the list is circular."
  (do ((n 0 (+ n 2)) (fast l (cddr fast)) (slow l (cdr slow)))
      (nil)
    (when (endp fast) (return n))
    (when (endp (cdr fast)) (return (+ n 1)))
    (when (and (eq fast slow) (> n 0)) (return nil))))

(defun cons-prefix-length (l)
  "Count cons cells up to the first atom in a finite, possibly dotted list."
  (let ((n 0))
    (do () ((atom l) n) (setq n (+ n 1) l (cdr l)))))

(defun copy-list (l)
  "Copy the spine of L, sharing its elements and any dotted tail."
  (if (atom l)
      l
      (let* ((result (cons (car l) nil)) (tail result))
        (setq l (cdr l))
        (do () ((atom l) (rplacd tail l) result)
          (rplacd tail (cons (car l) nil))
          (setq tail (cdr tail) l (cdr l))))))

(defun copy-alist (alist)
  "Copy the list spine and each association pair, sharing keys and values."
  (mapcar (lambda (x) (if (consp x) (cons (car x) (cdr x)) x)) alist))

(defun copy-tree (tree)
  "Recursively copy the conses of TREE, sharing its leaves."
  (if (consp tree) (cons (copy-tree (car tree)) (copy-tree (cdr tree))) tree))

(defun last (l &optional (n 1))
  "Return the tail containing the last N conses of L, or all of L if shorter."
  ;; works on dotted lists: only conses are counted
  (if (and (eql n 1) (consp l))
      (do ((next (cdr l) (cdr next))) ((atom next) l) (setq l next))
      (let ((tail l) (lead l))
        (check-list l)
        (check-count n)
        (do () ((or (eql n 0) (atom lead))) (setq lead (cdr lead) n (- n 1)))
        (do () ((atom lead) tail) (setq lead (cdr lead) tail (cdr tail))))))

(defun butlast (l &optional (n 1))
  "Copy the prefix of L that excludes its last N conses."
  (check-list l)
  (check-count n)
  (let ((length (cons-prefix-length l)))
    (if (<= length n)
        nil
        (let ((result '()))
          (dotimes (i (- length n) (nreverse result)) (push (car l) result) (setq l (cdr l)))))))

(defun nbutlast (l &optional (n 1))
  "Truncate L in place by N conses, returning NIL when no cons remains."
  (check-list l)
  (check-count n)
  (let ((length (cons-prefix-length l)))
    (if (<= length n) nil (progn (rplacd (nthcdr (- length n 1) l) nil) l))))

(defun ldiff (list object)
  "Copy LIST up to but excluding the first tail EQL to OBJECT."
  (check-list list)
  (let ((result nil))
    (do () ((or (eql list object) (atom list))
            (let ((r (nreverse result))) (when (and (not (eql list object)) list) (if r (rplacd (last r) list) (setq r list))) r))
      (push (car list) result)
      (setq list (cdr list)))))

(defun tailp (object list)
  "Test whether OBJECT is EQL to LIST or any of its successive CDRs."
  (do () ((eql object list) t) (when (atom list) (return nil)) (setq list (cdr list))))

(defun make-list (size &key initial-element)
  "Allocate SIZE list cells, each containing INITIAL-ELEMENT."
  (unless (and (integerp size) (>= size 0)) (error 'type-error :datum size :expected-type '(integer 0)))
  (let ((l nil)) (dotimes (i size l) (push initial-element l))))

(defun append-two (list tail)
  "APPEND of two arguments, which the compiler calls instead (CLC's *TWO-ARGUMENT-FUNCTIONS*)."
  (if (null list)
      tail
      (let* ((head (list (car list))) (end head))
        (do ((rest (cdr list) (cdr rest)))
            ((atom rest)
             (check-list rest)
             (rplacd end tail)
             head)
          (let ((new (list (car rest)))) (rplacd end new) (setq end new))))))

(defun append (&rest lists)
  "Concatenate lists by copying all spines except the last argument, used as the tail."
  (let* ((backwards (reverse-list lists)) (result (car backwards)))
    (dolist (list (cdr backwards) result) (setq result (append-two list result)))))

(defun nconc-two (list tail)
  "NCONC of two arguments, which the compiler calls instead."
  (cond ((null list) tail)
        ((null tail) list)
        (t (rplacd (last list) tail) list)))

(defun nconc (&rest lists)
  "Destructively splice the argument lists together and return the resulting head."
  (let ((result nil) (end nil))
    (dolist (l lists result)
      (when l
        (if end (rplacd (last end) l) (setq result l))
        (setq end l)))))

(defun revappend (l tail)
  "Cons the elements of L in reverse order onto TAIL."
  (dolist (x l tail) (setq tail (cons x tail))))
(defun nreconc (l tail)
  "Return reversed L followed by TAIL; DJOS uses the copying REVAPPEND implementation."
  (revappend l tail))

(defun reverse-list (l)
  "Build a fresh spine containing the elements of L in reverse order."
  (let ((r nil)) (dolist (x l r) (setq r (cons x r)))))

(defun apply (function &rest arguments)
  "Call FUNCTION with the final argument list spread after the preceding arguments."
  (if (null (cdr arguments))
      (%apply function (car arguments))
      (%apply function (apply #'list* arguments))))
(defun funcall (function &rest arguments)
  "Call the designated function with ARGUMENTS and return all its values."
  (%apply function arguments))
(defun values (&rest values)
  "Return the supplied arguments as multiple values, including zero values."
  (values-list values))
(defun values-list (list)
  "Return each element of a proper LIST as a separate value, in order; more than the values buffer
holds are a program error."
  ;; %VALUES-LIST takes a proper list on trust and stops at the buffer's end
  (let ((l list) (count 0))
    (do () ((null l))
      (unless (consp l) (error 'type-error :datum l :expected-type 'list))
      (setq l (cdr l) count (+ count 1)))
    (when (> count #.djos-constants:+values-slots+)
      (error 'simple-program-error :format-control "~D values are more than ~D, the most a form can return."
                                   :format-arguments (list count #.djos-constants:+values-slots+))))
  (%values-list list))

;;; test and key handling

(defun sequence-test-function (test test-not)
  "Resolve TEST, complement TEST-NOT if supplied, or default to EQL."
  (cond (test-not (lambda (a b) (not (funcall test-not a b))))
        (test (if (functionp test) test (fdefinition test)))
        (t #'eql)))

(defun key-function (key)
  "Resolve a key function designator, treating NIL as IDENTITY."
  (cond ((null key) #'identity) ((functionp key) key) (t (fdefinition key))))

(defun member (item list &key key test test-not)
  "Return the first tail whose keyed element matches ITEM, or NIL."
  (let ((test (sequence-test-function test test-not)) (key (key-function key)))
    (do () ((endp list) nil)
      (when (funcall test item (funcall key (car list))) (return list))
      (setq list (cdr list)))))
(defun member-if (predicate list &key key)
  "Return the first tail whose keyed element satisfies PREDICATE, or NIL."
  (let ((key (key-function key)))
    (do () ((endp list) nil)
      (when (funcall predicate (funcall key (car list))) (return list))
      (setq list (cdr list)))))
(defun member-if-not (predicate list &key key)
  "Return the first tail whose keyed element fails PREDICATE, or NIL."
  (member-if (complement predicate) list :key key))

(defun assoc (item alist &key key test test-not)
  "Return the first association whose keyed CAR matches ITEM, or NIL."
  (let ((test (sequence-test-function test test-not)) (key (key-function key)))
    (dolist (pair alist nil)
      (when (and pair (funcall test item (funcall key (car pair)))) (return pair)))))
(defun assoc-if (predicate alist &key key)
  "Find the first association whose keyed CAR satisfies PREDICATE."
  (let ((key (key-function key)))
    (dolist (pair alist nil) (when (and pair (funcall predicate (funcall key (car pair)))) (return pair)))))
(defun assoc-if-not (predicate alist &key key)
  "Find the first association whose keyed CAR fails PREDICATE."
  (assoc-if (complement predicate) alist :key key))
(defun rassoc (item alist &key key test test-not)
  "Return the first association whose keyed CDR matches ITEM, or NIL."
  (let ((test (sequence-test-function test test-not)) (key (key-function key)))
    (dolist (pair alist nil)
      (when (and pair (funcall test item (funcall key (cdr pair)))) (return pair)))))
(defun rassoc-if (predicate alist &key key)
  "Find the first association whose keyed CDR satisfies PREDICATE."
  (let ((key (key-function key)))
    (dolist (pair alist nil) (when (and pair (funcall predicate (funcall key (cdr pair)))) (return pair)))))
(defun rassoc-if-not (predicate alist &key key)
  "Find the first association whose keyed CDR fails PREDICATE."
  (rassoc-if (complement predicate) alist :key key))
(defun acons (key datum alist)
  "Prepend a fresh (KEY . DATUM) pair to ALIST."
  (cons (cons key datum) alist))
(defun pairlis (keys data &optional alist)
  "Pair corresponding KEYS and DATA and prepend the associations to ALIST."
  (dolist (k keys alist) (push (cons k (car data)) alist) (setq data (cdr data))))

(defun adjoin (item list &key key test test-not)
  "Return LIST if it contains a match for ITEM; otherwise prepend ITEM."
  (if (member (funcall (key-function key) item) list :key key :test test :test-not test-not)
      list
      (cons item list)))

(defun union (l1 l2 &key key test test-not)
  "Return elements represented in either list under the selected key and test."
  (let ((result l2))
    (dolist (x l1 result)
      (unless (member (funcall (key-function key) x) l2 :key key :test test :test-not test-not)
        (push x result)))))
(defun nunion (l1 l2 &rest keys)
  "Return elements represented in either list under the selected key and test. DJOS delegates to UNION."
  (apply #'union l1 l2 keys))
(defun intersection (l1 l2 &key key test test-not)
  "Return elements of L1 with matches in L2."
  (let ((result nil))
    (dolist (x l1 result)
      (when (member (funcall (key-function key) x) l2 :key key :test test :test-not test-not)
        (push x result)))))
(defun nintersection (l1 l2 &rest keys)
  "Return elements of L1 with matches in L2. DJOS delegates to INTERSECTION."
  (apply #'intersection l1 l2 keys))
(defun set-difference (l1 l2 &key key test test-not)
  "Return elements of L1 without matches in L2."
  (let ((result nil))
    (dolist (x l1 result)
      (unless (member (funcall (key-function key) x) l2 :key key :test test :test-not test-not)
        (push x result)))))
(defun nset-difference (l1 l2 &rest keys)
  "Return elements of L1 without matches in L2. DJOS delegates to SET-DIFFERENCE."
  (apply #'set-difference l1 l2 keys))
(defun set-exclusive-or (l1 l2 &key key test test-not)
  "Return elements represented in exactly one of the two lists."
  (append (set-difference l1 l2 :key key :test test :test-not test-not)
          (set-difference l2 l1 :key key :test (if test (lambda (a b) (funcall test b a)) nil)
                                :test-not (if test-not (lambda (a b) (funcall test-not b a)) nil))))
(defun nset-exclusive-or (l1 l2 &rest keys)
  "Return elements represented in exactly one of the two lists. DJOS delegates to SET-EXCLUSIVE-OR."
  (apply #'set-exclusive-or l1 l2 keys))
(defun subsetp (l1 l2 &key key test test-not)
  "Test whether every element of L1 has a match in L2."
  (dolist (x l1 t)
    (unless (member (funcall (key-function key) x) l2 :key key :test test :test-not test-not)
      (return nil))))

(defun subst (new old tree &key key test test-not)
  "Replace matching subtrees of TREE with NEW, comparing OLD to keyed nodes."
  (subst-if new (item-predicate old test test-not) tree :key key))
(defun subst-if (new predicate tree &key key)
  "Substitute NEW for subtrees whose keyed roots satisfy PREDICATE."
  (let ((key (key-function key)))
    (labels ((walk (x)
               (cond ((funcall predicate (funcall key x)) new)
                     ((atom x) x)
                     (t (let ((a (walk (car x))) (d (walk (cdr x))))
                          (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d)))))))
      (walk tree))))
(defun subst-if-not (new predicate tree &key key)
  "Substitute NEW for subtrees whose keyed roots fail PREDICATE."
  (subst-if new (complement predicate) tree :key key))
(defun nsubst (new old tree &key key test test-not)
  "Replace matching subtrees in place, returning NEW if the root matches."
  (nsubst-if new (item-predicate old test test-not) tree :key key))
(defun nsubst-if (new predicate tree &key key)
  "Rewrite both links of retained conses without descending into replacements."
  (let ((key (key-function key)))
    (labels ((walk (x)
               (cond ((funcall predicate (funcall key x)) new)
                     ((atom x) x)
                     (t (rplaca x (walk (car x)))
                        (rplacd x (walk (cdr x)))))))
      (walk tree))))
(defun nsubst-if-not (new predicate tree &key key)
  "Replace subtrees in place where the keyed root fails PREDICATE."
  (nsubst-if new (complement predicate) tree :key key))
(defun sublis (alist tree &key key test test-not)
  "Substitute association values for matching subtrees of TREE."
  (let ((key (key-function key)))
    (labels ((walk (x)
               (let ((pair (assoc (funcall key x) alist :test test :test-not test-not)))
                 (cond (pair (cdr pair))
                       ((atom x) x)
                       (t (let ((a (walk (car x))) (d (walk (cdr x))))
                            (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))))))
      (walk tree))))
(defun nsublis (alist tree &rest keys)
  "Substitute association values for matching subtrees of TREE. DJOS delegates to SUBLIS."
  (apply #'sublis alist tree keys))

(defun tree-equal (a b &key test test-not)
  "Compare the cons structure of A and B and test corresponding leaves."
  (let ((test (sequence-test-function test test-not)))
    (labels ((walk (a b)
               (cond ((and (consp a) (consp b)) (and (walk (car a) (car b)) (walk (cdr a) (cdr b))))
                     ((or (consp a) (consp b)) nil)
                     (t (if (funcall test a b) t nil)))))
      (walk a b))))

(defun plist-end (plist)
  "Reject a dotted property list when traversal reaches a non-NIL atom."
  (unless (null plist) (error 'type-error :datum plist :expected-type 'list)))

(defun getf (plist indicator &optional default)
  "Return the value of the first property EQ to INDICATOR, or DEFAULT."
  (do () ((atom plist) (plist-end plist) default)
    (unless (consp (cdr plist)) (error 'type-error :datum (cdr plist) :expected-type 'cons))
    (when (eq (car plist) indicator) (return (cadr plist)))
    (setq plist (cddr plist))))

(defun get-properties (plist indicators)
  "Return the first matching indicator, its value and the tail beginning at that indicator."
  (do () ((atom plist) (plist-end plist) (values nil nil nil))
    (unless (consp (cdr plist)) (error 'type-error :datum (cdr plist) :expected-type 'cons))
    (when (member (car plist) indicators :test #'eq) (return (values (car plist) (cadr plist) plist)))
    (setq plist (cddr plist))))

(defun putf (plist indicator value)
  "Update the first matching property or prepend a pair; return the new list head."
  (let ((tail plist))
    (do () ((atom tail) (list* indicator value plist))
      (when (eq (car tail) indicator) (rplaca (cdr tail) value) (return plist))
      (setq tail (cddr tail)))))

(defun remove-property (plist indicator)
  "Remove the first matching property and return the new plist and a success flag."
  ;; the new plist and whether something was removed
  (cond ((atom plist) (values plist nil))
        ((eq (car plist) indicator) (values (cddr plist) t))
        (t (let ((tail plist))
             (do () ((atom (cddr tail)) (values plist nil))
               (when (eq (caddr tail) indicator)
                 (rplacd (cdr tail) (cddddr tail))
                 (return (values plist t)))
               (setq tail (cddr tail)))))))

(defun mapcar (function list &rest more)
  "Collect the primary results of calling FUNCTION on corresponding elements up to the shortest list."
  (if (null more)
      (let ((result nil))
        (dolist (x list (nreverse result)) (push (funcall function x) result)))
      (let ((lists (cons list more)) (result nil))
        (do () ((some #'endp lists) (nreverse result))
          (push (apply function (mapcar #'car lists)) result)
          (setq lists (mapcar #'cdr lists))))))

(defun maplist (function list &rest more)
  "Collect results of calling FUNCTION on successive tails of the input lists."
  (let ((lists (cons list more)) (result nil))
    (do () ((some #'endp lists) (nreverse result))
      (push (apply function lists) result)
      (setq lists (mapcar #'cdr lists)))))

(defun mapc (function list &rest more)
  "Call FUNCTION for effect on corresponding elements and return the first list."
  (let ((lists (cons list more)))
    (do () ((some #'endp lists) list)
      (apply function (mapcar #'car lists))
      (setq lists (mapcar #'cdr lists)))))

(defun mapl (function list &rest more)
  "Call FUNCTION for effect on successive tails and return the first list."
  (let ((lists (cons list more)))
    (do () ((some #'endp lists) list)
      (apply function lists)
      (setq lists (mapcar #'cdr lists)))))

(defun mapcan (function list &rest more)
  "Destructively concatenate the lists returned by mapping FUNCTION over corresponding elements."
  (apply #'nconc (apply #'mapcar function list more)))
(defun mapcon (function list &rest more)
  "Destructively concatenate the lists returned by mapping FUNCTION over successive tails."
  (apply #'nconc (apply #'maplist function list more)))

;;; ---- ranges and strides (DJOS extensions, for the runtime's own code): the receiver is called with an index
;;; or an address that goes up by a fixed step, alone or before an element of a list

(defun for-each-in-range (start end receiver &optional (step 1))
  "Call RECEIVER for effect with START, START + STEP and so on while below END; NIL."
  (let next ((index start))
    (when (< index end)
      (funcall receiver index)
      (next (+ index step)))))

(defun map-range (start end receiver &optional (step 1))
  "The list of RECEIVER's values for START, START + STEP and so on while below END."
  (let next ((index start) (values '()))
    (if (< index end)
        (next (+ index step) (cons (funcall receiver index) values))
        (nreverse values))))

(defun for-each-from (start step list receiver)
  "Call RECEIVER for effect with START and LIST's first element, START + STEP and its second, and so on; NIL."
  (let next ((index start) (list list))
    (unless (endp list)
      (funcall receiver index (first list))
      (next (+ index step) (rest list)))))

(defun map-from (start step list receiver)
  "The list of RECEIVER's values for START and LIST's first element, START + STEP and its second, and so on."
  (let next ((index start) (list list) (values '()))
    (if (endp list)
        (nreverse values)
        (next (+ index step) (rest list) (cons (funcall receiver index (first list)) values)))))

;;; ---- folds (a DJOS extension; the host has the same in named-let.lisp)

(defun fold-left (function initial list &rest lists)
  "Collapses the lists from the left: FUNCTION is called with the state so far and the next element
of each list, (FUNCTION STATE ITEM1 ... ITEMN), starting from INITIAL, and its value is the next
state; the last state is returned, INITIAL for an empty list.  Stops at the end of the shortest list.
The state comes first, as INITIAL comes before the lists."
  (if (endp lists)
      (let next ((state initial) (list list))
        (if (endp list) state (next (funcall function state (first list)) (rest list))))
      (let next ((state initial) (lists (cons list lists)))
        (if (some #'endp lists)
            state
            (next (apply function state (mapcar #'first lists)) (mapcar #'rest lists))))))

(defun fold-right (function list &rest lists-and-final)
  "(FOLD-RIGHT FUNCTION LIST1 ... LISTN FINAL): collapses the lists from the right, (FUNCTION ITEM1
... ITEMN STATE) with the state so far last, starting from FINAL, and returns the last state.  The
elements of each list are taken up to the length of the shortest.  The state comes last, as FINAL
comes after the lists.  Runs in constant stack (on reversed copies of the lists)."
  (let ((lists (cons list (butlast lists-and-final)))
        (final (first (last lists-and-final))))
    (if (endp lists-and-final)
        (error "FOLD-RIGHT needs a list and a final value.")
        (if (endp (rest lists))
            (fold-left (lambda (state item) (funcall function item state)) final (reverse list))
            (let ((count (fold-left (lambda (n items) (min n (length items)))
                                    (length list) (rest lists))))
              (apply #'fold-left
                     (lambda (state &rest items) (apply function (append items (list state))))
                     final
                     (mapcar (lambda (l) (reverse (subseq l 0 count))) lists)))))))
