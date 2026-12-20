;;; -*- mode: lisp; -*-
;;; Sequences (CLHS 17). Scan vectors by index and lists by their successive tails.

(in-package "DJOS-SYSTEM")

(defun check-sequence (s)
  "Return S if it is a list or vector, otherwise signal a sequence type error."
  (if (or (listp s) (vectorp s)) s (error 'type-error :datum s :expected-type 'sequence)))

(defun length (s)
  "Count the elements of S, using the active length for vectors with fill pointers."
  (cond ((listp s) (let ((n 0))
                     (do () ((null s) n)
                       (if (consp s)
                           (setq n (+ n 1) s (cdr s))
                           (error 'type-error :datum s :expected-type 'list)))))
        ((simple-vector-p s) (%vector-length s))
        ((simple-string-representation? s) (%string-length s))
        ((and (array-header? s) (rank-one? s))
         (or (array-header/fill-pointer s) (car (array-header/dimensions s))))
        (t (error 'type-error :datum s :expected-type 'sequence))))

(defun elt (s i)
  "Return element I of S using zero-based indexing within its active length."
  (cond ((listp s)
         (let ((tail (nthcdr i s)))
           (if (consp tail) (car tail) (error 'type-error :datum i :expected-type `(integer 0 (,(length s)))))))
        (t (unless (and (integerp i) (>= i 0) (< i (length s)))
             (error 'type-error :datum i :expected-type `(integer 0 (,(length s)))))
           (row-major-aref s i))))

(defun setelt (s i v)
  "Replace element I of S with V, respecting any fill pointer, and return V."
  (if (listp s)
      (let ((tail (nthcdr i s)))
        (if (consp tail) (rplaca tail v) (error 'type-error :datum i :expected-type `(integer 0 (,(length s)))))
        v)
      (progn (unless (and (integerp i) (>= i 0) (< i (length s)))
               (error 'type-error :datum i :expected-type `(integer 0 (,(length s)))))
             (setf (row-major-aref s i) v))))
(defun (setf elt) (v s i)
  "Store and return V at active sequence index I of S."
  (setelt s i v))

(defun bounds (s start end)
  "Check that START and END delimit a valid range in S and return both, replacing NIL END by the length."
  (let ((n (length s)))
    (let ((end (or end n)))
      (unless (and (integerp end) (<= 0 end n))
        (error 'type-error :datum end :expected-type `(or null (integer 0 ,n))))
      (unless (and (integerp start) (<= 0 start end n))
        (error 'type-error :datum start :expected-type `(integer 0 ,end)))
      (unless (<= end n) (error 'type-error :datum end :expected-type `(integer 0 ,n)))
      (values start end))))

(defun seq-list (s &optional (start 0) end)
  "A fresh list of the elements of S from START below END."
  (multiple-value-bind (start end) (bounds s start end)
    (if (listp s)
        (let ((result nil) (tail (nthcdr start s)))
          (dotimes (i (- end start) (nreverse result)) (push (car tail) result) (setq tail (cdr tail))))
        (let ((result nil))
          (do ((i (- end 1) (- i 1))) ((< i start) result) (push (row-major-aref s i) result))))))

(defun sequence-like (s list)
  "A sequence of the same kind as S with the elements of LIST."
  (cond ((listp s) list)
        ((stringp s) (string-from-list list (array-element-type s)))
        ((bit-vector-p s) (make-array (length list) :element-type 'bit :initial-contents list))
        ;; a specialised vector gives one of the same element type
        ((not (eq (array-element-type s) t)) (make-array (length list) :element-type (array-element-type s) :initial-contents list))
        (t (let ((r (%make-vector (length list))) (i 0))
             (dolist (x list r) (%svset r i x) (setq i (+ i 1)))))))

(defun cdr-safe (x)
  "Return the tail of a cons, or NIL for any atom."
  (and (consp x) (cdr x)))

(defun string-from-list (list element-type)
  "Copy the characters of LIST into a simple string with base or full character storage."
  ;; a simple string of ELEMENT-TYPE (BASE-CHAR or CHARACTER) holding the characters of LIST
  (let ((r (new-string (length list) (if (eq element-type 'base-char) 'base-char 'character))) (i 0))
    (dolist (c list r) (%set-schar r i c) (setq i (+ i 1)))))

(defun make-sequence-of-type (type list)
  "Build a sequence from LIST according to TYPE, expanding user-defined types but not enforcing length constraints."
  (let ((head (if (consp type) (car type) type)))
    (cond ((member head '(list cons null)) list)
          ((member head '(string simple-string)) (string-from-list list 'character))
          ((member head '(base-string simple-base-string)) (string-from-list list 'base-char))
          ((member head '(bit-vector simple-bit-vector))
           (make-array (length list) :element-type 'bit :initial-contents list))
          ((member head '(vector simple-vector array simple-array))
           (let* ((element (if (eq head 'simple-vector) t (and (consp type) (cdr type) (second type))))
                  (upgraded (if (or (null (cdr-safe type)) (eq element '*)) t (upgrade-element-type element))))
             (cond ((eq upgraded t) (sequence-like #() list))
                   ((character-type? upgraded) (string-from-list list upgraded))
                   (t (make-array (length list) :element-type upgraded :initial-contents list)))))
          ((eq head 'sequence) list)
          (t (let ((expander (type-expander head)))
               (if expander
                   (make-sequence-of-type (apply expander (if (consp type) (cdr type) nil)) list)
                   (error 'type-error :datum type :expected-type '(satisfies sequence-type?))))))))

(defun sequence-type? (type)
  "Ask whether TYPE is a subtype of SEQUENCE."
  (subtypep type 'sequence))

(defun make-sequence (type size &key (initial-element nil initial-element-p))
  "Create a sequence of SIZE elements and verify that the result satisfies TYPE, including its length constraints."
  ;; TYPE may be a class (named by its name); the result must be of TYPE, length included
  (let* ((type (if (or (symbolp type) (consp type)) type (%class-name type)))
         (result (make-sequence-of-type type (make-list size :initial-element
                                                         (if initial-element-p initial-element
                                                             (sequence-default-element type))))))
    (unless (typep result type)
      (error 'type-error :datum result :expected-type type))
    result))

(defun sequence-default-element (type)
  "Choose an initial value for TYPE: character code zero, numeric zero or NIL as appropriate."
  ;; an element a fresh sequence of TYPE can hold: 0 in a numeric vector, code 0 in a string
  (when (member (if (consp type) (car type) type) '(bit-vector simple-bit-vector)) (return-from sequence-default-element 0))
  (let ((empty (make-sequence-of-type type nil)))
    (if (vectorp empty)
        (let ((element-type (array-element-type empty)))
          (cond ((eq element-type t) nil)
                ((member element-type '(character base-char)) (code-char 0))
                (t 0)))
        nil)))

(defun check-unique-element-type (type)
  "Signal an error if the vector alternatives in an OR type imply different upgraded element types."
  (let ((element-types '()))
    (dolist (alternative (cdr type))
      (let ((r (ignore-errors (make-sequence-of-type alternative '()))))
        (when (vectorp r) (pushnew (array-element-type r) element-types :test #'equal))))
    (when (cdr element-types)
      (error 'simple-error :format-control "The element type of ~S is not determined." :format-arguments (list type)))))

(defun sequence-result (type list)
  "Convert LIST to the requested result TYPE, checking union alternatives and the final sequence type."
  ;; the result of CONCATENATE, MERGE or MAP: a sequence of TYPE, length included
  (let* ((type (if (or (symbolp type) (consp type)) type (%class-name type)))
         (result (if (and (consp type) (eq (car type) 'or))
                     ;; the first alternative that can hold the elements; vector alternatives
                     ;; with different element types leave the result's element type unknown
                     (dolist (alternative (progn (check-unique-element-type type) (cdr type)) list)
                       (let ((r (ignore-errors (make-sequence-of-type alternative list))))
                         (when (and r (typep r type)) (return r))))
                     (make-sequence-of-type type list))))
    (unless (typep result type)
      (error 'type-error :datum result :expected-type type))
    result))

(defun subseq (s start &optional end)
  "Copy the elements of S from START up to but excluding END, defaulting to the active length."
  (if (listp s)
      (seq-list s start end)
      (multiple-value-bind (start end) (bounds s start end)
        (let ((n (- end start)) (type (array-element-type s)))
          (replace (if (stringp s) (new-string n type) (make-array n :element-type type))
                   s :start2 start :end2 end)))))

(defun (setf subseq) (new s start &optional end)
  "Copy NEW into the selected range of S until either runs out, then return NEW."
  (replace s new :start1 start :end1 end)
  new)

(defun copy-seq (s)
  "Make a shallow copy of the active elements of S in their original order."
  (subseq s 0))

(defun reverse (s)
  "Return the elements of S in reverse order without modifying S."
  (if (listp s) (reverse-list s) (sequence-like s (reverse-list (seq-list s)))))

(defun nreverse (s)
  "Reverse S destructively by relinking list cells or swapping vector elements. Return the reversed sequence."
  (if (listp s)
      (let ((result nil))
        (do () ((null s) result)
          (let ((next (cdr s))) (rplacd s result) (setq result s s next))))
      (let ((n (length s)))
        (dotimes (i (floor n 2) s)
          (let ((tmp (row-major-aref s i)))
            (setf (row-major-aref s i) (row-major-aref s (- n i 1)))
            (setf (row-major-aref s (- n i 1)) tmp))))))

(defun concatenate (type &rest sequences)
  "Join the elements of SEQUENCES in order into a sequence of the specified result TYPE."
  ;; SEQUENCE alone names no particular kind of result
  (when (eq type 'sequence) (error 'simple-type-error :datum type :expected-type '(or list vector)
                                   :format-control "~S is not a specific sequence type." :format-arguments (list type)))
  (sequence-result type (apply #'append (mapcar #'seq-list sequences))))

(defun scan-one-sequence (function sequence mode)
  "Walk a single sequence without building argument lists. SOME returns the first true
primary value, EVERY stops on false, and MAP with result type NIL discards all values."
  (let ((end (unless (listp sequence) (length sequence))))
    (let next ((tail (unless end sequence)) (i 0))
      (if (if end (= i end) (endp tail))
          (eq mode :every)
          (let ((value (funcall function (if end (row-major-aref sequence i) (car tail)))))
            (cond ((and (eq mode :some) value) value)
                  ((and (eq mode :every) (not value)) nil)
                  (t (next (cdr tail) (1+ i)))))))))

(defun map (type function sequence &rest more)
  "Apply FUNCTION to corresponding elements through the shortest input, collecting results as TYPE or discarding them for NIL."
  (if (and (null type) (null more))
      (scan-one-sequence function sequence :map)
      (let* ((lists (mapcar #'seq-list (cons sequence more)))
             (result (apply #'mapcar function lists)))
        (if type (sequence-result type result) nil))))

(defun map-into (target function &rest sequences)
  "Store successive results of FUNCTION up to TARGET's capacity or the shortest input and update any fill pointer."
  (let* ((lists (mapcar #'seq-list sequences))
         (n (if (and (vectorp target) (array-has-fill-pointer-p target))
                (array-dimension target 0)
                (length target))))
    (let ((count 0) (tail (and (listp target) target)))
      (dotimes (i n)
        (when (some-end? lists) (return))
        (let ((value (apply function (mapcar #'car lists))))
          (if tail
              (progn (rplaca tail value) (setq tail (cdr tail)))
              (setf (row-major-aref target i) value)))
        (setq count (+ count 1))
        (setq lists (mapcar #'cdr lists)))
      ;; a fill pointer ends up after the last element stored (CLHS MAP-INTO)
      (when (and (vectorp target) (array-has-fill-pointer-p target))
        (setf (fill-pointer target) count)))
    target))

(defun some (predicate sequence &rest more)
  "Return the first non-NIL primary result of PREDICATE on corresponding elements, or NIL."
  (if (null more)
      (scan-one-sequence predicate sequence :some)
      (let ((lists (mapcar #'seq-list (cons sequence more))))
        (do () ((some-end? lists) nil)
          (let ((v (apply predicate (mapcar #'car lists)))) (when v (return v)))
          (setq lists (mapcar #'cdr lists))))))
(defun some-end? (lists)
  "Test whether any of the parallel input lists has been exhausted."
  (dolist (l lists nil) (when (endp l) (return t))))
(defun every (predicate sequence &rest more)
  "Test whether PREDICATE holds for every tuple of corresponding elements through the shortest input."
  (if (null more)
      (scan-one-sequence predicate sequence :every)
      (let ((lists (mapcar #'seq-list (cons sequence more))))
        (do () ((some-end? lists) t)
          (unless (apply predicate (mapcar #'car lists)) (return nil))
          (setq lists (mapcar #'cdr lists))))))
(defun notany (predicate sequence &rest more)
  "Test whether PREDICATE fails for every tuple of corresponding elements."
  (not (apply #'some predicate sequence more)))
(defun notevery (predicate sequence &rest more)
  "Test whether PREDICATE fails for at least one tuple of corresponding elements."
  (not (apply #'every predicate sequence more)))

(defun reduce (function sequence &key key from-end (start 0) end (initial-value nil initial-value-p))
  "Combine keyed elements in the selected range with FUNCTION, folding from the right when FROM-END is true."
  (let* ((key (key-function key))
         (items (mapcar key (seq-list sequence start end))))
    (when from-end (setq items (nreverse items)))
    (cond ((null items) (if initial-value-p initial-value (funcall function)))
          (t (let ((acc (if initial-value-p initial-value (pop items))))
               (dolist (x items acc)
                 (setq acc (if from-end (funcall function x acc) (funcall function acc x)))))))))

;;; Searching and selecting elements

(defun scan-matches (predicate sequence start end key from-end mode &optional limit)
  "Visit elements in predicate order. Return the first matching element or position, the
count, or up to LIMIT matching indices in ascending order for a forward editing pass."
  (let* ((key (and key (key-function key)))
         (list? (listp sequence))
         (octets (and (not list?) (%octet-data sequence)))
         (end (unless (and list? (not from-end) (eql start 0) (null end))
                (nth-value 1 (bounds sequence start end))))
         (step (if from-end -1 1)))
    (let next ((tail (and list? (if from-end
                                    (nreverse (seq-list sequence start end))
                                    (nthcdr start sequence))))
               (i (if from-end (1- end) start)) (matches 0) (indices nil))
      (if (or (and limit (>= matches limit))
              (cond (from-end (< i start)) (end (>= i end)) (t (endp tail))))
          (case mode
            (:count matches)
            (:indices (if from-end indices (nreverse indices))))
          (let ((x (cond (list? (car tail))
                         (octets (%octet-ref octets i))
                         (t (row-major-aref sequence i)))))
            (cond ((not (funcall predicate (if key (funcall key x) x)))
                   (next (cdr tail) (+ i step) matches indices))
                  ((eq mode :find) x)
                  ((eq mode :position) i)
                  (t (next (cdr tail) (+ i step) (1+ matches)
                           (if (eq mode :indices) (cons i indices) indices)))))))))

(defun item-predicate (item test test-not)
  "Build a unary predicate comparing ITEM with its argument using TEST or the complement of TEST-NOT."
  (let ((test (sequence-test-function test test-not))) (lambda (x) (funcall test item x))))

(defun find-if (predicate sequence &key key from-end (start 0) end)
  "Return the first element in search order whose key satisfies PREDICATE, or NIL."
  (scan-matches predicate sequence start end key from-end :find))
(defun find-if-not (predicate sequence &rest keys)
  "Return the first element in search order whose key fails PREDICATE, or NIL."
  (apply #'find-if (complement predicate) sequence keys))
(defun find (item sequence &key key test test-not from-end (start 0) end)
  "Return the first matching element for ITEM, or the last with FROM-END, or NIL if none matches."
  (find-if (item-predicate item test test-not) sequence :key key :from-end from-end :start start :end end))

(defun position-if (predicate sequence &key key from-end (start 0) end)
  "Return the index of the first element in search order whose key satisfies PREDICATE, or NIL."
  (scan-matches predicate sequence start end key from-end :position))
(defun position-if-not (predicate sequence &rest keys)
  "Return the index of the first element in search order whose key fails PREDICATE, or NIL."
  (apply #'position-if (complement predicate) sequence keys))
(defun position (item sequence &key key test test-not from-end (start 0) end)
  "Return the first index matching ITEM, the last with FROM-END, or NIL if absent."
  (position-if (item-predicate item test test-not) sequence :key key :from-end from-end :start start :end end))

(defun count-if (predicate sequence &key key from-end (start 0) end)
  "Count elements in the specified range whose keys satisfy PREDICATE."
  (scan-matches predicate sequence start end key from-end :count))
(defun count-if-not (predicate sequence &rest keys)
  "Count elements in the specified range whose keys fail PREDICATE."
  (apply #'count-if (complement predicate) sequence keys))
(defun count (item sequence &key key test test-not from-end (start 0) end)
  "Count matches for ITEM among the keyed elements in the selected range."
  (count-if (item-predicate item test test-not) sequence :key key :from-end from-end :start start :end end))

(defun remove-if (predicate sequence &key key from-end (start 0) end count)
  "Omit up to COUNT elements satisfying PREDICATE, choosing matches from the right with FROM-END."
  (let ((indices (scan-matches predicate sequence start end key from-end :indices count)) (i 0) (result nil))
    (if (null indices)
        sequence
        (progn
          (dolist (x (if (listp sequence) sequence (seq-list sequence)))
            (if (eql i (car indices)) (pop indices) (push x result))
            (setq i (+ i 1)))
          (sequence-like sequence (nreverse result))))))
(defun remove-if-not (predicate sequence &rest keys)
  "Omit selected elements whose keys fail PREDICATE, preserving the order of those retained."
  (apply #'remove-if (complement predicate) sequence keys))
(defun remove (item sequence &key key test test-not from-end (start 0) end count)
  "Return SEQUENCE without the selected matches for ITEM, honoring COUNT and search direction."
  (remove-if (item-predicate item test test-not) sequence :key key :from-end from-end :start start :end end :count count))
(defun delete-if (predicate sequence &rest keys)
  "Return SEQUENCE without elements selected by PREDICATE. This implementation uses REMOVE-IF."
  (apply #'remove-if predicate sequence keys))
(defun delete-if-not (predicate sequence &rest keys)
  "Omit elements failing PREDICATE using REMOVE-IF-NOT rather than modifying the input."
  (apply #'remove-if-not predicate sequence keys))
(defun delete (item sequence &rest keys)
  "Return the result of removing the selected occurrences of ITEM without modifying SEQUENCE."
  (apply #'remove item sequence keys))

(defun substitute-if (new predicate sequence &key key from-end (start 0) end count)
  "Build a sequence with NEW in place of up to COUNT elements selected by PREDICATE."
  (let ((indices (scan-matches predicate sequence start end key from-end :indices count)) (i 0) (result nil))
    (dolist (x (if (listp sequence) sequence (seq-list sequence)))
      (push (if (eql i (car indices)) (progn (pop indices) new) x) result)
      (setq i (+ i 1)))
    (sequence-like sequence (nreverse result))))
(defun substitute-if-not (new predicate sequence &rest keys)
  "Copy SEQUENCE with NEW in place of the selected elements failing PREDICATE."
  (apply #'substitute-if new (complement predicate) sequence keys))
(defun substitute (new old sequence &key key test test-not from-end (start 0) end count)
  "Return a sequence with selected matches for OLD replaced by NEW, leaving the input unchanged."
  (substitute-if new (item-predicate old test test-not) sequence :key key :from-end from-end :start start :end end :count count))
(defun nsubstitute-if (new predicate sequence &key key from-end (start 0) end count)
  "Replace elements selected by PREDICATE with NEW in place and return SEQUENCE."
  (let ((indices (scan-matches predicate sequence start end key from-end :indices count)))
    (if (listp sequence)
        (let next ((tail sequence) (at 0) (remaining indices))
          (when remaining
            (let ((cell (nthcdr (- (car remaining) at) tail)))
              (rplaca cell new)
              (next cell (car remaining) (cdr remaining)))))
        (dolist (i indices) (setf (row-major-aref sequence i) new))))
  sequence)
(defun nsubstitute-if-not (new predicate sequence &rest keys)
  "Store NEW in place of selected elements failing PREDICATE and return SEQUENCE."
  (apply #'nsubstitute-if new (complement predicate) sequence keys))
(defun nsubstitute (new old sequence &key key test test-not from-end (start 0) end count)
  "Replace selected occurrences of OLD by NEW in place and return SEQUENCE."
  (nsubstitute-if new (item-predicate old test test-not) sequence :key key :from-end from-end :start start :end end :count count))

(defun remove-duplicates (sequence &key key test test-not from-end (start 0) end)
  "Keep the last representative of each matching group in the range, or the first with FROM-END."
  (let* ((key (key-function key)) (test (sequence-test-function test test-not))
         (all (seq-list sequence))
         (before (subseq all 0 start))
         (middle (seq-list sequence start end))
         (after (nthcdr (+ start (length middle)) all))
         (kept nil))
    (if from-end
        (dolist (x middle) (unless (member (funcall key x) kept :key key :test test) (push x kept)))
        (do ((tail middle (cdr tail))) ((atom tail))
          (unless (member (funcall key (car tail)) (cdr tail) :key key :test test) (push (car tail) kept))))
    (sequence-like sequence (append before (nreverse kept) after))))
(defun delete-duplicates (sequence &rest keys)
  "Return the result of REMOVE-DUPLICATES without modifying SEQUENCE."
  (apply #'remove-duplicates sequence keys))

(defun fill (sequence item &key (start 0) end)
  "Set every element from START below END to ITEM and return SEQUENCE."
  (multiple-value-bind (start end) (bounds sequence start end)
    (if (listp sequence)
        (let next ((tail (nthcdr start sequence)) (i start))
          (when (< i end)
            (rplaca tail item)
            (next (cdr tail) (1+ i))))
        (dotimes (i (- end start)) (setf (row-major-aref sequence (+ start i)) item)))
    sequence))

(defun replace (target source &key (start1 0) end1 (start2 0) end2)
  "Copy between the selected ranges until either ends, preserving source values on self-overlap. Return TARGET."
  (if (and (vectorp target) (vectorp source))
      ;; vector to vector by index, without a list of the source; byte arrays through their octet
      ;; vectors.  Overlapping regions of one object copy backwards, as if the source were copied first.
      (multiple-value-bind (start1 end1) (bounds target start1 end1)
        (multiple-value-bind (start2 end2) (bounds source start2 end2)
          (let* ((n (min (- end1 start1) (- end2 start2)))
                 (to (%octet-data target)) (from (%octet-data source))
                 (backward (and (eq target source) (> start1 start2)))
                 ;; strings: through their character data, when every character fits the target's
                 (to-chars (and (not to) (%string-data target)))
                 (from-chars (and to-chars (%string-data source)))
                 (chars (and from-chars (or (simple-character-string? to-chars) (simple-base-string? from-chars)))))
            (cond ((and chars backward)
                   (do ((k (- n 1) (- k 1))) ((< k 0)) (%set-schar to-chars (+ start1 k) (schar from-chars (+ start2 k)))))
                  (chars
                   (dotimes (k n) (%set-schar to-chars (+ start1 k) (schar from-chars (+ start2 k)))))
                  ((and to from backward)
                   (do ((k (- n 1) (- k 1))) ((< k 0)) (%octet-set to (+ start1 k) (%octet-ref from (+ start2 k)))))
                  ((and to from)
                   (%lap ((:rdi to) (:rsi from) (:rax start1 :raw) (:rdx start2 :raw) (:rcx n :raw))
                       nil
                     (lea :rdi (@ (+ :rdi :rax #.(- 16 djos-constants:+other-lowtag+))))
                     (lea :rsi (@ (+ :rsi :rdx #.(- 16 djos-constants:+other-lowtag+))))
                     (rep (movs :byte))))
                  (backward
                   (do ((k (- n 1) (- k 1))) ((< k 0)) (setf (aref target (+ start1 k)) (aref source (+ start2 k)))))
                  (t (dotimes (k n) (setf (aref target (+ start1 k)) (aref source (+ start2 k))))))
            target)))
      (multiple-value-bind (start1 end1) (bounds target start1 end1)
        (multiple-value-bind (start2 end2) (bounds source start2 end2)
          (let* ((n (min (- end1 start1) (- end2 start2)))
                 (items (seq-list source start2 (+ start2 n))))
            (if (listp target)
                (let next ((tail (nthcdr start1 target)) (rest items))
                  (when rest
                    (rplaca tail (car rest))
                    (next (cdr tail) (cdr rest))))
                (dotimes (i n) (setf (row-major-aref target (+ start1 i)) (pop items))))
            target)))))

(defun mismatch (s1 s2 &key from-end test test-not key (start1 0) end1 (start2 0) end2)
  "Return the first differing index in S1, or the end of the unmatched prefix with FROM-END. Return NIL on equality."
  (let* ((test (sequence-test-function test test-not)) (key (key-function key))
         (l1 (seq-list s1 start1 end1)) (l2 (seq-list s2 start2 end2)))
    (if from-end
        (let ((r1 (reverse l1)) (r2 (reverse l2)) (i (+ start1 (length l1))))
          (do () ((and (null r1) (null r2)) nil)
            (when (or (null r1) (null r2) (not (funcall test (funcall key (car r1)) (funcall key (car r2)))))
              (return i))
            (setq r1 (cdr r1) r2 (cdr r2) i (- i 1))))
        (let ((i start1))
          (do () ((and (null l1) (null l2)) nil)
            (when (or (null l1) (null l2) (not (funcall test (funcall key (car l1)) (funcall key (car l2)))))
              (return i))
            (setq l1 (cdr l1) l2 (cdr l2) i (+ i 1)))))))

(defun search (s1 s2 &key from-end test test-not key (start1 0) end1 (start2 0) end2)
  "Return the start index in S2 of the first matching S1 range, the last with FROM-END, or NIL if absent."
  (let* ((test (sequence-test-function test test-not)) (key (key-function key))
         (pattern (mapcar key (seq-list s1 start1 end1)))
         (text (mapcar key (seq-list s2 start2 end2)))
         (n (length pattern)))
    (let next ((text text) (i start2) (found nil))
      (let ((p pattern) (tail text) (ok t))
        (dotimes (k n) (when (or (null tail) (not (funcall test (car p) (car tail)))) (setq ok nil) (return))
          (setq p (cdr p) tail (cdr tail)))
        (let ((found (if ok i found)))
          (cond ((and ok (not from-end)) found)
                ((null text) found)
                (t (next (cdr text) (+ i 1) found))))))))

(defun merge-lists (a b predicate key)
  "Merge sorted lists A and B by keyed comparison, taking ties from A and sharing the unconsumed tail."
  (let ((result nil))
    (do () ((null a) (nreconc result b))
      (cond ((null b) (return (nreconc result a)))
            ((funcall predicate (funcall key (car b)) (funcall key (car a))) (push (pop b) result))
            (t (push (pop a) result))))))

(defun merge-sort (list predicate key)
  "Stably sort LIST by recursively splitting it and merging halves with PREDICATE applied to keys."
  (let ((n (length list)))
    (if (<= n 1)
        list
        (let* ((half (floor n 2))
               (a (merge-sort (subseq list 0 half) predicate key))
               (b (merge-sort (nthcdr half list) predicate key)))
          (merge-lists a b predicate key)))))

(defun stable-sort (sequence predicate &key key)
  "Order SEQUENCE by keyed comparisons, preserving ties. Return a sorted list or write back to the input vector."
  (let ((sorted (merge-sort (seq-list sequence) predicate (key-function key))))
    (if (listp sequence)
        sorted
        (progn (replace sequence sorted) sequence))))
(defun sort (sequence predicate &key key)
  "Sort SEQUENCE by PREDICATE on keys using the stable merge sort implementation."
  (stable-sort sequence predicate :key key))

(defun merge (type a b predicate &key key)
  "Stably combine sorted sequences A and B into TYPE, preferring elements of A on ties."
  (sequence-result type (merge-lists (seq-list a) (seq-list b) predicate (key-function key))))

(defun complement (function)
  "Return a function that passes its arguments to FUNCTION and negates its primary result."
  (lambda (&rest arguments) (not (apply function arguments))))
(defun constantly (value)
  "Return a function that accepts any arguments and always returns VALUE."
  (lambda (&rest arguments) (declare (ignore arguments)) value))
