;;; -*- mode: lisp; -*-
;;;; OLE property sets of Win32 programs (D167): the property set stream (MS-OLEPS) as Windows writes it,
;;;; IPropertySetStorage on every DJOS storage, IPropertyStorage and their enumerators, PROPVARIANTs and BSTRs.

(in-package "DJOS-SYSTEM")

(defconstant +w-property-os-version+ #x0002000A
  "The system a property set says wrote it, as Windows 10 and 11 do: version 10.0 on platform 2 (NT).")
(defconstant +w-property-unicode+ 1200 "The code page of a Unicode property set.")
(defconstant +w-property-behavior+ #x80000003 "PID_BEHAVIOR: a case-sensitive set's names.")
(defconstant +w-property-locale+ #x80000000 "PID_LOCALE.")

(defparameter +w-variant-sizes+
  '((2 . 2) (3 . 4) (4 . 4) (5 . 8) (6 . 8) (7 . 8) (10 . 4) (11 . 2) (16 . 1) (17 . 1) (18 . 2) (19 . 4) (20 . 8)
    (21 . 8) (22 . 4) (23 . 4) (64 . 8) (72 . 16) (14 . 16))
  "The VARTYPEs of a fixed size and their bytes: I2 I4 R4 R8 CY DATE ERROR BOOL I1 UI1 UI2 UI4 I8 UI8 INT UINT
FILETIME CLSID DECIMAL (its first two bytes, where a PROPVARIANT keeps its type, written as zeros).")

(defparameter +w-array-types+ '(2 3 4 5 6 7 8 10 11 12 14 16 17 18 19 22 23)
  "The VARTYPEs a VT_ARRAY (a SAFEARRAY) may hold in a property set.")

(defparameter +w-indirect-types+ '(66 67 68 69 73)
  "VT_STREAM, VT_STORAGE, VT_STREAMED_OBJECT, VT_STORED_OBJECT and VT_VERSIONED_STREAM: a non-simple set's
properties whose value is the name of an element beside its CONTENTS stream (\"propN\"), which holds the data
(a versioned stream's GUID before the name).")

(defun w-indirect-name (value)
  "The element name a kept stream or storage property VALUE names: (type . name), or (73 guid . name)."
  (if (= (car value) 73) (cddr value) (cdr value)))

(defun w-indirect-pointer (value)
  "The interface a program's stream or storage property VALUE gives: (type :object . interface), or
(73 :versioned guid . stream)."
  (if (eq (cadr value) :versioned) (cdddr value) (cddr value)))

(defun w-indirect-stream? (type)
  "Whether the indirect property TYPE is a stream (VT_STREAM, VT_STREAMED_OBJECT, VT_VERSIONED_STREAM)."
  (member type '(66 68 73)))

(defun w-variant-refusal (type)
  "What WriteMultiple answers for a value of the VARTYPE TYPE DJOS does not keep, as Windows answers:
ERROR_NOT_SUPPORTED's HRESULT for VT_UNKNOWN and an array of VT_UNKNOWN, VT_DISPATCH or VT_RECORD,
ERROR_INVALID_DATA's for VT_DISPATCH, else STG_E_INVALIDPARAMETER."
  (cond ((= type 13) #x80070032)
        ((= type 9) #x8007000D)
        ((and (= (logand type #xF000) #x2000) (member (logand type #xFFF) '(9 13 36))) #x80070032)
        (t #x80030057)))

(defparameter +w-vector-types+ '(2 3 4 5 6 7 10 11 12 16 17 18 19 20 21 30 31 8 64 71 72)
  "The VARTYPEs a VT_VECTOR may hold (VT_VARIANT 12 only so).")

(defparameter +w-property-set-names+
  '(("F29F85E0-4FF9-1068-AB91-08002B27B3D9" . "SummaryInformation")
    ("D5CDD502-2E9C-101B-9397-08002B2CF9AE" . "DocumentSummaryInformation")
    ("D5CDD505-2E9C-101B-9397-08002B2CF9AE" . "DocumentSummaryInformation"))
  "The property sets whose element names are words: the summary information, the document's, and its user-defined
properties, which live in the document's stream as its second section.")

;;; ---- property sets in Lisp

(defstruct (w-property-set (:conc-name w-property-set/) (:constructor make-w-property-set (fmtid)) (:copier nil))
  "A property set (D167): its FMTID and CLSID (16 bytes each), CODEPAGE (1200 for Unicode), LOCALE, whether its
names are CASE-SENSITIVE?, its PROPERTIES, (id . value), its NAMES, (id . name) in their order, and the ORDER of the
IDs its section lists (CAPACITY the pairs its table has room for), as Windows adds them: a new set's code page and locale (behaviour first in a case-sensitive
one), then at each WriteMultiple the dictionary when it names a property first, the code page and locale when the
set lacks them (the user-defined properties start with none), then new properties.  A value is (vartype . data):
octets for a fixed size, a string of UTF-16 units for a string, octets for a BLOB, (format . octets) for a CF, a list
of the elements' data for a VT_VECTOR (each a value for VT_VARIANT)."
  (fmtid nil :read-only t) (clsid (w-byte-array 16)) (codepage +w-property-unicode+) (locale #x409)
  (case-sensitive? nil) (properties '()) (names '()) (order '()) (capacity 0))

(defun w-property-set-copy (set)
  "A copy of SET whose lists may change apart from SET's (values are never changed in place)."
  (let ((copy (make-w-property-set (w-property-set/fmtid set))))
    (setf (w-property-set/clsid copy) (copy-seq (w-property-set/clsid set))
          (w-property-set/codepage copy) (w-property-set/codepage set)
          (w-property-set/locale copy) (w-property-set/locale set)
          (w-property-set/case-sensitive? copy) (w-property-set/case-sensitive? set)
          (w-property-set/properties copy) (copy-alist (w-property-set/properties set))
          (w-property-set/names copy) (copy-alist (w-property-set/names set))
          (w-property-set/order copy) (copy-list (w-property-set/order set)))
    copy))

(defun w-guid-octets (string)
  "The 16 bytes of the GUID STRING (8-4-4-4-12 hexadecimal digits), as W-GUID reads them."
  (let ((digits (remove #\- string)) (octets (w-byte-array 16)))
    (flet ((field (start length) (parse-integer digits :start start :end (+ start length) :radix 16)))
      (put-u32 octets 0 (field 0 8))
      (setf (aref octets 4) (ldb (byte 8 0) (field 8 4)) (aref octets 5) (ldb (byte 8 8) (field 8 4))
            (aref octets 6) (ldb (byte 8 0) (field 12 4)) (aref octets 7) (ldb (byte 8 8) (field 12 4)))
      (dotimes (k 8 octets) (setf (aref octets (+ 8 k)) (field (+ 16 (* 2 k)) 2))))))

(defun w-octets-guid (octets)
  "The GUID string of 16 OCTETS (W-GUID's form)."
  (format nil "~8,'0X-~4,'0X-~4,'0X-~2,'0X~2,'0X-~{~2,'0X~}" (little-endian-u32 octets 0) (u16 octets 4) (u16 octets 6)
          (aref octets 8) (aref octets 9) (coerce (subseq octets 10 16) 'list)))

(defun w-property-set-name (fmtid)
  "The element name of the property set FMTID (16 bytes) without its leading code 5: a word for the summary sets,
else the FMTID's 128 bits five at a time in a-z0-5, a character starting a byte capitalised, as Windows names it."
  (or (cdr (assoc (w-octets-guid fmtid) +w-property-set-names+ :test #'string=))
      (let ((alphabet "abcdefghijklmnopqrstuvwxyz012345") (out (make-string-output-stream)))
        (let next ((at 0) (left 8))
          (when (< at 16)
            (let ((bits (ash (aref fmtid at) (- left 8))))
              (if (>= left 5)
                  (let ((c (char alphabet (logand bits 31))))
                    (write-char (if (and (= left 8) (alpha-char-p c)) (char-upcase c) c) out)
                    (if (= left 5) (next (+ at 1) 8) (next at (- left 5))))
                  (let ((bits (if (< (+ at 1) 16) (logior bits (ash (aref fmtid (+ at 1)) left)) bits)))
                    (write-char (char alphabet (logand bits 31)) out)
                    (next (+ at 1) (+ left 3)))))))
        (get-output-stream-string out))))

(defun w-property-name-fmtid (name)
  "The FMTID (16 bytes) of the element NAME without its code 5 (W-PROPERTY-SET-NAME's inverse), or NIL."
  (let ((known (rassoc name +w-property-set-names+ :test #'string-equal)))
    (if known
        (w-guid-octets (car known))
        (let ((alphabet "abcdefghijklmnopqrstuvwxyz012345") (octets (w-byte-array 16)))
          (when (<= (length name) 26)
            (let next ((k 0) (bit 0))
              (if (= k (length name))
                  octets
                  (let ((value (position (char-downcase (char name k)) alphabet)))
                    (when value
                      (dotimes (b 5) (let ((n (+ bit b))) (when (and (< n 128) (logbitp b value))
                                                            (setf (aref octets (floor n 8)) (logior (aref octets (floor n 8)) (ash 1 (mod n 8)))))))
                      (next (+ k 1) (+ bit 5)))))))))))

;;; ---- the property set stream (MS-OLEPS)

(defun w-ps-out ()
  "A new growing octet vector for a property set stream."
  (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun w-ps-put (out value bytes)
  "Append VALUE's low BYTES bytes to OUT, little-endian."
  (dotimes (k bytes) (vector-push-extend (ldb (byte 8 (* 8 k)) value) out)))

(defun w-ps-put-octets (out octets)
  "Append OCTETS to OUT."
  (map nil (lambda (b) (vector-push-extend b out)) octets))

(defun w-ps-pad (out)
  "Pad OUT with zeros to a multiple of 4 bytes."
  (do () ((zerop (mod (fill-pointer out) 4))) (vector-push-extend 0 out)))

(defun w-units-in-codepage (units codepage)
  "The string of UTF-16 UNITS in CODEPAGE with its terminator: UTF-16 for 1200, UTF-8 for 65001, else a byte per
unit."
  (case codepage
    (1200 (w-wide-octets units))
    (65001 (concatenate '(vector (unsigned-byte 8)) (w-units-octets units) '(0)))
    (t (concatenate '(vector (unsigned-byte 8)) (w-octets units) '(0)))))

(defun w-units-from-codepage (octets codepage)
  "The UTF-16 units of the string OCTETS in CODEPAGE (W-UNITS-IN-CODEPAGE's inverse), up to its terminator."
  (case codepage
    (1200 (let ((n (floor (length octets) 2)) (out (make-string-output-stream)))
            (dotimes (k n) (let ((unit (u16 octets (* 2 k)))) (when (zerop unit) (return)) (write-char (code-char unit) out)))
            (get-output-stream-string out)))
    (65001 (w-octets-units (subseq octets 0 (or (position 0 octets) (length octets)))))
    (t (map 'string #'code-char (subseq octets 0 (or (position 0 octets) (length octets)))))))

(defun w-ps-put-string (out units codepage)
  "A CodePageString: its size in bytes with the terminator, then them in CODEPAGE, padded."
  (let ((octets (w-units-in-codepage units codepage)))
    (w-ps-put out (length octets) 4)
    (w-ps-put-octets out octets)
    (w-ps-pad out)))

(defun w-ps-put-element (out type data codepage)
  "Append one value of the VARTYPE TYPE (not a vector), DATA, to OUT: padded but for a fixed size (a vector packs
those)."
  (case type
    ((8 30 66 67 68 69) (w-ps-put-string out data codepage))
    (73 (w-ps-put-octets out (car data)) (w-ps-put-string out (cdr data) codepage))
    (31 (w-ps-put out (1+ (length data)) 4) (w-ps-put-octets out (w-wide-octets data)) (w-ps-pad out))
    (65 (w-ps-put out (length data) 4) (w-ps-put-octets out data) (w-ps-pad out))
    (71 (w-ps-put out (+ 4 (length (cdr data))) 4) (w-ps-put out (car data) 4) (w-ps-put-octets out (cdr data)) (w-ps-pad out))
    (12 (w-ps-put-value out data codepage))
    (1 nil)
    (t (w-ps-put-octets out data))))

(defun w-ps-put-value (out value codepage)
  "Append the TypedPropertyValue VALUE, (vartype . data), to OUT, padded to 4 bytes."
  (destructuring-bind (type . data) value
    (w-ps-put out type 4)
    (cond ((logtest type #x1000)
           (w-ps-put out (length data) 4)
           (dolist (element data) (w-ps-put-element out (logand type #xFFF) element codepage)))
          ((logtest type #x2000)
           ;; an ArrayHeader: the element type, the dimensions, each (size, lower bound) as given, then the elements
           (destructuring-bind (bounds . elements) data
             (w-ps-put out (logand type #xFFF) 4)
             (w-ps-put out (length bounds) 4)
             (dolist (bound bounds) (w-ps-put out (car bound) 4) (w-ps-put out (ldb (byte 32 0) (cdr bound)) 4))
             (dolist (element elements) (w-ps-put-element out (logand type #xFFF) element codepage))))
          (t (w-ps-put-element out type data codepage)))
    (w-ps-pad out)))

(defun w-property-set-version (set)
  "The version a set needs: 1 when its names are case-sensitive or a value is an I1, INT, UINT, DECIMAL,
VT_VERSIONED_STREAM or VT_ARRAY, else 0."
  (labels ((needs? (value)
             (let ((type (logand (car value) #xFFF)))
               (or (member type '(14 16 22 23 73))
                   (logtest (car value) #x2000)
                   (and (= (car value) #x100C) (some #'needs? (cdr value)))))))
    (if (or (w-property-set/case-sensitive? set) (some (lambda (p) (needs? (cdr p))) (w-property-set/properties set))) 1 0)))

(defun w-property-dictionary-octets (set)
  "SET's dictionary: its count, then each (id, length, name): a Unicode set's names in UTF-16 counted in characters
and each padded, another's in its code page counted in bytes and padded once at the end."
  (let ((out (w-ps-out)) (codepage (w-property-set/codepage set)))
    (w-ps-put out (length (w-property-set/names set)) 4)
    (dolist (entry (w-property-set/names set))
      (destructuring-bind (id . name) entry
        (w-ps-put out id 4)
        (if (= codepage +w-property-unicode+)
            (progn (w-ps-put out (1+ (length name)) 4) (w-ps-put-octets out (w-wide-octets name)) (w-ps-pad out))
            (let ((octets (w-units-in-codepage name codepage)))
              (w-ps-put out (length octets) 4) (w-ps-put-octets out octets)))))
    (w-ps-pad out)
    out))

(defun w-property-section-entries (set)
  "What SET's section lists, (id . value) in its ORDER, (0 . :DICTIONARY) for its names (none when it has none)."
  (let ((codepage (w-property-set/codepage set)))
    (remove nil (mapcar (lambda (id)
                          (cond ((= id 0) (and (w-property-set/names set) (cons 0 :dictionary)))
                                ((= id 1) (cons 1 (cons 2 (vector (ldb (byte 8 0) codepage) (ldb (byte 8 8) codepage)))))
                                ((= id +w-property-locale+)
                                 (cons id (cons 19 (let ((b (w-byte-array 4))) (put-u32 b 0 (w-property-set/locale set)) b))))
                                ((= id +w-property-behavior+) (cons id (cons 19 (vector 1 0 0 0))))
                                (t (let ((value (cdr (assoc id (w-property-set/properties set))))) (and value (cons id value))))))
                        (w-property-set/order set)))))

(defun w-property-set-grow (set before)
  "Give SET's pair table room for its entries after a change that found BEFORE of them, as Windows does: a full
table that one or two pairs outgrow gets 1 + BEFORE/10 pairs more than they need, any other table that is
outgrown exactly what they need; a change that leaves fewer leaves room for one more (D167)."
  (let* ((after (length (w-property-section-entries set))) (capacity (max (w-property-set/capacity set) before)))
    (cond ((< after before) (setf (w-property-set/capacity set) (+ after 1)))
          ((> after capacity)
           (setf (w-property-set/capacity set)
                 (if (and (= capacity before) (<= (- after before) 2)) (+ after 1 (floor before 10)) after))))))

(defun w-property-section-octets (set)
  "SET as a property set section: its size and count, the (id, offset) pairs, zeros for the table's room for more
(its CAPACITY), then the values in the pairs' order (W-PROPERTY-SECTION-ENTRIES)."
  (let* ((codepage (w-property-set/codepage set))
         (entries (w-property-section-entries set))
         (room (max 0 (- (w-property-set/capacity set) (length entries))))
         (start (+ 8 (* 8 (length entries)) (* 8 room)))
         (body (w-ps-out))
         (offsets (mapcar (lambda (entry)            ; where the entry's value starts, once it is in BODY
                            (prog1 (+ start (fill-pointer body))
                              (if (eq (cdr entry) :dictionary)
                                  (w-ps-put-octets body (w-property-dictionary-octets set))
                                  (w-ps-put-value body (cdr entry) codepage))))
                          entries)))
    (let ((out (w-ps-out)))
      (w-ps-put out (+ start (fill-pointer body)) 4)
      (w-ps-put out (length entries) 4)
      (mapc (lambda (entry offset) (w-ps-put out (car entry) 4) (w-ps-put out offset 4)) entries offsets)
      (w-ps-put out 0 (* 8 room))
      (w-ps-put-octets out body)
      out)))

(defun w-property-stream-octets (sets)
  "The property set stream of SETS (one, or the document's and its user-defined properties): byte order, version,
system, the first set's class, the count, each (FMTID, offset), then the sections."
  (let* ((sections (mapcar #'w-property-section-octets sets)) (out (w-ps-out))
         (offset (+ 28 (* 20 (length sets)))))
    (w-ps-put out #xFFFE 2)
    (w-ps-put out (fold-left #'max 0 (mapcar #'w-property-set-version sets)) 2)
    (w-ps-put out +w-property-os-version+ 4)
    (w-ps-put-octets out (w-property-set/clsid (first sets)))
    (w-ps-put out (length sets) 4)
    (mapc (lambda (set section)
            (w-ps-put-octets out (w-property-set/fmtid set))
            (w-ps-put out offset 4)
            (incf offset (length section)))
          sets sections)
    (dolist (section sections) (w-ps-put-octets out section))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun w-ps-read-element (octets at type codepage)
  "One value of the VARTYPE TYPE (not a vector) at AT of OCTETS: its data, and where the next begins (padded but
for a fixed size)."
  (flet ((padded (n) (* 4 (ceiling n 4))))
    (case type
      ((8 30 66 67 68 69) (let ((size (little-endian-u32 octets at)))
                (values (w-units-from-codepage (subseq octets (+ at 4) (+ at 4 size)) codepage) (+ at 4 (padded size)))))
      (31 (let ((count (little-endian-u32 octets at)))
            (values (w-units-from-codepage (subseq octets (+ at 4) (+ at 4 (* 2 count))) +w-property-unicode+)
                    (+ at 4 (padded (* 2 count))))))
      (65 (let ((size (little-endian-u32 octets at)))
            (values (subseq octets (+ at 4) (+ at 4 size)) (+ at 4 (padded size)))))
      (71 (let ((size (little-endian-u32 octets at)))
            (values (cons (little-endian-u32 octets (+ at 4)) (subseq octets (+ at 8) (+ at 4 size))) (+ at 4 (padded size)))))
      (12 (w-ps-read-value octets at codepage))
      (73 (multiple-value-bind (name after) (w-ps-read-element octets (+ at 16) 8 codepage)
            (values (cons (subseq octets at (+ at 16)) name) after)))
      (1 (values nil at))
      (14 (let ((data (subseq octets at (+ at 16)))) (setf (aref data 0) 0 (aref data 1) 0) (values data (+ at 16))))
      (t (let ((size (cdr (assoc type +w-variant-sizes+))))
           (unless size (error "property type ~D" type))
           (values (subseq octets at (+ at size)) (+ at size)))))))

(defun w-ps-read-elements (octets at type count codepage)
  "COUNT values of TYPE from AT of OCTETS: a list, and where the next begins."
  (let next ((k 0) (where at) (elements '()))
    (if (= k count)
        (values (nreverse elements) where)
        (multiple-value-bind (data after) (w-ps-read-element octets where type codepage)
          (next (+ k 1) after (cons data elements))))))

(defun w-ps-read-value (octets at codepage)
  "The TypedPropertyValue at AT of OCTETS: (vartype . data), and where the next begins."
  (let ((type (u16 octets at)))
    (cond ((logtest type #x1000)
           (multiple-value-bind (elements after)
               (w-ps-read-elements octets (+ at 8) (logand type #xFFF) (little-endian-u32 octets (+ at 4)) codepage)
             (values (cons type elements) (* 4 (ceiling after 4)))))
          ((logtest type #x2000)
           (let* ((dimensions (little-endian-u32 octets (+ at 8)))
                  (bounds (let collect ((k 0) (bounds '()))
                            (if (= k dimensions)
                                (nreverse bounds)
                                (let ((lower (little-endian-u32 octets (+ at 16 (* 8 k)))))
                                  (collect (+ k 1) (cons (cons (little-endian-u32 octets (+ at 12 (* 8 k)))
                                                               (if (logbitp 31 lower) (- lower (expt 2 32)) lower))
                                                         bounds)))))))
             (multiple-value-bind (elements after)
                 (w-ps-read-elements octets (+ at 12 (* 8 dimensions)) (logand type #xFFF)
                                     (fold-left #'* 1 (mapcar #'car bounds)) codepage)
               (values (cons type (cons bounds elements)) (* 4 (ceiling after 4))))))
          (t (multiple-value-bind (data after) (w-ps-read-element octets (+ at 4) type codepage)
               (values (cons type data) (* 4 (ceiling after 4))))))))

(defun w-property-section-read (octets fmtid clsid start)
  "The property set whose section begins at START of OCTETS, with FMTID and CLSID."
  (let* ((set (make-w-property-set fmtid)) (count (little-endian-u32 octets (+ start 4)))
         (pairs (let collect ((k 0) (pairs '()))
                  (if (= k count)
                      (nreverse pairs)
                      (collect (+ k 1) (cons (cons (little-endian-u32 octets (+ start 8 (* 8 k)))
                                                   (+ start (little-endian-u32 octets (+ start 12 (* 8 k)))))
                                             pairs))))))
    (setf (w-property-set/clsid set) clsid)
    (let ((codepage (assoc 1 pairs)))
      (when codepage (setf (w-property-set/codepage set) (u16 octets (+ (cdr codepage) 4)))))
    (setf (w-property-set/order set) (mapcar #'car pairs)
          (w-property-set/capacity set) (if pairs
                                              (floor (- (fold-left #'min (cdr (first pairs)) (mapcar #'cdr (rest pairs))) start 8) 8)
                                              0))
    (dolist (pair pairs)
      (destructuring-bind (id . at) pair
        (cond ((= id 1))
              ((= id +w-property-locale+) (setf (w-property-set/locale set) (little-endian-u32 octets (+ at 4))))
              ((= id +w-property-behavior+) (setf (w-property-set/case-sensitive? set) (logtest 1 (little-endian-u32 octets (+ at 4)))))
              ((= id 0) (setf (w-property-set/names set) (w-property-dictionary-read octets at (w-property-set/codepage set))))
              (t (push (cons id (w-ps-read-value octets at (w-property-set/codepage set))) (w-property-set/properties set))))))
    (setf (w-property-set/properties set) (nreverse (w-property-set/properties set)))
    set))

(defun w-property-dictionary-read (octets at codepage)
  "The dictionary at AT of OCTETS: (id . name) in its order."
  (let ((count (little-endian-u32 octets at)))
    (let next ((k 0) (where (+ at 4)) (names '()))
      (if (= k count)
          (nreverse names)
          (let ((id (little-endian-u32 octets where)) (length (little-endian-u32 octets (+ where 4))))
            (if (= codepage +w-property-unicode+)
                (next (+ k 1) (+ where 8 (* 4 (ceiling (* 2 length) 4)))
                      (cons (cons id (w-units-from-codepage (subseq octets (+ where 8) (+ where 8 (* 2 length))) codepage)) names))
                (next (+ k 1) (+ where 8 length)
                      (cons (cons id (w-units-from-codepage (subseq octets (+ where 8) (+ where 8 length)) codepage)) names))))))))

(defun w-property-stream-sets (octets)
  "The property sets of the property set stream OCTETS, in its order, or NIL when it is not one."
  (ignore-errors
    (when (and (>= (length octets) 28) (= (u16 octets 0) #xFFFE) (<= (u16 octets 2) 1))
      (let ((clsid (subseq octets 8 24)) (count (little-endian-u32 octets 24)))
        (let collect ((k 0) (sets '()))
          (if (= k count)
              (nreverse sets)
              (let ((at (+ 28 (* 20 k))))
                (collect (+ k 1) (cons (w-property-section-read octets (subseq octets at (+ at 16)) clsid
                                                                 (little-endian-u32 octets (+ at 16)))
                                       sets)))))))))

;;; ---- PROPVARIANTs in a program's memory

(defun w-new-narrow (units)
  "A new narrow string of the UTF-16 UNITS in the program's heap (its code page, UTF-8)."
  (let* ((octets (w-units-in-codepage units 65001)) (address (w-allocate (length octets))))
    (w-write address octets)
    address))

(defun w-variant-element-bytes (type)
  "The bytes of one element of a VT_VECTOR or SAFEARRAY of TYPE in a program's memory."
  (case type ((8 30 31 9 13) 8) (71 16) (12 24) (t (cdr (assoc type +w-variant-sizes+)))))

(defun w-put-variant-element (address type data)
  "Write one element of TYPE, DATA, at ADDRESS as a vector holds it: fixed sizes in place, strings as new pointers,
a CF as a CLIPDATA, a VARIANT as a PROPVARIANT."
  (case type
    (8 (w-put-u64 address (w-new-bstr data)))
    (30 (w-put-u64 address (w-new-narrow data)))
    (31 (w-put-u64 address (w-new-text data t)))
    (71 (let ((bytes (w-allocate (max 1 (length (cdr data))))))
          (w-write bytes (cdr data))
          (w-put-u32 address (+ 4 (length (cdr data)))) (w-put-u32 (+ address 4) (car data)) (w-put-u64 (+ address 8) bytes)))
    (12 (w-put-propvariant address data))
    (t (w-write address data))))

(defun w-put-propvariant (address value)
  "Write the value (vartype . data), or NIL for VT_EMPTY, as a PROPVARIANT at ADDRESS, what it points to newly
allocated, the program's to free (PropVariantClear)."
  (w-write address (w-byte-array 24))
  (when value
    (destructuring-bind (type . data) value
      (w-put-u16 address type)
      (cond ((logtest type #x1000)
             (let* ((element (logand type #xFFF)) (size (w-variant-element-bytes element))
                    (array (w-allocate (max 1 (* size (length data))) t)))
               (w-put-u32 (+ address 8) (length data))
               (w-put-u64 (+ address 16) array)
               (let next ((at array) (items data))
                 (when items (w-put-variant-element at element (first items)) (next (+ at size) (rest items))))))
            ((logtest type #x2000)
             (w-put-u64 (+ address 8) (w-safe-array-make (logand type #xFFF) (car data) (cdr data))))
            ((= type 14) (w-write address data) (w-put-u16 address 14))
            ((member type +w-indirect-types+) (w-put-u64 (+ address 8) (cdr data)))
            ((= type 72) (let ((clsid (w-allocate 16))) (w-write clsid data) (w-put-u64 (+ address 8) clsid)))
            ((= type 65) (let ((bytes (w-allocate (max 1 (length data)))))
                           (w-write bytes data) (w-put-u32 (+ address 8) (length data)) (w-put-u64 (+ address 16) bytes)))
            ((= type 71) (let ((clip (w-allocate 16))) (w-put-variant-element clip 71 data) (w-put-u64 (+ address 8) clip)))
            ((= type 1))
            (t (w-put-variant-element (+ address 8) type data))))))

(defun w-variant-element (address type)
  "The data of one element of TYPE at ADDRESS as a vector holds it (W-PUT-VARIANT-ELEMENT's inverse)."
  (case type
    (8 (w-bstr-units (w-u64 address)))
    (30 (w-octets-units (w-cbytes (w-u64 address))))
    (31 (w-wstring (w-u64 address)))
    (71 (let ((size (w-u32 address)))
          (cons (w-u32 (+ address 4)) (if (> size 4) (w-read (w-u64 (+ address 8)) (- size 4)) (w-byte-array 0)))))
    (12 (w-propvariant-value address))
    (14 (let ((data (w-read address 16))) (setf (aref data 0) 0 (aref data 1) 0) data))
    (t (w-read address (cdr (assoc type +w-variant-sizes+))))))

(defun w-supported-variant? (type)
  "Whether DJOS keeps a property of the VARTYPE TYPE: a fixed size, a string, BLOB, CF, VT_NULL, a vector or array
of what one may hold, or a stream or storage (a non-simple set's)."
  (cond ((logtest type #x1000) (and (= (logand type #xF000) #x1000) (member (logand type #xFFF) +w-vector-types+) t))
        ((logtest type #x2000) (and (= (logand type #xF000) #x2000) (member (logand type #xFFF) +w-array-types+) t))
        (t (or (assoc type +w-variant-sizes+) (member type '(1 8 30 31 65 71 66 67 68 69 73))))))

(defun w-propvariant-value (address)
  "The value of the PROPVARIANT at ADDRESS: (vartype . data), NIL for VT_EMPTY, or :UNSUPPORTED.  A VT_ARRAY's
data is (bounds . elements), bounds (count . lower) as SafeArrayCreate takes them; a stream's or storage's
(:object . address) of the interface, a versioned stream's (:versioned guid . address)."
  (let ((type (w-u16 address)))
    (cond ((zerop type) nil)
          ((not (w-supported-variant? type)) :unsupported)
          ((logtest type #x1000)
           (let* ((element (logand type #xFFF)) (size (w-variant-element-bytes element))
                  (count (w-u32 (+ address 8))) (array (w-u64 (+ address 16))))
             (cons type (let collect ((k 0) (items '()))
                          (if (= k count)
                              (nreverse items)
                              (collect (+ k 1) (cons (w-variant-element (+ array (* k size)) element) items)))))))
          ((logtest type #x2000)
           (let ((array (w-u64 (+ address 8))))
             (if (zerop array) :unsupported (cons type (w-safe-array-contents array (logand type #xFFF))))))
          ((= type 14) (cons type (w-variant-element address 14)))
          ((= type 73) (let ((versioned (w-u64 (+ address 8))))       ; a VERSIONEDSTREAM: GUID, then the stream
                         (if (zerop versioned)
                             :unsupported
                             (list* 73 :versioned (w-read versioned 16) (w-u64 (+ versioned 16))))))
          ((member type +w-indirect-types+) (cons type (cons :object (w-u64 (+ address 8)))))
          ((= type 72) (cons type (w-read (w-u64 (+ address 8)) 16)))
          ((= type 65) (cons type (w-read (w-u64 (+ address 16)) (w-u32 (+ address 8)))))
          ((= type 71) (cons type (w-variant-element (w-u64 (+ address 8)) 71)))
          ((= type 1) (cons 1 nil))
          (t (cons type (w-variant-element (+ address 8) type))))))

(defun w-free-variant-element (address type)
  "Free what one element of TYPE at ADDRESS points to."
  (case type
    (8 (let ((bstr (w-u64 address))) (unless (zerop bstr) (w-free (- bstr 4)))))
    ((30 31) (let ((p (w-u64 address))) (unless (zerop p) (w-free p))))
    (71 (let ((p (w-u64 (+ address 8)))) (unless (zerop p) (w-free p))))
    (12 (w-clear-propvariant address))))

(defun w-clear-propvariant (address)
  "PropVariantClear's work: free what the PROPVARIANT at ADDRESS points to and make it VT_EMPTY."
  (let ((type (w-u16 address)))
    (cond ((logtest type #x1000)
           (let* ((element (logand type #xFFF)) (size (w-variant-element-bytes element))
                  (count (w-u32 (+ address 8))) (array (w-u64 (+ address 16))))
             (when (and size (/= array 0))
               (dotimes (k count) (w-free-variant-element (+ array (* k size)) element))
               (w-free array))))
          ((member type '(65)) (let ((p (w-u64 (+ address 16)))) (unless (zerop p) (w-free p))))
          ((member type '(71)) (let ((clip (w-u64 (+ address 8))))
                                 (unless (zerop clip) (w-free-variant-element clip 71) (w-free clip))))
          ((member type '(72)) (let ((p (w-u64 (+ address 8)))) (unless (zerop p) (w-free p))))
          ((logtest type #x2000) (let ((array (w-u64 (+ address 8)))) (unless (zerop array) (w-safe-array-free array))))
          ((member type '(9 13 66 67 68 69)) (w-interface-release (w-u64 (+ address 8))))
          ((= type 73) (let ((versioned (w-u64 (+ address 8))))
                         (unless (zerop versioned)
                           (w-interface-release (w-u64 (+ versioned 16)))
                           (w-free versioned))))
          ((member type '(8 30 31)) (w-free-variant-element (+ address 8) type)))
    (w-write address (w-byte-array 24))
    0))

(define-win32 w-prop-variant-clear ("ole32.dll" "PropVariantClear") (variant)
  "Free what the PROPVARIANT at VARIANT holds and empty it (D167): S_OK."
  (if (zerop variant) 0 (w-clear-propvariant variant)))

(define-win32 w-free-prop-variant-array ("ole32.dll" "FreePropVariantArray") ((count :uint) variants)
  "PropVariantClear of COUNT PROPVARIANTs at VARIANTS: S_OK."
  (dotimes (k count 0) (w-clear-propvariant (+ variants (* 24 k)))))

(define-win32 w-prop-variant-copy ("ole32.dll" "PropVariantCopy") (destination source)
  "A copy of the PROPVARIANT at SOURCE at DESTINATION, what it points to copied: S_OK, or
STG_E_INVALIDPARAMETER for a type DJOS does not keep."
  (let ((value (w-propvariant-value source)))
    (cond ((eq value :unsupported) #x80030057)
          ((and value (member (car value) +w-indirect-types+))
           (w-interface-add-ref (w-indirect-pointer value))
           (w-write destination (w-read source 24))
           (when (= (car value) 73)              ; a VERSIONEDSTREAM of its own
             (let ((versioned (w-allocate 24)))
               (w-write versioned (w-read (w-u64 (+ source 8)) 24))
               (w-put-u64 (+ destination 8) versioned)))
           0)
          (t (w-put-propvariant destination value) 0))))

;;; ---- property sets in storages

(defun w-property-element-name (fmtid)
  "The element of a storage that holds the property set FMTID: code 5, then W-PROPERTY-SET-NAME."
  (concatenate 'string (string (code-char 5)) (w-property-set-name fmtid)))

(defun w-property-element-store (contents)
  "The stream a property set element CONTENTS holds its sets in: the stream itself, or a non-simple set's
CONTENTS stream (NIL if it has none)."
  (if (w-storage-node-p contents)
      (let ((element (w-storage-element contents "CONTENTS")))
        (and element (not (w-storage-node-p (cdr element))) (cdr element)))
      contents))

(defun w-store-octets (store)
  "The bytes of the W-STREAM-STORE STORE."
  (subseq (w-stream-store/bytes store) 0 (w-stream-store/size store)))

(defun w-store-replace (store octets)
  "Make OCTETS the bytes of the W-STREAM-STORE STORE."
  (setf (w-stream-store/bytes store) (copy-seq octets) (w-stream-store/size store) (length octets)))

(defun w-store-property-set (store fmtid)
  "The property set FMTID kept in the stream STORE, or NIL."
  (find fmtid (w-property-stream-sets (w-store-octets store)) :key #'w-property-set/fmtid :test #'equalp))

(defun w-store-put-property-set (store set &optional (extent 0))
  "Write SET into the stream STORE, beside the other sets it holds, zeros after them to EXTENT bytes (W-STORE-WITH-SET)."
  (let ((octets (w-store-with-set store set)))
    (w-store-replace store (if (< (length octets) extent) (replace (w-byte-array extent) octets) octets))))

(defun w-store-with-set (store set)
  "The bytes of the stream STORE with SET in it, beside the other sets it holds: the user-defined properties after
the document's, an empty one of those made first when the stream has none."
  (let* ((sets (w-property-stream-sets (w-store-octets store)))
         (sets (if (and (null sets) (string= (w-octets-guid (w-property-set/fmtid set)) "D5CDD505-2E9C-101B-9397-08002B2CF9AE"))
                   (list (w-property-set-new (w-guid-octets "D5CDD502-2E9C-101B-9397-08002B2CF9AE") nil 0))
                   sets))
         (place (position (w-property-set/fmtid set) sets :key #'w-property-set/fmtid :test #'equalp)))
    (w-property-stream-octets (if place (progn (setf (nth place sets) set) sets) (append sets (list set))))))

(defun w-store-drop-property-set (store fmtid)
  "Take the set FMTID out of the stream STORE: how many sets are left."
  (let ((sets (remove fmtid (w-property-stream-sets (w-store-octets store)) :key #'w-property-set/fmtid :test #'equalp)))
    (when sets (w-store-replace store (w-property-stream-octets sets)))
    (length sets)))

(defun w-storage-property-sets (node)
  "What NODE's property set elements hold, in a compound file's order, as IPropertySetStorage::Enum gives them:
the first set of each (not the user-defined properties beside the document's), (set element-name non-simple?)."
  (mapcan (lambda (element)
            (destructuring-bind (name . contents) element
              (when (and (plusp (length name)) (= (char-code (char name 0)) 5))
                (let* ((store (w-property-element-store contents))
                       (set (and store (first (w-property-stream-sets (w-store-octets store))))))
                  (when set (list (list set name (w-storage-node-p contents))))))))
          (w-storage-order (w-storage-node/elements node))))

;;; ---- IPropertyStorage

(defstruct (w-property-storage (:conc-name w-property-storage/)
                               (:constructor make-w-property-storage (set store mode non-simple? root holder))
                               (:copier nil))
  "A DJOS IPropertyStorage (D167): its SET as the program changes it, the W-STREAM-STORE it is written to, the MODE
it was opened with, whether it is NON-SIMPLE?, the ROOT W-STORAGE to write through, and the W-COM it holds a
reference to (its storage or stream), let go with it; a non-simple set's NODE (the storage holding its CONTENTS
and its streams' and storages' elements); the program's own IStream it is kept in (FOREIGN), if so, written at
Commit and Release; the EXTENT of its stream since the last Commit (Windows does not shrink a stream before); a
non-simple set on the program's own IStorage, FOREIGN-STORAGE (FOREIGN its CONTENTS stream), whose streams and
storages are elements made and opened through its methods, committed at Commit and Release."
  (set nil) (store nil :read-only t) (mode 0 :read-only t) (non-simple? nil :read-only t) (root nil :read-only t)
  (holder nil :read-only t) (node nil) (foreign nil) (extent 0) (foreign-storage nil))

(defun w-property-storage-of (this)
  "The W-PROPERTY-STORAGE of the DJOS property storage THIS."
  (w-com/state (w-com-of this)))

(defun w-property-storage-new (set store mode non-simple? root holder &optional node foreign foreign-storage)
  "A new DJOS IPropertyStorage (a W-COM, one reference) of SET kept in STORE, holding a reference to HOLDER (a DJOS
object) or to FOREIGN (a program's IStream); NODE a non-simple set's storage; FOREIGN-STORAGE the program's
IStorage a non-simple set is in, whose reference (and FOREIGN's, then) it takes over."
  (when holder (incf (w-com/refs holder)))
  (when (and foreign (null foreign-storage)) (w-com-call foreign 1))             ; AddRef
  (let* ((com (w-com-new :property-storage (make-w-property-storage set store mode non-simple? root holder)))
         (storage (w-com/state com)))
    (setf (w-property-storage/node storage) node (w-property-storage/foreign storage) foreign
          (w-property-storage/foreign-storage storage) foreign-storage)
    com))

(defun w-foreign-element (storage method name mode)
  "Call the IStorage method METHOD (:create-stream, :open-stream, :create-storage, :open-storage or :destroy) of
the program's storage STORAGE on the element NAME with MODE: the HRESULT, and the interface made or opened."
  (let ((text (w-allocate (* 2 (1+ (length name))))) (cell (w-allocate 8 t)))
    (w-put-wstring text name)
    (unwind-protect
         (let ((result (ldb (byte 32 0)
                            (ecase method
                              (:create-stream (w-com-call storage 3 text mode 0 0 cell))
                              (:open-stream (w-com-call storage 4 text 0 mode 0 cell))
                              (:create-storage (w-com-call storage 5 text mode 0 0 cell))
                              (:open-storage (w-com-call storage 6 text 0 mode 0 0 cell))
                              (:destroy (w-com-call storage 12 text))))))
           (values result (if (logbitp 31 result) 0 (w-u64 cell))))
      (w-free text)
      (w-free cell))))

(defun w-property-storage-writable? (storage)
  "Whether the W-PROPERTY-STORAGE STORAGE was opened for writing."
  (/= (logand (w-property-storage/mode storage) 3) 0))

(defun w-property-storage-write (storage &optional exact?)
  "Write the W-PROPERTY-STORAGE STORAGE's set into its stream, and its root through: padded with zeros to its
EXTENT unless EXACT? (a Commit, which starts a new extent); a program's own stream written through its methods,
the program's own storage it is in then committed (as Windows does at Commit and Release)."
  (let ((store (w-property-storage/store storage)))
    (w-store-put-property-set store (w-property-storage/set storage) (if exact? 0 (w-property-storage/extent storage)))
    (when exact? (setf (w-property-storage/extent storage) 0))
    (when (w-property-storage/foreign storage) (w-istream-replace (w-property-storage/foreign storage) (w-store-octets store)))
    (when (w-property-storage/foreign-storage storage) (w-com-call (w-property-storage/foreign-storage storage) 9 0)))  ; Commit
  (when (w-property-storage/root storage) (w-storage-touched (w-property-storage/root storage))))

(defun w-istream-replace (stream octets)
  "Make OCTETS the whole of the program's IStream STREAM: SetSize, Seek to the start, Write."
  (let ((buffer (w-allocate (max 1 (length octets)))))
    (w-write buffer octets)
    (w-com-call stream 6 (length octets))                                       ; SetSize
    (w-com-call stream 5 0 0 0)                                                 ; Seek(0, STREAM_SEEK_SET)
    (w-com-call stream 4 buffer (length octets) 0)                              ; Write
    (w-free buffer)))

(defun w-property-changed (storage before)
  "After a change of the W-PROPERTY-STORAGE STORAGE's set, which had BEFORE entries: its pair table grown or
shrunk as Windows does, and the largest size its stream had after a change since the last Commit kept as its
EXTENT; a change that leaves fewer entries starts the extent over (Windows writes a set whose properties went
exactly, one whose values shrank at the largest size they had)."
  (let ((set (w-property-storage/set storage)))
    (w-property-set-grow set before)
    (setf (w-property-storage/extent storage)
          (if (< (length (w-property-section-entries set)) before)
              0
              (max (w-property-storage/extent storage)
                   (length (w-store-with-set (w-property-storage/store storage) set)))))))

(defun w-property-storage-gone (storage)
  "The last reference to the W-PROPERTY-STORAGE STORAGE went: its set written (a writable one) and its holder let
go."
  (when (w-property-storage-writable? storage) (w-property-storage-write storage))
  (when (w-property-storage/holder storage) (w-com-unref (w-property-storage/holder storage)))
  (when (w-property-storage/foreign storage) (w-com-call (w-property-storage/foreign storage) 2))
  (when (w-property-storage/foreign-storage storage) (w-com-call (w-property-storage/foreign-storage storage) 2)))

(defun w-property-indirect-element (storage value)
  "The element (name . contents) of a non-simple set's storage that the stream or storage property VALUE names,
or NIL."
  (let ((node (w-property-storage/node storage)))
    (and node value (member (car value) +w-indirect-types+) (stringp (w-indirect-name value))
         (w-storage-element node (w-indirect-name value)))))

(defun w-property-drop-indirect (storage id)
  "When the property ID of the W-PROPERTY-STORAGE STORAGE's set is a stream or storage, destroy its element (in
the program's own storage through DestroyElement)."
  (let* ((value (cdr (assoc id (w-property-set/properties (w-property-storage/set storage)))))
         (element (w-property-indirect-element storage value))
         (foreign (w-property-storage/foreign-storage storage)))
    (cond (element
           (let ((node (w-property-storage/node storage)))
             (setf (w-storage-node/elements node) (remove element (w-storage-node/elements node)))))
          ((and foreign value (member (car value) +w-indirect-types+))
           (w-foreign-element foreign :destroy (w-indirect-name value) 0)))))

(defun w-stream-rest-octets (pointer)
  "The bytes of the DJOS IStream POINTER from its seek position to its end, the position moved to the end (as a
copy by CopyTo leaves it); NIL for the program's own stream."
  (let ((stream (w-stream-of pointer)))
    (and stream
         (let* ((store (w-stream/store stream)) (size (w-stream-store/size store))
                (from (min (w-stream/position stream) size)))
           (setf (w-stream/position stream) size)
           (subseq (w-stream-store/bytes store) from size)))))

(defun w-property-store-foreign (storage name value)
  "Keep the stream or storage VALUE in the element NAME of the program's own IStorage a non-simple set is in,
made there through CreateStream or CreateStorage: a DJOS stream's bytes from its position written, the program's
own stream's CopyTo into it, a DJOS storage's elements written into it, the program's own storage's CopyTo.  The
HRESULT."
  (let ((pointer (w-indirect-pointer value)) (foreign (w-property-storage/foreign-storage storage)))
    (if (w-indirect-stream? (car value))
        (multiple-value-bind (result target) (w-foreign-element foreign :create-stream name #x1012)
          (if (logbitp 31 result)
              result
              (prog1 (let ((octets (w-stream-rest-octets pointer)))
                       (ldb (byte 32 0)
                            (if octets
                                (let ((buffer (w-allocate (max 1 (length octets)))))
                                  (w-write buffer octets)
                                  (prog1 (w-com-call target 4 buffer (length octets) 0) (w-free buffer)))   ; Write
                                (w-com-call pointer 7 target (1- (expt 2 64)) 0 0))))                       ; CopyTo
                (w-com-call target 2))))
        (multiple-value-bind (result target) (w-foreign-element foreign :create-storage name #x1012)
          (if (logbitp 31 result)
              result
              (prog1 (let ((mine (w-storage-of pointer)))
                       (ldb (byte 32 0)
                            (if mine
                                (w-storage-write-into (w-storage/node mine) target)
                                (w-com-call pointer 7 0 0 0 target))))                                      ; CopyTo
                (w-com-call target 2)))))))

(defun w-property-store-indirect (storage id value)
  "Keep the stream or storage VALUE, (type :object . interface), of property ID in an element of the set's
storage named propID: the stream's bytes from its seek position on (its own, the position moved to its end, or
those its CopyTo writes, as Windows has them copied), or a copy of the storage's elements.  The value the set
keeps, (type . element name), and the CopyTo's HRESULT (0 when there was none)."
  (let* ((node (w-property-storage/node storage)) (name (format nil "prop~D" id)) (pointer (w-indirect-pointer value))
         (kept (if (= (car value) 73) (list* 73 (caddr value) name) (cons (car value) name))))
    (if (null node)
        (values kept (w-property-store-foreign storage name value))
        (let* ((octets (and (w-indirect-stream? (car value)) (w-stream-rest-octets pointer)))
               (contents (cond (octets (make-w-stream-store octets (length octets) 0 nil))
                               ((w-indirect-stream? (car value)) (make-w-stream-store (w-byte-array 0) 0 0 nil))
                               (t (w-storage-snapshot pointer))))
               (old (w-storage-element node name))
               (result 0))
          (if old
              (setf (cdr old) contents)
              (setf (w-storage-node/elements node) (append (w-storage-node/elements node) (list (cons name contents)))))
          (when (and (w-indirect-stream? (car value)) (null octets))
            ;; the program's own stream copies itself into the element, through a DJOS stream on it
            (let ((target (w-storage-open-element name contents #x12 nil)))
              (setf result (w-com-call pointer 7 (w-com/address target) (1- (expt 2 64)) 0 0))      ; CopyTo
              (w-com-unref target)))
          (values kept (ldb (byte 32 0) result))))))

(defun w-property-name= (set left right)
  "Whether the names LEFT and RIGHT are the same in SET: case ignored unless its names are case-sensitive."
  (if (w-property-set/case-sensitive? set) (string= left right) (string-equal left right)))

(defun w-property-named (set name)
  "The ID SET gives the name NAME, or NIL."
  (car (find-if (lambda (entry) (w-property-name= set name (cdr entry))) (w-property-set/names set))))

(defun w-propspec (address)
  "The PROPSPEC at ADDRESS: (:id . propid) or (:name . string)."
  (if (= (w-u32 address) 1) (cons :id (w-u32 (+ address 8))) (cons :name (w-wstring (w-u64 (+ address 8))))))

(defun w-property-spec-id (set spec)
  "The ID the PROPSPEC SPEC means in SET, or NIL for a name it does not have."
  (if (eq (car spec) :id) (cdr spec) (w-property-named set (cdr spec))))

(defun w-property-value (set id)
  "The value of property ID in SET: the code page and locale too, NIL when it has none."
  (cond ((= id 1) (cons 2 (let ((b (w-byte-array 2)) (cp (w-property-set/codepage set)))
                            (setf (aref b 0) (ldb (byte 8 0) cp) (aref b 1) (ldb (byte 8 8) cp)) b)))
        ((= id +w-property-locale+) (cons 19 (let ((b (w-byte-array 4))) (put-u32 b 0 (w-property-set/locale set)) b)))
        (t (cdr (assoc id (w-property-set/properties set))))))

(define-win32 w-property-read-multiple ("ole32.dll" :callback "DjosPropertyReadMultiple") (this (count :uint) specs variants)
  "IPropertyStorage::ReadMultiple (D167): the COUNT properties the PROPSPECs at SPECS name into the PROPVARIANTs at
VARIANTS (VT_EMPTY for one it lacks): S_OK, or S_FALSE when it has none of them.  A stream or storage comes opened
on its element (a callback: in the program's own storage, through its methods)."
  (let* ((storage (w-property-storage-of this)) (set (w-property-storage/set storage)) (found 0))
    (dotimes (k count)
      (let* ((id (w-property-spec-id set (w-propspec (+ specs (* 16 k)))))
             (value (and id (w-property-value set id)))
             (at (+ variants (* 24 k))))
        (when value (incf found))
        (if (and value (member (car value) +w-indirect-types+))
            ;; a stream or storage: its element opened, as the set was (to read and write, or to read); in the
            ;; program's own storage through OpenStream or OpenStorage
            (let* ((element (w-property-indirect-element storage value))
                   (mode (if (w-property-storage-writable? storage) #x12 #x10))
                   (foreign (w-property-storage/foreign-storage storage))
                   (opened (cond (element
                                  (w-com/address (w-storage-open-element (car element) (cdr element) mode
                                                                         (w-property-storage/root storage))))
                                 (foreign
                                  (nth-value 1 (w-foreign-element foreign (if (w-indirect-stream? (car value)) :open-stream :open-storage)
                                                                  (w-indirect-name value) mode)))
                                 (t 0))))
              (w-write at (w-byte-array 24))
              (unless (zerop opened)
                (w-put-u16 at (car value))
                (if (= (car value) 73)
                    (let ((versioned (w-allocate 24)))       ; a VERSIONEDSTREAM: the GUID, then the stream
                      (w-write versioned (cadr value))
                      (w-put-u64 (+ versioned 16) opened)
                      (w-put-u64 (+ at 8) versioned))
                    (w-put-u64 (+ at 8) opened))))
            (w-put-propvariant at value))))
    (if (zerop found) 1 0)))

(defun w-property-free-id (set first)
  "The lowest ID from FIRST up that SET gives no property and no name."
  (let next ((id first))
    (if (or (assoc id (w-property-set/properties set)) (assoc id (w-property-set/names set))) (next (+ id 1)) id)))

(define-win32 w-property-write-multiple ("ole32.dll" :callback "DjosPropertyWriteMultiple")
    (this (count :uint) specs variants (first :uint))
  "IPropertyStorage::WriteMultiple (D167): the COUNT PROPVARIANTs at VARIANTS as the properties the PROPSPECs at
SPECS name, a new name given the lowest free ID from FIRST; VT_EMPTY deletes one.  STG_E_INVALIDPARAMETER for IDs 0
and 1, the reserved ones from #x80000000, a type DJOS does not keep, or FIRST below 2; ERROR_NOT_SUPPORTED's
HRESULT for FIRST from #x80000000; STG_E_ACCESSDENIED in a set opened to read; STG_E_PROPSETMISMATCHED for a
stream or storage in a simple set, which a non-simple one keeps in an element (W-PROPERTY-STORE-INDIRECT; a callback,
since the program's own stream or storage is read through its methods)."
  (let* ((storage (w-property-storage-of this)) (set (w-property-storage/set storage))
         (before (length (w-property-section-entries set)))
         (failure 0)                    ; the first failed CopyTo of a program's stream: the answer, all else done
         (items (let collect ((k 0) (items '()))
                  (if (= k count)
                      (nreverse items)
                      (collect (+ k 1) (cons (cons (w-propspec (+ specs (* 16 k))) (w-propvariant-value (+ variants (* 24 k))))
                                             items))))))
    (cond
      ((not (w-property-storage-writable? storage)) #x80030005)
      ((member :unsupported items :key #'cdr)
       (w-variant-refusal (w-u16 (+ variants (* 24 (position :unsupported items :key #'cdr))))))
      ((some (lambda (item) (and (eq (car (car item)) :id) (let ((id (cdr (car item)))) (or (< id 2) (>= id #x80000000)))))
             items)
       #x80030057)
      ((and (some (lambda (item) (and (eq (car (car item)) :name) (null (w-property-named set (cdr (car item)))))) items)
            (or (< first 2) (>= first #x80000000)))
       (if (>= first #x80000000) #x80070032 #x80030057))
      ((and (null (w-property-storage/node storage)) (null (w-property-storage/foreign-storage storage))
            (some (lambda (item) (and (consp (cdr item)) (member (car (cdr item)) +w-indirect-types+))) items))
       #x800300F0)
      (t ;; the new names first (the dictionary listed), then the code page and locale if the set lacks them
         (dolist (item items)
           (let ((spec (car item)))
             (unless (w-property-spec-id set spec)
               (setf (w-property-set/names set)
                     (append (w-property-set/names set) (list (cons (w-property-free-id set first) (cdr spec)))))
               (w-property-set-list set 0))))
         (unless (member 1 (w-property-set/order set))
           (w-property-set-list set 1)
           (w-property-set-list set +w-property-locale+))
         (dolist (item items)
           (destructuring-bind (spec . value) item
             (let* ((id (w-property-spec-id set spec))
                    (value (if (and value (member (car value) +w-indirect-types+))
                               (multiple-value-bind (kept result) (w-property-store-indirect storage id value)
                                 (when (and (logbitp 31 result) (zerop failure)) (setf failure result))
                                 kept)
                               (progn (w-property-drop-indirect storage id) value)))
                    (old (assoc id (w-property-set/properties set))))
               (cond ((null value) (w-property-delete set id))
                     (old (setf (w-property-set/properties set)
                                (substitute (cons id value) old (w-property-set/properties set))))
                     (t (setf (w-property-set/properties set) (append (w-property-set/properties set) (list (cons id value))))
                        (w-property-set-list set id))))))
         (w-property-changed storage before)
         failure))))

(defun w-property-delete (set id)
  "Delete the property ID of SET (its name kept)."
  (setf (w-property-set/properties set) (remove id (w-property-set/properties set) :key #'car)
        (w-property-set/order set) (remove id (w-property-set/order set))))

(define-win32 w-property-delete-multiple ("ole32.dll" :callback "DjosPropertyDeleteMultiple") (this (count :uint) specs)
  "IPropertyStorage::DeleteMultiple (D167): the properties the COUNT PROPSPECs at SPECS name deleted, their names
kept: S_OK (one it lacks is no error), STG_E_ACCESSDENIED in a set opened to read.  A stream's or storage's element
goes with it (a callback: in the program's own storage, through DestroyElement)."
  (let* ((storage (w-property-storage-of this)) (set (w-property-storage/set storage))
         (before (length (w-property-section-entries set))))
    (if (not (w-property-storage-writable? storage))
        #x80030005
        (progn
          (dotimes (k count)
            (let ((id (w-property-spec-id set (w-propspec (+ specs (* 16 k))))))
              (when (and id (> id 1) (< id #x80000000))
                (w-property-drop-indirect storage id)
                (w-property-delete set id))))
          (w-property-changed storage before)
          0))))

(define-win32 w-property-read-names ("ole32.dll" "DjosPropertyReadPropertyNames") (this (count :uint) ids names)
  "IPropertyStorage::ReadPropertyNames (D167): the names of the COUNT IDs at IDS as CoTaskMemAlloc'd strings at
NAMES (NULL for one without): S_OK, or S_FALSE when none has a name."
  (let ((set (w-property-storage/set (w-property-storage-of this))) (found 0))
    (dotimes (k count)
      (let ((name (cdr (assoc (w-u32 (+ ids (* 4 k))) (w-property-set/names set)))))
        (when name (incf found))
        (w-put-u64 (+ names (* 8 k)) (if name (w-new-text name t) 0))))
    (if (zerop found) 1 0)))

(define-win32 w-property-write-names ("ole32.dll" "DjosPropertyWritePropertyNames") (this (count :uint) ids names)
  "IPropertyStorage::WritePropertyNames (D167): the COUNT IDs at IDS given the names at NAMES, each name taken from
any ID that had it: S_OK, STG_E_INVALIDPARAMETER for an empty name, STG_E_ACCESSDENIED in a set opened to read."
  (let* ((storage (w-property-storage-of this)) (set (w-property-storage/set storage))
         (before (length (w-property-section-entries set)))
         (pairs (let collect ((k 0) (pairs '()))
                  (if (= k count)
                      (nreverse pairs)
                      (collect (+ k 1) (cons (cons (w-u32 (+ ids (* 4 k))) (w-wstring (w-u64 (+ names (* 8 k))))) pairs))))))
    (cond ((not (w-property-storage-writable? storage)) #x80030005)
          ((some (lambda (pair) (or (null (cdr pair)) (zerop (length (cdr pair))))) pairs) #x80030057)
          (t (w-property-set-list set 0)
             (dolist (pair pairs)
               (destructuring-bind (id . name) pair
                 (setf (w-property-set/names set)
                       (append (remove-if (lambda (entry) (or (= (car entry) id) (w-property-name= set name (cdr entry))))
                                          (w-property-set/names set))
                               (list (cons id name))))))
             (w-property-changed storage before)
             0))))

(define-win32 w-property-delete-names ("ole32.dll" "DjosPropertyDeletePropertyNames") (this (count :uint) ids)
  "IPropertyStorage::DeletePropertyNames (D167): the names of the COUNT IDs at IDS deleted: S_OK,
STG_E_ACCESSDENIED in a set opened to read."
  (let* ((storage (w-property-storage-of this)) (set (w-property-storage/set storage))
         (before (length (w-property-section-entries set))))
    (if (not (w-property-storage-writable? storage))
        #x80030005
        (progn
          (dotimes (k count)
            (setf (w-property-set/names set) (remove (w-u32 (+ ids (* 4 k))) (w-property-set/names set) :key #'car)))
          (w-property-changed storage before)
          0))))

(define-win32 w-property-commit ("ole32.dll" :callback "DjosPropertyCommit") (this nil)
  "IPropertyStorage::Commit (D167): the set written, its stream no longer than it: S_OK, STG_E_ACCESSDENIED in a
set opened to read."
  (let ((storage (w-property-storage-of this)))
    (if (not (w-property-storage-writable? storage)) #x80030005 (progn (w-property-storage-write storage t) 0))))

(define-win32 w-property-revert ("ole32.dll" "DjosPropertyRevert") (this)
  "IPropertyStorage::Revert (D167): the set as last written: S_OK."
  (let* ((storage (w-property-storage-of this))
         (written (w-store-property-set (w-property-storage/store storage) (w-property-set/fmtid (w-property-storage/set storage)))))
    (when written (setf (w-property-storage/set storage) written))
    0))

(define-win32 w-property-enum ("ole32.dll" "DjosPropertyEnum") (this out)
  "IPropertyStorage::Enum (D167): an IEnumSTATPROPSTG of the set's properties in their order, with their names."
  (let* ((set (w-property-storage/set (w-property-storage-of this)))
         (items (mapcan (lambda (id)
                          (let ((value (and (> id 1) (< id #x80000000) (cdr (assoc id (w-property-set/properties set))))))
                            (and value (list (list (cdr (assoc id (w-property-set/names set))) id (car value))))))
                        (w-property-set/order set))))
    (w-put-u64 out (w-com/address (w-com-new :property-enumerator (cons items items))))
    0))

(define-win32 w-property-set-times ("ole32.dll" "DjosPropertySetTimes") ()
  "IPropertyStorage::SetTimes: S_OK (a simple set keeps no times)." 0)

(define-win32 w-property-set-class ("ole32.dll" "DjosPropertySetClass") (this clsid)
  "IPropertyStorage::SetClass (D167): the set's class: S_OK, STG_E_ACCESSDENIED in a set opened to read."
  (let ((storage (w-property-storage-of this)))
    (if (not (w-property-storage-writable? storage))
        #x80030005
        (progn (setf (w-property-set/clsid (w-property-storage/set storage)) (w-read clsid 16)) 0))))

(defun w-property-set-flags (set non-simple?)
  "The PROPSETFLAGs of SET: NONSIMPLE 1, ANSI 2 (a code page other than Unicode's), CASE_SENSITIVE 8."
  (logior (if non-simple? 1 0) (if (= (w-property-set/codepage set) +w-property-unicode+) 0 2)
          (if (w-property-set/case-sensitive? set) 8 0)))

(defun w-put-statpropsetstg (address set non-simple? &optional enumerated?)
  "Write a STATPROPSETSTG of SET at ADDRESS: FMTID, class, flags, no times, the system that wrote it; ENUMERATED?,
as IEnumSTATPROPSETSTG gives it: no class, NONSIMPLE the only flag."
  (w-write address (w-byte-array 64))
  (w-write address (w-property-set/fmtid set))
  (unless enumerated? (w-write (+ address 16) (w-property-set/clsid set)))
  (w-put-u32 (+ address 32) (if enumerated? (if non-simple? 1 0) (w-property-set-flags set non-simple?)))
  (w-put-u32 (+ address 60) +w-property-os-version+))

(define-win32 w-property-stat ("ole32.dll" "DjosPropertyStat") (this statpropsetstg)
  "IPropertyStorage::Stat (D167): a STATPROPSETSTG of the set: S_OK."
  (let ((storage (w-property-storage-of this)))
    (w-put-statpropsetstg statpropsetstg (w-property-storage/set storage) (w-property-storage/non-simple? storage))
    0))

(define-win32 w-property-release ("ole32.dll" :callback "DjosPropertyRelease") (this)
  "IUnknown::Release of a property storage (W-COM-UNREF; at the last, W-PROPERTY-STORAGE-GONE: a callback, as
writing through to another program's ILockBytes calls it)."
  (let ((com (w-com-of this))) (if com (w-com-unref com) 0)))

;;; ---- the enumerators

(define-win32 w-property-enumerator-next ("ole32.dll" "DjosEnumPropertyNext") (this (count :uint) array fetched)
  "IEnumSTATPROPSTG::Next (D167): up to COUNT STATPROPSTGs (name CoTaskMemAlloc'd or NULL, ID, type) into ARRAY,
how many at FETCHED; S_OK when all, else S_FALSE."
  (let ((state (w-com/state (w-com-of this))) (n 0))
    (do () ((or (>= n count) (null (cdr state))))
      (destructuring-bind (name id type) (pop (cdr state))
        (let ((at (+ array (* 16 n))))
          (w-write at (w-byte-array 16))
          (w-put-u64 at (if name (w-new-text name t) 0))
          (w-put-u32 (+ at 8) id)
          (w-put-u16 (+ at 12) type)))
      (incf n))
    (unless (zerop fetched) (w-put-u32 fetched n))
    (if (= n count) 0 1)))

(define-win32 w-property-set-enumerator-next ("ole32.dll" "DjosEnumPropertySetNext") (this (count :uint) array fetched)
  "IEnumSTATPROPSETSTG::Next (D167): up to COUNT STATPROPSETSTGs into ARRAY, how many at FETCHED; S_OK when all,
else S_FALSE."
  (let ((state (w-com/state (w-com-of this))) (n 0))
    (do () ((or (>= n count) (null (cdr state))))
      (destructuring-bind (set non-simple?) (pop (cdr state))
        (w-put-statpropsetstg (+ array (* 64 n)) set non-simple? t))
      (incf n))
    (unless (zerop fetched) (w-put-u32 fetched n))
    (if (= n count) 0 1)))

(define-win32 w-property-enumerator-clone ("ole32.dll" "DjosEnumPropertyClone") (this out)
  "IEnumSTATPROPSTG::Clone and IEnumSTATPROPSETSTG::Clone: a new enumerator where this one is: S_OK."
  (let* ((com (w-com-of this)) (state (w-com/state com)))
    (w-put-u64 out (w-com/address (w-com-new (w-com/kind com) (cons (car state) (cdr state)))))
    0))

;;; ---- IPropertySetStorage, on every DJOS storage

(defun w-property-set-new (fmtid clsid flags)
  "A new empty property set FMTID of the class CLSID (16 bytes or NIL) with the PROPSETFLAGs FLAGS: ANSI's code page
the program's (UTF-8), case-sensitive names for CASE_SENSITIVE; its code page and locale listed at once, but for the
user-defined properties, which list them at their first WriteMultiple."
  (let ((set (make-w-property-set fmtid)))
    (when clsid (setf (w-property-set/clsid set) clsid))
    (setf (w-property-set/codepage set) (if (logtest flags 2) 65001 +w-property-unicode+)
          (w-property-set/case-sensitive? set) (logtest flags 8)
          (w-property-set/order set)
          (if (string= (w-octets-guid fmtid) "D5CDD505-2E9C-101B-9397-08002B2CF9AE")
              '()
              (append (and (logtest flags 8) (list +w-property-behavior+)) (list 1 +w-property-locale+)))
          (w-property-set/capacity set) (length (w-property-set/order set)))
    set))

(defun w-property-set-list (set id)
  "List ID last in SET's ORDER unless it is there."
  (unless (member id (w-property-set/order set))
    (setf (w-property-set/order set) (append (w-property-set/order set) (list id)))))

(defun w-property-element-ensure (node name non-simple?)
  "NODE's element NAME for a property set, made when missing (a stream, or for NON-SIMPLE? a storage with a
CONTENTS stream): its stream's W-STREAM-STORE."
  (let ((element (w-storage-element node name)))
    (or (and element (w-property-element-store (cdr element)))
        (let* ((store (make-w-stream-store (w-byte-array 0) 0 0 nil))
               (contents (if non-simple?
                             (let ((inner (w-storage-node-new)))
                               (setf (w-storage-node/elements inner) (list (cons "CONTENTS" store)))
                               inner)
                             store)))
          (if element
              (setf (cdr element) contents)
              (setf (w-storage-node/elements node) (append (w-storage-node/elements node) (list (cons name contents)))))
          store))))

(define-win32 w-property-set-create ("ole32.dll" :callback "DjosPropertySetCreate")
    (this fmtid clsid (flags :uint) (mode :uint) out)
  "IPropertySetStorage::Create (D167): a new property set FMTID of the class at CLSID (NULL: none) with FLAGS, in
the element Windows names it, opened with MODE at OUT: STG_E_FILEALREADYEXISTS when there is one without
STGM_CREATE, STG_E_ACCESSDENIED in a storage opened to read."
  (let* ((storage (w-storage-of this)) (node (w-storage/node storage)) (id (w-read fmtid 16))
         (name (w-property-element-name id)) (element (w-storage-element node name))
         (store (and element (w-property-element-store (cdr element)))))
    (cond ((zerop out) #x80030009)
          ((w-storage-read-only? this) (w-put-u64 out 0) #x80030005)
          ((and store (w-store-property-set store id) (not (logtest mode #x1000))) (w-put-u64 out 0) #x80030050)
          (t (let* ((non-simple? (logtest flags 1))
                    (store (if (and element (eq (w-storage-node-p (cdr element)) non-simple?) store)
                               store
                               (progn (when element (setf (w-storage-node/elements node) (remove element (w-storage-node/elements node))))
                                      (w-property-element-ensure node name non-simple?))))
                    (set (w-property-set-new id (and (/= clsid 0) (w-read clsid 16)) flags)))
               (w-store-put-property-set store set)
               (w-put-u64 out (w-com/address (w-property-storage-new set store mode non-simple? (w-storage-root storage)
                                                                     (w-com-of this)
                                                                     (and non-simple? (cdr (w-storage-element node name))))))
               (let ((root (w-storage-root storage))) (when root (w-storage-touched root)))
               0)))))

(define-win32 w-property-set-open ("ole32.dll" "DjosPropertySetOpen") (this fmtid (mode :uint) out)
  "IPropertySetStorage::Open (D167): the property set FMTID opened with MODE at OUT: STG_E_FILENOTFOUND when there
is none, STG_E_ACCESSDENIED to write in a storage opened to read."
  (let* ((storage (w-storage-of this)) (id (w-read fmtid 16))
         (element (w-storage-element (w-storage/node storage) (w-property-element-name id)))
         (store (and element (w-property-element-store (cdr element))))
         (set (and store (w-store-property-set store id))))
    (cond ((zerop out) #x80030009)
          ((null set) (w-put-u64 out 0) #x80030002)
          ((and (/= (logand mode 3) 0) (w-storage-read-only? this)) (w-put-u64 out 0) #x80030005)
          (t (w-put-u64 out (w-com/address (w-property-storage-new set store mode (w-storage-node-p (cdr element))
                                                                   (w-storage-root storage) (w-com-of this)
                                                                   (and (w-storage-node-p (cdr element)) (cdr element)))))
             0))))

(define-win32 w-property-set-delete ("ole32.dll" :callback "DjosPropertySetDelete") (this fmtid)
  "IPropertySetStorage::Delete (D167): the property set FMTID deleted (its element too when it holds no other):
S_OK, STG_E_FILENOTFOUND, STG_E_ACCESSDENIED in a storage opened to read."
  (let* ((storage (w-storage-of this)) (node (w-storage/node storage)) (id (w-read fmtid 16))
         (element (w-storage-element node (w-property-element-name id)))
         (store (and element (w-property-element-store (cdr element)))))
    (cond ((or (null store) (null (w-store-property-set store id))) #x80030002)
          ((w-storage-read-only? this) #x80030005)
          (t (when (zerop (w-store-drop-property-set store id))
               (setf (w-storage-node/elements node) (remove element (w-storage-node/elements node))))
             (let ((root (w-storage-root storage))) (when root (w-storage-touched root)))
             0))))

(define-win32 w-property-set-enum ("ole32.dll" "DjosPropertySetEnum") (this out)
  "IPropertySetStorage::Enum (D167): an IEnumSTATPROPSETSTG of the storage's property sets in its elements' order."
  (let ((items (mapcar (lambda (found) (list (first found) (third found)))
                       (w-storage-property-sets (w-storage/node (w-storage-of this))))))
    (w-put-u64 out (w-com/address (w-com-new :property-set-enumerator (cons items items))))
    0))

;;; ---- the functions

(define-win32 w-fmtid-to-prop-stg-name ("ole32.dll" "FmtIdToPropStgName") (fmtid name)
  "The element name of the property set FMTID, its code 5 first, at NAME (D167): S_OK."
  (w-put-wstring name (w-property-element-name (w-read fmtid 16)))
  0)

(define-win32 w-prop-stg-name-to-fmtid ("ole32.dll" "PropStgNameToFmtId") ((name :wide) fmtid)
  "The FMTID of the property set element NAME (its code 5 first, or not) at FMTID (D167): S_OK, or
STG_E_INVALIDNAME for a character the names do not use."
  (let* ((bare (if (and name (plusp (length name)) (= (char-code (char name 0)) 5)) (subseq name 1) (or name "")))
         (id (w-property-name-fmtid bare)))
    (if id (progn (w-write fmtid id) 0) #x800300FC)))

(define-win32 w-stg-create-prop-set-stg ("ole32.dll" "StgCreatePropSetStg") (storage nil out)
  "The IPropertySetStorage of the IStorage STORAGE at OUT (D167; a DJOS storage's own): S_OK, or
STG_E_INVALIDPARAMETER for another program's storage."
  (let ((com (w-com-of storage)))
    (cond ((zerop out) #x80030009)
          ((and com (eq (w-com/kind com) :storage))
           (w-com-query com "0000013A-0000-0000-C000-000000000046" out))
          (t (w-put-u64 out 0) #x80030057))))

(defun w-property-holder-store (holder simple? &optional create?)
  "The stream a property set given as the IUnknown HOLDER (a DJOS stream, a DJOS storage for a non-simple set, the
program's own IStream for a SIMPLE? set, read through its methods, or the program's own IStorage for a non-simple
one, its CONTENTS stream made (CREATE?) or opened through its methods) is kept in, its root W-STORAGE, whether it
is non-simple, the mode, the non-simple set's storage node, the program's own stream, and the program's own
storage (their references the caller's); NIL for anything else, or for a program's storage without CONTENTS."
  (let ((com (w-com-of holder)))
    (case (and com (w-com/kind com))
      (:stream (let ((stream (w-com/state com))) (values (w-stream/store stream) (w-stream/root stream) nil (w-stream/mode stream))))
      (:storage (let ((storage (w-com/state com)))
                  (values (w-property-element-ensure (w-storage/node storage) "CONTENTS" nil) (w-storage-root storage) t
                          (w-storage/mode storage) (w-storage/node storage))))
      ((nil) (cond ((zerop holder) nil)
                   (simple? (let ((octets (w-stream-octets holder)))
                              (values (make-w-stream-store octets (length octets) 0 nil) nil nil #x12 nil holder)))
                   (t (let ((cell (w-allocate 8 t)))
                        (unwind-protect
                             (let ((iid (w-allocate 16)))
                               (w-write iid (w-guid-octets "0000000B-0000-0000-C000-000000000046"))
                               (multiple-value-prog1
                                   (unless (logbitp 31 (w-com-call holder 0 iid cell))               ; QueryInterface
                                        (let ((foreign (w-u64 cell)))
                                          (multiple-value-bind (result contents)
                                              (w-foreign-element foreign (if create? :create-stream :open-stream) "CONTENTS"
                                                                 (if create? #x1012 #x12))
                                            (if (logbitp 31 result)
                                                (progn (w-com-call foreign 2) nil)
                                                (let ((octets (if create? (w-byte-array 0) (w-stream-octets contents))))
                                                  (values (make-w-stream-store octets (length octets) 0 nil) nil t #x12 nil
                                                          contents foreign))))))
                                 (w-free iid)))
                          (w-free cell))))))
      (t nil))))

(define-win32 w-stg-create-prop-stg ("ole32.dll" :callback "StgCreatePropStg") (holder fmtid clsid (flags :uint) nil out)
  "A new property set FMTID of the class at CLSID with FLAGS in the stream (a DJOS storage for a non-simple set)
HOLDER, its IPropertyStorage at OUT (D167): S_OK, or STG_E_INVALIDPARAMETER for another program's object.  The
program's own stream is written at Commit and Release."
  (multiple-value-bind (store root non-simple? mode node foreign foreign-storage)
      (w-property-holder-store holder (not (logtest flags 1)) t)
    (if (null store)
        (progn (w-put-u64 out 0) #x80030057)
        (let ((set (w-property-set-new (w-read fmtid 16) (and (/= clsid 0) (w-read clsid 16)) flags)))
          (w-store-replace store (w-property-stream-octets (list set)))
          (when root (w-storage-touched root))
          (w-put-u64 out (w-com/address (w-property-storage-new set store mode non-simple? root (w-com-of holder) node foreign
                                                                foreign-storage)))
          0))))

(define-win32 w-stg-open-prop-stg ("ole32.dll" :callback "StgOpenPropStg") (holder fmtid (flags :uint) nil out)
  "The property set FMTID in the stream (a DJOS storage for a non-simple set) HOLDER, its IPropertyStorage at OUT
(D167): S_OK, STG_E_FILENOTFOUND, or STG_E_INVALIDPARAMETER for another program's object."
  (multiple-value-bind (store root non-simple? mode node foreign foreign-storage)
      (w-property-holder-store holder (not (logtest flags 1)))
    (let ((set (and store (w-store-property-set store (w-read fmtid 16)))))
      (cond ((null store) (w-put-u64 out 0) (if (and (logtest flags 1) (null (w-com-of holder)) (/= holder 0)) #x80030002 #x80030057))
            ((null set)
             (when foreign-storage (w-com-call foreign 2) (w-com-call foreign-storage 2))
             (w-put-u64 out 0) #x80030002)
            (t (w-put-u64 out (w-com/address (w-property-storage-new set store mode non-simple? root (w-com-of holder) node foreign
                                                                     foreign-storage)))
               0)))))
