;;; -*- mode: lisp; -*-
;;;; OLE Automation's values for Win32 programs (D167): BSTRs, SAFEARRAYs and VARIANTs (OLEAUT32), and references to
;;;; the interfaces they hold.  A SAFEARRAY is laid out as Windows lays it out, 16 bytes before its descriptor (the
;;;; element type at -4), its bounds in reverse of the order SafeArrayCreate takes them, the first given varying
;;;; fastest in memory.

(in-package "DJOS-SYSTEM")

;;; Flags of a VARIANT type
(defconstant +w-vt-vector+ #x1000 "VT_VECTOR.")
(defconstant +w-vt-array+ #x2000 "VT_ARRAY.")
(defconstant +w-vt-byref+ #x4000 "VT_BYREF.")

;;; ---- references to interfaces

(defun w-interface-add-ref (address)
  "AddRef of the interface at ADDRESS: a DJOS object counted, a program's called (when a call can be made)."
  (unless (zerop address)
    (let ((com (w-com-of address)))
      (cond (com (incf (w-com/refs com)))
            (*w-invokes* (w-com-call address 1))))))

(defun w-interface-release (address)
  "Release of the interface at ADDRESS: a DJOS object's reference let go, a program's called (when a call can be
made)."
  (unless (zerop address)
    (let ((com (w-com-of address)))
      (cond (com (w-com-unref com))
            (*w-invokes* (w-com-call address 2))))))

;;; ---- BSTRs

(defun w-new-bstr (units)
  "A new BSTR of the UTF-16 UNITS in the program's heap: its address (after the length word)."
  (let ((address (w-allocate (+ 4 (* 2 (1+ (length units)))))))
    (w-put-u32 address (* 2 (length units)))
    (w-put-wstring (+ address 4) units)
    (+ address 4)))

(defun w-bstr-units (bstr)
  "The UTF-16 units of the BSTR at BSTR (its length word's count), or an empty string for NULL."
  (if (zerop bstr) "" (w-read-units bstr (floor (w-u32 (- bstr 4)) 2))))

(define-win32 w-sys-alloc-string ("oleaut32.dll" "SysAllocString") (text)
  "A new BSTR of the wide string at TEXT (D167), or NULL for NULL."
  (if (zerop text) 0 (w-new-bstr (w-wstring text))))

(define-win32 w-sys-alloc-string-len ("oleaut32.dll" "SysAllocStringLen") (text (count :uint))
  "A new BSTR of COUNT characters from TEXT (zeros for NULL)."
  (w-new-bstr (if (zerop text) (make-string count :initial-element (code-char 0)) (w-read-units text count))))

(define-win32 w-sys-free-string ("oleaut32.dll" "SysFreeString") (bstr)
  "Free the BSTR at BSTR."
  (unless (zerop bstr) (w-free (- bstr 4))) 0)

(define-win32 w-sys-string-len ("oleaut32.dll" "SysStringLen") (bstr)
  "The characters of the BSTR at BSTR (0 for NULL)."
  (if (zerop bstr) 0 (floor (w-u32 (- bstr 4)) 2)))

(define-win32 w-sys-string-byte-len ("oleaut32.dll" "SysStringByteLen") (bstr)
  "The bytes of the BSTR at BSTR (0 for NULL)."
  (if (zerop bstr) 0 (w-u32 (- bstr 4))))

;;; ---- SAFEARRAYs

(defconstant +w-fadf-have-vartype+ #x80 "FADF_HAVEVARTYPE: the element type is kept 4 bytes before the descriptor.")

(defparameter +w-safe-array-features+ '((8 . #x100) (13 . #x200) (9 . #x400) (12 . #x800))
  "The fFeatures of a SAFEARRAY of BSTRs, IUnknowns, IDispatches and VARIANTs.")

(defun w-safe-array-element-bytes (vt)
  "The bytes of one element of a SAFEARRAY of VT, or NIL for a type DJOS does not make arrays of."
  (or (w-variant-element-bytes vt) (and (= vt 1) 0)))

(defun w-safe-array-descriptor (dimensions)
  "A new zeroed SAFEARRAY descriptor of DIMENSIONS, 16 bytes after its allocation's start: its address."
  (let ((base (w-allocate (+ 16 24 (* 8 (max 1 dimensions))) t)))
    (w-put-u16 (+ base 16) dimensions)
    (+ base 16)))

(defun w-safe-array-bounds (array)
  "The bounds of ARRAY, (count . lower bound) each, in the order SafeArrayCreate took them."
  (let ((dimensions (w-u16 array)))
    (let collect ((k 0) (bounds '()))
      (if (= k dimensions)
          bounds
          (collect (+ k 1) (cons (cons (w-u32 (+ array 24 (* 8 k))) (w-s32 (w-u32 (+ array 28 (* 8 k))))) bounds))))))

(defun w-safe-array-put-bounds (array bounds)
  "Write BOUNDS, in SafeArrayCreate's order, into the descriptor ARRAY (reversed, as Windows keeps them)."
  (let next ((k (1- (length bounds))) (bounds bounds))
    (when bounds
      (w-put-u32 (+ array 24 (* 8 k)) (car (first bounds)))
      (w-put-u32 (+ array 28 (* 8 k)) (ldb (byte 32 0) (cdr (first bounds))))
      (next (- k 1) (rest bounds)))))

(defun w-safe-array-count (array)
  "How many elements ARRAY has."
  (fold-left #'* 1 (mapcar #'car (w-safe-array-bounds array))))

(defun w-safe-array-vt (array)
  "The element type of ARRAY: the one kept before it, else what its features say, else NIL."
  (let ((features (w-u16 (+ array 2))))
    (if (logtest features +w-fadf-have-vartype+)
        (w-u32 (- array 4))
        (car (find-if (lambda (entry) (logtest features (cdr entry))) +w-safe-array-features+)))))

(defun w-safe-array-alloc-data (array)
  "Give the descriptor ARRAY zeroed room for its elements."
  (w-put-u64 (+ array 16) (w-allocate (max 1 (* (w-u32 (+ array 4)) (w-safe-array-count array))) t)))

(defun w-safe-array-new (vt bounds)
  "A new SAFEARRAY of VT with BOUNDS ((count . lower) each, as SafeArrayCreate takes them), its elements zero: its
address, or 0 for a type DJOS does not make arrays of."
  (let ((size (w-safe-array-element-bytes vt)))
    (if (or (null size) (zerop size) (null bounds))
        0
        (let ((array (w-safe-array-descriptor (length bounds))))
          (w-put-u16 (+ array 2) (logior +w-fadf-have-vartype+ (or (cdr (assoc vt +w-safe-array-features+)) 0)))
          (w-put-u32 (+ array 4) size)
          (w-put-u32 (- array 4) vt)
          (w-safe-array-put-bounds array bounds)
          (w-safe-array-alloc-data array)
          array))))

(defun w-safe-array-make (vt bounds elements)
  "A new SAFEARRAY of VT with BOUNDS holding ELEMENTS (data as a vector's elements are) in memory order."
  (let ((array (w-safe-array-new vt bounds)))
    (unless (zerop array)
      (let ((size (w-u32 (+ array 4))))
        (let next ((at (w-u64 (+ array 16))) (items elements))
          (when items
            (w-put-variant-element at vt (first items))
            (next (+ at size) (rest items))))))
    array))

(defun w-safe-array-contents (array vt)
  "ARRAY's (bounds . elements), elements in memory order as a vector's are read."
  (let ((size (w-u32 (+ array 4))) (data (w-u64 (+ array 16))) (count (w-safe-array-count array)))
    (cons (w-safe-array-bounds array)
          (let collect ((k 0) (items '()))
            (if (= k count)
                (nreverse items)
                (collect (+ k 1) (cons (w-variant-element (+ data (* k size)) vt) items)))))))

(defun w-safe-array-clear-element (at vt)
  "Free what the element of VT at AT holds, and zero it."
  (case vt
    (8 (w-free-variant-element at 8))
    (12 (w-clear-propvariant at))
    ((9 13) (w-interface-release (w-u64 at))))
  (w-write at (zero-octets (or (w-safe-array-element-bytes vt) 0))))

(defun w-safe-array-clear-data (array)
  "Free what ARRAY's elements hold."
  (let ((vt (w-safe-array-vt array)) (size (w-u32 (+ array 4))) (data (w-u64 (+ array 16))))
    (when (and vt (/= data 0) (member vt '(8 9 12 13)))
      (dotimes (k (w-safe-array-count array))
        (w-safe-array-clear-element (+ data (* k size)) vt)))))

(defun w-safe-array-free (array)
  "Free ARRAY: what its elements hold, its data and its descriptor."
  (w-safe-array-clear-data array)
  (let ((data (w-u64 (+ array 16)))) (unless (zerop data) (w-free data)))
  (w-free (- array 16)))

(defun w-safe-array-element-at (array indices)
  "The address of ARRAY's element at the indices at INDICES (a LONG each, the first for the first bound
SafeArrayCreate took, which varies fastest), or NIL when one is out of its bounds."
  (let ((size (w-u32 (+ array 4))))
    (let next ((k 0) (bounds (w-safe-array-bounds array)) (offset 0) (stride 1))
      (if (null bounds)
          (+ (w-u64 (+ array 16)) (* offset size))
          (destructuring-bind (count . lower) (first bounds)
            (let ((index (- (w-s32 (w-u32 (+ indices (* 4 k)))) lower)))
              (and (< -1 index count)
                   (next (+ k 1) (rest bounds) (+ offset (* index stride)) (* stride count)))))))))

(define-win32 w-safe-array-create ("oleaut32.dll" "SafeArrayCreate") ((vt :uint) (dimensions :uint) bounds)
  "A new SAFEARRAY of VT with the DIMENSIONS SAFEARRAYBOUNDs at BOUNDS, its elements zero (D167): its address, or NULL."
  (w-safe-array-new (logand vt #xFFFF)
                    (let collect ((k 0) (items '()))
                      (if (= k dimensions)
                          (nreverse items)
                          (collect (+ k 1) (cons (cons (w-u32 (+ bounds (* 8 k))) (w-s32 (w-u32 (+ bounds 4 (* 8 k))))) items))))))

(define-win32 w-safe-array-create-vector ("oleaut32.dll" "SafeArrayCreateVector") ((vt :uint) lower (count :uint))
  "A new one-dimensional SAFEARRAY of VT with COUNT elements from LOWER: its address, or NULL."
  (w-safe-array-new (logand vt #xFFFF) (list (cons count (w-s32 lower)))))

(define-win32 w-safe-array-alloc-descriptor ("oleaut32.dll" "SafeArrayAllocDescriptor") ((dimensions :uint) out)
  "A new SAFEARRAY descriptor of DIMENSIONS, no data, at OUT: S_OK, E_INVALIDARG for none."
  (if (zerop dimensions) +w-e-invalid-argument+ (progn (w-put-u64 out (w-safe-array-descriptor dimensions)) 0)))

(define-win32 w-safe-array-allocate-data ("oleaut32.dll" "SafeArrayAllocData") (array)
  "Room for the elements of the descriptor ARRAY (its element size and bounds set): S_OK."
  (if (zerop array) +w-e-invalid-argument+ (progn (w-safe-array-alloc-data array) 0)))

(define-win32 w-safe-array-destroy ("oleaut32.dll" "SafeArrayDestroy") (array)
  "Free ARRAY and what it holds: S_OK, DISP_E_ARRAYISLOCKED while it is locked."
  (cond ((zerop array) 0)
        ((plusp (w-u32 (+ array 8))) #x8002000D)
        (t (w-safe-array-free array) 0)))

(define-win32 w-safe-array-destroy-data ("oleaut32.dll" "SafeArrayDestroyData") (array)
  "Free ARRAY's elements and what they hold, keeping its descriptor: S_OK, DISP_E_ARRAYISLOCKED while it is locked."
  (cond ((zerop array) 0)
        ((plusp (w-u32 (+ array 8))) #x8002000D)
        (t (w-safe-array-clear-data array)
           (let ((data (w-u64 (+ array 16)))) (unless (zerop data) (w-free data)))
           (w-put-u64 (+ array 16) 0)
           0)))

(define-win32 w-safe-array-destroy-descriptor ("oleaut32.dll" "SafeArrayDestroyDescriptor") (array)
  "Free ARRAY's descriptor: S_OK, DISP_E_ARRAYISLOCKED while it is locked."
  (cond ((zerop array) 0)
        ((plusp (w-u32 (+ array 8))) #x8002000D)
        (t (w-free (- array 16)) 0)))

(define-win32 w-safe-array-get-dim ("oleaut32.dll" "SafeArrayGetDim") (array)
  "ARRAY's dimensions."
  (if (zerop array) 0 (w-u16 array)))

(define-win32 w-safe-array-get-elemsize ("oleaut32.dll" "SafeArrayGetElemsize") (array)
  "The bytes of one of ARRAY's elements."
  (if (zerop array) 0 (w-u32 (+ array 4))))

(defun w-safe-array-bound (array dimension out upper?)
  "SafeArrayGetLBound's and GetUBound's work: dimension DIMENSION's (from 1, in SafeArrayCreate's order) lower or
UPPER? bound at OUT: S_OK, or DISP_E_BADINDEX."
  (let ((bound (and (/= array 0) (<= 1 dimension (w-u16 array)) (nth (1- dimension) (w-safe-array-bounds array)))))
    (if (null bound)
        #x8002000B
        (progn (w-put-u32 out (ldb (byte 32 0) (if upper? (+ (cdr bound) (car bound) -1) (cdr bound)))) 0))))

(define-win32 w-safe-array-get-lbound ("oleaut32.dll" "SafeArrayGetLBound") (array (dimension :uint) out)
  "The lower bound of ARRAY's DIMENSION at OUT (W-SAFE-ARRAY-BOUND)."
  (w-safe-array-bound array dimension out nil))

(define-win32 w-safe-array-get-ubound ("oleaut32.dll" "SafeArrayGetUBound") (array (dimension :uint) out)
  "The upper bound of ARRAY's DIMENSION at OUT (W-SAFE-ARRAY-BOUND)."
  (w-safe-array-bound array dimension out t))

(define-win32 w-safe-array-lock ("oleaut32.dll" "SafeArrayLock") (array)
  "Count a lock of ARRAY: S_OK."
  (if (zerop array) +w-e-invalid-argument+ (progn (w-put-u32 (+ array 8) (1+ (w-u32 (+ array 8)))) 0)))

(define-win32 w-safe-array-unlock ("oleaut32.dll" "SafeArrayUnlock") (array)
  "Let go of a lock of ARRAY: S_OK, E_UNEXPECTED when it has none."
  (cond ((zerop array) +w-e-invalid-argument+)
        ((zerop (w-u32 (+ array 8))) +w-e-unexpected+)
        (t (w-put-u32 (+ array 8) (1- (w-u32 (+ array 8)))) 0)))

(define-win32 w-safe-array-access-data ("oleaut32.dll" "SafeArrayAccessData") (array out)
  "Lock ARRAY and put its data's address at OUT: S_OK."
  (if (zerop array)
      +w-e-invalid-argument+
      (progn (w-put-u32 (+ array 8) (1+ (w-u32 (+ array 8)))) (w-put-u64 out (w-u64 (+ array 16))) 0)))

(define-win32 w-safe-array-unaccess-data ("oleaut32.dll" "SafeArrayUnaccessData") (array)
  "Let go of SafeArrayAccessData's lock of ARRAY: S_OK, E_UNEXPECTED when it has none."
  (cond ((zerop array) +w-e-invalid-argument+)
        ((zerop (w-u32 (+ array 8))) +w-e-unexpected+)
        (t (w-put-u32 (+ array 8) (1- (w-u32 (+ array 8)))) 0)))

(define-win32 w-safe-array-ptr-of-index ("oleaut32.dll" "SafeArrayPtrOfIndex") (array indices out)
  "The address of ARRAY's element at INDICES at OUT: S_OK, or DISP_E_BADINDEX."
  (let ((at (and (/= array 0) (w-safe-array-element-at array indices))))
    (if at (progn (w-put-u64 out at) 0) #x8002000B)))

(define-win32 w-safe-array-get-element ("oleaut32.dll" "SafeArrayGetElement") (array indices out)
  "A copy of ARRAY's element at INDICES at OUT (a new BSTR, a VARIANT copied, an interface counted): S_OK, or
DISP_E_BADINDEX."
  (let ((at (and (/= array 0) (w-safe-array-element-at array indices))) (vt (and (/= array 0) (w-safe-array-vt array))))
    (cond ((null at) #x8002000B)
          ((eql vt 8) (w-put-u64 out (let ((bstr (w-u64 at))) (if (zerop bstr) 0 (w-new-bstr (w-bstr-units bstr))))) 0)
          ((eql vt 12) (w-variant-copy-into out at))
          ((member vt '(9 13)) (w-interface-add-ref (w-u64 at)) (w-put-u64 out (w-u64 at)) 0)
          (t (w-write out (w-read at (w-u32 (+ array 4)))) 0))))

(define-win32 w-safe-array-put-element ("oleaut32.dll" "SafeArrayPutElement") (array indices value)
  "VALUE as ARRAY's element at INDICES, what was there freed: for BSTRs VALUE is the BSTR (copied), for interfaces
the interface (counted), for VARIANTs the VARIANT's address (copied), else the data's: S_OK, or DISP_E_BADINDEX."
  (let ((at (and (/= array 0) (w-safe-array-element-at array indices))) (vt (and (/= array 0) (w-safe-array-vt array))))
    (cond ((null at) #x8002000B)
          ((eql vt 8) (w-safe-array-clear-element at 8)
           (w-put-u64 at (if (zerop value) 0 (w-new-bstr (w-bstr-units value)))) 0)
          ((eql vt 12) (w-safe-array-clear-element at 12) (w-variant-copy-into at value))
          ((member vt '(9 13)) (w-interface-add-ref value) (w-safe-array-clear-element at vt) (w-put-u64 at value) 0)
          (t (w-write at (w-read value (w-u32 (+ array 4)))) 0))))

(define-win32 w-safe-array-copy ("oleaut32.dll" "SafeArrayCopy") (array out)
  "A copy of ARRAY and what it holds at OUT: S_OK."
  (if (zerop array)
      (progn (w-put-u64 out 0) 0)
      (let* ((vt (w-safe-array-vt array)) (copy (w-safe-array-new vt (w-safe-array-bounds array))))
        (unless (zerop copy)
          (let ((size (w-u32 (+ array 4))) (from (w-u64 (+ array 16))) (to (w-u64 (+ copy 16))))
            (dotimes (k (w-safe-array-count array))
              (let ((source (+ from (* k size))) (target (+ to (* k size))))
                (case vt
                  (8 (let ((bstr (w-u64 source))) (w-put-u64 target (if (zerop bstr) 0 (w-new-bstr (w-bstr-units bstr))))))
                  (12 (w-variant-copy-into target source))
                  ((9 13) (w-interface-add-ref (w-u64 source)) (w-put-u64 target (w-u64 source)))
                  (t (w-write target (w-read source size))))))))
        (w-put-u64 out copy)
        (if (zerop copy) +w-e-out-of-memory+ 0))))

(define-win32 w-safe-array-get-vartype ("oleaut32.dll" "SafeArrayGetVartype") (array out)
  "ARRAY's element type at OUT: S_OK, or E_INVALIDARG when it does not say."
  (let ((vt (and (/= array 0) (w-safe-array-vt array))))
    (if vt (progn (w-put-u16 out vt) 0) +w-e-invalid-argument+)))

;;; ---- VARIANTs

(defun w-variant-copy-into (target source)
  "VariantCopy's work: the VARIANT at SOURCE copied to TARGET (an array, a BSTR, a DECIMAL copied, an interface
counted, a reference as it is): S_OK, or DISP_E_BADVARTYPE for a type DJOS does not keep."
  (let ((type (w-u16 source)))
    (cond ((or (member type '(9 13)) (logtest type +w-vt-byref+))
           (when (member type '(9 13)) (w-interface-add-ref (w-u64 (+ source 8))))
           (w-write target (w-read source 24))
           0)
          (t (let ((value (w-propvariant-value source)))
               (if (eq value :unsupported)
                   #x80020008
                   (progn (w-put-propvariant target value) 0)))))))

(define-win32 w-variant-init ("oleaut32.dll" "VariantInit") (variant)
  "Make the VARIANT at VARIANT VT_EMPTY."
  (unless (zerop variant) (w-put-u16 variant 0))
  0)

(define-win32 w-variant-clear ("oleaut32.dll" "VariantClear") (variant)
  "Free what the VARIANT at VARIANT holds (a reference's target is not its) and make it VT_EMPTY: S_OK."
  (cond ((zerop variant) 0)
        ((logtest (w-u16 variant) +w-vt-byref+) (w-write variant (zero-octets 24)) 0)
        ((member (w-u16 variant) '(9 13)) (w-interface-release (w-u64 (+ variant 8))) (w-write variant (zero-octets 24)) 0)
        (t (w-clear-propvariant variant))))

(define-win32 w-variant-copy ("oleaut32.dll" "VariantCopy") (target source)
  "TARGET freed (VariantClear), then a copy of the VARIANT at SOURCE (W-VARIANT-COPY-INTO): S_OK."
  (unless (= target source)
    (if (logtest (w-u16 target) +w-vt-byref+) (w-write target (zero-octets 24)) (w-clear-propvariant target))
    (w-variant-copy-into target source)))
