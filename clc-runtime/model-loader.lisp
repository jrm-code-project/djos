;;; -*- mode: lisp; -*-
;;; The model disk (DECISIONS.md D241): a disk that is a GGUF file, a language model with its weights, from the first sector
;;; on.  MOUNT-DISKS calls DISCOVER-MODEL-DISK, which gives byte N of the file the address +MODEL-WINDOW-BASE+ + N and makes
;;; *ACTIVE-MODEL* from its header.  The weights stay where they are: a tensor's data is an array over those addresses (D240).
;;;
;;; The disk is read on demand, 64 KiB at a time.  Past a limit each piece takes the place of the one read longest ago, so a
;;; model may be larger than the memory.  Nothing can write there: a store is a MEMORY-FAULT-ERROR.

(in-package "DJOS-SYSTEM")

;;; ---- the disk's addresses, filled on demand

(defconstant +model-window-base+ #.djos-constants:+model-window-base+ "192 GiB mark: the address of the model disk's first byte.")
(defconstant +model-piece-bytes+ (* 64 1024) "What a fault reads, and eviction gives up: as much as one request takes.")

(defstruct (model-window (:conc-name model-window/) (:predicate model-window?)
                         (:constructor make-model-window (device end ring)) (:copier nil))
  "The addresses of a model disk, and which pieces of it are in memory."
  (device nil :read-only t)
  (end nil :read-only t)                ; the address after the disk's last byte
  (ring nil :read-only t)               ; the addresses of the pieces in memory, COUNT of them from index OLDEST on, around the end
  (oldest 0)
  (count 0)
  (reads 0))                            ; pieces read so far

(defmethod print-object ((window model-window) stream)
  "Show the disk, its addresses and how much of it is in memory."
  (print-unreadable-object (window stream :type t)
    (format stream "#x~X-#x~X, ~A, ~D of at most ~D MiB resident" +model-window-base+ (model-window/end window)
            (block-device/name (model-window/device window))
            (floor (* (model-window/count window) +model-piece-bytes+) 1048576)
            (floor (* (length (model-window/ring window)) +model-piece-bytes+) 1048576))))

(defvar *model-window* nil "The MODEL-WINDOW of the model disk, or NIL without one.")
(defvar *model-lock* (make-mutex :name "model disk") "Guards *MODEL-WINDOW*'s ring and the page tables behind it.")

(defun model-piece-pages (window piece)
  "The pages of the piece at address PIECE: fewer than usual at the disk's end."
  (ceiling (min +model-piece-bytes+ (- (model-window/end window) piece)) +region-page+))

(defun %evict-model-piece (window)
  "Under the model lock, give back the memory of the piece read longest ago; NIL when there is none."
  (let ((ring (model-window/ring window)) (oldest (model-window/oldest window)))
    (when (plusp (model-window/count window))
      (let ((piece (svref ring oldest)))
        (%region-unmap piece (model-piece-pages window piece)))
      (setf (model-window/oldest window) (mod (1+ oldest) (length ring)))
      (decf (model-window/count window))
      t)))

(defun %read-model-piece (window piece)
  "Under the model lock, copy the piece at address PIECE from the disk to its pages' frames, which nobody can see yet."
  (let* ((device (model-window/device window))
         (bytes (min +model-piece-bytes+ (- (model-window/end window) piece))))
    (let next ((done 0))
      (when (< done bytes)
        (let ((count (min (block-device/max-bytes device) (- bytes done))))
          (call-with-block-input device (ash (- (+ piece done) +model-window-base+) -9) (ash count -9)
            (lambda (buffer)
              (let copy ((at 0))
                (when (< at count)
                  (%lap ((:rdi (logandc2 (%region-query (+ piece done at)) (1- +region-page+)) :raw) (:rsi (+ buffer at) :raw)
                         (:rcx (min +region-page+ (- count at)) :raw))
                      nil
                    (rep (movs :byte)))
                  (copy (+ at +region-page+))))))
          (next (+ done count)))))))

(defun %model-piece-in (window piece)
  "Under the model lock, bring the piece at address PIECE into memory, at the cost of older ones if there is no room."
  (let ((ring (model-window/ring window)) (pages (model-piece-pages window piece)) (done nil))
    (when (= (model-window/count window) (length ring)) (%evict-model-piece window))
    (let next ()
      (let ((mapped (%region-map piece pages 0 -1)))
        (when (< mapped pages)
          (%region-unmap piece mapped)
          (unless (%evict-model-piece window) (error "No memory for the model disk"))
          (next))))
    (unwind-protect
         (progn
           (%read-model-piece window piece)
           (%region-protect piece pages (region-protection-bits :read))
           (setf (svref ring (mod (+ (model-window/oldest window) (model-window/count window)) (length ring))) piece)
           (incf (model-window/count window))
           (incf (model-window/reads window))
           (setq done t))
      (unless done (%region-unmap piece pages)))))

(defun handle-model-page-fault (address code)
  "Bring in what a read at ADDRESS on the model disk needs; NIL, for any other access or address, if the fault is no such
read.  Another thread may have answered it meanwhile."
  (let ((window *model-window*))
    (when (and window (zerop (logand code #x1e))          ; a read: no write, ring 3, reserved bit or instruction fetch
               (<= +model-window-base+ address) (< address (model-window/end window)))
      (call-with-io-mutex *model-lock*
        (lambda ()
          (when (minusp (%region-query address))
            (%model-piece-in window (logandc2 address (1- +model-piece-bytes+))))))
      t)))

(defun model-window-vacant? (end)
  "Whether nothing else has addresses from +MODEL-WINDOW-BASE+ to END: RAM and devices are identity-mapped there when the
machine has them so high, and MOUNT-SLS can be told to use them."
  (and (or (<= (interrupt-field #.(djos-constants:interrupt-offset :sls-end)) +model-window-base+)
           (<= end (interrupt-field #.(djos-constants:interrupt-offset :sls-start))))
       (%with-kernel-lock
         (let* ((root (kernel-pml4))
                (pdpt (entry-frame (%mem-ref32 root) (%mem-ref32 (+ root 4)))))
           (let next ((at +model-window-base+))
             (or (>= at end)
                 (and (zerop (%word (+ pdpt (* 8 (ash at #.(- djos-constants:+pdpt-shift+))))))
                      (next (+ at #.(ash 1 djos-constants:+pdpt-shift+))))))))))

(defun map-model-disk (device limit)
  "Give the bytes of DEVICE their addresses, with at most LIMIT bytes of them in memory, but at least two pieces: one
instruction's operand can lie on the border between two."
  (let* ((bytes (* +block-sector-bytes+ (block-device/sectors device))) (end (+ +model-window-base+ bytes)))
    (when (> bytes #.djos-constants:+model-window-bytes+) (error "~A is too large: ~D bytes" (block-device/name device) bytes))
    (unless (model-window-vacant? end) (error "Something is mapped between #x~X and #x~X" +model-window-base+ end))
    (setq *model-window*
          (make-model-window device end
                             (make-array (max 2 (floor (min limit (round-up bytes +model-piece-bytes+)) +model-piece-bytes+))
                                         :initial-element nil)))))

;;; ---- GGUF (https://github.com/ggml-org/ggml/blob/master/docs/gguf.md): little-endian, and nothing aligned but the data

(defconstant +gguf-magic+ #x46554747 "The characters GGUF.")
(defconstant +ggml-max-dims+ 4 "GGML_MAX_DIMS: the most dimensions of a tensor.")
(defconstant +gguf-default-alignment+ 32 "GGUF_DEFAULT_ALIGNMENT, when the metadata have no general.alignment.")

(defparameter *gguf-value-types*
  '((unsigned-byte 8) (signed-byte 8) (unsigned-byte 16) (signed-byte 16) (unsigned-byte 32) (signed-byte 32) single-float
    boolean string vector (unsigned-byte 64) (signed-byte 64) double-float)
  "The types of metadata values by their numbers, gguf_metadata_value_type.")

(defparameter *ggml-types*
  '((0 :f32 1 4 single-float) (1 :f16 1 2 (unsigned-byte 16)) (2 :q4-0 32 18) (3 :q4-1 32 20) (6 :q5-0 32 22) (7 :q5-1 32 24)
    (8 :q8-0 32 34) (9 :q8-1 32 36) (10 :q2-k 256 84) (11 :q3-k 256 110) (12 :q4-k 256 144) (13 :q5-k 256 176)
    (14 :q6-k 256 210) (15 :q8-k 256 292) (16 :iq2-xxs 256 66) (17 :iq2-xs 256 74) (18 :iq3-xxs 256 98) (19 :iq1-s 256 50)
    (20 :iq4-nl 32 18) (21 :iq3-s 256 110) (22 :iq2-s 256 82) (23 :iq4-xs 256 136) (24 :i8 1 1) (25 :i16 1 2 (unsigned-byte 16))
    (26 :i32 1 4 (unsigned-byte 32)) (27 :i64 1 8 (unsigned-byte 64)) (28 :f64 1 8 double-float) (29 :iq1-m 256 56)
    (30 :bf16 1 2 (unsigned-byte 16)) (34 :tq1-0 256 54) (35 :tq2-0 256 66) (39 :mxfp4 32 17) (40 :nvfp4 64 36)
    (41 :q1-0 128 18) (42 :q2-0 64 18) (43 :f8-e4m3 1 1) (143 :ptq1-0 128 28))
  "GGML's tensor types (enum ggml_type, GGML_QUANT_SIZES): number, name, the elements in a block, the bytes of a block and,
unless it is an octet, the element type of an array over them.  16-bit floats and signed integers are read as their bits,
since arrays over memory have no such elements.")

(defun gguf-span (address bytes)
  "ADDRESS, after making sure that BYTES bytes from there are on the model disk: the lengths in a damaged header can be anything."
  (unless (<= address (+ address bytes) (model-window/end *model-window*))
    (error "Damaged GGUF file: ~D bytes at byte ~D are not on the disk" bytes (- address +model-window-base+)))
  address)

(defun gguf-u32 (address) "The 32-bit word at ADDRESS on the model disk." (%mem-ref32 (gguf-span address 4)))
(defun gguf-u64 (address) "The 64-bit word at ADDRESS on the model disk." (%word (gguf-span address 8)))

(defun gguf-string-end (address)
  "The address after the string at ADDRESS: its length, 64 bits, and its bytes."
  (let ((bytes (gguf-u64 address)))
    (+ (gguf-span (+ address 8) bytes) bytes)))

(defun gguf-string (address)
  "The UTF-8 string at ADDRESS."
  (let* ((end (gguf-string-end address)) (bytes (%memory-bytes (+ address 8) (- end address 8))))
    (octets-to-string bytes)))

(defun gguf-value-type (number)
  "The type of metadata values that NUMBER stands for."
  (or (and (< number (length *gguf-value-types*)) (nth number *gguf-value-types*))
      (error "Damaged GGUF file: ~D is no type of metadata" number)))

(defun gguf-value-bytes (type)
  "The bytes a metadata value of TYPE takes, or NIL if that depends on the value."
  (case type
    (boolean 1)
    ((string vector) nil)
    (t (or (element-byte-size type) (floor (second type) 8)))))

(defun gguf-array-head (address)
  "The element type of the metadata array at ADDRESS, the number of its elements and the address of the first."
  (values (gguf-value-type (gguf-u32 address)) (gguf-u64 (+ address 4)) (+ address 12)))

(defun gguf-strings-end (address count)
  "The address after the COUNT strings that begin at ADDRESS.  Every boot walks a vocabulary's hundreds of thousands, so this
only adds up their lengths; what passes the disk's end is found at the next step, or by the caller's next GGUF-SPAN."
  (let ((last (- (model-window/end *model-window*) 8)))
    (let next ((left count) (at (gguf-span address (* 8 count))))
      (cond ((eql left 0) at)
            ((> at last) (gguf-span at 8))
            (t (next (1- left) (+ at 8 (%word at))))))))

(defun gguf-value-end (type address)
  "The address after the metadata value of TYPE at ADDRESS.  Only the lengths of an array's strings are read."
  (case type
    (string (gguf-string-end address))
    (vector (multiple-value-bind (type count first) (gguf-array-head address)
              (let ((bytes (gguf-value-bytes type)))
                (cond (bytes (+ (gguf-span first (* count bytes)) (* count bytes)))
                      ((eq type 'string) (gguf-strings-end first count))
                      (t (error "GGUF arrays of arrays are not supported"))))))
    (t (let ((bytes (gguf-value-bytes type))) (+ (gguf-span address bytes) bytes)))))

(defun gguf-value (type address)
  "The metadata value of TYPE at ADDRESS, whose end is known to be on the disk.  An array becomes a fresh simple vector."
  (case type
    (boolean (plusp (%mem-ref8 address)))
    (string (gguf-string address))
    (vector (multiple-value-bind (type count first) (gguf-array-head address)
              (let ((values (make-array count)))
                (let next ((i 0) (at first))
                  (cond ((= i count) values)
                        (t (setf (svref values i) (gguf-value type at))
                           (next (1+ i) (gguf-value-end type at))))))))
    (t (if (element-byte-size type)
           (raw-element type address)
           (let* ((bits (second type)) (n (raw-element `(unsigned-byte ,bits) address)))
             (if (logbitp (1- bits) n) (- n (ash 1 bits)) n))))))

(defun read-gguf-metadata (address count)
  "The COUNT metadata pairs at ADDRESS, as a table from a key to the type and the address of its value, and the address after
them.  Values are decoded when asked for: a vocabulary has hundreds of thousands of strings."
  (let ((metadata (make-hash-table :test #'equal)))
    (let next ((left count) (at address))
      (if (eql left 0)
          (values metadata at)
          (let* ((number (gguf-string-end at)) (type (gguf-value-type (gguf-u32 number))) (value (+ number 4)))
            (setf (gethash (gguf-string at) metadata) (cons type value))
            (next (1- left) (gguf-value-end type value)))))))

;;; ---- tensors

(defstruct (tensor (:conc-name tensor/) (:predicate tensor?) (:constructor make-tensor (name type dimensions data))
                   (:copier nil))
  "A tensor of a model.  DATA is an array over its bytes on the model disk; ARRAY-RAW-ADDRESS gives their address.  Its
elements are the tensor's own if they are as large as a number; the last dimension of a quantized tensor's array, of octets,
counts the bytes of a row instead."
  (name nil :read-only t)
  (type nil :read-only t)               ; a name in *GGML-TYPES*
  (dimensions nil :read-only t)         ; as Lisp lists them, the one that varies fastest last; GGUF has them the other way round
  (data nil :read-only t))

(defun tensor-address (tensor)
  "The address of TENSOR's first byte."
  (array-raw-address (tensor/data tensor)))

(defmethod print-object ((tensor tensor) stream)
  "Show the name, type, dimensions and address, but not the data."
  (print-unreadable-object (tensor stream :type t)
    (format stream "~A ~A ~S at #x~X" (tensor/name tensor) (tensor/type tensor) (tensor/dimensions tensor) (tensor-address tensor))))

(defun tensor-at (name number extents address)
  "The tensor NAME of GGML's type NUMBER whose data are at ADDRESS.  EXTENTS are its dimensions as GGUF has them, the one that
varies fastest first."
  (destructuring-bind (type block-elements block-bytes &optional (element-type '(unsigned-byte 8)))
      (or (cdr (assoc number *ggml-types*)) (error "~A has GGML's type ~D, which DJOS does not know" name number))
    (destructuring-bind (row &rest outer) extents
      (multiple-value-bind (blocks rest) (floor row block-elements)
        (unless (and (every #'plusp extents) (zerop rest)) (error "Damaged GGUF file: ~A has dimensions ~S" name extents))
        (let ((outer (reverse outer)) (row-bytes (* blocks block-bytes)))
          (gguf-span address (fold-left #'* row-bytes outer))
          (make-tensor name type (append outer (list row))
                       (make-array (append outer (list (floor row-bytes (element-byte-size element-type))))
                                   :element-type element-type :displaced-to address)))))))

(defun read-tensor-descriptor (address)
  "The arguments of TENSOR-AT from the descriptor at ADDRESS, with the offset among the data as the last, and the address after it."
  (let* ((rank-at (gguf-string-end address)) (rank (gguf-u32 rank-at)) (type-at (+ rank-at 4 (* 8 rank))))
    (unless (<= 1 rank +ggml-max-dims+) (error "Damaged GGUF file: a tensor of ~D dimensions" rank))
    (values (list (gguf-string address) (gguf-u32 type-at)
                  (map-range 0 rank (lambda (i) (gguf-u64 (+ rank-at 4 (* 8 i)))))
                  (gguf-u64 (+ type-at 4)))
            (+ type-at 12))))

(defun read-gguf-tensors (address count alignment)
  "The COUNT tensors whose descriptors are at ADDRESS.  Their data begin at the next multiple of ALIGNMENT after those."
  (let next ((left count) (at address) (descriptors '()))
    (if (plusp left)
        (multiple-value-bind (descriptor end) (read-tensor-descriptor at)
          (next (1- left) end (cons descriptor descriptors)))
        (let ((data (+ +model-window-base+ (round-up (- at +model-window-base+) alignment))))
          (fold-left (lambda (tensors descriptor)
                       (destructuring-bind (name number extents offset) descriptor
                         (cons (tensor-at name number extents (+ data offset)) tensors)))
                     '() descriptors)))))

;;; ---- models

(defstruct (gguf-model (:conc-name model/) (:predicate model?) (:constructor nil) (:copier nil))
  "A model on the model disk.  Each architecture has a type of its own, for methods that run it."
  (architecture nil :read-only t)       ; as GGUF names it
  (name nil :read-only t)               ; general.name, or NIL
  (metadata nil :read-only t)           ; READ-GGUF-METADATA's table
  (tensors nil :read-only t)            ; a list, in the order of the file
  (index nil :read-only t))             ; the same by name

(defstruct (gemma4-model (:include gguf-model) (:conc-name gemma4/) (:predicate gemma4-model?) (:copier nil))
  "Google's Gemma 4.")
(defstruct (llama-model (:include gguf-model) (:conc-name llama/) (:predicate llama-model?) (:copier nil))
  "Meta's Llama 2 and 3, and others built like them.")
(defstruct (qwen2-model (:include gguf-model) (:conc-name qwen2/) (:predicate qwen2-model?) (:copier nil))
  "Alibaba's Qwen 2 and 2.5.")

(defparameter *model-architectures*
  '(("gemma4" make-gemma4-model
     ("rope.dimension_count" "rope.freq_base_swa" "rope.dimension_count_swa" "attention.sliding_window") ("rope_freqs.weight"))
    ("llama" make-llama-model ("rope.dimension_count") ())
    ("qwen2" make-qwen2-model () ()))
  "The architectures DJOS knows: GGUF's name, the constructor, and the parameters and tensors such a model must have besides
those that all must.")

(defun model-metadata (model key)
  "The metadata value of MODEL under KEY, and whether it has one.  An array is a fresh vector at each call."
  (let ((entry (gethash key (model/metadata model))))
    (if entry (values (gguf-value (car entry) (cdr entry)) t) (values nil nil))))

(defun model-parameter (model name)
  "The parameter NAME of MODEL's architecture, such as \"block_count\", and whether it has one."
  (model-metadata model (format nil "~A.~A" (model/architecture model) name)))

(defun model-tensor (model name)
  "The tensor NAME of MODEL, or NIL."
  (values (gethash name (model/index model))))

(defmethod print-object ((model gguf-model) stream)
  "Show the name, and how many tensors there are and where.  The disk is not read: a checkpoint's model may have none."
  (print-unreadable-object (model stream :type t)
    (let ((addresses (mapcar #'tensor-address (model/tensors model))))
      (format stream "~S, ~D tensors at #x~X" (model/name model) (length addresses)
              (fold-left #'min (first addresses) (rest addresses))))))

(defun check-model (model parameters tensors)
  "MODEL, after making sure that it has what all models must and the PARAMETERS and TENSORS of its architecture."
  (flet ((missing (name) (error "The ~A model has no ~A" (model/architecture model) name)))
    (dolist (name (append '("block_count" "embedding_length" "feed_forward_length" "attention.head_count"
                            "attention.head_count_kv" "attention.layer_norm_rms_epsilon" "rope.freq_base")
                          parameters))
      (unless (nth-value 1 (model-parameter model name)) (missing name)))
    (dolist (name (append '("token_embd.weight" "output_norm.weight") tensors) model)
      (unless (model-tensor model name) (missing name)))))

(defun read-gguf-model ()
  "The model on the model disk."
  (let ((version (gguf-u32 (+ +model-window-base+ 4))) (tensor-count (gguf-u64 (+ +model-window-base+ 8))))
    ;; version 1 had 32-bit lengths; a big-endian file's version, read as if little-endian, is none of these either
    (unless (<= 2 version 3) (error "GGUF version ~D is not supported" version))
    (multiple-value-bind (metadata end) (read-gguf-metadata (+ +model-window-base+ 24) (gguf-u64 (+ +model-window-base+ 16)))
      (flet ((value (key) (let ((entry (gethash key metadata))) (and entry (gguf-value (car entry) (cdr entry))))))
        (let* ((architecture (value "general.architecture"))
               (alignment (or (value "general.alignment") +gguf-default-alignment+))
               (known (assoc architecture *model-architectures* :test #'equal)))
          (unless known
            (error "DJOS has no architecture ~S, only ~{~A~^, ~}" architecture (mapcar #'first *model-architectures*)))
          (unless (and (integerp alignment) (plusp alignment)) (error "Damaged GGUF file: alignment ~S" alignment))
          (destructuring-bind (constructor parameters required) (rest known)
            (let ((tensors (read-gguf-tensors end tensor-count alignment)) (index (make-hash-table :test #'equal)))
              (dolist (tensor tensors) (setf (gethash (tensor/name tensor) index) tensor))
              (check-model (funcall constructor :architecture architecture :name (value "general.name") :metadata metadata
                                                :tensors tensors :index index)
                           parameters required))))))))

(defvar *active-model* nil
  "The model on the disk this system was started with, or NIL.  Its tensors, also those kept in a checkpoint, are only
addresses: after a start with another disk they show that disk's bytes.")

(defun gguf-disk? (device)
  "Whether DEVICE begins as a GGUF file does."
  (= (little-endian-u32 (block-read device 0 1) 0) +gguf-magic+))

(defun discover-model-disk (&optional (limit (floor (* 3 (%with-kernel-lock (%unclaimed-frame-bytes))) 4)))
  "Find the model disk, unless that is done, and return the model on it, now *ACTIVE-MODEL*; NIL without one.  At most LIMIT
bytes of it are in memory at a time: by default three quarters of what the heap left."
  (unless *model-window*
    (let ((disks (remove-if-not #'gguf-disk? (block-devices))))
      (when (rest disks) (error "More than one model disk: ~{~A~^, ~}" (mapcar #'block-device/name disks)))
      (when disks (map-model-disk (first disks) limit))))
  (when (and *model-window* (null *active-model*))
    (setq *active-model* (read-gguf-model))
    (format t "~&DJOS: model: ~S on ~A~%" *active-model* (block-device/name (model-window/device *model-window*))))
  *active-model*)

(export '(*active-model* discover-model-disk gguf-model gemma4-model llama-model qwen2-model model/architecture model/name model/tensors
          model-metadata model-parameter model-tensor tensor tensor/name tensor/type tensor/dimensions tensor/data tensor-address)
        "DJOS-SYSTEM")
