;;; -*- mode: lisp; -*-
;;; ROOM (split from environment.lisp): the heap, code, and what the kernel allocates outside the heap.

(in-package "DJOS-SYSTEM")

(defun room-bindings ()
  "Count the current thread's three-word binding records on the control stack."
  (let next ((record (%word (+ (current-thread-block) #.(djos-constants:thread-offset :binding-sp))))
             (bytes 0))
    (if (zerop record) bytes (next (%word (+ record 16)) (+ bytes 24)))))

(defun %room-code (buckets)
  "Under the kernel lock, tally linked units in four size buckets. Return text bytes,
unit count, aligned allocation including 16-byte trailers, and retained COFF bytes."
  (let* ((table (%static-ref #.(djos-constants:static-root :unit-table)))
         (count (if (zerop table) 0 (%word table))))
    (let next ((i 0) (bytes 0) (allocated 0) (coff 0))
      (if (= i count)
          (values bytes count allocated coff)
          (let* ((entry (+ table (* (1+ i) #.djos-constants:+unit-record-bytes+)))
                 (size (%word (+ entry 8)))
                 (slot (cond ((< size 4096) 0) ((< size 65536) 2) ((< size 1048576) 4) (t 6))))
            (incf (svref buckets slot) size)
            (incf (svref buckets (1+ slot)))
            (next (1+ i) (+ bytes size) (+ allocated (logand (+ size 31) -16))
                  (+ coff (%word (+ entry 24)))))))))

(defun room-dynamic (bins)
  "Return allocated bytes, object count and rows ordered by decreasing allocation."
  (let next ((slot 0) (total 0) (objects 0) (rows nil))
    (if (= slot #.djos-constants:+room-type-slots+)
        (values total objects (sort rows #'> :key #'first))
        (let ((bytes (svref bins slot)) (count (svref bins (1+ slot))))
          (if (zerop count)
              (next (+ slot 2) total objects rows)
              (let ((name (if (zerop slot) :cons (car (rassoc (ash slot -1) '#.djos-constants:widetags)))))
                (next (+ slot 2) (+ total bytes) (+ objects count)
                      (cons (list bytes count (string-downcase (or name :unknown))) rows))))))))

(defun room-breakdown (space rows bytes count)
  "Print allocated sizes, shares and average bytes per object, including padding."
  (format t "~%Breakdown for ~A space:~%         Bytes    Objects   Share   Avg bytes  Type~%" space)
  (dolist (row rows)
    (destructuring-bind (size number name) row
      (when (plusp number)
        (let ((tenths (if (zerop bytes) 0 (round (* size 1000) bytes))))
          (format t "~14:D ~10:D ~4D.~D% ~11:D  ~A~%"
                  size number (floor tenths 10) (mod tenths 10) (round size number) name)))))
  (format t "~%~16:D bytes for ~12:D ~A objects (space total)~%" bytes count space))

(defun room-generations (bins)
  "Report generation occupancy without counting the spare space used for major collections."
  (format t "~%Generation      Cons bytes     Vector bytes        Capacity   Used    GCs~%")
  (let next ((names '("0 nursery" "1 aging" "2 aging" "3 old")) (i #.djos-constants:+room-type-slots+))
    (when names
      (let ((conses (svref bins i)) (vectors (svref bins (+ i 1))) (size (svref bins (+ i 2))))
        (format t "~11A ~14:D ~15:D ~15:D ~5D% ~6:D~%"
                (first names) conses vectors size
                (if (zerop size) 0 (round (* 100 (+ conses vectors)) size)) (svref bins (+ i 3))))
      (next (rest names) (+ i 4)))))

(defun room-pools (coff)
  "Report non-heap allocations separately; these figures overlap the saved unit data."
  (let* ((block (console-block))
         (base (%word (+ block #.(djos-constants:console-offset :dma-base))))
         (next (%word (+ block #.(djos-constants:console-offset :dma-next))))
         (limit (%word (+ block #.(djos-constants:console-offset :dma-limit))))
         (frames (interrupt-field #.(djos-constants:interrupt-offset :frames-used))))
    (format t "~%Outside the dynamic heap:~%")
    (format t "  Retained COFF images: ~16:D bytes.~%" coff)
    (format t "  DMA pool allocated:   ~16:D bytes.~%" (- next base))
    (format t "  Free for DMA or code: ~16:D bytes.~%" (- limit next))
    (format t "  Page frames in use:   ~16:D bytes (~:D frames).~%"
            (* frames #.djos-constants:+hw-page-bytes+) frames)
    (format t "  Threads: ~:D   Online CPUs: ~:D~%"
            (interrupt-field #.(djos-constants:interrupt-offset :thread-count))
            (interrupt-field #.(djos-constants:interrupt-offset :cpus-online)))))

(defun room (&optional (detail :default))
  "Report allocated storage without collecting. NIL prints a summary, :DEFAULT lists
generations and heap types, and T also groups linked code by size. Return no values."
  (let ((bins (make-array #.djos-constants:+room-slots+ :initial-element 0))
        (buckets (make-array 8 :initial-element 0))
        (stack (- (control-stack-high) (%frame-pointer)))
        (bindings (room-bindings)))
    (multiple-value-bind (code units allocated coff)
        (%with-kernel-lock
          (unless (%heap-usage bins) (error "Invalid object extent during ROOM."))
          (%room-code buckets))
      (multiple-value-bind (bytes objects rows) (room-dynamic bins)
        (format t "~&Dynamic space usage is:  ~16:D bytes.~%" bytes)
        (format t "Immobile space usage is: ~16:D bytes (~:D bytes overhead).~%" allocated (- allocated code))
        (format t "Read-only space:          no separate Lisp heap.~%")
        (format t "Static space reserved:   ~16:D bytes.~%" #.djos-constants:+static-size+)
        (format t "Control stack usage is:  ~16:D bytes.~%" stack)
        (format t "Binding stack usage is:  ~16:D bytes (included above).~%" bindings)
        (format t "Control and binding stack usage is for the current thread only.~%")
        (format t "Garbage collection is currently enabled. Collections: ~:D.~%" (gc-count-or-zero))
        (when detail
          (format t "Allocated bytes include uncollected garbage. No collection was requested.~%")
          (room-generations bins)
          (room-breakdown "dynamic" rows bytes objects)
          (room-breakdown "immobile"
                          (if (eq detail t)
                              (mapcar (lambda (i name) (list (svref buckets i) (svref buckets (1+ i)) name))
                                      '(0 2 4 6) '("code < 4 KiB" "code 4 to <64 KiB"
                                                   "code 64 KiB to <1 MiB" "code >= 1 MiB"))
                              (list (list code units "code objects")))
                          code units)
          (room-pools coff)))))
  (values))
