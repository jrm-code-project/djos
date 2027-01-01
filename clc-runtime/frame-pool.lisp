;;; -*- mode: lisp; -*-
;;; Physical frame pool (D89, D90, D118). All changes, including the thread
;;; allocator's claims at the other end of a region, hold the kernel lock.

(in-package "DJOS-SYSTEM")

(defun frame-count-end (base limit alignment)
  "First aligned address after four bytes per 4 KiB page in [BASE,LIMIT)."
  (+ base (logand (+ (ash (- limit base) #.djos-constants:+frame-count-shift+) (1- alignment)) (- alignment))))

(defun %ensure-frame-counts ()
  "Reserve the boot heap's counts before taking the first frame from any source."
  (or (not (zerop (interrupt-field #.(djos-constants:interrupt-offset :frame-counts))))
      (let* ((next (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-next)))
             (base (logand (+ (%word next) #.djos-constants:+hw-page-mask+) #.(- djos-constants:+hw-page-bytes+)))
             (limit (interrupt-field #.(djos-constants:interrupt-offset :heap-limit)))
             (end (frame-count-end base limit #.djos-constants:+hw-page-bytes+)))
        (when (<= base end limit)
          (%words-fill base (ash (- end base) -3) 0)
          (%word-set next end)
          (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :frame-counts-base)) end)
          (%word-set (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :frame-counts)) base)))))

(defun %frame-chunk ()
  "Claim 2 MiB from a recorded region, then the boot heap, or return NIL."
  (let scan ((entry (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :high-regions)))
             (left (interrupt-field #.(djos-constants:interrupt-offset :high-count))))
    (if (zerop left)
        (let* ((next (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :heap-next)))
               (start (logand (+ (%word next) #.djos-constants:+large-page-mask+) (- #.djos-constants:+large-page-bytes+)))
               (end (+ start #.djos-constants:+large-page-bytes+)))
          (when (<= end (interrupt-field #.(djos-constants:interrupt-offset :heap-limit)))
            (%word-set next end)
            start))
        (let* ((base (%word entry)) (limit (%word (+ entry #.djos-constants:+region-end+)))
               (new (zerop (%word (+ entry #.djos-constants:+region-counts+))))
               (start (if new
                          (frame-count-end base limit #.djos-constants:+large-page-bytes+)
                          (%word (+ entry #.djos-constants:+region-next+))))
               (end (+ start #.djos-constants:+large-page-bytes+)))
          (if (> end limit)
              (scan (+ entry #.djos-constants:+region-entry-bytes+) (1- left))
              (progn
                (when new
                  (%words-fill base (ash (- start base) -3) 0)
                  (%word-set (+ entry #.djos-constants:+region-counts+) base))
                (%word-set (+ entry #.djos-constants:+region-next+) end)
                start))))))

(defun %unclaimed-frame-bytes ()
  "Under the kernel lock, the memory %FRAME-CHUNK can still claim. Pages given back to the pool are not counted."
  (let next ((entry (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :high-regions)))
             (left (interrupt-field #.(djos-constants:interrupt-offset :high-count)))
             (bytes (- (interrupt-field #.(djos-constants:interrupt-offset :heap-limit))
                       (interrupt-field #.(djos-constants:interrupt-offset :heap-next)))))
    (if (zerop left)
        bytes
        (next (+ entry #.djos-constants:+region-entry-bytes+) (1- left)
              (+ bytes (- (%word (+ entry #.djos-constants:+region-end+))
                          (%word (if (zerop (%word (+ entry #.djos-constants:+region-counts+)))
                                     entry
                                     (+ entry #.djos-constants:+region-next+)))))))))

(defun %frame-count-address (frame)
  "Address of FRAME's 32-bit count under the kernel lock. Frames are page aligned."
  (let scan ((entry (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :high-regions)))
             (left (interrupt-field #.(djos-constants:interrupt-offset :high-count))))
    (cond ((zerop left)
           (+ (interrupt-field #.(djos-constants:interrupt-offset :frame-counts))
              (ash (- frame (interrupt-field #.(djos-constants:interrupt-offset :frame-counts-base)))
                   #.djos-constants:+frame-count-shift+)))
          ((and (<= (%word entry) frame) (< frame (%word (+ entry #.djos-constants:+region-end+))))
           (+ (%word (+ entry #.djos-constants:+region-counts+)) (ash (- frame (%word entry)) #.djos-constants:+frame-count-shift+)))
          (t (scan (+ entry #.djos-constants:+region-entry-bytes+) (1- left))))))

(defun %frame-allocate ()
  "Under the kernel lock, return a zeroed page with one reference, or 0."
  (unless (%ensure-frame-counts) (return-from %frame-allocate 0))
  (let* ((head (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :free-frames)))
         (free (%word head))
         (next (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :frame-next)))
         (limit (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :frame-limit)))
         (frame (cond ((not (zerop free)) (%word-set head (%word free)) free)
                      (t (let ((start (if (< (%word next) (%word limit)) (%word next)
                                          (let ((chunk (%frame-chunk)))
                                            (unless chunk (return-from %frame-allocate 0))
                                            (%word-set limit (+ chunk #.djos-constants:+large-page-bytes+))
                                            chunk))))
                           (%word-set next (+ start #.djos-constants:+hw-page-bytes+))
                           start)))))
    (%words-fill frame #.djos-constants:+hw-page-words+ 0)
    (%mem-set32 (%frame-count-address frame) 1)
    (%interrupt-field-add #.(djos-constants:interrupt-offset :frames-used) 1)
    frame))

(defun %frame-count-add (frame delta)
  "Under the kernel lock: change FRAME's count of references by DELTA; the new count."
  (let* ((address (%frame-count-address frame)) (count (+ (%mem-ref32 address) delta)))
    (%mem-set32 address count)
    count))

(defun %frame-drop (frame)
  "Under the kernel lock: drop one reference, linking the page onto the free list at zero."
  (when (zerop (%frame-count-add frame -1))
    (let ((head (+ (interrupt-state-address) #.(djos-constants:interrupt-offset :free-frames))))
      (%word-set frame (%word head))
      (%word-set head frame))
    (%interrupt-field-add #.(djos-constants:interrupt-offset :frames-used) -1)))

(defun %frame-retain (frame)
  "Take another reference to a live pool frame, including from the page cache."
  (%with-kernel-lock (%frame-count-add frame 1))
  nil)

(defun %frame-release (frame)
  "Drop one reference, linking the page onto the free list only at zero."
  (%with-kernel-lock (%frame-drop frame))
  nil)
