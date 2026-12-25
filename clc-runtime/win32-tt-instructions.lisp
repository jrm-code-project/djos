;;; -*- mode: lisp; -*-
;;;; TrueType instructions for Win32 programs' fonts (D162; split from win32-fonts.lisp): the interpreter that runs
;;;; a font's fpgm and prep per size and a glyph's own program, the graphics state, zones, rounding, the moves and
;;;; IUP, with GDI's arithmetic where it differs (D165).

(in-package "DJOS-SYSTEM")

;;; ---- TrueType instructions (D162): the fpgm, prep and glyph programs that hint a font's outlines

(define-condition tt-program-error (error)
  ((reason :initarg :reason :reader tt-program-error-reason))
  (:report (lambda (condition stream) (format stream "TrueType program: ~A" (tt-program-error-reason condition))))
  (:documentation "A font's program did what DJOS cannot run: the glyph is hinted the autohinter's way instead."))

(defvar *tt-program-trace* nil
  "True: say why a font's program was given up (D162), on *ERROR-OUTPUT*.")

(defun tt-given-up (where condition)
  "A font's program failed WHERE (:size or :glyph) with CONDITION: said when *TT-PROGRAM-TRACE*; NIL."
  (when *tt-program-trace* (format *error-output* "~&;; TrueType ~(~A~): ~A~%" where condition))
  nil)

(defun tt-fail (reason)
  "Give up on the program running: REASON."
  (error 'tt-program-error :reason reason))

(defstruct (tt-zone (:conc-name tt-zone/) (:constructor make-tt-zone (org-x org-y cur-x cur-y units-x units-y touch on ends))
                    (:copier nil))
  "A zone's points, in 26.6 pixels: original (the outline scaled), current (as hinted so far), and the outline's own
font units; whether each is touched (bit 0 in x, bit 1 in y) and on the outline; the last point of each contour."
  (org-x nil :read-only t) (org-y nil :read-only t) (cur-x nil :read-only t) (cur-y nil :read-only t)
  (units-x nil :read-only t) (units-y nil :read-only t) (touch nil :read-only t) (on nil :read-only t)
  (ends nil :read-only t))

(defun tt-new-zone (count &optional (ends #()))
  "A zone of COUNT points at the origin, its contours ending at ENDS."
  (flet ((v () (make-array count :initial-element 0)))
    (make-tt-zone (v) (v) (v) (v) (v) (v) (v) (make-array count :initial-element t) ends)))

(defstruct (tt-exec (:conc-name tt-exec/) (:constructor make-tt-exec ()) (:copier nil))
  "The state of a font's programs at one size: the stack, the control values (26.6), storage, functions and
instruction definitions, the zones (twilight 0, glyph 1), and the graphics state."
  (ppem 0) (scale 1.0)
  (coordinates nil)                                   ; D163: a variable font's instance's (GETVARIATION)
  (stack (make-array 64 :initial-element 0)) (sp 0)
  (cvt #()) (storage #())
  (functions (make-hash-table) :read-only t) (idefs (make-hash-table) :read-only t)
  (zones (vector nil nil) :read-only t)
  (steps 0) (depth 0)
  ;; the graphics state
  (fv-x 0.0) (fv-y 1.0) (pv-x 0.0) (pv-y 1.0) (dv-x 0.0) (dv-y 1.0)
  (rp0 0) (rp1 0) (rp2 0) (zp0 1) (zp1 1) (zp2 1)
  (loop-count 1) (min-distance 64)
  (period 64) (phase 0) (threshold 32) (rounding t)
  (cut-in 68) (sw-cut-in 0) (sw-value 0) (auto-flip t) (delta-base 9) (delta-shift 3) (instruct-control 0)
  ;; D163: dropout control (SCANCTRL, for this size) and the scan converter's rule (SCANTYPE)
  (scan-control nil) (scan-type 0))

(defparameter +tt-state-slots+
  '(tt-exec/fv-x tt-exec/fv-y tt-exec/pv-x tt-exec/pv-y tt-exec/dv-x tt-exec/dv-y tt-exec/rp0 tt-exec/rp1 tt-exec/rp2
    tt-exec/zp0 tt-exec/zp1 tt-exec/zp2 tt-exec/loop-count tt-exec/min-distance tt-exec/period tt-exec/phase
    tt-exec/threshold tt-exec/rounding tt-exec/cut-in tt-exec/sw-cut-in tt-exec/sw-value tt-exec/auto-flip
    tt-exec/delta-base tt-exec/delta-shift tt-exec/instruct-control tt-exec/scan-control tt-exec/scan-type)
  "The readers of the graphics state's fields, which the prep program leaves as every glyph program's start.")

(defun tt-state (e)
  "E's graphics state, a list of its fields."
  (mapcar (lambda (reader) (funcall reader e)) +tt-state-slots+))

(defun tt-restore-state! (e state)
  "Set E's graphics state to STATE, from TT-STATE; the reference points and zones as a glyph program starts."
  (destructuring-bind (fx fy px py dx dy r0 r1 r2 z0 z1 z2 lc md per ph th ro ci sci swv af db ds ic sc st) state
    (declare (ignore r0 r1 r2 z0 z1 z2 lc))
    (setf (tt-exec/fv-x e) fx (tt-exec/fv-y e) fy (tt-exec/pv-x e) px (tt-exec/pv-y e) py (tt-exec/dv-x e) dx
          (tt-exec/dv-y e) dy (tt-exec/rp0 e) 0 (tt-exec/rp1 e) 0 (tt-exec/rp2 e) 0 (tt-exec/zp0 e) 1 (tt-exec/zp1 e) 1
          (tt-exec/zp2 e) 1 (tt-exec/loop-count e) 1 (tt-exec/min-distance e) md (tt-exec/period e) per
          (tt-exec/phase e) ph (tt-exec/threshold e) th (tt-exec/rounding e) ro (tt-exec/cut-in e) ci
          (tt-exec/sw-cut-in e) sci (tt-exec/sw-value e) swv (tt-exec/auto-flip e) af (tt-exec/delta-base e) db
          (tt-exec/delta-shift e) ds (tt-exec/instruct-control e) ic (tt-exec/scan-control e) sc (tt-exec/scan-type e) st)))

;;; the stack

(defun tt-push (e value)
  "Push VALUE on E's stack."
  (let ((stack (tt-exec/stack e)) (sp (tt-exec/sp e)))
    (when (>= sp (length stack))
      (when (> sp 4096) (tt-fail "stack overflow"))
      (let ((bigger (make-array (* 2 (length stack)) :initial-element 0)))
        (replace bigger stack)
        (setf (tt-exec/stack e) bigger stack bigger)))
    (setf (aref stack sp) value (tt-exec/sp e) (1+ sp))))

(defun tt-pop (e)
  "Pop E's stack."
  (let ((sp (tt-exec/sp e)))
    (when (zerop sp) (tt-fail "stack underflow"))
    (setf (tt-exec/sp e) (1- sp))
    (aref (tt-exec/stack e) (1- sp))))

;;; points, vectors and rounding

(defun tt-zone-of (e which)
  "E's zone WHICH (0 twilight, 1 the glyph)."
  (or (and (<= 0 which 1) (aref (tt-exec/zones e) which)) (tt-fail "no such zone")))

(defun tt-check (zone p)
  "P, checked to be a point of ZONE."
  (unless (and (integerp p) (< -1 p (length (tt-zone/cur-x zone)))) (tt-fail "no such point"))
  p)

(defun tt-project (e dx dy)
  "The vector DX, DY measured along E's projection vector."
  (+ (* dx (tt-exec/pv-x e)) (* dy (tt-exec/pv-y e))))

(defun tt-dual-project (e dx dy)
  "The vector DX, DY measured along E's dual projection vector (original outlines)."
  (+ (* dx (tt-exec/dv-x e)) (* dy (tt-exec/dv-y e))))

(defun tt-cur-distance (e zone-a a zone-b b)
  "The current distance from point B of ZONE-B to point A of ZONE-A along the projection vector."
  (tt-project e (- (aref (tt-zone/cur-x zone-a) a) (aref (tt-zone/cur-x zone-b) b))
              (- (aref (tt-zone/cur-y zone-a) a) (aref (tt-zone/cur-y zone-b) b))))

(defun tt-org-distance (e zone-a a zone-b b)
  "The original distance from point B of ZONE-B to point A of ZONE-A along the dual projection vector: for two
points of the glyph's own zone, from their font units scaled exactly, not from their rounded original positions,
as GDI measures it (D165: an IP's or MIRP's distance a 64th off otherwise)."
  (let ((glyph (aref (tt-exec/zones e) 1)))
    (if (and (eq zone-a glyph) (eq zone-b glyph))
        (let ((scale (tt-exec/scale e)))
          (tt-dual-project e (* scale (- (aref (tt-zone/units-x zone-a) a) (aref (tt-zone/units-x zone-b) b)))
                           (* scale (- (aref (tt-zone/units-y zone-a) a) (aref (tt-zone/units-y zone-b) b)))))
        (tt-dual-project e (- (aref (tt-zone/org-x zone-a) a) (aref (tt-zone/org-x zone-b) b))
                         (- (aref (tt-zone/org-y zone-a) a) (aref (tt-zone/org-y zone-b) b))))))

(defun tt-move! (e zone p distance &optional (touch t))
  "Move point P of ZONE along the freedom vector so that it goes DISTANCE further along the projection vector,
touching it in the axes it moves along unless TOUCH is false."
  (let* ((fx (tt-exec/fv-x e)) (fy (tt-exec/fv-y e))
         (dot (+ (* fx (tt-exec/pv-x e)) (* fy (tt-exec/pv-y e)))))
    (when (< (abs dot) 0.0001) (setq dot 1.0))
    (unless (zerop fx)
      (setf (aref (tt-zone/cur-x zone) p) (round (+ (aref (tt-zone/cur-x zone) p) (/ (* distance fx) dot))))
      (when touch (setf (aref (tt-zone/touch zone) p) (logior (aref (tt-zone/touch zone) p) 1))))
    (unless (zerop fy)
      (setf (aref (tt-zone/cur-y zone) p) (round (+ (aref (tt-zone/cur-y zone) p) (/ (* distance fy) dot))))
      (when touch (setf (aref (tt-zone/touch zone) p) (logior (aref (tt-zone/touch zone) p) 2))))))

(defun tt-shift! (zone p dx dy touch)
  "Move point P of ZONE by DX, DY; with TOUCH (an exec, else NIL) touch it in the axes of TOUCH's freedom vector,
however far it moves, even not at all (D164: a SHP by a reference point that stayed put still touches, as
FreeType's Move_Zp2_Point does)."
  (setf (aref (tt-zone/cur-x zone) p) (round (+ (aref (tt-zone/cur-x zone) p) dx))
        (aref (tt-zone/cur-y zone) p) (round (+ (aref (tt-zone/cur-y zone) p) dy)))
  (when touch
    (setf (aref (tt-zone/touch zone) p)
          (logior (aref (tt-zone/touch zone) p)
                  (if (zerop (tt-exec/fv-x touch)) 0 1) (if (zerop (tt-exec/fv-y touch)) 0 2)))))

(defun tt-round (e distance)
  "DISTANCE (26.6) rounded by E's round state, keeping its sign."
  (if (not (tt-exec/rounding e))
      distance
      (let* ((period (tt-exec/period e)) (phase (tt-exec/phase e)) (threshold (tt-exec/threshold e))
             (magnitude (abs distance))
             (rounded (+ (* period (floor (+ (- magnitude phase) threshold) period)) phase)))
        (when (< rounded 0) (setq rounded (+ phase (if (< phase 0) period 0))))
        (round (if (minusp distance) (- rounded) rounded)))))

(defun tt-set-round! (e period phase threshold)
  "Round to the grid of PERIOD from PHASE, values from THRESHOLD past a point going up."
  (setf (tt-exec/rounding e) t (tt-exec/period e) period (tt-exec/phase e) phase (tt-exec/threshold e) threshold))

(defun tt-super-round! (e n grid)
  "SROUND's (GRID 64) or S45ROUND's (GRID 64/sqrt 2) state from N."
  (let* ((period (* grid (case (ldb (byte 2 6) n) (0 1/2) (1 1) (2 2) (t 1))))
         (phase (* period (/ (ldb (byte 2 4) n) 4)))
         (selector (ldb (byte 4 0) n))
         (threshold (if (zerop selector) (1- period) (* (- selector 4) (/ period 8)))))
    (tt-set-round! e period phase threshold)))

(defun tt-unit-vector (x y)
  "X, Y made a unit vector; the y axis for a vector of no length."
  (let ((length (sqrt (+ (* x x) (* y y)))))
    (if (< length 0.0001) (values 0.0 1.0) (values (/ x length) (/ y length)))))

(defun tt-line-vector (e opcode which)
  "SPVTL, SFVTL and SDPVTL's vector: from the point on the stack's top (zp2) to the one under it (zp1), turned a right
angle counterclockwise when OPCODE is odd; from the original points when WHICH is :ORIGINAL."
  (let* ((p2 (tt-pop e)) (p1 (tt-pop e))
         (z2 (tt-zone-of e (tt-exec/zp2 e))) (z1 (tt-zone-of e (tt-exec/zp1 e))))
    (tt-check z2 p2) (tt-check z1 p1)
    (multiple-value-bind (xs ys xs1 ys1)
        (if (eq which :original)
            (values (tt-zone/org-x z1) (tt-zone/org-y z1) (tt-zone/org-x z2) (tt-zone/org-y z2))
            (values (tt-zone/cur-x z1) (tt-zone/cur-y z1) (tt-zone/cur-x z2) (tt-zone/cur-y z2)))
      (let ((dx (- (aref xs p1) (aref xs1 p2))) (dy (- (aref ys p1) (aref ys1 p2))))
        (when (oddp opcode) (psetq dx (- dy) dy dx))
        (tt-unit-vector dx dy)))))

;;; skipping code

(defun tt-instruction-length (code at)
  "The length in bytes of the instruction at AT of CODE, with the data it pushes."
  (let ((op (aref code at)))
    (cond ((= op #x40) (+ 2 (aref code (1+ at))))
          ((= op #x41) (+ 2 (* 2 (aref code (1+ at)))))
          ((<= #xB0 op #xB7) (+ 1 (- op #xAF)))
          ((<= #xB8 op #xBF) (+ 1 (* 2 (- op #xB7))))
          (t 1))))

(defun tt-skip (code at end stops)
  "From AT of CODE, the position of the next instruction of STOPS at this level of IF nesting (FDEF and IDEF skip to
their ENDF), or END."
  (let next ((at at) (level 0))
    (if (>= at end)
        end
        (let ((op (aref code at)))
          (cond ((and (zerop level) (member op stops)) at)
                ((= op #x58) (next (+ at 1) (1+ level)))
                ((and (= op #x59) (plusp level)) (next (+ at 1) (1- level)))
                (t (next (+ at (tt-instruction-length code at)) level)))))))

;;; the interpreter

(defun tt-run (e code start end)
  "Run the instructions of CODE from START to END in E."
  (when (> (incf (tt-exec/depth e)) 64) (tt-fail "calls too deep"))
  (unwind-protect
       (let ((ip start))
         (do () ((>= ip end))
           (when (> (incf (tt-exec/steps e)) 1000000) (tt-fail "too many steps"))
           (let ((op (aref code ip)))
             (setq ip (tt-step e code ip end op)))))
    (decf (tt-exec/depth e))))

(defun tt-s16* (code at)
  "The signed 16-bit word at AT of CODE."
  (let ((v (+ (* 256 (aref code at)) (aref code (1+ at))))) (if (> v 32767) (- v 65536) v)))

(defun tt-step (e code ip end op)
  "Run the instruction OP at IP of CODE in E; where the next one is."
  (let ((next (+ ip 1)))
    (macrolet ((pop! () '(tt-pop e))
               (push! (v) `(tt-push e ,v))
               (zone (which) `(tt-zone-of e (,which e)))
               (binary (form) `(let* ((b (pop!)) (a (pop!))) (push! ,form)))
               (compare (form) `(let* ((b (pop!)) (a (pop!))) (push! (if ,form 1 0)))))
      (cond
        ;; pushes
        ((= op #x40) (let ((n (aref code (1+ ip)))) (dotimes (k n) (push! (aref code (+ ip 2 k)))) (setq next (+ ip 2 n))))
        ((= op #x41) (let ((n (aref code (1+ ip)))) (dotimes (k n) (push! (tt-s16* code (+ ip 2 (* 2 k))))) (setq next (+ ip 2 (* 2 n)))))
        ((<= #xB0 op #xB7) (let ((n (- op #xAF))) (dotimes (k n) (push! (aref code (+ ip 1 k)))) (setq next (+ ip 1 n))))
        ((<= #xB8 op #xBF) (let ((n (- op #xB7))) (dotimes (k n) (push! (tt-s16* code (+ ip 1 (* 2 k))))) (setq next (+ ip 1 (* 2 n)))))
        ;; MDRP and MIRP
        ((>= op #xC0) (tt-move-relative e op (>= op #xE0)))
        (t
         (case op
           ;; vectors
           ((#x00 #x01) (multiple-value-bind (x y) (if (= op 1) (values 1.0 0.0) (values 0.0 1.0))
                          (setf (tt-exec/fv-x e) x (tt-exec/fv-y e) y (tt-exec/pv-x e) x (tt-exec/pv-y e) y
                                (tt-exec/dv-x e) x (tt-exec/dv-y e) y)))
           ((#x02 #x03) (multiple-value-bind (x y) (if (= op 3) (values 1.0 0.0) (values 0.0 1.0))
                          (setf (tt-exec/pv-x e) x (tt-exec/pv-y e) y (tt-exec/dv-x e) x (tt-exec/dv-y e) y)))
           ((#x04 #x05) (multiple-value-bind (x y) (if (= op 5) (values 1.0 0.0) (values 0.0 1.0))
                          (setf (tt-exec/fv-x e) x (tt-exec/fv-y e) y)))
           ((#x06 #x07) (multiple-value-bind (x y) (tt-line-vector e op :current)
                          (setf (tt-exec/pv-x e) x (tt-exec/pv-y e) y (tt-exec/dv-x e) x (tt-exec/dv-y e) y)))
           ((#x08 #x09) (multiple-value-bind (x y) (tt-line-vector e op :current)
                          (setf (tt-exec/fv-x e) x (tt-exec/fv-y e) y)))
           ((#x86 #x87) (let ((sp (tt-exec/sp e)))                                      ; SDPVTL
                          (multiple-value-bind (x y) (tt-line-vector e op :original)
                            (setf (tt-exec/dv-x e) x (tt-exec/dv-y e) y))
                          ;; the projection vector from the same two points, as they are now
                          (setf (tt-exec/sp e) sp)
                          (multiple-value-bind (x y) (tt-line-vector e op :current)
                            (setf (tt-exec/pv-x e) x (tt-exec/pv-y e) y))))
           (#x0A (let* ((y (pop!)) (x (pop!))) (multiple-value-bind (ux uy) (tt-unit-vector x y)   ; SPVFS
                                               (setf (tt-exec/pv-x e) ux (tt-exec/pv-y e) uy (tt-exec/dv-x e) ux (tt-exec/dv-y e) uy))))
           (#x0B (let* ((y (pop!)) (x (pop!))) (multiple-value-bind (ux uy) (tt-unit-vector x y)   ; SFVFS
                                               (setf (tt-exec/fv-x e) ux (tt-exec/fv-y e) uy))))
           (#x0C (push! (round (* 16384 (tt-exec/pv-x e)))) (push! (round (* 16384 (tt-exec/pv-y e)))))      ; GPV
           (#x0D (push! (round (* 16384 (tt-exec/fv-x e)))) (push! (round (* 16384 (tt-exec/fv-y e)))))      ; GFV
           (#x0E (setf (tt-exec/fv-x e) (tt-exec/pv-x e) (tt-exec/fv-y e) (tt-exec/pv-y e)))              ; SFVTPV
           (#x0F (tt-intersect e))                                                                         ; ISECT
           ;; the graphics state
           (#x10 (setf (tt-exec/rp0 e) (pop!))) (#x11 (setf (tt-exec/rp1 e) (pop!))) (#x12 (setf (tt-exec/rp2 e) (pop!)))
           (#x13 (setf (tt-exec/zp0 e) (pop!))) (#x14 (setf (tt-exec/zp1 e) (pop!))) (#x15 (setf (tt-exec/zp2 e) (pop!)))
           (#x16 (let ((z (pop!))) (setf (tt-exec/zp0 e) z (tt-exec/zp1 e) z (tt-exec/zp2 e) z)))
           (#x17 (setf (tt-exec/loop-count e) (max 1 (pop!))))
           (#x18 (tt-set-round! e 64 0 32)) (#x19 (tt-set-round! e 64 32 32)) (#x3D (tt-set-round! e 32 0 16))
           (#x7C (tt-set-round! e 64 0 63)) (#x7D (tt-set-round! e 64 0 0)) (#x7A (setf (tt-exec/rounding e) nil))
           (#x76 (tt-super-round! e (pop!) 64)) (#x77 (tt-super-round! e (pop!) (/ 64 (sqrt 2.0))))
           (#x1A (setf (tt-exec/min-distance e) (pop!)))
           (#x1D (setf (tt-exec/cut-in e) (pop!)))
           (#x1E (setf (tt-exec/sw-cut-in e) (pop!)))
           (#x1F (setf (tt-exec/sw-value e) (round (* (pop!) (tt-exec/scale e)))))
           (#x4D (setf (tt-exec/auto-flip e) t)) (#x4E (setf (tt-exec/auto-flip e) nil))
           (#x5E (setf (tt-exec/delta-base e) (pop!))) (#x5F (setf (tt-exec/delta-shift e) (pop!)))
           (#x8E (let* ((selector (pop!)) (value (pop!)))                                                     ; INSTCTRL
                   (when (<= 1 selector 2)
                     (setf (tt-exec/instruct-control e)
                           (if (zerop value) (logandc2 (tt-exec/instruct-control e) selector) (logior (tt-exec/instruct-control e) selector))))))
           ((#x7E #x7F #x4F) (pop!))                                                    ; SANGW AA DEBUG
           (#x85 (setf (tt-exec/scan-control e) (tt-scan-control e (pop!))))            ; SCANCTRL
           (#x8D (setf (tt-exec/scan-type e) (logand (pop!) #xFFFF)))                   ; SCANTYPE
           ;; the stack
           (#x20 (let ((v (pop!))) (push! v) (push! v)))
           (#x21 (pop!))
           (#x22 (setf (tt-exec/sp e) 0))
           (#x23 (let* ((b (pop!)) (a (pop!))) (push! b) (push! a)))
           (#x24 (push! (tt-exec/sp e)))
           (#x25 (let ((k (pop!)))                                                      ; CINDEX
                   (unless (<= 1 k (tt-exec/sp e)) (tt-fail "CINDEX"))
                   (push! (aref (tt-exec/stack e) (- (tt-exec/sp e) k)))))
           (#x26 (let ((k (pop!)))                                                      ; MINDEX
                   (unless (<= 1 k (tt-exec/sp e)) (tt-fail "MINDEX"))
                   (let* ((stack (tt-exec/stack e)) (sp (tt-exec/sp e)) (at (- sp k)) (v (aref stack at)))
                     (replace stack stack :start1 at :start2 (1+ at) :end2 sp)
                     (setf (aref stack (1- sp)) v))))
           (#x8A (let* ((a (pop!)) (b (pop!)) (c (pop!))) (push! b) (push! a) (push! c)))    ; ROLL
           ;; storage and control values
           (#x42 (let* ((v (pop!)) (k (pop!))) (tt-store! e (tt-exec/storage e) k v)))
           (#x43 (push! (tt-fetch (tt-exec/storage e) (pop!))))
           (#x44 (let* ((v (pop!)) (k (pop!))) (tt-store! e (tt-exec/cvt e) k v)))
           (#x70 (let* ((v (pop!)) (k (pop!))) (tt-store! e (tt-exec/cvt e) k (tt-round-half (* v (tt-exec/scale e))))))
           (#x45 (push! (tt-fetch (tt-exec/cvt e) (pop!))))
           ;; arithmetic and logic
           (#x50 (compare (< a b))) (#x51 (compare (<= a b))) (#x52 (compare (> a b))) (#x53 (compare (>= a b)))
           (#x54 (compare (= a b))) (#x55 (compare (/= a b)))
           (#x56 (push! (if (= (logand (tt-round e (pop!)) 127) 64) 1 0)))
           (#x57 (push! (if (zerop (logand (tt-round e (pop!)) 127)) 1 0)))
           (#x5A (compare (and (/= a 0) (/= b 0)))) (#x5B (compare (or (/= a 0) (/= b 0))))
           (#x5C (push! (if (zerop (pop!)) 1 0)))
           (#x60 (binary (+ a b))) (#x61 (binary (- a b)))
           (#x62 (binary (if (zerop b) (tt-fail "DIV by zero") (truncate (* a 64) b))))
           (#x63 (binary (let ((v (* a b))) (if (minusp v) (- (floor (+ (- v) 32) 64)) (floor (+ v 32) 64)))))
           (#x64 (push! (abs (pop!)))) (#x65 (push! (- (pop!))))
           (#x66 (push! (* 64 (floor (pop!) 64)))) (#x67 (push! (* 64 (ceiling (pop!) 64))))
           ((#x68 #x69 #x6A #x6B) (push! (tt-round e (pop!))))
           ((#x6C #x6D #x6E #x6F) nil)
           (#x8B (binary (max a b))) (#x8C (binary (min a b)))
           ;; control
           (#x58 (when (zerop (pop!))                                                   ; IF
                   (let ((at (tt-skip code (+ ip 1) end '(#x1B #x59))))
                     (setq next (1+ at)))))
           (#x1B (setq next (1+ (tt-skip code (+ ip 1) end '(#x59)))))                 ; ELSE
           (#x59 nil)                                                                  ; EIF
           (#x1C (setq next (+ ip (pop!))))                                             ; JMPR
           (#x78 (let* ((c (pop!)) (offset (pop!))) (unless (zerop c) (setq next (+ ip offset)))))    ; JROT
           (#x79 (let* ((c (pop!)) (offset (pop!))) (when (zerop c) (setq next (+ ip offset)))))      ; JROF
           (#x2C (let* ((f (pop!)) (body (+ ip 1)) (stop (tt-skip code body end '(#x2D))))         ; FDEF
                   (setf (gethash f (tt-exec/functions e)) (list code body stop))
                   (setq next (1+ stop))))
           (#x89 (let* ((n (pop!)) (body (+ ip 1)) (stop (tt-skip code body end '(#x2D))))         ; IDEF
                   (setf (gethash n (tt-exec/idefs e)) (list code body stop))
                   (setq next (1+ stop))))
           (#x2D (setq next end))                                                      ; ENDF: return
           (#x2B (tt-call e (pop!)))                                                    ; CALL
           (#x2A (let* ((f (pop!)) (count (pop!))) (dotimes (k count) (tt-call e f))))   ; LOOPCALL
           ;; measuring
           (#x4B (push! (tt-exec/ppem e))) (#x4C (push! (tt-exec/ppem e)))
           (#x88 (let ((selector (pop!)))                                               ; GETINFO
                   (push! (logior (if (logtest selector 1) 35 0)
                                  (if (and (logtest selector 8) (tt-exec/coordinates e)) #x400 0))))) ; varies
           (#x91 (let ((coordinates (tt-exec/coordinates e)))                            ; GETVARIATION
                   (unless coordinates (tt-fail "GETVARIATION in a font that does not vary"))
                   (map nil (lambda (c) (push! (round (* c 16384)))) coordinates)))
           ((#x46 #x47) (let* ((z (zone tt-exec/zp2)) (p (tt-check z (pop!))))         ; GC
                          (push! (round (if (= op #x46)
                                           (tt-project e (aref (tt-zone/cur-x z) p) (aref (tt-zone/cur-y z) p))
                                           (tt-dual-project e (aref (tt-zone/org-x z) p) (aref (tt-zone/org-y z) p)))))))
           ((#x49 #x4A) (let* ((z0 (zone tt-exec/zp0)) (z1 (zone tt-exec/zp1))       ; MD
                               (k (tt-check z1 (pop!))) (l (tt-check z0 (pop!))))
                          (push! (round (if (= op #x49) (tt-cur-distance e z0 l z1 k) (tt-org-distance e z0 l z1 k))))))
           (#x48 (let* ((value (pop!)) (z (zone tt-exec/zp2)) (p (tt-check z (pop!))))  ; SCFS
                   (tt-move! e z p (- value (tt-project e (aref (tt-zone/cur-x z) p) (aref (tt-zone/cur-y z) p))))
                   (when (zerop (tt-exec/zp2 e))
                     (setf (aref (tt-zone/org-x z) p) (aref (tt-zone/cur-x z) p) (aref (tt-zone/org-y z) p) (aref (tt-zone/cur-y z) p)))))
           ;; moving points
           ((#x2E #x2F) (let* ((z (zone tt-exec/zp0)) (p (tt-check z (pop!)))          ; MDAP
                               (d (tt-project e (aref (tt-zone/cur-x z) p) (aref (tt-zone/cur-y z) p))))
                          (tt-move! e z p (if (= op #x2F) (- (tt-round e d) d) 0))
                          (setf (tt-exec/rp0 e) p (tt-exec/rp1 e) p)))
           ((#x3E #x3F) (tt-miap e op))
           ((#x3A #x3B) (let* ((d (pop!)) (z0 (zone tt-exec/zp0)) (z1 (zone tt-exec/zp1)) ; MSIRP
                               (p (tt-check z1 (pop!))) (r (tt-check z0 (tt-exec/rp0 e))))
                          (when (zerop (tt-exec/zp1 e))
                            (setf (aref (tt-zone/org-x z1) p) (aref (tt-zone/org-x z0) r) (aref (tt-zone/org-y z1) p) (aref (tt-zone/org-y z0) r)
                                  (aref (tt-zone/cur-x z1) p) (aref (tt-zone/org-x z1) p) (aref (tt-zone/cur-y z1) p) (aref (tt-zone/org-y z1) p)))
                          (tt-move! e z1 p (- d (tt-cur-distance e z1 p z0 r)))
                          (setf (tt-exec/rp1 e) (tt-exec/rp0 e) (tt-exec/rp2 e) p)
                          (when (= op #x3B) (setf (tt-exec/rp0 e) p))))
           (#x3C (let ((z0 (zone tt-exec/zp0)) (z1 (zone tt-exec/zp1)))               ; ALIGNRP
                   (tt-loop e (lambda (p) (tt-check z1 p)
                                (tt-move! e z1 p (- (tt-cur-distance e z1 p z0 (tt-check z0 (tt-exec/rp0 e)))))))))
           (#x27 (let* ((z0 (zone tt-exec/zp0)) (z1 (zone tt-exec/zp1))               ; ALIGNPTS
                        (p2 (tt-check z0 (pop!))) (p1 (tt-check z1 (pop!)))
                        (d (/ (tt-cur-distance e z0 p2 z1 p1) 2)))
                   (tt-move! e z1 p1 d) (tt-move! e z0 p2 (- d))))
           (#x29 (let* ((z (zone tt-exec/zp0)) (p (tt-check z (pop!))))                ; UTP
                   (setf (aref (tt-zone/touch z) p)
                         (logandc2 (aref (tt-zone/touch z) p)
                                   (logior (if (zerop (tt-exec/fv-x e)) 0 1) (if (zerop (tt-exec/fv-y e)) 0 2))))))
           ((#x30 #x31) (tt-interpolate-untouched e (if (= op #x31) :x :y)))          ; IUP
           ((#x32 #x33) (multiple-value-bind (dx dy) (tt-reference-shift e op)       ; SHP
                          (let ((z (zone tt-exec/zp2)))
                            (tt-loop e (lambda (p) (tt-shift! z (tt-check z p) dx dy e))))))
           ((#x34 #x35) (multiple-value-bind (dx dy ref-zone ref) (tt-reference-shift e op) ; SHC
                          (let* ((z (zone tt-exec/zp2)) (c (pop!)) (ends (tt-zone/ends z)))
                            (unless (< -1 c (length ends)) (tt-fail "no such contour"))
                            (for-each-in-range (if (zerop c) 0 (1+ (aref ends (1- c)))) (1+ (aref ends c))
                              (lambda (p)
                                (unless (and (eq z ref-zone) (= p ref))
                                  (tt-shift! z p dx dy e)))))))
           ((#x36 #x37) (multiple-value-bind (dx dy ref-zone ref) (tt-reference-shift e op) ; SHZ
                          (let* ((z (tt-zone-of e (pop!))) (ends (tt-zone/ends z)))
                            (dotimes (p (if (plusp (length ends)) (1+ (aref ends (1- (length ends)))) (length (tt-zone/cur-x z))))
                              (unless (and (eq z ref-zone) (= p ref)) (tt-shift! z p dx dy nil))))))
           (#x38 (let* ((d (pop!)) (z (zone tt-exec/zp2)))                              ; SHPIX
                   (tt-loop e (lambda (p) (tt-shift! z (tt-check z p) (* d (tt-exec/fv-x e)) (* d (tt-exec/fv-y e)) e)))))
           (#x39 (tt-interpolate e))                                                   ; IP
           (#x80 (let ((z (zone tt-exec/zp0)))                                         ; FLIPPT
                   (tt-loop e (lambda (p) (tt-check z p) (setf (aref (tt-zone/on z) p) (not (aref (tt-zone/on z) p)))))))
           ((#x81 #x82) (let* ((z (zone tt-exec/zp0)) (high (pop!)) (low (pop!)))       ; FLIPRGON, FLIPRGOFF
                          (for-each-in-range low (1+ high)
                            (lambda (p) (setf (aref (tt-zone/on z) (tt-check z p)) (= op #x81))))))
           ((#x5D #x71 #x72) (tt-delta-points e (case op (#x5D 0) (#x71 16) (t 32))))  ; DELTAP1-3
           ((#x73 #x74 #x75) (tt-delta-cvt e (case op (#x73 0) (#x74 16) (t 32))))     ; DELTAC1-3
           (t (let ((idef (gethash op (tt-exec/idefs e))))
                (if idef
                    (destructuring-bind (c s f) idef (tt-run e c s f))
                    (tt-fail (format nil "instruction ~X" op)))))))))
    next))

(defun tt-scan-control (e flags)
  "Whether SCANCTRL's FLAGS turn dropout control on at E's size (D163): a threshold of 255 always, 0 never, else
on at sizes up to it (bit 8) and off above it (bit 11); the glyphs are neither rotated nor stretched."
  (let ((threshold (logand flags #xFF)) (ppem (tt-exec/ppem e)) (on (tt-exec/scan-control e)))
    (cond ((= threshold #xFF) t)
          ((zerop threshold) nil)
          (t (when (and (logtest flags #x100) (<= ppem threshold)) (setq on t))
             (when (and (logtest flags #x800) (> ppem threshold)) (setq on nil))
             on))))

(defun tt-store! (e vector k value)
  "Set element K of VECTOR (storage or control values) to VALUE."
  (declare (ignore e))
  (unless (and (integerp k) (< -1 k (length vector))) (tt-fail "no such storage or control value"))
  (setf (aref vector k) value))

(defun tt-fetch (vector k)
  "Element K of VECTOR (storage or control values)."
  (unless (and (integerp k) (< -1 k (length vector))) (tt-fail "no such storage or control value"))
  (aref vector k))

(defun tt-call (e f)
  "Call E's function F."
  (let ((function (gethash f (tt-exec/functions e))))
    (unless function (tt-fail "no such function"))
    (destructuring-bind (code start end) function (tt-run e code start end))))

(defun tt-loop (e function)
  "Call FUNCTION with each of the loop count's points popped, then set the count back to 1."
  (dotimes (k (tt-exec/loop-count e)) (funcall function (tt-pop e)))
  (setf (tt-exec/loop-count e) 1))

(defun tt-reference-shift (e op)
  "How far SHP, SHC and SHZ (OP) move points: the displacement of rp2 (zp1) or, for an odd OP, rp1 (zp0) along the
freedom vector; then that point's zone and number."
  (let* ((odd? (oddp op)) (z (tt-zone-of e (if odd? (tt-exec/zp0 e) (tt-exec/zp1 e))))
         (p (tt-check z (if odd? (tt-exec/rp1 e) (tt-exec/rp2 e))))
         (d (tt-project e (- (aref (tt-zone/cur-x z) p) (aref (tt-zone/org-x z) p))
                        (- (aref (tt-zone/cur-y z) p) (aref (tt-zone/org-y z) p))))
         (fx (tt-exec/fv-x e)) (fy (tt-exec/fv-y e))
         (dot (let ((v (+ (* fx (tt-exec/pv-x e)) (* fy (tt-exec/pv-y e))))) (if (< (abs v) 0.0001) 1.0 v))))
    (values (/ (* d fx) dot) (/ (* d fy) dot) z p)))

(defun tt-miap (e op)
  "MIAP: move a point to a control value's distance along the projection vector, rounded for #x3F unless the control
value is further than the cut-in from where the point is."
  (let* ((n (tt-pop e)) (z (tt-zone-of e (tt-exec/zp0 e))) (p (tt-check z (tt-pop e)))
         (distance (tt-fetch (tt-exec/cvt e) n)))
    (when (zerop (tt-exec/zp0 e))
      (setf (aref (tt-zone/org-x z) p) (round (* distance (tt-exec/fv-x e)))
            (aref (tt-zone/org-y z) p) (round (* distance (tt-exec/fv-y e)))
            (aref (tt-zone/cur-x z) p) (aref (tt-zone/org-x z) p)
            (aref (tt-zone/cur-y z) p) (aref (tt-zone/org-y z) p)))
    (let ((now (tt-project e (aref (tt-zone/cur-x z) p) (aref (tt-zone/cur-y z) p))))
      (when (= op #x3F)
        (when (> (abs (- distance now)) (tt-exec/cut-in e)) (setq distance now))
        (setq distance (tt-round e distance)))
      (tt-move! e z p (- distance now)))
    (setf (tt-exec/rp0 e) p (tt-exec/rp1 e) p)))

(defun tt-move-relative (e op mirp?)
  "MDRP (or MIRP when MIRP?): place a point from rp0 at its original distance (MIRP: a control value's), rounded,
kept to the minimum distance and making it rp0 as OP's bits say."
  (let* ((cvt-distance (and mirp? (let ((n (tt-pop e))) (if (= n -1) 0 (tt-fetch (tt-exec/cvt e) n)))))
         (z0 (tt-zone-of e (tt-exec/zp0 e))) (z1 (tt-zone-of e (tt-exec/zp1 e)))
         (p (tt-check z1 (tt-pop e))) (r (tt-check z0 (tt-exec/rp0 e)))
         (sw-value (tt-exec/sw-value e)) (sw-cut-in (tt-exec/sw-cut-in e)))
    (when (and mirp? (zerop (tt-exec/zp1 e)))
      (setf (aref (tt-zone/org-x z1) p) (round (+ (aref (tt-zone/org-x z0) r) (* cvt-distance (tt-exec/fv-x e))))
            (aref (tt-zone/org-y z1) p) (round (+ (aref (tt-zone/org-y z0) r) (* cvt-distance (tt-exec/fv-y e))))
            (aref (tt-zone/cur-x z1) p) (aref (tt-zone/org-x z1) p)
            (aref (tt-zone/cur-y z1) p) (aref (tt-zone/org-y z1) p)))
    (let* ((org (tt-org-distance e z1 p z0 r))
           (current (tt-cur-distance e z1 p z0 r))
           (wanted (if mirp? cvt-distance org)))
      ;; the single width
      (when (< (abs (- (abs wanted) sw-value)) sw-cut-in)
        (setq wanted (if (minusp wanted) (- sw-value) sw-value)))
      (when (and mirp? (tt-exec/auto-flip e) (minusp (* org wanted)))
        (setq wanted (- wanted)))
      (let ((distance (cond ((not (logtest op 4)) wanted)
                            (mirp? (when (and (= (tt-exec/zp0 e) (tt-exec/zp1 e)) (> (abs (- wanted org)) (tt-exec/cut-in e)))
                                     (setq wanted org))
                                   (tt-round e wanted))
                            (t (tt-round e wanted)))))
        (when (logtest op 8)                                                    ; the minimum distance
          (let ((minimum (tt-exec/min-distance e)))
            (if (>= org 0)
                (setq distance (max distance minimum))
                (setq distance (min distance (- minimum))))))
        (tt-move! e z1 p (- distance current))))
    (setf (tt-exec/rp1 e) (tt-exec/rp0 e) (tt-exec/rp2 e) p)
    (when (logtest op #x10) (setf (tt-exec/rp0 e) p))))

(defun tt-interpolate (e)
  "IP: each point keeps its place between rp1 (zp0) and rp2 (zp1) in proportion, original to current."
  (let* ((z0 (tt-zone-of e (tt-exec/zp0 e))) (z1 (tt-zone-of e (tt-exec/zp1 e))) (z2 (tt-zone-of e (tt-exec/zp2 e)))
         (r1 (tt-check z0 (tt-exec/rp1 e))) (r2 (tt-check z1 (tt-exec/rp2 e)))
         (old-range (tt-org-distance e z1 r2 z0 r1)) (new-range (tt-cur-distance e z1 r2 z0 r1)))
    (tt-loop e (lambda (p)
                 (tt-check z2 p)
                 (let* ((org (tt-org-distance e z2 p z0 r1)) (current (tt-cur-distance e z2 p z0 r1))
                        (wanted (if (zerop old-range) org (/ (* org new-range) old-range))))
                   (tt-move! e z2 p (- wanted current)))))))

(defun tt-intersect (e)
  "ISECT: put a point (zp2) where the lines a0 a1 (zp1) and b0 b1 (zp0) cross, or between their middles when they
are parallel."
  (let* ((z0 (tt-zone-of e (tt-exec/zp0 e))) (z1 (tt-zone-of e (tt-exec/zp1 e))) (z2 (tt-zone-of e (tt-exec/zp2 e)))
         (b1 (tt-check z0 (tt-pop e))) (b0 (tt-check z0 (tt-pop e)))
         (a1 (tt-check z1 (tt-pop e))) (a0 (tt-check z1 (tt-pop e))) (p (tt-check z2 (tt-pop e))))
    (flet ((x (z k) (aref (tt-zone/cur-x z) k)) (y (z k) (aref (tt-zone/cur-y z) k)))
      (let* ((dax (- (x z1 a1) (x z1 a0))) (day (- (y z1 a1) (y z1 a0)))
             (dbx (- (x z0 b1) (x z0 b0))) (dby (- (y z0 b1) (y z0 b0)))
             (dx (- (x z0 b0) (x z1 a0))) (dy (- (y z0 b0) (y z1 a0)))
             (denominator (- (* dax dby) (* day dbx))))
        (if (zerop denominator)
            (setf (aref (tt-zone/cur-x z2) p) (round (+ (x z1 a0) (x z1 a1) (x z0 b0) (x z0 b1)) 4)
                  (aref (tt-zone/cur-y z2) p) (round (+ (y z1 a0) (y z1 a1) (y z0 b0) (y z0 b1)) 4))
            (let ((u (/ (- (* dx dby) (* dy dbx)) denominator)))
              (setf (aref (tt-zone/cur-x z2) p) (round (+ (x z1 a0) (* u dax)))
                    (aref (tt-zone/cur-y z2) p) (round (+ (y z1 a0) (* u day))))))
        (setf (aref (tt-zone/touch z2) p) (logior (aref (tt-zone/touch z2) p) 3))))))

(defun tt-interpolate-untouched (e axis)
  "IUP: in each contour of the glyph, the points not touched in AXIS (:X or :Y) follow the touched ones around them,
by their font-unit places between them, or shift with the nearer one outside them."
  (let* ((z (tt-zone-of e 1)) (bit (if (eq axis :x) 1 2))
         (org (if (eq axis :x) (tt-zone/org-x z) (tt-zone/org-y z)))
         (cur (if (eq axis :x) (tt-zone/cur-x z) (tt-zone/cur-y z)))
         (units (if (eq axis :x) (tt-zone/units-x z) (tt-zone/units-y z)))
         (touch (tt-zone/touch z)) (ends (tt-zone/ends z)) (start 0))
    (dotimes (c (length ends))
      (let* ((end (aref ends c))
             (touched (remove-if-not (lambda (p) (logtest (aref touch p) bit)) (map-range start (1+ end) #'identity))))
        (when touched
          (flet ((between (a b)
                   ;; the points after A up to before B, around the contour
                   (let ((p (if (= a end) start (1+ a))))
                     (do () ((= p b))
                       (let* ((u1 (aref units a)) (u2 (aref units b)) (lo a) (hi b))
                         (when (> u1 u2) (rotatef u1 u2) (rotatef lo hi))
                         (let ((u (aref units p)))
                           (setf (aref cur p)
                                 (cond ((<= u u1) (+ (aref org p) (- (aref cur lo) (aref org lo))))
                                       ((>= u u2) (+ (aref org p) (- (aref cur hi) (aref org hi))))
                                       (t (tt-round-half (+ (aref cur lo) (/ (* (- u u1) (- (aref cur hi) (aref cur lo))) (- u2 u1)))))))))
                       (setq p (if (= p end) start (1+ p)))))))
            (if (null (rest touched))
                (let* ((a (first touched)) (shift (- (aref cur a) (aref org a))))
                  (for-each-in-range start (1+ end)
                    (lambda (p)
                      (unless (= p a)
                        (setf (aref cur p) (+ (aref org p) shift))))))
                (mapc #'between touched (append (rest touched) (list (first touched)))))))
        (setq start (1+ end))))))

(defun tt-delta-step (e arg base)
  "The 26.6 step of the DELTA argument ARG at this size, or NIL when it is for another; BASE 0, 16 or 32."
  (let ((size (+ (tt-exec/delta-base e) base (ldb (byte 4 4) arg))))
    (when (= size (tt-exec/ppem e))
      (let ((step (ldb (byte 4 0) arg)))
        (truncate (* 64 (if (>= step 8) (- step 7) (- step 8))) (ash 1 (tt-exec/delta-shift e)))))))

(defun tt-delta-points (e base)
  "DELTAP: move points by small steps at one size."
  (let ((n (tt-pop e)) (z (tt-zone-of e (tt-exec/zp0 e))))
    (dotimes (k n)
      (let* ((p (tt-pop e)) (arg (tt-pop e)) (step (tt-delta-step e arg base)))
        (when step (tt-move! e z (tt-check z p) step))))))

(defun tt-delta-cvt (e base)
  "DELTAC: change control values by small steps at one size."
  (let ((n (tt-pop e)))
    (dotimes (k n)
      (let* ((c (tt-pop e)) (arg (tt-pop e)) (step (tt-delta-step e arg base)))
        (when step (tt-store! e (tt-exec/cvt e) c (+ (tt-fetch (tt-exec/cvt e) c) step)))))))

;;; a face's programs at a size, and a glyph's

(defun tt-face-programs (face)
  "Where FACE's fpgm, prep and cvt tables are and their lengths, and maxp's twilight points, storage and stack:
(fpgm fpgm-length prep prep-length cvt cvt-length twilight storage), or NIL when it has no prep and no fpgm."
  (let* ((data (tt-face/data face)) (count (tt-u16 data 4)))
    (flet ((table (name)
             (dotimes (k count nil)
               (let ((at (+ 12 (* 16 k))))
                 (when (string= name (map 'string #'code-char (subseq data at (+ at 4))))
                   (return (cons (tt-u32 data (+ at 8)) (tt-u32 data (+ at 12)))))))))
      (let ((fpgm (table "fpgm")) (prep (table "prep")) (cvt (table "cvt ")) (maxp (table "maxp")))
        (when (and (or fpgm prep) maxp (>= (cdr maxp) 32))
          (list (car fpgm) (or (cdr fpgm) 0) (car prep) (or (cdr prep) 0) (car cvt) (or (cdr cvt) 0)
                (tt-u16 data (+ (car maxp) 16)) (tt-u16 data (+ (car maxp) 18))))))))

(defun tt-size-exec (face ppem)
  "FACE's programs run at PPEM pixels to the em: the fpgm, then the scaled control values and the prep.  A list of the
exec and what every glyph program starts from: the graphics state, control values, storage and twilight zone the
prep left; NIL when FACE has no programs or they fail.  Kept by size in the face."
  (let ((cache (tt-face/programs face)))
    (multiple-value-bind (known found?) (gethash ppem cache)
      (if found?
          known
          (setf (gethash ppem cache)
                (let ((programs (tt-face-programs face)))
                  (when programs
                    (destructuring-bind (fpgm fpgm-length prep prep-length cvt cvt-length twilight storage) programs
                      (handler-case
                          (let* ((data (tt-face/data face)) (e (make-tt-exec))
                                 (scale (/ (* 64.0 ppem) (tt-face/units face))))
                            (setf (tt-exec/ppem e) ppem (tt-exec/scale e) scale
                                  (tt-exec/coordinates e) (tt-face/coordinates face)
                                  (tt-exec/storage e) (make-array (max 1 storage) :initial-element 0)
                                  (tt-exec/cvt e) (let* ((v (make-array (floor cvt-length 2) :initial-element 0))
                                                         (deltas (tt-cvt-deltas face (length v))))
                                                    (dotimes (k (length v) v)
                                                      (setf (aref v k) (tt-round-half (* scale (+ (tt-s16 data (+ cvt (* 2 k)))
                                                                                          (if deltas (aref deltas k) 0)))))))
                                  (aref (tt-exec/zones e) 0) (tt-new-zone (max 1 twilight)))
                            (when fpgm (tt-run e data fpgm (+ fpgm fpgm-length)))
                            (setf (tt-exec/sp e) 0)
                            (when prep (tt-run e data prep (+ prep prep-length)))
                            (setf (tt-exec/sp e) 0)
                            (list e (tt-state e) (copy-seq (tt-exec/cvt e)) (copy-seq (tt-exec/storage e))
                                  (tt-copy-zone (aref (tt-exec/zones e) 0))))
                        (error (c) (tt-given-up :size c)))))))))))

(defun tt-glyph-outline (face glyph)
  "GLYPH's simple outline in FACE: its points' x and y (font units; at a variable font's instance, varied by
TT-VARY-POINTS), on-curve flags and contour ends (vectors), where its instructions are in the face's data and how
long, and its xMin; NIL for a composite or empty glyph."
  (multiple-value-bind (at length) (tt-glyph-span face glyph)
    (unless (zerop length)
      (let* ((data (tt-face/data face)) (count (tt-s16 data at)))
        (when (plusp count)
          (let* ((contours (tt-simple-contours data at count))
                 (points (apply #'append contours))
                 (ends (let ((n -1)) (map 'vector (lambda (c) (incf n (length c))) contours)))
                 (instructions (tt-u16 data (+ at 10 (* 2 count)))))
            (multiple-value-bind (xs ys) (if (tt-face/coordinates face)
                                             (tt-vary-points face glyph (map 'vector #'first points) (map 'vector #'second points) ends)
                                             (values (map 'vector #'first points) (map 'vector #'second points)))
              (values xs ys (map 'vector #'third points) ends (+ at 12 (* 2 count)) instructions (tt-s16 data (+ at 2))))))))))

(defun tt-lsb (face glyph)
  "GLYPH's left side bearing in FACE, in font units."
  (let* ((data (tt-face/data face)) (n (tt-face/metric-count face)) (hmtx (tt-face/hmtx face)))
    (if (< glyph n)
        (tt-s16 data (+ hmtx (* 4 glyph) 2))
        (tt-s16 data (+ hmtx (* 4 n) (* 2 (- glyph n)))))))

(defun tt-hinted-contours (face glyph ppem &optional (depth 0))
  "GLYPH's contours in FACE hinted by the font's own programs at PPEM pixels to the em: (x y kind) points in pixels,
y up, each with its unhinted x as a fourth element; a composite glyph's components each hinted and placed (their
offsets on whole pixels when the glyph asks).  NIL when the glyph is empty, scales a component, the font has no
programs or they fail (the caller hints another way).  A second value: the scan converter's dropout rule (SCANTYPE)
when the programs turned dropout control on (SCANCTRL), else NIL (D163)."
  (multiple-value-bind (at length) (tt-glyph-span face glyph)
    (cond ((or (zerop length) (> depth 8)) nil)
          ((minusp (tt-s16 (tt-face/data face) at)) (tt-hinted-composite face (+ at 10) ppem depth glyph))
          (t (tt-hinted-simple face glyph ppem)))))

(defun tt-hinted-composite (face p ppem depth glyph)
  "The hinted contours of the composite GLYPH whose components start at P of FACE's data, or NIL."
  (let ((data (tt-face/data face)) (scale (/ ppem (float (tt-face/units face)))) (contours '()) (component 0) (dropout nil))
    (multiple-value-bind (shift-x shift-y) (tt-component-shifts face glyph p)
      (if (let next ()                        ; whether every component is there
            (let* ((flags (tt-u16 data p)) (glyph (tt-u16 data (+ p 2))) (q (+ p 4)) (dx 0) (dy 0))
              (if (logtest flags 1)
                  (progn (setq dx (tt-s16 data q) dy (tt-s16 data (+ q 2))) (incf q 4))
                  (progn (setq dx (let ((v (aref data q))) (if (> v 127) (- v 256) v))
                               dy (let ((v (aref data (1+ q)))) (if (> v 127) (- v 256) v)))
                         (incf q 2)))
              (when (and (logtest flags 2) (not (logtest flags #xC8)))
                (when shift-x (incf dx (aref shift-x component)) (incf dy (aref shift-y component)))
                (incf component)
                (let* ((x (* dx scale)) (y (* dy scale))
                       (x (if (logtest flags 4) (round x) x)) (y (if (logtest flags 4) (round y) y))
                       (component (multiple-value-bind (contours rule) (tt-hinted-contours face glyph ppem (1+ depth))
                                    (setq dropout (or dropout rule))
                                    contours)))
                  (when component
                    (dolist (contour component)
                      (push (mapcar (lambda (point)
                                      (destructuring-bind (px py kind ox) point (list (+ px x) (+ py y) kind (+ ox x))))
                                    contour)
                            contours))
                    (setq p q)
                    (or (not (logtest flags #x20)) (next)))))))
          (values (reverse contours) dropout)
          nil))))

(defun tt-copy-zone (zone)
  "A copy of ZONE."
  (make-tt-zone (copy-seq (tt-zone/org-x zone)) (copy-seq (tt-zone/org-y zone)) (copy-seq (tt-zone/cur-x zone))
                (copy-seq (tt-zone/cur-y zone)) (copy-seq (tt-zone/units-x zone)) (copy-seq (tt-zone/units-y zone))
                (copy-seq (tt-zone/touch zone)) (copy-seq (tt-zone/on zone)) (tt-zone/ends zone)))

(defun tt-gasp-hint? (face ppem mode)
  "Whether FACE's gasp table lets its programs hint at PPEM in MODE (:GRAY :MONO :SUBPIXEL): GASP_GRIDFIT, or for
ClearType GASP_SYMMETRIC_GRIDFIT too; with no gasp table, yes."
  (let* ((data (tt-face/data face)) (count (tt-u16 data 4))
         (gasp (dotimes (k count nil)
                 (let ((at (+ 12 (* 16 k))))
                   (when (string= "gasp" (map 'string #'code-char (subseq data at (+ at 4)))) (return (tt-u32 data (+ at 8))))))))
    (if (null gasp)
        t
        (let ((ranges (tt-u16 data (+ gasp 2))))
          (dotimes (k ranges t)
            (let ((at (+ gasp 4 (* 4 k))))
              (when (<= ppem (tt-u16 data at))
                (let ((behavior (tt-u16 data (+ at 2))))
                  (return (logtest behavior (if (eq mode :subpixel) 5 1)))))))))))

(defun tt-round-half (x)
  "X rounded to an integer, halves away from zero, as the scaler rounds a size's original points, its control
values and WCVTF (D165: CL's ROUND, halves to even, left GDI's hinted outlines a 64th off)."
  (if (minusp x) (- (floor (+ (- x) 1/2))) (floor (+ x 1/2))))

(defun tt-hinted-simple (face glyph ppem)
  "The hinted contours of the simple GLYPH of FACE (TT-HINTED-CONTOURS), or NIL."
  (let ((size (tt-size-exec face ppem)))
    (when size
      (destructuring-bind (e state cvt storage twilight) size
        (multiple-value-bind (xs ys on ends code-at code-length x-min) (tt-glyph-outline face glyph)
          (when xs
            (handler-case
                (let* ((n (length xs)) (count (+ n 4)) (scale (tt-exec/scale e)) (zone (tt-new-zone count ends))
                       (pp1 (- x-min (tt-lsb face glyph))))
                  (dotimes (k count)
                    (let ((ux (cond ((< k n) (aref xs k)) ((= k n) pp1) ((= k (1+ n)) (+ pp1 (tt-advance face glyph))) (t 0)))
                          (uy (if (< k n) (aref ys k) 0)))
                      (setf (aref (tt-zone/units-x zone) k) ux (aref (tt-zone/units-y zone) k) uy
                            (aref (tt-zone/org-x zone) k) (tt-round-half (* ux scale)) (aref (tt-zone/org-y zone) k) (tt-round-half (* uy scale))
                            (aref (tt-zone/on zone) k) (if (< k n) (aref on k) t))))
                  (replace (tt-zone/cur-x zone) (tt-zone/org-x zone))
                  (replace (tt-zone/cur-y zone) (tt-zone/org-y zone))
                  ;; the phantom points on the grid
                  (setf (aref (tt-zone/cur-x zone) n) (* 64 (round (aref (tt-zone/cur-x zone) n) 64))
                        (aref (tt-zone/cur-x zone) (1+ n)) (* 64 (round (aref (tt-zone/cur-x zone) (1+ n)) 64)))
                  (setf (aref (tt-exec/zones e) 1) zone (tt-exec/sp e) 0 (tt-exec/steps e) 0 (tt-exec/depth e) 0
                        (tt-exec/cvt e) (copy-seq cvt) (tt-exec/storage e) (copy-seq storage))
                  (tt-restore-state! e state)
                  (setf (aref (tt-exec/zones e) 0) (tt-copy-zone twilight))
                  (when (and (plusp code-length) (not (logtest (tt-exec/instruct-control e) 1)))
                    (tt-run e (tt-face/data face) code-at (+ code-at code-length)))
                  (let next ((c 0) (start 0) (contours '()))
                    (if (>= c (length ends))
                        (values (reverse contours)
                                (and (tt-exec/scan-control e) (not (member (tt-exec/scan-type e) '(2 6)))
                                     (tt-exec/scan-type e)))
                        (next (1+ c) (1+ (aref ends c))
                              (cons (map-range start (1+ (aref ends c))
                                      (lambda (k)
                                        (list (/ (aref (tt-zone/cur-x zone) k) 64.0) (/ (aref (tt-zone/cur-y zone) k) 64.0)
                                              (aref (tt-zone/on zone) k) (/ (aref (tt-zone/org-x zone) k) 64.0))))
                                    contours)))))
              (error (c) (tt-given-up :glyph c)))))))))
