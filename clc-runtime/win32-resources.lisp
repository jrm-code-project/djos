;;; -*- mode: lisp; -*-
;;;; Resources of Win32 programs (D123; split from win32-gui.lisp), read from a module's laid-out image: finding
;;;; them, bitmaps, menus, strings and accelerators, and USER32's functions for these.

(in-package "DJOS-SYSTEM")

;;; ---- resources

(defun w-image-wstring (image at)
  "The UTF-16 string at AT in IMAGE, to its NUL: the string and the offset after the NUL."
  (let ((out (make-string-output-stream)))
    (do ((i at (+ i 2))) ((= (u16 image i) 0) (values (get-output-stream-string out) (+ i 2)))
      (write-char (code-char (u16 image i)) out))))

(defun w-resource-key (argument)
  "A resource's name as a program passes it: an integer (MAKEINTRESOURCE) or a string, upper case."
  (if (< argument #x10000) argument (string-upcase (w-wstring argument))))

(defun w-resource (module type name)
  "The RVA and size of MODULE's resource TYPE NAME (integers or upper-case strings), any language;
NIL when there is none."
  (let* ((image (w-module/image module)) (pe (w-module/pe module))
         (root (and pe (pe-directory pe +pe-resource-directory+))))
    (when root
      (labels ((find-entry (dir key)
                 (let ((count (+ (u16 image (+ dir 12)) (u16 image (+ dir 14)))))
                   (dotimes (i count nil)
                     (let* ((e (+ dir 16 (* 8 i)))
                            (n (little-endian-u32 image e)) (offset (little-endian-u32 image (+ e 4))))
                       (when (cond ((null key) t)
                                   ((integerp key) (and (not (logbitp 31 n)) (= n key)))
                                   (t (and (logbitp 31 n)
                                           (let* ((at (+ root (logand n #x7FFFFFFF)))
                                                  (len (u16 image at)))
                                             (and (= len (length key))
                                                  (dotimes (j len t)
                                                    (unless (char-equal (code-char (u16 image (+ at 2 (* 2 j)))) (char key j))
                                                      (return nil))))))))
                         (return offset))))))
               (sub (offset) (+ root (logand offset #x7FFFFFFF)))
               (language-entry (dir)
                 ;; US English, then neutral, then any English, then the first
                 (let* ((count (+ (u16 image (+ dir 12)) (u16 image (+ dir 14))))
                        (ids (map-range 0 count
                               (lambda (i) (little-endian-u32 image (+ dir 16 (* 8 i)))))))
                   (find-entry dir (or (find 1033 ids) (find 0 ids)
                                       (find-if (lambda (id) (= (logand id #x3FF) 9)) ids)
                                       (first ids))))))
        (let* ((types (find-entry root type))
               (names (and types (find-entry (sub types) name)))
               (language (and names (language-entry (sub names)))))
          (when language
            (let ((data (+ root language)))
              (values (little-endian-u32 image data) (little-endian-u32 image (+ data 4))))))))))

(defun w-instance-module (instance)
  "Resolve INSTANCE by module base, falling back to the program's executable."
  (or (w-module-at instance) (w-exe)))

(defun w-decode-dib (image at)
  "The W-BITMAP of the DIB (BITMAPINFOHEADER, colors, bits) at AT in IMAGE."
  (let* ((header (little-endian-u32 image at))
         (core (= header 12))
         (width (if core (u16 image (+ at 4)) (w-s32 (little-endian-u32 image (+ at 4)))))
         (raw-height (if core (u16 image (+ at 6)) (w-s32 (little-endian-u32 image (+ at 8)))))
         (height (abs raw-height))
         (bits (u16 image (+ at (if core 10 14))))
         (compression (if core 0 (little-endian-u32 image (+ at 16))))
         (used (if core 0 (little-endian-u32 image (+ at 32))))
         (colors (if (<= bits 8) (if (> used 0) used (ash 1 bits)) 0))
         (entry (if core 3 4))
         (palette (+ at header))
         (data (+ palette (* entry colors) (if (= compression 3) 12 0)))
         (stride (* 4 (ceiling (* width bits) 32)))
         (pixels (make-array (* 4 width height) :element-type '(unsigned-byte 8) :initial-element 0))
         (table (make-array (max 1 colors))))
    (unless (member compression '(0 3))
      (error "A compressed bitmap (~D) is not supported." compression))
    (dotimes (i colors)
      (let ((p (+ palette (* entry i))))
        (setf (aref table i) (w-color (aref image (+ p 2)) (aref image (+ p 1)) (aref image p)))))
    (dotimes (row height)
      (let ((line (+ data (* stride (if (plusp raw-height) (- height 1 row) row)))))
        (dotimes (x width)
          (let ((value
                  (case bits
                    (1 (aref table (ldb (byte 1 (- 7 (mod x 8))) (aref image (+ line (floor x 8))))))
                    (4 (aref table (let ((b (aref image (+ line (floor x 2))))) (if (evenp x) (ash b -4) (logand b 15)))))
                    (8 (aref table (aref image (+ line x))))
                    (16 (let ((v (u16 image (+ line (* 2 x)))))
                          (w-color (* 8 (ldb (byte 5 10) v)) (* 8 (ldb (byte 5 5) v)) (* 8 (ldb (byte 5 0) v)))))
                    (24 (let ((p (+ line (* 3 x)))) (w-color (aref image (+ p 2)) (aref image (+ p 1)) (aref image p))))
                    (t (let ((p (+ line (* 4 x)))) (w-color (aref image (+ p 2)) (aref image (+ p 1)) (aref image p))))))
                (o (* 4 (+ (* row width) x))))
            (setf (aref pixels o) (ldb (byte 8 0) value)
                  (aref pixels (+ o 1)) (ldb (byte 8 8) value)
                  (aref pixels (+ o 2)) (ldb (byte 8 16) value))))))
    (make-w-bitmap width height pixels)))

(defun w-parse-menu (image at)
  "The items of the MENU template at AT: a list of W-MENU-ITEM."
  (let ((pos (+ at 4 (u16 image (+ at 2)))))
    (labels ((items ()
               (let next ((result '()))
                 (let ((flags (u16 image pos)) (id 0))
                   (incf pos 2)
                   (unless (logtest flags #x10) (setq id (u16 image pos)) (incf pos 2))
                   (multiple-value-bind (text end) (w-image-wstring image pos)
                     (setq pos end)
                     (let ((result (cons (make-w-menu-item text id flags (if (logtest flags #x10) (items) '())) result)))
                       (if (logtest flags #x80) (reverse result) (next result))))))))
      (items))))

(defun w-load-menu (module name)
  "Parse MODULE's menu resource NAME and return a new handle, or zero if absent."
  (multiple-value-bind (rva size) (w-resource module 4 name)
    (declare (ignore size))
    (if rva (w-new-handle (w-parse-menu (w-module/image module) rva)) 0)))

(defun w-menu-find (items id)
  "Search ITEMS and their submenus depth first for command ID, returning the item or NIL."
  (dolist (item items nil)
    (if (w-menu-item/items item)
        (let ((found (w-menu-find (w-menu-item/items item) id))) (when found (return found)))
        (when (= (w-menu-item/id item) id) (return item)))))

;;; ---- USER32: resources

(defun w-load-bitmap ()
  "Decode the requested bitmap resource and return a handle, or zero if not found."
  (let* ((module (w-instance-module (%w-arg 0))))
    (multiple-value-bind (rva size) (w-resource module 2 (w-resource-key (%w-arg 1)))
      (declare (ignore size))
      (if rva (w-new-handle (w-decode-dib (w-module/image module) rva)) 0))))

(defun w-load-string ()
  "Copy a string resource into a bounded wide buffer or store its address for a zero limit. Return
the character count."
  ;; LoadStringW (instance, id, buffer, max)
  (let* ((module (w-instance-module (%w-arg 0))) (id (w-uint 1)) (buffer (%w-arg 2)) (max (w-int 3)))
    (multiple-value-bind (rva size) (w-resource module 6 (1+ (ash id -4)))
      (declare (ignore size))
      (if (null rva)
          (progn (when (> max 0) (w-put-u16 buffer 0)) 0)
          (let ((image (w-module/image module)) (at rva))
            (dotimes (i (logand id 15)) (incf at (* 2 (1+ (u16 image at)))))
            (let ((len (u16 image at)))
              (if (= max 0)
                  (progn (w-put-u64 buffer (+ (w-module/base module) at 2)) len)
                  (let ((n (min len (1- max))))
                    (w-write buffer image (+ at 2) (+ at 2 (* 2 n)))
                    (w-put-u16 (+ buffer (* 2 n)) 0)
                    n))))))))

(defun w-load-accelerators ()
  "Load accelerator flags, keys and command IDs into a new table and return its handle, or zero if
absent."
  (let ((module (w-instance-module (%w-arg 0))))
    (multiple-value-bind (rva size) (w-resource module 9 (w-resource-key (%w-arg 1)))
      (declare (ignore size))
      (if (null rva)
          0
          (let ((image (w-module/image module)) (entries '()))
            (do ((at rva (+ at 8))) (nil)
              (let ((flags (u16 image at)))
                (push (list flags (u16 image (+ at 2)) (u16 image (+ at 4))) entries)
                (when (logtest flags #x80) (return))))
            (w-new-handle (cons :accelerators (nreverse entries))))))))

(defun w-load-icon ()
  "Return a placeholder handle recording the requested icon resource argument without decoding it."
  (w-new-handle (list :icon (%w-arg 1))))

(defun w-get-menu ()
  "Return the window's menu handle, or zero for no menu or an unknown window."
  (let ((window (lookup-w-window (%w-arg 0)))) (if window (w-window/menu window) 0)))

(defun w-check-menu-item ()
  "Set the check mark by command ID and return its previous flag (8 or 0), or #xFFFFFFFF if absent."
  ;; CheckMenuItem (menu, id, flags): the previous state, or -1 (MF_BYPOSITION is not supported)
  (let* ((items (w-object (%w-arg 0)))
         (item (and (listp items) (w-menu-find items (w-uint 1)))))
    (if (null item)
        #xFFFFFFFF
        (prog1 (if (w-menu-item/checked item) 8 0)
          (setf (w-menu-item/checked item) (logtest (w-uint 2) 8))))))
