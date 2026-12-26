;;; -*- mode: lisp; -*-
;;; The genesis disk (COLD.md 6.9, DECISIONS.md D43): a boot disk that needs nothing from the host
;;; once it is written.  Its ESP holds the kernel, which carries only the genesis unit, and
;;; \warm.bundle, an initrd of the warm runtime modules, the compiler's source, the stage-0 compiler
;;; and a last unit that starts the listener.  At boot genesis links the runtime and the compiler
;;; from the initrd and the listener reads forms typed on COM1, or on the keyboard: the listener disk's
;;; kernel has the console (framebuffer, PS/2, and the Hyper-V synthetic keyboard the listener opens,
;;; DRIVERS.md 7a).  djos-genesis.img (raw) and djos-genesis.vhdx (Hyper-V generation 2) are the same disk.

(in-package "DJOS-CLC-TEST")

(defparameter *genesis-dma-pool-bytes* djos-kernel::+dma-pool-bytes+
  "The DMA pool of a genesis kernel that also loads the compiler: the runtime's and the compiler's
code, and room for code loaded at run time.")

(defparameter *listener-forms* '((djos-system::listener))
  "Final forms for a normal genesis disk.  Enter the interactive listener
after loading the runtime and compiler, using the console and COM1.")

(defparameter *selfhost-forms* '((in-package "DJOS-CL-USER") (djos-system::run-initrd-script "/src/selfhost.lisp"))
  "Final forms for an unattended disk.  Run /src/selfhost.lisp from the
initrd in the target user package; BUILD-GENESIS-DISK! supplies either the
default fixed-point script or the caller's script at that path.")

(defparameter *image-file* "\\djos.core"
  "Root-relative UEFI path checked on each volume by the listener kernel.
A valid saved image takes precedence over the initrd and can supply its own
kernel when the one on the boot disk differs (D67, D68).")

(defparameter *initrd-last-module* "fat"
  "On a listener disk (D98) the last runtime module in the initrd: the storage drivers and FAT32,
which find the boot volume; the modules after it are files on that volume.")

(defun zlib-initrd-files ()
  "Keep the zlib worker's private root on the memory volume, independent of later disk mounts."
  (mapcar (lambda (file) (cons (concatenate 'string "/zlib/" (car file)) (cdr file)))
          (zlib-worker-files)))

(defun console-font-file ()
  "The octets of fonts/console.font (D188), made by tools/mkfont.py."
  (with-open-file (in (asdf:system-relative-pathname "djos-clc" "fonts/console.font") :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      bytes)))

(defun genesis-disk-files (&key (final-forms *listener-forms*) (final-name "LISTENER") extra-files console
                                image-file kernel-options boot-volume)
  "The kernel (BOOTX64.EFI bytes) and the initrd of a genesis disk: the runtime modules, the
compiler's source, the stage-0 compiler, EXTRA-FILES ((name . contents) ...), then the unit of
FINAL-FORMS, /boot/zz-FINAL-NAME.fasl.  With CONSOLE the kernel has the console stack: output on the
framebuffer too, input from the PS/2 and Hyper-V keyboards as well as COM1.  With IMAGE-FILE the
kernel also stages that file from the first volume holding it, an image genesis boots if it can.
KERNEL-OPTIONS are more arguments to KERNEL-PROGRAM.
With BOOT-VOLUME (D98) the initrd keeps the modules up to *INITRD-LAST-MODULE*, the zlib worker
files and a unit that installs them and loads the rest from the boot volume, then the final unit; the third value
is the files for the boot volume, ((name . contents) ...), each named as the initrd would name it
(without the leading slash): the later modules, the compiler's source and the stage-0 compiler, and
EXTRA-FILES."
  (multiple-value-bind (genesis modules) (split-runtime)
    (let* ((compiler (host-compiler-unit))
           (final (djos-clc::unit-object-bytes (cons '(djos-system::compile-mode :normal :dump-macros t) final-forms)
                                               :name final-name))
           (module-files (mapcar (lambda (module)
                                   (destructuring-bind (name . bytes) module
                                     (cons (format nil "/boot/~A.fasl" name) (fasl-bundle (list bytes)))))
                                 modules))
           (cut (and boot-volume
                     (1+ (or (position (format nil "/boot/~A.fasl" *initrd-last-module*) module-files
                                       :key #'car :test #'string=)
                             (error "No runtime module ~S." *initrd-last-module*)))))
           (later (append (if cut (nthcdr cut module-files) '())
                          (list (cons "/src/compiler.lisp" (compiler-source-text))
                                (cons "/warm/compiler.fasl" (fasl-bundle (list compiler))))
                          extra-files))
           (binaries (when boot-volume (zlib-initrd-files)))
           (volume-unit (and boot-volume
                             (djos-clc::unit-object-bytes
                              `((djos-system::install-initrd-binaries ',(mapcar #'car binaries))
                                (djos-system::boot-volume-load
                                 ',(mapcar (lambda (file)
                                             (destructuring-bind (name . bytes) file
                                               (list name (length bytes) (djos-disk-image::crc32 bytes))))
                                           (remove-if-not (lambda (file) (fasl-name? (car file))) later))))
                              :name "VOLUME")))
           (initrd (initrd-bytes
                    (append (if cut (subseq module-files 0 cut) module-files)
                            binaries
                            (if boot-volume
                                (list (cons "/boot/zz-volume.fasl" (fasl-bundle (list volume-unit))))
                                later)
                            (list (cons (format nil "/boot/zz-~(~A~).fasl" final-name) (fasl-bundle (list final)))))))
           (efi (merge-pathnames "djos-genesis-BOOTX64.EFI" (uiop:temporary-directory))))
      (apply #'djos-kernel::build-kernel! efi :bundle (member-frame genesis 0) :warm :esp
             :dma-pool-bytes *genesis-dma-pool-bytes* :console console :image-file image-file
             kernel-options)
      (values (prog1 (with-open-file (in efi :element-type '(unsigned-byte 8))
                       (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                         (read-sequence bytes in)
                         bytes))
                (ignore-errors (delete-file efi)))
              initrd
              (and boot-volume
                   (mapcar (lambda (file)
                             (destructuring-bind (name . contents) file
                               (cons (subseq name 1)
                                     (if (stringp contents)
                                         (map '(vector (unsigned-byte 8)) #'char-code contents)
                                         contents))))
                           later))))))

(defun fasl-name? (name)
  "Return true for the exact lowercase suffix .fasl used by genesis.
Only matching boot-volume entries go into the loader's checksum manifest."
  (let ((n (length name))) (and (>= n 5) (string= ".fasl" name :start2 (- n 5)))))

(defun genesis-disk-mib (contents minimum)
  "The MiB a genesis disk holding the files CONTENTS (octet vectors or strings) is given: at least MINIMUM, and room
for them with a tenth to spare and 16 MiB for the GPT, the FATs and the directories."
  (max minimum (+ 16 (ceiling (* 11/10 (fold-left #'+ 0 (mapcar #'length contents))) (* 1024 1024)))))

(defun build-genesis-disk! (directory &key selfhost quicklisp image-mib (name "djos-genesis")
                                           extra-files kernel-options)
  "Writes DIRECTORY/NAME.img and DIRECTORY/NAME.vhdx, a genesis disk; returns their pathnames.  The
disk ends in the listener; with SELFHOST, instead, in the fixed-point script (*FIXED-POINT-SCRIPT*,
or SELFHOST itself when it is a string, as /src/selfhost.lisp), which runs with no input and ends
the boot.  With QUICKLISP the listener disk also loads ASDF, UIOP and the Quicklisp client
(QUICKLISP-GENESIS-FILES) before the listener starts.  A listener disk's kernel boots an image saved
as \\djos.core on any volume (*IMAGE-FILE*, D67), under the kernel the image carries (D68).  The
disk also includes EXTRA-FILES ((name . contents) ...).  IMAGE-MIB sets the raw disk size in
MiB (by default GENESIS-DISK-MIB: what the files need, at least 64, 128 with QUICKLISP); KERNEL-OPTIONS go to
KERNEL-PROGRAM.
A listener disk keeps only the runtime up to its storage drivers in the initrd (D98): the later
modules, the compiler and EXTRA-FILES are files on the disk's FAT32 volume (boot/, warm/, src/),
which the runtime finds, mounts read-only and loads them from.  The self-host disk keeps everything
in its initrd."
  (multiple-value-bind (kernel initrd volume-files)
      (if selfhost
          (genesis-disk-files :final-forms *selfhost-forms* :final-name "SELFHOST" :kernel-options kernel-options
                              :extra-files (cons (cons "/src/selfhost.lisp"
                                                       (if (stringp selfhost) selfhost *fixed-point-script*))
                                                 extra-files))
          (genesis-disk-files :console t :image-file *image-file* :kernel-options kernel-options :boot-volume t
                              :extra-files (append (list (cons "/boot/console.font" (console-font-file)))
                                                   (and quicklisp (quicklisp-genesis-files)) extra-files)))
    (let* ((directory (uiop:ensure-directory-pathname directory))
           (image (merge-pathnames (format nil "~A.img" name) directory))
           (vhdx (merge-pathnames (format nil "~A.vhdx" name) directory))
           (disk (djos-disk-image:make-disk-image (list* (cons "EFI/BOOT/BOOTX64.EFI" kernel)
                                                         (cons "warm.bundle" initrd)
                                                         volume-files)
                                                  :size-mib (or image-mib
                                                                (genesis-disk-mib (list* kernel initrd (mapcar #'cdr volume-files))
                                                                                  (if quicklisp 128 64))))))
      (ensure-directories-exist image)
      (with-open-file (out image :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
        (write-sequence disk out))
      (djos-disk-image:write-vhdx vhdx disk)
      (values image vhdx))))

;;; ---- image-only disks (M8): the kernel and an image, nothing else

(defun image-frames (image)
  "The frames of the LFB1 image octets IMAGE, a list of (start . size) of each frame's data, after
checking each frame's magic, index and CRC-32 and that IMAGE is a DJOSCORE image."
  (flet ((u32 (o)
           "Read a 32-bit unsigned frame field at byte offset O in IMAGE."
           (djos-disk-image::get-integer image o 4)))
    (let ((frames '()))
      (do ((p 0) (index 0 (1+ index)))
          ((>= p (length image)))
        (let ((size (u32 (+ p djos-constants:+lfb-length+))))
          (unless (and (<= (+ p djos-constants:+lfb-header-bytes+) (length image)) (= (u32 p) djos-constants:+lfb-magic+))
            (error "Frame ~D of the image has no LFB1 magic." index))
          (unless (<= (+ p djos-constants:+lfb-header-bytes+ size) (length image)) (error "Frame ~D of the image is truncated." index))
          (unless (= (u32 (+ p djos-constants:+lfb-index+)) index) (error "The image's frames are out of order at ~D." index))
          (unless (= (djos-disk-image::crc32 image (+ p djos-constants:+lfb-header-bytes+)
                                             (+ p djos-constants:+lfb-header-bytes+ size))
                     (u32 (+ p djos-constants:+lfb-crc+)))
            (error "Frame ~D of the image fails its CRC-32." index))
          (push (cons (+ p djos-constants:+lfb-header-bytes+) size) frames)
          (setf p (+ p djos-constants:+lfb-header-bytes+ size))))
      (setf frames (nreverse frames))
      (unless (and frames (string= "DJOSCORE" (map 'string #'code-char (subseq image (car (first frames)) (+ (car (first frames)) 8)))))
        (error "Not a DJOS image."))
      frames)))

(defun image-kernel (image)
  "The EFI file of the kernel the image octets IMAGE carries: the last frame of a version 3 image
(D68).  A version 2 image carries none: an error."
  (let* ((frames (image-frames image))
         (header (car (first frames)))
         (version (djos-disk-image::get-integer image (+ header 8) 8)))
    (unless (= version 3)
      (error "A version ~D image carries no kernel; save it again under a listener kernel." version))
    (let ((kernel (subseq image (car (car (last frames))) (+ (car (car (last frames))) (cdr (car (last frames)))))))
      (unless (and (= (aref kernel 0) (char-code #\M)) (= (aref kernel 1) (char-code #\Z)))
        (error "The image's last frame is not an EFI file."))
      kernel)))

(defun build-image-disk! (image directory &key (name "djos-image"))
  "Writes DIRECTORY/NAME.img and DIRECTORY/NAME.vhdx, an image-only disk: its FAT32 volume holds only
\\EFI\\BOOT\\BOOTX64.EFI, the executable image of IMAGE under the kernel IMAGE carries (D99, D100).
That kernel finds the image in itself and boots it.  IMAGE is the image's octets or a pathname;
returns the two pathnames."
  (let* ((image (if (typep image '(vector (unsigned-byte 8)))
                    image
                    (with-open-file (in image :element-type '(unsigned-byte 8))
                      (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
                        (read-sequence b in)
                        b))))
         (executable (executable-image (image-kernel image) image))
         (directory (uiop:ensure-directory-pathname directory))
         (raw (merge-pathnames (format nil "~A.img" name) directory))
         (vhdx (merge-pathnames (format nil "~A.vhdx" name) directory))
         ;; the files, their directories and FAT32's overhead, and at least FAT32's smallest volume
         (size-mib (max 64 (+ 16 (ceiling (* 11/10 (length executable)) (* 1024 1024)))))
         (disk (djos-disk-image:make-disk-image (list (cons "EFI/BOOT/BOOTX64.EFI" executable))
                                                :size-mib size-mib)))
    (ensure-directories-exist raw)
    (with-open-file (out raw :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (write-sequence disk out))
    (djos-disk-image:write-vhdx vhdx disk)
    (values raw vhdx)))

;;; ---- talking to the listener over QEMU's serial port (TCP: file character devices take no input
;;; on Windows)

(defparameter *sendkey-names*
  '((#\Space . "spc") (#\( . "shift-9") (#\) . "shift-0") (#\- . "minus") (#\* . "shift-8")
    (#\% . "shift-5") (#\' . "apostrophe") (#\" . "shift-apostrophe") (#\: . "shift-semicolon")
    (#\. . "dot") (#\/ . "slash") (#\= . "equal") (#\+ . "shift-equal") (#\; . "semicolon")
    (#\[ . "bracket_left") (#\] . "bracket_right") (#\{ . "shift-bracket_left")
    (#\} . "shift-bracket_right") (#\, . "comma") (#\< . "shift-comma") (#\> . "shift-dot")
    (#\? . "shift-slash") (#\_ . "shift-minus"))
  "QEMU monitor key names (sendkey) of the characters LISTENER-SESSION types on the PS/2 keyboard
besides letters and digits.")

(defun layout-keys (string layout)
  "The characters that, typed on a QWERTY keyboard, press the keys that give STRING in LAYOUT (a
key of djos-constants:*keyboard-layouts*)."
  (let ((qwerty (list (djos-constants:keymap-bytes nil :qwerty) (djos-constants:keymap-bytes t :qwerty)))
        (other (list (djos-constants:keymap-bytes nil layout) (djos-constants:keymap-bytes t layout))))
    (map 'string (lambda (c)
                   (let next ((shift 0))
                     (if (< shift 2)
                         (let ((code (position (char-code c) (nth shift other))))
                           (if code
                               (code-char (nth code (nth shift qwerty)))
                               (next (1+ shift))))
                         (error "No key gives ~S in ~S." c layout))))
         string)))

(defun sendkey-name (char)
  "Translate CHAR into a QEMU monitor sendkey chord for the QWERTY layout.
Use Shift for uppercase letters and signal an error for unsupported keys."
  (cond ((keywordp char) (string-downcase (symbol-name char)))
        ((cdr (assoc char *sendkey-names*)))
        ((lower-case-p char) (string char))
        ((upper-case-p char) (format nil "shift-~(~C~)" char))
        ((digit-char-p char) (string char))
        (t (error "No key for ~S" char))))

(defun read-ppm (pathname)
  "Width, height and RGB octets of a binary PPM (P6) with maxval 255."
  (let* ((bytes (with-open-file (in pathname :element-type '(unsigned-byte 8))
                  (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8))))
                    (read-sequence b in)
                    b)))
         (position 0))
    (flet ((token ()
             "Skip header whitespace and consume one PPM field, leaving its delimiter unread."
             (do () ((not (member (aref bytes position) '(9 10 13 32)))) (incf position))
             (let ((start position))
               (do () ((member (aref bytes position) '(9 10 13 32))) (incf position))
               (map 'string #'code-char (subseq bytes start position)))))
      (assert (string= (token) "P6"))
      (let ((width (parse-integer (token))) (height (parse-integer (token))))
        (assert (string= (token) "255"))
        (values width height (subseq bytes (1+ position)))))))

(defun font-glyph (font code)
  "The cells of CODE's glyph in FONT, the octets of console.font: one or two integers of 128 bits, the top
row in the highest eight; NIL without a glyph."
  (flet ((u (at n) (let ((v 0)) (dotimes (i n v) (setf v (logior v (ash (aref font (+ at i)) (* 8 i))))))))
    (let* ((page (if (> code #xFFFF) 0 (u (+ 16 (* 2 (ash code -8))) 2)))
           (entry (if (zerop page) 0 (u (+ 528 (* 1024 (1- page)) (* 4 (logand code 255))) 4))))
      (unless (zerop entry)
        (mapcar (lambda (cell)
                  (let ((bits 0))
                    (dotimes (y 16 bits)
                      (setf bits (logior (ash bits 8) (aref font (+ (ash entry -1) (* 16 cell) y)))))))
                (integer-range 0 (1+ (logand entry 1))))))))

(defvar *screen-glyphs* nil
  "Tables from the bits of a glyph, 128 of a narrow one or 256 of a wide one, to its first character.")

(defun screen-glyphs ()
  "*SCREEN-GLYPHS*, made on first use."
  (or *screen-glyphs*
      (let ((font (console-font-file)) (narrow (make-hash-table)) (wide (make-hash-table)))
        (dotimes (code #x10000 (setf *screen-glyphs* (list narrow wide)))
          (destructuring-bind (&optional left right) (font-glyph font code)
            (cond (right (let ((bits (logior (ash left 128) right)))
                           (unless (gethash bits wide) (setf (gethash bits wide) (code-char code)))))
                  ((and left (not (gethash left narrow)))
                   (setf (gethash left narrow) (code-char code)))))))))

(defun screen-cells (pathname)
  "The cells of a screendump of the console, an array of ROWS by COLUMNS integers as FONT-GLYPH gives."
  (multiple-value-bind (width height rgb) (read-ppm pathname)
    (let ((cells (make-array (list (floor height 16) (floor width 8)))))
      (dotimes (row (array-dimension cells 0) cells)
        (dotimes (col (array-dimension cells 1))
          (let ((bits 0))
            (dotimes (y 16)
              (dotimes (x 8)
                (setf bits (logior (ash bits 1)
                                   ;; text of any color: its brightest component counts
                                   (let ((at (* 3 (+ (* (+ (* row 16) y) width) (* col 8) x))))
                                     (if (> (max (aref rgb at) (aref rgb (+ at 1)) (aref rgb (+ at 2))) 128) 1 0))))))
            (setf (aref cells row col) bits)))))))

(defun screen-lines (pathname)
  "The text on a screendump of the console: each cell, or two, whose lit pixels match a glyph of the
console's font exactly (other cells, such as the cursor in inverse video, read as spaces)."
  (let ((cells (screen-cells pathname)))
    (destructuring-bind (narrow wide) (screen-glyphs)
      (mapcar (lambda (row)
                (string-right-trim
                 " "
                 (with-output-to-string (out)
                   (let next ((col 0))
                     (when (< col (array-dimension cells 1))
                       (let* ((bits (aref cells row col))
                              (character (gethash bits narrow))
                              (pair (and (not character) (< (1+ col) (array-dimension cells 1))
                                         (gethash (logior (ash bits 128) (aref cells row (1+ col))) wide))))
                         (write-char (or character pair #\Space) out)
                         (next (+ col (if pair 2 1)))))))))
              (integer-range 0 (array-dimension cells 0))))))

(defun listener-prompt? (text)
  "Whether TEXT ends in a prompt: the listener's \"PACKAGE> \" or the debugger's \"debug[N]> \" (D208), on a
line of its own."
  (let ((n (length text)))
    (and (>= n 4) (string= "> " text :start2 (- n 2))
         (let ((start (position #\Newline text :end (- n 2) :from-end t)))
           (and start (< (1+ start) (- n 2))
                (not (position #\Space text :start (1+ start) :end (- n 2))))))))

(defun without-colors (text)
  "TEXT without its ANSI color sequences, ESC [ ... m (D216)."
  (with-output-to-string (out)
    (let next ((start 0))
      (let* ((escape (search (format nil "~C[" #\Escape) text :start2 start))
             (end (and escape (position-if-not (lambda (c) (or (digit-char-p c) (char= c #\;))) text :start (+ escape 2))))
             (color? (and end (char= (char text end) #\m))))
        (write-string text out :start start :end (cond (color? escape) (escape (+ escape 2)) (t nil)))
        (when escape (next (if color? (1+ end) (+ escape 2))))))))

(defun listener-session (image lines &key (port (djos-kernel::qemu-port 45893)) (timeout 600) (memory 16384) qemu-arguments
                                       (format "raw") (machine "q35") expect-power-off colors)
  "Boot IMAGE in QEMU on MACHINE with MEMORY MiB, disk FORMAT (raw or vhdx)
and extra QEMU-ARGUMENTS.  COM1 uses localhost PORT and the monitor PORT+1.
At each listener or debugger prompt, send a string to COM1 or type (:KEYS
string) through the monitor, followed by Return. (:RAW string) omits Return on COM1.
A preceding (:SCREEN path)
captures a binary PPM at that prompt without consuming another prompt, and a preceding (:PRESS keys)
sends KEYS there: a string to COM1, or a list of the monitor's key names.
For (:AFTER pattern send &optional delay), wait instead for PATTERN in new
output, delay that many seconds, then send a string plus Return or raw bytes
to COM1.  Return the serial transcript without carriage returns and, unless COLORS, without color
sequences, one character per remaining byte, on completion, image save, EOF or expiry of TIMEOUT seconds.
With EXPECT-POWER-OFF require QEMU to exit successfully without host intervention."
  (require :sb-bsd-sockets)
  (multiple-value-bind (process socket)
      (start-qemu memory
                  (list* "-drive" (format nil "file=~A,format=~A" (namestring image) format)
                         "-monitor" (format nil "tcp:127.0.0.1:~D,server=on,wait=off" (+ port 1))
                         qemu-arguments)
                  :machine machine :serial-port port)
    (let ((monitor-port (+ port 1))
          (monitor nil)
          (text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)))
      (unwind-protect
           (flet ((ends-with? (pattern)
                    (let ((start (- (length text) (length pattern))))
                      (and (>= start 0) (string= pattern text :start2 start)))))
             (let ((stream (funcall (find-symbol "SOCKET-MAKE-STREAM" "SB-BSD-SOCKETS") socket
                                    :input t :output t :buffering :none :external-format :latin-1))
                   (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second)))
                   (sent 0) (ended nil) (returned nil))
               (do () ((>= (get-internal-real-time) deadline))
                 (let ((c (read-char-no-hang stream nil :eof)))
                   (cond ((eq c :eof) (return))
                         ((null c) (sleep 0.02))
                         (t (vector-push-extend c text)
                            (let ((line (first lines)))
                              (when (and (consp line) (eq (first line) :after)
                                         (search (second line) text :start2 sent))
                                (destructuring-bind (pattern send &optional delay) (rest (pop lines))
                                  (declare (ignore pattern))
                                  (when delay (sleep delay))
                                  (if (stringp send)
                                      (format stream "~A~C" send #\Return)
                                      (map nil (lambda (b) (write-char (code-char b) stream)) send))
                                  (finish-output stream)
                                  (setq sent (length text)))))
                            (when (and (listener-prompt? text) lines
                                       (not (and (consp (first lines)) (eq (first (first lines)) :after))))
                              (setq sent (length text))
                              (do () ((not (and (consp (first lines)) (member (first (first lines)) '(:screen :press)))))
                                (destructuring-bind (kind argument) (pop lines)
                                  (let ((m (or monitor (setq monitor (monitor-stream monitor-port)))))
                                    (cond ((eq kind :screen)
                                           (ignore-errors (delete-file argument))
                                           (format m "screendump ~A~%" (substitute #\/ #\\ (namestring argument)))
                                           (finish-output m)
                                           (dotimes (attempt 50) (when (probe-file argument) (return)) (sleep 0.1)))
                                          ((stringp argument)
                                           (write-string argument stream)
                                           (finish-output stream))
                                          (t (dolist (key argument)
                                               (format m "sendkey ~A~%" key)
                                               (finish-output m)
                                               (sleep 0.15))))
                                    (sleep 0.5))))
                              (let ((line (pop lines)))
                                (if (or (stringp line) (eq (first line) :raw))
                                    (progn
                                      (if (stringp line) (format stream "~A~C" line #\Return)
                                          (write-string (second line) stream))
                                      (finish-output stream))
                                    (let ((m (or monitor (setq monitor (monitor-stream monitor-port)))))
                                      (map nil (lambda (c)
                                                 (format m "sendkey ~A~%" (sendkey-name c)) (finish-output m)
                                                 ;; QEMU holds each key for 100 ms and queues the next
                                                 (sleep 0.1))
                                           (second line))
                                      (format m "sendkey ret~%") (finish-output m)
                                      ;; the listener answers at a form's last parenthesis: without this wait the
                                      ;; Return could come in the middle of the next line, sent to COM1
                                      (sleep 0.5)))))
                            ;; look only at the end for what this character completes: searching all of a long
                            ;; transcript each time fell so far behind that a guest's last lines were lost
                            ;; when it powered off
                            (when (some #'ends-with? '("DJOS: compiled code returned" "halted" "CLC error")) (setq ended t))
                            (when (ends-with? "returned") (setq returned t))
                            (when (and returned (or ended (search "DJOS: genesis: " text :start2 (max 0 (- (length text) 200)))))
                              (return))
                            (let ((k (search "DJOS: saved image " text :start2 (max 0 (- (length text) 300)))))
                              (when (and k (position #\Newline text :start k)) (return)))))))
               (ignore-errors (close stream))
               (when monitor (ignore-errors (close monitor)))))
        (when expect-power-off
          (let wait ((attempts 50))
            (when (and (plusp attempts) (sb-ext:process-alive-p process))
              (sleep 0.1)
              (wait (1- attempts)))))
        (stop-qemu process))
      (when expect-power-off
        (is (eql 0 (sb-ext:process-exit-code process)) "QEMU did not power off cleanly after QUIT"))
      (let ((transcript (remove #\Return (coerce text 'simple-string))))
        (if colors transcript (without-colors transcript))))))

;;; ---- busybox sh interactive on the listener's console (D91, STRATEGY.md M11's exit)

(in-suite clc-qemu)

(defun shell-session (items &key files (form "(run-program \"/bin/sh\" :root \"/djos\" :terminal t :arguments '(\"-i\") :environment '(\"PS1=djos$ \" \"PATH=/bin\" \"HOME=/\" \"TERM=vt100\"))"))
  "The output of a genesis listener session on a disk whose volume (/djos/) holds busybox as
bin/sh, bin/wc, bin/sleep and bin/cat, or FILES (path . octets) instead, which first evaluates FORM (by default: starts busybox sh -i
with the console as its terminal (D91), prompt \"djos$ \"), then sends ITEMS (LISTENER-SESSION's).  Print
up to 2,500 characters starting at the echoed RUN-PROGRAM call for diagnosis."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (disk (merge-pathnames (format nil "djos-shell-~D.img" (random 1000000 (make-random-state t))) directory))
         (files (or files
                    (let ((busybox (busybox-octets)))
                      (mapcar (lambda (name) (cons (format nil "bin/~A" name) busybox)) '("sh" "wc" "sleep" "cat")))))
         (output (progn
                   (djos-disk-image:write-disk-image
                    disk files
                    :size-mib 64)
                   (unwind-protect
                        (listener-session
                         image
                         (cons form items)
                         :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring disk))
                                               "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))
                     (ignore-errors (delete-file disk))))))
    (let ((start (search "(run-program" output)))
      (when start (format t "~&; the session:~%~A~%" (subseq output start (min (length output) (+ start 2500))))))
    output))

(defun check-shell-output (output &rest expected)
  "Checks that OUTPUT has each string of EXPECTED and no system call DJOS lacks."
  (dolist (s expected)
    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
  (is (not (search "lacks system call" output)) "a system call DJOS lacks: ~A"
      (let ((p (search "lacks system call" output))) (and p (subseq output (max 0 (- p 100)) (+ p 60))))))

(defparameter *shell-prompt* (format nil "~%djos$ ")
  "The shell's prompt at a line's start: not in the echo of the run-program line.")

(test interactive-shell
  "The listener runs busybox sh with the console as its terminal (D91): typed on COM1, a command
runs and its output shows; ash's own line editing (raw mode, echo off) erases with DEL; a pipeline
runs; Ctrl-C interrupts a foreground sleep that never reads, and the shell prompts again; exit
returns to the listener, which reads Lisp again."
  (let* ((prompt *shell-prompt*)
         (output (shell-session
                  `((:after ,prompt "echo hello $((6*7))")
                    (:after ,prompt (101 99 104 111 32 97 98 88 127 99 13))     ; echo abX, DEL, c
                    (:after ,prompt "printf 'a\\nb\\n' | wc -l")
                    ;; longer than the session: only Ctrl-C gets the shell back
                    (:after ,prompt "sleep 1000")
                    (:after "sleep 1000" (3) 2)                                  ; Ctrl-C
                    (:after ,prompt "echo after interrupt")
                    (:after ,prompt "exit")
                    "(+ 1 2)"
                    "(quit)"))))
    (check-shell-output output "hello 42" (format nil "~%abc~%") (format nil "~%2~%") "^C"
                        (format nil "~%after interrupt~%") (format nil "(+ 1 2)~%3"))))

(test interactive-cmd
  "The listener runs Wine's cmd.exe, a Windows PE program, with the console as its terminal (D150): typed
on COM1, a command's output shows; a child reads the terminal to Ctrl-D; Ctrl-C ends a child that waits and
cmd itself, which has no handler for it, and the listener reads Lisp again."
  (let* ((prompt (format nil "~%C:\\>"))
         (output (shell-session
                  `((:after ,prompt "echo hello %OS%")
                    (:after ,prompt "find \"b\"")
                    (:after "find" "abc" 2)
                    (:after "abc" (4) 1)                                         ; Ctrl-D
                    (:after ,prompt "hostname")
                    (:after ,prompt "find \"never\"")
                    (:after "never" (3) 2)                                       ; Ctrl-C
                    "(+ 1 2)"
                    "(quit)")
                  :files (wine-console-files "WINDOWS/SYSTEM32/")
                  :form "(run-program \"/WINDOWS/SYSTEM32/cmd.exe\" :root \"/djos\")")))
    (check-shell-output output "hello Windows_NT" (format nil "abc~%abc") "^C" (format nil "hostname~%DJOS")
                        (format nil "(+ 1 2)~%3"))))

(test console-held-at-start
  "A program holds the console before its first thread runs (D91): with the terminal's input thread started
three seconds late, cmd.exe is by then waiting for a line, and must not take that for the end of its input.
A launch that fails gives the console back."
  (let* ((prompt (format nil "~%C:\\>"))
         (output (shell-session
                  `((:after ,prompt "echo hello %OS%")
                    (:after ,prompt "exit")
                    "(let ((b (make-array 512 :element-type '(unsigned-byte 8)))) (setf (aref b 0) 77 (aref b 1) 90 (aref b 60) 64 (aref b 64) 80 (aref b 65) 69) (list :launch (typep (nth-value 1 (ignore-errors (run-program b :terminal t))) 'error) (djos-system::console-held?) (null djos-system::*console-tty*)))"
                    "(+ 1 2)"
                    "(quit)")
                  :files (wine-console-files "WINDOWS/SYSTEM32/")
                  :form "(let ((f #'djos-system::tty-start-input)) (setf (fdefinition 'djos-system::tty-start-input) (lambda (terminal) (sleep 3) (funcall f terminal))) (run-program \"/WINDOWS/SYSTEM32/cmd.exe\" :root \"/djos\"))")))
    (check-shell-output output "hello Windows_NT" "(:LAUNCH T NIL NIL)" (format nil "(+ 1 2)~%3"))))

(test job-control
  "Job control in busybox sh on the listener (D92): Ctrl-Z stops a foreground sleep, jobs lists
it, fg continues it, still sleeping, and Ctrl-C ends it; cat started in the background stops
at its first read of the terminal (SIGTTIN), and fg gives it the line typed next; bg continues a
stopped job in the background, and kill ends it."
  (let* ((prompt *shell-prompt*)
         (output (shell-session
                  `((:after ,prompt "sleep 1000")
                    (:after "sleep 1000" (26) 2)                                 ; Ctrl-Z
                    (:after ,prompt "jobs")
                    (:after ,prompt "fg")
                    (:after "fg" (3) 3)                                          ; Ctrl-C
                    (:after ,prompt "cat &")
                    (:after ,prompt "jobs" 2)
                    (:after ,prompt "fg")
                    (:after "fg" "meow" 2)
                    (:after "meow" (4) 1)                                        ; Ctrl-D
                    (:after ,prompt "sleep 1000")
                    (:after "sleep 1000" (26) 2)                                 ; Ctrl-Z
                    (:after ,prompt "bg")
                    (:after ,prompt "jobs")
                    (:after ,prompt "kill %1")
                    (:after ,prompt "echo done")
                    (:after ,prompt "exit")
                    "(+ 1 2)"
                    "(quit)"))))
    (check-shell-output output
                        (format nil "^Z[1]+  Stopped                    sleep 1000~%")
                        ;; continued, it sleeps on until Ctrl-C ends it: no prompt in between
                        (format nil "fg~%sleep 1000~%^C~%")
                        "[1]+  Stopped (tty input)        cat"
                        (format nil "fg~%cat~%meow~%meow~%")
                        "[1]+  Running                    sleep 1000"
                        "[1]+  Terminated                 sleep 1000"
                        (format nil "(+ 1 2)~%3"))))

(test ctrl-c-listener
  "Ctrl-C enters BREAK on the computing thread, defers under the mask and can abort a read."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-ctrl-c/" (uiop:temporary-directory))))
         (output
           (listener-session
            image
            `("(defvar *running* t)"
              "(defvar *owner* (djos-system::current-thread))"
              "(progn (print :spinning) (do () ((not *running*) :resumed)))"
              (:after ,(format nil "~%:SPINNING") (3))
              "(list :owner (eq *owner* (djos-system::current-thread)))"
              "(setq *running* nil)"
              "0"
              ,(format nil "(without-interrupts (print :masked) (do () ((plusp (djos-system::%mem-ref32 (+ (djos-system::current-thread-block) ~D))))) (print :safe))"
                       (djos-constants:thread-offset :interrupt-pending))
              (:after ,(format nil "~%:MASKED") (3))
              ":a"
              (:raw "(djos-system::join-thread (djos-system::make-thread (lambda () (print :reading) (list :read (read))) :name \"worker\"))")
              (:after ,(format nil "~%:READING") (3) 1)
              "(continue)"
              (:after "(continue)" ":typed")
              (:keys (:ctrl-c))
              ":a"
              "(list :ready (djos-system::%interrupt-mask))"
              ;; an error typed at the prompt is not the interrupted computation's to handle (D210)
              "(setq *running* t)"
              "(djos-system::call-and-resignal (lambda () (print :waiting) (do () ((not *running*) :waited))))"
              (:after ,(format nil "~%:WAITING") (3))
              "(error \"typed at the prompt\")"
              ":a"
              "(setq *running* nil)"
              ":c"
              "(quit)")
            :memory 2048 :timeout 60 :qemu-arguments '("-smp" "2")))
         (safe (search ":SAFE" output))
         (masked (search ":MASKED" output)))
    (is (search "(:OWNER T)" output) "~A" output)
    (is (search ":RESUMED" output))
    (is (and masked safe (< masked safe)
             (not (search "Keyboard interrupt" output :start2 masked :end2 safe))))
    (is (search "in thread \"worker\"" output) "~A" output)
    (is (search "(:READ :TYPED)" output))
    (is (search ":WAITED" output) "~A" output)
    (is (search "Back in debugger level 1 ---- BREAK: Keyboard interrupt (Ctrl-C)" output))
    ;; five interrupts, and the return to the last one's prompt
    (is (= 6 (count-if (lambda (line) (search "Keyboard interrupt (Ctrl-C)" line))
                       (uiop:split-string output :separator '(#\Newline)))))
    (is (search "(:READY 0)" output))))

(test ctrl-c-spinning-program
  "A ring-3 program that never yields or reads, started by the listener without :TERMINAL, is
ended by Ctrl-C (RUN-PROGRAM attaches the console's terminal on the listener): sh's tight loop
returns NIL and SIGINT (2), and the listener reads Lisp again."
  (let ((output (shell-session
                 `((:after "done\"))" (3) 3)                                     ; Ctrl-C
                   "(+ 1 2)"
                   "(quit)")
                 :form "(multiple-value-list (run-program \"/bin/sh\" :root \"/djos\" :arguments '(\"-c\" \"while :; do :; done\")))")))
    (check-shell-output output (format nil "(NIL 2)") (format nil "(+ 1 2)~%3"))))

;;; ---- a genesis disk that checks StorVSC under Hyper-V (test-hyperv-genesis.ps1; D53)

(defparameter *hyperv-check-script*
  "(cold-boot)
(load-warm-modules)
(handler-case
    (progn
      (let ((ds (block-devices)))
        (format t \"~&CHECK DEVICES ~D~%\" (length ds))
        (dolist (d ds) (format t \"~&CHECK DEVICE ~A ~D~%\" (block-device/name d) (block-device/sectors d))))
      ;; the scratch disk, 32 MiB: raw writes across request boundaries, a flush, reads
      (let ((d (find 65536 (block-devices) :key #'block-device/sectors)))
        (format t \"~&CHECK SCRATCH ~:[NONE~;FOUND~]~%\" d)
        (when d
          (let ((w (make-array (* 300 512) :element-type '(unsigned-byte 8))))
            (dotimes (k (length w)) (setf (aref w k) (mod (* k 7) 256)))
            (format t \"~&CHECK WROTE ~D~%\" (block-write d 100 w))
            (format t \"~&CHECK FLUSH ~S~%\" (block-flush d))
            (format t \"~&CHECK READ-BACK ~:[BAD~;OK~]~%\" (equalp (block-read d 100 300) w)))))
      (format t \"~&CHECK MOUNTED ~S~%\" (djos-system::mount-disks))
      (format t \"~&CHECK FROM-WINDOWS ~S~%\" (with-open-file (s \"/data/from-windows.txt\") (read-line s)))
      (with-open-file (s \"/data/from-storvsc.txt\" :direction :output :if-exists :supersede)
        (write-line \"written over StorVSC\" s))
      (format t \"~&CHECK READ-FILE ~S~%\" (with-open-file (s \"/data/from-storvsc.txt\") (read-line s)))
      (djos-system::unmount)
      (format t \"~&CHECK DONE~%\"))
  (error (e) (format t \"~&CHECK ERROR ~A~%\" e)))
"
  "The script of the Hyper-V check disk: the block devices (StorVSC), raw I/O on the 32 MiB scratch
disk, then the data volume at /data/ (a file Windows wrote, one DJOS writes).")

(defun build-hyperv-check-disk! (directory)
  "Writes DIRECTORY/djos-hyperv-check.{img,vhdx}, a genesis disk that runs *HYPERV-CHECK-SCRIPT* and
ends the boot (test-hyperv-genesis.ps1)."
  (build-genesis-disk! directory :name "djos-hyperv-check" :selfhost *hyperv-check-script*))

(defun monitor-stream (port)
  "A character stream to QEMU's monitor on 127.0.0.1:PORT; its output is drained in the background."
  (let ((socket (make-instance (find-symbol "INET-SOCKET" "SB-BSD-SOCKETS") :type :stream :protocol :tcp)))
    (dotimes (attempt 40)
      (handler-case (progn (funcall (find-symbol "SOCKET-CONNECT" "SB-BSD-SOCKETS") socket #(127 0 0 1) port)
                           (return))
        (error () (sleep 0.25))))
    (let ((stream (funcall (find-symbol "SOCKET-MAKE-STREAM" "SB-BSD-SOCKETS") socket
                           :input t :output t :buffering :full :external-format :latin-1)))
      (sb-thread:make-thread (lambda () (ignore-errors (do () ((not (read-char stream nil nil))))))
                             :name "QEMU monitor drain")
      stream)))

(in-suite clc-qemu)

(test sls-listener-checkpoint
  "Cold-resume small and large images, refreshing a stale FORMAT between checkpoints.  The first has unboxed double-floats
in the frames it saves (D217).  The large
image outgrows D144's 512 MiB staging limit; the two checkpoints use banks A then B (D168).  The
large one is restored with 1 GiB of RAM below 4 GiB, which cannot hold it, and with 1.5 GiB, which can but
then has no room for the DMA pool and the arena's start: EFI stages it above 4 GiB (D204).  With the anchor's
revision set to V1, EFI ignores the checkpoint and MOUNT-SLS refuses the disk."
  (let* ((directory (merge-pathnames "djos-sls-listener/" (uiop:temporary-directory)))
         (disk (build-genesis-disk! directory :quicklisp t))
         (refresh (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" "tools/refresh-format.lisp")))
         (size (ash 10 30))
         (arenas '())
         (file (merge-pathnames (format nil "arena-~D.vhdx" (random 1000000000 (make-random-state t))) directory))
         (block (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0))
         (descriptor
           (format nil "(let ((r (block-read (djos-system::page-store/device djos-system::*sls*) ~D 1)) ~
                               (g (checkpoint-banks))) ~
                          (format t \"~~&STAGED ~~D~~%\" (djos-system::%word (+ (djos-system::boot-info-address) 56))) ~
                          (format t \"~~&EXPANDED ~~D~~%STORED ~~D~~%CODEC ~~D~~%ACTIVE ~~D~~%BANKS ~~D ~~D ~~D ~~D~~%\" ~
                                  (djos-system::u64 r ~D) ~
                                  (djos-system::u64 r ~D) ~
                                  (djos-system::little-endian-u32 r ~D) (getf g :active) ~
                                  (getf g :bank-bytes) (getf g :bank-a-lba) (getf g :bank-b-lba) ~
                                  (getf g :first-page-lba)))"
                   djos-constants:+sls-resume-sector+ djos-constants:+sls-expanded-length-offset+
                   djos-constants:+sls-packed-length-offset+ djos-constants:+sls-codec-offset+))
         (drive (list "-drive" (format nil "file=~A,if=none,format=vhdx,id=sls" file)
                      "-device" "virtio-blk-pci,drive=sls,disable-legacy=on")))
    (replace block (djos-constants:sls-initial-header size))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
      (write-sequence (djos-disk-image::make-vhdx-from-blocks size (lambda (b) (when (zerop b) block))) out))
    (unwind-protect
         (flet ((revision! (digit)
                  ;; The anchor's second revision byte, through the VHDX's virtual disk.
                  (uiop:run-program (list (uiop:native-namestring (merge-pathnames #+win32 "qemu-io.exe" #-win32 "qemu-io" *qemu*)) "-f" "vhdx" "-c"
                                          (format nil "write -P ~D ~D 1" (char-code digit)
                                                  (+ djos-constants:+sls-sb-hash+ 33))
                                          (uiop:native-namestring file))
                                    :output t :error-output t))
                (session (port lines expected &key restored network (machine "q35") v1 high)
                  (let ((log (listener-session disk
                                               (list* "(boot-timings)"
                                                      (format nil "(format t \"DMA-FREE ~~D~~%\" (- (djos-system::iommu-console ~D) (djos-system::iommu-console ~D)))"
                                                              (djos-constants:console-offset :dma-limit)
                                                              (djos-constants:console-offset :dma-next))
                                                      (format nil "(format t \"ARENA ~~D~~%\" (- (djos-system::%word (+ (djos-system::static-space-base) ~D)) ~D))"
                                                              (djos-constants:static-offset :dynamic-end) djos-constants:+dynamic-space-start+)
                                                      (if restored (cons descriptor lines) lines))
                                               :port (djos-kernel::qemu-port port) :machine machine
                                               :timeout 600 :qemu-arguments
                                               (append drive (when network *qemu-network-arguments*)))))
                    (when v1
                      (is (search "DJOS: mounting SLS: This SLS disk has D144's layout" log)
                          "~A" (subseq log (max 0 (- (length log) 1600)))))
                    (let ((startup (search (if network "DJOS: network: address 10.0.2.15 (DHCP)"
                                               "DJOS: network: no network device") log))
                          (ready (search (if restored "DJOS: checkpoint restored" "DJOS listener:") log)))
                      (is (and startup ready (< startup ready)) "~A" (subseq log (max 0 (- (length log) 1600)))))
                    (is (>= (output-number (format nil "~%DMA-FREE") log) (* 500 1024 1024)))
                    ;; a large checkpoint above 4 GiB takes nothing from the heap (D206)
                    (let ((arena (output-number (format nil "~%ARENA") log)))
                      (format t "~&Arena on ~A: ~D bytes~%" machine arena)
                      (is (integerp arena))
                      (is (eql arena (cdr (or (assoc machine arenas :test #'string=)
                                              (first (push (cons machine arena) arenas)))))))
                    (when restored
                      (is (search (if (eq restored :small) ":FORMAT-UPDATED" ":FORMAT-CURRENT") log))
                      (let ((expanded (output-number (format nil "~%EXPANDED") log))
                            (stored (output-number (format nil "~%STORED") log))
                            (limit djos-constants:+sls-bank-bytes+))
                        (format t "~&Checkpoint: ~D bytes compressed to ~D bytes, staged at ~X~%" expanded stored
                                (output-number (format nil "~%STAGED") log))
                        ;; Below 4 GiB unless HIGH, a large checkpoint (D204).
                        (is (eq high
                                (>= (or (output-number (format nil "~%STAGED") log) 0) (ash 1 32))))
                        (is (eql djos-constants:+sls-lz-codec+ (output-number (format nil "~%CODEC") log)))
                        (is (eql (if (eq restored :small) 0 1) (output-number (format nil "~%ACTIVE") log)))
                        (is (search (format nil "BANKS ~D ~D ~D ~D" #x100000000 (* 320 2048)
                                            (+ (* 320 2048) 8388608) (/ (+ 32768 (* 8960 1024 1024)) 512))
                                    log))
                        ;; Small fits D144's 192 MiB bank; large passes its 512 MiB EFI limit.
                        (is (and expanded (if (eq restored :small)
                                              (<= expanded (* 192 1024 1024))
                                              (> expanded (* 512 1024 1024)))))
                        (is (and stored expanded (< 0 stored expanded) (<= stored limit)))))
                    (is (search "DJOS: boot timings" log))
                    (is (< 0 (or (first-prompt-seconds log) 0) 600) "once a boot, also after a restore")
                    (is (search (if restored "RESTORE-STACK " "VOLUME-MODULES ") log))
                    (is (not (search (if restored "VOLUME-MODULES " "RESTORE-STACK ") log)))
                    (is (not (search "Unhandled " log)) "~A" (subseq log (max 0 (- (length log) 1000))))
                    (let ((marker (search "DJOS: checkpoint restored" log)))
                      (is (if restored (and marker (< marker (or (search expected log) 0))) (null marker))))
                    (is (search expected log) "~A" (subseq log (max 0 (- (length log) 1600)))))))
           ;; Model the pre-fix ~V,V,'0R output in the saved runtime only.
           (session 45961 '("(defun djos-system::format-radix (s d) (declare (ignore d)) (write-string (make-string 8211 :initial-element #\\0) s) (write-char #\\4 s))"
                            "(defun hold (d) (declare (double-float d)) (let ((x 73) (*print-base* 16) (s (* d 0.5d0)) (r (* d 0.1d0))) (let ((state (if (checkpoint!) :resumed :saved))) (setq s (+ s s) r (- r)) (format t \"~A ~D ~D ~D\" state (+ x *print-base*) s r))))"
                            "(hold 1d0)"
                            "(quit)") "SAVED 89 1.0d0 -0.1d0" :network t)
           ;; Repeat real COFF data: unlike a constant fill, it exercises long
           ;; backward references interleaved with literal runs.
           (session 45963 `(,refresh
                            "(defvar *large* (make-array (* 640 1024 1024) :element-type '(unsigned-byte 8)))"
                            "(let ((p 0)) (dolist (u (djos-system::image-units)) (replace *large* (djos-system::%memory-bytes (third u) (fourth u)) :start1 p) (incf p (fourth u))) (let next ((n p)) (when (< n (length *large*)) (replace *large* *large* :start1 n :end2 n) (next (* 2 n)))))"
                            "(setf (aref *large* 17) 73 (aref *large* (1- (length *large*))) 91)"
                            "(let ((x (list 101)) (crc (djos-system::crc32 *large* 0 (length *large*)))) (when (checkpoint!) (format t \"latest ~D ~D ~D ~A\" (car x) (aref *large* 17) (aref *large* (1- (length *large*))) (= crc (djos-system::crc32 *large* 0 (length *large*))))))"
                            "(quit)") "RESUMED 89 1.0d0 -0.1d0" :restored :small :network t)
           (session 45965 `(,refresh "(quit)") "latest 101 73 91 T" :restored :large
                    :machine "q35,max-ram-below-4g=1G" :high t)
           (revision! #\1)
           (session 45969 '("(quit)") "DJOS listener:" :v1 t)
           (revision! #\2)
           (session 45971 `(,refresh "(discard-checkpoint!)" "(quit)") "latest 101 73 91 T" :restored :large
                    :machine "q35,max-ram-below-4g=1536M" :high t)
           (session 45967 '("(quit)") "DJOS listener:" :machine "q35,max-ram-below-4g=1536M"))
      #+win32 (sleep 0.4) ; Windows can hold the VHDX briefly after QEMU exits.
      (delete-file file))))

(defun peer-listener (port)
  "A host TCP socket listening on 127.0.0.1:PORT, whose backlog completes a guest's connections to 10.0.2.2."
  (require :sb-bsd-sockets)
  (let ((socket (make-instance (find-symbol "INET-SOCKET" "SB-BSD-SOCKETS") :type :stream :protocol :tcp)))
    (uiop:symbol-call "SB-BSD-SOCKETS" "SOCKET-BIND" socket (vector 127 0 0 1) port)
    (uiop:symbol-call "SB-BSD-SOCKETS" "SOCKET-LISTEN" socket 5)
    socket))

(test checkpoint-locks
  "Mutexes and TCP connections across a checkpoint (D205).  A thread holds the network's lock and another mutex when
the listener is saved; after the restore, where a new thread has its id, both can be taken, the old connection
fails at once and closes, and a new one opens."
  (require :sb-bsd-sockets)
  (let* ((directory (merge-pathnames "djos-sls-locks/" (uiop:temporary-directory)))
         (disk (build-genesis-disk! directory))
         (size (ash 10 30))
         (file (merge-pathnames "arena.vhdx" directory))
         (block (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0))
         (peer-port (djos-kernel::qemu-port 45975))
         (peer (peer-listener peer-port)))
    (replace block (djos-constants:sls-initial-header size))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence (djos-disk-image::make-vhdx-from-blocks size (lambda (b) (when (zerop b) block))) out))
    (unwind-protect
         (flet ((session (port lines)
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 100
                                    :qemu-arguments
                                    (append (list "-drive" (format nil "file=~A,if=none,format=vhdx,id=sls" file)
                                                  "-device" "virtio-blk-pci,drive=sls,disable-legacy=on")
                                            *qemu-network-arguments*))))
           (let ((log (session 45977
                               `("(in-package \"DJOS-SYSTEM\")"
                                 ,(format nil "(progn (defvar *old* (tcp-connect \"10.0.2.2\" ~D)) (defvar *held* (make-mutex)))" peer-port)
                                 "(defvar *holder* (make-thread (lambda () (call-with-net *interface* (lambda () (call-with-mutex *held* (lambda () (sleep 1000))))))))"
                                 "(sleep 1)"
                                 "(format t \"~&HELD ~A~%~A~%\" (eq (mutex/owner (network-interface/lock *interface*)) *holder*) (if (checkpoint!) :resumed :saved))"
                                 "(cl-user::quit)"))))
             (is (search (format nil "HELD T~%SAVED") log) "~A" (subseq log (max 0 (- (length log) 1600)))))
           (let ((log (session 45979
                               `("(defvar *others* (let next ((n 12) (threads '())) (if (= n 0) threads (next (1- n) (cons (make-thread (lambda () (sleep 1000))) threads)))))"
                                 "(format t \"~&SAME ID ~A~%\" (and (find (thread/id *holder*) *others* :key #'thread/id) t))"
                                 "(format t \"~&HOLDER ~A~%\" (thread-alive? *holder*))"
                                 "(format t \"~&MUTEX ~A~%\" (grab-mutex *held* :deadline (+ (get-internal-real-time) 3000)))"
                                 "(format t \"~&READ ~A~%\" (nth-value 1 (ignore-errors (tcp-read *old* (make-array 1 :element-type '(unsigned-byte 8)) :timeout 3))))"
                                 "(format t \"~&CLOSE ~A~%\" (tcp-close *old*))"
                                 ,(format nil "(format t \"~~&NEW ~~A~~%\" (tcp-connection-state (tcp-connect \"10.0.2.2\" ~D)))" peer-port)
                                 "(cl-user::quit)"))))
             (dolist (line '("RESUMED" "SAME ID T" "HOLDER NIL" "MUTEX T" "is lost." "CLOSE T" "NEW ESTABLISHED"))
               (is (search (format nil "~A~%" line) log) "missing ~S in:~%~A" line (subseq log (max 0 (- (length log) 1800)))))))
      (uiop:symbol-call "SB-BSD-SOCKETS" "SOCKET-CLOSE" peer)
      #+win32 (sleep 0.4)               ; Windows can hold the VHDX briefly after QEMU exits
      (ignore-errors (delete-file file)))))

(test checkpoint-full-heap
  "A checkpoint of a heap between generation 3's trigger (2.5U a half) and the exhaustion limit (3U) is restored
with the same memory, and collects and allocates afterwards; one over the limit is refused by the save, and
leaves the previous one in place (D207)."
  (let* ((directory (merge-pathnames "djos-sls-full/" (uiop:temporary-directory)))
         (disk (build-genesis-disk! directory))
         (size (ash 10 30))
         (file (merge-pathnames "arena.vhdx" directory))
         (block (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0))
         (state (djos-constants:static-address :gc-state)))
    (replace block (djos-constants:sls-initial-header size))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence (djos-disk-image::make-vhdx-from-blocks size (lambda (b) (when (zerop b) block))) out))
    (unwind-protect
         (flet ((session (port lines)
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 60 :memory 6144
                                    :qemu-arguments
                                    (list "-drive" (format nil "file=~A,if=none,format=vhdx,id=sls" file)
                                          "-device" "virtio-blk-pci,drive=sls,disable-legacy=on")))
                (check (log &rest lines)
                  (dolist (line lines)
                    (is (search (format nil "~A~%" line) log)
                        "missing ~S in:~%~A" line (subseq log (max 0 (- (length log) 1800)))))))
           (check (session 45981
                           `("(in-package \"DJOS-SYSTEM\")"
                             ,(format nil "(defvar *unit* (%memory-word ~D))" (+ state djos-constants:+gc-unit+))
                             ;; quarters of U in generation 3's vector half after a full collection
                             ,(format nil "(defun quarters () (%gc 3) (let ((e ~D)) (floor (* 4 (- (%memory-word (+ e 24)) (%memory-word e) (ash (%memory-word (+ e 8)) -1))) *unit*)))"
                                      (+ state 128 (* 3 64)))
                             "(defun fill-quarters (n) (make-array (* n (floor *unit* 4)) :element-type '(unsigned-byte 8) :initial-element 73))"
                             "(defvar *fill* (fill-quarters (- 11 (quarters))))"
                             "(format t \"~&QUARTERS ~D~%~A~%\" (quarters) (if (checkpoint!) :resumed :saved))"
                             "(cl-user::quit)"))
                  "QUARTERS 11" "SAVED")
           (check (session 45983
                           '("(format t \"~&INTACT ~A ~D~%\" (every (lambda (x) (= x 73)) (subseq *fill* (- (length *fill*) 100000))) (quarters))"
                             "(dotimes (i 200) (make-array (floor *unit* 8) :element-type '(unsigned-byte 8)))"
                             "(format t \"~&CHURNED ~D ~A~%\" (quarters) (gc-verify))"
                             "(defvar *more* (fill-quarters 2))"
                             "(format t \"~&~A~%\" (handler-case (progn (%gc 3) (list :quiet)) (storage-condition () :exhausted)))"
                             "(format t \"~&~A~%\" (handler-case (checkpoint!) (error (c) (subseq (princ-to-string c) 0 38))))"
                             "(cl-user::quit)"))
                  "RESUMED" "INTACT T 11" "CHURNED 11 0" "EXHAUSTED" "The heap is too full for a checkpoint:")
           (check (session 45985 '("(format t \"~&STILL ~D~%\" (quarters))" "(cl-user::quit)")) "RESUMED" "STILL 11"))
      #+win32 (sleep 0.4)               ; Windows can hold the VHDX briefly after QEMU exits
      (ignore-errors (delete-file file)))))

(test sb-thread
  "Compile client code against the public package, then exercise it on two CPUs."
  (let* ((source (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" "clc-tests/sb-thread.lisp")))
         (image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))
                                     :extra-files (list (cons "/src/threads.lisp" source))))
         (output (listener-session
                  image '("(sb-thread:main-thread-p)"
                          "(load (compile-file \"/boot-volume/src/threads.lisp\" :output-file \"/tmp/threads.fasl\"))"
                          "(quit)")
                  :qemu-arguments '("-smp" "2") :timeout 120)))
    (is (search (format nil "(sb-thread:main-thread-p)~%T") output))
    (is (search "SB-THREAD OK" output) "~A" (subseq output (max 0 (- (length output) 1800))))))

(defun edited-line (&rest keys)
  "Serial test input: literal strings, control bytes and VT100 navigation keys."
  (with-output-to-string (out)
    (dolist (key keys)
      (etypecase key
        (string (write-string key out))
        (integer (write-char (code-char key) out))
        (keyword (write-char #\Escape out)
                 (write-string (ecase key (:up "[A") (:down "[B") (:right "[C") (:left "[D")
                                      (:home "[H") (:end "[F") (:delete "[3~"))
                               out))))))

(test early-zlib
  "Boot only as far as zlib, without NT, the compiler, Quicklisp, a listener or a Linux disk."
  (multiple-value-bind (genesis modules) (split-runtime)
    (let* ((end (1+ (position "zlib" modules :key #'car :test #'string=)))
           (*split-runtime* (list* *trace-load* genesis (subseq modules 0 end)))
           (binaries (zlib-initrd-files))
           (output (boot-split
                    `((djos-system::install-initrd-binaries ',(mapcar #'car binaries))
                      (let* ((bytes (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 65))
                             (packed (djos-system::compress bytes)))
                        (djos-system::close-foreign-library 'djos-system::libz)
                        (format t "~&EARLY-ZLIB ~S ~S ~S~%"
                                (< (length packed) (length bytes))
                                (equalp bytes (djos-system::decompress packed (length bytes)))
                                (null djos-system::*foreign-library*))
                        (djos-system::close-foreign-library 'djos-system::libz)))
                    :extra-files binaries :memory 1024)))
      (is (search "EARLY-ZLIB T T T" output) "~A" (subseq output (max 0 (- (length output) 900)))))))

(defparameter *disassembler-hashes*
  '(let ((bytes (make-array 65536 :element-type '(unsigned-byte 8))) (state 12345)
         (*package* (find-package "LAP")) (*print-case* :downcase) (*print-pretty* nil) (*print-base* 10))
    (dotimes (i 65536)
      (setq state (mod (+ (* state 1103515245) 12345) 2147483648))
      (setf (aref bytes i)
            ;; now and then an escape or prefix byte, to reach every opcode map
            (if (zerop (mod i 11)) (aref #(#x62 #xC4 #xC5 #x0F #x66 #xF3 #xF2 #x48) (mod (floor state 65536) 8))
                (mod (floor state 65536) 256))))
    (let ((hashes '()))
      (dotimes (k 16 (nreverse hashes))
        (let ((hash 0))
          (dolist (item (lap:disassemble bytes (* k 4096) (* (1+ k) 4096)))
            (map nil (lambda (c) (setq hash (mod (+ (* hash 31) (char-code c)) 1073741789))) (prin1-to-string item)))
          (push hash hashes)))))
  "A form for host and target: hashes of what LAP makes of 64 KiB of pseudorandom bytes.")

(test disassembler
  "D184: LAP's disassembler decodes on the target as on the host.  DISASSEMBLE prints compiled,
interpreted, generic and macro functions, names what their operands refer to, and leaves an
interpreted function interpreted; the debugger's :DIS marks the call of the selected frame."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))
                                     :extra-files (list (cons "/src/hashes.lisp"
                                                              (with-standard-io-syntax
                                                                (let ((*package* (find-package "DJOS-CLC-TEST")))
                                                                  (prin1-to-string *disassembler-hashes*)))))))
         (output (listener-session
                  image
                  '("(with-open-file (s \"/tmp/d.lisp\" :direction :output) (write-string \"(defun f1 (x) (car x)) (defun f2 (x) (let ((delta (+ x 2))) (list 'marker \\\"a string\\\" delta (f1 x)))) (defun f3 (seed) (lambda (step) (list seed step)))\" s))"
                    "(fasload (compile-file \"/tmp/d.lisp\" :output-file \"/tmp/d.fasl\"))"
                    "(list :f2 (disassemble 'f2))"
                    "(list :lambda (disassemble '(lambda (y) (declare (ignorable y)) (list 'in-lambda y))))"
                    "(defun typed (z) \"Doc.\" (if z (return-from typed 'early) 'late))"
                    "(list :typed (disassemble 'typed) (typed 1))"
                    "(list :inner (disassemble (let ((q 1)) (lambda () q))))"
                    "(list :generic (disassemble 'print-object))"
                    "(list :macro (disassemble 'when))"
                    "(list :closure (disassemble (f3 1)))"
                    "(handler-case (disassemble 'no-such-function) (undefined-function () :undefined))"
                    (:raw "(f2 5)")
                    ":b 5"
                    ":dis"
                    ":frame 1"
                    ":dis 4"
                    ":dis :all"
                    ":dis x"
                    ":a"
                    "(with-open-file (s \"/boot-volume/src/hashes.lisp\") (list :hashes (eval (read s))))"
                    "(quit)")
                  :timeout 300)))
    (flet ((part (from to)
             "The transcript from the echo of FROM to the next TO."
             (let* ((start (or (search from output) (length output)))
                    (end (or (search to output :start2 start) (length output))))
               (subseq output start end))))
      (macrolet ((has (part &rest strings)
                   `(let ((part ,part))
                      (dolist (s (list ,@strings)) (is (search s part) "missing ~S in:~%~A" s part)))))
        (is (notany (lambda (line) (and (search "(lea :rsp" line) (search " ; " line)))
                    (uiop:split-string output :separator '(#\Newline)))
            "a stack reset is labelled as a variable")
        (has (part "(disassemble 'f2)" "(:F2 NIL)")
             "; F2:"
             "0  (push :rbp)" "(ret)" "; MARKER" "\"a string\"" "; DELTA" "; F1" "thread's stack-limit" "clc-stack-exhausted"
             "generic-alloc-trap" "; fixnum 2")
        (has (part "(list :lambda" "(:LAMBDA NIL)") "is interpreted; compiled, it is:" "; IN-LAMBDA" "(ret)")
        (has (part "(list :typed" "(:TYPED NIL EARLY)") "; TYPED is interpreted" "; EARLY" "; LATE" "(ret)")
        (has (part "(list :inner" "(:INNER NIL)") "has no machine code of its own")
        (has (part "(list :generic" "(:GENERIC NIL)") "The discriminating function of PRINT-OBJECT:" "(ret)")
        (has (part "(list :macro" "(:MACRO NIL)") "(ret)")
        (has (part "(list :closure" "(:CLOSURE NIL)") "(ret)")
        (has output "(:TYPED NIL EARLY)" ":UNDEFINED" "Usage: :dis"
             (format nil "(:HASHES (~{~D~^ ~}))" (eval *disassembler-hashes*)))
        (let ((window (part "debug[1]> :dis 4" "debug[1]> :dis :all")) (all (part "debug[1]> :dis :all" "debug[1]> :dis x")))
          (has window "; =>" "(call (@ (+ :rax 5)))" "...")
          (is (not (search "(push :rbp)" window)))
          (has all "; =>" "(push :rbp)" "(ret)" "; MARKER"))))
))

(defparameter *stepper-source*
  "(defun step-callee (x) (declare (optimize (debug 3))) (* x 2))
(defun step-plain (x) (list x x))
(defun step-main (a b)
  (declare (optimize (debug 3)))
  (let ((sum (+ a b)))
    (when (> sum 3) (print (step-callee sum)))
    (list 'done sum \"lit\" (step-plain a))))
(defun step-spin (n acc) (declare (optimize (debug 3))) (if (= n 0) acc (step-spin (- n 1) (cons n acc))))
(defun step-thrower (x) (declare (optimize (debug 3))) (throw 'out (+ x 1)))
(defun step-catcher (x) (declare (optimize (debug 3))) (let ((v (catch 'out (step-thrower x) 7))) (list v x)))
(defvar *step-cleanup* nil)
(defun step-protected (x)
  (declare (optimize (debug 3)))
  (unwind-protect (step-catcher x) (setq *step-cleanup* x)))
(defun step-collecting (n)
  (declare (optimize (debug 3)))
  (let ((l (make-list n :initial-element 1.5)))
    (djos-system::%gc 0)
    (length (mapcar (lambda (x) (cons x x)) l))))
(defun step-values (x) (declare (optimize (debug 3))) (multiple-value-list (floor (* x 1.5) 2)))
(defun step-nested (x) (declare (optimize (debug 3))) (list (step (step-callee x)) x))
(defgeneric step-area (x))
(defmethod step-area ((x integer)) (declare (optimize (debug 3))) (+ x 100))
(defun step-script (commands f &rest args)
  (let ((*standard-input* (make-string-input-stream (format nil \"~{~S~%~}\" commands))))
    (apply #'step-function f args)))
(defun step-quietly (n command f &rest args)
  (let ((result nil))
    (list (let ((text (with-output-to-string (*standard-output*)
                        (setq result (apply #'step-script (make-list n :initial-element command) f args)))))
            (and (search \"step> \" text) t))
          result)))
"
  "Functions the test STEPPER steps, compiled on the target.")

(test stepper
  "D196: STEP stops at the expressions of compiled, interpreted and generic functions and shows values,
instructions and registers; stepped code computes what it does otherwise, through tail calls, non-local
exits, collections, nested uses and in other threads; and stepping ends with the call."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))
                                     :extra-files (list (cons "/src/steps.lisp" *stepper-source*))))
         (output (listener-session
                  image
                  '("(fasload (compile-file \"/boot-volume/src/steps.lisp\" :output-file \"/tmp/steps.fasl\"))"
                    "(step (step-main 1 5))"
                    ":s" ":v" ":b" ":s" ":n" ":s" ":s" ":s" ":n" "(* 6 7)" ":dis" ":nonsense" ":o"
                    "(list :spin (step-script '(:s :s :s) 'step-spin 2 nil))"
                    "(list :over (step-script '(:n :n :n :n :n) 'step-catcher 4))"
                    "(list :plain (step-script '(:i :i :j) 'step-plain 4))"
                    "(list :area (step-script '(:s) 'step-area 4))"
                    "(defun typed-step (x) (if (> x 1) (list (step-callee x) x) 'small))"
                    "(list :typed (step-script '(:s :s :s :s) 'typed-step 3))"
                    "(list :quiet (step-quietly 2000 :s 'step-spin 100 nil))"
                    "(list :quiet (step-quietly 3000 :i 'step-values 7) (step-quietly 3000 :j 'step-collecting 3000))"
                    "(list :quiet (step-quietly 900 :i 'step-protected 3) *step-cleanup* (step-quietly 900 :j 'step-nested 3))"
                    "(list :quiet (dotimes (k 100) (step-quietly k :i 'step-protected k)) (step-quietly 9 :o 'step-main 4 5))"
                    "(list :thread (join-thread (make-thread (lambda () (step-quietly 3000 :i 'step-values 9)))))"
                    "(defun heap-errors () (djos-system::gc-verify))"
                    "(list :heap (heap-errors))"
                    "(step (step-main 3 4))" ":a"
                    "(list :after (step-main 1 1))"
                    "(quit)")
                  :timeout 300)))
    (flet ((has (&rest strings)
             "Check that the transcript holds STRINGS in this order."
             (let ((start 0))
               (dolist (s strings)
                 (let ((at (search s output :start2 start)))
                   (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 3000))))
                   (when at (setq start (+ at (length s)))))))))
      (has "(step-main 1 5)" "STEP-MAIN +" ": (+ a b)" "; A" "RAX 000000000000000A 5" "RIP 0000" "R13 0000" " thread"
           "Arguments: A=1 B=5" ">  0: (step-main 1 5)"
           "(+ a b) => 6" ": (let ((sum (+ a b)))" "RAX 000000000000000C 6" ": (> sum 3)" "; SUM"
           "(> sum 3) => T" "RAX 000000000F00004F T" ": (step-callee sum)"
           "(step-callee sum) => 12" (format nil "~%42~%") "(push :rbp)" "(ret)" "Unknown command :NONSENSE"
           "12" "(DONE 6 \"lit\" (1 1))")
      (has "(list :spin" "STEP-SPIN +" ": (= n 0)" "(= n 0) => NIL" "(:SPIN (1 2))")
      (has "(list :over" ": (step-thrower x)" "(catch (quote out) (step-thrower x) 7) => 5" "(:OVER (5 4))")
      (has "(list :plain" "does not record its source" "STEP-PLAIN +0" "(push :rbp)" "STEP-PLAIN +1" "(mov :rbp :rsp)"
           "STEP-PLAIN +4" "(:PLAIN (4 4))")
      (has "(list :area" "(METHOD STEP-AREA) +" ": (+ x 100)" "(:AREA 104)")
      (has "(list :typed" "TYPED-STEP +" ": (> x 1)" "STEP-CALLEE +" ": (* x 2)" "(step-callee x) => 6" "(:TYPED (6 3))")
      (has (format nil "(:QUIET (T (~{~D~^ ~})))" (integer-range 1 101))
           "(:QUIET (T (5 0.5)) (T 3000))" "(:QUIET (T (4 3)) 3 (T (6 3)))" "(:QUIET NIL (T (DONE 9 \"lit\" (4 4))))"
           "(:THREAD (T (6 1.5)))" "(:HEAP 0)" ": (step-main 3 4)" ";; back in the listener" "(:AFTER (DONE 2 \"lit\" (1 1)))"))))

(defparameter *unboxed-source*
  "(defun ub-stop (x n)
  (declare (double-float x))
  (let ((sum 0d0)) (dotimes (i n) (setq sum (+ sum x))) (break \"unboxed\") (setq sum (* sum 2d0)) (list sum (- sum))))
(defun ub-loop (n)
  (labels ((ub-next (i total) (if (= i n) (progn (break \"in the loop\") total) (ub-next (+ i 1) (+ total 0.25d0))))) (* 2d0 (ub-next 0 1d0))))
(defun ub-step (x) (declare (double-float x) (optimize (debug 3))) (let ((y (* x 0.5d0))) (setq y (+ y 1d0)) (setq y (* y y)) y))
"
  "Functions with unboxed double-floats for the test UNBOXED-DEBUGGING.")

(test unboxed-debugging
  "The debugger and the stepper show unboxed double-floats (D217) as numbers: variables, arguments of local functions and
the values of expressions."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-unboxed/" (uiop:temporary-directory))
                                     :extra-files (list (cons "/src/unboxed.lisp" *unboxed-source*))))
         (output (listener-session
                  image
                  '("(fasload (compile-file \"/boot-volume/src/unboxed.lisp\" :output-file \"/tmp/unboxed.fasl\"))"
                    "(ub-stop 1.5d0 3)" ":v" ":eval (* sum 10)" ":c"
                    "(ub-loop 4)" ":b" ":v" ":c"
                    "(step (ub-step 3d0))" ":s" ":s" ":s" ":s" ":s" ":s" ":s" ":s" ":s" ":s" ":s"
                    "(list :alive 1)" "(quit)")
                  :memory 2048 :timeout 150))
         (start 0))
    (dolist (s '("SUM = 4.5d0" "X   = 1.5d0" ":eval (* sum 10)" "45.0d0" "(9.0d0 -9.0d0)"
                 "4 2.0d0" "TOTAL = 2.0d0" "4.0d0" "(* x 0.5d0) => 1.5d0" "(+ y 1.0d0) => 2.5d0" "(* y y) => 6.25d0" "(:ALIVE 1)"))
      (let ((at (search s output :start2 start)))
        (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 2500))))
        (when at (setq start (+ at (length s))))))))

(defparameter *debugger-step-source*
  "(defun dbg-inner (x) (declare (optimize (debug 3))) (let ((y (+ x 1))) (break \"here\") (list y (* y 2))))
(defun dbg-outer (x) (declare (optimize (debug 3))) (list :outer (dbg-inner x) (+ x 7)))
(defun dbg-car (x) (declare (optimize (debug 3))) (list (car x) :done))
(defun dbg-plain (x) (list (car x) :done))
(defun dbg-ask (x)
  (declare (optimize (debug 3)))
  (let ((v (restart-case (error \"no ~A\" x) (use-value (v) :interactive (lambda () (list 99)) v))))
    (list v x)))
(defvar *spin* t)
(defun dbg-spin (n) (declare (optimize (debug 3))) (do ((i 0 (1+ i))) ((not *spin*) (list :spun n))))
(defun dbg-double (x) (declare (optimize (debug 3))) (* x 2))
"
  "Functions the test STEPPER-FROM-DEBUGGER stops in, compiled on the target.")

(test stepper-from-debugger
  "The debugger's :STEP (D196) goes on under the stepper from BREAK, a restart and Ctrl-C, also inside a
form being stepped; :STEP :RESTART calls the function again, or evaluates an interpreted form again; STEP
works at the debugger's prompt; and afterwards nothing is stepped or masked."
  (let ((output (listener-session
                 (build-genesis-disk! (merge-pathnames "djos-step-debugger/" (uiop:temporary-directory))
                                      :extra-files (list (cons "/src/steps.lisp" *debugger-step-source*)))
                 `("(fasload (compile-file \"/boot-volume/src/steps.lisp\" :output-file \"/tmp/steps.fasl\"))"
                   "(list :break (dbg-outer 1))" ":step" ":s" ":s" ":s" ":c"
                   "(list :again (dbg-outer 2))" ":frame 1" ":step :restart" ":n" ":n" "0" ":c"
                   "(list :ask (dbg-ask 3))" ":step" ":step 0" ":c"
                   "(dbg-car 5)" ":step :restart" ":v" ":a"
                   "(dbg-plain 5)" ":step :restart" ":i" "(list :nested (step (dbg-double 21)))" ":s" ":c" ":a"
                   "(defun typed (x) (list (dbg-double x) (car x)))"
                   "(list :typed (typed 5))" ":step 0" ":step :restart" ":s" ":s" ":s" ":c" ":a" ":a"
                   "(list :inside (step (dbg-outer 3)))" ":n" ":step" ":s" ":c"
                   "(progn (print :spinning) (dbg-spin 4))"
                   (:after ,(format nil "~%:SPINNING") (3))
                   ":b" ":v" ":step" ":s" "(setq *spin* nil)" ":c"
                   "(list :end (dbg-double 4) (djos-system::%interrupt-mask))"
                   "(quit)")
                 :memory 2048 :timeout 150))
        (start 0))
    (dolist (s (list "(list :break" "debug[1]> :step" "DBG-INNER +" ": (list y (* y 2))" "(* y 2) => 4" "(dbg-inner x) => (2 4)"
                     "DBG-OUTER +" "(:BREAK (:OUTER (2 4) 8))"
                     "(list :again" ":step :restart" "DBG-OUTER +" ": (list :outer" "Debugger level 1 --" "(dbg-inner x) => (3 6)"
                     "(:AGAIN (:OUTER (3 6) 9))"
                     "(list :ask" "no CONTINUE restart to step from" ":step 0" " => 99" "DBG-ASK +" "(:ASK (99 3))"
                     "(dbg-car 5)" ":step :restart" "DBG-CAR +" ": (car x)" "Arguments: X=5" ";; back in the listener"
                     "(dbg-plain 5)" "DBG-PLAIN does not record its source" "DBG-PLAIN +0" "DBG-PLAIN +1"
                     "DBG-DOUBLE +" ": (* x 2)" "(:NESTED 42)" ";; back in the listener"
                     "(list :typed" "Interpreted code cannot be stepped" "Evaluating (LIST :TYPED (TYPED 5)) again"
                     "TYPED +" ": (dbg-double x)" "DBG-DOUBLE +" "Debugger level 2 --"
                     "(list :inside" "Debugger level 1 --" ":step" "DBG-INNER +" "(:INSIDE (:OUTER (4 8) 10))"
                     "Keyboard interrupt" "(dbg-spin 4)" "      I = " ":step" "DBG-SPIN +" "RAX " "(:SPUN 4)"
                     "(:END 8 0)"))
      (let ((at (search s output :start2 start)))
        (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 2500))))
        (when at (setq start (+ at (length s))))))))

(defun first-prompt-seconds (log)
  "The seconds that LOG, a boot's transcript, says it took from boot to the first prompt; NIL unless LOG says so once,
on a line of its own with a prompt on the next."
  (let* ((text " s from boot to the first prompt") (at (search text log)) (after (and at (+ at (length text))))
         (line (and at (1+ (or (position #\Newline log :end at :from-end t) -1)))) (prompt (format nil "~%CL-USER> ")))
    (when (and at (not (search text log :start2 after)) (eql (search "DJOS: " log :start2 line) line)
               (eql (search prompt log :start2 after) after))
      (let ((number (subseq log (+ line 6) at)))
        (and (every (lambda (c) (or (digit-char-p c) (char= c #\.))) number)
             (let ((*read-default-float-format* 'double-float)) (read-from-string number)))))))

(defparameter *debugger-command-source*
  "(defun dc-car (x) (car x))
(defun dc-outer (x) (declare (optimize (debug 3))) (let ((y (* x 2))) (list :sum (+ y (dc-car x)))))
(defun dc-ask () (cerror \"Go on.\" \"first~%second ~S\" 3) :went-on)
(defun dc-aref (v) (list (aref v 9)))
"
  "Functions the test DEBUGGER-COMMANDS stops in, compiled on the target.")

(test debugger-commands
  "Every command of the debugger, by its names and by prefix, and its misuse (D208): the program's own call is
selected, the system's frames are hidden, each command acts on the selected frame, and nothing typed at the
prompt can leave the listener by accident."
  (let ((image (build-genesis-disk! (merge-pathnames "djos-debug-commands/" (uiop:temporary-directory))
                                    :extra-files (list (cons "/src/commands.lisp" *debugger-command-source*)))))
    (labels ((check (output strings)
               (let ((start 0))
                 (dolist (s strings)
                   (let ((at (search s output :start2 start)))
                     (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 1500))))
                     (when at (setq start (+ at (length s))))))))
             (line (control &rest arguments) (format nil "~?" control arguments))
             (typed (command &rest lines) (line "debug[1]> ~A~%~{~A~^~%~}" command lines)))
      (let ((output (listener-session
                     image
                     `("(fasload (compile-file \"/boot-volume/src/commands.lisp\" :output-file \"/tmp/commands.fasl\"))"
                       "(list (dc-outer 5))" ":b" ":backtrace 1" ":bt 1" ":back :all" ":b 0" ":v" ":down" ":up" ":variables"
                       ":eval (list y x)" ":eval (setq x 1)" ":eval" ":u" ":d" ":f" ":frame 0" ":frame 77" ":frame x" ":f 1 2"
                       ":dis 1" ":disassemble x" ":environment" ":q" ":env :i" ":env 1" ":c" ":re" ":zork" ":help :retry" ":help x" ":?"
                       "(list 1 2) (list 3 4)" "(list * **)" ":q"
                       ;; naming the frames must not add symbols: each time it did, until the heap was full
                       ,(line "(flet ((present () (let ((n 0)) (do-symbols (s ~S n) (setq n (+ n 1)))))) ~
                                 (let ((before (present))) (djos-system::code-names) (list :interned (- (present) before))))"
                              "DJOS-SYSTEM")
                       "(quit)")
                     :memory 2048 :timeout 150)))
        (check output
               (list "---- Debugger level 1 ---- TYPE-ERROR ---" "The value 5 is not of type LIST." "In (dc-car 5)" "0: [ABORT] Return to the listener."
                     (typed ":b" "" "Backtrace, innermost call first (> is the selected frame):" ">  0: (dc-car 5)" "   1: (dc-outer 5)")
                     "(list (dc-outer 5))   [the form you typed]" "of the system's not shown"
                     "debug[1]> :backtrace 1" "2 more" "debug[1]> :bt 1" ">  0: (dc-car 5)" "2 more" "debug[1]> :back :all" "(listener)" (typed ":b 0" "Usage: :backtrace [n | :all]")
                     (typed ":v" "      X = 5") (typed ":down" "This is the innermost frame.")
                     (typed ":up" ">  1: (dc-outer 5)" "      at (dc-car x)" "      Y = 10" "      X = 5") (typed ":variables" "      Y = 10")
                     (typed ":eval (list y x)" "(10 5)") "X was not changed" (typed ":eval" "Usage: :eval form")
                     (typed ":u" ">") "[the form you typed]" "No variables." (typed ":d" ">  1: ") (typed ":f" ">  1: ") (typed ":frame 0" ">  0: ")
                     (typed ":frame 77" "There is no frame 77; :b shows them.") (typed ":frame x" "Usage: :frame [n]") (typed ":f 1 2" "Usage: :frame [n]")
                     (typed ":dis 1" "; In DC-CAR:") "; =>" (typed ":disassemble x" "Usage: :dis [n | :all]")
                     "debug[1]> :environment" "the variables of a call of DC-CAR" (typed ":env :i" "There is no interpreted code")
                     (typed ":env 1" "Usage: :env [:i]") (typed ":c" "This error has no CONTINUE restart.")
                     (typed ":re" ":re could be :return, :restart.") (typed ":zork" "There is no command :zork; :help lists them.")
                     (typed ":help :retry" "  :restart :retry ") (typed ":help x" "There is no command X.") (typed ":?" "" "Go on")
                     (typed "(list 1 2) (list 3 4)" "(1 2)" "(3 4)") (typed "(list * **)" "((3 4) (1 2))")
                     "(:INTERNED 0)")))
      (let ((output (listener-session
                     image
                     '("(fasload (compile-file \"/boot-volume/src/commands.lisp\" :output-file \"/tmp/commands.fasl\"))"
                       "(list (dc-outer 5))" "(values)" ")" "no-such-package:x" "99"
                       "(car 6)" "(dc-ask)" ":error" ":a" ":c" ":abort" ":e" ":quit"
                       "(list (dc-outer 6))" ":up" ":return" ":return 1 2" ":r (values :a :b)"
                       "(list (dc-outer 7))" ":up" ":up" ":return (values 8 9)"
                       "(list (dc-outer 8))" ":restart" ":up" ":up" ":retry" ":a"
                       "(dc-ask)" ":continue"
                       "(list (dc-aref (vector 1)))" ":b :all" ":frame 0" ":a"
                       "(car 1)" "(list (dc-outer 9))" ":up" ":up" ":s :restart" ":a" ":a" ":step 9" ":step x" ":q"
                       "(list :alive (+ 40 2))" "(quit)")
                     :memory 2048 :timeout 150)))
        (check output
               (list (typed "(values)" ";; No values") (typed ")" "That cannot be read: ") (typed "no-such-package:x" "That cannot be read: ")
                     (typed "99" "There is no restart 99; :e shows them.")
                     "Debugger level 2 --" "The value 6 is not" "In (car ...)" "Debugger level 3 --" (line "  first~%  second 3~%") "In (dc-ask)"
                     "0: [CONTINUE] Go on." ":c continue" "debug[3]> :error" "Debugger level 3 --"
                     (line "debug[3]> :a~%~%Back in debugger level 2 ---- TYPE-ERROR: The value 6 is not") (line "debug[2]> :c~%This error has no")
                     (line "debug[2]> :abort~%~%Back in debugger level 1 --") "debug[1]> :e" "In (dc-car 5)" (typed ":quit" ";; back in the listener")
                     (typed ":return" "Usage: :return form") (typed ":return 1 2" "Usage: :return form") (typed ":r (values :a :b)" "(:A)")
                     ;; from the outermost frame: the form's own values, and the listener lives on
                     "[the form you typed]" (typed ":return (values 8 9)" "8" "9")
                     "debug[1]> :restart" "The value 8 is not" "debug[1]> :retry" "The value 8 is not" ";; back in the listener"
                     (typed ":continue" ":WENT-ON")
                     "In (dc-aref #(1))" "debug[1]> :b :all" "   0: (aref1 #(1) 9)" (typed ":frame 0" ">  0: (aref1 #(1) 9)")
                     ;; only this level's form is stepped
                     "debug[2]> :s :restart" "Evaluating (LIST (DC-OUTER 9)) again" ": (dc-outer 9)" "step> :a"
                     (typed ":step 9" "There is no restart 9; :e shows them.") (typed ":step x" "Usage: :step [n | :restart]")
                     ";; back in the listener" "(:ALIVE 42)" "DJOS: listener done"))))))

(test debugger-colors
  "D216: the debugger colors its text on COM1 and on the framebuffer, whose grid takes colors from any program and shows
none of an escape sequence, however it ends; scrolling back keeps the colors.  Text that does not go to the console has no
sequences, *DEBUGGER-COLORS* turns them off, and they do not disturb the lines."
  (let* ((directory (merge-pathnames "djos-debug-colors/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (screens (mapcar (lambda (name) (merge-pathnames name directory)) '("colors-1.ppm" "colors-2.ppm" "colors-3.ppm")))
         (commands '("(car 5)" ":b" ":v" ":help :a" ":a"))
         (escape (string #\Escape)))
    (labels ((ink (screen text)
               "The brightest pixel, (red green blue), of TEXT's first character on SCREEN, in the last line with it."
               (multiple-value-bind (width height rgb) (read-ppm screen)
                 (declare (ignore height))
                 (let* ((lines (screen-lines screen))
                        (row (position-if (lambda (line) (search text line)) lines :from-end t))
                        (column (and row (search text (nth row lines)))) (best '(0 0 0)))
                   (when row
                     (dotimes (i 128 best)
                       (let* ((at (* 3 (+ (* width (+ (* 16 row) (floor i 8))) (* 8 column) (mod i 8))))
                              (pixel (coerce (subseq rgb at (+ at 3)) 'list)))
                         (when (> (reduce #'+ pixel) (reduce #'+ best)) (setf best pixel))))))))
             (colored (parameters text) (format nil "~A[~Am~A~A[0m" escape parameters text escape))
             (after (text marker) (let ((at (search marker text))) (if at (subseq text at) ""))))
      (unwind-protect
           (let* ((output
                    (listener-session
                     image
                     `("(defun esc (s) (format t \"~C[~A\" (code-char 27) s) (values))"
                       ,(format nil "(progn (write-char (code-char 12)) ~{(esc ~S) (princ ~S) ~}(terpri) (values))"
                                '("31m" "red" "0m" " plain " "1;34m" "blue" "0;38;5;32m" "still" "39;22m" " " "m" "usual" "2J" "" "?25l" "end"))
                       (:screen ,(first screens))
                       ,@commands
                       (:screen ,(second screens))
                       "(dotimes (i 60) (terpri))"
                       (:press ,(format nil "~A[5~~~A[5~~" escape escape))
                       (:screen ,(third screens))
                       "(list :string (let ((s (with-output-to-string (*standard-output*) (djos-system::call-with-color :heading (lambda () (princ 7)))))) s))"
                       "(progn (setq *debugger-colors* nil) :off)"
                       ,@commands "(quit)")
                     :memory 2048 :timeout 150 :colors t))
                  (off (after output "(setq *debugger-colors* nil)"))
                  (on (subseq output 0 (- (length output) (length off)))))
             (dolist (text (list (colored "91" "  The value 5 is not of type LIST.") (colored "36" "  0: [ABORT]") (colored "1" "Restarts (type a number):")
                                 (format nil "~%~A> " (colored "91" "debug[1]")) (format nil "~%~A~A" (colored "1;32" ">") (colored "1;32" "  0: "))
                                 (colored "90" "   [the form you typed]") (format nil "~A[1;91m---- Debugger level 1" escape)))
               (is (search text on) "missing ~S in:~%~A" text on))
             (is (search "(:STRING \"7\")" output) "~A" output)
             ;; a color before the mark of the selected frame must not make it look like a prompt
             (let next ((start 0))
               (let ((end (search "> " output :start2 start)))
                 (when end
                   (let ((line (without-colors (subseq output (1+ (or (position #\Newline output :end end :from-end t) -1)) (+ end 2)))))
                     (when (listener-prompt? (subseq output 0 (+ end 2)))
                       (is (listener-prompt? (format nil "~%~A" line)) "~S looks like a prompt" line)))
                   (next (+ end 2)))))
             (is (search "---- Debugger level 1" off) "~A" off)
             (is (not (find #\Escape off)) "~A" off)
             ;; the same lines with colors and without
             (flet ((session (text) (let* ((start (search "(car 5)" text)) (end (search ";; back in the listener" text)))
                                      (and start end (subseq text start end)))))
               (is-true (session off))
               (is (equal (session (without-colors on)) (session off))))
             (is (every #'probe-file screens) "no screendump")
             (when (every #'probe-file screens)
               (destructuring-bind (grid debugger back) screens
                 (is (member "red plain bluestill usualend" (screen-lines grid) :test #'string=) "~{~A~%~}" (screen-lines grid))
                 (is (equal '((197 15 31) (224 224 224) (59 120 255) (224 224 224))
                            (mapcar (lambda (text) (ink grid text)) '("red plain" "plain blue" "bluestill" "usualend"))))
                 (dolist (screen (list debugger back))
                   (is (equal '((231 72 86) (58 150 221) (22 198 12) (224 224 224))
                              (mapcar (lambda (text) (ink screen text)) '("The value 5" "[ABORT] Return" ">  0: (car" "(car ...)")))
                       "~{~A~%~}" (screen-lines screen))))))
        (dolist (screen screens) (ignore-errors (delete-file screen)))))))

(test debugger-restarts
  "A mistyped variable or function can be repaired from the debugger (D196): USE-VALUE and STORE-VALUE ask for
the value, CONTINUE tries again, :STEP n asks before it steps, an error in the value typed leaves the first
error to return to, and any number of errors can nest."
  (let ((output (listener-session
                 (build-genesis-disk! (merge-pathnames "djos-restarts/" (uiop:temporary-directory))
                                      :extra-files (list (cons "/src/fib.lisp" "(defun cfib (n) (declare (optimize (debug 3))) (if (< n 2) l (+ (cfib (- n 1)) (cfib (- n 2)))))
(defun ccall (n) (declare (optimize (debug 3))) (list (no-such n) n))
(defvar *spin* t)
(defun cspin (n) (declare (optimize (debug 3))) (do ((i 0 (1+ i))) ((not *spin*) (list n))))")))
                 '("(defun fib (n) (if (< n 2) l (+ (fib (- n 1)) (fib (- n 2)))))"
                   "(list :use (fib 3))"
                   "1" (:after "this time: " "1") "1" (:after "this time: " "(+ 1 1)") "(use-value 3)"
                   "(list :store (fib 3))" "2" (:after "value for L: " "1")
                   "(list :kept l (fib 4))" "(makunbound 'l)"
                   "(list :retry (fib 3))" "0" "(setq l 2)" "0" "(makunbound 'l)"
                   "(fasload (compile-file \"/boot-volume/src/fib.lisp\" :output-file \"/tmp/fib.fasl\"))"
                   "(list :typo (cfib 2))" "2" (:after "value for L: " "m") "3" (:after "value for L: " "(* 2 2)") "(makunbound 'l)"
                   "(list :typo (cfib 2))" ":step 2" (:after "value for L: " "5")
                   ":s" ":c"
                   "(list :call (ccall 4))" "1" (:after "this time: " "'1+")
                   "(list :define (ccall 4))" "2" (:after "NO-SUCH as: " "(lambda (x) (* x 10))")
                   "(list :defined (ccall 5))"
                   ;; interrupted in an assembly routine too, a backtrace shows the function
                   "(defvar *lost* nil)"
                   "(defun look () (let ((names (djos-system::backtrace-names))) (unless (member 'cspin names) (push names *lost*))))"
                   "(let ((th (djos-system::make-thread (lambda () (cspin 1))))) (sleep 0.5) (dotimes (i 1000) (djos-system::interrupt-thread th #'look) (sleep 0.002)) (setq *spin* nil) (list :spun (djos-system::join-thread th) :lost *lost*))"
                   "(car 1)" "(car 2)" "(car 3)" "(car 4)" "(car 5)" "(car 6)" "(car 7)" ":a" "(list :at 6)" ":a" "4" "(car 8)" ":a"
                   "(list :end (+ 40 2))" "(quit)")
                 :memory 2048 :timeout 150))
        (start 0))
    (dolist (s (list "The variable L is unbound" "0: [CONTINUE]" "1: [USE-VALUE]" "2: [STORE-VALUE]" "3: [ABORT]"
                     "(:USE 6)" "(:STORE 3)" "(:KEPT 1 5)"
                     "(list :retry" "Debugger level 1 --" "debug[1]> 0" "The variable L is unbound" "(setq l 2)" "(:RETRY 6)"
                     "(list :typo" "Debugger level 2 --" "The variable M is unbound"
                     "3: [ENTER-AGAIN]" "New value for L:" "(:TYPO 8)" "(makunbound 'l)" ":step 2" "New value for L:" "(cfib (- n 1)) => 5"
                     "CFIB +" "(:TYPO 10)"
                     "The function NO-SUCH is undefined" "(:CALL (5 4))" "(:DEFINE (40 4))" "(:DEFINED (50 5))" "(:SPUN (1) :LOST NIL)"
                     "Debugger level 7 --" "0: [ABORT] Return to debugger level 6." "6: [ABORT] Return to the listener."
                     "Back in debugger level 6 --" "The value 6 is not" "debug[6]> (list :at 6)"
                     "Back in debugger level 5 --" "debug[5]> 4" ";; back in the listener" "Debugger level 1 --" ";; back in the listener" "(:END 42)"))
      (let ((at (search s output :start2 start)))
        (is (integerp at) "missing ~S in:~%~A" s (subseq output start (min (length output) (+ start 2500))))
        (when at (setq start (+ at (length s))))))))

(test inspector
  "D185: INSPECT shows the parts of each kind of object, moves into them and back, pages through big
ones, stores into them, evaluates forms, and is still there after an error in one."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))))
         (output (listener-session
                  image
                  '("(with-open-file (s \"/tmp/i.lisp\" :direction :output) (write-string \"(defstruct ship name (crew 3)) (defclass base () ((shared :initform 'all :allocation :class) (own :initarg :own) (empty))) (defun counter (step) (let ((total 10)) (lambda () (incf total step))))\" s))"
                    "(fasload (compile-file \"/tmp/i.lisp\" :output-file \"/tmp/i.fasl\"))"
                    "(progn (defvar *table* (make-hash-table :test 'equal)) (setf (gethash \"k\" *table*) (make-ship :name 'argo)) (defvar *vector* (make-array 50 :initial-element 7)) (defvar *counter* (counter 5)) (defvar *ring* (list 1 2 3)) (setf (cdr (last *ring*)) *ring*) nil)"
                    "(inspect *table*)"
                    ":k 0" ":u" "0" ":set 1 (+ 40 2)" "(list :crew (ship-crew *inspected*))"
                    "9" ":set 0" ":bogus" "(car" ":p" ":u" ":u"
                    ":i *vector*" ":n" ":set 25 'marked" ":n" ":n"
                    ":i (make-instance 'base :own 1)" "2" ":set 2 'filled"
                    ":i *counter*" ":set 1 100" "(list :total (funcall *inspected*))"
                    ":i *ring*" ":i '(1 2 . 3)" ":i #2A((1 2) (3 4))" ":i 'car" ":i (find-package \"KEYWORD\")"
                    ":i 1/3" ":i 1.5d0" ":i 255" ":i #\\A" ":i nil" ":i #'print-object" ":i (find-class 'base)"
                    ":i (lambda (x) (list x))" ":i #p\"/tmp/i.lisp\"" ":i (make-condition 'simple-error :format-control \"oops\")"
                    ":i *standard-output*" ":i (djos-system::make-weak-pointer *vector*)"
                    "(car 5)" "0" "(list :still *inspected*)"
                    "(inspect 'nested)" ":q" "(list :outer (null *inspected*))"
                    ":help" ":q"
                    "(list :after (aref *vector* 25) *inspected*)"
                    "(quit)")
                  :timeout 300)))
    (flet ((part (from to)
             "The transcript from the echo of FROM to the next TO."
             (let* ((start (or (search from output) (length output)))
                    (end (or (search to output :start2 (min (length output) (1+ start))) (length output))))
               (subseq output start end))))
      (macrolet ((has (part &rest strings)
                   `(let ((part ,part))
                      (dolist (s (list ,@strings)) (is (search s part) "missing ~S in:~%~A" s part)))))
        (has (part "(inspect *table*)" "inspect> ") "a hash table, test EQUAL" "0: \"k\" => #S(SHIP")
        (has (part "inspect> :k 0" "inspect> :u") "a vector of 1 element, element type" "0: #\\k")
        (has (part "inspect> 0" "inspect> :set") "a structure of type SHIP" "0: NAME = ARGO" "1: CREW = 3")
        (has output "(:CREW 42)" "Choose a part from 0 to 1." "Usage: :set n form" "Unknown command :BOGUS"
             "Incomplete form" "No more parts." "This is the first object.")
        (has (part "inspect> :i *vector*" "inspect> :n") "a vector of 50 elements" "19: 7" "0 to 19 of 50 -- :n for more")
        (has (part "inspect> :set 25" "inspect> :n") "20: 7" "25: MARKED" "20 to 39 of 50")
        (has (part "inspect> :i (make-instance" "inspect> 2") "an instance of BASE" "SHARED (shared) = ALL" "OWN = 1"
             "EMPTY = <unbound>")
        (has (part "inspect> :set 2 'filled" "inspect> :i") "EMPTY = FILLED")
        (has output "has no value: unbound" "(:TOTAL 105)")
        (has (part "inspect> :i *counter*" "inspect> :set") "a compiled function" "1: TOTAL = 10" "2: STEP = 5")
        (has (part "inspect> :i *ring*" "inspect> :i '") "a circular list" "car = 1")
        (has (part "inspect> :i '(1 2" "inspect> :i #2A") "a dotted list of 2 elements" "tail = 3")
        (has (part "inspect> :i #2A" "inspect> :i 'car") "of dimensions (2 2)" "2: (1 0) = 3")
        (has (part "inspect> :i 'car" "inspect> :i (find") "a symbol" "name = \"CAR\"" "value = <unbound>" "function = ")
        (has (part "inspect> :i (find-package" "inspect> :i 1/3") "a package" "name = \"KEYWORD\"" "external symbols = (")
        (has output "numerator = 1" "significand = " "rational = 3/2" "a fixnum of 8 bits, #xFF" "code = 65")
        (has (part "inspect> :i nil" "inspect> :i #'") "a symbol" "value = NIL")
        (has (part "inspect> :i #'print-object" "inspect> :i (find-class") "an instance of STANDARD-GENERIC-FUNCTION")
        (has (part "inspect> :i (find-class" "inspect> :i (lambda") "an instance of STANDARD-CLASS")
        (has (part "inspect> :i (lambda" "inspect> :i #p") "an interpreted function" "lambda list = (X)" "body = ((LIST X))")
        (has (part "inspect> :i #p" "inspect> :i (make-cond") "a structure of type PATHNAME")
        (has (part "inspect> :i (make-condition" "inspect> :i *stand") "\"oops\"")
        (has output "a weak pointer" "[RETURN-TO-INSPECTOR]" "(:STILL #<" "(:OUTER NIL)" "Leave the inspector"
             "(:AFTER MARKED NIL)")
        (is (not (search "cannot be read" output)))
        (is (not (search "#<unprintable>" output)))))))

(test lexical-environments
  "D186: the inspector browses the environments of compiled and interpreted closures and of
suspended calls, marks shadowed names, stores into shared variables and evaluates forms in scope."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))))
         (output (listener-session
                  image
                  '("(with-open-file (s \"/tmp/e.lisp\" :direction :output) (write-string \"(defun counter (step) (let ((total 10)) (lambda () (incf total step)))) (defun user (tick) (lambda () (funcall tick))) (defun fails (alpha beta) (let ((beta (list beta)) (sum 0)) (dolist (x beta) (incf sum x)) (let ((inner (lambda () (incf sum)))) (list alpha (funcall (identity inner)) (car alpha) beta sum)))) (defmacro show-env (&environment e) (print-environment e) nil) (defun shown (p) (let ((q p)) (flet ((local () q)) (symbol-macrolet ((sm 1)) (block out (show-env) (list (local) sm))))))\" s))"
                    "(fasload (compile-file \"/tmp/e.lisp\" :output-file \"/tmp/e.fasl\"))"
                    "(progn (defvar *c* (counter 5)) (defvar *u* (user *c*)) nil)"
                    "(print-environment *u*)"
                    "(let ((n 0)) (walk-environment (lambda (kind name value depth) (declare (ignore kind name value)) (setq n (max n depth))) *u*) (list :depth n))"
                    "(inspect *c*)" ":eval (list :sum (+ total step))" ":eval (setq total 50)" ":d" "(list :next (funcall *inspected*))"
                    ":i 5" ":tree" ":eval 1" ":q"
                    "(defvar *i* (let ((x 1) (y 2)) (flet ((f (z) (+ x z))) (let ((x 10)) (lambda () (incf x (f y)))))))"
                    "(inspect-environment *i*)" ":set 0 20" "(list :called (funcall *i*))" ":eval (list :f (f 100) x y)" ":q"
                    "(progn (print-environment *i*) (list :printed))"
                    "(fails 7 8)" ":b 4" ":frame 0" ":env" ":eval (list :frame alpha beta sum)" ":eval (setq sum 99)" ":d" ":eval (setq alpha 0)"
                    "(progn (defvar *stale* *inspected*) nil)" ":q" "(inspect *stale*)" ":q" ":a"
                    "(let ((outer 1)) (let ((deep 'here)) (list (car deep) outer)))" ":env :i" ":tree" ":q" ":a"
                    "(inspect-environment #'car)" ":q" "(inspect-environment (lambda () 1))" ":q"
                    "(quit)")
                  :timeout 300)))
    (flet ((part (from to)
             "The transcript from the echo of FROM to the next TO."
             (let* ((start (or (search from output) (length output)))
                    (end (or (search to output :start2 (min (length output) (1+ start))) (length output))))
               (subseq output start end))))
      (macrolet ((has (part &rest strings)
                   `(let ((part ,part))
                      (dolist (s (list ,@strings)) (is (search s part) "missing ~S in:~%~A" s part)))))
        (has (part "(fasload (compile-file" "(progn (defvar *c*") "block OUT = " "symbol-macro SM = 1" "function LOCAL = "
             "Q = " "P = ")
        (has (part "(print-environment *u*)" "(let ((n 0))") "TICK = #<FUNCTION>" "    TOTAL = 10" "    STEP = 5")
        (has output "(:DEPTH 1)" "(:SUM 15)" "(:NEXT 55)" "This is no function or environment.")
        (has (part "inspect> :d" "inspect> (list :next") "TOTAL = 50")
        (has (part "(inspect-environment *i*)" "inspect> :set") "a lexical environment of interpreted code" "0: X = 10"
             "X (shadowed) = 1" "Y = 2" "function F = #<FUNCTION>")
        (has output "(:CALLED 23)" "(:F 101 23 2)")
        (has (part "(progn (print-environment *i*)" "(:PRINTED)") "  X = 23" "function F = " "    X = 1")
        (has (part "debug[1]> :env" "inspect> :eval") "the variables of a call of FAILS" "0: INNER = #<FUNCTION>" "1: BETA = (8)"
             "2: SUM = 9" "3: BETA (shadowed) = 8" "4: ALPHA = 7")
        (has output "(:FRAME 7 (8) 9)" "no longer suspended in the debugger")
        (has (part "inspect> :eval (setq sum 99)" "inspect> (progn") "SUM = 99")
        (has output "ALPHA was not changed: compiled code keeps it by value.")
        (is (not (search "5: BETA" output)) "a parameter is listed as an argument too")
        (has (part "debug[1]> :env :i" "inspect> :q") "a lexical environment of interpreted code" "0: DEEP = HERE" "1: OUTER = 1")
        (has (part "(inspect-environment #'car)" "(inspect-environment (lambda") "a compiled function, named CAR")
        (has (part "(inspect-environment (lambda" "CL-USER> (quit)") "the null lexical environment")))))

(test genesis-disk-listener
  "The genesis disk boots on its own: genesis links the runtime and the compiler from the initrd on
the disk, and the listener reads, compiles (natively) and runs what is typed on COM1, which
interrupts through the I/O APIC.  A data disk (DATA-DISK.md 2) is mounted at /data/ when the
listener starts: a file on it is read, a source written there is compiled to it and loaded, and the
volume is clean again after QUIT."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (data (merge-pathnames (format nil "djos-data-~D.img" (random 1000000 (make-random-state t))) directory))
         (output (progn
                   (djos-disk-image:write-data-disk data :size-mib 64 :cluster-bytes 512
                                                         :files (list (cons "hello.txt" (map 'vector #'char-code (format nil "from the host~%")))))
                   (listener-session
                  image
                  `((:raw "(+ 1 2)")
                    "(let ((v (make-array 16 :element-type '(unsigned-byte 8) :initial-element 255))) (list :zlib (djos-zlib:version) (equalp v (decompress (compress v) 16)) (cffi:close-foreign-library 'djos-zlib:libz)))"
                    (:raw ,(format nil "(list :auto ; )~%#| ) #| ) |# |# \"x)\" #\\) (+ 20 22))"))
                    "(defpackage \"CHATBOT\" (:use \"CL\") (:export \"CHAT\"))"
                    "(defun chatbot:chat (text) (list :message text))"
                    "Hey,  you there? #.(error \"oops\") Still here!"
                    "Hello"
                    "*"
                    "12345"
                    (:raw ,(format nil "(let ((x 41))~%x~%(1+ x))"))
                    "(defpackage \"PROMPT-TEST\" (:use \"CL\") (:nicknames \"LONGER\" \"PT\" \"ALIAS\"))"
                    "(in-package \"PROMPT-TEST\")"
                    "(in-package \"CHATBOT\")"
                    "(in-package \"CL-USER\")"
                    "(list :amb (+ 40 (amb 1 2)))"
                    "(amb)"
                    "(handler-case (amb) (amb-exhausted () :no-more-choices))"
                    "(let ((s (sb-ext:octets-to-string #(0 65 195 169 240 159 152 128 0) :start 1 :end 8 :external-format :utf-8))) (list :sb-ext (map 'list #'char-code s) (coerce (sb-ext:string-to-octets s :start 1 :null-terminate t) 'list) (sb-ext:posix-environ)))"
                    "(handler-case (sb-ext:octets-to-string #(195 169) :end 1) (error () :incomplete-utf8))"
                    "(defun sq (x) (* x x))"
                    "(sq 12)"
                    ,(edited-line :up 2 8 "3")
                    ,(edited-line "(sq 15" 2 16 14 :delete "4)")
                    ,(edited-line :delete "x(sq 16x" :home :delete :end :left :left :right 4 ")")
                    ,(edited-line "junk" 21 "(sq 99" 23 "17" 1 6 11 25 5 ")")
                    ,(edited-line "(sq 18" :up :down 1 5 ")")
                    ;; the debugger (D81): an error two calls deep in compiled code, its backtrace, a form evaluated
                    ;; there, a nested error, :A twice back to the listener, a USE-VALUE restart
                    ;; that asks for its value, and BREAK continued
                    "(with-open-file (s \"/tmp/d.lisp\" :direction :output) (write-string \"(defun f1 (x) (car x)) (defun f2 (x) (let ((delta (+ x 2))) (+ delta (f1 x)))) (defun f3 (counter) (lambda (step) (incf counter step) (+ (f1 step) counter)))\" s))"
                    "(compile-file \"/tmp/d.lisp\" :output-file \"/tmp/d.fasl\")"
                    "(fasload \"/tmp/d.fasl\")"
                    (:raw "(f2 5)")
                    ":help"
                    ":b"
                    ":frame 0"
                    ":v"
                    ":up"
                    "(+ 40 2)"
                    "(car 6)"
                    ":a"
                    ":a"
                    (:raw "(funcall (f3 30) 12)")
                    ":up"
                    ":a"
                    (:raw "(f1 \"test\")")
                    ":b 3"
                    ":a"
                    (:raw "(f2 5)")
                    ":frame 1"
                    ":down"
                    ":return (+ 30 5)"
                    "(with-open-file (s \"/tmp/retry.lisp\" :direction :output) (write-string \"(defvar *scope* :outer) (defvar *cleanups* nil) (defun retry-me (seed) (lambda (x) (let ((*scope* :inner)) (unwind-protect (if *cleanups* (+ seed x) (f1 x)) (push *scope* *cleanups*)))))\" s))"
                    "(fasload (compile-file \"/tmp/retry.lisp\" :output-file \"/tmp/retry.fasl\"))"
                    (:raw "(funcall (retry-me 70) 9)")
                    ":frame 0"
                    ":up"
                    ":restart"
                    "(list :retried * *scope* *cleanups*)"
                    "(setq *cleanups* nil)"
                    (:raw "(without-interrupts (list :resumed (multiple-value-list (funcall (retry-me 30) 4)) (djos-system::%interrupt-mask)))")
                    ":frame 99"
                    ":frame 1"
                    ":return (values :sent 17)"
                    "(list :returned *scope* *cleanups* (djos-system::%interrupt-mask))"
                    (:raw "(open \"/data/missing-file.txt\")")
                    ":a"
                    "(handler-case (delete-file \"/data/missing-file.txt\") (file-error (c) (princ-to-string c)))"
                    (:raw "(error \"~:<~S ~S~:@_~S ~S~:>\" '(:name 'foo :accessor 'bar))")
                    ":a"
                    (:raw "(restart-case (error \"oops\") (use-value (v) :report \"Use a value.\" :interactive (lambda () (list 99)) v))")
                    "0"
                    (:raw "(break \"pause ~D\" 7)")
                    "1"
                    ;; D115: unbounded recursion signals CONTROL-STACK-EXHAUSTED; the debugger runs above
                    ;; the soft limit, and after :A the limit is back for a second overflow.  DEEP is
                    ;; compiled from a file, so that its frames are its own, not the interpreter's
                    "(with-open-file (s \"/tmp/deep.lisp\" :direction :output) (write-string \"(defun deep (n) (1+ (deep n)))\" s))"
                    "(fasload (compile-file \"/tmp/deep.lisp\" :output-file \"/tmp/deep.fasl\"))"
                    (:raw "(deep 0)")
                    ":b 6"                    ; the error's own frames, then DEEP's
                    ":a"
                    "(handler-case (deep 0) (storage-condition (c) (list :caught (type-of c))))"
                    "(* 6 7)"
                    "(with-open-file (s \"/tmp/g.lisp\" :direction :output) (write-string \"(defun cube (x) (* x x x))\" s))"
                    "(compile-file \"/tmp/g.lisp\" :output-file \"/tmp/g.fasl\")"
                    "(fasload \"/tmp/g.fasl\")"
                    "(list (cube 3) (compiled-function-p #'cube) (package-name *package*))"
                    "(add-advice 'cube :around 'extra (lambda (next args) (declare (ignore args)) (1+ (funcall next))))"
                    "(defun cube (x) x)"
                    "(fasload \"/tmp/g.fasl\")"
                    "(list :advised (cube 3) (length (list-advice 'cube)) (remove-advice 'cube :around 'extra) (cube 3))"
                    "(list :console-interrupts (plusp (djos-system::interrupt-count djos-system::*console-vector*)))"
                    "(mapcar #'namestring (directory \"/data/*.*\"))"
                    "(with-open-file (s (merge-pathnames \"HELLO.TXT\" (user-homedir-pathname))) (read-line s))"
                    "(with-open-file (s \"/data/sq.lisp\" :direction :output) (write-string \"(defun sq3 (x) (* x x x))\" s))"
                    "(compile-file \"/data/sq.lisp\" :output-file \"/data/sq.fasl\")"
                    "(fasload \"/data/sq.fasl\")"
                    "(sq3 4)"
                    ;; the GOP mode the console kernel recorded (D82), as graphics would use it under Hyper-V
                    "(let ((fb (gop-framebuffer))) (list (framebuffer/source fb) (framebuffer/width fb) (framebuffer/height fb) (framebuffer/format fb)))"
                    ;; a console kernel's runlight (D83) is on from boot, and the listener has idled
                    "(list :runlight (runlight-on?) (plusp (getf (runlight-counts) :idle)) (plusp (getf (runlight-counts) :system)))"
                    ;; typed on the PS/2 keyboard: its IRQ 1 counts on the console's vector (D51)
                    "(defun kc () (djos-system::interrupt-count djos-system::*console-vector*))"
                    "(defparameter *c0* (kc))"
                    (:keys "(- (kc) *c0*)")
                    "(list :ps2-interrupts (plusp *) djos-system::*keyboard-routed*)"
                    ;; the modified Dvorak layout (D84): the keys typed are those that give this
                    ;; form in it, so on QWERTY they would spell something else
                    "(set-keyboard-layout :lisp-dvorak)"
                    (:keys ,(layout-keys "(list :dvorak (+ 1 2))" :lisp-dvorak))
                    "(list :layout (keyboard-layout))"
                    "(quit)")
                  :expect-power-off t
                  :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=data" (namestring data))
                                        "-device" "virtio-blk-pci,drive=data,disable-legacy=on")))))
    (flet ((has (s)
             "Check the listener transcript for S, including recent output on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "DJOS: genesis: initrd of")
      (has "DJOS: fasloaded /boot/packages.fasl")
      (has "DJOS: fasloaded /boot/reader.fasl")
      ;; D98: the later modules and the compiler come from the boot volume (AHCI port 0)
      (has "DJOS: mounted AHCI at 0:31.2 port 0 (QEMU HARDDISK) (\"DJOS\"")
      (has "DJOS: boot volume at /boot-volume/")
      (has "DJOS: fasloaded /boot-volume/boot/processes.fasl")
      (has "DJOS: fasloaded /boot-volume/boot/zlib.fasl")
      (has "(:ZLIB \"1.3.1\" T T)")
      (has "DJOS: fasloaded /boot-volume/warm/compiler.fasl")
      (has "DJOS listener:")
      (let ((seconds (first-prompt-seconds output)))
        (is (and seconds (< 0 seconds 600)) "~S s to the first prompt" seconds)
        (is (< (search "DJOS listener:" output) (or (search "from boot to the first prompt" output) 0))))
      (has "(:AMB 41)")
      (has "(:AMB 42)")
      (has ":NO-MORE-CHOICES")
      (has (format nil "(+ 1 2)~%3"))
      (has "(:GOP 1280 800 :BGRX)")
      (has "(:RUNLIGHT T T T)")
      (has (format nil "~%(:DVORAK 3)"))
      (has "(:LAYOUT :LISP-DVORAK)")
      (has (format nil "(+ 1 2)~%3~%CL-USER> "))
      (has "(:AUTO \"x)\" #\\) 42)")
      (has "PT> (in-package \"CHATBOT\")")
      (has "CHATBOT> (in-package \"CL-USER\")")
      (has (format nil "~%(:MESSAGE \"Hey,  you there? #.(error \\\"oops\\\") Still here!\")~%CL-USER> "))
      (has (format nil "Hello~%(:MESSAGE \"Hello\")~%CL-USER> *~%(:MESSAGE \"Hello\")"))
      (has (format nil "12345~%12345~%CL-USER> "))
      (has (format nil "(1+ x))~%42~%CL-USER> "))
      (has (format nil "(sq 12)~%144"))
      (dolist (answer '(169 196 256 289 324))
        (has (format nil "~%~D~%CL-USER> " answer)))
      (has "---- Debugger level 1 ---- TYPE-ERROR ---")
      (has "---- Debugger level 2 ---- TYPE-ERROR ---")
      (has ":b backtrace   :v variables   :up :down   :a abort   :help")
      (has (format nil "debug[1]> :help~%~%Go on"))
      (has (format nil "(> is the selected frame):~%>  0: (f1 5)~%   1: (f2 5)~%"))
      (has (format nil ">  1: (f2 5)~%      DELTA = 7~%      X     = 5"))
      (has "      COUNTER = 42")
      (has (format nil ": (f1 \"test\")~%"))
      (has (format nil "debug[1]> :v~%      X = 5~%debug[1]> "))
      (has (format nil ":return (+ 30 5)~%42~%CL-USER> "))
      (has "(:RETRIED 79 :OUTER (:INNER :INNER))")
      (has "There is no frame 99; :b shows them.")
      (has (format nil ":return (values :sent 17)~%(:RESUMED (:SENT 17) 1)~%CL-USER> "))
      (has "(:RETURNED :OUTER (:INNER) 0)")
      (has "File error for #P\"/data/missing-file.txt\".")
      (has "File error for \\\"/data/missing-file.txt\\\".")
      (has "(:SB-EXT (65 233 128512) (195 169 240 159 152 128 0) NIL)")
      (has ":INCOMPLETE-UTF8")
      (has (format nil "(:NAME 'FOO~%   :ACCESSOR 'BAR)"))
      (has "0: [ABORT] Return to the listener.")
      (has (format nil "0: [ABORT] Return to debugger level 1.~%  1: [ABORT] Return to the listener."))
      (let* ((b (search (format nil "~%debug[1]> :b") output))
             (f1 (and b (search "(f1 5)" output :start2 b)))
             (f2 (and f1 (search "(f2 5)" output :start2 f1)))
             (typed (and f2 (search "(f2 5)   [the form you typed]" output :start2 (1+ f2)))))
        (is (and b f1 f2 typed) "the backtrace lacks F1, F2 and the form typed in order:~%~A"
            (and b (subseq output b (min (length output) (+ b 1500))))))
      (has (format nil "(+ 40 2)~%42"))
      (has (format nil "~%debug[2]> "))
      (has ";; back in the listener")
      (has (format nil "[USE-VALUE] Use a value.~%  1: [ABORT]     Return to the listener."))
      (has (format nil "~%debug[1]> 0~%99"))
      (has "pause 7")
      (has "[CONTINUE] Return from BREAK.")
      (has "CONTROL-STACK-EXHAUSTED")
      (has "Control stack exhausted")
      (let ((b (search (format nil "~%debug[1]> :b 6") output)))
        (is (and b (search "(deep 0)" output :start2 b)) "no DEEP in the overflow's backtrace:~%~A"
            (and b (subseq output b (min (length output) (+ b 600))))))
      (has "CONTROL-STACK-EXHAUSTED)")      ; (:CAUGHT ...CONTROL-STACK-EXHAUSTED)
      (has (format nil "(* 6 7)~%42"))
      (has (format nil "~%(27 T \"COMMON-LISP-USER\")"))
      (has "(:ADVISED 28 1 T 27)")
      (has "(:CONSOLE-INTERRUPTS T)")      ; typed bytes arrive by the I/O APIC (D47)
      (has "DJOS: mounted virtio-blk at ")
      (has "at /data/")
      (has "\"/data/hello.txt\"")
      (has "\"from the host\"")
      (has (format nil "(sq3 4)~%64"))
      (has "(:PS2-INTERRUPTS T T)")
      (has "DJOS: unmounted /data/")
      (has "DJOS: listener done")
      (has "DJOS: reset requested"))
    ;; the host finds the source and its FASL on the data disk, and the volume clean
    (let ((disk (with-open-file (in data :element-type '(unsigned-byte 8))
                  (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))))
      (is (equal (map 'string #'code-char (or (djos-disk-image:read-disk-file disk "sq.lisp") #()))
                 "(defun sq3 (x) (* x x x))"))
      (is (plusp (length (djos-disk-image:read-disk-file disk "sq.fasl"))))
      (let* ((base (* 2048 512)) (fat (+ base (* 512 (djos-disk-image::get-integer disk (+ base 14) 2)))))
        (is (logbitp 27 (djos-disk-image::get-integer disk (+ fat 4) 4)))))
    (ignore-errors (delete-file data))))

(test listener-init-file
  "D197: the listener loads /data/.djosrc before its first prompt, in COMMON-LISP-USER with the network
up.  An error in the file ends it and leaves the listener and what the file did so far."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (data (merge-pathnames (format nil "djos-data-~D.img" (random 1000000 (make-random-state t))) directory)))
    (unwind-protect
         (flet ((session (text)
                  "The transcript of a boot with TEXT as the init file."
                  (djos-disk-image:write-data-disk data :size-mib 64 :cluster-bytes 512
                                                        :files (list (cons ".djosrc" (map 'vector #'char-code text))))
                  (listener-session image '("(list :found *from-init*)" "(quit)")
                                    :timeout 300
                                    :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=data" (namestring data))
                                                          "-device" "virtio-blk-pci,drive=data,disable-legacy=on"))))
           (macrolet ((has (output s) `(is (search ,s ,output) "missing ~S in:~%~A" ,s ,output)))
             (let ((good (session (format nil "(defvar *from-init* (list 6 (package-name *package*)))~%"))))
               (has good "DJOS: loaded /data/.djosrc")
               (has good "(:FOUND (6 \"COMMON-LISP-USER\"))"))
             (let ((bad (session (format nil "(defvar *from-init* 7)~%(error \"no such luck\")~%(setq *from-init* 8)~%"))))
               (has bad "DJOS: /data/.djosrc: no such luck")
               (has bad "(:FOUND 7)")
               (has bad "DJOS: listener done"))))
      (when (probe-file data) (delete-file data)))))

(defparameter *vkbd-ring-form*
  (concatenate
   'string
   "(let ((ring (djos-system::%dma-allocate (* 17 4096)))) "
   "(flet ((put (w k v) (djos-system::%mem-set32 (+ ring 4096 (logand (+ w k) 65535)) v))) "
   "(flet ((key (type code info) (let ((w (djos-system::%mem-ref32 ring))) "
   "(put w 0 (+ type (ash 2 16))) (put w 4 4) (dolist (k '(8 12 28 32 36)) (put w k 0)) "
   "(put w 16 3) (put w 20 code) (put w 24 info) (djos-system::%mem-set32 ring (logand (+ w 40) 65535))))) "
   "(djos-system::%mem-set32 ring 65520) (djos-system::%mem-set32 (+ ring 4) 65520) "
   "(key 6 #x2A 0) (key 6 #x23 0) (key 6 #x23 2) (key 6 #x2A 2) (key 11 0 0) (key 6 #x17 0) "
   "(key 6 33 1) (key 6 33 3) (key 6 #x1D 4) (key 6 #x1D 6) (key 6 #x1C 4) "
   "(djos-system::vkbd-attach ring 65535) "
   "(let ((line (read-line))) (when (string= line \"\") (setq line (read-line))) "
   "(list :vkbd line (djos-system::%mem-ref32 (+ ring 4)))))))")
  "A listener form that fabricates a Hyper-V synthetic keyboard's inbound ring (DRIVERS.md 7a: a
header page, then 64 KiB of data, the indices 16 bytes before its end so the first packet wraps),
attaches it to the console and reads a line from it.  The packets: left Shift down, h, h up, Shift
up (H), a completion packet (skipped), i, a Unicode ! and its key-up (nothing), right Ctrl down and
up (E0 1D), keypad Enter (E0 1C): 11 packets of 40 bytes from 65520, modulo 65536.")

(test genesis-disk-console
  "The console kernel of the listener disk, as the old OS session's tests checked it (D97 step 1).
Keys typed on the PS/2 keyboard are echoed and answered on the framebuffer console, read back off a
screendump; the runtime's VKBD-POLL reads a line from a synthetic-keyboard ring VKBD-ATTACH
publishes (Shift, break codes, a skipped packet, a Unicode event, the E0 keys, packets that wrap
around the ring's end); (REBOOT) resets the machine, which with -no-reboot ends QEMU.  The VHDX of
the same disk, which qemu-img reads back as the raw disk, boots on a machine without an i8042 (as
Hyper-V's generation 2) and answers on COM1."
  (let ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))))
    (multiple-value-bind (image vhdx) (build-genesis-disk! directory)
      ;; before either boots: a boot writes to its disk
      (let ((qemu-img (merge-pathnames "qemu-img.exe" *qemu*)))
        (flet ((read-file-octets (path)
                "Read a complete disk image for comparison before either guest can modify it."
                 (with-open-file (in path :element-type '(unsigned-byte 8))
                   (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))))
        (when (probe-file qemu-img)
          (let ((back (merge-pathnames "djos-genesis-back.img" directory)))
            (unwind-protect
                 (progn
                   (sb-ext:run-program qemu-img (list "convert" "-f" "vhdx" "-O" "raw" (namestring vhdx) (namestring back))
                                       :output nil :error nil)
                   (is (equalp (read-file-octets image) (read-file-octets back)) "qemu-img reads the VHDX as the raw disk"))
              (ignore-errors (delete-file back)))))))
      (let* ((ppm (merge-pathnames (format nil "djos-screen-~D.ppm" (random 1000000 (make-random-state t))) directory))
             (output (listener-session image
                                       `((:keys ,(append (coerce "(list (+ 1 9)" 'list)
                                                         '(:left :left :delete #\2 :end)
                                                         (coerce " \"Hi\" 'sym)" 'list)))
                                         (:screen ,ppm)
                                         (:raw ,*vkbd-ring-form*)
                                         "(reboot)")
                                       :timeout 300)))
        (unwind-protect
             (let* ((lines (and (probe-file ppm) (screen-lines ppm)))
                    (typed (position "CL-USER> (list (+ 1 2) \"Hi\" 'sym)" lines :test #'string=)))
               (is (find-if (lambda (line) (search "DJOS listener:" line)) lines) "~{~A~%~}" lines)
               (is-true typed "~{~A~%~}" lines)
               (when typed
                 (is (string= "(3 \"Hi\" SYM)" (nth (1+ typed) lines)) "~{~A~%~}" lines)))
          (ignore-errors (delete-file ppm)))
        (is (search "(:VKBD \"Hi!\" 424)" output) "~A" output)
        (is (search "DJOS: reset requested" output) "~A" output)
        (is (not (search "DJOS: listener done" output))))
      (let ((ppm (merge-pathnames "console-scroll.ppm" directory)))
        (unwind-protect
             (let* ((output (listener-session
                             vhdx `("(list 1 \"two\" 'three)"
                                    "(progn (write-char (code-char 12)) (dotimes (i 100) (terpri)) (format t \"A~CB~CC~%\" (code-char 9) (code-char 8)) (values))"
                                    (:screen ,ppm) "(quit)")
                             :format "vhdx" :machine "q35,i8042=off" :timeout 300))
                    (lines (and (probe-file ppm) (screen-lines ppm))))
               (is (search "(1 \"two\" THREE)" output) "~A" output)
               (is (search "DJOS: listener done" output))
               (is (member "A       C" lines :test #'string=) "~{~A~%~}" lines))
          (ignore-errors (delete-file ppm)))))))

(test console-scrollback
  "D187: the framebuffer console shows each UTF-8 character, however its bytes arrive, and a replacement
character for each malformed sequence, while COM1 gets the bytes; the line editor takes a typed sequence as
one character.  Page Up and Page Down, from COM1 and from the keyboard, page through the last 1000 rows
that scrolled off, stop at both ends, and typing returns to the live screen."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (names '(:text :live :back :top :down :bottom :middle :typed))
         (screens (mapcar (lambda (name) (merge-pathnames (format nil "scrollback-~(~A~).ppm" name) directory)) names))
         (up (format nil "~C[5~~" #\Escape)) (down (format nil "~C[6~~" #\Escape)))
    (flet ((screen (name) (list :screen (nth (position name names) screens)))
           (times (n string) (apply #'concatenate 'string (make-list n :initial-element string)))
           (octets (&rest codes) (map 'string #'code-char codes)))
      (unwind-protect
           (let ((output
                   (listener-session
                    image
                    (list "(progn (write-char (code-char 12)) (format t \"~%[~A]~%\" (map 'string #'code-char '(233 8364 128512))) (values))"
                          ;; cut short by [, a stray, cut short by ], overlong, a surrogate, a lone lead before a newline
                          "(dolist (b '(91 #xC3 91 #x80 #xE2 #x82 93 #xE0 #x80 #x8A 93 #xED #xA0 #x80 93 #xF0 #x9F 10)) (djos-system::console-output-byte b))"
                          (format nil "(list :typed (map 'list #'char-code \"a~A~Cb~A\"))"
                                  (octets #xC3 #xA9) (code-char 127) (octets #xE2 #x82 #xAC))
                          (format nil "(list :lone (map 'list #'char-code \"~A\"))" (octets #xE9))
                          (screen :text)
                          "(dotimes (i 1300) (format t \"row ~D~%\" i))"
                          (screen :live)
                          (list :press up) (screen :back)
                          (list :press (times 30 up)) (screen :top)
                          (list :press down) (screen :down)
                          (list :press (times 30 down)) (screen :bottom)
                          (list :press '("pgup" "pgup" "pgdn")) (screen :middle)
                          "(list 'here 'again)"
                          (screen :typed)
                          "(quit)")
                    :timeout 300)))
             (is (search (format nil "[~A]" (octets #xC3 #xA9 #xE2 #x82 #xAC #xF0 #x9F #x98 #x80)) output)
                 "COM1 did not get the bytes as they were:~%~A" output)
             (is (search "(:TYPED (97 98 8364))" output) "~A" output)
             (is (search "(:LONE (233))" output) "~A" output)
             (is (every #'probe-file screens) "no screendump")
             (when (every #'probe-file screens)
               (flet ((lines (name) (screen-lines (nth (position name names) screens)))
                      (number (line)
                        (and (eql 0 (search "row " line)) (parse-integer line :start 4 :junk-allowed t))))
                 (is (member (substitute (code-char #xFFFD) #\? (map 'string #'code-char '(91 233 8364 63 93)))
                             (lines :text) :test #'string=)
                     "~{~A~%~}" (lines :text))
                 (is (member (substitute (code-char #xFFFD) #\? "[?[??]???]???]?") (lines :text) :test #'string=)
                     "~{~A~%~}" (lines :text))
                 (is (find (format nil "(list :typed (map 'list #'char-code \"ab~A\"))" (code-char 8364)) (lines :text) :test #'search)
                     "~{~A~%~}" (lines :text))
                 (let* ((live (lines :live)) (rows (length live)) (first (number (first live))))
                   (is-true first "~{~A~%~}" live)
                   (when first
                     (flet ((shows (name from)
                              (is (equal (integer-range from (+ from rows)) (mapcar #'number (lines name)))
                                  "~A should start at row ~D:~%~{~A~%~}" name from (lines name))))
                       (shows :back (- first (1- rows)))
                       (shows :top (- first 1000))
                       (shows :down (+ (- first 1000) (1- rows)))
                       (is (equal live (lines :bottom)) "~{~A~%~}" (lines :bottom))
                       (shows :middle (- first (1- rows)))
                       (is (member "(HERE AGAIN)" (lines :typed) :test #'string=) "~{~A~%~}" (lines :typed))
                       (is (find "row 1299" (lines :typed) :test #'string=) "~{~A~%~}" (lines :typed))))))))
        (dolist (screen screens) (ignore-errors (delete-file screen)))))))

(test console-unicode
  "D188: the console draws the glyphs of console.font, from the boot volume: Inconsolata's, Unifont's narrow
and wide ones, and U+FFFD for a character neither has.  A wide character takes two cells, moves to the
next row when one is left, and leaves no half behind when it is overwritten, edited or paged back to.
A canvas draws the same glyphs.  A damaged font is refused."
  (let* ((directory (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory))
         (font (console-font-file))
         (screens (mapcar (lambda (name) (merge-pathnames name directory)) '("unicode-1.ppm" "unicode-2.ppm" "unicode-3.ppm")))
         (codes '(233 955 1046 9472 28450 23383 12354 44032 128512 #xE000 65)))
    (labels ((octets (code)              ; UTF-8, a character a byte, as COM1 carries it
               (map 'string #'code-char (sb-ext:string-to-octets (string (code-char code)) :external-format :utf-8)))
             (glyphs (codes)
               (mapcan (lambda (code) (copy-list (or (font-glyph font code) (font-glyph font #xFFFD)))) codes)))
      (unwind-protect
           (let ((output
                   (listener-session
                    image
                    (list (format nil "(progn (defun w (&rest codes) (dolist (c codes) (write-char (code-char c)))) (defun columns () (djos-system::%mem-ref32 (+ (djos-system::console-block) ~D))) (list :columns (columns)))"
                                  (djos-constants:console-offset :cols))
                          (format nil "(progn (w 12 10) (w ~{~D~^ ~}) (w 10) (dotimes (i (1- (columns))) (w 45)) (w 28450 66 10) (w 28450 13 88 10) (w 28450 8 89 10) (w 45 28450 13 23383 10) (values))" codes)
                          (list :screen (first screens))
                          ;; 28450 23383 b, back over b and 23383, c; then Ctrl-A x Ctrl-E
                          (format nil "(map 'list #'char-code \"~A~Ab~C~Cc\")" (octets 28450) (octets 23383) (code-char 127) (code-char 127))
                          (list :screen (second screens))
                          "(dotimes (i 60) (terpri))"
                          (list :press (format nil "~C[5~~~C[5~~" #\Escape #\Escape))
                          (list :screen (third screens))
                          "(let* ((c (make-canvas :width 32 :height 32 :framebuffer nil)) (terminal (make-terminal c))) (terminal-write-string terminal (map 'string #'code-char '(65 28450 28450 66))) (list :canvas (map 'list #'char-code (terminal-line terminal 0)) (map 'list #'char-code (terminal-line terminal 1)) (let ((bits 0)) (dotimes (y 16 bits) (dotimes (x 16) (setq bits (+ (* 2 bits) (if (zerop (logand (canvas-pixel c (+ 8 x) y) 255)) 0 1))))))))"
                          "(let ((bad (djos-system::file-read-range \"/boot-volume/boot/console.font\" 0 (djos-system::file-size \"/boot-volume/boot/console.font\")))) (setf (aref bad 5000) (logxor 1 (aref bad 5000))) (handler-case (djos-system::console-font-octets bad) (error (e) (list :refused (princ-to-string e)))))"
                          "(quit)")
                    :timeout 300)))
             (is (search "(:REFUSED " output) "~A" output)
             (is (search "(28450 99)" output) "the edited line:~%~A" output)
             (destructuring-bind (left right) (font-glyph font 28450)
               (let ((rows 0))
                 (dotimes (y 16)
                   (setf rows (logior (ash rows 16) (ash (ldb (byte 8 (* 8 (- 15 y))) left) 8)
                                      (ldb (byte 8 (* 8 (- 15 y))) right))))
                 (is (search (format nil "(:CANVAS (65 28450) (28450 66) ~D)" rows) output) "~D in:~%~A" rows output)))
             (is (every #'probe-file screens) "no screendump")
             (when (every #'probe-file screens)
               (let ((cells (screen-cells (first screens))) (han (font-glyph font 28450))
                     (space (font-glyph font 32)) (dash (font-glyph font 45)))
                 (flet ((row (row count) (mapcar (lambda (col) (aref cells row col)) (integer-range 0 count))))
                   (is (equal (glyphs codes) (row 1 (length (glyphs codes)))) "~{~A~%~}" (screen-lines (first screens)))
                   (let ((columns (array-dimension cells 1)))
                     (is (equal (append (mapcan (lambda (col) (declare (ignore col)) (copy-list dash)) (integer-range 1 columns)) space) (row 2 columns))))
                   (is (equal (append han (font-glyph font 66)) (row 3 3)) "the wide character that did not fit")
                   (is (equal (append (font-glyph font 88) space space) (row 4 3)) "its left half overwritten")
                   (is (equal (append space (font-glyph font 89) space) (row 5 3)) "its right half overwritten")
                   (is (equal (append (font-glyph font 23383) space) (row 6 3)) "overwritten one cell off")))
               (let ((typed (format nil "(map 'list #'char-code \"~Ac\")" (code-char 28450))))
                 (is (find typed (screen-lines (second screens)) :test #'search) "~{~A~%~}" (screen-lines (second screens)))
                 (is (find typed (screen-lines (third screens)) :test #'search) "~{~A~%~}" (screen-lines (third screens))))))
        (dolist (screen screens) (ignore-errors (delete-file screen)))))))

(test genesis-disk-image
  "D67, D68: a session on listener disk A saves itself as /data/djos.core on the data disk.  Listener
disk B, whose kernel differs, finds the image there (the UEFI stage searches every volume), starts the
kernel the image carries (A's) and hands it the image, which genesis boots instead of the initrd: what
the session defined is there, the compiler works and the listener mounts /data/ again.  Saved again
there, the image still carries A's kernel, so A boots it without a hand-over; so does an image-only
disk (BUILD-IMAGE-DISK!: that kernel and that image, nothing else; M8).  A \\djos.core that is
not an image is reported and the initrd boots as usual."
  (let* ((directory (merge-pathnames "djos-genesis-image-disk/" (uiop:temporary-directory)))
         (disk-a (build-genesis-disk! directory :name "djos-genesis-image-a"))
         ;; another kernel: thread 0's stack 12 MiB instead of 8
         (disk-b (build-genesis-disk! directory :name "djos-genesis-image-b"
                                                :kernel-options (list :stack-bytes (* 12 1024 1024))))
         (data (merge-pathnames (format nil "djos-data-~D.img" (random 1000000 (make-random-state t))) directory))
         (drive (list "-drive" (format nil "file=~A,if=none,format=raw,id=data" (namestring data))
                      "-device" "virtio-blk-pci,drive=data,disable-legacy=on"))
         (handover "DJOS: starting the image's own kernel"))
    (djos-disk-image:write-data-disk data :size-mib 256 :cluster-bytes 2048)
    (unwind-protect
         ;; each boot on ports of its own: Windows may still hold the last one's for a while
         (flet ((session (disk port lines)
                  "Run LINES on DISK with the shared image-bearing data drive attached."
                  (listener-session disk lines :port (djos-kernel::qemu-port port) :timeout 900 :qemu-arguments drive))
                (has (output s)
                  "Require marker S in this boot's transcript, reporting the tail on failure."
                  (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
                (lacks (output s)
                  "Reject marker S when this boot should not take the indicated path."
                  (is (not (search s output)) "unexpected ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
           (flet ((bytes (pathname)
                    "Read PATHNAME as octets to distinguish the two kernel disks."
                    (with-open-file (in pathname :element-type '(unsigned-byte 8))
                      (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))))
             (is (not (equalp (bytes disk-a) (bytes disk-b))) "the two disks' kernels are the same"))
           ;; 1. disk A: the session that saves itself
           (let ((output (session disk-a 45940 '("(defvar *saved-at* (list :saved (+ 40 2)))"
                                                 "(defun image-greeting (name) (format nil \"hello ~A from ~S\" name *saved-at*))"
                                                 "(defparameter *table* (let ((h (make-hash-table :test 'equal))) (setf (gethash \"key\" h) 'value) h))"
                                                 "(save-lisp-and-die \"/data/djos.core\")"))))
             (has output "DJOS: genesis: initrd of")
             (has output "DJOS: saved image /data/djos.core, "))
           ;; 2. disk B: its kernel starts the image's (A's), which boots the image; saved again there
           (let ((output (session disk-b 45944 '("(boot-timings)"
                                                 "(image-greeting \"you\")"
                                                 "(gethash \"key\" *table*)"
                                                 "(funcall (compile nil '(lambda (x) (* x 2))) 21)"
                                                 "(mapcar #'pathname-name (directory \"/data/*.*\"))"
                                                 "(defvar *second-boot* :yes)"
                                                 "(save-lisp-and-die \"/data/djos.core\")"))))
             (has output handover)
             (has output "DJOS: image staged, ")
             (has output "DJOS: genesis: image of ")
             (has output "DJOS: image started")
             (is (< 0 (or (first-prompt-seconds output) 0) 600) "an image's boot reports its own time")
             (has output "INSTALL-HEAP ")
             (has output "LISTENER-READY ")
             (lacks output "RESTORE-STACK ")
             (lacks output "DJOS: genesis: initrd of")
             (has output "\"hello you from (:SAVED 42)\"")
             (has output (format nil "VALUE~%T"))
             (has output (format nil "21)~%42"))
             (has output "at /data/")
             (has output "\"djos\")")                 ; OVMF may have written NvVars there too
             (has output "DJOS: saved image /data/djos.core, "))
           ;; 2b. an image-only disk (M8): that image and the kernel it carries, no initrd, no data disk
           (let* ((core (djos-disk-image:read-disk-file
                         (with-open-file (in data :element-type '(unsigned-byte 8))
                           (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))
                         "djos.core"))
                  (only (build-image-disk! core directory :name "djos-genesis-image-only"))
                  (output (listener-session only '("(list (image-greeting \"only\") *second-boot* (gethash \"key\" *table*))"
                                                   "(funcall (compile nil '(lambda (x) (* x 3))) 14)"
                                                   "(list :restored-zlib (djos-zlib:version) (cffi:close-foreign-library 'djos-zlib:libz))"
                                                   "(quit)")
                                            :port (djos-kernel::qemu-port 45956) :timeout 900)))
             (is (equalp (image-kernel core) (djos-disk-image:read-disk-file
                                              (with-open-file (in disk-a :element-type '(unsigned-byte 8))
                                                (let ((b (make-array (file-length in) :element-type '(unsigned-byte 8)))) (read-sequence b in) b))
                                              "EFI/BOOT/BOOTX64.EFI"))
                 "the image saved under the started kernel carries disk A's kernel")
             (is (equalp core (executable-image-core (djos-disk-image:read-disk-file
                                                      (file-octets only) "EFI/BOOT/BOOTX64.EFI")))
                 "the disk's only file carries the image")
             (has output "DJOS: the image is a section of this kernel's own file")
             (has output "DJOS: image staged, ")
             (lacks output "DJOS: warm bundle staged")
             (lacks output handover)
             (has output "DJOS: genesis: image of ")
             (lacks output "DJOS: genesis: initrd of")
             (has output "(\"hello only from (:SAVED 42)\" :YES VALUE)")
             (has output (format nil "14)~%42"))
             (has output "(:RESTORED-ZLIB \"1.3.1\" T)")
             (has output "DJOS: listener done"))
           ;; 3. disk A: the image saved under the started kernel carries A's kernel, so A boots it
           ;; itself
           (let ((output (session disk-a 45948 '("(list (image-greeting \"A\") *second-boot*)"
                                                 "(with-open-file (s \"/data/djos.core\" :direction :output :if-exists :supersede) (write-string \"not an image\" s))"
                                                 "(quit)"))))
             (has output "DJOS: image staged, ")
             (lacks output handover)
             (has output "DJOS: genesis: image of ")
             (lacks output "DJOS: genesis: initrd of")
             (has output "(\"hello A from (:SAVED 42)\" :YES)")
             (has output "DJOS: listener done"))
           ;; 4. a \djos.core that is not an image: B's own initrd boots
           (let ((output (session disk-b 45952 '("(+ 1 2)" "(quit)"))))
             (has output "DJOS: image staged, 12 bytes")
             (lacks output handover)
             (has output "DJOS: genesis: not booting the image staged from a volume: it is not an image")
             (has output "DJOS: genesis: initrd of")
             (has output (format nil "(+ 1 2)~%3"))
             (has output "DJOS: listener done")))
      (ignore-errors (delete-file data)))))

(test image-disk-on-target
  "D99, D100: a listener session writes a boot disk of itself onto a blank disk (SAVE-IMAGE-DISK:
FORMAT-BOOT-DISK's GPT and FAT32 ESP, then one file, BOOTX64.EFI, the executable image: the kernel's
PE file with the image as a section).  The host finds a valid GPT and that one file, the listener
disk's kernel with the image the host would have appended (EXECUTABLE-IMAGE).  Booted alone, the
kernel finds the image in itself: no initrd, the session's definitions back, the compiler working.
That boot saves an executable image over its own file, and the next boot starts from it."
  (let* ((directory (merge-pathnames "djos-image-disk-target/" (uiop:temporary-directory)))
         (listener-disk (build-genesis-disk! directory :name "djos-genesis-image-target"))
         (blank (merge-pathnames (format nil "djos-blank-~D.img" (random 1000000 (make-random-state t))) directory))
         ;; room for the executable image twice: the last boot saves a new one over its own file
         (sectors (* 192 2048))
         (in-itself "DJOS: the image is a section of this kernel's own file"))
    (with-open-file (out blank :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      ;; SECTORS sectors of zeros, but for old bytes where the FATs will be
      (file-position out (+ (* 512 2048) (* 512 40)))
      (write-sequence (make-array 4096 :element-type '(unsigned-byte 8) :initial-element #xA5) out)
      (file-position out (1- (* 512 sectors)))
      (write-byte 0 out))
    (flet ((has (output s)
             "Require S in the image-disk transcript and show recent output on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
           (lacks (output s)
             "Reject S in the transcript to check that the wrong boot path was not taken."
             (is (not (search s output)) "unexpected ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
           (boot (port lines)
             "Boot the guest-written disk alone and run LINES through the listener."
             (listener-session blank lines :port (djos-kernel::qemu-port port) :timeout 900)))
      (unwind-protect
           (let ((kernel (djos-disk-image:read-disk-file (file-octets listener-disk) "EFI/BOOT/BOOTX64.EFI")))
             ;; 1. the listener disk writes the boot disk onto the blank one
             (let ((output (listener-session listener-disk
                                             (list "(defvar *made-on* (list :target (* 6 7)))"
                                                   "(defun disk-greeting (name) (format nil \"~A from ~S\" name *made-on*))"
                                                   (format nil "(save-image-disk (find ~D (djos-system::block-devices) :key #'djos-system::block-device/sectors))" sectors))
                                             :port (djos-kernel::qemu-port 45958) :timeout 900
                                             :qemu-arguments (list "-drive" (format nil "file=~A,if=none,format=raw,id=blank" (namestring blank))
                                                                   "-device" "virtio-blk-pci,drive=blank,disable-legacy=on"))))
               (has output "DJOS: genesis: initrd of")
               (has output "at /image-disk/")
               (has output "DJOS: saved image /image-disk/EFI/BOOT/BOOTX64.EFI, "))
             (let* ((disk (file-octets blank))
                    (executable (djos-disk-image:read-disk-file disk "EFI/BOOT/BOOTX64.EFI"))
                    (core (and executable (executable-image-core executable))))
               (is (= (length disk) (* 512 sectors)))
               (is-true (djos-disk-image:gpt-valid? disk) "the target's GPT")
               (is (null (djos-disk-image:read-disk-file disk "djos.core")))
               (is-true core "BOOTX64.EFI carries an image")
               (when core
                 (is (equalp kernel (image-kernel core)) "the image's kernel is the listener disk's")
                 (is (equalp executable (executable-image kernel core)) "the target's executable is the host's")))
             ;; 2. the disk alone: the kernel boots the image in itself, which saves itself again there
             (let ((output (boot 45960 '("(disk-greeting \"hello\")"
                                         "(funcall (compile nil '(lambda (x) (+ x 1))) 41)"
                                         "(defvar *second* :again)"
                                         "(save-lisp-and-die \"/djos/EFI/BOOT/BOOTX64.EFI\" :executable t)"))))
               (has output in-itself)
               (has output "DJOS: image staged, ")
               (lacks output "DJOS: warm bundle staged")
               (lacks output "DJOS: starting the image's own kernel")
               (has output "DJOS: genesis: image of ")
               (lacks output "DJOS: genesis: initrd of")
               (has output "\"hello from (:TARGET 42)\"")
               (has output (format nil "41)~%42"))
               (has output "DJOS: saved image /djos/EFI/BOOT/BOOTX64.EFI, "))
             (let* ((executable (djos-disk-image:read-disk-file (file-octets blank) "EFI/BOOT/BOOTX64.EFI"))
                    (core (and executable (executable-image-core executable))))
               (is-true core)
               (when core (is (equalp executable (executable-image kernel core)) "saved again under the same kernel")))
             ;; 3. the executable that boot saved
             (let ((output (boot 45962 '("(list (disk-greeting \"third\") *second*)" "(quit)"))))
               (has output in-itself)
               (lacks output "DJOS: genesis: initrd of")
               (has output "(\"third from (:TARGET 42)\" :AGAIN)")
               (has output "DJOS: listener done")))
        (ignore-errors (delete-file blank))))))

;;; ---- M8's exit: save, reboot, restore elsewhere, run the suite

(defparameter *m8-driver*
  "(defun m8-defining-form-p (form)
  (and (consp form)
       (member (car form) '(defun defvar defparameter defconstant defmacro defstruct defclass defgeneric
                            defmethod deftype define-condition defsetf define-symbol-macro define-modify-macro
                            define-setf-expander define-compiler-macro define-method-combination defpackage))))
(defun m8-run-corpora (names)
  (let ((i 1) (eof (list :eof)))
    (dolist (name names)
      (with-open-file (s (format nil \"/data/m8-~A.lisp\" name) :external-format :utf-8)
        ;; Skip the host package declaration, as READ-TEST-FORMS does.
        (unless (equal (read s) '(in-package \"DJOS-CL-USER\"))
          (error \"Unexpected package declaration in corpus ~A\" name))
        (do ((form (read s nil eof) (read s nil eof))) ((eq form eof))
          (let ((f form) (n i))
            (if (m8-defining-form-p f)
                (djos-system::report-guarded n (lambda () (eval f) (list (let ((d (second f))) (if (consp d) (car d) d)))))
                (djos-system::report-guarded n (lambda () (multiple-value-list (eval f))))))
          (setq i (+ i 1)))))
    (format t \"DJOS: corpora done, ~D forms~%\" (- i 1))  ; REPORT-TEST-VALUES's newline ends the last line
    (- i 1)))
"
  "Loaded by the restored image in M8-EXIT: reads each corpus from the data disk and reports every
form's values as RUN-TARGET's forms do (CLC-TEST n ...), evaluated with EVAL as the listener and the
host's side (HOST-RESULT) evaluate them.")

(defun write-corpora-host-results (names file)
  "Write the ordered HOST-RESULT strings for corpora NAMES as a readable
UTF-8 list in FILE, replacing any previous contents.  Return the form count."
  (let ((results (mapcar #'host-result (apply #'append (mapcar #'read-test-forms names)))))
    (with-open-file (out file :direction :output :if-exists :supersede :external-format :utf-8)
      (with-standard-io-syntax (prin1 results out)))
    (length results)))

(defun corpora-host-results (names)
  "HOST-RESULT of every form of the corpora NAMES, computed in a fresh SBCL: in this one, earlier tests
(CORPORA) have already evaluated them in DJOS-CL-USER, so methods would be added twice and packages
made again."
  (let ((file (merge-pathnames (format nil "djos-host-results-~D.sexp" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (uiop:run-program
            (list (namestring sb-ext:*runtime-pathname*) "--dynamic-space-size" "4096" "--noinform" "--non-interactive"
                  "--eval" "(load (merge-pathnames \"quicklisp/setup.lisp\" (user-homedir-pathname)))"
                  "--eval" (with-standard-io-syntax
                             (format nil "(dolist (d '~S) (pushnew (pathname d) asdf:*central-registry* :test #'equal))"
                                     (mapcar (lambda (d) (namestring (eval d))) asdf:*central-registry*)))
                  "--eval" "(ql:quickload \"djos-clc/test\" :silent t)"
                  "--eval" (with-standard-io-syntax
                             (format nil "(djos-clc-test::write-corpora-host-results '~S ~S)" names (namestring file))))
            :output nil :error-output nil)
           (with-open-file (in file :external-format :utf-8)
             (with-standard-io-syntax (read in))))
      (ignore-errors (delete-file file)))))

(defun utf-8-output (output)
  "OUTPUT, a session's serial output read a byte per character, decoded as UTF-8."
  (sb-ext:octets-to-string (map '(vector (unsigned-byte 8)) (lambda (c) (min 255 (char-code c))) output)
                           :external-format '(:utf-8 :replacement #\?)))

(defun restore-moves (output)
  "The three integers of genesis's \"heap moved by\" line in OUTPUT (conses, vectors, code), or NIL."
  (let ((p (search "DJOS: genesis: heap moved by " output)))
    (when p
      (let ((numbers '()) (i (+ p 29)))
        (dotimes (k 3 (nreverse numbers))
          (multiple-value-bind (n end) (parse-integer output :start i :junk-allowed t)
            (push n numbers)
            (setf i (or (position-if (lambda (c) (or (digit-char-p c) (char= c #\-))) output :start (min (length output) (+ end 1)))
                        (length output)))))))))

(test usb-keyboard
  "D106, D109: the listener disk with an xHCI controller (qemu-xhci) holding a USB keyboard and a
mouse.  The listener starts USB and finds both; forms typed through QEMU's monitor (sendkey) reach the
listener through the USB keyboard's boot reports, Shift included, and the keyboard counts its reports.
Then the same with both behind a hub on root port 1 (keyboard on its port 2, mouse on port 1): the hub
is powered and its ports reset through hub class requests, the devices are addressed with their
route strings, and typing still arrives.  That machine has intel-iommu, which the listener turns on
(D112): the controller's DMA is translated, and no fault is recorded."
  (let* ((directory (merge-pathnames "djos-usb-keyboard/" (uiop:temporary-directory)))
         (image (build-genesis-disk! directory :name "djos-genesis-usb")))
    (flet ((session (port devices)
             "Boot with DEVICES and exercise keyboard input before querying the USB topology."
             (listener-session image
                               '((:keys "(* 6 7)")
                                 (:keys "(length \"Hello, USB\")")
                                 "(mapcar (lambda (d) (list (getf d :kind) (getf d :speed) (getf d :route) (plusp (or (getf d :reports) 0)))) (usb-devices))"
                                 "(list :faults (iommu-faults) (getf (iommu-status) :translating))"
                                 "(quit)")
                               :port (djos-kernel::qemu-port port) :timeout 300
                               :qemu-arguments (list* "-device" "qemu-xhci,id=xhci" devices)))
           (has (output s)
             "Require S in the USB session transcript and show recent output on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))
           (report (output)
             "Print the first USB discovery line from OUTPUT when one was reported."
             (let ((p (search "DJOS: USB: " output)))
               (when p (format t "~&; ~A~%" (subseq output p (position #\Newline output :start p)))))))
      (let ((output (session 45970 '("-device" "usb-kbd,bus=xhci.0" "-device" "usb-mouse,bus=xhci.0"))))
        (has output "DJOS: USB: xHCI at ")
        (has output "2 devices; KEYBOARD; MOUSE")
        (has output (format nil "~%42"))
        (has output (format nil "~%10"))
        (has output "((:KEYBOARD :HIGH 0 T) (:MOUSE :HIGH 0 NIL))")         ; QEMU attaches both at high speed
        (has output "(:FAULTS NIL NIL)")                                     ; no VT-d: no IOMMU, silently
        (is (not (search "DJOS: IOMMU" output)))
        (has output "listener done")
        (report output))
      ;; D112: behind VT-d too, which the listener turns on, so the controller's DMA is translated
      (let ((output (session 45972 '("-device" "intel-iommu,intremap=off" "-device" "usb-hub,bus=xhci.0,port=1"
                               "-device" "usb-mouse,bus=xhci.0,port=1.1" "-device" "usb-kbd,bus=xhci.0,port=1.2"))))
        (has output "3 devices; HUB; MOUSE; KEYBOARD")
        (has output (format nil "~%42"))
        (has output (format nil "~%10"))
        (has output "((:HUB :FULL 0 NIL) (:MOUSE :FULL 1 NIL) (:KEYBOARD :FULL 2 T))")
        (has output "DJOS: IOMMU: 1 VT-d unit")
        (has output "(:FAULTS NIL T)")
        (has output "listener done")
        (report output)))))

(test m8-exit
  "M8's exit (STRATEGY.md 3): save, reboot, restore, run the test suite, the image restored elsewhere.
A listener session on 2 GiB saves an executable image (D100) on the data disk.  That one file, alone
on a disk, boots on 2 GiB, then on 1.5 GiB, where the arena (from ARENA_BASE to the end of its
memory region) is smaller, so generation 3 and with it the installed heap lie elsewhere: genesis
reports the heap's moves, which differ.  ARENA_BASE itself is a constant compiled into every unit
(NIL, T and static space lie just below it).  The second restored system loads a driver from the data
disk and runs every corpus of *CORPORA* with EVAL, as the listener evaluates; each form's printed
values must be SBCL's (HOST-RESULT, in a fresh SBCL: CORPORA-HOST-RESULTS)."
  (let* ((directory (merge-pathnames "djos-m8-exit/" (uiop:temporary-directory)))
         (listener-disk (build-genesis-disk! directory :name "djos-genesis-m8"))
         (image-disk (merge-pathnames "djos-m8-image.img" directory))
         (data (merge-pathnames (format nil "djos-m8-data-~D.img" (random 1000000 (make-random-state t))) directory))
         (drive (list "-drive" (format nil "file=~A,if=none,format=raw,id=data" (namestring data))
                      "-device" "virtio-blk-pci,drive=data,disable-legacy=on"))
         (in-itself "DJOS: the image is a section of this kernel's own file"))
    (djos-disk-image:write-data-disk
     data :size-mib 512 :cluster-bytes 4096      ; the root directory is one cluster, for all the corpora
          :files (cons (cons "m8-driver.lisp" (map '(vector (unsigned-byte 8)) #'char-code *m8-driver*))
                       (mapcar (lambda (name)
                                 (cons (format nil "m8-~A.lisp" name)
                                       (file-octets (asdf:system-relative-pathname "djos-clc" (format nil "clc-tests/~A.lisp" name)))))
                               *corpora*)))
    (flet ((has (output s)
             "Require marker S in the saved-image session transcript."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000)))))
           (lacks (output s)
             "Fail if S appears in the transcript, including the last output for diagnosis."
             (is (not (search s output)) "unexpected ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (unwind-protect
           (progn
             ;; 1. save
             (let ((output (listener-session listener-disk '("(defvar *m8-saved* (list :saved-at (* 2 1024)))"
                                                             "(save-lisp-and-die \"/data/djos.efi\" :executable t)")
                                             :port (djos-kernel::qemu-port 45964) :timeout 900 :memory 2048
                                             :qemu-arguments drive)))
               (has output "DJOS: genesis: initrd of")
               (has output "DJOS: saved image /data/djos.efi, "))
             ;; 2. a disk holding only that file
             (let ((executable (djos-disk-image:read-disk-file (file-octets data) "djos.efi")))
               (is-true (and executable (executable-image-core executable)) "djos.efi is an executable image")
               (djos-disk-image:write-disk-image image-disk (list (cons "EFI/BOOT/BOOTX64.EFI" executable))
                                                 :size-mib (max 64 (+ 16 (ceiling (* 11/10 (length executable)) (* 1024 1024))))))
             ;; 3. restored on 2 GiB, as saved, and 4. on 1.5 GiB, where it runs the corpora
             (let* ((same (listener-session image-disk '("*m8-saved*" "(quit)")
                                            :port (djos-kernel::qemu-port 45966) :timeout 900 :memory 2048))
                    (forms (apply #'append (mapcar #'read-test-forms *corpora*)))
                    (hosts (corpora-host-results *corpora*))
                    (output (listener-session image-disk
                                              (list "*m8-saved*"
                                                    "(load \"/data/m8-driver.lisp\")"
                                                    (let ((*print-length* nil) (*print-level* nil) (*print-pretty* nil))
                                                      (format nil "(m8-run-corpora '~S)" *corpora*))
                                                    "(quit)")
                                              :port (djos-kernel::qemu-port 45968) :timeout 2400 :memory 1536
                                              :qemu-arguments drive))
                    (decoded (utf-8-output output))
                    (same-moves (restore-moves same))
                    (moves (restore-moves output)))
               (format t "~&M8-EXIT heap and code moves (conses vectors code): ~S on 2 GiB, ~S on 1.5 GiB~%" same-moves moves)
               (dolist (o (list same output))
                 (has o in-itself)
                 (lacks o "DJOS: genesis: initrd of")
                 (has o "(:SAVED-AT 2048)")
                 (has o "DJOS: listener done"))
               (is (and same-moves moves (every #'integerp same-moves) (every #'integerp moves))
                   "no moves reported:~%~A~%~A" same-moves moves)
               (is (and moves (or (/= 0 (first moves)) (/= 0 (second moves)))) "the heap did not move on 1.5 GiB: ~S" moves)
               (is (not (equal (subseq same-moves 0 2) (subseq moves 0 2)))
                   "the heap landed where it did on 2 GiB: ~S ~S" same-moves moves)
               (has output (format nil "DJOS: corpora done, ~D forms" (length forms)))
               (is (= (length forms) (length hosts)) "the fresh SBCL gave ~D results for ~D forms" (length hosts) (length forms))
               (let ((results (target-results decoded)) (differences 0))
                 (let next ((fs forms) (hs hosts) (i 1))
                   (when fs
                     (let ((host (first hs)) (target (gethash i results)))
                       (unless (equal host target)
                         (incf differences)
                         (let ((*package* (find-package "DJOS-CL-USER")))
                           (fail "form ~D: ~S~%  host:   ~A~%  target: ~A" i (first fs) host target))))
                     (next (rest fs) (rest hs) (1+ i))))
                 (is (zerop differences) "~D of ~D forms differ" differences (length forms))
                 (pass "~D corpus forms in the restored image" (length forms)))))
        (ignore-errors (delete-file data))))))

;;; ---- the self-host disk: no input at all

(defun boot-disk-unattended (image &key (timeout 3600) (memory 16384) (expect "DJOS: compiled code returned"))
  "Boots the raw disk IMAGE in QEMU with nothing attached but the disk and the serial port, written to
a file; returns the serial output once EXPECT (or a fatal message) shows up or TIMEOUT seconds pass."
  (let* ((serial (merge-pathnames (format nil "djos-unattended-~D.txt" (get-universal-time)) (uiop:temporary-directory)))
         (process (start-qemu memory
                              (list "-drive" (format nil "file=~A,format=raw" (namestring image))
                                    "-serial" (format nil "file:~A" (namestring serial))))))
    (unwind-protect
         (dotimes (poll (* 4 timeout))
           (when (let ((s (read-file-string serial)))
                   (or (search expect s)
                       ;; a genesis failure; "initrd of" is the line every boot prints
                       (let ((p (search "DJOS: genesis: " s :from-end t)))
                         (and p (not (eql (search "initrd of " s :start2 p) (+ p 15)))))
                       (search "Unhandled " s)
                       (search "arena exhausted" s) (search "halted" s) (search "CLC error" s)))
             (return))
           (unless (sb-ext:process-alive-p process)
             (return))
           (sleep 0.25))
      (stop-qemu process))
    (sleep 0.3)
    (prog1 (remove #\Return (read-file-string serial))
      (ignore-errors (delete-file serial)))))

(in-suite clc-selfhost)

(defparameter *selfhost-disk-check-script*
  "(cold-boot)
(load-warm-modules)
(compile-file \"/src/compiler.lisp\" :output-file \"/tmp/c1.fasl\")
(let* ((f (find \"/warm/compiler.fasl\" (djos-system::initrd-files) :key #'first :test #'string=))
       (booted (djos-system::%memory-bytes (second f) (third f)))
       (m (mismatch booted (djos-system::file-bytes \"/tmp/c1.fasl\"))))
  (format t \"~&STAGE 1 ~:[EQUALS~;DIFFERS FROM~] THE HOST'S COMPILER FASL ~S~%\" m m))
(fasload \"/tmp/c1.fasl\")
(compile-file \"/src/compiler.lisp\" :output-file \"/tmp/c2.fasl\")
(assert (fasl-binary-equal \"/tmp/c1.fasl\" \"/tmp/c2.fasl\"))
(format t \"~%*** DJOS IS FULLY SELF-HOSTING ***~%\")
"
  "*FIXED-POINT-SCRIPT* with one more check: stage 1, compiled on the target, is the FASL of the
compiler the host built (D48), which the disk booted from.")

(test genesis-disk-fixed-point
  "The self-host disk, once written, needs nothing from the host: booted with no input, genesis loads
the runtime and the compiler from the disk; the target compiles the compiler to the bytes of the
host's FASL (D48), loads it and compiles it again to the same bytes."
  (let* ((image (build-genesis-disk! (merge-pathnames "djos-genesis-disk/" (uiop:temporary-directory))
                                     :name "djos-genesis-selfhost" :selfhost *selfhost-disk-check-script*))
         (output (boot-disk-unattended image :timeout 5400)))
    (is (search "DJOS: fasloaded /warm/compiler.fasl" output))
    (is (search "STAGE 1 EQUALS THE HOST'S COMPILER FASL" output) "~A" (subseq output (max 0 (- (length output) 3000))))
    (is (search "*** DJOS IS FULLY SELF-HOSTING ***" output) "~A" (subseq output (max 0 (- (length output) 3000))))))

;;; ---- the bootstrap fixpoint (M7, D48): the target writes the disk it booted from

(defun disk-chunk-crcs (disk)
  "The CRC-32 of each MiB of DISK, the digest DISK-FIXED-POINT compares."
  (do ((start 0 (+ start (* 1024 1024)))
       (crcs '() (cons (djos-disk-image::crc32 disk start (min (length disk) (+ start (* 1024 1024)))) crcs)))
      ((>= start (length disk)) (nreverse crcs))))

(defparameter *disk-fixed-point-mib* 128
  "The self-host disk's size in MiB, on both sides of DISK-FIXED-POINT (64 until its files outgrew it).")

(defparameter *disk-build-script*
  (format nil "(cold-boot)
(load-warm-modules)
(defun booted-file (name)
  (let ((f (find name (djos-system::initrd-files) :key #'first :test #'string=)))
    (djos-system::%memory-bytes (second f) (third f))))
(dolist (file '~S)
  (format t \"~~&DISK-BUILD compiling ~~A~~%\" file)
  (let ((out (format nil \"/tmp/~~A.fasl\" (pathname-name file))))
    (compile-file (format nil \"/src/kernel/~~A\" file) :output-file out)
    (fasload out)
    (delete-file out)))
(format t \"~~&DISK-BUILD assembling the kernel~~%\")
(defvar *kernel*
  (djos-clc::asm-pe-bytes
   (djos-kernel::kernel-program :bundle (djos-clc::fasl-bundle (list (booted-file \"/src/genesis.obj\")))
                                :warm :esp :dma-pool-bytes ~D)
   :entry :efi-main :subsystem :efi-application))
(format t \"~~&DISK-BUILD kernel ~~D bytes~~%DISK-BUILD writing the initrd~~%\" (length *kernel*))
(defvar *initrd*
  (multiple-value-bind (base length) (djos-system::staged-bundle)
    (declare (ignore base))
    (multiple-value-bind (out put) (djos-clc::octet-writer length)
      (djos-clc::write-initrd
       (mapcar (lambda (file)
                 (let ((address (second file)) (size (third file)))
                   (cons (first file) (lambda () (djos-system::%memory-bytes address size)))))
               (djos-system::initrd-files))
       put)
      out)))
(format t \"~~&DISK-BUILD initrd ~~D bytes~~%DISK-BUILD compiling disk-image.lisp~~%\" (length *initrd*))
(compile-file \"/src/disk-image.lisp\" :output-file \"/tmp/disk-image.fasl\")
(fasload \"/tmp/disk-image.fasl\")
(format t \"~~&DISK-BUILD writing the disk~~%\")
(let ((disk (djos-disk-image:make-disk-image (list (cons \"EFI/BOOT/BOOTX64.EFI\" *kernel*)
                                                   (cons \"warm.bundle\" *initrd*))
                                             :size-mib ~D)))
  (format t \"~~&DISK-BUILD disk ~~D bytes~~%\" (length disk))
  (do ((start 0 (+ start (* 1024 1024)))
       (index 0 (1+ index)))
      ((>= start (length disk)))
    ;; the runtime's CRC-32 (the kernel's routine, native on an octet vector), the same function as
    ;; disk-image.lisp's portable one, which the host's side uses
    (format t \"~~&DISK-BUILD crc ~~D ~~D~~%\" index
            (djos-system::crc32 disk start (min (length disk) (+ start (* 1024 1024)))))))
(format t \"~~&DISK-BUILD DONE~~%\")
" *kernel-source-files* *genesis-dma-pool-bytes* *disk-fixed-point-mib*)
  "Builds, on the target, the self-host disk it booted from: the kernel compiled and assembled there,
the initrd written again from its files, and the GPT/FAT32 image by disk-image.lisp; prints the
CRC-32 of each MiB.")

(test disk-fixed-point
  "Check the bootstrap fixed point (M7, D48).  The unattended guest compiles
the kernel and disk writer and rebuilds its boot disk in memory.  Compare
the length and CRC-32 of each MiB with the host disk as it was before boot."
  (flet ((source (file)
           "Read a system-relative source FILE for the initrd, removing carriage returns."
           (remove #\Return (uiop:read-file-string (asdf:system-relative-pathname "djos-clc" file)))))
    (let* ((image (build-genesis-disk!
                   (merge-pathnames "djos-disk-fixed-point/" (uiop:temporary-directory))
                   :name "djos-disk-fixed-point" :image-mib *disk-fixed-point-mib* :selfhost *disk-build-script*
                   :extra-files (list* (cons "/src/genesis.obj" (split-runtime))
                                       (cons "/src/disk-image.lisp" (source "disk-image.lisp"))
                                       (mapcar (lambda (file) (cons (format nil "/src/kernel/~A" file) (source file)))
                                               *kernel-source-files*))))
           (disk (with-open-file (in image :element-type '(unsigned-byte 8))
                   (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8))))
                     (read-sequence bytes in)
                     bytes)))
           (output (boot-disk-unattended image :timeout 5400 :expect "DISK-BUILD DONE")))
      (is (search (format nil "DISK-BUILD disk ~D bytes" (length disk)) output)
          "~A" (subseq output (max 0 (- (length output) 3000))))
      (let ((differing (let next ((crcs (disk-chunk-crcs disk)) (index 0) (differing '()))
                         (cond ((null crcs) (nreverse differing))
                               ((search (format nil "DISK-BUILD crc ~D ~D~%" index (first crcs)) output)
                                (next (rest crcs) (1+ index) differing))
                               (t (next (rest crcs) (1+ index) (cons index differing)))))))
        (is (null differing) "The MiBs ~S differ." differing)))))
