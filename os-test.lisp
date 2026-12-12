;;; -*- mode: lisp; -*-
;;; Tests of the bootable OS.  Suite OS runs on the host: the disk image is read back through the
;;; on-disk structures, and the console tables are checked.  Suite OS-QEMU boots build products in
;;; QEMU/OVMF from the raw disk image (no fat: directory): a session over the serial port, the PS/2
;;; keyboard typed through the QEMU monitor with the framebuffer read back by matching the font's glyphs
;;; against a screendump, and power-off.

(defpackage "DJOS-OS-TEST"
  (:use "COMMON-LISP" "FIVEAM")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-OS-TEST")

(def-suite os :description "Host checks of the bootable OS image")
(def-suite os-qemu :description "The bootable OS image under QEMU/OVMF")

(defun scratch-directory (name)
  (merge-pathnames (format nil "djos-os-~A-~D/" name (random 1000000 (make-random-state t)))
                   (uiop:temporary-directory)))

(defun octets (string) (map '(vector (unsigned-byte 8)) #'char-code string))

(defun remove-directory (directory)
  "Deletes DIRECTORY, retrying for a while: on Windows a QEMU that was just killed can hold its
files a little longer.  Leftovers are not a test failure."
  (loop repeat 20
        until (ignore-errors (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore) t)
        do (sleep 0.5)))

(defun read-octets (pathname)
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))

;;; ---------------------------------------------------------------------------------------------
(in-suite os)

(test disk-image-round-trip
  ;; nested directories, an empty file and a file spanning many clusters come back byte for byte
  (let* ((big (let ((v (make-array 70000 :element-type '(unsigned-byte 8))))
                (dotimes (i (length v) v) (setf (aref v i) (mod (* i 7) 251)))))
         (files (list (cons "EFI/BOOT/BOOTX64.EFI" big)
                      (cons "EFI/BOOT/README.TXT" (octets "hello"))
                      (cons "EMPTY" (octets ""))
                      (cons "A/B/C/DEEP.BIN" (octets "deep"))))
         (disk (djos-disk-image:make-disk-image files :size-mib 48)))
    (is (= (* 48 1024 1024) (length disk)))
    (is-true (djos-disk-image:gpt-valid? disk))
    (dolist (file files)
      (is (equalp (cdr file) (djos-disk-image:read-disk-file disk (car file))) "~A" (car file)))
    (is (null (djos-disk-image:read-disk-file disk "EFI/BOOT/MISSING.EFI")))
    (is (null (djos-disk-image:read-disk-file disk "EMPTY/X")) "a file is not a directory")))

(test disk-image-structures
  (let* ((disk (djos-disk-image:make-disk-image (list (cons "X.TXT" (octets "x")))))
         (base (* djos-disk-image:+esp-first-lba+ djos-disk-image:+sector-bytes+))
         (geometry (djos-disk-image:esp-geometry (floor (length disk) 512))))
    ;; FAT32 by the cluster-count rule, with the signatures firmware checks
    (is (>= (getf geometry :clusters) 65525))
    (is (equalp #(#x55 #xAA) (subseq disk (+ base 510) (+ base 512))))
    (is (string= "FAT32   " (map 'string #'code-char (subseq disk (+ base 82) (+ base 90)))))
    (is (= #xEE (aref disk 450)) "protective MBR")
    ;; the ESP type GUID C12A7328-F81F-11D2-BA4B-00A0C93EC93B, mixed-endian, in the first entry
    (is (equalp #(#x28 #x73 #x2A #xC1 #x1F #xF8 #xD2 #x11 #xBA #x4B #x00 #xA0 #xC9 #x3E #xC9 #x3B)
                (subseq disk 1024 1040)))
    ;; reproducible, and every CRC is checked
    (is (equalp disk (djos-disk-image:make-disk-image (list (cons "X.TXT" (octets "x"))))))
    (setf (aref disk 1030) (logxor (aref disk 1030) 1))
    (is-false (djos-disk-image:gpt-valid? disk) "a flipped partition-entry bit fails the CRC")))

(test disk-image-long-names
  ;; a name that is not an upper-case 8.3 name (warm.bundle on the cold image's ESP) gets long-name
  ;; entries before an alias BASE~N.EXT, in subdirectories too; the reader finds it by either name
  (let* ((files (list (cons "warm.bundle" (octets "warm"))
                      (cons "EFI/BOOT/BOOTX64.EFI" (octets "efi"))
                      (cons "EFI/a much longer file name.text" (octets "long"))
                      (cons "TOOLONGNAME.TXT" (octets "x"))))
         (disk (djos-disk-image:make-disk-image files :size-mib 48)))
    (dolist (file files)
      (is (equalp (cdr file) (djos-disk-image:read-disk-file disk (car file))) "~A" (car file)))
    (is (equalp (octets "warm") (djos-disk-image:read-disk-file disk "WARM.BUNDLE")) "long names ignore case")
    (is (equalp (octets "warm") (djos-disk-image:read-disk-file disk "WARM~1.BUN")) "the alias")
    (is (equalp (octets "x") (djos-disk-image:read-disk-file disk "TOOLON~2.TXT")))
    (is (equalp (octets "long") (djos-disk-image:read-disk-file disk "EFI/AMUCHL~1.TEX")))
    ;; the root: label, then warm.bundle's one long-name entry (ordinal 1, last) and its alias
    (let ((root (+ (* djos-disk-image:+esp-first-lba+ 512)
                   (* 512 (getf (djos-disk-image:esp-geometry (floor (length disk) 512)) :data-sector)))))
      (is (= #x41 (aref disk (+ root 32))))
      (is (= #x0F (aref disk (+ root 32 11))))
      (is (string= "WARM~1  BUN" (map 'string #'code-char (subseq disk (+ root 64) (+ root 75))))))))

(test disk-image-rejects-bad-input
  (signals error (djos-disk-image:make-disk-image (list (cons "X" #()) (cons "X" #()))))
  (signals error (djos-disk-image:make-disk-image (list (cons "a.bundle" #()) (cons "A.BUNDLE" #())))
    "names that differ only in case")
  (signals error (djos-disk-image:make-disk-image '() :size-mib 16) "too small for FAT32"))

(test crc32c-check-values
  ;; the standard check value of CRC-32C, and the iSCSI (RFC 3720 B.4) vector of 32 zero bytes
  (is (= #xE3069283 (djos-disk-image:crc32c (octets "123456789"))))
  (is (= #x8A9136AA (djos-disk-image:crc32c (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0)))))

(test vhdx-round-trip
  ;; blocks with data are stored, all-zero blocks are left out, and the reader restores the disk
  (let ((disk (make-array (* 6 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0)))
    (setf (aref disk 0) 1                                     ; block 0
          (aref disk (1- (* 3 1024 1024))) 2                  ; last byte of block 2
          (aref disk (* 5 1024 1024)) 3)                      ; block 5
    (let ((file (djos-disk-image:make-vhdx disk)))
      (is (= (* (+ 4 3) 1024 1024) (length file)) "4 MiB of metadata plus 3 payload blocks")
      (is (equalp (djos-disk-image:read-vhdx file) disk))
      (is (string= "vhdxfile" (map 'string #'code-char (subseq file 0 8))))
      ;; damage the current header (header 2, at 128 KiB): its checksum no longer matches
      (let ((bad (copy-seq file)))
        (incf (aref bad (+ (* 128 1024) 100)))
        (signals error (djos-disk-image:read-vhdx bad))))
    (signals error (djos-disk-image:make-vhdx (make-array 1000 :element-type '(unsigned-byte 8) :initial-element 0)))))

(test keymap-tables
  (let ((normal (djos-kernel::keymap-bytes nil))
        (shifted (djos-kernel::keymap-bytes t)))
    (is (= 128 (length normal) (length shifted)))
    (loop for (code plain shift) in '((#x1E #\a #\A) (#x02 #\1 #\!) (#x0A #\9 #\() (#x0B #\0 #\))
                                      (#x0D #\= #\+) (#x28 #\' #\") (#x2B #\\ #\|) (#x35 #\/ #\?))
          do (is (= (char-code plain) (nth code normal)))
             (is (= (char-code shift) (nth code shifted))))
    (is (= 13 (nth #x1C normal)) "Enter")
    (is (= 8 (nth #x0E normal)) "Backspace")
    (is (= 0 (nth #x2A normal)) "Shift is not a character")))

(test keymap-lisp-dvorak
  "The modified Dvorak layout (D84): Dvorak's letters and punctuation, with ( ) unshifted and [ ]
shifted on the two keys right of L, where Dvorak has / = and ? +; / = and ? + on the top row in
place of Dvorak's [ ] and { }, and { } on shift-9 and shift-0."
  (let ((normal (djos-kernel::keymap-bytes nil :lisp-dvorak))
        (shifted (djos-kernel::keymap-bytes t :lisp-dvorak)))
    (is (= 128 (length normal) (length shifted)))
    (loop for (code plain shift) in '((#x0A #\9 #\{) (#x0B #\0 #\}) (#x0C #\/ #\?) (#x0D #\= #\+)
                                      (#x1A #\( #\[) (#x1B #\) #\]) (#x10 #\' #\") (#x13 #\p #\P)
                                      (#x1E #\a #\A) (#x1F #\o #\O) (#x26 #\n #\N) (#x28 #\- #\_)
                                      (#x2C #\; #\:) (#x2D #\q #\Q) (#x35 #\z #\Z))
          do (is (= (char-code plain) (nth code normal)) "~X unshifted" code)
             (is (= (char-code shift) (nth code shifted)) "~X shifted" code))
    ;; every character of the US layout is on some key, once
    (let ((qwerty (append (djos-kernel::keymap-bytes nil) (djos-kernel::keymap-bytes t)))
          (dvorak (append normal shifted)))
      (is (equal (sort (remove 0 (copy-list qwerty)) #'<) (sort (remove 0 (copy-list dvorak)) #'<))))
    (is (= 0 (djos-kernel::keyboard-layout-index :qwerty)))
    (is (= 1 (djos-kernel::keyboard-layout-index :lisp-dvorak)))))

(test font-covers-ascii
  (is (= (* 16 (1+ (- djos-font:+last-glyph+ djos-font:+first-glyph+))) (length djos-font:*glyphs*)))
  (is (every #'zerop (subseq djos-font:*glyphs* 0 16)) "space is blank")
  (is (notevery #'zerop (subseq djos-font:*glyphs* (* 16 (- (char-code #\A) 32)) (* 16 (- (char-code #\B) 32))))))

(test os-image-builds
  ;; the image holds the same boot kernel as the esp/ tree, plus STARTUP.NSH
  (let ((directory (scratch-directory "build")))
    (unwind-protect
         (multiple-value-bind (image efi vhdx) (djos-os:build-os! directory)
           (let ((disk (read-octets image))
                 (kernel (read-octets efi)))
             (is-true (djos-disk-image:gpt-valid? disk))
             (is (equalp disk (djos-disk-image:read-vhdx (read-octets vhdx))) "the VHDX holds the same disk")
             (is (equalp kernel (djos-disk-image:read-disk-file disk "EFI/BOOT/BOOTX64.EFI")))
             (is (equalp #(#x4D #x5A) (subseq kernel 0 2)) "a PE image")
             (is (search (octets "BOOTX64.EFI") (djos-disk-image:read-disk-file disk "STARTUP.NSH")))))
      (remove-directory directory))))

;;; ---------------------------------------------------------------------------------------------
;;; A QEMU session: the serial port and the monitor over TCP (file character devices cannot take
;;; input on Windows), the guest booted from the raw disk image.

(defstruct (session (:constructor %make-session))
  (process nil :read-only t)
  (serial nil :read-only t)
  (monitor nil :read-only t)
  (text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0) :read-only t))

(defparameter *serial-port* (djos-kernel::qemu-port 45931))
(defparameter *monitor-port* (djos-kernel::qemu-port 45932))

(defun connect (port)
  (require :sb-bsd-sockets)
  (let ((socket (make-instance (find-symbol "INET-SOCKET" "SB-BSD-SOCKETS") :type :stream :protocol :tcp)))
    (loop repeat 80
          do (handler-case
                 (progn (funcall (find-symbol "SOCKET-CONNECT" "SB-BSD-SOCKETS") socket #(127 0 0 1) port)
                        (return))
               (error () (sleep 0.25))))
    (funcall (find-symbol "SOCKET-MAKE-STREAM" "SB-BSD-SOCKETS") socket
             :input t :output t :buffering :none :external-format :latin-1)))

(defun start-session (image &key (machine "q35") (memory-mib 512) data-disk)
  (let ((process (sb-ext:run-program
                  djos-os:*qemu*
                  (djos-os:qemu-arguments image :memory-mib memory-mib :display nil :machine machine
                                                :data-disk data-disk
                                                :serial (format nil "tcp:127.0.0.1:~D,server=on,wait=on" *serial-port*)
                                                :monitor (format nil "tcp:127.0.0.1:~D,server=on,wait=off" *monitor-port*))
                  :wait nil :output nil :error nil)))
    (%make-session :process process :serial (connect *serial-port*) :monitor (connect *monitor-port*))))

(defun session-alive? (session) (sb-ext:process-alive-p (session-process session)))

(defun read-until (session expect &key (timeout 30) (start 0))
  "Collects serial output until EXPECT appears after position START (or the guest stops); returns
the position just after it, or NIL."
  (let ((deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second)))
        (text (session-text session)))
    (loop
      (let ((found (search expect text :start2 start)))
        (when found (return (+ found (length expect)))))
      (when (> (get-internal-real-time) deadline) (return nil))
      (let ((c (handler-case (read-char-no-hang (session-serial session) nil :eof)
                 (error () :eof))))
        (cond ((eq c :eof) (return (let ((found (search expect text :start2 start)))
                                     (and found (+ found (length expect))))))
              ((null c) (sleep 0.02))
              (t (vector-push-extend c text)))))))

(defun send-line (session line)
  "Types LINE and a carriage return on the serial port, as a terminal would."
  (let ((stream (session-serial session)))
    (write-string line stream)
    (write-char (code-char 13) stream)
    (finish-output stream)))

(defun monitor-command (session command)
  (ignore-errors
   (let ((stream (session-monitor session)))
     (write-line command stream)
     (finish-output stream)
     (sleep 0.3)
     (loop while (read-char-no-hang stream nil nil)))))

(defun wait-for-exit (session timeout)
  (loop repeat (* 10 timeout)
        while (session-alive? session)
        do (read-until session (string (code-char 0)) :timeout 0.1))
  (not (session-alive? session)))

(defun end-session (session)
  (ignore-errors (close (session-serial session)))
  (ignore-errors (close (session-monitor session)))
  (when (session-alive? session) (sb-ext:process-kill (session-process session) 9))
  (sb-ext:process-wait (session-process session)))

(defmacro with-os-session ((session image &rest options) &body body)
  `(let ((,session (start-session ,image ,@options)))
     (unwind-protect (progn ,@body) (end-session ,session))))

(defun build-image (name)
  (let ((directory (scratch-directory name)))
    (values (djos-os:build-os! directory) directory)))

(defun exchange (session line &key (timeout 30))
  "Sends LINE at the next prompt and returns the output up to the following prompt."
  (let ((start (length (session-text session))))
    (send-line session line)
    (let ((end (read-until session "DJOS> " :timeout timeout :start start)))
      (and end (subseq (session-text session) start end)))))

;;; Keys for the QEMU monitor's sendkey, and the screen read back through the font

(defun key-name (char)
  (let ((named '((#\Space . "spc") (#\( . "shift-9") (#\) . "shift-0") (#\+ . "shift-equal")
                 (#\* . "shift-8") (#\- . "minus") (#\= . "equal") (#\' . "apostrophe")
                 (#\" . "shift-apostrophe") (#\. . "dot") (#\/ . "slash") (#\; . "semicolon")
                 (#\Newline . "ret"))))
    (cond ((cdr (assoc char named)))
          ((lower-case-p char) (string char))
          ((upper-case-p char) (format nil "shift-~(~C~)" char))
          ((digit-char-p char) (string char))
          (t (error "No key for ~S" char)))))

(defun type-keys (session text)
  (loop for c across text do (monitor-command session (format nil "sendkey ~A" (key-name c)))))

(defun read-ppm (pathname)
  "Width, height and RGB octets of a binary PPM (P6) with maxval 255."
  (let* ((bytes (read-octets pathname))
         (position 0))
    (flet ((token ()
             (loop while (member (aref bytes position) '(9 10 13 32)) do (incf position))
             (let ((start position))
               (loop until (member (aref bytes position) '(9 10 13 32)) do (incf position))
               (map 'string #'code-char (subseq bytes start position)))))
      (assert (string= (token) "P6"))
      (let ((width (parse-integer (token))) (height (parse-integer (token))))
        (assert (string= (token) "255"))
        (values width height (subseq bytes (1+ position)))))))

(defun screen-lines (pathname)
  "The text on a screendump of the console: each 8x16 cell whose lit pixels match a glyph of the
console font exactly (cells in inverse video, like the cursor, read as spaces)."
  (multiple-value-bind (width height rgb) (read-ppm pathname)
    (let ((glyphs (make-hash-table :test #'equalp)))
      (loop for code from djos-font:+first-glyph+ to djos-font:+last-glyph+
            for start = (* 16 (- code djos-font:+first-glyph+))
            do (setf (gethash (subseq djos-font:*glyphs* start (+ start 16)) glyphs) (code-char code)))
      (loop for row below (floor height 16)
            collect (string-right-trim
                     " "
                     (coerce (loop for col below (floor width 8)
                                   collect (let ((cell (make-array 16 :element-type '(unsigned-byte 8))))
                                             (dotimes (y 16)
                                               (dotimes (x 8)
                                                 (when (> (aref rgb (* 3 (+ (* (+ (* row 16) y) width) (* col 8) x))) 128)
                                                   (setf (aref cell y) (logior (aref cell y) (ash #x80 (- x)))))))
                                             (gethash cell glyphs #\Space)))
                             'string))))))

(defun screendump-lines (session directory)
  (let ((ppm (merge-pathnames "screen.ppm" directory)))
    (ignore-errors (delete-file ppm))
    (monitor-command session (format nil "screendump ~A" (substitute #\/ #\\ (namestring ppm))))
    (loop repeat 50 until (probe-file ppm) do (sleep 0.1))
    (sleep 0.5)
    (screen-lines ppm)))

;;; ---------------------------------------------------------------------------------------------
(in-suite os-qemu)

(test os-session-over-serial
  (multiple-value-bind (image directory) (build-image "serial")
    (unwind-protect
         (with-os-session (session image)
           (is-true (read-until session "DJOS> " :timeout 60) "the first prompt")
           (is (search "DJOS - a Lisp operating system" (session-text session)))
           (is (search "(shutdown)" (exchange session "(help)")))
           ;; a form spread over lines is read once its parentheses balance
           (send-line session "(defun fact (n)")
           (is-true (read-until session "...> " :start (- (length (session-text session)) 2)))
           (is (search "FACT" (exchange session "  (if (< n 2) 1 (* n (fact (- n 1)))))")))
           (is (search "2432902008176640000" (exchange session "(fact 20)")))
           ;; a trap prints its message and the session goes on; backspace edits the line
           (is (search "type error" (exchange session "(car 5)")))
           (is (search (format nil "~%42") (exchange session (format nil "(* 6 79~C)" (code-char 8)))))
           (is (search "generation 0" (exchange session "(room)")))
           ;; runaway recursion hits the unmapped guard below the stack; the page fault runs on the
           ;; IST stack and comes back to the prompt
           (is (search "DEEP" (exchange session "(defun deep (n) (if (= n 0) 0 (+ 1 (deep (- n 1)))))")))
           (is (search "stack overflow" (exchange session "(deep 10000000)" :timeout 60)))
           (is (search (format nil "~%2000") (exchange session "(deep 2000)")))
           ;; quit powers the machine off through UEFI ResetSystem, which ends QEMU
           (send-line session "quit")
           (is-true (wait-for-exit session 30) "QEMU exits after quit")
           (is (search "powering off" (session-text session))))
      (remove-directory directory))))

(test os-keyboard-and-framebuffer
  ;; keys go in through the i8042, the answer is read off the screen
  (multiple-value-bind (image directory) (build-image "screen")
    (unwind-protect
         (with-os-session (session image)
           (is-true (read-until session "DJOS> " :timeout 60))
           (type-keys session (format nil "(list (+ 1 2) \"Hi\" 'sym)~%"))
           (is-true (read-until session "DJOS> " :start (- (length (session-text session)) 2) :timeout 30))
           (let* ((lines (screendump-lines session directory))
                  (typed (position "DJOS> (list (+ 1 2) \"Hi\" 'sym)" lines :test #'string=)))
             (is (find "DJOS - a Lisp operating system" lines :test #'string=) "~{~A~%~}" lines)
             (is-true typed "~{~A~%~}" lines)
             (when typed
               (is (string= "(3 \"Hi\" SYM)" (nth (1+ typed) lines)))
               (is (string= "DJOS>" (nth (+ 2 typed) lines))))))
      (remove-directory directory))))

(test os-vhdx-boots-without-ps2
  ;; the VHDX a Hyper-V generation 2 VM boots, on a machine with no i8042 (as in Hyper-V): input
  ;; comes from COM1 only.  qemu-img, QEMU's own VHDX implementation, reads it back as the raw disk.
  (multiple-value-bind (image directory) (build-image "vhdx")
    (unwind-protect
         (let ((vhdx (merge-pathnames "djos.vhdx" directory))
               (qemu-img (merge-pathnames "qemu-img.exe" djos-os:*qemu*)))
           (when (probe-file qemu-img)
             (let ((back (merge-pathnames "back.img" directory)))
               (sb-ext:run-program qemu-img (list "convert" "-f" "vhdx" "-O" "raw" (namestring vhdx) (namestring back))
                                   :output nil :error nil)
               (is (equalp (read-octets image) (read-octets back)) "qemu-img reads the VHDX as the raw disk")))
           (with-os-session (session vhdx :machine "q35,i8042=off" :memory-mib 1024)
             (is-true (read-until session "DJOS> " :timeout 60))
             (is (search "(1 \"two\" THREE)" (exchange session "(list 1 \"two\" 'three)")))
             (send-line session "quit")
             (is-true (wait-for-exit session 30))))
      (remove-directory directory))))

(test os-reboot-resets-the-machine
  ;; with -no-reboot, a reset ends QEMU instead of restarting the guest
  (multiple-value-bind (image directory) (build-image "reboot")
    (unwind-protect
         (with-os-session (session image)
           (is-true (read-until session "DJOS> " :timeout 60))
           (send-line session "(reboot)")
           (is-true (wait-for-exit session 30))
           (is (search "reset requested" (session-text session))))
      (remove-directory directory))))

(defparameter *vkbd-ring-program*
  '((defun main (a)
      ;; a fake synthetic-keyboard inbound ring (DRIVERS.md 7a): header page, then 64 KiB of data.
      ;; The indices start 16 bytes before the end, so the first packet wraps around it.
      (let ((ring (dma (* 17 4096))))
        (progn (mem-set32! ring 65520)
               (mem-set32! (+ ring 4) 65520)
               (vkbd-key ring 6 #x2A 0)           ; left Shift down
               (vkbd-key ring 6 #x23 0)           ; h -> H
               (vkbd-key ring 6 #x23 2)           ; h up
               (vkbd-key ring 6 #x2A 2)           ; Shift up
               (vkbd-key ring 11 0 0)             ; a completion packet: skipped
               (vkbd-key ring 6 #x17 0)           ; i
               (vkbd-key ring 6 33 1)             ; Unicode !
               (vkbd-key ring 6 33 3)             ; its key-up: nothing
               (vkbd-key ring 6 #x1D 4)           ; right Ctrl down (E0 1D) ...
               (vkbd-key ring 6 #x1D 6)           ; ... and up, so no control characters follow
               (vkbd-key ring 6 #x1C 4)           ; keypad Enter (E0 1C)
               (write-line "vkbd: ring published")
               (vkbd-publish ring 65535)
               (let ((line (read-line)))
                 (progn (write-string "vkbd line: [") (write-string line) (write-line "]")
                        (write-string "vkbd read index ") (write-fixnum (mem-ref32 (+ ring 4))) (write-line " end")
                        0)))))
    ;; one packet at the write index: TYPE (6 in-band data), a 16-byte header with the payload at
    ;; offset 16, a synth-kbd keystroke (message 3, CODE, INFO) padded to 16 bytes, an 8-byte trailer
    (defun vkbd-key (ring type code info)
      (let ((w (mem-ref32 ring)))
        (progn (vkbd-put ring w 0 (+ type (ash 2 16)))
               (vkbd-put ring w 4 4)
               (vkbd-put ring w 8 0)
               (vkbd-put ring w 12 0)
               (vkbd-put ring w 16 3)
               (vkbd-put ring w 20 code)
               (vkbd-put ring w 24 info)
               (vkbd-put ring w 28 0)
               (vkbd-put ring w 32 0)
               (vkbd-put ring w 36 0)
               (mem-set32! ring (logand (+ w 40) 65535)))))
    (defun vkbd-put (ring w k value)
      (mem-set32! (+ ring (+ 4096 (logand (+ w k) 65535))) value)))
  "A test entry for the OS kernel that feeds the console through a fabricated keyboard ring.")

(test os-vmbus-keyboard-ring
  ;; the console's :VKBD-POLL reads keystrokes from a synthetic-keyboard ring that VKBD-PUBLISH
  ;; published: Shift, break codes, a skipped non-keystroke packet, a Unicode event, the E0 keys,
  ;; and packets that wrap around the end of the ring
  (let ((directory (scratch-directory "vkbd")))
    (unwind-protect
         (let ((image (djos-os:build-os! directory
                                         :program (append *vkbd-ring-program* (cdr djos-os:*os-program*)))))
           (with-os-session (session image :machine "q35,i8042=off")
             (is-true (read-until session "vkbd line: " :timeout 60))
             (is-true (read-until session " end" :timeout 10))
             (let ((text (session-text session)))
               (is (search "vkbd line: [Hi!]" text) "the line typed through the ring: ~A" text)
               ;; 11 packets of 40 bytes from 65520, modulo 65536
               (is (search "vkbd read index 424 end" text) "every packet consumed: ~A" text))))
      (remove-directory directory))))
