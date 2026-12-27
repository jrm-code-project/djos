;;; -*- mode: lisp; -*-
;;; Sessions with a listener disk: LISTENER-SESSION types at it over COM1 or as keys, and
;;; the screen is read back from QEMU's dumps.

(in-package "DJOS-CLC-TEST")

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
  (let* ((bytes (read-octets-file pathname))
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

(defun wait-for-screendump (pathname)
  "Wait until QEMU has written all of the screendump PATHNAME; true if it has."
  (wait-until (lambda () (ignore-errors (multiple-value-bind (width height rgb) (read-ppm pathname)
                                          (= (length rgb) (* 3 width height)))))))

(defun request-screendump (monitor pathname)
  "Have QEMU write its screen to PATHNAME, a PPM, through the stream MONITOR; WAIT-FOR-SCREENDUMP waits for it."
  (format monitor "screendump ~A~%" (substitute #\/ #\\ (namestring pathname)))
  (finish-output monitor))

(defun settled-screendump (monitor pathname)
  "Have QEMU write its screen to PATHNAME, through the stream MONITOR, until two pictures in a row are the same; true if they
were.  Under windows text reaches the screen up to 1/30 s after COM1 (D199), so one taken at a prompt can show the top of the
screen before a scroll and the rest after it."
  (let ((last nil))
    (wait-until (lambda ()
                  (ignore-errors (delete-file pathname))
                  (request-screendump monitor pathname)
                  (when (wait-for-screendump pathname)
                    (let ((picture (read-octets-file pathname)))
                      (or (equalp picture last)
                          (progn (setq last picture) (sleep 1/10) nil))))))))

(defun font-glyph (font code)
  "The cells of CODE's glyph in FONT, the octets of console.font: one or two integers of a bit a pixel,
the top row's the highest; NIL without a glyph."
  (flet ((u (at n) (let ((v 0)) (dotimes (i n v) (setf v (logior v (ash (aref font (+ at i)) (* 8 i))))))))
    (let* ((page (if (> code #xFFFF) 0 (u (+ 16 (* 2 (ash code -8))) 2)))
           (entry (if (zerop page) 0 (u (+ 528 (* 1024 (1- page)) (* 4 (logand code 255))) 4))))
      (unless (zerop entry)
        (let ((small? (logbitp 31 entry)) (wide? (oddp entry)) (start (ash (ldb (byte 31 0) entry) -1)))
          (mapcar (lambda (cell)
                    (let ((bits 0))
                      (dotimes (y djos-constants:+cell-height+ bits)
                        (setf bits (logior (ash bits djos-constants:+cell-width+)
                                           (cond ((not small?) (ash (let ((at (+ start (* djos-constants:+cell-bytes+ cell) (* 2 y))))
                                                                      (logior (ash (aref font at) 8) (aref font (1+ at))))
                                                                    -6))
                                                 ;; Unifont's 8x16 or 16x16 in the middle of one cell or two
                                                 ((<= 2 y 17) (ash (aref font (+ start (* 16 cell) y -2))
                                                                   (cond ((not wide?) 1) ((= cell 0) 0) (t 2))))
                                                 (t 0)))))))
                  (integer-range 0 (if wide? 2 1))))))))

(defvar *screen-glyphs* nil
  "Tables from the bits of a glyph (WIDE-BITS those of a wide one) to its first character.")

(defun wide-bits (left right)
  "The bits of the cells LEFT and RIGHT together."
  (logior (ash left (* djos-constants:+cell-width+ djos-constants:+cell-height+)) right))

(defun screen-glyphs ()
  "*SCREEN-GLYPHS*, made on first use."
  (or *screen-glyphs*
      (let ((font (console-font-file)) (narrow (make-hash-table)) (wide (make-hash-table)))
        (dotimes (code #x10000 (setf *screen-glyphs* (list narrow wide)))
          (destructuring-bind (&optional left right) (font-glyph font code)
            (cond (right (let ((bits (wide-bits left right)))
                           (unless (gethash bits wide) (setf (gethash bits wide) (code-char code)))))
                  ((and left (not (gethash left narrow)))
                   (setf (gethash left narrow) (code-char code)))))))))

(defun screen-cells (pathname)
  "The cells of a screendump of the console, an array of ROWS by COLUMNS integers as FONT-GLYPH gives.
The last one is 0: the runlight covers it, whose letters would read as text."
  (multiple-value-bind (width height rgb) (read-ppm pathname)
    (let ((cells (make-array (list (floor height djos-constants:+cell-height+) (floor width djos-constants:+cell-width+)))))
      (dotimes (row (array-dimension cells 0))
        (dotimes (col (array-dimension cells 1))
          (let ((bits 0))
            (dotimes (y djos-constants:+cell-height+)
              (dotimes (x djos-constants:+cell-width+)
                (setf bits (logior (ash bits 1)
                                   ;; text of any color: its brightest component counts
                                   (let ((at (* 3 (+ (* (+ (* row djos-constants:+cell-height+) y) width) (* col djos-constants:+cell-width+) x))))
                                     (if (> (max (aref rgb at) (aref rgb (+ at 1)) (aref rgb (+ at 2))) 128) 1 0))))))
            (setf (aref cells row col) bits))))
      (setf (aref cells (1- (array-dimension cells 0)) (1- (array-dimension cells 1))) 0)
      cells)))

(defun screen-lines (pathname)
  "The text on a screendump of the console: each cell, or two, whose lit pixels match a glyph of the
console's font exactly (other cells read as spaces, the cursor on a space as a full block)."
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
                                         (gethash (wide-bits bits (aref cells row (1+ col))) wide))))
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

(defun listener-session (image lines &key (port (djos-kernel::qemu-port 45893)) (timeout 600) (memory 2048) qemu-arguments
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
             (let ((stream (funcall (sock "SOCKET-MAKE-STREAM") socket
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
                                         (>= (- (length text) (length (second line))) sent)
                                         (ends-with? (second line)))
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
                                    (cond ((eq kind :screen) (settled-screendump m argument))
                                          ((stringp argument)
                                           (write-string argument stream)
                                           (finish-output stream)
                                           (sleep 0.5))
                                          (t (dolist (key argument)
                                               (format m "sendkey ~A~%" key)
                                               (finish-output m)
                                               (sleep 0.15))
                                             (sleep 0.5))))))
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

(defun monitor-stream (port)
  "A character stream to QEMU's monitor on 127.0.0.1:PORT; its output is drained in the background."
  (let ((socket (make-instance (sock "INET-SOCKET") :type :stream :protocol :tcp)))
    (dotimes (attempt 40)
      (handler-case (progn (funcall (sock "SOCKET-CONNECT") socket #(127 0 0 1) port)
                           (return))
        (error () (sleep 0.25))))
    (let ((stream (funcall (sock "SOCKET-MAKE-STREAM") socket
                           :input t :output t :buffering :full :external-format :latin-1)))
      (sb-thread:make-thread (lambda () (ignore-errors (do () ((not (read-char stream nil nil))))))
                             :name "QEMU monitor drain")
      stream)))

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
