;;; -*- mode: lisp; -*-
;;; Streams (CLHS 21).  A stream is a structure under STREAM whose function slots implement it:
;;; OUT writes a character, IN reads one (NIL at end of file), LISTEN-FN, CLOSE-FN and FLUSH-FN (what
;;; FINISH-OUTPUT and FORCE-OUTPUT do) are optional.
;;; The base layer handles unread characters, the column (for FRESH-LINE and ~T) and open/closed.
;;; The standard stream types are subtypes, so TYPEP and the type predicates work on them.

(in-package "DJOS-SYSTEM")

(defstruct (stream (:conc-name stream/)
                   (:constructor make-callback-stream ()) (:copier nil) (:predicate native-stream?))
  "Common I/O state and callbacks for reading, writing, flushing and closing a stream."
  (open t) (column 0) (out nil) (in nil) (pending nil) (listen-fn nil) (close-fn nil)
  (column-fn nil) (etype 'character) (unread-fn nil) (line-number 0) (flush-fn nil) (string-out nil)
  (sequence-in nil)
  (abort-fn nil))                       ; what CLOSE with :ABORT calls instead of CLOSE-FN, if not NIL

(defstruct (console-stream (:conc-name console-stream/) (:predicate console-stream?)
                           (:include stream) (:constructor make-console-stream ()))
  "Runtime stream connecting character I/O to the system console.")

(defstruct (string-stream (:conc-name string-stream/)
                          (:predicate string-stream?) (:include stream) (:constructor nil) (:copier nil))
  "Base type for streams reading from or writing to character strings.")

(defstruct (string-output-buffer (:conc-name string-output-buffer/) (:predicate string-output-buffer?)
                                 (:include string-stream) (:constructor build-string-output-stream ()))
  "Output stream accumulating characters in an adjustable string with a fill pointer."
  (buffer (make-array 64 :element-type 'character :fill-pointer 0 :adjustable t) :read-only t))

(defstruct (string-input-buffer (:conc-name string-input-buffer/) (:predicate string-input-buffer?)
                                (:include string-stream) (:constructor build-string-input-stream (string index end)))
  "Input cursor over a string, bounded by an exclusive end index."
  (string nil :read-only t) index (end nil :read-only t))

(defstruct (synonym-stream (:conc-name synonym-stream/) (:predicate synonym-stream?)
                           (:include stream) (:constructor build-synonym-stream (symbol)))
  "Stream that resolves its target through the current dynamic value of a symbol."
  (symbol nil :read-only t))

(defstruct (broadcast-stream (:conc-name broadcast-stream/) (:predicate broadcast-stream?)
                             (:include stream) (:constructor build-broadcast-stream (streams)))
  "Output stream that sends each write to all its component streams."
  (streams nil :read-only t))

(defstruct (concatenated-stream (:conc-name concatenated-stream/) (:predicate concatenated-stream?)
                                (:include stream) (:constructor build-concatenated-stream (streams)))
  "Input stream that reads its components in sequence, advancing at end of file."
  streams)

(defstruct (two-way-stream (:conc-name two-way-stream/) (:predicate two-way-stream?)
                           (:include stream) (:constructor build-two-way-stream (input-stream output-stream)))
  "Bidirectional stream delegating reads and writes to independent component streams."
  (input-stream nil :read-only t) (output-stream nil :read-only t))

(defstruct (echo-stream (:conc-name echo-stream/) (:predicate echo-stream?)
                        (:include stream) (:constructor build-echo-stream (input-stream output-stream)))
  "Bidirectional stream that also copies input to its output component as it is read."
  (input-stream nil :read-only t) (output-stream nil :read-only t))

(defstruct (file-stream (:conc-name file-stream/)
                        (:predicate file-stream?) (:include stream) (:constructor make-file-stream ()))
  "Buffered file contents with a pathname, cursor, direction, external format and dirty flag. CODEC
is NIL, or how a file of integers other than octets stores them (pathnames.lisp FILE-ELEMENT-CODEC)."
  (codec nil) pathname (position 0) data (length nil) (dirty nil) (direction :input)
  (external-format :default))

(defun synonym-stream-symbol (stream)
  "The symbol whose value STREAM stands for."
  (synonym-stream/symbol stream))

(defun broadcast-stream-streams (stream)
  "The streams STREAM writes to."
  (broadcast-stream/streams stream))

(defun concatenated-stream-streams (stream)
  "The streams STREAM has yet to read to their ends."
  (concatenated-stream/streams stream))

(defun two-way-stream-input-stream (stream)
  "The stream STREAM reads from."
  (two-way-stream/input-stream stream))

(defun two-way-stream-output-stream (stream)
  "The stream STREAM writes to."
  (two-way-stream/output-stream stream))

(defun echo-stream-input-stream (stream)
  "The stream STREAM reads from."
  (echo-stream/input-stream stream))

(defun echo-stream-output-stream (stream)
  "The stream STREAM writes to and echoes its input on."
  (echo-stream/output-stream stream))

;;; ---- the console: raw serial until text-console.lisp installs the text renderer

;;; The renderer's state (D187), changed only under the kernel lock.  It is here because the renderer can
;;; run as soon as its functions are installed, before the files after text-console.lisp have been loaded.

(defconstant +scrollback-rows+ 1000
  "The rows kept after they scroll off the framebuffer console.")

(defvar *scrollback* nil
  "The last +SCROLLBACK-ROWS+ rows that scrolled off the screen, a ring of octets, or NIL (boot state).")
(defvar *scrollback-next* 0 "The row of *SCROLLBACK* to write next (boot state).")
(defvar *scrollback-count* 0 "How many rows *SCROLLBACK* holds (boot state).")
(defvar *console-view* 0 "How many rows back the screen shows; 0 is the live screen (boot state).")
(defvar *console-redirected* nil
  "True while the console is drawn on a canvas (graphics.lisp CONSOLE-PICTURE, D199), not on the framebuffer (boot state).")
(defvar *console-changed* nil "Set when a cell of the redirected console is to be drawn again (boot state).")
(defvar *console-font* nil
  "The octets of console.font (D188), once CONSOLE-FONT-LOAD has read it, or NIL.  An image keeps them.")
(defvar *window-font* nil
  "The octets of window.font (D225), once WINDOW-FONT-LOAD has read it, or NIL.  An image keeps them.")
(defvar *console-utf-8-code* 0 "The bits so far of the UTF-8 sequence the screen is given (boot state).")
(defvar *console-utf-8-left* 0 "How many of that sequence's bytes are still to come (boot state).")

(defvar *console-pen* 0
  "The color of the characters the screen is given: an ANSI color plus 1, or 0 for the usual one, 16 if it is one of the
bright ones, and 32 for bold, which outlasts a change of color (boot state).")
(defvar *console-escape* nil
  "NIL, or what the escape sequence the screen is given is at: :START after ESC, :PARAMETERS after ESC [ (boot state).")
(defvar *console-parameter* 0 "The digits so far of that sequence's parameter.")
(defvar *console-next-pen* nil "The pen that sequence sets if it turns out to be a color's, or NIL if it cannot be one.")

(defun utf-8-bytes-after (byte)
  "How many bytes follow BYTE in a UTF-8 sequence it leads; 0 if it leads none."
  (cond ((<= #xC2 byte #xDF) 1) ((<= #xE0 byte #xEF) 2) ((<= #xF0 byte #xF4) 3) (t 0)))

(defun console-output-byte (byte)
  "Route BYTE to the installed console renderer or fall back to raw serial output."
  (if (and (logtest (console-flags) 8) (%symbol-ref 'console-byte 1))
      (console-byte byte)
      (bootstrap-write-char (code-char byte))))

(defun call-with-utf-8 (function c)
  "Call FUNCTION with each of the one to four bytes that C is in UTF-8, and return C."
  (let ((code (char-code c)))
    (flet ((out (byte) (funcall function byte)))
      (cond ((< code #x80) (out code))
            ((< code #x800) (out (logior #xC0 (ash code -6))) (out (logior #x80 (logand code #x3F))))
            ((< code #x10000) (out (logior #xE0 (ash code -12))) (out (logior #x80 (logand (ash code -6) #x3F)))
             (out (logior #x80 (logand code #x3F))))
            (t (out (logior #xF0 (ash code -18))) (out (logior #x80 (logand (ash code -12) #x3F)))
               (out (logior #x80 (logand (ash code -6) #x3F))) (out (logior #x80 (logand code #x3F))))))
    c))

(defun write-utf-8 (c)
  "Encode C as one to four UTF-8 bytes and send them to the console."
  (call-with-utf-8 #'console-output-byte c))

(defun write-console-string (string start end)
  "Send the console the characters of STRING from START below END: together if they go to the device as they are, and else
through the console's own character function, which a transcript has replaced (DRIBBLE)."
  (if (and (eq (stream/out *console*) #'write-utf-8) (logtest (console-flags) 8) (%symbol-ref 'console-string 1))
      (console-string string start end)
      (do ((i start (+ i 1))) ((>= i end)) (funcall (stream/out *console*) (char string i)))))

(defvar *listener-colors* '((:prompt . "33") (:input . "92") (:output . "96"))
  "The colors of the listener's prompt, of what is typed on the console and of what Lisp prints, as the parameters of ANSI's
ESC [ ... m (D224).  A kind without an entry is not colored, and with NIL nothing is.")

(defvar *listener-colored* nil "Whether SET-LISTENER-COLOR's last color is in force (boot state).")

(defun write-color (parameters)
  "Send the console ESC [ PARAMETERS m, past the stream's column, which FRESH-LINE looks at: it takes no room."
  (map nil #'write-utf-8 (format nil "~C[~Am" (code-char 27) parameters)))

(defun set-listener-color (kind)
  "Print from now on in the color *LISTENER-COLORS* has for KIND, or in the usual one if it has none.  NIL if there was
nothing to send."
  (let ((parameters (cdr (assoc kind *listener-colors*))))
    (when (or parameters *listener-colored*)
      (setq *listener-colored* (and parameters t))
      (write-color (if parameters (format nil "0;~A" parameters) 0))
      t)))

(defun end-color ()
  "Go back from a color to that of Lisp's output, or to the usual one where that has none."
  (unless (set-listener-color :output) (write-color 0)))

(defun make-console ()
  "Create a UTF-8 console stream that reports end of input until reading is enabled."
  (let ((s (make-console-stream)))
    (setf (stream/out s) #'write-utf-8)
    (setf (stream/string-out s) #'write-console-string)
    (setf (stream/in s) (lambda () nil))
    s))

(defvar *console* (make-console)
  "Console stream initially shared by the standard input, output and interaction streams.")

;;; ---- console input: lines typed on COM1, echoed.  Off until CONSOLE-ENABLE-INPUT (the listener
;;; turns it on): until then the console reads as end of file, so a program that reads it without a
;;; terminal attached does not wait forever.  In a kernel with a console (the genesis disk's) the
;;; PS/2 keyboard and the Hyper-V synthetic keyboard type too: INPUT-POLL polls them all (Lisp since
;;; D97; the kernel only probes for the UART and the i8042).

(defvar *console-line* nil "The characters of the input line not yet read, or :EOF.")
(defvar *console-line-ending* nil "Pending optional LF after CR, or Enter after automatic submission.")
(defvar *console-history* nil "Up to 64 submitted listener lines, newest first.")
(defvar *listener-reading* nil "During listener READ, :START or a continuation's depth and lexical context.")

(defvar *prompt-reading* nil
  "True while a prompt that follows the listener's reads: Enter after automatic submission is no input to it.")

(defvar *console-vector* 0
  "The interrupt vector of COM1's received bytes (system.lisp CONSOLE-INTERRUPTS-START), or 0.")

(defvar *console-event-flag* nil
  "NIL, or (address . mask): a SynIC event flag (the Hyper-V keyboard's channel, D54) that the
console's reader clears before it polls, since the host interrupts only when it sets a clear flag.")

(defvar *usb-input-poll* nil
  "NIL, or a function of no arguments that polls the USB keyboards, which feed their keys to
SCANCODE-FEED (xhci.lisp's USB-INPUT-POLL once USB-START has found a controller, D106).")

;;; ---- keyboard events (D125).  The drivers feed scan-code set 1 bytes to SCANCODE-FEED, the keystate
;;; (keystate.lisp) makes key events of them and they wait in *KERNEL-INPUT-EVENT-QUEUE*: READ-KEY-EVENT
;;; gives them to a Lisp program as they are, INPUT-POLL as the bytes a terminal sends.  Both read the
;;; one queue, so a program that reads events should be the only reader of the console's input.

(defvar *kernel-input-event-queue* '()
  "The key events not yet read, oldest first (at most +KEY-EVENT-QUEUE-LIMIT+; boot state).")

(defconstant +key-event-queue-limit+ 256
  "The most key events kept; the keyboards' later events are dropped until some are read.")

(defvar *input-event-lock* (list 0)
  "Its car is 1 while a thread changes the event queue (%SWAP-CAR-FIXNUM).")

(defvar *input-bytes* '()
  "The bytes of the key event INPUT-POLL has begun to give, an escape sequence's rest (boot state).")

(defvar *keyboard-owner* nil
  "The Lisp thread controlling console input, unless a foreground program owns the terminal.")

(defun console-reader? ()
  "Only the current Lisp owner may consume input, and never while a tty has it."
  (and (or (null *keyboard-owner*) (eq *keyboard-owner* (current-thread)))
       (not (and (fboundp 'console-held?) (funcall 'console-held?)))))

(defun arm-console-input ()
  "Clear the Hyper-V keyboard event flag before the hardware poller samples its vector."
  (let ((flag *console-event-flag*))
    (when flag (%mem-set32 (car flag) (logand (%mem-ref32 (car flag)) (lognot (cdr flag)))))))

(defun key-event-enqueue (event)
  "Adds the key event EVENT to the queue; true unless it is full."
  (when (and *keyboard-owner* (or (key-event-ctrl? event) (eql (key-event-code event) (code-char 3)))
             (equal (key-event->vt100-bytes event) '(3))
             (keyboard-interrupt))
    (return-from key-event-enqueue t))
  (do () ((eql (%swap-car-fixnum *input-event-lock* 1) 0)))
  (let ((room (< (length *kernel-input-event-queue*) +key-event-queue-limit+)))
    (when room (setq *kernel-input-event-queue* (append *kernel-input-event-queue* (list event))))
    (%swap-car-fixnum *input-event-lock* 0)
    room))

(defun key-event-dequeue ()
  "Removes and returns the oldest queued key event, or NIL."
  (do () ((eql (%swap-car-fixnum *input-event-lock* 1) 0)))
  (let ((event (pop *kernel-input-event-queue*)))
    (%swap-car-fixnum *input-event-lock* 0)
    event))

(defun keyboard-layout-index ()
  "The index of the keyboard layout in *KEYMAPS*, the console field :KEYMAP (D84)."
  (%mem-ref32 (+ (static-space-base) #.(djos-constants:static-offset :console)
                 #.(djos-constants:console-offset :keymap))))

(defun scancode-feed (code)
  "Feeds CODE, a byte of scan-code set 1 (#xE0 the extended prefix, bit 7 a break code), to the
keystate; a key event it completes is queued.  The PS/2, the Hyper-V and the USB keyboards share it."
  (let ((ks (current-keystate)))
    (setf (keystate/layout ks) (keyboard-layout-index))
    (let ((event (scancode-decode ks code)))
      (when event (key-event-enqueue event)))
    nil))

(defun uart-poll ()
  "The next byte received on COM1, or -1 (also without a UART)."
  (if (and (logtest (console-flags) 1) (logtest (%io-in8 #x3FD) 1))
      (%io-in8 #x3F8)
      -1))

(defvar *ps2-aux-byte* nil
  "A function given each byte the i8042's aux port (a PS/2 mouse, mouse.lisp) sends, or NIL: they are dropped.")
(defvar *ps2-keys* '() "Keyboard scan codes I8042-DRAIN read, oldest first (at most 64).")
(defvar *i8042-busy* (list 0) "Its car is 1 while a thread reads the i8042 (%SWAP-CAR-FIXNUM).")

(defun i8042-drain ()
  "Reads the bytes waiting in the i8042, when a console kernel found one or a mouse is started, and no
other thread is reading it: the aux port's go to *PS2-AUX-BYTE*, the keyboard's are queued for
PS2-POLL.  The mouse's thread and the console's reader both drain it, so neither loses the other's
bytes (D124).  NIL if another thread was reading it, which may have looked before the last byte came;
else true."
  (cond ((not (or *ps2-aux-byte* (logtest (console-flags) 4))) t)
        ((eql (%swap-car-fixnum *i8042-busy* 1) 0)
         (dotimes (i 64)
           (let ((status (%io-in8 #x64)))
             (unless (logtest status 1) (return))
             (let ((byte (%io-in8 #x60)))
               (cond ((logtest status #x20) (let ((f *ps2-aux-byte*)) (when f (funcall f byte))))
                     ((< (length *ps2-keys*) 64) (setq *ps2-keys* (append *ps2-keys* (list byte))))))))
         (%swap-car-fixnum *i8042-busy* 0)
         t)
        (t nil)))

(defun ps2-pump ()
  "Feeds the scan codes the PS/2 keyboard sent (also none without an i8042) to SCANCODE-FEED."
  (i8042-drain)
  (do () (nil)
    (if (and *ps2-keys* (eql (%swap-car-fixnum *i8042-busy* 1) 0))
        (let ((byte (pop *ps2-keys*)))
          (%swap-car-fixnum *i8042-busy* 0)
          (scancode-feed byte))
        (return nil))))

(defun input-pump ()
  "Polls the PS/2, the Hyper-V and the USB keyboards, which queue the key events they complete."
  (ps2-pump)
  (vkbd-pump)
  (when *usb-input-poll* (funcall *usb-input-poll*))
  nil)

(defun next-key-event ()
  "The oldest queued key event (key-up events too), polling the keyboards if there is none; or NIL."
  (if *keyboard-owner*
      (call-without-interrupts #'key-event-dequeue)
      (or (key-event-dequeue)
          (progn (input-pump) (key-event-dequeue)))))

(defun input-poll ()
  "The next input byte from COM1 or a keyboard (PS/2, Hyper-V, USB: the bytes a terminal sends for
the key events, KEY-EVENT->VT100-BYTES), or -1 at once when there is none.  The kernel only probes for
the UART and the i8042 (console flags); the polling is Lisp since D97."
  (if *input-bytes*
      (pop *input-bytes*)
      (let ((b (if *keyboard-owner* (console-uart-byte) (uart-poll))))
        (if (>= b 0)
            b
            (do () (nil)
              (let ((event (next-key-event)))
                (unless event (return -1))
                (let ((bytes (key-event->vt100-bytes event)))
                  (when bytes
                    (setq *input-bytes* (cdr bytes))
                    (return (car bytes))))))))))

(defun read-key-event (&key timeout (states '(:down)))
  "The next key event from the keyboards (see keyboard-events.lisp) whose :STATE is in STATES,
waiting for it; NIL after TIMEOUT seconds when TIMEOUT is given.  Events that are not wanted are
dropped.  The console's byte reading (INPUT-POLL) takes events from the same queue."
  (call-with-keyboard (lambda () (wait-key-event timeout states))))

(defun wait-key-event (timeout states)
  "Wait for a keyboard event in STATES while the caller owns the keyboard."
  (let ((deadline (and timeout (+ (timer-ticks) (round (* timeout 1000))))))
    (do () (nil)
      (unless *keyboard-owner* (arm-console-input))
      (let* ((word (interrupt-counter-address *console-vector*))
             (seen (%mem-ref32 word))
             (event (and (console-reader?) (next-key-event))))
        (cond ((and event (member (key-event-state event) states)) (return event))
              (event)
              ((and deadline (>= (timer-ticks) deadline)) (return nil))
              (t (%wait-word word seen 10)))))))

(defun console-read-byte ()
  "Wait for a byte from the console devices, polling again on an interrupt or timeout."
  ;; the input poll: COM1, and in a console kernel the keyboards.  Between bytes the
  ;; thread blocks (D47) until the console's vector counts an interrupt (COM1, the i8042, the
  ;; Hyper-V keyboard's SINT2), or for 10 ticks, after which it polls again; without a scheduler it
  ;; polls
  (do () (nil)
    (unless *keyboard-owner* (arm-console-input))
    (let* ((word (interrupt-counter-address *console-vector*))
           (seen (%mem-ref32 word))
           (b (if (console-reader?) (input-poll) -1)))
      (when (>= b 0) (return b))
      (%wait-word word seen 10))))

(defun console-character-key (lead)
  "The code of the typed character whose first byte is LEAD, reading the rest of its UTF-8 sequence.
A byte that starts no complete sequence is its own code, and what followed it is read again."
  (let next ((bytes (list lead)) (left (utf-8-bytes-after lead)))
    (if (zerop left)
        (char-code (utf-8-decode-at (coerce (reverse bytes) 'vector) 0 (length bytes)))
        (let ((b (console-read-byte)))
          (cond ((= (logand b #xC0) #x80) (next (cons b bytes) (1- left)))
                (t (setq *input-bytes* (append (cdr (reverse bytes)) (list b) *input-bytes*))
                   lead))))))

(defun console-edit-key ()
  "Translate VT100 cursor sequences to their Emacs equivalents. Page Up and Page Down move the screen
through the scrollback. Ignore other function keys."
  (let ((b (console-read-byte)))
    (if (/= b 27) (console-character-key b)
        (let ((prefix (console-read-byte)))
          (if (not (member prefix '(79 91))) prefix
              (let next ((parameter nil))
                (let ((final (console-read-byte)))
                  (cond ((<= 32 final 63)
                         (next (if parameter :multiple final)))
                        ((= final 126)
                         (case parameter ((49 55) 1) ((52 56) 5) (51 :delete)
                           (53 (console-page 1) nil) (54 (console-page -1) nil)))
                        ((< final 32) final)
                        (t (case final (65 16) (66 14) (67 6) (68 2) (72 1) (70 5)))))))))))

(defun console-echo-chars (chars)
  "Echo CHARS on the console without changing the input stream."
  (map nil #'write-utf-8 chars))

(defun console-width (chars)
  "How many cells CHARS take on the console."
  (let next ((chars chars) (width 0))
    (if (null chars) width (next (cdr chars) (+ width (console-columns (char-code (car chars))))))))

(defun console-backward (count)
  "Move back over COUNT previously echoed input cells."
  (let next ((n count))
    (when (plusp n)
      (console-byte 8 t)
      (next (1- n)))))

(defun console-redraw-tail (right erased)
  "Repaint the suffix, blank ERASED obsolete cells and return to the insertion point."
  (console-echo-chars right)
  (let next ((n erased))
    (when (plusp n) (console-output-byte 32) (next (1- n))))
  (console-backward (+ (console-width right) erased)))

(defun listener-line-state (line)
  "Scan edited characters without invoking reader macros or evaluating #. twice.
Return the nesting depth, string/bar delimiter or block comment depth, and whether
the last character closed the outermost list. A physical newline ends a ; comment."
  (let scan ((chars line) (depth (if (eq *listener-reading* :start) 0 (car *listener-reading*)))
             (context (unless (eq *listener-reading* :start) (cdr *listener-reading*))))
    (let ((c (car chars)) (next (cadr chars)))
      (cond ((null chars) (values depth context nil))
            ((integerp context)
             (cond ((and (eql c #\#) (eql next #\|))
                    (scan (cddr chars) depth (1+ context)))
                   ((and (eql c #\|) (eql next #\#))
                    (scan (cddr chars) depth (when (> context 1) (1- context))))
                   (t (scan (cdr chars) depth context))))
            ((eql c #\\) (scan (cddr chars) depth context))
            (context (scan (cdr chars) depth (unless (eql c context) context)))
            ((eql c #\;) (values depth nil nil))
            ((member c '(#\" #\|)) (scan (cdr chars) depth c))
            ((and (eql c #\#) (eql next #\|)) (scan (cddr chars) depth 1))
            ((and (eql c #\#) (eql next #\\)) (scan (cdddr chars) depth nil))
            ((eql c #\() (scan (cdr chars) (1+ depth) nil))
            ((eql c #\))
             (if next (scan (cdr chars) (1- depth) nil)
                 (values (1- depth) nil (= depth 1))))
            (t (scan (cdr chars) depth nil))))))

(defun listener-prose? (line)
  "Recognize prose before READ can intern words or run reader macros.
Keep explicit Lisp syntax, numeric literals and standalone bound variables."
  (when (eq *listener-reading* :start)
    (let ((text (string-trim '(#\Space #\Tab) (coerce line 'string))))
      (and (plusp (length text))
           (eq (syntax (char text 0) *readtable*) :constituent)
           (not (char= (char text 0) #\:))
           (or (find #\Space text)
               (find #\Tab text)
               (not (or (find #\: text)
                        (nth-value 1 (parse-number-token text))
                        (multiple-value-bind (symbol status) (find-symbol (string-upcase text))
                          (and status (boundp symbol))))))))))

(defun console-submit-line (line automatic)
  "Echo a newline and deliver LINE once. Keep continuation syntax only for this listener READ."
  (when (and *listener-reading* line (not (equal line (car *console-history*))))
    (push line *console-history*)
    (let ((last-entry (nthcdr 63 *console-history*)))
      (when last-entry (setf (cdr last-entry) nil))))
  (when automatic (setq *console-line-ending* :auto))
  ;; before the newline: tests and scripts look for output at the start of a line
  (set-listener-color :output)
  (write-utf-8 #\Newline)
  (when (and *listener-reading* (not automatic)
             (or (not (eq *listener-reading* :start))
                 (let ((first (find-if-not (lambda (c) (member c '(#\Space #\Tab))) line)))
                   (and first (not (eql first #\;))))))
    (when (listener-prose? line)
      (setf (stream/column *console*) 0)
      (throw 'listener-chat (coerce line 'string)))
    (multiple-value-bind (depth context) (listener-line-state line)
      (setq *listener-reading* (cons depth context))))
  (append line (list #\Newline)))

(defun console-read-line-chars ()
  "Edit a physical line before making it available to the reader. LEFT is in reverse order;
RIGHT starts at the cursor. Both lists may share tails with saved history positions."
  (let ((left nil) (right nil) (killed nil)
        (older (and *listener-reading* *console-history*)) (newer nil) (colored nil))
    (flet ((erase-left (rest)
             (let ((n (- (length left) (length rest))))
               (when (plusp n)
                 (setq killed (nreverse (subseq left 0 n)) left rest)
                 (let ((width (console-width killed)))
                   (console-backward width)
                   (console-redraw-tail right width)))))
           (recall (before after)
             (let ((old (+ (console-width left) (console-width right))))
               (console-backward (console-width left))
               (setq left before right after)
               (console-echo-chars (reverse left))
               (console-redraw-tail right (max 0 (- old (console-width left) (console-width right)))))))
      (let edit ()
        (let* ((key (console-edit-key))
               (skip (case *console-line-ending*
                       (:cr (eql key 10))
                       (:auto (and (or *listener-reading* *prompt-reading*) (member key '(10 13)))))))
          (setq *console-line-ending* (when (eql key 13) :cr))
          (unless skip
            ;; not before the first key: a prompt is known by being the last output (D216); and NIL is a key
            ;; that scrolled back, which any output would undo
            (when (and key (not colored))
              (setq colored t)
              (set-listener-color :input))
            (case key
              ((10 13)
               (console-echo-chars right)
               (return-from console-read-line-chars (console-submit-line (revappend left right) nil)))
              (1 (console-backward (console-width left)) (setq right (revappend left right) left nil))
              (5 (console-echo-chars right) (setq left (revappend right left) right nil))
              (2 (when left (push (pop left) right) (console-backward (console-width (list (car right))))))
              (6 (when right (write-utf-8 (car right)) (push (pop right) left)))
              ((8 127)
               (when left
                 (let ((width (console-width (list (pop left)))))
                   (console-backward width)
                   (console-redraw-tail right width))))
              ((4 :delete)
               (cond (right (let ((width (console-width (list (pop right))))) (console-redraw-tail right width)))
                     ((and (eql key 4) (null left)) (set-listener-color :output) (return-from console-read-line-chars :eof))))
              (11 (when right (setq killed right right nil) (console-redraw-tail nil (console-width killed))))
              (21 (erase-left nil))
              (23 (erase-left (member #\Space (member-if-not (lambda (c) (char= c #\Space)) left))))
              (25 (when killed
                    (console-echo-chars killed)
                    (setq left (revappend killed left))
                    (console-redraw-tail right 0)))
              (16 (when older
                    (push (cons left right) newer)
                    (recall (reverse (pop older)) nil)))
              (14 (when newer
                    (push (revappend left right) older)
                    (let ((saved (pop newer))) (recall (car saved) (cdr saved)))))
              (otherwise
               (when (and (integerp key) (>= key 32))
                 (push (code-char key) left)
                 (write-utf-8 (code-char key))
                 (cond (right (console-redraw-tail right 0))
                       ((and *listener-reading* (= key 41))
                        (let ((line (reverse left)))
                          (when (and (nth-value 2 (listener-line-state line))
                                     (not (listener-prose? line)))
                            (return-from console-read-line-chars (console-submit-line line t))))))))))
          (edit))))))

(defun console-enable-input ()
  "Makes the console read typed lines (COM1, and the keyboards of a console kernel) and keep the
framebuffer's scrollback."
  (scrollback-start)
  (let ((s *console*))
    (setf (stream/in s)
          (lambda ()
            (unless *console-line*
              (setq *console-line* (call-with-keyboard #'console-read-line-chars))
              (setf (stream/column s) 0))
            (if (eq *console-line* :eof)
                (progn (setq *console-line* nil) nil)
                (pop *console-line*))))
    t))
(defvar *standard-output* *console*
  "Default output stream used when an output designator is NIL.")
(defvar *standard-input* *console*
  "Default input stream used when an input designator is NIL.")
(defvar *error-output* *console*
  "Destination for error reports and diagnostic messages.")
(defvar *trace-output* *console*
  "Destination for tracing output, initially the console.")
(defvar *terminal-io* *console*
  "Terminal stream selected by the stream designator T for both input and output.")
(defvar *debug-io* *console*
  "Bidirectional stream for debugger interaction.")
(defvar *query-io* *console*
  "Bidirectional stream for prompts and replies such as YES-OR-NO-P.")

;;; ---- stream designators

(defvar *output-stream-adapter* nil
  "Optional resolver for extensible output streams, installed by Trivial Gray Streams.")

(defvar *input-stream-adapter* nil
  "Optional resolver for extensible input streams, installed by Trivial Gray Streams.")

(defvar *extensible-stream-predicate* nil
  "Recognize non-native streams without constructing an adapter.")

(defun streamp (object)
  "Recognize native streams and registered extensible streams."
  (or (native-stream? object)
      (and *extensible-stream-predicate* (funcall *extensible-stream-predicate* object))))

(defun resolve-output-stream (designator)
  "Resolve an output designator, mapping NIL to standard output and T to terminal I/O."
  (let ((stream (cond ((null designator) *standard-output*)
                      ((eq designator t) *terminal-io*)
                      (t designator))))
    (or (and (native-stream? stream) stream)
        (and *output-stream-adapter* (funcall *output-stream-adapter* stream))
        (error 'type-error :datum designator :expected-type 'stream-designator))))

(defun input-stream-source (stream)
  "Return a native source for STREAM, or NIL for an invalid input stream."
  (or (and (native-stream? stream) stream)
      (and *input-stream-adapter* (funcall *input-stream-adapter* stream))))

(defun resolve-input-stream (designator)
  "Resolve an input designator, mapping NIL to standard input and T to terminal I/O."
  (let ((stream (cond ((null designator) *standard-input*)
                      ((eq designator t) *terminal-io*)
                      (t designator))))
    (or (input-stream-source stream)
        (error 'type-error :datum designator :expected-type 'stream-designator))))

(defun seal-stream (s)
  "Mark S closed: what it had for input and output now signals, so that the operations need no check of their own.
The console's stays usable, or closing *STANDARD-OUTPUT* would leave the debugger mute."
  (setf (stream/open s) nil)
  (unless (typep s 'console-stream)
    (flet ((closed (&rest arguments)
             "Signal that S is closed, whatever was asked of it."
             (declare (ignore arguments))
             (error 'simple-stream-error :stream s :format-control "~S is closed." :format-arguments (list s))))
      ;; a direction S never had stays NIL: INPUT-STREAM-P and OUTPUT-STREAM-P still answer
      (when (stream/in s) (setf (stream/in s) #'closed))
      (when (stream/out s) (setf (stream/out s) #'closed))
      (when (stream/string-out s) (setf (stream/string-out s) #'closed))
      (setf (stream/pending s) nil (stream/unread-fn s) #'closed (stream/listen-fn s) #'closed (stream/flush-fn s) #'closed)))
  s)

;;; ---- the primitive operations

(defun stream-write-char (s c)
  "Pass C to the output function of S, update the column and return C."
  (let ((out (stream/out s)))
    (unless out (error 'simple-stream-error :stream s :format-control "~S is not an output stream." :format-arguments (list s)))
    (funcall out c)
    (if (eql c #\Newline)
        (setf (stream/column s) 0)
        (setf (stream/column s) (+ (stream/column s) 1)))
    c))

(defun stream-read-char (s)
  "The next character of S, or NIL at end of file."
  (let ((pending (stream/pending s)))
    (if pending
        (progn (setf (stream/pending s) nil) pending)
        (let ((in (stream/in s)))
          (unless in (error 'simple-stream-error :stream s :format-control "~S is not an input stream." :format-arguments (list s)))
          (let ((c (funcall in)))
            (when (eql c #\Newline) (setf (stream/line-number s) (+ (stream/line-number s) 1)))
            c)))))

(defun stream-unread-char (s c)
  "Push C back through the stream hook or save it in the pending slot."
  (if (stream/unread-fn s)
      (funcall (stream/unread-fn s) c)
      (setf (stream/pending s) c))
  nil)

(defun current-stream-column (s)
  "Return the delegated output column when available, otherwise the column tracked on S."
  (if (stream/column-fn s) (funcall (stream/column-fn s)) (stream/column s)))

;;; ---- constructors

(defun make-string-output-stream (&key (element-type 'character))
  "Create a stream that accumulates characters for GET-OUTPUT-STREAM-STRING."
  (let ((s (build-string-output-stream)))
    ;; a BASE-CHAR stream's strings are base strings
    (setf (stream/etype s) (if (eq (upgrade-element-type element-type) 'base-char) 'base-char 'character))
    (setf (stream/out s) (lambda (c) (vector-push-extend c (string-output-buffer/buffer s))))
    s))

(defun get-output-stream-string (s)
  "Return the characters collected on S and reset its buffer and column."
  (let* ((buffer (string-output-buffer/buffer s))
         (result (subseq buffer 0)))
    (setf (fill-pointer buffer) 0)
    (setf (stream/column s) 0)
    (coerce result (if (eq (stream/etype s) 'base-char) 'simple-base-string 'simple-string))))

(defun make-string-input-stream (string &optional (start 0) end)
  "Read characters from STRING between START and the exclusive END through a new stream."
  (let* ((string (string string))
         (s (build-string-input-stream string start (or end (length string)))))
    (setf (stream/in s)
          (lambda ()
            (let ((i (string-input-buffer/index s)))
              (if (< i (string-input-buffer/end s))
                  (progn (setf (string-input-buffer/index s) (+ i 1)) (char string i))
                  nil))))
    (setf (stream/unread-fn s)
          (lambda (c) (declare (ignore c)) (setf (string-input-buffer/index s) (- (string-input-buffer/index s) 1))))
    (setf (stream/listen-fn s) (lambda () (< (string-input-buffer/index s) (string-input-buffer/end s))))
    s))

(defun make-synonym-stream (symbol)
  "Create a stream that delegates character operations to the current value of SYMBOL."
  (unless (symbolp symbol) (error 'type-error :datum symbol :expected-type 'symbol))
  (let ((s (build-synonym-stream symbol)))
    (setf (stream/out s) (lambda (c) (stream-write-char (symbol-value symbol) c)))
    (setf (stream/in s) (lambda () (stream-read-char (symbol-value symbol))))
    (setf (stream/unread-fn s) (lambda (c) (stream-unread-char (symbol-value symbol) c)))
    (setf (stream/listen-fn s) (lambda () (listen (symbol-value symbol))))
    (setf (stream/column-fn s) (lambda () (current-stream-column (symbol-value symbol))))
    s))

(defun make-broadcast-stream (&rest streams)
  "Send each written character to all supplied output streams in order."
  (dolist (x streams) (unless (output-stream-p x) (error 'type-error :datum x :expected-type 'output-stream)))
  (let ((s (build-broadcast-stream streams)))
    (setf (stream/out s) (lambda (c) (dolist (x streams) (stream-write-char x c))))
    (setf (stream/column-fn s) (lambda () (if streams (current-stream-column (car (last streams))) 0)))
    s))

(defun make-concatenated-stream (&rest streams)
  "Read from successive input streams, dropping each component when it reaches EOF."
  (dolist (x streams) (unless (input-stream-p x) (error 'type-error :datum x :expected-type 'input-stream)))
  (let ((s (build-concatenated-stream streams)))
    (setf (stream/in s)
          (lambda ()
            (do () ((null (concatenated-stream/streams s)) nil)
              (let ((c (stream-read-char (car (concatenated-stream/streams s)))))
                (when c (return c))
                (setf (concatenated-stream/streams s) (cdr (concatenated-stream/streams s)))))))
    (setf (stream/unread-fn s)
          (lambda (c) (if (concatenated-stream/streams s)
                          (stream-unread-char (car (concatenated-stream/streams s)) c)
                          (setf (stream/pending s) c))))
    ;; a character is ready if one is in the first component not yet at its end
    (setf (stream/listen-fn s)
          (lambda ()
            (do () ((null (concatenated-stream/streams s)) nil)
              (unless (eq (peek-char nil (car (concatenated-stream/streams s)) nil :eof) :eof) (return t))
              (setf (concatenated-stream/streams s) (cdr (concatenated-stream/streams s))))))
    s))

(defun make-two-way-stream (input output)
  "Combine INPUT for reading and OUTPUT for writing and column tracking."
  (unless (input-stream-p input) (error 'type-error :datum input :expected-type 'input-stream))
  (unless (output-stream-p output) (error 'type-error :datum output :expected-type 'output-stream))
  (let ((s (build-two-way-stream input output)))
    (setf (stream/out s) (lambda (c) (stream-write-char output c)))
    (setf (stream/in s) (lambda () (stream-read-char input)))
    (setf (stream/unread-fn s) (lambda (c) (stream-unread-char input c)))
    (setf (stream/listen-fn s) (lambda () (listen input)))
    (setf (stream/column-fn s) (lambda () (current-stream-column output)))
    s))

(defvar *peeking* nil "True while PEEK-CHAR reads: an echo stream echoes a character when it is consumed.")

(defun make-echo-stream (input output)
  "Create a stream that copies consumed input to OUTPUT without echoing a peek twice."
  ;; UNECHOED: a character PEEK-CHAR read and did not echo; echoed once something consumes it
  (let ((s (build-echo-stream input output)) (unread nil) (unechoed nil))
    (setf (stream/out s) (lambda (c) (stream-write-char output c)))
    (setf (stream/in s)
          (lambda ()
            (if unread
                (let ((c unread))
                  (setq unread nil)
                  (when (and unechoed (not *peeking*))
                    (stream-write-char output unechoed)
                    (setq unechoed nil))
                  c)
                (progn
                  (when unechoed (stream-write-char output unechoed) (setq unechoed nil))
                  (let ((c (stream-read-char input)))
                    (when c (if *peeking* (setq unechoed c) (stream-write-char output c)))
                    c)))))
    (setf (stream/unread-fn s) (lambda (c) (setq unread c)))
    (setf (stream/listen-fn s) (lambda () (or unread (listen input))))
    (setf (stream/column-fn s) (lambda () (current-stream-column output)))
    s))

;;; ---- predicates and accessors

(defun input-stream-p (s)
  "Test whether S supports input, resolving the current target of a synonym stream."
  (check-stream s)
  (if (typep s 'synonym-stream)
      (input-stream-p (symbol-value (synonym-stream/symbol s)))
      (and (stream/in s) (not (typep s 'broadcast-stream)) t)))

(defun output-stream-p (s)
  "Test whether S supports output, following synonym streams to their targets."
  (check-stream s)
  (if (typep s 'synonym-stream)
      (output-stream-p (symbol-value (synonym-stream/symbol s)))
      (and (stream/out s) (not (typep s 'concatenated-stream)) t)))

(defun open-stream-p (s)
  "Return the open flag of S after checking that it is a stream."
  (check-stream s)
  (stream/open s))

(defun interactive-stream-p (s)
  "Return true for console streams and false for other streams."
  (unless (streamp s) (error 'type-error :datum s :expected-type 'stream))
  (typep s 'console-stream))

(defun stream-element-type (s)
  "Return the element type of S, consulting the relevant component of a composite stream."
  (check-stream s)
  ;; a composite stream transfers what its components do
  (cond ((typep s 'broadcast-stream)
         (let ((l (broadcast-stream/streams s))) (if l (stream-element-type (car (last l))) t)))
        ((typep s 'synonym-stream) (stream-element-type (symbol-value (synonym-stream/symbol s))))
        ((typep s 'two-way-stream) (stream-element-type (two-way-stream/input-stream s)))
        ((typep s 'echo-stream) (stream-element-type (echo-stream/input-stream s)))
        ((typep s 'concatenated-stream)
         (let ((l (concatenated-stream/streams s))) (if l (stream-element-type (car l)) t)))
        (t (stream/etype s))))

(defun stream-external-format (s)
  "Return :DEFAULT; this accessor does not distinguish external encodings."
  (declare (ignore s)) :default)

(defun close (stream &key abort)
  "Discard uncommitted file output, or a connection's unsent output, on ABORT. Always release non-file resources."
  (check-stream stream)
  (when (stream/open stream)
    (cond ((file-stream? stream) (unless abort (file-write-back stream)))
          ((and abort (stream/abort-fn stream)) (funcall (stream/abort-fn stream)))
          ((stream/close-fn stream) (funcall (stream/close-fn stream))))
    (seal-stream stream))
  t)

;;; ---- character input (CLHS 21.2)

(defun handle-end-of-file (stream eof-error-p eof-value)
  "Signal END-OF-FILE on STREAM when EOF-ERROR-P is true, otherwise return EOF-VALUE."
  (if eof-error-p (error 'end-of-file :stream stream) eof-value))

(defun read-char (&optional stream (eof-error-p t) eof-value recursive-p)
  "Read one character from STREAM or apply the requested end-of-file policy."
  (declare (ignore recursive-p))
  (let* ((s (resolve-input-stream stream)) (c (stream-read-char s)))
    (if c c (handle-end-of-file s eof-error-p eof-value))))

(defun read-char-no-hang (&optional stream (eof-error-p t) eof-value recursive-p)
  "Delegate to READ-CHAR; this implementation may wait for input."
  (read-char stream eof-error-p eof-value recursive-p))

(defun unread-char (character &optional stream)
  "Make CHARACTER available again for the next read from STREAM and return NIL."
  (stream-unread-char (resolve-input-stream stream) character))

(defun peek-char (&optional peek-type stream (eof-error-p t) eof-value recursive-p)
  "Leave the selected character unread, optionally skipping whitespace or scanning to a given character."
  (declare (ignore recursive-p))
  (let ((s (resolve-input-stream stream)))
    (do () (nil)
      (let ((c (let ((*peeking* t)) (stream-read-char s))))
        (cond ((null c) (return (handle-end-of-file s eof-error-p eof-value)))
              ((or (null peek-type)
                   ;; whitespace[2] is what the current readtable says (CLHS PEEK-CHAR)
                   (and (eq peek-type t)
                        (not (if (fboundp 'syntax)
                                 (eq (syntax c *readtable*) :whitespace)
                                 (whitespace-char? c))))
                   (and (characterp peek-type) (char= c peek-type)))
               (stream-unread-char s c)
               (return c)))))))

(defun listen (&optional stream)
  "Check for pending input, a positive readiness hook or unread file data."
  (let ((s (resolve-input-stream stream)))
    (cond ((stream/pending s) t)
          ((stream/listen-fn s) (funcall (stream/listen-fn s)))
          ((typep s 'file-stream) (< (file-stream/position s) (file-length s)))
          (t nil))))

(defun clear-input (&optional stream)
  "Resolve the input designator and return NIL without discarding buffered data."
  (resolve-input-stream stream) nil)

(defun file-stream-text-data (s direction)
  "The data of S if S is a character file stream open for DIRECTION (:INPUT or :OUTPUT), with no
character pending, whose data a line can be read from or written to by index: a string, or for input
octets; else NIL."
  (and (typep s 'file-stream) (stream/open s) (null (stream/pending s))
       (member (stream/etype s) '(character base-char :default))
       (let ((data (file-stream/data s)))
         (and data (array-header? data)
              (if (eq direction :input)
                  (and (stream/in s) (member (file-stream/direction s) '(:input :io))
                       (or (eq (array-header/element-type data) 'character) (%octet-data data)))
                  (and (stream/out s) (member (file-stream/direction s) '(:output :io))
                       (eq (array-header/element-type data) 'character)))
              data))))

(defun file-stream-read-line (s data)
  "Read a line by index, returning :EOF at end or NIL to request general UTF-8 decoding."
  ;; READ-LINE from a file stream's data by index: :EOF at the end; NIL when the line holds a byte
  ;; of 128 or more (UTF-8: the general path decodes it); else the line and whether it lacked a newline
  (let* ((start (file-stream/position s)) (fill (array-header/fill-pointer data))
         (octets (%octet-data data)) (end start))
    (when (>= start fill) (return-from file-stream-read-line :eof))
    (if octets
        (do () ((>= end fill))
          (let ((b (%octet-ref octets end)))
            (when (= b 10) (return))
            (when (>= b 128) (return-from file-stream-read-line nil)))
          (setq end (+ end 1)))
        (let ((chars (array-header/data data)))
          (do () ((or (>= end fill) (char= (schar chars end) #\Newline)))
            (setq end (+ end 1)))))
    (let ((line (make-string (- end start))) (newline (< end fill)))
      (if octets
          (dotimes (k (- end start)) (setf (schar line k) (code-char (%octet-ref octets (+ start k)))))
          (replace line data :start2 start :end2 end))
      (setf (file-stream/position s) (if newline (+ end 1) end))
      (when newline (setf (stream/line-number s) (+ (stream/line-number s) 1)))
      (values line (not newline)))))

(defun read-line (&optional stream (eof-error-p t) eof-value recursive-p)
  "Return a line without its terminating newline and a flag indicating a missing newline."
  (declare (ignore recursive-p))
  (let ((data (file-stream-text-data (resolve-input-stream stream) :input)))
    (when data
      (multiple-value-bind (line missing-newline-p) (file-stream-read-line (resolve-input-stream stream) data)
        (cond ((eq line :eof)
               (return-from read-line (values (handle-end-of-file (resolve-input-stream stream) eof-error-p eof-value) t)))
              (line (return-from read-line (values line missing-newline-p)))))))
  (let ((s (resolve-input-stream stream))
        (buffer (make-array 80 :element-type 'character :fill-pointer 0 :adjustable t)))
    (do () (nil)
      (let ((c (stream-read-char s)))
        (cond ((null c)
               (return (if (= (fill-pointer buffer) 0)
                           (values (handle-end-of-file s eof-error-p eof-value) t)
                           (values (coerce buffer 'simple-string) t))))
              ((char= c #\Newline) (return (values (coerce buffer 'simple-string) nil)))
              (t (vector-push-extend c buffer)))))))

(defun binary-stream? (s)
  "Test whether S transfers integer elements rather than characters."
  (let ((type (stream-element-type s)))
    (and type (not (eq type 'character)) (not (eq type t)) (or (equal type '(unsigned-byte 8)) (subtypep type 'integer)))))

(defun file-stream-bulk? (s direction)
  "Whether a sequence transfer on S can go straight to its data: a binary file stream open for
DIRECTION (:INPUT or :OUTPUT)."
  (and (typep s 'file-stream) (stream/open s) (file-stream/data s)
       (if (eq direction :input)
           (and (stream/in s) (member (file-stream/direction s) '(:input :io)))
           (and (stream/out s) (member (file-stream/direction s) '(:output :io))))
       (binary-stream? s)))

(defun file-stream-read (s sequence start end)
  "Copy binary file data into SEQUENCE, advance the file position and return the next sequence index."
  ;; READ-SEQUENCE from a binary file stream: from its data by index (a character of a text file read
  ;; as bytes is its code, as READ-BYTE gives it)
  (let* ((data (file-stream/data s)) (i (file-stream/position s))
         (n (max 0 (min (- end start) (- (fill-pointer data) i)))))
    (if (%octet-data data)
        (replace sequence data :start1 start :start2 i :end2 (+ i n))
        (dotimes (k n)
          (let ((e (aref data (+ i k))))
            (setf (aref sequence (+ start k)) (if (characterp e) (char-code e) e)))))
    (setf (file-stream/position s) (+ i n))
    (+ start n)))

(defun file-stream-write (s sequence start end)
  "Validate and copy integers into the file buffer, growing it as needed and marking it dirty."
  ;; WRITE-SEQUENCE to a binary file stream: the integers into its data at its position, the data
  ;; grown once
  (dotimes (k (- end start))
    (let ((e (aref sequence (+ start k))))
      (unless (integerp e) (error 'type-error :datum e :expected-type 'integer))
      (when (file-stream/codec s) (check-file-element e (file-stream/codec s)))))
  (let* ((data (file-stream/data s)) (i (file-stream/position s)) (new-end (+ i (- end start))))
    (when (> new-end (fill-pointer data))
      (let ((dimension (array-dimension data 0)))
        (when (> new-end dimension)
          (adjust-array data (max new-end (* 2 dimension) 16))))
      (setf (fill-pointer data) new-end))
    (replace data sequence :start1 i :start2 start :end2 end)
    (setf (file-stream/position s) new-end (file-stream/dirty s) t)))

(defun read-sequence (sequence stream &key (start 0) end)
  "Fill the selected range of SEQUENCE until END or EOF and return the first unfilled index."
  (let* ((s (resolve-input-stream stream)) (binary (binary-stream? s)))
    (multiple-value-bind (start end) (bounds sequence start end)
      (when (and (stream/open s) (stream/sequence-in s) (not (stream/pending s)))
        (return-from read-sequence (funcall (stream/sequence-in s) sequence start end)))
      (when (and (vectorp sequence) (file-stream-bulk? s :input))
        (return-from read-sequence (file-stream-read s sequence start end)))
      (do ((i start (+ i 1))) ((>= i end) i)
        (let ((c (stream-read-char s)))
          (unless c (return i))
          (setf (elt sequence i) (cond ((and binary (characterp c)) (char-code c))
                                       ((and (not binary) (integerp c)) (code-char c))
                                       (t c))))))))

;;; ---- character output

(defun write-char (character &optional stream)
  "Write CHARACTER to the designated stream and return CHARACTER."
  (stream-write-char (resolve-output-stream stream) character))

(defun update-output-column (stream string start end)
  "Account for a bulk write that bypassed STREAM-WRITE-CHAR."
  (let ((newline (position #\Newline string :start start :end end :from-end t)))
    (setf (stream/column stream) (if newline (- end newline 1) (+ (stream/column stream) (- end start))))))

(defun write-string (string &optional stream &key (start 0) end)
  "Write the selected substring to STREAM and return the original STRING."
  (let ((s (resolve-output-stream stream)))
    (multiple-value-bind (start end) (bounds string start end)
      (when (stream/string-out s)
        (funcall (stream/string-out s) string start end)
        (update-output-column s string start end)
        (return-from write-string string))
      (let ((data (and (stringp string) (file-stream-text-data s :output))))
        (if data
            ;; a character file stream: the range into its data at its position in one copy
            (let* ((i (file-stream/position s)) (new-end (+ i (- end start))))
              (when (> new-end (array-header/fill-pointer data))
                (let ((dimension (car (array-header/dimensions data))))
                  (when (> new-end dimension)
                    (adjust-array data (max new-end (* 2 dimension) 16))))
                (setf (array-header/fill-pointer data) new-end))
              (replace data string :start1 i :start2 start :end2 end)
              (setf (file-stream/position s) new-end (file-stream/dirty s) t)
              (update-output-column s string start end))
            (do ((i start (+ i 1))) ((>= i end)) (stream-write-char s (char string i)))))))
  string)

(defun write-line (string &optional stream &key (start 0) end)
  "Write the selected substring followed by a newline and return STRING."
  (write-string string stream :start start :end end)
  (write-char #\Newline stream)
  string)

(defun terpri (&optional stream)
  "Write one newline to STREAM and return NIL."
  (write-char #\Newline stream) nil)

(defun fresh-line (&optional stream)
  "Write a newline only if the output column is nonzero and report whether one was written."
  (let ((s (resolve-output-stream stream)))
    (if (= (current-stream-column s) 0)
        nil
        (progn (stream-write-char s #\Newline) t))))

(defun file-write-back (s)
  "Commit an open dirty output file through its close hook without closing the stream."
  ;; FINISH-OUTPUT and normal CLOSE share this commit point.
  (when (and (typep s 'file-stream) (stream/open s) (member (file-stream/direction s) '(:output :io))
             (stream/close-fn s) (file-stream/dirty s))
    (funcall (stream/close-fn s))
    (setf (file-stream/dirty s) nil)))

(defun stream-flush (s)
  "Invoke the stream flush hook or write back a dirty file when no hook is installed."
  (if (stream/flush-fn s) (funcall (stream/flush-fn s)) (file-write-back s)))

(defun finish-output (&optional stream)
  "Flush STREAM, including any pending file write-back, and return NIL."
  (stream-flush (resolve-output-stream stream)) nil)

(defun force-output (&optional stream)
  "Invoke the output flush hook without committing ordinary file buffers."
  ;; only initiates output (CLHS): a stream with its own flush function (a TCP stream) sends now; a
  ;; file stream's contents wait for FINISH-OUTPUT or CLOSE (Quicklisp's CDB writer forces output
  ;; after each of its thousands of records)
  (let ((s (resolve-output-stream stream)))
    (when (stream/flush-fn s) (funcall (stream/flush-fn s))))
  nil)

(defun clear-output (&optional stream)
  "Resolve the output designator and return NIL without discarding pending output."
  (resolve-output-stream stream) nil)

(defun write-sequence (sequence stream &key (start 0) end)
  "Write the specified range as bytes or characters according to STREAM and return SEQUENCE."
  (let ((s (resolve-output-stream stream)))
    (multiple-value-bind (start end) (bounds sequence start end)
      (if (binary-stream? s)
          (if (and (vectorp sequence) (file-stream-bulk? s :output))
              (file-stream-write s sequence start end)
              (do ((i start (+ i 1))) ((>= i end))
                (let ((byte (elt sequence i)))
                  (unless (integerp byte) (error 'type-error :datum byte :expected-type 'integer))
                  (stream-write-char s byte))))
          (do ((i start (+ i 1))) ((>= i end)) (stream-write-char s (check-char (elt sequence i)))))))
  sequence)

(defun read-byte (stream &optional (eof-error-p t) eof-value)
  "Read an integer or the code of a character, applying the requested EOF policy."
  ;; a file stream holds the integers themselves; another stream gives character codes
  (let ((c (stream-read-char (or (input-stream-source stream)
                                 (error 'type-error :datum stream :expected-type 'stream)))))
    (cond ((null c) (handle-end-of-file stream eof-error-p eof-value))
          ((integerp c) c)
          (t (char-code c)))))

(defun write-byte (byte stream)
  "Write an integer directly to a file or binary stream, or as a character elsewhere, and return it."
  (unless (integerp byte) (error 'type-error :datum byte :expected-type 'integer))
  (stream-write-char (check-stream stream) (if (or (typep stream 'file-stream) (binary-stream? stream)) byte (code-char byte)))
  byte)
(deftype stream-designator ()
  "A stream or one of the shorthand designators NIL and T accepted by I/O functions."
  '(or stream (member nil t)))

(defun check-stream (s)
  "Return S if it is a stream, rejecting non-stream designators with a type error."
  (if (native-stream? s) s (error 'type-error :datum s :expected-type 'stream)))

(defun file-position (stream &optional (position nil position-p))
  "Query the stream position or attempt to set it, returning NIL for unsupported operations."
  (cond ((typep stream 'file-stream)
         (if position-p
             (let ((p (case position (:start 0) (:end (file-length stream)) (t position))))
               (if (<= 0 p (file-length stream))
                   (progn (setf (file-stream/position stream) p) t)
                   nil))
             (file-stream/position stream)))
        ((typep stream 'string-input-buffer)
         (if position-p
             (progn (setf (string-input-buffer/index stream) (if (eq position :start) 0 position)) t)
             (string-input-buffer/index stream)))
        ((typep stream 'string-output-buffer)
         (if position-p nil (fill-pointer (string-output-buffer/buffer stream))))
        ;; a broadcast stream answers for its last component, or 0 (CLHS BROADCAST-STREAM)
        ((typep stream 'broadcast-stream)
         (let ((l (broadcast-stream/streams stream)))
           (cond (l (if position-p (file-position (car (last l)) position) (file-position (car (last l)))))
                 (position-p nil)
                 (t 0))))
        (t nil)))

(defun file-length (stream)
  "Return a file buffer's length, following synonyms and the last broadcast component."
  (cond ((typep stream 'file-stream) (or (file-stream/length stream) (fill-pointer (file-stream/data stream))))
        ;; a broadcast stream answers for its last component, or 0 (CLHS FILE-LENGTH)
        ((typep stream 'broadcast-stream)
         (let ((l (broadcast-stream/streams stream))) (if l (file-length (car (last l))) 0)))
        ((typep stream 'synonym-stream) (file-length (symbol-value (synonym-stream/symbol stream))))
        (t (error 'type-error :datum stream :expected-type '(or file-stream synonym-stream broadcast-stream)))))

(defun file-string-length (stream object)
  "Count character positions for OBJECT, returning one for an empty broadcast stream."
  ;; an empty broadcast stream answers 1 (CLHS BROADCAST-STREAM)
  (cond ((and (typep stream 'broadcast-stream) (null (broadcast-stream/streams stream))) 1)
        ((typep stream 'broadcast-stream) (file-string-length (car (last (broadcast-stream/streams stream))) object))
        ((characterp object) 1)
        (t (length object))))

(defun ask-until-answered (control arguments choices yes no)
  "Prompt on *QUERY-IO* with CONTROL (or nothing, when it is NIL), ARGUMENTS and CHOICES until the reply
is one of the strings YES (then return T) or NO (then NIL), ignoring case and blanks around it.  The end
of the input is a no: nobody is there to ask again."
  ;; the listener's READ leaves the end of its line, which is no answer
  (when (and (eq *query-io* *console*) (equal *console-line* '(#\Newline))) (setq *console-line* nil))
  (let ((*prompt-reading* t))
    (let ask ()
      (when control
        (fresh-line *query-io*)
        (apply #'format *query-io* control arguments)
        (format *query-io* " (~A) " choices)
        (finish-output *query-io*))
      (let ((line (read-line *query-io* nil nil)))
        (when line
          (let ((reply (string-trim '(#\Space #\Tab #\Return) line)))
            (cond ((member reply yes :test #'string-equal) t)
                  ((member reply no :test #'string-equal) nil)
                  (t (format *query-io* "~&Please answer ~A.~%" choices)
                     (ask)))))))))

(defun y-or-n-p (&optional control &rest arguments)
  "Optionally prompt on *QUERY-IO* and ask until the reply is y (or yes) or n (or no)."
  (ask-until-answered control arguments "y or n" '("y" "yes") '("n" "no")))

(defun yes-or-no-p (&optional control &rest arguments)
  "Optionally prompt on *QUERY-IO* and ask until the reply is yes or no in full."
  (ask-until-answered control arguments "yes or no" '("yes") '("no")))
