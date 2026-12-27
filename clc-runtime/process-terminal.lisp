;;; -*- mode: lisp; -*-
;;;; Foreign programs: the console as a terminal (D91).
;;;; Part of the foreign-program runtime begun in processes.lisp.

(in-package "DJOS-SYSTEM")

;;; The console as a terminal (D91): termios, a line discipline run by an input thread while a
;;; program holds the console, and reads that block on the task's wake word

(defun tty-default-cc ()
  "Linux's default c_cc: VINTR ^C, VQUIT ^\\, VERASE DEL, VKILL ^U, VEOF ^D, VMIN 1, VSTART ^Q,
VSTOP ^S, VSUSP ^Z, VREPRINT ^R, VDISCARD ^O, VWERASE ^W, VLNEXT ^V."
  (let ((cc (zero-octets 19)))
    (do ((pairs '(0 3 1 28 2 127 3 21 4 4 6 1 8 17 9 19 10 26 12 18 13 15 14 23 15 22) (cddr pairs)))
        ((null pairs) cc)
      (setf (aref cc (first pairs)) (second pairs)))))

(defstruct (tty (:conc-name tty/) (:predicate tty?) (:constructor make-tty ()) (:copier nil))
  "The console terminal's termios settings, dimensions, job control state and line discipline buffers."
  ;; Linux's defaults: ICRNL IXON; OPOST ONLCR; B38400 CS8 CREAD; ISIG ICANON ECHO ECHOE ECHOK
  ;; IEXTEN ECHOCTL ECHOKE
  (iflag #x500) (oflag #x5) (cflag #xBF) (lflag #x8A3B)
  (cc (tty-default-cc))
  (rows 24) (columns 80)
  (pgrp 0) (sid 0)                      ; the foreground process group and the session
  (line '())                            ; the canonical line being edited, its bytes last first
  (queue '())                           ; what readers take: octet vectors and :EOF, first first
  (puts 0)                              ; how many times something was put there, for edge-triggered epoll
  (waiters '())                         ; the tasks blocked on it
  (leader nil)                          ; the process holding the console: input runs while it lives
  (lock (make-mutex :name "terminal") :read-only t))

(defvar *console-tty* nil "The console's TTY, made when a program first holds it (D91).")

(defun console-tty ()
  "Return the shared console terminal, creating it on first use."
  (or *console-tty* (setq *console-tty* (make-tty))))

(defun console-held? ()
  "True while a program holds the console's terminal: its input thread then owns the keyboards,
and the listener's reader must not take bytes meant for the program."
  (let ((leader (and *console-tty* (tty/leader *console-tty*))))
    (and leader (not (process-ended? leader)))))
(defun tty-wake (terminal)
  "Wake all tasks on TERMINAL's waiter list so they can recheck input availability."
  (dolist (task (call-with-mutex (tty/lock terminal) (lambda () (tty/waiters terminal))))
    (wake-task task)))

(defun tty-echo (bytes)
  "Writes BYTES (a list of octets) on the console, as the terminal's echo."
  (when bytes
    (call-with-masked-mutex *output-lock* (lambda () (dolist (b bytes) (console-output-byte b))))))

(defun tty-signal (terminal signal)
  "Sends SIGNAL to every live process of the terminal's foreground process group."
  (let ((pgrp (tty/pgrp terminal)))
    (dolist (p (all-processes))
      (when (and (= (process/pgid p) pgrp) (not (process-ended? p)))
        (signal-process p signal)))))

(defun tty-input (terminal byte)
  "One byte typed on the console, through the line discipline (D91): ICRNL, the signal characters
under ISIG, editing and lines under ICANON, else the byte as it is; echoed under ECHO."
  (let* ((iflag (tty/iflag terminal)) (lflag (tty/lflag terminal)) (cc (tty/cc terminal))
         (echo-on (logtest lflag +echo+)) (echo '()) (signal nil))
    (flet ((is (index) (and (/= (aref cc index) 0) (= byte (aref cc index))))
           (show (b)                     ; a byte as echoed: ^X for a control character under ECHOCTL
             (if (and (< b 32) (/= b 9) (/= b 10) (logtest lflag +echoctl+)) (list 94 (+ b 64)) (list b))))
      (cond ((and (= byte 13) (logtest iflag +igncr+)) (setq byte nil))
            ((and (= byte 13) (logtest iflag +icrnl+)) (setq byte 10))
            ((and (= byte 10) (logtest iflag +inlcr+)) (setq byte 13)))
      (when byte
        (call-with-mutex
         (tty/lock terminal)
         (lambda ()
           (flet ((deliver (item)
                    (setf (tty/queue terminal) (append (tty/queue terminal) (list item)))
                    (incf (tty/puts terminal)))
                  (line () (coerce (reverse (tty/line terminal)) '(simple-array (unsigned-byte 8) (*)))))
             (cond ((and (logtest lflag +isig+) (or (is +vintr+) (is +vquit+) (is +vsusp+)))
                    (setq signal (cond ((is +vintr+) +sigint+) ((is +vquit+) +sigquit+) (t +sigtstp+)))
                    (unless (logtest lflag +noflsh+) (setf (tty/line terminal) '()))
                    (when echo-on (setq echo (show byte))))
                   ((not (logtest lflag +icanon+))                                 ; raw
                    (deliver (make-array 1 :element-type '(unsigned-byte 8) :initial-element byte))
                    (when echo-on (setq echo (show byte))))
                   ((or (is +verase+) (= byte 8))
                    (when (tty/line terminal)
                      (let ((b (first (tty/line terminal))))
                        (setf (tty/line terminal) (rest (tty/line terminal)))
                        (when echo-on
                          (setq echo (if (and (< b 32) (logtest lflag +echoctl+)) '(8 8 32 32 8 8) '(8 32 8)))))))
                   ((or (is +vkill+) (is +vwerase+))
                    ;; VKILL erases the line; VWERASE the spaces before the cursor, then the word
                    (let ((word (is +vwerase+)) (seen-word nil))
                      (do () ((or (null (tty/line terminal))
                                  (and word seen-word (= (first (tty/line terminal)) 32))))
                        (when (/= (first (tty/line terminal)) 32) (setq seen-word t))
                        (setf (tty/line terminal) (rest (tty/line terminal)))
                        (when echo-on (setq echo (append echo '(8 32 8)))))))
                   ((is +veof+)
                    (deliver (if (tty/line terminal) (line) :eof))
                    (setf (tty/line terminal) '()))
                   ((or (= byte 10) (is +veol+) (is +veol2+))                     ; a line's end
                    (setf (tty/line terminal) (cons byte (tty/line terminal)))
                    (deliver (line))
                    (setf (tty/line terminal) '())
                    (when (or echo-on (logtest lflag +echonl+)) (setq echo (list 10))))
                   (t (setf (tty/line terminal) (cons byte (tty/line terminal)))
                      (when echo-on (setq echo (show byte))))))))
        (tty-echo echo)
        (when signal (tty-signal terminal signal))
        (tty-wake terminal)))))

(defun tty-run-input (terminal)
  "The terminal's input thread: the console's bytes through TTY-INPUT while the process that
holds the console lives.  It polls as CONSOLE-READ-BYTE does, waking at least every 10 ticks to
look whether that process ended, so it never takes a byte meant for the listener."
  (let ((leader (tty/leader terminal)))
    (do () ((or (null leader) (process-ended? leader)))
      (unless *keyboard-owner* (arm-console-input))
      (let* ((word (interrupt-counter-address *console-vector*))
             (seen (%mem-ref32 word))
             (b (input-poll)))
        (if (>= b 0) (tty-input terminal b) (%wait-word word seen 10))))))

(defun tty-attach (terminal process)
  "Makes PROCESS hold the console's TERMINAL: the leader of its session, its group the foreground,
the terminal's modes back to Linux's defaults and nothing typed pending.  To be called before PROCESS's
first thread runs: a read from outside the foreground group fails, which a program takes for the end of
its input.  TTY-START-INPUT follows once it runs, or TTY-DETACH if it never does."
  (call-with-mutex (tty/lock terminal)
                   (lambda ()
                     (let ((fresh (make-tty)))
                       (setf (tty/iflag terminal) (tty/iflag fresh)
                             (tty/oflag terminal) (tty/oflag fresh)
                             (tty/cflag terminal) (tty/cflag fresh)
                             (tty/lflag terminal) (tty/lflag fresh)
                             (tty/cc terminal) (tty/cc fresh)))
                     (setf (tty/pgrp terminal) (process/pgid process)
                           (tty/sid terminal) (process/sid process)
                           (tty/line terminal) '()
                           (tty/queue terminal) '()
                           (tty/leader terminal) process)))
  (setf (process/terminal process) terminal))

(defun tty-detach (terminal process)
  "Takes the console's TERMINAL from PROCESS, which held it but was never started."
  (call-with-mutex (tty/lock terminal)
                   (lambda ()
                     (when (eq (tty/leader terminal) process) (setf (tty/leader terminal) nil)))))

(defun tty-start-input (terminal)
  "Starts and returns the input thread of TERMINAL, which a running process holds."
  (make-thread (lambda () (tty-run-input terminal)) :name "terminal input"))

(defun tty-available (terminal)
  "The bytes a read could take now (FIONREAD): the first line, canonical, else all."
  (let ((queue (tty/queue terminal)))
    (if (logtest (tty/lflag terminal) +icanon+)
        (if (vectorp (first queue)) (length (first queue)) 0)
        (let ((n 0)) (dolist (item queue n) (if (vectorp item) (incf n (length item)) (return n)))))))

(defun tty-read (process task terminal address count nonblock)
  "read of the terminal (D91): TTY-READ-OCTETS's bytes to ADDRESS; their count or a negative errno."
  (let ((bytes (tty-read-octets process task terminal count nonblock)))
    (cond ((integerp bytes) bytes)
          ((user-write (process/space process) address bytes) (length bytes))
          (t (- +efault+)))))

(defun tty-read-octets (process task terminal count nonblock)
  "What a read of the terminal gives (D91): canonical, from one line; raw, what there is up to COUNT
bytes, at least one; an octet vector.  None at the end of file, once for VEOF on an empty line; else it
waits, and a signal interrupts it: a negative errno.
A process outside the foreground group stops by SIGTTIN first (D92)."
  (do () (nil)
    (let ((bytes nil) (eof nil) (check (tty-background-read process task terminal)))
     (cond
      ((integerp check) (return check))
      ((eq check :again))
      (t
      (call-with-mutex
       (tty/lock terminal)
       (lambda ()
         (let ((queue (tty/queue terminal)))
           (cond ((null queue))
                 ((eq (first queue) :eof)
                  (setf (tty/queue terminal) (rest queue))
                  (setq eof t))
                 ((<= count 0))
                 ((logtest (tty/lflag terminal) +icanon+)
                  (let ((chunk (first queue)))
                    (if (<= (length chunk) count)
                        (setq bytes chunk queue (rest queue))
                        (setq bytes (octet-subseq chunk 0 count)
                              queue (cons (octet-subseq chunk count (length chunk)) (rest queue))))
                    (setf (tty/queue terminal) queue)))
                 (t (let ((taken '()) (n 0))
                      (do () ((or (null queue) (not (vectorp (first queue))) (>= n count)))
                        (let ((chunk (pop queue)))
                          (if (<= (+ n (length chunk)) count)
                              (progn (push chunk taken) (incf n (length chunk)))
                              (progn (push (octet-subseq chunk 0 (- count n)) taken)
                                     (push (octet-subseq chunk (- count n) (length chunk)) queue)
                                     (setq n count)))))
                      (setf (tty/queue terminal) queue)
                      (setq bytes (let ((out (make-array n :element-type '(unsigned-byte 8))) (at 0))
                                    (dolist (chunk (nreverse taken) out)
                                      (replace out chunk :start1 at)
                                      (incf at (length chunk)))))))))))
      (cond (bytes (return bytes))
            ((or eof (<= count 0)) (return (make-array 0 :element-type '(unsigned-byte 8))))
            (nonblock (return (- +eagain+)))
            (t (call-with-mutex (tty/lock terminal) (lambda () (setf (tty/waiters terminal)
                                                                     (cons task (tty/waiters terminal)))))
               (let ((outcome (unwind-protect (task-wait (process-task/block task) nil
                                                          (lambda () (or (tty/queue terminal)
                                                                         (tty-background? process terminal))))
                                (call-with-mutex (tty/lock terminal)
                                                 (lambda () (setf (tty/waiters terminal)
                                                                  (remove task (tty/waiters terminal) :count 1)))))))
                 (when (eq outcome :interrupted) (return (- +eintr+)))))))))))

(defun tty-background? (process terminal)
  "Test whether TERMINAL controls PROCESS but its foreground group differs from PROCESS's group."
  (and (eq (process/terminal process) terminal) (/= (process/pgid process) (tty/pgrp terminal))))

(defun tty-background-read (process task terminal)
  "NIL when PROCESS may read TERMINAL now; else SIGTTIN goes to its group and the stop is taken
here (:AGAIN, when continued), or what the read returns: -EIO when SIGTTIN is ignored or blocked
or the group is orphaned (D92)."
  (cond ((not (tty-background? process terminal)) nil)
        ((or (let ((action (aref (process/actions process) +sigttin+))) (and action (eql (first action) +sig-ign+)))
             (logbitp 20 (process-task/mask task))                     ; SIGTTIN's
             (orphaned-group? (process/pgid process) (process/sid process)))
         (- +eio+))
        (t (sys-kill process (- (process/pgid process)) +sigttin+)
           (if (and (default-action? process +sigttin+) (job-control-point task)
                    (= 0 (%mem-ref32 (+ (process-task/block task) #x64)))
                    (= 0 (%mem-ref32 (+ (process-task/block task) #x7C))))
               :again
               (- +eintr+)))))

(defun tty-termios (terminal)
  "Linux's struct termios (36 bytes) of TERMINAL."
  (let ((b (zero-octets 36)))
    (put-u32 b 0 (tty/iflag terminal))
    (put-u32 b 4 (tty/oflag terminal))
    (put-u32 b 8 (tty/cflag terminal))
    (put-u32 b 12 (tty/lflag terminal))
    (replace b (tty/cc terminal) :start1 17)
    b))

(defun tty-set-termios (terminal b flush)
  "Takes TERMINAL's modes from the struct termios B; FLUSH drops what was typed and not read.  A
line being edited goes to readers when canonical mode ends."
  (call-with-mutex (tty/lock terminal)
                   (lambda ()
                     (setf (tty/iflag terminal) (little-endian-u32 b 0)
                           (tty/oflag terminal) (little-endian-u32 b 4)
                           (tty/cflag terminal) (little-endian-u32 b 8)
                           (tty/lflag terminal) (little-endian-u32 b 12)
                           (tty/cc terminal) (octet-subseq b 17 36))
                     (cond (flush (setf (tty/queue terminal) '() (tty/line terminal) '()))
                           ((and (not (logtest (little-endian-u32 b 12) +icanon+)) (tty/line terminal))
                            (setf (tty/queue terminal)
                                  (append (tty/queue terminal)
                                          (list (coerce (reverse (tty/line terminal))
                                                        '(simple-array (unsigned-byte 8) (*)))))
                                  (tty/line terminal) '())
                            (incf (tty/puts terminal))))))
  (tty-wake terminal)
  0)

(defun tty-ioctl (process terminal request argument)
  "ioctl of a descriptor that is the terminal (D91)."
  (let ((space (process/space process)))
    (flet ((put (b) (if (user-write space argument b) 0 (- +efault+))))
      (constant-case request
        (+tcgets+ (put (tty-termios terminal)))
        ((+tcsets+ +tcsetsw+ +tcsetsf+)
         (let ((b (user-read space argument 36)))
           (if b (tty-set-termios terminal b (= request +tcsetsf+)) (- +efault+))))
        (+tiocgwinsz+ (let ((b (zero-octets 8)))
                         (put-u16 b 0 (tty/rows terminal))
                         (put-u16 b 2 (tty/columns terminal))
                         (put b)))
        (+tiocswinsz+ (let ((b (user-read space argument 8)))
                         (if b
                             (progn (setf (tty/rows terminal) (u16 b 0) (tty/columns terminal) (u16 b 2)) 0)
                             (- +efault+))))
        (+tiocgpgrp+ (if (user-write-u32 space argument (tty/pgrp terminal)) 0 (- +efault+)))
        (+tiocspgrp+ (let ((pgrp (user-u32 space argument)))
                        (cond ((null pgrp) (- +efault+))
                              (t (setf (tty/pgrp terminal) pgrp) 0))))
        (+tiocgsid+ (if (user-write-u32 space argument (tty/sid terminal)) 0 (- +efault+)))
        (+fionread+ (if (user-write-u32 space argument (tty-available terminal)) 0 (- +efault+)))
        (+tcflsh+ (when (member argument '(0 2))                ; TCIFLUSH, TCIOFLUSH
                     (call-with-mutex (tty/lock terminal)
                                      (lambda () (setf (tty/queue terminal) '() (tty/line terminal) '()))))
                   0)
        ((+tiocsctty+ +tiocnotty+ +tcsbrk+ +tcxonc+ +tcsbrkp+) 0)
        (t (- +enotty+))))))

(defun fd-poll-state (descriptor)
  "What poll reports of DESCRIPTOR now."
  (case (file-descriptor/kind descriptor)
    (:console (let ((terminal (file-descriptor/terminal descriptor)))
                (if terminal (logior +pollout+ (if (tty/queue terminal) +pollin+ 0)) +poll-in-out+)))
    (:pipe-read (let ((pipe (file-descriptor/pipe descriptor)))
                  (logior (if (> (pipe/count pipe) 0) +pollin+ 0) (if (= (pipe/writers pipe) 0) +poll-in-hup+ 0))))
    (:pipe-write (let ((pipe (file-descriptor/pipe descriptor)))
                   (cond ((= (pipe/readers pipe) 0) +pollerr+)
                         ((< (pipe/count pipe) 65536) +pollout+)
                         (t 0))))
    (:eventfd (logior +pollout+ (if (> (file-descriptor/count descriptor) 0) +pollin+ 0)))
    (:epoll 0)
    (t +poll-in-out+)))

(defun sys-poll (task block address count nanoseconds)
  "poll and ppoll (D91): the ready descriptors of COUNT struct pollfd at ADDRESS, waiting up to
NANOSECONDS (NIL: without a limit) for one, in slices of 10 ms; -EINTR when a signal comes first."
  (let* ((process (process-task/process task)) (space (process/space process))
         (deadline (and nanoseconds (deadline-after nanoseconds)))
         (b (if (> count 0) (user-read space address (* 8 count)) (make-array 0 :element-type '(unsigned-byte 8)))))
    (if (null b)
        (- +efault+)
        (flet ((look ()
                 (let ((ready 0))
                   (dotimes (k count ready)
                     (let* ((fd (int32 (little-endian-u32 b (* 8 k))))
                            (events (u16 b (+ (* 8 k) 4)))
                            (d (and (>= fd 0) (process-fd process fd)))
                            (state (cond ((< fd 0) 0) ((null d) +pollnval+) (t (fd-poll-state d))))
                            (revents (logand state (logior events +poll-always+))))
                       (put-u16 b (+ (* 8 k) 6) revents)
                       (when (/= revents 0) (incf ready)))))))
          (do () (nil)
            (let ((ready (look)))
              (cond ((or (> ready 0) (and deadline (>= (monotonic-ns) deadline)))
                     (return (if (or (= count 0) (user-write space address b)) ready (- +efault+))))
                    ((eq (task-wait block (let ((slice (deadline-after 10000000)))
                                             (if deadline (min deadline slice) slice))
                                     (lambda () (> (look) 0)))
                         :interrupted)
                     (return (- +eintr+))))))))))
