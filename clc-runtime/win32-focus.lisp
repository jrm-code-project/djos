;;; -*- mode: lisp; -*-
;;;; Which thread and program Win32 input goes to (split from win32-gui.lisp): AttachThreadInput's attachments, the
;;;; foreground, the program that has the keyboard (D198), and taking away the windows of ended programs and threads.

(in-package "DJOS-SYSTEM")

(defvar *w-attachments* '() "AttachThreadInput's attachments, (W-GUI . W-GUI) each, as often as it was called.")

(defun w-attached (gui)
  "GUI and those attached to it, directly or by others."
  (let next ((found (list gui)))
    (let ((pair (find-if (lambda (pair) (not (eq (null (member (car pair) found)) (null (member (cdr pair) found)))))
                         *w-attachments*)))
      (if pair
          (destructuring-bind (a . b) pair
            (next (cons (if (member a found) b a) found)))
          found))))

(defvar *w-fronts* 0 "How often a thread came to the foreground.")

(defun w-foreground (gui)
  "GUI's thread and those attached to it come to the foreground: the user clicked on a window of theirs, or it was shown or
given to SetForegroundWindow.  SetFocus raises a window without this, as on Windows."
  (setf (w-input/front (w-gui/shared gui)) (incf *w-fronts*)))

;;; ---- who has the keyboard (D198)

(defvar *w-keyboard* nil
  "The program whose windows get the keyboards' keys, its main W-GUI, or NIL: the console.  A program without visible
windows loses it at the next key.")
(defvar *w-chosen* nil "The window the last switching key (W-SWITCH-KEYBOARD) went to, or NIL since the keyboard moved otherwise.")
(defvar *w-keys-down* '()
  "The keys down whose press did not go to the console: (index vk . gui), the W-GUI that is to hear of the release, or
NIL for a switching key.")

(defun w-program-windows (main)
  "The visible top-level windows of the program whose main W-GUI is MAIN, topmost first."
  (remove-if-not (lambda (w) (and (w-window/visible w) (null (w-window/parent w)) (eq (w-gui/main (w-window/gui w)) main)))
                 *w-windows*))

(defun w-keyed? (window)
  "Whether WINDOW's program has the keyboard, as its caption's color says; true where no keyboard is routed."
  (or (null *keyboard-hook*) (eq *w-keyboard* (w-gui/main (w-window/gui window)))))

(defun w-front-gui (main)
  "The W-GUI of the program whose main one is MAIN that was last in the foreground, of those with visible top-level windows,
enabled ones if any is; or NIL."
  (let* ((windows (and main (w-program-windows main))) (enabled (or (remove-if-not #'w-window/enabled windows) windows)))
    (and enabled
         (destructuring-bind (gui . others) (mapcar #'w-window/gui enabled)
           (fold-left (lambda (a b) (if (> (w-input/front (w-gui/shared b)) (w-input/front (w-gui/shared a))) b a))
                      gui others)))))

(defun w-give-keyboard (main &optional gui)
  "The keyboard goes to the program whose main W-GUI is MAIN, or with NIL to the console.  The programs that lost and got it
are told (W-TELL-KEYBOARD, D200) and their frames drawn again, each by its windows' threads.  GUI is the thread that is
about to show MAIN's first window."
  (let ((old *w-keyboard*))
    (setq *w-chosen* nil)
    (when gui (setf (w-gui/told main) nil))
    (when (or gui (not (eq old main)))
      (setq *w-keyboard* main)
      (when *keyboard-hook*
        (dolist (program (if (eq old main) (list main) (remove nil (list old main))))
          (unless (eq old main)
            (dolist (window (w-program-windows program))
              (let ((window window))
                (w-ask (w-window/gui window) (lambda () (when (member window *w-windows*) (w-refresh-frame window))) :wait? nil))))
          (let ((program program) (teller (if (and gui (eq program main)) gui (w-front-gui program))))
            (if teller
                (w-ask teller (lambda () (w-tell-keyboard program teller)) :wait? nil)
                (setf (w-gui/told program) nil))))))))

(defun w-attach (gui to)
  "Have the threads of GUI and TO share their input state: that of the one last in the foreground, as Windows does.  The input state given up, or NIL when they shared one already."
  (call-with-mutex *w-windows-lock*
    (lambda ()
      (let* ((ours (w-gui/shared gui)) (theirs (w-gui/shared to))
             (kept (if (> (w-input/front ours) (w-input/front theirs)) ours theirs)))
        (push (cons gui to) *w-attachments*)
        (unless (eq ours theirs)
          (dolist (g (w-attached gui)) (setf (w-gui/shared g) kept))
          (if (eq kept ours) theirs ours))))))

(defun w-part (guis)
  "Give GUIS, attached to each other and no longer to others that share their input state, one of their own: the keys, and
the focus and the capture when a window of theirs has them."
  (let ((old (w-gui/shared (first guis))) (new (make-w-input)))
    (flet ((ours? (handle) (let ((gui (w-handle-gui handle))) (and gui (member gui guis)))))
      (setf (w-input/keys new) (w-input/keys old) (w-input/buttons new) (w-input/buttons old))
      (when (ours? (w-input/focus old)) (setf (w-input/focus new) (w-input/focus old)))
      (when (ours? (w-input/capture old)) (setf (w-input/capture new) (w-input/capture old)))
      (let ((active (w-active-window (first guis))))
        (setf (w-input/active new) (if (and active (member (w-window/gui active) guis)) (w-window/handle active) :none)))
      (when (ours? (w-input/heard old)) (setf (w-input/heard new) (w-input/heard old)))
      (unless (eq (w-input/active new) :none) (setf (w-input/front new) (w-input/front old))))
    new))

(defun w-separate (gui to)
  "After an attachment of GUI and TO went: when nothing else attaches them, each has an input state of its own again."
  (let ((ours (w-attached gui)))
    (unless (member to ours)
      (let* ((theirs (w-attached to)) (a (w-part ours)) (b (w-part theirs)))
        (dolist (g ours) (setf (w-gui/shared g) a))
        (dolist (g theirs) (setf (w-gui/shared g) b))))))

(defun w-detach (gui to)
  "Undo one W-ATTACH of GUI to TO; whether there was one."
  (let ((pair (find-if (lambda (pair) (and (eq (car pair) gui) (eq (cdr pair) to))) *w-attachments*)))
    (when pair
      (setq *w-attachments* (remove pair *w-attachments* :test #'eq))
      (w-separate gui to)
      t)))

(defun w-detach-all (gui)
  "Undo every attachment of GUI, whose thread ends."
  (let next ()
    (let ((pair (find-if (lambda (pair) (or (eq (car pair) gui) (eq (cdr pair) gui))) *w-attachments*)))
      (when pair
        (w-detach (car pair) (cdr pair))
        (next)))))

(defun w-gui-process-ended (w)
  "Called when a program has ended, by its Lisp threads and by whoever waits for it: its windows go."
  (let ((main (win32/gui w)))
    (when main (dolist (gui (win32/guis w)) (w-detach-all gui)))
    (when main (w-windows-ended (lambda (window) (eq (w-gui/main (w-window/gui window)) main))))))

(defun w-gui-thread-ended (thread)
  "THREAD of the current program ends: its windows go, without a word to their procedures, as on Windows."
  (let ((gui (w-thread/gui thread)))
    (when gui
      (setf (win32/guis *w*) (remove gui (win32/guis *w*)))
      (w-detach-all gui)
      (w-windows-ended (lambda (window) (eq (w-window/gui window) gui))))))

(defun w-windows-ended (test)
  "Forget the windows of which TEST is true, whose thread is no more, and those inside them."
  (let ((gone '()) (showed '()))
    (call-with-mutex *w-windows-lock*
      (lambda ()
        (setq gone (remove-if-not (lambda (window)
                                    (do ((w window (w-window/parent w))) ((null w) nil) (when (funcall test w) (return t))))
                                  *w-windows*)
              showed (mapcan (lambda (window)
                               (if (and (w-shown? window) (not (member (w-window/parent window) gone)))
                                   (list (cons window (w-frame-pieces window)))
                                   '()))
                             gone)
              *w-windows* (remove-if (lambda (window) (member window gone)) *w-windows*))
        (dolist (window *w-windows*) (when (member (w-window/owner window) gone) (setf (w-window/owner window) nil)))))
    (when gone
      (when *w-window-gone* (dolist (window gone) (funcall *w-window-gone* window nil)))
      (mapc (lambda (entry)
              (destructuring-bind (window . pieces) entry
                (w-disappeared window pieces)))
            showed))))
