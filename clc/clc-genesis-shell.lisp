;;; -*- mode: lisp; -*-
;;; Shells and job control on the listener's console (split from clc-genesis.lisp).

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- busybox sh interactive on the listener's console (D91, STRATEGY.md M11's exit)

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
