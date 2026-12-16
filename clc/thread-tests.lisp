;;; -*- mode: lisp; -*-
(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(test pseudo-atomic-interrupts
  "A sleeping target wakes, a non-cooperating target unwinds, and all 100
callbacks survive concurrent consing and collection. Nested sections defer
self-delivery until the outer unlock, before the next user expression."
  (let ((output
          (boot-split
           '((let ((flag nil)
                   (worker (djos-system::make-thread (lambda () (loop (sleep 1))))))
               (sleep 0.05)
               (djos-system::interrupt-thread worker (lambda () (setf flag t)))
               (sleep 0.1)
               (format t "~&SLEEP-FLAG ~S~%" flag)
               (djos-system::destroy-thread worker)
               (djos-system::join-thread worker))
             (let* ((ready nil)
                    (worker (djos-system::make-thread
                             (lambda () (catch 'done (setf ready t) (loop))))))
               (do () (ready) (djos-system::thread-yield))
               (djos-system::interrupt-thread worker (lambda () (throw 'done :stopped)))
               (format t "~&BREAKOUT ~S~%" (djos-system::join-thread worker)))
             (let* ((count 0) (started nil)
                    (worker (djos-system::make-thread
                             (lambda ()
                               (do () ((= count 100) count)
                                 (cons 1 2)
                                 (setq started t))))))
               (do () (started) (djos-system::thread-yield))
               (dotimes (i 100)
                 (djos-system::interrupt-thread
                  worker (lambda () (when (= count 10) (djos-system::%gc 3)) (incf count))))
               (format t "~&CONS-HITS ~S ~S~%" (djos-system::join-thread worker)
                       (djos-system::gc-verify)))
             (let ((phase :inside) (seen nil))
               (djos-system::%with-kernel-lock
                 (djos-system::%with-kernel-lock
                   (djos-system::interrupt-thread
                    (djos-system::current-thread) (lambda () (setq seen phase))))
                 (setq phase :outer))
               (setq phase :late)
               (format t "~&SELF-AT ~S~%" seen)))
           :qemu-arguments '("-smp" "2"))))
    (is (search "SLEEP-FLAG T" output) "~A" output)
    (is (search "BREAKOUT :STOPPED" output) "~A" output)
    (is (search "CONS-HITS 100 0" output) "~A" output)
    (is (search "SELF-AT :OUTER" output) "~A" output)))
