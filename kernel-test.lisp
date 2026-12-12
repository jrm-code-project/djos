;;; -*- mode: lisp; -*-

(defpackage "DJOS-KERNEL-TEST"
  (:use "COMMON-LISP" "FIVEAM" "DJOS-KERNEL")
  (:shadowing-import-from "DJOS-LET" "LET")
  (:import-from "DJOS-LET" "FOLD-LEFT" "FOLD-RIGHT"))

(in-package "DJOS-KERNEL-TEST")

(def-suite kernel :description "Boot the first-cut kernel under QEMU/OVMF")
(in-suite kernel)

(defparameter *qemu* "C:/Program Files/qemu/qemu-system-x86_64.exe")
(defparameter *firmware* "C:/Program Files/qemu/share/edk2-x86_64-code.fd")

(defun read-file-string (pathname)
  (if (probe-file pathname)
      (with-open-file (s pathname :external-format :latin-1)
        (let ((text (make-string (file-length s))))
          (subseq text 0 (read-sequence text s))))
      ""))

(defun capture-over-tcp (port input expect timeout)
  "Connects to QEMU's serial port on PORT and returns what the guest writes until EXPECT shows up.
The lines of INPUT are sent one at a time, each after the guest prints its next \"> \" prompt, since
bytes that arrive before the guest has set up the serial port are lost."
  (require :sb-bsd-sockets)
  (let ((socket (make-instance (find-symbol "INET-SOCKET" "SB-BSD-SOCKETS") :type :stream :protocol :tcp)))
    (loop repeat 40
          do (handler-case
                 (progn (funcall (find-symbol "SOCKET-CONNECT" "SB-BSD-SOCKETS") socket #(127 0 0 1) port)
                        (return))
               (error () (sleep 0.25))))
    (let ((stream (funcall (find-symbol "SOCKET-MAKE-STREAM" "SB-BSD-SOCKETS") socket
                           :input t :output t :buffering :none :external-format :latin-1))
          (text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
          (lines (uiop:split-string input :separator '(#\Newline)))
          (prompts 0)
          (match nil)                   ; where EXPECT showed up
          (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
      (loop while (< (get-internal-real-time) deadline)
            do (let ((c (read-char-no-hang stream nil :eof)))
                 (cond ((eq c :eof) (return))
                       ((null c) (sleep 0.05))
                       (t (vector-push-extend c text)
                          (when (and (>= (length text) 2) (string= "> " text :start2 (- (length text) 2)))
                            (incf prompts)
                            (when lines
                              (format stream "~A~%" (pop lines))
                              (finish-output stream)))
                          ;; as BOOT-AND-CAPTURE: once EXPECT shows, read on to the end of its line
                          ;; (at most 2 s more)
                          (unless match
                            (setq match (search expect text))
                            (when match
                              (setq deadline (min deadline (+ (get-internal-real-time)
                                                              (* 2 internal-time-units-per-second))))))
                          (when (and match (position #\Newline text :start match)) (return))))))
      (ignore-errors (close stream))
      (coerce text 'simple-string))))

(defvar *boot-count* 0 "Boots so far; numbers the serial capture files.")

(defun boot-and-capture (function argument &key (timeout 60) (expect "DJOS: compiled") fault semispace-limit input)
  "Builds the kernel, boots it in QEMU and returns the serial output.  INPUT, a string, is sent to
the serial port (over TCP, because file character devices cannot take input on Windows)."
  (let* ((root (merge-pathnames "djos-qemu/" (uiop:temporary-directory)))
         (boot (merge-pathnames "esp/EFI/BOOT/" root))
         ;; a fresh file per boot: on Windows a QEMU just killed may still hold the previous one
         (serial (merge-pathnames (format nil "serial-~D.txt" (incf *boot-count*)) root))
         (port (djos-kernel::qemu-port 45871)))
    (ensure-directories-exist boot)
    (ignore-errors (when (probe-file serial) (delete-file serial)))
    (build-kernel! (merge-pathnames "BOOTX64.EFI" boot) function argument :fault fault
                   :semispace-limit semispace-limit)
    (let ((process (sb-ext:run-program
                    *qemu*
                    (list* "-machine" "q35" "-m" "512" "-display" "none" "-no-reboot" "-nic" "none"
                          "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" *firmware*)
                          "-drive" (format nil "file=fat:rw:~A,format=raw"
                                           (namestring (merge-pathnames "esp/" root)))
                          "-serial" (if input
                                        (format nil "tcp:127.0.0.1:~D,server=on,wait=on" port)
                                        (format nil "file:~A" (namestring serial)))
                          (djos-kernel:qemu-accelerator-arguments))
                    :wait nil :output nil :error nil)))
      (if input
          (unwind-protect (capture-over-tcp port input expect timeout)
            (sb-ext:process-kill process 9)
            (sb-ext:process-wait process))
          (progn
            (unwind-protect
                 ;; EXPECT is often the start of a line whose end the test reads ("DJOS: compiled"
                 ;; before "code returned N"): once it shows, wait for the line to end (at most 2 s).
                 ;; Polled every 50 ms: most boots take a second or two.
                 (let ((grace 40))
                   (loop repeat (* 20 timeout)
                         do (let* ((text (read-file-string serial)) (p (search expect text)))
                              (when p
                                (when (or (position #\Newline text :start p) (<= grace 0)) (return))
                                (decf grace)))
                            (sleep 0.05)))
              (sb-ext:process-kill process 9)
              (sb-ext:process-wait process))
            (read-file-string serial))))))

(test boots-and-runs-compiled-code
  (let ((output (boot-and-capture '(defun f (x) (+ x 1)) 41)))
    (is (search "DJOS: kernel running" output))
    (is (search "DJOS: boot services exited" output))
    (is (search "42 = car+cdr of first cons; 16 bytes between conses" output))
    (is (search "40 = car of first cons read through the physmap" output))
    (is (search "DJOS: loaded compiled function from COFF object" output))
    (is (search "0 = card of first cons (dirty), 1 = card 4 KiB later (clean)" output))
    (let* ((end (search " MiB conventional" output))
           (start (and end (1+ (position #\Newline output :end end :from-end t)))))
      (is (and end (< 100 (parse-integer output :start start :end end)))))
    (is (search "DJOS: compiled code returned 42" output))))

(test exception-panics
  (let ((output (boot-and-capture '(defun f (x) (+ x 1)) 41 :fault t
                                  :expect "PANIC: exception 6")))
    (is (search "DJOS: GDT and IDT loaded" output))
    (is (search "DJOS: PANIC: exception 6" output))
    (is (not (search "compiled code returned" output)))))

(test conses-in-compiled-code
  (let ((output (boot-and-capture
                 '(defun f (x) (+ (car (cons x 1)) (cdr (cons 0 1)))) 41)))
    (is (search "returned 42" output)))
  (let ((output (boot-and-capture '(defun f (x) (car x)) 41 :expect "type error")))
    (is (search "DJOS: type error (not a cons)" output))))

(test compiled-arithmetic
  (let ((output (boot-and-capture '(defun g (a) (- (+ a 100) 58)) 0)))
    (is (search "returned 42" output))))

(test compiled-conditionals
  (let ((form '(defun m (a) (if (< a 10) (+ a 39) (- a 20)))))
    (is (search "returned 42" (boot-and-capture form 3)))
    (is (search "returned 5" (boot-and-capture form 25)))))

(test compiled-let
  (let ((form '(defun l (a) (let ((x (+ a 1))) (let ((y (cons x 6))) (+ (car y) (+ x (cdr y))))))))
    (is (search "returned 42" (boot-and-capture form 17)))))

(test compiled-calls
  (let ((forms '((defun main (a) (+ (fib a) 0))
                 (defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))))
    (is (search "returned 55" (boot-and-capture forms 10)))))

(test compiled-multiply-and-multi-let
  (let ((form '(defun p (a) (let ((x (* a 3)) (y (- 0 a))) (let ((z (* y -4))) (+ x (+ z (* 2 5))))))))
    ;; a=4: x=12 y=-4 z=16 -> 12+16+10 = 38
    (is (search "returned 38" (boot-and-capture form 4)))
    (is (search "returned 72" (boot-and-capture '(defun q (a) (* a (* a 2))) 6)))))

(test compiled-nil
  (let ((form '(defun n (a) (let ((c (cons a nil))) (if (consp c) (if (cdr c) 7 (if (null (cdr c)) (if (car (cdr (cdr c))) 8 42) 9)) 10)))))
    (is (search "returned 42" (boot-and-capture form 1)))))

(test compiled-t-and-predicates
  ;; (eq (cons..) ...) is false; T and NIL differ; (null nil) is T; a predicate value tests true in IF
  (let ((form '(defun w (a) (let ((p (< a 5)) (q (null (cdr (cons a nil)))) (r (eq a 7))) (if p 0 (if q (if r (+ a 35) 1) 2))))))
    (is (search "returned 42" (boot-and-capture form 7)))))

(test compiled-mutation
  (let ((form '(defun m (a) (let ((c (cons 1 2))) (progn (rplaca c a) (rplacd c (+ (cdr c) 1)) (+ (car c) (cdr c)))))))
    (is (search "returned 42" (boot-and-capture form 39)))
    (is (search "type error" (boot-and-capture '(defun m (a) (rplaca nil a)) 1 :expect "type error")))))

(test on-target-collection
  (let ((output (boot-and-capture *test-function* 41)))
    (is (search "55 = sum of the live list after GC; 160 bytes live" output))
    (is (search "returned 42" output))))

(test collection-from-compiled-allocation
  ;; 500 garbage conses through a 2 KiB semispace (128 conses): several collections, with the
  ;; live cons held only in stack frames of the recursion
  (let ((forms '((defun main (a) (churn 500 (cons a nil)))
                 (defun churn (n keep) (if (= n 0) (car keep) (churn (- n 1) (progn (cons n n) keep)))))))
    (is (search "returned 42" (boot-and-capture forms 42 :semispace-limit 2048)))))

(test compiled-derived-forms
  ;; AND / OR / NOT / WHEN / UNLESS expand to IF, LET and NULL
  (let ((form '(defun d (a) (if (and (> a 5) (not (< a 3)) (or nil (< a 9)))
                                 (when t (unless nil (+ a 35)))
                                 0))))
    (is (search "returned 42" (boot-and-capture form 7)))
    (is (search "returned 0" (boot-and-capture form 1)))))

(test compiled-list-accessors
  ;; (list a b c): first/second/third and rest/cddr, with the (null (cddr ...)) shape checked
  (let ((form '(defun l (a) (let ((x (list a 20 30))) (if (null (cdr (cddr x))) (+ (first x) (+ (second x) (- (third x) 38))) 0)))))
    (is (search "returned 42" (boot-and-capture form 30)))))

(test compiled-cond
  ;; clause order, a test-only clause returning its value, and the final t clause
  (let ((form '(defun c (a) (cond ((< a 0) 1) ((= a 7) (+ a 35)) (t 2)))))
    (is (search "returned 42" (boot-and-capture form 7)))
    (is (search "returned 2" (boot-and-capture form 9)))
    (is (search "returned 42" (boot-and-capture '(defun c (a) (cond ((< a 0) 1) ((cons a nil) 42))) 5)))))

(test compiled-loops
  ;; sum 1..a with WHILE and SETQ on a let variable and on the argument itself
  (let ((form '(defun w (a) (let ((sum 0)) (progn (while (> a 0) (setq sum (+ sum a)) (setq a (- a 1))) sum)))))
    (is (search "returned 45" (boot-and-capture form 9)))
    (is (search "returned 0" (boot-and-capture form 0))))
  ;; a loop that allocates far more than a semispace while holding a live list
  (let ((form '(defun w (a) (let ((keep (list a a)) (n 500)) (progn (while (> n 0) (cons n n) (setq n (- n 1))) (+ (car keep) (+ (car (cdr keep)) -42)))))))
    (is (search "returned 42" (boot-and-capture form 42 :semispace-limit 2048)))))

(test compiled-iteration-forms
  ;; DOTIMES + INCF, DOLIST over a list, and 1+ / ZEROP / PLUSP
  (let ((form '(defun i (a) (let ((s 0) (l (list 1 2 3))) (progn (dotimes (k 4) (incf s k)) (dolist (x l) (incf s (+ x 2))) (if (and (plusp s) (not (zerop s))) (1+ (+ s (+ a 0))) 0))))))
    (is (search "returned 42" (boot-and-capture form 23)))))

(test compiled-let-star-and-bodies
  ;; LET* sees earlier bindings; LET and LET* accept several body forms
  (let ((form '(defun s (a) (let* ((x (+ a 1)) (y (+ x 1))) (setq x (+ x y)) (+ x 3)))))
    (is (search "returned 42" (boot-and-capture form 18)))))

(test compiled-bitwise
  ;; (logand 63 a)=42 for a=106; logior/logxor/lognot compose to the same value
  (let ((form '(defun b (a) (logxor (logior (logand a 63) 0) (lognot (lognot 0))))))
    (is (search "returned 42" (boot-and-capture form 106)))
    (is (search "returned 41" (boot-and-capture '(defun b (a) (logxor (lognot a) -1)) 41)))))

(test compiled-shift-and-division
  ;; (ash 5 3)=40, (ash a -1)=... , truncate and rem with negative operands, argument survives idiv
  (let ((form '(defun q (a) (+ (+ (ash 5 3) (truncate a 7)) (+ (rem -17 5) (ash a -3))))))
    ;; a=30: 40 + 4 + (-2) + 3 = 45
    (is (search "returned 45" (boot-and-capture form 30))))
  (let ((form '(defun q (a) (+ (truncate a 4) (+ a 0)))))
    (is (search "returned 42" (boot-and-capture form 34)))))

(test compiled-vectors
  ;; vector of 5; store conses (card-marked); churn 400 conses plus a 300-element vector through
  ;; a 8 KiB semispace so both areas are collected; the vector and what it holds must survive
  (let ((form '(defun v (a) (let ((v (make-vector 5)) (n 400))
                              (progn (setf (svref v 0) (cons a nil)) (setf (svref v 4) 2)
                                     (while (> n 0) (cons n n) (make-vector 300) (setq n (- n 1)))
                                     (+ (car (svref v 0)) (+ (svref v 1) (+ (svref v 4) (- (vector-length v) 5)))))))))
    (is (search "returned 40" (boot-and-capture form 38 :semispace-limit 8192))))
  (is (search "type error" (boot-and-capture '(defun v (a) (svref (make-vector 2) 2)) 1 :expect "type error")))
  (is (search "type error" (boot-and-capture '(defun v (a) (svref (cons 1 2) 0)) 1 :expect "type error"))))

(test heap-exhaustion-is-reported
  ;; a vector bigger than the vector half, and live data bigger than the cons half, both halt cleanly
  (is (search "arena exhausted" (boot-and-capture '(defun h (a) (vector-length (make-vector 2000))) 1
                                                  :semispace-limit 2048 :expect "arena exhausted")))
  (is (search "arena exhausted" (boot-and-capture '(defun h (a) (let ((l nil) (n 1000)) (progn (while (> n 0) (setq l (cons n l)) (setq n (- n 1))) (car l)))) 1
                                                  :semispace-limit 2048 :expect "arena exhausted"))))

(test compiled-numeric-helpers
  ;; max/min/abs/mod (floor semantics for negatives)/evenp/oddp
  (let ((form '(defun n (a) (+ (+ (max a 3) (min a 3)) (+ (+ (abs -4) (mod -7 5)) (+ (if (evenp a) 1 0) (if (oddp a) 100 0)))))))
    ;; a=30: 30+3 + 4+3 + 1+0 = 41; a=31: 31+3 + 4+3 + 0+100 = 141
    (is (search "returned 41" (boot-and-capture form 30)))
    (is (search "returned 141" (boot-and-capture form 31)))))

(test compiled-prelude-library
  ;; length/nth/reverse/append/assoc/member are linked in only when the unit mentions them
  (let ((form '(defun p (a) (let ((l (append (list 1 2 3) (reverse (list 4 5 a))))) (+ (+ (length l) (nth 3 l)) (+ (car (cdr (assoc 2 (list (list 1 9) (list 2 3))))) (if (member 5 l) 20 0)))))))
    ;; length 6, (nth 3) = a... l = 1 2 3 a 5 4, nth 3 = a=7 ; assoc -> (2 3) cdr car 3 ; member 5 -> 20
    (is (search "returned 36" (boot-and-capture form 7)))))

(test self-tail-calls-reuse-the-frame
  ;; 100000 iterations through tail calls in IF and COND positions; as ordinary calls this would
  ;; need megabytes of stack
  (let ((forms '((defun main (a) (sum a 0))
                 (defun sum (n acc) (cond ((= n 0) acc) (t (let ((m (- n 1))) (sum m (+ acc n)))))))))
    (is (search "returned 5000050000" (boot-and-capture forms 100000)))))

(test compiled-string-literals
  ;; literals live in the loaded code object (outside the arena, never moved); write-string prints them
  (let ((out (boot-and-capture '(defun s (a) (progn (write-string "hello from compiled code") (write-string "!") (+ (string-length "abc") (+ (schar "abc" 1) a)))) 1)))
    (is (search "hello from compiled code!" out))
    (is (search "returned 102" out)))
  (is (search "type error" (boot-and-capture '(defun s (a) (schar "abc" 3)) 1 :expect "type error")))
  (is (search "type error" (boot-and-capture '(defun s (a) (string-length (cons 1 2))) 1 :expect "type error"))))

(test compiled-serial-output
  ;; fixnums (negative too) and characters printed from compiled code, e.g. a countdown loop
  (let ((out (boot-and-capture '(defun o (a) (progn (write-fixnum -123) (write-char-code 58) (dotimes (k 3) (write-fixnum k) (write-char-code 44)) (terpri) (write-string "done") a)) 42)))
    (is (search "-123:0,1,2," out))
    (is (search "done" out))
    (is (search "returned 42" out))))

(test compiled-function-values
  ;; (function f) and funcall through a higher-order function, with a closure-free callback
  (let ((forms '((defun main (a) (twice (function inc) a))
                 (defun twice (f x) (funcall f (funcall f x)))
                 (defun inc (x) (+ x 20)))))
    (is (search "returned 42" (boot-and-capture forms 2))))
  (is (search "type error" (boot-and-capture '(defun main (a) (funcall a 1)) 2 :expect "type error"))))

(test fdefn-calls
  ;; late-bound calls go through the fdefn: undefined, defined, redefined, unbound again
  (is (search "undefined function" (boot-and-capture '(defun main (a) (hook a)) 1 :expect "undefined function")))
  (let ((forms '((defun main (a) (progn (fset 'hook (function inc)) (hook a)))
                 (defun inc (x) (+ x 41)))))
    (is (search "returned 42" (boot-and-capture forms 1))))
  (let ((forms '((defun main (a) (let ((first (progn (fset 'hook (function inc)) (hook a))))
                                   (progn (fset 'hook (function dbl)) (+ first (hook a)))))
                 (defun inc (x) (+ x 1))
                 (defun dbl (x) (* x 2)))))
    (is (search "returned 7" (boot-and-capture forms 2))))
  (let ((forms '((defun main (a) (progn (fset 'hook (function inc)) (fmakunbound 'hook) (hook a)))
                 (defun inc (x) (+ x 1)))))
    (is (search "undefined function" (boot-and-capture forms 1 :expect "undefined function"))))
  (is (search "wrong number" (boot-and-capture '((defun main (a) (progn (fset 'hook (function inc)) (hook a a))) (defun inc (x) x)) 1 :expect "wrong number")))
  (is (search "type error" (boot-and-capture '(defun main (a) (fset 'hook a)) 1 :expect "type error")))
  (is (search "returned 42" (boot-and-capture '((defun main (a) (progn (fset 'hook (function (lambda (x y) (+ x y)))) (hook a 2))) ) 40))))

(test compiled-lambdas
  ;; non-capturing lambdas are lifted to top-level functions
  (let ((forms '((defun main (a) (twice (function (lambda (x) (+ x 20))) a))
                 (defun twice (f x) (funcall f (funcall f x))))))
    (is (search "returned 42" (boot-and-capture forms 2))))
  (is (search "returned 42" (boot-and-capture '(defun main (a) (funcall (lambda (x y) (* x y)) 6 a)) 7))))

(test compiled-closures
  ;; closures capture by value; they are heap objects with the fun lowtag that the GC moves
  (let ((forms '((defun main (a) (funcall (make-adder 40) a))
                 (defun make-adder (n) (lambda (x) (+ x n))))))
    (is (search "returned 42" (boot-and-capture forms 2))))
  (is (search "returned 42" (boot-and-capture '(defun main (a) (let ((y a)) (funcall (lambda (x) (funcall (lambda (z) (+ z (+ x y))) 30)) 10))) 2)))
  (let ((forms '((defun main (a) (let ((f (make-adder 40)) (k 300)) (progn (while (> k 0) (cons k k) (make-vector 20) (setq k (- k 1))) (funcall f a))))
                 (defun make-adder (n) (lambda (x) (+ x n))))))
    (is (search "returned 42" (boot-and-capture forms 2 :semispace-limit 4096)))))

(test compiled-characters
  ;; characters are immediates (code<<8 | widetag); char-code inverts code-char
  (is (search "returned 97" (boot-and-capture '(defun main (a) (char-code (code-char a))) 97)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (characterp (code-char a)) 1 0)) 65)))
  (is (search "returned 0" (boot-and-capture '(defun main (a) (if (characterp a) 1 0)) 65)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (eq (code-char a) (code-char 66)) 1 0)) 66))))

(test compiled-char-and-write-char
  ;; char returns a character; write-char prints it and returns it
  (let ((out (boot-and-capture '(defun main (a) (char-code (write-char (char "xyz" a)))) 1)))
    (is (search "y" out))
    (is (search "returned 121" out))))

(test proper-tail-calls
  ;; tail calls between functions, mutual recursion and funcall run in constant stack
  (let ((forms '((defun main (a) (even? 1000000))
                 (defun even? (n) (if (= n 0) 1 (odd? (- n 1))))
                 (defun odd? (n) (if (= n 0) 0 (even? (- n 1)))))))
    (is (search "returned 1" (boot-and-capture forms 0))))
  (let ((forms '((defun main (a) (let ((x a)) (count-down (function count-down) 1000000 x)))
                 (defun count-down (f n x) (if (= n 0) x (funcall f f (- n 1) (+ x 0)))))))
    (is (search "returned 7" (boot-and-capture forms 7))))
  (let ((forms '((defun main (a) (let ((k 3)) (loop-via (lambda (n) (if (= n 0) a (loop-via-b n))) 500001)))
                 (defun loop-via (f n) (funcall f n))
                 (defun loop-via-b (n) (loop-via (lambda (m) (if (= m 0) 9 (loop-via-b (- m 1)))) (- n 1))))))
    (is (search "returned 9" (boot-and-capture forms 5)))))

(test shared-mutable-captures
  ;; a captured variable that is assigned lives in a cons cell shared by all closures over it
  (let ((forms '((defun main (a) (let ((n 0)) (let ((inc (lambda () (setq n (+ n 1)))))
                                                (progn (funcall inc) (funcall inc) (funcall inc) (+ n a))))))))
    (is (search "returned 10" (boot-and-capture forms 7))))
  (let ((forms '((defun main (a) (funcall (make-counter a)))
                 (defun make-counter (start) (lambda () (progn (incf start 5) start))))))
    (is (search "returned 15" (boot-and-capture forms 10)))))

(test prelude-higher-order
  (is (search "returned 12" (boot-and-capture '(defun main (a) (fold-left (lambda (s x) (+ s x)) 0 (mapcar (lambda (x) (+ x a)) (list 1 2 3)))) 2)))
  (is (search "returned 3" (boot-and-capture '(defun main (a) (car (last (copy-list (list 1 2 a))))) 3)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (string= "hello" "hello") 1 0)) 0)))
  (is (search "returned 0" (boot-and-capture '(defun main (a) (if (string= "hello" "help!") 1 0)) 0)))
  (is (search "returned 0" (boot-and-capture '(defun main (a) (if (string= "hello" "hell") 1 0)) 0))))

(test type-predicates-and-equal
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (fixnump a) (stringp "s") (vectorp (make-vector 2)) (functionp (lambda (x) x))) 1 0)) 5)))
  (is (search "returned 0" (boot-and-capture '(defun main (a) (if (or (fixnump "s") (stringp (make-vector 2)) (vectorp "s") (functionp a) (stringp (cons 1 2))) 1 0)) 5)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (equal (list 1 "ab" (list a)) (list 1 "ab" (list 7))) 1 0)) 7)))
  (is (search "returned 0" (boot-and-capture '(defun main (a) (if (equal (list 1 "ab") (list 1 "ac")) 1 0)) 7))))

(test case-and-character-literals
  (is (search "returned 30" (boot-and-capture '(defun main (a) (case a (1 10) ((2 3) 20) (t 30))) 9)))
  (is (search "returned 20" (boot-and-capture '(defun main (a) (case a (1 10) ((2 3) 20) (t 30))) 3)))
  (is (search "returned 2" (boot-and-capture '(defun main (a) (case (char "xyz" a) (#\x 1) (#\y 2) (t 3))) 1)))
  (is (search "returned 97" (boot-and-capture '(defun main (a) (char-code #\a)) 0))))

(test local-functions
  (is (search "returned 120" (boot-and-capture '(defun main (a) (labels ((fact (n acc) (if (= n 0) acc (fact (- n 1) (* acc n))))) (fact a 1))) 5)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (labels ((ev (n) (if (= n 0) 1 (od (- n 1)))) (od (n) (if (= n 0) 0 (ev (- n 1))))) (ev a))) 100000)))
  (is (search "returned 17" (boot-and-capture '(defun main (a) (flet ((add (x) (+ x a))) (add (add 5)))) 6))))

(test many-arguments
  ;; up to six arguments: R9-R11 carry the last three and are spilled to frame slots
  (is (search "returned 123456" (boot-and-capture '((defun main (a) (f a 2 3 4 5 6))
                                                    (defun f (a b c d e g) (+ (* a 100000) (+ (* b 10000) (+ (* c 1000) (+ (* d 100) (+ (* e 10) g)))))))
                                                  1)))
  (is (search "returned 21" (boot-and-capture '((defun main (a) (sum 6 a 0 0 0 0))
                                                (defun sum (n a b c d e) (if (= n 0) (+ a (+ b (+ c (+ d e)))) (sum (- n 1) (+ a n) b c d e))))
                                              0)))
  (is (search "returned 1500" (boot-and-capture '(defun main (a) (funcall (lambda (p q r s u) (+ p (+ q (+ r (+ s u))))) 100 200 300 400 500)) 0))))

(test funcall-arity-check
  ;; funcall with the wrong number of arguments traps instead of running with garbage
  (is (search "wrong number of arguments" (boot-and-capture '(defun main (a) (funcall (lambda (x y) (+ x y)) a)) 1 :expect "wrong number")))
  (is (search "wrong number of arguments" (boot-and-capture '(defun main (a) (funcall (lambda (x) x) a a)) 1 :expect "wrong number")))
  (is (search "returned 3" (boot-and-capture '(defun main (a) (funcall (lambda (x y) (+ x y)) a 2)) 1))))

(test quoted-symbols
  ;; symbols are interned per unit; SYMBOL-NAME is the string stored right after the symbol
  (is (search "FOO" (boot-and-capture '(defun main (a) (write-string (symbol-name 'foo))) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (eq 'foo 'foo) (not (eq 'foo 'bar)) (symbolp 'foo) (symbolp nil) (not (symbolp a)) (not (symbolp "foo"))) 1 0)) 0)))
  (is (search "returned 2" (boot-and-capture '((defun main (a) (let ((s (pick a))) (if (eq s 'two) 2 1))) (defun pick (n) (if (= n 0) 'one 'two))) 1))))

(test quoted-lists
  ;; quoted data is consed afresh, so it lives in the arena and survives collection
  (is (search "returned 6" (boot-and-capture '(defun main (a) (fold-left (lambda (s x) (+ s x)) 0 '(1 2 3))) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (eq (car '(foo bar)) 'foo) (equal '(1 "ab" (c . d)) (list 1 "ab" (cons 'c 'd))) (null (cdr '(x)))) 1 0)) 0)))
  (is (search "returned 3" (boot-and-capture '(defun main (a) (let ((k 200)) (let ((l '(1 2 3))) (progn (while (> k 0) (cons k k) (setq k (- k 1))) (length l))))) 0 :semispace-limit 4096))))


(test list-library-on-symbols
  ;; assoc/member/append/reverse over quoted symbol data
  (is (search "returned 2" (boot-and-capture '(defun main (a) (car (cdr (assoc 'b '((a 1) (b 2) (c 3)))))) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (member 'c '(a b c)) (not (member 'z '(a b c)))) 1 0)) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (equal (reverse (append '(1 2) '(3 4))) '(4 3 2 1)) 1 0)) 0))))

(test push-pop-oddp
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((l nil)) (push 1 l) (push 2 l) (if (and (oddp a) (not (oddp 4)) (= (pop l) 2) (= (car l) 1) (null (cdr l))) 1 0))) 3)))
  (is (search "returned 10" (boot-and-capture '(defun main (a) (let ((l '(1 2 3 4)) (s 0)) (while l (setq s (+ s (pop l)))) s)) 0))))

(test list-library-higher-order
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (equal (remove-if (lambda (x) (oddp x)) '(1 2 3 4)) '(2 4)) (equal (remove-if-not (lambda (x) (oddp x)) '(1 2 3 4)) '(1 3)) (some (lambda (x) (> x 3)) '(1 4)) (not (some (lambda (x) (> x 9)) '(1 4))) (every (lambda (x) (> x 0)) '(1 4)) (not (every (lambda (x) (> x 1)) '(1 4))) (equal (nthcdr 2 '(1 2 3 4)) '(3 4))) 1 0)) 0))))

(test heap-strings
  ;; make-string/string-set allocate strings in the arena; the GC copies them by byte size
  (is (search "HELLO" (boot-and-capture '(defun main (a) (let ((s (make-string 5)) (i 0)) (progn (while (< i 5) (string-set s i (+ 72 i)) (setq i (+ i 1))) (string-set s 1 69) (string-set s 2 76) (string-set s 3 76) (string-set s 4 79) (write-string s)))) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((s (make-string 3))) (progn (string-set s 0 70) (string-set s 1 79) (string-set s 2 79) (if (and (= (string-length s) 3) (string= s "FOO")) 1 0)))) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((k 300) (s (make-string 3))) (progn (string-set s 0 66) (string-set s 1 65) (string-set s 2 82) (while (> k 0) (cons k k) (setq k (- k 1))) (if (string= s "BAR") 1 0)))) 0 :semispace-limit 4096))))

(test string-library
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (string= (string-append "foo" "bar") "foobar") (string= (substring "foobar" 2 5) "oba") (string= (string-append "" "") "")) 1 0)) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((k 300) (s (string-append "ab" "cd"))) (progn (while (> k 0) (cons k k) (setq k (- k 1))) (if (string= (substring s 1 4) "bcd") 1 0)))) 0 :semispace-limit 4096))))

(test fixnum-to-string
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (string= (fixnum-to-string 0) "0") (string= (fixnum-to-string 7) "7") (string= (fixnum-to-string 1234567) "1234567") (string= (fixnum-to-string (- 0 905)) "-905")) 1 0)) 0)))
  (is (search "n=42!" (boot-and-capture '(defun main (a) (write-string (string-append (string-append "n=" (fixnum-to-string a)) "!"))) 42))))

(test write-line
  (is (search "alpha" (boot-and-capture '(defun main (a) (progn (write-line "alpha") (write-line (string-append "be" "ta")) (write-line (fixnum-to-string a)) 0)) 7 :expect "returned")))
  (is (search "returned 5" (boot-and-capture '(defun main (a) (if (string= (write-line "x") "x") 5 0)) 0))))

(test string-order-and-position
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (string< "abc" "abd") (string< "ab" "abc") (not (string< "abc" "ab")) (not (string< "b" "a")) (not (string< "a" "a"))) 1 0)) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (= (position 'c '(a b c)) 2) (= (position "x" '("y" "x")) 1) (= (position 1 '(1)) 0) (null (position 'z '(a)))) 1 0)) 0))))

(test sort
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (equal (sort (list 3 1 2 5 4) (lambda (x y) (< x y))) '(1 2 3 4 5)) (equal (sort (list 3 1 2) (lambda (x y) (> x y))) '(3 2 1)) (null (sort nil (lambda (x y) (< x y)))) (equal (sort (list "pear" "apple" "fig") (lambda (x y) (string< x y))) '("apple" "fig" "pear"))) 1 0)) 0))))

(test gc-stress-library
  ;; library code that allocates heavily must survive repeated collections in a tiny semispace
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((l nil) (i 0) (g (gc-count))) (progn (while (< i 40) (setq l (cons (rem (* i 7) 40) l)) (setq i (+ i 1))) (let ((s (sort l (lambda (x y) (< x y))))) (if (and (> (- (gc-count) g) 0) (= (length s) 40) (= (car s) 0) (= (car (last s)) 39) (string= (fixnum-to-string (fold-left (lambda (acc x) (+ acc x)) 0 s)) "780")) 1 0))))) 0 :semispace-limit 8192 :timeout 60))))

(test vector-list-conversion
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (equal (vector-to-list (list-to-vector '(1 2 3))) '(1 2 3)) (= (vector-length (list-to-vector nil)) 0) (null (vector-to-list (make-vector 0))) (eq (svref (list-to-vector '(a b)) 1) 'b)) 1 0)) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((k 300) (v (list-to-vector '(7 8 9)))) (progn (while (> k 0) (cons k k) (setq k (- k 1))) (if (equal (vector-to-list v) '(7 8 9)) 1 0)))) 0 :semispace-limit 4096))))

(test gc-count
  (is (search "returned 0" (boot-and-capture '(defun main (a) (let ((g (gc-count))) (- (gc-count) g))) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((k 500) (g (gc-count))) (progn (while (> k 0) (cons k k) (setq k (- k 1))) (if (> (- (gc-count) g) 1) 1 0)))) 0 :semispace-limit 2048)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((l nil) (i 39) (g (gc-count))) (progn (while (>= i 0) (setq l (cons i l)) (setq i (- i 1))) (sort l (lambda (x y) (< x y))) (if (> (- (gc-count) g) 0) 1 0)))) 0 :semispace-limit 8192 :timeout 60))))

(test gc-scans-past-strings
  ;; a long string in the to-space vector area must be skipped by bytes, not scanned as descriptors
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((s (make-string 40)) (v (make-vector 2)) (w (make-string 33)) (u (make-vector 1)) (k 300)) (progn (svset v 0 (list 1 2 3)) (svset u 0 (list 4 5 6)) (while (> k 0) (cons k k) (setq k (- k 1))) (if (and (= (string-length s) 40) (= (string-length w) 33) (equal (svref v 0) (list 1 2 3)) (equal (svref u 0) (list 4 5 6))) 1 0)))) 0 :semispace-limit 4096)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((v (make-vector 1)) (s (make-string 40)) (u (make-vector 1)) (k 300)) (progn (svset v 0 (list 1 2 3)) (svset u 0 (list 4 5 6)) (while (> k 0) (cons k k) (setq k (- k 1))) (if (and (= (string-length s) 40) (equal (svref v 0) (list 1 2 3)) (equal (svref u 0) (list 4 5 6))) 1 0)))) 0 :semispace-limit 4096))))

(test generation-promotion
  ;; an object ages through generations 1, 2 and 3 as (gc n) collects 0..n; the heap verifies
  (is (search "returned 123" (boot-and-capture '(defun main (a) (let ((l (list 1 2 3)) (g1 0) (g2 0) (g3 0)) (progn (gc 0) (setq g1 (generation-of l)) (gc 1) (setq g2 (generation-of l)) (gc 2) (setq g3 (generation-of l)) (if (equal l '(1 2 3)) (+ (+ (* g1 100) (* g2 10)) (+ g3 (* (gc-verify) 1000))) 0)))) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (= (generation-of 5) -1) (= (generation-of nil) -1) (= (generation-bytes 0) 0)) 1 0)) 0))))

(test old-to-young-roots
  ;; stores into old objects are found through dirty cards by minor collections
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((v (make-vector 2)) (c (cons 0 0)) (s (make-string 3)) (k 0)) (progn (gc 2) (string-set s 1 66) (rplaca c (list 7 8 9)) (svset v 0 (list 4 5 6)) (gc 0) (setq k (+ (generation-of (car c)) (generation-of (svref v 0)))) (while (< k 400) (cons k k) (setq k (+ k 1))) (gc 0) (if (and (= (generation-of v) 3) (= (generation-of c) 3) (= (generation-of s) 3) (equal (car c) '(7 8 9)) (equal (svref v 0) '(4 5 6)) (= (char-code (char s 1)) 66) (= (generation-of (car c)) 1) (= (gc-verify) 0)) 1 0)))) 0 :semispace-limit 8192 :timeout 60)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((c (cons 0 0)) (n 0)) (progn (gc 2) (while (< n 200) (rplaca c (cons n n)) (cons n n) (setq n (+ n 1))) (gc 0) (if (and (= (car (car c)) 199) (= (gc-verify) 0)) 1 0)))) 0 :semispace-limit 4096 :timeout 60))))

(test large-vectors-go-old
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((v (make-vector 600)) (k 0)) (progn (svset v 599 (list 1 2)) (while (< k 600) (cons k k) (setq k (+ k 1))) (gc 1) (if (and (= (generation-of v) 3) (equal (svref v 599) '(1 2)) (= (vector-length v) 600) (= (gc-verify) 0)) 1 0)))) 0 :semispace-limit 8192 :timeout 60))))

(test generational-counters
  ;; retained data is promoted through every generation while minor collections dominate
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((l nil) (i 0)) (progn (while (< i 700) (setq l (cons i l)) (cons i i) (cons i i) (setq i (+ i 1))) (if (and (= (length l) 700) (= (car l) 699) (> (generation-count 0) (generation-count 1)) (> (generation-count 1) 0) (> (generation-count 2) 0) (> (generation-bytes 3) 0) (= (gc-verify) 0)) 1 0)))) 0 :semispace-limit 8192 :timeout 90))))

(test first-object-table
  ;; dirty cards deep inside a large old vector, and between strings and small vectors, are found without walking from the area start
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((v (make-vector 600)) (s (make-string 700)) (w (make-vector 3)) (k 0)) (progn (gc 1) (svset v 300 (list 1 2)) (svset v 450 (list 3 4)) (svset w 2 (list 5 6)) (gc 0) (while (< k 400) (cons k k) (setq k (+ k 1))) (gc 0) (if (and (equal (svref v 300) '(1 2)) (equal (svref v 450) '(3 4)) (equal (svref w 2) '(5 6)) (= (string-length s) 700) (= (generation-of (svref v 450)) 1) (= (gc-verify) 0)) 1 0)))) 0 :semispace-limit 16384 :timeout 60))))

(test symbols-interning
  ;; symbols are heap objects interned in packages: eq by name, per package; NIL and T are CL's
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (eq 'foo (intern "FOO" (find-package "COMMON-LISP-USER"))) (string= (symbol-name 'foo) "FOO") (eq (symbol-package 'foo) (find-package "CL-USER")) (not (eq (make-symbol "FOO") 'foo)) (null (symbol-package (make-symbol "X"))) (eq (find-symbol "FOO" "COMMON-LISP-USER") 'foo) (null (find-symbol "NOPE" "COMMON-LISP-USER")) (symbolp 'foo) (not (symbolp "foo")) (not (symbolp 3))) 1 0)) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (string= (symbol-name nil) "NIL") (string= (symbol-name t) "T") (eq (symbol-package t) (find-package "CL")) (= (symbol-status "NIL" "CL") 2) (= (symbol-status "T" "CL-USER") 3) (eq (intern "T" "CL") t) (eq (symbol-value nil) nil) (eq (symbol-value t) t) (not (fboundp nil))) 1 0)) 0)))
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (eq :foo :foo) (keywordp :foo) (not (keywordp 'foo)) (not (eq :foo 'foo)) (eq (symbol-value :foo) :foo) (eq (symbol-package :foo) (find-package "KEYWORD")) (string= (symbol-name :bar) "BAR") (eq ':bar :bar)) 1 0)) 0))))

(test symbol-cells
  ;; value, function and property list cells
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (not (boundp 'x)) (eq (set 'x 5) 5) (= (symbol-value 'x) 5) (boundp 'x) (eq (makunbound 'x) 'x) (not (boundp 'x)) (not (fboundp 'sq)) (fset 'sq (function (lambda (n) (* n n)))) (fboundp 'sq) (= (sq 7) 49) (= (funcall (symbol-function 'sq) 6) 36) (eq (fmakunbound 'sq) 'sq) (not (fboundp 'sq)) (null (get 'x 'color)) (eq (put 'x 'color 'red) 'red) (= (put 'x 'size 3) 3) (eq (get 'x 'color) 'red) (= (get 'x 'size) 3) (= (put 'x 'size 4) 4) (= (get 'x 'size) 4) (remprop 'x 'color) (null (get 'x 'color)) (= (get 'x 'size) 4) (not (remprop 'x 'color)) (not (eq (gensym) (gensym))) (null (symbol-package (gensym)))) 1 0)) 0)))
  (is (search "undefined function" (boot-and-capture '(defun main (a) (symbol-value 'nothing-here)) 0 :expect "undefined function")))
  (is (search "type error" (boot-and-capture '(defun main (a) (symbol-name 3)) 0 :expect "type error"))))

(test package-operations
  ;; make-package, export, use-package, shadow, unintern, import, the current package, delete-package
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((p (make-package "ALPHA" (list "A") nil)) (q (make-package "BETA" nil nil))) (let ((s (intern "SYM" p))) (if (and (eq p (find-package "A")) (eq (find-package "ALPHA") p) (string= (package-name p) "ALPHA") (eq (symbol-package s) p) (= (symbol-status "SYM" p) 1) (null (find-symbol "SYM" q)) (export s p) (= (symbol-status "SYM" p) 2) (use-package p q) (= (symbol-status "SYM" q) 3) (eq (find-symbol "SYM" q) s) (eq (intern "SYM" q) s) (member p (package-use-list q)) (member q (package-used-by-list p)) (progn (shadow "SYM" q) (not (eq (find-symbol "SYM" q) s))) (= (symbol-status "SYM" q) 1) (eq (symbol-package (find-symbol "SYM" q)) q) (unintern (find-symbol "SYM" q) q) (eq (find-symbol "SYM" q) s) (unuse-package p q) (null (find-symbol "SYM" q)) (import s q) (eq (find-symbol "SYM" q) s) (= (symbol-status "SYM" q) 1) (progn (in-package "BETA") t) (eq (current-package) q) (eq 'zzz (find-symbol "ZZZ" q)) (progn (in-package "CL-USER") (eq (current-package) (find-package "COMMON-LISP-USER"))) (unexport s p) (= (symbol-status "SYM" p) 1) (progn (delete-package p) (null (find-package "ALPHA"))) (null (find-package "A")) (null (symbol-package s))) 1 0)))) 0 :semispace-limit 16384 :timeout 60)))
  (is (search "type error" (boot-and-capture '(defun main (a) (intern "X" "NO-SUCH-PACKAGE")) 0 :expect "type error")))
  (is (search "type error" (boot-and-capture '(defun main (a) (let ((p (make-package "P1" nil nil)) (q (make-package "Q1" nil nil))) (progn (export (intern "DUP" p) p) (intern "DUP" q) (use-package p q) 1))) 0 :expect "type error")))
  (is (search "type error" (boot-and-capture '(defun main (a) (let ((p (make-package "P1" nil nil)) (q (make-package "Q1" nil nil))) (progn (use-package p q) (intern "DUP" q) (export (intern "DUP" p) p) 1))) 0 :expect "type error")))
  (is (search "type error" (boot-and-capture '(defun main (a) (progn (make-package "COMMON-LISP" nil nil) 1)) 0 :expect "type error"))))

(test reader
  ;; READ-FROM-STRING builds the same objects the compiler's quote does
  (is (search "returned 1" (boot-and-capture '(defun main (a) (if (and (equal (read-from-string "(foo (Bar 42) \"hi\" -7 :k 'q nil t)") '(foo (bar 42) "hi" -7 :k (quote q) nil t)) (eq (read-from-string "  baz ;trail") 'baz) (= (read-from-string " 123") 123) (eq (read-from-string "-") '-) (null (read-from-string "()")) (= (string-length (read-from-string "\"a\\\"b\"")) 3)) 1 0)) 0 :semispace-limit 32768 :timeout 90)))
  (is (search "type error" (boot-and-capture '(defun main (a) (read-from-string "(a b")) 0 :expect "type error"))))

(test printer
  ;; PRIN1 and READ-FROM-STRING round-trip the common object kinds
  (is (search "(A \"b\\\"c\" (C . D) :K -5 NIL T) #(1 X) #<PACKAGE KEYWORD>" (boot-and-capture '(defun main (a) (progn (prin1 '(a "b\"c" (c . d) :k -5 nil t)) (write-char-code 32) (prin1 (list-to-vector '(1 x))) (write-char-code 32) (prin1 (find-package "KEYWORD")) 0)) 0 :semispace-limit 32768 :timeout 90 :expect "returned")))
  (is (search "(FOO (BAR 42) \"hi\" -7 :K (QUOTE Q))" (boot-and-capture '(defun main (a) (progn (prin1 (read-from-string "(foo (Bar 42) \"hi\" -7 :k 'q)")) 0)) 0 :semispace-limit 32768 :timeout 90 :expect "returned"))))

(test evaluator
  ;; EVAL interprets forms produced by READ-FROM-STRING, including calls to global functions defined with FSET
  (is (search "returned 1" (boot-and-capture '(defun main (a) (progn (fset (intern "TWICE" (find-package "COMMON-LISP-USER")) (lambda (x) (* x 2))) (if (and (= (eval (read-from-string "(let ((x 5) (y 7)) (if (< x y) (+ (* x y) 1) 0))")) 36) (= (eval (read-from-string "(twice (+ 1 2))")) 6) (equal (eval (read-from-string "(cons 1 '(a))")) '(1 a)) (= (eval (read-from-string "(let ((n 1)) (setq n 9) n)")) 9)) 1 0))) 0 :semispace-limit 32768 :timeout 90)))
  (is (search "undefined" (boot-and-capture '(defun main (a) (eval (read-from-string "(nosuch 1)"))) 0 :expect "undefined"))))

(test repl
  ;; the REPL reads lines from the serial port, evaluates them and prints the results
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 90 :expect "returned 0"
                               :input (format nil "(+ 1 2)~%(setq x 40)~%(let ((y 2)) (+ x y))~%'(a \"b\")~%quit~%"))))
    (is (search "> 3" out))
    (is (search "> 40" out))
    (is (search "> 42" out))
    (is (search "(A \"b\")" out))
    (is (search "returned 0" out))))

(test interpreted-functions
  ;; the evaluator's DEFUN and LAMBDA make closures over its alist environment; recursion goes through the symbol
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(defun fact (n) (if (< n 2) 1 (* n (fact (- n 1)))))~%(fact 10)~%(let ((k 5)) (funcall (lambda (x) (+ x k)) 37))~%((lambda (a b) (cons b a)) 1 2)~%(defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))~%(fib 15)~%quit~%"))))
    (is (search "> 3628800" out))
    (is (search "> 42" out))
    (is (search "(2 . 1)" out))
    (is (search "> 610" out))
    (is (search "returned 0" out))))

(test repl-forms
  ;; more evaluator forms, and blank lines are skipped by the REPL
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(cond ((< 3 2) 1) ((eq 'a 'a) 7) (t 0))~%~%(and 1 2 3)~%(or nil nil 9)~%(let* ((a 2) (b (* a 5))) (+ a b))~%(when t 5 6)~%(append '(1 2) '(3))~%(equal '(1 (2)) '(1 (2)))~%quit~%"))))
    (is (search "> 7" out))
    (is (search "> 3" out))
    (is (search "> 9" out))
    (is (search "> 12" out))
    (is (search "> 6" out))
    (is (search "(1 2 3)" out))
    (is (search "returned 0" out))))

(test repl-structures
  ;; DEFSTRUCT in the evaluator: instances with a type symbol in slot 0; constructor, predicate, accessors, SETF
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "type error"
                               :input (format nil "(defstruct point x y)~%(setq p (make-point 3 4))~%(point-y p)~%(setf (point-x p) 30)~%(+ (point-x p) (point-y p))~%(list (point-p p) (point-p 5))~%p~%(point-x 7)~%"))))
    (is (search "> POINT" out))
    (is (search "> 34" out))
    (is (search "(T NIL)" out))
    (is (search "#S(POINT 30 4)" out))
    (is (search "type error" out))))

(test repl-lambda-lists
  ;; interpreted lambdas accept &optional (with defaults) and &rest
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(defun f (a &optional (b 10) c) (list a b c))~%(f 1)~%(f 1 2 3)~%(defun g (a &rest r) (cons a r))~%(g 1 2 3)~%(g 1)~%(funcall (lambda (&rest r) (length r)) 5 6 7)~%quit~%"))))
    (is (search "> (1 10 NIL)" out))
    (is (search "> (1 2 3)" out))
    (is (search "> (1)" out))
    (is (search "> 3" out))))

(test repl-loops
  ;; interpreter WHILE / DOLIST / DOTIMES / FUNCTION
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(setq s 0)~%(dolist (x '(1 2 3 4) s) (setq s (+ s x)))~%(setq n 0)~%(dotimes (i 5 n) (setq n (+ n i)))~%(setq k 3)~%(while (> k 0) (setq k (1- k)))~%k~%(funcall (function (lambda (x) (* x x))) 9)~%quit~%"))))
    (is (search "> 10" out))
    (is (search "> 0" out))
    (is (search "> 81" out))))

(test repl-builtins
  ;; more evaluator builtins: arithmetic, list access, MAPCAR/APPLY with interpreted closures
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(list (<= 3 3) (>= 2 3) (/ 17 5) (mod -7 3) (zerop 0))~%(list (cadr '(1 2 3)) (nth 2 '(a b c)) (assoc 'b '((a . 1) (b . 2))) (last '(1 2 3)))~%(mapcar (lambda (x) (* x 10)) '(1 2 3))~%(apply (lambda (a b) (- a b)) '(10 4))~%(setq c (list 1 2))~%(rplaca c 9)~%quit~%"))))
    (is (search "> (T NIL 3 2 T)" out))
    (is (search "> (2 C (B . 2) (3))" out))
    (is (search "> (10 20 30)" out))
    (is (search "> 6" out))
    (is (search "> (9 2)" out))))

(test repl-io-builtins
  ;; evaluator output and reader builtins: PRINC / PRIN1 / PRINT / TERPRI / READ-FROM-STRING / EVAL / SYMBOL-NAME / STRING-APPEND
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(progn (princ \"ab\") (terpri) (prin1 \"q\") 5)~%(eval (read-from-string \"(+ 20 22)\"))~%(string-append (symbol-name 'foo) \"bar\")~%quit~%"))))
    (is (search "ab" out))
    (is (search "q" out))
    (is (search "> 42" out))
    (is (search "\"FOObar\"" out))))

(test repl-error-recovery
  ;; a trap inside the REPL (type error, undefined function, bad syntax) prints its message and the loop goes on
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(car 5)~%(nosuch 1)~%(+ 1 2)~%(car 7)~%(* 6 7)~%(+ 'a 1)~%(list 1 2)~%quit~%"))))
    (is (search "type error" out))
    (is (search "undefined function" out))
    (is (search "> 3" out))
    (is (search "> 42" out))
    (is (search "> (1 2)" out))))

(test repl-ignore-errors
  ;; IGNORE-ERRORS in the evaluator returns NIL on a trap and re-arms the enclosing REPL guard
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(list (ignore-errors (car 5)) (ignore-errors (+ 1 2)))~%(ignore-errors (nosuch))~%(car 7)~%(+ 40 2)~%quit~%"))))
    (is (search "(NIL 3)" out))
    (is (search "type error" out))
    (is (search "> 42" out))))

(test repl-macros
  ;; DEFMACRO in the evaluator: the expander runs on the unevaluated forms and its result is evaluated in the caller's environment
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(defmacro swap! (a b) (list 'let (list (list 'tmp a)) (list 'setq a b) (list 'setq b 'tmp)))~%(setq x 1)~%(setq y 2)~%(swap! x y)~%(list x y)~%(defmacro my-unless (c &rest body) (cons 'if (cons c (cons nil (list (cons 'progn body))))))~%(my-unless nil 5 6)~%quit~%"))))
    (is (search "(2 1)" out))
    (is (search "> 6" out))))

(test repl-backquote
  ;; reader ` , ,@ and the evaluator's QUASIQUOTE; macros written with templates
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(setq a 5)~%(setq l '(2 3))~%`(1 ,a ,@l 4)~%`(x . ,a)~%(defmacro swap! (p q) `(let ((tmp ,p)) (setq ,p ,q) (setq ,q tmp)))~%(setq x 1)~%(setq y 2)~%(swap! x y)~%(list x y)~%'(a . ,b)~%quit~%"))))
    (is (search "(1 5 2 3 4)" out))
    (is (search "(X . 5)" out))
    (is (search "(2 1)" out))
    (is (search "(UNQUOTE B)" out))))

(test repl-strings-vectors
  ;; evaluator builtins on strings, characters and vectors
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(list (string= \"ab\" \"ab\") (string< \"ab\" \"b\") (string-length \"hello\") (char-code (schar \"A\" 0)))~%(substring \"hello\" 1 3)~%(setq v (make-vector 3))~%(svset v 1 'x)~%(vector 1 \"s\" 'q)~%(list (svref v 1) (vector-length v) (vectorp v) (stringp v) (numberp 5))~%quit~%"))))
    (is (search "(T T 5 65)" out))
    (is (search "\"el\"" out))
    (is (search "#(NIL NIL NIL)" out))
    (is (search "#(1 \"s\" Q)" out))
    (is (search "(X 3 T NIL T)" out))))

(test repl-case-places
  ;; CASE, INCF/DECF, PUSH/POP in the evaluator
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "(defun f (k) (case k (1 'one) ((2 3) 'few) (t 'many)))~%(list (f 1) (f 3) (f 9))~%(setq n 5)~%(incf n)~%(incf n 10)~%(decf n 2)~%(setq s nil)~%(push 1 s)~%(push 2 s)~%(pop s)~%s~%quit~%"))))
    (is (search "(ONE FEW MANY)" out))
    (is (search "> 6" out))
    (is (search "> 16" out))
    (is (search "> 14" out))
    (is (search "> 2" out))
    (is (search "> (1)" out))))
(test repl-hash-syntax
  ;; reader #' #\ and #( syntax
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 120 :expect "returned 0"
                               :input (format nil "'#'car~%(list #\\a #\\Space (char-code #\\A))~%#(1 2 x)~%(svref #(7 8 9) 1)~%(mapcar #'(lambda (x) (+ x 1)) '(1 2))~%quit~%"))))
    (is (search "(FUNCTION CAR)" out))
    (is (search "(#\\a #\\  65)" out))
    (is (search "#(1 2 X)" out))
    (is (search "> 8" out))
    (is (search "(2 3)" out))))

(test multiple-values
  ;; VALUES / MULTIPLE-VALUE-BIND / MULTIPLE-VALUE-LIST: values are a list in a static root slot
  (is (search "returned 1" (boot-and-capture '((defun main (a) (if (and (= (multiple-value-bind (q r) (divmod 17 5) (+ (* q 100) r)) 302) (equal (multiple-value-list (values 1 2 3)) '(1 2 3)) (equal (multiple-value-list (one)) '(7)) (multiple-value-bind (x y) (one) (null y)) (= (values 5) 5)) 1 0)) (defun divmod (n d) (values (truncate n d) (rem n d))) (defun one () 7)) 0 :semispace-limit 32768 :timeout 90))))

(test optional-parameters
  ;; &optional with defaults: direct calls pad at compile time, FUNCALL and global calls through the kernel's arity fixup
  (is (search "returned 1" (boot-and-capture '((defun main (a) (if (and (= (f 1) 211) (= (f 1 2) 123) (= (f 1 2 9) 129) (= (funcall (function f) 5) 611) (= (funcall (function f) 5 6 7) 567) (= (g) 0) (= (funcall (function g) 4) 4)) 1 0))
                                               (defun f (a &optional (b 10) (c (+ b 1))) (+ (* a 100) (+ (* b 10) c)))
                                               (defun g (&optional (x 0)) x))
                                             0 :semispace-limit 32768 :timeout 90)))
  (is (search "wrong number of arguments" (boot-and-capture '((defun main (a) (funcall (function f) 1 2 3 4)) (defun f (a &optional b c) a)) 0 :expect "wrong number"))))

(test packages-survive-collection
  ;; packages, symbol tables (rehashed as they grow), plists and quoted symbols are moved by the collector
  (is (search "returned 1" (boot-and-capture '(defun main (a) (let ((p (make-package "BIG" nil nil)) (i 0) (ok 1) (g (gc-count)) (x 'keepme)) (progn (while (< i 150) (intern (string-append "S" (fixnum-to-string i)) p) (setq i (+ i 1))) (put (intern "S7" p) 'tag 77) (gc 2) (gc 0) (setq i 0) (while (< i 150) (if (= (symbol-status (string-append "S" (fixnum-to-string i)) p) 1) nil (setq ok 0)) (setq i (+ i 1))) (if (and (= ok 1) (> (- (gc-count) g) 0) (= (get (find-symbol "S7" p) 'tag) 77) (eq (find-package "BIG") p) (eq x 'keepme) (eq :k :k) (= (gc-verify) 0)) 1 0)))) 0 :semispace-limit 32768 :timeout 90))))


(defun cold-boot-and-capture (directory &key warm-bytes (expect "DJOS: compiled") (timeout 60) data-disk
                                             boot-disk)
  "Boots the cold image built under DIRECTORY, from its esp/ directory, or from BOOT-DISK, a raw GPT
disk image (DJOS-OS:BUILD-COLD-DISK!), when that is given.  When the guest announces that it waits for the warm
bundle, WARM-BYTES are sent to it (a 32-bit little-endian length, then the bytes).  DATA-DISK, a raw
data disk, is attached as virtio-blk as the OS image does (DATA-DISK.md 5).  Returns the serial
output up to EXPECT."
  (require :sb-bsd-sockets)
  (let* ((port (djos-kernel::qemu-port 45871))
         (process (sb-ext:run-program
                   *qemu*
                   (append
                    (list "-machine" "q35" "-m" "512" "-display" "none" "-no-reboot"
                          "-drive" (format nil "if=pflash,format=raw,readonly=on,file=~A" *firmware*)
                          "-drive" (if boot-disk
                                       (format nil "file=~A,format=raw" (namestring boot-disk))
                                       (format nil "file=fat:rw:~A,format=raw"
                                               (namestring (merge-pathnames "esp/" directory))))
                          "-serial" (format nil "tcp:127.0.0.1:~D,server=on,wait=on" port))
                    (when data-disk
                      (list "-drive" (format nil "if=pflash,format=raw,file=~A"
                                             (namestring (djos-os::firmware-vars-for data-disk)))
                            "-drive" (format nil "file=~A,format=raw,if=none,id=data" (namestring data-disk))
                            "-device" "virtio-blk-pci,drive=data,disable-legacy=on"))
                    (djos-kernel:qemu-accelerator-arguments))
                   :wait nil :output nil :error nil))
         (socket (make-instance (find-symbol "INET-SOCKET" "SB-BSD-SOCKETS") :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (loop repeat 40
                 do (handler-case
                        (progn (funcall (find-symbol "SOCKET-CONNECT" "SB-BSD-SOCKETS") socket #(127 0 0 1) port)
                               (return))
                      (error () (sleep 0.25))))
           (let ((stream (funcall (find-symbol "SOCKET-MAKE-STREAM" "SB-BSD-SOCKETS") socket
                                  :input t :output t :buffering :none :element-type '(unsigned-byte 8)))
                 (text (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
                 (sent nil)
                 (deadline (+ (get-internal-real-time) (* timeout internal-time-units-per-second))))
             (handler-case
              (sb-ext:with-timeout timeout
               (loop while (< (get-internal-real-time) deadline)
                   do (let ((byte (read-byte stream nil :eof)))
                        (when (eq byte :eof) (return))
                        (vector-push-extend (code-char byte) text)
                        (when (and warm-bytes (not sent) (search "waiting for warm bundle" text))
                          (setf sent t)
                          (write-sequence (concatenate '(vector (unsigned-byte 8))
                                                       (djos-cold::u32 (length warm-bytes)) warm-bytes)
                                          stream)
                          (finish-output stream))
                        ;; once EXPECT shows, on to the end of its line (the test reads what follows it)
                        (let ((match (search expect text)))
                          (when (and match (position #\Newline text :start match)) (return))))))
               (sb-ext:timeout () nil))
             (coerce text 'simple-string)))
      (ignore-errors (close socket))
      (sb-ext:process-kill process 9)
      (sb-ext:process-wait process))))

(defun cold-image-directory (name)
  (merge-pathnames (format nil "djos-cold-~A/" name) (uiop:temporary-directory)))

(test cold-bundle-links-and-loads
  ;; host: compile the seven cold members (numbers, lists, pathnames, the storage stack, the FASL loader, the warm loader, main) and link them into
  ;; a bundle; target: load them in order, resolving each member's calls against the ones before it,
  ;; then call the entry, which finds no data disk here
  (let* ((directory (cold-image-directory "cold"))
         (image (djos-cold:build-cold-image directory :warm nil :argument 5))
         (output (cold-boot-and-capture directory :expect "returned 30"))
         (names (mapcar #'car (getf image :definitions))))
    (is (equal '("numbers.lisp" "lists.lisp" "pathnames" "storage" "fasl-loader" "cold-fasload" "main.lisp") (mapcar #'djos-cold:source-name djos-cold:*cold-sources*)))
    (dolist (name '("SQUARE" "SUM-TO" "COUNT-LIST" "IOTA-LIST" "PARSE-NAMESTRING" "MERGE-PATHNAMES" "STORAGE-START"
                    "DIRECTORY" "PROBE-FILE" "COLD-FASLOAD" "COLD-START" "COLD-MAIN"))
      (is (member name names :test #'string=) "~A is defined" name))
    (is (search "DJOS: no data volume" output))
    (is (search "DJOS: no warm bundle" output) "a kernel without :WARM :ESP stages nothing")
    (is (< (search "DJOS: cold load finished" output) (search "DJOS: no warm bundle" output)))
    (is (search "DJOS: (merge-pathnames \"notes.txt\" \"/docs/old.lisp\") -> /docs/notes.txt" output))
    (is (search "DJOS: (merge-pathnames \"a.lisp\") -> /a.lisp" output) "an optional argument padded across members")
    (is (search "DJOS: loaded compiled function from COFF object" output))
    (is (search "DJOS: compiled code returned 30" output))))

(test cold-image-lists-the-data-volume
  ;; pathnames and the storage stack are cold members 2 and 3: cold-main mounts the data volume,
  ;; prints (directory "*") and (probe-file "hello.txt") as namestrings with the names as stored, and
  ;; unmounts it, then returns 30 as before; the volume is left clean
  (let* ((directory (cold-image-directory "storage"))
         (data (merge-pathnames "data.img" directory))
         (octets (lambda (s) (map '(vector (unsigned-byte 8)) #'char-code s))))
    (djos-cold:build-cold-image directory :warm nil :argument 5)
    (djos-disk-image:write-data-disk data :size-mib 64 :cluster-bytes 512
                                          :files (list (cons "HELLO.TXT" (funcall octets "hello"))
                                                       (cons "NOTES.TXT" (funcall octets "notes"))
                                                       (cons "DATA.BIN" (funcall octets "data"))))
    (let ((output (cold-boot-and-capture directory :data-disk data :expect "returned 30" :timeout 90)))
      (is (search "data volume vda1 (DJOSDATA) mounted read-write" output))
      (is (search "DJOS: (directory \"*\") -> /HELLO.TXT /NOTES.TXT /DATA.BIN" output))
      (is (search "DJOS: (probe-file \"hello.txt\") -> /HELLO.TXT" output))
      (is (search "DJOS: data volume unmounted" output))
      (is (search "returned 30" output)))
    (let ((disk (with-open-file (s data :element-type '(unsigned-byte 8))
                  (let ((v (make-array (min (file-length s) (* 2 1024 1024)) :element-type '(unsigned-byte 8))))
                    (read-sequence v s) v))))
      ;; clean: boot sector byte #x41 bit 0 clear (DATA-DISK.md 6.6)
      (is (zerop (logand 1 (aref disk (+ (* 2048 512) #x41)))) "clean after the cold image unmounts"))))

(test warm-bundle-fasloads-over-serial
  ;; the cold image waits for a warm bundle on the serial port, links it against the cold members
  ;; and calls its entry: warm-main(5) = cold-main(5) + sum-to(5) = 30 + 15
  (let* ((directory (cold-image-directory "warm"))
         (image (djos-cold:build-cold-image directory :argument 5 :warm-transport :serial))
         (output (cold-boot-and-capture directory :warm-bytes (getf image :warm-bundle)
                                                  :expect "DJOS: warm code returned 45" :timeout 90)))
    (is (search "DJOS: compiled code returned 30" output))
    (is (search "DJOS: waiting for warm bundle" output))
    (is (search "DJOS: warm bundle loaded" output))
    (is (search "DJOS: warm code returned 45" output))))

(test cold-bundle-rejects-corruption
  ;; a flipped byte in a member fails its CRC-32 before anything is linked
  (let* ((directory (cold-image-directory "corrupt")))
    (multiple-value-bind (bundle) (djos-cold:build-bundle djos-cold:*cold-sources*)
      (setf (aref bundle 100) (logxor (aref bundle 100) 1))
      (build-kernel! (merge-pathnames "esp/EFI/BOOT/BOOTX64.EFI" (progn (ensure-directories-exist (merge-pathnames "esp/EFI/BOOT/" directory)) directory))
                     nil 5 :bundle bundle)
      (is (search "bundle member CRC mismatch" (cold-boot-and-capture directory :expect "CRC mismatch" :timeout 30))))))

(test warm-bundle-with-unresolved-symbol
  ;; linking names the undefined symbol and halts
  (let* ((directory (cold-image-directory "unresolved")))
    (multiple-value-bind (bundle) (djos-cold:build-bundle djos-cold:*cold-sources*)
      (ensure-directories-exist (merge-pathnames "esp/EFI/BOOT/" directory))
      (build-kernel! (merge-pathnames "esp/EFI/BOOT/BOOTX64.EFI" directory) nil 5 :bundle bundle :warm t)
      (let ((warm (djos-cold:build-bundle (list (djos-cold::serial-warm-source (djos-cold::source-pathname "warm/main.lisp")))
                                          :externals '(("COLD-MAIN" . 1) ("SUM-TO" . 1)))))
        ;; the warm member is linked against nothing on the target if cold-main is renamed
        (declare (ignore warm))
        (let ((rogue (djos-cold::compile-member '((defun rogue (n) (missing-function n))) '(("MISSING-FUNCTION" . 1)))))
          (is (search "unresolved symbol MISSING-FUNCTION"
                      (cold-boot-and-capture directory
                                             :warm-bytes (djos-cold::member-frame rogue 0)
                                             :expect "MISSING-FUNCTION" :timeout 60))))))))

(test driver-primitives
  ;; DATA-DISK.md 10: DMA memory, raw memory access, port I/O (the q35 host bridge's vendor ID through
  ;; PCI configuration ports #xCF8/#xCFC), CPUID, UEFI GetTime, string copies, and their checks
  (let ((output (boot-and-capture
                 '((defun f (x)
                     (let ((a (dma-allocate 8192)) (b (dma-allocate 100)) (s (make-string 4)))
                       (progn
                         (mem-set32! a 305419896)
                         (mem-set8! (+ a 5) 171)
                         (mem-set16! (+ a 6) 4660)
                         (mem-copy! (+ a 100) a 8)
                         (mem-fill! (+ a 200) 7 3)
                         (outl! 3320 (ash 1 31))
                         (write-string "mem ") (write-fixnum (mem-ref32 a)) (write-string " ")
                         (write-fixnum (mem-ref8 (+ a 105))) (write-string " ")
                         (write-fixnum (mem-ref16 (+ a 106))) (write-string " ")
                         (write-fixnum (mem-ref8 (+ a 202))) (write-string " ")
                         (write-fixnum (mem-ref64 (+ a 100))) (terpri)
                         (write-string "dma ") (write-fixnum (- b a)) (write-string " ")
                         (write-fixnum (logand a 4095)) (terpri)
                         (write-string "pci ") (write-fixnum (logand (inl 3324) 65535)) (terpri)
                         (write-string "cpuid ") (write-fixnum (if (> (cpuid-reg 0 0 0) 0) 1 0)) (terpri)
                         (get-time (+ a 1000))
                         (write-string "year ") (write-fixnum (mem-ref16 (+ a 1000))) (terpri)
                         (mem-to-string! a s 0 4)
                         (string-to-mem! s 1 (+ a 300) 3)
                         (write-string "copy ") (write-fixnum (mem-ref8 (+ a 302))) (write-string " ")
                         (write-fixnum (schar s 3)) (terpri)
                         ;; a non-fixnum argument and an out-of-bounds copy trap; the guard resumes
                         (if (= (guard-set) 0) (mem-ref8 s) (write-line "trap 1"))
                         (if (= (guard-set) 0) (string-to-mem! s 2 a 3) (write-line "trap 2"))
                         (if (= (guard-set) 0) (abort-to-guard) (write-line "aborted"))
                         (guard-clear)
                         ;; X was in a register, which a resumed guard does not restore
                         42))))
                 41 :expect "returned")))
    (is (search "mem 305419896 171 4660 7 1311861408265426552" output) "~A" output)
    (is (search "dma 8192 0" output))
    (is (search "pci 32902" output) "Intel's vendor ID #x8086")
    (is (search "cpuid 1" output))
    (is-true (let ((p (search "year " output))) (and p (>= (parse-integer output :start (+ p 5) :junk-allowed t) 2024))))
    (is (search "copy 18 18" output))
    (is (search "trap 1" output))
    (is (search "trap 2" output))
    (is (search "aborted" output))
    (is (search "returned 42" output))))

(defun library-boot (name files &key (timeout 120))
  "Boots the cold image with a data disk holding FILES, a list of (name . octets); the serial output."
  (let* ((directory (cold-image-directory name))
         (data (merge-pathnames "data.img" directory)))
    (djos-cold:build-cold-image directory :warm nil :argument 5)
    (djos-disk-image:write-data-disk data :size-mib 64 :cluster-bytes 512 :files files)
    (cold-boot-and-capture directory :data-disk data :expect "returned 30" :timeout timeout)))

(test cold-image-loads-library-fasl
  ;; the library (lib/*.lisp) is compiled to one FASL file, lib.fasl (a long name) on the data volume;
  ;; cold-main loads it at run time with LOAD-FASL (FASL-LOADER.LISP: the raw primitive LOAD-BUNDLE and
  ;; ENTRY-CLOSURE) and calls its functions through the symbols it binds.  PRIMES-BELOW calls RANGE
  ;; across library members; (iota 5) pads IOTA's optional START.
  (multiple-value-bind (fasl exports) (djos-cold:build-library)
    (let ((output (library-boot "library" (list (cons "lib.fasl" fasl)))))
      (is (search "DJOS: (directory \"*\") -> /lib.fasl" output) "~A" output)
      (is (search (format nil "DJOS: loaded lib.fasl, ~D functions" (length exports)) output))
      (is (search "DJOS: (iota 5) -> (0 1 2 3 4)" output))
      (is (search "DJOS: (factorial 10) -> 3628800" output))
      (is (search "DJOS: (primes-below 30) -> (2 3 5 7 11 13 17 19 23 29)" output))
      (is (search "DJOS: (flatten '((1 2) (3 (4)))) -> (1 2 3 4)" output))
      (is (search "DJOS: (string-upcase \"hello\") -> \"HELLO\"" output))
      (is (search "DJOS: (string-join (split-string \"a,b,c\" \",\") \"-\") -> \"a-b-c\"" output))
      (is (search "returned 30" output)))))

(test cold-image-survives-bad-library-fasl
  ;; a lib.fasl with a corrupt member fails LOAD-FASL's CRC check; one whose member calls a function
  ;; nobody defines stops the kernel loader, which restores the boot-heap pointer and unwinds to the
  ;; guard instead of halting.  Either way the cold image goes on, unmounts and returns.
  (let ((corrupt (copy-seq (djos-cold:build-library)))
        (unresolved (djos-cold:member-frame
                     (djos-cold:compile-member '((defun rogue () (missing-function 1))) '(("MISSING-FUNCTION" . 1)))
                     0)))
    (setf (aref corrupt 100) (logxor (aref corrupt 100) #xFF))
    (let ((output (library-boot "bad-library-crc" (list (cons "lib.fasl" corrupt)))))
      (is (search "DJOS: FASL member CRC mismatch" output) "~A" output)
      (is (search "DJOS: library load stopped" output))
      (is (search "DJOS: data volume unmounted" output))
      (is (search "returned 30" output)))
    (let ((output (library-boot "bad-library-symbol" (list (cons "lib.fasl" unresolved)))))
      (is (search "DJOS: unresolved symbol MISSING-FUNCTION" output) "~A" output)
      (is (search "DJOS: library load stopped" output))
      (is (search "DJOS: data volume unmounted" output))
      (is (search "returned 30" output)))))

(test crc32-and-string-address
  ;; (string-address s) is where a string's characters are; the raw primitive CRC32 runs the kernel's
  ;; CRC-32 over memory (the standard check value of "123456789")
  (is (search "returned 3421780262"
              (boot-and-capture '(defun main (a) (crc32 (string-address "123456789") 9)) 0))))

(test image-snapshot-and-install
  ;; SAVE-RESTORE.md 8: (image-snapshot) is a string holding the heap after a full collection;
  ;; (image-install address) copies it back into generation 3, relocated, and adopts its packages.
  ;; Afterwards the symbols are the image's (a new COMMON-LISP-USER whose PROBE is 5 again and which
  ;; never saw LATER), a closure and a string literal kept in the image still work, and the heap
  ;; verifies.  The member table and the boot member count describe this kernel's one member.
  (is (search "returned 1"
              (boot-and-capture
               '(defun main (a)
                 (let ((p (find-package "COMMON-LISP-USER")) (image nil) (r 0) (q nil))
                   (progn (set (intern "PROBE" p) 5)
                          (set (intern "KEEP" p) (cons (lambda (x) (+ x a)) "text"))
                          (setq image (image-snapshot))
                          (set (intern "PROBE" p) 9)
                          (intern "LATER" p)
                          (gc 3)
                          (setq r (image-install (string-address image)))
                          (gc 3)
                          (setq q (find-package "COMMON-LISP-USER"))
                          (if (and (= r 0)
                                   (stringp image)
                                   (= (mem-ref64 (member-table)) 1)
                                   (= (mem-ref64 (- (member-table) 8)) 1)
                                   (not (eq p q))
                                   (= (symbol-value (find-symbol "PROBE" q)) 5)
                                   (null (find-symbol "LATER" q))
                                   (= (funcall (car (symbol-value (find-symbol "KEEP" q))) 1) 8)
                                   (string= (cdr (symbol-value (find-symbol "KEEP" q))) "text")
                                   (= (gc-verify) 0))
                              1 0))))
               7 :timeout 90))))

(test boot-info-and-resolve-name
  ;; the boot information block is written in every build ("DJOSBOOT", version 1, no warm bundle
  ;; staged); RESOLVE-NAME finds kernel exports and linked member functions by name and returns 0 for
  ;; a name nothing defines, without stopping the loader; ENTRY-CLOSURE with a signature makes a
  ;; closure that takes arguments, &optional ones included
  (is (search "returned 1"
              (boot-and-capture
               '((defun main (a)
                   (let ((info (boot-info)) (b (dma-allocate 4096)))
                     (if (and (= (mem-ref8 info) 68) (= (mem-ref8 (+ info 3)) 83) (= (mem-ref8 (+ info 4)) 66)
                              (= (mem-ref8 (+ info 7)) 84) (= (mem-ref64 (+ info 8)) 3) (= (mem-ref64 (+ info 64)) 0) (= (mem-ref64 (+ info 88)) 0)
                              (= (mem-ref64 (+ info 24)) 0) (= (mem-ref64 (+ info 40)) 0)
                              (> (resolve-name (c-name "GENERIC-CRC32" b)) 0)
                              (= (resolve-name (c-name "NO-SUCH-FUNCTION" b)) 0)
                              (> (resolve-name (c-name "ADD2" b)) 0)
                              (= (funcall (entry-closure (resolve-name (c-name "ADD2" b)) 2) 3 4) 7)
                              (= (funcall (entry-closure (resolve-name (c-name "ADD-OPTIONAL" b)) 131074) 5) 15)
                              (= (funcall (entry-closure (resolve-name (c-name "ADD-OPTIONAL" b)) 131074) 5 1) 6))
                         1 0)))
                 (defun c-name (s b)
                   (progn (string-to-mem! s 0 b (string-length s)) (mem-set8! (+ b (string-length s)) 0) b))
                 (defun add2 (x y) (+ x y))
                 (defun add-optional (x &optional (y 10)) (+ x y)))
               0 :timeout 60))))

(defun fasl-sections (member)
  "Alist of (name size pointer relocation-pointer relocation-count) of the COFF MEMBER's sections."
  (loop for k below (djos-cold::le member 2 2)
        for h = (+ 20 (* 40 k))
        collect (list (map 'string #'code-char (remove 0 (subseq member h (+ h 8))))
                      (djos-cold::le member (+ h 16) 4) (djos-cold::le member (+ h 20) 4)
                      (djos-cold::le member (+ h 24) 4) (djos-cold::le member (+ h 32) 2))))

(defun fasl-symbol-name (member index)
  (let* ((table (djos-cold::le member 8 4))
         (strings (+ table (* 18 (djos-cold::le member 12 4))))
         (p (+ table (* 18 index))))
    (if (zerop (djos-cold::le member p 4))
        (let ((start (+ strings (djos-cold::le member (+ p 4) 4))))
          (map 'string #'code-char (subseq member start (position 0 member :start start))))
        (map 'string #'code-char (remove 0 (subseq member p (+ p 8)))))))

(defun reseal-fasl-member (member)
  "MEMBER with the section digest of its FASL header recomputed, after a test changed a section."
  (destructuring-bind (lfasl ltext &rest others) (fasl-sections member)
    (let* ((last (car (last others)))
           (digest (djos-cold:crc32 (subseq member (third ltext) (+ (third last) (second last))))))
      (djos-cold::put member (+ (third lfasl) 56) digest 4))))

(test fasl-writer-member-layout
  ;; host: FASL-MEMBER lays a warm source out as FASL.md describes: .lfasl (header), .ltext, .ldata,
  ;; .linit; one action per top-level form in order; an immediate in .ldata; an ADDR64 relocation for
  ;; DEFINE-ADDRESS against an undefined symbol
  (let* ((member (djos-cold:fasl-member '((defun f (x) (+ x 1))
                                          (defparameter *p* 7)
                                          (define-address *a* "SQUARE")
                                          (write-line "hello"))
                                        '()))
         (sections (fasl-sections member))
         (header (third (assoc ".lfasl" sections :test #'string=)))
         (ldata (assoc ".ldata" sections :test #'string=))
         (linit (third (assoc ".linit" sections :test #'string=))))
    (is (equal '(".lfasl" ".ltext" ".ldata" ".linit") (mapcar #'first sections)))
    (is (equal (coerce (djos-cold::octets djos-cold::*fasl-magic*) 'list) (coerce (subseq member header (+ header 8)) 'list)))
    (is (= 1 (djos-cold::le member (+ header 8) 2)))
    (is (= 68 (djos-cold::le member (+ header 12) 4)) "HAS-INIT and BUNDLE-MEMBER")
    (is (= 4 (djos-cold::le member (+ header 48) 4)) "init_count")
    (is (= (djos-cold::fasl-layout-hash) (djos-cold::le member (+ header 20) 4)))
    (is (= (djos-cold::le member (+ header 56) 4)
           (djos-cold:crc32 (subseq member (third (second sections)) (+ linit (second (fourth sections)))))))
    ;; .linit: count, then (opcode, operand count, operands)
    (is (= 4 (djos-cold::le member linit 4)))
    (is (equal '(#x01 3 #x02 2 #xF0 2 #x07 1)
               (let ((p (+ linit 4)))
                 (loop repeat 4
                       append (let ((op (aref member p)) (n (aref member (+ p 1))))
                                (incf p (+ 2 (* 4 n)))
                                (list op n))))))
    (is (= 1 (djos-cold::le member (+ linit 4 2 8) 4)) "DEFINE-FUNCTION's third operand: F's signature, one parameter")
    (is (= 14 (djos-cold::le member (third ldata) 8)) "the descriptor of 7")
    (is (= 1 (fifth ldata)))
    (let ((relocation (fourth ldata)))
      (is (= 8 (djos-cold::le member relocation 4)) "the second .ldata word")
      (is (= 1 (djos-cold::le member (+ relocation 8) 2)) "ADDR64")
      (is (string= "SQUARE" (fasl-symbol-name member (djos-cold::le member (+ relocation 4) 4)))))))

(defun warm-esp-boot (name &key (warm djos-cold:*warm-sources*) patch (expect "compiled code returned 30") (timeout 120))
  "Builds the cold image NAME with WARM staged on the ESP as esp/warm.bundle, lets PATCH (a function of
the pathname of that file, or NIL) change the file, and boots it.  The image plist and the output."
  (let* ((directory (cold-image-directory name))
         (image (djos-cold:build-cold-image directory :warm warm :argument 5)))
    (when patch (funcall patch (merge-pathnames "esp/warm.bundle" directory)))
    (values image (cold-boot-and-capture directory :expect expect :timeout timeout))))

(defun read-octets (pathname)
  (with-open-file (s pathname :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))

(test warm-fasload-from-esp
  ;; COLD.md 6.1/6.5: the UEFI stage stages \warm.bundle from the boot volume; once COLD-START has
  ;; finished the cold load (COLD-MAIN), it switches to the warm load: COLD-FASLOAD links its member against the cold set and runs its actions in order: a thunk prints
  ;; "warm init", SET-SYMBOL-VALUE sets *WARM-BASE*, SET-SYMBOL-ADDRESS gives *COLD-SQUARE* the
  ;; address of the cold function SQUARE (ADDR64), and the last thunk calls WARM-MAIN, which
  ;; DEFINE-FUNCTION bound: warm-main(5) = cold-main(5) + sum-to(5) = 30 + 15
  (multiple-value-bind (image output) (warm-esp-boot "warm-esp")
    (let ((cold (search "DJOS: cold load finished" output))
          (init (search "DJOS: warm init" output))
          (result (search "DJOS: warm code returned 45" output)))
      (is-true (and cold init (< cold init)) "the warm load starts once the cold load has finished")
      (is (search (format nil "DJOS: warm bundle staged from the boot volume, ~D bytes" (length (getf image :warm-bundle))) output) "~A" output)
      (is-true init)
      (is-true result)
      (is-true (and init result (< init result)) "actions run in source order")
      (is (search "DJOS: warm defparameter 40" output))
      (is (search "DJOS: warm (square 7) through its address 49" output))
      (is (search "DJOS: warm bundle loaded, 1 members" output))
      (is (search "DJOS: compiled code returned 30" output)))))

(test warm-fasload-without-a-file
  ;; a :WARM :ESP kernel whose boot volume has no \warm.bundle stages nothing; the cold set goes on
  (multiple-value-bind (image output) (warm-esp-boot "warm-missing" :patch #'delete-file)
    (declare (ignore image))
    (is (not (search "staged from the boot volume" output)) "~A" output)
    (is (search "DJOS: no warm bundle" output))
    (is (search "DJOS: compiled code returned 30" output))))

(test warm-fasload-rejects-corruption
  ;; a flipped byte inside the member fails its CRC-32 before anything is linked, and stops the boot
  (multiple-value-bind (image output)
      (warm-esp-boot "warm-corrupt" :expect "CRC mismatch" :timeout 60
                     :patch (lambda (pathname)
                              (let ((bytes (read-octets pathname)))
                                (setf (aref bytes 100) (logxor (aref bytes 100) 1))
                                (djos-cold::write-octets pathname bytes))))
    (declare (ignore image))
    (is (search "DJOS: cold-fasload: bundle member CRC mismatch" output) "~A" output)
    (is (not (search "compiled code returned" output)))))

(test warm-fasload-unresolved-symbol
  ;; an ADDR64 relocation against a name nothing defines stops the boot naming it
  (multiple-value-bind (image output)
      (warm-esp-boot "warm-unresolved" :expect "MISSING-FUNCTION" :timeout 60
                     :warm (list (list :forms "rogue" '((defun rogue () 1) (define-address *rogue* "MISSING-FUNCTION")))))
    (declare (ignore image))
    (is (search "DJOS: cold-fasload: unresolved symbol MISSING-FUNCTION" output) "~A" output)))

(test warm-fasload-bad-opcode
  ;; an action whose opcode the loader does not implement stops the boot naming it (here #x55)
  (multiple-value-bind (image output)
      (warm-esp-boot "warm-opcode" :expect "opcode 85" :timeout 60
                     :patch (lambda (pathname)
                              (let* ((bytes (read-octets pathname))
                                     (member (subseq bytes 16))
                                     (linit (third (assoc ".linit" (fasl-sections member) :test #'string=))))
                                (setf (aref member (+ linit 4)) #x55)
                                (djos-cold::write-octets pathname (djos-cold:member-frame (reseal-fasl-member member) 0)))))
    (declare (ignore image))
    (is (search "DJOS: cold-fasload: unsupported .linit opcode 85" output) "~A" output)))

(test cold-disk-boots-cold-then-warm
  ;; DJOS-OS:BUILD-COLD-DISK! packages the cold image as a GPT/FAT32 boot disk (what run-hyperv.ps1
  ;; -Cold boots in Hyper-V): the firmware's own FAT driver finds \warm.bundle by its long name, so
  ;; the cold load runs and then the warm load, as from the esp/ directory
  (let ((directory (cold-image-directory "disk")))
    (multiple-value-bind (image vhdx) (djos-os:build-cold-disk! directory)
      (is (probe-file vhdx))
      (let ((output (cold-boot-and-capture directory :boot-disk image :expect "returned 30" :timeout 90))
            (warm (with-open-file (s (merge-pathnames "warm.bundle" directory)) (file-length s))))
        (is (search (format nil "DJOS: warm bundle staged from the boot volume, ~D bytes" warm) output) "~A" output)
        (is-true (< (search "DJOS: cold load finished" output) (search "DJOS: warm init" output)))
        (is (search "DJOS: warm code returned 45" output))
        (is (search "DJOS: compiled code returned 30" output))))))

(test stack-overflow-without-console
  ;; every kernel runs Lisp on its own stack above an unmapped guard page: unbounded recursion is a
  ;; reported stack overflow, never the firmware's stack running into the descriptor tables (D45)
  (let ((output (boot-and-capture '(defun main (a) (+ 1 (main a))) 0 :expect "stack overflow" :timeout 120)))
    (is (search "DJOS: stack overflow" output) "~A" output)))

(test apply-and-tail-apply
  ;; APPLY spreads its last argument into the call; in tail position it jumps, so a million deep
  ;; recursion through APPLY runs in constant stack, also when the argument count changes (D46)
  (is (search "returned 10" (boot-and-capture '((defun main (a) (apply (function add3) 1 (list 2 a)))
                                                 (defun add3 (x y z) (+ x (+ y z))))
                                               7)))
  (is (search "returned 9" (boot-and-capture '(defun main (a) (apply (lambda (x y) (+ x y)) (list 4 a))) 5)))
  (is (search "returned 4" (boot-and-capture '((defun main (a) (+ (apply (function four) nil) (- a a)))
                                                (defun four () 4))
                                              3)))
  (is (search "returned 1000000" (boot-and-capture '((defun main (a) (count-up 1000000 a))
                                                      (defun count-up (n acc)
                                                        (if (= n 0) acc (apply (function count-up) (- n 1) (list (+ acc 1))))))
                                                    0)))
  (is (search "returned 5" (boot-and-capture '((defun main (a) (walk 1000001 a 3))
                                                (defun walk (n x y) (if (= n 0) x (apply (function walk-two) (list (- n 1) y))))
                                                (defun walk-two (n x) (apply (function walk) n (list x 5))))
                                              1))))

(test closure-tail-calls
  ;; FUNCALL in tail position jumps to closures too: from closure bodies, between closures, through
  ;; LABELS, with boxed captured variables and with arguments spilled from R9-R11 (D46)
  (dolist (probe '(((defun main (a) (let ((k a)) (ping-pong (lambda (self other n) (if (= n 0) k (funcall other other self (- n 1)))) 1000000)))
                    (defun ping-pong (f n) (funcall f f f n)))
                   ((defun main (a) (labels ((ev (n) (if (= n 0) a (od (- n 1)))) (od (n) (if (= n 0) 0 (ev (- n 1))))) (ev 1000000))))
                   ((defun main (a) (let ((f nil)) (progn (setq f (lambda (n) (if (= n 0) a (funcall f (- n 1))))) (funcall f 1000000)))))
                   ((defun main (a) (let ((f nil)) (progn (setq f (lambda (n acc) (cond ((= n 0) (- acc 1000000)) (t (let ((m (- n 1)) (b (+ acc 1))) (funcall f m b)))))) (funcall f 1000000 a)))))
                   ((defun main (a) (let ((f nil)) (progn (setq f (lambda (n w x y z) (if (= n 0) (+ w z) (funcall f (- n 1) x y z w)))) (funcall f 1000001 a 0 0 1)))))
                   ((defun main (a) (let ((f nil)) (progn (setq f (lambda (n) (if (= n 0) a (when t (funcall f (- n 1)))))) (funcall f 1000000)))))))
    (is (search "returned 7" (boot-and-capture probe 7)))))

(test interpreted-tail-calls
  ;; the evaluator evaluates the last form of a body, the chosen COND clause and the last AND/OR form
  ;; as tail calls, and APPLY (spreading its arguments) tail-calls: 100000 deep in constant stack (D46)
  (let ((out (boot-and-capture '(defun main (a) (repl)) 0 :semispace-limit 32768 :timeout 300 :expect "returned 0"
                               :input (format nil "~{~A~%~}quit~%"
                                              '("(defun down (n) (if (= n 0) 'done (down (- n 1))))"
                                                "(down 100000)"
                                                "(defun dc (n) (cond ((= n 0) 'cond-done) (t (let ((m (- n 1))) (dc m)))))"
                                                "(dc 100000)"
                                                "(defun da (n) (and t (or nil (if (= n 0) 'and-or-done (da (- n 1))))))"
                                                "(da 100000)"
                                                "(defun dp (n acc) (if (= n 0) acc (progn (setq acc (+ acc 1)) (apply 'dp (- n 1) (list acc)))))"
                                                "(dp 100000 0)"
                                                "(defun dl (n) (if (= n 0) 'lambda-done (apply (lambda (m) (dl m)) (list (- n 1)))))"
                                                "(dl 100000)"
                                                "(defun df (n) (if (= n 0) 'funcall-done (funcall 'df (- n 1))))"
                                                "(df 100000)"
                                                "(defun dg (f n) (if (= n 0) 'closure-done (funcall f f (- n 1))))"
                                                "(dg (lambda (g m) (dg g m)) 100000)"
                                                "(apply '+ 1 '(2))"
                                                "(apply (lambda (x y z) (list z y x)) 1 2 '(3))")))))
    (is (search "> DONE" out) "~A" out)
    (is (search "> COND-DONE" out))
    (is (search "> AND-OR-DONE" out))
    (is (search "> 100000" out))
    (is (search "> LAMBDA-DONE" out))
    (is (search "> FUNCALL-DONE" out))
    (is (search "> CLOSURE-DONE" out))
    (is (search "> 3" out))
    (is (search "> (3 2 1)" out))
    (is (search "returned 0" out))))
