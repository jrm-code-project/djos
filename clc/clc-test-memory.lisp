;;; -*- mode: lisp; -*-
;;; Memory on the target (split from clc-test.lisp): ROOM, object identity, memory regions, mapped files and page faults.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(test printer-identity-lifetime
  "Printer IDs survive moves without keeping transient objects alive or sharing circle labels."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (let* ((x (list 1)) (id (djos-system::object-identity x))
                    (weak (djos-system::join-thread
                           (djos-system::make-thread
                            (lambda ()
                              (let ((temp (vector 1)))
                                (djos-system::object-identity temp)
                                (dotimes (i 2000) (djos-system::object-identity (list i)))
                                (djos-system::make-weak-pointer temp)))))))
               (djos-system::%gc 3)
               (format t "~&IDENTITIES ~S ~S~%" (= id (djos-system::object-identity x))
                       (null (djos-system::weak-pointer-value weak)))
               (setf (cdr x) x)
               (let ((*print-circle* t) (*print-pretty* nil))
                 (format t "~&CIRCLES ~A ~S~%" x x)))))))
    (is (search "IDENTITIES T T" output) "~A" output)
    (is (search "CIRCLES #1=(1 . #1#) #1=(1 . #1#)" output) "~A" output)))

(test room-report
  "ROOM reports both spaces, counts an allocated byte vector and respects the detail level."
  (let ((output
          (boot-split
           '((defvar *room-payload* (make-array 1048576 :element-type '(unsigned-byte 8)))
             (let ((bins (make-array #.djos-constants:+room-slots+ :initial-element 0)))
               (djos-system::%with-kernel-lock (djos-system::%heap-usage bins))
               (multiple-value-bind (bytes count rows) (djos-system::room-dynamic bins)
                 (format t "~&CENSUS ~S~%"
                         (and (plusp count) (> bytes (length *room-payload*))
                              (= bytes (let sum ((i #.djos-constants:+room-type-slots+) (total 0))
                                         (if (= i (length bins)) total
                                             (sum (+ i 4) (+ total (svref bins i) (svref bins (1+ i)))))))
                              (>= (svref bins #.(* 2 (djos-constants:widetag :simple-array-unsigned-byte-8)))
                                  (length *room-payload*))
                              (every (lambda (row) (and (plusp (first row)) (plusp (second row)))) rows)))))
             (format t "~&VALUES ~S~%" (multiple-value-list (room)))
             (let ((short (with-output-to-string (*standard-output*) (room nil)))
                   (full (with-output-to-string (*standard-output*) (room t))))
               (format t "~&DETAIL ~S ~S ~D~%"
                       (and (search "Control stack usage" short) (not (search "Breakdown" short)))
                       (and (search "code 64 KiB to <1 MiB" full)
                            (not (null (search "simple-array-unsigned-byte-8" full))))
                       (djos-system::gc-verify))))
           :qemu-arguments '("-smp" "2"))))
    (is (search "CENSUS T" output) "~A" output)
    (is (search "Dynamic space usage is:" output))
    (is (search "0 nursery" output))
    (is (search "3 old" output))
    (is (search "Free for DMA or code:" output))
    (is (search "dynamic objects (space total)" output))
    (is (search "code objects" output))
    (is (search "immobile objects (space total)" output))
    (is (search "VALUES NIL" output))
    (is (search "DETAIL T T 0" output) "~A" output)))

;;; Memory regions (D70; OS.md 9.1)

(defparameter *memory-region-forms*
  '((in-package "DJOS-CL-USER")
    (defun region-fault (function)
      ;; :READ, :WRITE or :EXECUTE when FUNCTION's access faults (and whether a region was named),
      ;; else :NONE
      (handler-case (progn (funcall function) :none)
        (djos-system::memory-fault-error (e)
          (list (djos-system::memory-fault-error-access e)
                (if (djos-system::memory-fault-error-region e) :region :no-region)))))
    (defun region-frames () (djos-system::interrupt-field 264))
    (let* ((frames (region-frames))
           (r (djos-system::make-memory-region 10000))
           (address (djos-system::memory-region/address r)))
      (format t "~&WINDOW ~:[NO~;YES~]~%" (= address (djos-system::region-window-base)))
      (format t "~&FRAMES ~D~%" (- (region-frames) frames))
      (format t "~&PROTECTION ~S~%" (djos-system::memory-region-protection r))
      (format t "~&ZERO ~D~%" (let ((sum 0))
                                (dotimes (i 10000 sum) (incf sum (djos-system::memory-region-ref8 r i)))))
      (setf (djos-system::memory-region-ref8 r 0) 42)
      (setf (djos-system::memory-region-ref32 r 9996) #xDEADBEEF)
      (setf (djos-system::memory-region-ref16 r 5000) 1234)
      (format t "~&READ ~D ~X ~D~%" (djos-system::memory-region-ref8 r 0) (djos-system::memory-region-ref32 r 9996)
              (djos-system::memory-region-ref16 r 5000))
      (multiple-value-bind (physical protection uncached) (djos-system::memory-region-page r 0)
        (format t "~&PAGE ~:[NONE~;SOME~] ~S ~S~%" (plusp physical) protection uncached))
      (format t "~&BOUNDS ~A~%" (handler-case (djos-system::memory-region-ref8 r 10000)
                                  (djos-system::memory-fault-error () :fault) (error () :error)))
      (djos-system::protect-memory-region r :read)
      (format t "~&READ-ONLY ~S ~S ~D~%" (region-fault (lambda () (setf (djos-system::memory-region-ref8 r 1) 7)))
              (djos-system::memory-region-protection r) (djos-system::memory-region-ref8 r 0))
      (djos-system::protect-memory-region r :none)
      (format t "~&NO-ACCESS ~S~%" (region-fault (lambda () (djos-system::memory-region-ref8 r 0))))
      (djos-system::protect-memory-region r :read-write :start 4096 :end 4097)
      (format t "~&MIXED ~S ~S ~S~%" (djos-system::memory-region-protection r 0)
              (djos-system::memory-region-protection r 4096) (djos-system::memory-region-protection r 8192))
      (setf (djos-system::memory-region-ref8 r 4100) 9)
      ;; a handler that fixes the protection and tries again
      (format t "~&RETRY ~D~%"
              (handler-case (djos-system::memory-region-ref8 r 0)
                (djos-system::memory-fault-error ()
                  (djos-system::protect-memory-region r :read-write)
                  (djos-system::memory-region-ref8 r 0))))
      (format t "~&GUARD ~S~%" (region-fault (lambda () (djos-system::%mem-ref8 (+ address 12288)))))
      ;; no-execute: mov rdx, 84 (fixnum 42); ret
      (djos-system::replace-memory-region r (coerce '(#x48 #xC7 #xC2 84 0 0 0 #xC3) '(vector (unsigned-byte 8))))
      (format t "~&NX ~D ~S~%" (djos-system::interrupt-field 296)
              (region-fault (lambda () (djos-system::%call-unit-entry address))))
      (djos-system::protect-memory-region r :read-execute :end 4096)
      (format t "~&EXECUTE ~D~%" (djos-system::%call-unit-entry address))
      (format t "~&DESTROY ~S ~S ~D~%" (djos-system::destroy-memory-region r) (djos-system::destroy-memory-region r)
              (- (region-frames) frames))
      (format t "~&AFTER ~S ~A~%" (region-fault (lambda () (djos-system::%mem-ref8 address)))
              (handler-case (djos-system::memory-region-ref8 r 0) (error () :error)))
      (let ((again (djos-system::make-memory-region 4096)))
        (format t "~&REUSED ~:[NO~;YES~] ~D~%" (= (djos-system::memory-region/address again) address)
                (djos-system::memory-region-ref8 again 0))
        (djos-system::destroy-memory-region again)))
    ;; a region of 768 pages takes two kernel calls each way
    (let* ((frames (region-frames)) (r (djos-system::make-memory-region (* 3 1024 1024))))
      (setf (djos-system::memory-region-ref8 r (- (* 3 1024 1024) 1)) 77)
      (format t "~&BIG ~D ~D~%" (- (region-frames) frames) (djos-system::memory-region-ref8 r (- (* 3 1024 1024) 1)))
      (djos-system::destroy-memory-region r)
      (format t "~&BIG-FREED ~D~%" (- (region-frames) frames)))
    ;; physical memory a region maps but does not own: a DMA block
    (let* ((frames (region-frames))
           (block (djos-system::%dma-allocate 4096)))
      (djos-system::%mem-set8 (+ block 10) 99)
      (let ((r (djos-system::make-memory-region 4096 :physical block)))
        (multiple-value-bind (physical protection uncached) (djos-system::memory-region-page r 0)
          (format t "~&PHYSICAL ~:[NO~;YES~] ~S ~S ~D~%" (= physical block) protection uncached
                  (djos-system::memory-region-ref8 r 10)))
        (setf (djos-system::memory-region-ref8 r 11) 98)
        (djos-system::destroy-memory-region r)
        (format t "~&SHARED ~D ~D ~D~%" (djos-system::%mem-ref8 (+ block 11)) (djos-system::%mem-ref8 (+ block 10))
                (- (region-frames) frames))))
    ;; uncached frames of its own (no other mapping of them is used meanwhile)
    (let ((r (djos-system::make-memory-region 4096 :uncached t)))
      (setf (djos-system::memory-region-ref32 r 8) 123456)
      (format t "~&UNCACHED ~S ~D~%" (nth-value 2 (djos-system::memory-region-page r 0))
              (djos-system::memory-region-ref32 r 8))
      (djos-system::destroy-memory-region r))
    ;; an unhandled fault ends a thread, not the system
    (let ((r (djos-system::make-memory-region 4096 :protection :none)))
      (format t "~&THREAD ~S~%" (djos-system::join-thread
                                 (djos-system::make-thread (lambda () (djos-system::memory-region-ref8 r 0)))
                                 :default :ended))
      (djos-system::destroy-memory-region r))
    (format t "~&REGIONS ~D~%" (length (djos-system::memory-regions))))
  "Guest probes shared by both memory-region tests.  Exercise allocation, access faults,
page protections, physical mappings and frame reuse, printing results for the host.")

(defun check-memory-region-output (output)
  "Assert the common memory-region markers in serial OUTPUT, including fault types,
successful retries, shared physical contents and zero live regions after cleanup."
  (flet ((has (s)
           "Require S in the region probe's serial output, showing the tail on failure."
           (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
    (has "WINDOW YES")
    (has "FRAMES 3")
    (has "PROTECTION :READ-WRITE")
    (has "ZERO 0")
    (has "READ 42 DEADBEEF 1234")
    (has "PAGE SOME :READ-WRITE NIL")
    (has "BOUNDS ERROR")
    (has "READ-ONLY (:WRITE :REGION) :READ 42")
    (has "NO-ACCESS (:READ :REGION)")
    (has "MIXED :NONE :READ-WRITE :NONE")
    (has "RETRY 42")
    (has "GUARD (:READ :NO-REGION)")
    (has "NX 1 (:EXECUTE :REGION)")
    (has "EXECUTE 42")
    (has "DESTROY T NIL 0")
    (has "AFTER (:READ :NO-REGION) ERROR")
    (has "REUSED YES 0")
    (has "BIG 768 77")
    (has "BIG-FREED 0")
    (has "PHYSICAL YES :READ-WRITE NIL 99")
    (has "SHARED 98 99 0")
    (has "UNCACHED T 123456")
    (has "THREAD :ENDED")
    (has "REGIONS 0")
    (has "DJOS: compiled code returned")))

(test memory-regions
  "Regions in the region window (D70): zeroed frames of the boot heap, read and written within
bounds; protection changed for the whole region or a page of it, an access it refuses (or a guard
page's, or a destroyed region's) a MEMORY-FAULT-ERROR naming the access, which a handler can answer
by changing the protection and trying again; no-execute pages and executable ones; frames back to
the pool when destroyed and the window's addresses reused; a region over physical memory it does
not own; an unhandled fault ends its thread only."
  (check-memory-region-output (boot-split *memory-region-forms* :timeout 300)))

(test memory-regions-smp
  "The same on four CPUs, then the synchronous TLB shootdown (D70): threads on other CPUs read a
region in a loop, holding its translation, while thread 0 takes the read permission away, and again
while it destroys another region: every thread faults on its next read, none goes on reading."
  (let ((output (boot-split
                 (append *memory-region-forms*
                         '((let ((before (djos-system::interrupt-field 304)))
                             (dolist (action (list (lambda (r) (djos-system::protect-memory-region r :none))
                                                   (lambda (r) (djos-system::destroy-memory-region r))))
                               (let* ((r (djos-system::make-memory-region 4096))
                                      (address (djos-system::memory-region/address r))
                                      (counts (make-array 3 :initial-element 0))
                                      (threads
                                        (mapcar (lambda (k)
                                                  (djos-system::make-thread
                                                   (lambda ()
                                                     (region-fault
                                                      (lambda ()
                                                        (do () (nil)
                                                          (djos-system::%mem-ref8 address)
                                                          (setf (aref counts k) (+ (aref counts k) 1))))))))
                                                '(0 1 2))))
                                 ;; every thread has read the page (and holds its translation)
                                 (do () ((every #'plusp counts)) (djos-system::thread-yield))
                                 (funcall action r)
                                 (format t "~&SHOT ~S~%" (mapcar #'djos-system::join-thread threads))
                                 (when (djos-system::memory-region/live r) (djos-system::destroy-memory-region r))))
                             (format t "~&SHOOTDOWNS ~:[NONE~;SOME~]~%" (> (djos-system::interrupt-field 304) before))
                             (format t "~&CPUS-ONLINE ~D~%" (djos-system::interrupt-field 176)))))
                 :timeout 600 :qemu-arguments '("-smp" "4"))))
    (check-memory-region-output output)
    (is (eql 4 (output-number "CPUS-ONLINE" output)))
    (is (search "SHOT ((:READ :REGION) (:READ :REGION) (:READ :REGION))" output) "~A" output)
    (is (search "SHOT ((:READ :NO-REGION) (:READ :NO-REGION) (:READ :NO-REGION))" output) "~A" output)
    (is (search "SHOOTDOWNS SOME" output))))

(defparameter *mapped-file-forms*
  '((in-package "DJOS-CL-USER")
    (defun file-bytes (path)
      (with-open-file (s path :element-type '(unsigned-byte 8))
        (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
    (defun write-bytes (path bytes)
      (with-open-file (s path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (write-sequence bytes s)))
    (defun outcome (function)
      (handler-case (funcall function)
        (djos-system::memory-fault-error (e) (list :fault (djos-system::memory-fault-error-access e)))
        (file-error () :file-error)
        (error () :error)))
    (let ((data (make-array 10000 :element-type '(unsigned-byte 8))))
      (dotimes (i 10000) (setf (aref data i) (mod i 251)))
      (write-bytes "/maps/a.bin" data)
      ;; read-only
      (let ((m (djos-system::map-file "/maps/a.bin")))
        (format t "~&INPUT ~D ~D ~X ~:[NO~;YES~] ~S~%" (djos-system::mapped-file/length m)
                (djos-system::mapped-file-ref8 m 5000) (djos-system::mapped-file-ref32 m 0)
                (<= (djos-system::region-window-base) (djos-system::mapped-file-address m))
                (djos-system::memory-region-protection (djos-system::mapped-file/region m)))
        (format t "~&RAW ~D~%" (djos-system::%mem-ref8 (+ (djos-system::mapped-file-address m) 9999)))
        (format t "~&READ-ONLY ~S ~S~%" (outcome (lambda () (setf (djos-system::mapped-file-ref8 m 0) 1)))
                (djos-system::sync-mapped-file m))
        (format t "~&UNMAP ~S ~S ~S~%" (djos-system::unmap-file m) (djos-system::unmap-file m)
                (outcome (lambda () (djos-system::mapped-file-ref8 m 0)))))
      ;; private: never written back
      (let ((m (djos-system::map-file "/maps/a.bin" :direction :private :offset 100 :length 10)))
        (setf (djos-system::mapped-file-ref8 m 0) 200)
        (format t "~&PRIVATE ~D ~S ~S ~D~%" (djos-system::mapped-file-ref8 m 0) (djos-system::sync-mapped-file m)
                (djos-system::unmap-file m) (aref (file-bytes "/maps/a.bin") 100)))
      ;; shared, a window of the file: written back where it lies
      (let ((m (djos-system::map-file "/maps/a.bin" :direction :io :offset 4096 :length 100)))
        (format t "~&WINDOW ~D~%" (djos-system::mapped-file-ref8 m 0))
        (format t "~&CLEAN ~S~%" (djos-system::sync-mapped-file m))
        (djos-system::replace-mapped-file m (coerce '(1 2 3 4) '(vector (unsigned-byte 8))) :start 96)
        (format t "~&BEFORE-SYNC ~D~%" (aref (file-bytes "/maps/a.bin") 4192))
        (format t "~&SYNC ~S ~S~%" (djos-system::sync-mapped-file m) (djos-system::sync-mapped-file m))
        (let ((after (file-bytes "/maps/a.bin")))
          (format t "~&SYNCED ~D ~S ~D~%" (length after) (coerce (subseq after 4191 4197) 'list)
                  (count-if-not #'identity (map 'list (lambda (a b) (= a b)) after data))))
        (djos-system::unmap-file m))
      ;; two threads writing halves of one mapping
      (let* ((m (djos-system::map-file "/maps/a.bin" :direction :io :offset 0 :length 8192))
             (threads (mapcar (lambda (k)
                                (djos-system::make-thread
                                 (lambda () (do ((i (* k 4096) (1+ i))) ((>= i (* (1+ k) 4096)))
                                              (setf (djos-system::mapped-file-ref8 m i) (+ k 7))))))
                              '(0 1))))
        (mapc #'djos-system::join-thread threads)
        (djos-system::unmap-file m)
        (let ((after (file-bytes "/maps/a.bin")))
          (format t "~&THREADS ~D ~D ~D~%" (count 7 after :end 4096) (count 8 after :start 4096 :end 8192)
                  (aref after 8192)))))
    ;; demand paged (D73): pages filled when touched, written pages dirty until synced
    (let* ((frames (djos-system::interrupt-field 264))
           (m (djos-system::map-file "/maps/a.bin" :direction :io)))
      (format t "~&PAGED ~D ~D ~D ~S~%" (- (djos-system::interrupt-field 264) frames)
              (djos-system::mapped-file-ref8 m 9000) (- (djos-system::interrupt-field 264) frames)
              (djos-system::mapped-file-dirty-pages m))
      (setf (djos-system::mapped-file-ref8 m 5000) 1)
      (setf (djos-system::mapped-file-ref8 m 5001) 2)
      (format t "~&DIRTY ~S ~D~%" (djos-system::mapped-file-dirty-pages m) (- (djos-system::interrupt-field 264) frames))
      (format t "~&RESYNC ~S ~S ~S" (djos-system::sync-mapped-file m) (djos-system::mapped-file-dirty-pages m)
              (djos-system::sync-mapped-file m))
      (setf (djos-system::mapped-file-ref8 m 5002) 3)
      (format t " ~S ~S~%" (djos-system::mapped-file-dirty-pages m) (djos-system::unmap-file m))
      (format t "~&PAGES-WRITTEN ~S~%" (coerce (subseq (file-bytes "/maps/a.bin") 5000 5003) 'list)))
    ;; a text file mapped past its end: longer when written back
    (with-open-file (s "/maps/t.txt" :direction :output) (write-string "hello" s))
    (djos-system::with-mapped-file (m "/maps/t.txt" :direction :io :length 8)
      (djos-system::replace-mapped-file m (coerce (map 'list #'char-code "!!!") '(vector (unsigned-byte 8))) :start 5))
    (with-open-file (s "/maps/t.txt") (format t "~&GROWN ~S~%" (read-line s)))
    ;; created
    (djos-system::with-mapped-file (m "/maps/new.bin" :direction :io :if-does-not-exist :create :length 4096)
      (setf (djos-system::mapped-file-ref32 m 4092) #xCAFEBABE))
    (let ((b (file-bytes "/maps/new.bin")))
      (format t "~&CREATED ~D ~X~%" (length b) (logior (aref b 4092) (ash (aref b 4093) 8) (ash (aref b 4094) 16) (ash (aref b 4095) 24))))
    (format t "~&MISSING ~S ~S ~S~%" (djos-system::map-file "/maps/none.bin" :if-does-not-exist nil)
            (outcome (lambda () (djos-system::map-file "/maps/none.bin")))
            (outcome (lambda () (djos-system::map-file "/maps/none.bin" :if-does-not-exist :create))))
    (format t "~&BAD ~S ~S ~S~%" (outcome (lambda () (djos-system::map-file "/maps/t.txt" :length 0)))
            (outcome (lambda () (djos-system::map-file "/maps/t.txt" :offset 4 :length 10)))
            (outcome (lambda () (djos-system::map-file "/maps/t.txt" :direction :output))))
    ;; left by an error: unmapped, and written back
    (format t "~&UNWOUND ~S~%" (outcome (lambda () (djos-system::with-mapped-file (m "/maps/t.txt" :direction :io)
                                                     (setf (djos-system::mapped-file-ref8 m 0) 72)
                                                     (error "leaving")))))
    (with-open-file (s "/maps/t.txt") (format t "~&KEPT ~S~%" (read-line s)))
    (format t "~&LEFT ~D ~D~%" (length (djos-system::mapped-files)) (length (djos-system::memory-regions))))
  "Guest forms for MAPPED-FILES.  Create files on the in-memory volume and report how
mapping protections, concurrent updates and writeback affect the bytes read through files.")

(test mapped-files
  "Memory-mapped files (D72) on the volume in memory: a read-only mapping read through its accessors
and as raw memory, a write to it a memory fault; a private mapping never written back; a shared
window of a file written back where it lies, only when changed; two threads writing one mapping; a
text file mapped past its end grows when written back; a file created by mapping it; missing files
and bad arguments; WITH-MAPPED-FILE left by an error still writes back and unmaps; no mapping or
region is left."
  (let ((output (boot-split *mapped-file-forms* :timeout 300)))
    (flet ((has (s)
             "Check for S in the file mapping log, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "INPUT 10000 231 3020100 YES :READ")
      (has "RAW 210")
      (has "READ-ONLY (:FAULT :WRITE) NIL")
      (has "UNMAP T NIL :ERROR")
      (has "PRIVATE 200 NIL T 100")
      (has "WINDOW 80")
      (has "CLEAN NIL")
      (has "BEFORE-SYNC 176")
      (has "SYNC T NIL")
      (has "SYNCED 10000 (175 1 2 3 4 180) 4")
      (has "THREADS 4096 4096 160")
      (has "PAGED 0 215 1 NIL")
      (has "DIRTY (4096) 2")
      (has "RESYNC T NIL NIL (4096) T")
      (has "PAGES-WRITTEN (1 2 3)")
      (has "GROWN \"hello!!!\"")
      (has "CREATED 4096 CAFEBABE")
      (has "MISSING NIL :FILE-ERROR :ERROR")
      (has "BAD :ERROR :ERROR :ERROR")
      (has "UNWOUND :ERROR")
      (has "KEPT \"Hello!!!\"")
      (has "LEFT 0 0")
      (has "DJOS: compiled code returned"))))

(defparameter *page-fault-forms*
  '((in-package "DJOS-CL-USER")
    (defun region-frames () (djos-system::interrupt-field 264))
    (defun fault-outcome (function)
      (handler-case (funcall function)
        (djos-system::memory-fault-error (e) (list :fault (djos-system::memory-fault-error-access e)))
        (error () :error)))
    ;; demand zero: nothing mapped until touched
    (let* ((frames (region-frames))
           (r (djos-system::make-memory-region (* 3 4096) :populate nil)))
      (format t "~&LAZY ~D ~S ~S~%" (- (region-frames) frames) (djos-system::memory-region-populated? r 0)
              (djos-system::memory-region-protection r 4096))
      (format t "~&TOUCH ~D ~D ~S ~S~%" (djos-system::memory-region-ref8 r 5000) (- (region-frames) frames)
              (djos-system::memory-region-populated? r 4096) (djos-system::memory-region-populated? r 0))
      ;; a raw store (a pseudo-atomic primitive) to a page not mapped yet
      (djos-system::%mem-set8 (+ (djos-system::memory-region/address r) 8200) 77)
      (format t "~&RAW ~D ~D~%" (djos-system::memory-region-ref8 r 8200) (- (region-frames) frames))
      ;; an access across two pages, the second not mapped
      (djos-system::release-memory-region-pages r)
      (setf (djos-system::memory-region-ref32 r 4094) #x11223344)
      (format t "~&ACROSS ~X ~D~%" (djos-system::memory-region-ref32 r 4094) (- (region-frames) frames))
      (format t "~&RELEASED ~D ~D ~S ~D~%" (djos-system::release-memory-region-pages r) (- (region-frames) frames)
              (djos-system::memory-region-populated? r 4096) (djos-system::memory-region-ref8 r 4095))
      ;; protection given to pages not mapped yet, kept until they are
      (djos-system::protect-memory-region r :none :start 8192)
      (format t "~&PENDING ~S ~S~%" (djos-system::memory-region-protection r 8192)
              (fault-outcome (lambda () (djos-system::memory-region-ref8 r 8192))))
      (djos-system::destroy-memory-region r)
      (format t "~&LAZY-FREED ~D~%" (- (region-frames) frames)))
    ;; a pager: each page filled when first touched, with its page number
    (let* ((fills 0)
           (r (djos-system::make-memory-region (* 8 4096)
                                               :protection :read
                                               :fill (lambda (region offset address)
                                                       (declare (ignore region))
                                                       (incf fills)
                                                       (dotimes (i 4096) (djos-system::%mem-set8 (+ address i) (floor offset 4096)))))))
      (let ((sum 0) (live (list 1 2 3)))
        (dotimes (i 8) (incf sum (+ i (djos-system::memory-region-ref8 r (+ 100 (* i 4096))))))
        (format t "~&FILLED ~D ~D ~S ~S~%" sum fills (djos-system::memory-region-protection r 0) live))
      (dotimes (i 8) (djos-system::memory-region-ref8 r (* i 4096)))
      (format t "~&ONCE ~D ~S~%" fills (fault-outcome (lambda () (setf (djos-system::memory-region-ref8 r 0) 1))))
      (djos-system::destroy-memory-region r))
    ;; a collection while a fault is being answered: what the faulting code holds survives it
    (let* ((before (djos-system::gc-count))
           (r (djos-system::make-memory-region 4096 :fill (lambda (region offset address)
                                                            (declare (ignore region offset))
                                                            (let ((junk nil))
                                                              (dotimes (i 400000) (push (list i i) junk))
                                                              (djos-system::%mem-set8 address (length junk))))))
           (keep (let ((strings '()))
                   (dotimes (i 1000 (nreverse strings))
                     (push (make-string 3 :initial-element (code-char (+ 65 (mod i 26)))) strings)))))
      (let ((value (djos-system::memory-region-ref8 r 0)))
        (format t "~&COLLECTED ~:[NO~;YES~] ~D ~D ~S~%" (> (djos-system::gc-count) before) value (length keep)
                (list (first keep) (nth 999 keep))))
      (djos-system::destroy-memory-region r))
    ;; a fault handler: writes to a read-only region opened page by page
    (let* ((handled 0)
           (r (djos-system::make-memory-region (* 2 4096) :protection :read
                                               :fault-handler (lambda (region offset access)
                                                                (incf handled)
                                                                ;; true either way: a read is
                                                                ;; "answered" without a change
                                                                (when (eq access :write)
                                                                  (djos-system::protect-memory-region
                                                                   region :read-write :start (* 4096 (floor offset 4096))
                                                                   :end (* 4096 (1+ (floor offset 4096)))))
                                                                t))))
      (setf (djos-system::memory-region-ref8 r 10) 5)
      (setf (djos-system::memory-region-ref8 r 11) 6)
      (format t "~&HANDLED ~D ~D ~S ~S~%" handled (djos-system::memory-region-ref8 r 10)
              (djos-system::memory-region-protection r 0) (djos-system::memory-region-protection r 4096))
      ;; a handler that answers without changing anything: the fault becomes an error
      (djos-system::protect-memory-region r :none)
      (setq handled 0)
      (format t "~&UNANSWERED ~S ~D~%" (fault-outcome (lambda () (djos-system::memory-region-ref8 r 0))) handled)
      (djos-system::destroy-memory-region r))
    ;; four threads touching one region on four CPUs: each page filled once
    (let* ((fills (make-array 64 :initial-element 0))
           (r (djos-system::make-memory-region (* 64 4096)
                                               :fill (lambda (region offset address)
                                                       (declare (ignore region))
                                                       (incf (aref fills (floor offset 4096)))
                                                       (djos-system::%mem-set8 address 1))))
           (threads (mapcar (lambda (k)
                              (djos-system::make-thread
                               (lambda ()
                                 (let ((sum 0))
                                   (dotimes (p 64 sum)
                                     (incf sum (djos-system::memory-region-ref8 r (* 4096 (mod (+ p (* 16 k)) 64)))))))))
                            '(0 1 2 3))))
      (format t "~&THREADS ~S ~S~%" (mapcar #'djos-system::join-thread threads)
              (remove-duplicates (coerce fills 'list)))
      (djos-system::destroy-memory-region r))
    ;; four threads after the same pages (D175): a fault may arrive after another thread has filled the
    ;; page, or, in every other round, while the page is being released; the access is retried
    (let ((wrong '()))
      (dotimes (round 600)
        (let* ((r (djos-system::make-memory-region (* 64 4096)
                                                   :fill (lambda (region offset address)
                                                           (declare (ignore region offset))
                                                           (djos-system::%mem-set8 address 1))))
               (threads (mapcar (lambda (k)
                                  (declare (ignore k))
                                  (djos-system::make-thread
                                   (lambda ()
                                     (handler-case (let ((sum 0))
                                                     (dotimes (p 64 sum)
                                                       (incf sum (djos-system::memory-region-ref8 r (* 4096 p)))))
                                       (error () :fault)))))
                                '(0 1 2 3))))
          (when (oddp round) (dotimes (i 4) (djos-system::release-memory-region-pages r)))
          (dolist (sum (mapcar #'djos-system::join-thread threads))
            (unless (eql sum 64) (push (list (if (oddp round) :released :filled) sum) wrong)))
          (djos-system::destroy-memory-region r)))
      (format t "~&RACES ~D ~S~%" (length wrong) (remove-duplicates wrong :test #'equal)))
    ;; the states those races pass through, held on purpose (D175): a fault already answered; a page
    ;; whose entry another thread, holding the mutex, has closed or unmapped for 50 ms
    (let* ((r (djos-system::make-memory-region 4096 :fill (lambda (region offset address)
                                                            (declare (ignore region offset))
                                                            (djos-system::%mem-set8 address 7))))
           (at (djos-system::memory-region/address r)))
      (flet ((meanwhile (change restore)
               (let* ((ready nil)
                      (other (djos-system::make-thread
                              (lambda ()
                                (djos-system::call-with-mutex (djos-system::memory-region/mutex r)
                                  (lambda ()
                                    (funcall change)
                                    (setq ready t)
                                    (sleep 1/20)
                                    (funcall restore)))))))
                 (do () (ready) (djos-system::thread-yield))
                 (prog1 (fault-outcome (lambda () (djos-system::memory-region-ref8 r 0)))
                   (djos-system::join-thread other)))))
        (format t "~&STATES ~S ~S ~S ~S~%"
                (djos-system::memory-region-ref8 r 0)
                (fault-outcome (lambda () (djos-system::%region-fault at 0 0)))
                (meanwhile (lambda () (djos-system::%region-protect at 1 0))
                           (lambda () (djos-system::%region-protect at 1 3)))
                (meanwhile (lambda () (djos-system::%region-unmap at 1))
                           (lambda () (setf (svref (djos-system::memory-region/populated r) 0) nil))))
        ;; a protection that does refuse is still an error
        (djos-system::protect-memory-region r :none)
        (format t "~&REFUSED ~S~%" (fault-outcome (lambda () (djos-system::memory-region-ref8 r 0)))))
      (djos-system::destroy-memory-region r))
    (format t "~&REGIONS ~D~%" (length (djos-system::memory-regions))))
  "Guest forms for PAGE-FAULTS.  Report frame use and access outcomes as deferred pages
are populated, including faults raised concurrently by several worker threads.")

(test page-faults
  "Resumable page faults (D73), on four CPUs: regions populated on demand, zeroed or filled by a
pager when first touched (by the accessors, by a raw pseudo-atomic store, by an access across two
pages), released and filled again, with protections given to pages not mapped yet; a collection
inside a fault leaves what the faulting code holds intact; a fault handler opens pages for writing
and the writes go on; one that answers without changing anything makes the fault an error; four
threads touching one region fill each page once; 600 rounds of four threads after the same pages, some
being released meanwhile, see no false fault (D175)."
  (let ((output (boot-split *page-fault-forms* :timeout 300 :qemu-arguments '("-smp" "4"))))
    (flet ((has (s)
             "Require S in the page fault probe's log, showing the tail on failure."
             (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 3000))))))
      (has "LAZY 0 NIL :READ-WRITE")
      (has "TOUCH 0 1 T NIL")
      (has "RAW 77 2")
      (has "ACROSS 11223344 2")
      (has "RELEASED 2 0 NIL 0")
      (has "PENDING :NONE (:FAULT :READ)")
      (has "LAZY-FREED 0")
      (has "FILLED 56 8 :READ (1 2 3)")
      (has "ONCE 8 (:FAULT :WRITE)")
      (has "COLLECTED YES 128 1000 (\"AAA\" \"LLL\")")
      (has "HANDLED 1 5 :READ-WRITE :READ")
      (has "UNANSWERED (:FAULT :READ) 17")
      (has "THREADS (64 64 64 64) (1)")
      (has "RACES 0 NIL")
      (has "STATES 7 NIL 7 7")
      (has "REFUSED (:FAULT :READ)")
      (has "REGIONS 0")
      (has "DJOS: compiled code returned"))))
