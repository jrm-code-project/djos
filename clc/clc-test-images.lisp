;;; -*- mode: lisp; -*-
;;; Saved images and the single-level store on the target (split from clc-test.lisp).

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

;;; ---- bootable images (D65, SAVE-RESTORE.md 9)

(defparameter *image-main-forms*
  '((defun image-report (tag)
      (format t "~&~A-PRESSURE ~D~%" tag (aref *image-pressure* (1- (length *image-pressure*))))
      (format t "~&~A-MATRIX ~S~%" tag       ; its layout's root came with the image (D181)
              (and (eq (djos-system::%static-ref #.(djos-constants:static-root :array-layout))
                       (djos-system::find-layout 'djos-system::array-header))
                   t))
      (format t "~&~A-LIST ~S~%" tag *image-list*)
      (format t "~&~A-TABLE ~S ~S ~S~%" tag (gethash *image-key* *image-table*) (gethash 'image-symbol *image-table*)
              (hash-table-count *image-table*))
      (format t "~&~A-GF ~S ~S~%" tag (image-describe *image-point*) (image-describe 7))
      (format t "~&~A-CLOSURE ~S~%" tag (funcall *image-closure*))
      (format t "~&~A-LATER ~S~%" tag (linked-later 5))
      (format t "~&~A-SPECIAL ~S ~S~%" tag (let ((*image-special* 20)) (image-special)) (image-special))
      (format t "~&~A-READ ~S~%" tag (read-from-string "(a b #\\c 1.5 \"s\")"))
      (format t "~&~A-EVAL ~S~%" tag (eval '(let ((x 3)) (* x x))))
      (format t "~&~A-CLOCK ~S ~S~%" tag     ; this boot's: the real-time clock's time, and none before zero
              (<= -2 (- (floor (djos-system::realtime-ns) 1000000000) (- (get-universal-time) 2208988800)) 2)
              (>= (get-internal-real-time) 0))
      (format t "~&~A-INTERN ~S~%" tag (eq (intern "IMAGE-REPORT" (symbol-package 'image-report)) 'image-report))
      ;; a few collections: the restored heap is the collector's like any other
      (let ((before (djos-system::gc-count)) (keep '()))
        (dotimes (i 5000) (push (make-array 2000 :initial-element i) keep) (when (> (length keep) 20) (setq keep (subseq keep 0 10))))
        (format t "~&~A-GC ~:[NONE~;SOME~] ~S ~S ~S~%" tag (> (djos-system::gc-count) before)
                (gethash *image-key* *image-table*) (image-describe *image-point*) *image-list*)))
    (defun image-special () *image-special*)
    (defun image-main ()
      (image-report "IMAGE")
      ;; the devices were forgotten: the disk is found and mounted again, and a second image saved
      (format t "~&IMAGE-MOUNTED ~A~%" (djos-system::mount 0))
      (djos-system::save-lisp-and-die "/djos/second.core" :toplevel 'image-main-2))
    (defun image-main-2 ()
      (image-report "SECOND")
      :second-done))
  "Guest entry points for two successive image restores.  Report preserved data, closures,
methods and linked functions across GC; the first restore remounts the disk and saves the
second image with a different toplevel.")

(test image-snapshot-lease
  "Dirty a protected vector after capture. The frozen bytes survive a minor GC;
an intervening major invalidates the lease instead of exposing recycled pages."
  (let ((output
          (boot-split
           '((in-package "DJOS-CL-USER")
             (defvar *payload* (make-array 8388608 :element-type '(unsigned-byte 8) :initial-element 37))
             (defvar *chunk* (djos-system::dma-allocate 65536))
             (let* ((s (djos-system::%image-snapshot))
                    (base (djos-system::%word (+ s 16)))
                    (size (djos-system::%word (+ s 24))))
               (unwind-protect
                    (progn
                      (setf (aref *payload* 4194304) 99)
                      (djos-system::%gc 0)
                      (let next ((at base) (crc 0))
                        (if (= at (+ base size))
                            (format t "~&FROZEN ~S ~D~%" (= crc (djos-system::%mem-ref32 (+ s 168)))
                                    (aref *payload* 4194304))
                            (let ((n (min 65536 (- (+ base size) at)
                                          (- 2097152 (mod at 2097152)))))
                              (assert (djos-system::%image-read *chunk* 0 at n))
                              (next (+ at n) (djos-system::%extend-image-crc crc *chunk* n)))))
                      (djos-system::%gc 3)
                      (format t "~&INVALID ~S ~S~%" (djos-system::%image-snapshot)
                              (djos-system::%image-read *chunk* 0 base 1)))
                 (djos-system::%image-release)))
             (let ((again (djos-system::%image-snapshot)))
               (djos-system::%image-release)
               (format t "~&RELEASED ~S ~D~%" (integerp again) (djos-system::gc-verify))))
           :memory 1024 :qemu-arguments '("-smp" "2"))))
    (is (search "FROZEN T 99" output) "~A" output)
    (is (search "INVALID NIL NIL" output) "~A" output)
    (is (search "RELEASED T 0" output) "~A" output)))

(test image-save-and-boot
  "An image (D65): a genesis boot saves its heap and the code of every unit it linked, then a boot from
that image alone (no module loaded) finds the same objects, calls the same code and collects; it saves
again, and that image boots too."
  (let ((file (merge-pathnames (format nil "djos-image-~D.img" (random 1000000 (make-random-state t)))
                               (uiop:temporary-directory)))
        (later (fasl-bundle (list (djos-clc::unit-object-bytes
                                   '((in-package "DJOS-CL-USER") (defun linked-later (x) (list :later x)))
                                   :name "LATER")))))
    (djos-disk-image:write-disk-image file (list (cons "README.TXT" (map 'vector #'char-code "images"))) :size-mib 256)
    (unwind-protect
         (labels ((disk-args ()
                    "Attach the same writable virtio disk on each image boot."
                    (list "-drive" (format nil "file=~A,if=none,format=raw,id=blk0" (namestring file))
                          "-device" "virtio-blk-pci,drive=blk0,disable-legacy=on"))
                  (disk-file (name)
                    "Read a saved image by NAME from the latest disk contents, or NIL if absent."
                    (let ((disk (read-octets-file file)))
                      (let ((b (djos-disk-image:read-disk-file disk name)))
                        (and b (coerce b '(simple-array (unsigned-byte 8) (*)))))))
                  (boot-image (image expect)
                    "Restore IMAGE with the original DMA pool size; return serial output and elapsed seconds."
                    (let ((start (get-internal-real-time)))
                      (values (boot-bundle (member-frame (split-runtime) 0) :initrd image :memory 1536 :timeout 600
                                           ;; the kernel BOOT-SPLIT built: the same DMA pool
                                           :dma-pool-bytes +test-dma-pool-bytes+
                                           :expect expect :qemu-arguments (disk-args))
                              (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0))))
                  (has (output s)
                    "Require S in the selected image boot's OUTPUT, showing the log tail on failure."
                    (is (search s output) "missing ~S in:~%~A" s (subseq output (max 0 (- (length output) 4000)))))
                  (report (output tag)
                    "Check the restored data and runtime operations reported under TAG in OUTPUT."
                    (has output (format nil "~A-PRESSURE 73" tag))
                    (has output (format nil "~A-LIST (1 2 3 \"three\" #\\x 1.5d0 1267650600228229401496703205376 3/4)" tag))
                    (has output (format nil "~A-MATRIX T" tag))
                    (has output (format nil "~A-TABLE :FOUND :SYMBOL 2" tag))
                    (has output (format nil "~A-GF (:POINT 1) (:INTEGER 7)" tag))
                    (has output (format nil "~A-LATER (:LATER 5)" tag))
                    (has output (format nil "~A-SPECIAL 20 10" tag))
                    (has output (format nil "~A-READ (A B #\\c 1.5 \"s\")" tag))
                    (has output (format nil "~A-EVAL 9" tag))
                    (has output (format nil "~A-CLOCK T T" tag))
                    (has output (format nil "~A-INTERN T" tag))
                    (has output (format nil "~A-GC SOME :FOUND (:POINT 1) (1 2 3 \"three\" #\\x 1.5d0 1267650600228229401496703205376 3/4)" tag))))
           (let* ((start (get-internal-real-time))
                  (first (boot-split
                          (append
                           '((in-package "DJOS-CL-USER")
                             (format t "~&MOUNTED ~A~%" (djos-system::mount 0))
                             (defvar *image-list* (list 1 2 3 "three" #\x 1.5d0 (expt 2 100) 3/4))
                             (defvar *image-key* (list :key))
                             (defvar *image-table* (make-hash-table :test 'eq))
                             (setf (gethash *image-key* *image-table*) :found (gethash 'image-symbol *image-table*) :symbol)
                             (defclass image-point () ((x :initarg :x :reader image-point-x) (y :initarg :y)))
                             (defvar *image-point* (make-instance 'image-point :x 1 :y 2))
                             (defgeneric image-describe (x))
                             (defmethod image-describe ((x integer)) (list :integer x))
                             (defmethod image-describe ((x image-point)) (list :point (image-point-x x)))
                             (defvar *image-closure* (let ((n 0)) (lambda () (setq n (+ n 1)))))
                             (defvar *image-special* 10)
                             ;; a unit linked at run time (system.lisp LINK-UNIT), not by genesis
                             (djos-system::load-warm-modules :verbose nil)
                             (djos-system::fasload-octets
                              (map '(vector (unsigned-byte 8)) #'char-code (djos-system::file-bytes "/extra/later.lfb"))))
                           *image-main-forms*
                           '((defvar *image-pressure*
                               ;; 1.3U alone cannot fit twice below the 2.5U trigger (U: GC state +8).
                               (make-array (floor (* 13 (djos-system::%mem-ref32
                                                         (+ (djos-system::static-space-base) 128 8))) 10)
                                           :element-type '(unsigned-byte 8) :initial-element 73))
                             (format t "~&FIRST-CLOSURE ~S~%" (funcall *image-closure*))
                             (djos-system::realtime-ns) (sleep 5)   ; so that this boot's clock would be wrong in the next
                             (format t "~&FIRST-LATER ~S~%" (linked-later 4))
                             (djos-system::save-lisp-and-die "/djos/test.core" :toplevel 'image-main)))
                          :extra-files (list (cons "/extra/later.lfb" later))
                          :memory 1024 :timeout 600 :expect "DJOS: saved image" :qemu-arguments (disk-args)))
                  (first-seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0)))
             (has first "MOUNTED /djos/")
             (has first "FIRST-CLOSURE 1")
             (has first "FIRST-LATER (:LATER 4)")
             (has first "DJOS: saved image /djos/test.core")
             (let ((image (wait-until (lambda () (ignore-errors (disk-file "test.core"))))))
               (is (and image (> (length image) 100000)) "no image on the disk")
               (when image
                 (multiple-value-bind (second second-seconds) (boot-image image "DJOS: saved image")
                   (has second "DJOS: genesis: image of ")
                   (is (not (search "DJOS: fasloaded" second)) "an image boot loaded modules:~%~A" second)
                   (has second "DJOS: image started")
                   (report second "IMAGE")
                   (has second "IMAGE-CLOSURE 2")
                   (has second "IMAGE-MOUNTED /djos/")
                   (has second "DJOS: saved image /djos/second.core")
                   (format t "~&;; image: ~D bytes; genesis boot to the save ~,1F s, image boot to the second save ~,1F s~%"
                           (length image) first-seconds second-seconds)
                   (let ((again (wait-until (lambda () (ignore-errors (disk-file "second.core"))))))
                     (is (and again (> (length again) 100000)) "no second image on the disk")
                     (when again
                       (let ((third (boot-image again "DJOS: compiled code returned")))
                         (has third "DJOS: genesis: image of ")
                         (is (not (search "DJOS: fasloaded" third)))
                         (report third "SECOND")
                         (has third "SECOND-CLOSURE 3")
                         (has third "DJOS: compiled code returned")))))))))
      (ignore-errors (delete-file file)))))

(test orthogonal-sls-pages
  "Write through an explicit slot-zero mount, then rediscover the same pages in slot one.
Pages start at +SLS-PAGE-START+ (9 GiB), above the checkpoint banks (D168)."
  (let* ((size (ash 11 30))
         (file (merge-pathnames (format nil "sls-~D.vhdx" (random 1000000000 (make-random-state t)))
                                (uiop:temporary-directory)))
         (block (make-array (ash 1 20) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace block (djos-constants:sls-initial-header size))
    (setf (aref block (+ 32768 17)) 73)
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
      (write-sequence (djos-disk-image::make-vhdx-from-blocks
                       size (lambda (b) (when (or (zerop b) (= b (- (* 9 1024) 256))) block)))
                      out))
    (unwind-protect
         (flet ((boot (forms expected)
                  (let ((log (boot-split
                              (cons '(in-package "DJOS-SYSTEM") forms)
                              :qemu-arguments
                              (list "-drive" (format nil "file=~A,if=none,format=vhdx,id=sls" file)
                                    "-device" "virtio-blk-pci,drive=sls,disable-legacy=on" "-smp" "2"))))
                    (is (search expected log) "~A" (subseq log (max 0 (- (length log) 1500)))))))
           (boot '((assert (handler-case (progn (djos-system::mount-sls 0 #x240000000 #x300000000) nil)
                             (error () t)))
                   (assert (handler-case (progn (djos-system::mount-sls 0 #x200000000 #x240000000) nil)
                             (error () t)))
                   (djos-system::mount-sls 0 #x240000000 #x280000000 2)
                   (assert (= 73 (djos-system::%mem-ref8 #x240000011)))
                   (djos-system::%mem-set8 #x240000011 91)
                   (djos-system::%mem-set8 #x240001000 42)
                   (djos-system::%mem-set8 #x27fffffff 55)
                   (assert (minusp (djos-system::%region-query #x240000000)))
                   (assert (= 91 (djos-system::%mem-ref8 #x240000011)))
                   (let ((djos-system::*hypervisor-backends* nil))
                     (assert (eq :flushed (djos-system::checkpoint-system))))
                   (djos-system::sync-store! :evict t)
                   (assert (= 1 (djos-system::store-generation)))
                   ;; Evictions after commit, with no new anchor, must not alter home pages.
                   (djos-system::%mem-set8 #x240000011 99)
                   (djos-system::%mem-set8 #x240001000 98)
                   (djos-system::%mem-set8 #x240002000 97)
                   (djos-system::block-flush 0)
                   (write-line "SLS WRITTEN"))
                 "SLS WRITTEN")
           (boot '((assert (djos-system::discover-sls))
                   (let ((base (+ djos-system::+sls-window+ #x240000000)))
                     (format t "~&SLS READ ~D ~D ~D~%" (djos-system::%mem-ref8 (+ base 17))
                             (djos-system::%mem-ref8 (+ base 4096))
                             (djos-system::%mem-ref8 (+ base #x3fffffff)))))
                 "SLS READ 91 42 55")
           (boot '((djos-system::discover-sls)
                   (defvar *sls-page* (+ djos-system::+sls-window+ #x240000000))
                   (djos-system::%mem-set8 (+ *sls-page* 17) 111)
                   (djos-system::%mem-set8 (+ *sls-page* 4096) 112)
                   (djos-system::call-with-masked-mutex djos-system::*store-lock*
                     (lambda ()
                       (djos-system::%store-write-page djos-system::*sls* *sls-page*)
                       (djos-system::%store-write-page djos-system::*sls* (+ *sls-page* 4096))
                       (djos-system::%sls-publish djos-system::*sls*)
                       (multiple-value-bind (data lba)
                           (djos-system::sls-record (first (djos-system::block-devices)) 2 0)
                         (djos-system::block-write 0 lba data))
                       ;; A torn primary leaves only the redo anchor for discovery.
                       (djos-system::block-write 0 0 (djos-system::zero-octets 512))
                       (djos-system::block-flush 0)))
                   (write-line "SLS INTERRUPTED"))
                 "SLS INTERRUPTED")
           (boot '((djos-system::discover-sls)
                   (assert (= 2 (djos-system::store-generation)))
                   (let ((base (+ djos-system::+sls-window+ #x240000000)))
                     (assert (= 111 (djos-system::%mem-ref8 (+ base 17))))
                     (assert (= 112 (djos-system::%mem-ref8 (+ base 4096))))
                     (djos-system::%mem-set8 (+ base 17) 113))
                   (assert (= 3 (djos-system::store-checkpoint!)))
                   (write-line "SLS RECOVERED"))
                 "SLS RECOVERED"))
      (delete-file-patiently file))))

(test single-level-store
  "Two frames, three pages, a raw address, an interior pointer, and a fresh boot."
  (let ((file (merge-pathnames (format nil "djos-store-~D.img" (random 1000000000 (make-random-state t)))
                               (uiop:temporary-directory))))
    (with-open-file (out file :direction :output :element-type '(unsigned-byte 8) :if-exists :error)
      (write-sequence (make-array (* 2 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0) out))
    (unwind-protect
         (flet ((check-boot (forms expected)
                  (let ((log (boot-split (cons '(in-package "DJOS-SYSTEM") forms)
                                         :qemu-arguments
                                         (list "-drive" (format nil "file=~A,if=none,format=raw,id=store" file)
                                               "-device" "virtio-blk-pci,drive=store,disable-legacy=on"
                                               "-smp" "2"))))
                    (dolist (e (if (listp expected) expected (list expected)))
                      (is (search e log) "Missing ~S: ~A" e (subseq log (max 0 (- (length log) 2000))))))))
           (check-boot
            '((assert (not (djos-system::mount-store)))
              (djos-system::initialize-store! 0)
              (assert (handler-case (progn (djos-system::initialize-store! 0) nil) (error () t)))
              (djos-system::mount-store 0 2)
              (let* ((root (djos-system::segment-address ">root" 4096))
                     (data (djos-system::segment-address ">data" 8192)))
                (assert (zerop (djos-system::store-byte data)))
                (setf (djos-system::store-pointer root) (+ data 19))
                (djos-system::join-thread
                 (djos-system::make-thread (lambda () (setf (djos-system::store-byte (+ data 19)) 87))))
                (djos-system::%mem-set8 (+ data 4096) 92)
                (assert (minusp (djos-system::%region-query data)))
                (assert (= (djos-system::store-byte (djos-system::store-pointer root)) 87))
                (assert (handler-case (progn (djos-system::%mem-ref8 (+ root 4096)) nil)
                          (djos-system::memory-fault-error () t)))
                (assert (handler-case (progn (djos-system::segment-address ">root" 8192) nil) (error () t)))
                (assert (handler-case (progn (djos-system::segment-address "full" 2097152) nil) (error () t)))
                (djos-system::sync-store! :evict t)
                (assert (minusp (djos-system::%region-query (+ data 4096))))
                (assert (= (djos-system::%mem-ref8 (+ data 4096)) 92))
                (djos-system::sync-store!)
                (setf (djos-system::store-byte (+ data 4096)) 93)
                (djos-system::sync-store!)
                (setf (djos-system::store-root) (+ data 19))
                (assert (= 1 (djos-system::store-checkpoint!)))
                (assert (handler-case (progn (setf (djos-system::store-root) 5) nil) (error () t)))
                (write-line "STORE COMMITTED")))
            "STORE COMMITTED")
           (check-boot
            '((djos-system::make-memory-region 8192)
              (assert (djos-system::mount-store))
              (let* ((pointer (djos-system::store-pointer (djos-system::segment-address ">root")))
                     (data (djos-system::segment-address ">data")))
                (format t "~&STORE RESTORED ~S ~D ~D~%" (= pointer (+ data 19))
                        (djos-system::store-byte pointer) (djos-system::store-byte (+ data 4096)))
                (format t "~&STORE ANCHOR ~S ~D~%" (= (djos-system::store-root) (+ data 19))
                        (djos-system::store-generation))
                (djos-system::store-shutdown!)))
            '("STORE RESTORED T 87 93" "STORE ANCHOR T 1" "not closed cleanly"))
           (check-boot
            '((assert (djos-system::mount-store))
              (write-line "STORE CLEAN"))
            "STORE CLEAN")
           (check-boot
            '((let ((entry (djos-system::block-read 0 1 1)))
                (incf (aref entry 30))
                (djos-system::block-write 0 1 entry))
              (assert (handler-case (progn (djos-system::mount-store) nil) (error () t)))
              (assert (null djos-system::*store-base*))
              (write-line "DAMAGED DIRECTORY REFUSED"))
            "DAMAGED DIRECTORY REFUSED"))
      (delete-file-patiently file))))
