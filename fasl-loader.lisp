;;; -*- mode: lisp; -*-
;;; Loading FASL files at run time (COLD.md 6.7), and saving and restoring images in the same file
;;; format (SAVE-RESTORE.md 8), in the subset DJOS-COMPILER accepts: a cold member (COLD.LISP, after
;;; the storage stack) and part of the OS session (STORAGE.LISP, *OS-PROGRAM*).
;;;
;;; A FASL file is an LFB1 bundle (FASL.md 11).  LOAD-FASL reads it from the data volume, checks its
;;; frames and CRCs, and hands it to the kernel loader (the raw primitive LOAD-BUNDLE), which links the
;;; members in order against the kernel's exports and the members already loaded.  Both the bundle and
;;; the code come from the DMA pool and are never freed: later loads resolve against the bundle's
;;; symbol tables.  The entry of the last member is a function of no arguments returning an alist of
;;; (name . function), which a library FASL (BUILD-LIBRARY) provides; each function is bound to the
;;; symbol of that name in COMMON-LISP-USER, so the REPL and compiled code can call it.
;;;
;;; An image is an LFB1 bundle too, whose first frame is a header instead of a COFF member.
;;; DISK-SAVE writes what (image-snapshot) returns: the whole heap after a full collection, plus the
;;; frames of the members linked at run time.  DISK-RESTORE checks that the image came from this
;;; kernel and cold set, relinks the run-time members the session does not have (identical code at the
;;; same address is shared), and lets (image-install) copy the heap in and adopt its packages.

(in-package "DJOS-OS")

(defparameter *fasl-loader-program*
  '((defun fasl-u32 (s i)
      (logior (logior (schar s i) (ash (schar s (+ i 1)) 8))
              (logior (ash (schar s (+ i 2)) 16) (ash (schar s (+ i 3)) 24))))
    ;; the number of frames of the bundle BYTES, whose characters are also at ADDRESS, after checking
    ;; each one; FAIL if one is malformed, so a bad file never reaches the kernel loader (which halts
    ;; at boot).  ADDRESS may be BYTES' own (STRING-ADDRESS): nothing here allocates unless it fails.
    (defun fasl-check (bytes address)
      (let ((n (string-length bytes)) (i 0) (count 0))
        (progn (while (< i n)
                 (if (> (+ i 16) n) (fail "truncated FASL frame" nil) nil)
                 (if (= (fasl-u32 bytes i) 826426956) nil (fail "not a FASL bundle (no LFB1 frame)" nil))
                 (let ((length (fasl-u32 bytes (+ i 4))))
                   (progn (if (> (+ i (+ 16 length)) n) (fail "truncated FASL member" nil) nil)
                          (if (= (crc32 (+ address (+ i 16)) length) (fasl-u32 bytes (+ i 12)))
                              nil
                              (fail "FASL member CRC mismatch" nil))
                          (setq count (+ count 1))
                          (setq i (+ i (+ 16 length))))))
               (if (= count 0) (fail "empty FASL file" nil) count))))
    (defun fasl-install (exports)
      (let ((p (find-package "COMMON-LISP-USER")) (count 0))
        (progn (dolist (e exports)
                 (if (and (consp e) (stringp (car e)) (functionp (cdr e)))
                     (progn (fset (intern (car e) p) (cdr e)) (setq count (+ count 1)))
                     nil))
               count)))
    ;; links the bundle in the string BYTES; returns the number of functions it defined
    (defun load-fasl-bytes (bytes)
      (let ((n (if (image? bytes)
                   (fail "an image, not a FASL file: use (disk-restore path)" nil)
                   (string-length bytes))))
        (let ((address (dma n)))
          (progn (string-to-mem! bytes 0 address n)
                 (fasl-check bytes address)
                 ;; a member's code is no larger than the member, plus 16 bytes of alignment
                 (fasl-install (funcall (entry-closure (load-bundle address n (dma (+ n 4096))))))))))
    (defun load-fasl (path)
      (let ((count (load-fasl-bytes (fat-read (volume) (path-text path)))))
        (progn (write-string "DJOS: loaded ") (write-string (path-text path))
               (write-string ", ") (write-string (fixnum-to-string count)) (write-line " functions")
               count)))
    ;; the function a FASL bound to NAME (upper case), for compiled code that cannot name it directly
    (defun library-function (name)
      (symbol-function (intern name (find-package "COMMON-LISP-USER"))))

    ;; images.  Header payload words (frame 0, from byte 16): 0 magic "DJOSIMG1", 1 version, 2 boot
    ;; members, 3 members, 4-7 saved cons base and bytes, vector base and bytes, 8-23 the static root
    ;; slots; from byte 192 a 32-byte entry per member: text address, text bytes, text CRC, load address.
    (defun image-u64 (s i) (+ (fasl-u32 s i) (ash (fasl-u32 s (+ i 4)) 32)))
    (defun image-field (s k) (image-u64 s (+ 16 (* 8 k))))
    (defun image-entry (i k) (+ 208 (+ (* 32 i) (* 8 k))))
    (defun image? (s)
      (and (> (string-length s) 32) (= (fasl-u32 s 0) 826426956)
           (= (fasl-u32 s 16) (big #x534F #x4A44)) (= (fasl-u32 s 20) 826756425)))
    ;; word K (0 object, 1 text address) of the session's member I
    (defun member-ref (i k) (mem-ref64 (+ (member-table) (+ 8 (+ (* 16 i) (* 8 k))))))
    (defun member-count () (mem-ref64 (member-table)))
    (defun member-text-bytes (i) (mem-ref32 (+ (member-ref i 0) 36)))
    ;; the session's member I is the image's member I: the same code at the same address
    (defun image-member-same? (s i)
      (and (< i (member-count))
           (= (member-ref i 1) (image-u64 s (image-entry i 0)))
           (= (member-text-bytes i) (image-u64 s (image-entry i 1)))
           (= (crc32 (member-ref i 1) (member-text-bytes i)) (image-u64 s (image-entry i 2)))))
    (defun frame-offset (s k)
      (let ((i 0)) (progn (dotimes (j k) (setq i (+ i (+ 16 (fasl-u32 s (+ i 4)))))) i)))
    (defun image-check (s)
      (let ((frames (fasl-check s (string-address s))) (b (image-field s 2)) (m (image-field s 3)))
        (progn (if (= (image-field s 1) 1) nil (fail "unsupported image version" nil))
               (if (and (= (fasl-u32 s 4) (+ 192 (* 32 m)))
                        (= (fasl-u32 s (+ (frame-offset s 1) 4)) (image-field s 5))
                        (= (fasl-u32 s (+ (frame-offset s 2) 4)) (image-field s 7))
                        (= frames (+ 3 (- m b))))
                   nil
                   (fail "malformed image" nil))
               (if (= b (mem-ref64 (- (member-table) 8))) nil (fail "image saved by another kernel" nil))
               (dotimes (i b) (if (image-member-same? s i) nil (fail "image saved by another kernel" nil)))
               m)))
    (defun image-set-u64 (s offset v) (mem-set64! (+ (string-address s) offset) v))
    ;; links the image member whose frame is at OFFSET; returns where its text went
    (defun image-relink (s offset)
      (let ((n (+ 16 (fasl-u32 s (+ offset 4)))))
        (let ((address (dma n)))
          (progn (string-to-mem! s offset address n)
                 (load-bundle address n (dma (+ n 4096)))
                 (member-ref (- (member-count) 1) 1)))))
    ;; sets every member's load address: the boot members' and the shared prefix's stay, the rest are
    ;; relinked in order
    (defun image-link-members (s)
      (let ((m (image-field s 3)) (i (image-field s 2)) (offset (frame-offset s 3)) (shared t))
        (progn (while (< i m)
                 (if (and shared (image-member-same? s i)) nil (setq shared nil))
                 (image-set-u64 s (image-entry i 3) (if shared (member-ref i 1) (image-relink s offset)))
                 (setq offset (+ offset (+ 16 (fasl-u32 s (+ offset 4)))))
                 (setq i (+ i 1)))
               m)))
    (defun disk-save (path)
      (let ((v (volume)) (p (path-text path)))
        (let ((image (image-snapshot)))
          (progn (if (null image) (fail "no room to save an image" nil) nil)
                 (fat-write v p image)
                 (write-string "DJOS: saved ") (write-string p) (write-string ", ")
                 (write-string (fixnum-to-string (string-length image))) (write-line " bytes")
                 (string-length image)))))
    (defun disk-restore (path)
      (let ((p (path-text path)))
        (let ((s (fat-read (volume) p)))
          (progn (if (image? s) nil (fail "not an image:" p))
                 (image-check s)
                 (image-link-members s)
                 (gc 3)
                 (if (= (image-install (string-address s)) 0) nil (fail "no room to restore" p))
                 (gc 3)
                 (write-string "DJOS: restored ") (write-line p)
                 t)))))
  "The DEFUNs of the run-time FASL loader and of images; they use the storage stack (STORAGE.LISP).")

(defparameter *fasl-loader-commands*
  '((defun fasl-install-commands ()
      (progn (os-command "LOAD-FASL" (lambda (p) (load-fasl p)))
             (os-command "DISK-SAVE" (lambda (p) (disk-save p)))
             (os-command "DISK-RESTORE" (lambda (p) (disk-restore p))))))
  "The REPL commands of the OS session (OS-COMMAND is the session's).")

(defun fasl-loader-program ()
  "*FASL-LOADER-PROGRAM*, as the cold set names it (COLD.LISP)."
  *fasl-loader-program*)
