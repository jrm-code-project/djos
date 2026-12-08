;;; Cold member 6, the last: its first function is the entry the kernel calls.  The cold load comes
;;; first: COLD-MAIN runs on the cold set alone.  Once it has finished, the boot switches to the warm
;;; load: COLD-FASLOAD (cold member 5; COLD.md 6.5) loads the warm bundle, if the UEFI stage staged
;;; one, and its actions define the warm functions and run its top-level forms.  The entry returns
;;; COLD-MAIN's value.

(defun cold-start (n)
  (let ((value (cold-main n)))
    (progn (write-line "DJOS: cold load finished")
           (cold-fasload)
           value)))

(defun cold-main (n) (progn (cold-list-volume) (+ (square n) (count-list (iota-list n)))))

;;; Pathnames are cold member 2 (PATHNAMES.LISP, PATHNAME-PROGRAM), the storage stack member 3
;;; (STORAGE.LISP, COLD-STORAGE-PROGRAM) and the FASL loader member 4 (FASL-LOADER.LISP).  The first
;;; call sets storage up; each call prints a merged pathname, mounts the data volume if there is one,
;;; prints what (directory "*") and (probe-file "hello.txt") find there, loads the library lib.fasl
;;; if the volume has one (COLD.md 6.7) and unmounts it, so the volume is left clean.
;;; STORAGE-START and STORAGE-MOUNT report a missing disk or volume themselves; a FAIL in the
;;; listing ends only the listing.
(defun cold-list-volume ()
  (progn (write-string "DJOS: (merge-pathnames \"notes.txt\" \"/docs/old.lisp\") -> ")
         (write-line (namestring (merge-pathnames "notes.txt" "/docs/old.lisp")))
         ;; one argument: the optional DEFAULTS is padded across members (*EXTERNAL-MINIMUMS*)
         (write-string "DJOS: (merge-pathnames \"a.lisp\") -> ")
         (write-line (namestring (merge-pathnames "a.lisp")))
         (if (storage-ready?)
             (if (= (guard-set) 0) (progn (storage-mount) (guard-clear)) nil)
             (storage-start))
         (if (and (storage-ready?) (st-ref 2))
             (progn (if (= (guard-set) 0)
                        (progn (cold-print-paths "(directory \"*\")" (directory "*"))
                               (cold-print-paths "(probe-file \"hello.txt\")" (list (probe-file "hello.txt")))
                               (guard-clear))
                        (write-line "DJOS: directory listing stopped"))
                    (if (= (guard-set) 0)
                        (progn (cold-load-library) (guard-clear))
                        (write-line "DJOS: library load stopped"))
                    (storage-unmount))
             nil)))

(defun cold-print-paths (form pathnames)
  (progn (write-string "DJOS: ") (write-string form) (write-string " ->")
         (dolist (p pathnames) (progn (write-string " ") (write-string (if p (namestring p) "NIL"))))
         (terpri)))

;;; Loads lib.fasl (BUILD-LIBRARY) and calls some of its functions.  This member was compiled without
;;; knowing them, so it finds them by name, as LOAD-FASL bound them in COMMON-LISP-USER.
(defun cold-load-library ()
  (if (probe-file "lib.fasl")
      (progn (load-fasl "lib.fasl")
             (cold-show "(iota 5)" (funcall (library-function "IOTA") 5))
             (cold-show "(factorial 10)" (funcall (library-function "FACTORIAL") 10))
             (cold-show "(primes-below 30)" (funcall (library-function "PRIMES-BELOW") 30))
             (cold-show "(flatten '((1 2) (3 (4))))" (funcall (library-function "FLATTEN") '((1 2) (3 (4)))))
             (cold-show "(string-upcase \"hello\")" (funcall (library-function "STRING-UPCASE") "hello"))
             (cold-show "(string-join (split-string \"a,b,c\" \",\") \"-\")"
                        (funcall (library-function "STRING-JOIN")
                                 (funcall (library-function "SPLIT-STRING") "a,b,c" ",") "-")))
      (write-line "DJOS: no lib.fasl on the data volume")))

(defun cold-show (form value)
  (progn (write-string "DJOS: ") (write-string form) (write-string " -> ") (prin1 value) (terpri)))
